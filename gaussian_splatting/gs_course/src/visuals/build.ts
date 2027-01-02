import { mul3, type Mat3, type Vec2, type Vec3 } from '../engine/math.ts'
import { row, OPACITY, SCALE, type Gaussians } from '../engine/gaussians.ts'
import { Adam, mulberry32, mseLoss, psnr, sigmoid } from '../engine/optim.ts'
import { densify, forwardBackward, initBlobs, LEARNING_RATES, newStats, OPACITY as BLOB_OPACITY, RED, sampleTarget, toSplats, trackStats } from '../engine/fit2d.ts'
import { MAX_ALPHA, MIN_ALPHA, rasterize, type Splat } from '../engine/raster.ts'
import { render } from '../engine/render3d.ts'
import { lookAt, type Camera } from '../engine/camera.ts'
import { orbitCameras, raytrace, SPHERES } from '../engine/scene.ts'
import { densify3D, initRandom, LEARNING_RATES_3D, newStats3D, step as step3D, trackStats3D } from '../engine/train3d.ts'
import type { Image } from '../engine/image.ts'
import { ellipseOf, flatPlane, ink, num, orbit, paint, Plane, rgb, size, type Stage, type Visual } from '../kit.ts'
import { trainedSpheres, white } from './shared.ts'

const rowMajor: Visual = {
  id: 'row-major',
  episode: 16,
  after: 'Row-major means entry',
  title: 'A matrix in one flat list',
  text: 'Click an entry of the result. Its index is r · 3 + c, and it needs one row of A and one column of B.',
  mount(s) {
    const svg = s.svg()
    const r = s.slider('r', { min: 0, max: 2, value: 1, step: 1, digits: 0 })
    const c = s.slider('c', { min: 0, max: 2, value: 2, step: 1, digits: 0 })
    const show = s.readout()
    const A: Mat3 = [1, 2, 0, 0, 1, 3, 2, 0, 1]
    const B: Mat3 = [1, 0, 2, 3, 1, 0, 0, 2, 1]
    svg.addEventListener('click', (e) => {
      const at = (e.target as Element).getAttribute('data-entry')
      if (at === null) return
      r.v = Math.floor(Number(at) / 3)
      c.v = Number(at) % 3
      s.redraw()
    })
    s.draw(() => {
      const [w, h] = size(svg)
      const u = Math.min(w / 11.4, h / 6.4)
      const x0 = (w - 11 * u) / 2
      const top = (h - 5.6 * u) / 2 + 8
      const P = mul3(A, B)
      let out = ''
      const cell = (x: number, y: number, v: number, color: string, entry = -1) => {
        out += `<rect ${entry >= 0 ? `data-entry="${entry}" style="cursor:pointer"` : ''} x="${x + 1.5}" y="${y + 1.5}" width="${u - 3}" height="${u - 3}" fill="${color ? `var(--${color})` : 'var(--rule)'}" fill-opacity="${color ? 0.85 : 0.6}"/><text pointer-events="none" x="${x + u / 2}" y="${y + u / 2 + 5}" text-anchor="middle" class="${color ? 'on' : ''}" fill="var(--ink)">${v}</text>`
      }
      const grid = (x: number, m: Mat3, name: string, lit: (i: number, j: number) => string, pick = false) => {
        out += `<text x="${x + 1.5 * u}" y="${top - 8}" text-anchor="middle" fill="var(--ink)">${name}</text>`
        m.forEach((v, i) => cell(x + (i % 3) * u, top + Math.floor(i / 3) * u, v, lit(Math.floor(i / 3), i % 3), pick ? i : -1))
      }
      grid(x0, A, 'A', (i) => (i === r.v ? 'blue' : ''))
      grid(x0 + 3.6 * u, B, 'B', (_, j) => (j === c.v ? 'ochre' : ''))
      grid(x0 + 8 * u, P, 'A B', (i, j) => (i === r.v && j === c.v ? 'green' : ''), true)
      out += `<text x="${x0 + 7.3 * u}" y="${top + 1.5 * u + 5}" text-anchor="middle" fill="var(--ink)">=</text>`
      const y = top + 4.1 * u
      out += `<text x="${x0}" y="${y - 7}" fill="var(--soft)">A B as stored</text>`
      P.forEach((v, i) => {
        cell(x0 + i * u, y, v, i === r.v * 3 + c.v ? 'green' : '', i)
        out += `<text x="${x0 + (i + 0.5) * u}" y="${y + u + 15}" text-anchor="middle" fill="var(--soft)">${i}</text>`
      })
      svg.querySelector('.art')!.innerHTML = out
      const a = [0, 1, 2].map((k) => A[r.v * 3 + k])
      const b = [0, 1, 2].map((k) => B[k * 3 + c.v])
      const at = r.v * 3 + c.v
      show(`index = ${r.v} · 3 + ${c.v} = ${at}\n${ink('green', `out[${at}]`)} = ${ink('blue', `A[${r.v * 3}]`)}·${ink('ochre', `B[${c.v}]`)} + ${ink('blue', `A[${r.v * 3 + 1}]`)}·${ink('ochre', `B[${3 + c.v}]`)} + ${ink('blue', `A[${r.v * 3 + 2}]`)}·${ink('ochre', `B[${6 + c.v}]`)}\n       = ${a.map((v, k) => `${v}·${b[k]}`).join(' + ')} = ${P[at]}`)
    })
  },
}

const pixels: Visual = {
  id: 'pixel-probe',
  episode: 17,
  after: 'Finally add T · background to every pixel',
  title: 'Follow one pixel through the loop',
  text: 'Drag the three splats and the probe. The table is what the inner loop does at the probed pixel.',
  mount(s) {
    const canvas = s.canvas()
    const layer = s.overlay(canvas)
    layer.innerHTML = '<g class="art"></g><g class="handles"></g>'
    const n = 40
    const plane = new Plane(s, layer, [0, n], [0, n], { yDown: true })
    const colors: Vec3[] = [[0.85, 0.2, 0.15], [0.15, 0.4, 0.85], [0.95, 0.72, 0.1]]
    const names = ['red', 'blue', 'ochre']
    const centers: Vec2[] = [[14, 15], [24, 18], [18, 26]]
    const shapes = [[7, 3, 0.5], [4, 6, 0.3], [5, 5, 0]]
    let probe: Vec2 = [19.5, 19.5]
    centers.forEach((_, i) => plane.handle(`${names[i]} splat`, rgb(colors[i]), () => centers[i], (p) => (centers[i] = p)))
    plane.handle('Probe', 'var(--ink)', () => probe, (p) => (probe = [Math.min(n - 1, Math.floor(p[0])) + 0.5, Math.min(n - 1, Math.floor(p[1])) + 0.5]))
    const opacity = s.slider('Opacity', { min: 0.05, max: 1, value: 0.8 })
    const order = s.choice('Nearest', ['Red', 'Blue', 'Yellow'])
    const boxes = s.toggle('Bounding boxes', true)
    const show = s.readout()
    s.draw(() => {
      const splats: Splat[] = centers.map((mean, i) => {
        const [sx, sy, t] = shapes[i]
        const [u, v, c, k] = [1 / sx ** 2, 1 / sy ** 2, Math.cos(t), Math.sin(t)]
        return { mean, conic: [u * c * c + v * k * k, (u - v) * k * c, u * k * k + v * c * c], radius: 3 * Math.max(sx, sy), color: colors[i], opacity: opacity.v, depth: (i - order.v + 3) % 3 }
      })
      paint(canvas, rasterize(splats, n, n, white).image)
      plane.begin()
      splats.forEach((p, i) => {
        if (!boxes.v) return
        const [x0, x1] = [p.mean[0] - p.radius, p.mean[0] + p.radius].map((v) => Math.min(n, Math.max(0, v)))
        const [y0, y1] = [p.mean[1] - p.radius, p.mean[1] + p.radius].map((v) => Math.min(n, Math.max(0, v)))
        plane.path([[x0, y0], [x1, y0], [x1, y1], [x0, y1]], { color: rgb(colors[i]), width: 1.5, dash: '5 4' }, true)
      })
      const [px, py] = [probe[0] - 0.5, probe[1] - 0.5]
      plane.path([[px, py], [px + 1, py], [px + 1, py + 1], [px, py + 1]], { color: 'var(--ink)', width: 2 }, true).end()
      let T = 1
      const sum: Vec3 = [0, 0, 0]
      const lines = [`pixel (${px}, ${py}), center (${probe[0]}, ${probe[1]})`, 'splat    exp(power)   α       T before   T after']
      for (let rank = 0; rank < 3; rank++) {
        const i = (order.v + rank) % 3
        const p = splats[i]
        const [dx, dy] = [probe[0] - p.mean[0], probe[1] - p.mean[1]]
        const g = Math.exp(-0.5 * (p.conic[0] * dx * dx + p.conic[2] * dy * dy) - p.conic[1] * dx * dy)
        const a = Math.min(MAX_ALPHA, p.opacity * g)
        const before = T
        if (a >= MIN_ALPHA) {
          colors[i].forEach((c, k) => (sum[k] += c * a * T))
          T *= 1 - a
        }
        lines.push(`${ink(names[i], ['red', 'blue', 'yellow'][i].padEnd(7))}  ${num(g, 3)}        ${num(a, 3)}   ${num(before, 3)}      ${a < MIN_ALPHA ? 'skipped' : num(T, 3)}`)
      }
      lines.push(`color = (${sum.map((v) => num(v + T)).join(', ')})   including T · white`)
      show(lines.join('\n'))
    })
  },
}

const outlines = (plane: Plane, splats: Splat[]) => {
  plane.begin()
  for (const p of splats) {
    const [a, b, c] = p.conic
    const det = a * c - b * b
    if (det <= 0) continue
    const e = ellipseOf(c / det, -b / det, a / det)
    plane.ring(p.mean, e.long, e.short, e.angle, { color: 'var(--ink)', width: 1, fill: rgb(p.color), opacity: 0.5 })
  }
  plane.end()
}

function chart(stage: Stage, svg: SVGSVGElement, runs: { points: Vec2[]; color: string }[], marks: number[] = []) {
  const last = Math.max(200, ...runs.flatMap((r) => r.points.map((p) => p[0])))
  const plane = flatPlane(stage, svg, [0, last * 1.02], [8, 45])
  plane.begin()
  for (const y of [10, 20, 30, 40]) plane.path([[0, y], [last * 1.02, y]], { color: 'var(--rule)', width: 1 }).text([0, y], `${y} dB`, { color: 'var(--soft)', anchor: 'start' }, [2, -3])
  for (const m of marks) plane.path([[m, 8], [m, 45]], { color: 'var(--ochre)', width: 1, dash: '3 4' })
  for (const r of runs) if (r.points.length > 1) plane.path(r.points, { color: r.color, width: 2.5 })
  plane.end()
}

function trainer2d(mode: 'color' | 'shape' | 'densify') {
  return (s: Stage) => {
    const photo = s.canvas('Photo')
    const result = s.canvas('Render')
    const shapes = s.svg('The blobs (1σ)')
    s.newRow()
    const graph = s.svg('Quality: PSNR over the steps')
    const side = 64
    const plane = new Plane(s, shapes, [0, side], [0, side], { yDown: true })
    const count = s.slider('Blobs at start', { min: 20, max: 250, value: mode === 'densify' ? 60 : 150, step: 10, digits: 0 })
    const target = sampleTarget(side, side)
    const options = { gradThreshold: 2e-5, sizeThreshold: 3, minOpacity: 0.02, maxCount: 400 }
    let rng = mulberry32(2)
    let blobs = initBlobs(count.v, side, side, rng)
    let adam = new Adam(blobs.params.length)
    let stats = newStats(blobs.count)
    let steps = 0
    let points: Vec2[] = []
    let marks: number[] = []
    let picture: Image | null = null
    let started = count.v
    let running = false
    const restart = () => {
      rng = mulberry32(2)
      blobs = initBlobs(count.v, side, side, rng)
      adam = new Adam(blobs.params.length)
      stats = newStats(blobs.count)
      steps = 0
      points = []
      marks = []
      picture = null
      started = count.v
    }
    const play = s.button('Train', () => {
      running = !running
      play.textContent = running ? 'Pause' : 'Train'
    })
    const advance = () => {
      const r = forwardBackward(blobs, target, white)
      if (mode === 'color') {
        for (let i = 0; i < blobs.count; i++) {
          for (let k = RED; k <= BLOB_OPACITY; k++) blobs.params[i * 9 + k] -= 200 * r.grads[i * 9 + k]
        }
      } else adam.step(blobs.params, r.grads, LEARNING_RATES)
      steps++
      picture = r.image
      if (steps % 5 === 1) points.push([steps, psnr(r.loss)])
      if (mode !== 'densify') return
      trackStats(stats, r.splatGrads)
      if (add.v && steps % 100 === 0 && steps <= 1000) {
        ;({ blobs, adam } = densify(blobs, adam, stats, options, rng))
        stats = newStats(blobs.count)
        marks.push(steps)
      }
    }
    s.button('One step', advance)
    s.button('Start over', restart)
    const add = mode === 'densify' ? s.toggle('Densify every 100 steps', true) : { v: false }
    const show = s.readout()
    s.tick(() => {
      if (!running) return
      const end = performance.now() + 12
      do advance()
      while (performance.now() < end)
      s.redraw()
    })
    s.draw(() => {
      if (started !== count.v) restart()
      paint(photo, target)
      const splats = toSplats(blobs)
      paint(result, picture ?? rasterize(splats, side, side, white).image)
      outlines(plane, splats)
      chart(s, graph, [{ points, color: 'var(--blue)' }], marks)
      const learned = { color: 'colors and opacities only, centers and shapes stay put', shape: 'all 9 numbers of every blob, with Adam', densify: 'all 9 numbers, and the number of blobs' }[mode]
      show(`step ${steps}   ${blobs.count} blobs   ${points.length ? `PSNR ${num(points[points.length - 1][1], 1)} dB` : 'press Train to start'}\nlearning: ${learned}`)
    })
  }
}

const learnColors: Visual = {
  id: 'learn-colors',
  episode: 18,
  after: 'Plain gradient descent: params[j]',
  title: 'Watch colors being learned',
  text: 'This runs the training loop you will write. The blobs can change color and opacity but can\'t move, so the picture stays rough.',
  mount: trainer2d('color'),
}

const learnShape: Visual = {
  id: 'learn-shape',
  episode: 19,
  after: 'Adam (episode 11). Per-slot learning rates',
  title: 'Now they can move and stretch',
  text: 'The same picture, with every number free to change. Watch blobs turn into long ones along the stick and the hill line.',
  mount: trainer2d('shape'),
}

const densifyVisual: Visual = {
  id: 'densify',
  episode: 20,
  after: 'Why the position gradient: a blob whose center keeps being pulled hard',
  title: 'Add blobs where detail is missing',
  text: 'Start with 60 blobs. At every dashed line some are cloned, split or removed. Then start over with densifying off and compare.',
  mount: trainer2d('densify'),
}

const viewer: Visual = {
  id: 'viewer',
  episode: 21,
  after: 'It returns the Splat and also the intermediate values',
  title: 'The three stages of a render',
  text: 'The same 1,060 Gaussians as centers, as projected ellipses and as the blended picture. Drag to orbit and change the distance.',
  mount(s) {
    const canvas = s.canvas()
    const layer = s.overlay(canvas)
    layer.innerHTML = '<g class="art"></g>'
    const view = orbit(s, canvas, { distance: 4, yaw: 0.7, pitch: 0.35 })
    const stage = s.choice('Show', ['Centers', 'Ellipses', 'Blended'], 1)
    const far = s.slider('Distance', { min: 1.2, max: 14, value: 4, step: 0.1, digits: 1 })
    const show = s.readout()
    s.draw(() => {
      view.distance = far.v
      const camera = view.camera(240, 200)
      const began = performance.now()
      const result = render(trainedSpheres(), camera, white)
      const time = performance.now() - began
      const blank = { ...result.raster.image, data: new Float64Array(240 * 200 * 3).fill(1) }
      paint(canvas, stage.v === 2 ? result.raster.image : blank)
      const seen = result.projected.filter((p) => p.visible)
      layer.setAttribute('viewBox', '0 0 240 200')
      layer.querySelector('.art')!.innerHTML =
        stage.v === 2
          ? ''
          : seen
              .sort((a, b) => b.splat.depth - a.splat.depth)
              .map(({ splat: p }) => {
                if (stage.v === 0) return `<circle cx="${p.mean[0].toFixed(1)}" cy="${p.mean[1].toFixed(1)}" r="1" fill="${rgb(p.color)}"/>`
                const [a, b, c] = p.conic
                const det = a * c - b * b
                const e = ellipseOf(c / det, -b / det, a / det)
                return `<ellipse rx="${e.long.toFixed(2)}" ry="${e.short.toFixed(2)}" transform="translate(${p.mean[0].toFixed(1)} ${p.mean[1].toFixed(1)}) rotate(${((e.angle * 180) / Math.PI).toFixed(0)})" fill="${rgb(p.color)}" fill-opacity="${Math.min(0.9, p.opacity).toFixed(2)}" stroke="#000" stroke-opacity=".35" stroke-width=".25"/>`
              })
              .join('')
      const widths = seen.map(({ splat: p }) => 1 / Math.sqrt(Math.max(p.conic[0], p.conic[2])))
      widths.sort((a, b) => a - b)
      show(`${seen.length} of ${result.projected.length} Gaussians in view\nrender ${num(time, 0)} ms at 240 × 200\nmedian narrow σ on screen: ${widths.length ? num(widths[widths.length >> 1]) : '–'} px\nthe 0.3 filter keeps it above ${num(Math.sqrt(0.3))} px`)
    })
  },
}

function trainer3d(mode: 'color' | 'shape' | 'densify') {
  return (s: Stage) => {
    const mine = s.canvas('Your view, never trained on')
    const truth = s.canvas('The real scene from there')
    s.newRow()
    const graph = s.svg('Quality of an unseen view: PSNR over the steps')
    const view = orbit(s, mine, { distance: 4, yaw: 0.7, pitch: 0.5 })
    const side = 48
    const cameras = orbitCameras(30, 4, side, [0.15, 0.5, -0.1])
    let targets: Image[] = []
    const fov = (50 * Math.PI) / 180
    const unseen: Camera = lookAt([2.2, 1.8, 2.6], [0, 0, 0], [0, 1, 0], fov, side, side)
    let unseenTarget: Image | null = null
    const options = { gradThreshold: 6e-6, sizeThreshold: 0.06, minOpacity: 0.01, maxCount: 900 }
    const rates = LEARNING_RATES_3D.map((lr, k) => (mode === 'color' && k >= 3 && k < 10 ? 0 : lr))
    const amount = mode === 'densify' ? 250 : 400
    let rng = mulberry32(5)
    let g: Gaussians = initRandom(amount, 1.2, rng)
    let adam = new Adam(g.params.length)
    let stats = newStats3D(g.count)
    let steps = 0
    let points: Vec2[] = []
    let marks: number[] = []
    let running = false
    const restart = () => {
      rng = mulberry32(5)
      g = initRandom(amount, 1.2, rng)
      adam = new Adam(g.params.length)
      stats = newStats3D(g.count)
      steps = 0
      points = []
      marks = []
    }
    const advance = () => {
      if (!targets.length) targets = cameras.map((c) => raytrace(c, SPHERES, white, 1))
      const v = Math.floor(rng() * cameras.length)
      const r = step3D(g, cameras[v], targets[v], white)
      adam.step(g.params, r.grads, rates)
      steps++
      if (mode === 'densify') {
        trackStats3D(stats, r.splatGrads, r.visible)
        if (steps % 200 === 0 && steps >= 400 && steps <= 2000) {
          ;({ g, adam } = densify3D(g, adam, stats, options, rng))
          stats = newStats3D(g.count)
          marks.push(steps)
        }
      }
      if (steps % 25 === 1) {
        unseenTarget ??= raytrace(unseen, SPHERES, white, 1)
        points.push([steps, psnr(mseLoss(render(g, unseen, white).raster.image, unseenTarget).loss)])
      }
    }
    const play = s.button('Train', () => {
      running = !running
      play.textContent = running ? 'Pause' : 'Train'
    })
    s.button('Start over', restart)
    const show = s.readout()
    s.tick(() => {
      if (!running) return
      const end = performance.now() + 22
      do advance()
      while (performance.now() < end)
      s.redraw()
    })
    s.draw(() => {
      const camera = view.camera(96, 96, fov)
      paint(mine, render(g, camera, white).raster.image)
      paint(truth, raytrace(camera, SPHERES, white, 1))
      chart(s, graph, [{ points, color: 'var(--blue)' }], marks)
      const solid = Array.from({ length: g.count }, (_, i) => sigmoid(row(g, i)[OPACITY])).filter((o) => o > 0.5).length
      let long = 0
      for (let i = 0; i < g.count; i++) {
        const r = row(g, i)
        const d = [r[SCALE], r[SCALE + 1], r[SCALE + 2]]
        if (Math.exp(Math.max(...d) - Math.min(...d)) > 2) long++
      }
      show(
        `step ${steps}   ${g.count} Gaussians   ${solid} more than half opaque\n${points.length ? `PSNR of the unseen view ${num(points[points.length - 1][1], 1)} dB` : 'press Train to start'}\n${mode === 'color' ? 'learning positions, colors, opacities; blobs stay round' : `learning all 14 numbers; ${long} blobs are 2+ times longer than thick`}`,
      )
    })
  }
}

const train3d: Visual = {
  id: 'train-3d-color',
  episode: 22,
  after: 'The position also changes the splat\'s shape (J depends on x, y, z)',
  title: 'Learn a 3D scene from 30 pictures',
  text: 'Press Train. The blobs start gray and random, and each step compares one of 30 training pictures. Drag the left picture to look from anywhere while it learns.',
  mount: trainer3d('color'),
}

const train3dShape: Visual = {
  id: 'train-3d-shape',
  episode: 23,
  after: 'Step 7 is the longest to write out',
  title: 'The same training, with shapes',
  text: 'Now scales and rotations learn too. Blobs stretch and flatten to fit, and the edges get sharper than in episode 22.',
  mount: trainer3d('shape'),
}

const train3dDensify: Visual = {
  id: 'train-3d-densify',
  episode: 24,
  after: 'Every 200 steps from step 400 to step 2000',
  title: 'The complete trainer',
  text: 'It starts with only 250 Gaussians. From step 400, every 200 steps it clones, splits and prunes. This is smaller than your version so it can run while you read.',
  mount: trainer3d('densify'),
}

const tiles: Visual = {
  id: 'tiles',
  episode: 25,
  after: 'Tiles. The GPU rasterizer splits the image',
  title: 'One sort for every tile',
  text: 'Each splat is listed once for every 16 × 16 tile its box touches. Drag the splats and watch the key list. After sorting, each tile\'s splats are next to each other, nearest first.',
  mount(s) {
    const svg = s.svg()
    const plane = new Plane(s, svg, [0, 64], [0, 48], { yDown: true })
    const centers: Vec2[] = [[14, 14], [36, 20], [48, 36]]
    const radii = [9, 11, 7]
    const names = ['red', 'blue', 'ochre']
    const depths = [3.1, 1.4, 2.2]
    centers.forEach((_, i) => plane.handle(`Splat ${'ABC'[i]}`, `var(--${names[i]})`, () => centers[i], (p) => (centers[i] = p)))
    const show = s.readout()
    s.draw(() => {
      const keys: { tile: number; splat: number }[] = []
      plane.begin()
      centers.forEach((c, i) => {
        for (let t = 0; t < 12; t++) {
          const [x, y] = [(t % 4) * 16, Math.floor(t / 4) * 16]
          if (c[0] + radii[i] > x && c[0] - radii[i] < x + 16 && c[1] + radii[i] > y && c[1] - radii[i] < y + 16) keys.push({ tile: t, splat: i })
        }
      })
      for (let t = 0; t < 12; t++) {
        const [x, y] = [(t % 4) * 16, Math.floor(t / 4) * 16]
        const n = keys.filter((k) => k.tile === t).length
        plane.path([[x, y], [x + 16, y], [x + 16, y + 16], [x, y + 16]], { color: 'var(--faint)', width: 1, fill: 'var(--green)', opacity: n * 0.16 }, true)
        plane.text([x, y], String(t), { color: 'var(--soft)', anchor: 'start' }, [5, 16])
      }
      centers.forEach((c, i) => {
        const r = radii[i]
        plane.blob(c, r / 3, r / 3, 0, `var(--${names[i]})`, 0.9)
        plane.path([[c[0] - r, c[1] - r], [c[0] + r, c[1] - r], [c[0] + r, c[1] + r], [c[0] - r, c[1] + r]], { color: `var(--${names[i]})`, width: 1.5, dash: '5 4' }, true)
      })
      plane.end()
      keys.sort((a, b) => a.tile - b.tile || depths[a.splat] - depths[b.splat])
      const lists = new Map<number, string>()
      for (const k of keys) lists.set(k.tile, (lists.get(k.tile) ?? '') + ink(names[k.splat], 'ABC'[k.splat]))
      const text = [...lists].map(([tile, list]) => `tile ${String(tile).padStart(2)}: ${list}`)
      const lines: string[] = []
      for (let i = 0; i < text.length; i += 4) lines.push(text.slice(i, i + 4).join('   '))
      show(`depth: ${centers.map((_, i) => `${ink(names[i], 'ABC'[i])} ${depths[i]}`).join('  ')}   3 splats became ${keys.length} keys\n${lines.join('\n')}`)
    })
  },
}

export const construction = [rowMajor, pixels, learnColors, learnShape, densifyVisual, viewer, train3d, train3dShape, train3dDensify, tiles]
