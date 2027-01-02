import { normalize, type Vec2, type Vec3 } from '../engine/math.ts'
import { shBasis } from '../engine/render3d.ts'
import { Adam, sigmoid } from '../engine/optim.ts'
import { forwardBackward, type Blobs } from '../engine/fit2d.ts'
import { rasterize } from '../engine/raster.ts'
import { toSplats } from '../engine/fit2d.ts'
import { cameraCenter } from '../engine/camera.ts'
import { createImage } from '../engine/image.ts'
import { flatPlane, ink, num, orbit, paint, Plane, rgb, size, vec, type Stage, type Visual } from '../kit.ts'
import { white } from './shared.ts'

const palette: { name: string; color: Vec3 }[] = [
  { name: 'red', color: [1, 0, 0] },
  { name: 'blue', color: [0, 0, 1] },
  { name: 'yellow', color: [1, 0.8, 0] },
]

const light: Visual = {
  id: 'light-left',
  episode: 9,
  after: 'Going front to back means you can stop once T is tiny',
  title: 'Who gets the light',
  text: 'You look from the left. The band is the light still left, T. Each splat takes its α of whatever reaches it.',
  mount(s) {
    const svg = s.svg()
    const alphas = palette.map((p, i) => s.slider(`α ${p.name}`, { min: 0, max: 0.99, value: [0.5, 0.5, 0][i] }))
    let order = [0, 1, 2]
    s.button('Swap the first two', () => (order = [order[1], order[0], order[2]]))
    s.button('Swap the last two', () => (order = [order[0], order[2], order[1]]))
    const show = s.readout()
    s.draw(() => {
      const [w, h] = size(svg)
      const left = w * 0.14
      const gap = (w * 0.6) / 3
      const full = Math.min(h * 0.62, 190)
      const middle = h / 2
      let out = `<text x="${left / 2}" y="${middle + 5}" text-anchor="middle" fill="var(--ink)">eye</text>`
      const lines = ['splat     α      T before   share = α·T']
      let T = 1
      let x = left
      const sum: Vec3 = [0, 0, 0]
      for (const i of order) {
        const a = alphas[i].v
        const band = full * T
        out += `<rect x="${x}" y="${middle - band / 2}" width="${gap}" height="${band}" fill="var(--ochre)" fill-opacity=".38"/><text x="${x + gap / 2}" y="${middle + full / 2 + 20}" text-anchor="middle" fill="var(--soft)">T = ${num(T)}</text>`
        out += `<rect x="${x + gap - 11}" y="${middle - full / 2 - 12}" width="22" height="${full + 24}" fill="${rgb(palette[i].color)}" fill-opacity="${a}" stroke="${rgb(palette[i].color)}"/>`
        const share = a * T
        palette[i].color.forEach((c, k) => (sum[k] += c * share))
        lines.push(`${palette[i].name.padEnd(8)}  ${num(a)}   ${num(T, 3)}      ${num(share, 3)}`)
        T *= 1 - a
        x += gap
      }
      out += `<rect x="${x}" y="${middle - (full * T) / 2}" width="${gap * 0.5}" height="${full * T}" fill="var(--ochre)" fill-opacity=".38"/><text x="${x + gap * 0.5 + 6}" y="${middle + 5}" fill="var(--soft)">white</text>`
      for (let k = 0; k < 3; k++) sum[k] += T
      out += `<rect x="${w - w * 0.12}" y="${middle - full / 4}" width="${w * 0.1}" height="${full / 2}" fill="${rgb(sum)}" stroke="var(--faint)"/><text x="${w - w * 0.07}" y="${middle + full / 4 + 20}" text-anchor="middle" fill="var(--ink)">pixel</text>`
      svg.querySelector('.art')!.innerHTML = out
      lines.push(`white     –      ${num(T, 3)}      ${num(T, 3)}`)
      show(`${lines.join('\n')}\npixel color = ${vec(sum)}`)
    })
  },
}

function ball(canvas: HTMLCanvasElement, camera: ReturnType<ReturnType<typeof orbit>['camera']>, color: (side: Vec3) => Vec3, page: Vec3) {
  const n = camera.width
  const image = createImage(n, n)
  const eye = cameraCenter(camera)
  const R = camera.R
  for (let y = 0; y < n; y++)
    for (let x = 0; x < n; x++) {
      const [a, b] = [(x + 0.5 - n / 2) / (n * 0.44), (y + 0.5 - n / 2) / (n * 0.44)]
      const r = a * a + b * b
      const at = (y * n + x) * 3
      if (r > 1) {
        image.data.set(page, at)
        continue
      }
      const c = -Math.sqrt(1 - r)
      const side: Vec3 = [R[0] * a + R[3] * b + R[6] * c, R[1] * a + R[4] * b + R[7] * c, R[2] * a + R[5] * b + R[8] * c]
      image.data.set(color(side), at)
    }
  paint(canvas, image)
  return eye
}

function pageColor(stage: Stage): Vec3 {
  const probe = getComputedStyle(stage.root).getPropertyValue('--page-rgb').split(' ').map(Number)
  return [probe[0] / 255, probe[1] / 255, probe[2] / 255]
}

const harmonics: Visual = {
  id: 'sh-sliders',
  episode: 10,
  after: 'The 0.5 means stored zeros give middle gray',
  title: 'One blob, seen from every side',
  text: 'Each spot on this ball has the color the blob shows to someone standing on that side. The four sliders are its stored red, green and blue coefficient, kept equal to make grays. Drag to walk around.',
  mount(s) {
    const canvas = s.canvas()
    const view = orbit(s, canvas, { yaw: 0.5, pitch: 0.2 })
    const names = ['sh₀', 'sh₁ (y)', 'sh₂ (z)', 'sh₃ (x)']
    const c = names.map((n, i) => s.slider(n, { min: -1.5, max: 1.5, value: [0, 0, 0, 0.5][i], step: 0.05 }))
    const show = s.readout()
    s.draw(() => {
      const camera = view.camera(150, 150)
      const value = (d: Vec3) => shBasis(1, d).reduce((sum, b, i) => sum + b * c[i].v, 0.5)
      const eye = ball(
        canvas,
        camera,
        (side) => {
          const v = Math.max(0, value([-side[0], -side[1], -side[2]]))
          return [v, v, v]
        },
        pageColor(s),
      )
      const d = normalize([-eye[0], -eye[1], -eye[2]])
      const b = shBasis(1, d)
      show(
        `you look along d = ${vec(d)}\ncolor = 0.5 + C0·sh₀ − C1·y·sh₁ + C1·z·sh₂ − C1·x·sh₃\n      = 0.5 ${c.map((k, i) => `${b[i] * k.v < 0 ? '−' : '+'} ${num(Math.abs(b[i] * k.v), 3)}`).join(' ')} = ${ink('blue', num(Math.max(0, value(d)), 3))}\nThat is the spot in the middle of the ball.`,
      )
    })
  },
}

const highlight: Visual = {
  id: 'sh-degrees',
  episode: 10,
  after: 'With degree 3 and three colors that\'s 48 numbers per blob',
  title: 'What each degree adds',
  text: 'The left ball is the look we want: blue, with a bright highlight on one side. The right ball is the closest match with the basis functions up to the chosen degree.',
  mount(s) {
    const want = s.canvas('Wanted')
    const have = s.canvas('Stored')
    const view = orbit(s, want, { yaw: 0.5, pitch: 0.3 })
    const degree = s.choice('Degree', ['0', '1', '2', '3'], 3)
    const sharp = s.slider('Highlight sharpness', { min: 1, max: 30, value: 6, step: 1, digits: 0 })
    const show = s.readout()
    const toward = normalize([0.7, 0.5, 0.6])
    s.draw(() => {
      const look = (side: Vec3): Vec3 => {
        const k = Math.max(0, side[0] * toward[0] + side[1] * toward[1] + side[2] * toward[2]) ** sharp.v
        return [0.1 + 0.9 * k, 0.3 + 0.7 * k, 0.75 + 0.25 * k]
      }
      const size = (degree.v + 1) ** 2
      const sums = Array.from({ length: size }, () => [0, 0, 0])
      const n = 1200
      for (let i = 0; i < n; i++) {
        const y = 1 - (2 * (i + 0.5)) / n
        const r = Math.sqrt(1 - y * y)
        const t = i * Math.PI * (3 - Math.sqrt(5))
        const d: Vec3 = [r * Math.cos(t), y, r * Math.sin(t)]
        const c = look(d)
        shBasis(degree.v, d).forEach((b, k) => c.forEach((v, j) => (sums[k][j] += ((v - 0.5) * b * 4 * Math.PI) / n)))
      }
      const fit = (d: Vec3): Vec3 => {
        const out: Vec3 = [0.5, 0.5, 0.5]
        shBasis(degree.v, d).forEach((b, k) => sums[k].forEach((v, j) => (out[j] += b * v)))
        return out.map((v) => Math.max(0, v)) as Vec3
      }
      const camera = view.camera(120, 120)
      const page = pageColor(s)
      ball(want, camera, look, page)
      ball(have, camera, fit, page)
      show(`degree ${degree.v}: ${size} function${size > 1 ? 's' : ''} × 3 colors = ${ink('blue', `${size * 3} numbers`)} per blob`)
    })
  },
}

const descent: Visual = {
  id: 'descent',
  episode: 11,
  after: 'lr is the learning rate. Example',
  title: 'Gradient descent, step by step',
  text: 'L(w) = (w − 3)². Press step and see where w goes. Then try lr = 0.4, 0.9 and 1.1.',
  mount(s) {
    const svg = s.svg()
    const plane = new Plane(s, svg, [-3, 9], [-4, 34], { equal: false })
    const lr = s.slider('lr', { min: 0.02, max: 1.15, value: 0.1, step: 0.01 })
    let path = [0]
    const step = () => {
      const w = path[path.length - 1]
      if (Math.abs(w) < 1e4) path.push(w - lr.v * 2 * (w - 3))
    }
    s.button('Step', step)
    s.button('10 steps', () => Array.from({ length: 10 }, step))
    s.button('Start over', () => (path = [0]))
    const show = s.readout()
    s.draw(() => {
      const L = (w: number) => (w - 3) ** 2
      const w = path[path.length - 1]
      const slope = 2 * (w - 3)
      plane.begin().path([[-3, 0], [9, 0]], { color: 'var(--faint)', width: 1 }).curve(L, { color: 'var(--blue)', width: 3 })
      if (path.length > 1) plane.path(path.slice(-25).map((v) => [v, L(v)] as Vec2), { color: 'var(--ochre)', width: 1.5 })
      for (const v of path.slice(-25)) plane.dot([v, L(v)], { color: 'var(--ochre)', width: 3.5 })
      plane.curve((x) => (Math.abs(x - w) < 1.3 ? L(w) + slope * (x - w) : NaN), { color: 'var(--red)' }).dot([w, L(w)], { color: 'var(--red)', width: 7 })
      plane.text([3, 0], '3', {}, [0, 17]).end()
      show(
        `step ${path.length - 1}:  w = ${num(w, 3)}   L = ${num(L(w), 3)}\n${ink('red', `slope L′(w) = 2 (w − 3) = ${num(slope, 3)}`)}\nnext w = ${num(w, 3)} − ${num(lr.v)} · ${num(slope, 3)} = ${num(w - lr.v * slope, 3)}${lr.v > 1 ? '   each step overshoots further' : ''}`,
      )
    })
  },
}

const sigmoidVisual: Visual = {
  id: 'sigmoid',
  episode: 11,
  after: 'Why not store opacity directly and clamp it',
  title: 'A curve that never gets stuck',
  text: 'Compare the sigmoid with a clamp. Move w far out: the clamp\'s slope is exactly 0 there, the sigmoid\'s only gets small.',
  mount(s) {
    const svg = s.svg()
    const plane = new Plane(s, svg, [-10, 10], [-0.15, 1.18], { equal: false })
    const w = s.slider('w', { min: -10, max: 10, value: 2, step: 0.1, digits: 1 })
    const show = s.readout()
    s.draw(() => {
      const p = sigmoid(w.v)
      const d = p * (1 - p)
      const clamp = (x: number) => Math.min(1, Math.max(0, 0.5 + x / 4))
      plane.begin().path([[-10, 0], [10, 0]], { color: 'var(--faint)', width: 1 }).path([[-10, 1], [10, 1]], { color: 'var(--faint)', width: 1 })
      plane.curve(clamp, { color: 'var(--ochre)', width: 2, dash: '6 4' }).curve(sigmoid, { color: 'var(--blue)', width: 3 })
      plane.curve((x) => (Math.abs(x - w.v) < 2.2 ? p + d * (x - w.v) : NaN), { color: 'var(--red)' }).dot([w.v, p], { color: 'var(--red)', width: 7 })
      plane.text([-7.5, 1], 'fully solid', { color: 'var(--soft)' }, [0, -8]).text([7.5, 0], 'fully transparent', { color: 'var(--soft)' }, [0, 18]).end()
      const flat = Math.abs(w.v) > 2
      show(
        `${ink('blue', 'sigmoid')}  σ(${num(w.v, 1)}) = ${num(p, 4)}   slope σ(1 − σ) = ${d < 0.001 ? d.toExponential(1).replace('-', '−') : num(d, 4)}\n${ink('ochre', 'clamp')}    value ${num(clamp(w.v), 4)}   slope = ${flat ? '0   stuck: no gradient to learn from' : '0.25'}\nlogit(${num(p, 4)}) = ln(p / (1 − p)) = ${num(w.v, 1)}`,
      )
    })
  },
}

const central: Visual = {
  id: 'central-difference',
  episode: 11,
  after: 'Going the same distance to both sides cancels',
  title: 'Measure a slope from two points',
  text: 'L(w) = w³ near w = 1, where the exact slope is 3. Shrink h and compare the two ways of measuring.',
  mount(s) {
    const svg = s.svg()
    const plane = new Plane(s, svg, [-0.2, 2.2], [-1.5, 6], { equal: false })
    const h = s.slider('h', { min: 0.01, max: 0.9, value: 0.6 })
    const show = s.readout()
    s.draw(() => {
      const L = (x: number) => x ** 3
      const [a, b] = [1 - h.v, 1 + h.v]
      const one = (L(b) - 1) / h.v
      const two = (L(b) - L(a)) / (2 * h.v)
      plane.begin().path([[-1, 0], [3, 0]], { color: 'var(--faint)', width: 1 }).curve(L, { color: 'var(--blue)', width: 3 })
      plane.curve((x) => 1 + 3 * (x - 1), { color: 'var(--ink)', width: 1.5, dash: '4 4' })
      plane.curve((x) => 1 + one * (x - 1), { color: 'var(--ochre)' }).curve((x) => L(a) + two * (x - a), { color: 'var(--red)' })
      plane.dot([a, L(a)], { color: 'var(--red)', label: 'w − h' }).dot([1, 1], { label: 'w' }).dot([b, L(b)], { color: 'var(--red)', label: 'w + h' }).end()
      show(
        `exact slope                        3\n${ink('ochre', `one-sided (L(w+h) − L(w)) / h      ${num(one, 4)}   off by ${num(one - 3, 4)} = 3h + h²`)}\n${ink('red', `central   (L(w+h) − L(w−h)) / 2h   ${num(two, 4)}   off by ${num(two - 3, 4)} = h²`)}`,
      )
    })
  },
}

const adamVisual: Visual = {
  id: 'adam',
  episode: 11,
  after: 'One correction is needed. Both averages start at 0',
  title: 'Gradient descent against Adam',
  text: 'The loss is 50 times steeper in y than in x, like a position next to a color. Raise plain descent\'s lr until it breaks, then compare the two paths.',
  mount(s) {
    const svg = s.svg()
    const plane = new Plane(s, svg, [-5, 5], [-3, 3], { equal: true })
    const plain = s.slider('lr, plain', { min: 0.001, max: 0.021, value: 0.018, step: 0.001, digits: 3 })
    const rate = s.slider('lr, Adam', { min: 0.02, max: 0.5, value: 0.15, step: 0.01 })
    const steps = s.slider('Steps', { min: 0, max: 150, value: 40, step: 1, digits: 0 })
    const show = s.readout()
    s.draw(() => {
      const grad = (x: number, y: number) => [2 * x, 100 * y]
      const loss = (p: ArrayLike<number>) => p[0] ** 2 + 50 * p[1] ** 2
      const start: Vec2 = [-4, 2]
      const a: Vec2[] = [start]
      const b: Vec2[] = [start]
      const params = Float64Array.from(start)
      const adam = new Adam(2)
      for (let i = 0; i < steps.v; i++) {
        const p = a[a.length - 1]
        const g = grad(...p)
        a.push([p[0] - plain.v * g[0], p[1] - plain.v * g[1]])
        adam.step(params, Float64Array.from(grad(params[0], params[1])), [rate.v])
        b.push([params[0], params[1]])
      }
      plane.begin()
      for (const k of [1, 4, 9, 16, 25, 50, 100, 200]) plane.ring([0, 0], Math.sqrt(k), Math.sqrt(k / 50), 0, { color: 'var(--faint)', width: 1 })
      plane.path(a, { color: 'var(--ochre)', width: 2 }).path(b, { color: 'var(--blue)', width: 3 })
      for (const p of a) plane.dot(p, { color: 'var(--ochre)', width: 2.5 })
      for (const p of b) plane.dot(p, { color: 'var(--blue)', width: 2.5 })
      plane.dot([0, 0], { color: 'var(--red)', label: 'lowest loss' }).dot(start, { label: 'start' }).end()
      show(
        `after ${steps.v} steps\n${ink('ochre', `plain  at ${vec(a[a.length - 1])}   loss ${num(loss(a[a.length - 1]), 3)}`)}${plain.v > 0.02 ? '   lr above 0.02: y runs away' : ''}\n${ink('blue', `Adam   at ${vec(b[b.length - 1])}   loss ${num(loss(b[b.length - 1]), 3)}`)}`,
      )
    })
  },
}

const slots = [
  { name: 'x', index: 0, min: 4, max: 28, step: 0.1 },
  { name: 'y', index: 1, min: 4, max: 28, step: 0.1 },
  { name: 'log σₓ', index: 2, min: 0, max: 2.5, step: 0.02 },
  { name: 'log σ_y', index: 3, min: 0, max: 2.5, step: 0.02 },
  { name: 'θ', index: 4, min: -1.6, max: 1.6, step: 0.02 },
  { name: 'red', index: 5, min: 0, max: 1, step: 0.01 },
  { name: 'opacity logit', index: 8, min: -4, max: 5, step: 0.05 },
]

const slopeCheck: Visual = {
  id: 'slope-check',
  episode: 12,
  after: 'Every one of these is per pixel',
  title: 'One number of one blob, and its slope',
  text: 'Left is the photo, right is one blob trying to match it. Pick a number and move it. The red line is the slope the formulas give, and it always touches the real loss curve.',
  mount(s) {
    const photo = s.canvas('Photo')
    const mine = s.canvas('Render')
    s.newRow()
    const svg = s.svg('Loss while this one number changes')
    const which = s.choice('', slots.map((x) => x.name), 0)
    const value = s.slider('Value', { min: 0, max: 1, value: 0.45, step: 0.005 })
    s.button('10 steps of descent', () => {
      for (let i = 0; i < 10; i++) {
        adam.step(blob.params, forwardBackward(blob, target, white).grads, [0.4, 0.4, 0.04, 0.04, 0.05, 0.03, 0.03, 0.03, 0.08])
      }
      for (const x of slots) blob.params[x.index] = Math.min(x.max, Math.max(x.min, blob.params[x.index]))
      sync()
    })
    s.button('Start over', () => {
      blob.params.set(first)
      adam = new Adam(9)
      sync()
    })
    const show = s.readout()
    const make = (params: number[]): Blobs => ({ count: 1, params: Float64Array.from(params), depth: new Float64Array(1) })
    const target = rasterize(toSplats(make([18, 15, 1.9, 1.1, 0.6, 0.85, 0.2, 0.15, 3])), 32, 32, white).image
    const first = [13, 19, 1.3, 1.5, 0, 0.4, 0.5, 0.6, 1]
    const blob = make(first)
    let adam = new Adam(9)
    let chosen = 0
    const sync = () => {
      const x = slots[which.v]
      value.v = (blob.params[x.index] - x.min) / (x.max - x.min)
    }
    sync()
    s.draw(() => {
      const x = slots[which.v]
      if (chosen !== which.v) {
        chosen = which.v
        sync()
      } else if (Math.abs((blob.params[x.index] - x.min) / (x.max - x.min) - value.v) > 0.0026) blob.params[x.index] = x.min + value.v * (x.max - x.min)
      const now = forwardBackward(blob, target, white)
      const at = blob.params[x.index]
      const points: Vec2[] = []
      for (let i = 0; i <= 60; i++) {
        blob.params[x.index] = x.min + ((x.max - x.min) * i) / 60
        points.push([blob.params[x.index], forwardBackward(blob, target, white).loss])
      }
      blob.params[x.index] = at
      const top = Math.max(...points.map((p) => p[1]), now.loss) * 1.12
      const plane = flatPlane(s, svg, [x.min, x.max], [-0.06 * top, top])
      const slope = now.grads[x.index]
      const reach = (x.max - x.min) * 0.16
      plane.begin().path([[x.min, 0], [x.max, 0]], { color: 'var(--faint)', width: 1 }).path(points, { color: 'var(--blue)', width: 3 })
      plane.path([[at - reach, now.loss - slope * reach], [at + reach, now.loss + slope * reach]], { color: 'var(--red)', width: 2.5 }).dot([at, now.loss], { color: 'var(--red)', width: 6 }).end()
      paint(photo, target)
      paint(mine, now.image)
      const h = 1e-5
      blob.params[x.index] = at + h
      const up = forwardBackward(blob, target, white).loss
      blob.params[x.index] = at - h
      const down = forwardBackward(blob, target, white).loss
      blob.params[x.index] = at
      const sci = (v: number) => (v < 0 ? '−' : ' ') + Math.abs(v).toExponential(4).replace('-', '−')
      show(
        `${x.name} = ${num(at, 2)}   loss = ${num(now.loss, 5)}\n${ink('red', `slope from the formulas   ${sci(slope)}`)}\nslope from two renders    ${sci((up - down) / (2 * h))}\n${Math.abs(slope) < 1e-5 ? 'Almost flat: this number is as good as it gets right now.' : `Loss falls if ${x.name} goes ${slope > 0 ? 'down' : 'up'}.`}`,
      )
    })
  },
}

export const learning = [light, highlight, harmonics, descent, sigmoidVisual, central, adamVisual, slopeCheck]
