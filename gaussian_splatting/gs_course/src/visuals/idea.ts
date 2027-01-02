import { OPACITY, row, SCALE, SH } from '../engine/gaussians.ts'
import { createImage, type Image } from '../engine/image.ts'
import { sampleTarget } from '../engine/fit2d.ts'
import { gaussianRandom, mulberry32, psnr, sigmoid } from '../engine/optim.ts'
import { rasterize } from '../engine/raster.ts'
import { C0, render } from '../engine/render3d.ts'
import { ink, num, orbit, paint, Plane, type Visual } from '../kit.ts'
import { copyGaussians, errorOf, trainedSpheres, white } from './shared.ts'

const blobScene: Visual = {
  id: 'blob-scene',
  episode: 1,
  after: 'There are no surfaces, no triangles and no neural network',
  title: 'A scene made of blobs',
  text: 'These four balls are 1,060 blobs, trained with the code from episode 24. Shrink the blobs to see them one by one, and drag the picture to walk around it.',
  mount(s) {
    const canvas = s.canvas()
    const view = orbit(s, canvas, { distance: 3, yaw: 0.7, pitch: 0.35 })
    const size = s.slider('Blob size', { min: 0.08, max: 1, value: 1 })
    const solid = s.slider('Opacity', { min: 0.05, max: 1, value: 1 })
    const note = s.note()
    s.draw(() => {
      const g = copyGaussians(trainedSpheres())
      for (let i = 0; i < g.count; i++) {
        const r = row(g, i)
        for (let k = 0; k < 3; k++) r[SCALE + k] += Math.log(size.v)
        const o = sigmoid(r[OPACITY]) * solid.v
        r[OPACITY] = Math.log(o / (1 - Math.min(o, 0.999999)))
      }
      paint(canvas, render(g, view.camera(230, 190), white).raster.image)
      note(size.v > 0.8 ? 'At full size the blobs overlap enough to look like solid surfaces.' : 'Between the blobs there is nothing. The list of blobs is the whole scene.')
    })
  },
}

const oneByOne: Visual = {
  id: 'one-by-one',
  episode: 1,
  after: 'GPUs are very good at drawing millions of small, soft, transparent shapes',
  title: 'Draw the blobs one at a time',
  text: 'Move the slider to add blobs in depth order. Then pick an order that ignores depth and see what goes wrong.',
  mount(s) {
    const canvas = s.canvas()
    const view = orbit(s, canvas, { distance: 3, yaw: 0.9, pitch: 0.3 })
    const total = trainedSpheres().count
    const share = s.slider('Blobs drawn', { min: 0, max: total, value: 260, step: 1, digits: 0 })
    const order = s.choice('Order', ['Nearest first', 'Farthest first', 'As stored'])
    const note = s.note()
    s.draw(() => {
      const camera = view.camera(230, 190)
      const splats = render(trainedSpheres(), camera, white).projected.map((p) => p.splat)
      const ranks = splats.map((_, i) => i)
      if (order.v < 2) ranks.sort((a, b) => splats[a].depth - splats[b].depth)
      if (order.v === 1) ranks.reverse()
      const drawn = ranks.slice(0, Math.round(share.v)).map((i, k) => ({ ...splats[i], depth: k }))
      paint(canvas, rasterize(drawn, camera.width, camera.height, white).image)
      note(
        order.v === 0
          ? 'Nearest first: each blob takes its share of the light that is left, and the ones behind get the rest.'
          : order.v === 1
            ? 'Farthest first with the same blending rule: blobs at the back take the light first, so the far side shows through the front.'
            : 'The file order has nothing to do with depth, so near and far blobs are mixed at random.',
      )
    })
  },
}

function blur(image: Image, radius: number): Image {
  if (radius < 0.3) return image
  const { width, height } = image
  const reach = Math.ceil(radius * 2.5)
  const weights = Array.from({ length: 2 * reach + 1 }, (_, i) => Math.exp(-0.5 * ((i - reach) / radius) ** 2))
  const pass = (from: Image, dx: number, dy: number) => {
    const out = createImage(width, height)
    for (let y = 0; y < height; y++)
      for (let x = 0; x < width; x++) {
        let sum = 0
        for (let i = -reach; i <= reach; i++) {
          const [px, py] = [x + i * dx, y + i * dy]
          if (px < 0 || py < 0 || px >= width || py >= height) continue
          const w = weights[i + reach]
          sum += w
          for (let k = 0; k < 3; k++) out.data[(y * width + x) * 3 + k] += w * from.data[(py * width + px) * 3 + k]
        }
        for (let k = 0; k < 3; k++) out.data[(y * width + x) * 3 + k] /= sum
      }
    return out
  }
  return pass(pass(image, 1, 0), 0, 1)
}

const quality: Visual = {
  id: 'quality',
  episode: 2,
  after: 'To check a trained scene honestly',
  title: 'What the quality numbers mean',
  text: 'Damage the render on purpose and watch the three scores. The right picture shows the difference to the photo, 3 times brighter.',
  mount(s) {
    const photo = s.canvas('Photo')
    const damaged = s.canvas('Render')
    const gap = s.canvas('Difference')
    const soft = s.slider('Blur', { min: 0, max: 5, value: 1.2, step: 0.1, digits: 1, unit: ' px' })
    const noise = s.slider('Noise', { min: 0, max: 0.4, value: 0.05 })
    const bright = s.slider('Brightness', { min: -0.3, max: 0.3, value: 0 })
    const show = s.readout()
    const target = sampleTarget(96, 96)
    s.draw(() => {
      const rng = mulberry32(4)
      const image = blur(target, soft.v)
      const out = createImage(96, 96)
      const diff = createImage(96, 96)
      for (let i = 0; i < out.data.length; i++) {
        out.data[i] = Math.min(1, Math.max(0, image.data[i] + bright.v + noise.v * gaussianRandom(rng)))
        diff.data[i] = 3 * Math.abs(out.data[i] - target.data[i])
      }
      paint(photo, target)
      paint(damaged, out)
      paint(gap, diff)
      const { mse, l1 } = errorOf(out, target)
      const db = psnr(mse)
      const verdict = mse === 0 ? 'identical' : db < 20 ? 'rough' : db < 25 ? 'getting close' : db < 30 ? 'good' : 'hard to tell apart'
      show(
        `MSE  = average of (render − photo)²   = ${num(mse, 5)}\nPSNR = 10 · log₁₀(1 / MSE)           = ${mse === 0 ? '∞' : num(db, 1)} dB   ${ink('blue', verdict)}\nL1   = average of |render − photo|   = ${num(l1, 4)}`,
      )
    })
  },
}

const groups = [
  { name: 'x y z', from: 0, count: 3, color: 'blue', text: 'The center. Used as it is.' },
  { name: 'nx ny nz', from: 3, count: 3, color: 'soft', text: 'Unused. Always written as 0.' },
  { name: 'f_dc_0..2', from: 6, count: 3, color: 'red', text: 'Degree-0 color. Color = 0.5 + C0 · value.' },
  { name: 'f_rest_0..44', from: 9, count: 45, color: 'ochre', text: 'Color that changes with direction. Our sphere scene was trained without these, so they are 0 here.' },
  { name: 'opacity', from: 54, count: 1, color: 'teal', text: 'Stored as a logit. Opacity = sigmoid(value).' },
  { name: 'scale_0..2', from: 55, count: 3, color: 'plum', text: 'Stored as a logarithm. Size = exp(value).' },
  { name: 'rot_0..3', from: 58, count: 4, color: 'green', text: 'A quaternion, w first. Divide by its length before use.' },
]

const fileBytes: Visual = {
  id: 'file-bytes',
  episode: 13,
  after: 'After the header comes the binary body',
  title: 'One splat, 62 numbers',
  text: 'Each square is one 4-byte number of a splat. Pick a group to see what is stored and what the renderer turns it into.',
  mount(s) {
    const svg = s.svg()
    const group = s.choice('', groups.map((g) => g.name), 5)
    const which = s.slider('Splat', { min: 0, max: trainedSpheres().count - 1, value: 120, step: 1, digits: 0 })
    const show = s.readout()
    svg.addEventListener('click', (e) => {
      const at = (e.target as Element).getAttribute('data-group')
      if (!at) return
      group.v = Number(at)
      s.redraw()
    })
    s.draw(() => {
      const r = row(trainedSpheres(), which.v)
      const width = svg.clientWidth
      const columns = width > 420 ? 16 : 12
      const lines = Math.ceil(62 / columns)
      const cell = Math.min(width / columns, svg.clientHeight / lines)
      let out = ''
      groups.forEach((g, gi) => {
        for (let i = g.from; i < g.from + g.count; i++) {
          const x = (i % columns) * cell + (width - columns * cell) / 2
          const y = Math.floor(i / columns) * cell
          out += `<rect data-group="${gi}" x="${x + 1.5}" y="${y + 1.5}" width="${cell - 3}" height="${cell - 3}" fill="var(--${g.color})" fill-opacity="${gi === group.v ? 1 : 0.28}"/>`
        }
      })
      svg.querySelector('.art')!.innerHTML = out
      const g = groups[group.v]
      const slots: Record<number, number[]> = { 0: [0, 1, 2], 2: [SH, SH + 1, SH + 2], 4: [OPACITY], 5: [SCALE, SCALE + 1, SCALE + 2], 6: [6, 7, 8, 9] }
      const stored = slots[group.v]?.map((k) => r[k]) ?? [0, 0, 0]
      const q = Math.hypot(...stored)
      const used =
        group.v === 2 ? stored.map((v) => 0.5 + C0 * v) : group.v === 4 ? stored.map(sigmoid) : group.v === 5 ? stored.map(Math.exp) : group.v === 6 ? stored.map((v) => v / q) : stored
      const line = (v: number[]) => v.map((x) => num(x, 3).padStart(7)).join(' ')
      show(
        `${ink(g.color, g.name)}   numbers ${g.from} to ${g.from + g.count - 1}, bytes ${g.from * 4} to ${(g.from + g.count) * 4 - 1}\nstored  ${line(stored)}${group.v === 3 ? ' ...' : ''}\nused as ${line(used)}${group.v === 3 ? ' ...' : ''}\n${g.text}`,
      )
    })
  },
}

const capture: Visual = {
  id: 'capture',
  episode: 14,
  after: '1. Capture. 60–150 photos walking around a textured object',
  title: 'Which parts do the photos see?',
  text: 'You look down on an object with cameras around it. The color of its edge shows how many photos see each part. SfM needs at least 2 to find a patch, and more is better.',
  mount(s) {
    const svg = s.svg()
    const plane = new Plane(s, svg, [-3.3, 3.3], [-2.9, 2.9])
    const count = s.slider('Photos', { min: 1, max: 40, value: 9, step: 1, digits: 0 })
    const arc = s.slider('Arc walked', { min: 20, max: 360, value: 200, step: 5, digits: 0, unit: '°' })
    const note = s.note()
    const outline = (t: number): [number, number] => {
      const r = 1 + 0.22 * Math.cos(3 * t)
      return [r * Math.cos(t), r * Math.sin(t)]
    }
    s.draw(() => {
      const n = count.v
      const sweep = (arc.v * Math.PI) / 180
      const cameras = Array.from({ length: n }, (_, i) => {
        const t = -Math.PI / 2 + sweep * (arc.v === 360 ? i / n : n === 1 ? 0 : i / (n - 1) - 0.5)
        return [2.5 * Math.cos(t), 2.5 * Math.sin(t)] as [number, number]
      })
      plane.begin()
      const parts = 120
      let blind = 0
      let weak = 0
      plane.path(Array.from({ length: parts }, (_, i) => outline((i / parts) * 2 * Math.PI)), { fill: 'var(--faint)', opacity: 0.25 }, true)
      for (const c of cameras) {
        const l = Math.hypot(...c)
        const [fx, fy] = [-c[0] / l, -c[1] / l]
        plane.path([c, [c[0] + 0.42 * fx - 0.2 * fy, c[1] + 0.42 * fy + 0.2 * fx], [c[0] + 0.42 * fx + 0.2 * fy, c[1] + 0.42 * fy - 0.2 * fx]], { fill: 'var(--blue)', opacity: 0.75 }, true)
      }
      for (let i = 0; i < parts; i++) {
        const t = (i / parts) * 2 * Math.PI
        const [a, b] = [outline(t), outline(t + (2 * Math.PI) / parts)]
        const normal = [b[1] - a[1], a[0] - b[0]]
        const l = Math.hypot(...normal)
        const seen = cameras.filter((c) => {
          const d = [c[0] - a[0], c[1] - a[1]]
          return (d[0] * normal[0] + d[1] * normal[1]) / (l * Math.hypot(...d)) > 0.3
        }).length
        if (seen === 0) blind++
        else if (seen === 1) weak++
        plane.path([a, b], { color: seen === 0 ? 'var(--red)' : seen === 1 ? 'var(--ochre)' : 'var(--green)', width: seen > 1 ? 5 + Math.min(6, seen) : 6 })
      }
      plane.end()
      const pct = (v: number) => `${Math.round((v / parts) * 100)}%`
      note(`${ink('red', pct(blind))} seen by no photo, ${ink('ochre', pct(weak))} by only one, ${ink('green', pct(parts - blind - weak))} by two or more.`)
    })
  },
}

const names = ['x', 'y', 'z', 'nx', 'ny', 'nz', 'f_dc_0', 'f_dc_1', 'f_dc_2', ...Array.from({ length: 45 }, (_, i) => `f_rest_${i}`), 'opacity', 'scale_0', 'scale_1', 'scale_2', 'rot_0', 'rot_1', 'rot_2', 'rot_3']

const byteOffset: Visual = {
  id: 'byte-offset',
  episode: 15,
  after: 'The header ends at the first end_header',
  title: 'Find one number in the file',
  text: 'Pick a splat and a property. The reader jumps straight to its 4 bytes, because every row has the same length.',
  mount(s) {
    const svg = s.svg()
    const splat = s.slider('Splat i', { min: 0, max: 5, value: 2, step: 1, digits: 0 })
    const property = s.slider('Property p', { min: 0, max: 61, value: 54, step: 1, digits: 0 })
    const show = s.readout()
    s.draw(() => {
      const [w, h] = [svg.clientWidth, svg.clientHeight]
      const line = Math.min(40, h / 8)
      const left = 62
      const unit = (w - left - 8) / 62
      let out = `<rect x="${left}" y="4" width="${w - left - 8}" height="${line - 10}" fill="var(--faint)" fill-opacity=".35"/><text x="${left + 10}" y="${line / 2 + 4}" fill="var(--ink)">text header … end_header</text>`
      for (let i = 0; i < 6; i++) {
        const y = (i + 1) * line + 4
        out += `<text x="${left - 8}" y="${y + line / 2}" text-anchor="end" fill="var(--soft)">row ${i}</text><rect x="${left}" y="${y}" width="${unit * 62}" height="${line - 8}" fill="var(--blue)" fill-opacity="${i < splat.v ? 0.45 : 0.14}"/>`
        if (i === splat.v)
          out += `<rect x="${left}" y="${y}" width="${unit * property.v}" height="${line - 8}" fill="var(--ochre)" fill-opacity=".6"/><rect x="${left + unit * property.v}" y="${y - 3}" width="${Math.max(unit, 5)}" height="${line - 2}" fill="var(--red)"/>`
      }
      svg.querySelector('.art')!.innerHTML = out
      const at = (splat.v * 62 + property.v) * 4
      show(
        `offset = bodyStart + (${ink('blue', 'i · 62')} + ${ink('ochre', 'p')}) · 4\n       = bodyStart + (${ink('blue', `${splat.v} · 62`)} + ${ink('ochre', String(property.v))}) · 4\n       = bodyStart + ${at}\nfile.readFloatLE(bodyStart + ${at})   → ${ink('red', names[property.v])} of splat ${splat.v}`,
      )
    })
  },
}

export const idea = [blobScene, oneByOne, quality, fileBytes, capture, byteOffset]

