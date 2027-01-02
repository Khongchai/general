import { add, axisAngleToQuat, covariance3, cross, length, mul3, mulVec3, normalize, quatToMat3, scale, sub, transpose3, type Mat3, type Vec2, type Vec3 } from '../engine/math.ts'
import { cameraCenter, type Camera } from '../engine/camera.ts'
import { gaussianRandom, mulberry32 } from '../engine/optim.ts'
import { beside, ellipseOf, ink, num, orbit, Plane, rows, size, Space, vec, type Visual } from '../kit.ts'

const paper: Visual = {
  id: 'paper-camera',
  episode: 6,
  after: 'First subtract the eye, which gives the arrow from the camera',
  title: 'World to camera, on a flat sheet of paper',
  text: 'A camera on paper has two directions: right and forward. Drag the eye and the point, and turn the camera. The numbers say how far right and how far ahead the point is.',
  mount(s) {
    const world = s.svg('On the paper (world)')
    const seen = s.svg('Measured from the camera')
    const plane = new Plane(s, world, [-1, 11], [-1, 11])
    const own = new Plane(s, seen, [-9, 9], [-6, 12])
    let eye: Vec2 = [4, 3]
    let p: Vec2 = [6, 8]
    const near = (q: Vec2): Vec2 => [Math.round(q[0] * 2) / 2, Math.round(q[1] * 2) / 2]
    plane.handle('Point', 'var(--plum)', () => p, (q) => (p = near(q)))
    plane.handle('Eye', 'var(--ink)', () => eye, (q) => (eye = near(q)))
    const turn = s.slider('Turn', { min: -180, max: 180, value: 0, step: 5, digits: 0, unit: '°' })
    const aim = s.toggle('Aim at the point')
    const show = s.readout()
    s.draw(() => {
      const arrow: Vec2 = [p[0] - eye[0], p[1] - eye[1]]
      if (aim.v && Math.hypot(...arrow) > 0.01) turn.v = (Math.atan2(-arrow[0], arrow[1]) * 180) / Math.PI
      const t = (turn.v * Math.PI) / 180
      const right: Vec2 = [Math.cos(t), Math.sin(t)]
      const forward: Vec2 = [-Math.sin(t), Math.cos(t)]
      const c: Vec2 = [right[0] * arrow[0] + right[1] * arrow[1], forward[0] * arrow[0] + forward[1] * arrow[1]]
      plane.begin().grid()
      const corner: Vec2 = [eye[0] + right[0] * c[0], eye[1] + right[1] * c[0]]
      plane.path([eye, corner], { color: 'var(--red)', width: 2, dash: '5 4' }).path([corner, p], { color: 'var(--blue)', width: 2, dash: '5 4' })
      plane.path([eye, p], { color: 'var(--plum)', width: 2 })
      plane.arrow(eye, [eye[0] + 2.4 * right[0], eye[1] + 2.4 * right[1]], { color: 'var(--red)', label: 'right' })
      plane.arrow(eye, [eye[0] + 2.4 * forward[0], eye[1] + 2.4 * forward[1]], { color: 'var(--blue)', label: 'forward' })
      plane.text(eye, 'eye', {}, [-14, 20]).text(p, 'point', { color: 'var(--plum)' }, [0, -14]).end()
      own.begin().grid()
      own.path([[0, 0], [c[0], 0]], { color: 'var(--red)', dash: '5 4' }).path([[c[0], 0], c], { color: 'var(--blue)', dash: '5 4' })
      own.arrow([0, 0], [2.4, 0], { color: 'var(--red)' }).arrow([0, 0], [0, 2.4], { color: 'var(--blue)' })
      own.dot(c, { color: 'var(--plum)', width: 7 }).dot([0, 0]).text([0, 0], 'eye', {}, [-16, 18]).end()
      const R = [...right, ...forward]
      const tr = [-(right[0] * eye[0] + right[1] * eye[1]), -(forward[0] * eye[0] + forward[1] * eye[1])]
      const say = `${num(Math.abs(c[0]))} ${c[0] < 0 ? 'left' : 'right'}, ${num(Math.abs(c[1]))} ${c[1] < 0 ? 'behind' : 'ahead'}`
      show(
        `point − eye = ${vec(p, 1)} − ${vec(eye, 1)} = ${ink('plum', vec(arrow, 1))}\n${ink('plum', say)}\n` +
          beside('R = ', rows(R, 2, 2, ['red', 'blue']), `   R · (point − eye) = ${vec(c)}\n   t = −R · eye      = ${vec(tr)}`),
      )
    })
  },
}

const objects: { center: Vec3; half: Vec3; color: string }[] = [
  { center: [0, 0.5, 0], half: [0.5, 0.5, 0.5], color: 'var(--red)' },
  { center: [2.2, 0.4, -1.6], half: [0.4, 0.4, 0.4], color: 'var(--blue)' },
  { center: [-2, 1, -1], half: [0.4, 1, 0.4], color: 'var(--ochre)' },
]

const lookAtAim: Visual = {
  id: 'look-at',
  episode: 6,
  after: 'This puts the target in the center of the picture',
  title: 'How look-at aims',
  text: 'The camera has one R. While aiming is on, look-at overwrites it after every move. Untick it and move the target: R stays as it was, so the target leaves the cross. The arrow marked up (world) never turns with the camera.',
  mount(s) {
    const world = s.svg('The scene from outside')
    const picture = s.svg('What the camera sees')
    const [outside, inside] = [new Space(world), new Space(picture)]
    const view = orbit(s, world, { distance: 14, yaw: 1.2, pitch: 0.42, center: [0.5, 0.7, 1] })
    const axes = ['x', 'y', 'z']
    const start = { target: [0, 0.5, 0], eye: [3, 2, 5] }
    const target = axes.map((a, i) => s.slider(`Target ${a}`, { min: i === 1 ? 0 : -3, max: 3, value: start.target[i], step: 0.1, digits: 1 }))
    const eye = axes.map((a, i) => s.slider(`Eye ${a}`, { min: i === 1 ? 0.2 : -6, max: 6, value: start.eye[i], step: 0.1, digits: 1 }))
    const aim = s.toggle('Keep aiming', true)
    objects.forEach((o, i) => s.button(['Red box', 'Blue box', 'Tower'][i], () => o.center.forEach((v, k) => (target[k].v = v))))
    const show = s.readout()
    let R: Mat3 = [1, 0, 0, 0, -1, 0, 0, 0, -1]
    const scenery = (space: Space) => {
      space.floor(7)
      const far = [...objects].sort((a, b) => length(sub(b.center, space.eye)) - length(sub(a.center, space.eye)))
      for (const o of far) space.solid((x, y, z) => [o.center[0] + x * o.half[0], o.center[1] + y * o.half[1], o.center[2] + z * o.half[2]], o.color)
    }
    s.draw(() => {
      const e = eye.map((c) => c.v) as Vec3
      const p = target.map((c) => c.v) as Vec3
      const line = sub(p, e)
      const side = cross(line, [0, 1, 0])
      const lost = length(side) < 1e-6
      if (aim.v && !lost) {
        const forward = normalize(line)
        const right = normalize(side)
        R = [...right, ...cross(forward, right), ...forward] as Mat3
      }
      const camera = view.camera(...size(world))
      outside.begin(camera, cameraCenter(camera))
      scenery(outside)
      outside.path([e, p], { color: 'var(--ink)', width: 1.5, dash: '6 5' })
      const axis = (k: number) => add(e, scale([R[k * 3], R[k * 3 + 1], R[k * 3 + 2]], 1.7))
      outside.arrow(e, axis(0), 'var(--red)', 'right').arrow(e, axis(1), 'var(--ochre)', 'down').arrow(e, axis(2), 'var(--blue)', 'forward')
      outside.arrow(e, add(e, [0, 1.7, 0]), 'var(--ink)', 'up (world)')
      outside.dot(p, 'var(--ink)', 'target').dot(e, 'var(--ink)', 'eye').end()
      const [w, h] = size(picture)
      const t = scale(mulVec3(R, e), -1)
      const f = h / 2 / Math.tan(0.45)
      const own: Camera = { R, t, fx: f, fy: f, cx: w / 2, cy: h / 2, width: w, height: h }
      inside.begin(own, e)
      scenery(inside)
      inside.dot(p, 'var(--ink)', '', 6)
      inside.out.push(`<path d="M${w / 2 - 26} ${h / 2}h16m20 0h16M${w / 2} ${h / 2 - 26}v16m0 20v16" stroke="var(--ink)" stroke-width="2"/>`)
      inside.end()
      const seen = add(mulVec3(R, p), t)
      const aimed = aim.v && !lost
      const how = (formula: string, row: number) => (aimed ? formula : `row ${row} of R, unchanged`).padEnd(23)
      const centered = Math.hypot(seen[0], seen[1]) < 0.005 && seen[2] > 0
      show(
        `up      = the world's up, chosen    ${vec([0, 1, 0])}\nforward = ${how('normalize(target − eye)', 3)}   ${ink('blue', vec([R[6], R[7], R[8]]))}\nright   = ${how('normalize(forward × up)', 1)}   ${ink('red', vec([R[0], R[1], R[2]]))}\ndown    = ${how('forward × right', 2)}   ${ink('ochre', vec([R[3], R[4], R[5]]))}\nt       = −R · eye                  ${vec(t)}\nR · target + t = ${vec(seen)}   ${aim.v && lost ? 'The eye is straight above or below: right has no direction.' : centered ? 'aimed: x and y are 0' : 'not aimed at the target'}`,
      )
    })
  },
}

const pinhole: Visual = {
  id: 'pinhole',
  episode: 6,
  after: 'The small triangle (sides f and h) and the big one',
  title: 'Two triangles with the same angles',
  text: 'Seen from the side. Push the point away and the height h on the image plane shrinks. Move the image plane to zoom.',
  mount(s) {
    const svg = s.svg()
    const plane = new Plane(s, svg, [-0.6, 10.6], [-3.6, 3.6])
    let p: Vec2 = [6, 2.4]
    plane.handle('Point', 'var(--plum)', () => p, (q) => (p = [Math.max(0.6, Math.round(q[0] * 10) / 10), Math.round(q[1] * 10) / 10]))
    const f = s.slider('f', { min: 0.5, max: 4, value: 2, step: 0.1, digits: 1 })
    const show = s.readout()
    s.draw(() => {
      const h = (f.v * p[1]) / p[0]
      const edge = 1.5
      plane.begin()
      plane.path([[0, 0], [10.6, (edge / f.v) * 10.6], [10.6, (-edge / f.v) * 10.6]], { fill: 'var(--blue)', opacity: 0.08 }, true)
      plane.path([[0, 0], [p[0], 0], p], { fill: 'var(--plum)', opacity: 0.18 }, true)
      plane.path([[0, 0], [f.v, 0], [f.v, h]], { fill: 'var(--red)', opacity: 0.45 }, true)
      plane.path([[0, 0], [10.6, 0]], { color: 'var(--faint)', width: 1 })
      plane.path([[f.v, -edge], [f.v, edge]], { color: 'var(--blue)', width: 3 })
      plane.path([[0, 0], p], { color: 'var(--soft)', width: 1.5 }).path([[p[0], 0], p], { color: 'var(--plum)', width: 2 })
      plane.path([[f.v, 0], [f.v, h]], { color: 'var(--red)', width: 5 }).dot([0, 0])
      plane.text([0, 0], 'camera', { anchor: 'start' }, [-6, p[1] > 0 ? 24 : -12]).text([f.v, h / 2], 'h', { anchor: 'end' }, [-8, 5])
      plane.text([p[0], p[1] / 2], 'y', { color: 'var(--plum)', anchor: 'start' }, [9, 5]).text([f.v, edge], 'image plane', { color: 'var(--blue)' }, [0, -9]).end()
      const fov = (2 * Math.atan(edge / f.v) * 180) / Math.PI
      show(
        `h / f = y / z\n${ink('red', 'h')} = f · y / z = ${num(f.v, 1)} · ${num(p[1], 1)} / ${num(p[0], 1)} = ${ink('red', num(h))}\nfield of view = 2 · atan(${edge} / ${num(f.v, 1)}) = ${num(fov, 0)}°   ${Math.abs(h) > edge ? 'The point is outside the picture.' : ''}`,
      )
    })
  },
}

const bell: Visual = {
  id: 'bell',
  episode: 7,
  after: 'Beyond 3σ it\'s about 1% and renderers ignore it',
  title: 'The bell curve',
  text: 'Change the width σ and the center μ. The strip below is the same function shown as darkness, which is one row of a blob.',
  mount(s) {
    const svg = s.svg()
    const plane = new Plane(s, svg, [-8, 8], [-0.32, 1.12], { equal: false })
    const sigma = s.slider('σ', { min: 0.3, max: 3, value: 1.5, step: 0.1, digits: 1 })
    const mu = s.slider('μ', { min: -4, max: 4, value: 0, step: 0.1, digits: 1 })
    const at = s.slider('x', { min: -8, max: 8, value: 3, step: 0.1, digits: 1 })
    const show = s.readout()
    s.draw(() => {
      const g = (x: number) => Math.exp(-0.5 * ((x - mu.v) / sigma.v) ** 2)
      plane.begin()
      for (const k of [3, 2, 1]) {
        const points: Vec2[] = Array.from({ length: 41 }, (_, i) => mu.v + sigma.v * k * (i / 20 - 1)).map((x) => [x, g(x)])
        plane.path([[mu.v - k * sigma.v, 0], ...points, [mu.v + k * sigma.v, 0]], { fill: 'var(--blue)', opacity: 0.14 }, true)
        plane.text([mu.v + k * sigma.v, 0], `${k}σ`, { color: 'var(--soft)' }, [0, 16])
      }
      plane.path([[-8, 0], [8, 0]], { color: 'var(--faint)', width: 1 }).curve(g, { color: 'var(--blue)', width: 3 })
      plane.path([[at.v, 0], [at.v, g(at.v)]], { color: 'var(--red)', dash: '5 4' }).dot([at.v, g(at.v)], { color: 'var(--red)' })
      const [a, b] = [plane.pixel([-8, -0.16]), plane.pixel([8, -0.3])]
      const n = 120
      for (let i = 0; i < n; i++) {
        const x = -8 + (16 * (i + 0.5)) / n
        plane.raw(`<rect x="${a[0] + ((b[0] - a[0]) * i) / n}" y="${a[1]}" width="${(b[0] - a[0]) / n + 0.5}" height="${b[1] - a[1]}" fill="var(--ink)" fill-opacity="${g(x).toFixed(3)}"/>`)
      }
      plane.end()
      const k = (at.v - mu.v) / sigma.v
      show(`(x − μ) / σ = (${num(at.v, 1)} − ${num(mu.v, 1)}) / ${num(sigma.v, 1)} = ${num(k)}\n${ink('red', `g(x) = exp(−½ · ${num(k)}²) = ${num(g(at.v), 3)}`)}${Math.abs(k) > 3 ? '   beyond 3σ: ignored' : ''}`)
    })
  },
}

const stretch: Visual = {
  id: 'stretched-blob',
  episode: 7,
  after: 'To get A, B and C, multiply out',
  title: 'Two widths and an angle make a matrix',
  text: 'Shape the blob and watch Σ and the conic. Drag the probe to read the blob\'s strength at one spot.',
  mount(s) {
    const svg = s.svg()
    const plane = new Plane(s, svg, [-8, 8], [-5.5, 5.5])
    const sx = s.slider('σₓ', { min: 0.4, max: 3, value: 2.4, step: 0.1, digits: 1 })
    const sy = s.slider('σ_y', { min: 0.4, max: 3, value: 0.9, step: 0.1, digits: 1 })
    const angle = s.slider('θ', { min: -90, max: 90, value: 30, step: 1, digits: 0, unit: '°' })
    let probe: Vec2 = [3, 1]
    plane.handle('Probe', 'var(--red)', () => probe, (p) => (probe = [Math.round(p[0] * 10) / 10, Math.round(p[1] * 10) / 10]))
    const show = s.readout()
    s.draw(() => {
      const t = (angle.v * Math.PI) / 180
      const [c, n] = [Math.cos(t), Math.sin(t)]
      const [u, v] = [1 / sx.v ** 2, 1 / sy.v ** 2]
      const [A, B, C] = [u * c * c + v * n * n, (u - v) * n * c, u * n * n + v * c * c]
      const [p, q] = [sx.v ** 2, sy.v ** 2]
      const cov = [p * c * c + q * n * n, (p - q) * n * c, (p - q) * n * c, p * n * n + q * c * c]
      const [dx, dy] = probe
      const power = -0.5 * (A * dx * dx + C * dy * dy) - B * dx * dy
      plane.begin().grid().blob([0, 0], sx.v, sy.v, t, 'var(--blue)')
      for (const k of [1, 2, 3]) plane.ring([0, 0], k * sx.v, k * sy.v, t, { color: 'var(--ink)', width: 1, dash: '3 4' })
      plane.arrow([0, 0], [sx.v * c, sx.v * n], { color: 'var(--ochre)', label: 'σₓ' }).arrow([0, 0], [-sy.v * n, sy.v * c], { color: 'var(--green)', label: 'σ_y' }).end()
      show(
        beside('Σ = ', rows(cov, 2), '   conic = ', rows([A, B, B, C], 2, 3), '   = [[A, B], [B, C]]') +
          `\npower = −½ (A dx² + C dy²) − B dx dy = ${num(power, 3)}\n${ink('red', `g(${num(dx, 1)}, ${num(dy, 1)}) = exp(power) = ${num(Math.exp(power), 3)}`)}`,
      )
    })
  },
}

const backward: Visual = {
  id: 'sigma-backward',
  episode: 7,
  after: 'Not every symmetric matrix is a valid covariance',
  title: 'From Σ back to a size',
  text: 'Now choose the three numbers of Σ directly. The square root of each eigenvalue is the length of one axis.',
  mount(s) {
    const svg = s.svg()
    const plane = new Plane(s, svg, [-9, 9], [-6, 6])
    const a = s.slider('a', { min: -1, max: 9, value: 5, step: 0.1, digits: 1 })
    const b = s.slider('b', { min: -5, max: 5, value: 2, step: 0.1, digits: 1 })
    const c = s.slider('c', { min: -1, max: 9, value: 2, step: 0.1, digits: 1 })
    const show = s.readout()
    s.draw(() => {
      const mid = (a.v + c.v) / 2
      const det = a.v * c.v - b.v * b.v
      const root = Math.sqrt(Math.max(0, mid * mid - det))
      const [l1, l2] = [mid + root, mid - root]
      const valid = a.v > 0 && det > 1e-9
      plane.begin().grid()
      if (valid) {
        const e = ellipseOf(a.v, b.v, c.v)
        const [k, n] = [Math.cos(e.angle), Math.sin(e.angle)]
        plane.ring([0, 0], 3 * e.long, 3 * e.long, 0, { color: 'var(--red)', width: 1.5, dash: '5 5' })
        plane.blob([0, 0], e.long, e.short, e.angle, 'var(--blue)')
        plane.arrow([0, 0], [e.long * k, e.long * n], { color: 'var(--ochre)', label: '√λ₁' }).arrow([0, 0], [-e.short * n, e.short * k], { color: 'var(--green)', label: '√λ₂' })
      } else plane.text([0, 0], 'No blob has this Σ', { color: 'var(--red)' }, [0, -14])
      plane.end()
      const roots = (l: number) => (l > 0 ? num(Math.sqrt(l)) : 'none')
      show(
        beside('Σ = ', rows([a.v, b.v, b.v, c.v], 2, 1), `   mid = ${num(mid)}   det = ${num(det)}\n   λ = mid ± √(mid² − det) = ${ink('ochre', num(l1))} and ${ink('green', num(l2))}`) +
          `\naxes: ${ink('ochre', roots(l1))} and ${ink('green', roots(l2))}   ${valid ? ink('red', `radius = 3 √λ₁ = ${num(3 * Math.sqrt(l1))}`) : ink('red', 'A variance can\'t be negative or 0, so this is not a covariance.')}`,
      )
    })
  },
}

const tangent: Visual = {
  id: 'tangent',
  episode: 8,
  after: 'Perspective divides by z, which no matrix does',
  title: 'A curve, replaced by its tangent',
  text: 'The blue curve is the pixel u = f · x / z as depth changes. Near the blob\'s center the red straight line is almost the same. Far from it, it is not.',
  mount(s) {
    const svg = s.svg()
    const plane = new Plane(s, svg, [0.4, 9], [-20, 260], { equal: false })
    const z0 = s.slider('Depth z₀', { min: 1, max: 8, value: 3, step: 0.1, digits: 1 })
    const spread = s.slider('Blob depth σ', { min: 0.1, max: 1.5, value: 0.4, step: 0.05 })
    const show = s.readout()
    s.draw(() => {
      const k = 100
      const u = (z: number) => k / z
      const slope = -k / z0.v ** 2
      const line = (z: number) => u(z0.v) + slope * (z - z0.v)
      const [lo, hi] = [Math.max(0.4, z0.v - 2 * spread.v), z0.v + 2 * spread.v]
      plane.begin()
      plane.path([[lo, -20], [hi, -20], [hi, 260], [lo, 260]], { fill: 'var(--ochre)', opacity: 0.2 }, true)
      plane.path([[0.4, 0], [9, 0]], { color: 'var(--faint)', width: 1 }).curve(u, { color: 'var(--blue)', width: 3 }).curve(line, { color: 'var(--red)', dash: '7 4' })
      plane.dot([z0.v, u(z0.v)], { width: 6 }).text([z0.v, 0], 'z₀', {}, [0, 17]).text([(lo + hi) / 2, 245], 'the blob is in here', { color: 'var(--ochre)' }).end()
      show(
        `u = 100 · x / z with x = 1\nat z₀ = ${num(z0.v, 1)}:  u = ${num(u(z0.v), 1)},  slope ∂u/∂z = −100 / z₀² = ${num(slope, 2)}\nat the near edge, z = ${num(lo)}:\n  curve ${ink('blue', num(u(lo), 1))}   tangent ${ink('red', num(line(lo), 1))}   off by ${num(Math.abs(u(lo) - line(lo)), 1)} px`,
      )
    })
  },
}

const projection: Visual = {
  id: 'project-blob',
  episode: 8,
  after: 'J is 2×3, so the result is 2×2',
  title: 'The formula against the real projection',
  text: 'The dots are 1,500 points of the 3D blob, each projected exactly. The rings are 1σ, 2σ and 3σ of J W Σ Wᵀ Jᵀ. Bring the blob close to see the approximation fail.',
  mount(s) {
    const svg = s.svg()
    const plane = new Plane(s, svg, [-160, 160], [-110, 110], { yDown: true })
    const sides = ['s₁', 's₂', 's₃'].map((n, i) => s.slider(n, { min: 0.05, max: 1, value: [0.6, 0.2, 0.2][i], step: 0.05 }))
    const turn = s.slider('Turn', { min: -90, max: 90, value: 35, step: 1, digits: 0, unit: '°' })
    const x = s.slider('x', { min: -3, max: 3, value: 0.5, step: 0.1, digits: 1 })
    const z = s.slider('Depth z', { min: 1.5, max: 10, value: 5, step: 0.1, digits: 1 })
    const show = s.readout()
    const rng = mulberry32(2)
    const samples = Array.from({ length: 1500 }, () => [gaussianRandom(rng), gaussianRandom(rng), gaussianRandom(rng)] as Vec3)
    s.draw(() => {
      const f = 200
      const scales = sides.map((c) => c.v) as Vec3
      const q = axisAngleToQuat([0.25, 1, 0.5], (turn.v * Math.PI) / 180)
      const R = quatToMat3(q)
      const center: Vec3 = [x.v, 0, z.v]
      const J: Mat3 = [f / z.v, 0, (-f * x.v) / z.v ** 2, 0, f / z.v, 0, 0, 0, 0]
      const cov = mul3(mul3(J, covariance3(scales, q)), transpose3(J))
      const e = ellipseOf(cov[0], cov[1], cov[4])
      const mean: Vec2 = [(f * x.v) / z.v, 0]
      plane.begin().grid(20, false)
      let d = ''
      for (const n of samples) {
        const p = add(center, mulVec3(R, [n[0] * scales[0], n[1] * scales[1], n[2] * scales[2]]))
        if (p[2] < 0.2) continue
        const at = plane.pixel([(f * p[0]) / p[2], (f * p[1]) / p[2]])
        d += `M${at[0].toFixed(1)} ${at[1].toFixed(1)}h.1`
      }
      plane.raw(`<path d="${d}" stroke="var(--blue)" stroke-width="2.6" stroke-linecap="round" stroke-opacity=".55"/>`)
      for (const k of [1, 2, 3]) plane.ring(mean, k * e.long, k * e.short, e.angle, { color: 'var(--red)', width: 2 })
      plane.end()
      show(
        beside('J = ', rows(J.slice(0, 6), 3, 1), '   Σ_2D = ', rows([cov[0], cov[1], cov[3], cov[4]], 2, 1)) +
          `\nσ on screen: ${num(e.long, 1)} and ${num(e.short, 1)} px\nwith the 0.3 filter: ${num(Math.sqrt(e.long ** 2 + 0.3), 2)} and ${num(Math.sqrt(e.short ** 2 + 0.3), 2)} px`,
      )
    })
  },
}

export const cameras = [paper, lookAtAim, pinhole, bell, stretch, backward, tangent, projection]

