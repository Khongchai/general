import { add, axisAngleToQuat, cross, det2, dot, inverse2, length, mul2, mulVec3, normalize, quatToMat3, rotation2, scale, type Mat2, type Mat3, type Quat, type Vec2, type Vec3 } from '../engine/math.ts'
import { cameraCenter } from '../engine/camera.ts'
import { gaussianRandom, mulberry32 } from '../engine/optim.ts'
import { beside, calm, ink, num, orbit, Plane, rows, size, Space, vec, type Visual } from '../kit.ts'

const length3: Visual = {
  id: 'length-3d',
  episode: 3,
  after: 'floor:   diagonal² = x² + y²',
  title: 'Pythagoras, used twice',
  text: 'The first right triangle lies on the floor and gives the diagonal. The second stands on that diagonal and gives the length. Drag to turn the view.',
  mount(s) {
    const svg = s.svg()
    const space = new Space(svg)
    const view = orbit(s, svg, { distance: 13, yaw: 0.9, pitch: 0.45, center: [1.5, 1.6, -1.5] })
    const x = s.slider('x', { min: 0, max: 5, value: 2, step: 0.5, digits: 1 })
    const y = s.slider('y', { min: 0, max: 5, value: 3, step: 0.5, digits: 1 })
    const z = s.slider('z', { min: 0, max: 6, value: 6, step: 0.5, digits: 1 })
    const show = s.readout()
    const put = (a: number, b: number, c: number): Vec3 => [a, c, -b]
    s.draw(() => {
      const camera = view.camera(...size(svg))
      space.begin(camera, cameraCenter(camera)).floor(6)
      const [o, a, b, tip] = [put(0, 0, 0), put(x.v, 0, 0), put(x.v, y.v, 0), put(x.v, y.v, z.v)]
      space.path([o, a, b], { fill: 'var(--ochre)', opacity: 0.3 }, true)
      space.path([o, b, tip], { fill: 'var(--blue)', opacity: 0.25 }, true)
      space.path([o, a], { color: 'var(--red)', width: 3 })
      space.path([a, b], { color: 'var(--green)', width: 3 })
      space.path([o, b], { color: 'var(--ochre)', width: 3, dash: '7 5' })
      space.path([b, tip], { color: 'var(--plum)', width: 3 })
      space.arrow(o, tip, 'var(--blue)', '', 4)
      const mid = (p: Vec3, q: Vec3) => scale(add(p, q), 0.5)
      const tag = (p: Vec3, text: string, color: string) => {
        const q = space.pixel(p)
        if (q) space.out.push(`<text x="${q[0] + 7}" y="${q[1] + 4}" fill="var(--${color})">${text}</text>`)
      }
      tag(mid(o, a), 'x', 'red')
      tag(mid(a, b), 'y', 'green')
      tag(mid(b, tip), 'z', 'plum')
      tag(mid(o, b), 'diagonal', 'ochre')
      tag(mid(o, tip), 'length', 'blue')
      space.end()
      const floor = x.v ** 2 + y.v ** 2
      show(
        `${ink('ochre', 'diagonal²')} = ${num(x.v, 1)}² + ${num(y.v, 1)}² = ${num(floor, 2)}\n${ink('blue', 'length²')}   = ${num(floor, 2)} + ${num(z.v, 1)}² = ${num(floor + z.v ** 2, 2)}\n${ink('blue', 'length')}    = √${num(floor + z.v ** 2, 2)} = ${num(Math.sqrt(floor + z.v ** 2), 3)}`,
      )
    })
  },
}

const dotProduct: Visual = {
  id: 'dot-product',
  episode: 3,
  after: 'Lengths are never negative, so the sign comes from cos θ',
  title: 'The dot product as a reach',
  text: 'Drag the two arrow tips. The dot product divided by the length of b is how far a reaches along b.',
  mount(s) {
    const svg = s.svg()
    const plane = new Plane(s, svg, [-5, 5], [-3.6, 3.6])
    let a: Vec2 = [2, 3]
    let b: Vec2 = [4, 0]
    plane.handle('Tip of a', 'var(--blue)', () => a, (p) => (a = snap(p)))
    plane.handle('Tip of b', 'var(--ochre)', () => b, (p) => (b = snap(p)))
    const snap = (p: Vec2): Vec2 => [Math.round(p[0] * 4) / 4, Math.round(p[1] * 4) / 4]
    s.button('45° apart', () => ((a = [2, 2]), (b = [3, 0])))
    s.button('Perpendicular', () => ((a = [-1, 2]), (b = [4, 2])))
    s.button('Opposite sides', () => ((a = [-2, 2]), (b = [4, 0])))
    const show = s.readout()
    s.draw(() => {
      const [la, lb] = [Math.hypot(...a), Math.hypot(...b)]
      const d = a[0] * b[0] + a[1] * b[1]
      const reach = lb ? d / lb : 0
      const u: Vec2 = lb ? [b[0] / lb, b[1] / lb] : [1, 0]
      const foot: Vec2 = [u[0] * reach, u[1] * reach]
      const color = reach < 0 ? 'var(--red)' : 'var(--green)'
      plane.begin().grid()
      plane.path([[-8 * u[0], -8 * u[1]], [8 * u[0], 8 * u[1]]], { color: 'var(--faint)', width: 1, dash: '4 4' })
      plane.path([a, foot], { color: 'var(--soft)', width: 1.5, dash: '5 4' })
      plane.path([[0, 0], foot], { color, width: 9 })
      plane.arrow([0, 0], a, { color: 'var(--blue)', label: 'a' }).arrow([0, 0], b, { color: 'var(--ochre)', label: 'b' }).end()
      const cos = la && lb ? Math.min(1, Math.max(-1, d / (la * lb))) : 0
      show(
        `a · b = ${num(a[0])}·${num(b[0])} + ${num(a[1])}·${num(b[1])} = ${num(d)}\n|a| = ${num(la)}   |b| = ${num(lb)}\ncos θ = a · b / (|a| |b|) = ${num(cos, 3)}   →   θ = ${num((Math.acos(cos) * 180) / Math.PI, 1)}°\n${ink(reach < 0 ? 'red' : 'green', `reach of a along b = a · b / |b| = ${num(reach)}`)}`,
      )
    })
  },
}

const crossProduct: Visual = {
  id: 'cross-product',
  episode: 3,
  after: 'Two directions are perpendicular to a and b',
  title: 'The cross product stands at 90° to both',
  text: 'Change the angle between a and b. The length of a × b equals the area of the shaded shape.',
  mount(s) {
    const svg = s.svg()
    const space = new Space(svg)
    const view = orbit(s, svg, { distance: 11, yaw: 0.5, pitch: 0.5, center: [0, 0.6, 0] })
    const angle = s.slider('Angle a to b', { min: 0, max: 360, value: 70, step: 5, digits: 0, unit: '°' })
    const tilt = s.slider('Lift b', { min: -60, max: 60, value: 0, step: 5, digits: 0, unit: '°' })
    const swap = s.toggle('Swap: show b × a')
    const show = s.readout()
    s.draw(() => {
      const t = (angle.v * Math.PI) / 180
      const e = (tilt.v * Math.PI) / 180
      const a: Vec3 = [2, 0, 0]
      const b: Vec3 = [1.5 * Math.cos(t) * Math.cos(e), 1.5 * Math.sin(e), -1.5 * Math.sin(t) * Math.cos(e)]
      const n = swap.v ? cross(b, a) : cross(a, b)
      const camera = view.camera(...size(svg))
      space.begin(camera, cameraCenter(camera)).floor(4)
      space.path([[0, 0, 0], a, add(a, b), b], { fill: 'var(--plum)', opacity: 0.25 }, true)
      space.arrow([0, 0, 0], a, 'var(--blue)', 'a').arrow([0, 0, 0], b, 'var(--ochre)', 'b').arrow([0, 0, 0], n, 'var(--red)', swap.v ? 'b × a' : 'a × b', 4)
      space.end()
      const name = swap.v ? 'b × a' : 'a × b'
      show(
        `a = ${vec(a)}   b = ${vec(b)}\n${ink('red', `${name} = ${vec(n)}`)}\n|${name}| = ${num(length(n))}   (${name}) · a = ${num(dot(n, a))}   (${name}) · b = ${num(dot(n, b))}${length(n) < 0.01 ? '\nParallel: no single direction is perpendicular to both.' : ''}`,
      )
    })
  },
}

const matrixGrid: Visual = {
  id: 'matrix-grid',
  episode: 4,
  after: 'So the columns tell you where the axes go',
  title: 'The columns are where the axes land',
  text: 'Drag the two column arrows. The whole grid follows, and so does the point v, which keeps being the same mix of the two axes.',
  mount(s) {
    const svg = s.svg()
    const plane = new Plane(s, svg, [-5, 5], [-4, 4])
    let m: Mat2 = [1, 0.5, 0, 1]
    const goal = { from: m, to: m, k: 1 }
    const v: Vec2 = [2, 1]
    const near = (x: number) => Math.round(x * 10) / 10
    plane.handle('First column', 'var(--red)', () => [m[0], m[2]], (p) => ((goal.k = 1), (m = [near(p[0]), m[1], near(p[1]), m[3]])))
    plane.handle('Second column', 'var(--green)', () => [m[1], m[3]], (p) => ((goal.k = 1), (m = [m[0], near(p[0]), m[2], near(p[1])])))
    const go = (to: Mat2) => {
      if (calm()) m = to
      else Object.assign(goal, { from: m, to, k: 0 })
    }
    s.button('Identity', () => go([1, 0, 0, 1]))
    s.button('diag(2, 3)', () => go([2, 0, 0, 3]))
    s.button('Rotate 30°', () => go(rotation2(Math.PI / 6)))
    s.button('Skew', () => go([1, 1, 0, 1]))
    s.button('Flat', () => go([2, 1, 1, 0.5]))
    s.button('Transpose', () => go([m[0], m[2], m[1], m[3]]))
    s.button('Inverse', () => {
      if (Math.abs(det2(m)) > 0.05) go(inverse2(m))
    })
    const show = s.readout()
    s.tick((dt) => {
      if (goal.k >= 1) return
      goal.k = Math.min(1, goal.k + dt / 0.8)
      const e = goal.k * goal.k * (3 - 2 * goal.k)
      m = goal.k === 1 ? goal.to : (goal.from.map((x, i) => x + (goal.to[i] - x) * e) as Mat2)
      s.redraw()
    })
    s.draw(() => {
      const at = (p: Vec2): Vec2 => [m[0] * p[0] + m[1] * p[1], m[2] * p[0] + m[3] * p[1]]
      plane.begin().grid(1, false)
      for (let i = -6; i <= 6; i++) {
        plane.path([at([i, -6]), at([i, 6])], { color: 'var(--blue)', width: i ? 0.7 : 1.6 })
        plane.path([at([-6, i]), at([6, i])], { color: 'var(--blue)', width: i ? 0.7 : 1.6 })
      }
      const d = det2(m)
      plane.path([at([0, 0]), at([1, 0]), at([1, 1]), at([0, 1])], { fill: d < 0 ? 'var(--plum)' : 'var(--ochre)', opacity: 0.5 }, true)
      plane.arrow([0, 0], at([1, 0]), { color: 'var(--red)', width: 4 }).arrow([0, 0], at([0, 1]), { color: 'var(--green)', width: 4 })
      plane.dot(at(v), { label: 'M v' }).end()
      const w = at(v)
      const wide = Math.max(...m.map((x) => num(x).length))
      const cell = (i: number, c: string) => ink(c, num(m[i]).padStart(wide))
      show(
        beside('M = ', `| ${cell(0, 'red')}  ${cell(1, 'green')} |\n| ${cell(2, 'red')}  ${cell(3, 'green')} |`, `   det = ${num(d)}   ${Math.abs(d) < 0.005 ? 'flat: no inverse' : d < 0 ? 'mirrored' : `areas × ${num(d)}`}`) +
          `\nv = (2, 1)   M v = 2 · ${ink('red', vec([m[0], m[2]]))} + 1 · ${ink('green', vec([m[1], m[3]]))} = ${vec(w)}`,
      )
    })
  },
}

const shapes: [string, Mat2][] = [
  ['Rotate 45°', rotation2(Math.PI / 4)],
  ['Stretch x', [2, 0, 0, 1]],
  ['Skew', [1, 1, 0, 1]],
  ['Mirror', [-1, 0, 0, 1]],
]

const matrixOrder: Visual = {
  id: 'matrix-order',
  episode: 4,
  after: 'Order matters: in general A B ≠ B A',
  title: 'The same two matrices, in both orders',
  text: 'Both panels use the same A and B. Only the order differs. Move the slider to apply them one after the other.',
  mount(s) {
    const left = s.svg('A B: first B, then A')
    const right = s.svg('B A: first A, then B')
    const planes = [new Plane(s, left, [-3, 3], [-3, 3]), new Plane(s, right, [-3, 3], [-3, 3])]
    const a = s.choice('A', shapes.map((x) => x[0]), 0)
    const b = s.choice('B', shapes.map((x) => x[0]), 1)
    const step = s.slider('Progress', { min: 0, max: 2, value: 2 })
    const show = s.readout()
    const flag: Vec2[] = [[0, 0], [1, 0], [1, 0.4], [0.35, 0.4], [0.35, 1.4], [0, 1.4]]
    s.draw(() => {
      const A = shapes[a.v][1]
      const B = shapes[b.v][1]
      const mix = (m: Mat2, k: number) => ([1, 0, 0, 1].map((x, i) => x + (m[i] - x) * k) as Mat2)
      const pairs = [[B, A], [A, B]]
      pairs.forEach(([first, second], i) => {
        const m = mul2(mix(second, Math.max(0, step.v - 1)), mix(first, Math.min(1, step.v)))
        const at = (p: Vec2): Vec2 => [m[0] * p[0] + m[1] * p[1], m[2] * p[0] + m[3] * p[1]]
        planes[i].begin().grid()
        planes[i].path(flag, { color: 'var(--faint)', width: 1.5, dash: '4 4' }, true)
        planes[i].path(flag.map(at), { fill: i ? 'var(--ochre)' : 'var(--blue)', opacity: 0.7 }, true)
        planes[i].end()
      })
      const [p, q] = [mul2(A, B), mul2(B, A)]
      const same = p.every((v, i) => Math.abs(v - q[i]) < 1e-9)
      show(beside('A B = ', rows(p, 2), '    B A = ', rows(q, 2), same ? '   the same this time' : '   different'))
    })
  },
}

const rowColumn: Visual = {
  id: 'row-column',
  episode: 4,
  after: 'entry [r][c] of A B  =  row r of A',
  title: 'Every entry is a row times a column',
  text: 'Click an entry of A B, or step through them. Turn on the transpose to see why the factors swap places.',
  mount(s) {
    const svg = s.svg()
    const entry = s.choice('Entry', ['[0][0]', '[0][1]', '[1][0]', '[1][1]'], 1)
    const flip = s.toggle('Show (A B)ᵀ = Bᵀ Aᵀ')
    const show = s.readout()
    const A = [1, 2, 3, 4]
    const B = [5, 6, 7, 8]
    svg.addEventListener('click', (e) => {
      const at = (e.target as Element).getAttribute('data-entry')
      if (at === null) return
      entry.v = Number(at)
      s.redraw()
    })
    s.draw(() => {
      const [w, h] = size(svg)
      const c = Math.min(w / 8.6, h / 3.4)
      const [r, k] = [Math.floor(entry.v / 2), entry.v % 2]
      const product = mul2(A as Mat2, B as Mat2)
      const turned = (m: number[]) => [m[0], m[2], m[1], m[3]]
      const top = h / 2 - c
      let out = ''
      const grid = (x: number, m: number[], name: string, lit: (r: number, c: number) => string, pick = false) => {
        out += `<text x="${x + c}" y="${top - 14}" text-anchor="middle" fill="var(--ink)">${name}</text>`
        m.forEach((v, i) => {
          const color = lit(Math.floor(i / 2), i % 2)
          const source = flip.v ? [0, 2, 1, 3][i] : i
          out += `<rect ${pick ? `data-entry="${source}" style="cursor:pointer"` : ''} x="${x + (i % 2) * c + 2}" y="${top + Math.floor(i / 2) * c + 2}" width="${c - 4}" height="${c - 4}" fill="${color ? `var(--${color})` : 'var(--rule)'}" fill-opacity="${color ? 0.85 : 0.6}"/><text pointer-events="none" class="big ${color ? 'on' : ''}" x="${x + ((i % 2) + 0.5) * c}" y="${top + (Math.floor(i / 2) + 0.5) * c + 7}" text-anchor="middle" fill="var(--ink)">${v}</text>`
        })
      }
      const x0 = (w - 8 * c) / 2
      if (flip.v) {
        grid(x0, turned(B), 'Bᵀ', (i) => (i === k ? 'ochre' : ''))
        grid(x0 + 2.6 * c, turned(A), 'Aᵀ', (_, j) => (j === r ? 'blue' : ''))
        grid(x0 + 6 * c, turned(product), '(A B)ᵀ', (i, j) => (i === k && j === r ? 'green' : ''), true)
      } else {
        grid(x0, A, 'A', (i) => (i === r ? 'blue' : ''))
        grid(x0 + 2.6 * c, B, 'B', (_, j) => (j === k ? 'ochre' : ''))
        grid(x0 + 6 * c, product, 'A B', (i, j) => (i === r && j === k ? 'green' : ''), true)
      }
      out += `<text class="big" x="${x0 + 5.3 * c}" y="${h / 2 + 7}" text-anchor="middle" fill="var(--ink)">=</text>`
      svg.querySelector('.art')!.innerHTML = out
      const row = [A[r * 2], A[r * 2 + 1]]
      const column = [B[k], B[2 + k]]
      show(
        `${ink('blue', `row ${r} of A`)} · ${ink('ochre', `column ${k} of B`)} = ${row[0]}·${column[0]} + ${row[1]}·${column[1]} = ${ink('green', String(product[entry.v]))}` +
          (flip.v ? `\nIn (A B)ᵀ that number sits at [${k}][${r}].\nThe column of B is now a row of Bᵀ, on the left.\nThe row of A is now a column of Aᵀ, on the right.` : ''),
      )
    })
  },
}

const rotate2d: Visual = {
  id: 'rotate-2d',
  episode: 5,
  after: 'A rotation doesn’t change lengths or angles. The axes start'.replace('’', "'"),
  title: 'Where the two axes land',
  text: 'Turn the angle. The red arrow is where (1, 0) goes and the green one is where (0, 1) goes. Those are the two columns.',
  mount(s) {
    const svg = s.svg()
    const plane = new Plane(s, svg, [-1.7, 1.7], [-1.35, 1.35])
    const angle = s.slider('θ', { min: -180, max: 180, value: 30, step: 1, digits: 0, unit: '°' })
    const show = s.readout()
    s.draw(() => {
      const t = (angle.v * Math.PI) / 180
      const [c, n] = [Math.cos(t), Math.sin(t)]
      plane.begin().grid(0.5).ring([0, 0], 1, 1, 0, { color: 'var(--faint)', width: 1.5 })
      plane.path([[0, 0], [c, 0]], { color: 'var(--ochre)', width: 6 }).path([[c, 0], [c, n]], { color: 'var(--plum)', width: 6 })
      const arc: Vec2[] = Array.from({ length: 30 }, (_, i) => [0.3 * Math.cos((t * i) / 29), 0.3 * Math.sin((t * i) / 29)])
      plane.path(arc, { color: 'var(--soft)' })
      plane.arrow([0, 0], [c, n], { color: 'var(--red)', width: 4, label: '(cos θ, sin θ)' }).arrow([0, 0], [-n, c], { color: 'var(--green)', width: 4, label: '(−sin θ, cos θ)' })
      plane.end()
      const cell = (v: number, color: string) => ink(color, num(v, 3).padStart(6))
      const R = `| ${cell(c, 'red')}  ${cell(-n, 'green')} |\n| ${cell(n, 'red')}  ${cell(c, 'green')} |`
      show(
        beside('R = ', R, '   Rᵀ R = ', '| 1  0 |\n| 0  1 |') +
          `\n${ink('ochre', `cos θ = ${num(c, 3)}`)}   ${ink('plum', `sin θ = ${num(n, 3)}`)}\nred · red = ${num(c, 2)}² + ${num(n, 2)}² = ${num(c * c + n * n, 2)}   red · green = ${num(c * -n + n * c, 2)}`,
      )
    })
  },
}

const quaternion: Visual = {
  id: 'quaternion',
  episode: 5,
  after: 'Two things you can read off this matrix',
  title: 'An axis, an angle, four numbers',
  text: 'Choose an axis and an angle. The box turns around the axis, and the quaternion and its matrix update.',
  mount(s) {
    const svg = s.svg()
    const space = new Space(svg)
    const view = orbit(s, svg, { distance: 7.5, yaw: 0.55, pitch: 0.35 })
    const angle = s.slider('Angle θ', { min: 0, max: 360, value: 90, step: 5, digits: 0, unit: '°' })
    const x = s.slider('Axis x', { min: -1, max: 1, value: 0, step: 0.1, digits: 1 })
    const y = s.slider('Axis y', { min: -1, max: 1, value: 0, step: 0.1, digits: 1 })
    const z = s.slider('Axis z', { min: -1, max: 1, value: 1, step: 0.1, digits: 1 })
    const show = s.readout()
    s.draw(() => {
      const raw: Vec3 = [x.v, y.v, z.v]
      const axis: Vec3 = length(raw) < 0.05 ? [0, 0, 1] : normalize(raw)
      const q = axisAngleToQuat(axis, (angle.v * Math.PI) / 180)
      const R = quatToMat3(q)
      const camera = view.camera(...size(svg))
      space.begin(camera, cameraCenter(camera))
      const box = (m: Mat3) => (a: number, b: number, c: number) => mulVec3(m, [a * 1.2, b * 0.65, c * 0.35])
      space.path([[-2.2, -2.2, -2.2].map((v, i) => v * axis[i]) as Vec3, scale(axis, 2.2)], { color: 'var(--plum)', width: 2, dash: '6 4' })
      space.solid(box(R), 'var(--blue)')
      space.arrow([0, 0, 0], scale(axis, 2.2), 'var(--plum)', 'axis')
      space.arrow([0, 0, 0], [2.6, 0, 0], 'var(--faint)', 'x', 2).arrow([0, 0, 0], [0, 2.6, 0], 'var(--faint)', 'y', 2).arrow([0, 0, 0], [0, 0, 2.6], 'var(--faint)', 'z', 2)
      space.arrow([0, 0, 0], mulVec3(R, [2, 0, 0]), 'var(--red)', 'where x goes')
      space.end()
      const half = (angle.v * Math.PI) / 360
      show(
        `unit axis a = ${vec(axis)}   θ/2 = ${num(angle.v / 2, 1)}°\ncos(θ/2) = ${num(Math.cos(half), 3)}   sin(θ/2) = ${num(Math.sin(half), 3)}\nq = (cos(θ/2), sin(θ/2)·a) = ${vec(q, 3)}\n` +
          beside('R = ', rows(R, 3), `   (1, 0, 0) goes to\n   ${vec([R[0], R[3], R[6]])}`),
      )
    })
  },
}

const nudge: Visual = {
  id: 'nudge',
  episode: 5,
  after: 'During training, every number gets nudged a little at every step',
  title: 'Nudge nine numbers, or four',
  text: 'Both boxes start with the same rotation. Each press adds a small random amount to every stored number, as training does.',
  mount(s) {
    const svgs = [s.svg('Stored as 9 matrix numbers'), s.svg('Stored as a quaternion')]
    const spaces = svgs.map((v) => new Space(v))
    const view = orbit(s, svgs[0], { distance: 6.5, yaw: 0.5, pitch: 0.4 })
    const start: Quat = axisAngleToQuat([0.3, 1, 0.2], 0.5)
    let rng = mulberry32(11)
    let matrix = quatToMat3(start)
    let q = start
    let steps = 0
    const push = (times: number) => {
      for (let i = 0; i < times; i++) {
        matrix = matrix.map((v) => v + 0.08 * gaussianRandom(rng)) as Mat3
        q = q.map((v) => v + 0.04 * gaussianRandom(rng)) as Quat
        steps++
      }
    }
    s.button('Nudge once', () => push(1))
    s.button('Nudge 20 times', () => push(20))
    s.button('Start over', () => ((rng = mulberry32(11)), (matrix = quatToMat3(start)), (q = start), (steps = 0)))
    const show = s.readout()
    push(12)
    s.draw(() => {
      const mats = [matrix, quatToMat3(q)]
      const report = mats.map((m, i) => {
        const camera = view.camera(...size(svgs[i]))
        spaces[i].begin(camera, cameraCenter(camera))
        spaces[i].solid((a, b, c) => mulVec3(m, [a * 1.2, b * 0.8, c * 0.5]), i ? 'var(--blue)' : 'var(--red)')
        spaces[i].end()
        const column = (k: number): Vec3 => [m[k], m[k + 3], m[k + 6]]
        const corner = (Math.acos(Math.min(1, Math.max(-1, dot(normalize(column(0)), normalize(column(1)))))) * 180) / Math.PI
        return `${[0, 1, 2].map((k) => num(length(column(k)))).join('  ')}      ${num(corner, 1)}°`
      })
      show(`${`${steps} nudges`.padEnd(12)}column lengths        angle, 1st to 2nd\n${ink('red', 'matrix')}      ${report[0]}\n${ink('blue', 'quaternion')}  ${report[1]}\n|q| = ${num(Math.hypot(...q), 3)}, divided out before use`)
    })
  },
}

export const vectors = [length3, dotProduct, crossProduct, matrixGrid, matrixOrder, rowColumn, rotate2d, nudge, quaternion]
