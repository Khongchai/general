import type { Image } from './engine/image.ts'
import { lookAt, toCamera, type Camera } from './engine/camera.ts'
import { add, scale, sub, type Vec2, type Vec3 } from './engine/math.ts'

export type Visual = {
  id: string
  episode: number
  after: string
  title: string
  text: string
  mount(stage: Stage): void
}

export const num = (v: number, digits = 2) => {
  const s = Math.abs(v).toFixed(digits)
  return (v < 0 && Number(s) !== 0 ? '−' : '') + s
}

export const vec = (v: ArrayLike<number>, digits = 2) => `(${Array.from(v, (x) => num(x, digits)).join(', ')})`

export const ink = (name: string, text: string) => `<b class="${name}">${text}</b>`

export function rows(m: number[], columns: number, digits = 2, colors: string[] = []): string {
  const cells = m.map((v) => num(v, digits))
  const width = Math.max(...cells.map((c) => c.length))
  const out: string[] = []
  for (let r = 0; r < m.length / columns; r++) {
    const line = `| ${cells.slice(r * columns, (r + 1) * columns).map((c) => c.padStart(width)).join('  ')} |`
    out.push(colors[r] ? ink(colors[r], line) : line)
  }
  return out.join('\n')
}

export function beside(...parts: string[]): string {
  const blocks = parts.map((p) => p.split('\n'))
  const height = Math.max(...blocks.map((b) => b.length))
  const plain = (s: string) => s.replace(/<[^>]+>/g, '')
  const widths = blocks.map((b) => Math.max(...b.map((l) => [...plain(l)].length)))
  const line = (r: number) =>
    blocks
      .map((b, i) => {
        const offset = Math.floor((height - b.length) / 2)
        const text = b[r - offset] ?? ''
        return text + ' '.repeat(widths[i] - [...plain(text)].length)
      })
      .join('')
  return Array.from({ length: height }, (_, r) => line(r)).join('\n')
}

type Control = { v: number }
type SliderOptions = { min: number; max: number; value: number; step?: number; digits?: number; unit?: string }

let nextId = 0

export class Stage {
  root: HTMLElement
  visible = false
  private panels: HTMLElement
  private controls: HTMLElement
  private painters: (() => void)[] = []
  private ticks: ((seconds: number) => void)[] = []
  private frame = 0
  private queued = 0

  constructor(root: HTMLElement) {
    this.root = root
    this.panels = this.element('div', 'panels', root)
    this.controls = this.element('div', 'controls', root)
    new ResizeObserver(() => this.redraw()).observe(this.panels)
  }

  private element(tag: string, name: string, parent: Element): HTMLElement {
    const el = document.createElement(tag)
    el.className = name
    parent.append(el)
    return el
  }

  newRow() {
    this.panels = this.element('div', 'panels', this.root)
    this.root.insertBefore(this.panels, this.controls)
  }

  private figure(caption: string, grow: number): HTMLElement {
    const figure = this.element('figure', '', this.panels)
    figure.style.flexGrow = String(grow)
    if (caption) this.element('figcaption', '', figure).innerHTML = caption
    return figure
  }

  svg(caption = '', grow = 1): SVGSVGElement {
    const figure = this.figure(caption, grow)
    const svg = document.createElementNS('http://www.w3.org/2000/svg', 'svg')
    svg.innerHTML = '<g class="art"></g><g class="handles"></g>'
    figure.append(svg)
    return svg
  }

  canvas(caption = '', grow = 1): HTMLCanvasElement {
    const canvas = document.createElement('canvas')
    this.figure(caption, grow).append(canvas)
    return canvas
  }

  overlay(canvas: HTMLCanvasElement): SVGSVGElement {
    const svg = document.createElementNS('http://www.w3.org/2000/svg', 'svg')
    svg.setAttribute('class', 'overlay')
    canvas.after(svg)
    return svg
  }

  slider(label: string, options: SliderOptions): Control {
    const { min, max, step = 0.01, digits = 2, unit = '' } = options
    const id = `c${nextId++}`
    const el = this.element('label', 'slide', this.controls)
    el.innerHTML = `<span>${label}</span><input type="range" id="${id}" min="${min}" max="${max}" step="${step}"><output for="${id}"></output>`
    const input = el.querySelector('input')!
    const output = el.querySelector('output')!
    let current = options.value
    const show = () => {
      output.textContent = num(current, digits) + unit
    }
    input.value = String(current)
    show()
    input.addEventListener('input', () => {
      current = Number(input.value)
      show()
      this.redraw()
    })
    return {
      get v() {
        return current
      },
      set v(next: number) {
        current = Math.min(max, Math.max(min, next))
        input.value = String(current)
        show()
      },
    }
  }

  private group(): HTMLElement {
    const last = this.controls.lastElementChild
    return last instanceof HTMLElement && last.className === 'buttons' ? last : this.element('div', 'buttons', this.controls)
  }

  button(label: string, action: () => void): HTMLButtonElement {
    const b = this.element('button', '', this.group()) as HTMLButtonElement
    b.type = 'button'
    b.textContent = label
    b.addEventListener('click', () => {
      action()
      this.redraw()
    })
    return b
  }

  choice(label: string, options: string[], value = 0): Control {
    const group = this.element('div', 'choice', this.controls)
    group.setAttribute('role', 'group')
    group.setAttribute('aria-label', label)
    if (label) this.element('span', '', group).textContent = label
    let current = value
    const buttons = options.map((text, i) => {
      const b = this.element('button', '', group) as HTMLButtonElement
      b.type = 'button'
      b.textContent = text
      b.addEventListener('click', () => {
        current = i
        mark()
        this.redraw()
      })
      return b
    })
    const mark = () => buttons.forEach((b, i) => b.setAttribute('aria-pressed', String(i === current)))
    mark()
    return {
      get v() {
        return current
      },
      set v(next: number) {
        current = next
        mark()
      },
    }
  }

  toggle(label: string, value = false): { v: boolean } {
    const el = this.element('label', 'toggle', this.group())
    el.innerHTML = `<input type="checkbox" id="c${nextId++}"><span>${label}</span>`
    const input = el.querySelector('input')!
    input.checked = value
    input.addEventListener('change', () => this.redraw())
    return {
      get v() {
        return input.checked
      },
      set v(next: boolean) {
        input.checked = next
      },
    }
  }

  readout(): (html: string) => void {
    const el = this.element('div', 'readout', this.root)
    el.setAttribute('aria-live', 'off')
    const full = 12.5
    const least = 8
    let font = full
    let width = 0
    return (html) => {
      el.innerHTML = html
      if (el.clientWidth !== width) {
        width = el.clientWidth
        font = full
        el.style.fontSize = ''
      }
      while (font > least && el.scrollWidth > el.clientWidth + 1) {
        font = Math.max(least, font - 0.5)
        el.style.fontSize = `${font}px`
      }
    }
  }

  note(): (html: string) => void {
    const el = this.element('p', 'note', this.root)
    return (html) => {
      el.innerHTML = html
    }
  }

  draw(painter: () => void) {
    this.painters.push(painter)
  }

  tick(run: (seconds: number) => void) {
    this.ticks.push(run)
  }

  redraw() {
    if (!this.visible || this.queued) return
    this.queued = requestAnimationFrame(() => {
      this.queued = 0
      this.paint()
    })
  }

  paint() {
    if (!this.visible || !this.root.isConnected) return
    for (const painter of this.painters) painter()
  }

  show() {
    if (this.visible) return
    this.visible = true
    this.paint()
    if (!this.ticks.length) return
    let before = performance.now()
    const loop = (now: number) => {
      if (!this.visible) return
      for (const run of this.ticks) run(Math.min(0.1, (now - before) / 1000))
      before = now
      this.frame = requestAnimationFrame(loop)
    }
    this.frame = requestAnimationFrame(loop)
  }

  hide() {
    this.visible = false
    cancelAnimationFrame(this.frame)
    cancelAnimationFrame(this.queued)
    this.queued = 0
  }
}

export const calm = () => matchMedia('(prefers-reduced-motion: reduce)').matches

export const size = (el: Element): Vec2 => [el.clientWidth || 300, el.clientHeight || 220]

const f = (v: number) => (Number.isFinite(v) ? v.toFixed(1) : '0')

export function arrowPath(a: Vec2, b: Vec2, color: string, width = 3, dash = ''): string {
  const d: Vec2 = [b[0] - a[0], b[1] - a[1]]
  const l = Math.hypot(...d)
  if (l < 1.5) return ''
  const [x, y] = [d[0] / l, d[1] / l]
  const head = Math.min(12, l * 0.7)
  const base: Vec2 = [b[0] - x * head, b[1] - y * head]
  const w = head * 0.45
  return `<line x1="${f(a[0])}" y1="${f(a[1])}" x2="${f(base[0])}" y2="${f(base[1])}" stroke="${color}" stroke-width="${width}" stroke-dasharray="${dash}"/><polygon points="${f(b[0])},${f(b[1])} ${f(base[0] - y * w)},${f(base[1] + x * w)} ${f(base[0] + y * w)},${f(base[1] - x * w)}" fill="${color}"/>`
}

export function label(p: Vec2, text: string, color = 'var(--ink)', anchor = 'start'): string {
  return `<text x="${f(p[0])}" y="${f(p[1])}" fill="${color}" text-anchor="${anchor}">${text}</text>`
}

type Style = { color?: string; width?: number; dash?: string; fill?: string; opacity?: number; label?: string; anchor?: string }

type Handle = { get: () => Vec2; set: (p: Vec2) => void; name: string; color: string; el: SVGGElement }

export class Plane {
  svg: SVGSVGElement
  x: Vec2
  y: Vec2
  equal: boolean
  private stage: Stage
  private out: string[] = []
  private handles: Handle[] = []
  private held: Handle | null = null
  private zoomX = 1
  private zoomY = 1
  private origin: Vec2 = [0, 0]
  private down: number

  constructor(stage: Stage, svg: SVGSVGElement, x: Vec2, y: Vec2, options: { equal?: boolean; yDown?: boolean } = {}) {
    this.stage = stage
    this.svg = svg
    this.x = x
    this.y = y
    this.equal = options.equal ?? true
    this.down = options.yDown ? 1 : -1
    svg.addEventListener('pointerdown', (e) => this.grab(e))
    svg.addEventListener('pointermove', (e) => {
      if (!this.held) return
      this.held.set(this.fromPixel(this.local(e)))
      stage.redraw()
    })
    for (const type of ['pointerup', 'pointercancel'] as const) svg.addEventListener(type, () => (this.held = null))
  }

  private local(e: PointerEvent): Vec2 {
    const box = this.svg.getBoundingClientRect()
    return [e.clientX - box.left, e.clientY - box.top]
  }

  private grab(e: PointerEvent) {
    const at = this.local(e)
    let best = 40
    for (const h of this.handles) {
      const p = this.pixel(h.get())
      const d = Math.hypot(p[0] - at[0], p[1] - at[1])
      if (d < best) {
        best = d
        this.held = h
      }
    }
    if (!this.held) return
    e.preventDefault()
    this.svg.setPointerCapture(e.pointerId)
    this.held.el.focus({ preventScroll: true })
  }

  handle(name: string, color: string, get: () => Vec2, set: (p: Vec2) => void) {
    const el = document.createElementNS('http://www.w3.org/2000/svg', 'g')
    el.setAttribute('tabindex', '0')
    el.setAttribute('role', 'button')
    el.setAttribute('aria-label', `${name}: drag, or use the arrow keys`)
    el.innerHTML = `<circle r="20" fill="transparent"/><circle r="7" fill="${color}" stroke="var(--page)" stroke-width="2"/>`
    const step = (this.x[1] - this.x[0]) / 40
    el.addEventListener('keydown', (e) => {
      const moves: Record<string, Vec2> = { ArrowLeft: [-step, 0], ArrowRight: [step, 0], ArrowUp: [0, -this.down * step], ArrowDown: [0, this.down * step] }
      const move = moves[e.key]
      if (!move) return
      e.preventDefault()
      e.stopPropagation()
      const p = get()
      set([p[0] + move[0], p[1] + move[1]])
      this.stage.redraw()
    })
    this.svg.querySelector('.handles')!.append(el)
    this.svg.style.touchAction = 'none'
    this.handles.push({ name, color, get, set: (p) => set([this.clampTo(p[0], this.x), this.clampTo(p[1], this.y)]), el })
  }

  private clampTo(v: number, [lo, hi]: Vec2) {
    return Math.min(hi, Math.max(lo, v))
  }

  begin(): this {
    const [w, h] = size(this.svg)
    this.zoomX = w / (this.x[1] - this.x[0])
    this.zoomY = h / (this.y[1] - this.y[0])
    if (this.equal) this.zoomX = this.zoomY = Math.min(this.zoomX, this.zoomY)
    this.origin = [w / 2 - (this.zoomX * (this.x[0] + this.x[1])) / 2, h / 2 - (this.down * this.zoomY * (this.y[0] + this.y[1])) / 2]
    this.out = []
    return this
  }

  get unit() {
    return this.zoomX
  }

  pixel(p: Vec2): Vec2 {
    return [this.origin[0] + this.zoomX * p[0], this.origin[1] + this.down * this.zoomY * p[1]]
  }

  fromPixel(p: Vec2): Vec2 {
    return [(p[0] - this.origin[0]) / this.zoomX, (this.down * (p[1] - this.origin[1])) / this.zoomY]
  }

  raw(markup: string): this {
    this.out.push(markup)
    return this
  }

  grid(step = 1, axes = true): this {
    const [w, h] = size(this.svg)
    const a = this.fromPixel([0, this.down < 0 ? h : 0])
    const b = this.fromPixel([w, this.down < 0 ? 0 : h])
    let d = ''
    for (let x = Math.ceil(a[0] / step) * step; x <= b[0]; x += step) d += `M${f(this.pixel([x, 0])[0])} 0V${h}`
    for (let y = Math.ceil(a[1] / step) * step; y <= b[1]; y += step) d += `M0 ${f(this.pixel([0, y])[1])}H${w}`
    this.out.push(`<path d="${d}" stroke="var(--rule)" fill="none"/>`)
    if (axes) {
      const o = this.pixel([0, 0])
      this.out.push(`<path d="M0 ${f(o[1])}H${w}M${f(o[0])} 0V${h}" stroke="var(--faint)" fill="none"/>`)
    }
    return this
  }

  path(points: Vec2[], s: Style = {}, closed = false): this {
    const d = points.map((p) => this.pixel(p).map(f).join(' ')).join('L')
    this.out.push(
      `<path d="M${d}${closed ? 'Z' : ''}" fill="${s.fill ?? 'none'}" fill-opacity="${s.opacity ?? 1}" stroke="${s.color ?? 'none'}" stroke-width="${s.width ?? 2}" stroke-dasharray="${s.dash ?? ''}" stroke-linejoin="round"/>`,
    )
    return this
  }

  curve(fn: (x: number) => number, s: Style = {}): this {
    const points: Vec2[] = []
    for (let i = 0; i <= 160; i++) {
      const x = this.x[0] + ((this.x[1] - this.x[0]) * i) / 160
      const y = fn(x)
      if (Number.isFinite(y)) points.push([x, y])
    }
    return this.path(points, s)
  }

  arrow(a: Vec2, b: Vec2, s: Style = {}): this {
    const [p, q] = [this.pixel(a), this.pixel(b)]
    this.out.push(arrowPath(p, q, s.color ?? 'var(--ink)', s.width ?? 3, s.dash))
    if (s.label) {
      const l = Math.hypot(q[0] - p[0], q[1] - p[1]) || 1
      const u = [(q[0] - p[0]) / l, (q[1] - p[1]) / l]
      const at: Vec2 = [q[0] + u[0] * 13, q[1] + u[1] * 15 + 5]
      this.out.push(label(at, s.label, s.color, u[0] > 0.35 ? 'start' : u[0] < -0.35 ? 'end' : 'middle'))
    }
    return this
  }

  dot(p: Vec2, s: Style = {}): this {
    const q = this.pixel(p)
    this.out.push(`<circle cx="${f(q[0])}" cy="${f(q[1])}" r="${s.width ?? 5}" fill="${s.color ?? 'var(--ink)'}" fill-opacity="${s.opacity ?? 1}"/>`)
    if (s.label) this.out.push(label([q[0] + (s.anchor === 'end' ? -11 : 11), q[1] + 5], s.label, s.color, s.anchor))
    return this
  }

  text(p: Vec2, text: string, s: Style = {}, shift: Vec2 = [0, 0]): this {
    const q = this.pixel(p)
    this.out.push(label([q[0] + shift[0], q[1] + shift[1]], text, s.color, s.anchor ?? 'middle'))
    return this
  }

  blob(center: Vec2, sx: number, sy: number, angle: number, color: string, opacity = 1): this {
    const q = this.pixel(center)
    const id = `g${nextId++ % 4000}`
    const stops = Array.from({ length: 13 }, (_, i) => `<stop offset="${((i / 12) * 100).toFixed(0)}%" stop-color="${color}" stop-opacity="${(opacity * Math.exp(-0.5 * (i / 4) ** 2)).toFixed(3)}"/>`).join('')
    const turn = (this.down * angle * 180) / Math.PI
    this.out.push(
      `<radialGradient id="${id}">${stops}</radialGradient><ellipse rx="${f(3 * sx * this.zoomX)}" ry="${f(3 * sy * this.zoomX)}" transform="translate(${f(q[0])} ${f(q[1])}) rotate(${f(turn)})" fill="url(#${id})"/>`,
    )
    return this
  }

  ring(center: Vec2, sx: number, sy: number, angle: number, s: Style = {}): this {
    const points: Vec2[] = Array.from({ length: 48 }, (_, i) => {
      const t = (i / 48) * 2 * Math.PI
      const [x, y] = [sx * Math.cos(t), sy * Math.sin(t)]
      return [center[0] + x * Math.cos(angle) - y * Math.sin(angle), center[1] + x * Math.sin(angle) + y * Math.cos(angle)]
    })
    return this.path(points, s, true)
  }

  end() {
    this.svg.querySelector('.art')!.innerHTML = this.out.join('')
    for (const h of this.handles) {
      const p = this.pixel(h.get())
      h.el.setAttribute('transform', `translate(${f(p[0])} ${f(p[1])})`)
    }
  }
}

const planes = new WeakMap<SVGSVGElement, Plane>()

export function flatPlane(stage: Stage, svg: SVGSVGElement, x: Vec2, y: Vec2): Plane {
  const plane = planes.get(svg) ?? new Plane(stage, svg, x, y, { equal: false })
  planes.set(svg, plane)
  plane.x = x
  plane.y = y
  return plane
}

export type Orbit = { yaw: number; pitch: number; distance: number; center: Vec3; camera(width: number, height: number, fov?: number): Camera }

export function orbit(stage: Stage, el: SVGSVGElement | HTMLCanvasElement, start: Partial<Orbit> = {}): Orbit {
  const o: Orbit = {
    yaw: 0.6,
    pitch: 0.4,
    distance: 6,
    center: [0, 0, 0],
    ...start,
    camera(width, height, fov = 0.75) {
      const { yaw, pitch, distance, center } = this
      const eye = add(center, scale([Math.sin(yaw) * Math.cos(pitch), Math.sin(pitch), Math.cos(yaw) * Math.cos(pitch)], distance))
      const camera = lookAt(eye, center, [0, 1, 0], fov, width, height)
      if (width < height) camera.fx = camera.fy = (camera.fy * width) / height
      return camera
    },
  }
  el.style.touchAction = 'pan-y'
  el.classList.add('orbit')
  el.setAttribute('tabindex', '0')
  el.setAttribute('role', 'img')
  el.setAttribute('aria-label', '3D view. Drag or use the arrow keys to turn it.')
  const turn = (dx: number, dy: number) => {
    o.yaw -= dx
    o.pitch = Math.min(1.45, Math.max(-1.45, o.pitch + dy))
    stage.redraw()
  }
  let last: Vec2 | null = null
  el.addEventListener('pointerdown', (e) => {
    const p = e as PointerEvent
    last = [p.clientX, p.clientY]
    el.setPointerCapture(p.pointerId)
  })
  el.addEventListener('pointermove', (e) => {
    const p = e as PointerEvent
    if (!last) return
    turn((p.clientX - last[0]) * 0.008, (p.clientY - last[1]) * 0.008)
    last = [p.clientX, p.clientY]
  })
  for (const type of ['pointerup', 'pointercancel']) el.addEventListener(type, () => (last = null))
  el.addEventListener('keydown', (e) => {
    const moves: Record<string, Vec2> = { ArrowLeft: [-0.12, 0], ArrowRight: [0.12, 0], ArrowUp: [0, 0.12], ArrowDown: [0, -0.12] }
    const move = moves[(e as KeyboardEvent).key]
    if (!move) return
    e.preventDefault()
    e.stopPropagation()
    turn(...move)
  })
  return o
}

export class Space {
  svg: SVGSVGElement
  camera!: Camera
  eye: Vec3 = [0, 0, 0]
  out: string[] = []

  constructor(svg: SVGSVGElement) {
    this.svg = svg
  }

  begin(camera: Camera, eye: Vec3): this {
    this.camera = camera
    this.eye = eye
    this.out = []
    return this
  }

  private clip(points: Vec3[], closed: boolean): Vec2[] {
    const near = 0.05
    const cs = points.map((p) => toCamera(this.camera, p))
    const out: Vec3[] = []
    if (!closed && cs[0][2] >= near) out.push(cs[0])
    for (let i = 0; i < (closed ? cs.length : cs.length - 1); i++) {
      const a = cs[i]
      const b = cs[(i + 1) % cs.length]
      if (a[2] >= near !== b[2] >= near) out.push(add(a, scale(sub(b, a), (near - a[2]) / (b[2] - a[2]))))
      if (b[2] >= near) out.push(b)
    }
    const { fx, fy, cx, cy } = this.camera
    return out.map((c) => [cx + (fx * c[0]) / c[2], cy + (fy * c[1]) / c[2]])
  }

  pixel(p: Vec3): Vec2 | null {
    return this.clip([p], false)[0] ?? null
  }

  path(points: Vec3[], s: Style = {}, closed = false): this {
    const ps = this.clip(points, closed)
    if (ps.length > 1)
      this.out.push(
        `<path d="M${ps.map((p) => p.map(f).join(' ')).join('L')}${closed ? 'Z' : ''}" fill="${s.fill ?? 'none'}" fill-opacity="${s.opacity ?? 1}" stroke="${s.color ?? 'none'}" stroke-width="${s.width ?? 2}" stroke-dasharray="${s.dash ?? ''}" stroke-linejoin="round"/>`,
      )
    return this
  }

  floor(half: number, y = 0): this {
    for (let i = -half; i <= half; i++) {
      this.path([[i, y, -half], [i, y, half]], { color: 'var(--rule)', width: 1 })
      this.path([[-half, y, i], [half, y, i]], { color: 'var(--rule)', width: 1 })
    }
    return this
  }

  private labelInside(from: Vec2, at: Vec2, text: string, color: string, anchor: 'start' | 'middle' | 'end'): string {
    const { width } = this.camera
    if (from[0] < 0 || from[0] > width) return label(at, text, color, anchor)
    const wide = text.length * 8
    const before = anchor === 'start' ? 0 : anchor === 'end' ? wide : wide / 2
    const x = Math.max(before + 4, Math.min(width - (wide - before) - 4, at[0]))
    return label([x, at[1]], text, color, anchor)
  }

  arrow(a: Vec3, b: Vec3, color: string, text = '', width = 3, dash = ''): this {
    const [p, q] = [this.pixel(a), this.pixel(b)]
    if (!p || !q) return this
    this.out.push(arrowPath(p, q, color, width, dash))
    const l = Math.hypot(q[0] - p[0], q[1] - p[1])
    if (text && l > 4) {
      const u = [(q[0] - p[0]) / l, (q[1] - p[1]) / l]
      this.out.push(this.labelInside(p, [q[0] + u[0] * 12, q[1] + u[1] * 14 + 5], text, color, u[0] > 0.35 ? 'start' : u[0] < -0.35 ? 'end' : 'middle'))
    }
    return this
  }

  dot(p: Vec3, color: string, text = '', r = 5): this {
    const q = this.pixel(p)
    if (q) this.out.push(`<circle cx="${f(q[0])}" cy="${f(q[1])}" r="${r}" fill="${color}"/>${text ? this.labelInside(q, [q[0] + 10, q[1] - 8], text, color, 'start') : ''}`)
    return this
  }

  solid(corner: (x: number, y: number, z: number) => Vec3, color: string, opacity = 1): this {
    const sides: { points: Vec3[]; depth: number; shade: number }[] = []
    for (let axis = 0; axis < 3; axis++)
      for (const sign of [-1, 1]) {
        const points = [[-1, -1], [1, -1], [1, 1], [-1, 1]].map(([a, b]) => {
          const p = [0, 0, 0]
          p[axis] = sign
          p[(axis + 1) % 3] = a
          p[(axis + 2) % 3] = b
          return corner(p[0], p[1], p[2])
        })
        const middle = scale(points.reduce((s, p) => add(s, p), [0, 0, 0] as Vec3), 0.25)
        sides.push({ points, depth: toCamera(this.camera, middle)[2], shade: [0.18, 0, 0.32][axis] })
      }
    sides.sort((a, b) => b.depth - a.depth)
    for (const side of sides) {
      this.path(side.points, { fill: color, opacity, color: 'var(--page)', width: 1 }, true)
      this.path(side.points, { fill: '#000', opacity: side.shade * opacity }, true)
    }
    return this
  }

  end() {
    this.svg.querySelector('.art')!.innerHTML = this.out.join('')
  }
}

export function paint(canvas: HTMLCanvasElement, image: Image) {
  const { width, height, data } = image
  if (canvas.width !== width || canvas.height !== height) {
    canvas.width = width
    canvas.height = height
  }
  const context = canvas.getContext('2d')!
  const pixels = context.createImageData(width, height)
  for (let i = 0; i < width * height; i++) {
    for (let k = 0; k < 3; k++) pixels.data[i * 4 + k] = Math.round(255 * Math.min(1, Math.max(0, data[i * 3 + k])))
    pixels.data[i * 4 + 3] = 255
  }
  context.putImageData(pixels, 0, 0)
}

export const rgb = (c: ArrayLike<number>) => `rgb(${Array.from(c, (v) => Math.round(255 * Math.min(1, Math.max(0, v)))).join(' ')})`

export function ellipseOf(a: number, b: number, c: number): { long: number; short: number; angle: number } {
  const mid = (a + c) / 2
  const root = Math.sqrt(Math.max(0, mid * mid - (a * c - b * b)))
  return { long: Math.sqrt(Math.max(0, mid + root)), short: Math.sqrt(Math.max(0, mid - root)), angle: 0.5 * Math.atan2(2 * b, a - c) }
}
