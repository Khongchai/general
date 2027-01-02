import type { Block, Chapter } from './content.ts'
import { calm, paint, Stage } from './kit.ts'
import { lookAt } from './engine/camera.ts'
import { render } from './engine/render3d.ts'
import { visuals } from './visuals/index.ts'
import { trainedSpheres, white } from './visuals/shared.ts'

type Flat = Exclude<Block, { t: 'fold' }> | { t: 'summary'; id: string; html: string } | { t: 'toc'; id: string; chapter: number }
type Piece = { block: Flat; from: number; to: number }
type Page = { kind: 'cover' | 'text' | 'plate' | 'end'; chapter: number; pieces: Piece[]; visual: string }

const chapters: Chapter[] = JSON.parse(document.getElementById('content')!.textContent!)
const book = document.getElementById('book')!
const STORE = 'gs-book'

const make = (tag: string, name = '', html = ''): HTMLElement => {
  const el = document.createElement(tag)
  if (name) el.className = name
  if (html) el.innerHTML = html
  return el
}

const saved = (() => {
  try {
    return JSON.parse(localStorage.getItem(STORE) ?? '{}') as { at?: string; open?: string[] }
  } catch {
    return {}
  }
})()
const open = new Set<string>(saved.open ?? [])

const spread = make('div', 'spread')
const left = make('div', 'slot left')
const right = make('div', 'slot right')
const prevEdge = make('button', 'edge prev')
const nextEdge = make('button', 'edge next')
prevEdge.setAttribute('aria-label', 'Previous page')
nextEdge.setAttribute('aria-label', 'Next page')
spread.append(left, right, prevEdge, nextEdge)
const bar = make(
  'nav',
  'bar',
  '<button id="contents">Contents</button><button id="back" aria-label="Previous page">‹</button><input type="range" id="place" min="0" step="1" aria-label="Place in the book"><button id="forward" aria-label="Next page">›</button><output id="where"></output>',
)
const panel = make(
  'aside',
  'panel',
  '<div class="find"><input type="search" id="search" placeholder="Search the book" aria-label="Search the book"><button id="close">Close</button></div><div id="results"></div>',
)
panel.hidden = true
const ruler = make('div', 'page ruler')
ruler.setAttribute('aria-hidden', 'true')
ruler.innerHTML = '<div class="inner"></div>'
book.append(spread, bar, panel, ruler)

const pick = <T extends HTMLElement>(id: string) => document.getElementById(id) as T
const place = pick<HTMLInputElement>('place')
const where = pick<HTMLOutputElement>('where')
const search = pick<HTMLInputElement>('search')
const results = pick('results')

let double = true
let pageWidth = 600
let pageHeight = 800
let pages: Page[] = []
let firstPage: number[] = []
let current = 0
let elements = new Map<number, HTMLElement>()
const plates = new Map<string, { el: HTMLElement; stage: Stage | null }>()
let heights = new Map<string, number[]>()

function blockElement(block: Flat, from = 0, to = Infinity): HTMLElement {
  if (block.t === 'html') return make('div', `block ${block.kind}`, block.html)
  if (block.t === 'summary') {
    const el = make('div', 'block summary')
    const b = make('button', '', `<span>${open.has(block.id) ? '▾' : '▸'}</span> ${block.html}`)
    b.setAttribute('aria-expanded', String(open.has(block.id)))
    b.dataset.fold = block.id
    el.append(b)
    return el
  }
  if (block.t === 'toc') {
    const c = chapters[block.chapter]
    const part = c.part && c.part !== chapters[block.chapter - 1]?.part ? `<h4>${c.part}</h4>` : ''
    return make('div', 'block toc', `${part}<a href="#ep${c.n}"><span>${c.n || ''}</span><span>${c.title}</span><span>${firstPage[block.chapter] ?? ''}</span></a>`)
  }
  if (block.t === 'visual') return make('div')
  const end = Math.min(to, block.lines.length)
  const lines = block.lines.slice(from, end).map((l) => `<span class="l">${l || ' '}</span>`)
  const el = make('div', `block code${from ? ' continued' : ''}`)
  el.innerHTML = `<pre class="${block.kind}" style="--columns:${block.columns}">${lines.join('')}</pre>`
  if (from === 0 && block.kind !== 'art') {
    const copy = make('button', 'copy', 'Copy')
    copy.addEventListener('click', async () => {
      const text = make('div', '', block.lines.join('\n')).textContent!
      await navigator.clipboard.writeText(text + '\n')
      copy.textContent = 'Copied'
      setTimeout(() => (copy.textContent = 'Copy'), 1200)
    })
    el.append(copy)
  }
  return el
}

function flatten(blocks: Block[]): Flat[] {
  return blocks.flatMap((b): Flat[] => {
    if (b.t !== 'fold') return [b]
    const summary: Flat = { t: 'summary', id: b.id, html: b.summary }
    return open.has(b.id) ? [summary, ...flatten(b.blocks)] : [summary]
  })
}

const contents: Flat[] = [
  { t: 'html', id: 'toc', kind: 'title', html: '<h2>Contents</h2>' },
  ...chapters.map((_, i): Flat => ({ t: 'toc', id: `toc${i}`, chapter: i })),
]

function measure(flat: Flat[]) {
  const inner = ruler.firstElementChild as HTMLElement
  const missing = flat.filter((b) => b.t !== 'visual' && !heights.has(b.id))
  if (!missing.length) return
  const els = missing.map((b) => blockElement(b))
  inner.replaceChildren(...els)
  missing.forEach((b, i) => {
    const lines = b.t === 'code' ? [...els[i].querySelectorAll<HTMLElement>('.l')].map((l) => l.getBoundingClientRect().height) : []
    heights.set(b.id, [els[i].getBoundingClientRect().height, ...lines])
  })
  inner.replaceChildren()
}

function paginate(flat: Flat[], chapter: number, room: number): void {
  let page: Page = { kind: 'text', chapter, pieces: [], visual: '' }
  let used = 0
  let waiting: string[] = []
  const flushPlates = () => {
    for (const visual of waiting) pages.push({ kind: 'plate', chapter, pieces: [], visual })
    waiting = []
  }
  const turn = () => {
    if (page.pieces.length) pages.push(page)
    page = { kind: 'text', chapter, pieces: [], visual: '' }
    used = 0
    flushPlates()
  }
  const sticky = (b: Flat) => (b.t === 'html' && ['title', 'part', 'heading', 'lead'].includes(b.kind)) || b.t === 'summary'
  const needs = (i: number): number => {
    const block = flat[i]
    const own = heights.get(block.id)?.[0] ?? 0
    const next = flat[i + 1]
    if (!sticky(block) || !next || next.t === 'visual') return own
    const after = heights.get(next.id)?.[0] ?? 0
    return own + (sticky(next) ? needs(i + 1) : Math.min(after, room * 0.3))
  }
  flat.forEach((block, i) => {
    if (block.t === 'visual') {
      waiting.push(block.visual)
      return
    }
    if (block.t === 'html' && block.kind === 'title' && used && page.pieces.some((p) => p.block.t !== 'html' || p.block.kind !== 'part') && chapter >= 0) {
      const onlyPart = page.pieces[0].block.t === 'html' && page.pieces[0].block.kind === 'part'
      if (!onlyPart) turn()
    }
    const anchored = double && flat[i + 1]?.t === 'visual' && pages.length % 2 === 0 && used > room * 0.72
    const [full, ...lines] = heights.get(block.id)!
    if (block.t === 'code' && (full > room || (used + full > room && full > room * 0.4))) {
      const frame = full - lines.reduce((a, b) => a + b, 0)
      let from = 0
      while (from < lines.length) {
        let to = from
        let sum = frame
        while (to < lines.length && used + sum + lines[to] <= room) sum += lines[to++]
        if (to - from < Math.min(5, lines.length - from) && used) {
          turn()
          continue
        }
        if (to === from) to++
        page.pieces.push({ block, from, to })
        used += sum
        from = to
        if (from < lines.length) turn()
      }
      return
    }
    if (used && (used + needs(i) > room || anchored)) turn()
    page.pieces.push({ block, from: 0, to: Infinity })
    used += full
  })
  turn()
}

function layout(keep: string | null) {
  const wide = book.clientWidth
  const tall = book.clientHeight - bar.offsetHeight
  double = wide >= 980 && wide > tall
  const margin = double ? 28 : 0
  pageWidth = Math.floor(double ? Math.min((wide - margin * 2) / 2, 720) : Math.min(wide, 720))
  pageHeight = Math.floor(Math.min(tall - margin * 1.2, double ? 1040 : 2000))
  const size = `${pageWidth}x${pageHeight}x${double}`
  if (book.dataset.size !== size) heights = new Map()
  book.dataset.size = size
  book.style.setProperty('--pw', `${pageWidth}px`)
  book.style.setProperty('--ph', `${pageHeight}px`)
  book.classList.toggle('single', !double)
  const inner = ruler.firstElementChild as HTMLElement
  const style = getComputedStyle(inner)
  const room = inner.clientHeight - parseFloat(style.paddingTop) - parseFloat(style.paddingBottom) - 1
  book.style.setProperty('--iw', `${inner.clientWidth - parseFloat(style.paddingLeft) - parseFloat(style.paddingRight)}px`)
  const flats = chapters.map((c) => flatten(c.blocks))
  measure([...contents, ...flats.flat()])
  pages = [{ kind: 'cover', chapter: -1, pieces: [], visual: '' }]
  paginate(contents, -1, room)
  firstPage = []
  flats.forEach((flat, i) => {
    firstPage[i] = pages.length
    paginate(flat, i, room)
  })
  if (double && pages.length % 2 === 0) pages.push({ kind: 'end', chapter: chapters.length - 1, pieces: [], visual: '' })
  elements = new Map()
  place.max = String(pages.length - 1)
  if (keep !== null) {
    const found = pageOf(keep)
    current = spreadStart(found >= 0 ? found : Math.min(current, pages.length - 1))
  }
  settle()
}

const pageOf = (id: string) =>
  id.startsWith('v.') ? pages.findIndex((p) => p.visual === id.slice(2)) : pages.findIndex((p) => p.pieces.some((piece) => piece.block.id === id))

const spreadStart = (p: number) => (double ? (p === 0 ? 0 : p - ((p + 1) % 2)) : p)
const visiblePages = (start: number): [number, number] => (double ? (start === 0 ? [-1, 0] : [start, start + 1]) : [-1, start])
const step = (direction: number) => {
  if (!double) return current + direction
  if (direction > 0) return current === 0 ? 1 : current + 2
  return current <= 1 ? 0 : current - 2
}

function plate(id: string) {
  const known = plates.get(id)
  if (known) return known
  const v = visuals.find((x) => x.id === id)!
  const el = make('section', 'plate', `<h3>${v.title}</h3><p class="intro">${v.text}</p><div class="stage"></div>`)
  const entry = { el, stage: null as Stage | null }
  plates.set(id, entry)
  return entry
}

function pageElement(index: number): HTMLElement {
  const page = pages[index]
  const found = elements.get(index)
  if (found) {
    if (page.kind === 'plate') found.querySelector('.inner')!.replaceChildren(plate(page.visual).el)
    return found
  }
  const el = make('article', `page ${page.kind} ${index % 2 ? 'verso' : 'recto'}`)
  const inner = make('div', 'inner')
  el.append(inner)
  if (page.kind === 'cover') {
    inner.innerHTML = '<canvas aria-hidden="true"></canvas><div class="title"><h1>Gaussian Splatting from Scratch</h1><p>A course in 25 episodes, with working visuals</p><button data-start>Open the book</button></div>'
    const camera = lookAt([2.1, 1.3, 2.3], [0.02, 0, 0], [0, 1, 0], 0.68, 440, 320)
    requestAnimationFrame(() => paint(inner.querySelector('canvas')!, render(trainedSpheres(), camera, white).raster.image))
  } else if (page.kind === 'plate') inner.append(plate(page.visual).el)
  else if (page.kind === 'end') inner.innerHTML = '<p class="finished">The end. Your trainer is the next page.</p>'
  else for (const p of page.pieces) inner.append(blockElement(p.block, p.from, p.to))
  if (page.kind !== 'cover') {
    const c = chapters[page.chapter]
    el.append(make('footer', '', `<span>${c ? (c.n ? `Episode ${c.n}: ${c.title}` : c.title) : ''}</span><span>${index}</span>`))
  }
  elements.set(index, el)
  if (elements.size > 24) {
    const shown = visiblePages(current)
    for (const key of elements.keys()) if (elements.size > 16 && !shown.includes(key) && Math.abs(key - index) > 4) elements.delete(key)
  }
  return el
}

const fill = (slot: HTMLElement, index: number) => slot.replaceChildren(...(pages[index] ? [pageElement(index)] : []))

function rest() {
  for (const { stage } of plates.values()) stage?.hide()
}

function settle() {
  rest()
  const [a, b] = visiblePages(current)
  fill(left, a)
  fill(right, b)
  spread.classList.toggle('closed', double && current === 0)
  for (const index of [a, b]) {
    const page = pages[index]
    if (page?.kind !== 'plate') continue
    const entry = plate(page.visual)
    if (!entry.stage) {
      entry.stage = new Stage(entry.el.querySelector('.stage')!)
      visuals.find((v) => v.id === page.visual)!.mount(entry.stage)
    }
    entry.stage.show()
  }
  place.value = String(current)
  const shown = pages[current === 0 ? 0 : a >= 0 ? a : b]
  const c = chapters[shown.chapter]
  where.textContent = c ? `${c.n ? `Episode ${c.n}` : 'Introduction'} · page ${current} of ${pages.length - 1}` : current ? 'Contents' : 'Cover'
  prevEdge.hidden = pick<HTMLButtonElement>('back').disabled = current === 0
  nextEdge.hidden = pick<HTMLButtonElement>('forward').disabled = step(1) >= pages.length
  remember()
}

const anchor = (): string | null => {
  const [a, b] = visiblePages(current)
  for (const index of [a, b]) {
    const page = pages[index]
    if (page?.kind === 'plate') return `v.${page.visual}`
    const piece = page?.pieces.find((p) => p.from === 0) ?? page?.pieces[0]
    if (piece) return piece.block.id
  }
  return null
}

function remember() {
  try {
    localStorage.setItem(STORE, JSON.stringify({ at: anchor() ?? undefined, open: [...open] }))
  } catch {
    return
  }
}

type Turn = { to: number; forward: boolean; leaf: HTMLElement; shades: HTMLElement[]; angle: number; frame: number }
let turning: Turn | null = null

function begin(to: number): Turn | null {
  finish()
  if (to < 0 || to >= pages.length || to === current) return null
  rest()
  const forward = to > current
  const [oldLeft, oldRight] = visiblePages(current)
  const [newLeft, newRight] = visiblePages(to)
  const leaf = make('div', 'leaf')
  const front = make('div', 'face front')
  const back = make('div', 'face back')
  leaf.append(front, back)
  const put = (slot: HTMLElement, index: number) => {
    if (pages[index]) slot.append(pageElement(index))
    else slot.append(make('div', 'page blank'))
  }
  if (double) {
    left.replaceChildren()
    right.replaceChildren()
    put(front, forward ? oldRight : newRight)
    put(back, forward ? newLeft : oldLeft)
    fill(left, forward ? oldLeft : newLeft)
    fill(right, forward ? newRight : oldRight)
  } else {
    right.replaceChildren()
    put(front, forward ? oldRight : newRight)
    back.append(make('div', 'page blank'))
    fill(right, forward ? newRight : oldRight)
  }
  const shades = [front, back].map((face) => {
    const shade = make('div', 'shade')
    face.append(shade)
    return shade
  })
  spread.append(leaf)
  spread.classList.remove('closed')
  turning = { to, forward, leaf, shades, angle: forward ? 0 : 180, frame: 0 }
  bend(turning.angle)
  return turning
}

function bend(angle: number) {
  if (!turning) return
  turning.angle = angle
  const lift = Math.sin((angle * Math.PI) / 180)
  turning.leaf.style.transform = `rotateY(${-angle}deg) skewY(${(-lift * 0.9).toFixed(2)}deg)`
  turning.shades[0].style.opacity = String(0.42 * lift)
  turning.shades[1].style.opacity = String(0.3 * lift)
}

function finish(cancel = false) {
  if (!turning) return
  cancelAnimationFrame(turning.frame)
  turning.leaf.remove()
  if (!cancel) current = turning.to
  turning = null
  settle()
}

function glide(goal: number, cancel = false) {
  const t = turning
  if (!t) return
  const from = t.angle
  const time = 130 + 4.2 * Math.abs(goal - from)
  const began = performance.now()
  const tick = (now: number) => {
    if (turning !== t) return
    const k = Math.min(1, Math.max(0, (now - began) / time))
    bend(from + (goal - from) * (k < 0.5 ? 2 * k * k : 1 - (-2 * k + 2) ** 2 / 2))
    if (k < 1) t.frame = requestAnimationFrame(tick)
    else finish(cancel)
  }
  t.frame = requestAnimationFrame(tick)
}

function go(page: number, animate = true) {
  const to = spreadStart(Math.min(pages.length - 1, Math.max(0, page)))
  if (turning) finish()
  if (to === current) return
  if (!animate || calm()) {
    current = to
    settle()
    return
  }
  const t = begin(to)
  if (t) glide(t.forward ? 180 : 0)
}

const turnBy = (direction: number) => {
  if (turning) finish()
  const to = step(direction)
  if (to >= 0 && to < pages.length) go(to)
}

function dragFrom(el: HTMLElement, direction: number) {
  let start: { x: number; moved: boolean } | null = null
  el.addEventListener('pointerdown', (e) => {
    start = { x: e.clientX, moved: false }
    el.setPointerCapture(e.pointerId)
  })
  el.addEventListener('pointermove', (e) => {
    if (!start) return
    if (!start.moved) {
      if (Math.abs(e.clientX - start.x) < 5 || calm()) return
      const to = step(direction)
      if (to < 0 || to >= pages.length || !begin(to)) return
      start.moved = true
    }
    follow(e.clientX)
  })
  const release = (e: PointerEvent) => {
    if (start?.moved) letGo(e.type === 'pointercancel')
    else if (start && e.type === 'pointerup') turnBy(direction)
    start = null
  }
  el.addEventListener('pointerup', release)
  el.addEventListener('pointercancel', release)
  el.addEventListener('click', (e) => {
    if (e.detail === 0) turnBy(direction)
  })
}

function follow(x: number) {
  if (!turning) return
  const box = right.getBoundingClientRect()
  const k = double ? (x - box.left) / box.width : (2 * (x - box.left)) / box.width - 1
  bend((Math.acos(Math.min(1, Math.max(-1, k))) * 180) / Math.PI)
}

function letGo(cancelled: boolean) {
  if (!turning) return
  const over = turning.forward ? turning.angle > 35 : turning.angle < 145
  const complete = over && !cancelled
  glide(turning.forward === complete ? 180 : 0, !complete)
}

dragFrom(prevEdge, -1)
dragFrom(nextEdge, 1)

let touch: { x: number; y: number; on: boolean } | null = null
spread.addEventListener(
  'touchstart',
  (e) => {
    const target = e.target as Element
    touch = e.touches.length > 1 || target.closest('.stage, .edge, .table, pre.art, button') ? null : { x: e.touches[0].clientX, y: e.touches[0].clientY, on: false }
  },
  { passive: true },
)
spread.addEventListener(
  'touchmove',
  (e) => {
    if (!touch) return
    const [dx, dy] = [e.touches[0].clientX - touch.x, e.touches[0].clientY - touch.y]
    if (!touch.on) {
      if (Math.abs(dy) > 12 && Math.abs(dy) > Math.abs(dx)) touch = null
      else if (Math.abs(dx) > 14) {
        const to = step(dx < 0 ? 1 : -1)
        if (to < 0 || to >= pages.length || !begin(to)) touch = null
        else touch.on = true
      }
      return
    }
    const travel = Math.min(1, Math.abs(dx) / (pageWidth * 0.8))
    bend(turning?.forward ? 180 * travel : 180 - 180 * travel)
  },
  { passive: true },
)
for (const type of ['touchend', 'touchcancel'] as const)
  spread.addEventListener(type, () => {
    if (touch?.on) letGo(type === 'touchcancel')
    touch = null
  })

const plainText = (html: string) => make('div', '', html).textContent!.replace(/\s+/g, ' ')
type Entry = { chapter: number; id: string; folds: string[]; text: string }
let index: Entry[] | null = null

function searchable(): Entry[] {
  if (index) return index
  const out: Entry[] = []
  const walk = (blocks: Block[], chapter: number, folds: string[]) => {
    for (const b of blocks) {
      if (b.t === 'fold') walk(b.blocks, chapter, [...folds, b.id])
      else {
        const v = b.t === 'visual' ? visuals.find((x) => x.id === b.visual)! : null
        out.push({ chapter, id: b.id, folds, text: b.t === 'html' ? plainText(b.html) : b.t === 'code' ? plainText(b.lines.join(' ')) : `${v!.title}. ${v!.text}` })
      }
    }
  }
  chapters.forEach((c, i) => walk(c.blocks, i, []))
  return (index = out)
}

const safe = (s: string) => s.replace(/&/g, '&amp;').replace(/</g, '&lt;')

function list() {
  const query = search.value.trim().toLowerCase()
  if (query.length < 2) {
    const shown = pages[visiblePages(current).find((p) => p >= 0)!]?.chapter
    results.innerHTML = chapters
      .map((c, i) => {
        const part = c.part && c.part !== chapters[i - 1]?.part ? `<h4>${c.part}</h4>` : ''
        const items = c.blocks.flatMap((b) => (b.t === 'visual' ? [`<a class="sub" href="#" data-go="${b.id}">${b.title}</a>`] : []))
        return `${part}<a href="#ep${c.n}" ${i === shown ? 'aria-current="true"' : ''}><span>${c.n || ''}</span>${c.title}</a>${items.join('')}`
      })
      .join('')
    results.querySelector('[aria-current]')?.scrollIntoView({ block: 'center' })
    return
  }
  const hits = searchable().filter((e) => e.text.toLowerCase().includes(query))
  results.innerHTML =
    `<p class="count">${hits.length ? `${hits.length} ${hits.length === 1 ? 'place' : 'places'}${hits.length > 60 ? ', first 60 shown' : ''}` : 'Nothing found. Try a shorter word.'}</p>` +
    hits
      .slice(0, 60)
      .map((h) => {
        const at = h.text.toLowerCase().indexOf(query)
        const from = Math.max(0, at - 50)
        const c = chapters[h.chapter]
        return `<a class="hit" href="#" data-go="${h.id}" data-folds="${h.folds.join(' ')}"><b>${c.n ? `Episode ${c.n}` : 'Introduction'}</b>${h.folds.length ? ' (folded)' : ''}<br>${from ? '…' : ''}${safe(h.text.slice(from, at))}<mark>${safe(h.text.slice(at, at + query.length))}</mark>${safe(h.text.slice(at + query.length, at + 90))}</a>`
      })
      .join('')
}

function togglePanel(show: boolean) {
  panel.hidden = !show
  pick('contents').setAttribute('aria-expanded', String(show))
  if (!show) return
  list()
  search.focus()
}

search.addEventListener('input', list)
pick('contents').addEventListener('click', () => togglePanel(panel.hidden))
pick('close').addEventListener('click', () => togglePanel(false))
pick('back').addEventListener('click', () => turnBy(-1))
pick('forward').addEventListener('click', () => turnBy(1))
place.addEventListener('input', () => go(Number(place.value), false))

document.addEventListener('click', (e) => {
  const target = e.target as Element
  const fold = target.closest<HTMLElement>('[data-fold]')
  if (fold) {
    const id = fold.dataset.fold!
    if (!open.delete(id)) open.add(id)
    layout(id)
    spread.querySelector<HTMLElement>(`[data-fold="${id}"]`)?.focus({ preventScroll: true })
    return
  }
  if (target.closest('[data-start]')) {
    go(1)
    return
  }
  const link = target.closest<HTMLAnchorElement>('a')
  if (!link) {
    if (!panel.hidden && !target.closest('.panel, .bar')) togglePanel(false)
    return
  }
  const href = link.getAttribute('href')!
  if (!href.startsWith('#')) {
    link.target = '_blank'
    link.rel = 'noreferrer'
    return
  }
  e.preventDefault()
  const id = link.dataset.go
  if (id) {
    const folds = (link.dataset.folds ?? '').split(' ').filter((f) => f && !open.has(f))
    if (folds.length) {
      folds.forEach((f) => open.add(f))
      layout(anchor())
    }
    go(pageOf(id))
  } else go(firstPage[chapters.findIndex((c) => `#ep${c.n}` === href)])
  togglePanel(false)
})

document.addEventListener('keydown', (e) => {
  if (e.key === 'Escape' && !panel.hidden) {
    togglePanel(false)
    pick('contents').focus()
    return
  }
  if ((e.key === '/' || (e.key === 'f' && (e.metaKey || e.ctrlKey))) && document.activeElement !== search) {
    e.preventDefault()
    togglePanel(true)
    return
  }
  if (e.defaultPrevented || e.metaKey || e.ctrlKey || e.altKey || (e.target as Element).closest('input')) return
  const moves: Record<string, () => void> = {
    ArrowRight: () => turnBy(1),
    PageDown: () => turnBy(1),
    ArrowLeft: () => turnBy(-1),
    PageUp: () => turnBy(-1),
    Home: () => go(0),
    End: () => go(pages.length - 1),
  }
  const move = moves[e.key]
  if (!move) return
  e.preventDefault()
  move()
})

let timer = 0
let known = ''
new ResizeObserver(() => {
  const now = `${book.clientWidth}x${book.clientHeight}`
  if (now === known) return
  known = now
  clearTimeout(timer)
  timer = window.setTimeout(() => {
    finish()
    layout(anchor())
  }, 120)
}).observe(book)

known = `${book.clientWidth}x${book.clientHeight}`
layout(saved.at ?? null)

const fromHash = () => {
  const match = /^#(ep\d+|v\..+)$/.exec(location.hash)
  if (!match) return
  const page = match[1].startsWith('ep') ? firstPage[chapters.findIndex((c) => `ep${c.n}` === match[1])] : pageOf(match[1])
  if (page >= 0) go(page, false)
}
fromHash()
addEventListener('hashchange', fromHash)

Object.assign(window, {
  gsBook: {
    go: (p: number) => go(p, false),
    openAll() {
      for (const c of chapters) for (const b of c.blocks) if (b.t === 'fold') open.add(b.id)
      layout(anchor())
    },
    state: () => ({ current, double, pages: pages.map((p) => ({ kind: p.kind, chapter: p.chapter, visual: p.visual })) }),
  },
})
