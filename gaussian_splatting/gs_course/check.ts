import { mkdirSync } from 'node:fs'
import { chromium, type Page } from 'playwright-core'

const file = new URL('../gs_course.html', import.meta.url).href
const shots = new URL('shots/', import.meta.url).pathname
const onlyVisual = process.argv.find((a) => a.startsWith('--visual='))?.slice(9)
mkdirSync(shots, { recursive: true })

const sizes: [string, number, number, 'light' | 'dark'][] = [
  ['laptop', 1440, 820, 'light'],
  ['small-laptop', 1280, 680, 'dark'],
  ['tablet', 820, 1100, 'light'],
  ['phone', 390, 780, 'light'],
]
const problems: string[] = []
const browser = await chromium.launch({ channel: 'chrome' })

type Book = { go(p: number): void; openAll(): void; state(): { current: number; double: boolean; pages: { kind: string; chapter: number; visual: string }[] } }

const state = (page: Page) => page.evaluate(() => (window as unknown as { gsBook: Book }).gsBook.state())
const go = (page: Page, p: number) => page.evaluate((n) => (window as unknown as { gsBook: Book }).gsBook.go(n), p)

const overflow = (page: Page) =>
  page.evaluate(() => {
    const found: string[] = []
    if (document.documentElement.scrollWidth > innerWidth) found.push('the window scrolls sideways')
    for (const inner of document.querySelectorAll<HTMLElement>('.slot .inner')) {
      const over = inner.scrollHeight - inner.clientHeight
      if (over > 2 && !(innerWidth < 500 && inner.children.length === 1)) found.push(`page content is ${over}px too tall: ${inner.textContent!.slice(0, 50)}`)
      for (const el of inner.querySelectorAll<HTMLElement>('.readout, div.table, pre')) {
        if (el.matches('pre')) continue
        if (el.scrollWidth > el.clientWidth + 2) found.push(`scrolls sideways by ${el.scrollWidth - el.clientWidth}px: ${el.textContent!.slice(0, 50)}`)
      }
      for (const el of inner.querySelectorAll<HTMLElement>('figure')) if (el.clientHeight < 85) found.push(`figure only ${el.clientHeight}px tall`)
      for (const el of inner.querySelectorAll<HTMLElement>('.readout, .stage')) if (/NaN|undefined|Infinity/.test(el.textContent!)) found.push(`bad number: ${el.textContent!.slice(0, 90)}`)
    }
    return found
  })

async function visit([name, width, height, scheme]: (typeof sizes)[number]) {
  const page = await browser.newPage({ viewport: { width, height }, colorScheme: scheme })
  let at = 'start'
  const report = (text: string) => problems.push(`${name}, ${at}: ${text}`)
  page.on('pageerror', (e) => report(e.stack ?? e.message))
  page.on('console', (m) => m.type() === 'error' && report(m.text()))
  const began = Date.now()
  await page.goto(file)
  const loaded = Date.now() - began
  if (!onlyVisual) await page.screenshot({ path: `${shots}${name}-cover.png` })
  const closed = (await state(page)).pages.length
  await page.evaluate(() => (window as unknown as { gsBook: Book }).gsBook.openAll())
  const { pages, double } = await state(page)
  for (let p = 0; p < pages.length; p += double && p > 0 ? 2 : 1) {
    const shown = double && p > 0 ? [pages[p], pages[p + 1]] : [pages[p]]
    if (onlyVisual && !shown.some((s) => s?.visual === onlyVisual)) continue
    at = `page ${p}${shown.map((s) => (s?.visual ? ` [${s.visual}]` : '')).join('')}`
    await go(page, p)
    for (const text of await overflow(page)) report(text)
    if (shown.some((s) => s?.kind === 'plate')) {
      await page.waitForTimeout(60)
      const visual = shown.find((s) => s?.visual)!.visual
      if (name !== 'tablet') await page.screenshot({ path: `${shots}${name}-${visual}.png` })
      await page.evaluate(async () => {
        const frame = () => new Promise((r) => requestAnimationFrame(r))
        for (const input of document.querySelectorAll<HTMLInputElement>('.slot .stage input')) {
          if (input.type === 'checkbox') {
            input.click()
            await frame()
            continue
          }
          const keep = input.value
          for (const v of [input.min, input.max, keep]) {
            input.value = v
            input.dispatchEvent(new Event('input', { bubbles: true }))
            await frame()
          }
        }
        for (const b of document.querySelectorAll<HTMLButtonElement>('.slot .stage button')) {
          b.click()
          await frame()
          await frame()
        }
      })
      for (const text of await overflow(page)) report(`after using the controls: ${text}`)
      if (name === 'laptop') await page.screenshot({ path: `${shots}used-${visual}.png` })
    }
  }
  console.log(`${name}: loaded in ${loaded} ms, ${closed} pages folded, ${pages.length} with every answer open`)
  await page.close()
}

async function behave() {
  const page = await browser.newPage({ viewport: { width: 1440, height: 820 } })
  const expect = (ok: boolean, text: string) => ok || problems.push(`behavior: ${text}`)
  page.on('pageerror', (e) => problems.push(`behavior: ${e.message}`))
  const current = async () => (await state(page)).current
  const settled = () => page.waitForFunction(() => !document.querySelector('.leaf'))
  await page.goto(file)
  await page.click('[data-start]')
  await page.waitForTimeout(430)
  await page.screenshot({ path: `${shots}turning.png` })
  await settled()
  expect((await current()) === 1, 'the cover button opens the first spread')
  await page.keyboard.press('ArrowRight')
  await settled()
  expect((await current()) === 3, 'the right arrow key turns one leaf')
  const edge = (await page.locator('.edge.next').boundingBox())!
  const [x, y] = [edge.x + edge.width / 2, edge.y + edge.height / 2]
  await page.mouse.move(x, y)
  await page.mouse.down()
  await page.mouse.move(x - 500, y, { steps: 8 })
  await page.screenshot({ path: `${shots}dragging.png` })
  await page.mouse.move(x - 1000, y, { steps: 8 })
  await page.mouse.up()
  await settled()
  expect((await current()) === 5, 'dragging the edge across turns the leaf')
  await page.mouse.move(x, y)
  await page.mouse.down()
  await page.mouse.move(x - 60, y, { steps: 4 })
  await page.mouse.up()
  await settled()
  expect((await current()) === 5, 'letting go early drops the leaf back')
  await page.mouse.click(x, y)
  await settled()
  expect((await current()) === 7, 'clicking the edge turns the leaf')
  await page.mouse.click(edge.x - 1320, y)
  await settled()
  expect((await current()) === 5, 'clicking the left edge turns back')
  await page.keyboard.press('/')
  await page.keyboard.type('rodrigues')
  await page.screenshot({ path: `${shots}search.png` })
  await page.click('.hit')
  await settled()
  expect(await page.locator('.slot', { hasText: 'Rodrigues' }).first().isVisible(), 'a search result inside a fold opens the fold and its page')
  const place = await page.locator('#where').textContent()
  await page.reload()
  expect((await page.locator('#where').textContent()) === place, 'reloading returns to the same page')
  await page.setViewportSize({ width: 700, height: 900 })
  await page.waitForTimeout(500)
  expect((await page.locator('.slot.right').textContent())!.length > 20, 'resizing keeps a page on screen')
  await page.click('#contents')
  await page.click('#results a[href="#ep6"]')
  await settled()
  expect(await page.locator('.slot', { hasText: 'Cameras' }).first().isVisible(), 'the contents panel jumps to episode 6')
  await page.close()
}

if (onlyVisual) await Promise.all(sizes.slice(0, 1).map(visit))
else await Promise.all([behave(), ...sizes.map(visit)])
await browser.close()
if (problems.length) {
  console.log(`${problems.length} problems`)
  for (const p of problems) console.log(' ', p)
  process.exitCode = 1
} else console.log('no problems found')
