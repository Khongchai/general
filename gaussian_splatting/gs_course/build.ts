import { readFileSync, writeFileSync } from 'node:fs'
import { build } from 'esbuild'
import { Marked, type Token, type Tokens } from 'marked'
import type { Block, Chapter } from './src/content.ts'

const here = new URL('.', import.meta.url).pathname
const source = readFileSync(`${here}../gs_course.md`, 'utf8')
const output = `${here}../gs_course.html`

const escape = (s: string) => s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;')

function boxTable(text: string): string[] | null {
  const lines = text.replace(/\n+$/, '').split('\n')
  if (!/^\+[-+]+\+$/.test(lines[0]) || !lines.some((l) => /^\+[=+]+\+$/.test(l))) return null
  const marks = [...lines[0]].flatMap((c, i) => (c === '+' ? [i] : []))
  const cut = (line: string) => marks.slice(1).map((end, i) => [...line].slice(marks[i] + 1, end).join('').trim())
  const merge = (rows: string[][]) => rows[0].map((_, i) => rows.map((r) => r[i]).filter(Boolean).join(' '))
  const split = lines.findIndex((l) => l.startsWith('+='))
  const head = merge(lines.slice(1, split).map(cut))
  const body = lines.slice(split + 1, -1)
  const rows: string[][] = []
  if (body.some((l) => l.startsWith('+-'))) {
    let group: string[][] = []
    for (const line of [...body, '+-']) {
      if (!line.startsWith('+-')) group.push(cut(line))
      else {
        rows.push(merge(group))
        group = []
      }
    }
  } else rows.push(...body.map(cut))
  const row = (tag: string, cells: string[]) => `<tr>${cells.map((c) => `<${tag}>${escape(c)}</${tag}>`).join('')}</tr>`
  const size = rows.length > 8 ? Math.ceil(rows.length / 2) : rows.length
  const parts = Array.from({ length: Math.ceil(rows.length / size) }, (_, i) => rows.slice(i * size, (i + 1) * size))
  return parts.map((p) => `<div class="table"><table><thead>${row('th', head)}</thead><tbody>${p.map((r) => row('td', r)).join('')}</tbody></table></div>`)
}

const keywords = /\b(import|export|from|type|const|let|function|return|if|else|for|of|in|new|class|constructor|throw|continue|break|while|as|async|await|true|false|null|undefined|Infinity)\b/

function highlight(line: string): string {
  const pattern = /(\/\/.*$)|('(?:[^'\\]|\\.)*'|`[^`]*`)|\b(\d[\w.]*)\b|([A-Za-z_$][\w$]*)|([\s\S])/g
  let out = ''
  for (const m of line.matchAll(pattern)) {
    const text = escape(m[0])
    const kind = m[1] ? 'c' : m[2] ? 's' : m[3] ? 'n' : m[4] && keywords.test(m[0]) ? 'k' : ''
    out += kind ? `<i class="${kind}">${text}</i>` : text
  }
  return out
}

function codeBlock(token: Tokens.Code): Extract<Block, { t: 'code' }> {
  const lines = token.text.replace(/\n+$/, '').split('\n')
  const shell = !token.lang && /^(curl|brew|tar|colmap|ffmpeg|sips|node|mkdir|head|xattr) /.test(token.text)
  const columns = Math.max(...lines.map((l) => [...l].length))
  const kind = token.lang === 'ts' ? 'ts' : shell || (columns > 92 && !token.text.includes('►')) ? 'sh' : 'art'
  return { t: 'code', id: '', kind, columns, lines: lines.map(kind === 'ts' ? highlight : escape) }
}

const codeHtml = (b: Extract<Block, { t: 'code' }>) =>
  `<pre class="${b.kind}" style="--columns:${b.columns}">${b.lines.map((l) => `<span class="l">${l || ' '}</span>`).join('')}</pre>`

const marked = new Marked({
  renderer: {
    code(token) {
      return boxTable(token.text)?.join('') ?? codeHtml(codeBlock(token))
    },
  },
})

function linkEpisodes(html: string, own: number): string {
  let inside = 0
  return html
    .split(/(<[^>]+>)/)
    .map((part) => {
      if (/^<(a|code|pre|summary)\b/.test(part)) inside++
      else if (/^<\/(a|code|pre|summary)>/.test(part)) inside--
      else if (!inside && !part.startsWith('<'))
        return part.replace(/\b([Ee]pisode) (\d+)\b/g, (all, word, n) => (Number(n) === own ? all : `<a href="#ep${n}">${word} ${n}</a>`))
      return part
    })
    .join('')
}

const chapters: Chapter[] = [{ n: 0, title: 'How this course works', part: '', blocks: [] }]
const tokens = marked.lexer(source)
const textOf = (html: string) => html.replace(/<[^>]+>/g, '').replace(/&lt;/g, '<').replace(/&gt;/g, '>').replace(/&quot;/g, '"').replace(/&#39;/g, "'").replace(/&amp;/g, '&')

let stack: Block[][] = [chapters[0].blocks]
let pendingPart: Block[] = []
let part = ''
let counter = 0

const add = (block: Block) => {
  const chapter = chapters[chapters.length - 1]
  block.id = `${chapter.n}.${counter++}`
  stack[stack.length - 1].push(block)
}
const html = (token: Token) => linkEpisodes(marked.parser([token]).trim(), chapters[chapters.length - 1].n)

for (const token of tokens) {
  if (token.type === 'space' || token.type === 'hr') continue
  if (token.type === 'heading') {
    const episode = /^Episode (\d+): (.*)$/.exec(token.text)
    if (episode) {
      const blocks: Block[] = []
      chapters.push({ n: Number(episode[1]), title: episode[2].replace(/`/g, ''), part, blocks })
      stack = [blocks]
      counter = 0
      for (const block of pendingPart) add(block)
      pendingPart = []
      add({ t: 'html', id: '', kind: 'title', html: `<h2><span>Episode ${episode[1]}</span>${marked.parseInline(episode[2])}</h2>` })
      continue
    }
    if (token.depth === 1 && token.text.startsWith('Part ')) {
      part = token.text
      stack = [pendingPart]
      add({ t: 'html', id: '', kind: 'part', html: `<h1>${escape(token.text)}</h1>` })
      continue
    }
    if (token.depth === 1) continue
    add({ t: 'html', id: '', kind: 'heading', html: `<h3>${marked.parseInline(token.text)}</h3>` })
    continue
  }
  if (token.type === 'html') {
    const raw = token.raw.trim()
    const summary = /<summary>(.*?)<\/summary>/s.exec(raw)
    if (raw.startsWith('<details>') && summary) {
      const fold: Block = { t: 'fold', id: '', summary: summary[1], blocks: [] }
      add(fold)
      stack.push(fold.blocks)
    } else if (raw === '</details>') stack.pop()
    else throw new Error(`Unhandled HTML in the course: ${raw.slice(0, 80)}`)
    continue
  }
  if (token.type === 'code') {
    const tables = boxTable(token.text)
    if (tables) for (const table of tables) add({ t: 'html', id: '', kind: 'table', html: table })
    else add(codeBlock(token as Tokens.Code))
    continue
  }
  if (token.type === 'list') {
    const list = token as Tokens.List
    const first = Number(list.start) || 1
    list.items.forEach((item, i) => add({ t: 'html', id: '', kind: 'item', html: html({ ...list, start: list.ordered ? first + i : '', items: [item] } as Tokens.List) }))
    continue
  }
  const body = html(token)
  add({ t: 'html', id: '', kind: body.endsWith(':</p>') ? 'lead' : 'text', html: body })
}

const placements = await build({
  entryPoints: [`${here}src/visuals/index.ts`],
  bundle: true,
  write: false,
  format: 'esm',
  platform: 'neutral',
})
const { visuals } = (await import(`data:text/javascript;base64,${Buffer.from(placements.outputFiles[0].contents).toString('base64')}`)) as {
  visuals: { id: string; episode: number; after: string; title: string }[]
}
const seen = new Set<string>()
for (const v of visuals) {
  if (seen.has(v.id)) throw new Error(`Two visuals share the id ${v.id}`)
  seen.add(v.id)
  const chapter = chapters.find((c) => c.n === v.episode)
  if (!chapter) throw new Error(`Visual ${v.id}: there is no episode ${v.episode}`)
  const matches = chapter.blocks.flatMap((b, i) => {
    const text = b.t === 'html' ? textOf(b.html) : b.t === 'code' ? textOf(b.lines.join('\n')) : ''
    return text.includes(v.after) ? [i] : []
  })
  if (matches.length !== 1) throw new Error(`Visual ${v.id}: "${v.after}" matches ${matches.length} blocks in episode ${v.episode}, it must match exactly 1`)
  let at = matches[0] + 1
  while (chapter.blocks[at]?.t === 'visual') at++
  chapter.blocks.splice(at, 0, { t: 'visual', id: `v.${v.id}`, visual: v.id, title: v.title })
}

const bundle = await build({
  entryPoints: [`${here}src/book.ts`],
  bundle: true,
  write: false,
  format: 'iife',
  target: 'es2022',
  minify: true,
  charset: 'utf8',
})
const css = await build({ entryPoints: [`${here}src/book.css`], bundle: true, write: false, minify: true, charset: 'utf8' })
const inline = (text: string) => text.replace(/<\/(script)/gi, '<\\/$1').replace(/<!--/g, '<\\!--')
const page = `<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Gaussian Splatting from Scratch</title>
<style>${css.outputFiles[0].text}</style>
</head>
<body>
<div id="book"></div>
<script type="application/json" id="content">${JSON.stringify(chapters).replace(/</g, '\\u003c')}</script>
<script>${inline(bundle.outputFiles[0].text)}</script>
</body>
</html>
`
writeFileSync(output, page)
console.log(`gs_course.html: ${chapters.length - 1} episodes, ${visuals.length} visuals, ${(page.length / 1024).toFixed(0)} KB`)
