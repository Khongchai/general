---
name: gs-course-book
description: How the Gaussian splatting course book (gs_course.html) is built, and how to change its text, add a visual or fix a page. Use for any request about the course, the book, its visuals or an episode.
---

# The Gaussian splatting course book

`gs_course.html` is generated. Never edit it by hand. It is one self-contained file that opens from disk, with no network access.

| What | Where |
|---|---|
| Course text, the only source | `../gs_course.md` |
| The book the reader opens | `../gs_course.html` |
| Visuals, one object each | `src/visuals/*.ts`, listed in `src/visuals/index.ts` |
| Helpers for visuals | `src/kit.ts` |
| Pages, turning, contents, search, saved place | `src/book.ts`, `src/book.css` |
| Markdown to blocks, bundling | `build.ts` |
| Headless test | `check.ts` |
| Copies of the course's reference solutions | `src/engine/` |
| Trained sphere scene from episode 24 | `src/scene-data.ts` |

No framework: TypeScript, bundled by esbuild, with marked as the markdown parser.

## Commands

Run in this folder. Node 24 and Google Chrome are needed.

```
npm install                          once
npm run build                        writes ../gs_course.html
npm run check                        types, build, then the headless test (about 30 s)
node check.ts --visual=look-at       one visual only
```

`check.ts` opens every page at four window sizes with all answers unfolded, moves every control, and reports script errors, content that doesn't fit, and NaN in numbers. Screenshots go to `shots/`. Look at the ones you changed: the test can't tell whether a picture is clear or correct.

## Who reads it

The reader works through the course alone and asks questions in chat. They know basic derivatives and some trigonometry, and write TypeScript.

- Derive first, then state the result. Never open with an unexplained conclusion.
- Use small concrete numbers and worked examples.
- Use plain words. No metaphors.
- Use the same names as the course: `eye`, `target`, `point_in_world`, `point_from_camera`, `R`, `t`.
- No comments in any code, including the code in this folder.

When the reader asks for a visual or an artifact about the course, add it to this book instead of making a separate page. When a question shows that a paragraph is unclear, fix the paragraph in `gs_course.md` and rebuild.

## Changing the text

Edit `gs_course.md`, then build. The build understands:

- `# Part N: ...`, `## Episode N: ...` and `###` headings. An episode starts a new page.
- Boxed ASCII tables inside ```text fences. They become real tables. Keep them as ASCII, because the reader also reads the raw file.
- Fences marked `ts` are highlighted and wrapped. Other fences are kept as drawn, unless they are wider than 92 columns.
- `<details><summary>...</summary>` for answers. It is the only HTML allowed, and the build stops on any other.
- A `> ` blockquote becomes a highlighted box. Keep it for the key idea of a section.
- "episode 12" in running text becomes a link.

If a reference solution changes, make the same change in `src/engine/`. Those files are copies, and the visuals run on them.

## Adding a visual

Each visual fills one page and is placed after a paragraph, on the next free page. Add an object to a file in `src/visuals/` and to that file's exported list:

```ts
const example: Visual = {
  id: 'my-visual',
  episode: 6,
  after: 'words from the paragraph it belongs to',
  title: 'What it shows, in a few words',
  text: 'One to three sentences: what to do and what to notice.',
  mount(s) {
    const svg = s.svg()
    const plane = new Plane(s, svg, [-5, 5], [-4, 4])
    const angle = s.slider('θ', { min: 0, max: 90, value: 30, step: 1, digits: 0, unit: '°' })
    const show = s.readout()
    s.draw(() => {
      const t = (angle.v * Math.PI) / 180
      plane.begin().grid().arrow([0, 0], [3 * Math.cos(t), 3 * Math.sin(t)], { color: 'var(--red)', label: 'a' }).end()
      show(`cos θ = ${num(Math.cos(t))}`)
    })
  },
}
```

- `after` must match exactly one top-level block of that episode, as plain text without markdown marks. Text inside folded answers doesn't count. The build stops if it matches none or several, so rewording a paragraph can require updating `after`.
- `mount` runs once, when the page is first shown. Put drawing in `s.draw`, which runs again after any control changes or the page resizes. Put animation and training in `s.tick`, which stops when the page is turned.
- `Stage` has `svg`, `canvas`, `overlay`, `newRow`, `slider`, `choice`, `toggle`, `button`, `readout`, `note`. `Plane` draws 2D with draggable `handle`s, `Space` with `orbit` draws 3D, `paint` puts an engine image on a canvas, and `flatPlane` is for charts whose range changes.
- Compute with `src/engine/` instead of writing the math again, so the book agrees with the course.
- Show the live numbers in the readout, in the same form as the formula on the facing page.
- Colors are CSS variables that work in light and dark: `--red`, `--blue`, `--ochre`, `--green`, `--plum`, `--teal`, `--ink`, `--soft`, `--faint`, `--rule`. Cameras use red for right, ochre for down, blue for forward.
- Keep readout lines under about 75 characters. Longer ones shrink, and on a phone they become hard to read.
- Start in a state that already shows the point.

## How pages are made

`book.ts` measures every block once, then fills pages in order. Long code is split across pages, other blocks are not. Opening an answer or resizing the window lays out the whole book again, so page numbers depend on the window. Link to content with `#ep6` or `#v.look-at`, never with a page number. The reader's place and opened answers are kept in `localStorage` under `gs-book`. Places are stored as block ids such as `6.14`, so adding paragraphs can shift a saved place slightly.
