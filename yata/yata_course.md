# Build YATA from scratch: a course in 11 episodes

This course has you build a small version of the CRDT algorithm that Yjs uses, YATA ("Yet Another Transformation Approach"). You start with the problem it solves, and by episode 10 you have a document with shared text and a shared map that any number of peers can edit offline and sync in any order.

Each episode builds on the previous one. Put episode N in `yata_N.ts` next to this file and start it by copying `yata_{N-1}.ts`.

## How each episode is laid out

- **Goal**: what you will have at the end.
- **Concepts**: the idea, explained before any code.
- **Build**: the types and functions to write.
- **Checkpoint**: tests to paste at the bottom of your file. When they pass, you are done.
- **Questions**: things to reason about. Bring your answers back and we can go through them.
- **Reference solution**: collapsed. Try first, then open it. Every reference solution in this file has been run and passes its checkpoint.

## Setup

You have Node 24, which runs TypeScript files directly by removing the type annotations:

```sh
node yata/yata_1.ts
node --watch yata/yata_5.ts
```

Because Node only removes types, avoid TypeScript syntax that generates code: no `enum`, no `namespace`, no constructor parameter properties. Plain types, functions and objects work.

Every file starts with:

```ts
import test from 'node:test'
import assert from 'node:assert/strict'
```

Running the file runs its `test(...)` calls and prints a pass/fail summary.

## Course map

| # | Episode | You end up with |
|---|---|---|
| 1 | Why index-based edits break | A failing example of two peers diverging |
| 2 | Every character gets an ID | A local document of items with unique IDs |
| 3 | Insert relative to a neighbor | Inserts that reference an origin item; concurrent inserts still diverge |
| 4 | Tie-break by client | Convergence for concurrent inserts, and a bug in where local inserts land |
| 5 | Right origins and the YATA integrate | The core algorithm |
| 6 | Deleting with tombstones | Deletes that commute with inserts |
| 7 | Out-of-order delivery | State vectors and a pending queue |
| 8 | Syncing two replicas | Yjs-style state vector sync with a delete set |
| 9 | Fuzz testing | A randomized test that checks convergence over thousands of runs |
| 10 | A map from the same parts | Y.Map semantics and whiteboard data modelling |
| 11 | From this code to real Yjs | A reading guide to the Yjs source |

Episodes 1 to 4 are short. Episode 5 is the important one; take your time on it.

---

## Episode 1: Why index-based edits break

**Goal**: see two replicas of the same text end up different.

### Concepts

The obvious way to describe an edit is by position: "insert `b` at index 1", "delete index 0". On one machine this works. With two people editing at the same time, each person applies their own edit first and the other person's edit second. The second edit was described relative to a text that no longer exists on that machine.

Start with `"ac"`. Alice inserts `b` at index 1. Bob deletes index 0.

- Alice: `"ac"` → `"abc"` → delete index 0 → `"bc"`
- Bob: `"ac"` → `"c"` → insert `b` at index 1 → `"cb"`

Both applied the same two operations and got different results. A replicated data structure where every replica converges to the same state after receiving the same set of operations, in any order, without coordination, is a **CRDT** (Conflict-free Replicated Data Type). Index-based operations are not a CRDT.

There are two families of fixes:

1. **Operational Transformation (OT)**: before applying a remote op, rewrite its index to account for concurrent local ops ("Bob's insert at 1 must become an insert at 0 because Alice deleted index 0"). Google Docs uses this. It needs a transform function for every pair of op types, and in practice a central server that decides the order of ops.
2. **CRDTs**: stop using indexes in operations. Give every character a permanent identity and describe edits relative to those identities. This is the route Yjs takes, and the rest of this course.

### Build

```ts
type Op = { type: 'insert'; index: number; char: string } | { type: 'delete'; index: number }
function apply(text: string, op: Op): string
```

### Checkpoint

```ts
test('index-based ops diverge when applied in different orders', () => {
  const start = 'ac'
  const alice: Op = { type: 'insert', index: 1, char: 'b' }
  const bob: Op = { type: 'delete', index: 0 }
  const aliceSees = apply(apply(start, alice), bob)
  const bobSees = apply(apply(start, bob), alice)
  assert.equal(aliceSees, 'bc')
  assert.equal(bobSees, 'cb')
})
```

### Questions

These are optional thought exercises about OT, the approach Yjs does not use. Episode 2 does not depend on them.

1. `transform(op, against)` rewrites `op` so it still means the same thing after `against` has been applied. For example, `transform(insert(1, 'b'), delete(0))` is `insert(0, 'b')`. Sketch or write one that adjusts an insert's index when a concurrent delete happened at a lower index. How many cases do you need to cover insert/insert, insert/delete, delete/insert and delete/delete? What do you do when two inserts have the same index?
2. Three peers each make one concurrent edit. How many transforms does each peer run? What if peers are offline for an hour and make 500 edits each?

<details>
<summary>Reference solution</summary>

```ts
type Op = { type: 'insert'; index: number; char: string } | { type: 'delete'; index: number }

function apply(text: string, op: Op): string {
  if (op.type === 'insert') return text.slice(0, op.index) + op.char + text.slice(op.index)
  return text.slice(0, op.index) + text.slice(op.index + 1)
}
```

</details>

---

## Episode 2: Every character gets an ID

**Goal**: a local document where every character is an item with a unique, permanent ID.

### Concepts

Each peer has a **client ID**, a number unique to that peer. Each peer also keeps a **clock**, a counter it increments every time it creates an item. The pair `(client, clock)` is unique across all peers without any coordination: no other peer uses your client number, and you never reuse a clock value.

```
{ client: 1, clock: 0 }   first item Alice created
{ client: 1, clock: 1 }   second item Alice created
{ client: 2, clock: 0 }   first item Bob created
```

The ID says who made the item and in what order that person made their items. It says nothing about where the item sits in the text. Position is decided by the list order, and later episodes decide that order.

In Yjs this is the `ID` class, and the clock is per client, the same as here. Yjs client IDs are random 32-bit numbers generated for each `Y.Doc` instance.

### Build

```ts
type ID = { client: number; clock: number }
type Item = { id: ID; content: string }
type Doc = { client: number; clock: number; items: Item[] }

function createDoc(client: number): Doc
function sameId(a: ID | null, b: ID | null): boolean
function findIndex(items: Item[], id: ID): number
function nextId(doc: Doc): ID
function localInsert(doc: Doc, index: number, content: string): Item
function text(doc: Doc): string
```

`sameId` accepts `null` because from episode 3 on, "no neighbor" is represented as `null`. Two nulls are equal; a null and an ID are not.

### Checkpoint

```ts
test('local inserts build text', () => {
  const doc = createDoc(1)
  localInsert(doc, 0, 'h')
  localInsert(doc, 1, 'l')
  localInsert(doc, 1, 'e')
  localInsert(doc, 3, 'o')
  localInsert(doc, 3, 'l')
  assert.equal(text(doc), 'hello')
  assert.deepEqual(doc.items.map((item) => item.id.clock), [0, 2, 1, 4, 3])
})

test('findIndex locates an item by id after other inserts move it', () => {
  const doc = createDoc(1)
  const h = localInsert(doc, 0, 'h')
  localInsert(doc, 0, 'x')
  localInsert(doc, 0, 'y')
  assert.equal(findIndex(doc.items, h.id), 2)
  assert.equal(findIndex(doc.items, { client: 9, clock: 0 }), -1)
})
```

### Questions

1. Why not use a random UUID per character instead of `(client, clock)`? Think about episode 7, where a peer needs to answer "have I seen every item from client 1 up to clock 40?"
2. What breaks if two peers accidentally use the same client ID?

<details>
<summary>Reference solution</summary>

```ts
type ID = { client: number; clock: number }
type Item = { id: ID; content: string }
type Doc = { client: number; clock: number; items: Item[] }

function createDoc(client: number): Doc {
  return { client, clock: 0, items: [] }
}

function sameId(a: ID | null, b: ID | null): boolean {
  if (a === null || b === null) return a === b
  return a.client === b.client && a.clock === b.clock
}

function findIndex(items: Item[], id: ID): number {
  return items.findIndex((item) => sameId(item.id, id))
}

function nextId(doc: Doc): ID {
  return { client: doc.client, clock: doc.clock++ }
}

function localInsert(doc: Doc, index: number, content: string): Item {
  const item = { id: nextId(doc), content }
  doc.items.splice(index, 0, item)
  return item
}

function text(doc: Doc): string {
  return doc.items.map((item) => item.content).join('')
}
```

</details>

---

## Episode 3: Insert relative to a neighbor

**Goal**: send inserts to another peer as "insert after item X" and watch concurrent inserts diverge again.

### Concepts

An index is only meaningful on the machine that produced it. An item ID means the same thing everywhere. So an insert records the ID of the item that was immediately to its left when the user typed it. YATA calls this the **origin**. `null` means "at the very start".

The receiver looks up the origin and puts the new item right after it. Sequential editing now works across peers.

The new problem: Alice and Bob both type right after the same `x`. Each gets an item whose origin is `x`. Each peer inserts its own item first, then the remote one directly after `x`, which places the remote item before its own. Alice ends with `xba`, Bob with `xab`. "Directly after the origin" is not enough information when two items share an origin.

From this episode on, `integrate(list, item)` is the function that places an item into a list. Local inserts and remote inserts both go through it. Write it against `Item[]` instead of `Doc`; episode 10 reuses it on other lists.

**Aliasing**: in tests, both replicas live in one process. If you pass the same `Item` object to two docs and one of them mutates it (episode 6 sets `deleted`), the other doc sees the change. `receive` should store a copy (`{ ...item }`).

### Build

```ts
type Item = { id: ID; origin: ID | null; content: string }

function findIndex(items: Item[], id: ID | null): number
function integrate(list: Item[], item: Item): void
function localInsert(doc: Doc, index: number, content: string): Item
function receive(doc: Doc, item: Item): void
```

Change `findIndex` to return `-1` for `null`; then "after the origin" is always `findIndex(list, origin) + 1`.

### Checkpoint

```ts
test('sequential edits replicate', () => {
  const alice = createDoc(1)
  const bob = createDoc(2)
  receive(bob, localInsert(alice, 0, 'h'))
  receive(bob, localInsert(alice, 1, 'i'))
  receive(alice, localInsert(bob, 2, '!'))
  assert.equal(text(alice), 'hi!')
  assert.equal(text(bob), 'hi!')
})

test('concurrent inserts at the same spot diverge', () => {
  const alice = createDoc(1)
  const bob = createDoc(2)
  receive(bob, localInsert(alice, 0, 'x'))
  const a = localInsert(alice, 1, 'a')
  const b = localInsert(bob, 1, 'b')
  receive(alice, b)
  receive(bob, a)
  assert.equal(text(alice), 'xba')
  assert.equal(text(bob), 'xab')
})
```

The second test asserts the broken behavior on purpose. Episode 4 fixes it.

### Questions

1. Two items "conflict" when they share an origin and neither author had seen the other's item. Can two items from the same client ever conflict?
2. Add a third peer, Carol, who receives ops from Alice and Bob over separate connections. Bob's `!` in the first test has origin `i`. Bob had `i` when he typed `!`, but his message can still reach Carol before Alice's message with `i` does. What does Carol's text become? Notice that `findIndex` returns `-1` both for a `null` origin and for an origin that isn't there. (Episode 7.)

<details>
<summary>Reference solution</summary>

```ts
type ID = { client: number; clock: number }
type Item = { id: ID; origin: ID | null; content: string }
type Doc = { client: number; clock: number; items: Item[] }

function findIndex(items: Item[], id: ID | null): number {
  if (id === null) return -1
  return items.findIndex((item) => sameId(item.id, id))
}

function integrate(list: Item[], item: Item): void {
  list.splice(findIndex(list, item.origin) + 1, 0, item)
}

function localInsert(doc: Doc, index: number, content: string): Item {
  const origin = index === 0 ? null : doc.items[index - 1].id
  const item = { id: nextId(doc), origin, content }
  integrate(doc.items, item)
  return item
}

function receive(doc: Doc, item: Item): void {
  integrate(doc.items, { ...item })
}
```

`createDoc`, `sameId`, `nextId` and `text` are unchanged.

</details>

---

## Episode 4: Tie-break by client

**Goal**: concurrent inserts at the same spot converge. Then find the bug this approach has.

### Concepts

When several items share an origin, every peer needs to sort them the same way. Any rule that only looks at data all peers have will do. The YATA paper picks: **the item from the lower client ID goes to the left**.

So `integrate` can't stop at `origin + 1`. It scans right from there:

- An item with the **same origin** and a **lower client** sorts before the new item. Skip past it.
- An item whose origin lies **inside the part already skipped** is a descendant of a skipped item (someone typed after it). It belongs with its parent, so skip it too.
- Anything else: stop and insert here.

"Origin inside the part already skipped" is a check on positions: the other item's origin index is greater than the new item's origin index.

The bug: Alice types `X` then `a` (so `a` has origin `X`). Bob receives both, puts his cursor between `X` and `a`, and types `b`. Bob's `b` also has origin `X`. Bob's client (2) is higher than Alice's (1), so the scan skips `a` and Bob sees `Xab`. He typed at index 1 and his character appeared at index 2, on his own screen.

The rule can't tell "concurrent with `a`" apart from "typed in front of `a` after seeing it". The origin alone doesn't record that Bob saw `a`.

### Build

Replace `integrate` with the scanning version. Nothing else changes.

### Checkpoint

```ts
test('concurrent siblings converge regardless of delivery order', () => {
  const docs = [createDoc(1), createDoc(2), createDoc(3)]
  const x = localInsert(docs[0], 0, 'x')
  receive(docs[1], x)
  receive(docs[2], x)
  const a = localInsert(docs[0], 1, 'a')
  const b = localInsert(docs[1], 1, 'b')
  const c = localInsert(docs[2], 1, 'c')
  receive(docs[0], c)
  receive(docs[0], b)
  receive(docs[1], a)
  receive(docs[1], c)
  receive(docs[2], b)
  receive(docs[2], a)
  assert.deepEqual(docs.map(text), ['xabc', 'xabc', 'xabc'])
})

test('children of a concurrent sibling stay attached to it', () => {
  const alice = createDoc(1)
  const bob = createDoc(2)
  receive(bob, localInsert(alice, 0, 'x'))
  const a1 = localInsert(alice, 1, 'a')
  const a2 = localInsert(alice, 2, 'A')
  const b1 = localInsert(bob, 1, 'b')
  receive(alice, b1)
  receive(bob, a1)
  receive(bob, a2)
  assert.equal(text(alice), 'xaAb')
  assert.equal(text(bob), 'xaAb')
})

test('a local insert lands where the user typed it', { todo: 'fixed in episode 5' }, () => {
  const alice = createDoc(1)
  const bob = createDoc(2)
  receive(bob, localInsert(alice, 0, 'X'))
  receive(bob, localInsert(alice, 1, 'a'))
  localInsert(bob, 1, 'b')
  assert.equal(text(bob), 'Xba')
})
```

The third test is marked `todo`: it fails, Node reports it as a todo, and the run still passes. You should see `'Xab' !== 'Xba'` in its output.

### Questions

1. RGA, another text CRDT, fixes this bug by giving each item a Lamport timestamp and sorting siblings newest-first. Why does "newest first" fix the `Xba` case?
2. In the `Xba` case, Bob's `b` records only its origin `X`. What else did Bob know about his cursor position when he typed `b` that the item doesn't record?

<details>
<summary>Reference solution</summary>

```ts
function integrate(list: Item[], item: Item): void {
  const left = findIndex(list, item.origin)
  let i = left + 1
  for (; i < list.length; i++) {
    const other = list[i]
    const otherLeft = findIndex(list, other.origin)
    if (otherLeft === left && other.id.client < item.id.client) continue
    if (otherLeft > left) continue
    break
  }
  list.splice(i, 0, item)
}
```

</details>

---

## Episode 5: Right origins and the YATA integrate

**Goal**: the actual YATA algorithm, as Yjs implements it, using an array instead of a linked list.

### Concepts

#### The right origin

The answer to episode 4's question 2: when Bob typed `b`, he knew what was to his right (`a`). YATA stores both neighbors at creation time:

- `origin`: the item immediately left when the item was created (Yjs: `origin`)
- `rightOrigin`: the item immediately right when the item was created (Yjs: `rightOrigin`), `null` for the end

When the user typed, `origin` and `rightOrigin` were adjacent. So on any peer, every item that now sits between them is one the author had not seen when typing. **The new item can only go somewhere between its origin and its right origin, and the only items it needs to compare against are the ones in that gap.**

That fixes `Xba` immediately: Bob's `b` has origin `X` and right origin `a`. The gap between `X` and `a` is empty, so `b` goes between them.

#### The three rules from the paper

The YATA paper (Nicolaescu, Jahns, Derntl, Klamma, GROUP 2016) defines the order of conflicting items with three rules. Draw a line from every item to its origin. In this example `I`'s origin is `P` and `R`'s origin is `Q`. The two lines cross, so this order is wrong:

```
 origin lines:      ┌───────┐
                    │   ┌───┼───┐
 list:      L  ...  P   Q   I   R
```

1. **Origin lines never cross.** If item I's line and item Q's line would overlap partially (one starts inside the other's span and ends outside it), that placement is wrong.
2. **Transitivity.** If a < b and b < c then a < c. A single left-to-right scan that every peer runs identically gives you this.
3. **Same origin: lower client goes left.** Episode 4's tie-break.

#### Turning the rules into a scan

To integrate `item`: let `left` be the index of its origin (`-1` for `null`) and `right` the index of its right origin (`list.length` for `null`). Keep a candidate position `dest`, starting at `left + 1`. Walk `i` from `left + 1` up to `right - 1`. For each `other = list[i]`, let `otherLeft` be the index of `other.origin`:

| Case | Meaning | Action |
|---|---|---|
| `otherLeft < left` | `other`'s line starts further left than ours. If `item` went after `other`, the lines `[otherLeft, other]` and `[left, item]` would cross (rule 1). | Stop scanning. |
| `otherLeft === left` and `other.id.client < item.id.client` | A sibling that sorts before us (rule 3). | `dest = i + 1` |
| `otherLeft === left` otherwise | A sibling that sorts after us. If it also has the same right origin, stop scanning. Otherwise keep scanning: a later item may still push `dest` further. | Keep `dest` |
| `left < otherLeft < dest` | `other` was typed after an item we already decided to go after. If `item` went before `other`, the lines `[left, item]` and `[otherLeft, other]` would cross (rule 1). | `dest = i + 1` |
| `otherLeft >= dest` | `other` was typed after something we would go before. It belongs on the far side of us. | Keep `dest` |

Insert at `dest` when the scan ends.

This table is equivalent to the loop in Yjs's `Item.integrate` (episode 11 shows the mapping). Joseph Gentle's `reference-crdts` repository uses the same array-and-index form.

Local inserts go through the same `integrate`. Because a local item's `origin` and `rightOrigin` are adjacent in the local list, the scan range is empty and it lands where the user typed.

### Build

```ts
type Item = { id: ID; origin: ID | null; rightOrigin: ID | null; content: string }

function integrate(list: Item[], item: Item): void
function localInsert(doc: Doc, index: number, content: string): Item
```

`localInsert` sets `origin` to the item at `index - 1` and `rightOrigin` to the item at `index` (either may be `null`).

Before coding, trace these by hand:

**Trace A.** `list = [x, a, A, y]` where `a` = (client 1, origin `x`, right `y`) and `A` = (client 1, origin `a`, right `y`). Integrate `b` = (client 2, origin `x`, right `y`).

**Trace B.** Then integrate `c` = (client 0, origin `x`, right `y`) into the result of trace A.

<details>
<summary>Trace answers</summary>

Trace A: `left = 0`, `right = 3`, `dest = 1`.
- `i = 1`, `a`: same origin, client 1 < 2, so `dest = 2`.
- `i = 2`, `A`: origin `a` is at index 1. `0 < 1 < 2`, so `dest = 3`.
- `i = 3` is `right`, stop. Result `x a A b y`. Bob's `b` went after Alice's `a` and also after `A`, which Alice typed after `a`.

Trace B: `left = 0`, `right = 4`, `dest = 1`.
- `i = 1`, `a`: same origin, client 1 is not < 0. Same right origin `y`, so stop.
- Result `x c a A b y`.

</details>

### Checkpoint

Delete episode 4's `todo` test. The first test below is the same test without `todo`. Replace your tests with:

```ts
function permutations<T>(values: T[]): T[][] {
  if (values.length <= 1) return [values]
  return values.flatMap((value, i) =>
    permutations([...values.slice(0, i), ...values.slice(i + 1)]).map((rest) => [value, ...rest]),
  )
}

test('a local insert lands where the user typed it', () => {
  const alice = createDoc(1)
  const bob = createDoc(2)
  receive(bob, localInsert(alice, 0, 'X'))
  receive(bob, localInsert(alice, 1, 'a'))
  localInsert(bob, 1, 'b')
  assert.equal(text(bob), 'Xba')
})

test('concurrent siblings converge for every delivery order', () => {
  const docs = [createDoc(1), createDoc(2), createDoc(3)]
  const x = localInsert(docs[0], 0, 'x')
  receive(docs[1], x)
  receive(docs[2], x)
  const concurrent = [localInsert(docs[0], 1, 'a'), localInsert(docs[1], 1, 'b'), localInsert(docs[2], 1, 'c')]
  const results = new Set<string>()
  for (const order of permutations(concurrent)) {
    const fresh = createDoc(99)
    receive(fresh, x)
    for (const item of order) receive(fresh, item)
    results.add(text(fresh))
  }
  assert.deepEqual([...results], ['xabc'])
})

test('concurrent runs of typing do not interleave', () => {
  const alice = createDoc(1)
  const bob = createDoc(2)
  const fromAlice = [localInsert(alice, 0, 'a'), localInsert(alice, 1, 'b')]
  const fromBob = [localInsert(bob, 0, 'c'), localInsert(bob, 1, 'd')]
  for (const item of fromBob) receive(alice, item)
  for (const item of fromAlice) receive(bob, item)
  assert.equal(text(alice), text(bob))
  assert.ok(['abcd', 'cdab'].includes(text(alice)))
})

test('nested concurrent inserts converge for every delivery order', () => {
  const alice = createDoc(1)
  const bob = createDoc(2)
  const carol = createDoc(3)
  const x = localInsert(alice, 0, 'x')
  const y = localInsert(alice, 1, 'y')
  for (const doc of [bob, carol]) { receive(doc, x); receive(doc, y) }
  const a1 = localInsert(alice, 1, '1')
  const a2 = localInsert(alice, 2, '2')
  const b1 = localInsert(bob, 1, '3')
  const c1 = localInsert(carol, 1, '4')
  receive(carol, b1)
  const c2 = localInsert(carol, 2, '5')
  const ops = [a1, a2, b1, c1, c2]
  const results = new Set<string>()
  for (const order of permutations(ops)) {
    const fresh = createDoc(99)
    receive(fresh, x)
    receive(fresh, y)
    const queue = [...order]
    while (queue.length > 0) {
      const index = queue.findIndex((item) =>
        [item.origin, item.rightOrigin].every((id) => id === null || findIndex(fresh.items, id) !== -1),
      )
      receive(fresh, queue.splice(index, 1)[0])
    }
    results.add(text(fresh))
  }
  assert.equal(results.size, 1)
})
```

The last test delivers 120 orderings, always picking the next item whose origins have already arrived. Episode 7 makes the document do that itself. Your result should be `x12354y`.

### Questions

1. "Interleaving" is when two people type words concurrently at the same spot and the result mixes their letters (`acbd`). Why does the scan keep `ab` together in the third test? When Alice integrates `c`, which row of the table moves `c` past `b`? When Bob integrates `b`, which row stops it before `c`?
2. Why is it safe to only look between `origin` and `rightOrigin`? Could an item the author had already seen ever be in that gap?
3. Is the tie-break direction important? What happens if every peer uses "higher client goes left" instead? (Episode 9 lets you test it.)

<details>
<summary>Reference solution</summary>

```ts
type Item = { id: ID; origin: ID | null; rightOrigin: ID | null; content: string }

function integrate(list: Item[], item: Item): void {
  const left = findIndex(list, item.origin)
  const right = item.rightOrigin === null ? list.length : findIndex(list, item.rightOrigin)
  let dest = left + 1
  for (let i = left + 1; i < right; i++) {
    const other = list[i]
    const otherLeft = findIndex(list, other.origin)
    if (otherLeft < left) break
    if (otherLeft === left) {
      if (other.id.client < item.id.client) dest = i + 1
      else if (sameId(other.rightOrigin, item.rightOrigin)) break
    } else if (otherLeft < dest) {
      dest = i + 1
    }
  }
  list.splice(dest, 0, item)
}

function localInsert(doc: Doc, index: number, content: string): Item {
  const origin = doc.items[index - 1]?.id ?? null
  const rightOrigin = doc.items[index]?.id ?? null
  const item = { id: nextId(doc), origin, rightOrigin, content }
  integrate(doc.items, item)
  return item
}
```

</details>

---

## Episode 6: Deleting with tombstones

**Goal**: deletes that work in any order with inserts.

### Concepts

A delete refers to an item ID, not an index: "delete item (1, 4)". On receipt, find the item and mark it deleted.

You can't remove the item from the list. Other items use it as their `origin` or `rightOrigin`, including items that haven't arrived yet. In the checkpoint below, Bob types `X` after `b` while Alice deletes `b`. When `X` reaches Alice, its origin `b` must still be in her list so `integrate` can find it. A deleted item that stays in the list is a **tombstone**. `text()` skips tombstones.

Deletes are easy to make commutative: marking an item deleted twice gives the same result as once, and the flag doesn't affect ordering because `integrate` treats tombstones like any other item.

Users see indexes, so local edits need to translate a visible index into a position in `items`:

- **Insert at visible index `n`**: the new item goes right after the `n`-th visible item (or at array position 0 for `n = 0`). Its `origin` and `rightOrigin` are the array neighbors at that position, and either may be a tombstone.
- **Delete at visible index `n`**: find the `n`-th visible item (0-based) and mark it.

Operations now come in two kinds, so introduce an `Op` type that is what peers send each other.

### Build

```ts
type Item = { id: ID; origin: ID | null; rightOrigin: ID | null; content: string; deleted: boolean }
type Op = { type: 'insert'; item: Item } | { type: 'delete'; id: ID }

function insertPosition(items: Item[], index: number): number
function visibleItemAt(items: Item[], index: number): Item
function localInsert(doc: Doc, index: number, content: string): Op
function localDelete(doc: Doc, index: number): Op
function receive(doc: Doc, op: Op): void
function text(doc: Doc): string
```

`localInsert` should return a copy of the item inside the op, for the aliasing reason from episode 3.

### Checkpoint

```ts
function typeInto(doc: Doc, peers: Doc[], index: number, value: string): void {
  for (const [offset, char] of [...value].entries()) {
    const op = localInsert(doc, index + offset, char)
    for (const peer of peers) receive(peer, op)
  }
}

test('deleted items stay in the list but leave the text', () => {
  const doc = createDoc(1)
  typeInto(doc, [], 0, 'abc')
  localDelete(doc, 1)
  assert.equal(text(doc), 'ac')
  assert.equal(doc.items.length, 3)
})

test('insert next to a concurrently deleted item', () => {
  const alice = createDoc(1)
  const bob = createDoc(2)
  typeInto(alice, [bob], 0, 'abc')
  const del = localDelete(alice, 1)
  const ins = localInsert(bob, 2, 'X')
  receive(alice, ins)
  receive(bob, del)
  assert.equal(text(alice), 'aXc')
  assert.equal(text(bob), 'aXc')
})

test('concurrent deletes of the same item', () => {
  const alice = createDoc(1)
  const bob = createDoc(2)
  typeInto(alice, [bob], 0, 'abc')
  const fromAlice = localDelete(alice, 1)
  const fromBob = localDelete(bob, 1)
  receive(alice, fromBob)
  receive(bob, fromAlice)
  assert.equal(text(alice), 'ac')
  assert.equal(text(bob), 'ac')
})

test('local insert after a tombstone uses visible indexes', () => {
  const doc = createDoc(1)
  typeInto(doc, [], 0, 'abc')
  localDelete(doc, 1)
  localInsert(doc, 1, 'Z')
  assert.equal(text(doc), 'aZc')
  localInsert(doc, 3, '!')
  assert.equal(text(doc), 'aZc!')
})
```

### Questions

1. A document where users type and delete for a year keeps every character ever typed. What could you shrink without breaking `integrate`? (Look up "GC" in episode 11 afterwards.)
2. How would you implement "undo a delete"? Can you un-set `deleted`, or does that cause problems when another peer deleted the same item?
3. Bob deletes a character that Alice is about to type after. Alice's character still appears. Is that the behavior you want in a text editor? In a whiteboard?

<details>
<summary>Reference solution</summary>

```ts
type Item = { id: ID; origin: ID | null; rightOrigin: ID | null; content: string; deleted: boolean }
type Op = { type: 'insert'; item: Item } | { type: 'delete'; id: ID }

function insertPosition(items: Item[], index: number): number {
  if (index === 0) return 0
  let visible = 0
  for (let i = 0; i < items.length; i++) {
    if (!items[i].deleted) visible++
    if (visible === index) return i + 1
  }
  throw new RangeError(`index ${index} is past the end`)
}

function visibleItemAt(items: Item[], index: number): Item {
  const item = items.filter((candidate) => !candidate.deleted)[index]
  if (item === undefined) throw new RangeError(`no visible item at ${index}`)
  return item
}

function localInsert(doc: Doc, index: number, content: string): Op {
  const position = insertPosition(doc.items, index)
  const origin = doc.items[position - 1]?.id ?? null
  const rightOrigin = doc.items[position]?.id ?? null
  const item = { id: nextId(doc), origin, rightOrigin, content, deleted: false }
  integrate(doc.items, item)
  return { type: 'insert', item: { ...item } }
}

function localDelete(doc: Doc, index: number): Op {
  const item = visibleItemAt(doc.items, index)
  item.deleted = true
  return { type: 'delete', id: item.id }
}

function receive(doc: Doc, op: Op): void {
  if (op.type === 'insert') {
    integrate(doc.items, { ...op.item })
    return
  }
  doc.items[findIndex(doc.items, op.id)].deleted = true
}

function text(doc: Doc): string {
  return doc.items.filter((item) => !item.deleted).map((item) => item.content).join('')
}
```

</details>

---

## Episode 7: Out-of-order delivery

**Goal**: ops can arrive in any order, and duplicates are ignored.

### Concepts

`integrate` needs the item's `origin` and `rightOrigin` to already be in the list. A delete needs its target. Real networks reorder and duplicate messages, and peers that relay through each other forward things in odd orders. So a doc needs to hold an op until it can apply it.

**State vector.** Because clocks count up from 0 per client, "everything I've seen" fits in a map from client to the next clock expected from that client:

```
{ 1: 41, 2: 7 }   seen client 1's clocks 0..40, and client 2's clocks 0..6
```

Yjs calls this the state vector (`Y.encodeStateVector`). It makes "have I seen ID (c, k)?" a single lookup: `k < version[c]`.

An insert op is **ready** when:
- it's the next clock from its client (`version[client] === clock`). Yjs requires each client's items to be applied in clock order, which keeps the state vector exact.
- its `origin` and `rightOrigin` are `null` or already seen.

A delete op is ready when its target has been seen.

An insert whose ID has already been seen is a **duplicate**; drop it. A duplicate delete is harmless.

**Pending queue.** `receive` appends the op to `doc.pending`, then repeatedly applies every ready op until a full pass applies nothing. Yjs has the same structure: `store.pendingStructs` and `store.pendingDs`.

Local ops go through the same `apply` so that the doc's own state vector stays up to date.

### Build

```ts
type Doc = { client: number; clock: number; items: Item[]; version: Map<number, number>; pending: Op[] }

function nextClockFrom(doc: Doc, client: number): number
function has(doc: Doc, id: ID | null): boolean
function isReady(doc: Doc, op: Op): boolean
function isDuplicate(doc: Doc, op: Op): boolean
function apply(doc: Doc, op: Op): void
function flushPending(doc: Doc): void
function receive(doc: Doc, op: Op): void
```

These test helpers are given. Paste them into your file; you'll keep using them.

```ts
function mulberry32(seed: number): () => number {
  return () => {
    seed = (seed + 0x6d2b79f5) | 0
    let t = Math.imul(seed ^ (seed >>> 15), 1 | seed)
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296
  }
}

function randomInt(rng: () => number, maxExclusive: number): number {
  return Math.floor(rng() * maxExclusive)
}

function randomEdit(doc: Doc, rng: () => number): Op {
  const length = text(doc).length
  if (length > 0 && rng() < 0.3) return localDelete(doc, randomInt(rng, length))
  return localInsert(doc, randomInt(rng, length + 1), 'abcdefghijklmnopqrstuvwxyz'[randomInt(rng, 26)])
}

function shuffle<T>(values: T[], rng: () => number): T[] {
  const copy = [...values]
  for (let i = copy.length - 1; i > 0; i--) {
    const j = randomInt(rng, i + 1)
    ;[copy[i], copy[j]] = [copy[j], copy[i]]
  }
  return copy
}
```

`mulberry32` is a seeded random number generator. A failing seed reproduces the same failure every time, which you'll want in episode 9.

### Checkpoint

```ts
test('an insert whose origin has not arrived waits in pending', () => {
  const alice = createDoc(1)
  const bob = createDoc(2)
  const a = localInsert(alice, 0, 'a')
  const b = localInsert(alice, 1, 'b')
  receive(bob, b)
  assert.equal(text(bob), '')
  assert.equal(bob.pending.length, 1)
  receive(bob, a)
  assert.equal(text(bob), 'ab')
  assert.equal(bob.pending.length, 0)
})

test('a delete for an unknown item waits in pending', () => {
  const alice = createDoc(1)
  const bob = createDoc(2)
  const a = localInsert(alice, 0, 'a')
  const del = localDelete(alice, 0)
  receive(bob, del)
  receive(bob, a)
  assert.equal(text(bob), '')
  assert.equal(bob.pending.length, 0)
})

test('any delivery order gives the same text', () => {
  const rng = mulberry32(42)
  const alice = createDoc(1)
  const bob = createDoc(2)
  const aliceOps = Array.from({ length: 40 }, () => randomEdit(alice, rng))
  const bobOps = Array.from({ length: 40 }, () => randomEdit(bob, rng))
  for (let trial = 0; trial < 50; trial++) {
    const carol = createDoc(3)
    for (const op of shuffle([...aliceOps, ...bobOps], rng)) receive(carol, op)
    const dave = createDoc(4)
    for (const op of shuffle([...bobOps, ...aliceOps], rng)) receive(dave, op)
    assert.equal(text(carol), text(dave))
    assert.equal(carol.pending.length, 0)
  }
})

test('duplicate delivery is ignored', () => {
  const rng = mulberry32(7)
  const alice = createDoc(1)
  const ops = Array.from({ length: 30 }, () => randomEdit(alice, rng))
  const bob = createDoc(2)
  for (const op of shuffle([...ops, ...ops], rng)) receive(bob, op)
  assert.equal(text(bob), text(alice))
  assert.equal(bob.items.length, alice.items.length)
})
```

### Questions

1. Client 1's op with clock 5 is lost in the network. What happens to every later op from client 1 at each receiver? How would a receiver notice and recover? (Episode 8.)
2. Why is "same client, next clock" part of `isReady`, when `integrate` itself only needs the origins?
3. `flushPending` is quadratic in the worst case. How could you index pending ops by the ID they're waiting for?

<details>
<summary>Reference solution</summary>

```ts
type Doc = { client: number; clock: number; items: Item[]; version: Map<number, number>; pending: Op[] }

function createDoc(client: number): Doc {
  return { client, clock: 0, items: [], version: new Map(), pending: [] }
}

function nextClockFrom(doc: Doc, client: number): number {
  return doc.version.get(client) ?? 0
}

function has(doc: Doc, id: ID | null): boolean {
  return id === null || id.clock < nextClockFrom(doc, id.client)
}

function isReady(doc: Doc, op: Op): boolean {
  if (op.type === 'delete') return has(doc, op.id)
  const { id, origin, rightOrigin } = op.item
  return nextClockFrom(doc, id.client) === id.clock && has(doc, origin) && has(doc, rightOrigin)
}

function isDuplicate(doc: Doc, op: Op): boolean {
  return op.type === 'insert' && has(doc, op.item.id)
}

function apply(doc: Doc, op: Op): void {
  if (op.type === 'insert') {
    integrate(doc.items, { ...op.item })
    doc.version.set(op.item.id.client, op.item.id.clock + 1)
    return
  }
  doc.items[findIndex(doc.items, op.id)].deleted = true
}

function flushPending(doc: Doc): void {
  let progress = true
  while (progress) {
    progress = false
    const waiting: Op[] = []
    for (const op of doc.pending) {
      if (isDuplicate(doc, op)) continue
      if (isReady(doc, op)) {
        apply(doc, op)
        progress = true
      } else {
        waiting.push(op)
      }
    }
    doc.pending = waiting
  }
}

function receive(doc: Doc, op: Op): void {
  doc.pending.push(op)
  flushPending(doc)
}

function localInsert(doc: Doc, index: number, content: string): Op {
  const position = insertPosition(doc.items, index)
  const origin = doc.items[position - 1]?.id ?? null
  const rightOrigin = doc.items[position]?.id ?? null
  const op: Op = { type: 'insert', item: { id: nextId(doc), origin, rightOrigin, content, deleted: false } }
  apply(doc, op)
  return op
}

function localDelete(doc: Doc, index: number): Op {
  const op: Op = { type: 'delete', id: visibleItemAt(doc.items, index).id }
  apply(doc, op)
  return op
}
```

</details>

---

## Episode 8: Syncing two replicas

**Goal**: two peers that have been offline exchange exactly what the other is missing, computed from the document. No op log.

### Concepts

So far peers send each op as it happens. That fails when a peer was offline, joined late, or lost a message. Yjs instead computes updates from the document state:

1. Bob sends Alice his state vector.
2. Alice replies with every item whose clock is at or above Bob's entry for that client, plus her **delete set**.
3. Bob applies it. Then the same in the other direction.

This is the Yjs sync protocol (`y-protocols/sync`: "sync step 1" sends the state vector, "sync step 2" replies with `Y.encodeStateAsUpdate(doc, stateVector)`). After the initial sync, peers broadcast small updates as edits happen, and those use the same format.

**Why a separate delete set?** A delete doesn't get its own ID or clock, so the state vector can't tell Alice whether Bob has seen a deletion. Bob may already have the item from before it was deleted. So the update carries items in their structural form (`deleted: false`) and, separately, the IDs of every deleted item Alice knows about. Applying a deletion twice is harmless. Yjs stores the delete set as clock ranges per client, so it stays small.

An update in Yjs is exactly "items + delete set". Updates can be applied in any order, more than once, and merged together (`Y.mergeUpdates`). A server can store a document as a list of updates without understanding them.

The update goes through the pending queue from episode 7, so its items can be in any order.

### Build

```ts
type StateVector = Record<number, number>
type Update = { items: Item[]; deletes: ID[] }

function stateVector(doc: Doc): StateVector
function encodeUpdate(doc: Doc, remote?: StateVector): Update
function applyUpdate(doc: Doc, update: Update): void
function pull(from: Doc, into: Doc): void
function sync(a: Doc, b: Doc): void
```

`StateVector` is a plain object so it survives `JSON.stringify`. Pass everything through this helper to imitate the network and remove shared object references:

```ts
function overNetwork<T>(value: T): T {
  return JSON.parse(JSON.stringify(value))
}
```

`pull(from, into)`: send `into`'s state vector to `from`, encode the missing part on `from`, apply it to `into`. `sync(a, b)` pulls in both directions.

### Checkpoint

```ts
test('two peers edit offline, then sync', () => {
  const rng = mulberry32(1)
  const alice = createDoc(1)
  const bob = createDoc(2)
  for (const char of 'hello') localInsert(alice, text(alice).length, char)
  sync(alice, bob)
  assert.equal(text(bob), 'hello')
  for (let i = 0; i < 20; i++) randomEdit(alice, rng)
  for (let i = 0; i < 20; i++) randomEdit(bob, rng)
  sync(alice, bob)
  assert.equal(text(alice), text(bob))
})

test('the state vector limits the update to what the peer is missing', () => {
  const alice = createDoc(1)
  const bob = createDoc(2)
  for (const char of 'hello') localInsert(alice, text(alice).length, char)
  sync(alice, bob)
  assert.equal(encodeUpdate(alice, stateVector(bob)).items.length, 0)
  localInsert(alice, 5, '!')
  assert.equal(encodeUpdate(alice, stateVector(bob)).items.length, 1)
  assert.equal(encodeUpdate(alice).items.length, 6)
})

test('deletes reach a peer that already has the item', () => {
  const alice = createDoc(1)
  const bob = createDoc(2)
  for (const char of 'abc') localInsert(alice, text(alice).length, char)
  sync(alice, bob)
  localDelete(alice, 1)
  sync(alice, bob)
  assert.equal(text(bob), 'ac')
})

test('edits travel through a peer that did not make them', () => {
  const rng = mulberry32(2)
  const [alice, bob, carol] = [createDoc(1), createDoc(2), createDoc(3)]
  for (let i = 0; i < 15; i++) randomEdit(alice, rng)
  for (let i = 0; i < 15; i++) randomEdit(carol, rng)
  sync(alice, bob)
  sync(bob, carol)
  sync(alice, bob)
  assert.equal(text(alice), text(carol))
  assert.equal(text(bob), text(carol))
})
```

### Questions

1. Alice's update to Bob includes Bob's own items if Bob's state vector says he's missing them. When can that happen?
2. A y-websocket style server keeps one doc per room and relays updates. A client reconnects after an hour offline. Walk through the messages.
3. The delete set always contains every deletion. For a document with a million deleted characters, how does Yjs keep this small? (Hint: consecutive clocks from one client.)

<details>
<summary>Reference solution</summary>

```ts
type StateVector = Record<number, number>
type Update = { items: Item[]; deletes: ID[] }

function stateVector(doc: Doc): StateVector {
  return Object.fromEntries(doc.version)
}

function encodeUpdate(doc: Doc, remote: StateVector = {}): Update {
  const items = doc.items
    .filter((item) => item.id.clock >= (remote[item.id.client] ?? 0))
    .map((item) => ({ ...item, deleted: false }))
  const deletes = doc.items.filter((item) => item.deleted).map((item) => item.id)
  return { items, deletes }
}

function applyUpdate(doc: Doc, update: Update): void {
  for (const item of update.items) doc.pending.push({ type: 'insert', item })
  for (const id of update.deletes) doc.pending.push({ type: 'delete', id })
  flushPending(doc)
}

function pull(from: Doc, into: Doc): void {
  const sv = overNetwork(stateVector(into))
  const update = overNetwork(encodeUpdate(from, sv))
  applyUpdate(into, update)
}

function sync(a: Doc, b: Doc): void {
  pull(a, b)
  pull(b, a)
}
```

</details>

---

## Episode 9: Fuzz testing

**Goal**: a randomized test that runs thousands of edit-and-sync sequences and checks every peer ends up identical.

### Concepts

Hand-written tests cover the cases you thought of. CRDT bugs tend to live in cases with three or more peers and partial syncs. The standard way to test a CRDT is a fuzzer:

1. Create N peers.
2. For many steps, pick a random action: a random edit on a random peer, a one-way `pull` between two random peers, or a two-way `sync`.
3. At the end, sync every pair.
4. Assert every peer has the same text, the same item order (compare ID sequences, which also catches differences hidden by tombstones), and an empty pending queue.

Run it for hundreds of seeds. When it fails, the seed in the error message reproduces the failure exactly.

### Build

```ts
function idOrder(doc: Doc): string
function fuzz(seed: number, peerCount: number, steps: number): void
```

### Checkpoint

```ts
test('random edits and syncs always converge', () => {
  for (let seed = 1; seed <= 300; seed++) fuzz(seed, 2 + (seed % 4), 200)
})
```

### Mutation exercise

A test suite is only useful if it fails when the code is wrong. Make each change below to `integrate`, one at a time, run the fuzzer, and write down whether it fails. Then revert.

1. Replace `} else if (otherLeft < dest) {` with `} else {`
2. Delete the line `else if (sameId(other.rightOrigin, item.rightOrigin)) break`
3. Change `if (otherLeft < left) break` to `if (otherLeft < left) continue`
4. Change `other.id.client < item.id.client` to `other.id.client > item.id.client`

Predict each result before running it.

<details>
<summary>What I found when I ran these</summary>

1. **Fails at seed 1.** Without the `otherLeft < dest` check, an item that belongs on the far side of the new item gets jumped over, and peers disagree.
2. **Passes.** 
3. **Passes.** For 2 and 3 I also compared the final text against the unmodified algorithm over 2000 runs with 4 to 6 peers and rare syncs: identical every time. In this implementation both `break`s only end the scan early. The scan reaches the same `dest` without them, it just looks at more items. Yjs scans a linked list, so stopping early saves real work.
4. **Passes.** Any tie-break works as long as every peer uses the same one. The text differs from the original direction, but all peers agree. Yjs uses "lower client goes left", which is why the higher client ID wins concurrent map writes in episode 10.

</details>

### Questions

1. The fuzzer checks that peers agree. What does it not check? (Think about episode 4's bug: everyone agreed on `Xab`.)
2. How would you add a check for intention preservation, i.e. a local insert at index `n` shows up at index `n` locally?

<details>
<summary>Reference solution</summary>

```ts
function idOrder(doc: Doc): string {
  return doc.items.map((item) => `${item.id.client}:${item.id.clock}`).join(',')
}

function fuzz(seed: number, peerCount: number, steps: number): void {
  const rng = mulberry32(seed)
  const peers = Array.from({ length: peerCount }, (_, i) => createDoc(i + 1))
  for (let step = 0; step < steps; step++) {
    const a = peers[randomInt(rng, peerCount)]
    const b = peers[randomInt(rng, peerCount)]
    const roll = rng()
    if (roll < 0.1 && a !== b) pull(a, b)
    else if (roll < 0.2 && a !== b) sync(a, b)
    else randomEdit(a, rng)
  }
  for (const a of peers) for (const b of peers) if (a !== b) sync(a, b)
  const expectedText = text(peers[0])
  const expectedOrder = idOrder(peers[0])
  for (const peer of peers) {
    assert.equal(text(peer), expectedText, `seed ${seed}: text differs on client ${peer.client}`)
    assert.equal(idOrder(peer), expectedOrder, `seed ${seed}: item order differs on client ${peer.client}`)
    assert.equal(peer.pending.length, 0, `seed ${seed}: client ${peer.client} has pending ops`)
  }
}
```

</details>

---

## Episode 10: A map from the same parts

**Goal**: a shared key-value map built on the same items, `integrate`, state vectors and sync. Then use it to reason about whiteboard data.

### Concepts

A whiteboard document is mostly maps: element ID → element properties. Yjs builds `Y.Map` from the same `Item` and the same `integrate` as `Y.Text`:

- Each key has its own list of items. An item records which key it belongs to in a field called **`parentSub`** (`null` means "the text list").
- `set(key, value)` creates an item whose `origin` is the current last item in that key's list and whose `rightOrigin` is `null`. That's "insert at the end of the key's list".
- The value of a key is the content of the **last** item in its list, unless that item is deleted.
- `delete(key)` marks the last item deleted.

Concurrent sets on one key produce siblings (same origin, both `rightOrigin = null`). `integrate` orders them by client, lower client to the left, so **the higher client ID wins**, on every peer. That's the conflict rule you see in Yjs maps. A set that was made after seeing another set has that set as its origin, so it goes after it and wins regardless of client ID.

A concurrent set and delete: the delete marks the item the deleter saw, and the concurrent set adds a new item after it. The set survives.

Yjs also deletes the previous item when a key is overwritten, so old values become tombstones whose content can be dropped. This toy version leaves them alone; only the last item matters for reads.

Everything else carries over. The state vector covers all items in the doc regardless of list, because clocks are per client, not per list. `encodeUpdate` iterates all lists. A delete op finds its target in any list.

### Build

```ts
type Item = {
  id: ID
  origin: ID | null
  rightOrigin: ID | null
  parentSub: string | null
  content: unknown
  deleted: boolean
}
type Doc = {
  client: number
  clock: number
  items: Item[]
  map: Map<string, Item[]>
  version: Map<number, number>
  pending: Op[]
}

function listFor(doc: Doc, parentSub: string | null): Item[]
function allItems(doc: Doc): Item[]
function getItem(doc: Doc, id: ID): Item
function mapSet(doc: Doc, key: string, value: unknown): Op
function mapGet(doc: Doc, key: string): unknown
function mapDelete(doc: Doc, key: string): Op | null
function mapToJSON(doc: Doc): Record<string, unknown>
```

Update `apply` to integrate into `listFor(doc, item.parentSub)` and to delete via `getItem`. Update `encodeUpdate` to use `allItems`. `localInsert` sets `parentSub: null`.

### Checkpoint

```ts
test('a set is visible on the other peer after sync', () => {
  const alice = createDoc(1)
  const bob = createDoc(2)
  mapSet(alice, 'color', 'blue')
  sync(alice, bob)
  assert.equal(mapGet(bob, 'color'), 'blue')
})

test('concurrent sets on one key: the higher client id wins on every peer', () => {
  const alice = createDoc(1)
  const bob = createDoc(2)
  mapSet(alice, 'color', 'red')
  mapSet(bob, 'color', 'green')
  sync(alice, bob)
  assert.equal(mapGet(alice, 'color'), 'green')
  assert.equal(mapGet(bob, 'color'), 'green')
})

test('a set made after seeing another set wins regardless of client id', () => {
  const alice = createDoc(1)
  const bob = createDoc(2)
  mapSet(bob, 'color', 'green')
  sync(alice, bob)
  mapSet(alice, 'color', 'red')
  sync(alice, bob)
  assert.equal(mapGet(bob, 'color'), 'red')
})

test('a concurrent set survives a concurrent delete', () => {
  const alice = createDoc(1)
  const bob = createDoc(2)
  mapSet(alice, 'color', 'blue')
  sync(alice, bob)
  mapDelete(alice, 'color')
  mapSet(bob, 'color', 'red')
  sync(alice, bob)
  assert.equal(mapGet(alice, 'color'), 'red')
  assert.equal(mapGet(bob, 'color'), 'red')
})

test('whole-shape values: one of two concurrent edits is lost', () => {
  const alice = createDoc(1)
  const bob = createDoc(2)
  mapSet(alice, 'rect-1', { x: 0, y: 0, color: 'black' })
  sync(alice, bob)
  mapSet(alice, 'rect-1', { x: 100, y: 0, color: 'black' })
  mapSet(bob, 'rect-1', { x: 0, y: 0, color: 'red' })
  sync(alice, bob)
  assert.deepEqual(mapGet(alice, 'rect-1'), { x: 0, y: 0, color: 'red' })
})

test('one key per property: both concurrent edits survive', () => {
  const alice = createDoc(1)
  const bob = createDoc(2)
  mapSet(alice, 'rect-1.x', 0)
  mapSet(alice, 'rect-1.color', 'black')
  sync(alice, bob)
  mapSet(alice, 'rect-1.x', 100)
  mapSet(bob, 'rect-1.color', 'red')
  sync(alice, bob)
  assert.deepEqual(mapToJSON(alice), { 'rect-1.x': 100, 'rect-1.color': 'red' })
  assert.deepEqual(mapToJSON(bob), mapToJSON(alice))
})

test('text and map edits converge together under random syncs', () => {
  for (let seed = 1; seed <= 200; seed++) {
    const rng = mulberry32(seed)
    const peers = [createDoc(1), createDoc(2), createDoc(3)]
    for (let step = 0; step < 150; step++) {
      const a = peers[randomInt(rng, 3)]
      const b = peers[randomInt(rng, 3)]
      const roll = rng()
      const key = 'k' + randomInt(rng, 3)
      if (roll < 0.15 && a !== b) sync(a, b)
      else if (roll < 0.35) mapSet(a, key, randomInt(rng, 100))
      else if (roll < 0.4) mapDelete(a, key)
      else randomEdit(a, rng)
    }
    for (const a of peers) for (const b of peers) if (a !== b) sync(a, b)
    for (const peer of peers) {
      assert.equal(text(peer), text(peers[0]), `seed ${seed}`)
      assert.deepEqual(mapToJSON(peer), mapToJSON(peers[0]), `seed ${seed}`)
    }
  }
})
```

Your episode 9 fuzzer should keep passing unchanged.

### Whiteboard modelling

The two "rect-1" tests are the main lesson of this episode for whiteboard work. The CRDT decides conflicts at the granularity of whatever you store as one value:

- Store a whole shape as one value: Alice moves it, Bob recolors it, one of the two edits disappears.
- Store each property under its own key: both survive.

In Yjs the second option is a `Y.Map` of elements where each element is itself a `Y.Map` of properties. Each property is a separate register with the conflict rule above.

Finer is not always better:

- If `x` and `y` are separate keys and Alice and Bob drag the same shape concurrently, the result can be Alice's `x` with Bob's `y`, a position neither of them chose. Storing `{ x, y }` as one value avoids that. Choose the unit of conflict to be the set of fields that only make sense together.
- Freehand stroke points are usually written once and never edited concurrently, so storing them as one value per stroke is fine.
- Text inside a shape that people edit together needs a `Y.Text` (episodes 5 and 6), not a string value, or concurrent typing loses characters.

### Questions

1. Two users delete the same shape while a third changes its color. With one nested map per element, what happens to the element? What would you want to happen?
2. How would you represent z-order (which shape is on top) so that two users bringing different shapes to the front concurrently both get a sensible result? Compare a `Y.Array` of element IDs against a sortable string property per element (fractional indexing).
3. `rightOrigin` is always `null` for map items. Which rows of the episode 5 table can a map item ever hit?

<details>
<summary>Reference solution</summary>

```ts
type Item = {
  id: ID
  origin: ID | null
  rightOrigin: ID | null
  parentSub: string | null
  content: unknown
  deleted: boolean
}
type Doc = {
  client: number
  clock: number
  items: Item[]
  map: Map<string, Item[]>
  version: Map<number, number>
  pending: Op[]
}

function createDoc(client: number): Doc {
  return { client, clock: 0, items: [], map: new Map(), version: new Map(), pending: [] }
}

function listFor(doc: Doc, parentSub: string | null): Item[] {
  if (parentSub === null) return doc.items
  let list = doc.map.get(parentSub)
  if (list === undefined) {
    list = []
    doc.map.set(parentSub, list)
  }
  return list
}

function allItems(doc: Doc): Item[] {
  return [doc.items, ...doc.map.values()].flat()
}

function getItem(doc: Doc, id: ID): Item {
  const item = allItems(doc).find((candidate) => sameId(candidate.id, id))
  if (item === undefined) throw new Error(`unknown item ${id.client}:${id.clock}`)
  return item
}

function apply(doc: Doc, op: Op): void {
  if (op.type === 'insert') {
    integrate(listFor(doc, op.item.parentSub), { ...op.item })
    doc.version.set(op.item.id.client, op.item.id.clock + 1)
    return
  }
  getItem(doc, op.id).deleted = true
}

function localInsert(doc: Doc, index: number, content: string): Op {
  const position = insertPosition(doc.items, index)
  const origin = doc.items[position - 1]?.id ?? null
  const rightOrigin = doc.items[position]?.id ?? null
  const op: Op = {
    type: 'insert',
    item: { id: nextId(doc), origin, rightOrigin, parentSub: null, content, deleted: false },
  }
  apply(doc, op)
  return op
}

function encodeUpdate(doc: Doc, remote: StateVector = {}): Update {
  const items = allItems(doc)
    .filter((item) => item.id.clock >= (remote[item.id.client] ?? 0))
    .map((item) => ({ ...item, deleted: false }))
  const deletes = allItems(doc).filter((item) => item.deleted).map((item) => item.id)
  return { items, deletes }
}

function mapSet(doc: Doc, key: string, value: unknown): Op {
  const last = listFor(doc, key).at(-1)
  const item = { id: nextId(doc), origin: last?.id ?? null, rightOrigin: null, parentSub: key, content: value, deleted: false }
  const op: Op = { type: 'insert', item }
  apply(doc, op)
  return op
}

function mapGet(doc: Doc, key: string): unknown {
  const last = doc.map.get(key)?.at(-1)
  if (last === undefined || last.deleted) return undefined
  return last.content
}

function mapDelete(doc: Doc, key: string): Op | null {
  const last = doc.map.get(key)?.at(-1)
  if (last === undefined || last.deleted) return null
  const op: Op = { type: 'delete', id: last.id }
  apply(doc, op)
  return op
}

function mapToJSON(doc: Doc): Record<string, unknown> {
  const entries = [...doc.map.keys()].map((key) => [key, mapGet(doc, key)] as const)
  return Object.fromEntries(entries.filter(([, value]) => value !== undefined))
}
```

</details>

---

## Episode 11: From this code to real Yjs

**Goal**: read the Yjs source and recognize your own code in it.

No checkpoint this time. Clone `github.com/yjs/yjs` and read alongside this table. File paths are from Yjs v13; newer versions may move things.

### Where each piece lives

| This course | Yjs | File |
|---|---|---|
| `ID` | `ID` class, `createID`, `compareIDs` | `src/utils/ID.js` |
| `Item` | `Item` class: `id`, `origin`, `rightOrigin`, `parent`, `parentSub`, `left`, `right`, `content`, `deleted` | `src/structs/Item.js` |
| `integrate` | `Item.prototype.integrate` | `src/structs/Item.js` |
| `version` | state vector, `getStateVector` | `src/utils/StructStore.js` |
| `pending` | `store.pendingStructs`, `store.pendingDs` | `src/utils/encoding.js` (`readUpdateV2`) |
| delete set | `DeleteSet` (clock ranges per client) | `src/utils/DeleteSet.js` |
| `encodeUpdate` / `applyUpdate` | `encodeStateAsUpdate`, `applyUpdate` | `src/utils/encoding.js` |
| `mapSet` | `typeMapSet` | `src/types/AbstractType.js` |
| map reads | `YMap.get` reads `_map.get(key)`, the last item for the key | `src/types/YMap.js` |
| text list | `YText` / `YArray` over a linked list of items | `src/types/YText.js`, `src/types/YArray.js` |

### Reading `Item.integrate`

The Yjs loop walks a linked list and keeps two sets:

- `itemsBeforeOrigin`: every item scanned so far
- `conflictingItems`: items scanned since the last time `left` (your `dest - 1`) moved; cleared whenever it moves

Its cases map onto your table:

- `compareIDs(this.origin, o.origin)`: your `otherLeft === left` row. If `o.id.client < this.id.client`, set `left = o` and clear `conflictingItems` (your `dest = i + 1`). Else if `compareIDs(this.rightOrigin, o.rightOrigin)`, break.
- `itemsBeforeOrigin.has(o.origin)`: `o`'s origin was scanned, which is your `otherLeft > left`. Then `!conflictingItems.has(o.origin)` means the origin was scanned before `left` last moved, which is your `otherLeft < dest`. In that case, `left = o`.
- Otherwise break: your `otherLeft < left`.

There's also a guard before the loop: Yjs only scans if something actually sits between `left` and `right`. Your loop does nothing in that case, so the effect is the same.

### What Yjs does that this course skipped

- **Item runs.** One `Item` holds a run of consecutive characters typed by one client (`"hello"` is one item with clocks 0..4 and length 5). Inserting in the middle splits it (`getItemCleanStart`, `getItemCleanEnd`). An `origin` points at the last clock of the left run. This is the main reason Yjs memory use is reasonable.
- **Linked list and search markers.** Items form a doubly linked list (`left`, `right`). Finding a visible index uses cached "search markers" (`ArraySearchMarker` in `AbstractType.js`) instead of walking from the start.
- **Struct store.** Items are stored per client in an array sorted by clock, so finding an ID is a binary search (`findIndexSS`), not a scan.
- **Garbage collection.** With `gc: true` (the default), deleted content is replaced by `ContentDeleted`, which keeps only the length, and runs of deleted items can be merged into `GC` structs. The ID structure stays so origins still resolve. Version history and snapshots need `gc: false`.
- **Nested types.** A `Y.Map` inside a `Y.Map` is an item whose content is a type (`ContentType`). Children's `parent` points at that type. A whiteboard element map inside the elements map works this way.
- **Binary encoding.** Updates use lib0 variable-length integers, and clients and clocks are written as runs. `encodeStateAsUpdateV2` is a more compact second format.
- **Transactions and events.** `doc.transact(() => ...)` groups changes into one update and one batch of `observe`/`observeDeep` events.
- **UndoManager.** Tracks the items created and deleted in a transaction. Undoing an insert deletes those items; undoing a delete creates new items with the same content (a tombstone is never un-deleted). See `src/utils/UndoManager.js`.
- **Relative positions.** A cursor or selection is stored as an item ID plus an association direction (`Y.createRelativePositionFromTypeIndex`), so it stays attached to the right character as remote edits arrive.
- **Awareness.** Presence, cursors and selections are not stored in the CRDT. `y-protocols/awareness` sends them separately with per-client timeouts.
- **Client ID collisions.** Two live docs sharing a client ID produce two different items with the same ID, which corrupts both. Yjs generates a new random client ID per `Y.Doc`, and also changes its own client ID if it receives remote items claiming its ID. Never reuse a persisted client ID across tabs or sessions.

### Further reading

- Nicolaescu, Jahns, Derntl, Klamma. *Near Real-Time Peer-to-Peer Shared Editing on Extensible Data Types*. GROUP 2016. The YATA paper.
- `INTERNALS.md` in the Yjs repository. Kevin Jahns' description of the data structures.
- Joseph Gentle, `github.com/josephg/reference-crdts`. Small implementations of Yjs, Automerge and RGA ordering side by side, with a fuzzer. Close to what you built.
- Joseph Gentle, *5000x faster CRDTs: An Adventure in Optimization* (josephg.com). How runs, B-trees and other changes make this fast.
- Kleppmann, Gomes, Mulligan, Beresford. *Interleaving anomalies in collaborative text editors*. PaPoC 2019. What the episode 5 interleaving test is about.

### Extra credit

Each of these is a self-contained project on top of `yata_10.ts`:

1. **Item runs.** Store `content: string` with a length, split on insert, and merge consecutive inserts from one client. Keep the fuzzer passing.
2. **Linked list.** Replace `items: Item[]` with `left`/`right` pointers and port `integrate` to the Yjs form with the two sets. Keep the fuzzer passing.
3. **Delete set ranges.** Encode deletes as `{ client: [[clock, length], ...] }`.
4. **Undo.** Record the ops of a local "transaction" and implement undo per the UndoManager description above.
5. **Nested maps.** Let a map value be another map, so elements can be `elements[id][prop]`.
