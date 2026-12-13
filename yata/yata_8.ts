import assert from "node:assert/strict";
import test from "node:test";

type StateVector = Record<number, number>;
type Update = { items: Item[]; deletes: ID[] };

type ID = { client: number; clock: number };

type Item = {
  id: ID;
  origin: ID | null;
  rightOrigin: ID | null;
  content: string;
  deleted: boolean;
};

// "insert" deals with visible position so keep that in mind.
type Op = { type: "insert"; item: Item } | { type: "delete"; id: ID };

type Doc = {
  client: number;
  clock: number;
  items: Item[];
  version: Map<number, number>;
  pending: Op[];
};

function createDoc(client: number): Doc {
  return { client, clock: 0, items: [], version: new Map(), pending: [] };
}

function nextClockFrom(doc: Doc, client: number): number {
  return doc.version.get(client) ?? 0;
}

function has(doc: Doc, id: ID | null): boolean {
  return id === null || id.clock < nextClockFrom(doc, id.client);
}

function isReady(doc: Doc, op: Op): boolean {
  if (op.type === "delete") return has(doc, op.id);
  const { id, origin, rightOrigin } = op.item;
  return (
    nextClockFrom(doc, id.client) === id.clock &&
    has(doc, origin) &&
    has(doc, rightOrigin)
  );
}

function isDuplicate(doc: Doc, op: Op): boolean {
  return op.type === "insert" && has(doc, op.item.id);
}

function apply(doc: Doc, op: Op): void {
  if (op.type === "insert") {
    integrate(doc.items, { ...op.item });
    doc.version.set(op.item.id.client, op.item.id.clock + 1);
    return;
  }
  doc.items[findIndex(doc.items, op.id)].deleted = true;
}

function flushPending(doc: Doc): void {
  let progress = true;
  while (progress) {
    progress = false;
    const waiting: Op[] = [];
    for (const op of doc.pending) {
      if (isDuplicate(doc, op)) continue;
      if (isReady(doc, op)) {
        apply(doc, op);
        progress = true;
      } else {
        waiting.push(op);
      }
    }
    doc.pending = waiting;
  }
}

function receive(doc: Doc, op: Op): void {
  doc.pending.push(op);
  flushPending(doc);
}

function localInsert(doc: Doc, index: number, content: string): Op {
  const position = insertPosition(doc.items, index);
  const origin = doc.items[position - 1]?.id ?? null;
  const rightOrigin = doc.items[position]?.id ?? null;
  const op: Op = {
    type: "insert",
    item: { id: nextId(doc), origin, rightOrigin, content, deleted: false },
  };
  apply(doc, op);
  return op;
}

function localDelete(doc: Doc, index: number): Op {
  const op: Op = { type: "delete", id: visibleItemAt(doc.items, index).id };
  apply(doc, op);
  return op;
}

function nextId(doc: Doc): ID {
  return {
    client: doc.client,
    clock: doc.clock++,
  };
}

function sameId(a: ID | null, b: ID | null): boolean {
  if (a === null || b === null) return a === b;
  return a.client === b.client && a.clock === b.clock;
}

function findIndex(items: Item[], id: ID | null): number {
  if (id == null) {
    return -1;
  }
  const foundIndex = items.findIndex((i) => sameId(i.id, id));
  return foundIndex;
}

function insertPosition(items: Item[], index: number): number {
  if (index === 0) return 0;
  let visible = 0;
  for (let i = 0; i < items.length; i++) {
    if (!items[i].deleted) visible++;
    if (visible === index) return i + 1;
  }
  throw new Error(`index ${index} is past the end`);
}

function visibleItemAt(items: Item[], index: number): Item {
  const filtered = items.filter((x) => !x.deleted);
  const out = filtered[index];
  return out;
}

function integrate(list: Item[], item: Item): void {
  const left = findIndex(list, item.origin);
  const right = (() => {
    const out = findIndex(list, item.rightOrigin);
    return out === -1 ? list.length : out;
  })();
  // the candidate's position
  let dest = left + 1;
  // notice we now walk from left + 1 to right - 1 (never overlapping either).
  for (let i = dest; i < right; i++) {
    const other = list[i];
    const otherLeft = findIndex(list, other.origin);
    if (otherLeft < left) {
      break;
    }

    // we scan from the left, so this keeps going until other.id.client < item.id.client stops being true.
    if (otherLeft === left && other.id.client < item.id.client) {
      dest = i + 1;
    } else if (
      otherLeft === left &&
      sameId(other.rightOrigin, item.rightOrigin)
    ) {
      break;
    } else if (left < otherLeft && otherLeft < dest) {
      // this means dest ends up in the space between
      // other and otherLeft, try drawing out in a diagram, it's quite clear
      dest = i + 1;
    }
  }

  list.splice(dest, 0, item);
}

function text(doc: Doc): string {
  const out = doc.items
    .filter((x) => !x.deleted)
    .map((x) => x.content)
    .join("");
  return out;
}

function mulberry32(seed: number): () => number {
  return () => {
    seed = (seed + 0x6d2b79f5) | 0;
    let t = Math.imul(seed ^ (seed >>> 15), 1 | seed);
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}

function randomInt(rng: () => number, maxExclusive: number): number {
  return Math.floor(rng() * maxExclusive);
}

function randomEdit(doc: Doc, rng: () => number): Op {
  const length = text(doc).length;
  if (length > 0 && rng() < 0.3)
    return localDelete(doc, randomInt(rng, length));
  return localInsert(
    doc,
    randomInt(rng, length + 1),
    "abcdefghijklmnopqrstuvwxyz"[randomInt(rng, 26)],
  );
}

function overNetwork<T>(value: T): T {
  return JSON.parse(JSON.stringify(value));
}

function stateVector(doc: Doc): StateVector {
  const sv: StateVector = {};
  for (const item of doc.items) {
    sv[item.id.client] = item.id.clock;
  }
  const out = overNetwork<StateVector>(sv);
  return out;
}

function encodeUpdate(doc: Doc, remote?: StateVector): Update {
  if (!remote) {
    return {
      items: [...doc.items],
      deletes: doc.items.filter((x) => x.deleted).map((x) => x.id),
    };
  }
  return {
    items: doc.items.filter((x) => {
      const existing = remote[x.id.client];
      if (!existing) return true;
      // Question: why also return "at"?
      if (existing <= x.id.clock) return true;
      return false;
    }),
    deletes: doc.items.filter((x) => x.deleted).map((x) => x.id),
  };
}

function applyUpdate(doc: Doc, update: Update): void {
  for (const item of update.items) {
    // this item will be applied in the delete branch.
    if (item.deleted) break;
    receive(doc, {
      item: item,
      type: "insert",
    });
  }
  for (const d of update.deletes) {
    receive(doc, {
      id: d,
      type: "delete",
    });
  }
}

/**
`pull(from, into)`: send `into`'s state vector to `from`, 
encode the missing part on `from`, apply it to `into`. 
 */
function pull(from: Doc, into: Doc): void {
  const sv = stateVector(into);
  const update = encodeUpdate(from, sv);
  applyUpdate(into, update);
}

// `sync(a, b)` pulls in both directions.
function sync(a: Doc, b: Doc): void {
  pull(a, b);
  pull(b, a);
}

test.only("two peers edit offline, then sync", () => {
  const rng = mulberry32(1);
  const alice = createDoc(1);
  const bob = createDoc(2);
  for (const char of "hello") {
    localInsert(alice, text(alice).length, char);
  }
  sync(alice, bob);
  assert.equal(text(bob), "hello");
  for (let i = 0; i < 20; i++) randomEdit(alice, rng);
  for (let i = 0; i < 20; i++) randomEdit(bob, rng);
  sync(alice, bob);
  assert.equal(text(alice), text(bob));
});

test("the state vector limits the update to what the peer is missing", () => {
  const alice = createDoc(1);
  const bob = createDoc(2);
  for (const char of "hello") localInsert(alice, text(alice).length, char);
  sync(alice, bob);
  assert.equal(encodeUpdate(alice, stateVector(bob)).items.length, 0);
  localInsert(alice, 5, "!");
  assert.equal(encodeUpdate(alice, stateVector(bob)).items.length, 1);
  assert.equal(encodeUpdate(alice).items.length, 6);
});

test("deletes reach a peer that already has the item", () => {
  const alice = createDoc(1);
  const bob = createDoc(2);
  for (const char of "abc") localInsert(alice, text(alice).length, char);
  sync(alice, bob);
  localDelete(alice, 1);
  sync(alice, bob);
  assert.equal(text(bob), "ac");
});

test("edits travel through a peer that did not make them", () => {
  const rng = mulberry32(2);
  const [alice, bob, carol] = [createDoc(1), createDoc(2), createDoc(3)];
  for (let i = 0; i < 15; i++) randomEdit(alice, rng);
  for (let i = 0; i < 15; i++) randomEdit(carol, rng);
  sync(alice, bob);
  sync(bob, carol);
  sync(alice, bob);
  assert.equal(text(alice), text(carol));
  assert.equal(text(bob), text(carol));
});
