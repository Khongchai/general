import assert from "node:assert/strict";
import test from "node:test";

type ID = { client: number; clock: number };

type Item = {
  id: ID;
  origin: ID | null;
  rightOrigin: ID | null;
  content: string;
  deleted: boolean;
};

type Doc = {
  client: number;
  clock: number;
  items: Item[];
  version: Map<number, number>;
  pending: Op[];
};

// "insert" deals with visible position so keep that in mind.
type Op = { type: "insert"; item: Item } | { type: "delete"; id: ID };

function nextId(doc: Doc): ID {
  return {
    client: doc.client,
    clock: doc.clock++,
  };
}

function createDoc(client: number): Doc {
  return {
    client,
    clock: 0,
    items: [],
    pending: [],
    version: new Map(),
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

function localInsert(doc: Doc, index: number, content: string): Op {
  const insertAt = insertPosition(doc.items, index);
  const origin = doc.items[insertAt - 1]?.id ?? null;
  const rightOrigin = doc.items[insertAt]?.id ?? null;
  const newItem = {
    content,
    deleted: false,
    id: nextId(doc),
    origin,
    rightOrigin,
  };
  doc.items.splice(insertAt, 0, newItem);
  return {
    item: newItem,
    type: "insert",
  };
}

function localDelete(doc: Doc, index: number): Op {
  const forDeletion = visibleItemAt(doc.items, index);
  if (forDeletion) {
    forDeletion.deleted = true;
  }
  return {
    id: forDeletion.id,
    type: "delete",
  };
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

function nextClockFrom(doc: Doc, client: number): number {
  const fromClient = doc.items.filter((x) => x.id.client === client);
  const max = Math.max(...fromClient.map((x) => x.id.clock));
  return max;
}

function has(doc: Doc, id: ID | null): boolean {
  if (id == null) return true;
  const version = doc.version.get(id.client);
  if (version == null) return false;
  return id.clock < version;
}

function isReady(doc: Doc, op: Op): boolean {
  if (op.type === "insert") {
    const hasLeft = has(doc, op.item.origin);
    const hasRight = has(doc, op.item.rightOrigin);
    const missingParent = !hasLeft || !hasRight;
    return !missingParent;
  }

  const seen = has(doc, op.id);
  return seen;
}

function isDuplicate(doc: Doc, op: Op): boolean {
  if (op.type === "insert") {
    return has(doc, op.item.id);
  }

  return has(doc, op.id);
}

function sameOp(a: Op, b: Op) {
  if (a.type === "delete") {
    return b.type === "delete" && sameId(a.id, b.id);
  }
  if (a.type === "insert") {
    return b.type === "insert" && sameId(a.item.id, b.item.id);
  }
  return false;
}

function apply(doc: Doc, op: Op): void {
  const isDup = isDuplicate(doc, op);
  if (op.type === "insert" && isDup) return;

  if (!isReady(doc, op)) {
    if (doc.pending.some((x) => sameOp(x, op))) {
      return;
    }
    doc.pending.push({ ...op });
    return;
  }

  if (op.type === "insert") {
    integrate(doc.items, { ...op.item });
    // resolving one may result in multiple items from that client (if some were pending)
    // being moved off the pending list so we can't just use the current op's clock.
    const next = nextClockFrom(doc, op.item.id.client);
    doc.version.set(op.item.id.client, next + 1);
  } else {
    const pos = findIndex(doc.items, op.id);
    const toDelete = doc.items[pos];
    if (toDelete) {
      toDelete.deleted = true;
    }
    const next = nextClockFrom(doc, op.id.client);
    doc.version.set(op.id.client, next + 1);
  }
  doc.pending = doc.pending.filter((x) => !sameOp(x, op));
}

function flushPending(doc: Doc): void {
  if (doc.pending.length === 0) return;
  for (const op of doc.pending) {
    apply(doc, op);
  }
}

function receive(doc: Doc, op: Op): void {
  apply(doc, op);
  flushPending(doc);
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

function shuffle<T>(values: T[], rng: () => number): T[] {
  const copy = [...values];
  for (let i = copy.length - 1; i > 0; i--) {
    const j = randomInt(rng, i + 1);
    [copy[i], copy[j]] = [copy[j], copy[i]];
  }
  return copy;
}

test("an insert whose origin has not arrived waits in pending", () => {
  const alice = createDoc(1);
  const bob = createDoc(2);
  const a = localInsert(alice, 0, "a");
  const b = localInsert(alice, 1, "b");
  receive(bob, b);
  assert.equal(text(bob), "");
  assert.equal(bob.pending.length, 1);
  receive(bob, a);
  assert.equal(text(bob), "ab");
  assert.equal(bob.pending.length, 0);
});

test("a delete for an unknown item waits in pending", () => {
  const alice = createDoc(1);
  const bob = createDoc(2);
  const a = localInsert(alice, 0, "a");
  const del = localDelete(alice, 0);
  receive(bob, del);
  receive(bob, a);
  assert.equal(text(bob), "");
  assert.equal(bob.pending.length, 0);
});

test("any delivery order gives the same text", () => {
  const rng = mulberry32(42);
  const alice = createDoc(1);
  const bob = createDoc(2);
  const aliceOps = Array.from({ length: 40 }, () => randomEdit(alice, rng));
  const bobOps = Array.from({ length: 40 }, () => randomEdit(bob, rng));
  for (let trial = 0; trial < 50; trial++) {
    const carol = createDoc(3);
    for (const op of shuffle([...aliceOps, ...bobOps], rng)) receive(carol, op);
    const dave = createDoc(4);
    for (const op of shuffle([...bobOps, ...aliceOps], rng)) receive(dave, op);
    assert.equal(text(carol), text(dave));
    assert.equal(carol.pending.length, 0);
  }
});

test("duplicate delivery is ignored", () => {
  const alice = createDoc(1);
  const out = [
    localInsert(alice, 0, "a"),
    localInsert(alice, 1, "b"),
    localInsert(alice, 0, "a"),
    localInsert(alice, 1, "b"),
    localDelete(alice, 0),
    localDelete(alice, 0),
  ];
  const bob = createDoc(2);
  out.forEach((x) => receive(bob, x));
  assert.equal(text(bob), text(alice));
  assert.equal(bob.items.length, alice.items.length);
});

test.only("duplicate delivery is ignored (rng)", () => {
  const rng = mulberry32(7);
  const alice = createDoc(1);
  const ops = 5;
  const ops = Array.from({ length: 6 }, () => randomEdit(alice, rng));
  const bob = createDoc(2);
  for (const op of shuffle([...ops, ...ops], rng)) receive(bob, op);
  assert.equal(text(bob), text(alice));
  assert.equal(bob.items.length, alice.items.length);
});
