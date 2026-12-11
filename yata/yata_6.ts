import assert from "node:assert/strict";
import test from "node:test";

type Doc = { client: number; clock: number; items: Item[] };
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

/**
Original solution, correct but weird

```ts
function insertPosition(items: Item[], index: number): number {
  const visibleItem = visibleItemAt(items, index);
  if (!visibleItem) return items.length;
  const insertAt = findIndex(items, visibleItem.id);
  if (!insertAt) {
    throw new Error(
      "Invalid state, can't find position of item we were just told exist.",
    );
  }
  return insertAt - 1;
```
}

 */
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

function receive(doc: Doc, op: Op): void {
  // receive can use the position in op directly since Item uses real position in the document,
  // not the visible index.
  if (op.type === "insert") {
    integrate(doc.items, { ...op.item });
  } else if (op.type === "delete") {
    const pos = findIndex(doc.items, op.id);
    const toDelete = doc.items[pos];
    if (toDelete) {
      toDelete.deleted = true;
    }
  }
}

function text(doc: Doc): string {
  const out = doc.items
    .filter((x) => !x.deleted)
    .map((x) => x.content)
    .join("");
  return out;
}

function typeInto(doc: Doc, peers: Doc[], index: number, value: string): void {
  for (const [offset, char] of [...value].entries()) {
    const op = localInsert(doc, index + offset, char);
    for (const peer of peers) receive(peer, op);
  }
}

test("deleted items stay in the list but leave the text", () => {
  const doc = createDoc(1);
  typeInto(doc, [], 0, "abc");
  localDelete(doc, 1);
  assert.equal(text(doc), "ac");
  assert.equal(doc.items.length, 3);
});

test("insert next to a concurrently deleted item", () => {
  const alice = createDoc(1);
  const bob = createDoc(2);
  typeInto(alice, [bob], 0, "abc");
  const del = localDelete(alice, 1);
  const ins = localInsert(bob, 2, "X");
  receive(alice, ins);
  receive(bob, del);
  assert.equal(text(alice), "aXc");
  assert.equal(text(bob), "aXc");
});

test("concurrent deletes of the same item", () => {
  const alice = createDoc(1);
  const bob = createDoc(2);
  typeInto(alice, [bob], 0, "abc");
  const fromAlice = localDelete(alice, 1);
  const fromBob = localDelete(bob, 1);
  receive(alice, fromBob);
  receive(bob, fromAlice);
  assert.equal(text(alice), "ac");
  assert.equal(text(bob), "ac");
});

test("local insert after a tombstone uses visible indexes", () => {
  const doc = createDoc(1);
  typeInto(doc, [], 0, "abc");
  localDelete(doc, 1);
  localInsert(doc, 1, "Z");
  assert.equal(text(doc), "aZc");
  localInsert(doc, 3, "!");
  assert.equal(text(doc), "aZc!");
});
