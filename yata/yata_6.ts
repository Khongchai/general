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

function insertPosition(items: Item[], index: number): number {}

function visibleItemAt(items: Item[], index: number): Item {
  const filtered = items.filter((x) => !x.deleted);
  const out = filtered[index];
  return out;
}

function localInsert(doc: Doc, index: number, content: string): Op {
  const visible = visibleItemAt(doc.items, index);
  const visibleRealIndex = findIndex(doc.items, visible.id);
  const before = doc.items[visibleRealIndex - 1] ?? null;
  const after = doc.items[visibleRealIndex + 1] ?? null;
  const newItem = {
    content,
    deleted: false,
    id: nextId(doc),
    origin: before.id,
    rightOrigin: after.id,
  };
  doc.items.splice(index, 0, newItem);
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

function receive(doc: Doc, op: Op): void {}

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
