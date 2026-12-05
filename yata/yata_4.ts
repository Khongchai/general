import assert from "node:assert/strict";
import test from "node:test";

type Doc = { client: number; clock: number; items: Item[] };
type ID = { client: number; clock: number };
type Item = { id: ID; origin: ID | null; content: string };

function text(doc: Doc): string {
  const joined = doc.items.map((x) => x.content).join("");
  return joined;
}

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

function integrate(list: Item[], item: Item): void {
  const originIndex = findIndex(list, item.origin);
  const afterOriginIndex = originIndex + 1;
  list.splice(afterOriginIndex, 0, item);
}

function localInsert(doc: Doc, index: number, content: string): Item {
  const itemBeforeId = doc.items[index - 1]?.id ?? null;
  const newItem: Item = {
    content,
    id: nextId(doc),
    origin: itemBeforeId,
  };
  integrate(doc.items, newItem);
  return newItem;
}

// this represents receive on another instance.
function receive(doc: Doc, item: Item): void {
  // {...item} because receive runs on another instance -- a quirk of our test environment.
  // it's not failing here yet but will fail in the later chapter.
  integrate(doc.items, { ...item });
}

test("concurrent siblings converge regardless of delivery order", () => {
  const docs = [createDoc(1), createDoc(2), createDoc(3)];
  const x = localInsert(docs[0], 0, "x");
  receive(docs[1], x);
  receive(docs[2], x);
  const a = localInsert(docs[0], 1, "a");
  const b = localInsert(docs[1], 1, "b");
  const c = localInsert(docs[2], 1, "c");
  receive(docs[0], c);
  receive(docs[0], b);
  receive(docs[1], a);
  receive(docs[1], c);
  receive(docs[2], b);
  receive(docs[2], a);
  assert.deepEqual(docs.map(text), ["xabc", "xabc", "xabc"]);
});

test("children of a concurrent sibling stay attached to it", () => {
  const alice = createDoc(1);
  const bob = createDoc(2);
  receive(bob, localInsert(alice, 0, "x"));
  const a1 = localInsert(alice, 1, "a");
  const a2 = localInsert(alice, 2, "A");
  const b1 = localInsert(bob, 1, "b");
  receive(alice, b1);
  receive(bob, a1);
  receive(bob, a2);
  assert.equal(text(alice), "xaAb");
  assert.equal(text(bob), "xaAb");
});
