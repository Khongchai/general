import assert from "node:assert/strict";
import test from "node:test";

type Doc = { client: number; clock: number; items: Item[] };
type ID = { client: number; clock: number };
type Item = { id: ID; origin: ID | null; content: string };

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

function integrate(list: Item[], item: Item): void;

function localInsert(doc: Doc, index: number, content: string): Item;

function receive(doc: Doc, item: Item): void;

test("sequential edits replicate", () => {
  const alice = createDoc(1);
  const bob = createDoc(2);
  receive(bob, localInsert(alice, 0, "h"));
  receive(bob, localInsert(alice, 1, "i"));
  receive(alice, localInsert(bob, 2, "!"));
  assert.equal(text(alice), "hi!");
  assert.equal(text(bob), "hi!");
});

test("concurrent inserts at the same spot diverge", () => {
  const alice = createDoc(1);
  const bob = createDoc(2);
  receive(bob, localInsert(alice, 0, "x"));
  const a = localInsert(alice, 1, "a");
  const b = localInsert(bob, 1, "b");
  receive(alice, b);
  receive(bob, a);
  assert.equal(text(alice), "xba");
  assert.equal(text(bob), "xab");
});
