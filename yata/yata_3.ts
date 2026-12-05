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

/**
 * Find item's origin and put item right beside it.
 */
function integrate(list: Item[], item: Item): void {
  const originIndex = findIndex(list, item.origin);
  // we can do + 1 here because we returned -1 for null case instead of
  // in findIndex.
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

test("sequential edits replicate", () => {
  const alice = createDoc(1);
  const bob = createDoc(2);
  const aliceWrites1 = localInsert(alice, 0, "h");
  receive(bob, aliceWrites1);
  const aliceWrites2 = localInsert(alice, 1, "i");
  receive(bob, aliceWrites2);
  const aliceWrites3 = localInsert(bob, 2, "!");
  receive(alice, aliceWrites3);
  assert.equal(text(alice), "hi!");
  assert.equal(text(bob), "hi!");
});

test("concurrent inserts at the same spot diverge", () => {
  const alice = createDoc(1);
  const bob = createDoc(2);
  // both alice and bob = x
  receive(bob, localInsert(alice, 0, "x"));
  // alice = xa
  const a = localInsert(alice, 1, "a");
  // bob = xb
  const b = localInsert(bob, 1, "b");
  // alice = xba
  receive(alice, b);
  // bob = xab
  receive(bob, a);
  // this diverge happens because both origins point to x so
  // whichever arrives last wins.
  assert.equal(text(alice), "xba");
  assert.equal(text(bob), "xab");
});

/**
Extra questions: 
   Q: Two items "conflict" when they share an origin and neither author had seen the other's item. Can two items from the same client ever conflict?
   A: No they can't. Local edits are sequential so there is only one item next to one thing at any moment. When local item do conflict, it's when the user
      place their cursor in front c and type b in ac so it becomes abc. In this case, we need local conflict resolution (in later episode).

   Q: Add a third peer, Carol, who receives ops from Alice and Bob over separate connections. Bob's ! in the first test has origin i. Bob had i when he typed !, but his message can still reach Carol before Alice's message with i does. What does Carol's text become? Notice that findIndex returns -1 both for a null origin and for an origin that isn't there.
   A: In our case, carol would get !hi since an item with missing origin gets placed at the beginning.
*/
