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

// your solution -- corrected
// the problem was confusion between item's position (position to insert the item at)
// and the item's left (its dependecy).
// function integrate(list: Item[], item: Item): void {
//   const left = findIndex(list, item.origin);
//   for (let i = left + 1; i < list.length; i++) {
//     if (sameId(list[i].origin, item.origin)) {
//       if (list[i].id.client < item.id.client) continue;
//       list.splice(i, 0, item);
//       return;
//     }
//     const itemOriginIndex = findIndex(list, list[i].origin);
//     if (itemOriginIndex > left) {
//       continue;
//     }

//     list.splice(i, 0, item);
//     return;
//   }
//   list.push(item);
// }

// claude's solution
function integrate(list: Item[], item: Item): void {
  const left = findIndex(list, item.origin);
  let i = left + 1;
  for (; i < list.length; i++) {
    const other = list[i];
    const otherLeft = findIndex(list, other.origin);
    if (otherLeft === left && other.id.client < item.id.client) {
      continue;
    } else if (otherLeft > left) {
      // in the second test, without this branch, xaAb would become xabA since
      // the conflict resolution would have relied only on clientID and alice's clientID is less than
      // bob's
      continue;
    }
    break;
  }
  list.splice(i, 0, item);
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

/**
The bug: Alice types X then a (so a has origin X). Bob receives both, 
puts his cursor between X and a, and types b. Bob's b also has origin X. 
Bob's client (2) is higher than Alice's (1), so the scan skips a and 
Bob sees Xab. He typed at index 1 and his character appeared at index 2, 
on his own screen.
The rule can't tell **"concurrent with a"** apart from "typed in front of a 
after seeing it". The origin alone doesn't record that Bob saw a.
*/

test(
  "a local insert lands where the user typed it",
  { todo: "fixed in episode 5" },
  () => {
    const alice = createDoc(1);
    const bob = createDoc(2);
    receive(bob, localInsert(alice, 0, "X"));
    receive(bob, localInsert(alice, 1, "a"));
    localInsert(bob, 1, "b");
    assert.equal(text(bob), "Xba");
  },
);

/**
Questions
RGA, another text CRDT, fixes this bug by giving each item a Lamport timestamp and sorting siblings newest-first. Why does "newest first" fix the Xba case?
In the Xba case, what other piece of information did Bob have at the moment he typed that Alice's a didn't record?

I wanna try to answer these two questions.

Second questions' answer: information alice didn't have is that bob has already seen alice's A
First question's answer: a lamport timestmap would have helped naswer. THe logical clock from bob would be greater than alice's changes.
*/
