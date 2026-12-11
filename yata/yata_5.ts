import assert from "node:assert/strict";
import test from "node:test";

type Doc = { client: number; clock: number; items: Item[] };
type ID = { client: number; clock: number };
type Item = {
  id: ID;
  origin: ID | null;
  rightOrigin: ID | null;
  content: string;
};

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

function localInsert(doc: Doc, index: number, content: string): Item {
  const itemBeforeId = doc.items[index - 1]?.id ?? null;
  const itemAfterId = doc.items[index]?.id ?? null;
  const newItem: Item = {
    content,
    id: nextId(doc),
    origin: itemBeforeId,
    rightOrigin: itemAfterId,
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
function permutations<T>(values: T[]): T[][] {
  if (values.length <= 1) return [values];
  return values.flatMap((value, i) =>
    permutations([...values.slice(0, i), ...values.slice(i + 1)]).map(
      (rest) => [value, ...rest],
    ),
  );
}

test("Contiguous insertions", () => {
  const alice = createDoc(1);
  const bob = createDoc(2);
  [
    localInsert(alice, 0, "a"),
    localInsert(alice, 1, "b"),
    localInsert(alice, 2, "c"),
  ].forEach((x) => receive(bob, x));

  const X = localInsert(bob, 2, "X");
  receive(alice, X);

  assert.equal(text(alice), "abXc");
  assert.equal(text(bob), "abXc");
});

test("a local insert lands where the user typed it", () => {
  const alice = createDoc(1);
  const bob = createDoc(2);
  receive(bob, localInsert(alice, 0, "X"));
  receive(bob, localInsert(alice, 1, "a"));
  localInsert(bob, 1, "b");
  assert.equal(text(bob), "Xba");
});

test("concurrent siblings converge for every delivery order", () => {
  const docs = [createDoc(1), createDoc(2), createDoc(3)];
  const x = localInsert(docs[0], 0, "x");
  receive(docs[1], x);
  receive(docs[2], x);
  const concurrent = [
    localInsert(docs[0], 1, "a"),
    localInsert(docs[1], 1, "b"),
    localInsert(docs[2], 1, "c"),
  ];

  const results = new Set<string>();
  const perm = permutations(concurrent);
  for (const order of perm) {
    const fresh = createDoc(99);
    receive(fresh, x);
    for (const item of order) receive(fresh, item);
    results.add(text(fresh));
  }
  assert.deepEqual([...results], ["xabc"]);
});

test("concurrent runs of typing do not interleave", () => {
  const alice = createDoc(1);
  const bob = createDoc(2);
  const fromAlice = [localInsert(alice, 0, "a"), localInsert(alice, 1, "b")];
  const fromBob = [localInsert(bob, 0, "c"), localInsert(bob, 1, "d")];
  for (const item of fromBob) {
    receive(alice, item);
  }
  for (const item of fromAlice) {
    receive(bob, item);
  }
  const aliceText = text(alice);
  const bobText = text(bob);
  assert.equal(aliceText, bobText);
  // either is ok, depdnding on the clientId tie-breaking
  // for this course, it's always abcd, but I think claude
  // added it like this so it's clear why.
  assert.ok(["abcd", "cdab"].includes(text(alice)));
});

test("nested concurrent inserts converge for every delivery order", () => {
  const alice = createDoc(1);
  const bob = createDoc(2);
  const carol = createDoc(3);
  const x = localInsert(alice, 0, "x");
  const y = localInsert(alice, 1, "y");
  for (const doc of [bob, carol]) {
    receive(doc, x);
    receive(doc, y);
  }
  const a1 = localInsert(alice, 1, "1");
  const a2 = localInsert(alice, 2, "2");
  const b1 = localInsert(bob, 1, "3");
  const c1 = localInsert(carol, 1, "4");
  receive(carol, b1);
  const c2 = localInsert(carol, 2, "5");
  const ops = [a1, a2, b1, c1, c2];
  const results = new Set<string>();
  for (const order of permutations(ops)) {
    const fresh = createDoc(99);
    receive(fresh, x);
    receive(fresh, y);
    const queue = [...order];
    while (queue.length > 0) {
      const index = queue.findIndex((item) =>
        [item.origin, item.rightOrigin].every(
          (id) => id === null || findIndex(fresh.items, id) !== -1,
        ),
      );
      receive(fresh, queue.splice(index, 1)[0]);
    }
    results.add(text(fresh));
  }
  assert.equal(results.size, 1);
});

/**
  Key idea: 
    Everything the author had seen was at or left of origin, or at or right of rightOrigin. Nothing they had seen was between them.

    So anything a receiving peer has between origin and right origin must therefore be concurrent.
    This is the key idea that differentiate yjs's approach of using left and right origin for concurrency resolution that's different from lamport timestamp.
   */
