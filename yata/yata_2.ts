import assert from "node:assert/strict";
import test from "node:test";

/**
  Each peer has a client ID, a number unique to that peer. Each peer also keeps a clock, a counter it increments every time it creates an item. 
  The pair (client, clock) is unique across all peers without any coordination: no other peer uses your client number, and you never reuse a clock value.

  In Yjs this is the ID class, and the clock is per client, the same as here. Yjs client IDs are random 32-bit numbers generated for each Y.Doc instance.

  A new ID is minted from the base Doc.
 */
type ID = { client: number; clock: number };
type Item = { id: ID; content: string };
type Doc = { client: number; clock: number; items: Item[] };

function createDoc(client: number): Doc {
  return {
    client,
    clock: 0,
    items: [],
  };
}

// null represents "no neighbor"
function sameId(a: ID | null, b: ID | null): boolean {
  if (a === null || b === null) return a === b;
  return a.client === b.client && a.clock === b.clock;
}

function findIndex(items: Item[], id: ID): number {
  const foundIndex = items.findIndex((i) => sameId(id, i.id));
  return foundIndex;
}

function nextId(doc: Doc): ID {
  return {
    client: doc.client,
    clock: doc.clock++,
  };
}

function localInsert(doc: Doc, index: number, content: string): Item {
  const newItem: Item = {
    content,
    id: nextId(doc),
  };
  doc.items.splice(index, 0, newItem);
  return newItem;
}

function text(doc: Doc): string {
  const joined = doc.items.map((x) => x.content).join("");
  return joined;
}

test("local inserts build text", () => {
  const doc = createDoc(1);
  localInsert(doc, 0, "h");
  localInsert(doc, 1, "l");
  localInsert(doc, 1, "e");
  localInsert(doc, 3, "o");
  localInsert(doc, 3, "l");
  assert.equal(text(doc), "hello");
  assert.deepEqual(
    doc.items.map((item) => item.id.clock),
    [0, 2, 1, 4, 3],
  );
});

test("findIndex locates an item by id after other inserts move it", () => {
  const doc = createDoc(1);
  const h = localInsert(doc, 0, "h");
  localInsert(doc, 0, "x");
  localInsert(doc, 0, "y");
  assert.equal(findIndex(doc.items, h.id), 2);
  assert.equal(findIndex(doc.items, { client: 9, clock: 0 }), -1);
});

/**
Bonus: 
  1. Why not use a random UUID per character instead of (client, clock)?
  Ans: Every node can then answer whether they have already seen some messages
       from specific clientID without having to store every single message like UUID. You can just compare ID and use its clock. This does not give total ordering like pure lamport timestamp.
       With lamport timestamp, you do max(recieved, local) + 1 then tie break with clientId and you get total ordering, but 
       yjs clock is just a tuple of (client, clock) per client. Yjs's timestamp only satisfy the happened-before relationship 
       within one client, not across all participants. Yjs author however seems to regard this as a type of lamport timestamp so whatever floats his boat.
  2. What breaks if two peers accidentally use the same client ID?
  Ans: Dataloss: let's say Alice and Bob use the same clientID.
  A third peer receives Alice's 1,0 and bob's 1,0. Bob's arrives later. Peer may choose
  to drop bob's message and ignores it as duplicate. [permanent divergence] Another peer might receive
  bob's first so now there is a divergence. Both peers have the same state vector, so sync thinks there's nothing to send, and they never fix it.
  So next "insert after 1,0" lands after different characters in different peers.


*/
