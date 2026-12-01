import assert from "node:assert/strict";
import test from "node:test";

type Op =
  | { type: "insert"; index: number; char: string }
  | { type: "delete"; index: number };

function apply(text: string, op: Op): string {
  const maxLen = Math.max(text.length, op.index + 1);
  let result = "";
  for (let i = 0; i < maxLen; i++) {
    const tok = text[i] ?? "";
    if (op.index !== i) {
      result += tok;
      continue;
    }

    if (op.type === "insert") {
      result += op.char;
      result += tok;
      continue;
    }

    // delete do nothing
  }
  return result;
}

test("index-based ops diverge when applied in different orders", () => {
  const start = "ac";
  const alice: Op = { type: "insert", index: 1, char: "b" };
  const bob: Op = { type: "delete", index: 0 };
  const aliceSees = apply(apply(start, alice), bob);
  const bobSees = apply(apply(start, bob), alice);
  assert.equal(aliceSees, "bc");
  assert.equal(bobSees, "cb");
});

// Optional part
/**
    Why operational transform is a pain in the ass. Going forward in this course,
    we won't be talking about OT anymore. So this is a simple implementation that
    shows how OT can be implemented to respect some consistent total ordering.

    Look at the number of cases you have to handle!
*/

type OpWithClock = (
  | { type: "insert"; index: number; char: string }
  | { type: "delete"; index: number }
) & {
  // can be anything, node id, logical clock + node id, whatever
  // number is a simple abstraction to make sure there is some total order.
  // this clock is an abstraction that means (click, clientID)
  clock: number;
};

function transform(
  /**
    Incoming op -- we have to find out how to resolve the incoming op.
  */
  _incoming: OpWithClock,
  /**
    Self op -- this has already been applied
  */
  _self: OpWithClock,
): OpWithClock {
  const incoming: OpWithClock = { ..._incoming };
  const self: OpWithClock = { ..._self };
  switch (true) {
    /**
    Example from wikipedia
    p1 is `_incoming`
    func T(ins(p1, c1, sid1), ins(p2, c2, sid2)):
    if (p1 < p2)
      return ins(p1, c1, sid1)
    else if (p1 = p2 and sid1 < sid2)
      return ins(p1, c1, sid1)
    else
      return ins(p1+1, c1, sid1)
    */
    case incoming.type === "insert" && self.type === "insert":
      // for the two cases below, think of them like this:
      // given ac
      // we want to add b and d.
      // two indexes will be added, 1 and 2
      // if 2 is applied first, 1 can stay.
      // if 1 is applied first, position 2 is now c, it has to get bumped to position 3.
      if (incoming.index < self.index) {
        break;
      }
      if (self.index < incoming.index) {
        incoming.index++;
        break;
      }

      // tie-breaking can use any order as long as they are the same
      // for every single client.
      if (incoming.clock < self.clock) {
        break;
      }

      incoming.index++;
      break;
    case incoming.type === "delete" && self.type === "delete":
      throw new Error("not implemented yet.");
    case incoming.type === "insert" && self.type === "delete":
    case incoming.type === "delete" && self.type === "insert":
      throw new Error("not implemented yet.");
    default:
      throw new Error("What the fuck are you doing?");
  }

  return incoming;
}

test("concurrent insert and delete at lower index where delete apply first should mean insert at lower index", () => {});

function converges(
  start: string,
  alice: OpWithClock,
  bob: OpWithClock,
): [string, string] {
  const aliceSees = (() => {
    const base = apply(start, alice);
    const transformed = transform(bob, alice);
    const out = apply(base, transformed);
    return out;
  })();
  const bobSees = (() => {
    const base = apply(start, bob);
    const transformed = transform(alice, bob);
    const out = apply(base, transformed);
    return out;
  })();
  const convergedTo: [string, string] = [aliceSees, bobSees];
  return convergedTo;
}

test("concurrent inserts at different indexes", () => {
  const alice: OpWithClock = { type: "insert", index: 1, char: "c", clock: 1 };
  const bob: OpWithClock = { type: "insert", index: 0, char: "b", clock: 2 };
  assert.deepEqual(converges("ad", alice, bob), ["bacd", "bacd"]);
});

test("concurrent inserts at the same index use the tie-break", () => {
  const alice: OpWithClock = { type: "insert", index: 1, char: "x", clock: 1 };
  const bob: OpWithClock = { type: "insert", index: 1, char: "y", clock: 2 };
  const [aliceSees, bobSees] = converges("ad", alice, bob);
  assert.equal(aliceSees, bobSees);
});
