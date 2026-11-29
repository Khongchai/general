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
  _op: OpWithClock,
  /**
    Self op -- this has already been applid.
    Against is applied first.
  */
  _against: OpWithClock,
): OpWithClock {
  const op: OpWithClock = { ..._op };
  const against: OpWithClock = { ..._against };
  switch (true) {
    case op.type === "insert" && against.type === "insert":
      if (op.index !== against.index) {
        break;
      }
      // tie-breaking can use any order as long as they are the same
      // for every single client.
      if (op.clock > against.clock) {
        against.index++;
      } else {
        op.index++;
      }
      break;
    case op.type === "delete" && against.type === "delete":
      throw new Error("not implemented yet.");
    case op.type === "insert" && against.type === "delete":
    case op.type === "delete" && against.type === "insert":
      throw new Error("not implemented yet.");
    default:
      throw new Error("What the fuck are you doing?");
  }

  return against;
}

test("concurrent insert and delete at lower index where delete apply first should mean insert at lower index", () => {});

function converges(
  start: string,
  alice: OpWithClock,
  bob: OpWithClock,
): [string, string] {
  const aliceSees = apply(apply(start, alice), transform(bob, alice));
  const bobSees = apply(apply(start, bob), transform(alice, bob));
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
