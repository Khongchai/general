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

import assert from "node:assert/strict";
import test from "node:test";

test("index-based ops diverge when applied in different orders", () => {
  const start = "ac";
  const alice: Op = { type: "insert", index: 1, char: "b" };
  const bob: Op = { type: "delete", index: 0 };
  const aliceSees = apply(apply(start, alice), bob);
  const bobSees = apply(apply(start, bob), alice);
  assert.equal(aliceSees, "bc");
  assert.equal(bobSees, "cb");
});
