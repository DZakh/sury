import { expect, test } from "vitest";
import * as S from "../index.mjs";

// Encodes share one slab and hand out views of it, which a spec of a single
// call can't see: these hold what comes back across calls.

const Message = S.schema({ id: S.int32, name: S.string });

test("a result keeps its bytes after later encodes", () => {
  const encode = S.encodeOrThrow(Message, S.borsh);
  const first = encode({ id: 1, name: "a" });
  const copy = first.slice();
  for (let i = 0; i < 2000; i++) encode({ id: i, name: "x".repeat(i % 50) });
  expect(first).toEqual(copy);
});

test("an encode inside a getter of another encode writes its own bytes", () => {
  const encode = S.encodeOrThrow(Message, S.borsh);
  let inner: Uint8Array | undefined;
  const outer = encode({
    id: 7,
    get name() {
      inner = encode({ id: 8, name: "in" });
      return "out";
    },
  });
  expect(S.decodeOrThrow(S.borsh, Message)(outer)).toEqual({ id: 7, name: "out" });
  expect(S.decodeOrThrow(S.borsh, Message)(inner!)).toEqual({ id: 8, name: "in" });
});

test("a message larger than the slab grows it, and the next starts a slab of its own", () => {
  const encode = S.encodeOrThrow(Message, S.borsh);
  const name = "é".repeat(20000);
  expect(S.decodeOrThrow(S.borsh, Message)(encode({ id: 1, name }))).toEqual({ id: 1, name });
  expect(encode({ id: 2, name: "y" }).buffer.byteLength).toBe(8192);
});

test("an encode stops at the nesting a decode reads", () => {
  const Tree = S.recursive("Tree", (self) => S.schema({ kids: S.array(self) }));
  const encode = S.encodeOrThrow(Tree, S.borsh);
  let ok: { kids: unknown[] } = { kids: [] };
  for (let i = 0; i < 900; i++) ok = { kids: [ok] };
  expect(S.decodeOrThrow(S.borsh, Tree)(encode(ok as never))).toEqual(ok);
  let deep = ok;
  for (let i = 0; i < 200; i++) deep = { kids: [deep] };
  expect(() => encode(deep as never)).toThrow("Nesting too deep");
});
