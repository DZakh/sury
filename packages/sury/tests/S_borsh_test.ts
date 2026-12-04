import { setFlagsFromString } from "node:v8";
import { runInNewContext } from "node:vm";
import { expect, test } from "vitest";
import * as S from "../index.mjs";

// What a spec can't hold: what S.borshType accepts at the type level, and what
// it refuses while the schema is built, since every other dimension of a spec
// is read off the built schema and `spec new` refuses one that throws. Also
// what a decode leaves reachable or shares with its input, which no output
// shows.
test("S.borshType refuses a string or boolean schema at the type level", () => {
  S.int32.with(S.borshType, "u8");
  S.bigint.with(S.borshType, "u128");
  S.uint8Array.with(S.borshType, { length: 32 });
  S.array(S.int32).with(S.borshType, { length: 3 });
  S.union([1, 5]).with(S.borshType, "u8");
  S.schema({ kind: 3 }).with(S.borshType, "u8");
  // @ts-expect-error a string has no Borsh width
  () => S.string.with(S.borshType, "u8");
  // @ts-expect-error a boolean has no Borsh width
  () => S.borshType(S.boolean, "u8");
  // @ts-expect-error no such type
  () => S.number.with(S.borshType, "u9");
  // @ts-expect-error type names are lowercase
  () => S.borshType(S.bigint, "U64");
  // @ts-expect-error a list isn't { length }
  () => S.array(S.int32).with(S.borshType, [1, 2]);
});

test("S.borshType refuses a length past a u32", () => {
  expect(() => S.uint8Array.with(S.borshType, { length: 2 ** 33 })).toThrow(
    'Invalid Borsh type { length: 8589934592; }. Expected an integer or float type name, such as "u64", or { length } from 0 to 4294967295 for a fixed-size array',
  );
});

test("S.borshType refuses a type its schema can't hold while the schema is built", () => {
  expect(() => S.optional(S.bigint).with(S.borshType, "u64")).toThrow(
    `[Sury] S.borsh can't encode bigint | undefined. An Option's type goes on what it holds, such as S.optional(S.bigint.with(S.borshType, "u64"))`,
  );
  expect(() => S.bigint.with(S.borshType, "f64")).toThrow("[Sury] S.borsh can't encode bigint as f64. Use S.number");
  expect(() => S.array(S.int32).with(S.borshType, "u8")).toThrow(
    `[Sury] S.borsh can't encode int32[] as u8. A width goes on what it holds, such as S.array(S.number.with(S.borshType, "u8"))`,
  );
  expect(() => S.schema({ a: S.string }).with(S.borshType, "u8")).toThrow(
    `[Sury] S.borsh can't encode { a: string; }. With "u8", it needs one number literal from 0 to 255 as its discriminant`,
  );
  expect(() => S.number.with(S.borshType, "u128")).toThrow("[Sury] S.borsh can't encode number as u128. Use S.bigint");
  expect(() => S.borshType(S.string as S.Schema<unknown>, "u8")).toThrow(
    "[Sury] S.borsh can't encode string as u8. A width goes on S.number, S.bigint or their literals",
  );
  // @ts-expect-error a string has no Borsh width
  expect(() => S.string.with(S.borshType, { length: 2 })).toThrow(
    "[Sury] S.borsh can't encode string as a fixed-size array. Use { length } with S.array or S.uint8Array",
  );
});

// A spec can't print an ArrayBuffer output (codec-borsh-arraybuffer-chain
// holds the rest of this chain).
test("S.borsh writes into S.arrayBuffer", () => {
  const schema = S.arrayBuffer.with(S.to, S.borsh).with(S.to, S.schema({ x: S.number.with(S.borshType, "u8") }));
  const buffer = S.encodeOrThrow({ x: 4 }, schema);
  expect(buffer).toBeInstanceOf(ArrayBuffer);
  expect([...new Uint8Array(buffer)]).toEqual([4]);
});

test("S.borsh keeps no input alive once a decode returns", async () => {
  setFlagsFromString("--expose-gc");
  const gc = runInNewContext("gc") as () => void;
  const flat = S.decodeOrThrow(S.borsh, S.schema({ x: S.number, y: S.bigint.with(S.borshType, "u64") }));
  const Tree = S.recursive("Tree", (self) => S.schema({ v: S.number, children: S.array(self) }));
  const recursive = S.decodeOrThrow(S.borsh, Tree);
  const buffers = (() => {
    const flatBytes = new Uint8Array(16);
    expect(flat(flatBytes)).toEqual({ x: 0, y: 0n });
    const treeBytes = S.encodeOrThrow({ v: 1, children: [] }, Tree, S.borsh).slice();
    expect(recursive(treeBytes)).toEqual({ v: 1, children: [] });
    return [new WeakRef(flatBytes.buffer), new WeakRef(treeBytes.buffer)];
  })();
  await new Promise((resolve) => setTimeout(resolve, 0));
  gc();
  expect(buffers.map((buffer) => buffer.deref())).toEqual([undefined, undefined]);
});

test("S.borsh copies bytes out of a Buffer input", () => {
  const input = Buffer.from([1, 0, 0, 0, 7, 8, 9]);
  const output = S.decodeOrThrow(S.borsh, S.schema({ list: S.uint8Array, fixed: S.uint8Array.with(S.borshType, { length: 2 }) }))(input);
  input.fill(0);
  expect(output).toEqual({ list: new Uint8Array([7]), fixed: new Uint8Array([8, 9]) });
  expect([output.list.constructor, output.fixed.constructor]).toEqual([Uint8Array, Uint8Array]);
});

// The writer is built at runtime, so no spec snapshot shows its body.
const writerOf = (encode: unknown): string =>
  String((encode as { embedded: unknown[] }).embedded.find((fn) => typeof fn === "function" && String(fn).includes("b[p++]")));

test("S.borsh writes an enum member without checking again what its test compared", () => {
  const shapes = writerOf(S.encodeOrThrow(S.union([S.tuple(["circle", S.number]), S.tuple(["square", S.number])]), S.borsh));
  expect(shapes).not.toContain('E("tuple of 2"');
  expect(shapes).not.toContain('"circle"||E');
  const actions = writerOf(S.encodeOrThrow(S.union([S.schema({ type: "a", n: S.number }), S.schema({ type: "b" })]), S.borsh));
  expect(actions).not.toContain('E("object"');
  expect(actions).not.toContain('"a"||E');
  // A literal the test didn't compare still refuses another value.
  expect(() => S.encodeOrThrow(S.union([S.schema({ kind: "a", v: "x" }), S.schema({ kind: "b" })]), S.borsh)({ kind: "a", v: "y" } as never)).toThrow('Failed at v: Expected "x", received "y"');
});

test("S.borsh checks a 64-bit number once", () => {
  for (const type of ["u64", "i64"] as const) {
    const encode = S.encodeOrThrow(S.integer.with(S.borshType, type), S.borsh);
    expect(writerOf(encode).match(/\bE\(/g)).toHaveLength(1);
    expect(() => encode(1.5)).toThrow(`Expected ${type}, received 1.5`);
    expect(() => encode(2 ** 53)).toThrow("Expected a safe integer, received 9007199254740992");
  }
});
