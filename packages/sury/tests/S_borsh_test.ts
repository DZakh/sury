import { expect, test } from "vitest";
import * as S from "../index.mjs";

// What a spec can't hold: what S.borshType accepts at the type level, and what
// it refuses while the schema is built.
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
});

test("S.borshType refuses a length past a u32", () => {
  expect(() => S.uint8Array.with(S.borshType, { length: 2 ** 33 })).toThrow(
    'Invalid Borsh type { length: 8589934592; }. Expected an integer or float type name, such as "u64", or { length } from 0 to 4294967295 for a fixed-size array',
  );
});
