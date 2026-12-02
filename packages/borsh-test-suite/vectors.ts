// Byte vectors other Borsh implementations hold themselves to, transcribed by
// hand from their test suites. Each names its source; the values are written
// as the Sury schema reads them.
//
// - zorsh: r-near/zorsh rust/borsh-oracle/tests/conformance.rs, checked there
//   against borsh-rs 1.8.1 with de_strict_order (MIT).
// - borsh-rs: near/borsh-rs borsh/tests/deserialization_errors/test_initial.rs
//   (MIT or Apache-2.0).
// - borsh-js: near/borsh-js borsh-ts/test/(de)serialize.test.js and
//   structures.js (MIT or Apache-2.0). Its map tests are insertion-ordered, not
//   canonical, and are left out.
// - borsh-construct-py: near/borsh-construct-py tests/test_core.py (MIT).

import * as S from "sury";

type Schema = S.Schema<unknown, unknown>;

export type Vector = {
  source: "zorsh" | "borsh-rs" | "borsh-js" | "borsh-construct-py";
  name: string;
  schema: () => Schema;
} & (
  | { value: unknown; hex: string } // encodes to hex, and hex decodes to value
  | { decodeRejects: string }
  | { encodeRejects: unknown }
  | { refused: true } // the type has no Borsh form, which Rust refuses too
);

const int = (type: S.BorshType) => S.number.with(S.borshType, type) as Schema;
const big = (type: S.BorshType) => S.bigint.with(S.borshType, type) as Schema;
const fixed = (schema: Schema, length: number) => schema.with(S.borshType, { length }) as Schema;
const enumOf = (members: unknown[]) => S.union(members) as Schema;
const hexOf = (bytes: number[]) => bytes.map((b) => b.toString(16).padStart(2, "0")).join("");
const bits = (hex: string): number => {
  const view = new DataView(new ArrayBuffer(hex.length / 2));
  hex.match(/../g)!.forEach((byte, i) => view.setUint8(i, parseInt(byte, 16)));
  return hex.length === 8 ? view.getFloat32(0) : view.getFloat64(0);
};

const vectors: Vector[] = [];
const golden = (source: Vector["source"], name: string, schema: () => Schema, value: unknown, hex: string) =>
  vectors.push({ source, name, schema, value, hex });
const rejectsBytes = (source: Vector["source"], name: string, schema: () => Schema, hex: string) =>
  vectors.push({ source, name, schema, decodeRejects: hex });
const rejectsValue = (source: Vector["source"], name: string, schema: () => Schema, value: unknown) =>
  vectors.push({ source, name, schema, encodeRejects: value });
const refused = (source: Vector["source"], name: string, schema: () => Schema) => vectors.push({ source, name, schema, refused: true });

// zorsh: integers at their exact bounds, and one past them.
const bounds: [string, bigint, bigint, string, string][] = [
  ["u8", 0n, 255n, "00", "ff"],
  ["u16", 0n, 65535n, "0000", "ffff"],
  ["u32", 0n, 4294967295n, "00000000", "ffffffff"],
  ["u64", 0n, 18446744073709551615n, "0000000000000000", "ffffffffffffffff"],
  ["u128", 0n, 340282366920938463463374607431768211455n, "0".repeat(32), "f".repeat(32)],
  ["i8", -128n, 127n, "80", "7f"],
  ["i16", -32768n, 32767n, "0080", "ff7f"],
  ["i32", -2147483648n, 2147483647n, "00000080", "ffffff7f"],
  ["i64", -9223372036854775808n, 9223372036854775807n, "0000000000000080", "ffffffffffffff7f"],
  ["i128", -170141183460469231731687303715884105728n, 170141183460469231731687303715884105727n, "00000000000000000000000000000080", "ffffffffffffffffffffffffffffff7f"],
];
for (const [type, min, max, low, high] of bounds) {
  const wide = type.endsWith("64") || type.endsWith("128");
  const of = (value: bigint) => (wide ? value : Number(value));
  const schema = () => (wide ? big(type as S.BorshType) : int(type as S.BorshType));
  golden("zorsh", `${type} min`, schema, of(min), low);
  golden("zorsh", `${type} max`, schema, of(max), high);
  rejectsValue("zorsh", `${type} below min`, schema, of(min - 1n));
  rejectsValue("zorsh", `${type} above max`, schema, of(max + 1n));
}
golden("zorsh", "u128 carry", () => big("u128"), 18446744073709551616n, "00000000000000000100000000000000");
golden("zorsh", "i128 -1", () => big("i128"), -1n, "f".repeat(32));

// zorsh: floats by their bits. Every NaN is refused, both ways.
for (const [type, hex, wire] of [
  ["f32", "00000000", "00000000"],
  ["f32", "80000000", "00000080"],
  ["f32", "7f800000", "0000807f"],
  ["f32", "ff800000", "000080ff"],
  ["f32", "00000001", "01000000"],
  ["f32", "7f7fffff", "ffff7f7f"],
  ["f64", "8000000000000000", "0000000000000080"],
  ["f64", "7ff0000000000000", "000000000000f07f"],
  ["f64", "fff0000000000000", "000000000000f0ff"],
  ["f64", "0000000000000001", "0100000000000000"],
] as const) {
  golden("zorsh", `${type} bits ${hex}`, () => int(type), bits(hex), wire);
}
for (const [type, wire] of [
  ["f32", "0000c07f"],
  ["f32", "0100807f"],
  ["f32", "ffffffff"],
  ["f32", "3412c0ff"],
  ["f64", "000000000000f87f"],
  ["f64", "010000000000f07f"],
  ["f64", "ffffffffffffffff"],
] as const) {
  const nan = () => S.union([S.number, S.schema(NaN)]).with(S.borshType, type) as Schema;
  rejectsValue("zorsh", `${type} NaN ${wire}`, nan, NaN);
  rejectsBytes("zorsh", `${type} NaN ${wire}`, () => int(type), wire);
}

// zorsh: the registry's concrete types.
const transfer = () => S.schema({ receiver: S.string, amount: big("u128") }) as Schema;
const storageDeposit = () => S.schema({ token_id: S.string, account_id: S.string, storage_deposit_amount: S.optional(big("u128")) }) as Schema;
const explicitEnum = () =>
  enumOf([
    S.schema({ variant: 3 }),
    S.schema({ variant: 17, value: int("u16") }),
    S.schema({ variant: 250, label: S.string, enabled: S.boolean }),
  ]).with(S.borshType, "u8") as Schema;
const status = () => enumOf(["Pending", "Active", "Done"]);
const sparseStatus = () => enumOf([1, 5]).with(S.borshType, "u8") as Schema;
const shape = () =>
  enumOf([S.schema({ variant: "Empty" }), S.schema({ variant: "Square", value: int("u32") }), S.schema({ variant: "Rect", width: int("u16"), height: int("u16") })]);
const only = () => S.schema({ variant: 0 }).with(S.borshType, "u8") as Schema;
const result = (ok: Schema, err: Schema) => enumOf([S.schema({ tag: "Err", value: err }), S.schema({ tag: "Ok", value: ok })]);

golden("zorsh", "bool false", () => S.boolean as Schema, false, "00");
golden("zorsh", "bool true", () => S.boolean as Schema, true, "01");
golden("zorsh", "string with BOM and emoji", () => S.string as Schema, "\u{feff}a🦀", "08000000efbbbf61f09fa680");
golden("zorsh", "bytes", () => S.tuple([S.uint8Array]) as Schema, [new Uint8Array([0, 255, 128])], "0300000000ff80");
golden("zorsh", "[u8; 32]", () => S.tuple([fixed(S.uint8Array as Schema, 32)]) as Schema, [new Uint8Array(32)], "00".repeat(32));
golden("zorsh", "Vec<u16>", () => S.array(int("u16")) as Schema, [1, 256], "0200000001000001");
golden("zorsh", "[u16; 3]", () => fixed(S.array(int("u16")) as Schema, 3), [0, 1, 65535], "00000100ffff");
golden("zorsh", "[[u8; 2]; 2]", () => fixed(S.array(fixed(S.array(int("u8")) as Schema, 2)) as Schema, 2), [[1, 2], [3, 4]], "01020304");
golden("zorsh", "Vec<[u16; 2]>", () => S.array(fixed(S.array(int("u16")) as Schema, 2)) as Schema, [[1, 513]], "0100000001000102");
golden("zorsh", "(u8, u128)", () => S.tuple([int("u8"), big("u128")]) as Schema, [7, 18446744073709551616n], "0700000000000000000100000000000000");
golden("zorsh", "Option<u128> None", () => S.optional(big("u128")) as Schema, undefined, "00");
golden("zorsh", "Option<u128> Some", () => S.optional(big("u128")) as Schema, 1n, "0101000000000000000000000000000000");
golden(
  "zorsh",
  "StorageDeposit",
  storageDeposit,
  { token_id: "a", account_id: "b", storage_deposit_amount: 1n },
  "010000006101000000620101000000000000000000000000000000",
);
golden("zorsh", "ExplicitEnum Idle", explicitEnum, { variant: 3 }, "03");
golden("zorsh", "ExplicitEnum Count", explicitEnum, { variant: 17, value: 513 }, "110102");
golden("zorsh", "ExplicitEnum Named", explicitEnum, { variant: 250, label: "x", enabled: true }, "fa010000007801");
golden("zorsh", "Status Pending", status, "Pending", "00");
golden("zorsh", "Status Done", status, "Done", "02");
golden("zorsh", "SparseStatus Pending", sparseStatus, 1, "01");
golden("zorsh", "SparseStatus Done", sparseStatus, 5, "05");
golden("zorsh", "Shape Empty", shape, { variant: "Empty" }, "00");
golden("zorsh", "Shape Square", shape, { variant: "Square", value: 5 }, "0105000000");
golden("zorsh", "Shape Rect", shape, { variant: "Rect", width: 513, height: 2 }, "0201020200");
golden("zorsh", "Result<u16, String> Ok", () => result(int("u16"), S.string as Schema), { tag: "Ok", value: 513 }, "010102");
golden("zorsh", "Result<u16, String> Err", () => result(int("u16"), S.string as Schema), { tag: "Err", value: "x" }, "000100000078");
golden("zorsh", "Result<Option<u8>, ()> Ok(None)", () => result(S.optional(int("u8")) as Schema, S.schema(null) as Schema), { tag: "Ok", value: undefined }, "0100");
golden("zorsh", "Result<Option<u8>, ()> Ok(Some)", () => result(S.optional(int("u8")) as Schema, S.schema(null) as Schema), { tag: "Ok", value: 7 }, "010107");
golden("zorsh", "Result<Option<u8>, ()> Err", () => result(S.optional(int("u8")) as Schema, S.schema(null) as Schema), { tag: "Err", value: null }, "00");
// Its Err holds a Vec<()>, which has no Borsh form, so only Ok is spelled: an
// enum of one variant, whose tag is Ok's.
golden("zorsh", "Result<(), Vec<()>> Ok", () => S.schema({ tag: 1 }).with(S.borshType, "u8") as Schema, { tag: 1 }, "01");
rejectsBytes("zorsh", "Result<(), Vec<()>> Err", () => S.schema({ tag: 1 }).with(S.borshType, "u8") as Schema, "0000000000");
golden("zorsh", "Option<Option<u8>> None", () => S.optional(S.nullable(int("u8"))) as Schema, undefined, "00");
golden("zorsh", "Option<Option<u8>> Some(None)", () => S.optional(S.nullable(int("u8"))) as Schema, null, "0100");
golden("zorsh", "Option<Option<u8>> Some(Some)", () => S.optional(S.nullable(int("u8"))) as Schema, 255, "0101ff");
rejectsBytes("zorsh", "Option<Option<u8>> inner tag 2", () => S.optional(S.nullable(int("u8"))) as Schema, "0102");
for (const hex of ["", "01", "0101", "00", "0001000000", "0001000000ff", "01010200"]) {
  rejectsBytes("zorsh", `Result<u16, String> malformed ${hex}`, () => result(int("u16"), S.string as Schema), hex);
}
for (let tag = 2; tag <= 255; tag++) {
  rejectsBytes("zorsh", `Result<u16, String> tag ${tag}`, () => result(int("u16"), S.string as Schema), tag.toString(16).padStart(2, "0"));
}
golden("zorsh", "Transfer", transfer, { receiver: "é🦀", amount: 513n }, "06000000c3a9f09fa68001020000000000000000000000000000");
rejectsBytes("zorsh", "Transfer truncated", transfer, "0000000001");

// zorsh: malformed input, and one byte past a whole value.
for (const [name, schema, hex] of [
  ["bool 2", () => S.boolean as Schema, "02"],
  ["u8 empty", () => int("u8"), ""],
  ["u8 trailing", () => int("u8"), "0000"],
  ["u128 truncated", () => big("u128"), "00"],
  ["Option tag 2", () => S.optional(big("u128")) as Schema, "02"],
  ["String invalid UTF-8", () => S.string as Schema, "01000000ff"],
  ["String truncated", () => S.string as Schema, "0200000061"],
  ["ExplicitEnum tag 0", explicitEnum, "00"],
  ["ExplicitEnum Count truncated", explicitEnum, "11"],
  ["Status tag 3", status, "03"],
  ["SparseStatus tag 0", sparseStatus, "00"],
  ["SparseStatus tag 2", sparseStatus, "02"],
  ["Only tag 1", only, "01"],
  ["Shape tag 3", shape, "03"],
  ["Shape Square truncated", shape, "01050000"],
  ["bytes length beyond input", () => S.tuple([S.uint8Array]) as Schema, "ffffffff"],
  ["Vec<u16> length beyond input", () => S.array(int("u16")) as Schema, "ffffffff"],
  ["HashMap length beyond input", () => S.record(S.string) as Schema, "ffffffff"],
  ["bool trailing", () => S.boolean as Schema, "0100"],
  ["u8 1 trailing", () => int("u8"), "0100"],
  ["() trailing", () => S.schema(null) as Schema, "00"],
  ["struct {} trailing", () => S.schema({}) as Schema, "00"],
  ["Option<()> trailing", () => S.optional(S.schema(null)) as Schema, "0000"],
  ["[(); 0] trailing", () => S.tuple([]) as Schema, "00"],
] as const) {
  rejectsBytes("zorsh", name, schema, hex);
}

// zorsh: types that encode to no bytes, and collections of them, which Rust
// refuses to read a length of.
golden("zorsh", "()", () => S.schema(null) as Schema, null, "");
golden("zorsh", "struct {}", () => S.schema({}) as Schema, {}, "");
golden("zorsh", "((),)", () => S.tuple([S.schema(null)]) as Schema, [null], "");
golden("zorsh", "[(); 0]", () => S.tuple([]) as Schema, [], "");
golden("zorsh", "[(); 1]", () => S.tuple([S.schema(null)]) as Schema, [null], "");
golden("zorsh", "[u8; 0]", () => S.tuple([fixed(S.uint8Array as Schema, 0)]) as Schema, [new Uint8Array(0)], "");
golden("zorsh", "Option<()> None", () => S.optional(S.schema(null)) as Schema, undefined, "00");
golden("zorsh", "Option<()> Some", () => S.optional(S.schema(null)) as Schema, null, "01");
golden("zorsh", "Vec<Option<()>>", () => S.array(S.optional(S.schema(null))) as Schema, [undefined, null], "020000000001");
golden("zorsh", "Only", only, { variant: 0 }, "00");
refused("zorsh", "Vec<()>", () => S.array(S.schema(null)) as Schema);
refused("zorsh", "Vec<struct {}>", () => S.array(S.schema({})) as Schema);
refused("zorsh", "Vec<[u8; 0]>", () => S.array(fixed(S.uint8Array as Schema, 0)) as Schema);
refused("zorsh", "Vec<Vec<()>>", () => S.array(S.array(S.schema(null))) as Schema);
rejectsBytes("zorsh", "Vec<Only> is not zero-sized", () => S.array(only()) as Schema, "01000000");

// zorsh: canonical order, through `S.record` and the sorted lists sets are.
golden("zorsh", "BTreeSet<String>", () => S.record(S.schema(null)) as Schema, { a: null, b: null }, "0200000001000000610100000062");
rejectsBytes("zorsh", "BTreeSet<String> unsorted", () => S.record(S.schema(null)) as Schema, "0200000001000000620100000061");
rejectsBytes("zorsh", "BTreeSet<String> duplicate", () => S.record(S.schema(null)) as Schema, "0200000001000000610100000061");
golden("zorsh", "BTreeSet<i16>", () => S.array(int("i16")) as Schema, [-32768, -1, 0, 32767], "040000000080ffff0000ff7f");
golden("zorsh", "BTreeSet<bool>", () => S.array(S.boolean) as Schema, [false, true], "020000000001");
golden(
  "zorsh",
  "BTreeSet<i128>",
  () => S.array(big("i128")) as Schema,
  [-170141183460469231731687303715884105728n, 170141183460469231731687303715884105727n],
  "0200000000000000000000000000000000000080ffffffffffffffffffffffffffffff7f",
);
golden("zorsh", "BTreeSet<u128>", () => S.array(big("u128")) as Schema, [0n, 340282366920938463463374607431768211455n], "0200000000000000000000000000000000000000ffffffffffffffffffffffffffffffff");
golden("zorsh", "BTreeMap<u16, String>", () => S.array(S.tuple([int("u16"), S.string])) as Schema, [[1, "a"], [256, "b"]], "020000000100010000006100010100000062");
rejectsBytes("zorsh", "BTreeSet<bool> byte 2", () => S.array(S.boolean) as Schema, "0100000002");

// borsh-rs: the deserialization errors it tests by message.
const structB = () => S.schema({ x: big("u64"), y: int("u32") }) as Schema;
rejectsBytes("borsh-rs", "missing bytes", structB, "0100");
rejectsBytes("borsh-rs", "invalid enum variant", () => enumOf(["X", "Y"]), "7b");
rejectsBytes("borsh-rs", "extra bytes", () => S.tuple([S.uint8Array]) as Schema, "010000002020");
for (let byte = 2; byte <= 255; byte++) {
  rejectsBytes("borsh-rs", `invalid bool ${byte}`, () => S.boolean as Schema, byte.toString(16).padStart(2, "0"));
  rejectsBytes("borsh-rs", `invalid Option ${byte}`, () => S.optional(int("u8")) as Schema, `${byte.toString(16).padStart(2, "0")}20`);
  rejectsBytes("borsh-rs", `invalid Result ${byte}`, () => result(big("u64"), S.string as Schema), `${byte.toString(16).padStart(2, "0")}00`);
}
rejectsBytes("borsh-rs", "invalid length", () => S.array(big("u64")) as Schema, "ffffffff");
rejectsBytes("borsh-rs", "invalid length string", () => S.string as Schema, "ffffffff");
rejectsBytes("borsh-rs", "non-UTF-8 string", () => S.string as Schema, "01000000c0");
rejectsBytes("borsh-rs", "NaN f32", () => int("f32"), "0000c07f");
rejectsBytes("borsh-rs", "evil Vec<[u8; 32]>", () => S.array(fixed(S.uint8Array as Schema, 32)) as Schema, "ffffffff2020");
rejectsBytes("borsh-rs", "evil string", () => S.string as Schema, "ffffffff2020");

// borsh-js: (de)serialize.test.js and structures.js.
for (const [name, type, value, bytes] of [
  ["u8", "u8", 100, [100]],
  ["u16", "u16", 258, [2, 1]],
  ["u32", "u32", 102, [102, 0, 0, 0]],
  ["u64", "u64", 103n, [103, 0, 0, 0, 0, 0, 0, 0]],
  ["u128", "u128", 104n, [104, ...Array(15).fill(0)]],
  ["i8", "i8", -100, [156]],
  ["i16", "i16", -258, [254, 254]],
  ["i32", "i32", -102, [154, 255, 255, 255]],
  ["i64", "i64", -103n, [153, ...Array(7).fill(255)]],
  ["i128", "i128", -104n, [152, ...Array(15).fill(255)]],
  ["f64 7.23", "f64", 7.23, [236, 81, 184, 30, 133, 235, 28, 64]],
  ["f32 1000", "f32", 10e2, [0, 0, 122, 68]],
  ["f64 1000", "f64", 10e2, [0, 0, 0, 0, 0, 64, 143, 64]],
] as const) {
  golden("borsh-js", name, () => (typeof value === "bigint" ? big(type) : int(type)), value, hexOf([...bytes]));
}
golden("borsh-js", "f32 7.23 (rounded)", () => int("f32"), Math.fround(7.23), hexOf([41, 92, 231, 64]));
golden("borsh-js", "bool true", () => S.boolean as Schema, true, "01");
for (const [value, bytes] of [
  ['h"i', [3, 0, 0, 0, 104, 34, 105]],
  ["Chévere", [8, 0, 0, 0, 67, 104, 195, 169, 118, 101, 114, 101]],
  ["!ǬЇЉي࠺👍ઠ൧࿄ሒᘻᏠᬅᡝ࠻", [43, 0, 0, 0, 33, 199, 172, 208, 135, 208, 137, 217, 138, 224, 160, 186, 240, 159, 145, 141, 224, 170, 160, 224, 181, 167, 224, 191, 132, 225, 136, 146, 225, 152, 187, 225, 143, 160, 225, 172, 133, 225, 161, 157, 224, 160, 187]],
  ["óñ@‡؏ث 漢࠶⭐🔒􀀀", [30, 0, 0, 0, 195, 179, 195, 177, 64, 226, 128, 161, 216, 143, 216, 171, 32, 230, 188, 162, 224, 160, 182, 226, 173, 144, 240, 159, 148, 146, 244, 128, 128, 128]],
  ["f © bar 𝌆 baz ☃ qux", [25, 0, 0, 0, 102, 32, 194, 169, 32, 98, 97, 114, 32, 240, 157, 140, 134, 32, 98, 97, 122, 32, 226, 152, 131, 32, 113, 117, 120]],
] as const) {
  golden("borsh-js", `string ${value}`, () => S.string as Schema, value, hexOf([...bytes]));
}
golden("borsh-js", "Vec<bool>", () => S.array(S.boolean) as Schema, [true, false], hexOf([2, 0, 0, 0, 1, 0]));
golden("borsh-js", "[bool; 2]", () => fixed(S.array(S.boolean) as Schema, 2), [true, false], hexOf([1, 0]));
golden("borsh-js", "Option<u8> None", () => S.nullable(int("u8")) as Schema, null, "00");
golden("borsh-js", "Option<u32> Some", () => S.nullable(int("u32")) as Schema, 1, hexOf([1, 1, 0, 0, 0]));
golden("borsh-js", "HashMap<String, u32>", () => S.record(int("u32")) as Schema, { testing: 1 }, hexOf([1, 0, 0, 0, 7, 0, 0, 0, 116, 101, 115, 116, 105, 110, 103, 1, 0, 0, 0]));
golden("borsh-js", "HashMap<String, u8>", () => S.record(int("u8")) as Schema, { a: 1, b: 2 }, hexOf([2, 0, 0, 0, 1, 0, 0, 0, 97, 1, 1, 0, 0, 0, 98, 2]));
golden("borsh-js", "HashSet<u8>", () => S.array(int("u8")) as Schema, [1, 2], hexOf([2, 0, 0, 0, 1, 2]));
const numbers = () =>
  S.schema({ u8: int("u8"), u16: int("u16"), u32: int("u32"), u64: big("u64"), u128: big("u128"), i8: int("i8"), i16: int("i16"), i32: int("i32"), i64: big("i64"), f32: int("f32"), f64: int("f64") }) as Schema;
const encodedNumbers = [1, 2, 0, 3, 0, 0, 0, 4, 0, 0, 0, 0, 0, 0, 0, 5, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 255, 254, 255, 253, 255, 255, 255, 252, 255, 255, 255, 255, 255, 255, 255, 0, 0, 192, 64, 102, 102, 102, 102, 102, 102, 28, 64];
const numbersValue = { u8: 1, u16: 2, u32: 3, u64: 4n, u128: 5n, i8: -1, i16: -2, i32: -3, i64: -4n, f32: 6.0, f64: 7.1 };
golden("borsh-js", "struct Numbers", numbers, numbersValue, hexOf(encodedNumbers));
golden(
  "borsh-js",
  "struct Options",
  () => S.schema({ u32: S.nullable(int("u32")), option: S.nullable(S.string), u8: S.nullable(int("u8")) }) as Schema,
  { u32: 2, option: null, u8: 1 },
  hexOf([1, 2, 0, 0, 0, 0, 1, 1]),
);
golden("borsh-js", "struct Nested", () => S.schema({ a: S.schema({ sa: S.schema({ n: int("u8") }) }), b: int("u16"), c: int("u32") }) as Schema, { a: { sa: { n: 1 } }, b: 2, c: 3 }, hexOf([1, 2, 0, 3, 0, 0, 0]));
const mixture = () =>
  S.schema({
    foo: int("u32"),
    bar: int("i32"),
    u64Val: big("u64"),
    i64Val: big("i64"),
    flag: S.boolean,
    baz: S.string,
    uint8array: fixed(S.uint8Array as Schema, 2),
    arr: S.array(S.array(S.string)),
    u32Arr: S.array(int("u32")),
    i32Arr: S.array(int("i32")),
    u128Val: big("u128"),
    uint8arrays: S.array(fixed(S.uint8Array as Schema, 2)),
    u64Arr: S.array(big("u64")),
  }) as Schema;
const mixtureValue = {
  foo: 321,
  bar: 123,
  u64Val: 4294967297n,
  i64Val: -64n,
  flag: true,
  baz: "testing",
  uint8array: new Uint8Array([240, 241]),
  arr: [["testing"], ["testing"]],
  u32Arr: [21, 11],
  i32Arr: [],
  u128Val: 128n,
  uint8arrays: [new Uint8Array([240, 241]), new Uint8Array([240, 241])],
  u64Arr: [10000000000n, 100000000000n],
};
const encodedMixture = [
  65, 1, 0, 0, 123, 0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 192, 255, 255, 255, 255, 255, 255, 255, 1, 7, 0, 0, 0, 116, 101, 115, 116, 105, 110, 103, 240, 241, 2, 0, 0, 0, 1, 0, 0, 0, 7, 0, 0, 0, 116, 101, 115, 116,
  105, 110, 103, 1, 0, 0, 0, 7, 0, 0, 0, 116, 101, 115, 116, 105, 110, 103, 2, 0, 0, 0, 21, 0, 0, 0, 11, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 2, 0, 0, 0, 240, 241, 240, 241,
  2, 0, 0, 0, 0, 228, 11, 84, 2, 0, 0, 0, 0, 232, 118, 72, 23, 0, 0, 0,
];
golden("borsh-js", "struct Mixture", mixture, mixtureValue, hexOf(encodedMixture));
golden(
  "borsh-js",
  "struct BigStruct",
  () => S.schema({ u64: big("u64"), u128: big("u128"), arr: fixed(S.array(int("u8")) as Schema, 254) }) as Schema,
  { u64: 18446744073709551615n, u128: 340282366920938463463374607431768211455n, arr: [...Array(254).keys()] },
  hexOf([...Array(24).fill(255), ...Array(254).keys()]),
);
golden("borsh-js", "enum Numbers", () => enumOf([S.schema({ kind: "numbers", numbers: numbers() }), S.schema({ kind: "mixture", mixture: mixture() })]), { kind: "numbers", numbers: numbersValue }, hexOf([0, ...encodedNumbers]));
golden("borsh-js", "enum Mixture", () => enumOf([S.schema({ kind: "numbers", numbers: numbers() }), S.schema({ kind: "mixture", mixture: mixture() })]), { kind: "mixture", mixture: mixtureValue }, hexOf([1, ...encodedMixture]));

// borsh-construct-py: TYPE_INPUT_EXPECTED.
const u128 = () => big("u128");
const pyEnum = () =>
  enumOf([
    S.schema({ kind: "Unit" }),
    S.schema({ kind: "TupleVariant", value: S.tuple([u128(), S.string, big("i64"), S.nullable(int("u16"))]) }),
    S.schema({ kind: "CStructVariant", u128_field: u128(), string_field: S.string, vec_field: S.array(int("u16")) }),
  ]);
for (const [name, schema, value, bytes] of [
  ["Bool true", () => S.boolean as Schema, true, [1]],
  ["Bool false", () => S.boolean as Schema, false, [0]],
  ["U8", () => int("u8"), 255, [255]],
  ["I8", () => int("i8"), -128, [128]],
  ["U16", () => int("u16"), 65535, [255, 255]],
  ["I16", () => int("i16"), -32768, [0, 128]],
  ["U32", () => int("u32"), 4294967295, [255, 255, 255, 255]],
  ["I32", () => int("i32"), -2147483648, [0, 0, 0, 128]],
  ["U64", () => big("u64"), 18446744073709551615n, Array(8).fill(255)],
  ["I64", () => big("i64"), -9223372036854775808n, [0, 0, 0, 0, 0, 0, 0, 128]],
  ["U128", u128, 340282366920938463463374607431768211455n, Array(16).fill(255)],
  ["I128", () => big("i128"), -170141183460469231731687303715884105728n, [...Array(15).fill(0), 128]],
  ["F32", () => int("f32"), 0.5, [0, 0, 0, 63]],
  ["F64", () => int("f64"), -0.5, [0, 0, 0, 0, 0, 0, 224, 191]],
  ["I16[3]", () => fixed(S.array(int("i16")) as Schema, 3), [1, 2, 3], [1, 0, 2, 0, 3, 0]],
  ["Vec(I16)", () => S.array(int("i16")) as Schema, [1, 1], [2, 0, 0, 0, 1, 0, 1, 0]],
  [
    "TupleStruct",
    () => S.tuple([u128(), S.string, big("i64"), S.nullable(int("u16"))]) as Schema,
    [123n, "hello", 1400n, 13],
    [123, ...Array(15).fill(0), 5, 0, 0, 0, 104, 101, 108, 108, 111, 120, 5, 0, 0, 0, 0, 0, 0, 1, 13, 0],
  ],
  [
    "CStruct",
    () => S.schema({ u128_field: u128(), string_field: S.string, vec_field: S.array(int("u16")) }) as Schema,
    { u128_field: 1033n, string_field: "hello", vec_field: [1, 2, 3] },
    [9, 4, ...Array(14).fill(0), 5, 0, 0, 0, 104, 101, 108, 108, 111, 3, 0, 0, 0, 1, 0, 2, 0, 3, 0],
  ],
  ["Enum Unit", pyEnum, { kind: "Unit" }, [0]],
  [
    "Enum TupleVariant",
    pyEnum,
    { kind: "TupleVariant", value: [10n, "hello", 13n, 12] },
    [1, 10, ...Array(15).fill(0), 5, 0, 0, 0, 104, 101, 108, 108, 111, 13, 0, 0, 0, 0, 0, 0, 0, 1, 12, 0],
  ],
  [
    "Enum CStructVariant",
    pyEnum,
    { kind: "CStructVariant", u128_field: 15n, string_field: "hi", vec_field: [3, 2, 1] },
    [2, 15, ...Array(15).fill(0), 2, 0, 0, 0, 104, 105, 3, 0, 0, 0, 3, 0, 2, 0, 1, 0],
  ],
  [
    "HashMap(U8, Enum)",
    () => S.array(S.tuple([int("u8"), pyEnum()])) as Schema,
    [
      [1, { kind: "TupleVariant", value: [11n, "hello", 123n, null] }],
      [2, { kind: "Unit" }],
    ],
    [2, 0, 0, 0, 1, 1, 11, ...Array(15).fill(0), 5, 0, 0, 0, 104, 101, 108, 108, 111, 123, 0, 0, 0, 0, 0, 0, 0, 0, 2, 0],
  ],
  ["HashSet(U8)", () => S.array(int("u8")) as Schema, [1, 2, 3], [3, 0, 0, 0, 1, 2, 3]],
  ["Bytes", () => S.tuple([S.uint8Array]) as Schema, [new Uint8Array([1, 2, 3])], [3, 0, 0, 0, 1, 2, 3]],
  ["String", () => S.string as Schema, "🚀🚀🚀", [12, 0, 0, 0, 240, 159, 154, 128, 240, 159, 154, 128, 240, 159, 154, 128]],
] as const) {
  golden("borsh-construct-py", name, schema as () => Schema, value, hexOf([...(bytes as readonly number[])]));
}
rejectsValue("borsh-construct-py", "F32 NaN", () => S.union([S.number, S.schema(NaN)]).with(S.borshType, "f32") as Schema, NaN);
rejectsValue("borsh-construct-py", "F64 NaN", () => S.union([S.number, S.schema(NaN)]) as Schema, NaN);

export default vectors;

// What these suites test that a Sury schema can't spell, so nothing runs it.
export const unexpressed: Record<string, string> = {
  "zorsh Vec<Vec<()>> empty": "a list of zero-sized lists is refused as a type, where Rust refuses only a non-empty one",
  "zorsh BTreeMap<u16, String> unsorted, BTreeSet<i16> unsorted, BTreeSet<bool> duplicate": "a map or set with non-string keys is a sorted S.array, whose order a decode doesn't check",
  "borsh-rs NonZero*": "no schema refuses zero by its Borsh type; S.gt does it after the decode",
  "borsh-js map tests": "borsh-js writes maps in insertion order, which isn't canonical Borsh",
};
