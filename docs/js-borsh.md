[⬅ Back to the JavaScript API reference](./js-usage.md)

# Borsh

## Table of contents

- [Types](#types)
- [Integers and floats](#integers-and-floats)
- [Enums](#enums)
- [Option](#option)
- [Maps and sets](#maps-and-sets)
- [Fixed-size arrays](#fixed-size-arrays)
- [Recursive types](#recursive-types)
- [Errors](#errors)

`S.borsh` encodes and decodes [Borsh](https://borsh.io), the binary format of
NEAR and many Solana programs. The schema is the layout: an object is a struct,
its fields in the order you write them. JavaScript lists an integer key such as
`"1"` before the others whatever order you write it in, so a struct with one
beside other fields that hold data is refused; use `S.tuple` for a positional
layout.

```ts
const Transfer = S.schema({
  nonce: S.bigint.with(S.borshType, "u64"),
  receiver: S.string,
  amount: S.bigint.with(S.borshType, "u128"),
  memo: S.optional(S.string),
});

const bytes = S.encodeOrThrow(Transfer, S.borsh)({ nonce: 1n, receiver: "bob", amount: 5n });
// Uint8Array [1, 0, 0, 0, 0, 0, 0, 0, 3, 0, 0, 0, 98, 111, 98, 5, 0, ..., 0, 0]
S.decodeOrThrow(S.borsh, Transfer)(bytes);
// { nonce: 1n, receiver: "bob", amount: 5n, memo: undefined }
```

To get a single schema that parses bytes from `unknown`, use
`S.borsh.with(S.to, Transfer)`. Encoded bytes are views into one shared buffer,
like a Node `Buffer`, so a result kept for long keeps that buffer, and
transferring one to a worker detaches the others. To get an `ArrayBuffer` of its
own, convert through `S.arrayBuffer`:

```ts
const own = S.encodeOrThrow(Transfer, S.borsh.with(S.to, S.arrayBuffer))({ nonce: 1n, receiver: "bob", amount: 5n });
worker.postMessage(own, [own]);
```

## Types

| Schema                             | Borsh type          |
| ---------------------------------- | ------------------- |
| `S.string`                         | `String`            |
| `S.boolean`                        | `bool`              |
| `S.int32`                          | `i32`               |
| `S.port`                           | `u16`               |
| `S.number`                         | `f64`               |
| `S.integer`, `S.bigint`            | `i64`               |
| `S.uint8Array`                     | `Vec<u8>`           |
| `S.array(T)`                       | `Vec<T>`            |
| `S.tuple([A, B])`                  | `(A, B)`            |
| `S.schema({ ... })`                | a struct            |
| `S.union([...])`                   | an enum             |
| `S.optional(T)`, `S.nullable(T)`   | `Option<T>`         |
| `S.record(T)`                      | `HashMap<String, T>` |
| a literal                          | `()`, no bytes      |

A field's refinements and conversions run as usual: `S.string.with(S.to,
S.number)` is a `String` on the wire and a number in your value.

## Integers and floats

Pick a width with `S.borshType`. A number holds up to `u64` and `i64`, and a
bigint any width:

```ts
const Stats = S.schema({
  level: S.int32.with(S.borshType, "u8"),
  delta: S.int32.with(S.borshType, "i16"),
  created: S.integer.with(S.borshType, "u64"),
  ratio: S.number.with(S.borshType, "f32"),
});

S.encodeOrThrow(Stats, S.borsh)({ level: 3, delta: -2, created: 1700000000000, ratio: 0.5 });
// Uint8Array [3, 254, 255, 0, 104, 229, 207, 139, 1, 0, 0, 0, 0, 0, 63]

S.encodeOrThrow(S.int32.with(S.borshType, "u8"), S.borsh)(300);
// throws: Expected u8, received 300
```

The types are `u8`, `u16`, `u32`, `u64`, `u128`, `i8`, `i16`, `i32`, `i64`,
`i128`, `f32` and `f64`. An `f32` rounds as `Math.fround` does: `0.1` reads
back as `0.10000000149011612`. A `u64` read into a number past
`Number.MAX_SAFE_INTEGER` fails; use `S.bigint` for those. Borsh has no NaN,
so neither side takes one.

## Enums

A union is an enum, and a member's position is its variant index. Give each
member holding data a literal that names it:

```ts
const Action = S.union([
  S.schema({ type: "transfer", amount: S.bigint.with(S.borshType, "u128") }),
  S.schema({ type: "stake", amount: S.bigint.with(S.borshType, "u128"), validator: S.string }),
  S.schema({ type: "noop" }),
]);

S.encodeOrThrow(Action, S.borsh)({ type: "noop" });
// Uint8Array [2]

S.encodeOrThrow(S.union(["low", "mid", "high"]), S.borsh)("high");
// Uint8Array [2]

S.encodeOrThrow(S.union([S.tuple(["circle", S.number]), S.tuple(["square", S.number])]), S.borsh)(["square", 2]);
// Uint8Array [1, 0, 0, 0, 0, 0, 0, 0, 64]
```

The literals take no bytes. Members nothing tells apart are refused:

```ts
S.encodeOrThrow(S.union([S.schema({ a: S.string }), S.schema({ b: S.string })]), S.borsh);
// throws: S.borsh can't encode { a: string; } | { b: string; }. Members 0 and 1 can't be
// told apart. Give each a literal, such as kind: "a", beside the value it holds
```

A union inside a union is one enum, so `S.union([S.union(["a", "b"]), S.number])`
has three variants. A nested Rust enum, such as `enum Outer { I(Inner), N(f64) }`,
is a tuple holding it:

```ts
S.encodeOrThrow(S.union([S.tuple(["i", S.union(["a", "b"])]), S.number]), S.borsh)(["i", "b"]);
// Uint8Array [0, 1]
```

An enum with explicit discriminants (`#[borsh(use_discriminant = true)]`) takes
`"u8"`, and each member's number literal is its tag:

```ts
S.encodeOrThrow(S.union([1, 5]).with(S.borshType, "u8"), S.borsh)(5);
// Uint8Array [5]

const Explicit = S.union([
  S.schema({ kind: 3 }),
  S.schema({ kind: 17, count: S.int32.with(S.borshType, "u16") }),
]).with(S.borshType, "u8");

S.encodeOrThrow(Explicit, S.borsh)({ kind: 17, count: 9 });
// Uint8Array [17, 9, 0]
```

Rust's `Result<T, E>` is an enum whose `Err` comes first:

```ts
S.union([
  S.schema({ type: "err", error: S.string }),
  S.schema({ type: "ok", value: S.int32 }),
]);
```

## Option

`S.optional` and `S.nullable` are `Option`. An `S.optional` of a union is an
`Option` of that enum:

```ts
S.encodeOrThrow(S.optional(S.string), S.borsh)(undefined);
// Uint8Array [0]
S.encodeOrThrow(S.nullable(S.string), S.borsh)("a");
// Uint8Array [1, 1, 0, 0, 0, 97]
```

`S.nullish(T)` is `Option<Option<T>>`, with `undefined` as the outer `None`:

```ts
S.encodeOrThrow(S.nullish(S.string), S.borsh)(undefined);
// Uint8Array [0]
S.encodeOrThrow(S.nullish(S.string), S.borsh)(null);
// Uint8Array [1, 0]
```

## Maps and sets

`S.record` is a `HashMap<String, T>`. Keys are written in ascending order, and a
decode refuses keys that aren't, duplicates included, so one value has one
encoding:

```ts
const Counts = S.record(S.int32.with(S.borshType, "u8"));

S.encodeOrThrow(Counts, S.borsh)({ b: 2, a: 1 });
// Uint8Array [2, 0, 0, 0, 1, 0, 0, 0, 97, 1, 1, 0, 0, 0, 98, 2]

S.decodeOrThrow(S.borsh, Counts)(new Uint8Array([2, 0, 0, 0, 1, 0, 0, 0, 98, 2, 1, 0, 0, 0, 97, 1]));
// throws: Keys were not serialized in ascending order
```

A map with other keys, or a set, has the bytes of a list of its entries in
ascending order. Keep the list sorted yourself:

```ts
// HashMap<u64, String>
S.array(S.tuple([S.bigint.with(S.borshType, "u64"), S.string]));
// HashSet<String>
S.array(S.string);
```

## Fixed-size arrays

`{ length }` writes an `S.array` or `S.uint8Array` as `[T; N]`, without the
length in front:

```ts
const Key = S.schema({
  key: S.uint8Array.with(S.borshType, { length: 4 }),
  rgb: S.array(S.int32.with(S.borshType, "u8")).with(S.borshType, { length: 3 }),
});

S.encodeOrThrow(Key, S.borsh)({ key: new Uint8Array([1, 2, 3, 4]), rgb: [255, 0, 0] });
// Uint8Array [1, 2, 3, 4, 255, 0, 0]
```

A `Uint8Array` on either side of `S.to` is the Borsh bytes themselves, so put a
top-level `Vec<u8>` in a struct or a tuple.

## Recursive types

```ts
const Tree = S.recursive("Tree", (self) => S.schema({ value: S.int32, children: S.array(self) }));

S.encodeOrThrow(Tree, S.borsh)({ value: 1, children: [{ value: 2, children: [] }] });
// Uint8Array [1, 0, 0, 0, 1, 0, 0, 0, 2, 0, 0, 0, 0, 0, 0, 0]
```

A message nesting deeper than 1000 levels fails to decode.

## Errors

A decode reads the whole input, and every value the way Rust's borsh does:

```ts
S.decodeOrThrow(S.borsh, Transfer)(bytes.slice(0, 10));
// throws: Failed at receiver: Unexpected length of input
S.decodeOrThrow(S.borsh, Transfer)(new Uint8Array([...bytes, 0]));
// throws: Not all bytes read
S.decodeOrThrow(S.borsh, S.schema({ on: S.boolean }))(new Uint8Array([2]));
// throws: Failed at on: Invalid bool representation: 2
```

A list of a type that takes no bytes has no Borsh form, since its length
couldn't be read back:

```ts
S.encodeOrThrow(S.array(S.literal(null)), S.borsh);
// throws: S.borsh can't encode null[]. Its items encode to no bytes, so its length can't be read back
```
