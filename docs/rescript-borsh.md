[⬅ Back to the ReScript API reference](./rescript-usage.md)

# Borsh

`S.borsh` encodes and decodes [Borsh](https://borsh.io), the binary format of
NEAR and many Solana programs. The schema is the layout: a record is a struct,
its fields in the order you write them, a variant an enum, an option an
`Option`.

```rescript
type action = Transfer({to: string, amount: bigint}) | Noop

type tx = {
  nonce: int,
  key: Uint8Array.t,
  action: action,
  memo: option<string>,
}

let txSchema = S.object(s => {
  nonce: s.field("nonce", S.int->S.borshType(#u16)),
  key: s.field("key", S.uint8Array->S.borshLength(2)),
  action: s.field(
    "action",
    S.union([
      S.object(s => {
        s.tag("type", "transfer")
        Transfer({to: s.field("to", S.string), amount: s.field("amount", S.bigint->S.borshType(#u128))})
      }),
      S.object(s => {
        s.tag("type", "noop")
        Noop
      }),
    ]),
  ),
  memo: s.field("memo", S.option(S.string)),
})

let bytes =
  {nonce: 258, key: Uint8Array.fromArray([7, 8]), action: Transfer({to: "a", amount: 1n}), memo: None}
  ->S.convertOrThrow(~from=txSchema, ~to=S.borsh)
// [2, 1, 7, 8, 0, 1, 0, 0, 0, 97, 1, 0, ..., 0, 0]
bytes->S.convertOrThrow(~from=S.borsh, ~to=txSchema)
```

- `S.borshType` takes `#u8`, `#u16`, `#u32`, `#u64`, `#u128`, `#i8`, `#i16`,
  `#i32`, `#i64`, `#i128`, `#f32` or `#f64`. Without it `S.int` is `i32`,
  `S.float` is `f64` and `S.bigint` is `i64`.
- `S.borshLength` writes an array or `Uint8Array` as `[T; N]`, without its length.
- A variant's position in `S.union` is its index. Each case holding data needs a
  tag, which takes no bytes.
- `S.dict` is a `HashMap<String, T>`, written in ascending key order:

  ```rescript
  dict{"b": 1, "a": 2}->S.convertOrThrow(~from=S.dict(S.int->S.borshType(#u8)), ~to=S.borsh)
  // [2, 0, 0, 0, 1, 0, 0, 0, 97, 2, 1, 0, 0, 0, 98, 1]
  ```
- `Option<Option<T>>` is `S.option(S.nullAsOption(T))`. `S.option(S.option(T))`
  writes `Some(None)` as `[0]`, which reads back as `None`.
- `#u8` on a union of objects makes the number literal each holds its tag, as
  `#[borsh(use_discriminant = true)]` writes it.

The rest, from maps with other keys to the errors a decode reports, is the same
as in JavaScript: [Borsh](./js-borsh.md).
