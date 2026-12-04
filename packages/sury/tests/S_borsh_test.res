open Vitest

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

test("borshType and borshLength pass through to the wire", t => {
  let value = {
    nonce: 258,
    key: Uint8Array.fromArray([7, 8]),
    action: Transfer({to: "a", amount: 1n}),
    memo: None,
  }
  let bytes = value->S.convertOrThrow(~from=txSchema, ~to=S.borsh)
  t->Assert.deepEqual(
    bytes,
    Uint8Array.fromArray([2, 1, 7, 8, 0, 1, 0, 0, 0, 97, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]),
  )
  t->Assert.deepEqual(bytes->S.convertOrThrow(~from=S.borsh, ~to=txSchema), value)
})

test("S.dict is a HashMap written in ascending key order", t => {
  let schema = S.dict(S.int->S.borshType(#u8))
  let bytes = dict{"b": 1, "a": 2}->S.convertOrThrow(~from=schema, ~to=S.borsh)
  t->Assert.deepEqual(bytes, Uint8Array.fromArray([2, 0, 0, 0, 1, 0, 0, 0, 97, 2, 1, 0, 0, 0, 98, 1]))
  t->Assert.deepEqual(bytes->S.convertOrThrow(~from=S.borsh, ~to=schema), dict{"a": 2, "b": 1})
})

test("Option<Option<T>> is S.option(S.nullAsOption(T))", t => {
  let schema = S.option(S.nullAsOption(S.string))
  let bytes = Some(None)->S.convertOrThrow(~from=schema, ~to=S.borsh)
  t->Assert.deepEqual(bytes, Uint8Array.fromArray([1, 0]))
  t->Assert.deepEqual(bytes->S.convertOrThrow(~from=S.borsh, ~to=schema), Some(None))
})
