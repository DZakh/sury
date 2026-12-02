open Vitest

// The ReScript binding's own surface: `borshType` takes the type names as
// polymorphic variants and `borshLength` adapts a number into `{length}`. The
// codec itself is covered by the specs and the borsh test suite.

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
