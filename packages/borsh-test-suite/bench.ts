// One NEAR-shaped transaction, encoded and decoded by S.borsh and borsh-js:
// operations per second of each, best of five runs.

import * as borsh from "borsh";
import * as S from "sury";

const Action = S.union([
  S.schema({ type: "transfer", deposit: S.bigint.with(S.borshType, "u128") }),
  S.schema({ type: "functionCall", methodName: S.string, args: S.uint8Array, gas: S.bigint.with(S.borshType, "u64"), deposit: S.bigint.with(S.borshType, "u128") }),
]);
const Transaction = S.schema({
  signerId: S.string,
  publicKey: S.uint8Array.with(S.borshType, { length: 32 }),
  nonce: S.bigint.with(S.borshType, "u64"),
  receiverId: S.string,
  blockHash: S.uint8Array.with(S.borshType, { length: 32 }),
  actions: S.array(Action),
});

const jsSchema: borsh.Schema = {
  struct: {
    signerId: "string",
    publicKey: { array: { type: "u8", len: 32 } },
    nonce: "u64",
    receiverId: "string",
    blockHash: { array: { type: "u8", len: 32 } },
    actions: {
      array: {
        type: {
          enum: [
            { struct: { transfer: { struct: { deposit: "u128" } } } },
            { struct: { functionCall: { struct: { methodName: "string", args: { array: { type: "u8" } }, gas: "u64", deposit: "u128" } } } },
          ],
        },
      },
    },
  },
};

const value = {
  signerId: "alice.near",
  publicKey: new Uint8Array(32).fill(7),
  nonce: 42n,
  receiverId: "contract.near",
  blockHash: new Uint8Array(32).fill(9),
  actions: [
    { type: "transfer", deposit: 10n ** 24n },
    { type: "functionCall", methodName: "ft_transfer", args: new TextEncoder().encode('{"receiver_id":"bob.near","amount":"1"}'), gas: 30000000000000n, deposit: 1n },
  ],
} as const;
const jsValue = {
  ...value,
  publicKey: [...value.publicKey],
  blockHash: [...value.blockHash],
  actions: [{ transfer: { deposit: 10n ** 24n } }, { functionCall: { ...value.actions[1], args: [...value.actions[1].args] } }],
};

const measure = (run: () => unknown): number => {
  let best = 0;
  for (let round = 0; round < 5; round++) {
    const start = performance.now();
    let count = 0;
    while (performance.now() - start < 300) {
      for (let i = 0; i < 200; i++) run();
      count += 200;
    }
    best = Math.max(best, count / ((performance.now() - start) / 1000));
  }
  return best;
};

export const bench = (): number => {
  const encode = S.encodeOrThrow(Transaction, S.borsh);
  const decode = S.decodeOrThrow(S.borsh, Transaction);
  const bytes = encode(value as never);
  if (Buffer.compare(bytes, borsh.serialize(jsSchema, jsValue)) !== 0) throw new Error("S.borsh and borsh-js disagree on the benchmark value");
  const rows: [string, number, number][] = [
    ["encode", measure(() => encode(value as never)), measure(() => borsh.serialize(jsSchema, jsValue))],
    ["decode", measure(() => decode(bytes)), measure(() => borsh.deserialize(jsSchema, bytes))],
  ];
  for (const [op, ours, theirs] of rows) {
    console.log(`${op}: S.borsh ${Math.round(ours).toLocaleString("en")} ops/s, borsh-js ${Math.round(theirs).toLocaleString("en")} ops/s (${(ours / theirs).toFixed(1)}x)`);
  }
  return 0;
};
