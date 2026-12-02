// Generated schemas and values, held to properties of the format and to
// borsh-js:
//
// - round trip: a value decodes back from its bytes, and parse agrees
// - canonical: bytes one edit away from a value's either fail with an S.Error
//   or decode to a value that encodes back to exactly them, so no two byte
//   strings read as the same value
// - borsh-js writes the same bytes, and reads them back as the same value,
//   for the shapes it spells (`js` in model.ts)

import { inspect, isDeepStrictEqual } from "node:util";
import * as borsh from "borsh";
import * as S from "sury";
import { describe, js, jsValue, random, shape, sury, value } from "./model.ts";

const SCHEMAS = 400;
const VALUES = 12;

const hex = (bytes: Uint8Array): string => Buffer.from(bytes).toString("hex");

// Bytes one edit from a valid encoding: truncated, extended, a byte changed.
const mutations = (r: ReturnType<typeof random>, bytes: Uint8Array): Uint8Array[] => {
  const out: Uint8Array[] = [bytes.slice(0, Math.max(0, bytes.length - 1)), new Uint8Array([...bytes, r.int(256)])];
  for (let i = 0; i < 6 && bytes.length; i++) {
    const copy = bytes.slice();
    const at = r.int(copy.length);
    copy[at] = r.pick([0, 1, 2, 255, 128, copy[at]! ^ (1 << r.int(8))]);
    out.push(copy);
  }
  return out;
};

export const fuzz = (seed: number): number => {
  const r = random(seed);
  const failures: string[] = [];
  let checked = 0;
  let againstJs = 0;
  for (let n = 0; n < SCHEMAS && failures.length < 20; n++) {
    // A Uint8Array beside S.borsh is the bytes themselves, so a top-level
    // Vec<u8>, or an Option of one, sits in a tuple.
    let s = shape(r);
    if (s.t === "bytes" || (s.t === "option" && s.some.t === "bytes")) s = { t: "tuple", items: [s] };
    const name = describe(s);
    let encode: (value: unknown) => Uint8Array, decode: (bytes: Uint8Array) => unknown, parse: (bytes: unknown) => unknown;
    try {
      const schema = sury(s);
      encode = S.encodeOrThrow(schema, S.borsh) as (value: unknown) => Uint8Array;
      decode = S.decodeOrThrow(S.borsh, schema);
      parse = S.parseOrThrow(S.borsh.with(S.to, schema));
    } catch (error) {
      failures.push(`${name}: compile threw ${String(error)}`);
      continue;
    }
    const jsSchema = js(s) as borsh.Schema | undefined;
    for (let k = 0; k < VALUES; k++) {
      const v = value(r, s);
      const fail = (what: string) => failures.push(`${name} with ${inspect(v, { depth: 6 })}: ${what}`);
      let bytes: Uint8Array;
      try {
        bytes = encode(v);
      } catch (error) {
        fail(`encode threw ${String(error)}`);
        continue;
      }
      checked++;
      try {
        const back = decode(bytes);
        if (!isDeepStrictEqual(back, v)) fail(`decoded ${inspect(back, { depth: 6 })} from ${hex(bytes)}`);
        if (!isDeepStrictEqual(parse(bytes), back)) fail(`parse disagrees with decode on ${hex(bytes)}`);
      } catch (error) {
        fail(`decode of ${hex(bytes)} threw ${String(error)}`);
      }
      for (const mutated of mutations(r, bytes)) {
        try {
          const read = decode(mutated);
          const again = encode(read);
          if (hex(again) !== hex(mutated)) fail(`${hex(mutated)} decoded, but encodes back as ${hex(again)}`);
        } catch (error) {
          if (!(error instanceof S.Error)) fail(`${hex(mutated)} threw ${String(error)}`);
        }
      }
      if (jsSchema !== undefined) {
        againstJs++;
        const expected = jsValue(s, v);
        try {
          const theirs = borsh.serialize(jsSchema, expected);
          if (hex(theirs) !== hex(bytes)) fail(`borsh-js writes ${hex(theirs)}, Sury ${hex(bytes)}`);
          const read = borsh.deserialize(jsSchema, bytes);
          if (!isDeepStrictEqual(read, expected)) fail(`borsh-js reads ${hex(bytes)} as ${inspect(read, { depth: 6 })}`);
        } catch (error) {
          fail(`borsh-js threw ${String(error)}`);
        }
      }
    }
  }
  console.log(`seed ${seed}: ${SCHEMAS} schemas, ${checked} values (${againstJs} against borsh-js)`);
  for (const failure of failures) console.log(`  ✗ ${failure}`);
  console.log(failures.length ? `${failures.length} failed` : "all passed");
  return failures.length ? 1 : 0;
};
