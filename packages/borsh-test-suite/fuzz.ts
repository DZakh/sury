// Generated schemas and values, held to properties of the format and to
// borsh-js:
//
// - round trip: a value decodes back from its bytes, and parse agrees
// - canonical: bytes one edit away from a value's either fail with an S.Error
//   or decode to a value that encodes back to exactly them, so no two byte
//   strings read as the same value. Bytes a variant reads into another are
//   the one exception: they decode to what the shape with that variant made
//   plain reads them as, read into the other, and that shape writes the value
//   it read back as exactly them
// - foreign: a value of another shape is written only if a parse that checks
//   it first writes it too, and as the same bytes. An encode trusts its
//   input's type, and a conversion before the writer acts on that trust, so
//   this holds the writer's own checks: on schemas with no conversion
// - refused: a value with a refined string its refinement refuses is refused
//   by every encode, S.borsh at the root or in a field
// - nested: S.borsh in a field writes and reads what it does at the root
// - chained: a link past the bytes, S.uint8Array then S.base64, meets the
//   bytes themselves in both directions
// - never: bytes of a never variant, written by the shape with it made plain,
//   read back as the value they were written from, read into the variant it
//   reads into if any, and that value is never written back as them
// - apart: an enum written from its output, whose never variant reads into
//   another variant's output, is refused, whether into that variant's own
//   schema, one built alike or one no variant is. Where the refusal
//   advises linking the enum through the variants that write, that spelling
//   compiles and reads each value back as its bytes' reading, unless an enum
//   reading into a struct no variant is sits beside it, which still refuses
//   as it does alone. Both kinds are drawn on purpose every 20 schemas
// - borsh-js writes the same bytes, and reads them back as the same value,
//   for the shapes it spells (`js` in model.ts)

import { inspect, isDeepStrictEqual } from "node:util";
import * as borsh from "borsh";
import * as S from "sury";
import {
  bareBytes,
  converts,
  describe,
  mutations,
  js,
  type Random,
  type Shape,
  readBack,
  readsInto,
  readsNever,
  withoutNever,
  writesInto,
  writesOther,
  jsValue,
  legacyEnum,
  linkedEmptyItems,
  random,
  refuse,
  shape,
  sury,
  value,
} from "./model.ts";

const SCHEMAS = 400;
const VALUES = 12;

const hex = (bytes: Uint8Array): string => Buffer.from(bytes).toString("hex");

const refusal = (s: Shape): string | undefined => {
  try {
    S.encodeOrThrow(sury(s), S.borsh);
  } catch (error) {
    return String(error).replace(/^SuryError: /, "");
  }
};

const advised = (r: Random, s: Shape, fail: (what: string) => void): void => {
  let encode: (value: unknown) => Uint8Array, decode: (bytes: Uint8Array) => unknown;
  try {
    const schema = sury(s, true);
    encode = S.encodeOrThrow(schema, S.borsh) as (value: unknown) => Uint8Array;
    decode = S.decodeOrThrow(S.borsh, schema);
  } catch (error) {
    const message = String(error);
    // Refused by an enum the advice never named, which no link reaches: its
    // own refusal.
    if (writesOther(s).some((other) => {
      const own = refusal(other);
      return own !== undefined && message.endsWith(own);
    })) return;
    if (linkedEmptyItems(s) && message.includes("encode to no bytes")) return;
    fail(`linked as the refusal advises, compile threw ${message}`);
    return;
  }
  for (let k = 0; k < VALUES; k++) {
    const v = value(r, s, { drew: false, written: true });
    try {
      const bytes = encode(v);
      const back = decode(bytes);
      if (!isDeepStrictEqual(back, readBack(s, v))) fail(`linked as the refusal advises, ${inspect(v, { depth: 6 })} decoded as ${inspect(back, { depth: 6 })} from ${hex(bytes)}`);
    } catch (error) {
      fail(`linked as the refusal advises, ${inspect(v, { depth: 6 })} threw ${String(error)}`);
    }
  }
};

export const fuzz = (seed: number): number => {
  const r = random(seed);
  const failures: string[] = [];
  let checked = 0;
  let againstJs = 0;
  // The last shape drawn with an enum read into a struct no variant is, set
  // beside each the refusal advises linking: in one shape the two are rarely
  // drawn, and linked, the one the advice never named still refuses.
  let other: Shape | undefined;
  for (let n = 0; n < SCHEMAS && failures.length < 20; n++) {
    // Every 20 schemas each, one the refusal advises linking, and one beside
    // it the advice never names.
    let s = n % 20 === 0 ? legacyEnum(r, true) : n % 20 === 10 ? legacyEnum(r, false) : shape(r);
    if (bareBytes(s)) s = { t: "tuple", items: [s] };
    const name = describe(s);
    if (writesOther(s).length) other = s;
    let encode: (value: unknown) => Uint8Array,
      checkedEncode: (value: unknown) => Uint8Array,
      decode: (bytes: Uint8Array) => unknown,
      parse: (bytes: unknown) => unknown,
      nestedEncode: (value: unknown) => { a: Uint8Array },
      nestedDecode: (value: unknown) => unknown,
      chainedEncode: (value: unknown) => string,
      chainedDecode: (text: string) => unknown;
    try {
      const schema = sury(s);
      encode = S.encodeOrThrow(schema, S.borsh) as (
        value: unknown,
      ) => Uint8Array;
      checkedEncode = S.parseOrThrow(S.reverse(schema).with(S.to, S.borsh)) as (
        value: unknown,
      ) => Uint8Array;
      decode = S.decodeOrThrow(S.borsh, schema);
      parse = S.parseOrThrow(S.borsh.with(S.to, schema));
      const field = S.schema({ a: S.borsh.with(S.to, schema) });
      nestedEncode = S.encodeOrThrow(field) as (value: unknown) => { a: Uint8Array };
      nestedDecode = S.decodeOrThrow(field);
      chainedEncode = S.encodeOrThrow(schema, S.borsh.with(S.to, S.uint8Array).with(S.to, S.base64)) as (value: unknown) => string;
      chainedDecode = S.decodeOrThrow(S.base64.with(S.to, S.uint8Array).with(S.to, S.borsh), schema) as (text: string) => unknown;
    } catch (error) {
      if (!(writesInto(s) && String(error).includes("can't be told apart"))) failures.push(`${name}: compile threw ${String(error)}`);
      else if (String(error).includes("converts into member")) {
        advised(r, s, (what) => failures.push(`${name}: ${what}`));
        if (other) {
          const both: Shape = { t: "struct", fields: [["a", s], ["b", other]] };
          advised(r, both, (what) => failures.push(`${describe(both)}: ${what}`));
        }
      }
      continue;
    }
    if (writesInto(s)) {
      failures.push(`${name}: compiled, though a variant reads into another's output, which S.borsh can't tell apart`);
      continue;
    }
    const jsSchema = js(s) as borsh.Schema | undefined;
    const plain = readsNever(s) ? sury(withoutNever(s)) : undefined;
    const plainEncode = plain && (S.encodeOrThrow(plain, S.borsh) as (value: unknown) => Uint8Array);
    const plainDecode = plain && readsInto(s) ? S.decodeOrThrow(S.borsh, plain) : undefined;
    for (let k = 0; k < VALUES; k++) {
      if (plainEncode) {
        const drawn = { drew: false };
        const v = value(r, s, drawn);
        if (drawn.drew) {
          const fail = (what: string) => failures.push(`${name} with never ${inspect(v, { depth: 6 })}: ${what}`);
          try {
            const bytes = plainEncode(v);
            const back = decode(bytes);
            if (!isDeepStrictEqual(back, readBack(s, v))) fail(`decoded ${inspect(back, { depth: 6 })} from ${hex(bytes)}`);
            try {
              const again = encode(back);
              if (hex(again) === hex(bytes)) fail(`written back as ${hex(bytes)}`);
            } catch (error) {
              if (!(error instanceof S.Error)) fail(`writing it back threw ${String(error)}`);
            }
          } catch (error) {
            fail(`threw ${String(error)}`);
          }
        }
      }
      const v = value(r, s);
      const fail = (what: string) =>
        failures.push(`${name} with ${inspect(v, { depth: 6 })}: ${what}`);
      let bytes: Uint8Array;
      try {
        bytes = encode(v);
      } catch (error) {
        fail(`encode threw ${String(error)}`);
        continue;
      }
      checked++;
      try {
        const nested = nestedEncode({ a: v });
        if (hex(nested.a) !== hex(bytes)) fail(`S.borsh in a field wrote ${hex(nested.a)}, at the root ${hex(bytes)}`);
        if (!isDeepStrictEqual(nestedDecode({ a: bytes }), { a: v })) fail(`S.borsh in a field read ${hex(bytes)} differently`);
      } catch (error) {
        fail(`S.borsh in a field threw ${String(error)}`);
      }
      try {
        const text = chainedEncode(v);
        if (text !== Buffer.from(bytes).toString("base64")) fail(`through S.base64 wrote ${text}, the bytes are ${hex(bytes)}`);
        if (!isDeepStrictEqual(chainedDecode(text), v)) fail(`through S.base64 read ${text} differently`);
      } catch (error) {
        fail(`through S.base64 threw ${String(error)}`);
      }
      const bad = refuse(s, v);
      if (bad !== undefined) {
        for (const [where, write] of [["at the root", encode], ["in a field", (x: unknown) => nestedEncode({ a: x })]] as const) {
          try {
            write(bad);
            fail(`refused value ${inspect(bad, { depth: 6 })} written ${where}`);
          } catch (error) {
            if (!(error instanceof S.Error)) fail(`refused value threw ${String(error)} ${where}`);
          }
        }
      }
      try {
        const back = decode(bytes);
        if (!isDeepStrictEqual(back, v))
          fail(`decoded ${inspect(back, { depth: 6 })} from ${hex(bytes)}`);
        if (!isDeepStrictEqual(parse(bytes), back))
          fail(`parse disagrees with decode on ${hex(bytes)}`);
      } catch (error) {
        fail(`decode of ${hex(bytes)} threw ${String(error)}`);
      }
      for (const mutated of mutations(r, bytes)) {
        try {
          const read = decode(mutated);
          const again = encode(read);
          if (hex(again) !== hex(mutated)) {
            let into: unknown, plainRead: unknown;
            try {
              plainRead = plainDecode?.(mutated);
              into = readBack(s, plainRead);
              if (isDeepStrictEqual(into, plainRead)) into = undefined;
            } catch {}
            if (into === undefined) fail(`${hex(mutated)} decoded, but encodes back as ${hex(again)}`);
            else if (!isDeepStrictEqual(read, into)) fail(`${hex(mutated)} decoded as ${inspect(read, { depth: 6 })}, read into ${inspect(into, { depth: 6 })}`);
            else {
              let plainAgain: string;
              try {
                plainAgain = hex(plainEncode!(plainRead));
              } catch (error) {
                plainAgain = `a throw, ${String(error)}`;
              }
              if (plainAgain !== hex(mutated)) fail(`${hex(mutated)} read into ${inspect(into, { depth: 6 })}, but made plain it encodes back as ${plainAgain}`);
            }
          }
        } catch (error) {
          if (!(error instanceof S.Error))
            fail(`${hex(mutated)} threw ${String(error)}`);
        }
      }
      const foreign = value(r, shape(r));
      if (!converts(s, true)) {
        let expected: Uint8Array | undefined;
        try {
          expected = checkedEncode(foreign);
        } catch {}
        try {
          const written = encode(foreign);
          if (expected === undefined)
            fail(
              `foreign value ${inspect(foreign, { depth: 6 })} written as ${hex(written)}, which a checked parse refuses`,
            );
          else if (hex(written) !== hex(expected))
            fail(
              `foreign value ${inspect(foreign, { depth: 6 })} written as ${hex(written)}, a checked parse writes ${hex(expected)}`,
            );
        } catch (error) {
          if (expected !== undefined && !(error instanceof S.Error))
            fail(
              `foreign value ${inspect(foreign, { depth: 6 })} threw ${String(error)}`,
            );
        }
      }
      if (jsSchema !== undefined) {
        againstJs++;
        const expected = jsValue(s, v);
        try {
          const theirs = borsh.serialize(jsSchema, expected);
          if (hex(theirs) !== hex(bytes))
            fail(`borsh-js writes ${hex(theirs)}, Sury ${hex(bytes)}`);
          const read = borsh.deserialize(jsSchema, bytes);
          if (!isDeepStrictEqual(read, expected))
            fail(
              `borsh-js reads ${hex(bytes)} as ${inspect(read, { depth: 6 })}`,
            );
        } catch (error) {
          fail(`borsh-js threw ${String(error)}`);
        }
      }
    }
  }
  console.log(
    `seed ${seed}: ${SCHEMAS} schemas, ${checked} values (${againstJs} against borsh-js)`,
  );
  for (const failure of failures) console.log(`  ✗ ${failure}`);
  console.log(failures.length ? `${failures.length} failed` : "all passed");
  return failures.length ? 1 : 0;
};
