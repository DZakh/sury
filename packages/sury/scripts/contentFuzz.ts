// Content-axis fuzzer (CONTENT_CODEC_SPEC.md).
//
//   pnpm --filter=sury fuzz:content
//   pnpm --filter=sury fuzz:content --show-known
//
// A reading - pack or unpack - is decided by a slot, a field position or a
// declared payload, written down when a link is made and mirrored by
// `reverse`. A spec pins one link. This crosses every source with every target
// and every slot - the async carriers and document fields included, so every
// operation runs in its promise form - and checks what holds whichever reading
// applies:
//
//   crash       nothing but a Sury rejection or a result comes out of building
//               a link, compiling it or running it.
//   ONE_WAY     a link that compiles one direction compiles the other.
//   REVERSE     `reverse(link)` decodes what the link encodes, and encodes
//               what it decodes - the forward reading and the mirrored one
//               agree, value for value, and compile or refuse together.
//   ROUND_TRIP  a value the link decodes encodes back to an input that
//               decodes to the same value, and a value of the target the link
//               encodes decodes back to itself. A `File` or `Blob` is compared
//               by its bytes: packing one loses its name, as documented.
//   UNSET       a value linked into `S.env` that is the unset var - an
//               `undefined`, or a `null` the env reads as one - reads as the
//               bare env reads `undefined`, whatever the env's target, and a
//               source's other values read without a crash.
//   MEMBER      a link into a union refuses when one of the union's members
//               refuses on its own: the union drops a member a value can't
//               reach, never one whose own link is refused.
//   SLOT        a link with two readings and no slot refuses and names both,
//               and each slot then builds; a link with one reading reads the
//               same with `"unpack"` as without it, since the slot declares
//               the source rather than picking a second reading.
//
// Each catalog lists the cases known not to hold, with the reason written by
// hand (see fuzzKit.ts). Exhaustive, so there is no seed.

import * as S from "../index.mjs";
import { catalog, compile, fault, same, show } from "./fuzzKit";

type Source = { schema: unknown; inputs: unknown[] };

const bytes = (text: string): Uint8Array => new TextEncoder().encode(text);
const doc = S.schema({ a: S.number });
const textless = S.number.with(S.to, S.schema("42.0"));

// One source per way a value relates to a document: plain text (the one that is
// both), a format or a literal (a value), a number (no text), bytes and their
// text forms (a representation of another kind), an entry (text that is a
// representation), and the document format itself, as text and as a value.
const SOURCES: Record<string, Source> = {
  string: { schema: S.string, inputs: ["hi", '{"a":1}', '"x"', "42", "", '{"f":"aGk="}'] },
  trimmed: { schema: S.string.with(S.trim), inputs: [' {"a":1} ', "hi"] },
  "optional-string": { schema: S.optional(S.string), inputs: ['{"a":1}', "hi", undefined] },
  email: { schema: S.email, inputs: ["a@b.co"] },
  literal: { schema: S.schema("x"), inputs: ["x"] },
  number: { schema: S.number, inputs: [42, 0] },
  bytes: {
    schema: S.uint8Array,
    inputs: [bytes('{"a":1}'), bytes("hi"), new Uint8Array([137, 80, 78, 71]), bytes('{"f":"aGk="}')],
  },
  base64: { schema: S.base64, inputs: ["aGk=", "eyJhIjoxfQ=="] },
  base64url: { schema: S.base64url, inputs: ["aGk", "eyJhIjoxfQ"] },
  env: { schema: S.env, inputs: ['{"a":1}', "42", undefined, ""] },
  file: { schema: S.file, inputs: [new File(['{"a":1}'], "a.json"), new File(["hi"], "b.txt")] },
  blob: { schema: S.blob, inputs: [new Blob(['{"f":"aGk="}']), new Blob(["hi"])] },
  "json-string": { schema: S.jsonString, inputs: ['{"a":1}', '"x"', "42"] },
  json: { schema: S.json, inputs: [{ a: 1 }, { a: 1, b: "x" }, "x", 42] },
  // A number held in a tuple, which meets a const inside a union's member
  // as the number does one on its own.
  "number-tuple": { schema: S.schema([S.number]), inputs: [[42], [1]] },
};

// Every shape a target can take on the axis: the document with and without a
// declared payload, behind a nullish arm, the document itself, plain types,
// bytes and their text form, and a union holding the document.
const TARGETS: Record<string, unknown> = {
  "json-string": S.jsonString,
  "json-string-doc": S.jsonString.with(S.to, doc),
  "json-string-string": S.jsonString.with(S.to, S.string),
  "optional-json-string": S.optional(S.jsonString),
  "optional-json-string-doc": S.optional(S.jsonString.with(S.to, doc)),
  json: S.json,
  string: S.string,
  email: S.email,
  number: S.number,
  literal: S.schema("42"),
  // Text no number is written as: a number source can't reach it, and the
  // number it reads as writes back as other text.
  "literal-noncanonical": S.schema("42.0"),
  // The same, held in a tuple as a union's members: one a number can't
  // reach, beside one it can.
  "tuple-literal-or-word": S.union([S.schema(["42"]), S.schema(["x"])]),
  // A member whose own link meets text no number is written as, beside one
  // every source reaches, bare and held in a tuple.
  "member-link-noncanonical": S.union([textless, S.string]),
  "tuple-member-link-noncanonical": S.union([S.schema([textless]), S.schema([S.number])]),
  bytes: S.uint8Array,
  base64: S.base64,
  doc,
  "json-string-or-number": S.union([S.jsonString, S.number]),
  file: S.file,
  // A field is a value in its document (rule 2): stored, not opened.
  "field-string": S.jsonString.with(S.to, S.schema({ f: S.string })),
  "field-bytes": S.jsonString.with(S.to, S.schema({ f: S.uint8Array })),
  "field-optional-json-string": S.jsonString.with(S.to, S.schema({ f: S.optional(S.jsonString) })),
  "shaped-doc-optional-field": S.schema({ a: S.number, b: S.optional(S.string) }).with(S.shape, (v: unknown) => ({ TAG: "W", _0: v })),
};

// Values a target holds, for the encode half of ROUND_TRIP: a const is the
// one value its target has, and a source must write it as text it reads back.
const TARGET_VALUES: Record<string, unknown[]> = {
  literal: ["42"],
  "literal-noncanonical": ["42.0"],
  "tuple-literal-or-word": [["42"]],
};

const SLOTS = ["", "unpack", "pack"] as const;

// The members of the union targets MEMBER holds to, those that refuse on their own.
const REFUSED_MEMBERS: Record<string, unknown[]> = {
  "member-link-noncanonical": [textless],
  "tuple-member-link-noncanonical": [S.schema([textless])],
};

const ONE_WAY: Record<string, string> = {
  "optional-string/json-string-or-number:pack":
    "the source's absent arm has nowhere to go in a target with none, so decode refuses while encode, which never writes one, compiles; without the slot both directions stop earlier, at the union question",
  "env/json":
    "`S.json` is the document, not a rendering of one, so an entry's text has no decoder into it; encode passes a JSON value that already is a string straight through as the entry",
  "env/string":
    "a bare string target must say what a blank entry means, with `S.nonEmpty`, `S.minLength(0)` or `S.optional`; an encode writes no blank entry, so it has no question to ask",
  "env/json-string-or-number":
    "an entry's text that the number arm reads is also JSON text, so decode is refused rather than guess which arm takes \"42\" (codec-env-jsonstring-or-number); encode writes each arm's own text, so it has no question to ask",
  "env/file":
    "a `File`'s own encoder writes its text into any text target, an entry included, while an entry reads no `File` back - the converter the search params share keeps files out, and there they are refused both ways",
  "blob/file":
    "a `File` widens to a `Blob` and not the other way, since not every blob is a file (`codec-file-blob`)",
  "json-string/optional-json-string":
    "encode meets an absent arm the JSON string has no form for, and the union compiler asks instead of guessing (CODEC_SPEC.md rule 2); decode never produces that arm",
  "json-string/optional-json-string-doc": "the same, with a declared payload",
  "json-string/json-string-or-number": "the same, for a number arm",
};
// What an env reads into. A text target has no place for the unset var, a
// coercion or a JSON string reads it itself, an absent arm takes it.
const ENV_TARGETS: Record<string, unknown> = {
  "non-empty": S.string.with(S.nonEmpty),
  "keep-blank": S.string.with(S.minLength, 0),
  literal: S.schema("1"),
  number: S.number,
  boolean: S.boolean,
  json: S.json,
  "json-string": S.jsonString,
  bytes: S.uint8Array,
  "nullable-string": S.nullable(S.string),
  "optional-string": S.optional(S.string),
  "optional-number": S.optional(S.number),
  "optional-bytes": S.optional(S.uint8Array),
};
// Sources that hand an env the unset var, and ones whose case converts to text
// before the target's checks read it.
const ENV_SOURCES: Record<string, Source> = {
  "optional-string": { schema: S.optional(S.string), inputs: [undefined, "1", ""] },
  undefined: { schema: S.schema(undefined), inputs: [undefined] },
  "optional-number": { schema: S.optional(S.number), inputs: [undefined, 1, 2] },
  "nullable-string": { schema: S.nullable(S.string), inputs: [null, "1"] },
  null: { schema: S.schema(null), inputs: [null] },
  "number-or-boolean": { schema: S.union([S.number, S.boolean]), inputs: [1, 2, true] },
};
const UNSET: Record<string, string> = {};
const MEMBER: Record<string, string> = {
  "literal/member-link-noncanonical":
    "a const source meets only the member that takes it, here the string one, so the number member is never compiled and has nothing to refuse",
};
const REVERSE: Record<string, string> = {};
const ROUND_TRIP: Record<string, string> = {};
const SLOT: Record<string, string> = {
  "optional-string/json-string:unpack":
    "`\"unpack\"` declares every value of the source to be text, and `undefined` is not - it would be stored as the JSON `null`; `\"pack\"` answers the question the unslotted link asks, and the reading placed on the text alone unpacks",
};

const known = catalog({
  ONE_WAY: { label: "links that compile one direction only", cases: ONE_WAY },
  REVERSE: { label: "links whose reverse reads differently", cases: REVERSE },
  ROUND_TRIP: { label: "values that do not survive decode, encode, decode", cases: ROUND_TRIP },
  SLOT: { label: "slots that do not do what they declare", cases: SLOT },
  UNSET: { label: "unset vars linked into an env that read unlike a bare env's", cases: UNSET },
  MEMBER: { label: "links into a union that keep a member refused on its own", cases: MEMBER },
});
const { findings } = known;

type Fn = (value: unknown) => Promise<unknown>;

// A `File` or `Blob` as its bytes, which is what the content axis carries.
const settle = async (value: unknown): Promise<unknown> =>
  value instanceof Blob ? new Uint8Array(await value.arrayBuffer()) : value;
const alike = async (a: unknown, b: unknown): Promise<boolean> => same(await settle(a), await settle(b));

// A run's outcome: a value, a Sury rejection, or a crash - which is recorded
// here and treated as a rejection by the caller, so one crash is one finding.
const run = async (
  id: string,
  what: string,
  fn: Fn,
  value: unknown,
): Promise<{ ok: true; value: unknown } | { ok: false; why: string }> => {
  try {
    return { ok: true, value: await fn(value) };
  } catch (error) {
    const { rejected, crash } = fault(error);
    if (crash) findings.push(`${id}: ${what} ${show(value)} crashed - ${crash}`);
    return { ok: false, why: rejected ?? crash! };
  }
};

let links = 0;
let unbuilt = 0;
let oneDirection = 0;
let values = 0;

// What each (source, target) link reads without a slot, for the SLOT property.
const unslotted = new Map<string, { decode?: Fn; ambiguous: boolean }>();

const main = async (): Promise<void> => {
  for (const [sourceName, source] of Object.entries(SOURCES)) {
    for (const [targetName, target] of Object.entries(TARGETS)) {
      for (const slot of SLOTS) {
        const half = slot ? `${targetName}:${slot}` : targetName;
        const id = `${sourceName}/${half}`;
        const pair = `${sourceName}/${targetName}`;

        const built = compile<unknown>(() =>
          slot
            ? (source.schema as S.Schema<unknown>).with(S.to, target as never, slot)
            : (source.schema as S.Schema<unknown>).with(S.to, target as never),
        );
        if (built.crash) findings.push(`${id}: building the link crashed - ${built.crash}`);
        const link = built.fn;
        const decode: { fn?: Fn; rejected?: string; crash?: string } = link ? compile(() => S.decodeAsPromiseOrReject(link as never) as unknown as Fn) : (built as { rejected?: string });
        const encode: { fn?: Fn; rejected?: string; crash?: string } = link ? compile(() => S.encodeAsPromiseOrReject(link as never) as unknown as Fn) : (built as { rejected?: string });
        for (const [direction, result] of [
          ["decode", decode],
          ["encode", encode],
        ] as const) {
          if (link && result.crash) findings.push(`${id}: ${direction} compile crashed - ${result.crash}`);
        }
        const why = decode.rejected ?? encode.rejected ?? "";
        // The question a slot answers. Sury asks others - which union member a
        // value is, what a blank env entry means - and a slot answers none of them.
        const ambiguous = why.includes("packed or unpacked");
        if (!slot) unslotted.set(pair, { decode: decode.fn, ambiguous });

        // SLOT, first half: two readings and no slot is a refusal naming both,
        // after which each slot is a link that builds and compiles.
        if (slot) {
          const bare = unslotted.get(pair)!;
          if (bare.ambiguous) {
            if (!decode.fn || !encode.fn) {
              known.miss("SLOT", sourceName, half, `${id}: the unslotted link asks for a reading, but this one refuses - ${why}`);
            } else {
              known.hold("SLOT", sourceName, half, id);
            }
          }
        } else if (ambiguous && !why.includes('Choose with S.to and "pack" or "unpack"')) {
          findings.push(`${id}: refuses as ambiguous without naming the two readings - ${why}`);
        }

        // MEMBER: a member refused on its own refuses the union too.
        for (const member of REFUSED_MEMBERS[targetName] ?? []) {
          const alone = compile(() => S.decodeAsPromiseOrReject(member as never) as unknown as Fn);
          if (!alone.rejected) findings.push(`${id}: a member REFUSED_MEMBERS lists compiles on its own`);
          else if (decode.fn || encode.fn) {
            known.miss("MEMBER", sourceName, half, `${id}: ${decode.fn ? "decode" : "encode"} compiles, though a member refuses on its own - ${alone.rejected}`);
          } else known.hold("MEMBER", sourceName, half, id);
        }

        if (!link) {
          unbuilt += 1;
          continue;
        }
        links += 1;

        if (!decode.fn !== !encode.fn) {
          known.miss(
            "ONE_WAY",
            sourceName,
            half,
            `${id}: ${decode.fn ? "decodes" : "encodes"} but refuses to ${decode.fn ? "encode" : "decode"} - ${why}`,
          );
        } else if (decode.fn) {
          known.hold("ONE_WAY", sourceName, half, id);
        }

        // REVERSE, compile half: the mirror agrees on which directions exist.
        const reversed = compile(() => S.reverse(link as never));
        const mirrorDecode = reversed.fn ? compile(() => S.decodeAsPromiseOrReject(reversed.fn as never) as unknown as Fn) : (reversed as { fn?: Fn; crash?: string });
        const mirrorEncode = reversed.fn ? compile(() => S.encodeAsPromiseOrReject(reversed.fn as never) as unknown as Fn) : (reversed as { fn?: Fn; crash?: string });
        if (reversed.crash || mirrorDecode.crash || mirrorEncode.crash) {
          findings.push(`${id}: reversing crashed - ${reversed.crash ?? mirrorDecode.crash ?? mirrorEncode.crash}`);
        }
        let mirrored = true;
        if (!encode.fn !== !mirrorDecode.fn || !decode.fn !== !mirrorEncode.fn) {
          mirrored = false;
          known.miss(
            "REVERSE",
            sourceName,
            half,
            `${id}: encode ${encode.fn ? "compiles" : "refuses"} but its reverse's decode ${mirrorDecode.fn ? "compiles" : "refuses"}; decode ${decode.fn ? "compiles" : "refuses"} but its reverse's encode ${mirrorEncode.fn ? "compiles" : "refuses"}`,
          );
        }

        if (!decode.fn) {
          oneDirection += 1;
          continue;
        }

        for (const input of source.inputs) {
          const printed = show(input);
          const read = await run(id, "decoding", decode.fn, input);
          if (!read.ok) continue;
          values += 1;

          // SLOT, second half: the slot declares the source, so a link with one
          // reading reads the same with it.
          if (slot === "unpack") {
            const bare = unslotted.get(pair)!;
            if (bare.decode) {
              const plain = await run(id, "decoding without the slot", bare.decode, input);
              if (plain.ok && !(await alike(plain.value, read.value))) {
                known.miss(
                  "SLOT",
                  sourceName,
                  half,
                  `${id} <- ${printed}: reads ${show(read.value)}, but ${show(plain.value)} without the slot`,
                  printed,
                );
              }
            }
          }

          if (mirrorEncode.fn) {
            const back = await run(id, "encoding through the reverse", mirrorEncode.fn, input);
            if (back.ok && !(await alike(back.value, read.value))) {
              mirrored = false;
              known.miss(
                "REVERSE",
                sourceName,
                half,
                `${id} <- ${printed}: decodes to ${show(read.value)}, its reverse encodes to ${show(back.value)}`,
                printed,
              );
            }
          }

          if (!encode.fn) continue;
          const written = await run(id, "encoding", encode.fn, read.value);
          if (!written.ok) {
            known.miss("ROUND_TRIP", sourceName, half, `${id} <- ${printed}: decodes to ${show(read.value)}, which encode refuses - ${written.why}`, printed);
            continue;
          }
          if (mirrorDecode.fn) {
            const mirror = await run(id, "decoding through the reverse", mirrorDecode.fn, read.value);
            if (mirror.ok && !(await alike(mirror.value, written.value))) {
              mirrored = false;
              known.miss(
                "REVERSE",
                sourceName,
                half,
                `${id} <- ${printed}: encodes ${show(read.value)} to ${show(written.value)}, its reverse decodes it to ${show(mirror.value)}`,
                printed,
              );
            }
          }
          const again = await run(id, "decoding what it encoded", decode.fn, written.value);
          if (!again.ok || !(await alike(again.value, read.value))) {
            known.miss(
              "ROUND_TRIP",
              sourceName,
              half,
              `${id} <- ${printed}: decodes to ${show(read.value)}, encodes to ${show(written.value)}, which ${again.ok ? `decodes to ${show(again.value)}` : `refuses - ${again.why}`}`,
              printed,
            );
          } else {
            known.hold("ROUND_TRIP", sourceName, half, `${id} <- ${printed}`, printed);
          }
        }
        for (const value of TARGET_VALUES[targetName] ?? []) {
          if (!encode.fn) break;
          const printed = show(value);
          const written = await run(id, "encoding", encode.fn, value);
          if (!written.ok) continue;
          const again = await run(id, "decoding what it encoded", decode.fn, written.value);
          if (!again.ok || !(await alike(again.value, value))) {
            known.miss(
              "ROUND_TRIP",
              sourceName,
              half,
              `${id} -> ${printed}: encodes to ${show(written.value)}, which ${again.ok ? `decodes to ${show(again.value)}` : `refuses - ${again.why}`}`,
              printed,
            );
          } else {
            known.hold("ROUND_TRIP", sourceName, half, `${id} -> ${printed}`, printed);
          }
        }
        if (mirrored) known.hold("REVERSE", sourceName, half, id);
      }
    }
  }

  let envLinks = 0;
  for (const [targetName, target] of Object.entries(ENV_TARGETS)) {
    const env = () => S.env.with(S.to, target as never);
    const bareBuilt = compile(() => S.parseOrThrow(env()) as unknown as Fn);
    const bare = bareBuilt.fn ? await run(`env/${targetName}`, "parsing", bareBuilt.fn, undefined) : undefined;
    for (const [sourceName, source] of Object.entries(ENV_SOURCES)) {
      const half = `env-${targetName}`;
      const id = `${sourceName}/${half}`;
      const built = compile(() => S.parseOrThrow((source.schema as S.Schema<unknown>).with(S.to, env() as never)) as unknown as Fn);
      if (built.crash) findings.push(`${id}: building the link crashed - ${built.crash}`);
      envLinks += 1;
      for (const input of source.inputs) {
        const read = built.fn ? await run(id, "parsing", built.fn, input) : undefined;
        if (input != null) continue;
        const printed = show(input);
        const answer = (outcome: typeof read): string =>
          outcome === undefined ? "refuses when built" : outcome.ok ? `reads ${show(outcome.value)}` : `rejects - ${outcome.why}`;
        // Where the bare env refuses to build, the link may build for the
        // source's other arms, and then has to reject the unset var.
        if (bare === undefined ? read === undefined || !read.ok : answer(read) === answer(bare)) {
          known.hold("UNSET", sourceName, half, `${id} <- ${printed}`, printed);
        } else {
          known.miss("UNSET", sourceName, half, `${id} <- ${printed}: ${answer(read)}, but the bare env ${answer(bare)}`, printed);
        }
      }
    }
  }

  known.finish(
    `${envLinks} env links, ${links} links built of ${Object.keys(SOURCES).length}x${Object.keys(TARGETS).length}x${SLOTS.length} (${unbuilt} refused when built, ${oneDirection} refusing to decode), ${values} values read`,
  );
};

void main();
