// The jsonText family. A JSON string is text another program parses, so what
// Sury writes into one has to be the document the value is.
//
//   valid  every JSON string an operation writes is a document: `JSON.parse`
//          takes it. Reported per composition, as `valid:<key>`.
//
//   closed every string stays inside its quotes: a document holds an `admin`
//          key only where the value did, which text built to close a string
//          early would add. Reported as `closed:<key>`.
//
//   thrown an operation that answers without the JSON string answers with
//          it too, or refuses with a Sury error. Reported as `thrown:<key>`.
//
//   value  that document holds the value it was written from: `v`, the same
//          operation's answer without the link to the JSON string. A string,
//          number, boolean or null is itself, an array and an object hold
//          theirs, and `undefined` is null or, as a field, left out (JSON
//          holds a required `void` as null). Held only where `v` is plain JSON
//          data and parse takes the value. Reported as `value:<key>`.
//
//   default an absent value under a value default, the wrap's or
//          `s.fieldOr`'s, parses to the default. Reported as `default:<key>`.
//
// The drawn schema goes in a wrap beside a member that writes a string it
// vouches for (a format, a date or URL written as text, a trimmed format, one
// read out of JSON text or through a custom codec): a
// union with or without S.string to take the text that member leaves, or that
// member alone under `S.optional`, `S.nullable`, `S.meta`, a refinement, a
// callback default whose text nobody checks, or a value default the schema has
// to output unchanged or refuse. Values are the drawn schema's
// samples, text built to close a JSON string early, and `undefined`. The wrap
// goes in a container that renders it piece by piece: a field, a field with a
// value default (`s.fieldOr`), a record value, a list item, a tuple item, fused or not (refined), into `S.jsonString` or
// `S.jsonStringWithSpace`.
//
// Parse is asked about every value. Decode, sync and async, trusts its input
// to be the Input type, and encode its input to be the Output type, so they
// are asked about what parse takes (encode about what parse makes of it) and,
// for `valid` and `closed` alone, about the text and `undefined` the wrap's type admits
// without the drawn schema, or any text beside a set of literals: a string is
// checked or escaped wherever it is written, whatever the type claims.

import { show } from "../unionFuzz/sample";
import { node, type Shape } from "../unionFuzz/shape";
import { type Ctx, type Family, reason } from "./context";

type Op = (value: unknown) => unknown;
type S = Record<string, any>;

// The member beside the drawn schema, whether its Input is a string, and
// whether text outside its type is asked about too: a set of literals is a
// string the type spells out, and one outside them still has to be checked or
// escaped where it is written.
const BESIDE: [string, (S: S) => unknown, boolean, boolean][] = [
  ["date.with(to,string)", (S) => S.date.with(S.to, S.string), false, false],
  ["url.with(to,string)", (S) => S.url.with(S.to, S.string), false, false],
  ["email.with(trim)", (S) => S.email.with(S.trim), true, false],
  ["uuid.with(trim)", (S) => S.uuid.with(S.trim), true, false],
  ["isoDateTime.with(trim)", (S) => S.isoDateTime.with(S.trim), true, false],
  ["email", (S) => S.email, true, false],
  ["uuid", (S) => S.uuid, true, false],
  ["isoDateTime", (S) => S.isoDateTime, true, false],
  ["ipv4", (S) => S.ipv4, true, false],
  ["httpUrl", (S) => S.httpUrl, true, false],
  ["jsonString.with(to,email.with(trim))", (S) => S.jsonString.with(S.to, S.email.with(S.trim)), true, false],
  [
    "string.with(to,email.with(trim),{decode,encode})",
    (S) => S.string.with(S.to, S.email.with(S.trim), { decode: (x: string) => x.replace(/!$/, ""), encode: (x: string) => `${x}!` }),
    true,
    false,
  ],
  // No encode leaves a value default nothing to be checked with.
  [
    "string.with(to,email,{decode,encode:never})",
    (S) => S.string.with(S.to, S.email, { decode: (x: string) => x, encode: "never" }),
    true,
    false,
  ],
  ['union(["a","b"])', (S) => S.union(["a", "b"]), false, true],
  ['literal("a")', (S) => S.literal("a"), false, true],
];

const TEXT = ['","admin":true,"z":"', ' "a"', '"', "a\\b", "\\", "\n", " x@y.io", "x@y.io"];
const CALLBACK = ['","admin":true,"z":"', 'a"b', undefined];
// A value default is held to the Output type, and has to be one the schema
// outputs unchanged: the text a trim or a URL would write otherwise. Text that
// needs escaping is a default only a plain string arm takes, which a format
// arm beside it must not write as its own.
const VALUE = ["x@y.io\n", " x@y.io", "x@y.io", "http://a/b c", "2020-01-01T00:00:00Z", "a", 'a"b', '","admin":true,"z":"'];

type Wrap = {
  name: (x: string, b: string, cb: string, value: string) => string;
  build: (S: S, x: unknown, b: unknown, cb: () => unknown, value: string) => unknown;
  shape: (x: Shape, b: Shape, cb: Shape, value: Shape) => Shape;
  // Whether text is a value of the wrap's Input type without the drawn
  // schema: it holds S.string, or the member beside takes a string.
  text: (bText: boolean) => boolean;
  // Whether `undefined` is.
  absent: boolean;
  // Whether the callback default writes the drawn member.
  defaulted?: true;
  // Whether the wrap has a value default.
  valued?: true;
};
const onText = (bText: boolean): boolean => bText;
const WRAPS: Wrap[] = [
  {
    name: (x, b) => `union([${x}, ${b}, string])`,
    build: (S, x, b) => S.union([x, b, S.string]),
    shape: (x, b) => node("union", x, b, node("string")),
    text: () => true,
    absent: false,
  },
  {
    name: (x, b) => `union([${x}, ${b}])`,
    build: (S, x, b) => S.union([x, b]),
    shape: (x, b) => node("union", x, b),
    text: onText,
    absent: false,
  },
  {
    name: (_, b) => `optional(${b})`,
    build: (S, _, b) => S.optional(b),
    shape: (_, b) => node("optional", b),
    text: onText,
    absent: true,
  },
  {
    name: (_, b) => `union([${b}, undefined])`,
    build: (S, _, b) => S.union([b, undefined]),
    shape: (_, b) => node("union", b, node("undefined")),
    text: onText,
    absent: true,
  },
  {
    name: (_, b) => `meta(optional(${b}))`,
    build: (S, _, b) => S.meta(S.optional(b), { description: "d" }),
    shape: (_, b) => node("meta", node("optional", b)),
    text: onText,
    absent: true,
  },
  {
    name: (_, b) => `optional(${b}).with(refine)`,
    build: (S, _, b) => S.optional(b).with(S.refine, () => true),
    shape: (_, b) => ({ name: "with", args: [node("optional", b)], raw: "refine" }),
    text: onText,
    absent: true,
  },
  {
    name: (_, b) => `nullable(${b})`,
    build: (S, _, b) => S.nullable(b),
    shape: (_, b) => node("nullable", b),
    text: onText,
    absent: false,
  },
  {
    name: (x, b) => `union([optional(${b}), ${x}])`,
    build: (S, x, b) => S.union([S.optional(b), x]),
    shape: (x, b) => node("union", node("optional", b), x),
    text: onText,
    absent: true,
  },
  {
    name: (_, b, cb) => `optional(${b}, ${cb})`,
    build: (S, _, b, cb) => S.optional(b, cb),
    shape: (_, b, cb) => node("optional", b, cb),
    text: onText,
    absent: true,
    defaulted: true,
  },
  {
    name: (x, b, cb) => `optional(union([${b}, ${x}]), ${cb})`,
    build: (S, x, b, cb) => S.optional(S.union([b, x]), cb),
    shape: (x, b, cb) => node("optional", node("union", b, x), cb),
    text: onText,
    absent: true,
    defaulted: true,
  },
  {
    name: (_, b, __, value) => `optional(${b}, ${value})`,
    build: (S, _, b, __, value) => S.optional(b, value),
    shape: (_, b, __, value) => node("optional", b, value),
    text: onText,
    absent: true,
    valued: true,
  },
  {
    name: (x, b, _, value) => `optional(union([${b}, ${x}]), ${value})`,
    build: (S, x, b, _, value) => S.optional(S.union([b, x]), value),
    shape: (x, b, _, value) => node("optional", node("union", b, x), value),
    text: onText,
    absent: true,
    valued: true,
  },
  {
    name: (x, b, _, value) => `optional(union([${b}, ${x}, string]), ${value})`,
    build: (S, x, b, _, value) => S.optional(S.union([b, x, S.string]), value),
    shape: (x, b, _, value) => node("optional", node("union", b, x, node("string")), value),
    text: () => true,
    absent: true,
    valued: true,
  },
];

type Key = "field" | "fieldOr" | "record" | "array" | "tuple";
const COMPOSITIONS: [Key, (S: S, u: unknown, fallback: string) => unknown, (v: unknown) => unknown][] = [
  ["field", (S, u) => S.schema({ f: u }), (v) => ({ f: v })],
  ["fieldOr", (S, u, fallback) => S.object((s: any) => ({ f: s.fieldOr("f", u, fallback) })), (v) => ({ f: v })],
  ["record", (S, u) => S.record(u), (v) => ({ k: v })],
  ["array", (S, u) => S.array(u), (v) => [v]],
  ["tuple", (S, u) => S.tuple([u]), (v) => [v]],
];
const TARGETS: [string, (S: S) => unknown][] = [
  ["jsonString", (S) => S.jsonString],
  ["jsonStringWithSpace", (S) => S.jsonStringWithSpace(2)],
];
const OPS = ["parseOrThrow", "parseAsResult", "decodeOrThrow", "decodeAsPromiseOrReject", "encodeOrThrow"] as const;

const plain = (value: unknown): boolean =>
  value === null ||
  value === undefined ||
  typeof value === "string" ||
  typeof value === "boolean" ||
  (typeof value === "number" && Number.isFinite(value)) ||
  (Array.isArray(value) && value.every(plain)) ||
  (typeof value === "object" &&
    Object.getPrototypeOf(value) === Object.prototype &&
    Object.values(value as object).every(plain));

const holds = (doc: unknown, value: unknown): boolean => {
  if (value === undefined) return doc === null;
  if (Array.isArray(value)) return Array.isArray(doc) && doc.length === value.length && value.every((item, at) => holds(doc[at], item));
  if (value !== null && typeof value === "object") {
    if (doc === null || typeof doc !== "object" || Array.isArray(doc)) return false;
    const fields = value as Record<string, unknown>;
    return (
      Object.keys(doc).every((key) => key in fields) &&
      Object.entries(fields).every(([key, field]) => (field === undefined && !(key in doc) ? true : holds((doc as Record<string, unknown>)[key], field)))
    );
  }
  return doc === value;
};

const keyed = (x: unknown): boolean =>
  typeof x === "object" && x !== null && (Object.hasOwn(x, "admin") || Object.values(x).some(keyed));

// `raw`: what it threw, when that is not a Sury error.
const answer = async (S: S, op: string, fn: Op, value: unknown): Promise<{ ok: boolean; value?: unknown; raw?: unknown }> => {
  try {
    const out = (await fn(value)) as any;
    return op === "parseAsResult" ? { ok: out.success, value: out.value } : { ok: true, value: out };
  } catch (error) {
    return error instanceof S.Error ? { ok: false } : { ok: false, raw: error };
  }
};

let turn = 0;

const checkTurn = async (ctx: Ctx, at: number): Promise<void> => {
  const { S, schema, inputs, report, count } = ctx;
  let rest = at;
  const pick = <T>(list: T[]): T => {
    const hit = list[rest % list.length]!;
    rest = Math.floor(rest / list.length);
    return hit;
  };
  const [key, contain, wrapValue] = pick(COMPOSITIONS);
  const wrap = pick(WRAPS);
  const [besideName, beside, besideText, outside] = pick(BESIDE);
  const refine = pick([false, true]);
  const [targetName, target] = pick(TARGETS);
  const callback = pick(CALLBACK);
  const fallback = pick(VALUE);
  const value: Shape = { name: "#value", args: [], raw: show(fallback) };
  const wrapped = wrap.name(ctx.id, besideName, `() => ${show(callback)}`, show(fallback));
  const id = `${key}(${key === "fieldOr" ? `${wrapped}, ${show(fallback)}` : wrapped})${refine ? ".with(refine)" : ""} -> ${targetName}`;
  const inner = wrap.shape(ctx.shape, node(besideName), { name: "#callback", args: [], raw: show(callback) }, value);
  const container: Shape = key === "fieldOr" ? node(key, inner, value) : node(key, inner);
  const shape: Shape = {
    name: "with",
    args: [refine ? { name: "with", args: [container], raw: "refine" } : container, node(targetName)],
    raw: "to",
  };
  let bare: any, linked: any, reversed: any, takes: Op;
  try {
    const held = contain(S, wrap.build(S, schema, beside(S), () => callback, fallback), fallback);
    bare = refine ? (held as any).with(S.refine, () => true) : held;
    linked = bare.with(S.to, target(S));
    reversed = (target(S) as any).with(S.to, bare);
    takes = S.parseOrThrow(bare);
  } catch (error) {
    if (!(error instanceof S.Error) && !reason(error).startsWith("[Sury] ")) report("compiles", `${id} threw - ${reason(error)}`, shape);
    return;
  }
  // A value default stands in for the absent value, as `s.fieldOr`'s always
  // does, unless the drawn schema reads that value as something of its own (an
  // inner default, a coder from unknown). One that only passes it through
  // (`S.unknown`) must not keep it from the default.
  if (key === "fieldOr" || wrap.valued) {
    let free = false;
    try {
      free = S.parseOrThrow(undefined, schema) === undefined;
    } catch (error) {
      free = error instanceof S.Error;
    }
    const absent = await answer(S, "parseOrThrow", takes, wrapValue(undefined));
    const expected = wrapValue(fallback);
    if ((key === "fieldOr" || free) && absent.ok && show(absent.value) !== show(expected)) {
      report(`default:${key}`, `${id} parsed ${show(wrapValue(undefined))} to ${show(absent.value)}, not ${show(expected)}`, shape);
    }
  }
  // [value, of the type without the drawn schema]
  const values: [unknown, boolean][] = [
    ...inputs.map(([value]): [unknown, boolean] => [value, false]),
    ...TEXT.map((value): [unknown, boolean] => [value, outside || wrap.text(besideText)]),
    [undefined, wrap.absent],
  ];
  for (const op of OPS) {
    let a: Op, b: Op | undefined;
    try {
      a = S[op](op === "encodeOrThrow" ? reversed : linked);
      b = op === "encodeOrThrow" ? undefined : S[op](bare);
    } catch (error) {
      if (!(error instanceof S.Error) && !reason(error).startsWith("[Sury] ")) report("compiles", `${id} ${op} threw - ${reason(error)}`, shape);
      continue;
    }
    // [value, held to the value as well as to being a document, whether the
    // wrap's default stands in for it]
    const asked: [unknown, boolean, boolean][] = [];
    for (const [raw, typed] of values) {
      const value = wrapValue(raw);
      if (op === "parseOrThrow" || op === "parseAsResult") {
        asked.push([value, true, raw === undefined]);
        continue;
      }
      const parsed = await answer(S, "parseOrThrow", takes, value);
      if (op !== "encodeOrThrow") {
        if (parsed.ok || typed) asked.push([value, parsed.ok, raw === undefined]);
      } else if (parsed.ok) asked.push([parsed.value, false, false]);
      // Every member beside writes text, so any text is an Output value.
      else if (typeof raw === "string") asked.push([value, false, false]);
    }
    for (const [value, held, absent] of asked) {
      const text = await answer(S, op, a, value);
      // Only where the same operation without the JSON string does not throw:
      // the drawn schema's own coders may throw what they like.
      if (text.raw !== undefined && !(b && (await answer(S, op, b, value)).raw !== undefined)) {
        report(`thrown:${key}`, `${id} ${op} threw ${reason(text.raw)} for ${show(value)}`, shape);
        break;
      }
      if (!text.ok || typeof text.value !== "string") continue;
      count("documents");
      let doc: unknown;
      try {
        doc = JSON.parse(text.value);
      } catch {
        report(`valid:${key}`, `${id} ${op} wrote ${show(text.value)} for ${show(value)}, which JSON.parse refuses`, shape);
        break;
      }
      if (keyed(doc) && !keyed(value)) {
        report(`closed:${key}`, `${id} ${op} wrote ${show(text.value)} for ${show(value)}, which adds a key`, shape);
        break;
      }
      // A callback's text outside a set of literals is the caller's type
      // error, which a literal answers with its own text: only `valid` and
      // `closed` hold where it stands in for the value.
      if (!held || !b || (outside && wrap.defaulted && absent)) continue;
      const v = await answer(S, op, b, value);
      if (!v.ok || !plain(v.value)) continue;
      if (!holds(doc, v.value)) {
        report(`value:${key}`, `${id} ${op} wrote ${show(text.value)} for ${show(value)}, which reads back as ${show(doc)}, not ${show(v.value)}`, shape);
        break;
      }
    }
  }
};

const check = (ctx: Ctx): Promise<void> => checkTurn(ctx, turn++);

export const jsonText: Family = { check };
