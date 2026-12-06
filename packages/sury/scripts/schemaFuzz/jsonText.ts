// The jsonText family. A JSON string is text another program parses, so what
// Sury writes into one has to be the document the value is.
//
//   valid  every JSON string a parse or decode writes is a document:
//          `JSON.parse` takes it. Reported per composition, as `valid:<key>`.
//
//   value  that document holds the value it was written from: `v`, the same
//          operation's answer without the link to the JSON string. A string,
//          number, boolean or null is itself, an array and an object hold
//          theirs, and `undefined` is null or, as a field, left out (JSON
//          holds a required `void` as null). Held only where `v` is plain JSON
//          data. Reported as `value:<key>`.
//
// The drawn schema sits in a union beside S.string, which takes any text the
// drawn one leaves, and beside a member that writes a string it vouches for
// without checking it again (a date or URL written as text, a trimmed
// format). Values are the drawn schema's samples and text built to close a
// JSON string early. The union goes in a container that renders it piece by
// piece: a field, a record value, a list item, a tuple item, fused or not
// (refined).

import { show } from "../unionFuzz/sample";
import { node, type Shape } from "../unionFuzz/shape";
import { type Ctx, type Family, reason } from "./context";

type Op = (value: unknown) => unknown;
type S = Record<string, any>;

const BESIDE: [string, (S: S) => unknown][] = [
  ["date.with(to,string)", (S) => S.date.with(S.to, S.string)],
  ["url.with(to,string)", (S) => S.url.with(S.to, S.string)],
  ["email.with(trim)", (S) => S.email.with(S.trim)],
  ["uuid.with(trim)", (S) => S.uuid.with(S.trim)],
  ["isoDateTime.with(trim)", (S) => S.isoDateTime.with(S.trim)],
];

const TEXT = ['","admin":true,"z":"', ' "a"', '"', "a\\b", "\\", "\n", " x@y.io", "x@y.io"];

type Key = "field" | "record" | "array" | "tuple";
const COMPOSITIONS: [Key, (S: S, u: unknown) => unknown, (v: unknown) => unknown][] = [
  ["field", (S, u) => S.schema({ f: u }), (v) => ({ f: v })],
  ["record", (S, u) => S.record(u), (v) => ({ k: v })],
  ["array", (S, u) => S.array(u), (v) => [v]],
  ["tuple", (S, u) => S.tuple([u]), (v) => [v]],
];
const OPS = ["parseOrThrow", "decodeOrThrow", "parseAsResult"] as const;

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

let turn = 0;

const checkTurn = (ctx: Ctx, at: number): void => {
  const { S, schema, inputs, report, count } = ctx;
  let rest = at;
  const pick = <T>(list: T[]): T => {
    const hit = list[rest % list.length]!;
    rest = Math.floor(rest / list.length);
    return hit;
  };
  const [key, contain, wrap] = pick(COMPOSITIONS);
  const [besideName, beside] = pick(BESIDE);
  const refine = pick([false, true]);
  const id = `${key}(union([${ctx.id}, ${besideName}, string]))${refine ? ".with(refine)" : ""} -> jsonString`;
  const union = node("union", ctx.shape, node(besideName), node("string"));
  const container: Shape = node(key, union);
  const shape: Shape = {
    name: "with",
    args: [refine ? { name: "with", args: [container], raw: "refine" } : container, node("jsonString")],
    raw: "to",
  };
  let bare: any, linked: any;
  try {
    const held = contain(S, S.union([schema, beside(S), S.string]));
    bare = refine ? (held as any).with(S.refine, () => true) : held;
    linked = bare.with(S.to, S.jsonString);
  } catch (error) {
    if (!(error instanceof S.Error) && !reason(error).startsWith("[Sury] ")) report("compiles", `${id} threw - ${reason(error)}`, shape);
    return;
  }
  const values = [...inputs.map(([value]) => value), ...TEXT].map(wrap);
  for (const op of OPS) {
    let a: Op, b: Op;
    try {
      a = S[op](linked);
      b = S[op](bare);
    } catch (error) {
      if (!(error instanceof S.Error) && !reason(error).startsWith("[Sury] ")) report("compiles", `${id} ${op} threw - ${reason(error)}`, shape);
      continue;
    }
    const answer = (fn: Op, value: unknown): { ok: boolean; value?: unknown } => {
      try {
        const out = fn(value) as any;
        return op === "parseAsResult" ? { ok: out.success, value: out.value } : { ok: true, value: out };
      } catch {
        return { ok: false };
      }
    };
    // Decode trusts its input to be the Input type, so it is asked only about
    // values parse takes.
    const takes = op === "decodeOrThrow" ? S.parseOrThrow(bare) : undefined;
    for (const value of values) {
      if (takes && !answer(takes, value).ok) continue;
      const text = answer(a, value);
      if (!text.ok || typeof text.value !== "string") continue;
      count("documents");
      let doc: unknown;
      try {
        doc = JSON.parse(text.value);
      } catch {
        report(`valid:${key}`, `${id} ${op} wrote ${show(text.value)} for ${show(value)}, which JSON.parse refuses`, shape);
        break;
      }
      const v = answer(b, value);
      if (!v.ok || !plain(v.value)) continue;
      if (!holds(doc, v.value)) {
        report(`value:${key}`, `${id} ${op} wrote ${show(text.value)} for ${show(value)}, which reads back as ${show(doc)}, not ${show(v.value)}`, shape);
        break;
      }
    }
  }
};

const check = (ctx: Ctx): void => {
  checkTurn(ctx, turn++);
};

export const jsonText: Family = { check };
