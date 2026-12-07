// The alone family. A member a link refuses on its own, as a number meeting a
// string const no number is written as, is refused wherever a union holds it:
// whatever reaches the union, the member's own link is the member's
// (CODEC_SPEC.md). Only a conversion into the member from outside the union
// may drop it as a case.
//
//   refused   an operation that refuses the member alone refuses too, the
//             same direction, once the member sits in a union. Reported per
//             composition: `refused:content` the target of a JSON document,
//             `refused:handed` in a union a source union hands its members
//             to, `refused:field` under a field of a union's object arm,
//             `refused:linked` in a union carrying its own link, itself a
//             member of another, and `refused:member` in a union held flat.
//
//   compiles  every build and compile either succeeds or is a Sury refusal.
//
// The members are the drawn schema linked into a text no value of it may be
// written as, alone and beside a boolean in a union carrying the link, which
// in turn is linked on to `S.string`. Only a refusal for that text holds a
// member to this: a member refused for another reason may be one a union
// takes apart into members that each convert.

import { type Ctx, type Family, reason } from "./context";

type S = Record<string, any>;

const TEXTS = ["1.0", "NaN", "01", "x"];

const MEMBERS: [string, (S: S, x: unknown, text: string) => unknown][] = [
  ["x.with(to, t)", (S, x, text) => (x as any).with(S.to, S.schema(text))],
  ["union([x, boolean]).with(to, t)", (S, x, text) => S.union([x, S.boolean]).with(S.to, S.schema(text))],
  ["union([x, boolean]).with(to, t).with(to, string)", (S, x, text) => S.union([x, S.boolean]).with(S.to, S.schema(text)).with(S.to, S.string)],
];

type Key = "content" | "handed" | "field" | "linked" | "member";

const COMPOSITIONS: [string, (S: S, x: unknown, m: unknown) => unknown, Key][] = [
  ["json -> union([m, string])", (S, _, m) => S.json.with(S.to, S.union([m, S.string])), "content"],
  ["union([string, x]) -> union([string, m])", (S, x, m) => S.union([S.string, x]).with(S.to, S.union([S.string, m])), "handed"],
  ["{a: string} -> union([{a: m}, {a: string}])", (S, _, m) => S.schema({ a: S.string }).with(S.to, S.union([S.schema({ a: m }), S.schema({ a: S.string })])), "field"],
  ["json -> union([union([m, boolean]).with(to, string), number])", (S, _, m) => S.json.with(S.to, S.union([S.union([m, S.boolean]).with(S.to, S.string), S.number])), "linked"],
  ["json -> union([union([m, boolean]), string])", (S, _, m) => S.json.with(S.to, S.union([S.union([m, S.boolean]), S.string])), "member"],
];

const OPS = ["decodeOrThrow", "encodeOrThrow"] as const;

let turn = 0;

const check = (ctx: Ctx): void => {
  const { S, schema, report, count } = ctx;
  const text = TEXTS[turn % TEXTS.length]!;
  const [memberName, makeMember] = MEMBERS[Math.floor(turn / TEXTS.length) % MEMBERS.length]!;
  turn++;
  // A Sury refusal comes back as its reason, a build as `true`.
  const attempt = (make: () => unknown, what: string): true | string => {
    try {
      make();
      return true;
    } catch (error) {
      if (!(error instanceof S.Error) && (error as { code?: unknown }).code === undefined) {
        report("compiles", `${what} threw - ${reason(error)}`);
      }
      return reason(error);
    }
  };
  let member: unknown;
  const name = memberName.replace(/\bx\b/, ctx.id).replace(/\bt\b/, JSON.stringify(text));
  if (attempt(() => (member = makeMember(S, schema, text)), name) !== true) return;
  for (const op of OPS) {
    const alone = attempt(() => S[op](member), `${op} ${name}`);
    if (alone === true || !/ is written as /.test(alone)) continue;
    count("refused alone");
    for (const [label, compose, key] of COMPOSITIONS) {
      const id = label.replace(/\bx\b/, ctx.id).replace(/\bm\b/, name);
      let held: unknown;
      if (attempt(() => (held = compose(S, schema, member)), id) !== true) continue;
      if (attempt(() => S[op](held), `${op} ${id}`) === true) {
        report(`refused:${key}`, `${id} ${op} compiles, where the member alone is refused - ${alone}`);
      }
    }
  }
};

export const alone: Family = { check };
