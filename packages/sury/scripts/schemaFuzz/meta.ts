// The meta family. `S.meta` on a union changes what describes it, never what
// it reads: held in another union, it is kept apart only for its keys.
//
//   same   a union holding the schema answers as its copy holding
//          `S.meta(schema)`: parse, decode and encode give the same result or
//          the same rejection for every value, and an operation the
//          meta-free copy compiles is not refused once the union is
//          described, nor compiled where the meta-free copy is refused while
//          the drawn union sits on one side of the link only. Reported per
//          composition: `same:from` linked from the union, `same:into`
//          linked into it, `same:field` and `same:field-into` the same under
//          a field, `same:array-into` as a list's item. Where the described
//          copy answers as the meta-free union does outside the field or
//          list, `-as-bare` follows the composition: there the meta-free copy
//          is the one that departs.
//
//   compiles   every build and compile either succeeds or is a Sury
//          refusal: anything else thrown is invalid generated code.
//
// Not held: a refusal the meta-free copy makes and the described one does
// not, where the drawn union sits on both sides. A described member met by
// the same described member on the other side of a link passes through
// whole, where the flat members could pair two ways.
// Nor the wording of a refusal both make. And a union `S.union` reshapes
// when it holds it flat, ending with other than its members and the peer,
// has no meta-free copy with the same members, so it is skipped.
//
// Each drawn union takes the next two turns of one rotation over the
// compositions, peers and other sides, so a run reaches all of them without
// compiling every one per schema.

import { show, structural } from "../unionFuzz/sample";
import { type Ctx, type Family, reason } from "./context";

type Op = (value: unknown) => unknown;
type S = Record<string, any>;

// Beside the drawn union. A const of another kind than the literal sides
// keeps a const source from being spelled exactly, a union carrying its own
// `.to` is a nested member nothing flattens, and bytes put a payload arm
// beside one the drawn union may hold.
const PEERS: [string, (S: S) => unknown][] = [
  ["boolean", (S) => S.boolean],
  ["string", (S) => S.string],
  ["number", (S) => S.number],
  ["literal(2)", (S) => S.literal(2)],
  ["union([number, boolean]).with(to, string)", (S) => S.union([S.number, S.boolean]).with(S.to, S.string)],
  ["uint8Array", (S) => S.uint8Array],
];
// The other side of the link, as printed and built. `union` holds the peer
// and the drawn union again, so a described member meets its own copy.
const TARGETS: [string, (S: S, held: unknown, peer: unknown) => any][] = [
  ["string", (S) => S.string],
  ["number", (S) => S.number],
  ["boolean", (S) => S.boolean],
  ["union", (S, held, peer) => S.union([peer, held])],
  ['literal("a")', (S) => S.literal("a")],
  ["literal(1)", (S) => S.literal(1)],
  ["literal(true)", (S) => S.literal(true)],
  ["jsonString", (S) => S.jsonString],
  ["number.with(to, string)", (S) => S.number.with(S.to, S.string)],
];
const PROBES = [undefined, null, true, false, 0, 1, "", "a", "true", "1", '"a"', "[]"];

type Key = "from" | "into" | "field" | "field-into" | "array-into";
type Compose = (S: S, held: unknown, peer: unknown, target: (held: unknown) => any) => unknown;

// `held` is the schema itself, or `S.meta` of it: everything else is built
// the same around both. A composition under a container names the bare one
// it wraps.
const COMPOSITIONS: [string, Compose, Key, Key?][] = [
  ["union([x, p]) -> t", (S, held, peer, target) => S.union([held, peer]).with(S.to, target(held)), "from"],
  ["t -> union([x, p])", (S, held, peer, target) => target(held).with(S.to, S.union([held, peer])), "into"],
  ["{f: union([x, p])} -> {f: t}", (S, held, peer, target) => S.schema({ f: S.union([held, peer]) }).with(S.to, S.schema({ f: target(held) })), "field", "from"],
  ["{f: t} -> {f: union([x, p])}", (S, held, peer, target) => S.schema({ f: target(held) }).with(S.to, S.schema({ f: S.union([held, peer]) })), "field-into", "into"],
  ["array(t) -> array(union([x, p]))", (S, held, peer, target) => S.array(target(held)).with(S.to, S.array(S.union([held, peer]))), "array-into", "into"],
];
const bareOf = (key: Key): Compose => COMPOSITIONS.find(([, , own]) => own === key)![1];

let turn = 0;

type Built = { ok: true; schema: any } | { ok: false; why: string };

type Settled = { ok: boolean; value: unknown; show: string };

const settle = (op: Op, value: unknown): Settled => {
  try {
    const result = op(value);
    return { ok: true, value: result, show: show(result) };
  } catch (error) {
    return { ok: false, value: undefined, show: `a throw (${reason(error)})` };
  }
};

const U = undefined;

// A Blob or File built twice is two objects the walk can't equate.
const agree = (x: Settled, y: Settled): boolean => x.ok === y.ok && (!x.ok || structural(x.value, y.value) || x.show === y.show);

const checkTurn = (ctx: Ctx, at: number): void => {
  const { S, schema, inputs, outputs, report, count } = ctx;
  const members = (schema as { anyOf: unknown[] }).anyOf;
  const [label, compose, key, bare] = COMPOSITIONS[at % COMPOSITIONS.length]!;
  const [peerName, makePeer] = PEERS[Math.floor(at / COMPOSITIONS.length) % PEERS.length]!;
  const [targetName, other] = TARGETS[Math.floor(at / (COMPOSITIONS.length * PEERS.length)) % TARGETS.length]!;
  const peer = makePeer(S);
  const id = label.replace(/\b[xpt]\b/g, (name) =>
    name === "x" ? ctx.id : name === "p" ? peerName : targetName === "union" ? `union([${peerName}, ${ctx.id}])` : targetName,
  );
  // A Sury refusal is an answer; anything else thrown is the compiler's own.
  const build = (make: () => unknown, what: string): Built => {
    try {
      return { ok: true, schema: make() };
    } catch (error) {
      if (!(error instanceof S.Error) && (error as { code?: unknown }).code === undefined) {
        report("compiles", `${id} ${what} threw - ${reason(error)}`);
      }
      return { ok: false, why: reason(error) };
    }
  };
  const flat = build(() => S.union([schema, peer]).anyOf.length === members.length + 1, "the peer");
  if (!flat.ok || flat.schema !== true) return;
  const target = (held: unknown): unknown => other(S, held, peer);

  const free = build(() => compose(S, schema, peer, target), "meta-free");
  const described = build(() => compose(S, S.meta(schema, { description: "d" }), peer, target), "with S.meta");
  if (free.ok && !described.ok) {
    report(`same:${key}`, `${id} builds meta-free, but is refused with S.meta - ${described.why}`);
    return;
  }
  if (!free.ok || !described.ok) return;

  const wrap = (value: unknown): unknown => (key === "field" || key === "field-into" ? { f: value } : key === "array-into" ? [value] : value);
  const unwrap = (value: any): unknown => (key === "field" || key === "field-into" ? value.f : key === "array-into" ? value[0] : value);
  const values = [...inputs.map(([i]) => i), ...outputs.map(([o]) => o), ...PROBES].map(wrap);
  for (const op of ["parseOrThrow", "decodeOrThrow", "encodeOrThrow"] as const) {
    const a = build(() => S[op](free.schema), `${op} meta-free`);
    const b = build(() => S[op](described.schema), `${op} with S.meta`);
    // The meta-free union outside the field or list, to tell which copy
    // departs from it.
    const twin = bare ? build(() => S[op](bareOf(bare)(S, schema, peer, target)), `${op} bare`) : U;
    if (a.ok && !b.ok) {
      report(`same:${key}${twin && !twin.ok ? "-as-bare" : ""}`, `${id} ${op} compiles meta-free, but is refused with S.meta - ${b.why}`);
      continue;
    }
    // The other way only where the drawn union sits on one side of the link,
    // and the meta-free union outside a field or list refuses too.
    if (!a.ok && b.ok && targetName !== "union" && !twin?.ok) {
      report(`same:${key}`, `${id} ${op} is refused meta-free, but compiles with S.meta - ${a.why}`);
      continue;
    }
    if (!a.ok || !b.ok) continue;
    // Decode trusts its input to be the Input type and encode the Output
    // type, so each is only asked about values of its own side.
    const guard =
      op === "decodeOrThrow"
        ? build(() => S.parseOrThrow(free.schema), "parseOrThrow meta-free")
        : op === "encodeOrThrow"
          ? build(() => S.isOutput(free.schema), "isOutput meta-free")
          : undefined;
    if (guard && !guard.ok) continue;
    const side = guard?.schema as Op | undefined;
    const takes = (value: unknown): boolean =>
      !side || (op === "decodeOrThrow" ? settle(side, value).ok : settle(side, value).value === true);
    for (const value of values) {
      if (!takes(value)) continue;
      count("results");
      const x = settle(a.schema as Op, value);
      const y = settle(b.schema as Op, value);
      if (!agree(x, y)) {
        const alone = twin?.ok ? settle(twin.schema as Op, unwrap(value)) : U;
        const asBare = alone && agree(y, { ...alone, value: wrap(alone.value), show: show(wrap(alone.value)) });
        report(`same:${key}${asBare ? "-as-bare" : ""}`, `${id} ${op} read ${show(value)} as ${x.show} meta-free, as ${y.show} with S.meta`);
        break;
      }
    }
  }
};

// Two turns a drawn union, so a shape only some draws reach meets each
// composition twice as often.
const check = (ctx: Ctx): void => {
  const { schema } = ctx as { schema: { type?: string; anyOf?: unknown[] } };
  if (schema.type !== "anyOf" || !schema.anyOf) return;
  checkTurn(ctx, turn++);
  checkTurn(ctx, turn++);
};

export const meta: Family = { check };
