// The refined family. A refinement on a union held in another reads what the
// held union produced, whichever of its members produced it: kept nested only
// to carry it, the union answers as its members held flat, each refined.
//
//   same   a union holding `schema.with(S.refine, keep)` answers as its copy
//          holding each of the schema's members refined with `keep`: where
//          both compile, parse, decode and encode give the same result or the
//          same rejection for every value. Reported per composition:
//          `same:bare` the union alone, `same:from` linked from it,
//          `same:into` linked into it.
//
//   compiles   every build and compile either succeeds or is a Sury
//          refusal: anything else thrown is invalid generated code.
//
// Not held: the wording of a rejection both make, nor a refusal only one copy
// makes. A refined const is not the const the ambiguity rule lets through
// spelled exactly, so the flat copy is refused where the nested member, read
// as the members it holds, is not; and the nested member meets its own copy
// on the other side of a link whole, where the flat members could pair two
// ways. A union `S.union` reshapes when it holds it flat, ending with other
// than its members and the peer, has no flat copy with the same members, so it
// is skipped.
//
// Each drawn union takes the next two turns of one rotation over the
// compositions, refinements, peers and other sides.

import { show, structural } from "../unionFuzz/sample";
import { type Ctx, type Family, reason } from "./context";

type Op = (value: unknown) => unknown;
type S = Record<string, any>;

// What the refinement keeps. Each refuses values the samplers and the probes
// reach, so a refinement that never ran shows.
const KEEPS: [string, (value: unknown) => boolean][] = [
  ["not a probe", (value) => !(value === "a" || value === 1 || value === true || value === "" || value === "1")],
  ["not text", (value) => typeof value !== "string"],
  ["not a number", (value) => typeof value !== "number"],
  ["not nullish", (value) => value !== null && value !== undefined],
];
const PEERS: [string, (S: S) => unknown][] = [
  ["boolean", (S) => S.boolean],
  ["string", (S) => S.string],
  ["number", (S) => S.number],
  ["literal(2)", (S) => S.literal(2)],
  ["uint8Array", (S) => S.uint8Array],
];
const TARGETS: [string, (S: S, held: unknown, peer: unknown) => any][] = [
  ["string", (S) => S.string],
  ["number", (S) => S.number],
  ["boolean", (S) => S.boolean],
  ["union", (S, held, peer) => S.union([peer, held])],
  ['literal("a")', (S) => S.literal("a")],
  ["jsonString", (S) => S.jsonString],
  ["uint8Array", (S) => S.uint8Array],
];
const PROBES = [undefined, null, true, false, 0, 1, 2, "", "a", "z", "true", "1", '"a"', "[]"];

type Key = "bare" | "from" | "into";
// `held` is either the refined schema, or its members refined one by one.
const COMPOSITIONS: [string, (S: S, held: unknown[], peer: unknown, target: unknown) => unknown, Key][] = [
  ["union([x, p])", (S, held, peer) => S.union([...held, peer]), "bare"],
  ["union([x, p]) -> t", (S, held, peer, target) => S.union([...held, peer]).with(S.to, target), "from"],
  ["t -> union([x, p])", (S, held, peer, target) => (target as any).with(S.to, S.union([...held, peer])), "into"],
];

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

// A Blob or File built twice is two objects the walk can't equate.
const agree = (x: Settled, y: Settled): boolean => x.ok === y.ok && (!x.ok || structural(x.value, y.value) || x.show === y.show);

const checkTurn = (ctx: Ctx, at: number): void => {
  const { S, schema, inputs, outputs, report, count } = ctx;
  const members = (schema as { anyOf: unknown[] }).anyOf;
  let rest = at;
  const pick = <T>(list: T[]): T => {
    const hit = list[rest % list.length]!;
    rest = Math.floor(rest / list.length);
    return hit;
  };
  const [label, compose, key] = pick(COMPOSITIONS);
  const [keepName, keep] = pick(KEEPS);
  const [peerName, makePeer] = pick(PEERS);
  const [targetName, other] = pick(TARGETS);
  const peer = makePeer(S);
  const id = `${label.replace(/\b[xpt]\b/g, (name) =>
    name === "x" ? `${ctx.id}.with(refine)` : name === "p" ? peerName : targetName === "union" ? `union([${peerName}, ${ctx.id}])` : targetName,
  )} keeping ${keepName}`;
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
  const flattens = build(() => S.union([schema, peer]).anyOf.length === members.length + 1, "the peer");
  if (!flattens.ok || flattens.schema !== true) return;
  const target = other(S, schema, peer);

  const flat = build(() => compose(S, members.map((member) => S.refine(member, keep)), peer, target), "flat");
  const nested = build(() => compose(S, [S.refine(schema, keep)], peer, target), "nested");
  if (!flat.ok || !nested.ok) return;

  const values = [...inputs.map(([i]) => i), ...outputs.map(([o]) => o), ...PROBES];
  for (const op of ["parseOrThrow", "decodeOrThrow", "encodeOrThrow"] as const) {
    const a = build(() => S[op](flat.schema), `${op} flat`);
    const b = build(() => S[op](nested.schema), `${op} nested`);
    if (!a.ok || !b.ok) continue;
    // Decode trusts its input to be the Input type and encode the Output
    // type, so each is only asked about values of its own side.
    const guard =
      op === "decodeOrThrow"
        ? build(() => S.parseOrThrow(flat.schema), "parseOrThrow flat")
        : op === "encodeOrThrow"
          ? build(() => S.isOutput(flat.schema), "isOutput flat")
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
        report(`same:${key}`, `${id} ${op} read ${show(value)} as ${x.show} flat, as ${y.show} nested`);
        break;
      }
    }
  }
};

const check = (ctx: Ctx): void => {
  const { schema } = ctx as { schema: { type?: string; anyOf?: unknown[] } };
  if (schema.type !== "anyOf" || !schema.anyOf) return;
  checkTurn(ctx, turn++);
  checkTurn(ctx, turn++);
};

export const refined: Family = { check };
