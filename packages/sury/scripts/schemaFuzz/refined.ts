// The refined family. A refinement on a union held in another reads what the
// held union produced, whichever of its members produced it: kept nested only
// to carry it, the union answers as its members held flat, each refined.
//
//   same   a union holding `schema.with(S.refine, keep)` answers as its copy
//          holding each of the schema's members refined with `keep`: where
//          both compile, parse, decode and encode give the same result or the
//          same rejection for every value. Reported per composition:
//          `same:bare` the union alone, `same:from` linked from it,
//          `same:into` linked into it, `same:list` the items of a refined
//          array linked on, each value in an array of one.
//
//   calls  the refinement the nested member runs reads only values the flat
//          copy's reads, no more times than there: never a value no member
//          took, nor what a member made of a value past the member. Reported
//          per composition: `calls:bare`, `calls:from`, `calls:into`,
//          `calls:list`. Under `list` a flat member that is not a union
//          itself also reads each item at most once: compared with each other,
//          two copies that both read it twice agree.
//
//   type   the refinement, in either copy, reads only what the drawn union's
//          Output side accepts: it is written for that type. Encoding trusts
//          the value it is handed to be of the whole union's Output type and
//          may let an arm read a peer's, so that value as handed is exempt.
//          Not a lossy schema, whose Output side also checks the value
//          encodes. Reported per composition: `type:bare`, `type:from`,
//          `type:into`, `type:list`. Under `list` a refinement on the array
//          holding the union is held to it too, item by item, against the
//          Output type of the union with the peer.
//
//   decode a value parse accepts decodes, in the flat copy, to what it parses
//          to. Not the other way: decode trusts a union's members, their
//          refinements included, so it may take a value parse refuses.
//          Reported per composition: `decode:bare`, `decode:from`,
//          `decode:into`, `decode:list`.
//
//   compiles   every build and compile either succeeds or is a Sury
//          refusal: anything else thrown is invalid generated code.
//
// Not held: the wording of a rejection both make, nor a refusal only one copy
// makes. A refined const is not the const the ambiguity rule lets through
// spelled exactly, so the flat copy is refused where the nested member, read
// as the members it holds, is not. A union `S.union` reshapes when it holds it
// flat, ending with other than its members and the peer, has no flat copy with
// the same members, so it is skipped.
//
// Each drawn union takes the next two turns of one rotation over the
// compositions, refinements, peers and other sides.

import { show, structural } from "../unionFuzz/sample";
import { node, type Shape, valueNode } from "../unionFuzz/shape";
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
  ["not an object", (value) => typeof value !== "object" || value === null],
];
const PEERS: [string, (S: S) => unknown, Shape][] = [
  ["boolean", (S) => S.boolean, node("boolean")],
  ["string", (S) => S.string, node("string")],
  ["number", (S) => S.number, node("number")],
  ["literal(2)", (S) => S.literal(2), node("literal", valueNode("2"))],
  ["uint8Array", (S) => S.uint8Array, node("uint8Array")],
  // Takes an object a member strips whole, so a member that built it anew
  // before its refinement refused it shows.
  ["record(unknown)", (S) => S.record(S.unknown), node("record", node("unknown"))],
];
// The third entry is the reading the link takes.
const TARGETS: [string, (S: S, held: any, peer: unknown) => any, string?][] = [
  ["string", (S) => S.string],
  ["number", (S) => S.number],
  ["boolean", (S) => S.boolean],
  // A copy of the drawn union: one sharing its members' list is the refined
  // member's own union, which it meets whole rather than member to member.
  // Described, the drawn union's description or one of its own: a target
  // holding a union nested only for its meta is read through it, a path a
  // bare copy never reaches.
  ["union", (S, held, peer) => S.union([peer, S.meta(S.union([...held.anyOf]), { description: held.description ?? "d" })])],
  ['literal("a")', (S) => S.literal("a")],
  ["jsonString", (S) => S.jsonString],
  ['jsonString "pack"', (S) => S.jsonString, "pack"],
  ['jsonString "unpack"', (S) => S.jsonString, "unpack"],
  ["uint8Array", (S) => S.uint8Array],
];
const PROBES = [undefined, null, true, false, 0, 1, 2, "", "a", "z", "true", "1", '"a"', "[]"];

// A plain object again with a key no drawn object declares, which a member
// strips and a record peer keeps. Parse only: decode and encode trust a value
// to be of their side's type, which says nothing about a key it doesn't name.
const widened = (value: unknown): unknown[] =>
  value !== null && typeof value === "object" && Object.getPrototypeOf(value) === Object.prototype
    ? [value, { ...value, zz: 1 }]
    : [value];

type Key = "bare" | "from" | "into" | "list";

const targetShape = (name: string, peer: Shape, held: Shape): Shape =>
  name === "union"
    ? node("union", peer, held)
    : name === 'literal("a")'
      ? node("literal", valueNode('"a"'))
      : node(name.split(" ")[0]!);

// The shape of the schema a composition builds around the drawn union, for
// a known bug's entry to be matched against. The target is `with(to)`'s
// second argument.
const composed = (key: Key, held: Shape, peer: Shape, target: Shape): Shape => {
  const union = node("union", { name: "with", args: [held], raw: "refine" }, peer);
  const to = (from: Shape, into: Shape): Shape => ({ name: "with", args: [from, into], raw: "to" });
  return key === "bare"
    ? union
    : key === "from"
      ? to(union, target)
      : key === "into"
        ? to(target, union)
        : to({ name: "with", args: [node("array", union)], raw: "refine" }, target);
};
// `held` is either the refined schema, or its members refined one by one.
const COMPOSITIONS: [
  string,
  (S: S, held: unknown[], peer: unknown, target: unknown, reading: string | undefined, list: (items: unknown[]) => boolean) => unknown,
  Key,
][] = [
  ["union([x, p])", (S, held, peer) => S.union([...held, peer]), "bare"],
  ["union([x, p]) -> t", (S, held, peer, target, reading) => S.union([...held, peer]).with(S.to, target, reading), "from"],
  ["t -> union([x, p])", (S, held, peer, target, reading) => (target as any).with(S.to, S.union([...held, peer]), reading), "into"],
  // A refined container linked on: one rendered straight into a JSON string
  // read its source unchecked.
  [
    "array(union([x, p])).with(refine) -> t",
    (S, held, peer, target, reading, list) => S.array(S.union([...held, peer])).with(S.refine, list).with(S.to, target, reading),
    "list",
  ],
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
  const [peerName, makePeer, peerShape] = pick(PEERS);
  const [targetName, other, reading] = pick(TARGETS);
  const peer = makePeer(S);
  const id = `${label.replace(/\b[xpt]\b/g, (name) =>
    name === "x" ? `${ctx.id}.with(refine)` : name === "p" ? peerName : targetName === "union" ? `union([${peerName}, ${ctx.id}])` : targetName,
  )} keeping ${keepName}`;
  const build = (make: () => unknown, what: string): Built => {
    try {
      return { ok: true, schema: make() };
    } catch (error) {
      // A reading the link can't take is refused with a `[Sury]` panic.
      if (!(error instanceof S.Error) && (error as { code?: unknown }).code === undefined && !reason(error).startsWith("[Sury] ")) {
        report("compiles", `${id} ${what} threw - ${reason(error)}`);
      }
      return { ok: false, why: reason(error) };
    }
  };
  const flattens = build(() => S.union([schema, peer]).anyOf.length === members.length + 1, "the peer");
  if (!flattens.ok || flattens.schema !== true) return;
  const target = other(S, schema, peer);
  const shape = composed(key, ctx.shape, peerShape, targetShape(targetName, peerShape, ctx.shape));

  // What each copy's refinement read, shown as it was handed, and the first
  // read of a value outside the union's Output type.
  let flatReads: string[] = [];
  let nestedReads: string[] = [];
  let offType: string | undefined;
  // The value an encode was handed, which an arm may read as it is.
  let handed: { value: unknown } | undefined;
  // Under `list`, what each flat member read, and the first read repeated.
  let byMember = new Set<string>();
  let twice: string | undefined;
  const reads =
    (into: () => string[], copy: string, member?: number) =>
    (value: unknown): boolean => {
      into().push(show(value));
      if (member !== undefined && twice === undefined) {
        const read = `${member} ${show(value)}`;
        if (byMember.has(read)) twice = `${show(value)} twice by flat member ${member}`;
        byMember.add(read);
      }
      if (
        !ctx.lossy &&
        offType === undefined &&
        !(handed && structural(value, handed.value)) &&
        ctx.isOutput(value) !== true
      )
        offType = `${show(value)} ${copy}`;
      return keep(value);
    };
  const itemOutput = key === "list" ? build(() => S.isOutput(S.union([schema, peer])), "isOutput item") : undefined;
  const list = (items: unknown[]): boolean => {
    if (
      itemOutput?.ok &&
      !ctx.lossy &&
      offType === undefined &&
      items.some((item) => !(handed && structural(item, handed.value)) && (itemOutput.schema as Op)(item) !== true)
    )
      offType = `${show(items)} as an array`;
    return true;
  };
  const flat = build(
    () =>
      compose(
        S,
        members.map((member, at) =>
          S.refine(member, reads(() => flatReads, "flat", key === "list" && !(member as { anyOf?: unknown }).anyOf ? at : undefined)),
        ),
        peer,
        target,
        reading,
        list,
      ),
    "flat",
  );
  const nested = build(
    () => compose(S, [S.refine(schema, reads(() => nestedReads, "nested"))], peer, target, reading, list),
    "nested",
  );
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
    const pool = op === "parseOrThrow" ? values.flatMap(widened) : values;
    // Under `list` a value goes in as an array of one: as the target's Output
    // it holds, for an encode, which reads the target's side.
    const written = key === "list" && op === "encodeOrThrow" ? build(() => S.parseOrThrow(flat.schema), "parseOrThrow flat") : undefined;
    const cases: [unknown, unknown][] =
      key !== "list"
        ? pool.map((value) => [value, value])
        : pool.flatMap((item): [unknown, unknown][] => {
            if (!written) return [[[item], item]];
            const text = written.ok ? settle(written.schema as Op, [item]) : undefined;
            return text?.ok ? [[text.value, item]] : [];
          });
    for (const [value, item] of cases) {
      if (!takes(value)) continue;
      count("results");
      offType = undefined;
      twice = undefined;
      handed = op === "encodeOrThrow" ? { value: item } : undefined;
      flatReads = [];
      byMember = new Set();
      const x = settle(a.schema as Op, value);
      nestedReads = [];
      const y = settle(b.schema as Op, value);
      if (!agree(x, y)) {
        report(`same:${key}`, `${id} ${op} read ${show(value)} as ${x.show} flat, as ${y.show} nested`, shape);
        break;
      }
      if (offType !== undefined) {
        report(`type:${key}`, `${id} ${op} on ${show(value)} refined ${offType}, outside the union's Output type`, shape);
        break;
      }
      if (twice !== undefined) {
        report(`calls:${key}`, `${id} ${op} on ${show(value)} read ${twice} (reads ${flatReads.join(", ")})`, shape);
        break;
      }
      const left = [...flatReads];
      const stray = nestedReads.find((read) => {
        const at = left.indexOf(read);
        if (at < 0) return true;
        left.splice(at, 1);
        return false;
      });
      if (stray !== undefined) {
        report(
          `calls:${key}`,
          `${id} ${op} on ${show(value)} refined ${stray} nested (reads ${nestedReads.join(", ")}), flat read ${flatReads.join(", ") || "nothing"}`,
          shape,
        );
        break;
      }
      if (op === "decodeOrThrow") {
        const parsed = settle(side!, value);
        if (!agree(parsed, x)) {
          report(`decode:${key}`, `${id} decoded ${show(value)} as ${x.show}, parsed it as ${parsed.show}`, shape);
          break;
        }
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
