// The meta family. `S.meta` on a union changes what describes it, never what
// it reads: held in another union, it is kept apart only for its keys.
//
//   same   a union holding the schema answers as its copy holding
//          `S.meta(schema)`: parse, decode and encode give the same result or
//          the same rejection for every value, and an operation the
//          meta-free copy compiles is not refused once the union is
//          described. Reported per composition: `same:from` linked from the
//          union, `same:into` linked into it, `same:field` both under a field.
//
// Not held: a refusal the meta-free copy makes and the described one does
// not. A described member met by the same described member on the other side
// of a link passes through whole, where the flat members could pair two ways.
// Nor the wording of a refusal both make. And a union `S.union` reshapes
// when it holds it flat, ending with other than its members and the peer,
// has no meta-free copy with the same members, so it is skipped.
//
// Each drawn union meets one composition, in turn, so a run reaches all of
// them without compiling every one per schema.

import { show, structural } from "../unionFuzz/sample";
import { type Ctx, type Family, reason } from "./context";

type Op = (value: unknown) => unknown;
type S = Record<string, any>;

const PEERS = ["boolean", "string", "number"] as const;
const TARGETS = ["string", "number", "boolean", "union"] as const;
const PROBES = [undefined, null, true, false, 0, 1, "", "a", "true", "1"];

// `held` is the schema itself, or `S.meta` of it: everything else is built
// the same around both.
const COMPOSITIONS: [string, (S: S, held: unknown, peer: unknown, target: (held: unknown) => any) => unknown, "from" | "into" | "field"][] = [
  ["union([x, p]) -> t", (S, held, peer, target) => S.union([held, peer]).with(S.to, target(held)), "from"],
  ["t -> union([x, p])", (S, held, peer, target) => target(held).with(S.to, S.union([held, peer])), "into"],
  ["{f: union([x, p])} -> {f: t}", (S, held, peer, target) => S.schema({ f: S.union([held, peer]) }).with(S.to, S.schema({ f: target(held) })), "field"],
];

let turn = 0;

type Built = { ok: true; schema: unknown } | { ok: false; why: string };

const build = (make: () => unknown): Built => {
  try {
    return { ok: true, schema: make() };
  } catch (error) {
    return { ok: false, why: reason(error) };
  }
};

const settle = (op: Op, value: unknown) => {
  try {
    const result = op(value);
    return { ok: true, value: result, show: show(result) };
  } catch (error) {
    return { ok: false, value: undefined, show: `a throw (${reason(error)})` };
  }
};

const check = (ctx: Ctx): void => {
  const { S, schema, inputs, outputs, report, count } = ctx;
  const members = (schema as { anyOf?: unknown[] }).anyOf;
  if ((schema as { type?: string }).type !== "anyOf" || !members) return;
  const at = turn++;
  const [label, compose, key] = COMPOSITIONS[at % COMPOSITIONS.length]!;
  const peerName = PEERS[Math.floor(at / COMPOSITIONS.length) % PEERS.length]!;
  const targetName = TARGETS[Math.floor(at / (COMPOSITIONS.length * PEERS.length)) % TARGETS.length]!;
  const peer = S[peerName];
  const flat = build(() => S.union([schema, peer]).anyOf.length === members.length + 1);
  if (!flat.ok || flat.schema !== true) return;
  const target = (held: unknown): unknown => (targetName === "union" ? S.union([peer, held]) : S[targetName]);
  const id = label.replace(/\b[xpt]\b/g, (name) =>
    name === "x" ? ctx.id : name === "p" ? peerName : targetName === "union" ? `union([${peerName}, ${ctx.id}])` : targetName,
  );

  const free = build(() => compose(S, schema, peer, target));
  const described = build(() => compose(S, S.meta(schema, { description: "d" }), peer, target));
  if (free.ok && !described.ok) {
    report(`same:${key}`, `${id} builds meta-free, but is refused with S.meta - ${described.why}`);
    return;
  }
  if (!free.ok || !described.ok) return;

  const wrap = (value: unknown): unknown => (key === "field" ? { f: value } : value);
  const values = [...inputs.map(([i]) => i), ...outputs.map(([o]) => o), ...PROBES].map(wrap);
  for (const op of ["parseOrThrow", "decodeOrThrow", "encodeOrThrow"] as const) {
    const a = build(() => S[op](free.schema));
    const b = build(() => S[op](described.schema));
    if (a.ok && !b.ok) {
      report(`same:${key}`, `${id} ${op} compiles meta-free, but is refused with S.meta - ${b.why}`);
      continue;
    }
    if (!a.ok || !b.ok) continue;
    // Decode trusts its input to be the Input type and encode the Output
    // type, so each is only asked about values of its own side.
    const guard =
      op === "decodeOrThrow" ? build(() => S.parseOrThrow(free.schema)) : op === "encodeOrThrow" ? build(() => S.isOutput(free.schema)) : undefined;
    if (guard && !guard.ok) continue;
    const side = guard?.schema as Op | undefined;
    const takes = (value: unknown): boolean =>
      !side || (op === "decodeOrThrow" ? settle(side, value).ok : settle(side, value).value === true);
    for (const value of values) {
      if (!takes(value)) continue;
      count("results");
      const x = settle(a.schema as Op, value);
      const y = settle(b.schema as Op, value);
      // A Blob or File built twice is two objects the walk can't equate.
      if (x.ok !== y.ok || (x.ok && !structural(x.value, y.value) && x.show !== y.show)) {
        report(`same:${key}`, `${id} ${op} read ${show(value)} as ${x.show} meta-free, as ${y.show} with S.meta`);
        break;
      }
    }
  }
};

export const meta: Family = { check };
