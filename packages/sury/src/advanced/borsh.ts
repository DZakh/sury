// The schema is the layout: structs are their fields in order, nothing is
// tagged, so a reader and a writer are compiled per schema once and the
// operation calls them. A decode
// hands what the reader built to the rest of the operation typed as the wire
// shape (`plan`'s `wire`), so converting it to the schema emits only the
// checks and links the reader didn't do, or as unknown when a recursive
// definition it reaches has its own.

import {
  anyOfTag,
  arrayTag,
  bigintTag,
  booleanTag,
  compilePath,
  conversionSite,
  copySchema,
  instanceTag,
  initSchema,
  inputExpression,
  type Internal,
  isLiteral,
  nullTag,
  numberTag,
  objectTag,
  panic,
  type Path,
  pathConcat,
  refTag,
  setHas,
  stringify,
  stringTag,
  type SuryErrorRecord,
  tagFlags,
  U,
  undefinedTag,
  type Val,
  unknown,
} from "../base";
import {
  _var,
  B_conversionFail,
  B_embed,
  B_fail,
  B_invalidOperation,
  B_let,
  B_neverSlot,
  B_throw,
  B_next,
  B_refine,
  B_unsupportedDecode,
  B_varWithoutAllocation,
} from "../builder";
import { instanceDecoder, reverse } from "../parse";
import { bigint, float } from "../primitives";

export type BorshType =
  | "u8"
  | "u16"
  | "u32"
  | "u64"
  | "u128"
  | "i8"
  | "i16"
  | "i32"
  | "i64"
  | "i128"
  | "f32"
  | "f64"
  | { length: number };

const widths: Record<string, number> = { u8: 8, u16: 16, u32: 32, u64: 64, u128: 128, i8: -8, i16: -16, i32: -32, i64: -64, i128: -128 };

// @__NO_SIDE_EFFECTS__
export const borshType = (schema: Internal, type: BorshType): Internal => {
  const valid = type !== null && typeof type === "object" ? Number.isInteger(type.length) && type.length >= 0 && type.length <= 4294967295 : Object.hasOwn(widths, type) || type === "f32" || type === "f64";
  if (!valid) {
    return panic(`Invalid Borsh type ${stringify(type)}. Expected an integer or float type name, such as "u64", or { length } from 0 to 4294967295 for a fixed-size array`);
  }
  const why = misfit(schema, type);
  if (why !== U) panic(`S.borsh can't encode ${inputExpression(schema)}${why}`);
  const mut = copySchema(schema);
  mut.borshType = type;
  return mut;
};

const widthHint = ". A width goes on S.number, S.bigint or their literals";

// Why the type can't go on the schema, told by the schema alone; a union's
// members are checked when it is planned.
const misfit = (schema: Internal, type: BorshType): string | undefined => {
  const tag = schema.type;
  if (typeof type === "object") {
    return (tag === arrayTag && typeof schema.additionalItems === "object" && !schema.items!.length) || (tag === instanceTag && schema.class === Uint8Array) ? U : " as a fixed-size array. Use { length } with S.array or S.uint8Array";
  }
  if (tag === anyOfTag) {
    return schema.has![undefinedTag] || schema.has![nullTag] ? `. An Option's type goes on what it holds, such as S.optional(S.bigint.with(S.borshType, "u64"))` : U;
  }
  if (tag === objectTag || tag === arrayTag) {
    if (typeof schema.additionalItems === "object") return ` as ${type}. A width goes on what it holds, such as S.array(S.number.with(S.borshType, "u8"))`;
    if (type === "u8" && !isLiteral(schema)) return tagOf(schema) === U ? `. With "u8", it needs one number literal from 0 to 255 as its discriminant` : U;
  }
  if (tag !== numberTag && tag !== bigintTag) return ` as ${type}${widthHint}`;
  const float = type === "f32" || type === "f64";
  return tag === bigintTag ? (float ? ` as ${type}. Use S.number` : U) : !float && Math.abs(widths[type]!) > 64 ? ` as ${type}. Use S.bigint` : U;
};

// What the wire holds. `w` is an integer's bit width (negative signed), 32 or
// 64 for a float (`f`), `n` a fixed length.
type Node =
  | { k: 0; w: number; big: boolean; values?: unknown[]; name?: string } // integer, `values` the literals it can be
  | { k: 1; w: number; values?: unknown[]; name?: string } // float
  | { k: 2 } // bool
  | { k: 3 } // string
  | { k: 4; n?: number } // bytes
  | { k: 5; v: unknown } // unit: a literal, zero bytes
  | { k: 6; item: Node; n?: number; of?: Internal } // Vec<T> or [T; N], `of` the schema of a Vec
  | { k: 7; items: Node[] } // tuple
  | { k: 8; keys: string[]; fields: Node[]; of: Internal } // struct
  | { k: 9; value: Node } // HashMap<String, V>
  | { k: 10; some: Node; none: unknown; of: Internal } // Option<T>
  | { k: 11; members: Node[]; tests: MemberCondition[]; tags: number[] | undefined; name: string } // enum
  | { k: 12; ref: Internal }; // a recursive schema's definition

// `k`: the literal keys the test compares, which the member's writer needn't.
type MemberCondition = { t: (x: string) => string; k: string[] };

// A walk over nodes follows a recursive definition once, answering `again`
// when it is reached a second time. Walked once planning is done, so every
// definition has its whole plan.
const follow = (ref: Internal, seen: Set<Internal>, again: boolean, walk: (node: Node) => boolean): boolean =>
  seen.has(ref) ? again : (seen.add(ref), walk(plan(ref.definition!()!).node));

// A definition reached again adds no bytes beyond what the first visit
// counts.
const encodesToNothing = (node: Node, seen = new Set<Internal>()): boolean =>
  node.k === 5 ||
  ((node.k === 4 || node.k === 6) && node.n === 0) ||
  (node.k === 6 && node.n !== U && encodesToNothing(node.item, seen)) ||
  (node.k === 7 && node.items.every((item) => encodesToNothing(item, seen))) ||
  (node.k === 8 && node.fields.every((field) => encodesToNothing(field, seen))) ||
  (node.k === 12 && follow(node.ref, seen, true, (definition) => encodesToNothing(definition, seen)));

// JSON spells neither NaN, an infinity nor -0.
const literalSource = (value: unknown): string => (typeof value === "bigint" ? `${value}n` : value === U ? "void 0" : Object.is(value, -0) ? "-0" : typeof value === "number" && !Number.isFinite(value) ? String(value) : JSON.stringify(value));

const sameLiteral = (x: string, value: unknown): string => (Number.isNaN(value) ? `${x}!==${x}` : `${x}===${literalSource(value)}`);

// What reads back as an object: an array or bytes would write as one and read
// back as another.
const isObject = (x: string): string => `typeof ${x}==="object"&&${x}!==null&&!Array.isArray(${x})&&!(${x} instanceof Uint8Array)`;

type Plan = { node: Node; wire: Internal };
const plans = /* @__PURE__ */ new WeakMap<Internal, Plan>();

const plan = (schema: Internal): Plan => {
  let found = plans.get(schema);
  if (found === U) plans.set(schema, (found = planOf(schema)));
  return found;
};

// Whether nothing under the schema checks or converts, so a decode hands what
// it read on as it is. `plans` are those of its children `of`.
const untouched = (schema: Internal, plans: Plan[], of: Internal[]): boolean =>
  schema.refiner === U && schema.inputRefiner === U && schema.to === U && plans.every((child, idx) => child.wire === of[idx]);

const wired = (schema: Internal, plans: Plan[], of: Internal[], rebuild: (mut: Internal) => void): Internal => {
  if (untouched(schema, plans, of)) return schema;
  const mut = copySchema(schema);
  delete mut.refiner;
  delete mut.inputRefiner;
  delete mut.to;
  delete mut.parser;
  delete mut.serializer;
  rebuild(mut);
  return mut;
};

const leaf = (schema: Internal, node: Node): Plan => ({ node, wire: wired(schema, [], [], () => {}) });

// An integer whose wire type holds values the schema doesn't is handed on as a
// plain number, so the schema's own check runs: S.int32 as u32, a literal.
const holds = (schema: Internal, node: Node & { k: 0 | 1 }): boolean =>
  !isLiteral(schema) &&
  schema.type !== anyOfTag &&
  (node.k === 1 ? schema.format === U : schema.format === "int32" ? Math.abs(node.w) <= 16 || node.w === -32 : schema.format === "port" ? node.w === 8 || node.w === 16 : true);

const integer = (schema: Internal, node: Node & { k: 0 | 1 }): Plan =>
  holds(schema, node) ? leaf(schema, node) : { node, wire: node.k === 0 && node.big ? bigint : float };

const planOf = (schema: Internal): Plan => {
  const type = schema.borshType;
  // Thrown as the reason alone, which `planned` reports where the operation is.
  const fail = (why: string): never => {
    throw `S.borsh can't encode ${inputExpression(schema)}${why}`;
  };
  const tag = schema.type;
  if (schema.flags & 16) fail(". JSON has no Borsh layout; give the value a schema of its own");
  const additional = schema.additionalItems;
  if (typeof type === "object") {
    if (tag === instanceTag) return leaf(schema, { k: 4, n: type.length });
    const item = within("[]", () => plan(additional as Internal));
    return { node: { k: 6, item: item.node, n: type.length }, wire: wired(schema, [item], [additional as Internal], (mut) => (mut.additionalItems = item.wire)) };
  }
  if (isLiteral(schema)) {
    if (type !== U) return literals(schema, [schema.const], type, fail);
    // Generated code spells the literal, and a symbol or function has no
    // spelling, nor a value bytes could stand for.
    if (typeof schema.const === "symbol" || typeof schema.const === "function") fail(". A symbol or function has no Borsh form");
    return leaf(schema, { k: 5, v: schema.const });
  }
  if (tag === numberTag || tag === bigintTag) {
    return integer(schema, number(schema, type ?? (tag === bigintTag || schema.format === "integer" ? "i64" : schema.format === "int32" ? "i32" : schema.format === "port" ? "u16" : "f64"), fail));
  }
  // A struct or tuple with "u8" is an enum of one variant, which S.union
  // can't spell: a union of one member is that member.
  if (type === "u8" && (tag === objectTag || tag === arrayTag)) {
    const variant = copySchema(schema);
    delete variant.borshType;
    const { node, wire } = plan(variant);
    return { node: { k: 11, members: [node], tests: testsOf([variant], fail), tags: [tagOf(schema)!], name: inputExpression(schema) }, wire: wire === variant ? schema : wire };
  }
  if (tag === stringTag) return leaf(schema, { k: 3 });
  if (tag === booleanTag) return leaf(schema, { k: 2 });
  if (tag === instanceTag && schema.class === Uint8Array) return leaf(schema, { k: 4 });
  if (tag === refTag) return { node: { k: 12, ref: schema }, wire: schema };
  if (tag === arrayTag) {
    if (typeof additional === "object") {
      const item = within("[]", () => plan(additional));
      return { node: { k: 6, item: item.node, of: schema }, wire: wired(schema, [item], [additional], (mut) => (mut.additionalItems = item.wire)) };
    }
    const items = schema.items!.map((item, idx) => within(idx, () => plan(item)));
    return {
      node: { k: 7, items: items.map((item) => item.node) },
      wire: wired(schema, items, schema.items!, (mut) => (mut.items = items.map((item) => item.wire))),
    };
  }
  if (tag === objectTag) {
    if (typeof additional === "object") {
      if (Object.keys(schema.properties!).length) fail(". A record with fixed keys has no Borsh type");
      const value = within("[]", () => plan(additional));
      return { node: { k: 9, value: value.node }, wire: wired(schema, [value], [additional], (mut) => (mut.additionalItems = value.wire)) };
    }
    const keys = Object.keys(schema.properties!);
    const values = Object.values(schema.properties!);
    const fields = values.map((value, idx) => within(keys[idx]!, () => plan(value)));
    return {
      node: { k: 8, keys, fields: fields.map((field) => field.node), of: schema },
      wire: wired(schema, fields, values, (mut) => {
        mut.properties = Object.create(null);
        keys.forEach((key, idx) => (mut.properties![key] = fields[idx]!.wire));
      }),
    };
  }
  if (tag === anyOfTag) {
    // `S.optional(T, d)` written from its output is T, or T read back as
    // None: that arm writes nothing T doesn't, and the union is parsed whole.
    const anyOf = schema.anyOf!.filter((member) => !(member.flags & 262144));
    if (anyOf.length === 1 && schema.anyOf!.length > 1) return { node: plan(anyOf[0]!).node, wire: unknown };
    // With "u8", the tag is each member's number literal, the discriminant
    // `#[borsh(use_discriminant = true)]` writes: the member itself, or the one
    // an object or tuple holds.
    let tags: number[] | undefined;
    if (type !== U) {
      // A bigint discriminant can't be an enum's tag, which is a number, but
      // as a u8 integer holding the literals it writes the same byte.
      if (type !== "u8" || anyOf.every((member) => isLiteral(member) && member.type === bigintTag)) {
        if (!anyOf.every((member) => isLiteral(member) && (member.type === numberTag || member.type === bigintTag))) fail(` as ${type}. An enum's discriminant is a u8`);
        if (!anyOf.every((member) => member.type === anyOf[0]!.type)) fail(` as ${type}. Use only numbers or only bigints`);
        return literals(schema, anyOf.map((member) => member.const), type, fail);
      }
      tags = anyOf.map((member) => discriminant(member, fail));
      if (new Set(tags).size !== tags.length) fail(`. Two members share a discriminant`);
    }
    // None is `undefined`, or `null` when the union has no `undefined`, so
    // `S.optional(S.nullable(T))` is `Option<Option<T>>`.
    const noneTag = schema.has![undefinedTag] ? undefinedTag : nullTag;
    const none = tags !== U ? [] : anyOf.filter((member) => member.type === noneTag);
    const rest = anyOf.filter((member) => !none.includes(member));
    // A union with anything to check or convert is parsed whole from what the
    // reader built: converting a copy of it to it would be a union to union
    // conversion, which pairs members by type and can pick another's.
    const members = (plans: Plan[]): Internal => (anyOf.length === schema.anyOf!.length && untouched(schema, plans, anyOf) ? schema : unknown);
    if (!rest.length) return leaf(schema, { k: 5, v: none[0]!.const });
    if (none.length) {
      // `S.optional(S.union([a, b]))` flattens to one union: what is left of it
      // is the enum the Option holds, planned member by member as written.
      let inner = rest[0]!;
      if (rest.length > 1) {
        inner = copySchema(schema);
        inner.anyOf = rest;
        inner.has = {};
        for (const member of rest) setHas(inner.has, member);
      }
      return { node: { k: 10, some: plan(inner).node, none: none[0]!.const, of: schema }, wire: members(anyOf.map(plan)) };
    }
    if (anyOf.length > 256) throw `S.borsh can't encode an enum of ${anyOf.length} variants. An enum has at most 256`;
    const plans = anyOf.map(plan);
    return { node: { k: 11, members: plans.map((member) => member.node), tests: testsOf(anyOf, fail), tags, name: inputExpression(schema) }, wire: members(plans) };
  }
  if (tag === instanceTag && isBytes(schema)) return fail(". A decode reads bytes into a plain Uint8Array, so use S.uint8Array");
  return fail(". Convert it with S.to to a type Borsh has, such as S.string or S.number");
};

const holdsNone = (node: Node, none: unknown, seen = new Set<Internal>()): boolean =>
  (node.k === 5 && node.v === none) ||
  (node.k === 10 && (node.none === none || holdsNone(node.some, none, seen))) ||
  (node.k === 11 && node.members.some((member) => holdsNone(member, none, seen))) ||
  (node.k === 12 && follow(node.ref, seen, false, (definition) => holdsNone(definition, none, seen)));

const tagOf = (member: Internal): number | undefined => {
  const numbers = isLiteral(member) ? [member.const] : Object.values(shapeOf(member).literals).filter((value) => typeof value === "number");
  const tag = numbers[0] as number;
  return numbers.length === 1 && Number.isInteger(tag) && tag >= 0 && tag <= 255 ? tag : U;
};

const discriminant = (member: Internal, fail: (why: string) => never): number =>
  tagOf(member) ?? fail(`. With "u8", each member needs one number literal from 0 to 255 as its discriminant`);

// An integer holding one of the literals: written only as one of them, which
// is what reads back.
const literals = (schema: Internal, values: unknown[], type: string, fail: (why: string) => never): Plan => {
  const plan = integer(schema, number(schema, type, fail));
  const node = plan.node as Node & { k: 0 | 1 };
  for (const value of values as number[]) {
    const [min, max] = node.k === 0 ? intRange(node.w, node.big).map((bound) => (node.big ? BigInt(bound.slice(0, -1)) : +bound)) : [];
    if (node.k === 0 ? !((node.big || Number.isInteger(value)) && value >= min! && value <= max!) : (node.w === 32 ? Math.fround(value) : value) !== value) fail(` as ${type}${values.length > 1 ? `. ${literalSource(value)} doesn't fit` : ""}`);
  }
  Object.assign(node, { values, name: inputExpression(schema) });
  return plan;
};

const number = (schema: Internal, type: string, fail: (why: string) => never): Node & { k: 0 | 1 } => {
  const big = schema.type === bigintTag || !!schema.anyOf?.every((member) => member.type === bigintTag);
  if (type === "f32" || type === "f64") {
    if (big) fail(` as ${type}. Use S.number`);
    return { k: 1, w: type === "f32" ? 32 : 64 };
  }
  const w = widths[type]!;
  if (!big && Math.abs(w) > 64) fail(` as ${type}. Use S.bigint`);
  return { k: 0, w, big };
};

type Shape = { kind: string; literal?: unknown; literals: Record<string, unknown> };

const shapeOf = (member: Internal): Shape => {
  const literals: Record<string, unknown> = Object.create(null);
  if (isLiteral(member)) return { kind: "literal", literal: member.const, literals };
  const tag = member.type;
  const open = typeof member.additionalItems === "object";
  if (!open) for (const [key, entry] of Object.entries((tag === objectTag ? member.properties : tag === arrayTag ? member.items : U) ?? {})) if (isLiteral(entry)) literals[key] = entry.const;
  const kind =
    tag === objectTag ? (open ? "record" : "object")
    : tag === arrayTag ? (open ? "array" : `tuple${member.items!.length}`)
    : tag === instanceTag ? "bytes"
    : tag === numberTag || tag === stringTag || tag === booleanTag || tag === bigintTag ? tag
    : "ref";
  return { kind, literals };
};

const kindTest = (kind: string, x: string): string =>
  kind === "object" || kind === "record" ? isObject(x)
  : kind === "array" ? `Array.isArray(${x})`
  : kind.startsWith("tuple") ? `Array.isArray(${x})&&${x}.length===${kind.slice(5)}`
  : kind === "bytes" ? `${x} instanceof Uint8Array`
  : `typeof ${x}==="${kind}"`;

// Kinds a value of one can also be a value of.
const family = (kind: string): string => (kind === "record" ? "object" : kind.startsWith("tuple") ? "array" : kind);

// How the writer compares a literal: -0 is 0, and NaN is NaN.
const same = (a: unknown, b: unknown): boolean => a === b || (a !== a && b !== b);

const overlaps = (a: Shape, b: Shape): boolean =>
  a.kind === "literal" ? (b.kind === "literal" ? same(a.literal, b.literal) : a.literal !== null && typeof a.literal === b.kind)
  : b.kind === "literal" ? overlaps(b, a)
  : family(a.kind) === family(b.kind) && (a.kind === b.kind || !a.kind.startsWith("tuple") || !b.kind.startsWith("tuple"));

// JSON.stringify spells -0 as 0, which would read as two equal values, and
// generated code spells undefined as void 0.
const spell = (value: unknown): string => (Object.is(value, -0) ? "-0" : value === U ? "undefined" : literalSource(value));

const holdsLiterals = (shape: Shape): boolean => shape.kind === "object" || shape.kind.startsWith("tuple");

const named = (key: string): string => (/^[A-Za-z_$][\w$]*$/.test(key) ? key : JSON.stringify(key));

const placed = (shape: Shape, key: string): string => (shape.kind.startsWith("tuple") ? `${spell(shape.literals[key])} at ${key}` : `${named(key)}: ${spell(shape.literals[key])}`);

// What would tell two members apart that nothing does.
const apart = (a: Shape, b: Shape): string => {
  if (a.kind === "literal" && b.kind === "literal") return `${spell(a.literal)} and ${spell(b.literal)} are equal, so drop one`;
  const literal = a.kind === "literal" ? a : b.kind === "literal" ? b : U;
  if (literal) return `${spell(literal.literal)} is one of the other's values, so hold one of them in an object with a literal beside it`;
  const shared = Object.keys(a.literals).find((key) => key in b.literals);
  if (shared !== U) return `Both hold ${placed(a, shared)}, so give each its own value`;
  const [first, second] = [Object.keys(a.literals)[0], Object.keys(b.literals)[0]];
  if (first !== U && second !== U) return `Their literals, ${placed(a, first)} and ${placed(b, second)}, are at different ${a.kind === "object" ? "keys" : "positions"}, so put both at one`;
  // A list, map, primitive or bytes holds no literal beside what it holds.
  if (!holdsLiterals(a) || !holdsLiterals(b)) return "Hold one of them in an object with a literal beside it";
  const held = first ?? second;
  if (held !== U) return `Give the other its own literal at ${a.kind === "object" ? named(held) : held}`;
  return a.kind === "object" ? `Give each a literal, such as kind: "a", beside the value it holds` : `Give each a literal at one position, such as "a" at 0`;
};

const toldBy = (shape: Shape, other: Shape): string[] =>
  Object.keys(shape.literals).filter((key) => key in other.literals && !same(other.literals[key], shape.literals[key]));

// A member linked with "never" one way into the very type of a member that
// reads back is that member's bytes, never read back as its own, so the union
// without it is the one to write. Into any other type it is a member of its
// own, which linking through the rest would leave nowhere to go. Which way is
// the user's encode depends on which side S.borsh is on, and the union may sit
// in a field, linked there and not to S.borsh, so the advice names only the
// union and the bytes, which read the same from either side. It names the
// first such member and the one it converts into, not the first pair the
// tests met, which may be two such members and would make the advice depend
// on member order.
const legacy = (members: Internal[], shapes: Shape[]): [number, number, string] | undefined => {
  const alike = (a: number, b: number): boolean => a !== b && overlaps(shapes[a]!, shapes[b]!) && !toldBy(shapes[a]!, shapes[b]!).length;
  // A plan's member runs from the bytes outward.
  const readBack = (idx: number): boolean => {
    for (let node: Internal | undefined = members[idx]; node !== U; node = node.to) if (node.parser === B_neverSlot) return false;
    return true;
  };
  const partners = members.map((member, idx) =>
    readBack(idx) ? -1 : members.findIndex((other, otherIdx) => readBack(otherIdx) && alike(idx, otherIdx) && inputExpression(member) === inputExpression(other)),
  );
  const kept = members.map((_, idx) => idx).filter((idx) => partners[idx]! < 0);
  const linked = partners.findIndex((partner) => partner > -1);
  if (linked < 0) return U;
  // Two members still alike past the link are the pair it can't tell apart.
  for (const idx of kept) for (const other of kept) if (alike(idx, other)) return [idx, other, apart(shapes[idx]!, shapes[other]!)];
  return [linked, partners[linked]!, `Member ${linked} converts into member ${partners[linked]}'s type one way only, so put ${kept.map((idx) => inputExpression(members[idx]!)).join(" | ")} between the union and the bytes`];
};

// A member is tested by its kind, then the literals that tell it from the
// members it overlaps. Two members nothing tells apart would write as
// whichever comes first, and the bytes of the other would read back as a
// value that writes differently.
const testsOf = (members: Internal[], fail: (why: string) => never): MemberCondition[] => {
  const shapes = members.map(shapeOf);
  return shapes.map((shape, idx) => {
    if (shape.kind === "ref") fail(`. Member ${idx} is a union or S.recursive schema, which can't be a variant by itself. Hold it in a tuple or object with a literal beside it`);
    const keys = new Set<string>();
    shapes.forEach((other, otherIdx) => {
      if (otherIdx === idx || !overlaps(shape, other)) return;
      const told = toldBy(shape, other);
      if (!told.length) {
        // The union's name prints a type once however many members spell it,
        // so once two do, an index can point past the printed type, and the
        // two members are spelled beside their indices. Two literals are
        // spelled by `apart` itself.
        const [a, b, advice = apart(shape, other)] = legacy(members, shapes) ?? [idx, otherIdx];
        const spelled = members.map((member) => inputExpression(member));
        const [x, y] = [spelled[Math.min(a, b)]!, spelled[Math.max(a, b)]!];
        fail(`. Members ${Math.min(a, b)} and ${Math.max(a, b)}${shapes[a]!.kind === "literal" ? "" : x === y ? `, each ${x},` : new Set(spelled).size < spelled.length ? `, ${x} and ${y},` : ""} can't be told apart. ${advice}`);
      }
      keys.add(told[0]!);
    });
    if (shape.kind === "literal") return { t: (x) => sameLiteral(x, shape.literal), k: [] };
    return {
      t: (x) => {
        let test = kindTest(shape.kind, x);
        keys.forEach((key) => (test += `&&${sameLiteral(`${x}[${JSON.stringify(key)}]`, shape.literals[key])}`));
        return test;
      },
      k: [...keys],
    };
  });
};

// A Borsh failure is a Sury conversion failure, sited by `guarded` once it
// reaches the operation: the reader and writer are shared by every operation
// through their schema, so none knows where it sits.
const unsited = /* @__PURE__ */ conversionSite(U as never, U as never);

const isFailure = (x: unknown): x is SuryErrorRecord => x != null && Object.getPrototypeOf(x) === unsited;

const fail = (reason: string): never => {
  const record = Object.create(unsited) as SuryErrorRecord;
  record.code = "invalid_conversion";
  record.path = [];
  record.reason = reason;
  throw record;
};

const expected = (type: string, value: unknown): never => fail(`Expected ${type}, received ${stringify(value)}`);

const deep = "Nesting too deep";

// Keys are pushed innermost first, which `guarded` reverses. A failure past
// the nesting limit keeps no path: it would be the 1000 levels that hit it.
const at = (x: unknown, key: string | number): unknown => {
  if (isFailure(x) && x.reason !== deep) (x.path as (string | number)[]).push(key);
  return x;
};

const textDecoder = /* @__PURE__ */ new TextDecoder("utf-8", { fatal: true, ignoreBOM: true });

// Read helpers the compiled reader calls. ASCII under 8 bytes is read in
// place: below that a TextDecoder call costs more than the loop (Node 22).
const readHelpers = {
  T: (): never => fail("Unexpected length of input"),
  E: expected,
  F: fail,
  at,
  S: (b: Uint8Array, start: number, end: number): string => {
    if (end - start < 8) {
      let s = "";
      for (let i = start; i < end; i++) {
        const c = b[i]!;
        if (c > 127) return utf8(b, start, end);
        s += String.fromCharCode(c);
      }
      return s;
    }
    return utf8(b, start, end);
  },
  // Map keys ascend by their bytes, which is how Rust orders a String.
  O: (b: Uint8Array, prevStart: number, prevEnd: number, start: number, end: number): void => {
    for (let i = prevStart, j = start; ; i++, j++) {
      if (i === prevEnd) {
        if (j < end) return;
        break;
      }
      if (j === end || b[i]! > b[j]!) break;
      if (b[i]! < b[j]!) return;
    }
    fail("Keys were not serialized in ascending order");
  },
};

const utf8 = (b: Uint8Array, start: number, end: number): string => {
  try {
    return textDecoder.decode(b.subarray(start, end));
  } catch {
    return fail("Invalid UTF-8 in a string");
  }
};

type Gen = { fns: string; refs: Map<Internal, string>; seq: number; view: boolean; bytes?: boolean };

const local = (g: Gen, vars: string[]): string => {
  const name = `v${g.seq++}`;
  vars.push(name);
  return name;
};

const under = (code: string, key: string | number): string => `try{${code}}catch(x){throw at(x,${key})}`;

const byte = "(p<n||T(),b[p++])";

// `at(k)` is the k-th of the `need` bytes, the cursor already past them.
const fixed = (need: number, read: (at: (k: number) => string) => string): string => `(p+${need}>n&&T(),p+=${need},${read((k) => `p-${need - k}`)})`;

const quad = (at: (k: number) => string, k: number, signed: boolean): string =>
  `(b[${at(k)}]|b[${at(k + 1)}]<<8|b[${at(k + 2)}]<<16|b[${at(k + 3)}]<<24)${signed ? "|0" : ">>>0"}`;

const sized = (g: Gen, l: string, vars: string[]): string => `${l}=${readInt(g, 32, false, vars)};p+${l}>n&&T();`;

// A u32 count into `l` of items that take a byte at least, so a count beyond
// what is left fails before it allocates.
const counted = (g: Gen, l: string, vars: string[]): string => `${l}=${readInt(g, 32, false, vars)};${l}>n-p&&T();`;

const readInt = (g: Gen, w: number, big: boolean, vars: string[]): string => {
  const bits = Math.abs(w);
  const signed = w < 0;
  if (bits <= 32 && !big) {
    if (bits === 8) return signed ? `(${byte}<<24>>24)` : byte;
    if (bits === 16) return fixed(2, (at) => `${signed ? "(" : ""}b[${at(0)}]|b[${at(1)}]<<8${signed ? ")<<16>>16" : ""}`);
    return fixed(4, (at) => quad(at, 0, signed));
  }
  if (bits <= 32) return `BigInt(${readInt(g, w, false, vars)})`;
  if (bits === 64 && !big) {
    // Two halves, as a BigInt costs an allocation. A float sum past 2^53 is
    // past it before rounding too, so the safe integer test stays exact.
    const [lo, hi, t] = [local(g, vars), local(g, vars), local(g, vars)];
    return fixed(8, (at) => `${lo}=${quad(at, 0, false)},${hi}=${quad(at, 4, signed)},${t}=${hi}*4294967296+${lo},Number.isSafeInteger(${t})||F("Expected a safe integer, received "+(BigInt(${hi})<<32n|BigInt(${lo}))),${t}`);
  }
  g.view = true;
  if (bits === 64) return fixed(8, (at) => `d.get${signed ? "BigInt64" : "BigUint64"}(${at(0)},true)`);
  return fixed(16, (at) => {
    const value = `d.getBigUint64(${at(0)},true)|d.getBigUint64(${at(8)},true)<<64n`;
    return signed ? `BigInt.asIntN(128,${value})` : value;
  });
};

const readInto = (g: Gen, node: Node, dest: string, vars: string[]): string => {
  switch (node.k) {
    case 0:
      return `${dest}=${readInt(g, node.w, node.big, vars)};`;
    case 1: {
      g.view = true;
      // The schema's own check takes either zero for a zero literal, which
      // would read two encodings as one value: the sign is checked here.
      const zero = node.values?.find((value) => value === 0);
      const wrong = zero === U ? "" : Object.is(zero, -0) ? "0" : "-0";
      return `${dest}=${fixed(node.w / 8, (at) => `d.getFloat${node.w}(${at(0)},true)`)};${dest}!==${dest}&&E("f${node.w}",${dest});${wrong && `${dest}===0&&1/${dest}${wrong === "0" ? ">" : "<"}0&&F(${JSON.stringify(`Expected ${node.values!.map(literalSource).join(" | ")}, received ${wrong}`)});`}`;
    }
    case 2:
      return `${dest}=${byte};${dest}>1&&F("Invalid bool representation: "+${dest});${dest}=${dest}===1;`;
    case 3:
    case 4: {
      if (node.k === 4) g.bytes = true;
      if (node.k === 4 && node.n !== U) return `p+${node.n}>n&&T();${dest}=b.slice(p,p+=${node.n});`;
      const l = local(g, vars);
      return `${sized(g, l, vars)}${dest}=${node.k === 3 ? "S(b," : "b.slice("}p,p+=${l});`;
    }
    case 5:
      return `${dest}=${literalSource(node.v)};`;
    case 6: {
      const l = local(g, vars);
      const i = local(g, vars);
      const item = local(g, vars);
      return `${node.n === U ? counted(g, l, vars) : `${l}=${node.n};`}${dest}=new Array(${l});for(${i}=0;${i}<${l};${i}++){${under(readInto(g, node.item, item, vars), i)}${dest}[${i}]=${item}}`;
    }
    case 7: {
      const items = node.items.map((item) => (item.k === 5 ? literalSource(item.v) : local(g, vars)));
      return `${node.items.map((item, idx) => (item.k === 5 ? "" : under(readInto(g, item, items[idx]!, vars), idx))).join("")}${dest}=[${items.join(",")}];`;
    }
    case 8: {
      // A literal reads nothing, so it is spelled in place.
      const fields = node.fields.map((field) => (field.k === 5 ? literalSource(field.v) : local(g, vars)));
      return `${node.fields.map((field, idx) => (field.k === 5 ? "" : under(readInto(g, field, fields[idx]!, vars), JSON.stringify(node.keys[idx])))).join("")}${dest}={${node.keys.map((key, idx) => `${key === "__proto__" ? `[${JSON.stringify(key)}]` : JSON.stringify(key)}:${fields[idx]}`).join(",")}};`;
    }
    case 9: {
      const [l, i, start, end, prevStart, prevEnd, key, value] = [0, 0, 0, 0, 0, 0, 0, 0].map(() => local(g, vars)) as [string, string, string, string, string, string, string, string];
      return `${counted(g, l, vars)}${dest}={};${prevStart}=-1;for(${i}=0;${i}<${l};${i}++){${sized(g, key, vars)}${start}=p;${end}=p+=${key};${prevStart}<0||O(b,${prevStart},${prevEnd},${start},${end});${prevStart}=${start};${prevEnd}=${end};${key}=S(b,${start},${end});${under(readInto(g, node.value, value, vars), key)}${key}==="__proto__"?${dest}={...${dest},[${key}]:${value}}:${dest}[${key}]=${value}}`;
    }
    case 10: {
      const tag = local(g, vars);
      return `${tag}=${byte};if(${tag}===0)${dest}=${literalSource(node.none)};else if(${tag}===1){${readInto(g, node.some, dest, vars)}}else F("Invalid Option representation: "+${tag}+". The first byte must be 0 or 1");`;
    }
    case 11: {
      const tag = local(g, vars);
      return `${tag}=${byte};switch(${tag}){${node.members.map((member, idx) => `case ${node.tags?.[idx] ?? idx}:{${readInto(g, member, dest, vars)}break}`).join("")}default:F("Unexpected variant tag: "+${tag})}`;
    }
    case 12:
      return `${dest}=${refFn(g, node.ref, false)}();`;
  }
};

// A recursive schema's definition compiles once, as a function of its own:
// its locals are its own, since a value of it nests inside another. Recursion
// is bounded, so a hostile message runs out of depth rather than the stack.
const refFn = (g: Gen, ref: Internal, write: boolean): string => {
  const definition = ref.definition!()!;
  let name = g.refs.get(definition);
  if (name === U) {
    g.refs.set(definition, (name = `${write ? "w" : "r"}${g.refs.size}`));
    const vars: string[] = [];
    // Generated before it is appended: a definition it holds appends its own.
    const code = (write ? writeFrom : readInto)(g, plan(definition).node, write ? "x" : "o", vars);
    g.fns += `function ${name}(${write ? "x" : ""}){if(++h>1000)F(${JSON.stringify(deep)});let ${[write ? "_" : "o", ...vars].join(",")};${code}h--${write ? "" : ";return o"}}`;
  }
  return name;
};

const compile = <F>(cache: WeakMap<Node, F>, node: Node, helpers: object, body: (g: Gen) => string): F => {
  let found = cache.get(node);
  if (found === U) {
    found = new Function(...Object.keys(helpers), body({ fns: "", refs: new Map(), seq: 0, view: false }))(...Object.values(helpers)) as F;
    cache.set(node, found);
  }
  return found;
};

type Reader = (bytes: Uint8Array) => unknown;
const readers = /* @__PURE__ */ new WeakMap<Node, Reader>();

const reader = (node: Node): Reader =>
  compile(readers, node, readHelpers, (g) => {
    const vars: string[] = [];
    const code = readInto(g, node, "o", vars);
    // None is made for no bytes, which every read refuses first and a
    // detached buffer reports.
    const view = g.view ? "n&&(d=new DataView(i.buffer,i.byteOffset,n));" : "";
    // Without a recursive definition to share them with, the cursor, the view
    // and the input are locals of the reader, which a closure slot is much
    // slower than. Shared, they are let go once the decode ends, so the schema
    // keeps no input alive.
    const shared = g.fns !== "";
    return `${shared ? "let d,b,p,n,h;" : ""}${g.fns}return function(i){let ${["o", ...vars, ...(shared ? [] : ["d", "b", "p", "n"])].join(",")};i instanceof Uint8Array||E("Uint8Array",i);b=${g.bytes ? "i.constructor===Uint8Array?i:new Uint8Array(i.buffer,i.byteOffset,i.length)" : "i"};p=0;n=i.length;${shared ? "h=0;" : ""}${shared ? "try{" : ""}${view}${code}p<n&&F("Not all bytes read");return o${shared ? "}finally{b=d=void 0}" : ""}}`;
  });

// Messages are written back to back into one slab and handed out as views of
// it, as protobuf.ts's Writer does: a fresh typed array per message costs more
// than encoding a small one. `base` is where the next message starts. A slab
// grown for a large message is left to it, so a small one after it doesn't
// keep it alive. A write that starts while another is under way (a getter
// encoding) gets a slab of its own.
type Sink = { b: Uint8Array; d: DataView; base: number; busy: boolean };
const slab = (): Sink => {
  const b = new Uint8Array(8192);
  return { b, d: new DataView(b.buffer), base: 0, busy: false };
};
const shared: Sink = /* @__PURE__ */ slab();

const grow = (s: Sink, p: number, need: number): void => {
  const b = new Uint8Array(Math.max(s.b.length * 2, p + need));
  b.set(s.b.subarray(0, p));
  s.b = b;
  s.d = new DataView(b.buffer);
};

const textEncoder = /* @__PURE__ */ new TextEncoder();

// A lone surrogate, which has no UTF-8 form and a Rust String can't hold:
// with the u flag a pair is one code point, so only a lone one is \p{Cs}.
const loneSurrogate = /\p{Cs}/u;

const lone = (value: string): never => expected("string without lone surrogates", value);

// UTF-8 straight into the buffer, with room for 3 bytes a UTF-16 unit made
// sure of first. Under 32 units the loop costs less than a TextEncoder call
// (Node 22).
const writeString = (s: Sink, p: number, value: string): number => {
  const length = value.length;
  if (p + 4 + length * 3 > s.b.length) grow(s, p, 4 + length * 3);
  const b = s.b;
  let q = p + 4;
  if (length > 31) {
    if (loneSurrogate.test(value)) lone(value);
    q += textEncoder.encodeInto(value, b.subarray(q)).written;
  } else for (let i = 0; i < length; i++) {
    let c = value.charCodeAt(i);
    if (c < 128) b[q++] = c;
    else if (c < 2048) {
      b[q++] = 192 | (c >> 6);
      b[q++] = 128 | (c & 63);
    } else {
      if (c >= 0xd800 && c < 0xe000) {
        const next = value.charCodeAt(i + 1);
        if (c >= 0xdc00 || !(next >= 0xdc00 && next < 0xe000)) return lone(value);
        c = 0x10000 + ((c - 0xd800) << 10) + (next - 0xdc00);
        i++;
        b[q++] = 240 | (c >> 18);
        b[q++] = 128 | ((c >> 12) & 63);
      } else b[q++] = 224 | (c >> 12);
      b[q++] = 128 | ((c >> 6) & 63);
      b[q++] = 128 | (c & 63);
    }
  }
  const byteLength = q - p - 4;
  b[p] = byteLength;
  b[p + 1] = byteLength >> 8;
  b[p + 2] = byteLength >> 16;
  b[p + 3] = byteLength >>> 24;
  return q;
};

// Rust orders String keys by their UTF-8 bytes, which is code point order:
// UTF-16 puts a surrogate pair below U+E000-U+FFFF, so those units are moved
// past the pairs before comparing.
const codePointUnit = (c: number): number => (c >= 0xd800 ? (c >= 0xe000 ? c - 0x800 : c + 0x2000) : c);
const byKey = (a: string, b: string): number => {
  const length = Math.min(a.length, b.length);
  for (let i = 0; i < length; i++) {
    const x = a.charCodeAt(i);
    const y = b.charCodeAt(i);
    if (x !== y) return codePointUnit(x) - codePointUnit(y);
  }
  return a.length - b.length;
};

const writeHelpers = {
  s: shared,
  N: slab,
  G: grow,
  E: expected,
  W: writeString,
  K: byKey,
  F: fail,
  at,
  f32: (value: number): boolean => Number.isFinite(Math.fround(value)) || !Number.isFinite(value),
};

const intRange = (w: number, big: boolean): [string, string] => {
  const bits = Math.abs(w);
  const n = big ? "n" : "";
  if (!big && bits === 64) return w < 0 ? ["-9007199254740991", "9007199254740991"] : ["0", "9007199254740991"];
  return w < 0 ? [`-${2n ** BigInt(bits - 1)}${n}`, `${2n ** BigInt(bits - 1) - 1n}${n}`] : [`0${n}`, `${2n ** BigInt(bits) - 1n}${n}`];
};

const room = (need: number | string): string => `p+${need}>b.length&&(G(s,p,${need}),b=s.b,d=s.d);`;

const writeStr = (x: string): string => `p=W(s,p,${x});b=s.b;d=s.d;`;

// The bytes of a number at most 32 bits wide, with room made for them already.
const smallBytes = (bits: number, v: string): string => {
  let code = `b[p++]=${v};`;
  for (let shift = 8; shift < bits; shift += 8) code += `b[p++]=${v}>>${shift};`;
  return code;
};

// `hi` takes a 64-bit number's high half, as a BigInt costs an allocation.
const writeInt = (w: number, big: boolean, x: string, hi?: string): string => {
  const bits = Math.abs(w);
  if (bits <= 32) return room(bits / 8) + smallBytes(bits, big ? `Number(BigInt.asIntN(32,${x}))` : x);
  if (!big) return `${room(8)}${smallBytes(32, x)}${hi}=Math.floor(${x}/4294967296);${smallBytes(32, hi!)}`;
  if (bits === 64) return `${room(8)}d.setBigUint64(p,${x},true);p+=8;`;
  return `${room(16)}d.setBigUint64(p,${x},true);d.setBigUint64(p+8,${x}>>64n,true);p+=16;`;
};

// Writes the value in `x`, checking it is what the wire needs: an encode
// trusts its input's type, and a value of another would write bytes that read
// back as something else.
// `tested`: an enum's test already took the value for its kind, or for the
// literal it is, and compared the literals at these keys.
const writeFrom = (g: Gen, node: Node, x: string, vars: string[], tested?: string[]): string => {
  switch (node.k) {
    case 0: {
      // A 64-bit number past a safe integer fits the type yet not a number's
      // exact reading, so it fails as the reader words it.
      const unsafe = !node.big && Math.abs(node.w) === 64;
      const [min, max] = unsafe ? intRange(node.w, true).map((bound) => bound.slice(0, -1)) : intRange(node.w, node.big);
      // Literals were held to the range when planned.
      const name = `${node.w < 0 ? "i" : "u"}${Math.abs(node.w)}`;
      const check = node.values ? `${node.values.map((value) => sameLiteral(x, value)).join("||")}||E(${JSON.stringify(node.name)},${x});`
        : unsafe
          ? // Number.isSafeInteger holds the type's range too; which it failed
            // is told only on the way out.
            `(typeof ${x}!=="number"||!(Number.isSafeInteger(${x})${node.w < 0 ? "" : `&&${x}>=0`}))&&E(typeof ${x}==="number"&&${x}%1===0&&${x}>=${min}&&${x}<=${max}?"a safe integer":"${name}",${x});`
          : `(${node.big ? `typeof ${x}!=="bigint"||${x}<${min}||${x}>${max}` : `typeof ${x}!=="number"||!(${x}%1===0&&${x}>=${min}&&${x}<=${max})`})&&E("${name}",${x});`;
      return `${check}${writeInt(node.w, node.big, x, node.big || Math.abs(node.w) < 64 ? U : local(g, vars))}`;
    }
    case 1:
      // A literal writes itself: -0 is 0 to the check, not to the bytes.
      return `${node.values ? `${node.values.map((value) => `${sameLiteral(x, value)}?${x}=${literalSource(value)}:`).join("")}E(${JSON.stringify(node.name)},${x});` : `(typeof ${x}!=="number"||${x}!==${x}${node.w === 32 ? `||!f32(${x})` : ""})&&E("f${node.w}",${x});`}${room(node.w / 8)}d.setFloat${node.w}(p,${x},true);p+=${node.w / 8};`;
    case 2:
      return `typeof ${x}!=="boolean"&&E("bool",${x});${room(1)}b[p++]=${x}?1:0;`;
    case 3:
      return `typeof ${x}!=="string"&&E("string",${x});${writeStr(x)}`;
    case 4:
      return `${x} instanceof Uint8Array${node.n !== U ? `&&${x}.length===${node.n}` : ""}||E("${node.n !== U ? `[u8; ${node.n}]` : "Uint8Array"}",${x});${room(`${x}.length+4`)}${node.n !== U ? "" : smallBytes(32, `${x}.length`)}b.set(${x},p);p+=${x}.length;`;
    case 5:
      return tested ? "" : `${sameLiteral(x, node.v)}||E(${JSON.stringify(literalSource(node.v))},${x});`;
    case 6: {
      const i = local(g, vars);
      const item = local(g, vars);
      return `Array.isArray(${x})${node.n !== U ? `&&${x}.length===${node.n}` : ""}||E("${node.n !== U ? `array of ${node.n}` : "array"}",${x});${node.n !== U ? "" : writeInt(32, false, `${x}.length`)}for(${i}=0;${i}<${x}.length;${i}++){${item}=${x}[${i}];${under(writeFrom(g, node.item, item, vars), i)}}`;
    }
    case 7: {
      const item = local(g, vars);
      return `${tested ? "" : `Array.isArray(${x})&&${x}.length===${node.items.length}||E("tuple of ${node.items.length}",${x});`}${node.items.map((child, idx) => (child.k === 5 && tested?.includes(`${idx}`) ? "" : `${item}=${x}[${idx}];${under(writeFrom(g, child, item, vars), idx)}`)).join("")}`;
    }
    case 8: {
      const field = local(g, vars);
      return `${tested ? "" : `${isObject(x)}||E("object",${x});`}${node.fields.map((child, idx) => {
        if (child.k === 5 && tested?.includes(node.keys[idx]!)) return "";
        const key = JSON.stringify(node.keys[idx]);
        return `${field}=${x}[${key}];${under(writeFrom(g, child, field, vars), key)}`;
      }).join("")}`;
    }
    case 9: {
      const [keys, i, key, value] = [0, 0, 0, 0].map(() => local(g, vars)) as [string, string, string, string];
      return `${isObject(x)}||E("object",${x});${keys}=Object.keys(${x}).sort(K);${writeInt(32, false, `${keys}.length`)}for(${i}=0;${i}<${keys}.length;${i}++){${key}=${keys}[${i}];${writeStr(key)}${value}=${x}[${key}];${under(writeFrom(g, node.value, value, vars), key)}}`;
    }
    case 10:
      return `${room(1)}if(${sameLiteral(x, node.none)})b[p++]=0;else{b[p++]=1;${writeFrom(g, node.some, x, vars)}}`;
    case 11: {
      // Object members are told apart inside one object test, rather than
      // each spelling it again.
      const object = isObject(x);
      const tests = node.tests.map((test) => test.t(x));
      const objects = tests.filter((test) => test.startsWith(object)).length > 1;
      const otherwise = `E(${JSON.stringify(node.name)},${x});`;
      const write = (idx: number, test: string) => `if(${test}){${room(1)}b[p++]=${node.tags?.[idx] ?? idx};${writeFrom(g, node.members[idx]!, x, vars, node.tests[idx]!.k)}}else `;
      let inner = "";
      const outer = tests.map((test, idx) => {
        if (!objects || !test.startsWith(object)) return write(idx, test);
        const first = !inner;
        inner += write(idx, test.slice(object.length + 2));
        return first ? "\0" : "";
      });
      return `${outer.join("").replace("\0", () => `if(${object}){${inner}${otherwise}}else `)}${otherwise}`;
    }
    case 12:
      return `${refFn(g, node.ref, true)}(${x});`;
  }
};

type Writer = (value: unknown) => Uint8Array;
const writers = /* @__PURE__ */ new WeakMap<Node, Writer>();

const writer = (node: Node): Writer =>
  compile(writers, node, writeHelpers, (g) => {
    const vars: string[] = [];
    const code = writeFrom(g, node, "x", vars);
    // `p`, `b`, `d` and `h` are the cursor, buffer, its view and the nesting
    // depth. Shared with the functions of recursive definitions, a nested
    // write saves them; otherwise they are locals, which a closure slot is
    // much slower than. Writing stops at the depth reading does.
    const shared = g.fns !== "";
    return `${shared ? `let p,b,d,h;${g.fns}` : ""}return function(x){let ${["_", ...vars].join(",")},t=s,o${shared ? ",q=p,c=b,a=d,k=h" : ",p,b,d"};if(s.busy||s.b.length-s.base<1024||s.b.length>8192)s.busy?s=N():Object.assign(s,N());s.busy=true;o=p=s.base;b=s.b;d=s.d;${shared ? "h=0;" : ""}try{${code}s.base=p;return b.subarray(o,p)}finally{s.busy=false;s=t${shared ? ";p=q;b=c;d=a;h=k" : ""}}}`;
  });

const guarded = (input: Val, output: Val, code: string): string => {
  const foreign = B_conversionFail(input, output.e);
  let site: object | undefined;
  const failure = B_fail(
    output,
    (x: unknown, path?: Path) => {
      if (!isFailure(x)) return foreign(x, path);
      Object.setPrototypeOf(x, (site ??= conversionSite(input.s, output.e)));
      x.path = pathConcat(path ?? compilePath(input.path), (x.path as (string | number)[]).reverse());
      return x as never;
    },
    "x",
  );
  return `try{${code}}catch(x){${failure}}`;
};

// A refusal is thrown as its reason, and gathers on its way out the path to
// the schema it names.
type Refusal = { r: string; p: (string | number)[] };

// An Option's or enum's member sits at no key of its own.
const within = <T>(key: string | number | undefined, build: () => T): T => {
  if (key === U) return build();
  try {
    return build();
  } catch (reason) {
    if (typeof reason === "string") throw { r: reason, p: [key] } satisfies Refusal;
    if (refused(reason)) reason.p.unshift(key);
    throw reason;
  }
};

const refused = (reason: unknown): reason is Refusal => typeof (reason as Refusal | undefined)?.r === "string" && Array.isArray((reason as Refusal).p);

// A definition is planned once its ref is followed, after the plan that
// reached it, where a refusal inside it is thrown too.
const planned = <T>(input: Val, build: () => T): T => {
  try {
    return build();
  } catch (reason) {
    if (typeof reason === "string") return B_invalidOperation(input, reason);
    if (!refused(reason)) throw reason;
    return B_throw({ code: "invalid_operation", reason: reason.r, path: pathConcat(compilePath(input.path), reason.p) });
  }
};

const isBytes = (schema: Internal): boolean =>
  schema.class === Uint8Array || (schema.class as Function).prototype instanceof Uint8Array;

// A member converting to bytes is met from either end, depending on the
// direction the union was reached in.
const bytesEnd = (member: Internal): Internal | undefined => {
  for (let link: Internal | undefined = member; link !== U; link = link.to) if (tagFlags[link.type]! & 8192 && isBytes(link)) return link;
};

const holdsBytes = (schema: Internal): boolean | undefined => schema.anyOf?.some((member) => bytesEnd(member) !== U);

// What each schema linked to S.borsh is written from, so every operation of
// it shares one plan and writer.
const sources = /* @__PURE__ */ new WeakMap<Internal, Internal>();

const borshDecoder = (input: Val): Val => {
  const sourceTagFlag = tagFlags[input.s.type]!;
  if (sourceTagFlag & 1) return instanceDecoder(input);
  // The value reaches the writer as the input side of the reverse of what it
  // converts from, which is the schema a decode of the same bytes reads: the
  // val's own schema is what the conversion rebuilt, without `S.borshType`.
  // The parse loop follows a `.to` by refining the val holding the link, and a
  // union or a JSON document meets S.borsh whole (schema flag 65536), so that
  // link is the whole schema. A document comes as the val's own schema, and
  // planning it refuses it.
  const link = input.prev?.e;
  const from = input.s.flags & 16 ? input.s : link?.to === input.e ? link : U;
  if (from !== U && holdsBytes(from)) return bytesBeside(input, from, "");
  if (from?.type !== anyOfTag && sourceTagFlag & 8192 && isBytes(input.s)) {
    const schema = from ?? input.s;
    return schema.borshType !== U ? bytesBeside(input, schema, " with { length }") : B_refine(input, input.e);
  }
  let source = input.s;
  if (from !== U) {
    source = sources.get(from)!;
    if (source === U) {
      const own = copySchema(from);
      delete own.to;
      sources.set(from, (source = reverse(own)));
    }
  }
  const { node } = planned(input, () => checked(source));
  const out = B_varWithoutAllocation(input.g);
  const output = B_next(input, out, input.e, input.e);
  output.v = _var;
  output.cp = B_let(input.g, out) + guarded(input, output, `${out}=${B_embed(input, planned(input, () => writer(node)))}(${input.v()})`);
  output.io = true;
  return output;
};

// Named from the side its bytes are on, whichever direction met them.
const bytesBeside = (input: Val, schema: Internal, how: string): Val =>
  B_invalidOperation(input, `S.borsh can't encode ${schema.anyOf ? schema.anyOf.map((member) => inputExpression(bytesEnd(member) ?? member)).join(" | ") : inputExpression(schema)}${how}. A Uint8Array beside S.borsh is the bytes themselves, so hold it in a struct or tuple${schema.anyOf?.some((member) => (bytesEnd(member)?.class ?? Uint8Array) !== Uint8Array) ? ", as S.uint8Array" : ""}`);

// Refusals that depend on what a recursive definition holds, so they run once
// every definition the node reaches is planned, whichever was planned first.
const refuse = (node: Node, seen = new Set<Internal>()): void => {
  if (node.k === 6 && node.of !== U && encodesToNothing(node.item)) throw `S.borsh can't encode ${inputExpression(node.of)}. Its items encode to no bytes, so its length can't be read back`;
  if (node.k === 8) {
    // An array index is listed before the other keys, whatever order they were
    // written in. Beside fields that write nothing, the order is moot.
    const written = node.keys.filter((_, idx) => !encodesToNothing(node.fields[idx]!));
    const index = written.find((key) => /^(0|[1-9]\d*)$/.test(key) && +key < 4294967295);
    if (index !== U && written.length > 1) throw `S.borsh can't encode ${inputExpression(node.of)}. Its key "${index}" is an integer, which JavaScript puts before the others whatever order they're written in. Use S.tuple, or a key that isn't a number`;
  }
  if (node.k === 10 && holdsNone(node.some, node.none)) throw `S.borsh can't encode ${inputExpression(node.of)}. Its Some can be ${String(node.none)} itself, which reads back as its None. Use S.nullable for one of the two levels`;
  if (node.k === 12) follow(node.ref, seen, true, (definition) => (refuse(definition, seen), true));
  else children(node).forEach((child, idx) => within(node.k === 8 ? node.keys[idx]! : node.k === 7 ? idx : node.k === 6 || node.k === 9 ? "[]" : U, () => refuse(child, seen)));
};

const children = (node: Node): Node[] =>
  node.k === 6 ? [node.item] : node.k === 7 ? node.items : node.k === 8 ? node.fields : node.k === 9 ? [node.value] : node.k === 10 ? [node.some] : node.k === 11 ? node.members : [];

// Whether every recursive schema the node reaches, and its definition, has
// nothing to check or convert.
const settled = (node: Node, seen = new Set<Internal>()): boolean => {
  if (node.k !== 12) return children(node).every((child) => settled(child, seen));
  if (seen.has(node.ref)) return true;
  seen.add(node.ref);
  const definition = node.ref.definition!()!;
  const { node: inner, wire } = plan(definition);
  return untouched(node.ref, [], []) && wire === definition && settled(inner, seen);
};

const checked = (schema: Internal): Plan => {
  const found = plan(schema);
  refuse(found.node);
  return found;
};

const borshEncoder = (input: Val, target: Internal): Val => {
  // A subclass the bytes would have to be copied into, which the core refuses
  // from a Uint8Array too.
  if (tagFlags[target.type]! & 8192 && isBytes(target)) return target.class !== Uint8Array ? B_unsupportedDecode(input, input.s, target) : target.borshType !== U ? bytesBeside(input, target, " with { length }") : B_refine(input, target);
  // S.arrayBuffer copies the bytes out itself.
  if (target.class === ArrayBuffer) return input;
  if (holdsBytes(target)) return bytesBeside(input, target, "");
  const { node, wire } = planned(input, () => checked(target));
  const out = B_varWithoutAllocation(input.g);
  // A ref's wire is the ref itself, which would trust its definition's types,
  // so one whose definition has anything to check or convert hands on what the
  // reader built as unknown. Otherwise what the reader built for a schema with
  // nothing to check or convert is already its output.
  const trusted = planned(input, () => settled(node));
  const output = B_next(input, out, trusted ? wire : unknown, target);
  output.v = _var;
  output.cp = B_let(input.g, out) + guarded(input, output, `${out}=${B_embed(input, planned(input, () => reader(node)))}(${input.v()})`);
  output.io = trusted && wire === target;
  return output;
};

export const borsh: Internal = /* @__PURE__ */ initSchema(instanceTag, borshDecoder, (schema) => {
  schema.class = Uint8Array;
  schema.encoder = borshEncoder;
  schema.flags = 65536;
});

