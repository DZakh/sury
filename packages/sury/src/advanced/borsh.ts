// `S.borsh` - the Borsh binary format (borsh.io). The schema is the layout:
// structs are their fields in order, nothing is tagged, so a reader and a
// writer are compiled per schema once and the operation calls them. A decode
// hands what the reader built to the rest of the operation typed as the wire
// shape (`plan`'s `wire`), so converting it to the schema emits only the
// checks and links the reader didn't do.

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
  B_history,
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
  const valid = type !== null && typeof type === "object" ? Number.isInteger(type.length) && type.length >= 0 : Object.hasOwn(widths, type) || type === "f32" || type === "f64";
  if (!valid) {
    return panic(`Invalid Borsh type ${stringify(type)}. Expected an integer or float type name, such as "u64", or { length } for a fixed-size array`);
  }
  const mut = copySchema(schema);
  mut.borshType = type;
  return mut;
};

// What the wire holds. `w` is an integer's bit width (negative signed), 32 or
// 64 for a float (`f`), `n` a fixed length.
type Node =
  | { k: 0; w: number; big: boolean } // integer
  | { k: 1; w: number } // float
  | { k: 2 } // bool
  | { k: 3 } // string
  | { k: 4; n?: number } // bytes
  | { k: 5; v: unknown } // unit: a literal, zero bytes
  | { k: 6; item: Node; n?: number } // Vec<T> or [T; N]
  | { k: 7; items: Node[] } // tuple
  | { k: 8; keys: string[]; fields: Node[] } // struct
  | { k: 9; value: Node } // HashMap<String, V>
  | { k: 10; some: Node; none: unknown } // Option<T>
  | { k: 11; members: Node[]; tests: MemberCondition[]; tags: number[] | undefined } // enum
  | { k: 12; ref: Internal }; // a recursive schema's definition

type MemberCondition = (x: string) => string;

// A recursive definition is followed once: reached again, it adds no bytes
// beyond what the first visit counts. One still being planned counts as
// taking bytes, since what makes it take none, `[Self; 0]`, needs no follow.
const encodesToNothing = (node: Node, seen = new Set<Internal>()): boolean =>
  node.k === 5 ||
  ((node.k === 4 || node.k === 6) && node.n === 0) ||
  (node.k === 6 && node.n !== U && encodesToNothing(node.item, seen)) ||
  (node.k === 7 && node.items.every((item) => encodesToNothing(item, seen))) ||
  (node.k === 8 && node.fields.every((field) => encodesToNothing(field, seen))) ||
  (node.k === 12 && (seen.has(node.ref) || (!planning.has(node.ref.definition!()!) && (seen.add(node.ref), encodesToNothing(plan(node.ref.definition!()!).node, seen)))));

const literalSource = (value: unknown): string => (typeof value === "bigint" ? `${value}n` : value === U ? "void 0" : Number.isNaN(value) ? "NaN" : JSON.stringify(value));

const sameLiteral = (x: string, value: unknown): string => (Number.isNaN(value) ? `${x}!==${x}` : `${x}===${literalSource(value)}`);

const isObject = (x: string): string => `typeof ${x}==="object"&&${x}!==null`;

type Plan = { node: Node; wire: Internal };
const plans = /* @__PURE__ */ new WeakMap<Internal, Plan>();

const unchecked = (schema: Internal): Internal => {
  const mut = copySchema(schema);
  delete mut.refiner;
  delete mut.inputRefiner;
  delete mut.to;
  delete mut.parser;
  delete mut.serializer;
  return mut;
};

// Definitions whose plan is being built: a ref back to one is followed when
// it has its plan, not while it is building it.
const planning = /* @__PURE__ */ new Set<Internal>();

const plan = (schema: Internal): Plan => {
  let found = plans.get(schema);
  if (found === U) {
    planning.add(schema);
    try {
      plans.set(schema, (found = planOf(schema)));
    } finally {
      planning.delete(schema);
    }
  }
  return found;
};

// The schema itself when nothing under it checks or converts, so a decode
// hands what it read on as it is; otherwise a copy without the checks and
// links, which converting to the schema then runs.
const wired = (schema: Internal, children: [Plan, Internal][], rebuild: (mut: Internal) => void): Internal => {
  if (schema.refiner === U && schema.inputRefiner === U && schema.to === U && children.every(([child, of]) => child.wire === of)) return schema;
  const mut = unchecked(schema);
  rebuild(mut);
  return mut;
};

const leaf = (schema: Internal, node: Node): Plan => ({ node, wire: wired(schema, [], () => {}) });

// An integer whose wire type holds values the schema doesn't is handed on as a
// plain number, so the schema's own check runs: S.int32 as u32, a literal.
const holds = (schema: Internal, node: Node & { k: 0 | 1 }): boolean =>
  !isLiteral(schema) &&
  schema.type !== anyOfTag &&
  (node.k === 1 ? schema.format === U : schema.format === "int32" ? Math.abs(node.w) <= 16 || node.w === -32 : schema.format === "port" ? node.w === 8 || node.w === 16 : true);

const integer = (schema: Internal, node: Node & { k: 0 | 1 }): Plan =>
  holds(schema, node) ? leaf(schema, node) : { node, wire: node.k === 0 && node.big ? bigint : float };

const planOf = (schema: Internal): Plan => {
  const type = schema.borshType as BorshType | undefined;
  // Thrown as the reason alone, which `planned` reports where the operation is.
  const fail = (why: string): never => {
    throw `S.borsh can't encode ${inputExpression(schema)}${why}`;
  };
  const tag = schema.type;
  // A JSON document has no Borsh layout, as it has no protobuf message.
  if (schema.flags & 16) fail(". JSON has no Borsh layout; give the value a schema of its own");
  if (typeof type === objectTag) {
    const length = (type as { length: number }).length;
    if (tag === arrayTag && typeof schema.additionalItems === objectTag && !schema.items!.length) {
      const item = plan(schema.additionalItems as Internal);
      return { node: { k: 6, item: item.node, n: length }, wire: wired(schema, [[item, schema.additionalItems as Internal]], (mut) => (mut.additionalItems = item.wire)) };
    }
    if (tag === instanceTag && schema.class === Uint8Array) return leaf(schema, { k: 4, n: length });
    return fail(" as a fixed-size array. Use { length } with S.array or S.uint8Array");
  }
  if (isLiteral(schema)) {
    if (type !== U) {
      if (tag !== numberTag && tag !== bigintTag) fail(` as ${type}`);
      return integer(schema, number(schema, type as string, fail));
    }
    // Generated code spells the literal, and a symbol or function has no
    // spelling, nor a value bytes could stand for.
    if (typeof schema.const === "symbol" || typeof schema.const === "function") fail(". A symbol or function has no Borsh form");
    return leaf(schema, { k: 5, v: schema.const });
  }
  if (tag === numberTag || tag === bigintTag) {
    return integer(schema, number(schema, (type as string | undefined) ?? (tag === bigintTag || schema.format === "integer" ? "i64" : schema.format === "int32" ? "i32" : schema.format === "port" ? "u16" : "f64"), fail));
  }
  // A struct or tuple with "u8" is an enum of one variant, which S.union
  // can't spell: a union of one member is that member.
  if (type === "u8" && (tag === objectTag || tag === arrayTag)) {
    const variant = copySchema(schema);
    delete variant.borshType;
    const { node, wire } = plan(variant);
    return { node: { k: 11, members: [node], tests: [() => "true"], tags: [discriminant(schema, fail)] }, wire: wire === variant ? schema : wire };
  }
  if (type !== U && tag !== anyOfTag) fail(` as ${type}`);
  if (tag === stringTag) return leaf(schema, { k: 3 });
  if (tag === booleanTag) return leaf(schema, { k: 2 });
  if (tag === instanceTag && schema.class === Uint8Array) return leaf(schema, { k: 4 });
  if (tag === refTag) return { node: { k: 12, ref: schema }, wire: schema };
  if (tag === arrayTag) {
    if (typeof schema.additionalItems === objectTag) {
      const item = plan(schema.additionalItems as Internal);
      if (encodesToNothing(item.node)) fail(". Its items encode to no bytes, so its length can't be read back");
      return { node: { k: 6, item: item.node }, wire: wired(schema, [[item, schema.additionalItems as Internal]], (mut) => (mut.additionalItems = item.wire)) };
    }
    const items = schema.items!.map(plan);
    return {
      node: { k: 7, items: items.map((item) => item.node) },
      wire: wired(schema, items.map((item, idx) => [item, schema.items![idx]!]), (mut) => (mut.items = items.map((item) => item.wire))),
    };
  }
  if (tag === objectTag) {
    if (typeof schema.additionalItems === objectTag) {
      if (Object.keys(schema.properties!).length) fail(". A record with fixed keys has no Borsh type");
      const value = plan(schema.additionalItems as Internal);
      return { node: { k: 9, value: value.node }, wire: wired(schema, [[value, schema.additionalItems as Internal]], (mut) => (mut.additionalItems = value.wire)) };
    }
    const keys = Object.keys(schema.properties!);
    const fields = keys.map((key) => plan(schema.properties![key]!));
    return {
      node: { k: 8, keys, fields: fields.map((field) => field.node) },
      wire: wired(schema, fields.map((field, idx) => [field, schema.properties![keys[idx]!]!]), (mut) => {
        mut.properties = Object.create(null);
        keys.forEach((key, idx) => (mut.properties![key] = fields[idx]!.wire));
      }),
    };
  }
  if (tag === anyOfTag) {
    const anyOf = schema.anyOf!;
    // With "u8", the tag is each member's number literal, the discriminant
    // `#[borsh(use_discriminant = true)]` writes: the member itself, or the one
    // an object or tuple holds.
    let tags: number[] | undefined;
    if (type !== U) {
      if (type !== "u8") {
        if (!anyOf.every((member) => isLiteral(member) && (member.type === numberTag || member.type === bigintTag))) fail(` as ${type}. An enum's discriminant is a u8`);
        if (!anyOf.every((member) => member.type === anyOf[0]!.type)) fail(` as ${type}. Use only numbers or only bigints`);
        return integer(schema, number(schema, type as string, fail));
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
    const members = (union: Internal, plans: Plan[]): Internal =>
      union.refiner === U && union.inputRefiner === U && union.to === U && plans.every((member, idx) => member.wire === union.anyOf![idx]) ? union : unknown;
    // Nothing but the empty value: the unit it always is.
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
      const some = plan(inner).node;
      if (holdsNone(some, none[0]!.const)) fail(`. Its Some can be ${String(none[0]!.const)} itself, which reads back as its None. Use S.nullable for one of the two levels`);
      return { node: { k: 10, some, none: none[0]!.const }, wire: members(schema, anyOf.map(plan)) };
    }
    if (anyOf.length > 256) fail(". An enum has at most 256 variants");
    const plans = anyOf.map(plan);
    return { node: { k: 11, members: plans.map((member) => member.node), tests: testsOf(anyOf, fail), tags }, wire: members(schema, plans) };
  }
  return fail("");
};

// Whether a value of the node can be `none`, which an Option holding it
// would write as Some and read back as its own None.
const holdsNone = (node: Node, none: unknown, seen = new Set<Internal>()): boolean =>
  (node.k === 5 && node.v === none) ||
  (node.k === 10 && (node.none === none || holdsNone(node.some, none, seen))) ||
  (node.k === 11 && node.members.some((member) => holdsNone(member, none, seen))) ||
  (node.k === 12 && !seen.has(node.ref) && !planning.has(node.ref.definition!()!) && (seen.add(node.ref), holdsNone(plan(node.ref.definition!()!).node, none, seen)));

const discriminant = (member: Internal, fail: (why: string) => never): number => {
  const numbers = isLiteral(member) ? [member.const] : Object.values(shapeOf(member).literals).filter((value) => typeof value === "number");
  const tag = numbers[0] as number;
  if (numbers.length !== 1 || !Number.isInteger(tag) || tag < 0 || tag > 255) fail(`. With "u8", each member needs one number literal from 0 to 255 as its discriminant`);
  return tag;
};

const number = (schema: Internal, type: string, fail: (why: string) => never): Node & { k: 0 | 1 } => {
  const big = schema.type === bigintTag || !!schema.anyOf?.every((member) => member.type === bigintTag);
  if (type === "f32" || type === "f64") {
    if (big) fail(` as ${type}`);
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
  const entries = tag === objectTag && typeof member.additionalItems !== objectTag ? member.properties : tag === arrayTag && typeof member.additionalItems !== objectTag ? member.items : U;
  if (entries !== U) for (const key in entries) if (isLiteral((entries as Record<string, Internal>)[key]!)) literals[key] = (entries as Record<string, Internal>)[key]!.const;
  const kind =
    tag === objectTag ? (typeof member.additionalItems === objectTag ? "record" : "object")
    : tag === arrayTag ? (typeof member.additionalItems === objectTag ? "array" : `tuple${member.items!.length}`)
    : tag === instanceTag ? "bytes"
    : tag === numberTag || tag === stringTag || tag === booleanTag || tag === bigintTag ? tag
    : "ref";
  return { kind, literals };
};

const kindTest = (kind: string, x: string): string =>
  kind === "object" || kind === "record" ? `${isObject(x)}&&!Array.isArray(${x})&&!(${x} instanceof Uint8Array)`
  : kind === "array" ? `Array.isArray(${x})`
  : kind.startsWith("tuple") ? `Array.isArray(${x})&&${x}.length===${kind.slice(5)}`
  : kind === "bytes" ? `${x} instanceof Uint8Array`
  : `typeof ${x}==="${kind}"`;

// Kinds a value of one can also be a value of.
const family = (kind: string): string => (kind === "record" ? "object" : kind.startsWith("tuple") ? "array" : kind);

// Whether some value fits both members, which then need a literal at a key
// both hold to tell them apart. A literal fits a member of its own type.
const overlaps = (a: Shape, b: Shape): boolean =>
  a.kind === "literal" ? (b.kind === "literal" ? Object.is(a.literal, b.literal) : a.literal !== null && typeof a.literal === b.kind)
  : b.kind === "literal" ? overlaps(b, a)
  : family(a.kind) === family(b.kind) && (a.kind === b.kind || !a.kind.startsWith("tuple") || !b.kind.startsWith("tuple"));

// A member is tested by its kind, then the literals that tell it from the
// members it overlaps. Two members nothing tells apart would write as
// whichever comes first, and the bytes of the other would read back as a
// value that writes differently.
const testsOf = (members: Internal[], fail: (why: string) => never): MemberCondition[] => {
  const shapes = members.map(shapeOf);
  return shapes.map((shape, idx) => {
    if (shape.kind === "ref") fail(`. Member ${idx}, a union or S.recursive schema, can't be told from the others. Hold it in an object with a literal beside it`);
    const keys = new Set<string>();
    shapes.forEach((other, otherIdx) => {
      if (otherIdx === idx || !overlaps(shape, other)) return;
      const told = Object.keys(shape.literals).filter((key) => key in other.literals && !Object.is(other.literals[key], shape.literals[key]));
      if (!told.length) fail(`. Members ${Math.min(idx, otherIdx)} and ${Math.max(idx, otherIdx)} can't be told apart. Give each a literal, such as kind: "a", beside the value it holds`);
      keys.add(told[0]!);
    });
    if (shape.kind === "literal") return (x) => sameLiteral(x, shape.literal);
    return (x) => {
      let test = kindTest(shape.kind, x);
      keys.forEach((key) => (test += `&&${sameLiteral(`${x}[${JSON.stringify(key)}]`, shape.literals[key])}`));
      return test;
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

const at = (x: unknown, key: string | number): unknown => {
  if (isFailure(x)) x.path = [key, ...x.path];
  return x;
};

const textDecoder = /* @__PURE__ */ new TextDecoder("utf-8", { fatal: true, ignoreBOM: true });

// Read helpers the compiled reader calls. Short ASCII is read in place: a
// TextDecoder call costs more than the loop below for the strings a Borsh
// message mostly holds.
const readHelpers = {
  T: (): never => fail("Unexpected length of input"),
  E: (type: string, value: unknown): never => expected(type, value),
  F: fail,
  at,
  S: (b: Uint8Array, start: number, end: number): string => {
    if (end - start < 32) {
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

type Gen = { vars: string[]; fns: string; refs: Map<Internal, string>; seq: number; view: boolean };

const local = (g: Gen, vars: string[]): string => {
  const name = `v${g.seq++}`;
  vars.push(name);
  return name;
};

const fixed = (need: number, read: (at: string) => string): string => `(p+${need}>n&&T(),p+=${need},${read(`p-${need}`)})`;

const readInt = (g: Gen, w: number, big: boolean, vars: string[]): string => {
  const bits = Math.abs(w);
  const signed = w < 0;
  if (bits <= 32 && !big) {
    if (bits === 8) return signed ? `((p<n||T(),b[p++])<<24>>24)` : `(p<n||T(),b[p++])`;
    if (bits === 16) return fixed(2, (o) => (signed ? `(b[${o}]|b[${o}+1]<<8)<<16>>16` : `b[${o}]|b[${o}+1]<<8`));
    return fixed(4, (o) => `(b[${o}]|b[${o}+1]<<8|b[${o}+2]<<16|b[${o}+3]<<24)${signed ? "|0" : ">>>0"}`);
  }
  g.view = true;
  if (bits <= 32) return `BigInt(${readInt(g, w, false, vars)})`;
  if (bits === 64) {
    const get = (o: string) => `d.get${signed ? "BigInt64" : "BigUint64"}(${o},true)`;
    if (big) return fixed(8, get);
    const t = local(g, vars);
    return fixed(8, (o) => `${t}=Number(${get(o)}),Number.isSafeInteger(${t})||F("Expected a safe integer, received "+${get(o)}),${t}`);
  }
  return fixed(16, (o) => {
    const value = `d.getBigUint64(${o},true)|d.getBigUint64(${o}+8,true)<<64n`;
    return signed ? `BigInt.asIntN(128,${value})` : value;
  });
};

const readInto = (g: Gen, node: Node, dest: string, vars: string[]): string => {
  switch (node.k) {
    case 0:
      return `${dest}=${readInt(g, node.w, node.big, vars)};`;
    case 1:
      g.view = true;
      return `${dest}=${fixed(node.w / 8, (o) => `d.getFloat${node.w}(${o},true)`)};${dest}!==${dest}&&F("For portability reasons we do not allow to deserialize NaNs");`;
    case 2:
      return `${dest}=(p<n||T(),b[p++]);${dest}>1&&F("Invalid bool representation: "+${dest});${dest}=${dest}===1;`;
    case 3: {
      const l = local(g, vars);
      return `${l}=${readInt(g, 32, false, vars)};p+${l}>n&&T();${dest}=S(b,p,p+=${l});`;
    }
    case 4: {
      if (node.n !== U) return `p+${node.n}>n&&T();${dest}=b.slice(p,p+=${node.n});`;
      const l = local(g, vars);
      return `${l}=${readInt(g, 32, false, vars)};p+${l}>n&&T();${dest}=b.slice(p,p+=${l});`;
    }
    case 5:
      return `${dest}=${literalSource(node.v)};`;
    case 6: {
      const l = local(g, vars);
      const i = local(g, vars);
      const item = local(g, vars);
      // Every item takes a byte at least, so a length beyond what is left
      // fails before it allocates.
      const length = node.n === U ? `${l}=${readInt(g, 32, false, vars)};${l}>n-p&&T();` : `${l}=${node.n};`;
      return `${length}${dest}=new Array(${l});for(${i}=0;${i}<${l};${i}++){try{${readInto(g, node.item, item, vars)}}catch(x){throw at(x,${i})}${dest}[${i}]=${item}}`;
    }
    case 7: {
      const items = node.items.map(() => local(g, vars));
      return `${node.items.map((item, idx) => `try{${readInto(g, item, items[idx]!, vars)}}catch(x){throw at(x,${idx})}`).join("")}${dest}=[${items.join(",")}];`;
    }
    case 8: {
      const fields = node.fields.map(() => local(g, vars));
      return `${node.fields.map((field, idx) => `try{${readInto(g, field, fields[idx]!, vars)}}catch(x){throw at(x,${JSON.stringify(node.keys[idx])})}`).join("")}${dest}={${node.keys.map((key, idx) => `${key === "__proto__" ? `[${JSON.stringify(key)}]` : JSON.stringify(key)}:${fields[idx]}`).join(",")}};`;
    }
    case 9: {
      const [l, i, start, end, prevStart, prevEnd, key, value] = [0, 0, 0, 0, 0, 0, 0, 0].map(() => local(g, vars)) as [string, string, string, string, string, string, string, string];
      return `${l}=${readInt(g, 32, false, vars)};${l}>n-p&&T();${dest}={};${prevStart}=-1;for(${i}=0;${i}<${l};${i}++){${key}=${readInt(g, 32, false, vars)};p+${key}>n&&T();${start}=p;${end}=p+=${key};${prevStart}<0||O(b,${prevStart},${prevEnd},${start},${end});${prevStart}=${start};${prevEnd}=${end};${key}=S(b,${start},${end});try{${readInto(g, node.value, value, vars)}}catch(x){throw at(x,${key})}${key}==="__proto__"?Object.defineProperty(${dest},${key},{value:${value},enumerable:true,writable:true,configurable:true}):${dest}[${key}]=${value}}`;
    }
    case 10: {
      const tag = local(g, vars);
      return `${tag}=(p<n||T(),b[p++]);if(${tag}===0)${dest}=${literalSource(node.none)};else if(${tag}===1){${readInto(g, node.some, dest, vars)}}else F("Invalid Option representation: "+${tag}+". The first byte must be 0 or 1");`;
    }
    case 11: {
      const tag = local(g, vars);
      return `${tag}=(p<n||T(),b[p++]);switch(${tag}){${node.members.map((member, idx) => `case ${node.tags?.[idx] ?? idx}:{${readInto(g, member, dest, vars)}break}`).join("")}default:F("Unexpected variant tag: "+${tag})}`;
    }
    case 12:
      return `${dest}=${refFn(g, node.ref, "r", readFn)}();`;
  }
};

// A recursive schema's definition compiles once, as a function of its own:
// its locals are its own, since a value of it nests inside another.
const refFn = (g: Gen, ref: Internal, prefix: string, body: (g: Gen, node: Node) => string): string => {
  const definition = ref.definition!()!;
  let name = g.refs.get(definition);
  if (name === U) {
    g.refs.set(definition, (name = `${prefix}${g.refs.size}`));
    // Built before it is appended: a definition it holds appends its own.
    const fn = body(g, plan(definition).node).replace("function", `function ${name}`);
    g.fns += fn;
  }
  return name;
};

// Recursion is bounded, so a hostile message runs out of depth rather than
// the stack.
const readFn = (g: Gen, node: Node): string => {
  const vars: string[] = [];
  const code = readInto(g, node, "o", vars);
  return `function(){if(++h>1000)F("Nesting too deep");let o${vars.map((v) => `,${v}`).join("")};${code}h--;return o}`;
};

type Reader = (bytes: Uint8Array) => unknown;
const readers = /* @__PURE__ */ new WeakMap<Node, Reader>();

const reader = (node: Node): Reader => {
  let found = readers.get(node);
  if (found === U) {
    const g: Gen = { vars: [], fns: "", refs: new Map(), seq: 0, view: false };
    const code = readInto(g, node, "o", g.vars);
    const view = g.view ? "d=new DataView(i.buffer,i.byteOffset,i.byteLength);" : "";
    const body = `let b,p,n,d,h;${g.fns}return function(i){let o${g.vars.map((v) => `,${v}`).join("")};i instanceof Uint8Array||E("Uint8Array",i);b=i;p=0;n=i.length;h=0;${view}${code}p<n&&F("Not all bytes read");return o}`;
    found = new Function(...Object.keys(readHelpers), body)(...Object.values(readHelpers)) as Reader;
    readers.set(node, found);
  }
  return found;
};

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

const expected = (type: string, value: unknown): never => fail(`Expected ${type}, received ${stringify(value)}`);

// UTF-8 straight into the buffer, with room for 3 bytes a UTF-16 unit made
// sure of first. A lone surrogate has no UTF-8 form, and a Rust String can't
// hold one.
const writeString = (s: Sink, p: number, value: string): number => {
  const length = value.length;
  if (p + 4 + length * 3 > s.b.length) grow(s, p, 4 + length * 3);
  const b = s.b;
  let q = p + 4;
  for (let i = 0; i < length; i++) {
    let c = value.charCodeAt(i);
    if (c < 128) b[q++] = c;
    else if (c < 2048) {
      b[q++] = 192 | (c >> 6);
      b[q++] = 128 | (c & 63);
    } else {
      if (c >= 0xd800 && c < 0xe000) {
        const next = value.charCodeAt(i + 1);
        if (c >= 0xdc00 || !(next >= 0xdc00 && next < 0xe000)) return expected("string without lone surrogates", value);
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

const typeName = (node: Node & { k: 0 }): string => `${node.w < 0 ? "i" : "u"}${Math.abs(node.w)}`;

const room = (need: number | string): string => `p+${need}>b.length&&(G(s,p,${need}),b=s.b,d=s.d);`;

const writeInt = (w: number, big: boolean, x: string): string => {
  const bits = Math.abs(w);
  if (bits <= 32) {
    const v = big ? `Number(BigInt.asIntN(32,${x}))` : x;
    let code = room(bits / 8) + `b[p++]=${v};`;
    for (let shift = 8; shift < bits; shift += 8) code += `b[p++]=${v}>>${shift};`;
    return code;
  }
  const v = big ? x : `BigInt(${x})`;
  if (bits === 64) return `${room(8)}d.setBigUint64(p,${v},true);p+=8;`;
  return `${room(16)}d.setBigUint64(p,${v},true);d.setBigUint64(p+8,${v}>>64n,true);p+=16;`;
};

// Writes the value in `x`, checking it is what the wire needs: an encode
// trusts its input's type, and a value of another would write bytes that read
// back as something else.
const writeFrom = (g: Gen, node: Node, x: string, vars: string[]): string => {
  switch (node.k) {
    case 0: {
      const [min, max] = intRange(node.w, node.big);
      const check = node.big ? `typeof ${x}!=="bigint"||${x}<${min}||${x}>${max}` : `typeof ${x}!=="number"||!(${x}%1===0&&${x}>=${min}&&${x}<=${max})`;
      return `(${check})&&E("${typeName(node)}",${x});${writeInt(node.w, node.big, x)}`;
    }
    case 1:
      return `(typeof ${x}!=="number"||${x}!==${x}${node.w === 32 ? `||!f32(${x})` : ""})&&E("f${node.w}",${x});${room(node.w / 8)}d.setFloat${node.w}(p,${x},true);p+=${node.w / 8};`;
    case 2:
      return `typeof ${x}!=="boolean"&&E("bool",${x});${room(1)}b[p++]=${x}?1:0;`;
    case 3:
      return `typeof ${x}!=="string"&&E("string",${x});p=W(s,p,${x});b=s.b;d=s.d;`;
    case 4:
      return `${x} instanceof Uint8Array${node.n !== U ? `&&${x}.length===${node.n}` : ""}||E("${node.n !== U ? `[u8; ${node.n}]` : "Uint8Array"}",${x});${room(`${x}.length+4`)}${node.n !== U ? "" : writeInt(32, false, `${x}.length`)}b.set(${x},p);p+=${x}.length;`;
    case 5:
      return `${sameLiteral(x, node.v)}||E(${JSON.stringify(literalSource(node.v))},${x});`;
    case 6: {
      const i = local(g, vars);
      const item = local(g, vars);
      return `Array.isArray(${x})${node.n !== U ? `&&${x}.length===${node.n}` : ""}||E("${node.n !== U ? `array of ${node.n}` : "array"}",${x});${node.n !== U ? "" : `${x}.length>4294967295&&E("array of at most 4294967295 items",${x});${writeInt(32, false, `${x}.length`)}`}for(${i}=0;${i}<${x}.length;${i}++){${item}=${x}[${i}];try{${writeFrom(g, node.item, item, vars)}}catch(e){throw at(e,${i})}}`;
    }
    case 7: {
      const item = local(g, vars);
      return `Array.isArray(${x})&&${x}.length===${node.items.length}||E("tuple of ${node.items.length}",${x});${node.items.map((child, idx) => `${item}=${x}[${idx}];try{${writeFrom(g, child, item, vars)}}catch(e){throw at(e,${idx})}`).join("")}`;
    }
    case 8: {
      const field = local(g, vars);
      return `${isObject(x)}||E("object",${x});${node.fields.map((child, idx) => `${field}=${x}[${JSON.stringify(node.keys[idx])}];try{${writeFrom(g, child, field, vars)}}catch(e){throw at(e,${JSON.stringify(node.keys[idx])})}`).join("")}`;
    }
    case 9: {
      const [keys, i, key, value] = [0, 0, 0, 0].map(() => local(g, vars)) as [string, string, string, string];
      return `${isObject(x)}||E("object",${x});${keys}=Object.keys(${x}).sort(K);${writeInt(32, false, `${keys}.length`)}for(${i}=0;${i}<${keys}.length;${i}++){${key}=${keys}[${i}];p=W(s,p,${key});b=s.b;d=s.d;${value}=${x}[${key}];try{${writeFrom(g, node.value, value, vars)}}catch(e){throw at(e,${key})}}`;
    }
    case 10:
      return `if(${sameLiteral(x, node.none)}){${room(1)}b[p++]=0}else{${room(1)}b[p++]=1;${writeFrom(g, node.some, x, vars)}}`;
    case 11:
      return `${node.members.map((member, idx) => `if(${node.tests[idx]!(x)}){${room(1)}b[p++]=${node.tags?.[idx] ?? idx};${writeFrom(g, member, x, vars)}}else `).join("")}E("one of the enum's members",${x});`;
    case 12:
      return `${refFn(g, node.ref, "w", writeFn)}(${x});`;
  }
};

const writeFn = (g: Gen, node: Node): string => {
  const vars: string[] = [];
  const code = writeFrom(g, node, "x", vars);
  return `function(x){if(++h>1000)F("Nesting too deep");let ${["_", ...vars].join(",")};${code}h--}`;
};

type Writer = (value: unknown) => Uint8Array;
const writers = /* @__PURE__ */ new WeakMap<Node, Writer>();

const writer = (node: Node): Writer => {
  let found = writers.get(node);
  if (found === U) {
    const g: Gen = { vars: [], fns: "", refs: new Map(), seq: 0, view: true };
    const code = writeFrom(g, node, "x", g.vars);
    // `p`, `b`, `d` and `h` are the cursor, buffer, its view and the nesting
    // depth, shared with the functions of recursive definitions; a nested
    // write saves them. Writing stops at the depth reading does.
    const body = `let p,b,d,h;${g.fns}return function(x){let ${["_", ...g.vars].join(",")},t=s,q=p,c=b,a=d,k=h,o;if(s.busy||s.b.length-s.base<1024||s.b.length>8192)s.busy?s=N():Object.assign(s,N());s.busy=true;o=p=s.base;b=s.b;d=s.d;h=0;try{${code}s.base=p;return b.subarray(o,p)}finally{s.busy=false;s=t;p=q;b=c;d=a;h=k}}`;
    found = new Function(...Object.keys(writeHelpers), body)(...Object.values(writeHelpers)) as Writer;
    writers.set(node, found);
  }
  return found;
};

const guarded = (input: Val, output: Val, code: string): string => {
  const foreign = B_conversionFail(input, output.e);
  let site: object | undefined;
  const failure = B_fail(
    output,
    (x: unknown, path?: Path) => {
      if (!isFailure(x)) return foreign(x, path);
      Object.setPrototypeOf(x, (site ??= conversionSite(input.s, output.e)));
      x.path = pathConcat(path ?? compilePath(input.path), x.path);
      return x as never;
    },
    "x",
  );
  return `try{${code}}catch(x){${failure}}`;
};

const planned = (input: Val, schema: Internal): Plan | undefined => {
  try {
    return plan(schema);
  } catch (reason) {
    if (typeof reason !== "string") throw reason;
    return B_invalidOperation(input, reason);
  }
};

const leaves = (schema: Internal): number => (schema.anyOf ? schema.anyOf.reduce((count, member) => count + leaves(member), 0) : 1);

const isBytes = (schema: Internal): boolean =>
  schema.class === Uint8Array || (schema.class as Function).prototype instanceof Uint8Array;

const borshDecoder = (input: Val): Val => {
  const sourceTagFlag = tagFlags[input.s.type]!;
  if (sourceTagFlag & 1) return instanceDecoder(input);
  // The value reaches the writer as the input side of the reverse of what it
  // converts from, which is the schema a decode of the same bytes reads: the
  // val's own schema is what the conversion rebuilt, without `S.borshType`.
  // A union reaches it member by member, and the writer picks the member again.
  // A union another union converted into on the way carries the link only on
  // its members, so each schema's links are followed too.
  const links: Internal[] = [];
  let document: Internal | undefined;
  B_history(input, (val) => {
    if (val.e === input.e && val.s.flags & 16) document = val.s;
    for (let schema: Internal | undefined = val.e; schema !== U && schema !== input.e; schema = schema.to) {
      if (schema.to === input.e) links.push(schema);
    }
  });
  const unions = links.filter((link) => link.type === anyOfTag);
  // The outermost union, which holds the most members: an Option of an enum
  // is one union around another.
  // A JSON document converting into S.borsh reaches it member by member, a
  // field of one too, and planning the document refuses it.
  const from = document ?? links.find((link) => link.flags & 16) ?? (unions.length ? unions.reduce((best, union) => (leaves(union) > leaves(best) ? union : best)) : links[0]);
  if (from?.type !== anyOfTag && sourceTagFlag & 8192) {
    if (!isBytes(input.s)) return B_unsupportedDecode(input, input.s, input.e);
    return (from ?? input.s).borshType !== U ? fixedBytes(input, from ?? input.s) : B_refine(input, input.e);
  }
  let source = input.s;
  if (from !== U) {
    const own = copySchema(from);
    delete own.to;
    source = reverse(own);
  }
  const { node } = planned(input, source)!;
  const out = B_varWithoutAllocation(input.g);
  const output = B_next(input, out, input.e, input.e);
  output.v = _var;
  output.cp = B_let(input.g, out) + guarded(input, output, `${out}=${B_embed(input, writer(node))}(${input.v()})`);
  output.io = true;
  return output;
};

const fixedBytes = (input: Val, schema: Internal): Val =>
  B_invalidOperation(input, `S.borsh can't encode ${inputExpression(schema)} with { length }. A Uint8Array beside S.borsh is the bytes themselves, so hold it in a struct or tuple`);

const borshEncoder = (input: Val, target: Internal): Val => {
  if (tagFlags[target.type]! & 8192) return target.borshType !== U ? fixedBytes(input, target) : input;
  // Bytes beside S.borsh are its own, so a union of them and anything else
  // can't be written back: the value side refuses it as ambiguous.
  if (target.anyOf?.some((member) => tagFlags[member.type]! & 8192 && isBytes(member))) {
    return B_invalidOperation(input, `S.borsh can't encode ${inputExpression(target)}. A Uint8Array beside S.borsh is the bytes themselves, so hold it in a struct or tuple`);
  }
  const { node, wire } = planned(input, target)!;
  const out = B_varWithoutAllocation(input.g);
  const output = B_next(input, out, wire, target);
  output.v = _var;
  output.cp = B_let(input.g, out) + guarded(input, output, `${out}=${B_embed(input, reader(node))}(${input.v()})`);
  return output;
};

export const borsh: Internal = /* @__PURE__ */ initSchema(instanceTag, borshDecoder, (schema) => {
  schema.class = Uint8Array;
  schema.encoder = borshEncoder;
  schema.flags = 65536;
});

