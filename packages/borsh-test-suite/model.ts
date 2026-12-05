// A Borsh type drawn at random, and how each implementation spells it: the
// Sury schema, the borsh-js schema and the Rust type. Values are drawn as the
// Sury schema reads them.

import { inspect } from "node:util";
import * as S from "sury";

export type Int = "u8" | "u16" | "u32" | "u64" | "u128" | "i8" | "i16" | "i32" | "i64" | "i128";
export type Field = [name: string, shape: Shape];
// never: read from a struct of its own shape and never written back, so no
// value is drawn as it, yet it is a variant like the others. into: read
// instead into variant `into`, the way a legacy shape reads into the current
// one, its very schema when `shared`, else one built alike, or with `other`
// a struct of its discriminant and a field no variant has, which holds none
// of the variant's own fields, so no conversion reaches the variant from it.
export type Variant = { name: string; fields?: Field[]; never?: boolean; into?: { idx: number; shared: boolean; other?: boolean } };
export type Shape =
  | { t: "int"; w: Int; big: boolean; link?: boolean } // link: converted with S.to after the wire type
  | { t: "float"; w: 32 | 64 }
  | { t: "lits"; w: Int | "f32" | "f64"; values: unknown[] } // number or bigint literals with a width
  | { t: "bool" }
  | { t: "string"; refined?: boolean }
  | { t: "bytes"; n?: number }
  | { t: "unit" }
  | { t: "vec"; item: Shape; n?: number }
  | { t: "tuple"; items: Shape[] }
  | { t: "struct"; fields: Field[] }
  | { t: "option"; some: Shape; swap?: boolean } // swap: null on the wire side, undefined after S.to
  // described: kept whole by its meta. dflt: S.optional over it with a default,
  // a value or a callback, reversed: the default's output, which is the enum.
  // out: reversed, so the bytes are what its never variant outputs.
  | { t: "enum"; variants: Variant[]; tags?: number[]; refined?: boolean; described?: boolean; dflt?: { value: unknown; lazy: boolean }; out?: boolean }
  | { t: "map"; value: Shape }
  | { t: "rec"; value: Shape }; // S.recursive: { value, next?: itself }

export type Random = { int: (max: number) => number; pick: <T>(items: readonly T[]) => T; chance: (p: number) => boolean };

export const random = (seed: number): Random => {
  let state = seed >>> 0 || 1;
  const next = (): number => {
    state = (state + 0x6d2b79f5) >>> 0;
    let t = state;
    t = Math.imul(t ^ (t >>> 15), t | 1);
    t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
  return { int: (max) => Math.floor(next() * max), pick: (items) => items[Math.floor(next() * items.length)]!, chance: (p) => next() < p };
};

const ints: Int[] = ["u8", "u16", "u32", "u64", "u128", "i8", "i16", "i32", "i64", "i128"];
const bitsOf = (w: Int): number => Number(w.slice(1));

// Bytes beside S.borsh are the bytes themselves, so a top-level Vec<u8>, or
// an Option of one, sits in a tuple.
export const bareBytes = (shape: Shape): boolean => shape.t === "bytes" || (shape.t === "option" && bareBytes(shape.some));

// Rust has no literal types, so the oracle can't spell a shape holding one.
export const holdsLiterals = (shape: Shape): boolean =>
  shape.t === "lits" ||
  ((shape.t === "vec" || shape.t === "map" || shape.t === "rec") && holdsLiterals(shape.t === "vec" ? shape.item : shape.value)) ||
  (shape.t === "tuple" && shape.items.some(holdsLiterals)) ||
  (shape.t === "struct" && shape.fields.some(([, field]) => holdsLiterals(field))) ||
  (shape.t === "option" && holdsLiterals(shape.some)) ||
  (shape.t === "enum" && shape.variants.some((variant) => variant.fields?.some(([, field]) => holdsLiterals(field))));

// Bytes of a never variant are a value Sury reads and can't write back, so
// Rust, which spells it as any other, accepts what Sury refuses.
export const holdsNever = (shape: Shape): boolean =>
  ((shape.t === "vec" || shape.t === "map" || shape.t === "rec") && holdsNever(shape.t === "vec" ? shape.item : shape.value)) ||
  (shape.t === "tuple" && shape.items.some(holdsNever)) ||
  (shape.t === "struct" && shape.fields.some(([, field]) => holdsNever(field))) ||
  (shape.t === "option" && holdsNever(shape.some)) ||
  (shape.t === "enum" && shape.variants.some((variant) => variant.never || variant.fields?.some(([, field]) => holdsNever(field))));

const holds = (shape: Shape, test: (shape: Shape) => boolean): boolean =>
  test(shape) ||
  ((shape.t === "vec" || shape.t === "map" || shape.t === "rec") && holds(shape.t === "vec" ? shape.item : shape.value, test)) ||
  (shape.t === "tuple" && shape.items.some((item) => holds(item, test))) ||
  (shape.t === "struct" && shape.fields.some(([, field]) => holds(field, test))) ||
  (shape.t === "option" && holds(shape.some, test)) ||
  (shape.t === "enum" && shape.variants.some((variant) => variant.fields?.some(([, field]) => holds(field, test))));

// Bytes of a variant read into another are a second spelling of its values.
export const readsInto = (shape: Shape): boolean => holds(shape, (s) => s.t === "enum" && s.variants.some((variant) => variant.into));

// The value a decode reads back from the bytes of `v`: a variant read into
// another comes back as that one.
export const readBack = (shape: Shape, v: unknown): unknown => {
  const fields = (entries: Field[], object: Record<string, unknown>) => {
    const out = { ...object };
    for (const [name, field] of entries) out[name] = readBack(field, object[name]);
    return out;
  };
  switch (shape.t) {
    case "vec":
      return (v as unknown[]).map((item) => readBack(shape.item, item));
    case "tuple":
      return (v as unknown[]).map((item, idx) => readBack(shape.items[idx]!, item));
    case "struct":
      return fields(shape.fields, v as Record<string, unknown>);
    case "option":
      if (v === undefined || v === null) return v;
      return readBack(shape.some.t === "option" && !shape.some.swap ? shape.some.some : shape.some, v);
    case "enum": {
      const kindOf = (idx: number) => (shape.tags ? shape.tags[idx] : shape.variants[idx]!.name);
      const idx = shape.variants.findIndex((_, at) => kindOf(at) === (typeof v === "object" ? (v as { kind: unknown }).kind : v));
      const variant = shape.variants[idx]!;
      if (!variant.fields) return v;
      const out = fields(variant.fields, v as Record<string, unknown>);
      if (variant.into) out.kind = kindOf(variant.into.idx);
      return out;
    }
    case "map": {
      const map = v as Record<string, unknown>;
      const copy: Record<string, unknown> = {};
      for (const key of Object.keys(map)) Object.defineProperty(copy, key, { value: readBack(shape.value, map[key]), enumerable: true, writable: true, configurable: true });
      return copy;
    }
    case "rec": {
      const node = v as { value: unknown; next?: unknown };
      return { ...node, value: readBack(shape.value, node.value), next: node.next === undefined ? undefined : readBack(shape, node.next) };
    }
    default:
      return v;
  }
};

// A never variant read into another's output, written from that output, is
// two variants of one value S.borsh can't tell apart, so it refuses them.
export const writesInto = (shape: Shape): boolean => holds(shape, (s) => s.t === "enum" && (!!s.out || !!s.dflt) && s.variants.some((variant) => variant.into));

// The enums held that write a variant read into a struct no variant is,
// which S.borsh refuses with no link to advise.
export const writesOther = (shape: Shape): Shape[] => {
  const found: Shape[] = [];
  holds(shape, (s) => s.t === "enum" && (!!s.out || !!s.dflt) && s.variants.some((variant) => variant.into?.other) && !found.push(s));
  return found;
};

// Holds a never variant whose bytes are what it reads, not what it outputs,
// as they are in an enum written from its output, reversed or under a default.
export const readsNever = (shape: Shape): boolean =>
  holdsNever(shape) && !holds(shape, (s) => s.t === "enum" && (!!s.out || !!s.dflt) && s.variants.some((variant) => variant.never));

// The shape with every never variant made plain, which writes its bytes.
export const withoutNever = (shape: Shape): Shape => {
  switch (shape.t) {
    case "vec":
      return { ...shape, item: withoutNever(shape.item) };
    case "tuple":
      return { ...shape, items: shape.items.map(withoutNever) };
    case "struct":
      return { ...shape, fields: shape.fields.map(([name, field]) => [name, withoutNever(field)]) };
    case "option":
      return { ...shape, some: withoutNever(shape.some) };
    case "map":
    case "rec":
      return { ...shape, value: withoutNever(shape.value) };
    case "enum":
      return { ...shape, variants: shape.variants.map(({ name, fields }) => ({ name, fields: fields?.map(([field, of]) => [field, withoutNever(of)]) })) };
    default:
      return shape;
  }
};

const refines = (shape: Shape): boolean => holds(shape, (s) => (s.t === "string" || s.t === "enum") && !!s.refined);

// linked: as `sury(shape, true)` spells it, where an enum linked through the
// one variant that writes is that variant alone.
export const zeroSized = (shape: Shape, linked?: boolean): boolean => {
  const inner = (s: Shape) => zeroSized(s, linked);
  const writers = shape.t === "enum" && linked && shape.out && shape.variants.some((variant) => variant.into && !variant.into.other) ? shape.variants.filter((variant) => !variant.into) : [];
  return (
    shape.t === "unit" ||
    (shape.t === "bytes" && shape.n === 0) ||
    (shape.t === "vec" && shape.n !== undefined && (shape.n === 0 || inner(shape.item))) ||
    (shape.t === "tuple" && shape.items.every(inner)) ||
    (shape.t === "struct" && shape.fields.every(([, field]) => inner(field))) ||
    (writers.length === 1 && (writers[0]!.fields ?? []).every(([, field]) => inner(field)))
  );
};

// A list whose items the advised link leaves encoding to no bytes, which
// S.borsh refuses as it would one drawn so.
export const linkedEmptyItems = (shape: Shape): boolean => holds(shape, (s) => s.t === "vec" && s.n === undefined && zeroSized(s.item, true));

// An enum written from its output whose never variant reads into another,
// drawn on purpose, as by chance the generator rarely draws one. other: into
// a struct no variant is.
export const legacyEnum = (r: Random, other: boolean): Shape => {
  for (;;) {
    const fields = Array.from({ length: 1 + r.int(2) }, (_, f) => [`g${f}`, shape(r, 3)] as Field);
    const plain: Shape = { t: "enum", variants: [{ name: "V0", fields }, { name: "V1", fields: r.chance(0.5) ? [] : undefined }, { name: "V2", fields }] };
    if (converts(plain)) continue;
    const s: Shape = { t: "enum", variants: [...plain.variants.slice(0, 2), { name: "V2", fields, never: true, into: { idx: 0, shared: r.chance(0.5), other } }] };
    if (r.chance(0.5)) s.out = true;
    else s.dflt = { value: value(r, s), lazy: r.chance(0.5) };
    return s;
  }
};

export const shape = (r: Random, depth = 0): Shape => {
  const leaf = depth > 2 || r.chance(0.45);
  if (leaf) {
    switch (r.int(7)) {
      case 0:
      case 1: {
        const w = r.pick(ints);
        const big = bitsOf(w) > 32 ? w.endsWith("128") || r.chance(0.7) : r.chance(0.2);
        return { t: "int", w, big, link: r.chance(0.25) };
      }
      case 2: {
        const float: Shape = { t: "float", w: r.pick([32, 64] as const) };
        if (r.chance(0.7)) return float;
        // Literals drawn as the type's own values, so they fit it.
        const from: Shape = r.chance(0.5) ? float : { t: "int", w: r.pick(ints), big: r.chance(0.3) };
        if (from.t === "int" && bitsOf(from.w) > 64) from.big = true;
        const values: unknown[] = [];
        for (let n = 1 + r.int(3); n > 0; n--) {
          const v = value(r, from);
          if (!values.some((other) => other === v)) values.push(v);
        }
        return { t: "lits", w: from.t === "float" ? `f${from.w}` : from.w, values };
      }
      case 3:
        return { t: "bool" };
      case 4:
        return { t: "string", refined: r.chance(0.3) };
      case 5:
        return { t: "bytes", n: r.chance(0.3) ? r.int(5) : undefined };
      default:
        return { t: "unit" };
    }
  }
  switch (r.int(7)) {
    case 0: {
      let item = shape(r, depth + 1);
      while (zeroSized(item)) item = shape(r, depth + 1);
      return { t: "vec", item, n: r.chance(0.25) ? r.int(4) : undefined };
    }
    case 1:
      return { t: "tuple", items: Array.from({ length: 1 + r.int(3) }, () => shape(r, depth + 1)) };
    case 2:
      return { t: "struct", fields: Array.from({ length: r.int(4) }, (_, idx) => [`f${idx}`, shape(r, depth + 1)] as Field) };
    case 3: {
      // Option directly inside Option is S.optional of S.optional, one union,
      // so the inner one is drawn as an S.nullable kept whole (`sury`). An
      // enum with a default, reversed, outputs `undefined` too.
      let some = shape(r, depth + 1);
      while ((some.t === "option" && (some.swap || some.some.t === "option" || some.some.t === "unit")) || (some.t === "enum" && some.dflt)) some = shape(r, depth + 1);
      // S.nullable(T).with(S.to, S.optional(T)) is refused by the core where T
      // converts or is recursive, whatever the target.
      return { t: "option", some, swap: some.t !== "unit" && some.t !== "rec" && !converts(some) && r.chance(0.25) };
    }
    case 4: {
      const count = 1 + r.int(4);
      const variants: Variant[] = Array.from({ length: count }, (_, idx) => ({
        name: `V${idx}`,
        fields: r.chance(0.6) ? Array.from({ length: r.int(3) }, (_, f) => [`g${f}`, shape(r, depth + 1)] as Field) : undefined,
      }));
      // An enum of one variant is spelled by its discriminant.
      const explicit = count === 1 || r.chance(0.25);
      if (count === 1) variants[0]!.fields ??= [];
      const tags = explicit ? [...new Set(Array.from({ length: count * 3 }, () => r.int(256)))].slice(0, count) : undefined;
      const refined = r.chance(0.2);
      // A variant's discriminant is its one number literal, so no field holds
      // another.
      if (tags) for (const variant of variants) variant.fields = variant.fields?.filter(([, field]) => !(field.t === "lits" && typeof field.values[0] === "number"));
      const s: Shape = tags && tags.length === count ? { t: "enum", variants, tags, refined } : { t: "enum", variants, refined };
      // Reversed, a default or `out` reads a value as the enum's input, so
      // only an enum whose input is its output takes either.
      const plain = !converts(s);
      if (!s.tags && count > 1 && r.chance(0.2)) {
        const idx = r.int(count);
        const variant = variants[idx]!;
        if (variant.fields) {
          variant.never = true;
          const into = variants.findIndex((other, at) => at !== idx && other.fields);
          if (into > -1 && r.chance(0.5)) {
            variant.into = { idx: into, shared: r.chance(0.5) };
            variant.fields = variants[into]!.fields;
          }
          s.out = plain && r.chance(0.5);
        }
      }
      s.described = r.chance(0.15);
      if (plain && !s.out && r.chance(0.2)) s.dflt = { value: value(r, s), lazy: r.chance(0.5) };
      // Only an enum written from its output, which S.borsh refuses whatever
      // the target, reads into one no variant is.
      const legacy = variants.find((variant) => variant.into && variant.fields!.length);
      if (legacy && (s.out || s.dflt) && r.chance(0.5)) legacy.into!.other = true;
      return s;
    }
    case 5:
      return { t: "map", value: shape(r, depth + 1) };
    default:
      return { t: "rec", value: shape(r, depth + 1) };
  }
};

const typed = (schema: S.Schema<unknown, unknown>, type: S.BorshType) => schema.with(S.borshType, type) as S.Schema<unknown, unknown>;

// linked: every enum S.borsh refuses for a variant read into another's output
// is linked through the variants that write, as the refusal advises. Not one
// whose variant reads into one no variant is, which the refusal never advises
// linking, and which no link reaches.
export const sury = (shape: Shape, linked = false): S.Schema<unknown, unknown> => {
  switch (shape.t) {
    case "int": {
      // A link reads the wire type, then converts: a bigint to its digits, a
      // number to a plain number past the integer check.
      const wire = typed((shape.big ? S.bigint : shape.link ? S.integer : S.number) as S.Schema<unknown, unknown>, shape.w);
      return shape.link ? (wire.with(S.to, (shape.big ? S.string : S.number) as S.Schema<unknown, unknown>) as S.Schema<unknown, unknown>) : wire;
    }
    case "float":
      return shape.w === 32 ? typed(S.number as S.Schema<unknown, unknown>, "f32") : (S.number as S.Schema<unknown, unknown>);
    case "lits":
      return typed((shape.values.length === 1 ? S.literal(shape.values[0] as number) : S.union(shape.values as [number, number])) as S.Schema<unknown, unknown>, shape.w);
    case "bool":
      return S.boolean as S.Schema<unknown, unknown>;
    case "string":
      return (shape.refined ? S.string.with(S.refine, (text) => text !== refused) : S.string) as S.Schema<unknown, unknown>;
    case "bytes":
      return shape.n === undefined ? (S.uint8Array as S.Schema<unknown, unknown>) : typed(S.uint8Array as S.Schema<unknown, unknown>, { length: shape.n });
    case "unit":
      return S.schema(null) as S.Schema<unknown, unknown>;
    case "vec": {
      const list = S.array(sury(shape.item, linked)) as S.Schema<unknown, unknown>;
      return shape.n === undefined ? list : typed(list, { length: shape.n });
    }
    case "tuple":
      return S.tuple(shape.items.map((item) => sury(item, linked))) as S.Schema<unknown, unknown>;
    case "struct":
      return S.schema(Object.fromEntries(shape.fields.map(([name, field]) => [name, sury(field, linked)]))) as S.Schema<unknown, unknown>;
    case "option": {
      // An inner Option kept whole by its meta, which the flat
      // S.optional(S.nullable(T)) never reaches: the outer one meets it as a
      // member. None is null inside, as undefined would read as the outer's.
      if (shape.some.t === "option" && !shape.some.swap) {
        return S.optional(S.meta(S.nullable(sury(shape.some.some, linked)), { description: "inner" })) as S.Schema<unknown, unknown>;
      }
      return (shape.swap ? S.nullable(sury(shape.some, linked)).with(S.to, S.optional(sury(shape.some, linked))) : S.optional(sury(shape.some, linked))) as S.Schema<unknown, unknown>;
    }
    case "enum": {
      const kindOf = (idx: number) => (shape.tags ? shape.tags[idx] : shape.variants[idx]!.name);
      const struct = (idx: number) => S.schema({ kind: kindOf(idx), ...Object.fromEntries(shape.variants[idx]!.fields!.map(([name, field]) => [name, sury(field, linked)])) }) as S.Schema<unknown, unknown>;
      const plain = shape.variants.map((variant, idx) => (variant.never ? undefined : variant.fields ? struct(idx) : S.schema(kindOf(idx))));
      const members = shape.variants.map((variant, idx) => {
        if (!variant.never) return plain[idx]!;
        // The decode gets the struct's output, and its target takes the
        // struct's input, which differ where a field converts, so it encodes
        // the value back first.
        const source = struct(idx);
        const back = S.encodeOrThrow(source) as (value: unknown) => object;
        const into = variant.into;
        if (!into) return source.with(S.to, struct(idx), { decode: back, encode: "never" });
        const kind = kindOf(into.idx);
        if (into.other) return source.with(S.to, S.schema({ kind, extra: S.boolean }), { decode: () => ({ kind, extra: true }), encode: "never" });
        return source.with(S.to, into.shared ? plain[into.idx]! : struct(into.idx), { decode: (v: unknown) => ({ ...back(v), kind }), encode: "never" });
      });
      let union = (members.length === 1 ? typed(members[0] as S.Schema<unknown, unknown>, "u8") : S.union(members)) as S.Schema<unknown, unknown>;
      if (members.length > 1) {
        if (shape.refined) union = union.with(S.refine, () => true) as S.Schema<unknown, unknown>;
        if (shape.described) union = S.meta(union, { description: "enum" });
        if (shape.tags) union = typed(union, "u8");
      }
      if (linked && (shape.out || shape.dflt) && shape.variants.some((variant) => variant.into && !variant.into.other)) {
        const writers = shape.variants.flatMap((variant, idx) => (variant.into ? [] : [plain[idx] ?? struct(idx)]));
        union = union.with(S.to, writers.length === 1 ? writers[0]! : S.union(writers)) as S.Schema<unknown, unknown>;
      }
      if (shape.out) return S.reverse(union) as S.Schema<unknown, unknown>;
      if (!shape.dflt) return union;
      // Reversed, so the bytes are the default's output side, the side
      // `.with(S.to, S.borsh)` writes: the enum alone.
      const { value: d, lazy } = shape.dflt;
      return S.reverse(S.optional(union, lazy ? () => d : d)) as S.Schema<unknown, unknown>;
    }
    case "map":
      return S.record(sury(shape.value, linked)) as S.Schema<unknown, unknown>;
    case "rec": {
      const value = sury(shape.value, linked);
      return S.recursive("Rec", (self) => S.schema({ value, next: S.optional(self) })) as S.Schema<unknown, unknown>;
    }
  }
};

const strings = ["", "a", "Ada", "é", "€", "🦀", "￿", "", "\u{10000}", "__proto__", "constructor", "\u0000", "a".repeat(40), "é".repeat(20), "z"];
const floats64 = [0, -0, 1, -1.5, Infinity, -Infinity, Number.MIN_VALUE, Number.MAX_VALUE, -Number.MAX_VALUE, 0.1, 1e-310];
const floats32 = [0, -0, 1, -1.5, Infinity, -Infinity, 1.401298464324817e-45, 3.4028234663852886e38, Math.fround(0.1), Math.fround(1e-40)];

const randomBig = (r: Random, bits: number, signed: boolean): bigint => {
  const max = 1n << BigInt(bits - (signed ? 1 : 0));
  const min = signed ? -max : 0n;
  const pick = r.int(6);
  if (pick === 0) return min;
  if (pick === 1) return max - 1n;
  if (pick === 2) return 0n;
  if (pick === 3 && signed) return -1n;
  let value = 0n;
  for (let i = 0; i < bits; i += 16) value = (value << 16n) | BigInt(r.int(65536));
  return min + (value % (max - min));
};

// A refined enum is checked member by member on its way to S.borsh, which
// rebuilds an object member as a conversion does. `writing`: only what
// converts on the way to the bytes, which a never variant's own conversion is
// not unless the enum is written from its output.
export const converts = (shape: Shape, writing?: boolean): boolean => {
  const inner = (s: Shape) => converts(s, writing);
  return (
    (shape.t === "int" && !!shape.link) ||
    (shape.t === "enum" && (!!shape.dflt || !!shape.out || (!writing && shape.variants.some((variant) => variant.never)))) ||
    (shape.t === "enum" && !!shape.refined && shape.variants.some((variant) => variant.fields)) ||
    (shape.t === "vec" && inner(shape.item)) ||
    (shape.t === "tuple" && shape.items.some(inner)) ||
    (shape.t === "struct" && shape.fields.some(([, field]) => inner(field))) ||
    (shape.t === "option" && (!!shape.swap || inner(shape.some))) ||
    // An enum kept whole, by its tags or its meta, is a member of the Option's
    // union, which an encode parses as though it trusted nothing where a
    // refinement or a conversion, a never variant's included, is inside,
    // rebuilding its objects on their way to S.borsh. That makes a struct or
    // Vec holding the Option convert, trusting its input to be an object or
    // array. A known perf bug in union.ts, with a FIXME in
    // specs/codec-json-optional-described-object-union.yaml: drop this clause
    // with it.
    (shape.t === "option" && shape.some.t === "enum" && shape.some.variants.length > 1 && (!!shape.some.tags || !!shape.some.described) && (refines(shape.some) || converts(shape.some))) ||
    (shape.t === "enum" && shape.variants.some((variant) => variant.fields?.some(([, field]) => inner(field)))) ||
    ((shape.t === "map" || shape.t === "rec") && inner(shape.value))
  );
};

// `never`: a never variant may be drawn too, and drawing one sets `drew`.
// never: never variants may be drawn, and `drew` says whether one was;
// `written` only those in an enum written from its output.
export const value = (r: Random, shape: Shape, never?: { drew: boolean; written?: boolean }): unknown => {
  switch (shape.t) {
    case "int": {
      const bits = bitsOf(shape.w);
      const signed = shape.w.startsWith("i");
      if (shape.big) return shape.link ? `${randomBig(r, bits, signed)}` : randomBig(r, bits, signed);
      if (bits === 64) return r.pick(signed ? [0, -1, 9007199254740991, -9007199254740991, 42] : [0, 1, 9007199254740991, 4294967296]);
      return Number(randomBig(r, bits, signed));
    }
    case "lits":
      return r.pick(shape.values);
    case "float":
      return r.chance(0.5) ? r.pick(shape.w === 32 ? floats32 : floats64) : shape.w === 32 ? Math.fround((r.int(2e6) - 1e6) / 7) : (r.int(2e6) - 1e6) / 7;
    case "bool":
      return r.chance(0.5);
    case "string":
      return r.chance(0.7) ? r.pick(strings) : Array.from({ length: r.int(6) }, () => r.pick(strings)).join("");
    case "bytes":
      return new Uint8Array(Array.from({ length: shape.n ?? r.int(5) }, () => r.int(256)));
    case "unit":
      return null;
    case "vec":
      return Array.from({ length: shape.n ?? r.int(4) }, () => value(r, shape.item, never));
    case "tuple":
      return shape.items.map((item) => value(r, item, never));
    case "struct":
      return Object.fromEntries(shape.fields.map(([name, field]) => [name, value(r, field, never)]));
    case "option":
      if (r.chance(0.3)) return undefined;
      // The inner Option of a kept-whole pair is S.nullable (`sury`).
      if (shape.some.t === "option" && !shape.some.swap) return r.chance(0.3) ? null : value(r, shape.some.some, never);
      return value(r, shape.some, never);
    case "enum": {
      let idx = r.int(shape.variants.length);
      while (shape.variants[idx]!.never && !(never && (!never.written || shape.out || shape.dflt))) idx = r.int(shape.variants.length);
      const variant = shape.variants[idx]!;
      if (variant.never) never!.drew = true;
      const kind = shape.tags ? shape.tags[idx] : variant.name;
      if (!variant.fields) return kind;
      // A never variant's decode encodes its value back (`sury`), which a
      // never value inside it would refuse.
      const inner = variant.never ? undefined : never;
      return { kind, ...Object.fromEntries(variant.fields.map(([name, field]) => [name, value(r, field, inner)])) };
    }
    case "map": {
      // A later entry under the same key replaces an earlier one, never
      // variant and all.
      const entries = Array.from({ length: r.int(4) }, () => {
        const own = never && { ...never, drew: false };
        return [r.pick(strings), value(r, shape.value, own || undefined), own] as const;
      });
      // Defined, so `__proto__` is a key like any other.
      const map: Record<string, unknown> = {};
      for (const [key, item] of entries) Object.defineProperty(map, key as string, { value: item, enumerable: true, writable: true, configurable: true });
      if (never) never.drew ||= entries.some(([key, item, own]) => own && own.drew && map[key] === item);
      return map;
    }
    case "rec": {
      const node: { value: unknown; next?: unknown } = { value: value(r, shape.value, never), next: undefined };
      if (r.chance(0.5)) node.next = value(r, shape, never);
      return node;
    }
  }
};

// No generated string is this, so only `refuse` puts it where a refined
// string refuses it.
export const refused = "refused";

// The value with its first refined string made one its refinement refuses, or
// undefined when it holds none.
export const refuse = (shape: Shape, value: unknown): unknown => {
  const first = (pairs: [Shape, unknown][], rebuild: (idx: number, item: unknown) => unknown): unknown => {
    for (let idx = 0; idx < pairs.length; idx++) {
      const item = refuse(pairs[idx]![0], pairs[idx]![1]);
      if (item !== undefined) return rebuild(idx, item);
    }
    return undefined;
  };
  const fields = (entries: [string, Shape][], object: Record<string, unknown>) =>
    first(entries.map(([name, field]) => [field, object[name]]), (idx, item) => ({ ...object, [entries[idx]![0]]: item }));
  switch (shape.t) {
    case "string":
      return shape.refined ? refused : undefined;
    case "vec":
    case "tuple": {
      const items = value as unknown[];
      return first(items.map((item, idx) => [shape.t === "vec" ? shape.item : shape.items[idx]!, item]), (idx, item) => items.map((other, at) => (at === idx ? item : other)));
    }
    case "struct":
      return fields(shape.fields, value as Record<string, unknown>);
    case "option":
      if (value === undefined || value === null) return undefined;
      return refuse(shape.some.t === "option" && !shape.some.swap ? shape.some.some : shape.some, value);
    case "enum": {
      const idx = shape.variants.findIndex((variant, at) => (shape.tags ? shape.tags[at] : variant.name) === (typeof value === "object" ? (value as { kind: unknown }).kind : value));
      const variant = shape.variants[idx];
      return variant?.fields ? fields(variant.fields, value as Record<string, unknown>) : undefined;
    }
    case "map": {
      const map = value as Record<string, unknown>;
      const keys = Object.keys(map);
      return first(keys.map((key) => [shape.value, map[key]]), (idx, item) => {
        const copy: Record<string, unknown> = {};
        for (const key of keys) Object.defineProperty(copy, key, { value: key === keys[idx] ? item : map[key], enumerable: true, writable: true, configurable: true });
        return copy;
      });
    }
    case "rec": {
      const node = value as { value: unknown; next?: unknown } | undefined;
      if (node === undefined) return undefined;
      return first([[shape.value, node.value], [shape, node.next]], (idx, item) => (idx ? { ...node, next: item } : { ...node, value: item }));
    }
    default:
      return undefined;
  }
};

// The borsh-js schema, or undefined for a shape it can't spell: a unit, an
// explicit discriminant, a fixed array of zero (its `len: 0` reads as a Vec).
export const js = (shape: Shape): unknown => {
  switch (shape.t) {
    case "int":
      return shape.w;
    case "float":
      return `f${shape.w}`;
    case "lits":
      return undefined;
    case "bool":
    case "string":
      return shape.t;
    case "bytes":
      return shape.n === 0 ? undefined : { array: { type: "u8", len: shape.n } };
    case "unit":
      return undefined;
    case "vec": {
      const item = js(shape.item);
      return item === undefined || shape.n === 0 ? undefined : { array: { type: item, len: shape.n } };
    }
    case "tuple":
    case "struct": {
      const fields: [string, Shape][] = shape.t === "tuple" ? shape.items.map((item, idx) => [`${idx}`, item]) : shape.fields;
      const struct: Record<string, unknown> = {};
      for (const [name, field] of fields) {
        if (field.t === "unit") continue;
        const spelled = js(field);
        if (spelled === undefined) return undefined;
        struct[name] = spelled;
      }
      return { struct };
    }
    case "option": {
      // borsh-js reads null as None at every level, so it has no Some(None).
      if (shape.some.t === "option") return undefined;
      const some = js(shape.some);
      return some === undefined ? undefined : { option: some };
    }
    case "enum": {
      if (shape.tags) return undefined;
      const variants = [];
      for (const variant of shape.variants) {
        const body = js({ t: "struct", fields: variant.fields ?? [] });
        if (body === undefined) return undefined;
        variants.push({ struct: { [variant.name]: body } });
      }
      return { enum: variants };
    }
    case "map": {
      const value = js(shape.value);
      return value === undefined ? undefined : { map: { key: "string", value } };
    }
    case "rec":
      return undefined;
  }
};

// Rust orders String keys by their bytes, which is code point order.
const byCodePoint = (a: string, b: string): number => {
  const x = [...a].map((c) => c.codePointAt(0)!);
  const y = [...b].map((c) => c.codePointAt(0)!);
  for (let i = 0; i < Math.min(x.length, y.length); i++) if (x[i] !== y[i]) return x[i]! - y[i]!;
  return x.length - y.length;
};

export const jsValue = (shape: Shape, v: unknown): unknown => {
  switch (shape.t) {
    case "int":
      return bitsOf(shape.w) > 32 ? BigInt(v as number | string) : Number(v);
    case "bytes":
      return Array.from(v as Uint8Array);
    case "vec":
      return (v as unknown[]).map((item) => jsValue(shape.item, item));
    case "tuple":
    case "struct": {
      const fields: [string, Shape][] = shape.t === "tuple" ? shape.items.map((item, idx) => [`${idx}`, item]) : shape.fields;
      const out: Record<string, unknown> = {};
      for (const [name, field] of fields) if (field.t !== "unit") out[name] = jsValue(field, (v as Record<string, unknown>)[name]);
      return out;
    }
    case "option":
      return v === undefined ? null : jsValue(shape.some, v);
    case "enum": {
      const variant = shape.variants.find((variant) => (variant.fields ? (v as { kind: string }).kind : v) === variant.name)!;
      return { [variant.name]: jsValue({ t: "struct", fields: variant.fields ?? [] }, v) };
    }
    case "map":
      return new Map(Object.keys(v as object).sort(byCodePoint).map((key) => [key, jsValue(shape.value, (v as Record<string, unknown>)[key])]));
    default:
      return v;
  }
};

export const describe = (shape: Shape): string => {
  switch (shape.t) {
    case "lits":
      return `${shape.w} of ${shape.values.map((v) => (typeof v === "bigint" ? `${v}n` : Object.is(v, -0) ? "-0" : String(v))).join(" | ")}`;
    case "float":
      return `f${shape.w}`;
    case "bytes":
      return shape.n === undefined ? "Vec<u8>" : `[u8; ${shape.n}]`;
    case "unit":
      return "()";
    case "vec":
      return shape.n === undefined ? `Vec<${describe(shape.item)}>` : `[${describe(shape.item)}; ${shape.n}]`;
    case "tuple":
      return `(${shape.items.map(describe).join(", ")})`;
    case "struct":
      return `{ ${shape.fields.map(([name, field]) => `${name}: ${describe(field)}`).join(", ")} }`;
    case "option":
      return `Option${shape.swap ? "~" : ""}<${describe(shape.some)}>`;
    case "enum":
      return `${shape.out ? "rev " : ""}enum${shape.tags ? `[${shape.tags.join(",")}]` : ""}${shape.refined ? "!" : ""}${shape.described ? "#" : ""} { ${shape.variants.map((variant) => (variant.fields ? `${variant.name}${variant.never ? "~" : ""}${variant.into ? `>${variant.into.shared ? "=" : ""}${variant.into.other ? "+" : ""}V${variant.into.idx}` : ""} { ${variant.fields.map(([name, field]) => `${name}: ${describe(field)}`).join(", ")} }` : variant.name)).join(", ")} }${shape.dflt ? ` = ${shape.dflt.lazy ? "() => " : ""}${inspect(shape.dflt.value, { depth: 6 })}` : ""}`;
    case "map":
      return `HashMap<String, ${describe(shape.value)}>`;
    case "rec":
      return `Rec<${describe(shape.value)}>`;
    case "int":
      return `${shape.big ? `${shape.w}n` : shape.w}${shape.link ? "->" : ""}`;
    default:
      return shape.t;
  }
};

// Bytes one edit from a valid encoding: truncated, extended, a byte changed.
export const mutations = (r: Random, bytes: Uint8Array): Uint8Array[] => {
  const out: Uint8Array[] = [bytes.slice(0, Math.max(0, bytes.length - 1)), new Uint8Array([...bytes, r.int(256)])];
  for (let i = 0; i < 6 && bytes.length; i++) {
    const copy = bytes.slice();
    const at = r.int(copy.length);
    copy[at] = r.pick([0, 1, 2, 255, 128, copy[at]! ^ (1 << r.int(8))]);
    out.push(copy);
  }
  return out;
};
