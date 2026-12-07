// `S.union` - the factory, the decoder that dispatches a value to one member,
// and the encoder that converts a union into another schema. `CODEC_SPEC.md`
// states which conversions are legal.
//
// The decoder is four stages, each taking the previous one's output:
// source flags (what the source can be) → `unionAnalyze` (one record of
// integers per variant) → `unionPlan` (an ordered list of groups, each sharing
// one type narrow) → `unionEmit` (the dispatch chain). Ordering is by
// specificity rather than source order, which is what puts an instance ahead of
// an earlier generic `object`, and an exact `NaN` ahead of `number`.
//
// Which member a value reaches is invisible in a golden until someone writes the
// spec for exactly that permutation. `pnpm --filter=sury fuzz:union` compares
// this compiler to a sequential try of each variant's own parser/encoder.

import {
  anyOfTag,
  copySchema,
  baseSchema,
  type Builder,
  type BGlobal,
  pathExpr,
  type Check,
  type Drops,
  type Encoder,
  errorAt,
  errorSite,
  getOrRethrow,
  immutableEmptyArray,
  immutableEmptyObject,
  inlinedProperty,
  inputExpression,
  type Internal,
  isLiteral,
  nanTag,
  neverTag,
  nullTag,
  numberTag,
  objectTag,
  refTag,
  panic,
  type Path,
  setHas,
  type Failure,
  type SuryErrorRecord,
  type Tag,
  tagFlags,
  U,
  undefinedTag,
  unknownTag,
  unknown,
  updateOutput,
  type Val
} from "./base";
import {
  B_let,
  _notVar,
  _var,
  B_block,
  B_embed,
  B_embedPure,
  B_markThrow,
  B_varWithoutAllocation,
  B_inlineConst,
  B_invalidOperation,
  B_unsupportedDecode,
  B_neverSlot,
  B_markOutput,
  B_collects,
  B_merge,
  settledTag,
  B_pathArg,
  B_pathSnap,
  B_pushCheck,
  B_next,
  B_refine,
  B_rejectUnsettled,
  B_scope,
  failInvalidType,
  type HoistCond,
  operationArgVar,
  B_unionDescribed,
  B_unionHeld,
  B_unionIsTransparent,
} from "./builder";
import { nestedLoc, never_, parse, typeCheckCond } from "./parse";
import { textMiss } from "./primitives";

// ── Type identity ────────────────────────────────────────────────────────────

// The spec's "same type": tags match, including the class for instances and the
// format for formatted primitives. A schema with no tag of its own to compare
// (a union treated as a normal schema, a recursive ref) matches only itself.
const unionRuntimeSame = (a: Internal, b: Internal): boolean =>
  a.type === b.type && a.class === b.class;

const unionSameType = (a: Internal, b: Internal): boolean =>
  a === b ||
  (unionRuntimeSame(a, b) &&
    !(tagFlags[a.type]! & (512 | 256)) &&
    a.format === b.format);

// A union kept whole inside another, for what describes it, meets one kept
// whole on the other side as a union, member to member.
const unionPairs = (a: Internal, b: Internal): boolean =>
  unionSameType(a, b) || (a.type === anyOfTag && b.type === anyOfTag);

const unionLiteralEqual = (a: unknown, b: unknown): boolean =>
  a === b || (a !== a && b !== b);

// Two consts are one type only as the identical value: between two others of
// one kind, a conversion would replace one by the other.
const unionConstMismatch = (a: Internal, b: Internal): boolean =>
  isLiteral(a) && isLiteral(b) && !unionLiteralEqual(a.const, b.const);

// The same for an object, tuple or array target, by the consts it holds at any
// depth: a source whose own const at a field or item differs would be
// replaced by it.
// `held` leaves out a list's or dict's items, which an empty one holds none of.
// `typed` also counts a field or item of another type than the target's, which
// a value of it would be converted into: a source member of a type no target
// member has. A union field on either side counts by its members, described or
// refined alike; a ref, `unknown` or union among those members matches any.
const unionShapeMismatch = (target: Internal, source: Internal, held?: boolean, typed?: boolean): boolean => {
  if (unionConstMismatch(target, source) || (typed && unionTypeMismatch(target, source))) return true;
  const fields = (target.properties || target.items) as Record<string, Internal> | undefined;
  const others = (source.properties || source.items) as Record<string, Internal> | undefined;
  if (fields && others) for (const key in fields) if (others[key] !== U && unionShapeMismatch(fields[key]!, unionOutput(others[key]!), held, typed)) return true;
  return !held && typeof target.additionalItems === objectTag && typeof source.additionalItems === objectTag && unionShapeMismatch(target.additionalItems as Internal, unionOutput(source.additionalItems as Internal), held, typed);
};

const unionTypeMismatch = (target: Internal, source: Internal): boolean =>
  !(source.anyOf || [source]).every((other) =>
    (target.anyOf || [target]).some(
      (member) => (tagFlags[member.type]! | tagFlags[unionOutput(other).type]!) & (1 | 256 | 512) || unionSameType(member, unionOutput(other))
    )
  );

const unionShaped = (schema: Internal): boolean =>
  !!(schema.properties || schema.items) || typeof schema.additionalItems === objectTag;

// A number, boolean or bigint meets a string const only as the text it is
// written in, either way round: number and "1.0" never meet. The rules read a
// union as if such a member were dropped, as its case is when compiled
// (`unionEmit`), unless that leaves none, which the cases refuse. A described
// member is read as the members it holds, as its flat copy would be, where a
// nullish arm opposite a number or a const is dropped too. Truthy where they
// never meet: for a member held flat, the reason.
const unionTextless = (member: Internal, other: Internal, bare?: boolean): unknown => {
  if (member.type === anyOfTag) {
    const held = B_unionDescribed(member);
    return held[0] !== member && held.some((arm) => unionTextless(arm, other)) && held.every((arm) => tagFlags[arm.type]! & (16 | 32) || unionTextless(arm, other));
  }
  const text = tagFlags[member.type]! & 2 ? member : other, typed = text === member ? other : member;
  return isLiteral(text) && tagFlags[text.type]! & 2 && !isLiteral(typed) && tagFlags[typed.type]! & (4 | 8 | 1024) && textMiss(typed, text.const as string, bare);
};

// `lost` takes why each dropped member met no value, as its case would have.
const unionDropTextless = (variants: Internal[], other: Internal, outputSide: boolean, lost?: string[]): Internal[] => {
  const why: string[] = [];
  const kept = variants.filter((variant) => {
    const miss = unionTextless(outputSide ? unionOutput(variant) : variant, other);
    if (miss) why.push(typeof miss === "string" ? miss : "");
    return !miss;
  });
  if (!kept.length || kept.length === variants.length) return variants;
  lost?.push(...why);
  return kept;
};

// Union reachability stops at the first `never`: a later `.to(...)` is not
// executable because the `never` decoder rejects first, and a link whose codec
// slot is the "never" sentinel produces nothing the same way. The general
// output helper intentionally follows the whole chain for type introspection,
// so the planner needs this terminal-aware view for production and coverage.
const unionOutput = (schema: Internal): Internal => {
  let output = schema;
  while (output.type !== neverTag && output.to !== U) {
    if (output.parser === B_neverSlot) return never_;
    output = output.to;
  }
  return output;
};

// Whether the variant's compiled direction crosses a "never" codec slot. The
// distinction that matters: a chain-terminal `S.never` still *dispatches* and
// rejects per value (effect 3), while a never slot removes the variant from
// this direction entirely, so it accepts nothing, counts toward no coverage,
// and yields to its siblings.
// A shape needing a value at a `never` field or item holds none either, at
// any depth, short of a ref.
const unionHoldsNone = (schema: Internal): boolean =>
  schema.type === neverTag ||
  (schema.type !== refTag &&
    (!!schema.required?.some((key) => unionHoldsNone(schema.properties![key]!)) ||
      (Array.isArray(schema.items) && schema.items.some(unionHoldsNone))));

const unionNeverLink = (schema: Internal): boolean => {
  for (let node: Internal | undefined = schema; node !== U && node.type !== neverTag; node = node.to) {
    if (node.parser === B_neverSlot || unionHoldsNone(node)) return true;
  }
  return false;
};

// One bounded structural walk supplies every recursive effect fact used by
// analysis. Refs, nested unions, functions, and custom parsers stop the walk,
// so public recursive schemas terminate without eager expansion.
const unionTraits = (schema: Internal): number => {
  const tag = tagFlags[schema.type]!;
  let traits = 0;
  // Low bits: Sury failure, foreign failure, opaque boundary, change.
  if ((tag & (256 | 512 | 4096)) || schema.parser !== U) return 15;
  if (schema.refiner !== U || schema.inputRefiner !== U) {
    traits |= 3;
  } else if (tag & (64 | 128 | 8192)) {
    traits |= 2;
  }
  if (schema.format !== U || isLiteral(schema)) {
    traits |= 1;
  }
  const to = schema.to;
  if (to !== U) {
    if (
      to === schema ||
      to.parser !== U ||
      (tagFlags[to.type]! & (256 | 512 | 4096))
    ) {
      traits |= 15;
    } else if (
      !(
        to.noValidation === true ||
        (tagFlags[to.type]! & 1) ||
        unionRuntimeSame(schema, to) ||
        (to.type === anyOfTag &&
          (unionMask(to, 1, 0) & tag))
      )
    ) {
      traits |= 9;
    } else {
      traits |= unionTraits(to);
    }
  }
  const fields = (schema.items ||
    schema.properties) as unknown as Record<string, Internal> | undefined;
  for (const key in fields) {
    const field = fields[key]!;
    traits |= unionTraits(field);
  }
  if (typeof schema.additionalItems === "object") {
    traits |= unionTraits(schema.additionalItems);
  }
  return traits;
};

// Typed decode/encode may skip validation and refinement, but never a value
// transformation. Refs stay conservative so this walk terminates on cycles.
// `refines`: a refinement counts too, on the way to a target that takes a union
// whole (op flag 16) and so runs none of its members' checks itself.
const unionIsNoop = (schema: Internal, refines?: boolean): boolean => {
  if (schema.to !== U || schema.parser !== U || tagFlags[schema.type]! & 512 || (refines && (schema.refiner !== U || schema.inputRefiner !== U))) {
    return false;
  }
  const fields = (schema.anyOf || schema.items || schema.properties) as
    | Record<string, Internal>
    | undefined;
  for (const key in fields) {
    if (!unionIsNoop(fields[key]!, refines)) return false;
  }
  return typeof schema.additionalItems !== "object" || unionIsNoop(schema.additionalItems, refines);
};

// ── Emission ─────────────────────────────────────────────────────────────────

// One emitted alternative. `c` selects it and `b` runs it - whole statements,
// so an arm follows it with `break` directly.
type UnionCase = {
  c: string;
  b: string;
  // Body can throw (1), must be awaited by fallback dispatch (2), can fail by
  // a jump (4), may fall through to an overlapping member (8), or never runs
  // (16): its condition is the one the case before it accepted outright.
  f: number;
  // The label the case's failed checks break out of to reach the next case,
  // set only where one does.
  l?: string;
  // Whether a failure had been handed on before the case was compiled, put
  // back if the case turns out never to run (`settle`).
  s: boolean;
  // What a union in the case raises for its refusal (`UnionExit`'s `q`).
  q?: string;
};

// `r`, on the exit a union's case is compiled under: where a union kept whole
// in that case sends its own refusal of the value, when that differs from
// where every other failure in the case goes. `m` is the same refusal raised,
// for a union that can't jump; `q` names what it raises once it has, which is
// the one throw that case catches.
type UnionExit = ((record?: Failure) => string | undefined) & {
  r?: UnionExit;
  m?: UnionExit;
  q?: string;
  k?: () => boolean;
};

// What a union that can't jump raises in place of taking its case's refusal
// exit, its record already kept: anything else raised in that case is as final
// as it is where the jump is taken. Not builder.ts's `settledTag`: a Settled
// raised in the case is a container's collected failures, which the case must
// not catch.
const unionRefused = {};

// Whether a stretch of emitted code can raise is read off `g.t` (see
// `B_markThrow`) by bracketing the emission, not by inspecting the string it
// produced: `e[N](…)` is the accessor for *every* embed, so a body holding
// nothing but a total transform was wrapped in a `try` it could never need, and
// a raise spelled some other way would have silently lost its fallback.

const unionOr = (cs: UnionCase[]): string => {
  const conds = [...new Set(cs.map((c) => c.c))];
  return conds.length > 1 ? `(${conds.join("||")})` : conds[0]!;
};

// ── Group narrows ────────────────────────────────────────────────────────────

// A minimal schema standing in as the variant's runtime type. Built without a
// per-type factory reference so unused type decoders still tree-shake out of
// a union-using bundle - and `S.optional`/`S.nullable` are unions.
//
// One per member, not per group: besides the runtime tag it carries what the
// member claims about a value of that tag (its payload kind, its encoder, a string
// format), and a sibling parsing from it would inherit the claim - a `uuid`
// next to `jsonString` was `JSON.parse`d before its own test. The group's
// narrow is its head member's, and `unionEmit` re-labels the narrowed value
// with each member's own before the member parses it.
const unionNarrowSchema = (schema: Internal): Internal => {
  const tagFlag = tagFlags[schema.type]!;
  const container = 64 | 128;
  // The decoder closes over `narrow` itself. Passing it to the constructor is
  // still fine - nothing calls it until the schema is fully built.
  // This schema is only used by effect-compatible validation groups. It owns
  // the runtime tag check, never a member's conversion.
  const narrow: Internal = baseSchema(schema.type, false, (input: Val) => {
    if (tagFlags[input.s.type]! & 1) {
      return B_refine(input, input.e, [
        {
          c: (inputVar) => typeCheckCond(input, schema, inputVar),
          f: failInvalidType,
        },
      ]);
    }
    if (unionRuntimeSame(input.s, narrow)) {
      return tagFlag & container
        ? B_refine(input, input.e)
        : input;
    }
    // A coerced literal is narrowed by the literal itself, which reads its
    // const off the expected schema - the narrow carries none - so a string
    // source dispatches on `"1"` exactly as it does for the literal alone.
    // The expected is handed over for that call only: the case compiles from
    // what this produced, and would re-check the const against a narrow it
    // took for the source. A string literal too, whose own const is the
    // only text another kind's const can be replaced by.
    if (isLiteral(schema) && tagFlag & (2 | 4 | 8 | 1024)) {
      input.e = schema;
      const output = schema.decoder(input);
      input.e = narrow;
      return output;
    }
    return schema.decoder(input);
  });
  narrow.encoder = schema.encoder;
  // With the encoder, its marker: the narrow is what a carrier's encoder is
  // handed for this arm, and without it the arm reads as carrying no payload -
  // bytes reaching a `S.base64` variant UTF-8-decoded instead of packing.
  if (schema.flags & 3) {
    narrow.flags = schema.flags & 3;
    const stored = schema.bytesCodec ? schema : schema.storedAs;
    if (stored) narrow.storedAs = stored;
  }
  if (tagFlag & 8192) {
    narrow.class = schema.class;
  } else if (tagFlag & container) {
    narrow.additionalItems = unknown;
    if (tagFlag & 64) {
      narrow.properties = immutableEmptyObject as Record<string, Internal>;
    } else {
      narrow.items = immutableEmptyArray as Internal[];
    }
  } else if (tagFlag & (32 | 16 | 2048)) {
    // null/undefined/nan stay literals so the case body passes through.
    narrow.const = schema.const;
  } else if (tagFlag & 2 && schema.format !== U && schema.format !== "json") {
    // The member's `format` (which toJSONSchema reads), escape-free bit and
    // `noValidation` ride on the narrow: the case appends the member's format
    // check, so the escape-free splice holds inside it. Not `format: "json"` -
    // jsonString reads that as "already JSON text" (see fieldPiece), where the
    // bare kind bit says "claims JSON, unchecked".
    narrow.format = schema.format;
    if (schema.flags & 32) narrow.flags = narrow.flags | 32;
    narrow.noValidation = schema.noValidation;
  }
  return narrow;
};

const unionOutArms = (schema: Internal): Internal[] => (schema.anyOf ? schema.anyOf.flatMap(unionOutArms) : [schema]);

// A union's output is dispatched on again by tag alone (a container rendered
// into a JSON string), so a string reaches its first arm that can hold one,
// whichever case wrote it. The escape-free bit (schema flag 32) a case's
// output carries - a format's narrow, a date or URL written as text, a
// trimmed format - holds for what that case wrote, so it stays only on the
// one arm, nested unions read flat, that can hold a string.
export const unionUnescaped = (arm: Internal): Internal => {
  if (arm.anyOf) {
    const anyOf = arm.anyOf.map(unionUnescaped);
    if (anyOf.every((held, idx) => held === arm.anyOf![idx])) return arm;
    const mut = copySchema(arm);
    mut.anyOf = anyOf;
    return mut;
  }
  if (!(arm.flags & 32)) return arm;
  const mut = copySchema(arm);
  mut.flags = arm.flags & ~32;
  return mut;
};
// A default arm (262144) is left out of the output, but a callback's value
// lands on the arms beside it unchecked, and its arm says so by claiming no
// escape-free string (modifiers.ts `getOrArms`).
export const unionEscaped = (arms: Internal[], defaults: Internal[]): Internal[] =>
  arms.flatMap(unionOutArms).filter((arm) => tagFlags[arm.type]! & (1 | 2 | 512)).length < 2 &&
  defaults.every((arm) => unionUnescaped(arm) !== arm)
    ? arms
    : arms.map(unionUnescaped);

// Tag bits don't partition runtime values: every instance passes the object
// narrow, so two such cases are only provably disjoint after widening each to
// everything its narrow could also let through. Arrays and NaN need no widening -
// the object and number narrows exclude them explicitly.
const unionWiden = (tagFlag: number, nan: number): number =>
  tagFlag | (tagFlag & (64 | 8192) ? 64 | 8192 : tagFlag & tagFlags[numberTag]! ? nan : 0);

// Mode 0 describes produced output, 1 a member's accepted input, and 2 the
// declared source (whose root ref may expose a bounded input tag).
// A root ref's definition: one that publishes `$defs` (`S.json`, an outer
// `S.recursive`), not a self-reference reached inside a definition.
const unionRefDef = (schema: Internal): Internal | undefined => {
  const resolved = schema["$defs"] && schema.definition?.();
  return resolved !== schema ? resolved : U;
};

// The tags a union's arms take as they are, before the widening that lets an
// instance arm claim every object `typeof` can't tell from one.
const unionRaw = (schema: Internal): number => {
  let mask = schema.has ? 0 : ~0;
  for (const tag in schema.has) {
    const flag = tagFlags[tag as Tag]!;
    mask |= flag & 1 ? ~0 : flag;
  }
  return mask;
};

// What a ref names past the refs a definition can itself be (`S.recursive`
// directly inside another's definer): `undefined` while a definer still runs.
// It ends because `S.recursive` refuses a definition made only of refs back to
// its own.
const refDefinition = (ref: Internal): Internal | undefined => {
  const def = ref.definition!();
  return def?.type === refTag ? refDefinition(def) : def;
};

const unionMask = (schema: Internal, mode: number, nan: number): number => {
  if (mode === 2) {
    const resolved = unionRefDef(schema);
    if (resolved !== U) return unionMask(resolved, 1, nan);
  }
  const tagFlag = tagFlags[schema.type]!;
  if (!mode && tagFlag & 32768) return 0;
  if (mode && tagFlag & 256) {
    let mask = 0;
    const variants = schema.anyOf!;
    for (let i = 0; i < variants.length; i++) mask |= unionMask(variants[i]!, 1, nan);
    return mask;
  }
  // ~0: bitwise ops only see the low 32 bits, so this stays future-proof.
  // An env var's unset state is `undefined` (16), which its narrow admits.
  return tagFlag & (1 | 256 | 512)
    ? ~0
    : unionWiden(tagFlag, nan) | (mode && schema.format === "env" ? 16 : 0);
};

// A member's effect (`UnionMember.e`), as a literal because naming these five
// costs ~40 bundle bytes that esbuild will not inline. The scale is ordered, and
// two cuts in it carry the planner. `e < 2` - "changes nothing about the value" -
// is what lets members share a group, since order among them is unobservable.
// `e === 0` is stronger: total for its type, which is what lets one member cover
// another outright.
//
//   0 identity   - accepts every value of its type and passes it straight
//                  through, so it is the only effect that can cover a member.
//   1 validation - checks the value but does not change it.
//   2 coercion   - converts, so it cannot share a group with a pass-through.
//   3 rejection  - output is `never`; executable, but accepts nothing.
//   4 opaque     - a boundary (ref, nested union, function, custom parser) the
//                  analysis will not look inside.

// Member low bits record Sury throws (1), foreign throws (2), and opacity (4).
// Case bit 1 is refined from emitted-body throw tracking, never inferred from
// the semantic Sury bit. Falls (8) and direct dispatch (16) are shared by plan.
// Member bit 32: a nested union whose dispatch fuses into its case condition
// (`unionHoists`).

// Bits 1, 2 and 4 of `f` mean different things on a `UnionCase` than on a
// `UnionGroup`, and are deliberately left as literals (naming them costs ~30
// bundle bytes because they don't get inlined):
//
//   case 1  - the emitted body can raise, read off throw tracking (`g.t`).
//   case 2  - the body yields a promise the dispatch must await before it can
//             tell whether the member matched.
//   case 4  - the body is a nested chain, so its failure arrives as the
//             synthetic "none of these matched" wrapper, not a member's error.
//   group 2 - some value reaching this group could still be accepted by a later
//             one, so a failure here has to be caught rather than raised.
//   group 32 - later same runtime type; emit ANDs this group's discriminants
//             into the outer condition so a disjoint TAG is not eaten (#392).
//
// Bits 8 (falls) and 16 (direct dispatch) mean the same on both.

type UnionDiscriminator = [key: string, value: unknown];

type UnionMember = {
  i: number;
  s: Internal;
  m: number;
  // Whether the member produces a value at all: `mode 0` masks are zero for
  // exactly one reason, a `never` output, and nothing reads more than that.
  o: boolean;
  e: number;
  f: number;
  p: number;
  k: unknown;
  r: number;
  d?: UnionDiscriminator;
  n: Internal;
};

type UnionGroup = {
  m: number;
  a: UnionMember[];
  f: number;
  // Planner-only. `p` is the specificity tier the group flattens at - the tier of
  // the member that opened it. `o` is whether it can still absorb a later member.
  p: number;
  o: boolean;
};

// One runtime tag family's groups, in the order they were opened. Flattening is a
// stable sort by tier, so a group's position among its peers is where it opened.
type UnionBucket = {
  m: number;
  t: UnionGroup[];
};

// Sparse reverse-stream summary of every member after the current group,
// keyed by its non-overlapping runtime tag family. `false` is an overlap
// barrier (a broad member or conflicting discriminator keys); otherwise the
// tuple holds the common key and its SameValueZero values.
//
// This proves distinct exact/semantic discriminator values disjoint in O(1)
// expected time per member without comparing it with every later member.
type UnionOverlapSummary = [string, Set<unknown>] | false;

const unionGroup = (member: UnionMember): UnionGroup => ({
  m: member.m,
  a: [member],
  f: member.f & 16,
  p: member.p,
  o: false,
});

const unionDiscriminator = (schema: Internal): UnionDiscriminator | undefined => {
  if (isLiteral(schema)) {
    return ["", schema.const];
  }
  const fields = (schema.properties || schema.items) as
    | Record<string, Internal>
    | undefined;
  for (const key in fields) {
    const field = fields[key]!;
    if (isLiteral(field)) {
      return [key, field.const];
    }
  }
  return U;
};

// ── Rejections ───────────────────────────────────────────────────────────────

// Rules 2 and 3, exception - nullish arm. Opposite a schema with no place for
// the value, a bare `null`/`undefined` variant, or a union described or
// refined of only those, is dropped: it neither makes the pair ambiguous nor
// converts (never `"undefined"` text), and the value is rejected -
// `S.optional(X)` meets a single T as X -> T. A place for it: `unknown`, a
// nullish type, a union, a recursive ref (`S.json` among them), an env var
// (unset, or `""`) or a JSON document string - the same test composites.ts
// makes for an optional field encoded into a dict. Compared on the side the
// other schema meets: output under rule 3, input under rule 2. A list that
// would empty is kept whole: two literals, not a wrapper.
const unionDropNullish = (
  variants: Internal[],
  other: Internal | undefined,
  outputSide: boolean
): Internal[] => {
  if (
    other === U ||
    tagFlags[other.type]! & (1 | 16 | 32 | 256 | 512) ||
    other.format === "json" ||
    other.format === "env"
  ) {
    return variants;
  }
  const kept = variants.filter(
    (variant) =>
      !B_unionHeld(variant, true).every((member) => tagFlags[(outputSide ? unionOutput(member) : member).type]! & (16 | 32))
  );
  return kept.length ? kept : variants;
};

// A source union's member handed on into a union whose `.to` takes it whole
// was paired with one of its members by rule 4 already, so it passes through
// to the members of its type, in a union kept whole among them too, rather
// than meeting the others as a conversion rule 2 would ask about.
const unionOwn = (variants: Internal[], source: Internal): Internal[] =>
  variants.flatMap((variant) => {
    if (variant.type !== anyOfTag) return unionSameType(source, variant) ? [variant] : [];
    const mut = copySchema(variant);
    mut.anyOf = unionOwn(variant.anyOf!, source);
    mut.has = {};
    for (const member of mut.anyOf) setHas(mut.has, member);
    return mut.anyOf.length ? [mut] : [];
  });

// A source matching some but not all variants by type is ambiguous - Sury can't
// tell a pass-through from a decoding attempt. Reject where the operation is
// written, naming the spellings that resolve it.
const unionCheckPartial = (
  input: Val,
  source: Internal,
  target: Internal,
  // The union's variants, and the side of each one the other side is compared
  // against: its input under rule 2 (the union is the target), its output under
  // rule 3 (the union is the source). Read flat, as a union built apart from a
  // described member holds its members, and without the nullish ones it drops.
  variants: Internal[],
  // What the unmatched side is called in the message - the union sits opposite
  // it, so this is also which of source/target `variants` belongs to.
  outputSide: boolean
): void => {
  const other = outputSide ? target : source;
  let matched: Internal | undefined = U;
  let unmatched: Internal | undefined = U;
  let byConst = false;
  for (let idx = 0; idx < variants.length; idx++) {
    const variant = variants[idx]!;
    const match = outputSide ? unionOutput(variant) : variant;
    // The sentinel-aware unionOutput already reports a never-linked chain on
    // the output side, so the explicit link walk is only for the input side.
    if (variant.type === neverTag || (outputSide ? match.type === neverTag : unionNeverLink(variant))) {
      continue;
    }
    // Under rule 3 a const target is the same type only as the identical
    // const, and an object or list holding one only as one holding it too.
    const same = unionSameType(other, match);
    const differs = outputSide && same && unionShapeMismatch(other, match);
    if (same && !differs) matched ||= variant;
    else if (unmatched === U) (unmatched = variant), (byConst = differs);
  }
  if (matched !== U && unmatched !== U) {
    const it = inputExpression(unmatched);
    // Met at a field while a union's member is tried (`g.o` 4): the source
    // spelled as a union of the shapes, one per value, meets the members one
    // to one instead.
    if (byConst) {
      unionAmbiguous(input, source, target, `${it} isn't ${inputExpression(target)}. Choose with S.to for ${it} -> ${inputExpression(target)}, or S.never -> ${it}${input.path.length && input.g.o & 4 ? ", or split what holds it into a union with a member per value" : ""}`);
    }
    unionInvalid(input, source, target, unmatched, outputSide);
  }
};

// A member a conversion could pair the open one with: the first that is not a
// sentinel, any being as good a spelling as another. A described member is read
// as the members it holds, so the advice names one of them.
const unionPeer = (schema: Internal): Internal =>
  schema.anyOf?.flatMap(B_unionDescribed).find((variant) => !(tagFlags[variant.type]! & (16 | 32 | 32768))) || schema;

// The pair, the member the pair leaves open, and the two ways to close it:
// convert it from (or to) the other side, or declare it never there.
const unionInvalid = (
  input: Val,
  source: Internal,
  target: Internal,
  member: Internal,
  onSource: boolean,
): never => {
  const it = inputExpression(member);
  const peer = unionPeer(onSource ? target : source);
  // Not a conversion that is itself refused: then only S.never is left. Nor
  // the text the reason would write instead, which leaves the pair as open.
  const textless = unionTextless(member, peer, true);
  const conversion = onSource
    ? `${it} -> ${inputExpression(peer)}`
    : `${inputExpression(peer)} -> ${it}`;
  return unionAmbiguous(input, source, target, `Should ${it} be decoded or ignored? Choose ${textless ? `S.never -> ${it}: ${textless}` : `with S.to for ${conversion}, or S.never -> ${it}`}`);
};

// The spelling that converts a const into the first of `consts` both ways,
// the others declared never produced.
const unionChoose = (source: Internal, consts: Internal[]): string => {
  const to = `S.literal(${inputExpression(source)}).with(S.to, S.literal(${inputExpression(consts[0]!)}))`;
  return `Choose one with S.to, such as ${consts.length > 1 ? `S.union([${to}${consts.slice(1).map((other) => `, S.never.with(S.to, S.literal(${inputExpression(other)}))`).join("")}])` : to}`;
};

const unionAmbiguous = (input: Val, source: Internal, target: Internal, why: string): never =>
  B_invalidOperation(input, `Ambiguous ${inputExpression(source)} -> ${inputExpression(target)}. ${why}`);

// ── Normalize → Analyze → Plan → Emit ────────────────────────────────────────

// A nested union of plain scalar arms read from an unknown value: each arm's
// case is its narrow alone, so the union's dispatch is one condition (unionEmit's
// `pure`), which guards its case like any member's. Its own refinement runs past
// that guard. Only scalars, 19518 = string | number | boolean | undefined | null
// | bigint | NaN | symbol: anything else may emit a body that fails.
const unionHoists = (schema: Internal): boolean =>
  unionIsNoop(schema) &&
  schema.anyOf!.every(
    (arm) =>
      !arm.refiner &&
      !arm.inputRefiner &&
      !arm.format &&
      (arm.anyOf ? unionHoists(arm) : !!(tagFlags[arm.type]! & 19518)),
  );

const unionAnalyze = (
  sourceMask: number,
  flags: number,
  sourceTag: number,
  variants: Internal[],
  source: Internal,
  nan: number
): UnionMember[] => {
  const out: UnionMember[] = [];
  const unknownSource = sourceTag & 1;
  const sourceBoundary = sourceTag & (256 | 512);
  const unionSource =
    sourceBoundary &&
    sourceMask !== ~0;
  const sourceRaw = unionSource ? unionRaw(unionRefDef(source) || source) : 0;
  const sourceDiscriminator = unionDiscriminator(source);
  const exact = flags & 1;
  const broadObject = flags & 64;
  const broadNumber = flags & tagFlags[numberTag]!;
  const numberish = tagFlags[numberTag]! | 2048;
  for (let i = 0; i < variants.length; i++) {
    const s = variants[i]!;
    // A recursive member is dispatched as the definition its ref names, where
    // the operation can resolve one to a concrete type, and claims what a union
    // definition's arms accept (`S.json` never takes `undefined`). An opaque
    // member claims every type, so `S.optional(self)` tried the recursive call
    // on `undefined` and caught its throw at every leaf of a tree. The case
    // still calls through the ref, so the definition compiles once.
    const def = s.type === refTag ? refDefinition(s) : U;
    const defTag = def === U ? 0 : tagFlags[def.type]!;
    const view = def !== U && !(defTag & (1 | 256 | 512)) ? def : s;
    const tag = tagFlags[view.type]!;
    const inputMask = unionMask(defTag & 256 ? def! : view, 1, nan);
    // A document reads an absent or `null` field for an `undefined` const, so
    // the const tags nothing there.
    let d = unionDiscriminator(s);
    if (source.flags & 16 && d !== U && d[1] === U) d = U;
    // Two refs are one runtime type only as one schema: `S.json` and a
    // recursive member are both refs.
    const same = unionRuntimeSame(source, s) && !(s.type === refTag && s !== source);
    const discriminatorDisjoint =
      sourceDiscriminator !== U &&
      d !== U &&
      same &&
      sourceDiscriminator[0] === d[0] &&
      !unionLiteralEqual(sourceDiscriminator[1], d[1]);
    const accepts =
      !(tag & 32768) &&
      !unionNeverLink(s) &&
      !discriminatorDisjoint &&
      (!exact ||
        (isLiteral(s)
          ? unionLiteralEqual(s.const, source.const)
          : sourceMask & inputMask));
    // A union source's own tags: through the `typeof` widening, a `Date` would
    // count as native to `S.json`'s objects.
    const native = (unionSource ? sourceRaw : sourceMask) & tag;
    const raw = tag & (1 | 256 | 512) ? unionRaw(defTag & 256 ? def! : view) : 0;
    const coerces =
      accepts &&
      !unknownSource &&
      !(unionSource ? native : same);
    const output = unionOutput(s);
    const traits = unionTraits(s);
    const sourceDeopt = sourceBoundary && (!unionSource || coerces);
    const effect =
      output.type === neverTag
        ? 3
        : (traits & 4) || sourceDeopt
          ? 4
          : coerces || (traits & 8)
            ? 2
            : (traits & 1) || (tag & (64 | 128 | 8192 | 512 | 256))
              ? 1
              : 0;
    out[i] = {
      i,
      s,
      m: accepts
        ? unknownSource
          ? inputMask
          : unionSource
            ? native
              ? inputMask
              : s.type === undefinedTag && (sourceMask & 32)
                ? 32
                : s.type === nullTag && (sourceMask & 16)
                  ? 16
                  : // `unknown`, a nested union or a ref takes what its arms
                    // take as they are, an empty value or `NaN` by whichever
                    // empty value the source has (JSON's `null` stands for
                    // both). Past
                    // that, reached only by coercion. Every built-in cross-tag
                    // coercion parses a string (`BigInt`, `Number`, `new
                    // Date`), so a source that can produce one is assumed to be
                    // coerced through it - narrow enough to keep the case out
                    // of an unnecessary fallback. With no string in the source
                    // that guess describes nothing, and claiming too little
                    // would let the dispatch raise where a later member should
                    // have run, so fall back to "any type the source produces".
                    (raw & sourceRaw) |
                    (raw & (16 | 32 | 2048) ? sourceMask & 48 : 0) |
                    (sourceMask & 2 ? 2 : sourceMask)
            : sourceMask
        : 0,
      o: !!accepts && output.type !== neverTag,
      e: effect,
      f:
        (traits & 7) |
        (effect ? 1 : 0) |
        (sourceDeopt ? 4 : 0) |
        ((!unknownSource && same) || (tag & (1 | 256 | 512 | 4096 | 32768)) ? 16 : 0) |
        (unknownSource && s.type === anyOfTag && unionHoists(s) ? 32 : 0),
      p:
        (s.type === objectTag && nestedLoc in s.properties!) ||
        (broadObject && (tag & (128 | 8192))) ||
        (broadNumber && (tag & 2048))
          ? 0
          : d !== U
            ? 1
            : 2,
      // An env var is `string | undefined`, so it never shares a string
      // group's `typeof` dispatch.
      k: tag & 8192 ? view.class : view.format === "env" ? view.format : view.type,
      n: unionNarrowSchema(view),
      r: tag & (64 | 8192)
        ? 64 | 8192
        : tag & numberish
          ? numberish
          : unionWiden(tag, nan),
      d,
    };
  }
  return out;
};

const unionPlan = (members: UnionMember[]): UnionGroup[] => {
  const sequence: (UnionBucket | UnionGroup)[] = [];
  const active: (UnionBucket | undefined)[] = [];
  const priority: (UnionBucket | undefined)[] = [];

  // `total` - types some member accepts *totally*: effect 0 takes every value its
  // type narrow admits and hands it back untouched. `effects` - types some member
  // that changes the value accepts.
  let total = 0;
  let effects = 0;
  for (let i = 0; i < members.length; i++) {
    const member = members[i]!;
    if (member.e > 1) {
      effects |= member.m;
    } else if (!member.e) {
      total |= member.m;
    }
  }

  for (let i = 0; i < members.length; i++) {
    const member = members[i]!;
    // A pass-through member accepting no type beyond what some total member
    // already covers is dead, whichever side of it that member sits on: both
    // produce the input unchanged, so which one a value reaches is unobservable,
    // and a value the total member rejects was outside both. Dropping it before
    // anything is compiled is what collapses `"a" | string | "b"` to one narrow.
    //
    // Two things make a member observable despite passing its value through:
    //
    //   - It can raise a *foreign* error (`f & 2`) - a getter the walk can't see.
    //     That escapes the union rather than reading as "this one didn't match",
    //     so running it is the observable part, not what it returns.
    //   - A member that *does* change the value accepts one of the same types. It
    //     may sit anywhere, because dropping a pass-through hands its values to
    //     whatever runs next: `S.literal(-0) | string-from-number | number`
    //     decodes 0 to `-0` only because the literal claims it first.
    //
    // Only validating members are dropped, never a total one - two total members
    // for a type would each read as covered by the other and both vanish. Nothing
    // is lost by keeping them: they share a group, and `unionEmit` collapses their
    // empty conditions into the one narrow anyway.
    if (
      member.m === 0 ||
      (member.e === 1 && !(member.f & 2) && !(member.m & (effects | ~total)))
    ) {
      continue;
    }

    const bucketed =
      member.r !== ~0 &&
      (member.m & ~member.r) === 0;
    // Field discriminants prove members don't compete, so payload opacity
    // must not exclude them - that stranded later TAGs behind a type-narrow
    // miss (#392). Coercing literals stay ungrouped: a later same-type
    // catch-all would wrap them in try/catch longer than sequential checks.
    const compatible =
      member.e < 2 ||
      (member.d !== U && (member.e === 4 || member.d[0] !== ""));
    let bucket = bucketed
      ? member.p === 0
        ? priority[member.r] || active[member.r]
        : active[member.r]
      : U;

    // One walk of the bucket settles everything positional about this member:
    // which group it joins, whether a broad group is already placed, and which
    // other groups it closes. Closing on a bucket the split below then abandons
    // is harmless - that bucket leaves `active`, so nothing can join it again.
    //
    // A member joins a group that is still open, holds the same runtime type, and
    // sits on the same side of the pass-through boundary - unless both carry
    // the same discriminant key, in which case they never compete and the
    // effect cut would only strand a later TAG behind this group's type
    // narrow (#392). Tier is deliberately *not* part of the test: tiers order
    // groups by specificity, and specificity between two members of one type
    // that both hand the value back is unobservable, so they belong under one
    // narrow. Tier 0 is the exception - it holds what must be tried first (an
    // exact NaN, a nested object), and folding one into a broader group would
    // bury it behind that group's own members.
    let open: UnionGroup | undefined = U;
    let broad = false;
    if (bucket !== U) {
      for (let j = 0; j < bucket.t.length; j++) {
        const group = bucket.t[j]!;
        const first = group.a[0]!;
        broad ||= group.p === 2;
        if (
          open === U &&
          compatible &&
          group.o &&
          first.k === member.k &&
          ((first.e < 2) === (member.e < 2) ||
            (first.d !== U && first.d[0] === member.d?.[0])) &&
          (group.p === 0) === (member.p === 0)
        ) {
          open = group;
        } else if (group.o && (group.m & member.m)) {
          group.o = false;
        }
      }
    }

    for (const key in active) {
      const other = active[+key]!;
      if (other !== bucket && (other.m & member.m)) {
        delete active[+key];
      }
    }

    if (!bucketed) {
      for (const key in priority) {
        if (priority[+key]!.m & member.m) {
          delete priority[+key];
        }
      }
      sequence.push(unionGroup(member));
      continue;
    }

    // Flattening would hoist a discriminated member ahead of a broad one already
    // in this bucket, changing which member a value reaches - so it starts a
    // bucket of its own instead. Unless it joins that member's own group, where
    // the two are ordered against each other by the chain rather than by tier.
    if (bucket !== U && open === U && member.p === 1 && broad) {
      delete active[member.r];
      bucket = U;
    }

    if (bucket === U) {
      bucket = {
        m: 0,
        t: [],
      };
      active[member.r] = bucket;
      priority[member.r] ||= bucket;
      sequence.push(bucket);
    }
    bucket.m |= member.m;

    if (open !== U) {
      open.a.push(member);
      open.m |= member.m;
      open.f &= ~16;
    } else {
      const group = unionGroup(member);
      group.o = compatible;
      bucket.t.push(group);
    }
    if (!compatible) {
      delete active[member.r];
    }
  }

  const plan: UnionGroup[] = [];
  for (let i = 0; i < sequence.length; i++) {
    const item = sequence[i]!;
    if ("a" in item) {
      plan.push(item);
    } else {
      // Stable, so groups of one tier keep the order they were opened in.
      plan.push(...item.t.sort((a, b) => a.p - b.p));
    }
  }

  // A ref to a union has no narrow to guard its case, and neither has a nested
  // union the factory kept whole, unless its dispatch fuses into the case
  // condition (member bit 32): its own fallback (a refined arm beside a plain
  // one) or a converted value in front of it prevents that. Unguarded, once no
  // later group shares a type with it, it stops falling through and would
  // shadow them all.
  // It runs after the groups it shares no type with instead - order between
  // disjoint groups is unobservable - and before the first one it does share
  // a type with. It still falls, into that group or the union's own failure,
  // so a value it refuses is reported against the whole union.
  for (let i = plan.length; i--; ) {
    const group = plan[i]!;
    const head = group.a[0]!;
    if (
      group.a[1] ||
      !(head.n.type === refTag || (head.n.type === anyOfTag && !(head.f & 32))) ||
      group.m === ~0
    ) continue;
    group.f |= 8 | 2;
    let to = i;
    while (plan[to + 1] && !(plan[to + 1]!.m & group.m)) to++;
    plan.splice(to, 0, ...plan.splice(i, 1));
  }

  const later: (UnionOverlapSummary | undefined)[] = [];
  let laterMask = 0;
  let laterBroad = 0;
  for (let i = plan.length - 1; i >= 0; i--) {
    const group = plan[i]!;
    let key: unknown = U;
    let values: Set<unknown> | undefined;
    for (let j = group.a.length - 1; j >= 0; j--) {
      const member = group.a[j]!;
      const d = member.d;
      const conflict =
        d === U || key === false || (key !== U && key !== d[0]);
      if (
        key !== U &&
        (conflict || values!.has(d[1]))
      ) {
        member.f |= 8;
        group.f |= 2;
      }
      if (conflict) {
        key = false;
      } else {
        key = d[0];
        (values ||= new Set()).add(d[1]);
      }
    }
    const head = group.a[0]!;
    const route = head.r;
    const semantic = later[route];
    let overlaps =
      !!(laterMask & group.m) &&
      (!!(laterBroad & group.m) ||
        key === false ||
        semantic === U ||
        semantic === false ||
        semantic[0] !== key);
    if (!overlaps && key !== false && semantic !== U && semantic !== false) {
      for (const value of values!) {
        if (semantic[1].has(value)) {
          overlaps = true;
          break;
        }
      }
    }
    // The narrow's type, not the member's: a recursive member the dispatch
    // resolved to its definition's type is no longer a boundary to it, and
    // anything later that could take its value already overlaps above.
    if (
      overlaps ||
      (laterMask &&
        (tagFlags[head.n.type]! & (1 | 256 | 512 | 4096 | 32768)) &&
        (head.s.to !== U || head.s.parser !== U))
    ) {
      group.f |= 8 | 2;
    }
    if (route !== ~0 && (group.m & ~route) === 0) {
      if (key === false) {
        later[route] = false;
      } else if (semantic === U) {
        later[route] = [key as string, values!];
      } else if (semantic !== false) {
        if (semantic[0] !== key) {
          later[route] = false;
        } else {
          for (const value of values!) {
            semantic[1].add(value);
          }
        }
      }
    } else {
      laterBroad |= group.m;
    }
    if (laterMask & group.m) {
      group.f |= 32;
    }
    laterMask |= group.m;
  }
  return plan;
};

const unionEmit = (
  input: Val,
  self: Internal,
  // What a failure names - `self` less any arm the conversion dropped.
  expectedSchema: Internal,
  plan: UnionGroup[],
  toPerCase: Internal | undefined,
  trustedSelf: boolean,
  // 2 when the union met its source as a const a member spells exactly.
  exact: number,
  // The variants as `expectedSchema` holds them, by member index.
  named: Internal[],
  // Why the members dropped before the cases met no value; the cases add theirs.
  lost: string[]
): Val => {
  const initialInline = input.i;
  let output = B_refine(input);
  // An async case only has to be awaited so that its rejection can be caught and
  // the value handed to a later group - which is exactly where a group is marked
  // for fallback. With no fallback anywhere, the sole async case's promise is
  // returned unawaited, saving the async wrapper.
  const awaitAsync = plan.some((group) => group.f & 2);
  const outputBySource: (Internal | undefined)[] = [];
  const salvaged: SuryErrorRecord[] = [];
  let rethrowEmbed = "";
  const g = input.g;
  // What the dropped cases met no value as, and the variants they were.
  const found = g.d, dropped: Internal[] = [];
  // Only a case a value converts into from outside the union is dropped: a
  // member whose own pipeline meets no value is refused, as it is on its own.
  const drops = toPerCase !== U || self.flags & 128 || (!trustedSelf && input.s.type !== unknownTag);
  // Whether a case dropped for the value reaching it rather than across the
  // union's own link.
  let outside = false;
  // A dropped case's code is never spliced in, so neither are the raises,
  // jumps and failure list it counted. A field it read through a var still
  // declares it. Restoring `g.o` also ends the hand-off (32) the parse loop
  // sets past a member's link, which it leaves to this.
  const reach = (val: Val, described?: boolean, options = 0): Val | undefined => {
    // Past its own link a case drops into `cross`, and past a link the union
    // holding this one handed it, into that union's list.
    const dead: Drops | undefined = (g.d = drops ? [] : U), cross: Drops | undefined = dead && toPerCase !== U ? [] : U, t = g.t, j = g.j, kj = g.kj, o = g.o, list = failures;
    if (dead) dead.p = cross || dead;
    if (cross) cross.p = found?.p;
    g.o |= options;
    try {
      const out = parse(val);
      const why = cross ? dead!.concat(cross) : dead;
      if (!why?.some((reason) => reason || described)) return out;
      if (!cross?.length) outside = true;
      lost.push(...why);
      g.t = t;
      g.j = j;
      g.kj = kj;
      failures = list;
    } finally {
      g.d = found;
      g.o = o;
    }
  };
  const wanted = !(g.o & 4096);
  // Where the union's own failure goes. A dispatch that may end up inside an
  // async function can't jump out of it, so it raises.
  const offer = g.x as UnionExit | undefined;
  const outer = g.o & 1 && awaitAsync ? U : offer;
  const refuse = outer ? outer.r || outer : offer?.r && offer.m;
  // The member failures the union's failure lists, named on first use.
  let failures = "";
  const failuresVar = (): string => (failures ||= B_varWithoutAllocation(g));
  // "none of these matched", built the way every other failure is: the union's
  // own schema is the site's, the value and whatever the members had to say
  // about it are the failure's.
  let aggregate = "";
  const unionFailure = (): string => {
    if (!aggregate) {
      // Built on the first failure, as every other site is (builder.ts).
      let site: object;
      const snap = B_pathSnap(input);
      // What the cases found: the records a compile salvaged, then the list the
      // cases recorded into, newest first, each node led by the one before it
      // (`keep`) - `[, record]`, or `[, builder, value, path?]` built only now
      // that it is read.
      aggregate = B_embedPure(input, (v: unknown, found?: unknown[], path?: Path) => {
        const errors: unknown[] = [];
        for (let n = found; n; n = n[0] as unknown[] | undefined) {
          errors.unshift(n.length < 3 ? n[1] : (n[1] as Function)(n[2], n[3]));
        }
        errors.unshift(...salvaged);
        return errorAt(
          (site ??= errorSite(expectedSchema, unknown)),
          path ?? snap!,
          v,
          (errors.length ? errors : U) as SuryErrorRecord[] | undefined,
        );
      });
    }
    const path = B_pathArg(input);
    return `${aggregate}(${input.v()}${failures ? `,${failures}` : path ? ",void 0" : ""}${path})`;
  };
  // The union's failure, where the chain ends.
  const final = (): string => {
    const jump = refuse?.(unionFailure);
    if (jump !== U) return g.j++, jump;
    B_markThrow(input);
    return `throw ${unionFailure()}`;
  };
  // Leaving a labelled block, with what the case found recorded on the way.
  // The label is named on first use, so a block nothing leaves carries none.
  const jumpOut = (label: { l?: string }) => (error?: Failure): string =>
    `${wanted && error ? `{${keep(error(true))};` : ""}break ${(label.l ||= `l${++g.v}`)}${
      wanted && error ? "}" : ""
    }`;
  // The chain's end, which a failure reaches once a case has recorded what it
  // found: from then on a failure joins the others under the union's.
  const end: { l?: string } = {};
  const toEnd = jumpOut(end);
  // The exit every case inherits. Nothing recorded yet: a failure is the one
  // the case found, precisely.
  const fail = (error?: Failure): string | undefined =>
    recorded ? toEnd(error) : error ? outer?.(error) : final();
  // Before any case has recorded, a failure is the case's own and goes out
  // through `outer`, so a container in the case collects if the operation
  // does. Without an `outer` the dispatch may be wrapped in an async function,
  // which the labels around it can't be reached from: a container there that
  // collected raises what it has already recorded instead (`settledTag`).
  const collects = B_collects(g);
  if (collects && outer === U) {
    const nothingMore = B_embedPure(input, { t: settledTag, l: [] });
    g.y = () => (B_markThrow(input), `throw ${nothingMore}`);
  }
  (fail as UnionExit).k = () => collects && !recorded;
  const collected = g.kj;
  const rethrow = (): string => (rethrowEmbed ||= B_embed(input, getOrRethrow));
  // What a case that raised does with the error it caught: records it where
  // the union's failure will read it.
  const keep = (error: string): string =>
    wanted ? `${failuresVar()}=[${failures},${error}]` : error;
  // Emits a linear fallback chain: every alternative that fails hands the value to
  // the next one, and the last failure is the union's. A failed check hands over by
  // breaking out of its case's block (`unionEmit`'s `enter`); a `try` is left
  // only for a case whose code can still raise - a refiner's own throw, an opaque
  // embed (a recursive schema's operation, `S.json`'s walk), an awaited async
  // case. An alternative whose failure is provably terminal hands over nothing
  // and fails with its own precise error instead.
  const emitChain = (cases: UnionCase[], top?: boolean): string => {
    // The end of a group's chain is the group failing, which is whatever its
    // members' exit is; only the union's own chain ends in the union's failure.
    const ending = top ? final : () => g.x!()!;
    if (cases.length === 1 && !cases[0]!.l && !(top && end.l)) {
      const c = cases[0]!;
      if (c.b === "" && c.c === "") return "";
      if (c.b === "") {
        return `if(!(${c.c}))${B_block(ending())}`;
      }
      if (c.c === "") return c.b;
      return `if(${c.c}){${c.b}}else${B_block(ending())}`;
    }

    let code = "";
    let caught = false;
    let exhaustive = false;
    // Whether the arm just emitted ends in a `try` or a label that hands control
    // onward rather than a `break`. Set by `attempt`, not read off the arm's first
    // character: a body that itself opens with `try{JSON.parse` is a closed arm.
    let open = false;

    // The case's code with its condition taken as given - the shared shape between
    // a lone `if(cond){…}` and one arm of a run that tests `cond` once. A `try` or
    // labelled arm hands control to whatever follows it; every other form breaks,
    // which ends its block and needs no trailing `;`.
    const attempt = (c: UnionCase, idx: number): string => {
      open = false;
      if (c.b === "") return "break";
      let arm = `${c.b}break`;
      // A `try` is needed when the case can raise and either a later alternative
      // could still accept the value or an earlier one is already relying on the
      // chain to carry its failure forward. One whose union raised its refusal
      // catches that alone, so the rest fails as it does where the union jumps.
      if (c.q) {
        caught = open = true;
        arm = `try{${arm}}catch(x){if(x!==${c.q})throw x}`;
      } else if ((c.f & 1) && ((c.f & 8) || caught)) {
        caught = open = true;
        // A terminal case - one only present because an *earlier* one needs the
        // chain to carry its failure - records and lets control reach the chain's
        // own fail, so the error keeps its "Expected A | B | C" framing. Every case
        // after it is guarded by a condition the value has already been proven not
        // to satisfy, so reaching them costs a few false tests.
        //
        // Unless one of them has no condition at all: that one would run, fail on a
        // type it was never offered, and add a reason the value could never have
        // matched - 4.7x on a 24-member union. Only then is the fail worth inlining
        // here, because a second spread call site in a `catch` is not free: it cost
        // 6x on the small instance-dispatch schemas when emitted unconditionally.
        arm = `try{${arm}}catch(x){${keep(`${rethrow()}(x)`)}${
          !(c.f & 8) && unconditional > idx ? `;${g.x!()!}` : ""
        }}`;
      }
      if (c.l) {
        open = true;
        arm = `${c.l}:{${arm}}`;
        // A terminal case left by a jump, the way the `try` above is left: the
        // chain's own fail, where a later case would run with no condition.
        if (!(c.f & 8) && unconditional > idx) arm += `${g.x!()!};`;
      }
      // A case that hands over what it found by a jump carries its failure
      // forward just as one whose `try` does.
      if (c.f & 8 && c.f & 4) caught = true;
      return arm;
    };

    // The last case that runs whatever reaches it, so `attempt` can tell whether
    // anything after a terminal case would actually execute.
    let unconditional = -1;
    for (let idx = 0; idx < cases.length; idx++) {
      if (cases[idx]!.c === "") unconditional = idx;
    }

    // The condition of the case just emitted.
    let last = "";

    for (let idx = 0; idx < cases.length; idx++) {
      const c = cases[idx]!;
      // Members that narrow the same way - two variants of one tuple shape, two
      // objects behind the same discriminant - share the test. Only the case
      // *immediately* before qualifies: a case in between with a different
      // condition could accept a value these two also accept, and pulling the
      // later one back past it would change which member wins.
      const shared = c.c !== "" && c.c === last;
      // Behind a condition the previous case already accepted outright, this one
      // can never run. Dropping it is what removes the unreachable second
      // `if(i===void 0){…}` an `optional`-of-`optional` used to emit.
      if (shared && !open) continue;

      const arm = attempt(c, idx);
      last = c.c;

      if (shared) {
        code = `${code.slice(0, -1)}${arm}}`;
      } else if (c.c === "") {
        // Nothing left to test: this alternative accepts every value that reaches
        // it, so unless it can fail nothing after it is reachable.
        code += arm;
        if (!open) {
          exhaustive = true;
          break;
        }
      } else {
        // `if(cond)break;` beats `if(cond){break}` by two characters, and a case
        // that accepts without running anything is the commonest shape there is.
        code += arm === "break" ? `if(${c.c})break;` : `if(${c.c}){${arm}}`;
      }
    }

    // Read only now: an arm's inlined failure can be the first to reach the end.
    const label = top ? (end.l || "") : "";
    const tail = !exhaustive || label ? ending() : "";
    return `for(;;){${label ? `${label}:{${code}}` : code}${tail[0] === "{" ? tail.slice(1, -1) : tail}}`;
  };
  // A case a later one may still accept leaves its own block on failure, so the
  // next case runs - and so does any case once an earlier one has handed a
  // failure on, which is what a `try` around it did: a planner that calls a
  // case terminal is trusted only while nothing has fallen through yet. Set for
  // the stretch that emits the case and put back by the function `enter`
  // answers, which names the label if anything left by it. A terminal case
  // before that keeps the exit it found, and with `refusalFalls` only a union
  // kept whole in it leaves by the label, when it refuses the value.
  const enter = (falls: number, refusalFalls?: boolean): (() => string | undefined) => {
    const x = g.x, label: { l?: string } = {};
    if (falls) g.x = jumpOut(label);
    else if (refusalFalls) {
      const exit: UnionExit = (error) => fail(error);
      exit.k = (fail as UnionExit).k;
      exit.r = jumpOut(label);
      exit.m = (error) => {
        B_markThrow(input);
        return `${wanted && error ? `{${keep(error(true))};` : "{"}throw ${(exit.q ||= B_embedPure(input, unionRefused))}}`;
      };
      g.x = exit;
    }
    return () => ((g.x = x), label.l);
  };
  // A case that hands over by recording what it found makes every later
  // failure on the same chain the union's, so it is known before the next case
  // is emitted. A group's own chain puts it back unless the group hands over
  // too: a member of a later group never ran after it. Nor does a case the
  // chain drops (`emitChain`'s `shared && !open`): the same condition as
  // the last case that runs, which accepted it without handing anything on.
  let recorded = false;
  const settle = (c: UnionCase, chain: UnionCase[]): UnionCase => {
    let last: UnionCase | undefined;
    for (let i = chain.length; !last && i--; ) if (!(chain[i]!.f & 16)) last = chain[i];
    if (
      last &&
      c.c !== "" &&
      c.c === last.c &&
      (last.b === "" || !(last.l || (last.f & 1 && (last.f & 8 || recorded))))
    ) {
      c.f |= 16;
      recorded = c.s;
    } else if (c.f & 8 && c.f & (1 | 4)) recorded = true;
    chain.push(c);
    return c;
  };
  g.x = fail;
  // Trusting a case's discriminant requires it to actually discriminate:
  // unique among every member's (two ReScript variants can share their first
  // literal field, e.g. `TAG: "Connective"`, and only differ on a later one),
  // and no *other* member may accept this member's runtime type. The second
  // half is what makes "the value passed the union" mean "the value matches
  // this variant": in `S.union([{kind: "a", v: S.string}, S.unknown])`,
  // `{kind: "a", v: 1}` is accepted by `unknown`, and the `kind` discriminant
  // then routes it to the first case - which must still check `v`. Comparing
  // acceptance masks rather than type keys is what catches the broad member;
  // `unknown` keys itself `"unknown"` and would otherwise look disjoint from
  // every object.
  const unionDTrusted = (member: UnionMember): boolean => {
    const d = member.d!;
    const tag = tagFlags[member.s.type]!;
    for (const group of plan) {
      for (const m of group.a) {
        if (m === member) continue;
        if (m.d !== U ? m.d[0] === d[0] && unionLiteralEqual(m.d[1], d[1]) : m.m & tag) {
          return false;
        }
      }
    }
    return true;
  };
  const compile = (
    member: UnionMember,
    source: Val,
    target: Val,
    falls: number,
    // The group's exit already leaves to where this case's own block would.
    inherit?: boolean,
    refusalFalls?: boolean
  ): UnionCase | undefined => {
    const mark = input.g.t, jumps = g.j, snap = recorded;
    const leave = inherit ? () => U : enter(falls || +recorded, refusalFalls);
    const exit = g.x as UnionExit;
    const caseInput = B_scope(source);
    caseInput.u = true;
    caseInput.t = source.t;
    // Only a described member is read flat with its siblings, so only it
    // reads the const exactly as the union did.
    if (isLiteral(member.s) || member.s.type === anyOfTag) caseInput.w = B_unionDescribed(member.s)[0] !== member.s ? 1 | exact : 1;
    caseInput.io = false;
    caseInput.e = unionRefinedConverts(member.s, input.s.type !== unknownTag && !trustedSelf && !!member.s.anyOf?.some((arm) => arm.type !== input.s.type)) ? unionRefinedPerArm(member.s) : member.s;
    // A value proven to be the group's runtime tag is re-labelled with this
    // member's own narrow, so its claims (not the head's) are what it parses
    // from. Only when the source still is the group narrow: a typed source
    // passes through it unchanged, and an object group may have restored the
    // source's own variant (below) - both stay.
    // From a trusted source, a member no other one shares a type with is
    // proved by the group's narrow, so it parses from itself: a `decode` stays
    // trusted below it and runs only its refinements. Not a member dispatched
    // without a narrow, whose own checks are the dispatch, nor a literal, whose
    // value a `decode` checks even standing alone.
    const sole =
      trustedSelf &&
      !isLiteral(member.s) &&
      plan.every((group) => group.a.every((m) => m === member || !(m.m & member.m)));
    // A recursive member parses from what the union was handed, never from a
    // narrow: its compiled definition is memoized per source schema, and a
    // fresh narrow per case would compile it anew at every level, forever.
    if (member.s.type === refTag && member.n.type !== refTag) caseInput.s = sole ? member.s : input.s;
    else if (source.s === target.e) caseInput.s = sole && source !== input ? member.s : member.n;
    // Trusted source + a field discriminant to dispatch on: the case converts
    // from its own variant instead of re-validating from unknown - what makes
    // `decode` skip member validation the way a typed object does. Restricted
    // to field-discriminated members (a literal or scalar member's validation
    // check IS its dispatch condition) that can't fall through (a falling
    // member is re-dispatched by its body failing, which a trusted body never
    // does). The discriminant equality, which trusted compilation no longer
    // emits as a hoisted check, is added to the dispatch condition below.
    const trustedD =
      trustedSelf &&
      member.p === 1 &&
      !(member.f & 8) &&
      member.d![0] !== "" &&
      unionDTrusted(member)
        ? member.d
        : U;
    if (trustedD !== U) caseInput.s = member.s;
    let caseOut: Val | undefined;
    try {
      caseOut = reach(caseInput, B_unionDescribed(member.s)[0] !== member.s, 4);
    } catch (exn) {
      leave();
      if (!(self.flags & 64)) throw exn;
      salvaged.push(getOrRethrow(exn));
      return U;
    }
    if (!caseOut) {
      leave();
      dropped.push(named[member.i]!);
      return U;
    }
    if (member.o) outputBySource[member.i] = caseOut.s;
    const cond: HoistCond = { c: "", h: [] };
    // Hoist the type narrow even when the member can fall through. A value the
    // narrow rejects could never have been accepted by this member, so skipping
    // it with `if(cond)` reaches the next member exactly like catching would -
    // but without re-emitting the narrow as a statement, without the try/catch
    // when nothing deeper can fail, and without recording a "reason" for a
    // member the value was never plausibly an instance of.
    let body = B_merge(caseOut, cond);
    const label = leave();
    const async = caseOut.f & 1;
    output.f |= async;
    if (caseOut.t) {
      output.t = true;
      const itemVar = target.v();
      if (async || caseOut.i !== itemVar) {
        body += `${itemVar}=${async && awaitAsync ? "await " : ""}${caseOut.i};`;
        // The one assignment into the operation's own parameter; `make*`
        // reads this to know the parameter is no longer the value it was given.
        if (itemVar === operationArgVar) input.g.r = true;
      }
    }
    if (trustedD !== U) {
      const dSchema = ((member.s.properties || member.s.items) as Record<
        string,
        Internal
      >)[trustedD[0]]!;
      const dRead = inlinedProperty(source.v(), trustedD[0]);
      const dCond =
        dSchema.type === nanTag
          ? `Number.isNaN(${dRead})`
          : `${dRead}===${B_inlineConst(caseInput, dSchema)}`;
      cond.c = cond.c ? `${dCond}&&${cond.c}` : dCond;
    }
    return {
      c: cond.c,
      b: body,
      f:
        (body !== "" && input.g.t !== mark ? 1 : 0) |
        (async && awaitAsync ? 2 : 0) |
        (g.j !== jumps ? 4 : 0) |
        falls,
      l: label,
      s: snap,
      q: exit.q,
    };
  };

  const cases: UnionCase[] = [];
  for (let i = 0; i < plan.length; i++) {
    const group = plan[i]!;
    if (group.a.length === 1 && group.f & 16) {
      // A union kept whole falls into the union's own failure as the last
      // case only so that a value it refuses is refused by the whole union,
      // as one no flat member takes is. Anything else that fails in it is as
      // final as a flat member's failure, so it fails the way that one would
      // (specs/union-nested-described-literal-mismatch.yaml).
      const terminal = !recorded && i === plan.length - 1 && group.a[0]!.n.type === anyOfTag;
      const c = compile(group.a[0]!, input, input, terminal ? 0 : (group.a[0]!.f | group.f) & 8, U, terminal);
      if (c !== U) {
        settle(c, cases);
        if (c.c === "" && c.b === "") break;
      }
      continue;
    }

    const mark = input.g.t, jumps = g.j, snap = recorded;
    const labelled = group.f & 8 || +recorded;
    const leave = enter(labelled);
    const before: boolean = recorded;
    // The narrow's own checks run ahead of every member, so they fail with
    // what was recorded before the group.
    const mergeNarrow = (val: Val): string => {
      const members = recorded;
      recorded = before;
      const code = B_merge(val, cond);
      recorded = members;
      return code;
    };
    const groupNarrow = group.a[0]!.n;
    const narrowInput = B_scope(input);
    narrowInput.io = false;
    narrowInput.e = groupNarrow;
    const narrow = reach(narrowInput);
    if (!narrow) {
      leave();
      for (const member of group.a) dropped.push(named[member.i]!);
      continue;
    }
    // The narrow proves the group's runtime tag, but its minimal schema
    // forgets what the source guarantees about that tag's CONTENT - a `S.json`
    // source's object is a dict of json whose fields still need converting (a
    // bigint field arrives as its string form). Restore the source's own
    // same-tag variant as the case input, so a structured case converts from
    // it instead of validating the already-converted shape
    // (specs/jsonstring-union-encode.yaml). Direct single-member cases keep
    // `input.s` and never lose it.
    if (tagFlags[groupNarrow.type]! & (64 | 128)) {
      const resolved = unionRefDef(input.s);
      const sourceVariant =
        resolved !== U && resolved.anyOf !== U
          ? resolved.anyOf.find((v) => v.type === groupNarrow.type)
          : U;
      if (sourceVariant !== U) narrow.s = sourceVariant;
    }
    const inner: UnionCase[] = [];
    for (let j = 0; j < group.a.length; j++) {
      const c = compile(
        group.a[j]!,
        narrow,
        narrowInput,
        group.a[j]!.f & 8,
        !!labelled && group.a.length === 1,
      );
      if (c !== U) {
        settle(c, inner);
        if (c.c === "" && c.b === "") break;
      }
    }
    if (!inner.length) {
      leave();
      continue;
    }

    const cond: HoistCond = { c: "", h: [] };
    let body: string;
    let only: UnionCase | undefined;
    if (inner.every((c) => c.b === "")) {
      if (!inner.some((c) => c.c === "")) {
        const fused = unionOr(inner);
        // A refine, not a push onto `narrow`: when the source already has the
        // group's tag the narrow is the bare scope, and a check on a val with
        // no `prev` has nothing to read its input from.
        body = mergeNarrow(B_refine(narrow, narrow.s, [{ c: () => fused, f: failInvalidType }]));
      } else {
        body = mergeNarrow(narrow);
      }
    } else {
      const narrowCode = mergeNarrow(narrow);
      only = inner.length === 1 ? inner[0]! : U;
      if (only !== U && narrowCode === "") {
        if (only.c !== "") {
          cond.c = cond.c ? `${cond.c}&&${only.c}` : only.c;
        }
        body = only.b;
      } else {
        // Flag 32: a later group still accepts this runtime type. Entering
        // on the type narrow alone would throw+break on a TAG this group
        // does not own and never reach that later group (#392).
        if (inner.length > 1 && group.f & 32 && inner.every((c) => c.c)) {
          const fused = unionOr(inner);
          cond.c = cond.c ? `${cond.c}&&${fused}` : fused;
        }
        body = narrowCode + emitChain(inner);
      }
    }
    const label = leave();
    // Whatever the members recorded reaches the next group only through this
    // group handing over.
    recorded = before || (recorded && !!(group.f & 8));
    settle({
      c: cond.c,
      b: body,
      f:
        (body !== "" && input.g.t !== mark ? 1 : 0) |
        (inner.some((c) => c.f & 2) ? 2 : 0) |
        (g.j !== jumps ? 4 : 0) |
        (group.f & 8),
      // A lone member that took the group's place brings its own label.
      l: label || (only && body === only.b ? only.l : U),
      s: snap,
    }, cases);
    if (body === "" && cond.c === "") break;
  }

  if (!cases.length && !salvaged.length) {
    const reason = [...new Set(lost)].filter(Boolean).join("; ");
    // A union inside another's case drops that case in turn: held flat, its
    // members would leave that union none either. Not where its own link
    // dropped every case, which it refuses as it does on its own. A link
    // handed to it is crossed past the case holding it, as the parse loop
    // crosses one.
    const into = outside || toPerCase === U ? found : self.flags & 32768 ? found?.p : U;
    if (into) into.push(reason);
    else if (reason) B_invalidOperation(input, `Can't decode ${inputExpression(toPerCase ? self : input.s)} -> ${inputExpression(toPerCase || self)}: ${reason}`);
  }
  if (lost.length) {
    expectedSchema = copySchema(expectedSchema);
    expectedSchema.anyOf = expectedSchema.anyOf!.filter((variant) => !dropped.includes(variant));
  }

  // Once an unconditional identity case is reached, preceding identity-only
  // conditions cannot affect the result: every input is accepted unchanged.
  // Erase the whole dispatch instead of emitting a redundant `for(;;)` loop.
  const noop =
    cases.every((c) => c.b === "") && cases.some((c) => c.c === "");
  const pure =
    !noop &&
    cases.length > 0 &&
    cases.every((c) => c.c !== "" && c.b === "");
  const asyncDispatch = cases.some((c) => c.f & 2);
  if (pure) {
    const fused = unionOr(cases);
    g.x = refuse;
    output = B_refine(
      B_refine(output, output.s, [{ c: () => fused, f: failInvalidType }], expectedSchema)
    );
  } else if (!noop) {
    let dispatch = emitChain(cases, true);
    if (failures) dispatch = B_let(input.g, failures) + dispatch;
    if (asyncDispatch) {
      const itemVar = input.v();
      output.i = `(async(${itemVar})=>{${dispatch};return ${itemVar}})(${itemVar})`;
    } else {
      output.cp += dispatch;
    }
  }
  if (!asyncDispatch) output.i = input.i;
  let out: Val;
  if (output.f & 1) {
    output.i = `Promise.resolve(${output.i})`;
    output.v = _notVar;
    out = output;
  } else if (
    output.v === _var &&
    input.cp === "" &&
    output.cp === "" &&
    !pure &&
    initialInline === "i"
  ) {
    input.hd = "";
    input.v = _var;
    input.i = initialInline;
    out = input;
  } else {
    out = output;
  }
  // A case whose children collected still hands its value on: nothing after
  // the union may read it (builder.ts `B_merge`).
  if (g.kj !== collected) out.k = true;
  const outputAnyOf = outputBySource.filter((output) => output !== U && !(output.flags & 262144)) as Internal[];
  out.s = outputAnyOf.length
    ? unionFactory(unionEscaped(outputAnyOf, outputBySource.filter((output) => output !== U && output.flags & 262144) as Internal[]))
    : never_;
  if (toPerCase !== U) {
    out.e = unionOutput(toPerCase);
    if (toPerCase.refiner !== U && !unionTargetOwns(toPerCase) && unionRefinesOnce(self, toPerCase)) return B_markOutput(out);
    out.io = true;
    return out;
  }
  out.e = self;
  // In another union's case, a value no case takes goes on to the members
  // after it, so the input refinement waits past the dispatch for what a case
  // took. With no case writing back, that is the value it was handed.
  return B_markOutput(out, input.g.o & 4 && !output.t ? U : input);
};


export const unionDecoder: Builder = (input: Val) => {
  const self = input.e;
  // The union's own `.to` chain, applied per case during decoding. None when a
  // custom parser owns the conversion, or when the target is the `noValidation`
  // sentinel `S.assertInputOrThrow` appends: fusing that into every case replaces each
  // member's own check with the sentinel's, which silently breaks dispatch.
  // Nor when the target takes a union whole.
  // Left alone, it converts the union's assembled output once instead.
  const toPerCase =
    self.parser === U && self.to !== U && self.to.noValidation !== true && !(self.to.flags & 65536) ? self.to : U;
  // Each side read as the members a described member holds, which a union
  // built apart from it holds flat. A union carrying its own `.to` dispatches
  // on them flat too, so a nullish one is dropped or a const counted as
  // meta-free would.
  const flat = self.anyOf!.flatMap(B_unionDescribed);
  let variants = toPerCase !== U ? flat : self.anyOf!;
  const whole = !!(input.g.o & 16) || (self.to !== U && !!(self.to.flags & 65536));

  if (
    // Already validated against this exact schema.
    (input.io! && input.e === input.s) ||
    (input.s === self && toPerCase === U && variants.every((variant) => unionIsNoop(variant, whole))) ||
    (input.s.type === anyOfTag &&
      toPerCase === U &&
      input.s.anyOf!.flatMap(B_unionDescribed).every((inS, idx) => {
        const s = flat[idx];
        return (
          s !== U &&
          !(tagFlags[inS.type]! &
            (128 | 8192 | 512 | 256 | 64)) &&
          inS.type === s.type &&
          unionLiteralEqual(inS.const, s.const) &&
          inS.to === U &&
          s.to === U &&
          !(whole && (s.refiner !== U || s.inputRefiner !== U))
        );
      }))
  ) {
    return input;
  }

  const initialTagFlag = tagFlags[input.s.type]!;
  // A source typed as this very union was already validated against it (the
  // parse direction reaches here as `unknown`), so a case the discriminant
  // selects can trust its variant's fields the way a typed object does -
  // re-validating them is what made `decode` compile the same code as
  // `parse`. The widening below still runs: dispatch needs the runtime
  // narrows, since the value's variant is only known at runtime.
  // Bit 128 on `self` is the same guarantee arriving second-hand: `unionRewrite`
  // already performed this widening on a union-typed source, so the val no
  // longer names it. Without that, a union serialized as an array item or
  // object field - which reaches the target through `unionEncoder` - would
  // re-validate every field inside the container's loop.
  const trustedSelf = input.s === self || !!(self.flags & 128);
  if (
    (initialTagFlag & 256) ||
    (input.s.encoder === U && (initialTagFlag & 512))
  ) {
    input.s = unknown;
  }

  // A never-slot variant yields to its siblings, but with nothing left to
  // yield to the operation itself is the mistake.
  if (variants.every(unionNeverLink)) {
    B_invalidOperation(
      input,
      `Nothing decodes ${inputExpression(self)}. Every member is S.never`
    );
  }

  const source = input.s;
  const lost: string[] = [];
  variants = unionDropTextless(unionDropNullish(unionDropNullish(variants, source, false), toPerCase, true), toPerCase || source, toPerCase !== U, lost);
  // A dropped arm leaves the error naming what is left: `S.optional(S.string)`
  // rejecting `undefined` says "Expected string". A copy, so a name or message
  // set on the union still wins.
  let expected = self;
  if (variants !== self.anyOf && variants !== flat) {
    expected = copySchema(self);
    expected.anyOf = variants;
  }
  // A shape holding a const where a variant holds another is not that variant.
  // With none left it can never succeed, and is refused, unless a source
  // union's member handed it here (`g.o` 32), where it fails as a value. A
  // list's const items don't count: an empty list holds none of them.
  if (!(tagFlags[source.type]! & 1) && unionShaped(source)) {
    const fit = variants.filter((variant) => !unionShapeMismatch(variant, source, true));
    if (!fit.length && !(input.g.o & 32)) {
      B_invalidOperation(input, `Can't decode ${inputExpression(source)} -> ${inputExpression(self)}: it holds a value none of them does. Choose one with S.to, such as ${inputExpression(source)} -> ${inputExpression(variants[0]!)}`);
    }
    if (fit.length < variants.length) variants = fit;
  }
  const nan = input.g.o & 2 ? 2048 : 0;
  const sourceLiteral = isLiteral(source);
  // A const a described member holds is spelled out as exactly as its own,
  // and so is one an outer union met that way and handed to this member.
  let flags = sourceLiteral && (input.w! & 2 || flat.some((member) => isLiteral(member) && unionLiteralEqual(member.const, source.const))) ? 1 : 0;
  for (let i = 0; i < variants.length; i++) {
    const member = variants[i]!;
    // A recursive object is as broad as a plain one, so an instance arm goes
    // ahead of it.
    const def = member.type === refTag ? refDefinition(member) : U;
    flags |= tagFlags[(def || member).type]! & (64 | tagFlags[numberTag]!);
  }
  const sourceTag = tagFlags[source.type]!;
  // A source that can hold anything constrains nothing, so it can't prove two
  // cases disjoint.
  // Rule 2 - matching some but not all target variants is ambiguous: pass the
  // value through to the matching one, or attempt decoding in definition order?
  // Two sources are never ambiguous: `unknown`, which may already be any of the
  // variant types (so nothing is coerced either way), and a const the target
  // spells out exactly - that variant takes the value as it is, and no other
  // variant can produce it. The rule reads a described or refined member as
  // the members it holds, as its flat copy would be read, while the dispatch
  // keeps it whole.
  if (!(sourceTag & 1) && !(flags & 1)) {
    if (input.g.o & 32 && self.to !== U && self.to.flags & 65536) {
      const own = unionOwn(variants, source);
      if (own.length) variants = own;
    }
    const read = unionDropTextless(unionDropNullish(variants.flatMap((variant) => B_unionHeld(variant, true)), source, false), source, false);
    unionCheckPartial(input, source, self, read, false);
    // A const of a kind none of the target's consts are would be replaced by
    // whichever comes first, as well by any other: two of them leave it
    // ambiguous. Not `null` or `undefined`, which bridge to their opposite.
    // A const of its kind that is none of them can never succeed, unless a
    // source union's member handed it here (`g.o` 32), where it fails as a
    // value.
    const live = sourceLiteral && !(sourceTag & (16 | 32)) ? read.filter((variant) => variant.type !== neverTag && !unionNeverLink(variant)) : [];
    const consts = live.filter(isLiteral);
    const own = consts.filter((variant) => unionSameType(source, variant));
    if (consts.length > 1 && !own.length) unionAmbiguous(input, source, self, `${inputExpression(source)} could become any of them. ${unionChoose(source, consts)}`);
    if (live.length && own.length === live.length && !(input.g.o & 32)) {
      B_invalidOperation(input, `Can't decode ${inputExpression(source)} -> ${inputExpression(self)}: it is none of them. ${unionChoose(source, own)}`);
    }
  }
  // Past the rules, which read it flat: a described member holding only
  // other consts of the source's kind can't take the value, so it isn't
  // dispatched to, as none of those consts is when held flat.
  if (sourceLiteral) {
    const fit = variants.filter((variant) => variant.type !== anyOfTag || !unionDropNullish(B_unionDescribed(variant), source, false).every((member) => unionSameType(member, source) && unionConstMismatch(member, source)));
    if (fit.length) variants = fit;
  }

  // A union carrying its own `.to` converts per variant, so rules 3 and 4 have
  // to resolve the target before it's fused into the cases - appending the whole
  // target union instead would re-enter as an ambiguous rule-2 conversion. The
  // union's own refiners ride along on each variant for the same reason: there
  // is no single pre-conversion output val left to attach them to.
  const named = variants;
  if (toPerCase !== U) {
    // A union arm has nowhere to take a reading, so a link the union carries
    // into a payload of another kind is rejected whole, before the arms could
    // each meet the target as a pair a slot would settle. Ahead of the target
    // owning the dispatch, so `S.json` is named against the union too.
    B_rejectUnsettled(input, toPerCase, self);
    const perCase = unionTargetOwns(toPerCase)
      ? variants.map((v) => (unionOutput(v).type === neverTag ? U : toPerCase))
      : unionResolve(input, self, variants, toPerCase);
    const attach =
      self.refiner !== U || self.inputRefiner !== U ? unionRefinerAttacher(self) : U;
    const handed = unionTargetOwns(toPerCase) ? U : unionHandedRefiner(self, toPerCase);
    variants = variants.map((variant, idx) => {
      const to = unionBridged(variant, perCase[idx], handed);
      return to === U && attach === U && handed === U
        ? variant
        : updateOutput<Internal>(variant, (mut) => {
            if (attach !== U) {
              // Past the arm's own checks where it changes nothing, as
              // `unionRefinedPerArm` says.
              attach(mut, !unionMayConvert(variant));
            }
            if (handed !== U && to === perCase[idx] && unionOutput(variant).type !== neverTag) {
              handed(mut);
            }
            if (to !== U) {
              unionHand(mut, to);
            }
          });
    });
  }

  // A value S.shape places more than once is read by each placement, and a
  // case writes its result back into the var it dispatched on. So does a
  // scope over a converted value whose code was already emitted, such as a
  // field's `.to` read past the object's check: that re-reads as an
  // expression, which a case can't assign to.
  let scoped = input;
  while (scoped.b) scoped = scoped.b;
  let reread = scoped.fz && scoped.prev && scoped.i !== scoped.prev.i;
  for (let read: Val | undefined = input; read && !reread; read = read.b || read.prev) reread = read.sp! > 1;
  if (reread) {
    input = B_next(input, input.v(), input.s, input.e);
    input.v();
  }
  // A converted value is held in a var before any case reads it. A case that
  // converts nothing more carries the inline it was handed, and once a later
  // read materialized the var, the case wrote that inline back over it,
  // building the value a second time.
  if (input.t) input.v();
  // The union swaps in its own exit while it emits, and a compile that throws
  // midway must not leave it behind: json.ts catches a failed parse and parses
  // again on the same operation.
  const exit = input.g.x, y = input.g.y;
  try {
    return unionEmit(
      input,
      self,
      expected,
      unionPlan(unionAnalyze(unionMask(source, 2, nan), flags, sourceTag, variants, source, nan)),
      toPerCase,
      trustedSelf,
      (flags & 1) * 2,
      named,
      lost
    );
  } finally {
    input.g.x = exit;
    input.g.y = y;
  }
};

// Hands a member's output link on to `to`, marking the link (flag 32768) so
// the code compiled past it knows it converts one member of a union. The link,
// a copy made for this union alone, rather than the target, which the
// operation may meet on its own elsewhere.
const unionHand = (link: Internal, to: Internal): void => {
  link.to = to;
  link.flags |= 32768;
};

// A refined union member writes each case back into the var it dispatches
// on, and checks its refinement past the dispatch: once an arm converted, a
// refused value would reach the members after it converted. Such a member is
// refined on each arm instead, before the case writes, as it is held flat.
// `converted` says a typed source of another type reaches it: its arms convert
// that source, and a refinement read past the dispatch would read the source.
const unionRefinedConverts = (schema: Internal, converted: boolean): boolean =>
  schema.type === anyOfTag && (schema.refiner !== U || schema.inputRefiner !== U) && (converted || schema.anyOf!.some(unionMayConvert));

// Conservatively: a ref may resolve to anything, and an object or an array
// arm may build the value anew, so its case writes back whatever its fields do.
const unionMayConvert = (schema: Internal): boolean =>
  schema.to !== U || schema.parser !== U || !!(tagFlags[schema.type]! & (64 | 128 | 512)) || !!schema.anyOf?.some(unionMayConvert);

// An input refinement goes on the head of an arm, an output one on its tail:
// an arm linked on reads a different value at each end. On an arm that
// changes nothing it runs past the arm's own checks, as it does on the arm
// refined flat: input checks run first, and the arm's own may be output ones
// (a reversed format), so it read values the arm then refused.
const unionRefinedPerArm = (schema: Internal): Internal => {
  const attachOut = unionRefinerAttacher({ refiner: schema.refiner } as Internal);
  const attachIn = unionRefinerAttacher({ inputRefiner: schema.inputRefiner } as Internal);
  const mut = copySchema(schema);
  mut.anyOf = schema.anyOf!.map((arm) => {
    const head = copySchema(arm);
    attachIn(head, !unionMayConvert(arm));
    return updateOutput<Internal>(head, (out) => attachOut(out));
  });
  mut.refiner = mut.inputRefiner = U;
  return mut;
};

// Calls each source refiner at most once so its predicate is embedded once and
// every case references the same `e[N]` - `B_embed` is append-only, so a
// per-case call would duplicate it. Only for the operation and path it was
// built at: a check carries both, and a schema attached here can be compiled
// again elsewhere, as an array's items are when the JSON aggregate writes them
// in a loop of its own.
//
// A member crossing the nullish bridge takes `bridged`: the value an input
// refinement reads is the one it holds once it has crossed, so both run as
// output refinements, the input one first.
const unionRefinerAttacher = (self: Internal): ((mut: Internal, bridged?: boolean) => void) => {
  const cached: [BGlobal, string, Check[]][] = [];
  return (mut: Internal, bridged?: boolean) => {
    for (let n = 0; n < 2; n++) {
      const i = bridged ? 1 - n : n;
      const key = i ? "inputRefiner" : "refiner";
      const source = self[key];
      if (source !== U) {
        const into = bridged ? "refiner" : key;
        const current = mut[into];
        mut[into] = (input: Val) => {
          const at = pathExpr(input.path);
          let hit = cached[i];
          if (hit === U || hit[0] !== input.g || hit[1] !== at) hit = cached[i] = [input.g, at, source(input)];
          return current === U ? hit[2] : current(input).concat(hit[2]);
        };
      }
    }
  };
};

// ── Encoder ──────────────────────────────────────────────────────────────────

// Re-drives the source union with a per-variant target appended, so its decoder
// dispatches over the variants and each one converts independently.
export const unionRewrite = (
  input: Val,
  variants: Internal[],
  map: (variant: Internal, idx: number) => Internal,
  refiner?: Internal["refiner"]
): Val => {
  const anyOf: Internal[] = [];
  const has: Partial<Record<Tag, boolean>> = {};
  for (let idx = 0; idx < variants.length; idx++) {
    const rewritten = map(variants[idx]!, idx);
    anyOf.push(rewritten);
    setHas(has, rewritten);
  }
  const mut = baseSchema(anyOfTag, false, unionDecoder);
  mut.anyOf = anyOf;
  mut.has = has;
  mut.encoder = unionEncoder;
  // The variants above were mapped from `input.s`'s, so the value is already
  // known to satisfy one of them - a fact the `unknown` below throws away. See
  // bit 128 in base.ts: this is the only place allowed to claim it.
  mut.flags = (input.s.flags & 64) | 128;
  if (refiner !== U) mut.refiner = refiner;
  return B_refine(input, unknown, U, mut);
};

// Appends `.to(target)` to every source variant. A variant already ending in
// `never` stays as it is: it's an explicit rejection, not a path to convert.
export const unionRewriteTo = (input: Val, target: Internal): Val =>
  unionRewrite(input, input.s.anyOf!, (variant) =>
    unionOutput(variant).type === neverTag
      ? variant
      : updateOutput<Internal>(variant, (mut) => {
          mut.to = target;
        })
  );


// Whether the union should hand itself to the target untouched - recursive
// schemas and `S.json` decode a union source per variant on their own,
// `S.borsh` takes the union whole (schema flag 65536), and a
// `noValidation` target (`S.assertInputOrThrow`'s result sentinel) discards the value, so
// converting each member into it would replace every member's check with the
// sentinel's. The target itself, not where its links end: a union in front of
// `S.json` still pairs each source member with its own (rule 4), and handed
// the source whole, each member met every one of its variants. A recursive
// member held in a described one counts as one held flat.
const unionTargetOwns = (target: Internal) =>
  target.noValidation === true ||
  target.flags & 65536 ||
  (tagFlags[target.type]! & 512) ||
  (target.type === anyOfTag && target.anyOf!.flatMap(B_unionDescribed).some((v) => tagFlags[v.type]! & 512));

// Applied by the parse loop when a union-typed val meets a different expected
// schema - rules 3 and 4.
export const unionEncoder: Encoder = (input: Val, target: Internal) => {
  B_rejectUnsettled(input, target, input.s);
  if (unionTargetOwns(target)) return input;
  const variants = input.s.anyOf!;
  // A described member's own, read flat as the target's are, before any of
  // them is dropped or checked.
  const flat = unionDropTextless(unionDropNullish(variants.flatMap(B_unionDescribed), target, true), target, true);
  // Consts meeting a const inside a union member are checked,
  // as one const is (literalDecoder), not each replaced by it.
  if (input.u && isLiteral(target) && flat.every((variant) => isLiteral(variant) && !(tagFlags[variant.type]! & (16 | 32)))) {
    unionCheckPartial(input, input.s, target, flat, true);
    return input;
  }
  if (target.flags & 64 && target.anyOf!.length === variants.length) {
    // An already-resolved per-variant mapping (the JSON encoder builds one for an
    // object field): each target variant *is* its source variant plus whatever
    // the caller appended, so it replaces the variant instead of chaining onto
    // it - chaining would run the variant's own pipeline twice.
    const targets = target.anyOf!;
    return targets.every((tv, idx) => tv === variants[idx])
      ? input
      : unionRewrite(input, variants, (_variant, idx) => targets[idx]!);
  }
  const resolved = unionResolve(input, input.s, flat, target);
  if (resolved.every((to) => to === U)) {
    // Nothing to convert - hand the union straight to the target's own decoder,
    // which can then skip re-checking what this union already guarantees.
    // Rewriting would drop the input's type down to `unknown` and force a full
    // re-validation (a second item loop over an array, #284).
    return input;
  }
  const handed = unionHandedRefiner(input.s, target);
  return unionRewrite(input, flat, (variant, idx) => {
    const to = unionBridged(variant, resolved[idx], handed);
    return to === U && (handed === U || unionOutput(variant).type === neverTag)
      ? variant
      : updateOutput<Internal>(variant, (mut) => {
          if (handed !== U && to === resolved[idx]) handed(mut);
          if (to !== U) unionHand(mut, to);
        });
  }, unionRefinesOnce(input.s, target) ? target.refiner : U);
};

// A refined union pairs with a source union as its unrefined self (rule 4),
// its refinement running once. Converting each source member into the refined
// union whole instead (rule 3) let a member's built-in decoder win over the
// nullish bridge: `null` became the string "null". A link taking a union whole
// right past it is handed the refined union whole, past the member each source
// member pairs with. Not past a union holding this one as a member, as
// `T.with(S.to, S.optional(T)).with(S.to, S.borsh)` holds
// `T = S.union(["a", "b"]).with(S.refine, f)`: paired, the value goes on as
// "a" rather than as T, and S.optional(T) meets "a" as a conversion of its
// own, where it runs f again or finds the value ambiguous.
const unionPairsRefined = (source: Internal, target: Internal): boolean => {
  let held = false;
  for (let link = target.to; link !== U; link = link.to) {
    if (held && link.flags & 65536) return false;
    held ||= !!link.anyOf?.some((member) => member.anyOf === target.anyOf);
  }
  return (
    !(source.flags & 64) &&
    (target.refiner !== U || target.inputRefiner !== U) &&
    B_unionIsTransparent(target, true, true)
  );
};

// With nothing past the union and one of the two refinements, the caller runs
// it once: an output refinement on what the pair produced, an input one on the
// value each member hands over. Otherwise each member the target is taken
// apart into carries both, ahead of what follows the union.
const unionRefinesOnce = (source: Internal, target: Internal): boolean =>
  (target.refiner === U) !== (target.inputRefiner === U) &&
  target.to === U &&
  target.parser === U &&
  unionPairsRefined(source, target);

// The target's input refinement, as an output refinement of each source member
// handing it the value: what an input refinement reads, before the member
// taking it converts it.
const unionHandedRefiner = (source: Internal, target: Internal): ((mut: Internal) => void) | undefined =>
  target.inputRefiner !== U && unionRefinesOnce(source, target)
    ? unionRefinerAttacher({ refiner: target.inputRefiner } as Internal)
    : U;

// On the target member a member crossing the nullish bridge becomes, for the
// reason `bridged` gives on `unionRefinerAttacher`.
const unionBridged = (
  variant: Internal,
  to: Internal | undefined,
  handed: ((mut: Internal) => void) | undefined
): Internal | undefined => {
  if (handed === U || to === U || to.type !== unionOpposite(unionOutput(variant))) return to;
  const own = copySchema(to);
  handed(own);
  return own;
};

const unionOpposite = (schema: Internal): Tag | undefined =>
  schema.type === undefinedTag ? nullTag : schema.type === nullTag ? undefinedTag : U;

// Per source variant, the target to append - or `U` for a pass-through, where
// the type check the dispatch already emits is the whole conversion. This is
// where rules 3 and 4 are decided, shared by the encoder and by a union that
// carries its own `.to`.
const unionResolve = (
  input: Val,
  source: Internal,
  variants: Internal[],
  target: Internal,
  // Whether the caller runs a refinement `unionRefinesOnce` leaves to it.
  tail = true
): (Internal | undefined)[] => {
  if (source.flags & 64) {
    return variants.map(() => target);
  }
  if (B_unionIsTransparent(target, true)) {
    return unionResolveToUnion(input, source, variants, target);
  }
  if (unionPairsRefined(source, target)) {
    const bare = copySchema(target);
    // Deleted rather than cleared: a key left behind reads as something the
    // union carries, and a nested meeting would take it whole again.
    delete bare.refiner;
    delete bare.inputRefiner;
    return unionResolveToUnion(input, source, variants, bare, tail && unionRefinesOnce(source, target) ? U : target);
  }
  // Rule 3 - every source variant gets its own built-in decoder to the target.
  // Two targets are never ambiguous: `unknown`, the top type, which decodes
  // nothing; and a `noValidation` target (S.assertInputOrThrow's result sentinel), which
  if (!(tagFlags[target.type]! & 1) && !target.noValidation) {
    unionCheckPartial(input, source, target, variants, true);
  }
  return variants.map((variant) =>
    unionOutput(variant).type === neverTag ? U : target
  );
};

// Rule 4 - no coercion: values pass through to the same-type target variant. The
// two unions must cover each other, with `null`/`undefined` allowed to bridge to
// the opposite nullish variant on the other side.
const unionResolveToUnion = (
  input: Val,
  source: Internal,
  variants: Internal[],
  target: Internal,
  // The refined union `target` stands in for, when each member it takes
  // carries its refinement.
  refined?: Internal
): (Internal | undefined)[] => {
  // What the union does after its member, `S.shape`'s reshape and the links
  // past it, runs after each member it takes.
  const refine = refined !== U ? unionRefinerAttacher(refined) : U;
  const attach =
    target.parser !== U || target.to !== U || refine !== U
      ? (mut: Internal, bridged: boolean, t: number) => {
          if (refine !== U) refine(mut, bridged);
          if (target.parser !== U) mut.parser = target.parser;
          if (target.to !== U) mut.to = t > -1 ? onward![t] : target.to;
        }
      : U;
  const members = target.anyOf!;
  // Read as the members a described member holds, as the source's are.
  const targets = members.flatMap(B_unionDescribed);
  const whole = target.to !== U && target.to.flags & 65536;
  // A union carried on to another union meets it member to member, as what its
  // members produce, the way it would on its own. Handed a member alone, the
  // other union met it as a lone const, where a built-in decoder won over the
  // nullish bridge: null became undefined, and then the string "undefined".
  // Per target member, `U` where its value passes through. Not a union that
  // holds this one whole as a member, which takes the value as that member's:
  // paired member to member, its other members read as values this one never
  // produces.
  let onward: (Internal | undefined)[] | undefined;
  if (target.parser === U && target.to !== U && !whole && !(target.flags & 64) && target.to.type === anyOfTag && !unionTargetOwns(target.to) && !target.to.anyOf!.some((member) => member.anyOf === members)) {
    onward = unionResolve(input, unionFactory(targets.map(unionOutput)), targets, target.to, false);
  }
  // The source is one of the target's own members, kept whole (a refined union
  // the target holds rather than flattens): every value it produces is that
  // member's, so each goes on to the target taking it whole, which picks the
  // member out itself. Pairing the source's members with the member instead
  // would convert each into it again, and that one into the target, forever.
  // The member's refinement is the source's own and ran there already.
  const held = whole ? members.findIndex((variant) => variant.anyOf !== U && variant.anyOf === source.anyOf) : -1;
  if (held > -1) {
    const to = copySchema(target);
    const member = (to.anyOf = [...members])[held] = copySchema(members[held]!);
    member.refiner = member.inputRefiner = U;
    return variants.map((variant) => (unionOutput(variant).type === neverTag ? U : to));
  }
  const matches: (Internal | undefined)[] = [];
  const covered: boolean[] = [];
  let sourceNullish = 0;

  for (let s = 0; s < variants.length; s++) {
    const sourceVariant = variants[s]!;
    const sourceOut = unionOutput(sourceVariant);
    const produces =
      sourceVariant.type !== neverTag && sourceOut.type !== neverTag;
    if (!produces) {
      continue;
    }
    // An arm whose codec link target is the union itself, or a copy sharing
    // its `anyOf` (Option.getOr's default arm), already produces the whole
    // target union: nothing left to append, and it covers every target
    // variant on its own.
    if (sourceOut === target || (target.anyOf !== U && sourceOut.anyOf === target.anyOf)) {
      for (let t = 0; t < targets.length; t++) {
        covered[t] = true;
      }
      continue;
    }
    let sameTyped = targets.filter(
      (targetVariant, t) =>
        targetVariant.type !== neverTag &&
        !unionNeverLink(targetVariant) &&
        unionPairs(sourceOut, targetVariant) &&
        (covered[t] = true)
    );
    // A member producing a union of its own (Option.getOr's default arm over
    // a union the target doesn't share) meets the target as a union: what its
    // members cover, they cover, and the conversion it is handed to pairs
    // them. When each passes through and the target adds nothing past its
    // members, it already produces the target.
    if (!sameTyped.length && sourceOut.type === anyOfTag) {
      let through = true;
      for (const member of sourceOut.anyOf!.flatMap(B_unionDescribed)) {
        const out = unionOutput(member);
        sourceNullish |= tagFlags[out.type]! & (32 | 16);
        let pairs = 0;
        for (let t = 0; t < targets.length; t++) {
          // A const, or a shape holding one, meets the identical one only.
          if (unionPairs(out, targets[t]!) && (covered[t] = true) && !unionShapeMismatch(targets[t]!, out)) {
            pairs++;
            if (!unionPassesThrough(targets[t]!, out)) through = false;
          }
        }
        if (pairs !== 1) through = false;
      }
      if (!through || attach !== U) matches[s] = target;
      continue;
    }
    sourceNullish |= tagFlags[sourceOut.type]! & (32 | 16);
    // A const passes through to the identical const only. With none, the
    // target's consts of its type check it, and it fails as a value they
    // don't take, never replaced by one of them.
    if (isLiteral(sourceOut) || unionShaped(sourceOut)) {
      const identical = sameTyped.filter((targetVariant) => !unionShapeMismatch(targetVariant, sourceOut));
      if (!identical.length && sameTyped.length) {
        matches[s] = unionOf(sameTyped);
        continue;
      }
      // Of several, the ones whose fields and items take the source's as they
      // are: handed all of them, the first would convert a value meant for a
      // later one, `[1]` becoming `["1"]` in front of `[number]`.
      const fitting = identical.filter((targetVariant) => !unionShapeMismatch(targetVariant, sourceOut, false, true));
      sameTyped = fitting.length ? fitting : identical;
    }
    if (sameTyped.length === 1) {
      matches[s] = sameTyped[0]!;
    } else if (sameTyped.length > 1) {
      // "Same type" is tag-level, so several target variants can share it. For a
      // structured variant that's too coarse to pick by definition order - every
      // object shape is `object` - so a candidate that *is* this variant's own
      // output takes it as the pass-through rule 4 describes. Otherwise hand the
      // value to all the candidates and let their own dispatch (and fallback)
      // sort it out.
      matches[s] =
        (tagFlags[sourceOut.type]! & (64 | 128 | 8192 | 512 | 256)) &&
        sameTyped.includes(sourceOut)
          ? sourceOut
          : unionFactory(sameTyped);
    }
    if (matches[s] !== U) {
      continue;
    }
    // Nullish bridge: an unmatched null/undefined may take the opposite
    // nullish variant. A same-type match above always wins.
    const opposite = unionOpposite(sourceOut);
    if (opposite !== U) {
      matches[s] = targets.find(
        (candidate) =>
          candidate.type === opposite &&
          !unionNeverLink(candidate) &&
          unionOutput(candidate).type !== neverTag
      );
    }
    if (matches[s] === U) {
      unionInvalid(input, source, target, sourceOut, true);
    }
  }
  for (let t = 0; t < targets.length; t++) {
    const targetVariant = targets[t]!;
    const opposite = unionOpposite(targetVariant);
    // A nullish target is covered by the opposite nullish source through the
    // bridge, even without a same-type match of its own.
    if (
      !(source.flags & 131072) &&
      targetVariant.type !== neverTag &&
      !unionNeverLink(targetVariant) &&
      !covered[t] &&
      (opposite === U ||
        unionOutput(targetVariant).type === neverTag ||
        !(sourceNullish & tagFlags[opposite]!))
    ) {
      unionInvalid(input, source, target, targetVariant, false);
    }
  }

  // A target whose `.to` takes it whole is converted into whole past the
  // variant each member takes, rather than handing that `.to` the member alone.
  // The target itself takes a source of its own members, a hand-off met
  // again that wrapping once more would never end, and a member it converts,
  // whose output it would otherwise meet as its input.
  const again = whole && variants.every((variant) => members.includes(variant) || targets.includes(variant));
  return matches.map((matched, idx) => {
    if (matched === U) return matched;
    // A nullish value crossing the bridge into a member that converts (a
    // default arm) crosses first, and the target taking it whole then meets
    // its own empty value, for the reason `unionPairsRefined` gives.
    if (whole && !again && matched.to !== U && matched.type === unionOpposite(unionOutput(variants[idx]!))) {
      const crossed = copySchema(matched);
      delete crossed.parser;
      crossed.to = refined || target;
      return crossed;
    }
    // A member with items or fields checks them on the way in, and the target
    // checks them again as it picks the member out: it takes the source's
    // value itself.
    if (matched === target || again || (whole && (matched.to !== U || unionShaped(matched)))) return refined || target;
    if (whole) return updateOutput<Internal>(matched, (mut) => {
      mut.to = refined || target;
      if (matched.type === anyOfTag && !members.includes(matched) && !targets.includes(matched)) mut.flags |= 131072;
      // The member's own output ran its refinement on the way in. Any other
      // member, the target taking the value whole checks again as it picks
      // the member out, refinement included, except a union member, which it
      // trusts as already checked.
      if (matched === unionOutput(variants[idx]!) || matched.type !== anyOfTag) mut.refiner = mut.inputRefiner = U;
    });
    const sourceOut = unionOutput(variants[idx]!);
    const t = onward !== U ? targets.indexOf(matched) : -1;
    if (t > -1 && onward![t] === U && refine === U) return unionPassesThrough(matched, sourceOut) ? U : matched;
    if (attach !== U) return updateOutput<Internal>(matched, (mut) => attach(mut, matched.type === unionOpposite(sourceOut), t));
    // Whether the matched target adds nothing to the source variant's output:
    // same type, no transformation, refinement or nested structure left to
    // check, so the type check the dispatch already emits is the whole
    // conversion. Appending it anyway would re-decode the value into a schema
    // it already satisfies - and leave the case's output val describing a
    // `.to` that has already run. A target const narrows the source; only a
    // target that constrains nothing (or exactly the same value) is a
    // pass-through.
    return unionPassesThrough(matched, sourceOut) ? U : matched;
  });
};

const unionPassesThrough = (matched: Internal, sourceOut: Internal): boolean =>
  matched === sourceOut ||
  (unionIsNoop(matched) &&
    matched.refiner === U &&
    matched.inputRefiner === U &&
    matched.noValidation === U &&
    (matched.const === U || unionLiteralEqual(matched.const, sourceOut.const)) &&
    !(tagFlags[matched.type]! & (64 | 128 | 8192 | 512 | 256)) &&
    unionSameType(matched, sourceOut));

// ── Factory ──────────────────────────────────────────────────────────────────

// Leans to "changes": a member that only may convert the value counts, so a
// wrapper's own empty arm is surely tried ahead of it.
const unionChanges = (s: Internal, tag: Tag, refs?: Internal[]): boolean => {
  if (!(unionMask(s, 1, 0) & tagFlags[tag]!)) return false;
  if (s.to !== U) return true;
  if (s.type === refTag) {
    if (refs?.includes(s)) return false;
    const def = s.definition!();
    // A ref still being defined has nothing to read yet, so it counts.
    return def === U || unionChanges(def, tag, [...(refs || []), s]);
  }
  if (s.type !== anyOfTag) return !!(unionTraits(s) & 12);
  if (s.parser !== U) return true;
  // In order: an arm that surely passes the value through settles it, one
  // that may reject it hands it on.
  for (const arm of s.anyOf!) {
    if (arm.type === tag) return arm.to !== U;
    if (!(unionMask(arm, 1, 0) & tagFlags[tag]!)) continue;
    if (unionChanges(arm, tag, refs)) return true;
    if (!(unionTraits(arm) & 3)) return false;
  }
  return false;
};

// A default changes its empty value, so unionWrap's rule would leave it behind
// an arm that takes the value only as one of many (`S.unknown`, an env var),
// which then reads the absent value before the default ever applies, as
// `s.fieldOr` never lets it. Where an arm names the empty value, itself or as a
// member (`S.nullable(S.nullable(x), v)`'s inner null), the inner schema owns
// that value, and the default stays behind it.
//
// ReScript's `getOr` (`peel`) answers as the option it wraps, which reads a
// value an earlier arm takes as Some of what that arm makes of it. Only an
// `undefined` the arm passes through unchanged is None there.
export const unionPlaceDefault = (arms: Internal[], arm: Internal, tag: Tag, peel: boolean): void => {
  const names = (other: Internal): boolean => other.type === tag || !!other.anyOf?.some(names);
  const at =
    arms.some(names) || (peel && tag !== undefinedTag)
      ? -1
      : arms.findIndex((other) => unionMask(other, 2, 0) & tagFlags[tag]!);
  at < 0 || (peel && unionChanges(arms[at]!, tag)) ? arms.push(arm) : arms.splice(at, 0, arm);
};

// `S.optional`, `S.nullable` and their kin own their empty value. The order
// lives in `anyOf`, so a parent union that flattens this one keeps it, and
// first-member-wins between the parent's own members is untouched.
export const unionWrap = (inner: Internal, empties: Internal[]): Internal => {
  if (!(unionMask(inner, 1, 0) & (16 | 32))) return unionFactory([inner, ...empties]);
  const arms = B_unionIsTransparent(inner) ? [...inner.anyOf!] : [inner];
  for (const empty of empties) {
    const at = arms.findIndex((arm) => unionChanges(arm, empty.type));
    at < 0 ? arms.push(empty) : arms.splice(at, 0, empty);
  }
  return unionFactory(arms);
};

// A union of one member too, which checks a value as the member's dispatch
// does instead of converting it into the member.
const unionOf = (schemas: Internal[]): Internal => {
  const has: Partial<Record<Tag, boolean>> = {};
  const anyOf: Internal[] = [];
  for (let idx = 0; idx < schemas.length; idx++) {
    const schema = schemas[idx]!;
    const nested = B_unionIsTransparent(schema) ? schema.anyOf! : [schema];
    for (let j = 0; j < nested.length; j++) {
      const member = nested[j]!;
      anyOf.push(member);
      setHas(has, member);
    }
  }

  const mut = baseSchema(anyOfTag, false, unionDecoder);
  mut.anyOf = anyOf;
  mut.encoder = unionEncoder;
  mut.has = has;
  return mut;
};

export const unionFactory = (schemas: Internal[]): Internal => {
  if (!schemas.length) return panic("S.union requires at least one item");
  return schemas.length === 1 ? schemas[0]! : unionOf(schemas);
};
