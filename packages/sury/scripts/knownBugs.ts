// Every bug the fuzzers know about and nobody has fixed yet, in one place.
//
// A fuzzer that finds something not on this list fails. A fuzzer whose gate run
// matches nothing for an entry it is listed under also fails, which is how a fix
// announces itself: delete the entry, and turn the spec's FIXME example into the
// right answer. So an entry can neither hide a new bug nor outlive its own.
//
// Each `bug` names a spec that reproduces it with a `FIXME: known bug <id>`
// beside the example that records the wrong behaviour (CLAUDE.md: no spec, not
// fixed). `tests/knownBugs_test.ts` holds every entry to that. A `limitation`
// is behaviour that is right and that a property cannot tell from a bug, so it
// carries a reason instead of a spec.
//
// Entries are written against the SHAPE the grammar built the schema from,
// not its text: "a member whose default takes a later member's `undefined`" is
// one entry at every depth the grammar reaches, and a substring only covers the
// depths someone happened to list.

import {
  absorbs,
  admitsUndefined,
  type Shape,
  shadowsEmpty,
  some,
} from "./unionFuzz/shape";

export type Fuzzer = "eq" | "codec" | "union" | "narrowing" | "issues" | "modes" | "seam" | "option" | "meta" | "refined" | "jsonText";

export type Finding = {
  fuzzer: Fuzzer;
  shape: Shape;
  property: string;
  detail: string;
};

export type Known = {
  id: string;
  kind: "bug" | "limitation";
  summary: string;
  // The spec that reproduces it. Required for a bug.
  spec?: string;
  // The fuzzers whose gate run has to reach it; an entry matched by none of
  // them in its gate is stale.
  fuzzers: Fuzzer[];
  matches: (finding: Finding) => boolean;
};

// A container carried into a JSON string (unionFuzz/generate.ts `generateSchema`).
// A leaf's `.with(S.to, ...)` wraps a node with no args; a container has some.
const intoJsonString = (shape: Shape): boolean =>
  shape.name === "with" && shape.raw === "to" && (shape.args[0]?.args.length ?? 0) > 0;

// The members the drawn union holds as the dispatch reads them flat: through
// the nested unions and nullish wrappers it spreads, and nothing else.
const flatArms = (shape: Shape): Shape[] =>
  ["union", "optional", "nullable", "nullish"].includes(shape.name) || (shape.name === "recursive" && shape.form === "union")
    ? shape.args.flatMap(flatArms)
    : [shape];

const describedHolds = (shape: Shape): Shape[] =>
  ["union", "optional", "nullable", "nullish"].includes(shape.name) ? shape.args.flatMap(describedHolds) : [shape];

// An array of a union holding a refined member, linked into a JSON string
// (schemaFuzz/refined.ts `composed`: the target is `with(to)`'s second
// argument).
const refinedItemsIntoJsonString = (shape: Shape): boolean => {
  const items = shape.name === "with" && shape.raw === "to" && shape.args[1]?.name === "jsonString" ? shape.args[0] : undefined;
  const array = items?.name === "with" ? items.args[0] : items;
  const union = array?.name === "array" ? array.args[0] : undefined;
  return union?.name === "union" && union.args.some((member) => some(member, (node) => node.name === "with" && node.raw === "refine"));
};

export const KNOWN_BUGS: Known[] = [
  {
    id: "union-field-link-skips-refusal",
    kind: "bug",
    summary:
      "A union under a field reaches a link at that field already checked, as the type the check " +
      "left rather than as its members, so it answers otherwise than the same union bare: " +
      "`S.schema({ f: S.union([S.optional(S.int32), S.number]) })` into `S.schema({ f: S.number })` " +
      "parses while its decode is refused as ambiguous, `{ f: S.union([\"e0\", S.string]) }` into " +
      "`{ f: S.literal(1) }` rejects \"e0\" that its decode reads as 1, and " +
      "`{ f: S.union([S.queryString, S.string]) }` into itself is refused on parse alone. The " +
      "described copy answers as the bare union does.",
    spec: "object-union-field-int-to-number",
    fuzzers: ["meta"],
    matches: (f) => f.fuzzer === "meta" && f.property === "same:field-as-bare" && f.detail.includes(" parseOrThrow "),
  },
  {
    id: "union-described-member-holding-any",
    kind: "bug",
    summary:
      "The dispatch keeps a described member whole, so a member it holds taking the source as it " +
      "is (`any`, `unknown`, `S.json`) doesn't settle the source: `S.number` into " +
      "`S.union([S.meta(S.union([S.string, S.any])), S.boolean])` meets boolean and is refused, where " +
      "meta-free it writes 1 as \"1\". Or as ambiguous, where a member beside it or a peer meets the " +
      "source the described member left unsettled.",
    spec: "number-to-union-described-member-holding-any",
    fuzzers: ["meta"],
    matches: (f) =>
      f.fuzzer === "meta" &&
      f.detail.includes("but is refused with S.meta - ") &&
      describedHolds(f.shape).some((node) => ["any", "unknown", "json"].includes(node.name)),
  },
  {
    id: "union-described-object-field-missing-input",
    kind: "bug",
    summary:
      "A described union holding an `S.object` whose field may be absent or null (`s.fieldOr`, or " +
      "`s.field` of an optional or nullable schema), under a field or as a list item linked into " +
      "the same union, is " +
      "refused on encode as missing the inner field's input, or as decoding it, where meta-free it " +
      "compiles.",
    spec: "object-union-described-fieldor-member-to-same",
    fuzzers: ["meta"],
    matches: (f) =>
      f.fuzzer === "meta" &&
      (f.property.startsWith("same:field") || f.property.startsWith("same:array-into")) &&
      f.detail.includes("encodeOrThrow compiles meta-free, but is refused with S.meta") &&
      some(
        f.shape,
        (node) =>
          node.name === "fieldOr" ||
          (node.name === "field" && ["optional", "nullable", "nullish"].includes(node.args[0]!.name)),
      ),
  },
  {
    id: "union-object-field-from-null",
    kind: "bug",
    summary:
      "A union dispatches an object member on its fields' Output types, so " +
      "`S.optional(S.schema({ a: S.schema(null).with(S.to, S.number, ...) }))` rejects `{ a: null }`, " +
      "the one Input the object takes.",
    spec: "optional-object-field-from-null",
    fuzzers: ["option"],
    matches: (f) =>
      f.fuzzer === "option" &&
      f.property === "some" &&
      some(
        f.shape,
        (node) =>
          (node.name === "renamed" || node.name === "field") &&
          some(node.args[0]!, (leaf) => leaf.name === "fromEmpty"),
      ),
  },
  {
    id: "option-arm-takes-undefined",
    kind: "limitation",
    summary:
      "An arm that takes `undefined` itself - `any`, `unknown`, `env`, `void` - answers it before " +
      "the option's own `undefined` arm, so `S.nullAsOption(S.option(S.unknown))` reads `undefined` as the " +
      "inner value rather than Some(None). The first member that accepts a value wins, which is the documented " +
      "rule, and the type cannot tell the two apart either. `S.Option.getOr` over an option of `null` then " +
      "keeps that `undefined`, since the option never read it as its own None.",
    fuzzers: ["option"],
    matches: (f) =>
      f.fuzzer === "option" &&
      ((f.property === "some" && f.detail.includes("parsed undefined to undefined")) ||
        (f.property === "getOr" && f.detail.startsWith("getOr($nullAsOption(") && f.detail.includes("read undefined as undefined"))) &&
      // The arms the option reads flat, a recursive union's included, not one
      // nested where it answers `undefined` for its own container.
      flatArms(f.shape).some((node) => ["any", "unknown", "env", "void"].includes(node.name)),
  },
  {
    id: "to-output-keeps-source-refinement",
    kind: "limitation",
    summary:
      "The grammar's `to` decodes a string to its length and encodes it back with \"auto\", which writes the " +
      "number's digits. No refined string format accepts those, so the schema does not round-trip: a decoded " +
      "value would not encode, and `isOutput`, which asks whether it would, says no. The property reads that " +
      "as a wrong `isOutput`; it is the codec not inverting itself.",
    fuzzers: ["codec"],
    matches: (f) =>
      f.fuzzer === "codec" &&
      f.property === "conformance" &&
      f.detail.includes("isOutput rejects") &&
      // The catalog's leaf string-to-length link, not a container carried
      // into a JSON string (`intoJsonString`).
      some(f.shape, (node) => node.name === "with" && node.raw === "to" && !(node.args[0]?.args.length ?? 0)),
  },
  {
    id: "fieldor-absent-item-output",
    kind: "bug",
    summary:
      "`s.fieldOr(name, S.nullish(x), d)` keeps `undefined` in its Output type although the default " +
      "always replaces it, so `isOutput({})` is true and `{}` does not round-trip.",
    spec: "fieldor-nullish-default",
    fuzzers: ["codec"],
    matches: (f) =>
      f.fuzzer === "codec" &&
      f.property === "round-trip" &&
      some(f.shape, (node) => node.name === "fieldOr" && admitsUndefined(node.args[0]!)),
  },
  {
    id: "json-absent-recursive-undefined",
    kind: "bug",
    summary:
      "Read through `S.json`, a field whose `undefined` sits behind a recursive ref " +
      "(`S.recursive(\"R\", (self) => S.union([S.void, S.array(self)]))`) misreads its key: the object " +
      "branch sees no `undefined` member, so an absent key reaches the union as present, and a present " +
      "`null` is still read as the missing value parse rejects.",
    spec: "codec-json-object-recursive-void",
    fuzzers: ["codec"],
    matches: (f) =>
      f.fuzzer === "codec" &&
      (f.property === "absent" || f.property === "present null") &&
      some(f.shape, (node) => node.name === "recursive" && admitsUndefined(node.args[0]!)),
  },
  {
    id: "json-null-member-conversion",
    kind: "bug",
    summary:
      "Under `S.json` a present `null` reaches the `undefined` arm of a member converted out of an optional: " +
      "`S.optional(S.optional(S.string).with(S.to, S.nullable(S.string)))` reads `{a: null}` as `{a: null}`, " +
      "where parse rejects it and encode never writes it.",
    spec: "codec-json-object-optional-nested-to-nullable",
    fuzzers: ["codec"],
    matches: (f) =>
      f.fuzzer === "codec" &&
      f.property === "present null" &&
      some(
        f.shape,
        (node) =>
          ["optional", "nullable", "nullish", "union"].includes(node.name) &&
          node.args.some((member) => member.name === "optTo"),
      ),
  },
  {
    id: "union-never-member-yields",
    kind: "limitation",
    summary:
      "A member that needs a value at an `S.never` field holds none, so it yields to its siblings and the " +
      "union compiles (spec union-never-member). The member-by-member reference meets that member alone, " +
      "where nothing is left to yield to and refusing it is right, so it cannot tell the two apart.",
    fuzzers: ["union"],
    matches: (f) =>
      f.fuzzer === "union" &&
      f.property === "acceptance" &&
      f.detail.includes("Missing input for never") &&
      some(f.shape, (n) => n.name === "never"),
  },
  {
    id: "union-json-document-member",
    kind: "limitation",
    summary:
      "Under `S.json`, a union meets the value whole, so a `S.jsonString` anywhere in a member checks a string " +
      "where the member's own link would write the value's JSON text (CONTENT_CODEC_SPEC.md: a carrier's reading " +
      "stops at a union target). The member-by-member reference reads each member through its own link, so it " +
      "cannot tell that from a bug.",
    fuzzers: ["union"],
    matches: (f) =>
      f.fuzzer === "union" &&
      f.shape.name === "jsonTo" &&
      f.property === "acceptance" &&
      some(f.shape, (node) => node.name === "jsonString" || node.name === "jsonStringWithSpace"),
  },
  {
    id: "union-json-binary-member",
    kind: "limitation",
    summary:
      "`S.json` has no reading of `S.borsh`, so the member-by-member reference can't build a " +
      "member holding one and refuses what only it takes. The union under `S.json` still compiles, and takes " +
      "the bytes a member's own encode wrote, or that member's value with the field absent, which is right.",
    fuzzers: ["union"],
    matches: (f) =>
      f.fuzzer === "union" &&
      f.shape.name === "jsonTo" &&
      f.property === "acceptance" &&
      some(f.shape, (node) => node.name === "borsh"),
  },
  {
    id: "json-null-spells-nan",
    kind: "limitation",
    summary:
      "JSON writes NaN as `null`, so a field that can hold both NaN and `null` (`S.nullable(S.nan)`), or " +
      "NaN where parse rejects `null`, reads a present `null` through `S.json` as NaN: the document " +
      "cannot tell the two apart, and parse never meets that spelling.",
    fuzzers: ["codec"],
    matches: (f) =>
      f.fuzzer === "codec" && f.property === "present null" && some(f.shape, (node) => node.name === "nan"),
  },
  {
    id: "json-null-reaches-nested-default",
    kind: "limitation",
    summary:
      "A member's own `undefined` is written to JSON as `null`, unlike an object field's, which leaves its " +
      "key out. So under `S.json` a present `null` reaches a nested member's missing value and its default " +
      "(`S.nullable(S.optional(S.string, \"d\"))` reads it as \"d\") where parse gives it to a later `null` " +
      "member or rejects it. The first member that accepts a value wins, the documented rule.",
    fuzzers: ["codec"],
    matches: (f) =>
      f.fuzzer === "codec" &&
      f.property === "present null" &&
      some(
        f.shape,
        (node) =>
          ["optional", "nullable", "nullish", "union"].includes(node.name) &&
          node.args.some(
            (member) => member.name === "optDefaultTo" || member.args.some((arg) => arg.name === "#value"),
          ),
      ),
  },
  {
    id: "union-overlapping-members",
    kind: "limitation",
    summary:
      "A member that takes every value of its kind - an object whose every field may be absent, a record, " +
      "a list of `any` - claims values meant for a later member, and so does a wrapper whose default takes the " +
      "`null` or `undefined` a later member would keep. The first member that accepts a value wins, which is " +
      "the documented rule. The round trip cannot tell that from a bug, and the member-by-member reference " +
      "cannot either for a member that takes every value of its kind.",
    fuzzers: ["codec", "union"],
    matches: (f) =>
      (f.fuzzer === "union" ? f.property === "acceptance" : f.property === "round-trip") &&
      some(
        f.shape,
        (node) =>
          node.name === "union" &&
          (node.args.slice(0, -1).some(absorbs) || (f.fuzzer === "codec" && shadowsEmpty(node))),
      ),
  },
  {
    id: "conversion-after-failed-container",
    kind: "limitation",
    summary:
      "A conversion over a whole container - a JSON string rendering an `unknown` field, or checking a " +
      "number is finite on encode - runs only once every field passed, as a refine or transform does, so its " +
      "failure for one field is " +
      "reported alone but not beside another field's. The skip is the documented rule; the property that " +
      "breaks one field and then all of them cannot tell it from a lost issue.",
    fuzzers: ["issues"],
    matches: (f) =>
      f.fuzzer === "issues" &&
      f.property === "independent" &&
      intoJsonString(f.shape),
  },
  {
    id: "jsonstring-render-order",
    kind: "limitation",
    summary:
      "A throwing operation renders a container carried into `S.jsonString` in one pass, so a field whose " +
      "only check is being JSON (`unknown`, `any`) fails where it is rendered, ahead of a later field's " +
      "check. A Result checks the fields first and renders after them, so its first issue is the later " +
      "field's. Both answers are the value's; only their order differs.",
    fuzzers: ["issues"],
    matches: (f) =>
      f.fuzzer === "issues" &&
      f.property === "first" &&
      f.detail.includes("Expected JSON") &&
      intoJsonString(f.shape),
  },
  {
    id: "json-is-one-value",
    kind: "limitation",
    summary:
      "`S.json` validates one JSON value with a walk that stops at the first thing that isn't JSON, so an " +
      "array or object it accepts reports one issue, not one per item: it is a value, not a container.",
    fuzzers: ["issues"],
    matches: (f) => f.fuzzer === "issues" && f.property === "independent" && f.shape.name === "json",
  },
  {
    id: "jsonstring-union-item-refined-twice",
    kind: "bug",
    summary:
      "A container linked to a JSON string that is not fused (it carries a refinement on parse, its items " +
      "convert, it collects every failure, or it may be async) runs its decoder over the items, then the " +
      "aggregate renders them. An item union holding a refined member dispatches again to render it and " +
      "calls that refinement a second time, a field's inside an object member included. The aggregate " +
      "can't leave them out: a union decoded from a typed source of its own type skips every refinement " +
      "inside its members, so there the aggregate's call is the only one, and where it is not, the " +
      "aggregate would have to dispatch on a copy of each member with every refinement inside it taken " +
      "off.",
    spec: "jsonstring-refined-array-refined-union-items",
    fuzzers: ["refined"],
    matches: (f) =>
      f.fuzzer === "refined" &&
      f.property === "calls:list" &&
      !f.detail.includes(" encodeOrThrow ") &&
      f.detail.includes(" twice by flat member ") &&
      refinedItemsIntoJsonString(f.shape),
  },
  {
    id: "reversed-refinement-reads-ahead",
    kind: "bug",
    summary:
      "Reversing a schema turns an output refinement into an input one, and an input refinement runs ahead " +
      "of what its node checks and of the link converting into it. Encoded, " +
      "`S.string.with(S.refine, f).with(S.to, S.number)` hands `f` the number rather than its text, and a " +
      "refined member reads a value its own format or type check would refuse, so a later member reads it " +
      "again.",
    spec: "string-refined-length-to-number",
    fuzzers: ["refined"],
    matches: (f) =>
      f.fuzzer === "refined" &&
      ["calls:from", "type:from", "calls:list", "type:list"].includes(f.property) &&
      f.detail.includes(" encodeOrThrow ") &&
      !f.detail.includes(" twice by flat member "),
  },
  {
    id: "jsonstring-env-member-reads-json",
    kind: "limitation",
    summary:
      "An `S.env` value linked into a JSON string is a representation: its text is read as the JSON it " +
      "holds, checked as JSON, and written in as that value (CONTENT_CODEC_SPEC.md, \"An entry source\"). A " +
      "union's `S.env` member takes any string ahead of a later member that takes it (`S.string`, a format), " +
      "so the document holds what the text spells rather than the text, and the family reading back a string " +
      "cannot tell that from a bug.",
    fuzzers: ["jsonText"],
    matches: (f) =>
      f.fuzzer === "jsonText" &&
      f.property.startsWith("value:") &&
      some(f.shape, (node) => node.name === "union" && node.args.flatMap(describedHolds).some((member) => member.name === "env")),
  },
  {
    id: "jsonstring-nullish-env-default-takes-null",
    kind: "bug",
    summary:
      "Rendered into a JSON string, a `null` the value holds meets an `S.env` member's " +
      "`S.nullable(S.string, \"d\")` link again and takes its default: " +
      "`S.nullish(S.env.with(S.to, S.nullable(S.string, \"d\")))` writes \"d\" for null on decode, " +
      "parseAsResult and async parse, where the same operation without the JSON string keeps null.",
    spec: "jsonstring-field-nullish-env-default",
    fuzzers: ["jsonText"],
    matches: (f) =>
      f.fuzzer === "jsonText" &&
      f.property.startsWith("value:") &&
      some(f.shape, (node) => node.name === "envTo" && node.raw === 'env->nullable(string,"d")'),
  },
  {
    id: "jsonstring-default-renamed-field",
    kind: "bug",
    summary:
      "A field fused into a JSON string renders its default, an Output value, as if it were the Input: an " +
      "object inside it whose field is renamed is read by the Input key, which the default does not have, so " +
      "`S.optional(S.array(S.object((s) => ({ _0: s.field(\"a\", S.string) }))), [{ _0: \"x\" }])` writes " +
      "`_0` as null on parseOrThrow. Decode, parseAsResult and async parse write \"x\".",
    spec: "jsonstring-field-default-renamed-items",
    fuzzers: ["jsonText"],
    matches: (f) =>
      f.fuzzer === "jsonText" &&
      f.property.startsWith("value:") &&
      some(f.shape, (node) => node.args.some((arg) => arg.name === "#value") && some(node, (held) => held.name === "renamed")),
  },
  {
    id: "jsonstring-callback-default-over-undefined-member",
    kind: "bug",
    summary:
      "A callback default over a union whose member takes an absent value of its own (its own default, an " +
      "`S.env`, `S.nullish`) leaves two readings of that value, and a container rendered into a JSON string picks " +
      "otherwise than the same operation without it: as a field, " +
      "`S.optional(S.union([S.email, S.optional(S.schema({ a: S.string }), { a: \"d\" })]), () => \"q\")` is " +
      "\"q\" bare and on parseAsResult, while parseOrThrow writes the member's default `{\"a\":\"d\"}`.",
    spec: "jsonstring-field-callback-default-over-defaulted-member",
    fuzzers: ["jsonText"],
    matches: (f) =>
      f.fuzzer === "jsonText" &&
      f.property.startsWith("value:") &&
      some(
        f.shape,
        (node) =>
          node.name === "optional" &&
          node.args[1]?.name === "#callback" &&
          node.args[0]!.name === "union" &&
          // An `S.env` reads an unset variable, so a link from one does too,
          // nullable or not.
          node.args[0]!.args.some(
            (member) => admitsUndefined(member) || member.name === "envTo" || (member.name === "nullable" && member.args[0]!.name === "envTo"),
          ),
      ),
  },
];

const matched = new Set<string>();

// The entry covering a finding, or `undefined` for one nobody has listed.
export const knownFor = (fuzzer: Fuzzer, shape: Shape, property: string, detail: string): Known | undefined => {
  const finding: Finding = { fuzzer, shape, property, detail };
  const entry = KNOWN_BUGS.find((known) => known.fuzzers.includes(fuzzer) && known.matches(finding));
  if (entry) matched.add(`${fuzzer}:${entry.id}`);
  return entry;
};

// Entries listed under one of `ran` that the run never matched. Meaningful only
// for a gate run: a narrower search reaching less says nothing about the bug.
export const staleFor = (ran: Fuzzer[]): string[] =>
  KNOWN_BUGS.flatMap((known) =>
    known.fuzzers
      .filter((fuzzer) => ran.includes(fuzzer) && !matched.has(`${fuzzer}:${known.id}`))
      .map(
        (fuzzer) =>
          `known ${known.kind} "${known.id}" was not reached by the ${fuzzer} gate - ` +
          (known.spec
            ? `if it is fixed, correct the FIXME in specs/${known.spec}.yaml and delete the entry`
            : `if it no longer holds, delete the entry`) +
          `; otherwise the grammar stopped drawing the shape`,
      ),
  );
