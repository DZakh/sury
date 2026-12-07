// The base layer: the data model (`Internal`, `Val`, `Check`), the schema
// object and its prototype, tags, flags and paths - merged into one module
// because they are mutually dependent by nature and splitting them bought
// nothing but import churn. Nothing here imports from another module in the
// package: base is the bottom of the layering, so every other module can reach
// it without a cycle.

// Lives here rather than in builder.ts so base has no outgoing edge: both are
// one-liners over `Val`/`Internal`, and builder.ts importing them back is free.
export type Builder = (input: Val) => Val;
export type Encoder = (input: Val, target: Internal) => Val;

// ── flags ─────────────────────────────────────────────────────────────────────

export type Flag = number;

// Bit-flag literals (esbuild does not inline named consts).
//
// Compile semantics (`g.o` / op flag), 127 and below - what the generated code
// itself does: 0 none, 1 async, 2 disableNaN, 4 union-case-context (a file
// read inside a union case lets its failure escape raw rather than count as
// the case not matching; a coder's or a protobuf wire failure never does), 32
// handed (the target a source union's member is converted into, set past its
// hand-off link, schema flag 32768, until the case ends: a const or shape none
// of a target union's members take fails as a value there, the other members
// still converting, where met on its own it is refused), 16 bound for a
// target that takes a union whole (schema flag 65536, set by `parse` for the
// value whose chain reaches one): that target checks no member's refinement,
// so a typed union below it runs them, 64 flatten. 4 covers
// every case of every union, the member's own pipeline included, 32 only the
// target it is handed to, so neither stands for the other.
//
// Return modes, 128 and above - what the operation hands back, read only by the
// operation's outcome (parse.ts `outcomeOf`): 128 JS Result
// (`{success, value, error, issues}`, also what `~standard.validate` answers),
// 256 ReScript Result (`{TAG, _0}`), 512 promisable (1 without lifting a
// synchronous result into a promise), 2048 yield the operation's input rather
// than its output (`makeInput`/`makeOutput`), 4096 answer a boolean
// (`isInput`/`isOutput`).
//
// 1024 the chain closes on a tail passed past the `n` counted schemas
// (parse.ts `getOp`). Not a return mode: `outcomeOf` never reads it.
//
// Bit 1 permits async, it does not assert it: codegen may read `g.o & 1` as
// "a promise MAY appear here" (json.ts declines to fuse), never as "one will".
// An async operation also rejects rather than throwing when its value fails
// before the first await - decided by the operation's outcome (parse.ts), from
// whether the compile is nested, not by a flag of its own.
//
// The split at 128 is load-bearing: a nested operation compiled inside another
// (recursive.ts) masks with `& 127`, because generated code consumes its result
// and a return mode inherited from the outer operation would have the inner one
// answering `false` - or a Result object - into the middle of a value.
// 8192 is recursive.ts's memo-key bit for such a nested async node, which no
// operation flag ever carries.
//
// The modes ride the op flag the operation memo keys on, which is what makes
// each of them compile and cache as its own operation and leaves the throw
// path's generated code untouched.
// Val (`Val.f`): 0 none, 1 async.

// ── path ──────────────────────────────────────────────────────────────────────

// Root-first. Static segments are strings; a runtime loop index or dict key is
// a PathDyn `{e}` (the JS expression), not the string "[]". Baking "[]" into
// Path would collide with a field actually named "[]". compilePath projects
// PathDyn to "[]" for compile-time throws and JSON Schema; pathExpr splices
// `e` into generated fail calls so the runtime error carries the real index
// without a per-item try/catch.
//
// Never mutated: details objects, codegen closures and retained user errors
// share instances, so every prepend/concat allocates. A symbol only ever
// arrives from a user-written `path` (`S.refine`): every key codegen turns into
// a segment comes from `Object.keys` or a generated `for-in`, which skip them.
export type Path = readonly (string | number | symbol)[];
// A codegen path segment whose value is a generated JS expression (loop index,
// `for-in` key). The only object that appears in a CodePath.
export type PathDyn = { e: string };
export type CodePath = readonly (string | number | symbol | PathDyn)[];

export const pathEmpty: Path = [];
export const pathDynamic: Path = ["[]"];

export const hasPathDyn = (path: CodePath): boolean => {
  for (let i = 0; i < path.length; i++) if (typeof path[i] === "object") return true;
  return false;
};

// Everything a raw splice into a double-quoted JS literal can't carry: the
// quote itself, `\` (an accidental escape reads as a different string), and
// both line terminators (a SyntaxError inside new Function).
const inlineUnsafeRe = /["\\\n\r]/;
export const inlinedValueFromString = (str: string): string =>
  inlineUnsafeRe.test(str) ? JSON.stringify(str) : `"${str}"`;

// `{__proto__:x}` is [[SetPrototypeOf]], not a data property. Object keys
// accept IdentifierName, so reserved words (`default`, `class`) unquote too.
const jsIdentRe = /^[A-Za-z_$][\w$]*$/;
export const inlinedObjectKey = (key: string): string =>
  key === "__proto__"
    ? '["__proto__"]'
    : jsIdentRe.test(key)
      ? key
      : inlinedValueFromString(key);

// Property access: `i.id`, `i["my key"]`, `i["__proto__"]`. Digit-only keys
// stay quoted unless `numeric`: `obj[00]` is `obj[0]` in sloppy `new Function`,
// and an object key `"00"` is not `"0"`. Array index sites pass `numeric`.
export const inlinedProperty = (obj: string, key: string, numeric?: boolean): string =>
  numeric && /^\d+$/.test(key)
    ? `${obj}[${key}]`
    : key === "__proto__" || !jsIdentRe.test(key)
      ? `${obj}[${inlinedValueFromString(key)}]`
      : `${obj}.${key}`;

// @__NO_SIDE_EFFECTS__
export function pathConcat(path: Path, concatedPath: Path): Path;
export function pathConcat(path: CodePath, concatedPath: CodePath): CodePath;
export function pathConcat(path: CodePath, concatedPath: CodePath): CodePath {
  return path.length ? (concatedPath.length ? path.concat(concatedPath) : path) : concatedPath;
}

export const pathExpr = (path: CodePath, rest?: string): string => {
  let out = "[";
  for (let i = 0; i < path.length; i++) {
    if (i) out += ",";
    const s = path[i]!;
    out +=
      typeof s === "object"
        ? s.e
        : typeof s === "string"
          ? inlinedValueFromString(s)
          : (s as number);
  }
  if (rest) out += (path.length ? "," : "") + rest;
  return out + "]";
};

// Compile-time throw: a PathDyn has no value yet, so it becomes "[]".
export const compilePath = (path: CodePath): Path => {
  if (!hasPathDyn(path)) return path as Path;
  const out: (string | number | symbol)[] = [];
  for (let i = 0; i < path.length; i++) {
    const s = path[i]!;
    out.push(typeof s === "object" ? "[]" : s);
  }
  return out;
};

// `user.tags[2]`, `["my key"]`. A non-string segment goes through `String`
// rather than the regexes: this runs inside the `message` getter, where a
// throw would mask the error being reported.
// @__NO_SIDE_EFFECTS__
export const pathToText = (path: Path): string => {
  let text = "";
  for (let idx = 0; idx < path.length; idx++) {
    const segment = path[idx]!;
    text +=
      typeof segment !== "string"
        ? `[${String(segment)}]`
        : /^\d+$/.test(segment)
          ? `[${segment}]`
          : segment === "[]"
            ? segment
            : jsIdentRe.test(segment)
              ? text
                ? `.${segment}`
                : segment
              : `[${inlinedValueFromString(segment)}]`;
  }
  return text;
}

// ── tags ──────────────────────────────────────────────────────────────────────

export type Tag =
  | "string"
  | "number"
  | "bigint"
  | "boolean"
  | "symbol"
  | "null"
  | "undefined"
  | "nan"
  | "function"
  | "instance"
  | "array"
  | "object"
  | "anyOf"
  | "never"
  | "unknown"
  | "ref";

// Use variables to reduce bundle size with min+gzip
// Also as a good practice (ignore that we have tag variant 😅)
export const stringTag: Tag = "string";
export const numberTag: Tag = "number";
export const bigintTag: Tag = "bigint";
export const booleanTag: Tag = "boolean";
export const symbolTag: Tag = "symbol";
export const nullTag: Tag = "null";
export const undefinedTag: Tag = "undefined";
export const nanTag: Tag = "nan";
export const functionTag: Tag = "function";
export const instanceTag: Tag = "instance";
export const arrayTag: Tag = "array";
export const objectTag: Tag = "object";
export const anyOfTag: Tag = "anyOf";
export const neverTag: Tag = "never";
export const unknownTag: Tag = "unknown";
export const refTag: Tag = "ref";

// Named once for the emit branches that differ by dialect. Here rather than in
// jsonschema.ts because a schema with a `jsonSchema` of its own names it too,
// and may not import upwards.
export const openApi30 = "openapi-3.0";

// Tag (`tagFlags`): unknown 1, string 2, number 4, boolean 8, undefined 16,
// null 32, object 64, array 128, union 256, ref 512, bigint 1024, nan 2048,
// function 4096, instance 8192, symbol 16384, never 32768.
export const tagFlags: Record<Tag, number> = {
  [unknownTag]: 1,
  [stringTag]: 2,
  [numberTag]: 4,
  [booleanTag]: 8,
  [undefinedTag]: 16,
  [nullTag]: 32,
  [objectTag]: 64,
  [arrayTag]: 128,
  [anyOfTag]: 256,
  [refTag]: 512,
  [bigintTag]: 1024,
  [nanTag]: 2048,
  [functionTag]: 4096,
  [instanceTag]: 8192,
  [neverTag]: 32768,
  [symbolTag]: 16384,
};

// ── types ─────────────────────────────────────────────────────────────────────

export const vendor = "sury";
// Internal symbol to easily identify a SuryError instance.
export const s = /* @__PURE__ */ Symbol(vendor);
// Internal symbol to identify the item proxy (see the makeObjectVal Proxy use).
export const itemSymbol = /* @__PURE__ */ Symbol(vendor + ":item");

// Every number format describes integer-valued numbers - numberDecoder skips
// the "integer" check for any formatted source on that invariant.
export type NumberFormat = "int32" | "port" | "integer";
// Mirrored by `StringFormat` in index.d.ts, which is the surface TS users see -
// a name added here without being added there is invisible to them, and a third
// copy lives in `S.res`. The name is also what `inputExpression` renders, so it
// is the word every error message about the schema says.
//
// Members fall in three groups. Most are a JSON Schema format name verbatim,
// which is what lets jsonschema.ts pass them through in both directions. The
// content family (`json`, `base64`, `base64url`) names a keyword of its own
// (`contentMediaType`, `contentEncoding`) instead, which jsonschema.ts spells
// out per dialect. The rest have no JSON Schema keyword of that name and travel
// as `pattern`, listed in `jsonSchemaFormat` there - a member added here without
// an entry in that list emits a `format` no validator knows.
export type StringFormat =
  | "json"
  | "base64"
  | "base64url"
  | "date-time"
  | "email"
  | "uuid"
  | "cuid"
  | "uri"
  | "date"
  | "time"
  | "duration"
  | "hostname"
  | "idn-hostname"
  | "ipv4"
  | "ipv6"
  | "uri-reference"
  | "uri-template"
  | "iri"
  | "iri-reference"
  | "idn-email"
  | "json-pointer"
  | "relative-json-pointer"
  | "cuid2"
  | "ulid"
  | "ksuid"
  | "xid"
  | "nanoid"
  | "uuidv4"
  | "uuidv6"
  | "uuidv7"
  | "e164"
  | "mac"
  | "hex"
  | "cidrv4"
  | "cidrv6"
  | "http-url"
  | "env"
  | "queryString";
export type ArrayFormat = "compactColumns";
export type Format = NumberFormat | StringFormat | ArrayFormat;

export type BytesCodec = {
  toBytes: (text: string) => Uint8Array;
  fromBytes: (bytes: Uint8Array) => string;
};

export type AdditionalItemsMode = "strip" | "strict";

export type InvalidInputDetails = {
  code: "invalid_input";
  path: Path;
  reason: string;
  expected: Internal;
  received: Internal;
  input?: unknown;
  unionErrors?: SuryErrorRecord[];
}
export type InvalidOperationDetails = {
  code: "invalid_operation";
  path: Path;
  reason: string;
}
export type UnsupportedDecodeDetails = {
  code: "unsupported_decode";
  path: Path;
  reason: string;
  from: Internal;
  to: Internal;
}
export type InvalidConversionDetails = {
  code: "invalid_conversion";
  path: Path;
  reason: string;
  from: Internal;
  to: Internal;
  cause?: unknown;
}
export type UnrecognizedKeyDetails = {
  code: "unrecognized_key";
  path: Path;
  reason: string;
  key: string;
}
export type ErrorDetails =
  | InvalidInputDetails
  | InvalidOperationDetails
  | UnsupportedDecodeDetails
  | InvalidConversionDetails
  | UnrecognizedKeyDetails;

export type SuryErrorRecord = Record<string, unknown> & {
  message: string;
  reason: string;
  path: Path;
}

export type AdditionalItems = AdditionalItemsMode | Internal;

export type SchemaErrorMessage = {
  // Catch-all override, used when no more specific key matches.
  _?: string;
  format?: string;
  type?: string;
  minimum?: string;
  maximum?: string;
  exclusiveMinimum?: string;
  exclusiveMaximum?: string;
  multipleOf?: string;
  minLength?: string;
  maxLength?: string;
  minItems?: string;
  maxItems?: string;
  minSize?: string;
  maxSize?: string;
  pattern?: string;
}

export type Internal = {
  type: Tag;
  // Used as the operation-cache key.
  seq?: number;
  // Builder for transforming to the "to" schema. If missing, should apply
  // coercion logic.
  parser?: Builder;
  // A field on the "to" schema, to turn it into "parser", when reversing.
  serializer?: Builder;
  decoder: Builder;
  encoder?: Encoder;
  inputRefiner?: (input: Val) => Check[];
  refiner?: (input: Val) => Check[];
  to?: Internal;
  // When transforming with changing shape, store from which path it came
  // from. For S.object, S.tuple, and S.shape.
  from?: string[];
  // The index of the flattened schema reshaping is happening from.
  fromFlattened?: number;
  flattened?: Internal[];
  const?: unknown;
  class?: unknown;
  name?: string;
  title?: string;
  description?: string;
  deprecated?: boolean;
  examples?: unknown[];
  default?: unknown;
  format?: Format;
  // Every compile-time marker on a schema, as bits. Consumers print schemas,
  // so one number holds what would otherwise be a field per fact:
  //   1 the value carries a bytes payload · 2 a JSON payload. The content kind
  //     (CONTENT_CODEC_SPEC.md): two schemas that agree carry the same kind of
  //     payload, so a link between them is a plain transfer; two that disagree
  //     have two readings of it, and the conversion asks instead of guessing.
  //     On a string it is a claim, and `format` is its verification: a
  //     carrier's opened text (`openedText`) and a union's per-member narrow
  //     carry the kind without the format, and a decoder handed that pair
  //     checks the text, never escapes it as a value.
  //   4 the link INTO this node opens its source · 8 it stores its source. The
  //     content reading, one per link: the encode reading is the other bit,
  //     so `reverse` swaps them. Written by a slot (rule 1), by a payload
  //     gaining a `.to` (rule 3, materialized by `codecTo` and `compileChain`
  //     the moment it becomes true, since `reverse` re-points `.to`), and by
  //     the document piece a field is stored into (rule 2). Neither, on a link
  //     between two payload kinds or from a plain string (`B_isText`, both a
  //     value and text) into a JSON text format, is rule 4, rejected while
  //     compiling - `B_rejectUnsettled`, and the jsonString decoder for the
  //     string pair.
  //   16 the document itself, `S.json` and every copy of one: whether this is
  //     the whole document rather than a rendering of one. `name` and `$ref`
  //     are forgeable (`S.recursive("JSON", …)` builds the same `$ref`), and
  //     the decoder's identity is unreachable from `parse`, `composites` and
  //     `modifiers`, which sit above `advanced/json`.
  //   32 escape-free text: no `"`, `\`, controls or lone surrogates, so
  //     jsonString splices it between bare quotes. Set only where proven - a
  //     pattern whose range excludes them, or a conversion that manufactures
  //     the string - and re-run `pnpm --filter=sury fuzz:escfree`: a wrong bit
  //     emits broken JSON, not over-escaped JSON. `noValidation` voids the
  //     proof; the read sites handle that.
  //   64 per-variant union, Sury's own "this read may be absent" union - a
  //     dict value read by a fixed key, `V | undefined`. Rules 2-4 don't apply:
  //     it isn't a user-written widening whose intent could be ambiguous, so
  //     each variant converts to the target, and one with no decoder to it
  //     drops out with its error reported per value.
  //   128 trusted narrow, and `unionRewrite` (union.ts) is the ONLY producer:
  //     the variants were rewritten from those of the union the value was
  //     already typed as, so a dispatched case may convert from its own
  //     variant instead of re-validating it. Set anywhere else it licenses
  //     skipping checks the value never passed.
  //   256 `S.protobuf`: `toProtoOrThrow` finds it on a chain by this rather
  //     than by the codec's encoder, which would drag the codec into a
  //     `toProtoOrThrow`-only bundle.
  //   512 · 1024 a per-operation copy (`fuse` below) whose container decoder
  //     left its contents to jsonStringAggregate, which walks them once inside
  //     its own serialize pass: 512 UNVALIDATED, the aggregate parses each
  //     from unknown; 1024 typed, from the type each claims, so a trusted
  //     source is not re-checked. Either means the decoder emitted no walk,
  //     which the whole-value JSON.stringify paths must not assume. On the
  //     schema, not the val, to survive the parse loop's per-segment B_refine.
  //   2048 lower inclusive · 4096 upper inclusive · 8192 lower exclusive ·
  //     16384 upper exclusive: which bounds the caller wrote. int32 and port
  //     put their own range in minimum/maximum, so the values can't tell a
  //     caller's bound from a format's; only the bound constructors set these.
  //     A schema bounds one of its value, length or size, so one set covers
  //     minimum/minLength/minItems/minSize alike.
  //   32768 a hand-off link: a source union member's output link, copied for
  //     that union alone, whose `.to` is the target it converts into
  //     (union.ts `unionHand`). The parse loop sets `g.o` 32 on following it.
  //   65536 a target that takes a union whole (`S.borsh`, which writes which
  //     member the value is): a union, or a JSON document, converts into it
  //     once, past the member it picked, never member by member (union.ts
  //     `unionDecoder`, `unionTargetOwns`, `unionResolveToUnion`; json.ts
  //     `jsonEncoderFn`), so the codec reads the whole schema off the link it
  //     converts from.
  //   131072 a union of some of a 65536 target's own members, built by
  //     `unionResolveToUnion` to hand a value on to that target: a part of
  //     the target handed back to it, so it leaves the rest uncovered. A
  //     user's union of the same members never carries it.
  //   262144 Option.getOr's default arm, on the link the absent value is read
  //     into (modifiers.ts `getOrArms`): a copy of the union of the arms beside
  //     it, so it gives no value they don't, and the compiled union's output,
  //     its JSON Schema or its Borsh enum would hold the union nested in
  //     itself. All three leave it out, the last two off a reversed union,
  //     whose arm starts with the reversed link. Never inferred from the
  //     shape: a member written with `encode: "never"` into another member's
  //     output is the user's own variant.
  // Reads 0 off the prototype when a schema claims nothing. Never write 0 on
  // a schema a union could hold: `B_unionIsTransparent` counts own fields, and
  // the key alone would stop every union from flattening. The two container
  // vals the compiler builds as object literals are the exception - they
  // never reach the prototype, and no union holds them.
  flags: number;
  // A bytes carrier (`S.uint8Array`, `S.file`): the schema its payload is
  // stored as inside a JSON document, base64 text. A format that IS its
  // document form (`S.base64`, `S.json`) says so with the kind bits alone.
  storedAs?: Internal;
  // On a schema with a payload kind: the reading its reversed neighbour takes
  // (`B_reverseReading`). On the schema rather than in `reverse` so a bundle
  // with no content schema ships none of the decision.
  reverseReading?: (mut: Internal, next?: Internal) => number;
  // Bytes-as-text codec of `S.base64` / `S.base64url` and their copies, so
  // alphabet recoding still sees it after `S.trim`. A carrier packing into a
  // bytes target looks the codec up off its `storedAs`.
  bytesCodec?: BytesCodec;
  // Every tag the union may take, through nested unions, so `undefined` behind
  // one still makes it optional. A ref counts as `unknown`.
  has?: Partial<Record<Tag, boolean>>;
  // Try order, not the type's: a wrapper puts its own empty arm ahead of any
  // arm that would change it (`unionWrap`), so what prints the type lists
  // `null` and `undefined` last.
  anyOf?: Internal[];
  additionalItems?: AdditionalItems;
  items?: Internal[];
  required?: string[];
  properties?: Record<string, Internal>;

  noValidation?: boolean;
  minimum?: number | bigint;
  maximum?: number | bigint;
  // S.gt/S.lt always land here and S.gte/S.lte always land on
  // minimum/maximum, whatever the numeric type - the bound a schema reports
  // is the one its author wrote, not an equivalent rewritten form.
  exclusiveMinimum?: number | bigint;
  exclusiveMaximum?: number | bigint;
  multipleOf?: number | bigint;
  minLength?: number;
  maxLength?: number;
  minItems?: number;
  maxItems?: number;
  // Bytes, for the binary instances. No JSON Schema keyword bounds a blob's
  // size, so unlike the four above these don't reach the emit.
  minSize?: number;
  maxSize?: number;
  pattern?: RegExp;
  errorMessage?: SchemaErrorMessage;
  space?: number;
  // What `S.protobufField` stored (`StoredField` in advanced/protobufField.ts).
  protobufField?: unknown;
  // A literal a property read never inlines (`valGet`), because its value can
  // be another: a one-value protobuf enum (`google.protobuf.NullValue`) reads an
  // unknown number as it is, so a trusted decode of 5 must write 5 back, not 0.
  // `S.protobufField` sets it on every number-valued literal link of an enum
  // field's chain. Which spellings keep an unknown number is shown in
  // CODEC_SPEC.md, "Protobuf enum".
  openLiteral?: true;
  protobufTypeName?: string;
  borshType?: string | { length: number };
  // On a target that builds its document piecewise (`S.jsonString`): asked by
  // a container decoder (`B_fused` in composites.ts) whose `.to` it is, with
  // the dynamic item for an array or dict, and answers the container's schema
  // marked 512 or 1024 when the aggregate may validate it, or undefined to validate
  // here as usual. Lives on the target so a bundle without it ships nothing
  // of the decision.
  fuse?: (input: Val, container: Internal, item?: Internal) => Internal | undefined;
  "$ref"?: string;
  // Published for whoever reads the schema; nothing resolves a `$ref` through
  // it (see `definition`). Its presence marks a root ref to the union planner
  // (union.ts `unionRefDef`).
  "$defs"?: Record<string, Internal>;
  // A name is a label: two `S.recursive` schemas may share one, and one may sit
  // inside the other, so every consumer resolves a ref by this and never by
  // `$ref`.
  //
  // A function because the ref exists before its definition does - a definer
  // receives it, and may copy it (`n.with(S.refine, ...)`) before returning, so
  // a value written after the fact would miss every copy. It answers
  // `undefined` while that definer runs, which is how `S.optional`'s default
  // tells the definition being built. Always the same object once it answers,
  // since compiled operations are cached on it.
  definition?: () => Internal | undefined;
  "~standard"?: unknown;
  // Overrides how inputExpression renders this schema. Only for a schema whose
  // expression its tag can't produce - compactColumns, whose columns live on
  // the `.to` target. Everything structural is rendered by inputExpression
  // itself, so setting this is the exception, not the pattern.
  expression?: (schema: Internal) => string;
  // What this schema adds to the JSON Schema of a value that decodes to it.
  // jsonschema.ts reads it off `.to` and never off the schema being converted:
  // a schema whose own input isn't JSON has no document and must keep failing
  // the conversion. Unlike S.extendJSONSchema, which holds one document for
  // every dialect, it can answer per target. `unknown` because base.ts imports
  // nothing and `JSONSchemaT` lives upwards; the single read casts.
  jsonSchema?: (schema: Internal, target: string) => unknown;
  // The reversed (Input ↔ Output swapped) schema. Always readable: `this` via
  // the self-reverse prototype getter, otherwise computed and cached by the
  // general prototype getter (parse.ts). Reading it on a plain schema COMPUTES
  // the reverse - probe `sr` instead when only self-reverseness is asked.
  r?: Internal;
  // Set on the self-reverse prototype only - the cheap "reverses to itself"
  // probe (see selfReversePrototype below).
  sr?: boolean;
}

export type BGlobal = {
  // @as("v") - varCounter
  v: number;
  // @as("o") - flag
  o: number;
  // @as("e") - embeded
  e: unknown[];
  // @as("t") - throwCounter. Bumped by every helper that emits a raise into
  // generated code, so a builder can bracket a stretch of emission and learn
  // whether what it produced can throw. Read the difference, never the value.
  t: number;
  // @as("r") - set by the one builder that assigns to the operation's own
  // parameter (union dispatch), so a `make*` tail knows the parameter no
  // longer holds the value it was given.
  r?: boolean;
  // @as("js") - the operation's asJsonString embed accessor, cached by
  // B_embedJsonStr (advanced/json.ts) on first use.
  js?: string;
  // @as("f") - the compiled operation, stored by `compileDecoder` once it
  // exists. The throw boundary's stack capture cuts the trace at it, and the
  // emitter that needs it runs first, so it is read through this rather than
  // closed over.
  f?: unknown;
  // @as("x") - exit. Where a failed check goes when the code around it can be
  // left by a jump rather than a raise: handed the failure's record (a thunk,
  // so a context that needs no reason embeds no builder), it answers the
  // statement to run - `return false` for a boolean operation, `return` of the
  // failure for one that answers with a Result, record-and-break for a union
  // case a later case may still accept - or nothing, for the raise a failure is
  // by default. Absent means raise everywhere.
  //
  // The statement is `return …`, `break l`, or one `{…}` block holding more
  // than one, so a caller can take a block for the braces it would add.
  //
  // A jump can't leave a function, so whatever emits code into a callback
  // clears it for that stretch: `B_detached` around a `.then`, and a union
  // whose dispatch may be wrapped in an async function keeps its own failure
  // from jumping out of it (union.ts, `outer`).
  x?: (record?: Failure) => string | undefined;
  // @as("j") - jump counter, `t`'s twin: bumped by every failed check that
  // took `x`. Read the difference, never the value.
  j: number;
  // @as("k") - the var of the failure list an operation that reports every
  // failure collects into (parse.ts `outcomeOf`).
  k?: string;
  // @as("kj") - how many failures children collected, `j`'s twin: read the
  // difference. Unset, nothing can be on the list and the operation reads as
  // if it answered the first failure.
  kj?: number;
  // @as("y") - where code that must not run after a container's children
  // collected goes instead: out of the innermost collecting child, or out of
  // the operation. Not `x()`: inside a union case `x` is the case's exit, and
  // leaving by it would fail the union a second time.
  y?: () => string;
  // @as("l") - the declaration sink of the scope code lands in (`B_let`): the
  // operation body, an item loop's, a callback's. `c` counts the collecting
  // children open around the code being emitted.
  l?: string[];
  c?: number;
  // @as("d") - what made the union case being compiled meet no value, as a
  // text no number, boolean or bigint is written as (primitives.ts
  // `B_textValue`). Set by the union around each case: a case that adds to it
  // is dropped, and only a union with none left is refused. `p` is the list
  // the next hand-off link the case crosses drops into (parse.ts): a union's
  // own link has one of its own, which tells a case its own link dropped from
  // one the value reaching it did, and a link the union holding it handed on
  // drops into that union's.
  d?: Drops;
}

export type Drops = string[] & { p?: Drops };

// A failure's record, as the expression that builds it - or, asked `unbuilt`,
// as the builder and its arguments (the value, then the path only where it is
// dynamic), for an exit that keeps the record and may never read it
// (union.ts). An expression with no builder to split off answers the same
// either way. Union's aggregate tells the three shapes apart by count.
export type Failure = (unbuilt?: boolean) => string;

// Adjacent checks sharing `fail` by reference equality are fused with `&&`
// in `emitChecks`, so pass the same helper (e.g. failInvalidType) to every
// check on a val if you want them to emit as one `||`-throw line.
export type Check = {
  // @as("c") - cond
  c: (inputVar: string) => string;
  // @as("f") - fail. Answers the failure as a record already (`errorAt`,
  // `toError`), never a plain object: a jump embeds the builder itself and
  // hands on whatever it returns.
  f: (input: Val) => (value: unknown, path?: Path) => ErrorDetails;
}

export type Continuation = (settle?: string) => string;

export type Val = {
  // We might have the same value, but different instances of the val
  // object. Use the bond field, to connect the var call. @as("b") - bond
  b?: Val;
  // @as("p") - parent
  p?: Val;
  // @as("v") - var
  v: () => string;
  // @as("i") - inline
  i: string;
  // The schema of the value that is being parsed. @as("s") - schema
  s: Internal;
  // Whether the val is at output part of expected schema. Needed for
  // schemas like S.array(S.nullAsOption) where child schemas might be
  // transformed. @as("io") - isOutput
  io?: boolean;
  // The schema of the value that we expect to parse into. @as("e") - expected
  e: Internal;
  prev?: Val;
  // @as("f") - flag
  f: Flag;
  // @as("d") - vals
  d?: Record<string, Val>;
  // @as("fv") - flattenedVals
  fv?: Val[];
  // @as("cp") - codeFromPrev
  cp: string;
  // Set by `B_asyncTry`. Given `ok`, rewrites `cp` from `then(void 0, H)` to
  // `then(ok, H)`, still inside the same `try`, one promise hop fewer.
  // Equivalent only because H always throws: a `.then` second argument never
  // sees a throw from the first. The native `then`, not the answer's own
  // (builder.ts `fusedThen`). Returns
  // false, leaving `cp` alone, once `cp` has changed or been emitted. Never
  // copied onto a refined val: it rebuilds this val's `cp`, not theirs.
  // @as("fu") - fuse
  fu?: (ok: Continuation, same?: boolean) => boolean;
  // Set by `B_asyncTry`. `fs(val, true)`, before the merge, moves a collecting
  // join's `settle` into the `then` `fu` built; `fs(val)` answers whether it
  // did, so `B_settle` adds none. Only for an `ok` returning its own argument
  // (`same`): any other value could be a promise whose rejection the `then`
  // adopts past the `try`. Keyed to `i`, not this val, so parse.ts may copy it
  // onto a refined val.
  // @as("fs") - fuseSettle
  fs?: (val: Val, apply?: boolean) => boolean;
  // Comma-joined `let` declarations hoisted onto this val by descendants
  // that couldn't own them. Emitted after this val's checks in `merge`.
  // @as("hd") - hoistedDecls
  hd: string;
  // Set by `merge` once this val's code is emitted, so a later cached-bond
  // materialization re-reads inline instead of hoisting onto it (#240).
  // @as("fz") - finalized
  fz?: boolean;
  // How many `S.shape` placements read this value, itself or inside a placed
  // object. A union converting one read more than once writes its own var.
  // @as("sp") - shapePlacements
  sp?: number;
  // Invariant: absent iff no checks. Never stored as `[]` so callers can
  // test presence with a plain truthy check instead of length.
  // @as("vc") - checks
  vc?: Check[];
  // @as("u") - isUnion
  u?: boolean;
  // Whether the chain starting from the root prev has a transformation.
  // @as("t") - hasTransform
  t?: boolean;
  path: CodePath;
  // @as("g") - global
  g: BGlobal;
  // This is to mark an object field as optional. Fields like this should be
  // skipped when the value is undefined. @as("o") - optional
  o?: boolean;
  // @as("k") - a container whose children collected a failure: it has no
  // value for what follows it to read (builder.ts `B_merge`).
  k?: boolean;
  // @as("hn") - names this val's own code assigns but leaves to a sink to
  // declare (`B_let`). Routed when the val merges rather than when the var was
  // materialized: a late `.v()` runs in whatever stretch reads the value, not
  // the one its code lands in.
  hn?: string[];
  // @as("ha") - `hd`'s routed half: hoisted assignments whose names went to a
  // sink.
  ha?: string;
  // @as("w") - a union case's input for a literal or nested union member,
  // whose check is the case's dispatch condition. It reads the value the union
  // was handed, which was assigned before the union runs, so the check lifts
  // off it even where that value counts as converted, such as a codec's slot
  // (`B_slot`). Left inline, the first such member took every value. Any other
  // member's check on a converted value stays inline, so its failure is one of
  // the reasons the union lists. Bit 1 marks such an input; bit 2 that the
  // union met it as a const one of its members spells exactly, which a nested
  // union member then reads the same way.
  w?: number;
}

// Shared `undefined` for every value-position use across the implementation:
// a bare `undefined` minifies to `void 0` (6 chars), this const to 1. Never
// interpolate it into generated-code strings - emitted JS text keeps literal
// `void 0`.
export const U = undefined;

export const immutableEmptyArray: unknown[] = [];
// Null-prototype: used as a schema's `properties` placeholder, so an
// indexed/`in` lookup for a field named after an Object.prototype member
// (constructor, toString, hasOwnProperty, ...) must not resolve to
// something inherited instead of correctly reporting "no such property".
export const immutableEmptyObject: Record<string, unknown> = Object.create(null);

// Probe the Standard Schema marker's *presence* with `in` instead of reading
// it: the `~standard` prototype getter allocates a fresh StandardProps object
// (+4 closures) on every access, and this runs per-node while building every
// `S.schema({...})`. `in` walks the prototype chain without invoking the
// getter. The `typeof === object` guard keeps primitives (passed by
// `assert`) from throwing on `in` and reproduces the old falsy-on-primitive
// result.
export const isSchemaObject = (obj: unknown): boolean =>
  typeof obj === objectTag && obj !== null && "~standard" in (obj as object);

export const isLiteral = (schema: Internal): boolean => "const" in schema;

export const isOptional = (schema: Internal): boolean =>
  schema.type === undefinedTag || (schema.type === anyOfTag && undefinedTag in schema.has!);

// The constructor name worth printing, or a falsy value for anything a reader
// would learn nothing from: a plain object, a null prototype, an anonymous
// class (whose `name` is the empty string). Both callers below key off exactly
// this distinction - one to name the value, the other to decide whether to look
// inside it - so the `Object` comparison is written once.
// Throws on null; both callers exclude it first.
const namedConstructor = (unknown: unknown): string | undefined | false => {
  const ctor = (Object.getPrototypeOf(unknown) as { constructor?: { name?: string } } | null)
    ?.constructor;
  return ctor !== Object && ctor?.name;
}

// Names a value without looking inside it: the rendering every value gets when
// it is not the top level of a message. Zod, Valibot and ArkType print this at
// every level; `stringify` below adds one level of detail on top.
const stringifyLeaf = (unknown: unknown): string => {
  const tagFlag = tagFlags[typeof unknown as Tag]!;

  if ((tagFlag & 16)) {
    return undefinedTag;
  } else if ((tagFlag & (64 | 4096))) {
    // A named constructor is the whole diagnostic (Date, Map, Foo); anything
    // else is lowercase `object`, naming the value by type the way `string` and
    // `number` do rather than by its `Object` constructor.
    // Arrays carry their length: against a tuple, the length is the diagnostic.
    return unknown === null
      ? nullTag
      : Array.isArray(unknown)
        ? `Array(${unknown.length})`
        : namedConstructor(unknown) || objectTag;
  } else if ((tagFlag & 2)) {
    return `"${unknown as string}"`;
  } else if ((tagFlag & 1024)) {
    return `${unknown as bigint}n`;
  } else {
    return (unknown as { toString: () => string }).toString();
  }
}

// Renders a runtime value for the `received` half of an error message: a plain
// object or array expanded exactly one level, anything else named.
//
// Recursing without a limit is what let a cyclic value overflow the stack
// *inside the error formatter*; stopping at depth 1 keeps that fixed while
// still showing the shape that actually failed. One level is enough because a
// nested failure already reports its path (`Failed at user.id`) - the
// expansion is for "wrong shape entirely", which is visible at the top.
//
// Entries are capped for the same reason depth is: a 40-key input would
// otherwise produce a several-hundred-character message. The literal 5 is
// written out at both uses because esbuild does not inline a module-level
// const number.
export const stringify = (unknown: unknown): string => {
  if (unknown !== null && typeof unknown === objectTag) {
    if (Array.isArray(unknown)) {
      const items = unknown as unknown[];
      let body = "";
      for (let idx = 0; idx < items.length; idx++) {
        if (idx === 5) {
          body += ", ...";
          break;
        }
        body += (idx ? ", " : "") + stringifyLeaf(items[idx]);
      }
      return `[${body}]`;
    }
    if (!namedConstructor(unknown)) {
      const dict = unknown as Record<string, unknown>;
      let body = "";
      let count = 0;
      for (const key in dict) {
        if (count++ === 5) {
          body += "... ";
          break;
        }
        body += key + ": " + stringifyLeaf(dict[key]) + "; ";
      }
      return body ? `{ ${body}}` : "{}";
    }
  }
  return stringifyLeaf(unknown);
}

// `expression` sits after `const` and before the structural tags, so an override
// beats the shape it overrides while a literal still outranks both. It also has
// to beat the `format` fallback below: compactColumns is the sole array format.
//
// `skipOverride` renders the shape an override would have replaced. It exists
// for an override that wraps its own schema's rendering rather than replacing
// it - a bound, the only one today (`setBoundExpression` in refinements.ts) -
// which has to ask for the base rendering of the very schema whose `expression`
// is mid-call, and would recurse forever without this.
// @__NO_SIDE_EFFECTS__
export const inputExpression = (schema: Internal, skipOverride?: boolean): string => {
  if (schema.name) {
    return schema.name;
  } else if (schema.const !== U) {
    return stringify(schema.const);
  } else if (schema.expression && !skipOverride) {
    return schema.expression(schema);
  } else if (schema.anyOf !== U) {
    // Repeated members remain significant to decoding (the same effectful schema
    // may intentionally run more than once), but not to the expression. Deduping
    // on rendered text rather than identity means members which genuinely differ
    // but render alike - two distinct classes both named Foo - collapse, so this
    // is not a member count.
    const seen = new Set<string>();
    const add = (s: Internal): unknown =>
      s.anyOf !== U && !s.name && !s.expression ? s.anyOf.forEach(add) : seen.add(inputExpression(s));
    schema.anyOf.forEach(add);
    for (const e of ["null", "undefined"]) seen.delete(e) && seen.add(e);
    return [...seen].join(" | ");
  } else if (schema.type === objectTag) {
    // Properties and an index signature share one accumulator: no factory
    // produces both at once today, but the shape is representable, and the
    // branchy version silently dropped the index signature.
    const properties = schema.properties!;
    const additionalItems = schema.additionalItems;
    let body = "";
    for (const location in properties) {
      body += location + ": " + inputExpression(properties[location]!) + "; ";
    }
    if (typeof additionalItems === objectTag) {
      body += "[key: string]: " + inputExpression(additionalItems as Internal) + "; ";
    }
    return body ? `{ ${body}}` : "{}";
  } else if (schema.type === arrayTag) {
    const additionalItems = schema.additionalItems;
    if (typeof additionalItems === objectTag) {
      const item = additionalItems as Internal;
      const itemName = inputExpression(item);
      // A bound or divisor reads as part of the item, not the array:
      // `int32 > 5[]` parses as an array-typed bound and `number % 2[]` as an
      // array-typed divisor, the same ambiguity a union has.
      return (item.type === anyOfTag || item.flags & 30720 || item.multipleOf !== U
        ? `(${itemName})`
        : itemName) + "[]";
    }
    const items = schema.items!;
    let body = "";
    for (let idx = 0; idx < items.length; idx++) {
      body += (idx ? ", " : "") + inputExpression(items[idx]!);
    }
    return `[${body}]`;
  } else if (schema.format) {
    return schema.format;
  } else if (schema.type === instanceTag) {
    return (schema.class as { name: string }).name;
  } else {
    return schema.type;
  }
}

// ── schema ────────────────────────────────────────────────────────────────────

export const Schema = function (this: Internal): void {};
// One of exactly two schema prototypes, both rooted at `Object.create(null)`.
// `isOwnSchema` (below) recognises a Sury schema by identity against these two,
// which is what keeps operation dispatch from reading a payload as a schema -
// adding a third prototype breaks every operation's argument dispatch.
export const schemaPrototype: Record<string, unknown> = Object.create(null);
// A plain (non-enumerable) method, not a getter returning a closure: the
// getter form allocated a fresh arrow on every `.with` access, and `.with` is
// the primary modifier API called all over user construction code. The method
// binds `this` through the call, so no per-access closure is needed.
Object.defineProperty(schemaPrototype, "with", {
  value(this: Internal, fn: (self: Internal, ...args: unknown[]) => unknown, ...args: unknown[]): unknown {
    return fn(this, ...args);
  },
});
// Every schema reads `flags` as a number without carrying a key for it: the
// default lives here, writable so a schema that sets a bit still creates an
// own property, and non-enumerable so `B_unionIsTransparent`'s field count and
// a consumer's `console.log` see only what a schema actually claims.
Object.defineProperty(schemaPrototype, "flags", { value: 0, writable: true });
// Also has ~standard below
Schema.prototype = schemaPrototype;

// A self-reversing schema answers `reversed` from this prototype getter
// instead of an own property: the per-instance defineProperty cost an order
// of magnitude more than everything else baseSchema does. Object.assign never
// copies the getter, so a derived schema (copySchema) recomputes its reverse -
// correct, since a copy made to be modified no longer reverses to itself.
// No setter, so a plain `schema.reversed = …` throws: the cache is only ever
// written with defineProperty (parse.ts).
//
// `sr` is the cheap self-reverse probe: reading `.reversed` off a plain schema
// would *compute* the reverse (the general getter in parse.ts), so callers
// that only ask "does it reverse to itself?" (composites) read the marker.
// "r", not "reversed": internal-only (S.reverse is the public API), and short
// field names on hot objects survive minification (CLAUDE.md).
export const reversedKey = "r";
const SelfReverseSchema = function (this: Internal): void {};
// The second (and last) schema prototype — see `isOwnSchema`.
const selfReversePrototype: Record<string, unknown> = Object.create(schemaPrototype);
Object.defineProperty(selfReversePrototype, reversedKey, {
  get() {
    return this;
  },
});
Object.defineProperty(selfReversePrototype, "sr", { value: true });
SelfReverseSchema.prototype = selfReversePrototype;

// The dispatch predicate: is this argument one of OUR schemas?
//
// Distinct from `isSchemaObject` above on purpose. That one duck-types on the
// Standard Schema marker, which is right where foreign Standard Schemas are
// legitimate (definition parsing) and wrong wherever an argument slot holds
// either a schema or untrusted data: `{"~standard":1}` from a JSON body would
// be read as the schema. Only the two prototypes above are Sury schemas, and
// both are `Object.create(null)`-rooted, so no plain object and no
// `JSON.parse` result can match - `JSON.parse` makes `__proto__` an own
// property, never a prototype.
// The `typeof` guard is for the data argument: `Object.getPrototypeOf` of a
// primitive boxes it, which is most of an immediate call's dispatch cost.
export const isOwnSchema = (value: unknown): boolean => {
  const proto = typeof value === objectTag && value && Object.getPrototypeOf(value);
  return proto === schemaPrototype || proto === selfReversePrototype;
};

// What every operation says when no argument in a schema slot is one. Shared so
// the sentence exists once: a foreign Standard Schema handed to an operation
// gets this rather than being silently read as the data to validate.
export const panicNotSchema = (): never => panic("Expected a Sury schema");

let seq = 1;

let exnId: unknown = {};
export const __setExnId = (id: unknown): void => {
  exnId = id;
}

// What `SuryError`'s constructor built (`new S.Error`, a subclass). A compiled
// failure record never goes through it. builder.ts `B_prefixPath` wraps these
// as `cause` instead of copying them, and parse.ts `captureStackAt` leaves their
// stack alone. An own `stack` can't tell the two apart: V8 puts one on every
// instance, SpiderMonkey puts it on `Error.prototype`.
export const constructed: WeakSet<object> = new WeakSet();

// The public `S.Error`: what a refiner constructs to throw a failure of its
// own, so `super()` gives it a stack the way any hand-written throw has one.
// The library never builds a failure this way - see `toError`.
//
// It also makes own properties of everything it is handed, where a compiled
// failure keeps what its check settled on a shared prototype (`errorSite`). So
// the two print differently - a hand-built error shows its `expected` and
// `received`, a compiled one does not. That is the constructor's contract
// rather than an oversight: it is handed a bag of fields and has nothing to
// share them with.
export class SuryError extends Error {
  constructor(params: ErrorDetails | Record<string, unknown>) {
    super();
    Object.assign(this, params);
    constructed.add(this);
  }
  get message(): string {
    return formatErrorMessage(this as unknown as SuryErrorRecord);
  }
  get _1(): this {
    return this;
  }
  get RE_EXN_ID(): unknown {
    return exnId;
  }
}
const errorPrototype = SuryError.prototype;
Object.defineProperty(errorPrototype, "name", { value: "SuryError" });
Object.defineProperty(errorPrototype, "s", { value: s });

// A failure is a record first and an exception second. Capturing a stack is
// what `new SuryError` spends nearly all of its time on, and most failures
// never reach a throw anyone sees: a union tries each member and discards the
// losers, a Result outcome hands the record back, `is*` reads only that one
// exists. So the library reparents the details object it has already built and
// leaves `stack` unset. parse.ts attaches one at the two boundaries a failure
// can cross into user code - the compiled operation, and the compile itself -
// which is also where it can attach a better one, since only a boundary knows
// which frame to cut the trace at.
//
// Every failure the compiler raises goes through here, whether the operation is
// being built or run. `new SuryError` is the public constructor, for user code
// building a failure of its own to throw.
//
// Idempotent, and that is load-bearing rather than tidy: `B_throw` is handed a
// user's own error back when there is no path to prepend, and reparenting an
// instance someone else built and retained would rewrite it in place - a
// no-op for a SuryError, but a subclass would lose its identity for good.
export const toError = (details: ErrorDetails | Record<string, unknown>): SuryErrorRecord =>
  ((details as { s?: symbol }).s === s
    ? details
    : Object.setPrototypeOf(details, errorPrototype)) as SuryErrorRecord;

// The sentence a failure reads back as, given the expected schema already
// rendered. Written once for both readers below.
//
// `Expected Date, received Date` names the type twice and says nothing: the
// type is right and the value is not (an Invalid Date, an Error carrying the
// wrong payload). Saying `received invalid Date` is the only part of the
// message that carries information in that case.
const renderReason = (error: SuryErrorRecord, expectedExpression: string): string => {
  const receivedExpression = stringify(error.input);
  let reason = `Expected ${expectedExpression}, received ${
    expectedExpression === receivedExpression ? "invalid " : ""
  }${receivedExpression}`;
  const unionErrors = error.unionErrors as SuryErrorRecord[] | undefined;
  if (unionErrors) {
    const seenReasons = new Set<string>();
    for (let idx = 0; idx < unionErrors.length; idx++) {
      const caseError = unionErrors[idx]!;
      const line = `\n- ${caseError.path.length ? `At ${pathToText(caseError.path)}: ` : ""}${caseError.reason.split("\n").join("\n  ")}`;
      if (!seenReasons.has(line)) {
        seenReasons.add(line);
        reason += line;
      }
    }
  }
  return reason;
};

// `new S.Error({ reason })` assigns through the prototype, and an accessor with
// no setter makes that a TypeError rather than an error carrying the reason it
// was handed. Writing an own property is what an explicit reason means anyway -
// it shadows the renderer from then on. It must stay an own enumerable data
// property: `B_prefixPath` (builder.ts) copies a failure with `Object.assign`,
// which writes an own `reason` through here.
const reasonSet = function (this: SuryErrorRecord, reason: string): void {
  Object.defineProperty(this, "reason", {
    value: reason,
    configurable: true,
    enumerable: true,
    writable: true,
  });
};

// `reason` is rendered on demand. It costs an `inputExpression` walk over the
// expected schema and a `stringify` of the received value, and it is also what
// puts a megabyte of request body inside an error message - all for a string
// nothing reads until someone asks for `message`. The fallback for an error
// nobody compiled: one the caller built with `new S.Error`, or a code that
// writes its own `reason` (every code but `invalid_input` has the words in
// hand). A compiled failure uses its check's renderer instead - see
// `errorSite`, which knows the expected schema and can render it once.
Object.defineProperty(errorPrototype, "reason", {
  configurable: true,
  set: reasonSet,
  get(this: SuryErrorRecord): string {
    return renderReason(this, inputExpression(this.expected as Internal));
  },
});

// One getter for every compiled failure, not one per check. Defining it per
// site cost an `Object.defineProperty` on every check the compiler emits, which
// measured as most of a compile; and a getter written in as many places as
// there are checks never settles into a monomorphic read. The per-site half is
// the memo, which is a plain field on the site the getter reaches through
// `this`.
const sitePrototype = Object.create(errorPrototype) as SuryErrorRecord;
Object.defineProperty(sitePrototype, "reason", {
  configurable: true,
  set: reasonSet,
  get(this: SuryErrorRecord): string {
    let site = Object.getPrototypeOf(this) as SuryErrorRecord;
    // A failure wrapping a caller's record (builder.ts `B_prefixPath`) has that
    // record as its prototype and as its own `cause`; the site is one further,
    // and the memo must not land on the record it promises to leave untouched.
    if (Object.hasOwn(this, "cause") && this.cause === site) site = Object.getPrototypeOf(site) as SuryErrorRecord;
    return renderReason(
      this,
      (site.expectedExpression ??= inputExpression(site.expected as Internal)) as string
    );
  },
});

// The prototype every failure of ONE check shares. `expected`, `received` and -
// where the check names its own message - the reason itself are settled the
// moment the check is compiled, so they are built once here instead of per
// failure. An instance enumerates only its own properties, so this is also what
// stops two schema objects filling every `console.log(error)`; `error.expected`
// still reads.
//
// The memo above is what the prototype-wide renderer cannot have: the expected
// schema's expression is the same for every failure of this check AND for every
// re-read of `message`, which the fallback getter pays for again each time.
export const errorSite = (
  expected: Internal,
  received: Internal,
  reasonOverride?: string
): object => {
  const site = Object.create(sitePrototype) as SuryErrorRecord;
  site.expected = expected;
  site.received = received;
  if (reasonOverride !== U) site.reason = reasonOverride;
  return site;
};

// The same, for an `invalid_conversion`: `from` and `to` are the two schemas
// the conversion sits between, settled where the coder is compiled.
//
// `reason` here reads off whatever was thrown, so each failure writes its own.
// The data property below is what lets it: a plain assignment walks the
// prototype chain looking for a setter, and the one on `errorPrototype` would
// make every write an `Object.defineProperty`. Shared for the same reason the
// getter above is.
const conversionPrototype = Object.create(errorPrototype) as SuryErrorRecord;
Object.defineProperty(conversionPrototype, "reason", {
  value: U,
  writable: true,
  enumerable: true,
});

export const conversionSite = (from: Internal, to: Internal): object => {
  const site = Object.create(conversionPrototype) as SuryErrorRecord;
  site.from = from;
  site.to = to;
  return site;
};

// One failure of the check `site` describes: only what the value decided. The
// keys are written rather than passed to `Object.create` because a data
// property is what the rest of the compiler expects - generated loop code
// assigns `error.path` on the way out to prepend a segment.
export const errorAt = (
  site: object,
  path: Path,
  input: unknown,
  unionErrors?: SuryErrorRecord[]
): ErrorDetails => {
  const error = Object.create(site) as SuryErrorRecord;
  error.code = "invalid_input";
  error.path = path;
  error.input = input;
  // Absent rather than `undefined` on the failures that have none: what a
  // shared hidden class used to buy is the site prototype's job now.
  if (unionErrors) error.unionErrors = unionErrors;
  return error as unknown as ErrorDetails;
};

export const getOrRethrow = (exn: unknown): SuryErrorRecord => {
  if (exn && (exn as { s?: symbol }).s === s) return exn as SuryErrorRecord;
  throw exn;
}

// Internal invariant/misuse errors (bad schema construction, not input
// validation) - intentionally a plain Error, not SuryError: there's no
// ErrorDetails shape (code/path/reason) to attach at these call sites.
export const panic = (message: string): never => {
  throw new Error(`[Sury] ${message}`);
}

const formatErrorMessage = (error: SuryErrorRecord): string =>
  `${error.path.length ? `Failed at ${pathToText(error.path)}: ` : ""}${error.reason}`;

export const errorClass: unknown = SuryError;

export type GlobalConfig = {
  a: AdditionalItems; // defaultAdditionalItems
  f: Flag; // defaultFlag
}

export type GlobalConfigOverride = {
  defaultAdditionalItems?: AdditionalItemsMode;
  disableNanNumberValidation?: boolean;
}

export const initialOnAdditionalItems: AdditionalItemsMode = "strip";
export const initialDefaultFlag: Flag = 0;
export const globalConfig: GlobalConfig = {
  a: initialOnAdditionalItems,
  f: initialDefaultFlag,
};

export const valueOptions: Record<string, unknown> = {};
export const configurableValueOptions = { configurable: true };
export const valKey = "value";

// `function` declarations have no construct signature in TS, so `new` needs a
// cast. A type is erased where a `const SchemaCtor = Schema as …` alias would
// survive minification as a real assignment.
type SchemaClass = new () => Internal;

// `decoder` is a parameter, not something the caller assigns afterwards, and
// that is load-bearing: a schema handed to a builder as a val's `s` becomes
// that value's output schema, an output schema is reachable as another
// operation's *target*, and the parse loop calls `e.decoder` on a target
// unconditionally. A site that forgot the assignment produced a TypeError deep
// inside compilation (#369); requiring the argument makes that unrepresentable.
// It also means every schema gains its fields in one order, so the instances
// share a single hidden class.
export const baseSchema = (tag: Tag, selfReverse: boolean, decoder: Builder): Internal => {
  const schema = new ((selfReverse ? SelfReverseSchema : Schema) as unknown as SchemaClass)();
  schema.type = tag;
  schema.seq = seq++;
  schema.decoder = decoder;
  return schema;
};

export const noopDecoder: Builder = (input: Val) => input;

// Every built-in singleton schema must be a module-level const initialized by
// a single `/* @__PURE__ */ initSchema(...)` expression: the module system is
// what guarantees one instance per schema (the compiled-decoder cache in
// getOp is keyed by `seq` and stored on the instance, so a fresh copy
// per use would recompile every time), and the single pure expression is what
// lets a consumer's bundler drop the unused ones.
// @__NO_SIDE_EFFECTS__
export const initSchema = (
  tag: Tag,
  decoder: Builder,
  init?: (schema: Internal) => void
): Internal => {
  const schema = baseSchema(tag, true, decoder);
  return init?.(schema), schema;
}

// Deliberately NOT the `/* @__PURE__ */` form the other singletons use:
// `unknown` is reachable from nearly every export, so it never tree-shakes
// anyway, and the bare call minifies smaller than any wrapper that would make
// it droppable.
export const unknown: Internal = baseSchema(unknownTag, true, noopDecoder);

// Shallow on purpose: a copy (`.with(S.meta)`, `.with(S.refine)`, `codecTo`'s
// link) keeps the `anyOf` array, and union.ts knows a union from its copies by
// that array alone. A copy given a new one is another union to it.
export const copySchema = (schema: Internal): Internal => {
  const c: Internal = Object.assign(new (Schema as unknown as SchemaClass)(), schema);
  c.seq = seq++;
  return c;
};

export const copyTo = (from: Internal, to: Internal): Internal => {
  const mut = copySchema(from);
  mut.to = to;
  return mut;
};

export const updateOutput = <TValue>(schema: Internal, fn: (schema: Internal) => void): TValue => {
  const root = copySchema(schema);
  let mut = root;
  while (mut.to) {
    const next = copySchema(mut.to);
    mut.to = next;
    mut = next;
  }
  // This should be the Output schema
  fn(mut);
  return root as unknown as TValue;
}

export const setHas = (has: Partial<Record<Tag, boolean>>, member: Internal): void => {
  if (member.has) Object.assign(has, member.has);
  else has[(tagFlags[member.type]! & (256 | 512)) ? unknownTag : member.type] = true;
}

// The JSON Schema pointer prefix. Shared rather than owned by jsonschema.ts:
// `S.recursive` mints `$ref`s against it and `S.json` names itself through it,
// and both sit below the converter in the layering.
export const defsPath = `#/$defs/`;

// `S.json`'s schema identity, recognised by name where importing the schema
// itself would close a cycle (composites' JSON-sourced object reads).
export const jsonName = `JSON`;
