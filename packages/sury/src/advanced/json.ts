// `S.json` and its string form. A recursive union of the JSON types, plus the
// encoder/decoder that represent an arbitrary schema as JSON - the only schema
// that rewrites another schema's shape rather than just validating it.

import {
  anyOfTag,
  arrayTag,
  baseSchema,
  type Builder,
  copySchema,
  copyTo,
  defsPath,
  type Encoder,
  initSchema,
  inlinedValueFromString,
  type Internal,
  isLiteral,
  isOptional,
  jsonName,
  objectTag,
  refTag,
  stringTag,
  type Tag,
  tagFlags,
  U,
  undefinedTag,
  unknown,
  unknownTag,
  updateOutput,
  type Check,
  type Val
} from "../base";
import {
  B_let,
  B_sink,
  _var,
  B_field,
  B_dynamicScope,
  B_embedPure,
  B_block,
  B_failInvalidInput,
  B_failWithArg,
  B_invalidInputBuilder,
  B_askReading,
  B_isText,
  B_unionHeld,
  B_merge,
  B_next,
  B_nextConst,
  B_nextVar,
  B_collects,
  B_refine,
  B_rejectUnsettled,
  B_reverseReading,
  B_unsupportedDecode,
  B_varWithoutAllocation,
  failInvalidType
} from "../builder";
import {
  arrayDecoder,
  arrayFactory,
  B_unrecognizedKeys,
  completeObjectVal,
  dictFactory,
  makeObjectVal,
  valGet
} from "../composites";
import {
 getOutputSchema,
 parse,
} from "../parse";
import {
  bool,
  float,
  inputToString,
  literalDecoder,
  nullLiteral,
  string,
  stringDecoderFn
} from "../primitives";
import {
 internalRefine
} from "../modifiers";
import {
 unionDecoder,
 unionFactory,
 unionRewriteTo
} from "../union";
import {
 recursiveDecoder
} from "./recursive";

// The one JSON.stringify call shape: space 0/undefined omits the indent
// argument. Encoder, pretty-print fallback, and the jsonString aggregator
// go through it so the space convention can't diverge.
const B_stringifyCall = (i: string, space: number | undefined): string =>
  `JSON.stringify(${i}${space ? `,null,${space}` : ""})`;

// The one JSON.parse call shape used for jsonString decodes and the
// "is this valid JSON text" guard in jsonString's string piece.
const B_parseCall = (i: string): string => `JSON.parse(${i})`;

// Nothing inside converts, so the value reads the same on either side. Not
// union.ts's unionMayConvert, which counts every object as converting: a
// typed plain object here is the object its decoder would rebuild, and
// refusing it fusion has its decoder check the items and the aggregate check
// them again. A ref may resolve to anything.
const jsonKeeps = (schema: Internal): boolean =>
  schema.to === U &&
  schema.parser === U &&
  !(tagFlags[schema.type]! & 512) &&
  [...(schema.anyOf || []), ...(schema.items || []), ...Object.values(schema.properties || {}), ...(typeof schema.additionalItems === objectTag ? [schema.additionalItems as Internal] : [])].every(jsonKeeps);

// A schema read out of its stored form decodes that form first, so its input
// refinement, written for the value it is handed as itself, runs on what its
// own decoder made of the stored form rather than on the form.
const jsonReadsDecoded = (schema: Internal): Internal => {
  const { inputRefiner, refiner } = schema;
  if (inputRefiner === U) return schema;
  const mut = copySchema(schema);
  mut.refiner = refiner ? (input) => inputRefiner(input).concat(refiner(input)) : inputRefiner;
  mut.inputRefiner = U;
  return mut;
};

export const jsonEncoderFn = (input: Val, target: Internal): Val => {
  B_rejectUnsettled(input, target);
  if (target.flags & 65536) return input;
  // A json-formatted string target means "serialize", not "coerce to string":
  // without this branch the string case below would re-validate the JSON value
  // as being a string, making S.json -> S.jsonString reject every non-string.
  if (target.format === "json") {
    return B_next(input, B_stringifyCall(input.i, target.space), target, target);
  }
  const toTagFlag = tagFlags[target.type]!;
  const copyVia = (schema: Internal, to = target): Val =>
    parse(B_refine(input, unknown, U, copyTo(schema, jsonReadsDecoded(to))));
  const asJsonContainer = (o: Val) => {
    o.s.additionalItems = json;
    o.e = target;
    o.io = false;
    return o;
  };

  if (
    (toTagFlag & (2 | 8 | 4 | 32))
  ) {
    return parse(B_refine(input, unknown, U, target));
  } else if ((toTagFlag & (16 | 2048))) {
    return copyVia(nullLiteral);
  } else if ((toTagFlag & (128 | 64))) {
    const jsonExpected = (toTagFlag & 128) ? arrayFactory(unknown) : dictFactory(unknown);
    const output = parse(B_refine(input, unknown, U, jsonExpected));
    return asJsonContainer(output);
  } else if ((toTagFlag & (256 | 512))) {
    // A variant that stores a payload is read out of a document exactly like a
    // lone one is (CONTENT_CODEC_SPEC.md rule 2) - but the dispatch works from
    // the target's own variants, so the hop through the stored form has to be
    // spelled into them. `perVariantTo` does the same on the way out.
    const anyOf = target.anyOf;
    // The variant's own head, exactly as the `else` branch below reads the
    // target's: an arm that already says how it is stored (`S.string.with(S.to,
    // S.uint8Array)` is text, not base64) keeps saying it. An arm already shaped
    // like its stored form (`S.base64`, and anything derived from it) needs no
    // hop - one would re-run the format's own checks and drop whatever the
    // caller put on the arm - and one storing a JSON value is
    // left alone too - a document nested in a document is an escaped string,
    // which `B_narrowJsonSourcedJsonString` already routes, and standing
    // `S.json` in front of it would match every value and swallow the dispatch.
    const storedApart = (variant: Internal): Internal | undefined => variant.storedAs;
    // unionFactory collapses a one-variant union to the arm, whose own hop the
    // target's `.to` would then overwrite.
    const only = anyOf?.length === 1 ? storedApart(anyOf[0]!) : U;
    if (only !== U) {
      const one = copySchema(target);
      one.anyOf = [jsonReadsDecoded(anyOf![0]!)];
      return copyVia(only, one);
    }
    // A nested member described or refined holds its arms as they are held
    // flat, so each takes its own hop: whole, it would take one for all of
    // them. Built again around them, it keeps its output refinement, and hands
    // its input one to the head of each arm, the value that arm was handed.
    // Shared, so the check is embedded once for all of them.
    const hop = (variant: Internal, handed?: Internal["inputRefiner"]): Internal => {
      const own = variant.inputRefiner;
      const inputRefiner = own && handed ? (input: Val) => handed(input).concat(own(input)) : own || handed;
      if (B_unionHeld(variant, true)[0] !== variant) {
        let checks: Check[] | undefined;
        const shared = inputRefiner && ((input: Val) => (checks ??= inputRefiner(input)));
        const held = unionFactory(variant.anyOf!.map((arm) => hop(arm, shared)));
        if (variant.refiner === U) return held;
        // A copy: the union is new, but a field set on what a factory hands
        // back must never reach a schema someone else holds.
        const refined = copySchema(held);
        refined.refiner = variant.refiner;
        return refined;
      }
      // `null` for an undefined arm: JSON has no undefined.
      const from = storedApart(variant) ?? (isOptional(variant) ? nullLiteral : U);
      let head = variant;
      if (inputRefiner !== own) {
        head = copySchema(variant);
        head.inputRefiner = inputRefiner;
      }
      // A bare `.to`, not `codecTo`: the pair is this module's own - a
      // schema and the very form it is stored as - so there is no
      // reading for the content rules to be asked about.
      return from === U ? head : copyTo(from, jsonReadsDecoded(head));
    };
    if (anyOf !== U && anyOf.flatMap((variant) => B_unionHeld(variant, true)).some((variant) => storedApart(variant) !== U)) {
      const stored = unionFactory(anyOf.map((variant) => hop(variant)));
      stored.flags = 64;
      // The target's steps after its dispatch (`S.shape`, `s.fieldOr`).
      stored.parser = target.parser;
      stored.refiner = target.refiner;
      stored.to = target.to;
      return parse(B_refine(input, unknown, U, stored));
    }
    return input;
  } else {
    // For non-JSON types (bigint, instance, etc.), decode through the schema
    // the target is stored as - a plain string, unless it carries a payload of
    // its own and names how a document holds it (bytes as base64).
    return copyVia(target.storedAs ?? (target.flags & 2 ? json : target.flags & 1 ? target : string));
  }
}

export const isJsonable = (schema: Internal): boolean => {
  const tagFlag = tagFlags[schema.type]!;
  const rest = schema.additionalItems;
  const restOk = typeof rest !== "object" || isJsonable(rest);
  return (
    (tagFlag & (2 | 4 | 8 | 32)) !== 0 ||
    schema["$ref"] === json["$ref"] ||
    ((tagFlag & 256) !== 0 && schema.anyOf!.every(isJsonable)) ||
    ((tagFlag & 128) !== 0 && restOk && schema.items!.every(isJsonable)) ||
    ((tagFlag & 64) !== 0 && restOk && Object.values(schema.properties!).every(isJsonable))
  );
};

// A member rendering through `json` whole, held flat or reached through any
// union on the Output side (a refined or described one, or one a member
// converts to): met piecewise, a ref reached jsonPiece as JSON text and was
// written as a string holding it.
const jsonOpaque = (variant: Internal): boolean => {
  const output = getOutputSchema(variant);
  return !!(tagFlags[output.type]! & (1 | 512)) || !!output.anyOf?.some(jsonOpaque);
};

// Per-variant conversion instead of a generic `undefined | X` check: the
// variants `keep` names stay as they are (an undefined one, so the object
// rebuild omits the field - #311), the rest get `.to(target)` appended and
// keep converting recursively.
const perVariantTo = (
  variants: Internal[],
  target: Internal,
  keep: (variantOutput: Internal) => boolean,
): Internal => {
  const mapped = unionFactory(
    variants.map((variant) =>
      keep(getOutputSchema(variant))
        ? variant
        : updateOutput<Internal>(variant, (mut) => {
            mut.to = target;
          })
    )
  );
  // Already resolved variant by variant, so the union encoder pairs them
  // by position instead of re-matching them by type.
  mapped.flags = 64;
  return mapped;
};

// An item already JSON stays as it is, and a union converts arm by arm: JSON
// text converted to `json` is read as the document it holds, where an item
// stores it as a string (CONTENT_CODEC_SPEC.md rule 2) whatever its siblings.
const jsonItem = (item: Internal): Internal =>
  isJsonable(item) ? item : item.type === anyOfTag ? perVariantTo(item.anyOf!, json, isJsonable) : json;

export const jsonDecoderFn = (input: Val): Val => {
  B_rejectUnsettled(input, input.e);
  const inputTagFlag = tagFlags[input.s.type]!;

  if (isJsonable(input.s)) {
    return input;
  } else if ((inputTagFlag & (16 | 2048))) {
    return B_nextConst(input, nullLiteral);
  } else if ((inputTagFlag & 128)) {
    const expected = baseSchema(arrayTag, false, arrayDecoder);
    expected.items = input.s.items!.map(jsonItem);
    expected.additionalItems =
      typeof input.s.additionalItems === "object"
        ? jsonItem(input.s.additionalItems)
        : input.s.additionalItems;
    expected.to = input.e.to;
    return parse(B_refine(input, U, U, expected));
  } else if ((inputTagFlag & 64)) {
    if (typeof input.s.additionalItems === "object") {
      const expected = dictFactory(jsonItem(input.s.additionalItems));
      expected.to = input.e.to;
      return parse(B_refine(input, U, U, expected));
    } else {
      const jsonVal = makeObjectVal(input);
      jsonVal.e = json;
      if (input.e.to) {
        jsonVal.e = copyTo(jsonVal.e, input.e.to);
      }

      const keys = Object.keys(input.s.properties!);
      for (let idx = 0; idx < keys.length; idx++) {
        const key = keys[idx]!;
        const itemVal = valGet(input, key);
        itemVal.io = false;

        if (itemVal.s.type === anyOfTag && itemVal.s.has![undefinedTag]) {
          itemVal.e = perVariantTo(
            itemVal.s.anyOf!,
            json,
            (variantOutput) => variantOutput.type === undefinedTag || isJsonable(variantOutput),
          );
          B_field(jsonVal, key, () => {
            const itemOutput = parse(itemVal);
            itemOutput.o = true;
            return itemOutput;
          });
        } else {
          itemVal.e = jsonItem(itemVal.s);
          B_field(jsonVal, key, () => (itemVal.e === itemVal.s ? itemVal : parse(itemVal)));
        }
      }

      return completeObjectVal(jsonVal);
    }
  } else if ((inputTagFlag & 512)) {
    // `$ref`: same nested compile as `S.recursive`.
    return recursiveDecoder(input);
  } else if ((inputTagFlag & 256)) {
    // Each variant decodes to JSON separately, and an `undefined` one becomes
    // `null` through the branch above - the nullish bridge (CODEC_SPEC.md),
    // which a union reaching the target as a whole already applied. Refusing it
    // here only made a bridgeable variant unreachable one level down.
    // Only an object property can express "absent" rather than `null`, and it
    // never arrives here: the object branch below resolves its own optional
    // properties through `perVariantTo` before recursing.
    return parse(unionRewriteTo(input, input.e));
  } else if ((inputTagFlag & 1)) {
    const to = input.e.to!;
    // Encoding into a concrete type validates implicitly — except a json-format
    // target, whose JSON.stringify accepts (or silently drops) anything, so it
    // still needs the JSON validation here.
    // The `undefined` sentinel `S.assertInputOrThrow` targets is `noValidation`
    // and reads nothing, so encoding into it asserts nothing either.
    const preEncode: boolean =
      !!to &&
      to.format !== "json" &&
      !(to.noValidation && to.type === undefinedTag) &&
      !input.e.parser;
    if (preEncode) {
      input.s = json;
      return jsonEncoderFn(input, input.e);
    } else if (input.e.noValidation!) {
      input.s = json;
      return input;
    } else {
      return recursiveDecoder(input);
    }
  } else {
    const parseViaString = (to: Internal): Val => {
      try {
        input.e = copyTo(string, to);
        return parse(input);
      } catch {
        return B_unsupportedDecode(input, input.s, to);
      }
    };
    return parseViaString(json);
  }
}

export const json: Internal = /* @__PURE__ */ initSchema(refTag, jsonDecoderFn, (s) => {
  const jsonRef = baseSchema(refTag, true, jsonDecoderFn);
  jsonRef["$ref"] = `${defsPath}${jsonName}`;
  jsonRef.name = jsonName;
  jsonRef.flags = jsonRef.flags | 18;
  jsonRef.reverseReading = B_reverseReading;

  jsonRef.encoder = jsonEncoderFn;

  s["$ref"] = jsonRef["$ref"];
  s.name = jsonName;
  // The document itself, and its own document form.
  s.flags = s.flags | 18;
  s.reverseReading = B_reverseReading;
  s.encoder = jsonEncoderFn;

  const anyOf = [
    string,
    bool,
    // JSON has no non-finite numbers: bare `float` admits Infinity, which
    // JSON.stringify silently demotes to null and the jsonString aggregator
    // would splice as invalid text - raise at validation instead, matching
    // the number -> jsonString piece. A refiner, not a custom decoder: union
    // dispatch derives each variant's type narrow itself (unionNarrowSchema)
    // and only appends refiner checks, so a decoder-emitted check would be
    // silently dropped from the compiled union.
    internalRefine(float, () => () => [
      { c: (inputVar) => `Number.isFinite(${inputVar})`, f: failInvalidType },
    ]),
    nullLiteral,
    dictFactory(jsonRef),
    arrayFactory(jsonRef),
  ];
  const has: Partial<Record<Tag, boolean>> = {};
  anyOf.forEach((schema) => {
    has[schema.type] = true;
  });

  const jsonDef = baseSchema(anyOfTag, true, unionDecoder);
  jsonDef.anyOf = anyOf;
  jsonDef.has = has;
  jsonDef.name = jsonName;
  jsonDef.type = anyOfTag;

  const defs: Record<string, Internal> = {};
  defs[jsonName] = jsonDef;
  s["$defs"] = defs;
  s.definition = jsonRef.definition = () => jsonDef;
});

// Anything but a bare accessor needs parenthesizing before it can sit between
// two `+`: `+` binds tighter than `?:`, so the ternary a `.to` chain with a
// default hands over reassociates into `("\""+i)===void 0?…` and drops the
// opening quote on every input.
//
// A call *with arguments* stays out, even though it binds no looser than a bare
// one: the escape-free bit describes the values a schema admits, and what a
// conversion hands over is the value its source was never checked to be - so a
// packed carrier goes through the helper unless it materialized a var of its
// own. The zero-argument form is grandfathered, `.toISOString()` among it; see
// `jsonstring-novalidation-date`, which is what that costs.
const accessorRe = /^[\w$]+(\.[\w$]+|\[[^\[\]]*\]|\(\))*$/;


// Runtime helper embedded into generated jsonString code: the JSON text of a
// string value. The fast path skips JSON.stringify's escape handling when a
// regex scan proves no character needs it; thresholds follow
// fast-json-stringify (the scan + concat loses to JSON.stringify on long
// strings).
const strEscapeRe = /[\u0000-\u001f"\\\ud800-\udfff]/;
// A non-string (noValidation, a violated decode contract) falls through to
// JSON.stringify instead of crashing on `.length`; undefined renders as null
// so the piece still splices valid JSON text.
const asJsonString = (value: unknown): string =>
  typeof value === "string" && value.length < 5000 && !strEscapeRe.test(value)
    ? `"${value}"`
    : JSON.stringify(value) ?? "null";

// An operation embeds the helper once, however many string pieces it has.
const B_embedJsonStr = (b: Val): string =>
  b.g.js || (b.g.js = B_embedPure(b, asJsonString));

// The raw JSON text of a literal schema's value, or undefined for a const with
// no JSON representation. JSON.stringify (not inlinedValueFromString) so string
// escapes and non-finite numbers (-> null) are correct JSON.
const B_constJsonText = (schema: Internal): string | undefined => {
  const tagFlag = tagFlags[schema.type]!;
  if ((tagFlag & ((16 | 32) | 2048))) {
    return "null";
  } else if (
    (tagFlag & ((2 | 4) | 8))
  ) {
    return JSON.stringify(schema.const)!;
  } else if ((tagFlag & 1024)) {
    return `"${schema.const}"`;
  }
  // An instance literal (a Date, a class instance) has no JSON text of its
  // own - an object/array `const` never reaches here, since it builds a
  // structural schema whose fields are literals (primitiveToSchema in
  // jsonschema.ts) and serializes field by field.
  return U;
};

export const jsonString = /* @__PURE__ */ (() => {
  const inlineJsonString = (input: Val, schema: Internal): string => {
    const text = B_constJsonText(schema);
    return text !== U
      ? inlinedValueFromString(text)
      : B_unsupportedDecode(input, schema, input.e);
  };

  const constSchemaToJsonStringConst = (input: Val, target: Internal): string => {
    const text = B_constJsonText(target);
    return text !== U ? text : B_unsupportedDecode(input, input.s, target);
  };

  const jsonStringEncoder: Encoder = (input, target) => {
    if (target.format !== "json") {
      B_rejectUnsettled(input, target);
      // The target stores this document rather than being another rendering
      // of it, so it takes the text as it stands.
      if (target.flags & 1 && !(target.flags & 4)) {
        return input;
      }
      if (B_isText(target) || target.anyOf?.flatMap((member) => B_unionHeld(member, true)).some(B_isText)) {
        // The text a read into this format was reversed from: widened to a
        // plain string, so a union target narrows it by type instead of
        // meeting this format again arm by arm.
        if (target.flags & 8) {
          return B_refine(input, string, U, target);
        }
        // A link this format wrote names its payload (rule 3, the reading on the
        // author); one it only reversed from a plain string is the pair rule
        // 4 asks about, in this direction too.
        if (!(target.flags & 12) && input.s.to === target && !(input.s.flags & 12)) {
          B_askReading(input, input.s, target);
        }
      }
      if (target.format === "env") {
        return input;
      }
      if (isLiteral(target)) {
        const jsonStringConstSchema = baseSchema(stringTag, true, literalDecoder);
        jsonStringConstSchema.const = constSchemaToJsonStringConst(input, target);
        jsonStringConstSchema.to = target;
        return B_refine(input, U, U, jsonStringConstSchema);
      } else {
        const nextSchema = copyTo(json, target);

        const output = B_nextVar(input, nextSchema);
        output.io = true;
        const inputVar = input.v();
        output.cp = `${B_let(input.g, output.i)}try{${output.i}=${B_parseCall(inputVar)}}catch(t)${B_block(B_failInvalidInput(input, input.s))}`;

        return output;
      }
    } else {
      return input;
    }
  };

  const initJsonString = (s: Internal): void => {
    s.format = "json";
    s.name = `${jsonName} string`;
    s.encoder = jsonStringEncoder;
    s.flags = s.flags | 2;
    s.reverseReading = B_reverseReading;
    // A fixed container is fused only out of an unknown-typed source, which is
    // the one with validation pending: a typed source (decode direction) has
    // nothing there to fuse, and marking it would make the aggregate
    // re-validate trusted input. A dynamic item is fused either way - whatever
    // its decode still owes on a typed source (a refiner, anywhere inside it)
    // makes the decoder emit a loop of its own, and the aggregate then walks
    // the same values a second time to render them. Bits 512 and 1024 say which reading
    // the aggregate gets. A pretty-printed document goes through
    // JSON.stringify whole. Fusion is a sync-operation optimization:
    // the aggregate compiles the raw fields itself, so a field's async codec
    // would leave a promise in the concat, and whether one will is unknowable
    // before the fields are compiled - an operation permitting async (`g.o &
    // 1`) leaves the container to its decoder, which resolves the fields
    // before the aggregate renders them. Dynamic items JSON.stringify already
    // serializes byte-identically (strings, booleans, null) stay on the
    // whole-value path, where a per-item loop can't beat the native call. A
    // container carrying a refiner reads its source where the aggregate
    // starts, before an item is checked, stripped or converted, so it is
    // fused only from a typed source, which is already valid, and only when
    // its items convert nothing. Nor is a fixed container with a tuple's rest
    // item, whose fixed slots and loop the aggregate validates separately.
    // `container.to`, not `s`: `jsonStringWithSpace` copies this hook with
    // the schema, and a pretty document goes through JSON.stringify whole.
    s.fuse = (input, container, item) => {
      const raw = input.s.additionalItems === unknown;
      if (
        container &&
        !container.to!.space &&
        !(input.g.o & 1) &&
        // The aggregate validates while it renders, so it has no child scope
        // for a failure to leave: an operation that collects every failure
        // keeps the container, whose decoder gives each child one.
        !B_collects(input.g) &&
        (item !== U
          ? !(item.to === U && (tagFlags[item.type]! & ((2 | 8) | 32))) &&
            ((container.refiner === U && container.inputRefiner === U) || (!raw && jsonKeeps(item)))
          : raw &&
            container.refiner === U &&
            container.inputRefiner === U &&
            typeof container.additionalItems !== objectTag)
      ) {
        const marked = copySchema(container);
        marked.flags = marked.flags | (raw ? 512 : 1024);
        return marked;
      }
      return U;
    };
  };

  // The target every piece of an aggregated document renders into. It is
  // `jsonString` in every reading but one: a json-format string source is a
  // nested document, which sits inside the outer one as an escaped string
  // value - matching JSON.stringify of the same object - where the top-level
  // conversion is the identity. Unions reach it per variant (`perVariantTo`
  // appends it by position), so a jsonString variant next to a number is
  // never the "same type as the target" ambiguity a top-level conversion
  // would be.
  const jsonPiece: Internal = initSchema(
    stringTag,
    (input) =>
      input.s.format === "json"
        ? B_next(input, `${B_embedJsonStr(input)}(${input.i})`, jsonPiece, jsonPiece)
        : jsonStringDecoder(input),
    initJsonString,
  );
  // A piece is only ever linked into from a field position, which stores the
  // field's value in the document (rule 2). Said here once rather than on each
  // link that reaches it: without it the link `fieldPiece` synthesizes reads
  // as one the caller wrote, and rule 4 would ask about a pair nobody can
  // answer for.
  jsonPiece.flags = jsonPiece.flags | 8;

  // `""+x` folds away when the piece lands after an already-string part of a
  // concatenation, which is where every piece lands. The number piece nests
  // its coercion inside a ternary, still redundant in a concat position (both
  // branches feed the same string `+`) - but load-bearing in the bare
  // top-level piece, which never passes through here.
  const foldStringCoercion = (piece: string): string =>
    piece.startsWith(`""+`)
      ? piece.slice(3)
      : piece.startsWith(`(Number.isFinite(`)
        ? piece.replace(`?""+`, "?")
        : piece;

  // Compile-time merge of adjacent string-literal operands: `"a"+"b"` → `"ab"`.
  // String concat is left-associative, so folding a literal pair joined by `+`
  // preserves semantics whenever the operator before the first literal binds no
  // tighter than `+`. Contents splice verbatim (only the quotes between two
  // merged literals are dropped), so escape semantics can't change.
  // Single-quoted literals (the builder's path-prepend code emits them, with
  // stray `"` inside) are opaque: skipped whole, never merged into or across.
  const mergeStrLits = (code: string): string => {
    const litEnd = (from: number): number => {
      const quote = code[from];
      let j = from + 1;
      while (j < code.length && code[j] !== quote) {
        j += code[j] === "\\" ? 2 : 1;
      }
      return j + 1;
    };
    let out = "";
    let from = 0;
    let i = 0;
    while (i < code.length) {
      const c = code[i];
      if (c === "'") {
        i = litEnd(i);
        continue;
      }
      if (c !== '"') {
        i++;
        continue;
      }
      let j = litEnd(i);
      out += code.slice(from, i);
      let lit = code.slice(i, j);
      const prev = out[out.length - 1];
      if (prev !== "-" && prev !== "*" && prev !== "/" && prev !== "%") {
        while (code[j] === "+" && code[j + 1] === '"') {
          const k = litEnd(j + 1);
          lit = lit.slice(0, -1) + code.slice(j + 2, k);
          j = k;
        }
      }
      out += lit;
      from = j;
      i = j;
    }
    return out + code.slice(from);
  };

  // A union dispatch assigns each case's output back through its input var.
  // A nested field's var can resolve to the source property access itself
  // (finalized parent - see _notVarAtParent), where that write would mutate
  // the caller's object and break idempotence. Copy into a local first; a
  // val already backed by a plain identifier passes through untouched. A raw
  // fused field takes the same local so its checks and its splice read the
  // property once.
  const B_unionWritable = (itemVal: Val): Val => {
    const inputVar = itemVal.v();
    if (/^[\w$]+$/.test(inputVar)) {
      return itemVal;
    }
    const local = B_nextVar(itemVal, itemVal.s, itemVal.e);
    local.cp = B_let(itemVal.g, local.i, inputVar);
    return local;
  };

  // An enum - string literals none of which needs escaping - renders as the
  // validated value between bare quotes (the string branch's escape-free
  // splice, with `bareString` standing in for the union), instead of a
  // dispatch that maps each literal to its own quoted text. An undefined
  // variant is fine where the piece is guarded (an object field) and not
  // where it must become null. Fixed fields only: in a dynamic loop the
  // two quote concats per item cost more than the dispatch's constants.
  const isBareEnum = (variants: Internal[], guarded: boolean): boolean =>
    variants.every((variant) => {
      const variantOutput = getOutputSchema(variant);
      const c = variantOutput.const;
      return c === U
        ? guarded && variantOutput.type === undefinedTag
        : typeof c === stringTag && JSON.stringify(c) === `"${c}"`;
    });
  // Sound without a check of its own: the arms spell the value out, so the
  // declared type is already the set of escape-free strings and a value
  // outside it is a type error the caller made. The escape-free claims that
  // DO carry a check are the ones whose type is wider than the contract - a
  // format's pattern (any `string` would splice), a number's `Number.isFinite`
  // (`number` admits Infinity).
  const bareString = copySchema(string);
  bareString.flags = bareString.flags | 32;

  // A serialization piece: `p` produces the JSON text, `g` (when set) is the
  // var to test against void 0 - an undefined-able value renders by omission,
  // matching JSON.stringify. Tuple items (`isArr`) render undefined as null
  // instead (also matching JSON.stringify), so they convert as a whole and
  // never guard.
  // `declared` is the field's schema when the container was fused
  // (`fuse`, installed above) and the value arrives unvalidated: a
  // dispatching shape validates inside the same pass that renders it, and a
  // shape rendered off the validated value validates first. `loop` marks a
  // dynamic item, where the bare enum splice loses to the dispatch.
  const fieldPiece = (
    itemVal: Val,
    isArr: boolean,
    declared?: Internal,
    loop?: boolean,
  ): { p: Val; g: string | undefined } => {
    const cur = declared || itemVal.s;
    // `noValidation` is the one declared shape that reads the field once.
    if (declared !== U && !declared.noValidation) itemVal = B_unionWritable(itemVal);
    const validated = (): Val =>
      declared !== U ? parse(B_refine(itemVal, U, U, declared)) : itemVal;
    // Values jsonString itself can't decode piecewise (unknown, refs) validate
    // through `json` and stringify at runtime - the coverage the old
    // whole-value `json` + JSON.stringify path had, scoped to the one subtree
    // that needs it. An undefined value renders by omission/null instead of
    // failing JSON validation (unknown admits undefined, and whole-value
    // JSON.stringify omitted it), so the validation sits behind the same
    // `!== void 0` guard as the append - compiled on a chain detached from
    // the field val, landing guarded inside the piece's own code.
    // JSON.stringify can still yield undefined on a guarded value (a toJSON
    // returning it); the outputVar guard/`??"null"` keeps that contract too.
    const guardedJsonPiece = (itemVal: Val): { p: Val; g: string | undefined } => {
      const inputVar = itemVal.v();
      const detached = B_next(itemVal, inputVar, unknown, json);
      detached.v = _var;
      detached.prev = U;
      const jsonVal = parse(B_refine(detached, U, U, json));
      const validation = B_merge(jsonVal);
      const p = B_nextVar(itemVal, jsonString);
      p.cp = isArr
        ? `${B_let(p.g, p.i, `"null"`)}if(${inputVar}!==void 0){${validation}${p.i}=${B_stringifyCall(jsonVal.i, U)}??"null"}`
        : `${B_let(p.g, p.i)}if(${inputVar}!==void 0){${validation}${p.i}=${B_stringifyCall(jsonVal.i, U)}}`;
      return { p, g: isArr ? U : p.i };
    };
    // A fused field read as `unknown` and linked on still owes its links: the
    // value goes through them, and is stringified whole only when what they
    // produce is opaque too.
    if (tagFlags[cur.type]! & 1 && (cur.to === U || jsonOpaque(cur))) {
      return guardedJsonPiece(cur.to === U ? itemVal : validated());
    }
    // A declared ref (`S.json`, recursive) requires a value - undefined is
    // not JSON - so its validation stays unguarded.
    if ((tagFlags[cur.type]! & 512)) {
      const jsonVal = parse(B_refine(itemVal, U, U, json));
      if (isArr) {
        const p = B_next(
          jsonVal,
          `(${B_stringifyCall(jsonVal.i, U)}??"null")`,
          jsonString,
          jsonString,
        );
        return { p, g: U };
      }
      const p = B_nextVar(jsonVal, jsonString);
      p.cp = B_let(p.g, p.i, B_stringifyCall(jsonVal.i, U));
      return { p, g: p.i };
    }
    if (cur.type === anyOfTag && cur.to === U) {
      const variants = cur.anyOf!;
      // unknown/ref variants can't serialize piecewise (jsonStringDecoder's
      // unknown branch treats its input as the JSON text) - take the guarded
      // validate-and-stringify path, which renders an undefined value by
      // omission/null.
      if (variants.some(jsonOpaque)) {
        return guardedJsonPiece(validated());
      }
      const optional = !isArr && !!cur.has![undefinedTag];
      if (!loop && isBareEnum(variants, optional)) {
        const v = validated();
        const guard = optional ? v.v() : U;
        return { p: parse(B_refine(v, bareString, U, jsonPiece)), g: guard };
      }
      if (optional && variants.length === 2) {
        // The two-variant `X | undefined` shape skips the union dispatch
        // entirely when X stays a pure expression: the `!== void 0` guard IS
        // the dispatch. Restricted to primitive X so the piece can't own
        // statements that would then run unguarded.
        const u0 = getOutputSchema(variants[0]!).type === undefinedTag;
        const u1 = getOutputSchema(variants[1]!).type === undefinedTag;
        const single = variants[u0 ? 1 : 0]!;
        if (
          u0 !== u1 &&
          single.to === U &&
          (tagFlags[single.type]! & (((2 | 4) | (8 | 1024)) |
              (32 | 2048)))
        ) {
          const v = validated();
          const guard = v.v();
          // Only a fused raw field has run `single`'s check on this value. A
          // typed one is trusted as a union member, so a format's escape-free
          // bit claims nothing about it.
          let claim = single;
          if (declared === U && single.flags & 32) {
            claim = copySchema(single);
            claim.flags = single.flags & ~32;
          }
          return { p: parse(B_refine(v, claim, U, jsonPiece)), g: guard };
        }
      }
      // A field keeps its undefined variants (omission); a tuple item converts
      // them too, since jsonPiece renders undefined as null.
      const p = parse(
        B_refine(
          B_unionWritable(itemVal),
          U,
          U,
          perVariantTo(variants, jsonPiece, (variantOutput) =>
            !isArr && variantOutput.type === undefinedTag
          ),
        )
      );
      return { p, g: optional ? p.v() : U };
    }
    return {
      p: parse(
        B_refine(
          itemVal,
          U,
          U,
          declared !== U
            ? updateOutput<Internal>(declared, (mut) => {
                mut.to = jsonPiece;
              })
            : jsonPiece,
        )
      ),
      g: U,
    };
  };

  const jsonStringAggregate = (input: Val, expectedSchema: Internal): Val => {
    const schema = input.s;
    const isArr = schema.type === arrayTag;
    const additionalItems = schema.additionalItems;
    const dynamicItem =
      additionalItems !== U && typeof additionalItems === "object"
        ? additionalItems
        : U;

    // A dict serializes only its dynamic values (objectDecoder's dict shape).
    const keys = isArr ? U : dynamicItem !== U ? [] : Object.keys(schema.properties!);
    const items = isArr ? schema.items! : U;
    const fixedLen = isArr ? items!.length : keys!.length;

    let code = "";
    const entries: { p: Val; g?: string }[] = [];
    let hasOpt = false;
    // The pieces that are promises - a field's async codec, or the dynamic
    // chunk of a loop with one. Rendered the way `completeObjectVal` builds an
    // object with async fields: each keeps its var name, and the concat is the
    // same text inside `Promise.all([...]).then(([...])=>...)`, where the names
    // rebind to the resolved values.
    const asyncNames: string[] = [];
    const resolved = (expr: string, body = ""): string => {
      const fn = `${asyncNames.length > 1 ? `([${asyncNames}])` : asyncNames[0]}=>${
        body ? `{${body}return ${expr}}` : expr
      }`;
      return asyncNames.length > 1 ? `Promise.all([${asyncNames}]).then(${fn})` : `${asyncNames[0]}.then(${fn})`;
    };
    // A sync piece is read inside that `.then` too, by when the union case
    // holding this container has written the promise over the var it reads
    // (`v=p.then(x=>"["+v[0]+","+x+"]")`), so it is read ahead into its own.
    // A guarded piece already reads a var of its own, and may not run past
    // its guard.
    const settle = (): void => {
      if (asyncNames.length) {
        for (const { p, g } of entries) {
          if (g === U && !(p.f & 1)) {
            const name = B_varWithoutAllocation(input.g);
            code += B_let(input.g, name, p.i);
            p.i = name;
          }
        }
      }
    };

    for (let idx = 0; idx < fixedLen; idx++) {
      const location = isArr ? "" + idx : keys![idx]!;
      const fieldSchema = isArr ? items![idx]! : schema.properties![location]!;
      const itemVal = valGet(input, location);
      // A fused container's field is raw unless its decoder validated it (a
      // union member's literal) - told apart by the val's type, not the
      // schema's, so the decoder may keep any subset.
      const { p, g } = fieldPiece(
        itemVal,
        isArr,
        schema.flags & 512 && (tagFlags[itemVal.s.type]! & 1) ? fieldSchema : U,
      );
      if (g !== U) {
        hasOpt = true;
      }
      // Named before the merge locks its code, so the piece reads as a plain
      // identifier the `.then` can rebind (as B_addObjectField does).
      if (p.f & 1) asyncNames.push(p.v());
      code += B_merge(p);
      entries.push({ p, g });
    }
    // A fused strict object's scan (see objectDecoder), after its fields.
    if (schema.flags & 512 && schema.additionalItems === "strict" && !isArr) {
      code += B_unrecognizedKeys(input, keys!, B_varWithoutAllocation(input.g), "let ");
    }

    // JS-expression accumulator: alternating raw JSON text chunks and pieces.
    let expr = "";
    let chunk = "";
    const flush = (): void => {
      if (chunk !== "") {
        expr += (expr === "" ? "" : "+") + inlinedValueFromString(chunk);
        chunk = "";
      }
    };
    const push = (piece: string): void => {
      flush();
      expr =
        expr === "" ? piece : expr + "+" + foldStringCoercion(piece);
    };
    const keyText = (idx: number): string =>
      isArr ? "" : JSON.stringify(keys![idx]) + ":";
    const emitEntry = (idx: number, comma: string): void => {
      chunk += comma + keyText(idx);
      push(entries[idx]!.p.i);
    };

    // A dynamic item implies no optional fixed pieces: a dict has no fixed
    // keys, and tuple items never guard (undefined renders as null).
    if (!hasOpt) {
      let loopCode = "";
      let dynAcc = "";
      if (dynamicItem !== U) {
        const inputVar = input.v();
        const iterVar = B_varWithoutAllocation(input.g);
        dynAcc = B_varWithoutAllocation(input.g);
        const keyEmbed = isArr ? "" : B_embedJsonStr(input);
        const itemInput = B_dynamicScope(input, iterVar);
        itemInput.e = itemInput.s;
        // Unfused (neither 512 nor 1024), the container's decoder already ran
        // what the item owes: the loop only renders it. A union holding a
        // refined member still dispatches anew to render and calls it again
        // (knownBugs.ts `jsonstring-union-item-refined-twice`).
        if (!(schema.flags & 1536)) itemInput.io = true;
        let itemAsync = false;
        let itemGuarded = false;
        const itemCode = B_sink(input.g, () => {
          // A fused container (see `fuse` in initJsonString and base.ts) emitted
          // no loop of its own, so this one owes whatever its items still do:
          // every check when they arrive raw (1), and only what a typed value
          // still owes - a refiner - when they arrive typed (2).
          let piece: { p: Val; g: string | undefined } | undefined = U;
          if (schema.flags & 512) {
            const item = itemInput.s;
            itemInput.s = unknown;
            if (
              item.type === anyOfTag &&
              !item.has![undefinedTag] &&
              item.to === U &&
              // The target is built from the variants, so the union's own
              // refiners have nowhere to ride: carrying them onto the rebuilt
              // union runs them on the text a case just produced, not on the
              // value, and a `value !== 0` refiner then accepts `0`. A union
              // that carries one gives up this shortcut instead.
              item.refiner === U &&
              item.inputRefiner === U &&
              !item.anyOf!.some(jsonOpaque)
            ) {
              // One dispatch, not two: parsing straight to `union -> jsonString`
              // makes each case validate its fields and emit text in the same
              // branch, where resolving the union first would rebuild the item
              // and then re-dispatch on it to serialize.
              itemInput.e = perVariantTo(item.anyOf!, jsonPiece, () => false);
              piece = { p: parse(itemInput), g: U };
            }
          }
          const { p, g } = piece !== U ? piece : fieldPiece(parse(itemInput), isArr, U, true);
          // An async item can't be appended as it arrives: the loop collects each
          // item's text as a promise instead, and the chunk is their join.
          itemAsync = !!(p.f & 1);
          // The guard reads the piece, a promise when it is async, so the
          // resolved value is tested instead and the join leaves it out.
          itemGuarded = itemAsync && g !== U;
          const itemVar = itemAsync ? B_varWithoutAllocation(input.g) : "";
          const appendCode = (): string =>
            itemAsync
              ? `${dynAcc}.push(${p.i}.then(${itemVar}=>${
                  isArr ? itemVar : `${itemGuarded ? `${itemVar}===void 0?${itemVar}:` : ""}${keyEmbed}(${iterVar})+":"+${itemVar}`
                }))`
              : isArr
                ? `${dynAcc}+=${
                    fixedLen ? `","` : `(${iterVar}?",":"")`
                  }+${foldStringCoercion(p.i)}`
                : `${dynAcc}+=(${dynAcc}?",":"")+${keyEmbed}(${iterVar})+":"+${foldStringCoercion(p.i)}`;
          return B_merge(p) + (g !== U && !itemAsync ? `if(${g}!==void 0){${appendCode()}}` : appendCode());
        });
        // `Object.keys`, not `for...in`: the latter walks the prototype chain,
        // so an inherited enumerable key would be serialized where
        // JSON.stringify (and the whole-value path this replaced) emits own
        // keys only.
        loopCode = `${B_let(input.g, dynAcc, itemAsync ? "[]" : `""`)}for(let ${iterVar}${
          isArr
            ? `=${fixedLen};${iterVar}<${inputVar}.length;++${iterVar}`
            : ` of Object.keys(${inputVar})`
        }){${itemCode}}`;
        if (itemAsync) {
          const partsVar = B_varWithoutAllocation(input.g);
          const joined = B_varWithoutAllocation(input.g);
          // A tuple's rest items follow its fixed ones, so the chunk owns its
          // leading comma, as the sync append does.
          loopCode += B_let(
            input.g,
            joined,
            `Promise.all(${dynAcc}).then(${partsVar}=>${
              isArr && fixedLen ? `${partsVar}.length?","+${partsVar}.join(","):""` : `${partsVar}${itemGuarded ? ".filter(Boolean)" : ""}.join(",")`
            })`,
          );
          dynAcc = joined;
          asyncNames.push(joined);
        }
      }

      settle();
      chunk = isArr ? "[" : "{";
      for (let idx = 0; idx < fixedLen; idx++) {
        emitEntry(idx, idx === 0 ? "" : ",");
      }
      if (dynamicItem !== U) {
        push(dynAcc);
      }
      chunk += isArr ? "]" : "}";
      flush();
      const text = mergeStrLits(expr);
      const output = B_next(
        input,
        asyncNames.length ? resolved(text) : text,
        expectedSchema,
        expectedSchema,
      );
      output.cp = code + mergeStrLits(loopCode);
      if (asyncNames.length) output.f |= 1;
      return output;
    }

    // Optional fields present: build into an accumulator var. Static comma for
    // a field that follows an always-present one, a runtime probe otherwise.
    // The first unconditional run seeds the accumulator's declaration.
    settle();
    const accVar = B_varWithoutAllocation(input.g);
    // A definite first field lets the opening brace fold into the seed: no
    // `(acc?",":"")` probe is ever emitted then, so the seeded prefix can't
    // fake a preceding field.
    const braceSeeded = entries[0]!.g === U;
    if (braceSeeded) {
      chunk = "{";
    }
    let stmts = "";
    let accInit: string | undefined = U;
    const flushRun = (): void => {
      flush();
      if (expr !== "") {
        if (stmts === "" && accInit === U) {
          accInit = expr;
        } else {
          stmts += `${accVar}+=${expr};`;
        }
        expr = "";
      }
    };
    let hasDefiniteBefore = false;
    for (let idx = 0; idx < fixedLen; idx++) {
      const guard = entries[idx]!.g;
      if (guard === U) {
        if (idx !== 0 && !hasDefiniteBefore) {
          flushRun();
          push(`(${accVar}?",":"")`);
          emitEntry(idx, "");
        } else {
          emitEntry(idx, idx === 0 ? "" : ",");
        }
        hasDefiniteBefore = true;
      } else {
        flushRun();
        stmts =
          stmts +
          `if(${guard}!==void 0){${accVar}+=${
            idx !== 0 && !hasDefiniteBefore ? `(${accVar}?",":"")+` : ""
          }${inlinedValueFromString(
            (idx !== 0 && hasDefiniteBefore ? "," : "") + keyText(idx)
          )}+${foldStringCoercion(entries[idx]!.p.i)}}`;
      }
    }
    flushRun();
    const text = braceSeeded ? `${accVar}+"}"` : `"{"+${accVar}+"}"`;
    const build = mergeStrLits(B_let(input.g, accVar, accInit !== U ? accInit : `""`) + stmts);
    const output = B_next(
      input,
      asyncNames.length ? resolved(text, build) : text,
      expectedSchema,
      expectedSchema,
    );
    // The accumulator reads the resolved pieces, so it is built inside the
    // `.then` when there are any.
    output.cp = code + (asyncNames.length ? "" : build);
    if (asyncNames.length) output.f |= 1;
    return output;
  };

  // A string that already IS the document, rather than a value to be escaped
  // into one. The declared payload is decoded straight out of it where nothing
  // in between needs the intermediate string - encoding into a concrete type
  // validates the JSON implicitly, so the parse doubles as the check.
  const carriedJsonString = (input: Val, expectedSchema: Internal): Val => {
    const to = expectedSchema.to;
    const stringVal = stringDecoderFn(input);
    stringVal.s = expectedSchema;
    stringVal.e = expectedSchema;

    // `S.assertInputOrThrow`'s `undefined` result sentinel alongside `unknown`: neither
    // reads the text, so neither can stand in for the parse below.
    if (
      to !== U &&
      !(to.noValidation && to.type === undefinedTag) &&
      !expectedSchema.parser &&
      !expectedSchema.refiner &&
      !expectedSchema.inputRefiner
    ) {
      const encoded = jsonStringEncoder(stringVal, to);
      // Unless the target only stores the text: then nothing downstream reads it
      // as JSON, so the check below is the only thing asserting it is. A
      // document target that goes on to read its own payload does, and adding
      // the check would parse the same text twice - one that stops there (a
      // bare jsonString, or a jsonPiece about to escape it) reads nothing.
      if (encoded !== stringVal || (to.format === "json" && to.flags & 4)) {
        return encoded;
      }
    }
    const output = B_refine(stringVal, expectedSchema);
    output.cp = `try{${B_parseCall(stringVal.v())}}catch(t)${B_block(B_failInvalidInput(stringVal))}`;
    return output;
  };

  const jsonStringDecoder: Builder = (input) => {
    const inputTagFlag = tagFlags[input.s.type]!;
    const expectedSchema = input.e;
    B_rejectUnsettled(input, expectedSchema);

    if ((inputTagFlag & 1)) {
      return carriedJsonString(input, expectedSchema);
    } else if (input.s.format === "json") {
      return input;
    } else if (isLiteral(input.s)) {
      return B_next(input, inlineJsonString(input, input.s), expectedSchema);
    } else if ((inputTagFlag & 2)) {
      // A carrier opened into this format handed over its document (rule 3), so
      // it is parsed rather than escaped - and checked here, since nothing has
      // read it yet. A source already claiming this payload (a union narrow) is
      // the same unverified text. Every other string is a value, and stays one.
      if (
        input.s.flags & 2 ||
        (input.s.flags & 3 && expectedSchema.flags & 4)
      ) {
        return carriedJsonString(input, expectedSchema);
      }
      // A plain string is both a value and text, so the link has to say: a
      // slot or a declared payload (rule 3) reads it, a field position (rule
      // 2) stores it, and nothing else is rule 4.
      if (B_isText(input.s)) {
        if (expectedSchema.flags & 4) {
          return carriedJsonString(input, expectedSchema);
        }
        if (!(expectedSchema.flags & 12)) {
          B_askReading(input, input.s, expectedSchema);
        }
      }
      // Two ways the escape-free proof is void here: `noValidation` drops the
      // pattern check it rests on, and a `.to` chain carrying a default hands
      // over `i===void 0?e[2]:i.toISOString()`, whose default branch is the
      // raw default - a `Date`, not its ISO text. The helper handles both.
      return B_next(
        input,
        input.s.flags & 32 && !input.s.noValidation && accessorRe.test(input.i)
          ? `"\\""+${input.i}+"\\""`
          : `${B_embedJsonStr(input)}(${input.i})`,
        expectedSchema,
      );
    } else if ((inputTagFlag & 8)) {
      return inputToString(input, expectedSchema);
    } else if ((inputTagFlag & 4)) {
      // JSON has no non-finite numbers: number validation admits Infinity and
      // typed inputs skip it entirely, so an unchecked `""+x` would splice
      // invalid `Infinity`/`NaN` text. Raise instead of JSON.stringify's
      // silent null. An expression (not a statement) so a `!== void 0`
      // omission guard around the piece keeps guarding the check too.
      // Blamed on `json`, not on the jsonString target: what the value fails
      // to be is a JSON value, and `S.parseOrThrow(S.json)` rejects it with that
      // same wording.
      const inputVar = input.v();
      return B_next(
        input,
        `(Number.isFinite(${inputVar})?""+${inputVar}:${B_failWithArg(input, B_invalidInputBuilder(json)(input), inputVar)})`,
        expectedSchema,
      );
    } else if ((inputTagFlag & 1024)) {
      // Same reassociation hazard, with no helper to fall back to.
      return B_next(
        input,
        `"\\""+${accessorRe.test(input.i) ? input.i : `(${input.i})`}+"\\""`,
        expectedSchema,
      );
    } else if ((inputTagFlag & (64 | 128))) {
      const additionalItems = input.s.additionalItems;
      // Pretty-printing keeps the whole-value JSON.stringify path - inlined
      // aggregation has no indentation. (Promises never reach the aggregate:
      // the container's decoder resolves async fields ahead of its `.to`
      // continuation, and a fused container is sync by construction - `fuse`.)
      // So does a dict or array whose dynamic values JSON.stringify already
      // serializes byte-identically (strings - nested json-format ones escape
      // as strings too - booleans, null): a per-item loop built from JS string
      // concat can't beat the native call. Number values stay compiled - the
      // aggregate raises on non-finite where JSON.stringify demotes to null.
      // `!items.length`: a tuple prefix serializes under its own item schemas,
      // which the whole-value call would ignore.
      if (
        (expectedSchema.space !== U && expectedSchema.space !== 0) ||
        // Unfused only: a fused container skipped upstream validation, and the
        // whole-value paths don't validate - only the aggregate loop does.
        (!(input.s.flags & 1536) &&
          !input.s.items?.length &&
          typeof additionalItems === "object" &&
          additionalItems.to === U &&
          (tagFlags[additionalItems.type]! & ((2 | 8) | 32)))
      ) {
        const jsonVal = parse(B_refine(input, U, U, json));
        // An async field leaves a promise here, and `JSON.stringify` of one is
        // `{}` - the serialization is what waits, not the caller.
        if ((jsonVal.f & 1)) {
          const resolvedVar = B_varWithoutAllocation(input.g);
          const output = B_next(
            jsonVal,
            `${jsonVal.v()}.then(${resolvedVar}=>${B_stringifyCall(
              resolvedVar,
              expectedSchema.space,
            )})`,
            expectedSchema,
            expectedSchema,
          );
          output.f |= 1;
          return output;
        }
        return B_next(
          jsonVal,
          B_stringifyCall(jsonVal.i, expectedSchema.space),
          expectedSchema,
          expectedSchema,
        );
      }
      return jsonStringAggregate(input, expectedSchema);
    } else {
      // Same fallback `json` uses: decode to string first (covers instances
      // with a string representation, e.g. Date), then serialize that.
      const stringTarget = copyTo(string, expectedSchema);
      try {
        input.e = stringTarget;
        return parse(input);
      } catch {
        // A schema with no string form of its own still has one when it is
        // asked directly - `S.never` is the reachable case, an unreachable item
        // whose branch compiles away rather than converting anything. Keep its
        // own schema and hang the string target off its `.to`.
        try {
          input.e = copyTo(input.s, stringTarget);
          return parse(input);
        } catch {
          return B_unsupportedDecode(input, input.s, expectedSchema);
        }
      }
    }
  };

  return initSchema(stringTag, jsonStringDecoder, initJsonString);
})();

// @__NO_SIDE_EFFECTS__
export const jsonStringWithSpace = (space: number): Internal => {
  const mut = copySchema(jsonString);
  mut.space = space;
  return mut;
}
