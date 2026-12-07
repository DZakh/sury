import {
  baseSchema,
  copySchema,
  bigintTag,
  booleanTag,
  type Builder,
  type Check,
  initSchema,
  inputExpression,
  stringify,
  instanceTag,
  type Internal,
  isLiteral,
  nanTag,
  nullTag,
  numberTag,
  objectTag,
  stringTag,
  symbolTag,
  type Tag,
  tagFlags,
  U,
  undefinedTag,
  type Val
} from "./base";
import {
  B_let,
  B_embed,
  B_embedPure,
  B_block,
  B_failInvalidInput,
  B_inlineConst,
  B_invalidOperation,
  B_next,
  B_nextConst,
  B_nextVar,
  B_refine,
  B_unsupportedDecode,
  failInvalidType
} from "./builder";

export const int32FormatValidation = (inputVar: string) =>
  `${inputVar}<=2147483647&&${inputVar}>=-2147483648&&${inputVar}%1==0`;

// `%1==0` is NaN (falsy) for NaN and ±Infinity, so one check covers "is a
// finite mathematical integer" with no separate NaN validation.
export const integerFormatValidation = (inputVar: string) =>
  `${inputVar}%1==0`;

// Atomic type-narrow conditions, shared by the type decoders and the union
// dispatch (`typeCheckCond`) so the two can't drift. Memoized per tag: the
// returned closure depends only on `tag`, and this is called all over the
// primitive decoders and union dispatch, so caching stops a fresh closure
// being allocated on every decode (a large share of codegen GC - see the
// GC-dominated compile profile).
const typeofCondCache: Record<string, (inputVar: string) => string> = {};
export const typeofCond = (tag: Tag): ((inputVar: string) => string) =>
  typeofCondCache[tag] ||
  (typeofCondCache[tag] = (inputVar) => `typeof ${inputVar}==="${tag}"`);
export const nanCond = (inputVar: string): string => `Number.isNaN(${inputVar})`;
export const isArrayCond = (inputVar: string): string => `Array.isArray(${inputVar})`;
export const objectTagCond = (inputVar: string): string =>
  `${typeofCond(objectTag)(inputVar)}&&${inputVar}&&!${isArrayCond(inputVar)}`;
export const numberTagCond = (inputVar: string, allowNaN: boolean): string => {
  const t = typeofCond(numberTag)(inputVar);
  return allowNaN ? t : `${t}&&${inputVar}==${inputVar}`;
};
// `class` is a reserved word in TS, so the parameter is named `class_`. The
// default `instanceof` only reads the class's `prototype` and never raises, so
// only a class with its own `Symbol.hasInstance` counts as one that may - a
// count that would otherwise keep a `try` around every union case holding an
// instance.
export const instanceofCond = (b: Val, class_: unknown, inputVar: string): string =>
  `${inputVar} instanceof ${(
    (class_ as Function)[Symbol.hasInstance] === Function.prototype[Symbol.hasInstance] &&
    Object((class_ as Function).prototype) === (class_ as Function).prototype
      ? B_embedPure
      : B_embed
  )(b, class_)}`;

// Shared, immutable per-tag type-narrow Check objects. A Check's c/f are only
// ever called, never reassigned, and callers always wrap it in a fresh array
// before it becomes a val's `.vc` (which may then be pushed to / cleared), so
// reusing one object per tag drops a Check allocation on every primitive
// decode without any aliasing hazard.
const typeofCheckCache: Record<string, Check> = {};
const typeofCheck = (tag: Tag): Check =>
  typeofCheckCache[tag] || (typeofCheckCache[tag] = { c: typeofCond(tag), f: failInvalidType });


// Unknown-typeof or self-or-unsupported. Coerce stays in each decoder so this
// tail is identical at every call and the type-narrow itself can't drift.
const B_typeDecode = (input: Val, tag: Tag, inputTagFlag: number): Val =>
  (inputTagFlag & 1)
    ? B_refine(input, input.e, [typeofCheck(tag)])
    : (inputTagFlag & tagFlags[tag]!)
      ? input
      : B_unsupportedDecode(input, input.s, input.e);

// The value a string decodes to as a number, boolean or bigint, `U` where it
// fails. A number's may be NaN, which the decoder rejects too.
const textRead = (typed: Internal, text: string): unknown => {
  const tagFlag = tagFlags[typed.type]!;
  if (tagFlag & 8) return text === "true" || (text === "false" ? false : U);
  if (!text.trim()) return U;
  if (tagFlag & 1024) {
    try { return BigInt(text) } catch (_) { return U }
  }
  return +text;
};

// Why no number, boolean or bigint is written as `text`, `U` where one is:
// "1.0" and "-0" are no number's, "01" no bigint's, and "NaN" reads as no
// number at all, which S.nan is. `bare` leaves out what to write instead, for
// a union whose ambiguity writing it would not settle. `back`: the text is the
// source, so the advice links from it.
export const textMiss = (typed: Internal, text: string, bare?: boolean, back?: boolean): string | undefined => {
  const read = textRead(typed, text);
  return "" + read === text && read === read
    ? U
    : `no ${inputExpression(typed)} is written as ${stringify(text)}${
        bare || read === U ? "" : read === read ? `. Write "${read}"` : text === "NaN" ? `. Use ${back ? `S.schema("NaN")` : "S.nan"}.with(S.to, ${back ? "S.nan" : `S.schema("NaN")`})` : ""
      }`;
};

// A text no value is written as could never be decoded, and its reverse would
// produce a value that never reads back as it, so the operation is refused.
// Inside a union's case (`g.d`) the case is dropped instead: it fails as a
// value here, and the union leaves it out.
export const B_textValue = (input: Val, typed: Internal, text: string): boolean => {
  const reason = textMiss(typed, text, U, typed === input.e);
  if (reason) {
    if (input.g.d) input.g.d.push(reason);
    else B_invalidOperation(input, `Can't decode ${inputExpression(input.s)} -> ${inputExpression(input.e)}: ${reason}`);
  }
  return !reason;
};

// The value a number, boolean or bigint const is written as `text` inlines as.
const B_inlineText = (input: Val, typed: Internal, text: string): string =>
  B_inlineConst(input, { type: typed.type, const: text } as Internal);

// A string const read as a number, boolean or bigint is the value it is
// written as, refused as its reverse is: "1.0" decodes to 1, which encodes
// back as "1". A format the value may break is left to the decoder.
const B_textConst = (input: Val): Val | undefined =>
  isLiteral(input.s)
    ? !B_textValue(input, input.e, input.s.const as string)
      ? B_refine(input, input.e, [{ c: () => "false", f: failInvalidType }])
      : input.e.format === U
        ? B_next(input, B_inlineText(input, input.e, input.s.const as string), input.e)
        : U
    : U;

export const numberDecoder: Builder = (input: Val) => {
  const inputTagFlag = tagFlags[input.s.type]!;
  const expectedFormat = input.e.format;
  if ((inputTagFlag & 1)) {
    if (expectedFormat === "int32") {
      return B_refine(input, input.e, [typeofCheck(numberTag), { c: int32FormatValidation, f: failInvalidType }]);
    }
    if (expectedFormat === "integer") {
      return B_refine(input, input.e, [typeofCheck(numberTag), { c: integerFormatValidation, f: failInvalidType }]);
    }
    return B_refine(input, input.e, [{
      c: (v) => numberTagCond(v, !!(input.g.o & 2)),
      f: failInvalidType,
    }]);
  } else if ((inputTagFlag & 2)) {
    const refused = B_textConst(input);
    if (refused) return refused;
    const output = B_nextVar(input);
    // Own the `+input` coercion (decl included) in codeFromPrev so it's
    // non-hoistable: feeding a union dispatch (e.g. str->to(option(int))) can't
    // lift the type-narrow check below above its `let v0=+i`.
    const inputVar = input.v();
    output.cp = B_let(input.g, output.i, `+${inputVar}`);

    output.vc = [
      {
        // `+""` and `+"   "` are 0, so a zero result also has to show a digit.
        c: (_inputVar) =>
          `${
            expectedFormat === "int32"
              ? int32FormatValidation(output.i)
              : expectedFormat === "integer"
                ? integerFormatValidation(output.i)
                : `${output.i}==${output.i}`
          }&&(${output.i}||${inputVar}.trim())`,
        f: failInvalidType,
      },
    ];
    return output;
  } else if (
    (inputTagFlag & 2048) &&
    expectedFormat !== "int32" &&
    expectedFormat !== "integer" &&
    (input.g.o & 2)
  ) {
    return B_refine(input, input.e);
  } else if ((inputTagFlag & 4)) {
    if (input.s.format !== expectedFormat && expectedFormat === "int32") {
      // Formatted number sources are already integer-valued (the NumberFormat
      // invariant); only int32's range is left to check.
      return B_refine(input, input.e, [
        input.s.format === U
          ? { c: int32FormatValidation, f: failInvalidType }
          : {
              c: (inputVar) => `${inputVar}<=2147483647&&${inputVar}>=-2147483648`,
              f: failInvalidType,
            },
      ]);
    }
    if (expectedFormat === "integer" && input.s.format === U) {
      // Any formatted number source is already integer-valued (the NumberFormat
      // invariant), so only a bare number still needs the check.
      return B_refine(input, input.e, [{ c: integerFormatValidation, f: failInvalidType }]);
    }
  }
  return B_typeDecode(input, numberTag, inputTagFlag);
};

export const float: Internal = /* @__PURE__ */ initSchema(numberTag, numberDecoder);

export const int: Internal = /* @__PURE__ */ initSchema(numberTag, numberDecoder, (s) => {
  s.format = "int32";
  // The format's range as real bound fields, not just something the JSON
  // Schema emit knows: S.gte/S.lte compare against them, so a bound outside
  // int32 is caught as a contradiction instead of silently building.
  s.minimum = -2147483648;
  s.maximum = 2147483647;
});

// JSON Schema's unbounded `integer`: any number with no fractional part, with
// none of int32's range. Carries no bound fields - there is no range to
// advertise or for a user bound to contradict.
export const integer: Internal = /* @__PURE__ */ initSchema(numberTag, numberDecoder, (s) => {
  s.format = "integer";
});

// inputToString/stringDecoderFn/string are mutually recursive (stringDecoderFn
// falls back to inputToString, which builds its output schema via `string`)
// and so are kept together.
export const inputToString = (input: Val, schema: Internal = string): Val =>
  B_next(input, `""+${input.i}`, schema);
export const stringDecoderFn = (input: Val): Val => {
  const inputTagFlag = tagFlags[input.s.type]!;
  if (
    (inputTagFlag & (8 | 4 | 1024 | 16 | 32 | 2048)) && isLiteral(input.s)
  ) {
    const const_ = "" + (input.s.const as string);
    // The stringified literal is still a literal, so it wants `literalDecoder`
    // - taken off the source rather than imported, the way unionNarrowSchema
    // avoids naming a decoder. `isLiteral(input.s)` above is what guarantees
    // this is that decoder, and reaching this branch at all requires a literal
    // schema in the bundle: naming it statically would instead ship it to every
    // `S.string` consumer (+264 gz on that export, +4 on total).
    const schema = baseSchema(stringTag, false, input.s.decoder);
    schema.const = const_;
    return B_next(input, `"${const_}"`, schema);
  }
  if ((inputTagFlag & (8 | 4 | 1024))) {
    // The declared schema, not the bare `string`: a bound on the tail has to
    // reach the document that describes what the coercion produced.
    return inputToString(input, input.e);
  }
  return B_typeDecode(input, stringTag, inputTagFlag);
};
export const string: Internal = /* @__PURE__ */ initSchema(stringTag, stringDecoderFn);

// The text a carrier hands over when it is opened (CONTENT_CODEC_SPEC.md rule
// 3), carrying what document it claims to be. That marker is what lets the
// format parse the text instead of escaping it, without every other string
// being read as a document too - and the text still gets checked, because
// nothing has looked at it yet.
// @__NO_SIDE_EFFECTS__
export const openedText = (format: Internal): Internal => {
  const opened = copySchema(string);
  opened.flags = format.flags & 3;
  const stored = format.bytesCodec ? format : format.storedAs;
  if (stored) opened.storedAs = stored;
  return opened;
};

export const booleanDecoder: Builder = (input: Val) => {
  const inputTagFlag = tagFlags[input.s.type]!;
  if ((inputTagFlag & 2)) {
    const refused = B_textConst(input);
    if (refused) return refused;
    const output = B_nextVar(input);
    const inputVar = input.v();
    output.cp = `${B_let(input.g, output.i)}${B_failInvalidInput(input, U, `(${output.i}=${inputVar}==="true")||${inputVar}==="false"`)}`;
    return output;
  }
  return B_typeDecode(input, booleanTag, inputTagFlag);
};

export const bool: Internal = /* @__PURE__ */ initSchema(booleanTag, booleanDecoder);

export const bigintDecoder: Builder = (input: Val) => {
  const inputTagFlag = tagFlags[input.s.type]!;
  // TODO: Skip formats which 100% don't match
  if ((inputTagFlag & 2)) {
    const refused = B_textConst(input);
    if (refused) return refused;
    const output = B_nextVar(input);
    const inputVar = input.v();
    // `BigInt("")` and `BigInt("   ")` are 0n, so a zero result also has to
    // show a digit.
    output.cp = `${B_let(input.g, output.i)}try{${output.i}=BigInt(${inputVar})}catch(_)${B_block(B_failInvalidInput(input))}${B_failInvalidInput(input, U, `${output.i}||${inputVar}.trim()`)}`;
    return output;
  }
  if ((inputTagFlag & 4)) {
    return B_next(input, `BigInt(${input.i})`, input.e);
  }
  return B_typeDecode(input, bigintTag, inputTagFlag);
};

export const bigint: Internal = /* @__PURE__ */ initSchema(bigintTag, bigintDecoder);

export const symbol: Internal = /* @__PURE__ */ initSchema(symbolTag, (input: Val) =>
  B_typeDecode(input, symbolTag, tagFlags[input.s.type]!),
);

export const literalDecoder: Builder = (input: Val) => {
  const expectedSchema = input.e;
  if (expectedSchema.noValidation && !input.u) {
    return B_nextConst(input, expectedSchema);
  } else if (isLiteral(input.s)) {
    const from = input.s.const, to = expectedSchema.const;
    if (from === to || (from !== from && to !== to)) return input;
    // Inside a union member a const is checked, not replaced:
    // `S.array(S.literal(1))` into `S.array(S.literal(2)) | ...` takes only `[]`.
    // `null` and `undefined` still bridge to the member's const.
    if (!input.u || (tagFlags[input.s.type]! & (16 | 32))) return B_nextConst(input, expectedSchema);
    return B_refine(input, expectedSchema, [{ c: (inputVar) => `${inputVar}===${B_inlineConst(input, expectedSchema)}`, f: failInvalidType }]);
  } else {
    const schemaTagFlag = tagFlags[expectedSchema.type]!;

    if (
      (tagFlags[input.s.type]! & 2) &&
      (schemaTagFlag & (8 | 4 | 1024 | 16 | 32 | 2048))
    ) {
      const stringConstSchema = baseSchema(stringTag, false, literalDecoder);
      stringConstSchema.const = "" + (expectedSchema.const as string);

      const stringConstVal = B_nextConst(input, stringConstSchema, stringConstSchema);

      stringConstVal.vc = [
        {
          c: (inputVar) => `${inputVar}==="${stringConstSchema.const as string}"`,
          f: failInvalidType,
        },
      ];

      return B_nextConst(stringConstVal, expectedSchema, expectedSchema);
    } else if ((schemaTagFlag & 2048)) {
      return B_refine(input, expectedSchema, [{ c: nanCond, f: failInvalidType }]);
    } else if (schemaTagFlag & 2 && tagFlags[input.s.type]! & (4 | 8 | 1024)) {
      // A number, boolean or bigint meets a string const as its text (rule 1's
      // coercion), compared as the value that text spells.
      const text = expectedSchema.const as string;
      const met = B_textValue(input, input.s, text);
      return B_nextConst(
        B_refine(input, input.s, [{ c: (inputVar) => met ? `${inputVar}===${B_inlineText(input, input.s, text)}` : "false", f: failInvalidType }], expectedSchema),
        expectedSchema,
      );
    } else if (tagFlags[input.s.type]! & (64 | 128 | 4096 | 8192) && input.s.type !== expectedSchema.type) {
      // An object, array, function or instance is never a constant, and no
      // conversion reads one out of it: an equality check here would compile
      // and reject every value. The same type is a union narrowing to its
      // literal arm, where the equality check is the dispatch.
      return B_unsupportedDecode(input, input.s, expectedSchema);
    } else {
      return B_refine(input, expectedSchema, [
        {
          c: (inputVar) => `${inputVar}===${B_inlineConst(input, expectedSchema)}`,
          f: failInvalidType,
        },
      ]);
    }
  }
};

export const unit: Internal = /* @__PURE__ */ initSchema(undefinedTag, literalDecoder, (s) => {
  s.const = U;
});

export const void_: Internal = /* @__PURE__ */ initSchema(undefinedTag, literalDecoder, (s) => {
  s.const = U;
  s.name = "void";
});

export const nullLiteral: Internal = /* @__PURE__ */ initSchema(nullTag, literalDecoder, (s) => {
  s.const = null;
});

export const nan: Internal = /* @__PURE__ */ initSchema(nanTag, literalDecoder, (s) => {
  s.const = NaN;
});

export const Literal_parse = (value: unknown): Internal => {
  if (value === null) {
    return nullLiteral;
  } else {
    const tag = typeof value;
    if (tag === undefinedTag) {
      return unit;
    } else if (tag === numberTag && Number.isNaN(value as number)) {
      return nan;
    } else if (tag === objectTag) {
      const s = baseSchema(instanceTag, true, literalDecoder);
      s.class = (value as Record<string, unknown>)["constructor"];
      s.const = value;
      return s;
    } else {
      const s = baseSchema(tag, true, literalDecoder);
      s.const = value;
      return s;
    }
  }
}
