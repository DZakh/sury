// Field conversion shared by `S.formData`, `S.env`, `S.urlSearchParams` and
// `S.queryString`. An entry is a string (a form may also carry a `File`).
// Carriers keep their own read/write loops.

import {
  anyOfTag,
  copySchema,
  inputExpression,
  type Internal,
  nullTag,
  setHas,
  tagFlags,
  type Tag,
  U,
  undefinedTag,
  unknown,
  unknownTag,
  type Val
} from "../base";
import {
  _var,
  B_failInvalidInput,
  B_invalidOperation,
  B_markOutput,
  B_merge,
  B_next,
  B_refine,
  B_scope,
  B_unsupportedDecode,
  operationArgVar
} from "../builder";
import {
  parse
} from "../parse";
import {
  openedText,
  string
} from "../primitives";

export const presentArm = (schema: Internal): Internal => {
  if (schema.type !== anyOfTag) {
    return schema;
  }
  const present: Internal[] = [];
  const has: Partial<Record<Tag, boolean>> = {};
  for (const variant of schema.anyOf!) {
    if (variant.type !== undefinedTag && variant.type !== nullTag) {
      present.push(variant);
      setHas(has, variant);
    }
  }
  if (present.length < 2) {
    return present[0] || schema;
  }
  const mut = copySchema(schema);
  mut.anyOf = present;
  mut.has = has;
  return mut;
};

export const decidesBlank = (schema: Internal): boolean => {
  const flag = tagFlags[schema.type]!;
  return flag & 256
    ? schema.anyOf!.every(decidesBlank)
    : !(flag & 2) ||
        schema.minLength !== U ||
        schema.const !== U ||
        schema.format !== U ||
        (schema.pattern !== U && !schema.pattern.test("")) ||
        (schema.to !== U && decidesBlank(schema.to));
};

export const admitsBlank = (schema: Internal): boolean =>
  schema.minLength === 0 ||
  schema.const === "" ||
  (schema.type === anyOfTag && schema.anyOf!.some(admitsBlank));

// Direct arms, not `has`: a nested union reads its own empty arm, with the
// default or conversion an entry reader would skip.
export const absentArm = (schema: Internal): Internal | undefined => {
  const arms = schema.anyOf || [schema];
  return arms.find((arm) => arm.type === undefinedTag) || arms.find((arm) => arm.type === nullTag);
};

// An entry with no absent arm of its own: a nested union that reads the
// missing value itself, with its own default. Not one with a text arm, which
// could keep a blank entry, so what a blank one means stays the question.
const absentOrNested = (schema: Internal): Internal | undefined =>
  absentArm(schema) ||
  schema.anyOf?.find(
    (arm) => arm.type === anyOfTag && absentArm(arm) !== U && !arm.anyOf!.some((member) => tagFlags[member.type]! & 2),
  );

export const beforeTo = (schema: Internal): Internal => {
  if (schema.to === U) {
    return schema;
  }
  const mut = copySchema(schema);
  // `delete`, not `= U`: `B_unionIsTransparent` counts a schema's keys, and a
  // key left present with an undefined value stops every union flattening.
  delete mut.to;
  return mut;
};

export const asList = (value: unknown): unknown[] =>
  value === U ? [] : Array.isArray(value) ? value : [value];

// The check names the target: `Expected number, received undefined` is the
// field's own vocabulary, and `string` is not.
export const asText = (input: Val, target: Internal): Val => {
  const output = B_next(input, input.i, string, target);
  output.v = _var;
  output.cp = B_failInvalidInput(input, target, `typeof ${input.i}==="string"`);
  return output;
};

// An assignment into the operation's own parameter: `make*` reads `g.r` to
// know the parameter is no longer the value it was given.
const rebinds = (item: Val): void => {
  if (item.i === operationArgVar) {
    item.g.r = true;
  }
};

export const armCode = (item: Val, source: Internal, target: Internal): string => {
  const armIn = B_scope(item);
  armIn.io = false;
  armIn.s = source;
  armIn.e = target;
  const armOut = parse(armIn);
  item.f |= armOut.f & 1;
  if (armOut.i === item.i) {
    return B_merge(armOut);
  }
  rebinds(item);
  return B_merge(armOut) + `${item.i}=${armOut.i};`;
};

export const keepsUndefined = (absent: Internal): boolean => absent.type === undefinedTag && absent.to === U;

export const absentCode = (item: Val, absent: Internal): string => {
  if (absent.to !== U) {
    return armCode(item, absent, absent);
  }
  if (absent.type === anyOfTag) {
    return armCode(item, absentArm(absent)!, absent);
  }
  if (absent.type === undefinedTag) {
    return "";
  }
  rebinds(item);
  return `${item.i}=null`;
};

export const readWrapped = (
  item: Val,
  schema: Internal,
  present: Internal,
  folds: boolean | undefined,
): Val => {
  const v = item.i;
  // The entry's text is known to be a representation, so a document format
  // among the arms is handed it as such rather than as a plain string, which
  // it would have to be told to read (CONTENT_CODEC_SPEC.md rule 4).
  const presentCode = armCode(item, present.format === "json" ? openedText(present) : item.s, present);
  let code = presentCode;
  if (folds !== U) {
    const absent = absentCode(item, absentOrNested(schema)!);
    code = presentCode
      ? `if(${folds ? v : `${v}!==void 0`}){${presentCode}}${absent && `else{${absent}}`}`
      : absent
        ? `if(${folds ? `!${v}` : `${v}===void 0`}){${absent}}`
        : "";
  }
  const output = B_next(item, v, beforeTo(schema), schema);
  output.v = _var;
  output.io = true;
  output.cp = code;
  output.f |= item.f & 1;
  return parse(B_markOutput(output, item));
};

// Text-only entry: no files, no checkboxes. Optional targets convert the
// present arm so `string -> string | undefined` is not rejected as ambiguous.
export const convertTextEntry = (
  input: Val,
  target: Internal,
  self: Internal,
  blank?: boolean,
): Val => {
  const absent = absentOrNested(target);
  const present = absent ? presentArm(target) : target;
  // Same split as a form field: a required `S.string` must choose, an
  // optional/nullable one reads `""` as absent - unless its present arm keeps
  // the blank entry, and then only a missing one is. Either way the arm runs
  // behind the test, never on the entry that is not there. `self` is the
  // no-blank converter so the present arm does not re-enter this check.
  if (blank && absent) {
    // Chained, not scoped: a parse checked the text on `input`, and only a
    // `prev` walk emits it.
    const item = B_next(input, input.v(), self, target);
    item.v = _var;
    // The form loop does `||void 0` before this wrap. Env fields are already
    // in the object, so `""` would otherwise survive an optional with no else.
    if (!admitsBlank(present) && keepsUndefined(absent)) {
      item.cp = `${item.i}=${item.i}||void 0;`;
      rebinds(item);
    }
    return readWrapped(item, target, present, !admitsBlank(present));
  }
  if (blank && !decidesBlank(target)) {
    B_invalidOperation(
      input,
      `Ambiguous "" for ${inputExpression(target)}. Should a blank input be rejected, kept, or read as absent? Choose with S.nonEmpty, S.minLength(0), or S.optional`,
    );
  }
  const flag = tagFlags[present.type]!;
  const textUnion = (flag & 256) && present.anyOf!.every((variant) => tagFlags[variant.type]! & 2);
  if ((flag & 256) && !textUnion) {
    if (self !== input.s) {
      // Handed to the union as the text it is. An entry's text is a
      // representation, so a JSON arm reads it rather than being told to by a
      // slot the entry has no way to take (CONTENT_CODEC_SPEC.md rule 4).
      const json = present.anyOf!.find((variant) => variant.format === "json");
      // An entry's text that a number, boolean or bigint arm reads is JSON
      // text too, so beside a JSON arm the value could come back as either.
      const rival = json && present.anyOf!.find((variant) => tagFlags[variant.type]! & (4 | 8 | 1024));
      if (rival) {
        B_invalidOperation(
          input,
          `Ambiguous ${inputExpression(input.s)} -> ${inputExpression(present)}. Its text is also JSON text. Choose one with S.to for ${inputExpression(input.s)} -> ${inputExpression(rival)}, or S.never -> ${inputExpression(rival)}`,
        );
      }
      const output = B_next(input, input.i, json ? openedText(json) : self, present);
      output.v = _var;
      return output;
    }
    return B_unsupportedDecode(input, input.s, present);
  }
  // An entry is text, so an instance reads it only where text converts to one:
  // a `Date`, or bytes taken as its UTF-8, as `S.string.with(S.to,
  // S.uint8Array)` does. A `File` stays the form codec's, which reads it as an
  // entry of its own.
  if ((flag & (64 | 128 | 512 | 8192)) && present.class !== Date && present.class !== Uint8Array) {
    return B_unsupportedDecode(input, input.s, present);
  }
  // A source that is already text (`S.env`) keeps its type instead of being
  // checked again. Not for a jsonString target: an entry's text is a
  // representation, which the format reads from an unknown source, where a
  // plain string would have to say (CONTENT_CODEC_SPEC.md rule 4).
  if ((tagFlags[input.s.type]! & 2) && present.format !== "json") {
    return B_refine(input, string, U, present);
  }
  return !textUnion && (present.type === unknownTag || (flag & (2 | 16 | 32)))
    ? B_refine(input, unknown, U, present)
    : asText(input, present);
};
