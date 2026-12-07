// `S.env` - an environment variable value, `string | undefined` on both sides
// the way `process.env` reports it: `undefined` is the unset var. A string
// format so JSON Schema is `{ type: "string" }`, not an instance with no
// document form. Empty string is absent unless the target keeps it with
// `S.minLength(0)`. A bare `S.string` is ambiguous.

import { type Check, initSchema, stringTag, tagFlags, U, type Internal, type Val } from "../base";
import { B_next, B_refine, B_unsupportedDecode, failInvalidType } from "../builder";
import { string, typeofCond } from "../primitives";
import { absentArm, convertTextEntry } from "./entries";

const definedCheck: Check = { c: (inputVar) => `${inputVar}!==void 0`, f: failInvalidType };

// A target that reads text - a string, or bytes taken as its UTF-8 - has no
// place for the unset var: an absent one reads it as its absent arm, a
// coercion or a jsonString rejects it itself, naming the unset var as what it
// was handed.
const rejectsUnset = (target: Internal): boolean =>
  ((tagFlags[target.type]! & 2) !== 0 || target.class === Uint8Array) && target.format !== "json" && !absentArm(target);

// Walks the chain and the scopes it was taken from: a union case scopes the
// group's narrow, whose check became the case condition.
const unchecked = (input: Val): boolean => {
  for (let val: Val | undefined = input; val; val = val.prev) {
    if (
      (val.vc && val.vc.some((check) => check.f === failInvalidType)) ||
      (val.b && !unchecked(val.b))
    ) {
      return false;
    }
  }
  return true;
};

const envDecoder = (input: Val): Val => {
  const flag = tagFlags[input.s.type]!;
  if (input.s === input.e || input.s.format === "env") {
    return input;
  }
  if (flag & 1) {
    // A parse into a text target checks the text once, here.
    return B_refine(input, input.e, [
      {
        c:
          input.e.to !== U && rejectsUnset(input.e.to)
            ? typeofCond(stringTag)
            : (inputVar) => `(typeof ${inputVar}==="string"||${inputVar}===void 0)`,
        f: failInvalidType,
      },
    ]);
  }
  const to = input.e.to;
  if (flag & 32 || (flag & 16 && to !== U && !absentArm(to))) {
    // The unset var, as a value of its own: a union case it sits in has
    // matched, so a target's check on it fails the way a bare env's does
    // instead of sending the value on to the next case. A text target refuses
    // it here, where it is known that no check made it text. An `undefined`
    // with no target to read it, or into a target with an absent arm that
    // reads it as it is, is the env's output as it is.
    const unset = B_next(input, "void 0", input.e);
    return to !== U && rejectsUnset(to) ? B_refine(unset, U, [definedCheck]) : unset;
  }
  if (flag & (2 | 16)) {
    return B_refine(input, input.e);
  }
  if (flag & (4 | 8 | 1024)) {
    return B_next(input, `""+${input.i}`, input.e);
  }
  return B_unsupportedDecode(input, input.s, input.e);
};

export const env: Internal = /* @__PURE__ */ initSchema(stringTag, envDecoder, (s) => {
  s.format = "env";
  s.name = "env";
  s.encoder = (input, target) =>
    convertTextEntry(
      // The env itself as the source, not a field a loop wrapped (`u`) or a
      // narrow a conversion produced, into a text target, unless a parse or a
      // union case checked the text already.
      (input.s === s || input.s.to === target) && !input.u && rejectsUnset(target) && unchecked(input)
        ? B_refine(input, s, [definedCheck], target)
        : input,
      target,
      string,
      true,
    );
});
