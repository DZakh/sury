import { expect, test } from "vitest";
import * as S from "../index.mjs";

// A default is checked against the Output type, refinements included. A spec
// can't hold these: the schema panics while it is built, so there is nothing
// for its other dimensions to describe.

const refinedUnion = S.union([S.string, S.number.with(S.to, S.string)]).with(
  S.refine,
  (value) => value !== "",
  { error: "empty" },
);

test("a union's own refinement rejects an S.optional default", () => {
  expect(() => S.optional(refinedUnion, "")).toThrow(
    "[Sury] Invalid default for string | number | undefined: empty",
  );
});

test("a union's own refinement rejects a fieldOr default", () => {
  expect(() => S.object((s) => ({ f: s.fieldOr("f", refinedUnion, "") }))).toThrow(
    "[Sury] Invalid default for string | number | undefined: empty",
  );
});

test("a default the refinement accepts is kept", () => {
  expect(S.parseOrThrow({}, S.object((s) => ({ f: s.fieldOr("f", refinedUnion, "x") })))).toEqual({
    f: "x",
  });
});

const R = S as unknown as Record<string, (...args: unknown[]) => S.Schema<unknown>>;
const nested = () => R.$option!(R.$option!(S.string));
const blankAsNone = () =>
  R.$option!(
    S.string.with(S.to, R.$option!(S.string), {
      decode: (v: string) => (v === "" ? undefined : v),
      encode: (v: unknown) => (v === undefined ? "" : v),
    } as never),
  );
const refused =
  "[Sury] Can't set default for string | undefined: an earlier default already takes undefined. Set one default";

// No Input parses to `Some(None)` here, and encoding it writes None's form.
test("a Some(None) default the schema never outputs is refused", () => {
  expect(() => R.$Option_getOr!(R.$option!(nested()), { BS_PRIVATE_NESTED_SOME_NONE: 0 })).toThrow(
    "[Sury] Invalid default for string | undefined: the schema outputs { BS_PRIVATE_NESTED_SOME_NONE: 0; } as undefined",
  );
});

test("getOr after a None default over a coder is refused", () => {
  expect(() => R.$Option_getOr!(R.$Option_getOr!(blankAsNone(), undefined), "y")).toThrow(refused);
});

test("getOr after a lazy None default over a coder is refused", () => {
  expect(() => R.$Option_getOr!(R.$Option_getOrWith!(blankAsNone(), () => undefined), "y")).toThrow(refused);
});

test("getOr after a lazy Some(None) default is refused", () => {
  expect(() =>
    R.$Option_getOr!(
      R.$Option_getOrWith!(R.$option!(nested()), () => ({ BS_PRIVATE_NESTED_SOME_NONE: 0 })),
      "y",
    ),
  ).toThrow(refused);
});

test("getOr after a value default is refused, since it never applies", () => {
  expect(() => R.$Option_getOr!(R.$Option_getOr!(nested(), "x"), "y")).toThrow(refused);
});

// A trim checks the text trimmed, so a default with the whitespace still on
// passed the Output check while the schema could never output it, and was
// rendered as written: a raw newline in a JSON string.
test("a default the schema would output changed is refused", () => {
  expect(() => S.optional(S.email.with(S.trim), "a@b.co\n")).toThrow(
    '[Sury] Invalid default for email | undefined: the schema outputs "a@b.co\\n" as "a@b.co"',
  );
  expect(() => S.object((s) => ({ f: s.fieldOr("f", S.email.with(S.trim), " a@b.co ") }))).toThrow(
    '[Sury] Invalid default for email | undefined: the schema outputs " a@b.co " as "a@b.co"',
  );
  expect(() => S.optional(S.union([S.email.with(S.trim), S.number]), "\ta@b.co")).toThrow(
    '[Sury] Invalid default for email | number | undefined: the schema outputs "\\ta@b.co" as "a@b.co"',
  );
});

test("a default the schema outputs unchanged is kept", () => {
  expect(S.parseOrThrow({}, S.schema({ f: S.optional(S.email.with(S.trim), "a@b.co") }))).toEqual({ f: "a@b.co" });
  expect(S.parseOrThrow({}, S.schema({ f: S.optional(S.date, new Date(5)) }))).toEqual({ f: new Date(5) });
  expect(S.parseOrThrow({}, S.schema({ f: S.optional(S.array(S.string.with(S.to, S.number)), [1, 2]) }))).toEqual({
    f: [1, 2],
  });
});
