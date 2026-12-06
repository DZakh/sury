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
    "[Sury] Invalid default for string | undefined: the schema outputs Some(None) as undefined",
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

// The same where the stored form is converted, so it differs from the default
// whether or not the schema normalizes it: JSON text, a custom codec, a URL or
// a date written as text, a number read out of text.
test("a default whose stored form reads back as another value is refused", () => {
  const trimmed = () => S.email.with(S.trim);
  expect(() => S.optional(S.jsonString.with(S.to, trimmed()), "a@b.co\n")).toThrow(
    '[Sury] Invalid default for JSON string | undefined: the schema outputs "a@b.co\\n" as "a@b.co"',
  );
  expect(() =>
    S.optional(
      S.string.with(S.to, trimmed(), { decode: (x: string) => x.replace(/!$/, ""), encode: (x: string) => `${x}!` }),
      "a@b.co\n",
    ),
  ).toThrow('[Sury] Invalid default for string | undefined: the schema outputs "a@b.co\\n" as "a@b.co"');
  expect(() => S.object((s) => ({ f: s.fieldOr("f", S.jsonString.with(S.to, trimmed()), " a@b.co") }))).toThrow(
    '[Sury] Invalid default for JSON string | undefined: the schema outputs " a@b.co" as "a@b.co"',
  );
  expect(() => S.optional(S.url.with(S.to, S.string), "http://a/b c")).toThrow(
    '[Sury] Invalid default for URL | undefined: the schema outputs "http://a/b c" as "http://a/b%20c"',
  );
  expect(() => S.optional(S.date.with(S.to, S.string), "2020-01-01T00:00:00Z")).toThrow(
    '[Sury] Invalid default for Date | undefined: the schema outputs "2020-01-01T00:00:00Z" as "2020-01-01T00:00:00.000Z"',
  );
  expect(() => S.optional(S.string.with(S.to, S.number), -0)).toThrow(
    "[Sury] Invalid default for string | undefined: the schema outputs -0 as 0",
  );
});

// A codec that throws information away looks like a trim from outside, and
// its stored default is what a JSON Schema reader fills in.
test("a default a lossy codec reads back as another value is refused", () => {
  const nullToZero = () => S.schema(null).with(S.to, S.number, { decode: () => 0, encode: () => null });
  expect(() => S.optional(nullToZero(), 2)).toThrow(
    "[Sury] Invalid default for null | undefined: the schema outputs 2 as 0. Write it as 0, or as () => 2 to use it unchecked",
  );
  expect(S.parseOrThrow({}, S.schema({ f: S.optional(nullToZero(), () => 2) }))).toEqual({ f: 2 });
});

// The JS spelling is specs/optional-unknown-default.yaml; ReScript's has no TS type.
test("getOr over an option of unknown reads None as the default", () => {
  expect(S.parseOrThrow(undefined, R.$Option_getOr!(R.$option!(S.unknown), 5))).toBe(5);
  expect(S.parseOrThrow(null, R.$Option_getOr!(R.$nullAsOption!(S.unknown), 5))).toBe(5);
  expect(S.parseOrThrow("x", R.$Option_getOr!(R.$option!(S.unknown), 5))).toBe("x");
});

// Each suggested spelling has to work where it is pasted: `s.fieldOr` has no
// unchecked form, ReScript's is `getOrWith`, and a value only shows as source
// where both languages read it that way.
test("a refused default suggests only a fix its entry point takes", () => {
  const trimmed = () => S.string.with(S.trim);
  expect(() => S.object((s) => ({ f: s.fieldOr("f", trimmed(), " a") }))).toThrow(
    /^\[Sury\] Invalid default for string \| undefined: the schema outputs " a" as "a"\. Write it as "a"$/,
  );
  expect(() => R.$Option_getOr!(R.$option!(trimmed()), " a")).toThrow(
    /^\[Sury\] Invalid default for string \| undefined: the schema outputs " a" as "a"\. Write it as "a", or with S\.Option\.getOrWith to use it unchecked$/,
  );
  const nullToZero = () => S.schema(null).with(S.to, S.number, { decode: () => 0, encode: () => null });
  expect(() => R.$Option_getOr!(R.$option!(nullToZero()), 2)).toThrow(
    /^\[Sury\] Invalid default for null \| undefined: the schema outputs 2 as 0\. Write it with S\.Option\.getOrWith to use it unchecked$/,
  );
  expect(() => S.object((s) => ({ f: s.fieldOr("f", nullToZero(), 2) }))).toThrow(
    /^\[Sury\] Invalid default for null \| undefined: the schema outputs 2 as 0$/,
  );
  expect(() => S.optional(S.schema({ a: trimmed() }), { a: " x" })).toThrow(
    /^\[Sury\] Invalid default for \{ a: string; \} \| undefined: the schema outputs \{ a: " x"; \} as \{ a: "x"; \}$/,
  );
});

test("a default whose stored form fails to parse back says so", () => {
  expect(() =>
    S.optional(S.string.with(S.to, S.email, { decode: (x: string) => x, encode: (x: string) => `${x}!` }), "a@b.co"),
  ).toThrow('[Sury] Invalid default for string | undefined: parsing it back failed: Expected email, received "a@b.co!"');
});

test("a default the schema outputs unchanged is kept", () => {
  expect(S.parseOrThrow({}, S.schema({ f: S.optional(S.email.with(S.trim), "a@b.co") }))).toEqual({ f: "a@b.co" });
  expect(S.parseOrThrow({}, S.schema({ f: S.optional(S.date, new Date(5)) }))).toEqual({ f: new Date(5) });
  expect(S.parseOrThrow({}, S.schema({ f: S.optional(S.array(S.string.with(S.to, S.number)), [1, 2]) }))).toEqual({
    f: [1, 2],
  });
  expect(S.parseOrThrow({}, S.schema({ f: S.optional(S.url.with(S.to, S.string), "http://a/b%20c") }))).toEqual({
    f: "http://a/b%20c",
  });
});
