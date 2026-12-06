import { expect, test } from "vitest";

import * as S from "../index.mjs";

// A spec can't hold this: it runs every example on every parse variant, and
// parseAsResult refuses to compile the schema at all.
//
// FIXME: parseOrThrow fuses the field and reads it through jsonString's
// per-variant union, which leaves out an arm a sync operation can't run (the
// Blob is read async). An operation that collects failures doesn't fuse, so
// the union arrives typed and unionEncoder rebuilds it without that flag.
// Carrying the flag there also drops arms S.json is held to refuse
// (codec-json-object-shape-nullable-uint8array) and the async fallback the
// jsonstring-async-record specs rely on, so the fix needs those told apart.
const uuid = "550e8400-e29b-41d4-a716-446655440000";
const field = S.schema({ k: S.union([S.tuple([S.boolean, S.blob]), S.uuid]) }).with(S.to, S.jsonString);
const list = S.array(S.union([S.tuple([S.boolean, S.blob]), S.uuid])).with(S.to, S.jsonString);

test("a JSON string field whose union has an async arm parses a sync member", () => {
  expect(S.parseOrThrow({ k: uuid }, field)).toBe(`{"k":"${uuid}"}`);
  expect(S.parseOrThrow([uuid], list)).toBe(`["${uuid}"]`);
});

test("parseAsResult refuses the schema parseOrThrow takes", () => {
  expect(() => S.parseAsResult({ k: uuid }, field)).toThrow("Invalid async during sync operation");
  expect(() => S.parseAsResult([uuid], list)).toThrow("Invalid async during sync operation");
});
