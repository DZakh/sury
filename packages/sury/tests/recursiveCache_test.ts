import { expect, test } from "vitest";
import * as S from "../index.mjs";

// A spec can't hold this: it is about what a compile leaves behind for the
// rest of the process, not about the operation it builds.

const nodes = (schema: object): number => {
  let count = 0;
  for (let node = (schema as { c?: { n?: unknown } }).c; node; node = node.n as typeof node) count++;
  return count;
};

test("a schema built later keeps its own compiles off a shared definition", () => {
  const definition = (S.json as unknown as { definition: () => object }).definition();
  const build = () =>
    S.parseOrThrow(
      S.optional(
        S.json.with(S.to, S.optional(S.json), { decode: (v) => v, encode: (v) => v }),
        5,
      ),
    );
  build();
  const before = nodes(definition);
  for (let i = 0; i < 20; i++) build();
  expect(nodes(definition)).toBe(before);
});
