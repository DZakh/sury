// pnpm borsh:compliance             community byte vectors (vectors.ts)
// pnpm borsh:fuzz [--seed=N]        generated schemas against borsh-js and themselves
// pnpm borsh:oracle [--seed=N]      generated schemas against borsh-rs, built with cargo
// pnpm borsh:bench                  a NEAR transaction against borsh-js

import { isDeepStrictEqual } from "node:util";
import * as S from "sury";
import vectors, { unexpressed } from "./vectors.ts";

const toHex = (bytes: Uint8Array): string => Buffer.from(bytes).toString("hex");
const fromHex = (hex: string): Uint8Array => new Uint8Array(Buffer.from(hex, "hex"));

const outcome = (run: () => unknown): { value: unknown } | { error: unknown } => {
  try {
    return { value: run() };
  } catch (error) {
    return { error };
  }
};

// A rejection is a Sury error: anything else thrown is the codec crashing.
const rejected = (result: { value: unknown } | { error: unknown }): string | undefined =>
  !("error" in result) ? "accepted" : result.error instanceof S.Error ? undefined : `threw ${String(result.error)}`;

const compliance = (): number => {
  const failures: string[] = [];
  const counts: Record<string, number> = {};
  for (const vector of vectors) {
    const label = `${vector.source}: ${vector.name}`;
    counts[vector.source] = (counts[vector.source] ?? 0) + 1;
    const schema = outcome(vector.schema);
    if ("error" in schema) {
      failures.push(`${label}: schema threw ${String(schema.error)}`);
      continue;
    }
    const encode = () => S.encodeOrThrow(schema.value as S.Schema<unknown, unknown>, S.borsh);
    const decode = () => S.decodeOrThrow(S.borsh, schema.value as S.Schema<unknown, unknown>);
    if ("refused" in vector) {
      const why = rejected(outcome(encode));
      if (why) failures.push(`${label}: the type compiled (${why})`);
    } else if ("decodeRejects" in vector) {
      const why = rejected(outcome(() => decode()(fromHex(vector.decodeRejects))));
      if (why) failures.push(`${label}: ${vector.decodeRejects} ${why}`);
    } else if ("encodeRejects" in vector) {
      const why = rejected(outcome(() => encode()(vector.encodeRejects)));
      if (why) failures.push(`${label}: encoding ${String(vector.encodeRejects)} ${why}`);
    } else {
      const encoded = outcome(() => toHex(encode()(vector.value) as Uint8Array));
      if (!("value" in encoded) || encoded.value !== vector.hex) {
        failures.push(`${label}: encoded ${"value" in encoded ? encoded.value : String(encoded.error)}, expected ${vector.hex}`);
      }
      const decoded = outcome(() => decode()(fromHex(vector.hex)));
      if (!("value" in decoded) || !isDeepStrictEqual(decoded.value, vector.value)) {
        failures.push(`${label}: decoded ${"value" in decoded ? S.toInputExpression(decoded.value as never) : String(decoded.error)}`);
      }
      const parsed = outcome(() => S.parseOrThrow(S.borsh.with(S.to, schema.value as S.Schema<unknown, unknown>))(fromHex(vector.hex)));
      if (!("value" in parsed) || !isDeepStrictEqual(parsed.value, vector.value)) failures.push(`${label}: parse disagrees with decode`);
    }
  }
  console.log(`${vectors.length} vectors: ${Object.entries(counts).map(([source, count]) => `${source} ${count}`).join(", ")}`);
  console.log(`${Object.keys(unexpressed).length} cases no Sury schema spells, listed in vectors.ts`);
  for (const failure of failures) console.log(`  ✗ ${failure}`);
  console.log(failures.length ? `${failures.length} failed` : "all passed");
  return failures.length ? 1 : 0;
};

const command = process.argv[2] ?? "compliance";
const seed = Number(process.argv.find((arg) => arg.startsWith("--seed="))?.slice(7) ?? 1);
if (command === "compliance") process.exit(compliance());
else if (command === "fuzz") process.exit((await import("./fuzz.ts")).fuzz(seed));
else if (command === "oracle") process.exit(await (await import("./oracle.ts")).oracle(seed));
else if (command === "bench") process.exit((await import("./bench.ts")).bench());
else {
  console.error(`Unknown command ${command}. Expected compliance, fuzz, oracle or bench`);
  process.exit(1);
}
