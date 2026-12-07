// The option family. The coder each schema also goes under is one whose output
// already holds `undefined`, which no other draw makes.
//
//   none   the factory's empty value parses to None, unless the item's own Input
//          side takes it: then the item answers.
//   some   any other value the item takes parses to Some of what the item
//          decodes it to. Some(None) and deeper are ReScript's
//          `{BS_PRIVATE_NESTED_SOME_NONE: n}`, one level deeper per option.
//   peel   `S.Option.getOr(None)` takes one option back off: over the factory
//          applied twice it answers every value as the factory applied once.
//   getOr  `S.Option.getOr(v)` answers as the option it wraps, with None read
//          as `v` and Some taken off: where the option keeps a value, so does
//          getOr. The default is the first value the item decodes to.
//   spell  a refused `S.Option.getOr(S.option(f(item)), v)` writes `v` with
//          as many Somes whichever factory `f` is: each is one option, so
//          over an item that outputs no option of its own, one per `f`
//          applied.
//   agree  each option answers alike through every outcome of parse and
//          encode (the modes family's property, asked of what this one builds).

import { show, structural } from "../unionFuzz/sample";
import { type Ctx, type Family, reason } from "./context";
import { agree } from "./modes";

type Op = (value: unknown) => unknown;

const NESTED = "BS_PRIVATE_NESTED_SOME_NONE";
const FACTORIES = [
  ["$option", [undefined]],
  ["$nullAsOption", [null]],
  ["$nullableAsOption", [undefined, null]],
] as const;

// An item whose output is no option of its own: its last link is neither a
// union nor an absent value.
const flat = (schema: any): boolean => {
  while (schema.to) schema = schema.to;
  return !schema.anyOf && schema.type !== "undefined" && schema.type !== "null";
};

const some = (value: unknown): unknown => {
  if (value === undefined) return { [NESTED]: 0 };
  const depth = (value as Record<string, unknown> | null)?.[NESTED];
  return typeof depth === "number" ? { [NESTED]: depth + 1 } : value;
};

const unsome = (value: unknown): unknown => {
  const depth = (value as Record<string, unknown> | null)?.[NESTED];
  return typeof depth !== "number" ? value : depth ? { [NESTED]: depth - 1 } : undefined;
};

const settle = (op: Op, value: unknown) => {
  try {
    const result = op(value);
    return { ok: true, value: result, show: show(result) };
  } catch (error) {
    return { ok: false, value: undefined, show: `a throw (${reason(error)})` };
  }
};

const check = async (ctx: Ctx): Promise<void> => {
  const { S, schema, inputs, isInput, report, compile, count } = ctx;
  const coder = compile("coder", () =>
    S.to(schema, S.optional(S.json), { decode: (v: unknown) => v, encode: (v: unknown) => v }),
  );
  for (const [label, item] of [
    ["", schema],
    ["coder ", coder],
  ] as const) {
    if (item === undefined) continue;
    const decode = compile<Op>("some", () => S.decodeOrThrow(item));
    // `v` is an Input value, so a schema that normalizes refuses it as the
    // default of an option of an option and spells it in the refusal: one
    // Some per layer `f` was applied, on top of whatever options the item
    // already outputs, which only a plain item rules out.
    const plain = flat(item);
    for (const [i] of inputs.slice(0, 3)) {
      if (i === undefined || i === null) continue;
      for (let layers = 1; layers <= 2; layers++) {
        const spelled: (number | undefined)[] = [];
        for (const [inner] of FACTORIES) {
          let wrapped = item;
          for (let n = 0; n < layers; n++) wrapped = S[inner](wrapped);
          try {
            S.$Option_getOr(S.$option(wrapped), i);
            spelled.push(undefined);
          } catch (error) {
            const somes = /^\[Sury\] Invalid default for .*?: the schema outputs ((?:Some\()*)/.exec((error as Error).message);
            spelled.push(somes ? somes[1]!.length / 5 : undefined);
          }
        }
        const shown = spelled.filter((somes) => somes !== undefined);
        if (shown.some((somes) => somes !== shown[0]) || (plain && shown.length && shown[0] !== layers)) {
          report(
            "spell",
            `getOr($option(f${layers > 1 ? `^${layers}` : ""}(${label}item)), ${show(i)}) spells the default with ${FACTORIES.map(([inner], n) => `${spelled[n] ?? "none"} Some(s) for ${inner}`).join(", ")}${plain ? `, not ${layers}` : ""}`,
          );
        }
      }
    }
    for (const [factory, empties] of FACTORIES) {
      const parse = compile<Op>("none", () => S.parseOrThrow(S[factory](item)));
      if (!parse) continue;
      await agree(ctx, `${factory}(${label}item)`, S[factory](item), {
        parse: [...empties, ...inputs.map(([i]) => i)],
        encode: [...empties, ...inputs.map(([i]) => i), ...ctx.outputs.map(([o]) => o)],
      });
      for (const empty of empties) {
        if (isInput(empty) === true) continue;
        count("results");
        try {
          const none = parse(empty);
          if (none !== undefined) report("none", `${factory}(${label}item) parsed ${show(empty)} to ${show(none)}, not None`);
        } catch (error) {
          report("none", `${factory}(${label}item) threw on ${show(empty)} - ${reason(error)}`);
        }
      }
      const peeled = compile<Op>("peel", () =>
        S.parseOrThrow(S.$Option_getOr(S[factory](S[factory](item)), undefined)),
      );
      if (peeled) {
        for (const value of [...empties, ...inputs.map(([i]) => i)]) {
          const once = settle(parse, value);
          const twice = settle(peeled, value);
          if (once.ok !== twice.ok || (once.ok && !structural(once.value, twice.value))) {
            report(
              "peel",
              `getOr(${factory}(${factory}(${label}item)), None) read ${show(value)} as ${twice.show}, not ${once.show}`,
            );
          }
        }
      }
      if (!decode) continue;
      let fallback: { value: unknown } | undefined;
      for (const [i] of inputs) {
        try {
          fallback = { value: decode(i) };
          break;
        } catch {}
      }
      let defaulted: Op | undefined;
      try {
        const built = fallback && S.$Option_getOr(S[factory](item), fallback.value);
        defaulted = built && compile<Op>("getOr", () => S.parseOrThrow(built));
      } catch (error) {
        // A default the item outputs changed is refused, and says so, as is
        // one behind a default the item already has. A Sury error is the
        // item's own refusal to convert, as `compile` reads one.
        if (
          (error as { code?: unknown }).code === undefined &&
          !/^\[Sury\] (Invalid|Can't set) default for /.test((error as Error).message)
        )
          report("getOr", `building getOr(${factory}(${label}item), ${show(fallback!.value)}) threw - ${reason(error)}`);
      }
      if (defaulted) {
        for (const value of [...empties, ...inputs.map(([i]) => i)]) {
          const option = settle(parse, value);
          const got = settle(defaulted, value);
          const expected = option.value === undefined ? fallback!.value : unsome(option.value);
          if (option.ok !== got.ok || (option.ok && !structural(got.value, expected))) {
            report(
              "getOr",
              `getOr(${factory}(${label}item), ${show(fallback!.value)}) read ${show(value)} as ${got.show}, not ${option.ok ? show(expected) : option.show}`,
            );
          }
        }
      }
      for (const [i] of inputs) {
        if ((empties as readonly unknown[]).includes(i)) continue;
        let expected: unknown;
        try {
          expected = some(decode(i));
        } catch {
          continue;
        }
        count("results");
        try {
          const parsed = parse(i);
          if (!structural(parsed, expected)) {
            report("some", `${factory}(${label}item) parsed ${show(i)} to ${show(parsed)}, not Some: ${show(expected)}`);
          }
        } catch (error) {
          report("some", `${factory}(${label}item) threw on ${show(i)}, which the item takes - ${reason(error)}`);
        }
      }
    }
  }
};

export const option: Family = { check };
