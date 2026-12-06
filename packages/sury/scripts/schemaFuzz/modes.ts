// The modes family: one operation answers alike however it is asked.
//
//   agree   `parse*` and `encode*` answer every value as their `OrThrow` does,
//           through `AsResult`, `AsPromiseOrReject`, `AsResultPromise` and
//           `AsPromisableResult`: the same acceptance, the same value, and for
//           a Sury failure the same message. A foreign exception is wrapped by
//           a Result and thrown by the rest, so there only acceptance counts.
//           A schema only the async outcomes compile is held to
//           `AsPromiseOrReject` instead.
//
// The values are both sides' samples and a few that neither takes, so the
// failing path is asked as often as the valid one, encode included: a value of
// another type is where a trusting encode reads past what it holds, which is a
// foreign exception and is held to acceptance alone. The async outcomes compile
// a union that can't jump out of its dispatch, which raises where the sync one
// jumps; this is what holds the two to one answer. The option family asks it of
// the options it builds too (`agree`).

import { show } from "../unionFuzz/sample";
import type { Ctx, Family } from "./context";

type Answer = { ok: true; value: string } | { ok: false; message: string; foreign: boolean };

const FORMS = ["OrThrow", "AsResult", "AsPromiseOrReject", "AsResultPromise", "AsPromisableResult"] as const;
const JUNK: unknown[] = [1, [1], "x", null, undefined, {}];

const said = (answer: Answer): string => (answer.ok ? `ok(${answer.value})` : answer.message.replace(/\n/g, " / "));

const same = (a: Answer, b: Answer): boolean =>
  a.ok === b.ok && (a.ok ? said(a) === said(b) : a.foreign || (b as typeof a).foreign || a.message === (b as typeof a).message);

export const agree = async (
  ctx: Ctx,
  label: string,
  schema: unknown,
  values: { parse: unknown[]; encode: unknown[] },
): Promise<void> => {
  const { S, report, count } = ctx;
  const failed = (error: unknown): Answer => ({
    ok: false,
    message: (error as Error)?.message ?? String(error),
    foreign: !(error instanceof S.Error) || (error as { code?: string }).code === "invalid_conversion",
  });
  for (const op of ["parse", "encode"] as const) {
    const built: [string, (value: unknown) => unknown][] = [];
    for (const form of FORMS) {
      try {
        built.push([form, S[`${op}${form}`](schema)]);
      } catch {
        // Refused at creation: a sync form of an async schema, or the schema
        // itself, which the other families hold to its contract.
      }
    }
    if (built.length < 2) continue;
    for (const value of [...values[op], ...JUNK]) {
      const answers: [string, Answer][] = [];
      for (const [form, run] of built) {
        let answer: Answer;
        try {
          const produced = await run(value);
          const result = produced as { success: boolean; value?: unknown; error?: Error };
          answer =
            form === "OrThrow" || form === "AsPromiseOrReject"
              ? { ok: true, value: show(produced) }
              : result.success
                ? { ok: true, value: show(result.value) }
                : failed(result.error);
        } catch (error) {
          // A throw out of a Result outcome is a defect describing the schema,
          // and every outcome throws it alike.
          answer = failed(error);
        }
        answers.push([form, answer]);
      }
      count("results");
      const [first, expected] = answers[0]!;
      for (const [form, answer] of answers.slice(1)) {
        if (!same(answer, expected)) {
          report(
            "agree",
            `${op}${form}(${label}) answered ${show(value)} with ${said(answer)}, ${op}${first} with ${said(expected)}`,
          );
          break;
        }
      }
    }
  }
};

const check = (ctx: Ctx): Promise<void> =>
  agree(ctx, "schema", ctx.schema, {
    parse: ctx.inputs.map(([value]) => value),
    encode: [...ctx.outputs, ...ctx.inputs].map(([value]) => value),
  });

export const modes: Family = { check };
