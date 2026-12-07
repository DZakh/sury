import {
  anyOfTag,
  arrayTag,
  type BGlobal,
  type Check,
  type Continuation,
  compilePath,
  type Failure,
  type ErrorDetails,
  conversionSite,
  errorAt,
  errorSite,
  type Flag,
  hasPathDyn,
  immutableEmptyArray,
  inlinedProperty,
  inlinedValueFromString,
  inputExpression,
  type Internal,
  isLiteral,
  stringTag,
  type InvalidInputDetails,
  type Path,
  pathConcat,
  pathEmpty,
  pathExpr,
  pathToText,
  constructed,
  s,
  stringify,
  type SuryErrorRecord,
  toError,
  tagFlags,
  U,
  unknown,
  type Val
} from "./base";

export type Builder = (input: Val) => Val;
export type Encoder = (input: Val, target: Internal) => Val;

// `_var`/`_linkVar`/`_notVarBeforeValidation`/`_notVarAtParent`/`_notVar`
// and `failInvalidType` are top-level consts (not object methods) because
// they're compared/stored by reference (`val.v = _var`, `val.v !== _var`,
// `check.f === failInvalidType`) - a method wrapper would break that
// identity comparison.

export function _var(this: Val): string {
  return this.i;
}

// B_refine links through `prev`; B_scope through `b` so merge does not walk
// the source as `prev` (a scope is a new segment over the same value).
const _linkVar = function (this: Val): string {
  return (this.b || this.prev)!.v();
};

export function _notVarBeforeValidation(this: Val): string {
  const val = this;
  const v = B_varWithoutAllocation(val.g);
  val.cp = B_let(val.g, v, val.i, val);
  val.i = v;
  val.v = _var;
  return v;
}

export function _notVarAtParent(this: Val): string {
  const val = this;
  const parent = val.p!;
  // A re-readable field access (`parent[key]`). Its decl hoists onto the
  // parent, which outlives this field's own segment - field vals are often
  // materialized late (e.g. completeObjectVal's optional-field check), after
  // their merge code was emitted, so owning it here would drop the decl.
  // If the parent is itself finalized (cached bond after its block closed -
  // #240), re-read inline: the only still-open vals are ancestors whose
  // segments precede the parent's guard, so hoisting there could read
  // `parent[key]` before that guard; inlining defers it to a guarded use.
  if (parent.fz) {
    val.v = _var;
    return val.i;
  }
  const v = B_varWithoutAllocation(val.g);
  B_hoistDecl(parent, v, val.i);
  val.v = _var;
  val.i = v;
  return v;
}

export function _notVar(this: Val): string {
  const val: Val = this;
  // Already emitted (a late materialization after this val's segment was
  // merged - e.g. a fused `.to` stage reading a previous stage's transformed
  // output): owning a fresh decl here would drop it (the phantom-var fusion
  // bug). Re-read the inline expression instead. Like `_notVarAtParent`'s
  // finalized guard, but that sibling's inline is always an atomic
  // `parent[key]`, whereas a transform val's inline can be compound (e.g.
  // `""+x`), so parenthesize it to stay correct under any operator a consumer
  // wraps it in (`+(""+x)`, not `+""+x`). Mutating `inline` (not just
  // returning the wrap) keeps a second `.var()` - now routed through `_var` -
  // consistent. Re-reading is sound only because the inlines that reach here
  // are idempotent (`""+x`, `+x`): side-effecting/allocating coercions
  // (`BigInt(...)`, `new Date(...)`, `new Array(...)`) are var-materialized by
  // an eager check before they can finalize, and their referenced vars live
  // in an enclosing segment (not a closed loop/`.then` scope).
  if (val.fz) {
    val.v = _var;
    val.i = `(${val.i})`;
    return val.i;
  }
  const v = B_varWithoutAllocation(val.g);
  if (val.prev !== U) {
    // Own the decl in codeFromPrev: a non-empty codeFromPrev is
    // non-hoistable in `merge`, so a union discriminant reading this var
    // can't be lifted above its `let` (the str->to(option(int)) bug class).
    if (val.i === "") {
      // No inline value yet (assigned by code that already reads this val):
      // declare ahead of the existing producing code.
      val.cp = B_let(val.g, v, U, val) + val.cp;
    } else {
      // Declare-and-assign after it; `v` is fresh, so nothing emitted reads it.
      val.cp += B_let(val.g, v, val.i, val);
    }
  } else {
    // No prev to anchor to; hoist onto the val itself (its own segment
    // outlives the materialization).
    B_hoistDecl(val, v, val.i === "" ? U : val.i);
  }
  val.v = _var;
  val.i = v;
  return v;
}

export const operationArgVar = "i";

// Pass this as `fail` on every check that wants "expected X, received Y"
// error semantics. Stable reference → adjacent checks fuse.
// A format's range check is a type check for that format, so it answers to
// `errorMessage.format` rather than `errorMessage.type` - keeping it the same
// Check the plain type-narrow uses is what lets the two fuse into one
// condition instead of two throws.
export const failInvalidType = (input: Val): (value: unknown) => ErrorDetails => {
  const em = input.e.errorMessage;
  return B_invalidInputBuilder(
    U,
    U,
    em && (input.e.format !== U && em.format !== U ? em.format : em.type !== U ? em.type : em._)
  )(input);
}

// Bumps the raise counter: an embedded value is reached through `e[N]`, and
// anything callable behind that accessor may raise - a fail helper, a user
// transform, `S.json`'s validator. Counting every embed over-reports for the
// inert ones (a symbol literal compared with `===`), which is the safe
// direction: union codegen wraps a case in a `try` it turns out not to need,
// rather than dropping the fallback a raise needed.
export const B_embed = (b: Val, value: unknown): string => (b.g.t++, B_embedPure(b, value));

// B_embed for a value generated code can't raise through - a helper that
// never throws. Skipping the raise counter keeps union codegen from wrapping
// the case in a `try` it doesn't need, and keeps loop bodies recognizable as
// throw-free so array/dict can drop an empty item loop.
export const B_embedPure = (b: Val, value: unknown): string => `e[${b.g.e.push(value) - 1}]`;

export const B_inlineConst = (b: Val, schema: Internal): string => {
  const tagFlag = tagFlags[schema.type]!, const_ = schema.const;
  return (tagFlag & 16)
    ? "void 0"
    : (tagFlag & 2)
      ? inlinedValueFromString(const_ as string)
      : (tagFlag & 1024)
        ? (const_ as unknown as string) + "n"
        : (tagFlag & (16384 | 4096 | 8192))
          // Symbol/function/instance consts are compared, never called.
          ? B_embedPure(b, schema.const)
          // Interpolated, -0 is written as 0.
          : Object.is(const_, -0) ? "-0" : const_ as unknown as string;
};

export const B_varWithoutAllocation = (g: BGlobal): string => `v${++g.v}`;

// Every generated declaration goes through here: a `let` spelled elsewhere
// compiles, then scopes wrong inside a collecting child's labelled block
// (tests/operations_test.ts holds the source to it). With an `owner`, the name
// waits for the owner's merge: a var materialized late is read from one
// stretch and declared by another.
export const B_let = (g: BGlobal, name: string, init?: string, owner?: Val): string => {
  if (!g.c) return `let ${name}${init === U ? "" : `=${init}`};`;
  (owner ? (owner.hn ||= []) : g.l!).push(name);
  return init === U ? "" : `${name}=${init};`;
};

// A scope whose code runs more than once or on its own - an item loop's body,
// a callback's - declares what it holds at its head, so each run gets fresh
// bindings: a bare declaration reads `undefined` again, and a closure keeps its
// own iteration's value.
export const B_sink = (g: BGlobal, emit: () => string): string => {
  const outer = g.l;
  if (!outer) return emit();
  const l: string[] = (g.l = []);
  try {
    const code = emit();
    return code && l.length ? `let ${[...new Set(l)]};${code}` : code;
  } finally {
    g.l = outer;
  }
};

// Append a `let` declaration to a still-open owner val, emitted after the
// owner's checks in `merge`. The owner is the materialized val's immediate
// context (its `prev`, its `parent` for a field read, or itself); since the
// decl lands at the owner's segment end - after the owner's guard, before
// its dependent code - that immediate owner already dominates and outlives
// every use, so no separate scope-tree is needed. The owner must be
// unfinalized; `_notVarAtParent` guards this explicitly.
export const B_hoistDecl = (owner: Val, name: string, init?: string): void => {
  if (owner.g.c) owner.ha = (owner.ha || "") + B_let(owner.g, name, init, owner);
  else owner.hd += (owner.hd && ",") + (init === U ? name : `${name}=${init}`);
}

export const B_operationArg = (
  schema: Internal,
  expected: Internal,
  flag: Flag
): Val => {
  // Every Val literal in the codegen path lists the same fields in the same
  // order (undefined where unset) so V8 gives them all ONE hidden class -
  // monomorphic property reads in the hot merge/parse loops and faster
  // allocation. Keep this canonical order in sync across all Val creators.
  return {
    b: U,
    p: U,
    v: _var,
    i: operationArgVar,
    s: schema,
    io: U,
    e: expected,
    prev: U,
    f: 0,
    d: U,
    fv: U,
    cp: "",
    fu: U,
    fs: U,
    hd: "",
    fz: U,
    vc: U,
    u: U,
    t: U,
    path: pathEmpty,
    g: {
      o: flag,
      e: [],
      v: -1,
      t: 0,
      j: 0,
      x: U,
    },
    o: U,
  };
}

// Every raise the compiler makes, whether the operation is being built or run.
// The record carries no stack; parse.ts attaches one at whichever boundary the
// failure escapes through.
export const B_throw = (errorDetails: ErrorDetails): never => {
  throw toError(errorDetails);
}

export const B_unsupportedDecode = (b: Val, from: Internal, target: Internal): never =>
  B_throw({
    code: "unsupported_decode",
    from,
    to: target,
    reason: `Can't decode ${inputExpression(from)} -> ${inputExpression(target)}. Define custom codec with S.to`,
    path: compilePath(b.path),
  });

// Snapshot a static path into the embed; a PathDyn is the next generated
// argument, evaluated only on throw.
export const B_pathArg = (b: Val): string =>
  hasPathDyn(b.path) ? "," + pathExpr(b.path) : "";

export const B_pathSnap = (b: Val): Path | undefined =>
  hasPathDyn(b.path) ? U : (b.path as Path);

// A failed check, as the statement that follows it - or, with `cond`, the
// whole check. The exit where the code around it can jump (`BGlobal.x`), the
// raise otherwise; a raising check reads `cond||raise`, the shorter spelling,
// and every schema's generated code is mostly these. The record is built only
// where the exit reads it, by `fn` itself (every fail builder answers a
// record, see `Check`).
export const B_fail = <TArg>(
  b: Val,
  fn: (arg: TArg, path?: Path) => ErrorDetails,
  arg: string,
  cond?: string,
): string => {
  const exit = b.g.x;
  let jump: string | undefined;
  if (exit) {
    const path = B_pathArg(b);
    let embedded = "";
    jump = exit(
      (unbuilt) =>
        `${(embedded ||= B_embedPure(b, fn))}${unbuilt ? `,${arg}${path}` : `(${arg}${path})`}`,
    );
  }
  if (jump === U) {
    const raise = B_failWithArg(b, fn, arg);
    return cond ? `${cond}||${raise};` : raise;
  }
  b.g.j++;
  return cond ? `if(!(${cond}))${jump}${jump[0] === "{" ? "" : ";"}` : jump;
};

// The exit a child of a container takes in an operation that collects every
// failure (`BGlobal.k`): record, then leave the child's labelled block, so the
// siblings after it still run. With no record it only leaves - what a
// container whose children failed does before code that would read its value.
// Tagged so a container nested inside knows it collects too; a union case
// compiles under the union's own exit, which is why a union is one failure.
const B_childExit = (g: BGlobal, label: { l?: string }): NonNullable<BGlobal["x"]> => {
  const exit = ((record?: Failure) => {
    const jump = `break ${(label.l ||= `c${++g.v}`)}`;
    if (!record) return jump;
    g.kj = (g.kj || 0) + 1;
    return `{${g.k}=[${g.k},${record(true)}];${jump}}`;
  }) as NonNullable<BGlobal["x"]> & { k?: 1 };
  exit.k = 1;
  return exit;
};

// Read off the current exit rather than kept as its own `BGlobal` field: every
// place that swaps `g.x` then swaps this answer with it. A union case a value
// can reach only through its own dispatch answers `k` as a function, since
// whether it still collects changes once it records (union.ts).
export const B_collects = (g: BGlobal): boolean => {
  const k = (g.x as { k?: 1 | (() => boolean) } | undefined)?.k;
  return typeof k === "function" ? k() : !!k;
};

// Where the child's code can still raise (a recursive schema's operation, a
// refiner's own throw, a union that can't jump), the wrap adds a `catch` that
// records the raise, so its siblings still run. The parse runs inside as well
// as the merge: a decoder emits some of its code while it parses.
export const B_child = (g: BGlobal, emit: () => void): ((code: string, val: Val) => string) => {
  const x = g.x;
  const y = g.y;
  const raises = g.t;
  const label: { l?: string } = {};
  g.x = B_childExit(g, label);
  g.y = () => `break ${(label.l ||= `c${++g.v}`)}`;
  g.c = (g.c || 0) + 1;
  try {
    emit();
  } finally {
    g.x = x;
    g.y = y;
    g.c!--;
  }
  return (code, val) => {
    if (!code) return code;
    if (g.t !== raises) {
      g.kj = (g.kj || 0) + 1;
      const e = B_varWithoutAllocation(g);
      const errorOf = B_errorOf(val);
      // What a union that couldn't jump raised has been recorded already.
      code = `try{${code}}catch(${e}){${g.k}=${B_embedPure(val, (list: unknown, thrown: unknown) =>
        (thrown as Settled | undefined)?.t === settledTag ? list : [list, errorOf(thrown)],
      )}(${g.k},${e})}`;
    }
    return label.l ? `${label.l}:{${code}}` : code;
  };
};

// A failure's statement where a block goes: an exit's is one already
// (`BGlobal.x`), a raise gets the braces.
export const B_block = (statement: string): string =>
  statement[0] === "{" ? statement : `{${statement}}`;

// Emits `body` with the exit cleared: it lands inside a callback, which a jump
// can't leave. The parse of what goes there has to run inside it as well as the
// merge - a decoder emits some of its code while it parses.
export const B_detached = (g: BGlobal, body: () => string): string => {
  const x = g.x, y = g.y;
  g.x = g.y = U;
  try {
    return B_sink(g, body);
  } finally {
    g.x = x;
    g.y = y;
  }
};

export const B_then = (param: string, body: string, ret: string): Continuation => (settle) =>
  `${param}=>{${settle ? `try{${body}}catch(x){return ${settle}(x)}` : body}return ${ret}}`;

// The native `then` on the answer, never the answer's own: a thenable could
// call H synchronously and have the `try` wrap its error a second time
// (codec-custom-async-sync-thenable). Anything with a `.catch` is adopted first,
// so a promise from another library still works
// (codec-custom-async-foreign-promise); a native one comes back as itself.
const nativeThen = Promise.prototype.then;
// The result is marked handled: a container or union arm that fails a later
// check leaves it behind, and its rejection would reach Node's
// unhandled-rejection exit. Whatever does read it still sees the rejection.
const fusedThen = (answer: Promise<unknown>, ok: unknown, no: unknown): Promise<unknown> => {
  const result = nativeThen.call(typeof answer?.catch === "function" ? Promise.resolve(answer) : answer, ok as never, no as never);
  result.catch(() => {});
  return result;
};

export const B_asyncTry = (output: Val, call: string, raise: string, path: string): void => {
  const name = output.i;
  const rj = path ? `x=>${raise}(x${path})` : raise;
  const decl = B_let(output.g, name);
  const cp = (value: string) => `${decl}try{${name}=${value}}catch(x){${raise}(x${path})}`;
  let thenRef: string | undefined, fused: string | undefined, then: Continuation | undefined, settled = false;
  const native = (ok: string, no: string) =>
    cp(`${(thenRef ??= B_embedPure(output, fusedThen))}(${call},${ok},${no})`);
  const built = (output.cp = native("void 0", rj));
  output.fu = (ok, same) => {
    if (output.cp !== built || output.fz) return false;
    output.cp = fused = native(ok(), rj);
    if (same) then = ok;
    return true;
  };
  output.fs = (val, apply) => {
    if (val.i !== name) return false;
    if (apply && !settled && then && output.cp === fused && !output.fz) {
      const settleRef = B_embedPure(output, settle);
      output.cp = native(then(settleRef), `x=>{try{${raise}(x${path})}catch(y){return ${settleRef}(y)}}`);
      settled = true;
    }
    return settled;
  };
};

export const B_raiser = <TArg>(b: Val, fn: (arg: TArg, path?: Path) => ErrorDetails): string =>
  B_embed(b, (a: TArg, p?: Path) => {
    B_throw(fn(a, p));
  });

// A failure as the expression that raises it.
export const B_failWithArg = <TArg>(
  b: Val,
  fn: (arg: TArg, path?: Path) => ErrorDetails,
  arg: string,
): string => `${B_raiser(b, fn)}(${arg}${B_pathArg(b)})`;

// Record a raise that reaches generated code without an embed behind it - the
// bare `throw` a loop wrapper re-raises a nested error with. Union codegen
// decides whether a case needs a `try` by bracketing an emission and reading
// `g.t`, so a raise counted by neither this nor `B_embed` is a case that
// silently loses its fallback.
export const B_markThrow = (b: Val): void => {
  b.g.t++;
}

// A coder's or refiner's own throw as `invalid_conversion`. Split from the
// Sury-cause branch below so an operation tail (every bundle) carries only this
// half. `(input, to) => (cause, path) => error`, like every other fail builder:
// the two schemas are the site's, what was thrown is the failure's.
const B_foreignFail = (
  input: Val,
  to: Internal
): ((cause: unknown, path: Path) => ErrorDetails) => {
  let site: object;
  return (cause, path) => {
    const error = Object.create((site ??= conversionSite(input.s, to))) as SuryErrorRecord;
    error.code = "invalid_conversion";
    error.path = path;
    error.cause = cause;
    error.reason =
      cause instanceof Error ? ("" + cause).replace(/^Error: /, "") : stringify(cause);
    return error as unknown as ErrorDetails;
  };
};

// A failure Sury built in this operation is copied rather than mutated: user
// code may throw one retained instance more than once, and prepending onto it
// makes the second parse report `a.a` (specs/recursive-retained-error.yaml).
// The copy keeps the record's prototype, where its check settled `expected`
// (base.ts `errorSite`); without it the copy reads `Expected undefined`. A record
// owns only enumerable data, so `Object.assign` is enough.
//
// What user code threw (`caller`, or anything the constructor built) is never
// copied: it may be frozen, read its stack off itself, or own a field shadowing
// a read-only key on the prototype. The failure takes it as its prototype, so
// its code, reason, class and fields read through, and owns only `path`,
// `cause` and a union's prefixed cases. A deeper level wraps the same original
// again rather than nesting.
export const B_prefixPath = (error: SuryErrorRecord, p: Path, caller?: boolean): SuryErrorRecord => {
  if (!p.length) return error;
  const path = pathConcat(p, error.path);
  const proto = Object.getPrototypeOf(error) as SuryErrorRecord;
  const original = Object.hasOwn(error, "cause") && error.cause === proto ? proto : caller || constructed.has(error) ? error : U;
  // A case's path is as absolute as the union's own, so it moves with it.
  const unionErrors = (error.unionErrors as SuryErrorRecord[] | undefined)?.map((caseError) =>
    B_prefixPath(caseError, p),
  );
  if (original === U) {
    const copy = Object.assign(Object.create(proto), error) as SuryErrorRecord;
    copy.path = path;
    if (unionErrors) copy.unionErrors = unionErrors;
    return copy;
  }
  const field = (value: unknown): PropertyDescriptor => ({ value, enumerable: true, writable: true, configurable: true });
  const own: PropertyDescriptorMap = { path: field(path), cause: field(original) };
  if (unionErrors) own.unionErrors = field(unionErrors);
  return Object.create(original, own) as SuryErrorRecord;
};

export const B_conversionFail = (
  input: Val,
  to: Internal
): ((cause: unknown, path?: Path) => ErrorDetails) => {
  const foreign = B_foreignFail(input, to);
  return (cause, path) => {
    const p = path ?? compilePath(input.path);
    if (cause && (cause as { s?: symbol }).s === s) {
      const error = cause as unknown as SuryErrorRecord;

      // A SuryError thrown by user code carries only the path it named, so the
      // path it was reached through is prepended here.
      return B_prefixPath(error, p, true) as unknown as ErrorDetails;
    }
    return foreign(cause, p);
  };
};

// The error an operation answers with when it answers rather than throws
// (Result, boolean, Standard Schema): a Sury failure as it is, anything else -
// a getter, a coder or refiner hit on a value it was never written for -
// wrapped, so every outcome shape holds a SuryError and a consumer never has to
// tell a validation failure from an exception by inspecting it. Not the
// throwing outcomes: there the exception is the answer, and it stays raw.
// `to` is the chain's last schema, the one the caller named: the operation
// arg's own `e` is the private chain-head copy `compileChain` builds.
export const B_errorOf = (input: Val): ((e: unknown) => SuryErrorRecord) => {
  let to = input.e;
  while (to.to) to = to.to;
  const foreign = B_foreignFail(input, to);
  const path = compilePath(input.path);
  return (e) =>
    e && (e as { s?: symbol }).s === s
      ? (e as SuryErrorRecord)
      : toError(foreign(e, path));
};

// Drop-in `check.fail` builder for InvalidInput failures. The `(~input) =>
// (value, path) => error` shape is what makes the site prototype possible: the
// middle call happens once, while the check is being compiled, so everything
// the failures of this check share is settled there - the static path with it,
// concatenated once rather than per failure. It also snapshots rather than
// capturing the val, which would pin the whole val chain into the embed array.
//
// A path the generated code has to compute - a loop index, a for-in key -
// arrives as the second argument instead, and only on throw.
export const B_invalidInputBuilder = (
  expected?: Internal,
  extraPath: Path = pathEmpty,
  reasonOverride?: string
): (input: Val) => (value: unknown, path?: Path) => ErrorDetails => (input) => {
  const snap = B_pathSnap(input);
  const staticPath = snap !== U ? pathConcat(snap, extraPath) : U;
  // Built on the first failure, not here: a compile emits a check whether or
  // not any value ever fails it, and most never do.
  let site: object;
  return (value, path) =>
    errorAt(
      (site ??= errorSite(expected ?? input.e, (input.prev || input).s, reasonOverride)),
      staticPath ?? pathConcat(path ?? pathEmpty, extraPath),
      value
    );
};

export const B_failWithErrorMessage = (
  key: string,
  defaultMessage?: string
): (input: Val) => (value: unknown, path?: Path) => ErrorDetails => (input) => {
  const em = input.e.errorMessage as Record<string, string | undefined> | undefined;
  const m = em?.[key] ?? em?.["_"] ?? defaultMessage;
  return m !== U ? B_invalidInputBuilder(U, U, m)(input) : failInvalidType(input);
};

// A failed `invalid_input` for a decoder that splices its own statements (a
// `catch` around `JSON.parse`, a hand-built guard) rather than going through
// the `check` pipeline.
export const B_failInvalidInput = (input: Val, expected: Internal = input.e, cond?: string): string =>
  B_fail(input, B_invalidInputBuilder(expected)(input), input.v(), cond);

// Caller must verify `val.vc` is truthy and `val.expected.noValidation !==
// true` first - the `!` unwrap below is unchecked. `inputVar` is usually
// `val.prev.var()`.
const B_emitChecks = (val: Val, inputVar: string): string => {
  const checks = val.vc!;
  let out = "", i = 0, len = checks.length;
  while (i < len) {
    const head = checks[i]!, fail = head.f;
    let cond = head.c(inputVar);
    i++;
    // Extend the fused cond while the next check shares this `fail`.
    while (i < len && checks[i]!.f === fail) {
      cond += "&&" + checks[i]!.c(inputVar);
      i++;
    }
    out += B_fail(val, fail(val), inputVar, cond);
  }
  return out;
}

// A hoisted type-narrow kept in both forms: `c` routes the value to the next
// union case (dispatch), and re-emitting it against `v` rejects the case from
// inside a `try` (fallback). Only `c` and the two strings it needs are captured -
// most cases never emit the rejecting form, so its closure and embed slot are
// built on demand (see `unionRejectCond`).
export type Hoist = {
  v: Val;
  i: string;
  c: string;
}
export type HoistCond = { c: string; h: Hoist[] }

// Walks past the refines a member stacks on its case input (a nested union's
// own narrow, its refiner), so the check a refined union member lifts is its
// dispatch condition as a bare one's is.
const B_settled = (val: Val | undefined): boolean => {
  while (!(val!.cp || val!.hd || val!.ha) && (val = val!.prev) !== U) {
    if (!val.t || val.w) return true;
  }
  return false;
};

// Walks the val.prev chain and assembles generated code: every
// non-`noValidation` check is emitted inline. With `~out` (union codegen),
// type-narrow checks (fail === failInvalidType) lift into it as a dispatch
// discriminant instead of being emitted; constraint refines still emit inline so
// their case-specific error message survives.
export const B_merge = (val: Val, out?: HoistCond): string => {
  let current: Val | undefined = val, code = "";

  while (current !== U) {
    const val: Val = current;
    current = val.prev;
    let currentCode = "";

    if (val.vc) {
      // Type-narrows hoist only when they can't strand a decl the lifted
      // check reads: a transforming val is safe iff no code lies between it
      // and a stable input var - a non-transforming val, or a union case's
      // input (`w`) - else the lifted check runs before that producer (the
      // str->to(option(int)) "v0 is not defined" bug class). A checked val
      // with no prev at all stays inline. The var is read before deciding:
      // naming a transform's result is code, and B_settled has to see it
      // (a case converting to `""+i` that a literal target then checks).
      // No prev means this is the operation argument itself, and its own var
      // already holds the value the checks are about. Naming the var only
      // adds code, so a check B_settled refuses before it is still refused
      // after, and a `noValidation` one that won't lift never reads it.
      let lifts = !!out && (!val.t || B_settled(val));
      const inputVar = lifts || val.e.noValidation !== true ? (current || val).v() : "";
      if (lifts && val.t) lifts = B_settled(val);
      if (lifts) {
        const checks = val.vc;
        let hoisted = "";
        for (let i = 0; i < checks.length; i++) {
          const check = checks[i]!;
          const condCode = check.c(inputVar);
          if (check.f === failInvalidType) {
            hoisted = hoisted ? `${hoisted}&&${condCode}` : condCode;
          } else if (val.e.noValidation !== true) {
            // `noValidation` is intentionally bypassed for the hoisted part -
            // the cond routes between cases, it doesn't reject, so suppressing
            // it would break dispatch.
            currentCode += B_fail(val, check.f(val), inputVar, condCode);
          }
        }
        if (hoisted) {
          out!.c = out!.c ? `${hoisted}&&${out!.c}` : hoisted;
          out!.h.unshift({ v: val, i: inputVar, c: hoisted });
        }
      } else if (val.e.noValidation !== true) {
        currentCode = B_emitChecks(val, inputVar);
      }
    }

    // Hoisted decls land after this val's checks. `hd` is filled only outside
    // a collecting child (`B_hoistDecl`), so it can stay a `let`.
    if (val.hn) val.g.l!.push(...val.hn);
    if (val.hd) currentCode += `let ${val.hd};`;
    if (val.ha) currentCode += val.ha;

    // Now emitted: a later cached-bond materialization can't hoist onto it.
    val.fz = true;
    const k = val.g.k;
    if (val.k && k && code !== "" && val.g.y) {
      const m = B_varWithoutAllocation(val.g);
      code = B_let(val.g, m, k) + val.cp + currentCode + `if(${k}!==${m})${val.g.y()};` + code;
    } else code = val.cp + currentCode + code;
  }

  return code;
}

// A refined val's checks read its predecessor's var, allocated only once they
// are merged. A conversion past a value built here that took the inline before
// then would build it a second time, so it takes the var now. Not for a type
// narrow, which a union lifts into its dispatch instead of reading the var.
export const B_holdRefined = (val: Val): void => {
  if (val.t && val.v === _linkVar && val.e.noValidation !== true && val.vc?.some((check) => check.f !== failInvalidType)) val.v();
};

// Rebinds `val.v` so the next call to it also stashes the resolved var name
// (and switches `nextVal.v` to the plain `_var` reader) onto `nextVal` -
// links a derived val's var resolution to its source without eagerly
// materializing a var. Shared by every "derive a val from a val" builder.
const B_linkVar = (val: Val, nextVal: Val): void => {
  const get = val.v.bind(val);
  val.v = () => (nextVal.i = get(), nextVal.v = _var, nextVal.i);
}

export const B_next = (prev: Val, initial: string, schema: Internal, expected: Internal = prev.e): Val => {
  // No `d`: this val is a *new* value, so `prev`'s field vals don't describe
  // it. Inheriting them let a reader of a transformed object read the fields
  // of the value that went in - a flattened member's codec ran and its result
  // was then discarded field by field (#368's FIXME). `valGet` re-reads them
  // off this value instead. B_scope, which names the *same* value, does share
  // `d` - that aliasing is the correct one.
  // Canonical Val field order (see B_operationArg).
  return {
    b: U,
    p: U,
    v: _notVar,
    i: initial,
    s: schema,
    io: U,
    e: expected,
    prev,
    f: 0,
    d: U,
    fv: U,
    cp: "",
    fu: U,
    fs: U,
    hd: "",
    fz: U,
    vc: U,
    u: U,
    t: true,
    path: prev.path,
    g: prev.g,
    o: U,
  };
}

// Pass a non-empty `~checks` or omit it. Never pass `~checks=[]` -
// that would break the val.checks "absent iff no checks" invariant.
export const B_refine = (val: Val, schema: Internal = val.s, checks?: Check[], expected: Internal = val.e): Val => {
  const shouldLink = val.v !== _var;
  // Canonical Val field order (see B_operationArg).
  const nextVal: Val = {
    b: U,
    p: U,
    v: shouldLink ? _linkVar : _var,
    i: val.i,
    s: schema,
    io: U,
    e: expected,
    prev: val,
    f: val.f,
    d: val.d,
    fv: U,
    cp: "",
    fu: U,
    fs: U,
    hd: "",
    fz: U,
    vc: checks,
    u: U,
    t: val.t,
    path: val.path,
    g: val.g,
    o: U,
  };
  if (shouldLink) B_linkVar(val, nextVal);
  return nextVal;
}

// Lazy-allocate helper for mutating an existing val (as opposed to
// building a local array and passing it through `refine`).
export const B_pushCheck = (val: Val, check: Check): void => {
  (val.vc ??= []).push(check);
}

// Applies both refiners. Output checks wrap `val` via refine; input checks push
// onto `valInput.vc`, which emits ahead of the decoder body - they have to read
// what the decoder was *handed*. A schema that narrows leaves nothing else to
// read it from: a union assigns its result over the operation argument, so an
// `allOf` refinement placed after it looks for keys the object arm just
// stripped. Sets isOutput on the result.
//
// The parse loop applies refiners itself only for primitive decoders, so every
// decoder that sets isOutput - object, array, tuple, union, recursive - has to
// call this. Not calling it silently drops the user's S.refine.
//
// Without `valInput` the value is its own input, as a record a codec built is:
// its input checks read it where the output checks do, an async one once it
// resolves, and a record not as the carrier it was read from.
export const B_markOutput = (val: Val, valInput?: Val): Val => {
  const from = valInput || val;
  const ir = from.e.inputRefiner;
  let outC: Check[] = ir ? ir(from) : [];
  if (valInput) {
    if (outC.length) (valInput.vc ??= []).push(...outC);
    outC = [];
  }
  const rf = val.e.refiner;
  if (rf) outC = outC.concat(rf(val));
  // An async result is a Promise, so the output checks run where the value
  // is: inside a `.then`, the way the parse loop continues an async val.
  if (outC.length && (val.f & 1)) {
    const v = val.v();
    const then = B_then(v, B_detached(val.g, () => B_merge(B_refine(B_scope(val), U, outC))), v);
    if (!val.fu?.(then, true)) {
      val.i = `${v}.then(${then()})`;
      val.v = _notVar;
    }
  } else if (outC.length) val = B_refine(val, U, outC);
  val.io = true;
  return val;
}

// Used in union codegen: splice a literal child's checks into the parent
// as dispatch discriminants. Each cond's `inputVar` is rewritten to
// `parent[key]`; `fail` stays shared so lifted checks fuse with the
// parent's own type guard. No-op if the child has no checks.
export const B_hoistChildChecks = (parent: Val, child: Val, key: string): void => {
  const checks = child.vc;
  if (checks) {
    const accessor = inlinedProperty("", key, parent.s.type === arrayTag);
    for (let i = 0; i < checks.length; i++) {
      const check = checks[i]!;
      B_pushCheck(parent, { c: (v) => check.c(v + accessor), f: check.f });
    }
    child.vc = U;
  }
}

export const B_dynamicScope = (from: Val, locationVar: string): Val => {
  // `additionalItems` doubles as the value schema for a dict-shaped val.
  // Extract it via a real pattern match: a non-`Schema` mode (`Strip`/`Strict`
  // on a fixed-property object) must never be cast to a schema - that string
  // reaching `isLiteral` is the `'const' in "strip"` crash. Callers only pass
  // dict sources; the `unknown` fallback keeps a misuse safe instead of crashing.
  const schemaAdditionalItems = from.s.additionalItems;
  const expectedAdditionalItems = from.e.additionalItems;
  // Canonical Val field order (see B_operationArg).
  return {
    b: U,
    p: from,
    v: _notVarBeforeValidation,
    i: `${from.v()}[${locationVar}]`,
    s:
      schemaAdditionalItems !== U && typeof schemaAdditionalItems !== "string"
        ? schemaAdditionalItems
        : unknown,
    io: U,
    e:
      expectedAdditionalItems !== U && typeof expectedAdditionalItems !== "string"
        ? expectedAdditionalItems
        : unknown,
    prev: U,
    f: from.f,
    d: U,
    fv: U,
    cp: "",
    fu: U,
    fs: U,
    hd: "",
    fz: U,
    vc: U,
    u: U,
    t: U,
    path: pathConcat(from.path, [{ e: locationVar }]),
    g: from.g,
    o: U,
  };
}

export const B_nextConst = (from: Val, schema: Internal, expected?: Internal): Val =>
  B_next(from, B_inlineConst(from, schema), schema, expected);

// The expression to read a val by when it will be read more than once - the
// conversion reads it, and whatever the conversion's own result is spliced into
// may read that. `v()` hands back the var that already stands for the value
// wherever one does, and hoists one only where the source is an expression
// nothing has named yet, which is the case a second read would repeat.
export const B_readOnce = (input: Val): string => input.v();
// Fresh var, already named: `v()` must not allocate a second copy of it.
export const B_nextVar = (input: Val, schema: Internal = input.e, expected: Internal = schema): Val => {
  const output = B_next(input, B_varWithoutAllocation(input.g), schema, expected);
  output.v = _var;
  return output;
};

// Same as B_nextVar but for the case that re-uses an input's var name as the
// output storage (field default `or`, missing-key encoder for optional fields).
// Also marks the val as the output side of the current io step.
export const B_nextVarOutput = (input: Val, initial: string, schema: Internal, expected: Internal = schema): Val => {
  const output = B_next(input, initial, schema, expected);
  output.v = _var;
  output.io = true;
  return output;
};

// A conversion's result, held in a var. The splice that reads it may read it
// twice (jsonString's escape-free form does), and unlike a property path this is
// a fresh pass over the whole value - so it is computed once, the way
// B_conversion computes a custom coder's result once.
export const B_computed = (input: Val, code: string, schema: Internal): Val => {
  const output = B_nextVar(input, schema, input.e);
  output.cp = B_let(input.g, output.i, code);
  return output;
};

// Async children of a container in an operation that collects: a child's
// rejection becomes a value (`B_settle`), so the join sees every child instead
// of the first to fail, and the join raises what they found together, in
// field order (`B_join`). What it raises is `settled`'s shape, which the next
// join up passes through and the operation's rejection handler reads.
export const settledTag = {};
export type Settled = { t: typeof settledTag; l: unknown[] };
const settle = (thrown: unknown): Settled =>
  (thrown as Settled | undefined)?.t === settledTag ? (thrown as Settled) : { t: settledTag, l: [thrown] };
export const B_settle = (container: Val, child: Val, guard?: boolean): string =>
  child.fs?.(child)
    ? child.i
    : `${guard ? `${child.i}&&` : ""}${child.i}.then(void 0,${B_embedPure(container, settle)})`;
// Answers for the container's sync children too, so it clears `k`. The failed
// test is a snapshot of the list, and a sibling that collected after it reads
// as this container failing: harmless, the operation fails with it either way.
export const B_join = (container: Val, slots: string): string => {
  const g = container.g, k = g.k!;
  let failed = "0";
  if (container.k) {
    failed = B_varWithoutAllocation(g);
    container.cp = B_let(g, failed, k) + container.cp;
    failed = `${k}!==${failed}`;
    container.k = U;
  }
  return `${B_embedPure(container, (was: unknown, values: unknown[]) => {
    let found: unknown[] | undefined;
    for (let idx = 0; idx < values.length; idx++) {
      const value = values[idx] as Settled | undefined;
      if (value?.t === settledTag) (found ||= []).push(...value.l);
    }
    if (found || was) throw { t: settledTag, l: found || [] };
  })}(${failed},${slots});`;
};

export const B_asyncVal = (from: Val, initial: string): Val => {
  const v = B_next(from, initial, from.s);
  v.f = 1; // 1
  return v;
}

// A val the rest of the pipeline continues from inside a `.then`. Async is
// declared, not discovered: a sync operation that reaches one is rejected here,
// where it is written, rather than returning a promise its caller never asked
// for.
export const B_markAsync = (input: Val, output: Val): void => {
  if (!(input.g.o & 1)) { // 1
    B_throw({
      code: "invalid_operation",
      path: pathEmpty,
      reason: "Invalid async during sync operation",
    });
  }
  output.f |= 1; // 1
}

export const B_addObjectField = (objectVal: Val, location: string, val: Val): void => {
  if (objectVal.s.type === arrayTag) objectVal.s.items!.push(val.s);
  else {
    if (!val.o) objectVal.s.required!.push(location);
    objectVal.s.properties![location] = val.s;
  }

  // Async field values must be reachable as a plain identifier so
  // the accumulator in completeObjectVal can use val.inline as a
  // destructuring/reference target. For e.g. array-of-async, the
  // asyncVal's inline is a Promise.all(...) expression, not a var.
  // This has to happen before val->merge, which finalizes the prev
  // chain and locks the emitted code.
  if (val.f & 1) {
    val.v();
    // completeObjectVal's join settles a field on this same answer, read from
    // the container's scope, which a child's exit answers the same way.
    if (B_collects(val.g) && val.g.k) val.fs?.(val, true);
  }
  objectVal.cp += B_merge(val);
  objectVal.d![location] = val;
}

// Code that reads a container's value but lands inside the container's own
// segment, ahead of the guard `B_merge` puts after it (a flattened member's
// refine or transform): run only if the container's own children, whose code
// is already in `container.cp`, collected no failure. Its declarations go to
// the sink, since the `if` is a block.
export const B_unlessCollected = (container: Val, emit: () => string): void => {
  const g = container.g, k = g.k;
  if (!k || !B_collects(g)) {
    container.cp += emit();
    return;
  }
  g.c = (g.c || 0) + 1;
  try {
    const code = emit();
    if (!code) return;
    const m = B_varWithoutAllocation(g);
    container.cp = B_let(g, m, k) + container.cp + `if(${k}===${m}){${code}}`;
  } finally {
    g.c!--;
  }
};

// A container's child, in its own scope when the operation collects: a failure
// anywhere in it leaves only this child's code. `produce` is a thunk because
// the parse has to run inside the child's exit.
export const B_field = (container: Val, location: string, produce: () => Val): void => {
  let val!: Val;
  const emit = () => B_addObjectField(container, location, (val = produce()));
  const g = container.g;
  if (!B_collects(g)) return emit();
  const start = container.cp.length, collected = g.kj;
  const wrap = B_child(g, emit);
  container.cp = container.cp.slice(0, start) + wrap(container.cp.slice(start), val);
  if (g.kj !== collected) container.k = true;
};

export const B_addKey = (objVal: Val, key: string, value: Val): string =>
  `${objVal.v()}[${key}]=${value.i}`;

// A dict's key comes from the value, and assigning one named `__proto__` would
// set the rebuilt object's prototype rather than add the key: a computed key in
// a literal is always an own property.
export const B_setDynamicKey = (objVal: Val, key: string, value: string): string => {
  const object = objVal.v();
  return `${key}==="__proto__"?${object}={...${object},[${key}]:${value}}:${object}[${key}]=${value}`;
};

export const B_scope = (val: Val): Val => {
  const shouldLink = val.v !== _var;

  // Canonical Val field order (see B_operationArg).
  const nextVal: Val = {
    b: val,
    p: U,
    v: shouldLink ? _linkVar : _var,
    i: val.i,
    s: val.s,
    io: val.io,
    e: val.e,
    prev: U,
    f: 0,
    // Shared, not dropped as in B_next: a scope names the same value, so the
    // same field vals describe it.
    d: val.d,
    fv: U,
    cp: "",
    fu: U,
    fs: U,
    hd: "",
    fz: U,
    vc: U,
    u: false,
    t: false,
    path: val.path,
    g: val.g,
    o: U,
  };
  if (shouldLink) B_linkVar(val, nextVal);
  return nextVal;
}

// Compiles one custom coder of `S.to` into the chain. The two seams differ in
// exactly one thing: what the coder's result claims to already be, which is
// what decides how much of the target the parse loop still runs over it.
//
//  - `junction` (the JS `{decode, encode}` surface): the result claims
//    `unknown`, so the loop owes the target a full decode. A coder returning
//    the wrong thing is caught there.
//  - otherwise (`$to`, the ReScript `~custom` adapter's seam):
//    the result claims the target itself, so the loop only runs what a typed
//    decode would, the same deal `S.decodeOrThrow` gives a caller who declares the
//    input's schema. The ReScript compiler has already checked the coder's
//    signature, so the skipped work is provably redundant.
//
// A literal target is the exception, and `compileDecoder` states the same
// rule for its typed input: a type says "string", never "the string \"a\"",
// so a const is checked whatever the value claims to be.
export const B_conversion = (
  fn: (value: unknown) => unknown,
  isAsync?: boolean,
  junction?: boolean,
): Builder => {
  return (input: Val): Val => {
    const target = input.e.to!;
    const output = B_nextVar(
      input,
      junction || isLiteral(target) ? unknown : target,
      target,
    );
    if (isAsync) B_markAsync(input, output);
    const inputValue = input.vc ? input.v() : input.i;
    // Called inside the `try` below, so nothing it raises gets past it.
    const embeddedFn = B_embedPure(input, fn);
    // Whatever the coder throws or rejects with - a `SuryError` it raised on
    // purpose or a TypeError it hit on a value it was never written for - is
    // that conversion failing, so in a union it is what hands the value to the
    // next case rather than aborting the operation (#347); a refiner's throw
    // is wrapped the same way (modifiers.ts `refine`). The foreign errors that
    // do escape a union are a getter's, which never enter this try.
    const conversionFail = B_conversionFail(input, target);
    const call = `${embeddedFn}(${inputValue})`;
    if (isAsync) B_asyncTry(output, call, B_raiser(output, conversionFail), B_pathArg(output));
    else output.cp = `${B_let(input.g, output.i)}try{${output.i}=${call}}catch(x)${B_block(B_fail(output, conversionFail, `x`))}`;
    // A val whose result the target's own refiners can attach to. `val.vc`
    // checks emit at the *pre-transform* slot (`prev.v()` in B_merge), so
    // leaving them on the coder's own val would validate what went into the
    // coder instead of what came out - `S.uuid->S.to(userSchema, ~custom=…)`
    // ran the uuid pattern over the user object. The junction seam never
    // hits this: its `unknown` source makes the loop compile the target's
    // decoder, which supplies a val of its own. The trusted seam claims the
    // target outright, so it has to supply one.
    return output.s === unknown ? output : B_refine(output);
  };
};

// The "never" codec slot. The union planner compares against this reference
// to find a direction a variant can't take: such a variant accepts nothing
// and yields to its siblings, while standalone it rejects the operation here,
// at creation.
export const B_neverSlot: Builder = (input: Val) =>
  B_invalidOperation(
    input,
    `Nothing decodes ${inputExpression(input.e)} -> ${inputExpression(input.e.to!)}. It is marked with S.never`,
  );

// The node a link's content reading comes from: the schema, or the arm that
// carries one where the schema is a union - which has neither a kind nor
// `.to` of its own, though linking a carrier to `S.optional(S.jsonString)` puts
// the same two readings on the table as linking it to `S.jsonString`. A
// nested member holds its arms' payloads as its own, refined or not.
export const B_contentNode = (schema: Internal): Internal =>
  (!(schema.flags & 3) && schema.anyOf?.flatMap((member) => B_unionHeld(member, true)).find((arm) => arm.flags & 3)) || schema;

// Whether two payloads are of different kinds, which is what puts two readings
// of a link on the table - store the source's value in the target, or open the
// source and hand its payload over. Which applies is the reading bit on the target
// (CONTENT_CODEC_SPEC.md rules 1 to 3, all written down as the link is made);
// neither is rule 4, asked below. Both alphabets are one kind, and `S.json`
// and `S.jsonString` another.
export const B_contentDiffers = (from: Internal, to: Internal): boolean =>
  !!((from.flags & 3) && (to.flags & 3) && ((from.flags ^ to.flags) & 3));

// A plain string: the one schema that is both a JSON value and text
// (CONTENT_CODEC_SPEC.md), so a link from it into a JSON text format has the
// two readings a bytes carrier's has. A format (`S.email`) can't spell a
// document and a literal is a value, so each stores; a carrier's opened text
// and a union narrow carry the kind bits and are already known to be text.
export const B_isText = (schema: Internal): boolean =>
  schema.type === stringTag && !(schema.flags & 3) && schema.format === U && !isLiteral(schema);

// The reading a reversed node takes, set as `reverseReading` on every schema
// that carries a payload kind. The link into a node is, reversed, the one out
// of it read the other way: opening `mut` into `next` was storing `next` into
// `mut`. A union's reading sits on the arm that carries a payload, and only
// plain text reaches that arm forward - the union hands it over per case. A
// carrier or another union meets the union whole and is refused there (the
// axis stops at a union), so only a reading written on the union itself crosses
// back to it; lifting the arm's instead compiled an encode whose decode
// refuses. The arm is also what tells a union of plain text from one holding a
// payload, and only the former takes the derivation below.
//
// That derivation is the one reading the forward side leaves unwritten: a
// payload naming text as what it holds settles the link, but the text is
// `S.string` itself, a shared singleton, and marking it would mean copying it
// on every such link. So the fact is derived where the pair is in hand: read
// back, the text is stored in the payload. `codec-jsonstring-string` and
// `codec-jsonstring-optional-string` pin both shapes, and
// `codec-uint8array-optional-jsonstring-unsupported` is what fails when the
// union test goes.
export const B_reverseReading = (mut: Internal, next?: Internal): number => {
  if (!next) return 0;
  const nextNode = B_contentNode(next);
  const readFrom = mut.flags & 3 || mut.anyOf ? next : nextNode;
  return readFrom.flags & 12
    ? (readFrom.flags & 12) ^ 12
    : !(nextNode.flags & 3) && mut.flags & 3 && (next.has ? next.has[stringTag] : next.type === stringTag)
      ? 8
      : 0;
};

// CONTENT_CODEC_SPEC.md rule 4, asked while compiling by the schemas that
// declare a payload - `json`, `jsonString`, `base64`, `uint8Array`, `file` -
// and by a union carrying its `.to` into one. Two payload declarations of
// different kinds and nothing settling which reading applies: between two
// renderings the caller picks with a slot, and where a slot has nowhere to go
// - a union on either side, or `S.json`, the document itself with no opened
// form - the pair is undecodable as written.
//
// Asked here rather than by `S.to`, which is what makes the chained spelling
// legal: `S.file.with(S.to, S.jsonString).with(S.to, S.array(x))` grows the
// `.to` that settles it only on the second call, and a link-time check rejects
// a pipeline the compiler can see is fine. Inlined at each caller rather than
// wrapped around their decoders: a wrapper applied at module scope makes every
// operation reach the payload schemas, and `parseOrThrow` grew 10,988 gz.
//
// `from` is the node that authored the link into `to`, which is not `input.s`:
// a union case parses its arm from the type narrow, and a bytes read from text
// types its result as the format singleton, so `input.s` there is a schema with
// no `.to` at all - and the question would go unasked, leaving rule 2 to apply
// in silence. The `.to` step of the parse loop refines from the node it just
// finished, so `prev.e` is that node wherever the loop reached `to`; a union
// names itself, since its own decoder is what splits the link per arm.
//
// Not `@__NO_SIDE_EFFECTS__`: the call is the effect, and a bundler honouring
// the annotation would drop the statement as an unused pure call.
export const B_rejectUnsettled = (input: Val, to: Internal, from = input.prev && input.prev.e): void => {
  if (
    from &&
    from.to === to &&
    !(to.flags & 12) &&
    B_contentDiffers(B_contentNode(from), B_contentNode(to))
  ) {
    !(from.flags & 16) && !(to.flags & 16) && B_contentNode(from) === from && B_contentNode(to) === to
      ? B_askReading(input, from, to)
      : B_unsupportedDecode(input, from, to);
  }
};

// Rule 4's question, for a pair of payload kinds and for plain text meeting a
// JSON text format alike: the one wording, with what is being read named.
export const B_askReading = (input: Val, from: Internal, to: Internal): never =>
  B_invalidOperation(
    input,
    `Ambiguous ${inputExpression(from)} -> ${inputExpression(to)}. Should the ${
      B_isText(from) || B_isText(to) ? "text" : "bytes"
    } be packed or unpacked? Choose with S.to and "pack" or "unpack"`,
  );

export const B_invalidOperation = (val: Val, description: string): never =>
  B_throw({ code: "invalid_operation", reason: description, path: compilePath(val.path) });

// A failure an opaque embed throws is rooted at its own `[]`, so the path it
// was reached through goes in front. Only a Sury failure has a path: a foreign
// error (a getter's throw, a file read) leaves with its identity.
export const rethrowWithPath = (error: unknown, path: Path): never => {
  throw error && (error as { s?: symbol }).s === s ? B_prefixPath(error as SuryErrorRecord, path) : error;
};

// Opaque embed (a recursive self-call): a compiled function that does not take
// a path. Inlined item parsers thread the path to the fail helper instead.
// Wraps only the synchronous throw: an async call at a path goes through
// `B_asyncTry` instead (recursive.ts).
export const B_mergeWithPathPrepend = (val: Val, parent: Val): string => {
  if (!parent.path.length) return B_merge(val);
  const valCode = B_merge(val);
  const errorVar = B_varWithoutAllocation(val.g);
  return `try{${valCode}}catch(${errorVar}){${B_embed(val, rethrowWithPath)}(${errorVar},${pathExpr(parent.path)})}`;
};

export const noopOperation = (i: unknown): unknown => i;
(noopOperation as unknown as Record<string, unknown>)["embedded"] = immutableEmptyArray;

// A value a codec read into `i` itself, one slot of a record it hands the core
// (`B_record`). Hung off `owner` rather than chained through `prev`, so each
// slot's merge emits only its own code; `location` is where the value lands in
// the output, which is what a failure in it names.
// Canonical Val field order (see B_operationArg).
export const B_slot = (owner: Val, i: string, s: Internal, e: Internal, location: Path): Val => ({
  b: U,
  p: owner,
  v: _var,
  i,
  s,
  io: U,
  e,
  prev: U,
  f: 0,
  d: U,
  fv: U,
  cp: "",
  fu: U,
  fs: U,
  hd: "",
  fz: U,
  vc: U,
  u: U,
  t: true,
  path: pathConcat(owner.path, location),
  g: owner.g,
  o: U,
});

// A nested union spreads into its parent only when it carries nothing of its
// own; otherwise it stays one opaque variant that matches by reference.
//
// "Nothing of its own" is a field count, not a list of interesting fields, so an
// unknown field reads as "carries something" and keeps the union whole - the
// conservative direction. The 6 are exactly what `unionFactory` sets: `type` and
// `seq` from `baseSchema`, then `anyOf`, `decoder`, `encoder`, `has`. Changing
// `unionFactory`'s field set without changing this count stops every union from
// flattening, which the nested-union goldens catch. Nothing may write an
// enumerable field onto a live schema - which is why a compiled operation's
// `isAsync`/`hasTransform` live on its cache node instead of on its target.
//
// The count cannot be replaced by a marker `unionFactory` stamps. This asks
// whether a union carries anything of its OWN, which has to stay true of a
// copy: a reversed union is `copySchema`d node by node and still carries
// exactly these 6, so it is transparent and must remain so. A marker answers
// provenance instead - and a non-enumerable one (the only kind that would not
// itself change the count) is dropped by `copySchema`, which would make every
// reversed union opaque.
//
// `converts` asks instead whether a conversion target matches member to member,
// which nothing in `B_unionDescribing` changes. Flattening keeps such a union
// whole all the same, as its members alone would lose what it carries.
export const B_unionIsTransparent = (schema: Internal, converts?: boolean, refined?: boolean): boolean => {
  if (schema.type !== anyOfTag) return false;
  let fields = 0;
  for (const key in schema) if (!converts || !(key in B_unionDescribing || (refined && (key === "refiner" || key === "inputRefiner")))) fields++;
  // Built as a union (s.fieldOr's own has none), so what it carries past its
  // members is a reshape or a link over them.
  return fields === 6 && (!converts || schema.encoder !== U);
};

const B_unionDescribing = { default: 1, name: 1, title: 1, description: 1, deprecated: 1, examples: 1, protobufField: 1, protobufTypeName: 1, borshType: 1, parser: 1, to: 1 };

// A union kept nested in another only for what describes it (`S.meta`), or
// with `refined` for a refinement too, as the members it holds. Not one
// carrying a default: no union built apart from it spells that, and read
// flat, `S.union([S.optional(S.string, "e"), S.boolean])` met a string source
// as ambiguous.
export const B_unionHeld = (member: Internal, refined?: boolean): Internal[] =>
  member.to === U && member.parser === U && !("default" in member) && B_unionIsTransparent(member, true, refined)
    ? member.anyOf!.flatMap((held) => B_unionHeld(held, refined))
    : [member];

// Spelled apart for `flatMap`, which would hand the index over as `refined`.
export const B_unionDescribed = (member: Internal): Internal[] => B_unionHeld(member);
