// Guards the shape of the published package. `pnpm build` assembles ./artifacts
// and publishing happens from there, so the directory listing below is the
// deliverable - anything that appears in it without appearing here is something
// a consumer would download by accident.

import { execFileSync } from "node:child_process";
import { existsSync, mkdirSync, mkdtempSync, readdirSync, readFileSync, statSync, symlinkSync, writeFileSync } from "node:fs";
import { createRequire } from "node:module";
import { tmpdir } from "node:os";
import path from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";
import { describe, expect, test } from "vitest";

const artifactsPath = fileURLToPath(new URL("../artifacts", import.meta.url));

const FILES = [
  "LICENSE",
  "README.md",
  "bin/protoc-gen-sury/index.mjs",
  "docs/js-borsh.md",
  "docs/js-protobuf.md",
  "docs/js-usage.md",
  "docs/rescript-borsh.md",
  "docs/rescript-protobuf.md",
  "docs/rescript-usage.md",
  "index.d.mts",
  "index.d.ts",
  "index.js",
  "index.mjs",
  "jsr.json",
  "package.json",
  "protobuf/wkt/index.js",
  "protobuf/wkt/index.mjs",
  "rescript.json",
  "src/JSONSchema.res",
  "src/JSONSchema.res.mjs",
  "src/OpenAPI.res",
  "src/OpenAPI.res.mjs",
  "src/S.gen.d.ts",
  "src/S.res",
  "src/S.res.js",
  "src/S.res.mjs",
  "src/StandardSchema.res",
  "src/StandardSchema.res.mjs",
  "src/protobuf/wkt/google/protobuf/any_pb.d.ts",
  "src/protobuf/wkt/google/protobuf/api_pb.d.ts",
  "src/protobuf/wkt/google/protobuf/duration_pb.d.ts",
  "src/protobuf/wkt/google/protobuf/empty_pb.d.ts",
  "src/protobuf/wkt/google/protobuf/field_mask_pb.d.ts",
  "src/protobuf/wkt/google/protobuf/source_context_pb.d.ts",
  "src/protobuf/wkt/google/protobuf/struct_pb.d.ts",
  "src/protobuf/wkt/google/protobuf/timestamp_pb.d.ts",
  "src/protobuf/wkt/google/protobuf/type_pb.d.ts",
  "src/protobuf/wkt/google/protobuf/wrappers_pb.d.ts",
  "src/protobuf/wkt/index.d.ts",
  "src/types/json.d.ts",
  "src/types/jsonschema.d.ts",
  "src/types/standard.d.ts",
];

// jsr.json configures the JSR publish; it isn't part of the npm tarball.
const PUBLISHED_FILES = FILES.filter((f) => f !== "jsr.json");

const walk = (dir: string, prefix = ""): string[] =>
  readdirSync(dir, { withFileTypes: true }).flatMap((entry) =>
    entry.isDirectory()
      ? walk(path.join(dir, entry.name), `${prefix}${entry.name}/`)
      : [`${prefix}${entry.name}`]
  );

const read = (file: string): string => readFileSync(path.join(artifactsPath, file), "utf8");

const readJson = (file: string): any => JSON.parse(read(file));

// `](x)` is a link in prose and an arrow function in a code sample, so the
// samples have to go before anything below matches. Fences are tracked line by
// line rather than by a lazy `^```[\s\S]*?^``` `: an unclosed fence has to
// swallow the rest of the file, where the regex would silently give up and
// hand the whole code block back as prose.
const prose = (markdown: string): string => {
  const lines: string[] = [];
  let fence: string | null = null;
  for (const line of markdown.split("\n")) {
    const marker = /^\s*(`{3,}|~{3,})/.exec(line)?.[1];
    if (fence === null) {
      if (marker) fence = marker;
      else lines.push(line.replace(/`[^`\n]*`/g, ""));
    } else if (marker && marker[0] === fence[0] && marker.length >= fence.length) {
      fence = null;
    }
  }
  return lines.join("\n");
};

// A relative link target: `](…)`, minus anchors, and minus anything carrying a
// URL scheme (`https:`, `mailto:`) or a title after the path.
const RELATIVE_LINK = /]\((?!\w+:)([^)#\s]+)[^)]*\)/g;

// `pnpm test` packs first, so artifacts/ is there for the normal run. The skip
// covers a bare `vitest run` - but in CI a missing artifacts/ means the build
// step was dropped or reordered, and a silent skip there would retire this
// whole guard without anyone noticing.
if (process.env.CI && !existsSync(artifactsPath)) {
  throw new Error("artifacts/ is missing in CI - run `pnpm build` before the tests");
}
const describeArtifact = existsSync(artifactsPath) ? describe : describe.skip;

// Loaded per test, not at collection: a half-built artifacts/ (interrupted
// pack, stale directory) should fail the test that needs the entry, not throw
// during collection and take the whole file with it.
const requireCjsEntry = (): any =>
  createRequire(import.meta.url)(path.join(artifactsPath, "index.js"));

// The "." export nests a types/default pair per condition; every string leaf
// is a file the tarball must carry.
const exportTargets = (entry: unknown): string[] =>
  typeof entry === "string" ? [entry] : Object.values(entry as object).flatMap(exportTargets);

const DECLARATION =
  /^export\s+(?:declare\s+)?(?:abstract\s+)?(?:type|interface|class|const|let|var|function|namespace|enum)\s+([A-Za-z_$][\w$]*)/gm;
const REEXPORT = /^export\s+\*\s+from\s+["'](\.[^"']+)["']/gm;

// Every type name the entry publishes, following `export * from` - a name is no
// less public for being declared in a module the entry only re-exports, and
// scanning index.d.ts alone would quietly stop checking every type that moves
// out of it. Paths are the TS convention of importing a `.js` that resolves to
// the `.d.ts` beside it.
const declaredTypeNames = (entry: string): string[] => {
  const names: string[] = [];
  const queue = [entry];
  const seen = new Set<string>();
  while (queue.length) {
    const file = queue.shift()!;
    if (seen.has(file)) continue;
    seen.add(file);
    const source = read(file);
    for (const [, name] of source.matchAll(DECLARATION)) names.push(name!);
    for (const [, target] of source.matchAll(REEXPORT)) {
      queue.push(path.join(path.dirname(file), target!.replace(/\.js$/, ".d.ts")));
    }
  }
  return names;
};

describeArtifact("artifact", () => {
  test("contains exactly the files it ships", () => {
    // The walk is compared sorted, so a FILES entry out of order would read as
    // a phantom diff.
    expect(FILES).toEqual([...FILES].sort());
    expect(walk(artifactsPath).sort()).toEqual(FILES);
  });

  test("npm packs exactly those files", () => {
    const output = execFileSync("npm", ["pack", "--dry-run", "--json"], {
      cwd: artifactsPath,
      encoding: "utf8",
      stdio: ["ignore", "pipe", "ignore"],
    });
    const packed = JSON.parse(output)[0].files.map((f: { path: string }) => f.path);
    expect(packed.sort()).toEqual(PUBLISHED_FILES);
  });

  // A bare `Blob`/`File` in index.d.ts once made the whole package fail to
  // typecheck for a consumer whose tsconfig has neither lib.dom nor
  // @types/node - including consumers who never touch those schemas. The
  // failure is a property of the consumer's compiler options, so no spec can
  // express it; this compiles a minimal consumer with the globals withheld.
  test("declarations compile without lib.dom or @types/node", () => {
    const tscBin = createRequire(import.meta.url).resolve("typescript/bin/tsc");
    // Outside artifacts/, whose exact contents another test asserts.
    const dir = mkdtempSync(path.join(tmpdir(), "sury-domless-"));
    writeFileSync(
      path.join(dir, "tsconfig.json"),
      JSON.stringify({
        compilerOptions: {
          lib: ["ES2022"],
          types: [],
          moduleResolution: "bundler",
          module: "esnext",
          target: "es2022",
          strict: true,
          noEmit: true,
          baseUrl: dir,
          paths: { sury: [path.join(artifactsPath, "index.d.ts")] },
        },
        files: ["consumer.ts"],
      })
    );
    writeFileSync(
      path.join(dir, "consumer.ts"),
      `import * as S from "sury";\nexport const s = S.string;\nexport const f = S.file.with(S.minSize, 3);\n`
    );
    expect(() =>
      execFileSync(process.execPath, [tscBin, "-p", dir], {
        encoding: "utf8",
        stdio: ["ignore", "pipe", "pipe"],
      })
    ).not.toThrow();
  });

  test("ships no TypeScript beyond the declarations", () => {
    const sources = walk(artifactsPath).filter((f) => f.endsWith(".ts") && !f.endsWith(".d.ts"));
    expect(sources).toEqual([]);
  });

  // A link that resolves against the repo root reads fine on GitHub and dangles
  // for everyone who opens the same file inside node_modules. Anything the
  // tarball doesn't carry has to be linked by absolute URL instead.
  test("every relative link in the shipped docs points at a shipped file", () => {
    const dangling: string[] = [];
    for (const file of PUBLISHED_FILES.filter((f) => f.endsWith(".md"))) {
      for (const [, target] of prose(read(file)).matchAll(RELATIVE_LINK)) {
        const resolved = path.resolve(path.dirname(path.join(artifactsPath, file)), target!);
        // A directory "resolves" too, but no doc means to link one - npm and
        // GitHub render nothing useful for it.
        if (!existsSync(resolved) || !statSync(resolved).isFile()) {
          dangling.push(`${file} -> ${target}`);
        }
      }
    }
    expect(dangling).toEqual([]);
  });

  // These stay in the repo for contributors. A public doc linking one sends a
  // reader somewhere they were never meant to end up, and an absolute URL to it
  // slips past the relative-link check above.
  test("the shipped docs don't link internal repo docs", () => {
    const internal = ["IDEAS.md", "CLAUDE.md", "CODEC_SPEC.md"];
    for (const file of PUBLISHED_FILES.filter((f) => f.endsWith(".md"))) {
      for (const doc of internal) {
        expect(read(file), `${file} links ${doc}`).not.toContain(doc);
      }
    }
  });

  // Removed API lives on in prose long after the code is gone. Unlike the link
  // checks these scan the raw markdown, code fences included: the samples are
  // exactly where stale API names live.
  test("the JS docs name only API that exists", () => {
    const api = new Set(Object.keys(requireCjsEntry()));
    for (const name of declaredTypeNames("index.d.ts")) {
      api.add(name);
    }
    const unknown = new Set<string>();
    for (const file of ["README.md", "docs/js-usage.md", "docs/js-protobuf.md", "docs/js-borsh.md"]) {
      // The README's "Coming next:" sentence names API that doesn't exist yet
      // on purpose; nothing else in the docs may.
      const text = read(file).replace(/Coming next:[^\n]*/, "");
      for (const [, name] of text.matchAll(/\bS\.([A-Za-z_][A-Za-z0-9_]*)/g)) {
        if (!api.has(name!)) unknown.add(`${file} -> S.${name}`);
      }
    }
    expect([...unknown]).toEqual([]);
  });

  // The same, for the ReScript reference - its `S.` names are a different
  // module, so they are read off the binding file rather than the JS entry.
  // A JS-only operation named in that doc goes unprefixed for the same reason.
  test("the ReScript docs name only API that exists", () => {
    const source = read("src/S.res");
    const api = new Set<string>();
    const add = (re: RegExp): void => {
      for (const [, name] of source.matchAll(re)) api.add(name!);
    };
    add(/\bexternal\s+(\w+)\s*:/g);
    add(/^\s*(?:%%private\(\s*)?let\s+(?:rec\s+)?(\w+)/gm);
    add(/^\s*module\s+(\w+)/gm);
    add(/^\s*(?:type|and)\s+(?:rec\s+)?(\w+)/gm);
    // `type exn += private Exn(error)`: a constructor, and the one name the doc
    // reaches through `S.` that no declaration form above spells.
    add(/^\s*type\s+\w+\s*\+=\s*(?:private\s+)?(\w+)/gm);
    // Variant constructors (`| @as("sint32") Sint32`), which a doc reaches
    // through `S.` exactly like a value - `S.protobufField(~type_=S.Sint32)`.
    add(/^\s*\|\s*(?:@as\([^)]*\)\s*)?([A-Z]\w*)/gm);
    // The single-constructor form, which has no leading bar
    // (`@unboxed type jsonString = JsonString(string)`).
    add(/^\s*(?:type|and)\s+\w+\s*=\s*([A-Z]\w*)\(/gm);

    const unknown = new Set<string>();
    for (const file of ["docs/rescript-usage.md", "docs/rescript-protobuf.md", "docs/rescript-borsh.md"]) {
      for (const [, name] of read(file).matchAll(/\bS\.([A-Za-z_][A-Za-z0-9_]*)/g)) {
        if (!api.has(name!)) unknown.add(`${file} -> S.${name}`);
      }
    }
    expect([...unknown]).toEqual([]);
  });

  test("every exports target resolves to a shipped file", () => {
    const pkg = readJson("package.json");
    const targets = [...exportTargets(pkg.exports["."]), pkg.exports["./S.gen.js"].types];
    for (const target of [...targets, pkg.main, pkg.module, pkg.types]) {
      expect(existsSync(path.join(artifactsPath, target)), target).toBe(true);
    }
  });

  test("is publishable and carries no dev configuration", () => {
    const pkg = readJson("package.json");
    expect(pkg.private).toBe(false);
    // ReScript applications don't work with type: module set on packages
    expect(pkg.type).toBe("commonjs");
    expect(pkg.scripts).toBeUndefined();
    expect(pkg.devDependencies).toBeUndefined();
    // TypeScript only honors "types" when it comes first in its condition, and
    // each entry format needs declarations of its own flavor - the package is
    // commonjs, so index.d.ts typing the ESM entry would misreport its format.
    expect(pkg.exports["."]).toEqual({
      import: { types: "./index.d.mts", default: "./index.mjs" },
      require: { types: "./index.d.ts", default: "./index.js" },
    });
  });

  test("JSR publishes the same entry as npm", () => {
    expect(readJson("jsr.json").exports).toBe(readJson("package.json").module);
  });

  // artifacts/ is gitignored, so JSR's default is to publish nothing and the
  // exclude list is all `!` re-includes. package.json rides along (`!package.json`),
  // so every file its fields point at has to ride along too - npm's file list
  // (pinned above) says nothing about JSR's.
  test("JSR includes every file package.json points at", () => {
    const included = readJson("jsr.json")
      .exclude.filter((e: string) => e.startsWith("!"))
      .map((e: string) => e.slice(1));
    const pkg = readJson("package.json");
    const targets = [
      ...exportTargets(pkg.exports["."]),
      pkg.exports["./S.gen.js"].types,
      pkg.main,
      pkg.module,
      pkg.types,
    ];
    for (const target of targets) {
      const normalized = target.replace(/^\.\//, "");
      const covered = included.some(
        (inc: string) => normalized === inc || normalized.startsWith(`${inc}/`)
      );
      expect(covered, `${target} is not in jsr.json's include set`).toBe(true);
    }
  });

  // Two entry builds, but the schema cache and the Exn identity must not be
  // duplicated: the ReScript output resolves "sury" through the package's own
  // "." export rather than inlining a second copy of the implementation.
  test("ReScript output imports the runtime instead of inlining it", () => {
    expect(read("src/S.res.mjs")).toMatch(/from\s*["']sury["']/);
    expect(read("src/S.res.js")).toMatch(/require\(["']sury["']\)/);
    expect(read("src/S.res.mjs")).not.toContain("Generated from src/entry.ts");
  });

  // The artifact imports itself as "sury", which Node resolves by the
  // package's own name, so each format loads the entry beside it.
  test("both formats of sury/protobuf/wkt decode through the entry beside them", async () => {
    const bytes = new Uint8Array([8, 1, 16, 2]);
    const cjs = createRequire(import.meta.url)(path.join(artifactsPath, "protobuf/wkt/index.js"));
    const esm = await import(pathToFileURL(path.join(artifactsPath, "protobuf/wkt/index.mjs")).href);
    const esmEntry = await import(pathToFileURL(path.join(artifactsPath, "index.mjs")).href);
    for (const [entry, wkt] of [[requireCjsEntry(), cjs], [esmEntry, esm]]) {
      expect(entry.decodeOrThrow(entry.protobuf, wkt.TimestampSchema)(bytes)).toEqual({ seconds: 1n, nanos: 2 });
    }
  });

  // A cold tsc on a loaded machine outlasts vitest's 5s default, as in declarations_test.ts.
  test("sury/protobuf/wkt type-checks from an ESM and a CommonJS consumer", { timeout: 60_000 }, () => {
    const tscBin = createRequire(import.meta.url).resolve("typescript/bin/tsc");
    const dir = mkdtempSync(path.join(tmpdir(), "sury-wkt-"));
    mkdirSync(path.join(dir, "node_modules"));
    symlinkSync(artifactsPath, path.join(dir, "node_modules/sury"), "dir");
    writeFileSync(
      path.join(dir, "tsconfig.json"),
      JSON.stringify({
        compilerOptions: { module: "nodenext", moduleResolution: "nodenext", target: "es2022", strict: true, noEmit: true, types: [] },
        files: ["esm.mts", "cjs.cts"],
      })
    );
    writeFileSync(
      path.join(dir, "esm.mts"),
      `import * as S from "sury";\nimport { TimestampSchema, type Timestamp } from "sury/protobuf/wkt";\nexport const t: Timestamp = S.decodeOrThrow(S.protobuf, TimestampSchema)(new Uint8Array());\n`
    );
    writeFileSync(
      path.join(dir, "cjs.cts"),
      `import S = require("sury");\nimport wkt = require("sury/protobuf/wkt");\nexport const t: wkt.Timestamp = S.decodeOrThrow(S.protobuf, wkt.TimestampSchema)(new Uint8Array());\n`
    );
    expect(() => execFileSync(process.execPath, [tscBin, "-p", dir], { encoding: "utf8", stdio: ["ignore", "pipe", "pipe"] })).not.toThrow();
  });

  // A CodeGeneratorRequest for `a.proto`, holding one empty message `M`.
  test("the protoc-gen-sury bin answers a request on stdin", () => {
    const text = (s: string) => [...new TextEncoder().encode(s)];
    const file = [0x0a, 7, ...text("a.proto"), 0x22, 3, 0x0a, 1, ...text("M"), 0x62, 6, ...text("proto3")];
    const request = new Uint8Array([0x0a, 7, ...text("a.proto"), 0x7a, file.length, ...file]);
    const response = execFileSync(process.execPath, [path.join(artifactsPath, "bin/protoc-gen-sury/index.mjs")], { input: request });
    const out = response.toString("utf8");
    expect(out).toContain(`// @generated by protoc-gen-sury v${readJson("package.json").version}`);
    expect(out).toContain("a_pb.ts");
    expect(out).toContain("export const MSchema");
  });

  test("both entries expose the public API", async () => {
    const esm = await import(pathToFileURL(path.join(artifactsPath, "index.mjs")).href);
    for (const entry of [requireCjsEntry(), esm]) {
      expect(entry.parseOrThrow(entry.schema({ xp: entry.number }), { xp: 1 })).toEqual({ xp: 1 });
      expect(typeof entry.object).toBe("function");
    }
  });
});
