// Generated schemas against borsh-rs 1.8.1 with `de_strict_order`, the
// reference implementation: each shape is also written as a Rust type, and the
// same bytes go to both. They must accept and refuse the same inputs, and
// write an accepted one back byte for byte: a value Sury encodes, and every
// edit of it `fuzz.ts` makes. Needs cargo; the crate builds under oracle/.

import { execFileSync, spawnSync } from "node:child_process";
import { mkdirSync, writeFileSync } from "node:fs";
import { fileURLToPath } from "node:url";
import * as S from "sury";
import { describe, type Field, random, type Shape, shape, sury, value } from "./model.ts";

const SHAPES = 150;
const VALUES = 8;
const crate = fileURLToPath(new URL("./oracle/", import.meta.url));

const hex = (bytes: Uint8Array): string => Buffer.from(bytes).toString("hex");
const fromHex = (text: string): Uint8Array => new Uint8Array(Buffer.from(text, "hex"));

const rust = (s: Shape, decls: string[], prefix: string): string => {
  const named = (fields: Field[], at: string) => fields.map(([name, field]) => `${name}: ${rust(field, decls, `${at}_${name}`)}`).join(", ");
  switch (s.t) {
    case "int":
      return s.w;
    case "float":
      return `f${s.w}`;
    case "bool":
      return "bool";
    case "string":
      return "String";
    case "bytes":
      return s.n === undefined ? "Vec<u8>" : `[u8; ${s.n}]`;
    case "unit":
      return "()";
    case "vec":
      return s.n === undefined ? `Vec<${rust(s.item, decls, `${prefix}I`)}>` : `[${rust(s.item, decls, `${prefix}I`)}; ${s.n}]`;
    case "tuple":
      return `(${s.items.map((item, idx) => rust(item, decls, `${prefix}T${idx}`)).join(", ")},)`;
    case "struct":
      decls.push(`#[derive(BorshSerialize, BorshDeserialize, Clone)] struct ${prefix} { ${named(s.fields, prefix)} }`);
      return prefix;
    case "option":
      return `Option<${rust(s.some, decls, `${prefix}O`)}>`;
    case "enum": {
      const variants = s.variants.map((variant, idx) => `${variant.name}${variant.fields ? ` { ${named(variant.fields, `${prefix}_${variant.name}`)} }` : ""}${s.tags ? ` = ${s.tags[idx]}` : ""}`);
      const attrs = s.tags ? "#[borsh(use_discriminant = true)] #[repr(u8)] " : "";
      decls.push(`#[derive(BorshSerialize, BorshDeserialize, Clone)] ${attrs}enum ${prefix} { ${variants.join(", ")} }`);
      return prefix;
    }
    case "map":
      return `BTreeMap<String, ${rust(s.value, decls, `${prefix}V`)}>`;
    case "rec":
      decls.push(`#[derive(BorshSerialize, BorshDeserialize, Clone)] struct ${prefix} { value: ${rust(s.value, decls, `${prefix}V`)}, next: Option<Box<${prefix}>> }`);
      return prefix;
  }
};

const program = (types: string[], decls: string[]): string => `#![allow(dead_code, non_camel_case_types)]
use borsh::{BorshDeserialize, BorshSerialize};
use std::collections::BTreeMap;
use std::io::BufRead;

${decls.join("\n")}

fn check<T: BorshDeserialize + BorshSerialize>(bytes: &[u8]) -> String {
    match borsh::from_slice::<T>(bytes) {
        Ok(value) => match borsh::to_vec(&value) {
            Ok(out) => format!("ok {}", out.iter().map(|b| format!("{b:02x}")).collect::<String>()),
            Err(_) => "err".to_string(),
        },
        Err(_) => "err".to_string(),
    }
}

fn main() {
    for line in std::io::stdin().lock().lines() {
        let line = line.unwrap();
        let (id, text) = line.split_once(' ').unwrap_or((&line, ""));
        let bytes: Vec<u8> = (0..text.len()).step_by(2).map(|i| u8::from_str_radix(&text[i..i + 2], 16).unwrap()).collect();
        let answer = match id.parse::<usize>().unwrap() {
${types.map((type, idx) => `            ${idx} => check::<${type}>(&bytes),`).join("\n")}
            _ => unreachable!(),
        };
        println!("{answer}");
    }
}
`;

const mutations = (r: ReturnType<typeof random>, bytes: Uint8Array): Uint8Array[] => {
  const out: Uint8Array[] = [bytes.slice(0, Math.max(0, bytes.length - 1)), new Uint8Array([...bytes, r.int(256)])];
  for (let i = 0; i < 6 && bytes.length; i++) {
    const copy = bytes.slice();
    const at = r.int(copy.length);
    copy[at] = r.pick([0, 1, 2, 255, 128, copy[at]! ^ (1 << r.int(8))]);
    out.push(copy);
  }
  return out;
};

// A number schema holds a u64 or i64 only up to 2^53, a limit of the schema
// rather than the format: Rust reads past it, Sury refuses.
const beyondNumber = (error: unknown): boolean => error instanceof S.Error && error.message.includes("safe integer");

export const oracle = async (seed: number): Promise<number> => {
  const r = random(seed);
  const shapes: Shape[] = [];
  const types: string[] = [];
  const decls: string[] = [];
  const ops: { encode: (value: unknown) => Uint8Array; decode: (bytes: Uint8Array) => unknown }[] = [];
  while (shapes.length < SHAPES) {
    let s = shape(r);
    if (s.t === "bytes" || (s.t === "option" && s.some.t === "bytes")) s = { t: "tuple", items: [s] };
    const schema = sury(s);
    ops.push({ encode: S.encodeOrThrow(schema, S.borsh) as (value: unknown) => Uint8Array, decode: S.decodeOrThrow(S.borsh, schema) });
    types.push(rust(s, decls, `T${shapes.length}`));
    shapes.push(s);
  }
  mkdirSync(`${crate}src`, { recursive: true });
  writeFileSync(`${crate}src/main.rs`, program(types, decls));
  execFileSync("cargo", ["build", "--release", "--quiet"], { cwd: crate, stdio: "inherit" });

  const inputs: { id: number; bytes: Uint8Array; valid: boolean }[] = [];
  shapes.forEach((s, id) => {
    for (let k = 0; k < VALUES; k++) {
      const bytes = ops[id]!.encode(value(r, s));
      inputs.push({ id, bytes, valid: true });
      for (const mutated of mutations(r, bytes)) inputs.push({ id, bytes: mutated, valid: false });
    }
  });
  const run = spawnSync(`${crate}target/release/borsh-oracle`, { input: inputs.map(({ id, bytes }) => `${id} ${hex(bytes)}`).join("\n") + "\n", maxBuffer: 1 << 28 });
  const answers = run.stdout.toString().trim().split("\n");
  if (answers.length !== inputs.length) {
    console.log(`borsh-rs answered ${answers.length} of ${inputs.length} inputs: ${run.stderr}`);
    return 1;
  }

  const failures: string[] = [];
  let agreed = 0;
  let refused = 0;
  inputs.forEach(({ id, bytes, valid }, idx) => {
    const theirs = answers[idx]!;
    const name = `${describe(shapes[id]!)} on ${hex(bytes) || "(empty)"}`;
    let ours: string;
    try {
      ours = `ok ${hex(ops[id]!.encode(ops[id]!.decode(bytes)))}`;
    } catch (error) {
      if (!(error instanceof S.Error)) {
        failures.push(`${name}: Sury threw ${String(error)}`);
        return;
      }
      if (beyondNumber(error)) return;
      ours = "err";
    }
    if (valid && theirs !== `ok ${hex(bytes)}`) failures.push(`${name}: borsh-rs answers ${theirs} to bytes Sury wrote`);
    else if (ours !== theirs) failures.push(`${name}: Sury answers ${ours}, borsh-rs ${theirs}`);
    else {
      agreed++;
      if (ours === "err") refused++;
    }
  });
  console.log(`seed ${seed}: ${SHAPES} Rust types, ${inputs.length} inputs, ${agreed} agreed (${refused} refused by both)`);
  for (const failure of failures.slice(0, 30)) console.log(`  ✗ ${failure}`);
  console.log(failures.length ? `${failures.length} disagreed` : "all agreed");
  return failures.length ? 1 : 0;
};
