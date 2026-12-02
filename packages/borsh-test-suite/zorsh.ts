// The zorsh vectors in vectors.ts, read by borsh-rs itself rather than by
// S.borsh, each as the Rust type zorsh's registry
// (rust/borsh-oracle/src/registry.rs) declares for it: a golden must read and
// write back unchanged, a rejection must fail to read. That holds the
// transcribed bytes to the reference; that they are the value written beside
// them, compliance checks through S.borsh. Values refused at encode are a
// Sury-side check with no bytes, and are left out.

import { execFileSync, spawnSync } from "node:child_process";
import { mkdirSync, writeFileSync } from "node:fs";
import { fileURLToPath } from "node:url";
import vectors from "./vectors.ts";

const crate = fileURLToPath(new URL("./oracle/", import.meta.url));

// zorsh's registry types.
const decls = `
#[derive(BorshSerialize, BorshDeserialize)] struct Transfer { receiver: String, amount: u128 }
#[derive(BorshSerialize, BorshDeserialize)] struct StorageDeposit { token_id: String, account_id: String, storage_deposit_amount: Option<u128> }
#[derive(BorshSerialize, BorshDeserialize)] #[borsh(use_discriminant = true)] #[repr(u8)] enum ExplicitEnum { Idle = 3, Count(u16) = 17, Named { label: String, enabled: bool } = 250 }
#[derive(BorshSerialize, BorshDeserialize)] enum Status { Pending, Active, Done }
#[derive(BorshSerialize, BorshDeserialize)] #[borsh(use_discriminant = true)] #[repr(u8)] enum SparseStatus { Pending = 1, Done = 5 }
#[derive(BorshSerialize, BorshDeserialize)] enum Only { Only }
#[derive(BorshSerialize, BorshDeserialize)] enum Shape { Empty, Square(u32), Rect { width: u16, height: u16 } }
#[derive(BorshSerialize, BorshDeserialize)] struct Empty {}
`;

// A vector's Rust type, by its name; first match wins.
const types: [RegExp, string][] = [
  [/^Result<\(\), Vec<\(\)>>/, "core::result::Result<(), Vec<()>>"],
  [/^Result<u16, String>/, "core::result::Result<u16, String>"],
  [/^Result<Option<u8>, \(\)>/, "core::result::Result<Option<u8>, ()>"],
  [/^Option<Option<u8>>/, "Option<Option<u8>>"],
  [/^Option<\(\)> trailing/, "Option<()>"],
  [/^Option<\(\)>/, "Option<()>"],
  [/^Option/, "Option<u128>"],
  [/^Vec<Option<\(\)>>/, "Vec<Option<()>>"],
  [/^Vec<Only>/, "Vec<Only>"],
  [/^Vec<\(\)>/, "Vec<()>"],
  [/^Vec<struct \{\}>/, "Vec<Empty>"],
  [/^Vec<\[u8; 0\]>/, "Vec<[u8; 0]>"],
  [/^Vec<\[u16; 2\]>/, "Vec<[u16; 2]>"],
  [/^Vec<u16>/, "Vec<u16>"],
  [/^\[\[u8; 2\]; 2\]/, "[[u8; 2]; 2]"],
  [/^\[u16; 3\]/, "[u16; 3]"],
  [/^\[u8; 32\]/, "[u8; 32]"],
  [/^\[u8; 0\]/, "[u8; 0]"],
  [/^\[\(\); 0\]/, "[(); 0]"],
  [/^\[\(\); 1\]/, "[(); 1]"],
  [/^\(u8, u128\)/, "(u8, u128)"],
  [/^\(\(\),\)/, "((),)"],
  [/^\(\)/, "()"],
  [/^struct \{\}/, "Empty"],
  [/^BTreeSet<String>/, "std::collections::BTreeSet<String>"],
  [/^BTreeSet<i16>/, "std::collections::BTreeSet<i16>"],
  [/^BTreeSet<bool>/, "std::collections::BTreeSet<bool>"],
  [/^BTreeSet<i128>/, "std::collections::BTreeSet<i128>"],
  [/^BTreeSet<u128>/, "std::collections::BTreeSet<u128>"],
  [/^BTreeMap<u16, String>/, "std::collections::BTreeMap<u16, String>"],
  [/^HashMap/, "std::collections::BTreeMap<String, String>"],
  [/^(StorageDeposit|ExplicitEnum|SparseStatus|Status|Only|Shape|Transfer)\b/, "$1"],
  [/^(bytes)\b/, "Vec<u8>"],
  [/^(string|String)\b/, "String"],
  [/^bool\b/, "bool"],
  [/^([ui](?:8|16|32|64|128))\b/, "$1"],
  [/^(f32|f64)\b/, "$1"],
];

const rustTypeOf = (name: string): string | undefined => {
  for (const [pattern, type] of types) if (pattern.test(name)) return name.replace(new RegExp(`${pattern.source}.*$`), type);
  return undefined;
};

// A refused schema is one whose collection Rust refuses to read a length of,
// shown by its empty collection. Vec<Vec<()>> Rust reads when empty, which
// vectors.ts lists as unexpressed.
const refusedBytes = "00000000";

export const zorsh = (): number => {
  const cases: { name: string; type: string; hex: string; golden: boolean }[] = [];
  const unmapped: string[] = [];
  for (const vector of vectors) {
    if (vector.source !== "zorsh" || "encodeRejects" in vector) continue;
    if ("refused" in vector && vector.name === "Vec<Vec<()>>") continue;
    const type = rustTypeOf(vector.name);
    if (type === undefined) {
      unmapped.push(vector.name);
      continue;
    }
    if ("hex" in vector) cases.push({ name: vector.name, type, hex: vector.hex, golden: true });
    else if ("decodeRejects" in vector) cases.push({ name: vector.name, type, hex: vector.decodeRejects, golden: false });
    else cases.push({ name: vector.name, type, hex: refusedBytes, golden: false });
  }
  const typesUsed = [...new Set(cases.map((c) => c.type))];
  const program = `#![allow(dead_code)]
use borsh::{BorshDeserialize, BorshSerialize};
use std::io::BufRead;
${decls}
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
${typesUsed.map((type, idx) => `            ${idx} => check::<${type}>(&bytes),`).join("\n")}
            _ => unreachable!(),
        };
        println!("{answer}");
    }
}
`;
  mkdirSync(`${crate}src`, { recursive: true });
  writeFileSync(`${crate}src/main.rs`, program);
  execFileSync("cargo", ["build", "--release", "--quiet"], { cwd: crate, stdio: "inherit" });
  const input = cases.map((c) => `${typesUsed.indexOf(c.type)} ${c.hex}`).join("\n") + "\n";
  const answers = spawnSync(`${crate}target/release/borsh-oracle`, { input }).stdout.toString().trim().split("\n");
  const failures: string[] = [];
  cases.forEach((c, idx) => {
    const answer = answers[idx];
    if (c.golden ? answer !== `ok ${c.hex}` : answer !== "err") failures.push(`${c.name} as ${c.type} on ${c.hex || "(empty)"}: borsh-rs answers ${answer}`);
  });
  console.log(`${cases.length} zorsh vectors read by borsh-rs as ${typesUsed.length} Rust types`);
  for (const name of unmapped) console.log(`  ? no Rust type for ${name}`);
  for (const failure of failures) console.log(`  ✗ ${failure}`);
  console.log(failures.length || unmapped.length ? `${failures.length + unmapped.length} failed` : "all agreed");
  return failures.length || unmapped.length ? 1 : 0;
};
