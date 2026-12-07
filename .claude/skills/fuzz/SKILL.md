---
name: fuzz
description: Which Sury fuzzer to run for what you changed, what each checks, and its flags. Use after touching unions, equality/compare, defaults, containers, reverse, formData, S.to links, protobuf or string formats, or when a fuzzer fails in CI.
---

# Fuzzers

Run from `packages/sury` (`protobuf:fuzz` from the root). These are CI's exact
invocations, so a red CI run reproduces with the same command. A finding is a
bug until shown otherwise; triage it by CLAUDE.md's Fuzzers rules. A gate that reports a stale entry may
mean the bug is fixed or that the grammar stopped drawing its shape: run the
entry's spec, and only when it no longer reproduces delete the entry and
correct its `FIXME: known bug` example.

| you touched | run | checks |
|---|---|---|
| union dispatch, failure exits | `pnpm fuzz:union --seed=1` | the compiler against a sequential try of each member, and every answering outcome (`isInput`, `parseAsResult`, `~standard.validate`, the promise ones) against the same compile's `parseOrThrow`; fails only on `acceptance`/`exception-kind`/`outcome` diffs |
| equality, compare, defaults, containers, `reverse`, the Output type, a union member's own link meeting a text no value is written as, the ReScript `S.option` family, `S.meta` or `S.refine` on a union held in another, what a container writes into `S.jsonString` | `pnpm fuzz:schema` | **eq**: equivalence laws, `compare` antisymmetry and agreement with `isEqual`; **codec**: decode passes `isOutput`, encode passes `isInput`, round trips, encode = decode of reverse; **modes**: parse and encode answer alike through `OrThrow`, `AsResult` and the promise outcomes, over the schema and the options built around it; **option**: `$option`, `$nullAsOption`, `$nullableAsOption` around the schema and around a coder from it to an optional read the empty value as None and the rest as Some; **meta**: a union linked from, into or under a field answers as the copy holding it under `S.meta`; **refined**: a union held in another under `S.refine` answers as its members held flat, each refined, and its refinement reads only values of the union's Output type, no more often than flat, and decodes a value parse takes to what it parses to; **jsonText**: a container of the schema beside a member that writes text it vouches for (a format, a date or URL to string, a trimmed format), in a union with or without `S.string`, under `S.optional`, `S.nullable`, `S.meta`, a callback or a value default, or `s.fieldOr`, writes a JSON string (`S.jsonString`, `S.jsonStringWithSpace`) `JSON.parse` takes on parse, decode, async decode and encode, that holds the value, and fails only with a Sury error; **alone**: a member linked into a text no value of it is written as, refused on its own, is refused too as the target of a JSON document, in a union a source union hands its members to, under a field of a union's object arm, and held in a union with or without its own link |
| `S.formData` | `pnpm fuzz:formdata` | every wrapper × leaf works both ways or neither, encode doesn't mutate, round trip, any client entry list is rejected or valid |
| `S.to` links, pack/unpack, `S.env` | `pnpm fuzz:content` | every source × target × slot compiles both ways or neither, reverse mirrors, round trip, an ambiguous link refuses, the unset var linked into `S.env` reads as the bare env reads it; any crash is a finding |
| the protobuf codec | `pnpm protobuf:fuzz` | generated message graphs and mutated bytes against protobufjs and protobuf-es; one leaf or map key corrupted, and the encode error's path must walk from the value to it |
| the Borsh codec, `S.borshType` | `pnpm borsh:fuzz --seed=1`, then `pnpm borsh:oracle --seed=1` | generated shapes against borsh-js: same bytes both ways, round trips, mutated bytes refused alike, a value of another shape refused or written as a checked parse writes it; the oracle reads the same bytes with borsh-rs (needs cargo) |
| a format's regex or `escapeFree` | `pnpm fuzz:escfree` | a flagged format never needs JSON escaping |

Unsure: run all seven, a few minutes in total.

Widening a search: `fuzz:union --seed=N` (`--ref=<commit>` adds a changelog,
not a gate); `fuzz:schema --only=eq,codec --seed=N --seeds=N --cases=N` (prefer
more seeds over more cases). Narrowed runs report unlisted findings but not
stale entries. formdata and content are exhaustive and keep their known cases in catalogs in
`formDataFuzz.ts` and `contentFuzz.ts`; a catalogued bug (not a limitation)
carries a `FIXME` in both the catalog and its spec.
