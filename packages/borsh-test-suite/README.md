# borsh-test-suite

Holds `S.borsh` to the Borsh implementations it must agree with.

```bash
pnpm borsh:compliance          # byte vectors from other suites (vectors.ts)
pnpm borsh:fuzz --seed=N       # generated schemas against borsh-js and themselves
pnpm borsh:oracle --seed=N     # the same, as Rust types, against borsh-rs (needs cargo)
pnpm borsh:zorsh               # zorsh's vectors read by borsh-rs itself (needs cargo)
pnpm borsh:bench               # a NEAR transaction against borsh-js
```

- `vectors.ts` transcribes the vectors of zorsh's borsh-rs oracle, borsh-rs's
  deserialization errors, borsh-js and borsh-construct-py, each under its
  source and license. `unexpressed` lists what they test that no Sury schema
  spells.
- `fuzz.ts` round-trips generated values, checks that every byte string one
  edit away either fails with an `S.Error` or encodes back to itself, and
  compares bytes with borsh-js where it follows the spec.
- `zorsh.ts` reads every zorsh byte vector with borsh-rs as the Rust type
  zorsh's registry declares for it, so the transcription is held to the
  reference and not only to `S.borsh`.
- `oracle.ts` writes each generated schema as a Rust type deriving borsh 1.8.1
  with `de_strict_order`, and feeds both the same bytes: they must accept and
  refuse alike, and write an accepted input back unchanged.
