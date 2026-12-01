# B9 investigation probes (not production)

These probes reproduce financial defects, inspect source values and Firebird
parameter mappings, and evaluate frozen-copy comparison prototypes. No production
package links these units. Run from the repository root:

```powershell
& tests/probes/b9/Run-Investigation.ps1
```

Prerequisites are the existing Delphi 12/MSBuild installation, Node (for exact
BigInt oracles and deterministic source generation), and the existing optional
Firebird 5 client/service. No new production dependency is introduced.

`Prepare-Prototype.cjs` verifies the current production filter against cf5ede9,
generates a renamed frozen evaluator under ignored `build/b9-generated`, and
applies only per-condition operand preparation, comparison prototypes and probe
counters. Existing cache/watchers, compilation, controls, failure containment and
predicate composition remain in the clone. `B9.FastMath` is test-only. Neither
prototype caches record values nor removes original decimal source validation.

The same script generates independent BigInt rational comparison vectors. The
Delphi probe tests integral and scaled/fallback paths against them, including
signs, fractions and Int64 capacity boundaries. `B9.SourceProbe` checks malformed
native TBcd rejection and recovery in each clone mode.

`Run-Investigation.ps1` builds/runs probes in all four configurations, reruns the
unchanged Release regression suite on both platforms, profiles individual scan
stages, then runs 640 paired performance cases (two actual containers, four sizes,
eight cases, five evaluators, diagnostics off/on). Five samples follow two
warmups. p95 is intentionally unavailable. `-SkipPerformance` is for iteration.

Outputs: `benchmarks/results/b9`; logs/DCUs/executables: isolated `build` folders.
Use standalone probe modes `all`, `evidence`, `server`, `fastmath`, `sources`,
`profile`, or `performance` when investigating one area. Run modes manually from
the repo root so the generated oracle path resolves.

Known wrong production results and unsuccessful binding candidates are evidence,
not assertions that a broken implementation is correct. `unexpectedFailures`
counts failed independent checks/prototype results. A zero count does not close
the defects recorded as `CONFIRMED WRONG RESULT` or `BINDING/PARITY FAILURE`.
Win64 Firebird is explicitly marked ENVIRONMENT SKIP if its client is absent.

The Firebird prototype operates on an isolated GUID-named temporary database.
Only controlled fixture literals appear in INSERT statements. Filter operands
are validated then bound. SQL CAST type declarations are test constants, never
untrusted numeric text. It does not replace production provider routing.
