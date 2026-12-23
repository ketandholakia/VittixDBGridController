# Checkpoint B evidence — 2026-12-01

Status: **CONDITIONAL PASS**, B1–B6 verified; stop at B7. The
[checkpoint audit](../../../docs/audits/PHASE_3_CHECKPOINT_B.md) supplies the full
scope, limitations, tables and owner decisions. Production aggregation is unchanged.

## Files and provenance

- `filter-before/after-<kind>-<rows>-n5-on.json`: final paired 1K/10K/50K/100K
  scaling, two actual dataset kinds, 18 cases per file.
- `filter-before/after-<kind>-100000-n20-on.json`: separate 20-sample p95 runs.
- `filter-before/after-<kind>-100000-n5-off.json`: separate diagnostics-off runs.
- `comparison.json`: 216 paired case observations, microseconds, configuration
  checks and median reductions. Positive percentages mean faster; samples are
  never pooled. Raw before/after include all min/median/max/p95 and counters.
- `preservation-*.json`: B1/after aggregation, sorting, export and memory. The
  after executable reports `9a0f3b3626bb`, before the final field-binding/reset
  refinements. Aggregation/sort/export implementations are unchanged; these are
  preservation observations, not final filter measurements or new speedup claims.
- `prototype-<platform>-<config>.json`: final standalone arithmetic, known-defect
  observations and actual/explicitly skipped Firebird mappings, all four builds.
- `verification.json`: source SHA256/provenance, unchanged source assertion,
  actual suite/build coverage, compiler warnings, integration limitations and final
  golden export verification. Generated executables and local logs are not committed.

The reference algorithm is accepted A commit
`6cdb18a6c27118f6877aa317dffb887cd3ad9ebc`; the final measured filter source is
`3c850785b46a` (full SHA in verification.json). The detached reference worktree's
old runtime commit reader records `unknown`, because it cannot resolve a .git file.
The same corrected core harness is used in both versions. Removing only the four
new counter lines from the reference filter reproduces accepted A exactly after
line-ending normalization; the verification records this assertion and hashes.

The production filter originally compiled operands once already. Its redundant
DisplayText/AsString/folding work was removed only where unused. LargeInt/Currency/
BCD/FMTBCD still use the legacy arithmetic, counted as fallback plus numeric
formatting elision; the precision defects are not called exact fast paths.

## Reproduction

Use Delphi 12 Athens (compiler 36.0), i7-8700, Win32 Release, debugger detached,
seed12345, 40 columns, warmup2. Full command lines and host metadata are in each
JSON. The Windows version string is the executable API's report, not a claim that
the host is Windows 8. No production database is used.

Build `benchmarks/VittixDBGridBenchmarks.dproj` after calling the Delphi `rsvars.bat`:

```powershell
msbuild benchmarks/VittixDBGridBenchmarks.dproj /t:Build /p:Config=Release /p:Platform=Win32
foreach ($kind in @('clientdataset','fdmemtable')) {
  foreach ($rows in @(1000,10000,50000,100000)) {
    & build/Win32/Release/VittixDBGridBenchmarks.exe --scenario=filter "--dataset=$kind" "--rows=$rows" --cols=40 --iterations=5 --warmup=2 --seed=12345 --diag=on "--output=build/reproduce/$kind-$rows"
  }
  & build/Win32/Release/VittixDBGridBenchmarks.exe --scenario=filter "--dataset=$kind" --rows=100000 --cols=40 --iterations=20 --warmup=2 --seed=12345 --diag=on "--output=build/reproduce/$kind-p95"
  & build/Win32/Release/VittixDBGridBenchmarks.exe --scenario=filter "--dataset=$kind" --rows=100000 --cols=40 --iterations=5 --warmup=2 --seed=12345 --diag=off "--output=build/reproduce/$kind-off"
}
```

For the before executable, create a separate checkout at 6cdb18a, copy the current
`benchmarks/src/Vittix.Benchmarks.Scenarios.Core.pas` and appended
`source/Vittix.DBGrid.Diagnostics.pas` into it, then add only these measurement
calls to its original filter engine:

- `Inc(vdcFilterConditionCompiles)` at CompileCondition entry.
- `Inc(vdcFilterFallbackEvaluations)` at MatchCompiled entry.
- `Inc(vdcFilterDisplayReads)` at GetFieldDisplayText entry.
- `Inc(vdcFilterFullScans)` immediately before the ApplyFilter filtered toggle.

Each call is qualified as `TVittixDBGridDiagnostics.Inc`. Do not copy the optimized
filter engine. Strip those four complete added lines and compare to `git show
6cdb18a:source/Vittix.DBGrid.Filter.Engine.pas` to confirm provenance. Build and
run the same command matrix. Dataset selector/correctness fixes must be shared;
the old benchmark mislabeled ClientDataSet runs as TFDMemTable.

The preservation command lines use `--scenario=aggregation|sort --size=verylarge`,
`--scenario=export --size=large`, and `--scenario=memory --size=medium --cycles=10`,
all with samples5/warmup2/seed12345/diagnostics on. Export/memory use their own
ClientDataSet fixtures; a dataset selector does not establish FD coverage there.
Memory cases cap fixture sizes internally; trust params/count/notes, not inherited
iterations=0 metadata. The 27 MB sample is after export, not a continuous peak.

Build tests, three packages, benchmark and `tests/probes/ExactAggregationProbe.dproj`
for Win32/Win64 × Debug/Release. Run `VittixDBGridTests.exe --hidebanner
--consolemode:Quiet --xmlfile:<absolute path>` and the probe with a JSON output
path. Standalone probe outputs are under `build/<platform>/<config>/probes/`.
The probe restores rounding mode and creates/drops only an isolated GUID temp DB.
See [probe instructions](../../../tests/probes/README.md).

For golden export reproduction, set `VITTIX_EXPORT_CAPTURE` to an absolute output
directory, run export with rows101/cols30/warmup0/iterations1 on each executable,
clear the variable, then run `benchmarks/Verify-ExportCapture.ps1 -Reference <dir>
-Candidate <dir>`. Six text hashes and all six decompressed XLSX entries match on
the final candidate. ZIP timestamps are excluded.

## Interpretation

At 100K/20 samples, CDS numeric is 97.856→77.176 ms and AND 130.140→103.022 ms;
FD numeric is 86.192→64.580 ms and AND 134.343→101.643 ms. Numeric's historical
case is Rate/Currency. The 75/100 ms engineering targets are not all reached.
Integer/float/date have genuine typed dispatch; exact-numeric formatting elision
retains old arithmetic. Strings/OR/repeated strings show small mixed changes,
including a 6% CDS repeated-string slowdown in the 20-sample run. Live safety
validation adds work; desktop variance changes the sign in other configurations.
No consistent string speedup, universal timing guarantee or scan elimination is claimed.

Prototype timing loops exclude dataset traversal/accessors/UI and do unequal
checking work; compare precision contracts alongside time. TBcd bounds and
source-value retention remain real limitations. Firebird Win32 has 72 mapping
observations (62 exact, ten approximate), Win64 zero actual mappings. Three old
Win64 database cases print skips but DUnitX counts passes: do not misreport them
as database coverage. Delphi 10.3 remains uncompiled.

Original Phase 2 `baseline/` and accepted A `phase3/` evidence are unchanged.
Interrupted, exploratory and superseded raw runs remain ignored local work files;
only the final accepted filter pairs are retained here. JSON whitespace is compacted
without removing recorded fields.
