# B8 exact filter evidence

Production benchmark source: `ae7dedcef65c` (the JSON environment stores the
commit). Later B8 commits add verification/tests/docs only. Win32 Release,
Delphi 36.0, i7-8700, debugger detached, two warmups, five measured samples,
diagnostics on. Both dataset containers are actually constructed and measured.

Reproduce from the repository root after building the benchmark project:

```powershell
foreach ($kind in @('clientdataset','fdmemtable')) {
  foreach ($rows in @(1000,10000,50000,100000)) {
    & .\build\Win32\Release\VittixDBGridBenchmarks.exe `
      --scenario=exactfilter "--rows=$rows" "--dataset=$kind" `
      --warmup=2 --iterations=5 --diag=on `
      "--output=benchmarks/results/b8/$kind-$rows"
    if ($LASTEXITCODE -ne 0) { throw 'Benchmark failed' }
  }
}
```

Each directory contains original JSON plus its CSV projection. `summary.csv`
is a keyed compact projection of all 112 results, not a different measurement.
All 56 exact cases match independent identities. Thirty-two legacy cases differ
and are explicitly labeled `LEGACY DEFECT`; this does not imply exact-mode
availability fixes legacy behavior. Benchmark exit failure is reserved for an
unexpected identity mismatch; known legacy mathematical mismatches remain visible.

Each sample times full ApplyFilter plus selected-view traversal. Repeated cases
perform five applications per sample. Correctness compares ordered accepted IDs
outside the timed block with a scaled-integer/integer mathematical predicate.
For the decimal fixture, row i has exact value `1 + i/100000000`; no floating
value defines the expected record set. LargeInt uses `2^53 + i mod 4`.

Raw results contain min/median/max, actual/expected accepted counts, evaluated
and accepted callback counts, compile counts, exact/approximate/fallback counts,
and retained heap delta around repeated applications. Counters include warmups.
p95 is null because five samples are insufficient. Retained heap delta is not
peak memory/RSS. No server-exact, unverified Currency or derived numeric-field
timings are claimed. Win64 performance and diagnostics-off overhead are unmeasured.

`verification-summary.json` records the final sequential suite counts and
executable SHA256 values, with actual Firebird execution separate from notice-only
returns. Full logs/XML are reproducible via `tests/Verify-ExactFilter.ps1` and
retained locally under ignored `build/b8-verification`. Final package builds
cover runtime, FireDAC and design-time in all four configurations; benchmark and
arithmetic probe build in both Release platforms. Delphi 10.3 is unverified.

Interpretation and the remaining financial defect/migration ledger are in
`docs/audits/PHASE_3_B8_EXACT_NUMERIC_FILTER_IMPLEMENTATION.md`.
