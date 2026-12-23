# Corrected native filter measurements

2026-12-01, Asia/Calcutta. Win32 Release, Delphi 12 / 36.0, i7-8700.
The unchanged B8 benchmark harness runs ClientDataSet and FDMemTable at
1K/10K/50K/100K rows, seven cases per size/container, default and explicit exact
modes, two warmups and five timed samples, diagnostics on. Runs were sequential,
with no test process active. Raw JSON/CSV and console logs are retained.

**All 112 cases match independently computed accepted record identities.** This
includes all 56 default-mode cases; the 32 historical native legacy identity
defects seen in the B8 measurements no longer reproduce. Case-name suffix
`legacy` identifies the default enum value, whose native comparisons are now
corrected. It does not mean the old floating arithmetic is still used.

This is a current correctness/cost baseline, not a speedup claim against incorrect
selections. Old default selections could contain different rows. Min/median/max,
actual/expected counts and diagnostic counters remain in the raw files and
summary.csv. Five samples do not establish p95 or a universal latency guarantee.
Retained heap delta is not peak memory. These measurements do not establish
Win64, server, rendering, aggregation, mutation tracking or one-million-row cost.

The executable SHA256 and tested source-manifest hash are in run-manifest.json.
The environment's componentCommit identifies HEAD, not the changed working tree;
the linked audit manifest hashes identify the compiled source.

Reproduce after building the benchmark Release executable:

```powershell
foreach ($kind in @('clientdataset','fdmemtable')) {
  foreach ($rows in @(1000,10000,50000,100000)) {
    & .\build\Win32\Release\VittixDBGridBenchmarks.exe `
      --scenario=exactfilter "--rows=$rows" "--dataset=$kind" `
      --warmup=2 --iterations=5 --diag=on `
      "--output=benchmarks/results/review-completion/batch5/$kind-$rows"
    if ($LASTEXITCODE -ne 0) { throw 'Native filter benchmark failed' }
  }
}
```
