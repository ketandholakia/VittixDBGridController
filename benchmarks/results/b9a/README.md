# B9-A verification and performance evidence

Accepted baseline: `b4b69363e4bd139f6bab42f52325099575c56d82`.
Measured corrected source: `cfd827d40786a332fccea2f8fdc81530b9d14c8e`.
Delphi 12/compiler 36.0, Windows, Intel i7-8700, debugger detached.
Date: 2026-12-01, Asia/Calcutta.

The [implementation report](../../../docs/audits/PHASE_3_B9A_FINANCIAL_SAFETY_IMPLEMENTATION.md)
and [regression evidence](../../../docs/audits/evidence/b9a/regressions.json)
record 32 new identical fail-before/pass-after cases: failures on both baseline
Release architectures, successes in all four corrected configurations. All four
after runs pass 694 executed tests plus two inherited ignored cases, with 12
actual Firebird cases each and zero environment skips, failures, errors or leaks.
All 20 builds pass. Raw compiler/test logs and XML, availability records, source,
executable and client hashes are under `docs/audits/evidence/b9a/`.

## Reproduce the functional matrix

Use the installed Delphi/MSBuild paths or override their script parameters.
Supply a matching client for each architecture. The Win64 client used here is
the portable official Firebird 5.0.4.1812 x64 archive extracted under ignored
`build/b9a-verification/firebird-x64`; no service installation is required.
Archive URL/SHA256 are in the report.

```powershell
& tests/Verify-FinancialSafety.ps1 `
  -Firebird32Client 'C:/Program Files (x86)/Firebird/Firebird_5_0/fbclient.dll' `
  -Firebird64Client (Join-Path $PWD 'build/b9a-verification/firebird-x64/fbclient.dll')
```

This script requires actual Firebird execution and fails if the environment
returns a skipped integration case. It rebuilds/tests all four configurations,
all R/FD/D packages, and both Release benchmark/arithmetic-probe projects.
MSBuild-generated tracked project resources are restored to the caller's bytes.
Compiled-source hashes must remain stable throughout the run.

## Reproduce the before failures

In a fresh checkout create an isolated worktree; the local completed run retains
this worktree already, so do not create a second one over it:

```powershell
git worktree add --detach build/b9a-before b4b6936
foreach ($file in @('tests/VittixDBGridTests.dpr', 'tests/VittixDBGridTests.dproj',
  'tests/src/Vittix.Tests.FinancialSafety.pas', 'tests/src/Vittix.Tests.ProviderFireDAC.pas')) {
  Copy-Item -LiteralPath $file -Destination (Join-Path 'build/b9a-before' $file)
}
git -C build/b9a-before diff --exit-code -- source packages
```

Build `build/b9a-before/tests/VittixDBGridTests.dproj` with the same rsvars/MSBuild
invocation, `/t:Rebuild /p:Platform=Win32 /p:Config=Release`, then Win64 Release.
Stage the matching Delphi SQLite DLL beside each executable if needed.
Run each executable with `-cm:Quiet -xml:<absolute-output-path>`, setting:

- `VITTIX_FIREBIRD_CLIENT`: matching DLL path.
- `VITTIX_FIREBIRD_AUDIT_FILE`: absolute availability text-file path, initially empty.

The before runs must exit 1 with 696 found, 662 passed, 32 failed, zero errors,
two ignored and 12 actual Firebird setups. Retain their XML/logs/audit files as
`build/b9a-verification/before-Win32.*`, `before-Win64.*`,
`before-<platform>-firebird.txt` and `before-<platform>-build.log`.
The collector checks identical test-source hashes and the unchanged baseline
production source; it does not interpret a baseline failure as a corrected pass.

```powershell
& tests/probes/b9a/Collect-Evidence.ps1
```

The five earlier custom-getter policy tests retain their B8 expectations in the
before checkout. The 32 new cases themselves are identical. The final checkout
updates those five historical tests to verify native representation rejection,
conservative custom-source admission and recovery on a trusted field.

## Reproduce the performance comparison

Build the unchanged benchmark project in both worktrees for Win32 Release.
The final matrix already builds the corrected one. Run each baseline/corrected
pair sequentially with identical options:

```powershell
foreach ($kind in @('clientdataset','fdmemtable')) {
  foreach ($rows in @(1000,10000,50000,100000)) {
    foreach ($version in @('before','after')) {
      $exe = './build/Win32/Release/VittixDBGridBenchmarks.exe'
      if ($version -eq 'before') {
        $exe = './build/b9a-before/build/Win32/Release/VittixDBGridBenchmarks.exe'
      }
      & $exe --scenario=exactfilter "--rows=$rows" "--dataset=$kind" `
        --warmup=2 --iterations=5 --diag=on `
        "--output=benchmarks/results/b9a/performance/$version/$kind-$rows"
      if ($LASTEXITCODE -ne 0) { throw 'Benchmark failed' }
    }
  }
}
```

Use empty output folders for a fresh run. There are 112 keyed pairs (224 raw
result rows), 56 exact identity passes in each version, 32 known legacy identity
defects in each version, and identical diagnostic counts for every matched pair.
The harness uses independent ordered record-ID expectations and reports known
legacy defects separately. Full ApplyFilter and selected-view traversal are
timed. p95 is null with only five samples. Heap deltas are retained heap, not
peak RSS. No source/field cache or numeric prototype was added by B9-A.

Primary median paired duration ratio: 0.997 (after/before). Individual ratios
0.600..1.894 show substantial noise; these are observations, not timing limits.
Two further 100K rounds for both containers are retained in
`performance-confirmation/round-1` and `round-2`, using before/after order in the
first round and reversed order in the second. Their 56 matched pairs preserve
all verdicts/counters; median ratio is 0.996. The FDMemTable repeated exact case
is 0.954 and 0.989 in those rounds; the primary 1.894 outlier did not recur.

Run the same benchmark command at 100K into
`performance-confirmation/round-<N>/<version>/<kind>-100000` to reproduce those
rounds. Project the recorded raw files with:

```powershell
node tests/probes/b9a/Summarize-Performance.cjs
```

The baseline harness reports `componentCommit=unknown` because its Git reader
does not resolve a worktree .git file. `performance-summary.json` supplies the
unchanged accepted baseline SHA and both executable hashes. Raw files are not
rewritten to claim metadata they did not capture. The source/functional matrix
manifest independently identifies the corrected measured commit.

B9-B/B9-C/B9-D and Checkpoint C are not started. Financial production release
remains **NO-GO**; the legacy wrong-result cases remain open.
