# B9 investigation evidence

Production baseline: `cf5ede9018d2eddeea597538021a491f4c63d173`. Final measured
probe source: `9045697543ff6a87b2a906b3e7a9699e17930363`. Production source/packages
are unchanged. This is investigation evidence, not completed production fixes.

Reproduce from the repository root:

```powershell
& tests/probes/b9/Run-Investigation.ps1
node tests/probes/b9/Build-Summaries.cjs
```

The script builds/runs B9 probes on Win32/Win64 Debug/Release, reruns both unchanged
Release regression suites, profiles scan stages and runs the full performance
matrix. Prerequisites and source-generation details are in
`tests/probes/b9/README.md`. A matching existing Win32 Firebird 5 client executes
isolated temporary-database probes. Win64 records ENVIRONMENT SKIP. No production
database or new production dependency is involved.

Artifacts:

- `win32-debug/all.json`, `win32-release/all.json`, `win64-debug/all.json`,
  `win64-release/all.json`: observed legacy wrong results, exact publication/provider
  defects, actual parameter metadata, source/derived policies, independent arithmetic
  checks, source guards, ownership and backend availability.
- `win32-release/performance.json`: original 896 measured result rows; `performance.csv`
  is an exact flat projection. Two containers x four sizes x eight scenarios x seven
  evaluators x diagnostics off/on. All 768 non-legacy identity comparisons pass;
  84 legacy rows have independently wrong identities. Two warmups, five samples,
  Win32 Release/compiler 36.0, i7-8700, debugger detached. p95 is not established.
- `win32-release/profile.json` / `profile.csv`: 14 controlled 100K unfiltered scan
  stage profiles. These timings are not additive attribution of full filter time.
- `binding-evidence.csv`: projection of actual Win32 Release parameter/comparison/
  aggregate/ownership observations. Successful echo is kept separate from actual
  accepted-ID parity and explicit unsupported/overflow outcomes.
- `verification.json`: source hashes, executable SHA256 and actual probe/baseline
  execution disposition. Full build/test logs and NUnit XML are retained locally
  in ignored `build/b9-verification` and reproducible with the script.
- `summary.json`: validated projections/counts, not a separate measurement.

`unexpectedFailures=0` means the independent assertions and proposed evaluators
passed; it does not close known defects or mean every binding candidate works.
Wrong production results and failed candidate bindings remain explicitly recorded.
The B9 gate assigns stable FIN identifiers and owner decisions.

Both Release functional baselines report 664 discovered / 662 passed / 2 ignored.
Win32 executes seven Firebird baseline cases; Win64's seven environment-only
success returns leave 655 substantive verified cases. The standalone probe events
are not added to the DUnitX discovery count. Delphi 10.3 is unverified.

Counters include warmups. Current production value-conversion counts are not
instrumented; prototype counts have their documented narrower meaning. Disabled
diagnostic counters are uncollected, not proof that no work occurred. Retained
heap delta is not peak memory/RSS. Static compiled metadata is per condition,
and the zero initialization candidate uses an immutable mathematical constant,
not cached dataset records or aggregates.
