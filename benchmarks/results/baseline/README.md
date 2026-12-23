# Reference baseline results

These JSON files are the reproducible reference run for Phase 2 (see
`docs/audits/PHASE_2_PERFORMANCE_BASELINE.md`). They were produced by
`VittixDBGridBenchmarks` on the machine and session described in every
file's `environment` block, Release build, debugger detached:

| File | Scenario | Configuration |
| --- | --- | --- |
| `aggregation-large.json` | aggregation | Win32, 50,000 × 30, 5 iterations, diagnostics off |
| `filter-large.json` | filter | Win32, 50,000 × 30, 5 iterations, diagnostics off |
| `sort-large.json` | sort | Win32, 50,000 × 30, 5 iterations, diagnostics off |
| `render-large.json` | render (visible window) | Win32, 50,000 × 30, diagnostics on |
| `export-large.json` | export | Win32, 50,000 × 30, diagnostics on |
| `provider-sqlite.json` | FireDAC SQLite | Win32, 20,000 rows, diagnostics on |
| `provider-firebird.json` | Firebird 5 | Win32, 20,000 rows, diagnostics on |
| `memory-medium.json` | memory/lifecycle | Win32, 10,000 × 20, 10 cycles |
| `overhead-off.json` / `overhead-on.json` | instrumentation overhead pair | Win32, 10,000 × 20, 7 iterations, separate processes |
| `win64-aggregation/filter/sort/render/export/provider.json` | same scenarios | Win64 Release |

Do not compare a run against these files unless the platform, build
configuration, dataset configuration and diagnostics state match exactly
(the comparison procedure in `benchmarks\README.md` explains the keyed
join). A baseline from another machine is not comparable.

The scaling series (small/medium/large/very-large) is not stored here to
keep the repository compact; it is reproducible with:

```
VittixDBGridBenchmarks.exe --scenario=aggregation --size=small --iterations=5 --warmup=2
... repeated for medium/large/verylarge and for filter/sort
```
