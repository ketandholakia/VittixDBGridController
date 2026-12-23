# Phase 3 Checkpoint A reference pair

Production sources: original `ad34adea39c1391520c3014aea36060d9f0241e5`,
optimized `3262ab8d4d941a6017292f664c060ab001b018e6`.
Original Phase 2 reference files in `../baseline/` are unchanged.

| Pair | Configuration |
| --- | --- |
| sort-before / sort-after | Win32 Release, ClientDataSet, 100K x 40, seed 12345, warmup 2, samples 5, diagnostics on |
| export-before / export-after | Win32 Release, ClientDataSet, 50K x 30, seed 12345, warmup 2, samples 5, diagnostics on; atomic case uses 2 samples |
| memory-before / memory-after | Win32 Release, seed 12345, diagnostics on; medium option, fixture caps lifecycle at 5K x 15, 10 cycles; export memory case uses 20K x 15 |

The baseline sort/memory executable was rebuilt from a detached worktree at
ad34ade. Its only source difference is an optional benchmark export-capture hook,
outside timing; production units are original. To reproduce captures on the
original revision, copy only the eight-line VITTIX_EXPORT_CAPTURE block from
RunExport (after Measure, before correctness checks), rather than the whole newer
unit, whose diagnostic counter list references the new enum. Its environment reports commit
`unknown` because the existing commit reader does not resolve a worktree's `.git`
file. This is a metadata limitation, not an unknown source revision.

The export-before run was built before production edits from the clean original
checkout. It uses the default seed (12345); the final runs spell it out explicitly.
The reference machine is i7-8700, Delphi 12 compiler 36.0. These files are not
cross-machine performance targets. Min/median/max are retained; five samples do
not establish p95. Full command lines and environments are inside each JSON.

Reproduction after building each revision in Release:

```text
VittixDBGridBenchmarks.exe --scenario=sort --size=verylarge --iterations=5 --warmup=2 --seed=12345 --diag=on --output=<separate-directory>
VittixDBGridBenchmarks.exe --scenario=export --size=large --iterations=5 --warmup=2 --seed=12345 --diag=on --output=<separate-directory>
VittixDBGridBenchmarks.exe --scenario=memory --size=medium --cycles=10 --iterations=5 --warmup=2 --seed=12345 --diag=on --output=<separate-directory>
```

The memory harness intentionally overrides sample counts. Its existing JSON
leaves `iterations=0` for repeated-operations and export-peak; `count` records the
actual 10 and 1 samples. Export-peak is a post-export working-set sample, not a
continuous high-water mark. Rendering, raw clipboard and heap-profiler results
are not supplied by this pair. NOT MEASURED rows are retained explicitly.

`verification.json` records functional/build/integration coverage, source hashes
and output comparisons. The complete analysis, rejected experiments, baseline
drift investigation, compatibility and remaining scope are in
`docs/audits/PHASE_3_PERFORMANCE_OPTIMIZATION.md`.
