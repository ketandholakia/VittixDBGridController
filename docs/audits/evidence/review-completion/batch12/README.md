# Batch 12 evidence

- `matrix/manifest.json` identifies the final source/package/test inputs, four
  test runs and 20 rebuilds. The accompanying XML/logs and Firebird records are
  copied from the successful unchanged-input verification run.
- `verification.json` records current-hash verification, the 63-case grouping
  fixture hash, all four result counts and the independent 10000-row expectations.
  The 71 existing condition cases also pass after sharing the decimal comparator.
- `visual/grouping.png` is a native Win32 Debug render from the final executable.
  Its render-test XML/log records an additional complete grouping-fixture run with
  the rendering output enabled. Header spanning, indentation, totals and alignment
  were inspected. It is one native rendering sample, not broad DPI/theme coverage.
- `before/source-manifest.json` identifies the immediately preceding completed
  batch 11 `.pas`/`.inc` source checkpoint. `before/source/` contains its five
  changed existing units; other entries match final source. Omit the new
  `Vittix.DBGrid.Grouping.pas` when examining that checkpoint. This is source
  characterization rather than a standalone build kit or an original-HEAD run.

Grouping is a new API and its new fixture cannot compile on the prior source.
No same-test before/after failure count, old wrong-result speedup, million-row
scalability or Delphi 10.3 compiler verification is asserted.
