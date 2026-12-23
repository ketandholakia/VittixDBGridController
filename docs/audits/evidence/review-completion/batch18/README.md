# Batch 18 evidence

- `matrix/manifest.json` identifies final source/package/test hashes, four complete
  suites and twenty successful rebuilds. Each discovers 1399, passes 1397, retains
  two existing ignores and executes 23 actual Firebird cases with none unavailable.
  There are zero final failures/errors.
- `verification.json` checks current input hashes, 59 band cases and 41 filter-row
  cases in all four suites. The latter includes the new hidden-column native-slot
  regression independent of band mode. Both complete visual-fixture runs are also
  recorded with fixture/image hashes.
- `visual/Win32/` and `visual/Win64/` contain shown-form native client-DC captures
  after message processing/forced redraw. Nested Customer/Order/Totals bands,
  separate leaf titles/sort glyphs, filter editors, checkboxes and data rows are
  visible. The fixture also checks custom background/foreground pixels, geometry
  at 96/120/144/192 PPI, native leaf resize/drag and inert band input. This is native
  sampling, not broad theme/IDE/monitor-transition certification.
- `demo/manifest.json` records the feature-demo source/project inputs and four
  additional successful rebuilds. The demo enables Customer/Contact,
  Customer/Location and Order bands. Interactive demo runtime was not exercised.
- `before/source-manifest.json` identifies the completed batch-17 working-tree
  checkpoint; its five changed existing units are retained in `before/source/`.
  Other entries match final source. The Header.Bands unit was absent. Batches 16/17
  were uncommitted; historical HEAD alone does not identify the checkpoint bytes.
- `color-before/` retains an earlier implementation within this batch, its root
  unit hash, the identical final fixture hash and an actual Win32 Debug run:
  59 discovered, 58 passed, one failure, no errors. The native pixel assertion
  expected explicit yellow (65535) and observed palette face color (15790320).
  The final implementation retains explicit FixedColor/title colors, and all
  final matrix runs pass the regression. This is not an original-HEAD or completed
  batch-17 same-fixture failure count.

Only the final complete matrix including the color regression is retained as
final verification. No historical speedup or old-API same-fixture failure count is
asserted. Actual Delphi 10.3 compilation and full review/release certification
remain open.
