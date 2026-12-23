# Batch 17 evidence

- `matrix/manifest.json` identifies final source/package/test hashes, four complete
  suites and twenty successful rebuilds. Each discovers 1339, passes 1337, retains
  two existing ignores, and executes 23 actual Firebird cases with none unavailable.
  There are zero final failures/errors.
- `verification.json` validates current input hashes and the 69-case master-detail
  fixture in all four suites, plus complete Win32/Win64 visual-fixture runs.
- `visual/Win32/` and `visual/Win64/` capture a shown native form's client DC after
  message processing/forced redraw. Two masters have child headers/records,
  another master is collapsed, and child integer digits above 2^53 remain visible.
  Matching complete fixture XML/logs accompany both samples. Broad DPI/theme/IDE
  certification remains separate.
- `demo/manifest.json` identifies feature-demo inputs and four additional successful
  rebuilds. The demo has a status-strip toggle and lazy independent sample order
  items. Interactive demo runtime was not exercised.
- `before/source-manifest.json` identifies the completed batch-16 working-tree
  source immediately before this feature. The three changed existing units are
  retained in `before/source/`; other recorded entries match final source. The
  MasterDetail unit was absent. Batch 16 was uncommitted, so historical HEAD alone
  does not identify that checkpoint.
- `edge-before/` contains the earlier MasterDetail implementation within this
  batch, its unit hash, the identical final fixture hash and an actual Win32 Debug
  run: 69 discovered, 67 passed, two failures, no errors. It reproduces old master
  text left in invalidated cells and restoration of an old-view bookmark after a
  display callback changed filters, moving the current master from ID 3 to ID 4.
  The retained final matrix passes both regressions. This overlay characterizes
  two corrections within the new feature, not failures in the completed batch-16
  source or original HEAD.

The initial matrix preceding those edge cases is excluded from final verification.
No old-API same-fixture failure count or historical speedup is asserted. Actual
Delphi 10.3 compilation and final source-review/release certification remain open.
