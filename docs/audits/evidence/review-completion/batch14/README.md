# Batch 14 evidence

- `matrix/manifest.json` identifies final source/package/test inputs, four successful
  test configurations and 20 rebuilds. The copied XML/logs include actual Firebird
  availability/execution records.
- `verification.json` records the current-input hash check and 77-case expression
  fixture hash/counts. All four runs discover 1172 tests, pass 1170 and retain the
  same two inherited ignores, with zero failures/errors and 23 actual Firebird cases.
- `visual/summary-expression.png` is a native Win32 Debug render from the final
  executable. Source rows show Qty/Price, and SUM(Qty*Price) displays 9.969 in the
  footer. Source price display is set to four places for a checkable example.
  Render-test XML/log records an additional complete expression-fixture run with
  artifact output enabled. Footer value/alignment and source precision were inspected.
  This is one native rendering sample, not broad DPI/theme certification.
- `before/source-manifest.json` identifies the completed batch 13 `.pas`/`.inc`
  checkpoint immediately before expressions. Its eight changed existing units are
  retained under `before/source/`; other recorded entries match final source.
  The Summary.Expressions unit was absent. This is source characterization rather
  than a standalone old build kit or an original-HEAD run.

This new API has no old-source same-fixture failure count or historical speedup
claim. Actual Delphi 10.3 compiler, wider backend/source contracts and full release
verification remain separate work.
