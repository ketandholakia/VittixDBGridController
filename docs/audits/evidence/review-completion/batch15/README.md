# Batch 15 evidence

- `matrix/manifest.json` records final source/package/test hashes, four complete
  test configurations and 20 successful rebuilds. XML/logs include actual
  Firebird execution availability records: 23 cases each, none unavailable.
- `verification.json` checks current input hashes and the forty-case filter-row
  fixture in all four runs. Each discovers 1212 tests, passes 1210 and keeps two
  existing ignores, with zero failures/errors.
- `visual/column-filter-row.png` captures the shown native Win32 Debug form's
  client DC after messages were processed. The title captions remain above three
  aligned filter editors, with an unapplied >=2 draft and all four source rows.
  The visual fixture also checks cursor preservation and the editor's Showing
  state. Its complete forty-case fixture XML/log accompanies the capture.
  This is one native visual sample, not broad DPI/theme certification.
- `before/source-manifest.json` identifies the completed batch-14 source checkpoint
  immediately before this feature. Its four changed existing units are retained
  in `before/source/`; unchanged entries match the final source hashes. The new
  Filter.Row unit was absent. This is source characterization rather than an
  old-source same-fixture build or original-HEAD failure comparison.

The failed exploratory build/test runs and incomplete first matrix are excluded
from this final matrix. No historical speedup or old-source matched failure count
is asserted for the new API. Delphi 10.3 compilation and full source-review/release
certification remain open.
