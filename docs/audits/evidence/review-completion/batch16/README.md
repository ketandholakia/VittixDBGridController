# Batch 16 evidence

- `matrix/manifest.json` identifies final source/package/test hashes, four test
  suites and twenty successful rebuilds. Each suite discovers 1270, passes 1268,
  retains two existing ignores, and executes 23 actual Firebird cases with no
  unavailable cases. There are zero final failures/errors.
- `verification.json` checks current input hashes, the 58-case multiline fixture
  and both complete visual-fixture runs. Pixel regressions cover wrapping,
  line breaks, horizontal alignment, tabs/ampersands, clipping, last-line visibility
  with/without grid lines, overflow and canvas state. Geometry tests use
  ScaleForPPI at 96/120/144/192 PPI.
- `visual/Win32/` and `visual/Win64/` capture the shown native form's client DC
  after message processing and a forced child redraw. Captions, filter editors,
  checkbox indicators, text/memo lines and large integer digits are visible.
  Matching fixture XML/logs accompany the images. This is native visual sampling,
  not broad DPI/theme/monitor-transition certification.
- `demo/manifest.json` identifies the feature demo's source/project inputs and
  four additional successful rebuilds. Demo runtime/interactive use was not
  exercised. Source lookup now points to this checkout instead of machine-specific
  locations; DCU output is isolated from other projects.
- `before/source-manifest.json` identifies the completed batch-15 working-tree
  checkpoint at 7b50c5c. Its seven changed existing units are retained in
  `before/source/`; other recorded entries match final source. There are no new
  production source units in this stage.

The retained final matrix includes the last-line regression and its padding fix;
the prior exploratory matrix does not serve as final evidence. This new API has
no old-source same-fixture failure count or historical performance comparison.
Actual Delphi 10.3 compilation and final review/release certification remain open.
