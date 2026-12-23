# Batch 13 evidence

- `matrix/manifest.json` identifies final source/package/test inputs, four test
  configurations and 20 successful rebuilds. Accompanying XML/logs and Firebird
  records are copied from the final unchanged-input matrix.
- `verification.json` records the current-input hash check and the 42-case
  checkbox fixture hash/counts. The existing 63 grouping and 71 condition cases
  are present in every successful final run.
- `visual/checkbox-selection.png` is a native Win32 Debug render from the final
  executable, showing checked IDs 1 and 3, unchecked IDs 2 and 4, and readable
  selected text. Its additional render-test XML/log records the producing case.
  It was inspected for glyph alignment, selection contrast and data-column layout.
  This is one native rendering sample, not broad DPI/theme certification.
- `before/source-manifest.json` identifies the completed batch 12 `.pas`/`.inc`
  checkpoint immediately preceding checkbox selection. `before/source/` overlays
  its four changed existing units; other recorded source entries match final
  files. The new Selection unit was absent. This is source characterization,
  not a standalone old build kit or original-HEAD run.

This is a new API. No same-test old-source failure count, historical speedup or
actual Delphi 10.3 compiler verification is asserted. Rebuild dependent packages;
the new properties/methods are not a binary-layout compatibility claim.
