# Batch 11 evidence

- `matrix/` contains the final unchanged-input verification manifest, test XML,
  build/test logs and actual Firebird availability records.
- `comparison.json` records current-manifest verification, counts and fixture hashes.
- `before/` is the completed batch 10 working-tree checkpoint. `source/` overlays
  only its four changed existing source units onto final sources; omit the new
  Conditions unit when reconstructing. Other source hashes are recorded in
  `source-manifest.json`. Copy the isolated runner/project and two test units to
  a sibling tests/src directory. Project search paths expect ../source; output
  is ../build. Compile with Delphi 12, Win32 Debug. Expected: six cases, one pass,
  five failures, no errors. It is not original HEAD and is not a full-suite baseline.
- `pre-epoch/` retains an earlier implementation of the new evaluator and the
  unchanged current formatting fixture. Substitute that evaluator into final
  source and run the Vittix.Tests.CellConditions namespace on Win32 Debug to
  reproduce two within-day date ordering failures among 71 cases. This is a
  separate development checkpoint, not the completed batch 10 baseline.

Final results require all 71 formatting cases to pass in each of four configurations.
Raw logs preserve their original development paths; hashes and the overlays identify
the actual inputs. No original wrong-result performance comparison is asserted.
