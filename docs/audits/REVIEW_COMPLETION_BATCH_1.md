# Review completion batch 1

2026-12-01, Asia/Calcutta. Baseline `fe19d92`.

The user authorized completion of the whole review. This batch removes concrete
client aggregation and message-lifecycle defects; it does not complete the full
review or establish financial release readiness.

## Implemented behavior

- Client legacy integral SUM/AVG checks before addition and raises EIntOverflow
  instead of wrapping. Integral MIN/MAX does not compute an unused sum.
- Client legacy Currency sums operate on checked scaled Int64 units. Successful
  results retain Currency representation. This does not repair floating-backed
  dataset source retention.
- Client legacy BCD/FMTBCD requires a native decimal value that round-trips
  exactly through Currency, and uses checked scaled addition. Capacity failure
  raises EIntOverflow; quantization raises EInvalidOp. No approximate fallback
  is published. Wider/high-scale inputs remain available through exact mode.
- Legacy scan and footer selection cleanup always enables controls when bookmark
  restoration/release raises. Original cleanup exceptions propagate.
- Grid WndProc calls the controller after inherited message dispatch. Controller
  activation/detachment no longer mutates WindowProc or saves a callback into the
  controller. InstallWindowProc remains a source-compatible no-op. A chained
  external hook survives deactivation, controller destruction and grid destruction.

These changes deliberately replace silent wrong results with explicit errors in
legacy mode. No enum ordinal, published default, DFM schema or public result
record layout changes.

## Executed verification

Delphi 12 / compiler 36.0. The final suite discovers 719 tests: **717 passed,
2 inherited ignores, zero failures/errors/reported leaked tests**, independently
on Win32 Debug/Release and Win64 Debug/Release. Each configuration executes
12 actual Firebird cases against isolated temporary databases. Runtime, FD and
design packages, benchmark and arithmetic probe contribute to **20 successful
clean rebuilds** in the complete verification script.

An isolated git archive of baseline production source was rebuilt with the same
four revised test files. All baseline source blobs were checked against HEAD;
the shared test files have matching SHA256 hashes. Baseline Win32 Release finds
719 tests, passes 694, ignores 2 and reproduces **23 failures**. Every one of those
23 case names passes in all four final configurations. MIN/MAX and the extra
existing exact cleanup cases also pass; they are not counted as baseline failures.

See [comparison and provenance](evidence/review-completion/batch1/comparison.json)
and the adjacent raw before XML/logs and final matrix build/test logs, XML,
availability records and source-hash manifest. The manifest labels sourceCommit
with the unchanged HEAD; its source-file hashes identify the tested working tree.
No commit or release is implied by that field.

## Outstanding scope

Legacy server aggregate mapping and footer selection arithmetic still require
their own safety corrections. Local/server numeric filtering remains outstanding.
The new checked client behavior does not close the complete FIN-001..007 ledger.
Incremental aggregation, operation scopes, grouping and the remaining feature,
visual, compatibility, installer and application checks remain in the
[full completion tracker](REVIEW_COMPLETION_TRACKER.md).
