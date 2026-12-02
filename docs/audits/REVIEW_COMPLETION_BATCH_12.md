# Review completion batch 12: native grouping and subtotal bands

2026-12-02, Asia/Calcutta. This stage adds multi-level grouping and group subtotal
rows within an opt-in read-only native CDS/FDMemTable contract. The full review
and release remain open.

## Result

TVittixDBGrid.Grouping defines up to eight group fields, enabled state, subtotal
visibility and a visited-record limit. A separate native child TStringGrid renders
group headers, source detail snapshots and subtotal bands. Noncontiguous equal
keys merge into a hierarchy in first-encounter order, retaining source-relative
detail order. Expand/collapse works with mouse/keyboard and does not rescan.
Selecting a detail navigates its original bookmark. Synthetic bands never enter
the application's dataset, native selection bookmarks or whole-grid aggregates.

The model/view resides in Vittix.DBGrid.Grouping; the concrete grid coordinates
its lifetime, settings, source binding and controller predicate/scale integration.
An owned settings object streams through DFM and an optional schema-v2 layout JSON
object. Default JSON omits grouping, and old layouts disable it. Runtime controls,
bookmarks and collapse preferences are not serialized. The controller's existing
layout capture/apply entry points include the new settings.

Each group computes configured visible-column Count/Sum/Avg/Min/Max through native
typed exact accumulation. Integer/Currency sums can promote to bounded BCD;
approximate sources remain approximate. Min/Max retain only native candidates,
avoiding an unrelated SUM overflow. The canonical decimal comparator is shared
with typed cell conditions; their 71-case fixture remains green. Deep decimal
candidate comparisons preserve the last digit, and a 63-digit sum-domain overflow
does not publish a wrapped number or prevent independent Maximum.

A datalink and the existing dataset-owned mutation journal clear stale group rows
immediately on writes/edit transitions. A VCL timer coalesces refreshes, recording
failures through LastError without a retry loop. Explicit RefreshGrouping raises
to its caller. Unchanged tracked native scroll/read notifications reuse the
snapshot; actual mutations and filter/index/binding changes invalidate it. Failure
releases the candidate model, restores the bookmark and balances controls.

See the [complete grouping contract](../design/ROW_GROUPING.md), including setup,
native adapter registration, precision, refresh rules and presentation boundaries.

## Verification

Delphi 12 / compiler 36.0, tests/Verify-FinancialSafety.ps1:

| Configuration | Discovered | Passed | Existing ignores | Grouping cases passed | Actual Firebird cases |
| --- | ---: | ---: | ---: | ---: | ---: |
| Win32 Debug | 1053 | 1051 | 2 | 63 | 23 |
| Win32 Release | 1053 | 1051 | 2 | 63 | 23 |
| Win64 Debug | 1053 | 1051 | 2 | 63 | 23 |
| Win64 Release | 1053 | 1051 | 2 | 63 | 23 |

Zero final failures/errors. All 20 rebuilds pass: four test executables, twelve
runtime/FD/design packages, two benchmarks and two arithmetic probes. Input hashes
remain unchanged during verification and match the copied final manifest. The
test fixture also renders a native view to PNG, which was inspected for header
spanning, indentation, detail alignment and subtotal readability. This is one
native render, not a DPI/theme certification claim. An actual Delphi 10.3 compiler
was not exercised.

The 63 new cases cover both native containers, merged two-level hierarchies,
independent literal subtotal expectations, exact decimal/Currency/average values,
all-null Count, wide sums/extrema, precision-boundary overflow, collapse without
scans, original bookmark navigation, pure scrolling, editing/post/cancel, insert/
delete/filter, exception cleanup/retry, close/reopen/rebind/destruction, independent
views, key/path identity, source/range/depth/record-limit rejection, timer behavior,
column changes, DFM/JSON persistence and invalid-input preservation. Parent editing
shortcuts are blocked in grouped mode, and controller removal is safe.

A materialized 10000-row regression independently checks 10300 visible rows before
collapse, 50 collapsed parent groups, 200 records in the first group and an exact
995000 subtotal. Collapse performs zero additional grouping builds. This verifies
result/scan behavior at that size; it is not a speedup or million-row/heap claim.

Evidence: [batch12](evidence/review-completion/batch12/) contains the final matrix,
source/fixture verification, native rendering, and the immediately preceding
completed batch 11 source checkpoint hashes/changed-source overlay. Grouping is
a new API: its fixture does not compile against the old source. No matched old
functional-failure count or historical-performance speedup is asserted.

## Remaining scope

This completes the first native read-only grouping/subtotal stage. Grouped editing,
native custom cell painting/events, band export/printing, arbitrary provider/page
views and a drag-to-group UI are not implemented here. Existing exports still
operate on source rows and ordinary scoped footers. External shared writes or
captured filter/display callback context require an explicit RefreshGrouping.
Broader scalability, memory/lifecycle profiling and release certification remain
tracked separately. The next review feature is checkbox row selection.
