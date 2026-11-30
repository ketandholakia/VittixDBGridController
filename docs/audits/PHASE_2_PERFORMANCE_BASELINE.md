# Phase 2 — Performance Baseline

**Date:** 2026-11-30
**Scope:** Phase 2A (baseline reconciliation), 2B (hotspot inventory), 2C
(lightweight diagnostics), 2D-2O (benchmark application, datasets, measured
scenarios, methodology, overhead, result formats), 2P (regression strategy)
and 2Q (bottleneck ranking) of the Vittix.DBGridController performance
programme.

**Commits:** baseline `aa04d96` → reconciliation `8eaaae7` → diagnostics
`7019402` → benchmarks/docs (this commit).

**Status: CONDITIONAL PASS** — a reproducible baseline exists with measured
scenarios, environment metadata, correctness verdicts and ranked
bottlenecks; the remaining limitations are listed in §14 (notably: 32-bit
Firebird coverage executed, 64-bit Firebird NOT MEASURED on this machine;
DPI variations NOT MEASURED; the distinct-value popup scan measured by proxy
only; p95 unavailable at five samples).

---

## 1. Starting state and Phase 2A reconciliation

The reported baseline was verified rather than assumed: at `aa04d96` the
full Win32/Win64 × Debug/Release suite ran **548 found / 546 passed / 2
ignored / 0 failed / 0 errored / 0 leaked** with dcc32/dcc64 36.0 (Delphi 12
Athens, Studio 23.0), matching the Phase 1.1 report. Phase 2A then corrected
the verification documentation (commit `8eaaae7`):

| Item | Finding | Resolution |
| --- | --- | --- |
| A1 LargeInt oracle | The Phase 1.1 table attached the server parity test's `+ 4096` term to the client test's result. The client test sums `2^53+1 + 1 = 9007199254740994`; the server test adds 4096 and expects `9007199254745090`. **Both tests were correct**; only the printed formula was wrong. | Documentation corrected in place; no test changed. |
| A2 Firebird skip reporting | The bundled DUnitX (RAD Studio 12 / Studio 23.0) has **no genuine runtime skipping**: no `Assert.Skip`; `ITest.Ignored` is read-only (`[Ignore]` attribute only, fixed at registration); `ITest.Enabled` is written only by the filter machinery before execution. A skip decided in `[Setup]` cannot be reported as ignored. | Environment-dependent Firebird skips stay notice-printed (`SKIPPED (Firebird unavailable)` + `Assert.Pass`); integration coverage is now reported in a **separate explicit column** (executed vs skipped) in the verification matrix, never as executed verification. |
| A3 FreeNotification semantics | Re-verified against the installed RTL (`System.Classes.pas` 36.0) **and two standalone probes** (`tests/probes/`): the exporter is created with a *nil* owner (the "same-owner no-op" premise was wrong), owner-child pairs register, and the base `TComponent.Notification` removes the mutual entries in **both death orders**. The Phase 1 destructor-side deregistrations are therefore **defensive**, not the fix of a demonstrated dangling-broadcast defect; the hazard they guard against is a survivor whose `Notification` override skips `inherited`, which would otherwise loop forever inside `TComponent.RemoveFreeNotifications` (demonstrated under a watchdog). | Audit statements corrected; cleanup kept; two regression tests pin the semantics (`FreeNotificationAutoCleanCoversWatcherDeathOrder`, `FreeNotificationDistinguishesSameOwnerFromOwnerChild`). |
| A4 Functional baseline | Captured: commit, compiler, platform, configuration, suite results, integration tests actually executed, existing warnings/hints. | Recorded here (§2). |

## 2. Functional baseline (A4)

| Platform | Configuration | Compiler | Found | Passed | Ignored | Failed | Errored | Leaked | Firebird integration |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Win32 | Debug | 36.0 | 548 | 546 | 2 | 0 | 0 | 0 | 3 executed |
| Win32 | Release | 36.0 | 548 | 546 | 2 | 0 | 0 | 0 | 3 executed |
| Win64 | Debug | 36.0 | 548 | 546 | 2 | 0 | 0 | 0 | 3 skipped (notice) |
| Win64 | Release | 36.0 | 548 | 546 | 2 | 0 | 0 | 0 | 3 skipped (notice) |

After Phase 2A's two notification tests: **550 / 548 / 2** everywhere. After
Phase 2C's seven diagnostics tests: **557 / 555 / 2** everywhere (final
matrix in §13). The two ignored tests are the pre-existing clipboard/focus
harness limitations documented in the Phase 1.1 gate; they were not removed.

**Existing warnings and hints (production source units, identical on both
platforms):** 3 true warnings — `W1002` (`Controller.pas:628`, platform-
specific `Create`), `W1012` (`FooterPanel.pas:261`, constant expression
subrange), `W1036` (`Paging.DataSet.pas:471`, uninitialized `Current`) —
plus 17 hints (`H2077`/`H2164`/`H2443`/`H2219`) in `ColumnInfo`, `Controller`,
`Editors`, `Filter.Engine`, `Filter.Popup`, `FilterSets.Dialog`,
`Vittix.DBGrid`, `Provider`, `Provider.FireDAC`. The Phase 1 audit's "4
pre-existing" figure undercounted the full normal-verbosity list; the exact
set is reproducible from `build\logs\warnings-*.txt`. No new warning was
introduced by Phase 2 (the diagnostics unit compiles clean).

**Build matrix:** runtime (`VittixDBGridControllerR`), FireDAC
(`…FD`) and design-time (`…D`) packages build in Release for Win32 and
Win64; the benchmark application builds in Release for both platforms
(§13).

## 3. Environment

| Item | Value |
| --- | --- |
| CPU | Intel Core i7-8700 @ 3.20 GHz, 6 cores / 12 logical processors |
| Architecture | system x86-64; the benchmark process is 32-bit (Win32), so `GetSystemInfo` reports the WOW64 view (`x86`) in the JSON |
| Memory | 15.8 GB total, shared desktop (≈1 GB free during runs) |
| OS | Windows 10/11 session reported as build 9200 by `GetVersionEx` (RTL fallback) |
| Compiler | dcc32/dcc64 36.0 (Delphi 12 Athens), Studio 23.0 |
| Build | Release, debugger detached, `build\Win32\Release` |
| Component commit | recorded per result file (`componentCommit` in the JSON) |
| DPI / monitors / VCL style | session DPI recorded per render run; no custom VCL style; monitor count recorded |
| Storage | local NTFS; SQLite/Firebird fixtures in the user temp folder |

Recorded automatically in every result file by the benchmark application
(`environment` block); the table above is the human summary for this
machine. Results from other machines are not comparable.

---

## 4. Benchmark methodology (2M)

- **Deterministic input.** A fixed seed and fixed row/column counts produce
  byte-identical synthetic data on every run (32-bit LCG, integer cents, no
  floating-point accumulation, no locale-dependent formatting in the
  generator).
- **Warm-up.** Every case runs unrecorded warm-up iterations first
  (default 2), then the measured iterations (default 7, five in the matrix
  runs, 7 in the overhead pair).
- **Statistics.** Per iteration one wall-clock sample in microseconds
  (`TStopwatch`/QPC). Reported: **min, median, max**, and p95 when the
  sample count is ≥ 20 (five-sample runs report `p95 = null`). The median is
  the primary figure; the mean is deliberately not used.
- **Correctness before timing.** Every case carries an independent
  expectation: aggregate values compared with a separate scan (exact
  Currency comparison), filtered/visible row counts compared with a
  pre-computed predicate count, sort order verified by scanning consecutive
  records lexicographically, export row counts / parse checks / ZIP header,
  provider aggregates compared with `COUNT(*)`. A `FAIL` exits non-zero; a
  `NOT MEASURED` row is a documented state, not a failure.
- **Isolation.** Headless logic timings (aggregation/filter/sort/export/
  provider/memory) never mix with the visible-window rendering rows; the
  mode is stated in every row's notes.
- **Cold vs warm.** Each scenario builds its dataset once per run; the
  first measured iteration is warm-cache. Cold-start numbers are not
  reported (no cold-start case exists yet; noted in §14).
- **Environment metadata.** Recorded per file (§3); comparisons across
  machines are refused by the documented procedure.

---

## 5. Synthetic datasets (2E)

`benchmarks\src\Vittix.Benchmarks.Dataset.pas` builds a `TClientDataSet`
with a fixed business column set and generated extras:

| Column | Type | Notes |
| --- | --- | --- |
| RecordID | Integer | 1..R |
| InvoiceNo | String(12) | `INV-0000001` style |
| InvoiceDate | Date | walks forward half a day per row from 2024-01-01 |
| CustomerName | String(40) | 8 repeated categorical values (distinct-value tests) |
| ProductName | String(30) | 10 repeated values |
| Quantity | Integer | 1..200, negative every 11th row (credit note) |
| Rate | Currency | 0..500.00 |
| TaxableAmount / TaxAmount / NetAmount / OutstandingAmount | Currency | negative net amounts on credit rows |
| Status | String(12) | 5 repeated values |
| Remarks | String(80) | varying lengths, NULL every 7th row |
| Col14..ColN | rotating LargeInt / BCD(18,4) / WideString(50) / DateTime / Boolean / Float | independent column-count scaling |

Named sizes: small 1,000 × 10, medium 10,000 × 20, large 50,000 × 30, very
large 100,000 × 40, stress 1,000,000 × 40 (opt-in `--stress`, excluded from
the default run). Row and column counts are independently settable
(`--rows`, `--cols`). Generation time is measured separately
(84 ms for 10,000 × 20 on this machine) and excluded from every operation
timing. No real customer, invoice or accounting record exists in the data.

Column-count note: below 13 columns the `Status`/`Remarks` columns do not
exist; the categorical cases degrade to `ProductName`, and `filter_null` /
`agg_bcd_sum` are reported NOT MEASURED for those sizes (visible in the
tables as `n/m`).

---

## 6. Instrumentation architecture (2C)

New internal unit `source\Vittix.DBGrid.Diagnostics.pas` (runtime package,
no published properties, no API change):

- **Counters and timers are separate.** Counters are cumulative `Int64`
  occurrences; timers accumulate `TStopwatch` ticks and convert to
  microseconds/milliseconds only on read — no floating point and no division
  in hot paths.
- **Disabled by default.** Each instrumented site calls
  `TVittixDBGridDiagnostics.Inc(...)` (inline) which exits on a single class
  Boolean branch; no allocations, no locks, no logging, no disk IO, no
  per-record or per-cell timing calls while off.
- **`TVittixDiagScope`** is a stack record with exception-safe, idempotent
  timing (`Start`/`Stop`); a disabled scope is a no-op.
- **No history, no business data.** Only counts and durations; nothing
  unbounded and nothing written to disk by the component.
- **Process-wide.** Counters aggregate across grid instances by design; the
  intended consumers are the benchmark application (Reset before each case)
  and deterministic operation-count checks in the ordinary tests. Per-grid
  telemetry is out of scope and documented as such.

Instrumented paths: aggregation (calls, full scans, rows visited, elapsed),
filter engine (apply calls, per-record evaluations, rows evaluated/
accepted, elapsed around the `Filtered` re-evaluation), sort engine (calls,
elapsed), controller (refresh requests, server aggregate calls, grid
invalidation requests it issues), grid (paint executions + elapsed, cell
draws, auto-fit calls/rows/elapsed), footer (paint executions, layout sync
calls), export (calls, rows written, bytes written, elapsed), filter popup
(distinct-value scans and rows), FireDAC provider (query round trips,
aggregate fetches, elapsed), paging (page load calls and elapsed).

The pre-existing `TVittixDBGridAggregationEngine.FullScanCount` (per engine
instance, public) remains; the global `AggregationFullScans` mirrors it
across instances. The `$IFDEF DEBUG` `OutputDebugString` timing line in
`Recalculate` also remains (debug-only logging, not a system).

---

## 7. Hotspot inventory (2B)

The complete source tree was reviewed; the inventory below records for each
suspected hotspot the source location, trigger, complexity, allocation
shape, dataset traversal, thread and measurement status. Full per-hotspot
detail for the export and popup units and for the provider/paging/editor
units was captured in the working inventory; the table is the consolidated
view. **None of these was classified as a confirmed bottleneck before
measurement** — §8-§12 confirm or reject each one.

| # | Hotspot | Location | Trigger | Complexity | Allocation / traversal | Thread | Status after measurement |
| --- | --- | --- | --- | --- | --- | --- | --- |
| H1 | Aggregation full scan per recalculation | `Aggregation.Engine.Recalculate` | every Refresh with a dirty aggregation (record change → 100 ms debounce, sort/filter change, editor commit) | O(R · A) over R rows and A aggregated columns, plus bookmark/DisableControls | one `Next` per row; typed `As*` reads per column; string `AsString` for string Min/Max | main | **confirmed** (PERF-001) |
| H2 | Filter re-evaluation pass | `Filter.Engine.ApplyFilter`/`ClearFilter` (`Filtered` toggle) | applying/changing/clearing a filter, filter set, global search | O(R · C) per pass (C compiled conditions) | `DisplayText` + `UpperCase` per row per condition (2+ strings/row), `Pos`/`SameText` | main | **confirmed** (PERF-003) |
| H3 | Sort index delete + rebuild | `Sort.Engine.ApplyClientDataSetSorting` | every `ApplySorting` (title click, ApplyState) | index build O(R log R) inside Midas per apply, even for an unchanged spec | temp index deleted and recreated every time; `IndexFieldNames` RTTI for non-CDS | main | **confirmed** (PERF-002) |
| H4 | Export per-row string assembly | `Export.Engine.WriteCSVStream` (and TSV via it), `WriteHTMLStream`, `WriteXMLStream`, `WriteJSONStream`, `WriteSheetXML` | every export | O(R·C²·len) for CSV concatenation; 5 passes/cell HTML; 2 builders/cell XML | per-cell format + escape strings; text export retains all rows in `RowCache` | main | **confirmed** (PERF-004) |
| H5 | Server round trip per filter/sort apply | `Provider.FireDAC.ApplySQL` / `ReopenOriginal` | every filter/sort change in server/auto modes | one close → re-parse → re-open → full refetch (fmAll) per call | wrapped SQL string ~2L per call; row storage for the refetched set | main | **confirmed** (PERF-006) |
| H6 | Aggregate round trip per footer refresh | `Provider.FireDAC.FetchAggregates` | footer refresh while a server filter is active (debounce, editor commit) | one aggregate SELECT + round trip | SQL text cleared in the finally → re-parse per call | main | **confirmed** (PERF-006) |
| H7 | Paged dataset page load | `Paging.DataSet.OpenPage` (scratch dataset + atomic packet swap), `Paging.FireDAC.OpenPage` (Disconnect + RecsSkip) | page navigation, virtual-scroll seeks, AutoPageOnScroll | O(PageSize · C) packet copy + loader round trip; deep pages fetch-and-discard without OFFSET push-down | scratch CDS + packet copy per load | main | **confirmed** (PERF-007) |
| H8 | Distinct-value scan | `Filter.Popup.LoadDistinctValues` | opening the filter popup | O(R) scan + O(U log U) sort + U combo items, uncapped | `AsString` + `Trim` + `AnsiUpperCase` per row + dictionary entry per distinct value | main | **proxy only** (modal popup; replica measured) |
| H9 | Footer layout sync per paint/scroll | `FooterPanel.SyncLayout` via the controller `GridWindowProc` | every WM_PAINT/WM_SIZE/WM_HSCROLL/WM_VSCROLL/WM_WINDOWPOSCHANGED | O(1) (cached text metrics; `GetScrollBarInfo` + coordinate mapping) | none per call; invalidates only on change | main | **measured as frequency** (2 syncs per scroll step) |
| H10 | Per-cell draw work | `Vittix.DBGrid.DrawColumnCell` → controller `DoDrawColumnCell` | every painted cell | O(cell conditions) per cell; stripe decision cached per row | `Column.Field.AsString` only when cell conditions exist; `UpdateSelectionFooterSync` per cell | main | **confirmed** (paint share) |
| H11 | Auto-fit scan | `Vittix.DBGrid.AutoFitColumn` | auto-fit column/all | O(min(500, R) · C) with `TextWidth` per row | bookmark + DisableControls; `DisplayText` per row | main | **measured** (PERF-008 candidate) |
| H12 | Lookup editor snapshot | `Editors.TVittixDBGridLookupEditor.CreateEditor` | opening a lookup cell editor | O(R_l · C_l) with two `FieldByName` per row | variant/string per row; O(R_l²) array growth | main | not exercised by the benchmark (interactive modal) |
| H13 | Provider record preservation | `Provider.FireDAC.RestoreCurrentRecordKey` | every server re-query | `Locate` worst case O(R · K) over the refetched rows | variant array growth | main | measured as part of H5 |
| H14 | Controller refresh → full invalidation | `Controller.Refresh` | every aggregation refresh / sort / filter commit | O(1) + one grid invalidate + footer invalidate | none | main | **measured** (paint counters) |

---

## 8. Measured results — aggregation (2F)

Win32 Release, 5 measured iterations, 2 warm-ups, diagnostics OFF, median
microseconds (lower is better). `n/m` = NOT MEASURED for that size (see §5).

| case | 1k × 10 | 10k × 20 | 50k × 30 | 100k × 40 |
| --- | --- | --- | --- | --- |
| agg_sum_1cols | 463 | 7,026 | 48,612 | 127,391 |
| agg_sum_5cols | 709 | 9,610 | 61,721 | 163,391 |
| agg_sum_10cols | - | 17,154 | 102,291 | 232,912 |
| agg_sum_20cols | - | - | 162,347 | 462,237 |
| agg_type_count | 418 | 6,815 | 47,425 | 119,500 |
| agg_type_sum | 503 | 7,141 | 48,126 | 124,445 |
| agg_type_avg | 459 | 7,046 | 48,225 | 124,192 |
| agg_type_min | 459 | 7,471 | 48,219 | 123,683 |
| agg_type_max | 460 | 7,057 | 48,509 | 124,659 |
| agg_mixed_5cols | 615 | 9,261 | 59,337 | 148,320 |
| agg_currency | 470 | 7,060 | 48,600 | 124,395 |
| agg_bcd_sum | n/m | 6,610 | 46,125 | 122,165 |
| agg_string_min | 538 | 8,001 | 51,834 | 132,681 |
| agg_date_min | 502 | 7,380 | 50,079 | 127,594 |
| agg_with_filter | 60 | 907 | 8,434 | 25,906 |
| agg_accept_callback | 409 | 6,423 | 44,807 | 118,023 |
| agg_repeat_5x (5 scans) | 2,304 | 34,883 | 241,662 | 623,374 |
| agg_after_post | 472 | 7,366 | 49,462 | 125,127 |
| agg_after_delete | 467 | 7,097 | 48,031 | 125,127 |
| agg_after_scroll | 860 | 7,620 | 48,841 | 126,581 |
| agg_sum_net (reference) | 493 | 7,060 | 48,505 | 124,743 |

Correctness: every SUM case compared against an independent scan (exact
Currency equality); the type cases complete without error; all `OK`.
Diagnostic attribution at 50,000 rows (7 calls per case): `AggregationCalls
= 7`, `AggregationFullScans = 7`, `AggregationRowsVisited = 350,000` — one
full scan per recalculation, no caching, no reuse.

Observations:

- Cost is **linear in rows** (≈1.24 µs/row for one aggregated Currency
  column at 100k; ≈0.97 µs/row at 50k) and **sublinear in aggregated
  columns** (20 columns = 3.7× the one-column cost, because the per-row
  dataset traversal dominates).
- The type of aggregation barely matters for numeric columns (COUNT/SUM/
  AVG/MIN/MAX within 4%); string Min adds ~6% (per-row `AsString`), BCD is
  at parity with Currency (the exact Currency accumulator engages).
- With the engine's filter hook active the scan visits only accepted rows
  (25.9 ms at 100k, ~21% of the unfiltered 124 ms — matching the ~1/5
  acceptance of that filter).
- `agg_repeat_5x` is exactly 5× a single scan: there is no incremental
  path (roadmap 3.1), which is the deterministic baseline for Phase 3.
- Post/delete/scroll do not add measurable cost beyond the scan itself
  (within noise: 125.1 vs 124.7 ms at 100k).

---

## 9. Measured results — filtering (2G)

Win32 Release, 5 iterations, 2 warm-ups, diagnostics OFF. Each sample is a
full **clear + re-apply** cycle (what changing a filter through the popup
costs), including compilation and the dataset re-evaluation pass.

| case | 1k × 10 | 10k × 20 | 50k × 30 | 100k × 40 |
| --- | --- | --- | --- | --- |
| filter_numeric_single (Rate ≥ 250, ~50%) | 535 | 6,601 | 41,642 | 103,071 |
| filter_numeric_sel_1 (~1%) | 528 | 6,553 | 45,597 | 102,940 |
| filter_numeric_sel_10 (~10%) | 531 | 6,633 | 50,404 | 102,764 |
| filter_numeric_sel_90 (~90%) | 542 | 6,678 | 47,216 | 110,217 |
| filter_string_equals (Status = Paid) | 408 | 5,302 | 35,056 | 92,501 |
| filter_string_contains (CustomerName ~ Harbor) | 425 | 5,467 | 35,692 | 92,688 |
| filter_string_startswith (CustomerName ^Delta) | 439 | 5,680 | 36,753 | 93,731 |
| filter_date_range (Between, locale needle) | 778 | 9,092 | 55,690 | 126,569 |
| filter_null (Remarks is null) | n/m | 5,820 | 40,949 | 95,723 |
| filter_compound_and (3 columns, AND) | 440 | 9,529 | 55,970 | 132,855 |
| filter_compound_or (2 OR groups) | 474 | 5,555 | 31,242 | 74,439 |
| filter_repeat_apply_5x (5 re-applies) | 2,034 | 26,859 | 184,583 | 446,087 |
| filter_change_value (Paid → Overdue) | 408 | 5,361 | 37,060 | 89,657 |
| distinct_scan_replica (popup scan proxy) | 662 | 9,144 | 58,021 | 144,514 |

Correctness: every case compared its visible row count with an
independently computed predicate count (`OK (n rows)`), including the
three-condition AND and the OR-group case. The `filter_date_range` needle is
built from the **session short date format** — the engine parses dates with
the locale by design, and this machine's locale is `dd/mm/yyyy` (an ISO
needle does not parse; a genuine finding, see §14).

Observations:

- Selectivity barely changes the evaluation cost (1% vs 90% within 7%):
  the dataset evaluates **every** record per pass, the acceptance decision
  is cheap. The cost is the pass, not the matches.
- String conditions cost **less** than numeric ones here (92.5 vs 103.1 ms
  at 100k) because the numeric path parses each record's display text
  (`TryStrToFloat` twice per evaluation for the formatted display value)
  while equality uses `SameText` on the display text.
- Five re-applies cost 4.3× one cycle (446 vs 103 ms) — each re-apply is a
  full pass; the compile step is not the driver.
- The distinct-value replica costs 144.5 ms at 100k (1.45 µs/row), i.e.
  opening the filter popup on a 100k-row table performs a scan of that
  order; the component's own scan is inside the modal popup and could not be
  measured headless (proxy labelled as such).

---

## 10. Measured results — sorting (2H)

Win32 Release, 5 iterations, 2 warm-ups, diagnostics OFF. TClientDataSet
path: `DeleteIndex` + `AddIndex` + `IndexName` switch per sample.

| case | 1k × 10 | 10k × 20 | 50k × 30 | 100k × 40 |
| --- | --- | --- | --- | --- |
| sort_int_asc (RecordID) | 120 | 1,480 | 9,257 | 19,499 |
| sort_string_asc (CustomerName) | 1,418 | 20,773 | 123,832 | 280,409 |
| sort_currency_asc (NetAmount) | 204 | 2,711 | 16,933 | 38,025 |
| sort_date_asc (InvoiceDate) | 126 | 1,539 | 9,347 | 19,501 |
| sort_two_columns (Customer, RecordID) | 1,867 | 30,844 | 236,367 | 554,286 |
| sort_three_columns (Status, Customer, Net) | 3,049 | 45,637 | 276,766 | 609,369 |
| sort_desc (NetAmount desc) | 201 | 2,721 | 16,490 | 38,348 |
| sort_toggle_asc_desc | 207 | 2,699 | 16,521 | 38,132 |
| sort_repeat_5x (same spec 5×) | 7,227 | 103,385 | 629,042 | 1,395,966 |
| sort_with_filter (Net ASC, Status=Paid) | 947 | 14,789 | 107,488 | 297,772 |

Correctness: order verified by a lexicographic scan of consecutive records
for every case (all `OK`, including the two- and three-column cases and the
filtered view).

Observations:

- Integer/date/currency sorts are cheap (19.5/19.5/38 ms at 100k); **string
  sorts are 14× the integer cost** (280 ms) — Midas string comparison
  dominates.
- Multi-column sorts are multiplicative: two columns 554 ms, three columns
  609 ms at 100k — the index build re-sorts for every key.
- `sort_repeat_5x` = 1.40 s at 100k, i.e. 280 ms per identical re-apply:
  the engine deletes and rebuilds the temp index even when the sort
  specification is unchanged (PERF-002).
- Sorting a **filtered view** costs far more than the same sort unfiltered:
  NetAmount ASC takes 297.8 ms with `Status=Paid` active vs 38.0 ms
  unfiltered at 100k — consistent with the filter being re-evaluated during
  the `DeleteIndex`/`AddIndex` swap (≈2 passes + index build), i.e. the sort
  and the filter interact per apply.

---

## 11. Measured results — grid rendering and scrolling (2I)

Win32 Release, a real visible `TForm` (1200 × 760, 16 visible columns of a
30-column large dataset, 50,000 rows), 5 iterations unless noted,
diagnostics ON (counters are part of the measurement). Medians.

| case | median µs | paint calls | cell draws | footer syncs | invalidations | paint elapsed µs |
| --- | --- | --- | --- | --- | --- | --- |
| render_initial_display (1 sample) | 20,799 | 1 | 416 | 1 | 0 | 17,797 |
| render_vertical_scroll (50 × line-down) | 802,023 | 500 | 208,000 | 1,000 | 500 | 5,791,622 |
| render_horizontal_scroll (20 × arrow-right) | 313,754 | 200 | 83,200 | 200 | 210 | 2,260,914 |
| render_keyboard_nav (50 × VK_DOWN) | 792,222 | 400 | 166,400 | 400 | 408 | 4,497,941 |
| render_mouse_wheel (20 × notch) | 315,985 | 160 | 66,560 | 160 | 160 | 1,874,658 |
| render_column_resize (10 × +10/−10) | 332,462 | 160 | 66,560 | 320 | 0 | 1,824,264 |
| render_autofit_all | 131,594 | - | - | - | - | (auto-fit timer separately) |
| render_visibility_toggle (hide/show) | 26,937 | - | - | - | - | - |
| render_column_reorder (move and back) | 26,447 | - | - | - | - | - |
| render_repaint_after_data_change (Edit/Post) | 16,579 | - | - | - | - | - |
| render_frozen_columns (2 → 0) | 22,664 | - | - | - | - | - |
| render_dpi_scaling | NOT MEASURED | | | | | |

(Counters are totals over the whole sample including warm-ups and
iterations; paint elapsed is the summed time inside the grid's `Paint`
override.)

Observations:

- **Paint dominates scrolling**: vertical scroll spends 5.79 s of 8.02 s
  inside `Paint` (72%); the rest is message dispatch, footer sync and the
  pump. Each paint covers ~416 cells at ≈1.16 ms (≈2.8 µs/cell).
- One scroll step costs ~16 ms (802 ms / 50) with a full repaint; a wheel
  notch ~15.8 ms. Keyboard navigation is identical (~15.8 ms per move) —
  every cursor move triggers a full-grid invalidation.
- The footer `SyncLayout` runs **twice per scroll step** (1,000 calls for
  500 paints) and the controller's `Refresh`-driven invalidation adds one
  request per scroll notification.
- Auto-fit all columns on a 30-column dataset costs 131.6 ms (≈4.4 ms per
  visible column, capped at 500 measured rows).
- Layout-only changes (visibility, reorder, freeze) are cheap (~22-27 ms)
  compared with painting.
- DPI variants (125/150/200%) require separate Windows sessions and are NOT
  MEASURED (§14).

---

## 12. Measured results — export (2J), FireDAC/Firebird (2K), memory (2L)

### Export (large dataset: 50,000 × 30, all columns exported, memory stream)

| case | median µs | rows | notes |
| --- | --- | --- | --- |
| export_csv | 1,875,412 | 50,000 | ~37.5 µs/row, ≈26.7k rows/s |
| export_tsv | 1,900,792 | 50,000 | same writer as CSV |
| export_text | 817,849 | 50,000 | fixed-width, whole-dataset RowCache |
| export_html | 1,470,386 | 50,000 | 5 escape passes/cell |
| export_xml | 2,888,258 | 50,000 | 2 builders/cell + per-row tag sanitize |
| export_json | 2,214,139 | 50,000 | per-cell escape + per-row keys |
| export_xlsx | 3,740,877 | 50,000 | sheet XML to temp file + zip deflate |
| export_csv_filtered (Status = Paid) | 374,746 | ~10,000 | filtered view |
| export_selection_copy_100rows | 3,558 | 100 | bookmark walk |
| export_csv_file_atomic | 2,129,563 | 50,000 | staging file + `TFile.Replace` |
| export_tostring_tsv | 1,888,609 | 50,000 | build + one string copy |
| export_clipboard | NOT MEASURED | | raw clipboard write excluded |

Correctness: CSV/TSV line counts equal rows + header; HTML/XML markers
present; JSON parses; XLSX starts with a ZIP header; the filtered count
matches the filter; the selection copy is exactly 100 rows.

Observations: CSV is the cheapest (1.88 s for 1.5M cells), XLSX the most
expensive (3.74 s, compression); the filtered export scales with the rows
written, not the dataset. The atomic file path adds ≈13% over the memory
stream (disk staging + replace).

### FireDAC provider (20,000 rows; SQLite file DB / Firebird 5 isolated temp DB)

| case | SQLite median µs | Firebird median µs |
| --- | --- | --- |
| provider_connection_setup | 397 | 44,420 |
| provider_open (fmAll, SELECT *) | 49,973 | 90,259 |
| provider_filter_status (WHERE STATUS=Paid, 4,000 rows) | 15,135 | 26,640 |
| provider_sort_net (ORDER BY NET) | 23,828 | 31,267 |
| provider_filter_sort (two round trips) | 47,683 | 63,324 |
| provider_aggregate (SUM/COUNT/MAX) | 6,876 | 10,661 |
| provider_clear (ClearFilter + ClearSort) | 0 | 0 |
| provider_page_first (page size 100) | 485 | 1,692 |
| provider_page_middle | 603 | 6,011 |
| provider_page_last (page 199) | 781 | 10,377 |

FireDAC configuration (recorded per row): SQLite driver, `fmAll`, rowset 50;
Firebird 5 via the 32-bit `fbclient.dll`, `fmAll`. Correctness: the filtered
count matches 4,000; aggregates return the server COUNT.

Observations:

- Every filter/sort apply is one full close → prepare → open → **refetch**
  round trip (49-90 ms at 20k rows for the whole set); filter+sort costs
  two round trips (47.7/63.3 ms) — the provider re-queries per call.
- **Deep paging grows with page index** (Firebird 1.7 → 6.0 → 10.4 ms for
  first/middle/last page; SQLite 0.5 → 0.6 → 0.8 ms): without SQL OFFSET
  push-down, page N fetches and discards N × page-size rows. This is the
  documented FireDAC paging behavior, now measured.
- `provider_clear` is 0 µs: `ClearFilter` first (which restores the
  original SQL and drops the sort) makes the following `ClearSort` a no-op.
- Connection setup dominates Firebird single-shot operations (44 ms) but is
  once per session; SQLite's file open is 0.4 ms.
- **Firebird coverage:** executed on Win32 (32-bit client). Win64 has no
  matching client and the three Firebird integration tests skip; the
  benchmark's Firebird cases would report NOT MEASURED there (§14).

### Memory and lifecycle (medium dataset 10,000 × 20, 15 columns for cycles)

| case | median µs | memory deltas (process-wide) |
| --- | --- | --- |
| memory_lifecycle_cycles (10 full cycles: form+grid+dataset+filter+sort+aggregate+export+destroy) | 69,668 | ws 0 MB, private 0 MB, GDI 0, USER 0 |
| memory_repeated_operations (10 × filter+sort+aggregate+export on a fresh graph) | 173,786 | ws +1 MB, private 0 MB, GDI 0, USER 0 |
| memory_export_peak (20,000 × 15 CSV into memory) | 369,320 | peak WS 27 MB, delta +9 MB ws / +10 MB private (dataset included) |
| memory_leak_check | NOT MEASURED | DUnitX leak accounting covers the functional suite (0 leaked on every run); a stable working set alone is not proof |

Observations: ten full component lifecycles leave **no measurable growth**
in working set, private bytes, GDI or USER objects — the teardown paths do
not leak per cycle at this scale. The export peak is dominated by the
dataset itself (≈17 MB) plus the output stream; the export writer's own
transient growth is bounded by one row (XLSX) or the whole row cache (text).
Longer cycles and larger datasets would be needed to detect slow leaks; the
authoritative leak oracle remains DUnitX (0 leaked).

---

## 13. Instrumentation overhead (2N)

Same scenarios, separate process runs (`--diag=off` vs `--diag=on`),
medium dataset, 7 iterations, median µs:

| case | off | on | delta |
| --- | --- | --- | --- |
| agg_sum_net | 6,960 | 7,167 | +3.0% |
| agg_mixed_5cols | 9,131 | 9,263 | +1.4% |
| agg_repeat_5x | 35,004 | 35,372 | +1.1% |
| filter_numeric_single | 6,564 | 6,719 | +2.4% |
| filter_string_contains | 5,813 | 5,716 | −1.7% (noise) |
| distinct_scan_replica | 8,995 | 8,988 | −0.1% (noise) |
| sort_int_asc | 1,468 | 1,458 | −0.7% (noise) |
| sort_string_asc | 20,644 | 20,522 | −0.6% (noise) |

Interpretation: the enabled path adds **1–3% on the scan-heavy aggregation
cases** (one guarded counter per visited row plus the timer scope) and stays
inside the noise band (±2%) for filter/sort cases where the per-row work
dominates. The disabled path performs no allocations, no timing calls and no
logging — it is a single branch and one local increment per row, which is
consistent with the ±2% noise floor of the pairwise runs. No coarser scope
was needed.

---

## 14. Bottleneck ranking (2Q)

Confirmed bottlenecks, ranked by user-visible impact × frequency ×
scaling × main-thread blocking, with complexity/risk estimates. Every
number below is measured on this machine (Win32 Release, large/very large
datasets).

| ID | Bottleneck | Evidence (measured) | Root cause / hypothesis | Proposed optimization (Phase 3, not implemented) | Est. benefit | Risk |
| --- | --- | --- | --- | --- | --- | --- |
| PERF-001 | **Aggregation full scan per recalculation** | ≈1.0-1.25 µs/row — 48.6 ms at 50k, 124 ms at 100k for one column; 462 ms for 20 columns at 100k; 7 scans per 7 recalcs (350k rows visited); fires after every record change (100 ms debounce), sort, filter and editor commit | No incremental path; every recalculation walks the whole view with `Next` and typed field reads; bookmark + DisableControls per scan | Incremental Count/Sum/Min/Max deltas on committed mutations (roadmap 3.1 design), full-scan fallback on filter/sort/layout change | Estimate: full-scan cost removed for record edits; 20-column footer refresh from 462 ms to delta cost (<1 ms typical) | High — needs the committed-mutation adapter; correctness risk is why it was deferred |
| PERF-002 | **Sort index rebuild per apply (even unchanged)** | 280 ms string / 19.5 ms int at 100k; 554-609 ms for 2-3 columns; 280 ms per identical re-apply (sort_repeat_5x 1.40 s); 297.8 ms for the same currency sort over a filtered view vs 38.0 ms unfiltered | `DeleteIndex` + `AddIndex` + `IndexName` switch on every `ApplySorting`; the sort spec is not compared with the active one; an active filter is re-evaluated during the index swap | Skip the rebuild when the column spec equals the active index; keep the temp index alive across applies; optionally use `IndexFieldNames` directly for single-column int/date sorts | Estimate: unchanged re-apply → microseconds (removes ~280 ms); repeated toggles halve | Low — same spec short-circuit is easy to verify |
| PERF-003 | **Filter pass cost per apply** | 92-110 ms at 100k rows for one condition regardless of selectivity; 133 ms for 3-condition AND; 446 ms for five re-applies | Every apply re-evaluates all rows; per row `DisplayText` + `UpperCase` (2+ string allocations per condition) and a `TryStrToFloat` pair for numeric text | Typed fast path for numeric/date fields (compare `AsFloat`/`AsDateTime` without display-text formatting); cache the folded display text per record when several conditions share it | Estimate: 30-60% of the per-row cost on numeric/date conditions | Medium — semantics (display-text matching for formatted numbers) must be preserved |
| PERF-004 | **Export per-row string assembly** | CSV 1.88 s / 50k×30 (37.5 µs/row); XML 2.89 s; XLSX 3.74 s; text 0.82 s | Per-cell `Format`/escape allocations plus `Line := Line + ...` concatenation (O(C²) copying per row); XML re-sanitizes the tag per row; XLSX rebuilds cell references per cell | Per-row `TStringBuilder` (or a reusable buffer) for CSV/HTML/XML/JSON; cache sanitized field names per column; precompute cell reference prefixes per column | Estimate: 20-40% on CSV/HTML/XML (allocation + copying bound) | Low — formatting must stay byte-identical (golden-output tests exist) |
| PERF-005 | **Paint-bound scrolling** | 802 ms per 50 scroll steps (~16 ms/step); 72% inside `Paint`; 416 cells painted ≈1.16 ms per pass; every cursor move invalidates the full grid | Full-grid invalidate per navigation; no partial-row painting; per-cell controller work | Invalidate only the shifted row band for vertical scrolls; per-row `InvalidateRect` for cursor moves; keep footer sync off the paint path | Estimate: 2-4× scroll responsiveness (paint share × reduced area) | High — VCL internals; must not break frozen columns/selection stripe/DPI |
| PERF-006 | **Server round trip per apply** | SQLite 15 ms filter / 24 ms sort / 48 ms combined at 20k rows; Firebird 27/31/63 ms; open 50-90 ms | One full close → re-parse → open → refetch per filter/sort apply; filter+sort performs two round trips; aggregates re-parse their SQL per refresh (SQL text cleared in the finally) | Coalesce filter+sort into one re-query; keep the aggregate command prepared (don't clear `SQL.Text`); optional `FetchOptions` tuning | Estimate: combined apply halved; aggregate round trip -30-50% | Medium — provider contract, FireDAC state restoration |
| PERF-007 | **Paged dataset page loads** | Firebird first/middle/last 1.7/6.0/10.4 ms; packet swap per load; deep pages fetch-and-discard | `RecsSkip` without server OFFSET push-down; scratch CDS + full packet copy per page | Push OFFSET/FETCH into SQL where the dialect supports it; reuse the scratch dataset; keep the page packet on the pager side | Estimate: deep page cost flat instead of O(page index) | Medium — dialect-specific SQL |
| PERF-008 | **Auto-fit scan** | 131.6 ms for 30 columns (500-row cap each) | `TextWidth` per row per column, 500 rows each | Sample fewer rows (e.g. 100) or measure the widest display string once per column | Estimate: 5× faster auto-fit-all | Low — cosmetic accuracy trade-off |

Explicitly **not** confirmed as bottlenecks (measured): the footer layout
sync itself (cached metrics, O(1) per call — the cost is its frequency, not
its work), the stripe cache (per-row decision, no per-cell `RecNo`),
bookmark save/restore in scans (included in the aggregation numbers, not
separable, no anomaly), and selection copy (3.6 µs/row).

**Suspected but not measured:** the modal filter popup's distinct-value
scan (proxy: 144.5 ms at 100k), the lookup editor snapshot (modal), per-cell
selection-aggregate sync inside `DoDrawColumnCell` (included in paint), and
the `RestoreCurrentRecordKey` `Locate` (included in provider numbers).

---

## 15. Performance regression strategy (2P)

- **Functional tests stay independent.** No wall-clock assertions. The only
  timing in the suite is a generous 60 s bound in the existing
  faster-than-client provider test.
- **Deterministic operation-count checks are allowed** in ordinary tests:
  the two Phase 2C tests pin `AggregationFullScans`/`RowsVisited` and the
  filter evaluation/accepted counts — these are machine-independent and
  catch caching/short-circuit regressions without timing.
- **Wall-clock comparisons remain separate.** They live in
  `benchmarks\VittixDBGridBenchmarks` and are opt-in; the comparison
  procedure is documented in `benchmarks\README.md` (keyed join on scenario
  + case + configuration; same machine/session/build; deltas below ~10% are
  noise on a shared desktop).
- **Machine-dependent thresholds must be configurable** and only in the
  benchmark tooling; no threshold is committed for CI.
- **Phase 3 and later** must run the benchmark suite before and after every
  optimization with identical options and record the pair; the reference
  baseline is the stored result set from this phase. No change is accepted
  on inspection alone.

---

## 16. Deferred findings and remaining limitations

- **Firebird on Win64** is NOT MEASURED (no 64-bit `fbclient.dll` on this
  machine); Win32 Firebird and SQLite were executed.
- **DPI variations** (125/150/200%) are NOT MEASURED — they need separate
  Windows sessions; only the session DPI is recorded.
- **Clipboard export** is NOT MEASURED (process-global clipboard contention
  in headless sessions); `ExportToString` covers the build path.
- **Distinct-value popup scan** is measured by a labelled replica; the
  component's own scan lives inside the modal popup.
- **p95** requires ≥ 20 iterations and is not reported by the five-sample
  matrix runs; the tool supports it (`--iterations=20`).
- **Date-filter locale dependency** (found while benchmarking): the engine
  parses filter needles with the session locale, so an ISO `yyyy-mm-dd`
  needle does not parse on a `dd/mm/yyyy` machine — the benchmark builds
  the needle with `DateToStr`. This is existing, documented behavior
  (`TryParseDateText`), not a Phase 2 defect, but it is a usability finding
  worth a Phase 3 note.
- **Cold-start numbers** are not separated; every scenario warms up first.
- **Stress size (1,000,000 × 40)** is implemented but not part of the
  default matrix; generation and sort cases would dominate a run.
- The `AggregationCalls` counter counts recalculation invocations that pass
  the entry guards; `FilterElapsed` covers the `Filtered` toggle window,
  not compilation (stated in the unit's comments).
- **Declined provider applies**: `provider_clear` measured 0 µs because
  `ClearFilter` drops the sort state first; the individual clear cost is not
  separable with the current provider API.

---

## 17. Recommended Phase 3 priorities

1. **PERF-002 sort short-circuit** — smallest change, largest single win on
   repeated header clicks (280 ms → µs on unchanged specs at 100k).
2. **PERF-004 export row buffering** — mechanical, golden-output safe,
   20-40% on the dominant formats.
3. **PERF-003 typed filter fast path** — medium risk, 30-60% of filter cost
   on numeric/date conditions; keep display-text fallback semantics.
4. **PERF-001 incremental aggregation** — the roadmap 3.1 design; the
   largest user-visible win (footer refresh after edits) but the highest
   correctness risk; needs the committed-mutation adapter and full-scan
   fallback.
5. **PERF-006/007 provider coalescing and OFFSET push-down** — server-mode
   responsiveness and flat deep paging.
6. **PERF-005 partial repaint** — highest risk (VCL internals); only with a
   dedicated rendering design and the visible-window benchmark as the gate.

Each item must be measured with this suite before/after, on the same
machine/session, and recorded against the stored baseline.

---

## 18. Build, suite and benchmark verification (this phase)

| Verification | Result |
| --- | --- |
| Suite Win32 Debug / Release, Win64 Debug / Release | **557 found / 555 passed / 2 ignored / 0 failed / 0 errored / 0 leaked** on all four |
| Packages R / FD / D, Win32 + Win64 Release | built (§13 log) |
| Benchmark app Win32 Release | built; full matrix executed (338 result rows) |
| Benchmark app Win64 Release | built; core scenarios executed (results in §19) |
| FireDAC SQLite coverage | executed (all provider cases OK) |
| Firebird 5 coverage | Win32 executed (isolated temp DB); Win64 NOT MEASURED (no 64-bit client) |

### 19. Win32 vs Win64 (release, large dataset, diagnostics ON)

Win64 results are recorded in `benchmarks\results\` with
`"platform": "Win64"`. Representative medians (large dataset, 5
iterations, diagnostics ON, Win64 render cases use 5 iterations):

| case | Win32 median µs | Win64 median µs | ratio W64/W32 |
| --- | --- | --- | --- |
| agg_sum_net | 48,505 | 48,233 | 0.99 |
| agg_sum_20cols | 162,347 | 137,199 | 0.85 |
| agg_type_count | 47,425 | 50,140 | 1.06 |
| filter_numeric_single | 41,642 | 52,296 | 1.26 |
| filter_string_equals | 35,056 | 45,622 | 1.30 |
| filter_compound_and | 55,970 | 67,481 | 1.21 |
| sort_int_asc | 9,257 | 12,839 | 1.39 |
| sort_string_asc | 123,832 | 133,159 | 1.08 |
| sort_with_filter | 107,488 | 146,771 | 1.37 |
| export_csv | 1,875,412 | 2,197,227 | 1.17 |
| export_xlsx | 3,740,877 | 3,587,904 | 0.96 |
| provider_open_sqlite | 49,973 | 46,336 | 0.93 |
| provider_sort_net_sqlite | 23,828 | 17,205 | 0.72 |
| render_autofit_all | 131,594 | 178,846 | 1.36 |

Interpretation: aggregation is platform-neutral (the scan is memory-bound);
the filter and sort passes run 20-39% slower on Win64 (more per-row string
work and Midas index building); export is 5-31% slower except XLSX (deflate
dominates); the SQLite provider is consistently **faster** on Win64
(-7..-41%), and auto-fit is 36% slower. The benchmark is a 32-bit process
on Win32 and a 64-bit process on Win64; the difference is recorded, not
interpreted as a product defect.

---

## 20. What changed in the product (Phase 2 summary)

- New unit `Vittix.DBGrid.Diagnostics.pas` (runtime package) — internal,
  opt-in, no published surface.
- Instrumentation call sites in aggregation/filter/sort engines, the
  controller, the grid, the footer, the export engine, the filter popup, the
  FireDAC provider and both paging units (guarded increments and timing
  scopes only; no behavioral change).
- Two new regression tests for the RTL free-notification semantics (Phase
  2A) and seven diagnostics tests (Phase 2C).
- New `benchmarks\` application (own project, own build output), the
  benchmark README, this document, CHANGELOG and ROADMAP entries.
- Documentation corrections for the Phase 1/1.1 audit statements (LargeInt
  oracle, free-notification mechanism, integration-skip reporting).

No aggregation algorithm, filter engine, sort engine, rendering or export
formatting was changed. No public or published API changed. No DFM or layout
schema changed.
