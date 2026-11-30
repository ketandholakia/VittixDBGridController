# Phase 1 — Core Stability and Lifecycle Safety Audit

**Date:** 2026-11-30
**Scope:** Core stability, correctness, resource ownership, lifecycle safety.
No new features; no aggregation redesign; no public API changes.

## 1. Baseline

| Item | Value |
| --- | --- |
| Initial commit | `ae1e57cd503d944faed1a97b01ffc6a27572f857` (chore(release): mark 2.2.0 in the changelog and installer fallback) |
| Working tree at start | clean |
| Baseline test suite | 524 tests found, 522 passed, 2 ignored, 0 failed, 0 errored, 0 leaked |
| Compiler | Delphi 12 Athens (dcc32/dcc64 36.0), Studio 23.0 |
| Baseline warnings | 4 pre-existing (H2077 `Vittix.DBGrid.pas:701`, H2443 `Vittix.DBGrid.pas:1380`, H2164 `Vittix.DBGrid.pas:1803` unused `ColIndex`, W1012 `Vittix.DBGrid.FooterPanel.pas:261` subrange) |

Pre-existing failures: none. All failures found during the phase are new
findings, verified against the current implementation before any fix.

## 2. Source units reviewed

All units in `source/` were read for the patterns in scope. Deep review
(full read or all call sites inspected):

- `Vittix.DBGrid.Controller.pas` (lifecycle, notification, engines, server
  aggregates, incremental search scan, debounce timer, WindowProc hook)
- `Vittix.DBGrid.Export.Engine.pas` (all iteration entry points, atomic
  file writer, clipboard copy, XLSX writer, progress/cancel)
- `Vittix.DBGrid.Aggregation.Engine.pas` (Recalculate, accumulators)
- `Vittix.DBGrid.Filter.Engine.pas` (Apply/ClearFilter, OnFilterRecord
  hook, field cache, AcceptCurrentRecord)
- `Vittix.DBGrid.Sort.Engine.pas` (IndexFieldNames, CDS temp index, index
  state capture/restore)
- `Vittix.DBGrid.FooterPanel.pas` (selection aggregates, Attach/SyncLayout)
- `Vittix.DBGrid.pas` (grid lifecycle, auto-fit, data source guards)
- `Vittix.DBGrid.Filter.Popup.pas` (distinct-value scan)
- `Vittix.DBGrid.Editors.pas` (lookup snapshot scan)
- `Vittix.DBGrid.Paging.DataSet.pas` (OpenPage atomic packet swap)
- `Vittix.DBGrid.Paging.Controls.pas`, `Paging.FireDAC.pas`,
  `Paging.DataSet.Controls.pas` (notification symmetry)
- `Vittix.DBGrid.Provider.FireDAC.pas` (teardown swallows, re-query paths)
- `Vittix.DBGrid.ColumnInfo.pas` (TVittixAggregation record, GetValue)

Framework behavior was verified against the shipped VCL/FireDAC sources
(`Data.DB.pas` `BookmarkAvailable`/`GetBookmark`/`SetFiltered`,
`Vcl.DBGrids.pas` `TBookmarkList`, `FireDAC.Comp.DataSet.pas`
`SetFiltered`/`SafeFilteringUpdated`/`DoFilteringUpdated`) rather than
assumed.

## 3. Findings

Severity: **Critical** = data loss/corruption or crash in normal use;
**High** = wrong results or broken state in realistic scenarios; **Medium**
= leak/AV in edge scenarios; **Low** = defensive hardening.

| ID | Severity | Status | Summary |
| --- | --- | --- | --- |
| P1-001 | High | FIXED | Export filter restore gated on bookmark presence |
| P1-002 | High | FIXED | Failed export cleanup can skip `EnableControls` |
| P1-003 | High | FIXED | Empty dataset: `Filtered` never restored after export |
| P1-004 | Medium | FIXED | Stale selection bookmarks fail `BuildCopyText` |
| P1-005 | Medium | FIXED | Stale selection bookmarks fail footer aggregation walk |
| P1-006 | Low | FIXED | Auto-fit bookmark release not exception-safe |
| P1-007 | High | FIXED | Dataset death detaches the data link permanently |
| P1-008 | Medium | FIXED | `CreateEngines` partial-initialization leak |
| P1-009 | Medium | FIXED | Aggregation scan walks a dataset deactivated mid-scan |
| P1-010 | High | FIXED | Server BCD aggregates lose exact Currency accumulator |
| P1-011 | High | FIXED | Server date Min/Max return float serials |
| P1-012 | Low | FIXED | Server aggregates map non-aggregatable types to floats |
| P1-013 | Medium | FIXED | Exporter leaves dangling free notification |
| P1-014 | Medium | FIXED | FireDAC pager bar leaves dangling free notification |

### P1-001 / P1-003 — Export filter restoration depended on bookmark availability (High)

`TVittixDBGridExporter.EndExportIteration`
(`Vittix.DBGrid.Export.Engine.pas:858-876` at the baseline commit) began
with `if not Assigned(FDataSet) or not Assigned(ABookmark) then Exit;`.

Verified root cause: `TDataSet.BookmarkAvailable` returns False on an empty
dataset (`Data.DB.pas:14880-14885`: `State in [dsBrowse...] and not IsEmpty
and ...`), so `TDataSet.GetBookmark` returns **nil** there. With
`ExportFilteredOnly = False` and an active filter, `BeginExportIteration`
toggles `Filtered := False`; `EndExportIteration` then early-exited on the
nil bookmark and **never restored `Filtered := True`**. The dataset stayed
unfiltered after a successful export — on an accounting grid this silently
widens the visible rows. The same early exit also skipped bookmark release
for the theoretical case of a non-base `FreeBookmark` override.

Fix: the `Filtered` restore is decoupled from the bookmark; `GotoBookmark`
runs only for a non-nil bookmark on an active dataset (the old path relied
on `EDatabaseError` + a `First` fallback raise chain); `FreeBookmark` runs
in a `finally` (`Vittix.DBGrid.Export.Engine.pas`, `EndExportIteration`).

Regression tests (all fail on the baseline code):
`TVittixExportFilteredOnlyTests.EmptyDataset_FilterActive_ExportAll_RestoresFiltered`,
`EmptyDataset_FilterActive_ExportAll_PositionStaysValid`,
`TVittixExportEngineTests.ExportFromEmptyDatasetWithAppFilterRestoresFiltered`.

### P1-002 — A failed cleanup skipped `EnableControls` (High)

All six `BeginExportIteration` call sites (CSV, Text, HTML, XML, JSON in
`TVittixDBGridExporter`, worksheet XML in `TVittixExcelExporter`) had:

```pascal
finally
  EndExportIteration(Bookmark, FilteredToggledOff);
  FDataset.EnableControls;
end;
```

A raise inside `EndExportIteration` (e.g. the `Filtered := True` restore)
skipped `EnableControls`, leaving the dataset with controls disabled
(frozen grid, no repaints). Verified that `TDataSet.SetFiltered` itself is
a plain store in `Data.DB.pas:15065-15069`, but FireDAC's
`SafeFilteringUpdated` (`FireDAC.Comp.DataSet.pas:7307-7315`) refreshes
eagerly, re-raises, and even resets `Filtered` — a raising filter handler
there is realistic. All six sites now nest the restore and `EnableControls`
in separate `finally` blocks, and `EndExportIteration` releases the bookmark
in its own `finally`.

Regression test: `TVittixExportEngineTests.ExportFilterRestoreFailureStillReEnablesControls`
uses a `THostileRestoreDataSet` overriding the public virtual
`TDataSet.SetFiltered` to raise exactly once on the restore assignment —
deterministic, no dependence on eager filter evaluation (MIDAS/FireDAC
re-filter lazily; verified empirically — the CDS `OnFilterRecord` injection
attempt did not fire during the restore pass).

### P1-004 / P1-005 — Stale selection bookmarks failed the copy / footer walks (Medium)

`BuildCopyText` (`Vittix.DBGrid.Export.Engine.pas`) and the footer
selection-aggregate walk (`Vittix.DBGrid.FooterPanel.pas`,
`UpdateSelectionAggregates`) called `GotoBookmark(SelectedRows.Items[i])`
unchecked. `SelectedRows` can hold stale entries after row deletion or a
paging page reload (the scenario class hardened for deletes in 2.2.0);
a stale entry raised mid-walk, failing the whole copy or the footer refresh.
Both now skip entries where `BookmarkValid` is False — the same validity
oracle the 2.2.0 delete path (`SelectionHasStaleEntries`) uses.

Not automatable end-to-end: `TBookmarkList` has no public way to inject a
stale bookmark (`Vcl.DBGrids.pas:278-308`), and CDS delete scenarios may be
auto-pruned by the VCL. The guard is symmetric with the tested delete path.

### P1-006 — Auto-fit bookmark release not exception-safe (Low)

`TVittixDBGrid` auto-fit (`Vittix.DBGrid.pas` ~908-915) restored the cursor
and freed the bookmark without a nested `try/finally`; a raising
`GotoBookmark` skipped `FreeBookmark`. Harmless for base datasets (modern
`TDataSet.FreeBookmark` is a no-op — `Data.DB.pas:14897-14900`), unsafe for
descendants that allocate. Now nested.

### P1-007 — Dataset death left the controller permanently deaf (High)

`TVittixDBGridController.Notification` routed `opRemove` of the watched
dataset to `UnhookDataSource`, which sets `FDataLink.DataSource := nil` —
detaching the controller's data link from the grid's data source. After a
dataset was destroyed while attached (owner frees the dataset first), a
later `DataSource.DataSet := NewDataset` produced **no** notification to the
controller: no engines were rebuilt, leaving the grid unsorted, unfiltered
and aggregation-less until the data source object itself was replaced or the
grid recreated. The existing
`DatasetCanBeReplacedWhileGridIsAttached` test only covered swapping while
both datasets were alive; the destroyed-first case was untested and broken.

Fix: the `opRemove(FDataset)` branch clears only the watched pointer and its
free notification; the data link stays registered with the grid's data
source so the replacement flows through the normal
`DataSetChanged`/`ActiveChanged` rebuild (`Vittix.DBGrid.Controller.pas`,
`Notification`).

Regression tests: `TVittixControllerRegressionTests.ActiveDatasetCanBeDestroyedWhileAttached`
(engines torn down on destruction, fresh dataset rebuilds them — fails on
baseline code) and `PendingAggregationTimerDiesWithController`.

### P1-008 — `CreateEngines` partial-initialization leak (Medium)

`TVittixDBGridController.CreateEngines` created sort, filter and aggregation
engines sequentially and set `FEnginesCreated := True` last, with no
exception protection. A raise after the first engine existed left
`FSortEngine` assigned with `FEnginesCreated = False`; the next
`CreateEngines` call overwrote the pointer, leaking the first instances and
leaving stale anonymous-method callbacks behind. Initialization is now
all-or-nothing: any failure runs `DestroyEngines` and re-raises
(`Vittix.DBGrid.Controller.pas`, `CreateEngines`). `DestroyEngines` is safe
here because `FFooterPanel` non-nil implies engines created (verified
against `SetShowFooter` and the destruction paths).

No deterministic reproduction: the engine constructors do not raise in
practice; the fix is verified by inspection and by the suite staying green
(the failure path shares `DestroyEngines` with the tested teardown routes).

### P1-009 — Aggregation scan against a dataset deactivated mid-scan (Medium)

`TVittixDBGridAggregationEngine.Recalculate` looped `while not
FDataSet.Eof` and restored its bookmark without an activity check. A dataset
event handler firing during traversal (`OnCalcFields` on `Next`) can
deactivate the dataset mid-scan; the loop then walked a dead cursor
(`Next` raises on a closed dataset) and the cleanup called `GotoBookmark`
on a closed dataset. The scan loop and the bookmark restore now check
`FDataSet.Active`.

Not automatable deterministically: closing a dataset from inside its own
`OnCalcFields` during a fetch is undefined VCL re-entrancy (unsafe to rely
on in a test). The guard is defensive hardening; the exception-during-scan
cleanup is covered by
`ExceptionInAcceptCallbackKeepsEngineAndDatasetUsable`, and the
disable-controls nesting preservation by
`RecalculatePreservesExternalDisableCount`.

### P1-010 / P1-011 / P1-012 — Server aggregation type mapping diverged from the client baseline (High/High/Low)

`TVittixDBGridController.ServerAggregateRefresh`
(`Vittix.DBGrid.Controller.pas:2774-2890` at the baseline commit) mapped
every field type outside its integer/currency/string branches into a
generic float accumulator. Verified against the client engine baseline
(`Aggregation.Engine.pas` `AggregateField`, `ColumnInfo.pas` `GetValue`):

- **P1-010:** `ftBCD`/`ftFMTBcd` SUM/MIN/MAX went through `Double`. The
  client accumulates BCD exactly in Currency while values fit
  (`MAX_CURRENCY` bound, `HasBCD`/`SumBCD`). Server BCD sums lost that
  exactness (finance-relevant). Fix: `HasBCD`/`SumBCD`/`MinBCD`/`MaxBCD`
  with the same Currency-range bound; AVG keeps the float multiply-back
  (display rounds to two decimals; a Currency round-trip would only add a
  second rounding).
- **P1-011:** `ftDate`/`ftTime`/`ftDateTime`/`ftTimeStamp` MIN/MAX landed
  in the float branch; `TVittixAggregation.GetValue` prefers `HasFloat`
  over `HasDate` (`ColumnInfo.pas:382-398`), so the footer printed a float
  serial instead of a date. Fix: `HasDate`/`MinDate`/`MaxDate`; SUM/AVG on
  dates stay unset (Null) exactly like the client, which accumulates
  nothing for them.
- **P1-012:** types the client ignores (boolean, blobs) produced
  meaningless float conversions server-side. The catch-all float branch is
  narrowed to `ftFloat`/`ftSingle`/`ftExtended`; everything else stays Null.

Regression test: `TVittixProviderFireDACTests.ServerBCDAndDateAggregatesMatchClient`
pins the FireDAC mapping preconditions (`DECIMAL` → `ftBCD`, `DATE` →
`ftDate`, verified empirically), compares server SUM/MIN against the exact
client scan and asserts the server date Min keeps `varType = varDate`.

### P1-013 / P1-014 — Dangling free notifications after destruction (Medium)

`TVittixDBGridExporter` registered `FreeNotification` on the grid and the
dataset but did not remove them in its destructor; freeing the exporter
before its grid (the normal order for ad-hoc exporters) left a dangling
entry that broadcasts `opRemove` into freed exporter memory when the grid
or dataset is destroyed later. `TVittixFireDACPagerBar` had the same
asymmetry toward its caller-owned pager. Both now deregister in their
destructors, matching `TVittixFireDACPager.Destroy`
(`Paging.FireDAC.pas:64-74`) and `TVittixPagedDataSetBar`
(`Paging.DataSet.Controls.pas:151-180`), which already did this correctly.

**Phase 2A reconciliation (2026-11-30): the deregistration is kept, but the
claimed defect mechanism was inaccurate.** Verified against the installed
Delphi 12 RTL and empirically (probe programs, see
`PHASE_1_1_VERIFICATION_GATE.md` §4): `TComponent.RemoveFreeNotifications`
runs in the dying component's own `Destroy`, broadcasts `opRemove` to every
watcher, and the notified survivor's base `TComponent.Notification`
removes the **mutual** entry from both lists — in **both death orders**.
With standard VCL survivors (the grid chain calls `inherited`, `TDataSet`
has no `Notification` override at all, and every Vittix override calls
`inherited` first), no dangling entry can survive the exporter's or pager
bar's destruction. What the destructor-side deregistration actually
guards against is a survivor whose `Notification` override does not call
`inherited`: there the dying watcher's `RemoveFreeNotifications` cannot
shrink its list and loops forever (demonstrated under a watchdog). The
classification therefore changes from "confirmed defect fixed" to
"defensive hardening kept" — behavior-preserving, matching the VCL's own
`TColumn.Destroy` deregistration pattern (`Vcl.DBGrids.pas:1654`).

Regression test: `TVittixExportEngineTests.ExporterFreedBeforeGridDeregistersNotifications`.

## 4. Rejected preliminary findings

| Preliminary claim | Verdict | Evidence |
| --- | --- | --- |
| "Cleanup pattern defect in `Aggregation.Engine.Recalculate`" (previously identified) | **NOT A DEFECT** | Already nested try/finally: bookmark restore inside an inner `try/finally` with `FreeBookmark`, balanced `DisableControls`/`EnableControls`, `GetBookmark` guarded by `IsEmpty`, accumulators written back only on success. New callback-exception and nesting tests confirm the behavior. |
| "WindowProc lifecycle concern in `Controller.pas`" (previously identified) | **NOT A DEFECT** | `HookGrid` installs only when `HandleAllocated` and `FOldWindowProc` unassigned (no self-chaining); `UnhookGrid` restores only when the current chain is ours (`TMethod` identity), documented limitation for later foreign hooks; handle recreation keeps the `WindowProc` property and `InstallWindowProc` re-guards; grid `BeforeDestruction` detaches before any destruction message reaches the hook. Existing tests cover both external-hook orders (`UnusedFixedRowsMessageReachesApplication`, `UnhookPreservesReplacementWindowProc`) and recreation (`GridCanRecreateWindowHandleWhileAttached`). |
| Bare `except end` swallows are hazards | **NOT A DEFECT (scoped)** | The remaining swallows are best-effort teardown/restore paths with documented intent: provider query restore in `TVittixFireDACProvider` teardown, incremental-search bookmark restore (`Controller.pas:1709`), export position fallback. State-machine swallows (the destructive kind) were already eliminated by the October 2026 review (items 5-11). |
| Engine `FDataSet` staleness after dataset destruction | **NOT REPRODUCIBLE** | Engines are created only for active datasets and destroyed during datalink deactivation, which happens inside `TDataSet.Destroy` while the object is still valid (verified flow; roadmap Item 4). With P1-007 fixed, the `opRemove` path no longer detaches the datalink, so the sequence cannot skip the deactivation teardown. |
| Bookmark "leaks" (missing `FreeBookmark`) | **NOT A DEFECT** for base `TDataSet` | Modern `TDataSet.FreeBookmark` is a no-op (`Data.DB.pas:14897-14900`); hardening kept where structure was wrong (P1-001, P1-006). |

## 5. Implemented changes (commits)

| Commit | Phase | Content |
| --- | --- | --- |
| `4874bef` | 1A/1D | Export dataset state restoration (`EndExportIteration`, 6 call sites, `BuildCopyText`) + 8 tests |
| `64480cc` | 1A | Footer/grid selection-walk bookmark guards |
| `2e8b196` | 1B/1E | Controller notification lifecycle (`opRemove` fix), `CreateEngines` all-or-nothing + 2 tests |
| `b99b99a` | 1F | Aggregation scan deactivation guard + 2 tests |
| `5a43078` | 1G | Server aggregation type mapping + 1 test |
| `f3a16c1` | 1H | Free-notification deregistration (exporter, pager bar) + 1 test |

Modified source units: `Vittix.DBGrid.Export.Engine.pas`,
`Vittix.DBGrid.pas`, `Vittix.DBGrid.FooterPanel.pas`,
`Vittix.DBGrid.Controller.pas`, `Vittix.DBGrid.Aggregation.Engine.pas`,
`Vittix.DBGrid.Paging.Controls.pas`.
Public/published API unchanged: no property, event signature, or enum
ordinal touched; no DFM-streaming surface changed (`EndExportIteration`
and `SetFiltered` overrides are non-public; the pager-bar destructor is
additive).

## 6. New regression tests

1. `ExportRestoreFailureStillReEnablesControls` → replaced by
   `ExportFilterRestoreFailureStillReEnablesControls` (hostile
   `SetFiltered` double; deterministic)
2. `ExportFromEmptyDatasetWithAppFilterRestoresFiltered`
3. `EmptyDataset_FilterActive_ExportAll_RestoresFiltered`
4. `EmptyDataset_FilterActive_ExportAll_PositionStaysValid`
5. `ExporterFreedBeforeGridDeregistersNotifications`
6. `ActiveDatasetCanBeDestroyedWhileAttached`
7. `PendingAggregationTimerDiesWithController`
8. `ExceptionInAcceptCallbackKeepsEngineAndDatasetUsable`
9. `RecalculatePreservesExternalDisableCount`
10. `ServerBCDAndDateAggregatesMatchClient`

Test counts: baseline 524 found / 522 passed / 2 ignored / 0 failed →
final **535 found / 533 passed / 2 ignored / 0 failed / 0 errored /
0 leaked** (11 new tests, 1 interim test replaced during development).
`ReportMemoryLeaksOnShutdown`-adjacent leak accounting is provided by
DUnitX (`Tests Leaked : 0` in every run).

## 7. Build and test results

Delphi 12 Athens (36.0), Studio 23.0, self-hosted Windows.

| Target | Build | Suite |
| --- | --- | --- |
| Tests Win32 Debug (`tests\build-tests.bat`) | OK | 535 / 533 / 2 ignored / 0 failed |
| Tests Win32 Release | OK | 535 / 533 / 2 ignored / 0 failed |
| Tests Win64 Debug | OK | 535 / 533 / 2 ignored / 0 failed |
| Tests Win64 Release | OK | 535 / 533 / 2 ignored / 0 failed |
| Runtime package `VittixDBGridControllerR` Win32 | OK | — |
| Design package `VittixDBGridControllerD` Win32 | OK | — |
| FireDAC package `VittixDBGridControllerFD` Win32 | OK | — |
| Runtime/Design/FireDAC packages Win64 | OK | — |

Compiler warnings: no new warnings or hints introduced; the four
pre-existing baseline warnings are unchanged.

Environment note: `tests\src\*.dcu` and `source\*.dcu` are in-tree build
artifacts (gitignored); switching platforms requires deleting them first,
otherwise dcc reports `F2048 Bad unit format` for the other architecture.
CI builds each platform from a clean checkout and is unaffected.

## 8. Compatibility assessment

- Public/published API: unchanged. `SetGrid`/`SetDataSource`/`Active`
  semantics unchanged. No enum ordinals, event signatures, or property
  types modified.
- DFM compatibility: unchanged; no new streamed properties.
- Saved layouts/filters: untouched code paths (`Layout.pas`,
  `FilterSets.pas` were not modified).
- Export formats: CSV/TSV/Text/HTML/XML/JSON/XLSX/Clipboard behavior
  preserved; only cleanup ordering and the empty-dataset filter restore
  changed (previously broken).
- Aggregation: client engine untouched except the mid-scan deactivation
  guard; server aggregates now match the client baseline more closely
  (exact BCD sums, date values, Null for non-aggregatable types — the
  latter is a deliberate behavior change from "meaningless float" to
  "Null", aligned with the documented client baseline).
- FireDAC integration: `FQuery.DataSource` untouched in provider teardown
  (master-detail preservation from 2.2.0 retained).

## 9. Known limitations

- The four pre-existing compiler hints/warnings (Section 1) were left
  untouched to avoid unrelated changes.
- The Win64/Win32 in-tree DCU interaction is an environment quirk, not a
  product defect; a build layout with per-platform output directories
  would remove the manual clean step (candidate for a later phase).
- Delphi 10.3 is compile-supported but not CI-verified and was not built
  in this phase (no 10.3 installation available); the changed units use no
  12-only syntax beyond what already existed.

## 10. Deferred issues

- Incremental aggregation (roadmap 3.1) — out of scope per Phase 1 rules.
- Full stale-bookmark injection tests for `TBookmarkList` (needs
  protected-member access or a grid double; guard is symmetric with the
  tested 2.2.0 delete path).
- Re-entrant dataset self-close during a scan (undefined VCL territory;
  guard added, deterministic test infeasible).
- `TBookmarkList` auto-pruning behavior after delete varies by dataset —
  deeper selection lifecycle tests would need visible grids and real
  user interaction.

## 11. Remaining risks

- A foreign `WindowProc` hook installed after the controller must detach
  before the controller is destroyed; this contract is documented and
  tested (`UnhookPreservesReplacementWindowProc`), unchanged by this phase.
- Server aggregates trust the provider's returned variants; a provider
  returning a string for a numeric aggregate would still assign into the
  typed accumulators (existing behavior, unchanged).
- Design-time visual checks (footer preview, per-monitor DPI) remain
  manual per the roadmap.

## 12. Final status

**CONDITIONAL PASS** — All confirmed critical/high findings are fixed with
regression tests; the suite is green on all four Delphi 12 build
configurations and all three packages on both platforms. The
"conditional" reflects only that Delphi 10.3 was not compiled (not
installed) and design-time visual checks remain manual — neither within
reach of this environment.
