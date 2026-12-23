# VittixDBGridController — Fix & Improvement Roadmap

## Review completion work authorized 2026-12-01

The user requested completion of the full source review and authorized continuing
past B9-A. See [the completion tracker](audits/REVIEW_COMPLETION_TRACKER.md) for
the full outstanding scope. Historical approval/stop statements below describe
their original checkpoints. Financial production readiness remains unproven.
The current batch implements checked legacy aggregation with regression and
build verification; later filtering, scalability, features and release work remain.

This roadmap is based on a full code audit (August 2026). Items are grouped into
milestones ordered by effort-to-impact ratio. Each item lists the concrete files
and locations involved so it can be picked up as a self-contained task.

Legend: **[B]** bug fix · **[R]** refactor · **[P]** performance · **[F]** feature · **[D]** docs/hygiene

---

## Phase 3 B9-A financial safety - IMPLEMENTED, FINANCIAL RELEASE NO-GO

- Owner accepted B9 at `b4b6936` and approved only B9-A financial safety.
  See [the implementation report](audits/PHASE_3_B9A_FINANCIAL_SAFETY_IMPLEMENTATION.md)
  for independent before/after regressions, actual Firebird integration and the
  complete Win32/Win64 Debug/Release test/package matrix.
- FIN-018 failed-scan/provider publication and FIN-019 decimal AVG/count mapping
  are corrected. Exact numeric source admission rejects unproven Currency,
  custom and derived getters; native validated BCD remains available. Explicit
  decimal AVG scale is honored (FIN-021). Legacy defaults and public contracts,
  DFM/layout formats and existing filter fast paths are preserved.
- Exact provider exceptions invalidate publication and propagate for retry;
  they cannot substitute a local aggregate for a failed server scope. No exact
  server-filter capability or B9 performance prototype is integrated.
- B9-B, B9-C, B9-D and Checkpoint C are **not started**. Legacy financial
  defects remain open. Financial production release remains **NO-GO**.

## Phase 3 B9 investigation - ACCEPTED at b4b6936; subsequent B9-A above

- Investigation and test-only feasibility are complete; only the subsequent
  B9-A safety implementation is approved. See `audits/PHASE_3_B9_FINANCIAL_CORRECTNESS_GATE.md` and the
  exact-server, performance and legacy-migration design proposals.
- FIN-001 through FIN-007 legacy/source risks remain open. Newly reproduced
  exact-mode blockers include stale valid results after a failed scan (FIN-018),
  incorrect FireDAC decimal AVG/count mapping (FIN-019), and an exact Currency
  source-trust gap (FIN-008). Passing existing tests does not close these defects.
- Guarded Firebird binding/rewrite feasibility is established for measured domains;
  bare typed parameters can still coerce incorrectly. Production exact-server
  rejection remains in place pending approved capability and capacity checks.
- Measured test-only integral and validated-reader candidates improve filtering
  without removing validation. All 768 exact-candidate identity checks in the
  896-row performance matrix pass; no production optimization is integrated.
- B9-A authorizes exact safety fixes and conservative source admission. Further
  owner decisions are required for checked legacy arithmetic/default migration,
  local optimizations and server capability/API.
  Financial release and Checkpoint C remain NO-GO under unresolved contracts;
  unsupported features are classified separately from confirmed wrong results.

## Phase 3 B8 exact numeric filtering - CONDITIONAL PASS

- Independent opt-in exact filtering is implemented for stored integral and
  validated native BCD/FMTBCD relations/ranges. Defaults and display equality stay
  unchanged. Server/auto, floating-backed Currency and numeric derived fields
  reject explicitly; unsupported sources are not relabeled exact.
- Exact identities and integrated financial aggregates are verified locally and
  on isolated Win32 Firebird 5. Win64 Firebird remains environment-blocked and
  Delphi 10.3 unverified. Four functional configurations and all package builds pass.
- Paired 1K/10K/50K/100K production filtering benchmarks measure the additional
  cost; legacy numeric defects remain release blockers. Future default migration
  and checked legacy-overflow behavior require separate compatibility approval.
- See `audits/PHASE_3_B8_EXACT_NUMERIC_FILTER_IMPLEMENTATION.md`. Checkpoint C is
  **NO-GO without a new owner gate**. No incremental aggregation, mutation tracking,
  aggregate caching, provider coalescing or pagination optimization was started.

## Phase 3 B7 exact aggregation — CONDITIONAL PASS

- Exact mode is available additively on the aggregation engine/controller.
- Complete exact Firebird/SQLite/unknown-provider policy implementation before
  promoting provider exact classification.
- Implement exact numeric filter semantics only in a separately approved
  checkpoint; this implementation does not change filters.
- Complete production benchmark and expanded midpoint/overflow evidence before
  recommending a future Checkpoint C.

## Milestone 1 — Correctness fixes (small effort, high impact) — ✅ COMPLETED 2026-08-16

All items below are implemented and covered by the test suite (130 passing,
0 failing, 3 ignored with documented reasons). Additional fixes discovered
while repairing the previously-unrun test suite:

- Removed the popup's in-memory operator suggestion entirely (its owner-class
  keyed global state leaked operators between grids/sessions); operator memory
  now comes only from the per-grid INI file.
- `ApplyChanges` now persists the filter history INI on every commit, not only
  when the filter text changed.
- Consolidated popup operator parsing into `ApplySavedTextToControls`, used by
  both the active-filter path and persisted-history restore (also fixes the
  missing `!..` Not-Between prefix in the popup and keeps raw prefixes out of
  the value combo).
- Export dialog: `LoadDialogState` restored format index 6 to the Text radio;
  the correct ordinal is 8 (`vefText`).
- `ApplyLayout` pushes footer state through both the grid and controller
  setters so a direct `ShowFooter` assignment cannot desync them.
- Controller layout save/load falls back to `PersistenceRootPath\layout.json`
  when no explicit file is configured.

### 1.1 [B] Remove global static persistence settings
Per-grid settings (`PersistenceRootPath`, chooser/filter-history file names) are
pushed to unit-global class variables shared by ALL grids in the process, so two
grids on one form corrupt each other's state.

- `source/Vittix.DBGrid.pas:306-312` (`ApplyPersistenceSettings` writes to
  `TVittixDBGridColumnChooserForm.RootPath`, `TVittixDBGridFilterPopup.RootPath`, etc.)
- Fix: make these instance fields on the controller, passed as parameters to
  `TVittixDBGridColumnChooserForm.Execute(...)` / `TVittixDBGridFilterPopup.Execute(...)`
  instead of class properties.

### 1.2 [B] Invalidate the filter engine field cache on dataset deactivation
`FFieldCache` holds raw `TField` pointers. If the dataset is closed/reopened
after `ApplyFilter` without a re-apply, `DoFilterRecord` dereferences dangling
pointers → AV.

- `source/Vittix.DBGrid.Filter.Engine.pas:150-172` (`RebuildFieldCache`)
- Fix: clear the cache in `DataLinkActiveChanged`/`DataSetChanged` paths
  (`Vittix.DBGrid.Controller.pas:492-523`), and re-check field validity in
  `AcceptCurrentRecord`.

### 1.3 [B] Nil-guard engine Clear/summary methods
These iterate `FColumns` without checking it is assigned and will AV when an
engine is constructed without a columns collection:

- `source/Vittix.DBGrid.Filter.Engine.pas:260-271` (`Clear`)
- `source/Vittix.DBGrid.Sort.Engine.pas:340-344` (`ClearSorting`), `:401` (`GetSortSummaryText`)
- `source/Vittix.DBGrid.Aggregation.Engine.pas:376` (`GetActiveAggregationSummaryText`)

Fix: add `if not Assigned(FColumns) then Exit;` (or `Exit('')`) guards.

### 1.4 [B] Harden `TVittixDBGridLayoutJsonStorage.LoadFromStream`
- The `as TJSONObject` cast sits outside the `try`, so a non-object JSON root
  (e.g. an array) leaks the already-created result state.
- A nil root silently returns an empty state — indistinguishable from a valid
  empty layout.
- `source/Vittix.DBGrid.Layout.pas:171-214`
- Fix: move parsing inside the `try`; raise a dedicated
  `EVittixLayoutError` on malformed input.

### 1.5 [B] Give `SaveToFile('')` a real fallback or drop the default parameter
`TVittixDBGridLayoutJsonStorage.SaveToFile('')` and the controller's
`SaveLayoutToFile('')` silently do nothing, which the default parameter makes
look like a supported call.

- `source/Vittix.DBGrid.Layout.pas:223-226`, `source/Vittix.DBGrid.Controller.pas:1047-1058`
- Fix: fall back to the controller's `FLayoutStorageFileName`, raise when no
  target can be determined.

### 1.6 [B] Clean up temp file on failed atomic export — ✅ COMPLETED 2026-09-29
`ExportToFileAtomic` stages a unique temp file next to the target, deletes it
on failure/cancellation, and swaps the result over the target with
`TFile.Replace` (with a managed backup name — the RTL raises on an empty
backup path) so a locked target never leaves the old file destroyed.

### 1.7 [B] Fix column chooser drag index desync
The checklist item is moved first, then the grid column is moved using the
stale pre-move index. Correct only while list and grid stay in sync.

- `source/Vittix.DBGrid.ColumnChooser.pas:581-585` (`CheckListDragDrop`), `:703-704` (`MoveSelectedItem`)
- Fix: resolve the `TColumn` object BEFORE moving the list item, then assign
  `Col.Index`.

### 1.8 [B] Filter engine display-text quirks
- Formatted numbers (thousand separators) fail `TryStrToFloat` and the record is
  rejected instead of passed: `Filter.Engine.pas:449-459`.
- `vfmIsNull` conflates NULL and blank text: `:461-462`.
- `vfmEndsWith` StartPos clamping false-positives on short haystacks: `:398-401`.
- `ParseFilterMode` prefix matches are not length-delimited (`nullity` parses as
  `null`): `:352-375`.
- Fix: match against `Field.Value`/`IsNull` where possible instead of
  `DisplayText`; validate prefix consumption; add unit tests for each case.

---

## Milestone 2 — Structural refactor (medium effort, removes a whole bug class)

### 2.1 [R] Replace event-handler hooking with virtual overrides — ✅ COMPLETED 2026-08-18
The controller saves/replaces `OnTitleClick`, `OnDrawColumnCell`, `OnMouseDown`,
`OnDblClick`, `OnKeyDown` and the `WindowProc` on the grid. Any later assignment
to those properties by application code silently unhooks sorting/colors, and
stacked hooks are a recurring source of ordering bugs.

- Implemented: `TVittixDBGrid` now overrides `TitleClick`, `DrawColumnCell`,
  `MouseDown`, `DblClick`, `KeyDown` and calls new public controller methods
  (`DoTitleClick`, `DoDrawColumnCell`, `DoMouseDown`, `DoDblClick`,
  `DoKeyDown`). The mouse/dblclick/keydown methods return `True` when the
  controller consumed the event (filter popup, column chooser, memo editor, F2).
- `DrawColumnCell`: controller tweaks Brush/Font first, then the application's
  `OnDrawColumnCell` fires via inherited, else `DefaultDrawColumnCell` runs —
  matching the previous hook behavior.
- All five `FOldXxx` event fields and the save/restore in `HookGrid`/`UnhookGrid`
  are gone. Only the `WindowProc` hook remains (footer sync messages — no VCL
  virtual exists for those).
- Application event assignment after startup can no longer unhook the
  integration — covered by new regression tests
  (`ApplicationTitleClickHandlerFiresAndSortingStillWorks`,
  `ApplicationKeyDownHandlerStillFires`, `ApplicationDblClickHandlerStillFires`).
- New public events (`OnAfterSort`, `OnFilterApplied`, `OnAfterApplyLayout`)
  deferred to the feature backlog.

### 2.2 [R] Eliminate the protected-member crackers — ✅ COMPLETED 2026-08-18
`TVittixGridHelper = class(TCustomDBGrid)` and `TVittixGridAccess = class(TDBGrid)`
reached protected members from outside. Since `TVittixDBGrid` is our own
descendant, promote the needed members (`LeftCol`, `CellRect`,
`IndicatorOffset`) as public utilities on `TVittixDBGrid` instead.

- Implemented: `TVittixDBGrid.GetLeftCol`, `GetCellRect`, `GetIndicatorOffset`
  are public; both grid cracker classes are deleted. `TVittixCDSAccess` in the
  sort engine stays — `IndexName` is protected on `TCustomClientDataSet`, a
  framework class we don't own, so cracking there remains the correct pattern.

### 2.3 [R] Single source of truth for visual properties — ✅ COMPLETED 2026-08-18
The grid keeps local copies of `FooterVisible`/`AlternatingRowColors`/
`AlternateRowColor` AND pushes them to the controller. Replace the duplicated
fields with direct delegation to the controller (keep published property
signatures unchanged for DFM compatibility).

- Implemented: the grid's local `FFooterVisible`/`FAlternatingRowColors`/
  `FAlternateRowColor` fields are gone. Published properties delegate to the
  controller (with static-default fallbacks when the controller is absent
  during early teardown). `ApplyLayout` pushes through the grid setters only —
  the old dual-setter workaround is removed since desync is no longer possible.

### 2.4 [R] Delete dead scaffolding — ✅ COMPLETED 2026-08-16
- Empty `TraceGrid`/`TraceController`/`TraceFooter` stubs called ~45 times
  (`Vittix.DBGrid.pas`, `Controller.pas`, `FooterPanel.pas`).
- Commented-out `DebugMsg` (`Controller.pas`).
- Duplicated/dead `FLineBreak` option (`Export.Engine.pas`).
- Dead `Lines.Add` before overwrite in preview (`Export.Dialog.pas`)
  and the `GetPreviewText` placeholder it fed.
- Public raw field `Aggregation: TVittixAggregation` → property
  (`ColumnInfo.pas`). Record member mutations through the property shuttle
  through locals in the aggregation engine (`Inc`/`Clear` would otherwise
  operate on compiler temporaries).
- Redundant RTTI `SetPropValue(..., 'IndexName', ...)` paths
  (`Sort.Engine.pas`) → direct access via a local
  `TVittixCDSAccess = class(TCustomClientDataSet)` cracker (`IndexName` is
  protected on `TCustomClientDataSet`).

### 2.5 [R] Exception hygiene — ✅ COMPLETED 2026-08-16
- Sort engine bare `except end` blocks now catch `EDatabaseError` only
  (temp-index deletion paths).
- Filter popup INI write failure logs via `OutputDebugString` in DEBUG
  builds instead of a silent swallow.
- Dedicated `EVittixExportError` for all export engine raises (PDF stub,
  unsupported format, inactive dataset).

---

## Milestone 3 — Performance & scalability

### 3.1 [P] Incremental aggregation

**Design reviewed 2026-10-05; implementation deferred (request item 14).**
The aggregation engine now exposes `FullScanCount` (2026-11-04) to measure
actual dataset traversals and establish the baseline for a future committed-
mutation adapter. No delta path is enabled without that adapter.
The item 1 TClientDataSet guard is green. Full recalculation remains the
correctness baseline; see the design note below before implementing deltas.
`DataLinkRecordChanged` marks aggregation dirty on every record change, and
refresh triggers a full dataset scan. For Count/Sum/Min/Max it is cheap to
update accumulators incrementally on `Field.NewValue`/post/delete when only one
record changed; fall back to full recalculation on filter/sort changes.

- `source/Vittix.DBGrid.Controller.pas:525-539, 805-828`; `Aggregation.Engine.pas:250-328`

### 3.2 [P] Precompute uppercase in filter matching — ✅ IMPLEMENTED 2026-11-04
The classic column path now caches each uppercased needle when filters are
applied, refreshing it after direct metadata edits. Global search text is
folded when assigned. A column's folded display text is reused between its
filter and global search, and compiled group substring matches no longer fold
already-uppercased display text again.

- `source/Vittix.DBGrid.Filter.Engine.pas:311-343, 393-403`

### 3.3 [P] Export dialog preview limits — ✅ IMPLEMENTED 2026-11-04
The preview caps the exporter at 50 rows instead of building the entire export.
Each format captures `RecordCount` at most once for progress reporting, after
the export view is prepared; exports without a progress handler skip the read.

- `source/Vittix.DBGrid.Export.Dialog.pas`; `source/Vittix.DBGrid.Export.Engine.pas`

### 3.4 [P] `SyncColumnInfo` cross-scan — ✅ IMPLEMENTED 2026-11-04
Each layout sync builds a sorted, case-insensitive field-name index once, then
checks grid columns against it. This preserves the collection's first-match
behavior and avoids the O(columns × info) scan.

- `source/Vittix.DBGrid.pas` (`SyncColumnInfo`)

---

## Milestone 4 — Rendering & UX polish

### 4.1 [F] VCL Styles support — ✅ COMPLETED 2026-10-27 (v1.2.0, see B4)
### 4.2 [F] XLSX numeric cells — ✅ COMPLETED 2026-10-27 (v1.2.0, see B2)
### 4.3 [F] Implement or remove the PDF export stub — ✅ COMPLETED 2026-10-27
(v1.2.0, hidden from the dialog; see B3)

---

## Milestone 5 — Design-time experience

### 5.1 [F] Property editors — ✅ IMPLEMENTED 2026-11-04
The aggregation enum property editor uses friendly names. `CellConditions`
items display their field, operator, value, and disabled state.

### 5.2 [F] Published property categories — ✅ IMPLEMENTED 2026-11-04
Grid and column metadata properties are registered in Layout, Appearance, and
Behavior; grid storage paths are registered in Persistence.

### 5.3 [F] Palette glyph — ✅ IMPLEMENTED 2026-11-04
The design package links a 24-bit `TVITTIXDBGRID` bitmap resource from
`assets/palette/`.

### 5.4 [F] Design-time footer preview — ✅ IMPLEMENTED 2026-11-04
The grid paints a static footer band while in design mode and invalidates it
when `FooterVisible` changes. Visual inspection inside the IDE remains open.

### 5.6 [F] Published `ColumnInfo` collection — ✅ IMPLEMENTED 2026-11-07
`TVittixDBGrid.ColumnInfo` is published and streams into the DFM with the
collection editor; the setter copies entries. `FilterText`, `HasFilter`,
`SortOrder` and `SortIndex` are `stored False`; old DFMs still load and
`SyncColumnInfo` adds missing streamed entries without duplicating them.

### 5.7 [D] DPI awareness — ✅ IMPLEMENTED 2026-11-07
`CurrentPPI`/`ScaleForPPI` in `Vittix.DBGrid.Styles` scale the header
glyphs and footer height; the grid overrides `ChangeScale` and handles
`WM_DPICHANGED`. The standard VCL forms (filter popup, chooser, export
dialog) keep their normal VCL auto-scaling. Per-monitor visual checks
remain manual in the IDE.

---

## Milestone 6 — Docs, hygiene & distribution

### 6.1 [D] Fill in empty docs — ✅ UPDATED 2026-11-04
The docs index links to the main guides, demo, installer, changelog, and
license. This roadmap records the recently implemented items, and
CONTRIBUTING.md describes the flat `source/` layout and design-time unit paths.

### 6.2 [D] Reconcile version claims — ✅ UPDATED 2026-11-04
The README states Delphi 12 Athens on Win32 as the supported build target;
CONTRIBUTING and the installer notes refer to the same target. Multi-version
and 64-bit support require separate builds and verification. CI remains a
separate future task.

### 6.3 [D] Remove the madExcept dependency from the demo — ✅ COMPLETED 2026-09-29 (v1.0.4)
The madExcept units were removed from `VittixDBGridFullDemo.dpr` and the
`madExcept` define from the demo project; the demo now builds with a plain
Delphi installation.

### 6.4 [D] Repository hygiene — ✅ COMPLETED 2026-09-29 (v1.0.4)
- `*.drc` / `*.mes` were already ignored; done earlier.
- `source/Vittix.DBGrid.pas.bak` and the 0-byte `source/VittixDBGrid.res`
  removed; the `*.res` ignore rule was scoped so the intentional project
  resources stay tracked.
- Changelog-style noise comments ("FIX BUG n", "NEW:", "FIXED VERSION")
  were cleaned out of the source units; why-comments were kept.

### 6.5 [D] API documentation — ✅ UPDATED 2026-11-04
The grid, controller, and primary dialog entry points now have XML summaries
for their application-facing methods and settings. `docs/API.md` maps the
common entry points and persistence rules. A generated reference can be added
later if a documentation generator is adopted.

---

## Feature backlog (post-1.x, larger items)

- **Column freezing** (fixed left columns).
- **Grouping** (group rows + group footers).
- **Incremental search** (type-ahead locate).
- **Server-side filter builder** — generate WHERE clauses for FireDAC/ADO
  instead of `OnFilterRecord` display-text matching (the key EhLib-parity gap).
- **Pagination / virtual mode** for large datasets.
- **Printing / report export** built on the existing export engine.
- **Multi-select-aware operations** (copy selected rows, aggregate selection).

---

## Suggested order of execution

1. Milestone 1 entirely (all small, isolated, testable fixes).
2. 2.4 + 2.5 (dead code and exception hygiene — cheap, clears the way for 2.1).
3. 2.1 + 2.2 (the big refactor; add regression tests before starting — the
   existing `Controller.Regression` tests are the safety net).
4. Milestone 3 performance items (each independently shippable).
5. Milestone 6 hygiene (any time; ideally before the next release).
6. Milestones 4–5 and the feature backlog, prioritized by user demand.

---

# Future Development Plan (September 2026 review)

Fresh full-repo review after Milestones 1–2 landed (grid↔controller integration
is now virtual-override based; single source of truth for visual properties;
132 tests passing). This section supersedes the feature backlog above with a
phased plan. Each phase is independently shippable.

## Phase A — Feature foundation (small, unblocks everything)

- **A1 [F] Public notification events — ✅ COMPLETED 2026-09-04**
  - New typed events on the controller (implementation owner) with matching
    published surfaces on `TVittixDBGrid`: `OnAfterSort(Sender, Column)`,
    `OnFilterApplied(Sender, FieldName)`, `OnAfterApplyLayout`,
    `OnColumnMoved(Sender, Column, OldIndex, NewIndex)`. Both surfaces share
    one handler storage, so an operation fires exactly once. Sender is the
    controller.
  - Engine callbacks now reachable: `OnValidateFilter`, `OnFormatAggregation`,
    `OnFieldValidation` are public properties on the controller. Handlers are
    cached on the controller and pushed to the engines whenever they are
    (re)created, so assignment survives dataset churn. The filter popup also
    receives `OnValidateFilter` for live in-dialog validation.
  - Firing points: `DoTitleClick` (only after `ToggleSort` applied without
    raising), `ApplyState`/`Clear` (Column = nil), popup commit /
    `SetGlobalFilter` / `ClearFilters`, end of `ApplyLayout`, and column moves
    (chooser drag/keyboard/rollback, `ApplyLayout` restore, and the new
    `TVittixDBGrid.ColumnMoved` override for VCL-initiated moves).
  - Covered by `TVittixControllerEventTests` (assignment, invocation,
    no-duplicate, nil-safety with freed controller / closed dataset,
    coexistence with application event handlers).

- **A2 [R] Strongly typed `TVittixDBGrid.Controller` — ✅ COMPLETED 2026-09-04**
  - `Controller` is now `TVittixDBGridController` (public, not streamed — no
    DFM impact). To break the unit cycle, `Vittix.DBGrid.Controller` and
    `Vittix.DBGrid.FooterPanel` moved their `Vittix.DBGrid` dependency to the
    implementation section; the controller's `Grid` property and the footer's
    `Attach` are `TDBGrid`-typed with implementation-side `VittixGrid()`
    helpers, and `SetGrid` raises `EArgumentException` for non-Vittix grids
    (previously enforced only at compile time through the property type).
  - All ~15 `is TVittixDBGridController` casts removed from the grid, the
    design-time editor, the demo, and the tests.

- **A3 [R] Single filter-operator table — ✅ COMPLETED 2026-09-04**
  - One authoritative table in `Vittix.DBGrid.Filter.Engine`
    (`TVittixFilterOperatorDefinition` + parse/lookup functions, built once in
    the unit initialization). The engine's `ParseFilterMode`, the popup's
    combo fill / prefix generation / persisted-text restoration now all use
    it; the three hand-synced copies are gone. The table order is the combo
    order and the persisted `OperatorIndex` contract.
  - Observable syntax unchanged, including `!..` (Not Between) and
    length-delimited word operators (`nullity` stays a Contains filter).
    Side effect: the popup now splits stored text exactly like the engine
    (trimmed), so hand-set filter texts with leading spaces restore
    consistently. Covered by `Vittix.Tests.FilterOperators`.

- **Discovered while testing A1 [B] — fixed**: applying any filter through
  the controller silently undid itself. The engine's
  `DisableControls/EnableControls` around `Filtered := True` fires
  `deDataSetChange`, and `DataLinkDataSetChanged` responded by destroying the
  engines — the dying engine's destructor reset `Filtered` and unhooked
  `OnFilterRecord`. `DataLinkDataSetChanged` now checks dataset identity and
  only rebuilds when the dataset actually changed or closed (previously
  sorting survived this thrash by luck because index state lives on the
  dataset; filter state does not). This also removes most of the engine
  churn called out in C5.

- **A4 [F] Layout schema v2** — ✅ COMPLETED 2026-10-27 (v1.3.0). Versioned
  JSON: `version` field (v1 files load unchanged; unknown fields ignored),
  per-column pinned/titleCaption/displayFormat/exportInclude/exportCaption
  with matching `TVittixDBGridColumnInfo` properties, `Assign` support,
  ApplyLayout pushing captions/formats and the export engine honoring the
  export settings. Freezing (D3) builds on the Pinned flag.

## Phase B — Finish the half-built features (quick wins)

- **B1 [B] Implement `ExportFilteredOnly` and `IncludeFooter`** — ✅ COMPLETED
  2026-09-29 (v1.0.4). Both options are honored by every format (CSV, TSV,
  HTML, XLSX, XML, JSON, Text) through the shared iteration helpers, with
  cursor restore and regression tests.
- **B2 [F] XLSX numeric cells** — ✅ COMPLETED 2026-10-27 (v1.2.0). Explicit
  `t="n"` numeric cells (integer fields from their exact digits), `t="b"`
  booleans, Excel serial date/time/timestamp cells with date/time/datetime
  number formats from a new `xl/styles.xml` (content types and rels kept
  valid), NULLs as empty cells, `xml:space="preserve"` inline strings, and
  `<cols>` widths derived from the grid column widths (caption-length
  heuristic where no usable grid width exists). `ExportLocaleFormat := True`
  keeps the wholesale display-text behavior.
- **B3 [F] PDF: implement a minimal writer or hide it** — ✅ COMPLETED
  2026-10-27 (v1.2.0) with the hide option: the dialog never offers PDF, the
  enum member is kept for compiled-code compatibility and documented as not
  implemented, and `ExportToStream(vefPDF)` still raises.
- **B4 [F] VCL Styles support** — ✅ COMPLETED 2026-10-27 (v1.2.0). New
  `Vittix.DBGrid.Styles` unit (`TVittixStylePalette`) resolving system
  colors through per-control style services; footer panel, filter popup and
  export dialog follow the active style and stay pixel-identical unstyled.
- **B5 [F] Design-time polish** — Milestone 5 (property categories, palette
  glyph, aggregation property editor, design-time footer preview).

## Phase C — Performance (Milestone 3, unchanged) plus one addition

- Milestone 3.1–3.4 as written (incremental aggregation, uppercase cache,
  preview row cap, `SyncColumnInfo` index).
- **C5 [P] Stop destroying engines on every dataset change** —
  `DataLinkDataSetChanged` frees and recreates sort/filter/aggregation engines
  on each `DataSetChanged` notification (`Controller.pas:470-481`); reuse and
  rebind them instead.
- **C6 [P] Distinct-value scan and `RecordCount` polling** — ✅ UPDATED
  2026-11-04. The popup deduplicates with a hash lookup and sorts once,
  preserves the current record, and skips scanning during an edit or insert.
  Export progress reads a row total at most once per format when a progress
  handler is present (see 3.3). Enumerating all distinct values still requires
  a dataset scan when the popup opens.

## Phase D — New features (ordered by value/effort)

- **D1 [F] Incremental search (type-ahead locate)** — ✅ COMPLETED 2026-10-27
  (v1.2.0). `TVittixDBGrid.KeyPress` override routes printable characters to
  `Controller.DoKeyPress`; the buffer lives on the controller, locates via
  the primary sort column (or current column when unsorted) with a
  cursor-restoring fallback scan, resets on Esc/timeout, and shows as a
  footer hint. New published `IncrementalSearch`,
  `IncrementalSearchTimeout` and `OnIncrementalSearch`.
- **D2 [F] Clipboard selection operations** — ✅ COMPLETED 2026-10-27
  (v1.2.0). Ctrl+C / Ctrl+Shift+C copy the current cell or the selected rows
  as TSV through the exporter (`BuildCopyText`), with an optional
  `CopyIncludeHeaders` header row and per-column selection aggregates
  (Sum/Count) in the footer while a multi-row selection is active.
- **D3 [F] Column freezing (fixed left columns)** — ✅ COMPLETED 2026-10-27
  (v1.3.0). Built on `TCustomGrid.FixedCols` (re-applied after every layout
  change since TDBGrid resets it to the indicator offset): published
  `FrozenColumns` with clamping, `FreezeUpToColumn`/`UnfreezeAll`/
  `RefreshFrozenColumns`, `OnFrozenColumnsChanged`, drag-boundary
  enforcement with rollback in the ColumnMoved override and the chooser,
  footer `GetColumnRect`/hit-test alignment under frozen columns, and
  per-column `Pinned` persistence via the v2 layout schema. There is no
  header context menu in the grid, so the freeze operations are exposed as
  API only.
- **D4 [F] Richer in-place editors** — ✅ COMPLETED 2026-10-27 (v1.4.0).
  Per-column `EditorKind` (pick list with value=caption pairs, searchable
  lookup from the field's LookupDataSet, masked numeric with Min/Max and
  DecimalPlaces), `Required` and the `OnValidateCell` validation gate
  shared by all Vittix editors; options persist through the layout.
- **D5 [F] Saved filter sets + filter builder** — ✅ COMPLETED 2026-10-27
  (v1.4.0, with the date-aware comparisons landed in 1.1.1). Named sets
  persisted per grid as JSON, OR-groups in the engine with precompiled
  conditions, popup Saved menu + manager dialog, layout integration.
  Remaining builder niceties: an OR-group editing surface inside the filter
  popup itself (today groups are managed in the set manager).
- **D6 [F] Grouping with group footers** — the largest architectural lift.
  The footer panel is a manually positioned sibling control
  (`FooterPanel.pas:105-168`); grouping needs a proper band model. The
  aggregation engine is already filter-aware and can back group aggregates.
- **D7 [F] Server-side filter/sort provider** — ✅ COMPLETED 2026-10-28
  (v2.0.0). `Vittix.DBGrid.Provider` (SQL builder for six dialects +
  `IVittixDataProvider`), `Vittix.DBGrid.Provider.FireDAC` in a separate
  `VittixDBGridControllerFD` package, opt-in `FilterMode`
  (client/server/auto) with client fallback and `OnProviderFallback` /
  `OnProviderError`. Remaining ideas: providers for ADO/dbGo and
  UniDAC (the provider interface is public), a query-shape parser that
  could wrap top-level ORDER BY safely, and async re-query.
- **D8 [F] HTML print preview — implemented 2026-11-04.** The HTML exporter
  includes print CSS with repeated table headers and row page-break rules.
  `OpenHTMLPrintPreview` saves to a caller-chosen file and opens the system
  browser; the feature demo exposes it. Native printer integration and PDF
  output remain separate future work.
- **D9 [F] Pagination / virtual mode — FireDAC paging slice implemented
  2026-11-04.** `TVittixFireDACPager` offers explicit, zero-based query pages
  with query-state restoration and edit guards. A reusable VCL pager bar
  now supplies First, Previous, and Next controls. The core package also
  includes `TVittixPagedDataSet`, an explicit page-backed dataset with a
  caller-supplied loader for other backends, and a matching VCL navigation
  bar. Opt-in `AutoPageOnScroll` now crosses page boundaries during normal
  dataset/grid navigation while keeping one page loaded. Optional
  `TVittixPagedDataSet.TotalCount` (implemented 2026-11-05) lets the loader
  or caller supply a total row count: when known, the navigation bar shows
  "Page X of Y" and a Last button, navigation trusts the counted boundary
  instead of sending empty-page probes, and count changes refresh the loaded
  page's has-more state. With the count unknown the probe-based behavior
  above is unchanged, and the FireDAC pager stays count-free so its bar
  keeps Last disabled.
  A bounded global scrollbar slice (implemented 2026-11-05) rides on the
  known count: opt-in `TVittixPagedDataSet.VirtualScroll` exposes the total
  as `RecordCount` and the global row as `RecNo` — the two values
  `TCustomDBGrid` sizes and positions its scrollbar from — so the bound
  grid's scrollbar covers every source row while one page stays in memory;
  `RecNo` assignment seeks across pages and `TVittixDBGrid` routes scrollbar
  endpoints and Ctrl+Home/End through `GlobalFirst`/`GlobalLast` via the
  `IVittixGlobalPageScroll` interface. Hardening (2026-11-05, verified by
  tests on a visible grid): a client `Filtered` view suspends the mode
  (global positions have no truthful meaning for a filtered page);
  bookmarks in virtual mode are page-scoped — a verified CDS behavior lets
  native bookmarks silently reposition onto the same local row of a
  replaced page, so `GetBookmark` now returns a tagged wrapper. Its
  generation rejects bookmarks after any page reload, including a reload
  of the same page index, and a second audit (2026-11-05) reproduced and
  fixed the toggle seams: a wrapper survived `Filtered` or `VirtualScroll`
  toggles and could reposition onto a different record in the renumbered
  (filtered) view, so validity now also requires the virtual mode to be
  active — stale use raises `EDatabaseError`,
  `BookmarkValid`/`SelectedRows.Refresh` prune stale selections, and an
  all-stale multi-select delete was verified to refuse before deleting
  any row; export was verified to emit exactly the loaded
  page and restore the cursor; count shrink/grow and edit-mode seek
  refusal were verified at grid level. A third audit (2026-11-05)
  reproduced the mixed-selection seam: the VCL `TBookmarkList.Delete`
  iterates its sorted list from the end and raises only when it reaches a
  stale entry, so a selection mixing valid current-page and stale
  cross-page bookmarks partially deleted before raising. The grid's
  Ctrl+Delete path now validates every entry first and refuses the whole
  delete (`EDatabaseError`, all-or-nothing, verified), and a public
  `TVittixDBGrid.SelectionHasStaleEntries` lets callers show a stale
  selection warning. The public `DeleteSelectedRowsSafely` now validates
  every bookmark before delegating deletion to VCL, including for ordinary
  datasets. Direct `SelectedRows.Delete` retains the raw VCL behavior.
  Export progress now reads the loaded-page row count while virtual scroll
  is active, with `MaxRows` still capping the total; CSV/XLSX progress,
  cursor preservation, and no extra page load are covered by DUnitX.
  Runnable demo (`demos/paged-demo`, 2026-11-05): known count +
  `VirtualScroll` + navigation bar over a simulated 1,234-row source, with
  a console self test that drives the visible grid (scrollbar range and
  position, bar page changes, stale-selection refusal and pruning, exact
  valid-selection deletion, virtual-scroll toggle). Building the demo
  surfaced and fixed two core defects: the filter engine engaged on
  condition-less applies during dataset churn and silently set `Filtered`
  on the bound paged dataset (now scoped: condition-less applies skip the
  hook only for page-backed datasets), and `OpenPage`'s EmptyDataSet +
  reload churn displaced MIDAS packet state under a live visible grid —
  page loads now build into an internal scratch dataset and adopt the
  packet through one atomic `Data` assignment; virtual-mode bookmarks
  embed the native CDS bookmark (record identity) behind the page/generation
  scope so navigation lands exactly regardless of grid window management.
  The architectural boundary found in
  the VCL source stands: `TDataSet.First`/`Last` are non-virtual (and their
  `InternalFirst`/`InternalLast` hooks are also driven by buffer BOF/EOF
  flags), so they stay page-local. The `TVittixGlobalNavigator` subclass
  now routes First/Last buttons through global seeks while virtual scroll
  is active; a stock `TDBNavigator` remains page-local.

## Phase E — Ecosystem & distribution

- **Delphi 12 Athens/Win32 CI — configured 2026-11-04; Win64 added
  2026-11-07.** The workflow is now `delphi12.yml` and builds/tests a
  Win32 + Win64 matrix on a labeled Windows self-hosted runner (the Win64
  job stages the x64 SQLite client for the provider tests when available). Package builds and the test command
  were verified locally; an actual hosted run awaits runner registration and
  a push. Verify other compiler and platform combinations before expanding
  the supported target.
- **Installer path/platform plumbing — updated 2026-11-04.**
  `build-installer.ps1` already accepts BPL/DCP source directories. It now
  derives the payload platform from the build platform and rejects mismatches;
  the Inno Setup task text and library registry path use that platform. The
  helper now executes and checks both package builds (its former multi-line
  `cmd /c` skipped them). The setup excludes local build and demo-state
  artifacts and includes the design palette resource. The default Delphi
  12/Win32 installer compiled locally.
  Multi-version payloads
  (D10.4–12, Win32 + Win64) still need separate builds and verification.
- Milestone 6.3 (madExcept-free demo) and 6.4 (hygiene: `.pas.bak`, `.dcu`
  artifacts, `.gitignore` for `.drc`/`.mes`), 6.5 (API docs).

## Recommended sequence

1. A1–A3 (foundation; each ~1 day, regression tests exist).
2. B1–B3 (close dead options, XLSX quality, PDF decision) + 6.4 hygiene →
   tag **v1.1**.
3. D1 + D2 (small user-visible features) + B4/B5 → tag **v1.2**.
4. C (performance) → tag **v1.3**.
5. A4 + D3 (column freezing) → tag **v2.0**.
6. D6 (grouping) and D7 (server-side) as the flagship v2.x tracks.
7. E runs continuously; CI before the next public release.

## October 2026 regression follow-up

- Item 14: design completed 2026-10-05; incremental code skipped because the
  current notification contract does not supply reliable committed deltas.

- Item 13: completed 2026-10-05; typed date/time/timestamp comparisons,
  locale parsing, null handling and display-text fallback regression tests.

- Item 12: completed 2026-10-05; TStopwatch-throttled message pumping,
  disabled grid during export, reentry rejection and exception-safe restore.

- Item 11: completed 2026-10-05; WindowProc restoration checks ownership.
  Later chained hooks must detach before controller destruction.

- Item 10: completed 2026-10-05; repository search found no fixed-row message
  sender; the dead constant and swallow branch were removed.

- Item 9: completed 2026-10-05; full layout reset and font-based widths.

- Item 8: completed 2026-10-05; layout persistence creates parent directories.

- Item 7: completed 2026-10-05; filter unhook checks handler identity.

- Item 6: completed 2026-10-05; unconditional memo reads removed from drawing.

- Item 5: completed 2026-10-05; edit-safe scans and controller-mediated footer
  changes retain dirty state until the edit completes. Same-dataset refresh
  now also processes those deferred changes without rebuilding engines.

- Item 4: investigated 2026-10-05; not reproduced. Closing the owned
  TClientDataSet during destruction tears down the controller engines before
  its memory is released. Active-filter owner-first teardown is guarded.

- Item 3: completed 2026-10-05; header input requires visible titles.

- Item 2: completed 2026-10-05; layout refresh and batched column updates.

- Item 1: investigated 2026-10-05; not reproduced with TClientDataSet.
  `AggregatesRefreshAfterDeleteAndPost` guards totals and engine identity.

### Count/Sum incremental aggregation design - 2026-10-05

The present TDataLink RecordChanged callback is a view-change notification,
not a committed mutation log. Scrolling, filter/index changes and control
re-enabling can produce overlapping callbacks. During edits Field.NewValue
does not establish whether a later Post or Cancel commits that value; after
Delete the removed row is no longer available. Applying deltas from these
callbacks could silently double-count changes or retain canceled values.

A future implementation needs a dataset adapter that reports committed
insert/update/delete mutations with stable row identity, old/new typed values
and a monotonic mutation token. It must preserve the virtual grid integration
and application dataset handlers. Datasets without this contract retain the
full-scan path. A generic adapter cannot assume bookmarks or OldValue have
consistent meanings across TClientDataSet, FireDAC and custom datasets.

For Count/Sum, cache committed contributions for supported numeric fields.
Count must retain the existing non-null field-count semantics; currency and
integer sums must keep their native accumulators rather than convert to
Double. Apply a delta exactly once only after a successful commit, and only
while the cached view generation still matches. Cancel and scroll contribute
no delta. Unsupported fields, missing old values, invalid identities and
uncertain filter membership invalidate the cache and trigger a full scan.

Filter, global search, sort, layout, dataset replacement, close/reopen and
aggregation-type changes invalidate the generation. Full scans remain guarded
against recursion and defer during dsEdit/dsInsert. A full scan creates the
baseline before incremental updates resume. No incremental state may survive
dataset destruction.

Before shipping, compare incremental results to independent full scans for
Post/Delete/Insert/Cancel, null transitions, filter entry/exit, sort/layout
changes, close/reopen, failed validation and duplicate notifications. Add
scan-count instrumentation to prove updates avoid scans without weakening
those correctness checks. This design adds no event hooks or runtime code.

---

# Phase 1 — Core stability and lifecycle safety (2026-11-30)

A structured stability audit (dataset exception safety, component
notification/ownership lifecycle, WindowProc hook safety, export state
restoration, exception-safe initialization, re-entrancy, aggregation
correctness, and a general safety sweep) was executed against the 2.2.0
baseline. 14 confirmed findings were fixed with 11 new regression tests;
the previously identified aggregation `Recalculate` cleanup pattern and
WindowProc lifecycle concerns were re-verified and found already sound.

Full findings ledger with root causes, rejected claims and build matrix:
`docs/audits/PHASE_1_CORE_STABILITY_AUDIT.md`. Headline fixes: export
cleanup restores `Filtered`/controls on failure and on empty datasets;
destroying the watched dataset no longer leaves the controller deaf to a
replacement; engine creation is all-or-nothing; server aggregates keep
exact BCD sums and date-typed Min/Max; exporter/pager-bar free
notifications are deregistered on teardown. Suite grew from 524 to 535
tests, all green on Win32/Win64 Debug and Release.

---

# Phase 1.1 — Verification gate (2026-11-30)

The Phase 1 stability changes were independently verified: the full diff
was re-reviewed with fail/pass demonstrations against the baseline code,
the WindowProc chaining contract is now regression-tested (the documented
limitation — a chained third-party hook must detach before the controller
deactivates — is confirmed empirically), notification semantics were
revalidated against the Delphi 12 RTL source with two audit-claim
corrections, and a financial precision suite was added including real
Firebird 5 integration over an isolated temp database. The verification
surfaced and fixed one new defect: server-side TIMESTAMP aggregates on
the FireDAC SQLite backend raised a variant conversion error (aggregate
expression columns carry no declared type there — the stored ISO text now
parses invariantly).

Generated output is now isolated per platform/configuration under
`build\<platform>\<config>\`, so switching Win32/Win64 no longer requires
deleting in-tree DCUs; the CI workflow and test build script point at the
new locations and the full Delphi 12 matrix (packages + tests, Win32/Win64
× Debug/Release) builds back-to-back and passes. Details and the release
readiness assessment for 2.2.1: `docs/audits/PHASE_1_1_VERIFICATION_GATE.md`.

---

# Phase 2 — Performance instrumentation and benchmarking (2026-11-30)

A reproducible performance baseline was established without changing
component behavior: Phase 1 verification findings were reconciled first
(LargeInt oracle, free-notification semantics against the Delphi 12 RTL,
integration-skip reporting), then opt-in diagnostics and a standalone
benchmark application were added.

- **Diagnostics** (Vittix.DBGrid.Diagnostics.pas): opt-in counters and
  elapsed timers across aggregation, filtering, sorting, painting, footer
  sync, controller refresh, export, distinct-value scans, FireDAC provider
  round trips and page loads. Disabled by default; overhead measured, not
  assumed.
- **Benchmarks** (enchmarks\VittixDBGridBenchmarks): deterministic
  synthetic datasets (1,000-100,000 rows, opt-in 1,000,000), scenarios for
  aggregation/filter/sort/render/export/provider/memory, JSON + CSV output
  with environment metadata and correctness verdicts. Separate from the
  functional suite.
- **Baseline**: docs/audits/PHASE_2_PERFORMANCE_BASELINE.md - hotspot
  inventory, measured results, scaling curves, memory/lifecycle numbers,
  Firebird coverage, instrumentation overhead, ranked confirmed
  bottlenecks (PERF-001..) and the Phase 3 priorities.

Phase 3 (incremental aggregation, cached filter contexts, export row
buffering, provider round-trip coalescing) must re-run
benchmarks\VittixDBGridBenchmarks with identical options before and after
each change and compare against the stored reference run; no optimization is
accepted on inspection alone.

# Phase 3 — Checkpoint A (2026-12-01)

Checkpoint A implements PERF-002 for maintained ClientDataSet indexes and
PERF-004 for CSV/TSV assembly/parsing and XML/JSON allocation reduction. The
[checkpoint audit](audits/PHASE_3_PERFORMANCE_OPTIMIZATION.md) records paired
measurements, rejected approaches, correctness checks and scope limitations.

Provider sorting and other dataset types keep their existing conservative paths.
There is no provider filter/sort coalescing or pagination change in this checkpoint.

**Historical A gate (satisfied by the owner authorization recorded below):** Typed filtering and the exact
aggregation design/approval gate remain pending. Typed and incremental aggregation
design documents belong to Checkpoints B/C; no aggregation implementation is
authorized by Checkpoint A. Later checkpoints retain the full-scan correctness
fallback and the existing roadmap 3.1 lifecycle requirements.

# Phase 3 — Checkpoint B / B7 gate (2026-12-01)

Checkpoint A was accepted with CONDITIONAL PASS. Authorized B1–B6 implement
filter representation fast paths and investigate exact aggregation. See
[the B audit](audits/PHASE_3_CHECKPOINT_B.md),
[filter semantics](design/FILTER_FAST_PATH_DESIGN.md), and
[the typed aggregation proposal](design/TYPED_AGGREGATION_DESIGN.md).

Typed filter operand compilation already existed; the confirmed work was unused
display conversion, conservative dispatch and safe cache invalidation. Legacy
LargeInt/decimal comparison defects remain explicit approval decisions.

**Stop at B7 for owner approval.** Production decimal aggregation, public result
contracts, overflow/AVG changes and Checkpoint C are not implemented. The proposal
compares checked scaled integers and bounded TBcd, records real Firebird 5.0.4
field/result mappings, and identifies public-record and backend AVG incompatibilities.
Future incremental work still requires a reliable committed-mutation adapter;
RecordChanged or Field.NewValue alone cannot establish that a post succeeded.

# Review completion: native incremental aggregation (2026-12-02)

The owner-authorized continuation implements the native CDS/TFDMemTable committed
mutation journal, Count/integer Sum/Avg, legacy Currency/BCD and bounded exact
decimal deltas. IncrementalAggregation is opt-in; Recalculate remains a full scan.
The [contract](design/INCREMENTAL_AGGREGATION.md) defines uniform decimal headers,
magnitude admission, event lifetime, source/view restrictions and conservative
fallbacks. Native query totals continue through their existing provider route.

This completes the Count/Sum stage and adds Avg within the documented native
scope. Shared external writers, incremental Min/Max/approximate arithmetic and
broader million-row/latency/heap measurements are outside this implementation.
Next review work is controller extraction, remaining professional features and
final release checks. The full review remains open.

# Review completion: controller collaborators (2026-12-02)

Search sessions, layout/saved-set storage, native notification dispatch and
paint-style/cache state now live outside the controller. The facade retains
published/source/DFM contracts and shared engine/provider lifecycle ordering.
See the [architecture contract](design/CONTROLLER_COLLABORATORS.md). An existing
inactive-link resize crash found by the compatibility tests is also guarded.

Next review work: typed conditional formatting, then the remaining professional
features and final release checks. The full review remains incomplete.

# Review completion: typed cell conditions (2026-12-02)

Opt-in typed native comparisons, inclusive ranges, null/date/time rules and
cross-field conditions now complement legacy text matching. OnFormatCell adds
application formatting after the first matching rule. Selection/header styling,
native numeric digits and timestamp fractions are preserved; DFM condition
persistence and independent collection copying are corrected. See the
[typed condition contract](design/TYPED_CELL_CONDITIONS.md).

Next review work: multi-level row grouping and group subtotal rows, remaining
professional features and final release checks. The full review remains open.

# Review completion: native grouping (2026-12-02)

A separate read-only band model now projects admitted native CDS/FDMemTable views
inside the grid: up to eight grouping levels, merged keys, expand/collapse,
bookmark navigation and checked Count/Sum/Avg/Min/Max subtotal bands. The source
dataset stays bound. Definitions persist through DFM and optional schema-v2 JSON.
See the [grouping contract](design/ROW_GROUPING.md) for snapshot costs, native
tracking admission and editing/export/painting limitations. This is the first
native grouping implementation; arbitrary provider views and grouped editing
remain outside it.

Next review feature: checkbox row selection. The full review and final release
verification remain open.

# Review completion: checkbox selection (2026-12-02)

The ordinary grid now has opt-in indicator checkboxes and keyboard toggles backed
by SelectedRows, sharing selected totals/exports. Checkbox actions guard edits,
validate bookmark scope and retain readable selection colors. Definitions persist
through DFM and an optional layout key. See the
[selection contract](design/CHECKBOX_ROW_SELECTION.md). Native selection gestures
still apply; cross-page key checklists and grouped selection remain separate.

Next review feature: user-defined summary expressions. The complete review and
final release verification remain open.

# Review completion: summary expressions (2026-12-02)

ColumnInfo now accepts bounded native decimal formulas with row arithmetic and
SUM/AVG/MIN/MAX/COUNT, including weighted ratios. They share the existing client
scan and integrate with explicit local/selected scopes, group subtotal bands,
scoped export footers and DFM/optional column JSON. Diagnostics and publication
guards prevent stale or invalid numeric output. See the
[expression contract](design/SUMMARY_EXPRESSIONS.md). SQL pushdown, scripting and
incremental formula deltas remain outside this stage.

Next review feature: column filter row. The complete review and final release
verification remain open.

# Review completion: column filter row (2026-12-02)

Opt-in FilterRowVisible adds per-field draft editors below ordinary native titles,
with explicit apply/cancel/clear, inline errors, shared exact filtering, source edit
protection and saved OR/global-search guards. Geometry follows scrolling/frozen/RTL
columns; mode persists in DFM/optional layout JSON. See the
[contract](design/COLUMN_FILTER_ROW.md) and [batch 15](audits/REVIEW_COMPLETION_BATCH_15.md).

Final matrix: 1212 discovered / 1210 passed / 2 existing ignores in each of four
configurations; 40 new cases, 23 actual Firebird cases each and 20 successful
rebuilds. Next review feature: multi-line cell rendering. Full review and release
certification remain open.

# Review completion: multi-line cells (2026-12-02)

Per-column WordWrap and uniform DataRowLines add wrapped Unicode/memo/display
text with explicit newlines, clipped cells, existing colors/custom drawing and
font/DPI-aware sizing. No record scan is required to determine heights. DFM and
optional layout JSON persist the settings; the feature demo shows wrapped Notes.
Filter-editor focus/showing now survives layout updates. See the
[contract](design/MULTILINE_CELLS.md) and [batch 16](audits/REVIEW_COMPLETION_BATCH_16.md).

Final matrix: 1270 discovered / 1268 passed / 2 existing ignores in four
configurations; 58 new cases, 23 actual Firebird cases each and 20 successful
rebuilds, plus four feature-demo builds. Next: master-detail expandable rows.
Full review and release certification remain open.

# Review completion: master-detail rows (2026-12-02)

Opt-in MasterDetail settings and OnLoadDetails add lazily expanded native master
records with independent child headers/rows, bounded snapshot ownership, exact
keys, validated bookmark navigation and error/retry. Source/context changes clear
expansions; children stay outside master totals and export scopes. DFM/optional
layout JSON store configuration, and the feature demo has a toggle. See the
[contract](design/MASTER_DETAIL_ROWS.md) and [batch 17](audits/REVIEW_COMPLETION_BATCH_17.md).

Final matrix: 1339 discovered / 1337 passed / 2 existing ignores in four
configurations; 69 cases, 23 actual Firebird cases each and 20 successful matrix
rebuilds plus four feature-demo builds. Next: column band headers. Full review and
release certification remain open.

# Review completion: column band headers (2026-12-02)

Opt-in ColumnBandsVisible and bounded HeaderBandPath metadata add nested merged
labels above ordinary leaf titles. Frozen/scrolling fragments, visibility/order,
DPI/fonts, filter editors and data heights are coordinated without source scans.
Leaf sorting/filtering/resize/reorder remains native, while band labels are inert.
DFM/optional layout JSON and the feature demo are updated. See the
[contract](design/COLUMN_BAND_HEADERS.md) and [batch 18](audits/REVIEW_COMPLETION_BATCH_18.md).

Final matrix: 1399 discovered / 1397 passed / 2 existing ignores in four
configurations; 59 band tests, 41 filter-row tests, 23 actual Firebird cases each
and 20 successful matrix rebuilds plus four demo builds. Next: grid-specific PDF
printing. Full review and release certification remain open.


# Review completion: grid-specific PDF printing (2026-12-02)

Implemented vefPDF/ExportToPDF and PDFOptions with native driver-independent
raster PDF pages, repeated headers/bands, wrapped text, reserved numeric widths,
page numbering and matching scoped master-record totals. The export dialog has
A4/Letter portrait/landscape choices; the feature demo saves landscape PDFs.
Cancellation/validation precede publication and files use atomic replacement.
Text is rasterized, not searchable/selectable; hierarchy presentation/custom
painting and rows taller than a page are outside this stage. This supersedes the
historical hide-the-PDF-stub decision. See the
[contract](design/GRID_PDF_PRINTING.md) and [batch 19](audits/REVIEW_COMPLETION_BATCH_19.md).

Final matrix: 1445 discovered / 1443 passed / 2 existing ignores in all four
configurations, 46 PDF cases, 23 actual Firebird cases per suite, twenty standard
rebuilds and four isolated demo rebuilds. Independent strict parsing and rendered
inspection cover A4 portrait and Letter landscape PDFs from Win32/Win64.
Next: Export to VittixReport. Full review and release certification remain open.
