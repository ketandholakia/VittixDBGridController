# Changelog

All notable changes to Vittix.DBGrid are documented here. Releases older than
v1.0.3 were published before this file existed; their notes live in the GitHub
releases only.

## [Unreleased]

### Changed

- CI builds and tests with Delphi 13 Florence instead of Delphi 12 Athens.

### Fixed

- A `SummaryExpression` set in code showed "Invalid value" after
  `Controller.Refresh` when the totals were otherwise up to date.
- Grouped rows stayed white in dark VCL styles. The selected row of the
  master-detail view now follows the style too.

Totals and selection

- With two or more rows selected the grid repainted without end.
- Totals of selected rows failed on decimals with more than four places and on
  columns without a field.
- Moving through the records no longer recalculates the totals.
- Copying a total copied its label instead of the value.

Sorting

- An index the application had set was lost when the grid sorted or refreshed.
  It now returns when the sort is switched off.
- Sorting the detail side of a master-detail link failed.
- The numbers for sorting by several columns were drawn as black blocks.

Filters

- A number typed with a dot where the decimal separator is a comma was read
  without it (`>1.5` became `>15`). Misplaced thousands separators are no longer
  dropped.
- "(Blank)" missed empty values, and "Not Equals (Blank)" found every row.
- "Clear filter" on a column failed while a filter set was active.
- Saving a filter set with several OR groups kept only the first.
- Deleting the active filter set left rows hidden with nothing to show why. The
  filter now stays visible as "Unsaved filter".
- The saved filters menu applied the wrong set, or none, for some names.
- Choosing an entry from the history could repeat its operator (`>=>=4`).
- Enter in the filter window accepted invalid input.
- Accented letters now ignore case, and currency symbols that contain a dot
  (`Rs.`) are recognized.

Editors, columns and layout

- Popup editors opened on a grid without `dgEditing`.
- OK did nothing in the pick list, number and lookup editors.
- Columns with a real lookup field could not be edited with the lookup editor,
  and opening it moved the record in the lookup dataset.
- A change to the value made in `OnValidateCell` was ignored for memos and dates.
- Cancel in the column chooser did not restore the columns after a change of
  order or a reset.
- A saved layout could not be loaded after a column was removed.
- `FrozenColumns` was lost when the dataset closed, or when set before it opened.
- Assigning another `DataSource` dropped the filter and sort.

Server mode, pages and export

- A failed query while clearing a server filter or sort could leave the query
  closed. The previous view is now put back and the error is raised.
- Loading a layout did not sort on the server.
- A new `SQL.Text` set by the application was replaced by the old query.
- A failed sort or filter removed the server filter that had worked.
- Clearing a filter or sort moved to the first record.
- `TVittixPagedDataSet.HasMore` was wrong while a filter was on, and clearing the
  last filter did not bring back scrolling over all pages.
- `ExportToString` failed with file encodings other than UTF-8, and `ftSingle`
  and `ftExtended` fields used the local decimal separator.

### Added

- `Controller.ClearColumnFilter(FieldName)` removes the filter of one column,
  also when it is part of a filter set.

### Features demo

- New layout: a list of features to switch on and off, each with a short
  explanation and its code. Grouping, the filter row, checkboxes, frozen columns,
  colored cells and calculated totals can now be tried. The welcome message is
  gone.
- Fixed: the style box offered only the system style, pasting did not work, and
  the filter status showed "Active" without a filter.

## [2.3.0-rc.1] - 2026-12-24

Release candidate. See the
[release notes](docs/releases/V2_3_0_RC1_RELEASE_NOTES.md) for a summary and the
[upgrade guide](docs/releases/V2_3_0_UPGRADE_DRAFT.md) before updating.

### Installer

- Fixed: the installer never added the library path or registered the
  design-time package. The 2.2.0 installer has this fault.
- `build-installer.ps1` takes the packages it just built. It looked in the IDE's
  shared folder, where it could find outdated ones or none. Building for several
  Delphi versions no longer mixes up their packages.
- Setup contains only the Delphi versions it was built for: Delphi 12 for this
  release. Internal audit documents are no longer installed.
- Package and demo version numbers now match the release.

### Column settings

- `AllowColumnSettings := True` adds "Column Settings..." to the header menu.
  Users can change a column's caption, fonts, colors, alignment, width, order,
  visibility, freezing, display format, footer total and export options, plus
  the grid's footer, filter row, bands, row shading and lines per row. Off by
  default; `Controller.ShowColumnSettings` opens the dialog from code.
- Changed fonts, colors and alignments are saved in layouts as `style`, and are
  available in code as `ColumnInfo.Style`. Existing layouts still load.
- Clearing `TitleCaption` or `DisplayFormat` and applying a layout now brings
  back the column's original caption or format.
- `ColumnInfo.FooterPrefix` and `FooterSuffix` put text around a column's footer
  total and group subtotals, on screen and in exports. Also in the dialog, and
  saved in layouts.
- The footer's "Overflow", "Invalid value" and "Unsupported" can be translated.
- Fixed: `&` in a footer text was drawn as an underline.
- New units `Vittix.DBGrid.ColumnStyle.pas`, `Vittix.DBGrid.ColumnSettings.pas`
  and `Vittix.DBGrid.ColumnSettings.Dialog.pas`, which projects that list source
  units explicitly must add.
- Fixed: the header menu opened at the wrong place on the screen.

### Columns frozen at the right

- `RightFrozenColumns`, `FreezeFromColumn` and a header menu item keep the last
  visible columns at the right edge. Saved in layouts as `pinnedRight`. Off by
  default.
- `UnfreezeAll` and the header menu's Unfreeze clear both regions.
- Fixed: with a hidden column, footer totals to its right were drawn under the
  wrong columns.

### Pasting cells

- `AllowPaste := True` lets Ctrl+V and Shift+Insert paste copied spreadsheet
  cells. All cells are validated before any row is written. Off by default.
- New `PasteText` and `PasteFromClipboard`. New unit
  `Vittix.DBGrid.Paste.pas`, which projects that list source units explicitly
  must add.

### Localization

- User-visible texts are `resourcestring`s in the new unit
  `Vittix.DBGrid.Strings.pas`. The English wording is unchanged. Projects that
  list source units explicitly must add it.

### Cell tooltips

- `CellTooltips := True` shows a cell's full text as a hint when it does not
  fit. Off by default.

### Checklist filter

- `FilterPopupStyle := vfpChecklist` opens a column filter as a searchable list
  of values with tick boxes. The default popup is unchanged.
- New operators `@in:` and `@notin:` hold the selection. Older versions read
  them as Contains and match nothing.
- New `FilterListMaxValues` and `OnGetFilterValues`. The filter row summarises
  list filters, and `ApplyColumnFilterText` allows them up to 65,536
  characters.
- Server filtering translates list filters on text and unformatted integer
  columns; others run on the client.
- `TVittixSQLFieldInfo` has a new `CustomDisplayText` field.
- Fixed: the filter set dialog showed an empty value when loading a condition
  for editing.

### Filter popup value list

- The list offers values as the column displays them, so picking one matches on
  columns with a `DisplayFormat` or `OnGetText`. Operators that parse their
  operand (numeric and date comparisons, date equality) still list the stored
  values, and the list follows the chosen operator.

### Server mode and footer fixes

- A provider bound to a different dataset than the grid's no longer raises
  from the footer totals, and no longer takes over sorting in `vcmServer`;
  both stay on the client. `IVittixBoundDataProvider` is a new optional
  provider interface; `TVittixFireDACProvider` implements it.
- `ClearFilters` removes the footer's filter set name.
- A filter or search applied after a server sort stays on the server. It fell
  back to the client with "the query contains ORDER BY".
- Hiding a grid now hides its footer.
- Features demo: Server and Auto modes show a grid bound to the SQLite query.

### Internal: controller split

- Move layout auto-save, scoped/server aggregation, server filter and sort
  routing, saved filter sets and shared state out of
  `Vittix.DBGrid.Controller.pas` into `Vittix.DBGrid.Controller.*` units.
  The public API is unchanged. Projects that list source units explicitly
  must add the five new units.

### Release preparation: correctness and compatibility

- Preserve stored native integral,Currency and BCD/FMTBCD digits in raw export
  and clipboard paths;format native decimals before applying display masks.
  JSON remains numeric;floating source fields retain approximate formatting.
- Apply the owner-approved XLSX policy:high-precision native values exceeding
  15 significant digits become text cells;ordinary values stay numeric. Text
  cells preserve digits but lose ordinary numeric formula behavior.
- Preserve pending dataset edits during export,filter/sort,selection totals/copy
  and filter teardown;defer native filter restoration until explicit edit
  completion. Copying follows the grid's current source binding.
- Verify copied actual v2.2.0 consumer/DFM compatibility and retain rebuild/
  migration guidance. Add110 regressions,including fixed-seed independent
  incremental oracles. Precise display formatting has a measured performance
  cost requiring review. Financial production remains NO-GO;see the
  [Stage2 report](docs/releases/V2_3_0_RELEASE_STAGE_2_REPORT.md) and
  [upgrade draft](docs/releases/V2_3_0_UPGRADE_DRAFT.md).


### Grid-specific PDF printing

- Implemented vefPDF and ExportToPDF with driver-independent native GDI raster
  pages, lossless PDF image streams, repeated headers/bands, wrapped rows, page
  numbering and matching scoped footer totals.
- Added PDFOptions for A4/Letter, orientation, margins, font, DPI, title and page
  limits. Numeric widths are reserved; content that cannot fit raises instead
  of clipping. Exact numeric cell formatting avoids Double conversions.
- Added file-only PDF export dialog choices and a landscape Print PDF demo action.
  Generation stages output before publishing and supports cancellation/atomic
  file replacement. Text is rasterized, not searchable/selectable; hierarchy
  presentation/custom drawing is outside this stage.
- See the [PDF printing contract](docs/design/GRID_PDF_PRINTING.md).

### Column band headers

- Added opt-in ColumnBandsVisible and per-field HeaderBandPath, with up to eight
  nested levels, adjacent-prefix merging and frozen/scrolling clipping.
- Kept leaf-title sorting/filtering, native resize/reorder, filter editors and
  data-row sizing separate from inert band labels. Added geometry APIs and
  DFM/optional layout persistence, plus Customer/Order bands in the feature demo.
- Corrected filter editor geometry to retain native hidden-column slots.
- See the [band-header contract](docs/design/COLUMN_BAND_HEADERS.md).

### Master-detail expandable rows

- Added opt-in MasterDetail settings, lazy OnLoadDetails callbacks and an inline
  read-only projection with expandable masters, child headers and records.
- Preserved exact integer/string key identity, bounded master/child snapshots,
  original-bookmark navigation and master-only totals/export scopes. Invalid source
  or loader contexts reject publication; edits are not implicitly posted.
- Added DFM/optional layout persistence, retry/error feedback, grouping suspension,
  native input/lifecycle coverage and a feature-demo toggle.
- Corrected stale placeholder cells after invalidation and prevented restoring
  positional bookmarks across source view changes during display callbacks.
- See the [native master-detail contract](docs/design/MASTER_DETAIL_ROWS.md).

### Multi-line cell rendering

- Added opt-in ColumnInfo.WordWrap and Grid.DataRowLines (1..32), with clipped
  Unicode word wrapping, explicit line breaks, memo content and existing display
  formatting/alignment. Row heights follow visible fonts and DPI without scanning
  dataset records; native titles, filter band and footer reservations remain.
- Preserved custom drawing ownership, conditional/selection styling and native
  editing. Added DFM/optional layout JSON persistence and updated the feature demo.
- Kept filter editors visible and focused during layout changes by removing
  unnecessary hide/show cycles. Corrected the demo's absolute source search paths.
- See the [multi-line contract](docs/design/MULTILINE_CELLS.md).

### Column filter row

- Added opt-in FilterRowVisible with per-field draft editors below native titles,
  Enter/Escape/Ctrl+Delete handling, inline errors and shared filter routing.
- Preserved drafts through column layout changes; protected dataset edits, saved
  OR groups, global search and conflicts with externally changed filters.
- Persisted the presentation flag in DFM/optional layout JSON. See the
  [filter-row contract](docs/design/COLUMN_FILTER_ROW.md).

### User-defined summary expressions

- Added ColumnInfo.SummaryExpression with bounded decimal arithmetic, native stored
  field operands, SUM/AVG/MIN/MAX/COUNT and row/product/ratio formulas.
- Integrated formulas into the existing client scan, explicit local/selected scopes,
  grouped subtotal bands and scoped export footers; added diagnostics and DFM/JSON
  persistence. Unsupported server routes reject rather than total a fetched subset.
- Kept formula footer scope stable across native selection changes; expression text,
  output-scale changes, edit-state recalculation and failed scans invalidate formula values.
- See the [expression contract](docs/design/SUMMARY_EXPRESSIONS.md) for syntax,
  decimal bounds, rounding, source admission and current limits.

### Checkbox row selection

- Added opt-in indicator checkboxes and Space/Ctrl+Space toggles using the native
  SelectedRows store, with immediate selected-total refresh and edit-state guards.
- Preserved checkbox selection colors, indicator/column geometry and native
  selection gestures; added DFM and optional layout JSON mode persistence.
- Validated filter/index/binding scope before selected operations, resetting stale
  positional checks and rejecting unscoped page bookmarks. See the
  [selection contract](docs/design/CHECKBOX_ROW_SELECTION.md) for paging and input limits.

### Native grouped rows and subtotals

- Added opt-in read-only native CDS/FDMemTable grouping with one to eight levels,
  noncontiguous-key merging, expand/collapse and original-bookmark detail navigation.
- Added per-group Count/Sum/Avg/Min/Max with native exact arithmetic, explicit
  failure states and independent extrema that do not perform unrelated sums.
- Added committed-write invalidation, coalesced refresh/error recovery, record
  limits and DFM/optional layout JSON persistence. The normal dataset remains bound.
- See the [grouping contract](docs/design/ROW_GROUPING.md) for source admission,
  snapshot costs and the boundaries of this read-only presentation stage.

### Typed conditional formatting

- Added opt-in native typed comparisons, inclusive ranges, null predicates, ISO
  date/time/timestamp rules and cross-field evaluation while preserving text defaults.
- Added OnFormatCell after declarative rules, preserving selected/header styling.
- Corrected DFM condition persistence, independent collection assignment and owned
  condition lifetime; condition JSON loads atomically with validated operators.
- See the [typed condition contract](docs/design/TYPED_CELL_CONDITIONS.md) for
  supported native classes, exact/approximate numeric semantics and callback use.

### Controller extraction and binding safety

- Extracted native data-link dispatch, type-ahead search, persistence and renderer
  state into four collaborators while retaining the controller facade and DFM API.
- Preserved Unicode/input policy, application event senders/order, atomic layout
  writes, lazy saved-set recovery and layout read-lock lifetime.
- Guarded a pre-existing nil-dataset resize during datasource removal/footer
  teardown, with matched lifecycle and serialized-artifact regressions.

### Opt-in incremental aggregation

- Added lazy native ClientDataSet/TFDMemTable committed mutation tracking, Count,
  integer Sum/Avg, legacy Currency/BCD and bounded exact decimal updates. IncrementalAggregation defaults
  to False; unsupported and uncertain cases retain full scans/provider routing.
- Preserved application event chains, cancellation, validation failures and
  wrapper/dataset lifetimes; bulk writes coalesce to one fallback scan.
- Retained a forced full-scan oracle and added independent-result, mutation,
  lifecycle and 100,000-row/500-edit scan-count regressions for both containers. See the
  [incremental contract](docs/design/INCREMENTAL_AGGREGATION.md) for scope limits.

### Data scopes and full-dataset operations

- Added explicit current-page, filtered-dataset, entire-dataset and selected-row
  scopes for aggregation and export, with compatibility defaults.
- Added optional independent-cursor and scoped-aggregate provider capabilities;
  FireDAC unfiltered totals ignore fetch paging, and page-loader exports acquire
  the full source without changing the displayed page/bookmarks.
- Matched explicit export footers to their operation scope in all seven formats;
  explicit grid scopes honor the configured aggregation rather than selection SUM.
- Retained current application parameters/macros across operations, rejected
  generated filter-parameter collisions and stale SQL ownership, and protected
  aggregate execution from intermediate filter/sort requery publication.
- Added persisted export-scope selection, cancellation/retry coverage and selector
  geometry checks at 100/125/150/200 percent scaling.

### Strict exact server filtering

- Added optional exact-filter provider preflight/apply capability; existing
  interfaces and record layouts remain intact.
- FireDAC admits bounded native integer/BCD relations/ranges and numeric NULL
  predicates. Unsupported display/global semantics, application refinements and
  provider/query errors invalidate totals without a client fallback in Server/Auto.
- Preserved native four-place decimal MIN/MAX returned as Currency variants in
  exact aggregate mapping; floating and high-scale narrowing remain rejected.

### Server aggregate safety (review completion work)

- Server footer AVG requests SUM/count, retaining the same checked native
  integral/Currency/BCD representation as client totals. Monetary AVG rounding,
  native overflow and decimal precision failures are verified on actual Firebird.
- Match provider entries by field/operation and validate counts/mappings before
  publishing the complete result array. Exceptions, declined scope and incomplete
  or invalid results clear all previous totals and propagate without local fallback.
- Snapshot provider/dataset activation and column mapping during fetch. A deferred
  datasource replacement rebinds before retry, including changed field types.
- FireDAC reads native counts into Int64 internally; the unchanged public legacy
  Integer transport checks capacity explicitly. Exact results keep the wide path.
  Query results publish only after mapping and resource cleanup complete.
- Native signed/unsigned numeric conversion and Currency precision/capacity
  boundaries have standalone Win32/Win64 checks. Backend count capacities remain
  backend-specific; no billion-row backend execution is claimed.
- SQLite decimal aggregate expressions that return floating values now explicitly
  fail checked legacy monetary mapping. This replaces the former approximate
  Currency conversion. Native count and temporal results remain independently usable.

### Native numeric filter correctness (review completion work)

- Stored native integral/BCD/FMTBCD relations and ranges now compare exact
  operands/values in both numeric modes. Invalid native operands explicitly
  fail; textual equality and persisted operator syntax remain unchanged.
- Default controller RefreshFiltering reapplies active predicates. Failed native
  filters clear previous totals and latch invalid publication until recovery.
- SQL integer thresholds use typed Int64 parameters with fractional/out-of-range
  rewrites and explicit BIGINT context (SIGNED for MySQL). Native Firebird decimal
  comparisons require validated source precision/scale, preflight common exact
  capacity and bind native FMTBCD with explicit metadata and CAST context.
- Added an overload carrying separate numeric domain metadata; existing field,
  parameter and result record layouts remain unchanged. Unknown/unsupported
  decimal domains decline before a requery rather than silently rounding.
- Explicit exact controller server routing is still separately gated; current
  verified server changes operate through the existing provider route.

### Legacy financial safety (review completion work)

- Legacy integral and Currency SUM/AVG now raise `EIntOverflow` before
  accumulation overflows, leaving cleared results and balanced controls.
  MIN/MAX no longer perform irrelevant integer/Currency SUM arithmetic.
- Legacy native BCD/FMTBCD aggregation requires an exact round trip through
  Currency. Values outside its capacity raise `EIntOverflow`; loss of decimal
  digits raises `EInvalidOp`. Sums use checked scaled arithmetic and never
  silently demote exact decimals to Double. Use exact aggregation for wider or
  higher-scale native decimal values. Successful safe legacy result types remain.
- Legacy scan bookmark restoration now guarantees `EnableControls` even when
  restoring or releasing the bookmark raises, including footer selection scans.
- Grid messages now reach footer synchronization through a `WndProc` override.
  The controller never captures or replaces the grid's `WindowProc`, so external
  chained hooks can survive controller deactivation and destruction. The public
  `InstallWindowProc` entry point remains as a compatibility no-op.
- Footer selection totals share the checked legacy accumulator. Exact selection
  totals bypass legacy arithmetic and enforce the same native-source trust rules
  as dataset totals; Currency/custom sources cannot be presented as exact.
  Native high-scale decimal and promoted integer selected totals stay available.
  Selection counts count non-null values; exact nonnumeric selections show COUNT.
- Numeric footer masks format integral, Currency and native BCD Variants through
  native decimal formatting, preserving digits before applying the mask. This
  corrects large integer/decimal display rounding caused by floating conversion,
  including selection totals. Approximate floating results keep their float path.
- These are intentional corrections to previously silent wrong results.
  Floating-backed Currency source retention and remaining numeric filtering
  defects are separate unresolved issues; this does not declare release readiness.

### Exact numeric filtering - Phase 3 Checkpoint B8

- Added independent opt-in controller `FilterNumericMode` and standalone engine
  `NumericMode`. Legacy remains the default. Stored integral and native bounded
  BCD/FMTBCD relational/range comparisons preserve exact operands and values;
  textual equality, persisted expressions, date behavior and schemas are unchanged.
- Added strict locale-aware decimal compilation, explicit unsupported-source and
  server/auto rejection, latched callback errors and invalid aggregate publication.
  Floating-backed Currency and numeric calculated/lookup relations are unsupported.
- Corrected provider fixture lifetime, unsupported aggregate fallback/publication,
  server activation invalidation, empty compiled groups and exact client reapply.
- Verified accepted identities with integrated exact aggregates, isolated Firebird
  financial boundaries, SQLite affinity and four Delphi 12 build/test configurations.
  Measured 1K–100K legacy/exact filtering on both local dataset types; legacy
  wrong-result cases remain tracked as release blockers. Win64 Firebird and Delphi
  10.3 remain unverified. See the B8 implementation audit for evidence and limits.

### Exact aggregation — Phase 3 Checkpoint B7

- Added opt-in exact aggregation mode, exact result status/kind declarations,
  controller/engine accessors and a focused exact TBcd/Int64 accumulator unit.
- Legacy mode remains the default and existing `TVittixAggregation` layout,
  enum ordinals and successful legacy result behavior remain unchanged.
- Added exact AVG scale and half-even rounding support, exact footer status labels
  and exact FMTBCD formatting. Server aggregation is bypassed in exact mode until
  provider exact mapping is complete.
- Added exact Integer/LargeInt, FMTBCD and mode-switch regressions. See
  `docs/audits/PHASE_3_B7_EXACT_AGGREGATION_IMPLEMENTATION.md`.

### Performance and investigation — Phase 3 Checkpoint B

- Avoid unused filter display conversion for eligible built-in numeric/date/null
  predicates. Preserve display-dependent equality/string behavior and custom
  handlers. Exact numeric legacy conversion remains explicitly characterized,
  with formatting elision counted separately from safe typed evaluations.
- Rebuild stale field caches through free notifications, snapshot column identity
  and field name, and recompile operands after relevant locale changes.
- Honor the benchmark dataset selector in core scenarios; add accepted-identity
  oracles, integer/float/Currency/LargeInt cases and opt-in compilation/dispatch
  diagnostics. Preserve Phase 2 and Checkpoint A reference results.
- Add a frozen test evaluator, differential/independent regressions, test-only
  bounded decimal prototypes and real isolated Firebird numeric mapping probes.
- Proposed exact aggregation architecture is at the owner approval gate. No
  production aggregation, public record, AVG/overflow policy or result contract
  changed. See `docs/audits/PHASE_3_CHECKPOINT_B.md` and the two design documents.

### Performance — Phase 3 Checkpoint A

- Skip identical ClientDataSet sorting only after validating activation generation,
  successful application and the active index definition. Recover prior ordering
  on failed toggles; clear indicators if recovery is unavailable.
- Reuse a bounded CSV/TSV row builder, avoid redundant numeric parsing for formula
  protection, cache XML tag names and avoid escape builders for unchanged XML/JSON
  strings. Output formats, encodings, financial arithmetic and public APIs remain
  compatible.
- Added sort/export operation counters (disabled by default), lifecycle and failure
  regressions, and reproducible byte/logical export comparisons. See
  `docs/audits/PHASE_3_PERFORMANCE_OPTIMIZATION.md` for measurements and limitations.

### Added

- **Opt-in performance diagnostics** (`source\Vittix.DBGrid.Diagnostics.pas`).
  An internal, process-wide instrumentation unit: cumulative counters and
  `TStopwatch` tick accumulators for aggregation, filtering, sorting,
  grid painting/cell drawing, footer layout/paint, controller refreshes,
  exports, distinct-value scans, FireDAC provider round trips and page
  loads. Disabled by default; the off path costs one branch per
  instrumented site (no allocations, no locks, no logging, no disk IO, no
  history). `TVittixDiagScope` is a stack record with exception-safe,
  idempotent timing. No published properties and no API changes; the
  existing per-engine `FullScanCount` stays. Instrumentation overhead is
  measured, not assumed (see the Phase 2 baseline audit).
- **Standalone benchmark application** under `benchmarks\`
  (`VittixDBGridBenchmarks`): deterministic synthetic accounting/ERP
  datasets (1,000-100,000 rows, 10-40 columns, opt-in 1,000,000 stress
  size), aggregation/filter/sort/render/export/provider/memory scenarios
  with correctness checks, JSON + CSV output with environment metadata,
  locale-independent numbers and a documented comparison procedure. It is
  separate from the regression suite and never runs as part of a
  functional build.

### Tests

- Phase 2C (see docs/audits/PHASE_2_PERFORMANCE_BASELINE.md): seven
  diagnostics tests - opt-in gating (disabled counters stay zero), Reset
  semantics, scope idempotence, stable metric names, and two deterministic
  operation-count checks (aggregation scans/rows on 100 records; filter
  evaluation/accepted counts). Suite: 557 found, 555 passed, 2 ignored.

### Docs

- `docs/audits/PHASE_2_PERFORMANCE_BASELINE.md`: the Phase 2 performance
  baseline - hotspot inventory, instrumentation contract, measured
  scenarios, scaling, memory, Firebird coverage, instrumentation overhead,
  confirmed bottleneck ranking (PERF-001..) and the Phase 3 plan.
- `benchmarks\README.md`: prerequisites, build/run, configuration,
  Firebird setup, output formats, interpretation and comparison rules.

### Fixed

- **Server timestamp aggregates broke on the FireDAC SQLite backend.**
  Aggregate expression columns carry no declared type there, so a
  TIMESTAMP MIN/MAX arrives as the stored ISO text; assigning it straight
  into the TDateTime accumulator (which converts through Double) raised
  "Could not convert variant of type (UnicodeString) into type (Double)"
  and broke the footer for filtered timestamp columns. The server
  aggregate path now parses the ISO text invariantly and keeps typed
  varDate values untouched.

### Tests

- Phase 1.1 verification (see docs/audits/PHASE_1_1_VERIFICATION_GATE.md):
  chained WindowProc lifecycle contract test; financial precision suite
  (exact Currency 4-decimal sums, negative Min/Max/Sum, LargeInt exact
  beyond the Double limit, BCD overflow fallback, Currency AVG rounding,
  Null semantics); server parity tests for BIGINT beyond 2^53, negative
  DECIMAL Min/Max/SUM and TIMESTAMP aggregates; Firebird 5 integration
  over an isolated temporary database (exact DECIMAL sums, negative
  Min/Max parity, native TIME/TIMESTAMP parity) that skips with a
  printed notice where no bitness-matching Firebird client exists.
  Suite: 548 found, 546 passed, 2 ignored, 0 failed, 0 leaked on Win32
  and Win64, Debug and Release.

- Phase 2A baseline reconciliation (see
  docs/audits/PHASE_1_1_VERIFICATION_GATE.md, corrected in place): the
  Phase 1.1 LargeInt row had attached the server parity test's `+ 4096`
  term to the client test's result (client: `2^53+1 + 1 =
  9007199254740994`; server: `2^53+1 + 1 + 4096 = 9007199254745090` —
  both tests were and remain correct); the free-notification audit claims
  are corrected against the installed Delphi 12 RTL and two standalone
  probes (`tests/probes/`): the base `TComponent.Notification` removes
  the mutual entries in both death orders, so the Phase 1 destructor-side
  deregistrations are defensive hardening (they guard against survivors
  whose `Notification` override skips `inherited`, which would otherwise
  hang the dying watcher in `RemoveFreeNotifications`), and the exporter
  is created with a nil owner (the "same-owner no-op" premise was wrong).
  The DUnitX version shipped with RAD Studio 12 has no genuine runtime
  skipping, so environment-dependent Firebird skips stay notice-printed
  and integration coverage is reported separately (matrix column added).
  Two new regression tests pin the RTL notification semantics. Suite:
  550 found, 548 passed, 2 ignored, 0 failed, 0 leaked on Win32
  and Win64, Debug and Release.

### Build

- Generated output is isolated per platform and configuration under
  `build\<platform>\<config>\` (exe/bpl/dcp, DCUs in a `dcu\`
  subfolder) — switching between Win32 and Win64 no longer requires
  manually deleting in-tree DCU files. CI and the test build script
  point at the new locations; `/build/` is ignored.

- **Export left the dataset unfiltered on empty datasets.** With
  `ExportFilteredOnly = False` and an active filter, the export toggles
  filtering off for the scan; on an empty dataset `GetBookmark` returns
  nil and the cleanup early-exited on the missing bookmark, never
  restoring `Filtered`. The filter restore is now decoupled from the
  bookmark, the bookmark is released in a `finally`, and `GotoBookmark`
  is skipped for inactive datasets.
- **A failed export cleanup could leave dataset controls disabled.** If
  the cleanup raised (e.g. a filter handler raising while the export
  re-enabled filtering), `EnableControls` at the six export iteration
  sites was skipped. The restore and the controls re-enable now run in
  separate `finally` blocks at every site.
- **Controller went deaf after its dataset was destroyed.** Destroying
  the watched dataset detached the controller's data link from the
  grid's data source, so a later `DataSource.DataSet := NewDataset`
  rebuilt nothing (no sorting, filtering or footer aggregates) until the
  data source object itself was replaced. The notification now clears
  only the watched pointer; the data link stays registered.
- **Partial engine initialization could leak engines.** A failure while
  creating the sort/filter/aggregation engines or the footer now tears
  the partial set down (`CreateEngines` is all-or-nothing) instead of
  leaking the earlier instances into the next creation attempt.
- **Aggregation scan stops when the dataset deactivates mid-scan** (a
  dataset event handler closing the dataset during traversal) instead of
  walking a dead cursor.
- **Stale selection bookmarks no longer fail selection operations.** The
  footer selection-aggregate walk and the clipboard row copy skip
  `SelectedRows` entries whose bookmark is no longer valid (deleted
  rows, reloaded paging page) instead of raising mid-walk.
- **Server footer aggregates now match the client baseline for BCD and
  date columns.** BCD/FMTBCD sums keep the exact Currency accumulator
  (within the Currency range) instead of a float; date/time Min/Max stay
  `varDate` values instead of float serials; SUM/AVG on dates and
  aggregates of types the client ignores (boolean, blobs) stay Null
  instead of meaningless float conversions.
- **Dangling free notifications removed.** The exporter deregisters its
  free notifications from the grid/dataset on destruction (they are
  normally freed later), and the FireDAC pager bar deregisters from its
  pager. Phase 2A re-verification against the Delphi 12 RTL: the base
  `TComponent.Notification` already removes the mutual entries when either
  side dies, so this deregistration is defense in depth — it also guards
  against survivors whose `Notification` override skips `inherited`, which
  would otherwise hang the dying watcher's destruction inside
  `TComponent.RemoveFreeNotifications`. The grid auto-fit also releases
  its bookmark in a `finally`.

### Tests

- 11 new DUnitX regression tests covering the fixes above (dataset state
  restoration after export failures including a hostile `SetFiltered`
  double, empty-dataset exports, dataset-destroyed recovery, pending
  aggregation timer at controller destruction, aggregation callback
  exceptions and disable-nesting preservation, server-vs-client BCD/date
  aggregates on FireDAC/SQLite, exporter teardown notification
  symmetry). Suite: 535 found, 533 passed, 2 ignored, 0 failed, 0
  leaked on Win32 and Win64, Debug and Release; all three packages build
  on both platforms.

## [2.2.0] - 2026-11-29

### Added

- **Delphi 10.3 Rio support.** New `source\Vittix.DBGrid.Defines.inc` holds
  compiler-version feature flags and stops older compilers with a clear
  message. `Vittix.DBGrid.Styles` falls back to the application-wide
  `StyleServices` on 10.3 (per-control `StyleServices(AControl)` is used on
  10.4+). New `packages\D10_3` contains the runtime, FireDAC and design-time
  packages for 10.3; sources are shared with the Delphi 12 packages. Not yet
  built or tested on 10.3 by CI.

### Fixed

- **Provider state left dirty after a failed query.** `ApplyFilter` /
  `ApplySort` assigned `FLastWhere`/`FLastOrderBy` before the re-query ran;
  a failing re-query now leaves the last successful clause in place instead
  of re-wrapping the next sort/clear/apply with the failing one.
- **Provider destructor severed master-detail links.** `TVittixFireDACProvider.Destroy`
  set `FQuery.DataSource := nil`, but on `TFDQuery` that property is the
  master-detail parameter source (`MasterSource`); it is left alone now.
- **Server footer aggregates disagreed with the client on NULL columns.**
  `ServerAggregateRefresh` now derives `Count` as `COUNT(*) - NullCount`
  (= `COUNT(col)`, the client's non-NULL count) and AVG divides back
  exactly; AVG arguments are cast to FLOAT for SQL Server so integer
  columns do not truncate.
- **SQL Server LIKE escaping.** `[` is now escaped for `sdSQLServer` in
  conditions and global search, so user text cannot open a character
  class (`^` stays literal - it is only special right after `[`).
- **Header column resolution off by one.** `ResolveHeaderColumn` used
  `GetLeftCol + (ACol - FixedCols)`, but `DrawCell`/`MouseCoord` supply
  absolute columns; the mapping (now the public `ColumnAtGridCol`) is
  `ACol - IndicatorOffset`, fixing sort arrows, filter buttons and hover
  whenever the indicator was shown or the grid scrolled.
- **Hover state never cleared.** A `CM_MOUSELEAVE` handler resets the
  hovered header column; `MouseMove` repaints only the title row.
- **Dead `Notification` branch removed.** `TCustomDBGrid.Notification`
  clears `DataSource` before the grid override could compare, and the
  controller teardown already runs through the data link.
- **`vcmAuto` falls back on query errors.** A raised exception from
  `ApplyFilter`/`ApplySort` degrades to the client engine and fires
  `OnProviderFallback` with `error: <message>`; `vcmServer` keeps the
  `OnProviderError`/re-raise behavior (and the sort error path no longer
  touches a torn-down sort engine or leaves a stale `ServerSortActive`).
- **FireDAC macros preserved.** Macro values are snapshotted and restored
  by name across every SQL rewrite (wrap, restore, aggregate query);
  a leading `WITH` is rejected for SQL Server with a clear fallback reason.
- **Window-function `ORDER BY` accepted.** `OVER ( ... )` groups are
  stripped before the wrappability scan, so `ROW_NUMBER() OVER
  (ORDER BY id)` no longer forces a client fallback while a real
  top-level `ORDER BY` is still rejected.
- **Record preservation prefers primary keys.** `pfInKey` fields are used
  for the re-query `Locate` key; the fallback skips BLOB/memo/float/
  datetime fields whose variant comparison is unreliable.
- **Server global search matches client visibility.** `TVittixSQLFieldInfo`
  gained a `Hidden` flag the controller fills from column visibility;
  columns dropped by the global-search cap are reported through
  `GetLastFallbackReason` instead of silently ignored.
- **Row striping no longer reads `RecNo` per cell.** The stripe decision is
  cached per painted row and cleared on dataset changes, scrolls and
  layout changes; behavior is unchanged.
- **Footer refreshes coalesced.** Record-change notifications schedule one
  recalculation through a short one-shot timer; explicit `Refresh` calls
  and `DisableControls` bulk operations still recalculate synchronously
  and exactly once.
- **`AutoFitColumn` measures in cell fonts.** The caption is measured in
  the title font and the data in the column font, and the scan is guarded
  against re-entrancy.
- **`HookGrid` double-hook guard.** A second `HookGrid` no longer captures
  the installed hook as its "old" proc (which chained the hook to itself).
- **`DataSourceChanged` duplicate work removed.** The trailing
  `CreateEngines`/`Refresh`/`GridLayoutChanged` were no-ops behind the
  `FUpdating` guard; `HookDataSource` alone restores the full state.

### Changed

- **Delphi 10.3 Rio is documented as not CI-verified.** The CI workflow
  explains how to add a 10.3 job when a runner exists; the README and
  `Defines.inc` soften the claim accordingly.
- **Dead code removed** in the FireDAC provider (`WasOpen` flag and empty
  statement in `ApplySQL`, hint-silencing locals in `ClearFilter`).
- **Release archives stay clean.** `.gitattributes` export-ignore rules
  keep `.git`, `installer/payload`/`installer/output` binaries and demo
  `*.drc`/`*.dres`/`*.identcache` (plus `*.dcu`/`*.bpl`/`*.dcp`) out of
  tag archives.

## [2.1.0] - 2026-11-07

### Added

- **Design-time `ColumnInfo` and DPI awareness.** `ColumnInfo` is now
  published, streams into the DFM and opens with the collection editor;
  assigning a collection copies its entries. Runtime-only state
  (`FilterText`, `HasFilter`, `SortOrder`, `SortIndex`) is marked
  `stored False`, so new DFMs stay clean while old DFMs still load.
  `Loaded`/`SyncColumnInfo` continues to add missing entries without
  duplicating streamed ones. New `CurrentPPI`/`ScaleForPPI` helpers in
  `Vittix.DBGrid.Styles` drive DPI-scaled header glyphs and footer height;
  the grid overrides `ChangeScale` and handles `WM_DPICHANGED`. The CI
  workflow now builds and tests both Win32 and Win64.

- **Header sort arrows, filter indicators and context menu.** Title cells
  now draw an up/down sort arrow and, for multi-column sorts, the sort
  index. Columns with an active filter show a funnel; hovering a title
  shows a filter button that opens the existing filter popup. Right-clicking
  a title opens a header menu with Sort Ascending/Descending, Clear Sort,
  Filter..., Clear Filter, Freeze up to here/Unfreeze, Choose Columns...,
  Auto-fit Column and Auto-fit All. Double-clicking a title border auto-fits
  the column. New published `ShowSortArrows`, `ShowFilterIndicators` and
  `HeaderMenu` (all default True); with `HeaderMenu = False` the legacy
  right-click filter popup remains. Shift+click adds a multi-sort column
  (Ctrl stays as an alias). Glyphs are DPI-scaled.

### Changed

- **XLSX streaming and row limit.** The worksheet XML is written
  incrementally as UTF-8 to a temp stream and added to the zip from that
  stream instead of being accumulated in a `TStringList`/`TStringBuilder`
  and copied several times. `<cols>` is emitted first using grid-width or
  caption-heuristic widths (no data-driven pass). New options
  `XlsxRowLimit` (default 1,048,576, header/footer included) and
  `XlsxRowLimitAction` (`xraRaise` default / `xraTruncate`) prevent a
  corrupt workbook on oversized exports. Atomic swap, cancellation,
  progress and cursor restore are unchanged.

- **Filter engine compiles per-column conditions.** The classic per-column
  AND path is now compiled once into a condition group and evaluated with
  the same matcher as saved filter sets, removing the per-row re-trim,
  operator parse, Between split and date parse. Direct edits to
  `ColumnInfo.FilterText`/`HasFilter` while active are detected through a
  snapshot and recompiled. Every existing semantic is preserved (NULL vs
  empty, date comparisons, formatted-number parsing, global-search OR).
  Global search now examines visible columns only and skips memo/blob
  fields; the new `GlobalSearchIncludeMemo` option (default False, on the
  controller/engine) opts them back in.

- **Aggregation correctness and scan performance.** Client SUM/AVG/MIN/MAX
  now cover `ftShortint`, `ftByte`, `ftLongWord`, `ftSingle` and
  `ftExtended`, matching the server-side aggregates. `ftBCD`/`ftFMTBcd`
  accumulate in Currency while values and the running sum fit, avoiding
  Double drift (0.1 summed 1,000,000 times is exactly 100,000); larger
  values fall back to the Double path. MIN/MAX work for date/time fields
  and render with the field's `DisplayFormat`. Footer display honors the
  field `DisplayFormat`, and integer SUM no longer shows decimals. The scan
  writes each column's accumulator back once instead of copying the
  record every row, and skips the redundant per-record filter callback
  when the filter engine's OnFilterRecord hook already filters the dataset.

### Added

- **`IncrementalSearchMode` (default `ismAuto`).** Type-ahead search no
  longer consumes printable keys on an editable grid, so typing can start
  in-place editing again. `ismAuto` searches only when the grid cannot edit
  (no `dgEditing`, or the grid/column/dataset is read-only); `ismAlways`
  keeps the pre-2.1 always-search behavior; `ismOff` disables search. The
  existing `IncrementalSearch` Boolean still turns search off when False,
  so old DFMs load unchanged.

### Fixed

- **Footer no longer covers the last data row or the horizontal
  scrollbar.** The sibling footer panel used to be positioned over the
  bottom of the grid (`Grid.Top + Grid.Height - FooterHeight`), hiding the
  bottom of the last row and the native scrollbar. The grid now reserves
  the footer height at the bottom of its client rect in `WM_NCCALCSIZE`
  (`SetFooterReserve`); the panel is placed in the freed strip below the
  scrollbar. The grid's outer bounds, `Align` and anchors are untouched, no
  published/DFM state changed, and `FooterVisible = False` (or panel
  destruction) restores the full client area. Footer column alignment,
  hit-testing, frozen columns, styles, BiDi and DPI scaling are unchanged.

- **FireDAC provider keyword scan.** `CheckWrappable` now normalizes
  CR/LF/TAB whitespace and strips string literals, `--` line comments and
  `/* */` block comments before checking for `UNION`, `ORDER BY`, `EXEC`,
  `EXECUTE` and `CALL`. Queries with a multi-line or tab-separated
  `ORDER BY`/`UNION` are now correctly declined instead of being wrapped,
  while keywords that only appear inside literals or comments no longer
  trigger a false fallback. The intentionally over-rejective handling of
  `ORDER BY` (including subqueries) is unchanged.

- **Featured demo startup.** `CreateStatusLookup` now runs before the
  dataset is created so its persistent fields are added while
  `ClientDataSet1` is still closed (fixes "Cannot perform this operation
  on an open dataset"), and the FireDAC SQLite vendor library
  (`sqlite3.dll`) is copied next to the demo executable via a post-build
  step so the server-side demo loads without a manual DLL install.

## [2.0.0] - 2026-10-28

### Added

- **Server-side filter/sort provider (opt-in).** Large datasets can now
  push filtering and sorting into the database as parameterized
  WHERE / ORDER BY instead of evaluating OnFilterRecord per row on the
  client. **Client-side behavior is unchanged and remains the default and
  the correctness baseline: applications that never set the new
  `FilterMode` property see exactly the 1.4 behavior.**
  - New `Vittix.DBGrid.Provider` unit: `TVittixSQLBuilder` (pure,
    dataset-free SQL generation) and `IVittixDataProvider` (the interface
    the controller calls). New published grid property `FilterMode`
    (vcmClient default / vcmServer / vcmAuto — one property governs filter
    AND sort, since a hybrid split would mean two re-queries per change
    and two disagreeing row orders). New controller `Provider` property
    accepts application-supplied providers; events
    `OnProviderFallback(Sender, Reason)` and
    `OnProviderError(Sender, E, var Handled)` surface declines and failing
    queries.
  - SQL generation per dialect (ANSI, Firebird, SQLite, MySQL/MariaDB,
    PostgreSQL, SQL Server): quoted and validated identifiers (unknown
    field names are rejected, never passed through), UPPER-LIKE
    case-insensitive matching with `ESCAPE`, `NULL`/blank/Between/comparison
    operators, typed date/number/boolean parameters (user values never
    appear in the SQL text — injection payloads stay in parameters by
    construction), explicit `NULLS FIRST/LAST` on PostgreSQL/Firebird and
    documented defaults elsewhere, AND-within/OR-between group semantics
    with parenthesization, and a capped global search OR across text
    columns (20-column limit) that keeps its "replaces column filters"
    semantics. Operators that depend on client display text (formatted
    numbers, OnValidateFilter hooks) are reported "not expressible" so
    vcmAuto falls back.
  - New `Vittix.DBGrid.Provider.FireDAC` unit (separate
    `VittixDBGridControllerFD` runtime package so the core does not
    hard-depend on FireDAC): wraps the application's TFDQuery SQL as
    `SELECT * FROM (original) VITTIX_SUB WHERE ... ORDER BY ...`, restores
    the original SQL and parameter values on clear/mode switch/controller
    teardown and after a failing query, preserves the current record
    best-effort by field values, and computes footer aggregates with one
    `SELECT COUNT/SUM/AVG/MIN/MAX` against the same WHERE (client scan
    remains the fallback). Unwrappable shapes (UNION, top-level ORDER BY,
    semicolons, EXEC/CALL commands) are declined with a reason.
  - Integration: the filter popup, global search, saved filter sets,
    layout restore and header-click sort all route through the provider
    when a server mode is active; edits defer the re-query like the
    aggregation deferral; a failing query restores the previous state and
    fires `OnProviderError` (re-raises when unhandled); the footer shows
    "Server filter (dialect)" / "Client filter (fallback)" in the hint
    area; exports see the already-filtered dataset so `ExportFilteredOnly`
    is a no-op there; incremental search uses Locate on the loaded rows
    (type-ahead covers fetched rows only when FetchOptions limits the
    fetch).

- **Repository hygiene.** UTF-8 BOMs added to 11 sources containing
  non-ASCII text (previously compiled as ANSI mojibake); `*.dres`/`*.vrc`
  build artifacts ignored; one mixed-line-ending file normalized.

- **Demo.** A Data Mode combo (Client/Server/Auto) over an in-memory
  SQLite table of 100,000 rows with a live status label showing mode
  switch time.

### Changed (behavior)

- **`SetGlobalFilter` re-applies immediately in server modes too** (the
  1.4 fix covered client mode; the routing is shared now).
- **The client sort engine defers to the server** while a server sort is
  active: `IndexFieldNames` is cleared before the first server ORDER BY so
  it cannot re-sort the re-opened result client-side, and restored on
  fallback.
- **The controller unregisters its dataset FreeNotification on
  destruction**, so a dataset outliving its grid-owned controller no
  longer notifies a dead object (found by the new teardown tests).

### Removed

- **`TVittixDBGridColumnInfo.EditMask`** (introduced in 1.4.0, never
  consumed by any editor) is gone from the column info, the layout JSON
  writer and the docs. Layout files that carry an `editMask` key still
  load — unknown keys are ignored by the reader. `TVittixEditorKind` and
  the masked numeric editor itself are unaffected (they are driven by
  Min/Max/DecimalPlaces).

### Fixed

- **`SetGlobalFilter` while a filter set's OR-groups were active** did not
  re-route the conditions (server mode).
- **An empty OR-group ORed the whole filter away** server-side too
  (compile-time drop, matching the 1.4 client fix).
- **Sort-state restore no longer wipes an application's own
  `IndexFieldNames`** when no client sort had been applied.

### Tests

- 42 new tests: 29 dataset-free SQL-builder tests across all dialects
  (every operator, groups/parentheses, global search cap, typed
  parameters, ORDER BY NULL placement, LIKE escaping, injection payloads,
  unknown fields, not-expressible reasons) and 13 FireDAC/SQLite
  integration tests (client/server result equivalence, OR-groups, global
  search, multi-column sort, SQL restore on clear/destroy, vcmAuto
  fallback with reason, failing-query restore + error event,
  record preservation by key, server aggregates vs client aggregates,
  saved filter set and layout round trips in server mode, edit-state
  deferral, `ExportFilteredOnly` in server mode, and a 200k-row timing
  comparison) — 382 total.

## [1.4.0] - 2026-10-27

### Added

- **Saved filter sets with OR-groups.** The filter engine gains a group
  model: a set is an ordered list of groups, conditions inside a group are
  ANDed and groups are ORed (empty groups are ignored). Conditions reuse
  the existing operator-prefix syntax and the single operator table; each
  group is precompiled at apply time (parsed operator, folded needle,
  typed numeric/date values), so per-record evaluation no longer parses.
  The classic per-column AND behavior is exactly one implicit group and is
  unchanged.
- **New `Vittix.DBGrid.FilterSets` unit** with `TVittixFilterSet`,
  `TVittixFilterSetGroup`, and `TVittixFilterSetList` (add/replace, delete,
  rename, move up/down, find by name) with versioned JSON persistence
  written atomically (staged temp file, missing directories created). A
  corrupt file raises `EVittixFilterSetError` on every access until it is
  fixed — saved data is never silently dropped or overwritten.
- **Controller API:** `SaveCurrentFilterAs`, `ApplyFilterSet`,
  `DeleteFilterSet`, `FilterSetNames`, `FilterSetList`, `PersistFilterSets`,
  `ActiveFilterSetName` plus the new published grid property
  `FilterSetsFileName` (per-grid instance setting; empty resolves to
  `PersistenceRootPath\filtersets.json`). New events `OnFilterSetApplied`
  and `OnFilterSetsChanged` (controller and grid share storage).
- **Layout integration:** the layout JSON stores `activeFilterSet`
  (optional v2 field, no schema bump). Applying a layout re-applies the set
  when it exists and skips unknown names silently.
- **Saved-filters UI:** the filter popup gains a `Saved...` menu (apply a
  named set, save the current filters as..., open the manager) and a new
  modal `TVittixDBGridFilterSetManager` dialog (list, rename, delete,
  reorder, and a group/condition editor driven by the operator table).
  Both are style-aware. While a set is active its name shows in the
  footer's hint area; `ClearFilters` clears it.
- **Richer in-place editors (per-column).** New `TVittixDBGridColumnInfo`
  options: `EditorKind` (veNone default, vePickList, veLookup,
  veMaskedNumber), `PickItems` ("value=caption" pairs write the value to
  integer fields), `EditMask`, `HasMin`/`MinValue`, `HasMax`/`MaxValue`,
  `Required` and `DecimalPlaces`. The pick list, lookup (searchable list
  from the field's `LookupDataSet`, single key field) and masked numeric
  editors are modal popups opened by F2/double click; read-only columns
  and fields open nothing, and Esc cancels the edit cleanly. All options
  round-trip through the layout (optional v2 fields).
- **`OnValidateCell` validation** (controller, re-published on the grid):
  runs before any Vittix editor commits (memo, date, pick list, lookup,
  masked numeric) after the built-in Required/Min/Max rules; on
  `Accept = False` the message is shown and the editor stays open. The
  event receives `var NewValue` and may rewrite it.

### Changed (behavior)

- **The global search now re-applies immediately.** `SetGlobalFilter` while
  the filter engine was already active silently did nothing before (the
  `Active := True` assignment was a no-op), so typing a new global search
  kept the previous result. It re-filters now. Flagged as a bug fix below.
- **Non-ASCII type-ahead search takes the fast Locate path on wide string
  fields.** `ftWideString`/`ftFixedWideChar`/`ftWideMemo` fields compare in
  UTF-16 (Midas keeps strings wide; FireDAC routes dtWideString through
  `CompareStringW` with `NORM_IGNORECASE`), so those searches use
  `Locate` again; ANSI `ftString` fields keep the Unicode scan fallback.
- **The fallback scan avoids a per-row string allocation.** The search
  needle is folded once and rows are compared char-wise: a full 50,000-row
  Unicode prefix sweep measures ~21 ms.
- The filter popup is slightly wider to fit the Saved button; new editors
  and dialogs follow the active VCL style.

### Fixed

- **A non-ASCII type-ahead search could locate the wrong record on ANSI
  fields** (found in 1.2; the Locate fast path is now gated to ASCII
  buffers and wide fields).
- **`SetGlobalFilter` was a no-op while the engine was already active**
  (see above).
- **An empty OR-group would vacuously match every record** and OR the
  whole filter away; empty groups are dropped at compile time.
- **A corrupt filter-set file was loaded as an empty list on the second
  access**; the list now re-raises on every access and can never overwrite
  the file until it parses.

### Tests

- 31 new regression tests: wide-string fast path (with Locate-call
  counting), 50k-row scan performance, group semantics/equivalence, filter
  set save/apply/persistence/corruption/isolation, layout integration,
  editor helpers, validation gate ordering, read-only and lookup safety,
  and editor-option layout round trips — 340 total.

## [1.3.0] - 2026-10-27

### Added

- **Column freezing (fixed left columns).** New published property
  `FrozenColumns` on the grid (default 0; the setter clamps to
  0..VisibleColumnCount-1) keeps the leftmost visible columns fixed while
  the rest scroll horizontally, plus `FreezeUpToColumn(Column)`,
  `UnfreezeAll` and `RefreshFrozenColumns` and the
  `OnFrozenColumnsChanged(Sender)` event. Built on `TCustomGrid.FixedCols`
  (re-applied after every layout change, since TDBGrid resets it); frozen
  and scrolling regions cannot be crossed by VCL column drags (the move is
  rolled back) or by column-chooser drags/keyboard moves. The footer keeps
  aggregates aligned under frozen columns while scrolled. The per-column
  `Pinned` flag persists in the layout; `ResetLayout` and `UnfreezeAll`
  clear freezing, and hiding a frozen column in the chooser shrinks the
  region.

- **Layout schema v2.** The layout JSON gains a `version` field (always
  written as 2; v1 files without it load unchanged with their previous
  behavior) and per-column `pinned`, `titleCaption`, `displayFormat`,
  `exportInclude` and `exportCaption`. Unknown fields from future versions
  are ignored; malformed input still raises `EVittixLayoutError`. Matching
  new properties on `TVittixDBGridColumnInfo` (all defaulting to previous
  behavior) with `Assign` support; `ApplyLayout` pushes `TitleCaption` to
  the grid column and `DisplayFormat` to the backing numeric/datetime field
  (empty strings leave the current values untouched).

- **Export column settings.** `ExportInclude = False` excludes a column
  from every export format and the clipboard copy (even when
  `ExportVisibleOnly` is off); a non-empty `ExportCaption` replaces the
  header caption in CSV, TSV, HTML, Text, XLSX and copy headers (XML/JSON
  keep their field-name keys).

- **Unicode-correct incremental search.** Type-ahead matching now folds
  case through Unicode simple case mapping (`TCharHelper.ToUpper`):
  accented Latin, Cyrillic and Greek match case-insensitively, and the
  caseless Indic scripts (Devanagari, Gujarati) match positionally without
  corruption.

- **Surrogate-pair-safe search buffer.** Characters outside the BMP enter
  the buffer as a pair; the search runs once the low surrogate completes
  the pair, and Backspace removes both halves together (a lone surrogate
  never survives). Combining marks (Indic matras, virama, nukta) delete one
  UTF-16 code unit per Backspace, matching the Windows EDIT control's
  granularity. Characters injected per `WM_CHAR` by keyboard hooks search
  as before.

- **Clipboard shortcut bypass during edits.** While the in-place editor is
  open (or a dataset edit/insert is pending), Ctrl+C/X/V/A are no longer
  consumed by the grid copy; the editor's native text handling wins. The
  decision is isolated in
  `TVittixDBGridController.ShouldBypassClipboardShortcut`.

- **Demo.** The feature demo gained a VCL style switcher (Carbon,
  Windows10 Dark, Windows11 Modern Dark embedded via project resources,
  with a `styles\` folder fallback and a graceful no-styles path), an
  incremental-search status label, a one-click XLSX export writing typed
  numbers/dates and NULL cells (every 5th row has null Notes/Shipping
  Date), and multi-select enabled for the copy/selection-aggregate tour.

### Changed (behavior)

- **Layout files are written as schema v2.** Old versions reading v2 files
  ignore the new keys; this version reads v1 files unchanged.
- **Ctrl+C during an edit goes to the editor.** With an in-place editor
  open, Ctrl+C/X/V/A reach the editor instead of the grid copy.
- **Column chooser and footer surface small public helpers**
  (`SetColumnChecked`, `ApplySelection`, `GetColumnRect`,
  `GetIndicatorRect`) used by the new features and tests.

### Fixed

- **A non-ASCII type-ahead search could locate the wrong record.**
  `TClientDataSet.Locate` compares `ftString` values after a codepage
  conversion that collapses every non-ASCII character to `?`, so a
  Devanagari buffer matched a Gujarati row. Non-ASCII buffers now take the
  Unicode-correct fallback scan; ASCII buffers keep the fast Locate path.

### Tests

- 35 new regression tests (Unicode/surrogate search, editor bypass, layout
  schema v1/v2 round trips, export column settings, frozen columns
  including drag rules, layout persistence, footer alignment and chooser
  interaction) — 309 total.

## [1.2.0] - 2026-10-27

### Added

- **Incremental search (type-ahead locate).** Printable characters build a
  search buffer and the grid locates the first record whose primary sort
  column (or current column, when unsorted) starts with the buffer,
  case-insensitive. The buffer resets after `IncrementalSearchTimeout`
  milliseconds (default 1000) or on Esc; Backspace removes the last
  character. In-place editing (open editor or edit/insert state) bypasses
  the search entirely. Datasets without `Locate` support fall back to a
  cursor-restoring scan. New published properties on the grid:
  `IncrementalSearch` (default True), `IncrementalSearchTimeout`
  (default 1000) and the `OnIncrementalSearch(Sender, SearchText, Found)`
  event (shared storage with the controller, like the other notification
  events). The current buffer shows as a hint in the footer's left corner
  and clears on reset.

- **Copy selection to the clipboard.** Ctrl+C copies the current cell, or
  the selected rows when `dgMultiSelect` holds more than one row, as TSV.
  The new grid property `CopyIncludeHeaders` (default False) prepends a
  header row of the visible column captions; Ctrl+Shift+C always includes
  headers. Values use the export engine's full-precision invariant
  formatting (`ExportLocaleFormat` switches to display text), respect the
  visible columns and their order, quote values containing tabs, quotes or
  line breaks, write NULLs as empty fields, and preserve the dataset
  cursor. The public `TVittixDBGridExporter.BuildCopyText(AIncludeHeaders)`
  builds the same text without touching the clipboard.

- **Selection aggregates in the footer.** While a multi-row selection is
  active, each footer column shows the aggregate of the selected rows only
  (`Sum: x` for numeric fields, `Count: n` otherwise) without changing the
  dataset-wide aggregation state; clearing the selection restores the
  configured footer.

- **VCL Styles support.** New `Vittix.DBGrid.Styles` unit with
  `TVittixStylePalette`, a style-aware color resolver. The footer panel's
  background, text and 3D borders, the filter popup's button panel and
  validation label, and the export dialog's banner follow the active VCL
  style (per-control style services). When no custom style is active the
  resolvers return the live system colors, so unstyled rendering is
  unchanged.

- **XLSX column widths.** The worksheet gains a `<cols>` element derived
  from the grid column widths (a caption-length heuristic per column where
  no usable grid width exists).

### Changed (behavior)

- **XLSX dates are real dates now.** Date, time and timestamp fields are
  written as Excel serial numbers (`t="n"`) with a date/time/datetime
  number format from the package's new `xl/styles.xml`, instead of display
  text. Excel can sort and compute on them.
- **XLSX NULLs are empty cells.** A NULL exports as a cell with no value
  instead of an empty inline string, so Excel's per-column type inference
  stays clean.
- **XLSX honors `ExportLocaleFormat`.** With the opt-out on, every cell is
  now written as locale display text (the pre-1.2 wholesale-text behavior);
  previously the XLSX writer ignored the option and always emitted
  invariant numbers, contradicting the documented contract.
- Numeric XLSX cells carry an explicit `t="n"` attribute, and integer-family
  fields are written from their exact digits (an Int64 beyond 2^53 keeps
  its precision; a Double round trip would round).

### Fixed

- `vefPDF` is documented as not implemented and hidden from the export
  dialog (the enum member is kept so existing compiled code keeps loading);
  `ExportToStream(vefPDF)` still raises `EVittixExportError`.

### Tests

- 43 new regression tests covering the typed XLSX cells (null, negative,
  currency, date/datetime/time, large integers, styles part, column
  widths, whitespace preservation, locale opt-out), the style palette,
  incremental search (match, no-match, backspace, timeout, sorted vs
  unsorted column, edit-mode bypass, filtered and closed datasets, the
  no-Locate fallback) and the selection copy (single cell, multiselect,
  headers, hidden columns, nulls, tabs/quotes/newlines, cursor
  preservation, footer aggregates) — 274 total.

## [1.1.1] - 2026-10-05

### Fixed

- Date/time filters compare typed values for equality, inequality, ordered
  comparisons and ranges using locale-aware parsing; null dates are excluded
  from comparable values. Unparseable text keeps existing display matching.

- Exports reject reentry on the same exporter and restore the grid's prior
  Enabled value after success, cancellation or an exception.

- Unhooking the controller preserves a subsequently installed WindowProc.

- Removed the unused fixed-row message and its message-swallowing branch.

- ResetLayout restores field order, measured widths, visibility, footer
  visibility, and clears aggregations, footer text and cell conditions.

- Saving layouts creates missing persistence directories before staging files.

- Clearing filters preserves an OnFilterRecord handler installed later by
  the application.

- Cell drawing skips field-to-string conversion when no cell conditions exist.

- Footer aggregation changes defer scans during edits/inserts, preserve the
  pending refresh, and no longer implicitly post records.

- Right-clicking the first data row with titles hidden no longer opens a
  header filter popup or column chooser.

- Layout loading now refreshes aggregate values and footer geometry after
  applying batched column changes.

### Changed

- Documented the deferred Count/Sum incremental aggregation design and its
  correctness prerequisites in the roadmap; full recalculation remains active.

- Export message pumping is throttled to 50 ms intervals; the dialog no
  longer performs a duplicate pump.

- Added a dataset-owner teardown guard with an active filter; freeing the
  dataset before the grid did not reproduce a dangling-pointer crash.

- Added a regression guard for aggregate refresh after Delete, Insert/Post,
  Edit/Post and Cancel; the reported stale totals did not reproduce.

## [1.1.0] — 2026-09-29

### Added

- `ExportLocaleFormat` export option: when True, CSV/TSV/XML/JSON/XLSX fall
  back to the locale-aware display formatting (`FloatFormat`,
  `CurrencyFormat`) instead of the default full-precision invariant output —
  the opt-out for consumers who open exports in locale-sensitive tools such
  as a comma-decimal Excel.
- `OnSortError` event on the controller (re-published on the grid): fired
  when an interactive header-click sort fails; the sort state is rolled back
  first. Without a handler the underlying `EVittixSortError` is re-raised.
- `Vittix.DBGrid.Clipboard` unit with retry-tolerant clipboard write/read
  helpers, used by exports, footer copy actions and the tests. Clipboard
  managers, RDP sessions and monitoring tools that briefly hold the
  clipboard open no longer make a copy/export fail with
  "Cannot open clipboard: Access is denied".

### Changed (behavior)

- **CSV, TSV, XML and JSON numbers look different.** They are written with
  full precision and an invariant decimal separator (`1234.5678`) instead of
  the locale-aware `0.00` display format (`1234.57`). Set
  `ExportLocaleFormat := True` to keep the old output.
- **JSON gains a `__footer__` object** as the last array element when
  `IncludeFooter` is enabled, marked so consumers never mistake it for a
  record.
- **Sorting an unsupported dataset raises.** Applying a sort to a dataset
  without `IndexFieldNames` (for example `TADODataSet`) raises
  `EVittixSortError` instead of silently doing nothing. Header clicks on
  such a dataset roll the sort state back and raise — or report through
  `OnSortError` when a handler is assigned.

### Fixed

- **CSV/TSV/clipboard export corrupted numbers.** Formula-injection
  neutralization applied to every cell turned `-5`, `-12.50` and `+44...`
  phone numbers into `'-5` text cells. Values that parse as numbers are now
  exported untouched; real formula text (`=SUM(1,2)`, `+SUM(1,2)`) is still
  neutralized.
- **A cancelled export broke the next one.** The cancel flag was only reset
  by `ExportToStream`, so after one cancellation every file-based export
  (`ExportToCSV`, `ExportToHTML`, `ExportToXML`, `ExportToJSON`,
  `ExportToExcel`) aborted at the first row. All entry points reset the flag
  now.
- **XML, JSON and Text exports were second-class.** They ignored
  `ExportFilteredOnly = False`, ignored `IncludeFooter`, and left the dataset
  cursor at EOF so the grid jumped to the last record. All three now share
  the CSV/HTML/XLSX iteration helpers and footer support (JSON marks its
  footer object with a `"__footer__"` key so it is never mistaken for a
  record).
- **JSON export was not real JSON.** Numbers were written as `"42"`, nulls as
  `""`, booleans as `"Yes"/"No"`, and control characters below 0x20 were
  emitted raw. JSON now writes native numbers, `true`/`false`, `null`, and
  `\u00XX`-escapes all control characters; the output parses as JSON.
- **The `<>` filter operator was really "does not contain".** `!` and `<>`
  both mapped to a substring-exclusion match. `<>` is now a true Not Equals
  (exact, case-insensitive value comparison) while `!` keeps the Does Not
  Contain behavior. Operator table order is unchanged, so persisted operator
  indexes remain valid.
- **Clearing the grid filter forgot the dataset's own filter state.** The
  engine now saves the dataset's `Filtered` value when its hook is installed
  and restores it on clear, so an application's own `Filter` /
  `OnFilterRecord` filtering survives.
- **Export/layout file replacement could destroy the old file.**
  `ExportToFileAtomic` used delete-then-move; it now uses `TFile.Replace`
  (with a managed backup file) so a locked target leaves the original
  intact. Layout `SaveLayoutToFile` gained the same staged temp-file +
  replace treatment, so a crash mid-write can no longer corrupt a saved
  layout.
- **XLSX stored every value as text.** Numeric fields are now numeric cells
  (`<v>100.5</v>`), booleans are `t="b"` cells, and inline strings carry
  `xml:space="preserve"`.
- **XML export could produce files Excel rejected.** Control characters
  illegal in XML 1.0 (0x00–0x08, 0x0B, 0x0C, 0x0E–0x1F) are now dropped, and
  tag names are fully sanitized (any invalid character, not just space, `-`
  and `.`).
- **Text export split records across lines.** Embedded line breaks in field
  values broke the fixed-width layout; they are flattened to spaces now.
- **Lifetime safety.** The controller and the exporter now register
  `FreeNotification` for the grid and dataset they reference, so a grid or
  dataset owned by a data module can be freed before them without leaving
  dangling pointers.
- **Applying or clearing a filter did not re-evaluate an already-filtered
  dataset.** When the application was filtering before the engine hook
  installed (or after it was removed), assigning the same `Filtered` value
  was a no-op, so records were never re-evaluated against the combined
  filter and stale rows stayed visible.
- **Footer sync was heavy.** The footer panel caches its text metrics and
  only invalidates when its geometry actually changed; aggregation updates
  invalidate the footer explicitly.

### Documentation

- Export header comment no longer advertises XLS/OLE/FlexCel/PDF support
  that does not exist; the demo no longer requires the commercial madExcept
  suite (roadmap 6.3).
- `tests/build-tests.bat` accepts a `VITTIX_DELPHI_ROOT` override instead of
  only the hardcoded Delphi 12 path.

### Repository

- CONTRIBUTING.md corrected (the grid does subclass `TDBGrid`, real folder
  layout, real demo name, supported Delphi versions).
- README.md now documents export formats, filter operator syntax, layout
  persistence and the test suite; machine-dependent claims were toned down.
- `CHANGELOG.md` added (this file); `release-notes-v1.0.3.md` moved here.
- Machine-specific entries removed from `VittixDBGridControllerR.dproj`
  (`Excluded_Packages` pointing at a Studio 21.0 path, `DeployFile` pointing
  at a user-local Bpl directory); package versions aligned at 1.1.0.0 and
  the installer version at 1.1.0.
- `.gitignore` no longer blanket-ignores `*.res` (the committed project
  `.res` files are intentional); empty `docs/README.md` became a docs index;
  stale `source/Vittix.DBGrid.pas.bak` and 0-byte `source/VittixDBGrid.res`
  removed; changelog-style noise comments cleaned from source.

### Tests

- 31 new regression tests covering all of the above (213 total).

## [1.0.3] — Footer Alignment, Tests, and Installer Automation

### Added

- DUnitX test suite covering core grid behaviors
- Inno Setup installer for component distribution
- Build automation for installer payload generation
- GitHub release automation for tagging and publishing

### Changed

- Footer summary layout now syncs with DBGrid column geometry
- Startup footer alignment now uses actual grid cell rectangles
- Installer packaging now supports Delphi 12 Athens source and package deployment

### Improved

- Footer summary behavior when columns are resized
- Footer summary behavior when columns are shown or hidden
- Release workflow for publishing installer-based component builds

### Fixed

- Footer summary cells not lining up with DBGrid columns at startup
- Footer alignment drift caused by coordinate-space mismatch
- ClientDataSet sorting support and related sorting behavior regressions

Stage2 provider follow-up (`954138c`): direct SQL-changing operations reject
pending query edits;provider destruction preserves the editor/current SQL view
(including wrapper SQL) instead of cancelling it. Browse-state original-SQL
restoration is retained. Twelve cases fail before on both targets and pass after;
the final matrix includes110 new cases. Applications should finish edits before
releasing a provider when original-SQL teardown restoration is required.
