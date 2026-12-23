# v2.3.0 release scope — Stage 1

2026-12-02. **PASS for scope inventory; financial production release remains NO-GO.**
Provisional stable/RC identifiers: v2.3.0 / v2.3.0-rc.1. No date, release tag, push or publication approved.

## Repository and preservation

- Starting branch: main. Verified starting HEAD: 7b50c5ce2ee3ab91c6cf76c6e027d86c47732171. No staged changes. Latest local release tag: v2.2.0.
- Local release branch: codex/release-2.3, newly created from that HEAD; no pre-existing branch was overwritten.
- Feature preservation: **aa8eec8998362d4f16aead042debbc1d081d1a0d**. Batches16–19 were combined because grid/title sizing, persistence, package/test projects and the demo overlap. This is one real preserved checkpoint, not four fabricated historical commits.
- All 239 initial changed/untracked files were hashed and backed up before changes; initial staged/unstaged/base-to-working diffs and ignored listings were recorded. [Initial inventory](stage1/initial-status.txt), [file hashes](stage1/initial-working-tree-manifest.json), [history](stage1/initial-history.txt), [diff provenance](stage1/initial-diffs.json). Full raw snapshot remains at the local path in diff provenance.
- No unrelated tracked user changes identified (ignored .agents/.commandcode/.zwork and other local outputs are preserved untouched): original changes belong to batches16–19 and the prior release-plan/index/tracker work. No reset, stash, source semantics change or benchmark/evidence rewrite occurred in Stage 1.
- 237 files committed in the combined feature checkpoint. 193 captured evidence files were checked byte-identical between working tree and staged blobs. Batch 19 gained scoped -text/-whitespace attributes matching batches16–18 to preserve captures; original raw whitespace findings were solely historical before-source captures. No generated executable/package/resource/PDF/PNG binaries were committed.
- 54 local visual/support artifacts are excluded by existing ignore rules, predominantly Win32/Win64 evidence directories; retained/hash-inventoried, not silently committed. REL-017 requires a portable later evidence archive.

## Inclusion decisions and feature freeze

Include the following 22 implemented groups subject to the authoritative [release ledger](V2_3_0_RELEASE_BLOCKER_LEDGER.md).
Review scope is every committed/uncommitted change since v2.2.0, not just the newest features.
The initial complete tracked diff/statistics and 58 historical commits are preserved in Stage 1 inputs;
the production/interface surface comparison covers 31 changed Pascal units, including 15 added units.
Full API/interface text, events, record declarations, enum ordinals and property defaults are in
[api-surface.json](stage1/api-surface.json); exact per-item fields are in [release-items.json](stage1/release-items.json).

### RLS-001 — Core stability, lifecycle and ownership

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: 4874bef,64480cc,2e8b196,b99b99a,5a43078,f3a16c1,17db9cb,7b50c5c. Source units: Controller, Aggregation.Engine, FooterPanel, Export.Engine, Paging.Controls, Provider.FireDAC. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: Existing entry points retained; notification/cleanup/reentry and type mapping corrected.
- Published/default/DFM/persistence implications: No intentional default-property/schema migration; fault behavior now protects cleanup.
- Regression coverage: Controller.Regression, ExportEngine, FooterGeometry, Precision, Collaborators. Actual evidence: Phase1/1.1, batch1/10 and E19. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: VCL/RTL ownership contracts; undefined self-destruction not generally certified.

### RLS-002 — Repeated-sort cache, failure indicators and recovery

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: 497af2b,0ddc404,f7b7b93. Source units: Sort.Engine, Controller. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: Same ApplySorting/ClientApplyEnabled API; setter invalidates state; diagnostics added.
- Published/default/DFM/persistence implications: Sort metadata/enum names remain; unchanged requests skip a proven active index.
- Regression coverage: SortEngine and Controller.Regression fixtures. Actual evidence: CheckpointA matched measurements and E19. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: Native CDS index identity guarded; provider requery performance separate.

### RLS-003 — Export buffering, escaping and state restoration

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: 7ba353f,3262ab8,4874bef,7b50c5c. Source units: Export.Engine, Export.Dialog. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: Existing CSV/TSV/HTML/XML/JSON/XLSX/text/clipboard methods retained; progress/reentry/file replacement hardened.
- Published/default/DFM/persistence implications: Existing formatting options retained; source restoration/cancel/file failure behavior corrected.
- Regression coverage: ExportEngine fixture83 cases including PDF dialog; stream faults and golden outputs. Actual evidence: CheckpointA, batch8/19, E19. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: Non-PDF decimal conversion precision requires REL-045; not claimed exact for every stored numeric type.

### RLS-004 — Compiled typed-filter fast paths and binding lifetime

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: 418b2ea,0fe0426,3c85078. Source units: Filter.Engine. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: Compiled-field dispatch/cache/validation and diagnostics; old filter APIs retained.
- Published/default/DFM/persistence implications: Display-text equality/callback semantics preserved; bindings rebuild after source changes.
- Regression coverage: FilterEngine, ExactFilter and provider fixtures. Actual evidence: CheckpointB and E19. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: Original broader caching proposals are not all implemented.

### RLS-005 — Opt-in exact aggregation and explicit result states

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: 859ecfe,667e144,e252c5a,d1b1ed3,7b50c5c. Source units: Exact.Aggregation, Aggregation.Engine, Controller, Provider, Provider.FireDAC. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: TVittixExactAggregateResult/Accumulator/status/kind; GetExactAggregation; IVittixExactAggregateProvider.
- Published/default/DFM/persistence implications: AggregationNumericMode vanLegacy stays default; ExactAvgOutputScale explicit override; Unsupported/Invalid behavior observable.
- Regression coverage: ExactAggregation, FinancialSafety, Precision, ProviderFireDAC. Actual evidence: B7/B9-A and E19. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: Native admitted fields/capacity only; floating sources remain Approximate or Unsupported.

### RLS-006 — Legacy arithmetic, native footer and selection safety

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: d1b1ed3,7b50c5c. Source units: Aggregation.Engine, ColumnInfo, FooterPanel, Exact.Aggregation. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: Typed checked accumulation shared by dataset/selection/server; FormatVittixNumericValue.
- Published/default/DFM/persistence implications: Defaults unchanged; unsafe wrap, quantization and demotion now reject; exact admission narrows unsafe sources.
- Regression coverage: FinancialSafety, FooterSelection, Precision and native display oracles. Actual evidence: B9-A, batches1/2/3/6 and E19. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: FIN source/backend audit still open; no global financial release clearance.

### RLS-007 — Native local numeric relations and default SQL binding

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: ae2ff76,e127021,7b50c5c. Source units: Filter.Engine, Provider, Provider.FireDAC. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: TVittixFilterNumericMode/exact errors; native integral/BCD comparison and typed SQL domains.
- Published/default/DFM/persistence implications: Legacy/default mode preserved but native relations corrected; display =/<> still textual; invalid predicates latch errors.
- Regression coverage: ExactFilter, NumericFilter, ProviderFireDAC. Actual evidence: B8, batches4/5 and E19. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: Unknown decimal SQL domains decline; no universal backend precision.

### RLS-008 — Strict exact server filtering

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: 7b50c5c. Source units: Provider, Provider.FireDAC, Controller. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: IVittixExactFilterProvider preflight/apply capability; numeric domain metadata; BuildWhere overload.
- Published/default/DFM/persistence implications: Explicit opt-in routing, no automatic local fallback; rejects unsafe application refinements.
- Regression coverage: ExactServerFilter and actual Firebird identity/error cases. Actual evidence: Batch7 and E19. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: Guarded Firebird domains; arbitrary INT128/DECFLOAT/global display semantics not certified.

### RLS-009 — Server aggregates, normalized AVG/counts and atomic results

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: 5a43078,d1b1ed3,7b50c5c. Source units: Provider.FireDAC, Provider, Controller, Aggregation.Engine. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: New exact/scoped capabilities supplement existing IVittixDataProvider; old request/result record layouts retained.
- Published/default/DFM/persistence implications: Raw legacy SQL results remain backend values; authoritative footers cannot silently use limited client fallback.
- Regression coverage: ProviderFireDAC, FinancialSafety, ServerAggregation. Actual evidence: B9-A/batch6,23 actual Firebird cases each in E19. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: Native source trust and backend rounding remain explicit.

### RLS-010 — Operation scopes, unfiltered totals and full-source exports

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: 7b50c5c. Source units: Provider, Provider.FireDAC, Controller, Paging.DataSet, Paging.FireDAC, Export.Engine. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: TVittixDataScope; IVittixDataScopeProvider/ScopedAggregateProvider; OpenDataScope; AggregationScope; export Options.Scope.
- Published/default/DFM/persistence implications: Scope enum added; vdsDefault preserves older behavior outside PDF; no layout schema upgrade.
- Regression coverage: DataScopes and paged/full-source tests. Actual evidence: Batch8 and E19. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: Materialized scopes consume O(rows) memory; original SQL WHERE retained; unknown full-source families reject.

### RLS-011 — Opt-in incremental Count/Sum/Avg and mutation journal

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: 7b50c5c. Source units: Mutations, Aggregation.Engine, Provider.FireDAC, Controller. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: TVittixMutationJournal and typed values; IncrementalAggregation; FD native adapter.
- Published/default/DFM/persistence implications: IncrementalAggregation defaults False; no hooks by default; unsupported operations fall back.
- Regression coverage: 86 incremental cases including30 mutation combinations and100K source cases. Actual evidence: Batch9 and E19. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: Native unfiltered CDS/FDMemTable tracked writes only; no incremental Min/Max/shared-writer/formula deltas.

### RLS-012 — Controller collaborators and binding teardown safety

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: 7b50c5c. Source units: Controller.DataLink, Controller.Search, Controller.Persistence, Renderer, Controller, DBGrid. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: Facade retained; TVittixGridDataLink.Create(Controller) wrapper preserved; new collaborators.
- Published/default/DFM/persistence implications: Existing search/persistence APIs/events remain; old DFM/schema2 snapshots compared in batch10.
- Regression coverage: 11 Collaborators contract cases including fail-before binding regression. Actual evidence: Batch10 and E19. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: Rebuild packages; extraction is not a claimed runtime speedup or universal binary compatibility.

### RLS-013 — Typed conditional formatting and application colors

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: 7b50c5c. Source units: Conditions, ColumnInfo, Renderer, DBGrid. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: TVittixCellConditionValueMode; appended Between/NotBetween/IsNull/IsNotNull; MatchesField; TVittixFormatCellEvent/OnFormatCell.
- Published/default/DFM/persistence implications: ValueMode defaults vccmText; Value2 optional; CellConditions assignment/DFM ownership fixed; native selection retained.
- Regression coverage: Conditions/ColumnInfo/streaming and native styling cases. Actual evidence: Batch11 and E19. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: Bounded native typed operands; callbacks remain application-controlled.

### RLS-014 — Nested grouping and group subtotals

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: 7b50c5c. Source units: Grouping, DBGrid, Mutations, Exact.Aggregation. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: TVittixGroupingSettings/View and row kinds; Grouping, RefreshGrouping, GroupingView.
- Published/default/DFM/persistence implications: Grouping disabled by default; configuration serialized as optional schema2 data; expansion rows not stored.
- Regression coverage: Grouping fixture with typed keys, subtotal statuses, lifecycle/DFM cases. Actual evidence: Batch12 and E19. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: Read-only native CDS/FDMemTable; max8 levels; no grouped editing/arbitrary providers or projected exports.

### RLS-015 — Checkbox row selection and scope validation

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: 7b50c5c. Source units: Selection, DBGrid, FooterPanel. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: SelectionCheckboxes, SelectionCheckboxesActive and native SelectedRows validation.
- Published/default/DFM/persistence implications: False by default; optional schema2 property; existing selected rows reused.
- Regression coverage: CheckboxSelection plus scope/selection totals tests. Actual evidence: Batch13 and E19. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: Ordinary native grid only; no cross-page persistent key list or header bulk-selection feature.

### RLS-016 — Bounded decimal summary expressions

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: 7b50c5c. Source units: Summary.Expressions, ColumnInfo, Aggregation.Engine, Grouping. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: SummaryExpression property and parser/evaluator; SUM/AVG/MIN/MAX/COUNT scalar/product/ratio expressions.
- Published/default/DFM/persistence implications: Empty default; expression text optional in DFM/schema2; output/error changes invalidate results.
- Regression coverage: SummaryExpressions fixtures and grouped/scoped/export formula totals. Actual evidence: Batch14 and E19. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: Native stored operands and bounded grammar; no runtime editor, SQL pushdown, custom functions or incremental formula deltas.

### RLS-017 — Column filter row

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: 7b50c5c. Source units: Filter.Row, DBGrid, Layout. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: FilterRowVisible, FilterRow, RefreshFilterRow; per-field drafts and apply/error routing.
- Published/default/DFM/persistence implications: False default; optional schema2 flag; Enter/Escape/Ctrl+Delete draft semantics.
- Regression coverage: FilterRow fixture,41 cases by batch18,including hidden native slots. Actual evidence: Batch15/16/18 and E19. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: Ordinary titles; grouped filter editing and duplicate-field independent editors excluded.

### RLS-018 — Multi-line cells

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: aa8eec8. Source units: Renderer, ColumnInfo, DBGrid, Layout, Controller.Persistence. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: ColumnInfo.WordWrap; DataRowLines; DefaultDrawWrappedCell; native column collection/font/DPI hooks.
- Published/default/DFM/persistence implications: Defaults False/1; clamp1..32; optional schema2 fields and DFM; reset restores defaults.
- Regression coverage: Multiline58 cases; new-line/memo/BiDi/paint/custom draw/state tests. Actual evidence: Batch 16:1270 found/1268 passed+2; E19 retains coverage. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: Uniform native heights;32768 paint UTF16 cap; single-line in-place editor; no grouped variable-height wrapping.

### RLS-019 — Master-detail rows

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: aa8eec8. Source units: MasterDetail, DBGrid, Controller, Layout. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: TVittixMasterDetailSettings/View, row records/kinds; MasterDetail, OnLoadDetails, DetailView, RefreshMasterDetail.
- Published/default/DFM/persistence implications: Enabled False; key and limits configuration persisted; children/expansion/error/callbacks not serialized.
- Regression coverage: MasterDetail69 cases including stable large keys, loader failure/reentry and native input. Actual evidence: Batch 17:1339 found/1337 passed+2; E19. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: Independent native CDS/FDMemTable with unique stored integer/string keys; read-only/lazy; no direct-query/nested/async child support.

### RLS-020 — Column band headers

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: aa8eec8. Source units: Header.Bands, DBGrid, ColumnInfo, Filter.Row, Layout. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: TVittixHeaderBandColumn/Cell/Bands; HeaderBandPath; ColumnBandsVisible; GetHeaderBandCells/LeafTitleRect and geometry getters.
- Published/default/DFM/persistence implications: False/empty defaults; optional schema2 fields; band paths <=8 levels; native leaf gestures preserved.
- Regression coverage: HeaderBands59 cases,FilterRow41,DFM/layout/native color and gesture checks. Actual evidence: Batch 18:1399 found/1397 passed+2; E19. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: Ordinary headers only; no whole-band reordering/collapse or projection bands; custom/compound titles separate.

### RLS-021 — Raster PDF printing

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: aa8eec8. Source units: Print.PDF, Export.Engine, Export.Dialog. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: TVittixPDFOptions/Printer/Document/Column; ExportToPDF; existing vefPDF ordinal6 implemented.
- Published/default/DFM/persistence implications: Owned PDFOptions; PDF-only default resolves explicit filtered/all scope; default200DPI/A4/portrait; binary-string/clipboard rejection; dialog persists layout.
- Regression coverage: PDFPrint46 cases;83-case export fixture; strict pypdf/Poppler/Pillow sampling. Actual evidence: Batch 19 E19:1445 found/1443 passed+2,four configurations,20+4 builds. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: Raster/non-searchable; source masters only; oversized rows/columns reject; no custom draw/OnGetText/unbound columns.

### RLS-022 — Benchmark, diagnostics and reproducible evidence tooling

- Status/inclusion: IMPLEMENTED within stated contract; INCLUDE provisionally; dependent release gates remain open.
- Commit references: 7019402,a9893bd,f5eb05e,cfd827d,53f896a,fe19d92,7b50c5c. Source units: Diagnostics, benchmarks/src, tests/Verify-FinancialSafety.ps1, package/test projects. Unit shorthand uses source/Vittix.DBGrid.*.pas; DBGrid means source/Vittix.DBGrid.pas.
- Public API: Diagnostics counters/timers, standalone probes and benchmark CLI; no default financial changes.
- Published/default/DFM/persistence implications: Platform/config outputs isolated; tracked generated resources preserved; audit evidence byte attributes.
- Regression coverage: Historical benchmark runs; current build/probe matrix; no final leak/1M certificate. Actual evidence: Phase2/CheckpointA/B/B9 and batches1–19; full artifact index. E19 means the batch19 source-matched four-configuration matrix, not new Stage 1 execution.
- Supported platforms: Recorded Delphi12 compiler36.0 Win32/Win64 Debug/Release for current included tests; see evidence matrix for actual source/config match; no actual10.3 or installed-IDE certification.
- Known limits: Some measurements/test clients historical or environment-limited; not candidate speedup/CI/IDE proof.

## Exclusions and next-stage boundary

VittixReport is ON HOLD (REL-035). Vector/searchable/tagged/hierarchy PDF, row splitting, grouped editing, wider provider/detail projections, whole-band actions, broader incremental operators and optional provider/paging/auto-fit redesigns are excluded (REL-034–038). No historical proposal is treated as an implemented feature.

Only approved blockers, compatibility corrections, verification, documentation and packaging enter the release branch after Stage 1. No optional redesign or new feature is authorized. Stage 2 is not started by this plan. Source-level decimal export risk EXP-NUM-01 is a blocker (REL-045), not a deferred feature.

All open tracker items map to release IDs in [tracker-dispositions.json](stage1/tracker-dispositions.json). Existing completed feature checks are preserved; financial/source/compatibility and release checks are not silently marked complete.

## Stage2 owner-authorized correction checkpoint

Stage1 is accepted. The owner authorized Stage2 at26361fa6 and subsequently
approved high-precision XLSX values as text while keeping ordinary values numeric.
The [Stage2 report](V2_3_0_RELEASE_STAGE_2_REPORT.md) records corrections at2f09e9e and954138c,
110 new regressions and full verification. The22 feature groups remain frozen;
no new format, numerical default, source domain or PDF feature was introduced.
The [upgrade draft](V2_3_0_UPGRADE_DRAFT.md) documents observable precision,
editing and formula behavior. Conditional technical completion does not accept
the proposed financial support scope, remove NO-GO, start Stage3 or authorize
push/tag/publication. VittixReport remains on hold.
