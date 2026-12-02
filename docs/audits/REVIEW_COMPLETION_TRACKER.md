# Source review completion tracker

**Current release authority (2026-12-02): owner-authorized Stage2 completed for
conditional owner review.** The [Stage2 report](../releases/V2_3_0_RELEASE_STAGE_2_REPORT.md)
and [45-item ledger](../releases/V2_3_0_STAGE_2_EXECUTION_TABLE.md) record current
bounded corrections and outstanding gates. Financial production remains NO-GO;
VittixReport is on hold. Support-scope/performance acceptance remains outstanding.
Stage3, pushing, tagging and publication are not authorized by completing Stage2.
Earlier full-review directions below are historical context; full release review
is still incomplete while the later ledger gates remain open.

User direction, 2026-12-01: "complete all this, dont stop untill finish".
This authorizes continuing past the historical B9-A stop gate. Earlier reports
remain historical evidence; their restrictions do not override this direction.
The full pasted review is the scope, including stability, performance, architecture,
features and release verification. Completion requires current evidence for every
item below. An implemented subset or green regression suite is not completion.

## Stability and financial correctness

- [ ] Legacy integral SUM/AVG overflow rejection, independent extrema and recovery
      across dataset, server and selection paths (native paths implemented and
      verified; final supported-source/backend contract audit remains).
- [ ] Legacy Currency SUM/AVG checked scaled arithmetic and recovery across all
      paths (native client/selection/server mapping verified; source integrity
      remains separate).
- [ ] Legacy decimal quantization and approximate demotion correction across all
      paths (native client/selection/server mapping checks Currency representation
      and rejects loss; raw backend values are not classified financial results).
- [ ] Legacy large-integer and decimal local/server numeric filter correctness
      (trusted native client and bounded Firebird SQL paths corrected; explicit
      exact server capability and explicit operation scopes implemented; remaining
      backend/source coverage and the final financial contract audit stay open).
- [x] Native numeric footer masks preserve integer/Currency/BCD digits on Win32
      and Win64, with independent literal display expectations and shared dataset/
      selection formatting. Approximate inputs and application callbacks retain
      their declared contracts. See batch 3 evidence.
- [x] Optional bounded exact server filtering with read-only preflight, application
      refinement rejection, no automatic local fallback, invalidation and retry.
      This does not cover every source/backend or operation scope.
- [ ] Explicit trustworthy-source contract and supported backend/platform scope.
- [ ] Bookmark exceptions always balance controls, in every scanning path.
- [x] Safe message lifecycle without dangling third-party controller hooks:
      grid virtual routing replaces controller WindowProc capture; regression
      covers chained external hook across controller deactivation/destruction.
- [x] Partial engine construction rollback (Phase 1 evidence).
- [x] Export filter restoration independent of bookmarks (Phase 1 evidence).
- [x] Notification semantics audited against RTL (Phase 2 reconciliation).
- [x] Exact failed-result publication and provider AVG/counts (B9-A evidence).

## Scalability and architecture

- [x] Repeatable benchmark infrastructure and stored measurements.
- [x] Server totals for unfiltered admitted FireDAC provider queries, preserving
      fetch limits/current application context on the live dataset.
- [x] Explicit current-page / filtered / entire / selected operation scopes for
      aggregation/export, including scope-matched explicit export footers.
- [x] Full-dataset export with FireDAC fetch paging and native page-loader support.
      Unknown full-source domains reject; materialization memory remains a limit.
- [x] Native Count/Sum incremental aggregation with committed mutation tracking
      and a full-scan oracle, plus Avg: opt-in CDS/TFDMemTable integer, legacy
      Currency/BCD and bounded exact decimal paths. Unsupported domains use the
      documented fallback; wider incremental operators/benchmarks remain separate.
      See [batch 9](REVIEW_COMPLETION_BATCH_9.md).
- [x] Controller responsibility extraction preserving published/source/DFM
      contracts: independent search, persistence, data-link dispatch and renderer
      collaborators; provider/engine lifecycle stays coordinated in the facade.
      See [batch 10](REVIEW_COMPLETION_BATCH_10.md).

## Professional features from the review

- [x] Conditional-formatting coverage: opt-in native typed comparisons, ranges,
      null/date/time rules, cross-field conditions and OnFormatCell callback.
      Legacy text defaults remain; supported classes/precision are bounded by the
      [batch 11 contract](../design/TYPED_CELL_CONDITIONS.md).
- [x] Multi-level row grouping within the native read-only CDS/FDMemTable
      projection contract (up to eight levels, typed merged keys, expand/collapse).
- [x] Group subtotal rows within that native scope: checked numeric
      Count/Sum/Avg/Min/Max; see [batch 12](REVIEW_COMPLETION_BATCH_12.md).
      Grouped editing, band export and arbitrary provider views remain separate.
- [x] Ordinary-grid checkbox row selection over native SelectedRows, with
      mouse/keyboard toggles, scope validation, selected totals and persistence.
      Native selection gestures remain; grouped/cross-page key checklists and
      header bulk selection are separate. See [batch 13](REVIEW_COMPLETION_BATCH_13.md).
- [x] User-defined summary expressions within the bounded native decimal grammar:
      row/scalar arithmetic, SUM/AVG/MIN/MAX/COUNT, scoped/group/export footers,
      diagnostics and DFM/JSON persistence. Server pushdown, runtime editor and
      incremental expression deltas remain separate. See [batch 14](REVIEW_COMPLETION_BATCH_14.md).
- [x] Column filter row beneath ordinary single-level native titles, with explicit
      draft application, inline errors, filter-context guards and presentation
      persistence. Grouped/banded filter editing remains separate. See
      [batch 15](REVIEW_COMPLETION_BATCH_15.md).
- [x] Ordinary-grid multi-line cell rendering: per-column wrapping, uniform font/
      DPI-aware row heights, memo content, clipping, styling/custom drawing and
      DFM/layout persistence. Variable heights/grouped wrapping remain separate.
      See [batch 16](REVIEW_COMPLETION_BATCH_16.md).
- [x] Master-detail expandable rows within the native read-only CDS/FDMemTable
      contract: stable keys, lazy independent child snapshots, source/edit/context
      guards, bounded expansion, input and settings persistence. Editable/nested/
      provider master views remain separate. See [batch 17](REVIEW_COMPLETION_BATCH_17.md).
- [x] Ordinary-grid nested column band headers: bounded paths, adjacent-prefix
      merging, frozen/scrolling geometry, inert band input, native leaf gestures,
      shared filter sizing and DFM/layout persistence. Projection/compound-title
      and whole-band actions remain separate. See [batch 18](REVIEW_COMPLETION_BATCH_18.md).
- [x] Grid-specific raster PDF printing: explicit master-record scopes, repeated
      headers/bands, wrapped rows, reserved numeric widths, page numbering,
      matching footer totals, cancellation/atomic files and dialog/demo entry.
      Searchable/vector/hierarchy presentation printing remains separate.
      See [batch 19](REVIEW_COMPLETION_BATCH_19.md).
- [ ] Export to VittixReport — on hold by user direction (2026-12-02); excluded
      from the proposed next-version release.

## Verification and production readiness

- [ ] Final Win32/Win64 Debug/Release tests and runtime/FD/design package rebuilds.
- [ ] Independent regressions for every corrected wrong-result path.
- [ ] Final actual Firebird 5 local/server identities, totals, errors and recovery.
- [ ] Repeatable 10K/100K/1M scalability evidence including memory/lifecycle.
- [ ] Enable and verify ReportMemoryLeaksOnShutdown in test applications, including
      headless reporting and repeated lifecycle checks (explicit review item).
- [ ] DPI 100/125/150/200 percent and native/light/dark visual verification.
- [ ] Delphi 10.3 and Delphi 12.2 compatibility verification.
- [ ] IDE installation, editing, streaming, inheritance and teardown checks.
- [ ] Installer and documentation validation; real application integration.
- [ ] Final requirement-by-requirement audit with release blockers resolved.

Publishing, pushing or tagging a release is not inferred from implementation work.

## Current implementation batch

Client legacy integral/Currency overflow checks, checked native BCD conversion,
legacy/footer bookmark cleanup and virtual message routing are implemented.
Independent before run: the same tests against original HEAD production source
reproduce 23 failures (719 discovered, 694 passing, 2 ignored). Final after matrix:
719 discovered, 717 passed, 2 ignored on all four configurations; 12 actual
Firebird cases each and 20 successful clean rebuilds. Each of the 23 prior
failures passes in every after configuration. Evidence and limits are in
[the batch 1 report](REVIEW_COMPLETION_BATCH_1.md).

Batch 2 now unifies footer selection legacy accumulation with the engine's checked
typed accumulator. Exact selection avoids the legacy pass entirely, applies the
shared numeric source policy and preserves native high-scale/promoted results.
Twelve new cases cover both dataset containers. The final serialized matrix
passes 731 discovered / 729 passed / 2 ignored in four configurations, with
12 actual Firebird cases each and 20 clean rebuilds. The same tests against
original production source reproduce 31 failures; all pass in every after run.
See [batch 2 evidence and limits](REVIEW_COMPLETION_BATCH_2.md). Overlapping
test processes contended on clipboard/INI state; those runs are excluded.

Next: correct legacy local/server filtering and extend precision/capacity checks
to server mapping, then continue the full remaining scope above.

Batch 3 corrects native numeric footer mask conversion. Final matrix: 739
discovered / 737 passed / 2 ignored in all four configurations, 12 actual Firebird
cases each and 20 clean rebuilds. Original production source with the same tests
reproduces 39 failures, all of which pass after the changes. See
[batch 3 evidence and limits](REVIEW_COMPLETION_BATCH_3.md).

Batch 4 corrects trusted native client numeric relations/ranges in default mode,
with strict invalid-operand failure, latched errors and recovery. Final matrix:
747 discovered / 745 passed / 2 ignored in all four configurations, 12 actual
Firebird cases each, 20 clean rebuilds. Original source with the same tests has
59 failures, all passing after. See [batch 4](REVIEW_COMPLETION_BATCH_4.md).

Batch 5 adds native SQL integer threshold rewrites and bounded Firebird decimal
domain/binding, plus active default controller reapply and failed-filter total
invalidation/recovery. Final matrix: 754 discovered / 752 passed / 2 ignored in
four configurations, 13 actual Firebird cases each, 20 clean rebuilds. Original
production source reproduces 65 failing cases in seven shared test units, all
passing after. The whole before/after suites are not identical because SQLBuilder
gains two API tests and revised CAST assertions. See [batch 5](REVIEW_COMPLETION_BATCH_5.md).

Current Win32 filtering measurements cover 112 independently checked cases across
both containers and 1K/10K/50K/100K rows. All pass, including all default-mode
cases; the 32 historical legacy native mismatches no longer reproduce. Raw
measurements establish a current cost baseline, not a speedup claim against
different incorrect selections. One-million-row and broader scenario/platform
measurements remain open.

Next work: server aggregate safety and exact server capability/error-scope
integration, then operation scopes/unfiltered totals, incremental scalability,
architecture and the remaining features and release checks above.

Batch 6 implements checked/atomic server mapping, SUM/count AVG, native wide
count reading, scope-change guards and changed-datasource retry binding. Final
matrix: 770 discovered / 768 passed / 2 ignored in four configurations, 18 actual
Firebird cases each, 20 clean rebuilds. Original source reproduces 83 failures
across shared test units, all passing after. A separate native conversion/count
probe passes 22 boundary checks per platform. See [batch 6](REVIEW_COMPLETION_BATCH_6.md).

Next implementation: exact server filtering capability and application-filter
scope admission, followed by explicit operation scopes and unfiltered totals.

Batch 7 adds optional bounded exact server filtering, source/metadata admission,
application-filter rejection, atomic provider handover and no-fallback errors in
Server/Auto. Invalid filters remain latched across plain refresh, aggregation mode
changes and direct recalculation until filtering succeeds again. Final matrix:
781 discovered / 779 passed / 2 existing ignores in four configurations, 20 actual
Firebird cases each and 20 successful rebuilds. Original source with shared tests
reproduces 85 failures and 10 errors, all passing after. See
[batch 7 evidence and limits](REVIEW_COMPLETION_BATCH_7.md). Display/global search
and unsupported native source/backend domains still require the documented client
route; bounded support does not complete the broad source/scope contract.

Next: explicit operation scopes/unfiltered provider totals, paged full-dataset
operations, incremental scalability, architecture, remaining professional features
and final release checks. The full review remains incomplete.

Batch 8 completes explicit aggregation/export scopes, unfiltered admitted FireDAC
server totals and full export for FireDAC fetch paging/native page loaders. It
also matches explicit export footers, retains current application context,
prevents generated-parameter collisions and rejects stale SQL ownership.
Final matrix: 822 discovered / 820 passed / 2 inherited ignores in all four
configurations, 23 actual Firebird cases each and 20 successful rebuilds. All 41
new scope cases pass per configuration. An isolated same-test-unit development
checkpoint reproduces four context failures; all pass after correction. The 95
historical unsuccessful shared cases also pass in every current configuration.
See [batch 8 evidence and limits](REVIEW_COMPLETION_BATCH_8.md) and the
[data-scope contract](../design/DATA_SCOPES.md).

Current next stage: incremental aggregation with committed mutation tracking and
a full-scan oracle, followed by controller extraction, remaining professional
features and final release checks. The full review remains incomplete.

Batch 9 completes native Count/Sum incremental aggregation and adds Avg within
its documented admission contract: committed native mutation tracking, typed
statistics, event lifetime and conservative full-scan recovery. Final matrix:
908 discovered / 906 passed / 2 existing ignores in all four configurations,
86 incremental cases, 23 actual Firebird cases each and 20 successful rebuilds.
Both native containers pass 100,000 rows / 500 edits with zero additional scans.
The same typed fixture reproduces 37 missing capability/performance expectations
on the integer-only development checkpoint; all pass in every final configuration.
See [batch 9 evidence and limits](REVIEW_COMPLETION_BATCH_9.md).

Current next stage: controller extraction, remaining professional features and
final release checks. The full review remains incomplete. Shared external writes,
incremental Min/Max/approximate arithmetic and wider million-row/latency/heap
measurements remain outside the completed native Count/Sum stage.

Batch 10 extracts search, persistence, notification dispatch and renderer state
into four collaborators, retaining the controller facade and existing DFM/source
surface. It also guards a matched pre-existing inactive-link resize crash.
Final matrix: 919 discovered / 917 passed / 2 existing ignores in each of four
configurations, 11 contract cases, 23 actual Firebird cases each and 20 passing
rebuilds. All four DFM/layout snapshots match the pre-extraction bytes. The same
contract unit gives 10 passes / 1 reproduced failure before and 11 passes after.
See [batch 10 evidence and limits](REVIEW_COMPLETION_BATCH_10.md).

Current next stage: typed conditional formatting, remaining professional features
and final release checks. The full review remains incomplete.

Batch 11 completes typed conditional formatting within its native field contract:
exact integer/Currency/BCD comparisons, ranges, null/date/time rules, cross-field
conditions and an application callback. It also corrects DFM condition persistence,
collection copying/ownership and pre-epoch chronological comparison. Final matrix:
990 discovered / 988 passed / 2 existing ignores in each of four configurations,
71 formatting cases, 23 actual Firebird cases each and 20 successful rebuilds.
The identical six-case probe gives one pass/five failures at completed batch 10
and six passes after; new capability expectations are distinguished from the DFM
persistence bug. See [batch 11 evidence and limits](REVIEW_COMPLETION_BATCH_11.md).

Current next stage: multi-level row grouping and group subtotal rows, followed by
remaining professional features and final release checks. The full review remains
incomplete. No release or binary compatibility claim is made.

Batch 12 adds opt-in native read-only grouping and subtotal bands, with typed
merged keys, expand/collapse, original-bookmark detail navigation, tracked mutation
invalidation, safe refresh/retry and DFM/optional layout JSON persistence. Final
matrix: 1053 discovered / 1051 passed / 2 existing ignores in four configurations,
63 grouping cases, 71 existing condition cases, 23 actual Firebird cases each and
20 successful rebuilds. A 10000-row independent-total/scan-count regression and
an inspected native render accompany the [batch 12 report](REVIEW_COMPLETION_BATCH_12.md).
This is a new API, with no asserted old-suite failure count or speedup.

Current next feature: checkbox row selection. Native grouped editing, band export,
arbitrary provider views, wider scalability and full release checks remain open.
The complete source review is still incomplete.

Batch 13 adds opt-in native indicator checkboxes, Space/Ctrl+Space toggles and
presentation persistence. Bookmark scope validation prevents stale CDS filter
positions from selecting another identity, rejects unscoped page bookmarks and
shares the existing selected totals/export store. Edit-state guards, editor key
handoff, focus and readable checked-row colors are verified. Final matrix:
1095 discovered / 1093 passed / 2 existing ignores in all four configurations,
42 checkbox cases, 23 actual Firebird cases each and 20 successful rebuilds.
See [batch 13 evidence and limits](REVIEW_COMPLETION_BATCH_13.md).

Current next feature: user-defined summary expressions. The complete review and
final release verification remain open.

Batch 14 adds bounded user-defined decimal summary expressions, with row products,
aggregate arithmetic/ratios, null semantics, rounding, overflow diagnostics and
shared client scans. Explicit local/selected scopes, group subtotals, scoped export
footers and DFM/optional column JSON are integrated; unsupported server routes
reject. Final matrix: 1172 discovered / 1170 passed / 2 existing ignores in all
four configurations, 77 expression cases, 23 actual Firebird cases each and 20
successful rebuilds. Native rendering and current-input hashes accompany the
[batch 14 report](REVIEW_COMPLETION_BATCH_14.md). No historical speedup or old-source
same-test failure count is asserted for this new API.

Current next feature: column filter row. The complete source review and final
release verification remain open.

Batch 15 adds an opt-in native column filter band with draft/Enter/Escape/clear
behavior, exact existing filter routing, validation/conflict errors, edit-state
and saved-filter/search guards, geometry tracking and DFM/optional layout mode.
Final matrix: 1212 discovered / 1210 passed / 2 existing ignores in all four
configurations, 40 filter-row cases, 23 actual Firebird cases each and 20 successful
rebuilds. See [batch 15 evidence and limits](REVIEW_COMPLETION_BATCH_15.md).

Current next feature: multi-line cell rendering. The complete source review and
final release verification remain open.

Batch 16 adds opt-in per-column WordWrap and uniform DataRowLines, memo/display
text rendering, clipped Unicode/newline/tab handling, font/DPI geometry and
DFM/optional layout persistence. It preserves filter-editor showing/focus through
layout changes and updates the feature demo. Final matrix: 1270 discovered /
1268 passed / 2 existing ignores in each of four configurations, 58 multiline
cases, 23 actual Firebird cases each and 20 successful rebuilds. Four additional
feature-demo rebuilds pass. See [batch 16](REVIEW_COMPLETION_BATCH_16.md).

Current next feature: master-detail expandable rows. The complete source review
and final release verification remain open.

Batch 17 adds a lazy native master-detail projection with exact integer/string
keys, independent loader datasets, bounded snapshots, inline input/error/retry,
original bookmark navigation and master-only totals/exports. Filter/sort/mutation
changes discard cached expansion; source view changes cannot restore old-view
bookmarks, and invalidation clears old cell text. Final matrix: 1339 discovered /
1337 passed / 2 existing ignores in four configurations, 69 new cases, 23 actual
Firebird cases each and 20 successful rebuilds, plus four feature-demo builds.
See [batch 17 evidence and limits](REVIEW_COMPLETION_BATCH_17.md).

Current next feature: column band headers. The complete source review and final
release verification remain open.

Batch 18 adds nested HeaderBandPath metadata and opt-in ColumnBandsVisible, with
clipped merged spans, frozen-boundary splits, leaf/filter/data height separation,
native leaf gestures and persistence. Hidden-column filter editors now use native
raw slots. Final matrix: 1399 discovered / 1397 passed / 2 existing ignores in four
configurations, 59 band cases plus the new filter-slot regression (41 filter-row
cases total), 23 actual Firebird cases each and 20 successful rebuilds, plus four
feature-demo builds. See [batch 18 evidence and limits](REVIEW_COMPLETION_BATCH_18.md).

Batch 18 next feature: grid-specific PDF printing. The complete source review and
final release verification remain open.


## Grid-specific PDF printing completed (2026-12-02)

Native GDI raster pages are written directly as PDF 1.4 without a printer driver
or reporting component. ExportToPDF/vefPDF reuse included columns and explicit
operation scopes, preserve source state, repeat headers/bands, wrap text, reserve
numeric widths and print matching master totals. Bounds/oversized content reject
before publication; cancellation and generation failure preserve existing output.
PDFOptions, file-only export-dialog paper/orientation choices and the demo's
Print PDF action are available. Text is rasterized and not searchable/selectable;
expanded/grouped presentation rows and custom drawing are outside this stage.

Final matrix: 1445 discovered / 1443 passed / 2 existing ignores in four
configurations, 46 PDF cases, 23 actual Firebird cases each, twenty standard
rebuilds plus four isolated feature-demo builds. Strict independent PDF parsing
and all ten rendered pages per architecture were checked. See
[batch 19](REVIEW_COMPLETION_BATCH_19.md) and its evidence for limits and hashes.

Current next work: next-version release preparation. Export to VittixReport is
on hold by user direction (2026-12-02). See the
[proposed v2.3.0 release plan](../RELEASE_PLAN_2_3.md). The complete source review
and final production/release verification remain open.


## v2.3.0 release Stage1 handoff (2026-12-02)

The owner authorized preservation/inventory only. Batches16–19 are now preserved
as one real combined checkpoint aa8eec8998362d4f16aead042debbc1d081d1a0d; they share
layout/persistence/project/demo integration. No production implementation bytes
were edited during Stage1. Existing numerical defaults were not changed.

All17 open checklist items above have release dispositions in
[tracker-dispositions.json](../releases/stage1/tracker-dispositions.json).
The authoritative ledger has45 entries:4 BLOCKER,17 REQUIRED VERIFICATION,
13 RESOLVED WITH EVIDENCE,6 ACCEPTED LIMITATION and5 DEFERRED FEATURE.
Open gate severities:2 Critical,16 High,3 Medium. In particular REL-045 records
AsFloat/15-digit conversion in non-PDF numeric export as a source-level precision
risk requiring independent Stage2 tests; it is not a deferred feature.

[Scope](../releases/V2_3_0_RELEASE_SCOPE.md),
[compatibility](../releases/V2_3_0_COMPATIBILITY_INVENTORY.md),
[evidence matrix](../releases/V2_3_0_EVIDENCE_MATRIX.md) and
[Stage1 report](../releases/V2_3_0_RELEASE_STAGE_1_REPORT.md) are the handoff.
Existing open checkboxes are deliberately retained until evidence closes the
applicable release gate. Stage1 completion is not financial or release clearance.
Stop after Stage1; no Stage2 execution is authorized by this handoff.

## Stage2 reconciliation — 2026-12-02

- REL-045: independently reproduced and corrected native non-PDF decimal loss;
  owner-approved high-precision XLSX text policy;1818 comparisons and18 actual
  Calc after workbooks have zero value mismatches.
- REL-002/039: pending-edit post regressions corrected;shared58 before/after
  cases plus20 deferred lifecycle cases and canonical existing fault suites pass.
- REL-003: actual v2.2.0 consumer compiles and original DFM loads/rewrites on both
  architectures;API/default/schema comparison and automated persistence pass.
- REL-030: existing validity suites plus20 fixed-seed x240 mutation cases pass.
- Final canonical matrix:1555 discovered/1553 passed/2 inherited ignores each;
  zero failed/error/reported leaks;23 actual Firebird each.20 canonical and
  four extra demo builds pass. No process heap/IDE/scale clearance inferred.
- Current remaining original blockers:REL-001 owner support-scope acceptance,
  REL-010 Stage4 metadata and REL-017 Stage5 portable media. Full review checklist
  remains open where these or assigned Stage3+ tasks apply. Export display cost
  increased materially;owner review and REL-006 Stage3 measurements remain.

Stage2 provider follow-up (`954138c`): direct SQL-changing operations reject
pending query edits;provider destruction preserves the editor/current SQL view
(including wrapper SQL) instead of cancelling it. Browse-state original-SQL
restoration is retained. Twelve cases fail before on both targets and pass after;
the final matrix includes110 new cases. Applications should finish edits before
releasing a provider when original-SQL teardown restoration is required.
