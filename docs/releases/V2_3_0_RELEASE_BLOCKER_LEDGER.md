# v2.3.0 consolidated release blocker ledger

2026-12-02. **Authoritative checklist for later release gates. Financial production remains NO-GO.**
The owner accepted Stage1 and authorized Stage2. Latest dispositions for all45
identifiers are in the [Stage2 execution table](V2_3_0_STAGE_2_EXECUTION_TABLE.md)
and its [machine-readable ledger](stage2/execution-table.json); these supersede
the historical Stage1 final-disposition fields below. No later-stage clearance,
financial production, push, tag or publication is authorized.

Original four-blocker disposition: REL-045 **RESOLVED WITH EVIDENCE** under the
approved XLSX policy; REL-001 **BLOCKER** pending owner support-scope acceptance;
REL-010 **BLOCKER**, Stage4 metadata/support work; REL-017 **BLOCKER**, Stage5
portable-media evidence. Stage2 overall **CONDITIONAL PASS for owner review**.
REL-002/003 are resolved to the documented automated/native scope; shared-stage
REL-004/013/014/041 retain their later/owner requirements. Measured display export
slowdowns require owner review and REL-006 Stage3 investigation/acceptance.
Feature source checkpoint: `aa8eec8998362d4f16aead042debbc1d081d1a0d`.

Historical Stage1 classification counts: BLOCKER 4; REQUIRED VERIFICATION 17; RESOLVED WITH EVIDENCE 13; ACCEPTED LIMITATION 6; DEFERRED FEATURE 5.
Open gating items by severity: Critical 2; High 16; Medium 3.
Resolved rows describe bounded corrections with execution evidence, not global financial clearance.
Accepted limitations are existing documented boundaries; final release acceptance remains with the owner.
No correctness defect is classified as a deferred feature.

Evidence abbreviations: B9-A = [safety implementation](../audits/PHASE_3_B9A_FINANCIAL_SAFETY_IMPLEMENTATION.md);
Batches refer to `docs/audits/REVIEW_COMPLETION_BATCH_N.md` and their retained evidence.
FIN references resolve to [B9 ledger](../audits/PHASE_3_B9_FINANCIAL_CORRECTNESS_GATE.md);
PERF references resolve to [performance baseline](../audits/PHASE_2_PERFORMANCE_BASELINE.md).
P1 references retain the [original audit](../audits/PHASE_1_CORE_STABILITY_AUDIT.md) and
[Phase1.1 reconciliation](../audits/PHASE_1_1_VERIFICATION_GATE.md), including findings not independently reproduced.

## REL-001 — Financial supported-source/backend release clearance

- Classification / severity / responsible release stage: **BLOCKER / Critical / 2**.
- Affected feature: Financial supported-source/backend release clearance. Existing identifiers: FIN-001 through FIN-021; tracker financial gates.
- Source reference: Aggregation.Engine, Exact.Aggregation, Provider.FireDAC, Filter.Engine, Controller. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`; DBGrid denotes `source/Vittix.DBGrid.pas`, and project/test references retain their stated roots.
- Existing evidence: B9-A and batches 1–9 correct bounded native paths; batch19 matrix matches current inputs.
- Remaining work and acceptance criteria: Finish an operation × source × backend × precision contract, adversarial results and failure/recovery audit; no claim of universal coverage.
- Required owner decision: Approve the explicit supported financial scope after evidence.
- Final disposition: **OPEN; financial production NO-GO retained**.

## REL-002 — All scanning paths balance controls and restore bookmarks

- Classification / severity / responsible release stage: **REQUIRED VERIFICATION / High / 2**.
- Affected feature: All scanning paths balance controls and restore bookmarks. Existing identifiers: Tracker bookmark gate; P1-001..009.
- Source reference: Aggregation.Engine, FooterPanel, Export.Engine, Provider, Controller.Search, Grouping, MasterDetail. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Existing fault regressions and batch1/2/8/10 results; not every path independently audited.
- Remaining work and acceptance criteria: Trace each scan cleanup and injected restoration failure; ensure no implicit posts and balanced cleanup.
- Required owner decision: None until a demonstrated compatibility tradeoff arises.
- Final disposition: **OPEN**.

## REL-003 — Public API, DFM and saved-settings compatibility

- Classification / severity / responsible release stage: **REQUIRED VERIFICATION / High / 2**.
- Affected feature: Public API, DFM and saved-settings compatibility. Existing identifiers: Batch10 contracts; compatibility inventory.
- Source reference: Controller, ColumnInfo, Layout, FilterSets, DBGrid. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Static interface inventory and existing DFM/layout tests; no actual inherited-form IDE check.
- Remaining work and acceptance criteria: Compile old consumer source and load/rewrite legacy DFM/layout/filter fixtures; classify behavioral changes.
- Required owner decision: Choose restore/migration/v3 only if a confirmed incompatible contract remains.
- Final disposition: **OPEN; no major-version decision made**.

## REL-004 — Compiler/platform support must match actual evidence

- Classification / severity / responsible release stage: **REQUIRED VERIFICATION / High / 2/3**.
- Affected feature: Compiler/platform support must match actual evidence. Existing identifiers: FIN-015; tracker Delphi10.3/12.2 gate.
- Source reference: Defines.inc, package projects, README, CONTRIBUTING. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Delphi12 compiler36.0 four configurations; local executable version recorded; no actual10.3 evidence.
- Remaining work and acceptance criteria: Record exact compiler/IDE update; test advertised targets or narrow claims; distinguish runtime from IDE install.
- Required owner decision: Whether to require actual10.3 verification or ship those projects explicitly unverified.
- Final disposition: **OPEN**.

## REL-005 — Process-level leak, handle and lifecycle stress

- Classification / severity / responsible release stage: **REQUIRED VERIFICATION / High / 3**.
- Affected feature: Process-level leak, handle and lifecycle stress. Existing identifiers: Tracker ReportMemoryLeaksOnShutdown gate.
- Source reference: Tests, demo, Controller, Mutations, projections, exporter. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: DUnitX reports no leaked tests; that is not a process-heap audit.
- Remaining work and acceptance criteria: Capture shutdown heap reports and repeated lifecycle/handle/memory behavior with failures and cancellation.
- Required owner decision: Accept any documented external-library baseline only after isolation.
- Final disposition: **OPEN**.

## REL-006 — Candidate 10K/100K/1M scalability and memory evidence

- Classification / severity / responsible release stage: **REQUIRED VERIFICATION / High / 3**.
- Affected feature: Candidate 10K/100K/1M scalability and memory evidence. Existing identifiers: PERF-001..008; tracker scalability.
- Source reference: benchmarks/src, Aggregation.Engine, scopes and projections. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Historical measured pairs and batch9 100K mutation evidence; no final broad candidate certification.
- Remaining work and acceptance criteria: Run matched Release scenarios, verify results/memory; establish rejection behavior for bounded features.
- Required owner decision: Approve investigated performance tradeoffs and realistic application limits.
- Final disposition: **OPEN**.

## REL-007 — Native/light/dark DPI and input integration

- Classification / severity / responsible release stage: **REQUIRED VERIFICATION / Medium / 3**.
- Affected feature: Native/light/dark DPI and input integration. Existing identifiers: Tracker 100/125/150/200 gate.
- Source reference: DBGrid, Renderer, Filter.Row, Header.Bands, projections. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Native fixture captures and programmatic DPI cases; broad style/monitor scenarios unverified.
- Remaining work and acceptance criteria: Run the stated DPI/style/input matrix including feature interactions; retain screenshots and defect results.
- Required owner decision: None unless narrowing advertised support.
- Final disposition: **OPEN**.

## REL-008 — Actual IDE install, property editing, inheritance and teardown

- Classification / severity / responsible release stage: **REQUIRED VERIFICATION / High / 3**.
- Affected feature: Actual IDE install, property editing, inheritance and teardown. Existing identifiers: Tracker IDE gate.
- Source reference: Reg, runtime/FD/design packages, published grid settings. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Design packages compile; automated streaming tests exist; no installed-IDE smoke evidence.
- Remaining work and acceptance criteria: Use disposable IDE profile; register, edit, save/reopen inherited forms, rebuild consumer and uninstall.
- Required owner decision: Provide/choose an IDE environment when that stage is authorized.
- Final disposition: **OPEN**.

## REL-009 — Interactive demo and representative consumer application

- Classification / severity / responsible release stage: **REQUIRED VERIFICATION / High / 3**.
- Affected feature: Interactive demo and representative consumer application. Existing identifiers: Tracker real application integration.
- Source reference: demos/features-demo, consumer provider/layout usage. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Four demo compilations; interactiveRuntimeExercised=false.
- Remaining work and acceptance criteria: Run feature combinations with a real application dataset and saved layouts; capture outcomes.
- Required owner decision: Select the representative consumer application and dataset/provider.
- Final disposition: **OPEN**.

## REL-010 — Inconsistent version and support declarations

- Classification / severity / responsible release stage: **BLOCKER / High / 4**.
- Affected feature: Inconsistent version and support declarations. Existing identifiers: Version metadata inventory.
- Source reference: installer/build-installer.ps1, .iss, R/FD/D .dproj/.res, demo, README, CONTRIBUTING. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Script2.1.0; ISS2.2.0; packages1.1.0.0; demo1.0.4.0; conflicting target wording.
- Remaining work and acceptance criteria: Choose one release version input and project it consistently; validate payload version resources and docs.
- Required owner decision: Approve final version after compatibility gate; metadata not finalized in Stage 1.
- Final disposition: **OPEN**.

## REL-011 — Installer payload completeness, clean install, upgrade and removal

- Classification / severity / responsible release stage: **REQUIRED VERIFICATION / High / 4**.
- Affected feature: Installer payload completeness, clean install, upgrade and removal. Existing identifiers: Tracker installer gate.
- Source reference: installer/build-installer.ps1, VittixDBGridController.iss. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Build/source scripts inspected; actual installed-payload validation not established.
- Remaining work and acceptance criteria: Build fresh advertised R/FD/D payloads; test source-only, spaces, registration, v2.2 upgrade and installer-owned uninstall.
- Required owner decision: Approve supported compiler payload set; do not equate optional missing payload with success.
- Final disposition: **OPEN**.

## REL-012 — Final frozen-candidate matrix

- Classification / severity / responsible release stage: **REQUIRED VERIFICATION / High / 5**.
- Affected feature: Final frozen-candidate matrix. Existing identifiers: Tracker final four-config/package gate.
- Source reference: tests/Verify-FinancialSafety.ps1, packages, demo, probes. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Matching batch19 inputs:1443 passes+2 ignores each;20+4 builds.
- Remaining work and acceptance criteria: Run final matrix after relevant fixes/metadata are frozen; tie source and payload hashes to candidate commit.
- Required owner decision: Authorize later release stage; existing results are implementation evidence only.
- Final disposition: **OPEN**.

## REL-013 — Independent regressions cover every corrected wrong-result path

- Classification / severity / responsible release stage: **REQUIRED VERIFICATION / High / 2/5**.
- Affected feature: Independent regressions cover every corrected wrong-result path. Existing identifiers: Tracker independent regression gate.
- Source reference: Financial/provider/filter/scope tests and arithmetic probes. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: B9-A and batch1–6 before/after literal oracles; latest suite contains those cases.
- Remaining work and acceptance criteria: Map every corrected finding to an independent expected result and executed case; fill missing boundaries.
- Required owner decision: None; do not close solely through client/server agreement.
- Final disposition: **OPEN**.

## REL-014 — Final actual Firebird identities, totals, errors and retry

- Classification / severity / responsible release stage: **REQUIRED VERIFICATION / High / 2/5**.
- Affected feature: Final actual Firebird identities, totals, errors and retry. Existing identifiers: FIN-014..016/019/020; tracker actual backend gate.
- Source reference: Provider.FireDAC, integration fixtures. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Latest four suites record23 available/0 unavailable each; B9-A reported5.0.4.1812.
- Remaining work and acceptance criteria: Use isolated test databases and bitness-matched clients; verify exact domains/casts/AVG/counts and failure scopes.
- Required owner decision: Approve only measured backend/type domains.
- Final disposition: **OPEN**.

## REL-015 — Disposition of two inherited ignored tests

- Classification / severity / responsible release stage: **REQUIRED VERIFICATION / Medium / 3/5**.
- Affected feature: Disposition of two inherited ignored tests. Existing identifiers: Layout fixture ignores.
- Source reference: tests/src/Vittix.Tests.Layout.pas. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: FooterCanCopyFooterSummary:clipboard contention; ChooserFocusSearchBoxSelectsSearchEdit:visible focus.
- Remaining work and acceptance criteria: Run meaningful interactive equivalents or retain an explicit justified exception; no new unexplained skips.
- Required owner decision: Accept documented remaining test exceptions in the release packet.
- Final disposition: **OPEN**.

## REL-016 — CI gate and documentation alignment

- Classification / severity / responsible release stage: **REQUIRED VERIFICATION / Medium / 4/5**.
- Affected feature: CI gate and documentation alignment. Existing identifiers: Current delphi12.yml versus CONTRIBUTING.
- Source reference:  .github/workflows/delphi12.yml, CONTRIBUTING. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Workflow statically covers Release Win32/64; its actual run history not inspected.
- Remaining work and acceptance criteria: Align documented jobs, desktop serialization, Debug coverage and actual-backend evidence; retain manual gaps.
- Required owner decision: Choose runner/toolchain availability; no claim of unobserved CI execution.
- Final disposition: **OPEN**.

## REL-017 — Portable evidence is incomplete because media paths are ignored

- Classification / severity / responsible release stage: **BLOCKER / High / 5**.
- Affected feature: Portable evidence is incomplete because media paths are ignored. Existing identifiers: Stage 1 local artifact inventory.
- Source reference: docs/audits/evidence/**/visual/Win32 and Win64. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: 54 retained artifacts untracked/ignored;1126 artifact hashes recorded; logs/manifests preserved.
- Remaining work and acceptance criteria: Package and hash a portable external evidence archive including visual/PDF artifacts; verify manifest paths; do not commit generated binaries.
- Required owner decision: Choose approved artifact storage/publication with the candidate packet.
- Final disposition: **OPEN; local media retained, not silently promoted to tracked evidence**.

## REL-018 — Legacy integral and retained Currency accumulator overflow corrections

- Classification / severity / responsible release stage: **RESOLVED WITH EVIDENCE / Critical / 2**.
- Affected feature: Legacy integral and retained Currency accumulator overflow corrections. Existing identifiers: FIN-001/002; batches1/2/6.
- Source reference: Aggregation.Engine, ColumnInfo, FooterPanel, Controller. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Batch1 same-source23 failures before/0 after; selection/server extensions; latest suite passes.
- Remaining work and acceptance criteria: Retain signed overflow, independent extrema and retry oracles; final broader contract remains REL-001.
- Required owner decision: No lifting of financial NO-GO implied.
- Final disposition: **BOUNDED CORRECTIONS VERIFIED; not a claim of arbitrary source retention**.

## REL-019 — Native BCD quantization and approximate fallback corrections

- Classification / severity / responsible release stage: **RESOLVED WITH EVIDENCE / Critical / 2**.
- Affected feature: Native BCD quantization and approximate fallback corrections. Existing identifiers: FIN-003/004; batches1/2/3/6.
- Source reference: Aggregation.Engine, Exact.Aggregation, FooterPanel. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Lossy legacy representation rejects; supported native exact arithmetic/footer digits verified.
- Remaining work and acceptance criteria: Retain representation/capacity/recovery cases; source/backend breadth remains REL-001.
- Required owner decision: Approve only documented admitted representations.
- Final disposition: **BOUNDED CORRECTIONS VERIFIED**.

## REL-020 — Native integer/decimal relational identities corrected

- Classification / severity / responsible release stage: **RESOLVED WITH EVIDENCE / Critical / 2**.
- Affected feature: Native integer/decimal relational identities corrected. Existing identifiers: FIN-006/007; batches4/5/7.
- Source reference: Filter.Engine, Provider, Provider.FireDAC, Controller. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Batch4 same revised59 failures before/0 after; guarded Firebird domain tests; batch19 suites.
- Remaining work and acceptance criteria: Preserve native predicates and error latch; do not call display equality mathematical equality.
- Required owner decision: No further decision for already implemented bounded paths.
- Final disposition: **BOUNDED CORRECTIONS VERIFIED**.

## REL-021 — Reject unsafe exact Currency/custom numeric admission

- Classification / severity / responsible release stage: **RESOLVED WITH EVIDENCE / High / 2**.
- Affected feature: Reject unsafe exact Currency/custom numeric admission. Existing identifiers: FIN-008/013; B9-A.
- Source reference: Exact.Aggregation, Filter.Engine. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: B9-A32 identical before/after cases include volatile custom accessors and source rejection.
- Remaining work and acceptance criteria: Retain unsupported result/recovery and no-accessor-read cases; raw upstream loss is REL-022.
- Required owner decision: No trusted custom adapter approved.
- Final disposition: **UNSAFE ADMISSION CLOSED BY EXPLICIT REJECTION**.

## REL-022 — Original digits lost in floating-backed Currency cannot be reconstructed

- Classification / severity / responsible release stage: **ACCEPTED LIMITATION / High / 2**.
- Affected feature: Original digits lost in floating-backed Currency cannot be reconstructed. Existing identifiers: FIN-005/008; existing native source contract.
- Source reference: Exact.Aggregation, Provider.FireDAC. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Lossy source/accessor evidence; exact mode conservatively rejects; legacy retains declared representation.
- Remaining work and acceptance criteria: Document admitted native BCD alternatives; audit any advertised source claim under REL-001.
- Required owner decision: Confirm release scope excludes unproven original-unit retention.
- Final disposition: **EXISTING CONTRACT BOUNDARY; owner release acceptance pending**.

## REL-023 — Failed exact scan/provider publication and retry

- Classification / severity / responsible release stage: **RESOLVED WITH EVIDENCE / Critical / 2**.
- Affected feature: Failed exact scan/provider publication and retry. Existing identifiers: FIN-018/020; B9-A and batch6.
- Source reference: Aggregation.Engine, Controller, Provider.FireDAC. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Atomic invalid-before-build publication, propagated SQL error and successful recovery cases.
- Remaining work and acceptance criteria: Retain direct getter/footer/missing-column/callback tests; broad scan cleanup remains REL-002.
- Required owner decision: None beyond supported-scope approval.
- Final disposition: **BOUNDED DEFECTS CLOSED WITH EVIDENCE**.

## REL-024 — Provider AVG/count metadata and native scale normalization

- Classification / severity / responsible release stage: **RESOLVED WITH EVIDENCE / Critical / 2**.
- Affected feature: Provider AVG/count metadata and native scale normalization. Existing identifiers: FIN-019/014; B9-A and batch6.
- Source reference: Provider.FireDAC, Controller, Exact.Aggregation. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Actual Firebird exact SUM/non-null COUNT normalization, widened BIGINT and empty/null tests.
- Remaining work and acceptance criteria: Keep raw legacy SQL-value contract distinct from classified exact results.
- Required owner decision: Approve bounded Firebird numeric domains, not unrestricted SQL parity.
- Final disposition: **BOUNDED MAPPING DEFECTS CLOSED**.

## REL-025 — Explicit exact AVG output scale respected

- Classification / severity / responsible release stage: **RESOLVED WITH EVIDENCE / High / 2**.
- Affected feature: Explicit exact AVG output scale respected. Existing identifiers: FIN-021; B9-A.
- Source reference: Exact.Aggregation. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Signed half-even scale-zero literal tests; final matrix covers them.
- Remaining work and acceptance criteria: Preserve default minimum-eight and explicit0..28 scale tests.
- Required owner decision: No default-policy migration authorized.
- Final disposition: **CORRECTION VERIFIED**.

## REL-026 — Strict exact server capability and binding preflight implemented

- Classification / severity / responsible release stage: **RESOLVED WITH EVIDENCE / High / 2**.
- Affected feature: Strict exact server capability and binding preflight implemented. Existing identifiers: FIN-009/016; batch7.
- Source reference: Provider, Provider.FireDAC, Controller. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Read-only preflight, unsupported/refinement rejection, no local fallback, invalidation/retry; actual Firebird tests.
- Remaining work and acceptance criteria: Keep cast/capacity/type-domain admission; final source/backend coverage REL-001/014.
- Required owner decision: Do not broaden beyond measured domains without approval.
- Final disposition: **HISTORICAL UNSUPPORTED STATUS SUPERSEDED WITHIN BOUNDED CAPABILITY**.

## REL-027 — Derived/custom sources and unrestricted backend types excluded

- Classification / severity / responsible release stage: **ACCEPTED LIMITATION / High / 2**.
- Affected feature: Derived/custom sources and unrestricted backend types excluded. Existing identifiers: FIN-010/011/015/016.
- Source reference: Exact.Aggregation, Filter.Engine, Provider.FireDAC. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Rejection tests; SQLite storage affinity evidence; no arbitrary INT128/DECFLOAT or Delphi10.3 certification.
- Remaining work and acceptance criteria: State per-operation source/backend matrix; no recover-original-decimal promise on SQLite REAL.
- Required owner decision: Confirm supported target/type matrix through REL-004/041.
- Final disposition: **EXISTING BOUNDARY; final scope approval pending**.

## REL-028 — Display equality and empty COUNT retain established contracts

- Classification / severity / responsible release stage: **ACCEPTED LIMITATION / Medium / 2**.
- Affected feature: Display equality and empty COUNT retain established contracts. Existing identifiers: FIN-012/017.
- Source reference: Filter.Engine, Exact.Aggregation, Provider.FireDAC. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Display equality/locale and empty/null normalization tests.
- Remaining work and acceptance criteria: Document mathematical relational operators versus display =/<> and component Empty COUNT policy.
- Required owner decision: Preserve compatibility unless separately approved migration.
- Final disposition: **RETAIN INTENTIONAL CONTRACT**.

## REL-029 — Selected/filtered/entire/server aggregate scopes are explicit

- Classification / severity / responsible release stage: **RESOLVED WITH EVIDENCE / High / 2**.
- Affected feature: Selected/filtered/entire/server aggregate scopes are explicit. Existing identifiers: Batches8/13/14; tracker scope gate.
- Source reference: Provider, Controller, Selection, FooterPanel, Export.Engine. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Scope-matched literal totals, selected bookmark invalidation and paged/full-source regressions.
- Remaining work and acceptance criteria: Retain original SQL WHERE and application-refinement guards; no cross-page selection identity promise.
- Required owner decision: No default global scope expansion approved.
- Final disposition: **IMPLEMENTED/VERIFIED FOR ADMITTED SOURCES**.

## REL-030 — Incremental validity uses committed mutation tokens and full-scan oracle

- Classification / severity / responsible release stage: **RESOLVED WITH EVIDENCE / High / 2**.
- Affected feature: Incremental validity uses committed mutation tokens and full-scan oracle. Existing identifiers: PERF-001; batch9.
- Source reference: Mutations, Aggregation.Engine, Provider.FireDAC. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: 86 cases;30 combinations×120 mutations;100K rows×500 writes per native container in report.
- Remaining work and acceptance criteria: Retain stale-token/handler/rollback/filter/reseed tests; final stress/scale REL-005/006.
- Required owner decision: No wider operator/shared-writer support implied.
- Final disposition: **NATIVE COUNT/SUM/AVG STAGE VERIFIED**.

## REL-031 — Repeated sort and export allocation corrections

- Classification / severity / responsible release stage: **RESOLVED WITH EVIDENCE / Medium / 3**.
- Affected feature: Repeated sort and export allocation corrections. Existing identifiers: PERF-002/004; CheckpointA.
- Source reference: Sort.Engine, Export.Engine. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: 497af2b/7ba353f, golden outputs and measured matched historical benchmarks.
- Remaining work and acceptance criteria: Final candidate performance may differ; rerun comparable scenarios under REL-006.
- Required owner decision: No new speedup percentages without matched runs.
- Final disposition: **IMPLEMENTED; HISTORICAL MEASUREMENTS RETAINED**.

## REL-032 — Compiled filter fast paths and binding invalidation

- Classification / severity / responsible release stage: **RESOLVED WITH EVIDENCE / Medium / 3**.
- Affected feature: Compiled filter fast paths and binding invalidation. Existing identifiers: PERF-003; CheckpointB; batches4/5.
- Source reference: Filter.Engine. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: 418b2ea/0fe0426/3c85078 plus later native identity checks.
- Remaining work and acceptance criteria: Preserve display/callback semantics; assess candidate cost under REL-006.
- Required owner decision: Do not describe every original caching proposal as implemented.
- Final disposition: **IMPLEMENTED BOUNDED FAST PATHS**.

## REL-033 — Painting remains a measured responsiveness risk

- Classification / severity / responsible release stage: **ACCEPTED LIMITATION / Medium / 3**.
- Affected feature: Painting remains a measured responsiveness risk. Existing identifiers: PERF-005.
- Source reference: DBGrid, Renderer. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Historical paint/scroller measurements; stripe cache and later extraction exist.
- Remaining work and acceptance criteria: Verify actual UI responsiveness/DPI; promote observed regressions to blockers, not deferred features.
- Required owner decision: Accept measured remaining responsiveness only after Stage 3.
- Final disposition: **NO PARTIAL-REPAINT REWRITE CLAIMED**.

## REL-034 — Provider round-trip/prepared-command caching, keyset paging and changed auto-fit sampling

- Classification / severity / responsible release stage: **DEFERRED FEATURE / Low / 3**.
- Affected feature: Provider round-trip/prepared-command caching, keyset paging and changed auto-fit sampling. Existing identifiers: PERF-006/007/008.
- Source reference: Provider.FireDAC, Paging.FireDAC, DBGrid. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Original proposals and benchmarks; no evidence that these proposals were implemented.
- Remaining work and acceptance criteria: Exclude optional optimization work; verify current behavior/performance instead.
- Required owner decision: No architecture expansion under current feature freeze.
- Final disposition: **DEFERRED; NOT A CORRECTNESS WAIVER**.

## REL-035 — VittixReport integration

- Classification / severity / responsible release stage: **DEFERRED FEATURE / Low / Later**.
- Affected feature: VittixReport integration. Existing identifiers: User hold,2026-12-02.
- Source reference: No implemented integration asserted. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Owner explicitly placed it on hold.
- Remaining work and acceptance criteria: Keep excluded; do not implement.
- Required owner decision: Explicit future resume required.
- Final disposition: **ON HOLD**.

## REL-036 — Vector/searchable/tagged/hierarchical PDF and oversized-row splitting

- Classification / severity / responsible release stage: **DEFERRED FEATURE / Low / Later**.
- Affected feature: Vector/searchable/tagged/hierarchical PDF and oversized-row splitting. Existing identifiers: Batch 19 contract.
- Source reference: Print.PDF, Export.Engine. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Raster pages strict-parsed/rendered; oversized content rejects.
- Remaining work and acceptance criteria: Keep raster/master-record scope explicit; no optional expansion.
- Required owner decision: New authorization required for future scope.
- Final disposition: **EXCLUDED FROM v2.3.0**.

## REL-037 — Grouped editing, direct-query/nested/async details and cross-page projection features

- Classification / severity / responsible release stage: **DEFERRED FEATURE / Low / Later**.
- Affected feature: Grouped editing, direct-query/nested/async details and cross-page projection features. Existing identifiers: Batches12/13/17/18 contracts.
- Source reference: Grouping, MasterDetail, Selection, Header.Bands. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Native read-only bounded projections and ordinary selection tests.
- Remaining work and acceptance criteria: Do not advertise editing/provider projections/header bulk actions as delivered.
- Required owner decision: New feature authorization required.
- Final disposition: **EXCLUDED**.

## REL-038 — Broader incremental operators, shared writers and expression deltas

- Classification / severity / responsible release stage: **DEFERRED FEATURE / Low / Later**.
- Affected feature: Broader incremental operators, shared writers and expression deltas. Existing identifiers: PERF-001 remainder; batch9/14.
- Source reference: Mutations, Summary.Expressions. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Current Count/Sum/Avg admission/fallback; formulas use verified full scans.
- Remaining work and acceptance criteria: Retain documented fallback; no optional redesign.
- Required owner decision: New feature authorization required.
- Final disposition: **EXCLUDED**.

## REL-039 — Core lifecycle, ownership, reentry and notification corrections

- Classification / severity / responsible release stage: **RESOLVED WITH EVIDENCE / High / 2**.
- Affected feature: Core lifecycle, ownership, reentry and notification corrections. Existing identifiers: P1-001..014; Phase1/1.1; batches1/10.
- Source reference: Controller, Export.Engine, FooterPanel, Paging.Controls, DBGrid. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Phase1 independent failures; RTL notification reconciliation; batch10 binding regression.
- Remaining work and acceptance criteria: Do not claim all original P1 labels reproduced: P1-013/014 symmetric deregistration is hardening, not demonstrated standard-VCL dangling broadcast; overall cleanup REL-002.
- Required owner decision: None; retain historical adjudication.
- Final disposition: **IMPLEMENTED; EVIDENCE AND NON-DEFECT QUALIFICATIONS RETAINED**.

## REL-040 — Requirement-by-requirement gate signoff and exact release packet

- Classification / severity / responsible release stage: **REQUIRED VERIFICATION / High / 5/6**.
- Affected feature: Requirement-by-requirement gate signoff and exact release packet. Existing identifiers: Tracker final release audit.
- Source reference: This ledger, release report and approved candidate artifacts. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Stage 1 inventory only; no publication clearance.
- Remaining work and acceptance criteria: Disposition every open gate; identify exact commit/tag/assets/checksums and obtain approval.
- Required owner decision: Explicit publication approval after completed packet.
- Final disposition: **OPEN; Stage 1 authorizes no later stage**.

## REL-041 — Generic TDataSet/BDE/ADO/third-party support wording exceeds feature-specific proof

- Classification / severity / responsible release stage: **REQUIRED VERIFICATION / High / 2/4**.
- Affected feature: Generic TDataSet/BDE/ADO/third-party support wording exceeds feature-specific proof. Existing identifiers: README requirements versus native/provider contracts.
- Source reference: README, CONTRIBUTING, provider interfaces. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: CDS/TFDMemTable and bounded FireDAC/Firebird/SQLite evidence; no universal family certification.
- Remaining work and acceptance criteria: Publish per-operation support matrix; test advertised families or narrow wording.
- Required owner decision: Approve admitted sources/backends without universal claims.
- Final disposition: **OPEN**.

## REL-042 — Publication script side effects and candidate/tag/branch correspondence

- Classification / severity / responsible release stage: **REQUIRED VERIFICATION / High / 4/6**.
- Affected feature: Publication script side effects and candidate/tag/branch correspondence. Existing identifiers: Static release-github.ps1 review.
- Source reference: installer/release-github.ps1. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Script can tag/push/create/upload even with Draft; target branch can differ from tagged HEAD.
- Remaining work and acceptance criteria: Before authorized use require exact verified commit agreement and explicit remote-action approval; SkipTagPush does not make API release creation harmless.
- Required owner decision: Authorize actual remote publication only with exact packet.
- Final disposition: **OPEN; SCRIPT NOT INVOKED**.

## REL-043 — New DFM properties are not a guarantee that old versions can read new forms

- Classification / severity / responsible release stage: **ACCEPTED LIMITATION / Medium / 2**.
- Affected feature: New DFM properties are not a guarantee that old versions can read new forms. Existing identifiers: API/DFM/layout contract.
- Source reference: ColumnInfo, Layout, DBGrid. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Old-to-new fixtures exist; actual IDE and downgrade not certified.
- Remaining work and acceptance criteria: Document forward migration and backup; do not promise universal downgrade or binary compatibility.
- Required owner decision: Choose migration only if actual incompatible public contract is found.
- Final disposition: **FORWARD SOURCE/PERSISTENCE REVIEW REMAINS REL-003**.

## REL-044 — Full scopes and projections have materialization/resource bounds

- Classification / severity / responsible release stage: **ACCEPTED LIMITATION / Medium / 3**.
- Affected feature: Full scopes and projections have materialization/resource bounds. Existing identifiers: Batch8/9/12/17/19 contracts.
- Source reference: Provider, Grouping, MasterDetail, Print.PDF. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Scopes materialize; row/text/page caps; no constant-memory million-row proof.
- Remaining work and acceptance criteria: Measure costs/limits under REL-006; safe rejection never becomes silent truncation.
- Required owner decision: Accept documented practical limits after real-application verification.
- Final disposition: **BOUNDED BEHAVIOR, NOT SCALE CERTIFICATION**.

## REL-045 — Non-PDF numeric export precision claim needs independent verification

- Classification / severity / responsible release stage: **BLOCKER / Critical / 2**.
- Affected feature: Non-PDF numeric export precision claim needs independent verification. Existing identifiers: Stage 1 source finding EXP-NUM-01; financial contract.
- Source reference: source/Vittix.DBGrid.Export.Engine.pas:FormatFieldValue,FormatNumberInvariant,JSONValueForField. Source-unit shorthand resolves under `source/Vittix.DBGrid.*.pas`.
- Existing evidence: Static inspection confirms Currency/BCD/FMTBCD machine-format values pass through AsFloat/Double and15-digit formatting; header advertises full precision. No new reproduction was run in Stage 1.
- Remaining work and acceptance criteria: Independently test native values above2^53 and high-scale BCD across CSV/TSV/XML/JSON/XLSX, text/display paths and clipboard; correct verified loss/claims with approved compatibility handling.
- Required owner decision: Approve any externally observable correction/migration after concrete Stage 2 evidence; do not defer an in-scope wrong result.
- Final disposition: **OPEN SOURCE-LEVEL PRECISION RISK; raster-PDF exact-cell tests do not resolve other formats**.
