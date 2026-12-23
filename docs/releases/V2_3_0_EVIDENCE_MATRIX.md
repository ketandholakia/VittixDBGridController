# v2.3.0 evidence matrix — Stage 1

2026-12-02. **PASS for inventory/provenance; not final candidate certification.**
Preserved source: aa8eec8998362d4f16aead042debbc1d081d1a0d. No full test, benchmark, compiler,
installer or database verification was rerun in Stage 1 because source inputs did not change.

## Complete artifact register and applicability

[evidence-artifacts.json](stage1/evidence-artifacts.json) inventories **1126** files across
docs/audits/evidence and benchmarks/results, including 54 local ignored files. Every entry records
path, SHA-256, size, source/manifest reference when established, configuration, recorded result,
reported date/date basis, tracked status and applicability. An unknown source/configuration/date
is explicitly unknown; file modification time is not invented as a test date. XML totals are
recorded directly, including fail-before runs. Capture/media files are not falsely called executed tests.

[evidence-source-matches.json](stage1/evidence-source-matches.json) checks all 20 retained source
manifests against current file bytes. **Only batch19 matches every recorded input**. Earlier
manifests differ from the current tree and remain historical/correction provenance; their old
finalSourceManifestMatchesCurrent flags described their own checkpoints and were not rewritten.

Batch 19 reports historical sourceCommit7b50c5c because batches16–19 were uncommitted at execution.
Its 140 source/package/test hashes match the preserved candidate working files and link that real
execution to aa8eec8. This is a source-hash reconciliation, not a fabricated rerun at the new SHA.
Fresh checkout/EOL/toolchain changes and later relevant edits require renewed applicable validation.

## Review-batch execution checkpoints

Each row links its complete raw matrix, package/probe builds and source hashes.
Counts below are recorded per configuration, not summed as independent defect counts.

| Batch / report date | Reported source SHA | Four-config recorded passes / ignores | Matrix builds | Current input applicability |
| --- | --- | --- | ---: | --- |
| [1](../audits/REVIEW_COMPLETION_BATCH_1.md), 2026-12-01 | fe19d92038302ba33162167b298fb17c5bf5d1f3 | 717 / 2 | 20 | 27 inputs now differ; historical |
| [2](../audits/REVIEW_COMPLETION_BATCH_2.md), 2026-12-01 | fe19d92038302ba33162167b298fb17c5bf5d1f3 | 729 / 2 | 20 | 26 inputs now differ; historical |
| [3](../audits/REVIEW_COMPLETION_BATCH_3.md), 2026-12-01 | fe19d92038302ba33162167b298fb17c5bf5d1f3 | 737 / 2 | 20 | 25 inputs now differ; historical |
| [4](../audits/REVIEW_COMPLETION_BATCH_4.md), 2026-12-01 | fe19d92038302ba33162167b298fb17c5bf5d1f3 | 745 / 2 | 20 | 24 inputs now differ; historical |
| [5](../audits/REVIEW_COMPLETION_BATCH_5.md), 2026-12-01 | fe19d92038302ba33162167b298fb17c5bf5d1f3 | 752 / 2 | 20 | 22 inputs now differ; historical |
| [6](../audits/REVIEW_COMPLETION_BATCH_6.md), 2026-12-01 | fe19d92038302ba33162167b298fb17c5bf5d1f3 | 768 / 2 | 20 | 22 inputs now differ; historical |
| [7](../audits/REVIEW_COMPLETION_BATCH_7.md), 2026-12-01 | fe19d92038302ba33162167b298fb17c5bf5d1f3 | 779 / 2 | 20 | 21 inputs now differ; historical |
| [8](../audits/REVIEW_COMPLETION_BATCH_8.md), 2026-12-01 | fe19d92038302ba33162167b298fb17c5bf5d1f3 | 820 / 2 | 20 | 18 inputs now differ; historical |
| [9](../audits/REVIEW_COMPLETION_BATCH_9.md), 2026-12-02 | fe19d92038302ba33162167b298fb17c5bf5d1f3 | 906 / 2 | 20 | 17 inputs now differ; historical |
| [10](../audits/REVIEW_COMPLETION_BATCH_10.md), 2026-12-02 | fe19d92038302ba33162167b298fb17c5bf5d1f3 | 917 / 2 | 20 | 19 inputs now differ; historical |
| [11](../audits/REVIEW_COMPLETION_BATCH_11.md), 2026-12-02 | fe19d92038302ba33162167b298fb17c5bf5d1f3 | 988 / 2 | 20 | 20 inputs now differ; historical |
| [12](../audits/REVIEW_COMPLETION_BATCH_12.md), 2026-12-02 | fe19d92038302ba33162167b298fb17c5bf5d1f3 | 1051 / 2 | 20 | 19 inputs now differ; historical |
| [13](../audits/REVIEW_COMPLETION_BATCH_13.md), 2026-12-02 | fe19d92038302ba33162167b298fb17c5bf5d1f3 | 1093 / 2 | 20 | 19 inputs now differ; historical |
| [14](../audits/REVIEW_COMPLETION_BATCH_14.md), 2026-12-02 | fe19d92038302ba33162167b298fb17c5bf5d1f3 | 1170 / 2 | 20 | 16 inputs now differ; historical |
| [15](../audits/REVIEW_COMPLETION_BATCH_15.md), 2026-12-02 | fe19d92038302ba33162167b298fb17c5bf5d1f3 | 1210 / 2 | 20 | 17 inputs now differ; historical |
| [16](../audits/REVIEW_COMPLETION_BATCH_16.md), 2026-12-02 | 7b50c5ce2ee3ab91c6cf76c6e027d86c47732171 | 1268 / 2 | 20 | 15 inputs now differ; historical |
| [17](../audits/REVIEW_COMPLETION_BATCH_17.md), 2026-12-02 | 7b50c5ce2ee3ab91c6cf76c6e027d86c47732171 | 1337 / 2 | 20 | 15 inputs now differ; historical |
| [18](../audits/REVIEW_COMPLETION_BATCH_18.md), 2026-12-02 | 7b50c5ce2ee3ab91c6cf76c6e027d86c47732171 | 1397 / 2 | 20 | 9 inputs now differ; historical |
| [19](../audits/REVIEW_COMPLETION_BATCH_19.md), 2026-12-02 | 7b50c5ce2ee3ab91c6cf76c6e027d86c47732171 | 1443 / 2 | 20 | All 140 inputs match preserved source |

## Current source-matched E19 evidence

- Functional matrix: 1445 discovered /1443 passed /2 existing ignores, zero failures/errors,
  each of Win32 Debug, Win32 Release, Win64 Debug, Win64 Release.
- Actual Firebird:23 available /0 unavailable per configuration, retained availability records
  and client/executable hashes. Availability notices are separate from test-result counts.
- Twenty successful rebuilds:4 test executables,12 R/FD/D packages,2 benchmarks,2 arithmetic probes.
  Benchmark/probe **compilation is not a performance or arithmetic-probe execution measurement**.
- Four additional feature-demo rebuilds: Win32/Win64 Debug/Release,47 input hashes match current
  source/demo files; interactiveRuntimeExercised=false. These are not installed-application runs.
- PDFPrint46 cases and existing ExportEngine83 cases, plus prior feature/financial tests.
- Native PDF samples: Win32 and Win64 byte-identical pair;4 A4 portrait and6 Letter landscape
  pages per architecture. pypdf6.21.4 strict object/image checks, Poppler rendered all pages,
  Pillow13.0.0 helped inspect orientation/headers/wrapping/Unicode/footer/page numbering.
  Visual/validation files are local ignored artifacts, hash-inventoried; portable archive REL-017.

See [batch19](../audits/REVIEW_COMPLETION_BATCH_19.md) and
[verification.json](../audits/evidence/review-completion/batch19/verification.json).
Original source/report dates and logs were retained byte-for-byte; no new Stage 1 runtime pass is asserted.

## Evidence categories and remaining gaps

| Category | Existing execution/build evidence | Current-candidate consequence |
| --- | --- | --- |
| Core/ownership/notification | Phase1 and1.1 fail-before/reconciliation; batch1 and10 fault/binding cases. | Bounded corrections covered in E19; every scan/process cleanup not certified, REL-002/005. |
| B7/B8/B9/B9-A financial | Exact arithmetic/filter identities, native-backend probes,32 identical B9-A before/after cases and later batch1–8 corrections. | Historical NO-GO stays until source/backend/operation audit; old claims of absent implementation can be superseded only by later actual evidence. |
| Historical benchmarks | Phase2, CheckpointA/B, B7/B8/B9 pairs and batch5 benchmark results with source/harness provenance. | Do not project old timings/speedups to the candidate. Some original Win64 Firebird runs were unavailable; later runs do not retroactively execute them. |
| Incremental validity | Batch9:86 cases,30×120 mutation combinations and100K rows×500 successful mutations per native container, oracle comparisons. | Retain source restrictions; broad1M process memory/latency/stress open REL-005/006. |
| Native UI / DPI | Batch11–19 fixtures, pixel/gesture checks,96/120/144/192PPI programmatic geometry and shown-form captures. | Useful execution samples, not all themes/fonts/monitor transitions or installed IDE behavior, REL-007/008. |
| DFM/layout/filter streaming | Batch10 legacy byte snapshots and later assignment/default/round-trip tests. | Actual IDE inheritance/edit/save/reopen and real consumer compatibility unverified, REL-003/008/009. |
| Lifecycle/resource stress | Fault/reentry/teardown tests; DUnitX reported no leaked tests. | ReportMemoryLeaksOnShutdown plus captured process heap/handle/memory audit remains required; zero leaked tests is not heap proof. |
| Runtime/FD/design packages | E19 compilation in all four configurations. | Installed package registration/uninstall not proven. |
| Installer / upgrade | Scripts and local payload presence inventoried read-only. | No clean install, v2.2 upgrade, uninstall or candidate-payload provenance certification. |
| Consumer application | Demo compiles. | Representative actual application run remains unverified. |
| Delphi10.3 / exact12.x IDE update | Source branches/projects and compiler36.0 evidence. | Actual10.3 and installed-IDE update-specific support unverified; do not infer12.2. |
| Final frozen candidate | E19 input match after preservation. | Stage 5 must verify final approved fixes, metadata, payloads and installer; source matching alone is not release clearance. |

## Financial reconciliation (all historical FIN identifiers)

| FIN finding | Current reconciliation / release IDs |
| --- | --- |
| FIN-001/002 | Checked retained native client/selection/server paths corrected in batches1/2/6; REL-018. Full supported scope still REL-001. |
| FIN-003/004 | Lossy native decimal quantization/demotion corrected by checked representation/rejection; REL-019. |
| FIN-005 | Upstream floating-backed Currency retention is not repaired; declared source limit REL-022. |
| FIN-006/007 | Native local/default SQL relations corrected in batches4/5; strict exact capability in batch7; REL-020/026. |
| FIN-008/013 | Unsafe exact source admission closed by conservative rejection, not a trustworthy-custom-source invention; REL-021. |
| FIN-009 | Historical exact server rejection superseded within guarded optional capability; REL-026. |
| FIN-010/011 | Derived source and SQLite storage-affinity boundaries remain; REL-027/041. |
| FIN-012 | Display =/<> semantics intentional; REL-028. |
| FIN-014 | Normalized exact SUM/non-null COUNT AVG policy verified; raw native SQL AVG differs; REL-024. |
| FIN-015 | Later actual Win64 Firebird evidence exists;10.3/unrestricted type breadth remains unverified; REL-004/027. |
| FIN-016 | Guarded casts/domain preflight implemented and tested; not universal capacity parity; REL-026/027. |
| FIN-017 | Component Empty COUNT contract retained/normalized; REL-028. |
| FIN-018/020 | Exact invalidation/atomic publication/error propagation/dirty retry corrected; REL-023. |
| FIN-019 | Provider counts/AVG/widened integral mapping corrected; REL-024. |
| FIN-021 | Explicit decimal AVG scale/half-even correction verified; REL-025. |

Selection, filtered/entire/server scopes and incremental aggregate validity map to REL-029/030.
**None of these bounded closures lifts financial production NO-GO**. REL-045 separately records
non-PDF AsFloat/15-digit export precision risk found during static Stage 1 inspection; a concrete
independent reproduction and any correction are Stage 2 work, not an invented Stage 1 test result.

## Stage2 fresh candidate execution — 2026-12-02

The original Stage1 evidence/register and FIN-001..021 reconciliation above are
retained. Stage2 started at26361fa6;production corrections are2f09e9e and retained
evidence isd8c7b087. [Full report](V2_3_0_RELEASE_STAGE_2_REPORT.md),
[artifact hashes](evidence/stage2/artifact-manifest.json) and
[current45-row ledger](stage2/execution-table.json).

| Check | Actual Stage2 result |
| --- | --- |
| Before canonical |1445 discovered/1443 passed/2 ignores per config;23 actual Firebird/0 unavailable;20 builds. |
| Final canonical |1555 discovered/1553 executed/passed/2 ignores per config;0 failed/error/reported leaks;23 actual Firebird/0 unavailable;20 builds. |
| Input provenance |148 final matrix hashes unchanged during and after execution;tracked generated resources restored. |
| REL-045 native |100 verified rows/909 comparisons each architecture;before237/255 mismatches,after0/0. |
| Actual spreadsheet |18 Calc workbooks before/18 after;88→0 value mismatches. Excel unavailable. Approved text cell types/styles independently inspected. |
| REL-002/039 shared |58 cases;52 fail before both architectures;58 pass after.20 new deferred native filter lifecycle cases pass in final matrix. |
| REL-030 random |20 fixed-seed x240 mutation combinations;independent integer/rational full-scan oracle;all pass. Existing deterministic/typed/failure coverage retained. |
| REL-003 old consumer |Actual v2.2.0 form source compiles and original67-component DFM loads/rewrites on both architectures. Existing automated settings/schema tests pass. |
| Extra builds |Four feature-demo,two native precision,two old consumer probes. |
| Performance |48 matched rows;44 measured,four clipboard exclusions.1.04–2.61x median after/before;material display-format cost retained for REL-006. |
| PDF |Four corrected strict-parse raster samples;native displayed values use existing approved formatter. No vector/searchable/tagged/hierarchy claim. |

FIN-001/002,003/004,006/007,008/013,009,014,016,017,018/020,019,021 and
selection/scope/incremental bounded corrections retain their mapped regression
expectations in the final matrix;no new arithmetic defect was established.
FIN-005 floating-backed original digit loss and FIN-010/011/015 source/backend/
toolchain boundaries remain explicit. Raw retained-value export is not the same
contract as exact arithmetic admission. REL-045 is now a verified correction,
superseding the Stage1 source-risk-only description. Financial NO-GO remains;
owner support/readiness and Stage3+ gates are not closed by this matrix.

Stage2 provider follow-up (`954138c`): direct SQL-changing operations reject
pending query edits;provider destruction preserves the editor/current SQL view
(including wrapper SQL) instead of cancelling it. Browse-state original-SQL
restoration is retained. Twelve cases fail before on both targets and pass after;
the final matrix includes110 new cases. Applications should finish edits before
releasing a provider when original-SQL teardown restoration is required.
