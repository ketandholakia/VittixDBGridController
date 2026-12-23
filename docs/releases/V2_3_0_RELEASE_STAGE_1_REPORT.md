# v2.3.0 release preparation — Stage 1 report

2026-12-02, Asia/Calcutta. **PASS — Stage 1 preservation and inventory only.**
Financial production remains **NO-GO**. Stage 2 has not begun. VittixReport is
on hold. No release date, push, release tag or publication is authorized.

## 1. Git identity, commits and final state

| Checkpoint | Actual identity |
| --- | --- |
| Original branch | main |
| Verified starting full SHA | 7b50c5ce2ee3ab91c6cf76c6e027d86c47732171 |
| Latest local release tag | v2.2.0; no remote release state was inferred |
| Release-preparation branch | codex/release-2.3; newly created locally at the starting HEAD |
| Preserved batches 16–19 | aa8eec8998362d4f16aead042debbc1d081d1a0d |
| Scope/ledger/compatibility/evidence documentation checkpoint | 357678d6cdabea91c6f4930d2c8fb7fc365d9551 |
| Final implementation SHA audited by Stage 1 | aa8eec8998362d4f16aead042debbc1d081d1a0d; subsequent commits are release documentation only |
| Stage 1 closure Git SHA | The commit adding this report; resolve its full SHA with `git log --diff-filter=A --format=%H -- docs/releases/V2_3_0_RELEASE_STAGE_1_REPORT.md`. The exact final HEAD is also recorded in the completion response and local completion record. A report cannot embed its own commit hash. |
| Final working tree | Clean after the closure commit; ignored builds/tooling/media remain preserved. No unrelated tracked user changes were identified. |

The final completion record is written after committing this report under the
initial snapshot directory named in [initial-diffs.json](stage1/initial-diffs.json).
It records final HEAD, status, unchanged tags, preserved initial bytes and evidence
hash checks without creating another self-referential documentation commit.

## 2. Preservation and batch boundaries

Before modifications, the complete staged/unstaged state, local tags/branches,
58 commits since v2.2.0, tracked release diff, ignored outputs and all 239 changed/
untracked file bytes were saved. Nothing was initially staged. The original raw
snapshot remains under ignored build/release-stage1-2026-12-02T13-22-18-913Z.
The initial listing records 3744 ignored paths, including local tooling, compiled
outputs, installer payloads and visual captures; those were not removed or stashed.

Batch boundaries were checked against the actual reports, source, interface
changes, package/test references, demo integration, tests, contracts and manifests:

| Batch | Source/API and configuration | Coverage and evidence | Scope limits |
| --- | --- | --- | --- |
| 16 | Renderer/ColumnInfo/grid sizing; WordWrap=False, DataRowLines=1, wrapped-cell helper; persistence/project/demo changes. | 58 multiline cases; recorded 1268 passes +2 ignores in four configurations; native/DPI and DFM/layout cases. | Uniform ordinary rows, bounded paint text, native single-line editor; no variable-height grouped wrapping. |
| 17 | New MasterDetail unit/settings/view, OnLoadDetails, grid/controller/layout integration and package/demo references. | 69 cases; 1337 passes +2 ignores in four configurations; loader/key/error/input/lifetime evidence. | Native independent read-only CDS/FDMemTable, exact stored keys, bounded children; no direct-query/nested/async projections. |
| 18 | New Header.Bands unit/records/model; HeaderBandPath and ColumnBandsVisible; title/filter geometry, persistence and demo. | 59 band and 41 filter-row cases; 1397 passes +2 ignores per configuration; native colors/gestures/geometry. | Ordinary native headers, bounded levels, inert bands; no whole-band objects/projection bands. |
| 19 | New Print.PDF unit/model/options; ExportToPDF, existing PDF ordinal implemented; dialog and demo action. | 46 PDF cases and export fixture; current source-matched 1443 passes +2 ignores per configuration; strict PDF/native rendering evidence. | Raster/master-record printing, no searchable/tagged/vector/hierarchy output; oversized content rejects. |

These batches overlap heavily in grid sizing, layout persistence, project/package
membership and demo code. One coherent feature preservation commit records the
actual verified working tree instead of fabricating four historical intermediate
states. Release gate documentation is separate from implementation preservation.

193 staged historical evidence files were checked byte-identical against their
working files. Batch 19 received the same scoped -text/-whitespace attributes as
batches 16–18. Raw whitespace findings were in preserved before-source captures;
they were not repaired by rewriting the evidence. Scoped implementation checks
and the final staged whitespace check pass. New feature units/tests were checked
for temporary PDF-diff/debug hooks; none were found. No generated executable,
DLL, BPL, DCP, DCU, resource, PDF or PNG binary was committed. Existing tracked
generated resource bytes were preserved.

The existing Win32/Win64 directory ignore rules exclude 54 local retained
evidence/support files, including screenshots/PDFs and associated captures. They
remain in place with hashes in the artifact inventory. Their absence from a clean
Git archive is explicitly tracked as REL-017, not concealed by successful local
manifest checks. A later portable evidence archive is required.

## 3. Complete release scope and freeze

[Release scope](V2_3_0_RELEASE_SCOPE.md) and [release-items.json](stage1/release-items.json)
inventory 22 implemented groups across the full v2.2.0-to-preserved-source range:
core/ownership/lifecycle, sorting, exports, compiled/typed filtering, exact
aggregation, legacy financial safety, local/server predicates, provider AVG/counts,
operation scopes/full-source exports, incremental aggregation, controller
collaborators, typed colors, grouping/subtotals, checkbox selection, expressions,
filter row, multiline cells, master-detail, column bands, raster PDF and
benchmark/diagnostics/evidence tooling. Each group records commits, units, API,
published/default/persistence effects, tests, actual evidence, platforms, limits
and provisional inclusion. The exact preserved tag-to-source path list has 1239
entries in [release-files.json](stage1/release-files.json).

After Stage 1, the recommended freeze admits only approved release blockers,
compatibility corrections, verification, documentation and packaging. Optional
features/redesigns remain excluded. This recommendation does not authorize the
next implementation stage.

## 4. Authoritative ledger and financial reconciliation

The [release blocker ledger](V2_3_0_RELEASE_BLOCKER_LEDGER.md) is authoritative:

| Classification | Entries |
| --- | ---: |
| BLOCKER | 4 |
| REQUIRED VERIFICATION | 17 |
| RESOLVED WITH EVIDENCE | 13 |
| ACCEPTED LIMITATION | 6 |
| DEFERRED FEATURE | 5 |

The four blockers are REL-001 financial supported-scope clearance, REL-010 version/
support discrepancies, REL-017 portable evidence and REL-045 numeric export
precision. Blockers by severity: **2 Critical, 2 High**. Across all 21 open gating
items: **2 Critical, 16 High, 3 Medium**. Every one of the 17 open tracker items
maps to stable release identifiers in [tracker-dispositions.json](stage1/tracker-dispositions.json).
Existing FIN-001–021, PERF-001–008, P1 and review-batch identities are retained.

Later batches correct bounded native legacy overflow/decimal representation,
local/server identities, source admission, exact publication, provider AVG/counts,
rounding and operation/selection/incremental validity. The
[financial reconciliation table](V2_3_0_EVIDENCE_MATRIX.md) maps every FIN finding
to its later evidence and release ID. Historical statements that exact server
routing or scopes are unimplemented are not current facts. Conversely, a passing
native fixture does not establish every source/backend contract or lift NO-GO.

Static Stage 1 inspection identified **EXP-NUM-01 / REL-045**: non-PDF machine
Currency/BCD/FMTBCD formatting still routes through AsFloat/Double and 15-digit
formatting while the export header advertises full precision. This is a concrete
source-level conversion/claim risk; no new runtime reproduction is asserted.
Independent decimal export oracles and any correction belong to Stage 2. It is
not classified as a deferred feature or waived by exact PDF-cell tests.

## 5. Compatibility and provisional version

The [compatibility inventory](V2_3_0_COMPATIBILITY_INVENTORY.md) compares 31 changed
Pascal interfaces, including 15 new units. Complete base/current declarations,
events, records, properties/defaults and enum members are retained in the static
API register. No changed ordinal of a pre-existing enum member was found. New
conditional operators append; PDF retains ordinal 6. The existing provider GUID,
legacy request/result records and controller compatibility wrapper are retained.

Compiled-filter/layout records and class layouts change; **dependent packages and
applications must be rebuilt**. No binary compatibility claim is made. Existing
default modes remain, but safe rejection, publication/fallback and scope behavior
are observable corrections. Layout schema remains 2; saved filter schema remains
1, with new optional settings and default/legacy tests. Actual IDE inherited-form
and consumer migration evidence remains required.

No confirmed incompatible public source-signature removal was established by
the static review. Recommend **provisional v2.3.0 / v2.3.0-rc.1** after Stage 2
compatibility verification. If a concrete incompatible contract is confirmed,
present restore-compatibility, approved migration or v3.0.0 options to the owner.
Stage 1 does not decide a major-version migration automatically.

## 6. Supported environments and packaging discrepancies

Verified execution/build evidence is Delphi 12 compiler 36.0, Win32/Win64 Debug/
Release, with bounded native/FireDAC/SQLite/Firebird cases. Local IDE/compiler
executables report FileVersion 29.0.55362.2017; no specific 12.x marketing update
or installed-IDE integration is inferred from it. Both Firebird client DLLs report
5.0.4.1812, match the retained matrix hashes, and have the expected x86/x64 PE
machine types. The historical server audit reports Firebird 5.0.4.1812; it was
not newly queried in Stage 1. Delphi 10.3 remains unverified. No Delphi 12.2-specific
claim is approved. Broad BDE/ADO/third-party feature support remains unproven.

R/FD/D packages and demos compile on the recorded matrix; this does not prove IDE
registration, actual application use, installed payload behavior or upgrades.
Six local Delphi12 Win32 BPL/DCP payload files exist, but their candidate source
provenance/installation is not established by their presence.

Version discrepancies remain unchanged: build-installer defaults 2.1.0, ISS
2.2.0, both R/FD/D project/resource sets 1.1.0.0, feature demo 1.0.4.0, benchmark
environment source 2.2.0, and mixed support/workflow wording in public docs.
Tracked resources and project/version data were read only. A single authoritative
version input is proposed for Stage 4; metadata was not finalized in Stage 1.

Publication script side effects were inspected statically: remote tag checks,
local tag creation, branch/tag pushes, release creation and binary upload. Draft
is not a dry run; SkipTagPush does not neutralize release/API tag creation.
installer/release-github.ps1 was not invoked. No remote calls, push, tag,
publication or production database access occurred.

## 7. Evidence retained and applicability

[Evidence matrix](V2_3_0_EVIDENCE_MATRIX.md) and its 1126-artifact register record
paths, hashes, dates/date basis, source/configuration references, recorded results
and current applicability, including historical failures and unknown provenance.
98 benchmark records include their embedded environment/source/date/correctness
metadata. All 30 audit Markdown documents were indexed; historical results and
benchmark captures were not overwritten.

Of 20 standardized retained source manifests, only batch 19 matches all current
recorded inputs. Its historical sourceCommit is 7b50c5c, because features were
uncommitted at execution; 140 raw input hashes reconcile that execution to the
preserved source at aa8eec8 without falsifying the original manifest. All 47 demo
input hashes also match. Client hashes/bitness and tracked resource bytes match.

Current retained results are 1445 discovered / 1443 passed / 2 existing ignores
per configuration, 23 actual Firebird cases each, 20 matrix and 4 demo rebuilds.
Native PDF strict parsing/rendering and incremental/oracle cases are retained.
Benchmark/probe compilation is not a new benchmark/probe execution. DUnitX zero
leaked tests is not process-heap certification. Broad DPI/style, exact IDE updates,
Rio, consumer use, installed payloads, clean install/upgrade/uninstall and final
frozen-candidate gates remain unverified.

No unnecessary full suite or benchmark rerun was performed in Stage 1. Source
hash identity establishes preservation integrity here; it is not final release
certification. [stage1-integrity.json](stage1/stage1-integrity.json) records the
checks actually performed.

## 8. Exact proposed Stage 2 task list — not started

| Task | Release IDs | Work / required output |
| --- | --- | --- |
| S2-01 | REL-001/018–029/041 | Approve and audit operation × native field × accessor × dataset/provider × backend × platform financial support matrix; reconcile each FIN finding and unsupported rejection. |
| S2-02 | REL-001/013/018–025 | Validate independent signed overflow, decimal precision/scale, null/count, exact/approximate status, stale publication, errors and successful recovery across client, selection and provider routes. |
| S2-03 | REL-020/026/027/014 | Verify local/exact/default server accepted identities, casts/capacity, invalid filters, application refinements, no wrong-scope fallback and actual isolated Firebird behavior. |
| S2-04 | REL-045 | Reproduce native decimal export boundaries independently across CSV/TSV/XML/JSON/XLSX, text/display and clipboard; distinguish intentional display rounding from loss against the advertised machine contract. Propose concrete corrections/migration before changing observable semantics. |
| S2-05 | REL-029/030 | Audit current-page/filtered/entire/selected/server scopes and incremental tokens after commit/cancel/rebind/filter/index/error paths; retain full-scan mathematical/status oracles. |
| S2-06 | REL-002/013 | Trace every scan/bookmark/control cleanup and fault injection; document undefined callbacks versus admitted operations, and fill actual gaps. |
| S2-07 | REL-003/043 | Compile representative v2.2 consumer/subclass/provider code against candidate; exercise old DFM/layout/filter data and identify real source, persistence or behavioral migration risks. |
| S2-08 | REL-004/041 | Record actual toolchain/backend/library identities and proposed runtime/IDE/payload scope; separate actual execution from compile-only/source assessment. |
| S2-09 | REL-001/003/040 | Produce evidence-backed closure/proposal for each applicable financial/compatibility gate, retaining unresolved blockers and submitting any source/migration/version decisions to the owner. |

Later Stage 3–6 lifecycle/scale/UI/IDE, packaging, final matrix and publication
tasks remain in the ledger/plan; they are not silently pulled into Stage 2 or
authorized by completing this report.

## 9. Required owner decisions and deferred features

No further decision was needed to preserve and inventory the authorized Stage 1.
Before proceeding, the owner must explicitly authorize the proposed Stage 2.
Subsequent decisions are the supported financial/source/backend scope, actual
compiler/IDE/payload targets (including whether Rio must be verified), treatment
of any concrete compatibility migration, representative consumer application,
portable evidence storage, justified remaining test exceptions and the exact
release version/packet. Publication approval remains a final separate action.

VittixReport remains on hold. Vector/searchable/tagged/hierarchy PDF, row splitting,
grouped editing, wider projection/selection/incremental features and optional
provider/paging/auto-fit architecture optimizations are excluded, not implemented
by assumption and not used to waive correctness defects.

## 10. Stage 1 exit result

**PASS.** Local branch and preservation commit exist; complete scope, remaining
tracker dispositions, financial status, API/DFM risks, source-evidence mapping,
version/support/IDE/installer gaps and exclusions are documented. All five
required deliverables exist; the ledger is authoritative for future gates.
Working-tree cleanliness and final hashes are checked after this report is
committed and recorded in the completion response/record. Existing ignored
outputs remain intact. No release clearance is implied.

**STOP after Stage 1. No Stage 2, push, tag or publication has begun.**
