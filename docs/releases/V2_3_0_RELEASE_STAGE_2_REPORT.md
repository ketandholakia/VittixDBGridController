# VittixDBGridController v2.3.0 release preparation — Stage 2

2026-12-02. **CONDITIONAL PASS for owner review. Financial production NO-GO.**
The confirmed export and pending-edit defects are corrected and verified.
Owner acceptance of the proposed support boundary and measured formatting cost
remains outstanding. Stage 3 has not started. No push, tag, release publication,
packaging or VittixReport work was performed.

## 1. Starting and final source provenance

Owner-approved starting SHA: `26361fa66dad952c4862934a4677b6ed6f85fb5a`.
The initial branch/tree,140 prior matrix input hashes and1126 retained artifact
hashes were verified before implementation. Focused local commits:

| Purpose | Commit |
| --- | --- |
| Independent precision and pending-edit reproduction | `be75963c537ed18e5245c5b54905b9350233f16d` |
| Native numeric serialization, approved XLSX policy, lifecycle correction and regressions | `2f09e9e45a696c8ea80c9cf0c45e4f0e8ff8b45c` |
| Retained verification/compatibility/performance evidence | `d8c7b087ea5a7d8243339ad1e2d5483e875b2679` |
| Direct provider edit preservation and teardown follow-up | `954138c4aa202bf9078f261202afccf0692f8f17` |
| Final provider checkpoint, repeated native/Calc/consumer verification | `c7304707b7235ff10a163f47852f7838bf8b6748` |

This report and ledger form the final documentation commit. Its actual SHA is
reported in the completion response and the local completion record rather than
attempting to embed a commit's own hash in its contents. The final production
checkpoint is `954138c`; later commits contain evidence/documentation.

## 2. Branch and tree

Branch: `codex/release-2.3`. Final tree cleanliness is checked after the closure
commit. All new generated executables, DCUs, packages, PDFs, XLSX, images and
temporary databases are excluded from commits. Text evidence is retained under
[stage2](evidence/stage2/artifact-manifest.json) with raw-byte attributes. The
[final checkpoint manifest](evidence/stage2/final2/artifact-manifest.json) adds
the provider follow-up and repeated checks against the final source. Native
binary outputs remain in the unique local directory recorded in
[final provenance](evidence/stage2/final2/provenance.json).
Only isolated synthetic databases and copied settings/forms were used.

## 3. Original four blockers

| ID | Stage2 disposition | Remaining owner/stage gate |
| --- | --- | --- |
| REL-001 | **BLOCKER**: bounded supported-source/backend evidence assembled; financial clearance not granted. | Owner accept the proposed operation/source/backend contract; financial NO-GO remains until an explicit readiness decision and later gates. |
| REL-010 | **BLOCKER**, unchanged Stage4 responsibility. | Version/support declarations and approved compiler/payload targets must be reconciled. |
| REL-017 | **BLOCKER**, unchanged Stage5 responsibility. | Portable original media/binary evidence archive still required. This text-only evidence packet does not close it. |
| REL-045 / EXP-NUM-01 | **RESOLVED WITH EVIDENCE** at `2f09e9e`. | XLSX cell-type policy explicitly approved. Actual Excel execution unavailable; Calc round-trip is identified separately. |

## 4. All verification items

The [45-row execution table](V2_3_0_STAGE_2_EXECUTION_TABLE.md) and
[machine ledger](stage2/execution-table.json) retain every original ID, source
reference, Stage1 classification, reproduction procedure, correction commit,
compatibility impact, regression, exit criterion, limitation and owner decision.
The [authoritative ledger](V2_3_0_RELEASE_BLOCKER_LEDGER.md) points to these current
dispositions while preserving historical entries.

REL-002/003 have bounded Stage2 closures. REL-004/013/014/041 retain owner or
later-stage requirements despite current execution evidence. Historical bounded
closures REL-018..030/039 are reconciled without reopening closed arithmetic
investigations absent regression. Existing accepted limitations and deferred
features retain their original boundaries. Later-stage IDs are not waived.

## 5. Independently reproduced precision failures

The native probe checked100 literal-defined source rows on each architecture
before export: native CDS/FD integer, Currency, BCD/FMTBCD, and actual Firebird
DECIMAL(38,8). It includes signed2^53 neighbors, both Int64 limits, scale4/6/8,
zero/null and38-digit Firebird literals. No expected exact value uses Double.
The Python oracle independently parses output tokens and workbook structure.

Examples: stored `9007199254740993` became `9.00719925474099E15` on a decimal
raw path; `1234567890.12345678` became `1234567890.12346`; a38-digit Firebird
value became `1.23456789012346E29`. Confirmed roots were decimal `AsFloat`
access and15-digit formatting. Source representation was verified first;
the initial CDS precision38 assignment failure is a source fixture boundary,
not an exporter failure. Partial clipboard-contention/fixture attempts remain
explicitly identified in the original provenance.

## 6. Expected versus actual, format by format

| Contract / format | Baseline mismatches Win32 / Win64 | Corrected Win32 / Win64 |
| --- | --- | --- |
| Raw CSV |32 /32 |0 /0 |
| Raw TSV |32 /32 |0 /0 |
| XML numeric text |32 /32 |0 /0 |
| JSON numeric tokens |32 /32 |0 /0 |
| XLSX stored value |32 /32 |0 /0 |
| Clipboard TSV |32 /32 |0 /0 |
| Explicit display HTML |14 /20 |0 /0 |
| Explicit display text |14 /20 |0 /0 |
| Locale CSV with explicit display mask |14 /20 |0 /0 |
| Single-cell copy |3 /3 |0 /0 |
| Total,909 comparisons per architecture |237 /255 |0 /0 |

Every case's literal, verified native representation, expected contract value,
actual token and equality is retained in the before/after comparison JSON/CSV:
[before x86](evidence/stage2/precision-gate/before/x86/comparison.json),
[before x64](evidence/stage2/precision-gate/before/x64/comparison.json),
[after x86](evidence/stage2/final2/precision/x86/comparison.json),
[after x64](evidence/stage2/final2/precision/x64/comparison.json).
The display oracle applies the explicit0.00 mask instead of incorrectly
requiring raw digits from an intentionally rounded output. Formula neutralization,
field order, encoding, nulls and existing format fixtures remain covered.

## 7. XLSX decision and application retention

Owner decision: **“Use text cells for high-precision values; keep ordinary values
numeric.”** This gate was completed before implementation. Native numeric
tokens exceeding15 significant digits become inline text; ordinary numeric,
date/time, boolean/null types and relevant styles retain their contracts.
Classification uses decimal characters, without a floating-point round trip.
48 high-precision cells per architecture are represented as text. Text cells
lose ordinary numeric formula behavior; importing/converting them to numbers
may round. Explicit locale-format output remains text.

The policy uses Excel's documented15-digit boundary:
[Microsoft specifications](https://support.microsoft.com/en-us/excel/excel-specifications-and-limits),
[precision explanation](https://learn.microsoft.com/en-us/troubleshoot/microsoft-365-apps/excel/floating-point-arithmetic-inaccurate-result).
Excel was not registered. Actual LibreOffice Calc26.8.3.1 open/save round-trips
used separate isolated profiles and18 workbooks before and18 after correction.
Before:88 source-value mismatches, including numeric Int64 XML that was initially
exact. After: **0 mismatches**. Original/resaved cell types, values, styles and
shared strings are retained:
[before](evidence/stage2/precision-gate/roundtrip/comparison.json),
[after](evidence/stage2/final2/roundtrip/comparison.json).
Calc execution is not presented as actual Excel verification.

## 8. Financial findings and corrections

FIN-001..021 remain individually reconciled in the
[evidence matrix](V2_3_0_EVIDENCE_MATRIX.md) and original B9 ledger. Current
candidate suites rerun retained native checked integral/Currency accumulation,
BCD validation, exact SUM/AVG and independently maintained MIN/MAX, count/null
metadata, empty/all-null, overflow, atomic failure publication, footer formatting,
exact local/server operands, selections and scopes. No new supported-scope
arithmetic wrong result was established. No arithmetic default was changed.
The new financial correction is the independently reproduced retained-value
export defect REL-045. Detailed methods/source admission are in the
[correctness audit](V2_3_0_STAGE_2_CORRECTNESS_AUDIT.md).

## 9. Incremental aggregation

The existing deterministic/typed/100K mutation and error/fallback fixtures pass.
20 new fixed-seed cases each execute240 committed/cancelled mutations and compare
against an independent Int64 full scan after every step. SUM, COUNT, extrema and
rational half-even exact AVG are calculated without the production aggregation
engine as oracle. CDS/FD x legacy/exact x five operations are covered. Initial
SUM/COUNT/AVG incremental admission is asserted; MIN/MAX retain full fallback.
Existing tests separately exercise filters, selection, source replacement,
close/reopen/refresh, mode/config/scope, provider/observer failure and overflow.
No new operator/source admission is introduced. See seed and scope in the audit.

## 10. Backend and source admission

The proposed operation/source/backend table in the audit separates retained
native serialization from exact arithmetic source trust. Actual native CDS/FD,
FireDAC SQLite and Firebird/provider fixtures run in the canonical matrix.
All23 Firebird availability checks per configuration report actual execution,
zero unavailable returns. Extra native probes query server version5.0.4 and
verify DECIMAL(38,8) before export. Unknown/custom/derived/floating-backed exact
sources are rejected within existing contracts; optional provider capabilities
are checked and exact server failures do not silently switch to a client scan.
SQLite affinity/REAL and unrestricted SQL expressions are not declared exact.

## 11. Bookmark, editing and lifecycle findings

52 of58 shared cases fail on both architectures before correction; unchanged
assertions pass afterward. BeforePost/state traces prove that default export,
filter/sort calls, selection totals/copy and filter teardown could post edits.
Current guards preserve pending edit/insert buffers. The exporter refreshes its
binding before copying replacement-source selections. Filter teardown installs
a dataset-owned non-nil callback proxy and restores the earlier native view
after explicit application Post/Cancel/Close.20 additional cases verify both
native datasets, callback identity, repeat reuse and close behavior.

The scan audit covers aggregation, scopes/export/PDF, selection, grouping,
subtotals, expressions, master-detail, search, filtering/sorting and paging.
Existing restoration/callback/reentry/cancellation/source teardown fixtures pass.
No process heap/handle stress clearance is inferred from zero DUnitX leaked tests.

A final provider audit independently reproduced twelve further edit/insert
failures on both targets. Direct SQL-changing operations discarded the pending
query editor; grid teardown made the query inactive. At `954138c`, public SQL
changes and the requery boundary reject pending edits. Provider destruction
retains the pending query buffer and current SQL/view, including existing wrapper
SQL. Browse-state teardown still restores original SQL. Applications requiring
that restoration must finish the edit before releasing the provider, or restore
application SQL explicitly after finishing the retained editor. All108 provider
fixture cases pass after correction. The new helper is private; signatures and
provider GUIDs are unchanged. See the upgrade draft for this observable behavior.

## 12. API, DFM and persistence

Actual v2.2.0 demo form source compiled with current components on both targets.
Its unmodified copied67-component DFM loaded and rewrote successfully. Demo
OnCreate was deliberately not invoked by the automated streaming harness; it
therefore performs no demo database/UI/persistence setup. This is not interactive
consumer or IDE evidence. Original files, harness, rewritten DFM and build/run
logs are retained under [compatibility](evidence/stage2/compatibility).
Existing legacy/default/round-trip, corrupt and failure-recovery persistence
fixtures pass. Stage1 API/enum/default comparison is retained; Stage2 changes
add private/implementation helpers, including the provider guard, not public
signatures or schema migrations.
Provider GUIDs/old ordinals/defaults remain; layout2/filter-set1 remain.
Changed class/record layout since v2.2.0 requires rebuilding dependents.

## 13. Recommended version

Keep **v2.3.0 proposed**, pending owner acceptance and later gates. No confirmed
public source-signature removal or required persistence migration establishes
a need for v3.0.0. Changed XLSX cell types and explicit pending-edit rejection
are observable and documented. No version metadata/tag was changed automatically.

## 14. Support environment

| Item | Actual Stage2 evidence / proposal |
| --- | --- |
| Delphi / IDE | Compiler36.0 / Studio23.0; local bds/dcc file29.0.55362.2017. Particular marketing12.x update not inferred. |
| Win32 / Win64 | Debug and Release native tests and runtime/FD/design package builds pass. |
| FireDAC | Installed toolchain FireDAC units/packages compiled and exercised through native/SQLite/Firebird fixtures. |
| Firebird | Actual server5.0.4; matching x86/x64 client5.0.4.1812 with bitness and hashes recorded. |
| Design-time | Package compilation only; actual IDE registration/edit/inheritance remains Stage3/4. |
| Delphi10.3 | Unverified/experimental proposal; no compiler/IDE execution claimed. Owner must accept this boundary or require testing. |
| Excel / Calc | Excel unavailable; actual Calc26.8.3.1 round-trip evidence retained. |

Owner acceptance of the final support statement remains required. Existing
README/installer metadata discrepancies are still REL-010/041, Stage4 work.

## 15. Performance impact

Matched Release runs use10K rows x20 columns, CDS and FD on both targets, one
warmup and five samples per normal case; atomic-file export uses the harness's
existing two samples.48 paired rows include44 measured cases and four explicit
unmeasured clipboard rows. All before/after medians, actual sample counts,
scope/params, counters, bytes and correctness are in
[comparison.csv](evidence/stage2/performance/comparison.csv).

| Case | Observed median ratio after/before |
| --- | --- |
| Raw XML |1.06–1.11x |
| JSON |1.10–1.13x |
| XLSX |1.11–1.20x |
| Explicit display text |2.21–2.61x |
| HTML |1.84–1.89x |
| All measured rows |1.04–2.61x |

Example: Win32 FD text106594µs→278289µs; Win32 CDS XLSX490395µs→544685µs.
Precise formatting has a material cost. No speedup is claimed. Before-harness
“OK” verifies benchmark mechanics, not the decimal precision defect independently
proven above. The corrected independent precision oracle passes. Stream cases
retain60000 row writes over warmup+five samples; no SQL provider query is involved.
Selection uses100 selected bookmarks. Other paths retain their existing test
counter assertions, but no new matched timings are invented for unchanged
aggregation/incremental/provider algorithms. No peak-memory claim is made; the
harness environment includes starting working set only. Full scale/memory and
display-cost acceptance remain REL-006, Stage3. No unrelated optimization added.

The provider follow-up has a separate matched Release comparison: an isolated
`git archive 2f09e9e` source/harness rebuild versus final `954138c`, SQLite10K,
both targets. Twenty paired cases retain the harness's three/five sample counts;
nonzero medians range0.95–1.04x after/before, with unchanged query counters.
These small variations are not claimed as an improvement. The warmed Clear
median is zero because subsequent calls are no-ops, not because a database
round-trip has zero latency. Aggregate timing's existing “OK” checks array length;
the canonical provider fixtures independently verify numeric correctness.
[Paired medians/counters](evidence/stage2/final2/performance-provider/comparison.csv)
and [snapshot provenance](evidence/stage2/final2/provenance.json) distinguish
compiled input hashes from the benchmark's runtime Git-HEAD metadata. Export
performance above is26361→2f09e9e;only Provider.FireDAC changed afterward, leaving
the measured export formatting hot paths byte-identical. No invented final
formatting timing or peak-memory measurement is asserted.

## 16. Final regression and build matrix

Fresh baseline:1445 discovered /1443 passed /2 inherited ignores per config.
Final:110 new cases, with the baseline still applicable to retained cases.

| Configuration | Discovered | Executed / passed | Ignored | Environment skipped | Failed / errors / reported leaks | Actual Firebird |
| --- | --- | --- | --- | --- | --- | --- |
| Win32 Debug |1555 |1553 /1553 |2 |0 |0 /0 /0 |23 |
| Win32 Release |1555 |1553 /1553 |2 |0 |0 /0 /0 |23 |
| Win64 Debug |1555 |1553 /1553 |2 |0 |0 /0 /0 |23 |
| Win64 Release |1555 |1553 /1553 |2 |0 |0 /0 /0 |23 |

The canonical isolated script copy changes only repo/log routing.20 canonical
builds pass: four tests,12 runtime/FD/design packages, two benchmarks and two
arithmetic probes. Four extra feature-demo builds, two native precision probes
and two old-consumer probes pass.148 matrix input hashes were unchanged during
the final run and rechecked afterward. Tracked generated resources were restored
byte-for-byte. Four corrected native PDF samples pass strict parsing and contain
raster page images, with existing financial display formatting; no searchable,
tagged, vector or hierarchy contract was introduced.

Final [manifest](evidence/stage2/final2/matrix/manifest.json),
[test counts](evidence/stage2/final2/test-counts.json) and
[build/probe provenance](evidence/stage2/final2/provenance.json).
Earlier matrix attempts found a scoped exception-contract regression and a stale
XLSX numeric-cell expectation. The former was corrected; the latter now preserves
all digits under the explicitly approved cell type. Those failures remain in the
local run directory and are not reported as passes. Two inherited ignored cases
remain ignored, not silently corrected or counted as executed.

## 17. Remaining release blockers

REL-001 support-scope/readiness approval; REL-010 metadata/support declarations;
REL-017 portable media archive. REL-004/041 support decisions and Stage3/4 work,
REL-005..009/015 stress/scale/UI/IDE/consumer/ignored-test gates, Stage4 install/CI
and Stage5 final candidate/signoff requirements remain. The detailed45-row table
retains original severity, responsible stage and acceptance criteria.

## 18. Financial readiness recommendation

Keep **NO-GO for financial production**. Recommend accepting the bounded technical
Stage2 corrections and reviewing the explicit native/Firebird/SQLite/provider
support proposal. Owner may accept that boundary for continued preparation or
require additional source/toolchain verification before accepting it. Neither
choice grants production clearance or waives stress/scale/final-candidate gates.
There is no known unaddressed reproduced supported-scope silent wrong-result or
pending-edit post in the inspected/tested candidate; this is a bounded evidence
statement, not a universal correctness or financial certification.

## 19. Exact proposed Stage3 work — not started

1. REL-005: captured shutdown heap reports and repeated source/grid/filter/export/
   projection lifecycle cycles; handle/working-set trends, failures and cancellation.
2. REL-006: matched10K/100K/1M Release scenarios for export, aggregation,
   incremental, filtering, selection and provider operations; correct results,
   scans/queries, peak/retained memory and materialization limits. Investigate
   and adjudicate the measured precise display text/HTML regressions.
3. REL-007: native/light/dark100/125/150/200% DPI, fonts/input/monitor transitions
   and feature interactions with retained visual evidence.
4. REL-008: actual IDE installation/registration, property editing, inherited
   forms, save/reopen and package teardown on the agreed supported toolchain.
5. REL-009: interactive feature demo and an owner-selected representative
   application, using copied/isolated settings and synthetic databases.
6. REL-015: reproduce and disposition the two inherited ignored cases; do not
   count them as passes or remove them without independent correction evidence.
7. REL-004 shared gate: verify any additional compiler/IDE/platform the owner
   elects to advertise, or retain explicit unverified support. Carry findings
   back to the same ledger; leave packaging/installer/publication for later stages.

## 20. Required owner decisions and stop

The XLSX precision policy is already approved and implemented. Remaining owner
decisions: accept/narrow the proposed financial source/backend boundary; choose
actual compiler/IDE support including10.3; accept or require further investigation
of precise display export cost; select the representative consumer; authorize
the concrete Stage3 task list when ready. Final financial readiness, version and
publication remain separate later decisions.

The [upgrade draft](V2_3_0_UPGRADE_DRAFT.md) describes dependent rebuilds, numerical
failure handling, editing behavior, export cell types, source limits and settings.
**Stop after Stage2. No automatic Stage3, push, tag or publication. VittixReport
remains ON HOLD.**
