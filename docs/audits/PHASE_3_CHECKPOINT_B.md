# Phase 3 — Checkpoint B verification and B7 design gate

## B7 implementation gate

The owner-approved local exact aggregation implementation is now present behind
the opt-in `vanExact` mode. Legacy mode remains default. Provider exact mapping
and full benchmark acceptance remain separate conditional items documented in
`PHASE_3_B7_EXACT_AGGREGATION_IMPLEMENTATION.md`.

Date: 2026-12-01. **CONDITIONAL PASS — authorized work verified with documented
limitations.** B1–B6 cover filter optimization, investigation and the test-only
prototype. Production financial aggregation implementation is **not complete or
authorized**. Stop at B7 for owner review; do not start Checkpoint C.

## 1. Repository, baseline and provenance

Started on main, clean at `6cdb18a6c27118f6877aa317dffb887cd3ad9ebc`.
Checkpoint A was explicitly accepted by the owner. Its entire diff, the README,
CHANGELOG/ROADMAP, Phase 1 audit/1.1 gate, actual committed
PHASE_2_PERFORMANCE_BASELINE.md, A audit, benchmark source/options/results, filter/
aggregation regression tests and FireDAC integration paths were reviewed.
Original Phase 2 and A result directories are unchanged.

Functional baseline was re-executed: **568 discovered / 566 reported passed /
2 ignored / 0 failed / 0 errored / 0 reported leaked**, Win32 Release.
Delphi 12 Athens compiler 36.0 (Studio 23.0), i7-8700, same Windows desktop,
Release/debugger detached for measured comparisons. Existing A builds/tests
provided the accepted four-configuration starting gate; final B builds are
re-executed below. No production database was accessed.

Implementation sequence: 0e4a579 (semantic design/harness correction), 418b2ea
(filter paths and tests), abed559/6421af4/9a0f3b3/cba92ca (probe investigation),
0fe0426 (persistent field binding), 3c85078 (used-field validation/inactive reset).
The completion message supplies the final documentation SHA. The measured filter
source is 3c85078. No push/tag/publish was performed.

The initial core benchmark ignored --dataset=fdmemtable and always built a
ClientDataSet. That defect was fixed before interpreting dataset coverage: both
reference/candidate use the corrected harness, report the actual runtime class,
and compare accepted record identities. Early interrupted/pilot results are local
work files, not the committed comparison pair.

The reference is a detached 6cdb18a checkout with the identical corrected benchmark
harness and counter-only filter instrumentation. Removing those added measurement
sites reproduces the original filter algorithm. It does not contain the optimized
dispatch or lifetime fixes. The old commit reader cannot resolve a worktree .git
file and records unknown: source/binary provenance is supplied in verification.json.
No unknown algorithm is substituted for the baseline.

## 2. Confirmed filter cost and semantic contract

Operands, folded needles and date/range operands were **already compiled once**.
There was no basis for claiming a newly invented operand-compilation optimization.
The expensive redundant work was unconditional DisplayText/AsString, UpperCase
and Trim before dispatch, even when the result was discarded by a numeric/date/
null branch. The old numeric getter uses AsFloat even for exact field types.

The full enum/operator/type/null/locale matrix and proposed/final eligibility are
in [FILTER_FAST_PATH_DESIGN.md](../design/FILTER_FAST_PATH_DESIGN.md).
Source references: CompileCondition, MatchCondition, PlainField, MatchCompiled,
ColumnsNeedRecompile, InternalAcceptRecord and TVittixFilterFieldWatch.Notification
in `source/Vittix.DBGrid.Filter.Engine.pas`.

Key compatibility details:

- Numeric '='/'<>' remain case-insensitive display-text comparisons. Temporal
  operands that parse successfully retain their pre-existing AsDateTime branch.
- Numeric relational/between predicates use their compiled numeric operands.
  Null/invalid operands fail; ranges are inclusive and are not reordered.
- IsEmpty excludes Null; IsNotEmpty includes Null, exactly as before. Date '<>'
  does not accept a missing date. These are two-valued component rules, not SQL
  three-valued predicates.
- Contains/DoesNotContain/StartsWith/EndsWith, global search, memo values and
  display-dependent conditions keep their display semantics and original ordering.
- Standard data fields with no OnGetText and no relevant DisplayFormat/EditFormat
  may bypass unused display work. Arbitrary subclasses, lookup/calculated/internal
  calculated fields, custom text and unsupported cases use fallback.
- Small/32-bit integers and approximate Float/Single/Extended, valid temporal
  comparisons and eligible null tests count as FilterTypedEvaluations. Integer
  input precision is retained; this does not promise arbitrary-precision operands.
- LargeInt/Currency/BCD/FMTBCD relational predicates can skip unused formatting
  but keep the identical legacy AsFloat arithmetic. They count as fallback plus
  FilterLegacyNumericElisions, **not** exact typed financial comparisons. Their
  known mathematical defects are explicitly characterized, not silently repaired.

No public record layout/property/operator/serialization change was made. The
public TVittixCompiledFilterCondition representation remains unchanged.

## 3. Cache lifetime and invalidation

The old guard attempted Field.DataSet through possibly freed field pointers.
A private component now watches cached TFields with FreeNotification and marks
invalidity before the next dereference. It does not own the dataset, replace any
application event, or intercept record mutations. A fresh watcher accompanies
cache rebuilds and is freed with the engine.

Validation is performed for the fields actually used by compiled predicates and
global search, rather than a redundant second pass over every unused field on
all records. TField.SetDataSet requires the old/new datasets to be inactive in
the installed RTL; retained but detached fields are checked before evaluation.
Field destruction is independently observed by the watcher.

| Change | Treatment |
| --- | --- |
| HasFilter/text/operator/operand/column field name/item identity | Snapshot comparison rebuilds field maps and compiled operands |
| Dataset replacement / controller reopen | Existing controller engine recreation |
| Standalone dynamic-field reopen/free/replacement | Free notification marks invalid before any pointer read |
| Persistent-field rename/detach across reopen | Compare actual dataset/name binding before use; rebuild and exit the old iteration |
| ResetFieldCache while inactive | Mark stale so the next open evaluation rebuilds, rather than treating an empty cache as pass-through |
| Relevant FormatSettings change | Managed-record snapshot comparison triggers recompilation; pointer-only false positives cause conservative rebuilds |
| DisplayFormat/EditFormat/OnGetText change | Check eligibility live, not as a stale cached flag |
| Filter-set/layout restoration | Existing setter/apply routes rebuild |
| Provider replacement/mode routing | Existing controller orchestration; no provider SQL shortcut/coalescing |
| Validation failure | Existing installation/rollback/cleanup remains; no unvalidated predicate installed |

Three added persistent-rename cases failed before 0fe0426 (column/group/global),
then passed after binding validation. A fourth focused case demonstrated an
inactive ResetFieldCache incorrectly accepting a row after reopen; it fails
before 3c85078 and passes after it. Rebuild exits before continuing over changed
array bounds. These are correctness fixes separate from display elision.

Raw nested group-array edits still require SetFilterGroups/ApplyFilter as in the
existing API. No arbitrary mutation tracker was introduced. Invalidated pointers
are never consulted before rebuilding; no per-row cache of business records exists.

## 4. Regression and differential evidence

Forty-one new reported cases: 24 field/container differential cases, eight focused
cases, five calculated/lookup/live-format/random cases, three persistent renames
and the inactive reset case. The frozen test-only evaluator is copied from
6cdb18a into `tests/src/Vittix.Tests.FilterReference.pas`; it is never linked into
a production package. Separate identical datasets compare actual accepted record
identities, not just counts.

Coverage includes signed integer bounds and negative values, >2^53 LargeInt
inputs, four-place Currency, eight-place FMTBCD, BCD, invalid operands, null/empty,
Boolean, date/time/date-time, Unicode strings, custom text, display format,
calculated/internal-calculated/lookup fields, AND/OR, application-owned
OnFilterRecord, direct metadata edits, field replacement/reopen and repeated
filtering. Existing saved-filter/layout/lifecycle/exception tests remain enabled.

Deterministic randomized integer predicates also compare both evaluators with an
independent integer oracle (16 needles x six comparisons x 128 records). Financial
boundary evidence uses assigned exact strings/scaled integers, not a flawed
AsCurrency readback or the lossy legacy evaluator as its only oracle. Those
legacy defects remain separately identified in the prototype output and design.

DD/MM/YYYY, MM/DD/YYYY, YYYY-MM-DD, comma/period decimal and supported grouping
cleanup are tested with settings restored in finally blocks. Production never
changes global locale. ISO parsing behavior is unchanged: an ISO needle can fail
under a different date format; adding an invariant parser is deferred rather than
reinterpreting an ambiguous existing input.

## 5. Performance and diagnostics

Separate reference/candidate JSONs, plus configuration-checked derived comparisons,
are in `benchmarks/results/checkpoint-b/`. Same seed12345, 40 columns, rows
1K/10K/50K/100K, both actual dataset types, Win32 Release, warmup2/samples5,
diagnostics on. At 100K, separate samples20/on runs provide p95 and samples5/off
runs check that the gains are not merely instrumentation artifacts. The p95 and
five-sample matrices are not pooled. All supported case identities match.

New diagnostics append without renumbering existing counters: condition compiles,
typed evaluations, fallback evaluations, legacy numeric formatting elisions,
display reads and filter full scans. Disabled remains the default; no per-record
allocation/timer was added. The reference has matching count sites only; it
reports no typed/elision operations. Compilation counts remain per application,
not per row. Repeated ApplyFilter still performs repeated full scans.

Five-sample scaling medians (Rate is a Currency field, despite the historical
numeric case name):

| Dataset / rows | Numeric before → after ms | AND before → after ms |
| --- | ---: | ---: |
| TClientDataSet / 1000 | 1.020 → 0.691 | 1.220 → 0.955 |
| TClientDataSet / 10000 | 9.776 → 7.408 | 13.900 → 10.125 |
| TClientDataSet / 50000 | 49.532 → 38.737 | 67.058 → 52.227 |
| TClientDataSet / 100000 | 100.164 → 77.307 | 135.257 → 102.186 |
| TFDMemTable / 1000 | 1.287 → 0.618 | 1.219 → 1.278 |
| TFDMemTable / 10000 | 8.591 → 6.314 | 14.274 → 10.551 |
| TFDMemTable / 50000 | 42.624 → 31.302 | 64.334 → 50.143 |
| TFDMemTable / 100000 | 86.371 → 65.453 | 128.844 → 101.871 |

The separate 100K / 20-sample run gives the following distribution. Positive
change means lower median duration; negative means a slower observed median.
All before min/max/p95 values remain in the raw JSON and comparison.json.

| Dataset / case | Before median ms | After median ms | Change | After min–max ms | After p95 ms |
| --- | ---: | ---: | ---: | ---: | ---: |
| TClientDataSet / integer | 83.584 | 76.282 | 8.74% | 74.325–83.908 | 82.153 |
| TClientDataSet / float | 96.925 | 79.098 | 18.39% | 74.768–98.553 | 93.525 |
| TClientDataSet / currency | 99.356 | 77.575 | 21.92% | 75.410–90.123 | 86.492 |
| TClientDataSet / largeint | 101.928 | 77.433 | 24.03% | 75.708–92.672 | 89.554 |
| TClientDataSet / numeric_single | 97.856 | 77.176 | 21.13% | 74.676–111.398 | 92.230 |
| TClientDataSet / date_range | 123.822 | 81.026 | 34.56% | 78.678–84.140 | 83.628 |
| TClientDataSet / string_equals | 84.938 | 86.625 | -1.99% | 84.517–94.787 | 90.687 |
| TClientDataSet / compound_and | 130.140 | 103.022 | 20.84% | 100.578–105.963 | 105.120 |
| TClientDataSet / compound_or | 74.584 | 78.163 | -4.8% | 75.775–91.108 | 88.446 |
| TClientDataSet / repeat_apply_5x | 428.315 | 453.968 | -5.99% | 442.229–499.419 | 488.721 |
| TFDMemTable / integer | 73.108 | 62.436 | 14.6% | 61.555–71.951 | 70.556 |
| TFDMemTable / float | 87.358 | 70.003 | 19.87% | 67.851–79.329 | 77.165 |
| TFDMemTable / currency | 88.978 | 65.194 | 26.73% | 63.035–74.622 | 70.967 |
| TFDMemTable / largeint | 90.362 | 69.326 | 23.28% | 67.938–71.806 | 70.648 |
| TFDMemTable / numeric_single | 86.192 | 64.580 | 25.07% | 63.109–70.609 | 66.605 |
| TFDMemTable / date_range | 115.122 | 61.204 | 46.84% | 58.415–72.573 | 71.863 |
| TFDMemTable / string_equals | 75.509 | 70.774 | 6.27% | 68.339–84.100 | 79.773 |
| TFDMemTable / compound_and | 134.343 | 101.643 | 24.34% | 99.559–130.966 | 104.284 |
| TFDMemTable / compound_or | 64.547 | 64.066 | 0.75% | 62.461–66.844 | 66.097 |
| TFDMemTable / repeat_apply_5x | 352.395 | 350.447 | 0.55% | 341.623–380.040 | 379.758 |

Numeric/Currency and AND gain roughly 21–27% in this run; Float gains 18–20%,
integer 9–15%, date 35–47%. The ClientDataSet numeric 77.176 ms misses the proposed
75 ms target; the two AND medians (103.022/101.643 ms) miss 100 ms slightly.
TFDMemTable numeric meets 75 ms. No target is promoted to a guaranteed limit.

String/OR/repeated-string results do not show a consistent optimization: the
ClientDataSet 20-sample run slows by 2.0%/4.8%/6.0%, while its five-sample string
and repeat runs improve 3.7%/5.9% and OR is unchanged. The new binding/locale
safety checks add work, and shared-desktop variance changes the sign between
runs. This bounded safety cost is disclosed; no repeated-string speedup is
claimed. Diagnostics-off numeric medians are 108.830→79.942 ms (CDS),
84.504→66.274 ms (FD); AND 133.741→103.054 and 126.703→101.550 ms.
String/repeat off runs range from 2.2% faster to 3.4% slower. Future profiling
should isolate callback dispatch, live safety validation and dataset scan cost.

For each 100K single predicate / 20-sample pair, 22 applications (including two
warmups) visit 2.2M rows and compile 22 conditions. Numeric Rate accepts 50,049
identities per scan, integer 50,001, Currency 87,648, LargeInt 99,001, Float 50,048
and date 244. Before display reads are 2.2M; eligible after reads are zero.
Integer/Float/date report 2.2M typed evaluations; Currency/Rate/LargeInt report
2.2M fallback evaluations plus legacy elisions. AND compiles 66 conditions,
accepts 17,182 identities per scan and retains its short-circuit behavior.
String paths still read display text. Multiple selectivities (about 1/10/50/90%)
and repeated full scans remain measured in the raw files.

The action timer excludes generation, independent correctness scans and harness
message pumping outside Measure. Callback work inside evaluation remains included.
Shared-desktop scheduling produces occasional spikes, so min/median/max/p95 and
multiple configurations are retained; an isolated favorable sample is not used as
an acceptance threshold. Ordinary tests contain no new timing assertions.

## 6. Memory and preservation of Checkpoint A

The separate memory pair is identical in observed resource deltas: lifecycle
10 cycles at 5K rows x 15 columns has WS/private/GDI/USER deltas 0/0/0/0;
10 repeated operations have +1 MB/0/0/0. The single 20K-row CSV capture samples
27 MB working set after export, deltas +9 MB WS/+10 MB private/+12 GDI/+2 USER.
These are process-wide snapshots, not a continuous peak or proof of no leak.
The harness memory_leak_check says NOT MEASURED. Its last cases retain inherited
iterations=0 metadata; count and notes state the actual work.

These preservation measurements were captured at the earlier 9a0f3b3 filter
revision, before final binding/reset control-flow refinements; the final source
has the same allocation/class state and unchanged aggregation/sort/export code.
They are not substituted for the final 3c85078 filter matrix. Final regression
builds and the export golden capture were repeated on the final source.

Identical sorting retains 1–2 microsecond representative medians and one index
build/seven skips for eight calls; five-repeat median is 7 microseconds, one build/
34 skips. Changing sort direction still builds as required. CSV export is
1.104132→1.102135 s, XML 2.585966→2.542952 s, JSON 2.028071→1.991435 s, XLSX
4.306781→3.672542 s. These are preservation observations, not new B optimizations.
TSV/text/HTML showed much larger desktop-run drift despite unchanged source;
those rates must not be attributed to B. Original A baselines remain unchanged.
Representative aggregation net SUM is 129.372→126.051 ms with the same result;
all full-scan counts remain intact. Full raw case distributions are retained.

Six text formats are byte-identical on the deterministic 101 x 30 capture.
Every decompressed XLSX entry, including sheet and styles, is byte-identical;
archive timestamps are not compared. Cancellation, atomic-file preservation,
stream failure and state-restoration regressions stay green. Sorting/export
production sources are byte-for-byte unchanged from accepted A.

Aggregation/ColumnInfo/Controller/Provider.FireDAC production sources are also
unchanged. Representative B1/after aggregation results remain correct; full scans
are retained. No aggregation performance improvement is claimed.

## 7. Exact aggregation investigation and feasible prototype

The complete 25-part proposal is
[TYPED_AGGREGATION_DESIGN.md](../design/TYPED_AGGREGATION_DESIGN.md). It distinguishes
actual prototype code from proposed production declarations and exposes the
public-result/ABI decisions before implementation.

Actual dependency-free options tested: checked scaled Int64 (atomic alignment,
add/subtract/overflow), bounded TBcd add/subtract/compare/count/null operations,
strict invariant parsing, BCD Variants, repeating division and midpoint rounding.
Hybrid promotion is a recommendation, not implemented production behavior.

Confirmed RTL facts and limitations include:

- TBcd is 34 bytes, raw capacity 64 packed digits, six-bit scale. Scale64 parsing
  can silently return zero; the strict prototype rejects it.
- 63 integer digits can be encoded as header precision64/scale1; header-based
  prototype capacity is narrower than a blanket 63-significant-digit claim.
- BcdAdd at the 64-digit boundary raises with overflow checks enabled. The
  bounded prototype also validates alignment/result capacity before committing.
- Default BcdDivide(1,3) returns ten decimals. BCDRoundTo follows the current
  rounding mode. Neither is an approved financial AVG policy by itself.
- VarToBcd(Int64 Variant) and explicit VarFMTBcdCreate(TBcd) preserve the tested
  >2^53 value. Generic VarAsType(...,VarFMTBcd) loses a unit through Double.
- CurrencyToBcd preserves the typed maximum Currency value, whereas a VCL
  TCurrencyField accessor can already lose that input through its float backing.

The current production record wraps Int64 SUM at MaxInt64+1 in Release; high-scale
BCD SUM can round 1.00000001 to Currency 1. Empty COUNT returns Null; Currency AVG
0.0004/3 returns varCurrency 0.0001. No production fix to those contracts was made.

Final Release arithmetic-only medians, milliseconds (five measured samples,
two warmups for every loop; min/max retained in each prototype JSON):

| Platform / accumulator | 1K | 10K | 100K |
| --- | ---: | ---: | ---: |
| Win32 guarded TBcd | 0.135 | 1.258 | 13.797 |
| Win32 checked scaled Int64 | 0.010 | 0.100 | 1.004 |
| Win32 raw Currency arithmetic | 0.003 | 0.035 | 0.349 |
| Win32 approximate Double | 0.002 | 0.021 | 0.209 |
| Win64 guarded TBcd | 0.103 | 1.027 | 10.507 |
| Win64 checked scaled Int64 | 0.005 | 0.053 | 0.764 |
| Win64 raw Currency arithmetic | 0.001 | 0.016 | 0.182 |
| Win64 approximate Double | <0.001 | 0.009 | 0.093 |

There are 42 successful arithmetic/semantic checks per configuration, six
characterized legacy defects and no unexpected failed checks. Win32 has 150
events including 72 actual mapping observations (62 exact server-text matches,
ten approximate float values); Win64 has 78 including one explicit mapping skip.
TBcd is 34 bytes, prototype exact-sum state 56 bytes and scaled state 24 bytes
on the measured Win32 layout. The loops perform unequal checks/range work and
must not be ranked as interchangeable guarantees.

Arithmetic timings exclude fields/traversal/filtering/UI/Variant publication and
are not direct replacements for production scan measurements. Prototype storage
is bounded per aggregate column, not per dataset row. No arbitrary-precision or
third-party implementation was added.

## 8. Firebird mapping evidence and backend limits

Firebird 5.0.4 is observed directly with the installed Win32 client. The standalone
probe creates/drops only its GUID-named temp database. Twelve source declarations
(SMALLINT, INTEGER, BIGINT, NUMERIC/DECIMAL including 38,8, INT128, DECFLOAT16/34,
FLOAT and DOUBLE) each have base/SUM/AVG/MIN/MAX/COUNT observations: 72 mappings.
Each records class, DataType, Variant subtype, precision/scale and returned value
alongside server text. Exact entries match server text; float entries are marked
approximate with 17-digit rendering.

SUM(BIGINT/INT128) can map to TFMTBCDField precision38 even when the source field
is integral. NUMERIC(18,4) SUM maps to precision38/scale4, but AVG maps to TBCDField
precision18/scale4. DECIMAL(38,8) SUM retains
123456789012345678901234567890.12345679. Finite DECFLOAT values map through BCD;
NaN/infinity and all possible scales are not claimed supported. The INT128
probe uses a >2^53 value, not its full 39-digit extrema.

Firebird SMALLINT AVG truncates 32765/2 to 16382 in the measured query, while the
legacy client integer AVG would be 16382.5. Decimal AVG similarly has native scale
truncation. Exact client/server AVG needs an approved common scale/rounding/cast
policy. SQLite decimal declarations do not ensure exact arithmetic; no false
cross-backend parity claim is made.

FetchAggregates passes native Field.Value without first coercing it through Double.
Loss can occur later in Controller.ServerAggregateRefresh's Currency/float
projection. The proposed mapper must inspect actual aggregate result types rather
than assuming the original field's type/precision applies to SUM/AVG.

Win64 probes run their arithmetic checks but explicitly SKIP actual Firebird
mapping because the matching client is missing. The three existing Firebird
regression cases execute on Win32 and print notice-only skips on Win64; DUnitX
counts those skips as passes, so suite totals alone are not integration evidence.

## 9. Final build/test matrix and compatibility

| Platform | Configuration | Discovered | Passed | Ignored | Failed / errored / reported leaked |
| --- | --- | ---: | ---: | ---: | --- |
| Win32 | Debug | 609 | 607 | 2 | 0 / 0 / 0 |
| Win32 | Release | 609 | 607 | 2 | 0 / 0 / 0 |
| Win64 | Debug | 609 | 607 | 2 | 0 / 0 / 0 |
| Win64 | Release | 609 | 607 | 2 | 0 / 0 / 0 |

Runtime, FireDAC and design packages, benchmark and standalone probe all build in
every configuration. The standalone probe exits zero in all four configurations;
Win64 mapping remains explicitly skipped. The existing two ignored UI cases
remain ignored; the suite totals do not convert them to exercised coverage.
verification.json records project coverage, counts, warnings, source hashes and
export hashes. Win32 separately executes all three existing Firebird regressions;
Win64 executes zero database cases (three notice-only skips).

Existing production warnings remain W1002 Controller platform Create, W1012
FooterPanel subrange and W1036 Paging.DataSet Current; the test FooterGeometry
W1012 remains. The FireDAC package also reports W1033 for its existing implicit
Diagnostics import (Provider.FireDAC already used that unit at 6cdb18a). No new
warning site is introduced. Existing hints,
including those repeated by the frozen reference unit, are not hidden as errors.
Delphi 10.3 was not compiled; source compatibility is assessed, not claimed tested.

Public/published filter APIs, public compiled-record layout, operator ordinals,
DFM, saved layouts/filter sets, ownership and application handlers are preserved.
Private class layouts changed: rebuild dependent packages/DCUs together. All
traversal stays synchronous; no UI-owned dataset thread, record mutation adapter,
aggregate cache, provider coalescing, paging or new export format is introduced.

## 10. B7 owner decisions and remaining limitations

Recommended architecture: private checked Int64/scaled-Int64 core with bounded
TBcd promotion; Double only for approximate sources; atomic publication after a
successful scan. Validate source retention first, particularly float-backed
Currency. Prefer an approved opt-in exact-result API initially; the existing
public record cannot contain wider exact decimals merely because the engine uses
a sidecar internally.

Owner must approve the supported input/header precision/scale domain, opt-in API
versus record extension, overflow/unavailable/exception behavior, AVG output
scale and half-even rounding, legacy Null empty COUNT, backend fallback policy,
and separately the existing exact-numeric FILTER semantic corrections. Full
proposed declarations and migration consequences are in design section25.

**B1–B6 complete; B7 awaits owner approval.** No production decimal aggregation
redesign has been implemented. No Checkpoint C or later work is authorized here.
