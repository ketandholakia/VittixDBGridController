# Phase 3 performance optimization — Checkpoint A

## B8 completion addendum

B8 exact numeric filtering is separately authorized and implemented. Its paired
1K/10K/50K/100K ClientDataSet/TFDMemTable results are under
`benchmarks/results/b8`, separate from the historical A/B/B7 measurements below.
All 56 exact case/size/container combinations match independent record identities;
32 legacy combinations expose still-open numeric defects. Exact single-condition
filtering costs approximately 3–5x in these workloads, including different selected
row counts where legacy results are wrong. Min/median/max, counters and retained
heap deltas are recorded; five samples do not support p95. No exactness was traded
for performance. See [the B8 audit](PHASE_3_B8_EXACT_NUMERIC_FILTER_IMPLEMENTATION.md)
for configuration, evidence, unsupported cases and environmental limits.

Date: 2026-12-01. Scope: baseline verification, Phase 3A and Phase 3B only.
Typed filters, financial/incremental aggregation, provider coalescing and pagination
remain outside this checkpoint. Owner review is required before Checkpoint B.

## B7 implementation note

The B7 exact aggregation implementation is verified by correctness compilation
and regression tests, but a separate before/after 1K–100K production aggregation
benchmark matrix has not yet been executed. Exact-mode server aggregates are
bypassed until provider exact mapping is complete.

## Provenance and acceptance

Starting tree: clean at `ad34adea39c1391520c3014aea36060d9f0241e5`.
The actual Phase 2 document is `PHASE_2_PERFORMANCE_BASELINE.md`.
README, CHANGELOG, ROADMAP, Phase 1 audit, Phase 1.1 gate, Phase 2 report,
benchmark implementation and stored baseline options were reconciled first.
Original Phase 2 files have not been changed.

Implementation commits: `497af2b` (sort), `7ba353f` (export), `0ddc404` / `f7b7b93`
(failed-recovery indicators and regression), `3262ab8` (portable stream-failure
injection). Final documentation SHA is supplied in the checkpoint completion
message; the final measured production source is `3262ab8`.

Status: **CONDITIONAL PASS — implementation verified with environmental
limitations.** Win64 Firebird execution and Delphi 10.3 compilation remain
unverified. Recommendation: **GO for owner review of Checkpoint A**, then
Checkpoint B only after explicit acceptance of the scope/limitations below.

## Baseline and build matrix

Delphi 12 Athens, dcc32/dcc64 36.0, Studio 23.0. Same i7-8700 machine and Windows
session for paired measurements, Release, debugger detached. Functional tests:

| Platform/configuration | Original baseline | Final suite | Failed / errored / reported leaked |
| --- | --- | --- | --- |
| Win32 Debug | 557 found / 555 passed / 2 ignored | 568 / 566 / 2 | 0 / 0 / 0 |
| Win32 Release | 557 / 555 / 2 | 568 / 566 / 2 | 0 / 0 / 0 |
| Win64 Debug | 557 / 555 / 2 | 568 / 566 / 2 | 0 / 0 / 0 |
| Win64 Release | 557 / 555 / 2 | 568 / 566 / 2 | 0 / 0 / 0 |

Runtime, FireDAC and design-time packages, plus the benchmark application:
Debug and Release built for both platforms. Delphi 10.3 was not compiled.

SQLite provider integration executed on both platforms. The three isolated
Firebird 5 aggregate integration tests **executed on Win32**. All three **skipped
on Win64**, explicitly printing FireDAC -314 (missing matching fbclient.dll).
DUnitX reports those skip-only cases as passes; they are not actual Win64
integration coverage. The two statically ignored cases remain unchanged.
No production database was accessed.

Compiler warning set is unchanged: production W1002 (Controller platform Create),
W1012 (FooterPanel subrange), W1036 (Paging.DataSet Current), plus pre-existing
test FooterGeometry W1012. Existing hints remain; no new warning was introduced.
Local build/test/XML logs are under ignored `build/phase3/`.

## PERF-002: cause, state model and correction

Previously `ApplyClientDataSetSorting` unconditionally deselected, deleted and
recreated `__VITTIX_SORT__`, even for the same request. `SortCalls` counted requests,
not builds. This explains the repeated-sort benchmark and its five rebuilds per
sample. FireDAC datasets use the RTTI IndexFieldNames path; they are not
ClientDataSet descendants. Provider ApplySort separately reopens wrapped SQL.

Relevant source: `source/Vittix.DBGrid.Sort.Engine.pas:86` (activation observer),
`:274` (generation check), `:327` (original index capture), `:439` (effective
state validation), `:479` (build counter), `:581` (failure recovery).
Controller dataset replacement/activation recreates engines in
`DataLinkActiveChanged` / `CreateEngines`; layout restoration routes through
`ApplyState` / `RefreshSorting`.

The internal model separates requested sorted field/direction order, successful
application, activation generation and actual active index definition. Skip only
when all agree: same engine/dataset/generation, previous success, active reserved
IndexName, empty IndexFieldNames, matching ordered fields, descending fields
(including the RTL's all-descending ixDescending normalization), no additional
options and no case-insensitive fields. IndexDefs.Update refreshes invalidated
metadata. Checking the definition also detects external replacement of an index
that reuses the same reserved name.

One unnamed observer datasource/link is owned by each ClientDataSet, shared across
engine recreations and released with the dataset. It does not own the dataset or
replace application handlers. It survives engine teardown during activation
notifications: deleting a per-engine datasource inside TDataSet.DataEvent would
invalidate the RTL's datasource loop. Its only persistent state is a generation
counter. Closing clears the reserved runtime IndexName, which otherwise survives
in component state even though saved data packets omit runtime indexes.

Invalidation: replacement/new engine; close/reopen generation; external active
index or definition changes; client/provider mode transitions; failed apply; clear.
Layout restore revalidates the resulting requested/effective state. Ordinary
insert/delete/edit and filtering preserve a maintained index, so do not force a
rebuild. Missing fields continue to be reported/skipped as before.

Failure never marks a request successful. A failed toggle restores prior metadata
and reapplies its effective order. If recovery itself fails, indicators clear and
the original exception propagates. Later valid requests can recover.

Eight new sort tests cover identical single/multi-column requests, changed direction
and field order, external IndexName/IndexFieldNames/definition changes,
insert/delete/filter, close/reopen, clear, client/provider mode transition, failed
sort recovery, unavailable recovery and retry. Existing controller replacement,
layout, unsupported-dataset and lifecycle tests remain enabled. The benchmark also
verifies lexicographic ordering, descending order and filtered sorting.

**Conservative scope:** only maintained ClientDataSet indexes receive the new
shortcut. TFDMemTable/unknown dataset RTTI paths and server providers retain their
existing behavior. IVittixDataProvider does not expose a trustworthy effective SQL,
parameter and activation-generation token; comparing requested sort fields alone
would risk skipping externally modified queries. Provider replacement/query
modification therefore cannot reuse this local cache. No provider round-trip
reduction or PERF-006 coalescing is claimed. This is a remaining PERF-002 extension
for owner prioritization, not an implicit public provider-contract change.

## PERF-004: cause and bounded corrections

Relevant source: `source/Vittix.DBGrid.Export.Engine.pas:530` (CSV numeric probes),
`:585` / `:624` (XML/JSON escaping), `:967` (CSV assembly), `:1430` (XML metadata).

CSV originally called IsNumericValueText for every value/header, although formula
neutralization only affects leading =, +, - and @. Only + and - require numeric
parsing to distinguish genuine signed numbers. Numeric representation and
formatting are unchanged. CSV/TSV reuse one row builder (initial capacity 4096)
and still write each row through the existing bounded TStreamWriter buffer.
XML sanitizes column tag names once per export. XML/JSON return strings unchanged
when no escaping is necessary, avoiding per-cell builders and copies; special
characters retain the original escape path, including XML illegal-character
removal and JSON control escaping.

No dataset-wide output buffer was added. Additional storage is O(largest CSV row)
and O(exported column names); no per-row cache or retained output history exists.
Field values, formatting, financial types, encodings, BOMs, line endings, progress,
cancellation, atomic replacement and restore/finally boundaries are preserved.
XLSX still streams worksheet XML to its temporary file and uses the existing ZIP
writer. Its only shared change is the XML escape fast path; ZIP compression and
cell/style/type generation were not redesigned. Text's existing width-scan cache
is unchanged.

An experimental per-cell CSV Writer.Write implementation was rejected: CSV became
2.271 s versus 1.938 s. Row buffering alone gave 1.894 s, within noise; no separate
CPU improvement is claimed for that mechanical allocation reduction. Reducing
unnecessary numeric parsing produced the substantial combined CSV improvement.
No heap allocation profiler was available: attribution uses these measured
ablations, source call-site analysis and deterministic operation counts, not an
invented allocation trace.

Three new export tests cover a 100K-character quoted/newline row, deterministic
leading-sign numeric-probe counts, and injected destination write failures across
CSV/TSV/HTML/XML/JSON with cursor/controls/reuse checks. The failure stub derives
from TStream so Win64's native-count TMemoryStream overload cannot bypass it.
Existing tests cover empty/single/null/Unicode/special/control values, typed XLSX,
filters, selection copy, locale/BOM/quoting, cancellation, atomic file preservation,
progress exceptions, re-entry, filter-restore failure and large XLSX memory.

Baseline and final deterministic 101-row/30-column captures: CSV, TSV, Text, HTML,
XML and JSON are byte-identical. All six decompressed XLSX entries are byte-identical,
including worksheet XML and styles; archive timestamps differ. Reproduce with
VITTIX_EXPORT_CAPTURE and `benchmarks/Verify-ExportCapture.ps1`.

## Measurements

Tables below are generated from the compact paired JSON files in
`benchmarks/results/phase3/`. Each includes min/median/max; p95 is null because
there are five samples, not twenty. Identical seed 12345, dataset/columns,
warmup 2, iterations 5, diagnostics on, Win32 Release. Sort: 100K x 40;
export: 50K x 30. Atomic-file case retains the harness's two samples.

### Sorting (microseconds)

| Case | Before median | After median | Reduction (us) | Improvement |
| --- | ---: | ---: | ---: | ---: |
| sort_int_asc | 19,969 | 1 | 19,968 | >99.99% |
| sort_string_asc | 295,269 | 2 | 295,267 | >99.99% |
| sort_currency_asc | 40,725 | 1 | 40,724 | >99.99% |
| sort_date_asc | 20,193 | 1 | 20,192 | >99.99% |
| sort_two_columns | 593,428 | 1 | 593,427 | >99.99% |
| sort_three_columns | 636,890 | 2 | 636,888 | >99.99% |
| sort_desc | 39,609 | 1 | 39,608 | >99.99% |
| sort_toggle_asc_desc | 41,231 | 41894 | -663 | -1.6% |
| sort_repeat_5x | 1,499,630 | 7 | 1,499,623 | >99.99% |
| sort_with_filter | 310,102 | 1 | 310,101 | >99.99% |

Identical sorting is 1–2 us after warmup (five repeats: 7 us). These numbers
approach timer/reporting resolution; operation counts establish the avoided work.
Direction changes rebuild normally: 41.231 ms -> 41.894 ms (+1.6%, within noise).
The shortcut is not a claim that constructing a new index takes microseconds.

### Export (milliseconds)

| Case | Before median | After median | Reduction (ms) | Improvement |
| --- | ---: | ---: | ---: | ---: |
| export_csv | 1938.293 | 1113.903 | 824.390 | 42.5% |
| export_tsv | 1971.242 | 1080.046 | 891.196 | 45.2% |
| export_text | 871.063 | 835.194 | 35.869 | 4.1% |
| export_html | 1579.852 | 1488.791 | 91.061 | 5.8% |
| export_xml | 2976.117 | 2571.279 | 404.838 | 13.6% |
| export_json | 2312.645 | 2031.784 | 280.861 | 12.1% |
| export_xlsx | 3800.751 | 3863.945 | -63.194 | -1.7% |
| export_csv_filtered | 415.114 | 223.599 | 191.515 | 46.1% |
| export_selection_copy_100rows | 3.653 | 2.133 | 1.520 | 41.6% |
| export_csv_file_atomic | 2408.892 | 1363.547 | 1045.345 | 43.4% |
| export_tostring_tsv | 1932.255 | 1088.403 | 843.852 | 43.7% |

CSV improves 42.5%, exceeding the 20–25% target. XML improves 13.6%; JSON
improves 12.1%. XLSX is 1.7% slower, within the sample spread: no XLSX improvement
is established. No ZIP rewrite was retained merely to meet a target. The earlier
1.074 s CSV exploratory result is not substituted for the final 1.114 s run.

### Drift reconciliation

The initial 100K sort run gave 756.662 ms for three columns and 357.441 ms filtered.
An idle serial rerun of the original source gave 636.890 ms and 310.102 ms; other
reference medians remained close (string 298.353 -> 295.269 ms). This resolved most
of the apparent drift: the rerun is within about 2–7% of the Phase 2 reported
100K medians (integer 19.5 ms, string 280 ms, two columns 554 ms, three columns
609 ms, filtered about 298 ms). Shared-desktop variability is consistent with
the change, but no specific external cause is asserted. Only the fresh paired
JSON data is used as a denominator. Phase 2 stored sort-large is 50K/diagnostics
off and must not be compared directly to these 100K/diagnostics-on runs.
Export baseline drift versus the Phase 2 50K report was about 1.6–7.5%, with
identical output options. Original fixtures and seeds are unchanged.

### Counters and memory

- SortCalls remains 8 for the ordinary repeated-sort cases. Final counts:
  SortIndexBuilds=1, SortSkipped=7 (including warmup and verification).
  Five-repeat case: 35 calls, 1 build, 34 skips. Changed direction: 7 calls,
  7 builds, 0 skips. Filtered sort: 7 calls, 1 build, 6 skips; filter row
  evaluations fall from 1,300,000 in the initial reference to 100,000.
- The old baseline has no SortIndexBuilds counter; its unconditional builds
  are established by source inspection, not retroactively reported as a
  measured counter. New functional checks assert zero additional builds.
- Final CSV diagnostics: ExportCalls=7;ExportRowsWritten=350000;ExportCSVNumericParses=651595;BytesWritten=17213526. Row/byte counts agree with the
  baseline. The numeric-probe counter is new; its absence in the old source
  is not a measured zero. The new regression requires exactly three probes
  for eight representative values; ordinary text/unsigned numbers need none.
- Lifecycle cycles: original wsDeltaMB=1/privateDeltaMB=0; optimized
  wsDeltaMB=0/privateDeltaMB=0. Both have gdiDelta=0/userDelta=0.
  Repeated-operation deltas: original WS/private=0/0 MB; optimized=1/0 MB;
  both GDI/USER=0/0. This does not demonstrate a leak.
- The CSV export sample is 27 MB in both runs (20K rows x 15 columns),
  private-byte delta 11 MB -> 10 MB. This samples after export, includes the
  dataset/output, and is not a continuous high-water measurement or a 50K x 30
  all-format memory profile. No significant increase is observed at this scope.
- Memory harness uses a warm lifecycle followed by 10 lifecycle samples,
  10 repeated-operation samples (each with 10 operations), and a 1-warmup/1-sample
  export. Its existing row metadata leaves iterations=0 for the last two cases;
  actual sample counts are in count. No ordinary five-sample timing inference
  is drawn from that metadata.
- JSON medianUs covers only the measured action. The existing message pump,
  fixture generation, correctness scans and Sleep windows outside Measure are
  excluded. Export CheckProgress/ProcessMessages inside the action remains
  included identically before/after; it is not separately profiled.


## Compatibility and remaining limits

Public/published APIs, event signatures, DFM, saved layout/filter schemas,
dataset ownership, synchronous main-thread traversal, financial arithmetic and
production dependencies are unchanged. Private class layouts changed, so rebuild
packages and dependent DCUs together. Diagnostics remain disabled by default;
new counters append without changing existing ordinals or names.

This checkpoint does not remeasure visible rendering, all aggregation/filter
scenarios, diagnostics overhead or provider/paging latency; those belong to the
full Checkpoint E matrix. No rendering or cross-platform performance claim is
made. Win64 builds/tests are verified, but paired performance measurements here
are Win32 only. Peak-memory sampling and shared-desktop timing have limits stated
with the measurements. Long escape-heavy strings may take both a preflight scan
and the existing escape scan; correctness is preserved, and their worst-case
throughput has not been profiled.

No typed/incremental aggregation design or implementation was performed: the
requested design documents and compatibility/owner approval gates remain for
Checkpoints B/C. Stop here for Checkpoint A review.

## Checkpoint B follow-up

Checkpoint A was explicitly accepted with CONDITIONAL PASS. Authorized B1–B6
results are recorded in [PHASE_3_CHECKPOINT_B.md](PHASE_3_CHECKPOINT_B.md).
Sorting/export implementations and their original reference results are preserved.
Filter representation work and cache safety changes are implemented; exact numeric
comparison limitations remain characterized. The exact aggregation prototype and
[design](../design/TYPED_AGGREGATION_DESIGN.md) stop at the B7 owner approval gate.
No production aggregation redesign or Checkpoint C work is included.
