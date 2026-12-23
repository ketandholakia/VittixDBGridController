# Phase 3 Checkpoint B8 — exact numeric filtering

Date: 2026-12-01 (Asia/Calcutta). **CONDITIONAL PASS** with the permitted Win64
Firebird environment limitation. Delphi 10.3 remains unverified.
**NO-GO for Checkpoint C**: separate owner authorization is required, and legacy
financial release blockers remain open. B8 stops here.

## Provenance and reconciliation

Starting SHA: `8853dd2f3ea9c762797f11db99bc64ec42942f91`. Five inherited modified
files contained the unfinished B8 implementation; those changes were preserved
and completed. Final production changes: `ae7dedc`; final test source: `e127021`.
The final documentation/closure SHA is reported in the completion message.

Logical commits:

- `e252c5a`: focused B7 provider reconciliation.
- `ae2ff76`: exact filter contract, parser, comparison, failure state and tests.
- `d9087de`: reproducible legacy/exact benchmark harness.
- `ae7dedc`: completed-server-filter aggregate invalidation and verification script.
- `095a231`: explicit integration availability records.
- `e127021`: Firebird LargeInt and high-scale financial identity regressions.

See [B8.0 reconciliation](PHASE_3_B8_RECONCILIATION.md). The AV was an ownership
error in the fixture: a borrowed raw FireDAC provider pointer was reused after
the controller released its only owning interface. Retaining an interface
reference across replacement/restoration fixes the fixture. The corrected
sequence executes in both architectures without an AV.

Two production publication defects also required correction. An unsupported exact
provider result previously returned False and was overwritten by a client scan.
Also, detaching the client filter could refresh totals before server activation
finished, leaving them marked current. Unsupported is now a final result, and
completed server activation marks totals dirty. The regression no longer forces
unsupported status or invokes an extra server refresh to obtain the expected
answer. No interface ownership change was required in production.

All final configurations rebuild the current source, including commit 8853dd2's
last Firebird assertions. The old design's preparation-only restriction and
Checkpoint B's unchanged compiled-record statement are superseded by the B8
owner gate's additive API authorization; this is documented in the revised design.

## Delivered contract

The public non-published controller property is
`FilterNumericMode: TVittixFilterNumericMode`, with `(vfnLegacy, vfnExact)`.
Standalone filter engines expose `NumericMode`. Both filter and aggregation
defaults remain legacy, and the modes remain independent. Active mode changes
recompile/reapply and refresh the aggregate scope.

[The contract](../design/EXACT_NUMERIC_FILTER_CORRECTION.md) specifies:

- Exact `>`, `>=`, `<`, `<=`, Between and Not Between on stored SmallInt,
  Integer, Word, LongWord, AutoInc, ShortInt, Byte, LargeInt, BCD and FMTBCD.
- Lossless integral access and existing TBcd comparisons. Fractional operands
  against integral fields and operands outside Int64 remain mathematical decimals.
- Finite native TBcd sources, actual precision header at most 63 and scale at
  most 28, validated with the B7 helpers. No Double/Extended numeric operand
  conversion occurs in the exact branch.
- Strict locale decimal/grouping grammar, optional sign, edge whitespace and
  one edge currency string. Grouping must be 1–3 initial digits plus groups of
  three. Leading zeros, signed zero and a leading decimal point are accepted.
  Exponents, malformed/ambiguous grouping, unsupported scale and invalid syntax
  raise explicitly. Ranges are `..low|high` / `!..low|high`.
- Compiled operands packed directly into TBcd, avoiding RTL precision-64
  normalization of 63-digit integral text. The existing bounded representation
  and validators are reused; there is no second numeric representation.
- Inclusive ranges, unchanged reversed-endpoint/null behavior and original
  expression persistence. Equality/inequality and text/search/empty operators
  retain display semantics. Dates retain the existing parsing behavior.

Floating-backed TCurrencyField is unsupported; native BCD supplies the validated
four-decimal money path. Numeric calculated/internal-calculated/lookup relations
are explicitly unsupported because their values are not consistently available
during dataset dsFilter. Display-text operations remain available. Approximate
floating fields retain approximate semantics, and text/Boolean relations retain
legacy behavior; none is classified as an exact financial comparison.

## Failure and lifecycle behavior

Invalid operands/missing fields/unsupported exact numeric sources raise
`EVittixExactFilterError`, within the existing Exception reporting contract.
Compilation precedes hook installation. Apply forces lazy evaluation under
balanced disabled controls. A failed installation restores the application's
handler/Filtered state, detaches the component hook and leaves explicit invalid
status; it does not pretend to restore the previous component predicate.

Data-dependent conversion/representation failures latch `ExactFilterError` and
notify `OnExactFilterInvalid`. Dataset callbacks do not leak exceptions into grid
painting. Explicit ApplyFilter/AcceptCurrentRecord surface the error. Exact
aggregate getters and footer formatting return invalid rather than stale or
partial valid values. A successful controller RefreshFiltering or explicit clear
recovers and recalculates.

Existing field watchers and metadata/locale snapshots are reused. Regressions
cover operand/operator/name edits, mode changes, dataset replacement and reopen,
destroyed dynamic fields, persistent rename, locale changes, live OnGetText and
DisplayFormat, saved filters, layout restoration, invalid installation and
provider restoration. Empty OR-group removal now indexes the surviving compiled
groups correctly. Active groups ignore unrelated classic-column predicates.
No dataset mutation tracking, aggregate caching or background dataset access was
introduced.

## Provider and financial regression evidence

Exact server filtering is deliberately unsupported in both vcmServer and vcmAuto
for every provider. Rejection occurs before SQL generation or automatic client
fallback. The owner gate explicitly permits rejection where parity is unproven.
There is no new exact SQL parameter binding claim. Explicit vcmClient is required
for the local scan. Legacy parameterized SQL and provider ownership contracts
remain intact.

New tests compare accepted identities using literal decimal strings or integral
mathematical expectations. They cover signed 2^53 neighbors, Int64 extrema and
outside-Int64 operands, fractional comparisons, all integral runtime mappings,
six/eight/28-place decimals, native four-place BCD, positive/negative values,
mixed scales, all six operators, reversed endpoints, null/empty results,
AND/OR/global search, textual compatibility and independent mode switching.

Thirty-five focused cases in `Vittix.Tests.ExactFilter` include special TBcd
flags, precision 64, scale 29, invalid digits and accessor conversion exceptions.
They verify callback containment, invalid aggregate publication, control balance,
recovery, compile-once counters, null transitions, saved layouts/filters and
explicit derived-field rejection. The five inherited B8 filter-engine tests
remain enabled and passing.

Integrated local ClientDataSet and TFDMemTable tests check selected identities
before SUM/COUNT/AVG/MIN/MAX. For example, selecting `9007199254740993` and
`9007199254740995` yields exact SUM `18014398509481988` and AVG
`9007199254740994`. Selecting `1.00000001` and `1.00000002` yields exact SUM
`2.00000003` and AVG `1.000000015`. Negative/null/empty and failed-apply paths
are covered separately.

Real Win32 Firebird 5 tests create only isolated GUID-named temporary databases:

- Local filter `>-5.0` selects IDs `1,2,4`; SUM `1000000000.1234`, COUNT 3,
  AVG `333333333.37446667`, MIN `0.0001`, MAX `999999999.9999`.
- BIGINT boundary filters select positive and negative identities beyond 2^53,
  then verify all five aggregate operations.
- A native DECIMAL(38,8) range distinguishes
  `123456789012345678901234567890.12345679` from adjacent eight-place endpoints;
  negative equivalents and all five aggregates are checked.
- Server/auto rejection preserves SQL and invalidates publication; returning to
  explicit client mode recovers valid results.

SQLite tests show retained BIGINT values beyond 2^53 filter correctly locally.
They also demonstrate NUMERIC affinity normalizing high-precision decimal
literals to INTEGER 1 and non-integral values to REAL. These storage conversions
cannot establish exact high-precision decimal support. Unknown-provider server
exact filtering is rejected; the corrected provider-lifetime regression verifies
unsupported aggregate classification and safe restoration on both architectures.

## Final build/test matrix

Delphi 12 Athens, compiler 36.0; final functional suites executed sequentially.
Each executable has its SHA256 in the retained verification manifest. DUnitX
reports notice-only Firebird returns as successes, so those are subtracted in
the actual-execution column below.

| Platform/config | Discovered | Reported passed | Ignored | Actual verified cases | Firebird executed | Firebird environment skips | Failed/error/reported leaked |
|---|---:|---:|---:|---:|---:|---:|---|
| Win32 Debug | 664 | 662 | 2 | 662 | 7 | 0 | 0/0/0 |
| Win32 Release | 664 | 662 | 2 | 662 | 7 | 0 | 0/0/0 |
| Win64 Debug | 664 | 662 | 2 | 655 | 0 | 7 | 0/0/0 |
| Win64 Release | 664 | 662 | 2 | 655 | 0 | 7 | 0/0/0 |

Runtime, FireDAC and design-time packages built in all four configurations.
Benchmark application and existing arithmetic probe built in Win32/Win64 Release.
All outputs use the canonical `build/<platform>/<configuration>` directories.
Win64 Firebird lacks a matching client; the test methods reach availability
checks but their integration assertions do not execute. Delphi 10.3 was not run.

Reproduce with `tests/Verify-ExactFilter.ps1`. It stores build logs, test logs/XML,
explicit per-setup Firebird availability and executable hashes under
`build/b8-verification`; a compact portable summary is stored with the B8 results.

## Production performance

Raw paired JSON/CSV and [compact summary](../../benchmarks/results/b8/summary.csv)
are separate from B7. Source `ae7dedc`, Win32 Release, debugger detached,
i7-8700, diagnostics on, warmup 2 and samples 5. Subsequent commits change only
tests/documentation, not the measured engine/harness. Each sample measures a
complete apply plus selected-view traversal; repeat cases contain five passes.
Independent correctness comparison is outside the timed interval.

Medians in microseconds; each pair is legacy / exact:

| Dataset | Rows | Integer relation | LargeInt boundary | Eight-place decimal relation |
|---|---:|---:|---:|---:|
| ClientDataSet | 1,000 | 353 / 1395 | 364 / 1758 | 573 / 1734 |
| ClientDataSet | 10,000 | 3523 / 13556 | 3725 / 17592 | 5810 / 17384 |
| ClientDataSet | 50,000 | 19285 / 69766 | 19104 / 88601 | 29843 / 89345 |
| ClientDataSet | 100,000 | 37683 / 140718 | 37856 / 185780 | 58321 / 175053 |
| FDMemTable | 1,000 | 333 / 1323 | 338 / 1605 | 456 / 1598 |
| FDMemTable | 10,000 | 3127 / 12359 | 3333 / 15628 | 4474 / 15117 |
| FDMemTable | 50,000 | 16947 / 62828 | 20580 / 78130 | 23513 / 76830 |
| FDMemTable | 100,000 | 32410 / 127010 | 33735 / 157462 | 46945 / 155176 |

All 56 exact case/size/container combinations match independent accepted
identities. Thirty-two legacy combinations reproduce wrong identities, recorded
as `LEGACY DEFECT`, never as exact-correct results. At 100K, the LargeInt case
accepts 50,000 records in legacy mode versus the mathematically correct 75,000.
An exact cost comparison therefore includes different selected-row counts.

AND, OR, range and repeated-apply measurements, min/max, evaluated/accepted rows,
operand compilation counts, exact/approximate comparisons and fallback counts are
in every raw result. At 100K ClientDataSet, AND is 54110 / 228585 us, OR
67970 / 257068 us, range 52083 / 192513 us, and five applies 178668 / 693412 us.
Exact cases record zero approximate comparisons and zero display fallbacks.
Single-condition applications compile seven times over two warmups plus five
samples, not per record. p95 is null because five samples do not support it.

Retained heap delta is measured around repeated applications and recorded per
case; it is not peak allocation or whole-process RSS. The additive compiled
payload contains three 34-byte TBcd values plus two flags before alignment,
per condition rather than per dataset record. Exact mode is approximately 3–5x
slower for these single-condition workloads; no exactness was traded for speed.
Server exact filtering, floating-backed Currency and derived numeric relations
are unsupported and are not given invented timings. Win64 performance, off-mode
diagnostic overhead and p95 distributions are not measured in this B8 matrix.

## Financial defect ledger and migration proposal

| Issue | Exact-mode disposition | Legacy/source disposition | Release status |
|---|---|---|---|
| Unchecked Int64 SUM wraparound | B7 checked arithmetic/promotion | Legacy still wraps `MaxInt64 + 1` | Legacy RELEASE BLOCKER |
| High-scale BCD/FMTBCD aggregation loss | Native bounded exact arithmetic | Legacy can lose digits; already-rounded inputs cannot be recovered | Legacy RELEASE BLOCKER |
| Floating-backed Currency loss | Reject unverified filter source; native BCD money supported | Dataset source limitation remains | Source/legacy RELEASE BLOCKER |
| LargeInt relations beyond 2^53 | Resolved for supported exact stored fields | Legacy still compares lossy values | Legacy RELEASE BLOCKER |
| Decimal relational boundaries | Resolved for validated native exact fields | Legacy precision/endpoint errors remain | Legacy RELEASE BLOCKER |
| Server exact filtering | Explicit unsupported result/rejection | No exact parameter-binding parity claimed | Documented backend limitation |
| Calculated/lookup numeric relations | Explicit unsupported in exact mode | Dataset dsFilter availability limitation | Documented source limitation |

Future default migration requires a separate compatibility decision. First audit
applications' field representations and backend capabilities, keep opt-in modes
for a migration release, provide clear errors for unsupported sources, and measure
UI latency with the additional scan cost. Numeric equality needs a separately
named mathematical operator or explicitly approved contract; existing display
equality must not be silently changed.

Proposed legacy safety correction for future approval: replace unchecked Int64
overflow with a checked failure (and invalidate publication), or introduce an
explicit checked compatibility mode. Raising where applications previously
observed wraparound is observable behavior and must be documented/tested before
rollout. High-scale legacy coercions likewise need explicit failure or typed
promotion with reviewed Variant subtype/formatting consequences. Neither redesign
nor either default change is included in B8.

Full Firebird INT128 extrema/DECFLOAT breadth and Delphi 10.3 remain unverified.
No production databases were modified. No push/tag was performed. Incremental
aggregation, aggregate caching, dataset mutation tracking, provider coalescing and
pagination optimization were not implemented.
