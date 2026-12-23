# Review completion batch 6: server aggregate safety and recovery

2026-12-01, Asia/Calcutta. Full review and financial release remain open.

## Implementation

Legacy server footer AVG now requests native SUM and count, then uses the client
representation/rounding policy. Native integer and Currency/BCD capacity and
precision are checked before conversion. Provider entries match field/operation
rather than array position; invalid/missing results or counts fail explicitly.
Every requested accumulator is built privately and publishes only when all succeed.

A provider exception or declined authoritative aggregate scope clears old values,
propagates and retains dirty retry state. It cannot substitute a local scan of
possibly limited rows. Dataset activation generation, provider identity and column
mapping are checked across execution. A datasource replacement suppressed during
aggregation re-entry rebinds before retry; the regression changes the id field
from integral to floating, ensuring the new field type actually governs retry.

Typed provider mapping and temporal conversion move out of the controller into
shared numeric/aggregation helpers. The FireDAC raw query reads counts as native
Int64, validates non-null counts against total rows and publishes after cleanup.
The old Integer result transport checks its limit; the exact provider uses the
wide internal path. Existing result/parameter/field-info record layouts, enum
ordinals, published defaults and DFM/layout schemas stay unchanged.

The direct legacy FetchAggregates API retains backend SQL value/AVG semantics; it
does not classify mathematical exactness. Controller AVG requests SUM/count, and
the classified exact capability remains the direct financial API. Approximate
SQLite decimal aggregate projections now reject checked monetary mapping, while
native COUNT/date calculations remain usable. This deliberately replaces two old
SQLite tests' approximate-parity expectation with explicit rejection/recovery.

## Verification

Final Delphi 12 matrix: **770 discovered / 768 passed / 2 inherited ignores**,
zero failures/errors/reported leaked tests in Win32/Win64 Debug/Release, **18 actual
Firebird cases each**, plus **20 successful clean rebuilds**. Source hashes remain
identical to the captured build manifest after verification.

New controlled-provider cases exercise exception/decline, late conversion,
reordered/missing/wrong mapping, bad counts, dataset reopen, column/provider swap,
datasource replacement with changed field type, retry, no local scan and cleared
public records. Actual Firebird cases independently exercise integral extrema and
overflow, monetary AVG, high-scale decimal rejection, signed Currency-capacity
failure, counts and successful exact-mode recovery. The original monetary AVG is
`1.0001`; the checked SUM/count client contract expects and now returns `1.0002`.

Original `fe19d92` production source with seven SHA256-matched shared test units
reproduces **83 failing shared cases / zero errors**, all passing in all four after
configurations. The full suites are not identical: baseline keeps its original
SQLBuilder tests; after adds two API tests and CAST expectation updates. Baseline
discovers 768 tests, passes 683 and ignores 2; after discovers 770. Failure counts
include validation, diagnostics, policy and exception-class changes as well as
wrong-result regressions. They are not a count of separate financial defects.

[Before/after provenance](evidence/review-completion/batch6/comparison.json)
retains original-source verification, shared test hashes, raw XML/logs, source
hashes and build/actual-Firebird records. Tests ran sequentially.

[Standalone probe](evidence/review-completion/batch6/native-probe/manifest.json)
adds **22 independent checks on each platform**: signed/unsigned native variants,
Int64/Currency extrema, positive/negative overflow, fractional/approximate rejection,
legacy count/null-count limits and exact count metadata above Integer capacity.
Its source and compiler/output logs are retained. These checks are separate from
DUnitX counts and do not execute billion-row database queries. Backend aggregate
capacities still apply.

## Remaining scope

Exact server filter capability/error-scope integration, application-filter/scope
contracts, unfiltered provider totals and paged full-dataset operations remain.
No incremental aggregation or new professional grid feature is claimed here.
Source retention cannot be reconstructed after an upstream lossy accessor/storage
conversion; financial use still requires the documented native source contract.
Delphi 10.3, final visual/IDE/installer and broader release checks remain unverified.
