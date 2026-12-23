# Review completion batch 5: native SQL thresholds and controller recovery

2026-12-01, Asia/Calcutta. Financial release and the full review remain open.

## Numeric SQL behavior

Native integral comparisons compile decimal thresholds without floating point.
Fractional thresholds become equivalent integral relations; operands outside
Int64 become non-null/false predicates. Parameters are typed Int64 with explicit
BIGINT context (SIGNED for MySQL), preventing backend comparison-context narrowing.
Range and negative-range compilation retains null and reversed-bound semantics.

Firebird native decimal comparisons preflight source/operand precision and scale
against a common bounded exact domain. Unknown metadata, precision above 38,
scale above 28 or insufficient common capacity declines before requery. Supported
comparisons CAST both sides to the admitted DECIMAL domain. FMTBCD parameters use
native BCD and explicit precision/scale; parameter-type changes clear old metadata.
An additive BuildWhere overload carries separate numeric domains. Existing public
field-info, SQL parameter and aggregate result record layouts stay unchanged.

FireDAC supplies domain metadata from its trusted stored native decimal fields.
The actual Firebird test covers SMALLINT/INTEGER boundaries, signed LargeInt
neighbors, outside-Int64 operands, fractional/range predicates, signed decimals,
28-place thresholds, decimal-to-integral parameter reuse, user parameter retention
and unchanged SQL scope on rejected capacity followed by successful retry.

## Controller publication

Explicit RefreshFiltering reapplies active default filters instead of returning
early. Invalid native predicates clear old accumulators, latch invalid publication
and balance controls. Successful client/server reapply clears the invalid flag.
Four new regressions exercise both containers and both aggregate numeric modes.

## Executed evidence

Final Delphi 12 matrix: **754 discovered / 752 passed / 2 inherited ignores**, zero
failures/errors/reported leaked tests in all four Win32/Win64 Debug/Release
configurations, **13 actual Firebird cases each**, and **20 clean rebuilds**.

An original-source `fe19d92` rebuild shares seven complete revised test units with
the corrected tree, verified by SHA256. It reproduces **65 shared failing cases
with zero errors**, all passing in all four after configurations. In particular,
the actual original Firebird SMALLINT `<32768` query returns no IDs where the
independent expectation is IDs 1,2,3. This is not just an SQL text assertion.
The entire suites are not identical: the baseline retains its original SQLBuilder
unit, while after adds two API tests and updates CAST text expectations. The
baseline discovers 752 cases; after discovers 754. Shared failure counts include
diagnostics/validation assertions as well as wrong-result regressions.

[Comparison/provenance](evidence/review-completion/batch5/comparison.json) retains
shared hashes, verified original source identity, before XML/logs and the after
source-hash manifest, test XML, actual Firebird records and all build/test logs.
Before and after test processes were serialized. The source hash manifest still
matches the working source after verification.

The unchanged filtering benchmark measures 112 cases across two containers and
1K/10K/50K/100K rows. **All 112 independent accepted-ID checks pass**, including
all 56 default-mode cases. See [raw measurements and limits](../../benchmarks/results/review-completion/batch5/README.md).
Historical default cases with different incorrect selections are not a valid
speedup comparison; current timings establish the next optimization baseline.

## Remaining work

Explicit exact controller server routing still needs its capability/error-scope
integration. Unproven Currency/custom/derived legacy sources remain outside the
native contract. Native decimal server behavior is verified on Firebird 5, not
every database/driver; unknown domains decline. Provider aggregate safety,
operation scopes, unfiltered totals and all remaining architecture/features/
release checks stay in the full tracker. No incremental aggregation or local B9
performance prototype was integrated in this batch.
