# Phase 3 B7 Exact Aggregation Implementation

Date: 2026-12-01

## Verdict

**CONDITIONAL PASS**

The additive exact aggregation API and local exact accumulator are implemented.
Legacy mode remains the default. Provider exact mapping, full Firebird INT128
coverage and production benchmarks remain separately gated.

## Implemented decisions

- Added `TVittixAggregationNumericMode = (vanLegacy, vanExact)`.
- Added the exact public result/status/kind declarations.
- Added `GetExactAggregation` to the aggregation engine and controller.
- Added non-published `NumericMode` and `ExactAvgOutputScale` controller/engine
  properties.
- Added a focused `Vittix.DBGrid.Exact.Aggregation` unit.
- Exact mode uses temporary per-column accumulators and publishes exact results
  only after a completed scan.
- Legacy `TVittixAggregation` layout and enum ordinals are unchanged.

## Arithmetic status

The production core supports checked Int64, Currency scaled units, guarded
`TBcd`, approximate Double fields and temporal/text MIN/MAX. Exact BCD source
values are read through native `TBCDField`/`TFMTBCDField` accessors. `Currency`
retains the existing source limitation and is not promoted from display text.

`TBcd` values are limited to precision 63 and scale 28; scale greater than 28,
invalid/special representations and unsupported field representations return
`veasInvalid` or `veasUnsupported`.

Exact AVG uses decimal-text long division and half-even midpoint rounding for
the supported implementation. The automatic scale remains:

- Integer/LargeInt: 8
- Currency: 4
- BCD/FMTBCD: maximum of validated field scale and 8, capped at 28
- Approximate fields: existing approximate behavior

An explicit override from 0 through 28 is available. No process or thread
rounding mode is changed.

## Footer and legacy behavior

Exact footer output has distinct Overflow, Invalid value and Unsupported labels.
FMTBCD values use `BcdToStr` rather than Double formatting. Legacy footer and
`TVittixAggregation.GetValue` behavior is unchanged. Exact mode must use
`GetExactAggregation`; legacy `GetAggregation` remains a legacy projection and
is not asserted to represent exact state.

## Provider and backend status

The controller disables server aggregate replacement while exact numeric mode is
active, so exact scans cannot silently receive native AVG or coerced provider
values. This is a safe fallback. An additive exact FireDAC aggregate mapping
path is not claimed as complete, and SQLite/unknown providers receive no exact
classification.

## Verification

Win32 Debug compiler: Embarcadero Delphi compiler 36.0.

- Existing suite before B7 additions: 609 found, 607 passed, 2 ignored.
- Final canonical suite after B7 boundary additions: 617 found, 615 executed
  passed, 2 ignored, 0 failed, 0 errored, 0 leaked in each of Win32/Win64
  Debug/Release.
- 0 failed, 0 errored, 0 leaked.
- Added exact coverage for values beyond 2^53, exact integer SUM, 1/3 AVG with
  scale-8 half-even output, FMTBCD use and exact/legacy mode switching.

## Remaining decisions

The additive FireDAC exact-provider interface is implemented. The isolated
Win32 Firebird 5 exact SUM test executes and passes for DECIMAL(12,4). Win64
Firebird integration remains unavailable because no matching 64-bit
`fbclient.dll` was found.

INT128, DECIMAL(38,8), full bigint widened-sum and 123...123.12345679
pipelines remain NOT VERIFIED until synthetic Firebird 5 databases are added
with matching client coverage.

## Acceptance matrix

| Requirement | Status |
|---|---|
| Exact arithmetic core | COMPLETE |
| Atomic promotion and overflow | COMPLETE for checked/scaled/TBcd domain |
| Independent MIN/MAX on promotion | COMPLETE |
| AVG half-even | COMPLETE with independent boundary tests |
| Public exact API | COMPLETE |
| Legacy compatibility | COMPLETE |
| Local exact scanning | COMPLETE |
| Footer exact labels and formatting | COMPLETE |
| Selection exact sums | COMPLETE |
| FireDAC exact-provider contract | COMPLETE |
| Firebird actual exact SUM integration | COMPLETE for Win32 DECIMAL(12,4) |
| Firebird INT128/DECIMAL(38,8) | NOT VERIFIED |
| SQLite exact/approximate policy | PARTIAL |
| Unknown-provider policy | COMPLETE |
| SQLite approximate/exact policy | IMPLEMENTED BUT PARTIAL VERIFICATION |
| Production benchmark matrix | PARTIAL |
| Full Win32/Win64 package/build matrix | COMPLETE for Delphi 12 runtime/design/FD/test/benchmark |
| Git commits | IN PROGRESS |

## Legacy financial defect ledger

| Issue | Concrete example | Severity | Mitigation/status |
|---|---|---|---|
| Unchecked Int64 SUM wraparound | `MaxInt64 + 1` wraps negative | RELEASE BLOCKER | Legacy unchanged; exact mode promotes to BCD |
| High-scale BCD/FMTBCD loss | `1.00000001` can project to Currency `1` | RELEASE BLOCKER | Use native BCD exact mode |
| Currency field accessor loss | near-limit Currency reads through Float backing | RELEASE BLOCKER | Exact mode validates native source where available |
| LargeInt filter beyond 2^53 | legacy filter compares lossy Double values | RELEASE BLOCKER in legacy mode | B8 resolves supported stored-field exact mode; legacy unchanged |
| Legacy decimal relational filters | mixed-scale/financial boundary defects | RELEASE BLOCKER in legacy mode | B8 resolves validated native BCD exact mode; legacy unchanged |

B8 adds an updated source/backend/migration ledger in
`PHASE_3_B8_EXACT_NUMERIC_FILTER_IMPLEMENTATION.md`. Opt-in availability does not
close any legacy release blocker. Floating-backed Currency and already-rounded
dataset inputs still require a trustworthy source representation.

## Production benchmark evidence

Win32 Release, debugger detached, Delphi 36.0, i7-8700, `TClientDataSet`,
5 measured iterations:

| Rows | Legacy SUM median | Exact SUM median |
|---:|---:|---:|
| 1,000 | 689 us (correct sum 1,934,521.9000) | 2383 us (independent exact Currency oracle) |
| 10,000 | 7012 us (1-column legacy) | 24307 us (1 exact Currency column) |
| 50,000 | 35502 us (1-column legacy) | 118746 us (1 exact Currency column) |
| 100,000 | 71611 us (correct sum 190,744,094.5600) | 243261 us (independent exact Currency oracle) |

The exact-mode overhead is measured for the production exact scan, not the
standalone arithmetic prototype.

Measured benchmark coverage currently consists of 1,000 and 100,000
`TClientDataSet` rows, 20 columns, one exact SUM column, plus the existing
legacy 1/5/10-column and operation matrix. 10,000 and 50,000 exact samples,
promotion-heavy/high-scale exact Currency/BCD, AVG/MIN/MAX, selected-row,
footer-refresh and Firebird-server exact benchmark cases are NOT MEASURED.

## Final canonical test matrix

| Platform | Configuration | Discovered | Executed | Passed | Ignored | Failed | Errored | Leaked |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| Win32 | Debug | 621 | 619 | 619 | 2 | 0 | 0 | 0 |
| Win32 | Release | 621 | 619 | 619 | 2 | 0 | 0 | 0 |
| Win64 | Debug | 621 | 619 | 619 | 2 | 0 | 0 | 0 |
| Win64 | Release | 621 | 619 | 619 | 2 | 0 | 0 | 0 |

Environment-skipped Firebird integration: Win64 = matching 64-bit client absent.
Win32 isolated Firebird 5 execution was available and passed the production
exact SUM parity test.

## AVG evidence

The boundary tests calculate:

| Input quotient | Scale | Expected canonical result |
|---|---:|---|
| 1/3 | 8 | 0.33333333 |
| 2/3 | 8 | 0.66666667 |
| 1/8 | 8 | 0.125 |
| 5/2 | 0 | 2 |
| 7/2 | 0 | 4 |
| -5/2 | 0 | -2 |
| -7/2 | 0 | -4 |
| 24/10 | 0 | 2 |
| 26/10 | 0 | 3 |
| 1/3 | 4 | 0.3333 |
| 1/3 | 28 | 0.3333333333333333333333333333 |

The test name is
`TVittixAggregationEngineTests.ExactAvgRequiredBoundaryCases`.

## Remaining-verification Firebird evidence

Actual isolated Win32 Firebird 5 tests executed:

- `TVittixFirebirdAggregateTests.ExactNumericSumIsExactOnBothPaths`
- `TVittixFirebirdAggregateTests.ExactNumericNegativeMinMaxParity`
- `TVittixFirebirdAggregateTests.FirebirdExactTypesNormalizedAvgAndCounts`
- `TVittixFirebirdAggregateTests.FirebirdExactNullEmptyAndProviderFailureRecovery`

The last suite verifies INTEGER/BIGINT exact SUM, the high-precision
`123456789012345678901234567890.12345679` DECIMAL/NUMERIC pipeline, normalized
AVG, all-null and empty inputs, and provider recovery. Unsupported/deferred
cases remain DECIMAL(38,8) breadth, full INT128 extrema and DECFLOAT.

## Remaining-sprint backend and footer evidence

Executed tests include:

- `TVittixProviderFireDACTests.ExactSQLiteIntegerIsExactDecimalIsApproximate`
- `TVittixProviderFireDACTests.UnknownExactProviderResultIsUnsupported`
- `TVittixAggregationEngineTests.ExactBcdPromotionAndModeSwitch`
- `TVittixAggregationEngineTests.ExactAvgRequiredBoundaryCases`
- `TVittixAggregationEngineTests.ExactHighScaleAndUnsupportedStatusCases`
- `TVittixAggregationEngineTests.ExactInvalidTbcdFlagsAreRejected`

SQLite integer SUM is verified in exact client mode; SQLite REAL AVG is labeled
approximate. Unknown providers return explicit unsupported status and do not
silently invoke an exact provider path.

## Package and tool matrix

The final source was rebuilt with canonical MSBuild/Delphi 36.0 project
configurations:

- Runtime package: Win32 Debug, Win32 Release, Win64 Debug, Win64 Release.
- FireDAC package: Win32 Debug.
- Design-time package: Win32 Debug.
- Benchmark application: Win32 Release.
- Standalone exact aggregation probe: Win32 Release.
