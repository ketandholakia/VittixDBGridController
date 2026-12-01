# B9 exact filter performance investigation and proposal

**Investigation/test-only prototypes. Production optimization requires evidence
review and owner approval.** Production filter/aggregation helpers are unchanged.

## B8 comparability reconciliation

The original B8 JSON confirms actual ClientDataSet and TFDMemTable, stored integer,
LargeInt and eight-place FMTBCD values, 1K/10K/50K/100K rows, Win32 Release/compiler
36.0, diagnostics on, two warmups/five measured samples. Every exact identity set
matches the independent expectation. Thirty-two legacy combinations have wrong
identities and are labeled LEGACY DEFECT, not equivalent-correct baselines.

For example, at 100K the LargeInt legacy path accepts 50K rows while exact accepts
75K. The reported duration ratio therefore includes a different selected-view
traversal cost. Integer comparisons with matching selectivity are a cleaner
arithmetic-overhead comparison. All B8 min/median/max and counters remain in the
original B8 folder; B9 does not overwrite them.

## Measurement method

`tests/probes/b9/Prepare-Prototype.cjs` verifies the production filter byte content
against cf5ede9 after line-ending normalization, then generates a renamed test-only
clone under ignored build output. It preserves watchers, field/locale/metadata
validation, operator compilation, short circuiting, controls, callbacks and error
containment. Only operand preparation, arithmetic/read candidates and diagnostic
counters are added. The original exact evaluator is also measured directly.

Final matrix: 896 result rows = two actual datasets x four sizes x eight scenarios
x seven evaluators x diagnostics off/on. Each result has two warmups/five samples,
full ApplyFilter plus selected-view traversal, independent identity comparison
outside the timed block, min/median/max, compile/comparison/conversion/fallback
counters and retained heap delta. p95 is null because five samples are inadequate.
There are no timing assertions or promised thresholds.

Fixture fields: ID Integer; L LargeInt `2^53 + id mod 4`; B native BCD at four
places `id/10000`; D native FMTBCD `1 + id/100000000`; H native high-precision
FMTBCD with adjacent eight-place digits and a coefficient outside Int64. The H
fixture has 28 total digits so ClientDataSet can actually retain it; attempting
the separate 38-digit fixture in ClientDataSet raised Number is out of range.
The equivalent TFDMemTable/Firebird source is recorded separately as supported.

B9 adds fields/cases compared with B8. Compare candidates against B9's current
production evaluator on the same dataset/rows/case/diagnostic keys; do not join
B8 and B9 durations as though their complete fixture layouts were identical.

Cases include integer/LargeInt relations, BCD range, FMTBCD relation/range, AND/OR
and high-precision guarded fallback. Benchmarks predominantly use compatible
operand/source scales; independent mathematical checks cover mixed-scale alignment
and overflow fallback. No cross-record value cache or mutation tracking exists.

## Measured versus suspected costs

The microprofile times complete 100K-row unfiltered scans with one operation added
at a time. These are controlled stage comparisons, not additive percentages of
ApplyFilter time. TField lookup is hoisted outside each microprofile loop, while
the full evaluator retains its real caches and guards.

<!-- profile-results:start -->
| 100K-row microprofile stage | Min us | Median us | Max us |
|---|---:|---:|---:|
| integer_empty_scan | 22023 | 22989 | 24490 |
| integer_typed_read | 24279 | 24336 | 25827 |
| integer_read_inttostr | 42651 | 42873 | 46733 |
| integer_read_construct_bcd | 110337 | 111515 | 113356 |
| integer_read_construct_compare | 134962 | 135710 | 144506 |
| decimal_native_read | 26789 | 27042 | 27756 |
| decimal_read_validate | 120087 | 120453 | 122190 |
| decimal_read_validate_scaled | 154360 | 157418 | 158368 |
| decimal_read_validate_compare | 144325 | 146715 | 180178 |
| integer_generic_variant_read | 25121 | 25289 | 25776 |
| decimal_read_validate_direct | 38689 | 39021 | 39581 |
| decimal_read_plus_zero_construction | 90430 | 91358 | 92823 |
| decimal_read_validated_reader | 43610 | 43701 | 44421 |
| decimal_validated_reader_compare | 67075 | 67730 | 68356 |
<!-- profile-results:end -->

Evidence interpretation:

- Integral typed read versus IntToStr, TBcd construction and BcdCompare separates
  the expensive per-record decimal conversion. Removing it in the frozen clone
  measures its effect with the real cache/lifecycle path retained.
- The original `TryGetFieldBcd` constructs `StrToBcd('0', Invariant)` before every
  native read. Direct native-read-plus-validation and read-plus-zero-construction
  profiles separate mandatory validation from this repeated initialization.
  The initial exploratory 100K measurements were about 39 ms for direct validated
  reads and 121 ms through the helper; final recorded measurements are above.
- The validated-reader candidate replaces only repeated zero construction with
  a once-initialized immutable TBcd zero. It keeps the original native access,
  class checks, full header/digit/unused-storage validation and exception behavior.
  Binary equality of the failure zero output is checked independently.
- Generic Variant reading is profiled as a comparison, but source inspection
  confirms it is not the numeric operand/record conversion route in exact filters.
  It is not identified as a cause merely because other component code uses it.
- Operands are already compiled once in B8. Seven compile passes over two warmups
  and five samples demonstrate that per-row operand parsing is not the problem.
- Cache checks, eligibility and dispatch remain in the cloned evaluator. Their
  residual cost is included in end-to-end timings but is not separately attributed.
  Field access/navigation costs are measured; individual allocator call counts and
  arbitrary runtime scale-alignment costs are not established by this profile.
- Diagnostics cost is measured with matched on/off matrix entries. Do not infer
  causality from one noisy sample or pool those configurations. Temporary string
  creation is visible in the conversion path; a precise allocation profile was
  not collected.

## Test-only candidates

| Evaluator | Integral source | Decimal source | Purpose |
|---|---|---|---|
| legacy | Existing approximate legacy evaluation | Existing legacy evaluation | Compatibility/performance baseline; wrong identities stay visible |
| current_exact | Current production TBcd construction/compare | Current validated helper/compare | Accepted B8 reference |
| integral_fast | Compile threshold once; native signed Int64 compare | Unchanged guarded reference | Isolate avoiding integral conversion |
| scaled_fast | Native integral path | Validate native TBcd, checked units/alignment, guarded TBcd fallback | Evaluate scaled-unit feasibility without dropping validation |
| guarded_fallback | Renamed reference comparator | Renamed reference comparator | Clone/control overhead and existing fallback measurement |
| validated_reader | Reference integral path | Same strict validation with immutable zero initialization | Isolate measured source-helper setup cost |
| combined_fast | Native integral path | Validated reader plus guarded BcdCompare | Combine only measured independent improvements |

Integral thresholds keep signed truncation/fraction/outside-domain information.
No operand is truncated mathematically: equality to a positive fractional bound
compares lower, equality to a negative fractional bound compares greater.
Thresholds outside Int64 classify without overflow. All six operators use those
comparison signs, including reversed endpoints and NULL exclusion.

Scaled units use checked negative accumulation to cover MinInt64, checked
power-of-ten alignment, and bounded TBcd fallback when coefficients or aligned
units do not fit. Original source validation precedes decoding. The high-precision
case deliberately forces that fallback; no uncertain conversion is accepted.

An independent JavaScript BigInt rational oracle generates 836 integral and 80
scaled/fallback comparisons (916 total), including random signed values, extrema,
fractions, 63-digit operands and mixed scales. Each build checks these comparisons.
Malformed native BCD sources are rejected and recover with balanced controls in
each clone mode. Existing production source/failure regressions remain separate.

## End-to-end results

Final Win32 Release, same i7-8700 host, debugger detached. Values below are
microseconds at 100K rows with diagnostics off. Full four-size, off/on distributions
and counters are in `benchmarks/results/b9/performance.csv` and original JSON.

<!-- performance-results:start -->
| Dataset / 100K case | Legacy | Current exact | Integral | Scaled | Guarded reference | Validated reader | Combined |
|---|---:|---:|---:|---:|---:|---:|---:|
| TClientDataSet / integer_relation | 40885 | 145353 | 52915 | 52563 | 149147 | 149115 | 52316 |
| TClientDataSet / largeint_relation | 43892 | 184847 | 66673 | 67097 | 187418 | 189176 | 66886 |
| TClientDataSet / bcd_range | 50946 | 223869 | 226572 | 208273 | 228746 | 140403 | 140983 |
| TClientDataSet / fmtbcd_relation | 64728 | 185680 | 188025 | 181991 | 186776 | 95623 | 95878 |
| TClientDataSet / fmtbcd_range | 57939 | 185336 | 190575 | 172477 | 188821 | 104713 | 106327 |
| TClientDataSet / compound_and | 58441 | 233427 | 144015 | 141822 | 239259 | 172629 | 76002 |
| TClientDataSet / compound_or | 73723 | 262303 | 171857 | 167476 | 269103 | 202844 | 104039 |
| TClientDataSet / high_precision_fallback | 50312 | 193020 | 197890 | 213170 | 196861 | 105855 | 105497 |
| TFDMemTable / integer_relation | 34754 | 131357 | 34874 | 34408 | 135286 | 138110 | 34353 |
| TFDMemTable / largeint_relation | 34973 | 157852 | 39618 | 39665 | 161871 | 171709 | 40488 |
| TFDMemTable / bcd_range | 45400 | 214249 | 216415 | 198051 | 216615 | 130963 | 130523 |
| TFDMemTable / fmtbcd_relation | 47937 | 155123 | 159917 | 141540 | 161335 | 71132 | 68500 |
| TFDMemTable / fmtbcd_range | 45485 | 159033 | 163759 | 137585 | 163123 | 73943 | 73981 |
| TFDMemTable / compound_and | 56884 | 223916 | 133928 | 120871 | 231047 | 164478 | 64175 |
| TFDMemTable / compound_or | 58286 | 236240 | 141573 | 129061 | 237998 | 171749 | 72121 |
| TFDMemTable / high_precision_fallback | 51276 | 165081 | 170758 | 176294 | 169646 | 77168 | 77604 |
<!-- performance-results:end -->

All non-legacy candidates must match actual accepted identities, not merely counts.
Legacy wrong identities are characterized rather than counted as correctness
passes. Different selected-row counts qualify any performance ratio.

Counter definitions: exact comparisons/condition compiles are existing production
diagnostics. Prototype valueConversions counts per-record Int64-to-TBcd work or
scaled-unit decoding attempts; it is not a count of every parser/helper/allocator
call. guardedFallbacks counts use of the guarded comparator, including deliberate
reference control. Current production conversion counts are null (not instrumented)
and off-state diagnostic counters are zero/uncollected, not evidence of no work.

Retained heap delta is measured around repeated applications, not peak memory/RSS.
The generated compiled-condition size is measured against the production record
in all.json. Extra operand state is per condition, never per dataset row. The
immutable zero is a mathematical constant, not cached source data or aggregation.

## Recommendation for owner review

Review native integral comparison and the validated-reader/combined candidate
against the final matrix. The ordinary integral objective is toward 1–2x legacy,
where selectivity and measured results justify it; it is not a guaranteed threshold.
The scaled-unit candidate by itself has mixed results and adds work on guarded
fallbacks. Do not integrate it simply because native arithmetic sounds faster.

Prefer the smallest measured improvements that preserve the exact domain, all
validation, failure containment and cache/lifecycle behavior. Before production
approval, add comprehensive full-engine regressions for fractional/out-of-domain
operands, all type mappings, null/empty, cache invalidations, source conversion
errors, field destruction and provider/mode changes. Check full-package/API
compatibility and diagnostic overhead once an implementation is approved.

No new public optimization switch is needed for the proposed automatic exact
dispatch. Keep fast operand metadata private in production rather than extending
the existing public compiled-condition record merely because the prototype does.
The measured clone's additional 96 bytes per condition is a feasibility cost,
not a proposed public ABI change. Shared helper optimization also affects exact
aggregation consumers, so regression scope must include them and preserve the
existing helper signature and failed-read output contract.

No optimization in this document corrects legacy financial defects, FIN-018
failed-scan publication or FIN-019 provider AVG/count mapping. Those safety issues
remain first in the implementation sequence. Production helper or comparator
changes, default changes, result caches and Checkpoint C are not authorized here.
