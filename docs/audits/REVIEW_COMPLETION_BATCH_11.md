# Review completion batch 11: typed conditional formatting

2026-12-02, Asia/Calcutta. The conditional-formatting stage is complete within
the native field contract below. The full review/release remains open.

## Result

CellConditions now supports opt-in typed numeric/date/time comparisons, inclusive
Between/NotBetween ranges, IsNull/IsNotNull and cross-field rules. Existing text
mode remains the default and existing operator ordinals 0–8 are unchanged.
Integer/Currency/BCD comparisons preserve their native decimal digits; float
fields explicitly retain approximate Double behavior and platform RTL parsing.
Timestamp comparisons preserve nine fractional digits. Negative TDateTime fractions
are normalized so pre-epoch times compare chronologically.

The renderer applies the first enabled matching rule, then invokes OnFormatCell
on the grid/controller for application-specific predicates and colors. Sender is
the controller facade. Selected/fixed cells are protected. The callback runs
before application OnDrawColumnCell, does not require declarative rules, and
propagates application exceptions. Rendering does not navigate/post the dataset.
Disabled rules avoid payload reads; legacy text is read lazily once per cell.

Conditions are copied independently through Assign and released with their owner.
A collection setter corrects Delphi's previous omission of read-only CellConditions
from DFM output. Condition JSON gains optional valueMode/value2 keys and validates
a candidate collection before replacement; invalid input preserves existing rules.
Existing default condition JSON keys/order remain unchanged.

See the [usage and precision contract](../design/TYPED_CELL_CONDITIONS.md).
This is source/DFM compatibility with new opt-in features, not a binary compatibility
claim. Rebuild dependent packages. Calculated/custom fields, unsupported classes
and application-specific predicates use OnFormatCell. Typed operand evaluation is
per paint; no caching or speedup is claimed.

## Matched evidence

The six-case compatibility probe uses only APIs available at completed batch 10.
It is compiled unchanged against that working-tree checkpoint and the final source:

| Case | Before | After |
| --- | --- | --- |
| Cross-field typed comparison | Fails | Passes |
| Explicit null predicate | Fails | Passes |
| ISO date range | Fails | Passes |
| Fractional threshold immediately below Int64 maximum | Fails | Passes |
| Legacy text matching | Passes | Passes |
| Legacy condition DFM round trip | Fails | Passes |

The first four demonstrate new typed capability, not four claims of regressions
in the original text-only contract. The last reproduces lost DFM metadata.
This checkpoint is immediately before batch 11, not original HEAD. The evidence
contains the identical probe/helper, isolated runner/project, prior changed-source
overlay and hashes for all checkpoint source files.

A separate development checkpoint of the new evaluator reproduces two failures
for pre-epoch within-day comparisons, one per native container. The same 71-case
fixture passes after chronological normalization. Its prior evaluator and test
hash are retained separately; this is not the completed batch 10 comparison.

## Verification

Delphi 12 / compiler 36.0, tests/Verify-FinancialSafety.ps1:

| Configuration | Discovered | Passed | Existing ignores | Formatting cases passed | Actual Firebird cases |
| --- | ---: | ---: | ---: | ---: | ---: |
| Win32 Debug | 990 | 988 | 2 | 71 | 23 |
| Win32 Release | 990 | 988 | 2 | 71 | 23 |
| Win64 Debug | 990 | 988 | 2 | 71 | 23 |
| Win64 Release | 990 | 988 | 2 | 71 | 23 |

Zero final failures/errors. All 20 rebuilds pass: four test executables, twelve
runtime/FireDAC/design packages, two benchmarks and two arithmetic probes. The
verifier hashes source/package/test inputs, checks that they remain unchanged,
and restores tracked generated resources. Current inputs match the final manifest.
An actual Delphi 10.3 compiler was not exercised.

The 65 new API/renderer tests plus six compatibility cases cover native CDS and
FDMemTable values, wide integer extrema/fractional thresholds, mixed-scale deep
decimals, native Currency, approximate floats, date/time/timestamp fractions,
pre-epoch ordering, invalid/reversed/null operands, locale independence, native
integer classes, Boolean/text semantics, cross-field/missing fields, first-match
order, custom accessor rejection, lazy memo reads, callback ordering/lifetime/
exceptions, edit-buffer/bookmark preservation, independent copies and DFM/JSON/
layout round trips. Existing financial/provider/scope/incremental/controller
regressions also pass in every final configuration.

Evidence: [batch11](evidence/review-completion/batch11/) contains the final matrix,
comparison.json, the matched before checkpoint and pre-epoch development evidence.
The next feature stage is multi-level row grouping and group subtotal rows.
Remaining professional features and final release verification are still open.
