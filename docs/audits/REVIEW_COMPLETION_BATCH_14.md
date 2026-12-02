# Review completion batch 14: user-defined summary expressions

2026-12-02, Asia/Calcutta. This stage adds bounded native decimal summary formulas
to column metadata, client/scoped totals and grouped/exported footers. The full
source review and release remain open.

## Result

ColumnInfo.SummaryExpression supports SUM/AVG/MIN/MAX/COUNT, COUNT(*), bracketed or
bare source fields, decimal constants, unary signs, parentheses and +, -, *, /.
Examples include SUM(Qty*Price), SUM(Price)-SUM(Cost), and weighted ratios. Nonempty
expressions override a column's built-in aggregation; choosing a built-in or
clearing the footer removes the formula. Metadata copies and DFM/optional schema-v2
column JSON retain the expression without changing existing enum ordinals.

Vittix.DBGrid.Summary.Expressions owns parsing, binding, aggregate state and
bounded arithmetic. It uses signed decimal coefficient strings for arithmetic and
comparison, preserving integer/Currency/BCD digits without Double or RTL mixed-scale
BCD normalization. Intermediates/results are bounded to 63 digits and 28 fractional
places. Division/AVG round half away from zero at the configured output scale;
other unrepresentable exact arithmetic reports overflow. Native approximate/custom/
calculated inputs are unsupported rather than silently coerced.

Programs compile once per calculation and observe the existing accepted-record
scan alongside ordinary aggregates. Expressions disable incremental delta reuse
while retaining the native pending-mutation guard. GetExactAggregation provides
the scalar decimal result; GetSummaryError supplies diagnostics. Invalid/Unsupported/
Overflow/empty states publish Null. Syntax/column failures remain independent;
fatal traversal/restoration/mapping failures prevent formula publication. Changed
formula text or output scale cannot expose an old valid cached number.

Explicit local/current-page/selected scopes validate original input field classes
before materialization. Group subtotal nodes evaluate their own formula programs,
and explicit export footers evaluate the exported scope. Provider Server/Auto or
provider entire/filtered totals reject expressions rather than silently calculating
an incomplete fetched subset. There is no SQL translation in this stage.

When any formula is configured, the footer retains its configured scope instead
of applying the native temporary selection-SUM overlay. Explicit selected scope
calculates formulas for checked rows. Native rendering verifies a 9.969 footer
for SUM(Qty*Price), with visible source prices at four decimal places.

See the [grammar, numeric and scope contract](../design/SUMMARY_EXPRESSIONS.md).

## Verification

Delphi 12 / compiler 36.0, tests/Verify-FinancialSafety.ps1:

| Configuration | Discovered | Passed | Existing ignores | Expression cases passed | Actual Firebird cases |
| --- | ---: | ---: | ---: | ---: | ---: |
| Win32 Debug | 1172 | 1170 | 2 | 77 | 23 |
| Win32 Release | 1172 | 1170 | 2 | 77 | 23 |
| Win64 Debug | 1172 | 1170 | 2 | 77 | 23 |
| Win64 Release | 1172 | 1170 | 2 | 77 | 23 |

Zero final failures/errors. All 20 rebuilds pass: four test executables, twelve
runtime/FD/design packages, two benchmarks and two arithmetic probes. Input hashes
remain unchanged during verification and match current files. Existing financial,
scope, paging, grouping, formatting and checkbox fixtures remain green. An actual
Delphi 10.3 compiler was not exercised.

The 77 cases include independent literal arithmetic/aggregate expectations,
precedence, signs, null/count semantics, 28-place rounding and deep native BCD
digits, 63-digit overflow, custom/float rejection, parser resource limits and
invalid tokens, shared scan counts, filtering/bookmark restoration, edit/close/
destruction, failed restore/retry, expression/scale cache invalidation, native
pending post-error state, scopes, grouped formulas, source validation before copy,
DFM/JSON copies, built-in/clear actions, export footer and native footer rendering.

A literal 18014398509481988 sum is verified beyond Double integer precision, and
two native 28-place source decimals yield the independently expected sum
24691357802469135780.2469135780246913578024691357. One scan serves simultaneous
ordinary and expression totals. The native render was inspected for footer value,
alignment and source display precision; it is not broad DPI/theme certification.

Evidence: [batch14](evidence/review-completion/batch14/) contains final XML/build
logs/manifest, verification counts/fixture hash, native rendering and the completed
batch 13 source checkpoint hashes/changed-source overlay. The new API fixture does
not compile on the previous source; no matched historical failure count or runtime
speedup is asserted.

## Remaining work

A runtime formula editor, conditional/custom functions, cross-summary dependencies,
SQL pushdown, approximate-number formulas and incremental expression deltas are
outside this bounded stage. Wider source/backend financial contracts, scalability
and release certification remain open. The next review feature is a column filter
row. Rebuild dependent packages; source/DFM additions do not promise binary-layout
compatibility.
