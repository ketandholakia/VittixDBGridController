# User-defined summary expressions

Set a column's SummaryExpression to calculate a scalar footer formula. A nonempty
expression takes precedence over that column's AggregationType. The source field
is not changed and no calculated dataset field is created.

```pascal
Info := Grid.ColumnInfo.FindByFieldName('Amount');
Info.SummaryExpression := 'SUM([Qty] * [Price])';
Info.DisplayFormat := '#,##0.0000';
Grid.Controller.Refresh;

// Weighted mean, rounded at the configured division scale:
Info.SummaryExpression := 'SUM([Qty] * [Price]) / SUM([Qty])';
Grid.Controller.ExactAvgOutputScale := 8;
Grid.Controller.Refresh;

Result := Grid.Controller.AggregationEngine.GetExactAggregation(Info);
ErrorText := Grid.Controller.AggregationEngine.GetSummaryError(Info);
```

An empty string disables the expression. Choosing a built-in aggregation or
clearing the footer through its existing menu removes the expression. Formatting
uses metadata DisplayFormat when supplied and otherwise preserves invariant native
decimal digits. OnFormatAggregation still receives the typed value and Info;
Info.SummaryExpression identifies formula mode without adding enum ordinals.

## Grammar

- Numeric constants with an optional decimal point, unary +/-, parentheses and
  binary +, -, *, /, with ordinary precedence and left associativity.
- SUM, AVG, MIN, MAX and COUNT over a numeric row expression; COUNT(*) counts rows.
- Bare ASCII field identifiers or bracketed field names, including spaces/Unicode.
  Bracketed names cannot contain a closing bracket. Field names refer to stored
  source fields, not another column's summary value.
- Aggregate names are case-insensitive. Whitespace is ignored between tokens.

Examples: `SUM(Price)-SUM(Cost)`, `SUM(Qty*Price)`, `AVG(Qty)`,
`COUNT([Customer Name])`, and `SUM(Net)/COUNT(*)`.

Fields are permitted only inside aggregates. Nested aggregates, strings, scientific
notation, grouping/currency separators, SQL, scripts, assignments, user-code calls,
conditional functions and cross-summary dependency graphs are unsupported. COUNT
of a direct field reads only nullness and can count native stored text/blob fields;
COUNT of an arithmetic expression counts its non-null numeric results.

Input is capped at 4096 characters, 512 AST nodes, 32 primary-expression nesting
levels and 32 aggregate calls per formula. Invalid syntax produces an Invalid
value result and a diagnostic through GetSummaryError rather than executing text.

## Numeric and null semantics

Expressions use bounded decimal arithmetic independently of the ordinary engine's
Legacy/Exact numeric mode. Admitted arithmetic inputs are trusted native stored
integer classes, Currency and BCD/FMTBCD. Calculated/lookup fields, derived/custom
numeric getters, approximate float fields and implicit string-to-number conversion
are unsupported. Native getter values are the input contract; precision already
lost by a backend or dataset cannot be recovered here.

Arithmetic represents a signed decimal coefficient and scale in strings. Addition,
subtraction, multiplication, comparison and division do not pass integer/Currency/
BCD digits through Double or normalize mixed scales with RTL BCD arithmetic.
Each nonzero intermediate and final value must fit 63 coefficient digits and at
most 28 fractional places after removing redundant zeros. Unrepresentable exact
products and oversized sums are Overflow, even if a later algebraic cancellation
could have reduced them. AVG also requires its accumulated sum to fit the domain.

Division and AVG round half away from zero to ExactAvgOutputScale. Its default -1
means eight fractional places for formulas; explicit 0–28 values override this.
Row-level divisions round when evaluated, before an enclosing aggregate. Other
arithmetic is exact and rejects precision loss. Trailing zero removal affects
canonical storage/text, not the value; use DisplayFormat for fixed display places.

Nulls propagate through scalar arithmetic. SUM/AVG/MIN/MAX ignore null row values
and return empty/null when there are no non-null inputs. COUNT(*) includes null
rows; COUNT(field/expression) excludes nulls and returns zero for an empty group.
Division by a non-null zero denominator is Invalid value. MIN/MAX retain native
candidates without computing unrelated sums. Result count metadata is zero for
scalar formulas; use COUNT explicitly when a count is needed.

Results use TVittixExactAggregateResult with a decimal variant when valid. Invalid,
Unsupported, Overflow and empty results contain Null. The footer labels the first
three explicitly; empty results use the existing empty/footer-text behavior.
GetSummaryError supplies compilation/read/arithmetic diagnostics. Per-column
formula errors do not prevent independent columns from calculating. A traversal,
restoration or mapping exception prevents formula publication for that calculation.

## Scope, caching and integration

Programs are compiled/bound once per calculation. All active formulas observe the
same accepted records as ordinary aggregates during the existing scan. Ordinary
aggregates and multiple formulas do not each trigger their own source scan.
Expressions disable incremental delta reuse for that engine; refresh uses the
full-scan fallback and retains native pending-mutation guards. Decimal/AST limits
bound per-formula work, not dataset row count. No runtime speedup is claimed.

Default client mode uses the current admitted live view and existing filter
predicates. Explicit current-page, selected, filtered-local and entire-local
scopes use the existing scope acquisition contract. Original expression source
fields are validated before materialization, so a custom getter cannot become
trusted merely by being copied into a native snapshot. Source/callback events must
honor the existing read-only scan contract.

When any formula is configured, the footer uses its configured aggregation scope
instead of the temporary native selection-SUM overlay. This keeps a footer's
formula meaning stable when users select rows. Set AggregationScope=vdsSelectedRows
to compute formulas for checked/selected records. Scoped export footers calculate
their expressions from the exported scope. Native grouped subtotal bands also
evaluate formulas independently for each group using the same division scale.

This increment does not translate formulas into provider SQL. Default Server/Auto
aggregation or provider entire/filtered totals reject expressions rather than
silently calculating a fetched subset. Choose an explicit current-page or selected
scope for a deliberate client calculation. Entire/filtered operations on supported
local native sources remain available through the existing independent views.

Cached results are invalidated by normal clear/refresh/source lifetime handling.
Changed expression text or output scale cannot expose the previous value as a
valid result. Call the controller's Refresh after assigning metadata directly;
ordinary built-in aggregation commands already refresh it. For an active grouped
view, also call RefreshGrouping after changing formula metadata or output scale,
as with other group-summary metadata. The engine observes
dataset destruction and releases bound programs before another read.

## Persistence and boundaries

SummaryExpression copies with ColumnInfo and streams through DFM. Schema-v2 column
JSON gains an optional summaryExpression key, omitted when empty. Older layouts
load with no expression. Syntax/source errors are reported when calculation binds
the loaded formula; loading a string is not an arbitrary-code evaluation step.

This stage provides the bounded expression language and runtime/design metadata
entry point. A dedicated runtime formula editor, SQL pushdown, approximate-number
formulas, conditional functions, cross-summary references, incremental expression
deltas and general scripting remain separate work. Rebuild dependent packages;
published additions do not promise binary-layout compatibility.
