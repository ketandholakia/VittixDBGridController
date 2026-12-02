# Typed conditional formatting

Batch 11 adds opt-in field comparisons to `TVittixDBGridColumnInfo.CellConditions`.
Existing rules default to `ValueMode = vccmText` and keep their trim/case-insensitive
text behavior and locale-dependent numeric comparisons. Existing operator ordinals
0–8 are unchanged. New operators are `vccoBetween`, `vccoNotBetween`, `vccoIsNull`
and `vccoIsNotNull` (9–12).

```pascal
uses Vittix.DBGrid.ColumnInfo;

Rule := Grid.ColumnInfo.FindByFieldName('Amount').CellConditions.Add;
Rule.ValueMode := vccmTyped;
Rule.OperatorKind := vccoBetween;
Rule.Value := '1000.0001';
Rule.Value2 := '5000';
Rule.BackgroundColor := clYellow;
```

`Value` is the comparison operand or lower bound; `Value2` is the upper bound.
Ranges include both endpoints. Invalid operands, reversed bounds and unsupported
field/operator combinations never match, including `NotEquals` and `NotBetween`.
In typed mode, null values match only the explicit null predicates. Legacy text
mode retains its existing AsString behavior for nulls. Null predicates work in either
mode and do not read the field payload.

## Stored values and operand syntax

Typed numeric rules use native stored field values, independent of DisplayFormat,
OnGetText, the grid's aggregation mode and the machine's decimal separator.

| Native field | Comparison contract |
| --- | --- |
| Integer classes, including Largeint and LongWord | Exact signed/unsigned integral value against exact decimal operands; fractional thresholds are retained |
| Currency | Native AsCurrency value with four decimal places; source precision already lost by a dataset cannot be recovered |
| BCD/FMTBCD | Native BCD digits, with exact sign/magnitude/fraction comparison |
| Float/Single/Extended | Approximate Double comparison with platform RTL operand parsing |
| Date | ISO `yyyy-mm-dd` |
| Time | `HH:mm:ss[.fff]` |
| DateTime | `yyyy-mm-ddTHH:mm:ss[.fff]`; a date alone means midnight |
| SQLTimeStamp | Same ISO syntax, retaining up to nine fractional digits through native timestamp tuple comparison |
| Boolean | `true` or `false`, case-insensitive; Equals/NotEquals only |
| String/WideString/Memo/WideMemo | Existing text Equals/NotEquals/Contains/StartsWith/EndsWith semantics |

Numeric operands use an optional sign, digits and a decimal point. Surrounding
whitespace is ignored. Group separators, currency symbols, exponents, NaN and
infinity are rejected. The bounded decimal parser accepts up to 63 stored
digits and 28 fractional places; individual datasets can have smaller native
storage limits. Exact comparisons do not convert integer/BCD/Currency values to
floating point or normalize mixed scales through BcdCompare.

Dates must be valid Gregorian dates with the exact separators shown. Timezone
suffixes, offsets and more than three fractional digits on DateTime/Time are
unsupported. Timestamp fractions are compared without reducing to milliseconds.
Date/Time/DateTime comparisons use native TDateTime values with negative date
fractions normalized for chronological ordering before Delphi's epoch.

Automatic typed access is limited to the library's trusted native stored numeric
classes and the exact standard classes listed above. Derived/custom accessors,
calculated/lookup fields and unsupported types require application formatting.
Field access/operand conversion exceptions in the typed evaluator produce no
match. This does not suppress application callback exceptions.

## Rule order, cross-field rules and callbacks

The first enabled matching rule wins. `clNone` preserves the existing brush/font
color. A nonempty rule `FieldName` selects another field in the current row for
typed rules and null predicates. Missing fields do not match. For compatibility,
legacy text rules continue to compare the painted column, ignoring rule FieldName.
For example, a rule attached to an Amount column can check a typed DueDate field
against an ISO date without changing how Amount is displayed.

`OnFormatCell` on either the grid or controller runs once after declarative rules:

```pascal
procedure TForm1.FormatCell(Sender: TObject; Column: TColumn; Field: TField;
  var BackgroundColor, FontColor: TColor);
begin
  if (Field <> nil) and (Field.FieldName = 'Amount') and
     not Field.IsNull and (Field.AsCurrency < 0) then
    FontColor := clRed;
end;

// During form initialization:
Grid.OnFormatCell := FormatCell;
```

Sender is the controller facade. The callback receives the resulting rule/stripe
colors and may override them or return `clNone` to leave them unchanged. It runs
even when no rules exist. It precedes the application's OnDrawColumnCell handler
and default drawing. Its exceptions propagate through normal application handling.
Handlers are read-only painting callbacks: do not navigate/post/refresh the
dataset or destroy/rebind the grid during the call. Clearing the rule collection
inside the callback is supported because rule iteration has finished.

Selected cells and fixed/header cells skip both rules and OnFormatCell. Inactive
and empty datasets skip conditional formatting. No traversal, posting, filtering
or aggregate recalculation occurs. Disabled rules do not read payloads; legacy
text is read lazily once per cell. Typed rules evaluate their current operands on
each paint; no operand cache or performance speedup is claimed.

## Persistence and compatibility

DFM streaming now saves nonempty CellConditions. The collection setter copies
items and retains grid ownership; condition Assign copies every operand/style
field. Column destruction releases its conditions. Previously read-only collection
metadata was omitted by Delphi's DFM writer; this was reproduced with a legacy
rule before the setter correction.

Layout JSON remains schema v2. Condition objects gain optional `value2` and
`valueMode` keys; absent keys mean an empty second operand and text mode. Default
legacy JSON output retains its existing keys/values. Loading condition JSON
validates operators/modes and builds a candidate collection before replacing the
existing rules. Invalid input raises an exception and preserves the existing collection
(out-of-range operators/modes raise EConvertError). This atomicity applies to the condition collection, not every other
part of a layout load. Empty JSON text clears the conditions.

Old source and DFM enum names remain valid; typed behavior requires opting in.
Applications should rebuild dependent packages. Downgrading to an older library
cannot retain the new operator/mode semantics.
