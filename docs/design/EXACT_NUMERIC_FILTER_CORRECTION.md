# Exact numeric filtering — B8 contract

## Current review completion update

Native stored integral/BCD/FMTBCD relations and ranges now use exact native
operands and values in **both** numeric modes. `vfnLegacy` remains the enum/default
configuration value, but no longer selects floating arithmetic for these trusted
native sources. Invalid native operands explicitly fail. Equality/text operators
retain display semantics. Explicit `vfnExact` still additionally rejects Currency,
unproven custom/derived numeric fields and unknown fields; default legacy custom/
derived/floating behavior is outside the exact source contract. The historical
B8 contract below documents its original opt-in stage. See the review completion
tracker and batch 4 audit for current tests and migration details.

Server integral rewrites and bounded native decimal metadata/binding are
implemented through the existing provider route and verified on actual Firebird 5.
Explicit exact controller routing remains client-only
until its provider capability and error-scope contract are verified.

B8 supersedes this document's former preparation-only restriction. The owner
gate explicitly authorizes an additive exact filtering API. Earlier Checkpoint B
statements about an unchanged compiled-condition layout describe that checkpoint,
not B8. Rebuild dependent packages for the additive compiled-condition fields.
No persisted filter, published property, DFM schema or operator ordinal changes.

## API and scope

```pascal
uses Vittix.DBGrid.Filter.Engine, Vittix.DBGrid.Exact.Aggregation;

Grid.FilterMode := vcmClient;
Grid.Controller.FilterNumericMode := vfnExact;
// Independently configurable; neither mode enables the other.
Grid.Controller.AggregationNumericMode := vanExact;
```

`TVittixFilterNumericMode = (vfnLegacy, vfnExact)` defaults to `vfnLegacy`.
The controller property is public, not published. Standalone engines expose
`NumericMode`. Changing mode recompiles/reapplies an active predicate. Controller
changes refresh aggregation through its existing dirty/refresh path. Dataset
replacement/reopen retains the controller's configured mode.

Exact comparisons cover `vfmGreaterThan`, `vfmGreaterOrEqual`, `vfmLessThan`,
`vfmLessOrEqual`, `vfmBetween` and `vfmNotBetween` on stored integral and native
BCD fields. Equality/inequality, contains/negative contains, starts/ends, global
search and empty/null operators retain their existing display/null semantics.
Date parsing is unchanged. Approximate floating fields retain approximate
comparisons, counted separately; text/Boolean relational behavior remains legacy.

Numeric relational exactness is independent of DisplayFormat/EditFormat and
OnGetText. For example a displayed rounded `1.00` can satisfy `>1` when its native
value is `1.00000001`; `=1.00` continues to compare display text. A NULL never
matches a numeric relation, including Not Between. Ranges use inclusive endpoints;
reversed endpoints are not normalized: Between matches nothing and Not Between
matches every non-null comparable value. DSL ranges are `..low|high` and
`!..low|high`; the original expression is preserved.

## Operand grammar

Operands compile once per apply or cache rebuild, never per row. Grammar:

- Leading/trailing whitespace, optional leading `+` or `-`, decimal digits and
  the current locale decimal separator. A leading decimal separator is allowed
  (`.5` in en-US); a trailing separator without digits is rejected.
- Grouping uses only the current locale thousands separator, with an initial
  group of 1–3 digits and subsequent groups of exactly three. Ungrouped integers
  may have arbitrary length within the bound. `1,2` is invalid in en-US.
- One current locale currency string may appear at the outer beginning or end;
  edge whitespace around it is trimmed. For example `$-1,234.50` and
  `-1,234.50$` are valid in en-US. Embedded currency text/spaces are invalid.
- Leading zeros, explicit plus and signed zero are accepted. Scientific notation,
  parentheses, NaN/infinity, repeated signs, mixed locale punctuation and a
  fractional grouping separator are rejected. NBSP grouping is accepted only
  when NBSP is the configured grouping separator.
- At most 63 stored decimal digits (including the integral zero before a decimal
  point), scale at most 28. Each range endpoint obeys the same grammar.

Validated digits are packed into the existing TBcd representation and checked
with B7's `TryValidateExactBcd`. This avoids RTL `StrToBcd` normalization of a
63-digit integer into a precision-64 header. There is no floating or generic
numeric Variant conversion. Unsupported syntax is an error, not a text fallback
for supported exact numeric fields.

## Source policy and comparison

Stored SmallInt, Integer, Word, LongWord, AutoInc, ShortInt, Byte and LargeInt use
`AsLargeInt`, then lossless invariant integer text to TBcd. LongWord's unsigned
maximum remains within Int64. Fractional and outside-Int64 operands stay decimal;
they are never truncated to the field's integral type.

BCD/FMTBCD use B7's native `TryGetFieldBcd`, validating the actual precision
header, scale, special flags, all digit nibbles and unused storage. Domain:
finite TBcd, precision 1–63, scale 0–28. `BcdCompare` performs the comparison;
conversion or arithmetic/alignment failures invalidate the filter explicitly.
Source validation occurs at evaluation, including lazy dataset filtering.

Floating-backed TCurrencyField is explicitly unsupported. Use native validated
BCD/FMTBCD for four-place money. `ftCurrency` alone cannot prove source exactness.
Calculated, internal-calculated and lookup numeric fields are rejected for exact
relations: ClientDataSet does not consistently expose their values during
dsFilter. Their existing equality/text behavior remains available. No approximate
source is relabeled exact. A dataset that has already rounded a decimal cannot
have its original digits reconstructed by filtering.

## Errors, publication and lifecycle

`EVittixExactFilterError` derives from the existing Exception contract. Syntax,
missing fields and unsupported representations fail compilation before hook
installation. Apply traverses the selected view under disabled controls to force
lazy source evaluation before reporting success. A failed apply detaches the
component hook and restores the application's handler/Filtered state; it does
not claim that the previous component predicate was restored. Controls are
balanced in finally blocks. A successful reapply or explicit Clear recovers.

Data-dependent errors inside dataset callbacks latch `ExactFilterError`, fire
`OnExactFilterInvalid`, and reject further callback evaluation without raising
through painting. Explicit ApplyFilter/AcceptCurrentRecord report the error.
The controller marks aggregate publication invalid, including direct engine
result/display access, so a partial or stale aggregate cannot be displayed as
current. Recovery through RefreshFiltering resets invalidity and recalculates.

The existing field watcher and cache snapshots cover field destruction,
dataset replacement/reopen, persistent-field rename, metadata/operator/operand
changes and locale changes. Display formats/OnGetText do not alter exact numeric
operands. Saved-filter/layout restoration uses the same compilation path. Empty
OR groups are dropped safely, and active groups ignore unrelated classic-column
metadata. No row mutation tracker, aggregate cache or background scan is added.

## Providers

B8 originally supported local exact filtering only. Review completion batch 7
adds the optional IVittixExactFilterProvider interface without changing any
existing interface GUID or record layout. CanApplyExactFilter is a read-only
admission step; ApplyExactFilter rechecks source metadata and applies SQL only
after the controller detaches its own local filter hook.

The FireDAC capability admits stored trusted native integer/BCD relations and
ranges plus numeric NULL tests. Integer threshold rewrites preserve fractional
and out-of-domain semantics. Decimal comparison is bounded to verified Firebird
precision/scale domains. Display-dependent operators/equality and global search,
floating/Currency relations and custom/derived fields are explicitly unsupported
in this server capability. Local exact mode remains available for its wider
existing contract. This does not claim universal backend or text collation parity.

Active application Filter expressions, saved/replaced OnFilterRecord callbacks and
OnValidateFilter refinements cannot be reproduced by the SQL scope and therefore
reject before hook detach/query mutation. Unknown providers also reject. Server
and Auto both propagate strict failures, clear/invalidate totals and never
substitute a local scan. Query close/open and hook detach cannot publish
intermediate local totals; successful RefreshFiltering clears invalidity and
allows the admitted server scope to supply aggregates. A failed query may require
restoring the connection/source before retrying; errors are not hidden.

Firebird integration compares local/server/auto identities and exact
SUM/COUNT/AVG/MIN/MAX across large integers and high-scale decimals. A native
four-place TBCDField MIN/MAX returned as varCurrency preserves its scaled units;
high-scale or floating projections are not admitted by that conversion.
SQLite integration covers native integer routing, rejected display/global
semantics, saved application filters, SQL errors, no-fallback behavior and retry.
These tests do not establish paged/unfiltered operation scope or every SQL dialect.

Evidence, performance costs, remaining legacy blockers and the default-migration
proposal are in `../audits/PHASE_3_B8_EXACT_NUMERIC_FILTER_IMPLEMENTATION.md`.
