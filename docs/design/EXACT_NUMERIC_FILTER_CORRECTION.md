# Exact numeric filtering — B8 contract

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

B8 supports local exact filtering only. Both vcmServer and vcmAuto reject exact
filter mode explicitly, before SQL generation or client fallback. This is a
deliberate unsupported policy permitted by the owner gate; no exact server SQL
binding/parity capability is claimed for Firebird, SQLite or unknown providers.
Legacy parameterized SQL, application parameters, query/transaction ownership
and provider behavior remain unchanged. Select vcmClient explicitly to accept
the local scan. Server/auto rejection invalidates exact aggregate publication.

Isolated Firebird 5 tests verify local identities and exact SUM/COUNT/AVG/MIN/MAX,
plus rejection without SQL changes and recovery. SQLite tests verify Int64
retention beyond 2^53 and demonstrate numeric-affinity loss of high-precision
decimal literals to INTEGER/REAL. A SQLite REAL field keeps approximate semantics;
its lost digits are not recoverable. Unknown providers receive no exact server
classification.

Evidence, performance costs, remaining legacy blockers and the default-migration
proposal are in `../audits/PHASE_3_B8_EXACT_NUMERIC_FILTER_IMPLEMENTATION.md`.
