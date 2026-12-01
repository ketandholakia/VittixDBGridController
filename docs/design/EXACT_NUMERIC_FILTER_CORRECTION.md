# Exact Numeric Filter Correction — Preparation

This document prepares a later filter-correctness checkpoint. It does not authorize
production semantic changes to filter evaluation.

## Affected areas

- Numeric relational operators and `Between` on `ftLargeint`, `ftCurrency`,
  `ftBCD` and `ftFMTBcd`.
- Numeric equality currently uses display text and locale formatting.
- LargeInt values beyond 2^53.
- Currency values at or near scaled Int64 limits.
- BCD/FMTBCD scale alignment and invalid representations.
- Local/provider filter parity.

## Source and operand policy

LargeInt values require exact typed access. Currency requires explicit scaled
units or native BCD source policy; `ftCurrency` alone is not evidence of exact
input retention. BCD/FMTBCD operands require lossless TBcd parsing and strict
header/scale validation. Display-text equality must remain a legacy compatibility
route until explicitly migrated.

## Compatibility

Recommended approach:

1. Keep legacy numeric filter semantics by default.
2. Add a separately opt-in exact filter numeric mode.
3. Do not link exact filter mode automatically to exact aggregation mode.
4. Preserve locale display equality unless a migration explicitly replaces it.
5. Compare exact local and provider results before enabling server parity.

## Required regressions

- LargeInt identities at and beyond 2^53.
- Currency boundary scaled units.
- Mixed BCD scales and negative values.
- Invalid TBcd headers and special flags.
- Display-format equality unchanged under legacy mode.
- Local and provider differential results.

