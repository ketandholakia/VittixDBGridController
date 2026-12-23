# B9 financial migration proposal — owner decision required

## Current review completion update

The user's 2026-12-01 full-completion direction supersedes the historical approval
restriction below. Batches 1–6 implement checked client/selection/server legacy
arithmetic, default native client/SQL relations, native footer formatting and
atomic server publication/recovery. Backend floating decimal projections reject;
raw legacy provider values retain SQL semantics, with classified exact direct
results available separately. These are deliberate corrections to unsafe behavior,
preserving published defaults, enum ordinals and public record layouts. The full
tracker and batch audits hold current evidence and remaining scope. Historical
observations/proposals below are retained; they are not current implementation
status or release clearance.

**B9-A update:** Owner-approved safety corrections supersede the historical
proposal status for FIN-008, FIN-018 and FIN-019 below. Conservative custom/derived
source admission is enforced, and FIN-021 explicit decimal AVG rounding is fixed.
See [the B9-A implementation report](../audits/PHASE_3_B9A_FINANCIAL_SAFETY_IMPLEMENTATION.md).
Legacy arithmetic/default migration remains unapproved and financial production
release remains NO-GO. No B9-B/B9-C/B9-D or Checkpoint C work is authorized.

Investigation baseline: `cf5ede9`, 2026-12-01. This document proposes behavior;
none of the corrections below is implemented by B9. Production source, defaults,
published properties, DFM/layout schemas and provider routing remain unchanged.
The complete classification ledger, including unsupported features that are not
defects, is in [the B9 gate](../audits/PHASE_3_B9_FINANCIAL_CORRECTNESS_GATE.md).

## Confirmed component defects and source risks

All numeric expectations below are independent decimal strings or integer
arithmetic, not values read back through the accessor under investigation.
`all.json` records runtime classes, Variant subtypes, footer projections,
architecture-specific observations and exact-mode mitigation separately.

Source identifiers used in the cards resolve to these exact files:

| Identifier | Repository source file |
|---|---|
| Aggregation.Engine | `source/Vittix.DBGrid.Aggregation.Engine.pas` |
| ColumnInfo | `source/Vittix.DBGrid.ColumnInfo.pas` |
| Filter.Engine | `source/Vittix.DBGrid.Filter.Engine.pas` |
| Exact.Aggregation | `source/Vittix.DBGrid.Exact.Aggregation.pas` |
| Provider | `source/Vittix.DBGrid.Provider.pas` |
| Provider.FireDAC | `source/Vittix.DBGrid.Provider.FireDAC.pas` |
| Controller | `source/Vittix.DBGrid.Controller.pas` |

### FIN-001 — unchecked legacy integral accumulation

- Source: `source/Vittix.DBGrid.Aggregation.Engine.pas`, `AggregateField`, integer
  branch; `source/Vittix.DBGrid.ColumnInfo.pas`, `TVittixAggregation.GetValue`.
- Types/operations/mode: all supported integral fields, SUM/AVG, legacy. MIN/MAX
  perform unnecessary SUM work too, but their independent extrema remain correct
  for the reproduced case; do not claim demonstrated MIN/MAX corruption.
- Reproduce: stored LargeInt values `9223372036854775807` and `1`.
  Expected SUM `9223372036854775808`, AVG `4611686018427387904`. Observed SUM
  `-9223372036854775808` and negative AVG on both architectures/containers.
- Severity: critical silent wrong result; production-release and C blocker.
  Mitigation: native exact aggregation promotes the SUM and returns both answers
  correctly. This does not fix legacy mode.
- Proposed correction: check before addition; reject overflow and invalidate
  publication. Avoid SUM for a MIN/MAX-only request. Preserve successful legacy
  Variant types (`varInt64` SUM; existing floating AVG) unless separately approved.
  Raising/invalidating instead of wrapping is observable and needs approval.
- Required regressions: signed extrema, overflow on either sign, cancellation,
  AVG dependent on overflowing SUM, independent MIN/MAX, abort/recovery, footer
  status and direct/public-record access. No DFM/layout change is necessary.

### FIN-002 — legacy Currency accumulation overflow

- Source: `Aggregation.Engine.AggregateField`, `ftCurrency`; `ColumnInfo.GetValue`.
- Type/operation/mode: retained four-place Currency values, SUM/AVG, legacy.
- Reproduce: `500000000000000 + 500000000000000`. Each input is representable;
  expected SUM `1000000000000000`, outside Currency capacity. Observed Win32
  `-922337203685477.5808`; Win64 `-844674407370955.1616`. Both containers reproduce
  the architecture difference. There is no explicit safe overflow rejection.
- Severity: critical silent wrong result; release/C blocker. Exact arithmetic
  promotes these retained inputs and returns the expected sum.
- Proposed correction: checked scaled-Int64 addition before mutation; no unchecked
  Currency expression at the boundary. Prefer explicit invalid/overflow status
  over a new Double fallback. Preserve `varCurrency` for successful legacy results;
  invalidation/exception/footer changes require owner approval. No schema change.
- Regressions: both signed limits, individually retained inputs, SUM/AVG, source
  loss separate from accumulator overflow, Win32/Win64 and recovery.

### FIN-003 — per-record high-scale decimal quantization

- Source: `Aggregation.Engine.AggregateField`, `ftBCD/ftFMTBcd` Currency branch.
- Type/operations/mode: native high-scale decimals; SUM/AVG/MIN/MAX, legacy.
- Reproduce: `1.00000001 + 0.00000001`. Expected `1.00000002`; observed Currency
  `1` in both containers/architectures. Precision is lost before accumulation.
- Severity: critical financial wrong result; release/C blocker. Native exact BCD
  aggregation returns `1.00000002` for this fixture.
- Proposed correction: checked legacy policy rejects source scales/values that
  cannot retain the successful legacy representation; do not round them silently.
  Alternatively promote to exact TBcd, which changes result Variant subtype and
  formatting and needs a separate migration decision. `varCurrency` remains for
  safe four-place results under the recommended checked policy.
- Regressions: 4/6/8/28-place values, signed mixed scales, low-digit extrema,
  quantization that changes only MIN/MAX, null/empty, footer and application hooks.
  DFM/layout unchanged; applications depending on rounding need explicit migration.

### FIN-004 — approximate fallback for exact decimal sources

- Source: `Aggregation.Engine.AggregateField`, `BCDAsFloat/BCDConverted` path.
- Types/operations/mode: BCD/FMTBCD beyond Currency capacity; legacy numeric
  aggregates. The branch tests capacity through Double and then demotes to Double.
- Reproduce: `9007199254740993.00000001 + 1`. Expected
  `9007199254740994.00000001`; observed an approximate `varDouble`, losing decimal
  digits. Exact fixed-eight observed projections are retained in the JSON.
- Severity: critical wrong-result/representation defect for exact financial
  sources; release/C blocker. Native exact aggregation preserves the expectation.
- Proposal: checked policy explicitly rejects approximate demotion for exact source
  types. A future exact policy promotes to bounded TBcd. Successful legacy subtype
  preservation is possible only inside its declared safe domain; replacement of
  `varDouble` results outside that domain is observable. No persisted-schema change.
- Regressions: capacity guard near boundaries, promotion before mutation, mixed
  scales/signs, representation flags, result precision and Variant subtype.

### FIN-005 — floating-backed Currency source/accessor loss

- Source boundary: `TCurrencyField.AsCurrency/AsFloat` in ClientDataSet and
  TFDMemTable; consumed by both `Aggregation.Engine.AggregateField` and
  `AggregateExactField`. This is a dataset/accessor limitation, not proof of an
  inexact checked Currency accumulator.
- Reproduce: supply `549755813888.0003`; read `549755813888.0002`. Supply either
  `922337203685477.5806` or `.5807`; both read as `-922337203685477.5808`. Both
  architectures/containers exhibit the near-limit failure. A successful small
  `1.2345` round trip does not establish a universal source contract.
- Expected: retain supplied scaled units or reject the source. Severity: critical
  source-integrity risk; financial use of this source is release-blocked. C needs
  an explicit trustworthy-source scope, not automatic support for this field type.
- Mitigation: native TBCDField/TFMTBCDField round trips retain the tested four-place
  inputs, including the near-limit values. B8 exact filtering rejects Currency.
- Proposal: keep rejection without an authoritative source contract. An optional
  adapter could supply original native BCD/scaled units and validate bounds; the
  accessor cannot reconstruct lost input. Any support requires dataset/driver/
  rounding-contract evidence and independent original-value tests, not AsCurrency
  round-trip validation against itself. Do not alter application field definitions.
- Regressions: adjacent four-place values at increasing magnitudes, both signs,
  actual field class/storage/accessor, original scaled-unit oracle and provider.

### FIN-006 — legacy integral filter identities

- Source: `source/Vittix.DBGrid.Filter.Engine.pas`, `TryGetFieldNumeric`,
  `MatchCompiled`; the legacy SQL builder's `BuildCondition/ParseNeedleNumber`
  also compiles numbers through Double and needs migration coverage.
- Type/operators/mode: LargeInt, six numeric relations/ranges, legacy.
- Reproduce locally: values `9007199254740992`, `9007199254740993`; filter
  `>9007199254740992`. Expected ID `2`; observed no accepted IDs in both containers
  and architectures. Server accepted-ID coverage of the existing legacy builder
  is not inferred from the separate exact-binding feasibility prototype.
- Severity: critical wrong selected financial scope; release/C blocker. B8 exact
  stored-field filtering selects ID `2` correctly.
- Proposal: keep explicit compatibility mode only with a separately approved safe
  default/migration. Native exact relations cannot preserve incorrect identities.
  Raising for unsafe legacy numeric fields is an alternative checked-policy change.
  No Variant result applies to filtering; selection, exceptions and totals change.
- Regressions: signed 2^53 neighbors, extrema, fractional/outside-Int64 operands,
  all operators, AND/OR/null/ranges, local/server identities and dependent totals.

### FIN-007 — legacy decimal filter identities

- Source: `Filter.Engine.TryGetFieldNumeric/MatchCompiled`; legacy SQL numeric
  operand compilation has the same precision risk and needs its own regressions.
- Types/operators/mode: BCD/FMTBCD, numeric relations/ranges, legacy.
- Reproduce: values `9007199254740992.00000001` and
  `9007199254740992.00000002`, filter `>9007199254740992.00000001`.
  Expected ID `2`; observed none. B8 exact mode selects ID `2`.
- Severity: critical wrong selected scope; release/C blocker. Correcting selection
  is observable; preserving display equality is a separate requirement.
- Proposal: approved exact numeric migration or explicit unsafe-operation rejection;
  no silent reinterpretation of persisted predicates, no DFM/layout changes.
- Regressions: supported native sources, scale differences, signed low digits,
  all six operators, equality compatibility and independently expected totals.

### FIN-008 — exact Currency result trust gap

**B9-A: CLOSED for exact admission.** Floating-backed Currency numeric aggregates
publish Unsupported; they do not read AsCurrency and claim exact provenance.
Count remains a nullness count. Positive/negative boundary fixtures in both
datasets recover through native stored FMTBCD. This does not repair FIN-005
source retention, nor authorize a trusted custom adapter.

- Source: `Aggregation.Engine.AggregateExactField`, `ftCurrency` calls
  `Acc.AddCurrency(AField.AsCurrency)`; `Exact.Aggregation.AddCurrency/Finish`.
- Type/operation/mode: floating-backed Currency aggregates, exact mode.
- Reproduce FIN-005's max input in a one-row exact SUM. Expected source rejection
  or `922337203685477.5807`; observed `veasValid` (ordinal 1),
  `-922337203685477.5808`. The arithmetic is exact for the already-wrong accessor
  value; the status does not establish original-source fidelity.
- Classification: confirmed source-trust gap in exact publication, caused by the
  source limitation. Critical for claimed financial exactness; exact-Currency
  release blocker and C source-contract blocker.
- Proposal: apply a validated native-source policy consistently to aggregation and
  filtering; default unproven floating-backed sources to Unsupported. Successful
  trusted Currency/TBcd results keep their types. Changing previously valid status
  to Unsupported changes footer/results and requires approval, not a schema edit.
- Regressions: positive/negative adjacent values, source already corrupted before
  engine access, safe adapter inputs and unsupported recovery on all datasets.

### FIN-018 — stale valid exact results after aborted scan

**B9-A: CLOSED.** Failed application/source/navigation/bookmark-restoration scans
leave Invalid/Null, including reentrant getters and footer text; controls and
caller disable depth balance. Completed generations publish atomically. Provider
publication rebuilds current columns and leaves missing entries Unsupported.
Exact provider SQL exceptions invalidate, propagate and remain dirty for retry.
Independent regressions and actual Firebird recovery are recorded in B9-A.

- Source: `Aggregation.Engine.RecalculateExact`, `Clear`, `GetExactAggregation`.
- Types/operations/mode: all exact aggregate sources and operations; reproduced
  with stored LargeInt SUM, independent of the B8 filter-error latch.
- Reproduce: exact SUM of `1,2` publishes `3`; replace OnAcceptRecord with a callback
  raising EInvalidOp and recalculate. The exception surfaces and controls balance,
  but GetExactAggregation still reports `veasValid; value=3` for the failed scan.
- Expected: no current valid result after failure. Critical exact-publication
  defect; release/C blocker. Catching the exception alone does not clear footer
  or direct getter state. B8's specific filter invalidation does not cover it.
- Proposal: invalidate publication before scanning and on all exceptional exits;
  publish an entire completed generation atomically. Keep prior values only with
  an explicit stale designation, not veasValid. Preserve exception propagation and
  controls/bookmarks. No successful Variant subtype or DFM/layout change needed.
- Regressions: fail before first/middle/last row, source/application/provider
  exceptions, dataset replacement/close, changed aggregate columns, direct getters,
  footer, successful recovery and publication generation consistency.

### FIN-019 — exact FireDAC decimal AVG/count mapping

**B9-A: CLOSED.** Every supported mapped accumulator receives the actual server
non-null/null counts before Finish. AVG normalizes SUM/count; the controller
applies its explicit scale. Widened native BCD integer sums are retained. Signed
decimal, approximate, all-null/empty, SQL error and recovery fixtures execute
against actual Firebird on both architectures/configurations.

- Source: `source/Vittix.DBGrid.Provider.FireDAC.pas`, `FetchExactAggregates`.
  Integer mapping calls `SetCounts`; decimal/Currency/approximate branches add one
  aggregate value without restoring the server's actual row/null counts.
- Types/operations/mode: confirmed native decimal exact SUM/AVG/MIN/MAX metadata;
  other branches require coverage. Exact COUNT's special branch is correct here.
- Reproduce via current production provider over isolated Firebird: values
  `1.123456,1.123457,NULL`, selected IDs `2,3,4`. Expected AVG `1.1234565`,
  non-null count 2/null count 1. Observed AVG `2.246913`, counts 1/0. SUM/MIN/MAX
  values are correct in the fixture but their published counts are also 1/0.
- Classification/severity: confirmed component mapping defect, not native Firebird
  AVG rounding. Critical exact-server aggregate release/C blocker. Test-only
  normalized SUM/COUNT produces the correct AVG.
- Proposal: preserve actual server counts for every supported mapped accumulator
  and use the approved local AVG scale/rounding policy. Preserve successful result
  Variant kinds, fix wrong values/metadata, keep explicit Unsupported mappings.
  No published property/schema change required; application results improve
  observably and require approval under the B9 investigation-only gate.
- Regressions: two-or-more non-null decimal/Currency rows, nulls, all-null/empty,
  all operations, signed high-scale values, widened integer SUM, explicit AVG scale,
  matching independent IDs and values, unsupported types and provider failures.

### FIN-021 - explicit exact decimal AVG scale ignored

- Newly confirmed in B9-A: decimal Finish applied a minimum scale of eight even
  when the caller explicitly requested scale zero. SUM 5/count 2 returned 2.5
  rather than half-even 2; 7/2 returned 3.5 rather than 4; negative ties also failed.
- **CLOSED B9-A:** apply the minimum-eight policy only to the default (-1) scale;
  honor explicit 0..28. Independent signed regressions fail before/pass after.
  Integer/Currency scale policies and successful result Variant kinds are retained.

## Application source guidance

| Dataset / field-accessor combination | Actual B9 evidence | Financial policy |
|---|---|---|
| ClientDataSet / TCurrencyField.AsCurrency | Small fixture matches; adjacent high-magnitude values lose digits or change sign | B9-A rejects exact numeric arithmetic/relations; Count is nullness only |
| TFDMemTable / TCurrencyField.AsCurrency | Same loss cases | B9-A rejects exact numeric arithmetic/relations; use verified native BCD |
| ClientDataSet / native TBCDField.AsBCD and TFMTBCDField.AsBCD | Tested four-place values, including near Currency limits, retain original digits | Use native access and validate actual representation; respect dataset capacity |
| TFDMemTable / native TBCDField.AsBCD and TFMTBCDField.AsBCD | Tested four-place values retain digits; native 38-digit FMTBCD fixture retained | Prefer native exact access inside validated bounds |
| Firebird TFDQuery / native BCD/FMTBCD access | Local exact identities and server mapped decimal values distinguish low digits and high-precision values | Inspect actual mapping; use native access, not AsCurrency/AsFloat coercion |
| Any custom/derived source | Some fixtures consistent; others unavailable or intentionally volatile | B9-A rejects unproven numeric arithmetic/relations; no custom adapter approved |

The experiments do not establish a universal safe floating-backed Currency
subdomain. A finite set of successful small round trips cannot prove provenance,
driver rounding, rounding-mode assumptions or all values in a numerical interval.
An approved restricted adapter would need authoritative original scaled units and
an independently verified conversion contract. B9 does not claim TFDQuery's every
possible forced Currency field mapping is verified. Prefer actual native BCD
metadata/accessors and reject unproven mappings. No application database or field
definition was modified to obtain this recommendation.

## Owner migration decision matrix

| Alternative | Successful existing results | Unsafe cases | Variant/exception/footer impact | Recommendation |
|---|---|---|---|---|
| A: legacy overflow detection only | Preserve existing success types and normal results | Detect Int64/Currency overflow; reject publication | New exception/invalid footer at overflow; precision loss remains | Minimum urgent safety patch, insufficient financial closure |
| B: checked legacy policy | Preserve success inside a declared lossless legacy domain | Reject overflow, unsafe scale/source and approximate demotion | New invalid/unsupported results; normal varInt64/varCurrency types retained | Recommended transition, with explicit owner decision on default |
| C: exact default in a future major release | Mathematically correct supported values/identities | Explicit source/backend rejection; checked bounded arithmetic | BCD Variants, changed AVG scale, new errors/footers and selection | Recommended long-term default after compatibility migration |
| D: explicitly selected compatibility mode | Preserve historical behavior when deliberately requested | Wrong-result risk remains visible and release policy must constrain financial use | Existing results/types remain; needs clear support boundary | Retain only as explicit compatibility escape hatch, not silent financial default |

Adding an opt-in checked mode alone does not close a wrong-result defect in the
shipped default. The owner must choose a safe default for a corrective release,
or constrain/delay the financial release until migration is complete. Do not
relabel documented silent wraparound as acceptable.

Proposed additive API, subject to approval: a public, non-published arithmetic
policy and result-status accessor. Keep the existing public TVittixAggregation
record layout and GetAggregation signature. The record's public fields can be
modified directly by applications; checked engine policy cannot silently make
arbitrary external arithmetic safe. Footer code must consult status before values.
No DFM/layout or saved-filter version change is needed for a non-published policy;
changing defaults and numeric semantics still requires migration documentation.

## Migration guidance and sequence

1. Fix exact failed-scan publication and provider count/AVG normalization first.
2. Adopt a source trust policy shared by filtering and aggregation. Prefer native
   validated BCD/FMTBCD money/rates; retain floating-backed Currency rejection
   unless an authoritative adapter supplies original units. Source field type
   alone cannot prove an input was retained.
3. Approve checked legacy overflow/precision behavior and its default. Characterize
   successful Variant subtypes and application/footer hooks before rollout.
4. Consider the measured native integral optimization, then a separately guarded
   exact server-filter capability. Do not ship the slower scaled fallback merely
   because it is a plausible optimization.
5. For financial applications, enable both exact modes independently on trustworthy
   stored sources; use explicit client routing today. Keep textual equality and
   saved predicates unchanged. Servers/sources without proven capability reject.
6. Plan a major-release default transition after representation audits, source and
   backend capability tests, exception handling and UI latency measurement.

Production release blockers and C blockers are distinct from unsupported features.
Exact server filtering, derived fields, Win64 client availability and broader
backend coverage must be scoped/accepted explicitly; they are not all component
defects. Checkpoint C remains unauthorized regardless of proposal readiness.
