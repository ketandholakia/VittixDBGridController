# Typed aggregation design — Checkpoint B / B7 owner gate

**B7 implementation status (2026-12-01):** production local exact mode is
additive and opt-in; the legacy public record remains unchanged. Exact
Firebird provider mapping and the full benchmark matrix remain conditional
work. Server exact replacement is deliberately bypassed in exact mode.

**Proposal only.** Production Aggregation.Engine, ColumnInfo, Controller and
Provider.FireDAC aggregation code are unchanged. The executable prototype lives
only in tests/probes; nothing in this document authorizes its production use.
Owner approval is required for the architecture, exposure and semantic decisions
in section 25. Checkpoint C is not started.

## 1. Executive summary

Recommend a private hybrid calculation core: checked Int64/scaled-Int64 for common
integer/Currency inputs, bounded TBcd promotion for exact decimals and larger sums,
and Double only for approximate floating fields. Publish nothing until a complete
scan succeeds. Keep the legacy mode and its public record unchanged initially;
introduce a separately approved, opt-in exact-result contract rather than silently
changing Variant subtypes or pretending the current record can hold arbitrary
exact decimals. Exactness of input, accumulation, returned value and displayed text
are separate obligations.

## 2. Existing implementation

`source/Vittix.DBGrid.Aggregation.Engine.pas`, AggregateField/Recalculate:

- Integer-like fields read AsLargeInt and add to SumInt: Int64. Addition is not
  explicitly checked; MIN/MAX also perform the otherwise-unused SUM work.
- Currency reads AsCurrency and accumulates Currency, a signed scaled Int64 with
  four decimals. No explicit widened accumulator exists.
- BCD/FMTBCD first read AsFloat for range checks, then AsCurrency while the value
  and a Double-computed running range check appear to fit. Higher scale is rounded
  per record to four decimals. BCDAsFloat changes the representation to Double;
  BCDConverted folds the previous Currency sum once. This cannot guarantee exact
  high-scale decimals or correct capacity detection at boundaries.
- Float/Single/Extended read AsFloat and sum in Double. Count/NullCount are Integer.
- Null fields increment NullCount and bypass AggregateField. Count is non-null
  count, not total rows. Local accumulators publish after the scan completes.

`TVittixAggregation.GetValue` in ColumnInfo selects float, BCD-as-Currency,
Currency, integer, date and string branches. AVG divides the corresponding sum
by Count. Currency AVG returns varCurrency rounded to four places. Integer AVG
returns floating arithmetic. Display formatting happens later and does not repair
lost numeric information.

## 3. Confirmed precision limitations

Executable `known-defect` observations in prototype-Win32-Release.json:

- AsLargeInt 9007199254740993 becomes AsFloat 9007199254740992 in the existing
  filter numeric conversion. Exact filter comparisons at that boundary remain
  deferred; Checkpoint B elides only unused formatting on that legacy branch.
- A production FMTBCD SUM of 1.00000001 returns Currency 1, subtype 6.
- A production Int64 SUM of MaxInt64 + 1 wraps to -9223372036854775808 in the
  measured Release build. This is not a proposed overflow policy.
- VCL TCurrencyField derives from TFloatField; inherited TField.GetAsCurrency and
  SetAsCurrency route through GetAsFloat/SetAsFloat. The probe assigns scaled units
  9223372036854775806 and 9223372036854775807 to a ClientDataSet Currency field;
  both read back as -922337203685477.5808 through AsCurrency on the measured Win32
  path. AsFloat used by filtering accepts both near-limit records. This is input/
  accessor loss, not evidence that a checked Currency accumulator itself is inexact.
  The independent oracle is derived from the assigned scaled integers (only ID 1
  should match), not from reading that lossy accessor back.
- Empty production COUNT returns Null. Currency AVG 0.0004/3 returns 0.0001,
  varCurrency (6), not an unlimited-precision quotient.

No newly displayed digits are used as evidence of exactness. The retained probe
records these as existing defects/semantics, not successful exact calculations.

## 4. Existing public behavior

TVittixAggregation is a public record with public accumulator fields, managed
string state and GetValue. ColumnInfo exposes Aggregation, and callers can copy
or directly modify the record. Engine GetAggregation/GetAggregationDisplayText,
footer formatting and OnFormatAggregation observe Variant values. Provider result
records contain Value: Variant and Integer counts. Existing layouts/DFMs store
configuration, not accumulator state.

The old branches and their Variant types are observable application contracts,
including four-place Currency AVG and Null COUNT on empty/all-null input. Changing
those defaults requires an explicit migration decision.

## 5. Arithmetic alternatives evaluated

| Alternative | Exact domain | Strength / limitation |
| --- | --- | --- |
| Checked scaled Int64 | 18 decimal scale positions in the prototype, subject to Int64 units range | Fast, inline, reversible until checked capacity; alignment can overflow before addition. Promotion must occur before mutation. |
| Data.FmtBcd TBcd | Struct holds 64 packed decimal digits; scale field has six bits (0..63) | Dependency-free arithmetic and exact comparison, but parser/division/rounding defaults are not a financial policy. Guard scale alignment and round-trip parsing explicitly. |
| Hybrid | Int64/scaled values promoted to a guarded TBcd domain | Best common-case cost; more states and conversions to verify. No approximate demotion for exact inputs. |
| Double | Approximate binary arithmetic | Retain only for genuine approximate field types. Not an exact overflow fallback. |

No arbitrary precision library or third-party dependency is proposed. Hybrid
promotion is recommended architecture; automatic promotion is not implemented by
the two standalone arithmetic records.

## 6. Executable prototype and RTL findings

`tests/probes/ExactAggregationProbe.dpr` and
`Vittix.Tests.ExactAccumulatorPrototype.pas` are standalone/test-only. Results are
retained separately under benchmarks/results/checkpoint-b. Decimal test oracles
use invariant strings or scaled integers; no Double literal defines an exact
expected decimal.

Verified in installed Delphi 12 RTL Data.FmtBcd:

- TBcd is 34 bytes, Precision byte, SignSpecialPlaces sign/special/6-bit scale,
  and 32 packed bytes. MaxFMTBcdDigits=32 is a Midas-oriented constant; it must
  not be confused with the 64-nibble struct or observed FireDAC NUMERIC(38,8).
- Actual procedures exist: BcdAdd(A,B,var Out), BcdSubtract(A,B,var Out),
  BcdDivide(A,B,var Out); BcdCompare returns Integer. StrToBcd/BcdToStr have
  TFormatSettings overloads. VarFMTBcdCreate(const TBcd) preserves the exact
  representation. BcdOverflowChecks defaults True in this installation.
- 64 nines + 1 raises EBcdOverflowException with checks enabled. Nevertheless,
  parsing 0 followed by a decimal point, 63 zeroes and 1 (scale 64) returns **0**
  without an exception. The strict prototype rejects it before calling the RTL.
- The parser encodes 63 integer nines with Precision=64 and Scale=1 (a redundant
  decimal zero), while 64 nines use Precision=64 and Scale=0. Prototype bounds
  apply to the actual TBcd header, not just the count of characters in a literal;
  this conservative implementation can reject a mathematically representable
  value until a separately verified normalization step is provided.
- Default BcdDivide(1,3) returns 0.3333333333, precision 11 / scale 10. It cannot
  establish a configurable high-scale AVG policy.
- BCDRoundTo uses the current floating-point rounding mode. rmNearest produces
  half-even for the tested positive and negative midpoints; the probe restores
  its original mode. Production must not change process/thread rounding settings
  to implement its own policy.
- CurrencyToBcd/CurrToBCD convert through Currency text, not a Double parameter.
  Generic FMTBCD Variant casts of non-string/non-BCD inputs can route through
  varDouble (TFMTBcdVariantType.Cast). Do not use generic Variant casts to promote
  large integers. The executable distinguishes VarToBcd(Int64 Variant), which
  preserves 9007199254740993 here, from VarAsType(V, VarFMTBcd), which returns
  9007199254740992 through the generic cast. Use verified typed conversion or
  invariant strings/TBcd, and construct
  the final BCD Variant from TBcd explicitly.

Prototype bounds are deliberately narrower than raw storage: Precision header
<=63, scale<=28, finite only. Alignment must fit that domain before arithmetic;
result bounds are checked before commit. Strict parsing supports finite plain
invariant decimal strings only, validates digits/scale and checks its canonical
round trip. Parsing capacity and accumulation capacity are distinct.

Checks cover 0.1+0.2, 5/6/8-decimal values, four-place Currency, beyond 2^53,
MaxInt64+1 in BCD, beyond Currency range, negative/mixed-scale arithmetic,
addition/subtraction reversibility, null transitions, checked integer overflow,
alignment-capacity rejection without partial state change, division and rounding.
The prototype records 56 bytes for the BCD sum/count/null record and 24 bytes for
the scaled Int64 record on the measured Win32 build.

## 7. Recommended architecture

Separate calculation state from public legacy projection. The private core owns
one accumulator per configured aggregate column; never one per dataset row.

1. Inspect field type and requested operation. Select the exact integer, exact
   scaled decimal, exact TBcd, approximate, temporal, string or count-only branch.
2. Decode exact inputs without AsFloat or generic numeric Variant casts.
3. Use checked arithmetic and promote before a bounded operation overflows.
4. Track sum/count for AVG without rounding each input. Keep MIN/MAX independent
   from SUM so an irrelevant SUM overflow does not break an extremum.
5. Produce an exact typed result only after success; formatting is separate.

The preferred first public exposure is a new opt-in exact-result method/mode,
keeping existing TVittixAggregation and GetValue behavior in legacy mode. This
is an approval proposal, not implemented API. A default-mode change or record
extension is a separate migration.

## 8. Proposed declarations (pseudocode, NOT production code)

```pascal
type
  TExactKind = (ekCountOnly, ekInt64, ekScaled64, ekDecimal,
    ekApproximate, ekTemporal, ekText);
  TExactStatus = (esEmpty, esValid, esOverflow, esUnsupported, esInvalid);
  TExactAccumulator = record
    Kind: TExactKind;
    Status: TExactStatus;
    NonNullCount, NullCount: Int64;
    SumUnits, MinUnits, MaxUnits: Int64;
    Scale: Byte;
    SumDecimal, MinDecimal, MaxDecimal: TBcd;
    SumApprox, MinApprox, MaxApprox: Double;
    // Temporal/text state only when requested.
    procedure AddExact(...);       // checked, atomic, promotes first
    procedure SubtractExact(...);  // arithmetic only; no mutation adapter yet
    function Finish(Operation, ResultScale, Rounding): TExactResult;
  end;
```

Proposed approved public exposure, if selected:

```pascal
// New declarations requiring owner approval:
TVittixAggregationNumericMode = (vanLegacy, vanExact);
TVittixExactAggregateStatus = (veasEmpty, veasValid, veasOverflow,
  veasUnsupported, veasInvalid);
TVittixExactAggregateKind = (veakNone, veakInt64, veakCurrency,
  veakDecimal, veakApproximate, veakTemporal, veakText);
TVittixExactAggregateResult = record
  Status: TVittixExactAggregateStatus;
  Kind: TVittixExactAggregateKind;
  Value: Variant;        // Int64/Currency/FMTBCD; Double only if Kind=veakApproximate
  NonNullCount, NullCount: Int64;
  Precision, Scale: Integer;
end;
// Proposed engine/controller method, alongside existing GetAggregation:
function GetExactAggregation(Info: TVittixDBGridColumnInfo):
  TVittixExactAggregateResult;
```

Empty/failure results carry Null Value; callers must inspect Status and Kind.
Approximate source results are explicitly labeled and carry no exact guarantee.

The final declaration names, exposure of NumericMode on grid/controller and
whether any property is published are owner decisions. The existing public
record is not a hidden registry key: copies must not depend on record addresses.

## 9. Field types

Integer/SmallInt/Word/LongWord/AutoInc/ShortInt/Byte/LargeInt: checked integral
input. Currency: checked scale-4 units only after validating source retention. A plain
TCurrencyField is backed by floating accessors and cannot establish full-range
exact input merely from its ftCurrency label. Prefer proven native TBCDField/
TFMTBCDField mappings or explicitly restrict/validate the input domain; otherwise
mark exact input unavailable. BCD/FMTBCD: AsBCD/direct typed BCD value,
with actual precision/scale validation; promote as required within bounds.
Float/Single/Extended: explicitly approximate. Count supports non-null values of
all currently supported fields. Date/Time/DateTime/Timestamp MIN/MAX and text
MIN/MAX preserve existing semantics initially. Boolean SUM/AVG/MIN/MAX remain
unsupported (legacy Null), rather than silently acquiring new operators.

DECFLOAT finite values are candidates only when their actual driver BCD value
fits the approved domain. NaN, infinity and scale outside the domain remain
unsupported; no claim of complete DECFLOAT support follows from the finite probes.

## 10. Precision guarantees

Proposed exact guarantee is bounded, not arbitrary precision: input must be
retained by its dataset/driver, conversion must be lossless, aligned operands
and result must fit the approved TBcd domain. Preserve the validated TBcd-header domain (precision<=63, scale<=28);
header padding can make its significant-digit capacity narrower than that phrase
would otherwise imply. The owner may choose a narrower product contract.
A 38-digit Firebird field does not imply every possible SUM fits the accumulator.
No fallback to Double for exact values. Dataset-side loss cannot be repaired by
any accumulator.

## 11. Scale policy

Preserve input scale information where needed for result formatting; align
arithmetically to the maximum contributing scale without rounding individual
inputs. Check integral digits plus aligned scale before adding. Summation may
exceed the field's declared precision while remaining inside accumulator bounds.
No final display format controls arithmetic. Negative numbers and zero follow
one canonical finite representation; trailing-zero display policy is separate.

## 12. Overflow policy (proposal requiring approval)

For exact mode, promote checked Int64/scaled Int64 to TBcd before overflow.
If input, alignment, result or count exceeds the exact domain, produce a clear
failure status and no current value for that computation; an optional documented
exception/event can surface it. Do not publish a previous value as current.
Prototype arithmetic throws and leaves its previous state unchanged; a future
engine must additionally invalidate publication after a failed operation.

Intermediate overflow can occur even if a later positive/negative cancellation
would make the final result representable. Fail conservatively; do not reorder
rows, change transaction semantics, or use approximate arithmetic to guess.
Promotion/overflow status for the public API and user-facing handling remain
owner decisions. Legacy behavior is not changed by this proposal.

## 13. AVG and rounding policy (proposal requiring approval)

Retain exact sum and non-null count. Exact quotients stay exact where representable;
non-terminating quotients require an explicit requested output scale. Recommend
half-even arithmetic rounding, including negative midpoints, with retained
remainder/guard digits and a result-scale limit. Do not rely on default BcdDivide
or on display formatting, and do not change the process rounding mode.

Currency legacy AVG stays four-place Currency. An opt-in exact AVG may use field
scale plus configurable guard/output scale, but default scale, maximum scale and
its difference from legacy must be approved. Firebird native AVG can truncate at
its result scale; client/server parity requires an explicitly approved common
calculation/cast policy, not merely relabeling native AVG as the client policy.

## 14. NULL, empty and unsupported semantics

Recommend preserving Null for SUM/AVG/MIN/MAX and COUNT when non-null count is
zero, for both empty and all-null input, matching current GetValue. Keep null count
separate. SQL COUNT returns zero; normalize deliberately at the component boundary.
Any decision to return zero for public COUNT is a separately approved change.
Unsupported SUM/AVG remain Null/unavailable rather than coerced numeric zero.
String MIN/MAX remain case-sensitive legacy ordering; database collation can
prevent cross-backend text parity. Date/time representation/resolution must not
be widened or reinterpreted silently.

## 15. Result Variant and display representation

Int64 exact integral results can remain varInt64. Four-place compatible decimal
results can use varCurrency if exact and representable. Wider/more-scaled values
use VarFMTBcdCreate(TBcd), retaining the custom BCD Variant. Consumers must not
implicitly cast those values to Double. Public events, JSON/export consumers and
formatters need exact-aware paths before enabling the new mode. Display precision
is a separate option and cannot establish stored-value precision.

## 16. Firebird 5 / actual FireDAC mappings

Measured on Firebird **5.0.4**, Win32 client, isolated GUID-named temporary database.
The probe uses bound string parameters with explicit server casts; server CAST to
VARCHAR is compared numerically to exact returned Variants. Full records include
SQL declaration/expression, TField class, DataType, Variant type, field precision,
field size/scale, actual BCD precision/scale, value and server text. Twelve
source types x SELECT/SUM/AVG/MIN/MAX/COUNT produce 72 mapping records.

| Declaration | SUM mapping | AVG mapping / observed behavior |
| --- | --- | --- |
| SMALLINT / INTEGER | TLargeintField / ftLargeint / varInt64 | TLargeintField; 32765/2 gives 16382 (native integer truncation), not client 16382.5 |
| BIGINT | TFMTBCDField, precision38 / scale0, custom BCD Variant | TLargeintField for the tested BIGINT expression |
| NUMERIC(18,4) | TFMTBCDField, precision38 / scale4 | TBCDField, precision18 / scale4 / varCurrency; 0.1235/2 -> 0.0617 |
| DECIMAL(18,6) | TFMTBCDField, precision38 / scale6 | TFMTBCDField, precision18 / scale6; 12345678901.123455/2 -> 6172839450.561727 |
| DECIMAL(38,8) | TFMTBCDField, precision38 / scale8 | TFMTBCDField, precision38 / scale8 |
| INT128 | TFMTBCDField, precision38 / scale0 | TFMTBCDField, precision38 / scale0 |
| DECFLOAT(16/34) | TFMTBCDField, precision34, dynamic scale | TFMTBCDField, precision16/34, dynamic scale |
| FLOAT | approximate TFloatField SUM/AVG; base/MIN/MAX TSingleField | Approximate binary values; server textual formatting is not an exact decimal oracle |
| DOUBLE PRECISION | approximate TFloatField | Approximate; full 17-digit rendering retained separately |
| NUMERIC(9,2) | TFMTBCDField, precision18 / scale2 | Same decimal mapping for tested AVG |

INT128 was tested above 2^53; its full 39-digit extrema were not tested.

VarType(custom BCD) happened to be 273 in this executable; it is a runtime
registered type, not a portable hardcoded ordinal. All exact mapping comparisons
match server text; float entries are explicitly approximate. The tested
DECIMAL(38,8) SUM retains 123456789012345678901234567890.12345679, which is
not obtainable reliably through Double.

FetchAggregates currently copies FAggQuery.Field.Value without an unnecessary
Double conversion. Precision is subsequently lost in Controller.ServerAggregateRefresh:
BCD SUM uses Double range checks and projects to Currency/Double; BCD AVG multiplies
back through the float accumulator. Integer/Currency AVG also reconstruct a float
sum. Existing provider Count fields/readers are Integer, so >2^31 counts require
an approved widened result contract. Do not blame exact server SUM for controller
projection loss.

The client/query's source field type and the aggregate expression's result field
type differ. A future mapper must inspect the aggregate result itself, not infer
it solely from the original grid field. Win64 actual mappings remain unavailable
without a matching client; its probe records the skip separately.

## 17. SQLite limitations

SQLite SUM/AVG on decimal declarations may use approximate arithmetic; declaring
DECIMAL does not make it Firebird's fixed exact decimal. Existing SQLite tests
use tolerance where appropriate. Do not manufacture exact client/server parity
from already approximate server values. Exact mode needs explicit unsupported/
approximate status or a client exact scan for suitable source data, with scope and
performance implications documented. No SQLite production behavior changes here.

## 18. Public API compatibility

An enlarged TVittixAggregation record is source-additive for many callers but
changes public record layout, field offsets, managed initialization/copy and ABI.
Changing GetValue from Currency/Double to custom BCD Variant changes observable
behavior even with an unchanged method signature. A private sidecar alone cannot
make direct copies of the old public record contain exact decimals.

Alternatives: (A) approved record extension and result-semantic migration;
(B) recommended initial opt-in exact-result API with unchanged legacy record;
(C) internal exact calculation followed by lossy old projection, which does not
meet an exact returned-result guarantee and must not be marketed as exact.
No option is implemented until owner approval.

## 19. Packages and persistence

Rebuild all dependent DCUs/packages for any internal class change; a public record
extension additionally requires explicit ABI migration. Keep current DFM/layout/
filter schemas valid. An opt-in property would default to legacy and need a
separate serialization/API review; do not add it implicitly in this checkpoint.
No new production dependency is necessary for the proposed core.

## 20. Performance and memory trade-offs

Win32 arithmetic-only prototype medians at 1K/10K/100K and the matching raw min/max
are in prototype-Win32-Release.json. The guarded TBcd loop is around 0.135/1.258/13.797 ms;
checked scaled Int64 around 0.010/0.100/1.004 ms. Currency and approximate Double loops
are faster but do not provide the same scale/range guarantees. These loops exclude
TField reads, bookmarks, filtering, UI and Variant publication: they are feasibility
costs, not claimed production scan speedups. The production aggregate benchmark
is retained separately. Heap Variant objects are created only at result publication
in the proposal, not for each input. State is O(aggregate columns); no row cache.

## 21. Readiness for future incremental aggregation

Add/subtract exact posted/deleted values; replacement must stage remove/add
atomically. Track null-to-value and value-to-null counts. Prototype Remove tests
arithmetic only, not dataset mutation observation. If overflow, unsupported type
or uncertain mutation makes state invalid, refuse current publication and use a
full recalculation when it can re-establish a valid state. MIN/MAX deletion needs
a conservative recomputation strategy; do not infer validity from RecordChanged.
No mutation tracker, cache validity engine or background dataset traversal is
implemented in Checkpoint B. Follow roadmap 3.1's committed-mutation adapter gate.

## 22. Migration strategy

Approve the exact contract and expose it opt-in. Add independent exact-string/
scaled-integer oracles first. Implement/deploy the private core behind that mode,
then adapt formatting/provider results, preserving legacy defaults. Measure real
field/scan overhead and server parity before considering a default transition.
If record extension is selected, publish exact declarations, package rebuild
requirements and a migration guide before implementation.

## 23. Proposed production regression coverage

All prototype boundary cases plus MAX/MIN without irrelevant SUM overflow,
count overflow/promotion, scale alignment, negative midpoint AVG, repeating and
terminating AVG, custom BCD Variant copying, field/runtime type mapping, empty/
all-null groups, controller/engine/public-record consistency, exact server SUM,
server-native AVG divergence, unsupported SQLite results, atomic exception
recovery, cursor/controls restoration and old event/persistence behavior. Later
incremental tests require an independent full-scan oracle after each committed
operation; that work remains Checkpoint C.

## 24. Deferred types/features

Arbitrary precision; NaN/infinite DECFLOAT; scales outside the approved domain;
full precision guarantees for every possible database SUM; new public overflow
and exact-result types; timestamp sub-millisecond contract changes; locale-free
filter syntax corrections; production aggregation changes; mutation tracking,
caching/incremental updates, provider operation coalescing and paging changes.
Delphi 10.3 must be compiled separately before claiming verification.

## 25. Required owner decisions — STOP at B7

1. Approve the hybrid internal core and finite TBcd header precision<=63 / scale<=28 bounds,
   or specify a narrower supported product domain. Also approve a validated-source
   policy for floating-backed Currency fields; the enum alone cannot prove exact
   input retention.
2. Select opt-in exact-result API/mode (recommended) versus public record extension.
   Approve exact declarations and the Variant/source/ABI migration consequences.
3. Approve promotion and overflow publication policy: unavailable status plus an
   explicit exception/event, never approximate Double fallback or stale values.
4. Approve AVG output scale, half-even arithmetic rounding and client/server
   normalization. Preserve legacy Currency AVG and Null empty COUNT by default.
5. Decide how exact mode handles SQLite approximate results, unsupported DECFLOAT,
   and counts exceeding the old provider Integer contract.
6. Separately prioritize correcting legacy exact-numeric FILTER comparisons at
   >2^53/high-scale boundaries. Formatting elision did not fix that defect.

This document completes the authorized investigation/design gate; it does not
complete the eventual production financial aggregation implementation.
