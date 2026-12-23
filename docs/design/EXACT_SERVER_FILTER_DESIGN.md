# B9 exact Firebird server filtering proposal

**Test-only feasibility; production integration requires owner approval.** B8's
explicit server/auto rejection remains intact. No untrusted operand text is
concatenated into SQL, and no automatic full-client scan is proposed.

## Why production currently rejects exact routing

`Controller.RefreshFiltering` rejects `FilterNumericMode=vfnExact` whenever routing
is not vcmClient. That is a deliberate safety policy, not evidence that Firebird
cannot compare exact values. `Provider.TVittixSQLBuilder.BuildCondition` compiles
legacy numeric operands through Double; `TVittixSQLParam` contains only name,
Variant value and DataType. `FireDACProvider.BindParams` assigns DataType then Value
without a new exact precision/scale contract. The existing provider interface has
no exact-filter capability negotiation. Simply removing the controller guard
would bypass the approved exact operand/source and display-semantics policies.

`ApplyFilter/ApplyWrappedSQL/ApplySQL` already snapshot SQL/application parameters,
restore parameters by name, keep query ownership and restore original SQL on
failure. Existing master-detail and transaction behavior must remain. A new exact
path must reuse that orchestration after a side-effect-free capability preflight,
not replace it with ad hoc queries from the feasibility executable.

## Measured parameter mappings

Source: `tests/probes/b9/B9.ServerProbe.pas`; final Win32 Debug/Release evidence
is in `benchmarks/results/b9/*/all.json`. Tests create isolated GUID-named Firebird
5 databases. Win64 probes record an unavailable matching client and do not claim
server execution.

| Candidate | Actual binding | Observation | Proposed disposition |
|---|---|---|---|
| Typed Int64 | TFDParam, ftLargeint (25), varInt64 (20) | Echo retains >2^53 integer; context can still narrow SMALLINT/INTEGER out-of-range operands | Use with verified SQL type context or integral rewrite, not blindly |
| Native FMTBCD | TFDParam, ftFMTBcd (37), native BCD Variant (273), explicit Precision/NumericScale | Echo retains 38-digit scale-8 and full signed INT128 operands; comparison context can still coerce/round | Require verified CAST/domain policy |
| Generic BCD Variant assignment | Native BCD Variant, inferred type; no explicit precision/scale guarantee | Echo succeeds in these cases but the same comparison failures remain | Not an adequate general source/binding contract |
| Validated string with explicit CAST | ftWideString parameter; SQL type is a trusted constant | Correct tested ordinary/high-precision values; comparison capacity can still overflow | Feasibility evidence only; prefer native typed binding |
| Native FMTBCD plus explicit CAST | Explicit header-derived precision/scale and DECIMAL/INT128 SQL context | Correct all executed supported-domain fixture comparisons; BIGINT with scale-28 promotion overflows | Preferred decimal candidate with preflight domain rejection |
| Integral predicate rewrite | Compile decimal threshold once, bind Int64 and CAST to BIGINT, or emit constant/null predicate | Correct tested signed/fractional/outside-Int64 relations and ranges without scaling field values | Preferred proven <=64-bit integral candidate |

Examples of explicit metadata: `1.123456` uses Precision 7/scale 6; the
`123456789012345678901234567890.12345679` operand uses Precision 38/scale 8;
INT128 maximum uses Precision 39/scale 0. These are observations of actual
TFDParam objects after Prepare, not assumptions from the field declaration.

Echo is insufficient. For example, bare FMTBCD bound against BIGINT makes
`v < 9223372036854775808` and `v > -9223372036854775809` select no records where
all non-null fixtures should match. Bare Int64/FMTBCD binding also fails the
SMALLINT `<32768` and INTEGER `<2147483648` cases. High-scale bare operands can
make `d >= 1.1234560000000000000000000001` incorrectly include `1.123456`.
The parameter's class/DataType alone therefore does not prove the server's
comparison context. The results are consistent with context-dependent parameter
coercion; client-driver internals versus server coercion are not separately traced.

The string candidate uses invariant fixture strings only. A future string fallback
would need canonical invariant text from the already-validated TBcd; passing
locale grouping/currency text to a server CAST is not established by these probes.

Explicit CASTs correct these tested context failures. However, widening a BIGINT
domain to DECIMAL(38,28) can raise numeric overflow during comparison. This is a
backend capacity limit, not permission for approximate comparison or client fallback.

## Integral rewrite and decimal capacity

For an integral source, compile the decimal threshold into a truncated signed
integer, fractional/sign flags and outside-domain classification. Preserve the
mathematical predicate without converting the field to a high-scale decimal:

- `x > 10.5` and `x >= 10.5` become `x > CAST(:p AS BIGINT)` with p=10.
- `x < -10.5` and `x <= -10.5` become `x < CAST(:p AS BIGINT)` with p=-10.
- The other fractional sign/direction combinations use >= or <= appropriately.
- Thresholds outside Int64 become mathematically true/false predicates; true means
  `field IS NOT NULL`, not unconditional acceptance of null rows.
- Between combines independently normalized >= and <= endpoints. Not Between
  combines < or > without reordering endpoints. No +/-1 boundary overflow is needed.

`B9.FastMath` and the SQL rewrite are tested against literal identities and
independent BigInt rational oracles. This is not production code and does not
automatically extend to INT128 sources: their domain exceeds Int64.

For decimals, choose trusted SQL declarations from validated metadata, never
from operand text. `DECIMAL(38,s)` must retain all operand digits and fit the
comparison's alignment domain. A conservative preflight requires both the operand
and worst-case source integral digits plus target scale to fit 38 decimal digits.
An INT128 integer context requires separate signed 128-bit range validation and
scale zero. Parameter Precision 39 is not permission to cast an INT128 extreme
through DECIMAL(38,0). TBcd's approved 63-digit domain is wider than Firebird's
decimal parameter domain; reject unproven mappings explicitly.

This conservative bound is a proposed guard, not a claim that every admitted
driver/type combination has been verified. Further matrix testing is required.
Retain a capability whitelist of actual driver/backend/field/operand mappings.
Use integral rewrites for <=64-bit integer sources to avoid decimal alignment
overflow. Reject broader precision/scale cases until equivalent behavior is proven.

## Semantics and observed feasibility

Deterministic source values include signed neighbors of 2^53, Int64 extrema,
SMALLINT/INTEGER extrema, NUMERIC(18,4), DECIMAL(18,6), DECIMAL(38,8), full signed
INT128 extrema, nulls and adjacent decimal low digits. All six operators,
inclusive/reversed ranges, fractional/outside-Int64 operands and scale-28 operands
have explicit accepted-ID expectations. Production local exact evaluation is an
additional cross-check, not the oracle defining the server answer.

SQL relations naturally exclude NULL; generated constant predicates must preserve
that rule. Invalid operands reject before execution. AND/OR structure preserves
the local ordered group model. Raw ASCII stored text AND/OR numeric relations
match the isolated fixture. This does not prove locale/collation/OnGetText parity
for arbitrary text fields or global search.

Numeric equality/inequality remain display-text operations. Do not map them to
mathematical SQL equality under this capability. Reject a mixed operation if any
condition depends on unsupported display formatting, callbacks, collation,
derived values or global-search semantics. Never partially apply the expressible
conditions or quietly scan the full client dataset.

## Aggregates over the same selected scope

Parameterized native-FMTBCD+CAST predicates verify identities before server
SUM/COUNT/AVG/MIN/MAX observations. Signed LargeInt ranges, widened BIGINT SUM,
two-row decimal averages, high-precision decimals and empty results are checked.
Use exact server SUM plus non-null COUNT and the approved local half-even AVG
policy. Native Firebird AVG for `1.123456,1.123457` returns `1.123456` in this mapping;
the normalized local contract is `1.1234565`. SQL COUNT on empty is 0 while the
component's established empty aggregate contract is Null/Empty; normalization
must handle it explicitly.

Do not confuse that backend rounding difference with FIN-019: the current
production `FetchExactAggregates` separately loses decimal row/null counts and
returns SUM as AVG. That component defect must be fixed before integration.
FIN-018 failed-scan publication and FIN-008 source trust also remain prerequisites.

## Proposed additive contract and ownership

Subject to approval, introduce an optional `IVittixExactFilterProvider` capability
with a typed immutable condition payload and explicit applied/unsupported/invalid/
failed disposition. The payload contains validated TBcd or normalized integral
operands, unchanged operator enums, field bindings and group structure. It must
not reuse the lossy legacy SQL parameter record to imply precision/scale support.
Keep existing interfaces and provider behavior available for legacy callers.
No published property, default, DFM/layout schema or numeric equality change is
proposed. Names/signatures are design proposals, not implemented API.

Sort/clear/requery must retain the exact operand precision/scale and trusted CAST
declarations. The current private `FLastFilterParams` uses the legacy parameter
record; a new exact state must not silently lose its metadata through that path.
Application parameter snapshots remain distinct from provider-owned parameters.

Preflight must inspect the actual provider/backend, dataset field provenance,
parameter capacity and display-sensitive conditions before changing application
SQL, events or filtering state. Allocate filter parameter names that cannot
collide with application-owned names. Apply/aggregate requests must refer to the
same completed filter application and application-parameter snapshot. This is a
scope/publication guarantee, not an aggregate cache or mutation tracker.

Test-only probes preserve an application parameter, active caller transaction and
master-detail DataSource while wrapping and navigating the master. The unchanged
functional suite also covers provider destruction/parameter restoration. These
checks do not constitute completed production failure/recovery integration:
SQL/parameter rollback, explicit error reporting, dataset replacement and stale
aggregate prevention still need new capability regressions.

## Implementation sequence requiring approval

1. Correct FIN-018/019 and decide source trust first.
2. Approve the additive capability and conservative supported-domain matrix.
3. Integrate integral rewrites and typed decimal CAST binding with immutable
   preflight; retain explicit unsupported behavior outside proven mappings.
4. Verify IDs and normalized aggregates on the same parameterized scope, ownership,
   failure rollback, mode replacement, null/empty, collation and field lifetime.
5. Run bitness-matching Firebird integration; do not claim Win64 until executed.

Feasibility is established for the measured domains. Unrestricted server exact
support, precision-63 operands, arbitrary derived fields and unknown backends are
not established and are not authorized for production by this investigation.
