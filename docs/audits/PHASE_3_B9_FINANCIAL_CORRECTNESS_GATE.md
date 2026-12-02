# B9 financial correctness investigation — owner decision gate

**B9-A follow-up:** The owner accepted this investigation at `b4b6936` and approved
financial safety implementation only. The ledger below now records B9-A closures;
the original observations and proposal evidence remain historical B9 evidence.
See [the implementation report](PHASE_3_B9A_FINANCIAL_SAFETY_IMPLEMENTATION.md).
Financial production release, B9-B/B9-C/B9-D and Checkpoint C remain unauthorized.

Date: 2026-12-01, Asia/Calcutta. Starting SHA:
`cf5ede9018d2eddeea597538021a491f4c63d173`, clean working tree. B8's reported
baseline is reconciled against committed source/results. Historical B7 notes
that say production code is proposal-only or all provider mapping is absent are
not current implementation evidence; the actual units and later B8 audit prevail.

**Historical B9 disposition: investigation complete; financial defects OPEN.** Recommended a scoped
**GO for owner review/approval of B9 implementation**, prioritizing exact result
publication/count fixes and arithmetic/source safety. This is not authorization
to implement the proposals. Production financial release and Checkpoint C remain
**NO-GO** under the unresolved contracts below. Unsupported features are separately
classified and are not all defects or intrinsic C blockers.

Final investigation/prototype source and final closure SHA are supplied in the
completion message and verification manifest. B9 changes only test-only probes,
evidence and documentation. Production `source/` and `packages/` are byte-for-byte
unchanged from cf5ede9. No defaults, published properties, schemas or server routing
have changed. No push/tag or production database access occurred.

## Findings requiring attention before new aggregation architecture

The original legacy defects still reproduce. More importantly, two additional
exact-mode component defects are independently demonstrated:

- **FIN-018:** after a failed exact scan, the previous value remains veasValid.
  An explicit exception and balanced controls do not prevent stale publication.
- **FIN-019:** current production FireDAC decimal AVG returns SUM, because the
  mapped accumulator keeps a count of one. Non-null/null metadata are also wrong
  for SUM/MIN/MAX; COUNT's separate mapping works in the fixture.

There is also an exact Currency source-trust gap (FIN-008): checked arithmetic
can publish a valid result for an already-corrupted floating-backed accessor value.
These findings are not fixed by faster filtering or a future result cache.

## Complete remaining financial ledger

Stable IDs are assigned here. D = confirmed component defect; S = source or
source-contract limitation; B = backend/driver restriction; U = unsupported
feature; I = intentional compatibility; V/E = unverified/environmental scope.
Full fifteen-part adjudication cards for confirmed defects/source risks are in
[LEGACY_FINANCIAL_MIGRATION.md](../design/LEGACY_FINANCIAL_MIGRATION.md).

| ID | Classification | Affected mode/issue | Current disposition | Production-release / C status |
|---|---|---|---|---|
| FIN-001 | D | Legacy integral SUM overflow/negative AVG | Reproduced; exact promotion mitigates only exact mode | Critical blocker / blocker until approved policy/scope |
| FIN-002 | D | Legacy Currency accumulation overflow | Reproduced with different Win32/Win64 wrong results | Critical blocker / blocker until approved policy/scope |
| FIN-003 | D | Legacy high-scale BCD quantization | Reproduced; native exact arithmetic preserves tested inputs | Critical blocker / blocker until approved policy/scope |
| FIN-004 | D | Legacy approximate fallback for exact decimals | Reproduced varDouble demotion/lost digits | Critical blocker / blocker until approved policy/scope |
| FIN-005 | S | Floating-backed Currency retention/accessor | Adjacent values can collapse or change sign | Block financial use of that source / require trusted-source scope |
| FIN-006 | D | Legacy LargeInt numeric relations | Wrong local identities reproduced beyond 2^53 | Critical blocker / blocker until approved policy/scope |
| FIN-007 | D | Legacy decimal numeric relations | Wrong local identities reproduced at low decimal digits | Critical blocker / blocker until approved policy/scope |
| FIN-008 | D/S | Exact Currency trusts already-lossy accessor | B9-A closes unsafe exact admission: Currency arithmetic is Unsupported; native BCD alternative verified | Admission defect closed; source loss FIN-005 remains |
| FIN-009 | U | Exact server/auto filtering | Explicitly rejected by B8; feasibility now demonstrated for guarded domains | Not a hidden wrong result / owner scope decision |
| FIN-010 | U/S | Derived numeric exact relations | Explicit rejection; availability varies by dataset/field kind | Not a component defect / owner scope decision |
| FIN-011 | B | SQLite high-precision NUMERIC retention | Affinity may use INTEGER/REAL and lose original decimal digits | No unsupported exact-decimal claim / restrict backend scope |
| FIN-012 | I | Numeric display-text equality/inequality | Preserved deliberately; SQL mathematical equality is not equivalent | Not a defect / preserve compatibility |
| FIN-013 | S/V | Custom stored-field accessor stability | B9-A rejects unproven custom numeric accessors in exact aggregation/relations | Admission gap closed by rejection; no custom adapter approved |
| FIN-014 | B | Native Firebird AVG scale semantics | Native decimal AVG differs from approved normalized AVG | Not a DB defect / normalize before server contract approval |
| FIN-015 | V/E | Wider type/platform breadth | B9-A actual Firebird regression matrix now verifies Win64 Debug/Release as well as Win32; Delphi 10.3 and unrestricted INT128/DECFLOAT remain unverified | No extension of B9 candidate binding-matrix or broader backend claims |
| FIN-016 | B | Exact binding comparison-context coercion/capacity | Bare typed parameters fail; CASTs/rewrite work within measured domains | Test-only candidate restriction, production still rejects / preflight requirement |
| FIN-017 | I | Empty COUNT contract versus SQL COUNT=0 | Component established Null/Empty behavior differs intentionally | Not a defect / normalize explicitly |
| FIN-018 | D | Exact stale/partial publication after scan/provider failure | CLOSED B9-A: invalid before scan, atomic completed publication, balanced cleanup, missing/current provider-column handling and recovery verified | This defect closed; financial release/C remain NO-GO |
| FIN-019 | D | Exact provider decimal AVG/count mapping | CLOSED B9-A: actual non-null/null counts restored in supported branches; normalized AVG and widened integer SUM verified on Firebird | This defect closed; financial release/C remain NO-GO |
| FIN-020 | V | Exact-provider exception fallback scope | B9-A removes the risky exact exception fallback: invalidate, propagate and retain dirty retry; actual SQL failure/recovery verified | No arbitrary limited-fetch parity claimed; legacy fallback unchanged |
| FIN-021 | D | Exact decimal AVG ignored explicit output scale below eight | NEW/CLOSED B9-A: signed half-even scale-zero cases fail before/pass after; default minimum-eight policy preserved | This defect closed; no legacy/default migration authorized |

No defect is closed merely because an opt-in exact alternative exists. For legacy
blockers, a narrower future C scope could be reviewed, but no such exception has
been accepted. C remains unauthorized independently of technical readiness.

## Adjudication of non-defect and unverified entries

### FIN-009 — exact server filtering

Source: `source/Vittix.DBGrid.Controller.pas`, `RefreshFiltering`; provider
capabilities in `Provider.pas`. All exact numeric server/auto relations currently
raise explicitly. Expected current contract is rejection; observed rejection is
covered by B8 and the unchanged suite. Severity is a feature limitation, not a
silent financial defect. Existing mitigation is explicit client routing. Proposed
correction is an additive capability after approval, with independent IDs/totals,
ownership and unsupported-domain regressions. No default/schema change is needed.
Release/C require honest scope, not mandatory support for every backend.

### FIN-010 — derived numeric fields

Source: `Filter.Engine.CompileCondition`, FieldKind guard. Calculated,
internal-calculated and lookup numeric relational predicates are unsupported in
exact mode; equality/text behavior remains available. Probe callbacks inspect
actual dsFilter values before and after an edit. ClientDataSet calculated/lookup
values are unavailable in these fixtures; internal-calculated values can be
consistent. TFDMemTable can supply consistent calculated/internal/lookup values in
the tested cases, including legitimate lookup NULL after a missing key.

Expected current behavior is explicit rejection; it is not a defect that some
applications could theoretically provide trustworthy values. Retain rejection
without a dataset/application consistency, precision, reentrancy and lifetime
contract. A future opt-in trusted-source capability would be additive and observable
for newly supported fields, with callback/error/edit/reopen regressions. Scope
decision, not a blanket release/C blocker.

### FIN-011 — SQLite affinity

Source evidence: `tests/src/Vittix.Tests.ProviderFireDAC.pas`,
`ExactSQLiteFilterUsesStoredInt64AndKeepsRealApproximate`, re-executed in both
Release baselines. SQLite NUMERIC literals `1.00000000000000001` and
`1.00000000000000002` normalize to INTEGER 1; `1.25` stores as REAL. BIGINT values
beyond 2^53 retain exact integral filtering locally. Expected exact decimal
retention is unavailable in that mapping; already-lost digits cannot be recovered.
This is a backend storage limit, not a component arithmetic correction. Require a
proven storage/adapter policy for new exact decimal support; preserve approximate
labeling/rejection and legacy behavior. Tests must compare original independent
values, actual typeof/storage, typed access, IDs and totals. No database/schema
changes were made. Release/C are constrained only when claiming that capability.

### FIN-012 — display equality

Source: `Filter.Engine.MatchCompiled/GetFieldDisplayText`. Numeric =/<> use
display text in both modes. A formatted `1.00000001` may match `=1.00`; this is
expected compatibility, not mathematical equality. Preserve it and saved predicates.
No correction is proposed; a separately named mathematical operator would need
approval. Require formatting/OnGetText/locale/saved-set regressions. No financial
release/C blocker if the contract is stated and respected.

### FIN-013 — custom stored accessors

Source boundary: `Exact.Aggregation.TryGetFieldBcd` and `Filter.Engine` typed reads.
The test custom TFMTBCDField returns successive `1.00000001`, `1.00000002` values;
both pass the strict representation validator. Expected repeatability cannot be
inferred from FieldKind=fkData or valid headers. This is an application source
contract, not proof that every custom subclass is defective. Default unproven
capabilities to unsupported; owner must choose a native allowlist/trusted adapter
policy rather than silently enabling arbitrary subclasses. Proposed restrictions
would change accepted sources, not persisted schemas. Regressions must include
mutable/reentrant accessors, conversion failures and field destruction. C requires
source trust for any admitted source.

### FIN-014 — Firebird AVG

Source: test-only native aggregate query versus `Exact.Aggregation` AVG policy.
DECIMAL(18,6) values `1.123456,1.123457` yield native mapped AVG `1.123456`; local
normalized half-even AVG is `1.1234565`. Severity is a semantic/backend difference,
not incorrect SQL according to its declared type. Normalize exact SUM/non-null
COUNT through the approved component policy; do not claim native AVG parity.
Successful normalized result subtype/scale and footer must match the approved
exact contract. Regressions need multiple non-null rows, negatives, ties, scale
override, empty/all-null and capacity. Server scope/C needs this normalization.

### FIN-015 — unverified breadth

Source: `B9.ServerProbe.RunServerProbes` availability records and the current
provider type classification. Win32 executes native INT128 extreme comparisons
and DECIMAL(38,8); Win64's matching FB client is absent, so its probe returns
ENVIRONMENT SKIP. Delphi 10.3 is not compiled. Full INT128 aggregate extrema and
DECFLOAT/unknown-provider exact breadth are not proven by those comparisons.
Severity is unverified/environmental scope. No correction to observed arithmetic
is proposed; keep unsupported classification and obtain appropriate test coverage
before widening support. No production dependency was installed. Release/C require
explicit acceptance of supported platforms/types, not invented verification.

### FIN-016 — parameter coercion and comparison capacity

Source: test-only `B9.ServerProbe.BindExact/QueryCase/IntegralPredicate`, actual
TFDParam/Firebird context. Expected identities fail with bare typed operands in
small/integer/outside-Int64/high-scale cases even when echo is lossless. Explicit
CASTs correct measured domains, but BIGINT-to-DECIMAL(38,28) alignment overflows.
The native integral rewrite preserves identities without that scaling.

This is a restriction of candidate bindings, not a production exact-filter defect:
production rejects the operation. Severity is high if a future capability ignores
it. Proposed corrections, capacity preflight, type/precision/scale evidence and
regressions are in [the server design](../design/EXACT_SERVER_FILTER_DESIGN.md).
No generic Variant, string parameter or DataType assignment alone is a proven
contract. Successful future integration is additive, not a legacy default change.

### FIN-017 — empty aggregates

Source: `ColumnInfo.TVittixAggregation.GetValue`, `ExactAccumulator.Finish` and SQL
COUNT. Empty component COUNT is Null/Empty; native SQL COUNT is 0. Expected existing
behavior is not a defect. Preserve it in any server normalizer, and test empty,
all-null, non-null and transitions independently of IDs. No migration/API/schema
change is proposed. No release/C blocker if normalization is correct.

### FIN-020 — provider failure scope remains unverified

Source: `Controller.ServerAggregateRefresh` catches an exact-provider exception
and returns False; `Refresh` then calls client Recalculate. This source branch is
observed, but B9 does not claim a demonstrated wrong result for a limited-fetch
or incompletely materialized dataset. Expected financial guarantee is equivalent
selected scope or explicit failed/unsupported publication; source inspection alone
does not prove that guarantee for every query/fetch policy.

Classification is an unverified failure contract, potentially high severity, not
an invented confirmed defect. Mitigate by limiting claims to proven scopes. The
proposed implementation must fail closed where client equivalence cannot be
established and preserve established successful Variant types/ownership. Any new
exception/status/footer behavior needs owner approval; no schema change is needed.
Required regressions: provider throws, limited fetch versus full server scope,
connection/query recovery, master-detail/application parameters, replacement and
stale-result invalidation. This failure matrix is a C prerequisite; no additional
production-release blocker is asserted without a reproduced wrong result.

## Server feasibility and parameter evidence

[EXACT_SERVER_FILTER_DESIGN.md](../design/EXACT_SERVER_FILTER_DESIGN.md) records
typed Int64, native FMTBCD, generic BCD Variant, validated string CAST, native BCD
CAST and integral-rewrite candidates. Actual TFDParam class, DataType, Variant,
precision/scale and post-Prepare values are retained in raw JSON.

Signed 2^53 neighbors, full Int64, SMALLINT/INTEGER boundaries, NUMERIC(18,4),
DECIMAL(18,6), DECIMAL(38,8), signed INT128 extrema, fractions, outside-Int64 and
scale-28 operands have independent accepted-ID expectations. The prototype checks
six operators, inclusive/reversed ranges, NULL exclusion and mixed raw-text
AND/OR. Native decimal/CAST and integral normalization are feasible inside guarded
domains; unrestricted server exact support is not established.

Server identities precede SUM/COUNT/AVG/MIN/MAX checks. Normalized AVG uses exact
SUM/count rather than native type-dependent AVG. Caller transaction, application
parameter and master-detail source survive the tested wraps/navigation. Full
production state rollback, collation and new capability integration remain
implementation work, not completed by the feasibility executable.

## Performance investigation

[EXACT_FILTER_PERFORMANCE_DESIGN.md](../design/EXACT_FILTER_PERFORMANCE_DESIGN.md)
contains the full measured tables and method. B9 compares the unchanged legacy and
exact evaluators, native integral and scaled-unit candidates, an existing guarded
reference, a validated-reader candidate and their combination at all four sizes,
both containers and diagnostics off/on. Independent accepted identities are
required in every exact candidate. There is no record/aggregate cache.

Measured integral conversion work is avoidable. Decimal helper setup includes
repeated zero-TBcd construction, separately profiled from validation. The new
test-only reader retains all validation and identical failed-read zero output.
Scaled-unit arithmetic alone is not automatically faster; guarded fallback can
cost more after an unsuccessful decode. Final measured ratios, min/max, counters
and memory limits determine the proposal, not inspection alone. Five samples do
not establish p95. Exactness is not traded for duration.

## Final integrated correctness matrix required before C

| Area | Existing/prototype evidence | Required implementation guarantee |
|---|---|---|
| Local integral/decimal filter + all five aggregates | B8 IDs/totals plus B9 independent oracles | Same exact selected scope, native trustworthy values, approved scale/kind |
| Server filter + server aggregates | Guarded parameterized prototype; direct production FIN-019 reproduced | Approved capability, same WHERE/application params, actual counts and normalized AVG |
| SUM and overflow | Legacy failures and exact promotion reproduced | Checked capacity before mutation; no approximate demotion or falsely valid result |
| COUNT/null/empty | Component contract and server differences characterized | Non-null/null counts retained; Empty/Null policy explicitly normalized |
| AVG/MIN/MAX | Independent native/string expectations | Half-even/scale policy, independent extrema, no unused SUM failure contaminating extrema |
| Source/operand unsupported states | Currency/derived rejection; prototype malformed BCD rejection/recovery | Explicit unsupported/invalid state, no uncertain successful filter |
| Failed scans/providers | FIN-018/019 expose remaining publication/mapping gaps | No stale/partial valid publication, state rollback, usable controls/bookmarks/events |
| Mode/filter/dataset replacement | Existing suite/B8 lifecycle evidence | Recompile correct binding, invalidate old scope/results, preserve ownership |
| Future incremental eligibility | Plan only; no mutation tracker implemented | Full-recompute oracle for all admitted mutation/scope transitions, source stability and checked reversible arithmetic |

Before C, independently verify both record identities and all aggregate results
for each supported source/operator/backend combination, including failures and
replacement. Require a single completed publication generation, UI-thread dataset
access and balanced lifecycle state. Any future incremental result must be checked
against the full recomputation oracle on insert/edit/delete/null/filter/mode/scope
transitions under a separate owner authorization. Performance targets do not waive
these guarantees.

## Verification and artifacts

Reproduce using `tests/probes/b9/Run-Investigation.ps1`. The final evidence records
probe source commit, source SHA256 values, compiler/configuration/platform,
executable hashes and explicit Firebird execution/skip disposition. Test-only
clones/probes are outside production packages and use isolated build directories.

The B9 probe runs in Win32/Win64 Debug/Release. Both Release functional baselines
are rebuilt and re-executed unchanged: 664 discovered / 662 reported passed /
2 ignored / zero failures/errors/reported leaks. Win32 executes seven Firebird
baseline cases; Win64 has seven environment-only returns, leaving 655 substantive
verified cases. B9's separate Win32 server-probe runs execute; its Win64 ones skip.
Do not count mathematical probe events as DUnitX tests or skipped backend assertions
as executed integration tests. Prior B8 package builds remain historical evidence,
not new B9 package claims. Delphi 10.3 is unverified.

The fact that the unchanged regression suite passes does not disprove FIN-018/019;
the new independent probes expose gaps in its prior coverage.

## Owner decisions and recommended implementation sequence

| Decision | Concrete choice requiring approval | Recommendation |
|---|---|---|
| D1 | Exact failed-scan publication and provider row/null-count/AVG correction | Approve first, with FIN-018/019 independent regressions |
| D2 | Exact Currency/custom/derived source-trust policy | Reject unproven sources consistently; native BCD or explicit trusted adapter |
| D3 | Legacy overflow/precision safety and default | Choose checked transitional policy; opt-in alone does not close default wrong results |
| D4 | Long-term A/B/C/D migration and successful Variant compatibility | Preserve successful safe legacy types; plan explicit compatibility escape and future major exact default |
| D5 | Production native integral / validated-reader optimization | Review final matrix and approve only measured, fully guarded improvements |
| D6 | Exact server capability/API and supported domains | Approve additive preflight, integral rewrites and guarded native CAST binding; reject unproven domains |
| D7 | Backend/platform scope, including Win64 Firebird/10.3/INT128 breadth | Keep explicit limitations until actually verified |
| D8 | Checkpoint C | NO-GO; requires a new gate after correctness contracts close |

Sequence: fix exact publication/count mapping; settle source trust; approve legacy
arithmetic safety/migration; integrate reviewed local fast paths; implement the
approved guarded server capability and full integrated matrix; reconsider C only
at a new owner gate. Do not combine unrelated functionality with these fixes.

No incremental/cached aggregation, mutation tracking, provider coalescing,
pagination, rendering, grouping, export additions or production numeric changes
were implemented. B9 stops at this decision gate.

## Stage2 release reconciliation — 2026-12-02

The owner accepted Stage1 and authorized Stage2 from26361fa6. Historical B9/B9-A
evidence and FIN identifiers above are retained. The
[Stage2 report](../releases/V2_3_0_RELEASE_STAGE_2_REPORT.md) and
[current ledger](../releases/V2_3_0_STAGE_2_EXECUTION_TABLE.md) govern current
bounded dispositions. Existing FIN-001..021 arithmetic/source/filter/provider/
publication regressions pass in the final four-config matrix (1553 executed/
passed,2 inherited ignores,23 actual Firebird each). No arithmetic default or
unsupported source domain was expanded. New REL-045 native export precision
loss and REL-002 pending-edit posts were independently reproduced and corrected
at2f09e9e.1818 after export comparisons and18 Calc round-trips have zero value
mismatches;high-precision XLSX text cells were explicitly owner-approved.
110 additional cases include independent randomized incremental expectations.
Support-scope acceptance and later stress/IDE/scale/final-candidate gates remain;
financial production NO-GO is not removed by these results.
