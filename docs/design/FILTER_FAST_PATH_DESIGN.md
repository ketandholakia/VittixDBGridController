# Filter fast paths — Checkpoint B design

## B8 amendment (2026-12-01)

The B8 owner gate supersedes this document's earlier restriction on additive
compiled-condition fields and exact numeric semantics. Legacy remains the default
and retains the Checkpoint B dispatch/arithmetic below. Opt-in `vfnExact` uses
native integral/TBcd relations and ranges, including formatted fields, while
equality/text/date/null semantics and persistence remain unchanged. Compiled
operands reuse the watcher/snapshot invalidation paths. Stored groups ignore
unrelated column predicates and empty-group removal uses surviving array indexes.
No per-record operand parsing is introduced. Dependent binary packages must be
rebuilt for the additive compiled record. The complete source/operand/error/backend
contract is in [the B8 design](EXACT_NUMERIC_FILTER_CORRECTION.md), and measured
overhead is in the B8 implementation audit.

Baseline: 6cdb18a. No public/published property, enum ordinal, serialized filter,
or TVittixCompiledFilterCondition layout changes are proposed.

## Existing semantic matrix

The actual enum is TVittixFilterMatchMode. Parsing trims the operand, uses the
shared prefix table, uppercases the display value, then Trim in MatchCompiled.
The evaluator is two-valued; it does not implement SQL UNKNOWN.

| Modes | Existing value/operand and null rules | Fast-path decision |
| --- | --- | --- |
| vfmEquals, vfmNotEquals | SameText(operand, Trim(UpperCase(DisplayText))); null normally displays empty. Numeric '=' is textual, not numeric. Exception: successfully parsed temporal operands compare AsDateTime; temporal null never matches, including <>. | Temporal only, subject to eligibility. Numeric/text/Boolean equality retain display semantics. |
| vfmGreaterThan, vfmGreaterOrEqual, vfmLessThan, vfmLessOrEqual | Compiled locale-parsed Extended operand; numeric field read through AsFloat; text/Boolean parsed from display. Null/invalid operand returns False. Parsed temporal operands take the AsDateTime branch. | Standard <=32-bit integers and approximate floats; temporal branch. Exact decimal/LargeInt retain legacy fallback. |
| vfmBetween, vfmNotBetween | Inclusive compiled numeric/date endpoints separated by '|'; not-between is <low OR >high. Null/invalid operands return False. Reversed endpoints are not normalized. | Same as relational comparison. |
| vfmContains, vfmDoesNotContain | Pos(case-folded needle, trimmed uppercase display); negative form negates the substring test. Null normally acts as empty text. | Display fallback. |
| vfmStartsWith, vfmEndsWith | SameText on prefix/suffix of trimmed uppercase display. Suffix longer than value is False. | Display fallback. |
| vfmIsNull, vfmIsNotNull | IsNull / not IsNull; old implementation nevertheless obtains display text first. | Skip unused text for eligible standard fields. |
| vfmIsEmpty | not IsNull AND trimmed display empty. | Display fallback. |
| vfmIsNotEmpty | IsNull OR trimmed display nonempty (existing, intentionally preserved). | Display fallback. |
| AND / OR | Column conditions AND; groups AND internally and OR externally. Empty compiled groups dropped; all-empty falls back to column path. Global search overrides OR-group result, but follows column AND filters. | Same short-circuit/event ordering; dispatch each condition independently. |

Memo/fmtmemo display reads use AsString; all other fields use DisplayText.
Numeric operands use TryStrToFloat under FormatSettings, then a cleanup pass that
removes the current thousands separator, spaces/NBSP and characters in the currency
symbol. No invariant operand syntax is silently substituted. Date parsing uses
TryStrToDateTime/TryStrToDate, then TryStrToTime for ftTime. ISO inputs retain the
existing locale-dependent limitation; ambiguous dates are not reinterpreted.

## Eligibility and precision boundary

A private dispatcher lazily obtains text only when required. Eligible fields must
be built-in standard field classes (not arbitrary descendants), fkData, with no
OnGetText. Numeric/date DisplayFormat and numeric EditFormat force fallback.
Eligibility is checked on each evaluation, so handler/format changes cannot leave
cached eligibility stale. Lookup/calculated/internal-calculated/custom fields,
unsupported types, all string operators, global search and invalid operands retain
the reference evaluator. Application OnFilterRecord continues to run after the
component's predicate accepts a row.

Numeric comparisons currently convert LargeInt, Currency, BCD and FMTBCD to Double.
This is an existing precision defect, not an exact numeric contract. A new exact
comparison would change accepted identities at financial/2^53 boundaries. Therefore
exact comparisons for those types are deferred rather than labeled exact optimizations.
A separate legacy-numeric formatting elision can skip unused text for eligible
standard fields while retaining the identical AsFloat comparison. It counts as
fallback plus FilterLegacyNumericElisions, never FilterTypedEvaluations. This
measures a representation optimization without concealing existing precision loss.
Null tests may avoid text on those standard fields without doing arithmetic.
Boolean equality/relations use display text in the reference: no Boolean numeric
shortcut is introduced. Existing temporal comparisons already use typed values.

Operands are already compiled once; this checkpoint instruments and reuses that
representation. No additional operand parse belongs in the per-record loop.
The safe <=32-bit integer branch preserves comparison to the same compiled operand
without losing integer input precision. Approximate floats keep their old AsFloat
semantics. No financial precision policy is changed.

## Lifetime and invalidation

A private TComponent watcher receives FreeNotification from cached fields. On
field destruction it marks the cache stale without dereferencing the dying field.
The next evaluation rebuilds before touching any cached pointer. This repairs the
reference guard's unsafe attempt to read Field.DataSet through a potentially freed
pointer. Engine teardown frees the watcher and base TComponent removes reciprocal
notifications; application events and dataset ownership remain untouched.

Snapshot column item identity, field name, HasFilter and FilterText; changes
rebuild both field maps and compiled conditions. Controller replacement/reopen
already recreates engines; standalone engines self-rebuild when fields are freed
or detached. Active compiled conditions and global-search field maps also validate
the actual field name against the requested binding, covering persistent fields
renamed across reopen without destruction. A rebuild exits the old iteration and
re-evaluates against the new arrays, avoiding changed-array loop bounds. Group
fields register with the same watcher. ApplyFilter and explicit
ResetFieldCache rebuild normally. Locale is snapshotted as a managed TFormatSettings
record and compared without allocating; differing bytes trigger recompilation.
Pointer differences for equal managed strings cause only conservative extra
recompilation. Copy-on-write protects the snapshot against in-place string edits.
Display formats/handlers are checked live, not cached. Filter/layout restoration
uses existing apply routes; provider routing and server SQL remain unchanged.
Validation failures retain the existing rollback/cleanup path and never install
an unvalidated compiled predicate.

## Verification and measurement plan

Freeze the original evaluator in a test-only unit, with provenance 6cdb18a; compare
accepted record identities on separate identical datasets, not counts alone.
Use independent exact/date expectations at boundaries and explicitly characterize
legacy precision defects. Exercise standard fields, special display hooks/formats,
calculated/lookup fields, NULLs, direct condition/locale edits, field replacement,
reopen, AND/OR, application callbacks and saved filters. No timing assertions.

The benchmark fixture must actually honor --dataset=fdmemtable (the old core
fixture always constructed a ClientDataSet). Correct this in BOTH reference and
candidate harnesses, add integer/Currency/LargeInt cases and independent identity
checks for numeric/date/string/compound predicates. Run 1K/10K/50K/100K, seed12345,
40 columns, Release, warmup2/samples5, diagnostics on, same host/session. New
opt-in counters separate condition compilation, typed dispatch, display fallback
and display reads. Baseline and candidate raw results remain separate from Phase2/A.

Final evidence, actual eligibility and deviations are recorded in
../audits/PHASE_3_CHECKPOINT_B.md. The aggregation prototype/design is separate;
no production aggregation redesign or mutation tracking is authorized here.

Group model edits use SetFilterGroups (or explicit ApplyFilter after caller-side
model edits), as in the existing API. This checkpoint does not add a record-mutation
tracker or claim to observe arbitrary edits to shared nested arrays between those
calls. ISO parser behavior remains unchanged pending a separate correctness decision.

Final implementation validates dataset/name bindings for actually evaluated
conditions and global-search fields. The watcher handles destruction; it is not
necessary to re-walk unused fields per record. ResetFieldCache marks invalidity
even while closed so the next active evaluation rebuilds. Dedicated failures
before the fixes demonstrate both persistent renames and inactive resets.
