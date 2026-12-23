# Review completion batch 9: native incremental aggregation

2026-12-02, Asia/Calcutta. The requested Count/Sum incremental stage is implemented
for the documented native sources and adds Avg using the same typed statistics.
The full review and production release remain open.

## Resulting behavior

The published IncrementalAggregation property defaults to False. Enabling it
admits unfiltered local native TClientDataSet and TFDMemTable Count/Sum/Avg work.
The optional FD runtime package/Provider.FireDAC unit registers memory support;
the core package has no FireDAC dependency. Direct engine Recalculate always
forces a full scan; controller refresh can reuse a certified committed cache.

Typed deltas retain Int64, legacy Currency scaled units, lossless legacy BCD and
admitted exact decimal results. Integer/scaled absolute bounds prevent transient
overflow from being bypassed. Uniform exact BCD headers and a same-header magnitude
bound preserve RTL precision/scale; header changes, carries and uncertain zero
representations rescan. Fixed-size BCD XOR state recovers the exact single
remaining native value without a per-row cache. Exact Currency retains its
existing unsupported source status. Approximate arithmetic is not relabeled exact.

A lazy dataset-owned mutation journal certifies native inserts, updates and
deletes using old/new typed values, row identity, committed record counts and
monotonic tokens. BeforeInsert captures counts before pending buffers change them.
Cancel, editing and scrolling do not apply deltas. Duplicate notifications,
validation failures, missing/mismatched tokens, handler replacement and uncertain
scope changes invalidate safely. Bulk writes coalesce to one scan on EnableControls.
A mutation during a full scan rejects publication rather than returning partial
results. Explicit refresh can recover a failed pending operation.

The journal chains application handlers and survives controller destruction so
external wrappers retain valid callback targets. Finally blocks preserve After
handlers when a fallback scan raises. All consumers are notified even if another
consumer fails. Consumers detach on destruction; source destruction clears engine
references. Default mode installs no aggregation event hooks.

Native filtered/distinct/unenforced-unique index views, ranges, master/detail,
application refinements, opaque navigation/calculation callbacks, explicit scopes,
queries, paged/custom/derived sources and unsupported operations use their existing
full-scan/provider routes. Source writes must go through the tracked instance;
shared external writers cannot be certified. See the
[full contract](../design/INCREMENTAL_AGGREGATION.md) for admission and examples.

## Final verification

Delphi 12 / compiler 36.0, using tests/Verify-FinancialSafety.ps1:

| Configuration | Discovered | Passed | Existing ignores | New incremental cases | Actual Firebird cases |
| --- | ---: | ---: | ---: | ---: | ---: |
| Win32 Debug | 908 | 906 | 2 | 86 | 23 |
| Win32 Release | 908 | 906 | 2 | 86 | 23 |
| Win64 Debug | 908 | 906 | 2 | 86 | 23 |
| Win64 Release | 908 | 906 | 2 | 86 | 23 |

All configurations report zero failures/errors. All 20 rebuilds passed: four test
executables, twelve runtime/FireDAC/design package builds, two benchmark builds and
two arithmetic probe builds. The verifier hashed all tracked/untracked source,
package and test inputs, verified no changes during the run and restored generated
tracked resources. A separate post-run check matched the manifest to current files.
This does not constitute execution under an actual Delphi 10.3 compiler.

The 86 new cases consist of 42 lifecycle/integer cases and 44 typed/native-adapter
cases. Thirty source/type/mode/operation combinations each perform 120 mutation /
cancel steps and compare against independent full scans, with zero additional
live scans in the admitted sequences. Comparisons include variant type and exact
status/kind/non-null/null counts/precision/scale. Exact decimal AVG scales 2, 8 and
28 are verified after cache reseeding.

Each native container separately holds 100,000 rows and performs 500 successful
posted edits with 500 delta updates and zero extra full scans, then matches an
independent full-scan oracle. A read-only FD clone supplies a separate cursor and
statistics; CDS oracles copy the packet. Neither oracle enables incremental mode.
These are observed traversal counts, not latency, heap profiling or a million-row
performance claim. DUnitX's reported leak count is not an independent heap audit.

## Matched checkpoint comparison

The retained integer-only development checkpoint predates FD memory/decimal
support; it is not original HEAD or batch 8. The same 44-case typed test unit
produces 7 passes and 37 failures, with zero errors, on Win32 Debug. All 44 pass
on every final configuration, and all 37 previously unsuccessful names are matched
explicitly in the comparison artifact. The retained test file hashes match.

The failures mostly assert missing cache admission, adapter presence, reseeding
and scan-count savings. They are not a claim of 37 historical wrong monetary
values. In particular, the checkpoint MemTable scale case performs 500 additional
full scans for 500 posts; the final code performs zero. The captured three-file
overlay reconstructs the checkpoint from final sources; every other source file
was verified unchanged between the checkpoint and final tree.

Evidence is retained in
[evidence/review-completion/batch9](evidence/review-completion/batch9/): the final
matrix manifest/XML/compiler logs, comparison.json, unchanged shared test unit,
before XML/log/build output and source overlay/hashes.

## Scope and next work

This completes the native Count/Sum stage and its Avg extension within explicit
admission boundaries. Incremental Min/Max, approximate sums, shared-writer
observation and broad million-row/latency/heap measurements remain outside that
scope. Conservative fallback is part of the implementation.

Next review stage: controller extraction, followed by the remaining professional
features and final release verification. No release, push or tag was performed.

## Stage2 verification extension — 2026-12-02

The original86-case batch and earlier evidence are unchanged. Stage2 adds20
fixed-seed cases x240 mutations using a separate bounded integer full scan and
rational half-even AVG expectation,across CDS/FD and legacy/exact modes for
COUNT/SUM/AVG/MIN/MAX. Initial incremental admission is asserted for admitted
operators;MIN/MAX remain full fallback. Existing mutation/source/configuration/
scope/failure and100K-row tests rerun in the final1555-discovered matrix.
See the [Stage2 audit](../releases/V2_3_0_STAGE_2_CORRECTNESS_AUDIT.md) and
[report](../releases/V2_3_0_RELEASE_STAGE_2_REPORT.md). This neither broadens
incremental admission nor replaces Stage3 process/scale/performance gates.
