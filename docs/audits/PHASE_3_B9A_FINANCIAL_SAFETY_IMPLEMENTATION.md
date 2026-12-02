# B9-A financial safety implementation report

Date: 2026-12-01, Asia/Calcutta. Accepted starting commit:
`b4b69363e4bd139f6bab42f52325099575c56d82`.
Implementation: `d1b1ed3`; verified source commit:
`cfd827d40786a332fccea2f8fdc81530b9d14c8e`.
Subsequent closure changes contain evidence, projection utilities and documentation.

**B9-A is implemented and verified. Financial production release remains NO-GO.**
Only the owner's approved financial safety work was undertaken. B9-B, B9-C,
B9-D and Checkpoint C were not started. No push, tag, production database access,
installed Firebird replacement or database/field migration occurred.

## Corrections

| Ledger item | Implemented behavior | Independent evidence |
|---|---|---|
| FIN-018 | Clear/in-progress/failed exact calculations cannot expose an old valid generation. Build completed results separately and publish together. | First/middle/last callback failures on both containers; source navigation and bookmark restoration failures; reentrant getters, two columns, Null/Invalid footer, balanced controls/bookmarks and successful recovery. |
| FIN-018 provider publication | Rebuild current column/operation mapping without needing a prior client scan; missing provider entries become Unsupported rather than stale values. | Direct provider-result publication and empty response tests, changed column/operation, clear/close, plus an actual Firebird server column added before any client aggregation. |
| FIN-019 | Apply actual non-null/null counts to every supported mapped accumulator before Finish; AVG uses exact SUM/count. | Actual Firebird signed decimal SUM/AVG/MIN/MAX/COUNT, approximate AVG/counts, null/empty scopes and direct AVG independently expected as `249999998.672825`. |
| FIN-019 widened SUM | Accept a validated native BCD result when Firebird widens integral SUM beyond Int64; retain the decimal representation. | BIGINT `9223372036854775807 + 1` yields SUM `9223372036854775808`, AVG `4611686018427387904`, counts 2/1. No approximate conversion defines these expectations. |
| FIN-008 / FIN-013 source admission | Exact numeric arithmetic accepts known stored native accessors; unproven Currency/custom/derived numeric sources are Unsupported. Exact numeric relations reject custom getters before installation. | Both containers, signed Currency boundary inputs, calculated/internal-calc/lookup sources, volatile stored integer accessor (not read), malformed custom native BCD and recovery on a trusted source. |
| FIN-020 failure-scope protection | Exact provider SQL errors invalidate and propagate; dirty state permits retry. No client fallback can silently replace the failed server scope. Repaint is requested on failure. | Actual Firebird aggregate SQL error, Invalid/Null direct result and footer, controls usable, restore the valid request and recover correct AVG/counts. Legacy fallback remains unchanged. |
| FIN-021, newly confirmed | Explicit decimal AVG output scale 0..28 is honored. Minimum-eight scale applies only to the default policy. | Decimal 5/2, 7/2, -5/2, -7/2 at scale zero yield 2, 4, -2, -4; actual controller/server scale zero also verified. |

The failed-scan fix also nests controls cleanup outside bookmark restoration:
GotoBookmark/FreeBookmark errors cannot skip EnableControls. Original exceptions
propagate. In-progress getters see Invalid/Null; a failed computation never
publishes a partially completed result array. Successful retry publishes the new
generation, including all columns and count metadata.

The FireDAC provider builds its output in a local array and assigns the caller's
array only after mapping completes. Failed SQL leaves the out array empty. Exact
provider requests made by the controller request SUM for AVG and normalize using
the existing result/count contract and selected scale. Direct provider AVG uses
the existing default rounding policy. No interface signature was changed.

## Source trust and observable exact-mode changes

The shared numeric source predicate requires fkData and concrete standard
integral/BCD/FMTBCD field classes. The concrete FireDAC AutoInc class is explicitly
admitted: Delphi's source shows it adds generation settings without overriding
numeric getters; the existing AutoInc identity regression passes. Its exact
qualified identity is checked without adding a FireDAC dependency to the core
package. Custom descendants are not implicitly admitted.

TCurrencyField uses a floating-backed accessor and is not an authoritative source
of original scaled units. Exact SUM/AVG/MIN/MAX now publish Unsupported without
reading that accessor. Native stored TBCDField/TFMTBCDField remain the supported
representation for the verified money/decimal cases. Existing native BCD
validation still checks the representation. Count remains a nullness operation;
it does not assert exact numeric provenance. Float/Single/Extended fields remain
explicitly Approximate, and their supported provider counts/AVG divisor are fixed.

No trusted custom adapter API was introduced. Rejection closes the unsafe
admission claim; it does not repair a lossy dataset or prove arbitrary custom
data sources. Five B8 custom-invalid-source cases now check low-level malformed
BCD/conversion rejection, policy rejection at installation, latched invalid
publication and recovery using a trusted stored field. They no longer imply
that a custom getter with a valid TBcd header establishes trust.

Applications using exact Currency/custom/derived numeric arithmetic must use a
verified native stored representation or handle Unsupported. Applications must
handle propagated exact provider errors and may retry Refresh after correcting
the cause. The existing compatibility/default modes are unchanged.

## Fail-before / pass-after proof

An isolated detached worktree at accepted B9 `b4b6936` supplied the original
production source. Only the test program/project and two safety test units were
copied from the corrected checkout. Source/package equality to accepted B9 and
the shared test-file SHA256 values were checked. B8 custom-policy tests in the
before worktree retain their original expectations; all **32 new tests** are
identical before and after.

| Production source | Platform/configuration | Found | Passed | Failed | Errors | Ignored | Actual Firebird cases |
|---|---|---:|---:|---:|---:|---:|---:|
| Accepted B9 | Win32 Release | 696 | 662 | 32 | 0 | 2 | 12 |
| Accepted B9 | Win64 Release | 696 | 662 | 32 | 0 | 2 | 12 |
| B9-A | Win32 Debug | 696 | 694 | 0 | 0 | 2 | 12 |
| B9-A | Win32 Release | 696 | 694 | 0 | 0 | 2 | 12 |
| B9-A | Win64 Debug | 696 | 694 | 0 | 0 | 2 | 12 |
| B9-A | Win64 Release | 696 | 694 | 0 | 0 | 2 | 12 |

All six runs report zero leaked tests. The two inherited ignored tests are
explicitly reported; Firebird cases are **executed**, not environment-return
passes. Each of the same 32 case keys has two recorded before failures and four
after successes in [regressions.json](evidence/b9a/regressions.json), with failure
messages, executable hashes and shared test-source hashes. Raw XML, console
logs, availability records and build logs are committed beside that projection.

The 32 new cases cover six callback positions, two source-navigation failures,
bookmark failure, clear/close/changed columns, provider publication, four signed
Currency/container combinations, eight custom/derived/container combinations,
four decimal rounding ties and five actual Firebird cases. Expectations are
literal integers/decimal strings, record IDs and explicit status/count contracts;
client/server equality alone is not the oracle.

## Complete build and integration matrix

Delphi 12 / compiler 36.0, installed MSBuild. All **20 clean rebuilds** passed:

- Tests: Win32/Win64, Debug/Release (4).
- Runtime R, FireDAC FD and design-time D packages in all four configurations (12).
- Benchmark and standalone arithmetic-probe projects on both Release platforms (4).

The [manifest](evidence/b9a/matrix/manifest.json) records the measured commit,
compiled-source hashes, each build/test entry, test executable and client hashes.
The verification script checks source stability throughout and preserves
original tracked project resource bytes after MSBuild regenerates version
resources. Package source/resources have no committed changes.

Firebird 5.0.4.1812 actually ran against isolated GUID-named temporary databases
using the existing localhost service. Win32 used the installed matching client.
Win64 used a portable matching client from the official
[Firebird 5.0.4 x64 ZIP](https://github.com/FirebirdSQL/firebird/releases/download/v5.0.4/Firebird-5.0.4.1812-0-windows-x64.zip),
archive SHA256 `01E844FCE4D5F53272A76205DBC3A1BA4B782AB8E8EADCD808CDBCCD9CE13B72`.
The test-only TFDPhysFBDriverLink selects the matching library; connection
parameter text alone did not load the portable client. No service was installed
or replaced. Earlier B8/B9 Win64 environment limitations are historical; this
regression scope now has actual Win64 integration evidence.

## Compatibility and performance preservation

Legacy aggregation/filter defaults, existing method/interface signatures,
public aggregate/result record layouts, published properties, DFM/layout/saved
filter formats and successful supported Variant kinds are retained. One shared
numeric source helper is added to the existing numeric utility unit; there is
no new user-facing configuration switch. The complete suite includes the
existing lifecycle, serialization, filtering and provider ownership regressions.

Existing typed filter dispatch, compiled operands, cache/watchers, sorting and
export optimizations are retained. Filter arithmetic/reader hot loops were not
rewritten; the production filter change is its exact source-admission check.
No B9 native integral/scaled/validated-reader prototype was integrated.

Matched Win32 Release benchmarks use the unchanged B8 harness: two containers,
1K/10K/50K/100K rows, seven paired legacy/exact cases, two warmups/five samples,
diagnostics on. All 112 before/after keys retain identical verdicts and diagnostic
counts. All 56 exact cases pass in each version; 32 known legacy identity defects
remain visible in each version. Median paired duration ratio is **0.997**.
Original min/median/max and counter records are preserved in
`benchmarks/results/b9a/performance/`; no timing assertions were added.

Individual ratios range 0.600..1.894, so that median is not a universal latency
guarantee. Two further paired 100K rounds, including reversed execution order,
check the repeated-apply outlier; their raw results and summary are retained
separately. Their median paired ratio is 0.996; the FDMemTable repeated exact
case ratios are 0.954 and 0.989, so the original 1.894 outlier did not recur.
See [performance evidence](../../benchmarks/results/b9a/README.md).
The baseline harness reports `componentCommit=unknown` in a detached worktree
because its Git resolver expects a .git directory; the immutable baseline commit
and executable hashes are supplied separately rather than editing raw metadata.

## Reproduction, limits and stop gate

Run `tests/Verify-FinancialSafety.ps1` with matching client paths, then the
collection/projection commands in [the evidence README](../../benchmarks/results/b9a/README.md).
Raw compiler/test logs remain under `build/b9a-verification` as well as the
committed audit evidence. The isolated before worktree is retained under ignored
`build/b9a-before` for reproducibility.

FIN-018, FIN-019 and FIN-021 are closed for the verified contracts. FIN-008 and
FIN-013 unsafe admission is closed by conservative rejection. FIN-005 source
retention is not repaired; FIN-001..004 and FIN-006..007 legacy wrong-result
defects remain open. Exact server/auto filtering still rejects as before. The
production regression scope does not claim the B9 candidate binding matrix on
Win64, unrestricted INT128/DECFLOAT arithmetic, every backend/driver mapping,
unbounded count cardinalities or Delphi 10.3 verification. Existing public
Integer provider-count transport is not widened in B9-A.

**Stop after B9-A.** No incremental/cached aggregation, mutation tracking,
provider coalescing, pagination or other new architecture was added. Financial
production release remains **NO-GO**; subsequent checkpoints require a new owner
decision.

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
