# Review completion batch 8: explicit data scopes

2026-12-01, Asia/Calcutta. This completes the requested scope/totals/paged-export
stage for the documented source families. The full review and production release
remain open.

## Resulting behavior

Aggregation and export now share explicit CurrentPage, FilteredDataset,
EntireDataset and SelectedRows scopes, plus a compatibility default. Entire means
the application's base query/dataset: application SQL restrictions remain intact.
The grid publishes AggregationScope, export options publish Scope, and the export
dialog persists a Rows to export choice.

Unfiltered admitted FireDAC server totals no longer require a dummy filter and do
not inherit fetch paging. Full scopes use native SQL aggregates when admitted,
or select an independent full-cursor plan before execution. Execution failures
never substitute a loaded-page scan. Local native containers and the page-loader
dataset support independent snapshots; page-loader acquisition probes actual page
results rather than trusting TotalCount.

Exports in all seven implemented formats resolve fields from the operation
cursor. Explicit export footers calculate from that same scope using separate
column/aggregation state, preserving the live grid's totals. Explicit grid scopes
disable the legacy selection-SUM override and honor the configured operation.
Empty selection exports zero rows, and stored AutoInc IDs are copied rather than
regenerated. Source pages, bookmarks, cursor, SQL and fetch limits remain unchanged
by supported scope operations. Edits are not posted implicitly.

Application Filter/OnFilterRecord refinements on independent SQL/page sources
reject instead of disappearing. Whole SQL scope admission rejects writable or
unknown SQL shapes and untrusted/derived field accessors. An actual Firebird
INSERT RETURNING regression proves a full operation cannot repeat the write.

A context regression initially returned **180300 instead of 600** after the
application changed a base-query parameter. Current parameters/macros now govern
full totals/exports and survive subsequent filter/sort rewrites. Generated filter
parameters cannot overwrite application parameters: legacy routing declines to its
client route, and exact routing rejects in preflight. A stale owned base-SQL
snapshot is refused by scope admission; restore/reset the provider before replacing
application SQL. Filter/sort query transitions now suppress intermediate engine
teardown/aggregate publication.

## Verification

Final Delphi 12 / compiler 36.0 matrix: **822 discovered / 820 passed / 2 inherited
ignores** on Win32/Win64 Debug/Release, with zero failures/errors/reported leaked
tests. Each configuration executes **23 actual Firebird cases**, without
availability skips. All **20 clean rebuilds** pass: four test applications, twelve
runtime/FireDAC/design packages, two benchmark applications and two arithmetic
probes. Existing compiler warnings remain; the probes here are builds, not newly
claimed arithmetic executions. Captured final source hashes match the files.

The new scope fixture contains **41 passing cases per configuration**. It checks
page/full/filtered/selected sums, all export formats and scope-specific footers,
base WHERE/parameter retention, portable client-filter replay, selection identity,
AutoInc and Int64 digits beyond 2^53, cancellation and atomic file preservation,
query/loader failure recovery, stale paging counts, edit protection, unsupported
sources, and footer selection behavior. Firebird adds native decimal scope/filter
parity, visibility of an uncommitted application transaction without committing it,
and protection against write reexecution.

The scope selector also has 96/120/144/192-PPI bounds and caption-width checks.
These are geometry/text measurements, not native rendering, theme or live-monitor
certification. Broader visual release checks remain open.

An isolated development checkpoint, using the **same byte-identical scope test
unit**, reproduces **four failures / 37 passes / zero errors**. It is the scope
implementation immediately before the application-context corrections, not HEAD
or batch 7. Only Controller and Provider.FireDAC differ from final source; their
checkpoint files and hashes are captured for reconstruction. All four failing
cases pass in all final configurations. DUnitX compresses namespace XML differently
for a filtered run, so these cases compare by fixture plus case name.

The prior original-HEAD comparison is carried forward separately: all seven
shared historical test units remain byte-identical, and all **95 previously
unsuccessful shared cases** pass in each final configuration. The whole suites
are not identical; new API tests cannot be compiled against a source tree without
those APIs. No count of separate financial defects is inferred from these case
counts. Before/after test processes are serialized.

Evidence: [comparison and provenance](evidence/review-completion/batch8/comparison.json),
[final build/source manifest](evidence/review-completion/batch8/matrix/manifest.json),
[context checkpoint XML](evidence/review-completion/batch8/context-before/context-before.xml),
and the source snapshots/build/test logs alongside them.

The verifier now includes untracked, nonignored source/test inputs, so the new
scope test unit is hashed before a commit. No source changes occur during the
final matrix.

## Limits and remaining work

The supported-source, default-compatibility, callback, selection, memory and
transaction contracts are in [DATA_SCOPES.md](../design/DATA_SCOPES.md).
Materialized full scopes use memory proportional to their rows. This batch does
not establish a million-row memory bound, database snapshot isolation, persistent
selection across page reloads, arbitrary custom accessor replay, or universal SQL
backend support. DUnitX leak counts are not a process-heap audit.

Incremental aggregation, controller responsibility extraction, remaining
professional features, final source/backend contract reconciliation and final
performance/visual/IDE/installer/Delphi compatibility checks remain open. No
release, push or tag is performed.
