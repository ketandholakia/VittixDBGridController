# Review completion batch 7: bounded exact server filtering

2026-12-01, Asia/Calcutta. The full review and production release remain open.

## Implementation

Added the optional IVittixExactFilterProvider capability, with read-only admission
and a separate apply step. Existing interface GUIDs, public transport records,
filter enum ordinals and published defaults remain unchanged. The independent
interface declaration in shared tests verifies QueryInterface compatibility while
allowing those tests to compile against the original source.

FireDAC admits trusted stored native integer/BCD relations and ranges plus numeric
NULL tests. Integral predicates use the checked threshold rewrites; native decimal
relations require verified bounded Firebird precision/scale. Metadata validation
resolves the same first field entry as the SQL builder, rejecting a falsely typed
entry even if a later duplicate is correct. Unknown providers, display/equality
and global-search semantics, floating/Currency relations and custom/derived sources
remain unsupported by this strict server capability. Client exact mode retains
its documented wider contract.

Application Filter expressions, saved or subsequently replaced OnFilterRecord
callbacks, and OnValidateFilter refinements require client evaluation. They reject
before the controller detaches its hook or changes SQL. Query rejection/errors in
Server and Auto both invalidate totals and propagate without a client fallback.
The query/hook transition suppresses intermediate aggregation and engine teardown;
the completed server scope becomes authoritative before footer calculation resumes.

A rejected filter remains latched across plain controller Refresh, aggregation
numeric-mode changes and direct engine Recalculate. Public legacy records stay
empty and exact getters remain invalid until RefreshFiltering succeeds. A query
error can require restoring the source/connection before retrying.

Native four-place Firebird decimal MIN/MAX returned as varCurrency now preserve
scaled units when the source is a trusted TBCDField with scale at most four.
Floating projections and narrowing high-scale fields remain rejected. The legacy
provider also correctly applies a global-only filter with zero condition groups.

## Verification

Final Delphi 12 / compiler 36.0 matrix: **781 discovered / 779 passed / 2 existing
ignores**, zero failures/errors/reported leaked tests, on Win32/Win64 Debug/Release.
Each configuration executed **20 actual Firebird cases**, without availability
skips. All **20 clean rebuilds** passed: four tests, twelve runtime/FireDAC/design
packages, two benchmark applications and two arithmetic probes. Compiler warnings
remain; successful rebuild does not mean warning-free. All captured source hashes
still match the final files.

Regressions verify local/server/auto large-integer and high-scale decimal identity
and exact totals, integer scope changes, rejected native/display/global operands,
false field metadata, saved/replaced application callbacks, query errors, cleared
results, controls, absence of local scans/fallback, latched invalidity and recovery.
A development check exposed repeated invalid-operand errors during aggregation
mode changes after rejection; the final guards prevent that retry path.

Original fe19d92 production source with seven byte-identical shared test units
reproduces **85 failures and 10 errors**: **779 discovered / 682 passed / 2 ignored**.
All 95 unsuccessful shared cases pass in every final after configuration. These
counts combine corrected regressions, diagnostics/policy changes and newly enabled
capabilities; they are not 95 independent financial defects. The whole suites are
not identical: the baseline retains its original SQLBuilder tests, while after
has two additional API cases and revised CAST expectations. Before and after test
processes are serialized to avoid shared clipboard/INI interference.

Evidence: [comparison](evidence/review-completion/batch7/comparison.json),
[build/source manifest](evidence/review-completion/batch7/matrix/manifest.json),
[baseline XML](evidence/review-completion/batch7/before-tests.xml), and the four
final XML/build logs in the same evidence directory.

## Remaining scope

This is bounded numeric filtering support, not universal provider parity. Full
application/source/backend contracts, explicit current-page/filtered/entire/selected
operation scopes, unfiltered provider totals, paged full-dataset export,
incremental aggregation, controller extraction, remaining professional features
and final performance/visual/IDE/installer/compatibility checks remain open.
DUnitX reports of zero leaked tests do not replace process-level heap verification.
No release, push or tag is performed.
