# Review completion batch 17: master-detail expandable rows

2026-12-02, Asia/Calcutta. This stage adds an opt-in native read-only master-detail
projection with lazy child loading. The complete source review and release remain
open.

## Result

Grid.MasterDetail stores the mode, key field and row limits. OnLoadDetails receives
an exact captured parent key and a component-owned empty ClientDataSet; the
application defines and populates independent child records. The view copies and
releases that temporary dataset. Masters start collapsed. Expansion inserts child
headers and records inline, collapse releases their snapshot, and reload/retry is
explicit. Empty results have a distinct row. Native gutter/keyboard/body-double-
click actions work without a double gutter toggle; application key handlers can
cancel. A failed loader retains other expanded parents and publishes LastError,
a hint and a red parent error marker.

Admitted master sources are exact native ClientDataSet/FDMemTable classes with
independent tracked views and unique, non-null stored integer or string keys.
Int64 identities above 2^53 retain their digits; floating arguments reject.
Clones, linked/nested/ranged views, arbitrary source subclasses and direct query
masters reject. Details must also be independent native records. Three configurable
limits bound visited masters, per-parent children and total expanded children;
field counts and copied text lengths are bounded separately.

The read-only projection owns synthetic rows rather than modifying the live
source. Parent selection uses validated original bookmarks. Source edit/insert,
mutation, filter/sort, rebind, close/free, layout and configuration changes discard
expansions. Reentry and changing source/detail contexts during loading reject
publication. Source edits are not implicitly posted/cancelled. Disabling from a
loader defers destruction until the operation returns. Original master totals,
selected scopes and exports exclude child rows.

DFM/optional schema-v2 JSON persist only configuration. Expansion state, child data,
errors and callbacks are not stored in layouts. Grouped presentation temporarily
suspends master-detail; the ordinary filter/checkbox bands are suspended while the
projection is shown. The feature demo has a status-strip toggle and lazy sample
order items. Both runtime package source sets include the new MasterDetail unit.
See the [source, loader, limits and lifecycle contract](../design/MASTER_DETAIL_ROWS.md).

## Verification

Delphi 12 / compiler 36.0, tests/Verify-FinancialSafety.ps1:

| Configuration | Discovered | Passed | Existing ignores | Master-detail cases passed | Actual Firebird cases |
| --- | ---: | ---: | ---: | ---: | ---: |
| Win32 Debug | 1339 | 1337 | 2 | 69 | 23 |
| Win32 Release | 1339 | 1337 | 2 | 69 | 23 |
| Win64 Debug | 1339 | 1337 | 2 | 69 | 23 |
| Win64 Release | 1339 | 1337 | 2 | 69 | 23 |

Zero final failures/errors. Verification input hashes match current source,
package and test files. Both 69-case visual-fixture runs pass and produce
identical inspected captures. The standard matrix passes twenty rebuilds: four test executables, twelve runtime/FD/design
packages, two benchmarks and two arithmetic probes. Four additional feature-demo
builds use final source. Native shown-form captures and matching fixture runs cover
Win32/Win64 Debug; they show multiple expanded masters, distinct child headers,
exact child integer text and collapsed gutters. This is native visual sampling,
not broad DPI/theme/IDE certification.

The 69 cases cover lazy loading/cached expansion, collapse/reload/empty children,
multiple parents, exact integer/case-sensitive string keys, invalid/duplicate/null
keys, source/detail limits, parent navigation, edit/insert protection, mutations,
equal-count filter changes, sorting/rebinding, close/free, reentry, disabling during
load, failed/rejected/cloned/changing detail data, native scope/totals separation,
source display/restore failures, DFM/JSON defaults, configuration copying,
group/filter/checkbox integration, keyboard/mouse actions, layout and rendering.
The master sum remains exactly 100 despite large child amounts, and selected scopes
continue to contain only selected original masters.

A final review added three edge cases after the first green matrix. The identical
69-case fixture against the earlier implementation in this batch reproduced two
failures: stale master cell text remained after invalidation, and a filter change
inside a display callback restored an old-view positional bookmark, moving from
the callback's chosen ID 3 to ID 4. The final code clears all placeholder cells,
checks source view/row identity after callbacks and restores bookmarks only while
the original context remains valid. Both regressions pass in the retained matrix.
The pre-fix unit overlay, XML/log and matching fixture hash are preserved in
`edge-before/`. This is a within-batch comparison, not an original-HEAD or completed
batch-16 same-fixture failure count.

Evidence: [batch17](evidence/review-completion/batch17/) contains final matrix logs,
XML/hashes, demo input/build evidence, native captures, fixture verification,
completed batch-16 working-tree source checkpoint hashes/changed-source overlay,
and the two-case within-batch reproduction. Batch 16 remains uncommitted at this
checkpoint; the source manifest's historical HEAD is not the tested source bytes.
No historical speedup or old-API same-fixture failure count is asserted.

## Remaining work

The next review feature is column band headers. Editable/nested details,
asynchronous providers, direct query masters, cross-page expansion state,
child subtotals/hierarchy export and reproduction of ordinary custom formatting,
wrapping/frozen-column behavior inside this projection remain separate. Actual
Delphi 10.3 compilation, broad DPI/style/IDE checks, wider source/backend financial
contracts, scalability/memory certification and final release verification remain
open. Rebuild dependent packages; source/DFM additions do not promise binary
compatibility.
