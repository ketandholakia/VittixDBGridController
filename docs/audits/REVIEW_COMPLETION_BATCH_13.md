# Review completion batch 13: checkbox row selection

2026-12-02, Asia/Calcutta. The ordinary grid now supports opt-in checkbox input
over its native SelectedRows selection. The complete source review/release remains
open.

## Result

SelectionCheckboxes=True enables indicator checkboxes, dgIndicator and dgMultiSelect.
Clicking an occupied indicator cell focuses the grid, positions the native record
and toggles its bookmark while preserving other checks. Space/Ctrl+Space toggle
the current record outside an active inplace editor. Mouse/key callbacks run once,
including key cancellation/remapping. Header/blank clicks do nothing and edit/
insert-state checkbox actions never post or navigate. The active editor retains
its Space key.

SelectedRows remains the only selection store. Successful checkbox toggles refresh
selected totals immediately; explicit selected-scope acquisition and export/copy
share those native bookmarks. Native cell/arrow/range selection semantics continue
to apply, including clearing/replacing the selection on ordinary gestures. This
is not an independent persistent checklist or a header select-all feature.

Vittix.DBGrid.Selection owns native bookmark availability/context checks and styled
glyph drawing. The concrete grid owns presentation, buffered hit-testing, event
routing and lifetime. Painting temporarily changes only datalink ActiveRecord,
restoring it in finally; it does not navigate or scan records. The indicator width
and checkbox glyph use CurrentPPI without adding data columns or changing column
indices. Checked rows retain native selection colors so alternate-row styling
cannot overwrite their highlight background and make selected text unreadable.

Mode persists through DFM and an optional schema-v2 selectionCheckboxes layout key.
Default JSON omits the key; old layouts disable the mode. Checks/bookmarks are not
serialized. Disabling the mode retains native selection/options. Removing required
options or enabling the separate grouped view suspends checkbox presentation.

## Bookmark scope protection

Checkbox mode validates binding/activity, native filter/options/handler and
published index settings, plus grid filter metadata/global search, before checked
display, toggles, selected operations and controller refresh. A changed context
clears old checks. Controller filter/sort application also resets checkbox selection,
including a reapplication whose captured application context has no native version.
This does not change selection behavior when checkbox mode is disabled.

The CDS regression selects ID 1, filters it away and verifies that selected-scope
capture contains zero records; a stale positional match cannot silently export ID 2.
Page-backed datasets require active scoped bookmarks. Unsafe unscoped page selections
are disabled/cleared, and a new toggle prunes expired bookmarks in verified browse
state. Native checks are not persistent cross-page IDs. Shared writers and external
callback context not represented by native tokens still require ResetRowSelection.

See the [complete input/source contract](../design/CHECKBOX_ROW_SELECTION.md).

## Verification

Delphi 12 / compiler 36.0, tests/Verify-FinancialSafety.ps1:

| Configuration | Discovered | Passed | Existing ignores | Checkbox cases passed | Actual Firebird cases |
| --- | ---: | ---: | ---: | ---: | ---: |
| Win32 Debug | 1095 | 1093 | 2 | 42 | 23 |
| Win32 Release | 1095 | 1093 | 2 | 42 | 23 |
| Win64 Debug | 1095 | 1093 | 2 | 42 | 23 |
| Win64 Release | 1095 | 1093 | 2 | 42 | 23 |

Zero final failures/errors. All 20 rebuilds pass: four test executables, twelve
runtime/FD/design packages, two benchmarks and two arithmetic probes. Source,
package and test hashes remain unchanged during the matrix and match current
inputs. Existing financial, scope, clipboard, paging, grouping and formatting
regressions remain green. An actual Delphi 10.3 compiler was not exercised.

The 42 new cases cover native CDS/FDMemTable toggles and buffered mouse identity,
other-check preservation, double/header/blank clicks, keyboard cancellation/remap,
editor handoff, focus, edit/insert safety, inactive/nil/disabled sources, required
options, selected totals and independent selected-scope IDs, filter/rebind/sort
scope, unscoped/scoped paging, mode persistence, frozen-column geometry, grouped
view suspension, native selection behavior, controller removal and paint state.
A native render is inspected for checked/unchecked glyphs, indicator alignment and
readable selected text. This is one native rendering sample, not broad DPI/theme
or accessibility certification.

Evidence: [batch13](evidence/review-completion/batch13/) contains the final matrix,
verification manifest, native rendering and immediately preceding completed batch
12 source checkpoint hashes/changed-source overlay. This is a new API; no old-source
same-test failure count or historical performance comparison is asserted.

## Remaining work

Header bulk selection, cross-page ID checklists, grouped selection and a dedicated
accessibility provider are outside this stage. Wider source/backend contracts and
final release verification remain open. The next review feature is user-defined
summary expressions.
