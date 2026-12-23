# Checkbox row selection

Set SelectionCheckboxes=True on TVittixDBGrid to draw a checkbox in each occupied
indicator cell. The property defaults to False. It enables dgIndicator and
dgMultiSelect; it does not add a field or data column to the dataset.

```pascal
Grid.SelectionCheckboxes := True;
// Optional: totals over the checked records.
Grid.ColumnInfo.FindByFieldName('Amount').AggregationType := vatSum;
Grid.AggregationScope := vdsSelectedRows;

// Programmatic equivalents:
Grid.ToggleCurrentRowSelection;
Checked := Grid.IsCurrentRowChecked;
Grid.ResetRowSelection;
```

The selection store is the existing SelectedRows bookmark list. Checkbox clicks,
native multiselection, scoped totals, selected-row exports and clipboard selection
therefore share the same records. No separate checked-ID list is maintained.

## Input and painting

A left click in a populated indicator cell focuses the grid, positions the dataset
on that buffered record and toggles its bookmark, preserving other checks.
Ctrl/Shift are unnecessary for individual checkbox clicks. A double-click sequence toggles once. The indicator
title and unoccupied cells do nothing; there is no select-all checkbox in this
stage. Space or Ctrl+Space toggles the current row. The associated KeyPress is
consumed outside the inplace editor so type-ahead search does not receive it.
An active inplace editor retains its Space key.

OnMouseDown is delivered once for the intercepted click. OnKeyDown is delivered
once for the intercepted key; setting Key=0 cancels, and remapped keys are processed
without calling the handler a second time. Ordinary data-cell clicks, arrows,
Shift selection, tabbing and other VCL gestures keep their existing selection
semantics. In particular, an unmodified arrow or data-cell click can replace or
clear the native multiselection. This is the normal grid selection model with
checkbox input, rather than a separate persistent checklist.

Checkbox actions require an active, nonempty, enabled grid in dsBrowse with a
valid nonempty bookmark. Edit/insert states disable toggling; an indicator click
does not post, cancel or navigate that edit. Disabled/unsupported rows retain
disabled glyphs. Painting uses the native datalink's buffered ActiveRecord in a
try/finally and restores it; it does not navigate or scan the dataset. Checked
rows retain selection coloring so alternate-row/conditional styles cannot turn
selected text into white text on a light stripe.

The indicator expands to 22 logical pixels with a centered, clipped checkbox
glyph. Width/glyph sizing use CurrentPPI, and the active VCL style service draws
the checkbox, with a native DrawFrameControl fallback. Existing data column indices,
freezing and footer geometry continue to include exactly one indicator offset.
The native arrow/edit marker is replaced while this presentation is active.

Disabling the property restores native indicator layout and keeps the existing
selection and options. Removing dgIndicator or dgMultiSelect yourself suspends
the checkbox presentation. Assigning SelectionCheckboxes=True again restores
the required options. Grouped presentation temporarily suspends checkboxes;
synthetic group bands are not selectable native records.

## Selection scope and correctness

Enabling checkbox mode also validates native bookmark scope before display,
toggle, controller refresh, selected-scope acquisition and export/copy iteration.
Dataset binding/activity, native Filter/Filtered/options/handler, published
IndexName/IndexFieldNames, grid filter metadata and global search identify that
scope. A changed context clears its old selection rather than interpreting old
bookmark positions as different records. Controller filter/sort application also
resets the selection, including a reapplication of the same filter definition.

This matters for CDS filtering: native bookmark ordering can change while the
bookmark list still appears to contain a matching position. A regression verifies
that a checked ID 1 cannot become exported ID 2 after filtering it away. External
filter/display callbacks or shared writers can capture state that has no native
version token. Call ResetRowSelection before replacing that context or rebuilding
data in place. Custom sources must honor their stable-bookmark contract.

Known page-backed datasets implementing IVittixGlobalPageScroll require active
page-scoped bookmarks. For TVittixPagedDataSet this means VirtualScroll=True, a
known TotalCount and no state that suspends GlobalScrollActive. Checkbox operations
are disabled and selection validation clears unsafe native bookmarks otherwise.
An explicit toggle prunes expired bookmarks through SelectedRows.Refresh after
verifying browse state. Checks do not form a persistent cross-page ID selection.
If a page is replaced before a new toggle, existing strict selected-scope handling
can reject expired bookmarks; reselect on the current page.

Successful checkbox toggles refresh controller totals immediately. Programmatic
SelectedRows changes should use the existing controller refresh when immediate
totals are needed. ResetRowSelection clears the list and refreshes when its count
changed. ValidateRowSelection checks the current scope without navigating records.
IsCurrentRowChecked reports the current record only when checkbox presentation
is active.

## Persistence and boundaries

SelectionCheckboxes streams through DFM. The optional schema-v2 layout JSON key
selectionCheckboxes is emitted only when True; older layouts default to False.
Only presentation mode is persisted. Bookmarks/checks are transient, and enabling
the option does not change export or aggregation scope automatically.

This stage covers per-record checkbox input on the ordinary grid. Header select-all,
a separate checklist surviving arbitrary native selection gestures, cross-page
key selection, grouped band selection and a new accessibility provider are not
implemented. One native render and geometry regressions are retained; broad
DPI/theme/accessibility certification remains part of release verification.
