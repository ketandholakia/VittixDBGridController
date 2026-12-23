# Native grouped rows and subtotals

Grouping is an opt-in, read-only projection inside TVittixDBGrid. The normal
TDBGrid and its datasource remain bound to the application's records. A separate
TStringGrid view owns synthetic group headers, detail rows and subtotal rows;
synthetic rows never enter the dataset or its normal footer calculations.

```pascal
uses Vittix.DBGrid.ColumnInfo, Vittix.DBGrid.Grouping,
  Vittix.DBGrid.Exact.Aggregation;

Grid.Controller.AggregationNumericMode := vanExact;
Grid.ColumnInfo.FindByFieldName('Amount').AggregationType := vatSum;
Grid.Grouping.Fields.Add('Region');
Grid.Grouping.Fields.Add('Team');
Grid.Grouping.Enabled := True;
Grid.RefreshGrouping; // synchronous, reports validation/build errors to caller

Grid.GroupingView.CollapseAll;
Grid.GroupingView.ExpandAll;
Grid.Grouping.Enabled := False; // return to the normal editable grid
```

Native FDMemTable applications must include Vittix.DBGrid.Provider.FireDAC (the
existing optional FD package) to register their native mutation/view adapter.
ClientDataSet registration is available in the core package.

## Rows, ordering and interaction

One to eight distinct stored fields define the hierarchy. Each group owns child
groups in first-encounter order. Noncontiguous records with the same typed key
merge into the same group; details keep their relative source order within the
leaf group. The source index/sort is not changed to achieve grouping.

String keys are case-sensitive ordinal strings, independent of database collation
and DisplayText. Null and empty strings are distinct when the native source retains
them. Integer/Currency/BCD keys use native digits; floating keys use their finite
Double representation. Date/time keys use native values, normalizing negative
TDateTime fractions. Boolean and native SQL timestamp keys are also supported.
Group labels use DisplayLabel/DisplayText, so visually identical labels can still
represent different native keys. Length-prefixed paths avoid delimiter collisions.
Custom/calculated/lookup keys and unsupported field classes reject the build.

Double-click a header, or press Enter/Space on it, to toggle its subtree. Headers
show descendant record counts. Collapsed headers retain summary results and do
not rescan the source. Subtotals appear after expanded groups at every level;
ShowSubtotals=False hides those bands. Collapse preferences are local to the view,
survive refreshes for matching paths, and reset on definition/source changes,
ExpandAll or disabling grouping. They are not persisted across sessions.

Selecting a detail moves the original dataset through its saved native bookmark.
Headers and subtotal bands do not navigate. The view has no inplace editor, and
the underlying grid suppresses its editing/type-ahead shortcuts while grouped.
Editing can still be performed through an application's other controls. Grouping
never posts or cancels that edit: it invalidates its snapshot and waits for browse
state. RefreshGrouping during an edit raises EVittixGroupingError.

## Subtotal arithmetic

ColumnInfo.AggregationType selects Count, Sum, Avg, Min or Max for each visible
column. Group results use checked native exact accumulators independently of
the whole-grid footer's numeric mode. Count counts non-null values (zero for an
all-null group); header record counts include null rows. Sum/Avg/Min/Max support
trusted stored numeric classes and native Currency. Other summary types report
Unsupported rather than converting display text into a number.

Integer and Currency sums can promote to bounded BCD when their native sum domain
is exceeded. BCD precision/scale limits and average output policy follow the
existing exact accumulator. Grid.Controller.ExactAvgOutputScale supplies the
average scale. Approximate float sources remain approximate. Null values do not
contribute to numeric sums or extrema. Min/Max compare native candidates without
adding unrelated values, so an overflowing decimal Sum does not prevent a valid
independent Min/Max.

Overflow/Unsupported/Invalid states are displayed explicitly; they never publish
a wrapped or stale numeric value. Summary(Index, ColumnIndex) returns the typed
TVittixExactAggregateResult for any visible row's group. Indices are zero-based;
GroupRows excludes the fixed title row. The normal TStringGrid.Cells/Row indices
include that title row. A column's metadata DisplayFormat formats valid totals;
detail cells retain the native field DisplayText.

The normal footer continues using its existing aggregation settings and scopes.
Set its numeric mode appropriately when configuring high-precision source totals,
as in the example. Enabling grouped presentation does not change that contract.

## Refresh, lifetime and source contract

This stage admits independent native TClientDataSet and registered TFDMemTable
views with stable bookmarks and intact native mutation hooks. Query/provider/page
datasets, descendants, cloned/master-detail/nested views, ranges and unsupported
native index/change-status configurations reject explicitly. Grouping covers the
current admitted source view, including native filters and grid client predicates;
it does not acquire a full-dataset provider cursor.

A private datalink observes binding/state/record changes; the dataset-owned native
mutation journal tracks committed writes and preserves application event chains.
After a write, old group rows/totals are removed immediately. A one-shot VCL timer
coalesces refreshes. Native scroll/read notifications may reuse a snapshot only
when its mutation token, record count, filter/options/handler and native index
identity still match. Scrolling and collapse do not require a grouping scan in
that admitted unchanged view. The journal's existing event/lifetime contract and
limitations are described in [incremental aggregation](INCREMENTAL_AGGREGATION.md).

Call RefreshGrouping after changing aggregation metadata, display callbacks,
externally captured filter context, or data through another shared writer/API
that does not emit tracked native mutations. Such external context has no native
version token. Standard column layout changes invalidate the projection.

Each refresh scans once, builds a candidate hierarchy, restores the bookmark and
balances DisableControls/EnableControls before publishing. Failed refreshes clear
all result rows and expose LastError. Explicit calls re-raise; the timer records
the error without an automatic retry loop or dialog. Correct the input and call
RefreshGrouping to retry, or let a later settings/data change schedule a retry.
Close/rebind/destruction clears stale references, and the runtime child view is
freed before grid metadata/controller teardown. Paint and expand/collapse do not
scan or position the dataset. Application display/filter callbacks must not mutate,
destroy or rebind the source/grid while a refresh is reading it.

MaxRecords defaults to 100000 and caps visited records per refresh; excess rows
fail explicitly. Snapshot memory holds visible-column display strings and native
bookmarks plus group statistics. Build work scales with rows × grouping depth ×
visible summary columns, and the flattened view additionally holds visible rows.
This is materialized grouping, with a 10000-row independent-total regression;
million-row scalability, heap profiling and general cursor virtualization remain
separate work.

## Persistence and current boundaries

Grouping.Fields/Enabled/ShowSubtotals/MaxRecords stream through DFM and an optional
schema-v2 layout JSON grouping object. Default layout JSON omits the object; older
layouts load with grouping disabled. Invalid grouping JSON is rejected before
applying the parsed layout. This does not make the entire existing layout-apply
operation transactional. Runtime child controls, bookmarks and collapse state are
not serialized.

The grouped view uses its own readonly painting/input surface. Native custom cell
painting/OnFormatCell, inplace editors, native selected-bookmark multiselection,
frozen columns, header sorting/menus and clipboard shortcuts remain features of
the ordinary grid. Programmatic filter/sort and column changes can still change
the source and trigger refresh. Existing exports continue exporting source rows
and normal scoped footers; group bands are not included. Grouped editing, band
export/printing, drag-to-group UI, arbitrary provider sources and broad DPI/theme
certification are outside this first native grouping stage.
