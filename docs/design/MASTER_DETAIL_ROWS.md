# Master-detail expandable rows

Master-detail is an opt-in, read-only inline projection over native master
records. It adds expansion gutters, child column-header rows and detail records
beneath each expanded master. Synthetic rows never enter the master dataset.

```pascal
uses Vittix.DBGrid.MasterDetail, Datasnap.DBClient, Data.DB;

procedure TMyForm.LoadItems(Sender: TObject; const MasterKey: Variant;
  Details: TClientDataSet);
begin
  Details.FieldDefs.Add('Description', ftWideString, 100);
  Details.FieldDefs.Add('Quantity', ftInteger);
  Details.CreateDataSet;
  // Bind MasterKey to an independent query here, or supply application data.
  Details.AppendRecord(['Example item', 2]);
end;

Grid.OnLoadDetails := LoadItems;
Grid.MasterDetail.KeyField := 'ID';
Grid.MasterDetail.Enabled := True;
Grid.RefreshMasterDetail;
Grid.DetailView.ExpandMaster(Int64(42));
```

The admitted master sources are exact native TClientDataSet and TFDMemTable
classes with independent tracked views. FireDAC applications must include
Vittix.DBGrid.Provider.FireDAC to register the existing native view adapter.
Direct queries, paged wrappers, custom subclasses, clones, master-linked/nested
or ranged master views reject. An application can still load children from a
server through an independent query inside OnLoadDetails.

KeyField must be a stored native integer or TStringField/TWideStringField. Keys
must be unique and non-null in the accepted master view. Integer keys and loader
arguments retain Int64 digits; floating-point arguments reject. String identity
is case-sensitive ordinal text. Composite, decimal, floating, calculated and
lookup keys are outside this stage. The callback receives a captured key and must
use it to identify the parent; programmatic expansion does not navigate the
master source to that parent.

OnLoadDetails runs only for an uncached expansion. It receives an empty dataset
owned by the component. Define its schema, open it and populate it, leaving it
active in dsBrowse. Do not free or retain it. The component copies display values
and frees it after the callback. Cloned, linked/nested and ranged detail cursors
reject; use independent detail records. Each expanded master retains its snapshot
until collapsed, refreshed or invalidated. Collapsing releases the child snapshot,
so expanding it again reloads. ReloadDetails(Key) replaces that master's snapshot.
An active empty result shows child headers and a 'No detail records' row.

Click a master's + gutter, double-click its body, or press Enter/Space to toggle.
Right expands and Left collapses. Double-clicking the gutter does not toggle twice.
A DetailView.OnKeyDown handler can cancel an expansion key. Selecting a master,
child header or child record navigates the original master through a validated
bookmark; children have no independent editable cursor.

Public operations include ExpandMaster, CollapseMaster, CollapseAll,
ReloadDetails, ToggleMaster and NavigateRow. MasterKey(Index) and DetailRows[Index]
identify snapshot records; DetailRows and VisibleCount exclude the fixed title
row, whereas TStringGrid.Cells/Row include it. Valid, LastError, MasterCount,
ExpandedCount, ExpandedRows and BuildCount expose state. Child headers occupy the
same column slots/widths as masters; extra child fields add 120-pixel slots. Each
parent can supply its own child schema, with labels shown beneath that master.

MasterDetail.MaxMasters defaults to 100000 visited master records;
MaxDetailRows defaults to 1000 children per expansion; MaxExpandedRows defaults
to 10000 child records across expanded parents. Settings accept 1..1000000.
There must be 1..64 visible master columns and 1..64 detail fields. Display strings
are capped at 4096 UTF-16 units without splitting a surrogate pair. These are
record/field limits, not a fixed byte-memory guarantee. The loader may allocate
or fetch data before returning, and it must bound its own query/materialization.
Refresh scans the admitted master view; expanding uses captured identities and
loads only that master's children. Collapse/reflatten work on cached snapshots.

A source edit/insert invalidates the projection; the component never posts or
cancels it. A committed change, delete, rebind, close/free, filter, sort, layout or
configuration change clears expansions and requires a fresh master snapshot.
A short native timer refreshes browse-state invalidations; RefreshMasterDetail is
the synchronous API. A normal refresh preserves the source bookmark and balances
controls. If a callback changes the source context, it cannot publish a partial
snapshot or restore a bookmark into a different view. Source restoration failures
raise and leave the projection invalid. Source mutation pending after a failed
post is not an admitted snapshot.

Loading is synchronous and guarded against reentry. Changes to the master while
loading, or edits/mutations of detail records while display text is read, reject
publication. A failed expansion keeps the parent collapsed, retains other valid
expansions, exposes LastError/a hint and shows a red ! gutter marker for the failed
parent. Retry by expanding again. Public APIs raise; mouse/keyboard handlers retain
the error for the application. Disabling the mode during a loader callback defers
view destruction until the operation returns.

Master snapshots use DisplayText (including OnGetText) and memo content through
the existing renderer text helper. The view paints its own native palette,
selection and child-header bands. Ordinary OnDrawColumnCell/OnFormatCell,
word-wrap editors, checkbox bands, frozen-column behavior and conditional cell
styles are not reproduced in this projection. The ordinary grid's filter row and
checkbox UI are suspended while it is shown. Programmatic master filtering and
sorting remain available and discard expansion snapshots. Grouped presentation
has priority and suspends master-detail without erasing its configuration;
disabling grouping resumes collapsed masters.

Ordinary aggregation, selected scopes and exports continue to describe original
master records. Child amounts are not combined into master totals or exported as
master rows. There are no child subtotal formulas, editable details, grandchildren,
asynchronous fetching, retained cross-page expansion state or hierarchy exports
in this stage. The source remains editable through other application controls.

DFM and optional schema-v2 layout JSON persist only Enabled, KeyField and limits
(the optional `masterDetail` object). Old/default layouts keep the mode disabled.
Child data, expanded keys, errors and loader code are not serialized into layouts;
assign the event in application code/DFM. ResetLayout disables master-detail.

The feature demo has a 'Show master-detail rows' button in its status strip and
loads two independent sample order items per master. Both runtime package source
sets include Vittix.DBGrid.MasterDetail. Rebuild dependent packages. Verification
and remaining platform/release limits are in [batch 17](../audits/REVIEW_COMPLETION_BATCH_17.md).
