# Data scopes for totals and exports

The scope APIs are additive. Existing provider interface GUIDs and transport
records are unchanged. A scope describes rows in the bound application's dataset
or query; it never means every row in a database table regardless of application
SQL restrictions.

| Scope | Rows included |
| --- | --- |
| `vdsCurrentPage` | Rows in the currently bound page/view, including its active local/server filtering. Without paging this is the current dataset view. |
| `vdsFilteredDataset` | All pages of the base source with the active grid conditions/global search applied. |
| `vdsEntireDataset` | All pages of the application's base query/dataset, excluding grid/local filters. Application SQL WHERE, parameters, macros and SQL-level limits remain in force. |
| `vdsSelectedRows` | Exactly the valid bookmarks in the current grid selection. Empty selection means zero rows, without a current-cell fallback. |
| `vdsDefault` | Compatibility routing: existing client/current-view behavior, with admitted server totals covering provider SQL scope even when no grid filter is active. Export retains its legacy loaded-view behavior. |

The default enum member is zero. Existing DFMs and option defaults retain their
meaning. Explicit export scope takes precedence over `ExportFilteredOnly`.
`ExportFilteredOnly=False` in compatibility mode still concerns the local view;
choose `vdsEntireDataset` to request an independent full-source export.

## Usage

```pascal
uses Vittix.DBGrid.Provider, Vittix.DBGrid.Provider.FireDAC,
     Vittix.DBGrid.Export.Engine;

Grid.Controller.Provider := TVittixFireDACProvider.Create(Query);
Grid.AggregationScope := vdsFilteredDataset;

Exporter := TVittixDBGridExporter.Create(Grid);
try
  Exporter.Options.Scope := vdsFilteredDataset;
  Exporter.Options.IncludeFooter := True;
  Exporter.ExportToCSV('all-filtered-rows.csv');
finally
  Exporter.Free;
end;
```

Use the same explicit scope for a footer and export when they must cover the
same rows. An explicit grid scope disables the legacy automatic selection-SUM
footer override. With `vdsSelectedRows`, the configured operation (COUNT, AVG,
etc.) is respected. Normal mouse/key selection changes schedule recalculation;
call `Controller.Refresh` after programmatically changing the selection.

The export dialog's **Rows to export** selector exposes these choices and saves
its choice. The compatibility checkbox is disabled for an explicit scope.

## Acquisition and execution

`Controller.OpenDataScope(Scope)` returns a caller-owned independent dataset.
Free it after use. It rejects an active edit instead of implicitly posting.

FireDAC creates another query on the same connection and transaction, retaining
current application parameters/macros and removing only fetch-based page limits.
The live SQL, cursor, page offset, selected bookmarks and fetch options remain
unchanged. Whole SQL scopes admit a single read-only SELECT with stored native
field accessors. DML RETURNING, SELECT INTO, CTE-leading statements (including read-only CTEs),
locking/write clauses and custom/derived field accessors do not qualify for this
independent SQL cursor.
A current-page operation remains available for the loaded view.

Application parameter changes are retained through subsequent filtering, sorting,
restoration, totals and full exports. Generated filter parameter names cannot
collide with application names: legacy routing declines and applies its client
fallback, while strict exact routing rejects before changing SQL. Reset/restore
the provider **before** replacing the application SQL text; a stale owned SQL
snapshot is refused by independent-scope admission.

The optional `IVittixScopedAggregateProvider` preflights an aggregate plan and
computes native SQL totals without inheriting RecsSkip/RecsMax. This makes
unfiltered server totals available without manufacturing a dummy WHERE. Unsupported
wrapper shapes (for example an ORDER BY) can select the independent full-cursor
plan before execution. A failed aggregate query never changes plan to a local
page scan. Counts, numeric policy, atomic publication and retry follow the existing
checked legacy/exact aggregation contracts.

`TVittixPagedDataSet` acquires pages through its existing loader into an independent
snapshot. It probes until the loader returns a partial/empty page, rather than
trusting a potentially stale TotalCount. Loader errors and cancellation discard
the incomplete snapshot. The live page packet/generation is not replaced, so its
bookmarks remain valid. Loaders must fill the supplied page dataset without
navigating or editing the live source. Native `TClientDataSet` and `TFDMemTable`
containers also support complete local snapshots. AutoInc values are copied as
stored integers, rather than regenerated in the snapshot.

Arbitrary datasets need an `IVittixDataScopeProvider` implementation to prove
full-source coverage. A loaded buffer is never silently substituted for a
requested full dataset. Page/selection snapshots require usable native fields
and bookmarks; missing/unsupported fields or stale selected bookmarks fail.
Selection is the grid's current valid selection, not persistent selection keys
across page reloads.

For portable client grid conditions, the filter engine is replayed on the
independent full source. Active application dataset Filter/OnFilterRecord
refinements cannot generally be replayed safely on an independent SQL/page
source and therefore reject; use a current-page scope or express the restriction
in the application's base SQL. Already complete local containers can capture
their filtered view. Display-dependent filtering callbacks are not cloned.

## Export results and limits

CSV, TSV, XLSX, HTML, XML, JSON and Text resolve fields from the operation dataset,
not from live grid Column.Field pointers. Export footers for explicit scopes are
computed from that same scope using a separate aggregation engine/column copy;
they do not borrow or overwrite live-grid totals. Source masks and numeric policy
are retained. FooterText and formatting callbacks keep their explicit override
roles.

An explicit scoped footer requires an untruncated export. MaxRows with a footer
rejects, and XLSX row-limit truncation cannot produce a footer for unexported rows.
Normal preview limits and compatibility behavior remain available. File exports
retain their atomic replacement and cancellation behavior.

An invalid filter remains latched until RefreshFiltering succeeds. Scoped exact
aggregation retains the trustworthy-native-source contract; copying a field does
not make a custom/derived or floating-backed Currency accessor exact.

Independent queries use the application's existing transaction isolation; this
feature does not create a database snapshot or commit/rollback an application
transaction. Concurrent database changes follow that isolation level. Full-scope
materialization (page loaders, local snapshots and portable client filtering)
uses memory proportional to the acquired rows. Large-scale streaming/memory and
incremental-aggregation work remains separate; no million-row memory bound is
claimed here.

Verification and remaining release limits are recorded in
[review completion batch 8](../audits/REVIEW_COMPLETION_BATCH_8.md).
