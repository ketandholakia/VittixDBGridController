# Vittix.DBGrid

**Vittix.DBGrid** is a modern, feature-rich replacement for Delphi's standard `TDBGrid`, built for professional VCL applications that need advanced data visualization, extensibility, and performance.

---

## Screenshot

![Vittix DBGrid Screenshot](docs/ss1.png)
![Vittix DBGrid Screenshot](docs/ss2.png)
![Vittix DBGrid Screenshot](docs/ss3.png)

> Example showing sorting, filtering, footer aggregations, and column chooser enabled.

---

## Features

- Multi-column sorting engine
- Advanced filtering with popup UI, operator syntax and saved OR-group filter sets
- Opt-in paste of spreadsheet cells, validated before anything is written
  ([details](#pasting-cells))
- Translatable menus, dialogs and messages ([details](#localization))
- Opt-in tooltips for cell text that does not fit (`CellTooltips`)
- Opt-in checklist filter: tick the values to keep, with search
  ([details](#checklist-filter))
- Opt-in column filter row with Enter-to-apply drafts and inline errors
  ([guide](docs/design/COLUMN_FILTER_ROW.md))
- Optional server-side filtering/sorting (SQL WHERE/ORDER BY via FireDAC; pluggable providers)
- Opt-in FireDAC query paging and VCL navigation bar for large datasets ([API guide](docs/API.md#firedac-query-paging))
- Page-backed dataset with optional automatic page-boundary navigation and a VCL bar for other data sources ([API guide](docs/API.md#page-backed-datasets-from-other-sources))
- Aggregation engine (SUM, COUNT, AVG, MIN, MAX)
- Footer panel with live calculations and selection aggregates
- User-defined decimal summary expressions such as SUM(Qty*Price), including
  grouped/scoped footers ([guide](docs/design/SUMMARY_EXPRESSIONS.md))
- Typed conditional formatting: numeric/date comparisons, ranges, null checks and
  application callbacks ([guide](docs/design/TYPED_CELL_CONDITIONS.md))
- Opt-in native read-only row grouping with nested headers, expand/collapse and
  typed subtotals ([guide](docs/design/ROW_GROUPING.md))
- Opt-in checkbox row selection sharing native selection totals and exports
  ([guide](docs/design/CHECKBOX_ROW_SELECTION.md))
- Per-column word wrapping and configurable multi-line data rows, including memo
  content ([guide](docs/design/MULTILINE_CELLS.md))
- Lazy master-detail expansion with stable parent keys and independent read-only
  child rows ([guide](docs/design/MASTER_DETAIL_ROWS.md))
- Nested column band headers above native leaf titles, with scrolling/frozen
  geometry and persistence ([guide](docs/design/COLUMN_BAND_HEADERS.md))
- Runtime column chooser
- Opt-in column settings dialog: captions, fonts, colors, alignment, order,
  formats and totals, saved in layouts ([details](#column-settings))
- Column freezing at the left and right, with layout persistence
- Header sort arrows, multi-sort index, filter funnels, hover filter button and a
  right-click header menu (sort/filter/freeze/chooser/settings/auto-fit), with double-click
  column-border auto-fit
- Per-column popup editors: pick list, searchable lookup, masked numeric with validation
- Incremental search (type-ahead locate) with a footer hint
- Copy cell or selected rows to the clipboard (Ctrl+C / Ctrl+Shift+C)
- Export to CSV, TSV, XLSX, HTML, XML, JSON, Text, PDF and clipboard
- VCL Styles aware footer, filter popup and export dialog
- DUnitX regression suite (1708 tests discovered; two existing headless ignores)
- Controller-based architecture
- Pure Object Pascal (Delphi VCL)

Client aggregation performs a full dataset scan per recalculation. Per-column
filters are compiled once and evaluated per row, so large client-side views
stay fast; incremental aggregation for very large datasets is on the
[roadmap](docs/ROADMAP.md) (item 3.1).

Current review completion work adds checked legacy integral/Currency/BCD
aggregation: overflow or decimal precision loss raises instead of publishing a
wrapped or approximate total. For wider native decimal values, use
`Grid.Controller.AggregationNumericMode := vanExact` (declared in
`Vittix.DBGrid.Exact.Aggregation`). Exact arithmetic requires supported native
stored sources; floating-backed Currency/custom numeric getters are unsupported.
Server footer AVG now uses native SUM/count and the client representation policy.
Failed authoritative provider totals clear all results and raise; they cannot
substitute a limited local scan. Native decimal values must retain their legacy
Currency representation or use exact aggregation. Approximate SQLite decimal
SUM/MIN/MAX is rejected; native COUNT/date results remain available. Raw provider
FetchAggregates values retain backend SQL semantics; use the classified exact
provider capability for direct financial calculations.

Financial production release remains **NO-GO** while exact server routing,
source/scope contracts and remaining release checks are open. Current verification and
the complete remaining scope are in the [completion tracker](docs/audits/REVIEW_COMPLETION_TRACKER.md).

---

## Package Structure

The component is delivered using Delphi runtime and design-time packages.

### Runtime Package

```text
VittixDBGridControllerR.dpk
```

Contains all runtime logic required by applications:

- Core `TVittixDBGrid` implementation
- Sorting engine
- Filtering engine
- Aggregation engine
- Footer panel logic
- Column metadata and controller logic
- Custom editors
- Export engine and dialogs

This package must be included with your application.

---

### Design-Time Package

```text
VittixDBGridControllerD.dpk
```

Provides IDE integration and component registration:

- Registers `TVittixDBGrid` in the Tool Palette
- Enables design-time support
- Depends on `VittixDBGridControllerR.dpk`

---

## Main Units

- `Vittix.DBGrid.pas`
- `Vittix.DBGrid.Controller.pas`
- `Vittix.DBGrid.ColumnInfo.pas`
- `Vittix.DBGrid.ColumnChooser.pas`
- `Vittix.DBGrid.ColumnStyle.pas` - Column fonts, colors and alignments
- `Vittix.DBGrid.ColumnSettings.pas` - Column settings, without the dialog
- `Vittix.DBGrid.ColumnSettings.Dialog.pas` - Column settings dialog
- `Vittix.DBGrid.Sort.Engine.pas`
- `Vittix.DBGrid.Filter.Engine.pas` - Filtering engine
- `Vittix.DBGrid.Filter.Popup.pas` - Filter popup UI
- `Vittix.DBGrid.Aggregation.Engine.pas` - Aggregation engine
- `Vittix.DBGrid.FooterPanel.pas` - Footer rendering
- `Vittix.DBGrid.Editors.pas` - Custom editors
- `Vittix.DBGrid.Styles.pas` - VCL style color resolution
- `Vittix.DBGrid.Strings.pas` - Translatable texts
- `Vittix.DBGrid.Paste.pas` - Pasting spreadsheet cells
- `Vittix.DBGrid.Export.Engine.pas` - Export engine
- `Vittix.DBGrid.Export.Dialog.pas` - Export dialog
- `Vittix.DBGrid.Reg.pas` - Design-time registration

---

## Requirements

- Delphi 10.3 Rio or newer (compiling on older versions stops with a clear
  error from `Vittix.DBGrid.Defines.inc`). Delphi 12 Athens is the only
  CI-verified target (build + test suite on Win32/Win64); Delphi 10.3 Rio
  compiles with the compiler-version flags in `Vittix.DBGrid.Defines.inc`
  and ships project files in `packages\D10_3` (see *Installation*), but it
  is not exercised by CI. Win32 is the supported
  package/demo/installer target and
  the CI also builds and runs the suite on Win64. `ColumnInfo` is published
  and streamed for design-time editing; transient runtime state is not
  stored. DPI scaling uses `CurrentPPI`/`ScaleForPPI` for the header glyphs
  and footer.
- VCL framework
- `Vcl.DBGrids`
- `TDataSet` descendants such as FireDAC, ClientDataSet, BDE, ADO, and third-party datasets

> Sorting uses the dataset's `IndexFieldNames` mechanism. Datasets that do
> not publish `IndexFieldNames` (for example `TADODataSet`) raise a clear
> `EVittixSortError` when a sort is applied instead of silently doing
> nothing. On a header click the sort state is rolled back and the error
> is reported through `OnSortError` when a handler is assigned, or
> re-raised otherwise. `TClientDataSet` descendants get true descending
> indexes; other datasets use the FireDAC-style `:D` suffix.

---

## Installation

### Recommended (Package Installation)

> **Delphi 10.3 Rio:** use the project files in `packages\D10_3` instead of
> the ones in `packages` (same order: R, then FD if you use FireDAC, then D).
> Delphi 12 uses the files directly in `packages`.

1. Open the runtime package:

```text
VittixDBGridControllerR.dpk
```

Build the package.

2. Open the design-time package:

```text
VittixDBGridControllerD.dpk
```

Install the package.

3. Restart Delphi.

The `Vittix.DBGrid` component will appear in the Tool Palette.

---

### Manual Installation (Source Only)

1. Add the source folder to the Library Path.
2. Add the required units to your project.
3. Compile.

> Manual installation does not include design-time support.

---

## Basic Usage

```pascal
uses
  Vittix.DBGrid;

var
  Grid: TVittixDBGrid;
begin
  Grid := TVittixDBGrid.Create(Self);
  Grid.Parent := Self;
  Grid.Align := alClient;
Grid.DataSource := DataSource1;
end;
```

---

## Export

`TVittixDBGridExporter` (drop it next to the grid, or use the grid's export
dialog) writes the visible/selected columns of the bound dataset:

| Format | Notes |
|--------|-------|
| `vefCSV` / `vefTSV` | RFC 4180 quoting, formula-injection neutralization for text |
| `vefExcelXLSX` | Built-in SpreadsheetML writer; typed cells (numbers, booleans, date/time serials with styles), empty cells for NULLs, column widths |
| `vefHTML` | Styled, print-friendly table with display formatting |
| `vefXML` / `vefJSON` | Typed values (numbers, `true`/`false`, `null`); JSON parses cleanly |
| `vefText` | Fixed-width text |
| `vefPDF` | Driver-independent raster PDF pages with repeated headers/bands, wrapping and scoped totals |
| `vefClipboard` | Any text format to the clipboard |

PDF printing: `Exporter.ExportToPDF('C:\Reports\grid.pdf')`. Configure
`Exporter.PDFOptions` for title, A4/Letter, portrait/landscape, font, DPI and
margins. The export dialog offers PDF; the feature demo has **Print PDF...**.
PDF text is rasterized, so it is not searchable/selectable. See the
[scope, formatting and layout contract](docs/design/GRID_PDF_PRINTING.md).

For a browser-based print preview, call
`Exporter.OpenHTMLPrintPreview('C:\Reports\grid.html')`. The method saves the full HTML file at the
chosen path and opens it with the system browser; print from the browser.

Options (`Export`): `ExportVisibleOnly`, `ExportFilteredOnly`, `IncludeHeaders`,
`IncludeFooter` (aggregation/footer text row), date/time/float/currency
formats, delimiter/quote/encoding, and an `OnProgress` callback with
cancellation.

Behavior worth knowing:

- **Machine-readable vs display formats.** CSV, TSV, XML, JSON and XLSX
  write numbers with full precision and an invariant decimal separator.
  HTML and Text keep the configured display formats (`FloatFormat`,
  `CurrencyFormat`). Set `ExportLocaleFormat := True` to make the
  machine formats use the locale-aware display formatting instead (for
  consumers who open exports in comma-decimal Excel); in XLSX this writes
  every cell as display text.
- **Dataset friendly.** Exports preserve the current record, temporarily
  lift the grid's filter when `ExportFilteredOnly = False`, and support
  cancellation through `OnProgress` or `Cancel`.
- **Atomic files.** File exports stage a temp file and swap it over the
  target, so a cancelled or failed export never destroys the previous file.

---

## Keyboard

| Keys | Action |
|------|--------|
| printable characters | On a non-editable grid, incremental search: locate the first record whose primary sort column (or current column when unsorted) starts with the typed buffer; the buffer shows in the footer. On an editable grid (`IncrementalSearchMode = ismAuto`) the key starts in-place editing instead |
| `Esc` | Clear the search buffer |
| `Backspace` | Remove the last buffer character and re-locate (surrogate pairs go together) |
| `Ctrl+C` | Copy the current cell (or the selected rows under `dgMultiSelect`) as TSV, with headers when `CopyIncludeHeaders` is True |
| `Ctrl+Shift+C` | Same, always with a header row |
| `Ctrl+V`, `Shift+Insert` | With `AllowPaste`, paste copied cells from the current cell on |
| `Shift`+click a title | Add/remove that column from the multi-column sort (Ctrl is a legacy alias) |
| Right-click a title | Open the header menu (sort, filter, freeze, chooser, auto-fit, and settings with `AllowColumnSettings`) |
| Double-click a title border | Auto-fit the column to its content |
| Hover a title, click the filter button | Open that column's filter popup |

Incremental search is controlled by `IncrementalSearch` (default True),
`IncrementalSearchMode` (default `ismAuto`) and
`IncrementalSearchTimeout` (default 1000 ms). `ismAuto` only searches when
the grid cannot edit (no `dgEditing`, or the grid/column/dataset is
read-only), so typing on a writable grid starts editing; `ismAlways` keeps
the older always-search behavior and `ismOff` disables search. It is
suspended while the
in-place editor is open, and matches Unicode-correctly (accented Latin,
Cyrillic, Greek, Indic scripts). `OnIncrementalSearch(Sender, SearchText,
Found)` fires after every keystroke. While an edit is in progress the
clipboard shortcuts belong to the in-place editor's native handling.

---

## Per-Column Editors

A column can open a custom popup editor on F2/double click, configured on
its `ColumnInfo` entry:

```pascal
VittixDBGrid1.ColumnInfo.FindByFieldName('Status').EditorKind := vePickList;
VittixDBGrid1.ColumnInfo.FindByFieldName('Status').PickItems :=
  '1=Active' + sLineBreak + '2=Pending';

Info := VittixDBGrid1.ColumnInfo.FindByFieldName('TotalAmount');
Info.EditorKind := veMaskedNumber;
Info.HasMin := True;  Info.MinValue := 0;
Info.DecimalPlaces := 2;

VittixDBGrid1.ColumnInfo.FindByFieldName('Customer').EditorKind := veLookup;
// uses the field's LookupDataSet / LookupKeyFields / LookupResultField
```

- `vePickList` writes plain captions to string fields and the `value` of
  `value=caption` pairs to integer fields.
- `veLookup` shows a searchable list from the field's lookup dataset and
  writes the key value.
- `veMaskedNumber` accepts digits, one decimal separator (locale or '.')
  and a leading minus (when `MinValue < 0`), honors `DecimalPlaces` and
  the `Min`/`Max` bounds.
- Before any Vittix editor commits, the built-in `Required` and Min/Max
  rules run, then `OnValidateCell(Sender, Column, Field, NewValue,
  Accept, Message)` — on `Accept = False` the message shows and the editor
  stays open. Read-only columns/fields never open an editor. The options
  persist through the layout.

---

## Frozen Columns

`FrozenColumns` (default 0) keeps the leftmost visible columns fixed while
the rest of the grid scrolls horizontally:

```pascal
VittixDBGrid1.FrozenColumns := 2;                 // freeze the first two visible columns
VittixDBGrid1.FreezeUpToColumn(Column);           // freeze through a specific column
VittixDBGrid1.RightFrozenColumns := 1;            // freeze the last visible column
VittixDBGrid1.FreezeFromColumn(Column);           // freeze a column and those after it
VittixDBGrid1.UnfreezeAll;                        // clear both regions
```

The count clamps to `0..VisibleColumnCount-1`; frozen and scrolling
regions cannot be crossed by dragging columns (or by the column chooser),
and `OnFrozenColumnsChanged` fires when the region changes. The
configuration persists through the layout's per-column `Pinned` flag and
is cleared by `ResetLayout`.

`RightFrozenColumns` (default 0) does the same for the last visible columns and
persists through `PinnedRight`. The header menu offers it as "Freeze from here
to the right". While it is on:

- The grid scrolls sideways by itself: `LeftCol` does not move, and `ColWidths`
  holds the widths on screen. Read `Columns[I].Width` for the real ones.
- The scrolling column next to the region may be cut off, or widened to fill
  the gap at the end of the scroll range.
- If the grid is too narrow to keep the region and still scroll, those columns
  scroll with the rest until there is room.
- Dragging a column title does not scroll the grid sideways. Scroll first, or
  use the column chooser.
- The form designer shows the columns unfrozen.

---

## Filter Operator Syntax

Column filters accept a typed operator prefix (also selectable in the
popup):

| Prefix | Operator | Example |
|--------|----------|---------|
| *(none)* | Contains | `alpha` |
| `=` | Equals | `=Alpha` |
| `^` | Starts With | `^Al` |
| `$` | Ends With | `pha$` |
| `!` | Does Not Contain | `!alpha` |
| `<>` | Not Equals (exact) | `<>Alpha` |
| `>` `>=` `<` `<=` | Numeric comparison | `>250` |
| `..` | Between (pipe-separated) | `150..300` → `>150 \| <300` |
| `!..` | Not Between | `!150..300` |
| `null` / `!null` | Is Null / Is Not Null | |
| `empty` / `!empty` | Is Empty / Is Not Empty | |

Comparisons run numerically when both sides parse as numbers, otherwise as
case-insensitive text. The popup persists the chosen operator per column.

Stored native integer/BCD/FMTBCD relations and ranges preserve exact values and
operands in both numeric modes, including integers beyond 2^53. Invalid native
numeric operands raise explicitly. The default enum remains `vfnLegacy`;
`Grid.Controller.FilterNumericMode := vfnExact` additionally enforces strict
source/unknown-field rejection. Server/auto requires an explicit exact-filter
provider capability: FireDAC supports native integer/BCD relations, ranges and
numeric NULL predicates within verified backend domains. Unsupported display or
global-search semantics and application dataset refinements require client
routing; strict server errors invalidate totals and never invoke a fallback. Equality keeps its
display-text semantics. Floating/Currency and custom/derived legacy fields are
outside the native exact source contract.
See the [exact filtering contract](docs/design/EXACT_NUMERIC_FILTER_CORRECTION.md)
for operand syntax, source requirements, rejection/recovery and provider limits.

---

## Optional incremental totals

`Grid.IncrementalAggregation := True` enables committed Count/Sum/Avg updates
for admitted native TClientDataSet and TFDMemTable views. Integer totals, legacy
Currency/BCD and admitted exact decimal totals retain their full-scan contracts.
The default is False; unsupported fields, views and uncertain changes keep their
existing fallback. FireDAC memory support registers through its optional runtime
package or the `Vittix.DBGrid.Provider.FireDAC` unit.

See the [incremental contract](docs/design/INCREMENTAL_AGGREGATION.md), including
decimal admission, the single-writer requirement and forced full-scan verification.

## Data scopes for totals and exports

Use `Grid.AggregationScope` and `Exporter.Options.Scope` to select the current
page, all filtered rows, the entire base dataset, or selected rows. Full-scope
exports support FireDAC fetch paging and TVittixPagedDataSet loaders without
moving the live page. An empty selected scope exports zero rows.

Admitted server totals cover unfiltered queries too. Explicit export footers use
the exported scope, while application WHERE clauses, current query parameters,
macros and transactions remain in force. The export dialog exposes the choices
under **Rows to export**. Compatibility defaults remain available.

See the [scope contract and examples](docs/design/DATA_SCOPES.md), including
supported sources, application refinements and memory/isolation limits.

## Server-Side Filtering (v2.0, opt-in)

For large datasets the grid can push filtering and sorting into the
database as a parameterized `WHERE` / `ORDER BY` instead of scanning with
`OnFilterRecord` on the client. Client-side evaluation stays the default
and the fallback — nothing changes unless you opt in:

```pascal
uses Vittix.DBGrid.Provider.FireDAC;

// 1. hand the grid a provider bound to your query
VittixDBGrid1.Controller.Provider :=
  TVittixFireDACProvider.Create(FDQuery1);
// 2. opt in (vcmAuto = server when expressible, client otherwise)
VittixDBGrid1.FilterMode := vcmAuto;
```

- Dialects: ANSI, Firebird, SQLite, MySQL/MariaDB, PostgreSQL, SQL Server
  (identifier quoting, LIKE escaping with `ESCAPE`, boolean and NULL
  handling, `NULLS FIRST/LAST` where supported).
- All values travel as typed SQL parameters — user input never becomes SQL
  text, and field names are validated against the dataset's field list.
- `vcmAuto` falls back to the client engine (firing `OnProviderFallback`
  with the reason) when the query shape cannot be wrapped (UNION,
  top-level ORDER BY, semicolons, EXEC/CALL) or a filter depends on client
  display-text semantics. Failing queries restore the original SQL and
  surface through `OnProviderError`.
- Footer aggregates can be computed server-side with one SELECT against
  the same WHERE (falls back to the client scan).
- Limits: the incremental type-ahead search still uses `Locate` on the
  loaded rows — it only sees fetched rows when `FetchOptions` limits the
  fetch; filters with an `OnValidateFilter` hook stay client-side; the
  core package does not depend on FireDAC — ship
  `VittixDBGridControllerFD.bpl` (or use source) to enable it.

---

## Checklist filter

```pascal
Grid.FilterPopupStyle := vfpChecklist;  // default: vfpOperator
```

The column filter popup then lists the column's values with tick boxes and a
search box. **Condition...** switches to the operator editors.

The selection is stored as filter text, so filter sets and
`ApplyColumnFilterText` use it too:

```text
@in:["East",null]     keep these values; null is blank
@notin:["North"]      hide these values; new values stay visible
```

- Values are matched as the column displays them, ignoring case.
- Up to `FilterListMaxValues` (10,000) values are listed. With paging or server
  filtering only loaded rows are read, and the popup says the list may be
  incomplete; handle `OnGetFilterValues` to supply the full list.
- Server SQL covers text columns, and integer columns without a display format
  or `OnGetText`, up to 1,000 values. Other list filters run on the client, and
  exact server filtering rejects them.
- SQL `UPPER` may fold non-ASCII letters differently from the client (SQLite
  folds only ASCII).

## Column settings

```pascal
Grid.AllowColumnSettings := True;    // "Column Settings..." in the header menu
Grid.Controller.ShowColumnSettings;  // or open it from code
```

The dialog changes, for each column: caption, width, order, visibility,
freezing, cell and title alignment, fonts and colors, display format, header
band, word wrap, footer total with prefix and suffix, and export options. The
Grid page covers the footer, filter row, header bands, row shading and lines per
row. Nothing changes until OK or Apply.

- Changes are kept when the layout is saved, with `AutoSaveLayout` or
  `SaveLayoutToFile`.
- Of fonts, colors and alignments, only what the user changed is saved. The rest
  keeps following the design, and Reset Column brings the original look back.
- A total's prefix and suffix are added exactly as typed, so include a space for
  ` kg`. They are not added to group subtotals or to totals of selected rows.
- A column's own colors take precedence over row shading and the VCL style.
- From code, change the column's `ColumnInfo.Style` and call
  `Grid.ApplyColumnOverrides`.

## Pasting cells

```pascal
Grid.AllowPaste := True;                    // Ctrl+V and Shift+Insert
Rows := Grid.PasteText('10'#9'2026-03-04'); // from code
```

Copied cells go into the rows and visible columns from the current cell on.
Every cell is converted and checked first (`Required`, Min/Max, pick lists,
`OnValidateCell`). If any is refused, nothing is written and the message lists
the cells to correct.

- Numbers follow the user's locale, including thousands separators, the
  currency symbol and parentheses for negatives. Misplaced separators and
  values with too many decimals are refused, never guessed or rounded.
- Dates follow the locale or `yyyy-mm-dd`. An empty cell clears the field.
- A block that does not fit is refused; pasting does not add rows. Read-only,
  calculated and lookup columns, and fields with `OnSetText`, are refused.
- `OnValidateCell` runs for all cells before any row is in edit state, so it
  sees the other fields' old values.
- Each row is posted separately. If the database refuses one, the paste stops
  there and rows already posted stay; use a transaction to undo them.
- While a cell is being edited, Ctrl+V pastes into the editor as usual. With
  `dgAlwaysShowEditor` that is always, so call `PasteFromClipboard` instead.
- Not available while grouped, with a visible master-detail view, or while the
  grid scrolls over pages.

## Localization

Menu, dialog, hint and message texts are `resourcestring`s in
`Vittix.DBGrid.Strings.pas`. Translate them with any tool that handles Delphi
resource strings, and keep the `%s` and `%d` placeholders.

- Set the language before creating a grid or dialog; open ones keep their text.
- Stored data does not depend on the language: filter syntax (`null`, `empty`,
  `@in:`), layouts and filter sets stay the same.
- Errors meant for developers, server fallback reasons and the design-time menu
  stay in English. Grouping, master-detail and PDF errors are in this group,
  even where the grid displays them.
- `TrueText`, `FalseText` and the PDF title are ordinary properties; set them
  yourself.

## Saved Filter Sets

Filters can be saved as named sets and re-applied later. A set is an
ordered list of groups: conditions inside a group are ANDed, groups are
ORed (the classic per-column AND behavior is one implicit group).

```pascal
VittixDBGrid1.Controller.SaveCurrentFilterAs('Big orders');
VittixDBGrid1.Controller.ApplyFilterSet('Big orders');
VittixDBGrid1.Controller.DeleteFilterSet('Big orders');
for Name in VittixDBGrid1.Controller.FilterSetNames do ...
```

- Persistence: the grid's `FilterSetsFileName` (per-grid instance; empty
  resolves to `PersistenceRootPath\filtersets.json`), written atomically
  as versioned JSON. A corrupt file raises `EVittixFilterSetError` instead
  of being dropped.
- Events: `OnFilterSetApplied(Sender, Name)` and `OnFilterSetsChanged`.
- The layout stores the active set's name and re-applies it on load when
  it still exists.
- UI: the filter popup's `Saved...` menu and the manager dialog
  (`TVittixDBGridFilterSetManager`) cover apply/save/rename/delete/reorder
  and group editing. While a set is active, its name shows in the footer.

---

## Layout Persistence

`TVittixDBGrid` exposes a single persistence root plus per-feature file overrides:

- `PersistenceRootPath`
- `LayoutStorageFileName`
- `ChooserStateFileName`
- `FilterHistoryFileName`

Use `PersistenceRootPath` when you want one folder for all saved grid state. Use the per-feature file properties when you want to direct a specific area to an explicit file.

Current behavior:

- explicit file properties take precedence when set
- `PersistenceRootPath` acts as the shared fallback base
- the component keeps persistence wiring internal; application code configures only `TVittixDBGrid`

### Layout schema v2

Layout files carry a `version` field (v1 files without it still load) and
per-column `pinned`, `titleCaption`, `displayFormat`, `exportInclude` and
`exportCaption` settings. The matching properties live on
`TVittixDBGridColumnInfo` (reachable via the grid's `ColumnInfo`):
`Pinned` feeds the frozen-column region, `TitleCaption`/`DisplayFormat`
are pushed onto the grid column and the backing field by `ApplyLayout`
(empty restores the original), `Style` holds changed fonts, colors and
alignments and is saved as `style`,
and `ExportInclude`/`ExportCaption` control the export engine. Unknown
fields from future versions are ignored on load.

### Automatic runtime layout persistence

With `AutoSaveLayout := True` the grid restores its saved layout when the
dataset opens and saves it again when the dataset closes and when the grid is
destroyed, without any layout calls in application code. It needs a resolvable
layout file: set `LayoutStorageFileName` or `PersistenceRootPath`. With neither,
nothing is read or written. Auto-save is inactive at design time.

| Property | Default | Meaning |
|---|---|---|
| `AutoSaveLayout` | `False` | Master switch for automatic load and save. |
| `PersistTriggers` | `[vptOnDataOpen, vptOnDataClose, vptOnDestroy]` | Which events load or save: `vptOnDataOpen` loads on open, `vptOnDataClose` and `vptOnDestroy` save, and `vptOnColumnChange` also saves shortly after a column change. The type lives in `Vittix.DBGrid.Controller.Persistence`; add that unit to your `uses` clause. |
| `AutoSaveDebounceMs` | `500` | Quiet time after the last column change before a `vptOnColumnChange` save. `0` saves immediately. |
| `LayoutSchemaVersion` | `1` | Your layout revision, stored in the file. A saved layout with a different version is discarded and the designed layout is kept, so raise it when you change columns incompatibly. |
| `OnLayoutAutoSaveError` | none | `procedure(Sender: TObject; const FileName: string; E: Exception) of object`. Called when an automatic save fails (disk full, read-only target). The exception is swallowed afterwards, because auto-save runs on close and destruction and never raises there. |

Auto-save is conservative. It never writes a capture that has no columns, and
it never overwrites a layout file it could not read.

`Grid.Controller.ApplyBaselineLayout` re-applies the layout captured just before
the saved layout was loaded, which is the grid as designed. It does nothing when
no baseline exists. Use it to implement a "reset to default layout" command.

Column widths are stored normalized to 96 PPI (`widthPpi` in the JSON file) and
scaled to the grid's current PPI on load, so a layout saved on one display
scaling restores at the same visual width on another. Files without `widthPpi`
(written by older versions) load as raw pixels.

### Chooser, filter, and footer behavior

The current chooser and popup surfaces now include a few small but useful affordances:

- chooser search supports multiple terms, a live match summary, `Ctrl+F` focus, `Esc` clear, and `Ctrl+Up` / `Ctrl+Down` reorder
- filter popup supports `Enter` commit, `Esc` cancel, scoped history, distinct-value restriction, and `Not Between`
- footer popup exposes clear-current and clear-all actions, plus keyboard accelerators for those actions

For testability, several of these surfaces expose read-only summary helpers on the corresponding classes. They are intended for regression coverage and diagnostics, not as a new public UI contract.

---

## Testing

The suite is DUnitX-based and covers the export engine, filter engine and
operator table, sort engine, aggregation engine, column info, layout
persistence and controller lifecycle:

```bat
cd tests
build-tests.bat
VittixDBGridTests.exe
```

Set `VITTIX_DELPHI_ROOT` if your Delphi installation is not at the default
`C:\Program Files (x86)\Embarcadero\Studio\23.0`.
