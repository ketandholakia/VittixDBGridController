# Column band headers

Column bands add nested labels above the ordinary column titles. They are opt-in:

```pascal
Grid.ColumnInfo.FindByFieldName('Name').HeaderBandPath := 'Customer';
Grid.ColumnInfo.FindByFieldName('City').HeaderBandPath := 'Customer';
Grid.ColumnInfo.FindByFieldName('Qty').HeaderBandPath := 'Order/Totals';
Grid.ColumnInfo.FindByFieldName('Amount').HeaderBandPath := 'Order/Totals';
Grid.ColumnBandsVisible := True;
```

ColumnBandsVisible defaults to False. HeaderBandPath defaults to empty; an empty
path leaves an unbanded column. Assign paths before enabling the mode. Call
Grid.RefreshColumnBands after changing only metadata on an already visible grid.
Native column visibility, width, order, font, scroll and layout changes update the
geometry through the normal grid lifecycle.

A slash separates levels. Captions are trimmed, case-sensitive Unicode text;
normalization turns ` Customer / Address ` into `Customer/Address`. Up to eight
levels are accepted, with 1..128 UTF-16 units per caption and 1024 units per path.
Empty segments, control characters and oversized definitions reject before the
old metadata value changes. A caption cannot contain a literal slash in this
stage. Adjacent visible columns merge only when their complete prefix at that
level is identical. Equal child labels under different parents remain separate.

The grid keeps existing column order. Noncontiguous members split into separate
bands rather than being moved together. Hiding an intervening column can merge
adjacent visible members again. Unbound columns break runs. Duplicate field
columns share their field's metadata. Bands crossing the frozen/scrolling boundary
split into separately clipped fragments, repeating their caption in each region.
Offscreen members retain their logical depth so scrolling does not resize the
header. Missing levels and unbanded columns leave blank space above the shared
leaf-title row; vertical merging of unbanded titles is not implemented.

The existing single native fixed title row reserves the combined height of band
levels, leaf titles and the optional filter row. No data record or synthetic data
row is added. Leaf titles remain below all bands, and filter editors remain below
the leaf titles. Native data-row heights, the footer reservation and selection
indicators are preserved. Band levels use the grid TitleFont and explicit FixedColor/font colors,
with VCL palette colors for default system values. Leaf titles use column title captions/fonts/colors, alignment and existing
sort/filter glyphs, with literal ampersands and clipped/ellipsized captions.

Clicking, double-clicking or dragging from a band label does not sort, resize,
reorder, navigate or post dataset edits. Mouse events still reach the application's
handlers. Leaf titles retain native sorting, filter/menu buttons, resize and
column drag behavior. A press beginning in a band cannot turn into a leaf-title
sort when released there, and a leaf press released in a band does not sort it.
Whole-band dragging and band-level actions are outside this stage.

Geometry is independent of record values. Header modeling/refreshing does not
explicitly scan the dataset or call field display callbacks. The same presentation
works with inactive/unbound native grids. It requires dgTitles and one ordinary
native fixed title row. Native compound/object-field title structures suspend it.
Read-only grouping and master-detail projections also suspend bands while keeping
the configuration, then restore them when returning to the ordinary grid. The
projection views retain their own title layout.

Public geometry APIs are GetHeaderBandCells, HeaderBandLevels, HeaderBandHeight
and GetLeafTitleRect(RawGridColumn). Band cells report Caption, Path, Level,
FirstColumn, LastColumn, Frozen and horizontally clipped Bounds. The native
window clips vertically when the allocated header exceeds its viewport. Levels are zero-based;
FirstColumn/LastColumn refer to native Columns indices and may include hidden raw
slots between visible members. GetLeafTitleRect takes the raw grid column index,
including the indicator offset; it excludes bands and filter editors. Painting
rebuilds clipped spans from current geometry, without mutating height during paint.

The shared filter layout now uses native raw column slots even when earlier
columns are hidden. This corrects editors disappearing or shifting beneath the
wrong leaf titles. Tests cover the fix both with and without band mode.

DFM and optional schema-v2 layout JSON persist ColumnBandsVisible and each
HeaderBandPath (`columnBandsVisible` and column `headerBandPath`). Defaults add no
new JSON members, old layouts disable band display, and missing per-column paths
load empty for the columns they describe. Metadata assignment copies paths.
ResetLayout disables the mode and clears paths. Invalid JSON band paths reject
while loading the layout state, before applying it to the grid.

The runtime packages include Vittix.DBGrid.Header.Bands. The feature demo enables
Customer/Contact, Customer/Location and several Order bands. This is a runtime
ordinary-grid feature; IDE/compound-title editing, collapsible/reorderable band
objects and projection bands remain separate. Ordinary-grid band paths are now
printed by [PDF printing](GRID_PDF_PRINTING.md); hierarchy printing remains separate. Rebuild
dependent packages. See [batch 18](../audits/REVIEW_COMPLETION_BATCH_18.md) for the
compiler, DPI, native rendering and regression evidence.
