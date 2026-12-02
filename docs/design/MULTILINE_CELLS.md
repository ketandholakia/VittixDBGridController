# Multi-line cell rendering

Enable wrapping per column and choose a uniform number of data-row lines:

```pascal
Grid.ColumnInfo.FindByFieldName('Notes').WordWrap := True;
Grid.DataRowLines := 3;
```

`ColumnInfo.WordWrap` defaults to False. `Grid.DataRowLines` defaults to 1 and
clamps assignments to 1..32. Existing grids retain the native single-line drawing
and height until configured. A wrapped column can also use the one-line height;
text beyond that space is clipped. Call `Grid.Invalidate` after changing only
metadata on an already visible grid.

Wrapped cells display explicit CRLF, LF and CR line breaks and wrap words at the
column width. Ampersands are literal, tabs expand, Unicode text is passed to the
Windows text renderer, and column alignment/BiDi rules are preserved. Text aligns
to the top with the ordinary three-pixel horizontal and two-pixel top/one-pixel bottom
insets. Oversized text and long unbroken words are clipped to the cell; excess
lines do not paint into adjacent rows. Existing GDI clipping is retained.

Ordinary fields use DisplayText, preserving display masks, exact integer strings
and OnGetText. Memo/wide-memo/formatted-memo fields show their actual AsString
content instead of the native '(MEMO)' placeholder, unless OnGetText is assigned;
the application's display callback then takes precedence. Null and unbound cells
are empty. The painter limits text to 32768 UTF-16 units without leaving half a
surrogate pair at the boundary. Reading a memo can still fetch/materialize its
complete value before that limit; applications control provider blob fetch costs.
Painting does not navigate the source or post/cancel edits. Application display
exceptions propagate through the native paint contract.

Data-row height is based on the largest visible column/grid font, multiplied by
DataRowLines, with native padding/grid-line allowance. Hidden-column fonts do not
enlarge rows. All data rows have the same height; resizing a column changes word
wrapping without scanning records or measuring every value. Grid/column font,
DPI, layout and row-line changes update the height. Returning DataRowLines to 1
restores the ordinary grid-font height. Native title bands and the filter-row
reservation are preserved; footers retain their own space. Programmatic
ScaleForPPI geometry is covered at 96/120/144/192 PPI. These tests do not certify
all monitor-transition/theme combinations.

The renderer uses the colors already chosen by the native grid, conditional
formatting and OnFormatCell. Selection/highlight and disabled text colors remain
in effect. The grid's OnDrawColumnCell handler keeps ownership of custom drawing.
A handler can reuse wrapping with:

```pascal
Grid.DefaultDrawWrappedCell(Rect, DataCol, Column, State);
```

This helper uses the current Canvas font/colors, resolves display text and fills
and clips the cell. Its signature matches DefaultDrawColumnCell. The existing
native text editor remains a single-line editor; memo popup editing remains
available. This feature changes display rather than the editing model.

DFM stores DataRowLines and per-column WordWrap when nondefault. Schema-v2 layout
JSON uses optional `dataRowLines` and column `wordWrap` members; missing members
restore 1/False. Metadata assignment copies WordWrap, and ResetLayout restores
single-line presentation. Default layouts retain their prior JSON shape.

The ordinary native grid supports this mode alongside frozen/scrolled columns,
checkbox selection, the filter row and footer. The separate read-only grouped
projection retains its existing row layout. Variable per-record heights,
automatic content fitting, wrapped grouped bands, multi-line in-place editors,
rich text and export/print layout changes are outside this stage.

The feature demo enables three-line wrapped Notes cells with sample paragraphs.
Its project uses this checkout's relative source path and isolated DCU output.
See [batch 16](../audits/REVIEW_COMPLETION_BATCH_16.md) for verification evidence.
