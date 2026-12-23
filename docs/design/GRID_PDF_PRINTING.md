# Grid-specific PDF printing

`Vittix.DBGrid.Print.PDF` writes PDF 1.4 directly in Delphi, without a printer
driver, browser, reporting engine or external runtime. The exporter exposes
`ExportToPDF(FileName)`, `ExportToFile(FileName, vefPDF)`,
`ExportToStream(Stream, vefPDF)` and owned `PDFOptions`. The existing enum ordinal
6 is retained. Rebuild dependent packages; binary package compatibility is not
promised.

```pascal
uses Vittix.DBGrid.Export.Engine, Vittix.DBGrid.Print.PDF,
  Vittix.DBGrid.Provider;

Exporter := TVittixDBGridExporter.Create(Grid);
try
  Exporter.Options.Scope := vdsFilteredDataset;
  Exporter.Options.IncludeFooter := True;
  Exporter.PDFOptions.Title := 'Orders';
  Exporter.PDFOptions.Paper := vppA4;
  Exporter.PDFOptions.Orientation := vpoLandscape;
  Exporter.ExportToPDF('C:\Reports\orders.pdf');
finally
  Exporter.Free;
end;
```

## Content and scope

Printing uses included bound columns in grid order, export captions, widths,
alignment, visible-column selection and optional nested column band paths when
ColumnBandsVisible is enabled. ExportInclude=False is respected. Frozen/scrolling
columns are laid out together on the printed page. Headers and bands repeat;
text and memo content wrap, explicit line breaks survive, ampersands are literal,
and every page has its number and total page count. A final shaded footer uses
the existing scope aggregation and FooterText contracts. Totals are calculated
from the same master records as the report. A footer that needs another page
gets its own page with repeated headers.

PDF acquires an owned operation scope. For PDF only, vdsDefault resolves to
vdsFilteredDataset when ExportFilteredOnly=True and vdsEntireDataset otherwise.
Explicit current-page, filtered-dataset, entire-dataset and selected-row scopes
take precedence. This deliberately avoids combining page rows with unrelated
global totals. Full-dataset provider capability/application-filter restrictions
remain in force. Choose vdsCurrentPage explicitly for loaded-page printing.
MaxRows can bound a report without a footer; a scoped footer with MaxRows>0
rejects rather than displaying totals for rows that were omitted.

Source edits must be posted or cancelled by the application first. Scope
acquisition preserves the original cursor/filter and rejects unsupported scopes.
Printing reads the owned snapshot; it does not post source edits or load child
records. Grouped and expanded master-detail presentation rows are **not**
serialized: the selected scope contains original dataset/master records only.

PDF uses field display formats and ColumnInfo.DisplayFormat for integer, Currency
and BCD cells,
not Export.Options.FloatFormat/CurrencyFormat or date/time format overrides.
Integer, Currency and native BCD values are formatted without routing those cell
values through Double. This preserves the value exposed by the dataset; it does
not recover precision already lost by its storage/provider. Exact footer mode
retains its native source provenance checks, including rejection of Currency
fields whose original scaled units cannot be established. Other numeric fields
retain their native display behavior. Memo fields print their content rather
than a memo placeholder. OnGetText callbacks and unbound included columns reject
explicitly because they cannot be reproduced safely against an independent
scope. Conditional colors, selection/focus, custom drawing and in-place controls
are not copied into the report.

## Page layout and limits

PDFOptions defaults: A4 portrait, 200 DPI, Segoe UI 10 point, 12 mm margins,
title "Grid report", maximum 1000 pages. Letter uses exactly 612 x 792 points;
A4 uses 595 x 842 points. Landscape swaps the dimensions. Options.Assign copies
all settings. The export dialog offers A4/Letter and both orientations and
disables text-format overrides for PDF. The feature demo's Print PDF action
saves a landscape PDF. Open the saved file in a PDF viewer to preview or print.
The HTML print-preview API remains available separately.

Layout reserves complete numeric cell/footer widths before distributing remaining
space by the grid column widths. Text is measured with the same GDI font and
wrapping flags used to paint it. Rows are kept together. A row taller than the
available page body, a word wider than its column, headers that leave no body,
or numeric columns that cannot fit cause EVittixPDFError. Use landscape, fewer
columns or smaller fonts; there is no silent truncation, digit clipping or
automatic tiny-font scaling. Oversized rows are not split across pages.

Admitted bounds: 96..300 DPI, 6..24 point font, 5..50 mm margins, 1..10000 maximum
pages, 1..256 columns, 1..100000 pixel source-column widths, 100000 rows, 65536
UTF-16 units per cell and 16 Mi UTF-16 units across data cells. Title length is
at most 1024. Invalid row/footer shapes, control characters except tabs/newlines,
incomplete UTF-16 surrogate pairs, numeric tabs/newlines and invalid geometry
reject before publishing the document. Available installed fonts determine
Unicode glyph coverage. A title may be empty. Empty datasets still produce a
valid page with optional headers/footer.

## PDF representation and failure handling

Each page is rendered once by native GDI into a 24-bit bitmap and embedded as a
lossless Flate-compressed RGB image. Page size, margins and fonts are independent
of screen DPI. This preserves the rendered Windows glyphs in PDF viewers without
requiring font installation on the reader's machine. The result is raster print
output: text is **not searchable, selectable or accessible tagged text**, and
this is not a vector, PDF/A or PDF/UA implementation. Resolution is fixed by DPI;
zooming beyond that resolution shows pixels. Arbitrary RTL/custom title/font
layouts and rich text are not certified.

The writer holds the bounded data snapshot plus one page bitmap. Scope acquisition
uses the existing provider/capture machinery and may materialize a larger scope
before PDF row/text limits are checked. Compressed
pages go directly to a temporary disk stream. Page image lengths use indirect
objects; a classic cross-reference table and UTF-16 title metadata complete the
document. The finished temporary file is copied only after layout/rendering and
the last cancellation check succeed. ExportToPDF additionally uses the exporter's
adjacent-file atomic replacement, preserving an existing destination on
cancellation or generation failure and cleaning staged files. Arbitrary target
stream I/O failures during final copying may leave a partial stream.

OnProgress runs during scope acquisition, row capture, layout and page rendering;
counts can restart between phases. Cancel or setting its Cancel argument raises
EAbort for PDF and does not publish a partial generated document. Reentry remains
rejected, grid enabled state is restored, and the exporter can be reused after
failure. Applications must not destroy the exporter/controller or mutate its
owned scope/options from inside progress callbacks.

See [batch 19](../audits/REVIEW_COMPLETION_BATCH_19.md) for native tests, independent
PDF parsing, rendered-page inspection and the admitted compiler/build matrix.
