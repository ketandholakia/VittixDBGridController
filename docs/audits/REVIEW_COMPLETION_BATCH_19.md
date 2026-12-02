# Review completion batch 19: grid-specific PDF printing

2026-12-02, Asia/Calcutta. Implements native grid PDF file output. The full source
review and release certification remain open.

## Result

The reserved vefPDF entry now works through ExportToFile/ExportToStream and the
new ExportToPDF method. The independent Print.PDF unit supplies page options,
layout and PDF serialization. Both runtime package source sets include it.
The export dialog offers file-only PDF with A4/Letter and portrait/landscape;
the feature demo saves landscape PDFs. HTML print preview remains available.

Printing respects included/visible columns, captions, order, alignment, widths,
ordinary column band paths, field/numeric display formats, memo/newline content
and matching scoped master-record footer totals. Headers/bands repeat and pages
are numbered. Numeric widths are reserved before distributing remaining width.
Rows stay together; oversized rows/words/headers/column sets reject before
publication rather than silently clipping. Footer-only continuation pages work.

PDF explicitly acquires an owned data scope, including its default filtered/all
dataset choice. Current-page/selected-row scopes are available. Source cursor,
filter, controls and edits are preserved; truncation plus footer is rejected.
Integer, Currency and native BCD cell formatting avoids Double conversions.
Exact footer provenance checks remain intact. Scope/display callback and native
precision limits are documented in the [contract](../design/GRID_PDF_PRINTING.md).

Native GDI paints each page into one bitmap; RGB data is losslessly compressed
straight into a staged PDF with indirect image lengths, cross-reference offsets
and UTF-16 title metadata. Completed output is copied only after the last cancel
check; file export additionally uses the existing atomic replacement. Failed or
cancelled generation preserves existing target bytes and the exporter is reusable.

This is raster printing, **not searchable/selectable or tagged/vector PDF**.
Expanded/grouped presentation rows, custom drawing and arbitrary RTL/font/style
layouts are outside this stage. The printed scope contains original master
records, not lazily loaded child rows. PDF is binary and string/clipboard APIs
reject it explicitly.

## Verification

Delphi 12 / compiler 36.0, tests/Verify-FinancialSafety.ps1:

| Configuration | Discovered | Passed | Existing ignores | PDF cases passed | Actual Firebird cases |
| --- | ---: | ---: | ---: | ---: | ---: |
| Win32 Debug | 1445 | 1443 | 2 | 46 | 23 |
| Win32 Release | 1445 | 1443 | 2 | 46 | 23 |
| Win64 Debug | 1445 | 1443 | 2 | 46 | 23 |
| Win64 Release | 1445 | 1443 | 2 | 46 | 23 |

Zero final failures/errors. Twenty standard rebuilds cover four test executables,
twelve runtime/FD/design packages, two benchmarks and two arithmetic probes.
Four additional feature-demo builds use isolated outputs and preserve tracked
resource bytes. Interactive demo runtime was not exercised. Input hashes match
final source/package/test/demo inputs. An initial Win64 fixture compile exposed
an Integer/NativeInt generic assertion mismatch; the explicit cast fixes it.
Only the subsequent complete matrix is retained as final evidence.

The 46 PDF cases exercise exact large integer/Currency cells, native BCD cells
and exact footer digits, literal-document raster equality, filtered/entire/
current-page/selected-row scopes, source bookmark/filter/edit safety, exclusions,
captions/bands, wrapped pagination, footer continuation, empty reports, all four
paper/orientation combinations, limits/invalid shapes/text, oversized numeric
content, cancellation before publication, stream/file preservation and reuse.
Native raster checks verify title at the top and page numbering at the bottom;
the existing 83-case export fixture also includes the new file-only PDF dialog
entry and format-specific filters.

Independent pypdf 6.21.4 strict parsing checks every object offset, metadata,
page boxes, lossless RGB image dimensions/decoded lengths, and the raster-only
text contract. Poppler renders every page from two native samples per architecture:
four A4 portrait pages and six Letter landscape pages. Contact sheets and full
first/final pages were inspected for orientation, Unicode accents/Greek/rupee,
literal ampersands, wrapped lines, repeated bands/headers, complete rows, final
footer and page numbering. Matching PDF/raster hashes across Win32/Win64 samples
are recorded. Pillow 13.0.0 checks native image margins/title ink and makes the
inspection sheets. No PDF reader repair is required by strict parsing.

Evidence: [batch19](evidence/review-completion/batch19/) contains final matrix
XML/logs/input hashes, native sample PDFs/PNGs, the independent validator and
results, demo rebuild evidence and the pre-PDF working-tree source checkpoint.
The checkpoint includes uncommitted batches 16–18; historical HEAD alone does
not identify those bytes. No original-source same-fixture failure count or
historical performance improvement is asserted for the new PDF API.

## Remaining work

Next feature: Export to VittixReport. Searchable/vector/tagged PDF, hierarchy
presentation printing, row splitting, custom drawing and broad font/RTL/IDE/DPI
certification remain separate. Actual Delphi 10.3 compilation was not exercised.
Wider backend precision, scalability/memory and final production/release checks
remain open; this incremental feature does not complete the full source review.
