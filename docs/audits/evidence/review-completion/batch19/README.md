# Batch 19 evidence

- `matrix/manifest.json` identifies final source/package/test hashes, four complete
  suites and twenty rebuilds. Each suite discovers 1445, passes 1443, retains two
  existing ignores and executes 23 actual Firebird cases with none unavailable.
  Final failures/errors are zero; all 46 new PDF cases pass in every suite.
- `verification.json` checks input hashes, fixture results, rebuild counts and
  the byte-identical native PDF samples across Win32/Win64. It records final
  executable/sample hashes for the separate native artifact runs.
- `visual/Win32/` and `visual/Win64/` contain the actual native-writer sample PDFs,
  Poppler-rendered pages and contact sheets, independent validation results and
  the artifact-producing test's XML/log. A4 portrait has four pages; Letter
  landscape has six. Accented Latin, Greek, rupee, literal ampersands, wrapped
  notes, repeated band/column headers, complete rows, footer and page numbering
  were inspected. This is native sampling, not general font/RTL/style certification.
- `validate_pdf.py` independently uses pypdf strict parsing to check all object
  offsets, metadata, boxes, lossless RGB resources/decoded lengths and absence
  of searchable text. Poppler renders every page, and Pillow checks native
  image/title regions and builds contact sheets. Each validation.json records
  both PDF and per-page decoded-RGB hashes. Requires pypdf, Pillow, pdftoppm.
- `demo/manifest.json` records all source/demo inputs and four successful isolated
  Debug/Release Win32/Win64 rebuilds. Tracked resource bytes are preserved.
  The demo's interactive runtime was not exercised.
- `before/source-manifest.json` identifies the completed batch-18 working-tree
  checkpoint before PDF changes; its two changed existing export units are
  retained under `before/source/`. Other source entries match final files.
  Print.PDF did not exist at the checkpoint. Batches 16–18 were uncommitted,
  so historical HEAD alone does not identify that source state.

Only the final complete matrix is retained here. An earlier matrix reached both
green Win32 suites but failed a new Win64 fixture's generic assertion type
inference; an explicit Integer cast resolves it. Native visual inspection also
caught and corrected an early within-batch raster scan-order inversion; a final
pixel regression checks title/page-number placement. These are within-batch
development findings, not a claim of old-source same-fixture failure counts.

PDF text is rasterized, not searchable/selectable/tagged. Printing uses original
dataset/master records, not expanded/grouped presentation rows or custom drawing.
Actual Delphi 10.3 compilation and full review/release certification remain open.
