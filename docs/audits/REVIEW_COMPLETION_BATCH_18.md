# Review completion batch 18: column band headers

2026-12-02, Asia/Calcutta. This stage adds opt-in nested bands above ordinary
native leaf titles. The complete source review and release remain open.

## Result

ColumnInfo.HeaderBandPath defines up to eight slash-separated levels. Captions
are normalized, bounded Unicode text. Adjacent visible columns merge only when
their full prefix matches; different parents, noncontiguous members and frozen/
scrolling regions remain separate. Hidden columns retain their native raw slots.
Grid.ColumnBandsVisible defaults to False; existing/default grids keep their
ordinary header layout and JSON shape.

The shared title-height ledger reserves band levels, leaf captions and the filter
row inside the native fixed title row. Data rows and footer reservations remain
separate. Geometry follows column order/width/visibility, fonts, scrolling and
programmatic DPI changes without explicitly scanning records. GetHeaderBandCells,
GetLeafTitleRect, HeaderBandLevels and HeaderBandHeight expose geometry. Band
modeling lives in the independent Header.Bands unit; native painting uses current
clipped spans and never changes height while painting.

Bands are inert. Leaf titles retain sorting/filter/menu actions and native resize/
reorder gestures. Press/release transitions between band and leaf rows cannot
accidentally sort a column. Application mouse events remain available. Native
sort/filter glyphs and explicit title colors/fonts are retained; default system
colors use the VCL palette. Grouped/master-detail projections suspend bands and
restore the configuration when returning to the ordinary grid.

DFM/optional schema-v2 JSON persist paths and display mode; metadata copying and
reset/legacy defaults are covered. The feature demo shows Customer/Contact,
Customer/Location and Order bands. Both runtime package source sets include the
new Header.Bands unit. See the [path, geometry, input and persistence contract](../design/COLUMN_BAND_HEADERS.md).

## Verification

Delphi 12 / compiler 36.0, tests/Verify-FinancialSafety.ps1:

| Configuration | Discovered | Passed | Existing ignores | Band cases passed | Filter-row cases passed | Actual Firebird cases |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Win32 Debug | 1399 | 1397 | 2 | 59 | 41 | 23 |
| Win32 Release | 1399 | 1397 | 2 | 59 | 41 | 23 |
| Win64 Debug | 1399 | 1397 | 2 | 59 | 41 | 23 |
| Win64 Release | 1399 | 1397 | 2 | 59 | 41 | 23 |

Zero final failures/errors. Verification input hashes match current source,
package and test files. Both complete 59-case native visual runs pass.
The standard matrix passes twenty rebuilds: four test
executables, twelve runtime/FD/design packages, two benchmarks and two arithmetic
probes. Four additional feature-demo Debug/Release Win32/Win64 builds use final
source; tracked project resource bytes are restored after building.

The 59 band cases cover path normalization/Unicode/limits, full-prefix merging,
case/parent/noncontiguous splits, clipped geometry and frozen boundaries, title/
filter/data height composition, hidden/unbound/reordered columns, native leaf
resize and drag gestures, RTL geometry, 96/120/144/192 PPI scaling, fonts, mode
suspension, DFM/JSON/reset, native input/cross-row releases, edit-state safety,
source bookmark/display-callback preservation, custom header colors and native
integrated rendering. The filter fixture now has 41 cases including a new
native-slot regression independent of band mode. Together these add 60 cases.

Integration corrected the filter row's visible-ordinal indexing: hidden native
columns retain raw slots, so editors now remain beneath their actual field titles.
A final custom-color check also reproduced a within-batch defect: band painting
used palette face color instead of explicit FixedColor (expected 65535, observed
15790320). The identical 59-case fixture passes after preserving explicit global/
column backgrounds and title foregrounds. Its actual earlier Win32 run, root-unit
overlay and fixture hash are retained in `color-before/`; this is not a historical
old-API failure count. The first green matrix predates that color regression;
only the subsequent complete matrix is retained as final evidence.

Native shown-form captures show nested Customer/Order/Totals bands, separate leaf
captions/sort glyphs, filter editors, checkbox indicators and data rows. Pixel
checks additionally verify custom header backgrounds and foregrounds. Native
sampling/programmatic DPI geometry do not certify every theme, IDE or monitor
transition. The admitted compiler is Delphi 12; an actual Delphi 10.3 compiler
was not exercised.

Evidence: [batch18](evidence/review-completion/batch18/) contains final XML/build
logs/source hashes, fixture verification and native Win32/Win64 captures, demo
input/build evidence, the completed batch-17 working-tree checkpoint/changed-
source overlay and the within-batch color reproduction. Batches 16/17 were
uncommitted at that checkpoint, so historical HEAD alone does not identify the
tested source bytes. No historical speedup or old-source same-fixture failure
count is asserted for the new band API.

## Remaining work

The next review feature is grid-specific PDF printing. Whole-band actions,
collapsible band objects, vertical title merging, native compound/object-field
headers, projected bands and band-aware hierarchy export/printing remain separate.
Actual Delphi 10.3/IDE/DPI/style integration, wider source/backend financial
contracts, scalability/memory certification and final release verification remain
open. Rebuild dependent packages; source/DFM additions do not promise binary
compatibility.
