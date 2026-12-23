# Review completion batch 16: multi-line cell rendering

2026-12-02, Asia/Calcutta. This stage adds opt-in wrapping and uniform multi-line
row heights to the ordinary native grid. The complete review and release remain
open.

## Result

ColumnInfo.WordWrap defaults to False; Grid.DataRowLines defaults to 1 and clamps
to 1..32. Wrapped cells display Unicode text, explicit CRLF/LF/CR newlines, word
wrapping, literal ampersands and expanded tabs, with native horizontal/BiDi
alignment. Memo fields use content instead of '(MEMO)', with OnGetText precedence;
other fields use DisplayText and retain exact numeric display digits. Drawing is
clipped and limited to 32768 UTF-16 units without splitting a surrogate pair.

Uniform data-row height uses the largest visible column/grid font and the
configured line count, retaining native title/filter/footer reservations. Height
changes require no record traversal or value measurement. Font, layout, row-line
and programmatic DPI changes are covered. Returning to one line restores native
grid-font sizing. The three-argument native ChangeScale override runs after the
VCL's own DPI layout; the column collection observes native font changes while
retaining ordinary TColumn items and DFM properties.

Conditional/application colors and native selection remain; custom
OnDrawColumnCell handlers retain ownership and can call DefaultDrawWrappedCell.
Editing remains native/single-line with existing memo popup editing. DFM and
optional schema-v2 JSON persist line count and per-column wrap; old layouts use
1/False, and default JSON has no new members. ResetLayout clears the settings.
The feature demo shows wrapped Notes paragraphs in three-line rows, with relative
source lookup and isolated DCU output replacing machine-specific source paths.

Integration testing found that filter-row layout hid and re-showed every editor,
which could lose focus or leave child showing state false during form display on
Win64. Unchanged editors now remain visible. Another regression verifies that the
last line is painted with row grid lines disabled: the painter reserves the
native three vertical padding pixels rather than removing four.

See the [display, height, persistence and limits contract](../design/MULTILINE_CELLS.md).

## Verification

Delphi 12 / compiler 36.0, tests/Verify-FinancialSafety.ps1:

| Configuration | Discovered | Passed | Existing ignores | Multi-line cases passed | Actual Firebird cases |
| --- | ---: | ---: | ---: | ---: | ---: |
| Win32 Debug | 1270 | 1268 | 2 | 58 | 23 |
| Win32 Release | 1270 | 1268 | 2 | 58 | 23 |
| Win64 Debug | 1270 | 1268 | 2 | 58 | 23 |
| Win64 Release | 1270 | 1268 | 2 | 58 | 23 |

Zero final failures/errors. Verification input hashes match the current files.
Both final 58-case visual-fixture runs pass and produce identical inspected
capture bytes. The standard matrix passes twenty rebuilds: four test
executables, twelve runtime/FD/design packages, two benchmarks and two arithmetic
probes. Four additional feature-demo Debug/Release Win32/Win64 rebuilds use the
final source. Tracked project resources are restored after building.

The 58 cases include independent pixel checks for word wrapping, newlines,
width-dependent layout, alignment, literal ampersands, tabs, cell/DC clipping,
overflow boundaries and last-line visibility; native CDS/FDMemTable memo and
Unicode content; exact 9007199254740993 display; callbacks, surrogate-safe paint
limits and display errors; row geometry, visible/hidden fonts, row lines and
96/120/144/192 PPI scaling; edit/insert and cursor/control balancing; persistence,
custom painting, formatting/selection colors, grouped-view separation,
frozen/scrolling rows, filter-editor focus and native integrated rendering.

The native shown-form capture includes two-line text/memo content, filter editors,
checkbox indicators and unchanged large integer digits. It is inspected for cell
clipping, line placement and alignment. Programmatic DPI geometry and native
visual samples do not certify every monitor transition, VCL style or theme.

Evidence: [batch16](evidence/review-completion/batch16/) records final matrix XML,
build logs/hashes, feature-demo source/build evidence, fixture counts/hash, native
capture and the completed batch-15 source checkpoint/changed-source overlay.
This is a new API; no old-source same-fixture failure count or historical speedup
is asserted. The initial green matrix preceded the additional last-line regression;
the retained final matrix includes that test and its padding correction.

## Remaining work

The next review feature is master-detail expandable rows. Variable per-record
heights, automatic content fitting, wrapped grouped bands, multi-line in-place
editing, rich text and export/print wrapping remain separate. Actual Delphi 10.3
compilation, broad DPI/style/IDE checks, wider source/backend financial contracts,
scalability and final release certification remain open. Rebuild dependent
packages; the new properties and native column collection subclass do not promise
binary compatibility.
