# v2.3.0 upgrade and migration draft

Stage 2 proposal, pending owner support-scope acceptance and later release gates.
Financial production remains **NO-GO**. No installer or published payload is
certified by this draft. VittixReport remains on hold.

1. Back up application source, forms, saved layouts and filter sets. Build into
   clean output directories. Rebuild runtime, FireDAC, design packages and all
   dependent applications with one matching compiler/platform configuration.
   Changed class/record sizes since v2.2.0 prohibit mixing old DCUs/BPLs with the
   new source. Do not infer binary compatibility from source compilation.
2. Keep existing legacy numeric defaults unless the application explicitly opts
   into exact arithmetic. Handle Invalid, Overflow and Unsupported exact results;
   do not substitute zero or display a stale previous total. Failed exact provider
   SQL propagates; restore the valid request and retry. AVG uses the configured
   output scale and half-even rounding, with non-null COUNT metadata.
3. Finish dataset edits explicitly before filtering, sorting, exporting, scoped
   calculation or multi-row copying. These operations preserve pending edits and
   may reject instead of implicitly posting. Selection totals are unavailable
   during editing. Clearing/freeing a local filter during editing preserves the
   buffer and restores its earlier view after application Post/Cancel/Close.
   Direct FireDAC provider SQL changes also reject pending editors. When a grid
   releases its provider during an edit, the query buffer and current SQL/view
   are retained, including an existing wrapper. To get ordinary original-SQL
   teardown restoration, finish the edit and restore/release the provider before
   destroying the grid. Otherwise restore application SQL explicitly after
   finishing the retained edit. No automatic post or cancellation occurs.
4. Raw native integral, retained Currency and BCD/FMTBCD exports preserve their
   stored decimal digits. Display HTML/text/locale formats still apply explicit
   masks; raw serialization and display rounding are different contracts.
   Float-backed fields keep approximate formatting. Lost upstream digits cannot
   be reconstructed. JSON keeps numeric tokens; downstream parsers may round.
   CSV/TSV/clipboard characters do not force spreadsheet import precision.
5. Review spreadsheet formulas and import routines: owner-approved XLSX values
   above 15 significant digits become text cells. Ordinary admitted values remain
   numeric; dates/times/booleans/nulls retain their types/styles. High-precision
   text cells no longer behave as ordinary numeric cells in formulas. Converting
   them back to numeric may lose digits. Explicit locale-format output remains
   text. Calc round-trip was verified; actual Excel execution was unavailable.
6. Admit only documented source/backend combinations. Stored trusted native
   integer and validated BCD/FMTBCD paths have bounded exact contracts. Native
   retained Currency export does not certify floating-backed Currency for exact
   arithmetic. Arbitrary calculated/custom/lookup accessors, SQLite floating
   affinity and generic BDE/ADO/third-party providers gain no exact guarantee.
   Optional provider exact/filter/scope capabilities must be explicit; do not
   rely on a silent client-scan fallback to reproduce server scope.
7. Layout schema remains 2 and filter-set schema remains 1. Existing defaults
   remain disabled/empty unless configured. Stage 2 compiled actual v2.2.0 demo
   source and streamed its copied DFM against current components on Win32/Win64;
   automated legacy/default/round-trip/corrupt-file fixtures also pass. Keep old
   fixtures to test your own consumers. New properties do not guarantee that old
   component binaries can read newly saved forms. No mandatory schema migration
   was established; application-owned files are not rewritten by release work.
8. Recommended verified build environment: installed Studio 23.0 / Delphi 12
   compiler 36.0, local executable file version 29.0.55362.2017, Win32/Win64.
   The marketing update is not inferred as 12.2. Firebird server 5.0.4 with
   matching 5.0.4.1812 clients was actually exercised. Delphi 10.3 remains
   unverified/experimental pending owner decision and actual toolchain testing.
9. Projects that list source units explicitly must add these units, new since
   v2.2.0 (projects that use the packages or a search path need nothing):

   - `Vittix.DBGrid.ColumnSettings.Dialog.pas`
   - `Vittix.DBGrid.ColumnSettings.pas`
   - `Vittix.DBGrid.ColumnStyle.pas`
   - `Vittix.DBGrid.Conditions.pas`
   - `Vittix.DBGrid.Controller.Aggregation.pas`
   - `Vittix.DBGrid.Controller.AutoPersist.pas`
   - `Vittix.DBGrid.Controller.DataLink.pas`
   - `Vittix.DBGrid.Controller.FilterSets.pas`
   - `Vittix.DBGrid.Controller.Persistence.pas`
   - `Vittix.DBGrid.Controller.Routing.pas`
   - `Vittix.DBGrid.Controller.Search.pas`
   - `Vittix.DBGrid.Controller.State.pas`
   - `Vittix.DBGrid.Diagnostics.pas`
   - `Vittix.DBGrid.Exact.Aggregation.pas`
   - `Vittix.DBGrid.Filter.Row.pas`
   - `Vittix.DBGrid.Grouping.pas`
   - `Vittix.DBGrid.Header.Bands.pas`
   - `Vittix.DBGrid.MasterDetail.pas`
   - `Vittix.DBGrid.Mutations.pas`
   - `Vittix.DBGrid.Paste.pas`
   - `Vittix.DBGrid.Print.PDF.pas`
   - `Vittix.DBGrid.Renderer.pas`
   - `Vittix.DBGrid.Selection.pas`
   - `Vittix.DBGrid.Strings.pas`
   - `Vittix.DBGrid.Summary.Expressions.pas`

10. Added after Stage 2, all off by default: checklist filter, cell tooltips,
    localization, pasting, columns frozen at the right, column settings, and
    footer total prefix and suffix. Layouts gain the optional fields
    `pinnedRight`, `style`, `footerPrefix` and `footerSuffix`; older versions
    ignore them. Two contracts changed:
    - Clearing `TitleCaption` or `DisplayFormat` and applying a layout restores
      the column's original value. Before, the last applied value stayed.
    - List filters use the new operators `@in:` and `@notin:`. Older versions
      read them as Contains, so do not share saved filters that use them with
      applications still on v2.2.0.
11. If v2.2.0 was installed with its setup, the setup did not register the
    package or add the library path. If you did that by hand, remove your own
    entries before running the new setup to avoid loading the package twice.

v2.3.0 remains the proposed release version. No confirmed public source-signature
removal or required persistence migration was found. An application-specific
incompatibility still requires review; changing to v3.0.0 is not automatic.
Installed-IDE registration/inheritance, representative interactive consumers,
stress/DPI/performance scale, packaging and final candidate verification remain
the later-stage tasks recorded in the release ledger.
