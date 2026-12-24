# Vittix.DBGrid 2.3.0-rc.1

Release candidate, prepared 2026-12-24. Not for production use yet: please try
it in a copy of your application. All new features are off by default.

## New

- **Column settings dialog** for users: captions, fonts, colors, alignment,
  order, freezing, formats and totals (`AllowColumnSettings`).
- **Columns frozen at the right** (`RightFrozenColumns`).
- **Pasting spreadsheet cells**, all validated before anything is written
  (`AllowPaste`).
- **Checklist filter** and **column filter row** (`FilterPopupStyle`,
  `FilterRowVisible`).
- **Row grouping** with subtotals, and **master-detail rows**. Both are
  read-only.
- **Column bands**, **multi-line cells** and **cell tooltips**.
- **Checkbox row selection**.
- **Calculated totals** such as `SUM(Qty*Price)`, and a prefix and suffix for
  footer totals.
- **Typed conditional formatting**, with `OnFormatCell` for your own rules.
- **PDF export**. Pages are images, so their text cannot be searched or copied.
- **Automatic saving of layouts** (`AutoSaveLayout`).
- **Translatable texts**.
- **Exact decimal totals and filters**, **data scopes** for totals and exports,
  and faster updates of totals after edits (`IncrementalAggregation`).

## Changed behavior

- Integer and Currency totals that overflow now raise `EIntOverflow`. Decimal
  digits that would be lost raise `EInvalidOp`. Before, the total was silently
  wrong.
- XLSX export writes numbers with more than 15 significant digits as text, so no
  digits are lost. Formulas do not treat those cells as numbers.
- Filtering, sorting and exporting no longer post unfinished edits; they may be
  refused until the edit is finished.
- Clearing a column's `TitleCaption` or `DisplayFormat` and applying a layout
  restores the original value.

## Fixed

- The installer never added the library path or registered the design-time
  package. The 2.2.0 installer has this fault.
- The header menu opened at the wrong place on the screen.
- With a hidden column, footer totals to its right were under the wrong columns.
- A filter applied after a server sort fell back to the client.

The [changelog](../../CHANGELOG.md) has the full list.

## Upgrading

Rebuild all packages and applications that use the grid; do not mix old and new
DCU or BPL files. Projects that list source units explicitly must add the new
ones. See the [upgrade guide](V2_3_0_UPGRADE_DRAFT.md).

## Known limits

- **Not cleared for production financial use.** Exact arithmetic is limited to
  the documented field types and databases.
- Delphi 12 Athens is the only verified version. The Delphi 10.3 projects are
  experimental: this version has not been compiled there, and the installer has
  no 10.3 packages.
- Exports with display formats can be slower than in 2.2.0.
