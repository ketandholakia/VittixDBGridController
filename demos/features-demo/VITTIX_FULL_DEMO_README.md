# Vittix DBGrid Feature Demo

Shows the grid's features on 200 sample orders. No database is needed.

Open `VittixDBGridFullDemo.dpr` in Delphi and run it. The Delphi packages do not
have to be installed to run it, only to open the form in the designer.

## Using the demo

The list on the left switches features on and off. Select one to read what it
does and see the code that enables it.

| Group | Features |
|---|---|
| Look | Column bands, alternating rows, colored status, wrapped notes |
| Columns | Freeze first two, freeze last |
| Filtering | Checklist filter, filter row |
| Rows | Grouping, order lines (master-detail), checkboxes, edit in the grid |
| Totals | Footer, calculated total |

Grouping and order lines cannot be shown together; switching one on switches the
other off.

The toolbar has the rest:

- **Search all columns** and **Clear filters**
- **Record**: add, delete, edit notes, copy. The same menu opens on a right-click
  in the grid.
- **Columns**: choose columns, column settings
- **Filters**: save the current filters and use them again
- **Layout**: save, load, or reset the view
- **Export**: all formats, a quick Excel file, or a landscape PDF. PDF pages are
  images, and opened order lines are not included.
- **Data**: sample orders, or 100,000 rows in SQLite. In server mode filters,
  sorting and totals run as SQL; auto mode uses the application when SQL cannot
  do it. The feature list and most menus are off in these modes.
- **Style**: VCL styles, loaded from the `styles` folder

**Tips** lists what works at any time, such as sorting, filtering from a title,
and typing to search.

To paste cells from a spreadsheet, switch on **Edit in the grid** first. Typing
then edits a cell instead of searching.

## Shortcut summary

Column chooser:

- `Ctrl+F` focus search
- `Esc` clear search
- `Ctrl+A` select all
- `Ctrl+N` select none
- `Ctrl+R` reset layout
- `Ctrl+Plus` increase width
- `Ctrl+Minus` decrease width
- `Ctrl+Up` move selected column up
- `Ctrl+Down` move selected column down

Filter popup:

- `Enter` apply changes
- `Esc` cancel
- `Ctrl+Shift+H` clear history
- `Not Between` is available in the operator list
- Distinct-value mode is available when the popup is configured for it

Footer popup:

- `Del` clear the current aggregation
- `Ctrl+Del` clear all aggregations
- `Ctrl+C` copy the current aggregation
- `Ctrl+Shift+C` copy all aggregations
- `Ctrl+Shift+F` copy the footer summary

## Where to look in the code

Everything is in `VittixDBGridForm.pas`:

- `SetFeature` has the code for every item in the list
- `ConfigureColumns` sets the editors, totals and column bands
- `LoadOrderDetails` fills the order lines
- `CreateServerGrid` connects a grid to a database query

## Saved files

Layouts, filter history, saved filters and export choices go to
`features-demo-state` next to the program, or to a temporary folder when that
one cannot be created. The sample data is the same on every start; changes to it
are not saved.
