# Column filter row

`Grid.FilterRowVisible := True` enables an opt-in filter band beneath the native
column captions. The default is False. It uses ordinary field filters and the
existing filter grammar/provider route, with no extra record or dataset field.

```pascal
Grid.FilterRowVisible := True;
// Optional programmatic equivalent (also works with the band hidden):
Grid.Controller.ApplyColumnFilterText('Amount', '>=100');
```

Type into a column editor and press Enter to apply that column. Escape reloads
its applied value; Ctrl+Delete clears and applies it. Typing, leaving the editor,
and Tab do not apply. Conditions across columns use the existing AND semantics.
There is no debounce timer or automatic query on each character. The existing
numeric path retains exact integer operands, including values above 2^53.

The band expands the single native title row, keeping captions and their filter/
sort glyphs above the editors and data below. It follows hidden, reordered,
resized, frozen and horizontally scrolled columns, with clipping at the frozen
region. Normal and right-to-left geometry are covered. The band is suspended
when titles are disabled, the title structure has more than one fixed row, or
the read-only grouped projection is active. Runtime controls are created only
when the grid has a parent. Each distinct field has one editor; duplicate columns
bound to the same field share the editor at the last column's position.

The dataset must be active and in dsBrowse. Applying while editing/inserting
raises without posting or cancelling. An inactive controller, saved filter set,
stored OR-group filter or global search blocks application with a hint explaining
what to clear. These modes are not silently replaced by an AND filter.

Drafts survive ordinary layout changes and hiding a column. Clean editors track
external filter changes. If the same applied field changes while its editor has
a draft, applying raises a conflict until Escape reloads it. Rebinding the source
resets drafts; removing a column releases its editor. A failed apply keeps the
draft and error text/hint. `FilterRow.LastError` and
`FilterRow.EditorForField(FieldName).ErrorText` expose the error. Keyboard handlers
show it inline; `FilterRow.ApplyField` and `Controller.ApplyColumnFilterText` raise
to their callers. These controls borrow the grid font and VCL style palette.

Application validation runs before changing column metadata; a rejection keeps
the previous filter. Existing engine/provider validation still runs during route
application. A later route failure follows the existing failed-filter contract,
including invalid totals; it is not a transaction that restores the old query.
Successful application uses the shared refresh route and raises OnFilterApplied
once, preserving the existing selection invalidation behavior.

Only FilterRowVisible is stored in DFM and optional schema-v2 JSON
`filterRowVisible: true`. Missing layout members default to False. Raw filter
text, drafts, editor controls and error state are not persisted by this feature.

The new unit is `Vittix.DBGrid.Filter.Row`; both runtime package source sets
include it. Rebuild dependent packages. The verified compiler is Delphi 12 / 36.0;
Delphi 10.3 compilation, broad DPI/theme checks and IDE installation remain open.
See [batch 15](../audits/REVIEW_COMPLETION_BATCH_15.md) for verification evidence.
