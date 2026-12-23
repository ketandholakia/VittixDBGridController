# Checklist filter (design)

**Status: implemented. Server results are compared with the client on SQLite
only; Firebird is not yet verified.**

An opt-in list of the column's values with a tick box on each, a search box, and
Select all / Clear, in the existing filter popup.

```pascal
Grid.FilterPopupStyle := vfpChecklist;   // default: vfpOperator (today's popup)
```

The default stays `vfpOperator`, so existing applications, DFMs and popup tests
do not change.

## Popup

```text
Filter for "Region":
[ Search values...                 ]
[x] (Select all)
[x] (Blank)
[x] East
[ ] North
[x] South
3 of 4 selected
[Clear Filter] [Saved...] [Condition...]        [OK] [Cancel]
```

- The dialog becomes resizable in list mode.
- Search narrows what is shown. Ticks are held in a model apart from the list
  box, so hidden items keep their state. `(Select all)` acts on shown items.
- `Condition...` switches to today's operator and value editors. A column that
  already has an operator filter opens there, with a button back to the list.
- OK with everything ticked clears the column filter. OK with nothing ticked is
  disabled.
- While a saved filter set drives the grid, the list is disabled with a hint.
  Stored groups override column texts, so ticks would have no effect.

## Filter text

The selection is stored in the column's `FilterText`, so filter sets, the
controller, events and provider routing carry it without a new data model.

```text
@in:["East","South",null]       keep these values
@notin:["North"]                keep everything except these
```

`null` means `(Blank)`: a NULL field or empty display text. The payload is a
JSON array. Text that does not parse as one stays a plain Contains filter, so a
search for `@in:abc` behaves as before.

Which one the popup writes follows what the user did:

| Starting point | Written | New value appearing later |
|---|---|---|
| All ticked, user unticks some | `@notin` | shown |
| Clear, user ticks some | `@in` | hidden |
| Search, then OK | `@in` of the ticked shown items | hidden |

Two operators, `vfmInList` and `vfmNotInList`, are **appended** to the operator
table, which keeps the persisted `OperatorIndex` values valid. The operator
combo must skip them; today it adds every table entry.

Alternative rejected: one OR group per value. Groups OR whole AND sets, so
several columns with several values each would multiply into every combination.

## Matching

The list and the engine must compare the same string: trimmed **display text**,
upper-cased with `AnsiUpperCase`.

`CompileCondition` turns the array into a sorted `TArray<string>` plus a
has-blank flag. Each record costs one binary search and no parsing. A record
field keeps the compiled condition free of owned objects.

Numeric and date columns match on display text too, as `=` does today.
`vfnExact` does not change that.

## Collecting values

The current popup already lists display text for the operators that compare it,
and stored values for those that parse their operand. The checklist uses the
display list. `LoadDistinctValues` needs one change.

**Ignore this column's own filter.** The scan walks the filtered view, so a
filtered column would list only the values already kept. Add an engine
method that skips one field's condition, re-evaluates, scans and restores.
Other columns, global search and the application's `OnFilterRecord` stay in
force. This costs two extra filter passes, only for an already filtered
column.

Values named in the current filter are always added to the list, even when the
scan does not find them.

The list is capped by `FilterListMaxValues` (default 10000). When the cap is
reached the popup says the list is incomplete.

## Server mode and paging

The scan sees loaded rows only. With a provider or a paged dataset the list can
be incomplete, and the popup says so. An event lets the application supply the
full list, for example from `SELECT DISTINCT`:

```pascal
OnGetFilterValues(Sender, FieldName: string; Values: TStrings;
  var Handled: Boolean);
```

`TVittixSQLBuilder.BuildCondition` translates the list:

- Text columns: `UPPER(col) IN (:p1, :p2, ...)`, plus `col IS NULL` or
  `col = ''` for blank.
- `@notin`: `NOT IN`, keeping NULL rows unless blank is excluded.
- Integer columns without a display or edit format and no `OnGetText`: native
  `IN` over `BIGINT` parameters.
- Anything else, or more than 1000 values: not expressible, handled by the
  existing fallback rules.
- Exact server filtering: rejected in the first version.

`UPPER` follows the backend's collation. SQLite folds ASCII only, so a value
differing only in the case of an accented letter can match on the client and not
on the server.

## Other surfaces

| Surface | Change |
|---|---|
| Filter row | Show `3 selected` or `1 excluded`, read-only; Ctrl+Delete still clears |
| `filter.ini` history | Do not store list filters: `TIniFile.ReadString` truncates at about 2047 characters |
| Filter sets | No format change. An older version reads `@in:` as Contains and matches nothing |
| `OnValidateFilter` | Receives the encoded text for list filters |
| `ApplyColumnFilterText` | Limit is 4096 characters; raise it for list filters only |

## Delivery

1. Operators, parser and client matching.
2. Popup list mode and `FilterPopupStyle`.
3. Value scan that ignores the column's own filter.
4. Filter row summary and history exclusion.
5. SQL translation and `OnGetFilterValues`.
6. Feature demo, README, API guide, changelog.

Steps 1 to 4 are usable on their own for client-side grids. Until step 5, list
filters are not expressible on the server.

## Tests

- Parsing: valid, malformed and literal `@in:` text; quotes, pipes, Unicode.
- Matching: NULL and blank, case, formatted numeric and date columns, `@notin`
  with rows added later, AND across two columns.
- Popup: search keeps hidden ticks, all ticked clears, cap notice, filtered
  column lists all values, record position and `Filtered` restored.
- Compatibility: operator indexes unchanged, `vfpOperator` popup unchanged.
- SQL: each dialect's text, parameter cap, fallback reasons, SQLite and
  Firebird results against the client results.

## Open questions

- Should date columns group by year and month, as Excel does? Proposed: later.
- Show a row count next to each value? Proposed: later; cheap on the client,
  a `GROUP BY` on the server.
