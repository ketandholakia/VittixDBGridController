# Review completion batch 15: column filter row

2026-12-02, Asia/Calcutta. This stage adds opt-in per-field editors below ordinary
native column titles. The complete source review and release remain open.

## Result

FilterRowVisible defaults to False. The band expands the existing single title
row without adding a data row or changing fields/bookmark ownership. Editors
follow field columns through resizing, hiding, reordering, freezing, horizontal
scrolling and right-to-left geometry. Unbound columns retain their native space.
The band is suspended for hidden/multiple title rows and grouped projections;
removing it restores the ordinary title height. Runtime controls have no owner
and are freed explicitly, keeping them out of DFM serialization.

Enter applies a draft, Escape reloads the applied text and Ctrl+Delete clears it.
Typing and leaving an editor do not apply. Application validation precedes metadata
mutation. Inline errors retain rejected text, and public ApplyField raises for
programmatic callers. Clean editors follow external changes; dirty same-field
conflicts require Escape instead of overwriting the external filter. Binding
changes reset drafts and removed columns release their editor.

The controller's ApplyColumnFilterText routes through the existing filter engine,
refresh and filter event. Active edit/insert states reject without implicit posts
or cancellation. Saved filter sets, stored OR groups and global search block the
column editor so their semantics are preserved. Exact numeric filtering continues
to distinguish native integer values above 2^53. Later route failures retain the
existing failed-filter contract rather than promising query rollback.

Only the presentation mode is persisted in DFM and optional schema-v2 layout JSON;
legacy layouts default to False. Runtime drafts/text/errors are not saved. Both
runtime package source sets reference the new Filter.Row unit. See the
[behavior and limits](../design/COLUMN_FILTER_ROW.md).

## Verification

Delphi 12 / compiler 36.0, tests/Verify-FinancialSafety.ps1:

| Configuration | Discovered | Passed | Existing ignores | Filter-row cases passed | Actual Firebird cases |
| --- | ---: | ---: | ---: | ---: | ---: |
| Win32 Debug | 1212 | 1210 | 2 | 40 | 23 |
| Win32 Release | 1212 | 1210 | 2 | 40 | 23 |
| Win64 Debug | 1212 | 1210 | 2 | 40 | 23 |
| Win64 Release | 1212 | 1210 | 2 | 40 | 23 |

Zero final failures/errors. All 20 rebuilds pass: four test executables, twelve
runtime/FD/design packages, two benchmarks and two arithmetic probes. Verification
input hashes match the current source, package and test files. The final native
visual fixture passes all forty cases; its capture matches the inspected image.
The forty cases cover CDS/FDMemTable filters, exact large integers, multiple-field
AND conditions, empty-result recovery, keyboard actions/focus, editor drafts,
external filter conflicts, application validation, editing/insert protection,
source close/free/rebind, global search and OR-group protection, controller
inactivation, geometry/unbound/frozen/scroll/RTL alignment, title/group suspension,
layout/DFM persistence, callback hiding, bookmark preservation and native rendering.

Evidence: [batch15](evidence/review-completion/batch15/) contains the final XML,
logs and source hashes, fixture verification, a native window capture, and the
completed batch-14 source checkpoint hashes/changed-source overlay. The live
capture was inspected for captions, all three aligned editors, draft text and
source rows. PaintTo does not reliably capture nested native TEdit children in
this environment, so the visual fixture uses the shown form's client DC.
This is one native visual sample, not broad DPI/theme certification.

This new API has no matched old-source same-fixture failure count or speedup
claim. The first matrix attempt passed both Win32 runs and stopped at a Win64
test assertion type mismatch; the final evidence is from the subsequent complete
matrix after that fix and the unbound-column alignment regression.

## Remaining work

Multi-line cell rendering is the next review feature. Multi-level header bands,
grouped filter editing, duplicate-field independent editors, broad DPI/styles,
actual Delphi 10.3 compilation, supported-source/backend financial certification,
scalability and final release verification remain open. Rebuild dependent
packages; source/DFM additions do not promise binary-layout compatibility.
