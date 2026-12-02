# Review completion batch 10: controller extraction

2026-12-02, Asia/Calcutta. The controller responsibility-extraction stage is
complete for the four boundaries below. The full review/release remains open.

## Resulting structure

TVittixDBGridController stays the public facade. Four collaborators now own
cohesive implementation responsibilities:

- Controller.DataLink dispatches native notifications through internal callbacks,
  clearing them before native teardown. The old TVittixGridDataLink class name and
  Create(Controller) entry point remain as a compatibility wrapper.
- Controller.Search owns the per-controller search buffer, timeout, Unicode path
  selection and bookmark-preserving fallback scan. Each operation receives the
  current grid/dataset binding; event dispatch still uses the facade as sender.
- Controller.Persistence owns layout column mapping, serialization, atomic file
  staging/path resolution and lazy saved-filter storage. The facade keeps update
  guards and cross-engine/event ordering. Layout capture reads the grid's published
  visual settings, including when called through a secondary controller.
- Renderer owns alternate-row/conditional-cell styling and its row-stripe cache.
  Native/application painting and selection-footer synchronization stay at their
  existing integration points.

None of these units imports the concrete grid or controller facade. The controller
continues to coordinate dataset/engine lifetime, provider/scope transitions and
input actions that share that lifecycle. Its physical line count decreases from
3781 to 3146 (635 lines, including comments/whitespace); this is a structural
measurement, not a runtime speedup claim. New interfaces/delegates add some code
outside the facade rather than eliminating the behavior.

Published/source/DFM contracts are retained. Controller public declarations match
when private accessor names/comments/whitespace are normalized; event type
declarations match and the concrete grid interface is unchanged. All four final
configurations write byte-identical legacy DFM and schema-v2 layout JSON snapshots
compared with the pre-extraction checkpoint. Source compatibility does not assert
binary/class-layout compatibility; rebuild packages and dependent applications.
Both package source layouts include the four new units.

See [collaborator ownership and boundaries](../design/CONTROLLER_COLLABORATORS.md).

## Lifecycle correction found during characterization

A new binding test reproduces a pre-existing VCL-window exception on completed
batch 9 sources. After rebinding the grid and destroying the active dataset,
footer removal resizes the grid while the native visual data link still reports
Active but its datasource's DataSet is already nil. The RTL TDataLink.RecordCount
getter dereferences that nil dataset during WM_SIZE.

The grid now skips only this inconsistent transitional resize. The native
LinkActive notification subsequently performs the final layout with an inactive
link. Ordinary resize and virtual message/controller integration retain their
normal routes. The test temporarily records window exceptions, restores the
application handler, and fails if any exception was swallowed by the VCL; it does
not change the library's global exception handling.

The identical 11-case contract fixture gives 10 passes / 1 failure before the
change and 11 passes afterward on every configuration. The failing before case
is BindingChangesUseCurrentDataset; the exception is also traced to the RTL getter
in the development debugger. This checkpoint is immediately before extraction,
not original HEAD. The extraction is not presented as eleven new functional
bug fixes.

## Verification

Delphi 12 / compiler 36.0, tests/Verify-FinancialSafety.ps1:

| Configuration | Discovered | Passed | Existing ignores | Contract cases passed | Actual Firebird cases |
| --- | ---: | ---: | ---: | ---: | ---: |
| Win32 Debug | 919 | 917 | 2 | 11 | 23 |
| Win32 Release | 919 | 917 | 2 | 11 | 23 |
| Win64 Debug | 919 | 917 | 2 | 11 | 23 |
| Win64 Release | 919 | 917 | 2 | 11 | 23 |

Zero failures/errors in all four final runs. All 20 rebuilds pass: four test
executables, twelve runtime/FireDAC/design packages, two benchmarks and two
arithmetic probes. The complete incremental fixture and financial/provider/scope
regressions pass. The verifier hashes source/package/test inputs and restores
tracked generated resources; a post-run check matches current files to the final
manifest. An actual Delphi 10.3 compiler was not exercised.

Contract coverage includes independent grids' search/event/repository/paint state,
current-binding lookup and destruction/rebind, corrupt-file recovery, update-guard
release after callback exceptions, read-lock lifetime during layout events, legacy
DFM load/rewrite, nil operations, the public data-link constructor and secondary
controller capture. Before and after use the same test-unit hash. Existing focused
search/layout/controller tests also passed before the full matrix.

Evidence: [batch10](evidence/review-completion/batch10/) contains final matrix
XML/build logs/manifest, comparison.json, architecture.json, normalized public API
and event declarations, all four paired DFM/JSON snapshots, before XML/log/build
output and the two-file source overlay. All other existing source files match the
checkpoint; the four collaborator units are additions. DUnitX's leak count is not
an independent heap audit.

## Next review stage

Typed conditional-formatting coverage is next, followed by the remaining
professional features and final release checks. Further provider/input extraction
can build on these boundaries as needed; their shared lifecycle coordination
remains explicit in the facade. No release, push or tag was performed.
