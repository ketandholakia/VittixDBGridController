# Controller collaborators

2026-12-02. TVittixDBGridController remains the application facade and owns the
collaborators. Its public methods, properties, event types and the grid's DFM
surface remain source-compatible. Rebuild packages/applications after the update;
class layout/binary ABI compatibility is not asserted.

| Unit | Responsibility | Retained state |
| --- | --- | --- |
| Controller.DataLink | Native TDataLink event dispatch | Callback references, cleared before native disconnection |
| Controller.Search | Type-ahead buffer, timeout, Unicode prefix/scan policy | One buffer/watch per controller |
| Controller.Persistence | Layout mapping/serialization/atomic files; lazy saved-set repository | Paths and one saved-set list per controller |
| Renderer | Alternate-row and conditional-cell paint styling | One row-stripe cache per controller |
| Controller | Dataset/engine ownership, provider/scope transitions, event ordering and refresh coordination | Shared lifecycle and application-facing configuration |

The collaborators do not import the concrete TVittixDBGrid or the controller
facade. Search and drawing receive current grid/dataset context per operation;
they do not retain those objects. Persistence column mapping receives metadata
and a move callback; the facade retains the update guard, sort/filter/aggregation
coordination and application event sender. Storage callbacks retain the previous
state/stream lifetime, including the read lock during OnAfterApplyLayout.

The existing TVittixGridDataLink name and Create(Controller) constructor remain
in Controller.pas as a compatibility wrapper over the independent dispatcher.
Public incremental-search modes/events stay declared in Controller.pas. Existing
applications use the same controller/grid properties and methods; the helper
objects are not component/DFM entries and no new application initialization is
needed. Both runtime package source lists include the four new units.

A matched legacy DFM fixture is read and rewritten with identical bytes, and a
representative schema-v2 layout produces identical JSON before/after extraction.
Public controller declarations match after normalizing private property accessor
names/comments/whitespace. These checks establish the exercised contracts, not
compatibility with every possible application or a previous compiled binary.

The lifecycle tests also expose an existing resize race: datasource removal can
clear DataSet before the VCL visual link consumes its inactive notification.
Footer teardown then sends WM_SIZE and the VCL RecordCount getter dereferences
nil. TVittixDBGrid now ignores that transitional resize; native LinkActive then
performs the final layout once the visual link is inactive. Ordinary resizing,
message routing and application paint handlers keep their normal paths.

Provider transitions and input/engine coordination deliberately stay in the
facade because they share lifecycle/scope invariants. Further extraction can use
these boundaries as additional features evolve. This change reduces controller
responsibility without introducing a second event-hooking framework.
