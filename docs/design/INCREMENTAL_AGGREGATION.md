# Incremental aggregation contract

2026-12-02. The native memory-dataset Count/Sum/Avg stage is implemented and
verified within the admission rules below. Other operations and uncertain cases
retain the existing full-scan/provider paths.

## Enabling and forcing verification

`Grid.IncrementalAggregation := True` enables admission; the default is False.
The controller exposes the same property. Configure Count, Sum or Avg as usual.
For TFDMemTable, link the optional VittixDBGridControllerFD runtime package or
include `Vittix.DBGrid.Provider.FireDAC` in the application's uses clause. That
unit registers the native memory adapter; no provider object needs to be assigned.
The core runtime package retains no FireDAC dependency.

`Grid.Controller.Refresh` publishes a valid committed cache or runs the normal
fallback. `Grid.Controller.AggregationEngine.Recalculate` always forces a full
scan, including when a valid cache exists. `FullScanCount`,
`IncrementalUpdateCount` and `HasIncrementalCache` expose actual engine work.
No mutation journal or dataset event hooks are installed in the default mode.
For standalone engines, set callbacks first, then explicitly certify their
unfiltered view using CanIncrement; replacing a callback revokes certification.

## Supported arithmetic

| Native stored field | Legacy Count | Legacy Sum/Avg | Exact Count | Exact Sum/Avg |
| --- | --- | --- | --- | --- |
| Native integer | Yes | Checked Int64 | Yes | Int64 within checked admission |
| Native Currency | Yes | Checked scaled Currency | Yes | Existing unsupported source status |
| Native BCD/FMTBCD | Yes | Lossless four-place Currency domain | Yes | Uniform native BCD header and checked magnitude domain |
| Other native stored fields | Yes | Existing full scan | Yes | Existing full scan/status |

This applies to the exact native TClientDataSet and registered TFDMemTable
classes, the default aggregation scope, and the controller's unfiltered local
view. Count excludes nulls. Empty/all-null values, variant types, exact
status/kind/counts/precision/scale and AVG rounding follow the full scan.
Integer, Currency units and decimal contributions never pass through Double.

Integer and legacy Currency/BCD Sum/Avg caches require the sum of absolute
contributions to fit High(Int64), using scaled units for monetary values. This
ensures every scan prefix and delta intermediate fits, preventing a delta from
bypassing overflow or changing exact decimal promotion. Low(Int64), amounts
outside that bound, lossy legacy decimal conversion and count-capacity
uncertainty use the full scan.

Exact BCD/FMTBCD requires a uniform native precision/scale header across current
non-null contributions. The absolute magnitude bound must fit that same header
without a carry. Delphi BcdAdd normalizes mixed headers; those cases conservatively
rescan to preserve the full scan's representation as well as its numeric value.
Multiple-row zero sums rescan because signed-zero representation can depend on
scan order. A fixed-size XOR of native BCD payloads recovers the exact single
remaining value after deletion, including its header and signed zero. No per-row
cache is retained. Native source storage can itself coerce an assigned decimal;
the oracle and delta both operate on the actual stored native value.

A private candidate is validated before publication. Changing the active operation
invalidates the cache. Use GetAggregation/GetExactAggregation for the configured
operation; unrelated extremum members of the public legacy accumulator are not
maintained by a Count/Sum/Avg delta.

## View admission and fallback

Filters/global search, application filter callbacks, ranges, master/detail or
nested views, status-filter views, providers and explicit data scopes decline.
TFDMemTable filtered/distinct indexes decline, as do unenforced unique index
views. Opaque BeforeScroll, AfterScroll and OnCalcFields callbacks decline because
their navigation side effects cannot certify a stable view. Queries, paged/custom/
derived datasets, approximate floating Sum/Avg, calculated/custom fields and
Min/Max keep their full scans or provider routes. Mixed column sets decline as a
whole when any active operation is unsupported.

Direct CloneCursor datasets decline. Writes must go through the tracked dataset
instance: do not enable for storage written through another shared CloneCursor
instance or raw MIDAS/DatS interfaces. Read-only oracle clones are safe. A root
container does not expose every external writer, so the adapter cannot certify
shared external writes. Use the forced full scan after changes outside the
journal contract, or leave the option disabled for that source.

## Committed mutation journal and lifetime

A lazy, unnamed dataset-owned TVittixMutationJournal chains BeforeEdit,
BeforeInsert/AfterInsert, BeforePost/AfterPost, BeforeDelete/AfterDelete,
BeforeCancel/AfterCancel and OnPostError/OnDeleteError. It captures typed old/new
snapshots, native bookmark identity and record-count evidence. BeforeInsert
captures the committed count before a native pending insert buffer can change
RecordCount. A monotonically increasing notification token prevents replay or
missed notifications from applying a delta. Only certified commits advance totals.
Cancel and scrolling never apply deltas; duplicate/uncertain After notifications
invalidate and rescan.

Original Before handlers run before capture, so successful application
normalization is included. Committed results update before original After
handlers. Finally blocks retain application After handlers if a fallback scan
raises; original application exceptions propagate. All live subscribers are
notified even if another consumer raises. Runtime replacement of a tracked
handler disables admission without overwriting the application's replacement.

The journal lives until dataset destruction, even after a controller is detached
or optimization is disabled. This keeps a third-party wrapper's captured journal
method valid. Consumers unsubscribe on destruction; dataset destruction clears
engine references. The helper does not own a grid. Native source registrations
are removed when their optional package finalizes.

## Invalidation and work bounds

Bulk writes under DisableControls invalidate private results and perform one
full scan at EnableControls. AppendRecord/InsertRecord convenience operations
internally disable controls and use this fallback too. Metadata/operation/mode/
AVG-scale changes, sorting, filtering, undo/cancel-updates, close/reopen and unknown
dataset-change notifications invalidate. Recognized deDataSetScroll notifications
can reuse a cache; First/Last and ambiguous buffer changes conservatively rescan.

Data-link events defer while an operation is pending. Explicit Refresh or
Recalculate can abandon a failed pending operation and rebuild, including when
an application BeforeScroll aborted Delete before native AfterDelete. Scanning
guards prevent recursive recalculation. A committed mutation during a scan
invalidates publication rather than returning partial totals.

Persistent memory is proportional to active aggregate columns plus a bounded
number of field snapshots, independent of row count. Initial/fallback scans are
O(rows × active columns). Certified commits update column statistics without
another row traversal. This is a scan-count guarantee, not a measured latency or
heap-memory speedup claim. One-million-row and broader workload measurements are
not established by the current evidence.

## Verification

The 86-case incremental fixture covers both native containers. Thirty Count/Sum/
Avg mode/source/type combinations each exercise 120 mutation/cancellation steps
against an independent engine forced to scan. Comparisons include variants and
exact status/kind/counts/precision/scale. Those admitted sequences perform zero
additional live scans. Separate 100,000-row cases for each container perform
500 posted edits with 500 delta updates and zero extra full scans, then compare
to an independent full scan.

Additional cases cover empty/null transitions, bulk reseeding, filter/sort/range/
index/reopen, native uniqueness failures, normalization and callback exceptions,
duplicate notifications, undo/cancel-updates, consumer failures, replacement and
wrapper lifetime, source destruction, multiple grids, callback revocation, opt-out,
overflow, decimal header/carry/zero transitions, custom AVG scales and mutation
during a scan. CDS oracles copy the packet; FD oracles use a separate read-only
clone cursor. Both have separate columns/statistics and no incremental policy.
See the batch 9 audit for the final compiler matrix and captured evidence.

## Stage2 independent randomized verification

Release preparation adds20 deterministic fixed-seed `$5EED2045` cases with240
mutations each. CDS/FD xlegacy/exact xCOUNT/SUM/AVG/MIN/MAX are checked after
every step against an independent bounded integer full scan;exact AVG uses
integer rational half-even rounding to eight places. Initial incremental cache
admission is asserted for SUM/COUNT/AVG;MIN/MAX continue full-scan fallback.
Existing source/configuration/filter/scope/recovery tests remain complementary.
See [Stage2 audit](../releases/V2_3_0_STAGE_2_CORRECTNESS_AUDIT.md). Supported
incremental operations and source admission are unchanged;Stage3 scale/memory
and owner acceptance remain outstanding.
