unit Vittix.DBGrid.Diagnostics;

{

  Lightweight, opt-in performance diagnostics for Vittix.DBGrid.

  Phase 2 design contract (docs/audits/PHASE_2_PERFORMANCE_BASELINE.md):

  - DISABLED by default. The disabled path costs one well-predicted branch
    on a class Boolean per instrumented site - no allocations, no locks,
    no per-record or per-cell timing calls. Overhead is measured, not
    assumed (Phase 2N).
  - Counters and elapsed times are kept separate. Counters are Int64
    occurrences; timers accumulate TStopwatch ticks and are converted to
    microseconds/milliseconds only when read.
  - All instrumented code runs on the main VCL thread, so the arrays need
    no synchronization (single-threaded by construction; no locks exist
    anywhere in this unit).
  - Counters are PROCESS-WIDE, not per grid instance: the intended
    consumers are the standalone benchmark application (one scenario at a
    time, Reset before each measurement) and deterministic
    operation-count checks in the regression tests. Per-grid telemetry is
    explicitly out of scope.
  - No history is kept (only cumulative values), nothing is written to
    disk, and no business data (field values, record contents) is ever
    recorded - only counts and durations.
  - The unit lives in the runtime package and adds no dependency beyond
    System.Diagnostics/System.SysUtils.

  Existing instrumentation that stays as-is:
  - TVittixDBGridAggregationEngine.FullScanCount (public, per engine
    instance) remains the per-engine scan counter; the global
    vdcAggregationFullScans aggregates across engine instances for
    benchmark reporting.
  - The $IFDEF DEBUG OutputDebugString line in
    TVittixDBGridAggregationEngine.Recalculate remains debug-only
    logging; this unit is the production-invisible replacement for
    anything finer.

}

interface

uses
  System.SysUtils,
  System.Diagnostics;

type
  /// <summary>Cumulative occurrence counters. Values are Int64 and only
  /// change while diagnostics are enabled.</summary>
  TVittixDiagCounter = (
    /// Recalculate invocations that reached the scan setup (active
    /// dataset, no pending edit).
    vdcAggregationCalls,
    /// Full dataset scans executed by aggregation engines (mirrors the
    /// per-engine FullScanCount, process-wide).
    vdcAggregationFullScans,
    /// Records visited by aggregation scans (post-filter rows).
    vdcAggregationRowsVisited,
    /// Filter ApplyFilter invocations that passed the entry guards.
    vdcFilterApplyCalls,
    /// Per-record filter evaluations (InternalAcceptRecord invocations,
    /// including the aggregation engine's probes).
    vdcFilterEvaluationCalls,
    /// Records the dataset asked to re-evaluate (DoFilterRecord
    /// invocations during a filtered pass).
    vdcFilterRowsEvaluated,
    /// Per-record evaluations that returned True.
    vdcFilterRowsAccepted,
    /// Sort ApplySorting invocations.
    vdcSortCalls,
    /// Controller Refresh invocations (requests, including coalesced
    /// ones).
    vdcControllerRefreshCalls,
    /// Server aggregate refresh invocations (controller).
    vdcServerAggregateCalls,
    /// Footer panel Paint executions.
    vdcFooterPaintCalls,
    /// Footer panel SyncLayout invocations (paint/scroll/size syncs).
    vdcFooterLayoutSyncCalls,
    /// Grid Invalidate requests issued by Vittix code paths.
    vdcGridInvalidationRequests,
    /// Grid Paint executions.
    vdcGridPaintCalls,
    /// Grid DrawColumnCell (data cell) invocations.
    vdcCellDrawCalls,
    /// AutoFitColumn invocations.
    vdcAutoFitCalls,
    /// Records measured by auto-fit scans (capped at 500 per column by
    /// design).
    vdcAutoFitRowsVisited,
    /// Export invocations (per format entry point).
    vdcExportCalls,
    /// Records written by exports.
    vdcExportRowsWritten,
    /// Bytes written by exports (destination stream/file content).
    vdcExportBytesWritten,
    /// Distinct-value scans executed for filter popups.
    vdcDistinctValueScanCalls,
    /// Records visited by distinct-value scans.
    vdcDistinctValueRowsVisited,
    /// Provider query round trips (server filter/sort re-queries).
    vdcProviderQueryCalls,
    /// Provider aggregate fetches (SELECT COUNT/SUM/... round trips).
    vdcProviderAggregateCalls,
    /// Page load invocations (paged datasets).
    vdcPageLoadCalls,
    vdcSortIndexBuilds,
    vdcSortSkipped,
    vdcExportCSVNumericParses,
    vdcFilterConditionCompiles,
    vdcFilterTypedEvaluations,
    vdcFilterFallbackEvaluations,
    vdcFilterDisplayReads,
    vdcFilterFullScans,
    vdcFilterLegacyNumericElisions,
    vdcFilterExactComparisons,
    vdcFilterApproximateComparisons
  );

  /// <summary>Cumulative elapsed-time accumulators. Values are Int64
  /// TStopwatch ticks; convert with Micros/Millis readers. Only change
  /// while diagnostics are enabled.</summary>
  TVittixDiagTimer = (
    /// Wall time spent inside aggregation Recalculate.
    vdtAggregationElapsed,
    /// Wall time spent inside filter apply/clear (including the dataset
    /// re-evaluation pass triggered by the Filtered toggle).
    vdtFilterElapsed,
    /// Wall time spent inside sort ApplySorting (index create/switch or
    /// IndexFieldNames assignment).
    vdtSortElapsed,
    /// Wall time spent inside grid Paint passes.
    vdtPaintElapsed,
    /// Wall time spent inside export operations.
    vdtExportElapsed,
    /// Wall time spent inside auto-fit scans.
    vdtAutoFitElapsed,
    /// Wall time spent inside provider query/aggregate round trips.
    vdtProviderElapsed,
    /// Wall time spent inside page loads.
    vdtPageLoadElapsed
  );

  /// <summary>Exception-safe timing scope. Start captures TStopwatch only
  /// when diagnostics are enabled; Stop is idempotent and adds the elapsed
  /// ticks exactly once. A stack record - no heap allocation. The caller
  /// places Stop in a finally block:
  ///   LScope := TVittixDiagScope.Start(vdtFilterElapsed);
  ///   try ... finally LScope.Stop; end;</summary>
  TVittixDiagScope = record
  private
    FTimer: TVittixDiagTimer;
    FWatch: TStopwatch;
    FRunning: Boolean;
  public
    class function Start(ATimer: TVittixDiagTimer): TVittixDiagScope; static;
    procedure Stop;
  end;

  TVittixDBGridDiagnostics = class
  private
    class var FEnabled: Boolean;
    class var FCounters: array[TVittixDiagCounter] of Int64;
    class var FTimers: array[TVittixDiagTimer] of Int64;
    class function GetEnabled: Boolean; static;
    class function GetCounter(AIndex: TVittixDiagCounter): Int64; static;
    class function GetTimerTicks(AIndex: TVittixDiagTimer): Int64; static;
  public
    /// <summary>Zeroes every counter and timer. Enabled state is left
    /// unchanged.</summary>
    class procedure Reset;

    /// <summary>Enables or disables collection. Disabled by default.
    /// Disabling keeps the collected values (use Reset to clear).</summary>
    class procedure SetEnabled(AEnabled: Boolean); static;

    class property Enabled: Boolean read GetEnabled write SetEnabled;

    class property Counter[AIndex: TVittixDiagCounter]: Int64
      read GetCounter;
    class property TimerTicks[AIndex: TVittixDiagTimer]: Int64
      read GetTimerTicks;

    /// <summary>Timer value in microseconds (rounded).</summary>
    class function TimerMicros(AIndex: TVittixDiagTimer): Int64;
    /// <summary>Timer value in milliseconds (fractional, reporting only).
    /// </summary>
    class function TimerMillis(AIndex: TVittixDiagTimer): Double;

    /// <summary>Increments a counter by ABy (default 1). No effect while
    /// disabled. Inline: the disabled path is a single branch.</summary>
    class procedure Inc(AIndex: TVittixDiagCounter; ABy: Int64 = 1); inline;

    /// <summary>Adds raw TStopwatch ticks to a timer. No effect while
    /// disabled.</summary>
    class procedure AddTicks(AIndex: TVittixDiagTimer; ATicks: Int64);

    /// <summary>Stable, machine-readable counter name (used by the
    /// benchmark result writer).</summary>
    class function CounterName(AIndex: TVittixDiagCounter): string;
    /// <summary>Stable, machine-readable timer name.</summary>
    class function TimerName(AIndex: TVittixDiagTimer): string;
  end;

implementation

{ TVittixDBGridDiagnostics }

class function TVittixDBGridDiagnostics.GetEnabled: Boolean;
begin
  Result := FEnabled;
end;

class function TVittixDBGridDiagnostics.GetCounter(
  AIndex: TVittixDiagCounter): Int64;
begin
  Result := FCounters[AIndex];
end;

class function TVittixDBGridDiagnostics.GetTimerTicks(
  AIndex: TVittixDiagTimer): Int64;
begin
  Result := FTimers[AIndex];
end;

class procedure TVittixDBGridDiagnostics.Reset;
var
  C: TVittixDiagCounter;
  T: TVittixDiagTimer;
begin
  for C := Low(TVittixDiagCounter) to High(TVittixDiagCounter) do
    FCounters[C] := 0;
  for T := Low(TVittixDiagTimer) to High(TVittixDiagTimer) do
    FTimers[T] := 0;
end;

class procedure TVittixDBGridDiagnostics.SetEnabled(AEnabled: Boolean);
begin
  FEnabled := AEnabled;
end;

class function TVittixDBGridDiagnostics.TimerMicros(
  AIndex: TVittixDiagTimer): Int64;
begin
  if TStopwatch.Frequency = 0 then
    Result := 0
  else
    Result := (FTimers[AIndex] * Int64(1000000)) div TStopwatch.Frequency;
end;

class function TVittixDBGridDiagnostics.TimerMillis(
  AIndex: TVittixDiagTimer): Double;
begin
  if TStopwatch.Frequency = 0 then
    Result := 0
  else
    Result := FTimers[AIndex] * 1000.0 / TStopwatch.Frequency;
end;

class procedure TVittixDBGridDiagnostics.Inc(AIndex: TVittixDiagCounter;
  ABy: Int64);
begin
  if not FEnabled then
    Exit;
  FCounters[AIndex] := FCounters[AIndex] + ABy;
end;

class procedure TVittixDBGridDiagnostics.AddTicks(AIndex: TVittixDiagTimer;
  ATicks: Int64);
begin
  if not FEnabled then
    Exit;
  FTimers[AIndex] := FTimers[AIndex] + ATicks;
end;

class function TVittixDBGridDiagnostics.CounterName(
  AIndex: TVittixDiagCounter): string;
const
  Names: array[TVittixDiagCounter] of string = (
    'AggregationCalls',
    'AggregationFullScans',
    'AggregationRowsVisited',
    'FilterApplyCalls',
    'FilterEvaluationCalls',
    'FilterRowsEvaluated',
    'FilterRowsAccepted',
    'SortCalls',
    'ControllerRefreshCalls',
    'ServerAggregateCalls',
    'FooterPaintCalls',
    'FooterLayoutSyncCalls',
    'GridInvalidationRequests',
    'GridPaintCalls',
    'CellDrawCalls',
    'AutoFitCalls',
    'AutoFitRowsVisited',
    'ExportCalls',
    'ExportRowsWritten',
    'ExportBytesWritten',
    'DistinctValueScanCalls',
    'DistinctValueRowsVisited',
    'ProviderQueryCalls',
    'ProviderAggregateCalls',
    'PageLoadCalls',
    'SortIndexBuilds',
    'SortSkipped',
    'ExportCSVNumericParses',
    'FilterConditionCompiles',
    'FilterTypedEvaluations',
    'FilterFallbackEvaluations',
    'FilterDisplayReads',
    'FilterFullScans',
    'FilterLegacyNumericElisions',
    'FilterExactComparisons',
    'FilterApproximateComparisons'
  );
begin
  Result := Names[AIndex];
end;

class function TVittixDBGridDiagnostics.TimerName(
  AIndex: TVittixDiagTimer): string;
const
  Names: array[TVittixDiagTimer] of string = (
    'AggregationElapsed',
    'FilterElapsed',
    'SortElapsed',
    'PaintElapsed',
    'ExportElapsed',
    'AutoFitElapsed',
    'ProviderElapsed',
    'PageLoadElapsed'
  );
begin
  Result := Names[AIndex];
end;

{ TVittixDiagScope }

class function TVittixDiagScope.Start(ATimer: TVittixDiagTimer): TVittixDiagScope;
begin
  Result := Default(TVittixDiagScope);
  if TVittixDBGridDiagnostics.Enabled then
  begin
    Result.FTimer := ATimer;
    Result.FWatch := TStopwatch.StartNew;
    Result.FRunning := True;
  end;
end;

procedure TVittixDiagScope.Stop;
begin
  if FRunning then
  begin
    FRunning := False;
    TVittixDBGridDiagnostics.AddTicks(FTimer, FWatch.ElapsedTicks);
  end;
end;

end.
