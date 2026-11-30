unit Vittix.Benchmarks.Runner;

{

  Shared measurement helpers for every scenario.

  - Measure(): warm-up iterations first (not recorded), then the measured
    iterations, one wall-clock sample each, in microseconds.
  - Counters(): snapshots the diagnostics counters for the result row.
  - DiagCounters string format: 'Name=Value;Name=Value'.

  Wall-clock durations use TStopwatch (QueryPerformanceCounter); the
  reported unit is microseconds. "Rows per second" is derived from the
  median duration and the row count of the operation.

}

interface

uses
  System.SysUtils,
  System.Classes,
  System.Diagnostics,
  Vittix.DBGrid.Diagnostics,
  Vittix.Benchmarks.Stats,
  Vittix.Benchmarks.Options;

type
  TBenchRunner = class
  public
    /// <summary>Runs AWarmup unrecorded iterations, then AIterations
    /// measured ones. The action must be repeatable.</summary>
    class function Measure(AWarmup, AIterations: Integer;
      const AAction: TProc): TBenchStats;
    /// <summary>One timed execution in microseconds (for sequences that
    /// must be timed as a whole).</summary>
    class function TimeOnce(const AAction: TProc): Int64;
    class function Counters(const AIndices: array of TVittixDiagCounter): string;
    class function CounterValue(AIndex: TVittixDiagCounter): Int64;
    class function TimerValue(AIndex: TVittixDiagTimer): Int64;
    class function RowsPerSecond(ARows: Integer; AMedianMicros: Int64): Double;
    /// <summary>Pumps pending VCL messages so timers and paint requests
    /// settle (rendering and debounce scenarios only).</summary>
    class procedure PumpMessages(AForMilliseconds: Integer = 0);
    /// <summary>Joins 'a, b, c'.</summary>
    class function List(const AItems: array of string): string;
  end;

implementation

uses
  Winapi.Windows,
  Vcl.Forms,
  Vcl.AppEvnts,
  System.Math;

class function TBenchRunner.Measure(AWarmup, AIterations: Integer;
  const AAction: TProc): TBenchStats;
var
  Sample: TBenchSample;
  I: Integer;
  Watch: TStopwatch;
  Micros: Int64;
begin
  Sample := TBenchSample.Create(AIterations);
  try
    for I := 1 to AWarmup do
      AAction();
    for I := 1 to AIterations do
    begin
      Watch := TStopwatch.StartNew;
      AAction();
      Watch.Stop;
      Micros := Watch.ElapsedTicks * 1000000 div TStopwatch.Frequency;
      Sample.Add(Micros);
    end;
    Result := Sample.Compute;
  finally
    Sample.Free;
  end;
end;

class function TBenchRunner.TimeOnce(const AAction: TProc): Int64;
var
  Watch: TStopwatch;
begin
  Watch := TStopwatch.StartNew;
  AAction();
  Watch.Stop;
  Result := Watch.ElapsedTicks * 1000000 div TStopwatch.Frequency;
end;

class function TBenchRunner.Counters(
  const AIndices: array of TVittixDiagCounter): string;
var
  I: Integer;
  SB: TStringBuilder;
begin
  SB := TStringBuilder.Create;
  try
    for I := Low(AIndices) to High(AIndices) do
    begin
      if SB.Length > 0 then
        SB.Append(';');
      SB.Append(TVittixDBGridDiagnostics.CounterName(AIndices[I]));
      SB.Append('=');
      SB.Append(IntToStr(TVittixDBGridDiagnostics.Counter[AIndices[I]]));
    end;
    Result := SB.ToString;
  finally
    SB.Free;
  end;
end;

class function TBenchRunner.CounterValue(AIndex: TVittixDiagCounter): Int64;
begin
  Result := TVittixDBGridDiagnostics.Counter[AIndex];
end;

class function TBenchRunner.TimerValue(AIndex: TVittixDiagTimer): Int64;
begin
  Result := TVittixDBGridDiagnostics.TimerTicks[AIndex];
end;

class function TBenchRunner.RowsPerSecond(ARows: Integer;
  AMedianMicros: Int64): Double;
begin
  if (AMedianMicros <= 0) or (ARows <= 0) then
    Exit(0);
  Result := ARows * 1000000.0 / AMedianMicros;
end;

class procedure TBenchRunner.PumpMessages(AForMilliseconds: Integer);
var
  Watch: TStopwatch;
begin
  if AForMilliseconds <= 0 then
  begin
    Application.ProcessMessages;
    Exit;
  end;
  Watch := TStopwatch.StartNew;
  repeat
    Application.ProcessMessages;
    Sleep(1);
  until Watch.ElapsedMilliseconds >= AForMilliseconds;
end;

class function TBenchRunner.List(const AItems: array of string): string;
var
  I: Integer;
begin
  Result := '';
  for I := Low(AItems) to High(AItems) do
  begin
    if I > Low(AItems) then
      Result := Result + ', ';
    Result := Result + AItems[I];
  end;
end;

end.
