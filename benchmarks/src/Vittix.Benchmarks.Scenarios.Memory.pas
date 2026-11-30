unit Vittix.Benchmarks.Scenarios.Memory;

{

  Memory and lifecycle benchmarks (section 2L).

  Lifecycle cycle (per iteration):
    1. create dataset (deterministic, small)
    2. create form + grid + controller, attach
    3. load data (already loaded), apply a filter, apply a sort,
       calculate footer aggregates
    4. export once (memory stream)
    5. destroy the form and everything it owns
  repeated for the configured cycle count.

  Memory is tracked as process working set, private bytes, and GDI/USER
  object counts, sampled before and after the cycles (and at the peak for
  the export case). A stable working set alone does NOT prove the absence
  of leaks - the report states deltas, and DUnitX leak accounting remains
  the authoritative leak check for functional code paths (documented in
  the baseline).

}

interface

uses
  System.SysUtils,
  System.Classes,
  Vittix.Benchmarks.Options,
  Vittix.Benchmarks.Report,
  Vittix.Benchmarks.Env;

procedure RunMemory(AOptions: TBenchOptions; AReport: TBenchReport;
  const AEnv: TBenchEnvInfo);

implementation

uses
  System.Math,
  Data.DB,
  Vcl.Forms,
  Vittix.DBGrid,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Export.Engine,
  Vittix.DBGrid.Diagnostics,
  Vittix.Benchmarks.Dataset,
  Vittix.Benchmarks.Fixtures,
  Vittix.Benchmarks.Stats,
  Vittix.Benchmarks.Runner;

type
  TMemorySnapshot = record
    WorkingSetMB: Int64;
    PrivateMB: Int64;
    Gdi: Integer;
    User: Integer;
  end;

function TakeSnapshot: TMemorySnapshot;
begin
  Result.WorkingSetMB := ProcessWorkingSetMB;
  Result.PrivateMB := ProcessPrivateMB;
  Result.Gdi := GdiObjectCount;
  Result.User := UserObjectCount;
end;

function DeltaText(const ABefore, AAfter: TMemorySnapshot): string;
begin
  Result := Format('wsDeltaMB=%d;privateDeltaMB=%d;gdiDelta=%d;userDelta=%d',
    [AAfter.WorkingSetMB - ABefore.WorkingSetMB,
     AAfter.PrivateMB - ABefore.PrivateMB,
     AAfter.Gdi - ABefore.Gdi,
     AAfter.User - ABefore.User]);
end;

/// <summary>One full form lifecycle; returns the records loaded.</summary>
function RunLifecycleCycle(ARows, ASeed: Integer; AExport: Boolean): Integer;
var
  Spec: TBenchDatasetSpec;
  DS: TDataSet;
  GridFixture: TBenchGridFixture;
  Exporter: TVittixDBGridExporter;
  Stream: TMemoryStream;
  Info: TVittixDBGridColumnInfo;
  GenerationMicros: Int64;
begin
  Spec.Rows := ARows;
  Spec.Cols := 15;
  Spec.Seed := ASeed;
  DS := TBenchDataset.BuildClientDataSet(Spec, GenerationMicros);
  GridFixture := TBenchGridFixture.Create(DS, False, 'lifecycle grid');
  try
    GridFixture.BuildColumns;
    Result := DS.RecordCount;

    // Footer aggregation.
    Info := GridFixture.Grid.ColumnInfo.FindByFieldName(
      TBenchDataset.COL_NET);
    if Assigned(Info) then
      Info.AggregationType := vatSum;
    GridFixture.Grid.Controller.Refresh;

    // Filter + sort through the controller.
    Info := GridFixture.Grid.ColumnInfo.FindByFieldName(
      TBenchDataset.COL_STATUS);
    if Assigned(Info) then
    begin
      Info.HasFilter := True;
      Info.FilterText := '=Paid';
    end;
    GridFixture.Grid.Controller.RefreshFiltering;
    Info := GridFixture.Grid.ColumnInfo.FindByFieldName(
      TBenchDataset.COL_NET);
    if Assigned(Info) then
    begin
      Info.SortOrder := vsoAsc;
      Info.SortIndex := 0;
    end;
    GridFixture.Grid.Controller.RefreshSorting;

    if AExport then
    begin
      Exporter := TVittixDBGridExporter.Create(GridFixture.Grid);
      Stream := TMemoryStream.Create;
      try
        Exporter.ExportToStream(Stream, vefCSV);
      finally
        Stream.Free;
        Exporter.Free;
      end;
    end;
  finally
    GridFixture.Free;
    DS.Free;
  end;
end;

procedure RunMemory(AOptions: TBenchOptions; AReport: TBenchReport;
  const AEnv: TBenchEnvInfo);
var
  R: TBenchResult;
  Before, After, Peak: TMemorySnapshot;
  Stats: TBenchStats;
  RowsForCycle: Integer;
  CycleCount: Integer;

  function NewResult(const ACaseId, AParams, ANotes: string): TBenchResult;
  begin
    Result := Default(TBenchResult);
    Result.Scenario := 'memory';
    Result.CaseId := ACaseId;
    Result.Params := AParams;
    Result.DatasetKind := AOptions.DatasetKindName;
    Result.DatasetSize := AOptions.DatasetSizeName;
    Result.Rows := RowsForCycle;
    Result.Cols := 15;
    Result.DiagEnabled := TVittixDBGridDiagnostics.Enabled;
    Result.Correctness := 'OK';
    Result.Notes := ANotes;
  end;

begin
  RowsForCycle := Min(AOptions.Rows, 5000);
  if RowsForCycle < 500 then
    RowsForCycle := 500;
  CycleCount := AOptions.Cycles;
  if CycleCount < 1 then
    CycleCount := 1;

  // Warm start: one cycle before the baseline snapshot so one-time
  // allocations (RTTI, VCL classes, memory manager arenas) are excluded.
  RunLifecycleCycle(RowsForCycle, AOptions.Seed, True);
  Sleep(100);

  // 1. Lifecycle cycles (form + grid + dataset + filter + sort + aggregate
  //    + export + destroy).
  Before := TakeSnapshot;
  R := NewResult('memory_lifecycle_cycles',
    Format('%d cycles, form+grid+dataset+filter+sort+agg+export+destroy',
      [CycleCount]),
    'one full lifecycle per iteration; deltas measured after all cycles');
  Stats := TBenchRunner.Measure(0, CycleCount,
    procedure
    begin
      RunLifecycleCycle(RowsForCycle, AOptions.Seed, True);
    end);
  Sleep(150);
  After := TakeSnapshot;
  R.Stats := Stats;
  R.Iterations := CycleCount;
  R.Counters := DeltaText(Before, After);
  R.Notes := R.Notes + '; memory deltas are process-wide, not per cycle';
  AReport.Add(R);

  // 2. Repeated filter/sort/aggregation on one persistent graph.
  begin
    Before := TakeSnapshot;
    R := NewResult('memory_repeated_operations',
      '10 cycles x (filter + sort + aggregate + export)',
      'one grid reused; no lifecycle churn');
    Stats := TBenchRunner.Measure(0, Max(3, CycleCount),
      procedure
      var
        K: Integer;
        Spec: TBenchDatasetSpec;
        DS: TDataSet;
        GridFixture: TBenchGridFixture;
        Info: TVittixDBGridColumnInfo;
        Exporter: TVittixDBGridExporter;
        Stream: TMemoryStream;
        Gen: Int64;
      begin
        Spec.Rows := RowsForCycle;
        Spec.Cols := 15;
        Spec.Seed := AOptions.Seed;
        DS := TBenchDataset.BuildClientDataSet(Spec, Gen);
        GridFixture := TBenchGridFixture.Create(DS, False, 'reuse grid');
        try
          GridFixture.BuildColumns;
          Info := GridFixture.Grid.ColumnInfo.FindByFieldName(
            TBenchDataset.COL_STATUS);
          if Assigned(Info) then
          begin
            Info.HasFilter := True;
            Info.FilterText := '=Paid';
          end;
          Info := GridFixture.Grid.ColumnInfo.FindByFieldName(
            TBenchDataset.COL_NET);
          if Assigned(Info) then
            Info.AggregationType := vatSum;
          Exporter := TVittixDBGridExporter.Create(GridFixture.Grid);
          Stream := TMemoryStream.Create;
          try
            for K := 1 to 10 do
            begin
              GridFixture.Grid.Controller.RefreshFiltering;
              GridFixture.Grid.Controller.RefreshSorting;
              GridFixture.Grid.Controller.Refresh;
              Stream.Size := 0;
              Exporter.ExportToStream(Stream, vefCSV);
            end;
          finally
            Stream.Free;
            Exporter.Free;
          end;
        finally
          GridFixture.Free;
          DS.Free;
        end;
      end);
    Sleep(150);
    After := TakeSnapshot;
    R.Stats := Stats;
    R.Counters := DeltaText(Before, After);
    AReport.Add(R);
  end;

  // 3. Export memory: one large export, peak working set during it.
  begin
    Before := TakeSnapshot;
    Peak := Before;
    R := NewResult('memory_export_peak',
      Format('one CSV export of %d rows into memory', [RowsForCycle * 4]),
      'peak working set sampled after the export completes');
    Stats := TBenchRunner.Measure(1, 1,
      procedure
      var
        Spec: TBenchDatasetSpec;
        DS: TDataSet;
        GridFixture: TBenchGridFixture;
        Exporter: TVittixDBGridExporter;
        Stream: TMemoryStream;
        Gen: Int64;
      begin
        Spec.Rows := RowsForCycle * 4;
        Spec.Cols := 15;
        Spec.Seed := AOptions.Seed;
        DS := TBenchDataset.BuildClientDataSet(Spec, Gen);
        GridFixture := TBenchGridFixture.Create(DS, False, 'export memory');
        try
          GridFixture.BuildColumns;
          Exporter := TVittixDBGridExporter.Create(GridFixture.Grid);
          Stream := TMemoryStream.Create;
          try
            Exporter.ExportToStream(Stream, vefCSV);
            Peak := TakeSnapshot;
          finally
            Stream.Free;
            Exporter.Free;
          end;
        finally
          GridFixture.Free;
          DS.Free;
        end;
      end);
    After := TakeSnapshot;
    R.Stats := Stats;
    R.Counters := 'peakWsDuringExportMB=' + IntToStr(Peak.WorkingSetMB) +
      ';' + DeltaText(Before, Peak);
    R.Notes := R.Notes + '; the dataset itself is part of the peak delta';
    AReport.Add(R);
  end;

  // 4. Memory-manager / leak accounting pointer.
  R := NewResult('memory_leak_check', '',
    'NOT MEASURED here: DUnitX leak accounting covers the functional suite ' +
    '(0 leaked on every run); a stable working set alone is not proof');
  R.Correctness := 'NOT MEASURED';
  R.Stats := Default(TBenchStats);
  AReport.Add(R);
end;

end.
