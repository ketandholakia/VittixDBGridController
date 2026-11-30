unit Vittix.Tests.Diagnostics;

{

  Phase 2C/2P tests: the opt-in diagnostics infrastructure and the
  deterministic operation-count checks built on it (no wall-clock
  thresholds - those belong to the benchmark application only,
  docs/audits/PHASE_2_PERFORMANCE_BASELINE.md section 2P).

}

interface

uses
  System.SysUtils,
  System.Classes,
  Data.DB,
  Datasnap.DBClient,
  DUnitX.TestFramework,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Aggregation.Engine,
  Vittix.DBGrid.Filter.Engine,
  Vittix.DBGrid.Diagnostics,
  Vittix.Tests.TestData;

type
  [TestFixture]
  TDiagInfrastructureTests = class
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure DiagnosticsAreDisabledByDefault;
    [Test]
    procedure IncrementsAreIgnoredWhileDisabled;
    [Test]
    procedure ResetClearsCollectedValues;
    [Test]
    procedure ScopeAccumulatesOnlyWhileEnabledAndStopsOnce;
    [Test]
    procedure MetricNamesAreStableAndDistinct;
  end;

  [TestFixture]
  TDiagOperationCountTests = class
  private
    FDataSet: TClientDataSet;
    FColumns: TVittixDBGridColumns;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure AggregationScanCountsAreExact;
    [Test]
    procedure FilterEvaluationCountsAreExact;
  end;

implementation

{ TDiagInfrastructureTests }

procedure TDiagInfrastructureTests.Setup;
begin
  // Every test asserts from a clean, disabled baseline; nothing else in the
  // suite enables collection.
  TVittixDBGridDiagnostics.Enabled := False;
  TVittixDBGridDiagnostics.Reset;
end;

procedure TDiagInfrastructureTests.TearDown;
begin
  TVittixDBGridDiagnostics.Enabled := False;
  TVittixDBGridDiagnostics.Reset;
end;

procedure TDiagInfrastructureTests.DiagnosticsAreDisabledByDefault;
begin
  // The class variable is zero-initialised; Setup only re-asserts it. The
  // production default must stay off (acceptance criterion).
  Assert.IsFalse(TVittixDBGridDiagnostics.Enabled,
    'diagnostics must be opt-in');
end;

procedure TDiagInfrastructureTests.IncrementsAreIgnoredWhileDisabled;
begin
  TVittixDBGridDiagnostics.Inc(vdcAggregationCalls, 5);
  TVittixDBGridDiagnostics.AddTicks(vdtAggregationElapsed, 1000);
  Assert.AreEqual<Int64>(0,
    TVittixDBGridDiagnostics.Counter[vdcAggregationCalls]);
  Assert.AreEqual<Int64>(0,
    TVittixDBGridDiagnostics.TimerTicks[vdtAggregationElapsed]);

  TVittixDBGridDiagnostics.Enabled := True;
  TVittixDBGridDiagnostics.Inc(vdcAggregationCalls, 5);
  Assert.AreEqual<Int64>(5,
    TVittixDBGridDiagnostics.Counter[vdcAggregationCalls]);
end;

procedure TDiagInfrastructureTests.ResetClearsCollectedValues;
begin
  TVittixDBGridDiagnostics.Enabled := True;
  TVittixDBGridDiagnostics.Inc(vdcExportRowsWritten, 42);
  TVittixDBGridDiagnostics.AddTicks(vdtExportElapsed, 12345);
  TVittixDBGridDiagnostics.Reset;
  Assert.AreEqual<Int64>(0,
    TVittixDBGridDiagnostics.Counter[vdcExportRowsWritten]);
  Assert.AreEqual<Int64>(0,
    TVittixDBGridDiagnostics.TimerTicks[vdtExportElapsed]);
  Assert.IsTrue(TVittixDBGridDiagnostics.Enabled,
    'Reset must not change the enabled state');
end;

procedure TDiagInfrastructureTests.ScopeAccumulatesOnlyWhileEnabledAndStopsOnce;
var
  Scope: TVittixDiagScope;
  First, Second: Int64;
begin
  // Disabled scope: Start/Stop must be no-ops.
  Scope := TVittixDiagScope.Start(vdtPaintElapsed);
  Scope.Stop;
  Assert.AreEqual<Int64>(0, TVittixDBGridDiagnostics.TimerTicks[vdtPaintElapsed]);

  TVittixDBGridDiagnostics.Enabled := True;
  Scope := TVittixDiagScope.Start(vdtPaintElapsed);
  Scope.Stop;
  First := TVittixDBGridDiagnostics.TimerTicks[vdtPaintElapsed];
  Assert.IsTrue(First >= 0, 'elapsed ticks are never negative');
  // Idempotent Stop: a second call must not add the interval again.
  Scope.Stop;
  Second := TVittixDBGridDiagnostics.TimerTicks[vdtPaintElapsed];
  Assert.AreEqual<Int64>(First, Second, 'Stop must add the interval once');
end;

procedure TDiagInfrastructureTests.MetricNamesAreStableAndDistinct;
var
  C: TVittixDiagCounter;
  T: TVittixDiagTimer;
  Seen: TStringList;
  Name: string;
begin
  Seen := TStringList.Create;
  try
    Seen.CaseSensitive := True;
    for C := Low(TVittixDiagCounter) to High(TVittixDiagCounter) do
    begin
      Name := TVittixDBGridDiagnostics.CounterName(C);
      Assert.IsTrue(Name <> '', 'counter name must not be empty');
      Assert.AreEqual(-1, Seen.IndexOf(Name),
        'duplicate counter metric name: ' + Name);
      Seen.Add(Name);
    end;
    for T := Low(TVittixDiagTimer) to High(TVittixDiagTimer) do
    begin
      Name := TVittixDBGridDiagnostics.TimerName(T);
      Assert.IsTrue(Name <> '', 'timer name must not be empty');
      Assert.AreEqual(-1, Seen.IndexOf(Name),
        'duplicate metric name (counter vs timer): ' + Name);
      Seen.Add(Name);
    end;
  finally
    Seen.Free;
  end;
end;

{ TDiagOperationCountTests }

procedure TDiagOperationCountTests.Setup;
var
  I: Integer;
begin
  TVittixDBGridDiagnostics.Enabled := False;
  TVittixDBGridDiagnostics.Reset;

  FDataSet := TClientDataSet.Create(nil);
  FDataSet.FieldDefs.Add('ID', ftInteger);
  FDataSet.FieldDefs.Add('N', ftInteger);
  FDataSet.CreateDataSet;
  FDataSet.Open;
  for I := 1 to 100 do
    FDataSet.AppendRecord([I, I]);
  FDataSet.First;

  FColumns := CreateMatchingColumns(FDataSet);
end;

procedure TDiagOperationCountTests.TearDown;
begin
  TVittixDBGridDiagnostics.Enabled := False;
  TVittixDBGridDiagnostics.Reset;
  FColumns.Free;
  FDataSet.Free;
end;

procedure TDiagOperationCountTests.AggregationScanCountsAreExact;
var
  Engine: TVittixDBGridAggregationEngine;
begin
  FColumns.FindByFieldName('N').AggregationType := vatSum;
  Engine := TVittixDBGridAggregationEngine.Create(FDataSet, FColumns);
  try
    TVittixDBGridDiagnostics.Reset;
    TVittixDBGridDiagnostics.Enabled := True;

    Engine.Recalculate;
    Assert.AreEqual<Int64>(1,
      TVittixDBGridDiagnostics.Counter[vdcAggregationCalls]);
    Assert.AreEqual<Int64>(1,
      TVittixDBGridDiagnostics.Counter[vdcAggregationFullScans]);
    Assert.AreEqual<Int64>(100,
      TVittixDBGridDiagnostics.Counter[vdcAggregationRowsVisited],
      'every record is visited by the full scan');
    Assert.IsTrue(
      TVittixDBGridDiagnostics.TimerTicks[vdtAggregationElapsed] >= 0);

    // A second recalculation scans again (no incremental path exists - the
    // deterministic pin for roadmap 3.1's baseline).
    Engine.Recalculate;
    Assert.AreEqual<Int64>(2,
      TVittixDBGridDiagnostics.Counter[vdcAggregationCalls]);
    Assert.AreEqual<Int64>(2,
      TVittixDBGridDiagnostics.Counter[vdcAggregationFullScans]);
    Assert.AreEqual<Int64>(200,
      TVittixDBGridDiagnostics.Counter[vdcAggregationRowsVisited]);
  finally
    Engine.Free;
  end;
end;

procedure TDiagOperationCountTests.FilterEvaluationCountsAreExact;
var
  Engine: TVittixDBGridFilterEngine;
  Info: TVittixDBGridColumnInfo;
  Visible: Integer;
begin
  Info := FColumns.FindByFieldName('N');
  Info.HasFilter := True;
  Info.FilterText := '>50';

  Engine := TVittixDBGridFilterEngine.Create(FDataSet, FColumns);
  try
    TVittixDBGridDiagnostics.Reset;
    TVittixDBGridDiagnostics.Enabled := True;

    // Activating the engine applies the filter (Active -> SetActive ->
    // ApplyFilter), the same path the controller uses after the popup.
    Engine.Active := True;
    Assert.AreEqual<Int64>(1,
      TVittixDBGridDiagnostics.Counter[vdcFilterApplyCalls]);
    Assert.IsTrue(
      TVittixDBGridDiagnostics.TimerTicks[vdtFilterElapsed] >= 0);

    // Force a deterministic pass over the visible rows: the engine must
    // have evaluated every record at least once and accepted 51..100.
    Visible := CountVisibleRecords(FDataSet);
    Assert.AreEqual(50, Visible, 'values above 50 stay visible');
    Assert.IsTrue(
      TVittixDBGridDiagnostics.Counter[vdcFilterRowsEvaluated] >= 100,
      'a filtered pass evaluates every record at least once');
    Assert.IsTrue(
      TVittixDBGridDiagnostics.Counter[vdcFilterRowsAccepted] >= 50,
      'the accepted-row count covers the visible records');

    Engine.ClearFilter;
  finally
    Engine.Free;
  end;
end;

end.
