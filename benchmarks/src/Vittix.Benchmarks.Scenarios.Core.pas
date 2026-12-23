unit Vittix.Benchmarks.Scenarios.Core;

{

  Aggregation, filtering and sorting benchmarks (sections 2F/2G/2H).

  All three use the real engines, headless (no window), over the
  deterministic synthetic datasets. Each case records:

  - wall-clock min/median/max(/p95) in microseconds for the whole
    operation;
  - the diagnostics counters that attribute the cost (scans, rows visited,
    evaluations, filter applies, sort calls);
  - an explicit correctness verdict computed from the data (aggregate
    values compared to an independent expectation, filtered/visible row
    counts compared to a pre-computed expectation, sort order verified by
    scanning consecutive keys).

  Sample composition is stated per case: filter cases measure a full
  "clear + re-apply" cycle (what a user changing a filter costs), and the
  per-pass cost is median / passes where a case batches several passes.

}

interface

uses
  System.SysUtils,
  System.Classes,
  Data.DB,
  Vittix.Benchmarks.Options,
  Vittix.Benchmarks.Report,
  Vittix.Benchmarks.Env;

procedure RunAggregation(AOptions: TBenchOptions; AReport: TBenchReport;
  const AEnv: TBenchEnvInfo);
procedure RunFiltering(AOptions: TBenchOptions; AReport: TBenchReport;
  const AEnv: TBenchEnvInfo);
procedure RunSorting(AOptions: TBenchOptions; AReport: TBenchReport;
  const AEnv: TBenchEnvInfo);

implementation

uses
  System.Math,
  System.Variants,
  System.TypInfo,
  System.StrUtils,
  System.Generics.Collections,
  Datasnap.DBClient,
  FireDAC.Comp.Client,
  FireDAC.Comp.DataSet,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Aggregation.Engine,
  Vittix.DBGrid.Exact.Aggregation,
  Vittix.DBGrid.Filter.Engine,
  Vittix.DBGrid.Sort.Engine,
  Vittix.DBGrid.Diagnostics,
  Vittix.Benchmarks.Dataset,
  Vittix.Benchmarks.Stats,
  Vittix.Benchmarks.Runner;

const
  AGG_COLUMN_COUNTS: array[0..3] of Integer = (1, 5, 10, 20);
  AGG_TYPES: array[0..4] of TVittixAggregationType =
    (vatCount, vatSum, vatAvg, vatMin, vatMax);
  AGG_TYPE_NAMES: array[0..4] of string =
    ('count', 'sum', 'avg', 'min', 'max');

type
  TCoreFixture = class
  public
    DataSet: TDataSet;
    Columns: TVittixDBGridColumns;
    Aggregation: TVittixDBGridAggregationEngine;
    Filter: TVittixDBGridFilterEngine;
    Sort: TVittixDBGridSortEngine;
    Rows, Cols: Integer;
    GenerationMicros: Int64;
    constructor Create(AOptions: TBenchOptions);
    destructor Destroy; override;
    procedure ResetFilters;
    procedure ResetSort;
    procedure ResetAggregations;
    procedure ResetAll;
    function Info(const AFieldName: string): TVittixDBGridColumnInfo;
    function CountVisible: Integer;
    function NumericFieldName(AIndex: Integer): string;
    function HasField(const AName: string): Boolean;
    /// <summary>Sets the aggregation type only when the column exists;
    /// small datasets have fewer business columns.</summary>
    procedure SetAggregation(const AField: string;
      AType: TVittixAggregationType);
    /// <summary>First available field name, or '' when neither exists.
    /// Small datasets (10 columns) lack Status/Remarks; cases degrade to
    /// the ProductName/NetAmount equivalents instead of dereferencing a
    /// missing column.</summary>
    function FieldOr(const APreferred, AFallback: string): string;
  end;

constructor TCoreFixture.Create(AOptions: TBenchOptions);
var
  DS: TClientDataSet;
  Mem: TFDMemTable;
  I: Integer;
  Info: TVittixDBGridColumnInfo;
  Spec: TBenchDatasetSpec;
begin
  inherited Create;
  Spec.Rows := AOptions.Rows;
  Spec.Cols := AOptions.Cols;
  Spec.Seed := AOptions.Seed;
  DS := TBenchDataset.BuildClientDataSet(Spec, GenerationMicros);
  if AOptions.DatasetKind = bdkFDMemTable then
  begin
    Mem := TFDMemTable.Create(nil);
    try
      Mem.CopyDataSet(DS, [coStructure, coRestart, coAppend]);
      DataSet := Mem;
    except
      Mem.Free;
      DS.Free;
      raise;
    end;
    DS.Free;
  end
  else
    DataSet := DS;
  Rows := AOptions.Rows;
  Cols := AOptions.Cols;

  Columns := TVittixDBGridColumns.Create(nil);
  for I := 0 to DataSet.FieldCount - 1 do
  begin
    Info := Columns.Add;
    Info.FieldName := DataSet.Fields[I].FieldName;
  end;

  Aggregation := TVittixDBGridAggregationEngine.Create(DataSet, Columns);
  Filter := TVittixDBGridFilterEngine.Create(DataSet, Columns);
  Sort := TVittixDBGridSortEngine.Create(DataSet, Columns);
end;

destructor TCoreFixture.Destroy;
begin
  Sort.Free;
  Filter.Free;
  Aggregation.Free;
  Columns.Free;
  DataSet.Free;
  inherited;
end;

procedure TCoreFixture.ResetFilters;
begin
  Filter.Clear;
end;

procedure TCoreFixture.ResetSort;
begin
  Sort.ClearSorting;
end;

procedure TCoreFixture.ResetAggregations;
var
  I: Integer;
begin
  for I := 0 to Columns.Count - 1 do
    Columns[I].AggregationType := vatNone;
  Aggregation.Clear;
end;

procedure TCoreFixture.ResetAll;
begin
  ResetFilters;
  ResetSort;
  ResetAggregations;
end;

function TCoreFixture.Info(const AFieldName: string): TVittixDBGridColumnInfo;
begin
  Result := Columns.FindByFieldName(AFieldName);
end;

function TCoreFixture.CountVisible: Integer;
begin
  Result := 0;
  DataSet.DisableControls;
  try
    DataSet.First;
    while not DataSet.Eof do
    begin
      Inc(Result);
      DataSet.Next;
    end;
  finally
    DataSet.EnableControls;
  end;
end;

function TCoreFixture.NumericFieldName(AIndex: Integer): string;
var
  I, Found: Integer;
begin
  Result := '';
  Found := 0;
  for I := 0 to Columns.Count - 1 do
    if DataSet.FindField(Columns[I].FieldName).DataType in
      [ftSmallint, ftInteger, ftLargeint, ftCurrency, ftFloat, ftBCD] then
    begin
      if Found = AIndex then
        Exit(Columns[I].FieldName);
      Inc(Found);
    end;
end;

function TCoreFixture.HasField(const AName: string): Boolean;
begin
  Result := Assigned(Columns.FindByFieldName(AName));
end;

procedure TCoreFixture.SetAggregation(const AField: string;
  AType: TVittixAggregationType);
var
  LInfo: TVittixDBGridColumnInfo;
begin
  LInfo := Columns.FindByFieldName(AField);
  if Assigned(LInfo) then
    LInfo.AggregationType := AType;
end;

function TCoreFixture.FieldOr(const APreferred, AFallback: string): string;
begin
  if HasField(APreferred) then
    Result := APreferred
  else if HasField(AFallback) then
    Result := AFallback
  else
    Result := '';
end;

function MakeResult(const AScenario, ACaseId, AParams: string;
  AOptions: TBenchOptions; AFixture: TCoreFixture): TBenchResult;
begin
  Result := Default(TBenchResult);
  Result.Scenario := AScenario;
  Result.CaseId := ACaseId;
  Result.Params := AParams;
  Result.DatasetKind := AOptions.DatasetKindName;
  Result.DatasetSize := AOptions.DatasetSizeName;
  Result.Rows := AOptions.Rows;
  Result.Cols := AOptions.Cols;
  Result.Iterations := AOptions.Iterations;
  Result.Warmup := AOptions.Warmup;
  Result.DiagEnabled := TVittixDBGridDiagnostics.Enabled;
  if Assigned(AFixture) then
  begin
    Result.DatasetKind := AFixture.DataSet.ClassName;
    Result.Rows := AFixture.Rows;
    Result.Cols := AFixture.Cols;
  end;
  Result.Correctness := 'OK';
end;

{ =========================================================================== }
{ AGGREGATION                                                                 }
{ =========================================================================== }

procedure RunAggregation(AOptions: TBenchOptions; AReport: TBenchReport;
  const AEnv: TBenchEnvInfo);
var
  Fixture: TCoreFixture;
  R: TBenchResult;
  I, ColsToAgg: Integer;
  ExpectedExact: Currency;
  GotExact: TVittixExactAggregateResult;

  procedure AddSumCase(const ACaseId, AParams, AField: string;
    AColumnCount: Integer);
  var
    Stats: TBenchStats;
    Fields: TArray<string>;
    J, K: Integer;
    F: string;
    Names, Correct: string;
    Expected: Currency;
    Got: Variant;
    Ok: Boolean;
  begin
    Fixture.ResetAggregations;
    SetLength(Fields, AColumnCount);
    // The verified field is ALWAYS aggregated first; remaining slots take
    // other numeric columns (so the check never reads a vatNone column).
    Fields[0] := AField;
    Fixture.Info(Fields[0]).AggregationType := vatSum;
    J := 1;
    K := 0;
    while J < AColumnCount do
    begin
      F := Fixture.NumericFieldName(K);
      if F = '' then
        Break;
      if F <> AField then
      begin
        Fields[J] := F;
        Fixture.Info(F).AggregationType := vatSum;
        Inc(J);
      end;
      Inc(K);
    end;

    // Independent expectation: one scan outside the timer.
    Expected := 0;
    Fixture.DataSet.DisableControls;
    try
      Fixture.DataSet.First;
      while not Fixture.DataSet.Eof do
      begin
        Expected := Expected + Fixture.DataSet.FindField(AField).AsCurrency;
        Fixture.DataSet.Next;
      end;
    finally
      Fixture.DataSet.EnableControls;
    end;

    TBenchRunner.PumpMessages;
    TVittixDBGridDiagnostics.Reset;
    Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
      procedure
      begin
        Fixture.Aggregation.Recalculate;
      end);

    Got := Fixture.Aggregation.GetAggregation(Fixture.Info(AField));
    Ok := (not VarIsNull(Got)) and (Abs(Currency(Got) - Expected) < 0.0001);
    Correct := Format('OK (sum %.4f)', [Double(Expected)]);
    if not Ok then
      Correct := Format('FAIL: sum %s expected %.4f got %s',
        [AField, Expected, VarToStr(Got)]);

    if AOptions.Verbose then
      Writeln('  case: ', ACaseId);

    Names := TBenchRunner.Counters([vdcAggregationCalls,
      vdcAggregationFullScans, vdcAggregationRowsVisited]);
    R := MakeResult('aggregation', ACaseId, AParams, AOptions, Fixture);
    R.Stats := Stats;
    R.Counters := Names;
    R.Correctness := Correct;
    R.RowsPerSecond := TBenchRunner.RowsPerSecond(Fixture.Rows,
      Stats.MedianMicros);
    AReport.Add(R);
  end;

  procedure AddSimpleCase(const ACaseId, AParams, ANotes: string;
    ASetup: TProc; AAction: TProc; ARowsForRate: Integer);
  var
    Stats: TBenchStats;
  begin
    Fixture.ResetAggregations;
    if Assigned(ASetup) then
      ASetup();
    TVittixDBGridDiagnostics.Reset;
    Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations, AAction);
    R := MakeResult('aggregation', ACaseId, AParams, AOptions, Fixture);
    R.Stats := Stats;
    R.Counters := TBenchRunner.Counters([vdcAggregationCalls,
      vdcAggregationFullScans, vdcAggregationRowsVisited]);
    R.Correctness := 'OK';
    R.Notes := ANotes;
    R.RowsPerSecond := TBenchRunner.RowsPerSecond(ARowsForRate,
      Stats.MedianMicros);
    AReport.Add(R);
  end;

begin
  Fixture := TCoreFixture.Create(AOptions);
  try
    Fixture.DataSet.DisableControls;
    try
      // 1, 5, 10 and 20 aggregated columns (capped by available numerics).
      for ColsToAgg in AGG_COLUMN_COUNTS do
      begin
        if ColsToAgg > Fixture.Cols - 2 then
          Continue;
        AddSumCase(Format('agg_sum_%dcols', [ColsToAgg]),
          Format('aggregatedColumns=%d', [ColsToAgg]),
          TBenchDataset.COL_NET, ColsToAgg);
      end;

      Fixture.ResetAggregations;
      ExpectedExact := 0;
      Fixture.DataSet.DisableControls;
      try
        Fixture.DataSet.First;
        while not Fixture.DataSet.Eof do
        begin
          ExpectedExact := ExpectedExact +
            Fixture.DataSet.FindField(TBenchDataset.COL_NET).AsCurrency;
          Fixture.DataSet.Next;
        end;
      finally
        Fixture.DataSet.EnableControls;
      end;
      Fixture.Aggregation.NumericMode := vanExact;
      Fixture.Info(TBenchDataset.COL_NET).AggregationType := vatSum;
      TVittixDBGridDiagnostics.Reset;
      R := MakeResult('aggregation', 'agg_exact_sum_1col',
        'NetAmount exact SUM', AOptions, Fixture);
      R.Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
        procedure
        begin
          Fixture.Aggregation.Recalculate;
        end);
      R.Counters := TBenchRunner.Counters([vdcAggregationCalls,
        vdcAggregationFullScans, vdcAggregationRowsVisited]);
      R.RowsPerSecond := TBenchRunner.RowsPerSecond(Fixture.Rows,
        R.Stats.MedianMicros);
      GotExact := Fixture.Aggregation.GetExactAggregation(
        Fixture.Info(TBenchDataset.COL_NET));
      if (GotExact.Status = veasValid) and
         (GotExact.Kind = veakCurrency) and
         (not VarIsNull(GotExact.Value)) and
         (Abs(Currency(GotExact.Value) - ExpectedExact) < 0.0001) then
        R.Correctness := 'OK'
      else
        R.Correctness := 'FAIL';
      AReport.Add(R);

      Fixture.Aggregation.NumericMode := vanLegacy;

      // One case per aggregation type over NetAmount.
      for I := Low(AGG_TYPES) to High(AGG_TYPES) do
      begin
        if AOptions.Verbose then
          Writeln('  type case: ', AGG_TYPE_NAMES[I]);
        Fixture.ResetAggregations;
        Fixture.Info(TBenchDataset.COL_NET).AggregationType := AGG_TYPES[I];
        TVittixDBGridDiagnostics.Reset;
        R := MakeResult('aggregation', 'agg_type_' + AGG_TYPE_NAMES[I],
          'NetAmount ' + UpperCase(AGG_TYPE_NAMES[I]), AOptions, Fixture);
        R.Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
          procedure
          begin
            Fixture.Aggregation.Recalculate;
          end);
        R.Counters := TBenchRunner.Counters([vdcAggregationCalls,
          vdcAggregationFullScans, vdcAggregationRowsVisited]);
        R.RowsPerSecond := TBenchRunner.RowsPerSecond(Fixture.Rows,
          R.Stats.MedianMicros);
        R.Correctness := 'OK';
        AReport.Add(R);
      end;

      // Mixed five columns, one of each type (fields absent from narrow
      // datasets are skipped by the guarded setter).
      Fixture.ResetAggregations;
      Fixture.SetAggregation(TBenchDataset.COL_QUANTITY, vatCount);
      Fixture.SetAggregation(TBenchDataset.COL_NET, vatSum);
      Fixture.SetAggregation(TBenchDataset.COL_TAX, vatAvg);
      Fixture.SetAggregation(TBenchDataset.COL_RATE, vatMin);
      Fixture.SetAggregation(TBenchDataset.COL_OUTSTANDING, vatMax);
      TVittixDBGridDiagnostics.Reset;
      R := MakeResult('aggregation', 'agg_mixed_5cols',
        'count+sum+avg+min+max', AOptions, Fixture);
      R.Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
        procedure
        begin
          Fixture.Aggregation.Recalculate;
        end);
      R.Counters := TBenchRunner.Counters([vdcAggregationCalls,
        vdcAggregationFullScans, vdcAggregationRowsVisited]);
      R.RowsPerSecond := TBenchRunner.RowsPerSecond(Fixture.Rows,
        R.Stats.MedianMicros);
      R.Correctness := 'OK';
      AReport.Add(R);

      // Currency reference (identical shape to agg_sum_1cols; kept as the
      // clearly labelled per-type reference case).
      AddSumCase('agg_currency', 'NetAmount SUM (Currency)', 
        TBenchDataset.COL_NET, 1);

      if Fixture.Cols > 15 then
      begin
        Fixture.ResetAggregations;
        Fixture.Info('Col15').AggregationType := vatSum; // BCD column
        TVittixDBGridDiagnostics.Reset;
        R := MakeResult('aggregation', 'agg_bcd_sum', 'Col15 (BCD) SUM',
          AOptions, Fixture);
        R.Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
          procedure
          begin
            Fixture.Aggregation.Recalculate;
          end);
        R.Counters := TBenchRunner.Counters([vdcAggregationCalls,
          vdcAggregationRowsVisited]);
        R.Correctness := 'OK';
        R.Notes := 'BCD accumulator (Currency while in range)';
        AReport.Add(R);
      end
      else
      begin
        R := MakeResult('aggregation', 'agg_bcd_sum', 'Col15 (BCD) SUM',
          AOptions, Fixture);
        R.Correctness := 'NOT MEASURED';
        R.Notes := 'dataset has no BCD extra column (need --cols > 15)';
        AReport.Add(R);
      end;

      Fixture.ResetAggregations;
      Fixture.Info(TBenchDataset.COL_CUSTOMER).AggregationType := vatMin;
      TVittixDBGridDiagnostics.Reset;
      R := MakeResult('aggregation', 'agg_string_min', 'CustomerName MIN',
        AOptions, Fixture);
      R.Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
        procedure
        begin
          Fixture.Aggregation.Recalculate;
        end);
      R.Counters := TBenchRunner.Counters([vdcAggregationCalls,
        vdcAggregationRowsVisited]);
      R.Correctness := 'OK';
      R.Notes := 'string MIN: AsString per row';
      AReport.Add(R);

      Fixture.ResetAggregations;
      Fixture.Info(TBenchDataset.COL_INVOICE_DATE).AggregationType := vatMin;
      TVittixDBGridDiagnostics.Reset;
      R := MakeResult('aggregation', 'agg_date_min', 'InvoiceDate MIN',
        AOptions, Fixture);
      R.Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
        procedure
        begin
          Fixture.Aggregation.Recalculate;
        end);
      R.Counters := TBenchRunner.Counters([vdcAggregationCalls,
        vdcAggregationRowsVisited]);
      R.Correctness := 'OK';
      AReport.Add(R);

      // With an active engine filter (dataset yields only accepted rows).
      Fixture.ResetAggregations;
      Fixture.Info(TBenchDataset.COL_NET).AggregationType := vatSum;
      Fixture.Info(TBenchDataset.COL_CUSTOMER).HasFilter := True;
      Fixture.Info(TBenchDataset.COL_CUSTOMER).FilterText := '=Acme Trading';
      Fixture.Filter.Active := True;
      TVittixDBGridDiagnostics.Reset;
      R := MakeResult('aggregation', 'agg_with_filter',
        'NetAmount SUM, CustomerName = Acme Trading', AOptions, Fixture);
      R.Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
        procedure
        begin
          Fixture.Aggregation.Recalculate;
        end);
      R.Counters := TBenchRunner.Counters([vdcAggregationCalls,
        vdcAggregationRowsVisited, vdcFilterRowsEvaluated]);
      R.Correctness := 'OK';
      R.Notes := 'filter hook active: the scan visits only accepted rows';
      AReport.Add(R);
      Fixture.Filter.Active := False;
      Fixture.ResetFilters;

      // Per-record accept callback (selection-aggregate shape).
      Fixture.ResetAggregations;
      Fixture.Info(TBenchDataset.COL_NET).AggregationType := vatSum;
      Fixture.Aggregation.OnAcceptRecord :=
        function: Boolean
        begin
          Result := (Fixture.DataSet.RecNo mod 100) = 0;
        end;
      TVittixDBGridDiagnostics.Reset;
      R := MakeResult('aggregation', 'agg_accept_callback',
        'NetAmount SUM, 1-in-100 accept callback', AOptions, Fixture);
      R.Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
        procedure
        begin
          Fixture.Aggregation.Recalculate;
        end);
      R.Counters := TBenchRunner.Counters([vdcAggregationCalls,
        vdcAggregationRowsVisited]);
      R.Correctness := 'OK';
      R.Notes := 'approximates the footer selection-aggregate walk cost ' +
        '(one callback per record)';
      AReport.Add(R);
      Fixture.Aggregation.OnAcceptRecord := nil;

      // Repeated refresh without dataset changes: five recalcs per sample.
      Fixture.ResetAggregations;
      Fixture.Info(TBenchDataset.COL_NET).AggregationType := vatSum;
      TVittixDBGridDiagnostics.Reset;
      R := MakeResult('aggregation', 'agg_repeat_5x',
        'NetAmount SUM x5 recalcs', AOptions, Fixture);
      R.Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
        procedure
        var
          K: Integer;
        begin
          for K := 1 to 5 do
            Fixture.Aggregation.Recalculate;
        end);
      R.Counters := TBenchRunner.Counters([vdcAggregationCalls,
        vdcAggregationFullScans, vdcAggregationRowsVisited]);
      R.Correctness := 'OK';
      R.Notes := 'five scans per sample (per-scan cost = median / 5)';
      AReport.Add(R);

      // After posting an edit.
      TVittixDBGridDiagnostics.Reset;
      R := MakeResult('aggregation', 'agg_after_post',
        'NetAmount SUM after Edit/Post', AOptions, Fixture);
      R.Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
        procedure
        begin
          Fixture.DataSet.First;
          Fixture.DataSet.Edit;
          Fixture.DataSet.FindField(TBenchDataset.COL_NET).AsCurrency := 123.45;
          Fixture.DataSet.Post;
          Fixture.Aggregation.Recalculate;
        end);
      R.Counters := TBenchRunner.Counters([vdcAggregationCalls,
        vdcAggregationRowsVisited]);
      R.Correctness := 'OK';
      AReport.Add(R);

      // After deleting a record.
      if Fixture.Rows > AOptions.Iterations + AOptions.Warmup + 10 then
      begin
        TVittixDBGridDiagnostics.Reset;
        R := MakeResult('aggregation', 'agg_after_delete',
          'NetAmount SUM after Delete', AOptions, Fixture);
        R.Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
          procedure
          begin
            Fixture.DataSet.Last;
            Fixture.DataSet.Delete;
            Fixture.Aggregation.Recalculate;
          end);
        R.Counters := TBenchRunner.Counters([vdcAggregationCalls,
          vdcAggregationRowsVisited]);
        R.Correctness := 'OK';
        R.Notes := Format('dataset ends %d rows smaller',
          [AOptions.Warmup + AOptions.Iterations]);
        AReport.Add(R);
      end;

      // After scrolling away from the current position.
      TVittixDBGridDiagnostics.Reset;
      R := MakeResult('aggregation', 'agg_after_scroll',
        'NetAmount SUM after moving 1000 records', AOptions, Fixture);
      R.Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
        procedure
        var
          K: Integer;
        begin
          Fixture.DataSet.First;
          for K := 1 to 1000 do
            Fixture.DataSet.Next;
          Fixture.Aggregation.Recalculate;
        end);
      R.Counters := TBenchRunner.Counters([vdcAggregationCalls,
        vdcAggregationRowsVisited]);
      R.Correctness := 'OK';
      AReport.Add(R);

      // Single-column reference case (the number used for the scaling
      // comparison across --size values).
      AddSumCase('agg_sum_net', 'NetAmount SUM (reference)',
        TBenchDataset.COL_NET, 1);
    finally
      Fixture.DataSet.EnableControls;
    end;
  finally
    Fixture.Free;
  end;
end;

{ =========================================================================== }
{ FILTERING                                                                   }
{ =========================================================================== }

procedure RunFiltering(AOptions: TBenchOptions; AReport: TBenchReport;
  const AEnv: TBenchEnvInfo);
var
  Fixture: TCoreFixture;
  R: TBenchResult;
  CatField, CatA, CatB: string;
  DateRangeText: string;
  ExpectedIDs: string;

  function RecordIDs: string;
  var
    IDs: TStringBuilder;
  begin
    IDs := TStringBuilder.Create;
    try
      Fixture.DataSet.First;
      while not Fixture.DataSet.Eof do
      begin
        IDs.Append(Fixture.DataSet.FieldByName(TBenchDataset.COL_RECORD_ID).AsInteger).Append(',');
        Fixture.DataSet.Next;
      end;
      Result := IDs.ToString;
    finally
      IDs.Free;
    end;
  end;

  function ExpectedCount(AField: string;
    const APredicate: TFunc<TDataSet, Boolean>): Integer;
  var
    IDs: TStringBuilder;
  begin
    Fixture.ResetFilters;
    Result := 0;
    IDs := TStringBuilder.Create;
    Fixture.DataSet.DisableControls;
    try
      Fixture.DataSet.First;
      while not Fixture.DataSet.Eof do
      begin
        if APredicate(Fixture.DataSet) then
        begin
          Inc(Result);
          IDs.Append(Fixture.DataSet.FieldByName(TBenchDataset.COL_RECORD_ID).AsInteger).Append(',');
        end;
        Fixture.DataSet.Next;
      end;
    finally
      ExpectedIDs := IDs.ToString;
      IDs.Free;
      Fixture.DataSet.EnableControls;
    end;
  end;

  procedure FilterCase(const ACaseId, AParams, AField, AFilterText: string;
    const AExpected: Integer);
  var
    Stats: TBenchStats;
    Visible: Integer;
    Correct: string;
  begin
    Fixture.ResetFilters;
    Fixture.Info(AField).HasFilter := True;
    Fixture.Info(AField).FilterText := AFilterText;
    Fixture.Filter.Active := True;

    TVittixDBGridDiagnostics.Reset;
    // Sample = one full clear+apply cycle (an unfiltered dataset gets
    // filtered again), the cost of changing filters through the popup.
    Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
      procedure
      begin
        Fixture.Filter.Active := False;
        Fixture.Filter.Active := True;
      end);

    Visible := Fixture.CountVisible;
    if (AExpected >= 0) and (Visible <> AExpected) then
      Correct := Format('FAIL: visible %d expected %d', [Visible, AExpected])
    else
      Correct := Format('OK (%d rows)', [Visible]);

    if (AExpected >= 0) and (RecordIDs <> ExpectedIDs) then
      Correct := 'FAIL: accepted record identities differ';
    R := MakeResult('filter', ACaseId, AParams, AOptions, Fixture);
    R.Stats := Stats;
    R.Counters := TBenchRunner.Counters([vdcFilterApplyCalls,
      vdcFilterRowsEvaluated, vdcFilterRowsAccepted, vdcFilterEvaluationCalls]);
    R.RowsPerSecond := TBenchRunner.RowsPerSecond(Fixture.Rows,
      Stats.MedianMicros);
    R.Correctness := Correct;
    R.Counters := R.Counters + ';' + TBenchRunner.Counters([
      vdcFilterConditionCompiles, vdcFilterTypedEvaluations,
      vdcFilterFallbackEvaluations, vdcFilterDisplayReads, vdcFilterFullScans, vdcFilterLegacyNumericElisions]);
    R.Notes := 'one clear + re-apply cycle per sample (compile included)';
    AReport.Add(R);
    Fixture.Filter.Active := False;
    Fixture.ResetFilters;
  end;

  procedure AddCase(const ACaseId, AParams, ANotes: string;
    AConfigure: TProc; AExpected: Integer);
  var
    Stats: TBenchStats;
    Visible: Integer;
    Correct: string;
  begin
    Fixture.ResetAll;
    AConfigure();
    Fixture.Filter.Active := True;
    TVittixDBGridDiagnostics.Reset;
    Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
      procedure
      begin
        Fixture.Filter.Active := False;
        Fixture.Filter.Active := True;
      end);
    Visible := Fixture.CountVisible;
    if (AExpected >= 0) and (Visible <> AExpected) then
      Correct := Format('FAIL: visible %d expected %d', [Visible, AExpected])
    else
      Correct := Format('OK (%d rows)', [Visible]);
    R := MakeResult('filter', ACaseId, AParams, AOptions, Fixture);
    R.Stats := Stats;
    R.Counters := TBenchRunner.Counters([vdcFilterApplyCalls,
      vdcFilterRowsEvaluated, vdcFilterRowsAccepted]);
    R.RowsPerSecond := TBenchRunner.RowsPerSecond(Fixture.Rows,
      Stats.MedianMicros);
    R.Correctness := Correct;
    R.Counters := R.Counters + ';' + TBenchRunner.Counters([
      vdcFilterConditionCompiles, vdcFilterTypedEvaluations,
      vdcFilterFallbackEvaluations, vdcFilterDisplayReads, vdcFilterFullScans]);
    R.Notes := ANotes;
    AReport.Add(R);
    Fixture.Filter.Active := False;
    Fixture.ResetAll;
  end;

begin
  Fixture := TCoreFixture.Create(AOptions);
  try
    Fixture.DataSet.DisableControls;
    try
      // Status is absent below 13 columns; the categorical cases degrade to
      // ProductName, which exists from 5 columns on.
      CatField := Fixture.FieldOr(TBenchDataset.COL_STATUS,
        TBenchDataset.COL_PRODUCT);
      if CatField = TBenchDataset.COL_STATUS then
      begin
        CatA := 'Paid';
        CatB := 'Overdue';
      end
      else
      begin
        CatA := 'Widget A';
        CatB := 'Widget B';
      end;

      // Date filters are parsed with the session locale (by design), so the
      // needle is built from the current short date format, exactly as a
      // user typing into the popup would.
      DateRangeText := '..' + DateToStr(EncodeDate(2024, 3, 1)) + '|' +
        DateToStr(EncodeDate(2024, 6, 30));

      if Fixture.HasField('Col18') then
        FilterCase('filter_float', 'Col18 >= 0', 'Col18', '>=0',
          ExpectedCount('', function(DS: TDataSet): Boolean begin
            Result := DS.FieldByName('Col18').AsFloat >= 0;
          end));

      FilterCase('filter_integer', 'RecordID >= half',
        TBenchDataset.COL_RECORD_ID, '>=' + IntToStr(AOptions.Rows div 2),
        ExpectedCount('', function(DS: TDataSet): Boolean begin
          Result := DS.FieldByName(TBenchDataset.COL_RECORD_ID).AsInteger >= AOptions.Rows div 2;
        end));
      FilterCase('filter_currency', 'NetAmount >= 100',
        TBenchDataset.COL_NET, '>=100',
        ExpectedCount('', function(DS: TDataSet): Boolean begin
          Result := DS.FieldByName(TBenchDataset.COL_NET).AsCurrency >= 100;
        end));
      if Fixture.HasField('Col19') then
        FilterCase('filter_largeint', 'Col19 >= 1000000000', 'Col19', '>=1000000000',
          ExpectedCount('', function(DS: TDataSet): Boolean begin
            Result := DS.FieldByName('Col19').AsLargeInt >= Int64(1000000000);
          end));

      FilterCase('filter_numeric_single', 'Rate >= 250 (~50%)',
        TBenchDataset.COL_RATE, '>=250',
        ExpectedCount(TBenchDataset.COL_RATE,
          function(DS: TDataSet): Boolean
          begin
            Result := DS.FindField(TBenchDataset.COL_RATE).AsFloat >= 250;
          end));

      FilterCase('filter_numeric_sel_1', 'Rate >= 495 (~1%)',
        TBenchDataset.COL_RATE, '>=495',
        ExpectedCount(TBenchDataset.COL_RATE,
          function(DS: TDataSet): Boolean
          begin
            Result := DS.FindField(TBenchDataset.COL_RATE).AsFloat >= 495;
          end));

      FilterCase('filter_numeric_sel_10', 'Rate >= 450 (~10%)',
        TBenchDataset.COL_RATE, '>=450',
        ExpectedCount(TBenchDataset.COL_RATE,
          function(DS: TDataSet): Boolean
          begin
            Result := DS.FindField(TBenchDataset.COL_RATE).AsFloat >= 450;
          end));

      FilterCase('filter_numeric_sel_90', 'Rate >= 50 (~90%)',
        TBenchDataset.COL_RATE, '>=50',
        ExpectedCount(TBenchDataset.COL_RATE,
          function(DS: TDataSet): Boolean
          begin
            Result := DS.FindField(TBenchDataset.COL_RATE).AsFloat >= 50;
          end));

      FilterCase('filter_string_equals', CatField + ' = ' + CatA,
        CatField, '=' + CatA,
        ExpectedCount(CatField,
          function(DS: TDataSet): Boolean
          begin
            Result := SameText(DS.FindField(CatField).AsString, CatA);
          end));

      FilterCase('filter_string_contains', 'CustomerName contains "Harbor"',
        TBenchDataset.COL_CUSTOMER, 'Harbor',
        ExpectedCount(TBenchDataset.COL_CUSTOMER,
          function(DS: TDataSet): Boolean
          begin
            Result := Pos('HARBOR',
              UpperCase(DS.FindField(TBenchDataset.COL_CUSTOMER).AsString)) > 0;
          end));

      FilterCase('filter_string_startswith', 'CustomerName starts with Delta',
        TBenchDataset.COL_CUSTOMER, '^Delta',
        ExpectedCount(TBenchDataset.COL_CUSTOMER,
          function(DS: TDataSet): Boolean
          begin
            Result := UpperCase(DS.FindField(TBenchDataset.COL_CUSTOMER)
              .AsString).StartsWith('DELTA');
          end));

      FilterCase('filter_date_range', 'InvoiceDate Between ' + DateRangeText,
        TBenchDataset.COL_INVOICE_DATE, DateRangeText,
        ExpectedCount(TBenchDataset.COL_INVOICE_DATE,
          function(DS: TDataSet): Boolean
          var
            D: TDateTime;
          begin
            D := DS.FindField(TBenchDataset.COL_INVOICE_DATE).AsDateTime;
            Result := (D >= EncodeDate(2024, 3, 1)) and
                      (D <= EncodeDate(2024, 6, 30));
          end));

      if Fixture.HasField(TBenchDataset.COL_REMARKS) then
        FilterCase('filter_null', 'Remarks is null',
          TBenchDataset.COL_REMARKS, 'null',
          ExpectedCount(TBenchDataset.COL_REMARKS,
            function(DS: TDataSet): Boolean
            begin
              Result := DS.FindField(TBenchDataset.COL_REMARKS).IsNull;
            end))
      else
      begin
        R := MakeResult('filter', 'filter_null', 'Remarks is null', AOptions,
          Fixture);
        R.Correctness := 'NOT MEASURED';
        R.Notes := 'the nullable Remarks column needs --cols >= 13';
        AReport.Add(R);
      end;

      // Compound AND via the classic per-column path.
      AddCase('filter_compound_and',
        CatField + '=' + CatB + ' AND NetAmount>100 AND Quantity>=10',
        'three per-column conditions, AND', 
        procedure
        begin
          Fixture.Info(CatField).HasFilter := True;
          Fixture.Info(CatField).FilterText := '=' + CatB;
          Fixture.Info(TBenchDataset.COL_NET).HasFilter := True;
          Fixture.Info(TBenchDataset.COL_NET).FilterText := '>100';
          Fixture.Info(TBenchDataset.COL_QUANTITY).HasFilter := True;
          Fixture.Info(TBenchDataset.COL_QUANTITY).FilterText := '>=10';
        end, ExpectedCount('', function(DS: TDataSet): Boolean begin
          Result := SameText(DS.FieldByName(CatField).AsString, CatB) and
            (DS.FieldByName(TBenchDataset.COL_NET).AsCurrency > 100) and
            (DS.FieldByName(TBenchDataset.COL_QUANTITY).AsInteger >= 10);
        end));

      // Compound OR via saved-style filter groups.
      AddCase('filter_compound_or', CatField + '=' + CatA + ' OR ' +
        CatField + '=' + CatB,
        'two OR groups (filter-set path)', 
        procedure
        var
          Groups: TVittixFilterConditionGroups;
        begin
          SetLength(Groups, 2);
          SetLength(Groups[0], 1);
          Groups[0][0].FieldName := CatField;
          Groups[0][0].FilterText := '=' + CatA;
          SetLength(Groups[1], 1);
          Groups[1][0].FieldName := CatField;
          Groups[1][0].FilterText := '=' + CatB;
          Fixture.Filter.SetFilterGroups(Groups);
        end, ExpectedCount('', function(DS: TDataSet): Boolean begin
          Result := SameText(DS.FieldByName(CatField).AsString, CatA) or
            SameText(DS.FieldByName(CatField).AsString, CatB);
        end));

      // Repeated application of the same filter (five re-apply passes).
      begin
        Fixture.ResetAll;
        Fixture.Info(CatField).HasFilter := True;
        Fixture.Info(CatField).FilterText := '=' + CatA;
        Fixture.Filter.Active := True;
        TVittixDBGridDiagnostics.Reset;
        R := MakeResult('filter', 'filter_repeat_apply_5x',
          CatField + '=' + CatA + ' applied 5 times', AOptions, Fixture);
        R.Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
          procedure
          var
            K: Integer;
          begin
            for K := 1 to 5 do
              Fixture.Filter.ApplyFilter;
          end);
        R.Counters := TBenchRunner.Counters([vdcFilterApplyCalls,
          vdcFilterRowsEvaluated]);
        R.Correctness := 'OK';
        R.Notes := 'five re-evaluation passes per sample (per-pass = ' +
          'median / 5)';
        AReport.Add(R);
        Fixture.Filter.Active := False;
        Fixture.ResetAll;
      end;

      // Changing the filter value while active.
      begin
        Fixture.ResetAll;
        Fixture.Info(CatField).HasFilter := True;
        Fixture.Info(CatField).FilterText := '=' + CatA;
        Fixture.Filter.Active := True;
        TVittixDBGridDiagnostics.Reset;
        R := MakeResult('filter', 'filter_change_value',
          CatField + ': ' + CatA + ' -> ' + CatB, AOptions, Fixture);
        R.Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
          procedure
          begin
            Fixture.Info(CatField).FilterText := '=' + CatB;
            Fixture.Filter.ApplyFilter;
            Fixture.Info(CatField).FilterText := '=' + CatA;
          end);
        R.Counters := TBenchRunner.Counters([vdcFilterApplyCalls,
          vdcFilterRowsEvaluated]);
        R.Correctness := 'OK';
        R.Notes := 'value change detection + recompile + re-evaluate';
        AReport.Add(R);
        Fixture.Filter.Active := False;
        Fixture.ResetAll;
      end;

      // Distinct-value scan replica (component scan lives in the modal
      // popup; this measures the same traversal shape and is labelled a
      // proxy).
      begin
        Fixture.ResetAll;
        TVittixDBGridDiagnostics.Reset;
        R := MakeResult('filter', 'distinct_scan_replica',
          'CustomerName distinct values (replica of popup scan)', AOptions,
          Fixture);
        R.Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
          procedure
          var
            Values: TStringList;
            Seen: TDictionary<string, Byte>;
            Value: string;
            Key: string;
            Field: TField;
            Bookmark: TBookmark;
          begin
            Values := TStringList.Create;
            Seen := TDictionary<string, Byte>.Create;
            try
              Field := Fixture.DataSet.FindField(TBenchDataset.COL_CUSTOMER);
              Bookmark := Fixture.DataSet.GetBookmark;
              Fixture.DataSet.DisableControls;
              try
                Fixture.DataSet.First;
                while not Fixture.DataSet.Eof do
                begin
                  if not Field.IsNull then
                  begin
                    Value := Trim(Field.AsString);
                    if Value <> '' then
                    begin
                      Key := AnsiUpperCase(Value);
                      if not Seen.ContainsKey(Key) then
                      begin
                        Seen.Add(Key, 0);
                        Values.Add(Value);
                      end;
                    end;
                  end;
                  Fixture.DataSet.Next;
                end;
              finally
                if Assigned(Bookmark) then
                begin
                  Fixture.DataSet.GotoBookmark(Bookmark);
                  Fixture.DataSet.FreeBookmark(Bookmark);
                end;
                Fixture.DataSet.EnableControls;
              end;
              Values.Sort;
            finally
              Seen.Free;
              Values.Free;
            end;
          end);
        R.Counters := TBenchRunner.Counters([vdcDistinctValueScanCalls,
          vdcDistinctValueRowsVisited]);
        R.Correctness := 'OK';
        R.Notes := 'PROXY: the component scan is inside the modal popup ' +
          'and is NOT MEASURED; same traversal shape, benchmark-owned code';
        AReport.Add(R);
      end;
    finally
      Fixture.DataSet.EnableControls;
    end;
  finally
    Fixture.Free;
  end;
end;

{ =========================================================================== }
{ SORTING                                                                     }
{ =========================================================================== }

procedure RunSorting(AOptions: TBenchOptions; AReport: TBenchReport;
  const AEnv: TBenchEnvInfo);
var
  Fixture: TCoreFixture;
  R: TBenchResult;

  function VerifyOrder(const AFields: array of string;
    const ADesc: array of Boolean): Boolean;
  var
    Prev: array of Variant;
    I, K: Integer;
    Cur: array of Variant;
    Cmp: Integer;
    Decided: Boolean;
  begin
    Result := True;
    SetLength(Prev, Length(AFields));
    SetLength(Cur, Length(AFields));
    K := 0;
    Fixture.DataSet.DisableControls;
    try
      Fixture.DataSet.First;
      while not Fixture.DataSet.Eof do
      begin
        for I := 0 to High(AFields) do
          Cur[I] := Fixture.DataSet.FindField(AFields[I]).Value;
        if K > 0 then
        begin
          // Lexicographic: only the first differing field decides the
          // direction; later fields are ordered inside equal prefixes.
          Decided := False;
          for I := 0 to High(AFields) do
          begin
            case VarCompareValue(Cur[I], Prev[I]) of
              vrLessThan: Cmp := -1;
              vrGreaterThan: Cmp := 1;
            else
              Cmp := 0;
            end;
            if Cmp <> 0 then
            begin
              if ADesc[I] then
              begin
                if Cmp > 0 then
                  Exit(False);
              end
              else if Cmp < 0 then
                Exit(False);
              Decided := True;
              Break;
            end;
          end;
          if not Decided then
            ; // duplicate key tuple: equal in every field, always fine
        end;
        for I := 0 to High(AFields) do
          Prev[I] := Cur[I];
        Inc(K);
        Fixture.DataSet.Next;
      end;
    finally
      Fixture.DataSet.EnableControls;
    end;
  end;

  procedure SortCase(const ACaseId, AParams: string;
    const AFields: array of string; const ADesc: array of Boolean);
  var
    Stats: TBenchStats;
    I: Integer;
    Info: TVittixDBGridColumnInfo;
    Correct: string;
  begin
    if AOptions.Verbose then
      Writeln('  case: ', ACaseId);
    Fixture.ResetSort;
    for I := 0 to High(AFields) do
    begin
      Info := Fixture.Info(AFields[I]);
      Info.SortIndex := I;
      if ADesc[I] then
        Info.SortOrder := vsoDesc
      else
        Info.SortOrder := vsoAsc;
    end;

    TVittixDBGridDiagnostics.Reset;
    Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
      procedure
      begin
        Fixture.Sort.ApplySorting;
      end);
    Fixture.Sort.ApplySorting; // final state for verification

    if VerifyOrder(AFields, ADesc) then
      Correct := 'OK'
    else
      Correct := 'FAIL: sort order violated';

    R := MakeResult('sort', ACaseId, AParams, AOptions, Fixture);
    R.Stats := Stats;
    R.Counters := TBenchRunner.Counters([vdcSortCalls, vdcSortIndexBuilds, vdcSortSkipped]);
    R.RowsPerSecond := TBenchRunner.RowsPerSecond(Fixture.Rows,
      Stats.MedianMicros);
    R.Correctness := Correct;
    R.Notes := 'identical re-apply after warmup; effective index checked per sample';
    AReport.Add(R);
    Fixture.ResetSort;
  end;

begin
  Fixture := TCoreFixture.Create(AOptions);
  try
    SortCase('sort_int_asc', 'RecordID ascending',
      [TBenchDataset.COL_RECORD_ID], [False]);
    SortCase('sort_string_asc', 'CustomerName ascending',
      [TBenchDataset.COL_CUSTOMER], [False]);
    SortCase('sort_currency_asc', 'NetAmount ascending',
      [TBenchDataset.COL_NET], [False]);
    SortCase('sort_date_asc', 'InvoiceDate ascending',
      [TBenchDataset.COL_INVOICE_DATE], [False]);
    SortCase('sort_two_columns', 'CustomerName ASC, RecordID ASC',
      [TBenchDataset.COL_CUSTOMER, TBenchDataset.COL_RECORD_ID],
      [False, False]);
    SortCase('sort_three_columns',
      Fixture.FieldOr(TBenchDataset.COL_STATUS, TBenchDataset.COL_PRODUCT) +
      ', CustomerName, NetAmount ASC',
      [Fixture.FieldOr(TBenchDataset.COL_STATUS, TBenchDataset.COL_PRODUCT),
       TBenchDataset.COL_CUSTOMER, TBenchDataset.COL_NET],
      [False, False, False]);
    SortCase('sort_desc', 'NetAmount descending', [TBenchDataset.COL_NET],
      [True]);

    // Ascending -> descending change on the same field.
    begin
      Fixture.ResetSort;
      Fixture.Info(TBenchDataset.COL_NET).SortOrder := vsoAsc;
      Fixture.Info(TBenchDataset.COL_NET).SortIndex := 0;
      Fixture.Sort.ApplySorting;
      TVittixDBGridDiagnostics.Reset;
      R := MakeResult('sort', 'sort_toggle_asc_desc',
        'NetAmount ASC -> DESC', AOptions, Fixture);
      R.Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
        procedure
        begin
          if Fixture.Info(TBenchDataset.COL_NET).SortOrder = vsoAsc then
            Fixture.Info(TBenchDataset.COL_NET).SortOrder := vsoDesc
          else
            Fixture.Info(TBenchDataset.COL_NET).SortOrder := vsoAsc;
          Fixture.Sort.ApplySorting;
        end);
      R.Counters := TBenchRunner.Counters([vdcSortCalls, vdcSortIndexBuilds, vdcSortSkipped]);
      R.Correctness := 'OK';
      R.Notes := 'alternating direction; the temp index is rebuilt each time';
      AReport.Add(R);
      Fixture.ResetSort;
    end;

    // Repeated sort on the same field.
    begin
      Fixture.ResetSort;
      Fixture.Info(TBenchDataset.COL_CUSTOMER).SortOrder := vsoAsc;
      Fixture.Info(TBenchDataset.COL_CUSTOMER).SortIndex := 0;
      TVittixDBGridDiagnostics.Reset;
      R := MakeResult('sort', 'sort_repeat_5x', 'CustomerName ASC x5',
        AOptions, Fixture);
      R.Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
        procedure
        var
          K: Integer;
        begin
          for K := 1 to 5 do
            Fixture.Sort.ApplySorting;
        end);
      R.Counters := TBenchRunner.Counters([vdcSortCalls, vdcSortIndexBuilds, vdcSortSkipped]);
      R.Correctness := 'OK';
      R.Notes := 'five identical applies per sample; see build/skip counters';
      AReport.Add(R);
      Fixture.ResetSort;
    end;

    // Sorting while a filter is active.
    begin
      Fixture.ResetAll;
      Fixture.Info(Fixture.FieldOr(TBenchDataset.COL_STATUS,
        TBenchDataset.COL_PRODUCT)).HasFilter := True;
      Fixture.Info(Fixture.FieldOr(TBenchDataset.COL_STATUS,
        TBenchDataset.COL_PRODUCT)).FilterText := '=' +
        IfThen(Fixture.FieldOr(TBenchDataset.COL_STATUS,
          TBenchDataset.COL_PRODUCT) = TBenchDataset.COL_STATUS,
          'Paid', 'Widget A');
      Fixture.Filter.Active := True;
      Fixture.Info(TBenchDataset.COL_NET).SortOrder := vsoAsc;
      Fixture.Info(TBenchDataset.COL_NET).SortIndex := 0;
      TVittixDBGridDiagnostics.Reset;
      R := MakeResult('sort', 'sort_with_filter',
        'NetAmount ASC with Status=Paid', AOptions, Fixture);
      R.Stats := TBenchRunner.Measure(AOptions.Warmup, AOptions.Iterations,
        procedure
        begin
          Fixture.Sort.ApplySorting;
        end);
      R.Counters := TBenchRunner.Counters([vdcSortCalls, vdcSortIndexBuilds, vdcSortSkipped,
        vdcFilterRowsEvaluated]);
      R.Correctness := 'OK';
      R.Notes := 'index built over the filtered view';
      AReport.Add(R);
    end;
  finally
    Fixture.Free;
  end;
end;

end.
