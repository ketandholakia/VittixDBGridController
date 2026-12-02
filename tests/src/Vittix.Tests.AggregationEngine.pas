unit Vittix.Tests.AggregationEngine;

interface

uses
  System.SysUtils,
  Data.DB,
  Datasnap.DBClient,
  DUnitX.TestFramework,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Aggregation.Engine,
  Vittix.DBGrid.Exact.Aggregation;

type
  [TestFixture]
  TVittixAggregationEngineTests = class
  private
    FDataSet: TClientDataSet;
    FColumns: TVittixDBGridColumns;
    FEngine: TVittixDBGridAggregationEngine;
    FAcceptRaisePending: Boolean;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure NullValuesAreExcludedFromSum;
    [Test]
    procedure RecalculateRestoresBookmarkPosition;
    [Test]
    procedure StringMinAndMaxUseExpectedOrdering;
    [Test]
    procedure OnAcceptRecordRestrictsAggregation;
    [Test]
    procedure EmptyDatasetDoesNotRaise;
    [Test]
    procedure ActiveAggregationSummaryReportsFieldModes;
    [Test]
    procedure FullScanCountTracksOnlyDatasetScans;
    [Test]
    procedure ExceptionInAcceptCallbackKeepsEngineAndDatasetUsable;
    [Test]
    procedure RecalculatePreservesExternalDisableCount;

    // Phase 1.1: financial precision guarantees of the accumulators.
    [Test]
    procedure CurrencyFourDecimalSumStaysExact;
    [Test]
    procedure NegativeCurrencyValuesMinMaxAndSum;
    [Test]
    procedure LargeIntSumStaysExactBeyondDoublePrecision;
    [Test]
    procedure BCDSumOverflowRejectsApproximateFallback;
    [Test]
    procedure AvgOfCurrencyRoundsToFourDecimals;
    [Test]
    procedure EmptyDatasetAggregatesAreNull;
    [TestCase('PositiveSum', '1,0')]
    [TestCase('NegativeSum', '-1,0')]
    [TestCase('PositiveAverage', '1,1')]
    [TestCase('NegativeAverage', '-1,1')]
    procedure LegacyIntegralOverflowRejectsAndRecovers(Sign, Average: Integer);
    [Test]
    procedure LegacyIntegralExtremaDoNotAccumulate;
    [TestCase('PositiveSum', '1,0')]
    [TestCase('NegativeSum', '-1,0')]
    [TestCase('PositiveAverage', '1,1')]
    [TestCase('NegativeAverage', '-1,1')]
    procedure LegacyCurrencyOverflowRejectsAndRecovers(Sign, Average: Integer);
    [TestCase('Legacy integer sum', 'False,False,2')]
    [TestCase('Exact integer sum', 'True,False,2')]
    [TestCase('Legacy integer min', 'False,False,4')]
    [TestCase('Exact integer max', 'True,False,5')]
    [TestCase('Legacy decimal sum', 'False,True,2')]
    [TestCase('Legacy decimal min', 'False,True,4')]
    [TestCase('Exact decimal min', 'True,True,4')]
    [TestCase('Exact decimal max', 'True,True,5')]
    procedure NativeNumericDisplayPreservesDigits(Exact, Decimal: Boolean; Operation: Integer);

    // Phase 3: numeric coverage, BCD precision, date Min/Max, accumulator
    // write-back and the filtered-dataset fast path.
    [Test]
    procedure ExtraNumericTypesUseExpectedAccumulator;
    [Test]
    procedure BCDSumIsExactForRepeatedTenths;
    [Test]
    procedure DateMinMaxReturnDateTimeAndHonorDisplayFormat;
    [Test]
    procedure LocalAccumulatorsMatchPerRowResults;
    [Test]
    procedure FilterHookActiveSkipsAcceptCallback;
    [Test]
    procedure WithoutFilterHookTheAcceptCallbackStillRuns;
    [Test]
    procedure ExactIntegerSumStaysExactBeyondDoublePrecision;
    [Test]
    procedure ExactAvgIntegerUsesHalfEvenScaleEight;
    [Test]
    procedure ExactBcdPromotionAndModeSwitch;
    [Test]
    procedure ExactInt64MinMaxRemainAvailableAfterSumOverflow;
    [Test]
    procedure ExactAvgHalfEvenScaleZeroCases;
    [Test]
    procedure ExactInvalidTbcdFlagsAreRejected;
    [Test]
    procedure ExactAvgRequiredBoundaryCases;
    [Test]
    procedure ExactHighScaleAndUnsupportedStatusCases;
  end;

implementation
uses
  System.Variants,
  System.Math,
  Data.FmtBcd,
  Vittix.Tests.TestData;

procedure TVittixAggregationEngineTests.NativeNumericDisplayPreservesDigits(
  Exact, Decimal: Boolean; Operation: Integer);
var
  Def: TFieldDef;
  Info: TVittixDBGridColumnInfo;
  Saved: TFormatSettings;
  Expected: string;
begin
  Saved := FormatSettings;
  try
    FormatSettings := TFormatSettings.Invariant;
    FDataSet.Close;
    FDataSet.FieldDefs.Clear;
    Def := FDataSet.FieldDefs.AddFieldDef;
    Def.Name := 'N';
    if Decimal then
    begin
      Def.DataType := ftFMTBcd; Def.Precision := 28; Def.Size := 8;
    end
    else Def.DataType := ftLargeint;
    FDataSet.CreateDataSet;
    FDataSet.Append;
    if Decimal then
      FDataSet.FieldByName('N').AsBCD := StrToBcd('549755813888.0003', TFormatSettings.Invariant)
    else FDataSet.FieldByName('N').AsLargeInt := Int64(9007199254740993);
    FDataSet.Post;
    if Decimal then
    begin
      TNumericField(FDataSet.FieldByName('N')).DisplayFormat := '0.0000';
      Expected := '549755813888.0003';
    end
    else if Operation = Ord(vatSum) then Expected := '9,007,199,254,740,993'
    else
    begin
      TNumericField(FDataSet.FieldByName('N')).DisplayFormat := '0';
      Expected := '9007199254740993';
    end;
    FColumns.Clear;
    Info := FColumns.Add; Info.FieldName := 'N';
    Info.AggregationType := TVittixAggregationType(Operation);
    if Exact then FEngine.NumericMode := vanExact;
    FEngine.Recalculate;
    Assert.AreEqual(Expected, FEngine.GetAggregationDisplayText(Info));
  finally FormatSettings := Saved; end;
end;

procedure TVittixAggregationEngineTests.LegacyIntegralOverflowRejectsAndRecovers(
  Sign, Average: Integer);
var
  Info: TVittixDBGridColumnInfo;
begin
  FDataSet.Close;
  FDataSet.FieldDefs.Clear;
  FDataSet.FieldDefs.Add('N', ftLargeint);
  FDataSet.CreateDataSet;
  if Sign > 0 then FDataSet.AppendRecord([High(Int64)])
  else FDataSet.AppendRecord([Low(Int64)]);
  FDataSet.AppendRecord([Sign]);
  FColumns.Clear;
  Info := FColumns.Add;
  Info.FieldName := 'N';
  if Average = 0 then Info.AggregationType := vatSum
  else Info.AggregationType := vatAvg;
  Assert.WillRaise(procedure begin FEngine.Recalculate end, EIntOverflow);
  Assert.IsTrue(VarIsNull(FEngine.GetAggregation(Info)));
  Assert.IsTrue(VarIsNull(Info.Aggregation.GetValue(Info.AggregationType)));
  Assert.IsFalse(FDataSet.ControlsDisabled);
  FDataSet.EmptyDataSet;
  FDataSet.AppendRecord([7]);
  FDataSet.AppendRecord([3]);
  FEngine.Recalculate;
  if Average = 0 then Assert.AreEqual<Int64>(10, FEngine.GetAggregation(Info))
  else Assert.AreEqual(5.0, Double(FEngine.GetAggregation(Info)), 0.0);
end;

procedure TVittixAggregationEngineTests.LegacyIntegralExtremaDoNotAccumulate;
var
  Info: TVittixDBGridColumnInfo;
begin
  FDataSet.Close;
  FDataSet.FieldDefs.Clear;
  FDataSet.FieldDefs.Add('N', ftLargeint);
  FDataSet.CreateDataSet;
  FDataSet.AppendRecord([High(Int64)]);
  FDataSet.AppendRecord([High(Int64)]);
  FDataSet.AppendRecord([Low(Int64)]);
  FColumns.Clear;
  Info := FColumns.Add;
  Info.FieldName := 'N';
  Info.AggregationType := vatMin;
  FEngine.Recalculate;
  Assert.AreEqual<Int64>(Low(Int64), FEngine.GetAggregation(Info));
  Info.AggregationType := vatMax;
  FEngine.Recalculate;
  Assert.AreEqual<Int64>(High(Int64), FEngine.GetAggregation(Info));
end;

procedure TVittixAggregationEngineTests.LegacyCurrencyOverflowRejectsAndRecovers(
  Sign, Average: Integer);
var
  Info: TVittixDBGridColumnInfo;
  Input: Currency;
begin
  FDataSet.Close;
  FDataSet.FieldDefs.Clear;
  FDataSet.FieldDefs.Add('N', ftCurrency);
  FDataSet.CreateDataSet;
  Input := Sign * Currency(500000000000000);
  FDataSet.AppendRecord([Input]);
  FDataSet.AppendRecord([Input]);
  FColumns.Clear;
  Info := FColumns.Add;
  Info.FieldName := 'N';
  if Average = 0 then Info.AggregationType := vatSum
  else Info.AggregationType := vatAvg;
  Assert.WillRaise(procedure begin FEngine.Recalculate end, EIntOverflow);
  Assert.IsTrue(VarIsNull(FEngine.GetAggregation(Info)));
  Assert.IsFalse(FDataSet.ControlsDisabled);
  FDataSet.EmptyDataSet;
  FDataSet.AppendRecord([Currency(2)]);
  FEngine.Recalculate;
  Assert.AreEqual(2.0, Double(FEngine.GetAggregation(Info)), 0.0);
end;

procedure TVittixAggregationEngineTests.Setup;
begin
  FDataSet := CreateSampleDataSet;
  FColumns := CreateMatchingColumns(FDataSet);
  FEngine := TVittixDBGridAggregationEngine.Create(FDataSet, FColumns);
end;

procedure TVittixAggregationEngineTests.TearDown;
begin
  FEngine.Free;
  FColumns.Free;
  FDataSet.Free;
end;

procedure TVittixAggregationEngineTests.NullValuesAreExcludedFromSum;
var
  Info: TVittixDBGridColumnInfo;
begin
  Info := FColumns.FindByFieldName('Amount');
  Info.AggregationType := vatSum;

  FEngine.Recalculate;

  Assert.AreEqual(1, Info.Aggregation.NullCount);
  Assert.AreEqual(4, Info.Aggregation.Count);
  Assert.AreEqual(750.75, Double(FEngine.GetAggregation(Info)), 0.0001);
end;

procedure TVittixAggregationEngineTests.RecalculateRestoresBookmarkPosition;
begin
  FColumns.FindByFieldName('Amount').AggregationType := vatSum;

  FDataSet.Locate('ID', 3, []);
  FEngine.Recalculate;

  Assert.AreEqual(3, FDataSet.FieldByName('ID').AsInteger);
end;

procedure TVittixAggregationEngineTests.FullScanCountTracksOnlyDatasetScans;
begin
  Assert.AreEqual<Int64>(0, FEngine.FullScanCount);
  FEngine.Recalculate; // No active aggregation: no record traversal.
  Assert.AreEqual<Int64>(0, FEngine.FullScanCount);

  FColumns.FindByFieldName('Amount').AggregationType := vatSum;
  FDataSet.Edit;
  FEngine.Recalculate; // Navigation during an edit must remain deferred.
  Assert.AreEqual<Int64>(0, FEngine.FullScanCount);
  FDataSet.Cancel;

  FEngine.Recalculate;
  Assert.AreEqual<Int64>(1, FEngine.FullScanCount);
  FEngine.Recalculate;
  Assert.AreEqual<Int64>(2, FEngine.FullScanCount);

  FDataSet.Close;
  FEngine.Recalculate;
  Assert.AreEqual<Int64>(2, FEngine.FullScanCount);
end;

procedure TVittixAggregationEngineTests.ExceptionInAcceptCallbackKeepsEngineAndDatasetUsable;
var
  Info: TVittixDBGridColumnInfo;
begin
  // An exception during traversal (here: the per-record accept callback)
  // must leave the engine reusable, the cursor restored and the controls
  // enabled - the failed scan simply produces no values.
  Info := FColumns.FindByFieldName('Amount');
  Info.AggregationType := vatSum;

  FAcceptRaisePending := True;
  FEngine.OnAcceptRecord :=
    function: Boolean
    begin
      if FAcceptRaisePending then
      begin
        FAcceptRaisePending := False;
        raise EAbort.Create('accept failed');
      end;
      Result := True;
    end;
  try
    FDataSet.Locate('ID', 3, []);
    Assert.WillRaise(procedure begin FEngine.Recalculate; end, EAbort);
    Assert.IsFalse(FDataSet.ControlsDisabled,
      'controls must be re-enabled after the failed scan');
    Assert.AreEqual(3, FDataSet.FieldByName('ID').AsInteger,
      'the cursor must be restored after the failed scan');
    Assert.AreEqual(0, Info.Aggregation.Count,
      'a failed scan must not write partial accumulators');
  finally
    FEngine.OnAcceptRecord := nil;
  end;

  // The engine and dataset remain fully usable after the failure.
  FEngine.Recalculate;
  Assert.AreEqual(4, Info.Aggregation.Count);
end;

procedure TVittixAggregationEngineTests.RecalculatePreservesExternalDisableCount;
var
  Info: TVittixDBGridColumnInfo;
begin
  // A caller's own DisableControls level must survive the scan's balanced
  // DisableControls/EnableControls pair.
  Info := FColumns.FindByFieldName('Amount');
  Info.AggregationType := vatSum;

  FDataSet.DisableControls;
  try
    FEngine.Recalculate;
    Assert.IsTrue(FDataSet.ControlsDisabled,
      'the external disable level must be preserved during the scan');
  finally
    FDataSet.EnableControls;
  end;
  Assert.IsFalse(FDataSet.ControlsDisabled);
end;

procedure TVittixAggregationEngineTests.CurrencyFourDecimalSumStaysExact;
var
  DS: TClientDataSet;
  Columns: TVittixDBGridColumns;
  Engine: TVittixDBGridAggregationEngine;
  Info: TVittixDBGridColumnInfo;
  I: Integer;
begin
  // Currency is a scaled Int64: 10,000 additions of 0.01 must sum to exactly
  // 100.0 in the Currency accumulator (a Double accumulator drifts here).
  DS := TClientDataSet.Create(nil);
  try
    DS.FieldDefs.Add('C', ftCurrency);
    DS.CreateDataSet;
    DS.Open;
    for I := 1 to 10000 do
      DS.AppendRecord([0.01]);
    DS.First;

    Columns := CreateMatchingColumns(DS);
    Engine := TVittixDBGridAggregationEngine.Create(DS, Columns);
    try
      Info := Columns.FindByFieldName('C');
      Info.AggregationType := vatSum;
      Engine.Recalculate;

      Assert.IsTrue(Info.Aggregation.HasCurrency,
        'the Currency accumulator must be used for ftCurrency');
      Assert.IsFalse(Info.Aggregation.HasFloat,
        'no float fallback may engage for in-range Currency sums');
      Assert.AreEqual(Double(100), Double(Info.Aggregation.SumCurrency), 0,
        'SumCurrency must be exact');
      Assert.AreEqual(Double(100), Double(Engine.GetAggregation(Info)), 0,
        'SUM value must be exact');
    finally
      Engine.Free;
      Columns.Free;
    end;
  finally
    DS.Free;
  end;
end;

procedure TVittixAggregationEngineTests.NegativeCurrencyValuesMinMaxAndSum;
var
  DS: TClientDataSet;
  Columns: TVittixDBGridColumns;
  Engine: TVittixDBGridAggregationEngine;
  Info: TVittixDBGridColumnInfo;
begin
  DS := TClientDataSet.Create(nil);
  try
    DS.FieldDefs.Add('C', ftCurrency);
    DS.CreateDataSet;
    DS.Open;
    DS.AppendRecord([-5.5]);
    DS.AppendRecord([3.25]);
    DS.AppendRecord([-1.5]);
    DS.First;

    Columns := CreateMatchingColumns(DS);
    Engine := TVittixDBGridAggregationEngine.Create(DS, Columns);
    try
      Info := Columns.FindByFieldName('C');
      Info.AggregationType := vatSum;
      Engine.Recalculate;
      Assert.AreEqual(Double(-3.75), Double(Info.Aggregation.SumCurrency), 0,
        'negative sums stay exact');
      Assert.AreEqual(Double(-5.5), Double(Info.Aggregation.MinCurrency), 0,
        'MIN picks the negative minimum');

      Info.AggregationType := vatMin;
      Engine.Recalculate;
      Assert.AreEqual(Double(-5.5), Double(Engine.GetAggregation(Info)), 0);

      Info.AggregationType := vatMax;
      Engine.Recalculate;
      Assert.AreEqual(Double(3.25), Double(Info.Aggregation.MaxCurrency), 0);
      Assert.AreEqual(Double(3.25), Double(Engine.GetAggregation(Info)), 0);
    finally
      Engine.Free;
      Columns.Free;
    end;
  finally
    DS.Free;
  end;
end;

procedure TVittixAggregationEngineTests.LargeIntSumStaysExactBeyondDoublePrecision;
var
  DS: TClientDataSet;
  Columns: TVittixDBGridColumns;
  Engine: TVittixDBGridAggregationEngine;
  Info: TVittixDBGridColumnInfo;
begin
  // 2^53+1 is not representable in Double (rounds to 2^53). The Int64
  // accumulator must keep 9007199254740993 + 1 exact, which a float path
  // cannot.
  DS := TClientDataSet.Create(nil);
  try
    DS.FieldDefs.Add('N', ftLargeint);
    DS.CreateDataSet;
    DS.Open;
    DS.AppendRecord([Int64(9007199254740993)]);
    DS.AppendRecord([Int64(1)]);
    DS.First;

    Columns := CreateMatchingColumns(DS);
    Engine := TVittixDBGridAggregationEngine.Create(DS, Columns);
    try
      Info := Columns.FindByFieldName('N');
      Info.AggregationType := vatSum;
      Engine.Recalculate;

      Assert.IsTrue(Info.Aggregation.HasInt);
      Assert.IsFalse(Info.Aggregation.HasFloat,
        'no float conversion may engage for ftLargeint sums');
      Assert.AreEqual<Int64>(9007199254740994, Info.Aggregation.SumInt,
        'SumInt must be exact beyond the Double-precision limit');
      Assert.AreEqual<Int64>(9007199254740994,
        Int64(Engine.GetAggregation(Info)),
        'SUM value must be exact');
    finally
      Engine.Free;
      Columns.Free;
    end;
  finally
    DS.Free;
  end;
end;

procedure TVittixAggregationEngineTests.BCDSumOverflowRejectsApproximateFallback;
var
  DS: TClientDataSet;
  Columns: TVittixDBGridColumns;
  Engine: TVittixDBGridAggregationEngine;
  Info: TVittixDBGridColumnInfo;
begin
  // Individually representable decimals cannot silently demote the sum.
  DS := TClientDataSet.Create(nil);
  try
    DS.FieldDefs.Add('D', ftBCD, 2);
    DS.CreateDataSet;
    DS.Open;
    DS.AppendRecord([800000000000000.0]);
    DS.AppendRecord([800000000000000.0]);
    DS.First;

    Columns := CreateMatchingColumns(DS);
    Engine := TVittixDBGridAggregationEngine.Create(DS, Columns);
    try
      Info := Columns.FindByFieldName('D');
      Info.AggregationType := vatSum;
      Assert.WillRaise(procedure begin Engine.Recalculate end, EIntOverflow);
      Assert.IsTrue(VarIsNull(Engine.GetAggregation(Info)));
      Assert.IsFalse(Info.Aggregation.BCDAsFloat);
      Assert.IsFalse(DS.ControlsDisabled);
    finally
      Engine.Free;
      Columns.Free;
    end;
  finally
    DS.Free;
  end;
end;

procedure TVittixAggregationEngineTests.AvgOfCurrencyRoundsToFourDecimals;
var
  DS: TClientDataSet;
  Columns: TVittixDBGridColumns;
  Engine: TVittixDBGridAggregationEngine;
  Info: TVittixDBGridColumnInfo;
begin
  // AVG divides in the Currency domain: 0.0004 / 3 = 0.000133.. rounds to
  // the Currency scale of four decimals (0.0001). This documents the
  // deliberate 4-decimal rounding of Currency AVG.
  DS := TClientDataSet.Create(nil);
  try
    DS.FieldDefs.Add('C', ftCurrency);
    DS.CreateDataSet;
    DS.Open;
    DS.AppendRecord([0.0001]);
    DS.AppendRecord([0.0001]);
    DS.AppendRecord([0.0002]);
    DS.First;

    Columns := CreateMatchingColumns(DS);
    Engine := TVittixDBGridAggregationEngine.Create(DS, Columns);
    try
      Info := Columns.FindByFieldName('C');
      Info.AggregationType := vatAvg;
      Engine.Recalculate;

      Assert.AreEqual(Double(0.0001), Double(Engine.GetAggregation(Info)), 0,
        'Currency AVG rounds to the 4-decimal Currency scale');
    finally
      Engine.Free;
      Columns.Free;
    end;
  finally
    DS.Free;
  end;
end;

procedure TVittixAggregationEngineTests.EmptyDatasetAggregatesAreNull;
var
  DS: TClientDataSet;
  Columns: TVittixDBGridColumns;
  Engine: TVittixDBGridAggregationEngine;
  Info: TVittixDBGridColumnInfo;
begin
  // An empty dataset yields no values: COUNT is Null (not 0 - it counts
  // non-NULL values of the column), SUM is Null.
  DS := TClientDataSet.Create(nil);
  try
    DS.FieldDefs.Add('C', ftCurrency);
    DS.CreateDataSet;
    DS.Open;

    Columns := CreateMatchingColumns(DS);
    Engine := TVittixDBGridAggregationEngine.Create(DS, Columns);
    try
      Info := Columns.FindByFieldName('C');
      Info.AggregationType := vatSum;
      Engine.Recalculate;
      Assert.IsTrue(VarIsNull(Engine.GetAggregation(Info)),
        'SUM over an empty dataset is Null');

      Info.AggregationType := vatCount;
      Engine.Recalculate;
      Assert.IsTrue(VarIsNull(Engine.GetAggregation(Info)),
        'COUNT over an empty dataset is Null');
    finally
      Engine.Free;
      Columns.Free;
    end;
  finally
    DS.Free;
  end;
end;

procedure TVittixAggregationEngineTests.StringMinAndMaxUseExpectedOrdering;
var
  Info: TVittixDBGridColumnInfo;
begin
  Info := FColumns.FindByFieldName('Name');
  Info.AggregationType := vatMin;
  FEngine.Recalculate;
  Assert.AreEqual('Alpha', VarToStr(FEngine.GetAggregation(Info)));

  Info.AggregationType := vatMax;
  FEngine.Recalculate;
  Assert.AreEqual('beta', VarToStr(FEngine.GetAggregation(Info)));
end;

procedure TVittixAggregationEngineTests.OnAcceptRecordRestrictsAggregation;
var
  Info: TVittixDBGridColumnInfo;
begin
  Info := FColumns.FindByFieldName('Amount');
  Info.AggregationType := vatSum;
  FEngine.OnAcceptRecord :=
    function: Boolean
    begin
      Result := (FDataSet.FieldByName('ID').AsInteger mod 2) = 0;
    end;

  FEngine.Recalculate;

  Assert.AreEqual(250.25, Double(FEngine.GetAggregation(Info)), 0.0001);
end;

procedure TVittixAggregationEngineTests.EmptyDatasetDoesNotRaise;
var
  Info: TVittixDBGridColumnInfo;
begin
  FDataSet.EmptyDataSet;
  Info := FColumns.FindByFieldName('Amount');
  Info.AggregationType := vatSum;

  Assert.WillNotRaise(
    procedure
    begin
      FEngine.Recalculate;
    end
  );

  Assert.IsTrue(VarIsNull(FEngine.GetAggregation(Info)));
end;

procedure TVittixAggregationEngineTests.ActiveAggregationSummaryReportsFieldModes;
begin
  FColumns.FindByFieldName('Amount').AggregationType := vatSum;
  FColumns.FindByFieldName('Name').AggregationType := vatMax;

  // The summary follows column order (ID, Name, Amount, ...) — Name first
  Assert.AreEqual(
    'Name:Max,Amount:Sum',
    FEngine.GetActiveAggregationSummaryText
  );
end;

{ Phase 3 }

procedure TVittixAggregationEngineTests.ExtraNumericTypesUseExpectedAccumulator;
var
  DataSet: TClientDataSet;
  Cols: TVittixDBGridColumns;
  Engine: TVittixDBGridAggregationEngine;
begin
  DataSet := TClientDataSet.Create(nil);
  Cols := nil;
  Engine := nil;
  try
    with DataSet.FieldDefs do
    begin
      Add('S', ftShortint);
      Add('B', ftByte);
      Add('L', ftLongWord);
      Add('F', ftSingle);
      Add('E', ftExtended);
    end;
    DataSet.CreateDataSet;
    DataSet.AppendRecord([-2, 200, Int64(4000000000), 1.5, 2.5]);
    DataSet.AppendRecord([3, 55, Int64(1000000000), 2.5, 3.5]);

    Cols := CreateMatchingColumns(DataSet);
    Engine := TVittixDBGridAggregationEngine.Create(DataSet, Cols);
    Cols.FindByFieldName('S').AggregationType := vatSum;
    Cols.FindByFieldName('B').AggregationType := vatSum;
    Cols.FindByFieldName('L').AggregationType := vatSum;
    Cols.FindByFieldName('F').AggregationType := vatSum;
    Cols.FindByFieldName('E').AggregationType := vatSum;
    Engine.Recalculate;

    Assert.AreEqual<Int64>(1,
      Engine.GetAggregation(Cols.FindByFieldName('S')),
      'ftShortint takes the Int64 path');
    Assert.AreEqual<Int64>(255,
      Engine.GetAggregation(Cols.FindByFieldName('B')),
      'ftByte takes the Int64 path');
    Assert.AreEqual(Int64(5000000000),
      Int64(Engine.GetAggregation(Cols.FindByFieldName('L'))),
      'ftLongWord sums beyond 32 bits');
    Assert.AreEqual(4.0, Double(Engine.GetAggregation(Cols.FindByFieldName('F'))),
      0.0001, 'ftSingle takes the float path');
    Assert.AreEqual(6.0, Double(Engine.GetAggregation(Cols.FindByFieldName('E'))),
      0.0001, 'ftExtended takes the float path');
  finally
    Engine.Free;
    Cols.Free;
    DataSet.Free;
  end;
end;

procedure TVittixAggregationEngineTests.BCDSumIsExactForRepeatedTenths;
const
  RowCount = 1000000;
var
  DataSet: TClientDataSet;
  Cols: TVittixDBGridColumns;
  Engine: TVittixDBGridAggregationEngine;
  Info: TVittixDBGridColumnInfo;
  I: Integer;
begin
  DataSet := TClientDataSet.Create(nil);
  Cols := nil;
  Engine := nil;
  try
    // TClientDataSet's BCD storage accepts a 4/4 field for fractional
    // values; the aggregate accumulator itself is Currency-backed.
    DataSet.FieldDefs.Add('Val', ftBCD);
    DataSet.FieldDefs[0].Size := 4;
    DataSet.FieldDefs[0].Precision := 4;
    DataSet.CreateDataSet;
    DataSet.DisableControls;
    try
      for I := 1 to RowCount do
        DataSet.AppendRecord([0.1]);
    finally
      DataSet.EnableControls;
    end;

    Cols := CreateMatchingColumns(DataSet);
    Engine := TVittixDBGridAggregationEngine.Create(DataSet, Cols);
    Info := Cols.FindByFieldName('Val');
    Info.AggregationType := vatSum;
    Engine.Recalculate;

    // Double accumulation of 0.1 drifts; the Currency/BCD path is exact.
    Assert.AreEqual(100000.0, Double(Engine.GetAggregation(Info)), 0.0);
  finally
    Engine.Free;
    Cols.Free;
    DataSet.Free;
  end;
end;

procedure TVittixAggregationEngineTests.DateMinMaxReturnDateTimeAndHonorDisplayFormat;
var
  Info: TVittixDBGridColumnInfo;
  Field: TDateTimeField;
begin
  Info := FColumns.FindByFieldName('Created');
  Field := FDataSet.FieldByName('Created') as TDateTimeField;
  Field.DisplayFormat := 'yyyy-mm-dd';

  Info.AggregationType := vatMin;
  FEngine.Recalculate;
  Assert.AreEqual(EncodeDate(2025, 12, 25),
    Double(FEngine.GetAggregation(Info)), 0.0001, 'earliest Created');
  Assert.AreEqual('2025-12-25', FEngine.GetAggregationDisplayText(Info),
    'Min uses the field DisplayFormat');

  Info.AggregationType := vatMax;
  FEngine.Recalculate;
  Assert.AreEqual(EncodeDate(2026, 4, 20),
    Double(FEngine.GetAggregation(Info)), 0.0001, 'latest Created');
  Assert.AreEqual('2026-04-20', FEngine.GetAggregationDisplayText(Info),
    'Max uses the field DisplayFormat');
end;

procedure TVittixAggregationEngineTests.LocalAccumulatorsMatchPerRowResults;
var
  Amount, Score, Name, IdInfo: TVittixDBGridColumnInfo;
begin
  Amount := FColumns.FindByFieldName('Amount');
  Score := FColumns.FindByFieldName('Score');
  Name := FColumns.FindByFieldName('Name');
  IdInfo := FColumns.FindByFieldName('ID');
  Amount.AggregationType := vatSum;
  Score.AggregationType := vatAvg;
  Name.AggregationType := vatMax;
  IdInfo.AggregationType := vatCount;

  FEngine.Recalculate;
  // Known fixture totals; one scan must fill every active column.
  Assert.AreEqual(750.75, Double(FEngine.GetAggregation(Amount)), 0.0001,
    'Amount SUM');
  Assert.AreEqual(1, Amount.Aggregation.NullCount,
    'Amount NULL count preserved');
  Assert.AreEqual(4, Amount.Aggregation.Count, 'Amount non-null count');
  Assert.AreEqual(5.21, Double(FEngine.GetAggregation(Score)), 0.0001,
    'Score AVG');
  Assert.AreEqual('beta', VarToStr(FEngine.GetAggregation(Name)), 'Name MAX');
  Assert.AreEqual(5, Integer(FEngine.GetAggregation(IdInfo)), 'ID COUNT');

  // A second scan must reproduce the exact same values (the local
  // accumulators reset rather than double-accumulate).
  FEngine.Recalculate;
  Assert.AreEqual(750.75, Double(FEngine.GetAggregation(Amount)), 0.0001);
  Assert.AreEqual(5.21, Double(FEngine.GetAggregation(Score)), 0.0001);
  Assert.AreEqual('beta', VarToStr(FEngine.GetAggregation(Name)));
  Assert.AreEqual(5, Integer(FEngine.GetAggregation(IdInfo)));
end;

procedure TVittixAggregationEngineTests.FilterHookActiveSkipsAcceptCallback;
var
  DataSet: TClientDataSet;
  Cols: TVittixDBGridColumns;
  Engine: TVittixDBGridAggregationEngine;
  Info: TVittixDBGridColumnInfo;
  CallCount: Integer;
begin
  DataSet := TClientDataSet.Create(nil);
  Cols := nil;
  Engine := nil;
  try
    DataSet.FieldDefs.Add('ID', ftInteger);
    DataSet.CreateDataSet;
    DataSet.AppendRecord([1]);
    DataSet.AppendRecord([2]);
    DataSet.AppendRecord([3]);
    DataSet.AppendRecord([4]);
    DataSet.AppendRecord([5]);
    DataSet.Filter := 'ID >= 3';
    DataSet.Filtered := True;

    Cols := CreateMatchingColumns(DataSet);
    Engine := TVittixDBGridAggregationEngine.Create(DataSet, Cols);
    Info := Cols.FindByFieldName('ID');
    Info.AggregationType := vatCount;

    CallCount := 0;
    Engine.OnAcceptRecord :=
      function: Boolean
      begin
        Inc(CallCount);
        Result := False; // would exclude everything if it ran
      end;
    Engine.FilterHookActive :=
      function: Boolean
      begin
        Result := True;
      end;

    Engine.Recalculate;
    Assert.AreEqual(0, CallCount,
      'the redundant per-record callback is skipped');
    Assert.AreEqual(3, Integer(Engine.GetAggregation(Info)),
      'the dataset Filter already restricts the scan');
  finally
    Engine.Free;
    Cols.Free;
    DataSet.Free;
  end;
end;

procedure TVittixAggregationEngineTests.WithoutFilterHookTheAcceptCallbackStillRuns;
var
  DataSet: TClientDataSet;
  Cols: TVittixDBGridColumns;
  Engine: TVittixDBGridAggregationEngine;
  Info: TVittixDBGridColumnInfo;
  CallCount: Integer;
begin
  DataSet := TClientDataSet.Create(nil);
  Cols := nil;
  Engine := nil;
  try
    DataSet.FieldDefs.Add('ID', ftInteger);
    DataSet.CreateDataSet;
    DataSet.AppendRecord([1]);
    DataSet.AppendRecord([2]);
    DataSet.AppendRecord([3]);
    DataSet.Filter := 'ID >= 2';
    DataSet.Filtered := True;

    Cols := CreateMatchingColumns(DataSet);
    Engine := TVittixDBGridAggregationEngine.Create(DataSet, Cols);
    Info := Cols.FindByFieldName('ID');
    Info.AggregationType := vatCount;

    CallCount := 0;
    Engine.OnAcceptRecord :=
      function: Boolean
      begin
        Inc(CallCount);
        Result := True;
      end;
    // No FilterHookActive: the callback must still run per record.

    Engine.Recalculate;
    Assert.AreEqual(2, CallCount,
      'without the engine hook the callback still decides each record');
    Assert.AreEqual(2, Integer(Engine.GetAggregation(Info)));
  finally
    Engine.Free;
    Cols.Free;
    DataSet.Free;
  end;
end;

procedure TVittixAggregationEngineTests.ExactIntegerSumStaysExactBeyondDoublePrecision;
var
  DS: TClientDataSet;
  Cols: TVittixDBGridColumns;
  Engine: TVittixDBGridAggregationEngine;
  Info: TVittixDBGridColumnInfo;
  Result: TVittixExactAggregateResult;
begin
  DS := TClientDataSet.Create(nil);
  Cols := nil;
  Engine := nil;
  try
    DS.FieldDefs.Add('V', ftLargeint);
    DS.CreateDataSet;
    DS.Append;
    DS.FieldByName('V').AsLargeInt := Int64(9007199254740993);
    DS.Post;
    DS.Append;
    DS.FieldByName('V').AsLargeInt := 2;
    DS.Post;

    Cols := CreateMatchingColumns(DS);
    Engine := TVittixDBGridAggregationEngine.Create(DS, Cols);
    Engine.NumericMode := vanExact;
    Info := Cols.FindByFieldName('V');
    Info.AggregationType := vatSum;
    Engine.Recalculate;

    Result := Engine.GetExactAggregation(Info);
    Assert.AreEqual(Ord(veasValid), Ord(Result.Status));
    Assert.AreEqual(Ord(veakInt64), Ord(Result.Kind));
    Assert.AreEqual<Int64>(9007199254740995, Int64(Result.Value));
  finally
    Engine.Free;
    Cols.Free;
    DS.Free;
  end;
end;

procedure TVittixAggregationEngineTests.ExactAvgIntegerUsesHalfEvenScaleEight;
var
  DS: TClientDataSet;
  Cols: TVittixDBGridColumns;
  Engine: TVittixDBGridAggregationEngine;
  Info: TVittixDBGridColumnInfo;
  Result: TVittixExactAggregateResult;
begin
  DS := TClientDataSet.Create(nil);
  Cols := nil;
  Engine := nil;
  try
    DS.FieldDefs.Add('V', ftInteger);
    DS.CreateDataSet;
    DS.AppendRecord([1]);
    DS.AppendRecord([0]);
    DS.AppendRecord([0]);

    Cols := CreateMatchingColumns(DS);
    Engine := TVittixDBGridAggregationEngine.Create(DS, Cols);
    Engine.NumericMode := vanExact;
    Engine.ExactAvgOutputScale := 8;
    Info := Cols.FindByFieldName('V');
    Info.AggregationType := vatAvg;
    Engine.Recalculate;

    Result := Engine.GetExactAggregation(Info);
    Assert.AreEqual(Ord(veasValid), Ord(Result.Status));
    Assert.AreEqual(Ord(veakDecimal), Ord(Result.Kind));
    Assert.AreEqual('0.33333333',
      BcdToStr(VarToBcd(Result.Value), TFormatSettings.Invariant));
  finally
    Engine.Free;
    Cols.Free;
    DS.Free;
  end;
end;

procedure TVittixAggregationEngineTests.ExactBcdPromotionAndModeSwitch;
var
  DS: TClientDataSet;
  Cols: TVittixDBGridColumns;
  Engine: TVittixDBGridAggregationEngine;
  Info: TVittixDBGridColumnInfo;
  Result: TVittixExactAggregateResult;
begin
  DS := TClientDataSet.Create(nil);
  Cols := nil;
  Engine := nil;
  try
    DS.FieldDefs.Add('V', ftFMTBcd);
    DS.FieldDefs[0].Precision := 18;
    DS.FieldDefs[0].Size := 8;
    DS.CreateDataSet;
    DS.Append;
    TFMTBCDField(DS.FieldByName('V')).AsBCD :=
      StrToBcd('1.00000001', TFormatSettings.Invariant);
    DS.Post;
    DS.Append;
    TFMTBCDField(DS.FieldByName('V')).AsBCD :=
      StrToBcd('2.00000002', TFormatSettings.Invariant);
    DS.Post;

    Cols := CreateMatchingColumns(DS);
    Engine := TVittixDBGridAggregationEngine.Create(DS, Cols);
    Info := Cols.FindByFieldName('V');
    Info.AggregationType := vatSum;
    Engine.NumericMode := vanExact;
    Engine.Recalculate;
    Result := Engine.GetExactAggregation(Info);
    Assert.AreEqual(Ord(veasValid), Ord(Result.Status));
    Assert.AreEqual(Ord(veakDecimal), Ord(Result.Kind));

    Engine.NumericMode := vanLegacy;
    Assert.AreEqual(Ord(veasUnsupported),
      Ord(Engine.GetExactAggregation(Info).Status));
  finally
    Engine.Free;
    Cols.Free;
    DS.Free;
  end;
end;

procedure TVittixAggregationEngineTests.ExactInt64MinMaxRemainAvailableAfterSumOverflow;
var
  A: TVittixExactAccumulator;
  R: TVittixExactAggregateResult;
  B: TBcd;
begin
  A.Clear;
  A.AddInt(High(Int64));
  A.AddInt(1);
  R := A.Finish(4, -1);
  Assert.AreEqual(Ord(veasValid), Ord(R.Status));
  R := A.Finish(5, -1);
  Assert.AreEqual(Ord(veasValid), Ord(R.Status));
  B := VarToBcd(R.Value);
  Assert.IsTrue(BcdToStr(B, TFormatSettings.Invariant) <> '');

  A.Clear;
  A.AddInt(Low(Int64));
  A.AddInt(-1);
  R := A.Finish(4, -1);
  Assert.AreEqual(Ord(veasValid), Ord(R.Status));
end;

procedure TVittixAggregationEngineTests.ExactAvgHalfEvenScaleZeroCases;
var
  A: TVittixExactAccumulator;
  R: TVittixExactAggregateResult;
  B: TBcd;
begin
  A.Clear;
  A.AddInt(5);
  A.AddInt(0);
  R := A.Finish(3, 0);
  B := VarToBcd(R.Value);
  Assert.AreEqual('2', BcdToStr(B, TFormatSettings.Invariant));

  A.Clear;
  A.AddInt(7);
  A.AddInt(0);
  R := A.Finish(3, 0);
  B := VarToBcd(R.Value);
  Assert.AreEqual('4', BcdToStr(B, TFormatSettings.Invariant));

  A.Clear;
  A.AddInt(-5);
  A.AddInt(0);
  R := A.Finish(3, 0);
  B := VarToBcd(R.Value);
  Assert.AreEqual('-2', BcdToStr(B, TFormatSettings.Invariant));

  A.Clear;
  A.AddInt(-7);
  A.AddInt(0);
  R := A.Finish(3, 0);
  B := VarToBcd(R.Value);
  Assert.AreEqual('-4', BcdToStr(B, TFormatSettings.Invariant));
end;

procedure TVittixAggregationEngineTests.ExactInvalidTbcdFlagsAreRejected;
var
  B: TBcd;
  P, S: Integer;
begin
  B := StrToBcd('1.25', TFormatSettings.Invariant);
  B.SignSpecialPlaces := B.SignSpecialPlaces or $40;
  Assert.IsFalse(TryValidateExactBcd(B, P, S));

  B := StrToBcd('1.25', TFormatSettings.Invariant);
  B.Fraction[0] := $AF;
  Assert.IsFalse(TryValidateExactBcd(B, P, S));
end;

procedure TVittixAggregationEngineTests.ExactAvgRequiredBoundaryCases;
var
  A: TVittixExactAccumulator;
  R: TVittixExactAggregateResult;
  B: TBcd;
  procedure CheckAverage(ASum, ACount, AScale: Int64;
    const AExpected: string);
  begin
    A.Clear;
    A.AddInt(ASum);
    A.SetCounts(ACount, 0);
    R := A.Finish(3, Integer(AScale));
    Assert.AreEqual(Ord(veasValid), Ord(R.Status));
    B := VarToBcd(R.Value);
    Assert.AreEqual(AExpected,
      BcdToStr(B, TFormatSettings.Invariant));
  end;
begin
  CheckAverage(1, 3, 8, '0.33333333');
  CheckAverage(2, 3, 8, '0.66666667');
  CheckAverage(1, 8, 8, '0.125');
  CheckAverage(5, 2, 0, '2');
  CheckAverage(7, 2, 0, '4');
  CheckAverage(-5, 2, 0, '-2');
  CheckAverage(-7, 2, 0, '-4');
  CheckAverage(24, 10, 0, '2');
  CheckAverage(26, 10, 0, '3');
  CheckAverage(1, 3, 4, '0.3333');
  CheckAverage(1, 3, 28, '0.3333333333333333333333333333');
  CheckAverage(123456789012345678, 2, 8,
    '61728394506172839');
end;

procedure TVittixAggregationEngineTests.ExactHighScaleAndUnsupportedStatusCases;
var
  A: TVittixExactAccumulator;
  R: TVittixExactAggregateResult;
  B: TBcd;
begin
  A.Clear;
  A.AddBcd(StrToBcd('0.00001', TFormatSettings.Invariant));
  A.AddBcd(StrToBcd('0.00002', TFormatSettings.Invariant));
  R := A.Finish(2, -1);
  Assert.AreEqual(Ord(veasValid), Ord(R.Status));
  B := VarToBcd(R.Value);
  Assert.AreEqual('0.00003',
    BcdToStr(B, TFormatSettings.Invariant));

  A.Clear;
  A.AddInt(1);
  A.AddApprox(0.1);
  R := A.Finish(2, -1);
  Assert.AreEqual(Ord(veasUnsupported), Ord(R.Status));

  A.Clear;
  B := StrToBcd('1.25', TFormatSettings.Invariant);
  B.SignSpecialPlaces := B.SignSpecialPlaces or $40;
  A.AddBcd(B);
  R := A.Finish(2, -1);
  Assert.AreEqual(Ord(veasInvalid), Ord(R.Status));
  Assert.IsTrue(VarIsNull(R.Value));

  A.Clear;
  A.AddApprox(0.1);
  A.AddApprox(0.2);
  R := A.Finish(2, -1);
  Assert.AreEqual(Ord(veasValid), Ord(R.Status));
  Assert.AreEqual(Ord(veakApproximate), Ord(R.Kind));
end;

end.
