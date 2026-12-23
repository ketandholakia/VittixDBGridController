unit Vittix.Tests.IncrementalAggregation;

interface

uses System.Classes, System.SysUtils, System.Variants, Data.DB, Data.FmtBcd, Datasnap.DBClient, FireDAC.Comp.Client, FireDAC.Comp.DataSet, FireDAC.Stan.Option, FireDAC.Stan.Intf,
  Vittix.DBGrid.Provider.FireDAC,
  Vcl.Forms, DUnitX.TestFramework, Vittix.DBGrid, Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Controller, Vittix.DBGrid.Aggregation.Engine,
  Vittix.DBGrid.Exact.Aggregation, Vittix.DBGrid.Mutations;

type
  [TestFixture]
  TVittixIncrementalAggregationTests = class
  private
    FData: TClientDataSet;
    FGrid: TVittixDBGrid;
    FForm: TForm;
    FInfo: TVittixDBGridColumnInfo;
    FSavedAfterPost: TDataSetNotifyEvent;
    FEvents: Integer;
    FReject, FAfterRaises: Boolean;
    procedure Configure(Exact: Boolean; Operation: TVittixAggregationType = vatSum);
    procedure CheckOracle;
    procedure BeforePost(Data: TDataSet);
    procedure AfterPost(Data: TDataSet);
    procedure AfterPostWrapper(Data: TDataSet);
    procedure RejectDelete(Data: TDataSet);
    procedure RaiseObserver(Sender: TObject);
    procedure ObserveMutation(Sender: TObject);
    procedure AppendValue(Value: Int64; IsNull: Boolean = False);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [TestCase('Legacy sum', 'False,2')]
    [TestCase('Exact sum', 'True,2')]
    [TestCase('Legacy count', 'False,1')]
    [TestCase('Exact count', 'True,1')]
    [TestCase('Legacy average', 'False,3')]
    [TestCase('Exact average', 'True,3')]
    procedure CommittedMutationsMatchIndependentFullScans(Exact: Boolean; Operation: Integer);
    [TestCase('Legacy', 'False')]
    [TestCase('Exact', 'True')]
    procedure EditCancelAndScrollingDoNotScanOrApplyDeltas(Exact: Boolean);
    [TestCase('Legacy', 'False')]
    [TestCase('Exact', 'True')]
    procedure BulkEditsCoalesceAndReseed(Exact: Boolean);
    [TestCase('Legacy', 'False')]
    [TestCase('Exact', 'True')]
    procedure FilterSortAndReopenInvalidate(Exact: Boolean);
    [Test] procedure ApplicationValidationAndHandlersSurvive;
    [Test] procedure FailedDeleteDoesNotCreateAMutation;
    [Test] procedure HandlerReplacementFallsBackWithoutClobberingIt;
    [Test] procedure WrapperRemainsCallableAfterGridDestruction;
    [Test] procedure TwoGridsReceiveEachCommitOnce;
    [Test] procedure UnsupportedOperationsUseTheFullScan;
    [Test] procedure OverflowDomainDeclinesIncrementalArithmetic;
    [Test] procedure NativeWideIntegerDoesNotPassThroughDouble;
    [Test] procedure SourceDestructionDetachesConsumers;
    [Test] procedure ExplicitRecalculateRemainsTheFullScanOracle;
    [Test] procedure DisablingOptimizationUsesFullScans;
    [Test] procedure ColumnChangesCannotReuseOldStatistics;
    [TestCase('Legacy sum', 'False,2')]
    [TestCase('Exact sum', 'True,2')]
    [TestCase('Legacy count', 'False,1')]
    [TestCase('Exact count', 'True,1')]
    [TestCase('Legacy average', 'False,3')]
    [TestCase('Exact average', 'True,3')]
    procedure EmptyAndAllNullTransitions(Exact: Boolean; Operation: Integer);
    [Test] procedure FailedNativePostCanCancelWithoutADelta;
    [Test] procedure CommittedDeltaSurvivesApplicationAfterPostException;
    [Test] procedure ExplicitRefreshRecoversAbortedDeleteResync;
    [Test] procedure DuplicateAfterPostCannotApplyATwice;
    [Test] procedure CountUsesNonNullStoredText;
    [Test] procedure UndoAndCancelUpdatesInvalidateTheCache;
    [Test] procedure ReplacingAcceptCallbackRevokesIncrementalAdmission;
    [Test] procedure HundredThousandRowsDoNotRescanForEachPost;
    [Test] procedure FallbackOverflowStillCallsApplicationAfterPost;
    [Test] procedure ObserverFailureStillNotifiesOtherConsumers;
    [Test] procedure CommitDuringFullScanRejectsPartialPublication;
    [Test] procedure DefaultModeDoesNotInstallMutationHooks;
  end;

  [TestFixture]
  TVittixTypedIncrementalTests = class
  private
    FData: TDataSet;
    FGrid: TVittixDBGrid;
    FForm: TForm;
    FInfo: TVittixDBGridColumnInfo;
    procedure Build(FireDAC: Boolean; FieldType: TFieldType; Exact: Boolean;
      Operation: TVittixAggregationType);
    procedure SetValue(Value: Integer; IsNull: Boolean = False);
    procedure CheckOracle;
  public
    [TearDown] procedure TearDown;
    [TestCase('CDS Currency Sum', 'False,False,7,2')]
    [TestCase('CDS Currency Avg', 'False,False,7,3')]
    [TestCase('CDS BCD Sum', 'False,False,8,2')]
    [TestCase('CDS BCD Avg', 'False,False,8,3')]
    [TestCase('CDS Exact BCD Sum', 'False,True,8,2')]
    [TestCase('CDS Exact BCD Avg', 'False,True,8,3')]
    [TestCase('CDS FMTBCD Sum', 'False,False,37,2')]
    [TestCase('CDS FMTBCD Avg', 'False,False,37,3')]
    [TestCase('CDS Exact FMTBCD Sum', 'False,True,37,2')]
    [TestCase('CDS Exact FMTBCD Avg', 'False,True,37,3')]
    [TestCase('FD Integer Sum', 'True,False,25,2')]
    [TestCase('FD Integer Avg', 'True,False,25,3')]
    [TestCase('FD Exact Integer Sum', 'True,True,25,2')]
    [TestCase('FD Exact Integer Avg', 'True,True,25,3')]
    [TestCase('FD Currency Sum', 'True,False,7,2')]
    [TestCase('FD Currency Avg', 'True,False,7,3')]
    [TestCase('FD BCD Sum', 'True,False,8,2')]
    [TestCase('FD BCD Avg', 'True,False,8,3')]
    [TestCase('FD Exact BCD Sum', 'True,True,8,2')]
    [TestCase('FD Exact BCD Avg', 'True,True,8,3')]
    [TestCase('FD FMTBCD Sum', 'True,False,37,2')]
    [TestCase('FD FMTBCD Avg', 'True,False,37,3')]
    [TestCase('FD Exact FMTBCD Sum', 'True,True,37,2')]
    [TestCase('FD Exact FMTBCD Avg', 'True,True,37,3')]
    procedure TypedCommittedSequence(FireDAC, Exact: Boolean; FieldType, Operation: Integer);
    [TestCase('CDS Legacy', 'False,False')]
    [TestCase('CDS Exact', 'False,True')]
    [TestCase('FD Legacy', 'True,False')]
    [TestCase('FD Exact', 'True,True')]
    procedure NullableCountAndBulkReseed(FireDAC, Exact: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure DecimalHeaderChangeFallsBackAndReseeds(FireDAC: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure DecimalZeroAndSingleSurvivorMatchOracle(FireDAC: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure NativeCurrencyRetainsExactUnsupportedStatus(FireDAC: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure DecimalMagnitudeCarryUsesOracleFallback(FireDAC: Boolean);
    [Test] procedure MemTableFilterRangeUndoAndReopen;
    [Test] procedure MemTableSourceCanBeDestroyedBeforeTheGrid;
    [TestCase('Filtered', 'False')]
    [TestCase('Distinct', 'True')]
    procedure MemTableIndexViewsRequireFullScans(Distinct: Boolean);
    [Test] procedure MemTableFailedNativePostDoesNotApplyADelta;
    [Test] procedure HundredThousandMemTableRowsDoNotRescanForEachPost;
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure ExactDecimalAverageScaleChangesReseed(FireDAC: Boolean);
  end;

implementation

uses Vittix.Tests.TestData;

procedure TVittixIncrementalAggregationTests.Setup;
begin
  FForm := nil;
  FGrid := nil;
  FEvents := 0;
  FReject := False;
  FAfterRaises := False;
  FSavedAfterPost := nil;
  FData := TClientDataSet.Create(nil);
  FData.FieldDefs.Add('amount', ftLargeint);
  FData.FieldDefs.Add('label', ftString, 32);
  FData.CreateDataSet;
  FData.AppendRecord([10, 'a']);
  FData.AppendRecord([-3, 'b']);
  FData.AppendRecord([Null, 'c']);
  FData.First;
end;

procedure TVittixIncrementalAggregationTests.TearDown;
begin
  FreeAndNil(FForm);
  FGrid := nil;
  FreeAndNil(FData);
end;

procedure TVittixIncrementalAggregationTests.Configure(Exact: Boolean;
  Operation: TVittixAggregationType);
begin
  FGrid := CreateHeadlessGrid(FData, FForm);
  FInfo := FGrid.ColumnInfo.FindByFieldName('amount');
  FInfo.AggregationType := Operation;
  if Exact then FGrid.Controller.AggregationNumericMode := vanExact;
  FGrid.IncrementalAggregation := True;
  FGrid.Controller.AggregationEngine.Recalculate;
  Assert.IsTrue(FGrid.Controller.AggregationEngine.CanIncrement(), 'controller policy');
  Assert.IsTrue(TVittixMutationJournal.Acquire(FData).HooksIntact, 'hooks');
  Assert.IsTrue(FGrid.Controller.AggregationEngine.HasIncrementalCache, 'initial cache: ' + FData.Fields[0].ClassType.UnitName);
end;

procedure TVittixIncrementalAggregationTests.CheckOracle;
var Data: TClientDataSet; Columns: TVittixDBGridColumns;
  Engine: TVittixDBGridAggregationEngine; Info: TVittixDBGridColumnInfo;
  Actual, Expected: TVittixExactAggregateResult; A, B: Variant;
begin
  // Separate storage and engine: oracle navigation cannot invalidate the live
  // controller, and the oracle has no incremental policy or shared statistics.
  Data := TClientDataSet.Create(nil);
  Columns := TVittixDBGridColumns.Create(nil);
  Engine := nil;
  try
    Data.Data := FData.Data;
    Info := Columns.Add;
    Info.FieldName := FInfo.FieldName;
    Info.AggregationType := FInfo.AggregationType;
    Engine := TVittixDBGridAggregationEngine.Create(Data, Columns);
    Engine.NumericMode := FGrid.Controller.AggregationEngine.NumericMode;
    Engine.ExactAvgOutputScale := FGrid.Controller.AggregationEngine.ExactAvgOutputScale;
    Engine.Recalculate;
    Assert.AreEqual<Int64>(1, Engine.FullScanCount, 'independent oracle scan');
    if Engine.NumericMode = vanExact then
    begin
      Actual := FGrid.Controller.GetExactAggregation(FInfo);
      Expected := Engine.GetExactAggregation(Info);
      Assert.AreEqual(Integer(Expected.Status), Integer(Actual.Status), 'status');
      Assert.AreEqual(Integer(Expected.Kind), Integer(Actual.Kind), 'kind');
      Assert.AreEqual(Expected.NonNullCount, Actual.NonNullCount, 'nonnull count');
      Assert.AreEqual(Expected.NullCount, Actual.NullCount, 'null count');
      Assert.AreEqual(Expected.Precision, Actual.Precision, 'precision');
      Assert.AreEqual(Expected.Scale, Actual.Scale, 'scale');
      A := Actual.Value; B := Expected.Value;
    end
    else
    begin
      A := FGrid.Controller.AggregationEngine.GetAggregation(FInfo);
      B := Engine.GetAggregation(Info);
    end;
    Assert.AreEqual(VarIsNull(B), VarIsNull(A), 'null value');
    if not VarIsNull(B) then
    begin
      Assert.AreEqual(Integer(VarType(B)), Integer(VarType(A)), 'variant type');
      Assert.AreEqual(VarToStr(B), VarToStr(A), 'value');
    end;
  finally Engine.Free; Columns.Free; Data.Free end;
end;

procedure TVittixIncrementalAggregationTests.AppendValue(Value: Int64; IsNull: Boolean);
begin
  FData.Append;
  if IsNull then FData.FieldByName('amount').Clear
  else FData.FieldByName('amount').AsLargeInt := Value;
  FData.FieldByName('label').AsString := 'new';
  FData.Post;
end;

procedure TVittixIncrementalAggregationTests.CommittedMutationsMatchIndependentFullScans(
  Exact: Boolean; Operation: Integer);
var I: Integer; Scans, Updates: Int64;
begin
  Configure(Exact, TVittixAggregationType(Operation));
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  Updates := FGrid.Controller.AggregationEngine.IncrementalUpdateCount;
  for I := 1 to 120 do
  begin
    case I mod 6 of
      0: AppendValue(I * 7);
      1: begin FData.Edit; FData.FieldByName('amount').AsLargeInt := -I; FData.Post end;
      2: begin FData.Edit; FData.FieldByName('amount').Clear; FData.Post end;
      3: AppendValue(0, True);
      4: begin FData.Delete end;
      5: begin FData.Edit; FData.FieldByName('amount').AsLargeInt := I; FData.Cancel end;
    end;
    FGrid.Controller.Refresh;
    CheckOracle;
    Assert.AreEqual(Scans, FGrid.Controller.AggregationEngine.FullScanCount,
      'committed mutation should not scan, step ' + IntToStr(I));
  end;
  Assert.AreEqual(Updates + 100, FGrid.Controller.AggregationEngine.IncrementalUpdateCount);
end;

procedure TVittixIncrementalAggregationTests.EditCancelAndScrollingDoNotScanOrApplyDeltas(Exact: Boolean);
var Scans, Updates: Int64;
begin
  Configure(Exact);
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  Updates := FGrid.Controller.AggregationEngine.IncrementalUpdateCount;
  // First/Last issue ambiguous deDataSetChange and conservatively rescan.
  FData.Last; FData.First;
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  FData.Next; FData.Prior;
  FData.Edit; FData.FieldByName('amount').AsLargeInt := 999;
  FGrid.Controller.Refresh;
  Assert.AreEqual(dsEdit, FData.State);
  FData.Cancel;
  FData.Append; FData.FieldByName('amount').AsLargeInt := 123; FData.Cancel;
  FGrid.Controller.Refresh;
  CheckOracle;
  Assert.AreEqual(Scans, FGrid.Controller.AggregationEngine.FullScanCount);
  Assert.AreEqual(Updates, FGrid.Controller.AggregationEngine.IncrementalUpdateCount);
end;

procedure TVittixIncrementalAggregationTests.BulkEditsCoalesceAndReseed(Exact: Boolean);
var Scans: Int64; I: Integer;
begin
  Configure(Exact);
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  FData.DisableControls;
  try
    for I := 1 to 100 do AppendValue(I);
    FGrid.Controller.Refresh;
    Assert.AreEqual(Scans, FGrid.Controller.AggregationEngine.FullScanCount);
  finally FData.EnableControls end;
  FGrid.Controller.Refresh;
  Assert.AreEqual(Scans + 1, FGrid.Controller.AggregationEngine.FullScanCount);
  CheckOracle;
  AppendValue(999);
  FGrid.Controller.Refresh;
  Assert.AreEqual(Scans + 1, FGrid.Controller.AggregationEngine.FullScanCount);
  CheckOracle;
end;

procedure TVittixIncrementalAggregationTests.FilterSortAndReopenInvalidate(Exact: Boolean);
var Scans: Int64;
begin
  Configure(Exact);
  FData.Filter := 'amount > 0'; FData.Filtered := True;
  Assert.IsFalse(FGrid.Controller.AggregationEngine.HasIncrementalCache);
  AppendValue(40); FGrid.Controller.Refresh;
  if Exact then Assert.AreEqual('50', VarToStr(FGrid.Controller.GetExactAggregation(FInfo).Value))
  else Assert.AreEqual('50', VarToStr(FGrid.Controller.AggregationEngine.GetAggregation(FInfo)));
  FData.Filtered := False; FData.Filter := '';
  FGrid.Controller.AggregationEngine.Recalculate;
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  FData.IndexFieldNames := 'amount';
  Assert.IsTrue(FGrid.Controller.AggregationEngine.FullScanCount > Scans);
  CheckOracle;
  FData.Close; FData.CreateDataSet;
  AppendValue(81); FGrid.Controller.Refresh;
  FInfo := FGrid.ColumnInfo.FindByFieldName('amount');
  FInfo.AggregationType := vatSum;
  FGrid.Controller.AggregationEngine.Recalculate;
  CheckOracle;
end;

procedure TVittixIncrementalAggregationTests.BeforePost(Data: TDataSet);
begin
  Inc(FEvents);
  if FReject then raise EAbort.Create('validation rejected');
  Data.FieldByName('amount').AsLargeInt := 41;
end;

procedure TVittixIncrementalAggregationTests.AfterPost(Data: TDataSet);
begin
  Inc(FEvents);
  if FAfterRaises then raise EAbort.Create('application AfterPost exception');
end;

procedure TVittixIncrementalAggregationTests.AfterPostWrapper(Data: TDataSet);
begin
  Inc(FEvents);
  if Assigned(FSavedAfterPost) then FSavedAfterPost(Data);
end;

procedure TVittixIncrementalAggregationTests.ApplicationValidationAndHandlersSurvive;
var Token: UInt64;
begin
  FData.BeforePost := BeforePost;
  FData.AfterPost := AfterPost;
  Configure(True);
  Token := TVittixMutationJournal.Acquire(FData).Token;
  FReject := True;
  FData.Edit; FData.FieldByName('amount').AsLargeInt := 500;
  Assert.WillRaise(procedure begin FData.Post; end, EAbort);
  Assert.AreEqual(Token, TVittixMutationJournal.Acquire(FData).Token);
  FData.Cancel;
  FReject := False;
  FData.Edit; FData.FieldByName('amount').AsLargeInt := 500; FData.Post;
  FGrid.Controller.Refresh;
  CheckOracle;
  Assert.AreEqual(3, FEvents, 'one rejected BeforePost, one BeforePost and one AfterPost');
  Assert.AreEqual(Token + 1, TVittixMutationJournal.Acquire(FData).Token);
end;

procedure TVittixIncrementalAggregationTests.RejectDelete(Data: TDataSet);
begin
  raise EAbort.Create('delete rejected');
end;

procedure TVittixIncrementalAggregationTests.FailedDeleteDoesNotCreateAMutation;
var Token: UInt64;
begin
  FData.BeforeDelete := RejectDelete;
  Configure(False);
  Token := TVittixMutationJournal.Acquire(FData).Token;
  Assert.WillRaise(procedure begin FData.Delete; end, EAbort);
  FGrid.Controller.Refresh;
  Assert.AreEqual(Token, TVittixMutationJournal.Acquire(FData).Token);
  CheckOracle;
end;

procedure TVittixIncrementalAggregationTests.HandlerReplacementFallsBackWithoutClobberingIt;
var Scans: Int64;
begin
  Configure(False);
  FData.AfterPost := AfterPost;
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  AppendValue(21); FGrid.Controller.Refresh;
  CheckOracle;
  Assert.IsFalse(FGrid.Controller.AggregationEngine.HasIncrementalCache);
  Assert.IsTrue(FGrid.Controller.AggregationEngine.FullScanCount > Scans);
  Assert.AreEqual(1, FEvents);
  FreeAndNil(FForm); FGrid := nil;
  AppendValue(22);
  Assert.AreEqual(2, FEvents);
end;

procedure TVittixIncrementalAggregationTests.WrapperRemainsCallableAfterGridDestruction;
begin
  Configure(False);
  FSavedAfterPost := FData.AfterPost;
  FData.AfterPost := AfterPostWrapper;
  FreeAndNil(FForm); FGrid := nil;
  AppendValue(21);
  Assert.AreEqual(1, FEvents);
end;

procedure TVittixIncrementalAggregationTests.TwoGridsReceiveEachCommitOnce;
var Form: TForm; Grid: TVittixDBGrid; Info: TVittixDBGridColumnInfo; Updates: Int64;
begin
  Configure(True);
  Grid := CreateHeadlessGrid(FData, Form);
  try
    Info := Grid.ColumnInfo.FindByFieldName('amount'); Info.AggregationType := vatSum;
    Grid.Controller.AggregationEngine.Recalculate;
    // The second filter engine chains the first filter hook: its application
    // callback makes this view uncertain, so it safely uses the full scan.
    FGrid.Controller.AggregationEngine.Recalculate;
    Updates := FGrid.Controller.AggregationEngine.IncrementalUpdateCount;
    AppendValue(15); FGrid.Controller.Refresh; Grid.Controller.Refresh;
    CheckOracle;
    Assert.AreEqual('22', VarToStr(Grid.Controller.AggregationEngine.GetAggregation(Info)));
    Assert.IsTrue(FGrid.Controller.AggregationEngine.IncrementalUpdateCount <= Updates + 1);
  finally Form.Free end;
  AppendValue(1); FGrid.Controller.Refresh;
  CheckOracle;
end;

procedure TVittixIncrementalAggregationTests.UnsupportedOperationsUseTheFullScan;
begin
  Configure(False);
  FInfo.AggregationType := vatMin;
  FGrid.Controller.AggregationEngine.Recalculate;
  Assert.IsFalse(FGrid.Controller.AggregationEngine.HasIncrementalCache);
  AppendValue(-50); FGrid.Controller.Refresh;
  CheckOracle;
end;

procedure TVittixIncrementalAggregationTests.OverflowDomainDeclinesIncrementalArithmetic;
begin
  FData.EmptyDataSet;
  FData.AppendRecord([High(Int64), 'high']);
  FData.AppendRecord([-High(Int64), 'negative']);
  FGrid := CreateHeadlessGrid(FData, FForm);
  FInfo := FGrid.ColumnInfo.FindByFieldName('amount');
  FInfo.AggregationType := vatSum;
  FGrid.Controller.AggregationNumericMode := vanExact;
  FGrid.IncrementalAggregation := True;
  FGrid.Controller.AggregationEngine.Recalculate;
  Assert.IsFalse(FGrid.Controller.AggregationEngine.HasIncrementalCache);
  CheckOracle;
end;

procedure TVittixIncrementalAggregationTests.NativeWideIntegerDoesNotPassThroughDouble;
begin
  FData.EmptyDataSet;
  FData.AppendRecord([Int64(9007199254740993), 'wide']);
  Configure(True);
  AppendValue(2); FGrid.Controller.Refresh;
  Assert.AreEqual('9007199254740995', VarToStr(FGrid.Controller.GetExactAggregation(FInfo).Value));
  CheckOracle;
end;

procedure TVittixIncrementalAggregationTests.SourceDestructionDetachesConsumers;
begin
  Configure(True);
  FreeAndNil(FData);
  FGrid.Controller.Refresh;
  Assert.IsNull(FGrid.Controller.AggregationEngine);
end;

procedure TVittixIncrementalAggregationTests.ExplicitRecalculateRemainsTheFullScanOracle;
var Scans: Int64;
begin
  Configure(True);
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  FGrid.Controller.AggregationEngine.Recalculate;
  Assert.AreEqual(Scans + 1, FGrid.Controller.AggregationEngine.FullScanCount);
  CheckOracle;
end;

procedure TVittixIncrementalAggregationTests.DisablingOptimizationUsesFullScans;
var Scans: Int64;
begin
  Configure(True);
  FGrid.IncrementalAggregation := False;
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  AppendValue(22); FGrid.Controller.Refresh;
  Assert.IsTrue(FGrid.Controller.AggregationEngine.FullScanCount > Scans);
  CheckOracle;
end;

procedure TVittixIncrementalAggregationTests.ColumnChangesCannotReuseOldStatistics;
begin
  Configure(True);
  FInfo.AggregationType := vatCount;
  AppendValue(20); FGrid.Controller.Refresh;
  CheckOracle;
end;

procedure TVittixIncrementalAggregationTests.EmptyAndAllNullTransitions(
  Exact: Boolean; Operation: Integer);
var Scans: Int64;
begin
  FData.EmptyDataSet;
  Configure(Exact, TVittixAggregationType(Operation));
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  CheckOracle;
  AppendValue(0, True); CheckOracle;
  FData.Edit; FData.FieldByName('amount').AsLargeInt := -7; FData.Post; CheckOracle;
  FData.Edit; FData.FieldByName('amount').Clear; FData.Post; CheckOracle;
  FData.Delete; CheckOracle;
  Assert.AreEqual(Scans, FGrid.Controller.AggregationEngine.FullScanCount);
end;

procedure TVittixIncrementalAggregationTests.FailedNativePostCanCancelWithoutADelta;
var Token: UInt64; Failed: Boolean; Scans: Int64;
begin
  FData.AddIndex('unique_amount', 'amount', [ixUnique]);
  FData.IndexName := 'unique_amount';
  Configure(True);
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  Token := TVittixMutationJournal.Acquire(FData).Token;
  FData.Append; FData.FieldByName('amount').AsLargeInt := 10;
  FData.FieldByName('label').AsString := 'duplicate';
  Failed := False;
  try FData.Post except on E: EDatabaseError do Failed := True end;
  Assert.IsTrue(Failed, 'native unique-index validation must fail');
  Assert.AreEqual(dsInsert, FData.State);
  Assert.AreEqual(Token, TVittixMutationJournal.Acquire(FData).Token);
  FData.Cancel;
  CheckOracle;
  Assert.AreEqual(Scans, FGrid.Controller.AggregationEngine.FullScanCount);
end;

procedure TVittixIncrementalAggregationTests.CommittedDeltaSurvivesApplicationAfterPostException;
var Updates: Int64;
begin
  FData.AfterPost := AfterPost;
  Configure(True);
  Updates := FGrid.Controller.AggregationEngine.IncrementalUpdateCount;
  FAfterRaises := True;
  Assert.WillRaise(procedure begin AppendValue(555); end, EAbort);
  Assert.AreEqual(dsBrowse, FData.State);
  Assert.AreEqual(1, FEvents);
  Assert.AreEqual(Updates + 1, FGrid.Controller.AggregationEngine.IncrementalUpdateCount);
  CheckOracle;
end;

procedure TVittixIncrementalAggregationTests.ExplicitRefreshRecoversAbortedDeleteResync;
var Token: UInt64;
begin
  Configure(True);
  Token := TVittixMutationJournal.Acquire(FData).Token;
  FData.BeforeScroll := RejectDelete;
  Assert.WillRaise(procedure begin FData.Delete; end, EAbort);
  FData.BeforeScroll := nil;
  Assert.IsTrue(TVittixMutationJournal.Acquire(FData).Pending);
  FGrid.Controller.Refresh;
  Assert.IsFalse(TVittixMutationJournal.Acquire(FData).Pending);
  Assert.AreEqual(Token, TVittixMutationJournal.Acquire(FData).Token);
  CheckOracle;
  AppendValue(333);
  CheckOracle;
end;

procedure TVittixIncrementalAggregationTests.DuplicateAfterPostCannotApplyATwice;
var Updates: Int64; Callback: TDataSetNotifyEvent;
begin
  Configure(True);
  AppendValue(222);
  Updates := FGrid.Controller.AggregationEngine.IncrementalUpdateCount;
  Callback := FData.AfterPost;
  Callback(FData);
  Assert.AreEqual(Updates, FGrid.Controller.AggregationEngine.IncrementalUpdateCount);
  CheckOracle;
end;

procedure TVittixIncrementalAggregationTests.CountUsesNonNullStoredText;
var Scans: Int64;
begin
  Configure(True);
  FInfo.AggregationType := vatNone;
  FInfo := FGrid.ColumnInfo.FindByFieldName('label');
  FInfo.AggregationType := vatCount;
  FGrid.Controller.AggregationEngine.Recalculate;
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  AppendValue(1); CheckOracle;
  FData.Edit; FData.FieldByName('label').Clear; FData.Post; CheckOracle;
  FData.Delete; CheckOracle;
  Assert.AreEqual(Scans, FGrid.Controller.AggregationEngine.FullScanCount);
end;

procedure TVittixIncrementalAggregationTests.UndoAndCancelUpdatesInvalidateTheCache;
var Scans: Int64;
begin
  FData.MergeChangeLog;
  Configure(True);
  FData.Edit; FData.FieldByName('amount').AsLargeInt := 91; FData.Post;
  CheckOracle;
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  FData.UndoLastChange(True);
  FGrid.Controller.Refresh;
  Assert.IsTrue(FGrid.Controller.AggregationEngine.FullScanCount > Scans);
  CheckOracle;
  AppendValue(111);
  FData.CancelUpdates;
  FGrid.Controller.Refresh;
  CheckOracle;
end;

procedure TVittixIncrementalAggregationTests.ReplacingAcceptCallbackRevokesIncrementalAdmission;
begin
  Configure(True);
  FGrid.Controller.AggregationEngine.OnAcceptRecord :=
    function: Boolean begin Result := FData.FieldByName('amount').AsLargeInt > 0 end;
  FData.Filtered := False;
  FGrid.Controller.AggregationEngine.Recalculate;
  Assert.IsFalse(FGrid.Controller.AggregationEngine.HasIncrementalCache);
  Assert.AreEqual('10', VarToStr(FGrid.Controller.GetExactAggregation(FInfo).Value));
end;

procedure TVittixIncrementalAggregationTests.HundredThousandRowsDoNotRescanForEachPost;
var I: Integer; Scans, Updates: Int64;
begin
  FData.EmptyDataSet;
  FData.DisableControls;
  try
    for I := 1 to 100000 do FData.AppendRecord([I, 'large']);
  finally FData.EnableControls end;
  Configure(True);
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  Updates := FGrid.Controller.AggregationEngine.IncrementalUpdateCount;
  for I := 1 to 500 do
  begin
    FData.Edit; FData.FieldByName('amount').AsLargeInt := -I; FData.Post;
  end;
  Assert.AreEqual(Scans, FGrid.Controller.AggregationEngine.FullScanCount);
  Assert.AreEqual(Updates + 500, FGrid.Controller.AggregationEngine.IncrementalUpdateCount);
  CheckOracle;
end;

procedure TVittixIncrementalAggregationTests.FallbackOverflowStillCallsApplicationAfterPost;
var Failed: Boolean;
begin
  FData.AfterPost := AfterPost;
  Configure(False);
  Failed := False;
  try AppendValue(High(Int64)) except on E: EIntOverflow do Failed := True end;
  Assert.IsTrue(Failed, 'legacy full scan must reject an overflowing SUM');
  Assert.AreEqual(1, FEvents, 'application handler must still run after committed Post');
  Assert.IsTrue(VarIsNull(FGrid.Controller.AggregationEngine.GetAggregation(FInfo)));
  FData.Edit; FData.FieldByName('amount').AsLargeInt := 1; FData.Post;
  CheckOracle;
end;

procedure TVittixIncrementalAggregationTests.RaiseObserver(Sender: TObject);
begin
  raise EAbort.Create('observer failure');
end;

procedure TVittixIncrementalAggregationTests.ObserveMutation(Sender: TObject);
begin
  Inc(FEvents);
end;

procedure TVittixIncrementalAggregationTests.ObserverFailureStillNotifiesOtherConsumers;
var First, Second: TComponent; Journal: TVittixMutationJournal;
begin
  Configure(True);
  First := TComponent.Create(nil);
  Second := TComponent.Create(nil);
  try
    Journal := TVittixMutationJournal.Acquire(FData);
    Journal.Subscribe(First, RaiseObserver);
    Journal.Subscribe(Second, ObserveMutation);
    Assert.WillRaise(procedure begin AppendValue(91); end, EAbort);
    Assert.AreEqual(1, FEvents, 'later consumer must see the committed mutation');
    CheckOracle;
  finally Second.Free; First.Free end;
end;

procedure TVittixIncrementalAggregationTests.CommitDuringFullScanRejectsPartialPublication;
var Changed: Boolean;
begin
  Configure(True);
  FData.Filtered := False;
  Changed := False;
  FGrid.Controller.AggregationEngine.OnAcceptRecord :=
    function: Boolean
    begin
      if not Changed then
      begin
        Changed := True;
        FData.Edit;
        FData.FieldByName('amount').AsLargeInt := 29;
        FData.Post;
      end;
      Result := True;
    end;
  Assert.WillRaise(procedure begin FGrid.Controller.AggregationEngine.Recalculate; end, EInvalidOp);
  Assert.AreEqual(Integer(veasInvalid), Integer(FGrid.Controller.GetExactAggregation(FInfo).Status));
  Assert.IsFalse(FGrid.Controller.AggregationEngine.HasIncrementalCache);
  FGrid.Controller.AggregationEngine.OnAcceptRecord := nil;
  FGrid.Controller.AggregationEngine.Recalculate;
  CheckOracle;
end;

procedure TVittixIncrementalAggregationTests.DefaultModeDoesNotInstallMutationHooks;
var Components, I: Integer;
begin
  FGrid := CreateHeadlessGrid(FData, FForm);
  FInfo := FGrid.ColumnInfo.FindByFieldName('amount');
  FInfo.AggregationType := vatSum;
  FGrid.Controller.AggregationEngine.Recalculate;
  Assert.IsFalse(FGrid.IncrementalAggregation);
  for I := 0 to FData.ComponentCount - 1 do
    Assert.IsFalse(FData.Components[I] is TVittixMutationJournal);
  Components := FData.ComponentCount;
  Assert.IsFalse(Assigned(FData.BeforePost));
  FGrid.IncrementalAggregation := True;
  Assert.IsTrue(FGrid.Controller.AggregationEngine.HasIncrementalCache);
  Assert.AreEqual(Components + 1, FData.ComponentCount);
  Assert.IsTrue(Assigned(FData.BeforePost));
end;

procedure TVittixTypedIncrementalTests.Build(FireDAC: Boolean;
  FieldType: TFieldType; Exact: Boolean; Operation: TVittixAggregationType);
var I: Integer; Def: TFieldDef;
begin
  FForm := nil;
  FGrid := nil;
  if FireDAC then FData := TFDMemTable.Create(nil) else FData := TClientDataSet.Create(nil);
  Def := FData.FieldDefs.AddFieldDef;
  Def.Name := 'amount'; Def.DataType := FieldType;
  if FieldType = ftBCD then begin Def.Precision := 18; Def.Size := 4 end;
  if FieldType = ftFMTBcd then begin Def.Precision := 28; Def.Size := 4 end;
  if FireDAC then TFDMemTable(FData).CreateDataSet else TClientDataSet(FData).CreateDataSet;
  for I := 1 to 3 do
  begin FData.Append; SetValue(I * 10); FData.Post end;
  FGrid := CreateHeadlessGrid(FData, FForm);
  FInfo := FGrid.ColumnInfo.FindByFieldName('amount');
  FInfo.AggregationType := Operation;
  if Exact then FGrid.Controller.AggregationNumericMode := vanExact;
  FGrid.IncrementalAggregation := True;
  FGrid.Controller.AggregationEngine.Recalculate;
end;

procedure TVittixTypedIncrementalTests.TearDown;
begin
  FreeAndNil(FForm);
  FGrid := nil;
  FreeAndNil(FData);
end;

procedure TVittixTypedIncrementalTests.SetValue(Value: Integer; IsNull: Boolean);
var C: Currency; B, N: TBcd;
begin
  if IsNull then begin FData.Fields[0].Clear; Exit end;
  case FData.Fields[0].DataType of
    ftLargeint: FData.Fields[0].AsLargeInt := Value;
    ftCurrency:
      begin
        C := Value;
        C := C + 0.0001;
        FData.Fields[0].AsCurrency := C;
      end;
    ftBCD, ftFMTBcd:
      begin
        B := StrToBcd(IntToStr(Value) + '.1234', TFormatSettings.Invariant);
        if FData.Fields[0] is TBCDField then
        begin
          NormalizeBcd(B, N, 18, 4);
          TBCDField(FData.Fields[0]).AsBcd := N;
        end
        else
        begin
          NormalizeBcd(B, N, 28, 4);
          TFMTBCDField(FData.Fields[0]).AsBcd := N;
        end;
      end;
  end;
end;

procedure TVittixTypedIncrementalTests.CheckOracle;
var Data: TDataSet; Columns: TVittixDBGridColumns;
  Engine: TVittixDBGridAggregationEngine; Info: TVittixDBGridColumnInfo;
  A, B: Variant; Actual, Expected: TVittixExactAggregateResult;
begin
  if FData is TFDMemTable then
  begin
    Data := TFDMemTable.Create(nil);
    TFDMemTable(Data).CloneCursor(TFDMemTable(FData), True, False);
  end
  else
  begin
    Data := TClientDataSet.Create(nil);
    TClientDataSet(Data).Data := TClientDataSet(FData).Data;
  end;
  Columns := TVittixDBGridColumns.Create(nil);
  Engine := nil;
  try
    Info := Columns.Add; Info.FieldName := 'amount'; Info.AggregationType := FInfo.AggregationType;
    Engine := TVittixDBGridAggregationEngine.Create(Data, Columns);
    Engine.NumericMode := FGrid.Controller.AggregationNumericMode;
    Engine.ExactAvgOutputScale := FGrid.Controller.AggregationEngine.ExactAvgOutputScale;
    Engine.Recalculate;
    Assert.AreEqual<Int64>(1, Engine.FullScanCount);
    if Engine.NumericMode = vanExact then
    begin
      Actual := FGrid.Controller.GetExactAggregation(FInfo);
      Expected := Engine.GetExactAggregation(Info);
      Assert.AreEqual(Integer(Expected.Status), Integer(Actual.Status), 'status');
      Assert.AreEqual(Integer(Expected.Kind), Integer(Actual.Kind), 'kind');
      Assert.AreEqual(Expected.NonNullCount, Actual.NonNullCount, 'count');
      Assert.AreEqual(Expected.NullCount, Actual.NullCount, 'null count');
      Assert.AreEqual(Expected.Precision, Actual.Precision, 'precision');
      Assert.AreEqual(Expected.Scale, Actual.Scale, 'scale');
      A := Actual.Value; B := Expected.Value;
    end
    else
    begin
      A := FGrid.Controller.AggregationEngine.GetAggregation(FInfo);
      B := Engine.GetAggregation(Info);
    end;
    Assert.AreEqual(VarIsNull(B), VarIsNull(A));
    if not VarIsNull(B) then
    begin
      Assert.AreEqual(Integer(VarType(B)), Integer(VarType(A)), 'variant type');
      Assert.AreEqual(VarToStr(B), VarToStr(A), 'value');
    end;
  finally Engine.Free; Columns.Free; Data.Free end;
end;

procedure TVittixTypedIncrementalTests.TypedCommittedSequence(FireDAC, Exact: Boolean;
  FieldType, Operation: Integer);
var I: Integer; Scans, Updates: Int64;
begin
  Build(FireDAC, TFieldType(FieldType), Exact, TVittixAggregationType(Operation));
  Assert.IsTrue(FGrid.Controller.AggregationEngine.HasIncrementalCache, 'typed initial cache');
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  Updates := FGrid.Controller.AggregationEngine.IncrementalUpdateCount;
  for I := 1 to 120 do
  begin
    case I mod 6 of
      0: begin FData.Append; SetValue(I * 5); FData.Post end;
      1: begin FData.Edit; SetValue(-I - 10); FData.Post end;
      2: begin FData.Edit; SetValue(0, True); FData.Post end;
      3: begin FData.Append; SetValue(I * 7); FData.Post end;
      4: FData.Delete;
      5: begin FData.Edit; SetValue(I); FData.Cancel end;
    end;
    CheckOracle;
    Assert.AreEqual(Scans, FGrid.Controller.AggregationEngine.FullScanCount,
      'typed commit scans at step ' + IntToStr(I));
  end;
  Assert.AreEqual(Updates + 100, FGrid.Controller.AggregationEngine.IncrementalUpdateCount);
end;

procedure TVittixTypedIncrementalTests.NullableCountAndBulkReseed(FireDAC, Exact: Boolean);
var I: Integer; Scans: Int64;
begin
  Build(FireDAC, ftFMTBcd, Exact, vatCount);
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  FData.Edit; SetValue(0, True); FData.Post; CheckOracle;
  FData.Append; SetValue(0, True); FData.Cancel; CheckOracle;
  Assert.AreEqual(Scans, FGrid.Controller.AggregationEngine.FullScanCount);
  FData.DisableControls;
  try
    for I := 1 to 25 do begin FData.Append; SetValue(I); FData.Post end;
  finally FData.EnableControls end;
  Assert.AreEqual(Scans + 1, FGrid.Controller.AggregationEngine.FullScanCount);
  CheckOracle;
  FData.Edit; SetValue(50); FData.Post; CheckOracle;
  Assert.AreEqual(Scans + 1, FGrid.Controller.AggregationEngine.FullScanCount);
end;

procedure TVittixTypedIncrementalTests.DecimalHeaderChangeFallsBackAndReseeds(FireDAC: Boolean);
var B, BeforeValue, AfterValue: TBcd; Scans: Int64;
begin
  Build(FireDAC, ftFMTBcd, True, vatSum);
  Assert.IsTrue(FGrid.Controller.AggregationEngine.HasIncrementalCache);
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  FData.Edit;
  BeforeValue := TFMTBCDField(FData.Fields[0]).AsBcd;
  B := StrToBcd('1.12345678', TFormatSettings.Invariant);
  TFMTBCDField(FData.Fields[0]).AsBcd := B;
  FData.Post;
  CheckOracle;
  AfterValue := TFMTBCDField(FData.Fields[0]).AsBcd;
  if (BeforeValue.Precision <> AfterValue.Precision) or
    ((BeforeValue.SignSpecialPlaces and $3F) <> (AfterValue.SignSpecialPlaces and $3F)) then
    Assert.IsTrue(FGrid.Controller.AggregationEngine.FullScanCount > Scans)
  else
    Assert.AreEqual(Scans, FGrid.Controller.AggregationEngine.FullScanCount);
  FData.Edit; SetValue(60); FData.Post;
  FGrid.Controller.AggregationEngine.Recalculate;
  CheckOracle;
  Assert.IsTrue(FGrid.Controller.AggregationEngine.HasIncrementalCache);
end;

procedure TVittixTypedIncrementalTests.DecimalZeroAndSingleSurvivorMatchOracle(FireDAC: Boolean);
var B, N: TBcd; Scans: Int64;
begin
  Build(FireDAC, ftFMTBcd, True, vatSum);
  FData.DisableControls;
  try
    FData.First; FData.Delete; FData.Delete;
  finally FData.EnableControls end;
  CheckOracle;
  FData.Append; SetValue(-30); FData.Post; CheckOracle; // exact cancellation
  FData.Delete; CheckOracle;
  Assert.IsTrue(FGrid.Controller.AggregationEngine.HasIncrementalCache);
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  FData.Append; SetValue(60); FData.Post; CheckOracle;
  FData.Delete; CheckOracle; // native single surviving BCD payload
  FData.Delete; CheckOracle;
  FData.Append;
  B := StrToBcd('0', TFormatSettings.Invariant);
  NormalizeBcd(B, N, 28, 4);
  TFMTBCDField(FData.Fields[0]).AsBcd := N;
  FData.Post; CheckOracle;
  Assert.AreEqual(Scans, FGrid.Controller.AggregationEngine.FullScanCount);
end;

procedure TVittixTypedIncrementalTests.DecimalMagnitudeCarryUsesOracleFallback(FireDAC: Boolean);
var B: TBcd; Scans: Int64;
begin
  Build(FireDAC, ftFMTBcd, True, vatSum);
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  FData.Append;
  B := StrToBcd('999999999999999999999999.9999', TFormatSettings.Invariant);
  TFMTBCDField(FData.Fields[0]).AsBcd := B;
  FData.Post;
  CheckOracle;
  Assert.IsFalse(FGrid.Controller.AggregationEngine.HasIncrementalCache);
  Assert.IsTrue(FGrid.Controller.AggregationEngine.FullScanCount > Scans);
  FData.Delete;
  CheckOracle;
  Assert.IsTrue(FGrid.Controller.AggregationEngine.HasIncrementalCache);
end;

procedure TVittixTypedIncrementalTests.NativeCurrencyRetainsExactUnsupportedStatus(FireDAC: Boolean);
begin
  Build(FireDAC, ftCurrency, True, vatSum);
  Assert.IsFalse(FGrid.Controller.AggregationEngine.HasIncrementalCache);
  FData.Append; SetValue(60); FData.Post;
  Assert.AreEqual(Integer(veasUnsupported), Integer(FGrid.Controller.GetExactAggregation(FInfo).Status));
  CheckOracle;
end;

procedure TVittixTypedIncrementalTests.MemTableFilterRangeUndoAndReopen;
var Mem: TFDMemTable; Scans: Int64;
begin
  Build(True, ftLargeint, True, vatSum);
  Mem := TFDMemTable(FData);
  Mem.CachedUpdates := True;
  FData.Edit; SetValue(9); FData.Post;
  Mem.UndoLastChange(True);
  FGrid.Controller.Refresh;
  CheckOracle;
  FData.Filter := 'amount > 15'; FData.Filtered := True;
  Assert.IsFalse(FGrid.Controller.AggregationEngine.HasIncrementalCache);
  FData.Edit; SetValue(28); FData.Post;
  Assert.AreEqual('48', VarToStr(FGrid.Controller.GetExactAggregation(FInfo).Value));
  FData.Filtered := False; FData.Filter := '';
  Mem.IndexFieldNames := 'amount';
  Mem.SetRange([15], [25]);
  Assert.IsFalse(FGrid.Controller.AggregationEngine.HasIncrementalCache);
  Mem.CancelRange;
  FGrid.Controller.AggregationEngine.Recalculate;
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  FData.Edit; SetValue(39); FData.Post;
  CheckOracle;
  Assert.AreEqual(Scans, FGrid.Controller.AggregationEngine.FullScanCount);
  FData.Close; Mem.CreateDataSet;
  FInfo := FGrid.ColumnInfo.FindByFieldName('amount'); FInfo.AggregationType := vatSum;
  FData.Append; SetValue(42); FData.Post;
  FGrid.Controller.AggregationEngine.Recalculate;
  CheckOracle;
end;

procedure TVittixTypedIncrementalTests.MemTableSourceCanBeDestroyedBeforeTheGrid;
begin
  Build(True, ftLargeint, True, vatSum);
  FreeAndNil(FData);
  Assert.IsNull(FGrid.Controller.AggregationEngine);
  FGrid.Controller.Refresh;
end;

procedure TVittixTypedIncrementalTests.MemTableIndexViewsRequireFullScans(Distinct: Boolean);
var Index: TFDIndex; Mem: TFDMemTable; Total, Published: Int64; Bookmark: TBookmark;
begin
  Build(True, ftLargeint, True, vatSum);
  Mem := TFDMemTable(FData);
  Index := Mem.Indexes.Add;
  Index.Name := 'subset'; Index.Fields := 'amount';
  Index.Distinct := Distinct;
  if not Distinct then Index.Filter := 'amount > 15';
  Index.Active := True;
  Mem.IndexName := 'subset';
  Assert.IsFalse(FGrid.Controller.AggregationEngine.HasIncrementalCache);
  FData.First;
  FData.Edit; SetValue(25); FData.Post;
  Published := FGrid.Controller.GetExactAggregation(FInfo).Value;
  // Distinct views can change membership when an indexed value is posted.
  // Compare the published total to a direct traversal of that actual view.
  Total := 0;
  Bookmark := FData.Bookmark;
  FData.DisableControls;
  try
    FData.First;
    while not FData.Eof do
    begin Inc(Total, FData.Fields[0].AsLargeInt); FData.Next end;
  finally
    try if FData.BookmarkValid(Bookmark) then FData.Bookmark := Bookmark;
    finally FData.EnableControls end;
  end;
  Assert.AreEqual(Total, Published);
  Assert.AreEqual(Total, Int64(FGrid.Controller.GetExactAggregation(FInfo).Value));
end;

procedure TVittixTypedIncrementalTests.MemTableFailedNativePostDoesNotApplyADelta;
var Index: TFDIndex; Failed: Boolean; Token: UInt64; Scans: Int64;
  Journal: TVittixMutationJournal;
begin
  Build(True, ftLargeint, True, vatSum);
  Index := TFDMemTable(FData).Indexes.Add;
  Index.Name := 'unique_amount'; Index.Fields := 'amount'; Index.Options := [soUnique];
  Index.Active := True;
  TFDMemTable(FData).ConstraintsEnabled := True;
  TFDMemTable(FData).IndexName := Index.Name;
  FGrid.Controller.AggregationEngine.Recalculate;
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  Journal := TVittixMutationJournal.Acquire(FData);
  Assert.IsNotNull(Journal, 'native MemTable mutation journal');
  Token := Journal.Token;
  FData.Append; SetValue(10);
  Failed := False;
  try FData.Post except on E: EDatabaseError do Failed := True end;
  Assert.IsTrue(Failed);
  Assert.AreEqual(Token, TVittixMutationJournal.Acquire(FData).Token);
  FData.Cancel;
  CheckOracle;
  Assert.AreEqual(Scans, FGrid.Controller.AggregationEngine.FullScanCount);
end;

procedure TVittixTypedIncrementalTests.HundredThousandMemTableRowsDoNotRescanForEachPost;
var I: Integer; Scans, Updates: Int64;
begin
  Build(True, ftLargeint, True, vatSum);
  TFDMemTable(FData).EmptyDataSet;
  FData.DisableControls;
  try
    for I := 1 to 100000 do begin FData.Append; SetValue(I); FData.Post end;
  finally FData.EnableControls end;
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  Updates := FGrid.Controller.AggregationEngine.IncrementalUpdateCount;
  for I := 1 to 500 do
  begin FData.Edit; SetValue(-I); FData.Post end;
  CheckOracle;
  Assert.AreEqual(Scans, FGrid.Controller.AggregationEngine.FullScanCount);
  Assert.AreEqual(Updates + 500, FGrid.Controller.AggregationEngine.IncrementalUpdateCount);
end;

procedure TVittixTypedIncrementalTests.ExactDecimalAverageScaleChangesReseed(FireDAC: Boolean);
const Scales: array[0..2] of Integer = (2, 8, 28);
var Scale: Integer; Scans: Int64;
begin
  Build(FireDAC, ftFMTBcd, True, vatAvg);
  for Scale in Scales do
  begin
    FGrid.Controller.ExactAvgOutputScale := Scale;
    Assert.IsTrue(FGrid.Controller.AggregationEngine.HasIncrementalCache);
    CheckOracle;
    Scans := FGrid.Controller.AggregationEngine.FullScanCount;
    FData.Edit; SetValue(Scale + 7); FData.Post;
    CheckOracle;
    Assert.AreEqual(Scans, FGrid.Controller.AggregationEngine.FullScanCount);
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixIncrementalAggregationTests);
  TDUnitX.RegisterTestFixture(TVittixTypedIncrementalTests);
end.
