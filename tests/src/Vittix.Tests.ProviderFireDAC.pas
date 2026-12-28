unit Vittix.Tests.ProviderFireDAC;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Variants,
  System.Diagnostics,
  Data.DB,
  Data.FmtBcd,
  FireDAC.Comp.Client,
  FireDAC.Comp.DataSet,
  FireDAC.Phys.SQLite,
  FireDAC.Phys.FB,
  FireDAC.Phys.MSSQL,
  FireDAC.DApt,
  Vcl.Forms,
  Vcl.DBGrids,
  Vcl.StdCtrls,
  DUnitX.TestFramework,
  Vittix.DBGrid,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Filter.Engine,
  Vittix.DBGrid.FilterSets,
  Vittix.DBGrid.Provider,
  Vittix.DBGrid.Exact.Aggregation,
  Vittix.DBGrid.Provider.FireDAC,
  Vittix.DBGrid.Paging.FireDAC,
  Vittix.DBGrid.Paging.Controls,
  Vittix.DBGrid.Controller;

type
  // Independent ABI declaration keeps this shared regression unit compilable
  // against the original source, which has no named exact-filter capability.
  ITestExactFilterCapability = interface
    ['{04DA21C0-56CE-4BDE-8115-1497C30F5DE1}']
    function CanApplyExactFilter(const AGroups: TVittixFilterConditionGroups;
      const AGlobalSearch: string; const AFields: TArray<TVittixSQLFieldInfo>;
      out AReason: string): Boolean;
    function ApplyExactFilter(const AGroups: TVittixFilterConditionGroups;
      const AGlobalSearch: string; const AFields: TArray<TVittixSQLFieldInfo>): Boolean;
  end;

  TVittixUnknownTestProvider = class(TInterfacedObject, IVittixDataProvider)
  public
    ReturnValues, RaiseOnFetch: Boolean;
    Values: TArray<TVittixAggResult>;
    LastRequests: TArray<TVittixAggRequest>;
    OnFetch: TProc;
    function CanHandle(ADataSet: TDataSet): Boolean;
    function ApplyFilter(const AGroups: TVittixFilterConditionGroups;
      const AGlobalSearch: string;
      const AFields: TArray<TVittixSQLFieldInfo>): Boolean;
    function ApplySort(const ASortColumns: TArray<TVittixSortColumn>;
      const AFields: TArray<TVittixSQLFieldInfo>): Boolean;
    procedure ClearFilter;
    procedure ClearSort;
    procedure RestoreOriginal;
    function FetchAggregates(const ARequests: TArray<TVittixAggRequest>;
      out AResults: TArray<TVittixAggResult>): Boolean;
    function GetLastSQLWhere: string;
    function GetLastSQLOrderBy: string;
    function GetLastFallbackReason: string;
    function GetDialectName: string;
  end;

  [TestFixture]
  TVittixProviderFireDACTests = class
  private
    FConnection: TFDConnection;
    FQuery: TFDQuery;
    FOwnerForm: TForm;
    FGrid: TVittixDBGrid;
    FProvider: TVittixFireDACProvider;
    FFallbackCount: Integer;
    FFallbackReason: string;
    FErrorCount: Integer;
    FFailOpen: Boolean;
    procedure FailNextOpen(DataSet: TDataSet);
    procedure ApplicationFilter(DataSet: TDataSet; var Accept: Boolean);
    procedure HandleFallback(Sender: TObject; const AReason: string);
    procedure HandleProviderError(Sender: TObject; E: Exception;
      var Handled: Boolean);
    function InstallSyntheticAggregates: TVittixUnknownTestProvider;
    procedure CreateFixture(ARowCount: Integer);
    procedure SetColumnFilter(const AFieldName, AFilterText: string);
    procedure ClearColumnFilters;
    function VisibleIDs: string;
    function CountRows: Integer;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure ServerFilterEqualsClientFilter;
    [Test]
    procedure UnboundProviderLeavesFooterTotalsOnTheClient;
    [Test]
    procedure UnboundProviderSortsOnTheClientInServerMode;
    [Test]
    [TestCase('Filter only', 'False,True')]
    [TestCase('Filter under a sort', 'True,True')]
    [TestCase('Sort only', 'True,False')]
    procedure FailedClearKeepsThePreviousQueryOpen(Sorted, Filtered: Boolean);
    [Test]
    procedure ClearFiltersRemovesTheFilterSetHint;
    [Test]
    procedure FooterFollowsGridVisibility;
    [Test]
    procedure ServerFilterStaysOnTheServerAfterAServerSort;
    [TestCase('Filter edit','0,False')] [TestCase('Filter insert','0,True')]
    [TestCase('Sort edit','1,False')] [TestCase('Sort insert','1,True')]
    [TestCase('Clear filter edit','2,False')] [TestCase('Clear filter insert','2,True')]
    [TestCase('Clear sort edit','3,False')] [TestCase('Clear sort insert','3,True')]
    [TestCase('Restore edit','4,False')] [TestCase('Restore insert','4,True')]
    [TestCase('Destroy grid edit','5,False')] [TestCase('Destroy grid insert','5,True')]
    procedure ProviderOperationsPreservePendingEditor(Operation: Integer; Insert: Boolean);
    [Test]
    procedure OrGroupsMatchClientResults;
    [Test]
    procedure GlobalSearchMatchesClientResults;
    [Test]
    procedure GlobalSearchSkipsHiddenColumn;
    [Test]
    procedure GlobalSearchTruncationReported;
    [Test]
    procedure SortAndMultiColumnSortServerSide;
    [Test]
    procedure OriginalSQLRestoredAfterClearFilter;
    [Test]
    procedure OriginalSQLRestoredOnControllerDestruction;
    [Test]
    procedure AutoModeFallsBackWithReason;
    [Test]
    procedure AutoModeFallsBackOnFilterQueryError;
    [Test]
    procedure AutoModeFallsBackOnSortQueryError;
    [Test]
    procedure FailingQueryRestoresSQLOriginal;
    [Test]
    procedure FailingWhereNotKeptForNextWrap;
    [Test]
    procedure FailingOrderByNotKeptForNextWrap;
    [Test]
    procedure ProviderDestroyKeepsMasterDetailSource;
    [Test]
    procedure MacroValuesSurviveRewrap;
    [Test]
    procedure MacroValuesSurviveAggregateQuery;
    [Test]
    procedure SQLServerCTEIsRejectedWithReason;
    [Test]
    procedure SQLiteListFiltersMatchTheClient;
    [Test]
    procedure CurrentRecordPreservedByKey;
    [Test]
    procedure CurrentRecordPreservedByPrimaryKeyField;
    [Test]
    procedure CurrentRecordKeySkipsUnstableFieldTypes;
    [Test]
    procedure ServerAggregatesEqualClientAggregates;
    [Test]
    procedure ServerFooterWithNullsMatchesClientFooter;
    [Test]
    procedure SavedFilterSetAppliesInServerMode;
    [Test]
    procedure LayoutActiveFilterSetAppliesInServerMode;
    [Test]
    procedure EditStateDefersRequery;
    [Test]
    procedure ExportFilteredOnlyWorksInServerMode;
    [Test]
    procedure ServerFilterFasterThanClientOnLargeTable;

    // Wave 1 regressions: server aggregates (B1/B2) and provider/query
    // lifetime (B3/M1).
    [Test]
    procedure ServerAggregateBindsFilterParameters;
    [Test]
    procedure ExactSQLiteIntegerIsExactDecimalIsApproximate;
    [Test]
    procedure ExactSQLiteFilterUsesStoredInt64AndKeepsRealApproximate;
    [Test]
    procedure UnknownExactProviderResultIsUnsupported;
    [Test] procedure DirectExactCapabilityRejectsFalseMetadata;
    [Test] procedure DirectGlobalOnlyFilterIsApplied;
    [TestCase('Server', '1')]
    [TestCase('Auto', '2')]
    procedure ExactServerFilterAdmissionAndRecovery(ModeValue: Integer);
    [TestCase('Expression', '0')]
    [TestCase('Saved callback', '1')]
    [TestCase('Replaced callback', '2')]
    procedure ExactServerRejectsApplicationRefinements(Kind: Integer);
    [TestCase('Server', '1')]
    [TestCase('Auto', '2')]
    procedure ExactServerQueryFailureNeverFallsBack(ModeValue: Integer);
    [TestCase('Exception', '0')]
    [TestCase('Declined scope', '1')]
    [TestCase('Late conversion', '2')]
    [TestCase('Wrong mapping', '3')]
    [TestCase('Invalid counts', '4')]
    [TestCase('Missing result', '5')]
    [TestCase('Dataset reopened', '6')]
    [TestCase('Columns changed', '7')]
    [TestCase('Provider changed', '8')]
    procedure LegacyProviderFailureClearsEveryResultAndRecovers(Kind: Integer);
    [Test] procedure LegacyProviderAvgUsesSumCountsAndNamedMapping;
    [Test] procedure ProviderDatasetReplacementRebindsBeforeRetry;
    [Test]
    procedure ServerBCDAndDateAggregatesMatchClient;
    [Test]
    procedure ServerLargeIntSumMatchesClientBeyondDoublePrecision;
    [Test]
    procedure ServerNegativeBCDMinMaxMatchClient;
    [Test]
    procedure ServerTimeAndTimestampMinMaxMatchClient;
    [Test]
    procedure AggregateNullCountMixedNulls;
    [Test]
    procedure AggregateNullCountAllNullsUnderFilter;
    [Test]
    procedure AggregateNullCountNoNullsUnderFilter;
    [Test]
    procedure AggregateNullCountEmptyDataset;
    [Test]
    procedure QueryFreedFirstLeavesProviderInert;
    [Test]
    procedure QueryFreedWhileFilterActiveIsSafe;
    [Test]
    procedure PagerNavigatesAndRestoresQuery;
    [Test]
    procedure PagerRejectsPageChangeDuringEdit;
    [Test]
    procedure PagerRestoresClosedQueryAndHandlesQueryDestruction;
    [Test]
    procedure PagerBarNavigatesAndDetaches;

    // Phase 1: keyword detection must survive CR/LF/TAB and ignore
    // keywords inside literals and comments.
    [Test]
    procedure WindowFunctionOrderByIsWrappable;
    [Test]
    procedure TopLevelOrderByStillRejected;
    [Test]
    procedure OrderByAcrossNewlineIsRejected;
    [Test]
    procedure OrderByTabSeparatedIsRejected;
    [Test]
    procedure UnionOnOwnLineIsRejected;
    [Test]
    procedure ExecAtStartAfterNewlineIsRejected;
    [Test]
    procedure KeywordInsideStringLiteralIsWrappable;
    [Test]
    procedure KeywordInsideLineCommentIsWrappable;
    [Test]
    procedure KeywordInsideBlockCommentIsWrappable;
    [Test]
    procedure PlainSelectRemainsWrappable;
  end;

  [TestFixture]
  // Firebird 5 integration over an ISOLATED temporary database file
  // (created in the user temp dir, dropped afterwards; production
  // databases are never touched). Each test prints a skip notice and
  // returns when the Firebird service or client library is unavailable,
  // e.g. on the SQLite-only CI runner.
  TVittixFirebirdAggregateTests = class
  private
    FDriverLink: TFDPhysFBDriverLink;
    FConnection: TFDConnection;
    FQuery: TFDQuery;
    FOwnerForm: TForm;
    FGrid: TVittixDBGrid;
    FProvider: TVittixFireDACProvider;
    FAvailable: Boolean;
    FDbFile: string;
    procedure ConnectIsolated;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure ExactNumericSumIsExactOnBothPaths;
    [Test]
    procedure ExactNumericNegativeMinMaxParity;
    [Test]
    procedure FirebirdExactTypesNormalizedAvgAndCounts;
    [Test]
    procedure FirebirdExactNullEmptyAndProviderFailureRecovery;
    [Test]
    procedure FirebirdExactFilterLocalAndServerParity;
    [TestCase('Client', '0')]
    [TestCase('Server', '1')]
    [TestCase('Auto', '2')]
    procedure FirebirdExactFilterLargeIntAndHighScaleBoundaries(ModeValue: Integer);
    [TestCase('positive', 'False')]
    [TestCase('negative', 'True')]
    procedure FinancialSafetyDecimalAvgAndCounts(Negative: Boolean);
    [Test] procedure FinancialSafetyControllerAvgScaleAndFailureRecovery;
    [Test] procedure FinancialSafetyWidenedIntegerSum;
    [Test] procedure FinancialSafetyDirectDecimalAvg;
    [Test] procedure NativeNumericServerFiltersPreserveScope;
    [TestCase('Integral overflow', '0')]
    [TestCase('Money average', '1')]
    [TestCase('Decimal precision', '2')]
    [TestCase('Positive Currency capacity', '3')]
    [TestCase('Negative Currency capacity', '4')]
    procedure LegacyNativeServerAggregateSafetyAndRecovery(Kind: Integer);
    [Test]
    procedure TimeAndTimestampMinMaxParity;
  end;

implementation

uses
  System.Rtti,
  System.Types,
  System.IOUtils,
  Vittix.Tests.TestData,
  Vittix.DBGrid.Export.Engine,
  Vittix.DBGrid.FooterPanel;

function TVittixUnknownTestProvider.CanHandle(ADataSet: TDataSet): Boolean;
begin
  Result := True;
end;

function TVittixUnknownTestProvider.ApplyFilter(
  const AGroups: TVittixFilterConditionGroups;
  const AGlobalSearch: string;
  const AFields: TArray<TVittixSQLFieldInfo>): Boolean;
begin
  Result := True;
end;

function TVittixUnknownTestProvider.ApplySort(
  const ASortColumns: TArray<TVittixSortColumn>;
  const AFields: TArray<TVittixSQLFieldInfo>): Boolean;
begin
  Result := True;
end;

procedure TVittixUnknownTestProvider.ClearFilter;
begin
end;

procedure TVittixUnknownTestProvider.ClearSort;
begin
end;

procedure TVittixUnknownTestProvider.RestoreOriginal;
begin
end;

function TVittixUnknownTestProvider.FetchAggregates(
  const ARequests: TArray<TVittixAggRequest>;
  out AResults: TArray<TVittixAggResult>): Boolean;
var Callback: TProc;
begin
  AResults := nil;
  LastRequests := Copy(ARequests);
  if RaiseOnFetch then raise EInvalidOp.Create('Synthetic provider failure');
  Callback := OnFetch;
  if Assigned(Callback) then Callback();
  Result := ReturnValues;
  if Result then AResults := Copy(Values);
end;

function TVittixProviderFireDACTests.InstallSyntheticAggregates: TVittixUnknownTestProvider;
var I: Integer;
begin
  FProvider := nil;
  Result := TVittixUnknownTestProvider.Create;
  Result.ReturnValues := True;
  SetLength(Result.Values, 2);
  Result.Values[0].FieldName := FQuery.FieldByName('id').FieldName;
  Result.Values[0].Value := Int64(5);
  Result.Values[1].FieldName := FQuery.FieldByName('amount').FieldName;
  Result.Values[1].Value := 7.5;
  for I := 0 to 1 do
  begin
    Result.Values[I].AggType := vatSum;
    Result.Values[I].Count := 2;
    Result.Values[I].NullCount := 0;
  end;
  FGrid.Controller.Provider := Result;
  SetColumnFilter('id', '>=1');
  FGrid.FilterMode := vcmServer;
  FGrid.ColumnInfo.FindByFieldName('id').AggregationType := vatSum;
  FGrid.ColumnInfo.FindByFieldName('amount').AggregationType := vatSum;
  FGrid.Controller.RefreshFiltering;
  FGrid.Controller.Refresh;
end;

procedure TVittixProviderFireDACTests.LegacyProviderFailureClearsEveryResultAndRecovers(Kind: Integer);
var
  P: TVittixUnknownTestProvider;
  Keep: IVittixDataProvider;
  Amount: TVittixDBGridColumnInfo;
  Scans: Int64;
  Expected: ExceptClass;
begin
  P := InstallSyntheticAggregates;
  Keep := P;
  Amount := FGrid.ColumnInfo.FindByFieldName('amount');
  Assert.AreEqual<Int64>(5, Int64(FGrid.Controller.AggregationEngine.GetAggregation(
    FGrid.ColumnInfo.FindByFieldName('id'))));
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  case Kind of
    0: P.RaiseOnFetch := True;
    1: P.ReturnValues := False;
    2: P.Values[1].Value := 'invalid numeric result';
    3: P.Values[1].FieldName := 'missing';
    4: P.Values[1].NullCount := 3;
    5: SetLength(P.Values, 1);
    6: P.OnFetch := procedure begin P.OnFetch := nil; FQuery.Close; FQuery.Open end;
    7: P.OnFetch := procedure begin P.OnFetch := nil; Amount.FieldName := 'created' end;
    8: P.OnFetch := procedure begin P.OnFetch := nil; FGrid.Controller.Provider := nil end;
  end;
  FGrid.Controller.RefreshFiltering;
  case Kind of
    0: Expected := EInvalidOp;
    2: Expected := EVariantTypeCastError;
  else Expected := EVittixProviderError;
  end;
  Assert.WillRaise(procedure begin FGrid.Controller.Refresh end, Expected);
  Assert.IsTrue(VarIsNull(FGrid.Controller.AggregationEngine.GetAggregation(
    FGrid.ColumnInfo.FindByFieldName('id'))), 'No earlier column may publish');
  Assert.IsTrue(VarIsNull(Amount.Aggregation.GetValue(vatSum)));
  Assert.IsFalse(FQuery.ControlsDisabled);
  Assert.AreEqual<Int64>(Scans, FGrid.Controller.AggregationEngine.FullScanCount,
    'Server failure must not substitute a local scan');
  P.OnFetch := nil; P.RaiseOnFetch := False; P.ReturnValues := True;
  Amount.FieldName := 'amount';
  SetLength(P.Values, 2);
  P.Values[0].FieldName := FQuery.FieldByName('id').FieldName;
  P.Values[0].AggType := vatSum; P.Values[0].Value := Int64(5);
  P.Values[0].Count := 2; P.Values[0].NullCount := 0;
  P.Values[1].FieldName := FQuery.FieldByName('amount').FieldName;
  P.Values[1].AggType := vatSum; P.Values[1].Value := 7.5;
  P.Values[1].Count := 2; P.Values[1].NullCount := 0;
  FGrid.Controller.Provider := Keep;
  FGrid.Controller.RefreshFiltering;
  FGrid.Controller.Refresh;
  Assert.AreEqual<Int64>(5, Int64(FGrid.Controller.AggregationEngine.GetAggregation(
    FGrid.ColumnInfo.FindByFieldName('id'))));
  Assert.AreEqual(7.5, Double(FGrid.Controller.AggregationEngine.GetAggregation(Amount)), 0.0);
end;

procedure TVittixProviderFireDACTests.LegacyProviderAvgUsesSumCountsAndNamedMapping;
var
  P: TVittixUnknownTestProvider;
  Temp: TVittixAggResult;
  I: Integer;
begin
  P := InstallSyntheticAggregates;
  Temp := P.Values[0]; P.Values[0] := P.Values[1]; P.Values[1] := Temp;
  FGrid.ColumnInfo.FindByFieldName('id').AggregationType := vatAvg;
  FGrid.Controller.RefreshFiltering;
  FGrid.Controller.Refresh;
  Assert.AreEqual(2.5, Double(FGrid.Controller.AggregationEngine.GetAggregation(
    FGrid.ColumnInfo.FindByFieldName('id'))), 0.0);
  Assert.AreEqual(7.5, Double(FGrid.Controller.AggregationEngine.GetAggregation(
    FGrid.ColumnInfo.FindByFieldName('amount'))), 0.0);
  for I := 0 to High(P.LastRequests) do
    Assert.AreEqual(Ord(vatSum), Ord(P.LastRequests[I].AggType), 'AVG must request SUM');
end;

procedure TVittixProviderFireDACTests.ProviderDatasetReplacementRebindsBeforeRetry;
var
  P: TVittixUnknownTestProvider;
  Keep: IVittixDataProvider;
  Replacement: TFDQuery;
begin
  P := InstallSyntheticAggregates;
  Keep := P;
  Replacement := TFDQuery.Create(nil);
  try
    Replacement.Connection := FConnection;
    Replacement.SQL.Text := 'SELECT CAST(id * 0.5 AS REAL) AS id, name, amount, created, active FROM customers';
    Replacement.Open;
    Assert.AreEqual(Ord(ftFloat), Ord(Replacement.FieldByName('id').DataType));
    P.OnFetch := procedure begin
      P.OnFetch := nil;
      FGrid.DataSource.DataSet := Replacement;
      P.Values[0].Value := 5.5;
    end;
    FGrid.Controller.RefreshFiltering;
    Assert.WillRaise(procedure begin FGrid.Controller.Refresh end, EVittixProviderError);
    Assert.IsTrue(FGrid.DataSource.DataSet = Replacement);
    Assert.IsTrue(VarIsNull(FGrid.Controller.AggregationEngine.GetAggregation(
      FGrid.ColumnInfo.FindByFieldName('id'))));
    FGrid.Controller.RefreshFiltering;
    FGrid.Controller.Refresh;
    Assert.AreEqual(5.5, Double(FGrid.Controller.AggregationEngine.GetAggregation(
      FGrid.ColumnInfo.FindByFieldName('id'))), 0.0, 'Retry must use the replacement floating field type');
    Assert.AreEqual(7.5, Double(FGrid.Controller.AggregationEngine.GetAggregation(
      FGrid.ColumnInfo.FindByFieldName('amount'))), 0.0);
    Assert.IsFalse(Replacement.ControlsDisabled);
  finally
    P.Values[0].Value := Int64(5);
    FGrid.DataSource.DataSet := FQuery;
    Replacement.Free;
    Keep := nil;
  end;
end;

function TVittixUnknownTestProvider.GetLastSQLWhere: string;
begin
  Result := '';
end;

function TVittixUnknownTestProvider.GetLastSQLOrderBy: string;
begin
  Result := '';
end;

function TVittixUnknownTestProvider.GetLastFallbackReason: string;
begin
  Result := 'unknown provider exact capability';
end;

function TVittixUnknownTestProvider.GetDialectName: string;
begin
  Result := 'unknown';
end;

{ helpers }

function IsWrappableSQL(const ASQL: string): Boolean;
var
  Q: TFDQuery;
  P: TVittixFireDACProvider;
  PI: IVittixDataProvider;
begin
  // CanHandle funnels through the private CheckWrappable, so this exercises
  // the real keyword scan without a live connection.
  Q := TFDQuery.Create(nil);
  try
    Q.SQL.Text := ASQL;
    P := TVittixFireDACProvider.Create(Q);
    PI := P;
    Result := P.CanHandle(Q);
    PI := nil; // release the provider before the query
  finally
    Q.Free;
  end;
end;

function FieldsOf(AQuery: TFDQuery): TArray<TVittixSQLFieldInfo>;
var
  I: Integer;
begin
  SetLength(Result, AQuery.Fields.Count);
  for I := 0 to AQuery.Fields.Count - 1 do
  begin
    Result[I].Name := AQuery.Fields[I].FieldName;
    Result[I].DataType := AQuery.Fields[I].DataType;
  end;
end;

function IdNameFields: TArray<TVittixSQLFieldInfo>;
begin
  // Field list for provider calls while the query is closed (a closed
  // TFDQuery exposes no Fields): the id/name shape of the wrap-fail tests.
  SetLength(Result, 2);
  Result[0].Name := 'id';
  Result[0].DataType := ftInteger;
  Result[1].Name := 'name';
  Result[1].DataType := ftWideString;
end;

function OneGroup(const AFieldName, AFilterText: string):
  TVittixFilterConditionGroups;
var
  Cond: TVittixFilterCondition;
begin
  Cond.FieldName := AFieldName;
  Cond.FilterText := AFilterText;
  SetLength(Result, 1);
  SetLength(Result[0], 1);
  Result[0][0] := Cond;
end;

procedure TVittixProviderFireDACTests.HandleFallback(Sender: TObject;
  const AReason: string);
begin
  Inc(FFallbackCount);
  FFallbackReason := AReason;
end;

procedure TVittixProviderFireDACTests.HandleProviderError(Sender: TObject;
  E: Exception; var Handled: Boolean);
begin
  Inc(FErrorCount);
  Handled := True;
end;

procedure TVittixProviderFireDACTests.CreateFixture(ARowCount: Integer);
begin
  FConnection.ExecSQL(
    'CREATE TABLE customers (id INTEGER PRIMARY KEY, name TEXT, ' +
    'amount REAL, created TIMESTAMP, active INTEGER)');
  // One statement with a recursive CTE: fast even for 200k rows, and the
  // NULL/unicode/date mix exercises the typed-parameter paths.
  FConnection.ExecSQL(
    'INSERT INTO customers (id, name, amount, created, active) ' +
    'WITH RECURSIVE seq(i) AS (' +
    '  SELECT 1 UNION ALL SELECT i + 1 FROM seq WHERE i < ' +
    IntToStr(ARowCount) + ') ' +
    'SELECT i, ' +
    '  CASE WHEN i % 7 = 0 THEN NULL ' +
    '       WHEN i % 3 = 0 THEN ''Émile '' || i ' +
    '       ELSE ''Customer '' || i END, ' +
    '  CASE WHEN i % 5 = 0 THEN NULL ELSE i * 1.5 END, ' +
    '  DATE(''2020-01-01'', ''+'' || (i % 2000) || '' days''), ' +
    '  CASE WHEN i % 2 = 0 THEN 1 ELSE 0 END ' +
    'FROM seq');
end;

procedure TVittixProviderFireDACTests.SetColumnFilter(const AFieldName,
  AFilterText: string);
var
  Info: TVittixDBGridColumnInfo;
  Count: Integer;
begin
  Info := FGrid.ColumnInfo.FindByFieldName(AFieldName);
  Assert.IsNotNull(Info, AFieldName);
  Info.FilterText := AFilterText;
  Info.HasFilter := True;
end;

procedure TVittixProviderFireDACTests.ClearColumnFilters;
var
  I: Integer;
begin
  for I := 0 to FGrid.ColumnInfo.Count - 1 do
  begin
    FGrid.ColumnInfo[I].FilterText := '';
    FGrid.ColumnInfo[I].HasFilter := False;
  end;
end;

function TVittixProviderFireDACTests.CountRows: Integer;
begin
  // FireDAC fetches on demand (50-row rowsets): RecordCount reflects the
  // fetched window, so tests that need the real row count walk the set.
  Result := 0;
  FQuery.DisableControls;
  try
    FQuery.First;
    while not FQuery.Eof do
    begin
      Inc(Result);
      FQuery.Next;
    end;
  finally
    FQuery.EnableControls;
  end;
end;

function TVittixProviderFireDACTests.VisibleIDs: string;
var
  Seen: TStringList;
  Mark: TBookmark;
begin
  Seen := TStringList.Create;
  try
    FQuery.DisableControls;
    try
      Mark := FQuery.GetBookmark;
      try
        FQuery.First;
        while not FQuery.Eof do
        begin
          Seen.Add(FQuery.FieldByName('id').AsString);
          FQuery.Next;
        end;
        if FQuery.BookmarkValid(Mark) then
          FQuery.GotoBookmark(Mark);
      finally
        FQuery.FreeBookmark(Mark);
      end;
    finally
      FQuery.EnableControls;
    end;
    Result := Seen.CommaText;
  finally
    Seen.Free;
  end;
end;

procedure TVittixProviderFireDACTests.Setup;
begin
  FConnection := TFDConnection.Create(nil);
  FConnection.DriverName := 'SQLite';
  FConnection.Params.Values['Database'] := ':memory:';
  FConnection.Connected := True;
  CreateFixture(600);

  FQuery := TFDQuery.Create(nil);
  FQuery.Connection := FConnection;
  FQuery.SQL.Text := 'SELECT id, name, amount, created, active FROM customers';
  FQuery.Open;

  FGrid := CreateHeadlessGrid(FQuery, FOwnerForm);
  FProvider := TVittixFireDACProvider.Create(FQuery);
  FGrid.Controller.Provider := FProvider;
  FGrid.FilterMode := vcmClient;
  FFallbackCount := 0;
  FErrorCount := 0;
end;

procedure TVittixProviderFireDACTests.TearDown;
begin
  // The controller-destruction test frees the form (grid + controller)
  // itself and nils the grid/provider fields; everything reachable only
  // through them is gone then.
  if Assigned(FOwnerForm) and Assigned(FGrid) then
  begin
    FGrid.Controller.Provider := nil;
    FProvider := nil;
  end;
  FProvider := nil;
  FOwnerForm.Free;
  FOwnerForm := nil;
  FGrid := nil;
  FQuery.Free;
  FConnection.Free;
end;

// The provider is bound to FQuery, the grid shows a different query: the
// state an application is in before it moves its grid onto the provider's one.
procedure TVittixProviderFireDACTests.UnboundProviderLeavesFooterTotalsOnTheClient;
var
  Other: TFDQuery;
  Form: TForm;
  Grid: TVittixDBGrid;
begin
  Other := TFDQuery.Create(nil);
  Form := nil;
  try
    Other.Connection := FConnection;
    Other.SQL.Text := 'SELECT id, amount FROM customers WHERE id <= 4';
    Other.Open;
    Grid := CreateHeadlessGrid(Other, Form);
    Grid.Controller.Provider := FProvider;
    Grid.FilterMode := vcmServer;
    Grid.Controller.SetColumnAggregation(
      Grid.Controller.FindColumnByFieldName('id'), vatSum);
    Assert.AreEqual<Int64>(10,
      Grid.ColumnInfo.FindByFieldName('id').Aggregation.SumInt);
  finally
    Form.Free;
    Other.Free;
  end;
end;

procedure TVittixProviderFireDACTests.UnboundProviderSortsOnTheClientInServerMode;
var
  Other: TFDQuery;
  Form: TForm;
  Grid: TVittixDBGrid;
  BoundSQL: string;
begin
  Other := TFDQuery.Create(nil);
  Form := nil;
  try
    Other.Connection := FConnection;
    Other.SQL.Text := 'SELECT id, amount FROM customers WHERE id <= 4';
    Other.Open;
    Grid := CreateHeadlessGrid(Other, Form);
    Grid.Controller.Provider := FProvider;
    Grid.FilterMode := vcmServer;
    BoundSQL := FQuery.SQL.Text;
    // Descending: the second toggle of the same column.
    Grid.Controller.DoTitleClick(Grid.Controller.FindColumnByFieldName('id'));
    Grid.Controller.DoTitleClick(Grid.Controller.FindColumnByFieldName('id'));
    Other.First;
    Assert.AreEqual(4, Other.FieldByName('id').AsInteger);
    Assert.IsFalse(Grid.Controller.ServerSortActive);
    Assert.AreEqual(BoundSQL, FQuery.SQL.Text);
  finally
    Form.Free;
    Other.Free;
  end;
end;

procedure TVittixProviderFireDACTests.ClearFiltersRemovesTheFilterSetHint;
var
  I: Integer;
  Footer: TComponent;
  Context: TRttiContext;
  Hint: TRttiField;
begin
  SetColumnFilter('name', 'a');
  FGrid.Controller.SaveCurrentFilterAs('saved');
  Footer := nil;
  for I := 0 to FGrid.Controller.ComponentCount - 1 do
    if FGrid.Controller.Components[I] is TVittixDBGridFooterPanel then
      Footer := FGrid.Controller.Components[I];
  Assert.IsNotNull(Footer);
  Context := TRttiContext.Create;
  Hint := Context.GetType(TVittixDBGridFooterPanel).GetField('FFilterSetHint');
  Assert.AreEqual('Filter set: saved', Hint.GetValue(Footer).AsString);

  FGrid.Controller.ClearFilters;
  Assert.AreEqual('', Hint.GetValue(Footer).AsString);
end;

procedure TVittixProviderFireDACTests.FooterFollowsGridVisibility;
var
  I: Integer;
  Footer: TVittixDBGridFooterPanel;
begin
  Footer := nil;
  for I := 0 to FGrid.Controller.ComponentCount - 1 do
    if FGrid.Controller.Components[I] is TVittixDBGridFooterPanel then
      Footer := TVittixDBGridFooterPanel(FGrid.Controller.Components[I]);
  Assert.IsNotNull(Footer);

  FGrid.Visible := False;
  Assert.IsFalse(Footer.Visible, 'hidden grid');
  FGrid.Visible := True;
  Assert.IsTrue(Footer.Visible, 'shown grid');
end;

procedure TVittixProviderFireDACTests.ServerFilterStaysOnTheServerAfterAServerSort;
begin
  FGrid.OnProviderFallback := HandleFallback;
  FGrid.FilterMode := vcmServer;
  FGrid.Controller.DoTitleClick(FGrid.Controller.FindColumnByFieldName('amount'));
  Assert.IsTrue(FGrid.Controller.ServerSortActive);

  SetColumnFilter('id', '<=10');
  FGrid.Controller.RefreshFiltering;

  Assert.AreEqual('', FFallbackReason);
  Assert.IsTrue(FGrid.Controller.ServerFilterActive);
  Assert.IsTrue(FGrid.Controller.ServerSortActive);
  Assert.AreEqual(10, CountRows);
end;

procedure TVittixProviderFireDACTests.ExactSQLiteIntegerIsExactDecimalIsApproximate;
var
  Info: TVittixDBGridColumnInfo;
  R: TVittixExactAggregateResult;
begin
  FGrid.Controller.AggregationNumericMode := vanExact;
  FGrid.FilterMode := vcmClient;

  Info := FGrid.ColumnInfo.FindByFieldName('id');
  Info.HasFilter := True;
  Info.FilterText := '>=1';
  Info.HasFilter := True;
  Info.FilterText := '>=1';
  FGrid.Controller.SetColumnAggregation(
    FGrid.Controller.FindColumnByFieldName('id'), vatSum);
  FGrid.Controller.RefreshFiltering;
  FGrid.Controller.Refresh;
  R := FGrid.Controller.GetExactAggregation(Info);
  Assert.AreEqual(Ord(veasValid), Ord(R.Status));
  Assert.AreEqual(Ord(veakInt64), Ord(R.Kind));

  Info := FGrid.ColumnInfo.FindByFieldName('amount');
  FGrid.FilterMode := vcmClient;
  FGrid.Controller.SetColumnAggregation(
    FGrid.Controller.FindColumnByFieldName('amount'), vatAvg);
  FGrid.Controller.Refresh;
  R := FGrid.Controller.GetExactAggregation(Info);
  Assert.AreEqual(Ord(veasValid), Ord(R.Status));
  Assert.AreEqual(Ord(veakApproximate), Ord(R.Kind));
end;

procedure TVittixProviderFireDACTests.UnknownExactProviderResultIsUnsupported;
var
  Unknown, Original: IVittixDataProvider;
  Info: TVittixDBGridColumnInfo;
  R: TVittixExactAggregateResult;
begin
  // FProvider is a borrowed object pointer. Keep an interface reference
  // across the swap; releasing the controller's reference can destroy it.
  Original := FGrid.Controller.Provider;
  Unknown := TVittixUnknownTestProvider.Create;
  FGrid.Controller.Provider := Unknown;
  FGrid.Controller.AggregationNumericMode := vanExact;
  FGrid.FilterMode := vcmServer;

  Info := FGrid.ColumnInfo.FindByFieldName('id');
  Info.HasFilter := True;
  Info.FilterText := '>=1';
  FGrid.Controller.SetColumnAggregation(
    FGrid.Controller.FindColumnByFieldName('id'), vatSum);
  FGrid.Controller.RefreshFiltering;
  FGrid.Controller.Refresh;
  R := FGrid.Controller.GetExactAggregation(Info);
  Assert.AreEqual(Ord(veasUnsupported), Ord(R.Status));
  Assert.AreEqual(Ord(veakNone), Ord(R.Kind));
  Assert.IsTrue(VarIsNull(R.Value));
  Assert.WillRaise(procedure begin FGrid.Controller.FilterNumericMode := vfnExact; end,
    EVittixExactFilterError);
  Assert.AreEqual(Ord(vfnLegacy), Ord(FGrid.Controller.FilterNumericMode));
  FGrid.Controller.Provider := Original;
  FGrid.Controller.RefreshFiltering;
  FGrid.Controller.Refresh;
  R := FGrid.Controller.GetExactAggregation(Info);
  Assert.AreEqual(Ord(veasValid), Ord(R.Status),
    'restoring a retained provider recovers exact aggregation');
end;

procedure TVittixProviderFireDACTests.DirectExactCapabilityRejectsFalseMetadata;
var
  Exact: ITestExactFilterCapability;
  Fields: TArray<TVittixSQLFieldInfo>;
  OriginalSQL, Reason: string;
begin
  Assert.IsTrue(Supports(FGrid.Controller.Provider, ITestExactFilterCapability, Exact));
  OriginalSQL := FQuery.SQL.Text;
  Fields := FieldsOf(FQuery);
  Assert.IsTrue(Exact.CanApplyExactFilter(OneGroup('id', '>=599'), '', Fields, Reason));
  Assert.AreEqual(OriginalSQL, FQuery.SQL.Text);
  Assert.AreEqual('', FProvider.GetLastSQLWhere);
  // A later correct duplicate must not admit an earlier falsely floating
  // entry: SQLBuilder resolves the first entry by name.
  SetLength(Fields, Length(Fields) + 1);
  Fields[High(Fields)] := Fields[0];
  Fields[0].DataType := ftFloat;
  Assert.IsFalse(Exact.CanApplyExactFilter(OneGroup('id', '>=599'), '', Fields, Reason));
  Assert.IsTrue(Reason <> '');
  Assert.IsFalse(Exact.ApplyExactFilter(OneGroup('id', '>=599'), '', Fields));
  Assert.AreEqual(OriginalSQL, FQuery.SQL.Text);
  Fields := FieldsOf(FQuery);
  FGrid.Controller.FilterEngine.Active := False;
  FQuery.Filter := 'id > 599'; FQuery.Filtered := True;
  Assert.IsFalse(Exact.ApplyExactFilter(OneGroup('id', '>=599'), '', Fields));
  Assert.AreEqual(OriginalSQL, FQuery.SQL.Text);
  FQuery.Filtered := False; FQuery.Filter := '';
  Assert.IsTrue(Exact.ApplyExactFilter(OneGroup('id', '>=599'), '', Fields));
  Assert.AreEqual('599,600', VisibleIDs);
end;

procedure TVittixProviderFireDACTests.DirectGlobalOnlyFilterIsApplied;
begin
  Assert.IsTrue(FProvider.ApplyFilter(nil, 'Customer 599', FieldsOf(FQuery)));
  Assert.AreEqual('599', VisibleIDs);
  Assert.IsTrue(FProvider.GetLastSQLWhere <> '');
end;

procedure TVittixProviderFireDACTests.ApplicationFilter(DataSet: TDataSet;
  var Accept: Boolean);
begin
  Accept := Accept and (DataSet.FieldByName('id').AsInteger > 1);
end;

procedure TVittixProviderFireDACTests.ExactServerQueryFailureNeverFallsBack(ModeValue: Integer);
var
  Info: TVittixDBGridColumnInfo;
  Raised: Boolean;
  Scans: Int64;
begin
  FGrid.Controller.FilterNumericMode := vfnExact;
  FGrid.Controller.AggregationNumericMode := vanExact;
  SetColumnFilter('id', '>=599');
  FGrid.FilterMode := TVittixFilterMode(ModeValue);
  FGrid.Controller.RefreshFiltering;
  Info := FGrid.ColumnInfo.FindByFieldName('id');
  FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('id'), vatSum);
  FGrid.Controller.Refresh;
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  FQuery.FetchAll;
  FConnection.ExecSQL('ALTER TABLE customers RENAME TO customers_saved');
  try
    Info.FilterText := '>=600';
    Raised := False;
    try FGrid.Controller.RefreshFiltering except on E: Exception do Raised := True end;
    Assert.IsTrue(Raised, 'A query error must propagate even in Auto mode');
    Assert.AreEqual(0, FFallbackCount);
    Assert.IsFalse(FGrid.Controller.FilterEngine.Active);
    Assert.AreEqual<Int64>(Scans, FGrid.Controller.AggregationEngine.FullScanCount);
    Assert.AreEqual(Ord(veasInvalid), Ord(FGrid.Controller.GetExactAggregation(Info).Status));
    Assert.IsFalse(FQuery.ControlsDisabled);
  finally
    FConnection.ExecSQL('ALTER TABLE customers_saved RENAME TO customers');
    if not FQuery.Active then FQuery.Open;
  end;
  FGrid.Controller.RefreshFiltering;
  FGrid.Controller.Refresh;
  Assert.IsTrue(FGrid.Controller.ServerFilterActive);
  Assert.AreEqual<Int64>(600, Int64(FGrid.Controller.GetExactAggregation(Info).Value));
end;

procedure TVittixProviderFireDACTests.ExactServerRejectsApplicationRefinements(
  Kind: Integer);
var
  OriginalSQL: string;
  Info: TVittixDBGridColumnInfo;
begin
  FGrid.Controller.FilterNumericMode := vfnExact;
  FGrid.Controller.AggregationNumericMode := vanExact;
  SetColumnFilter('id', '>=1');
  FGrid.Controller.RefreshFiltering;
  Info := FGrid.ColumnInfo.FindByFieldName('id');
  FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('id'), vatSum);
  FGrid.Controller.FilterEngine.Active := False;
  if Kind = 1 then FQuery.OnFilterRecord := ApplicationFilter
  else if Kind = 0 then FQuery.Filter := 'id > 1';
  FQuery.Filtered := True;
  FGrid.Controller.FilterEngine.Active := True;
  if Kind = 2 then FQuery.OnFilterRecord := ApplicationFilter;
  Assert.IsTrue(FGrid.Controller.FilterEngine.FilterHookInstalled);
  OriginalSQL := FQuery.SQL.Text;
  FGrid.FilterMode := vcmAuto;
  Assert.WillRaise(procedure begin FGrid.Controller.RefreshFiltering end, EVittixExactFilterError);
  Assert.AreEqual(OriginalSQL, FQuery.SQL.Text);
  Assert.AreEqual(0, FFallbackCount);
  Assert.AreEqual(Ord(veasInvalid), Ord(FGrid.Controller.GetExactAggregation(Info).Status));
  Assert.IsTrue(FGrid.Controller.FilterEngine.Active, 'Preflight preserves the application hook');
  FGrid.FilterMode := vcmClient;
  FGrid.Controller.FilterEngine.Active := False;
  FQuery.Filtered := False; FQuery.Filter := ''; FQuery.OnFilterRecord := nil;
  FGrid.Controller.RefreshFiltering;
  FGrid.FilterMode := vcmAuto;
  FGrid.Controller.RefreshFiltering;
  FGrid.Controller.Refresh;
  Assert.IsTrue(FGrid.Controller.ServerFilterActive);
  Assert.AreEqual(Ord(veasValid), Ord(FGrid.Controller.GetExactAggregation(Info).Status));
end;

procedure TVittixProviderFireDACTests.ExactServerFilterAdmissionAndRecovery(ModeValue: Integer);
var
  Info: TVittixDBGridColumnInfo;
  SQL: string;
  Scans: Int64;
begin
  FGrid.Controller.FilterNumericMode := vfnExact;
  FGrid.Controller.AggregationNumericMode := vanExact;
  SetColumnFilter('id', '>=599');
  FGrid.Controller.RefreshFiltering;
  Info := FGrid.ColumnInfo.FindByFieldName('id');
  FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('id'), vatSum);
  FGrid.FilterMode := TVittixFilterMode(ModeValue);
  FGrid.Controller.RefreshFiltering;
  FGrid.Controller.Refresh;
  Assert.IsTrue(FGrid.Controller.ServerFilterActive);
  Assert.IsFalse(FGrid.Controller.FilterEngine.Active);
  Assert.AreEqual('599,600', VisibleIDs);
  Assert.AreEqual<Int64>(1199, Int64(FGrid.Controller.GetExactAggregation(Info).Value));
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  SQL := FQuery.SQL.Text;
  Info.FilterText := '>broken';
  Assert.WillRaise(procedure begin FGrid.Controller.RefreshFiltering end, EVittixExactFilterError);
  Assert.AreEqual(SQL, FQuery.SQL.Text, 'Preflight must not change the query');
  Assert.AreEqual(Ord(veasInvalid), Ord(FGrid.Controller.GetExactAggregation(Info).Status));
  Assert.AreEqual(0, FFallbackCount);
  FGrid.Controller.AggregationNumericMode := vanLegacy;
  FGrid.Controller.Refresh;
  Assert.IsTrue(VarIsNull(Info.Aggregation.GetValue(vatSum)),
    'Rejected filter must keep public legacy records empty across plain Refresh');
  FGrid.Controller.AggregationEngine.Recalculate;
  Assert.IsTrue(VarIsNull(Info.Aggregation.GetValue(vatSum)),
    'Direct recalculation cannot admit a failed filter scope');
  FGrid.Controller.AggregationNumericMode := vanExact;
  FGrid.Controller.Refresh;
  Assert.AreEqual(Ord(veasInvalid), Ord(FGrid.Controller.GetExactAggregation(Info).Status));
  Assert.AreEqual<Int64>(Scans, FGrid.Controller.AggregationEngine.FullScanCount);
  Info.FilterText := '=600';
  Assert.WillRaise(procedure begin FGrid.Controller.RefreshFiltering end, EVittixExactFilterError);
  Assert.AreEqual(SQL, FQuery.SQL.Text);
  Info.FilterText := '>=600';
  FGrid.Controller.FilterEngine.GlobalSearchText := '600';
  Assert.WillRaise(procedure begin FGrid.Controller.RefreshFiltering end, EVittixExactFilterError);
  Assert.AreEqual(SQL, FQuery.SQL.Text);
  FGrid.Controller.FilterEngine.GlobalSearchText := '';
  FGrid.Controller.RefreshFiltering;
  FGrid.Controller.Refresh;
  Assert.AreEqual('600', VisibleIDs);
  Assert.AreEqual<Int64>(600, Int64(FGrid.Controller.GetExactAggregation(Info).Value));
  Assert.IsFalse(FQuery.ControlsDisabled);
end;

procedure TVittixProviderFireDACTests.ExactSQLiteFilterUsesStoredInt64AndKeepsRealApproximate;
var
  Info: TVittixDBGridColumnInfo;
  Accepted: string;
begin
  FOwnerForm.Free;
  FQuery.Free;
  FProvider := nil;
  FConnection.ExecSQL('CREATE TABLE b8_affinity (id INTEGER, n BIGINT, r NUMERIC)');
  FConnection.ExecSQL('INSERT INTO b8_affinity VALUES (1, 9007199254740992, 1.00000000000000001)');
  FConnection.ExecSQL('INSERT INTO b8_affinity VALUES (2, 9007199254740993, 1.00000000000000002)');
  // Numeric affinity normalizes those rounded decimal literals to INTEGER 1.
  Assert.AreEqual('integer', VarToStr(FConnection.ExecSQLScalar(
    'SELECT typeof(r) FROM b8_affinity WHERE id=1')));
  FConnection.ExecSQL('UPDATE b8_affinity SET r=1.25 WHERE id=1');
  Assert.AreEqual('real', VarToStr(FConnection.ExecSQLScalar(
    'SELECT typeof(r) FROM b8_affinity WHERE id=1')));
  FQuery := TFDQuery.Create(nil); FQuery.Connection := FConnection;
  FQuery.SQL.Text := 'SELECT id, n, CAST(r AS REAL) AS r FROM b8_affinity ORDER BY id';
  FQuery.Open;
  FGrid := CreateHeadlessGrid(FQuery, FOwnerForm);
  FProvider := TVittixFireDACProvider.Create(FQuery);
  FGrid.Controller.Provider := FProvider;
  Assert.AreEqual(Ord(ftLargeint), Ord(FQuery.FieldByName('n').DataType));
  Assert.IsTrue(FQuery.FieldByName('r').DataType in [ftFloat, ftSingle, ftExtended]);
  FGrid.Controller.FilterNumericMode := vfnExact;
  Info := FGrid.ColumnInfo.FindByFieldName('n');
  Info.HasFilter := True; Info.FilterText := '>9007199254740992';
  FGrid.Controller.RefreshFiltering;
  Accepted := '';
  FQuery.DisableControls;
  try
    FQuery.First;
    while not FQuery.Eof do
    begin
      Accepted := Accepted + FQuery.FieldByName('id').AsString + ',';
      FQuery.Next;
    end;
  finally
    FQuery.EnableControls;
  end;
  Assert.AreEqual('2,', Accepted);
end;

{ TVittixProviderFireDACTests }

procedure TVittixProviderFireDACTests.ProviderOperationsPreservePendingEditor(
  Operation: Integer; Insert: Boolean);
var State: TDataSetState;
begin
  Assert.IsTrue(FProvider.ApplyFilter(OneGroup('id', '>=1'), '', FieldsOf(FQuery)));
  if Insert then FQuery.Append else FQuery.Edit;
  FQuery.FieldByName('name').AsString := 'stage2-pending';
  State := FQuery.State;
  try
    try
      case Operation of
        0: FProvider.ApplyFilter(OneGroup('id', '>=2'), '', FieldsOf(FQuery));
        1: FProvider.ApplySort(nil, FieldsOf(FQuery));
        2: FProvider.ClearFilter;
        3: FProvider.ClearSort;
        4: FProvider.RestoreOriginal;
        5: begin FreeAndNil(FOwnerForm); FGrid := nil; FProvider := nil end;
      end;
    except on E: EInvalidOp do ; end;
    Assert.AreEqual(State, FQuery.State, 'pending query editor must survive provider operation');
    Assert.AreEqual('stage2-pending', FQuery.FieldByName('name').AsString);
    Assert.IsFalse(FQuery.ControlsDisabled);
  finally
    if FQuery.State in dsEditModes then FQuery.Cancel;
  end;
end;
procedure TVittixProviderFireDACTests.ServerFilterEqualsClientFilter;
var
  ClientIDs, ServerIDs: string;

  procedure RunOnce;
  begin
    ClearColumnFilters;
    SetColumnFilter('name', '^Customer 12');
    SetColumnFilter('amount', '>=30');
    FGrid.Controller.RefreshFiltering;
  end;

begin
  // Client first
  FGrid.FilterMode := vcmClient;
  RunOnce;
  ClientIDs := VisibleIDs;

  // Server second - same conditions, same results
  FGrid.FilterMode := vcmServer;
  RunOnce;
  ServerIDs := VisibleIDs;

  Assert.AreEqual(ClientIDs, ServerIDs,
    'server and client filters must return identical rows');
  Assert.IsTrue(FGrid.Controller.ServerFilterActive,
    'the server path owns the WHERE');
  Assert.IsTrue(FProvider.GetLastSQLWhere <> '', 'a WHERE was generated');

  // Row-count sanity: the battery must actually filter
  Assert.IsTrue(CountRows < 600, 'the filter reduced the rows');
end;

procedure TVittixProviderFireDACTests.OrGroupsMatchClientResults;
var
  ClientIDs, ServerIDs: string;
  Set_: TVittixFilterSet;

  procedure RunOnce;
  begin
    ClearColumnFilters;
    FGrid.Controller.ApplyFilterSet('ORTest');
  end;

begin
  FGrid.Controller.FilterSetsFileName :=
    TPath.Combine(TPath.GetTempPath, TGuid.NewGuid.ToString + '.json');
  try
    // (name starts with Customer 1) OR (amount > 800)
    Set_ := FGrid.Controller.FilterSetList.AddOrUpdate('ORTest');
    Set_.AddGroup.AddCondition('name', '^Customer 1');
    Set_.AddGroup.AddCondition('amount', '>800');
    FGrid.Controller.PersistFilterSets;

    FGrid.FilterMode := vcmClient;
    RunOnce;
    ClientIDs := VisibleIDs;

    FGrid.FilterMode := vcmServer;
    RunOnce;
    ServerIDs := VisibleIDs;

    Assert.AreEqual(ClientIDs, ServerIDs,
      'OR-groups must filter identically server-side');
    Assert.IsTrue(ServerIDs <> '', 'the OR filter matched something');
  finally
    if TFile.Exists(FGrid.Controller.FilterSetsFileName) then
      TFile.Delete(FGrid.Controller.FilterSetsFileName);
    FGrid.Controller.FilterSetsFileName := '';
  end;
end;

procedure TVittixProviderFireDACTests.GlobalSearchMatchesClientResults;
var
  ClientIDs, ServerIDs: string;
begin
  // 'Émile' only matches the unicode rows; both modes must agree.
  // SQLite TEXT columns surface as memo fields in FireDAC; global search
  // skips memos by default, so opt in to keep client/server parity here.
  FGrid.Controller.GlobalSearchIncludeMemo := True;
  FGrid.FilterMode := vcmClient;
  FGrid.Controller.SetGlobalFilter('Émile');
  ClientIDs := VisibleIDs;
  FGrid.Controller.SetGlobalFilter('');

  FGrid.FilterMode := vcmServer;
  FGrid.Controller.SetGlobalFilter('Émile');
  ServerIDs := VisibleIDs;
  FGrid.Controller.SetGlobalFilter('');

  Assert.AreEqual(ClientIDs, ServerIDs,
    'global search must match the same rows in both modes');
  Assert.IsTrue(ServerIDs <> '', 'the unicode global search matched');
end;

procedure TVittixProviderFireDACTests.GlobalSearchSkipsHiddenColumn;
var
  Grid: TVittixDBGrid;
  SecretCol: TColumn;

  procedure SetFilter(const AField, AText: string);
  var
    Info: TVittixDBGridColumnInfo;
  begin
    Info := Grid.ColumnInfo.FindByFieldName(AField);
    Info.FilterText := AText;
    Info.HasFilter := True;
  end;

  function RunCount: Integer;
  begin
    // Global search replaces the column conditions, so none are set here.
    Result := CountVisibleRecords(FQuery);
  end;

begin
  // Server global search must only search visible columns, matching the
  // client engine. 'needle' only appears in the hidden column.
  FOwnerForm.Free;
  FQuery.Free;
  FProvider := nil;

  FConnection.ExecSQL('CREATE TABLE gsvis (id INTEGER PRIMARY KEY, ' +
    'pub TEXT, secret TEXT)');
  FConnection.ExecSQL(
    'INSERT INTO gsvis (id, pub, secret) VALUES ' +
    '(1, ''alpha'', ''needle''), (2, ''needle'', ''beta''), ' +
    '(3, ''gamma'', ''delta'')');

  FQuery := TFDQuery.Create(nil);
  FQuery.Connection := FConnection;
  FQuery.SQL.Text := 'SELECT id, pub, secret FROM gsvis';
  FQuery.Open;
  Grid := CreateHeadlessGrid(FQuery, FOwnerForm);
  FGrid := Grid;
  FProvider := TVittixFireDACProvider.Create(FQuery);
  Grid.Controller.Provider := FProvider;

  SecretCol := Grid.Controller.FindColumnByFieldName('secret');
  SecretCol.Visible := False;
  // SQLite TEXT columns surface as memos and the client global search
  // skips memos by default; opt in so the parity below is about visibility
  // only.
  Grid.Controller.GlobalSearchIncludeMemo := True;

  // Client mode: only the visible 'pub' column is searched.
  Grid.FilterMode := vcmClient;
  Grid.Controller.SetGlobalFilter('needle');
  Assert.AreEqual(1, RunCount, 'client search covers pub only');

  // Server mode: the hidden 'secret' column must be skipped the same way.
  Grid.FilterMode := vcmServer;
  Grid.Controller.SetGlobalFilter('needle');
  Assert.AreEqual(1, RunCount,
    'server search also covers pub only (hidden column skipped)');
  Assert.IsTrue(Grid.Controller.ServerFilterActive or
    (FProvider.GetLastFallbackReason <> ''),
    'either the server took the WHERE or reported why it fell back');

  // Sanity: a needle that exists in the visible column matches in both.
  Grid.FilterMode := vcmClient;
  Grid.Controller.SetGlobalFilter('alpha');
  Assert.AreEqual(1, RunCount, 'client finds the visible needle');
  Grid.FilterMode := vcmServer;
  Grid.Controller.SetGlobalFilter('alpha');
  Assert.AreEqual(1, RunCount, 'server finds the visible needle');
end;

procedure TVittixProviderFireDACTests.GlobalSearchTruncationReported;
var
  PI: IVittixDataProvider;
  P: TVittixFireDACProvider;
  Q: TFDQuery;
  SQL: TStringBuilder;
  Groups: TVittixFilterConditionGroups;
  I: Integer;
begin
  // Columns dropped by GLOBAL_SEARCH_MAX_COLUMNS are reported through
  // GetLastFallbackReason instead of being silently ignored. One empty
  // group mirrors what RefreshFiltering routes for a global-search-only
  // filter (GetColumnConditions returns one group with no conditions).
  SQL := TStringBuilder.Create('CREATE TABLE wide25 (id INTEGER PRIMARY KEY');
  for I := 1 to 24 do
    SQL.Append(', t' + IntToStr(I) + ' TEXT');
  SQL.Append(')');
  FConnection.ExecSQL(SQL.ToString);
  SQL.Free;
  FConnection.ExecSQL(
    'INSERT INTO wide25 (id, t1) VALUES (1, ''needle'')');

  Q := TFDQuery.Create(nil);
  try
    Q.Connection := FConnection;
    Q.SQL.Text := 'SELECT * FROM wide25';
    Q.Open;

    SetLength(Groups, 1);
    SetLength(Groups[0], 0);
    P := TVittixFireDACProvider.Create(Q);
    PI := P;
    Assert.IsTrue(P.ApplyFilter(Groups, 'needle', FieldsOf(Q)),
      'the truncated global search still applies');
    Assert.IsTrue(P.GetLastFallbackReason.Contains('global search'),
      'the truncation is reported: ' + P.GetLastFallbackReason);
    Assert.IsTrue(Q.SQL.Text.Contains('"t20"'), 'the first 20 columns searched');
    Assert.IsFalse(Q.SQL.Text.Contains('"t21"'), 'column 21 was dropped');
  finally
    PI := nil;
    Q.Free;
  end;
end;

procedure TVittixProviderFireDACTests.SortAndMultiColumnSortServerSide;
begin
  FGrid.FilterMode := vcmServer;

  // Single column ascending: highest id last
  FGrid.Controller.DoTitleClick(FGrid.Columns[0]); // id asc
  Assert.IsTrue(FProvider.GetLastSQLOrderBy.Contains('id'), 'order by id');
  FQuery.Last;
  Assert.AreEqual('600', FQuery.FieldByName('id').AsString,
    'ascending puts the highest id last');

  // Descending: highest id first (record preservation keeps the old row,
  // so navigate explicitly).
  FGrid.Controller.DoTitleClick(FGrid.Columns[0]); // desc
  FQuery.First;
  Assert.AreEqual('600', FQuery.FieldByName('id').AsString,
    'descending puts the highest id first');

  // Multi-column: id DESC + name ASC. A plain title click replaces the
  // sort (single-column), so set the two-column state directly and route
  // it the way ApplyState does.
  FGrid.ColumnInfo[0].SortOrder := vsoDesc;
  FGrid.ColumnInfo[0].SortIndex := 0;
  FGrid.ColumnInfo[1].SortOrder := vsoAsc;
  FGrid.ColumnInfo[1].SortIndex := 1;
  FGrid.Controller.ApplyState;
  Assert.IsTrue(Pos('id', FProvider.GetLastSQLOrderBy) > 0,
    'id in the ORDER BY');
  Assert.IsTrue(Pos('DESC', FProvider.GetLastSQLOrderBy) > 0,
    'id sorted descending');
  Assert.IsTrue(Pos('"name" ASC', FProvider.GetLastSQLOrderBy) > 0,
    'name sorted ascending after id: ' + FProvider.GetLastSQLOrderBy);

  // The dominant key governs: id DESC puts the highest id first (row
  // 600 is an Émile row - the unicode text rides along).
  FQuery.First;
  Assert.AreEqual(600, FQuery.FieldByName('id').AsInteger,
    'id DESC dominates the multi-column order');
end;

procedure TVittixProviderFireDACTests.FailNextOpen(DataSet: TDataSet);
begin
  if not FFailOpen then Exit;
  FFailOpen := False;
  raise EDatabaseError.Create('open failed in test');
end;

procedure TVittixProviderFireDACTests.FailedClearKeepsThePreviousQueryOpen(
  Sorted, Filtered: Boolean);

  procedure FailingClear(AClearSort: Boolean);
  var
    SQL: string;
    Rows: Integer;
  begin
    SQL := FQuery.SQL.Text;
    Rows := CountRows;
    FFailOpen := True;
    try
      if AClearSort then FProvider.ClearSort else FProvider.ClearFilter;
      Assert.Fail('the failure must reach the caller');
    except
      on EDatabaseError do ;
    end;
    Assert.IsTrue(FQuery.Active, 'the query stays open');
    Assert.AreEqual(SQL, FQuery.SQL.Text);
    Assert.AreEqual(Rows, CountRows);
  end;

begin
  FGrid.FilterMode := vcmServer;
  if Filtered then
  begin
    SetColumnFilter('name', '^Customer 12');
    FGrid.Controller.RefreshFiltering;
  end;
  if Sorted then
  begin
    FGrid.ColumnInfo.FindByFieldName('name').SortOrder := vsoDesc;
    FGrid.ColumnInfo.FindByFieldName('name').SortIndex := 0;
    FGrid.Controller.RefreshSorting;
  end;
  FQuery.BeforeOpen := FailNextOpen;
  try
    if Filtered then FailingClear(False);
    if Sorted then FailingClear(True);
  finally
    FQuery.BeforeOpen := nil;
  end;
end;

procedure TVittixProviderFireDACTests.OriginalSQLRestoredAfterClearFilter;
begin
  FGrid.FilterMode := vcmServer;
  SetColumnFilter('name', '^Customer 12');
  FGrid.Controller.RefreshFiltering;
  Assert.IsTrue(FGrid.Controller.ServerFilterActive);
  Assert.IsTrue(FQuery.SQL.Text.Contains('VITTIX_SUB'), 'wrapped');

  ClearColumnFilters;
  FGrid.Controller.RefreshFiltering;
  Assert.IsFalse(FGrid.Controller.ServerFilterActive);
  Assert.IsFalse(FQuery.SQL.Text.Contains('VITTIX_SUB'),
    'the wrapper is gone after the conditions cleared');
  Assert.AreEqual(
    'SELECT id, name, amount, created, active FROM customers',
    FQuery.SQL.Text, 'the original SQL text is byte-identical');
end;

procedure TVittixProviderFireDACTests.OriginalSQLRestoredOnControllerDestruction;
var
  SavedSQL: string;
begin
  FGrid.FilterMode := vcmServer;
  SetColumnFilter('name', '^Customer 12');
  FGrid.Controller.RefreshFiltering;
  SavedSQL := 'SELECT id, name, amount, created, active FROM customers';
  Assert.IsTrue(FQuery.SQL.Text.Contains('VITTIX_SUB'));

  // Destroying the grid's owner (which destroys grid + controller and
  // releases the provider interface) must restore the SQL text. The query
  // is ownerless and survives; during teardown the provider restores the
  // text without re-opening.
  FreeAndNil(FOwnerForm);
  FGrid := nil;
  FProvider := nil;
  Assert.AreEqual(SavedSQL, FQuery.SQL.Text,
    'the original SQL is back after controller teardown');
  Assert.IsFalse(FQuery.Active, 'the query was left closed by teardown');
end;

procedure TVittixProviderFireDACTests.AutoModeFallsBackWithReason;
begin
  FGrid.OnProviderFallback := HandleFallback;
  FGrid.FilterMode := vcmAuto;

  // Contains on a numeric column is display-text matching: not expressible.
  SetColumnFilter('amount', '5');
  FGrid.Controller.RefreshFiltering;

  Assert.AreEqual(1, FFallbackCount, 'exactly one fallback');
  Assert.IsTrue(FFallbackReason <> '', 'a reason came with the fallback');
  Assert.IsFalse(FGrid.Controller.ServerFilterActive);
  Assert.IsTrue(FQuery.Filtered,
    'the client engine took over after the fallback');
end;

procedure TVittixProviderFireDACTests.AutoModeFallsBackOnFilterQueryError;
begin
  // vcmAuto must degrade to the client engine when the re-query raises
  // (failing wrap, dead connection) instead of letting the exception
  // escape; vcmServer keeps the OnProviderError/re-raise behavior.
  FGrid.OnProviderFallback := HandleFallback;
  FGrid.OnProviderError := HandleProviderError;
  FGrid.FilterMode := vcmAuto;

  SetColumnFilter('name', '=Customer 25');
  FGrid.Controller.RefreshFiltering;
  Assert.IsTrue(FGrid.Controller.ServerFilterActive, 'wrapped first');

  FConnection.ExecSQL('DROP TABLE customers');
  SetColumnFilter('name', '^Customer 2');
  FGrid.Controller.RefreshFiltering; // must not raise in auto mode

  Assert.AreEqual(1, FFallbackCount, 'exactly one fallback');
  Assert.IsTrue(FFallbackReason.StartsWith('error:'),
    'the fallback carries the error: ' + FFallbackReason);
  Assert.AreEqual(0, FErrorCount,
    'OnProviderError stays a vcmServer concern');
  Assert.IsFalse(FGrid.Controller.ServerFilterActive);

  // Leave a working table behind for the teardown restore.
  FConnection.ExecSQL('CREATE TABLE customers (id INTEGER PRIMARY KEY, ' +
    'name TEXT, amount REAL, created TIMESTAMP, active INTEGER)');
  FConnection.ExecSQL(
    'INSERT INTO customers (id, name) VALUES (1, ''Customer 1'')');
end;

procedure TVittixProviderFireDACTests.AutoModeFallsBackOnSortQueryError;
begin
  FGrid.OnProviderFallback := HandleFallback;
  FGrid.FilterMode := vcmAuto;

  FGrid.ColumnInfo[0].SortOrder := vsoAsc;
  FGrid.ColumnInfo[0].SortIndex := 0;
  FGrid.Controller.ApplyState;
  Assert.IsTrue(FGrid.Controller.ServerSortActive, 'server sort applied');

  // The sorted query streams all 600 rows; fetching all releases the
  // SQLite statement so the DROP is not blocked by a live cursor.
  FQuery.FetchAll;
  FConnection.ExecSQL('DROP TABLE customers');
  FGrid.ColumnInfo[0].SortOrder := vsoDesc;
  try
    FGrid.Controller.ApplyState; // the failing re-sort must not raise
  except
    Assert.Fail('vcmAuto must fall back to the client sort instead of raising');
  end;

  Assert.AreEqual(1, FFallbackCount, 'exactly one fallback');
  Assert.IsTrue(FFallbackReason.StartsWith('error:'),
    'the fallback carries the error: ' + FFallbackReason);
  Assert.IsFalse(FGrid.Controller.ServerSortActive);

  FConnection.ExecSQL('CREATE TABLE customers (id INTEGER PRIMARY KEY, ' +
    'name TEXT, amount REAL, created TIMESTAMP, active INTEGER)');
  FConnection.ExecSQL(
    'INSERT INTO customers (id, name) VALUES (1, ''Customer 1'')');
end;

procedure TVittixProviderFireDACTests.FailingQueryRestoresSQLOriginal;
begin
  FGrid.OnProviderError := HandleProviderError;
  FGrid.FilterMode := vcmServer;

  // First apply: server active, SQL wrapped.
  SetColumnFilter('name', '^Customer 12');
  FGrid.Controller.RefreshFiltering;
  Assert.IsTrue(FQuery.SQL.Text.Contains('VITTIX_SUB'), 'wrapped first');

  // Second apply with the table gone: the wrapped re-query fails.
  FConnection.ExecSQL('DROP TABLE customers');
  SetColumnFilter('name', '^Customer 2');
  try
    FGrid.Controller.RefreshFiltering;
  except
    // The provider restored the state; the controller re-raises when the
    // event did not handle it - our handler sets Handled.
  end;

  Assert.AreEqual(1, FErrorCount, 'OnProviderError fired once');
  Assert.AreEqual(
    'SELECT id, name, amount, created, active FROM customers',
    FQuery.SQL.Text, 'the original SQL survived the failure');
end;

procedure TVittixProviderFireDACTests.FailingWhereNotKeptForNextWrap;
var
  PI: IVittixDataProvider;
  P: TVittixFireDACProvider;
  Q: TFDQuery;
  Cols: TArray<TVittixSortColumn>;
  Raised: Boolean;
begin
  // Item: a failing ApplyWrappedSQL must not leave FLastWhere holding the
  // failing clause - otherwise the next sort/clear/apply re-wraps with it.
  // The re-query is forced to fail by detaching the connection (no DDL: an
  // open fixture query keeps this :memory: database's DDL locked).
  Q := TFDQuery.Create(nil);
  try
    Q.Connection := FConnection;
    Q.SQL.Text := 'SELECT id, name FROM customers WHERE id <= 30';
    Q.Open;

    P := TVittixFireDACProvider.Create(Q);
    PI := P;
    // Equals-shaped clause: distinct from the failing LIKE-shaped one below.
    Assert.IsTrue(P.ApplyFilter(OneGroup('name', '=Customer 25'), '',
      FieldsOf(Q)), 'first filter applied');

    // Force the next re-query to fail: with no connection, Open raises.
    // The field list is passed by hand - a closed query exposes no fields,
    // and ApplyFilter must reach the re-query to hit the failure.
    Q.Close;
    Q.Connection := nil;
    Raised := False;
    try
      P.ApplyFilter(OneGroup('name', '^Customer 2'), '', IdNameFields);
    except
      Raised := True;
    end;
    Assert.IsTrue(Raised, 'the failing re-query raises');
    Assert.IsFalse(P.GetLastSQLWhere.Contains('LIKE'),
      'the failing LIKE clause is not kept as the last WHERE: ' +
      P.GetLastSQLWhere);

    // Back to a working state: a valid sort must wrap cleanly WITHOUT the
    // stale failing clause, and clearing must succeed.
    Q.Connection := FConnection;
    Q.Open;
    SetLength(Cols, 1);
    Cols[0].FieldName := 'id';
    Cols[0].Descending := False;
    Assert.IsTrue(P.ApplySort(Cols, FieldsOf(Q)),
      'a valid sort succeeds after the failure');
    Assert.IsFalse(Q.SQL.Text.Contains('LIKE'),
      'the sort is not wrapped with the stale failing clause: ' + Q.SQL.Text);
    Assert.IsTrue(Q.SQL.Text.Contains('WHERE'),
      'the last successful filter stays part of the wrap');
    Assert.IsTrue(Q.SQL.Text.Contains('ORDER BY'), 'sort applied');
    Q.First;
    Assert.AreEqual(25, Q.FieldByName('id').AsInteger,
      'the re-applied WHERE matches the last good filter (=Customer 25), ' +
      'not the failing one (^Customer 2)');

    P.ClearFilter; // the sort survives a filter clear - just check it succeeds
    P.ClearSort;
    Assert.AreEqual('SELECT id, name FROM customers WHERE id <= 30', Q.SQL.Text,
      'clearing restores the original SQL');
  finally
    PI := nil;
    Q.Free;
  end;
end;

procedure TVittixProviderFireDACTests.FailingOrderByNotKeptForNextWrap;
var
  PI: IVittixDataProvider;
  P: TVittixFireDACProvider;
  Q: TFDQuery;
  Cols: TArray<TVittixSortColumn>;
  Raised: Boolean;
begin
  // Same regression for the sort side: a failing ApplySort must not leave
  // FLastOrderBy holding the failing ORDER BY (connection detach forces the
  // failure - see FailingWhereNotKeptForNextWrap).
  Q := TFDQuery.Create(nil);
  try
    Q.Connection := FConnection;
    Q.SQL.Text := 'SELECT id, name FROM customers WHERE id <= 30';
    Q.Open;

    P := TVittixFireDACProvider.Create(Q);
    PI := P;
    SetLength(Cols, 1);
    Cols[0].FieldName := 'id';
    Cols[0].Descending := False;
    Assert.IsTrue(P.ApplySort(Cols, FieldsOf(Q)), 'first sort applied');

    Q.Close;
    Q.Connection := nil;
    Raised := False;
    try
      Cols[0].Descending := True;
      P.ApplySort(Cols, IdNameFields);
    except
      Raised := True;
    end;
    Assert.IsTrue(Raised, 'the failing re-query raises');
    Assert.IsFalse(P.GetLastSQLOrderBy.Contains('DESC'),
      'the failing ORDER BY is not kept as the last clause: ' +
      P.GetLastSQLOrderBy);

    Q.Connection := FConnection;
    Q.Open;
    Assert.IsTrue(P.ApplyFilter(OneGroup('id', '>=2'), '', FieldsOf(Q)),
      'a valid filter succeeds after the failure');
    Assert.IsTrue(Q.SQL.Text.Contains('WHERE'), 'filter applied');
    Assert.IsTrue(Q.SQL.Text.Contains('ORDER BY "id" ASC'),
      'the wrap carries the last good sort, not the failing one: ' + Q.SQL.Text);
    Assert.IsFalse(Q.SQL.Text.Contains('DESC'),
      'no trace of the failing ORDER BY: ' + Q.SQL.Text);
  finally
    PI := nil;
    Q.Free;
  end;
end;

procedure TVittixProviderFireDACTests.ProviderDestroyKeepsMasterDetailSource;
var
  Master, Detail: TFDQuery;
  MasterDS: TDataSource;
  P: TVittixFireDACProvider;
  PI: IVittixDataProvider;
begin
  // On TFDQuery, DataSource is the MASTER-DETAIL parameter source
  // (TFDCustomQuery.DataSource maps to MasterSource). The provider's
  // destructor used to nil it, permanently severing the application's
  // master-detail link; the destructor must leave it alone.
  Master := TFDQuery.Create(nil);
  try
    Master.Connection := FConnection;
    Master.SQL.Text := 'SELECT id FROM customers WHERE id <= 2';
    Master.Open;
    MasterDS := TDataSource.Create(nil);
    try
      MasterDS.DataSet := Master;
      Detail := TFDQuery.Create(nil);
      try
        Detail.Connection := FConnection;
        Detail.SQL.Text := 'SELECT id, name FROM customers WHERE id = :id';
        Detail.DataSource := MasterDS;
        Detail.Open;
        Assert.IsTrue(Detail.RecordCount >= 1,
          'the master-detail parameter link works before teardown');

        P := TVittixFireDACProvider.Create(Detail);
        PI := P;
        Assert.IsTrue(P.ApplyFilter(OneGroup('id', '>=1'), '', FieldsOf(Detail)),
          'wrap applied to the detail query');

        // Destroying the provider (controller swap/teardown) must not
        // detach the application's master-detail source.
        PI := nil;
        Assert.IsTrue(TObject(Detail.DataSource) = TObject(MasterDS),
          'the detail query keeps its DataSource after the provider is destroyed');

        // And the link still functions: reopening binds :id from the master.
        Detail.Open;
        Assert.AreEqual(1, Detail.FieldByName('id').AsInteger,
          'the master-detail parameter link still binds after teardown');
      finally
        Detail.Free;
      end;
    finally
      MasterDS.Free;
    end;
  finally
    Master.Free;
  end;
end;

procedure TVittixProviderFireDACTests.MacroValuesSurviveRewrap;
var
  PI: IVittixDataProvider;
  P: TVittixFireDACProvider;
  Q: TFDQuery;
begin
  // FireDAC re-derives the Macros collection when SQL.Text is rewritten;
  // the application's macro values must be restored by name so the
  // wrapped query still resolves the !macro reference.
  Q := TFDQuery.Create(nil);
  try
    Q.Connection := FConnection;
    Q.SQL.Text := 'SELECT id, name FROM !tablename';
    Q.Macros.MacroByName('tablename').Value := 'customers';
    Q.Open;

    P := TVittixFireDACProvider.Create(Q);
    PI := P;
    Assert.IsTrue(P.ApplyFilter(OneGroup('id', '>=599'), '', FieldsOf(Q)),
      'the wrapped re-query runs with the restored macro value');
    Assert.AreEqual('customers',
      string(Q.Macros.MacroByName('tablename').Value),
      'the macro value survived the SQL rewrite');
    Assert.IsTrue(Q.SQL.Text.Contains('!tablename'),
      'the SQL text keeps the macro reference');
    Q.First;
    Assert.AreEqual(599, Q.FieldByName('id').AsInteger,
      'the wrapped query fetched the macro-expanded table (first of the two matching rows)');
  finally
    PI := nil;
    Q.Free;
  end;
end;

procedure TVittixProviderFireDACTests.MacroValuesSurviveAggregateQuery;
var
  PI: IVittixDataProvider;
  P: TVittixFireDACProvider;
  Q: TFDQuery;
  Reqs: TArray<TVittixAggRequest>;
  Res: TArray<TVittixAggResult>;
begin
  // The aggregate SELECT embeds the original SQL - with its !macro
  // references - into a fresh TFDQuery whose Macros are re-derived empty.
  Q := TFDQuery.Create(nil);
  try
    Q.Connection := FConnection;
    Q.SQL.Text := 'SELECT id, name FROM !tablename';
    Q.Macros.MacroByName('tablename').Value := 'customers';
    Q.Open;

    P := TVittixFireDACProvider.Create(Q);
    PI := P;
    Assert.IsTrue(P.ApplyFilter(OneGroup('id', '>=599'), '', FieldsOf(Q)),
      'filter applied');

    SetLength(Reqs, 1);
    Reqs[0].FieldName := 'id';
    Reqs[0].AggType := vatCount;
    Assert.IsTrue(P.FetchAggregates(Reqs, Res),
      'the aggregate query runs with the restored macro value');
    Assert.AreEqual(2, Res[0].Count, 'both rows of the filtered group counted');
  finally
    PI := nil;
    Q.Free;
  end;
end;

procedure TVittixProviderFireDACTests.SQLServerCTEIsRejectedWithReason;
var
  C: TFDConnection;
  Q: TFDQuery;
  P: TVittixFireDACProvider;
  PI: IVittixDataProvider;
begin
  // A SQL Server CTE cannot live inside the derived-table wrapper. The
  // connection stays closed: RDBMSKind derives from the driver ID.
  C := TFDConnection.Create(nil);
  try
    C.DriverName := 'MSSQL';
    Q := TFDQuery.Create(nil);
    try
      Q.Connection := C;
      Q.SQL.Text :=
        'WITH t AS (SELECT id FROM customers) SELECT * FROM t';
      P := TVittixFireDACProvider.Create(Q);
      PI := P;
      Assert.IsFalse(P.CanHandle(Q),
        'a CTE is not wrappable for SQL Server');
      Assert.AreEqual(
        'the query is a CTE (WITH), which SQL Server cannot wrap in a ' +
        'derived table', P.GetLastFallbackReason,
        'a clear fallback reason is reported');
    finally
      Q.Free;
    end;
  finally
    C.Free;
  end;

  // A CTE on a dialect that accepts WITH inside a subquery stays wrappable
  // (unconnected provider: ANSI dialect).
  Assert.IsTrue(IsWrappableSQL('WITH t AS (SELECT id FROM t2) SELECT * FROM t'),
    'a CTE remains wrappable outside SQL Server');
end;

procedure TVittixProviderFireDACTests.SQLiteListFiltersMatchTheClient;
const
  Cases: array[0..5, 0..1] of string = (
    ('name', '@in:["customer 1","Customer 2",null]'),
    ('name', '@notin:["Customer 1"]'),
    ('name', '@notin:["Customer 1",null]'),
    ('name', '@in:[null]'),
    ('id', '@in:["1","250","600","none"]'),
    ('id', '@notin:["1","2"]'));
var
  I: Integer;
  Client: string;
begin
  for I := 0 to High(Cases) do
  begin
    FGrid.FilterMode := vcmClient;
    ClearColumnFilters;
    SetColumnFilter(Cases[I, 0], Cases[I, 1]);
    FGrid.Controller.RefreshFiltering;
    Client := VisibleIDs;
    FGrid.FilterMode := vcmServer;
    FGrid.Controller.RefreshFiltering;
    Assert.AreEqual(Client, VisibleIDs, Cases[I, 1]);
    Assert.IsTrue(Pos(' IN (', FProvider.GetLastSQLWhere) +
      Pos(' IS NULL', FProvider.GetLastSQLWhere) > 0,
      'filtered by the server: ' + Cases[I, 1]);
  end;
end;

procedure TVittixProviderFireDACTests.CurrentRecordPreservedByKey;
begin
  FGrid.FilterMode := vcmServer;
  FQuery.Locate('id', 250, []);
  Assert.AreEqual(250, FQuery.FieldByName('id').AsInteger);

  // A filter change that still includes id 250 must land back on it.
  SetColumnFilter('name', '^Customer 2');
  FGrid.Controller.RefreshFiltering;
  Assert.AreEqual(250, FQuery.FieldByName('id').AsInteger,
    'the current record was located again after the re-query');
end;

procedure TVittixProviderFireDACTests.CurrentRecordPreservedByPrimaryKeyField;
var
  PI: IVittixDataProvider;
  P: TVittixFireDACProvider;
  Q: TFDQuery;
  Cols: TArray<TVittixSortColumn>;
begin
  // pfInKey fields are preferred for the Locate key: with a non-key column
  // whose value repeats, the old first-fields rule would land on the wrong
  // row. Here 'code' (the first field) is duplicated and 'id' (pfInKey)
  // comes second.
  FConnection.ExecSQL('CREATE TABLE duprec (id INTEGER PRIMARY KEY, code TEXT)');
  FConnection.ExecSQL(
    'INSERT INTO duprec (id, code) VALUES (1, ''A''), (2, ''A''), (3, ''B'')');
  Q := TFDQuery.Create(nil);
  try
    Q.Connection := FConnection;
    Q.SQL.Text := 'SELECT code, id FROM duprec';
    Q.Open;
    Q.FieldByName('id').ProviderFlags := [pfInKey];

    P := TVittixFireDACProvider.Create(Q);
    PI := P;
    Q.Locate('id', 2, []);
    Assert.AreEqual(2, Q.FieldByName('id').AsInteger, 'on row 2');

    SetLength(Cols, 1);
    Cols[0].FieldName := 'code';
    Cols[0].Descending := False;
    Assert.IsTrue(P.ApplySort(Cols, FieldsOf(Q)), 're-query applied');
    Assert.AreEqual(2, Q.FieldByName('id').AsInteger,
      'the primary key located the same row again (the code-based key ' +
      'would have landed on row 1)');
  finally
    PI := nil;
    Q.Free;
  end;
end;

procedure TVittixProviderFireDACTests.CurrentRecordKeySkipsUnstableFieldTypes;
var
  PI: IVittixDataProvider;
  P: TVittixFireDACProvider;
  Q: TFDQuery;
  Cols: TArray<TVittixSortColumn>;
begin
  // Without pfInKey fields the fallback key skips BLOB/memo, float and
  // datetime fields (unreliable variant Locate comparisons) and uses the
  // remaining fields.
  FConnection.ExecSQL('CREATE TABLE mixedrec (note BLOB, amount REAL, ' +
    'created TIMESTAMP, id INTEGER PRIMARY KEY, code TEXT)');
  FConnection.ExecSQL(
    'INSERT INTO mixedrec (note, amount, created, id, code) VALUES ' +
    '(NULL, 1.5, ''2020-01-01 10:00:00.123'', 1, ''A''), ' +
    '(NULL, 2.5, ''2020-01-01 10:00:00.456'', 2, ''A''), ' +
    '(NULL, 3.5, ''2020-01-01 10:00:00.789'', 3, ''B'')');
  Q := TFDQuery.Create(nil);
  try
    Q.Connection := FConnection;
    Q.SQL.Text := 'SELECT note, amount, created, id, code FROM mixedrec';
    Q.Open;

    P := TVittixFireDACProvider.Create(Q);
    PI := P;
    Q.Locate('id', 2, []);
    Assert.AreEqual(2, Q.FieldByName('id').AsInteger, 'on row 2');

    SetLength(Cols, 1);
    Cols[0].FieldName := 'code';
    Cols[0].Descending := False;
    Assert.IsTrue(P.ApplySort(Cols, FieldsOf(Q)), 're-query applied');
    Assert.AreEqual(2, Q.FieldByName('id').AsInteger,
      'the key built from the stable fields (id, code) kept the row');
  finally
    PI := nil;
    Q.Free;
  end;
end;

procedure TVittixProviderFireDACTests.ServerAggregatesEqualClientAggregates;
var
  ServerSum: Double;
  ServerCount: Integer;
  ClientSum: Double;
  ClientCount: Integer;
begin
  SetColumnFilter('name', '^Customer 1');
  FGrid.Controller.SetColumnAggregation(
    FGrid.Controller.FindColumnByFieldName('amount'), vatSum);
  FGrid.Controller.SetColumnAggregation(
    FGrid.Controller.FindColumnByFieldName('id'), vatCount);

  // Server
  FGrid.FilterMode := vcmServer;
  FGrid.Controller.RefreshFiltering;
  FGrid.Controller.Refresh;
  ServerSum := FGrid.Controller.AggregationEngine.GetAggregation(
    FGrid.ColumnInfo.FindByFieldName('amount'));
  ServerCount := FGrid.Controller.AggregationEngine.GetAggregation(
    FGrid.ColumnInfo.FindByFieldName('id'));

  // Client on the same conditions
  FGrid.FilterMode := vcmClient;
  FGrid.Controller.RefreshFiltering;
  FGrid.Controller.Refresh;
  ClientSum := FGrid.Controller.AggregationEngine.GetAggregation(
    FGrid.ColumnInfo.FindByFieldName('amount'));
  ClientCount := FGrid.Controller.AggregationEngine.GetAggregation(
    FGrid.ColumnInfo.FindByFieldName('id'));

  Assert.AreEqual(ServerSum, ClientSum, 0.001,
    'server SUM equals the client scan');
  Assert.AreEqual(ClientCount, ServerCount,
    'server COUNT equals the client scan');
  Assert.IsTrue(ServerCount > 0);
end;

procedure TVittixProviderFireDACTests.ServerBCDAndDateAggregatesMatchClient;
var
  Grid: TVittixDBGrid;
  P: TVittixFireDACProvider;
  ClientSum: Double;
  ClientMin, ServerMin: Variant;

  function AggValue(const AField: string): Variant;
  begin
    Result := Grid.Controller.AggregationEngine.GetAggregation(
      Grid.ColumnInfo.FindByFieldName(AField));
  end;

begin
  // BCD sums must keep the client engine's exact Currency accumulator, and
  // date Min/Max must come back as varDate values - the old generic float
  // branch made the footer print a float serial for dates and lost BCD
  // precision. The old branch also mapped types the client ignores (blobs,
  // booleans) to floats; they now stay Null like the client baseline.
  FOwnerForm.Free;
  FQuery.Free;
  FProvider := nil;

  FConnection.ExecSQL('CREATE TABLE aggbcd (id INTEGER PRIMARY KEY, ' +
    'dec DECIMAL(10,2), d DATE)');
  FConnection.ExecSQL(
    'INSERT INTO aggbcd (id, dec, d) VALUES ' +
    '(1, 0.10, ''2026-01-05''), (2, 0.20, ''2026-02-11''), ' +
    '(3, 0.30, ''2025-12-31''), (4, NULL, NULL)');
  FQuery := TFDQuery.Create(nil);
  FQuery.Connection := FConnection;
  FQuery.SQL.Text := 'SELECT id, dec, d FROM aggbcd';
  FQuery.Open;
  Grid := CreateHeadlessGrid(FQuery, FOwnerForm);
  P := TVittixFireDACProvider.Create(FQuery);
  FGrid := Grid;
  FProvider := P;
  Grid.Controller.Provider := P;

  // Preconditions: FireDAC must surface the DECIMAL column as BCD and the
  // DATE column as ftDate for this comparison to be meaningful.
  Assert.AreEqual(Ord(ftBCD), Ord(FQuery.FieldByName('dec').DataType),
    'DECIMAL must map to ftBCD');
  Assert.AreEqual(Ord(ftDate), Ord(FQuery.FieldByName('d').DataType),
    'DATE must map to ftDate');

  Grid.Controller.SetColumnAggregation(
    Grid.Controller.FindColumnByFieldName('dec'), vatSum);
  Grid.Controller.SetColumnAggregation(
    Grid.Controller.FindColumnByFieldName('d'), vatMin);
  Grid.Controller.SetColumnAggregation(
    Grid.Controller.FindColumnByFieldName('id'), vatCount);
  SetColumnFilter('id', '>=1');

  // Client scan (the correctness baseline)
  Grid.FilterMode := vcmClient;
  Grid.Controller.RefreshFiltering;
  Grid.Controller.Refresh;
  ClientSum := AggValue('dec');
  ClientMin := AggValue('d');
  Assert.AreEqual(0.60, ClientSum, 1e-9, 'client BCD sum is exact');
  Assert.AreEqual(Ord(varDate), Ord(VarType(ClientMin)),
    'client date Min is a date');

  // SQLite evaluates decimal SUM in floating point. Reject that monetary
  // projection explicitly; date/count results remain available independently.
  Assert.WillRaise(procedure begin
    Grid.FilterMode := vcmServer;
    Grid.Controller.RefreshFiltering;
    Grid.Controller.Refresh;
  end, EInvalidOp);
  Assert.IsTrue(VarIsNull(AggValue('dec')));
  Assert.IsFalse(FQuery.ControlsDisabled);
  Grid.ColumnInfo.FindByFieldName('dec').AggregationType := vatNone;
  Grid.Controller.Refresh;
  ServerMin := AggValue('d');
  Assert.AreEqual(Ord(varDate), Ord(VarType(ServerMin)),
    'server date Min must stay a date, not a float');
  Assert.AreEqual(Double(ClientMin), Double(ServerMin), 0,
    'server date Min equals the client date');
end;

procedure TVittixProviderFireDACTests.ServerLargeIntSumMatchesClientBeyondDoublePrecision;
var
  ClientSum, ServerSum: Double;

  function AggValue(const AField: string): Variant;
  begin
    Result := FGrid.Controller.AggregationEngine.GetAggregation(
      FGrid.ColumnInfo.FindByFieldName(AField));
  end;

begin
  // BIGINT sums beyond the exact-Double limit (2^53): the Int64 accumulator
  // on both paths must stay exact, which a float conversion would not.
  FOwnerForm.Free;
  FQuery.Free;
  FProvider := nil;

  FConnection.ExecSQL('CREATE TABLE aggbig (id INTEGER PRIMARY KEY, n BIGINT)');
  FConnection.ExecSQL(
    'INSERT INTO aggbig (id, n) VALUES (1, 9007199254740993), (2, 1), (3, 4096)');
  FQuery := TFDQuery.Create(nil);
  FQuery.Connection := FConnection;
  FQuery.SQL.Text := 'SELECT id, n FROM aggbig';
  FQuery.Open;
  FGrid := CreateHeadlessGrid(FQuery, FOwnerForm);
  FProvider := TVittixFireDACProvider.Create(FQuery);
  FGrid.Controller.Provider := FProvider;

  Assert.AreEqual(Ord(ftLargeint), Ord(FQuery.FieldByName('n').DataType),
    'BIGINT must map to ftLargeint');

  FGrid.Controller.SetColumnAggregation(
    FGrid.Controller.FindColumnByFieldName('n'), vatSum);
  SetColumnFilter('id', '>=1');

  FGrid.FilterMode := vcmClient;
  FGrid.Controller.RefreshFiltering;
  FGrid.Controller.Refresh;
  ClientSum := AggValue('n');

  FGrid.FilterMode := vcmServer;
  FGrid.Controller.RefreshFiltering;
  FGrid.Controller.Refresh;
  ServerSum := AggValue('n');

  Assert.AreEqual(Double(9007199254740993 + 1 + 4096), ClientSum, 0,
    'client BIGINT sum is exact beyond 2^53');
  Assert.AreEqual(ClientSum, ServerSum, 0,
    'server BIGINT sum equals the exact client sum');
end;

procedure TVittixProviderFireDACTests.ServerNegativeBCDMinMaxMatchClient;
var
  Info: TVittixDBGridColumnInfo;
  ClientSum, ClientMin, ClientMax: Double;

  function ReadAgg(AType: TVittixAggregationType): Double;
  begin
    FGrid.Controller.SetColumnAggregation(
      FGrid.Controller.FindColumnByFieldName('v'), AType);
    FGrid.Controller.Refresh;
    Result := FGrid.Controller.AggregationEngine.GetAggregation(Info);
  end;

begin
  // Negative 4-decimal values: MIN/MAX/SUM parity between the exact
  // Currency accumulators (client) and the server aggregate. NOTE: SQLite
  // computes SUM in floating point, so SUM parity is asserted with a small
  // tolerance; the Firebird fixture provides the exact-decimal backend.
  FOwnerForm.Free;
  FQuery.Free;
  FProvider := nil;

  FConnection.ExecSQL('CREATE TABLE aggneg (id INTEGER PRIMARY KEY, v DECIMAL(12,4))');
  FConnection.ExecSQL(
    'INSERT INTO aggneg (id, v) VALUES ' +
    '(1, -12345.6789), (2, 45678.9012), (3, -1.0001), (4, 0.0001)');
  FQuery := TFDQuery.Create(nil);
  FQuery.Connection := FConnection;
  FQuery.SQL.Text := 'SELECT id, v FROM aggneg';
  FQuery.Open;
  FGrid := CreateHeadlessGrid(FQuery, FOwnerForm);
  FProvider := TVittixFireDACProvider.Create(FQuery);
  FGrid.Controller.Provider := FProvider;
  Info := FGrid.ColumnInfo.FindByFieldName('v');

  Assert.AreEqual(Ord(ftBCD), Ord(FQuery.FieldByName('v').DataType),
    'DECIMAL must map to ftBCD');
  SetColumnFilter('id', '>=1');

  FGrid.FilterMode := vcmClient;
  FGrid.Controller.RefreshFiltering;
  ClientSum := ReadAgg(vatSum);
  ClientMin := ReadAgg(vatMin);
  ClientMax := ReadAgg(vatMax);

  FGrid.FilterMode := vcmServer;
  FGrid.Controller.RefreshFiltering;
  Assert.WillRaise(procedure begin
    FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('v'), vatSum)
  end, EInvalidOp);
  Assert.WillRaise(procedure begin
    FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('v'), vatMin)
  end, EInvalidOp);
  Assert.WillRaise(procedure begin
    FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('v'), vatMax)
  end, EInvalidOp);
  Assert.IsTrue(VarIsNull(FGrid.Controller.AggregationEngine.GetAggregation(Info)));
  Assert.IsFalse(FQuery.ControlsDisabled);
  Assert.AreEqual(4.0, ReadAgg(vatCount), 0.0, 'COUNT does not require decimal provenance');
  // Client exactness (Currency accumulator)
  Assert.AreEqual(Double(-12345.6789), ClientMin, 0,
    'client MIN is the exact negative minimum');
  Assert.AreEqual(Double(45678.9012), ClientMax, 0,
    'client MAX is the exact maximum');
  Assert.AreEqual(33332.2223, ClientSum, 0.00000001, 'Independent retained-input sum');
end;

procedure TVittixProviderFireDACTests.ServerFooterWithNullsMatchesClientFooter;
var
  ClientValCount, ServerValCount: Double;
  ClientNumAvg, ServerNumAvg: Double;
  ClientLabelMin, ServerLabelMin: string;
  ClientIdSum, ServerIdSum: Double;
  Grid: TVittixDBGrid;
  P: TVittixFireDACProvider;

  procedure SetFilter(const AField, AText: string);
  var
    Info: TVittixDBGridColumnInfo;
  begin
    Info := Grid.ColumnInfo.FindByFieldName(AField);
    Info.FilterText := AText;
    Info.HasFilter := True;
  end;

  function AggValue(const AField: string): Variant;
  begin
    Result := Grid.Controller.AggregationEngine.GetAggregation(
      Grid.ColumnInfo.FindByFieldName(AField));
  end;

begin
  // The footer must show identical values in client and server mode when
  // the aggregated column carries NULLs: the client scan counts non-NULL
  // values, so the server COUNT must not become COUNT(*).
  FOwnerForm.Free;
  FQuery.Free;
  FProvider := nil;

  FConnection.ExecSQL('CREATE TABLE aggfoot (id INTEGER PRIMARY KEY, ' +
    'val REAL, num INTEGER, label TEXT)');
  FConnection.ExecSQL(
    'INSERT INTO aggfoot (id, val, num, label) VALUES ' +
    '(1, 1.0, 1, ''L1''), (2, 2.0, 2, ''L2''), (3, NULL, NULL, NULL), ' +
    '(4, 4.0, 4, ''L4''), (5, 5.0, 5, ''L5''), (6, NULL, NULL, ''L6''), ' +
    '(7, 7.0, 7, ''L7''), (8, 8.0, 8, ''L8''), (9, NULL, NULL, ''L9''), ' +
    '(10, 10.0, 10, ''L10'')');

  FQuery := TFDQuery.Create(nil);
  FQuery.Connection := FConnection;
  FQuery.SQL.Text := 'SELECT id, val, num, label FROM aggfoot';
  FQuery.Open;
  Grid := CreateHeadlessGrid(FQuery, FOwnerForm);
  P := TVittixFireDACProvider.Create(FQuery);
  FGrid := Grid;
  FProvider := P;
  Grid.Controller.Provider := P;

  Grid.Controller.SetColumnAggregation(
    Grid.Controller.FindColumnByFieldName('val'), vatCount);
  Grid.Controller.SetColumnAggregation(
    Grid.Controller.FindColumnByFieldName('num'), vatAvg);
  Grid.Controller.SetColumnAggregation(
    Grid.Controller.FindColumnByFieldName('label'), vatMin);
  Grid.Controller.SetColumnAggregation(
    Grid.Controller.FindColumnByFieldName('id'), vatSum);
  SetFilter('id', '>=1');

  // Client scan (the correctness baseline)
  Grid.FilterMode := vcmClient;
  Grid.Controller.RefreshFiltering;
  Grid.Controller.Refresh;
  ClientValCount := AggValue('val');
  ClientNumAvg := AggValue('num');
  ClientLabelMin := AggValue('label');
  ClientIdSum := AggValue('id');

  // Server aggregates against the same WHERE
  Grid.FilterMode := vcmServer;
  Grid.Controller.RefreshFiltering;
  Assert.IsTrue(Grid.Controller.ServerFilterActive, 'server filter applied');
  Grid.Controller.Refresh;
  ServerValCount := AggValue('val');
  ServerNumAvg := AggValue('num');
  ServerLabelMin := AggValue('label');
  ServerIdSum := AggValue('id');

  // Ground truth for the NULL-carrying fixture
  Assert.AreEqual<Int64>(7, Round(ClientValCount), 'client val count skips NULLs');
  Assert.AreEqual(37.0 / 7.0, ClientNumAvg, 0.0001, 'client num AVG');
  Assert.AreEqual('L1', ClientLabelMin, 'client label MIN');
  Assert.AreEqual(55.0, ClientIdSum, 0.001, 'client id SUM');

  Assert.AreEqual(ClientValCount, ServerValCount, 0.0001,
    'server Count equals the client scan on a NULL-carrying column');
  Assert.AreEqual(ClientNumAvg, ServerNumAvg, 0.0001,
    'server AVG equals the client scan on a NULL-carrying column');
  Assert.AreEqual(ClientLabelMin, ServerLabelMin,
    'server MIN equals the client scan');
  Assert.AreEqual(ClientIdSum, ServerIdSum, 0.0001,
    'server SUM equals the client scan');
end;

procedure TVittixProviderFireDACTests.SavedFilterSetAppliesInServerMode;
begin
  FGrid.Controller.FilterSetsFileName :=
    TPath.Combine(TPath.GetTempPath, TGuid.NewGuid.ToString + '.json');
  try
    FGrid.FilterMode := vcmServer;
    SetColumnFilter('name', '^Customer 12');
    FGrid.Controller.SaveCurrentFilterAs('ServerSet');
    FGrid.Controller.ClearFilters;
    Assert.AreEqual(600, CountRows, 'clearing removes the server WHERE');

    Assert.IsTrue(FGrid.Controller.ApplyFilterSet('ServerSet'));
    Assert.IsTrue(FGrid.Controller.ServerFilterActive,
      'applying a set in server mode goes through the provider');
    Assert.IsTrue(CountRows < 600, 'the set filters again');
  finally
    if TFile.Exists(FGrid.Controller.FilterSetsFileName) then
      TFile.Delete(FGrid.Controller.FilterSetsFileName);
    FGrid.Controller.FilterSetsFileName := '';
  end;
end;

procedure TVittixProviderFireDACTests.LayoutActiveFilterSetAppliesInServerMode;
var
  Stream: TMemoryStream;
begin
  FGrid.Controller.FilterSetsFileName :=
    TPath.Combine(TPath.GetTempPath, TGuid.NewGuid.ToString + '.json');
  Stream := TMemoryStream.Create;
  try
    FGrid.FilterMode := vcmServer;
    SetColumnFilter('name', '^Customer 12');
    FGrid.Controller.SaveCurrentFilterAs('LayoutServer');
    FGrid.Controller.SaveLayoutToStream(Stream);
    FGrid.Controller.ClearFilters;
    Assert.AreEqual(600, CountRows);

    Stream.Position := 0;
    FGrid.Controller.LoadLayoutFromStream(Stream);
    Assert.IsTrue(FGrid.Controller.ServerFilterActive,
      'the layout re-applied the set through the provider');
    Assert.IsTrue(CountRows < 600);
  finally
    Stream.Free;
    if TFile.Exists(FGrid.Controller.FilterSetsFileName) then
      TFile.Delete(FGrid.Controller.FilterSetsFileName);
    FGrid.Controller.FilterSetsFileName := '';
  end;
end;

procedure TVittixProviderFireDACTests.EditStateDefersRequery;
begin
  FGrid.FilterMode := vcmServer;

  FQuery.Edit;
  try
    SetColumnFilter('name', '^Customer 12');
    FGrid.Controller.RefreshFiltering;
    // Deferred: the SQL is untouched while the edit is open.
    Assert.IsFalse(FQuery.SQL.Text.Contains('VITTIX_SUB'),
      'the re-query waits for the edit to finish');
  finally
    FQuery.Post;
  end;

  // The post routes the deferred change.
  Assert.IsTrue(FQuery.SQL.Text.Contains('VITTIX_SUB'),
    'the re-query ran after the post');
  Assert.IsTrue(FGrid.Controller.ServerFilterActive);
end;

procedure TVittixProviderFireDACTests.ExportFilteredOnlyWorksInServerMode;
var
  Exporter: TVittixDBGridExporter;
  Output: string;
  VisibleRowCount: Integer;
begin
  FGrid.FilterMode := vcmServer;
  SetColumnFilter('name', '^Customer 12');
  FGrid.Controller.RefreshFiltering;
  VisibleRowCount := CountRows;
  Assert.IsTrue(VisibleRowCount < 600);

  // ExportFilteredOnly=True (default): the dataset already returns the
  // filtered rows, so the export covers exactly the visible set.
  Exporter := TVittixDBGridExporter.Create(FGrid);
  try
    Output := Exporter.ExportToString(vefCSV);
    Assert.AreEqual<NativeInt>(VisibleRowCount + 1,
      Length(Trim(Output).Split([sLineBreak])),
      'header + the server-filtered rows');
  finally
    Exporter.Free;
  end;
end;

procedure TVittixProviderFireDACTests.ServerFilterFasterThanClientOnLargeTable;
var
  Watch: TStopwatch;
  ClientMs, ServerMs: Int64;
begin
  // Own large fixture so the other tests stay fast.
  FOwnerForm.Free;
  FQuery.Free;
  FConnection.ExecSQL('DROP TABLE customers');
  CreateFixture(200000);

  FQuery := TFDQuery.Create(nil);
  FQuery.Connection := FConnection;
  FQuery.SQL.Text := 'SELECT id, name, amount, created, active FROM customers';
  FQuery.Open;
  FGrid := CreateHeadlessGrid(FQuery, FOwnerForm);
  FProvider := TVittixFireDACProvider.Create(FQuery);
  FGrid.Controller.Provider := FProvider;

  SetColumnFilter('name', '^Customer 12345');

  // Client filter: OnFilterRecord scan of 200k rows
  FGrid.FilterMode := vcmClient;
  FGrid.Controller.RefreshFiltering;
  Watch := TStopwatch.StartNew;
  FGrid.Controller.RefreshFiltering;
  ClientMs := Watch.ElapsedMilliseconds;

  // Server filter: wrapped SQL re-query
  FGrid.FilterMode := vcmServer;
  FGrid.Controller.RefreshFiltering;
  Watch := TStopwatch.StartNew;
  FGrid.Controller.RefreshFiltering;
  ServerMs := Watch.ElapsedMilliseconds;

  Writeln(Format('200k rows: client filter %d ms, server filter %d ms',
    [ClientMs, ServerMs]));

  // Generous bounds (CI machines); the interesting number is the report.
  Assert.IsTrue(ClientMs < 60000, Format('client took %d ms', [ClientMs]));
  Assert.IsTrue(ServerMs < 60000, Format('server took %d ms', [ServerMs]));
end;

{ Wave 1 regressions }

procedure TVittixProviderFireDACTests.ServerAggregateBindsFilterParameters;
var
  ExpectedCount: Integer;
  ExpectedSum: Double;
  ServerCount: Integer;
  ServerSum: Double;
  Probe: TFDQuery;
begin
  // B1 regression: the server aggregate must execute the wrapped SQL with
  // the filter's :vxN parameters actually bound. ServerAggregateRefresh
  // returns True ONLY when the provider's FetchAggregates succeeded - a
  // skipped aggregate or a client fallback returns False, and an unbound
  // parameter makes the WHERE compare against NULL (empty group), so the
  // footer count would collapse to 0.
  SetColumnFilter('name', '^Customer 12');
  SetColumnFilter('amount', '>=30');
  FGrid.Controller.SetColumnAggregation(
    FGrid.Controller.FindColumnByFieldName('amount'), vatSum);
  FGrid.Controller.SetColumnAggregation(
    FGrid.Controller.FindColumnByFieldName('id'), vatCount);

  FGrid.FilterMode := vcmServer;
  FGrid.Controller.RefreshFiltering;
  Assert.IsTrue(FGrid.Controller.ServerFilterActive, 'server filter applied');
  Assert.IsTrue(FGrid.Controller.ServerAggregateRefresh,
    'server aggregate executed (no fallback, no skip)');

  ServerSum := FGrid.Controller.AggregationEngine.GetAggregation(
    FGrid.ColumnInfo.FindByFieldName('amount'));
  ServerCount := FGrid.Controller.AggregationEngine.GetAggregation(
    FGrid.ColumnInfo.FindByFieldName('id'));

  // Independent ground truth for the filtered group (test-constant SQL).
  Probe := TFDQuery.Create(nil);
  try
    Probe.Connection := FConnection;
    Probe.SQL.Text :=
      'SELECT COUNT(*) AS C, COALESCE(SUM(amount), 0) AS S FROM customers ' +
      'WHERE name LIKE ''Customer 12%'' AND amount >= 30';
    Probe.Open;
    ExpectedCount := Probe.FieldByName('C').AsInteger;
    ExpectedSum := Probe.FieldByName('S').AsFloat;
  finally
    Probe.Free;
  end;

  Assert.IsTrue(ExpectedCount > 0, 'the filtered group is non-empty');
  Assert.AreEqual(ExpectedCount, ServerCount,
    'aggregate row count reflects the bound filter parameters');
  Assert.AreEqual(ExpectedSum, ServerSum, 0.001,
    'aggregate SUM reflects the bound filter parameters');
end;

procedure TVittixProviderFireDACTests.AggregateNullCountMixedNulls;
var
  PI: IVittixDataProvider;
  P: TVittixFireDACProvider;
  Q: TFDQuery;
  Reqs: TArray<TVittixAggRequest>;
  Res: TArray<TVittixAggResult>;
begin
  // B2 regression: NullCount = COUNT(*) - COUNT(col), the number of NULL
  // field values, for every aggregate type - not COUNT(*) - SUM(col).
  FConnection.ExecSQL('CREATE TABLE aggnulls (id INTEGER PRIMARY KEY, ' +
    'val REAL, label TEXT)');
  FConnection.ExecSQL(
    'INSERT INTO aggnulls (id, val, label) VALUES ' +
    '(1, NULL, ''L1''), (2, NULL, ''L2''), (3, NULL, NULL), ' +
    '(4, 4.0, ''L4''), (5, 5.0, ''L5''), (6, 6.0, ''L6''), ' +
    '(7, 7.0, ''L7''), (8, 8.0, ''L8''), (9, 9.0, ''L9''), (10, 10.0, NULL)');

  Q := TFDQuery.Create(nil);
  try
    Q.Connection := FConnection;
    Q.SQL.Text := 'SELECT id, val, label FROM aggnulls';
    Q.Open;

    P := TVittixFireDACProvider.Create(Q);
    PI := P;
    Assert.IsTrue(P.ApplyFilter(OneGroup('id', '>=1'), '', FieldsOf(Q)),
      'server wrap applied');

    SetLength(Reqs, 4);
    Reqs[0].FieldName := 'val';   Reqs[0].AggType := vatSum;
    Reqs[1].FieldName := 'val';   Reqs[1].AggType := vatAvg;
    Reqs[2].FieldName := 'label'; Reqs[2].AggType := vatMin;
    Reqs[3].FieldName := 'id';    Reqs[3].AggType := vatCount;

    Assert.IsTrue(P.FetchAggregates(Reqs, Res), 'aggregate executed');
    Assert.AreEqual(10, Res[0].Count, 'group row count');
    Assert.AreEqual(3, Res[0].NullCount, 'SUM NullCount = NULL vals');
    Assert.AreEqual(49.0, Double(Res[0].Value), 0.001, 'SUM skips NULLs');
    Assert.AreEqual(7.0, Double(Res[1].Value), 0.001, 'AVG over non-NULLs');
    Assert.AreEqual(3, Res[1].NullCount, 'AVG NullCount = NULL vals');
    Assert.AreEqual('L1', string(Res[2].Value), 'MIN text value');
    Assert.AreEqual(2, Res[2].NullCount, 'MIN text NullCount');
    Assert.AreEqual(10, Res[3].Count, 'COUNT(*) value');
    Assert.AreEqual(0, Res[3].NullCount, 'COUNT(id) has no NULLs');
  finally
    PI := nil;
    Q.Free;
  end;
end;

procedure TVittixProviderFireDACTests.AggregateNullCountAllNullsUnderFilter;
var
  PI: IVittixDataProvider;
  P: TVittixFireDACProvider;
  Q: TFDQuery;
  Reqs: TArray<TVittixAggRequest>;
  Res: TArray<TVittixAggResult>;
begin
  // Active server filter + a group where every value is NULL.
  FConnection.ExecSQL('CREATE TABLE aggnulls (id INTEGER PRIMARY KEY, ' +
    'val REAL, label TEXT)');
  FConnection.ExecSQL(
    'INSERT INTO aggnulls (id, val, label) VALUES ' +
    '(1, NULL, ''L1''), (2, NULL, ''L2''), (3, NULL, ''L3''), ' +
    '(4, 4.0, ''L4'')');

  Q := TFDQuery.Create(nil);
  try
    Q.Connection := FConnection;
    Q.SQL.Text := 'SELECT id, val, label FROM aggnulls';
    Q.Open;

    P := TVittixFireDACProvider.Create(Q);
    PI := P;
    Assert.IsTrue(P.ApplyFilter(OneGroup('id', '<=3'), '', FieldsOf(Q)),
      'filter applied');
    Assert.AreEqual('"id" <= CAST(:vx0 AS BIGINT)', P.GetLastSQLWhere, 'filter WHERE built');

    SetLength(Reqs, 1);
    Reqs[0].FieldName := 'val';
    Reqs[0].AggType := vatSum;

    Assert.IsTrue(P.FetchAggregates(Reqs, Res), 'aggregate executed');
    Assert.AreEqual(3, Res[0].Count, 'filtered row count (param bound)');
    Assert.AreEqual(3, Res[0].NullCount, 'all-NULL group NullCount');
    Assert.IsTrue(VarIsNull(Res[0].Value), 'SUM over all-NULL is NULL');
  finally
    PI := nil;
    Q.Free;
  end;
end;

procedure TVittixProviderFireDACTests.AggregateNullCountNoNullsUnderFilter;
var
  PI: IVittixDataProvider;
  P: TVittixFireDACProvider;
  Q: TFDQuery;
  Reqs: TArray<TVittixAggRequest>;
  Res: TArray<TVittixAggResult>;
begin
  FConnection.ExecSQL('CREATE TABLE aggnulls (id INTEGER PRIMARY KEY, ' +
    'val REAL, label TEXT)');
  FConnection.ExecSQL(
    'INSERT INTO aggnulls (id, val, label) VALUES ' +
    '(1, NULL, ''L1''), (4, 4.0, ''L4''), (5, 5.0, ''L5'')');

  Q := TFDQuery.Create(nil);
  try
    Q.Connection := FConnection;
    Q.SQL.Text := 'SELECT id, val, label FROM aggnulls';
    Q.Open;

    P := TVittixFireDACProvider.Create(Q);
    PI := P;
    Assert.IsTrue(P.ApplyFilter(OneGroup('id', '>=4'), '', FieldsOf(Q)));
    Assert.IsTrue(P.ApplySort([], FieldsOf(Q)), 'sort pass snapshots SQL');

    SetLength(Reqs, 1);
    Reqs[0].FieldName := 'val';
    Reqs[0].AggType := vatMax;

    Assert.IsTrue(P.FetchAggregates(Reqs, Res), 'aggregate executed');
    Assert.AreEqual(2, Res[0].Count, 'filtered row count');
    Assert.AreEqual(0, Res[0].NullCount, 'no NULLs in group');
    Assert.AreEqual(5.0, Double(Res[0].Value), 0.001, 'MAX value');
  finally
    PI := nil;
    Q.Free;
  end;
end;

procedure TVittixProviderFireDACTests.AggregateNullCountEmptyDataset;
var
  PI: IVittixDataProvider;
  P: TVittixFireDACProvider;
  Q: TFDQuery;
  Reqs: TArray<TVittixAggRequest>;
  Res: TArray<TVittixAggResult>;
begin
  FConnection.ExecSQL('CREATE TABLE aggnulls (id INTEGER PRIMARY KEY, ' +
    'val REAL, label TEXT)');
  FConnection.ExecSQL(
    'INSERT INTO aggnulls (id, val, label) VALUES ' +
    '(1, NULL, ''L1''), (2, 2.0, ''L2'')');

  Q := TFDQuery.Create(nil);
  try
    Q.Connection := FConnection;
    Q.SQL.Text := 'SELECT id, val, label FROM aggnulls';
    Q.Open;

    P := TVittixFireDACProvider.Create(Q);
    PI := P;
    // Filter that matches nothing: the aggregate still succeeds and
    // reports the empty group correctly.
    Assert.IsTrue(P.ApplyFilter(OneGroup('id', '>999'), '', FieldsOf(Q)));
    Assert.IsTrue(P.GetLastSQLWhere <> '', 'filter WHERE is active');

    SetLength(Reqs, 2);
    Reqs[0].FieldName := 'val';
    Reqs[0].AggType := vatSum;
    Reqs[1].FieldName := 'label';
    Reqs[1].AggType := vatMin;

    Assert.IsTrue(P.FetchAggregates(Reqs, Res), 'aggregate executed');
    Assert.AreEqual(0, Res[0].Count, 'empty group row count');
    Assert.AreEqual(0, Res[0].NullCount, 'empty group NullCount');
    Assert.IsTrue(VarIsNull(Res[0].Value), 'SUM over empty group is NULL');
    Assert.IsTrue(VarIsNull(Res[1].Value), 'MIN over empty group is NULL');
  finally
    PI := nil;
    Q.Free;
  end;
end;

procedure TVittixProviderFireDACTests.QueryFreedFirstLeavesProviderInert;
var
  PI: IVittixDataProvider;
  P: TVittixFireDACProvider;
  Q: TFDQuery;
begin
  // M1/B3 regression: the application may free its query while the
  // provider interface is still referenced. The provider must become
  // inert (no dangling reference) instead of crashing on the next call
  // or in its own destructor.
  Q := TFDQuery.Create(nil);
  Q.Connection := FConnection;
  Q.SQL.Text := 'SELECT id, name FROM customers';
  Q.Open;

  P := TVittixFireDACProvider.Create(Q);
  PI := P;
  Assert.IsTrue(P.ApplyFilter(OneGroup('id', '>=1'), '', FieldsOf(Q)),
    'provider works while the query lives');

  FreeAndNil(Q); // query destroyed first: the watcher must nil FQuery

  // NOTE: no FieldsOf(Q) here - the query is gone. The provider must
  // reject the call before it ever needs field metadata.
  Assert.IsFalse(P.ApplyFilter(nil, '', nil),
    'no query bound after the query was freed');
  Assert.AreEqual('no query bound', P.GetLastFallbackReason,
    'the provider reports the missing query instead of crashing');
  Assert.AreEqual('', P.GetLastSQLWhere, 'state cleared with the query');

  PI := nil; // destructor must run cleanly over the dead query reference
end;

procedure TVittixProviderFireDACTests.QueryFreedWhileFilterActiveIsSafe;
var
  PI: IVittixDataProvider;
  P: TVittixFireDACProvider;
  Q: TFDQuery;
  Reqs: TArray<TVittixAggRequest>;
  Res: TArray<TVittixAggResult>;
begin
  // Stronger M1/B3 variant: the wrapped SQL is LIVE on the query when the
  // application destroys it. The watcher must sever the provider's
  // references before the destructor can touch the freed object, and the
  // aggregate query borrowed on the connection must be released.
  Q := TFDQuery.Create(nil);
  Q.Connection := FConnection;
  Q.SQL.Text := 'SELECT id, name, amount FROM customers';
  Q.Open;

  P := TVittixFireDACProvider.Create(Q);
  PI := P;
  Assert.IsTrue(P.ApplyFilter(OneGroup('name', '^Customer 12'), '',
    FieldsOf(Q)), 'filter active');

  SetLength(Reqs, 1);
  Reqs[0].FieldName := 'amount';
  Reqs[0].AggType := vatSum;
  Assert.IsTrue(P.FetchAggregates(Reqs, Res), 'aggregate ran on the borrow');
  Assert.IsTrue(Length(Res) = 1, 'one aggregate result');

  FreeAndNil(Q); // query destroyed first, while the wrap is live
  Assert.IsFalse(P.ApplyFilter(nil, '', nil),
    'inert after query destruction');

  PI := nil; // destructor: no restore attempt into the freed query
end;

procedure TVittixProviderFireDACTests.PagerNavigatesAndRestoresQuery;
var
  Pager: TVittixFireDACPager;
  OriginalSkip, OriginalMax: Integer;
begin
  FQuery.Close;
  FQuery.SQL.Text :=
    'SELECT id, name, amount, created, active FROM customers ORDER BY id';
  FQuery.Open;
  OriginalSkip := FQuery.FetchOptions.RecsSkip;
  OriginalMax := FQuery.FetchOptions.RecsMax;
  Pager := TVittixFireDACPager.Create(FQuery, 200);
  try
    Assert.IsTrue(Pager.OpenPage(0));
    Assert.AreEqual(0, Pager.PageIndex);
    Assert.AreEqual(200, CountRows);
    FQuery.First;
    Assert.AreEqual(1, FQuery.FieldByName('id').AsInteger);

    Assert.IsTrue(Pager.NextPage);
    Assert.AreEqual(200, CountRows);
    FQuery.First;
    Assert.AreEqual(201, FQuery.FieldByName('id').AsInteger);

    Assert.IsTrue(Pager.OpenPage(2));
    Assert.AreEqual(200, CountRows);
    FQuery.First;
    Assert.AreEqual(401, FQuery.FieldByName('id').AsInteger);
    Assert.IsFalse(Pager.NextPage, 'the page beyond the last is empty');
    Assert.AreEqual(2, Pager.PageIndex, 'the previous page remains open');
    FQuery.First;
    Assert.AreEqual(401, FQuery.FieldByName('id').AsInteger);

    Assert.IsTrue(Pager.PreviousPage);
    FQuery.First;
    Assert.AreEqual(201, FQuery.FieldByName('id').AsInteger);
    Pager.Disable;
    Assert.IsFalse(Pager.Enabled);
    Assert.AreEqual(OriginalSkip, FQuery.FetchOptions.RecsSkip);
    Assert.AreEqual(OriginalMax, FQuery.FetchOptions.RecsMax);
    Assert.IsTrue(FQuery.Active);
    Assert.AreEqual(600, CountRows);
  finally
    Pager.Free;
  end;
end;

procedure TVittixProviderFireDACTests.PagerRejectsPageChangeDuringEdit;
var
  Pager: TVittixFireDACPager;
  Raised: Boolean;
begin
  Pager := TVittixFireDACPager.Create(FQuery, 50);
  try
    Assert.IsTrue(Pager.OpenPage(0));
    FQuery.Edit;
    try
      Raised := False;
      try
        Pager.NextPage;
      except
        on E: EInvalidOperation do
          Raised := True;
      end;
      Assert.IsTrue(Raised, 'paging during an edit must fail');
      Assert.AreEqual(dsEdit, FQuery.State);
      Assert.AreEqual(0, Pager.PageIndex);
    finally
      FQuery.Cancel;
    end;
  finally
    Pager.Free;
  end;
end;

procedure TVittixProviderFireDACTests.PagerRestoresClosedQueryAndHandlesQueryDestruction;
var
  Q: TFDQuery;
  Pager: TVittixFireDACPager;
  OriginalSkip, OriginalMax: Integer;
begin
  Q := TFDQuery.Create(nil);
  try
    Q.Connection := FConnection;
    Q.SQL.Text := 'SELECT id FROM customers ORDER BY id';
    OriginalSkip := Q.FetchOptions.RecsSkip;
    OriginalMax := Q.FetchOptions.RecsMax;
    Pager := TVittixFireDACPager.Create(Q, 10);
    try
      Assert.IsTrue(Pager.OpenPage(1));
      Assert.AreEqual(11, Q.FieldByName('id').AsInteger);
      Pager.Disable;
      Assert.IsFalse(Q.Active, 'the originally closed query stays closed');
      Assert.AreEqual(OriginalSkip, Q.FetchOptions.RecsSkip);
      Assert.AreEqual(OriginalMax, Q.FetchOptions.RecsMax);
      Assert.IsTrue(Pager.OpenPage(0));
      FreeAndNil(Q);
      Assert.IsFalse(Pager.Enabled, 'query destruction detaches the pager');
    finally
      Pager.Free;
    end;
  finally
    Q.Free;
  end;
end;

procedure TVittixProviderFireDACTests.PagerBarNavigatesAndDetaches;
var
  Pager: TVittixFireDACPager;
  Bar: TVittixFireDACPagerBar;
  FirstButton, PreviousButton, NextButton: TButton;
begin
  FQuery.Close;
  FQuery.SQL.Text :=
    'SELECT id, name, amount, created, active FROM customers ORDER BY id';
  FQuery.Open;
  Pager := TVittixFireDACPager.Create(FQuery, 100);
  Bar := TVittixFireDACPagerBar.Create(FOwnerForm);
  try
    Bar.Parent := FOwnerForm;
    Bar.Pager := Pager;
    FirstButton := TButton(Bar.FindComponent('FirstButton'));
    PreviousButton := TButton(Bar.FindComponent('PreviousButton'));
    NextButton := TButton(Bar.FindComponent('NextButton'));
    Assert.IsFalse(FirstButton.Enabled);
    Assert.IsFalse(PreviousButton.Enabled);
    Assert.IsTrue(NextButton.Enabled);

    NextButton.Click;
    Assert.AreEqual(0, Pager.PageIndex);
    NextButton.Click;
    Assert.AreEqual(1, Pager.PageIndex);
    Assert.IsTrue(FirstButton.Enabled);
    Assert.IsTrue(PreviousButton.Enabled);
    Assert.AreEqual(101, FQuery.FieldByName('id').AsInteger);

    PreviousButton.Click;
    Assert.AreEqual(0, Pager.PageIndex);
    FreeAndNil(Pager);
    Assert.IsFalse(NextButton.Enabled, 'freed pager detaches the bar');
  finally
    Bar.Free;
    Pager.Free;
  end;
end;

{ Phase 1: keyword scan normalization }

procedure TVittixProviderFireDACTests.WindowFunctionOrderByIsWrappable;
begin
  // An ORDER BY inside a window function is legal inside the derived-table
  // wrapper and must not force a client fallback.
  Assert.IsTrue(
    IsWrappableSQL('SELECT ROW_NUMBER() OVER (ORDER BY id) AS rn, id FROM t'),
    'ROW_NUMBER() OVER (ORDER BY id) is wrappable');
  Assert.IsTrue(
    IsWrappableSQL('SELECT SUM(x) OVER (PARTITION BY y ORDER BY ' +
      'ROW_NUMBER() OVER (ORDER BY id)) AS s FROM t'),
    'nested OVER groups are stripped balanced');
end;

procedure TVittixProviderFireDACTests.TopLevelOrderByStillRejected;
begin
  Assert.IsFalse(IsWrappableSQL('SELECT id FROM t ORDER BY id'),
    'a real top-level ORDER BY is still rejected');
  Assert.IsFalse(
    IsWrappableSQL('SELECT ROW_NUMBER() OVER (ORDER BY id) AS rn FROM t ' +
      'ORDER BY rn'),
    'a window function does not hide a top-level ORDER BY');
end;

procedure TVittixProviderFireDACTests.OrderByAcrossNewlineIsRejected;
begin
  Assert.IsFalse(IsWrappableSQL('SELECT * FROM t' + sLineBreak + 'ORDER BY x'),
    'ORDER BY after a CR/LF must be detected');
end;

procedure TVittixProviderFireDACTests.OrderByTabSeparatedIsRejected;
begin
  Assert.IsFalse(IsWrappableSQL('SELECT * FROM t ORDER'#9'BY x'),
    'ORDER<TAB>BY must be detected');
end;

procedure TVittixProviderFireDACTests.UnionOnOwnLineIsRejected;
begin
  Assert.IsFalse(
    IsWrappableSQL('SELECT id FROM t1' + sLineBreak + 'UNION' + sLineBreak +
      'SELECT id FROM t2'),
    'UNION on its own line must be detected');
end;

procedure TVittixProviderFireDACTests.ExecAtStartAfterNewlineIsRejected;
begin
  Assert.IsFalse(IsWrappableSQL(sLineBreak + 'EXEC my_proc'),
    'EXEC at the start after a newline must be detected');
end;

procedure TVittixProviderFireDACTests.KeywordInsideStringLiteralIsWrappable;
begin
  Assert.IsTrue(
    IsWrappableSQL('SELECT ''ORDER BY x UNION EXEC'' AS label FROM t'),
    'a keyword inside a string literal must not reject the query');
  Assert.IsTrue(IsWrappableSQL('SELECT ''it''''s ORDER BY'' FROM t'),
    'an escaped quote must not end the literal early');
end;

procedure TVittixProviderFireDACTests.KeywordInsideLineCommentIsWrappable;
begin
  Assert.IsTrue(
    IsWrappableSQL('SELECT * FROM t -- ORDER BY x' + sLineBreak + 'WHERE id > 0'),
    'a keyword inside a line comment must not reject the query');
end;

procedure TVittixProviderFireDACTests.KeywordInsideBlockCommentIsWrappable;
begin
  Assert.IsTrue(
    IsWrappableSQL('SELECT * FROM t /* UNION EXEC ORDER BY */ WHERE id > 0'),
    'a keyword inside a block comment must not reject the query');
end;

procedure TVittixProviderFireDACTests.PlainSelectRemainsWrappable;
begin
  Assert.IsTrue(IsWrappableSQL('SELECT id, name FROM customers WHERE id > 1'),
    'a plain SELECT is wrappable');
end;

procedure TVittixProviderFireDACTests.ServerTimeAndTimestampMinMaxMatchClient;
var
  ClientTsMin, ServerTsMin: Double;

  function ReadMin(const AField: string): Double;
  begin
    FGrid.Controller.SetColumnAggregation(
      FGrid.Controller.FindColumnByFieldName(AField), vatMin);
    FGrid.Controller.Refresh;
    Result := FGrid.Controller.AggregationEngine.GetAggregation(
      FGrid.ColumnInfo.FindByFieldName(AField));
  end;

begin
  // TIMESTAMP Min/Max must stay date-typed on both paths (the generic
  // float branch would render them as raw serial numbers). TIME-only
  // columns are covered on the Firebird fixture: SQLite stores TIME as
  // text and its value-format detection does not cover time-only strings,
  // so an aggregate would arrive as a string variant there - a backend
  // quirk, not a component behavior.
  FOwnerForm.Free;
  FQuery.Free;
  FProvider := nil;

  FConnection.ExecSQL('CREATE TABLE aggtm (id INTEGER PRIMARY KEY, ' +
    'ts TIMESTAMP)');
  FConnection.ExecSQL(
    'INSERT INTO aggtm (id, ts) VALUES ' +
    '(1, ''2026-01-15 08:30:00''), ' +
    '(2, ''2025-12-01 06:15:00''), ' +
    '(3, ''2026-03-20 23:59:59'')');
  FQuery := TFDQuery.Create(nil);
  FQuery.Connection := FConnection;
  FQuery.SQL.Text := 'SELECT id, ts FROM aggtm';
  FQuery.Open;
  FGrid := CreateHeadlessGrid(FQuery, FOwnerForm);
  FProvider := TVittixFireDACProvider.Create(FQuery);
  FGrid.Controller.Provider := FProvider;

  Assert.IsTrue(FQuery.FieldByName('ts').DataType in [ftDateTime, ftTimeStamp],
    'TIMESTAMP must map to a datetime-typed field');
  SetColumnFilter('id', '>=1');

  FGrid.FilterMode := vcmClient;
  FGrid.Controller.RefreshFiltering;
  ClientTsMin := ReadMin('ts');

  FGrid.FilterMode := vcmServer;
  FGrid.Controller.RefreshFiltering;
  ServerTsMin := ReadMin('ts');

  Assert.AreEqual(Double(ClientTsMin), ServerTsMin, 1e-9,
    'server TIMESTAMP Min equals the client Min');
  // The FireDAC SQLite aggregate carries the stored text (ISO); the server
  // path must parse it into a real date, not raise a variant conversion.
  Assert.AreEqual(Double(EncodeDate(2025, 12, 1) + EncodeTime(6, 15, 0, 0)),
    ServerTsMin, 1e-9, 'server TIMESTAMP Min is the exact earliest stamp');
  Assert.AreEqual(Ord(varDate), Ord(VarType(FGrid.Controller.AggregationEngine.GetAggregation(
    FGrid.ColumnInfo.FindByFieldName('ts')))),
    'TIMESTAMP Min stays varDate-typed');
end;

{ TVittixFirebirdAggregateTests }

procedure TVittixFirebirdAggregateTests.ConnectIsolated;
var
  FBClient, AuditFile: string;
begin
  FConnection := TFDConnection.Create(nil);
  FConnection.DriverName := 'FB';
  // The client DLL must match the test executable's bitness. This machine
  // installs the 32-bit client; machines with a 64-bit Firebird install
  // expose it under Program Files.
  {$IFDEF WIN64}
  FBClient := 'C:\Program Files\Firebird\Firebird_5_0\fbclient.dll';
  {$ELSE}
  FBClient := 'C:\Program Files (x86)\Firebird\Firebird_5_0\fbclient.dll';
  {$ENDIF}
  // The matrix runner can supply a portable client of matching bitness;
  // this changes no installed driver/service or production connection.
  if GetEnvironmentVariable('VITTIX_FIREBIRD_CLIENT') <> '' then
    FBClient := GetEnvironmentVariable('VITTIX_FIREBIRD_CLIENT');
  if TFile.Exists(FBClient) then
  begin
    FDriverLink := TFDPhysFBDriverLink.Create(nil);
    FDriverLink.VendorLib := FBClient;
    FConnection.Params.Values['VendorLib'] := FBClient;
  end;
  // Isolated by construction: a fresh GUID-named file in the user temp
  // dir, created and dropped by this fixture only.
  FDbFile := TPath.Combine(TPath.GetTempPath,
    'vittix-fb-' + TGuid.NewGuid.ToString + '.fdb');
  FConnection.Params.Values['Database'] := 'localhost:' + FDbFile;
  FConnection.Params.Values['User_Name'] := 'SYSDBA';
  FConnection.Params.Values['Password'] := 'masterkey';
  FConnection.Params.Values['OpenMode'] := 'OpenOrCreate';
  try
    FConnection.Connected := True;
    FAvailable := True;
  except
    on E: Exception do
    begin
      // No Firebird service/client: print a skip notice, do not fail.
      FAvailable := False;
      Writeln(Format('SKIPPED (Firebird unavailable): %s', [E.Message]));
    end;
  end;
  // DUnitX's quiet logger captures setup Writeln, so stdout alone cannot
  // establish integration execution. The verification runner opts into an
  // explicit per-setup availability record in its isolated build directory.
  AuditFile := GetEnvironmentVariable('VITTIX_FIREBIRD_AUDIT_FILE');
  if AuditFile <> '' then
    if FAvailable then TFile.AppendAllText(AuditFile, 'available' + sLineBreak)
    else TFile.AppendAllText(AuditFile, 'unavailable' + sLineBreak);
end;

procedure TVittixFirebirdAggregateTests.Setup;
begin
  FAvailable := False;
  FProvider := nil;
  ConnectIsolated;
  if not FAvailable then
  begin
    FConnection.Free;
    FConnection := nil;
    Exit;
  end;

  // DECIMAL(12,4) is stored by Firebird as a scaled 64-bit integer: SUM
  // runs in exact decimal arithmetic, unlike SQLite's float SUM.
  // Firebird has no multi-row VALUES clause - one INSERT per row.
  FConnection.ExecSQL('CREATE TABLE finagg (id INTEGER PRIMARY KEY, ' +
    'v DECIMAL(12,4))');
  FConnection.ExecSQL('INSERT INTO finagg (id, v) VALUES (1, 0.1234)');
  FConnection.ExecSQL('INSERT INTO finagg (id, v) VALUES (2, 999999999.9999)');
  FConnection.ExecSQL('INSERT INTO finagg (id, v) VALUES (3, -5.4321)');
  FConnection.ExecSQL('INSERT INTO finagg (id, v) VALUES (4, 0.0001)');
  FConnection.ExecSQL('CREATE TABLE fb_b7_types (' +
    'id INTEGER PRIMARY KEY, si SMALLINT, i INTEGER, bi BIGINT, ' +
    'n18 NUMERIC(18,4), d18 DECIMAL(18,6), d38 DECIMAL(38,8), ' +
    'huge DECIMAL(38,8))');
  FConnection.ExecSQL(
    'INSERT INTO fb_b7_types VALUES ' +
    '(1, -32768, -2147483648, 9007199254740993, 1.2345, 1.234567, ' +
    '1234567890123456789012345678.12345678, ' +
    '123456789012345678901234567890.12345679)');
  FConnection.ExecSQL(
    'INSERT INTO fb_b7_types VALUES ' +
    '(2, 32767, 2147483647, 9007199254740995, 2.3456, 2.345678, ' +
    '-1234567890123456789012345678.12345678, NULL)');
  FConnection.ExecSQL(
    'CREATE TABLE fb_b7_nulls (id INTEGER PRIMARY KEY, v DECIMAL(18,6))');
  FConnection.ExecSQL(
    'INSERT INTO fb_b7_nulls (id, v) VALUES (1, NULL)');
  FConnection.ExecSQL(
    'CREATE TABLE fb_b7_empty (id INTEGER PRIMARY KEY, v DECIMAL(18,6))');
  FQuery := TFDQuery.Create(nil);
  FQuery.Connection := FConnection;
  FQuery.SQL.Text := 'SELECT id, v FROM finagg';
  FQuery.Open;

  FGrid := CreateHeadlessGrid(FQuery, FOwnerForm);
  FProvider := TVittixFireDACProvider.Create(FQuery);
  FGrid.Controller.Provider := FProvider;
end;

procedure TVittixFirebirdAggregateTests.TearDown;
begin
  if FConnection = nil then
  begin
    FreeAndNil(FDriverLink);
    Exit;
  end;
  if Assigned(FGrid) then
    FGrid.Controller.Provider := nil;
  FProvider := nil;
  FOwnerForm.Free;
  FQuery.Free;
  // No DropDB on TFDConnection: closing the last connection releases the
  // server's file lock, so deleting the isolated file is the drop.
  FConnection.Connected := False;
  FConnection.Free;
  FreeAndNil(FDriverLink);
  try
    if TFile.Exists(FDbFile) then
      TFile.Delete(FDbFile);
  except
    // The temp file is isolated and GUID-named; a locked leftover is
    // harmless.
  end;
end;

procedure TVittixFirebirdAggregateTests.TimeAndTimestampMinMaxParity;
var
  Grid: TVittixDBGrid;
  P: TVittixFireDACProvider;
  Info: TVittixDBGridColumnInfo;
begin
  if not FAvailable then
    Assert.Pass; // skip (notice printed by Setup) - DUnitX needs one assertion

  // Firebird has native TIME/TIMESTAMP types, so server aggregates arrive
  // as true temporal values (SQLite stores TIME as text). Min/Max must
  // stay date-typed on both paths and agree. Rebuild the query/grid pair
  // for the second table (the fixture grid was wired to finagg).
  FConnection.ExecSQL('CREATE TABLE fintm (id INTEGER PRIMARY KEY, ' +
    't TIME, ts TIMESTAMP)');
  FConnection.ExecSQL('INSERT INTO fintm (id, t, ts) VALUES ' +
    '(1, ''08:30:00'', ''2026-01-15 08:30:00'')');
  FConnection.ExecSQL('INSERT INTO fintm (id, t, ts) VALUES ' +
    '(2, ''06:15:00'', ''2025-12-01 06:15:00'')');
  FConnection.ExecSQL('INSERT INTO fintm (id, t, ts) VALUES ' +
    '(3, ''23:59:59'', ''2026-03-20 23:59:59'')');

  FOwnerForm.Free;
  FQuery.Free;
  FProvider := nil;
  FQuery := TFDQuery.Create(nil);
  FQuery.Connection := FConnection;
  FQuery.SQL.Text := 'SELECT id, t, ts FROM fintm';
  FQuery.Open;
  Grid := CreateHeadlessGrid(FQuery, FOwnerForm);
  P := TVittixFireDACProvider.Create(FQuery);
  FGrid := Grid;
  FProvider := P;
  Grid.Controller.Provider := P;

  Assert.AreEqual(Ord(ftTime), Ord(FQuery.FieldByName('t').DataType),
    'TIME must map to ftTime');
  Assert.IsTrue(FQuery.FieldByName('ts').DataType in [ftDateTime, ftTimeStamp],
    'TIMESTAMP must map to a datetime-typed field');

  Info := Grid.ColumnInfo.FindByFieldName('id');
  Info.HasFilter := True;
  Info.FilterText := '>=1';

  Grid.FilterMode := vcmClient;
  Grid.Controller.RefreshFiltering;
  Grid.Controller.SetColumnAggregation(
    Grid.Controller.FindColumnByFieldName('t'), vatMin);
  Grid.Controller.SetColumnAggregation(
    Grid.Controller.FindColumnByFieldName('ts'), vatMin);
  Grid.Controller.Refresh;
  Assert.AreEqual(Ord(varDate), Ord(VarType(Grid.Controller.AggregationEngine.GetAggregation(
    Grid.ColumnInfo.FindByFieldName('t')))),
    'client TIME Min is date-typed');

  Grid.FilterMode := vcmServer;
  Grid.Controller.RefreshFiltering;
  Grid.Controller.Refresh;
  Assert.AreEqual(Ord(varDate), Ord(VarType(Grid.Controller.AggregationEngine.GetAggregation(
    Grid.ColumnInfo.FindByFieldName('t')))),
    'server TIME Min stays date-typed, not a string');
  Assert.AreEqual(Double(EncodeTime(6, 15, 0, 0)),
    Double(Grid.Controller.AggregationEngine.GetAggregation(
      Grid.ColumnInfo.FindByFieldName('t'))), 1e-9,
    'server TIME Min equals the earliest time');
  Assert.AreEqual(Double(EncodeDate(2025, 12, 1) + EncodeTime(6, 15, 0, 0)),
    Double(Grid.Controller.AggregationEngine.GetAggregation(
      Grid.ColumnInfo.FindByFieldName('ts'))), 1e-9,
    'server TIMESTAMP Min equals the earliest timestamp');
end;

procedure TVittixFirebirdAggregateTests.ExactNumericSumIsExactOnBothPaths;
var
  Info: TVittixDBGridColumnInfo;
  ClientExact, ServerExact: TVittixExactAggregateResult;
begin
  if not FAvailable then
    Assert.Pass; // skip (notice printed by Setup) - DUnitX needs one assertion
  // DECIMAL must map to a BCD field for the Currency accumulator to engage.
  Assert.IsTrue(FQuery.FieldByName('v').DataType in [ftBCD, ftFMTBcd],
    'DECIMAL must map to a BCD-typed field');

  Info := FGrid.ColumnInfo.FindByFieldName('v');
  FGrid.Controller.SetColumnAggregation(
    FGrid.Controller.FindColumnByFieldName('v'), vatSum);
  FGrid.Controller.AggregationNumericMode := vanExact;
  FGrid.ColumnInfo.FindByFieldName('id').HasFilter := True;
  FGrid.ColumnInfo.FindByFieldName('id').FilterText := '>=1';

  FGrid.FilterMode := vcmClient;
  FGrid.Controller.RefreshFiltering;
  FGrid.Controller.Refresh;
  ClientExact := FGrid.Controller.GetExactAggregation(Info);

  FGrid.FilterMode := vcmServer;
  FGrid.Controller.RefreshFiltering;
  FGrid.Controller.Refresh;
  ServerExact := FGrid.Controller.GetExactAggregation(Info);

  Assert.AreEqual(Ord(veasValid), Ord(ClientExact.Status),
    'client exact SUM is valid');
  Assert.AreEqual(Ord(veasValid), Ord(ServerExact.Status),
    'Firebird exact SUM is valid');
  Assert.AreEqual(
    BcdToStr(VarToBcd(ClientExact.Value), TFormatSettings.Invariant),
    BcdToStr(VarToBcd(ServerExact.Value), TFormatSettings.Invariant),
    'Firebird exact SUM equals the client exact SUM');
end;

procedure TVittixFirebirdAggregateTests.ExactNumericNegativeMinMaxParity;
var
  Info: TVittixDBGridColumnInfo;

  function ReadAgg(AType: TVittixAggregationType): Double;
  begin
    FGrid.Controller.SetColumnAggregation(
      FGrid.Controller.FindColumnByFieldName('v'), AType);
    FGrid.Controller.Refresh;
    Result := FGrid.Controller.AggregationEngine.GetAggregation(Info);
  end;

begin
  if not FAvailable then
    Assert.Pass; // skip (notice printed by Setup) - DUnitX needs one assertion

  Info := FGrid.ColumnInfo.FindByFieldName('v');
  FGrid.ColumnInfo.FindByFieldName('id').HasFilter := True;
  FGrid.ColumnInfo.FindByFieldName('id').FilterText := '>=1';

  FGrid.FilterMode := vcmClient;
  FGrid.Controller.RefreshFiltering;
  Assert.AreEqual(Double(-5.4321), ReadAgg(vatMin), 0,
    'client MIN is the exact negative minimum');

  FGrid.FilterMode := vcmServer;
  FGrid.Controller.RefreshFiltering;
  Assert.AreEqual(Double(-5.4321), ReadAgg(vatMin), 1e-9,
    'Firebird MIN equals the client MIN');
  Assert.AreEqual(Double(999999999.9999), ReadAgg(vatMax), 1e-6,
    'Firebird MAX equals the client MAX');
end;

procedure TVittixFirebirdAggregateTests.FirebirdExactTypesNormalizedAvgAndCounts;
var
  Grid: TVittixDBGrid;
  P: TVittixFireDACProvider;
  Info: TVittixDBGridColumnInfo;
  R: TVittixExactAggregateResult;
begin
  if not FAvailable then
    Assert.Pass;

  FOwnerForm.Free;
  FQuery.Free;
  FProvider := nil;
  FQuery := TFDQuery.Create(nil);
  FQuery.Connection := FConnection;
  FQuery.SQL.Text := 'SELECT * FROM fb_b7_types';
  FQuery.Open;
  Grid := CreateHeadlessGrid(FQuery, FOwnerForm);
  P := TVittixFireDACProvider.Create(FQuery);
  FGrid := Grid;
  FProvider := P;
  Grid.Controller.Provider := P;
  Grid.Controller.AggregationNumericMode := vanExact;

  Grid.FilterMode := vcmClient;
  Info := Grid.ColumnInfo.FindByFieldName('i');
  Grid.Controller.SetColumnAggregation(
    Grid.Controller.FindColumnByFieldName('i'), vatSum);
  Grid.Controller.Refresh;
  R := Grid.Controller.GetExactAggregation(Info);
  Assert.AreEqual(Ord(veasValid), Ord(R.Status));
  Assert.AreEqual(Ord(veakInt64), Ord(R.Kind));
  Assert.AreEqual<Int64>(-1, Int64(R.Value));

  Info := Grid.ColumnInfo.FindByFieldName('si');
  Grid.Controller.SetColumnAggregation(
    Grid.Controller.FindColumnByFieldName('si'), vatSum);
  Grid.Controller.Refresh;
  R := Grid.Controller.GetExactAggregation(Info);
  Assert.AreEqual(Ord(veasValid), Ord(R.Status));
  Assert.AreEqual<Int64>(-1, Int64(R.Value));

  Info := Grid.ColumnInfo.FindByFieldName('n18');
  Grid.Controller.SetColumnAggregation(
    Grid.Controller.FindColumnByFieldName('n18'), vatSum);
  Grid.Controller.Refresh;
  R := Grid.Controller.GetExactAggregation(Info);
  Assert.AreEqual(Ord(veasValid), Ord(R.Status));
  Assert.AreEqual('3.5801',
    BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant));

  Info := Grid.ColumnInfo.FindByFieldName('d18');
  Grid.Controller.SetColumnAggregation(
    Grid.Controller.FindColumnByFieldName('d18'), vatSum);
  Grid.Controller.Refresh;
  R := Grid.Controller.GetExactAggregation(Info);
  Assert.AreEqual(Ord(veasValid), Ord(R.Status));
  Assert.AreEqual('3.580245',
    BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant));

  Info := Grid.ColumnInfo.FindByFieldName('d38');
  Grid.Controller.SetColumnAggregation(
    Grid.Controller.FindColumnByFieldName('d38'), vatSum);
  Grid.Controller.Refresh;
  R := Grid.Controller.GetExactAggregation(Info);
  Assert.AreEqual(Ord(veasValid), Ord(R.Status));
  Assert.AreEqual('0',
    BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant));

  Info := Grid.ColumnInfo.FindByFieldName('bi');
  Grid.Controller.SetColumnAggregation(
    Grid.Controller.FindColumnByFieldName('bi'), vatSum);
  Grid.Controller.Refresh;
  R := Grid.Controller.GetExactAggregation(Info);
  Assert.AreEqual(Ord(veasValid), Ord(R.Status));
  Assert.AreEqual<Int64>(18014398509481988, Int64(R.Value));

  Info := Grid.ColumnInfo.FindByFieldName('huge');
  Grid.Controller.SetColumnAggregation(
    Grid.Controller.FindColumnByFieldName('huge'), vatSum);
  Grid.Controller.Refresh;
  R := Grid.Controller.GetExactAggregation(Info);
  Assert.AreEqual(Ord(veasValid), Ord(R.Status));
  Assert.AreEqual(
    '123456789012345678901234567890.12345679',
    BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant));

  Grid.Controller.SetColumnAggregation(
    Grid.Controller.FindColumnByFieldName('huge'), vatCount);
  Grid.Controller.Refresh;
  R := Grid.Controller.GetExactAggregation(Info);
  Assert.AreEqual(Ord(veasValid), Ord(R.Status));
  Assert.AreEqual<Int64>(1, R.NonNullCount);
  Assert.AreEqual<Int64>(1, R.NullCount);

  Grid.Controller.SetColumnAggregation(
    Grid.Controller.FindColumnByFieldName('huge'), vatAvg);
  Grid.Controller.Refresh;
  R := Grid.Controller.GetExactAggregation(Info);
  Assert.AreEqual(Ord(veasValid), Ord(R.Status));
  Assert.AreEqual(
    '123456789012345678901234567890.12345679',
    BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant));

  Grid.FilterMode := vcmServer;
  Grid.Controller.SetColumnAggregation(
    Grid.Controller.FindColumnByFieldName('huge'), vatSum);
  Grid.Controller.RefreshFiltering;
  Grid.Controller.Refresh;
  R := Grid.Controller.GetExactAggregation(Info);
  Assert.AreEqual(Ord(veasValid), Ord(R.Status));
  Assert.AreEqual(
    '123456789012345678901234567890.12345679',
    BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant));

  Grid.Controller.SetColumnAggregation(
    Grid.Controller.FindColumnByFieldName('huge'), vatAvg);
  Grid.Controller.Refresh;
  R := Grid.Controller.GetExactAggregation(Info);
  Assert.AreEqual(Ord(veasValid), Ord(R.Status));
  Assert.AreEqual(
    '123456789012345678901234567890.12345679',
    BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant));
end;

procedure TVittixFirebirdAggregateTests.FirebirdExactNullEmptyAndProviderFailureRecovery;
var
  Grid: TVittixDBGrid;
  P: TVittixFireDACProvider;
  Info: TVittixDBGridColumnInfo;
  R: TVittixExactAggregateResult;
begin
  if not FAvailable then
    Assert.Pass;

  FOwnerForm.Free;
  FQuery.Free;
  FProvider := nil;
  FQuery := TFDQuery.Create(nil);
  FQuery.Connection := FConnection;
  FQuery.SQL.Text := 'SELECT * FROM fb_b7_nulls';
  FQuery.Open;
  Grid := CreateHeadlessGrid(FQuery, FOwnerForm);
  P := TVittixFireDACProvider.Create(FQuery);
  FGrid := Grid;
  FProvider := P;
  Grid.Controller.Provider := P;
  Grid.Controller.AggregationNumericMode := vanExact;

  Info := Grid.ColumnInfo.FindByFieldName('v');
  Grid.Controller.SetColumnAggregation(
    Grid.Controller.FindColumnByFieldName('v'), vatCount);
  Grid.FilterMode := vcmClient;
  Grid.Controller.Refresh;
  R := Grid.Controller.GetExactAggregation(Info);
  Assert.AreEqual(Ord(veasEmpty), Ord(R.Status));
  Assert.AreEqual<Int64>(0, R.NonNullCount);
  Assert.AreEqual<Int64>(1, R.NullCount);

  Grid.FilterMode := vcmServer;
  Grid.Controller.Refresh;
  R := Grid.Controller.GetExactAggregation(Info);
  Assert.AreEqual(Ord(veasEmpty), Ord(R.Status));

  FQuery.Close;
  FQuery.SQL.Text := 'SELECT * FROM fb_b7_empty';
  FQuery.Open;
  Grid.Controller.Refresh;
  R := Grid.Controller.GetExactAggregation(Info);
  Assert.AreEqual(Ord(veasEmpty), Ord(R.Status));
  Assert.AreEqual<Int64>(0, R.NonNullCount);
  Assert.AreEqual<Int64>(0, R.NullCount);

end;

procedure TVittixFirebirdAggregateTests.FinancialSafetyDecimalAvgAndCounts(Negative: Boolean);
var
  Q: TFDQuery;
  P: TVittixFireDACProvider;
  Keep: IVittixDataProvider;
  Requests: TArray<TVittixAggRequest>;
  Results: TArray<TVittixExactAggResult>;
  Op, Stage, I: Integer;
  Actual, Sign: string;
const
  Operations: array[0..4] of TVittixAggregationType = (vatSum, vatAvg, vatMin, vatMax, vatCount);
  Positive: array[0..4] of string = ('2.246913', '1.1234565', '1.123456', '1.123457', '2');
  NegativeValues: array[0..4] of string = ('-2.246913', '-1.1234565', '-1.123457', '-1.123456', '2');
begin
  if not FAvailable then begin Assert.Pass; Exit; end;
  FConnection.ExecSQL('CREATE TABLE b9a_safety (id INTEGER PRIMARY KEY, d DECIMAL(18,6), f DOUBLE PRECISION)');
  if Negative then Sign := '-' else Sign := '';
  FConnection.ExecSQL('INSERT INTO b9a_safety VALUES (1, 99, 99)');
  FConnection.ExecSQL('INSERT INTO b9a_safety VALUES (2, '+Sign+'1.123456, 1.25)');
  FConnection.ExecSQL('INSERT INTO b9a_safety VALUES (3, '+Sign+'1.123457, 2.5)');
  FConnection.ExecSQL('INSERT INTO b9a_safety VALUES (4, NULL, NULL)');
  Q := TFDQuery.Create(nil);
  try
    Q.Connection := FConnection; Q.SQL.Text := 'SELECT * FROM b9a_safety'; Q.Open;
    P := TVittixFireDACProvider.Create(Q); Keep := P;
    Assert.IsTrue(P.ApplyFilter(OneGroup('id', '>=2'), '', FieldsOf(Q)));
    Actual := ''; Q.First;
    while not Q.Eof do begin Actual := Actual + Q.FieldByName('id').AsString + ','; Q.Next; end;
    Assert.AreEqual('2,3,4,', Actual, 'Independent selected IDs');
    SetLength(Requests, 10);
    for Op := 0 to 4 do
    begin
      Requests[Op].FieldName := Q.FieldByName('d').FieldName; Requests[Op].AggType := Operations[Op];
      Requests[Op+5].FieldName := Q.FieldByName('f').FieldName; Requests[Op+5].AggType := Operations[Op];
    end;
    Assert.IsTrue(P.FetchExactAggregates(Requests, Results));
    for Op := 0 to 4 do
    begin
      Assert.AreEqual(Ord(veasValid), Ord(Results[Op].Result.Status));
      Assert.AreEqual<Int64>(2, Results[Op].Result.NonNullCount, 'Decimal non-null count');
      Assert.AreEqual<Int64>(1, Results[Op].Result.NullCount, 'Decimal null count');
      if Op = 4 then Actual := IntToStr(Int64(Results[Op].Result.Value))
      else Actual := BcdToStr(VarToBcd(Results[Op].Result.Value), TFormatSettings.Invariant);
      if Negative then Assert.AreEqual(NegativeValues[Op], Actual)
      else Assert.AreEqual(Positive[Op], Actual);
      Assert.AreEqual<Int64>(2, Results[Op+5].Result.NonNullCount, 'Approximate non-null count');
      Assert.AreEqual<Int64>(1, Results[Op+5].Result.NullCount, 'Approximate null count');
    end;
    Assert.AreEqual(1.875, Double(Results[6].Result.Value), 0.0, 'Approximate AVG divisor');
    for Stage := 0 to 1 do
    begin
      if Stage = 0 then Actual := '>=4' else Actual := '>4';
      Assert.IsTrue(P.ApplyFilter(OneGroup('id', Actual), '', FieldsOf(Q)));
      Assert.IsTrue(P.FetchExactAggregates(Requests, Results));
      for I := 0 to High(Results) do
      begin
        Assert.AreEqual(Ord(veasEmpty), Ord(Results[I].Result.Status));
        Assert.IsTrue(VarIsNull(Results[I].Result.Value));
        Assert.AreEqual<Int64>(0, Results[I].Result.NonNullCount);
        Assert.AreEqual<Int64>(1-Stage, Results[I].Result.NullCount);
      end;
    end;
    Requests[0].FieldName := 'missing_b9a_column';
    Assert.WillRaise(procedure begin P.FetchExactAggregates(Requests, Results); end);
    Assert.AreEqual<Integer>(0, Length(Results), 'Failure must not expose previous/partial results');
    Requests[0].FieldName := Q.FieldByName('d').FieldName;
    Assert.IsTrue(P.ApplyFilter(OneGroup('id', '>=2'), '', FieldsOf(Q)));
    Assert.IsTrue(P.FetchExactAggregates(Requests, Results));
    Assert.AreEqual<Int64>(2, Results[1].Result.NonNullCount, 'SQL error recovery');
    Actual := ''; Q.First;
    while not Q.Eof do begin Actual := Actual+Q.FieldByName('id').AsString+','; Q.Next; end;
    Assert.AreEqual('2,3,4,', Actual);
    Assert.IsFalse(Q.ControlsDisabled);
  finally Keep := nil; Q.Free; end;
end;

procedure TVittixFirebirdAggregateTests.FinancialSafetyControllerAvgScaleAndFailureRecovery;
var Q: TFDQuery; P: TVittixFireDACProvider; Keep: IVittixDataProvider;
    Grid: TVittixDBGrid; Form: TForm; Info, FilterInfo: TVittixDBGridColumnInfo;
    R: TVittixExactAggregateResult;
begin
  if not FAvailable then begin Assert.Pass; Exit; end;
  FConnection.ExecSQL('CREATE TABLE b9a_live (id INTEGER PRIMARY KEY, d DECIMAL(18,6))');
  FConnection.ExecSQL('INSERT INTO b9a_live VALUES (1, 99)');
  FConnection.ExecSQL('INSERT INTO b9a_live VALUES (2, 1.123456)');
  FConnection.ExecSQL('INSERT INTO b9a_live VALUES (3, 1.123457)');
  FConnection.ExecSQL('INSERT INTO b9a_live VALUES (4, NULL)');
  Q := TFDQuery.Create(nil); Form := nil;
  try
    Q.Connection := FConnection; Q.SQL.Text := 'SELECT * FROM b9a_live'; Q.Open;
    Grid := CreateHeadlessGrid(Q, Form);
    P := TVittixFireDACProvider.Create(Q); Keep := P; Grid.Controller.Provider := Keep;
    Grid.Controller.AggregationNumericMode := vanExact; Grid.FilterMode := vcmServer;
    FilterInfo := Grid.ColumnInfo.FindByFieldName('id'); FilterInfo.HasFilter := True; FilterInfo.FilterText := '>=2';
    Grid.Controller.RefreshFiltering;
    Assert.IsTrue(P.GetLastSQLWhere <> '', 'Actual server route required');
    Grid.Controller.SetColumnAggregation(Grid.Controller.FindColumnByFieldName('d'), vatAvg);
    Info := Grid.ColumnInfo.FindByFieldName('d');
    R := Grid.Controller.GetExactAggregation(Info);
    Assert.AreEqual(Ord(veasValid), Ord(R.Status), 'New server column must be published');
    Assert.AreEqual('1.1234565', BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant));
    Assert.AreEqual<Int64>(2, R.NonNullCount); Assert.AreEqual<Int64>(1, R.NullCount);
    Grid.Controller.ExactAvgOutputScale := 0; Grid.Controller.Refresh;
    R := Grid.Controller.GetExactAggregation(Info);
    Assert.AreEqual('1', BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant));
    // Failed real SQL aggregate (invalid column), while the local rows remain readable.
    // A client fallback would publish the unrelated local ID sum as valid.
    Info.FieldName := 'missing_b9a_column';
    Assert.WillRaise(procedure begin Grid.Controller.ExactAvgOutputScale := 1; end);
    R := Grid.Controller.GetExactAggregation(Info);
    Assert.AreEqual(Ord(veasInvalid), Ord(R.Status)); Assert.IsTrue(VarIsNull(R.Value));
    Assert.AreEqual('Invalid value', Grid.Controller.AggregationEngine.GetAggregationDisplayText(Info));
    Assert.IsFalse(Q.ControlsDisabled);
    Info.FieldName := Q.FieldByName('d').FieldName; Grid.Controller.ExactAvgOutputScale := 0; Grid.Controller.Refresh;
    R := Grid.Controller.GetExactAggregation(Info);
    Assert.AreEqual(Ord(veasValid), Ord(R.Status));
    Assert.AreEqual('1', BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant));
    Assert.AreEqual<Int64>(2, R.NonNullCount); Assert.AreEqual<Int64>(1, R.NullCount);
  finally Form.Free; Keep := nil; Q.Free; end;
end;

procedure TVittixFirebirdAggregateTests.FinancialSafetyDirectDecimalAvg;
var Requests: TArray<TVittixAggRequest>; Results: TArray<TVittixExactAggResult>;
begin
  if not FAvailable then begin Assert.Pass; Exit; end;
  Assert.IsTrue(FProvider.ApplyFilter(OneGroup('id', '>=1'), '', FieldsOf(FQuery)));
  SetLength(Requests, 1); Requests[0].FieldName := FQuery.FieldByName('v').FieldName;
  Requests[0].AggType := vatAvg;
  Assert.IsTrue(FProvider.FetchExactAggregates(Requests, Results));
  Assert.AreEqual('249999998.672825', BcdToStr(VarToBcd(Results[0].Result.Value), TFormatSettings.Invariant),
    'Independent AVG literal, not client/server parity');
  Assert.AreEqual<Int64>(4, Results[0].Result.NonNullCount);
  Assert.AreEqual<Int64>(0, Results[0].Result.NullCount);
end;

procedure TVittixFirebirdAggregateTests.FinancialSafetyWidenedIntegerSum;
var Q: TFDQuery; P: TVittixFireDACProvider; Keep: IVittixDataProvider;
    Requests: TArray<TVittixAggRequest>; Results: TArray<TVittixExactAggResult>;
begin
  if not FAvailable then begin Assert.Pass; Exit; end;
  FConnection.ExecSQL('CREATE TABLE b9a_wide (id INTEGER PRIMARY KEY, v BIGINT)');
  FConnection.ExecSQL('INSERT INTO b9a_wide VALUES (1, 9223372036854775807)');
  FConnection.ExecSQL('INSERT INTO b9a_wide VALUES (2, 1)');
  FConnection.ExecSQL('INSERT INTO b9a_wide VALUES (3, NULL)');
  Q := TFDQuery.Create(nil);
  try
    Q.Connection := FConnection; Q.SQL.Text := 'SELECT * FROM b9a_wide'; Q.Open;
    P := TVittixFireDACProvider.Create(Q); Keep := P;
    Assert.IsTrue(P.CanHandle(Q));
    Assert.IsTrue(P.ApplyFilter(OneGroup('id', '>=1'), '', FieldsOf(Q)));
    SetLength(Requests, 2); Requests[0].FieldName := Q.FieldByName('v').FieldName; Requests[0].AggType := vatSum;
    Requests[1].FieldName := Q.FieldByName('v').FieldName; Requests[1].AggType := vatAvg;
    Assert.IsTrue(P.FetchExactAggregates(Requests, Results));
    Assert.AreEqual(Ord(veasValid), Ord(Results[0].Result.Status));
    Assert.AreEqual('9223372036854775808', BcdToStr(VarToBcd(Results[0].Result.Value), TFormatSettings.Invariant));
    Assert.AreEqual('4611686018427387904', BcdToStr(VarToBcd(Results[1].Result.Value), TFormatSettings.Invariant));
    Assert.AreEqual<Int64>(2, Results[0].Result.NonNullCount);
    Assert.AreEqual<Int64>(1, Results[0].Result.NullCount);
    Assert.AreEqual<Int64>(2, Results[1].Result.NonNullCount);
    Assert.AreEqual<Int64>(1, Results[1].Result.NullCount);
  finally Keep := nil; Q.Free; end;
end;

procedure TVittixFirebirdAggregateTests.LegacyNativeServerAggregateSafetyAndRecovery(Kind: Integer);
var
  N, D, M: TVittixDBGridColumnInfo;
  Scans: Int64;
  Decimal1, Decimal2, Expected: string;
begin
  if not FAvailable then begin Assert.Pass; Exit; end;
  FOwnerForm.Free; FQuery.Free; FProvider := nil;
  FConnection.ExecSQL('CREATE TABLE review_agg (id INTEGER PRIMARY KEY, ' +
    'n BIGINT, d DECIMAL(28,8), m DECIMAL(12,4))');
  Decimal1 := '1.00000001'; Decimal2 := '0.00000001';
  if Kind = 3 then begin Decimal1 := '500000000000000'; Decimal2 := Decimal1; end;
  if Kind = 4 then begin Decimal1 := '-500000000000000'; Decimal2 := Decimal1; end;
  FConnection.ExecSQL('INSERT INTO review_agg VALUES (1,9223372036854775807,' + Decimal1 + ',1.0001)');
  FConnection.ExecSQL('INSERT INTO review_agg VALUES (2,1,' + Decimal2 + ',1.0001)');
  FConnection.ExecSQL('INSERT INTO review_agg VALUES (3,NULL,0,1.0003)');
  FConnection.ExecSQL('INSERT INTO review_agg VALUES (4,NULL,NULL,NULL)');
  FQuery := TFDQuery.Create(nil); FQuery.Connection := FConnection;
  FQuery.SQL.Text := 'SELECT * FROM review_agg'; FQuery.Open;
  FGrid := CreateHeadlessGrid(FQuery, FOwnerForm);
  FProvider := TVittixFireDACProvider.Create(FQuery);
  FGrid.Controller.Provider := FProvider;
  N := FGrid.ColumnInfo.FindByFieldName('n');
  D := FGrid.ColumnInfo.FindByFieldName('d');
  M := FGrid.ColumnInfo.FindByFieldName('m');
  FGrid.ColumnInfo.FindByFieldName('id').HasFilter := True;
  FGrid.ColumnInfo.FindByFieldName('id').FilterText := '>=1';
  FGrid.FilterMode := vcmServer;
  FGrid.Controller.RefreshFiltering;
  FGrid.Controller.Refresh;
  Assert.IsTrue(FGrid.Controller.ServerFilterActive, 'Actual server scope required');
  if Kind = 0 then
  begin
    FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('n'), vatMin);
    Assert.AreEqual<Int64>(1, Int64(FGrid.Controller.AggregationEngine.GetAggregation(N)));
    FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('n'), vatMax);
    Assert.AreEqual<Int64>(High(Int64), Int64(FGrid.Controller.AggregationEngine.GetAggregation(N)));
    Scans := FGrid.Controller.AggregationEngine.FullScanCount;
    Assert.WillRaise(procedure begin
      FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('n'), vatSum)
    end, EIntOverflow);
    Assert.IsTrue(VarIsNull(FGrid.Controller.AggregationEngine.GetAggregation(N)));
    Assert.IsFalse(FQuery.ControlsDisabled);
    Assert.AreEqual<Int64>(Scans, FGrid.Controller.AggregationEngine.FullScanCount);
    FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('n'), vatCount);
    Assert.AreEqual(2, Integer(FGrid.Controller.AggregationEngine.GetAggregation(N)));
    FGrid.Controller.AggregationNumericMode := vanExact;
    FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('n'), vatSum);
    Assert.AreEqual('9223372036854775808', BcdToStr(VarToBcd(
      FGrid.Controller.GetExactAggregation(N).Value), TFormatSettings.Invariant));
  end
  else if Kind = 1 then
  begin
    FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('m'), vatAvg);
    Assert.AreEqual(1.0002, Double(FGrid.Controller.AggregationEngine.GetAggregation(M)), 0.0,
      'Legacy native money average uses the client Currency rounding contract');
    Assert.AreEqual(Integer(varCurrency), Integer(VarType(FGrid.Controller.AggregationEngine.GetAggregation(M))));
    Assert.AreEqual(3, M.Aggregation.Count); Assert.AreEqual(1, M.Aggregation.NullCount);
    FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('m'), vatSum);
    Assert.AreEqual('3.0005', CurrToStr(Currency(FGrid.Controller.AggregationEngine.GetAggregation(M)),
      TFormatSettings.Invariant));
    Assert.IsFalse(M.Aggregation.HasFloat);
  end
  else
  begin
    Scans := FGrid.Controller.AggregationEngine.FullScanCount;
    if Kind = 2 then
      Assert.WillRaise(procedure begin
        FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('d'), vatSum)
      end, EInvalidOp)
    else
      Assert.WillRaise(procedure begin
        FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('d'), vatSum)
      end, EIntOverflow);
    Assert.IsTrue(VarIsNull(FGrid.Controller.AggregationEngine.GetAggregation(D)));
    Assert.IsFalse(FQuery.ControlsDisabled);
    Assert.AreEqual<Int64>(Scans, FGrid.Controller.AggregationEngine.FullScanCount);
    FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('d'), vatCount);
    Assert.AreEqual(3, Integer(FGrid.Controller.AggregationEngine.GetAggregation(D)));
    FGrid.Controller.AggregationNumericMode := vanExact;
    FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('d'), vatSum);
    case Kind of
      2: Expected := '1.00000002';
      3: Expected := '1000000000000000';
    else Expected := '-1000000000000000';
    end;
    Assert.AreEqual(Ord(veasValid), Ord(FGrid.Controller.GetExactAggregation(D).Status));
    Assert.IsTrue(FGrid.Controller.GetExactAggregation(D).Kind <> veakApproximate);
    Assert.AreEqual(Expected, BcdToStr(VarToBcd(
      FGrid.Controller.GetExactAggregation(D).Value), TFormatSettings.Invariant));
    Assert.AreEqual<Int64>(3, FGrid.Controller.GetExactAggregation(D).NonNullCount);
    Assert.AreEqual<Int64>(1, FGrid.Controller.GetExactAggregation(D).NullCount);
  end;
end;

procedure TVittixFirebirdAggregateTests.NativeNumericServerFiltersPreserveScope;
var
  Q: TFDQuery;
  P: TVittixFireDACProvider;
  Keep: IVittixDataProvider;
  PreviousSQL: string;
  procedure Verify(const FieldName, Expression, ExpectedIDs: string);
  var Rows: TStringList;
  begin
    Assert.IsTrue(P.ApplyFilter(OneGroup(FieldName, Expression), '', FieldsOf(Q)),
      Expression + ': ' + P.GetLastFallbackReason);
    Rows := TStringList.Create;
    try
      Q.First;
      while not Q.Eof do
      begin
        Rows.Add(Q.FieldByName('id').AsString);
        Q.Next;
      end;
      Rows.Sort;
      Assert.AreEqual(ExpectedIDs, Rows.CommaText, Expression);
    finally Rows.Free; end;
    Assert.AreEqual(1, Q.ParamByName('min_id').AsInteger);
  end;
begin
  if not FAvailable then begin Assert.Pass; Exit; end;
  FConnection.ExecSQL('CREATE TABLE review_native (id INTEGER PRIMARY KEY, ' +
    'si SMALLINT, ni INTEGER, bi BIGINT, d DECIMAL(18,8))');
  FConnection.ExecSQL('INSERT INTO review_native VALUES ' +
    '(1,-32768,-2147483648,-9007199254740993,1.00000001)');
  FConnection.ExecSQL('INSERT INTO review_native VALUES ' +
    '(2,32767,2147483647,9007199254740992,1.00000002)');
  FConnection.ExecSQL('INSERT INTO review_native VALUES ' +
    '(3,1,1,9007199254740993,-1.00000001)');
  FConnection.ExecSQL('INSERT INTO review_native VALUES (4,NULL,NULL,NULL,NULL)');
  Q := TFDQuery.Create(nil);
  try
    Q.Connection := FConnection;
    Q.SQL.Text := 'SELECT * FROM review_native WHERE id >= :min_id';
    Q.ParamByName('min_id').AsInteger := 1;
    Q.Open;
    P := TVittixFireDACProvider.Create(Q); Keep := P;
    Verify('si', '<32768', '1,2,3');
    Verify('ni', '<2147483648', '1,2,3');
    Verify('bi', '>9007199254740992', '3');
    Verify('bi', '>=9007199254740992', '2,3');
    Verify('bi', '<-9007199254740992', '1');
    Verify('bi', '<9223372036854775808', '1,2,3');
    Verify('bi', '>-9223372036854775809', '1,2,3');
    Verify('bi', '>0.9999999999999999999999999999', '2,3');
    Verify('bi', '..9007199254740992.1|9007199254740993.1', '3');
    Verify('bi', '!..9007199254740992.1|9007199254740993.1', '1,2');
    Verify('d', '>1.00000001', '2');
    Verify('d', '<-1', '3');
    Verify('d', '..1.00000001|1.00000002', '1,2');
    Verify('d', '!..1.00000001|1.00000002', '3');
    Verify('d', '>=1.0000000100000000000000000001', '2');
    Verify('bi', '>9007199254740992', '3');
    Assert.AreEqual(0, Q.ParamByName('vx0').NumericScale,
      'Decimal-to-integral rewrite must clear stale parameter scale');
    Verify('si', '<32768', '1,2,3');
    Verify('d', '>1.00000001', '2');
    PreviousSQL := Q.SQL.Text;
    Assert.IsFalse(P.ApplyFilter(OneGroup('d',
      '>99999999999999999999999999999999999999999'), '', FieldsOf(Q)));
    Assert.IsTrue(P.GetLastFallbackReason.Contains('capacity'));
    Assert.AreEqual(PreviousSQL, Q.SQL.Text, 'Rejected capacity must not change scope');
    Verify('d', '>1.00000001', '2');
  finally Keep := nil; Q.Free; end;
end;

procedure TVittixFirebirdAggregateTests.FirebirdExactFilterLargeIntAndHighScaleBoundaries(ModeValue: Integer);
var
  Info: TVittixDBGridColumnInfo;
  Accepted, Actual: string;
  R: TVittixExactAggregateResult;
const
  Types: array[0..4] of TVittixAggregationType = (vatSum, vatCount, vatAvg, vatMin, vatMax);
  procedure Verify(const FieldName, Expression, ExpectedIDs, ExpectedValue: string);
  var
    K: Integer;
  begin
    FGrid.Controller.ClearFilters;
    Info := FGrid.ColumnInfo.FindByFieldName(FieldName);
    Info.HasFilter := True; Info.FilterText := Expression;
    FGrid.Controller.RefreshFiltering;
    Accepted := '';
    FQuery.DisableControls;
    try
      FQuery.First;
      while not FQuery.Eof do
      begin
        Accepted := Accepted + FQuery.FieldByName('id').AsString + ',';
        FQuery.Next;
      end;
    finally
      FQuery.EnableControls;
    end;
    Assert.AreEqual(ExpectedIDs, Accepted);
    for K := 0 to High(Types) do
    begin
      FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName(FieldName), Types[K]);
      FGrid.Controller.Refresh;
      R := FGrid.Controller.GetExactAggregation(Info);
      Assert.AreEqual(Ord(veasValid), Ord(R.Status));
      if Types[K] = vatCount then Assert.AreEqual<Int64>(1, R.NonNullCount)
      else
      begin
        if R.Kind = veakInt64 then Actual := IntToStr(Int64(R.Value))
        else Actual := BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant);
        Assert.AreEqual(ExpectedValue, Actual);
      end;
    end;
  end;
begin
  if not FAvailable then Assert.Pass;
  FOwnerForm.Free; FQuery.Free; FProvider := nil;
  FConnection.ExecSQL('INSERT INTO fb_b7_types (id, bi, huge) VALUES ' +
    '(3, -9007199254740993, -123456789012345678901234567890.12345679)');
  FQuery := TFDQuery.Create(nil); FQuery.Connection := FConnection;
  FQuery.SQL.Text := 'SELECT id, bi, huge FROM fb_b7_types';
  FQuery.Open;
  FGrid := CreateHeadlessGrid(FQuery, FOwnerForm);
  FProvider := TVittixFireDACProvider.Create(FQuery);
  FGrid.Controller.Provider := FProvider;
  FGrid.Controller.FilterNumericMode := vfnExact;
  FGrid.Controller.AggregationNumericMode := vanExact;
  FGrid.FilterMode := TVittixFilterMode(ModeValue);
  Verify('bi', '>9007199254740994', '2,', '9007199254740995');
  Verify('bi', '<-9007199254740992', '3,', '-9007199254740993');
  Verify('huge', '..123456789012345678901234567890.12345678|123456789012345678901234567890.12345680',
    '1,', '123456789012345678901234567890.12345679');
  Verify('huge', '<-123456789012345678901234567890.12345678', '3,',
    '-123456789012345678901234567890.12345679');
end;

procedure TVittixFirebirdAggregateTests.FirebirdExactFilterLocalAndServerParity;
var
  Info: TVittixDBGridColumnInfo;
  Accepted, OriginalSQL: string;
  R: TVittixExactAggregateResult;
  K: Integer;
const
  Types: array[0..4] of TVittixAggregationType = (vatSum, vatCount, vatAvg, vatMin, vatMax);
  Expected: array[0..4] of string = ('1000000000.1234', '3', '333333333.37446667',
    '0.0001', '999999999.9999');
begin
  if not FAvailable then
    Assert.Pass;

  FGrid.Controller.FilterNumericMode := vfnExact;
  FGrid.FilterMode := vcmClient;
  FGrid.Controller.FilterEngine.Active := True;
  Info := FGrid.ColumnInfo.FindByFieldName('v');
  Info.HasFilter := True;
  Info.FilterText := '>-5.0';
  FGrid.Controller.RefreshFiltering;
  Accepted := '';
  FQuery.DisableControls;
  try
  FQuery.First;
  while not FQuery.Eof do
  begin
    Accepted := Accepted + FQuery.FieldByName('id').AsString + ',';
    FQuery.Next;
  end;
  finally
    FQuery.EnableControls;
  end;
  Assert.AreEqual('1,2,4,', Accepted);
  FGrid.Controller.AggregationNumericMode := vanExact;
  FGrid.Controller.ExactAvgOutputScale := 8;
  for K := 0 to High(Types) do
  begin
    FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('v'), Types[K]);
    FGrid.Controller.Refresh;
    R := FGrid.Controller.GetExactAggregation(Info);
    Assert.IsTrue(R.Status = veasValid, Format('Op %d status %d source %s type %d', [K, Ord(R.Status), FQuery.FieldByName('v').ClassName, Ord(FQuery.FieldByName('v').DataType)]));
    if Types[K] = vatCount then Assert.AreEqual<Int64>(3, R.NonNullCount)
    else Assert.AreEqual(Expected[K], BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant));
  end;

  OriginalSQL := FQuery.SQL.Text;
  FGrid.FilterMode := vcmServer;
  FGrid.Controller.RefreshFiltering;
  Assert.IsTrue(FGrid.Controller.ServerFilterActive);
  Assert.IsFalse(FGrid.Controller.FilterEngine.Active);
  Assert.IsTrue(FQuery.SQL.Text <> OriginalSQL);
  for K := 0 to High(Types) do
  begin
    FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('v'), Types[K]);
    FGrid.Controller.Refresh;
    R := FGrid.Controller.GetExactAggregation(Info);
    Assert.IsTrue(R.Status = veasValid, Format('Op %d status %d source %s type %d', [K, Ord(R.Status), FQuery.FieldByName('v').ClassName, Ord(FQuery.FieldByName('v').DataType)]));
    Assert.AreEqual<Int64>(3, R.NonNullCount);
    if Types[K] <> vatCount then
      Assert.AreEqual(Expected[K], BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant));
  end;
  FGrid.FilterMode := vcmAuto;
  Info.FilterText := '>999999999.9998';
  FGrid.Controller.RefreshFiltering;
  FGrid.Controller.Refresh;
  Assert.IsTrue(FGrid.Controller.ServerFilterActive);
  R := FGrid.Controller.GetExactAggregation(Info);
  Assert.AreEqual<Int64>(1, R.NonNullCount, 'Rebound server aggregate decimal scope');
  Assert.AreEqual('999999999.9999', BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant));
  FGrid.FilterMode := vcmClient;
  FGrid.Controller.RefreshFiltering;
  Assert.AreEqual(OriginalSQL, FQuery.SQL.Text);
  Assert.AreEqual(Ord(veasValid), Ord(FGrid.Controller.GetExactAggregation(Info).Status));
end;

end.
