unit Vittix.Tests.DataScopes;

interface

uses
  System.SysUtils, System.Classes, System.Variants, System.Math, System.JSON,
  System.Zip, System.IOUtils,
  Data.DB, Data.FmtBcd, Datasnap.DBClient,
  FireDAC.Comp.Client, FireDAC.Phys.SQLite, FireDAC.Phys.FB, FireDAC.DApt,
  Vcl.Forms, Vcl.Controls, Vcl.StdCtrls, Vcl.Graphics, Vcl.DBGrids, Vcl.Grids,
  DUnitX.TestFramework,
  Vittix.DBGrid, Vittix.DBGrid.Controller, Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Provider, Vittix.DBGrid.Provider.FireDAC,
  Vittix.DBGrid.Paging.FireDAC, Vittix.DBGrid.Paging.DataSet,
  Vittix.DBGrid.Aggregation.Engine, Vittix.DBGrid.Exact.Aggregation,
  Vittix.DBGrid.Filter.Engine, Vittix.DBGrid.FooterPanel, Vittix.DBGrid.Export.Engine,
  Vittix.DBGrid.Export.Dialog;

type
  [TestFixture]
  TVittixDataScopeTests = class
  private
    FConnection: TFDConnection;
    FQuery: TFDQuery;
    FGrid: TVittixDBGrid;
    FForm: TForm;
    FProvider: IVittixDataProvider;
    FPager: TVittixFireDACPager;
    procedure ConfigureSum(Exact: Boolean);
    procedure AssertSum(Expected: Int64);
    procedure CancelProgress(Sender: TObject; Current, Total: Integer; var Cancel: Boolean);
    function JSONCount(const Text: string): Integer;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [TestCase('Legacy', 'False')]
    [TestCase('Exact', 'True')]
    procedure PageFilteredEntireAndSelectedTotals(Exact: Boolean);
    [TestCase('CSV', '0')]
    [TestCase('TSV', '1')]
    [TestCase('XLSX', '2')]
    [TestCase('HTML', '3')]
    [TestCase('XML', '4')]
    [TestCase('JSON', '5')]
    [TestCase('Text', '8')]
    procedure EveryFormatUsesScopeFieldsAndFooter(FormatValue: Integer);
    [Test] procedure EntireScopeRetainsApplicationSQLAndParameter;
    [Test] procedure ClientFilterIsReplayedAcrossAllPages;
    [Test] procedure SelectedExportHasExactlySelectedRowsAndEmptyMeansEmpty;
    [Test] procedure UnknownProviderCannotMasqueradeAsFullDataset;
    [Test] procedure FailedServerTotalsClearAndRecoverWithoutPageScan;
    [Test] procedure CancellationPreservesLivePageAndExporter;
    [Test] procedure ScopedFooterRejectsTruncation;
    [Test] procedure EditIsNotImplicitlyPosted;
    [Test] procedure OrderedBaseQueryUsesIndependentFullCursor;
    [Test] procedure LocalApplicationRefinementRequiresCurrentPage;
    [Test] procedure DialogScopeChoicePersists;
    [Test] procedure ExplicitScopeDisablesLegacySelectionOverride;
    [Test] procedure NativeMemoryContainersHaveCompleteLocalScopes;
    [Test] procedure CancelledFullExportPreservesExistingFile;
    [Test] procedure AutoIncrementSelectionKeepsStoredIDs;
    [Test] procedure SelectedNativeInt64RetainsAllDigits;
    [Test] procedure CurrentApplicationParametersGovernFullScopes;
    [TestCase('Legacy', 'False')]
    [TestCase('Exact', 'True')]
    procedure GeneratedFilterParametersCannotOverwriteApplicationParameters(Exact: Boolean);
    [Test] procedure ReplacingBaseSQLRequiresProviderReset;
    [TestCase('100 percent', '96')]
    [TestCase('125 percent', '120')]
    [TestCase('150 percent', '144')]
    [TestCase('200 percent', '192')]
    procedure ScopeSelectorFitsAtSupportedScales(PPI: Integer);
  end;

  [TestFixture]
  TVittixPagedScopeTests = class
  private
    FData: TVittixPagedDataSet;
    FGrid: TVittixDBGrid;
    FForm: TForm;
    FFailPage, FTotal: Integer;
    procedure LoadPage(Sender: TObject; PageIndex, PageSize: Integer; Page: TClientDataSet);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure AllPagesAndScopeTotalsPreservePageAndBookmark;
    [Test] procedure FailedAcquisitionNeverPublishesPartialOutput;
    [Test] procedure CancellationDoesNotLoadOrMoveTheLivePage;
    [Test] procedure FilteredScopeReplaysFilterOutsideLoadedPage;
    [Test] procedure EntireScopeDoesNotTrustStaleTotalCount;
  end;

  [TestFixture]
  TVittixFirebirdScopeTests = class
  private
    FConnection: TFDConnection;
    FDriver: TFDPhysFBDriverLink;
    FQuery: TFDQuery;
    FGrid: TVittixDBGrid;
    FForm: TForm;
    FProvider: IVittixDataProvider;
    FPager: TVittixFireDACPager;
    FPath: string;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [TestCase('Native decimal', 'False')]
    [TestCase('Active transaction', 'True')]
    procedure ExactTotalsAndExportShareTheBaseQueryAndTransaction(ActiveTransaction: Boolean);
    [Test] procedure FullScopeNeverReexecutesAnActiveWrite;
  end;

implementation

uses Vittix.Tests.TestData;

procedure TVittixDataScopeTests.Setup;
var I: Integer;
begin
  FPager := nil;
  FConnection := TFDConnection.Create(nil);
  FConnection.DriverName := 'SQLite';
  FConnection.Params.Values['Database'] := ':memory:';
  FConnection.LoginPrompt := False;
  FConnection.Connected := True;
  FConnection.ExecSQL('CREATE TABLE scope_rows (id INTEGER PRIMARY KEY, name TEXT)');
  FConnection.StartTransaction;
  try
    for I := 1 to 600 do
      FConnection.ExecSQL('INSERT INTO scope_rows VALUES (' + IntToStr(I) + ', ''Row ' + IntToStr(I) + ''')');
    FConnection.Commit;
  except FConnection.Rollback; raise end;
  FQuery := TFDQuery.Create(nil);
  FQuery.Connection := FConnection;
  FQuery.SQL.Text := 'SELECT id, name FROM scope_rows WHERE id >= :floor';
  FQuery.ParamByName('floor').AsInteger := 1;
  FQuery.Open;
  FGrid := CreateHeadlessGrid(FQuery, FForm);
  FProvider := TVittixFireDACProvider.Create(FQuery);
  FGrid.Controller.Provider := FProvider;
end;

procedure TVittixDataScopeTests.TearDown;
begin
  if FGrid <> nil then
  begin
    FGrid.Controller.Active := False;
    FGrid.Controller.Provider := nil;
  end;
  FreeAndNil(FPager);
  FProvider := nil;
  FForm.Free;
  FQuery.Free;
  FConnection.Free;
end;

procedure TVittixDataScopeTests.ConfigureSum(Exact: Boolean);
begin
  if Exact then FGrid.Controller.AggregationNumericMode := vanExact;
  FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('id'), vatSum);
end;

procedure TVittixDataScopeTests.AssertSum(Expected: Int64);
var Info: TVittixDBGridColumnInfo; R: TVittixExactAggregateResult;
begin
  Info := FGrid.ColumnInfo.FindByFieldName('id');
  FGrid.Controller.Refresh;
  if FGrid.Controller.AggregationNumericMode = vanExact then
  begin
    R := FGrid.Controller.GetExactAggregation(Info);
    Assert.AreEqual(Ord(veasValid), Ord(R.Status));
    Assert.AreEqual<Int64>(Expected, Int64(R.Value));
  end
  else Assert.AreEqual<Int64>(Expected, Int64(FGrid.Controller.AggregationEngine.GetAggregation(Info)));
end;

procedure TVittixDataScopeTests.CancelProgress(Sender: TObject; Current, Total: Integer; var Cancel: Boolean);
begin Cancel := True end;

function TVittixDataScopeTests.JSONCount(const Text: string): Integer;
var Value: TJSONValue;
begin
  Value := TJSONObject.ParseJSONValue(Text);
  try
    Assert.IsTrue(Value is TJSONArray);
    Result := TJSONArray(Value).Count;
  finally Value.Free end;
end;

procedure TVittixDataScopeTests.PageFilteredEntireAndSelectedTotals(Exact: Boolean);
var Info: TVittixDBGridColumnInfo; Cursor: Integer; SQL: string;
begin
  FPager := TVittixFireDACPager.Create(FQuery, 10);
  Assert.IsTrue(FPager.OpenPage(3));
  FGrid.FilterMode := vcmServer;
  ConfigureSum(Exact);
  AssertSum(180300);
  Assert.IsFalse(FGrid.Controller.ServerFilterActive, 'Unfiltered SQL totals must be available');
  FGrid.AggregationScope := vdsCurrentPage;
  AssertSum(355);
  FGrid.Options := FGrid.Options + [dgMultiSelect];
  FQuery.Locate('id', 31, []); FGrid.SelectedRows.CurrentRowSelected := True;
  FQuery.Locate('id', 35, []); FGrid.SelectedRows.CurrentRowSelected := True;
  FGrid.AggregationScope := vdsSelectedRows;
  AssertSum(66);
  FGrid.AggregationScope := vdsEntireDataset;
  AssertSum(180300);
  Info := FGrid.ColumnInfo.FindByFieldName('id');
  Info.HasFilter := True; Info.FilterText := '>=590';
  FGrid.Controller.RefreshFiltering;
  Assert.IsTrue(FPager.OpenPage(0));
  FGrid.AggregationScope := vdsFilteredDataset;
  AssertSum(6545);
  FGrid.AggregationScope := vdsCurrentPage;
  AssertSum(5945);
  Cursor := FQuery.FieldByName('id').AsInteger;
  SQL := FQuery.SQL.Text;
  FGrid.AggregationScope := vdsEntireDataset;
  AssertSum(180300);
  Assert.AreEqual(Cursor, FQuery.FieldByName('id').AsInteger);
  Assert.AreEqual(SQL, FQuery.SQL.Text);
  Assert.AreEqual(10, FQuery.FetchOptions.RecsMax);
  Assert.AreEqual(0, FPager.PageIndex);
  Assert.IsFalse(FQuery.ControlsDisabled);
end;

procedure TVittixDataScopeTests.EveryFormatUsesScopeFieldsAndFooter(FormatValue: Integer);
var Exporter: TVittixDBGridExporter; Info: TVittixDBGridColumnInfo;
    Text, SQL: string; Stream: TMemoryStream; Zip: TZipFile; Bytes: TBytes;
begin
  FPager := TVittixFireDACPager.Create(FQuery, 2); FPager.OpenPage(0);
  FGrid.FilterMode := vcmServer;
  Info := FGrid.ColumnInfo.FindByFieldName('id');
  Info.HasFilter := True; Info.FilterText := '>=598';
  FGrid.Controller.RefreshFiltering;
  FGrid.Controller.FindColumnByFieldName('name').Visible := False;
  ConfigureSum(False);
  TNumericField(FQuery.FieldByName('id')).DisplayFormat := '0';
  FGrid.AggregationScope := vdsCurrentPage;
  AssertSum(1197);
  SQL := FQuery.SQL.Text;
  Exporter := TVittixDBGridExporter.Create(FGrid);
  Stream := TMemoryStream.Create;
  try
    Exporter.Options.Scope := vdsFilteredDataset;
    Exporter.Options.IncludeHeaders := False;
    Exporter.Options.IncludeFooter := True;
    Exporter.ExportToStream(Stream, TVittixExportFormat(FormatValue));
    if FormatValue = Ord(vefExcelXLSX) then
    begin
      Stream.Position := 0; Zip := TZipFile.Create;
      try Zip.Open(Stream, zmRead); Zip.Read('xl/worksheets/sheet1.xml', Bytes);
        Text := TEncoding.UTF8.GetString(Bytes);
      finally Zip.Free end;
    end
    else begin SetLength(Bytes, Stream.Size); Stream.Position := 0; if Stream.Size > 0 then Stream.ReadBuffer(Bytes[0], Stream.Size); Text := TEncoding.UTF8.GetString(Bytes) end;
    Assert.IsTrue(Text.Contains('598'));
    Assert.IsTrue(Text.Contains('599'));
    Assert.IsTrue(Text.Contains('600'), 'The row beyond the loaded page must be exported');
    Assert.IsTrue(Text.Contains('1797'), 'Footer must cover exported scope, not the live page');
    if FormatValue = Ord(vefJSON) then Assert.AreEqual(4, JSONCount(Text));
    Assert.AreEqual(SQL, FQuery.SQL.Text);
    Assert.AreEqual(598, FQuery.FieldByName('id').AsInteger);
    Assert.AreEqual(2, FQuery.FetchOptions.RecsMax);
    AssertSum(1197);
  finally Stream.Free; Exporter.Free end;
end;

procedure TVittixDataScopeTests.EntireScopeRetainsApplicationSQLAndParameter;
var Exporter: TVittixDBGridExporter; Info: TVittixDBGridColumnInfo;
begin
  FQuery.Close; FQuery.ParamByName('floor').AsInteger := 550; FQuery.Open;
  FPager := TVittixFireDACPager.Create(FQuery, 10); FPager.OpenPage(0);
  FGrid.FilterMode := vcmServer;
  Info := FGrid.ColumnInfo.FindByFieldName('id'); Info.HasFilter := True; Info.FilterText := '>=599';
  FGrid.Controller.RefreshFiltering;
  ConfigureSum(True);
  FGrid.AggregationScope := vdsFilteredDataset; AssertSum(1199);
  FGrid.AggregationScope := vdsEntireDataset; AssertSum(29325);
  Exporter := TVittixDBGridExporter.Create(FGrid);
  try
    Exporter.Options.Scope := vdsEntireDataset;
    Assert.AreEqual(51, JSONCount(Exporter.ExportToString(vefJSON)));
    Assert.AreEqual(550, FQuery.ParamByName('floor').AsInteger);
    Exporter.Options.Scope := vdsFilteredDataset;
    Assert.AreEqual(2, JSONCount(Exporter.ExportToString(vefJSON)));
  finally Exporter.Free end;
end;

procedure TVittixDataScopeTests.ClientFilterIsReplayedAcrossAllPages;
var Exporter: TVittixDBGridExporter; Info: TVittixDBGridColumnInfo;
begin
  FPager := TVittixFireDACPager.Create(FQuery, 10); FPager.OpenPage(0);
  Info := FGrid.ColumnInfo.FindByFieldName('id'); Info.HasFilter := True; Info.FilterText := '>=598';
  FGrid.Controller.RefreshFiltering;
  Assert.IsTrue(FQuery.IsEmpty, 'Loaded first page has no accepted rows');
  Exporter := TVittixDBGridExporter.Create(FGrid);
  try
    Exporter.Options.Scope := vdsFilteredDataset;
    Assert.AreEqual(3, JSONCount(Exporter.ExportToString(vefJSON)));
    ConfigureSum(True);
    FGrid.AggregationScope := vdsFilteredDataset;
    AssertSum(1797);
    Assert.IsTrue(FQuery.IsEmpty);
    Assert.IsTrue(FGrid.Controller.FilterEngine.Active);
    Assert.AreEqual(0, FPager.PageIndex);
  finally Exporter.Free end;
end;

procedure TVittixDataScopeTests.SelectedExportHasExactlySelectedRowsAndEmptyMeansEmpty;
var Exporter: TVittixDBGridExporter; Text: string;
begin
  FPager := TVittixFireDACPager.Create(FQuery, 10); FPager.OpenPage(3);
  FGrid.Options := FGrid.Options + [dgMultiSelect];
  Exporter := TVittixDBGridExporter.Create(FGrid);
  try
    Exporter.Options.Scope := vdsSelectedRows;
    Assert.AreEqual(0, JSONCount(Exporter.ExportToString(vefJSON)));
    FQuery.Locate('id', 31, []); FGrid.SelectedRows.CurrentRowSelected := True;
    FQuery.Locate('id', 35, []); FGrid.SelectedRows.CurrentRowSelected := True;
    Text := Exporter.ExportToString(vefJSON);
    Assert.AreEqual(2, JSONCount(Text));
    Assert.IsTrue(Text.Contains('31')); Assert.IsTrue(Text.Contains('35'));
    Assert.AreEqual(35, FQuery.FieldByName('id').AsInteger);
    Assert.AreEqual(2, FGrid.SelectedRows.Count);
  finally Exporter.Free end;
end;

procedure TVittixDataScopeTests.UnknownProviderCannotMasqueradeAsFullDataset;
var Exporter: TVittixDBGridExporter;
begin
  FPager := TVittixFireDACPager.Create(FQuery, 10); FPager.OpenPage(3);
  FGrid.Controller.Provider := nil;
  Exporter := TVittixDBGridExporter.Create(FGrid);
  try
    Exporter.Options.Scope := vdsEntireDataset;
    Assert.WillRaise(procedure begin Exporter.ExportToString(vefJSON); end, EVittixDataScopeError);
    Exporter.Options.Scope := vdsCurrentPage;
    Assert.AreEqual(10, JSONCount(Exporter.ExportToString(vefJSON)));
  finally Exporter.Free end;
end;

procedure TVittixDataScopeTests.FailedServerTotalsClearAndRecoverWithoutPageScan;
var Scans: Int64; Raised: Boolean; Info: TVittixDBGridColumnInfo;
begin
  FPager := TVittixFireDACPager.Create(FQuery, 10); FPager.OpenPage(3);
  FGrid.FilterMode := vcmServer; ConfigureSum(False); AssertSum(180300);
  Scans := FGrid.Controller.AggregationEngine.FullScanCount;
  Info := FGrid.ColumnInfo.FindByFieldName('id');
  FQuery.FetchAll; FConnection.ExecSQL('ALTER TABLE scope_rows RENAME TO saved_rows');
  try
    Raised := False;
    try FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('id'), vatSum) except on E: Exception do Raised := True end;
    Assert.IsTrue(Raised);
    Assert.IsTrue(VarIsNull(Info.Aggregation.GetValue(vatSum)));
    Assert.AreEqual<Int64>(Scans, FGrid.Controller.AggregationEngine.FullScanCount);
    Assert.AreEqual(31, FQuery.FieldByName('id').AsInteger);
    Assert.IsFalse(FQuery.ControlsDisabled);
  finally FConnection.ExecSQL('ALTER TABLE saved_rows RENAME TO scope_rows') end;
  AssertSum(180300);
end;

procedure TVittixDataScopeTests.CancellationPreservesLivePageAndExporter;
var Exporter: TVittixDBGridExporter;
begin
  FPager := TVittixFireDACPager.Create(FQuery, 10); FPager.OpenPage(3);
  Exporter := TVittixDBGridExporter.Create(FGrid);
  try
    Exporter.Options.Scope := vdsEntireDataset; Exporter.OnProgress := CancelProgress;
    Assert.WillRaise(procedure begin Exporter.ExportToString(vefJSON); end, EAbort);
    Assert.IsTrue(FGrid.Enabled);
    Assert.AreEqual(31, FQuery.FieldByName('id').AsInteger);
    Assert.AreEqual(10, FQuery.FetchOptions.RecsMax);
    Exporter.OnProgress := nil;
    Assert.AreEqual(600, JSONCount(Exporter.ExportToString(vefJSON)));
  finally Exporter.Free end;
end;

procedure TVittixDataScopeTests.ScopedFooterRejectsTruncation;
var Exporter: TVittixDBGridExporter; Stream: TMemoryStream;
begin
  ConfigureSum(False);
  Exporter := TVittixDBGridExporter.Create(FGrid); Stream := TMemoryStream.Create;
  try
    Exporter.Options.Scope := vdsEntireDataset;
    Exporter.Options.IncludeFooter := True; Exporter.Options.MaxRows := 1;
    Assert.WillRaise(procedure begin Exporter.ExportToString(vefJSON); end, EVittixExportError);
    Exporter.Options.MaxRows := 0; Exporter.Options.XlsxRowLimit := 3;
    Exporter.Options.XlsxRowLimitAction := xraTruncate;
    Assert.WillRaise(procedure begin Exporter.ExportToStream(Stream, vefExcelXLSX); end, EVittixExportError);
    Assert.IsTrue(FGrid.Enabled); Assert.IsFalse(FQuery.ControlsDisabled);
  finally Stream.Free; Exporter.Free end;
end;

procedure TVittixDataScopeTests.EditIsNotImplicitlyPosted;
var Exporter: TVittixDBGridExporter;
begin
  Exporter := TVittixDBGridExporter.Create(FGrid);
  try
    FQuery.Edit;
    Exporter.Options.Scope := vdsEntireDataset;
    Assert.WillRaise(procedure begin Exporter.ExportToString(vefJSON); end, EVittixDataScopeError);
    Assert.AreEqual(Ord(dsEdit), Ord(FQuery.State));
    FQuery.Cancel;
  finally Exporter.Free end;
end;

procedure TVittixDataScopeTests.OrderedBaseQueryUsesIndependentFullCursor;
begin
  FQuery.Close; FQuery.SQL.Add('ORDER BY id'); FQuery.Open;
  FPager := TVittixFireDACPager.Create(FQuery, 10); FPager.OpenPage(3);
  FGrid.FilterMode := vcmServer; ConfigureSum(True);
  AssertSum(180300);
  FGrid.AggregationScope := vdsEntireDataset; AssertSum(180300);
  Assert.AreEqual(31, FQuery.FieldByName('id').AsInteger);
end;

procedure TVittixDataScopeTests.LocalApplicationRefinementRequiresCurrentPage;
var Exporter: TVittixDBGridExporter;
begin
  FGrid.Controller.FilterEngine.Active := False;
  FQuery.Filter := 'id > 595'; FQuery.Filtered := True;
  Exporter := TVittixDBGridExporter.Create(FGrid);
  try
    Exporter.Options.Scope := vdsFilteredDataset;
    Assert.WillRaise(procedure begin Exporter.ExportToString(vefJSON); end, EVittixDataScopeError);
    Exporter.Options.Scope := vdsCurrentPage;
    Assert.AreEqual(5, JSONCount(Exporter.ExportToString(vefJSON)));
    FQuery.Filtered := False; FQuery.Filter := '';
  finally Exporter.Free end;
end;

procedure TVittixDataScopeTests.ExplicitScopeDisablesLegacySelectionOverride;
var Footer: TVittixDBGridFooterPanel; Info: TVittixDBGridColumnInfo;
begin
  FGrid.Options := FGrid.Options + [dgMultiSelect];
  FQuery.Locate('id', 31, []); FGrid.SelectedRows.CurrentRowSelected := True;
  FQuery.Locate('id', 35, []); FGrid.SelectedRows.CurrentRowSelected := True;
  Footer := TVittixDBGridFooterPanel.Create(nil);
  try
    Footer.Attach(FGrid, FGrid.Controller.AggregationEngine);
    Assert.IsTrue(Footer.SelectionAggregateActive);
    FGrid.AggregationScope := vdsEntireDataset;
    Assert.IsFalse(Footer.SelectionAggregateActive);
    FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('id'), vatCount);
    FGrid.AggregationScope := vdsSelectedRows;
    Info := FGrid.ColumnInfo.FindByFieldName('id');
    Assert.AreEqual<Int64>(2, Int64(FGrid.Controller.AggregationEngine.GetAggregation(Info)));
    Assert.IsFalse(Footer.SelectionAggregateActive, 'The configured COUNT must not become a legacy selection SUM');
    FGrid.AggregationScope := vdsDefault;
    Assert.IsTrue(Footer.SelectionAggregateActive);
  finally Footer.Free end;
end;

procedure TVittixDataScopeTests.NativeMemoryContainersHaveCompleteLocalScopes;
var Mem: TFDMemTable; CDS: TClientDataSet; Grid: TVittixDBGrid;
    Form: TForm; View: TDataSet; I: Integer;
begin
  Mem := TFDMemTable.Create(nil);
  CDS := TClientDataSet.Create(nil);
  try
    Mem.FieldDefs.Add('id', ftInteger); Mem.CreateDataSet;
    for I := 1 to 5 do Mem.AppendRecord([I]);
    Mem.First; Mem.Next;
    Grid := CreateHeadlessGrid(Mem, Form);
    try
      View := Grid.Controller.OpenDataScope(vdsEntireDataset);
      try Assert.AreEqual(5, View.RecordCount) finally View.Free end;
      Assert.AreEqual(2, Mem.FieldByName('id').AsInteger);
    finally Form.Free end;
    CDS.FieldDefs.Add('id', ftInteger); CDS.CreateDataSet;
    for I := 1 to 5 do CDS.AppendRecord([I]);
    CDS.Filter := 'id > 3'; CDS.Filtered := True; CDS.First;
    Grid := CreateHeadlessGrid(CDS, Form);
    try
      View := Grid.Controller.OpenDataScope(vdsFilteredDataset);
      try Assert.AreEqual(2, View.RecordCount) finally View.Free end;
      View := Grid.Controller.OpenDataScope(vdsEntireDataset);
      try Assert.AreEqual(5, View.RecordCount) finally View.Free end;
      Assert.IsTrue(CDS.Filtered);
      Assert.AreEqual(4, CDS.FieldByName('id').AsInteger);
      Assert.IsFalse(CDS.ControlsDisabled);
    finally Form.Free end;
  finally CDS.Free; Mem.Free end;
end;

procedure TVittixDataScopeTests.CancelledFullExportPreservesExistingFile;
var Exporter: TVittixDBGridExporter; Path: string;
begin
  Path := TPath.Combine(TPath.GetTempPath, 'vittix-scope-' + TGUID.NewGuid.ToString + '.json');
  TFile.WriteAllText(Path, 'keep existing content');
  Exporter := TVittixDBGridExporter.Create(FGrid);
  try
    Exporter.Options.Scope := vdsEntireDataset;
    Exporter.OnProgress := CancelProgress;
    Assert.WillRaise(procedure begin Exporter.ExportToJSON(Path); end, EAbort);
    Assert.AreEqual('keep existing content', TFile.ReadAllText(Path));
    Assert.IsTrue(FGrid.Enabled);
  finally Exporter.Free; if TFile.Exists(Path) then TFile.Delete(Path) end;
end;

procedure TVittixDataScopeTests.AutoIncrementSelectionKeepsStoredIDs;
var Data: TClientDataSet; Grid: TVittixDBGrid; Form: TForm; View: TDataSet; I: Integer;
begin
  Data := TClientDataSet.Create(nil);
  try
    Data.FieldDefs.Add('id', ftAutoInc); Data.CreateDataSet;
    for I := 1 to 5 do begin Data.Append; Data.Post end;
    Grid := CreateHeadlessGrid(Data, Form);
    try
      Grid.Options := Grid.Options + [dgMultiSelect];
      Data.Locate('id', 3, []); Grid.SelectedRows.CurrentRowSelected := True;
      Data.Locate('id', 5, []); Grid.SelectedRows.CurrentRowSelected := True;
      View := Grid.Controller.OpenDataScope(vdsSelectedRows);
      try
        Assert.AreEqual(2, View.RecordCount);
        Assert.AreEqual(3, View.FieldByName('id').AsInteger);
        View.Next; Assert.AreEqual(5, View.FieldByName('id').AsInteger);
      finally View.Free end;
      Assert.AreEqual(5, Data.FieldByName('id').AsInteger);
    finally Form.Free end;
  finally Data.Free end;
end;

procedure TVittixDataScopeTests.SelectedNativeInt64RetainsAllDigits;
var Data: TClientDataSet; Grid: TVittixDBGrid; Form: TForm; Exporter: TVittixDBGridExporter; Text: string;
begin
  Data := TClientDataSet.Create(nil);
  try
    Data.FieldDefs.Add('id', ftLargeint); Data.CreateDataSet;
    Data.AppendRecord([Int64(9007199254740993)]);
    Data.AppendRecord([Int64(9007199254740995)]);
    Grid := CreateHeadlessGrid(Data, Form);
    try
      Grid.Options := Grid.Options + [dgMultiSelect];
      Data.First; Grid.SelectedRows.CurrentRowSelected := True;
      Data.Next; Grid.SelectedRows.CurrentRowSelected := True;
      Grid.Controller.AggregationNumericMode := vanExact;
      Grid.Controller.SetColumnAggregation(Grid.Controller.FindColumnByFieldName('id'), vatSum);
      Grid.AggregationScope := vdsSelectedRows;
      Assert.AreEqual<Int64>(18014398509481988,
        Int64(Grid.Controller.GetExactAggregation(Grid.ColumnInfo.FindByFieldName('id')).Value));
      Exporter := TVittixDBGridExporter.Create(Grid);
      try
        Exporter.Options.Scope := vdsSelectedRows;
        Text := Exporter.ExportToString(vefJSON);
        Assert.IsTrue(Text.Contains('9007199254740993'));
        Assert.IsTrue(Text.Contains('9007199254740995'));
      finally Exporter.Free end;
    finally Form.Free end;
  finally Data.Free end;
end;

procedure TVittixDataScopeTests.ScopeSelectorFitsAtSupportedScales(PPI: Integer);
var Dialog: TfrmExportDialog; Combo: TComboBox; Footer: TCheckBox; Bitmap: TBitmap; I: Integer;
begin
  Dialog := TfrmExportDialog.Create(nil); Bitmap := TBitmap.Create;
  try
    Dialog.ScaleForPPI(PPI);
    Dialog.DataScope := vdsFilteredDataset;
    Combo := Dialog.FindComponent('cbDataScope') as TComboBox;
    Footer := Dialog.FindComponent('chkIncludeFooter') as TCheckBox;
    Assert.AreEqual(5, Combo.Items.Count);
    Assert.IsTrue(Combo.Left >= Dialog.chkFilteredOnly.Left + Dialog.chkFilteredOnly.Width);
    Assert.IsTrue(Combo.Left + Combo.Width <= Dialog.grpScope.ClientWidth);
    Assert.IsTrue(Combo.Top + Combo.Height <= Dialog.grpScope.ClientHeight);
    Assert.IsTrue(Footer.Top + Footer.Height <= Dialog.grpScope.ClientHeight);
    Assert.IsTrue(Dialog.grpFormatting.Top >= Dialog.grpScope.Top + Dialog.grpScope.Height);
    Bitmap.Canvas.Font.Assign(Combo.Font);
    for I := 0 to Combo.Items.Count - 1 do
      Assert.IsTrue(Bitmap.Canvas.TextWidth(Combo.Items[I]) < Combo.Width - (24 * PPI div 96),
        'Scope captions must fit without clipping');
  finally Bitmap.Free; Dialog.Free end;
end;

procedure TVittixDataScopeTests.CurrentApplicationParametersGovernFullScopes;
var Info: TVittixDBGridColumnInfo; Exporter: TVittixDBGridExporter;
begin
  FGrid.FilterMode := vcmServer;
  Info := FGrid.ColumnInfo.FindByFieldName('id'); Info.HasFilter := True; Info.FilterText := '>=599';
  FGrid.Controller.RefreshFiltering;
  ConfigureSum(True);
  FQuery.Close; FQuery.ParamByName('floor').AsInteger := 600; FQuery.Open;
  FGrid.AggregationScope := vdsEntireDataset; AssertSum(600);
  FGrid.AggregationScope := vdsFilteredDataset; AssertSum(600);
  Exporter := TVittixDBGridExporter.Create(FGrid);
  try
    Exporter.Options.Scope := vdsEntireDataset;
    Assert.AreEqual(1, JSONCount(Exporter.ExportToString(vefJSON)));
    Info.FilterText := '>=598';
    FGrid.Controller.RefreshFiltering;
    Assert.AreEqual(600, FQuery.ParamByName('floor').AsInteger);
    AssertSum(600);
  finally Exporter.Free end;
end;

procedure TVittixDataScopeTests.GeneratedFilterParametersCannotOverwriteApplicationParameters(Exact: Boolean);
var Info: TVittixDBGridColumnInfo; SQL: string;
begin
  FQuery.Close; FQuery.SQL.Text := 'SELECT id, name FROM scope_rows WHERE id >= :VX0';
  FQuery.ParamByName('VX0').AsInteger := 500; FQuery.Open;
  if Exact then FGrid.Controller.FilterNumericMode := vfnExact;
  FGrid.FilterMode := vcmServer;
  Info := FGrid.ColumnInfo.FindByFieldName('id'); Info.HasFilter := True; Info.FilterText := '>=599';
  SQL := FQuery.SQL.Text;
  if Exact then Assert.WillRaise(procedure begin FGrid.Controller.RefreshFiltering; end, EVittixExactFilterError)
  else FGrid.Controller.RefreshFiltering;
  Assert.AreEqual(SQL, FQuery.SQL.Text);
  Assert.AreEqual(500, FQuery.ParamByName('VX0').AsInteger);
  Assert.IsFalse(FGrid.Controller.ServerFilterActive);
  Assert.AreEqual('', FProvider.GetLastSQLWhere);
end;

procedure TVittixDataScopeTests.ReplacingBaseSQLRequiresProviderReset;
var Info: TVittixDBGridColumnInfo; SQL: string; View: TDataSet;
begin
  FGrid.FilterMode := vcmServer;
  Info := FGrid.ColumnInfo.FindByFieldName('id'); Info.HasFilter := True; Info.FilterText := '>=599';
  FGrid.Controller.RefreshFiltering;
  // Suspend data-link rerouting to emulate an application replacing the
  // base query before resetting its provider. Admission must refuse the
  // stale snapshot rather than reading the previously owned SQL.
  FQuery.DisableControls;
  SQL := 'SELECT id, name FROM scope_rows WHERE id >= 600';
  try
    FQuery.Close; FQuery.SQL.Text := SQL; FQuery.Open;
    SQL := FQuery.SQL.Text; View := nil;
    Assert.WillRaise(procedure begin View := FGrid.Controller.OpenDataScope(vdsEntireDataset); end, EVittixDataScopeError);
    Assert.IsNull(View);
    Assert.AreEqual(SQL, FQuery.SQL.Text);
  finally
    FGrid.Controller.Provider := nil;
    FQuery.Close; FQuery.SQL.Text := SQL; FQuery.Open;
    FQuery.EnableControls;
  end;
end;

procedure TVittixDataScopeTests.DialogScopeChoicePersists;
var Dialog: TfrmExportDialog; Original, Path: string;
begin
  Original := TfrmExportDialog.StateFileName;
  Path := TPath.Combine(TPath.GetTempPath, 'vittix-scope-' + TGUID.NewGuid.ToString + '.ini');
  TfrmExportDialog.StateFileName := Path;
  try
    Dialog := TfrmExportDialog.Create(nil);
    try Dialog.DataScope := vdsEntireDataset; Dialog.SaveDialogState finally Dialog.Free end;
    Dialog := TfrmExportDialog.Create(nil);
    try
      Assert.AreEqual(Ord(vdsEntireDataset), Ord(Dialog.DataScope));
      Assert.IsFalse(Dialog.chkFilteredOnly.Enabled);
      Dialog.DataScope := vdsDefault;
      Assert.IsTrue(Dialog.chkFilteredOnly.Enabled);
    finally Dialog.Free end;
  finally TfrmExportDialog.StateFileName := Original; if TFile.Exists(Path) then TFile.Delete(Path) end;
end;

procedure TVittixPagedScopeTests.Setup;
begin
  FData := TVittixPagedDataSet.Create(nil);
  FData.FieldDefs.Add('id', ftInteger); FData.FieldDefs.Add('name', ftString, 40);
  FData.PageSize := 10; FData.OnLoadPage := LoadPage; FFailPage := -1; FTotal := 23;
  FData.OpenPage(1); FData.Locate('id', 15, []);
  FGrid := CreateHeadlessGrid(FData, FForm);
end;

procedure TVittixPagedScopeTests.TearDown;
begin FForm.Free; FData.Free end;

procedure TVittixPagedScopeTests.LoadPage(Sender: TObject; PageIndex, PageSize: Integer; Page: TClientDataSet);
var I: Integer;
begin
  if PageIndex = FFailPage then
  begin Page.AppendRecord([999, 'partial']); raise EInvalidOp.Create('Page acquisition failed') end;
  for I := PageIndex * PageSize + 1 to Min((PageIndex + 1) * PageSize, FTotal) do
    Page.AppendRecord([I, 'Row ' + IntToStr(I)]);
end;

procedure TVittixPagedScopeTests.AllPagesAndScopeTotalsPreservePageAndBookmark;
var View: TDataSet; Bookmark: TBookmark;
begin
  Bookmark := FData.GetBookmark;
  try
    View := FGrid.Controller.OpenDataScope(vdsEntireDataset);
    try Assert.AreEqual(23, View.RecordCount) finally View.Free end;
    FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('id'), vatSum);
    FGrid.AggregationScope := vdsCurrentPage;
    Assert.AreEqual<Int64>(155, Int64(FGrid.Controller.AggregationEngine.GetAggregation(FGrid.ColumnInfo[0])));
    FGrid.AggregationScope := vdsEntireDataset;
    Assert.AreEqual<Int64>(276, Int64(FGrid.Controller.AggregationEngine.GetAggregation(FGrid.ColumnInfo[0])));
    Assert.AreEqual(1, FData.PageIndex); Assert.AreEqual(15, FData.FieldByName('id').AsInteger);
    Assert.IsTrue(FData.BookmarkValid(Bookmark));
    Assert.IsFalse(FData.ControlsDisabled);
  finally FData.FreeBookmark(Bookmark) end;
end;

procedure TVittixPagedScopeTests.FailedAcquisitionNeverPublishesPartialOutput;
var Exporter: TVittixDBGridExporter; Stream: TMemoryStream;
begin
  Exporter := TVittixDBGridExporter.Create(FGrid); Stream := TMemoryStream.Create;
  try
    FFailPage := 2; Exporter.Options.Scope := vdsEntireDataset;
    Assert.WillRaise(procedure begin Exporter.ExportToStream(Stream, vefJSON); end, EInvalidOp);
    Assert.AreEqual<Int64>(0, Stream.Size);
    Assert.AreEqual(1, FData.PageIndex); Assert.AreEqual(15, FData.FieldByName('id').AsInteger);
    Assert.IsTrue(FGrid.Enabled); Assert.IsFalse(FData.ControlsDisabled);
    FFailPage := -1;
    Exporter.ExportToStream(Stream, vefJSON);
    Assert.IsTrue(Stream.Size > 0);
  finally Stream.Free; Exporter.Free end;
end;

procedure TVittixPagedScopeTests.CancellationDoesNotLoadOrMoveTheLivePage;
var View: TDataSet; Calls: Integer;
begin
  Calls := 0; View := nil;
  Assert.WillRaise(procedure
    begin
      View := FGrid.Controller.OpenDataScope(vdsEntireDataset,
        function: Boolean
        begin Inc(Calls); Result := Calls < 2 end);
    end, EAbort);
  Assert.IsNull(View);
  Assert.AreEqual(1, FData.PageIndex); Assert.AreEqual(15, FData.FieldByName('id').AsInteger);
end;

procedure TVittixPagedScopeTests.FilteredScopeReplaysFilterOutsideLoadedPage;
var Info: TVittixDBGridColumnInfo; View: TDataSet;
begin
  Info := FGrid.ColumnInfo.FindByFieldName('id'); Info.HasFilter := True; Info.FilterText := '>=18';
  FGrid.Controller.RefreshFiltering;
  View := FGrid.Controller.OpenDataScope(vdsFilteredDataset);
  try
    Assert.AreEqual(6, View.RecordCount);
    Assert.AreEqual(18, View.FieldByName('id').AsInteger);
    View.Last; Assert.AreEqual(23, View.FieldByName('id').AsInteger);
  finally View.Free end;
  FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('id'), vatSum);
  FGrid.AggregationScope := vdsFilteredDataset;
  Assert.AreEqual<Int64>(123, Int64(FGrid.Controller.AggregationEngine.GetAggregation(Info)));
  Assert.AreEqual(1, FData.PageIndex);
end;

procedure TVittixPagedScopeTests.EntireScopeDoesNotTrustStaleTotalCount;
var View: TDataSet;
begin
  FData.TotalCount := 10;
  View := FGrid.Controller.OpenDataScope(vdsEntireDataset);
  try Assert.AreEqual(23, View.RecordCount) finally View.Free end;
  Assert.AreEqual(1, FData.PageIndex);
end;

procedure TVittixFirebirdScopeTests.Setup;
var Client, Audit: string; I: Integer;
begin
  FPager := nil; FQuery := nil; FGrid := nil; FForm := nil; FDriver := nil; FPath := '';
  FConnection := TFDConnection.Create(nil); FConnection.DriverName := 'FB'; FConnection.LoginPrompt := False;
  Client := GetEnvironmentVariable('VITTIX_FIREBIRD_CLIENT');
  if Client = '' then
  begin
    {$IFDEF WIN64} Client := 'C:\Program Files\Firebird\Firebird_5_0\fbclient.dll';
    {$ELSE} Client := 'C:\Program Files (x86)\Firebird\Firebird_5_0\fbclient.dll'; {$ENDIF}
  end;
  FDriver := TFDPhysFBDriverLink.Create(nil); FDriver.VendorLib := Client;
  FConnection.Params.Values['VendorLib'] := Client;
  FPath := TPath.Combine(TPath.GetTempPath, 'vittix-scope-' + TGUID.NewGuid.ToString + '.fdb');
  FConnection.Params.Values['Database'] := 'localhost:' + FPath;
  FConnection.Params.Values['User_Name'] := 'SYSDBA'; FConnection.Params.Values['Password'] := 'masterkey';
  FConnection.Params.Values['OpenMode'] := 'OpenOrCreate';
  Audit := GetEnvironmentVariable('VITTIX_FIREBIRD_AUDIT_FILE');
  try
    FConnection.Connected := True;
    if Audit <> '' then TFile.AppendAllText(Audit, 'available' + sLineBreak);
  except
    if Audit <> '' then TFile.AppendAllText(Audit, 'unavailable' + sLineBreak);
    raise;
  end;
  FConnection.ExecSQL('CREATE TABLE scope_money (id INTEGER PRIMARY KEY, v DECIMAL(18,6))');
  for I := 1 to 6 do FConnection.ExecSQL('INSERT INTO scope_money VALUES (' + IntToStr(I) + ',1.000001)');
  FQuery := TFDQuery.Create(nil); FQuery.Connection := FConnection;
  FQuery.SQL.Text := 'SELECT id, v FROM scope_money WHERE id >= :floor';
  FQuery.ParamByName('floor').AsInteger := 2; FQuery.Open;
  FGrid := CreateHeadlessGrid(FQuery, FForm);
  FProvider := TVittixFireDACProvider.Create(FQuery); FGrid.Controller.Provider := FProvider;
  FPager := TVittixFireDACPager.Create(FQuery, 2); FPager.OpenPage(0);
end;

procedure TVittixFirebirdScopeTests.TearDown;
begin
  if FGrid <> nil then begin FGrid.Controller.Active := False; FGrid.Controller.Provider := nil end;
  FreeAndNil(FPager); FProvider := nil; FForm.Free; FQuery.Free;
  FConnection.Free; FDriver.Free;
  if TFile.Exists(FPath) then TFile.Delete(FPath);
end;

procedure TVittixFirebirdScopeTests.ExactTotalsAndExportShareTheBaseQueryAndTransaction(ActiveTransaction: Boolean);
var Info: TVittixDBGridColumnInfo; R: TVittixExactAggregateResult;
    Exporter: TVittixDBGridExporter; View: TDataSet; Transaction: TFDTransaction;
begin
  Transaction := nil;
  try
    if ActiveTransaction then
    begin
      FQuery.Close;
      Transaction := TFDTransaction.Create(nil); Transaction.Connection := FConnection;
      FQuery.Transaction := Transaction;
      Transaction.StartTransaction;
      FQuery.ExecSQL('INSERT INTO scope_money VALUES (7,1.000001)');
      FQuery.SQL.Text := 'SELECT id, v FROM scope_money WHERE id >= :floor';
      FQuery.ParamByName('floor').AsInteger := 2; FQuery.Open;
    end;
    FGrid.FilterMode := vcmServer;
    FGrid.Controller.AggregationNumericMode := vanExact;
    FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('v'), vatSum);
    Info := FGrid.ColumnInfo.FindByFieldName('v');
    R := FGrid.Controller.GetExactAggregation(Info);
    Assert.AreEqual(Ord(veasValid), Ord(R.Status));
    if ActiveTransaction then Assert.AreEqual('6.000006', BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant))
    else Assert.AreEqual('5.000005', BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant));
    Assert.AreEqual(2, FQuery.FetchOptions.RecsMax);
    View := FGrid.Controller.OpenDataScope(vdsEntireDataset);
    try
      View.Last;
      if ActiveTransaction then Assert.AreEqual(7, View.FieldByName('id').AsInteger)
      else Assert.AreEqual(6, View.FieldByName('id').AsInteger);
    finally View.Free end;
    Exporter := TVittixDBGridExporter.Create(FGrid);
    try
      Exporter.Options.Scope := vdsEntireDataset;
      Assert.IsTrue(Exporter.ExportToString(vefJSON).Contains('1.000001'));
    finally Exporter.Free end;
    Assert.AreEqual(2, FQuery.FieldByName('id').AsInteger);
    if ActiveTransaction then Assert.IsTrue(Transaction.Active, 'Scope operations must not commit the application transaction');
    // Local exact filtering on the loaded page misses rows 4..6/7. A full
    // filtered scope replays it against the independent native decimal source.
    FGrid.FilterMode := vcmClient;
    FGrid.Controller.FilterNumericMode := vfnExact;
    FGrid.ColumnInfo.FindByFieldName('id').HasFilter := True;
    FGrid.ColumnInfo.FindByFieldName('id').FilterText := '>=4';
    FGrid.Controller.RefreshFiltering;
    Assert.IsTrue(FQuery.IsEmpty);
    FGrid.AggregationScope := vdsFilteredDataset;
    R := FGrid.Controller.GetExactAggregation(Info);
    Assert.AreEqual(Ord(veasValid), Ord(R.Status));
    if ActiveTransaction then Assert.AreEqual('4.000004', BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant))
    else Assert.AreEqual('3.000003', BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant));
    Assert.IsTrue(FQuery.IsEmpty);
    if ActiveTransaction then Assert.IsTrue(Transaction.Active);
  finally
    if Transaction <> nil then
    begin
      FGrid.Controller.Active := False; FQuery.Close;
      if Transaction.Active then Transaction.Rollback;
      FQuery.Transaction := nil;
      Transaction.Free;
    end;
  end;
end;

procedure TVittixFirebirdScopeTests.FullScopeNeverReexecutesAnActiveWrite;
var Exporter: TVittixDBGridExporter; Before: Integer;
begin
  FQuery.Close;
  FGrid.FilterMode := vcmServer;
  FQuery.SQL.Text := 'INSERT INTO scope_money VALUES (7,1.000001) RETURNING id, v';
  FQuery.Open; FQuery.FetchAll;
  Before := FConnection.ExecSQLScalar('SELECT COUNT(*) FROM scope_money');
  Exporter := TVittixDBGridExporter.Create(FGrid);
  try
    Exporter.Options.Scope := vdsEntireDataset;
    Assert.WillRaise(procedure begin Exporter.ExportToString(vefJSON); end, EVittixDataScopeError);
    Assert.AreEqual(Before, Integer(FConnection.ExecSQLScalar('SELECT COUNT(*) FROM scope_money')));
  finally
    Exporter.Free;
    FQuery.Close;
    FQuery.SQL.Text := 'SELECT id, v FROM scope_money WHERE id >= :floor';
    FQuery.ParamByName('floor').AsInteger := 2; FQuery.Open;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixDataScopeTests);
  TDUnitX.RegisterTestFixture(TVittixPagedScopeTests);
  TDUnitX.RegisterTestFixture(TVittixFirebirdScopeTests);
end.
