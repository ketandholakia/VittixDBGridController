unit Vittix.Tests.ControllerContracts;

interface

uses System.SysUtils, System.Classes, System.IOUtils, System.Types,
  Data.DB, Datasnap.DBClient, Vcl.Forms, Vcl.Graphics, Vcl.DBGrids,
  DUnitX.TestFramework, Vittix.DBGrid, Vittix.DBGrid.Controller,
  Vittix.DBGrid.ColumnInfo, Vittix.DBGrid.Layout, Vittix.DBGrid.FilterSets,
  Vittix.DBGrid.Provider;

type
  [TestFixture]
  TVittixControllerContractTests = class
  private
    FData, FOtherData: TClientDataSet;
    FForm, FOtherForm: TForm;
    FGrid, FOtherGrid: TVittixDBGrid;
    FRoot, FLockedFile: string;
    FSearchSender: TObject;
    FWindowException: string;
    FSearchEvents, FLayoutEvents: Integer;
    FThrowOnMove, FWriteWasDenied: Boolean;
    procedure WindowException(Sender: TObject; E: Exception);
    procedure Search(Sender: TObject; const Text: string; Found: Boolean);
    procedure Moved(Sender: TObject; Column: TColumn; OldIndex, NewIndex: Integer);
    procedure Applied(Sender: TObject);
    procedure MakeOtherGrid;
    procedure Press(Grid: TVittixDBGrid; Key: Char);
    procedure Emit(const Name, Value: string);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure TwoGridSearchAndEventsStayIndependent;
    [Test] procedure BindingChangesUseCurrentDataset;
    [Test] procedure SavedSetRepositoriesStayIndependent;
    [Test] procedure CorruptSavedSetCanRetry;
    [Test] procedure LayoutExceptionReleasesGuard;
    [Test] procedure LoadFileKeepsLockDuringEvent;
    [Test] procedure PublishedDfmRoundTripsWithoutInternalObjects;
    [Test] procedure RendererCachesDoNotCrossGrids;
    [Test] procedure NilLayoutOperationsAreNoOps;
    [Test] procedure PublicDataLinkConstructorRemainsUsable;
    [Test] procedure SecondaryControllerCapturesPublishedGridSettings;
  end;

implementation

uses Vittix.Tests.TestData;

procedure TVittixControllerContractTests.Setup;
begin
  FOtherForm := nil; FOtherData := nil; FOtherGrid := nil;
  FSearchSender := nil; FSearchEvents := 0; FLayoutEvents := 0;
  FThrowOnMove := False; FWriteWasDenied := False; FLockedFile := '';
  FWindowException := '';
  FRoot := TPath.Combine(TPath.GetTempPath, 'vittix-contract-' + TPath.GetGUIDFileName(False));
  TDirectory.CreateDirectory(FRoot);
  FData := CreateSampleDataSet;
  FGrid := CreateHeadlessGrid(FData, FForm);
  FGrid.IncrementalSearchMode := ismAlways;
  FGrid.SelectedField := FData.FieldByName('Name');
end;

procedure TVittixControllerContractTests.TearDown;
var FileName: string;
begin
  FreeAndNil(FOtherForm); FreeAndNil(FForm);
  FreeAndNil(FOtherData); FreeAndNil(FData);
  if TDirectory.Exists(FRoot) then
  begin
    for FileName in TDirectory.GetFiles(FRoot) do TFile.Delete(FileName);
    TDirectory.Delete(FRoot); // only the empty, uniquely owned fixture directory
  end;
end;

procedure TVittixControllerContractTests.MakeOtherGrid;
begin
  FOtherData := CreateSampleDataSet;
  FOtherGrid := CreateHeadlessGrid(FOtherData, FOtherForm);
  FOtherGrid.IncrementalSearchMode := ismAlways;
  FOtherGrid.SelectedField := FOtherData.FieldByName('Name');
end;

procedure TVittixControllerContractTests.Press(Grid: TVittixDBGrid; Key: Char);
begin
  Assert.IsTrue(Grid.Controller.DoKeyPress(Key));
  Assert.AreEqual<Char>(#0, Key);
end;

procedure TVittixControllerContractTests.Search(Sender: TObject;
  const Text: string; Found: Boolean);
begin
  FSearchSender := Sender;
  Inc(FSearchEvents);
end;

procedure TVittixControllerContractTests.Moved(Sender: TObject; Column: TColumn;
  OldIndex, NewIndex: Integer);
begin
  Assert.AreSame(FGrid.Controller, Sender);
  if FThrowOnMove then raise EAbort.Create('application move callback');
end;

procedure TVittixControllerContractTests.Applied(Sender: TObject);
var Stream: TFileStream;
begin
  Assert.AreSame(FGrid.Controller, Sender);
  Assert.IsFalse(FGrid.Controller.IsUpdating);
  Inc(FLayoutEvents);
  if FLockedFile <> '' then
    try
      Stream := TFileStream.Create(FLockedFile, fmOpenWrite or fmShareDenyNone);
      Stream.Free;
    except
      on E: EFOpenError do FWriteWasDenied := True;
    end;
end;

procedure TVittixControllerContractTests.Emit(const Name, Value: string);
var Directory: string;
begin
  Directory := GetEnvironmentVariable('VITTIX_CONTROLLER_SNAPSHOT_DIR');
  if Directory = '' then Exit;
{$IFDEF WIN64}
  Directory := TPath.Combine(Directory, 'Win64');
{$ELSE}
  Directory := TPath.Combine(Directory, 'Win32');
{$ENDIF}
{$IFDEF DEBUG}
  Directory := Directory + '-Debug';
{$ELSE}
  Directory := Directory + '-Release';
{$ENDIF}
  TDirectory.CreateDirectory(Directory);
  TFile.WriteAllText(TPath.Combine(Directory, Name), Value, TEncoding.UTF8);
end;

procedure TVittixControllerContractTests.TwoGridSearchAndEventsStayIndependent;
var Events: Integer;
begin
  MakeOtherGrid;
  FGrid.OnIncrementalSearch := Search;
  FOtherGrid.OnIncrementalSearch := Search;
  Press(FGrid, 'G');
  Assert.AreSame(FGrid.Controller, FSearchSender);
  Press(FOtherGrid, 'b');
  Assert.AreSame(FOtherGrid.Controller, FSearchSender);
  Assert.AreEqual('G', FGrid.Controller.IncrementalSearchBuffer);
  Assert.AreEqual('b', FOtherGrid.Controller.IncrementalSearchBuffer);
  Assert.AreEqual(3, FData.FieldByName('ID').AsInteger);
  Assert.AreEqual(2, FOtherData.FieldByName('ID').AsInteger);
  Events := FSearchEvents;
  FreeAndNil(FForm); FGrid := nil;
  FData.First; FData.Next;
  Assert.AreEqual(Events, FSearchEvents, 'destroyed facade must not receive callbacks');
  Press(FOtherGrid, 'e');
  Assert.AreEqual('be', FOtherGrid.Controller.IncrementalSearchBuffer);
end;

procedure TVittixControllerContractTests.WindowException(Sender: TObject; E: Exception);
begin
  FWindowException := E.ClassName + ': ' + E.Message;
end;

procedure TVittixControllerContractTests.BindingChangesUseCurrentDataset;
var PreviousID: Integer; PreviousHandler: TExceptionEvent;
begin
  PreviousHandler := Application.OnException;
  Application.OnException := WindowException;
  try
  Press(FGrid, 'G');
  PreviousID := FData.FieldByName('ID').AsInteger;
  FOtherData := CreateSampleDataSet;
  FGrid.DataSource.DataSet := FOtherData;
  FGrid.SelectedField := FOtherData.FieldByName('Name');
  Press(FGrid, #27);
  Press(FGrid, 'b');
  Assert.AreEqual(2, FOtherData.FieldByName('ID').AsInteger);
  Assert.AreEqual(PreviousID, FData.FieldByName('ID').AsInteger);
  FreeAndNil(FOtherData);
  FGrid.DataSource.DataSet := FData;
  FGrid.SelectedField := FData.FieldByName('Name');
  Press(FGrid, #27);
  Press(FGrid, 'A');
  Assert.AreEqual(1, FData.FieldByName('ID').AsInteger);
  Assert.AreEqual('', FWindowException, 'window-message exceptions must not be swallowed');
  finally Application.OnException := PreviousHandler end;
end;

procedure TVittixControllerContractTests.SavedSetRepositoriesStayIndependent;
begin
  MakeOtherGrid;
  FGrid.Controller.FilterSetsFileName := TPath.Combine(FRoot, 'first.json');
  FOtherGrid.Controller.FilterSetsFileName := TPath.Combine(FRoot, 'second.json');
  FGrid.Controller.SaveCurrentFilterAs('First');
  FOtherGrid.Controller.SaveCurrentFilterAs('Second');
  Assert.AreNotSame(FGrid.Controller.FilterSetList, FOtherGrid.Controller.FilterSetList);
  Assert.AreEqual('First', FGrid.Controller.FilterSetNames[0]);
  Assert.AreEqual('Second', FOtherGrid.Controller.FilterSetNames[0]);
  FreeAndNil(FForm); FGrid := nil;
  Assert.IsTrue(FOtherGrid.Controller.ApplyFilterSet('second'));
  Assert.AreEqual('Second', FOtherGrid.Controller.ActiveFilterSetName);
  Assert.IsTrue(TFile.Exists(TPath.Combine(FRoot, 'first.json')));
  Assert.IsTrue(TFile.Exists(TPath.Combine(FRoot, 'second.json')));
end;

procedure TVittixControllerContractTests.CorruptSavedSetCanRetry;
var FileName: string; Repaired: TVittixFilterSetList;
begin
  FileName := TPath.Combine(FRoot, 'sets.json');
  TFile.WriteAllText(FileName, '{broken');
  FGrid.Controller.FilterSetsFileName := FileName;
  Assert.WillRaise(procedure begin FGrid.Controller.SaveCurrentFilterAs('Do not replace'); end,
    EVittixFilterSetError);
  Assert.AreEqual('{broken', TFile.ReadAllText(FileName));
  Repaired := TVittixFilterSetList.Create;
  try
    Repaired.AddOrUpdate('Recovered');
    Repaired.SaveToFile(FileName);
  finally Repaired.Free end;
  Assert.AreEqual('Recovered', FGrid.Controller.FilterSetNames[0]);
  FGrid.Controller.SaveCurrentFilterAs('Added');
  Assert.AreEqual(2, FGrid.Controller.FilterSetList.Count);
end;

procedure TVittixControllerContractTests.LayoutExceptionReleasesGuard;
var State: TVittixDBGridLayoutState; Item: TVittixDBGridLayoutColumnState;
begin
  State := TVittixDBGridLayoutState.Create;
  try
    FGrid.Controller.CaptureLayout(State);
    Item := State.Columns[1];
    Item.DisplayIndex := 0;
    State.Columns[1] := Item;
    FGrid.OnColumnMoved := Moved;
    FGrid.OnAfterApplyLayout := Applied;
    FThrowOnMove := True;
    Assert.WillRaise(procedure begin FGrid.Controller.ApplyLayout(State); end, EAbort);
    Assert.IsFalse(FGrid.Controller.IsUpdating);
    Assert.AreEqual(0, FLayoutEvents);
    FThrowOnMove := False;
    FGrid.Controller.ApplyLayout(State);
    Assert.AreEqual(1, FLayoutEvents);
    Assert.AreEqual(0, FGrid.Controller.FindColumnByFieldName('Name').Index);
  finally State.Free end;
end;

procedure TVittixControllerContractTests.LoadFileKeepsLockDuringEvent;
var Stream: TFileStream;
begin
  FLockedFile := TPath.Combine(FRoot, 'layout.json');
  FGrid.Controller.SaveLayoutToFile(FLockedFile);
  FGrid.OnAfterApplyLayout := Applied;
  FGrid.Controller.LoadLayoutFromFile(FLockedFile);
  Assert.IsTrue(FWriteWasDenied, 'apply callback runs while the source read lock is held');
  Assert.AreEqual(1, FLayoutEvents);
  Stream := TFileStream.Create(FLockedFile, fmOpenWrite or fmShareDenyNone);
  Stream.Free;
end;

procedure TVittixControllerContractTests.PublishedDfmRoundTripsWithoutInternalObjects;
const Legacy = 'object LegacyGrid: TVittixDBGrid' + #13#10 +
  '  FooterVisible = False' + #13#10 +
  '  IncrementalSearchMode = ismAlways' + #13#10 +
  '  IncrementalSearchTimeout = 321' + #13#10 +
  '  IncrementalAggregation = True' + #13#10 +
  '  AggregationScope = vdsCurrentPage' + #13#10 +
  '  LayoutStorageFileName = ''layout-v1.json''' + #13#10 +
  '  FilterSetsFileName = ''sets-v1.json''' + #13#10 +
  '  Columns = <item FieldName = ''Amount'' Width = 145 end>' + #13#10 +
  '  ColumnInfo = <item FieldName = ''Amount'' DisplayFormat = ''0.0000'' ' +
  'EditorKind = vePickList PickItems = ''A'' Required = True DecimalPlaces = 4 end>' + #13#10 +
  'end';
var Grid, Copy: TVittixDBGrid; Binary: TMemoryStream; Text, Output: TStringStream;
  Serialized: string; Info: TVittixDBGridColumnInfo;
begin
  Grid := TVittixDBGrid.Create(nil);
  Copy := TVittixDBGrid.Create(nil);
  Binary := TMemoryStream.Create;
  Text := TStringStream.Create(Legacy);
  Output := TStringStream.Create('', TEncoding.UTF8);
  try
    ObjectTextToBinary(Text, Binary);
    Binary.Position := 0;
    Binary.ReadComponent(Grid);
    Assert.IsFalse(Grid.FooterVisible);
    Assert.AreEqual(ismAlways, Grid.IncrementalSearchMode);
    Assert.AreEqual(321, Grid.IncrementalSearchTimeout);
    Assert.IsTrue(Grid.IncrementalAggregation);
    Assert.AreEqual(vdsCurrentPage, Grid.AggregationScope);
    Assert.AreEqual('layout-v1.json', Grid.Controller.LayoutStorageFileName);
    Assert.AreEqual('sets-v1.json', Grid.Controller.FilterSetsFileName);
    Binary.Clear;
    Binary.WriteComponent(Grid);
    Binary.Position := 0;
    ObjectBinaryToText(Binary, Output);
    Serialized := Output.DataString;
    Emit('grid.dfm', Serialized);
    Assert.IsFalse(Serialized.Contains('TVittixControllerSearch'));
    Assert.IsFalse(Serialized.Contains('TVittixControllerPersistence'));
    Assert.IsFalse(Serialized.Contains('TVittixDBGridRenderer'));
    Binary.Position := 0;
    Binary.ReadComponent(Copy);
    Assert.IsFalse(Copy.FooterVisible);
    Assert.AreEqual(ismAlways, Copy.IncrementalSearchMode);
    Assert.IsTrue(Copy.IncrementalAggregation);
    Info := Copy.ColumnInfo.FindByFieldName('Amount');
    Assert.IsNotNull(Info);
    Assert.AreEqual('0.0000', Info.DisplayFormat);
    Assert.AreEqual(vePickList, Info.EditorKind);
    Assert.IsTrue(Info.Required);
    Assert.AreEqual(4, Info.DecimalPlaces);
  finally Output.Free; Text.Free; Binary.Free; Copy.Free; Grid.Free end;
end;

procedure TVittixControllerContractTests.RendererCachesDoNotCrossGrids;
var Rect: TRect;
begin
  MakeOtherGrid;
  Rect := System.Types.Rect(0, 20, 100, 40);
  FGrid.AlternateRowColor := clRed;
  FOtherGrid.AlternateRowColor := clBlue;
  FData.First;
  FOtherData.First; FOtherData.Next;
  FGrid.Canvas.Brush.Color := clWhite;
  FOtherGrid.Canvas.Brush.Color := clWhite;
  FGrid.Controller.DoDrawColumnCell(Rect, 0, FGrid.Columns[0], []);
  FOtherGrid.Controller.DoDrawColumnCell(Rect, 0, FOtherGrid.Columns[0], []);
  Assert.AreEqual<TColor>(clRed, FGrid.Canvas.Brush.Color);
  Assert.AreEqual<TColor>(clWhite, FOtherGrid.Canvas.Brush.Color);
  FOtherData.Next;
  FOtherGrid.Controller.DoDrawColumnCell(Rect, 0, FOtherGrid.Columns[0], []);
  Assert.AreEqual<TColor>(clBlue, FOtherGrid.Canvas.Brush.Color);
end;

procedure TVittixControllerContractTests.NilLayoutOperationsAreNoOps;
var Stream: TStringStream;
begin
  FGrid.OnAfterApplyLayout := Applied;
  FGrid.Controller.SaveLayoutToStream(nil);
  FGrid.Controller.LoadLayoutFromStream(nil);
  FGrid.Controller.CaptureLayout(nil);
  FGrid.Controller.ApplyLayout(nil);
  Assert.AreEqual(0, FLayoutEvents);
  Assert.IsFalse(FGrid.Controller.IsUpdating);
  Stream := TStringStream.Create('', TEncoding.UTF8);
  try
    FGrid.Controller.SaveLayoutToStream(Stream);
    Emit('layout.json', Stream.DataString);
  finally Stream.Free end;
end;

procedure TVittixControllerContractTests.PublicDataLinkConstructorRemainsUsable;
var Link: TVittixGridDataLink; Source: TDataSource;
begin
  Source := TDataSource.Create(nil);
  Link := TVittixGridDataLink.Create(nil);
  try
    Source.DataSet := FData;
    Link.DataSource := Source;
    FData.First; FData.Next;
    Assert.AreSame(FData, Link.DataSet);
    Source.DataSet := nil;
    Assert.IsNull(Link.DataSet);
  finally Link.Free; Source.Free end;
end;

procedure TVittixControllerContractTests.SecondaryControllerCapturesPublishedGridSettings;
var Secondary: TVittixDBGridController; State: TVittixDBGridLayoutState;
begin
  Secondary := TVittixDBGridController.Create(nil);
  State := TVittixDBGridLayoutState.Create;
  try
    Secondary.ShowFooter := False;
    Secondary.AlternatingRowColors := False;
    Secondary.AlternateRowColor := clRed;
    Secondary.Grid := FGrid;
    FGrid.FooterVisible := True;
    FGrid.AlternatingRowColors := True;
    FGrid.AlternateRowColor := clBlue;
    Secondary.CaptureLayout(State);
    Assert.IsTrue(State.FooterVisible);
    Assert.IsTrue(State.AlternatingRowColors);
    Assert.AreEqual<TColor>(clBlue, State.AlternateRowColor);
  finally State.Free; Secondary.Free end;
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixControllerContractTests);
end.
