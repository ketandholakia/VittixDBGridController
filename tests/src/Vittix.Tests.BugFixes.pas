unit Vittix.Tests.BugFixes;

// Regression tests for the bugs found in the review after 2.3.0-rc.1. Each
// test fails on the code before the fix.

interface

uses
  System.SysUtils, System.Classes, Data.DB, Datasnap.DBClient,
  Vcl.Forms, Vcl.StdCtrls, Vcl.ExtCtrls, Vcl.DBGrids,
  FireDAC.Comp.Client,
  DUnitX.TestFramework,
  Vittix.DBGrid, Vittix.DBGrid.ColumnInfo;

type
  [TestFixture]
  TVittixBugFixTests = class
  private
    FData: TClientDataSet;
    FForm: TForm;
    FGrid: TVittixDBGrid;
    FErrors: Integer;
    FValidated: string;
    procedure AppError(Sender: TObject; E: Exception);
    procedure ClickOK(Sender: TObject);
    procedure CheckKeyField(Sender: TObject; Column: TColumn; Field: TField;
      var NewValue: Variant; var Accept: Boolean; var ErrorMessage: string);
    procedure LoadPage(Sender: TObject; APageIndex, APageSize: Integer;
      ADataSet: TClientDataSet);
    function Col(const AName: string): TColumn;
    function Info(const AName: string): TVittixDBGridColumnInfo;
    function Rows(ADataSet: TDataSet; const AField: string = 'ID'): string;
    function FieldOrder: string;
    procedure SelectRows(ACount: Integer);
    procedure AddTwoGroupSet(const AName, AField1, AText1, AField2, AText2: string);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;

    [Test] procedure SelectingRowsStopsRepainting;
    [Test] procedure SelectionTotalIsPaintedForLongDecimals;
    [Test] procedure SelectionTotalsSkipUnboundColumns;
    [Test] procedure CopyTotalCopiesTheValue;
    [Test] procedure EditorOKButtonsAccept;
    [Test] procedure LookupColumnWritesItsKeyField;
    [Test] procedure LookupEditorKeepsLookupRecord;
    [Test] procedure ChooserCancelRestoresOrderWidthsAndVisibility;
    [Test] procedure ChooserResetListFollowsColumns;
    [Test] procedure MissingLayoutColumnDoesNotStopLoading;
    [Test] procedure DataSourceSwapKeepsFilterAndSort;
    [Test] procedure ClearColumnFilterWorksWithFilterSet;
    [Test] procedure SaveCurrentFilterKeepsAllGroups;
    [Test] procedure DeletedActiveSetSurvivesReopen;
    [Test] procedure ApplicationIndexSurvivesSortToggle;
    [Test] procedure ApplicationIndexNameSurvivesSortToggle;
    [Test] procedure SortsLinkedDetailDataset;
    [Test] procedure BlankEntryFindsNullAndEmpty;
    [Test] procedure NotEqualsBlankFindsFilledRows;
    [Test] procedure HistoryEntryKeepsOneOperator;
    [Test] procedure FrozenColumnsSurviveReopen;
    [Test] procedure FrozenColumnsSetBeforeFirstOpen;
    [Test] procedure UnfreezeWhileClosedStaysUnfrozen;
    [Test] procedure ScrollingDoesNotRecalculate;
    [Test] procedure SortNumbersAreReadable;
    [Test] procedure PageCountIgnoresClientFilter;
    [Test] procedure ClearingLastFilterReleasesPagedDataset;
    [Test] procedure AccentedLettersIgnoreCase;
    [Test] procedure CurrencySymbolWithDotIsRemoved;
    [Test] procedure ExportToStringIgnoresFileEncoding;
    [Test] procedure SingleFieldsExportLikeFloats;
  end;

  [TestFixture]
  TVittixServerBugFixTests = class
  private
    FConnection: TFDConnection;
    FQuery: TFDQuery;
    FForm: TForm;
    FGrid: TVittixDBGrid;
    function First(ACount: Integer; const AField: string = 'id'): string;
    procedure SortByAmount;
    procedure RefuseSorted(DataSet: TDataSet);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;

    [Test] procedure LayoutLoadSortsOnServer;
    [Test] procedure ApplicationSQLChangeIsKept;
    [Test] procedure ClearingFilterKeepsRecord;
    [Test] procedure ClientSortWorksAfterServerSort;
    [Test] procedure FailedSortKeepsServerFilter;
    [Test] procedure ApplicationIndexReturnsAfterServerSort;
  end;

implementation

uses
  Winapi.Windows, Winapi.Messages, System.Types, System.IOUtils,
  System.Variants, System.Diagnostics, Data.FmtBcd, Vcl.Graphics, Vcl.Controls, Vcl.Clipbrd,
  FireDAC.Stan.Def, FireDAC.Stan.Async, FireDAC.DApt, FireDAC.Phys.SQLite,
  FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Param,
  Vittix.Tests.TestData,
  Vittix.DBGrid.Aggregation.Engine, Vittix.DBGrid.ColumnChooser,
  Vittix.DBGrid.Controller, Vittix.DBGrid.Editors, Vittix.DBGrid.Export.Engine,
  Vittix.DBGrid.Filter.Engine, Vittix.DBGrid.Filter.Popup,
  Vittix.DBGrid.FooterPanel, Vittix.DBGrid.Paging.DataSet,
  Vittix.DBGrid.Provider, Vittix.DBGrid.Provider.FireDAC;

// Another program can hold the clipboard for a moment.
function ClipboardText: string;
var
  Attempt: Integer;
begin
  for Attempt := 1 to 40 do
    try
      Exit(Clipboard.AsText);
    except
      on EClipboardException do
        if Attempt = 40 then raise else Sleep(25);
    end;
end;

function FindCombo(APopup: TComponent; AStyle: TComboBoxStyle): TComboBox;
var
  I: Integer;
begin
  Result := nil;
  for I := 0 to APopup.ComponentCount - 1 do
    if (APopup.Components[I] is TComboBox) and
       (TComboBox(APopup.Components[I]).Style = AStyle) then
      Exit(TComboBox(APopup.Components[I]));
end;

procedure ChooseOperator(APopup: TComponent; const APrefix: string);
var
  Combo: TComboBox;
begin
  Combo := FindCombo(APopup, csDropDownList);
  Combo.ItemIndex := VittixFilterOperatorIndexByPrefix(APrefix);
  Combo.OnChange(Combo);
end;

function FooterOf(AGrid: TVittixDBGrid): TVittixDBGridFooterPanel;
var
  I: Integer;
begin
  Result := nil;
  for I := 0 to AGrid.Controller.ComponentCount - 1 do
    if AGrid.Controller.Components[I] is TVittixDBGridFooterPanel then
      Result := TVittixDBGridFooterPanel(AGrid.Controller.Components[I]);
  Assert.IsNotNull(Result, 'the grid has a footer');
end;

{ TVittixBugFixTests }

procedure TVittixBugFixTests.Setup;
begin
  FErrors := 0;
  FValidated := '';
  FData := CreateSampleDataSet;
  FGrid := CreateHeadlessGrid(FData, FForm);
  TVittixDBGridFilterPopup.HistoryFileName :=
    TPath.Combine(TPath.GetTempPath, 'VittixBugFixes.history.ini');
end;

procedure TVittixBugFixTests.TearDown;
begin
  Application.OnException := nil;
  if FileExists(TVittixDBGridFilterPopup.HistoryFileName) then
    TFile.Delete(TVittixDBGridFilterPopup.HistoryFileName);
  TVittixDBGridFilterPopup.HistoryFileName := '';
  FreeAndNil(FForm);
  FreeAndNil(FData);
end;

procedure TVittixBugFixTests.AppError(Sender: TObject; E: Exception);
begin
  Inc(FErrors);
end;

procedure TVittixBugFixTests.ClickOK(Sender: TObject);
var
  I, J: Integer;
  Panel: TComponent;
begin
  for I := 0 to Screen.FormCount - 1 do
    if fsModal in Screen.Forms[I].FormState then
      for J := 0 to Screen.Forms[I].ComponentCount - 1 do
      begin
        Panel := Screen.Forms[I].Components[J];
        if (Panel is TButton) and TButton(Panel).Default then
        begin
          TButton(Panel).Click;
          // A dead button must fail the test, not hang it.
          if Screen.Forms[I].ModalResult = mrNone then
            Screen.Forms[I].ModalResult := mrAbort;
          Exit;
        end;
      end;
end;

procedure TVittixBugFixTests.CheckKeyField(Sender: TObject; Column: TColumn;
  Field: TField; var NewValue: Variant; var Accept: Boolean;
  var ErrorMessage: string);
begin
  FValidated := Field.FieldName;
end;

procedure TVittixBugFixTests.LoadPage(Sender: TObject; APageIndex,
  APageSize: Integer; ADataSet: TClientDataSet);
var
  I: Integer;
begin
  for I := APageIndex * APageSize + 1 to (APageIndex + 1) * APageSize do
    if I <= 25 then
      ADataSet.AppendRecord([I, 'Row ' + IntToStr(I)]);
end;

function TVittixBugFixTests.Col(const AName: string): TColumn;
begin
  Result := FGrid.Controller.FindColumnByFieldName(AName);
end;

function TVittixBugFixTests.Info(const AName: string): TVittixDBGridColumnInfo;
begin
  Result := FGrid.ColumnInfo.FindByFieldName(AName);
end;

function TVittixBugFixTests.Rows(ADataSet: TDataSet; const AField: string): string;
begin
  Result := '';
  ADataSet.DisableControls;
  try
    ADataSet.First;
    while not ADataSet.Eof do
    begin
      Result := Result + ADataSet.FieldByName(AField).AsString + ' ';
      ADataSet.Next;
    end;
  finally
    ADataSet.EnableControls;
  end;
  Result := Trim(Result);
end;

function TVittixBugFixTests.FieldOrder: string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to FGrid.Columns.Count - 1 do
    Result := Result + FGrid.Columns[I].FieldName + ' ';
  Result := Trim(Result);
end;

procedure TVittixBugFixTests.SelectRows(ACount: Integer);
var
  I: Integer;
begin
  FGrid.Options := FGrid.Options + [dgMultiSelect];
  FGrid.DataSource.DataSet.First;
  for I := 1 to ACount do
  begin
    FGrid.SelectedRows.CurrentRowSelected := True;
    if I < ACount then
      FGrid.DataSource.DataSet.Next;
  end;
end;

procedure TVittixBugFixTests.AddTwoGroupSet(const AName, AField1, AText1,
  AField2, AText2: string);
begin
  with FGrid.Controller.FilterSetList.AddOrUpdate(AName) do
  begin
    AddGroup.AddCondition(AField1, AText1);
    AddGroup.AddCondition(AField2, AText2);
  end;
end;

procedure TVittixBugFixTests.SelectingRowsStopsRepainting;
var
  Msg: TMsg;
  Watch: TStopwatch;
begin
  FForm.SetBounds(10, 10, 800, 300);
  FGrid.Align := alClient;
  FForm.Show;
  Application.ProcessMessages;
  SelectRows(2);
  FGrid.Controller.Refresh;
  Watch := TStopwatch.StartNew;
  while (Watch.ElapsedMilliseconds < 1000) and
    PeekMessage(Msg, 0, 0, 0, PM_REMOVE) do
  begin
    TranslateMessage(Msg);
    DispatchMessage(Msg);
  end;
  Assert.IsTrue(Watch.ElapsedMilliseconds < 1000,
    'reading the selection must not cause another repaint');
end;

procedure TVittixBugFixTests.SelectionTotalIsPaintedForLongDecimals;
var
  Data: TClientDataSet;
  Form: TForm;
  Grid: TVittixDBGrid;
  Def: TFieldDef;
begin
  Data := TClientDataSet.Create(nil);
  Form := nil;
  try
    Def := Data.FieldDefs.AddFieldDef;
    Def.Name := 'Price'; Def.DataType := ftFMTBcd; Def.Precision := 18; Def.Size := 6;
    Data.CreateDataSet;
    Data.Append; Data.Fields[0].AsBCD := StrToBcd('1.123456', TFormatSettings.Invariant); Data.Post;
    Data.Append; Data.Fields[0].AsBCD := StrToBcd('2.5', TFormatSettings.Invariant); Data.Post;
    Grid := CreateHeadlessGrid(Data, Form);
    Grid.Options := Grid.Options + [dgMultiSelect];
    Data.First; Grid.SelectedRows.CurrentRowSelected := True;
    Data.Next; Grid.SelectedRows.CurrentRowSelected := True;
    Application.OnException := AppError;
    Form.Show;
    Application.ProcessMessages;
    Assert.AreEqual(0, FErrors, 'painting must not raise');
    FooterOf(Grid).CopyAggregationForColumn(Grid.Columns[0]);
    Assert.AreEqual('Sum: ' + FormatFloat('#,##0.00', 3.62), ClipboardText);
  finally
    Form.Free;
    Data.Free;
  end;
end;

procedure TVittixBugFixTests.SelectionTotalsSkipUnboundColumns;
var
  Extra: TColumn;
begin
  Extra := FGrid.Columns.Add;
  Extra.Index := 0;
  SelectRows(2);
  Assert.AreEqual('', FooterOf(FGrid).GetSelectionAggregateText(Extra));
  Assert.AreEqual('Sum: ' + FormatFloat('#,##0.00', 300.5),
    FooterOf(FGrid).GetSelectionAggregateText(Col('Amount')));
end;

procedure TVittixBugFixTests.CopyTotalCopiesTheValue;
begin
  FGrid.Controller.SetColumnAggregation(Col('Amount'), vatSum);
  FGrid.Controller.Refresh;
  FooterOf(FGrid).CopyAggregationForColumn(Col('Amount'));
  Assert.AreEqual(
    FGrid.Controller.AggregationEngine.GetAggregationDisplayText(Info('Amount')),
    ClipboardText);
  Assert.IsTrue(ClipboardText.Contains('750'), ClipboardText);
end;

procedure TVittixBugFixTests.EditorOKButtonsAccept;
var
  Timer: TTimer;
  Pick: TVittixDBGridPickListEditor;
  Number: TVittixDBGridNumericEditor;
  Lookup: TVittixDBGridLookupEditor;
  Value: Variant;
begin
  Timer := TTimer.Create(nil);
  Pick := TVittixDBGridPickListEditor.CreateEditor(nil, 'One' + sLineBreak + 'Two');
  Number := TVittixDBGridNumericEditor.CreateEditor(nil, '12', True);
  Lookup := TVittixDBGridLookupEditor.CreateEditor(nil, FData, 'ID', 'Name');
  try
    Timer.Interval := 20;
    Timer.OnTimer := ClickOK;
    Assert.IsTrue(Pick.ShowAndPick(Value), 'pick list');
    Assert.IsTrue(Number.ShowAndEdit, 'number');
    Assert.IsTrue(Lookup.ShowAndPick(Value), 'lookup');
  finally
    Lookup.Free;
    Number.Free;
    Pick.Free;
    Timer.Free;
  end;
end;

procedure TVittixBugFixTests.LookupColumnWritesItsKeyField;
var
  Orders: TClientDataSet;
  Form: TForm;
  Grid: TVittixDBGrid;
  Key, Shown: TField;
  Timer: TTimer;
begin
  Orders := TClientDataSet.Create(nil);
  Timer := TTimer.Create(nil);
  Form := nil;
  try
    Key := TIntegerField.Create(Orders);
    Key.FieldName := 'CustomerID';
    Key.DataSet := Orders;
    Shown := TStringField.Create(Orders);
    Shown.FieldName := 'Customer';
    Shown.Size := 50;
    Shown.FieldKind := fkLookup;
    Shown.KeyFields := 'CustomerID';
    Shown.LookupDataSet := FData;
    Shown.LookupKeyFields := 'ID';
    Shown.LookupResultField := 'Name';
    Shown.DataSet := Orders;
    Orders.CreateDataSet;
    Orders.Append; Key.AsInteger := 3; Orders.Post;
    Grid := CreateHeadlessGrid(Orders, Form);
    Grid.ColumnInfo.FindByFieldName('Customer').EditorKind := veLookup;
    Timer.Interval := 20;
    Timer.OnTimer := ClickOK; // accepts the first entry, Alpha
    Assert.IsTrue(TVittixDBGridEditors.EditField(Grid,
      Grid.Controller.FindColumnByFieldName('Customer'), CheckKeyField));
    Assert.AreEqual(1, Key.AsInteger);
    Assert.AreEqual('Alpha', Shown.AsString);
    Assert.AreEqual('CustomerID', FValidated, 'the stored field is validated');
  finally
    Timer.Free;
    Form.Free;
    Orders.Free;
  end;
end;

procedure TVittixBugFixTests.LookupEditorKeepsLookupRecord;
begin
  FData.RecNo := 2;
  TVittixDBGridLookupEditor.CreateEditor(nil, FData, 'ID', 'Name').Free;
  Assert.AreEqual(2, FData.FieldByName('ID').AsInteger);
end;

procedure TVittixBugFixTests.ChooserCancelRestoresOrderWidthsAndVisibility;
var
  Chooser: TVittixDBGridColumnChooserForm;
  Before: string;
begin
  Col('Name').Width := 140;
  Col('Notes').Visible := False;
  Before := FieldOrder;
  Chooser := TVittixDBGridColumnChooserForm.CreateChooser(FForm, FGrid);
  try
    FGrid.Columns[0].Index := 3;
    Col('Name').Width := 90;
    Chooser.ResetLayout;
    FGrid.Columns[1].Index := 0;
    Chooser.RevertTransientChanges;
  finally
    Chooser.Free;
  end;
  Assert.AreEqual(Before, FieldOrder);
  Assert.AreEqual(140, Col('Name').Width);
  Assert.IsFalse(Col('Notes').Visible, 'Reset then Cancel keeps it hidden');
end;

procedure TVittixBugFixTests.ChooserResetListFollowsColumns;
var
  Chooser: TVittixDBGridColumnChooserForm;
begin
  Chooser := TVittixDBGridColumnChooserForm.CreateChooser(FForm, FGrid);
  try
    Chooser.SelectColumnIndex(0);
    Chooser.MoveSelectedItem(1);
    Chooser.ResetLayout;
    // Item 0 must stand for column 0 again.
    Chooser.SetColumnChecked(0, False);
    Chooser.ApplySelection;
    Assert.AreEqual('ID', FGrid.Columns[0].FieldName);
    Assert.IsFalse(FGrid.Columns[0].Visible);
    Assert.IsTrue(FGrid.Columns[1].Visible);
  finally
    Chooser.Free;
  end;
end;

procedure TVittixBugFixTests.MissingLayoutColumnDoesNotStopLoading;
var
  Stream: TMemoryStream;
begin
  Stream := TMemoryStream.Create;
  try
    FGrid.Columns[0].Index := 6;
    Col('ID').Width := 123;
    FGrid.Controller.SaveLayoutToStream(Stream);
    // The application now has one column fewer than the saved layout.
    FGrid.Columns[0].Free;
    Col('ID').Width := 50;
    Col('ID').Index := 0;
    Stream.Position := 0;
    FGrid.Controller.LoadLayoutFromStream(Stream);
    Assert.AreEqual(123, Col('ID').Width);
    Assert.AreEqual(FGrid.Columns.Count - 1, Col('ID').Index);
  finally
    Stream.Free;
  end;
end;

procedure TVittixBugFixTests.DataSourceSwapKeepsFilterAndSort;
var
  Other: TDataSource;
begin
  FGrid.Controller.ApplyColumnFilterText('Name', 'alpha');
  FGrid.Controller.DoTitleClick(Col('Amount'));
  Assert.AreEqual('4 1', Rows(FData));
  Other := TDataSource.Create(FForm);
  Other.DataSet := FData;
  FGrid.DataSource := Other;
  Assert.AreEqual('4 1', Rows(FData));
end;

procedure TVittixBugFixTests.ClearColumnFilterWorksWithFilterSet;
begin
  AddTwoGroupSet('Two', 'Name', 'alpha', 'Score', '>7');
  FGrid.Controller.ApplyFilterSet('Two');
  Assert.AreEqual('1 2 4', Rows(FData));
  FGrid.Controller.ClearColumnFilter('Name');
  Assert.AreEqual('2 4', Rows(FData), 'the other condition stays');
  Assert.AreEqual('', FGrid.Controller.ActiveFilterSetName);
  Assert.IsFalse(Info('Name').HasFilter);
  Assert.AreEqual('>7', Info('Score').FilterText);
  FGrid.Controller.ClearColumnFilter('Score');
  Assert.AreEqual('1 2 3 4 5', Rows(FData));
end;

procedure TVittixBugFixTests.SaveCurrentFilterKeepsAllGroups;
begin
  AddTwoGroupSet('Two', 'Name', 'alpha', 'Name', 'delta');
  FGrid.Controller.ApplyFilterSet('Two');
  FGrid.Controller.SaveCurrentFilterAs('Copy');
  FGrid.Controller.SaveCurrentFilterAs('Two');
  FGrid.Controller.ClearFilters;
  FGrid.Controller.ApplyFilterSet('Copy');
  Assert.AreEqual('1 4 5', Rows(FData));
  FGrid.Controller.ApplyFilterSet('Two');
  Assert.AreEqual('1 4 5', Rows(FData), 'saved over itself');
end;

procedure TVittixBugFixTests.DeletedActiveSetSurvivesReopen;
begin
  AddTwoGroupSet('Two', 'Name', 'alpha', 'Name', 'delta');
  FGrid.Controller.ApplyFilterSet('Two');
  FGrid.Controller.DeleteFilterSet('Two');
  Assert.AreEqual('1 4 5', Rows(FData), 'the rows stay filtered');
  FGrid.DataSource.DataSet := nil;
  FGrid.DataSource.DataSet := FData;
  Assert.AreEqual('1 4 5', Rows(FData), 'and still are with new engines');
  FGrid.Controller.ClearFilters;
  Assert.AreEqual('1 2 3 4 5', Rows(FData));
end;

procedure TVittixBugFixTests.ApplicationIndexSurvivesSortToggle;
var
  I: Integer;
begin
  FData.IndexFieldNames := 'Name';
  FGrid.Controller.ApplyState;
  Assert.AreEqual('Name', FData.IndexFieldNames, 'nothing sorted');
  for I := 1 to 3 do
    FGrid.Controller.DoTitleClick(Col('Score'));
  Assert.AreEqual('Name', FData.IndexFieldNames, 'ascending, descending, off');
end;

procedure TVittixBugFixTests.ApplicationIndexNameSurvivesSortToggle;
var
  I: Integer;
begin
  FData.AddIndex('ByName', 'Name', []);
  FData.IndexName := 'ByName';
  FGrid.Controller.DoTitleClick(Col('Score'));
  // New engines meet the sort of the old ones.
  FGrid.DataSource.DataSet := nil;
  FGrid.DataSource.DataSet := FData;
  for I := 1 to 2 do
    FGrid.Controller.DoTitleClick(Col('Score'));
  Assert.AreEqual('ByName', FData.IndexName);
end;

procedure TVittixBugFixTests.SortsLinkedDetailDataset;
var
  Master, Detail: TClientDataSet;
  Source: TDataSource;
  Form: TForm;
  Grid: TVittixDBGrid;
  I: Integer;
  procedure Click;
  begin
    Grid.Controller.DoTitleClick(Grid.Controller.FindColumnByFieldName('ID'));
  end;
begin
  Master := TClientDataSet.Create(nil);
  Detail := TClientDataSet.Create(nil);
  Source := TDataSource.Create(nil);
  Form := nil;
  try
    Master.FieldDefs.Add('MID', ftInteger);
    Master.CreateDataSet;
    Master.AppendRecord([1]);
    Master.AppendRecord([2]);
    Master.First;
    Detail.FieldDefs.Add('ID', ftInteger);
    Detail.FieldDefs.Add('MID', ftInteger);
    Detail.CreateDataSet;
    for I := 1 to 6 do
      Detail.AppendRecord([I, 1 + Ord(I > 4)]);
    Source.DataSet := Master;
    Detail.IndexFieldNames := 'MID';
    Detail.MasterFields := 'MID';
    Detail.MasterSource := Source;
    Grid := CreateHeadlessGrid(Detail, Form);
    Click;
    Assert.AreEqual('1 2 3 4', Rows(Detail));
    Click;
    Assert.AreEqual('4 3 2 1', Rows(Detail));
    Master.Next;
    Assert.AreEqual('6 5', Rows(Detail), 'the link still works');
    Click;
    Assert.AreEqual('MID', Detail.IndexFieldNames);
    Click;
    Assert.AreEqual('5 6', Rows(Detail), 'and sorting starts over');
  finally
    Form.Free;
    Detail.Free;
    Source.Free;
    Master.Free;
  end;
end;

procedure TVittixBugFixTests.BlankEntryFindsNullAndEmpty;
var
  Popup: TVittixDBGridFilterPopup;
begin
  Popup := TVittixDBGridFilterPopup.CreatePopup(FGrid, Info('Amount'));
  try
    Popup.FilterText := '(Blank)';
    Popup.CommitCurrentValue;
  finally
    Popup.Free;
  end;
  FGrid.Controller.RefreshFiltering;
  Assert.AreEqual('3', Rows(FData), 'record 3 has no amount');
end;

procedure TVittixBugFixTests.NotEqualsBlankFindsFilledRows;
var
  Popup: TVittixDBGridFilterPopup;
begin
  Popup := TVittixDBGridFilterPopup.CreatePopup(FGrid, Info('Amount'));
  try
    ChooseOperator(Popup, '<>');
    Popup.FilterText := '(Blank)';
    Popup.CommitCurrentValue;
  finally
    Popup.Free;
  end;
  FGrid.Controller.RefreshFiltering;
  Assert.AreEqual('1 2 4 5', Rows(FData));
end;

procedure TVittixBugFixTests.HistoryEntryKeepsOneOperator;
var
  Popup: TVittixDBGridFilterPopup;
begin
  Popup := TVittixDBGridFilterPopup.CreatePopup(FGrid, Info('Score'));
  try
    ChooseOperator(Popup, '>=');
    Popup.FilterText := '4';
    Popup.CommitCurrentValue;
  finally
    Popup.Free;
  end;
  FGrid.Controller.ClearFilters;
  Popup := TVittixDBGridFilterPopup.CreatePopup(FGrid, Info('Score'));
  try
    Assert.IsTrue(FindCombo(Popup, csDropDown).Items.IndexOf('>=4') >= 0);
    ChooseOperator(Popup, '>=');
    Popup.FilterText := '>=4';
    Popup.CommitCurrentValue;
    Assert.AreEqual('>=4', Info('Score').FilterText);
    Assert.AreEqual('4', Popup.FilterText);
    Popup.ClearHistory;
  finally
    Popup.Free;
  end;
end;

procedure TVittixBugFixTests.FrozenColumnsSurviveReopen;
var
  Form: TForm;
  Grid: TVittixDBGrid;
begin
  // No columns of its own: they come and go with the dataset.
  Form := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(Form);
    Grid.Parent := Form;
    Grid.DataSource := TDataSource.Create(Form);
    Grid.DataSource.DataSet := FData;
    Grid.FrozenColumns := 2;
    Grid.RightFrozenColumns := 1;
    FData.Close;
    FData.Open;
    Assert.AreEqual(2, Grid.FrozenColumns);
    Assert.AreEqual(1, Grid.RightFrozenColumns);
    Assert.IsTrue(Grid.ColumnInfoByColumn(Grid.Columns[1]).Pinned);
    Assert.IsFalse(Grid.ColumnInfoByColumn(Grid.Columns[2]).Pinned);
  finally
    Form.Free;
  end;
end;

procedure TVittixBugFixTests.FrozenColumnsSetBeforeFirstOpen;
var
  Form: TForm;
  Grid: TVittixDBGrid;
begin
  Form := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(Form);
    Grid.Parent := Form;
    Grid.FrozenColumns := 2;
    Grid.RightFrozenColumns := 1;
    Grid.DataSource := TDataSource.Create(Form);
    Grid.DataSource.DataSet := FData;
    Assert.AreEqual(2, Grid.FrozenColumns);
    Assert.AreEqual(1, Grid.RightFrozenColumns);
    Assert.IsTrue(Grid.ColumnInfoByColumn(Grid.Columns[1]).Pinned);
  finally
    Form.Free;
  end;
end;

procedure TVittixBugFixTests.UnfreezeWhileClosedStaysUnfrozen;
var
  Form: TForm;
  Grid: TVittixDBGrid;
begin
  Form := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(Form);
    Grid.Parent := Form;
    Grid.DataSource := TDataSource.Create(Form);
    Grid.DataSource.DataSet := FData;
    Grid.FrozenColumns := 2;
    FData.Close;
    Grid.UnfreezeAll;
    FData.Open;
    Assert.AreEqual(0, Grid.FrozenColumns);
    Assert.IsFalse(Grid.ColumnInfoByColumn(Grid.Columns[0]).Pinned);
  finally
    Form.Free;
  end;
end;

procedure TVittixBugFixTests.ScrollingDoesNotRecalculate;
var
  Before: Int64;
begin
  FGrid.Controller.SetColumnAggregation(Col('Amount'), vatSum);
  FGrid.Controller.Refresh;
  Before := FGrid.Controller.AggregationEngine.FullScanCount;
  FData.Next;
  FData.Next;
  FData.Prior;
  Assert.AreEqual<Int64>(Before, FGrid.Controller.AggregationEngine.FullScanCount);
  // A change of the data still counts.
  FData.Edit;
  FData.FieldByName('Amount').AsCurrency := 1000;
  FData.Post;
  FGrid.Controller.Refresh;
  Assert.AreEqual<Double>(1550.75,
    FGrid.Controller.AggregationEngine.GetAggregation(Info('Amount')));
end;

procedure TVittixBugFixTests.SortNumbersAreReadable;
var
  A, B: Vcl.Graphics.TBitmap;
  X, Y, Different: Integer;

  function Snapshot(ANameIndex, AScoreIndex: Integer): Vcl.Graphics.TBitmap;
  begin
    Info('Name').SortIndex := ANameIndex;
    Info('Score').SortIndex := AScoreIndex;
    Result := Vcl.Graphics.TBitmap.Create;
    Result.SetSize(FGrid.Width, 20);
    FGrid.PaintTo(Result.Canvas.Handle, 0, 0);
  end;

begin
  FForm.SetBounds(10, 10, 900, 300);
  FGrid.SetBounds(0, 0, 860, 200);
  FForm.Show;
  Info('Name').SortOrder := vsoAsc;
  Info('Score').SortOrder := vsoAsc;
  A := Snapshot(0, 1);
  B := Snapshot(1, 0);
  try
    // Drawn as solid blocks, 1 and 2 look the same.
    Different := 0;
    for Y := 0 to A.Height - 1 do
      for X := 0 to A.Width - 1 do
        if A.Canvas.Pixels[X, Y] <> B.Canvas.Pixels[X, Y] then
          Inc(Different);
    Assert.IsTrue(Different > 0);
  finally
    A.Free;
    B.Free;
  end;
end;

procedure TVittixBugFixTests.PageCountIgnoresClientFilter;
var
  Paged: TVittixPagedDataSet;
begin
  Paged := TVittixPagedDataSet.Create(nil);
  try
    Paged.FieldDefs.Add('ID', ftInteger);
    Paged.FieldDefs.Add('Name', ftString, 20);
    Paged.PageSize := 10;
    Paged.OnLoadPage := LoadPage;
    Paged.Filter := 'ID = 1';
    Paged.Filtered := True;
    Paged.OpenPage(0);
    Assert.IsTrue(Paged.HasMore, '25 rows, 10 per page');
    Paged.OpenPage(2);
    Assert.IsFalse(Paged.HasMore);
  finally
    Paged.Free;
  end;
end;

procedure TVittixBugFixTests.ClearingLastFilterReleasesPagedDataset;
var
  Paged: TVittixPagedDataSet;
  Form: TForm;
  Grid: TVittixDBGrid;
begin
  Paged := TVittixPagedDataSet.Create(nil);
  Form := nil;
  try
    Paged.FieldDefs.Add('ID', ftInteger);
    Paged.FieldDefs.Add('Name', ftString, 20);
    Paged.PageSize := 10;
    Paged.OnLoadPage := LoadPage;
    Paged.TotalCount := 25;
    Paged.VirtualScroll := True;
    Paged.OpenPage(0);
    Grid := CreateHeadlessGrid(Paged, Form);
    Grid.Controller.ApplyColumnFilterText('Name', '1');
    Assert.IsTrue(Paged.Filtered);
    Grid.Controller.ApplyColumnFilterText('Name', '');
    Assert.IsFalse(Paged.Filtered);
    Assert.AreEqual(25, Paged.RecordCount, 'whole-dataset scrolling is back');
  finally
    Form.Free;
    Paged.Free;
  end;
end;

procedure TVittixBugFixTests.AccentedLettersIgnoreCase;
const
  Lower = 'm'#$00FC'ller';
  Upper = 'M'#$00DC'LLER';
var
  Prefix: string;
begin
  FData.RecNo := 2;
  FData.Edit;
  FData.FieldByName('Name').AsString := Upper;
  FData.Post;
  for Prefix in TArray<string>.Create('', '=', '^', '$') do
  begin
    FGrid.Controller.ApplyColumnFilterText('Name', Prefix + Lower);
    Assert.AreEqual('2', Rows(FData), 'operator "' + Prefix + '"');
  end;
  FGrid.Controller.ApplyColumnFilterText('Name', '');
  FGrid.Controller.SetGlobalFilter(Lower);
  Assert.AreEqual('2', Rows(FData), 'global search');
end;

procedure TVittixBugFixTests.CurrencySymbolWithDotIsRemoved;
var
  Saved: TFormatSettings;
begin
  Saved := FormatSettings;
  try
    FormatSettings.CurrencyString := 'Rs.';
    FormatSettings.DecimalSeparator := '.';
    FormatSettings.ThousandSeparator := ',';
    FGrid.Controller.ApplyColumnFilterText('Score', '>Rs. 4.25');
    Assert.AreEqual('2 4 5', Rows(FData));
  finally
    FormatSettings := Saved;
  end;
end;

procedure TVittixBugFixTests.ExportToStringIgnoresFileEncoding;
var
  Exporter: TVittixDBGridExporter;
  Expected: string;
begin
  Exporter := TVittixDBGridExporter.Create(FGrid);
  try
    Expected := Exporter.ExportToString(vefCSV);
    Exporter.Options.Encoding := TEncoding.Unicode;
    Assert.AreEqual(Expected, Exporter.ExportToString(vefCSV));
    Assert.IsTrue(Exporter.Options.Encoding = TEncoding.Unicode);
  finally
    Exporter.Free;
  end;
end;

procedure TVittixBugFixTests.SingleFieldsExportLikeFloats;
var
  Data: TClientDataSet;
  Form: TForm;
  Exporter: TVittixDBGridExporter;
  Saved: Char;
begin
  Data := TClientDataSet.Create(nil);
  Form := nil;
  Exporter := nil;
  Saved := FormatSettings.DecimalSeparator;
  try
    Data.FieldDefs.Add('S', ftSingle);
    Data.FieldDefs.Add('F', ftFloat);
    Data.CreateDataSet;
    Data.AppendRecord([1.5, 1.5]);
    Exporter := TVittixDBGridExporter.Create(CreateHeadlessGrid(Data, Form));
    FormatSettings.DecimalSeparator := ',';
    Assert.IsTrue(Exporter.ExportToString(vefCSV).Contains('1.5,1.5'),
      Exporter.ExportToString(vefCSV));
  finally
    FormatSettings.DecimalSeparator := Saved;
    Exporter.Free;
    Form.Free;
    Data.Free;
  end;
end;

{ TVittixServerBugFixTests }

procedure TVittixServerBugFixTests.Setup;
var
  I: Integer;
begin
  FConnection := TFDConnection.Create(nil);
  FConnection.DriverName := 'SQLite';
  FConnection.Params.Values['Database'] := ':memory:';
  FConnection.Connected := True;
  FConnection.ExecSQL(
    'CREATE TABLE t (id INTEGER PRIMARY KEY, name VARCHAR(20), amount INTEGER)');
  FConnection.ExecSQL(
    'CREATE TABLE t2 (id INTEGER PRIMARY KEY, name VARCHAR(20), amount INTEGER)');
  FConnection.ExecSQL('INSERT INTO t2 VALUES (777, ''other'', 5)');
  for I := 1 to 40 do
    FConnection.ExecSQL(Format('INSERT INTO t VALUES (%d, ''n%d'', %d)',
      [I, I, (I * 7) mod 40]));
  FQuery := TFDQuery.Create(nil);
  FQuery.Connection := FConnection;
  FQuery.SQL.Text := 'SELECT id, name, amount FROM t';
  FQuery.Open;
  FGrid := CreateHeadlessGrid(FQuery, FForm);
  FGrid.Controller.Provider := TVittixFireDACProvider.Create(FQuery);
  FGrid.FilterMode := vcmServer;
end;

procedure TVittixServerBugFixTests.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FQuery);
  FreeAndNil(FConnection);
end;

function TVittixServerBugFixTests.First(ACount: Integer;
  const AField: string): string;
begin
  Result := '';
  FQuery.First;
  while (ACount > 0) and not FQuery.Eof do
  begin
    Result := Trim(Result + ' ' + FQuery.FieldByName(AField).AsString);
    FQuery.Next;
    Dec(ACount);
  end;
end;

procedure TVittixServerBugFixTests.SortByAmount;
begin
  FGrid.Controller.DoTitleClick(FGrid.Controller.FindColumnByFieldName('amount'));
end;

procedure TVittixServerBugFixTests.LayoutLoadSortsOnServer;
var
  Stream: TMemoryStream;
begin
  Stream := TMemoryStream.Create;
  try
    SortByAmount;
    FGrid.Controller.SaveLayoutToStream(Stream);
    FGrid.Controller.Clear;
    Assert.AreEqual('1 2 3', First(3));
    Stream.Position := 0;
    FGrid.Controller.LoadLayoutFromStream(Stream);
    Assert.IsTrue(FGrid.Controller.ServerSortActive);
    Assert.AreEqual('0 1 2 3', First(4, 'amount'));
  finally
    Stream.Free;
  end;
end;

procedure TVittixServerBugFixTests.ApplicationSQLChangeIsKept;
begin
  FGrid.Controller.ApplyColumnFilterText('amount', '>=5');
  Assert.IsTrue(FGrid.Controller.ServerFilterActive);
  FQuery.Close;
  FQuery.SQL.Text := 'SELECT id, name, amount FROM t2';
  FQuery.Open;
  Assert.AreEqual('777', First(5));
  FGrid.Controller.ApplyColumnFilterText('amount', '>=1');
  Assert.AreEqual('777', First(5), 'the new query is the one filtered');
  FGrid.Controller.ClearFilters;
  Assert.AreEqual('SELECT id, name, amount FROM t2', Trim(FQuery.SQL.Text));
end;

procedure TVittixServerBugFixTests.ClearingFilterKeepsRecord;
begin
  FGrid.Controller.ApplyColumnFilterText('amount', '>=5');
  FQuery.Locate('id', 30, []);
  FGrid.Controller.ApplyColumnFilterText('amount', '');
  Assert.AreEqual(30, FQuery.FieldByName('id').AsInteger);
end;

procedure TVittixServerBugFixTests.ClientSortWorksAfterServerSort;
var
  I: Integer;
begin
  for I := 1 to 3 do
    SortByAmount;
  FGrid.FilterMode := vcmClient;
  FGrid.ColumnInfo.FindByFieldName('amount').SortOrder := vsoAsc;
  FGrid.ColumnInfo.FindByFieldName('amount').SortIndex := 0;
  FGrid.Controller.ApplyState;
  Assert.AreEqual('0 1 2 3', First(4, 'amount'));
end;

procedure TVittixServerBugFixTests.RefuseSorted(DataSet: TDataSet);
begin
  if FQuery.SQL.Text.ToUpper.Contains('ORDER BY') then
    raise EDatabaseError.Create('the server refuses to sort');
end;

procedure TVittixServerBugFixTests.FailedSortKeepsServerFilter;
begin
  FGrid.Controller.ApplyColumnFilterText('amount', '>=35');
  Assert.AreEqual(5, Integer(Length(First(40).Split([' ']))));
  FQuery.BeforeOpen := RefuseSorted;
  Assert.WillRaise(SortByAmount, EDatabaseError);
  Assert.AreEqual(5, Integer(Length(First(40).Split([' ']))),
    'the filter that worked is still in force');
  Assert.IsTrue(FGrid.Controller.ServerFilterActive);
end;

procedure TVittixServerBugFixTests.ApplicationIndexReturnsAfterServerSort;
var
  I: Integer;
begin
  FQuery.IndexFieldNames := 'name';
  SortByAmount;
  Assert.AreEqual('', FQuery.IndexFieldNames, 'the server sorts');
  for I := 1 to 2 do
    SortByAmount;
  Assert.AreEqual('name', FQuery.IndexFieldNames);
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixBugFixTests);
  TDUnitX.RegisterTestFixture(TVittixServerBugFixTests);

end.
