unit Vittix.Tests.CheckboxSelection;

interface

uses System.Classes, System.SysUtils, System.Types, System.Variants, Data.DB,
  Datasnap.DBClient, FireDAC.Comp.Client, Vcl.Forms, Vcl.DBGrids, Vcl.Grids,
  Vcl.Graphics, Vcl.Controls, DUnitX.TestFramework, Vittix.DBGrid,
  Vittix.DBGrid.ColumnInfo, Vittix.DBGrid.Controller, Vittix.DBGrid.Layout,
  Vittix.DBGrid.Selection, Vittix.DBGrid.Exact.Aggregation,
  Vittix.DBGrid.Provider, Vittix.DBGrid.Paging.DataSet;

type
  [TestFixture]
  TVittixCheckboxSelectionTests = class
  private
    FData: TDataSet;
    FGrid: TVittixDBGrid;
    FForm: TForm;
    FMouseCalls, FKeyCalls: Integer;
    FCancelKey, FRemapKey: Boolean;
    procedure Prepare(FireDAC: Boolean = False);
    procedure Mouse(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
    procedure Key(Sender: TObject; var Code: Word; Shift: TShiftState);
    procedure Click(Row: Integer; Shift: TShiftState = []);
    procedure LoadPage(Sender: TObject; Page, Size: Integer; Data: TClientDataSet);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure DisabledByDefaultAndAddsRequiredOptions;
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure NativeBookmarksAreTheOnlySelectionStore(FireDAC: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure MouseTogglesClickedBufferedRow(FireDAC: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure ClickKeepsOtherChecksAndFiresMouseEvent(FireDAC: Boolean);
    [Test] procedure DoubleClickDoesNotToggleTwice;
    [Test] procedure HeaderBlankAndRightClicksDoNotToggle;
    [Test] procedure SpaceTogglesAndDoesNotStartSearch;
    [Test] procedure KeyEventCanCancelToggle;
    [TestCase('CDS edit', 'False,False')]
    [TestCase('FD edit', 'True,False')]
    [TestCase('CDS insert', 'False,True')]
    [TestCase('FD insert', 'True,True')]
    procedure EditingIsNeverPostedByCheckbox(FireDAC, Insert: Boolean);
    [Test] procedure DisabledAndEmptyDatasetsCannotToggle;
    [Test] procedure ClosedDatasetAndNilBindingsAreSafe;
    [Test] procedure RemovingRequiredOptionsDisablesCheckboxes;
    [Test] procedure DisableKeepsNativeSelection;
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure SelectedTotalsRefreshImmediately(FireDAC: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure SelectedScopeContainsOnlyCheckedIdentities(FireDAC: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure FilterAndRebindUseNativeSelectionLifetime(FireDAC: Boolean);
    [Test] procedure DfmRoundTripStoresModeAndOptions;
    [Test] procedure LayoutRoundTripAndLegacyDefaults;
    [Test] procedure IndicatorGeometryKeepsColumnsAndFrozenRegion;
    [Test] procedure GroupingTemporarilySuspendsCheckboxes;
    [Test] procedure PaintPreservesCursorAndSelection;
    [Test] procedure NativeArrowSelectionBehaviorIsRetained;
    [Test] procedure PageReplacementDoesNotSelectWrongIdentity;
    [Test] procedure ControllerRemovalIsSafe;
    [Test] procedure NativeCheckboxRendering;
    [Test] procedure FilterChangeCannotExportWrongCheckedIdentity;
    [Test] procedure SortChangeClearsBookmarkOrdering;
    [Test] procedure UnscopedPagedBookmarksAreRejected;
    [Test] procedure KeyEventRemapsExactlyOnce;
    [Test] procedure CheckedRowsKeepSelectionBackground;
    [Test] procedure ReapplyingFilterClearsUnversionedSelection;
    [Test] procedure CheckboxClickAcquiresKeyboardFocus;
    [Test] procedure ActiveEditorKeepsSpaceKey;
  end;

implementation

uses Winapi.Windows, Vcl.StdCtrls, Vcl.Imaging.pngimage, Vittix.Tests.TestData;

type TCheckboxGridAccess = class(TVittixDBGrid);

procedure TVittixCheckboxSelectionTests.Setup;
begin
  FData := nil; FForm := nil; FGrid := nil; FMouseCalls := 0; FKeyCalls := 0; FCancelKey := False; FRemapKey := False;
end;

procedure TVittixCheckboxSelectionTests.TearDown;
begin FreeAndNil(FForm); FreeAndNil(FData) end;

procedure TVittixCheckboxSelectionTests.Prepare(FireDAC: Boolean);
var I: Integer;
begin
  if FireDAC then FData := TFDMemTable.Create(nil) else FData := TClientDataSet.Create(nil);
  FData.FieldDefs.Add('ID', ftInteger); FData.FieldDefs.Add('Amount', ftLargeint);
  if FireDAC then TFDMemTable(FData).CreateDataSet else TClientDataSet(FData).CreateDataSet;
  for I := 1 to 4 do
  begin
    FData.Append; FData.Fields[0].AsInteger := I;
    FData.Fields[1].AsLargeInt := I * 10; FData.Post;
  end;
  FGrid := CreateHeadlessGrid(FData, FForm); FGrid.SetBounds(0, 0, 500, 300);
  FGrid.FooterVisible := False; FGrid.IncrementalSearchMode := ismAlways;
  FGrid.SelectionCheckboxes := True; FData.First;
end;

procedure TVittixCheckboxSelectionTests.Mouse(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
begin Assert.AreSame(FGrid, Sender); Inc(FMouseCalls) end;

procedure TVittixCheckboxSelectionTests.Key(Sender: TObject; var Code: Word; Shift: TShiftState);
begin Assert.AreSame(FGrid, Sender); Inc(FKeyCalls); if FCancelKey then Code := 0 else if FRemapKey then Code := VK_DOWN end;

procedure TVittixCheckboxSelectionTests.Click(Row: Integer; Shift: TShiftState);
var R: TRect;
begin
  R := FGrid.GetCellRect(0, Row);
  TCheckboxGridAccess(FGrid).MouseDown(mbLeft, Shift, (R.Left + R.Right) div 2, (R.Top + R.Bottom) div 2);
end;

procedure TVittixCheckboxSelectionTests.DisabledByDefaultAndAddsRequiredOptions;
var Grid: TVittixDBGrid;
begin
  Grid := TVittixDBGrid.Create(nil);
  try
    Assert.IsFalse(Grid.SelectionCheckboxes); Assert.IsFalse(Grid.SelectionCheckboxesActive);
    Grid.Options := Grid.Options - [dgIndicator, dgMultiSelect]; Grid.SelectionCheckboxes := True;
    Assert.IsTrue(dgIndicator in Grid.Options); Assert.IsTrue(dgMultiSelect in Grid.Options);
    Assert.AreEqual(1, Grid.GetIndicatorOffset); Assert.IsTrue(Grid.SelectionCheckboxesActive);
  finally Grid.Free end;
end;

procedure TVittixCheckboxSelectionTests.NativeBookmarksAreTheOnlySelectionStore(FireDAC: Boolean);
begin
  Prepare(FireDAC); Assert.IsTrue(FGrid.ToggleCurrentRowSelection);
  Assert.AreEqual(1, FGrid.SelectedRows.Count); Assert.IsTrue(FGrid.SelectedRows.CurrentRowSelected);
  FData.Next; FGrid.ToggleCurrentRowSelection; Assert.AreEqual(2, FGrid.SelectedRows.Count);
  FGrid.ToggleCurrentRowSelection; Assert.AreEqual(1, FGrid.SelectedRows.Count);
  FData.First; Assert.IsTrue(FGrid.IsCurrentRowChecked);
  FGrid.SelectedRows.Clear; Assert.IsFalse(TVittixRowSelection.Checked(FGrid));
end;

procedure TVittixCheckboxSelectionTests.MouseTogglesClickedBufferedRow(FireDAC: Boolean);
begin
  Prepare(FireDAC); Click(3);
  Assert.AreEqual(3, FData.Fields[0].AsInteger); Assert.AreEqual(1, FGrid.SelectedRows.Count);
  Assert.IsTrue(FGrid.SelectedRows.CurrentRowSelected);
end;

procedure TVittixCheckboxSelectionTests.ClickKeepsOtherChecksAndFiresMouseEvent(FireDAC: Boolean);
begin
  Prepare(FireDAC); FGrid.OnMouseDown := Mouse;
  Click(1); Click(3); Assert.AreEqual(2, FGrid.SelectedRows.Count);
  Click(1, [ssCtrl]); Assert.AreEqual(1, FGrid.SelectedRows.Count);
  Assert.AreEqual(3, FMouseCalls);
  FData.Locate('ID', 3, []); Assert.IsTrue(FGrid.SelectedRows.CurrentRowSelected);
end;

procedure TVittixCheckboxSelectionTests.DoubleClickDoesNotToggleTwice;
begin
  Prepare; Click(1); Click(1, [ssDouble]);
  Assert.AreEqual(1, FGrid.SelectedRows.Count); Assert.AreEqual(dsBrowse, FData.State);
end;

procedure TVittixCheckboxSelectionTests.HeaderBlankAndRightClicksDoNotToggle;
var R: TRect;
begin
  Prepare; Click(0); Click(8);
  R := FGrid.GetCellRect(0, 1); FForm.Show;
  try TCheckboxGridAccess(FGrid).MouseDown(mbRight, [], R.Left + 2, R.Top + 2)
  finally FForm.Hide end;
  Assert.AreEqual(0, FGrid.SelectedRows.Count);
end;

procedure TVittixCheckboxSelectionTests.SpaceTogglesAndDoesNotStartSearch;
var Code: Word; Ch: Char;
begin
  Prepare; FGrid.OnKeyDown := Key; Code := VK_SPACE;
  TCheckboxGridAccess(FGrid).KeyDown(Code, []); Assert.AreEqual<Word>(0, Code);
  Ch := ' '; TCheckboxGridAccess(FGrid).KeyPress(Ch); Assert.AreEqual<Char>(#0, Ch);
  Assert.AreEqual(1, FGrid.SelectedRows.Count); Assert.AreEqual(dsBrowse, FData.State);
  Code := VK_SPACE; TCheckboxGridAccess(FGrid).KeyDown(Code, [ssCtrl]);
  Assert.AreEqual(0, FGrid.SelectedRows.Count); Assert.AreEqual(2, FKeyCalls);
end;

procedure TVittixCheckboxSelectionTests.KeyEventCanCancelToggle;
var Code: Word;
begin
  Prepare; FGrid.OnKeyDown := Key; FCancelKey := True; Code := VK_SPACE;
  TCheckboxGridAccess(FGrid).KeyDown(Code, []);
  Assert.AreEqual(0, FGrid.SelectedRows.Count); Assert.AreEqual(1, FKeyCalls);
end;

procedure TVittixCheckboxSelectionTests.EditingIsNeverPostedByCheckbox(FireDAC, Insert: Boolean);
var State: TDataSetState;
begin
  Prepare(FireDAC); FGrid.ToggleCurrentRowSelection;
  if Insert then FData.Append else FData.Edit;
  FData.Fields[1].AsLargeInt := 99; State := FData.State;
  Assert.IsFalse(FGrid.ToggleCurrentRowSelection); Click(2);
  Assert.AreEqual(State, FData.State); Assert.AreEqual(Int64(99), FData.Fields[1].AsLargeInt);
  Assert.AreEqual(1, FGrid.SelectedRows.Count); FData.Cancel;
end;

procedure TVittixCheckboxSelectionTests.DisabledAndEmptyDatasetsCannotToggle;
begin
  Prepare; FGrid.Enabled := False; Assert.IsFalse(FGrid.ToggleCurrentRowSelection);
  FGrid.Enabled := True; TClientDataSet(FData).EmptyDataSet;
  Assert.IsFalse(FGrid.ToggleCurrentRowSelection); Assert.AreEqual(0, FGrid.SelectedRows.Count);
end;

procedure TVittixCheckboxSelectionTests.ClosedDatasetAndNilBindingsAreSafe;
begin
  Prepare; FData.Close; Assert.IsFalse(FGrid.ToggleCurrentRowSelection);
  FGrid.DataSource.DataSet := nil; Assert.IsFalse(FGrid.ToggleCurrentRowSelection);
  FGrid.DataSource := nil; Assert.IsFalse(FGrid.ToggleCurrentRowSelection);
end;

procedure TVittixCheckboxSelectionTests.RemovingRequiredOptionsDisablesCheckboxes;
begin
  Prepare; FGrid.Options := FGrid.Options - [dgIndicator];
  Assert.IsFalse(FGrid.SelectionCheckboxesActive); Assert.IsFalse(FGrid.ToggleCurrentRowSelection);
  FGrid.SelectionCheckboxes := True; FGrid.Options := FGrid.Options - [dgMultiSelect];
  Assert.IsFalse(FGrid.SelectionCheckboxesActive);
end;

procedure TVittixCheckboxSelectionTests.DisableKeepsNativeSelection;
begin
  Prepare; FGrid.ToggleCurrentRowSelection; FGrid.SelectionCheckboxes := False;
  Assert.IsFalse(FGrid.SelectionCheckboxesActive); Assert.AreEqual(1, FGrid.SelectedRows.Count);
  Assert.IsTrue(dgMultiSelect in FGrid.Options); Assert.AreEqual(11, FGrid.GetIndicatorWidth);
end;

procedure TVittixCheckboxSelectionTests.SelectedTotalsRefreshImmediately(FireDAC: Boolean);
begin
  Prepare(FireDAC); FGrid.Controller.AggregationNumericMode := vanExact;
  FGrid.ColumnInfo[1].AggregationType := vatSum; FGrid.AggregationScope := vdsSelectedRows;
  FGrid.ToggleCurrentRowSelection; FData.Next; FGrid.ToggleCurrentRowSelection;
  Assert.AreEqual(Int64(30), Int64(FGrid.Controller.AggregationEngine.GetExactAggregation(FGrid.ColumnInfo[1]).Value));
  FGrid.ToggleCurrentRowSelection;
  Assert.AreEqual(Int64(10), Int64(FGrid.Controller.AggregationEngine.GetExactAggregation(FGrid.ColumnInfo[1]).Value));
end;

procedure TVittixCheckboxSelectionTests.SelectedScopeContainsOnlyCheckedIdentities(FireDAC: Boolean);
var Scope: TDataSet;
begin
  Prepare(FireDAC); FGrid.ToggleCurrentRowSelection; FData.Locate('ID', 3, []); FGrid.ToggleCurrentRowSelection;
  Scope := FGrid.Controller.OpenDataScope(vdsSelectedRows);
  try
    Assert.AreEqual(2, Scope.RecordCount); Assert.AreEqual(1, Scope.Fields[0].AsInteger);
    Scope.Next; Assert.AreEqual(3, Scope.Fields[0].AsInteger);
  finally Scope.Free end;
  Assert.AreEqual(3, FData.Fields[0].AsInteger);
end;

procedure TVittixCheckboxSelectionTests.FilterAndRebindUseNativeSelectionLifetime(FireDAC: Boolean);
var Other: TClientDataSet;
begin
  Prepare(FireDAC); FGrid.ToggleCurrentRowSelection;
  FGrid.ColumnInfo[0].HasFilter := True; FGrid.ColumnInfo[0].FilterText := '>=2';
  FGrid.Controller.RefreshFiltering; FData.First;
  Assert.AreEqual(2, FData.Fields[0].AsInteger, 'filtered fixture');
  Assert.IsFalse(TVittixRowSelection.Checked(FGrid), 'filtered current row');
  Other := TClientDataSet.Create(nil);
  try
    Other.FieldDefs.Assign(FData.FieldDefs); Other.CreateDataSet; Other.AppendRecord([99, 100]);
    FGrid.DataSource.DataSet := Other;
    Assert.AreEqual(0, FGrid.SelectedRows.Count); FGrid.ToggleCurrentRowSelection;
    Assert.AreEqual(1, FGrid.SelectedRows.Count);
  finally Other.Free end;
  Assert.IsFalse(FGrid.ToggleCurrentRowSelection, 'freed rebind source');
end;

procedure TVittixCheckboxSelectionTests.DfmRoundTripStoresModeAndOptions;
var Stream: TMemoryStream; Grid: TVittixDBGrid;
begin
  Prepare; Stream := TMemoryStream.Create; Grid := TVittixDBGrid.Create(nil);
  try
    Stream.WriteComponent(FGrid); Stream.Position := 0; Stream.ReadComponent(Grid);
    Assert.IsTrue(Grid.SelectionCheckboxes); Assert.IsTrue(Grid.SelectionCheckboxesActive);
    Assert.AreEqual(0, Grid.SelectedRows.Count);
  finally Grid.Free; Stream.Free end;
end;

procedure TVittixCheckboxSelectionTests.LayoutRoundTripAndLegacyDefaults;
var Stream: TMemoryStream; Legacy: TStringStream;
begin
  Prepare; Stream := TMemoryStream.Create;
  try
    FGrid.Controller.SaveLayoutToStream(Stream); FGrid.SelectionCheckboxes := False;
    Stream.Position := 0; FGrid.Controller.LoadLayoutFromStream(Stream);
    Assert.IsTrue(FGrid.SelectionCheckboxesActive);
  finally Stream.Free end;
  Legacy := TStringStream.Create('{"version":2,"columns":[]}', TEncoding.UTF8);
  try FGrid.Controller.LoadLayoutFromStream(Legacy) finally Legacy.Free end;
  Assert.IsFalse(FGrid.SelectionCheckboxes);
end;

procedure TVittixCheckboxSelectionTests.IndicatorGeometryKeepsColumnsAndFrozenRegion;
begin
  Prepare; FGrid.FrozenColumns := 1;
  Assert.AreEqual(2, FGrid.Columns.Count); Assert.AreEqual(1, FGrid.GetIndicatorOffset);
  Assert.AreEqual(FGrid.GetIndicatorWidth + 1, FGrid.GetCellRect(1, 1).Left);
  Assert.AreSame(FGrid.Columns[0], FGrid.ColumnAtGridCol(1));
  Assert.AreSame(FGrid.Columns[1], FGrid.ColumnAtGridCol(2));
end;

procedure TVittixCheckboxSelectionTests.GroupingTemporarilySuspendsCheckboxes;
begin
  Prepare; FGrid.Grouping.Fields.Add('ID'); FGrid.Grouping.Enabled := True; FGrid.RefreshGrouping;
  Assert.IsFalse(FGrid.SelectionCheckboxesActive); Assert.IsFalse(FGrid.ToggleCurrentRowSelection);
  FGrid.Grouping.Enabled := False;
  Assert.IsTrue(FGrid.SelectionCheckboxesActive); Assert.IsTrue(FGrid.GetIndicatorWidth >= 22);
end;

procedure TVittixCheckboxSelectionTests.PaintPreservesCursorAndSelection;
var I: Integer; Saved: TBookmark; R: TRect;
begin
  Prepare; FData.Locate('ID', 3, []); FGrid.ToggleCurrentRowSelection; Saved := Copy(FData.Bookmark);
  for I := 1 to 4 do
  begin
    R := FGrid.GetCellRect(0, I); TCheckboxGridAccess(FGrid).DrawCell(0, I, R, [gdFixed]);
  end;
  Assert.AreEqual(0, FData.CompareBookmarks(Saved, FData.Bookmark));
  Assert.AreEqual(1, FGrid.SelectedRows.Count); Assert.IsFalse(FData.ControlsDisabled);
end;

procedure TVittixCheckboxSelectionTests.NativeArrowSelectionBehaviorIsRetained;
var Code: Word;
begin
  Prepare; FGrid.ToggleCurrentRowSelection; Code := VK_DOWN;
  TCheckboxGridAccess(FGrid).KeyDown(Code, []);
  Assert.AreEqual(2, FData.Fields[0].AsInteger); Assert.AreEqual(0, FGrid.SelectedRows.Count);
end;

procedure TVittixCheckboxSelectionTests.LoadPage(Sender: TObject; Page, Size: Integer; Data: TClientDataSet);
var I: Integer;
begin for I := 1 to Size do Data.AppendRecord([Page * Size + I]) end;

procedure TVittixCheckboxSelectionTests.PageReplacementDoesNotSelectWrongIdentity;
var Paged: TVittixPagedDataSet;
begin
  Paged := TVittixPagedDataSet.Create(nil); FData := Paged;
  Paged.FieldDefs.Add('ID', ftInteger); Paged.PageSize := 3; Paged.VirtualScroll := True; Paged.TotalCount := 6; Paged.OnLoadPage := LoadPage; Paged.OpenPage(0);
  FGrid := CreateHeadlessGrid(Paged, FForm); FGrid.SelectionCheckboxes := True;
  FGrid.ToggleCurrentRowSelection; Paged.OpenPage(1);
  Assert.IsFalse(TVittixRowSelection.Checked(FGrid));
  Assert.IsTrue(FGrid.ToggleCurrentRowSelection); Assert.AreEqual(4, Paged.Fields[0].AsInteger);
  Assert.IsTrue(FGrid.SelectedRows.CurrentRowSelected);
end;

procedure TVittixCheckboxSelectionTests.ControllerRemovalIsSafe;
begin
  Prepare; FGrid.Controller.Free; Assert.IsTrue(FGrid.ToggleCurrentRowSelection);
  Assert.AreEqual(1, FGrid.SelectedRows.Count);
end;

procedure TVittixCheckboxSelectionTests.NativeCheckboxRendering;
var Dir: string; Bitmap: Vcl.Graphics.TBitmap; Png: TPngImage;
begin
  Prepare; FGrid.ToggleCurrentRowSelection; FData.Locate('ID', 3, []); FGrid.ToggleCurrentRowSelection;
  Assert.IsTrue(FGrid.GetIndicatorWidth >= 22);
  Dir := GetEnvironmentVariable('VITTIX_CHECKBOX_ARTIFACT_DIR'); if Dir = '' then Exit;
  ForceDirectories(Dir); Bitmap := Vcl.Graphics.TBitmap.Create; Png := TPngImage.Create;
  try
    FForm.ClientWidth := FGrid.Width; FForm.ClientHeight := FGrid.Height;
    FForm.Show;
    try
      Application.ProcessMessages;
      Bitmap.SetSize(FGrid.Width, FGrid.Height); FGrid.PaintTo(Bitmap.Canvas.Handle, 0, 0);
    finally FForm.Hide end;
    Png.Assign(Bitmap); Png.SaveToFile(IncludeTrailingPathDelimiter(Dir) + 'checkbox-selection.png');
  finally Png.Free; Bitmap.Free end;
end;

procedure TVittixCheckboxSelectionTests.FilterChangeCannotExportWrongCheckedIdentity;
var Scope: TDataSet;
begin
  Prepare; FGrid.ToggleCurrentRowSelection;
  FGrid.ColumnInfo[0].HasFilter := True; FGrid.ColumnInfo[0].FilterText := '>=2';
  FGrid.Controller.RefreshFiltering;
  Scope := FGrid.Controller.OpenDataScope(vdsSelectedRows);
  try Assert.AreEqual(0, Scope.RecordCount) finally Scope.Free end;
  Assert.AreEqual(0, FGrid.SelectedRows.Count);
end;

procedure TVittixCheckboxSelectionTests.SortChangeClearsBookmarkOrdering;
begin
  Prepare; FGrid.ToggleCurrentRowSelection;
  TClientDataSet(FData).AddIndex('ByAmount', 'Amount', [ixDescending]);
  TClientDataSet(FData).IndexName := 'ByAmount';
  FGrid.ValidateRowSelection; Assert.AreEqual(0, FGrid.SelectedRows.Count);
end;

procedure TVittixCheckboxSelectionTests.UnscopedPagedBookmarksAreRejected;
var Paged: TVittixPagedDataSet;
begin
  Paged := TVittixPagedDataSet.Create(nil); FData := Paged;
  Paged.FieldDefs.Add('ID', ftInteger); Paged.PageSize := 3;
  Paged.OnLoadPage := LoadPage; Paged.OpenPage(0);
  FGrid := CreateHeadlessGrid(Paged, FForm); FGrid.SelectionCheckboxes := True;
  Assert.IsFalse(FGrid.ToggleCurrentRowSelection);
  FGrid.SelectedRows.CurrentRowSelected := True; FGrid.ValidateRowSelection;
  Assert.AreEqual(0, FGrid.SelectedRows.Count);
end;

procedure TVittixCheckboxSelectionTests.KeyEventRemapsExactlyOnce;
var Code: Word;
begin
  Prepare; FGrid.OnKeyDown := Key; FRemapKey := True; Code := VK_SPACE;
  TCheckboxGridAccess(FGrid).KeyDown(Code, []);
  Assert.AreEqual(1, FKeyCalls); Assert.AreEqual(2, FData.Fields[0].AsInteger);
  Assert.AreEqual(0, FGrid.SelectedRows.Count);
end;


procedure TVittixCheckboxSelectionTests.CheckedRowsKeepSelectionBackground;
var R: TRect;
begin
  Prepare; FGrid.ToggleCurrentRowSelection; FData.Locate('ID', 3, []); FGrid.ToggleCurrentRowSelection;
  R := FGrid.GetCellRect(1, 1); TCheckboxGridAccess(FGrid).DrawCell(1, 1, R, []);
  Assert.AreEqual<TColor>(clHighlight, FGrid.Canvas.Brush.Color);
end;

procedure TVittixCheckboxSelectionTests.ReapplyingFilterClearsUnversionedSelection;
begin
  Prepare; FGrid.Controller.SetGlobalFilter(''); FGrid.ToggleCurrentRowSelection;
  FGrid.Controller.SetGlobalFilter('');
  Assert.AreEqual(0, FGrid.SelectedRows.Count);
end;

procedure TVittixCheckboxSelectionTests.CheckboxClickAcquiresKeyboardFocus;
var Edit: TEdit;
begin
  Prepare; Edit := TEdit.Create(FForm); Edit.Parent := FForm; Edit.SetBounds(0, 310, 100, 24);
  FForm.ClientHeight := 350; FForm.Show;
  try
    Edit.SetFocus; Assert.IsTrue(Edit.Focused); Click(1);
    Assert.IsTrue(FGrid.Focused); Assert.AreEqual(1, FGrid.SelectedRows.Count);
  finally FForm.Hide end;
end;

procedure TVittixCheckboxSelectionTests.ActiveEditorKeepsSpaceKey;
var Code: Word;
begin
  Prepare; FForm.Show;
  try
    FGrid.SetFocus; FGrid.SelectedIndex := 1;
    TCheckboxGridAccess(FGrid).EditorMode := True; FData.Edit;
    Assert.IsTrue(TCheckboxGridAccess(FGrid).EditorMode);
    Code := VK_SPACE; TCheckboxGridAccess(FGrid).KeyDown(Code, []);
    Assert.AreEqual<Word>(VK_SPACE, Code); Assert.AreEqual(dsEdit, FData.State);
    Assert.AreEqual(0, FGrid.SelectedRows.Count); FData.Cancel;
  finally FForm.Hide end;
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixCheckboxSelectionTests);
end.
