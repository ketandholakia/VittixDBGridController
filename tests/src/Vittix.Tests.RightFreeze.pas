unit Vittix.Tests.RightFreeze;

interface

uses
  Winapi.Windows,
  Winapi.Messages,
  System.Types,
  System.Classes,
  System.SysUtils,
  Datasnap.DBClient,
  Vcl.Controls,
  Vcl.Graphics,
  Vcl.Forms,
  Vcl.Grids,
  Vcl.DBGrids,
  DUnitX.TestFramework,
  Vittix.DBGrid,
  Vittix.DBGrid.ColumnInfo;

type
  TRightGridAccess = class(TVittixDBGrid);

  // Seven 100 pixel columns in a grid about 400 pixels wide.
  [TestFixture]
  TVittixRightFreezeTests = class
  private
    FData: TClientDataSet;
    FForm: TForm;
    FGrid: TVittixDBGrid;
    FChanged: Integer;
    procedure HandleChanged(Sender: TObject);
    function CellOf(const AField: string): TRect;
    function Shown: string;
    procedure CheckWidths;
    procedure Freeze(ACount: Integer);
    procedure Press(AKey: Word; AShift: TShiftState = []);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure OffLeavesTheGridAlone;
    [Test] procedure StaysAtTheRightEdgeWhileScrolling;
    [Test] procedure ScrollBarCoversTheScrollingColumns;
    [Test] procedure NoScrollBarWhenEverythingFits;
    [Test] procedure FocusBringsAColumnIntoView;
    [Test] procedure ArrowKeysReachScrolledOutColumns;
    [Test] procedure ClickFindsTheFrozenColumn;
    [Test] procedure WorksWithLeftFrozenColumns;
    [Test] procedure FreezingKeepsTheScrollPosition;
    [Test] procedure CountIsClamped;
    [Test] procedure NarrowGridScrollsEverything;
    [Test] procedure ResizingKeepsTheOtherWidths;
    [Test] procedure ResizingACutColumnChangesItByTheDistance;
    [Test] procedure WidthFromCodeIsKept;
    [Test] procedure ScrollingDoesNotTouchTheLayout;
    [Test] procedure ColumnsCannotCrossTheBoundary;
    [Test] procedure HiddenColumnsShrinkTheRegion;
    [Test] procedure LayoutRoundTrip;
    [Test] procedure UnfreezeRestoresNormalScrolling;
    [Test] procedure FreezeFromColumnCountsVisibleColumns;
    [Test] procedure FooterAndFilterRowFollow;
    [Test] procedure FooterSkipsHiddenColumns;
    [Test] procedure WithoutColumnLines;
    [Test] procedure RightToLeftFreezesAtTheLeft;
    [Test] procedure MouseOnAVisibleGrid;
    [Test] procedure SurvivesReopenAndHandleRecreation;
  end;

implementation

uses
  Vittix.DBGrid.FooterPanel,
  Vittix.Tests.TestData;

procedure TVittixRightFreezeTests.Setup;
begin
  FChanged := 0;
  FData := CreateSampleDataSet;
  FData.First;
  FGrid := CreateHeadlessGrid(FData, FForm);
  FForm.ClientWidth := 420;
  FForm.ClientHeight := 260;
  FGrid.BorderStyle := bsNone;
  FGrid.SetBounds(0, 0, 420, 240);
  FGrid.TabStop := False; // scrolling must not try to focus a hidden form
  FGrid.HandleNeeded;
  FGrid.SelectedIndex := 0;
end;

procedure TVittixRightFreezeTests.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FData);
end;

procedure TVittixRightFreezeTests.HandleChanged(Sender: TObject);
begin
  Inc(FChanged);
end;

function TVittixRightFreezeTests.CellOf(const AField: string): TRect;
begin
  Result := FGrid.GetCellRect(
    FGrid.Controller.FindColumnByFieldName(AField).Index + FGrid.GetIndicatorOffset, 1);
end;

// The columns on screen, found the way a mouse click finds them.
function TVittixRightFreezeTests.Shown: string;
var
  X: Integer;
  Column, Last: TColumn;
begin
  Result := '';
  Last := nil;
  for X := 0 to FGrid.ClientWidth - 1 do
  begin
    Column := FGrid.ColumnAtGridCol(TRightGridAccess(FGrid).MouseCoord(X, 5).X);
    if (Column <> nil) and (Column <> Last) then
      Result := Result + Column.FieldName + ' ';
    if Column <> nil then Last := Column;
  end;
  Result := Trim(Result);
end;

procedure TVittixRightFreezeTests.CheckWidths;
var
  I: Integer;
begin
  for I := 0 to FGrid.Columns.Count - 1 do
    if FGrid.Columns[I].Visible then
      Assert.AreEqual(100, FGrid.Columns[I].Width, FGrid.Columns[I].FieldName);
end;

procedure TVittixRightFreezeTests.Press(AKey: Word; AShift: TShiftState);
begin
  TRightGridAccess(FGrid).KeyDown(AKey, AShift);
end;

procedure TVittixRightFreezeTests.Freeze(ACount: Integer);
begin
  FGrid.RightFrozenColumns := ACount;
  // The changed scroll bar style recreates the window; the VCL puts that off
  // while the form is hidden.
  FGrid.HandleNeeded;
end;

procedure TVittixRightFreezeTests.OffLeavesTheGridAlone;
begin
  Assert.AreEqual(0, FGrid.RightFrozenColumns);
  FGrid.SelectedIndex := 6;
  Assert.IsTrue(FGrid.GetLeftCol > 1, 'the VCL scrolls');
end;

procedure TVittixRightFreezeTests.StaysAtTheRightEdgeWhileScrolling;
var
  I, Edge: Integer;
begin
  Freeze(1);
  Assert.AreEqual('ID Name Amount IsActive', Shown);
  Edge := FGrid.ClientWidth;
  for I := 0 to 8 do
  begin
    Assert.IsTrue(Abs(CellOf('IsActive').Right - Edge) <= 2, 'step ' + I.ToString);
    Assert.AreEqual(100, CellOf('IsActive').Width);
    FGrid.Perform(WM_HSCROLL, SB_LINERIGHT, 0);
  end;
  Assert.AreEqual('Notes Created IsActive', Shown.Substring(Shown.IndexOf('Notes')));
  Assert.IsTrue(CellOf('Created').Width >= 100, 'the last one ends in full view');
  CheckWidths;
  FGrid.Perform(WM_HSCROLL, SB_LEFT, 0);
  Assert.AreEqual('ID Name Amount IsActive', Shown);
end;

procedure TVittixRightFreezeTests.ScrollBarCoversTheScrollingColumns;
var
  Info: TScrollInfo;

  procedure Read;
  begin
    Info := Default(TScrollInfo);
    Info.cbSize := SizeOf(Info);
    Info.fMask := SIF_ALL;
    GetScrollInfo(FGrid.Handle, SB_HORZ, Info);
  end;

begin
  Freeze(1);
  Read;
  Assert.AreEqual(0, Info.nPos);
  Assert.IsTrue(Info.nMax > Integer(Info.nPage) - 1);
  Assert.IsTrue(GetWindowLong(FGrid.Handle, GWL_STYLE) and WS_HSCROLL <> 0);
  FGrid.Perform(WM_HSCROLL, SB_RIGHT, 0);
  Read;
  Assert.AreEqual(Info.nMax - Integer(Info.nPage) + 1, Info.nPos, 'at the end');
  FGrid.Perform(WM_HSCROLL, MakeLong(SB_THUMBTRACK, 1), 0);
  Read;
  Assert.AreEqual(1, Info.nPos);
  Assert.IsTrue(Shown.StartsWith('Name '), Shown);
end;

procedure TVittixRightFreezeTests.NoScrollBarWhenEverythingFits;
begin
  Freeze(1);
  FGrid.Width := 900;
  Assert.AreEqual('ID Name Amount Score Notes Created IsActive', Shown);
  Assert.IsTrue(GetWindowLong(FGrid.Handle, GWL_STYLE) and WS_HSCROLL = 0);
  Assert.AreEqual(100, CellOf('Created').Width, 'nothing is stretched');
  FGrid.Width := 420;
  Assert.AreEqual('ID Name Amount IsActive', Shown);
end;

procedure TVittixRightFreezeTests.FocusBringsAColumnIntoView;
begin
  Freeze(1);
  FGrid.SelectedField := FData.FieldByName('Notes');
  Assert.IsTrue(CellOf('Notes').Width >= 100, 'a ' + Shown + CellOf('Notes').Width.ToString);
  Assert.IsTrue(CellOf('Notes').Right <= CellOf('IsActive').Left, 'b');
  FGrid.SelectedField := FData.FieldByName('IsActive');
  Assert.IsTrue(CellOf('Notes').Width >= 100, 'a frozen column does not scroll');
  FGrid.SelectedField := FData.FieldByName('ID');
  Assert.IsTrue(Shown.StartsWith('ID '), Shown);
end;

procedure TVittixRightFreezeTests.ArrowKeysReachScrolledOutColumns;
var
  I: Integer;
begin
  Freeze(2);
  FGrid.SelectedIndex := 0;
  for I := 1 to 6 do
  begin
    Press(VK_RIGHT);
    Assert.AreEqual(I, FGrid.SelectedIndex, 'right');
    Assert.IsTrue(CellOf(FGrid.SelectedField.FieldName).Width > 0);
  end;
  Press(VK_RIGHT);
  Assert.AreEqual(6, FGrid.SelectedIndex);
  for I := 5 downto 0 do
  begin
    Press(VK_LEFT);
    Assert.AreEqual(I, FGrid.SelectedIndex, 'left');
  end;
  Press(VK_END);
  Assert.AreEqual(6, FGrid.SelectedIndex);
  FGrid.Perform(WM_HSCROLL, SB_RIGHT, 0);
  Press(VK_HOME);
  Assert.AreEqual(0, FGrid.SelectedIndex);
end;

procedure TVittixRightFreezeTests.ClickFindsTheFrozenColumn;
var
  R: TRect;
begin
  Freeze(1);
  FGrid.Perform(WM_HSCROLL, SB_LINERIGHT, 0);
  R := CellOf('IsActive');
  Assert.AreEqual(7, TRightGridAccess(FGrid).MouseCoord(R.Left + 5, R.Top + 3).X);
  R := CellOf('Name');
  Assert.AreEqual(2, TRightGridAccess(FGrid).MouseCoord(R.Left + 5, R.Top + 3).X);
end;

procedure TVittixRightFreezeTests.WorksWithLeftFrozenColumns;
begin
  FGrid.FrozenColumns := 1;
  Freeze(1);
  FGrid.Perform(WM_HSCROLL, SB_LINERIGHT, 0);
  Assert.AreEqual('ID Amount Score IsActive', Shown);
  Assert.AreEqual(1, FGrid.FrozenColumns);
  FGrid.Perform(WM_HSCROLL, SB_RIGHT, 0);
  Assert.IsTrue(Shown.StartsWith('ID '), Shown);
  Assert.IsTrue(Shown.EndsWith('Created IsActive'), Shown);
  CheckWidths;
end;

procedure TVittixRightFreezeTests.FreezingKeepsTheScrollPosition;
begin
  FGrid.SelectedIndex := 4;
  Assert.IsFalse(Shown.StartsWith('ID '), 'scrolled');
  Freeze(1);
  Assert.IsFalse(Shown.StartsWith('ID '), Shown);
  Assert.IsTrue(CellOf('Notes').Width >= 100, Shown);
end;

procedure TVittixRightFreezeTests.CountIsClamped;
begin
  Freeze(99);
  Assert.AreEqual(6, FGrid.RightFrozenColumns);
  FGrid.FrozenColumns := 3;
  Assert.AreEqual(0, FGrid.FrozenColumns, 'one column has to scroll');
  FGrid.RightFrozenColumns := -1;
  Assert.AreEqual(0, FGrid.RightFrozenColumns);
  FGrid.FrozenColumns := 3;
  Freeze(99);
  Assert.AreEqual(3, FGrid.RightFrozenColumns);
end;

procedure TVittixRightFreezeTests.NarrowGridScrollsEverything;
begin
  Freeze(5);
  Assert.IsTrue(Shown.StartsWith('ID Name '), Shown);
  FGrid.SelectedIndex := 6;
  Assert.IsTrue(CellOf('IsActive').Width >= 100);
  Assert.AreEqual(5, FGrid.RightFrozenColumns, 'kept for when there is room');
  CheckWidths;
end;

procedure TVittixRightFreezeTests.ResizingKeepsTheOtherWidths;
begin
  Freeze(1);
  // What the VCL does when the user drops a column border.
  TRightGridAccess(FGrid).ColWidths[1] := 60;
  Assert.AreEqual(60, FGrid.Columns[0].Width);
  TRightGridAccess(FGrid).ColWidths[7] := 130;
  Assert.AreEqual(130, FGrid.Columns[6].Width);
  Assert.AreEqual(130, CellOf('IsActive').Width);
  Assert.IsTrue(Abs(CellOf('IsActive').Right - FGrid.ClientWidth) <= 2);
  FGrid.Columns[0].Width := 100;
  FGrid.Columns[6].Width := 100;
  CheckWidths;
end;

procedure TVittixRightFreezeTests.ResizingACutColumnChangesItByTheDistance;
var
  Cut: Integer;
begin
  Freeze(1);
  Cut := CellOf('Amount').Width;
  Assert.IsTrue((Cut > 20) and (Cut < 100), 'cut to ' + Cut.ToString);
  TRightGridAccess(FGrid).ColWidths[3] := Cut - 10;
  Assert.AreEqual(90, FGrid.Columns[2].Width);
end;

procedure TVittixRightFreezeTests.WidthFromCodeIsKept;
begin
  Freeze(1);
  FGrid.Columns[2].Width := 40;  // cut on screen
  FGrid.Columns[4].Width := 70;  // scrolled out
  Assert.AreEqual(40, FGrid.Columns[2].Width);
  Assert.AreEqual(40, CellOf('Amount').Width);
  Assert.AreEqual(70, FGrid.Columns[4].Width);
  Assert.AreEqual(100, FGrid.Columns[5].Width);
end;

procedure TVittixRightFreezeTests.ScrollingDoesNotTouchTheLayout;
var
  Before, After: TStringStream;
begin
  Freeze(1);
  Before := TStringStream.Create('', TEncoding.UTF8);
  After := TStringStream.Create('', TEncoding.UTF8);
  try
    FGrid.Controller.SaveLayoutToStream(Before);
    FGrid.Perform(WM_HSCROLL, SB_RIGHT, 0);
    FGrid.Controller.SaveLayoutToStream(After);
    Assert.AreEqual(Before.DataString, After.DataString);
  finally
    After.Free;
    Before.Free;
  end;
end;

procedure TVittixRightFreezeTests.ColumnsCannotCrossTheBoundary;
begin
  Freeze(2);
  TRightGridAccess(FGrid).MoveColumn(7, 2);
  Assert.AreEqual('IsActive', FGrid.Columns[6].FieldName);
  TRightGridAccess(FGrid).MoveColumn(1, 7);
  Assert.AreEqual('ID', FGrid.Columns[0].FieldName);
  TRightGridAccess(FGrid).MoveColumn(7, 6);
  Assert.AreEqual('IsActive', FGrid.Columns[5].FieldName, 'inside is fine');
  CheckWidths;
end;

procedure TVittixRightFreezeTests.HiddenColumnsShrinkTheRegion;
begin
  Freeze(2);
  FGrid.Columns[6].Visible := False;
  FGrid.RefreshFrozenColumns;
  Assert.AreEqual(1, FGrid.RightFrozenColumns);
  Assert.IsTrue(Shown.EndsWith('Created'), Shown);
end;

procedure TVittixRightFreezeTests.LayoutRoundTrip;
var
  Stream: TMemoryStream;
begin
  FGrid.OnFrozenColumnsChanged := HandleChanged;
  FGrid.FrozenColumns := 1;
  Freeze(2);
  Assert.AreEqual(2, FChanged);
  Assert.IsTrue(FGrid.ColumnInfo.FindByFieldName('Created').PinnedRight);
  FGrid.Perform(WM_HSCROLL, SB_LINERIGHT, 0);
  Stream := TMemoryStream.Create;
  try
    FGrid.Controller.SaveLayoutToStream(Stream);
    FGrid.UnfreezeAll;
    Assert.AreEqual(0, FGrid.RightFrozenColumns);
    Assert.IsFalse(FGrid.ColumnInfo.FindByFieldName('Created').PinnedRight);
    Stream.Position := 0;
    FGrid.Controller.LoadLayoutFromStream(Stream);
  finally
    Stream.Free;
  end;
  Assert.AreEqual(1, FGrid.FrozenColumns);
  Assert.AreEqual(2, FGrid.RightFrozenColumns);
  Assert.IsTrue(Shown.EndsWith('Created IsActive'), Shown);
  CheckWidths;
  FGrid.Controller.ResetLayout;
  Assert.AreEqual(0, FGrid.RightFrozenColumns);
end;

procedure TVittixRightFreezeTests.UnfreezeRestoresNormalScrolling;
begin
  Freeze(2);
  FGrid.Perform(WM_HSCROLL, SB_RIGHT, 0);
  FGrid.UnfreezeAll;
  CheckWidths;
  Assert.IsTrue(Shown.StartsWith('ID Name '), Shown);
  FGrid.SelectedIndex := 6;
  Assert.IsTrue(FGrid.GetLeftCol > 1, 'the VCL scrolls again');
end;

procedure TVittixRightFreezeTests.FreezeFromColumnCountsVisibleColumns;
begin
  FGrid.Columns[5].Visible := False;
  FGrid.FreezeFromColumn(FGrid.Columns[4]);
  Assert.AreEqual(2, FGrid.RightFrozenColumns);
  Assert.AreEqual(4, FGrid.FirstRightFrozenIndex);
  FGrid.FreezeFromColumn(FGrid.Columns[5]);
  Assert.AreEqual(2, FGrid.RightFrozenColumns, 'hidden: ignored');
end;

procedure TVittixRightFreezeTests.FooterAndFilterRowFollow;
var
  Footer: TVittixDBGridFooterPanel;
begin
  FGrid.FilterRowVisible := True;
  FGrid.ColumnBandsVisible := True;
  FGrid.ColumnInfo.FindByFieldName('Created').HeaderBandPath := 'Info';
  FGrid.ColumnInfo.FindByFieldName('IsActive').HeaderBandPath := 'Info';
  Freeze(1);
  FGrid.RefreshColumnBands;
  FGrid.Perform(WM_HSCROLL, SB_RIGHT, 0);
  Assert.IsTrue(FGrid.HeaderBandHeight > 0);
  Assert.AreEqual(CellOf('IsActive').Left,
    FGrid.GetHeaderBandCells[High(FGrid.GetHeaderBandCells)].Bounds.Left,
    'a band does not run on into the frozen columns');
  Footer := TVittixDBGridFooterPanel.Create(nil);
  try
    Footer.Attach(FGrid, FGrid.Controller.AggregationEngine);
    Assert.AreEqual(CellOf('IsActive').Left,
      Footer.GetColumnRect(FGrid.Columns[6]).Left);
    Assert.IsTrue(IsRectEmpty(Footer.GetColumnRect(FGrid.Columns[0])));
  finally
    Footer.Free;
  end;
end;

procedure TVittixRightFreezeTests.FooterSkipsHiddenColumns;
var
  Footer: TVittixDBGridFooterPanel;
begin
  FGrid.Columns[0].Visible := False;
  Footer := TVittixDBGridFooterPanel.Create(nil);
  try
    Footer.Attach(FGrid, FGrid.Controller.AggregationEngine);
    Assert.AreEqual(CellOf('Amount').Left,
      Footer.GetColumnRect(FGrid.Columns[2]).Left);
  finally
    Footer.Free;
  end;
end;

procedure TVittixRightFreezeTests.WithoutColumnLines;
begin
  FGrid.Options := FGrid.Options - [dgColLines];
  Freeze(1);
  FGrid.Perform(WM_HSCROLL, SB_LINERIGHT, 0);
  Assert.AreEqual(FGrid.ClientWidth, CellOf('IsActive').Right);
  Assert.AreEqual(100, CellOf('IsActive').Width);
  CheckWidths;
end;

procedure TVittixRightFreezeTests.RightToLeftFreezesAtTheLeft;
begin
  FGrid.BiDiMode := bdRightToLeft;
  Freeze(1);
  Assert.IsTrue(CellOf('IsActive').Left <= 3, CellOf('IsActive').Left.ToString);
  FGrid.SelectedIndex := 0;
  Press(VK_LEFT);
  Assert.AreEqual(1, FGrid.SelectedIndex);
end;

procedure TVittixRightFreezeTests.MouseOnAVisibleGrid;
var
  R: TRect;
  Bitmap: TBitmap;
  Snap: string;

  procedure Mouse(AMsg: Cardinal; X, Y: Integer; AKeys: WPARAM);
  begin
    FGrid.Perform(AMsg, AKeys, MakeLong(Word(X), Word(Y)));
  end;

begin
  FForm.Position := poDesigned;
  FForm.SetBounds(-3000, 0, 440, 300);
  FForm.Visible := True;
  FGrid.FilterRowVisible := True;
  Freeze(1);
  FGrid.Perform(WM_HSCROLL, SB_LINERIGHT, 0);

  // Drag the border of a scrolling column.
  R := CellOf('Name');
  Mouse(WM_LBUTTONDOWN, R.Right, 5, MK_LBUTTON);
  Mouse(WM_MOUSEMOVE, R.Right - 30, 5, MK_LBUTTON);
  Mouse(WM_LBUTTONUP, R.Right - 30, 5, 0);
  Assert.IsTrue(Abs(FGrid.Columns[1].Width - 70) <= 1, FGrid.Columns[1].Width.ToString);
  Assert.AreEqual(100, FGrid.Columns[0].Width);
  Assert.AreEqual(100, FGrid.Columns[5].Width);
  Assert.IsTrue(Shown.StartsWith('Name '), 'the scroll position stays');

  // Edit a frozen cell: the editor sits on it.
  R := CellOf('IsActive');
  Mouse(WM_LBUTTONDOWN, R.Left + 10, R.Top + 5, MK_LBUTTON);
  Mouse(WM_LBUTTONUP, R.Left + 10, R.Top + 5, 0);
  Assert.AreEqual(6, FGrid.SelectedIndex);
  FGrid.EditorMode := True;
  Assert.IsNotNull(TRightGridAccess(FGrid).InplaceEditor);
  Assert.IsTrue(Abs(TRightGridAccess(FGrid).InplaceEditor.Left - R.Left) <= 3);
  FGrid.EditorMode := False;

  Snap := GetEnvironmentVariable('VITTIX_SNAP');
  if Snap <> '' then
  begin
    Bitmap := TBitmap.Create;
    try
      Bitmap.SetSize(FGrid.Width, FGrid.Height);
      FGrid.PaintTo(Bitmap.Canvas, 0, 0);
      Bitmap.SaveToFile(Snap);
    finally
      Bitmap.Free;
    end;
  end;
end;

procedure TVittixRightFreezeTests.SurvivesReopenAndHandleRecreation;
begin
  Freeze(1);
  FData.Close;
  FData.Open;
  Assert.AreEqual('ID Name Amount IsActive', Shown);
  TRightGridAccess(FGrid).RecreateWnd;
  FGrid.HandleNeeded;
  Assert.AreEqual('ID Name Amount IsActive', Shown);
  FGrid.Perform(WM_HSCROLL, SB_LINERIGHT, 0);
  Assert.IsTrue(Shown.StartsWith('Name '), Shown);
  CheckWidths;
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixRightFreezeTests);

end.
