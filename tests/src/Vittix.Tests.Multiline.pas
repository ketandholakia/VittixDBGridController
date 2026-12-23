unit Vittix.Tests.Multiline;

interface

uses System.Classes, System.SysUtils, System.Types, Data.DB, Datasnap.DBClient,
  FireDAC.Comp.Client, Vcl.Forms, Vcl.Graphics, Vcl.DBGrids, Vcl.Grids,
  DUnitX.TestFramework, Vittix.DBGrid, Vittix.DBGrid.ColumnInfo;

type
  [TestFixture]
  TVittixMultilineTests = class
  private
    FData: TDataSet;
    FForm: TForm;
    FGrid: TVittixDBGrid;
    FDrawCalls, FScrollCalls, FTextCalls: Integer;
    FCustomWrap: Boolean;
    procedure Prepare(FireDAC: Boolean = False);
    procedure SetText(const Value: string; FieldIndex: Integer = 1);
    procedure GetText(Sender: TField; var Text: string; DisplayText: Boolean);
    procedure BadText(Sender: TField; var Text: string; DisplayText: Boolean);
    procedure CustomDraw(Sender: TObject; const Rect: TRect; DataCol: Integer;
      Column: TColumn; State: TGridDrawState);
    procedure Scrolled(Data: TDataSet);
    procedure ColorCell(Sender: TObject; Column: TColumn; Field: TField;
      var BackgroundColor, FontColor: TColor);
    function Surface: Vcl.Graphics.TBitmap;
    function Ink(Bitmap: Vcl.Graphics.TBitmap; const R: TRect): Integer;
    function LeftInk(Bitmap: Vcl.Graphics.TBitmap; const R: TRect): Integer;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure DefaultsRemainSingleLine;
    [TestCase('Zero','0,1')] [TestCase('Negative','-5,1')]
    [TestCase('Three','3,3')] [TestCase('Maximum','32,32')]
    [TestCase('Too large','100,32')]
    procedure RowLineCountIsBounded(Value, Expected: Integer);
    [Test] procedure UniformRowsAndNativeHeightRestoration;
    [Test] procedure TitleAndFilterBandHeightsArePreserved;
    [Test] procedure RepeatedLayoutDoesNotGrowHeight;
    [Test] procedure LargerFontsIncreaseHeight;
    [Test] procedure HiddenColumnFontDoesNotEnlargeRows;
    [Test] procedure RowLineOptionChangesPadding;
    [TestCase('100 percent','96')] [TestCase('125 percent','120')]
    [TestCase('150 percent','144')] [TestCase('200 percent','192')]
    procedure HeightTracksDpi(PPI: Integer);
    [TestCase('CDS','False')] [TestCase('FD','True')]
    procedure MemoContentAndNewlinesAreDisplayed(FireDAC: Boolean);
    [Test] procedure NullAndUnboundTextAreEmpty;
    [Test] procedure DisplayCallbackOverridesMemoContent;
    [Test] procedure NumericDisplayKeepsExactDigits;
    [Test] procedure PaintTextIsBoundedWithoutSplittingSurrogates;
    [TestCase('CRLF','0')] [TestCase('LF','1')] [TestCase('CR','2')]
    procedure ExplicitLineBreaksPaintSecondLine(Kind: Integer);
    [Test] procedure NarrowColumnWrapsWords;
    [Test] procedure WiderColumnNeedsFewerLines;
    [Test] procedure AmpersandsAreLiteral;
    [Test] procedure TabsExpand;
    [TestCase('Left','0')] [TestCase('Right','1')] [TestCase('Center','2')]
    procedure HorizontalAlignmentIsRespected(Alignment: Integer);
    [Test] procedure RightToLeftMirrorsTextAlignment;
    [Test] procedure PaintingClipsToCellAndRestoresCanvas;
    [Test] procedure ExistingDcClipIsRespected;
    [Test] procedure OverflowDoesNotPaintIntoNextRow;
    [Test] procedure DisplayExceptionDoesNotChangeCanvas;
    [Test] procedure CustomDrawRetainsOwnershipAndCanUseHelper;
    [Test] procedure FormattingAndSelectionColorsAreRetained;
    [TestCase('CDS edit','False,False')] [TestCase('FD edit','True,False')]
    [TestCase('CDS insert','False,True')] [TestCase('FD insert','True,True')]
    procedure HeightAndPaintNeverPostEdits(FireDAC, Insert: Boolean);
    [Test] procedure HeightChangesNeverNavigateOrScan;
    [Test] procedure ColumnMetadataAssignmentCopiesWrap;
    [Test] procedure DfmRoundTrip;
    [Test] procedure LayoutRoundTrip;
    [Test] procedure OldLayoutDefaultsAndReset;
    [Test] procedure DefaultJsonDoesNotAddMembers;
    [Test] procedure InactiveAndFreedBindingsAreSafe;
    [Test] procedure GroupedViewKeepsItsOwnRows;
    [Test] procedure FrozenAndScrolledColumnsKeepHeight;
    [TestCase('One with lines','1,True')] [TestCase('One without lines','1,False')]
    [TestCase('Three with lines','3,True')] [TestCase('Three without lines','3,False')]
    procedure ConfiguredLastLineRemainsVisible(Lines: Integer; RowLines: Boolean);
    [Test] procedure NativeMultilineRendering;
    [Test] procedure FilterEditorKeepsFocusDuringRowLayout;
  end;

implementation

uses Winapi.Windows, System.Math, System.IOUtils, Vcl.Controls, Vcl.Imaging.pngimage,
  Vittix.DBGrid.Renderer, Vittix.DBGrid.Controller, Vittix.DBGrid.Layout,
  Vittix.DBGrid.Grouping, Vittix.Tests.TestData;

type TMultilineGridAccess = class(TVittixDBGrid);

procedure TVittixMultilineTests.Setup;
begin
  FData := nil; FForm := nil; FGrid := nil;
  FDrawCalls := 0; FScrollCalls := 0; FTextCalls := 0; FCustomWrap := False;
end;

procedure TVittixMultilineTests.TearDown;
begin FreeAndNil(FForm); FreeAndNil(FData) end;

procedure TVittixMultilineTests.Prepare(FireDAC: Boolean);
var I: Integer;
begin
  if FireDAC then FData := TFDMemTable.Create(nil) else FData := TClientDataSet.Create(nil);
  FData.FieldDefs.Add('ID', ftInteger);
  FData.FieldDefs.Add('Text', ftWideString, 200);
  FData.FieldDefs.Add('Notes', ftWideMemo);
  FData.FieldDefs.Add('Amount', ftLargeint);
  if FireDAC then TFDMemTable(FData).CreateDataSet else TClientDataSet(FData).CreateDataSet;
  for I := 1 to 4 do FData.AppendRecord([I, 'First line' + #13#10 + 'Second line',
    'Memo content' + #13#10 + 'With a second paragraph', Int64(9007199254740992) + I]);
  FGrid := CreateHeadlessGrid(FData, FForm); FGrid.SetBounds(0, 0, 670, 360);
  FGrid.FooterVisible := False; FGrid.AlternatingRowColors := False;
  FGrid.DataRowLines := 3;
  FGrid.ColumnInfo.FindByFieldName('Text').WordWrap := True;
  FGrid.ColumnInfo.FindByFieldName('Notes').WordWrap := True;
  FData.First;
end;

procedure TVittixMultilineTests.SetText(const Value: string; FieldIndex: Integer);
begin FData.Edit; FData.Fields[FieldIndex].AsString := Value; FData.Post end;

procedure TVittixMultilineTests.GetText(Sender: TField; var Text: string; DisplayText: Boolean);
begin Inc(FTextCalls); Text := 'Formatted' + #13#10 + 'Display value' end;
procedure TVittixMultilineTests.BadText(Sender: TField; var Text: string; DisplayText: Boolean);
begin raise EInvalidOp.Create('Application display failure') end;
procedure TVittixMultilineTests.Scrolled(Data: TDataSet);
begin Inc(FScrollCalls) end;
procedure TVittixMultilineTests.ColorCell(Sender: TObject; Column: TColumn; Field: TField;
  var BackgroundColor, FontColor: TColor);
begin BackgroundColor := clYellow; FontColor := clBlue end;
procedure TVittixMultilineTests.CustomDraw(Sender: TObject; const Rect: TRect;
  DataCol: Integer; Column: TColumn; State: TGridDrawState);
begin
  Inc(FDrawCalls);
  if FCustomWrap then FGrid.DefaultDrawWrappedCell(Rect, DataCol, Column, State);
end;

function TVittixMultilineTests.Surface: Vcl.Graphics.TBitmap;
begin
  Result := Vcl.Graphics.TBitmap.Create; Result.PixelFormat := pf24bit; Result.SetSize(240, 160);
  Result.Canvas.Brush.Color := clWhite; Result.Canvas.FillRect(Rect(0, 0, 240, 160));
  Result.Canvas.Font.Name := 'Consolas'; Result.Canvas.Font.Height := -14;
  Result.Canvas.Font.Quality := fqNonAntialiased;
  Result.Canvas.Font.Color := clBlack;
end;

function TVittixMultilineTests.Ink(Bitmap: Vcl.Graphics.TBitmap; const R: TRect): Integer;
var X, Y: Integer;
begin
  Result := 0;
  for Y := Max(0, R.Top) to Min(Bitmap.Height, R.Bottom) - 1 do
    for X := Max(0, R.Left) to Min(Bitmap.Width, R.Right) - 1 do
      if ColorToRGB(Bitmap.Canvas.Pixels[X,Y]) <> ColorToRGB(clWhite) then Inc(Result);
end;

function TVittixMultilineTests.LeftInk(Bitmap: Vcl.Graphics.TBitmap; const R: TRect): Integer;
var X, Y: Integer;
begin
  Result := -1;
  for X := R.Left to R.Right - 1 do
    for Y := R.Top to R.Bottom - 1 do
      if ColorToRGB(Bitmap.Canvas.Pixels[X,Y]) <> ColorToRGB(clWhite) then Exit(X);
end;

procedure TVittixMultilineTests.DefaultsRemainSingleLine;
var G: TVittixDBGrid; Info: TVittixDBGridColumnInfo;
begin
  G := TVittixDBGrid.Create(nil);
  try Assert.AreEqual(1, G.DataRowLines); Info := G.ColumnInfo.Add;
    Assert.IsFalse(Info.WordWrap);
  finally G.Free end;
end;
procedure TVittixMultilineTests.RowLineCountIsBounded(Value, Expected: Integer);
begin Prepare; FGrid.DataRowLines := Value; Assert.AreEqual(Expected, FGrid.DataRowLines) end;
procedure TVittixMultilineTests.UniformRowsAndNativeHeightRestoration;
var H: Integer;
begin
  Prepare; FGrid.DataRowLines := 1; H := TMultilineGridAccess(FGrid).DefaultRowHeight;
  FGrid.DataRowLines := 3;
  Assert.IsTrue(TMultilineGridAccess(FGrid).DefaultRowHeight > H * 2);
  Assert.AreEqual(FGrid.GetCellRect(1, 1).Height, FGrid.GetCellRect(1, 2).Height);
  FGrid.DataRowLines := 1; Assert.AreEqual(H, TMultilineGridAccess(FGrid).DefaultRowHeight);
end;
procedure TVittixMultilineTests.TitleAndFilterBandHeightsArePreserved;
var H, T: Integer;
begin Prepare; FGrid.FilterRowVisible := True;
  H := FGrid.FilterRow.Height; T := TMultilineGridAccess(FGrid).RowHeights[0];
  FGrid.DataRowLines := 5;
  Assert.AreEqual(T, TMultilineGridAccess(FGrid).RowHeights[0]);
  Assert.AreEqual(H, FGrid.FilterRow.Height);
  Assert.IsTrue(FGrid.GetCellRect(1,1).Top >= FGrid.FilterRow.Top + H);
end;
procedure TVittixMultilineTests.RepeatedLayoutDoesNotGrowHeight;
var H, I: Integer;
begin Prepare; H := TMultilineGridAccess(FGrid).DefaultRowHeight;
  for I := 1 to 20 do FGrid.Columns[1].Width := 100 + I;
  Assert.AreEqual(H, TMultilineGridAccess(FGrid).DefaultRowHeight) end;
procedure TVittixMultilineTests.LargerFontsIncreaseHeight;
var H: Integer;
begin Prepare; H := TMultilineGridAccess(FGrid).DefaultRowHeight;
  FGrid.Columns[1].Font.Size := 24;
  Assert.IsTrue(TMultilineGridAccess(FGrid).DefaultRowHeight > H, 'font update');
  H := TMultilineGridAccess(FGrid).DefaultRowHeight; FGrid.Font.Size := 32;
  Assert.IsTrue(TMultilineGridAccess(FGrid).DefaultRowHeight > H) end;
procedure TVittixMultilineTests.HiddenColumnFontDoesNotEnlargeRows;
var H: Integer;
begin Prepare; H := TMultilineGridAccess(FGrid).DefaultRowHeight;
  FGrid.Columns[1].Visible := False; FGrid.Columns[1].Font.Size := 30;
  Assert.AreEqual(H, TMultilineGridAccess(FGrid).DefaultRowHeight) end;
procedure TVittixMultilineTests.RowLineOptionChangesPadding;
var H: Integer;
begin Prepare; H := TMultilineGridAccess(FGrid).DefaultRowHeight;
  FGrid.Options := FGrid.Options - [dgRowLines];
  Assert.AreEqual(H - TMultilineGridAccess(FGrid).ActualGridLineWidth,
    TMultilineGridAccess(FGrid).DefaultRowHeight) end;
procedure TVittixMultilineTests.HeightTracksDpi(PPI: Integer);
var B: Vcl.Graphics.TBitmap;
begin Prepare; FGrid.ScaleForPPI(PPI); B := Surface;
  try B.Canvas.Font.Assign(FGrid.Font);
    Assert.IsTrue(TMultilineGridAccess(FGrid).DefaultRowHeight >= B.Canvas.TextHeight('Wg') * 3 + 3);
    Assert.AreEqual(FGrid.GetCellRect(1,1).Height,FGrid.GetCellRect(1,2).Height);
  finally B.Free end end;
procedure TVittixMultilineTests.MemoContentAndNewlinesAreDisplayed(FireDAC: Boolean);
begin Prepare(FireDAC);
  Assert.AreEqual('Memo content' + #13#10 + 'With a second paragraph',
    TVittixDBGridRenderer.CellDisplayText(FData.Fields[2]));
  SetText('Unicode ' + WideChar($03A9) + #10 + WideChar($4E2D),2);
  Assert.AreEqual('Unicode ' + WideChar($03A9) + #10 + WideChar($4E2D),
    TVittixDBGridRenderer.CellDisplayText(FData.Fields[2])) end;
procedure TVittixMultilineTests.NullAndUnboundTextAreEmpty;
begin Prepare; FData.Edit; FData.Fields[2].Clear; FData.Post;
  Assert.AreEqual('',TVittixDBGridRenderer.CellDisplayText(FData.Fields[2]));
  Assert.AreEqual('',TVittixDBGridRenderer.CellDisplayText(nil)) end;
procedure TVittixMultilineTests.DisplayCallbackOverridesMemoContent;
begin Prepare; FData.Fields[2].OnGetText := GetText;
  Assert.AreEqual('Formatted' + #13#10 + 'Display value',TVittixDBGridRenderer.CellDisplayText(FData.Fields[2]));
  Assert.IsTrue(FTextCalls > 0) end;
procedure TVittixMultilineTests.NumericDisplayKeepsExactDigits;
begin Prepare; Assert.AreEqual('9007199254740993',TVittixDBGridRenderer.CellDisplayText(FData.Fields[3])) end;
procedure TVittixMultilineTests.PaintTextIsBoundedWithoutSplittingSurrogates;
var Text: string;
begin Prepare; SetText(StringOfChar('a',32767) + WideChar($D83D) + WideChar($DE00) + 'suffix',2);
  Text := TVittixDBGridRenderer.CellDisplayText(FData.Fields[2]);
  Assert.AreEqual(32767,Integer(Length(Text))); Assert.AreEqual('a',Copy(Text,Length(Text),1)) end;
procedure TVittixMultilineTests.ExplicitLineBreaksPaintSecondLine(Kind: Integer);
var B: Vcl.Graphics.TBitmap; H: Integer; Sep: string;
begin Prepare; case Kind of 0: Sep:=#13#10; 1: Sep:=#10; else Sep:=#13 end;
  SetText('First'+Sep+'Second'); B := Surface;
  try H:=B.Canvas.TextHeight('Wg');
    TVittixDBGridRenderer.DrawWrappedCell(B.Canvas,Rect(0,0,200,H*3+4),FGrid.Columns[1],False);
    Assert.IsTrue(Ink(B,Rect(3,2,190,H+2))>0);
    Assert.IsTrue(Ink(B,Rect(3,H+2,190,H*2+2))>0);
  finally B.Free end end;
procedure TVittixMultilineTests.NarrowColumnWrapsWords;
var B: Vcl.Graphics.TBitmap; H: Integer;
begin Prepare; SetText('Alpha beta gamma delta'); B:=Surface;
  try H:=B.Canvas.TextHeight('Wg');
    TVittixDBGridRenderer.DrawWrappedCell(B.Canvas,Rect(0,0,65,120),FGrid.Columns[1],False);
    Assert.IsTrue(Ink(B,Rect(0,H+2,65,H*2+2))>0);
  finally B.Free end end;
procedure TVittixMultilineTests.WiderColumnNeedsFewerLines;
var B: Vcl.Graphics.TBitmap; H: Integer;
begin Prepare; SetText('Alpha beta gamma delta'); B:=Surface;
  try H:=B.Canvas.TextHeight('Wg');
    TVittixDBGridRenderer.DrawWrappedCell(B.Canvas,Rect(0,0,235,120),FGrid.Columns[1],False);
    Assert.AreEqual(0,Ink(B,Rect(0,H+2,235,H*3+2)));
  finally B.Free end end;
procedure TVittixMultilineTests.AmpersandsAreLiteral;
var A,B: Vcl.Graphics.TBitmap;
begin Prepare; SetText('A&B'); A:=Surface; B:=Surface;
  try TVittixDBGridRenderer.DrawWrappedCell(A.Canvas,Rect(0,0,200,60),FGrid.Columns[1],False);
    SetText('AB'); TVittixDBGridRenderer.DrawWrappedCell(B.Canvas,Rect(0,0,200,60),FGrid.Columns[1],False);
    Assert.IsTrue(Ink(A,Rect(0,0,200,60))>Ink(B,Rect(0,0,200,60)));
  finally B.Free; A.Free end end;
procedure TVittixMultilineTests.TabsExpand;
var A,B: Vcl.Graphics.TBitmap; X,Y,ARight,BRight: Integer;
begin Prepare; SetText('A'+#9+'B'); A:=Surface; B:=Surface;
  try TVittixDBGridRenderer.DrawWrappedCell(A.Canvas,Rect(0,0,235,60),FGrid.Columns[1],False);
    SetText('A B'); TVittixDBGridRenderer.DrawWrappedCell(B.Canvas,Rect(0,0,235,60),FGrid.Columns[1],False);
    ARight:=0; BRight:=0;
    for X:=0 to 234 do for Y:=0 to 30 do begin
      if ColorToRGB(A.Canvas.Pixels[X,Y])<>ColorToRGB(clWhite) then ARight:=Max(ARight,X);
      if ColorToRGB(B.Canvas.Pixels[X,Y])<>ColorToRGB(clWhite) then BRight:=Max(BRight,X) end;
    Assert.IsTrue(ARight>BRight);
  finally B.Free; A.Free end end;
procedure TVittixMultilineTests.HorizontalAlignmentIsRespected(Alignment: Integer);
var B: Vcl.Graphics.TBitmap; X: Integer;
begin Prepare; SetText('X'); FGrid.Columns[1].Alignment:=TAlignment(Alignment); B:=Surface;
  try TVittixDBGridRenderer.DrawWrappedCell(B.Canvas,Rect(0,0,200,60),FGrid.Columns[1],False);
    X:=LeftInk(B,Rect(0,0,200,30)); Assert.IsTrue(X>=0);
    case TAlignment(Alignment) of taLeftJustify: Assert.IsTrue(X<10);
      taRightJustify: Assert.IsTrue(X>180); taCenter: Assert.IsTrue((X>85) and (X<110)) end;
  finally B.Free end end;
procedure TVittixMultilineTests.RightToLeftMirrorsTextAlignment;
var B: Vcl.Graphics.TBitmap;
begin Prepare; SetText('X'); FGrid.Columns[1].BiDiMode:=bdRightToLeft;
  FGrid.Columns[1].Alignment:=taLeftJustify; B:=Surface;
  try TVittixDBGridRenderer.DrawWrappedCell(B.Canvas,Rect(0,0,200,60),FGrid.Columns[1],True);
    Assert.IsTrue(LeftInk(B,Rect(0,0,200,30))>180);
  finally B.Free end end;
procedure TVittixMultilineTests.PaintingClipsToCellAndRestoresCanvas;
var B: Vcl.Graphics.TBitmap; Mode: Integer;
begin Prepare; B:=Surface;
  try B.Canvas.Brush.Style:=bsClear; Mode:=GetBkMode(B.Canvas.Handle);
    TVittixDBGridRenderer.DrawWrappedCell(B.Canvas,Rect(20,20,110,65),FGrid.Columns[1],False);
    Assert.AreEqual(0,Ink(B,Rect(0,0,240,20))); Assert.AreEqual(0,Ink(B,Rect(110,0,240,160)));
    Assert.AreEqual(0,Ink(B,Rect(0,65,240,160)));
    Assert.IsTrue(B.Canvas.Brush.Style=bsClear); Assert.AreEqual(Mode,GetBkMode(B.Canvas.Handle));
  finally B.Free end end;
procedure TVittixMultilineTests.ExistingDcClipIsRespected;
var B: Vcl.Graphics.TBitmap; Saved: Integer;
begin Prepare; B:=Surface;
  try Saved:=SaveDC(B.Canvas.Handle);
    try IntersectClipRect(B.Canvas.Handle,20,0,60,100);
      TVittixDBGridRenderer.DrawWrappedCell(B.Canvas,Rect(0,0,200,100),FGrid.Columns[1],False);
    finally RestoreDC(B.Canvas.Handle,Saved) end;
    Assert.AreEqual(0,Ink(B,Rect(60,0,240,160))); Assert.AreEqual(0,Ink(B,Rect(0,0,20,160)));
  finally B.Free end end;
procedure TVittixMultilineTests.OverflowDoesNotPaintIntoNextRow;
var B: Vcl.Graphics.TBitmap; H: Integer;
begin Prepare; SetText('First'+#13#10+'Second'+#13#10+'Third'+#13#10+'Fourth'); B:=Surface;
  try H:=B.Canvas.TextHeight('Wg')*2+4;
    TVittixDBGridRenderer.DrawWrappedCell(B.Canvas,Rect(0,0,200,H),FGrid.Columns[1],False);
    Assert.AreEqual(0,Ink(B,Rect(0,H,240,160)));
  finally B.Free end end;
procedure TVittixMultilineTests.DisplayExceptionDoesNotChangeCanvas;
var B: Vcl.Graphics.TBitmap; Mode: Integer;
begin Prepare; FData.Fields[1].OnGetText:=BadText; B:=Surface;
  try Mode:=GetBkMode(B.Canvas.Handle);
    Assert.WillRaise(procedure begin TVittixDBGridRenderer.DrawWrappedCell(B.Canvas,
      Rect(0,0,200,60),FGrid.Columns[1],False) end,EInvalidOp);
    Assert.AreEqual(Mode,GetBkMode(B.Canvas.Handle)); Assert.AreEqual(0,Ink(B,Rect(0,0,240,160)));
  finally FData.Fields[1].OnGetText:=nil; B.Free end end;
procedure TVittixMultilineTests.CustomDrawRetainsOwnershipAndCanUseHelper;
begin Prepare; FGrid.OnDrawColumnCell:=CustomDraw;
  TMultilineGridAccess(FGrid).DrawColumnCell(Rect(20,20,200,80),1,FGrid.Columns[1],[]);
  Assert.AreEqual(1,FDrawCalls); FCustomWrap:=True;
  TMultilineGridAccess(FGrid).DrawColumnCell(Rect(20,20,200,80),1,FGrid.Columns[1],[]);
  Assert.AreEqual(2,FDrawCalls) end;
procedure TVittixMultilineTests.FormattingAndSelectionColorsAreRetained;
begin Prepare; FGrid.OnFormatCell:=ColorCell;
  FGrid.Canvas.Brush.Color:=clWhite; FGrid.Canvas.Font.Color:=clBlack;
  TMultilineGridAccess(FGrid).DrawColumnCell(Rect(20,20,200,80),1,FGrid.Columns[1],[]);
  Assert.AreEqual(clYellow,FGrid.Canvas.Brush.Color); Assert.AreEqual(clBlue,FGrid.Canvas.Font.Color);
  FGrid.Canvas.Brush.Color:=clHighlight; FGrid.Canvas.Font.Color:=clHighlightText;
  TMultilineGridAccess(FGrid).DrawColumnCell(Rect(20,20,200,80),1,FGrid.Columns[1],[gdSelected]);
  Assert.AreEqual(clHighlight,FGrid.Canvas.Brush.Color); Assert.AreEqual(clHighlightText,FGrid.Canvas.Font.Color) end;
procedure TVittixMultilineTests.HeightAndPaintNeverPostEdits(FireDAC, Insert: Boolean);
var Expected: TDataSetState; B: Vcl.Graphics.TBitmap;
begin Prepare(FireDAC); if Insert then begin FData.Append; Expected:=dsInsert end
  else begin FData.Edit; Expected:=dsEdit end;
  FData.Fields[1].AsString:='Unposted'+#13#10+'Value'; FGrid.DataRowLines:=4; B:=Surface;
  try TVittixDBGridRenderer.DrawWrappedCell(B.Canvas,Rect(0,0,200,100),FGrid.Columns[1],False);
    Assert.IsTrue(FData.State=Expected); Assert.AreEqual('Unposted'+#13#10+'Value',FData.Fields[1].AsString);
  finally B.Free; FData.Cancel end end;
procedure TVittixMultilineTests.HeightChangesNeverNavigateOrScan;
var B: TBookmark; I: Integer;
begin Prepare; FData.Locate('ID',3,[]); B:=Copy(FData.Bookmark); FData.AfterScroll:=Scrolled;
  FData.Fields[1].OnGetText:=GetText;
  for I:=2 to 10 do FGrid.DataRowLines:=I;
  Assert.AreEqual(0,FScrollCalls); Assert.AreEqual(0,FTextCalls);
  Assert.AreEqual(0,FData.CompareBookmarks(B,FData.Bookmark)); Assert.IsFalse(FData.ControlsDisabled) end;
procedure TVittixMultilineTests.ColumnMetadataAssignmentCopiesWrap;
var C: TVittixDBGridColumns;
begin Prepare; C:=TVittixDBGridColumns.Create(nil);
  try C.Assign(FGrid.ColumnInfo); Assert.IsTrue(C.FindByFieldName('Text').WordWrap);
    Assert.IsFalse(C.FindByFieldName('ID').WordWrap);
  finally C.Free end end;
procedure TVittixMultilineTests.DfmRoundTrip;
var S: TMemoryStream; G: TVittixDBGrid;
begin Prepare; S:=TMemoryStream.Create; G:=TVittixDBGrid.Create(nil);
  try S.WriteComponent(FGrid); S.Position:=0; S.ReadComponent(G);
    Assert.AreEqual(3,G.DataRowLines); Assert.IsTrue(G.ColumnInfo.FindByFieldName('Notes').WordWrap);
  finally G.Free; S.Free end end;
procedure TVittixMultilineTests.LayoutRoundTrip;
var S: TMemoryStream;
begin Prepare; S:=TMemoryStream.Create;
  try FGrid.Controller.SaveLayoutToStream(S); FGrid.DataRowLines:=1;
    FGrid.ColumnInfo.FindByFieldName('Text').WordWrap:=False; S.Position:=0;
    FGrid.Controller.LoadLayoutFromStream(S);
    Assert.AreEqual(3,FGrid.DataRowLines); Assert.IsTrue(FGrid.ColumnInfo.FindByFieldName('Text').WordWrap);
  finally S.Free end end;
procedure TVittixMultilineTests.OldLayoutDefaultsAndReset;
var S: TStringStream;
begin Prepare; S:=TStringStream.Create('{"version":2,"columns":[{"fieldName":"Text","displayIndex":1,"width":100}]}',TEncoding.UTF8);
  try FGrid.Controller.LoadLayoutFromStream(S) finally S.Free end;
  Assert.AreEqual(1,FGrid.DataRowLines); Assert.IsFalse(FGrid.ColumnInfo.FindByFieldName('Text').WordWrap);
  FGrid.DataRowLines:=4; FGrid.ColumnInfo.FindByFieldName('Notes').WordWrap:=True;
  FGrid.Controller.ResetLayout; Assert.AreEqual(1,FGrid.DataRowLines);
  Assert.IsFalse(FGrid.ColumnInfo.FindByFieldName('Notes').WordWrap) end;
procedure TVittixMultilineTests.DefaultJsonDoesNotAddMembers;
var S: TStringStream;
begin Prepare; FGrid.DataRowLines:=1; FGrid.ColumnInfo.FindByFieldName('Text').WordWrap:=False;
  FGrid.ColumnInfo.FindByFieldName('Notes').WordWrap:=False; S:=TStringStream.Create('',TEncoding.UTF8);
  try FGrid.Controller.SaveLayoutToStream(S); Assert.IsFalse(Pos('dataRowLines',S.DataString)>0);
    Assert.IsFalse(Pos('wordWrap',S.DataString)>0);
  finally S.Free end end;
procedure TVittixMultilineTests.InactiveAndFreedBindingsAreSafe;
begin Prepare; FData.Close; FGrid.DataRowLines:=4; FreeAndNil(FData);
  FGrid.DataRowLines:=2; Assert.AreEqual(2,FGrid.DataRowLines) end;
procedure TVittixMultilineTests.GroupedViewKeepsItsOwnRows;
var H: Integer;
begin Prepare; FGrid.Grouping.Fields.Add('ID'); FGrid.Grouping.Enabled:=True;
  Assert.IsNotNull(FGrid.GroupingView); H:=FGrid.GroupingView.DefaultRowHeight;
  FGrid.DataRowLines:=5; Assert.AreEqual(H,FGrid.GroupingView.DefaultRowHeight);
  FGrid.Grouping.Enabled:=False; Assert.AreEqual(5,FGrid.DataRowLines) end;
procedure TVittixMultilineTests.FrozenAndScrolledColumnsKeepHeight;
var H: Integer;
begin Prepare; H:=TMultilineGridAccess(FGrid).DefaultRowHeight;
  FGrid.Width:=230; FGrid.FrozenColumns:=1; FGrid.SelectedIndex:=3;
  Assert.IsTrue(FGrid.GetLeftCol>1); Assert.AreEqual(H,TMultilineGridAccess(FGrid).DefaultRowHeight);
  Assert.IsTrue(FGrid.GetCellRect(1,1).Height>=H) end;
procedure TVittixMultilineTests.NativeMultilineRendering;
var B: Vcl.Graphics.TBitmap; P: TPngImage; Dir: string; DC: HDC; Bookmark: TBookmark;
begin Prepare; FGrid.Columns[0].Width:=40; FGrid.Columns[1].Width:=180;
  FGrid.Columns[2].Width:=220; FGrid.Columns[3].Width:=160;
  FGrid.SelectionCheckboxes:=True; FGrid.FilterRowVisible:=True;
  FGrid.FooterVisible:=True; FGrid.ColumnInfo.FindByFieldName('ID').AggregationType:=vatCount;
  FGrid.Controller.Refresh; FForm.ClientWidth:=FGrid.Width; FForm.ClientHeight:=FGrid.Height;
  FForm.Show;
  try Application.ProcessMessages;
    RedrawWindow(FForm.Handle,nil,0,RDW_INVALIDATE or RDW_ALLCHILDREN or RDW_UPDATENOW);
    Assert.IsTrue(FGrid.FilterRow.EditorForField('Notes').Showing, 'filter editor remains visible after showing');
    Bookmark:=Copy(FData.Bookmark);
    B:=Vcl.Graphics.TBitmap.Create; P:=TPngImage.Create;
    try B.SetSize(FForm.ClientWidth,FForm.ClientHeight); DC:=GetDC(FForm.Handle);
      try BitBlt(B.Canvas.Handle,0,0,B.Width,B.Height,DC,0,0,SRCCOPY)
      finally ReleaseDC(FForm.Handle,DC) end;
      Assert.AreEqual(0,FData.CompareBookmarks(Bookmark,FData.Bookmark));
      Assert.IsTrue(FGrid.GetCellRect(1,1).Height>40);
      Dir:=GetEnvironmentVariable('VITTIX_MULTILINE_ARTIFACT');
      if Dir<>'' then begin ForceDirectories(Dir); P.Assign(B); P.SaveToFile(TPath.Combine(Dir,'multiline-cells.png')) end;
    finally P.Free; B.Free end;
  finally FForm.Hide end end;

procedure TVittixMultilineTests.FilterEditorKeepsFocusDuringRowLayout;
var Edit: TWinControl;
begin Prepare; FGrid.FilterRowVisible:=True; FForm.Show;
  try Edit:=FGrid.FilterRow.EditorForField('Text'); Edit.SetFocus;
    FGrid.Columns[1].Width:=150; FGrid.DataRowLines:=5; FGrid.RefreshFilterRow;
    Assert.AreSame(Edit,FForm.ActiveControl);
    Assert.IsTrue(Edit.Showing);
  finally FForm.Hide end;
end;

procedure TVittixMultilineTests.ConfiguredLastLineRemainsVisible(Lines: Integer; RowLines: Boolean);
var B: Vcl.Graphics.TBitmap; H,I: Integer; Text: string;
begin Prepare; B:=Surface;
  try FGrid.Font.Assign(B.Canvas.Font);
    if RowLines then FGrid.Options:=FGrid.Options+[dgRowLines]
    else FGrid.Options:=FGrid.Options-[dgRowLines];
    FGrid.DataRowLines:=Lines; Text:='X';
    for I:=2 to Lines do Text:=Text+#13#10+'X';
    SetText(Text); H:=B.Canvas.TextHeight('Wg');
    TVittixDBGridRenderer.DrawWrappedCell(B.Canvas,
      Rect(0,0,200,TMultilineGridAccess(FGrid).DefaultRowHeight),FGrid.Columns[1],False);
    Assert.IsTrue(Ink(B,Rect(0,2+(Lines-1)*H,200,2+Lines*H))>0,'configured last line');
  finally B.Free end;
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixMultilineTests);
end.
