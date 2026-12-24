unit Vittix.Tests.ColumnSettings;

interface

uses
  System.Classes,
  System.SysUtils,
  System.Types,
  Datasnap.DBClient,
  Data.DB,
  Vcl.Controls,
  Vcl.Graphics,
  Vcl.Forms,
  Vcl.DBGrids,
  DUnitX.TestFramework,
  Vittix.DBGrid,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.ColumnStyle,
  Vittix.DBGrid.ColumnSettings;

type
  TSettingsGridAccess = class(TVittixDBGrid);
  TSettingsColumnAccess = class(TColumn);

  // Bound columns ID, Name, Amount, Score, Notes, Created, IsActive.
  [TestFixture]
  TVittixColumnSettingsTests = class
  private
    FData: TClientDataSet;
    FForm: TForm;
    FGrid: TVittixDBGrid;
    FModel: TVittixColumnSettingsModel;
    function Column(const AField: string): TColumn;
    function Item(const AField: string): TVittixColumnSetting;
    function Order: string;
    function LayoutText: string;
    procedure LoadText(const AText: string);
    procedure NewModel;
    procedure Restyle(const AField: string; ASize: Integer; AColor: TColor);
    procedure DynamicColumns;
    function PixelOf(ACol, ARow: Integer): TColor;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure StyleReachesTheColumn;
    [Test] procedure ClearingRestoresInheritedValues;
    [Test] procedure ClearingRestoresDesignedValues;
    [Test] procedure ClearingKeepsUnrelatedValues;
    [Test] procedure FontSizeDoesNotDependOnScaling;
    [Test] procedure UntouchedLayoutsHaveNoStyle;
    [Test] procedure LayoutRoundTrip;
    [Test] procedure LayoutWithoutStyleRestoresTheDesign;
    [Test] procedure DamagedStyleIsIgnored;
    [Test] procedure ResetLayoutDropsOverrides;
    [Test] procedure DatasetColumnsKeepOverridesAfterReopen;
    [Test] procedure DatasetColumnsRestoreTheirFields;
    [Test] procedure DatasetColumnsKeepStyleWhenMoved;
    [Test] procedure RowsGrowForALargerFont;
    [Test] procedure ColorsArePainted;
    [Test] procedure NothingChangesBeforeApply;
    [Test] procedure ApplyWritesEverything;
    [Test] procedure ApplyWithoutChangesLeavesTheLayoutAlone;
    [Test] procedure EmptyCaptionMeansDefault;
    [Test] procedure FreezingMovesToTheEdge;
    [Test] procedure MovesCannotMixRegions;
    [Test] procedure HidingUnfreezes;
    [Test] procedure UnboundColumnsKeepTheirPlace;
    [Test] procedure InvalidSettingsAreRefused;
    [Test] procedure CopyAppearanceLeavesAlignment;
    [Test] procedure SampleUsesTheChosenFormat;
    [Test] procedure DialogControlsReachTheModel;
    [Test] procedure FooterPrefixAndSuffix;
    [Test] procedure SampleTotalLooksLikeTheFooter;
    [Test] procedure FooterMessagesHaveNoPrefix;
  end;

implementation

uses
  System.StrUtils,
  Vcl.StdCtrls,
  Vcl.ExtCtrls,
  Vcl.ComCtrls,
  Vittix.DBGrid.Strings,
  Vittix.DBGrid.Export.Engine,
  Vittix.DBGrid.ColumnSettings.Dialog,
  Vittix.Tests.TestData;

procedure TVittixColumnSettingsTests.Setup;
begin
  FData := CreateSampleDataSet;
  FData.First;
  FGrid := CreateHeadlessGrid(FData, FForm);
  FForm.ClientWidth := 900;
  FForm.ClientHeight := 300;
  FGrid.SetBounds(0, 0, 900, 280);
  FGrid.TabStop := False;
  FGrid.HandleNeeded;
end;

procedure TVittixColumnSettingsTests.TearDown;
begin
  FreeAndNil(FModel);
  FreeAndNil(FForm);
  FreeAndNil(FData);
end;

function TVittixColumnSettingsTests.Column(const AField: string): TColumn;
begin
  Result := FGrid.Controller.FindColumnByFieldName(AField);
end;

function TVittixColumnSettingsTests.Item(const AField: string): TVittixColumnSetting;
begin
  Result := FModel[FModel.IndexOf(AField)];
end;

procedure TVittixColumnSettingsTests.NewModel;
begin
  FreeAndNil(FModel);
  FModel := TVittixColumnSettingsModel.Create(FGrid);
end;

function TVittixColumnSettingsTests.Order: string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to FGrid.Columns.Count - 1 do
    if FGrid.Columns[I].Visible then
      Result := Result + IfThen(FGrid.Columns[I].FieldName = '', '-',
        FGrid.Columns[I].FieldName) + ' ';
  Result := Trim(Result);
end;

function TVittixColumnSettingsTests.LayoutText: string;
var
  Stream: TStringStream;
begin
  Stream := TStringStream.Create('', TEncoding.UTF8);
  try
    FGrid.Controller.SaveLayoutToStream(Stream);
    Result := Stream.DataString;
  finally
    Stream.Free;
  end;
end;

procedure TVittixColumnSettingsTests.LoadText(const AText: string);
var
  Stream: TStringStream;
begin
  Stream := TStringStream.Create(AText, TEncoding.UTF8);
  try
    FGrid.Controller.LoadLayoutFromStream(Stream);
  finally
    Stream.Free;
  end;
end;

// Bold text of the given size on the given background, centered.
procedure TVittixColumnSettingsTests.Restyle(const AField: string;
  ASize: Integer; AColor: TColor);
var
  Style: TVittixColumnStyle;
begin
  Style := TVittixColumnStyle.Empty;
  Style.Assigned := [vcsFont, vcsColor, vcsAlignment];
  Style.Font := TVittixFontSpec.FromFont(FGrid.Font, FGrid.CurrentPPI);
  Style.Font.Size := ASize;
  Style.Font.Style := [fsBold];
  Style.Color := AColor;
  Style.Alignment := taCenter;
  FGrid.ColumnInfo.FindByFieldName(AField).Style := Style;
  FGrid.ApplyColumnOverrides;
end;

procedure TVittixColumnSettingsTests.DynamicColumns;
begin
  FGrid.Columns.State := csDefault;
  Assert.IsFalse(TSettingsColumnAccess(Column('Name')).IsStored, 'columns come from the dataset');
end;

procedure TVittixColumnSettingsTests.StyleReachesTheColumn;
begin
  Restyle('Name', 14, clYellow);
  Assert.IsTrue(Column('Name').Font.Style = [fsBold]);
  Assert.AreEqual(14, TVittixFontSpec.FromFont(Column('Name').Font, FGrid.CurrentPPI).Size);
  Assert.AreEqual(Integer(clYellow), Integer(Column('Name').Color));
  Assert.IsTrue(Column('Name').Alignment = taCenter);
  Assert.IsTrue(Column('Score').AssignedValues * [cvFont, cvColor] = [], 'others untouched');
end;

procedure TVittixColumnSettingsTests.ClearingRestoresInheritedValues;
begin
  Restyle('Name', 14, clYellow);
  FGrid.ClearColumnOverrides;
  Assert.IsTrue(Column('Name').AssignedValues * [cvFont, cvColor, cvAlignment] = [],
    'the column follows the grid again');
  FGrid.Font.Size := FGrid.Font.Size + 3;
  Assert.AreEqual(FGrid.Font.Height, Column('Name').Font.Height);
end;

procedure TVittixColumnSettingsTests.ClearingRestoresDesignedValues;
begin
  Column('Name').Color := clRed;
  Column('Name').Font.Style := [fsItalic];
  Restyle('Name', 14, clYellow);
  Restyle('Name', 16, clGreen);
  FGrid.ClearColumnOverrides;
  Assert.AreEqual(Integer(clRed), Integer(Column('Name').Color));
  Assert.IsTrue(Column('Name').Font.Style = [fsItalic]);
end;

procedure TVittixColumnSettingsTests.ClearingKeepsUnrelatedValues;
begin
  Column('Name').PickList.Text := 'One';
  Column('Name').ReadOnly := True;
  Column('Name').Title.Color := clAqua;
  Column('Name').Visible := False;
  Restyle('Name', 14, clYellow);
  FGrid.ClearColumnOverrides;
  Assert.IsFalse(Column('Name').Visible);
  Column('Name').Visible := True;
  Assert.AreEqual(100, Column('Name').Width);
  Assert.AreEqual('One', Trim(Column('Name').PickList.Text));
  Assert.IsTrue(Column('Name').ReadOnly);
  Assert.AreEqual('Name', Column('Name').Title.Caption);
  Assert.AreEqual(Integer(clAqua), Integer(Column('Name').Title.Color));
end;

procedure TVittixColumnSettingsTests.FontSizeDoesNotDependOnScaling;
var
  Spec: TVittixFontSpec;
  Font: TFont;
  Size: Integer;
begin
  Font := TFont.Create;
  try
    for Size := 6 to 40 do
    begin
      Spec := TVittixFontSpec.FromFont(Font, 96);
      Spec.Size := Size;
      Spec.AssignTo(Font, 144);
      Assert.AreEqual(Size, TVittixFontSpec.FromFont(Font, 144).Size);
      Spec.AssignTo(Font, 96);
      Assert.AreEqual(Size, TVittixFontSpec.FromFont(Font, 96).Size);
    end;
  finally
    Font.Free;
  end;
end;

procedure TVittixColumnSettingsTests.UntouchedLayoutsHaveNoStyle;
begin
  Column('Name').Color := clRed; // designed, so not the user's
  Assert.IsFalse(LayoutText.Contains('"style"'));
end;

procedure TVittixColumnSettingsTests.LayoutRoundTrip;
var
  Saved: string;
  Style: TVittixColumnStyle;
begin
  Style := TVittixColumnStyle.Empty;
  Style.Assigned := [vcsTitleFont, vcsTitleColor, vcsTitleAlignment];
  Style.TitleFont.Name := 'Courier New';
  Style.TitleFont.Size := 12;
  Style.TitleFont.Style := [fsItalic, fsUnderline, fsStrikeOut];
  Style.TitleFont.Color := clNavy;
  Style.TitleColor := clBtnShadow; // system colors are negative numbers
  Style.TitleAlignment := taRightJustify;
  FGrid.ColumnInfo.FindByFieldName('Score').Style := Style;
  Restyle('Name', 14, clYellow);
  Saved := LayoutText;
  FGrid.ClearColumnOverrides;
  LoadText(Saved);
  Assert.IsTrue(FGrid.ColumnInfo.FindByFieldName('Score').Style = Style);
  Assert.AreEqual(Integer(clBtnShadow), Integer(Column('Score').Title.Color));
  Assert.IsTrue(Column('Score').Title.Font.Style = [fsItalic, fsUnderline, fsStrikeOut]);
  Assert.IsTrue(Column('Name').Font.Style = [fsBold]);
  Assert.AreEqual(Saved, LayoutText);
end;

procedure TVittixColumnSettingsTests.LayoutWithoutStyleRestoresTheDesign;
var
  Designed: string;
begin
  Designed := LayoutText;
  FGrid.ColumnInfo.FindByFieldName('Name').TitleCaption := 'Customer';
  FGrid.ColumnInfo.FindByFieldName('Amount').DisplayFormat := '0.000';
  Restyle('Name', 14, clYellow);
  Assert.AreEqual('Customer', Column('Name').Title.Caption);
  Assert.AreEqual('0.000', TNumericField(FData.FieldByName('Amount')).DisplayFormat);
  LoadText(Designed);
  Assert.AreEqual('Name', Column('Name').Title.Caption);
  Assert.AreEqual('', TNumericField(FData.FieldByName('Amount')).DisplayFormat);
  Assert.IsFalse(cvFont in Column('Name').AssignedValues);
end;

procedure TVittixColumnSettingsTests.DamagedStyleIsIgnored;
begin
  LoadText('{"version":2,"columns":[' +
    '{"fieldName":"ID","displayIndex":0,"width":100,"style":"red"},' +
    '{"fieldName":"Name","displayIndex":1,"width":100,"style":{"font":{"name":"Arial",' +
    '"size":-4},"color":"x","alignment":"middle","titleFont":7,"titleColor":255}}]}');
  Assert.IsTrue(FGrid.ColumnInfo.FindByFieldName('ID').Style.Assigned = []);
  Assert.IsTrue(FGrid.ColumnInfo.FindByFieldName('Name').Style.Assigned = [vcsTitleColor]);
end;

procedure TVittixColumnSettingsTests.ResetLayoutDropsOverrides;
begin
  FGrid.ColumnInfo.FindByFieldName('Name').TitleCaption := 'Customer';
  Restyle('Name', 14, clYellow);
  FGrid.Controller.ResetLayout;
  Assert.AreEqual('Name', Column('Name').Title.Caption);
  Assert.IsFalse(cvFont in Column('Name').AssignedValues);
  Assert.IsFalse(LayoutText.Contains('"style"'));
end;

procedure TVittixColumnSettingsTests.DatasetColumnsKeepOverridesAfterReopen;
begin
  DynamicColumns;
  FGrid.ColumnInfo.FindByFieldName('Name').TitleCaption := 'Customer';
  Restyle('Name', 14, clYellow);
  FData.Close;
  FData.Open;
  Assert.IsFalse(TSettingsColumnAccess(Column('Name')).IsStored);
  Assert.AreEqual('Customer', Column('Name').Title.Caption);
  Assert.AreEqual(Integer(clYellow), Integer(Column('Name').Color));
  Assert.IsTrue(Column('Name').Font.Style = [fsBold]);
  Assert.IsTrue(Column('Name').Alignment = taCenter);
end;

procedure TVittixColumnSettingsTests.DatasetColumnsRestoreTheirFields;
begin
  DynamicColumns;
  FGrid.ColumnInfo.FindByFieldName('Amount').TitleCaption := 'Total';
  Restyle('Amount', 14, clYellow);
  Assert.IsTrue(Column('Amount').Alignment = taCenter);
  FGrid.ClearColumnOverrides;
  Assert.IsFalse(TSettingsColumnAccess(Column('Amount')).IsStored);
  Assert.AreEqual('Amount', Column('Amount').Title.Caption);
  Assert.IsTrue(Column('Amount').Alignment = taRightJustify);
  Assert.IsTrue(Column('Amount').AssignedValues * [cvFont, cvColor] = []);
end;

procedure TVittixColumnSettingsTests.DatasetColumnsKeepStyleWhenMoved;
begin
  DynamicColumns;
  Restyle('Name', 14, clYellow);
  NewModel;
  Assert.IsTrue(FModel.MoveItem(FModel.IndexOf('Name'), 4));
  FModel.Apply;
  Assert.AreEqual(4, Column('Name').Index);
  Assert.AreEqual(Integer(clYellow), Integer(Column('Name').Color));
  Assert.IsTrue(Column('ID').AssignedValues * [cvColor] = []);
end;

procedure TVittixColumnSettingsTests.RowsGrowForALargerFont;
var
  Normal, Title: Integer;
begin
  Normal := TSettingsGridAccess(FGrid).DefaultRowHeight;
  Title := TSettingsGridAccess(FGrid).RowHeights[0];
  Restyle('Name', 24, clYellow);
  Assert.IsTrue(TSettingsGridAccess(FGrid).RowHeights[1] > Normal);
  Assert.AreEqual(Title, TSettingsGridAccess(FGrid).RowHeights[0]);
  FGrid.ClearColumnOverrides;
  Assert.AreEqual(Normal, TSettingsGridAccess(FGrid).RowHeights[1]);
end;

function TVittixColumnSettingsTests.PixelOf(ACol, ARow: Integer): TColor;
var
  Bitmap: TBitmap;
  Cell: TRect;
begin
  Bitmap := TBitmap.Create;
  try
    Bitmap.SetSize(FGrid.Width, FGrid.Height);
    FGrid.PaintTo(Bitmap.Canvas, 0, 0);
    Cell := FGrid.GetCellRect(ACol + FGrid.GetIndicatorOffset, ARow);
    // Inside the border, clear of the text and the header glyphs.
    Result := Bitmap.Canvas.Pixels[Cell.Left + 6, Cell.Bottom - 2];
  finally
    Bitmap.Free;
  end;
end;

procedure TVittixColumnSettingsTests.ColorsArePainted;
var
  Style: TVittixColumnStyle;
begin
  FGrid.AlternatingRowColors := True;
  FGrid.AlternateRowColor := clSilver;
  FData.RecNo := 5; // selected row, not looked at
  Style := TVittixColumnStyle.Empty;
  Style.Assigned := [vcsColor, vcsTitleColor];
  Style.Color := clYellow;
  Style.TitleColor := clLime;
  FGrid.ColumnInfo.FindByFieldName('Name').Style := Style;
  FGrid.ApplyColumnOverrides;
  Assert.AreEqual(Integer(clLime), Integer(PixelOf(1, 0)), 'title');
  Assert.AreEqual(Integer(clYellow), Integer(PixelOf(1, 1)), 'striped row');
  Assert.AreEqual(Integer(clYellow), Integer(PixelOf(1, 2)), 'plain row');
  Assert.AreEqual(ColorToRGB(clSilver), Integer(PixelOf(3, 1)), 'other columns keep stripes');
  FGrid.ClearColumnOverrides;
  Assert.AreNotEqual(Integer(clLime), Integer(PixelOf(1, 0)));
end;

procedure TVittixColumnSettingsTests.NothingChangesBeforeApply;
var
  Before: string;
begin
  Before := LayoutText;
  NewModel;
  Item('Name').Values.Caption := 'Customer';
  FModel.SetVisible(0, False);
  FModel.MoveItem(1, 5);
  FModel.GridValues.DataRowLines := 3;
  FreeAndNil(FModel);
  Assert.AreEqual(Before, LayoutText);
end;

procedure TVittixColumnSettingsTests.ApplyWritesEverything;
var
  Saved: string;
  Style: TVittixColumnStyle;
begin
  NewModel;
  Item('Name').Values.Caption := 'Customer';
  Item('Name').Values.Width := 180;
  Item('Name').Values.WordWrap := True;
  Item('Name').Values.HeaderBandPath := 'Who';
  Item('Name').Values.ExportCaption := 'cust';
  Style := TVittixColumnStyle.Empty;
  Style.Assigned := [vcsColor];
  Style.Color := clYellow;
  Item('Name').Values.Style := Style;
  Item('Amount').Values.DisplayFormat := '#,##0.0';
  Item('Amount').Values.Aggregation := vatSum;
  Item('Notes').Values.ExportInclude := False;
  FModel.MoveItem(FModel.IndexOf('Score'), 0);
  FModel.SetVisible(FModel.IndexOf('IsActive'), False);
  FModel.SetFreeze(FModel.IndexOf('Score'), vcfLeft);
  FModel.SetFreeze(FModel.IndexOf('Created'), vcfRight);
  FModel.GridValues.DataRowLines := 2;
  FModel.GridValues.ColumnBandsVisible := True;
  FModel.GridValues.FooterVisible := False;
  FModel.GridValues.AlternateRowColor := clSkyBlue;
  FModel.Apply;

  Assert.AreEqual('Score ID Name Amount Notes Created', Order);
  Assert.AreEqual('Customer', Column('Name').Title.Caption);
  Assert.AreEqual(180, Column('Name').Width);
  Assert.AreEqual(Integer(clYellow), Integer(Column('Name').Color));
  Assert.IsTrue(FGrid.ColumnInfo.FindByFieldName('Name').WordWrap);
  Assert.AreEqual('Who', FGrid.ColumnInfo.FindByFieldName('Name').HeaderBandPath);
  Assert.AreEqual('cust', FGrid.ColumnInfo.FindByFieldName('Name').ExportCaption);
  Assert.AreEqual('#,##0.0', TNumericField(FData.FieldByName('Amount')).DisplayFormat);
  Assert.IsTrue(FGrid.ColumnInfo.FindByFieldName('Amount').AggregationType = vatSum);
  Assert.IsFalse(FGrid.ColumnInfo.FindByFieldName('Notes').ExportInclude);
  Assert.AreEqual(1, FGrid.FrozenColumns);
  Assert.AreEqual(1, FGrid.RightFrozenColumns);
  Assert.AreEqual(2, FGrid.DataRowLines);
  Assert.IsTrue(FGrid.ColumnBandsVisible);
  Assert.IsFalse(FGrid.FooterVisible);
  Assert.AreEqual(Integer(clSkyBlue), Integer(FGrid.AlternateRowColor));

  Saved := LayoutText;
  FGrid.Controller.ResetLayout;
  LoadText(Saved);
  Assert.AreEqual('Score ID Name Amount Notes Created', Order);
  Assert.AreEqual('Customer', Column('Name').Title.Caption);
  Assert.AreEqual(1, FGrid.FrozenColumns);
  Assert.AreEqual(1, FGrid.RightFrozenColumns);
end;

procedure TVittixColumnSettingsTests.ApplyWithoutChangesLeavesTheLayoutAlone;
var
  Before: string;
begin
  FGrid.FrozenColumns := 2;
  Restyle('Name', 14, clYellow);
  Before := LayoutText;
  NewModel;
  FModel.Apply;
  FModel.Apply;
  Assert.AreEqual(Before, LayoutText);
end;

procedure TVittixColumnSettingsTests.EmptyCaptionMeansDefault;
begin
  NewModel;
  Item('Name').Values.Caption := 'Customer';
  FModel.Apply;
  Assert.AreEqual('Name', Item('Name').Defaults.Caption);
  Item('Name').Values.Caption := '  ';
  Assert.AreEqual('Name', Item('Name').DisplayCaption);
  FModel.Apply;
  Assert.AreEqual('Name', Column('Name').Title.Caption);
  Item('Name').Values.Caption := 'Customer';
  FModel.Apply;
  FModel.ResetFormatting(FModel.IndexOf('Name'));
  FModel.Apply;
  Assert.AreEqual('', FGrid.ColumnInfo.FindByFieldName('Name').TitleCaption);
  Assert.AreEqual('Name', Column('Name').Title.Caption);
end;

procedure TVittixColumnSettingsTests.FreezingMovesToTheEdge;
begin
  NewModel;
  Assert.AreEqual(0, FModel.SetFreeze(FModel.IndexOf('Score'), vcfLeft));
  Assert.AreEqual(1, FModel.SetFreeze(FModel.IndexOf('Amount'), vcfLeft));
  Assert.AreEqual(6, FModel.SetFreeze(FModel.IndexOf('ID'), vcfRight));
  FModel.Apply;
  Assert.AreEqual('Score Amount Name Notes Created IsActive ID', Order);
  Assert.AreEqual(2, FGrid.FrozenColumns);
  Assert.AreEqual(1, FGrid.RightFrozenColumns);
  Assert.IsTrue(Item('Amount').Values.Freeze = vcfLeft);
  Assert.IsTrue(Item('ID').Values.Freeze = vcfRight);
end;

procedure TVittixColumnSettingsTests.MovesCannotMixRegions;
begin
  FGrid.FrozenColumns := 2;
  FGrid.RightFrozenColumns := 1;
  NewModel;
  Assert.IsFalse(FModel.MoveItem(0, 3));
  Assert.IsFalse(FModel.MoveItem(3, 6));
  Assert.IsFalse(FModel.MoveItem(0, -1));
  Assert.AreEqual(0, FModel.IndexOf('ID'));
  Assert.IsTrue(FModel.MoveItem(0, 1));
  Assert.IsTrue(FModel.MoveItem(3, 2));
  FModel.Apply;
  Assert.AreEqual('Name ID Score Amount Notes Created IsActive', Order);
  Assert.AreEqual(2, FGrid.FrozenColumns);
end;

procedure TVittixColumnSettingsTests.HidingUnfreezes;
begin
  FGrid.FrozenColumns := 2;
  NewModel;
  FModel.SetVisible(0, False);
  FModel.Apply;
  Assert.AreEqual(1, FGrid.FrozenColumns);
  Assert.IsFalse(Column('ID').Visible);
  FModel.SetVisible(FModel.IndexOf('ID'), True);
  FModel.Apply;
  Assert.AreEqual(100, Column('ID').Width);
  Assert.AreEqual(1, FGrid.FrozenColumns);
  Assert.AreEqual('Name ID Amount Score Notes Created IsActive', Order);
end;

procedure TVittixColumnSettingsTests.UnboundColumnsKeepTheirPlace;
begin
  FGrid.Columns.Add.Index := 2;
  NewModel;
  Assert.AreEqual(7, FModel.Count);
  FModel.MoveItem(6, 0);
  FModel.Apply;
  Assert.AreEqual('IsActive ID - Name Amount Score Notes Created', Order);
end;

procedure TVittixColumnSettingsTests.InvalidSettingsAreRefused;
var
  Before: string;
  Bad, I: Integer;
begin
  Before := LayoutText;
  NewModel;
  Item('Score').Values.HeaderBandPath := 'A//B';
  Assert.AreNotEqual('', FModel.ErrorText(Bad));
  Assert.AreEqual(3, Bad);
  Assert.WillRaise(procedure begin FModel.Apply end, EInvalidOpException);
  Item('Score').Values.HeaderBandPath := '';
  for I := 0 to FModel.Count - 1 do FModel.SetVisible(I, False);
  Assert.AreEqual(SVittixKeepOneVisible, FModel.ErrorText(Bad));
  Assert.AreEqual(-1, Bad);
  Assert.WillRaise(procedure begin FModel.Apply end, EInvalidOpException);
  Assert.AreEqual(Before, LayoutText);
end;

procedure TVittixColumnSettingsTests.CopyAppearanceLeavesAlignment;
var
  Style: TVittixColumnStyle;
begin
  Restyle('Name', 14, clYellow);
  NewModel;
  Style := TVittixColumnStyle.Empty;
  Style.Assigned := [vcsAlignment, vcsTitleColor];
  Style.Alignment := taRightJustify;
  Style.TitleColor := clRed;
  Item('ID').Values.Style := Style;
  FModel.CopyAppearance(FModel.IndexOf('Name'));
  Assert.IsTrue(Item('ID').Values.Style.Assigned = [vcsFont, vcsColor, vcsAlignment]);
  Assert.IsTrue(Item('ID').Values.Style.Alignment = taRightJustify);
  Assert.IsTrue(Item('Score').Values.Style.Assigned = [vcsFont, vcsColor]);
  Assert.IsTrue(Item('Name').Values.Style.Alignment = taCenter);
end;

procedure TVittixColumnSettingsTests.SampleUsesTheChosenFormat;
begin
  NewModel;
  Item('Score').Values.DisplayFormat := '0.000';
  Assert.AreEqual(FormatFloat('0.000', 3.5), FModel.SampleText(FModel.IndexOf('Score')));
  Item('Created').Values.DisplayFormat := 'yyyy';
  Assert.AreEqual('2026', FModel.SampleText(FModel.IndexOf('Created')));
  Assert.AreEqual('Alpha', FModel.SampleText(FModel.IndexOf('Name')));
  Assert.IsFalse(Item('Name').CanFormat);
end;

procedure TVittixColumnSettingsTests.DialogControlsReachTheModel;
var
  Dialog: TVittixDBGridColumnSettingsForm;
  I: Integer;
  Pages: TPageControl;
  Colors: TColorBox;
  Total: TComboBox;
  Picture: TBitmap;
  Style: TVittixColumnStyle;

  function Button(const ACaption: string): TButton;
  var
    N: Integer;
  begin
    for N := 0 to Dialog.ComponentCount - 1 do
      if (Dialog.Components[N] is TButton) and
        (TButton(Dialog.Components[N]).Caption = ACaption) then
        Exit(TButton(Dialog.Components[N]));
    Result := nil;
  end;

  // Controls carry their label's caption.
  function Labelled(const ACaption: string; ASkip: Integer = 0): TWinControl;
  var
    N: Integer;
  begin
    for N := 0 to Dialog.ComponentCount - 1 do
      if (Dialog.Components[N] is TLabel) and
        (TLabel(Dialog.Components[N]).Caption = ACaption) then
      begin
        if ASkip = 0 then Exit(TLabel(Dialog.Components[N]).FocusControl);
        Dec(ASkip);
      end;
    Result := nil;
  end;

begin
  Dialog := TVittixDBGridColumnSettingsForm.CreateSettings(nil, FGrid, 'Amount');
  try
    // Shown off screen: the spin buttons write to their edits on creation.
    Dialog.Position := poDesigned;
    Dialog.SetBounds(-3000, 0, Dialog.Width, Dialog.Height);
    Dialog.Show;
    Assert.AreEqual('Amount', TEdit(Labelled(SVittixSetCaption)).Text);
    TEdit(Labelled(SVittixSetCaption)).Text := 'Total && tax';
    Assert.IsFalse(Labelled(SVittixSetTotalPrefix).Enabled, 'no total yet');
    Total := TComboBox(Labelled(SVittixSetFooterTotal));
    Total.ItemIndex := Total.Items.IndexOf(SVittixSum);
    Total.OnChange(nil);
    Assert.IsTrue(Labelled(SVittixSetTotalPrefix).Enabled);
    TEdit(Labelled(SVittixSetTotalPrefix)).Text := 'R&D ';
    TEdit(Labelled(SVittixSetTotalSuffix)).Text := ' kg';
    Assert.AreEqual('R&D ', Dialog.Model[2].Values.FooterPrefix);
    Assert.AreEqual(' kg', Dialog.Model[2].Values.FooterSuffix);
    TEdit(Labelled(SVittixSetWidth)).Text := '150';
    TComboBox(Labelled(SVittixSetCellAlignment)).ItemIndex := 2;
    TComboBox(Labelled(SVittixSetCellAlignment)).OnChange(nil);
    Assert.AreEqual(IntToStr(FGrid.ColumnDefaults(Column('Amount')).Style.Font.Size),
      TComboBox(Labelled(SVittixSetSize)).Text);
    // A color can be put back to the default one.
    Colors := TColorBox(Labelled(SVittixSetTextColor));
    Assert.AreEqual(SVittixSetDefaultColor, Colors.Items[Colors.ItemIndex]);
    Colors.Selected := clRed;
    Colors.OnChange(nil);
    Assert.IsTrue(vcsFont in Dialog.Model[2].Values.Style.Assigned);
    Colors.ItemIndex := Colors.Items.IndexOf(SVittixSetDefaultColor);
    Colors.OnChange(nil);
    Assert.IsFalse(vcsFont in Dialog.Model[2].Values.Style.Assigned);
    TColorBox(Labelled(SVittixSetBackground)).Selected := clYellow;
    TColorBox(Labelled(SVittixSetBackground)).OnChange(nil);
    TColorBox(Labelled(SVittixSetBackground, 1)).Selected := $00804020;
    TColorBox(Labelled(SVittixSetBackground, 1)).OnChange(nil);
    TComboBox(Labelled(SVittixSetSize)).Text := '14';
    TComboBox(Labelled(SVittixSetSize)).OnChange(nil);
    for I := 0 to Dialog.ComponentCount - 1 do
      if (Dialog.Components[I] is TCheckBox) and
        (TCheckBox(Dialog.Components[I]).Caption = SVittixSetBold) then
      begin
        TCheckBox(Dialog.Components[I]).Checked := True;
        Break;
      end;
    Style := Dialog.Model[2].Values.Style;
    Assert.IsTrue(Style.Assigned = [vcsFont, vcsColor, vcsAlignment, vcsTitleColor]);
    Assert.AreEqual(14, Style.Font.Size);
    Assert.IsTrue(Style.Font.Style = [fsBold]);
    Assert.IsTrue(Style.Alignment = taCenter);
    Assert.AreEqual(Integer($00804020), Integer(Style.TitleColor));
    Assert.AreEqual('Amount', Column('Amount').Title.Caption, 'not applied yet');

    // Set VITTIX_SHOT_DIR to look at the dialog's pages.
    if GetEnvironmentVariable('VITTIX_SHOT_DIR') <> '' then
    begin
      Pages := nil;
      for I := 0 to Dialog.ComponentCount - 1 do
        if Dialog.Components[I] is TPageControl then
          Pages := TPageControl(Dialog.Components[I]);
      Picture := TBitmap.Create;
      try
        for I := 0 to Pages.PageCount - 1 do
        begin
          Pages.ActivePageIndex := I;
          Dialog.Update;
          Picture.SetSize(Dialog.Width, Dialog.Height);
          Dialog.PaintTo(Picture.Canvas, 0, 0);
          Picture.SaveToFile(IncludeTrailingPathDelimiter(
            GetEnvironmentVariable('VITTIX_SHOT_DIR')) + 'page' + IntToStr(I) + '.bmp');
        end;
      finally
        Picture.Free;
      end;
    end;

    Button(SVittixApply).OnClick(nil);
    Assert.AreEqual('Total && tax', Column('Amount').Title.Caption);
    Assert.AreEqual(150, Column('Amount').Width);
    Assert.AreEqual(Integer(clYellow), Integer(Column('Amount').Color));
    Button(SVittixResetFormatting).OnClick(nil);
    Button(SVittixOK).OnClick(nil);
    Assert.AreEqual('Amount', Column('Amount').Title.Caption);
    Assert.IsFalse(cvColor in Column('Amount').AssignedValues);
  finally
    Dialog.Free;
  end;
end;

procedure TVittixColumnSettingsTests.FooterPrefixAndSuffix;
var
  Plain, Saved: string;
  Stream: TStringStream;
  Exporter: TVittixDBGridExporter;
begin
  FGrid.Controller.SetColumnAggregation(Column('Amount'), vatSum);
  Plain := FGrid.Controller.FooterDisplayText('Amount');
  Assert.AreNotEqual('', Plain);
  Saved := LayoutText;
  Assert.IsFalse(Saved.Contains('footerPrefix'), 'only written when set');

  NewModel;
  Item('Amount').Values.FooterPrefix := '~ ';
  Item('Amount').Values.FooterSuffix := ' kg';
  Item('Name').Values.FooterSuffix := ' x'; // no total, so nothing to show
  FModel.Apply;
  Assert.AreEqual('~ ' + Plain + ' kg', FGrid.Controller.FooterDisplayText('Amount'));
  Assert.AreEqual('', FGrid.Controller.FooterDisplayText('Name'));

  Exporter := TVittixDBGridExporter.Create(FGrid);
  Stream := TStringStream.Create('', TEncoding.UTF8);
  try
    Exporter.Options.IncludeFooter := True;
    Exporter.ExportToCSVStream(Stream);
    Assert.IsTrue(Stream.DataString.Contains('~ ' + Plain + ' kg'), Stream.DataString);
  finally
    Stream.Free;
    Exporter.Free;
  end;

  Saved := LayoutText;
  FGrid.Controller.ResetLayout;
  Assert.AreEqual('', FGrid.ColumnInfo.FindByFieldName('Amount').FooterSuffix);
  LoadText(Saved);
  Assert.AreEqual('~ ' + Plain + ' kg', FGrid.Controller.FooterDisplayText('Amount'));
end;

procedure TVittixColumnSettingsTests.SampleTotalLooksLikeTheFooter;
var
  Score: Integer;
begin
  NewModel;
  Score := FModel.IndexOf('Score');
  Assert.AreEqual('', FModel.SampleTotal(Score));
  Item('Score').Values.Aggregation := vatSum;
  Item('Score').Values.FooterPrefix := '~ ';
  Item('Score').Values.FooterSuffix := ' kg';
  Assert.AreEqual('~ ' + FormatFloat('#,##0.00', 3.5) + ' kg', FModel.SampleTotal(Score));
  Item('Score').Values.DisplayFormat := '0.000';
  Assert.AreEqual('~ ' + FormatFloat('0.000', 3.5) + ' kg', FModel.SampleTotal(Score));
  Item('Score').Values.Aggregation := vatCount;
  Assert.AreEqual('~ 1 kg', FModel.SampleTotal(Score));
  Item('ID').Values.Aggregation := vatSum;
  Assert.AreEqual('1', FModel.SampleTotal(FModel.IndexOf('ID')));
  FData.EmptyDataSet;
  Item('Score').Values.Aggregation := vatSum;
  Assert.AreEqual('~ ' + FormatFloat('0.000', 0) + ' kg', FModel.SampleTotal(Score));
end;

procedure TVittixColumnSettingsTests.FooterMessagesHaveNoPrefix;
var
  Info: TVittixDBGridColumnInfo;
begin
  Info := FGrid.ColumnInfo.FindByFieldName('Amount');
  Info.FooterPrefix := '~ ';
  Info.SummaryExpression := 'SUM(NoSuchField)';
  FGrid.Controller.Refresh;
  Assert.AreEqual('Invalid value', FGrid.Controller.FooterDisplayText('Amount'));
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixColumnSettingsTests);

end.
