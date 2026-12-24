unit Vittix.Tests.Styles;

interface

uses
  Winapi.Windows,
  Vcl.Forms,
  Vcl.Graphics,
  Vcl.Themes,
  DUnitX.TestFramework,
  Vittix.DBGrid.Styles;

type
  [TestFixture]
  TVittixStylesTests = class
  public
    [Test]
    procedure SystemStyleResolvesSystemColorsIdentically;
    [Test]
    procedure NilServicesReturnColorsUnchanged;
    [Test]
    procedure DefaultResolutionMatchesSystemColorsWhenNoCustomStyle;
    [Test]
    procedure CustomStyleActiveIsFalseWithoutCustomStyles;
    [Test]
    procedure ControlScopedResolutionMatchesGlobalResolution;
    [Test]
    procedure PaletteCoversFooterAndDialogSurfaces;
    [Test]
    procedure ScaleForPPIResolvesCurrentPPI;
    [TestCase('Default stripe','0')]
    [TestCase('Explicit stripe','1')]
    [TestCase('Selection','2')]
    [TestCase('Conditional override','3')]
    procedure DarkStyleStripeRetainsReadableDefaultAndColorPrecedence(Mode: Integer);
    [TestCase('Group band','0')]
    [TestCase('Grouped row','1')]
    [TestCase('Selected grouped row','2')]
    [TestCase('Order row','3')]
    [TestCase('Selected order row','4')]
    procedure GroupedAndDetailRowsFollowTheStyle(Mode: Integer);
  end;



implementation

uses System.SysUtils, System.Types, System.IOUtils, System.StrUtils, Data.DB, Datasnap.DBClient,
  Vcl.Styles, Vcl.Grids, Vittix.DBGrid, Vittix.DBGrid.Controller,
  Vittix.DBGrid.ColumnInfo, Vittix.DBGrid.Grouping, Vittix.DBGrid.MasterDetail,
  Vittix.Tests.TestData;

type
  TGroupViewAccess = class(TVittixDBGridGroupView);
  TDetailViewAccess = class(TVittixDBGridDetailView);

function Brightness(Color: TColor): Integer;
var
  RGB: COLORREF;
begin
  RGB := ColorToRGB(Color);
  Result := (299 * GetRValue(RGB) + 587 * GetGValue(RGB) + 114 * GetBValue(RGB)) div 1000;
end;

procedure TVittixStylesTests.GroupedAndDetailRowsFollowTheStyle(Mode: Integer);
var
  Data: TClientDataSet; Form: TForm; Grid: TVittixDBGrid;
  OriginalStyle, StyleFile: string;
  Style: TCustomStyleServices;
  State: TGridDrawState;
  Canvas: TCanvas;
  Back, Text: TColor;
begin
  Data := nil; Form := nil; OriginalStyle := TStyleManager.ActiveStyle.Name;
  StyleFile := TPath.Combine(GetCurrentDir, 'demos\features-demo\styles\Carbon.vsf');
  try
    if not MatchText('Carbon', TStyleManager.StyleNames) then TStyleManager.LoadFromFile(StyleFile);
    Assert.IsTrue(TStyleManager.TrySetStyle('Carbon', False));
    Style := TStyleManager.ActiveStyle;
    Data := TClientDataSet.Create(nil); Data.FieldDefs.Add('ID', ftInteger); Data.CreateDataSet;
    Data.AppendRecord([1]); Data.First; Grid := CreateHeadlessGrid(Data, Form);
    State := [];
    if Mode in [2, 4] then State := [gdSelected];
    if Mode < 3 then
    begin
      Grid.Grouping.Fields.Add('ID'); Grid.Grouping.Enabled := True; Grid.RefreshGrouping;
      Canvas := Grid.GroupingView.Canvas;
      // Row 1 is the group heading, row 2 the record.
      TGroupViewAccess(Grid.GroupingView).DrawCell(0, 1 + Ord(Mode > 0), Rect(0, 0, 100, 24), State);
    end
    else
    begin
      Grid.MasterDetail.KeyField := 'ID'; Grid.MasterDetail.Enabled := True; Grid.RefreshMasterDetail;
      Canvas := Grid.DetailView.Canvas;
      TDetailViewAccess(Grid.DetailView).DrawCell(1, 1, Rect(0, 0, 100, 24), State);
    end;
    case Mode of
      0: Back := Style.GetSystemColor(clBtnFace);
      2, 4: Back := Style.GetSystemColor(clHighlight);
    else
      Back := Style.GetSystemColor(clWindow);
    end;
    if Mode in [2, 4] then Text := Style.GetStyleFontColor(sfGridItemSelected)
    else if Mode = 3 then Text := Style.GetSystemColor(clBtnText)
    else Text := Style.GetSystemColor(clWindowText);
    Assert.AreEqual(Integer(Back), Integer(Canvas.Brush.Color), 'background');
    Assert.AreEqual(Integer(Text), Integer(Canvas.Font.Color), 'text');
    Assert.IsTrue(Brightness(Text) - Brightness(Back) > 100, 'text must be readable');
  finally Form.Free; Data.Free; TStyleManager.TrySetStyle(OriginalStyle) end;
end;

procedure TVittixStylesTests.DarkStyleStripeRetainsReadableDefaultAndColorPrecedence(Mode: Integer);
var Data: TClientDataSet; Form: TForm; Grid: TVittixDBGrid;
  OriginalStyle,StyleFile: string; Color: COLORREF; Rule: TVittixDBGridCellCondition;
  State: TGridDrawState;
begin
  Data := nil; Form := nil; OriginalStyle := TStyleManager.ActiveStyle.Name;
  StyleFile := TPath.Combine(GetCurrentDir,'demos\features-demo\styles\Carbon.vsf');
  Assert.IsTrue(TFile.Exists(StyleFile),'Run from repository root; actual Carbon style fixture required');
  try
    if not TStyleManager.IsValidStyle(StyleFile) then Assert.Fail('Invalid Carbon fixture');
    if not MatchText('Carbon',TStyleManager.StyleNames) then TStyleManager.LoadFromFile(StyleFile);
    Assert.IsTrue(TStyleManager.TrySetStyle('Carbon',False));
    Data := TClientDataSet.Create(nil); Data.FieldDefs.Add('ID',ftInteger); Data.CreateDataSet;
    Data.AppendRecord([1]); Data.First; Grid := CreateHeadlessGrid(Data,Form);
    Grid.AlternatingRowColors := True; State := [];
    Grid.Canvas.Brush.Color := clBlack; Grid.Canvas.Font.Color := clWhite;
    if Mode=1 then Grid.AlternateRowColor := clYellow;
    if Mode=2 then begin State := [gdSelected]; Grid.Canvas.Brush.Color := clNavy end;
    if Mode=3 then begin
      Rule := Grid.ColumnInfo.FindByFieldName('ID').CellConditions.Add;
      Rule.Enabled := True; Rule.Value := '1'; Rule.BackgroundColor := clRed; Rule.FontColor := clYellow;
    end;
    Grid.Controller.DoDrawColumnCell(Rect(0,0,100,24),0,Grid.Columns[0],State);
    Color := ColorToRGB(Grid.Canvas.Brush.Color);
    case Mode of
      0: begin
        Assert.IsTrue((299*GetRValue(Color)+587*GetGValue(Color)+114*GetBValue(Color)) div 1000 < 128,
          'Default alternate row must remain dark with Carbon light text');
        Assert.AreEqual(Integer(clWhite),Integer(Grid.Canvas.Font.Color));
      end;
      1: Assert.AreEqual(Integer(clYellow),Integer(Grid.Canvas.Brush.Color));
      2: Assert.AreEqual(Integer(clNavy),Integer(Grid.Canvas.Brush.Color));
      3: begin Assert.AreEqual(Integer(clRed),Integer(Grid.Canvas.Brush.Color)); Assert.AreEqual(Integer(clYellow),Integer(Grid.Canvas.Font.Color)) end;
    end;
  finally Form.Free; Data.Free; TStyleManager.TrySetStyle(OriginalStyle) end;
end;

{ TVittixStylesTests }

procedure TVittixStylesTests.SystemStyleResolvesSystemColorsIdentically;
begin
  // The system style resolves every system color to the live GetSysColor
  // value; GDI paints the symbolic constant as exactly that RGB, so this is
  // what keeps unstyled rendering pixel-identical to the old hard-coded
  // pen/brush colors.
  Assert.AreEqual(Integer(GetSysColor(COLOR_BTNFACE)),
    Integer(TVittixStylePalette.ColorOf(TStyleManager.SystemStyle, clBtnFace)));
  Assert.AreEqual(Integer(GetSysColor(COLOR_BTNHIGHLIGHT)),
    Integer(TVittixStylePalette.ColorOf(TStyleManager.SystemStyle, clBtnHighlight)));
  Assert.AreEqual(Integer(GetSysColor(COLOR_BTNSHADOW)),
    Integer(TVittixStylePalette.ColorOf(TStyleManager.SystemStyle, clBtnShadow)));
  Assert.AreEqual(Integer(GetSysColor(COLOR_BTNTEXT)),
    Integer(TVittixStylePalette.ColorOf(TStyleManager.SystemStyle, clBtnText)));
  Assert.AreEqual(Integer(GetSysColor(COLOR_WINDOW)),
    Integer(TVittixStylePalette.ColorOf(TStyleManager.SystemStyle, clWindow)));
end;

procedure TVittixStylesTests.NilServicesReturnColorsUnchanged;
begin
  Assert.AreEqual(Integer(clBtnFace),
    Integer(TVittixStylePalette.ColorOf(nil, clBtnFace)));
end;

procedure TVittixStylesTests.DefaultResolutionMatchesSystemColorsWhenNoCustomStyle;
begin
  if TVittixStylePalette.IsCustomStyleActive then
    // A custom style got linked into this binary after all; the fallback
    // assertion would not hold. Skip instead of failing.
    Assert.Pass('Custom style active; system-color fallback not applicable')
  else
  begin
    // Without a custom style the palette resolves through the system style,
    // i.e. to the live GetSysColor values the unstyled GDI drawing uses.
    Assert.AreEqual(Integer(GetSysColor(COLOR_BTNFACE)),
      Integer(TVittixStylePalette.FaceColor));
    Assert.AreEqual(Integer(GetSysColor(COLOR_BTNHIGHLIGHT)),
      Integer(TVittixStylePalette.HighlightColor));
    Assert.AreEqual(Integer(GetSysColor(COLOR_BTNSHADOW)),
      Integer(TVittixStylePalette.ShadowColor));
    Assert.AreEqual(Integer(GetSysColor(COLOR_BTNTEXT)),
      Integer(TVittixStylePalette.TextColor));
    Assert.AreEqual(Integer(GetSysColor(COLOR_WINDOW)),
      Integer(TVittixStylePalette.WindowColor));
    // clRed is a literal RGB, not a system-color constant: the system style
    // passes it through unchanged.
    Assert.AreEqual(Integer(clRed), Integer(TVittixStylePalette.ErrorColor));
  end;
end;

procedure TVittixStylesTests.CustomStyleActiveIsFalseWithoutCustomStyles;
begin
  if TStyleManager.StyleNames = nil then
    Assert.Pass('No styles registered at all')
  else
    // The test binary links no .vsf resources, so only the system style
    // exists and no custom style can be active for the fixture form or
    // globally.
    Assert.IsFalse(TVittixStylePalette.IsCustomStyleActive);
end;

procedure TVittixStylesTests.ControlScopedResolutionMatchesGlobalResolution;
var
  Form: TForm;
begin
  Form := TForm.CreateNew(nil);
  try
    if TVittixStylePalette.IsCustomStyleActive(Form) then
      Assert.Pass('Custom style active; per-control check not applicable')
    else
    begin
      Assert.AreEqual(Integer(TVittixStylePalette.FaceColor),
        Integer(TVittixStylePalette.FaceColor(Form)),
        'per-control face color matches the global resolution');
      Assert.AreEqual(Integer(TVittixStylePalette.TextColor),
        Integer(TVittixStylePalette.TextColor(Form)),
        'per-control text color matches the global resolution');
      Assert.AreSame(TVittixStylePalette.ServicesFor,
        TVittixStylePalette.ServicesFor(Form),
        'the same style service instance is used');
    end;
  finally
    Form.Free;
  end;
end;

procedure TVittixStylesTests.PaletteCoversFooterAndDialogSurfaces;
begin
  // Every accessor the styled surfaces rely on must return a real color
  // (not clNone) whether or not a custom style is active.
  Assert.AreNotEqual(Integer(clNone), Integer(TVittixStylePalette.FaceColor));
  Assert.AreNotEqual(Integer(clNone), Integer(TVittixStylePalette.HighlightColor));
  Assert.AreNotEqual(Integer(clNone), Integer(TVittixStylePalette.ShadowColor));
  Assert.AreNotEqual(Integer(clNone), Integer(TVittixStylePalette.TextColor));
  Assert.AreNotEqual(Integer(clNone), Integer(TVittixStylePalette.WindowColor));
  Assert.AreNotEqual(Integer(clNone), Integer(TVittixStylePalette.ErrorColor));
end;

procedure TVittixStylesTests.ScaleForPPIResolvesCurrentPPI;
var
  Form: TForm;
begin
  Assert.IsTrue(Vittix.DBGrid.Styles.CurrentPPI(nil) > 0,
    'screen PPI is positive');
  Assert.AreEqual<Integer>(Vittix.DBGrid.Styles.CurrentPPI(nil),
    Vittix.DBGrid.Styles.ScaleForPPI(96, nil),
    '96 logical pixels map to the current PPI');

  Form := TForm.CreateNew(nil);
  try
    Assert.IsTrue(Vittix.DBGrid.Styles.CurrentPPI(Form) > 0,
      'control PPI is positive');
    Assert.AreEqual<Integer>(Vittix.DBGrid.Styles.CurrentPPI(Form),
      Vittix.DBGrid.Styles.ScaleForPPI(96, Form),
      'control-relative scaling uses the control font PPI');
    Assert.AreEqual<Integer>(0,
      Vittix.DBGrid.Styles.ScaleForPPI(0, Form), 'zero stays zero');
  finally
    Form.Free;
  end;
end;

end.
