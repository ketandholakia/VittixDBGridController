unit Vittix.DBGrid.ColumnSettings.Dialog;

/// Dialog over TVittixColumnSettingsModel. Built in code, like the column
/// chooser; the grid changes only on OK or Apply.

interface

uses
  System.Classes,
  System.SysUtils,
  System.Types,
  Winapi.Windows,
  Vcl.Forms,
  Vcl.Graphics,
  Vcl.Controls,
  Vcl.StdCtrls,
  Vcl.ExtCtrls,
  Vcl.ComCtrls,
  Vcl.CheckLst,
  Vcl.Dialogs,
  Vcl.DBGrids,
  Vittix.DBGrid.ColumnStyle,
  Vittix.DBGrid.ColumnSettings;

type
  TVittixDBGridColumnSettingsForm = class(TForm)
  private
    type
      // Controls for the look of the cells or of the title.
      TLook = record
        FontName, FontSize: TComboBox;
        Styles: array[TFontStyle] of TCheckBox;
        TextColor, BackColor: TColorBox;
      end;
  private
    FModel: TVittixColumnSettingsModel;
    FLoading, FApplied: Boolean;
    FDragIndex: Integer;
    FList: TCheckListBox;
    FUp, FDown, FReset, FResetAll, FCopyLook: TButton;
    FPages: TPageControl;
    FCaption, FBand, FTotalPrefix, FTotalSuffix, FExportCaption: TEdit;
    FWidth, FRowLines: TEdit;
    FWidthSpin, FRowLinesSpin: TUpDown;
    FFreeze, FCellAlign, FTitleAlign, FFormat, FTotal: TComboBox;
    FWrap, FExport: TCheckBox;
    FCells, FTitle: TLook;
    FFooter, FStripes, FFilterRow, FBands: TCheckBox;
    FStripeColor: TColorBox;
    FPreviewTitle, FPreviewCell, FPreviewTotal: TPanel;
    function Px(AValue: Integer): Integer;
    function AddPage(const ACaption: string): TTabSheet;
    procedure AddLabel(AParent: TWinControl; AControl: TWinControl;
      const ACaption: string; ALeft: Integer);
    function AddEdit(AParent: TWinControl; const ACaption: string; ATop: Integer): TEdit;
    function AddCombo(AParent: TWinControl; const ACaption: string; ATop: Integer;
      const AItems: array of string): TComboBox;
    function AddCheck(AParent: TWinControl; const ACaption: string;
      ALeft, ATop, AWidth: Integer): TCheckBox;
    function AddColor(AParent: TWinControl; const ACaption: string;
      ALeft, ATop: Integer; ADefault: Boolean): TColorBox;
    procedure AddDefaultColor(Sender: TCustomColorBox; Items: TStrings);
    function AddSpin(AEdit: TEdit; AMin, AMax: Integer): TUpDown;
    function AddButton(AParent: TWinControl; const ACaption: string;
      AAlign: TAlign; AClick: TNotifyEvent): TButton;
    procedure AddLook(out ALook: TLook; AParent: TWinControl;
      const ACaption: string; ATop: Integer);
    procedure BuildList;
    procedure BuildPages;
    procedure BuildPreview;
    procedure BuildButtons;
    procedure FillList(AIndex: Integer);
    procedure ShowColumn;
    procedure ShowGridValues;
    procedure ShowLook(const ALook: TLook; const AFont, ADefaultFont: TVittixFontSpec;
      AColored: Boolean; AColor: TColor);
    procedure ReadLook(const ALook: TLook; const ADefaultFont: TVittixFontSpec;
      out AFont: TVittixFontSpec; out AFontSet: Boolean;
      out AColor: TColor; out AColorSet: Boolean);
    procedure UpdatePreview;
    procedure UpdateButtons;
    function Current: TVittixColumnSetting;
    function TryApply: Boolean;
    procedure ListClick(Sender: TObject);
    procedure ListCheck(Sender: TObject);
    procedure ListKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure ListMouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure ListDragOver(Sender, Source: TObject; X, Y: Integer;
      State: TDragState; var Accept: Boolean);
    procedure ListDragDrop(Sender, Source: TObject; X, Y: Integer);
    procedure MoveClick(Sender: TObject);
    procedure ColumnChanged(Sender: TObject);
    procedure EnableTotalTexts;
    procedure FreezeChanged(Sender: TObject);
    procedure GridChanged(Sender: TObject);
    procedure CopyLookClick(Sender: TObject);
    procedure ResetClick(Sender: TObject);
    procedure ResetAllClick(Sender: TObject);
    procedure ApplyClick(Sender: TObject);
    procedure OKClick(Sender: TObject);
  public
    constructor CreateSettings(AOwner: TComponent; AGrid: TDBGrid;
      const AFieldName: string); reintroduce;
    destructor Destroy; override;
    /// <summary>Shows the dialog with the named column selected. Returns True
    /// when settings were applied.</summary>
    class function Execute(AGrid: TDBGrid; const AFieldName: string = ''): Boolean;
    property Model: TVittixColumnSettingsModel read FModel;
  end;

implementation

uses
  System.Math,
  System.UITypes,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Strings;

const
  FIELD_LEFT = 130;  // where the controls beside their labels start
  FIELD_WIDTH = 250;
  // Combo box positions; Default is 0.
  ALIGN_ORDER: array[1..3] of TAlignment = (taLeftJustify, taCenter, taRightJustify);

constructor TVittixDBGridColumnSettingsForm.CreateSettings(AOwner: TComponent;
  AGrid: TDBGrid; const AFieldName: string);
begin
  inherited CreateNew(AOwner);
  FDragIndex := -1;
  FLoading := True;
  FModel := TVittixColumnSettingsModel.Create(AGrid);
  Caption := SVittixColumnSettings;
  BorderStyle := bsDialog;
  Position := poScreenCenter;
  ClientWidth := Px(700);
  ClientHeight := Px(564);
  BuildButtons;
  BuildList;
  BuildPreview;
  BuildPages;
  ShowGridValues;
  FillList(Max(0, FModel.IndexOf(AFieldName)));
end;

destructor TVittixDBGridColumnSettingsForm.Destroy;
begin
  FLoading := True;
  FModel.Free;
  inherited;
end;

class function TVittixDBGridColumnSettingsForm.Execute(AGrid: TDBGrid;
  const AFieldName: string): Boolean;
var
  Form: TVittixDBGridColumnSettingsForm;
begin
  Form := TVittixDBGridColumnSettingsForm.CreateSettings(nil, AGrid, AFieldName);
  try
    Form.ShowModal;
    Result := Form.FApplied;
  finally
    Form.Free;
  end;
end;

{ Building }

function TVittixDBGridColumnSettingsForm.Px(AValue: Integer): Integer;
begin
  Result := MulDiv(AValue, CurrentPPI, 96);
end;

function TVittixDBGridColumnSettingsForm.AddPage(const ACaption: string): TTabSheet;
begin
  Result := TTabSheet.Create(Self);
  Result.PageControl := FPages;
  Result.Caption := ACaption;
end;

procedure TVittixDBGridColumnSettingsForm.AddLabel(AParent, AControl: TWinControl;
  const ACaption: string; ALeft: Integer);
var
  Text: TLabel;
begin
  Text := TLabel.Create(Self);
  Text.Parent := AParent;
  Text.Caption := ACaption;
  Text.FocusControl := AControl;
  Text.Left := Px(ALeft);
  Text.Top := AControl.Top + (AControl.Height - Text.Height) div 2;
end;

function TVittixDBGridColumnSettingsForm.AddEdit(AParent: TWinControl;
  const ACaption: string; ATop: Integer): TEdit;
begin
  Result := TEdit.Create(Self);
  Result.Parent := AParent;
  Result.SetBounds(Px(FIELD_LEFT), Px(ATop), Px(FIELD_WIDTH), Result.Height);
  Result.OnChange := ColumnChanged;
  AddLabel(AParent, Result, ACaption, 12);
end;

function TVittixDBGridColumnSettingsForm.AddCombo(AParent: TWinControl;
  const ACaption: string; ATop: Integer; const AItems: array of string): TComboBox;
var
  Item: string;
begin
  Result := TComboBox.Create(Self);
  Result.Parent := AParent;
  Result.Style := csDropDownList;
  Result.SetBounds(Px(FIELD_LEFT), Px(ATop), Px(FIELD_WIDTH), Result.Height);
  for Item in AItems do Result.Items.Add(Item);
  Result.OnChange := ColumnChanged;
  AddLabel(AParent, Result, ACaption, 12);
end;

function TVittixDBGridColumnSettingsForm.AddCheck(AParent: TWinControl;
  const ACaption: string; ALeft, ATop, AWidth: Integer): TCheckBox;
begin
  Result := TCheckBox.Create(Self);
  Result.Parent := AParent;
  Result.Caption := ACaption;
  Result.SetBounds(Px(ALeft), Px(ATop), Px(AWidth), Px(20));
  Result.OnClick := ColumnChanged;
end;

function TVittixDBGridColumnSettingsForm.AddColor(AParent: TWinControl;
  const ACaption: string; ALeft, ATop: Integer; ADefault: Boolean): TColorBox;
begin
  Result := TColorBox.Create(Self);
  Result.Parent := AParent;
  Result.OnGetColors := AddDefaultColor;
  Result.Style := [cbStandardColors, cbExtendedColors, cbCustomColor, cbPrettyNames];
  // Not cbIncludeDefault: without the system colors the VCL drops that item.
  if ADefault then Result.Style := Result.Style + [cbCustomColors];
  Result.SetBounds(Px(ALeft + 80), Px(ATop), Px(125), Result.Height);
  Result.OnChange := ColumnChanged;
  AddLabel(AParent, Result, ACaption, ALeft);
end;

procedure TVittixDBGridColumnSettingsForm.AddDefaultColor(
  Sender: TCustomColorBox; Items: TStrings);
begin
  // After "Custom...", which has to stay the first item.
  Items.InsertObject(1, SVittixSetDefaultColor, TObject(clDefault));
end;

function TVittixDBGridColumnSettingsForm.AddSpin(AEdit: TEdit;
  AMin, AMax: Integer): TUpDown;
begin
  AEdit.Width := Px(70);
  AEdit.NumbersOnly := True;
  Result := TUpDown.Create(Self);
  Result.Parent := AEdit.Parent;
  Result.Min := AMin;
  Result.Max := AMax;
  Result.Thousands := False;
  Result.Associate := AEdit;
end;

function TVittixDBGridColumnSettingsForm.AddButton(AParent: TWinControl;
  const ACaption: string; AAlign: TAlign; AClick: TNotifyEvent): TButton;
begin
  Result := TButton.Create(Self);
  Result.Parent := AParent;
  Result.Caption := ACaption;
  Result.AlignWithMargins := True;
  Result.Margins.SetBounds(Px(4), Px(8), Px(4), Px(8));
  Result.Width := Max(Px(80), Canvas.TextWidth(ACaption) + Px(24));
  // The next one of the same alignment goes further in.
  if AAlign = alLeft then Result.Left := AParent.Width;
  Result.Align := AAlign;
  Result.OnClick := AClick;
end;

procedure TVittixDBGridColumnSettingsForm.AddLook(out ALook: TLook;
  AParent: TWinControl; const ACaption: string; ATop: Integer);
const
  SIZES: array[0..11] of string = ('7', '8', '9', '10', '11', '12', '14', '16',
    '18', '20', '24', '28');
var
  Box: TGroupBox;
  Size: string;
begin
  Box := TGroupBox.Create(Self);
  Box.Parent := AParent;
  Box.Caption := ' ' + ACaption + ' ';
  Box.SetBounds(Px(8), Px(ATop), Px(436), Px(122));

  ALook.FontName := TComboBox.Create(Self);
  ALook.FontName.Parent := Box;
  ALook.FontName.Style := csDropDownList;
  ALook.FontName.SetBounds(Px(92), Px(22), Px(190), ALook.FontName.Height);
  ALook.FontName.Items := Screen.Fonts;
  ALook.FontName.OnChange := ColumnChanged;
  AddLabel(Box, ALook.FontName, SVittixSetFont, 12);

  ALook.FontSize := TComboBox.Create(Self);
  ALook.FontSize.Parent := Box;
  ALook.FontSize.SetBounds(Px(350), Px(22), Px(74), ALook.FontSize.Height);
  for Size in SIZES do ALook.FontSize.Items.Add(Size);
  ALook.FontSize.OnChange := ColumnChanged;
  AddLabel(Box, ALook.FontSize, SVittixSetSize, 300);

  ALook.Styles[fsBold] := AddCheck(Box, SVittixSetBold, 12, 54, 90);
  ALook.Styles[fsItalic] := AddCheck(Box, SVittixSetItalic, 112, 54, 90);
  ALook.Styles[fsUnderline] := AddCheck(Box, SVittixSetUnderline, 212, 54, 100);
  ALook.Styles[fsStrikeOut] := AddCheck(Box, SVittixSetStrikeOut, 322, 54, 104);

  ALook.TextColor := AddColor(Box, SVittixSetTextColor, 12, 84, True);
  ALook.BackColor := AddColor(Box, SVittixSetBackground, 222, 84, True);
end;

procedure TVittixDBGridColumnSettingsForm.BuildButtons;
var
  Panel: TPanel;
  Button: TButton;
begin
  Panel := TPanel.Create(Self);
  Panel.Parent := Self;
  Panel.BevelOuter := bvNone;
  Panel.Align := alBottom;
  Panel.Height := Px(44);

  FReset := AddButton(Panel, SVittixResetFormatting, alLeft, ResetClick);
  FResetAll := AddButton(Panel, SVittixResetAllFormatting, alLeft, ResetAllClick);
  FReset.Hint := SVittixResetFormattingHint;
  FResetAll.Hint := SVittixResetFormattingHint;
  FReset.ShowHint := True;
  FResetAll.ShowHint := True;

  // Right-aligned from the outside in; the tab order follows the screen.
  AddButton(Panel, SVittixApply, alRight, ApplyClick);
  Button := AddButton(Panel, SVittixCancel, alRight, nil);
  Button.ModalResult := mrCancel;
  Button.Cancel := True;
  Button.TabOrder := 2;
  Button := AddButton(Panel, SVittixOK, alRight, OKClick);
  Button.Default := True;
  Button.TabOrder := 2;
end;

procedure TVittixDBGridColumnSettingsForm.BuildList;
var
  Side, Row: TPanel;
begin
  Side := TPanel.Create(Self);
  Side.Parent := Self;
  Side.BevelOuter := bvNone;
  Side.Align := alLeft;
  Side.Width := Px(228);

  Row := TPanel.Create(Self);
  Row.Parent := Side;
  Row.BevelOuter := bvNone;
  Row.Align := alBottom;
  Row.Height := Px(42);

  FList := TCheckListBox.Create(Self);
  FList.Parent := Side;
  FList.AlignWithMargins := True;
  FList.Margins.SetBounds(Px(8), Px(8), Px(4), 0);
  FList.Align := alClient;
  FList.Hint := SVittixDragColumns;
  FList.ShowHint := True;
  FList.OnClick := ListClick;
  FList.OnClickCheck := ListCheck;
  FList.OnKeyDown := ListKeyDown;
  FList.OnMouseDown := ListMouseDown;
  FList.OnDragOver := ListDragOver;
  FList.OnDragDrop := ListDragDrop;

  FUp := AddButton(Row, SVittixMoveUp, alLeft, MoveClick);
  FUp.Margins.Left := Px(8);
  FDown := AddButton(Row, SVittixMoveDown, alLeft, MoveClick);
end;

procedure TVittixDBGridColumnSettingsForm.BuildPreview;
var
  Box: TGroupBox;

  function Sample(ATop: Integer): TPanel;
  begin
    Result := TPanel.Create(Self);
    Result.Parent := Box;
    Result.BevelOuter := bvNone;
    Result.BorderWidth := Px(4);
    Result.StyleElements := []; // the chosen colors, whatever the VCL style
    Result.ParentBackground := False;
    Result.ParentFont := False;
    Result.SetBounds(Px(12), Px(ATop), Px(424), Px(32));
  end;

begin
  Box := TGroupBox.Create(Self);
  Box.Parent := Self;
  Box.Caption := ' ' + SVittixSetPreview + ' ';
  Box.AlignWithMargins := True;
  Box.Margins.SetBounds(Px(4), 0, Px(8), 0);
  Box.Align := alBottom;
  Box.Height := Px(130);
  FPreviewTitle := Sample(20);
  FPreviewCell := Sample(54);
  // The footer has no colors of its own to choose, so it follows the style.
  FPreviewTotal := Sample(88);
  FPreviewTotal.StyleElements := [seFont, seClient, seBorder];
  FPreviewTotal.BevelOuter := bvRaised;
  FPreviewTotal.Color := clBtnFace;
  FPreviewTotal.Alignment := taRightJustify;
end;

procedure TVittixDBGridColumnSettingsForm.BuildPages;
var
  Page: TTabSheet;
begin
  FPages := TPageControl.Create(Self);
  FPages.Parent := Self;
  FPages.AlignWithMargins := True;
  FPages.Margins.SetBounds(Px(4), Px(8), Px(8), Px(6));
  FPages.Align := alClient;

  Page := AddPage(SVittixTabColumn);
  FCaption := AddEdit(Page, SVittixSetCaption, 16);
  FWidth := AddEdit(Page, SVittixSetWidth, 50);
  FWidthSpin := AddSpin(FWidth, 0, 4000);
  FFreeze := AddCombo(Page, SVittixSetFreeze, 84,
    [SVittixFreezeNone, SVittixFreezeLeft, SVittixFreezeRight]);
  FFreeze.OnChange := FreezeChanged;
  FCellAlign := AddCombo(Page, SVittixSetCellAlignment, 118,
    [SVittixAlignDefault, SVittixAlignLeft, SVittixAlignCenter, SVittixAlignRight]);
  FTitleAlign := AddCombo(Page, SVittixSetTitleAlignment, 152,
    [SVittixAlignDefault, SVittixAlignLeft, SVittixAlignCenter, SVittixAlignRight]);
  FFormat := AddCombo(Page, SVittixSetDisplayFormat, 186, []);
  FFormat.Style := csDropDown;
  FBand := AddEdit(Page, SVittixSetHeaderBand, 220);
  FBand.Hint := SVittixSetHeaderBandHint;
  FBand.ShowHint := True;
  FWrap := AddCheck(Page, SVittixSetWordWrap, 12, 256, 420);

  Page := AddPage(SVittixTabAppearance);
  AddLook(FCells, Page, SVittixSetCells, 6);
  AddLook(FTitle, Page, SVittixSetTitle, 134);
  FCopyLook := AddButton(Page, SVittixCopyAppearance, alNone, CopyLookClick);
  FCopyLook.SetBounds(Px(8), Px(264), FCopyLook.Width, FCopyLook.Height);

  Page := AddPage(SVittixTabFooterExport);
  FTotal := AddCombo(Page, SVittixSetFooterTotal, 16, []);
  FTotalPrefix := AddEdit(Page, SVittixSetTotalPrefix, 50);
  FTotalSuffix := AddEdit(Page, SVittixSetTotalSuffix, 84);
  FTotalPrefix.Hint := SVittixSetTotalAffixHint;
  FTotalPrefix.ShowHint := True;
  FTotalSuffix.Hint := SVittixSetTotalAffixHint;
  FTotalSuffix.ShowHint := True;
  FExport := AddCheck(Page, SVittixSetIncludeExport, 12, 124, 420);
  FExportCaption := AddEdit(Page, SVittixSetExportCaption, 152);

  Page := AddPage(SVittixTabGrid);
  FFooter := AddCheck(Page, SVittixSetShowFooter, 12, 16, 420);
  FFilterRow := AddCheck(Page, SVittixSetFilterRow, 12, 44, 420);
  FBands := AddCheck(Page, SVittixSetBands, 12, 72, 420);
  FStripes := AddCheck(Page, SVittixSetStripes, 12, 100, 420);
  FStripeColor := AddColor(Page, SVittixSetStripeColor, 32, 126, False);
  FRowLines := AddEdit(Page, SVittixSetRowLines, 164);
  FRowLinesSpin := AddSpin(FRowLines, 1, 32);
  FFooter.OnClick := GridChanged;
  FFilterRow.OnClick := GridChanged;
  FBands.OnClick := GridChanged;
  FStripes.OnClick := GridChanged;
  FStripeColor.OnChange := GridChanged;
  FRowLines.OnChange := GridChanged;
end;

{ Model to controls }

function TVittixDBGridColumnSettingsForm.Current: TVittixColumnSetting;
begin
  Result := nil;
  if (FList.ItemIndex >= 0) and (FList.ItemIndex < FModel.Count) then
    Result := FModel[FList.ItemIndex];
end;

procedure TVittixDBGridColumnSettingsForm.FillList(AIndex: Integer);
var
  I: Integer;
begin
  FLoading := True;
  FList.Items.BeginUpdate;
  try
    FList.Items.Clear;
    for I := 0 to FModel.Count - 1 do
    begin
      FList.Items.Add(FModel[I].DisplayCaption);
      FList.Checked[I] := FModel[I].Values.Visible;
    end;
  finally
    FList.Items.EndUpdate;
  end;
  FList.ItemIndex := Min(AIndex, FModel.Count - 1);
  ShowColumn;
end;

procedure TVittixDBGridColumnSettingsForm.ShowLook(const ALook: TLook;
  const AFont, ADefaultFont: TVittixFontSpec; AColored: Boolean; AColor: TColor);
var
  Style: TFontStyle;
begin
  if ALook.FontName.Items.IndexOf(AFont.Name) < 0 then
    ALook.FontName.Items.Add(AFont.Name);
  ALook.FontName.ItemIndex := ALook.FontName.Items.IndexOf(AFont.Name);
  ALook.FontSize.Text := IntToStr(AFont.Size);
  for Style := Low(TFontStyle) to High(TFontStyle) do
    ALook.Styles[Style].Checked := Style in AFont.Style;
  ALook.TextColor.DefaultColorColor := ADefaultFont.Color;
  if AFont.Color = ADefaultFont.Color then ALook.TextColor.Selected := clDefault
  else ALook.TextColor.Selected := AFont.Color;
  if AColored then ALook.BackColor.Selected := AColor
  else ALook.BackColor.Selected := clDefault;
end;

procedure TVittixDBGridColumnSettingsForm.ShowColumn;
const
  NUMBER_FORMATS: array[0..4] of string = ('0', '0.00', '#,##0', '#,##0.00',
    '#,##0.00;(#,##0.00)');
  DATE_FORMATS: array[0..5] of string = ('ddddd', 'dd/mm/yyyy', 'mm/dd/yyyy',
    'yyyy-mm-dd', 'dd mmm yyyy', 'ddddd hh:nn');

  function AlignIndex(AValue: TVittixColumnStyleValue; AAlignment: TAlignment): Integer;
  begin
    if AValue in Current.Values.Style.Assigned then
      for Result := Low(ALIGN_ORDER) to High(ALIGN_ORDER) do
        if ALIGN_ORDER[Result] = AAlignment then Exit;
    Result := 0;
  end;

  procedure AddTotal(AType: TVittixAggregationType; const ACaption: string);
  begin
    FTotal.Items.AddObject(ACaption, TObject(NativeInt(AType)));
    if Current.Values.Aggregation = AType then
      FTotal.ItemIndex := FTotal.Items.Count - 1;
  end;

var
  Item: TVittixColumnSetting;
  Spec: TVittixFontSpec;
  Text: string;
begin
  Item := Current;
  FPages.Pages[0].Enabled := Item <> nil;
  FPages.Pages[1].Enabled := Item <> nil;
  FPages.Pages[2].Enabled := Item <> nil;
  FLoading := True;
  try
    if Item <> nil then
    begin
      FCaption.Text := Item.Values.Caption;
      FCaption.TextHint := Item.Defaults.Caption;
      FWidthSpin.Position := Item.Values.Width;
      if Item.Values.Width = 0 then FWidth.Text := '';
      FFreeze.ItemIndex := Ord(Item.Values.Freeze);
      FFreeze.Enabled := Item.Values.Visible;
      FCellAlign.ItemIndex := AlignIndex(vcsAlignment, Item.Values.Style.Alignment);
      FTitleAlign.ItemIndex := AlignIndex(vcsTitleAlignment,
        Item.Values.Style.TitleAlignment);
      FFormat.Items.Clear;
      if Item.IsNumeric then
        for Text in NUMBER_FORMATS do FFormat.Items.Add(Text)
      else
        for Text in DATE_FORMATS do FFormat.Items.Add(Text);
      FFormat.Text := Item.Values.DisplayFormat;
      FFormat.Enabled := Item.CanFormat;
      FBand.Text := Item.Values.HeaderBandPath;
      FWrap.Checked := Item.Values.WordWrap;

      Spec := Item.Defaults.Style.Font;
      if vcsFont in Item.Values.Style.Assigned then Spec := Item.Values.Style.Font;
      FCells.BackColor.DefaultColorColor := Item.Defaults.Style.Color;
      ShowLook(FCells, Spec, Item.Defaults.Style.Font,
        vcsColor in Item.Values.Style.Assigned, Item.Values.Style.Color);
      Spec := Item.Defaults.Style.TitleFont;
      if vcsTitleFont in Item.Values.Style.Assigned then
        Spec := Item.Values.Style.TitleFont;
      FTitle.BackColor.DefaultColorColor := Item.Defaults.Style.TitleColor;
      ShowLook(FTitle, Spec, Item.Defaults.Style.TitleFont,
        vcsTitleColor in Item.Values.Style.Assigned, Item.Values.Style.TitleColor);

      FTotal.Items.Clear;
      AddTotal(vatNone, SVittixNoTotal);
      AddTotal(vatCount, SVittixCount);
      // An unusual total set by the application stays selectable.
      if Item.IsNumeric or (Item.Values.Aggregation = vatSum) then
        AddTotal(vatSum, SVittixSum);
      if Item.IsNumeric or (Item.Values.Aggregation = vatAvg) then
        AddTotal(vatAvg, SVittixAverage);
      AddTotal(vatMin, SVittixMinimum);
      AddTotal(vatMax, SVittixMaximum);
      FTotal.Enabled := not Item.HasExpression;
      FTotalPrefix.Text := Item.Values.FooterPrefix;
      FTotalSuffix.Text := Item.Values.FooterSuffix;
      EnableTotalTexts;
      FExport.Checked := Item.Values.ExportInclude;
      FExportCaption.Text := Item.Values.ExportCaption;
      FExportCaption.TextHint := Item.DisplayCaption;
      FExportCaption.Enabled := Item.Values.ExportInclude;
    end;
  finally
    FLoading := False;
  end;
  UpdatePreview;
  UpdateButtons;
end;

procedure TVittixDBGridColumnSettingsForm.ShowGridValues;
begin
  FLoading := True;
  try
    FFooter.Checked := FModel.GridValues.FooterVisible;
    FFilterRow.Checked := FModel.GridValues.FilterRowVisible;
    FBands.Checked := FModel.GridValues.ColumnBandsVisible;
    FStripes.Checked := FModel.GridValues.AlternatingRowColors;
    FStripeColor.Selected := FModel.GridValues.AlternateRowColor;
    FStripeColor.Enabled := FStripes.Checked;
    FRowLinesSpin.Position := FModel.GridValues.DataRowLines;
  finally
    FLoading := False;
  end;
end;

procedure TVittixDBGridColumnSettingsForm.UpdatePreview;
var
  Item: TVittixColumnSetting;
  Style, Defaults: TVittixColumnStyle;

  procedure Show(APanel: TPanel; const AText: string; const AFont: TVittixFontSpec;
    AColor: TColor; AAlignment: TAlignment);
  begin
    AFont.AssignTo(APanel.Font, CurrentPPI);
    APanel.Color := AColor;
    APanel.Alignment := AAlignment;
    APanel.Caption := StringReplace(AText, '&', '&&', [rfReplaceAll]);
  end;

begin
  Item := Current;
  FPreviewTitle.Visible := Item <> nil;
  FPreviewCell.Visible := Item <> nil;
  FPreviewTotal.Visible := Item <> nil;
  if Item = nil then Exit;
  FPreviewTotal.Caption := StringReplace(FModel.SampleTotal(FList.ItemIndex),
    '&', '&&', [rfReplaceAll]);
  FPreviewTotal.Visible := FPreviewTotal.Caption <> '';
  Defaults := Item.Defaults.Style;
  Style := Item.Values.Style;
  if not (vcsFont in Style.Assigned) then Style.Font := Defaults.Font;
  if not (vcsColor in Style.Assigned) then Style.Color := Defaults.Color;
  if not (vcsAlignment in Style.Assigned) then Style.Alignment := Defaults.Alignment;
  if not (vcsTitleFont in Style.Assigned) then Style.TitleFont := Defaults.TitleFont;
  if not (vcsTitleColor in Style.Assigned) then Style.TitleColor := Defaults.TitleColor;
  if not (vcsTitleAlignment in Style.Assigned) then
    Style.TitleAlignment := Defaults.TitleAlignment;
  Show(FPreviewTitle, Item.DisplayCaption, Style.TitleFont, Style.TitleColor,
    Style.TitleAlignment);
  Show(FPreviewCell, FModel.SampleText(FList.ItemIndex), Style.Font, Style.Color,
    Style.Alignment);
end;

procedure TVittixDBGridColumnSettingsForm.UpdateButtons;
begin
  FUp.Enabled := FList.ItemIndex > 0;
  FDown.Enabled := (FList.ItemIndex >= 0) and (FList.ItemIndex < FModel.Count - 1);
  FReset.Enabled := Current <> nil;
  FResetAll.Enabled := FModel.Count > 0;
end;

{ Controls to model }

procedure TVittixDBGridColumnSettingsForm.ReadLook(const ALook: TLook;
  const ADefaultFont: TVittixFontSpec; out AFont: TVittixFontSpec;
  out AFontSet: Boolean; out AColor: TColor; out AColorSet: Boolean);
var
  Style: TFontStyle;
  Size: Integer;
begin
  AFont := ADefaultFont;
  if ALook.FontName.ItemIndex >= 0 then
    AFont.Name := ALook.FontName.Items[ALook.FontName.ItemIndex];
  // A size that is still being typed counts as the default one.
  if TryStrToInt(Trim(ALook.FontSize.Text), Size) and InRange(Size, 4, 72) then
    AFont.Size := Size;
  AFont.Style := [];
  for Style := Low(TFontStyle) to High(TFontStyle) do
    if ALook.Styles[Style].Checked then Include(AFont.Style, Style);
  if ALook.TextColor.Selected <> clDefault then
    AFont.Color := ALook.TextColor.Selected;
  AFontSet := AFont <> ADefaultFont;
  AColor := ALook.BackColor.Selected;
  AColorSet := AColor <> clDefault;
end;

procedure TVittixDBGridColumnSettingsForm.EnableTotalTexts;
var
  HasTotal: Boolean;
begin
  HasTotal := Current.HasExpression or (Current.Values.Aggregation <> vatNone);
  FTotalPrefix.Enabled := HasTotal;
  FTotalSuffix.Enabled := HasTotal;
end;

procedure TVittixDBGridColumnSettingsForm.ColumnChanged(Sender: TObject);
var
  Item: TVittixColumnSetting;
  Style: TVittixColumnStyle;
  FontSet, ColorSet: Boolean;
  Width: Integer;
begin
  Item := Current;
  if FLoading or (Item = nil) then Exit;
  Item.Values.Caption := FCaption.Text;
  if TryStrToInt(FWidth.Text, Width) and InRange(Width, 8, 4000) then
    Item.Values.Width := Width;
  Item.Values.DisplayFormat := FFormat.Text;
  Item.Values.HeaderBandPath := FBand.Text;
  Item.Values.WordWrap := FWrap.Checked;
  if FTotal.ItemIndex >= 0 then
    Item.Values.Aggregation := TVittixAggregationType(
      NativeInt(FTotal.Items.Objects[FTotal.ItemIndex]));
  Item.Values.FooterPrefix := FTotalPrefix.Text;
  Item.Values.FooterSuffix := FTotalSuffix.Text;
  EnableTotalTexts;
  Item.Values.ExportInclude := FExport.Checked;
  Item.Values.ExportCaption := FExportCaption.Text;
  FExportCaption.Enabled := FExport.Checked;

  Style := TVittixColumnStyle.Empty;
  if FCellAlign.ItemIndex > 0 then
  begin
    Style.Alignment := ALIGN_ORDER[FCellAlign.ItemIndex];
    Include(Style.Assigned, vcsAlignment);
  end;
  if FTitleAlign.ItemIndex > 0 then
  begin
    Style.TitleAlignment := ALIGN_ORDER[FTitleAlign.ItemIndex];
    Include(Style.Assigned, vcsTitleAlignment);
  end;
  ReadLook(FCells, Item.Defaults.Style.Font, Style.Font, FontSet, Style.Color, ColorSet);
  if FontSet then Include(Style.Assigned, vcsFont);
  if ColorSet then Include(Style.Assigned, vcsColor);
  ReadLook(FTitle, Item.Defaults.Style.TitleFont, Style.TitleFont, FontSet,
    Style.TitleColor, ColorSet);
  if FontSet then Include(Style.Assigned, vcsTitleFont);
  if ColorSet then Include(Style.Assigned, vcsTitleColor);
  Item.Values.Style := Style;

  if FList.Items[FList.ItemIndex] <> Item.DisplayCaption then
    FList.Items[FList.ItemIndex] := Item.DisplayCaption;
  UpdatePreview;
end;

procedure TVittixDBGridColumnSettingsForm.FreezeChanged(Sender: TObject);
begin
  if FLoading or (Current = nil) then Exit;
  FillList(FModel.SetFreeze(FList.ItemIndex, TVittixColumnFreeze(FFreeze.ItemIndex)));
end;

procedure TVittixDBGridColumnSettingsForm.GridChanged(Sender: TObject);
var
  Lines: Integer;
begin
  if FLoading then Exit;
  FModel.GridValues.FooterVisible := FFooter.Checked;
  FModel.GridValues.FilterRowVisible := FFilterRow.Checked;
  FModel.GridValues.ColumnBandsVisible := FBands.Checked;
  FModel.GridValues.AlternatingRowColors := FStripes.Checked;
  FModel.GridValues.AlternateRowColor := FStripeColor.Selected;
  FStripeColor.Enabled := FStripes.Checked;
  if TryStrToInt(FRowLines.Text, Lines) and InRange(Lines, 1, 32) then
    FModel.GridValues.DataRowLines := Lines;
end;

{ List }

procedure TVittixDBGridColumnSettingsForm.ListClick(Sender: TObject);
begin
  if not FLoading then ShowColumn;
end;

procedure TVittixDBGridColumnSettingsForm.ListCheck(Sender: TObject);
begin
  if FLoading or (Current = nil) then Exit;
  FillList(FModel.SetVisible(FList.ItemIndex, FList.Checked[FList.ItemIndex]));
end;

procedure TVittixDBGridColumnSettingsForm.ListKeyDown(Sender: TObject;
  var Key: Word; Shift: TShiftState);
begin
  if not (ssCtrl in Shift) or not (Key in [VK_UP, VK_DOWN]) then Exit;
  if Key = VK_UP then MoveClick(FUp) else MoveClick(FDown);
  Key := 0;
end;

procedure TVittixDBGridColumnSettingsForm.ListMouseDown(Sender: TObject;
  Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
  if Button <> mbLeft then Exit;
  FDragIndex := FList.ItemAtPos(Point(X, Y), True);
  if FDragIndex >= 0 then FList.BeginDrag(False, 5);
end;

procedure TVittixDBGridColumnSettingsForm.ListDragOver(Sender, Source: TObject;
  X, Y: Integer; State: TDragState; var Accept: Boolean);
begin
  Accept := Source = FList;
end;

procedure TVittixDBGridColumnSettingsForm.ListDragDrop(Sender, Source: TObject;
  X, Y: Integer);
var
  Target: Integer;
begin
  Target := FList.ItemAtPos(Point(X, Y), True);
  if Target < 0 then Target := FModel.Count - 1;
  if FModel.MoveItem(FDragIndex, Target) then FillList(Target);
  FDragIndex := -1;
end;

procedure TVittixDBGridColumnSettingsForm.MoveClick(Sender: TObject);
var
  Target: Integer;
begin
  Target := FList.ItemIndex + 1;
  if Sender = FUp then Target := FList.ItemIndex - 1;
  if FModel.MoveItem(FList.ItemIndex, Target) then FillList(Target);
end;

{ Buttons }

procedure TVittixDBGridColumnSettingsForm.CopyLookClick(Sender: TObject);
begin
  if Current = nil then Exit;
  FModel.CopyAppearance(FList.ItemIndex);
  ShowColumn;
end;

procedure TVittixDBGridColumnSettingsForm.ResetClick(Sender: TObject);
begin
  if Current = nil then Exit;
  FModel.ResetFormatting(FList.ItemIndex);
  FillList(FList.ItemIndex);
end;

procedure TVittixDBGridColumnSettingsForm.ResetAllClick(Sender: TObject);
var
  I: Integer;
begin
  for I := 0 to FModel.Count - 1 do FModel.ResetFormatting(I);
  FillList(FList.ItemIndex);
end;

function TVittixDBGridColumnSettingsForm.TryApply: Boolean;
var
  Error: string;
  Bad: Integer;
begin
  Error := FModel.ErrorText(Bad);
  Result := Error = '';
  if not Result then
  begin
    if Bad >= 0 then
    begin
      FList.ItemIndex := Bad;
      ShowColumn;
      FPages.ActivePageIndex := 0;
      ActiveControl := FBand;
    end;
    MessageDlg(Error, mtWarning, [mbOK], 0);
    Exit;
  end;
  FModel.Apply;
  FApplied := True;
end;

procedure TVittixDBGridColumnSettingsForm.ApplyClick(Sender: TObject);
begin
  if not TryApply then Exit;
  ShowGridValues;
  FillList(FList.ItemIndex);
end;

procedure TVittixDBGridColumnSettingsForm.OKClick(Sender: TObject);
begin
  if TryApply then ModalResult := mrOk;
end;

end.
