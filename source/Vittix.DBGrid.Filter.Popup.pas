unit Vittix.DBGrid.Filter.Popup;

interface

uses
  System.Classes,
  System.SysUtils,
  System.Generics.Collections,
  Data.DB,
  Vcl.Forms,
  Vcl.Controls,
  Vcl.StdCtrls,
  Vcl.CheckLst,
  Vcl.ExtCtrls,
  Vcl.DBGrids,
  Vcl.Menus,
  Winapi.Windows,
  Vcl.Graphics,
  Winapi.Messages,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Filter.Engine,
  Vittix.DBGrid.Diagnostics;

type
  /// One value in the checklist view.
  TVittixFilterListEntry = record
    Text: string; // display text; '' is blank
    Checked: Boolean;
  end;

  /// <summary>
  /// Popup dialog for editing a column filter
  /// </summary>
  TVittixDBGridFilterPopup = class(TForm)
  private
    FRecentCombo: TComboBox;
    FOperatorCombo: TComboBox;
    FButtonPanel: TPanel;
    FBtnOK: TButton;
    FBtnClear: TButton;
    FBtnClearHistory: TButton;
    FBtnSaved: TButton;
    FSavedMenu: TPopupMenu;
    FBtnCancel: TButton;
    FLabelTitle: TLabel;
    FValidationLabel: TLabel;
    FUseDistinctValuesOnly: Boolean;
    FSavedNames: TArray<string>; // indexed by the Saved menu items' Tag

    // Distinct values as displayed and as stored (AsString). Which one the
    // value list offers depends on how the engine reads the operand.
    FShownValues: TStringList;
    FRawValues: TStringList;
    FValueFieldType: TFieldType;
    FListsRawValues: Boolean;
    FValuesLoaded: Boolean;

    // Checklist view. Ticks live in FEntries, so searching keeps them.
    FListMode, FListLoaded, FListIncomplete, FListBlocked: Boolean;
    // True: write the unticked values (new values show); False: the ticked.
    FExclude: Boolean;
    FEntries: TList<TVittixFilterListEntry>;
    FShownEntries: TList<Integer>;
    FListPanel: TPanel;
    FSearchEdit: TEdit;
    FCheckList: TCheckListBox;
    FCountLabel: TLabel;
    FBtnView: TButton;

    FColumnInfo: TVittixDBGridColumnInfo;
    FOriginalText: string;
    // Per-instance persistence settings resolved from the owning grid.
    // Class vars below remain only as process-wide fallback defaults so that
    // popups created without a TVittixDBGrid owner keep working.
    FRootPath: string;
    FHistoryFileName: string;
    // Scoped history key prevents two grids sharing history for
    // same-named fields. Key is "OwnerClassName.FieldName".
    FHistoryKey: string;
    FOperatorHistoryKey: string;

    procedure BtnClearClick(Sender: TObject);
    procedure BtnClearHistoryClick(Sender: TObject);
    procedure BtnSavedClick(Sender: TObject);
    procedure BuildSavedMenu;
    procedure ApplySavedSet(Sender: TObject);
    procedure SaveCurrentAsClick(Sender: TObject);
    procedure ManageClick(Sender: TObject);
    procedure ApplyChanges;
    procedure SplitHistoryEntry;
    procedure ApplySavedTextToControls(const AText: string);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure ComboChange(Sender: TObject);
    procedure LoadDistinctValues;
    function OperandIsTyped: Boolean;
    procedure RefreshValueList;
    procedure OperatorChange(Sender: TObject);
    procedure CreateListControls;
    procedure ShowView(AList: Boolean);
    procedure BtnViewClick(Sender: TObject);
    procedure LoadOperatorValues;
    procedure LoadListValues;
    procedure RebuildShownList;
    procedure SyncListChecks;
    procedure SearchChange(Sender: TObject);
    procedure CheckListClick(Sender: TObject);
    procedure SetShownChecked(AChecked: Boolean);
    function AllShownChecked: Boolean;
    function TryBuildSelection(out AText: string): Boolean;
    function UpdateListState: Boolean;
    function ValidateInput: Boolean;
    function GetOperatorPrefix: string;
    function OperatorIndexFromPrefix(const Prefix: string): Integer;
    function GetOperatorIndex: Integer;
    function GetFilterText: string;
    procedure SetFilterText(const Value: string);
    function NormalizeDisplayFilterText(const Value: string): string;
    procedure LoadPersistedHistory;
    function GetHistoryPath: string;
  public
    // Process-wide fallbacks used only when the popup owner is not a
    // TVittixDBGrid with its own persistence settings.
    class var HistoryFileName: string;
    class var RootPath: string;
    OnValidateFilterInput: TFilterValidationEvent;

    constructor CreatePopup(
      AOwner: TComponent;
      AColumnInfo: TVittixDBGridColumnInfo
    ); reintroduce;
    destructor Destroy; override;

    /// <summary>Opens a filter editor for AColumnInfo. Applies the filter
    /// on OK and returns True; returns False on cancel or nil metadata.
    /// AOnValidate can reject the entered filter.</summary>
    class function Execute(
      AOwner: TComponent;
      AColumnInfo: TVittixDBGridColumnInfo;
      AOnValidate: TFilterValidationEvent = nil
    ): Boolean;
    procedure PersistHistory;
    procedure ClearHistory;
    function ValidateCurrentInput: Boolean;
    procedure CommitCurrentValue;
    procedure ExecuteClearHistoryShortcut;
    function GetButtonShortcutSummaryText: string;

    // Checklist view. Indexes address the shown values, in list order.
    function ListValueCount: Integer;
    function ListValueCaption(AIndex: Integer): string;
    function ListValueChecked(AIndex: Integer): Boolean;
    procedure SetListValueChecked(AIndex: Integer; AChecked: Boolean);
    procedure SetListSearch(const AText: string);
    procedure ToggleSelectAll;

    property ListMode: Boolean read FListMode;
    /// <summary>True when the list may lack some of the column's values.
    /// </summary>
    property ListIncomplete: Boolean read FListIncomplete;
    property OperatorIndex: Integer read GetOperatorIndex;
    property FilterText: string read GetFilterText write SetFilterText;
    property UseDistinctValuesOnly: Boolean read FUseDistinctValuesOnly write FUseDistinctValuesOnly;
  end;

implementation

uses
  System.IOUtils,
  System.IniFiles,
  System.Math,
  System.StrUtils,
  Vittix.DBGrid.Strings, Vittix.DBGrid.Paging.GlobalScroll,
  Vittix.DBGrid.Provider,
  Vcl.Dialogs,
  Vittix.DBGrid,
  Vittix.DBGrid.Controller,
  Vittix.DBGrid.FilterSets.Dialog,
  Vittix.DBGrid.Styles;

var
  GFilterHistory: TObjectDictionary<string, TStringList>;
const
  OperatorViewHeight = 140;
  ListViewHeight = 400;

{ TVittixDBGridFilterPopup }

// Forward declaration: CreatePopup enables/disables the Saved button before
// the helper's body appears further down.
function PopupOwnerController(
  APopup: TVittixDBGridFilterPopup): TVittixDBGridController; forward;

// Splits a stored filter text into operator selection + value text, applying
// both to the combo controls. Used for the column's active filter and for
// restoring persisted history so both paths stay consistent. The shared
// operator table performs the split exactly the way the engine parses it.
procedure TVittixDBGridFilterPopup.ApplySavedTextToControls(const AText: string);
var
  OperatorIndex: Integer;
  Value: string;
begin
  // A list filter belongs to the checklist view, not the operator editors.
  if (AText = '') or VittixFilterIsListText(AText) then
  begin
    FRecentCombo.Text := '';
    Exit;
  end;

  if VittixFilterTryParseOperatorText(AText, OperatorIndex, Value) then
  begin
    FOperatorCombo.ItemIndex := OperatorIndex;
    FRecentCombo.Text := Value;
  end
  else
    // Plain contains value; the combo never shows a raw operator prefix.
    FRecentCombo.Text := AText;
end;

constructor TVittixDBGridFilterPopup.CreatePopup(
  AOwner: TComponent;
  AColumnInfo: TVittixDBGridColumnInfo);
var
  LHistory: TStringList;
  I: Integer;
  ListFilter, ListAvailable: Boolean;
begin
  inherited CreateNew(AOwner);

  if not Assigned(AColumnInfo) then
    raise Exception.Create('ColumnInfo parameter cannot be nil');

  FColumnInfo := AColumnInfo;
  FOriginalText := '';
  FUseDistinctValuesOnly := False;
  FShownValues := TStringList.Create;
  FRawValues := TStringList.Create;
  FValueFieldType := ftUnknown;
  FEntries := TList<TVittixFilterListEntry>.Create;
  FShownEntries := TList<Integer>.Create;

  // Per-grid persistence settings: the controller passes the grid as owner,
  // so resolve root path / history file from the grid itself instead of the
  // process-wide class vars (two grids must not overwrite each other).
  if AOwner is TVittixDBGrid then
  begin
    FRootPath := TVittixDBGrid(AOwner).PersistenceRootPath;
    FHistoryFileName := TVittixDBGrid(AOwner).FilterHistoryFileName;
  end;

  // Build a scoped history key using the owner's class name so that
  // two grids on the same form don't share filter history for the same field.
  if Assigned(AOwner) then
    FHistoryKey := AOwner.ClassName + '.' + AColumnInfo.FieldName
  else
    FHistoryKey := AColumnInfo.FieldName;
  FOperatorHistoryKey := FHistoryKey + '.operator';

  // Dialog Setup
  Caption := SVittixFilterColumn;
  BorderStyle := bsDialog;
  Position := poScreenCenter;
  // Widened for the Saved filters button; the button panel packs its
  // left- and right-aligned buttons from both ends.
  ClientWidth := 460;
  ClientHeight := 140;
  KeyPreview := True; // Enable ESC/ENTER handling at form level
  OnKeyDown := FormKeyDown;

  // Title Label
  FLabelTitle := TLabel.Create(Self);
  FLabelTitle.Parent := Self;
  FLabelTitle.Align := alTop;
  FLabelTitle.AlignWithMargins := True;
  FLabelTitle.Margins.SetBounds(12, 12, 12, 0);
  FLabelTitle.Caption := Format(SVittixFilterFor, [AColumnInfo.FieldName]);
  FLabelTitle.Font.Style := [fsBold];

  // Button Panel (Bottom)
  FButtonPanel := TPanel.Create(Self);
  FButtonPanel.Parent := Self;
  FButtonPanel.Align := alBottom;
  FButtonPanel.Height := 48;
  FButtonPanel.BevelOuter := bvNone;
  if TVittixStylePalette.IsCustomStyleActive(Self) then
    // A custom style paints the panel surface itself; the hard-coded face
    // color would punch a classic-gray hole into the styled dialog.
    FButtonPanel.ParentBackground := True
  else
  begin
    FButtonPanel.ParentBackground := False;
    FButtonPanel.Color := clBtnFace;
  end;

  // Buttons
  FBtnCancel := TButton.Create(Self);
  FBtnCancel.Parent := FButtonPanel;
  FBtnCancel.Caption := SVittixCancel;
  FBtnCancel.ModalResult := mrCancel;
  FBtnCancel.Align := alRight;
  FBtnCancel.AlignWithMargins := True;
  FBtnCancel.Margins.SetBounds(4, 8, 8, 8);
  FBtnCancel.Width := 80;

  FBtnOK := TButton.Create(Self);
  FBtnOK.Parent := FButtonPanel;
  FBtnOK.Caption := SVittixOK;
  FBtnOK.ModalResult := mrOk;
  FBtnOK.Align := alRight;
  FBtnOK.AlignWithMargins := True;
  FBtnOK.Margins.SetBounds(4, 8, 4, 8);
  FBtnOK.Width := 80;
  FBtnOK.Default := True;

  FBtnClear := TButton.Create(Self);
  FBtnClear.Parent := FButtonPanel;
  FBtnClear.Caption := SVittixClearFilter;
  FBtnClear.Align := alLeft;
  FBtnClear.AlignWithMargins := True;
  FBtnClear.Margins.SetBounds(8, 8, 4, 8);
  FBtnClear.Width := 90;
  FBtnClear.OnClick := BtnClearClick;

  FBtnClearHistory := TButton.Create(Self);
  FBtnClearHistory.Parent := FButtonPanel;
  FBtnClearHistory.Caption := SVittixClearHistory;
  FBtnClearHistory.Align := alLeft;
  FBtnClearHistory.AlignWithMargins := True;
  FBtnClearHistory.Margins.SetBounds(4, 8, 4, 8);
  FBtnClearHistory.Width := 100;
  FBtnClearHistory.OnClick := BtnClearHistoryClick;

  // Saved filters button: opens the set menu (apply / save as / manage).
  // Disabled when the owner is not a Vittix grid with a controller.
  FBtnSaved := TButton.Create(Self);
  FBtnSaved.Parent := FButtonPanel;
  FBtnSaved.Caption := SVittixSaved;
  FBtnSaved.Align := alLeft;
  FBtnSaved.AlignWithMargins := True;
  FBtnSaved.Margins.SetBounds(4, 8, 4, 8);
  FBtnSaved.Width := 84;
  FBtnSaved.OnClick := BtnSavedClick;
  // Enabled only when the owner is a Vittix grid with a controller.
  FBtnSaved.Enabled := Assigned(PopupOwnerController(Self));

  FSavedMenu := TPopupMenu.Create(Self);
  // Filter names are shown as they are, without generated shortcut letters.
  FSavedMenu.AutoHotkeys := maManual;

  // Validation Label
  FValidationLabel := TLabel.Create(Self);
  FValidationLabel.Parent := Self;
  FValidationLabel.Align := alBottom;
  FValidationLabel.AlignWithMargins := True;
  FValidationLabel.Margins.SetBounds(12, 2, 12, 2);
  // Resolved through the style service so styled apps get a readable red
  // variant; without a custom style this is plain clRed as before.
  FValidationLabel.Font.Color := TVittixStylePalette.ErrorColor(Self);
  FValidationLabel.Font.Style := [fsBold];
  FValidationLabel.Height := 20;
  FValidationLabel.Visible := False;

  // Recent Combo Box
  FRecentCombo := TComboBox.Create(Self);
  FRecentCombo.Parent := Self;
  FRecentCombo.Align := alTop;
  FRecentCombo.AlignWithMargins := True;
  FRecentCombo.Margins.SetBounds(12, 6, 12, 0);
  FRecentCombo.Style := csDropDown;

  FOperatorCombo := TComboBox.Create(Self);
  FOperatorCombo.Parent := Self;
  FOperatorCombo.Align := alTop;
  FOperatorCombo.AlignWithMargins := True;
  FOperatorCombo.Margins.SetBounds(12, 6, 12, 0);
  FOperatorCombo.Style := csDropDownList;
  // Combo items come from the shared operator table; its index order is the
  // persistence contract (stored OperatorIndex values).
  // The list operators stay at the end of the table and are not offered.
  for I := 0 to VittixFilterOperatorCount - 1 do
    if not (VittixFilterOperatorDefinition(I).Mode in [vfmInList, vfmNotInList]) then
      FOperatorCombo.Items.Add(VittixFilterOperatorDefinition(I).DisplayName);
  FOperatorCombo.ItemIndex := 0;
  
  // Load existing filter
  FOriginalText := Trim(FColumnInfo.FilterText);
  ApplySavedTextToControls(FOriginalText);

  // Feature: an "empty" filter reloads as the distinct-list display label
  // so the combo shows what the user originally picked.
  if (FOperatorCombo.ItemIndex = OperatorIndexFromPrefix('empty')) and
     (Trim(FRecentCombo.Text) = '') then
    FRecentCombo.Text := SVittixBlankValue;

  if GFilterHistory.TryGetValue(FHistoryKey, LHistory) then
    FRecentCombo.Items.Assign(LHistory);

  // A column already holding a list opens as a list whatever the style; one
  // holding an operator filter opens in the operator editors.
  ListFilter := VittixFilterIsListText(FOriginalText);
  ListAvailable := ListFilter or ((AOwner is TVittixDBGrid) and
    (TVittixDBGrid(AOwner).FilterPopupStyle = vfpChecklist));
  if ListAvailable then
    CreateListControls;

  if ListAvailable and (ListFilter or (FOriginalText = '')) then
    ShowView(True)
  else
  begin
    // Persisted-history suggestions (INI, per-grid file) may only pre-fill the
    // dialog when the column has no active filter. In-memory operator memory
    // is deliberately NOT consulted: its key is owner-class based, so it leaks
    // between grids and sessions with the same field name.
    LoadOperatorValues;
    if FOriginalText = '' then
      LoadPersistedHistory;
    // Persisted history may have changed the operator after the scan.
    RefreshValueList;
    if ListAvailable then
      ShowView(False);
  end;

  if not FListMode then
  begin
    // Select all text so user can type to replace immediately
    FRecentCombo.SelectAll;
    ActiveControl := FRecentCombo;
  end;
  FRecentCombo.OnChange := ComboChange;
  FOperatorCombo.OnChange := OperatorChange;
end;

destructor TVittixDBGridFilterPopup.Destroy;
begin
  FShownValues.Free;
  FRawValues.Free;
  FEntries.Free;
  FShownEntries.Free;
  inherited;
end;

// True when the engine parses the operand for this field and operator, so the
// value must be in its parseable form. Otherwise the engine compares it with
// the field's display text.
function TVittixDBGridFilterPopup.OperandIsTyped: Boolean;
const
  DateTypes = [ftDate, ftTime, ftDateTime, ftTimeStamp];
  NumericTypes = [ftShortint, ftByte, ftSmallint, ftWord, ftInteger,
    ftLongWord, ftLargeint, ftAutoInc, ftSingle, ftFloat, ftExtended,
    ftCurrency, ftBCD, ftFMTBcd];
begin
  case VittixFilterOperatorDefinition(FOperatorCombo.ItemIndex).Mode of
    vfmGreaterThan, vfmGreaterOrEqual, vfmLessThan, vfmLessOrEqual,
    vfmBetween, vfmNotBetween:
      Result := FValueFieldType in DateTypes + NumericTypes;
    vfmEquals, vfmNotEquals:
      Result := FValueFieldType in DateTypes;
  else
    Result := False;
  end;
end;

// Swaps the listed values when the operator changes how they are read,
// keeping the history entries and whatever the user has typed.
procedure TVittixDBGridFilterPopup.RefreshValueList;
var
  Typed: Boolean;
  Text: string;
  History: TStringList;
begin
  Typed := OperandIsTyped;
  if Typed = FListsRawValues then
    Exit;
  FListsRawValues := Typed;

  Text := FRecentCombo.Text;
  FRecentCombo.Items.BeginUpdate;
  try
    FRecentCombo.Items.Clear;
    if GFilterHistory.TryGetValue(FHistoryKey, History) then
      FRecentCombo.Items.Assign(History);
    if Typed then
      FRecentCombo.Items.AddStrings(FRawValues)
    else
      FRecentCombo.Items.AddStrings(FShownValues);
  finally
    FRecentCombo.Items.EndUpdate;
  end;
  FRecentCombo.Text := Text;
end;

procedure TVittixDBGridFilterPopup.OperatorChange(Sender: TObject);
begin
  RefreshValueList;
  ValidateInput;
end;

function TVittixDBGridFilterPopup.NormalizeDisplayFilterText(
  const Value: string): string;
begin
  if SameText(Trim(Value), 'empty') then
    Exit(SVittixBlankValue);
  Result := Value;
end;

procedure TVittixDBGridFilterPopup.PersistHistory;
begin
  ApplyChanges;
end;

function TVittixDBGridFilterPopup.ValidateCurrentInput: Boolean;
begin
  Result := ValidateInput;
end;

procedure TVittixDBGridFilterPopup.ClearHistory;
var
  LHistory: TStringList;
begin
  if GFilterHistory.TryGetValue(FHistoryKey, LHistory) then
    LHistory.Clear;
  if GFilterHistory.TryGetValue(FOperatorHistoryKey, LHistory) then
    LHistory.Clear;

  if FileExists(GetHistoryPath) then
    TFile.Delete(GetHistoryPath);

  FRecentCombo.Text := '';
  FOperatorCombo.ItemIndex := 0;
  RefreshValueList;
  ValidateInput;
end;

procedure TVittixDBGridFilterPopup.LoadPersistedHistory;
var
  Ini: TIniFile;
  FileName: string;
  SavedText: string;
  SavedOperator: Integer;
begin
  FileName := GetHistoryPath;
  if (FileName = '') or not FileExists(FileName) then
    Exit;

  Ini := TIniFile.Create(FileName);
  try
    SavedText := Ini.ReadString(FHistoryKey, 'LastFilter', '');

    if SavedText <> '' then
      // Restore through the same operator/value split used for active
      // filters so the combo never shows a raw operator prefix.
      ApplySavedTextToControls(NormalizeDisplayFilterText(SavedText))
    else
    begin
      // Operator-only memory (cleared text, remembered mode)
      SavedOperator := Ini.ReadInteger(FHistoryKey, 'OperatorIndex', FOperatorCombo.ItemIndex);
      if SavedOperator < 0 then
        SavedOperator := 0;
      if SavedOperator > FOperatorCombo.Items.Count - 1 then
        SavedOperator := FOperatorCombo.Items.Count - 1;
      FOperatorCombo.ItemIndex := SavedOperator;
    end;
  finally
    Ini.Free;
  end;
end;

function TVittixDBGridFilterPopup.GetHistoryPath: string;
begin
  // Resolution order: per-instance settings (from the owning grid) override
  // the process-wide class-var fallbacks.
  if FHistoryFileName <> '' then
    Exit(FHistoryFileName);
  if FRootPath <> '' then
    Exit(TPath.Combine(FRootPath, 'filter.ini'));
  if HistoryFileName <> '' then
    Exit(HistoryFileName);
  if RootPath <> '' then
    Exit(TPath.Combine(RootPath, 'filter.ini'));
  Result := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0))) + 'VittixDBGridFilterHistory.ini';
end;

procedure TVittixDBGridFilterPopup.FormKeyDown(
  Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  if Key = VK_ESCAPE then
  begin
    ModalResult := mrCancel;
    Key := 0;
  end;
  // Enter must not close the dialog on input the OK button would refuse.
  if (Key = VK_RETURN) and not FListMode then
    SplitHistoryEntry;
  if (Key = VK_RETURN) and
     ((FListMode and not FBtnOK.Enabled) or not ValidateInput) then
    Key := 0;
  if Key = VK_RETURN then
  begin
    ApplyChanges;
    ModalResult := mrOk;
    Key := 0;
  end;
  if (Key = Ord('H')) and (ssCtrl in Shift) and (ssShift in Shift) then
  begin
    ExecuteClearHistoryShortcut;
    Key := 0;
  end;
end;

procedure TVittixDBGridFilterPopup.BtnClearClick(Sender: TObject);
begin
  if FListMode then
  begin
    FSearchEdit.Text := '';
    SetShownChecked(True);
    FExclude := True;
  end
  else
    FRecentCombo.Text := '';
  ApplyChanges;
  ModalResult := mrOk;
end;

procedure TVittixDBGridFilterPopup.CommitCurrentValue;
begin
  ApplyChanges;
end;

procedure TVittixDBGridFilterPopup.ExecuteClearHistoryShortcut;
begin
  ClearHistory;
end;

function TVittixDBGridFilterPopup.GetButtonShortcutSummaryText: string;
begin
  Result := 'Clear Filter=none;Clear History=Ctrl+Shift+H';
end;

procedure TVittixDBGridFilterPopup.BtnClearHistoryClick(Sender: TObject);
begin
  ClearHistory;
end;

procedure TVittixDBGridFilterPopup.ComboChange(Sender: TObject);
begin
  ValidateInput;
end;

function TVittixDBGridFilterPopup.GetOperatorPrefix: string;
begin
  if (FOperatorCombo.ItemIndex >= 0) and
     (FOperatorCombo.ItemIndex < VittixFilterOperatorCount) then
    Result := VittixFilterOperatorDefinition(FOperatorCombo.ItemIndex).Prefix
  else
    Result := '';
end;

function TVittixDBGridFilterPopup.OperatorIndexFromPrefix(
  const Prefix: string): Integer;
begin
  Result := VittixFilterOperatorIndexByPrefix(Prefix);
end;

function TVittixDBGridFilterPopup.GetOperatorIndex: Integer;
begin
  Result := FOperatorCombo.ItemIndex;
end;

function TVittixDBGridFilterPopup.GetFilterText: string;
begin
  Result := FRecentCombo.Text;
end;

procedure TVittixDBGridFilterPopup.SetFilterText(const Value: string);
begin
  FRecentCombo.Text := Value;
end;

procedure TVittixDBGridFilterPopup.LoadDistinctValues;
var
  Grid: TDBGrid;
  DataSet: TDataSet;
  Field: TField;
  Seen: array[Boolean] of TDictionary<string, Byte>;
  Bookmark: TBookmark;
  Shown: string;
  HasBlank: Boolean;
  RowsVisited: Integer;

  procedure AddDistinct(Raw: Boolean; Values: TStringList; const Value: string);
  var
    Key: string;
  begin
    Key := AnsiUpperCase(Value);
    if (Value = '') or Seen[Raw].ContainsKey(Key) then
      Exit;
    Seen[Raw].Add(Key, 0);
    Values.Add(Value);
  end;

begin
  if not (Owner is TDBGrid) then
    Exit;

  Grid := TDBGrid(Owner);
  if not Assigned(Grid.DataSource) then
    Exit;

  DataSet := Grid.DataSource.DataSet;
  if not Assigned(DataSet) or not DataSet.Active or
     (DataSet.State in dsEditModes) then
    Exit;

  Field := DataSet.FindField(FColumnInfo.FieldName);
  if not Assigned(Field) then
    Exit;
  FValueFieldType := Field.DataType;

  TVittixDBGridDiagnostics.Inc(vdcDistinctValueScanCalls);
  RowsVisited := 0;

  Seen[False] := nil;
  Seen[True] := nil;
  try
    Seen[False] := TDictionary<string, Byte>.Create;
    Seen[True] := TDictionary<string, Byte>.Create;
    HasBlank := False;

    Bookmark := nil;
    if not DataSet.IsEmpty then
      Bookmark := DataSet.GetBookmark;
    DataSet.DisableControls;
    try
      DataSet.First;
      while not DataSet.Eof do
      begin
        Inc(RowsVisited);
        if Field.IsNull then
          HasBlank := True
        else
        begin
          // The same text the engine matches against.
          if Field.DataType in [ftMemo, ftWideMemo, ftFmtMemo] then
            Shown := Trim(Field.AsString)
          else
            Shown := Trim(Field.DisplayText);
          if Shown = '' then
            HasBlank := True
          else
          begin
            AddDistinct(False, FShownValues, Shown);
            AddDistinct(True, FRawValues, Trim(Field.AsString));
          end;
        end;
        DataSet.Next;
      end;
    finally
      try
        if Bookmark <> nil then
        begin
          try
            if DataSet.BookmarkValid(Bookmark) then
              DataSet.GotoBookmark(Bookmark);
          finally
            DataSet.FreeBookmark(Bookmark);
          end;
        end;
      finally
        DataSet.EnableControls;
      end;
    end;

    FShownValues.Sort;
    FRawValues.Sort;
    if HasBlank then
    begin
      FShownValues.Insert(0, SVittixBlankValue);
      FRawValues.Insert(0, SVittixBlankValue);
    end;
    FListsRawValues := OperandIsTyped;
    if FListsRawValues then
      FRecentCombo.Items.AddStrings(FRawValues)
    else
      FRecentCombo.Items.AddStrings(FShownValues);
  finally
    TVittixDBGridDiagnostics.Inc(vdcDistinctValueRowsVisited, RowsVisited);
    Seen[False].Free;
    Seen[True].Free;
  end;
end;

function TVittixDBGridFilterPopup.ValidateInput: Boolean;
var
  IsValid: Boolean;
  ErrMsg: string;
  I: Integer;
  Found: Boolean;
begin
  if FListMode then
    Exit(UpdateListState);

  IsValid := True;
  ErrMsg := '';

  if Assigned(OnValidateFilterInput) then
  begin
    OnValidateFilterInput(
      Self,
      FColumnInfo.FieldName,
      FRecentCombo.Text,
      IsValid,
      ErrMsg
    );
  end;

  if IsValid and FUseDistinctValuesOnly and (Trim(FRecentCombo.Text) <> '') and
    not VittixFilterOperatorDefinition(FOperatorCombo.ItemIndex).IsWordOperator then
  begin
    if SameText(Trim(FRecentCombo.Text), SVittixBlankValue) then
    begin
      FOperatorCombo.ItemIndex := OperatorIndexFromPrefix('empty');
      Exit(True);
    end;
    Found := False;
    for I := 0 to FRecentCombo.Items.Count - 1 do
      if SameText(FRecentCombo.Items[I], FRecentCombo.Text) then
      begin
        Found := True;
        Break;
      end;
    if not Found then
    begin
      IsValid := False;
      ErrMsg := SVittixValueNotListed;
    end;
  end;

  if IsValid then
  begin
    FValidationLabel.Visible := False;
    FBtnOK.Enabled := True;
  end
  else
  begin
    FValidationLabel.Caption := ErrMsg;
    FValidationLabel.Visible := True;
    FBtnOK.Enabled := False;
  end;

  Result := IsValid;
end;

procedure TVittixDBGridFilterPopup.SplitHistoryEntry;
var
  LHistory: TStringList;
  OperatorIndex: Integer;
  Value: string;
begin
  // History entries are complete filters, operator included. A chosen one
  // sets both editors; otherwise the operator would be added a second time.
  if FListMode or
     not GFilterHistory.TryGetValue(FHistoryKey, LHistory) or
     (LHistory.IndexOf(Trim(FRecentCombo.Text)) < 0) or
     not VittixFilterTryParseOperatorText(FRecentCombo.Text, OperatorIndex, Value) then
    Exit;
  ApplySavedTextToControls(Trim(FRecentCombo.Text));
  RefreshValueList;
end;

procedure TVittixDBGridFilterPopup.ApplyChanges;
var
  NewText: string;
  LHistory: TStringList;
  Idx: Integer;
begin
  if not Assigned(FColumnInfo) then Exit;

  if FListMode then
  begin
    // Blocked lists can still be cleared; history never stores lists.
    if not TryBuildSelection(NewText) then Exit;
    if (NewText <> '') and not UpdateListState then Exit;
    if NewText = FOriginalText then Exit;
    FColumnInfo.FilterText := NewText;
    FColumnInfo.HasFilter := NewText <> '';
    FOriginalText := NewText;
    Exit;
  end;

  SplitHistoryEntry;

  // Only apply if valid
  if not ValidateInput then Exit;

  // The "(Blank)" entry stands for rows with no text, NULL included. No
  // operator compares that way, so it is stored as a list; the history never
  // stores lists.
  if not VittixFilterOperatorDefinition(FOperatorCombo.ItemIndex).IsWordOperator and
     SameText(Trim(FRecentCombo.Text), SVittixBlankValue) and
     (FRecentCombo.Items.IndexOf(SVittixBlankValue) >= 0) then
  begin
    NewText := VittixFilterBuildListText(nil, True,
      VittixFilterOperatorDefinition(FOperatorCombo.ItemIndex).Mode in
        [vfmNotEquals, vfmDoesNotContain]);
    FColumnInfo.FilterText := NewText;
    FColumnInfo.HasFilter := True;
    FOriginalText := NewText;
    Exit;
  end;

  // Word operators (null/empty family) carry no value; everything else is
  // prefix + typed text.
  if VittixFilterOperatorDefinition(FOperatorCombo.ItemIndex).IsWordOperator then
    NewText := GetOperatorPrefix
  else
    NewText := GetOperatorPrefix + Trim(FRecentCombo.Text);

  // Update history
  if NewText <> '' then
  begin
    if not GFilterHistory.TryGetValue(FHistoryKey, LHistory) then
    begin
      LHistory := TStringList.Create;
      GFilterHistory.Add(FHistoryKey, LHistory);
    end;

    Idx := LHistory.IndexOf(NewText);
    if Idx >= 0 then
      LHistory.Delete(Idx);
    LHistory.Insert(0, NewText);

    while LHistory.Count > 5 do
      LHistory.Delete(LHistory.Count - 1);
  end;

  if not GFilterHistory.TryGetValue(FOperatorHistoryKey, LHistory) then
  begin
    LHistory := TStringList.Create;
    GFilterHistory.Add(FOperatorHistoryKey, LHistory);
  end;
  LHistory.Clear;
  LHistory.Add(IntToStr(FOperatorCombo.ItemIndex));

  // Persist the current state on every commit — even when the filter text is
  // unchanged — so "last used filter/operator" survives restarts and empty
  // filters still create/refresh the history file.
  try
    with TIniFile.Create(GetHistoryPath) do
    try
      WriteString(FHistoryKey, 'LastFilter', NewText);
      WriteInteger(FHistoryKey, 'OperatorIndex', FOperatorCombo.ItemIndex);
    finally
      Free;
    end;
  except
    // Non-fatal; in-memory history still works. Surface the cause when
    // debugging (locked file, read-only media, ...) instead of hiding it.
    on E: Exception do
      {$IFDEF DEBUG}
      OutputDebugString(PChar('[Vittix] Filter history INI write failed: ' +
        E.ClassName + ' - ' + E.Message));
      {$ENDIF}
  end;

  // Optimistic update: Only change if different
  if NewText = FOriginalText then Exit;

  FColumnInfo.FilterText := NewText;
  FColumnInfo.HasFilter := NewText <> '';

  FOriginalText := NewText;
end;

class function TVittixDBGridFilterPopup.Execute(
  AOwner: TComponent;
  AColumnInfo: TVittixDBGridColumnInfo;
  AOnValidate: TFilterValidationEvent): Boolean;
var
  Frm: TVittixDBGridFilterPopup;
begin
  Result := False;

  if not Assigned(AColumnInfo) then Exit;

  Frm := TVittixDBGridFilterPopup.CreatePopup(AOwner, AColumnInfo);
  try
    Frm.OnValidateFilterInput := AOnValidate;
    Frm.ValidateInput;

    if Frm.ShowModal = mrOk then
    begin
      Frm.ApplyChanges;
      Result := True;
    end;
  finally
    Frm.Free;
  end;
end;

{ --- Checklist view --- }

procedure TVittixDBGridFilterPopup.LoadOperatorValues;
begin
  if FValuesLoaded then
    Exit;
  FValuesLoaded := True;
  LoadDistinctValues;
end;

procedure TVittixDBGridFilterPopup.CreateListControls;
begin
  BorderStyle := bsSizeable;
  BorderIcons := [biSystemMenu];
  // Room for the extra view button beside the operator view's buttons.
  ClientWidth := 600;
  Constraints.MinWidth := Width;
  // Keep the labels above the panel that fills the rest.
  FLabelTitle.Top := 0;

  FListPanel := TPanel.Create(Self);
  FListPanel.Parent := Self;
  FListPanel.Align := alClient;
  FListPanel.BevelOuter := bvNone;
  FListPanel.Visible := False;

  FSearchEdit := TEdit.Create(Self);
  FSearchEdit.Parent := FListPanel;
  FSearchEdit.Align := alTop;
  FSearchEdit.AlignWithMargins := True;
  FSearchEdit.Margins.SetBounds(12, 6, 12, 0);
  FSearchEdit.TextHint := SVittixSearchValues;
  FSearchEdit.OnChange := SearchChange;

  FCountLabel := TLabel.Create(Self);
  FCountLabel.Parent := FListPanel;
  FCountLabel.Align := alBottom;
  FCountLabel.AlignWithMargins := True;
  FCountLabel.Margins.SetBounds(12, 2, 12, 0);

  FCheckList := TCheckListBox.Create(Self);
  FCheckList.Parent := FListPanel;
  FCheckList.Align := alClient;
  FCheckList.AlignWithMargins := True;
  FCheckList.Margins.SetBounds(12, 6, 12, 0);
  FCheckList.OnClickCheck := CheckListClick;

  FBtnView := TButton.Create(Self);
  FBtnView.Parent := FButtonPanel;
  FBtnView.Align := alLeft;
  FBtnView.AlignWithMargins := True;
  FBtnView.Margins.SetBounds(4, 8, 4, 8);
  FBtnView.Width := 100;
  FBtnView.Left := FBtnClear.Left + FBtnClear.Width + 1;
  FBtnView.OnClick := BtnViewClick;
end;

procedure TVittixDBGridFilterPopup.ShowView(AList: Boolean);
begin
  FListMode := AList;
  if AList then
    ClientHeight := ListViewHeight
  else
    ClientHeight := OperatorViewHeight;
  FRecentCombo.Visible := not AList;
  FOperatorCombo.Visible := not AList;
  FBtnClearHistory.Visible := not AList;
  FValidationLabel.Visible := False;
  if FListPanel = nil then
    Exit;
  FListPanel.Visible := AList;
  if AList then
  begin
    FBtnView.Caption := SVittixCondition;
    if not FListLoaded then
      LoadListValues;
    UpdateListState;
  end
  else
  begin
    FBtnView.Caption := SVittixValues;
    FBtnOK.Enabled := True;
  end;
end;

procedure TVittixDBGridFilterPopup.BtnViewClick(Sender: TObject);
begin
  if FListMode then
  begin
    ShowView(False);
    LoadOperatorValues;
    RefreshValueList;
    ValidateInput;
  end
  else
    ShowView(True);
end;

procedure TVittixDBGridFilterPopup.LoadListValues;
var
  Grid: TVittixDBGrid;
  Controller: TVittixDBGridController;
  DataSet: TDataSet;
  Field: TField;
  Values, Supplied: TStringList;
  Seen, Listed: TDictionary<string, Byte>;
  Filtered: TArray<string>;
  Entry: TVittixFilterListEntry;
  Bookmark: TBookmark;
  Value: string;
  MaxValues, OperatorIndex, RowsVisited: Integer;
  HasBlank, FilterBlank, Handled, IsList, Ignoring: Boolean;

  procedure AddValue(const AValue: string);
  var
    Key: string;
  begin
    if AValue = '' then
    begin
      HasBlank := True;
      Exit;
    end;
    Key := AnsiUpperCase(AValue);
    if Seen.ContainsKey(Key) then
      Exit;
    if (MaxValues > 0) and (Values.Count >= MaxValues) then
    begin
      FListIncomplete := True;
      Exit;
    end;
    Seen.Add(Key, 0);
    Values.Add(AValue);
  end;

  procedure AddEntry(const AText: string);
  var
    InFilter: Boolean;
  begin
    if AText = '' then
      InFilter := FilterBlank
    else
      InFilter := Listed.ContainsKey(AnsiUpperCase(AText));
    Entry.Text := AText;
    // Excluding: ticked unless named. Including: ticked only if named.
    Entry.Checked := InFilter <> FExclude;
    FEntries.Add(Entry);
  end;

begin
  FListLoaded := True;
  FListIncomplete := False;
  FEntries.Clear;
  Grid := nil;
  if Owner is TVittixDBGrid then
    Grid := TVittixDBGrid(Owner);
  Controller := PopupOwnerController(Self);
  FListBlocked := (Controller <> nil) and Controller.ColumnFiltersOverridden;
  MaxValues := 0;
  if Grid <> nil then
    MaxValues := Grid.FilterListMaxValues;

  Filtered := nil;
  FilterBlank := False;
  IsList := VittixFilterTryParseOperatorText(FOriginalText, OperatorIndex, Value)
    and (VittixFilterOperatorDefinition(OperatorIndex).Mode in
      [vfmInList, vfmNotInList]);
  FExclude := not IsList or
    (VittixFilterOperatorDefinition(OperatorIndex).Mode = vfmNotInList);
  if IsList then
    VittixFilterTryParseList(Value, Filtered, FilterBlank);

  HasBlank := False;
  Values := TStringList.Create;
  Seen := TDictionary<string, Byte>.Create;
  Listed := TDictionary<string, Byte>.Create;
  try
    Handled := False;
    if (Grid <> nil) and Assigned(Grid.OnGetFilterValues) then
    begin
      Supplied := TStringList.Create;
      try
        Grid.OnGetFilterValues(Grid, FColumnInfo.FieldName, Supplied, Handled);
        if Handled then
          for Value in Supplied do
            AddValue(Trim(Value));
      finally
        Supplied.Free;
      end;
    end;

    DataSet := nil;
    if (Grid <> nil) and Assigned(Grid.DataSource) then
      DataSet := Grid.DataSource.DataSet;
    if not Handled and Assigned(DataSet) and DataSet.Active and
       not (DataSet.State in dsEditModes) then
    begin
      // Server filtering and paging leave only some rows loaded.
      if (Grid.FilterMode <> vcmClient) or
         Supports(DataSet, IVittixGlobalPageScroll) then
        FListIncomplete := True;
      Field := DataSet.FindField(FColumnInfo.FieldName);
      if Assigned(Field) then
      begin
        TVittixDBGridDiagnostics.Inc(vdcDistinctValueScanCalls);
        RowsVisited := 0;
        Bookmark := nil;
        if not DataSet.IsEmpty then
          Bookmark := DataSet.GetBookmark;
        DataSet.DisableControls;
        try
          // List the column's other values, not only the ones it keeps now.
          Ignoring := (Controller <> nil) and
            Controller.BeginValueScan(FColumnInfo.FieldName);
          try
            DataSet.First;
            while not DataSet.Eof do
            begin
              Inc(RowsVisited);
              if Field.IsNull then
                HasBlank := True
              else if Field.DataType in [ftMemo, ftWideMemo, ftFmtMemo] then
                AddValue(Trim(Field.AsString))
              else
                AddValue(Trim(Field.DisplayText));
              DataSet.Next;
            end;
          finally
            if Ignoring then
              Controller.EndValueScan;
          end;
        finally
          try
            if Bookmark <> nil then
            begin
              try
                if DataSet.BookmarkValid(Bookmark) then
                  DataSet.GotoBookmark(Bookmark);
              finally
                DataSet.FreeBookmark(Bookmark);
              end;
            end;
          finally
            DataSet.EnableControls;
            TVittixDBGridDiagnostics.Inc(vdcDistinctValueRowsVisited, RowsVisited);
          end;
        end;
      end;
    end;

    // Values the filter names are listed even when no loaded row has them.
    MaxValues := 0;
    for Value in Filtered do
    begin
      Listed.AddOrSetValue(AnsiUpperCase(Trim(Value)), 0);
      AddValue(Trim(Value));
    end;
    if FilterBlank then
      HasBlank := True;

    Values.Sort;
    if HasBlank then
      AddEntry('');
    for Value in Values do
      AddEntry(Value);
  finally
    Listed.Free;
    Seen.Free;
    Values.Free;
  end;
  RebuildShownList;
end;

procedure TVittixDBGridFilterPopup.RebuildShownList;
var
  I: Integer;
  Search, Caption: string;
begin
  Search := Trim(FSearchEdit.Text);
  FShownEntries.Clear;
  FCheckList.Items.BeginUpdate;
  try
    FCheckList.Items.Clear;
    FCheckList.Items.Add(SVittixSelectAllValues);
    for I := 0 to FEntries.Count - 1 do
    begin
      Caption := FEntries[I].Text;
      if Caption = '' then
        Caption := SVittixBlankValue;
      if (Search <> '') and not ContainsText(Caption, Search) then
        Continue;
      FShownEntries.Add(I);
      FCheckList.Items.Add(Caption);
    end;
  finally
    FCheckList.Items.EndUpdate;
  end;
  SyncListChecks;
end;

procedure TVittixDBGridFilterPopup.SyncListChecks;
var
  I, Ticked: Integer;
begin
  Ticked := 0;
  for I := 0 to FShownEntries.Count - 1 do
  begin
    FCheckList.Checked[I + 1] := FEntries[FShownEntries[I]].Checked;
    if FEntries[FShownEntries[I]].Checked then
      Inc(Ticked);
  end;
  if Ticked = 0 then
    FCheckList.State[0] := cbUnchecked
  else if Ticked = FShownEntries.Count then
    FCheckList.State[0] := cbChecked
  else
    FCheckList.State[0] := cbGrayed;
end;

function TVittixDBGridFilterPopup.AllShownChecked: Boolean;
var
  Index: Integer;
begin
  for Index in FShownEntries do
    if not FEntries[Index].Checked then
      Exit(False);
  Result := True;
end;

procedure TVittixDBGridFilterPopup.SetShownChecked(AChecked: Boolean);
var
  Index: Integer;
  Entry: TVittixFilterListEntry;
begin
  for Index in FShownEntries do
  begin
    Entry := FEntries[Index];
    Entry.Checked := AChecked;
    FEntries[Index] := Entry;
  end;
end;

procedure TVittixDBGridFilterPopup.SearchChange(Sender: TObject);
begin
  RebuildShownList;
  UpdateListState;
end;

procedure TVittixDBGridFilterPopup.CheckListClick(Sender: TObject);
var
  Row: Integer;
  Entry: TVittixFilterListEntry;
  Target: Boolean;
begin
  Row := FCheckList.ItemIndex;
  if Row = 0 then
  begin
    Target := not AllShownChecked;
    SetShownChecked(Target);
    // Clearing the whole list starts a selection of values to keep.
    if Trim(FSearchEdit.Text) = '' then
      FExclude := Target;
  end
  else if (Row > 0) and (Row <= FShownEntries.Count) then
  begin
    Entry := FEntries[FShownEntries[Row - 1]];
    Entry.Checked := FCheckList.Checked[Row];
    FEntries[FShownEntries[Row - 1]] := Entry;
  end;
  SyncListChecks;
  UpdateListState;
end;

// The filter text OK would write; False when nothing is selected.
function TVittixDBGridFilterPopup.TryBuildSelection(out AText: string): Boolean;
var
  Kept, Dropped: TList<string>;
  Searching, HasKeptBlank, HasDroppedBlank: Boolean;
  I, KeptCount: Integer;

  procedure Take(AIndex: Integer);
  begin
    if FEntries[AIndex].Checked then
    begin
      Inc(KeptCount);
      if FEntries[AIndex].Text = '' then
        HasKeptBlank := True
      else
        Kept.Add(FEntries[AIndex].Text);
    end
    else if FEntries[AIndex].Text = '' then
      HasDroppedBlank := True
    else
      Dropped.Add(FEntries[AIndex].Text);
  end;

begin
  AText := '';
  Searching := Trim(FSearchEdit.Text) <> '';
  KeptCount := 0;
  HasKeptBlank := False;
  HasDroppedBlank := False;
  Kept := TList<string>.Create;
  Dropped := TList<string>.Create;
  try
    if Searching then
      // As in a spreadsheet: keep the ticked values among those found.
      for I in FShownEntries do
        Take(I)
    else
      for I := 0 to FEntries.Count - 1 do
        Take(I);

    Result := KeptCount > 0;
    if not Result then
      Exit;
    // Everything ticked means no filter, unless the list may be partial and
    // the user built it up as values to keep.
    if (KeptCount = FEntries.Count) and (FExclude or not FListIncomplete) then
      Exit;
    if FExclude and not Searching then
      AText := VittixFilterBuildListText(Dropped.ToArray, HasDroppedBlank, True)
    else
      AText := VittixFilterBuildListText(Kept.ToArray, HasKeptBlank, False);
  finally
    Kept.Free;
    Dropped.Free;
  end;
end;

function TVittixDBGridFilterPopup.UpdateListState: Boolean;
var
  Text, Message: string;
  I, Ticked: Integer;
begin
  Result := TryBuildSelection(Text) and not FListBlocked;
  Message := '';
  if FListBlocked then
    Message := SVittixListBlocked
  else if Result and (Text <> '') and Assigned(OnValidateFilterInput) then
    OnValidateFilterInput(Self, FColumnInfo.FieldName, Text, Result, Message);

  FValidationLabel.Caption := Message;
  FValidationLabel.Visible := Message <> '';
  FCheckList.Enabled := not FListBlocked;
  FSearchEdit.Enabled := not FListBlocked;
  FBtnOK.Enabled := Result;

  Ticked := 0;
  for I := 0 to FEntries.Count - 1 do
    if FEntries[I].Checked then
      Inc(Ticked);
  FCountLabel.Caption := Format(SVittixSelectedOf, [Ticked, FEntries.Count]);
  if FListIncomplete then
    FCountLabel.Caption := FCountLabel.Caption + '  ' + SVittixListIncomplete;
end;

function TVittixDBGridFilterPopup.ListValueCount: Integer;
begin
  Result := FShownEntries.Count;
end;

function TVittixDBGridFilterPopup.ListValueCaption(AIndex: Integer): string;
begin
  Result := FCheckList.Items[AIndex + 1];
end;

function TVittixDBGridFilterPopup.ListValueChecked(AIndex: Integer): Boolean;
begin
  Result := FEntries[FShownEntries[AIndex]].Checked;
end;

procedure TVittixDBGridFilterPopup.SetListValueChecked(AIndex: Integer;
  AChecked: Boolean);
begin
  FCheckList.Checked[AIndex + 1] := AChecked;
  FCheckList.ItemIndex := AIndex + 1;
  CheckListClick(FCheckList);
end;

procedure TVittixDBGridFilterPopup.SetListSearch(const AText: string);
begin
  FSearchEdit.Text := AText;
  SearchChange(FSearchEdit);
end;

procedure TVittixDBGridFilterPopup.ToggleSelectAll;
begin
  FCheckList.ItemIndex := 0;
  CheckListClick(FCheckList);
end;

{ --- Saved filter sets menu --- }

// Execute passes the grid as owner; nil for non-Vittix usage. A unit-level
// helper because the controller type cannot appear in this class's
// interface (the controller's interface uses this unit).
function PopupOwnerController(
  APopup: TVittixDBGridFilterPopup): TVittixDBGridController;
begin
  Result := nil;
  if (APopup.Owner is TVittixDBGrid) and
     Assigned(TVittixDBGrid(APopup.Owner).Controller) then
    Result := TVittixDBGrid(APopup.Owner).Controller;
end;

procedure TVittixDBGridFilterPopup.BtnSavedClick(Sender: TObject);
var
  P: TPoint;
begin
  BuildSavedMenu;
  P := FBtnSaved.ClientToScreen(Point(0, FBtnSaved.Height));
  FSavedMenu.Popup(P.X, P.Y);
end;

procedure TVittixDBGridFilterPopup.ApplySavedSet(Sender: TObject);
var
  Controller: TVittixDBGridController;
begin
  Controller := PopupOwnerController(Self);
  if not Assigned(Controller) then Exit;
  if (TMenuItem(Sender).Tag < 0) or
     (TMenuItem(Sender).Tag > High(FSavedNames)) then Exit;
  if Controller.ApplyFilterSet(FSavedNames[TMenuItem(Sender).Tag]) then
  begin
    // Reflect the applied first-group conditions in this popup's editors.
    FOriginalText := FColumnInfo.FilterText;
    ApplySavedTextToControls(FOriginalText);
    RefreshValueList;
    if FListMode then
    begin
      FListLoaded := False;
      ShowView(True);
    end;
  end;
end;

procedure TVittixDBGridFilterPopup.SaveCurrentAsClick(Sender: TObject);
var
  Controller: TVittixDBGridController;
  Name: string;
begin
  Controller := PopupOwnerController(Self);
  if not Assigned(Controller) then Exit;

  Name := '';
  if not InputQuery(SVittixSaveFiltersTitle, SVittixFilterSetNamePrompt, Name) then
    Exit;
  if Trim(Name) = '' then
    Exit;
  Controller.SaveCurrentFilterAs(Trim(Name));
end;

procedure TVittixDBGridFilterPopup.ManageClick(Sender: TObject);
var
  Controller: TVittixDBGridController;
  Dialog: TVittixDBGridFilterSetManager;
  Columns: TStringList;
  I: Integer;
  AppliedName: string;
begin
  Controller := PopupOwnerController(Self);
  if not Assigned(Controller) then Exit;

  Columns := TStringList.Create;
  try
    if Assigned(Owner) and (Owner is TDBGrid) then
      for I := 0 to TDBGrid(Owner).Columns.Count - 1 do
        if TDBGrid(Owner).Columns[I].FieldName <> '' then
          Columns.Add(TDBGrid(Owner).Columns[I].FieldName);

    Dialog := TVittixDBGridFilterSetManager.CreateManager(Self,
      Controller.FilterSetList, Columns,
      procedure
      begin
        // The manager edits the list in place; persist after every change.
        Controller.PersistFilterSets;
      end,
      procedure(AName: string)
      begin
        Controller.SaveCurrentFilterAs(AName);
      end);
    try
      if Dialog.Execute(AppliedName) and (AppliedName <> '') then
        Controller.ApplyFilterSet(AppliedName);
    finally
      Dialog.Free;
    end;
  finally
    Columns.Free;
  end;
end;

procedure TVittixDBGridFilterPopup.BuildSavedMenu;
var
  Controller: TVittixDBGridController;
  Item: TMenuItem;
  I: Integer;
begin
  FSavedMenu.Items.Clear;
  Controller := PopupOwnerController(Self);
  if not Assigned(Controller) then
    Exit;

  FSavedNames := Controller.FilterSetNames;
  for I := 0 to High(FSavedNames) do
  begin
    Item := TMenuItem.Create(FSavedMenu);
    // The caption is display text only: '&' marks a shortcut letter there.
    Item.Caption := StringReplace(FSavedNames[I], '&', '&&', [rfReplaceAll]);
    Item.Tag := I;
    Item.OnClick := ApplySavedSet;
    FSavedMenu.Items.Add(Item);
  end;

  Item := TMenuItem.Create(FSavedMenu);
  Item.Caption := '-';
  FSavedMenu.Items.Add(Item);

  Item := TMenuItem.Create(FSavedMenu);
  Item.Caption := SVittixSaveCurrentAsMenu;
  Item.OnClick := SaveCurrentAsClick;
  FSavedMenu.Items.Add(Item);

  Item := TMenuItem.Create(FSavedMenu);
  Item.Caption := SVittixManage;
  Item.OnClick := ManageClick;
  FSavedMenu.Items.Add(Item);
end;

initialization
  GFilterHistory := TObjectDictionary<string, TStringList>.Create([doOwnsValues]);
  TVittixDBGridFilterPopup.HistoryFileName := '';
  TVittixDBGridFilterPopup.RootPath := '';

finalization
  GFilterHistory.Free;

end.
