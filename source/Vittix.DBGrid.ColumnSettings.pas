unit Vittix.DBGrid.ColumnSettings;

/// Working copy of a grid's column and view settings. Nothing reaches the grid
/// until Apply, so dropping the model cancels.

interface

uses
  System.Classes,
  System.SysUtils,
  System.Generics.Collections,
  Vcl.Graphics,
  Vcl.DBGrids,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.ColumnStyle;

type
  TVittixColumnFreeze = (vcfNone, vcfLeft, vcfRight);

  TVittixColumnSettingValues = record
    Caption: string;
    DisplayFormat: string;
    Visible: Boolean;
    Width: Integer; // 0 = unknown, which a hidden column reports
    WordWrap: Boolean;
    Freeze: TVittixColumnFreeze;
    Aggregation: TVittixAggregationType;
    FooterPrefix: string;
    FooterSuffix: string;
    HeaderBandPath: string;
    ExportInclude: Boolean;
    ExportCaption: string;
    Style: TVittixColumnStyle;
  end;

  TVittixColumnSetting = class
  private
    FLoaded: TVittixColumnSettingValues;
  public
    FieldName: string;
    Values: TVittixColumnSettingValues;
    Defaults: TVittixColumnDefaults;
    /// <summary>The field has a display format.</summary>
    CanFormat: Boolean;
    IsNumeric: Boolean;
    /// <summary>A summary expression drives the footer, so the total cannot
    /// be picked from the list.</summary>
    HasExpression: Boolean;
    /// <summary>Caption as shown to the user; the field name if empty.</summary>
    function DisplayCaption: string;
  end;

  TVittixGridSettingValues = record
    FooterVisible: Boolean;
    AlternatingRowColors: Boolean;
    AlternateRowColor: TColor;
    FilterRowVisible: Boolean;
    ColumnBandsVisible: Boolean;
    DataRowLines: Integer;
  end;

  TVittixColumnSettingsModel = class
  private
    FGrid: TDBGrid;
    FItems: TObjectList<TVittixColumnSetting>;
    FLoadedOrder: TArray<string>;
    function GetItem(Index: Integer): TVittixColumnSetting;
    function RegionsInOrder: Boolean;
    function SortRegions(AKeep: TVittixColumnSetting): Integer;
    function ArrangementChanged: Boolean;
    procedure ApplyOrder;
    procedure ApplyValues(AItem: TVittixColumnSetting);
  public
    GridValues: TVittixGridSettingValues;
    constructor Create(AGrid: TDBGrid);
    destructor Destroy; override;
    /// <summary>Reads the grid again, dropping unapplied changes.</summary>
    procedure Load;
    /// <summary>Writes the changes to the grid and reads it again. Raises
    /// EInvalidOpException, changing nothing, while ErrorText is not empty.</summary>
    procedure Apply;
    /// <summary>Why Apply would refuse; '' when it would not. Item is the
    /// column at fault, or -1.</summary>
    function ErrorText(out Item: Integer): string;
    function Count: Integer;
    function IndexOf(const AFieldName: string): Integer;
    /// <summary>Moves a column unless that would mix frozen and scrolling
    /// ones. Returns whether it moved.</summary>
    function MoveItem(AFrom, ATo: Integer): Boolean;
    /// <summary>These two can move the column, to keep frozen columns at the
    /// edges. They return its new index.</summary>
    function SetFreeze(AIndex: Integer; AValue: TVittixColumnFreeze): Integer;
    function SetVisible(AIndex: Integer; AValue: Boolean): Integer;
    /// <summary>Drops the caption, format, fonts, colors and alignment.</summary>
    procedure ResetFormatting(AIndex: Integer);
    /// <summary>Gives every column this one's fonts and colors.</summary>
    procedure CopyAppearance(AIndex: Integer);
    /// <summary>The current record's value in the chosen format.</summary>
    function SampleText(AIndex: Integer): string;
    /// <summary>The footer total with its prefix and suffix, as if the
    /// current record were the only one; empty without a total.</summary>
    function SampleTotal(AIndex: Integer): string;
    property Items[Index: Integer]: TVittixColumnSetting read GetItem; default;
  end;

implementation

uses
  System.Math,
  Data.DB,
  Vittix.DBGrid.Strings,
  Vittix.DBGrid.Header.Bands,
  Vittix.DBGrid;

const
  REGION_ORDER: array[TVittixColumnFreeze] of Integer = (1, 0, 2);

{ TVittixColumnSetting }

function TVittixColumnSetting.DisplayCaption: string;
begin
  Result := Trim(Values.Caption);
  if Result = '' then Result := Trim(Defaults.Caption);
  if Result = '' then Result := FieldName;
end;

{ TVittixColumnSettingsModel }

constructor TVittixColumnSettingsModel.Create(AGrid: TDBGrid);
begin
  inherited Create;
  if not (AGrid is TVittixDBGrid) then
    raise EArgumentException.Create('Column settings need a TVittixDBGrid');
  FGrid := AGrid;
  FItems := TObjectList<TVittixColumnSetting>.Create;
  Load;
end;

destructor TVittixColumnSettingsModel.Destroy;
begin
  FItems.Free;
  inherited;
end;

function TVittixColumnSettingsModel.GetItem(Index: Integer): TVittixColumnSetting;
begin
  Result := FItems[Index];
end;

function TVittixColumnSettingsModel.Count: Integer;
begin
  Result := FItems.Count;
end;

function TVittixColumnSettingsModel.IndexOf(const AFieldName: string): Integer;
begin
  for Result := 0 to FItems.Count - 1 do
    if SameText(FItems[Result].FieldName, AFieldName) then Exit;
  Result := -1;
end;

procedure TVittixColumnSettingsModel.Load;
var
  Grid: TVittixDBGrid;
  I, Seen, FirstRight: Integer;
  Column: TColumn;
  Info: TVittixDBGridColumnInfo;
  Item: TVittixColumnSetting;
begin
  Grid := TVittixDBGrid(FGrid);
  Grid.EnsureColumnInfo;
  FItems.Clear;
  Seen := 0;
  FirstRight := Grid.FirstRightFrozenIndex;
  for I := 0 to Grid.Columns.Count - 1 do
  begin
    Column := Grid.Columns[I];
    if Column.Visible then Inc(Seen);
    // Settings are kept by field name: unbound columns have none, and a
    // second column on the same field would share the first one's.
    Info := Grid.ColumnInfoByColumn(Column);
    if (Info = nil) or (IndexOf(Column.FieldName) >= 0) then Continue;
    Item := TVittixColumnSetting.Create;
    FItems.Add(Item);
    Item.FieldName := Column.FieldName;
    Item.Defaults := Grid.ColumnDefaults(Column);
    Item.IsNumeric := Column.Field is TNumericField;
    Item.HasExpression := Info.SummaryExpression <> '';
    Item.Values.Caption := Column.Title.Caption;
    Item.CanFormat := TVittixColumnOverrides.TryGetFormat(Column.Field,
      Item.Values.DisplayFormat);
    Item.Values.Visible := Column.Visible;
    Item.Values.Width := Max(0, Column.Width);
    Item.Values.WordWrap := Info.WordWrap;
    Item.Values.Freeze := vcfNone;
    if Column.Visible then
      if Seen <= Grid.FrozenColumns then Item.Values.Freeze := vcfLeft
      else if I >= FirstRight then Item.Values.Freeze := vcfRight;
    Item.Values.Aggregation := Info.AggregationType;
    Item.Values.FooterPrefix := Info.FooterPrefix;
    Item.Values.FooterSuffix := Info.FooterSuffix;
    Item.Values.HeaderBandPath := Info.HeaderBandPath;
    Item.Values.ExportInclude := Info.ExportInclude;
    Item.Values.ExportCaption := Info.ExportCaption;
    Item.Values.Style := Info.Style;
    Item.FLoaded := Item.Values;
  end;
  SetLength(FLoadedOrder, FItems.Count);
  for I := 0 to FItems.Count - 1 do
    FLoadedOrder[I] := FItems[I].FieldName;

  GridValues.FooterVisible := Grid.FooterVisible;
  GridValues.AlternatingRowColors := Grid.AlternatingRowColors;
  GridValues.AlternateRowColor := Grid.AlternateRowColor;
  GridValues.FilterRowVisible := Grid.FilterRowVisible;
  GridValues.ColumnBandsVisible := Grid.ColumnBandsVisible;
  GridValues.DataRowLines := Grid.DataRowLines;
end;

function TVittixColumnSettingsModel.RegionsInOrder: Boolean;
var
  Item: TVittixColumnSetting;
  Last: Integer;
begin
  Last := 0;
  for Item in FItems do
    if Item.Values.Visible then
    begin
      if REGION_ORDER[Item.Values.Freeze] < Last then Exit(False);
      Last := REGION_ORDER[Item.Values.Freeze];
    end;
  Result := True;
end;

// Left-frozen, scrolling, right-frozen; the order within each is kept.
function TVittixColumnSettingsModel.SortRegions(AKeep: TVittixColumnSetting): Integer;
var
  Region, I, Next: Integer;
begin
  if not RegionsInOrder then
  begin
    Next := 0;
    for Region := 0 to 2 do
      for I := Next to FItems.Count - 1 do
        if REGION_ORDER[FItems[I].Values.Freeze] = Region then
        begin
          FItems.Move(I, Next);
          Inc(Next);
        end;
  end;
  Result := FItems.IndexOf(AKeep);
end;

function TVittixColumnSettingsModel.MoveItem(AFrom, ATo: Integer): Boolean;
begin
  Result := (AFrom <> ATo) and InRange(AFrom, 0, FItems.Count - 1) and
    InRange(ATo, 0, FItems.Count - 1);
  if not Result then Exit;
  FItems.Move(AFrom, ATo);
  Result := RegionsInOrder;
  if not Result then FItems.Move(ATo, AFrom);
end;

function TVittixColumnSettingsModel.SetFreeze(AIndex: Integer;
  AValue: TVittixColumnFreeze): Integer;
begin
  if FItems[AIndex].Values.Visible then
    FItems[AIndex].Values.Freeze := AValue;
  Result := SortRegions(FItems[AIndex]);
end;

function TVittixColumnSettingsModel.SetVisible(AIndex: Integer;
  AValue: Boolean): Integer;
begin
  FItems[AIndex].Values.Visible := AValue;
  if not AValue then FItems[AIndex].Values.Freeze := vcfNone;
  Result := SortRegions(FItems[AIndex]);
end;

procedure TVittixColumnSettingsModel.ResetFormatting(AIndex: Integer);
begin
  FItems[AIndex].Values.Caption := FItems[AIndex].Defaults.Caption;
  FItems[AIndex].Values.DisplayFormat := FItems[AIndex].Defaults.DisplayFormat;
  FItems[AIndex].Values.Style := TVittixColumnStyle.Empty;
end;

procedure TVittixColumnSettingsModel.CopyAppearance(AIndex: Integer);
const
  LOOK = [vcsFont, vcsColor, vcsTitleFont, vcsTitleColor];
var
  Source, Style: TVittixColumnStyle;
  Item: TVittixColumnSetting;
begin
  Source := FItems[AIndex].Values.Style;
  for Item in FItems do
  begin
    Style := Source;
    Style.Assigned := (Source.Assigned * LOOK) + (Item.Values.Style.Assigned - LOOK);
    Style.Alignment := Item.Values.Style.Alignment;
    Style.TitleAlignment := Item.Values.Style.TitleAlignment;
    Item.Values.Style := Style;
  end;
end;

function TVittixColumnSettingsModel.SampleText(AIndex: Integer): string;
var
  Column: TColumn;
  Field: TField;
  Item: TVittixColumnSetting;
  Live: string;
begin
  Item := FItems[AIndex];
  Result := Item.DisplayCaption;
  Column := TVittixDBGrid(FGrid).Controller.FindColumnByFieldName(Item.FieldName);
  if Column = nil then Exit;
  Field := Column.Field;
  if (Field = nil) or (Field.DataSet = nil) or not Field.DataSet.Active or
    Field.DataSet.IsEmpty or Field.IsNull then Exit;
  if not TVittixColumnOverrides.TryGetFormat(Field, Live) or
    (Live = Item.Values.DisplayFormat) then
    Result := Field.DisplayText
  else if Item.Values.DisplayFormat = '' then
    Result := Field.AsString
  else
    try
      if Item.IsNumeric then
        Result := FormatFloat(Item.Values.DisplayFormat, Field.AsExtended)
      else
        Result := FormatDateTime(Item.Values.DisplayFormat, Field.AsDateTime);
    except
      on E: EConvertError do Result := Field.AsString;
    end;
end;

function TVittixColumnSettingsModel.SampleTotal(AIndex: Integer): string;
const
  INTEGERS = [ftShortint, ftByte, ftSmallint, ftWord, ftInteger, ftLongWord,
    ftLargeint, ftAutoInc];
var
  Column: TColumn;
  Field: TField;
  Item: TVittixColumnSetting;
  Value: Extended;
  HasValue: Boolean;
begin
  Item := FItems[AIndex];
  if not Item.HasExpression and (Item.Values.Aggregation = vatNone) then Exit('');
  Column := TVittixDBGrid(FGrid).Controller.FindColumnByFieldName(Item.FieldName);
  Field := nil;
  if Column <> nil then Field := Column.Field;
  HasValue := (Field <> nil) and (Field.DataSet <> nil) and Field.DataSet.Active and
    not Field.DataSet.IsEmpty and not Field.IsNull;
  if Item.Values.Aggregation = vatCount then
    Result := '1'
  else if Item.IsNumeric and (Item.Values.DisplayFormat = '') and
    (Item.HasExpression or (Item.Values.Aggregation in [vatSum, vatAvg])) then
  begin
    // What the footer uses for a column without a format.
    Value := 0;
    if HasValue then Value := Field.AsExtended;
    if (Field <> nil) and (Field.DataType in INTEGERS) and
      (Item.Values.Aggregation <> vatAvg) then
      Result := FormatFloat('#,##0', Value)
    else
      Result := FormatFloat('#,##0.00', Value);
  end
  else if HasValue then
    Result := SampleText(AIndex)
  else if Item.IsNumeric then
    Result := FormatFloat(Item.Values.DisplayFormat, 0)
  else
    Exit('');
  Result := Item.Values.FooterPrefix + Result + Item.Values.FooterSuffix;
end;

function TVittixColumnSettingsModel.ErrorText(out Item: Integer): string;
var
  I: Integer;
  AnyVisible: Boolean;
begin
  Result := '';
  Item := -1;
  AnyVisible := FItems.Count = 0;
  for I := 0 to FItems.Count - 1 do
  begin
    AnyVisible := AnyVisible or FItems[I].Values.Visible;
    try
      TVittixHeaderBands.NormalizePath(FItems[I].Values.HeaderBandPath);
    except
      on E: EVittixHeaderBandsError do
      begin
        Item := I;
        Exit(E.Message);
      end;
    end;
  end;
  if not AnyVisible then Result := SVittixKeepOneVisible;
end;

function TVittixColumnSettingsModel.ArrangementChanged: Boolean;
var
  I: Integer;
begin
  for I := 0 to FItems.Count - 1 do
    if (FItems[I].FieldName <> FLoadedOrder[I]) or
      (FItems[I].Values.Visible <> FItems[I].FLoaded.Visible) or
      (FItems[I].Values.Freeze <> FItems[I].FLoaded.Freeze) then Exit(True);
  Result := False;
end;

procedure TVittixColumnSettingsModel.ApplyOrder;
var
  Grid: TVittixDBGrid;
  Wanted: TArray<TColumn>;
  I, Next, OldIndex: Integer;
  Listed: Boolean;
begin
  Grid := TVittixDBGrid(FGrid);
  // Columns that are not listed keep their place among the others.
  SetLength(Wanted, Grid.Columns.Count);
  Next := 0;
  for I := 0 to Grid.Columns.Count - 1 do
  begin
    Listed := (IndexOf(Grid.Columns[I].FieldName) >= 0) and
      (Grid.Controller.FindColumnByFieldName(Grid.Columns[I].FieldName) = Grid.Columns[I]);
    if Listed then
    begin
      while (Next < FItems.Count) and
        (Grid.Controller.FindColumnByFieldName(FItems[Next].FieldName) = nil) do Inc(Next);
      Wanted[I] := Grid.Controller.FindColumnByFieldName(FItems[Next].FieldName);
      Inc(Next);
    end
    else
      Wanted[I] := Grid.Columns[I];
  end;
  for I := 0 to High(Wanted) do
  begin
    OldIndex := Wanted[I].Index;
    if OldIndex = I then Continue;
    Wanted[I].Index := I;
    Grid.NotifyColumnMoved(Wanted[I], OldIndex, I);
  end;
end;

procedure TVittixColumnSettingsModel.ApplyValues(AItem: TVittixColumnSetting);
var
  Column: TColumn;
  Info: TVittixDBGridColumnInfo;
  Loaded: TVittixColumnSettingValues;
begin
  Column := TVittixDBGrid(FGrid).Controller.FindColumnByFieldName(AItem.FieldName);
  Info := TVittixDBGrid(FGrid).ColumnInfoByColumn(Column);
  if Info = nil then Exit;
  Loaded := AItem.FLoaded;
  if AItem.Values.Visible <> Loaded.Visible then
    Column.Visible := AItem.Values.Visible;
  if (AItem.Values.Width <> Loaded.Width) and (AItem.Values.Width > 0) then
    Column.Width := AItem.Values.Width;
  // Only what was changed, so that values set by the application stay.
  if AItem.Values.Caption <> Loaded.Caption then
    if Trim(AItem.Values.Caption) = AItem.Defaults.Caption then Info.TitleCaption := ''
    else Info.TitleCaption := Trim(AItem.Values.Caption);
  if AItem.Values.DisplayFormat <> Loaded.DisplayFormat then
    if AItem.Values.DisplayFormat = AItem.Defaults.DisplayFormat then
      Info.DisplayFormat := ''
    else
      Info.DisplayFormat := AItem.Values.DisplayFormat;
  if AItem.Values.WordWrap <> Loaded.WordWrap then
    Info.WordWrap := AItem.Values.WordWrap;
  if AItem.Values.HeaderBandPath <> Loaded.HeaderBandPath then
    Info.HeaderBandPath := AItem.Values.HeaderBandPath;
  if AItem.Values.FooterPrefix <> Loaded.FooterPrefix then
    Info.FooterPrefix := AItem.Values.FooterPrefix;
  if AItem.Values.FooterSuffix <> Loaded.FooterSuffix then
    Info.FooterSuffix := AItem.Values.FooterSuffix;
  if AItem.Values.ExportInclude <> Loaded.ExportInclude then
    Info.ExportInclude := AItem.Values.ExportInclude;
  if AItem.Values.ExportCaption <> Loaded.ExportCaption then
    Info.ExportCaption := AItem.Values.ExportCaption;
  Info.Style := AItem.Values.Style;
end;

procedure TVittixColumnSettingsModel.Apply;
var
  Grid: TVittixDBGrid;
  Item: TVittixColumnSetting;
  Left, Right, Bad: Integer;
  Rearrange: Boolean;
  Error: string;
begin
  Error := ErrorText(Bad);
  if Error <> '' then raise EInvalidOpException.Create(Error);
  Grid := TVittixDBGrid(FGrid);
  Rearrange := ArrangementChanged;
  Left := 0;
  Right := 0;
  for Item in FItems do
    case Item.Values.Freeze of
      vcfLeft: Inc(Left);
      vcfRight: Inc(Right);
    end;

  if Rearrange then Grid.UnfreezeAll;
  Grid.ColumnInfo.BeginUpdate;
  try
    Grid.Columns.BeginUpdate;
    try
      if Rearrange then ApplyOrder;
      for Item in FItems do ApplyValues(Item);
      Grid.ApplyColumnOverrides;
    finally
      Grid.Columns.EndUpdate;
    end;
    if Rearrange then
    begin
      Grid.FrozenColumns := Left;
      Grid.RightFrozenColumns := Right;
    end;
  finally
    Grid.ColumnInfo.EndUpdate;
  end;

  for Item in FItems do
    if not Item.HasExpression and
      (Item.Values.Aggregation <> Item.FLoaded.Aggregation) then
      Grid.Controller.SetColumnAggregation(
        Grid.Controller.FindColumnByFieldName(Item.FieldName), Item.Values.Aggregation);

  Grid.FooterVisible := GridValues.FooterVisible;
  Grid.AlternatingRowColors := GridValues.AlternatingRowColors;
  Grid.AlternateRowColor := GridValues.AlternateRowColor;
  if Grid.DataRowLines <> GridValues.DataRowLines then
    Grid.DataRowLines := GridValues.DataRowLines;
  if Grid.FilterRowVisible <> GridValues.FilterRowVisible then
    Grid.FilterRowVisible := GridValues.FilterRowVisible;
  Grid.ColumnBandsVisible := GridValues.ColumnBandsVisible; // also lays bands out

  Grid.Controller.GridLayoutChanged;
  Grid.Controller.Refresh;
  Grid.Invalidate;
  Grid.Controller.NotifyLayoutDirty;
  Load;
end;

end.
