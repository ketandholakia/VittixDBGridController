unit Vittix.DBGrid.Controller.Persistence;

interface

uses System.Classes, System.SysUtils, Vcl.DBGrids, Vcl.Graphics,
  Vittix.DBGrid.ColumnInfo, Vittix.DBGrid.Layout, Vittix.DBGrid.FilterSets;

type
  TVittixPersistTrigger = (vptOnDataOpen, vptOnDataClose, vptOnDestroy,
    vptOnColumnChange);
  TVittixPersistTriggers = set of TVittixPersistTrigger;

const
  VITTIX_DEFAULT_PERSIST_TRIGGERS: TVittixPersistTriggers =
    [vptOnDataOpen, vptOnDataClose, vptOnDestroy];
  VITTIX_DEFAULT_LAYOUT_SCHEMA_VERSION = 1;
  VITTIX_DEFAULT_AUTOSAVE_DEBOUNCE_MS = 500;
  /// <summary>PPI that persisted column widths are normalized to.</summary>
  VITTIX_LAYOUT_STORAGE_PPI = 96;

type
  // Owns paths, the lazy saved-set repository, layout serialization and staging.
  // Grid/dataset lifetimes and application event dispatch belong to the facade.
  TVittixControllerPersistence = class
  private
    FLayoutStorageFileName, FPersistenceRootPath, FFilterSetsFileName: string;
    FFilterSetList: TVittixFilterSetList;
    FFilterSetListLoaded: Boolean;
    function GetFilterSetList: TVittixFilterSetList;
    class procedure ApplyColumnDisplayFormat(AColumn: TColumn; const AFormat: string); static;
  public
    destructor Destroy; override;
    procedure EnsureFilterSetListLoaded;
    function ResolveFilterSetsFileName: string;
    /// <summary>Layout file the manual API would use, or '' when neither
    /// LayoutStorageFileName nor PersistenceRootPath is set. Never raises.</summary>
    function ResolveLayoutFileName: string;
    /// <summary>Atomic same-volume write of already-serialized layout bytes.</summary>
    procedure SaveBytesToFile(const FileName: string; const Bytes: TBytes);
    procedure SaveLayoutToStream(Stream: TStream; const Capture: TProc<TVittixDBGridLayoutState>);
    procedure SaveLayoutToFile(const FileName: string; const Capture: TProc<TVittixDBGridLayoutState>);
    procedure LoadLayoutFromStream(Stream: TStream; const Apply: TProc<TVittixDBGridLayoutState>);
    procedure LoadLayoutFromFile(const FileName: string; const Apply: TProc<TVittixDBGridLayoutState>);
    class procedure CaptureColumns(Grid: TDBGrid; Columns: TVittixDBGridColumns;
      State: TVittixDBGridLayoutState; FooterVisible, AlternatingRowColors: Boolean;
      AlternateRowColor: TColor; const ActiveFilterSetName: string); static;
    class procedure ApplyColumns(Grid: TDBGrid; Columns: TVittixDBGridColumns;
      State: TVittixDBGridLayoutState; const Moved: TProc<TColumn, Integer, Integer>); static;
    property FilterSets: TVittixFilterSetList read GetFilterSetList;
    property LayoutStorageFileName: string read FLayoutStorageFileName write FLayoutStorageFileName;
    property PersistenceRootPath: string read FPersistenceRootPath write FPersistenceRootPath;
    property FilterSetsFileName: string read FFilterSetsFileName write FFilterSetsFileName;
  end;

implementation

uses System.IOUtils, System.TypInfo, Data.DB, Winapi.Windows;

function NormalizeWidth(AWidth, ACurrentPPI: Integer): Integer;
begin
  if ACurrentPPI <= 0 then Exit(AWidth);
  Result := MulDiv(AWidth, VITTIX_LAYOUT_STORAGE_PPI, ACurrentPPI);
end;

function ScaleStoredWidth(AWidth, AStoredPPI, ACurrentPPI: Integer): Integer;
begin
  // AStoredPPI = 0: legacy file written before normalization (raw pixels).
  if (AStoredPPI <= 0) or (ACurrentPPI <= 0) then Exit(AWidth);
  Result := MulDiv(AWidth, ACurrentPPI, AStoredPPI);
end;

destructor TVittixControllerPersistence.Destroy;
begin
  FFilterSetList.Free;
  inherited;
end;

procedure TVittixControllerPersistence.EnsureFilterSetListLoaded;
var
  FileName: string;
begin
  if FFilterSetListLoaded then Exit;

  if FFilterSetList = nil then
    FFilterSetList := TVittixFilterSetList.Create;

  // A corrupt file raises EVittixFilterSetError here (on first use) rather
  // than silently dropping the saved sets. The loaded flag is only set
  // after a successful parse, so every later access retries (and keeps
  // raising) until the file is fixed - no save path can overwrite it.
  FileName := ResolveFilterSetsFileName;
  if (FileName <> '') and FileExists(FileName) then
    FFilterSetList.LoadFromFile(FileName);
  FFilterSetListLoaded := True;
end;

function TVittixControllerPersistence.GetFilterSetList: TVittixFilterSetList;
begin
  EnsureFilterSetListLoaded;
  Result := FFilterSetList;
end;

function TVittixControllerPersistence.ResolveFilterSetsFileName: string;
begin
  if FFilterSetsFileName <> '' then
    Result := FFilterSetsFileName
  else if FPersistenceRootPath <> '' then
    Result := TPath.Combine(FPersistenceRootPath, 'filtersets.json')
  else
    Result := '';
end;

function TVittixControllerPersistence.ResolveLayoutFileName: string;
begin
  if FLayoutStorageFileName <> '' then
    Result := FLayoutStorageFileName
  else if FPersistenceRootPath <> '' then
    Result := TPath.Combine(FPersistenceRootPath, 'layout.json')
  else
    Result := '';
end;

procedure TVittixControllerPersistence.SaveBytesToFile(const FileName: string;
  const Bytes: TBytes);
var
  Dir, TempFile, BackupFile: string;
  Stream: TFileStream;
begin
  Dir := TPath.GetDirectoryName(FileName);
  if Dir <> '' then ForceDirectories(Dir);
  TempFile := TPath.Combine(Dir, '~vittix-' + TPath.GetGUIDFileName(False) + '.tmp');
  BackupFile := TempFile + '.bak';
  try
    Stream := TFileStream.Create(TempFile, fmCreate);
    try
      if Length(Bytes) > 0 then Stream.WriteBuffer(Bytes[0], Length(Bytes));
    finally
      Stream.Free;
    end;
    if TFile.Exists(FileName) then
    begin
      TFile.Replace(TempFile, FileName, BackupFile);
      if TFile.Exists(BackupFile) then
        try TFile.Delete(BackupFile) except end;
    end
    else
      TFile.Move(TempFile, FileName);
  except
    if TFile.Exists(TempFile) then
      try TFile.Delete(TempFile) except end;
    raise;
  end;
end;

procedure TVittixControllerPersistence.SaveLayoutToStream(Stream: TStream;
  const Capture: TProc<TVittixDBGridLayoutState>);
var
  State: TVittixDBGridLayoutState;
  Storage: IVittixDBGridLayoutStorage;
begin
  if not Assigned(Stream) then Exit;
  State := TVittixDBGridLayoutState.Create;
  try
    if Assigned(Capture) then Capture(State);
    Storage := TVittixDBGridLayoutJsonStorage.Create;
    Storage.SaveToStream(State, Stream);
  finally
    State.Free;
  end;
end;

procedure TVittixControllerPersistence.SaveLayoutToFile(const FileName: string;
  const Capture: TProc<TVittixDBGridLayoutState>);
var
  State: TVittixDBGridLayoutState;
  Storage: TVittixDBGridLayoutJsonStorage;
  TargetFile: string;
  TempFile: string;
  BackupFile: string;
  Stream: TFileStream;
begin
  if FileName <> '' then
    TargetFile := FileName
  else if FLayoutStorageFileName <> '' then
    TargetFile := FLayoutStorageFileName
  else if FPersistenceRootPath <> '' then
    TargetFile := TPath.Combine(FPersistenceRootPath, 'layout.json')
  else
    raise EVittixLayoutError.Create(
      'No layout file name: pass FileName, set LayoutStorageFileName, or set PersistenceRootPath');

  // Stage next to the target so the final swap is an atomic same-volume
  // rename: a crash mid-write can then never leave a corrupt layout file.
  if TPath.GetDirectoryName(TargetFile) <> '' then
    ForceDirectories(TPath.GetDirectoryName(TargetFile));
  TempFile := TPath.Combine(TPath.GetDirectoryName(TargetFile),
    '~vittix-' + TPath.GetGUIDFileName(False) + '.tmp');
  BackupFile := TempFile + '.bak';

  State := TVittixDBGridLayoutState.Create;
  try
    try
      if Assigned(Capture) then Capture(State);
      Storage := TVittixDBGridLayoutJsonStorage.Create;
      try
        Stream := TFileStream.Create(TempFile, fmCreate);
        try
          Storage.SaveToStream(State, Stream);
        finally
          Stream.Free;
        end;
      finally
        Storage.Free;
      end;

      // TFile.Replace needs a backup name (an empty one raises before the
      // swap); the backup is deleted again once the swap succeeded.
      if TFile.Exists(TargetFile) then
      begin
        TFile.Replace(TempFile, TargetFile, BackupFile);
        if TFile.Exists(BackupFile) then
          try TFile.Delete(BackupFile) except end;
      end
      else
        TFile.Move(TempFile, TargetFile);
    except
      // Never leave the staged temp file behind on failure.
      on E: Exception do
      begin
        if TFile.Exists(TempFile) then
          try TFile.Delete(TempFile) except end;
        raise;
      end;
    end;
  finally
    State.Free;
  end;
end;

procedure TVittixControllerPersistence.LoadLayoutFromStream(Stream: TStream;
  const Apply: TProc<TVittixDBGridLayoutState>);
var
  State: TVittixDBGridLayoutState;
  Storage: IVittixDBGridLayoutStorage;
begin
  if not Assigned(Stream) then Exit;
  Storage := TVittixDBGridLayoutJsonStorage.Create;
  State := Storage.LoadFromStream(Stream);
  try
    if Assigned(Apply) then Apply(State);
  finally
    State.Free;
  end;
end;

procedure TVittixControllerPersistence.LoadLayoutFromFile(const FileName: string;
  const Apply: TProc<TVittixDBGridLayoutState>);
var
  Storage: TVittixDBGridLayoutJsonStorage;
  SourceFile: string;
  Stream: TFileStream;
  State: TVittixDBGridLayoutState;
begin
  if FileName <> '' then
    SourceFile := FileName
  else if FLayoutStorageFileName <> '' then
    SourceFile := FLayoutStorageFileName
  else if FPersistenceRootPath <> '' then
    SourceFile := TPath.Combine(FPersistenceRootPath, 'layout.json')
  else
    raise EVittixLayoutError.Create(
      'No layout file name: pass FileName, set LayoutStorageFileName, or set PersistenceRootPath');
  if not FileExists(SourceFile) then Exit;

  Storage := TVittixDBGridLayoutJsonStorage.Create;
  try
    Stream := TFileStream.Create(SourceFile, fmOpenRead or fmShareDenyWrite);
    try
      State := Storage.LoadFromStream(Stream);
      try
        if Assigned(Apply) then Apply(State);
      finally
        State.Free;
      end;
    finally
      Stream.Free;
    end;
  finally
    Storage.Free;
  end;
end;

class procedure TVittixControllerPersistence.CaptureColumns(Grid: TDBGrid;
  Columns: TVittixDBGridColumns; State: TVittixDBGridLayoutState;
  FooterVisible, AlternatingRowColors: Boolean; AlternateRowColor: TColor;
  const ActiveFilterSetName: string);
var
  I: Integer;
  Col: TColumn;
  Info: TVittixDBGridColumnInfo;
  Item: TVittixDBGridLayoutColumnState;
begin
  if (State = nil) or not Assigned(Grid) then Exit;
  State.Clear;
  State.WidthPpi := VITTIX_LAYOUT_STORAGE_PPI;
  State.FooterVisible := FooterVisible;
  State.AlternatingRowColors := AlternatingRowColors;
  State.AlternateRowColor := AlternateRowColor;
  State.ActiveFilterSetName := ActiveFilterSetName;
  for I := 0 to Grid.Columns.Count - 1 do
  begin
    Col := Grid.Columns[I];
    if (Col = nil) or (Col.FieldName = '') then Continue;
    Item.FieldName := Col.FieldName;
    Item.DisplayIndex := Col.Index;
    Item.Width := NormalizeWidth(Col.Width, Grid.CurrentPPI);
    Item.Visible := Col.Visible;
    // Schema v2 defaults for columns without ColumnInfo
    Item.WordWrap := False;
    Item.HeaderBandPath := '';
    Item.Pinned := False;
    Item.PinnedRight := False;
    Item.TitleCaption := '';
    Item.DisplayFormat := '';
    Item.ExportInclude := True;
    Item.ExportCaption := '';
    Item.EditorKind := 'veNone';
    Item.PickItems := '';
    Item.HasMin := False;
    Item.MinValue := 0;
    Item.HasMax := False;
    Item.MaxValue := 0;
    Item.Required := False;
    Item.DecimalPlaces := -1;
    Info := Columns.FindByFieldName(Col.FieldName);
    if Assigned(Info) then
    begin
      Item.SortOrder := Info.SortOrder;
      Item.SortIndex := Info.SortIndex;
      Item.AggregationType := Info.AggregationType;
      Item.FooterText := Info.FooterText;
      Item.SummaryExpression := Info.SummaryExpression;
      Item.WordWrap := Info.WordWrap;
      Item.HeaderBandPath := Info.HeaderBandPath;
      Item.CellConditionsJson := CellConditionsToJson(Info.CellConditions);
      Item.Pinned := Info.Pinned;
      Item.PinnedRight := Info.PinnedRight;
      Item.TitleCaption := Info.TitleCaption;
      Item.DisplayFormat := Info.DisplayFormat;
      Item.ExportInclude := Info.ExportInclude;
      Item.ExportCaption := Info.ExportCaption;
      Item.EditorKind := GetEnumName(TypeInfo(TVittixEditorKind),
        Ord(Info.EditorKind));
      Item.PickItems := Info.PickItems;
      Item.HasMin := Info.HasMin;
      Item.MinValue := Info.MinValue;
      Item.HasMax := Info.HasMax;
      Item.MaxValue := Info.MaxValue;
      Item.Required := Info.Required;
      Item.DecimalPlaces := Info.DecimalPlaces;
    end;
    State.Columns.Add(Item);
  end;
end;

class procedure TVittixControllerPersistence.ApplyColumns(Grid: TDBGrid;
  Columns: TVittixDBGridColumns; State: TVittixDBGridLayoutState;
  const Moved: TProc<TColumn, Integer, Integer>);
var I, J: Integer; Item: TVittixDBGridLayoutColumnState;
  Col: TColumn; Info: TVittixDBGridColumnInfo; OldIndex: Integer;
begin
  if (State = nil) or (Grid = nil) then Exit;
  for I := 0 to State.Columns.Count - 1 do
  begin
    Item := State.Columns[I];
    Col := nil;
    for J := 0 to Grid.Columns.Count - 1 do
      if SameText(Grid.Columns[J].FieldName, Item.FieldName) then
      begin Col := Grid.Columns[J]; Break end;
    if Col = nil then Continue;
    Col.Width := ScaleStoredWidth(Item.Width, State.WidthPpi, Grid.CurrentPPI);
    Col.Visible := Item.Visible;
    OldIndex := Col.Index;
    if OldIndex <> Item.DisplayIndex then
    begin
      Col.Index := Item.DisplayIndex;
      if Assigned(Moved) then Moved(Col, OldIndex, Item.DisplayIndex);
    end;
    Info := Columns.FindByFieldName(Item.FieldName);
    if Assigned(Info) then
    begin
      Info.SortOrder := Item.SortOrder;
      Info.SortIndex := Item.SortIndex;
      Info.AggregationType := Item.AggregationType;
      Info.FooterText := Item.FooterText;
      Info.SummaryExpression := Item.SummaryExpression;
      Info.WordWrap := Item.WordWrap;
      Info.HeaderBandPath := Item.HeaderBandPath;
      CellConditionsFromJson(Info.CellConditions, Item.CellConditionsJson);
      Info.Pinned := Item.Pinned;
      Info.PinnedRight := Item.PinnedRight;
      Info.TitleCaption := Item.TitleCaption;
      Info.DisplayFormat := Item.DisplayFormat;
      Info.ExportInclude := Item.ExportInclude;
      Info.ExportCaption := Item.ExportCaption;
      // Editor configuration; an unknown enum name falls back to veNone.
      case GetEnumValue(TypeInfo(TVittixEditorKind), Item.EditorKind) of
        1: Info.EditorKind := vePickList;
        2: Info.EditorKind := veLookup;
        3: Info.EditorKind := veMaskedNumber;
      else
        Info.EditorKind := veNone;
      end;
      Info.PickItems := Item.PickItems;
      Info.HasMin := Item.HasMin;
      Info.MinValue := Item.MinValue;
      Info.HasMax := Item.HasMax;
      Info.MaxValue := Item.MaxValue;
      Info.Required := Item.Required;
      Info.DecimalPlaces := Item.DecimalPlaces;
      // Push the v2 overrides onto the live objects. An empty
      // TitleCaption/DisplayFormat leaves the current value untouched
      // (a layout cannot know the application's default).
      if Info.TitleCaption <> '' then
        Col.Title.Caption := Info.TitleCaption;
      ApplyColumnDisplayFormat(Col, Info.DisplayFormat);
    end;
  end;
end;

class procedure TVittixControllerPersistence.ApplyColumnDisplayFormat(AColumn: TColumn;
  const AFormat: string);
begin
  if (AFormat = '') or not Assigned(AColumn) or not Assigned(AColumn.Field) then
    Exit;

  if AColumn.Field is TNumericField then
    TNumericField(AColumn.Field).DisplayFormat := AFormat
  else if AColumn.Field is TDateTimeField then
    TDateTimeField(AColumn.Field).DisplayFormat := AFormat;
end;

end.
