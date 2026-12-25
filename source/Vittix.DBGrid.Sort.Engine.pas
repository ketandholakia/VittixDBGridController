unit Vittix.DBGrid.Sort.Engine;

interface

uses
  System.Classes,
  System.SysUtils,
  System.TypInfo,
  System.StrUtils,
  System.Generics.Collections,
  System.Generics.Defaults,
  Data.DB,
  Vcl.DBGrids,
  Datasnap.DBClient,
  Vittix.DBGrid.ColumnInfo;

const
  TEMP_CLIENT_DATASET_INDEX = '__VITTIX_SORT__';
  LINK_CLIENT_DATASET_INDEX = '__VITTIX_LINK__';

type
  // Raised when sorting cannot be applied to the bound dataset (no
  // IndexFieldNames property) instead of silently doing nothing.
  EVittixSortError = class(Exception);

  TFieldValidationEvent = procedure(const FieldName: string; Found: Boolean) of object;

  /// <summary>
  /// Logic-only dataset sorting engine.
  /// Uses IndexFieldNames property (FireDAC / ClientDataSet style).
  /// Supports single and multi-column sorting.
  /// </summary>
  TVittixDBGridSortEngine = class
  private
    FDataSet: TDataSet;
    FColumns: TVittixDBGridColumns;
    FTempIndexCreated: Boolean;
    FAppliedValid: Boolean;
    FSortChanging: Boolean; // the original state is captured, so undo is possible
    FOnFieldValidation: TFieldValidationEvent;
    // False while a server provider owns sorting: ApplySorting becomes a
    // no-op (the sort state on the columns is still maintained) and the
    // controller routes the ORDER BY instead.
    FClientApplyEnabled: Boolean;
    FGenerationSource: TDataSource;
    FAppliedGeneration: Int64;
    FSeenGeneration: Int64;
    procedure SetClientApplyEnabled(Value: Boolean);

    function DataSetSupportsIndexFieldNames: Boolean;
    function BuildIndexFieldNames: string;
    function OwnSortInForce: Boolean;
    function DetailLinkFields: TArray<string>;
    procedure DropTempIndex(const ALinkFields: string);
    procedure CaptureOriginalIndexState;
    procedure RestoreOriginalIndexState;
    procedure ApplyClientDataSetSorting;
    procedure NormalizeSortIndices;

  public
    constructor Create(ADataSet: TDataSet; AColumns: TVittixDBGridColumns);

    procedure ApplySorting;
    procedure ClearSorting;
    /// <summary>Takes IndexFieldNames off the dataset while the server sorts,
    /// remembering an index the application had set.</summary>
    procedure SuspendClientIndex;
    /// <summary>Puts back the index the application had before the grid
    /// sorted. An index the grid did not replace is left alone.</summary>
    procedure RestoreClientIndex;
    procedure ToggleSort(AColumn: TColumn; MultiColumn: Boolean = False);
    function GetSortSummaryText: string;

    property OnFieldValidation: TFieldValidationEvent read FOnFieldValidation write FOnFieldValidation;

    /// <summary>When False (server sort active) ApplySorting does nothing
    /// and the controller generates the ORDER BY; the column sort state is
    /// still maintained by ToggleSort. Default True.</summary>
    property ClientApplyEnabled: Boolean read FClientApplyEnabled write SetClientApplyEnabled;
  end;

implementation

uses
  Vittix.DBGrid.Diagnostics;

type
  // IndexName is protected on TCustomClientDataSet (public only on
  // TClientDataSet). Cracking lets the engine switch indexes directly on
  // any ClientDataSet descendant (TFDMemTable uses the RTTI path)
  // instead of going through RTTI.
  TVittixCDSAccess = class(TCustomClientDataSet);

  TVittixSortActivationLink = class(TDataLink)
  protected
    procedure ActiveChanged; override;
  end;

  // One unnamed, non-streamed observer per dataset, owned by that dataset.
  // It outlives engine teardown during activation notifications: removing a
  // datasource during TDataSet.DataEvent would invalidate its source loop.
  TVittixSortActivationSource = class(TDataSource)
  private
    FLink: TDataLink;
    FGeneration: Int64;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
  end;

type
  // What the application had set before the grid sorted, and what the grid put
  // in its place. Owned by the dataset, because the engine is recreated while
  // its sort is still in force.
  TVittixSortIndexMemory = class(TComponent)
  public
    OriginalName: string;
    OriginalFields: string;
    AppliedFields: string;
    Suspended: Boolean;
  end;

function SortIndexMemory(ADataSet: TDataSet;
  ACreate: Boolean): TVittixSortIndexMemory;
var
  I: Integer;
begin
  Result := nil;
  if ADataSet = nil then Exit;
  for I := 0 to ADataSet.ComponentCount - 1 do
    if ADataSet.Components[I] is TVittixSortIndexMemory then
      Exit(TVittixSortIndexMemory(ADataSet.Components[I]));
  if ACreate then
    Result := TVittixSortIndexMemory.Create(ADataSet);
end;

constructor TVittixSortActivationSource.Create(AOwner: TComponent);
begin
  inherited;
  AutoEdit := False;
  FLink := TVittixSortActivationLink.Create;
  FLink.DataSource := Self;
  DataSet := AOwner as TDataSet;
end;

destructor TVittixSortActivationSource.Destroy;
begin
  FLink.Free;
  inherited;
end;

procedure TVittixSortActivationLink.ActiveChanged;
var
  Memory: TVittixSortIndexMemory;
begin
  inherited;
  Inc(TVittixSortActivationSource(DataSource).FGeneration);
  // ClientDataSet runtime indexes are absent from saved data packets.
  // Do not leave their transient name configured for the next Open.
  if Assigned(DataSet) and not DataSet.Active and
     (DataSet is TCustomClientDataSet) and
     ((TVittixCDSAccess(DataSet).IndexName = TEMP_CLIENT_DATASET_INDEX) or
      (TVittixCDSAccess(DataSet).IndexName = LINK_CLIENT_DATASET_INDEX)) then
  begin
    TVittixCDSAccess(DataSet).IndexName := '';
    // The application's own fields come back; a linked detail dataset cannot
    // even open without them.
    Memory := SortIndexMemory(DataSet, False);
    if Assigned(Memory) and (Memory.OriginalFields <> '') then
      TCustomClientDataSet(DataSet).IndexFieldNames := Memory.OriginalFields;
  end;
end;

procedure TVittixDBGridSortEngine.SetClientApplyEnabled(Value: Boolean);
begin
  if FClientApplyEnabled <> Value then
    FAppliedValid := False;
  FClientApplyEnabled := Value;
end;

{ TVittixDBGridSortEngine }

constructor TVittixDBGridSortEngine.Create(
  ADataSet: TDataSet;
  AColumns: TVittixDBGridColumns);
var
  I: Integer;
begin
  inherited Create;
  FDataSet := ADataSet;
  FColumns := AColumns;
  FTempIndexCreated := False;
  FClientApplyEnabled := True;
  if FDataSet is TCustomClientDataSet then
  begin
    for I := 0 to FDataSet.ComponentCount - 1 do
      if FDataSet.Components[I] is TVittixSortActivationSource then
      begin
        FGenerationSource := TDataSource(FDataSet.Components[I]);
        Break;
      end;
    if not Assigned(FGenerationSource) then
      FGenerationSource := TVittixSortActivationSource.Create(FDataSet);
    FSeenGeneration := -1;
  end;
end;

function TVittixDBGridSortEngine.DataSetSupportsIndexFieldNames: Boolean;
begin
  // Check if the dataset has the 'IndexFieldNames' string property.
  // This supports TClientDataSet, TFDMemTable, TFDQuery, etc.
  Result :=
    Assigned(FDataSet) and
    (GetPropInfo(FDataSet.ClassInfo, 'IndexFieldNames') <> nil);
end;

procedure TVittixDBGridSortEngine.NormalizeSortIndices;
var
  Sorted: TList<TVittixDBGridColumnInfo>;
  I: Integer;
begin
  Sorted := TList<TVittixDBGridColumnInfo>.Create;
  try
    // Collect all currently sorted columns
    for I := 0 to FColumns.Count - 1 do
      if FColumns[I].SortOrder <> vsoNone then
        Sorted.Add(FColumns[I]);

    // Sort them by their current SortIndex to maintain relative order
    Sorted.Sort(
      TComparer<TVittixDBGridColumnInfo>.Construct(
        function(const L, R: TVittixDBGridColumnInfo): Integer
        begin
          Result := L.SortIndex - R.SortIndex;
        end
      )
    );

    // Re-assign indices sequentially (0, 1, 2...)
    // This removes gaps if a column was removed from sorting
    for I := 0 to Sorted.Count - 1 do
      Sorted[I].SortIndex := I;
  finally
    Sorted.Free;
  end;
end;

function TVittixDBGridSortEngine.BuildIndexFieldNames: string;
var
  Sorted: TList<TVittixDBGridColumnInfo>;
  Parts: TStringList;
  Info: TVittixDBGridColumnInfo;
  I: Integer;
begin
  Result := '';

  Sorted := TList<TVittixDBGridColumnInfo>.Create;
  Parts := TStringList.Create;
  try
    Parts.Delimiter := ';'; // FireDAC/Midas standard separator
    Parts.StrictDelimiter := True; // Avoid quoting unless necessary

    for I := 0 to FColumns.Count - 1 do
      if FColumns[I].SortOrder <> vsoNone then
        Sorted.Add(FColumns[I]);

    if Sorted.Count = 0 then Exit;

    // Sort by priority
    Sorted.Sort(
      TComparer<TVittixDBGridColumnInfo>.Construct(
        function(const L, R: TVittixDBGridColumnInfo): Integer
        begin
          Result := L.SortIndex - R.SortIndex;
        end
      )
    );

    for Info in Sorted do
    begin
      // Validation: Skip if field doesn't exist in dataset
      if FDataSet.FindField(Info.FieldName) = nil then
      begin
        if Assigned(FOnFieldValidation) then
          FOnFieldValidation(Info.FieldName, False);
        Continue;
      end;

      case Info.SortOrder of
        vsoAsc:
          Parts.Add(Info.FieldName);
        vsoDesc:
          // ":D" is the standard suffix for FireDAC and some Midas versions.
          // If using ADO, this might need to be changed to " DESC" via a property.
          Parts.Add(Info.FieldName + ':D'); 
      end;
    end;

    Result := Parts.DelimitedText;
  finally
    Parts.Free;
    Sorted.Free;
  end;
end;

procedure TVittixDBGridSortEngine.ApplySorting;
var
  IndexFields: string;
  I: Integer;
  DiagScope: TVittixDiagScope;
begin
  // Server sort owns the ORDER BY while disabled; the column state is
  // kept so the UI arrows stay correct and a fallback can re-apply.
  if not FClientApplyEnabled then Exit;
  if not Assigned(FDataSet) or not FDataSet.Active then Exit;
  if FDataSet.State in dsEditModes then
    raise EInvalidOp.Create('Post or cancel the dataset edit before sorting');

  TVittixDBGridDiagnostics.Inc(vdcSortCalls);
  DiagScope := TVittixDiagScope.Start(vdtSortElapsed);
  FSortChanging := False;
  try
    if FDataSet is TCustomClientDataSet then
      if FSeenGeneration <> TVittixSortActivationSource(FGenerationSource).FGeneration then
      begin
        FAppliedValid := False;
        FTempIndexCreated := False;
        FSeenGeneration := TVittixSortActivationSource(FGenerationSource).FGeneration;
      end;
    try
      if FDataSet is TCustomClientDataSet then
      begin
        ApplyClientDataSetSorting;
        Exit;
      end;

      if not DataSetSupportsIndexFieldNames then
      begin
        // A request to actually sort must fail loudly: silently doing nothing
        // made the grid appear sorted while the data stayed unsorted. Clearing
        // (no sort configured) stays a harmless no-op here.
        for I := 0 to FColumns.Count - 1 do
          if FColumns[I].SortOrder <> vsoNone then
            raise EVittixSortError.CreateFmt(
              '%s does not support index-based sorting (no IndexFieldNames ' +
              'property). Use a dataset that publishes IndexFieldNames, such ' +
              'as TClientDataSet or a FireDAC dataset.', [FDataSet.ClassName]);
        Exit;
      end;

      IndexFields := BuildIndexFieldNames;
      if IndexFields = '' then
      begin
        RestoreClientIndex;
        Exit;
      end;

      CaptureOriginalIndexState;
      FSortChanging := True;
      FDataSet.DisableControls;
      try
        // Use RTTI to set the property safely
        SetPropValue(FDataSet, 'IndexFieldNames', IndexFields);
        // Read back: the dataset may normalize the text.
        SortIndexMemory(FDataSet, True).AppliedFields :=
          GetPropValue(FDataSet, 'IndexFieldNames', True);
      finally
        FDataSet.EnableControls;
      end;
    except
      FAppliedValid := False;
      if FSortChanging then
        RestoreOriginalIndexState;
      raise;
    end;
  finally
    DiagScope.Stop;
  end;
end;

function TVittixDBGridSortEngine.OwnSortInForce: Boolean;
var
  Memory: TVittixSortIndexMemory;
begin
  Result := False;
  if not Assigned(FDataSet) then Exit;
  if FDataSet is TCustomClientDataSet then
    Exit(SameText(TVittixCDSAccess(FDataSet).IndexName, TEMP_CLIENT_DATASET_INDEX));
  if not DataSetSupportsIndexFieldNames then Exit;
  Memory := SortIndexMemory(FDataSet, False);
  Result := Assigned(Memory) and (Memory.AppliedFields <> '') and
    SameText(GetPropValue(FDataSet, 'IndexFieldNames', True), Memory.AppliedFields);
end;

procedure TVittixDBGridSortEngine.CaptureOriginalIndexState;
var
  Memory: TVittixSortIndexMemory;
  Fields: string;
begin
  // While our own sort is in force the remembered state is still the
  // application's; reading it again would record ours.
  if not Assigned(FDataSet) or OwnSortInForce then Exit;

  Memory := SortIndexMemory(FDataSet, True);
  Fields := '';
  if DataSetSupportsIndexFieldNames then
    Fields := GetPropValue(FDataSet, 'IndexFieldNames', True);
  if not (Memory.Suspended and (Fields = '')) then
  begin
    Memory.OriginalFields := Fields;
    Memory.OriginalName := '';
    if FDataSet is TCustomClientDataSet then
      Memory.OriginalName := TVittixCDSAccess(FDataSet).IndexName;
  end;
  Memory.Suspended := False;
end;

procedure TVittixDBGridSortEngine.SuspendClientIndex;
var
  Memory: TVittixSortIndexMemory;
  Fields: string;
begin
  if not DataSetSupportsIndexFieldNames then Exit;
  Fields := GetPropValue(FDataSet, 'IndexFieldNames', True);
  if Fields = '' then Exit;
  Memory := SortIndexMemory(FDataSet, True);
  if not OwnSortInForce then
  begin
    Memory.OriginalFields := Fields;
    Memory.OriginalName := '';
  end;
  Memory.AppliedFields := '';
  Memory.Suspended := True;
  FDataSet.DisableControls;
  try
    SetPropValue(FDataSet, 'IndexFieldNames', '');
  finally
    FDataSet.EnableControls;
  end;
end;

procedure TVittixDBGridSortEngine.RestoreClientIndex;
var
  Memory: TVittixSortIndexMemory;
begin
  if not Assigned(FDataSet) then Exit;
  Memory := SortIndexMemory(FDataSet, False);
  if OwnSortInForce or
     (Assigned(Memory) and Memory.Suspended and
      DataSetSupportsIndexFieldNames and
      (GetPropValue(FDataSet, 'IndexFieldNames', True) = '')) then
    RestoreOriginalIndexState;
  if Assigned(Memory) then
    Memory.Suspended := False;
end;

function TVittixDBGridSortEngine.DetailLinkFields: TArray<string>;
var
  ClientDataSet: TVittixCDSAccess;
  Memory: TVittixSortIndexMemory;
  Text: string;
  I, Count: Integer;
begin
  // A master link positions the detail through the leading fields of its
  // index, so a sort index has to begin with the same fields.
  Result := nil;
  ClientDataSet := TVittixCDSAccess(FDataSet);
  if (ClientDataSet.MasterSource = nil) or (Trim(ClientDataSet.MasterFields) = '') then
    Exit;
  Count := Length(ClientDataSet.MasterFields.Split([';'], TStringSplitOptions.ExcludeEmpty));
  Memory := SortIndexMemory(FDataSet, True);
  Text := Memory.OriginalFields;
  if (Text = '') and (Memory.OriginalName <> '') then
  begin
    ClientDataSet.IndexDefs.Update;
    I := ClientDataSet.IndexDefs.IndexOf(Memory.OriginalName);
    if I >= 0 then
      Text := ClientDataSet.IndexDefs[I].Fields;
  end;
  Result := Text.Split([';'], TStringSplitOptions.ExcludeEmpty);
  if Length(Result) < Count then
    raise EVittixSortError.CreateFmt(
      '%s is linked to a master dataset, but its index does not name the link ' +
      'fields. Set IndexFieldNames to the detail link fields first.',
      [FDataSet.ClassName]);
  SetLength(Result, Count);
end;

procedure TVittixDBGridSortEngine.DropTempIndex(const ALinkFields: string);
var
  ClientDataSet: TVittixCDSAccess;
begin
  // MIDAS answers IndexFieldNames with any existing index that starts with
  // those fields - possibly our own, which could then not be deleted. So the
  // dataset first moves to no index or, for a linked detail (which cannot do
  // without its link fields), to a named index on just those.
  ClientDataSet := TVittixCDSAccess(FDataSet);
  if ALinkFields = '' then
    ClientDataSet.IndexName := ''
  else
  begin
    try
      ClientDataSet.AddIndex(LINK_CLIENT_DATASET_INDEX, ALinkFields, []);
    except
      // Left over from the previous sort.
      on E: EDatabaseError do ;
    end;
    ClientDataSet.IndexName := LINK_CLIENT_DATASET_INDEX;
  end;
  try
    ClientDataSet.DeleteIndex(TEMP_CLIENT_DATASET_INDEX);
  except
    // Expected when the temp index does not exist yet
    on E: EDatabaseError do ;
  end;
end;

procedure TVittixDBGridSortEngine.RestoreOriginalIndexState;
var
  Memory: TVittixSortIndexMemory;
  OriginalName, OriginalFields: string;
begin
  if not Assigned(FDataSet) then
    Exit;
  Memory := SortIndexMemory(FDataSet, False);
  OriginalName := '';
  OriginalFields := '';
  if Assigned(Memory) then
  begin
    OriginalName := Memory.OriginalName;
    OriginalFields := Memory.OriginalFields;
    Memory.AppliedFields := '';
  end;

  if FDataSet is TCustomClientDataSet then
  begin
    TCustomClientDataSet(FDataSet).DisableControls;
    try
      DropTempIndex(string.Join(';', DetailLinkFields));
      // IndexName and IndexFieldNames share one setting: writing either
      // clears the other, so only the one that was in use is written.
      if OriginalName <> '' then
        try
          TVittixCDSAccess(FDataSet).IndexName := OriginalName;
        except
          // The application has deleted that index meanwhile.
          on E: EDatabaseError do
            TCustomClientDataSet(FDataSet).IndexFieldNames := '';
        end
      else
        TCustomClientDataSet(FDataSet).IndexFieldNames := OriginalFields;
      FTempIndexCreated := False;
      FAppliedValid := False;
    finally
      TCustomClientDataSet(FDataSet).EnableControls;
    end;
  end
  else if DataSetSupportsIndexFieldNames then
  begin
    FDataSet.DisableControls;
    try
      SetPropValue(FDataSet, 'IndexFieldNames', OriginalFields);
    finally
      FDataSet.EnableControls;
    end;
  end;
end;

procedure TVittixDBGridSortEngine.ApplyClientDataSetSorting;
var
  Sorted: TList<TVittixDBGridColumnInfo>;
  Fields: TStringList;
  DescFields: TStringList;
  ClientDataSet: TCustomClientDataSet;
  Info: TVittixDBGridColumnInfo;
  I: Integer;
  EffectiveIndex: TIndexDef;
  LinkFields: TArray<string>;
  Links: string;
begin
  ClientDataSet := TCustomClientDataSet(FDataSet);
  Sorted := TList<TVittixDBGridColumnInfo>.Create;
  Fields := TStringList.Create;
  DescFields := TStringList.Create;
  try
    Fields.Delimiter := ';';
    Fields.StrictDelimiter := True;
    DescFields.Delimiter := ';';
    DescFields.StrictDelimiter := True;

    for I := 0 to FColumns.Count - 1 do
      if FColumns[I].SortOrder <> vsoNone then
        Sorted.Add(FColumns[I]);

    if Sorted.Count = 0 then
    begin
      RestoreClientIndex;
      Exit;
    end;

    Sorted.Sort(
      TComparer<TVittixDBGridColumnInfo>.Construct(
        function(const L, R: TVittixDBGridColumnInfo): Integer
        begin
          Result := L.SortIndex - R.SortIndex;
        end
      )
    );

    CaptureOriginalIndexState;
    LinkFields := DetailLinkFields;
    for I := 0 to High(LinkFields) do
      Fields.Add(LinkFields[I]);
    Links := Fields.DelimitedText;

    for Info in Sorted do
    begin
      if FDataSet.FindField(Info.FieldName) = nil then
      begin
        if Assigned(FOnFieldValidation) then
          FOnFieldValidation(Info.FieldName, False);
        Continue;
      end;

      // A link field holds one value in all the rows shown.
      if Fields.IndexOf(Info.FieldName) >= 0 then Continue;
      Fields.Add(Info.FieldName);
      if Info.SortOrder = vsoDesc then
        DescFields.Add(Info.FieldName);
    end;

    if Fields.Count = Length(LinkFields) then
    begin
      // Nothing left to sort by.
      RestoreClientIndex;
      Exit;
    end;

    // Inspect the effective index, including its definition. An external
    // IndexName/IndexFieldNames switch or replacement of our named index
    // must not be mistaken for a successfully applied request.
    if FAppliedValid and FTempIndexCreated and
       (FAppliedGeneration = TVittixSortActivationSource(FGenerationSource).FGeneration) and
       (TVittixCDSAccess(ClientDataSet).IndexName = TEMP_CLIENT_DATASET_INDEX) and
       (ClientDataSet.IndexFieldNames = '') then
    begin
      TVittixCDSAccess(ClientDataSet).IndexDefs.Update;
      EffectiveIndex := nil;
      I := TVittixCDSAccess(ClientDataSet).IndexDefs.IndexOf(TEMP_CLIENT_DATASET_INDEX);
      if I >= 0 then
        EffectiveIndex := TVittixCDSAccess(ClientDataSet).IndexDefs[I];
      if Assigned(EffectiveIndex) and
         SameText(EffectiveIndex.Fields, Fields.DelimitedText) and
         (((EffectiveIndex.Options = []) and
           SameText(EffectiveIndex.DescFields, DescFields.DelimitedText)) or
          ((EffectiveIndex.Options = [ixDescending]) and
           SameText(Fields.DelimitedText, DescFields.DelimitedText))) and
         (EffectiveIndex.CaseInsFields = '') then
      begin
        TVittixDBGridDiagnostics.Inc(vdcSortSkipped);
        Exit;
      end;
    end;

    FAppliedValid := False;
    ClientDataSet.DisableControls;
    FSortChanging := True;
    try
      DropTempIndex(Links);

      TVittixDBGridDiagnostics.Inc(vdcSortIndexBuilds);
      ClientDataSet.AddIndex(
        TEMP_CLIENT_DATASET_INDEX,
        Fields.DelimitedText,
        [],
        DescFields.DelimitedText
      );
      TVittixCDSAccess(ClientDataSet).IndexName := TEMP_CLIENT_DATASET_INDEX;
      FTempIndexCreated := True;
      FAppliedValid := True;
      FAppliedGeneration := TVittixSortActivationSource(FGenerationSource).FGeneration;
    finally
      ClientDataSet.EnableControls;
    end;
  finally
    DescFields.Free;
    Fields.Free;
    Sorted.Free;
  end;
end;

procedure TVittixDBGridSortEngine.ClearSorting;
var
  I: Integer;
begin
  if not Assigned(FColumns) then Exit;

  // Reset internal state
  for I := 0 to FColumns.Count - 1 do
  begin
    FColumns[I].SortOrder := vsoNone;
    FColumns[I].SortIndex := -1;
  end;

  if not Assigned(FDataSet) or not FDataSet.Active then Exit;

  RestoreClientIndex;

  FTempIndexCreated := False;
  FAppliedValid := False;
end;

procedure TVittixDBGridSortEngine.ToggleSort(
  AColumn: TColumn;
  MultiColumn: Boolean);
var
  Info: TVittixDBGridColumnInfo;
  I: Integer;
  SavedOrders: TArray<TVittixSortOrder>;
  SavedIndexes: TArray<Integer>;
begin
  if not Assigned(AColumn) then Exit;

  Info := FColumns.FindByFieldName(AColumn.FieldName);
  if Info = nil then Exit;

  // Snapshot the sort state: when ApplySorting fails (unsupported dataset,
  // dataset error) the column metadata must roll back too, otherwise the
  // grid shows a sort arrow over unsorted data.
  SetLength(SavedOrders, FColumns.Count);
  SetLength(SavedIndexes, FColumns.Count);
  for I := 0 to FColumns.Count - 1 do
  begin
    SavedOrders[I] := FColumns[I].SortOrder;
    SavedIndexes[I] := FColumns[I].SortIndex;
  end;

  try
    // Single-column sort: clear everything else first
    if not MultiColumn then
    begin
      for I := 0 to FColumns.Count - 1 do
        if FColumns[I] <> Info then
        begin
          FColumns[I].SortOrder := vsoNone;
          FColumns[I].SortIndex := -1;
        end;
    end;

    // Tri-state toggle: None -> Asc -> Desc -> None
    case Info.SortOrder of
      vsoNone: Info.SortOrder := vsoAsc;
      vsoAsc:  Info.SortOrder := vsoDesc;
      vsoDesc: Info.SortOrder := vsoNone;
    end;

    // Assign sort index for new sort items
    if Info.SortOrder = vsoNone then
      Info.SortIndex := -1
    else if Info.SortIndex < 0 then
      // Assign temporary high index; Normalize will compact it
      Info.SortIndex := FColumns.Count + 1;

    NormalizeSortIndices;
    ApplySorting;
  except
    for I := 0 to FColumns.Count - 1 do
    begin
      FColumns[I].SortOrder := SavedOrders[I];
      FColumns[I].SortIndex := SavedIndexes[I];
    end;
    // Restore the prior effective order as well as its indicators. Keep
    // the original exception if recovery itself is unavailable.
    try
      ApplySorting;
    except
      // If even the previous order cannot be recovered, do not advertise
      // it as effective. The original failing request still propagates.
      for I := 0 to FColumns.Count - 1 do
      begin
        FColumns[I].SortOrder := vsoNone;
        FColumns[I].SortIndex := -1;
      end;
    end;
    raise;
  end;
end;

function TVittixDBGridSortEngine.GetSortSummaryText: string;
var
  Parts: TStringList;
  I: Integer;
begin
  Result := '';
  if not Assigned(FColumns) then Exit;

  Parts := TStringList.Create;
  try
    for I := 0 to FColumns.Count - 1 do
      if FColumns[I].SortOrder <> vsoNone then
        Parts.Add(Format('%s:%s#%d', [
          FColumns[I].FieldName,
          IfThen(FColumns[I].SortOrder = vsoAsc, 'A', 'D'),
          FColumns[I].SortIndex
        ]));
    Result := Parts.CommaText;
  finally
    Parts.Free;
  end;
end;

end.
