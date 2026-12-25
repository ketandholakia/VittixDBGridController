unit Vittix.DBGrid.Controller.FilterSets;

interface

uses
  System.SysUtils,
  Vittix.DBGrid.FilterSets,
  Vittix.DBGrid.Filter.Engine,
  Vittix.DBGrid.Controller.State,
  Vittix.DBGrid.Controller.Persistence,
  Vittix.DBGrid.Controller.Routing;

type
  // Saved filter sets as the controller applies them: the active set and its
  // binding to the engine. The set repository and its file belong to
  // TVittixControllerPersistence; application events to the controller.
  TVittixControllerFilterSets = class
  private
    FState: TVittixControllerState;
    FPersistence: TVittixControllerPersistence;
    FRouting: TVittixControllerRouting;
    FRefresh, FLayoutChanged, FLayoutDirty, FChanged: TProc;
    FApplied: TProc<string>;
    FActiveName: string;
    // Condition groups in force without a set name (their set was deleted, or
    // one column was cleared from it). Kept here to survive engine recreation.
    FUnnamedGroups: TVittixFilterConditionGroups;
    function GroupsOf(ASet: TVittixFilterSet): TVittixFilterConditionGroups;
    procedure StoreSetInEngine(ASet: TVittixFilterSet);
    procedure KeepAsUnnamedFilter(const AGroups: TVittixFilterConditionGroups);
  public
    constructor Create(AState: TVittixControllerState;
      APersistence: TVittixControllerPersistence;
      ARouting: TVittixControllerRouting;
      const ARefresh, ALayoutChanged, ALayoutDirty, AChanged: TProc;
      const AApplied: TProc<string>);
    procedure ReapplyActiveFilterSetToEngine;
    procedure UpdateFilterSetHint;
    procedure SaveCurrentFilterAs(const AName: string);
    function ApplyFilterSet(const AName: string): Boolean;
    function DeleteFilterSet(const AName: string): Boolean;
    /// <summary>Removes one column's conditions from the applied filter. What
    /// remains stays in force, but is no longer the named set.</summary>
    procedure RemoveFieldConditions(const AFieldName: string);
    function FilterSetNames: TArray<string>;
    procedure PersistFilterSets;
    /// <summary>Forgets the active set without touching engine or hint.</summary>
    procedure ClearActiveName;
    property ActiveName: string read FActiveName;
  end;

implementation

uses
  Vittix.DBGrid.Strings, Data.DB,
  Vcl.DBGrids,
  Vittix.DBGrid,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.FooterPanel;

constructor TVittixControllerFilterSets.Create(AState: TVittixControllerState;
  APersistence: TVittixControllerPersistence; ARouting: TVittixControllerRouting;
  const ARefresh, ALayoutChanged, ALayoutDirty, AChanged: TProc;
  const AApplied: TProc<string>);
begin
  inherited Create;
  FState := AState;
  FPersistence := APersistence;
  FRouting := ARouting;
  FRefresh := ARefresh;
  FLayoutChanged := ALayoutChanged;
  FLayoutDirty := ALayoutDirty;
  FChanged := AChanged;
  FApplied := AApplied;
end;

procedure TVittixControllerFilterSets.ClearActiveName;
begin
  FActiveName := '';
  FUnnamedGroups := nil;
end;

function TVittixControllerFilterSets.GroupsOf(
  ASet: TVittixFilterSet): TVittixFilterConditionGroups;
var
  G, C: Integer;
begin
  Result := nil;
  if not Assigned(ASet) then Exit;
  SetLength(Result, ASet.GroupCount);
  for G := 0 to ASet.GroupCount - 1 do
  begin
    SetLength(Result[G], ASet[G].ConditionCount);
    for C := 0 to ASet[G].ConditionCount - 1 do
      Result[G][C] := ASet[G][C];
  end;
end;

procedure TVittixControllerFilterSets.StoreSetInEngine(ASet: TVittixFilterSet);
begin
  if Assigned(ASet) and Assigned(FState.FilterEngine) then
    FState.FilterEngine.SetFilterGroups(GroupsOf(ASet));
end;

procedure TVittixControllerFilterSets.KeepAsUnnamedFilter(
  const AGroups: TVittixFilterConditionGroups);
var
  Grid: TVittixDBGrid;
  Info: TVittixDBGridColumnInfo;
  I, C: Integer;
  Mirrored: Boolean;
begin
  FActiveName := '';
  FUnnamedGroups := nil;
  Grid := TVittixDBGrid(FState.Grid);

  // The column texts mirror the first group, as when a set is applied.
  Mirrored := Assigned(Grid);
  if Assigned(Grid) then
  begin
    for I := 0 to Grid.ColumnInfo.Count - 1 do
    begin
      Grid.ColumnInfo[I].FilterText := '';
      Grid.ColumnInfo[I].HasFilter := False;
    end;
    if Length(AGroups) > 0 then
      for C := 0 to High(AGroups[0]) do
      begin
        Info := Grid.ColumnInfo.FindByFieldName(AGroups[0][C].FieldName);
        if (Info = nil) or Info.HasFilter then
        begin
          Mirrored := False;
          Continue;
        end;
        Info.FilterText := AGroups[0][C].FilterText;
        Info.HasFilter := True;
      end;
  end;

  // One group that the columns show completely is an ordinary column filter,
  // which the user can go on editing. Anything else stays in the engine.
  if (Length(AGroups) > 1) or not Mirrored then
    FUnnamedGroups := AGroups;
  if Assigned(FState.FilterEngine) then
    FState.FilterEngine.SetFilterGroups(FUnnamedGroups);
end;

procedure TVittixControllerFilterSets.RemoveFieldConditions(
  const AFieldName: string);
var
  Source, Kept: TVittixFilterConditionGroups;
  G, C, N: Integer;
begin
  if Assigned(FState.FilterEngine) then
    Source := FState.FilterEngine.GetStoredGroups
  else if FActiveName <> '' then
  begin
    FPersistence.EnsureFilterSetListLoaded;
    Source := GroupsOf(FPersistence.FilterSets.FindByName(FActiveName));
  end
  else
    Source := FUnnamedGroups;

  if Length(Source) = 0 then
  begin
    // The column texts alone are in force; they no longer match the set.
    ClearActiveName;
    UpdateFilterSetHint;
    Exit;
  end;

  // A group with no conditions left is dropped: kept, it would accept every
  // row and switch the remaining groups off.
  Kept := nil;
  for G := 0 to High(Source) do
  begin
    N := Length(Kept);
    SetLength(Kept, N + 1);
    for C := 0 to High(Source[G]) do
      if not SameText(Source[G][C].FieldName, AFieldName) then
      begin
        SetLength(Kept[N], Length(Kept[N]) + 1);
        Kept[N][High(Kept[N])] := Source[G][C];
      end;
    if Length(Kept[N]) = 0 then
      SetLength(Kept, N);
  end;
  KeepAsUnnamedFilter(Kept);
  UpdateFilterSetHint;
end;

procedure TVittixControllerFilterSets.ReapplyActiveFilterSetToEngine;
var
  ActiveSet: TVittixFilterSet;
begin
  if FActiveName = '' then
  begin
    if (Length(FUnnamedGroups) = 0) or not Assigned(FState.FilterEngine) then Exit;
    FState.FilterEngine.SetFilterGroups(FUnnamedGroups);
    FRouting.RefreshFiltering;
    if not FState.ServerFilterActive and Assigned(FState.FilterEngine) and
       not FState.FilterEngine.Active then
      FState.FilterEngine.Active := True;
    UpdateFilterSetHint;
    Exit;
  end;
  FPersistence.EnsureFilterSetListLoaded;
  ActiveSet := FPersistence.FilterSets.FindByName(FActiveName);
  if not Assigned(ActiveSet) then
  begin
    // The set vanished (file replaced, set deleted): drop the stale name
    // instead of keeping a filter nobody can see or clear by name.
    FActiveName := '';
    UpdateFilterSetHint;
    Exit;
  end;
  StoreSetInEngine(ActiveSet);
  FRouting.RefreshFiltering;
  if not FState.ServerFilterActive then
  begin
    if Assigned(FState.FilterEngine) and not FState.FilterEngine.Active then
      FState.FilterEngine.Active := True;
  end;
  // The footer panel may have been recreated with the engines: restore its
  // hint for the active set.
  UpdateFilterSetHint;
end;

procedure TVittixControllerFilterSets.SaveCurrentFilterAs(const AName: string);
var
  Set_: TVittixFilterSet;
  Group: TVittixFilterSetGroup;
  Groups: TVittixFilterConditionGroups;
  G, I: Integer;
  Info: TVittixDBGridColumnInfo;
  Grid: TVittixDBGrid;
begin
  if Trim(AName) = '' then
    raise EVittixFilterSetError.Create('A filter set needs a name');

  FPersistence.EnsureFilterSetListLoaded;
  // Read before AddOrUpdate, which empties a set of the same name. Stored
  // groups are the filter in force; the column texts show only the first.
  if Assigned(FState.FilterEngine) then
    Groups := FState.FilterEngine.GetStoredGroups
  else
    Groups := FUnnamedGroups;
  Set_ := FPersistence.FilterSets.AddOrUpdate(Trim(AName));
  for G := 0 to High(Groups) do
  begin
    Group := Set_.AddGroup;
    for I := 0 to High(Groups[G]) do
      Group.AddCondition(Groups[G][I].FieldName, Groups[G][I].FilterText);
  end;

  Grid := TVittixDBGrid(FState.Grid);
  if Length(Groups) = 0 then
    Group := Set_.AddGroup
  else
    Group := nil;
  if Assigned(Group) and Assigned(Grid) then
    for I := 0 to Grid.ColumnInfo.Count - 1 do
    begin
      Info := Grid.ColumnInfo[I];
      if Info.HasFilter and (Trim(Info.FilterText) <> '') then
        Group.AddCondition(Info.FieldName, Info.FilterText);
    end;

  if FPersistence.ResolveFilterSetsFileName <> '' then
    FPersistence.FilterSets.SaveToFile(FPersistence.ResolveFilterSetsFileName);

  // The current filter state IS this set now, so it becomes the active one
  // without re-applying (the engine state already matches group 1).
  FActiveName := Set_.Name;
  FUnnamedGroups := nil;
  UpdateFilterSetHint;
  FChanged();
end;

function TVittixControllerFilterSets.ApplyFilterSet(const AName: string): Boolean;
var
  Set_: TVittixFilterSet;
  Grid: TVittixDBGrid;
  I, C: Integer;
  Info: TVittixDBGridColumnInfo;
  Col: TColumn;
begin
  Result := False;
  if AName = '' then Exit;

  FPersistence.EnsureFilterSetListLoaded;
  Set_ := FPersistence.FilterSets.FindByName(AName);
  if not Assigned(Set_) then Exit;

  Grid := TVittixDBGrid(FState.Grid);

  // Reset the per-column filters first so removed conditions cannot linger.
  if Assigned(Grid) then
    for I := 0 to Grid.ColumnInfo.Count - 1 do
    begin
      Grid.ColumnInfo[I].FilterText := '';
      Grid.ColumnInfo[I].HasFilter := False;
    end;

  // The first group mirrors into the per-column texts so titles, the filter
  // popup and exports reflect it; extra groups live in the engine only.
  if Set_.GroupCount > 0 then
    for C := 0 to Set_[0].ConditionCount - 1 do
    begin
      if not Assigned(Grid) then
        Break;
      Col := FState.FindColumnByFieldName(Set_[0][C].FieldName);
      if not Assigned(Col) then
        Continue;
      Info := Grid.ColumnInfoByColumn(Col);
      if Assigned(Info) then
      begin
        Info.FilterText := Set_[0][C].FilterText;
        Info.HasFilter := True;
      end;
    end;

  if Assigned(FState.FilterEngine) then
  begin
    StoreSetInEngine(Set_);
    // One routing point: server mode wraps the groups into the WHERE,
    // client mode activates/re-applies the engine.
    FRouting.RefreshFiltering;
    if not FState.ServerFilterActive then
    begin
      if FState.FilterEngine.Active and Assigned(FState.Dataset) and FState.Dataset.Active then
        FState.FilterEngine.ApplyFilter
      else
        FState.FilterEngine.Active := True;
    end;
  end;
  // With a closed dataset the engine is absent; the set name is kept and
  // CreateEngines re-binds the groups when the dataset reopens.

  FActiveName := Set_.Name;
  FUnnamedGroups := nil;
  FState.AggregationDirty := True;
  FRefresh();
  FLayoutChanged();
  UpdateFilterSetHint;
  FApplied(Set_.Name);
  FLayoutDirty();
  Result := True;
end;

function TVittixControllerFilterSets.DeleteFilterSet(const AName: string): Boolean;
var
  Groups: TVittixFilterConditionGroups;
begin
  FPersistence.EnsureFilterSetListLoaded;
  Groups := nil;
  if SameText(FActiveName, AName) then
    if Assigned(FState.FilterEngine) then
      Groups := FState.FilterEngine.GetStoredGroups
    else
      Groups := GroupsOf(FPersistence.FilterSets.FindByName(AName));
  Result := FPersistence.FilterSets.Delete(AName);
  if not Result then
    Exit;

  if FPersistence.ResolveFilterSetsFileName <> '' then
    FPersistence.FilterSets.SaveToFile(FPersistence.ResolveFilterSetsFileName);

  if SameText(FActiveName, AName) then
  begin
    // The rows stay filtered, so the filter must stay visible as well.
    if Length(Groups) > 0 then
      KeepAsUnnamedFilter(Groups)
    else
      ClearActiveName;
    UpdateFilterSetHint;
  end;
  FChanged();
end;

procedure TVittixControllerFilterSets.PersistFilterSets;
begin
  FPersistence.EnsureFilterSetListLoaded;
  if FPersistence.ResolveFilterSetsFileName <> '' then
    FPersistence.FilterSets.SaveToFile(FPersistence.ResolveFilterSetsFileName);
end;

function TVittixControllerFilterSets.FilterSetNames: TArray<string>;
var
  I: Integer;
begin
  FPersistence.EnsureFilterSetListLoaded;
  SetLength(Result, FPersistence.FilterSets.Count);
  for I := 0 to FPersistence.FilterSets.Count - 1 do
    Result[I] := FPersistence.FilterSets[I].Name;
end;

procedure TVittixControllerFilterSets.UpdateFilterSetHint;
begin
  if Assigned(FState.FooterPanel) then
  begin
    if FActiveName <> '' then
      FState.FooterPanel.SetFilterSetHint(Format(SVittixFooterFilterSet, [FActiveName]))
    else if Length(FUnnamedGroups) > 0 then
      FState.FooterPanel.SetFilterSetHint(SVittixFooterUnnamedFilter)
    else
      FState.FooterPanel.SetFilterSetHint('');
  end;
end;

end.
