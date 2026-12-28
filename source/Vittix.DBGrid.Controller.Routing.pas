unit Vittix.DBGrid.Controller.Routing;

interface

uses
  System.SysUtils,
  Data.DB,
  Vittix.DBGrid.Controller.State,
  Vittix.DBGrid.Filter.Engine,
  Vittix.DBGrid.Provider;

type
  // var-parameter callbacks cannot be expressed with TProc<>.
  TVittixRoutingErrorProc = reference to procedure(E: Exception;
    var Handled: Boolean);

  // Decides whether filtering and sorting run on the server provider or in the
  // client engines, and keeps the dataset consistent when that changes. Events
  // and the footer refresh cycle belong to the controller.
  TVittixControllerRouting = class
  private
    FState: TVittixControllerState;
    FEnsureBinding, FRefresh, FExactInvalid: TProc;
    FLinkDataSet: TFunc<TDataSet>;
    FFallback: TProc<string>;
    FError: TVittixRoutingErrorProc;
    FPendingRoute: Boolean;
    function CollectFieldInfos: TArray<TVittixSQLFieldInfo>;
    function CollectSortColumns: TArray<TVittixSortColumn>;
    procedure RestoreClientFiltering(const AReason: string;
      AFireFallback: Boolean);
    procedure ApplyExactServerFiltering(const AGroups: TVittixFilterConditionGroups;
      const AGlobalSearch: string);
    procedure ApplyClientFiltering;
  public
    constructor Create(AState: TVittixControllerState;
      const AEnsureBinding, ARefresh, AExactInvalid: TProc;
      const ALinkDataSet: TFunc<TDataSet>; const AFallback: TProc<string>;
      const AError: TVittixRoutingErrorProc);
    procedure UpdateServerHint(const AText: string);
    procedure DeactivateServerState;
    procedure SetProvider(const Value: IVittixDataProvider);
    procedure RefreshFiltering;
    procedure RefreshSorting;
    /// <summary>A server filter change arrived during a dataset edit and is
    /// still waiting for the post or cancel.</summary>
    property PendingRoute: Boolean read FPendingRoute;
  end;

implementation

uses
  Vittix.DBGrid.Strings, System.TypInfo,
  Vcl.DBGrids,
  Vittix.DBGrid,
  Vittix.DBGrid.ColumnInfo;

constructor TVittixControllerRouting.Create(AState: TVittixControllerState;
  const AEnsureBinding, ARefresh, AExactInvalid: TProc;
  const ALinkDataSet: TFunc<TDataSet>; const AFallback: TProc<string>;
  const AError: TVittixRoutingErrorProc);
begin
  inherited Create;
  FState := AState;
  FEnsureBinding := AEnsureBinding;
  FRefresh := ARefresh;
  FExactInvalid := AExactInvalid;
  FLinkDataSet := ALinkDataSet;
  FFallback := AFallback;
  FError := AError;
end;

function TVittixControllerRouting.CollectFieldInfos: TArray<TVittixSQLFieldInfo>;
var
  I: Integer;
  Col: TColumn;
begin
  SetLength(Result, 0);
  if not Assigned(FState.Dataset) or not FState.Dataset.Active then
    Exit;
  for I := 0 to FState.Dataset.Fields.Count - 1 do
  begin
    SetLength(Result, Length(Result) + 1);
    Result[High(Result)].Name := FState.Dataset.Fields[I].FieldName;
    Result[High(Result)].DataType := FState.Dataset.Fields[I].DataType;
    // Mirror the client global-search visibility rule
    // (FilterEngine.IsFieldVisible): a field whose column is hidden does
    // not participate in the server global search.
    Col := FState.FindColumnByFieldName(FState.Dataset.Fields[I].FieldName);
    Result[High(Result)].Hidden := Assigned(Col) and (not Col.Visible);
    var Field := FState.Dataset.Fields[I];
    Result[High(Result)].CustomDisplayText := Assigned(Field.OnGetText) or
      ((Field is TNumericField) and
       ((TNumericField(Field).DisplayFormat <> '') or
        (TNumericField(Field).EditFormat <> '')));
  end;
end;

function TVittixControllerRouting.CollectSortColumns: TArray<TVittixSortColumn>;
var
  Infos: TArray<TVittixDBGridColumnInfo>;
  I, J, Count: Integer;
  Info: TVittixDBGridColumnInfo;
begin
  // Same ordering rule as the client sort engine: SortIndex ascending.
  SetLength(Infos, 0);
  if Assigned(FState.Grid) then
    for I := 0 to TVittixDBGrid(FState.Grid).ColumnInfo.Count - 1 do
      if TVittixDBGrid(FState.Grid).ColumnInfo[I].SortOrder <> vsoNone then
      begin
        SetLength(Infos, Length(Infos) + 1);
        Infos[High(Infos)] := TVittixDBGrid(FState.Grid).ColumnInfo[I];
      end;
  for I := 1 to High(Infos) do
    for J := I downto 1 do
      if Infos[J].SortIndex < Infos[J - 1].SortIndex then
      begin
        Info := Infos[J];
        Infos[J] := Infos[J - 1];
        Infos[J - 1] := Info;
      end;

  SetLength(Result, Length(Infos));
  Count := 0;
  for I := 0 to High(Infos) do
  begin
    Result[Count].FieldName := Infos[I].FieldName;
    Result[Count].Descending := Infos[I].SortOrder = vsoDesc;
    Inc(Count);
  end;
end;

procedure TVittixControllerRouting.UpdateServerHint(const AText: string);
begin
  if Assigned(FState.FooterPanel) then
    FState.FooterPanel.SetServerHint(AText);
end;

procedure TVittixControllerRouting.ApplyClientFiltering;
begin
  // The client engine takes over with the same texts (the per-column Info
  // texts and the stored groups stay in place).
  if FState.Updating then Exit;
  if Assigned(FState.FilterEngine) and
     Assigned(FState.Dataset) and FState.Dataset.Active then
  begin
    FState.Updating := True;
    try
    if not FState.FilterEngine.Active then
      FState.FilterEngine.Active := True
    else
      FState.FilterEngine.ApplyFilter;
    if Assigned(FState.AggregationEngine) then
      FState.AggregationEngine.SetExactFilterInvalid(False);
    finally
      FState.Updating := False;
    end;
    FState.AggregationDirty := True;
    FRefresh();
  end;
end;

procedure TVittixControllerRouting.RestoreClientFiltering(
  const AReason: string; AFireFallback: Boolean);
begin
  if FState.ServerFilterActive then
  begin
    if Assigned(FState.Provider) then
    try
      FState.Provider.ClearFilter;
    except
      // This is already the way out of a failure, so it must not raise:
      // give up the server state altogether. The reason is reported below.
      FState.Provider.RestoreOriginal;
      FState.ServerSortActive := False;
      if Assigned(FState.SortEngine) then
        FState.SortEngine.ClientApplyEnabled := True;
    end;
    FState.ServerFilterActive := False;
  end;
  ApplyClientFiltering;
  FState.AggregationDirty := True;
  FRefresh();

  if AReason <> '' then
    UpdateServerHint(SVittixFooterFallback)
  else
    UpdateServerHint('');
  if AFireFallback and (AReason <> '') then
    FFallback(AReason);
end;

procedure TVittixControllerRouting.DeactivateServerState;
begin
  // Mode switched back to client (or teardown): everything back to the
  // application's original SQL and the client engine.
  if Assigned(FState.Provider) then
    FState.Provider.RestoreOriginal;
  FState.ServerFilterActive := False;
  FState.ServerSortActive := False;
  if Assigned(FState.SortEngine) then
    FState.SortEngine.ClientApplyEnabled := True;
  UpdateServerHint('');
end;

procedure TVittixControllerRouting.SetProvider(const Value: IVittixDataProvider);
begin
  if FState.Provider = Value then Exit;

  // A provider swap while the server path is live must not leave the old
  // wrapper SQL on the dataset.
  if FState.ServerFilterActive or FState.ServerSortActive then
  begin
    if Assigned(FState.Provider) then
      FState.Provider.RestoreOriginal;
    FState.ServerFilterActive := False;
    FState.ServerSortActive := False;
    if Assigned(FState.SortEngine) then
      FState.SortEngine.ClientApplyEnabled := True;
    ApplyClientFiltering;
    UpdateServerHint('');
  end;
  FState.Provider := Value;
end;

procedure TVittixControllerRouting.ApplyExactServerFiltering(
  const AGroups: TVittixFilterConditionGroups; const AGlobalSearch: string);
var
  ExactProvider: IVittixExactFilterProvider;
  Provider: IVittixDataProvider;
  Source: TDataSet;
  Fields: TArray<TVittixSQLFieldInfo>;
  Reason: string;
begin
  try
    Provider := FState.Provider;
    Source := FState.Dataset;
    if not Supports(Provider, IVittixExactFilterProvider, ExactProvider) then
      raise EVittixExactFilterError.Create(
        'The provider does not implement exact server filtering');
    if Assigned(FState.OnValidateFilter) or
      (Assigned(FState.FilterEngine) and FState.FilterEngine.HasApplicationFilter) then
      raise EVittixExactFilterError.Create(
        'Application filter callbacks/refinements require client evaluation');
    if not Provider.CanHandle(Source) then
      raise EVittixExactFilterError.Create(Provider.GetLastFallbackReason);
    Fields := CollectFieldInfos;
    if not ExactProvider.CanApplyExactFilter(AGroups, AGlobalSearch, Fields, Reason) then
      raise EVittixExactFilterError.Create(Reason);
    // Suppress intermediate close/open and hook-detach refreshes. The
    // completed provider scope becomes authoritative before totals resume.
    FState.Updating := True;
    FState.AggregationBusy := True;
    try
      if Assigned(FState.FilterEngine) then FState.FilterEngine.Active := False;
      if not ExactProvider.ApplyExactFilter(AGroups, AGlobalSearch, Fields) then
        raise EVittixExactFilterError.Create(Provider.GetLastFallbackReason);
      if (FState.Provider <> Provider) or (FState.Dataset <> Source) or
        (FLinkDataSet() <> Source) or not Source.Active then
        raise EVittixExactFilterError.Create('Dataset/provider changed during exact filter apply');
      FState.ServerFilterActive := True;
      if Assigned(FState.AggregationEngine) then
        FState.AggregationEngine.SetExactFilterInvalid(False);
      FState.AggregationDirty := True;
      UpdateServerHint(Format(SVittixFooterExactServer,
        [Provider.GetDialectName]));
    finally
      FState.AggregationBusy := False;
      FState.Updating := False;
    end;
  except
    FExactInvalid();
    raise;
  end;
end;

procedure TVittixControllerRouting.RefreshFiltering;
var
  Groups, ColumnGroup: TVittixFilterConditionGroups;
  GlobalSearch: string;
  Mode: TVittixFilterMode;
  Reason: string;
  Handled: Boolean;
  HasCondition, Applied: Boolean;
  G, C: Integer;
begin
  if FState.Updating then Exit;
  FEnsureBinding();
  if (FState.Grid is TVittixDBGrid) and (TVittixDBGrid(FState.Grid).DetailView <> nil) then
    TVittixDBGrid(FState.Grid).DetailView.InvalidateRows;

  Mode := FState.FilterMode;
  if Mode = vcmClient then
  begin
    if FState.ServerFilterActive or FState.ServerSortActive then
    begin
      DeactivateServerState;
      ApplyClientFiltering;
      FState.AggregationDirty := True;
      FRefresh();
    end
    else
      // Pure client mode: keep the engine in step with the active
      // conditions (column texts, stored groups, global search).
      ApplyClientFiltering;
    Exit;
  end;

  // A running edit defers the re-query exactly like the aggregation
  // refresh does; DataLinkRecordChanged routes it after the post/cancel.
  if Assigned(FState.Dataset) and (FState.Dataset.State in dsEditModes) then
  begin
    FPendingRoute := True;
    Exit;
  end;
  FPendingRoute := False;

  if not (Assigned(FState.Dataset) and FState.Dataset.Active) then
    Exit;

  // Conditions: an applied filter set's groups win; otherwise the classic
  // per-column texts form one AND-group.
  Groups := nil;
  GlobalSearch := '';
  if Assigned(FState.FilterEngine) then
  begin
    Groups := FState.FilterEngine.GetStoredGroups;
    if Length(Groups) = 0 then
      Groups := FState.FilterEngine.GetColumnConditions;
    GlobalSearch := FState.FilterEngine.GlobalSearchText;
  end;

  HasCondition := GlobalSearch <> '';
  if not HasCondition then
    for G := 0 to High(Groups) do
      for C := 0 to High(Groups[G]) do
        if Trim(Groups[G][C].FilterText) <> '' then
        begin
          HasCondition := True;
          Break;
        end;

  if HasCondition and (FState.FilterNumericMode = vfnExact) then
  begin
    ApplyExactServerFiltering(Groups, GlobalSearch);
    Exit;
  end;

  if not HasCondition then
  begin
    // Nothing to filter: drop the server WHERE (sort survives) and let
    // the client side be the no-filter baseline.
    if FState.ServerFilterActive then
    begin
      if Assigned(FState.Provider) then
        FState.Provider.ClearFilter;
      FState.ServerFilterActive := False;
    end;
    ApplyClientFiltering;
    UpdateServerHint('');
    Exit;
  end;

  if FState.Provider = nil then
  begin
    if Mode = vcmServer then
      RestoreClientFiltering('no provider assigned', True)
    else
      RestoreClientFiltering('', False);
    Exit;
  end;

  if not FState.Provider.CanHandle(FState.Dataset) then
  begin
    Reason := FState.Provider.GetLastFallbackReason;
    if Reason = '' then
      Reason := 'the provider cannot handle this dataset';
    RestoreClientFiltering(Reason, True);
    Exit;
  end;

  // The client validation hook belongs to the client engine; server mode
  // would silently skip it, so those setups stay client-side.
  if Assigned(FState.OnValidateFilter) then
  begin
    RestoreClientFiltering(
      'an OnValidateFilter hook requires client-side evaluation', True);
    Exit;
  end;

  try
    FState.Updating := True; FState.AggregationBusy := True;
    try
      if Assigned(FState.FilterEngine) then FState.FilterEngine.Active := False;
      Applied := FState.Provider.ApplyFilter(Groups, GlobalSearch, CollectFieldInfos);
      if Applied then
      begin
        FState.ServerFilterActive := True;
        if Assigned(FState.AggregationEngine) then FState.AggregationEngine.SetExactFilterInvalid(False);
        FState.AggregationDirty := True;
        UpdateServerHint(Format(SVittixFooterServer, [FState.Provider.GetDialectName]));
      end;
    finally FState.AggregationBusy := False; FState.Updating := False end;
    if not Applied then RestoreClientFiltering(FState.Provider.GetLastFallbackReason, True);
  except
    on E: Exception do
    begin
      if Mode = vcmAuto then
      begin
        // Auto mode degrades to the client engine instead of raising
        // through the grid event handlers - the fallback event carries
        // the failure (failing wrap, dead connection, ...).
        RestoreClientFiltering('error: ' + E.Message, True);
        Exit;
      end;
      Handled := False;
      FError(E, Handled);
      if not Handled then
        raise;
      RestoreClientFiltering('error: ' + E.Message, True);
    end;
  end;
end;

procedure TVittixControllerRouting.RefreshSorting;
var
  Columns: TArray<TVittixSortColumn>;
  Fields: TArray<TVittixSQLFieldInfo>;
  Mode: TVittixFilterMode;
  Reason: string;
  Handled, Applied, Unhandled: Boolean;
begin
  if FState.Updating or not Assigned(FState.SortEngine) then Exit;
  if (FState.Grid is TVittixDBGrid) and (TVittixDBGrid(FState.Grid).DetailView <> nil) then
    TVittixDBGrid(FState.Grid).DetailView.InvalidateRows;

  Mode := FState.FilterMode;
  Columns := CollectSortColumns;
  Fields := CollectFieldInfos;

  // Without an active server state, a provider that cannot handle the grid's
  // dataset must not be asked to sort: it would reorder its own query.
  Unhandled := (Mode <> vcmClient) and (FState.Provider <> nil) and
    not FState.ServerSortActive and not FState.ServerFilterActive and
    (Length(Columns) > 0) and not FState.Provider.CanHandle(FState.Dataset);

  if (Mode = vcmClient) or (FState.Provider = nil) or Unhandled then
  begin
    // Client path. An active server sort is torn down first.
    if FState.ServerSortActive then
    begin
      FState.Provider.ClearSort;
      FState.ServerSortActive := False;
    end;
    // Tearing the server sort down re-queries, which can rebuild the engines.
    if not Assigned(FState.SortEngine) then Exit;
    FState.SortEngine.ClientApplyEnabled := True;
    FState.SortEngine.ApplySorting;
    // vcmServer reports the fallback, as filtering does; vcmAuto stays quiet.
    if Unhandled and (Mode = vcmServer) then
      FFallback(FState.Provider.GetLastFallbackReason);
    Exit;
  end;

  // Server path. ApplySorting is a no-op while ClientApplyEnabled is off,
  // so both entry points (ToggleSort, ApplyState) can call here safely.
  if Length(Columns) = 0 then
  begin
    if FState.ServerSortActive then
    begin
      FState.Provider.ClearSort;
      FState.ServerSortActive := False;
      if Assigned(FState.SortEngine) then
        FState.SortEngine.ClientApplyEnabled := not FState.ServerFilterActive;
    end;
    // Also drops a client sort left by a fallback.
    if Assigned(FState.SortEngine) then
      FState.SortEngine.RestoreClientIndex;
    Exit;
  end;

  // A client sort may have left IndexFieldNames on the dataset; it would
  // re-sort the re-opened result client-side and override the ORDER BY.
  FState.SortEngine.SuspendClientIndex;

  try
    FState.Updating := True; FState.AggregationBusy := True;
    try Applied := FState.Provider.ApplySort(Columns, Fields)
    finally FState.AggregationBusy := False; FState.Updating := False end;
    if Applied then
    begin
      FState.ServerSortActive := True;
      FState.SortEngine.ClientApplyEnabled := False;
    end
    else
    begin
      Reason := FState.Provider.GetLastFallbackReason;
      FState.SortEngine.ClientApplyEnabled := True;
      FState.SortEngine.ApplySorting;
      if Mode = vcmAuto then
        FState.SortEngine.ClientApplyEnabled := False;
      FFallback(Reason);
    end;
  except
    on E: Exception do
    begin
      // The failed re-query closed the dataset, which tears the engines
      // down through the data link - FState.SortEngine can be nil here. The
      // rollback restored the last ORDER BY that worked; with none, the
      // server no longer owns the sort.
      FState.ServerSortActive := FState.ServerSortActive and
        Assigned(FState.Dataset) and FState.Dataset.Active and
        (FState.Provider <> nil) and (FState.Provider.GetLastSQLOrderBy <> '');
      if Mode = vcmAuto then
      begin
        // Auto mode falls back to the client sort exactly like the
        // declined-apply path above; the re-raise handling of OnProviderError
        // stays a vcmServer concern.
        if Assigned(FState.SortEngine) then
        begin
          FState.SortEngine.ClientApplyEnabled := True;
          FState.SortEngine.ApplySorting;
          FState.SortEngine.ClientApplyEnabled := False;
        end;
        FFallback('error: ' + E.Message);
        Exit;
      end;
      Handled := False;
      FError(E, Handled);
      if not Handled then
        raise;
      if Assigned(FState.SortEngine) then
      begin
        FState.SortEngine.ClientApplyEnabled := True;
        FState.SortEngine.ApplySorting;
      end;
    end;
  end;
end;

end.
