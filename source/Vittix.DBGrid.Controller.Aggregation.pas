unit Vittix.DBGrid.Controller.Aggregation;

interface

uses
  System.SysUtils,
  Data.DB,
  Vittix.DBGrid.Controller.State,
  Vittix.DBGrid.Provider;

type
  // Aggregation that does not use the loaded buffer: independent data scopes,
  // scoped recalculation and server-side footer totals. The footer refresh
  // cycle that decides between them belongs to the controller.
  TVittixControllerAggregation = class
  private
    FState: TVittixControllerState;
    FEnsureBinding: TProc;
    FOpeningScope: Boolean;
  public
    constructor Create(AState: TVittixControllerState;
      const AEnsureBinding: TProc);
    function OpenDataScope(AScope: TVittixDataScope;
      const AContinue: TFunc<Boolean> = nil): TDataSet;
    procedure RecalculateScopedAggregation(AScope: TVittixDataScope);
    function ServerAggregateRefresh: Boolean;
  end;

implementation

uses
  System.Variants,
  Data.FmtBcd,
  Vcl.DBGrids,
  Datasnap.DBClient,
  Vittix.DBGrid,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Filter.Engine,
  Vittix.DBGrid.Aggregation.Engine,
  Vittix.DBGrid.Exact.Aggregation,
  Vittix.DBGrid.Diagnostics,
  Vittix.DBGrid.Paging.DataSet;

constructor TVittixControllerAggregation.Create(AState: TVittixControllerState;
  const AEnsureBinding: TProc);
begin
  inherited Create;
  FState := AState;
  FEnsureBinding := AEnsureBinding;
end;

function TVittixControllerAggregation.OpenDataScope(AScope: TVittixDataScope;
  const AContinue: TFunc<Boolean>): TDataSet;
var
  ScopeProvider: IVittixDataScopeProvider;
  View, Captured: TDataSet;
  LocalFilter: TVittixDBGridFilterEngine;
  Marks: TArray<TBookmark>;
  Reason: string;
  I: Integer;
  WasUpdating, WasBusy, Independent: Boolean;
  SourceField, TargetField: TField;
  procedure CopyDisplayFields;
  var K: Integer; Source, Target: TField;
  begin
    for K := 0 to FState.Dataset.FieldCount - 1 do
    begin
      Source := FState.Dataset.Fields[K]; Target := View.FindField(Source.FieldName);
      if Target = nil then Continue;
      if (Source is TNumericField) and (Target is TNumericField) then
        TNumericField(Target).DisplayFormat := TNumericField(Source).DisplayFormat
      else if (Source is TDateTimeField) and (Target is TDateTimeField) then
        TDateTimeField(Target).DisplayFormat := TDateTimeField(Source).DisplayFormat
      else if (Source is TSQLTimeStampField) and (Target is TSQLTimeStampField) then
        TSQLTimeStampField(Target).DisplayFormat := TSQLTimeStampField(Source).DisplayFormat;
      if (Source is TBooleanField) and (Target is TBooleanField) then
        TBooleanField(Target).DisplayValues := TBooleanField(Source).DisplayValues;
    end;
  end;
begin
  Result := nil;
  if FOpeningScope then raise EVittixDataScopeError.Create('A scope acquisition is already running');
  FEnsureBinding();
  if (FState.Dataset = nil) or not FState.Dataset.Active then raise EVittixDataScopeError.Create('Scope source is not active');
  if FState.Dataset.State in dsEditModes then raise EVittixDataScopeError.Create('Post or cancel the edit before a scoped operation');
  if (FState.AggregationEngine <> nil) and FState.AggregationEngine.ExactFilterInvalid and
    (AScope <> vdsEntireDataset) then
    raise EVittixDataScopeError.Create('Correct and reapply the invalid filter before a scoped operation');
  if (AScope = vdsSelectedRows) and (FState.Grid is TVittixDBGrid) then
    TVittixDBGrid(FState.Grid).ValidateRowSelection;
  if AScope = vdsDefault then AScope := vdsCurrentPage;
  WasUpdating := FState.Updating; WasBusy := FState.AggregationBusy;
  FOpeningScope := True; FState.Updating := True; FState.AggregationBusy := True;
  View := nil; LocalFilter := nil; Independent := False;
  try
    if AScope in [vdsCurrentPage, vdsSelectedRows] then
    begin
      if AScope = vdsSelectedRows then
      begin
        SetLength(Marks, FState.Grid.SelectedRows.Count);
        for I := 0 to High(Marks) do Marks[I] := Copy(FState.Grid.SelectedRows.Items[I]);
      end;
      View := VittixCaptureDataScope(FState.Dataset, AScope, Marks, AContinue);
    end
    else
    begin
      if Supports(FState.Provider, IVittixDataScopeProvider, ScopeProvider) then
      begin
        Independent := True;
        if not ScopeProvider.OpenDataScope(FState.Dataset, AScope, AContinue, View, Reason) then
          raise EVittixDataScopeError.Create(Reason);
      end
      else if Supports(FState.Dataset, IVittixDataScopeProvider, ScopeProvider) then
      begin
        Independent := True;
        if not ScopeProvider.OpenDataScope(FState.Dataset, AScope, AContinue, View, Reason) then
          raise EVittixDataScopeError.Create(Reason);
      end
      else
      begin
        // Unknown dataset families cannot prove that a loaded buffer is the
        // entire source. Native client containers are intrinsically complete.
        if not ((FState.Dataset.ClassType = TClientDataSet) or
          (FState.Dataset.QualifiedClassName = 'FireDAC.Comp.Client.TFDMemTable')) then
          raise EVittixDataScopeError.Create('Full-dataset scope requires a scope-capable provider/dataset');
        View := VittixCaptureDataScope(FState.Dataset, AScope, nil, AContinue);
      end;
      if View = nil then raise EVittixDataScopeError.Create('Scope provider returned no dataset');
      CopyDisplayFields;
      if AScope = vdsFilteredDataset then
      begin
        if Independent and Assigned(FState.FilterEngine) and FState.FilterEngine.HasApplicationFilter then
          raise EVittixDataScopeError.Create('Application dataset refinements cannot be replayed on an independent scope');
        if not FState.ServerFilterActive and FState.HasGridFilterConditions then
        begin
          for I := 0 to FState.Dataset.FieldCount - 1 do
          begin
            SourceField := FState.Dataset.Fields[I];
            if (SourceField.FieldKind <> fkData) or Assigned(SourceField.OnGetText) then
              raise EVittixDataScopeError.Create('Scoped filtering requires stored fields without display callbacks');
            TargetField := View.FindField(SourceField.FieldName);
            if Assigned(TargetField) and (SourceField is TNumericField) and (TargetField is TNumericField) then
              TNumericField(TargetField).DisplayFormat := TNumericField(SourceField).DisplayFormat;
          end;
          LocalFilter := TVittixDBGridFilterEngine.Create(View, TVittixDBGrid(FState.Grid).ColumnInfo);
          LocalFilter.NumericMode := FState.FilterNumericMode;
          LocalFilter.GlobalSearchIncludeMemo := FState.GlobalSearchIncludeMemo;
          LocalFilter.OnValidateFilter := FState.OnValidateFilter;
          LocalFilter.SetFilterGroups(FState.FilterEngine.GetStoredGroups);
          LocalFilter.GlobalSearchText := FState.FilterEngine.GlobalSearchText;
          LocalFilter.IsFieldVisible :=
            function(AFieldName: string): Boolean
            var Col: TColumn;
            begin
              Col := FState.FindColumnByFieldName(AFieldName);
              Result := (Col = nil) or Col.Visible;
            end;
          LocalFilter.Active := True;
          Captured := VittixCaptureDataScope(View, vdsFilteredDataset, nil, AContinue);
          FreeAndNil(LocalFilter);
          View.Free;
          View := Captured;
        end;
      end;
    end;
    CopyDisplayFields;
    Result := View;
    View := nil;
  finally
    try LocalFilter.Free
    finally
      try View.Free
      finally
        FState.AggregationBusy := WasBusy; FState.Updating := WasUpdating; FOpeningScope := False;
      end;
    end;
  end;
end;

procedure TVittixControllerAggregation.RecalculateScopedAggregation(AScope: TVittixDataScope);
var
  View: TDataSet;
  Columns: TVittixDBGridColumns;
  Calculation: TVittixDBGridAggregationEngine;
  Exact: TArray<TVittixExactAggResult>;
  I: Integer;
  Generation: UInt64;
  Field: TField;
  HasRequests: Boolean;
begin
  FState.AggregationEngine.Clear;
  Generation := FState.DataScopeGeneration;
  View := nil; Columns := nil; Calculation := nil;
  try
    Columns := TVittixDBGridColumns.Create(nil);
    Columns.Assign(TVittixDBGrid(FState.Grid).ColumnInfo);
    TVittixDBGridAggregationEngine.ValidateSummarySources(FState.Dataset, Columns);
    HasRequests := False;
    for I := 0 to Columns.Count - 1 do
      if Columns[I].SummaryExpression <> '' then HasRequests := True
      else if Columns[I].AggregationType <> vatNone then
      begin
        HasRequests := True;
        Field := FState.Dataset.FindField(Columns[I].FieldName);
        if (Field = nil) or (Field.FieldKind <> fkData) then
          raise EVittixDataScopeError.Create('Scoped aggregation requires stored source fields');
        if (FState.AggregationNumericMode = vanExact) and
          (Columns[I].AggregationType <> vatCount) and not IsTrustedStoredNumericField(Field) then
          raise EVittixDataScopeError.Create('Scoped exact aggregation requires trusted native numeric sources');
      end;
    if not HasRequests then Exit;
    View := OpenDataScope(AScope);
    Calculation := TVittixDBGridAggregationEngine.Create(View, Columns);
    Calculation.NumericMode := FState.AggregationNumericMode;
    Calculation.ExactAvgOutputScale := FState.ExactAvgOutputScale;
    Calculation.Recalculate;
    if (FState.DataScopeGeneration <> Generation) or (Columns.Count <> TVittixDBGrid(FState.Grid).ColumnInfo.Count) then
      raise EVittixDataScopeError.Create('Scope changed during calculation');
    for I := 0 to Columns.Count - 1 do
      if not SameText(Columns[I].FieldName, TVittixDBGrid(FState.Grid).ColumnInfo[I].FieldName) or
        (Columns[I].AggregationType <> TVittixDBGrid(FState.Grid).ColumnInfo[I].AggregationType) or
        (Columns[I].SummaryExpression <> TVittixDBGrid(FState.Grid).ColumnInfo[I].SummaryExpression) then
        raise EVittixDataScopeError.Create('Aggregate mapping changed during calculation');
    if FState.AggregationNumericMode = vanExact then
    begin
      SetLength(Exact, Columns.Count);
      for I := 0 to Columns.Count - 1 do
      begin
        Exact[I].FieldName := Columns[I].FieldName;
        Exact[I].AggType := Columns[I].AggregationType;
        Exact[I].Result := Calculation.GetExactAggregation(Columns[I]);
      end;
      FState.AggregationEngine.ApplyExactProviderResults(Exact);
    end
    else
      for I := 0 to Columns.Count - 1 do TVittixDBGrid(FState.Grid).ColumnInfo[I].Aggregation := Columns[I].Aggregation;
    for I := 0 to Columns.Count - 1 do
      if Columns[I].SummaryExpression <> '' then
        FState.AggregationEngine.ApplySummaryResult(TVittixDBGrid(FState.Grid).ColumnInfo[I],
          Columns[I].SummaryExpression, Calculation.GetExactAggregation(Columns[I]), Calculation.GetSummaryError(Columns[I]));
  finally Calculation.Free; Columns.Free; View.Free end;
end;

function TVittixControllerAggregation.ServerAggregateRefresh: Boolean;
var
  Requests: TArray<TVittixAggRequest>;
  Results: TArray<TVittixAggResult>;
  I: Integer;
  Info: TVittixDBGridColumnInfo;
  Completed: TArray<TVittixAggregation>;
  LegacyRequests: TArray<TVittixAggRequest>;
  Used: TArray<Boolean>;
  Targets: TArray<TVittixDBGridColumnInfo>;
  Source: TDataSet;
  Engine: TVittixDBGridAggregationEngine;
  Provider: IVittixDataProvider;
  Generation: UInt64;
  Match, K: Integer;
  Present: Boolean;
  Field: TField;
  ExactProvider: IVittixExactAggregateProvider;
  ScopedProvider: IVittixScopedAggregateProvider;
  BoundProvider: IVittixBoundDataProvider;
  UseScoped, ExplicitScope: Boolean;
  OperationScope: TVittixDataScope;
  ScopeReason: string;
  ExactResults: TArray<TVittixExactAggResult>;
  ExactRequests: TArray<TVittixAggRequest>;
  ExactAcc: TVittixExactAccumulator;
  J: Integer;

  procedure CheckScope;
  begin
    if (FState.Dataset <> Source) or (FState.AggregationEngine <> Engine) or
       (FState.Provider <> Provider) or (FState.DataScopeGeneration <> Generation) then
      raise EVittixProviderError.Create('Aggregate scope changed during provider execution');
  end;
begin
  // Server-side footer aggregates: one SELECT COUNT/SUM/... against the
  // same WHERE the provider applied. A failed authoritative server scope
  // must never be replaced by a possibly limited client fetch.
  Result := False;
  if (FState.AggregationEngine <> nil) and FState.AggregationEngine.HasSummaryExpressions then
  begin
    if (FState.FilterMode <> vcmClient) or FState.ServerFilterActive or
      ((FState.Provider <> nil) and (FState.AggregationScope in [vdsFilteredDataset, vdsEntireDataset])) then
    begin
      FState.AggregationEngine.Clear;
      raise EVittixDataScopeError.Create('Summary expressions require an explicit client/current-page or selected scope');
    end;
    Exit;
  end;
  if FState.Provider = nil then Exit;
  SetLength(Requests, 0);
  SetLength(Targets, 0);
  if Assigned(FState.Grid) then
    for I := 0 to TVittixDBGrid(FState.Grid).ColumnInfo.Count - 1 do
    begin
      Info := TVittixDBGrid(FState.Grid).ColumnInfo[I];
      if Info.AggregationType <> vatNone then
      begin
        SetLength(Requests, Length(Requests) + 1);
        Requests[High(Requests)].FieldName := Info.FieldName;
        Requests[High(Requests)].AggType := Info.AggregationType;
        SetLength(Targets, Length(Requests));
        Targets[High(Targets)] := Info;
      end;
    end;
  if Length(Requests) = 0 then
    Exit(False);

  ExplicitScope := FState.AggregationScope in [vdsFilteredDataset, vdsEntireDataset];
  OperationScope := FState.AggregationScope;
  if not ExplicitScope then OperationScope := vdsFilteredDataset;
  UseScoped := Supports(FState.Provider, IVittixScopedAggregateProvider, ScopedProvider) and
    ((ExplicitScope and ((OperationScope = vdsEntireDataset) or FState.ServerFilterActive or not FState.HasGridFilterConditions)) or
     (not ExplicitScope and not FState.ServerFilterActive and (FState.FilterMode <> vcmClient) and not FState.HasGridFilterConditions));
  if ExplicitScope and not UseScoped then Exit;
  if not FState.ServerFilterActive and not UseScoped then Exit;
  // With no server WHERE and no requested scope, a provider bound to another
  // dataset has no authority over these totals.
  if not ExplicitScope and not FState.ServerFilterActive and
    Supports(FState.Provider, IVittixBoundDataProvider, BoundProvider) and
    not BoundProvider.IsBoundTo(FState.Dataset) then Exit;
  if (OperationScope = vdsFilteredDataset) and Assigned(FState.FilterEngine) and FState.FilterEngine.HasApplicationFilter then
  begin
    FState.AggregationEngine.Clear;
    raise EVittixDataScopeError.Create('Application filters require an explicit local/current-page scope');
  end;
  if UseScoped and not ScopedProvider.CanAggregateScope(FState.Dataset, OperationScope, ScopeReason) then
  begin
    // Select the independent full-cursor plan before executing any SQL. A
    // failed aggregate execution never changes plan or substitutes page rows.
    RecalculateScopedAggregation(OperationScope);
    Exit(True);
  end;

  TVittixDBGridDiagnostics.Inc(vdcServerAggregateCalls);

  Source := FState.Dataset;
  Engine := FState.AggregationEngine;
  Provider := FState.Provider;
  Generation := FState.DataScopeGeneration;
  if Assigned(FState.AggregationEngine) and
     (FState.AggregationEngine.NumericMode = vanExact) then
  begin
    FState.AggregationEngine.Clear;
    try
      if UseScoped or Supports(FState.Provider, IVittixExactAggregateProvider) then
      begin
        if not UseScoped then ExactProvider := FState.Provider as IVittixExactAggregateProvider;
        // Request exact SUM/count metadata so the engine's selected AVG
        // scale and half-even policy also apply to server results. The
        // existing provider interface and direct-provider AVG stay intact.
        ExactRequests := Copy(Requests);
        for I := 0 to High(ExactRequests) do
          if ExactRequests[I].AggType = vatAvg then
            ExactRequests[I].AggType := vatSum;
        if UseScoped then
          Present := ScopedProvider.FetchScopedExactAggregates(OperationScope, ExactRequests, ExactResults)
        else Present := ExactProvider.FetchExactAggregates(ExactRequests, ExactResults);
        if Present then
        begin
          CheckScope;
          for I := 0 to High(Requests) do
            if Requests[I].AggType = vatAvg then
              for J := 0 to High(ExactResults) do
                if SameText(ExactResults[J].FieldName, Requests[I].FieldName) and
                   (ExactResults[J].AggType = vatSum) then
                begin
                  if ExactResults[J].Result.Status = veasValid then
                  begin
                    ExactAcc.Clear;
                    case ExactResults[J].Result.Kind of
                      veakInt64: ExactAcc.AddInt(Int64(ExactResults[J].Result.Value));
                      veakCurrency: ExactAcc.AddCurrency(Currency(ExactResults[J].Result.Value));
                      veakDecimal: ExactAcc.AddBcd(VarToBcd(ExactResults[J].Result.Value));
                      veakApproximate: ExactAcc.AddApprox(Double(ExactResults[J].Result.Value));
                    else
                      ExactAcc.MarkUnsupported;
                    end;
                    ExactAcc.SetCounts(ExactResults[J].Result.NonNullCount,
                      ExactResults[J].Result.NullCount);
                    ExactResults[J].Result := ExactAcc.Finish(3, FState.ExactAvgOutputScale);
                  end;
                  ExactResults[J].AggType := vatAvg;
                  Break;
                end;
          FState.AggregationEngine.ApplyExactProviderResults(ExactResults);
          Result := True;
          Exit;
        end;
      end;
    except
      // A failed server scope must never be replaced by a possibly partial
      // local fetch. Keep dirty for retry and preserve the original error.
      if Assigned(FState.AggregationEngine) then FState.AggregationEngine.Clear;
      raise;
    end;
    FState.AggregationEngine.MarkExactProviderUnsupported;
    // This is a final result, not permission for Refresh to publish a
    // client aggregate for a provider whose exact capability is unknown.
    Exit(True);
  end;

  FState.AggregationEngine.Clear;
  LegacyRequests := Copy(Requests);
  for I := 0 to High(LegacyRequests) do
    if LegacyRequests[I].AggType = vatAvg then LegacyRequests[I].AggType := vatSum;
  if UseScoped then
    Present := ScopedProvider.FetchScopedAggregates(OperationScope, LegacyRequests, Results)
  else Present := Provider.FetchAggregates(LegacyRequests, Results);
  if not Present then
    raise EVittixProviderError.Create('Provider cannot supply aggregates for the authoritative server scope');
  CheckScope;
  if Length(Results) <> Length(Requests) then
    raise EVittixProviderError.Create('Incomplete provider aggregate results');
  SetLength(Used, Length(Results));
  SetLength(Completed, Length(Requests));
  for I := 0 to High(Requests) do
  begin
    Present := False;
    for K := 0 to TVittixDBGrid(FState.Grid).ColumnInfo.Count - 1 do
      if TVittixDBGrid(FState.Grid).ColumnInfo[K] = Targets[I] then
      begin
        Present := SameText(Targets[I].FieldName, Requests[I].FieldName) and
          (Targets[I].AggregationType = Requests[I].AggType);
        Break;
      end;
    if not Present then
      raise EVittixProviderError.Create('Aggregate columns changed during provider execution');
    Match := -1;
    for J := 0 to High(Results) do
      if not Used[J] and SameText(Results[J].FieldName, LegacyRequests[I].FieldName) and
         (Results[J].AggType = LegacyRequests[I].AggType) then
      begin
        Match := J;
        Break;
      end;
    if Match < 0 then raise EVittixProviderError.Create('Missing provider aggregate mapping');
    Used[Match] := True;
    if (Results[Match].Count < 0) or (Results[Match].NullCount < 0) or
       (Results[Match].NullCount > Results[Match].Count) then
      raise EVittixProviderError.Create('Invalid provider aggregate counts');
    Field := FState.Dataset.FindField(Requests[I].FieldName);
    Completed[I] := TVittixDBGridAggregationEngine.MapLegacyProviderValue(
      Field, Requests[I].AggType, Results[Match].Value,
      Int64(Results[Match].Count) - Results[Match].NullCount, Results[Match].NullCount);
  end;
  // No public record changes until all values, counts and mappings succeeded.
  for I := 0 to High(Completed) do Targets[I].Aggregation := Completed[I];
  Result := True;
end;

end.
