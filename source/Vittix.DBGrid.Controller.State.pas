unit Vittix.DBGrid.Controller.State;

interface

uses
  System.Classes,
  System.SysUtils,
  Vcl.DBGrids,
  Data.DB,
  Vittix.DBGrid.Sort.Engine,
  Vittix.DBGrid.Filter.Engine,
  Vittix.DBGrid.Aggregation.Engine,
  Vittix.DBGrid.Exact.Aggregation,
  Vittix.DBGrid.FooterPanel,
  Vittix.DBGrid.Provider;

type
  /// <summary>Live state of one controller, shared with its collaborator
  /// units so they always see the current dataset and engines, including
  /// after a callback replaced them. Holds references only: the controller
  /// creates and destroys everything.</summary>
  TVittixControllerState = class
  public
    // Grid is typed TDBGrid so this unit does not need Vittix.DBGrid; the
    // controller's SetGrid enforces that it is a TVittixDBGrid.
    Grid: TDBGrid;
    Dataset: TDataSet;
    SortEngine: TVittixDBGridSortEngine;
    FilterEngine: TVittixDBGridFilterEngine;
    AggregationEngine: TVittixDBGridAggregationEngine;
    FooterPanel: TVittixDBGridFooterPanel;
    Provider: IVittixDataProvider;
    ServerFilterActive: Boolean;
    ServerSortActive: Boolean;
    DataScopeGeneration: UInt64;
    Updating: Boolean;        // Re-entrance guard
    AggregationBusy: Boolean;
    AggregationDirty: Boolean;
    AggregationScope: TVittixDataScope;
    AggregationNumericMode: TVittixAggregationNumericMode;
    ExactAvgOutputScale: Integer;
    FilterNumericMode: TVittixFilterNumericMode;
    GlobalSearchIncludeMemo: Boolean;
    OnValidateFilter: TFilterValidationEvent;

    /// <summary>The grid's FilterMode; vcmClient without a grid and at
    /// design time.</summary>
    function FilterMode: TVittixFilterMode;
    function FindColumnByFieldName(const FieldName: string): TColumn;
    /// <summary>True when column texts, stored groups or global search
    /// currently narrow the client engine.</summary>
    function HasGridFilterConditions: Boolean;
  end;

implementation

uses
  Vittix.DBGrid;

function TVittixControllerState.FilterMode: TVittixFilterMode;
begin
  // The grid owns the published property; no grid or a design-time grid
  // means the safe default.
  Result := vcmClient;
  if Assigned(Grid) and not (csDesigning in Grid.ComponentState) then
    Result := TVittixDBGrid(Grid).FilterMode;
end;

function TVittixControllerState.FindColumnByFieldName(
  const FieldName: string): TColumn;
var
  I: Integer;
begin
  Result := nil;
  if not Assigned(Grid) then Exit;
  for I := 0 to Grid.Columns.Count - 1 do
    if SameText(Grid.Columns[I].FieldName, FieldName) then
      Exit(Grid.Columns[I]);
end;

function TVittixControllerState.HasGridFilterConditions: Boolean;
var Groups: TVittixFilterConditionGroups; G, C: Integer;
begin
  Result := False;
  if FilterEngine = nil then Exit;
  if FilterEngine.GlobalSearchText <> '' then Exit(True);
  Groups := FilterEngine.GetStoredGroups;
  if Length(Groups) = 0 then Groups := FilterEngine.GetColumnConditions;
  for G := 0 to High(Groups) do
    for C := 0 to High(Groups[G]) do
      if Trim(Groups[G][C].FilterText) <> '' then Exit(True);
end;

end.
