unit Vittix.DBGrid.Renderer;

interface

uses System.Types, Vcl.DBGrids, Vcl.Grids, Vcl.Graphics,
  Vittix.DBGrid.ColumnInfo;

type
  // Paint styling and its row cache only. It never retains a grid/dataset.
  TVittixDBGridRenderer = class
  private
    FStripeCacheTop: Integer;
    FStripeCacheOdd, FStripeCacheValid: Boolean;
  public
    constructor Create;
    procedure InvalidateStripeCache;
    procedure ApplyStyle(Grid: TDBGrid; Columns: TVittixDBGridColumns;
      AlternatingRowColors: Boolean; AlternateRowColor: TColor;
      const Rect: TRect; Column: TColumn; State: TGridDrawState);
  end;

implementation

uses Data.DB;

constructor TVittixDBGridRenderer.Create;
begin
  inherited Create;
  InvalidateStripeCache;
end;

procedure TVittixDBGridRenderer.InvalidateStripeCache;
begin
  FStripeCacheValid := False;
  FStripeCacheTop := -1;
end;

procedure TVittixDBGridRenderer.ApplyStyle(Grid: TDBGrid;
  Columns: TVittixDBGridColumns; AlternatingRowColors: Boolean;
  AlternateRowColor: TColor; const Rect: TRect; Column: TColumn;
  State: TGridDrawState);
var
  Info: TVittixDBGridColumnInfo;
  Cond: TVittixDBGridCellCondition;
  FieldValue: string;
  I: Integer;
begin
  // Called from TVittixDBGrid.DrawColumnCell BEFORE the application handler
  // or default drawing — only tweaks Brush/Font, never paints.

  // Check if we should apply the alternate color
  // We skip:
  // 1. Selected rows (let them be blue/highlighted)
  // 2. Fixed rows (headers)
  if AlternatingRowColors and
     not (gdSelected in State) and
     not (gdFixed in State) then
  begin
    // Check Dataset Record Number. The RecNo is read once per painted row,
    // not once per cell: the decision for the row at Rect.Top is cached
    // (the VCL positions the dataset on the painted row before every cell
    // of that row, so the mapping is stable within one paint pass) and
    // cleared whenever the mapping can change (see InvalidateStripeCache).
    if Assigned(Grid.DataSource) and Assigned(Grid.DataSource.DataSet) then
    begin
      if (not FStripeCacheValid) or (FStripeCacheTop <> Rect.Top) then
      begin
        FStripeCacheTop := Rect.Top;
        FStripeCacheOdd := False;
        FStripeCacheValid := True;
        // FIX BUG (RecNo): RecNo can return -1 for datasets that don't
        // support it (e.g., server-side cursors, some query-based
        // datasets) and 0 in BOF/empty states. Validate RecNo > 0 before
        // using it; those rows keep the base color.
        if Grid.DataSource.DataSet.RecNo > 0 then
          FStripeCacheOdd := Odd(Grid.DataSource.DataSet.RecNo);
      end;
      if FStripeCacheOdd then
        Grid.Canvas.Brush.Color := AlternateRowColor;
    end
    else
      InvalidateStripeCache;
  end
  else
    InvalidateStripeCache;

  Info := nil;
  if Assigned(Column) and (Column.FieldName <> '') then
    Info := Columns.FindByFieldName(Column.FieldName);
  if Assigned(Info) and (Info.CellConditions.Count > 0) and
     Assigned(Grid.DataSource) and Assigned(Grid.DataSource.DataSet) and
     (not (gdSelected in State)) and (not (gdFixed in State)) then
  begin
    // FIX BUG (FieldByName): FieldByName does a linear search through fields
    // on every cell draw (performance issue) and raises an exception if the
    // field doesn't exist (crash risk). Column.Field is already available and
    // directly references the field object without any lookup.
    if Assigned(Column.Field) then
      FieldValue := Column.Field.AsString
    else
      FieldValue := '';
    for I := 0 to Info.CellConditions.Count - 1 do
    begin
      Cond := Info.CellConditions[I];
      if Cond.Matches(FieldValue) then
      begin
        if Cond.BackgroundColor <> clNone then
          Grid.Canvas.Brush.Color := Cond.BackgroundColor;
        if Cond.FontColor <> clNone then
          Grid.Canvas.Font.Color := Cond.FontColor;
        Break;
      end;
    end;
  end;

end;

end.
