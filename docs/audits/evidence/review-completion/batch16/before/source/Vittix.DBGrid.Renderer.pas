unit Vittix.DBGrid.Renderer;

interface

uses System.Types, Vcl.DBGrids, Vcl.Grids, Vcl.Graphics,
  Vittix.DBGrid.ColumnInfo, Data.DB;

type
  TVittixFormatCellEvent = procedure(Sender: TObject; Column: TColumn;
    Field: TField; var BackgroundColor, FontColor: TColor) of object;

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
      const Rect: TRect; Column: TColumn; State: TGridDrawState;
      Sender: TObject = nil; FormatCell: TVittixFormatCellEvent = nil);
  end;

implementation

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
  State: TGridDrawState; Sender: TObject; FormatCell: TVittixFormatCellEvent);
var
  Info: TVittixDBGridColumnInfo;
  Cond: TVittixDBGridCellCondition;
  FieldValue: string;
  I: Integer;
  Field: TField;
  TextRead: Boolean;
  Match: Boolean;
  Background, Foreground: TColor;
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

  // Selection/header styling belongs to the VCL/application painter.
  if (gdSelected in State) or (gdFixed in State) then Exit;
  if not Assigned(Grid.DataSource) or not Assigned(Grid.DataSource.DataSet) or
    not Grid.DataSource.DataSet.Active or Grid.DataSource.DataSet.IsEmpty then Exit;
  Info := nil;
  if Assigned(Column) and (Column.FieldName <> '') then
    Info := Columns.FindByFieldName(Column.FieldName);
  TextRead := False;
  if Assigned(Info) then
    for I := 0 to Info.CellConditions.Count - 1 do
    begin
      Cond := Info.CellConditions[I];
      if not Cond.Enabled then Continue;
      Field := nil;
      if Assigned(Column) then Field := Column.Field;
      if (Cond.ValueMode = vccmTyped) or
        (Cond.OperatorKind in [vccoIsNull, vccoIsNotNull]) then
      begin
        if Cond.FieldName <> '' then Field := Grid.DataSource.DataSet.FindField(Cond.FieldName);
        Match := Cond.MatchesField(Field);
      end
      else
      begin
        if not TextRead then
        begin
          if Assigned(Field) then FieldValue := Field.AsString else FieldValue := '';
          TextRead := True;
        end;
        Match := Cond.Matches(FieldValue);
      end;
      if not Match then Continue;
      if Cond.BackgroundColor <> clNone then Grid.Canvas.Brush.Color := Cond.BackgroundColor;
      if Cond.FontColor <> clNone then Grid.Canvas.Font.Color := Cond.FontColor;
      Break; // first matching enabled rule wins
    end;
  if Assigned(FormatCell) then
  begin
    Field := nil;
    if Assigned(Column) then Field := Column.Field;
    Background := Grid.Canvas.Brush.Color;
    Foreground := Grid.Canvas.Font.Color;
    FormatCell(Sender, Column, Field, Background, Foreground);
    if Background <> clNone then Grid.Canvas.Brush.Color := Background;
    if Foreground <> clNone then Grid.Canvas.Font.Color := Foreground;
  end;
end;

end.
