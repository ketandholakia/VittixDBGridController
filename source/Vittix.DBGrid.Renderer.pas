unit Vittix.DBGrid.Renderer;

interface

uses System.Classes, System.Types, Vcl.DBGrids, Vcl.Grids, Vcl.Graphics,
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
    /// <summary>Memo content replaces the native placeholder unless OnGetText is
    /// assigned. Paint text is capped at 32768 UTF-16 units.</summary>
    class function CellDisplayText(Field: TField): string; static;
    class procedure DrawWrappedCell(Canvas: TCanvas; const Cell: TRect;
      Column: TColumn; RightToLeftAlignment: Boolean); static;
    constructor Create;
    procedure InvalidateStripeCache;
    procedure ApplyStyle(Grid: TDBGrid; Columns: TVittixDBGridColumns;
      AlternatingRowColors: Boolean; AlternateRowColor: TColor;
      const Rect: TRect; Column: TColumn; State: TGridDrawState;
      Sender: TObject = nil; FormatCell: TVittixFormatCellEvent = nil);
  end;

implementation

uses Winapi.Windows, System.SysUtils, Vcl.Controls, Vittix.DBGrid.Styles,
  Vittix.DBGrid.ColumnStyle;

function EffectiveAlternateColor(Grid: TDBGrid; Color: TColor): TColor;
var Base: COLORREF; R,G,B: Integer;
begin
  Result := Color;
  // The native default is a pale literal, which cannot accompany a dark
  // style's light window text. Adapt that default only; application colors
  // and later conditional/event formatting retain their existing precedence.
  if (Color <> $00F7F7F7) or not TVittixStylePalette.IsCustomStyleActive(Grid) then Exit;
  Base := ColorToRGB(TVittixStylePalette.WindowColor(Grid));
  R := GetRValue(Base); G := GetGValue(Base); B := GetBValue(Base);
  if (299*R+587*G+114*B) div 1000 >= 128 then Exit;
  Result := RGB(R+(255-R) div 16,G+(255-G) div 16,B+(255-B) div 16);
end;

class function TVittixDBGridRenderer.CellDisplayText(Field: TField): string;
const MaxPaintText = 32768;
begin
  Result := '';
  if Field = nil then Exit;
  if not Assigned(Field.OnGetText) and (Field.DataType in [ftMemo, ftWideMemo, ftFmtMemo]) then
    Result := Field.AsString
  else Result := Field.DisplayText;
  if Length(Result) > MaxPaintText then
  begin
    SetLength(Result, MaxPaintText);
    // Do not leave half of a UTF-16 surrogate pair at the clipping boundary.
    if (Ord(Result[Length(Result)]) >= $D800) and
      (Ord(Result[Length(Result)]) <= $DBFF) then SetLength(Result, Length(Result) - 1);
  end;
end;

class procedure TVittixDBGridRenderer.DrawWrappedCell(Canvas: TCanvas;
  const Cell: TRect; Column: TColumn; RightToLeftAlignment: Boolean);
var Text: string; TextRect: TRect; Flags: Cardinal; Align: TAlignment;
  SavedDC: Integer; OldBrushStyle: TBrushStyle;
begin
  if (Column = nil) or (Cell.Width <= 0) or (Cell.Height <= 0) then Exit;
  Text := CellDisplayText(Column.Field);
  TextRect := Cell;
  Inc(TextRect.Left, 3); Dec(TextRect.Right, 3);
  // Native data rows reserve three vertical padding pixels without row lines.
  // Keep enough text height for the last complete line in that configuration.
  Inc(TextRect.Top, 2); Dec(TextRect.Bottom);
  Align := Column.Alignment;
  if RightToLeftAlignment then ChangeBiDiModeAlignment(Align);
  Flags := DT_WORDBREAK or DT_NOPREFIX or DT_EXPANDTABS or DT_EDITCONTROL;
  case Align of
    taRightJustify: Flags := Flags or DT_RIGHT;
    taCenter: Flags := Flags or DT_CENTER;
  end;
  if Column.BiDiMode in [bdRightToLeft, bdRightToLeftReadingOnly] then
    Flags := Flags or DT_RTLREADING;
  SavedDC := SaveDC(Canvas.Handle);
  OldBrushStyle := Canvas.Brush.Style;
  try
    IntersectClipRect(Canvas.Handle, Cell.Left, Cell.Top, Cell.Right, Cell.Bottom);
    Canvas.Brush.Style := bsSolid; Canvas.FillRect(Cell);
    if (TextRect.Width > 0) and (TextRect.Height > 0) and (Text <> '') then
    begin
      SetBkMode(Canvas.Handle, TRANSPARENT);
      Winapi.Windows.DrawText(Canvas.Handle, PChar(Text), Length(Text), TextRect, Flags);
    end;
  finally
    Canvas.Brush.Style := OldBrushStyle;
    RestoreDC(Canvas.Handle, SavedDC);
  end;
end;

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
  PlainCell: Boolean;
begin
  PlainCell := not (gdSelected in State) and not (gdFixed in State);
  Info := nil;
  if PlainCell and Assigned(Column) and (Column.FieldName <> '') then
    Info := Columns.FindByFieldName(Column.FieldName);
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
        Grid.Canvas.Brush.Color := EffectiveAlternateColor(Grid,AlternateRowColor);
    end
    else
      InvalidateStripeCache;
  end
  else
    InvalidateStripeCache;

  // Colors the user chose win over the stripes, and over a VCL style, which
  // the VCL lets replace the column's own colors.
  if Assigned(Info) then
  begin
    if vcsColor in Info.Style.Assigned then
      Grid.Canvas.Brush.Color := Info.Style.Color;
    if (vcsFont in Info.Style.Assigned) and Grid.Enabled and
      (Info.Style.Font.Color <> clWindowText) then
      Grid.Canvas.Font.Color := Info.Style.Font.Color;
  end;

  // Selection/header styling belongs to the VCL/application painter.
  if not PlainCell then Exit;
  if not Assigned(Grid.DataSource) or not Assigned(Grid.DataSource.DataSet) or
    not Grid.DataSource.DataSet.Active or Grid.DataSource.DataSet.IsEmpty then Exit;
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
