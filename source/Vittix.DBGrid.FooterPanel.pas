unit Vittix.DBGrid.FooterPanel;

{$REGION 'Documentation'}
/// <summary>
/// Footer Panel for TVittixDBGrid: renders the aggregation footer under the
/// grid. The grid virtual message handler calls SyncLayout for the relevant
/// window messages; this panel owns no hooks itself.
/// </summary>
{$ENDREGION}

interface

uses
  System.Classes,
  System.Types,
  System.SysUtils,
  System.UITypes,
  Winapi.Windows,
  Vcl.Controls,
  Vcl.Graphics,
  Vcl.DBGrids,
  Vcl.Grids,
  Winapi.Messages,
  Vcl.Menus,
  Data.DB,
  Data.FmtBcd,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Aggregation.Engine,
  Vittix.DBGrid.Exact.Aggregation;

type
  TVittixDBGridFooterPanel = class(TCustomControl)
  private
    // TDBGrid-typed so this unit does not need Vittix.DBGrid in its
    // interface (Vittix.DBGrid.Controller uses this unit in ITS interface).
    // Attach is only called with a TVittixDBGrid; the implementation-side
    // VittixGrid() helper gives typed access to the grid-specific helpers.
    FGrid: TDBGrid;
    FAggregationEngine: TVittixDBGridAggregationEngine;
    FPopup: TPopupMenu;
    FContextColumn: TColumn;
    FSyncingLayout: Boolean;
    // Cached text metrics: SyncLayout runs on every WM_PAINT and scroll
    // message, and recomputing them needs a screen DC each time.
    FCachedHeight: Integer;
    FCachedFontHandle: THandle;
    // Current type-ahead search hint ('' = hidden), pushed by the controller
    FSearchHint: string;
    // Name of the applied filter set ('' = none), pushed by the controller;
    // the search hint takes priority when both are present.
    FFilterSetHint: string;
    // Server-mode status ("Server filter (...)" / "Client filter
    // (fallback)"); priority: search > server > filter set.
    FServerHint: string;
    // Selection aggregates, aligned with the visible columns in order;
    // recomputed per paint while a multi-row selection is active.
    FSelectionFields: TArray<TField>;
    FSelectionAggregates: TArray<TVittixAggregation>;
    FSelectionExactAggregates: TArray<TVittixExactAccumulator>;
    FSelectionExactTypes: TArray<TVittixAggregationType>;
    // Legacy mode only: decimal columns that are summed exactly because
    // Currency cannot hold their values, and the text shown for a column
    // whose sum failed.
    FSelectionDecimal: TArray<Boolean>;
    FSelectionErrors: TArray<string>;
    FReadingSelection: Boolean;

    procedure BuildPopup;
    procedure PopupClick(Sender: TObject);
    procedure PopupClearClick(Sender: TObject);
    procedure PopupClearAllClick(Sender: TObject);
    procedure PopupCopyClick(Sender: TObject);
    procedure PopupCopyAllClick(Sender: TObject);
    procedure PopupCopySummaryClick(Sender: TObject);
    procedure AggregateSelectionValue(AField: TField; var Agg: TVittixAggregation);
    // ARaise: the public text function reports a failed legacy sum as an
    // exception; painting and copying must show a text instead.
    procedure ComputeSelectionAggregates(ARaise: Boolean);
    function DisplayedTextForColumn(AColumn: TColumn): string;
    function SelectionAggregateTextFor(AIndex: Integer): string;
    function VisibleOrdinalOf(AColumn: TColumn): Integer;
    function GetIndicatorOffset: Integer;
  protected
    procedure Paint; override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    procedure DblClick; override;
  public
    /// <summary>True while the selected rows are being read. The dataset
    /// notifications this causes are not changes to its data.</summary>
    property ReadingSelection: Boolean read FReadingSelection;
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    class function AggregationCaption(Agg: TVittixAggregationType): string;
    function GetPopupShortcutSummaryText: string;
    function GetPopupCaptionSummaryText: string;

    /// <summary>Footer-local rectangle for a column, derived from the
    /// grid's cell geometry. Public for diagnostics and tests.</summary>
    function GetColumnRect(AColumn: TColumn): TRect;

    /// <summary>The data column whose footer cell contains footer-local
    /// pixel X (nil when the point is over no column). Public for hosts
    /// and tests.</summary>
    function HitTestColumn(X: Integer): TColumn;

    /// <summary>Footer-local rectangle of the indicator corner (empty when
    /// the grid has no indicator column). Public for diagnostics and tests.
    /// </summary>
    function GetIndicatorRect: TRect;
    function GetAggregationTextForColumn(AColumn: TColumn): string;
    procedure ClearAggregationAtClientX(X: Integer);
    procedure CopyAggregationAtClientX(X: Integer);
    procedure Attach(
      AGrid: TDBGrid;
      AEngine: TVittixDBGridAggregationEngine
    );
    procedure SyncLayout;
    procedure ClearAggregationForColumn(AColumn: TColumn);
    procedure ClearAllAggregations;
    procedure CopyAggregationForColumn(AColumn: TColumn);
    procedure CopyAllAggregations;
    procedure CopyFooterSummary;

    /// <summary>Shows (or clears, with '') the incremental search buffer
    /// hint in the footer's left corner. Called by the controller.</summary>
    procedure SetSearchHint(const AText: string);

    /// <summary>Shows (or clears, with '') the name of the applied filter
    /// set in the footer's hint area; the search hint takes priority when
    /// both are present. Called by the controller.</summary>
    procedure SetFilterSetHint(const AText: string);

    /// <summary>Shows (or clears, with '') the server-mode status in the
    /// footer's hint area; priority: search > server > filter set. Called
    /// by the controller.</summary>
    procedure SetServerHint(const AText: string);

    /// <summary>True while a multi-row selection is active (dgMultiSelect
    /// with more than one selected row): the footer displays per-column
    /// aggregates of the selection instead of the dataset-wide values, and
    /// the dataset-wide aggregation state is left untouched.</summary>
    function SelectionAggregateActive: Boolean;

    /// <summary>Aggregate display text of the current selection for
    /// AColumn: 'Sum: x' for numeric fields, 'Count: n' otherwise. Empty
    /// when no multi-row selection is active.</summary>
    function GetSelectionAggregateText(AColumn: TColumn): string;
  end;

implementation

uses
  // Implementation-only on purpose: Vittix.DBGrid.Controller (which this
  // unit's interface is used by) requires TVittixDBGrid in its interface.
  Vittix.DBGrid.Strings, System.Math,
  System.Variants,
  Vittix.DBGrid,
  Vittix.DBGrid.Provider,
  Vittix.DBGrid.Clipboard,
  Vittix.DBGrid.Styles,
  Vittix.DBGrid.Diagnostics;

function VittixGrid(AGrid: TDBGrid): TVittixDBGrid;
begin
  // Attach is only ever called with a TVittixDBGrid; the guard keeps the
  // helper nil-safe regardless.
  if AGrid is TVittixDBGrid then
    Result := TVittixDBGrid(AGrid)
  else
    Result := nil;
end;

{ TVittixDBGridFooterPanel }

constructor TVittixDBGridFooterPanel.Create(AOwner: TComponent);
begin
  inherited;
  Height := 24;
  ControlStyle := ControlStyle + [csOpaque];

  // OPTIMIZATION: Double buffering prevents flicker during scrolling/resizing
  DoubleBuffered := True;
end;

destructor TVittixDBGridFooterPanel.Destroy;
var
  Grid: TVittixDBGrid;
begin
  // Give the reserved strip back to the grid. Guard against a grid that is
  // already being torn down (the controller may outlive its visual state).
  if Assigned(FGrid) and not (csDestroying in FGrid.ComponentState) then
  begin
    Grid := VittixGrid(FGrid);
    if Assigned(Grid) then
      Grid.SetFooterReserve(0);
  end;
  // The popup is rebuilt on every open; free the previous one first
  FreeAndNil(FPopup);
  inherited;
end;

procedure TVittixDBGridFooterPanel.Attach(
  AGrid: TDBGrid;
  AEngine: TVittixDBGridAggregationEngine);
begin
  FGrid := AGrid;
  FAggregationEngine := AEngine;

  // DESIGN-TIME SAFETY: AGrid.Parent is nil at design time (grid being placed
  // on a form for the first time). Setting Parent to nil causes AV in bds.exe.
  if not Assigned(AGrid) then Exit;
  if csDesigning in AGrid.ComponentState then Exit;
  if not Assigned(AGrid.Parent) then Exit;

  Parent := AGrid.Parent;
  Align := alNone;
  Anchors := [akLeft, akRight, akBottom];

  SyncLayout;
end;

procedure TVittixDBGridFooterPanel.SyncLayout;
var
  TM: TTextMetric;
  DC: HDC;
  NewLeft: Integer;
  NewTop: Integer;
  NewWidth: Integer;
  NewHeight: Integer;
  Changed: Boolean;
  Grid: TVittixDBGrid;
  P: TPoint;
  SBI: TScrollBarInfo;
begin
  if not Assigned(FGrid) then Exit;
  if FSyncingLayout then Exit;

  TVittixDBGridDiagnostics.Inc(vdcFooterLayoutSyncCalls);

  // DESIGN-TIME SAFETY: Do not access GDI handles or ClientWidth in the IDE.
  if csDesigning in FGrid.ComponentState then Exit;

  FSyncingLayout := True;
  try
    // The footer is a sibling of the grid, so hiding the grid does not hide it.
    Visible := FGrid.Visible;

    // Text metrics only change when the grid font changes, so cache them
    // instead of allocating a screen DC on every WM_PAINT/scroll sync.
    if (FCachedHeight = 0) or (FGrid.Font.Handle <> FCachedFontHandle) then
    begin
      DC := GetDC(0);
      try
        SelectObject(DC, FGrid.Font.Handle);
        GetTextMetrics(DC, TM);
        FCachedHeight := TM.tmHeight + TM.tmExternalLeading +
          Vittix.DBGrid.Styles.ScaleForPPI(8, FGrid);
        FCachedFontHandle := FGrid.Font.Handle;
      finally
        ReleaseDC(0, DC);
      end;
    end;
    NewHeight := FCachedHeight;

    // Reserve the footer's strip inside the grid's client area. The grid's
    // WM_NCCALCSIZE takes it from the bottom, between the data rows and the
    // native horizontal scrollbar, so the outer bounds/Align/Anchors never
    // change. ClientHeight is updated synchronously by SetFooterReserve.
    Grid := VittixGrid(FGrid);
    if Assigned(Grid) then
      Grid.SetFooterReserve(NewHeight);

    NewLeft := FGrid.Left;
    NewWidth := FGrid.Width;
    if Assigned(Grid) and Assigned(Parent) and Grid.HandleAllocated then
    begin
      // WM_NCCALCSIZE moved the native horizontal scrollbar up with the
      // shrunken client bottom; the freed strip is BELOW the scrollbar.
      // Start the footer at the scrollbar's bottom so it neither covers the
      // scrollbar nor the data rows. With no horizontal scrollbar the strip
      // starts at the client bottom.
      ZeroMemory(@SBI, SizeOf(SBI));
      SBI.cbSize := SizeOf(SBI);
      if GetScrollBarInfo(FGrid.Handle, OBJID_HSCROLL, SBI) and
         ((SBI.rgstate[0] and STATE_SYSTEM_INVISIBLE) = 0) then
        P := Point(0, SBI.rcScrollBar.Bottom)
      else
        P := Grid.ClientToScreen(Point(0, Grid.ClientHeight));
      P := Parent.ScreenToClient(P);
      NewTop := P.Y;
    end
    else
      // Unparented/not-yet-shown fallback keeps the historical overlay so
      // the first sync cannot leave the footer at (0,0).
      NewTop := FGrid.Top + FGrid.Height - NewHeight;

    Changed := (Left <> NewLeft) or (Top <> NewTop) or
               (Width <> NewWidth) or (Height <> NewHeight);

    if (Left <> NewLeft) then
      Left := NewLeft;
    if (Top <> NewTop) then
      Top := NewTop;
    if (Width <> NewWidth) then
      Width := NewWidth;
    if (Height <> NewHeight) then
      Height := NewHeight;

    // Invalidate only when the geometry actually moved; data changes reach
    // the footer through the controller's explicit Invalidate instead, so
    // paint cycles no longer re-request themselves via this path.
    if Changed then
      Invalidate;
  finally
    FSyncingLayout := False;
  end;
end;

function TVittixDBGridFooterPanel.GetIndicatorOffset: Integer;
begin
  Result := 0;
  if VittixGrid(FGrid) <> nil then
    // Use the public helper we added to TVittixDBGrid
    Result := VittixGrid(FGrid).GetIndicatorWidth;
end;

function TVittixDBGridFooterPanel.GetIndicatorRect: TRect;
var
  GridRect: TRect;
begin
  Result := Rect(0, 0, 0, 0);
  if VittixGrid(FGrid) = nil then
    Exit;

  if GetIndicatorOffset <= 0 then
    Exit;

  GridRect := VittixGrid(FGrid).GetCellRect(0, 1);
  Result := Rect(GridRect.Left, 0, GridRect.Right, Height);
end;

function TVittixDBGridFooterPanel.GetColumnRect(AColumn: TColumn): TRect;
var
  GridRect: TRect;
begin
  Result := Rect(0, 0, 0, 0);
  if (VittixGrid(FGrid) = nil) or not Assigned(AColumn) then
    Exit;

  // CellRect gives the actual painted grid cell geometry, including indicator
  // offset and current grid line spacing. Convert it into footer-local coords.
  // Hidden columns keep their place in the grid, so the index counts them too.
  GridRect := VittixGrid(FGrid).GetCellRect(
    AColumn.Index + VittixGrid(FGrid).GetIndicatorOffset,
    1
  );
  Result := Rect(
    GridRect.Left,
    0,
    GridRect.Right,
    Height
  );
end;

class function TVittixDBGridFooterPanel.AggregationCaption(
  Agg: TVittixAggregationType): string;
begin
  case Agg of
    vatNone:  Result := SVittixClearAggregation;
    vatCount: Result := SVittixCount;
    vatSum:   Result := SVittixSum;
    vatAvg:   Result := SVittixAverage;
    vatMin:   Result := SVittixMinimum;
    vatMax:   Result := SVittixMaximum;
  else
    Result := SVittixAggregation;
  end;
end;

procedure TVittixDBGridFooterPanel.Paint;
var
  I: Integer;
  R: TRect;
  Col: TColumn;
  Info: TVittixDBGridColumnInfo;
  Text: string;
  DrawFlags: Cardinal;
  StartCol: Integer;
    StyleActive: Boolean;
    HasSelectionAgg: Boolean;
    VisIdx: Integer;
    HintText: string;
begin
  if not Assigned(FGrid) or (VittixGrid(FGrid) = nil) then Exit;

  TVittixDBGridDiagnostics.Inc(vdcFooterPaintCalls);

  StyleActive := TVittixStylePalette.IsCustomStyleActive(Self);

  Canvas.Font.Assign(FGrid.Font);
  Canvas.Font.Style := Canvas.Font.Style + [fsBold];
  // The grid font color belongs to the unstyled look; under a custom style
  // the chrome text must follow the style instead.
  if StyleActive then
    Canvas.Font.Color := TVittixStylePalette.TextColor(Self);

  // The grid's FixedColor is the unstyled background; a custom style paints
  // the fixed chrome itself, so follow the style face color instead.
  if StyleActive then
    Canvas.Brush.Color := TVittixStylePalette.FaceColor(Self)
  else
    Canvas.Brush.Color := FGrid.FixedColor;
  Canvas.FillRect(ClientRect);

  // Draw the indicator/footer corner cell explicitly so the first data column
  // lines up visually with the footer grid. Without this, the indicator width
  // looks like part of the first column and makes the ID column appear missing.
  R := GetIndicatorRect;
  if not IsRectEmpty(R) then
  begin
    Canvas.FillRect(R);

    Canvas.Pen.Color := TVittixStylePalette.HighlightColor(Self);
    Canvas.MoveTo(R.Left, R.Top);
    Canvas.LineTo(R.Right, R.Top);
    Canvas.MoveTo(R.Left, R.Bottom);
    Canvas.LineTo(R.Left, R.Top);

    Canvas.Pen.Color := TVittixStylePalette.ShadowColor(Self);
    Canvas.MoveTo(R.Right - 1, R.Top);
    Canvas.LineTo(R.Right - 1, R.Bottom);
    Canvas.MoveTo(R.Left, R.Bottom - 1);
    Canvas.LineTo(R.Right, R.Bottom - 1);
  end;

  // One selection scan per paint (not per column); the visible ordinal in
  // the loop must count columns the loop skipped past (left of StartCol).
  HasSelectionAgg := SelectionAggregateActive;
  if HasSelectionAgg then
    ComputeSelectionAggregates(False);
  VisIdx := -1;

  // TDBGrid.Columns holds ONLY data columns - the indicator is a fixed
  // column outside that list, so the walk starts at index 0. (The grid's
  // IndicatorOffset lives in fixed-column space; GetColumnRect already
  // adds it to CellRect.) Starting at IndicatorOffset skipped the first
  // data column and shifted the VisIdx/selection-aggregate pairing.
  // Iterate from the first data column, not LeftCol: with a frozen region
  // the columns below LeftCol stay visible and must keep their aggregates
  // aligned under them.
  StartCol := 0;

  for I := StartCol to FGrid.Columns.Count - 1 do
  begin
    Col := FGrid.Columns[I];
    if not Col.Visible then Continue;
    Inc(VisIdx);

    R := GetColumnRect(Col);
    if IsRectEmpty(R) then
      Continue;
    // Scrolled-out (non-frozen) columns report rects left of the client;
    // skip them instead of drawing into clipped space.
    if R.Right <= 0 then
      Continue;

    // Background
    Canvas.FillRect(R);

    // 3D Borders
    Canvas.Pen.Color := TVittixStylePalette.HighlightColor(Self);
    Canvas.MoveTo(R.Left, R.Top);
    Canvas.LineTo(R.Right, R.Top);
    Canvas.MoveTo(R.Left, R.Bottom);
    Canvas.LineTo(R.Left, R.Top);

    Canvas.Pen.Color := TVittixStylePalette.ShadowColor(Self);
    Canvas.MoveTo(R.Right - 1, R.Top);
    Canvas.LineTo(R.Right - 1, R.Bottom);
    Canvas.MoveTo(R.Left, R.Bottom - 1);
    Canvas.LineTo(R.Right - 1, R.Bottom - 1);

    // Text: selection aggregates shadow the dataset-wide aggregation state
    // while rows are selected (the configured aggregation stays untouched).
    Info := VittixGrid(FGrid).ColumnInfoByColumn(Col);
    if HasSelectionAgg and ((Info = nil) or (Info.SummaryExpression = '')) then
      Text := SelectionAggregateTextFor(VisIdx)
    else
    begin
      Info := VittixGrid(FGrid).ColumnInfoByColumn(Col);
      if Assigned(Info) and Assigned(FAggregationEngine) then
        Text := FAggregationEngine.GetAggregationDisplayText(Info)
      else
        Text := '';

      if Text = '' then
      begin
        Info := VittixGrid(FGrid).ColumnInfoByColumn(Col);
        if Assigned(Info) then
          Text := Info.FooterText;
      end;
    end;

    InflateRect(R, -4, 0);

    DrawFlags := DT_RIGHT or DT_VCENTER or DT_SINGLELINE or DT_END_ELLIPSIS or
      DT_NOPREFIX;
    if UseRightToLeftAlignment then
      DrawFlags := DrawFlags or DT_RTLREADING;

    DrawText(
      Canvas.Handle,
      PChar(Text),
      Length(Text),
      R,
      DrawFlags
    );

    if R.Right > ClientWidth then Break;
  end;

  // Type-ahead search hint sits on top in the footer's left corner; the
  // applied filter set name shows in the same spot when no search is active.
  HintText := FSearchHint;
  if HintText = '' then
    HintText := FServerHint;
  if HintText = '' then
    HintText := FFilterSetHint;
  if HintText <> '' then
  begin
    R := Rect(4, 0, Min(240, ClientWidth), Height);
    DrawFlags := DT_LEFT or DT_VCENTER or DT_SINGLELINE or DT_END_ELLIPSIS;
    DrawText(Canvas.Handle, PChar(HintText), Length(HintText), R, DrawFlags);
  end;
end;

function TVittixDBGridFooterPanel.HitTestColumn(X: Integer): TColumn;
var
  I, StartCol: Integer;
  R: TRect;
begin
  Result := nil;
  if (FGrid = nil) or (VittixGrid(FGrid) = nil) then Exit;

  // Hit testing must see the frozen columns too: they stay on screen even
  // when LeftCol has moved past them. Columns is data-only (the indicator
  // is a fixed column outside the list), so the walk starts at index 0.
  StartCol := 0;

  for I := StartCol to FGrid.Columns.Count - 1 do
  begin
    if not FGrid.Columns[I].Visible then Continue;

    R := GetColumnRect(FGrid.Columns[I]);
    if IsRectEmpty(R) then
      Continue;

    if (X >= R.Left) and (X < R.Right) then
      Exit(FGrid.Columns[I]);
    if R.Right > ClientWidth then Break;
  end;
end;

procedure TVittixDBGridFooterPanel.MouseDown(
  Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  P: TPoint;
begin
  inherited;

  if Button <> mbRight then Exit;

  FContextColumn := HitTestColumn(X);
  if not Assigned(FContextColumn) then Exit;

  BuildPopup;
  P := ClientToScreen(Point(X, Y));
  FPopup.Popup(P.X, P.Y);
end;

procedure TVittixDBGridFooterPanel.DblClick;
begin
  inherited;
  ClearAggregationAtClientX(ScreenToClient(Mouse.CursorPos).X);
end;

function TVittixDBGridFooterPanel.GetAggregationTextForColumn(
  AColumn: TColumn): string;
var
  Info: TVittixDBGridColumnInfo;
begin
  Result := '';
  if not Assigned(AColumn) or not Assigned(FGrid) then Exit;

  Info := VittixGrid(FGrid).ColumnInfoByColumn(AColumn);
  if not Assigned(Info) then Exit;

  if Info.FooterText <> '' then
    Result := Info.FooterText
  else if Info.SummaryExpression <> '' then Result := SVittixExpression
  else
    Result := AggregationCaption(Info.AggregationType);
end;

procedure TVittixDBGridFooterPanel.ClearAggregationAtClientX(X: Integer);
var
  Col: TColumn;
begin
  Col := HitTestColumn(X);
  if Assigned(Col) then
    ClearAggregationForColumn(Col);
end;

procedure TVittixDBGridFooterPanel.CopyAggregationAtClientX(X: Integer);
var
  Col: TColumn;
begin
  Col := HitTestColumn(X);
  if Assigned(Col) then
    CopyAggregationForColumn(Col);
end;

procedure TVittixDBGridFooterPanel.BuildPopup;
var
  Agg: TVittixAggregationType;
  Item: TMenuItem;
  Info: TVittixDBGridColumnInfo;
begin
  FreeAndNil(FPopup);
  FPopup := TPopupMenu.Create(Self);

  Info := VittixGrid(FGrid).ColumnInfoByColumn(FContextColumn);

  Item := TMenuItem.Create(FPopup);
  Item.Caption := SVittixMenuClearAggregation;
  Item.ShortCut := TextToShortCut('Del');
  Item.Tag := Ord(vatNone);
  Item.OnClick := PopupClearClick;
  FPopup.Items.Add(Item);

  Item := TMenuItem.Create(FPopup);
  Item.Caption := SVittixMenuClearAllAggregations;
  Item.ShortCut := TextToShortCut('Ctrl+Del');
  Item.OnClick := PopupClearAllClick;
  FPopup.Items.Add(Item);

  Item := TMenuItem.Create(FPopup);
  Item.Caption := SVittixMenuCopyAggregation;
  Item.ShortCut := TextToShortCut('Ctrl+C');
  Item.OnClick := PopupCopyClick;
  FPopup.Items.Add(Item);

  Item := TMenuItem.Create(FPopup);
  Item.Caption := SVittixMenuCopyAllAggregations;
  Item.ShortCut := TextToShortCut('Ctrl+Shift+C');
  Item.OnClick := PopupCopyAllClick;
  FPopup.Items.Add(Item);

  Item := TMenuItem.Create(FPopup);
  Item.Caption := SVittixMenuCopySummary;
  Item.ShortCut := TextToShortCut('Ctrl+Shift+F');
  Item.OnClick := PopupCopySummaryClick;
  FPopup.Items.Add(Item);

  Item := TMenuItem.Create(FPopup);
  Item.Caption := '-';
  FPopup.Items.Add(Item);

  for Agg := Low(TVittixAggregationType) to High(TVittixAggregationType) do
  begin
    Item := TMenuItem.Create(FPopup);
    Item.Caption := AggregationCaption(Agg);
    Item.Tag := Ord(Agg);
    Item.RadioItem := True;
    Item.GroupIndex := 1;
    Item.OnClick := PopupClick;

    if Assigned(Info) and (Info.SummaryExpression = '') and (Info.AggregationType = Agg) then
      Item.Checked := True;

    FPopup.Items.Add(Item);
  end;
end;

function TVittixDBGridFooterPanel.GetPopupShortcutSummaryText: string;
begin
  Result := 'Clear aggregation=Del;Clear all aggregations=Ctrl+Del;Copy aggregation=Ctrl+C;Copy all aggregations=Ctrl+Shift+C;Copy footer summary=Ctrl+Shift+F';
end;

function TVittixDBGridFooterPanel.GetPopupCaptionSummaryText: string;
begin
  Result := '&Clear aggregation|Clear &all aggregations|&Copy aggregation|Copy &all aggregations|Copy footer &summary|-|Count|Sum|Average|Minimum|Maximum';
end;

procedure TVittixDBGridFooterPanel.PopupClearClick(Sender: TObject);
begin
  ClearAggregationForColumn(FContextColumn);
end;

procedure TVittixDBGridFooterPanel.PopupClearAllClick(Sender: TObject);
begin
  ClearAllAggregations;
end;

procedure TVittixDBGridFooterPanel.PopupCopyClick(Sender: TObject);
begin
  CopyAggregationForColumn(FContextColumn);
end;

procedure TVittixDBGridFooterPanel.PopupCopyAllClick(Sender: TObject);
begin
  CopyAllAggregations;
end;

procedure TVittixDBGridFooterPanel.PopupCopySummaryClick(Sender: TObject);
begin
  CopyFooterSummary;
end;

procedure TVittixDBGridFooterPanel.ClearAggregationForColumn(AColumn: TColumn);
var
  Info: TVittixDBGridColumnInfo;
begin
  if not Assigned(AColumn) then Exit;
  if not Assigned(FGrid) then Exit;

  Info := VittixGrid(FGrid).ColumnInfoByColumn(AColumn);
  if not Assigned(Info) then Exit;

  if (Info.AggregationType <> vatNone) or (Info.SummaryExpression <> '') then
  begin
    VittixGrid(FGrid).Controller.SetColumnAggregation(AColumn, vatNone);
    Invalidate;
    FGrid.Invalidate;
  end;
end;

procedure TVittixDBGridFooterPanel.ClearAllAggregations;
var
  I: Integer;
begin
  if not Assigned(FGrid) then Exit;

  for I := 0 to FGrid.Columns.Count - 1 do
    ClearAggregationForColumn(FGrid.Columns[I]);
end;

function TVittixDBGridFooterPanel.DisplayedTextForColumn(
  AColumn: TColumn): string;
var
  Info: TVittixDBGridColumnInfo;
begin
  // The text the footer cell shows, chosen the same way as in Paint.
  Result := '';
  if not Assigned(AColumn) or not Assigned(FGrid) then Exit;
  Info := VittixGrid(FGrid).ColumnInfoByColumn(AColumn);
  if AColumn.Visible and SelectionAggregateActive and
     ((Info = nil) or (Info.SummaryExpression = '')) then
  begin
    ComputeSelectionAggregates(False);
    Exit(SelectionAggregateTextFor(VisibleOrdinalOf(AColumn)));
  end;
  if not Assigned(Info) then Exit;
  if Assigned(FAggregationEngine) then
    Result := FAggregationEngine.GetAggregationDisplayText(Info);
  if Result = '' then
    Result := Info.FooterText;
end;

procedure TVittixDBGridFooterPanel.CopyAggregationForColumn(AColumn: TColumn);
var
  Text: string;
begin
  Text := DisplayedTextForColumn(AColumn);
  if Text <> '' then
    VittixSetClipboardText(Text);
end;

procedure TVittixDBGridFooterPanel.CopyAllAggregations;
var
  I: Integer;
  Line: string;
  Lines: TStringList;
  Info: TVittixDBGridColumnInfo;
begin
  if not Assigned(FGrid) then Exit;

  Lines := TStringList.Create;
  try
    for I := 0 to FGrid.Columns.Count - 1 do
    begin
      Info := VittixGrid(FGrid).ColumnInfoByColumn(FGrid.Columns[I]);
      if not Assigned(Info) then
        Continue;

      Line := DisplayedTextForColumn(FGrid.Columns[I]);
      if Line <> '' then
        Lines.Add(FGrid.Columns[I].Title.Caption + ': ' + Line);
    end;

    if Lines.Count > 0 then
      VittixSetClipboardText(TrimRight(Lines.Text));
  finally
    Lines.Free;
  end;
end;

procedure TVittixDBGridFooterPanel.CopyFooterSummary;
var
  I: Integer;
  Parts: TStringList;
  Col: TColumn;
  Text: string;
begin
  if not Assigned(FGrid) then Exit;

  Parts := TStringList.Create;
  try
    Parts.Delimiter := #9;
    Parts.StrictDelimiter := True;

    for I := 0 to FGrid.Columns.Count - 1 do
    begin
      Col := FGrid.Columns[I];
      if not Col.Visible then
        Continue;

      Text := DisplayedTextForColumn(Col);
      Parts.Add(Text);
    end;

    if Parts.Count > 0 then
      VittixSetClipboardText(Parts.DelimitedText);
  finally
    Parts.Free;
  end;
end;

procedure TVittixDBGridFooterPanel.PopupClick(Sender: TObject);
var
  Agg: TVittixAggregationType;
  Info: TVittixDBGridColumnInfo;
begin
  if not Assigned(FContextColumn) then Exit;

  Agg := TVittixAggregationType(TMenuItem(Sender).Tag);
  Info := VittixGrid(FGrid).ColumnInfoByColumn(FContextColumn);

  if Assigned(Info) then
  begin
    if Info.AggregationType <> Agg then
    begin
      VittixGrid(FGrid).Controller.SetColumnAggregation(FContextColumn, Agg);

      Invalidate;
      FGrid.Invalidate;
    end;
  end;
end;

{ --- Type-ahead search hint --- }

procedure TVittixDBGridFooterPanel.SetSearchHint(const AText: string);
begin
  if FSearchHint = AText then Exit;
  FSearchHint := AText;
  Invalidate;
end;

procedure TVittixDBGridFooterPanel.SetFilterSetHint(const AText: string);
begin
  if FFilterSetHint = AText then Exit;
  FFilterSetHint := AText;
  Invalidate;
end;

procedure TVittixDBGridFooterPanel.SetServerHint(const AText: string);
begin
  if FServerHint = AText then Exit;
  FServerHint := AText;
  Invalidate;
end;

{ --- Selection aggregates --- }

function TVittixDBGridFooterPanel.SelectionAggregateActive: Boolean;
begin
  Result := Assigned(FGrid) and (VittixGrid(FGrid) <> nil) and
    (not Assigned(FAggregationEngine) or not FAggregationEngine.HasSummaryExpressions) and
    (VittixGrid(FGrid).AggregationScope = vdsDefault) and
    (dgMultiSelect in FGrid.Options) and
    Assigned(FGrid.DataSource) and
    Assigned(FGrid.DataSource.DataSet) and
    FGrid.DataSource.DataSet.Active and
    (FGrid.DataSource.DataSet.State = dsBrowse) and
    (FGrid.SelectedRows.Count > 1);
end;

procedure TVittixDBGridFooterPanel.AggregateSelectionValue(
  AField: TField; var Agg: TVittixAggregation);
begin
  TVittixDBGridAggregationEngine.AggregateField(AField, Agg, vatSum);
end;

procedure TVittixDBGridFooterPanel.ComputeSelectionAggregates(
  ARaise: Boolean);
var
  I, RowIndex: Integer;
  Dataset: TDataSet;
  Bookmark: TBookmark;
  Agg: TVittixAggregation;
  Exact: TVittixExactAccumulator;
  BcdValue: TBcd;
  UseExact: Boolean;
  Info: TVittixDBGridColumnInfo;
begin
  SetLength(FSelectionFields, 0);
  SetLength(FSelectionAggregates, 0);
  SetLength(FSelectionExactAggregates, 0);
  SetLength(FSelectionExactTypes, 0);
  SetLength(FSelectionDecimal, 0);
  SetLength(FSelectionErrors, 0);
  if not SelectionAggregateActive then Exit;

  UseExact := Assigned(FAggregationEngine) and
    (FAggregationEngine.NumericMode = vanExact);

  // One slot per visible column, unbound ones included: Paint pairs slots
  // with columns by visible position.
  for I := 0 to FGrid.Columns.Count - 1 do
    if FGrid.Columns[I].Visible then
    begin
      SetLength(FSelectionDecimal, Length(FSelectionDecimal) + 1);
      SetLength(FSelectionErrors, Length(FSelectionErrors) + 1);
      FSelectionDecimal[High(FSelectionDecimal)] := not UseExact and not ARaise and
        Assigned(FGrid.Columns[I].Field) and
        (FGrid.Columns[I].Field.DataType in [ftBCD, ftFMTBcd]);
      SetLength(FSelectionFields, Length(FSelectionFields) + 1);
      SetLength(FSelectionAggregates, Length(FSelectionAggregates) + 1);
      SetLength(FSelectionExactAggregates,
        Length(FSelectionExactAggregates) + 1);
      SetLength(FSelectionExactTypes, Length(FSelectionExactTypes) + 1);
      FSelectionFields[High(FSelectionFields)] := FGrid.Columns[I].Field;
      Info := VittixGrid(FGrid).ColumnInfoByColumn(FGrid.Columns[I]);
      if (Info <> nil) and (Info.SummaryExpression <> '') then
        FSelectionFields[High(FSelectionFields)] := nil;
      FSelectionAggregates[High(FSelectionAggregates)].Clear;
      FSelectionExactAggregates[High(FSelectionExactAggregates)].Clear;
      FSelectionExactTypes[High(FSelectionExactTypes)] := vatSum;
    end;

  if Length(FSelectionFields) = 0 then Exit;

  Dataset := FGrid.DataSource.DataSet;
  Bookmark := nil;
  // Preserve the cursor and controls state across the selection walk.
  if not Dataset.IsEmpty then
    Bookmark := Dataset.GetBookmark;
  // EnableControls below reports a dataset change. Acting on it would repaint
  // this panel, which reads the selection again, without end.
  FReadingSelection := True;
  Dataset.DisableControls;
  try
    for RowIndex := 0 to FGrid.SelectedRows.Count - 1 do
    begin
      // Stale selection entries (deleted rows, reloaded page) must not fail
      // the footer refresh; they no longer identify a row to aggregate.
      if not Dataset.BookmarkValid(FGrid.SelectedRows.Items[RowIndex]) then
        Continue;
      Dataset.GotoBookmark(FGrid.SelectedRows.Items[RowIndex]);
      for I := 0 to High(FSelectionFields) do
      begin
        if (FSelectionFields[I] = nil) or (FSelectionErrors[I] <> '') then Continue;
        if not UseExact and not FSelectionDecimal[I] then
        begin
          Agg := FSelectionAggregates[I];
          if FSelectionFields[I].IsNull then
            Inc(Agg.NullCount)
          else
            try
              AggregateSelectionValue(FSelectionFields[I], Agg);
            except
              // This runs while painting: an exception would repeat forever.
              on E: Exception do
              begin
                if ARaise then raise;
                if E is EIntOverflow then
                  FSelectionErrors[I] := SVittixOverflow
                else
                  FSelectionErrors[I] := SVittixInvalidValue;
              end;
            end;
          FSelectionAggregates[I] := Agg;
        end
        else
        begin
          Exact := FSelectionExactAggregates[I];
          if FSelectionFields[I].IsNull then
            Exact.AddNull
          else if UseExact and (FSelectionFields[I].DataType in [ftShortint, ftByte,
            ftSmallint, ftWord, ftInteger, ftLongWord, ftLargeint, ftAutoInc,
            ftCurrency, ftBCD, ftFMTBcd]) and
            not IsTrustedStoredNumericField(FSelectionFields[I]) then
            Exact.MarkUnsupported
          else
            case FSelectionFields[I].DataType of
              ftShortint, ftByte, ftSmallint, ftWord,
              ftInteger, ftLongWord, ftLargeint, ftAutoInc:
                Exact.AddInt(FSelectionFields[I].AsLargeInt);
              ftCurrency:
                Exact.AddCurrency(FSelectionFields[I].AsCurrency);
              ftBCD, ftFMTBcd:
                if TryGetFieldBcd(FSelectionFields[I], BcdValue) then
                  Exact.AddBcd(BcdValue)
                else
                  Exact.MarkInvalid;
              ftFloat, ftSingle, ftExtended:
                Exact.AddApprox(FSelectionFields[I].AsFloat);
            else
              begin
                Exact.AddCount;
                FSelectionExactTypes[I] := vatCount;
              end;
            end;
          FSelectionExactAggregates[I] := Exact;
        end;
      end;
    end;
  finally
    try
      if Bookmark <> nil then
      begin
        try
          if Dataset.BookmarkValid(Bookmark) then
            Dataset.GotoBookmark(Bookmark);
        finally
          Dataset.FreeBookmark(Bookmark);
        end;
      end;
    finally
      try
        Dataset.EnableControls;
      finally
        FReadingSelection := False;
      end;
    end;
  end;
end;

function TVittixDBGridFooterPanel.VisibleOrdinalOf(AColumn: TColumn): Integer;
var
  I: Integer;
begin
  Result := -1;
  if not Assigned(AColumn) or not Assigned(FGrid) then Exit;
  for I := 0 to FGrid.Columns.Count - 1 do
  begin
    if not FGrid.Columns[I].Visible then Continue;
    Inc(Result);
    if FGrid.Columns[I] = AColumn then Exit;
  end;
  Result := -1;
end;

function TVittixDBGridFooterPanel.SelectionAggregateTextFor(
  AIndex: Integer): string;
var
  Agg: TVittixAggregation;
  Value: Variant;
  Exact: TVittixExactAggregateResult;
begin
  Result := '';
  if (AIndex < 0) or (AIndex > High(FSelectionAggregates)) then Exit;

  if FSelectionErrors[AIndex] <> '' then
    Exit(Format(SVittixSumValue, [FSelectionErrors[AIndex]]));

  if FSelectionDecimal[AIndex] then
  begin
    Exact := FSelectionExactAggregates[AIndex].Finish(Ord(vatSum), -1);
    case Exact.Status of
      veasEmpty: Exit;
      veasOverflow: Exit(Format(SVittixSumValue, [SVittixOverflow]));
      veasInvalid, veasUnsupported:
        Exit(Format(SVittixSumValue, [SVittixInvalidValue]));
    end;
    if VarIsNull(Exact.Value) then Exit;
    Exit(Format(SVittixSumValue,
      [FormatVittixNumericValue('#,##0.00', Exact.Value)]));
  end;

  if Assigned(FAggregationEngine) and
     (FAggregationEngine.NumericMode = vanExact) then
  begin
    if (AIndex > High(FSelectionExactAggregates)) then Exit;
    Exact := FSelectionExactAggregates[AIndex].Finish(Ord(FSelectionExactTypes[AIndex]),
      FAggregationEngine.ExactAvgOutputScale);
    case Exact.Status of
      veasEmpty: Exit;
      veasOverflow:
        begin
          Result := Format(SVittixSumValue, [SVittixOverflow]);
          Exit;
        end;
      veasInvalid:
        begin
          Result := Format(SVittixSumValue, [SVittixInvalidValue]);
          Exit;
        end;
      veasUnsupported:
        begin
          Result := Format(SVittixSumValue, [SVittixUnsupported]);
          Exit;
        end;
    end;
    if VarIsNull(Exact.Value) then Exit;
    if FSelectionExactTypes[AIndex] = vatCount then
      Exit(Format(SVittixCountValue, [VarToStr(Exact.Value)]));
    if VarType(Exact.Value) = varFMTBcd then
      Result := Format(SVittixSumValue, [BcdToStr(VarToBcd(Exact.Value),
        TFormatSettings.Invariant)])
    else
      Result := Format(SVittixSumValue, [VarToStr(Exact.Value)]);
    Exit;
  end;

  Agg := FSelectionAggregates[AIndex];
  if Agg.Count = 0 then Exit;

  if FSelectionFields[AIndex].DataType in [ftShortint, ftByte, ftSmallint,
    ftInteger, ftLongWord, ftLargeint, ftWord, ftAutoInc, ftSingle, ftExtended,
    ftFloat, ftCurrency, ftBCD, ftFMTBcd] then
  begin
    Value := Agg.GetValue(vatSum);
    if VarIsNull(Value) then Exit('');
    Result := Format(SVittixSumValue,
      [FormatVittixNumericValue('#,##0.00', Value)]);
  end
  else
    Result := Format(SVittixCountValue, [IntToStr(Agg.Count)]);
end;

function TVittixDBGridFooterPanel.GetSelectionAggregateText(
  AColumn: TColumn): string;
var
  Ordinal: Integer;
begin
  Result := '';
  if not SelectionAggregateActive then Exit;

  Ordinal := VisibleOrdinalOf(AColumn);
  if Ordinal < 0 then Exit;

  ComputeSelectionAggregates(True);
  Result := SelectionAggregateTextFor(Ordinal);
end;

end.
