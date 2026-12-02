unit Vittix.DBGrid.Selection;

interface

uses System.Types, Data.DB, Vcl.DBGrids, Vcl.Controls, Vcl.Graphics;

type
  TVittixRowSelection = class
  public
    class function ScopeSafe(Grid: TDBGrid): Boolean; static;
    class function ContextKey(Grid: TDBGrid): string; static;
    class function Available(Grid: TDBGrid): Boolean; static;
    class function Checked(Grid: TDBGrid): Boolean; static;
    class function Toggle(Grid: TDBGrid): Boolean; static;
    class procedure Draw(Control: TWinControl; Canvas: TCanvas;
      const Cell: TRect; Checked, Enabled: Boolean); static;
  end;

implementation

uses Winapi.Windows, System.SysUtils, System.TypInfo, System.Math, Vcl.Themes, Vittix.DBGrid.Styles,
  Vittix.DBGrid.Paging.GlobalScroll;

class function TVittixRowSelection.ScopeSafe(Grid: TDBGrid): Boolean;
var Paged: IVittixGlobalPageScroll;
begin
  Result := True;
  if (Grid = nil) or (Grid.DataSource = nil) or (Grid.DataSource.DataSet = nil) then Exit;
  if Supports(Grid.DataSource.DataSet, IVittixGlobalPageScroll, Paged) then
    Result := Paged.GlobalScrollActive;
end;

class function TVittixRowSelection.ContextKey(Grid: TDBGrid): string;
var D: TDataSet; P: PPropInfo; Name: string; Handler: TMethod;
begin
  Result := 'none';
  if (Grid.DataSource = nil) or (Grid.DataSource.DataSet = nil) then Exit;
  D := Grid.DataSource.DataSet;
  Result := UIntToStr(NativeUInt(D)) + ':' + BoolToStr(D.Active, True);
  if not D.Active then Exit;
  Handler := TMethod(D.OnFilterRecord);
  Result := Result + #0 + D.Filter + #0 + BoolToStr(D.Filtered, True) + #0 +
    BoolToStr(foCaseInsensitive in D.FilterOptions, True) +
    BoolToStr(foNoPartialCompare in D.FilterOptions, True) + #0 +
    UIntToStr(NativeUInt(Handler.Code)) + ':' + UIntToStr(NativeUInt(Handler.Data));
  for Name in ['IndexName', 'IndexFieldNames'] do
  begin
    P := GetPropInfo(D.ClassInfo, Name);
    if (P <> nil) and (P.PropType^.Kind in [tkString, tkLString, tkWString, tkUString]) then
      Result := Result + #0 + GetStrProp(D, P);
  end;
end;

class function TVittixRowSelection.Available(Grid: TDBGrid): Boolean;
var D: TDataSet; Mark: TBookmark;
begin
  Result := False;
  if (Grid = nil) or not Grid.Enabled or (Grid.DataSource = nil) then Exit;
  D := Grid.DataSource.DataSet;
  if (D = nil) or not D.Active or D.IsEmpty or (D.State <> dsBrowse) then Exit;
  if not ScopeSafe(Grid) then Exit;
  try
    Mark := D.Bookmark;
    Result := (Length(Mark) > 0) and D.BookmarkValid(Mark);
  except on E: EDatabaseError do Result := False end;
end;

class function TVittixRowSelection.Checked(Grid: TDBGrid): Boolean;
var D: TDataSet; Mark: TBookmark;
begin
  Result := False;
  if (Grid = nil) or (Grid.DataSource = nil) then Exit;
  D := Grid.DataSource.DataSet;
  if (D = nil) or not D.Active or D.IsEmpty or not (D.State in [dsBrowse, dsEdit]) then Exit;
  try
    Mark := D.Bookmark;
    Result := (Length(Mark) > 0) and D.BookmarkValid(Mark) and Grid.SelectedRows.CurrentRowSelected;
  except on E: EDatabaseError do Result := False end;
end;

class function TVittixRowSelection.Toggle(Grid: TDBGrid): Boolean;
begin
  Result := Available(Grid) and (dgMultiSelect in Grid.Options);
  if Result then
  begin
    Grid.SelectedRows.Refresh; // browse state verified; prune expired page bookmarks
    Grid.SelectedRows.CurrentRowSelected := not Grid.SelectedRows.CurrentRowSelected;
  end;
end;

class procedure TVittixRowSelection.Draw(Control: TWinControl; Canvas: TCanvas;
  const Cell: TRect; Checked, Enabled: Boolean);
var Size: Integer; Box: TRect; Button: TThemedButton;
  Style: TCustomStyleServices; Flags: Cardinal;
begin
  Size := Min(MulDiv(13, Control.CurrentPPI, 96), Min(Cell.Width - 2, Cell.Height - 2));
  if Size < 3 then Exit;
  Box := Rect(Cell.Left + (Cell.Width - Size) div 2,
    Cell.Top + (Cell.Height - Size) div 2, 0, 0);
  Box.Right := Box.Left + Size; Box.Bottom := Box.Top + Size;
  if Enabled then
    if Checked then Button := tbCheckBoxCheckedNormal else Button := tbCheckBoxUncheckedNormal
  else
    if Checked then Button := tbCheckBoxCheckedDisabled else Button := tbCheckBoxUncheckedDisabled;
  Style := TVittixStylePalette.ServicesFor(Control);
  if (Style <> nil) and Style.Enabled then Style.DrawElement(Canvas.Handle, Style.GetElementDetails(Button), Box)
  else
  begin
    Flags := DFCS_BUTTONCHECK;
    if Checked then Flags := Flags or DFCS_CHECKED;
    if not Enabled then Flags := Flags or DFCS_INACTIVE;
    DrawFrameControl(Canvas.Handle, Box, DFC_BUTTON, Flags);
  end;
end;

end.
