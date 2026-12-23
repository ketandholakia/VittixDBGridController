unit Vittix.DBGrid.Filter.Row;

interface

uses Winapi.Messages, System.Classes, System.SysUtils, System.Types, System.Generics.Collections,
  Data.DB, Vcl.Controls, Vcl.StdCtrls, Vcl.Graphics;

type
  TVittixFilterRowColumn = record
    FieldName, Caption: string;
    Bounds: TRect;
    Enabled: Boolean;
  end;
  TVittixFilterRowRead = function(const FieldName: string): string of object;
  TVittixFilterRowApply = procedure(const FieldName, Text: string) of object;
  TVittixFilterRowState = function: string of object;

  TVittixColumnFilterEdit = class(TEdit)
  private
    FFieldName, FBaseline, FError: string;
    FDirty: Boolean;
    procedure CMWantSpecialKey(var Message: TMessage); message CM_WANTSPECIALKEY;
  public
    property FieldName: string read FFieldName;
    property Dirty: Boolean read FDirty;
    property ErrorText: string read FError;
  end;

  TVittixDBGridFilterRow = class;
  TVittixFilterRowLink = class(TDataLink)
  private FRow: TVittixDBGridFilterRow;
  protected
    procedure ActiveChanged; override;
    procedure EditingChanged; override;
    procedure DataSetChanged; override;
    procedure DataSetScrolled(Distance: Integer); override;
  public constructor Create(Row: TVittixDBGridFilterRow);
  end;

  TVittixDBGridFilterRow = class(TCustomControl)
  private
    FEditors: TObjectList<TVittixColumnFilterEdit>;
    FLink: TVittixFilterRowLink;
    FRead: TVittixFilterRowRead;
    FApply: TVittixFilterRowApply;
    FState: TVittixFilterRowState;
    FSyncing, FApplying: Boolean;
    FLastError: string;
    FBoundData: TDataSet;
    procedure Changed(Sender: TObject);
    procedure EditorKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure EditorKeyPress(Sender: TObject; var Key: Char);
    procedure StyleEditor(Edit: TVittixColumnFilterEdit);
  protected procedure Paint; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure Bind(Source: TDataSource; Read: TVittixFilterRowRead;
      Apply: TVittixFilterRowApply; State: TVittixFilterRowState);
    procedure SyncColumns(const Columns: TArray<TVittixFilterRowColumn>);
    procedure RefreshValues;
    procedure ApplyField(const FieldName: string);
    procedure CancelField(const FieldName: string);
    function EditorForField(const FieldName: string): TVittixColumnFilterEdit;
    property Applying: Boolean read FApplying;
    property LastError: string read FLastError;
    property Font;
  end;

implementation

uses Winapi.Windows, System.Math, Vittix.DBGrid.Styles,
  Vittix.DBGrid.Filter.Engine;

// Checklist filters are summarised; their text is not meant for typing.
function ListSummary(const Text: string; out Summary: string): Boolean;
var
  Index, Count: Integer;
  Payload: string;
  Values: TArray<string>;
  Blank: Boolean;
  Mode: TVittixFilterMatchMode;
begin
  Result := VittixFilterTryParseOperatorText(Text, Index, Payload);
  if not Result then Exit;
  Mode := VittixFilterOperatorDefinition(Index).Mode;
  Result := (Mode in [vfmInList, vfmNotInList]) and
    VittixFilterTryParseList(Payload, Values, Blank);
  if not Result then Exit;
  Count := Length(Values) + Ord(Blank);
  if Mode = vfmInList then Summary := Format('%d selected', [Count])
  else Summary := Format('%d excluded', [Count]);
end;

procedure TVittixColumnFilterEdit.CMWantSpecialKey(var Message: TMessage);
begin
  inherited;
  if (Message.WParam = VK_RETURN) or (Message.WParam = VK_ESCAPE) then Message.Result := 1;
end;

constructor TVittixFilterRowLink.Create(Row: TVittixDBGridFilterRow);
begin inherited Create; FRow := Row end;
procedure TVittixFilterRowLink.ActiveChanged;
begin if FRow <> nil then FRow.RefreshValues end;
procedure TVittixFilterRowLink.EditingChanged;
begin if FRow <> nil then FRow.RefreshValues end;
procedure TVittixFilterRowLink.DataSetChanged;
begin if FRow <> nil then FRow.RefreshValues end;
procedure TVittixFilterRowLink.DataSetScrolled(Distance: Integer);
begin end;

constructor TVittixDBGridFilterRow.Create(AOwner: TComponent);
begin
  inherited;
  FEditors := TObjectList<TVittixColumnFilterEdit>.Create(True);
  FLink := TVittixFilterRowLink.Create(Self);
  ParentColor := False; TabStop := False;
  ControlStyle := ControlStyle + [csOpaque];
end;

destructor TVittixDBGridFilterRow.Destroy;
begin
  FRead := nil; FApply := nil; FState := nil;
  FLink.FRow := nil; FLink.Free; FEditors.Free; inherited;
end;

procedure TVittixDBGridFilterRow.Bind(Source: TDataSource; Read: TVittixFilterRowRead;
  Apply: TVittixFilterRowApply; State: TVittixFilterRowState);
begin
  FRead := Read; FApply := Apply; FState := State; FLink.DataSource := Source;
end;

function TVittixDBGridFilterRow.EditorForField(const FieldName: string): TVittixColumnFilterEdit;
var Edit: TVittixColumnFilterEdit;
begin
  for Edit in FEditors do if SameText(Edit.FieldName, FieldName) then Exit(Edit);
  Result := nil;
end;

procedure TVittixDBGridFilterRow.StyleEditor(Edit: TVittixColumnFilterEdit);
begin
  Edit.Color := TVittixStylePalette.WindowColor(Self);
  Edit.Font.Color := TVittixStylePalette.TextColor(Self);
  if Edit.FError <> '' then Edit.Font.Color := TVittixStylePalette.ErrorColor(Self);
  if Edit.FError <> '' then Edit.Hint := Edit.FError
  else Edit.Hint := Edit.FieldName + ': Enter applies; Esc reloads; Ctrl+Delete clears';
end;

procedure TVittixDBGridFilterRow.SyncColumns(const Columns: TArray<TVittixFilterRowColumn>);
var I, J: Integer; Found: Boolean; Edit: TVittixColumnFilterEdit; Reason: string;
begin
  if FSyncing or FApplying then Exit;
  FSyncing := True;
  try
    // Reuse controls by field, including their drafts, through reordering/scroll.
    // Keep unchanged editors visible: hide/show cycles can lose keyboard focus
    // and showing state while an ancestor form is still being shown.
    Reason := ''; if Assigned(FState) then Reason := FState();
    for I := 0 to High(Columns) do
    begin
      Edit := EditorForField(Columns[I].FieldName);
      if Edit = nil then
      begin
        Edit := TVittixColumnFilterEdit.Create(nil); FEditors.Add(Edit);
        Edit.FFieldName := Columns[I].FieldName; Edit.Parent := Self;
        Edit.MaxLength := 4096; Edit.OnChange := Changed;
        Edit.OnKeyDown := EditorKeyDown; Edit.OnKeyPress := EditorKeyPress;
        Edit.ShowHint := True; Edit.TextHint := 'Filter (Enter)';
        if Assigned(FRead) then Edit.FBaseline := FRead(Edit.FieldName);
        Edit.Text := Edit.FBaseline;
      end;
      Edit.Font.Assign(Font); StyleEditor(Edit);
      Edit.Enabled := Columns[I].Enabled and (Reason = '');
      if Reason <> '' then Edit.Hint := Reason;
      Edit.SetBounds(Columns[I].Bounds.Left + 1, 2,
        Max(0, Columns[I].Bounds.Width - 2), Max(0, Height - 4));
      Edit.TabOrder := I;
      Edit.Visible := Columns[I].Bounds.Width >= 12;
    end;
    // Hidden fields are supplied with empty bounds and retain their drafts.
    for I := FEditors.Count - 1 downto 0 do
    begin
      Found := False;
      for J := 0 to High(Columns) do
        if SameText(FEditors[I].FieldName, Columns[J].FieldName) then begin Found := True; Break end;
      if not Found then FEditors.Delete(I);
    end;
  finally FSyncing := False end;
  RefreshValues;
end;

procedure TVittixDBGridFilterRow.RefreshValues;
var Edit: TVittixColumnFilterEdit; Text, Reason, Shown: string; NewBinding, IsList: Boolean;
begin
  if FSyncing or FApplying or not Assigned(FRead) then Exit;
  FSyncing := True;
  try
    NewBinding := FBoundData <> FLink.DataSet; FBoundData := FLink.DataSet;
    Reason := ''; if Assigned(FState) then Reason := FState();
    for Edit in FEditors do
    begin
      Text := FRead(Edit.FieldName);
      if NewBinding then begin Edit.FDirty := False; Edit.FError := '' end;
      if not Edit.FDirty then
      begin
        Edit.FBaseline := Text; IsList := ListSummary(Text, Shown);
        if not IsList then Shown := Text;
        Edit.ReadOnly := IsList;
        if Edit.Text <> Shown then Edit.Text := Shown;
        Edit.FError := '';
      end;
      Edit.Enabled := (Reason = '') and (FLink.DataSet <> nil) and
        (FLink.DataSet.FindField(Edit.FieldName) <> nil);
      StyleEditor(Edit);
      if Edit.ReadOnly then
        Edit.Hint := Edit.FieldName + ': checklist filter; Ctrl+Delete clears';
      if Reason <> '' then Edit.Hint := Reason;
    end;
  finally FSyncing := False end;
end;

procedure TVittixDBGridFilterRow.Changed(Sender: TObject);
var Edit: TVittixColumnFilterEdit;
begin
  if FSyncing then Exit;
  Edit := TVittixColumnFilterEdit(Sender);
  Edit.FDirty := Edit.Text <> Edit.FBaseline; Edit.FError := ''; FLastError := '';
  StyleEditor(Edit);
end;

procedure TVittixDBGridFilterRow.ApplyField(const FieldName: string);
var Edit: TVittixColumnFilterEdit; Text, Baseline, Reason: string; ContextChecked: Boolean;
begin
  if FApplying then raise EInvalidOp.Create('A filter row apply is already running');
  Edit := EditorForField(FieldName);
  if Edit = nil then raise EArgumentException.Create('No filter editor for ' + FieldName);
  // A summary is not filter text; only clearing it applies anything.
  if Edit.ReadOnly and (Edit.Text <> '') then Exit;
  Text := Edit.Text; Baseline := Edit.FBaseline; FLastError := ''; FApplying := True; ContextChecked := False;
  try
    try
      Reason := ''; if Assigned(FState) then Reason := FState();
      if Reason <> '' then raise EInvalidOp.Create(Reason);
      if not Assigned(FApply) or not Assigned(FRead) then raise EInvalidOp.Create('Filter row is not bound');
      if FRead(FieldName) <> Baseline then
        raise EInvalidOp.Create('Filter changed elsewhere; press Escape to reload it');
      ContextChecked := True;
      FApply(FieldName, Text);
      Edit := EditorForField(FieldName);
      if Edit <> nil then
      begin
        FSyncing := True;
        try
          Edit.FBaseline := FRead(FieldName); Edit.Text := Edit.FBaseline;
          Edit.FDirty := False; Edit.FError := ''; StyleEditor(Edit);
        finally FSyncing := False end;
      end;
    except
      on E: Exception do
      begin
        FLastError := E.Message; Edit := EditorForField(FieldName);
        if Edit <> nil then
        begin
          if ContextChecked and Assigned(FRead) then Edit.FBaseline := FRead(FieldName);
          Edit.FDirty := True; Edit.FError := E.Message; StyleEditor(Edit);
        end;
        raise;
      end;
    end;
  finally FApplying := False end;
  RefreshValues;
end;

procedure TVittixDBGridFilterRow.CancelField(const FieldName: string);
var Edit: TVittixColumnFilterEdit;
begin
  Edit := EditorForField(FieldName); if Edit = nil then Exit;
  Edit.FDirty := False; Edit.FError := ''; FLastError := ''; RefreshValues;
end;

procedure TVittixDBGridFilterRow.EditorKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
var Edit: TVittixColumnFilterEdit; Field: string;
begin
  Edit := TVittixColumnFilterEdit(Sender); Field := Edit.FieldName;
  if ((Key = VK_RETURN) and (Shift = [])) or ((Key = VK_DELETE) and (Shift = [ssCtrl])) then
  begin
    if Key = VK_DELETE then Edit.Text := '';
    Key := 0;
    try ApplyField(Field) except on E: Exception do begin { inline error already set } end end;
  end
  else if (Key = VK_ESCAPE) and (Shift = []) then
  begin CancelField(Field); Key := 0 end;
end;

procedure TVittixDBGridFilterRow.EditorKeyPress(Sender: TObject; var Key: Char);
begin if CharInSet(Key, [#13, #27]) then Key := #0 end;

procedure TVittixDBGridFilterRow.Paint;
begin
  Canvas.Brush.Color := TVittixStylePalette.FaceColor(Self); Canvas.FillRect(ClientRect);
  Canvas.Pen.Color := TVittixStylePalette.ShadowColor(Self);
  Canvas.MoveTo(0, 0); Canvas.LineTo(ClientWidth, 0);
end;

end.
