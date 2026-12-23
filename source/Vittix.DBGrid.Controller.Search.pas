unit Vittix.DBGrid.Controller.Search;

interface

uses System.SysUtils, System.Diagnostics, Data.DB, Vcl.DBGrids,
  Vittix.DBGrid.ColumnInfo;

type
  // A per-controller session. No retained grid/dataset references: each key
  // resolves the current binding, while text and timeout survive engine churn.
  TVittixControllerSearch = class
  private
    FSearchBuffer: string;
    FSearchWatch: TStopwatch;
    FHint: TProc<string>;
    FResult: TProc<string, Boolean>;
    procedure UpdateSearchHint(const Text: string);
    procedure DoIncrementalSearch(const Text: string; Found: Boolean);
    procedure RunIncrementalSearch(Grid: TDBGrid; Data: TDataSet; Columns: TVittixDBGridColumns);
    function IncrementalSearchFieldName(Grid: TDBGrid; Columns: TVittixDBGridColumns): string;
    function IncrementalSearchTimedOut(Timeout: Integer): Boolean;
    function GridIsEditable(Grid: TDBGrid; Data: TDataSet): Boolean;
    function LocateByPrefix(Data: TDataSet; const AFieldName, AText: string): Boolean;
    function FallbackScanForPrefix(Data: TDataSet; const AFieldName, AText: string): Boolean;
  public
    constructor Create(const Hint: TProc<string>; const SearchResult: TProc<string, Boolean>);
    function KeyPress(Grid: TDBGrid; Data: TDataSet; Columns: TVittixDBGridColumns;
      Enabled, Automatic: Boolean; Timeout: Integer; var Key: Char): Boolean;
    procedure ResetSearchBuffer;
    property Buffer: string read FSearchBuffer;
  end;

implementation

uses Vittix.DBGrid.Strings, System.Character;

function IsAsciiText(const S: string): Boolean;
var
  I: Integer;
begin
  for I := 1 to Length(S) do
    if Ord(S[I]) >= $80 then
      Exit(False);
  Result := True;
end;

function UpperCaseUnicode(const S: string): string;
var
  I: Integer;
begin
  // Per-character TCharHelper.ToUpper applies Unicode simple case mapping —
  // accented Latin, Cyrillic and Greek fold correctly and the caseless
  // Indic scripts pass through unchanged. UpperCase would only fold ASCII.
  SetLength(Result, Length(S));
  for I := 1 to Length(S) do
    Result[I] := S[I].ToUpper;
end;

constructor TVittixControllerSearch.Create(const Hint: TProc<string>;
  const SearchResult: TProc<string, Boolean>);
begin
  inherited Create;
  FHint := Hint;
  FResult := SearchResult;
  FSearchWatch := TStopwatch.StartNew;
end;

procedure TVittixControllerSearch.UpdateSearchHint(const Text: string);
begin
  if Assigned(FHint) then FHint(Text);
end;

procedure TVittixControllerSearch.DoIncrementalSearch(const Text: string; Found: Boolean);
begin
  if Assigned(FResult) then FResult(Text, Found);
end;

function TVittixControllerSearch.GridIsEditable(Grid: TDBGrid; Data: TDataSet): Boolean;
var
  Col: TColumn;
  I: Integer;
begin
  // "Editable" mirrors what TDBGrid needs to enter in-place editing: the
  // editing option, a writable grid/column and a modifiable dataset. Any
  // one of them being read-only means typing cannot start an edit, so
  // ismAuto may run the type-ahead search.
  Result := False;
  if not Assigned(Grid) then Exit;
  if not (dgEditing in Grid.Options) then Exit;
  if Grid.ReadOnly then Exit;
  if Assigned(Grid.SelectedField) then
  begin
    if Grid.SelectedField.ReadOnly then Exit;
    Col := nil;
    for I := 0 to Grid.Columns.Count - 1 do
      if Grid.Columns[I].Field = Grid.SelectedField then
      begin Col := Grid.Columns[I]; Break end;
    if Assigned(Col) and Col.ReadOnly then Exit;
  end;
  if not Assigned(Data) or not Data.CanModify then Exit;
  Result := True;
end;

function TVittixControllerSearch.KeyPress(Grid: TDBGrid; Data: TDataSet; Columns: TVittixDBGridColumns;
  Enabled, Automatic: Boolean; Timeout: Integer; var Key: Char): Boolean;
begin
  Result := False;
  if not Assigned(Grid) or not Enabled then Exit;
  // ismAuto keeps printable keys for in-place editing on an editable grid;
  // ismAlways keeps the pre-2.1 behavior of always consuming them.
  if Automatic and GridIsEditable(Grid, Data) then Exit;

  // A closed dataset must never see a search; any pending buffer is stale.
  if not Assigned(Data) or not Data.Active then
  begin
    if FSearchBuffer <> '' then
      ResetSearchBuffer;
    Exit;
  end;

  // In-place editing owns the keyboard: never steal characters while the
  // dataset is in an edit/insert state (the grid's KeyPress override skips
  // delegation while the in-place editor itself is open).
  if Data.State in dsEditModes then Exit;

  if Key = #27 then
  begin
    // Esc clears the buffer. With nothing accumulated, Esc keeps its default
    // grid behavior (e.g. canceling an edit).
    if FSearchBuffer = '' then Exit;
    ResetSearchBuffer;
    Key := #0;
    Result := True;
    Exit;
  end;

  if Key = #8 then
  begin
    if FSearchBuffer = '' then Exit;
    SetLength(FSearchBuffer, Length(FSearchBuffer) - 1);
    // Backspace granularity matches the Windows EDIT control: one UTF-16
    // code unit per keystroke — except that a trailing low surrogate pulls
    // its high surrogate with it, so half of a surrogate pair never
    // survives in the buffer. Combining marks (Indic matras, virama,
    // nukta) are one Char each by the same rule.
    if (Length(FSearchBuffer) > 0) and
       (Ord(FSearchBuffer[Length(FSearchBuffer)]) >= $D800) and
       (Ord(FSearchBuffer[Length(FSearchBuffer)]) <= $DBFF) then
      SetLength(FSearchBuffer, Length(FSearchBuffer) - 1);
    RunIncrementalSearch(Grid, Data, Columns);
    Key := #0;
    Result := True;
    Exit;
  end;

  // Printable characters only; control characters (Tab, Enter, Ctrl+letter
  // combos) keep their grid semantics.
  if Key < #32 then Exit;

  // An expired buffer starts a fresh search instead of growing stale text.
  if (FSearchBuffer <> '') and IncrementalSearchTimedOut(Timeout) then
    FSearchBuffer := '';
  FSearchBuffer := FSearchBuffer + Key;
  FSearchWatch := TStopwatch.StartNew;

  // A high surrogate is half a code point: locating with a lone half is a
  // guaranteed miss, so wait for the completing low surrogate (the next
  // WM_CHAR) before searching. BMP characters — including Indic text
  // injected per character by keyboard hooks — search immediately.
  if (Ord(Key) >= $D800) and (Ord(Key) <= $DBFF) then
  begin
    Key := #0;
    Result := True;
    Exit;
  end;

  RunIncrementalSearch(Grid, Data, Columns);

  // The character was consumed whether or not the search matched; a failed
  // search keeps the buffer so Backspace can recover, and Locate leaves the
  // cursor on the current record.
  Key := #0;
  Result := True;
end;

procedure TVittixControllerSearch.ResetSearchBuffer;
begin
  if FSearchBuffer = '' then Exit;
  FSearchBuffer := '';
  UpdateSearchHint('');
  DoIncrementalSearch('', False);
end;

procedure TVittixControllerSearch.RunIncrementalSearch(Grid: TDBGrid; Data: TDataSet; Columns: TVittixDBGridColumns);
var
  FieldName: string;
  Found: Boolean;
begin
  if FSearchBuffer = '' then
  begin
    // Fully erased buffer: clear the hint and stop searching.
    UpdateSearchHint('');
    DoIncrementalSearch('', False);
    Exit;
  end;

  FieldName := IncrementalSearchFieldName(Grid, Columns);
  Found := (FieldName <> '') and LocateByPrefix(Data, FieldName, FSearchBuffer);
  if Found then
    UpdateSearchHint(Format(SVittixFooterFind, [FSearchBuffer]))
  else
    UpdateSearchHint(Format(SVittixFooterFindNoMatch, [FSearchBuffer]));
  DoIncrementalSearch(FSearchBuffer, Found);
end;

function TVittixControllerSearch.IncrementalSearchFieldName(Grid: TDBGrid; Columns: TVittixDBGridColumns): string;
var
  Info: TVittixDBGridColumnInfo;
  Best: TVittixDBGridColumnInfo;
  I: Integer;
begin
  Result := '';
  if not Assigned(Grid) then Exit;

  // The primary sort column leads the search: the user reads the data in
  // that order, so type-ahead must locate within it.
  Best := nil;
  if Assigned(Columns) then
    for I := 0 to Columns.Count - 1 do
    begin
      Info := Columns[I];
      if (Info.SortOrder <> vsoNone) and
         ((Best = nil) or (Info.SortIndex < Best.SortIndex)) then
        Best := Info;
    end;

  if Assigned(Best) then
    Exit(Best.FieldName);

  // Unsorted: search the current column.
  if Assigned(Grid.SelectedField) and (Grid.SelectedField.FieldName <> '') then
    Exit(Grid.SelectedField.FieldName);

  // Last resort: the first column bound to a field.
  for I := 0 to Grid.Columns.Count - 1 do
    if Grid.Columns[I].FieldName <> '' then
      Exit(Grid.Columns[I].FieldName);
end;

function TVittixControllerSearch.IncrementalSearchTimedOut(Timeout: Integer): Boolean;
begin
  // A timeout of 0 or less expires every accumulated buffer immediately.
  if Timeout <= 0 then
    Exit(True);
  Result := FSearchWatch.ElapsedMilliseconds > Timeout;
end;

function TVittixControllerSearch.LocateByPrefix(Data: TDataSet; const AFieldName,
  AText: string): Boolean;
var
  Field: TField;
  BufferIsUnicode: Boolean;
begin
  Result := False;
  if (AFieldName = '') or (AText = '') then Exit;

  BufferIsUnicode := not IsAsciiText(AText);
  Field := Data.FindField(AFieldName);

  // Midas and FireDAC compare ANSI (ftString) values through a codepage
  // conversion that collapses every non-ASCII character to '?', so a
  // non-ASCII buffer can match the WRONG record on such fields (a
  // Devanagari prefix matched a Gujarati row in testing). Wide string
  // fields compare in UTF-16 — Midas keeps strings wide internally and
  // FireDAC.DatS routes dtWideString through CompareStringW with
  // NORM_IGNORECASE (FireDAC.Stan.Util.FDCompareWideStr) — so the fast
  // Locate path is safe there. ASCII buffers are safe on any field.
  if (not BufferIsUnicode) or
     (Assigned(Field) and
      (Field.DataType in [ftWideString, ftFixedWideChar, ftWideMemo])) then
  begin
    try
      // Prefix, case-insensitive. Locate keeps the cursor on the current
      // record when nothing matches.
      Result := Data.Locate(AFieldName, AText,
        [loCaseInsensitive, loPartialKey]);
    except
      // Datasets without Locate support raise; fall back to a plain scan
      // that preserves the cursor when nothing matches.
      Result := FallbackScanForPrefix(Data, AFieldName, AText);
    end;
  end
  else
    Result := FallbackScanForPrefix(Data, AFieldName, AText);
end;

function TVittixControllerSearch.FallbackScanForPrefix(Data: TDataSet; const AFieldName,
  AText: string): Boolean;
var
  Bookmark: TBookmark;
  Field: TField;
  FoldedBuffer: string;
  BufLen, I: Integer;
  Value: string;
  Matched: Boolean;
begin
  Result := False;
  Field := Data.FindField(AFieldName);
  if not Assigned(Field) or Data.IsEmpty then Exit;

  // Fold the needle once. Per row, only the first BufLen characters are
  // folded (char-wise, via TCharHelper - no per-row string allocation),
  // which keeps a 50k-row scan in the low milliseconds. Char-wise simple
  // case mapping is equivalent to StartsText over fully folded strings.
  FoldedBuffer := UpperCaseUnicode(AText);
  BufLen := Length(FoldedBuffer);
  Bookmark := Data.GetBookmark;
  try
    Data.DisableControls;
    try
      Data.First;
      while not Data.Eof do
      begin
        if not Field.IsNull then
        begin
          Value := Field.AsString;
          if Length(Value) >= BufLen then
          begin
            Matched := True;
            for I := 1 to BufLen do
              if Value[I].ToUpper <> FoldedBuffer[I] then
              begin
                Matched := False;
                Break;
              end;
            if Matched then
              Exit(True); // cursor is already parked on the match
          end;
        end;
        Data.Next;
      end;

      // No match: restore the position the search started from.
      if Bookmark <> nil then
      begin
        try
          if Data.BookmarkValid(Bookmark) then
            Data.GotoBookmark(Bookmark);
        except
        end;
      end;
    finally
      Data.EnableControls;
    end;
  finally
    if Bookmark <> nil then
      Data.FreeBookmark(Bookmark);
  end;
end;

end.
