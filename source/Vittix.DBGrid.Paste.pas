unit Vittix.DBGrid.Paste;

interface

uses
  System.SysUtils,
  Data.DB,
  Vittix.DBGrid,
  Vittix.DBGrid.Editors;

type
  EVittixPasteError = class(Exception);

  /// <summary>Pastes a block of cells copied from a spreadsheet. Every cell is
  /// converted and validated before the first row is written, so a rejected
  /// value leaves the dataset unchanged.</summary>
  TVittixGridPaste = class
  private
    class function ReadNumber(const AText: string; out ADigits: string;
      out ADecimals: Integer): Boolean; static;
    class function ReadDateTime(const AText: string;
      out AValue: TDateTime): Boolean; static;
  public
    /// <summary>Splits tab-separated text into rows of cells. A quoted cell may
    /// hold tabs, line breaks and doubled quotes.</summary>
    class function Parse(const AText: string): TArray<TArray<string>>; static;
    /// <summary>Converts cell text to a value for the field, using the current
    /// locale. Never rounds: a value that would lose digits is refused.
    /// </summary>
    class function Convert(AField: TField; AMaxDecimals: Integer;
      const AText: string; out AValue: Variant;
      out AMessage: string): Boolean; static;
    /// <summary>Pastes at the grid's current cell; returns the number of rows
    /// written. Raises EVittixPasteError.</summary>
    class function Execute(AGrid: TVittixDBGrid; const AText: string;
      AOnValidateCell: TVittixValidateCellEvent): Integer; static;
  end;

implementation

uses
  System.Classes,
  System.Variants,
  System.StrUtils,
  Data.FmtBcd,
  Vcl.DBGrids,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Paging.GlobalScroll,
  Vittix.DBGrid.Strings;

class function TVittixGridPaste.Parse(
  const AText: string): TArray<TArray<string>>;
var
  P, Last: Integer;
  Row: TArray<string>;

  function IsCellEnd(AIndex: Integer): Boolean;
  begin
    Result := (AIndex > Last) or (AText[AIndex] = #9) or
      (AText[AIndex] = #13) or (AText[AIndex] = #10);
  end;

  // Reads a quoted cell. Text that merely starts with a quote is not one.
  function ReadQuoted(out ACell: string): Boolean;
  var
    I: Integer;
  begin
    ACell := '';
    I := P + 1;
    while I <= Last do
    begin
      if AText[I] <> '"' then
        ACell := ACell + AText[I]
      else if (I < Last) and (AText[I + 1] = '"') then
      begin
        ACell := ACell + '"';
        Inc(I);
      end
      else
      begin
        Result := IsCellEnd(I + 1);
        if Result then
          P := I + 1;
        Exit;
      end;
      Inc(I);
    end;
    Result := False;
  end;

var
  Start: Integer;
  Cell: string;
begin
  Result := nil;
  Last := Length(AText);
  // Some programs end clipboard text with a stray null.
  while (Last > 0) and (AText[Last] = #0) do
    Dec(Last);
  P := 1;
  Row := nil;
  while P <= Last do
  begin
    if (AText[P] <> '"') or not ReadQuoted(Cell) then
    begin
      Start := P;
      while not IsCellEnd(P) do
        Inc(P);
      Cell := Copy(AText, Start, P - Start);
    end;
    Row := Row + [Cell];

    if (P <= Last) and (AText[P] = #9) then
    begin
      Inc(P);
      if P > Last then
        Row := Row + ['']; // a trailing tab leaves an empty last cell
      if P <= Last then
        Continue;
    end
    else if P <= Last then
    begin
      if (AText[P] = #13) and (P < Last) and (AText[P + 1] = #10) then
        Inc(P);
      Inc(P);
    end;
    Result := Result + [Row];
    Row := nil;
  end;
end;

// Reads a number as a spreadsheet shows it: thousands separators, the locale's
// currency symbol, and a minus sign or parentheses. ADigits is the exact value
// with '.' as separator. Misplaced separators are refused rather than guessed.
class function TVittixGridPaste.ReadNumber(const AText: string;
  out ADigits: string; out ADecimals: Integer): Boolean;

  function IsSpace(C: Char): Boolean;
  begin
    Result := (C = ' ') or (C = #$00A0) or (C = #$202F);
  end;

  function IsThousands(C: Char): Boolean;
  begin
    Result := (FormatSettings.ThousandSeparator <> #0) and
      ((C = FormatSettings.ThousandSeparator) or
       (IsSpace(C) and IsSpace(FormatSettings.ThousandSeparator)));
  end;

  function TrimSpaces(const S: string): string;
  var
    First, Final: Integer;
  begin
    First := 1;
    Final := Length(S);
    while (First <= Final) and (IsSpace(S[First]) or (S[First] < ' ')) do
      Inc(First);
    while (Final >= First) and (IsSpace(S[Final]) or (S[Final] < ' ')) do
      Dec(Final);
    Result := Copy(S, First, Final - First + 1);
  end;

var
  S, Symbol: string;
  I, GroupDigits, Groups: Integer;
  Negative, SeenDecimal: Boolean;
begin
  Result := False;
  ADigits := '';
  ADecimals := 0;
  S := TrimSpaces(AText);
  Negative := (Length(S) > 2) and (S[1] = '(') and (S[Length(S)] = ')');
  if Negative then
    S := TrimSpaces(Copy(S, 2, Length(S) - 2));

  Symbol := FormatSettings.CurrencyString;
  // The sign can stand on either side of the currency symbol.
  for I := 1 to 2 do
  begin
    if (S <> '') and CharInSet(S[1], ['-', '+']) then
    begin
      if Negative or (ADecimals <> 0) then
        Exit;
      Negative := S[1] = '-';
      ADecimals := 1; // a sign was read; reset below
      S := TrimSpaces(Copy(S, 2, MaxInt));
    end;
    if (Symbol <> '') and StartsText(Symbol, S) then
    begin
      S := TrimSpaces(Copy(S, Length(Symbol) + 1, MaxInt));
      Symbol := '';
    end;
  end;
  ADecimals := 0;
  if (Symbol <> '') and EndsText(Symbol, S) then
    S := TrimSpaces(Copy(S, 1, Length(S) - Length(Symbol)));

  SeenDecimal := False;
  GroupDigits := 0;
  Groups := 0;
  for I := 1 to Length(S) do
    if CharInSet(S[I], ['0'..'9']) then
    begin
      ADigits := ADigits + S[I];
      if SeenDecimal then
        Inc(ADecimals)
      else
        Inc(GroupDigits);
    end
    else if S[I] = FormatSettings.DecimalSeparator then
    begin
      if SeenDecimal or ((Groups > 0) and (GroupDigits <> 3)) then
        Exit;
      SeenDecimal := True;
      ADigits := ADigits + '.';
    end
    else if IsThousands(S[I]) and not SeenDecimal then
    begin
      // Two-digit groups occur in Indian notation: 12,34,567.
      if (GroupDigits = 0) or (GroupDigits > 3) or
         ((Groups > 0) and (GroupDigits < 2)) then
        Exit;
      Inc(Groups);
      GroupDigits := 0;
    end
    else
      Exit;
  if not SeenDecimal and (Groups > 0) and (GroupDigits <> 3) then
    Exit;
  if (ADigits = '') or (ADigits = '.') then
    Exit;

  // Trailing zeros carry no precision.
  if SeenDecimal then
  begin
    while (ADecimals > 0) and (ADigits[Length(ADigits)] = '0') do
    begin
      SetLength(ADigits, Length(ADigits) - 1);
      Dec(ADecimals);
    end;
    if ADigits[Length(ADigits)] = '.' then
      SetLength(ADigits, Length(ADigits) - 1);
    if (ADigits = '') or (ADigits[1] = '.') then
      ADigits := '0' + ADigits;
  end;
  if Negative then
    ADigits := '-' + ADigits;
  Result := True;
end;

class function TVittixGridPaste.ReadDateTime(const AText: string;
  out AValue: TDateTime): Boolean;
var
  Iso: TFormatSettings;
begin
  // yyyy-mm-dd is what the grid's own copy writes. It is tried first so that
  // no locale order can reinterpret it.
  Iso := TFormatSettings.Invariant;
  Iso.DateSeparator := '-';
  Iso.ShortDateFormat := 'yyyy-mm-dd';
  Iso.TimeSeparator := ':';
  if (Length(AText) >= 10) and (AText[5] = '-') then
    Result := TryStrToDateTime(ReplaceStr(AText, 'T', ' '), AValue, Iso)
  else
    Result := TryStrToDateTime(AText, AValue) or TryStrToTime(AText, AValue);
end;

class function TVittixGridPaste.Convert(AField: TField; AMaxDecimals: Integer;
  const AText: string; out AValue: Variant; out AMessage: string): Boolean;

  function Fail(const AReason: string): Boolean;
  begin
    AMessage := AReason;
    Result := False;
  end;

  function InRange(AInt, ALow, AHigh: Int64): Boolean;
  begin
    Result := (AInt >= ALow) and (AInt <= AHigh);
  end;

  function ReadBoolean(out AResult: Boolean): Boolean;
  var
    Names: TArray<string>;
  begin
    Names := nil;
    if AField is TBooleanField then
      Names := TBooleanField(AField).DisplayValues.Split([';']);
    if (Length(Names) > 0) and (Names[0] <> '') and SameText(Names[0], Trim(AText)) then
    begin
      AResult := True;
      Exit(True);
    end;
    if (Length(Names) > 1) and SameText(Names[1], Trim(AText)) then
    begin
      AResult := False;
      Exit(True);
    end;
    AResult := MatchText(Trim(AText), ['True', 'Yes', '1']);
    Result := AResult or MatchText(Trim(AText), ['False', 'No', '0']);
  end;

var
  Digits: string;
  Decimals: Integer;
  IntValue: Int64;
  FloatValue: Double;
  MoneyValue: Currency;
  BcdValue: TBcd;
  DateValue: TDateTime;
  BoolValue, Valid: Boolean;
begin
  Result := True;
  AMessage := '';
  AValue := Null;
  if Trim(AText) = '' then
  begin
    if AField.Required then
      Exit(Fail(Format(SVittixValueRequired, [AField.FieldName])));
    Exit;
  end;

  case AField.DataType of
    ftString, ftWideString, ftFixedChar, ftFixedWideChar:
      begin
        if (AField.Size > 0) and (Length(AText) > AField.Size) then
          Exit(Fail(Format(SVittixPasteTooLong, [AField.Size])));
        AValue := AText;
      end;
    ftMemo, ftWideMemo, ftFmtMemo:
      AValue := AText;
    ftShortint, ftByte, ftSmallint, ftWord, ftInteger, ftLongWord, ftLargeint:
      begin
        if not ReadNumber(AText, Digits, Decimals) then
          Exit(Fail(SVittixPasteNotNumber));
        if Decimals > 0 then
          Exit(Fail(SVittixWholeNumbersOnly));
        Valid := TryStrToInt64(Digits, IntValue);
        if Valid then
          case AField.DataType of
            ftShortint: Valid := InRange(IntValue, Low(ShortInt), High(ShortInt));
            ftByte: Valid := InRange(IntValue, 0, High(Byte));
            ftSmallint: Valid := InRange(IntValue, Low(SmallInt), High(SmallInt));
            ftWord: Valid := InRange(IntValue, 0, High(Word));
            ftInteger: Valid := InRange(IntValue, Low(Integer), High(Integer));
            ftLongWord: Valid := InRange(IntValue, 0, High(Cardinal));
          end;
        if not Valid then
          Exit(Fail(SVittixPasteOutOfRange));
        AValue := IntValue;
      end;
    ftCurrency, ftBCD, ftFMTBcd, ftFloat, ftSingle, ftExtended:
      begin
        if not ReadNumber(AText, Digits, Decimals) then
        begin
          // Scientific notation is a rounded display, so only floating-point
          // fields take it.
          if (AField.DataType in [ftFloat, ftSingle, ftExtended]) and
             (AMaxDecimals < 0) and ContainsText(AText, 'E') and
             TryStrToFloat(Trim(AText), FloatValue) then
          begin
            AValue := FloatValue;
            Exit;
          end;
          Exit(Fail(SVittixPasteNotNumber));
        end;
        case AField.DataType of
          ftCurrency: if (AMaxDecimals < 0) or (AMaxDecimals > 4) then AMaxDecimals := 4;
          ftBCD, ftFMTBcd:
            if (AMaxDecimals < 0) or (AMaxDecimals > AField.Size) then
              AMaxDecimals := AField.Size;
        end;
        if (AMaxDecimals >= 0) and (Decimals > AMaxDecimals) then
          Exit(Fail(Format(SVittixPasteTooManyDecimals, [AMaxDecimals])));
        case AField.DataType of
          ftCurrency, ftBCD:
            begin
              if not TryStrToCurr(Digits, MoneyValue, TFormatSettings.Invariant) then
                Exit(Fail(SVittixPasteOutOfRange));
              AValue := MoneyValue;
            end;
          ftFMTBcd:
            begin
              if not TryStrToBcd(Digits, BcdValue, TFormatSettings.Invariant) then
                Exit(Fail(SVittixPasteOutOfRange));
              AValue := VarFMTBcdCreate(BcdValue);
            end;
        else
          if not TryStrToFloat(Digits, FloatValue, TFormatSettings.Invariant) then
            Exit(Fail(SVittixPasteOutOfRange));
          AValue := FloatValue;
        end;
      end;
    ftDate, ftTime, ftDateTime, ftTimeStamp:
      begin
        if not ReadDateTime(Trim(AText), DateValue) then
          Exit(Fail(SVittixPasteNotDate));
        // A date column must not drop a time, nor a time column a date.
        if ((AField.DataType = ftDate) and (Frac(DateValue) <> 0)) or
           ((AField.DataType = ftTime) and (Trunc(DateValue) <> 0)) or
           ((AField.DataType in [ftDate, ftDateTime, ftTimeStamp]) and
            (Trunc(DateValue) = 0)) then
          Exit(Fail(SVittixPasteNotDate));
        AValue := DateValue;
      end;
    ftBoolean:
      begin
        if not ReadBoolean(BoolValue) then
          Exit(Fail(SVittixPasteNotBoolean));
        AValue := BoolValue;
      end;
  else
    Exit(Fail(SVittixPasteReadOnly));
  end;
end;

class function TVittixGridPaste.Execute(AGrid: TVittixDBGrid;
  const AText: string; AOnValidateCell: TVittixValidateCellEvent): Integer;
const
  MaxErrorsShown = 8;
type
  TPasteRow = record
    Bookmark: TBookmark;
    Values: TArray<Variant>;
  end;
var
  Cells: TArray<TArray<string>>;
  Rows: TArray<TPasteRow>;
  Targets: TArray<TColumn>;
  Infos: TArray<TVittixDBGridColumnInfo>;
  Data: TDataSet;
  Errors: TStringList;
  ErrorCount: Integer;

  procedure AddError(ARow: Integer; AColumn: TColumn; const AMessage: string);
  begin
    Inc(ErrorCount);
    if ErrorCount <= MaxErrorsShown then
      Errors.Add(Format(SVittixPasteCellError,
        [ARow + 1, AColumn.Title.Caption, AMessage]));
  end;

  procedure ResolveTargets;
  var
    I, Width: Integer;
    Column: TColumn;
  begin
    Width := 0;
    for I := 0 to High(Cells) do
      if Length(Cells[I]) > Width then
        Width := Length(Cells[I]);
    I := AGrid.SelectedIndex;
    while (I >= 0) and (I < AGrid.Columns.Count) and (Length(Targets) < Width) do
    begin
      Column := AGrid.Columns[I];
      if Column.Visible then
      begin
        Targets := Targets + [Column];
        Infos := Infos + [AGrid.ColumnInfoByColumn(Column)];
      end;
      Inc(I);
    end;
    if Length(Targets) < Width then
      raise EVittixPasteError.CreateFmt(SVittixPasteTooWide,
        [Width, Length(Targets)]);
    for I := 0 to High(Targets) do
    begin
      Column := Targets[I];
      // Lookup keys and custom text conversions have no safe text form.
      if Column.ReadOnly or (Column.Field = nil) or
         not Column.Field.CanModify or (Column.Field.FieldKind <> fkData) or
         (Column.Field.DataType = ftAutoInc) or
         Assigned(Column.Field.OnSetText) or
         (Assigned(Infos[I]) and (Infos[I].EditorKind = veLookup)) then
        raise EVittixPasteError.CreateFmt(SVittixPasteColumn,
          [Column.Title.Caption, SVittixPasteReadOnly]);
    end;
  end;

  // Pick lists take a listed caption or value and store the value.
  function FindPickItem(AInfo: TVittixDBGridColumnInfo; var ACell: string): Boolean;
  var
    Items: TArray<TVittixPickItem>;
    Item: TVittixPickItem;
  begin
    Items := TVittixDBGridEditors.ParsePickItems(AInfo.PickItems);
    for Item in Items do
      if SameText(Item.Caption, Trim(ACell)) then
      begin
        if Item.HasValue then
          ACell := Item.Value
        else
          ACell := Item.Caption;
        Exit(True);
      end;
    for Item in Items do
      if Item.HasValue and SameText(Item.Value, Trim(ACell)) then
      begin
        ACell := Item.Value;
        Exit(True);
      end;
    Result := False;
  end;

  procedure ReadCell(ARow, ACol: Integer; out AValue: Variant);
  var
    Cell, Message: string;
    MaxDecimals: Integer;
    Info: TVittixDBGridColumnInfo;
    Field: TField;
    Valid: Boolean;
  begin
    Cell := Cells[ARow][ACol];
    Info := Infos[ACol];
    Field := Targets[ACol].Field;
    MaxDecimals := -1;
    if Assigned(Info) then
      case Info.EditorKind of
        vePickList:
          if (Trim(Cell) <> '') and not FindPickItem(Info, Cell) then
          begin
            AddError(ARow, Targets[ACol], SVittixValueNotListed);
            Exit;
          end;
        veMaskedNumber: MaxDecimals := Info.DecimalPlaces;
      end;
    Valid := Convert(Field, MaxDecimals, Cell, AValue, Message);
    // The shared rules do not compare FMTBCD values with Min/Max.
    if Valid and (Field.DataType = ftFMTBcd) and not VarIsNull(AValue) then
      Valid := TVittixDBGridEditors.ValidateEditorValue(Info, Field,
        BcdToDouble(VarToBcd(AValue)), Message);
    if Valid then
      Valid := TVittixDBGridEditors.RunValidation(AGrid, Targets[ACol], Info,
        Field, AValue, AOnValidateCell, Message);
    if not Valid then
      AddError(ARow, Targets[ACol], Message);
  end;

  procedure ReadRows;
  var
    I, J: Integer;
  begin
    SetLength(Rows, Length(Cells));
    for I := 0 to High(Cells) do
    begin
      // Eof can already be set on the last row, so test it only after moving.
      if I > 0 then
      begin
        Data.Next;
        if Data.Eof then
          raise EVittixPasteError.CreateFmt(SVittixPasteTooTall,
            [Length(Cells), I]);
      end;
      Rows[I].Bookmark := Data.GetBookmark;
      if not Data.BookmarkValid(Rows[I].Bookmark) then
        raise EVittixPasteError.Create(SVittixPasteNoBookmarks);
      SetLength(Rows[I].Values, Length(Cells[I]));
      for J := 0 to High(Cells[I]) do
        ReadCell(I, J, Rows[I].Values[J]);
    end;
  end;

  procedure WriteRow(const ARow: TPasteRow);
  var
    J: Integer;
  begin
    Data.GotoBookmark(ARow.Bookmark);
    Data.Edit;
    for J := 0 to High(ARow.Values) do
      if VarIsNull(ARow.Values[J]) then
        Targets[J].Field.Clear
      else
        Targets[J].Field.Value := ARow.Values[J];
    Data.Post;
  end;

var
  I: Integer;
  Start: TBookmark;
  Paged: IVittixGlobalPageScroll;
begin
  Result := 0;
  Cells := Parse(AText);
  if Cells = nil then
    Exit;
  Data := nil;
  if Assigned(AGrid.DataSource) then
    Data := AGrid.DataSource.DataSet;
  if (Data = nil) or not Data.Active or Data.IsEmpty then
    raise EVittixPasteError.Create(SVittixPasteNoRow);
  if Data.State <> dsBrowse then
    raise EVittixPasteError.Create(SVittixPasteFinishEdit);
  if AGrid.ReadOnly or not (dgEditing in AGrid.Options) or not Data.CanModify then
    raise EVittixPasteError.Create(SVittixPasteGridReadOnly);
  // Moving down such a dataset replaces the loaded page, and with it the
  // bookmarks this needs to come back to.
  if Supports(Data, IVittixGlobalPageScroll, Paged) and Paged.GlobalScrollActive then
    raise EVittixPasteError.Create(SVittixPastePaged);
  ResolveTargets;

  ErrorCount := 0;
  Errors := TStringList.Create;
  try
    Data.DisableControls;
    try
      Start := Data.GetBookmark;
      try
        ReadRows;
        if ErrorCount > MaxErrorsShown then
          Errors.Add(Format(SVittixPasteMoreErrors, [ErrorCount - MaxErrorsShown]));
        if ErrorCount > 0 then
          raise EVittixPasteError.Create(SVittixPasteRejected + sLineBreak +
            sLineBreak + TrimRight(Errors.Text));

        for I := 0 to High(Rows) do
          try
            WriteRow(Rows[I]);
            Inc(Result);
          except
            on E: Exception do
            begin
              if Data.State in dsEditModes then
                Data.Cancel;
              raise EVittixPasteError.CreateFmt(SVittixPasteStopped,
                [I + 1, E.Message, Result]);
            end;
          end;
      finally
        if Data.BookmarkValid(Start) then
          Data.GotoBookmark(Start);
      end;
    finally
      Data.EnableControls;
    end;
  finally
    Errors.Free;
  end;
end;

end.
