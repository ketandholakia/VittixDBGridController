unit Vittix.DBGrid.Conditions;

interface

uses Data.DB, Vittix.DBGrid.ColumnInfo;

type
  TVittixCellConditionEvaluator = class
  public
    class function Matches(Rule: TVittixDBGridCellCondition; Field: TField): Boolean; static;
  end;

implementation

uses System.SysUtils, System.Math, System.DateUtils, Data.FmtBcd,
  Data.SqlTimSt, Vittix.DBGrid.Exact.Aggregation;

type
  TValueKind = (ckDecimal, ckApproximate, ckDate, ckTime, ckDateTime,
    ckTimestamp, ckText, ckBoolean);
  TCellValue = record
    Kind: TValueKind;
    Text: string;
    Number: Double;
    Stamp: TSQLTimeStamp;
  end;

function DecimalOperand(const Text: string; out Native: string): Boolean;
var S: string; I, P, Scale: Integer; B: TBcd;
begin
  Result := False;
  S := Trim(Text);
  if (S = '') or (Length(S) > 128) then Exit;
  for I := 1 to Length(S) do
    if not CharInSet(S[I], ['0'..'9', '.', '+', '-']) then Exit;
  if not TryParseExactDecimalText(S, TFormatSettings.Invariant, B, P, Scale) then Exit;
  Native := BcdToStr(B, TFormatSettings.Invariant);
  Result := True;
end;

procedure DecimalParts(const Text: string; out Negative: Boolean;
  out Whole, Fraction: string);
var S: string; Dot: Integer;
begin
  S := Text;
  Negative := (S <> '') and (S[1] = '-');
  if (S <> '') and CharInSet(S[1], ['+', '-']) then Delete(S, 1, 1);
  Dot := Pos('.', S);
  Whole := S; Fraction := '';
  if Dot > 0 then
  begin Whole := Copy(S, 1, Dot - 1); Fraction := Copy(S, Dot + 1, MaxInt) end;
  while (Length(Whole) > 1) and (Whole[1] = '0') do Delete(Whole, 1, 1);
  if Whole = '' then Whole := '0';
  while (Fraction <> '') and (Fraction[Length(Fraction)] = '0') do
    Delete(Fraction, Length(Fraction), 1);
  if (Whole = '0') and (Fraction = '') then Negative := False;
end;

function CompareDecimal(const A, B: string): Integer;
var AN, BN: Boolean; AW, BW, AF, BF: string; Width: Integer;
begin
  DecimalParts(A, AN, AW, AF); DecimalParts(B, BN, BW, BF);
  if AN <> BN then begin if AN then Exit(-1) else Exit(1) end;
  if Length(AW) < Length(BW) then Result := -1
  else if Length(AW) > Length(BW) then Result := 1
  else if AW < BW then Result := -1
  else if AW > BW then Result := 1
  else
  begin
    Width := Max(Length(AF), Length(BF));
    AF := AF + StringOfChar('0', Width - Length(AF));
    BF := BF + StringOfChar('0', Width - Length(BF));
    if AF < BF then Result := -1 else if AF > BF then Result := 1 else Result := 0;
  end;
  if AN then Result := -Result;
end;

function Digits(const S: string; Start, Count: Integer; out Value: Integer): Boolean;
var I: Integer;
begin
  Value := 0;
  Result := False;
  if (Start < 1) or (Start + Count - 1 > Length(S)) then Exit;
  for I := Start to Start + Count - 1 do
  begin
    if not CharInSet(S[I], ['0'..'9']) then Exit;
    Value := Value * 10 + Ord(S[I]) - Ord('0');
  end;
  Result := True;
end;

function ChronologicalDate(Value: TDateTime): Double;
begin
  // Negative TDateTime stores time as an absolute fraction: -1.75 is
  // 1899-12-29 18:00, later than -1.25. Compare signed days plus time.
  if Value < 0 then Result := Trunc(Value) - Frac(Value) else Result := Value;
end;

function ParseDate(const Text: string; Kind: TValueKind; out Value: TCellValue): Boolean;
var S, Time: string; Y, M, D, H, N, Sec, Fraction, Places, I: Integer;
  DateValue, TimeValue: TDateTime;
begin
  Result := False;
  S := Trim(Text);
  if Length(S) > 29 then Exit;
  Y := 1899; M := 12; D := 30;
  H := 0; N := 0; Sec := 0; Fraction := 0; Places := 0;
  if Kind <> ckTime then
  begin
    if (Length(S) < 10) or (S[5] <> '-') or (S[8] <> '-') or
      not Digits(S, 1, 4, Y) or not Digits(S, 6, 2, M) or
      not Digits(S, 9, 2, D) or not TryEncodeDate(Y, M, D, DateValue) then Exit;
    Time := '';
    if Length(S) > 10 then
    begin
      if (Kind = ckDate) or (S[11] <> 'T') then Exit;
      Time := Copy(S, 12, MaxInt);
      if Time = '' then Exit;
    end;
  end
  else Time := S;
  if Time <> '' then
  begin
    if (Length(Time) < 8) or (Time[3] <> ':') or (Time[6] <> ':') or
      not Digits(Time, 1, 2, H) or not Digits(Time, 4, 2, N) or
      not Digits(Time, 7, 2, Sec) or not TryEncodeTime(H, N, Sec, 0, TimeValue) then Exit;
    if Length(Time) > 8 then
    begin
      if Time[9] <> '.' then Exit;
      Places := Length(Time) - 9;
      if (Places < 1) or (Places > 9) or
        ((Kind <> ckTimestamp) and (Places > 3)) or
        not Digits(Time, 10, Places, Fraction) then Exit;
    end;
  end;
  if (Kind = ckTime) and (Time = '') then Exit;
  Value := Default(TCellValue); Value.Kind := Kind;
  if Kind = ckTimestamp then
  begin
    for I := Places + 1 to 9 do Fraction := Fraction * 10;
    Value.Stamp.Year := Y; Value.Stamp.Month := M; Value.Stamp.Day := D;
    Value.Stamp.Hour := H; Value.Stamp.Minute := N; Value.Stamp.Second := Sec;
    Value.Stamp.Fractions := Fraction;
  end
  else
  begin
    for I := Places + 1 to 3 do Fraction := Fraction * 10;
    if Kind = ckTime then Value.Number := EncodeTime(H, N, Sec, Fraction)
    else Value.Number := EncodeDateTime(Y, M, D, H, N, Sec, Fraction);
  end;
  if Kind <> ckTimestamp then Value.Number := ChronologicalDate(Value.Number);
  Result := True;
end;

function ReadField(Field: TField; out Value: TCellValue): Boolean;
var K: TClass; B: TBcd; Stamp: TSQLTimeStamp; Check: TDateTime;
begin
  Result := False;
  Value := Default(TCellValue); K := Field.ClassType;
  if Field.FieldKind <> fkData then Exit;
  if IsTrustedStoredNumericField(Field) or (K = TCurrencyField) then
    case Field.DataType of
      ftSmallint, ftInteger, ftWord, ftLongWord, ftAutoInc, ftShortint, ftByte, ftLargeint:
        begin Value.Kind := ckDecimal; Value.Text := IntToStr(Field.AsLargeInt) end;
      ftCurrency:
        begin Value.Kind := ckDecimal; Value.Text := CurrToStr(Field.AsCurrency, TFormatSettings.Invariant) end;
      ftBCD, ftFMTBcd:
        begin
          if not TryGetFieldBcd(Field, B) then Exit;
          Value.Kind := ckDecimal; Value.Text := BcdToStr(B, TFormatSettings.Invariant);
        end;
      ftFloat, ftSingle, ftExtended:
        begin
          Value.Kind := ckApproximate; Value.Number := Field.AsFloat;
          if IsNan(Value.Number) or IsInfinite(Value.Number) then Exit;
        end;
    else Exit end
  else if (K = TDateField) or (K = TTimeField) or (K = TDateTimeField) then
  begin
    if K = TDateField then Value.Kind := ckDate
    else if K = TTimeField then Value.Kind := ckTime else Value.Kind := ckDateTime;
    Value.Number := Field.AsDateTime;
    if IsNan(Value.Number) or IsInfinite(Value.Number) then Exit;
    Value.Number := ChronologicalDate(Value.Number);
  end
  else if K = TSQLTimeStampField then
  begin
    Stamp := TSQLTimeStampField(Field).AsSQLTimeStamp;
    if not TryEncodeDate(Stamp.Year, Stamp.Month, Stamp.Day, Check) or
      not TryEncodeTime(Stamp.Hour, Stamp.Minute, Stamp.Second, 0, Check) or
      (Stamp.Fractions >= 1000000000) then Exit;
    Value.Kind := ckTimestamp; Value.Stamp := Stamp;
  end
  else if K = TBooleanField then
  begin Value.Kind := ckBoolean; Value.Number := Ord(Field.AsBoolean) end
  else if (K = TStringField) or (K = TWideStringField) or
    (K = TMemoField) or (K = TWideMemoField) then
  begin Value.Kind := ckText; Value.Text := Field.AsString end
  else Exit;
  Result := True;
end;

function Operand(const Text: string; Kind: TValueKind; out Value: TCellValue): Boolean;
begin
  Value := Default(TCellValue); Value.Kind := Kind;
  case Kind of
    ckDecimal: Result := DecimalOperand(Text, Value.Text);
    ckApproximate:
      Result := DecimalOperand(Text, Value.Text) and
        TryStrToFloat(Value.Text, Value.Number, TFormatSettings.Invariant) and
        not IsNan(Value.Number) and not IsInfinite(Value.Number);
    ckDate, ckTime, ckDateTime, ckTimestamp: Result := ParseDate(Text, Kind, Value);
    ckBoolean:
      begin
        Result := SameText(Trim(Text), 'true') or SameText(Trim(Text), 'false');
        Value.Number := Ord(SameText(Trim(Text), 'true'));
      end;
  else Result := False end;
end;

function Compare(const A, B: TCellValue): Integer;
var Left, Right: array[0..6] of Cardinal; I: Integer;
begin
  if A.Kind = ckDecimal then Exit(CompareDecimal(A.Text, B.Text));
  if A.Kind = ckTimestamp then
  begin
    Left[0] := A.Stamp.Year; Left[1] := A.Stamp.Month; Left[2] := A.Stamp.Day;
    Left[3] := A.Stamp.Hour; Left[4] := A.Stamp.Minute; Left[5] := A.Stamp.Second;
    Left[6] := A.Stamp.Fractions;
    Right[0] := B.Stamp.Year; Right[1] := B.Stamp.Month; Right[2] := B.Stamp.Day;
    Right[3] := B.Stamp.Hour; Right[4] := B.Stamp.Minute; Right[5] := B.Stamp.Second;
    Right[6] := B.Stamp.Fractions;
    for I := 0 to High(Left) do
      if Left[I] < Right[I] then Exit(-1) else if Left[I] > Right[I] then Exit(1);
    Exit(0);
  end;
  if A.Number < B.Number then Result := -1
  else if A.Number > B.Number then Result := 1 else Result := 0;
end;

function NativeField(Field: TField): Boolean;
var K: TClass;
begin
  K := Field.ClassType;
  Result := (Field.FieldKind = fkData) and
    (IsTrustedStoredNumericField(Field) or (K = TCurrencyField) or
     (K = TDateField) or (K = TTimeField) or (K = TDateTimeField) or
     (K = TSQLTimeStampField) or (K = TBooleanField) or
     (K = TStringField) or (K = TWideStringField) or
     (K = TMemoField) or (K = TWideMemoField));
end;

class function TVittixCellConditionEvaluator.Matches(Rule: TVittixDBGridCellCondition;
  Field: TField): Boolean;
var Value, Low, High: TCellValue; C: Integer;
begin
  Result := False;
  if (Rule = nil) or not Rule.Enabled or (Field = nil) or
    (Field.DataSet = nil) or not Field.DataSet.Active or Field.DataSet.IsEmpty then Exit;
  try
    if Rule.OperatorKind = vccoIsNull then Exit(Field.IsNull);
    if Rule.OperatorKind = vccoIsNotNull then Exit(not Field.IsNull);
    if Rule.ValueMode = vccmText then Exit(Rule.Matches(Field.AsString));
    if not NativeField(Field) or Field.IsNull or not ReadField(Field, Value) then Exit;
    if Value.Kind = ckText then
    begin
      if Rule.OperatorKind in [vccoEquals, vccoNotEquals, vccoContains,
        vccoStartsWith, vccoEndsWith] then Result := Rule.Matches(Value.Text);
      Exit;
    end;
    if not (Rule.OperatorKind in [vccoEquals, vccoNotEquals, vccoGreaterThan,
      vccoGreaterOrEqual, vccoLessThan, vccoLessOrEqual, vccoBetween, vccoNotBetween]) then Exit;
    if (Value.Kind = ckBoolean) and not (Rule.OperatorKind in [vccoEquals, vccoNotEquals]) then Exit;
    if not Operand(Rule.Value, Value.Kind, Low) then Exit;
    C := Compare(Value, Low);
    case Rule.OperatorKind of
      vccoEquals: Result := C = 0;
      vccoNotEquals: Result := C <> 0;
      vccoGreaterThan: Result := C > 0;
      vccoGreaterOrEqual: Result := C >= 0;
      vccoLessThan: Result := C < 0;
      vccoLessOrEqual: Result := C <= 0;
      vccoBetween, vccoNotBetween:
        begin
          if not Operand(Rule.Value2, Value.Kind, High) or (Compare(Low, High) > 0) then Exit;
          Result := (C >= 0) and (Compare(Value, High) <= 0);
          if Rule.OperatorKind = vccoNotBetween then Result := not Result;
        end;
    end;
  except
    // Invalid operands/native representations do not color a cell, including
    // NOT predicates. Application formatting callbacks execute outside this.
    Result := False;
  end;
end;

end.
