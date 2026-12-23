unit Vittix.DBGrid.Exact.Aggregation;

interface

uses
  System.SysUtils,
  System.Variants,
  System.Math,
  Data.DB,
  Data.FmtBcd;

type
  TVittixIntegralOperand = record
    Integral: Int64;
    Outside: Integer;
    Fractional, Negative: Boolean;
  end;

  TVittixAggregationNumericMode = (vanLegacy, vanExact);

  TVittixExactAggregateStatus = (
    veasEmpty,
    veasValid,
    veasOverflow,
    veasUnsupported,
    veasInvalid
  );

  TVittixExactAggregateKind = (
    veakNone,
    veakInt64,
    veakCurrency,
    veakDecimal,
    veakApproximate,
    veakTemporal,
    veakText
  );

  TVittixExactAggregateResult = record
    Status: TVittixExactAggregateStatus;
    Kind: TVittixExactAggregateKind;
    Value: Variant;
    NonNullCount: Int64;
    NullCount: Int64;
    Precision: Integer;
    Scale: Integer;
  end;

  TVittixExactAccumulator = record
  private
    FStatus: TVittixExactAggregateStatus;
    FKind: TVittixExactAggregateKind;
    FNonNullCount: Int64;
    FNullCount: Int64;
    FScale: Integer;
    FSumInt: Int64;
    FMinInt: Int64;
    FMaxInt: Int64;
    FSumCurrency: Currency;
    FMinCurrency: Currency;
    FMaxCurrency: Currency;
    FSumBcd: TBcd;
    FMinBcd: TBcd;
    FMaxBcd: TBcd;
    FSumApprox: Double;
    FMinApprox: Double;
    FMaxApprox: Double;
    FMinTemporal: TDateTime;
    FMaxTemporal: TDateTime;
    FMinText: string;
    FMaxText: string;
    FHasSum: Boolean;
    FHasMin: Boolean;
    FHasMax: Boolean;
    FSumOverflow: Boolean;
    function CheckedAddInt(A, B: Int64; out C: Int64): Boolean;
  public
    procedure Clear;
    procedure AddCount;
    procedure AddNull;
    procedure AddInt(AValue: Int64);
    procedure AddCurrency(AValue: Currency);
    procedure AddBcd(const AValue: TBcd);
    procedure AddApprox(AValue: Double);
    procedure AddTemporal(AValue: TDateTime);
    procedure AddText(const AValue: string);
    procedure MarkInvalid;
    procedure MarkUnsupported;
    procedure SetCounts(ANonNullCount, ANullCount: Int64);
    function Finish(AOperation: Integer; AOutputScale: Integer): TVittixExactAggregateResult;
  end;

function TryValidateExactBcd(const AValue: TBcd;
  out APrecision, AScale: Integer): Boolean;
function TryGetFieldBcd(AField: TField; out AValue: TBcd): Boolean;
// Internal shared source contract; custom accessors require a verified adapter.
function IsTrustedStoredNumericField(AField: TField): Boolean;
// Preserve native integral/Currency/BCD digits before applying a numeric mask.
function FormatVittixNumericValue(const AFormat: string;
  const AValue: Variant): string;
function CompileVittixIntegralOperand(const AValue: TBcd): TVittixIntegralOperand;
function VittixVariantToNativeInt64(const AValue: Variant): Int64;
function VittixVariantToNativeCurrency(const AValue: Variant): Currency;
function VittixVariantToDateTime(const AValue: Variant): TDateTime;
function TryParseExactDecimalText(const Text: string;
  const Settings: TFormatSettings;
  out AValue: TBcd;
  out APrecision, AScale: Integer): Boolean;

function CompareVittixDecimalText(const A, B: string): Integer;
// Internal canonical decimal comparison; callers validate digits before use.

implementation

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

function CompareVittixDecimalText(const A, B: string): Integer;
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


function VittixVariantToDateTime(const AValue: Variant): TDateTime;
var
  S: string;
  FS: TFormatSettings;
begin
  case VarType(AValue) of
    varDate:
      Exit(TDateTime(AValue));
  end;
  // FireDAC SQLite aggregate expressions carry no declared column type,
  // so a datetime MIN/MAX arrives as the stored text (ISO 'YYYY-MM-DD
  // HH:MM:SS[.zzz]'). The implicit variant-to-TDateTime assignment would
  // route through varDouble and raise on the text, so parse the ISO text
  // invariantly - with and without a fractional-second part.
  S := VarToStr(AValue);
  FS := TFormatSettings.Invariant;
  FS.DateSeparator := '-';
  FS.ShortDateFormat := 'yyyy-mm-dd';
  FS.TimeSeparator := ':';
  FS.LongTimeFormat := 'hh:nn:ss.zzz';
  FS.DecimalSeparator := '.';
  if not TryStrToDateTime(S, Result, FS) then
  begin
    FS.LongTimeFormat := 'hh:nn:ss';
    if not TryStrToDateTime(S, Result, FS) then
      Result := VarToDateTime(AValue); // last resort: let the engine raise
  end;
end;


function NativeVariantBcd(const AValue: Variant): TBcd;
var
  P, S: Integer;
begin
  if VarIsFMTBcd(AValue) then Result := VarToBcd(AValue)
  else
    case VarType(AValue) of
      varShortInt, varByte, varSmallint, varWord, varInteger, varLongWord, varInt64:
        Result := StrToBcd(IntToStr(Int64(AValue)), TFormatSettings.Invariant);
      varUInt64:
        Result := StrToBcd(UIntToStr(UInt64(AValue)), TFormatSettings.Invariant);
      varCurrency:
        Result := StrToBcd(CurrToStr(Currency(AValue), TFormatSettings.Invariant),
          TFormatSettings.Invariant);
    else
      raise EInvalidOp.Create('Native numeric result required; approximate conversion is unsupported');
    end;
  if not TryValidateExactBcd(Result, P, S) then
    raise EInvalidOp.Create('Invalid native decimal result');
end;

function VittixVariantToNativeInt64(const AValue: Variant): Int64;
var Operand: TVittixIntegralOperand;
begin
  if VarType(AValue) = varUInt64 then
  begin
    if UInt64(AValue) > UInt64(High(Int64)) then
      raise EIntOverflow.Create('Unsigned aggregate exceeds Int64 capacity');
    Exit(Int64(UInt64(AValue)));
  end;
  case VarType(AValue) of
    varShortInt, varByte, varSmallint, varWord, varInteger, varLongWord, varInt64:
      Exit(Int64(AValue));
  end;
  Operand := CompileVittixIntegralOperand(NativeVariantBcd(AValue));
  if Operand.Outside <> 0 then
    raise EIntOverflow.Create('Native aggregate exceeds legacy Int64 capacity');
  if Operand.Fractional then
    raise EInvalidOp.Create('Fractional result cannot represent an integral aggregate');
  Result := Operand.Integral;
end;

function VittixVariantToNativeCurrency(const AValue: Variant): Currency;
var Native, Retained: TBcd;
begin
  if VarType(AValue) = varCurrency then Exit(Currency(AValue));
  Native := NativeVariantBcd(AValue);
  if not TryStrToCurr(BcdToStr(Native, TFormatSettings.Invariant), Result,
    TFormatSettings.Invariant) then
    raise EIntOverflow.Create('Native aggregate exceeds legacy Currency capacity; use exact aggregation');
  Retained := StrToBcd(CurrToStr(Result, TFormatSettings.Invariant),
    TFormatSettings.Invariant);
  if BcdCompare(Native, Retained) <> 0 then
    raise EInvalidOp.Create('Native aggregate loses legacy Currency precision; use exact aggregation');
end;

function CompileVittixIntegralOperand(const AValue: TBcd): TVittixIntegralOperand;
var
  Text, Whole, Fraction: string;
  Dot, I, Precision, Scale: Integer;
begin
  if not TryValidateExactBcd(AValue, Precision, Scale) then
    raise EConvertError.Create('Invalid native integral comparison operand');
  Result := Default(TVittixIntegralOperand);
  Result.Negative := (AValue.SignSpecialPlaces and $80) <> 0;
  Text := BcdToStr(AValue, TFormatSettings.Invariant);
  Dot := Pos('.', Text);
  Whole := Text;
  Fraction := '';
  if Dot > 0 then
  begin
    Whole := Copy(Text, 1, Dot - 1);
    Fraction := Copy(Text, Dot + 1, MaxInt);
  end;
  for I := 1 to Length(Fraction) do
    if Fraction[I] <> '0' then Result.Fractional := True;
  if not TryStrToInt64(Whole, Result.Integral) then
    if Result.Negative then Result.Outside := -1 else Result.Outside := 1;
end;

function FormatNativeDecimalDisplay(const Mask: string; const Value: TBcd): string;
var
  Sections: array[0..2] of string;
  Section, First, I, Selected: Integer;
  Quote: Char;
  Negative, Scientific, Zero: Boolean;
begin
  // The installed RTL FormatBcd dereferences nil for scientific zero.
  // Use the legacy mask formatter only for the exact literal zero in the
  // selected scientific section. All working BCD formatting stays unchanged.
  if (Pos('E',Mask)>0) or (Pos('e',Mask)>0) then
  begin
    Zero := (Value.Precision>=1) and (Value.Precision<=64) and
      ((Value.SignSpecialPlaces and $40)=0);
    for I := Low(Value.Fraction) to High(Value.Fraction) do
      if Value.Fraction[I]<>0 then begin Zero := False; Break end;
    if Zero then
    begin
      Section := 0; First := 1; Quote := #0;
      for I := 1 to Length(Mask) do
        if Quote<>#0 then begin if Mask[I]=Quote then Quote := #0 end
        else if (Mask[I]=#39) or (Mask[I]=#34) then Quote := Mask[I]
        else if Mask[I]=';' then
        begin
          if Section=2 then Exit(FormatBcd(Mask,Value));
          Sections[Section] := Copy(Mask,First,I-First); Inc(Section); First := I+1;
        end;
      Sections[Section] := Copy(Mask,First,MaxInt);
      Negative := (Value.SignSpecialPlaces and $80)<>0;
      if Negative then Selected := 1 else Selected := 2;
      if (Selected>Section) or (Sections[Selected]='') then Selected := 0;
      Scientific := False; Quote := #0;
      for I := 1 to Length(Sections[Selected]) do
        if Quote<>#0 then begin if Sections[Selected][I]=Quote then Quote := #0 end
        else if (Sections[Selected][I]=#39) or (Sections[Selected][I]=#34) then Quote := Sections[Selected][I]
        else if (I+2<=Length(Sections[Selected])) and
          CharInSet(Sections[Selected][I],['E','e']) and
          CharInSet(Sections[Selected][I+1],['+','-']) and (Sections[Selected][I+2]='0') then
          Scientific := True;
      if Scientific then
      begin
        // No source decimal is converted to floating point. The literal zero
        // also retains the installed RTL's platform-specific zero exponent.
        Result := FormatFloat(Sections[Selected],0.0);
        if Negative and (Selected=0) then Result := '-'+Result;
        Exit;
      end;
    end;
  end;
  Result := FormatBcd(Mask,Value);
end;

function FormatVittixNumericValue(const AFormat: string;
  const AValue: Variant): string;
var
  Native: TBcd;
begin
  if VarType(AValue) = varFMTBcd then
    Exit(FormatNativeDecimalDisplay(AFormat, VarToBcd(AValue)));
  case VarType(AValue) and varTypeMask of
    varShortInt, varByte, varSmallint, varWord, varInteger, varLongWord, varInt64:
      Native := StrToBcd(IntToStr(Int64(AValue)), TFormatSettings.Invariant);
    varUInt64:
      Native := StrToBcd(UIntToStr(UInt64(AValue)), TFormatSettings.Invariant);
    varCurrency:
      Native := StrToBcd(CurrToStr(Currency(AValue), TFormatSettings.Invariant),
        TFormatSettings.Invariant);
  else
    Exit(FormatFloat(AFormat, AValue));
  end;
  Result := FormatNativeDecimalDisplay(AFormat, Native);
end;

function BigTrim(const AValue: string): string;
begin
  Result := AValue;
  while (Length(Result) > 1) and (Result[1] = '0') do
    Delete(Result, 1, 1);
  if Result = '' then Result := '0';
end;

function BigCompare(const A, B: string): Integer;
var
  X, Y: string;
begin
  X := BigTrim(A);
  Y := BigTrim(B);
  if Length(X) < Length(Y) then Exit(-1);
  if Length(X) > Length(Y) then Exit(1);
  if X < Y then Exit(-1);
  if X > Y then Exit(1);
  Result := 0;
end;

function BigAdd(const A, B: string): string;
var
  I, J, Carry, Sum: Integer;
  S: string;
begin
  I := Length(A);
  J := Length(B);
  Carry := 0;
  S := '';
  while (I > 0) or (J > 0) or (Carry > 0) do
  begin
    Sum := Carry;
    if I > 0 then
    begin
      Inc(Sum, Ord(A[I]) - Ord('0'));
      Dec(I);
    end;
    if J > 0 then
    begin
      Inc(Sum, Ord(B[J]) - Ord('0'));
      Dec(J);
    end;
    Carry := Sum div 10;
    S := Char(Ord('0') + (Sum mod 10)) + S;
  end;
  Result := BigTrim(S);
end;

function BigSubtract(const A, B: string): string;
var
  I, J, Borrow, Dif: Integer;
  S: string;
begin
  if BigCompare(A, B) < 0 then
    raise EInvalidOp.Create('decimal BigSubtract negative result');
  I := Length(A);
  J := Length(B);
  Borrow := 0;
  S := '';
  while I > 0 do
  begin
    Dif := Ord(A[I]) - Ord('0') - Borrow;
    if J > 0 then
    begin
      Dec(Dif, Ord(B[J]) - Ord('0'));
      Dec(J);
    end;
    if Dif < 0 then
    begin
      Inc(Dif, 10);
      Borrow := 1;
    end
    else
      Borrow := 0;
    S := Char(Ord('0') + Dif) + S;
    Dec(I);
  end;
  Result := BigTrim(S);
end;

function BigMulSmall(const A: string; AValue: Integer): string;
var
  I, Carry, Product: Integer;
  S: string;
begin
  Carry := 0;
  S := '';
  for I := Length(A) downto 1 do
  begin
    Product := (Ord(A[I]) - Ord('0')) * AValue + Carry;
    S := Char(Ord('0') + (Product mod 10)) + S;
    Carry := Product div 10;
  end;
  while Carry > 0 do
  begin
    S := Char(Ord('0') + (Carry mod 10)) + S;
    Carry := Carry div 10;
  end;
  Result := BigTrim(S);
end;

procedure BigDivMod(const ADividend, ADivisor: string;
  out AQuotient, ASubstantialRemainder: string);
var
  I, Digit, QDigit: Integer;
  Remainder, Candidate: string;
  Quotient: string;
begin
  if BigTrim(ADivisor) = '0' then
    raise EDivByZero.Create('exact decimal division by zero');
  Remainder := '0';
  Quotient := '';
  for I := 1 to Length(ADividend) do
  begin
    Digit := Ord(ADividend[I]) - Ord('0');
    if Digit = 0 then Remainder := Remainder + '0'
    else Remainder := Remainder + Char(Ord('0') + Digit);
    Remainder := BigTrim(Remainder);
    QDigit := 0;
    if BigCompare(Remainder, ADivisor) >= 0 then
      for Digit := 9 downto 1 do
      begin
        Candidate := BigMulSmall(ADivisor, Digit);
        if BigCompare(Remainder, Candidate) >= 0 then
        begin
          Remainder := BigSubtract(Remainder, Candidate);
          QDigit := Digit;
          Break;
        end;
      end;
    Quotient := Quotient + Char(Ord('0') + QDigit);
  end;
  AQuotient := BigTrim(Quotient);
  ASubstantialRemainder := Remainder;
end;

function TryBuildExactAverage(const ACoefficient: string;
  ASourceScale: Integer; ACount: Int64; ATargetScale: Integer;
  ANegative: Boolean; out AValue: TBcd): Boolean;
var
  Dividend, Divisor, Quotient, Remainder, TwiceRemainder: string;
  Text, Digits: string;
  Comparison: Integer;
  QOdd: Boolean;
begin
  Result := False;
  AValue := StrToBcd('0', TFormatSettings.Invariant);
  if (ATargetScale < 0) or (ATargetScale > 28) or
     (ACount <= 0) or (ASourceScale < 0) then Exit;
  Dividend := BigTrim(ACoefficient);
  Divisor := IntToStr(ACount);
  if Dividend = '0' then
  begin
    if ATargetScale = 0 then Text := '0'
    else Text := '0.' + StringOfChar('0', ATargetScale);
  end
  else
  begin
    if ATargetScale >= ASourceScale then
      Dividend := Dividend + StringOfChar('0',
        ATargetScale - ASourceScale)
    else
      Divisor := Divisor + StringOfChar('0',
        ASourceScale - ATargetScale);

    BigDivMod(Dividend, Divisor, Quotient, Remainder);
    TwiceRemainder := BigAdd(Remainder, Remainder);
    Comparison := BigCompare(TwiceRemainder, Divisor);
    QOdd := (Length(Quotient) > 0) and
      (((Ord(Quotient[Length(Quotient)]) - Ord('0')) mod 2) = 1);
    if (Comparison > 0) or ((Comparison = 0) and QOdd) then
      Quotient := BigAdd(Quotient, '1');

    Digits := Quotient;
    if ATargetScale = 0 then
      Text := Digits
    else
    begin
      while Length(Digits) <= ATargetScale do
        Digits := '0' + Digits;
      Text := Copy(Digits, 1, Length(Digits) - ATargetScale) + '.' +
        Copy(Digits, Length(Digits) - ATargetScale + 1, ATargetScale);
    end;
  end;
  if ANegative and (Text <> '0') then Text := '-' + Text;
  try
    AValue := StrToBcd(Text, TFormatSettings.Invariant);
    Result := True;
  except
    Result := False;
  end;
end;

procedure TVittixExactAccumulator.Clear;
begin
  FStatus := veasEmpty;
  FKind := veakNone;
  FNonNullCount := 0;
  FNullCount := 0;
  FScale := 0;
  FSumInt := 0;
  FMinInt := 0;
  FMaxInt := 0;
  FSumCurrency := 0;
  FMinCurrency := 0;
  FMaxCurrency := 0;
  FSumApprox := 0;
  FMinApprox := 0;
  FMaxApprox := 0;
  FMinTemporal := 0;
  FMaxTemporal := 0;
  FMinText := '';
  FMaxText := '';
  FSumBcd := StrToBcd('0', TFormatSettings.Invariant);
  FMinBcd := FSumBcd;
  FMaxBcd := FSumBcd;
  FHasSum := False;
  FHasMin := False;
  FHasMax := False;
  FSumOverflow := False;
end;

procedure TVittixExactAccumulator.AddNull;
begin
  if FNullCount < High(Int64) then
    Inc(FNullCount)
  else
    FStatus := veasOverflow;
end;

procedure TVittixExactAccumulator.AddCount;
begin
  if FNonNullCount = High(Int64) then
  begin
    FStatus := veasOverflow;
    Exit;
  end;
  Inc(FNonNullCount);
  if FKind = veakNone then FKind := veakInt64;
end;

procedure TVittixExactAccumulator.MarkInvalid;
begin
  FStatus := veasInvalid;
end;

procedure TVittixExactAccumulator.MarkUnsupported;
begin
  FStatus := veasUnsupported;
end;

procedure TVittixExactAccumulator.SetCounts(
  ANonNullCount, ANullCount: Int64);
begin
  if (ANonNullCount < 0) or (ANullCount < 0) then
  begin
    FStatus := veasInvalid;
    Exit;
  end;
  FNonNullCount := ANonNullCount;
  FNullCount := ANullCount;
end;

function TVittixExactAccumulator.CheckedAddInt(A, B: Int64;
  out C: Int64): Boolean;
begin
  Result := not (((B > 0) and (A > High(Int64) - B)) or
                 ((B < 0) and (A < Low(Int64) - B)));
  if Result then C := A + B else C := 0;
end;

procedure TVittixExactAccumulator.AddInt(AValue: Int64);
var
  C: Int64;
  B: TBcd;
begin
  if FKind = veakNone then
  begin
    FKind := veakInt64;
    FScale := 0;
  end;
  if FKind <> veakInt64 then
  begin
    // A mixed exact source is normalized to BCD; numeric promotion is
    // intentionally conservative.
    B := StrToBcd(IntToStr(AValue), TFormatSettings.Invariant);
    AddBcd(B);
    Exit;
  end;
  if FNonNullCount = High(Int64) then
  begin
    FStatus := veasOverflow;
    Exit;
  end;
  Inc(FNonNullCount);
  if not FHasMin then
  begin
    FMinInt := AValue;
    FMaxInt := AValue;
    FHasMin := True;
  end
  else
  begin
    if AValue < FMinInt then FMinInt := AValue;
    if AValue > FMaxInt then FMaxInt := AValue;
  end;
  FHasMax := True;
  if FHasSum then
  begin
    if not CheckedAddInt(FSumInt, AValue, C) then
    begin
      // Promote the checked value and the new value before publishing
      // or mutating the current sum.
      try
        BcdAdd(StrToBcd(IntToStr(FSumInt), TFormatSettings.Invariant),
          StrToBcd(IntToStr(AValue), TFormatSettings.Invariant), FSumBcd);
        FMinBcd := StrToBcd(IntToStr(FMinInt), TFormatSettings.Invariant);
        FMaxBcd := StrToBcd(IntToStr(FMaxInt), TFormatSettings.Invariant);
        FKind := veakDecimal;
        FScale := 0;
        FHasSum := True;
      except
        FSumOverflow := True;
        FHasSum := False;
      end;
    end
    else
      FSumInt := C;
  end
  else
  begin
    FSumInt := AValue;
    FHasSum := True;
  end;
end;

procedure TVittixExactAccumulator.AddCurrency(AValue: Currency);
var
  Units: PInt64;
  C: Int64;
begin
  if FKind = veakInt64 then
  begin
    try
      FSumBcd := StrToBcd(IntToStr(FSumInt), TFormatSettings.Invariant);
      FMinBcd := StrToBcd(IntToStr(FMinInt), TFormatSettings.Invariant);
      FMaxBcd := StrToBcd(IntToStr(FMaxInt), TFormatSettings.Invariant);
      FKind := veakDecimal;
      FHasSum := True;
      AddBcd(StrToBcd(CurrToStr(AValue, TFormatSettings.Invariant),
        TFormatSettings.Invariant));
    except
      FStatus := veasInvalid;
    end;
    Exit;
  end;
  if FKind = veakNone then
  begin
    FKind := veakCurrency;
    FScale := 4;
  end;
  if FKind <> veakCurrency then
  begin
    try
      AddBcd(StrToBcd(CurrToStr(AValue, TFormatSettings.Invariant),
        TFormatSettings.Invariant));
    except
      FStatus := veasInvalid;
    end;
    Exit;
  end;
  if FNonNullCount = High(Int64) then
  begin
    FStatus := veasOverflow;
    Exit;
  end;
  Inc(FNonNullCount);
  Units := @AValue;
  if not FHasSum then
  begin
    FSumCurrency := AValue;
    FMinCurrency := AValue;
    FMaxCurrency := AValue;
    FHasSum := True;
    FHasMin := True;
  end
  else
  begin
    if not CheckedAddInt(PInt64(@FSumCurrency)^, Units^, C) then
    begin
      try
        FSumBcd := StrToBcd(CurrToStr(FSumCurrency, TFormatSettings.Invariant),
          TFormatSettings.Invariant);
        BcdAdd(FSumBcd,
          StrToBcd(CurrToStr(AValue, TFormatSettings.Invariant),
            TFormatSettings.Invariant), FSumBcd);
        FMinBcd := StrToBcd(CurrToStr(FMinCurrency, TFormatSettings.Invariant),
          TFormatSettings.Invariant);
        FMaxBcd := StrToBcd(CurrToStr(FMaxCurrency, TFormatSettings.Invariant),
          TFormatSettings.Invariant);
        FKind := veakDecimal;
        FScale := 4;
      except
        FSumOverflow := True;
        FHasSum := False;
      end;
    end
    else
    begin
      PInt64(@FSumCurrency)^ := C;
      if AValue < FMinCurrency then FMinCurrency := AValue;
      if AValue > FMaxCurrency then FMaxCurrency := AValue;
    end;
  end;
end;

function TryValidateExactBcd(const AValue: TBcd;
  out APrecision, AScale: Integer): Boolean;
var
  I, ByteIndex, DigitIndex: Integer;
  FractionByte, Digit: Byte;
begin
  Result := False;
  APrecision := 0;
  AScale := 0;
  if (AValue.SignSpecialPlaces and $40) <> 0 then Exit;
  if (AValue.Precision < 1) or (AValue.Precision > 63) then Exit;
  AScale := AValue.SignSpecialPlaces and $3F;
  if AScale > 28 then Exit;
  for I := 0 to AValue.Precision - 1 do
  begin
    ByteIndex := I div 2;
    FractionByte := AValue.Fraction[ByteIndex];
    if (I mod 2) = 0 then
      Digit := (FractionByte shr 4) and $0F
    else
      Digit := FractionByte and $0F;
    if Digit > 9 then Exit;
  end;
  DigitIndex := AValue.Precision;
  while DigitIndex < 64 do
  begin
    ByteIndex := DigitIndex div 2;
    FractionByte := AValue.Fraction[ByteIndex];
    if (DigitIndex mod 2) = 0 then
      Digit := (FractionByte shr 4) and $0F
    else
      Digit := FractionByte and $0F;
    if Digit <> 0 then Exit;
    Inc(DigitIndex);
  end;
  APrecision := AValue.Precision;
  Result := True;
end;

function IsTrustedStoredNumericField(AField: TField): Boolean;
var K: TClass;
begin
  Result := False;
  if (AField = nil) or (AField.FieldKind <> fkData) then Exit;
  K := AField.ClassType;
  Result := (K = TSmallintField) or (K = TIntegerField) or
    (K = TWordField) or (K = TLongWordField) or (K = TAutoIncField) or
    (K = TShortintField) or (K = TByteField) or (K = TLargeintField) or
    (K = TBCDField) or (K = TFMTBCDField) or
    (K = TFloatField) or (K = TSingleField) or (K = TExtendedField);
  // FireDAC's concrete AutoInc adds generation settings, with no numeric
  // getter overrides. Keep the core package free of a FireDAC dependency.
  // Exact qualified identity excludes custom descendants of that class.
  if not Result then
    Result := (K.ClassParent = TAutoIncField) and
      (K.QualifiedClassName = 'FireDAC.Comp.DataSet.TFDAutoIncField');
  // Floats remain approximate. TCurrencyField's floating accessor cannot
  // establish that the original scaled units survived the source conversion.
end;

function TryGetFieldBcd(AField: TField; out AValue: TBcd): Boolean;
var
  Precision, Scale: Integer;
begin
  AValue := StrToBcd('0', TFormatSettings.Invariant);
  Result := False;
  if not Assigned(AField) or AField.IsNull then Exit;
  try
    if AField is TBCDField then
      AValue := TBCDField(AField).AsBcd
    else if AField is TFMTBCDField then
      AValue := TFMTBCDField(AField).AsBcd
    else
      Exit;
    Result := TryValidateExactBcd(AValue, Precision, Scale);
  except
    Result := False;
  end;
end;

function TryParseExactDecimalText(const Text: string;
  const Settings: TFormatSettings;
  out AValue: TBcd;
  out APrecision, AScale: Integer): Boolean;
var
  S, Integral, Fraction, Digits: string;
  I, DecimalPos, GroupLength, GroupCount: Integer;
  Negative: Boolean;
begin
  Result := False;
  AValue := StrToBcd('0', TFormatSettings.Invariant);
  APrecision := 0;
  AScale := 0;
  S := Trim(Text);
  if S = '' then Exit;
  // Currency may occur once at an edge, never within the digits.
  if Settings.CurrencyString <> '' then
  begin
    if SameText(Copy(S, 1, Length(Settings.CurrencyString)),
      Settings.CurrencyString) then
      S := Trim(Copy(S, Length(Settings.CurrencyString) + 1, MaxInt))
    else if SameText(Copy(S, Length(S) - Length(Settings.CurrencyString) + 1,
      MaxInt), Settings.CurrencyString) then
      S := Trim(Copy(S, 1, Length(S) - Length(Settings.CurrencyString)));
  end;
  Negative := (S <> '') and (S[1] = '-');
  if (S <> '') and CharInSet(S[1], ['+', '-']) then Delete(S, 1, 1);
  if S = '' then Exit;
  DecimalPos := Pos(Settings.DecimalSeparator, S);
  if DecimalPos > 0 then
  begin
    Integral := Copy(S, 1, DecimalPos - 1);
    Fraction := Copy(S, DecimalPos + 1, MaxInt);
    if Fraction = '' then Exit;
  end
  else
  begin
    Integral := S;
    Fraction := '';
  end;
  if (Integral = '') and (Fraction = '') then Exit;
  // Strict groups of three after an initial group of one to three.
  // Reject malformed grouping instead of silently removing separators.
  Digits := '';
  GroupLength := 0;
  GroupCount := 0;
  if (Settings.ThousandSeparator = Settings.DecimalSeparator) and
     (Settings.ThousandSeparator <> #0) then Exit;
  for I := 1 to Length(Integral) do
  begin
    if (Settings.ThousandSeparator <> #0) and
       (Integral[I] = Settings.ThousandSeparator) then
    begin
      if (GroupLength = 0) or
         ((GroupCount = 0) and (GroupLength > 3)) or
         ((GroupCount > 0) and (GroupLength <> 3)) then Exit;
      Inc(GroupCount);
      GroupLength := 0;
    end
    else
    begin
      if not CharInSet(Integral[I], ['0'..'9']) then Exit;
      Digits := Digits + Integral[I];
      Inc(GroupLength);
    end;
  end;
  if (GroupCount > 0) and (GroupLength <> 3) then Exit;
  for I := 1 to Length(Fraction) do
    if not CharInSet(Fraction[I], ['0'..'9']) then Exit;
  if Length(Fraction) > 28 then Exit;
  while (Length(Digits) > 1) and (Digits[1] = '0') do Delete(Digits, 1, 1);
  if Digits = '' then Digits := '0';
  // Bound the text before RTL parsing can round or normalize it.
  if Length(Digits) + Length(Fraction) > 63 then Exit;
  // Pack the validated digits directly into the existing TBcd format.
  // StrToBcd normalizes some long inputs to a precision-64 header, which
  // falls outside the approved domain even when the input has 63 digits.
  S := Digits + Fraction;
  AValue := Default(TBcd);
  AValue.Precision := Length(S);
  AValue.SignSpecialPlaces := Length(Fraction);
  if Negative then AValue.SignSpecialPlaces := AValue.SignSpecialPlaces or $80;
  for I := 1 to Length(S) do
    if Odd(I) then
      AValue.Fraction[(I - 1) div 2] := (Ord(S[I]) - Ord('0')) shl 4
    else
      AValue.Fraction[(I - 1) div 2] := AValue.Fraction[(I - 1) div 2] or
        (Ord(S[I]) - Ord('0'));
  Result := TryValidateExactBcd(AValue, APrecision, AScale);
end;

{ The parser intentionally excludes exponents, parentheses, embedded spaces,
  repeated signs and non-locale decimal separators. No floating conversion is
  used. Leading zeros, plus signs and signed zero are valid decimal inputs. }



procedure TVittixExactAccumulator.AddBcd(const AValue: TBcd);
var
  P, S: Integer;
  Candidate: TBcd;
begin
  if (FKind in [veakApproximate, veakTemporal, veakText]) then
  begin
    FStatus := veasUnsupported;
    Exit;
  end;
  if not TryValidateExactBcd(AValue, P, S) then
  begin
    FStatus := veasInvalid;
    Exit;
  end;
  if FNonNullCount = High(Int64) then
  begin
    FStatus := veasOverflow;
    Exit;
  end;
  Inc(FNonNullCount);
  if FKind = veakNone then
  begin
    FKind := veakDecimal;
    FScale := S;
  end;
  if FKind = veakInt64 then
  begin
    try
      FSumBcd := StrToBcd(IntToStr(FSumInt), TFormatSettings.Invariant);
      FKind := veakDecimal;
      FScale := S;
      FHasSum := True;
    except
      FStatus := veasInvalid;
      Exit;
    end;
  end
  else if FKind = veakCurrency then
  begin
    try
      FSumBcd := StrToBcd(CurrToStr(FSumCurrency, TFormatSettings.Invariant),
        TFormatSettings.Invariant);
      FMinBcd := StrToBcd(CurrToStr(FMinCurrency, TFormatSettings.Invariant),
        TFormatSettings.Invariant);
      FMaxBcd := StrToBcd(CurrToStr(FMaxCurrency, TFormatSettings.Invariant),
        TFormatSettings.Invariant);
      FKind := veakDecimal;
      FScale := S;
      FHasSum := True;
    except
      FStatus := veasInvalid;
      Exit;
    end;
  end;
  try
    if not FHasSum then
    begin
      Candidate := AValue;
      FMinBcd := AValue;
      FMaxBcd := AValue;
    end
    else
    begin
      BcdAdd(FSumBcd, AValue, Candidate);
      if BcdCompare(AValue, FMinBcd) < 0 then FMinBcd := AValue;
      if BcdCompare(AValue, FMaxBcd) > 0 then FMaxBcd := AValue;
    end;
    if not TryValidateExactBcd(Candidate, P, S) then
    begin
      FStatus := veasOverflow;
      Exit;
    end;
    FSumBcd := Candidate;
    FScale := S;
    FHasSum := True;
  except
    FStatus := veasOverflow;
  end;
end;

procedure TVittixExactAccumulator.AddApprox(AValue: Double);
begin
  if (AValue <> AValue) or (Abs(AValue) > MaxDouble) then
  begin
    FStatus := veasInvalid;
    Exit;
  end;
  if (FKind <> veakNone) and (FKind <> veakApproximate) then
  begin
    FStatus := veasUnsupported;
    Exit;
  end;
  if FNonNullCount = High(Int64) then
  begin
    FStatus := veasOverflow;
    Exit;
  end;
  Inc(FNonNullCount);
  if FKind = veakNone then
  begin
    FKind := veakApproximate;
  end;
  if FKind <> veakApproximate then
  begin
    FStatus := veasUnsupported;
    Exit;
  end;
  if not FHasSum then
  begin
    FSumApprox := AValue;
    FMinApprox := AValue;
    FMaxApprox := AValue;
  end
  else
  begin
    FSumApprox := FSumApprox + AValue;
    if AValue < FMinApprox then FMinApprox := AValue;
    if AValue > FMaxApprox then FMaxApprox := AValue;
  end;
  FHasSum := True;
  FHasMin := True;
  FHasMax := True;
  if (FSumApprox <> FSumApprox) or (Abs(FSumApprox) > MaxDouble) then
  begin
    FStatus := veasOverflow;
    FHasSum := False;
  end;
end;

procedure TVittixExactAccumulator.AddTemporal(AValue: TDateTime);
begin
  if FNonNullCount = High(Int64) then
  begin
    FStatus := veasOverflow;
    Exit;
  end;
  Inc(FNonNullCount);
  if FKind = veakNone then FKind := veakTemporal;
  if FKind <> veakTemporal then
  begin
    FStatus := veasUnsupported;
    Exit;
  end;
  if not FHasMin then
  begin
    FMinTemporal := AValue;
    FMaxTemporal := AValue;
    FHasMin := True;
  end
  else
  begin
    if AValue < FMinTemporal then FMinTemporal := AValue;
    if AValue > FMaxTemporal then FMaxTemporal := AValue;
  end;
  FHasSum := True;
end;

procedure TVittixExactAccumulator.AddText(const AValue: string);
begin
  if FNonNullCount = High(Int64) then
  begin
    FStatus := veasOverflow;
    Exit;
  end;
  Inc(FNonNullCount);
  if FKind = veakNone then FKind := veakText;
  if FKind <> veakText then
  begin
    FStatus := veasUnsupported;
    Exit;
  end;
  if not FHasMin then
  begin
    FMinText := AValue;
    FMaxText := AValue;
    FHasMin := True;
  end
  else
  begin
    if AValue < FMinText then FMinText := AValue;
    if AValue > FMaxText then FMaxText := AValue;
  end;
  FHasSum := True;
end;

function TVittixExactAccumulator.Finish(AOperation: Integer;
  AOutputScale: Integer): TVittixExactAggregateResult;
var
  B: TBcd;
  Text, Coefficient: string;
  Dot, TargetScale, S: Integer;
  Negative: Boolean;
begin
  Result.Status := FStatus;
  Result.Kind := FKind;
  Result.Value := Null;
  Result.NonNullCount := FNonNullCount;
  Result.NullCount := FNullCount;
  Result.Precision := 0;
  Result.Scale := 0;

  if FStatus in [veasOverflow, veasUnsupported, veasInvalid] then Exit;
  if FSumOverflow then
  begin
    if AOperation in [2, 3] then
    begin
      Result.Status := veasOverflow;
      Exit;
    end;
  end;
  if FNonNullCount = 0 then
  begin
    Result.Status := veasEmpty;
    Exit;
  end;

  case FKind of
    veakInt64:
      begin
        case AOperation of
          2: Result.Value := FSumInt; // vatSum
          3:
            begin
              if AOutputScale < 0 then TargetScale := 8
              else TargetScale := AOutputScale;
              Text := IntToStr(FSumInt);
              Negative := (Text <> '') and (Text[1] = '-');
              if Negative then Delete(Text, 1, 1);
              if TryBuildExactAverage(Text, 0, FNonNullCount,
                TargetScale, Negative, B) then
                Result.Value := VarFMTBcdCreate(B)
              else
              begin
                Result.Status := veasOverflow;
                Exit;
              end;
              Result.Kind := veakDecimal;
              Result.Precision := B.Precision;
              Result.Scale := BcdScale(B);
              Result.Status := veasValid;
              Exit;
            end;
          4: Result.Value := FMinInt;
          5: Result.Value := FMaxInt;
        else
          Result.Value := FNonNullCount;
        end;
        Result.Kind := veakInt64;
        Result.Status := veasValid;
        Result.Scale := 0;
      end;
    veakCurrency:
      begin
        case AOperation of
          2: Result.Value := FSumCurrency;
          3:
            begin
              if AOutputScale < 0 then TargetScale := 4
              else TargetScale := AOutputScale;
              Text := CurrToStr(FSumCurrency, TFormatSettings.Invariant);
              Negative := (Text <> '') and (Text[1] = '-');
              if Negative then Delete(Text, 1, 1);
              Dot := Pos('.', Text);
              Coefficient := Text;
              S := 0;
              if Dot > 0 then
              begin
                S := Length(Text) - Dot;
                Coefficient := Copy(Text, 1, Dot - 1) +
                  Copy(Text, Dot + 1, S);
              end;
              if TryBuildExactAverage(Coefficient, S, FNonNullCount,
                TargetScale, Negative, B) then
                Result.Value := VarFMTBcdCreate(B)
              else
              begin
                Result.Status := veasOverflow;
                Exit;
              end;
              Result.Kind := veakDecimal;
              TryValidateExactBcd(B, Result.Precision, Result.Scale);
              Result.Status := veasValid;
              Exit;
            end;
          4: Result.Value := FMinCurrency;
          5: Result.Value := FMaxCurrency;
        else
          Result.Value := FNonNullCount;
        end;
        Result.Kind := veakCurrency;
        Result.Status := veasValid;
        Result.Precision := 19;
        Result.Scale := 4;
      end;
    veakDecimal:
      begin
        case AOperation of
          2: B := FSumBcd;
          4: B := FMinBcd;
          5: B := FMaxBcd;
        else
          B := FSumBcd;
        end;
        if AOperation = 3 then
        begin
          Text := BcdToStr(FSumBcd, TFormatSettings.Invariant);
          Negative := (Text <> '') and (Text[1] = '-');
          if Negative then Delete(Text, 1, 1);
          Dot := Pos('.', Text);
          Coefficient := Text;
          S := 0;
          if Dot > 0 then
          begin
            S := Length(Text) - Dot;
            Coefficient := Copy(Text, 1, Dot - 1) +
              Copy(Text, Dot + 1, S);
          end;
          if AOutputScale < 0 then
          begin
            TargetScale := FScale;
            if TargetScale < 8 then TargetScale := 8;
          end
          else
            TargetScale := AOutputScale;
          if TargetScale > 28 then TargetScale := 28;
          if not TryBuildExactAverage(Coefficient, S, FNonNullCount,
            TargetScale, Negative, B) then
          begin
            Result.Status := veasOverflow;
            Result.Value := Null;
            Exit;
          end;
        end;
        Result.Value := VarFMTBcdCreate(B);
        Result.Kind := veakDecimal;
        Result.Status := veasValid;
        TryValidateExactBcd(B, Result.Precision, Result.Scale);
      end;
    veakApproximate:
      begin
        case AOperation of
          2: Result.Value := FSumApprox;
          3: Result.Value := FSumApprox / FNonNullCount;
          4: Result.Value := FMinApprox;
          5: Result.Value := FMaxApprox;
        else
          Result.Value := FNonNullCount;
        end;
        Result.Kind := veakApproximate;
        Result.Status := veasValid;
        Result.Scale := 15;
      end;
    veakTemporal:
      begin
        if AOperation = 4 then Result.Value := FMinTemporal
        else if AOperation = 5 then Result.Value := FMaxTemporal
        else Result.Value := FNonNullCount;
        Result.Kind := veakTemporal;
        Result.Status := veasValid;
      end;
    veakText:
      begin
        if AOperation = 4 then Result.Value := FMinText
        else if AOperation = 5 then Result.Value := FMaxText
        else Result.Value := FNonNullCount;
        Result.Kind := veakText;
        Result.Status := veasValid;
      end;
  end;
end;

end.
