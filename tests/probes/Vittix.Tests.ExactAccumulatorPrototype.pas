unit Vittix.Tests.ExactAccumulatorPrototype;

// TEST/PROBE ONLY. Not in a runtime/design package or the production controller.
interface
uses System.SysUtils, System.Variants, Data.FmtBcd;
type
  TCheckedScaledSum = record
    Units: Int64;
    Scale: Byte;
    Count: Int64;
    procedure Add(AUnits: Int64; AScale: Byte);
  end;

  TExactBcdSum = record
    Sum: TBcd;
    Count, NullCount: Int64;
    procedure Add(const Value: TBcd; IsNull: Boolean = False);
    procedure Remove(const Value: TBcd; IsNull: Boolean = False);
    function SumValue: Variant;
  end;

function ParseExactBcd(const Text: string): TBcd;
function CheckedAdd(A, B: Int64): Int64;
function CheckedTimesTen(A: Int64): Int64;
function CheckedSubtract(A, B: Int64): Int64;

implementation
function ParseExactBcd(const Text: string): TBcd;
var
  T, Canonical, Actual: string;
  I, Digits, Scale, DotPos: Integer;
  Negative: Boolean;
begin
  T := Trim(Text); Negative := False;
  if T = '' then raise EConvertError.Create('empty exact decimal');
  if CharInSet(T[1], ['+', '-']) then begin Negative := T[1] = '-'; Delete(T,1,1); end;
  Digits := 0; Scale := 0; DotPos := 0;
  for I := 1 to Length(T) do
    if T[I] = '.' then begin
      if DotPos <> 0 then raise EConvertError.Create('multiple decimal points');
      DotPos := I;
    end else begin
      if not CharInSet(T[I], ['0'..'9']) then raise EConvertError.Create('non-invariant decimal');
      Inc(Digits); if DotPos <> 0 then Inc(Scale);
    end;
  if (Digits = 0) or (Digits > 64) or (Scale > 63) then
    raise EBcdOverflowException.Create('exact decimal parse capacity');
  if DotPos = 1 then T := '0' + T;
  while (Length(T)>1) and (T[1]='0') and (T[2]<>'.') do Delete(T,1,1);
  if Pos('.',T)>0 then begin
    while (T<>'') and (T[Length(T)]='0') do Delete(T,Length(T),1);
    if (T<>'') and (T[Length(T)]='.') then Delete(T,Length(T),1);
  end;
  if Negative and (T<>'0') then T := '-'+T;
  Canonical := T;
  Result := StrToBcd(Canonical,TFormatSettings.Invariant);
  Actual := BcdToStr(Result,TFormatSettings.Invariant);
  if Actual <> Canonical then raise EBcdOverflowException.Create('decimal parse lost precision');
end;

procedure CheckDecimalDomain(const Value: TBcd);
begin
  if (Value.SignSpecialPlaces and $40) <> 0 then
    raise EInvalidOp.Create('non-finite decimal');
  if (Value.Precision > 63) or (BcdScale(Value) > 28) then
    raise EBcdOverflowException.Create('prototype domain: precision <=63, scale <=28');
end;

procedure CheckAlignment(const A, B: TBcd);
var Places, Integral: Integer;
begin
  CheckDecimalDomain(A); CheckDecimalDomain(B);
  Places := BcdScale(A); if BcdScale(B)>Places then Places:=BcdScale(B);
  Integral := Integer(A.Precision)-Integer(BcdScale(A));
  if Integer(B.Precision)-Integer(BcdScale(B))>Integral then Integral:=Integer(B.Precision)-Integer(BcdScale(B));
  if Integral+Places>63 then raise EBcdOverflowException.Create('decimal scale alignment capacity');
end;

function CheckedAdd(A, B: Int64): Int64;
begin
  if ((B > 0) and (A > High(Int64) - B)) or
     ((B < 0) and (A < Low(Int64) - B)) then
    raise EIntOverflow.Create('scaled Int64 addition overflow');
  Result := A + B;
end;

function CheckedSubtract(A, B: Int64): Int64;
begin
  if ((B > 0) and (A < Low(Int64) + B)) or
     ((B < 0) and (A > High(Int64) + B)) then
    raise EIntOverflow.Create('scaled Int64 subtraction overflow');
  Result := A - B;
end;

function CheckedTimesTen(A: Int64): Int64;
begin
  if (A > High(Int64) div 10) or (A < Low(Int64) div 10) then
    raise EIntOverflow.Create('scaled Int64 alignment overflow');
  Result := A * 10;
end;

procedure TCheckedScaledSum.Add(AUnits: Int64; AScale: Byte);
var
  NewUnits, NewCount: Int64;
  NewScale: Byte;
begin
  if AScale > 18 then raise EArgumentOutOfRangeException.Create('prototype scale >18');
  NewUnits := Units;
  NewScale := Scale;
  while NewScale < AScale do
  begin
    NewUnits := CheckedTimesTen(NewUnits);
    Inc(NewScale);
  end;
  while AScale < NewScale do
  begin
    AUnits := CheckedTimesTen(AUnits);
    Inc(AScale);
  end;
  NewUnits := CheckedAdd(NewUnits, AUnits);
  NewCount := CheckedAdd(Count, 1);
  Units := NewUnits;
  Scale := NewScale;
  Count := NewCount;
end;

procedure TExactBcdSum.Add(const Value: TBcd; IsNull: Boolean);
var
  Candidate: TBcd;
  NewCount: Int64;
begin
  if IsNull then
  begin
    NullCount := CheckedAdd(NullCount, 1);
    Exit;
  end;
  if not BcdOverflowChecks then
    raise EBcdException.Create('prototype requires RTL BcdOverflowChecks');
  NewCount := CheckedAdd(Count, 1);
  CheckDecimalDomain(Value);
  if Count = 0 then Candidate := Value
  else begin CheckAlignment(Sum,Value); BcdAdd(Sum, Value, Candidate); end;
  CheckDecimalDomain(Candidate);
  Sum := Candidate;
  Count := NewCount;
end;

procedure TExactBcdSum.Remove(const Value: TBcd; IsNull: Boolean);
var
  Candidate: TBcd;
begin
  if IsNull then
  begin
    if NullCount = 0 then raise EInvalidOp.Create('no null to remove');
    Dec(NullCount);
    Exit;
  end;
  if Count = 0 then raise EInvalidOp.Create('no value to remove');
  if not BcdOverflowChecks then raise EBcdException.Create('overflow checks disabled');
  CheckAlignment(Sum,Value);
  BcdSubtract(Sum, Value, Candidate);
  CheckDecimalDomain(Candidate);
  Sum := Candidate;
  Dec(Count);
end;

function TExactBcdSum.SumValue: Variant;
begin
  if Count = 0 then Result := Null else Result := VarFMTBcdCreate(Sum);
end;
end.
