unit B9.FastMath;
// Investigation only. No production package references this unit.
interface
uses Data.DB,Data.FmtBcd;
type
  TB9Operand = record
    Integral: Int64;
    Outside: Integer;
    Fractional, Negative: Boolean;
    Units: Int64;
    Scale: Integer;
    HasUnits: Boolean;
  end;
function DecodeUnits(const Value: TBcd; out Units: Int64; out Scale: Integer): Boolean;
function CompileOperand(const Value: TBcd): TB9Operand;
function CompareInt(Value: Int64; const Operand: TB9Operand): Integer;
function CompareScaled(Units: Int64; Scale: Integer; const Operand: TB9Operand;
  out Comparison: Integer): Boolean;
function ReadValidatedBcd(Field:TField; out Value:TBcd):Boolean;
implementation
uses System.SysUtils,Vittix.DBGrid.Exact.Aggregation;
var ExactZero:TBcd;
function ReadValidatedBcd(Field:TField; out Value:TBcd):Boolean;
var Precision,Scale:Integer;
begin
  // Same zero output, native access and strict validation as the production
  // helper. Only its repeated zero-text parsing is replaced by an immutable
  // constant initialized once. No dataset row value is cached.
  Value:=ExactZero; Result:=False;
  if (Field=nil) or Field.IsNull then Exit;
  try
    if Field is TBCDField then Value:=TBCDField(Field).AsBCD
    else if Field is TFMTBCDField then Value:=TFMTBCDField(Field).AsBCD
    else Exit;
    Result:=TryValidateExactBcd(Value,Precision,Scale);
  except Result:=False; end;
end;
function DecodeUnits(const Value: TBcd; out Units: Int64; out Scale: Integer): Boolean;
var I, Digit: Integer; Limit, Acc: Int64; Negative: Boolean;
begin
  // Caller MUST validate the original TBcd before decoding. This helper is
  // not a substitute for TryValidateExactBcd/TryGetFieldBcd.
  Negative := (Value.SignSpecialPlaces and $80)<>0;
  Scale := Value.SignSpecialPlaces and $3F;
  if Negative then Limit:=Low(Int64) else Limit:=-High(Int64);
  Acc:=0; Units:=0;
  for I:=0 to Value.Precision-1 do begin
    if Odd(I) then Digit:=Value.Fraction[I div 2] and $F
    else Digit:=Value.Fraction[I div 2] shr 4;
    if Acc < Limit div 10 then Exit(False);
    Acc:=Acc*10;
    if Acc < Limit+Digit then Exit(False);
    Acc:=Acc-Digit;
  end;
  if Negative then Units:=Acc else Units:=-Acc;
  Result:=True;
end;
function CompileOperand(const Value: TBcd): TB9Operand;
var Text,Whole,Fraction:string; Dot,I:Integer;
begin
  Result:=Default(TB9Operand);
  Result.Negative:=(Value.SignSpecialPlaces and $80)<>0;
  Text:=BcdToStr(Value,TFormatSettings.Invariant);
  Dot:=Pos('.',Text);
  Whole:=Text; Fraction:='';
  if Dot>0 then begin Whole:=Copy(Text,1,Dot-1); Fraction:=Copy(Text,Dot+1,MaxInt); end;
  for I:=1 to Length(Fraction) do
    if Fraction[I]<>'0' then Result.Fractional:=True;
  if not TryStrToInt64(Whole,Result.Integral) then
    if Result.Negative then Result.Outside:=-1 else Result.Outside:=1;
  Result.HasUnits:=DecodeUnits(Value,Result.Units,Result.Scale);
end;
function CompareInt(Value:Int64; const Operand:TB9Operand):Integer;
begin
  if Operand.Outside<>0 then Exit(-Operand.Outside);
  if Value<Operand.Integral then Exit(-1);
  if Value>Operand.Integral then Exit(1);
  Result:=0;
  if Operand.Fractional then
    if Operand.Negative then Result:=1 else Result:=-1;
end;
function Align(var Units:Int64; SourceScale,TargetScale:Integer):Boolean;
begin
  while SourceScale<TargetScale do begin
    if (Units>High(Int64) div 10) or (Units<Low(Int64) div 10) then Exit(False);
    Units:=Units*10; Inc(SourceScale);
  end;
  Result:=True;
end;
function CompareScaled(Units:Int64; Scale:Integer; const Operand:TB9Operand;
  out Comparison:Integer):Boolean;
var Other:Int64; Target:Integer;
begin
  Result:=False; Comparison:=0;
  if not Operand.HasUnits then Exit;
  Target:=Scale; if Operand.Scale>Target then Target:=Operand.Scale;
  Other:=Operand.Units;
  if not Align(Units,Scale,Target) or not Align(Other,Operand.Scale,Target) then Exit;
  if Units<Other then Comparison:=-1 else if Units>Other then Comparison:=1;
  Result:=True;
end;
initialization
  ExactZero:=StrToBcd('0',TFormatSettings.Invariant);
end.
