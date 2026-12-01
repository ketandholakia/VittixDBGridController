unit B9.Evidence;
interface
uses System.SysUtils, System.Classes, System.JSON, System.Variants,
  Data.DB, Data.FmtBcd, Datasnap.DBClient, FireDAC.Comp.Client;
var Events: TJSONArray; Failures: Integer; OutputDirectory: string;
procedure Observe(const Category, Name, Expected, Actual, Verdict: string);
procedure Check(const Category, Name, Expected, Actual: string);
function B(const Text: string): TBcd;
function ValueText(const V: Variant): string;
function MakeData(Memory: Boolean; Kind: TFieldType;
  const Values: array of string; Scale: Integer = 8): TDataSet;
function RecordIDs(Data: TDataSet): string;
implementation
uses Vittix.DBGrid.Exact.Aggregation;
procedure Observe(const Category, Name, Expected, Actual, Verdict: string);
var O: TJSONObject;
begin
  O := TJSONObject.Create;
  O.AddPair('category', Category); O.AddPair('name', Name);
  O.AddPair('expected', Expected); O.AddPair('actual', Actual); O.AddPair('verdict', Verdict);
  Events.AddElement(O);
end;
procedure Check(const Category, Name, Expected, Actual: string);
begin
  if Expected = Actual then Observe(Category, Name, Expected, Actual, 'PASS')
  else begin Observe(Category, Name, Expected, Actual, 'FAIL'); Inc(Failures); end;
end;
function B(const Text: string): TBcd;
var P,S: Integer;
begin
  if not TryParseExactDecimalText(Text, TFormatSettings.Invariant, Result,P,S) then
    raise EConvertError.Create('Invalid independent decimal fixture: '+Text);
end;
function ValueText(const V: Variant): string;
begin
  if VarIsNull(V) then Exit('NULL');
  if VarIsFMTBcd(V) then Exit(BcdToStr(VarToBcd(V),TFormatSettings.Invariant));
  case VarType(V) and varTypeMask of
    varSmallint,varInteger,varInt64,varShortInt,varByte,varWord,varLongWord:
      Result := IntToStr(Int64(V));
    varCurrency: Result := CurrToStr(Currency(V),TFormatSettings.Invariant);
    varSingle,varDouble: Result := FloatToStr(Double(V),TFormatSettings.Invariant);
  else Result := VarToStr(V);
  end;
end;
function MakeData(Memory: Boolean; Kind: TFieldType;
  const Values: array of string; Scale: Integer): TDataSet;
var Def: TFieldDef; I: Integer;
begin
  if Memory then Result := TFDMemTable.Create(nil) else Result := TClientDataSet.Create(nil);
  try
    Result.FieldDefs.Add('ID',ftInteger);
    Def := Result.FieldDefs.AddFieldDef; Def.Name := 'V'; Def.DataType := Kind;
    if Kind in [ftBCD,ftFMTBcd] then begin Def.Precision:=32; Def.Size:=Scale; end;
    if Memory then TFDMemTable(Result).CreateDataSet else TClientDataSet(Result).CreateDataSet;
    for I:=0 to High(Values) do begin
      Result.Append; Result.FieldByName('ID').AsInteger:=I+1;
      if Values[I]<>'NULL' then
        if Kind in [ftBCD,ftFMTBcd] then Result.FieldByName('V').AsBCD:=B(Values[I])
        else if Kind=ftCurrency then Result.FieldByName('V').AsCurrency:=StrToCurr(Values[I],TFormatSettings.Invariant)
        else Result.FieldByName('V').AsLargeInt:=StrToInt64(Values[I]);
      Result.Post;
    end;
  except Result.Free; raise; end;
end;
function RecordIDs(Data: TDataSet): string;
var S: TStringBuilder;
begin
  S:=TStringBuilder.Create; Data.DisableControls;
  try
    Data.First;
    while not Data.Eof do begin S.Append(Data.FieldByName('ID').AsInteger).Append(','); Data.Next; end;
    Result:=S.ToString;
  finally Data.EnableControls; S.Free; end;
end;
end.
