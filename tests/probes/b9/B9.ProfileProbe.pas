unit B9.ProfileProbe;
interface
procedure RunProfileProbes;
implementation
uses System.SysUtils,System.JSON,System.Variants,Data.DB,Data.FmtBcd,
  B9.Evidence,B9.FastMath,Vittix.DBGrid.Exact.Aggregation,
  Vittix.DBGrid.Diagnostics,Vittix.Benchmarks.Runner,Vittix.Benchmarks.Stats;
procedure RunProfileProbes;
const Rows=100000;
  Names:array[0..13] of string=('integer_empty_scan','integer_typed_read','integer_read_inttostr',
    'integer_read_construct_bcd','integer_read_construct_compare','decimal_native_read',
    'decimal_read_validate','decimal_read_validate_scaled','decimal_read_validate_compare','integer_generic_variant_read',
    'decimal_read_validate_direct','decimal_read_plus_zero_construction',
    'decimal_read_validated_reader','decimal_validated_reader_compare');
var DataI,DataD,Data:TDataSet; Values:TArray<string>; I,Stage,Scale,Precision:Integer;
  Native,Units,Sink:Int64; Decimal,Needle,Zero:TBcd; Text:string; V:Variant;
  Stats:TBenchStats; Obj:TJSONObject;
begin
  SetLength(Values,Rows);
  for I:=0 to Rows-1 do Values[I]:=IntToStr(Int64(9007199254740992)+I mod 4);
  DataI:=MakeData(False,ftLargeint,Values); DataD:=nil;
  try
    for I:=0 to Rows-1 do Values[I]:='1.00000001';
    DataD:=MakeData(False,ftFMTBcd,Values); Needle:=B('1.00000000');
    DataI.DisableControls; DataD.DisableControls;
    TVittixDBGridDiagnostics.Enabled:=False;
    for Stage:=0 to High(Names) do begin
      Data:=DataI; if Stage in [5,6,7,8,10,11,12,13] then Data:=DataD;
      Sink:=0;
      Stats:=TBenchRunner.Measure(2,5,procedure
        var F:TField;
        begin
          F:=Data.FieldByName('V'); Data.First;
          while not Data.Eof do begin
            case Stage of
              0: Inc(Sink);
              1: begin Native:=F.AsLargeInt; Sink:=Sink xor Native; end;
              2: begin Text:=IntToStr(F.AsLargeInt); Inc(Sink,Length(Text)); end;
              3: begin Decimal:=StrToBcd(IntToStr(F.AsLargeInt),TFormatSettings.Invariant); Inc(Sink,Decimal.Precision); end;
              4: begin Decimal:=StrToBcd(IntToStr(F.AsLargeInt),TFormatSettings.Invariant); Inc(Sink,BcdCompare(Decimal,Needle)); end;
              5: begin Decimal:=F.AsBCD; Inc(Sink,Decimal.Precision); end;
              6: begin if TryGetFieldBcd(F,Decimal) then Inc(Sink,Decimal.Precision); end;
              7: begin if TryGetFieldBcd(F,Decimal) and DecodeUnits(Decimal,Units,Scale) then Sink:=Sink xor Units; end;
              8: begin if TryGetFieldBcd(F,Decimal) then Inc(Sink,BcdCompare(Decimal,Needle)); end;
              9: begin V:=F.Value; Native:=V; Sink:=Sink xor Native; end;
              10: begin Decimal:=F.AsBCD; if TryValidateExactBcd(Decimal,Precision,Scale) then Inc(Sink,Decimal.Precision); end;
              11: begin Decimal:=F.AsBCD; Zero:=StrToBcd('0',TFormatSettings.Invariant); Inc(Sink,Decimal.Precision+Zero.Precision); end;
              12: begin if ReadValidatedBcd(F,Decimal) then Inc(Sink,Decimal.Precision); end;
              13: begin if ReadValidatedBcd(F,Decimal) then Inc(Sink,BcdCompare(Decimal,Needle)); end;
            end;
            Data.Next;
          end;
        end);
      Obj:=TJSONObject.Create; Obj.AddPair('category','profile'); Obj.AddPair('stage',Names[Stage]);
      Obj.AddPair('rows',TJSONNumber.Create(Rows)); Obj.AddPair('dataset',Data.ClassName);
      Obj.AddPair('minUs',TJSONNumber.Create(Stats.MinMicros)); Obj.AddPair('medianUs',TJSONNumber.Create(Stats.MedianMicros));
      Obj.AddPair('maxUs',TJSONNumber.Create(Stats.MaxMicros)); Obj.AddPair('sink',IntToStr(Sink));
      Obj.AddPair('scope','unfiltered scan microbenchmark; not additive attribution of whole ApplyFilter');
      Events.AddElement(Obj);
    end;
  finally DataD.Free; DataI.Free; end;
end;
end.
