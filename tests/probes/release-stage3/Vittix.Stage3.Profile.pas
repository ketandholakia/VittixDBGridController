unit Vittix.Stage3.Profile;

interface
procedure RunProfile(const OutputFile: string);
procedure RunScientificProbe(const OutputFile: string);

implementation

uses System.SysUtils, System.Classes, System.Diagnostics, System.Variants,
  System.JSON, Data.DB, Data.FmtBcd, Vittix.DBGrid.Exact.Aggregation,
  Vittix.Stage3.Common, Vcl.Forms, Vittix.DBGrid, Vittix.DBGrid.Export.Engine;

procedure RunScientificProbe(const OutputFile: string);
var Writer: TStreamWriter; Data: TDataSet; Form: TForm; Grid: TVittixDBGrid;
  Exporter: TVittixDBGridExporter; FD: Boolean; Value: Integer;
  Row: TJSONObject; Actual,ErrorClass: string;
begin
  Writer := TStreamWriter.Create(OutputFile,False,TEncoding.UTF8);
  try
    for FD in [False,True] do for Value in [0,1] do begin
      Data := BuildNative(FD,1); Form := nil; Exporter := nil;
      try
        Data.Edit; Data.Fields[3].AsCurrency := Value; Data.Post;
        Grid := MakeGrid(Data,Form); Exporter := TVittixDBGridExporter.Create(Grid);
        Exporter.Options.CurrencyFormat := '0.00E+00'; Actual := ''; ErrorClass := '';
        try Actual := Exporter.ExportToString(vefHTML) except on E:Exception do ErrorClass := E.ClassName end;
        Row := TJSONObject.Create; Row.AddPair('actualDatasetClass',Data.ClassName);
        Row.AddPair('sourceValue',TJSONNumber.Create(Value)); Row.AddPair('mask','0.00E+00');
        Row.AddPair('actual',Actual); Row.AddPair('errorClass',ErrorClass); WriteJSONLine(Writer,Row);
      finally Exporter.Free; Form.Free; Data.Free end;
    end;
  finally Writer.Free end;
end;

function CurrencyBcdCandidate(Value: Currency): TBcd;
var Units: Int64; Magnitude: UInt64; Scale,I,Digit: Integer; Digits: string;
begin
  Result := Default(TBcd); Move(Value,Units,SizeOf(Units)); Scale := 4;
  if Units<0 then Magnitude := UInt64(-(Units+1))+1 else Magnitude := UInt64(Units);
  while (Scale>0) and (Magnitude mod 10=0) do begin Magnitude := Magnitude div 10; Dec(Scale) end;
  if Magnitude=0 then Exit(StrToBcd('0',TFormatSettings.Invariant));
  Digits := UIntToStr(Magnitude);
  while Length(Digits)<=Scale do Digits := '0'+Digits;
  if Odd(Length(Digits)) then begin Digits := Digits+'0'; Inc(Scale) end;
  Result.Precision := Length(Digits);
  Result.SignSpecialPlaces := Scale; if Units<0 then Result.SignSpecialPlaces := Result.SignSpecialPlaces or $80;
  for I := 0 to Length(Digits)-1 do begin
    Digit := Ord(Digits[I+1])-Ord('0');
    if I mod 2=0 then Result.Fraction[I div 2] := Digit shl 4
    else Result.Fraction[I div 2] := Result.Fraction[I div 2] or Digit;
  end;
end;

procedure RunProfile(const OutputFile: string);
const Masks: array[0..4] of string = ('#,##0.00','0.0000','0.00;[neg]0.00;zero','0.00000000','0.##');
  Values: array[0..11] of string = ('0','0.0050','0.0150','1.0050','-1.0050','2.6750',
    '-2.6750','1234567890.1234','922337203685477.5807','-922337203685477.5808','0.0001','-0.0001');
var Writer: TStreamWriter; Data: TDataSet; FD: Boolean; Phase,I,J,K: Integer;
  Watch: TStopwatch; S,Expected,Actual,CandidateText: string; C: Currency; B: TBcd; V: Variant;
  Row: TJSONObject; Bytes,Units: Int64; Candidate: TBcd; State: UInt64;
begin
  Writer := TStreamWriter.Create(OutputFile,False,TEncoding.UTF8);
  try
    // First compare candidates against the existing approved formatter, including ties.
    for I := Low(Values) to High(Values) do begin
      C := StrToCurr(Values[I],TFormatSettings.Invariant);
      for J := Low(Masks) to High(Masks) do begin
        Expected := FormatVittixNumericValue(Masks[J],C); Actual := FormatCurr(Masks[J],C);
        Candidate := CurrencyBcdCandidate(C);
        CandidateText := FormatBcd(Masks[J],Candidate);
        Row := TJSONObject.Create; Row.AddPair('kind','candidate-equality');
        Row.AddPair('platform',PlatformName); Row.AddPair('literal',Values[I]); Row.AddPair('mask',Masks[J]);
        Row.AddPair('approved',Expected); Row.AddPair('formatCurrCandidate',Actual);
        Row.AddPair('equal',TJSONBool.Create(Expected=Actual)); WriteJSONLine(Writer,Row);
        Row := TJSONObject.Create; Row.AddPair('kind','native-bcd-candidate-equality');
        Row.AddPair('platform',PlatformName); Row.AddPair('literal',Values[I]); Row.AddPair('mask',Masks[J]);
        Row.AddPair('approved',Expected); Row.AddPair('candidate',CandidateText);
        B := StrToBcd(CurrToStr(C,TFormatSettings.Invariant),TFormatSettings.Invariant);
        Row.AddPair('identicalBcd',TJSONBool.Create(CompareMem(@B,@Candidate,SizeOf(B))));
        Row.AddPair('approvedPrecision',TJSONNumber.Create(B.Precision)); Row.AddPair('candidatePrecision',TJSONNumber.Create(Candidate.Precision));
        Row.AddPair('equal',TJSONBool.Create(Expected=CandidateText)); WriteJSONLine(Writer,Row);
      end;
    end;
    State := $5EED2045;
    for I := 1 to 10000 do begin
      State := (State*1664525+1013904223) mod 4294967296;
      Units := Int64(State)*2147483647;
      State := (State*1664525+1013904223) mod 4294967296;
      Inc(Units,Int64(State)); if Odd(State) then Units := -Units;
      if I mod 10=0 then Units := Units div 10000*10000;
      Move(Units,C,SizeOf(C));
      Candidate := CurrencyBcdCandidate(C);
      B := StrToBcd(CurrToStr(C,TFormatSettings.Invariant),TFormatSettings.Invariant);
      Require(CompareMem(@Candidate,@B,SizeOf(B)),'Native currency BCD payload differs at trial '+IntToStr(I));
    end;
    Row := TJSONObject.Create; Row.AddPair('kind','native-bcd-fixed-seed-proof');
    Row.AddPair('platform',PlatformName); Row.AddPair('trials',TJSONNumber.Create(10000));
    Row.AddPair('seed','5EED2045'); Row.AddPair('byteIdenticalToApprovedConversion',TJSONBool.Create(True));
    WriteJSONLine(Writer,Row);
    for FD in [False,True] do begin
      Data := BuildNative(FD,100);
      try
        C := Data.FieldByName('Rate').AsCurrency; B := TFMTBCDField(Data.FieldByName('Qty')).AsBCD;
        V := VarFMTBcdCreate(B);
        for Phase := 0 to 10 do for K := 0 to 3 do begin
          Bytes := 0; Watch := TStopwatch.StartNew;
          for I := 1 to 100000 do begin
            case Phase of
              0: begin C := Data.FieldByName('Rate').AsCurrency; S := '' end;
              1: S := CurrToStr(C,TFormatSettings.Invariant);
              2: begin B := StrToBcd(CurrToStr(C,TFormatSettings.Invariant),TFormatSettings.Invariant); S := '' end;
              3: S := FormatVittixNumericValue('#,##0.00',C);
              4: S := FormatCurr('#,##0.00',C);
              5: begin B := TFMTBCDField(Data.FieldByName('Qty')).AsBCD; S := '' end;
              6: S := FormatVittixNumericValue('0.00',V);
              7: S := FormatBcd('0.00',VarToBcd(V));
              8: S := FormatBcd('0.00',B);
              9: begin Candidate := CurrencyBcdCandidate(C); S := '' end;
              10: S := FormatBcd('#,##0.00',CurrencyBcdCandidate(C));
            end;
            Inc(Bytes,Length(S));
          end;
          Row := TJSONObject.Create; Row.AddPair('kind','timing'); Row.AddPair('phase',TJSONNumber.Create(Phase));
          Row.AddPair('platform',PlatformName); Row.AddPair('actualDatasetClass',Data.ClassName);
          Row.AddPair('iteration',TJSONNumber.Create(K)); Row.AddPair('warmup',TJSONBool.Create(K=0));
          Row.AddPair('calls',TJSONNumber.Create(100000)); Row.AddPair('microseconds',TJSONNumber.Create(Watch.ElapsedTicks*1000000 div TStopwatch.Frequency));
          Row.AddPair('characters',TJSONNumber.Create(Bytes)); WriteJSONLine(Writer,Row);
        end;
      finally Data.Free end;
    end;
  finally Writer.Free end;
end;

end.
