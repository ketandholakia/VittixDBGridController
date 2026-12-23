program ExactAggregationProbe;
{$APPTYPE CONSOLE}
uses
  System.SysUtils, System.Classes, System.IOUtils, System.JSON, System.Variants,
  System.TypInfo, System.Math, System.Diagnostics,
  Data.DB, Data.FmtBcd, Datasnap.DBClient,
  Vittix.DBGrid.Aggregation.Engine, Vittix.DBGrid.Filter.Engine,
  FireDAC.Stan.Intf, FireDAC.Stan.Def, FireDAC.Stan.Async, FireDAC.Stan.Param,
  FireDAC.Phys.FB, FireDAC.DApt, FireDAC.Comp.Client,
  Vittix.DBGrid.ColumnInfo,
  Vittix.Tests.ExactAccumulatorPrototype in 'Vittix.Tests.ExactAccumulatorPrototype.pas';
var
  Events: TJSONArray;
  Failures: Integer;
  FS: TFormatSettings;

procedure Emit(const Kind, Name, Value: string; OK: Boolean = True);
var O: TJSONObject;
begin
  O := TJSONObject.Create;
  O.AddPair('kind', Kind); O.AddPair('name', Name); O.AddPair('value', Value);
  if Kind='known-defect' then O.AddPair('status','characterized existing defect')
  else O.AddPair('ok', TJSONBool.Create(OK)); Events.AddElement(O);
  if not OK then Inc(Failures);
end;

function B(const S: string): TBcd;
begin Result := ParseExactBcd(S); end;
function S(const V: TBcd): string;
begin Result := BcdToStr(V, FS); end;

procedure CheckAdd(const A, C, Expected: string);
var R, Back: TBcd;
begin
  BcdAdd(B(A), B(C), R);
  Emit('check', A + ' + ' + C, S(R), BcdCompare(R, B(Expected)) = 0);
  BcdSubtract(R, B(C), Back);
  Emit('check', 'reversible ' + A, S(Back), BcdCompare(Back, B(A)) = 0);
end;

procedure Arithmetic;
var R, ParsedMax: TBcd; V:Variant; A: TExactBcdSum; Scaled: TCheckedScaledSum; Agg: TVittixAggregation;
  SavedMode: TRoundingMode;
begin
  Emit('environment', 'BcdOverflowChecks', BoolToStr(BcdOverflowChecks, True));
  Emit('environment', 'SizeOf(TBcd)', IntToStr(SizeOf(TBcd)));
  Emit('environment', 'SizeOf(TExactBcdSum)', IntToStr(SizeOf(TExactBcdSum)));
  Emit('environment', 'SizeOf(TCheckedScaledSum)', IntToStr(SizeOf(TCheckedScaledSum)));
  Emit('environment', 'roundMode', IntToStr(Ord(GetRoundMode)));
  R:=B(StringOfChar('9',63)); Emit('observation','63 integer digits TBcd header','precision='+IntToStr(R.Precision)+';scale='+IntToStr(BcdScale(R)));
  CheckAdd('0.1','0.2','0.3');
  CheckAdd('0.00001','0.00002','0.00003');
  CheckAdd('1.2345','-0.2345','1');
  CheckAdd('1.123456','0.000001','1.123457');
  CheckAdd('1.12345678','0.00000001','1.12345679');
  CheckAdd('9007199254740993','1','9007199254740994');
  CheckAdd('9223372036854775807','1','9223372036854775808');
  CheckAdd('-9007199254740993','-1','-9007199254740994');
  CheckAdd('922337203685477.5807','0.0001','922337203685477.5808');
  CheckAdd('1.2','0.00000001','1.20000001');
  Emit('check','exact comparison beyond 2^53','distinct', BcdCompare(B('9007199254740993'), B('9007199254740992')) > 0);
  try
    ParsedMax:=B(StringOfChar('9',64));
    Emit('observation','64 nines parsed header','precision='+IntToStr(ParsedMax.Precision)+';scale='+IntToStr(BcdScale(ParsedMax)));
    BcdAdd(ParsedMax, B('1'), R);
    Emit('check','64 digit overflow','no exception',False);
  except on E: EBcdException do Emit('check','64 digit overflow',E.ClassName+': '+E.Message); end;
  try
    R := StrToBcd('0.'+StringOfChar('0',63)+'1',FS);
    Emit('observation','scale 64 parse',S(R));
  except on E: Exception do Emit('observation','scale 64 parse',E.ClassName+': '+E.Message); end;
  try R:=ParseExactBcd('0.'+StringOfChar('0',63)+'1'); Emit('check','strict scale 64 rejection','not rejected',False);
  except on E:EBcdException do Emit('check','strict scale 64 rejection',E.Message); end;
  BcdDivide(B('1'), B('3'), R);
  Emit('observation','1 / 3',S(R)+'; precision='+IntToStr(R.Precision)+'; scale='+IntToStr(BcdScale(R)));
  SavedMode := GetRoundMode;
  try
    SetRoundMode(rmNearest);
    Emit('check','half-even +1.23445',S(BCDRoundTo(B('1.23445'),-4)), BcdCompare(BCDRoundTo(B('1.23445'),-4),B('1.2344'))=0);
    Emit('check','half-even -1.23455',S(BCDRoundTo(B('-1.23455'),-4)), BcdCompare(BCDRoundTo(B('-1.23455'),-4),B('-1.2346'))=0);
  finally SetRoundMode(SavedMode); end;
  V:=VarFMTBcdCreate(B('9007199254740993'));
  Emit('check','native BCD Variant round trip',S(VarToBcd(V)),BcdCompare(VarToBcd(V),B('9007199254740993'))=0);
  V:=Int64(9007199254740993); R:=VarToBcd(V);
  Emit('observation','generic Int64 Variant to BCD',S(R));
  V:=VarAsType(V,VarFMTBcd);
  Emit('observation','explicit FMTBCD Variant cast from Int64',S(VarToBcd(V)));
  R:=CurrencyToBcd(StrToCurr('922337203685477.5807',FS));
  Emit('check','typed Currency to BCD',S(R),BcdCompare(R,B('922337203685477.5807'))=0);
  A := Default(TExactBcdSum);
  A.Add(B('0.1')); A.Add(B('0.2')); A.Remove(B('0.1')); A.Add(NullBcd,True);
  Emit('check','prototype add/remove/null',S(A.Sum), (BcdCompare(A.Sum,B('0.2'))=0) and (A.Count=1) and (A.NullCount=1));
  A.Remove(B('0.2'));
  A.Remove(NullBcd,True);
  Emit('check','null transition reversible',IntToStr(A.NullCount),A.NullCount=0);
  Emit('check','prototype empty SUM','Null', VarIsNull(A.SumValue));
  A:=Default(TExactBcdSum); A.Add(B(StringOfChar('9',62)));
  try A.Add(B('0.00000001')); Emit('check','alignment capacity guard','not rejected',False);
  except on E:EBcdException do Emit('check','alignment capacity guard',E.Message,(A.Count=1) and (BcdCompare(A.Sum,B(StringOfChar('9',62)))=0)); end;
  Scaled := Default(TCheckedScaledSum); Scaled.Add(12,1); Scaled.Add(1,8);
  Emit('check','scaled alignment',IntToStr(Scaled.Units), (Scaled.Units=120000001) and (Scaled.Scale=8));
  Emit('check','scaled subtraction',IntToStr(CheckedSubtract(120000001,1)),CheckedSubtract(120000001,1)=120000000);
  try CheckedSubtract(Low(Int64),1); Emit('check','subtraction overflow','not rejected',False);
  except on E:EIntOverflow do Emit('check','subtraction overflow',E.Message); end;
  try Scaled.Units:=High(Int64); Scaled.Scale:=0; Scaled.Add(1,0); Emit('check','Int64 overflow','not detected',False);
  except on E: EIntOverflow do Emit('check','Int64 overflow',E.Message); end;
  Agg.Clear;
  Emit('check','production empty COUNT','Null',VarIsNull(Agg.GetValue(vatCount)));
  Agg.HasCurrency:=True; Agg.Count:=3; Agg.SumCurrency:=StrToCurr('0.0004',FS);
  Emit('observation','production Currency AVG',VarToStr(Agg.GetValue(vatAvg))+'; variant='+IntToStr(VarType(Agg.GetValue(vatAvg))));
end;

procedure Timing;
const Sizes: array[0..2] of Integer = (1000,10000,100000);
var N,I,J: Integer; Values: TArray<TBcd>; Money: TArray<Currency>;
  A:TExactBcdSum; Scaled:TCheckedScaledSum; C:Currency; X:Double; Watch:TStopwatch;
  Samples:TArray<Int64>; Tmp:Int64;
  procedure Save(const Name:string);
  var AIndex,BIndex:Integer;
  begin
    for AIndex:=0 to High(Samples) do for BIndex:=AIndex+1 to High(Samples) do if Samples[BIndex]<Samples[AIndex] then begin Tmp:=Samples[AIndex]; Samples[AIndex]:=Samples[BIndex]; Samples[BIndex]:=Tmp; end;
    Emit('timing',Name+' N='+IntToStr(N),'minUs='+IntToStr(Samples[0])+';medianUs='+IntToStr(Samples[2])+';maxUs='+IntToStr(Samples[4]));
  end;
begin
  for N in Sizes do
  begin
    SetLength(Values,N); SetLength(Money,N); SetLength(Samples,5);
    for I:=0 to N-1 do begin Values[I]:=B('1.23456789'); Money[I]:=StrToCurr('1.2345',FS); end;
    for J:=0 to 6 do begin A:=Default(TExactBcdSum); Watch:=TStopwatch.StartNew; for I:=0 to N-1 do A.Add(Values[I]); if J>=2 then Samples[J-2]:=Watch.ElapsedTicks*1000000 div TStopwatch.Frequency; end;
    Save('TBcd exact 8 decimals'); Emit('check','timing sum '+IntToStr(N),S(A.Sum),BcdCompare(A.Sum,B(IntToStr(N*Int64(123456789) div 100000000)+'.'+Format('%.8d',[N*Int64(123456789) mod 100000000])))=0);
    for J:=0 to 6 do begin Scaled:=Default(TCheckedScaledSum); Watch:=TStopwatch.StartNew; for I:=0 to N-1 do Scaled.Add(123456789,8); if J>=2 then Samples[J-2]:=Watch.ElapsedTicks*1000000 div TStopwatch.Frequency; end; Save('Checked scaled Int64 8 decimals');
    Emit('check','scaled timing sum '+IntToStr(N),IntToStr(Scaled.Units),Scaled.Units=N*Int64(123456789));
    for J:=0 to 6 do begin C:=0; Watch:=TStopwatch.StartNew; for I:=0 to N-1 do C:=C+Money[I]; if J>=2 then Samples[J-2]:=Watch.ElapsedTicks*1000000 div TStopwatch.Frequency; end; Save('Currency legacy arithmetic');
    for J:=0 to 6 do begin X:=0; Watch:=TStopwatch.StartNew; for I:=0 to N-1 do X:=X+1.23456789; if J>=2 then Samples[J-2]:=Watch.ElapsedTicks*1000000 div TStopwatch.Frequency; end; Save('Double approximate arithmetic');
    Emit('observation','timing sinks',CurrToStr(C,FS)+' / '+FloatToStr(X,FS));
  end;
end;

procedure LegacyPrecisionEvidence;
var D:TClientDataSet; Cols:TVittixDBGridColumns; E:TVittixDBGridAggregationEngine;
  V:Variant;
begin
  D:=TClientDataSet.Create(nil); Cols:=TVittixDBGridColumns.Create(nil); E:=nil;
  try
    D.FieldDefs.Add('V',ftLargeint); D.CreateDataSet;
    D.Append; D.FieldByName('V').AsLargeInt:=Int64(9007199254740993); D.Post;
    Emit('known-defect','legacy filter LargeInt conversion',
      'exact='+IntToStr(D.FieldByName('V').AsLargeInt)+';AsFloat='+FormatFloat('0',D.FieldByName('V').AsFloat,FS));
    D.Close; D.FieldDefs.Clear;
    with D.FieldDefs.AddFieldDef do begin Name:='V'; DataType:=ftFMTBcd; Precision:=24; Size:=8; end;
    D.CreateDataSet; D.Append; D.FieldByName('V').AsBCD:=B('1.00000001'); D.Post;
    with Cols.Add do begin FieldName:='V'; AggregationType:=vatSum; end;
    E:=TVittixDBGridAggregationEngine.Create(D,Cols); E.Recalculate; V:=E.GetAggregation(Cols[0]);
    Emit('known-defect','production high-scale BCD SUM','exact=1.00000001;result='+VarToStr(V)+';variant='+IntToStr(VarType(V)));
    E.Free; E:=nil; D.Close; D.FieldDefs.Clear; Cols.Clear;
    D.FieldDefs.Add('V',ftLargeint); D.CreateDataSet;
    D.Append; D.Fields[0].AsLargeInt:=High(Int64); D.Post; D.Append; D.Fields[0].AsLargeInt:=1; D.Post;
    with Cols.Add do begin FieldName:='V'; AggregationType:=vatSum; end;
    E:=TVittixDBGridAggregationEngine.Create(D,Cols);
    try E.Recalculate; Emit('known-defect','production Int64 overflow',VarToStr(E.GetAggregation(Cols[0])));
    except on Ex:Exception do Emit('observation','production Int64 overflow',Ex.ClassName+': '+Ex.Message); end;
  finally E.Free; Cols.Free; D.Free; end;
end;

procedure FilterBoundaryEvidence;
var D:TClientDataSet; Cols:TVittixDBGridColumns; E:TVittixDBGridFilterEngine;
  Kind,I:Integer; C:Currency; Actual,Expected,Needle:string;
begin
  for Kind:=0 to 2 do
  begin
    D:=TClientDataSet.Create(nil); Cols:=TVittixDBGridColumns.Create(nil); E:=nil;
    try
      D.FieldDefs.Add('ID',ftInteger);
      case Kind of
        0:D.FieldDefs.Add('V',ftLargeint);
        1:D.FieldDefs.Add('V',ftCurrency);
        2:with D.FieldDefs.AddFieldDef do begin Name:='V'; DataType:=ftFMTBcd; Precision:=32; Size:=8; end;
      end;
      D.CreateDataSet;
      for I:=0 to 1 do
      begin
        D.Append; D.FieldByName('ID').AsInteger:=I;
        case Kind of
          0:D.FieldByName('V').AsLargeInt:=Int64(9007199254740992)+I;
          1:begin PInt64(@C)^:=High(Int64)-1+I; D.FieldByName('V').AsCurrency:=C; end;
          2:D.FieldByName('V').AsBCD:=B('9007199254740992.0000000'+IntToStr(I+1));
        end;
        D.Post;
      end;
      case Kind of
        0:Needle:='>9007199254740992';
        1:begin PInt64(@C)^:=High(Int64); Needle:='>='+CurrToStr(C); end;
        2:Needle:='>=9007199254740992.00000002';
      end;
      with Cols.Add do begin FieldName:='V'; HasFilter:=True; FilterText:=Needle; end;
      E:=TVittixDBGridFilterEngine.Create(D,Cols); E.Active:=True; D.Filtered:=False;
      // Independent oracle: each input pair was constructed so only ID 1 matches.
      // Do not reconstruct an exact oracle from a potentially lossy field accessor.
      D.First; Actual:=''; Expected:='1,';
      while not D.Eof do
      begin
        if E.AcceptCurrentRecord then Actual:=Actual+IntToStr(D.FieldByName('ID').AsInteger)+',';
        if Kind=1 then Emit('observation',
          'Currency accessor row '+IntToStr(D.FieldByName('ID').AsInteger),
          'assigned units='+IntToStr(High(Int64)-1+D.FieldByName('ID').AsInteger)+
          ';readCurrency='+CurrToStr(D.FieldByName('V').AsCurrency,FS)+
          ';fieldClass='+D.FieldByName('V').ClassName);
        D.Next;
      end;
      Emit('known-defect','legacy numeric filter boundary '+IntToStr(Kind),
        'predicate='+Needle+';exact IDs='+Expected+';legacy-compatible IDs='+Actual);
    finally E.Free; Cols.Free; D.Free; end;
  end;
end;

procedure Firebird;
const
  Decls:array[0..11] of string=('SMALLINT','INTEGER','BIGINT','NUMERIC(18,4)',
    'DECIMAL(18,6)','DECIMAL(38,8)','INT128','DECFLOAT(16)','DECFLOAT(34)',
    'FLOAT','DOUBLE PRECISION','NUMERIC(9,2)');
  Lefts:array[0..11] of string=('32767','2147483647','9007199254740993','0.1234',
    '12345678901.123456','123456789012345678901234567890.12345678','9007199254740993','0.1',
    '123456789012345678901234567890.1234','0.1','0.1','-123.45');
  Rights:array[0..11] of string=('-2','-1','1','0.0001','-0.000001','0.00000001','1','0.2',
    '0.0001','0.2','0.2','1.01');
  Ops:array[0..4] of string=('SUM','AVG','MIN','MAX','COUNT');
var Conn:TFDConnection; Q:TFDQuery; DbFile,Client,Expr,TableName,ValueText:string;
  I,J:Integer; Field:TField; V:Variant; O:TJSONObject;
begin
  Conn:=TFDConnection.Create(nil); Q:=TFDQuery.Create(nil);
  DbFile:=TPath.Combine(TPath.GetTempPath,'vittix-checkpoint-b-'+TGuid.NewGuid.ToString+'.fdb');
  try
    {$IFDEF WIN64} Client:='C:\Program Files\Firebird\Firebird_5_0\fbclient.dll';
    {$ELSE} Client:='C:\Program Files (x86)\Firebird\Firebird_5_0\fbclient.dll'; {$ENDIF}
    Conn.DriverName:='FB'; Conn.LoginPrompt:=False;
    Conn.Params.Values['VendorLib']:=Client;
    Conn.Params.Values['Database']:='localhost:'+DbFile;
    Conn.Params.Values['User_Name']:='SYSDBA'; Conn.Params.Values['Password']:='masterkey';
    Conn.Params.Values['OpenMode']:='OpenOrCreate';
    try Conn.Connected:=True;
    except on E:Exception do begin Emit('SKIPPED','Firebird',E.Message); Exit; end; end;
    Q.Connection:=Conn;
    Q.Open('select rdb$get_context(''SYSTEM'',''ENGINE_VERSION'') as V from rdb$database');
    Emit('environment','Firebird engine',Q.Fields[0].AsString); Q.Close;
    for I:=Low(Decls) to High(Decls) do
    begin
      TableName:='MX_'+IntToStr(I);
      try
        Conn.ExecSQL('CREATE TABLE '+TableName+' (V '+Decls[I]+')');
        Q.SQL.Text:='INSERT INTO '+TableName+' (V) VALUES(CAST(:P AS '+Decls[I]+'))';
        Q.ParamByName('P').AsString:=Lefts[I]; Q.ExecSQL;
        Q.ParamByName('P').AsString:=Rights[I]; Q.ExecSQL;
        Conn.ExecSQL('INSERT INTO '+TableName+' (V) VALUES(NULL)');
        for J:=-1 to High(Ops) do
        begin
          if J<0 then Expr:='V' else Expr:=Ops[J]+'(V)'; Q.Close;
          Q.SQL.Text:='SELECT '+Expr+' AS X, CAST('+Expr+' AS VARCHAR(120)) AS SERVER_TEXT FROM '+TableName;
          try
            Q.Open; Field:=Q.FieldByName('X'); V:=Field.Value;
            if VarIsFMTBcd(V) then ValueText:=S(VarToBcd(V)) else ValueText:=VarToStr(V);
            O:=TJSONObject.Create; O.AddPair('kind','FirebirdMapping'); O.AddPair('declaration',Decls[I]);
            O.AddPair('expression',Expr); O.AddPair('fieldClass',Field.ClassName);
            O.AddPair('dataType',GetEnumName(TypeInfo(TFieldType),Ord(Field.DataType)));
            O.AddPair('variantType',TJSONNumber.Create(VarType(V))); O.AddPair('value',ValueText);
            O.AddPair('serverText',Q.FieldByName('SERVER_TEXT').AsString);
            if Field.DataType in [ftSingle,ftFloat,ftExtended] then
              O.AddPair('approximate17Digits',FloatToStrF(Field.AsFloat,ffGeneral,17,0,FS))
            else
              try
                if BcdCompare(ParseExactBcd(ValueText),ParseExactBcd(Q.FieldByName('SERVER_TEXT').AsString))=0 then
                  O.AddPair('serverTextComparison','exact match')
                else begin O.AddPair('serverTextComparison','MISMATCH'); Inc(Failures); end;
              except on Ex:Exception do O.AddPair('serverTextComparison','unverified lexical form: '+Ex.Message); end;
            if Field is TFMTBCDField then O.AddPair('precision',TJSONNumber.Create(TFMTBCDField(Field).Precision));
            if Field is TBCDField then O.AddPair('precision',TJSONNumber.Create(TBCDField(Field).Precision));
            O.AddPair('fieldSize',TJSONNumber.Create(Field.Size));
            if Field.DataType in [ftBCD,ftFMTBcd] then begin O.AddPair('bcdPrecision',TJSONNumber.Create(Field.AsBCD.Precision)); O.AddPair('bcdScale',TJSONNumber.Create(BcdScale(Field.AsBCD))); end;
            Events.AddElement(O); Q.Close;
          except on E:Exception do begin Emit('unsupported',Decls[I]+' '+Expr,E.ClassName+': '+E.Message); Q.Close; end; end;
        end;
      except on E:Exception do begin Emit('unsupported',Decls[I],E.ClassName+': '+E.Message); Q.Close; end; end;
    end;
  finally
    Q.Free; Conn.Free;
    if TFile.Exists(DbFile) then TFile.Delete(DbFile);
  end;
end;

begin
  FS:=TFormatSettings.Invariant; Events:=TJSONArray.Create;
  try
    try Arithmetic; except on E:Exception do Emit('fatal','Arithmetic',E.ClassName+': '+E.Message,False); end;
    try Timing; except on E:Exception do Emit('fatal','Timing',E.ClassName+': '+E.Message,False); end;
    try LegacyPrecisionEvidence; except on E:Exception do Emit('fatal','LegacyPrecisionEvidence',E.ClassName+': '+E.Message,False); end;
    try FilterBoundaryEvidence; except on E:Exception do Emit('fatal','FilterBoundaryEvidence',E.ClassName+': '+E.Message,False); end;
    try Firebird; except on E:Exception do Emit('fatal','Firebird',E.ClassName+': '+E.Message,False); end;
    if ParamCount=0 then raise Exception.Create('Output JSON path required');
    ForceDirectories(ExtractFilePath(TPath.GetFullPath(ParamStr(1))));
    TFile.WriteAllText(ParamStr(1),Events.ToJSON,TEncoding.UTF8);
    Writeln('Probe failures: ',Failures,'; events: ',Events.Count);
    if Failures<>0 then ExitCode:=1;
  finally Events.Free; end;
end.
