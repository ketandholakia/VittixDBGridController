unit B9.ServerProbe;
interface
procedure RunServerProbes;
implementation
uses System.SysUtils,System.IOUtils,System.Variants,Data.DB,Data.FmtBcd,
  FireDAC.Stan.Intf,FireDAC.Stan.Def,FireDAC.Stan.Async,FireDAC.Stan.Param,
  FireDAC.Phys.FB,FireDAC.DApt,FireDAC.Comp.Client,
  Vittix.DBGrid.Filter.Engine,Vittix.DBGrid.Exact.Aggregation,
  Vittix.DBGrid.ColumnInfo,Vittix.DBGrid.Aggregation.Engine,
  Vittix.DBGrid.Provider,Vittix.DBGrid.Provider.FireDAC,B9.Evidence,B9.FastMath;

function IntegralPredicate(const Field,Name,Op,Text:string; out Units:Int64; out HasParam:Boolean):string;
var Operand:TB9Operand; Comparison:Integer; Matches:Boolean; Effective:string;
begin
  Operand:=CompileOperand(B(Text)); Units:=Operand.Integral; HasParam:=False;
  if Operand.Outside<>0 then begin
    Comparison:=-Operand.Outside; Matches:=False;
    if Op='>' then Matches:=Comparison>0 else if Op='>=' then Matches:=Comparison>=0
    else if Op='<' then Matches:=Comparison<0 else if Op='<=' then Matches:=Comparison<=0;
    if Matches then Exit(Field+' IS NOT NULL') else Exit('1=0');
  end;
  Effective:=Op;
  if Operand.Fractional then
    if (Op='>') or (Op='>=') then
      if Operand.Negative then Effective:='>=' else Effective:='>'
    else if Operand.Negative then Effective:='<' else Effective:='<=';
  HasParam:=True;
  Result:=Field+Effective+'CAST(:'+Name+' AS BIGINT)';
end;

procedure BindExact(Param:TFDParam; const Text:string; Strategy:Integer);
var Decimal:TBcd; P,S:Integer; Native:Int64;
begin
  if not TryParseExactDecimalText(Text,TFormatSettings.Invariant,Decimal,P,S) then
    raise EConvertError.Create('Invalid exact operand rejected before SQL');
  Param.ParamType:=ptInput;
  Param.Clear; Param.DataType:=ftUnknown; Param.Precision:=0; Param.NumericScale:=0;
  case Strategy of
    0: begin
      if not TryStrToInt64(Text,Native) then raise EConvertError.Create('Typed Int64 cannot represent this operand');
      Param.DataType:=ftLargeint; Param.AsLargeInt:=Native;
    end;
    1,4: begin
      Param.DataType:=ftFMTBcd; Param.Precision:=P; Param.NumericScale:=S;
      Param.AsFMTBCD:=Decimal;
    end;
    2: Param.Value:=VarFMTBcdCreate(Decimal);
    3: begin Param.DataType:=ftWideString; Param.AsWideString:=Text; end;
  end;
end;
function ParamExpression(Strategy:Integer; const Name,CastType:string):string;
begin
  Result:=':'+Name;
  if Strategy in [3,4] then Result:='CAST('+Result+' AS '+CastType+')';
end;
function ParamDescription(P:TFDParam):string;
begin
  Result:=P.ClassName+';DataType='+IntToStr(Ord(P.DataType))+';Precision='+IntToStr(P.Precision)+
    ';NumericScale='+IntToStr(P.NumericScale)+';Variant='+IntToStr(VarType(P.Value))+';Value='+ValueText(P.Value);
end;
procedure RunServerProbes;
const
  BindNames:array[0..5] of string=('typed_int64','native_fmtbcd','generic_bcd_variant','validated_string_cast','native_fmtbcd_cast','integral_rewrite');
  BigValues:array[0..8] of string=('-9223372036854775808','-9007199254740993','-9007199254740992',
    '-9007199254740991','9007199254740991','9007199254740992','9007199254740993','9223372036854775807','NULL');
var
  Connection:TFDConnection; Q,LocalQ:TFDQuery; FileName,ClientPath,Clause,Actual,LabelText:string;
  Strategy,I:Integer; LocalCols:TVittixDBGridColumns; LocalFilter:TVittixDBGridFilterEngine;
  procedure QueryCase(const TableName,FieldName,Op,Low,High,ExpectedIDs,CastType:string);
  var L,H,Predicate,Name,LocalIDs:string; IsRange,HasLow,HasHigh:Boolean;
    LowUnits,HighUnits:Int64;
  begin
    Name:=BindNames[Strategy]+' '+TableName+'.'+FieldName+' '+Op+' '+Low+'|'+High;
    IsRange:=(Op='between') or (Op='notbetween');
    L:=ParamExpression(Strategy,'vtx9_low',CastType);
    H:=ParamExpression(Strategy,'vtx9_high',CastType);
    if Op='between' then Predicate:='('+FieldName+'>='+L+' AND '+FieldName+'<='+H+')'
    else if Op='notbetween' then Predicate:='('+FieldName+'<'+L+' OR '+FieldName+'>'+H+')'
    else Predicate:=FieldName+Op+L;
    HasLow:=True; HasHigh:=IsRange;
    if Strategy=5 then begin
      if not (((TableName='b9_big') and (FieldName='v')) or
        ((TableName='b9_types') and ((FieldName='si') or (FieldName='i')))) then begin
        Observe('unsupported-binding',Name,ExpectedIDs,'integral rewrite requires proven <=64-bit integral SQL source','explicit failure'); Exit;
      end;
      if IsRange then begin
        if Op='between' then begin
          L:=IntegralPredicate(FieldName,'vtx9_low','>=',Low,LowUnits,HasLow);
          H:=IntegralPredicate(FieldName,'vtx9_high','<=',High,HighUnits,HasHigh);
          Predicate:='('+L+' AND '+H+')';
        end else begin
          L:=IntegralPredicate(FieldName,'vtx9_low','<',Low,LowUnits,HasLow);
          H:=IntegralPredicate(FieldName,'vtx9_high','>',High,HighUnits,HasHigh);
          Predicate:='('+L+' OR '+H+')';
        end;
      end else Predicate:=IntegralPredicate(FieldName,'vtx9_low',Op,Low,LowUnits,HasLow);
    end;
    Q.Close;
    Q.SQL.Text:='SELECT id FROM '+TableName+' WHERE id>=:appMin AND '+Predicate+' ORDER BY id';
    try
      Q.ParamByName('appMin').AsInteger:=1;
      if Strategy=5 then begin
        if HasLow then Q.ParamByName('vtx9_low').AsLargeInt:=LowUnits;
        if HasHigh then Q.ParamByName('vtx9_high').AsLargeInt:=HighUnits;
      end else begin
        BindExact(Q.ParamByName('vtx9_low'),Low,Strategy);
        if IsRange then BindExact(Q.ParamByName('vtx9_high'),High,Strategy);
      end;
      Q.Prepare;
      if HasLow then Observe('parameter',Name,'lossless typed parameter',ParamDescription(Q.ParamByName('vtx9_low')),'observed after Prepare')
      else Observe('parameter',Name,'out-of-domain relation becomes exact constant predicate',Predicate,'observed after Prepare');
      Q.Open;
      Actual:=RecordIDs(Q);
      if Actual=ExpectedIDs then Observe('server-identities',Name,ExpectedIDs,Actual,'PASS')
      else Observe('server-identities',Name,ExpectedIDs,Actual,'BINDING/PARITY FAILURE');
      Check('ownership',Name+' app parameter','1',IntToStr(Q.ParamByName('appMin').AsInteger));
      Check('ownership',Name+' transaction','True',BoolToStr(Connection.InTransaction,True));
      Q.Close;
      // Independently check production local exact mode against the same
      // literal expectation; it is not the oracle for server identities.
      LocalQ.Close; LocalQ.SQL.Text:='SELECT id,'+FieldName+' AS v FROM '+TableName+' ORDER BY id'; LocalQ.Open;
      LocalCols:=TVittixDBGridColumns.Create(nil); LocalFilter:=nil;
      try
        with LocalCols.Add do begin
          FieldName:='v'; HasFilter:=True;
          if Op='between' then FilterText:='..'+Low+'|'+High
          else if Op='notbetween' then FilterText:='!..'+Low+'|'+High
          else FilterText:=Op+Low;
        end;
        LocalFilter:=TVittixDBGridFilterEngine.Create(LocalQ,LocalCols);
        LocalFilter.NumericMode:=vfnExact; LocalFilter.Active:=True;
        LocalIDs:=RecordIDs(LocalQ);
        Check('local-identities',Name,ExpectedIDs,LocalIDs);
      finally LocalFilter.Free; LocalCols.Free; LocalQ.Close; end;
    except on E:Exception do Observe('unsupported-binding',Name,ExpectedIDs,E.ClassName+': '+E.Message,'explicit failure'); end;
  end;
  procedure Echo(const Text,CastType:string);
  begin
    LabelText:=BindNames[Strategy]+' echo '+CastType+' '+Text;
    Q.Close;
    Q.SQL.Text:='SELECT CAST('+ParamExpression(Strategy,'vtx9_low',CastType)+' AS VARCHAR(100)) AS echo FROM RDB$DATABASE';
    try
      BindExact(Q.ParamByName('vtx9_low'),Text,Strategy); Q.Prepare;
      Observe('parameter',LabelText,'actual class/type/precision/scale',ParamDescription(Q.ParamByName('vtx9_low')),'observed');
      Q.Open; Actual:=Trim(Q.Fields[0].AsString);
      // Server lexical trailing zeros are harmless; compare exact native BCD.
      if BcdCompare(B(Text),B(Actual))=0 then Observe('server-echo',LabelText,Text,Actual,'PASS')
      else Observe('server-echo',LabelText,Text,Actual,'BINDING/PARITY FAILURE');
    except on E:Exception do Observe('unsupported-binding',LabelText,Text,E.ClassName+': '+E.Message,'explicit failure'); end;
  end;
  procedure AggregateProof(const TableName,FieldName,Low,High,ExpectedIDs,ExpectedSum,ExpectedCount,ExpectedAvg,ExpectedMin,ExpectedMax:string);
  var Fields:array[0..4] of string; K:Integer; Expected,Predicate:string;
    Acc:TVittixExactAccumulator; R:TVittixExactAggregateResult;
  begin
    Predicate:=FieldName+'>=CAST(:vtx9_low AS DECIMAL(38,8)) AND '+FieldName+'<=CAST(:vtx9_high AS DECIMAL(38,8))';
    Q.Close; Q.SQL.Text:='SELECT id FROM '+TableName+' WHERE '+Predicate+' ORDER BY id';
    BindExact(Q.ParamByName('vtx9_low'),Low,4); BindExact(Q.ParamByName('vtx9_high'),High,4); Q.Open;
    Check('server-financial',Predicate+' identities',ExpectedIDs,RecordIDs(Q)); Q.Close;
    Q.SQL.Text:='SELECT SUM('+FieldName+') AS s,COUNT('+FieldName+') AS c,AVG('+FieldName+
      ') AS a,MIN('+FieldName+') AS mi,MAX('+FieldName+') AS ma FROM '+TableName+' WHERE '+Predicate;
    BindExact(Q.ParamByName('vtx9_low'),Low,4); BindExact(Q.ParamByName('vtx9_high'),High,4);
    Q.Open;
    Fields[0]:=ExpectedSum; Fields[1]:=ExpectedCount; Fields[2]:=ExpectedAvg; Fields[3]:=ExpectedMin; Fields[4]:=ExpectedMax;
    for K:=0 to 4 do begin
      Expected:=Fields[K]; Actual:=ValueText(Q.Fields[K].Value);
      Observe('server-result-mapping',Predicate+' '+Q.Fields[K].FieldName,
        Expected,Actual+';class='+Q.Fields[K].ClassName+';type='+IntToStr(Ord(Q.Fields[K].DataType)),'observed');
      if K<>2 then Check('server-financial',Predicate+' '+Q.Fields[K].FieldName,Expected,Actual);
    end;
    // AVG normalization uses exact SUM/non-null COUNT and the approved local
    // half-even policy, not native AVG's type-dependent rounding.
    Acc.Clear;
    if not Q.Fields[0].IsNull then Acc.AddBcd(B(ValueText(Q.Fields[0].Value)));
    Acc.SetCounts(Q.Fields[1].AsLargeInt,0); R:=Acc.Finish(3,8);
    Check('server-financial',Predicate+' normalized AVG',ExpectedAvg,ValueText(R.Value));
    Q.Close;
  end;
  procedure ExistingProviderProof;
  var Provider:IVittixDataProvider; Exact:IVittixExactAggregateProvider;
    Groups:TVittixFilterConditionGroups; Fields:TArray<TVittixSQLFieldInfo>;
    Requests:TArray<TVittixAggRequest>; Results:TArray<TVittixExactAggResult>; J:Integer;
    ActualValue,ExpectedValue,Verdict:string;
  const Types:array[0..4] of TVittixAggregationType=(vatSum,vatCount,vatAvg,vatMin,vatMax);
    Expected:array[0..4] of string=('2.246913','2','1.1234565','1.123456','1.123457');
  begin
    Q.Close; Q.SQL.Text:='SELECT id,d AS v FROM b9_types'; Q.Open;
    SetLength(Fields,Q.FieldCount);
    for J:=0 to Q.FieldCount-1 do begin Fields[J].Name:=Q.Fields[J].FieldName; Fields[J].DataType:=Q.Fields[J].DataType; end;
    SetLength(Groups,1); SetLength(Groups[0],1);
    Groups[0][0].FieldName:='id'; Groups[0][0].FilterText:='>=2';
    Provider:=TVittixFireDACProvider.Create(Q); Exact:=Provider as IVittixExactAggregateProvider;
    try
      if not Provider.ApplyFilter(Groups,'',Fields) then raise Exception.Create('Existing provider fixture filter failed');
      Check('production-provider','selected records include NULL row','2,3,4,',RecordIDs(Q));
      SetLength(Requests,5);
      for J:=0 to 4 do begin Requests[J].FieldName:='V'; Requests[J].AggType:=Types[J]; end;
      if not Exact.FetchExactAggregates(Requests,Results) then raise Exception.Create('Existing exact aggregate mapping failed');
      for J:=0 to 4 do begin
        ActualValue:=ValueText(Results[J].Result.Value); ExpectedValue:=Expected[J];
        Verdict:='correct value'; if ActualValue<>ExpectedValue then Verdict:='CONFIRMED WRONG RESULT';
        Observe('production-provider','FIN-019 operation='+IntToStr(Ord(Types[J])),ExpectedValue,ActualValue,Verdict);
        Observe('production-provider','FIN-019 counts operation='+IntToStr(Ord(Types[J])),
          'nonNull=2;null=1','nonNull='+IntToStr(Results[J].Result.NonNullCount)+';null='+IntToStr(Results[J].Result.NullCount),'observed');
      end;
    finally Exact:=nil; Provider:=nil; Q.Close; end;
  end;
  procedure MasterDetailProof;
  var Master:TFDQuery; MasterDS:TDataSource; Original:string;
  begin
    Master:=TFDQuery.Create(nil); MasterDS:=TDataSource.Create(nil);
    try
      Master.Connection:=Connection; Master.SQL.Text:='SELECT id FROM b9_big WHERE id<=2 ORDER BY id'; Master.Open;
      MasterDS.DataSet:=Master;
      Q.Close; Original:='SELECT id,v FROM b9_big WHERE id=:id AND v>=CAST(:vtx9_low AS DECIMAL(38,8))';
      Q.SQL.Text:=Original; Q.DataSource:=MasterDS;
      BindExact(Q.ParamByName('vtx9_low'),'-9223372036854775808',4); Q.Open;
      Check('master-detail','initial detail with exact typed predicate','1,',RecordIDs(Q));
      Q.Close; Q.SQL.Text:='SELECT * FROM ('+Original+') vtx9_scope WHERE v<=CAST(:vtx9_high AS DECIMAL(38,8))';
      BindExact(Q.ParamByName('vtx9_low'),'-9223372036854775808',4);
      BindExact(Q.ParamByName('vtx9_high'),'9223372036854775807',4); Q.Open;
      Master.Next;
      Check('master-detail','master navigation after parameterized wrap','2,',RecordIDs(Q));
      Check('master-detail','application source retained','True',BoolToStr(Q.DataSource=MasterDS,True));
      Check('master-detail','application transaction retained','True',BoolToStr(Connection.InTransaction,True));
    finally Q.Close; Q.DataSource:=nil; MasterDS.Free; Master.Free; end;
  end;
begin
  Connection:=TFDConnection.Create(nil); Q:=nil; LocalQ:=nil; FileName:='';
  try
    Connection.LoginPrompt:=False; Connection.DriverName:='FB';
    {$IFDEF WIN64} ClientPath:='C:\Program Files\Firebird\Firebird_5_0\fbclient.dll';
    {$ELSE} ClientPath:='C:\Program Files (x86)\Firebird\Firebird_5_0\fbclient.dll'; {$ENDIF}
    if TFile.Exists(ClientPath) then Connection.Params.Values['VendorLib']:=ClientPath;
    FileName:=TPath.Combine(TPath.GetTempPath,'vittix-b9-'+TGuid.NewGuid.ToString+'.fdb');
    Connection.Params.Values['Database']:='localhost:'+FileName;
    Connection.Params.Values['User_Name']:='SYSDBA'; Connection.Params.Values['Password']:='masterkey';
    Connection.Params.Values['OpenMode']:='OpenOrCreate';
    try Connection.Connected:=True;
    except on E:Exception do begin Observe('environment','Firebird','available',E.ClassName+': '+E.Message,'ENVIRONMENT SKIP'); Exit; end; end;
    Observe('environment','Firebird','isolated Firebird 5',VarToStr(Connection.ExecSQLScalar(
      'SELECT RDB$GET_CONTEXT(''SYSTEM'',''ENGINE_VERSION'') FROM RDB$DATABASE')),'EXECUTED');
    Connection.ExecSQL('CREATE TABLE b9_big (id INTEGER PRIMARY KEY,v BIGINT)');
    for I:=0 to High(BigValues) do
      // Controlled fixture constants only; runtime/user operands always bind.
      Connection.ExecSQL('INSERT INTO b9_big VALUES ('+IntToStr(I+1)+','+BigValues[I]+')');
    Connection.ExecSQL('CREATE TABLE b9_types (id INTEGER PRIMARY KEY,si SMALLINT,i INTEGER,'+
      'n NUMERIC(18,4),d DECIMAL(18,6),h DECIMAL(38,8),wide INT128,label VARCHAR(20))');
    Connection.ExecSQL('INSERT INTO b9_types VALUES (1,-32768,-2147483648,-12345.6789,-1.123456,'+
      '-123456789012345678901234567890.12345679,-170141183460469231731687303715884105728,''Alpha'')');
    Connection.ExecSQL('INSERT INTO b9_types VALUES (2,0,0,0,1.123456,'+
      '1.00000001,0,''Beta'')');
    Connection.ExecSQL('INSERT INTO b9_types VALUES (3,32767,2147483647,12345.6789,1.123457,'+
      '123456789012345678901234567890.12345679,170141183460469231731687303715884105727,''Alpha'')');
    Connection.ExecSQL('INSERT INTO b9_types (id,label) VALUES (4,''Null'')');
    Q:=TFDQuery.Create(nil); Q.Connection:=Connection;
    LocalQ:=TFDQuery.Create(nil); LocalQ.Connection:=Connection;
    Connection.StartTransaction;
    for Strategy:=0 to 5 do begin
      if Strategy<>5 then begin
      Echo('9007199254740993','DECIMAL(38,8)'); Echo('1.123456','DECIMAL(38,8)');
      Echo('123456789012345678901234567890.12345679','DECIMAL(38,8)');
      Echo('170141183460469231731687303715884105727','INT128');
      Echo('1.1234560000000000000000000001','DECIMAL(38,28)');
      end;
      QueryCase('b9_big','v','>','9007199254740992','','7,8,','DECIMAL(38,8)');
      QueryCase('b9_big','v','>=','9007199254740992','','6,7,8,','DECIMAL(38,8)');
      QueryCase('b9_big','v','<','-9007199254740992','','1,2,','DECIMAL(38,8)');
      QueryCase('b9_big','v','<=','-9007199254740992','','1,2,3,','DECIMAL(38,8)');
      QueryCase('b9_big','v','between','9007199254740991','9007199254740993','5,6,7,','DECIMAL(38,8)');
      QueryCase('b9_big','v','notbetween','-9007199254740992','9007199254740992','1,2,7,8,','DECIMAL(38,8)');
      QueryCase('b9_big','v','between','2','1','','DECIMAL(38,8)');
      QueryCase('b9_big','v','notbetween','2','1','1,2,3,4,5,6,7,8,','DECIMAL(38,8)');
      QueryCase('b9_big','v','>','9007199254740992.5','','7,8,','DECIMAL(38,8)');
      QueryCase('b9_big','v','<','-9007199254740992.5','','1,2,','DECIMAL(38,8)');
      QueryCase('b9_big','v','>=','-9007199254740992.5','','3,4,5,6,7,8,','DECIMAL(38,8)');
      QueryCase('b9_big','v','<','9223372036854775808','','1,2,3,4,5,6,7,8,','DECIMAL(38,8)');
      QueryCase('b9_big','v','>','-9223372036854775809','','1,2,3,4,5,6,7,8,','DECIMAL(38,8)');
      QueryCase('b9_types','si','>','0','','3,','DECIMAL(38,8)');
      QueryCase('b9_types','i','>=','2147483647','','3,','DECIMAL(38,8)');
      QueryCase('b9_types','si','<','32768','','1,2,3,','DECIMAL(38,8)');
      QueryCase('b9_types','i','<','2147483648','','1,2,3,','DECIMAL(38,8)');
      QueryCase('b9_types','n','>','12345.6788','','3,','DECIMAL(38,8)');
      QueryCase('b9_types','d','between','1.123456','1.123457','2,3,','DECIMAL(38,8)');
      QueryCase('b9_types','h','>','123456789012345678901234567890.12345678','','3,','DECIMAL(38,8)');
      QueryCase('b9_types','wide','>=','170141183460469231731687303715884105727','','3,','INT128');
      QueryCase('b9_types','wide','<=','-170141183460469231731687303715884105728','','1,','INT128');
      QueryCase('b9_types','d','>=','1.1234560000000000000000000001','','3,','DECIMAL(38,28)');
      QueryCase('b9_types','i','>=','0.0000000000000000000000000001','','3,','DECIMAL(38,28)');
      QueryCase('b9_big','v','>','0.0000000000000000000000000001','','5,6,7,8,','DECIMAL(38,28)');
    end;
    AggregateProof('b9_big','v','9007199254740991','9007199254740993','5,6,7,',
      '27021597764222976','3','9007199254740992','9007199254740991','9007199254740993');
    AggregateProof('b9_big','v','-9007199254740993','-9007199254740991','2,3,4,',
      '-27021597764222976','3','-9007199254740992','-9007199254740993','-9007199254740991');
    AggregateProof('b9_big','v','9007199254740993','9223372036854775807','7,8,','9232379236109516800','2',
      '4616189618054758400','9007199254740993','9223372036854775807');
    AggregateProof('b9_types','d','1.123456','1.123457','2,3,','2.246913','2','1.1234565','1.123456','1.123457');
    AggregateProof('b9_types','d','1000','2000','','NULL','0','NULL','NULL','NULL');
    AggregateProof('b9_types','h','123456789012345678901234567890.12345678','123456789012345678901234567890.12345680',
      '3,','123456789012345678901234567890.12345679','1','123456789012345678901234567890.12345679',
      '123456789012345678901234567890.12345679','123456789012345678901234567890.12345679');
    Q.Close; Q.SQL.Text:='SELECT id FROM b9_types WHERE (n>:p AND UPPER(label)=:label) OR d<=:d ORDER BY id';
    BindExact(Q.ParamByName('p'),'0',1); Q.ParamByName('label').AsString:='ALPHA';
    BindExact(Q.ParamByName('d'),'-1.123456',1); Q.Open;
    Check('mixed-conditions','raw ASCII text AND/OR exact relation','1,3,',RecordIDs(Q));
    Q.Close;
    ExistingProviderProof;
    MasterDetailProof;
    try BindExact(Q.Params.Add,'1,2',1); Inc(Failures);
    except on E:EConvertError do Observe('invalid-operand','1,2','reject before SQL',E.Message,'PASS'); end;
    Check('ownership','application transaction survives all probes','True',BoolToStr(Connection.InTransaction,True));
    Connection.Rollback;
  finally
    LocalQ.Free; Q.Free;
    if Connection.InTransaction then Connection.Rollback;
    Connection.Free;
    if (FileName<>'') and TFile.Exists(FileName) then TFile.Delete(FileName);
  end;
end;
end.
