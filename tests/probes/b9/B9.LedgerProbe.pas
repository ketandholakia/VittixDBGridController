unit B9.LedgerProbe;
interface
procedure RunLedgerProbes;
implementation
uses System.SysUtils,System.Variants,Data.DB,Data.FmtBcd,
  B9.Evidence,Vittix.DBGrid.ColumnInfo,Vittix.DBGrid.Aggregation.Engine,
  Vittix.DBGrid.Filter.Engine,Vittix.DBGrid.Exact.Aggregation;
procedure AggregateCase(Memory:Boolean; Kind:TFieldType; const Values:array of string;
  const ID,Expected:string; Op:TVittixAggregationType=vatSum);
var D:TDataSet; C:TVittixDBGridColumns; E:TVittixDBGridAggregationEngine;
  V:Variant; Actual,LabelText:string;
begin
  D:=nil; C:=nil; E:=nil;
  try
    D:=MakeData(Memory,Kind,Values);
    C:=TVittixDBGridColumns.Create(nil);
    with C.Add do begin FieldName:='V'; AggregationType:=Op; end;
    E:=TVittixDBGridAggregationEngine.Create(D,C);
    LabelText:=ID+' '+D.ClassName+' '+D.FieldByName('V').ClassName+' operation='+IntToStr(Ord(Op));
    try
      E.Recalculate; V:=E.GetAggregation(C[0]); Actual:=ValueText(V);
      if Actual=Expected then Observe('ledger',LabelText,Expected,Actual,'correct for this fixture')
      else Observe('ledger',LabelText,Expected,Actual,'CONFIRMED WRONG RESULT');
      Observe('projection',LabelText,'record Variant subtype and footer',
        'variant='+IntToStr(VarType(V))+';footer='+E.GetAggregationDisplayText(C[0]),'observed');
      if VarType(V) in [varDouble,varSingle] then
        Observe('projection',LabelText+' fixed8','full observed floating projection',
          FloatToStrF(Double(V),ffFixed,18,8,TFormatSettings.Invariant),'approximate result, not exact decimal');
    except on Ex:Exception do Observe('ledger',LabelText,Expected,Ex.ClassName+': '+Ex.Message,'explicit failure; not silent wraparound'); end;
    E.NumericMode:=vanExact;
    E.Recalculate;
    Observe('exact-mitigation',LabelText,Expected,
      'status='+IntToStr(Ord(E.GetExactAggregation(C[0]).Status))+';value='+ValueText(E.GetExactAggregation(C[0]).Value),'observed');
  except on Ex:Exception do Observe('unsupported-fixture',ID,Expected,Ex.ClassName+': '+Ex.Message,'unsupported source representation');
  end;
  E.Free; C.Free; D.Free;
end;
procedure FilterCase(Memory:Boolean; Kind:TFieldType; const Values:array of string;
  const ID,Expression,Expected:string);
var D:TDataSet; C:TVittixDBGridColumns; E:TVittixDBGridFilterEngine; Actual:string;
begin
  D:=MakeData(Memory,Kind,Values); C:=TVittixDBGridColumns.Create(nil); E:=nil;
  try
    with C.Add do begin FieldName:='V'; HasFilter:=True; FilterText:=Expression; end;
    E:=TVittixDBGridFilterEngine.Create(D,C); E.Active:=True;
    Actual:=RecordIDs(D);
    if Actual=Expected then Observe('ledger',ID+' '+D.ClassName,Expected,Actual,'correct for this fixture')
    else Observe('ledger',ID+' '+D.ClassName,Expected,Actual,'CONFIRMED WRONG RESULT');
    E.NumericMode:=vfnExact;
    Check('exact-mitigation',ID+' '+D.ClassName,Expected,RecordIDs(D));
  finally E.Free; C.Free; D.Free; end;
end;
procedure RunLedgerProbes;
var Memory:Boolean; Data:TDataSet; Cols:TVittixDBGridColumns;
  Engine:TVittixDBGridAggregationEngine; R:TVittixExactAggregateResult;
begin
  for Memory:=False to True do begin
    AggregateCase(Memory,ftLargeint,['9223372036854775807','1'],'FIN-001','9223372036854775808');
    AggregateCase(Memory,ftLargeint,['9223372036854775807','1'],'FIN-001 AVG','4611686018427387904',vatAvg);
    AggregateCase(Memory,ftLargeint,['9223372036854775807','1'],'FIN-001 MIN','1',vatMin);
    AggregateCase(Memory,ftCurrency,['500000000000000','500000000000000'],'FIN-002','1000000000000000');
    AggregateCase(Memory,ftFMTBcd,['1.00000001','0.00000001'],'FIN-003','1.00000002');
    AggregateCase(Memory,ftFMTBcd,['9007199254740993.00000001','1'],'FIN-004','9007199254740994.00000001');
    AggregateCase(Memory,ftCurrency,['922337203685477.5807'],'FIN-005','922337203685477.5807');
    FilterCase(Memory,ftLargeint,['9007199254740992','9007199254740993'],'FIN-006','>9007199254740992','2,');
    FilterCase(Memory,ftFMTBcd,['9007199254740992.00000001','9007199254740992.00000002'],
      'FIN-007','>9007199254740992.00000001','2,');
  end;
  Data:=MakeData(False,ftLargeint,['1','2']); Cols:=TVittixDBGridColumns.Create(nil); Engine:=nil;
  try
    with Cols.Add do begin FieldName:='V'; AggregationType:=vatSum; end;
    Engine:=TVittixDBGridAggregationEngine.Create(Data,Cols); Engine.NumericMode:=vanExact;
    Engine.Recalculate;
    Check('publication','initial exact sum','3',ValueText(Engine.GetExactAggregation(Cols[0]).Value));
    Engine.OnAcceptRecord:=function:Boolean
      begin raise EInvalidOp.Create('Synthetic application acceptance failure'); end;
    try Engine.Recalculate;
    except on Ex:Exception do Observe('publication','FIN-018 raised during exact scan','explicit failure',Ex.ClassName+': '+Ex.Message,'observed'); end;
    R:=Engine.GetExactAggregation(Cols[0]);
    Observe('ledger','FIN-018 exact result after failed scan','invalid/no current value',
      'status='+IntToStr(Ord(R.Status))+';value='+ValueText(R.Value),'CONFIRMED STALE VALID RESULT');
    Check('publication','controls balanced after failed exact scan','False',BoolToStr(Data.ControlsDisabled,True));
  finally Engine.Free; Cols.Free; Data.Free; end;
end;
end.
