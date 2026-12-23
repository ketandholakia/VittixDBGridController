unit B9.PerformanceProbe;
interface
procedure RunPerformanceProbes(MaximumRows:Integer=100000);
procedure RunFastMathChecks;
implementation
uses System.SysUtils,System.Classes,System.IOUtils,System.JSON,System.Diagnostics,
  Data.DB,Data.FmtBcd,Datasnap.DBClient,FireDAC.Comp.Client,FireDAC.Comp.DataSet,
  B9.Evidence,B9.FastMath,B9.FilterPrototype,
  Vittix.DBGrid.Filter.Engine,Vittix.DBGrid.ColumnInfo,Vittix.DBGrid.Diagnostics,
  Vittix.DBGrid.Exact.Aggregation,Vittix.Benchmarks.Runner,Vittix.Benchmarks.Stats;
type
  TCurrentFilter=Vittix.DBGrid.Filter.Engine.TVittixDBGridFilterEngine;
  TPrototypeFilter=B9.FilterPrototype.TVittixDBGridFilterEngine;
procedure RunFastMathChecks;
var Root:TJSONObject; Cases:TJSONArray; Item:TJSONValue; O:TJSONObject;
  Expected,Actual,Comparison,Scale:Integer; Op:TB9Operand; Units:Int64;
  Decimal:TBcd; Text,Value:string;
  OriginalZero,PrototypeZero:TBcd;
begin
  TryGetFieldBcd(nil,OriginalZero); ReadValidatedBcd(nil,PrototypeZero);
  Check('prototype-reader','failure zero output is unchanged','True',
    BoolToStr(CompareMem(@OriginalZero,@PrototypeZero,SizeOf(TBcd)),True));
  Observe('prototype-memory','compiled condition bytes',
    IntToStr(SizeOf(Vittix.DBGrid.Filter.Engine.TVittixCompiledFilterCondition)),
    IntToStr(SizeOf(B9.FilterPrototype.TVittixCompiledFilterCondition)),
    'measured static size; extra state is per condition, not per record');
  Root:=TJSONObject.ParseJSONValue(TFile.ReadAllText('build/b9-generated/oracles.json')) as TJSONObject;
  try
    Cases:=Root.GetValue<TJSONArray>('integral');
    for Item in Cases do begin
      O:=Item as TJSONObject;
      Text:=O.GetValue<string>('operand'); Value:=O.GetValue<string>('value');
      Expected:=O.GetValue<Integer>('comparison'); Op:=CompileOperand(B(Text));
      Actual:=CompareInt(StrToInt64(Value),Op);
      Check('fastmath-oracle',Value+' versus '+Text,IntToStr(Expected),IntToStr(Actual));
    end;
    Cases:=Root.GetValue<TJSONArray>('scaled');
    for Item in Cases do begin
      O:=Item as TJSONObject;
      Text:=O.GetValue<string>('operand'); Value:=O.GetValue<string>('value');
      Expected:=O.GetValue<Integer>('comparison'); Op:=CompileOperand(B(Text));
      Decimal:=B(Value);
      if DecodeUnits(Decimal,Units,Scale) and CompareScaled(Units,Scale,Op,Comparison) then
        Check('scaled-oracle',Value+' versus '+Text,IntToStr(Expected),IntToStr(Comparison))
      else begin
        Comparison:=BcdCompare(Decimal,B(Text));
        Check('guarded-fallback-oracle',Value+' versus '+Text,IntToStr(Expected),IntToStr(Comparison));
      end;
    end;
  finally Root.Free; end;
end;

function BuildFixture(Memory:Boolean; Rows:Integer):TDataSet;
var Def:TFieldDef; I:Integer; Name,Text:string;
begin
  if Memory then Result:=TFDMemTable.Create(nil) else Result:=TClientDataSet.Create(nil);
  try
    Result.FieldDefs.Add('ID',ftInteger); Result.FieldDefs.Add('L',ftLargeint);
    for Name in ['B','D','H'] do begin
      Def:=Result.FieldDefs.AddFieldDef; Def.Name:=Name; Def.DataType:=ftFMTBcd;
      Def.Precision:=32; Def.Size:=8;
      if Name='B' then begin Def.DataType:=ftBCD; Def.Precision:=18; Def.Size:=4; end;
    end;
    if Memory then TFDMemTable(Result).CreateDataSet else TClientDataSet(Result).CreateDataSet;
    Result.DisableControls;
    for I:=1 to Rows do begin
      Result.Append; Result.FieldByName('ID').AsInteger:=I;
      Result.FieldByName('L').AsLargeInt:=Int64(9007199254740992)+I mod 4;
      Text:=IntToStr(I div 10000)+'.'+Format('%.4d',[I mod 10000]);
      Result.FieldByName('B').AsBCD:=B(Text);
      Result.FieldByName('D').AsBCD:=B('1.'+Format('%.8d',[I]));
      if Odd(I) then Text:='12345678901234567890.12345679'
      else Text:='12345678901234567890.12345678';
      Result.FieldByName('H').AsBCD:=B(Text); Result.Post;
    end;
  except Result.Free; raise; end;
end;
procedure RunPerformanceProbes(MaximumRows:Integer);
const Sizes:array[0..3] of Integer=(1000,10000,50000,100000);
  Names:array[0..7] of string=('integer_relation','largeint_relation','bcd_range','fmtbcd_relation',
    'fmtbcd_range','compound_and','compound_or','high_precision_fallback');
  Evaluators:array[0..6] of string=('legacy','current_exact','integral_fast','scaled_fast','guarded_fallback',
    'validated_reader','combined_fast');
var Memory,Diag:Boolean; Rows,I,CaseIndex,Evaluator,AcceptedCount:Integer;
  Data:TDataSet; Cols:TVittixDBGridColumns; Current:TCurrentFilter; Proto:TPrototypeFilter;
  G:Vittix.DBGrid.Filter.Engine.TVittixFilterConditionGroups;
  PG:B9.FilterPrototype.TVittixFilterConditionGroups;
  Expected,Actual:string; Builder:TStringBuilder; Info:TVittixDBGridColumnInfo;
  Stats:TBenchStats; Obj:TJSONObject; BeforeHeap:NativeUInt;
  BeforeComparisons,BeforeConversions,BeforeFallbacks:Int64;
  function Decimal(ID:Integer; Four:Boolean=False):string;
  begin
    if Four then Result:=IntToStr(ID div 10000)+'.'+Format('%.4d',[ID mod 10000])
    else Result:='1.'+Format('%.8d',[ID]);
  end;
  function Selected(ID:Integer):Boolean;
  begin
    case CaseIndex of
      0,3: Result:=ID>Rows div 2;
      1: Result:=ID mod 4>0;
      2,4: Result:=(ID>=Rows div 4) and (ID<=Rows div 2);
      5: Result:=(ID>Rows div 4) and (ID<=Rows div 2);
      6: Result:=(ID<=Rows div 4) or (ID>Rows div 2);
    else Result:=Odd(ID);
    end;
  end;
  procedure Column(const Name,Expression:string);
  begin
    Info:=Cols.FindByFieldName(Name); Info.HasFilter:=True; Info.FilterText:=Expression;
  end;
  procedure ApplyAndTraverse;
  begin
    if Current<>nil then Current.ApplyFilter else Proto.ApplyFilter;
    Data.First; while not Data.Eof do Data.Next;
  end;
begin
  Builder:=TStringBuilder.Create;
  try
    for Memory:=False to True do
      for Rows in Sizes do begin
        if Rows>MaximumRows then Continue;
        Data:=BuildFixture(Memory,Rows); Cols:=TVittixDBGridColumns.Create(nil);
        try
          for I:=0 to Data.FieldCount-1 do begin Info:=Cols.Add; Info.FieldName:=Data.Fields[I].FieldName; end;
          for Diag:=False to True do
            for CaseIndex:=0 to High(Names) do begin
              for I:=0 to Cols.Count-1 do begin Cols[I].HasFilter:=False; Cols[I].FilterText:=''; end;
              G:=nil; PG:=nil;
              case CaseIndex of
                0: Column('ID','>'+IntToStr(Rows div 2));
                1: Column('L','>9007199254740992');
                2: Column('B','..'+Decimal(Rows div 4,True)+'|'+Decimal(Rows div 2,True));
                3: Column('D','>'+Decimal(Rows div 2));
                4: Column('D','..'+Decimal(Rows div 4)+'|'+Decimal(Rows div 2));
                5: begin Column('ID','>'+IntToStr(Rows div 4)); Column('D','<='+Decimal(Rows div 2)); end;
                6: begin
                  SetLength(G,2); SetLength(G[0],1); SetLength(G[1],1);
                  G[0][0].FieldName:='ID'; G[0][0].FilterText:='<='+IntToStr(Rows div 4);
                  G[1][0].FieldName:='D'; G[1][0].FilterText:='>'+Decimal(Rows div 2);
                  SetLength(PG,2); SetLength(PG[0],1); SetLength(PG[1],1);
                  PG[0][0].FieldName:=G[0][0].FieldName; PG[0][0].FilterText:=G[0][0].FilterText;
                  PG[1][0].FieldName:=G[1][0].FieldName; PG[1][0].FilterText:=G[1][0].FilterText;
                end;
                7: Column('H','>12345678901234567890.12345678');
              end;
              Builder.Clear; AcceptedCount:=0;
              for I:=1 to Rows do if Selected(I) then begin Builder.Append(I).Append(','); Inc(AcceptedCount); end;
              Expected:=Builder.ToString;
              for Evaluator:=0 to High(Evaluators) do begin
                Current:=nil; Proto:=nil;
                TVittixDBGridDiagnostics.Enabled:=Diag;
                try
                  if Evaluator<2 then begin
                    Current:=TCurrentFilter.Create(Data,Cols);
                    if Evaluator=1 then Current.NumericMode:=Vittix.DBGrid.Filter.Engine.vfnExact;
                    if Length(G)>0 then Current.SetFilterGroups(G);
                    Current.Active:=True;
                  end else begin
                    Proto:=TPrototypeFilter.Create(Data,Cols);
                    Proto.NumericMode:=B9.FilterPrototype.vfnExact;
                    case Evaluator of
                      2: Proto.PrototypeMode:=1;
                      3: Proto.PrototypeMode:=2;
                      5: Proto.PrototypeMode:=3;
                      6: Proto.PrototypeMode:=4;
                    end;
                    if Length(PG)>0 then Proto.SetFilterGroups(PG);
                    Proto.Active:=True;
                  end;
                  BeforeComparisons:=0; BeforeConversions:=0; BeforeFallbacks:=0;
                  if Proto<>nil then begin BeforeComparisons:=Proto.Comparisons;
                    BeforeConversions:=Proto.Conversions; BeforeFallbacks:=Proto.Fallbacks; end;
                  TVittixDBGridDiagnostics.Reset;
                  BeforeHeap:=GetHeapStatus.TotalAllocated;
                  Stats:=TBenchRunner.Measure(2,5,procedure
                    begin
                      if Current<>nil then Current.ApplyFilter else Proto.ApplyFilter;
                      Data.First; while not Data.Eof do Data.Next;
                    end);
                  Obj:=TJSONObject.Create;
                  Obj.AddPair('category','performance'); Obj.AddPair('dataset',Data.ClassName);
                  Obj.AddPair('rows',TJSONNumber.Create(Rows)); Obj.AddPair('case',Names[CaseIndex]);
                  Obj.AddPair('evaluator',Evaluators[Evaluator]); Obj.AddPair('diagnostics',TJSONBool.Create(Diag));
                  Obj.AddPair('warmup',TJSONNumber.Create(2)); Obj.AddPair('samples',TJSONNumber.Create(5));
                  Obj.AddPair('minUs',TJSONNumber.Create(Stats.MinMicros)); Obj.AddPair('medianUs',TJSONNumber.Create(Stats.MedianMicros));
                  Obj.AddPair('maxUs',TJSONNumber.Create(Stats.MaxMicros)); Obj.AddPair('p95Us',TJSONNull.Create);
                  Obj.AddPair('retainedHeapDelta',TJSONNumber.Create(Int64(GetHeapStatus.TotalAllocated)-Int64(BeforeHeap)));
                  Obj.AddPair('exactComparisons',TJSONNumber.Create(TVittixDBGridDiagnostics.Counter[vdcFilterExactComparisons]));
                  Obj.AddPair('conditionCompiles',TJSONNumber.Create(TVittixDBGridDiagnostics.Counter[vdcFilterConditionCompiles]));
                  if Proto<>nil then begin
                    Obj.AddPair('valueConversions',TJSONNumber.Create(Proto.Conversions-BeforeConversions));
                    Obj.AddPair('guardedFallbacks',TJSONNumber.Create(Proto.Fallbacks-BeforeFallbacks));
                    Obj.AddPair('prototypeComparisons',TJSONNumber.Create(Proto.Comparisons-BeforeComparisons));
                  end else begin Obj.AddPair('valueConversions',TJSONNull.Create); Obj.AddPair('guardedFallbacks',TJSONNull.Create); end;
                  Obj.AddPair('expectedAccepted',TJSONNumber.Create(AcceptedCount));
                  Actual:=RecordIDs(Data);
                  if Actual=Expected then Obj.AddPair('verdict','PASS')
                  else if Evaluator=0 then Obj.AddPair('verdict','LEGACY WRONG IDENTITIES')
                  else begin Obj.AddPair('verdict','FAIL'); Inc(Failures); end;
                  Obj.AddPair('actualAccepted',TJSONNumber.Create(Length(Actual)-Length(StringReplace(Actual,',','',[rfReplaceAll]))));
                  Events.AddElement(Obj);
                finally Proto.Free; Current.Free; end;
              end;
            end;
          Writeln('Measured ',Data.ClassName,' ',Rows,' rows, diagnostics off/on.');
        finally Cols.Free; Data.Free; end;
      end;
  finally Builder.Free; TVittixDBGridDiagnostics.Enabled:=False; end;
end;
end.
