unit Vittix.Tests.FilterFastPaths;
interface
uses
  System.SysUtils, System.Classes, System.Variants, System.TypInfo,
  Data.DB, Data.FmtBcd, Datasnap.DBClient, FireDAC.Comp.Client, FireDAC.Comp.DataSet,
  DUnitX.TestFramework, Vittix.DBGrid.ColumnInfo, Vittix.DBGrid.Filter.Engine,
  Vittix.DBGrid.Diagnostics, Vittix.Tests.FilterReference;
type
  [TestFixture]
  TFilterFastPathTests = class
  private
    FTextCalls: Integer;
    FAppCalls: Integer;
    procedure CustomText(Sender:TField; var Text:string; DisplayText:Boolean);
    procedure AppFilter(DataSet:TDataSet; var Accept:Boolean);
    procedure Calculate(DataSet:TDataSet);
    function MakeData(const Kind:string; FieldType:TFieldType):TDataSet;
    function Evaluate(DataSet:TDataSet; const Text:string; Reference:Boolean):string;
  public
    [TestCase('CDS Integer','clientdataset,ftInteger')]
    [TestCase('FD Integer','fdmemtable,ftInteger')]
    [TestCase('CDS SmallInt','clientdataset,ftSmallint')]
    [TestCase('FD SmallInt','fdmemtable,ftSmallint')]
    [TestCase('CDS LargeInt','clientdataset,ftLargeint')]
    [TestCase('FD LargeInt','fdmemtable,ftLargeint')]
    [TestCase('CDS Currency','clientdataset,ftCurrency')]
    [TestCase('FD Currency','fdmemtable,ftCurrency')]
    [TestCase('CDS BCD','clientdataset,ftBCD')]
    [TestCase('FD BCD','fdmemtable,ftBCD')]
    [TestCase('CDS FMTBCD','clientdataset,ftFMTBcd')]
    [TestCase('FD FMTBCD','fdmemtable,ftFMTBcd')]
    [TestCase('CDS Float','clientdataset,ftFloat')]
    [TestCase('FD Float','fdmemtable,ftFloat')]
    [TestCase('CDS Date','clientdataset,ftDate')]
    [TestCase('FD Date','fdmemtable,ftDate')]
    [TestCase('CDS Time','clientdataset,ftTime')]
    [TestCase('FD Time','fdmemtable,ftTime')]
    [TestCase('CDS DateTime','clientdataset,ftDateTime')]
    [TestCase('FD DateTime','fdmemtable,ftDateTime')]
    [TestCase('CDS Boolean','clientdataset,ftBoolean')]
    [TestCase('FD Boolean','fdmemtable,ftBoolean')]
    [TestCase('CDS Unicode','clientdataset,ftWideString')]
    [TestCase('FD Unicode','fdmemtable,ftWideString')]
    procedure DifferentialOperators(const Kind, TypeName:string);
    [Test] procedure IntegerBoundariesAndOperationCounts;
    [Test] procedure DisplayHooksAndFormatsStayOnFallback;
    [Test] procedure ReopenRebuildsBeforeDereferencingFreedFields;
    [Test] procedure DirectColumnNameAndItemChangesRebuild;
    [Test] procedure LocaleChangesRecompileOperands;
    [Test] procedure ApplicationHandlerIsPreserved;
    [Test] procedure NativeNumericRelationsUseExactComparisons;
    [Test] procedure CompoundIdentityParity;
    [TestCase('Calculated','calculated')]
    [TestCase('InternalCalculated','internalcalc')]
    [TestCase('Lookup','lookup')]
    procedure DerivedFieldsStayOnFallback(const Kind:string);
    [Test] procedure LiveHandlerAndFormatChanges;
    [Test] procedure InactiveResetRebuildsOnReopen;
    [Test] procedure DeterministicRandomIntegerIdentities;
    [TestCase('Column','column')]
    [TestCase('Group','group')]
    [TestCase('Global','global')]
    procedure PersistentFieldRenameUsesCurrentBinding(const Kind:string);
  end;
implementation
function TFilterFastPathTests.MakeData(const Kind:string; FieldType:TFieldType):TDataSet;
var D:TClientDataSet; M:TFDMemTable; I:Integer; F: TFieldDef;
  const Numbers:array[0..6] of string=('-2.0001','0','0.0001','1.2345','1.2346','2','999.9999');
begin
  D:=TClientDataSet.Create(nil);
  try
    D.FieldDefs.Add('ID',ftInteger);
    F:=D.FieldDefs.AddFieldDef; F.Name:='V'; F.DataType:=FieldType;
    if FieldType=ftWideString then F.Size:=100;
    if FieldType in [ftBCD,ftFMTBcd] then begin F.Precision:=24; F.Size:=8; if FieldType=ftBCD then begin F.Precision:=18; F.Size:=4; end; end;
    D.CreateDataSet;
    for I:=0 to 7 do
    begin
      D.Append; D.FieldByName('ID').AsInteger:=I;
      if I=0 then D.FieldByName('V').Clear
      else case FieldType of
        ftSmallint,ftInteger: D.FieldByName('V').AsInteger:=I-4;
        ftLargeint: D.FieldByName('V').AsLargeInt:=Int64(9007199254740992)+I-4;
        ftCurrency: D.FieldByName('V').AsCurrency:=StrToCurr(Numbers[I-1],TFormatSettings.Invariant);
        ftBCD,ftFMTBcd: if (FieldType=ftFMTBcd) and (I in [4,5]) then
          D.FieldByName('V').AsBCD:=StrToBcd('1.2345678'+IntToStr(I-3),TFormatSettings.Invariant)
          else D.FieldByName('V').AsBCD:=StrToBcd(Numbers[I-1],TFormatSettings.Invariant);
        ftFloat: D.FieldByName('V').AsFloat:=(I-4)/4;
        ftDate: D.FieldByName('V').AsDateTime:=EncodeDate(2024,1,I);
        ftTime: D.FieldByName('V').AsDateTime:=EncodeTime(I,0,0,0);
        ftDateTime: D.FieldByName('V').AsDateTime:=EncodeDate(2024,1,I)+EncodeTime(I,0,0,0);
        ftBoolean: D.FieldByName('V').AsBoolean:=Odd(I);
        ftWideString: if I=1 then D.FieldByName('V').AsString:='' else D.FieldByName('V').AsString:='  Gujarati ગુજરાતી Ω '+IntToStr(I)+'  ';
      end;
      D.Post;
    end;
    if Kind='fdmemtable' then
    begin
      M:=TFDMemTable.Create(nil);
      try M.CopyDataSet(D,[coStructure,coRestart,coAppend]); except M.Free; raise; end;
      Result:=M; D.Free;
    end else Result:=D;
  except D.Free; raise; end;
end;

function TFilterFastPathTests.Evaluate(DataSet:TDataSet; const Text:string; Reference:Boolean):string;
var Cols:TVittixDBGridColumns; E:Vittix.DBGrid.Filter.Engine.TVittixDBGridFilterEngine;
  R:Vittix.Tests.FilterReference.TVittixDBGridFilterEngine;
  Accept:Boolean;
begin
  E:=nil; R:=nil; Cols:=TVittixDBGridColumns.Create(nil);
  try
    with Cols.Add do begin FieldName:='V'; HasFilter:=True; FilterText:=Text; end;
    if Reference then begin R:=Vittix.Tests.FilterReference.TVittixDBGridFilterEngine.Create(DataSet,Cols); R.Active:=True; end
    else begin E:=Vittix.DBGrid.Filter.Engine.TVittixDBGridFilterEngine.Create(DataSet,Cols); E.Active:=True; end;
    DataSet.Filtered:=False; DataSet.First; Result:='';
    while not DataSet.Eof do
    begin
      if Reference then Accept:=R.AcceptCurrentRecord else Accept:=E.AcceptCurrentRecord;
      if Accept then Result:=Result+IntToStr(DataSet.FieldByName('ID').AsInteger)+',';
      DataSet.Next;
    end;
  finally E.Free; R.Free; Cols.Free; end;
end;

procedure TFilterFastPathTests.DifferentialOperators(const Kind,TypeName:string);
const Inputs:array[0..21] of string=('>0','>=0','<0','<=0','..-1|2','!..-1|2',
  '=0','<>0','0','^0','$0','!0','null','!null','empty','!empty','>=nonsense',
  '..bad|range','=True','<>True','^Gujarati','=9007199254740993');
var D,R:TDataSet; Text,DateText:string; F:TFieldType;
begin
  F:=TFieldType(GetEnumValue(TypeInfo(TFieldType),TypeName)); D:=MakeData(Kind,F); R:=MakeData(Kind,F);
  try
    for Text in Inputs do
      if (F in [ftSmallint,ftInteger,ftLargeint,ftBCD,ftFMTBcd]) and
        ((Text='>=nonsense') or (Text='..bad|range')) then
        Assert.WillRaise(procedure begin Evaluate(D,Text,False) end,
          EVittixExactFilterError)
      else
        Assert.AreEqual(Evaluate(R,Text,True),Evaluate(D,Text,False),Kind+' '+TypeName+' '+Text);
    if F in [ftDate,ftTime,ftDateTime] then
    begin
      if F=ftTime then DateText:=TimeToStr(EncodeTime(3,0,0,0)) else DateText:=DateToStr(EncodeDate(2024,1,3));
      for Text in ['=','<>','>=','<=','>','<'] do Assert.AreEqual(Evaluate(R,Text+DateText,True),Evaluate(D,Text+DateText,False));
    end;
  finally D.Free; R.Free; end;
end;

procedure TFilterFastPathTests.IntegerBoundariesAndOperationCounts;
var D:TDataSet; I:Integer;
const V:array[0..3] of Integer=(Low(Integer),-1,0,High(Integer));
begin
  D:=MakeData('clientdataset',ftInteger);
  try
    TClientDataSet(D).EmptyDataSet;
    for I:=0 to High(V) do begin D.Append; D.FieldByName('ID').AsInteger:=I; D.FieldByName('V').AsInteger:=V[I]; D.Post; end;
    TVittixDBGridDiagnostics.Enabled:=True; TVittixDBGridDiagnostics.Reset;
    Assert.AreEqual('2,3,',Evaluate(D,'>=0',False));
    Assert.IsTrue(TVittixDBGridDiagnostics.Counter[vdcFilterTypedEvaluations]>0);
    Assert.AreEqual(Int64(0),TVittixDBGridDiagnostics.Counter[vdcFilterDisplayReads]);
    Assert.AreEqual(Int64(1),TVittixDBGridDiagnostics.Counter[vdcFilterConditionCompiles]);
  finally TVittixDBGridDiagnostics.Enabled:=False; D.Free; end;
end;

procedure TFilterFastPathTests.CustomText(Sender:TField; var Text:string; DisplayText:Boolean);
begin Inc(FTextCalls); Text:='custom '+IntToStr(Sender.DataSet.FieldByName('ID').AsInteger); end;
procedure TFilterFastPathTests.AppFilter(DataSet:TDataSet; var Accept:Boolean);
begin Inc(FAppCalls); Accept:=Odd(DataSet.FieldByName('ID').AsInteger); end;

procedure TFilterFastPathTests.DisplayHooksAndFormatsStayOnFallback;
var D,R:TDataSet;
begin
  D:=MakeData('clientdataset',ftFloat); R:=MakeData('clientdataset',ftFloat);
  try
    D.FieldByName('V').OnGetText:=CustomText; R.FieldByName('V').OnGetText:=CustomText;
    FTextCalls:=0; TVittixDBGridDiagnostics.Enabled:=True; TVittixDBGridDiagnostics.Reset;
    Assert.AreEqual(Evaluate(R,'>=0',True),Evaluate(D,'>=0',False));
    Assert.IsTrue(FTextCalls>0); Assert.AreEqual(Int64(0),TVittixDBGridDiagnostics.Counter[vdcFilterTypedEvaluations]);
    D.FieldByName('V').OnGetText:=nil; R.FieldByName('V').OnGetText:=nil;
    TNumericField(D.FieldByName('V')).DisplayFormat:='0.0000'; TNumericField(R.FieldByName('V')).DisplayFormat:='0.0000';
    Assert.AreEqual(Evaluate(R,'=0.0000',True),Evaluate(D,'=0.0000',False));
  finally TVittixDBGridDiagnostics.Enabled:=False; D.Free; R.Free; end;
end;

procedure TFilterFastPathTests.ReopenRebuildsBeforeDereferencingFreedFields;
var D:TClientDataSet; C:TVittixDBGridColumns; E:Vittix.DBGrid.Filter.Engine.TVittixDBGridFilterEngine; Packet:OleVariant;
begin
  D:=TClientDataSet(MakeData('clientdataset',ftInteger)); C:=TVittixDBGridColumns.Create(nil); E:=nil;
  try
    with C.Add do begin FieldName:='V'; HasFilter:=True; FilterText:='>=0'; end;
    E:=Vittix.DBGrid.Filter.Engine.TVittixDBGridFilterEngine.Create(D,C); E.Active:=True;
    D.Filtered:=False; Packet:=D.Data; D.Close; D.Data:=Packet; D.Filtered:=False;
    D.First; while not D.Eof do begin Assert.AreEqual((not D.FieldByName('V').IsNull) and (D.FieldByName('V').AsInteger>=0),E.AcceptCurrentRecord); D.Next; end;
  finally E.Free; C.Free; D.Free; end;
end;

procedure TFilterFastPathTests.DirectColumnNameAndItemChangesRebuild;
var D:TDataSet; C:TVittixDBGridColumns; E:Vittix.DBGrid.Filter.Engine.TVittixDBGridFilterEngine;
begin
  D:=MakeData('clientdataset',ftInteger); C:=TVittixDBGridColumns.Create(nil); E:=nil;
  try
    with C.Add do begin FieldName:='V'; HasFilter:=True; FilterText:='>=4'; end;
    E:=Vittix.DBGrid.Filter.Engine.TVittixDBGridFilterEngine.Create(D,C); E.Active:=True; D.Filtered:=False;
    C[0].FieldName:='ID'; D.First; Assert.IsFalse(E.AcceptCurrentRecord);
    D.Last; Assert.IsTrue(E.AcceptCurrentRecord);
    C.Clear; with C.Add do begin FieldName:='V'; HasFilter:=True; FilterText:='<0'; end;
    Assert.IsFalse(E.AcceptCurrentRecord); D.First; D.Next; Assert.IsTrue(E.AcceptCurrentRecord);
  finally E.Free; C.Free; D.Free; end;
end;

procedure TFilterFastPathTests.LocaleChangesRecompileOperands;
const DateFormats:array[0..2] of string=('dd/MM/yyyy','MM/dd/yyyy','yyyy-MM-dd');
var Saved:TFormatSettings; D:TDataSet; C:TVittixDBGridColumns; E:Vittix.DBGrid.Filter.Engine.TVittixDBGridFilterEngine; I:Integer; Expected:string;
begin
  Saved:=FormatSettings;
  try
    for I:=0 to 2 do
    begin
      FormatSettings.ShortDateFormat:=DateFormats[I]; if I=2 then FormatSettings.DateSeparator:='-' else FormatSettings.DateSeparator:='/';
      D:=MakeData('clientdataset',ftDate);
      try Assert.AreEqual('3,',Evaluate(D,'='+DateToStr(EncodeDate(2024,1,3)),False)); finally D.Free; end;
    end;
    FormatSettings.DecimalSeparator:=','; FormatSettings.ThousandSeparator:='.';
    D:=MakeData('clientdataset',ftFloat); C:=TVittixDBGridColumns.Create(nil); E:=nil;
    try
      with C.Add do begin FieldName:='V'; HasFilter:=True; FilterText:='>=0,5'; end;
      E:=Vittix.DBGrid.Filter.Engine.TVittixDBGridFilterEngine.Create(D,C); E.Active:=True; D.Filtered:=False;
      D.Last; Assert.IsTrue(E.AcceptCurrentRecord);
      FormatSettings.DecimalSeparator:='.'; FormatSettings.ThousandSeparator:=',';
      Assert.IsFalse(E.AcceptCurrentRecord); // operand is now 5 after supported grouping cleanup
      Expected:=Evaluate(D,'>=0,5',True); Assert.AreEqual('',Expected);
    finally E.Free; C.Free; D.Free; end;
  finally FormatSettings:=Saved; end;
end;

procedure TFilterFastPathTests.ApplicationHandlerIsPreserved;
var D:TDataSet; C:TVittixDBGridColumns; E:Vittix.DBGrid.Filter.Engine.TVittixDBGridFilterEngine; IDs:string; Handler:TFilterRecordEvent;
begin
  D:=MakeData('clientdataset',ftInteger); C:=TVittixDBGridColumns.Create(nil); E:=nil;
  try
    D.OnFilterRecord:=AppFilter; Handler:=D.OnFilterRecord; FAppCalls:=0;
    with C.Add do begin FieldName:='V'; HasFilter:=True; FilterText:='>=0'; end;
    E:=Vittix.DBGrid.Filter.Engine.TVittixDBGridFilterEngine.Create(D,C); E.Active:=True;
    D.First; IDs:=''; while not D.Eof do begin IDs:=IDs+IntToStr(D.FieldByName('ID').AsInteger)+','; D.Next; end;
    Assert.AreEqual('5,7,',IDs); Assert.IsTrue(FAppCalls>0); E.Active:=False;
    Assert.AreEqual(TMethod(Handler).Code,TMethod(D.OnFilterRecord).Code);
  finally E.Free; C.Free; D.Free; end;
end;

procedure TFilterFastPathTests.NativeNumericRelationsUseExactComparisons;
var F:TFieldType; D,R:TDataSet;
begin
  for F in [ftLargeint,ftCurrency,ftBCD,ftFMTBcd] do
  begin
    D:=MakeData('clientdataset',F); R:=MakeData('clientdataset',F);
    try
      TVittixDBGridDiagnostics.Enabled:=True; TVittixDBGridDiagnostics.Reset;
      Assert.AreEqual(Evaluate(R,'>=1',True),Evaluate(D,'>=1',False));
      if F=ftCurrency then
      begin
        Assert.AreEqual(Int64(0),TVittixDBGridDiagnostics.Counter[vdcFilterExactComparisons]);
        Assert.IsTrue(TVittixDBGridDiagnostics.Counter[vdcFilterLegacyNumericElisions]>0);
      end
      else
      begin
        Assert.IsTrue(TVittixDBGridDiagnostics.Counter[vdcFilterExactComparisons]>0);
        Assert.AreEqual(Int64(0),TVittixDBGridDiagnostics.Counter[vdcFilterApproximateComparisons]);
      end;
    finally TVittixDBGridDiagnostics.Enabled:=False; D.Free; R.Free; end;
  end;
end;

procedure TFilterFastPathTests.CompoundIdentityParity;
var D:TDataSet; C:TVittixDBGridColumns; E:Vittix.DBGrid.Filter.Engine.TVittixDBGridFilterEngine; G:Vittix.DBGrid.Filter.Engine.TVittixFilterConditionGroups; IDs:string;
begin
  D:=MakeData('fdmemtable',ftInteger); C:=TVittixDBGridColumns.Create(nil); E:=nil;
  try
    with C.Add do FieldName:='V'; with C.Add do FieldName:='ID';
    SetLength(G,2); SetLength(G[0],2); SetLength(G[1],1);
    G[0][0].FieldName:='V'; G[0][0].FilterText:='>=0'; G[0][1].FieldName:='ID'; G[0][1].FilterText:='<=5';
    G[1][0].FieldName:='ID'; G[1][0].FilterText:='=7';
    E:=Vittix.DBGrid.Filter.Engine.TVittixDBGridFilterEngine.Create(D,C); E.SetFilterGroups(G); E.Active:=True;
    IDs:=''; D.First; while not D.Eof do begin IDs:=IDs+IntToStr(D.FieldByName('ID').AsInteger)+','; D.Next; end;
    Assert.AreEqual('4,5,7,',IDs);
  finally E.Free; C.Free; D.Free; end;
end;
procedure TFilterFastPathTests.Calculate(DataSet:TDataSet);
begin DataSet.FieldByName('V').AsInteger:=DataSet.FieldByName('ID').AsInteger*2; end;

procedure TFilterFastPathTests.DerivedFieldsStayOnFallback(const Kind:string);
var D,Lookup:TClientDataSet; F:TField; I:Integer;
begin
  D:=TClientDataSet.Create(nil); Lookup:=nil;
  try
    D.FieldDefs.Add('ID',ftInteger);
    F:=TIntegerField.Create(D); F.FieldName:='ID'; F.DataSet:=D;
    if Kind='lookup' then
    begin
      Lookup:=TClientDataSet.Create(nil); Lookup.FieldDefs.Add('K',ftInteger); Lookup.FieldDefs.Add('Title',ftWideString,50); Lookup.CreateDataSet;
      for I:=0 to 4 do begin Lookup.AppendRecord([I,'Title'+IntToStr(I)]); end;
      F:=TWideStringField.Create(D); F.FieldName:='V'; F.FieldKind:=fkLookup;
      F.KeyFields:='ID'; F.LookupDataSet:=Lookup; F.LookupKeyFields:='K'; F.LookupResultField:='Title'; F.DataSet:=D;
    end else
    begin
      F:=TIntegerField.Create(D); F.FieldName:='V';
      if Kind='internalcalc' then
      begin
        F.FieldKind:=fkInternalCalc;
      end else F.FieldKind:=fkCalculated;
      F.DataSet:=D; D.OnCalcFields:=Calculate;
    end;
    D.CreateDataSet;
    for I:=0 to 4 do begin D.Append; D.FieldByName('ID').AsInteger:=I; D.Post; end;
    TVittixDBGridDiagnostics.Enabled:=True; TVittixDBGridDiagnostics.Reset;
    if Kind='lookup' then Assert.AreEqual('4,',Evaluate(D,'=Title4',False))
    else Assert.AreEqual('2,3,4,',Evaluate(D,'>=4',False));
    Assert.AreEqual(Int64(0),TVittixDBGridDiagnostics.Counter[vdcFilterTypedEvaluations]);
    Assert.IsTrue(TVittixDBGridDiagnostics.Counter[vdcFilterFallbackEvaluations]>0);
  finally TVittixDBGridDiagnostics.Enabled:=False; D.Free; Lookup.Free; end;
end;

procedure TFilterFastPathTests.LiveHandlerAndFormatChanges;
var D:TDataSet; C:TVittixDBGridColumns; E:Vittix.DBGrid.Filter.Engine.TVittixDBGridFilterEngine;
begin
  D:=MakeData('clientdataset',ftInteger); C:=TVittixDBGridColumns.Create(nil); E:=nil;
  try
    with C.Add do begin FieldName:='V'; HasFilter:=True; FilterText:='>=0'; end;
    E:=Vittix.DBGrid.Filter.Engine.TVittixDBGridFilterEngine.Create(D,C); E.Active:=True; D.Filtered:=False; D.Last;
    D.FieldByName('V').OnGetText:=CustomText; FTextCalls:=0;
    Assert.IsTrue(E.AcceptCurrentRecord); Assert.IsTrue(FTextCalls>0);
    D.FieldByName('V').OnGetText:=nil; TNumericField(D.FieldByName('V')).DisplayFormat:='0.000';
    TVittixDBGridDiagnostics.Enabled:=True; TVittixDBGridDiagnostics.Reset;
    Assert.IsTrue(E.AcceptCurrentRecord); Assert.AreEqual(Int64(0),TVittixDBGridDiagnostics.Counter[vdcFilterTypedEvaluations]);
    TNumericField(D.FieldByName('V')).DisplayFormat:=''; TVittixDBGridDiagnostics.Reset;
    Assert.IsTrue(E.AcceptCurrentRecord); Assert.AreEqual(Int64(1),TVittixDBGridDiagnostics.Counter[vdcFilterTypedEvaluations]);
  finally TVittixDBGridDiagnostics.Enabled:=False; E.Free; C.Free; D.Free; end;
end;

procedure TFilterFastPathTests.DeterministicRandomIntegerIdentities;
const Prefixes:array[0..5] of string=('>','>=','<','<=','=','<>');
var D,R:TClientDataSet; Seed:Cardinal; I,J,K,Needle,Value:Integer; Text,Expected:string; Accept:Boolean;
begin
  D:=TClientDataSet(MakeData('clientdataset',ftInteger)); R:=nil;
  try
    D.EmptyDataSet; Seed:=12345;
    for I:=0 to 127 do begin Seed:=Cardinal((UInt64(Seed)*1664525+1013904223) and $FFFFFFFF); D.AppendRecord([I,Integer(Seed mod 2001)-1000]); end;
    R:=TClientDataSet.Create(nil); R.Data:=D.Data;
    for K:=0 to 15 do
    begin
      Seed:=Cardinal((UInt64(Seed)*1664525+1013904223) and $FFFFFFFF); Needle:=Integer(Seed mod 2001)-1000;
      for J:=0 to High(Prefixes) do
      begin
        Text:=Prefixes[J]+IntToStr(Needle); Expected:=''; D.First;
        while not D.Eof do
        begin
          Value:=D.FieldByName('V').AsInteger;
          case J of 0:Accept:=Value>Needle; 1:Accept:=Value>=Needle; 2:Accept:=Value<Needle; 3:Accept:=Value<=Needle; 4:Accept:=Value=Needle; else Accept:=Value<>Needle; end;
          if Accept then Expected:=Expected+IntToStr(D.FieldByName('ID').AsInteger)+',';
          D.Next;
        end;
        Assert.AreEqual(Expected,Evaluate(R,Text,True)); Assert.AreEqual(Expected,Evaluate(D,Text,False));
      end;
    end;
  finally R.Free; D.Free; end;
end;

procedure TFilterFastPathTests.PersistentFieldRenameUsesCurrentBinding(const Kind:string);
var D:TClientDataSet; C:TVittixDBGridColumns; E:Vittix.DBGrid.Filter.Engine.TVittixDBGridFilterEngine;
  F:TIntegerField; G:Vittix.DBGrid.Filter.Engine.TVittixFilterConditionGroups; BeforeApply:Boolean;
begin
  D:=TClientDataSet.Create(nil); C:=TVittixDBGridColumns.Create(nil); E:=nil;
  try
    D.FieldDefs.Add('V',ftInteger); F:=TIntegerField.Create(D); F.FieldName:='V'; F.DataSet:=D;
    D.CreateDataSet; D.AppendRecord([100]);
    with C.Add do begin FieldName:='V'; HasFilter:=Kind='column'; FilterText:='>50'; end;
    E:=Vittix.DBGrid.Filter.Engine.TVittixDBGridFilterEngine.Create(D,C);
    if Kind='group' then begin SetLength(G,1); SetLength(G[0],1); G[0][0].FieldName:='V'; G[0][0].FilterText:='>50'; E.SetFilterGroups(G); end;
    if Kind='global' then E.GlobalSearchText:='no-match';
    E.Active:=True; D.Filtered:=False; D.Close;
    F.FieldName:='W'; D.FieldDefs.Find('V').Name:='W'; D.CreateDataSet; D.AppendRecord([1]); D.First;
    BeforeApply:=E.AcceptCurrentRecord;
    E.ApplyFilter; D.Filtered:=False; D.First;
    Assert.AreEqual(E.AcceptCurrentRecord,BeforeApply,'a persistent rename must not retain the previous field binding');
  finally E.Free; C.Free; D.Free; end;
end;

procedure TFilterFastPathTests.InactiveResetRebuildsOnReopen;
var D:TClientDataSet; C:TVittixDBGridColumns; E:Vittix.DBGrid.Filter.Engine.TVittixDBGridFilterEngine; F:TIntegerField;
begin
  D:=TClientDataSet.Create(nil); C:=TVittixDBGridColumns.Create(nil); E:=nil;
  try
    D.FieldDefs.Add('V',ftInteger); F:=TIntegerField.Create(D); F.FieldName:='V'; F.DataSet:=D;
    D.CreateDataSet; D.AppendRecord([100]);
    with C.Add do begin FieldName:='V'; HasFilter:=True; FilterText:='>50'; end;
    E:=Vittix.DBGrid.Filter.Engine.TVittixDBGridFilterEngine.Create(D,C); E.Active:=True;
    D.Filtered:=False; D.Close; E.ResetFieldCache; D.CreateDataSet; D.AppendRecord([1]); D.First;
    Assert.IsFalse(E.AcceptCurrentRecord,'reset while closed must rebuild before evaluating');
  finally E.Free; C.Free; D.Free; end;
end;

initialization
  TDUnitX.RegisterTestFixture(TFilterFastPathTests);
end.
