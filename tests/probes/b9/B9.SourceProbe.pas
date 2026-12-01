unit B9.SourceProbe;
interface
procedure RunSourceProbes;
implementation
uses System.SysUtils,System.Variants,Data.DB,Data.FmtBcd,Datasnap.DBClient,
  FireDAC.Comp.Client,B9.Evidence,Vittix.DBGrid.Exact.Aggregation,
  Vittix.DBGrid.ColumnInfo,B9.FilterPrototype;
type
  TDerivedObserver=class
    LabelText:string;
    Kind:Integer;
    Inside:Boolean;
    procedure Calculate(Data:TDataSet);
    procedure Filter(Data:TDataSet; var Accept:Boolean);
  end;
  TVolatileBcdField=class(TFMTBCDField)
  public
    Reads:Integer;
    Volatile:Boolean;
    FailureKind:Integer;
    function GetAsBCD:TBcd; override;
  end;
procedure TDerivedObserver.Calculate(Data:TDataSet);
begin
  Data.FieldByName('V').AsLargeInt:=Int64(9007199254740992)+Data.FieldByName('ID').AsInteger;
end;
procedure TDerivedObserver.Filter(Data:TDataSet; var Accept:Boolean);
var Expected,Actual:string;
begin
  Accept:=True;
  if Inside then begin Observe('derived',LabelText,'non-reentrant','reentered','UNSUPPORTED'); Exit; end;
  Inside:=True;
  try
    Expected:=IntToStr(Int64(9007199254740992)+Data.FieldByName('ID').AsInteger);
    if (Kind=2) and (Data.FieldByName('ID').AsInteger=10) then Expected:='NULL';
    if Data.FieldByName('V').IsNull then Actual:='NULL'
    else Actual:=IntToStr(Data.FieldByName('V').AsLargeInt);
    if Expected=Actual then Observe('derived',LabelText+' ID='+Data.FieldByName('ID').AsString,
      Expected,Actual,'consistent in this fixture')
    else Observe('derived',LabelText+' ID='+Data.FieldByName('ID').AsString,
      Expected,Actual,'unavailable or inconsistent during dsFilter');
  finally Inside:=False; end;
end;
function TVolatileBcdField.GetAsBCD:TBcd;
begin
  Result:=inherited GetAsBCD;
  if Volatile then begin Inc(Reads); Result:=B('1.'+Format('%.8d',[Reads])); end;
  case FailureKind of
    1: Result.SignSpecialPlaces:=Result.SignSpecialPlaces or $40;
    2: Result.Precision:=64;
    3: Result.SignSpecialPlaces:=(Result.SignSpecialPlaces and $C0) or 29;
    4: Result.Fraction[0]:=$F0;
  end;
end;
procedure DerivedCase(Memory:Boolean; Kind:Integer);
var Data,Lookup:TDataSet; Field:TField; Observer:TDerivedObserver; I:Integer;
begin
  Data:=nil; Lookup:=nil; Observer:=TDerivedObserver.Create;
  try
    Lookup:=MakeData(False,ftLargeint,['9007199254740993','9007199254740994']);
    if Memory then Data:=TFDMemTable.Create(nil) else Data:=TClientDataSet.Create(nil);
    Observer.LabelText:=Data.ClassName+' kind='+IntToStr(Kind);
    Observer.Kind:=Kind;
    Field:=TIntegerField.Create(Data); Field.FieldName:='ID'; Field.DataSet:=Data;
    Field:=TLargeintField.Create(Data); Field.FieldName:='V';
    case Kind of
      0: Field.FieldKind:=fkCalculated;
      1: Field.FieldKind:=fkInternalCalc;
      2: begin
        Field.FieldKind:=fkLookup; Field.KeyFields:='ID'; Field.LookupDataSet:=Lookup;
        Field.LookupKeyFields:='ID'; Field.LookupResultField:='V';
      end;
    end;
    Field.DataSet:=Data;
    if Kind<>2 then Data.OnCalcFields:=Observer.Calculate;
    if Memory then TFDMemTable(Data).CreateDataSet else TClientDataSet(Data).CreateDataSet;
    for I:=1 to 2 do begin Data.Append; Data.FieldByName('ID').AsInteger:=I; Data.Post; end;
    Data.OnFilterRecord:=Observer.Filter; Data.Filtered:=True;
    Data.First; while not Data.Eof do Data.Next;
    Data.Filtered:=False;
    Data.First; Data.Edit; Data.FieldByName('ID').AsInteger:=10; Data.Post;
    Data.Filtered:=True; Data.First; while not Data.Eof do Data.Next;
    Data.Filtered:=False; Data.OnFilterRecord:=nil;
  except on E:Exception do Observe('derived',Observer.LabelText,'inspect source availability',
    E.ClassName+': '+E.Message,'unsupported fixture'); end;
  Data.Free; Lookup.Free; Observer.Free;
end;
procedure CurrencyCase(Memory:Boolean; Kind:TFieldType; const Input:string);
var Data:TDataSet; Field:TField; Native:TBcd; Actual,LabelText:string;
begin
  Data:=nil;
  try
    Data:=MakeData(Memory,Kind,[Input],4); Data.First; Field:=Data.FieldByName('V');
    LabelText:=Data.ClassName+' '+Field.ClassName+' input='+Input;
    try Actual:=CurrToStr(Field.AsCurrency,TFormatSettings.Invariant);
    except on E:Exception do Actual:=E.ClassName+': '+E.Message; end;
    if Actual=Input then Observe('currency-accessor',LabelText,Input,Actual,'round trip matches fixture only')
    else Observe('currency-accessor',LabelText,Input,Actual,'SOURCE/ACCESSOR LOSS');
    Observe('floating-accessor',LabelText,'approximate projection',
      FloatToStr(Field.AsFloat,TFormatSettings.Invariant),'not evidence of exactness');
    if TryGetFieldBcd(Field,Native) then begin
      Actual:=BcdToStr(Native,TFormatSettings.Invariant);
      if BcdCompare(B(Input),Native)=0 then Observe('native-source',LabelText,Input,Actual,'exact native round trip')
      else Observe('native-source',LabelText,Input,Actual,'SOURCE LOSS');
    end else Observe('native-source',LabelText,'validated native BCD',Field.ClassName,'unsupported native exact source');
  except on E:Exception do Observe('source-limit',IntToStr(Ord(Kind))+' '+Input,Input,
    E.ClassName+': '+E.Message,'unsupported source mapping'); end;
  Data.Free;
end;
procedure CustomCase;
var Data:TFDMemTable; ID:TIntegerField; V:TVolatileBcdField; First,Second:TBcd; P,S:Integer;
begin
  Data:=TFDMemTable.Create(nil);
  try
    ID:=TIntegerField.Create(Data); ID.FieldName:='ID'; ID.DataSet:=Data;
    V:=TVolatileBcdField.Create(Data); V.FieldName:='V'; V.Precision:=18; V.Size:=8; V.DataSet:=Data;
    Data.CreateDataSet; Data.AppendRecord([1,VarFMTBcdCreate(B('1.00000001'))]); Data.First;
    V.Volatile:=True; First:=V.AsBCD; Second:=V.AsBCD;
    Check('custom-source','both custom returns pass bounded validation','True',
      BoolToStr(TryValidateExactBcd(First,P,S) and TryValidateExactBcd(Second,P,S),True));
    Observe('custom-source','stored custom subclass without a stability contract','same value across reads',
      BcdToStr(First,TFormatSettings.Invariant)+' then '+BcdToStr(Second,TFormatSettings.Invariant),
      'source consistency cannot be proved from valid TBcd headers');
  finally Data.Free; end;
end;
procedure PrototypeSourceGuards;
var Data:TFDMemTable; ID:TIntegerField; V:TVolatileBcdField;
  Cols:TVittixDBGridColumns; Engine:TVittixDBGridFilterEngine;
  Mode,Failure:Integer; LabelText:string;
begin
  for Mode:=0 to 2 do for Failure:=1 to 4 do begin
    Data:=TFDMemTable.Create(nil); Cols:=TVittixDBGridColumns.Create(nil); Engine:=nil;
    try
      ID:=TIntegerField.Create(Data); ID.FieldName:='ID'; ID.DataSet:=Data;
      V:=TVolatileBcdField.Create(Data); V.FieldName:='V'; V.Precision:=18; V.Size:=8; V.DataSet:=Data;
      Data.CreateDataSet; Data.AppendRecord([1,VarFMTBcdCreate(B('1.00000001'))]); Data.First;
      with Cols.Add do begin FieldName:='V'; HasFilter:=True; FilterText:='>1'; end;
      Engine:=TVittixDBGridFilterEngine.Create(Data,Cols); Engine.NumericMode:=vfnExact; Engine.PrototypeMode:=Mode;
      V.FailureKind:=Failure; LabelText:='mode='+IntToStr(Mode)+' invalid='+IntToStr(Failure);
      try Engine.Active:=True; Observe('prototype-source-guard',LabelText,'reject invalid source','accepted','FAIL'); Inc(Failures);
      except on E:EVittixExactFilterError do Observe('prototype-source-guard',LabelText,'reject invalid source',E.Message,'PASS'); end;
      Check('prototype-source-guard',LabelText+' controls','False',BoolToStr(Data.ControlsDisabled,True));
      V.FailureKind:=0; Engine.Active:=True;
      Check('prototype-source-guard',LabelText+' recovery','1,',RecordIDs(Data));
    finally Engine.Free; Cols.Free; Data.Free; end;
  end;
end;
procedure RunSourceProbes;
var Memory:Boolean; Kind:TFieldType; Text:string; K:Integer;
begin
  for Memory:=False to True do begin
    for Kind in [ftCurrency,ftBCD,ftFMTBcd] do
      for Text in ['1.2345','274877906944.0001','549755813888.0001','549755813888.0002',
        '549755813888.0003','922337203685477.5806','922337203685477.5807'] do
        CurrencyCase(Memory,Kind,Text);
    for K:=0 to 2 do DerivedCase(Memory,K);
    try
      with MakeData(Memory,ftFMTBcd,['123456789012345678901234567890.12345679']) do
      try Observe('source-limit',ClassName+' 38-digit decimal','native value',
        BcdToStr(FieldByName('V').AsBCD,TFormatSettings.Invariant),'observed'); finally Free; end;
    except on E:Exception do Observe('source-limit','38-digit decimal memory='+BoolToStr(Memory,True),
      'native 38-digit decimal',E.ClassName+': '+E.Message,'unsupported source mapping'); end;
  end;
  CustomCase;
  PrototypeSourceGuards;
end;
end.
