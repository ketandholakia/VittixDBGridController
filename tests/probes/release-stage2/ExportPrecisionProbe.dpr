program ExportPrecisionProbe;

{$APPTYPE CONSOLE}

uses
  System.SysUtils, System.Classes, System.Types, System.IOUtils, System.JSON,
  System.Variants, System.Math, Data.DB, Data.FmtBcd, Datasnap.DBClient,
  Vcl.Forms, Vcl.DBGrids, Vcl.Clipbrd,
  FireDAC.Comp.Client, FireDAC.Comp.DataSet, FireDAC.Stan.Def,
  FireDAC.Stan.Async, FireDAC.DApt, FireDAC.Phys.FB, FireDAC.Phys.FBDef,
  FireDAC.Phys.SQLite, FireDAC.Phys.SQLiteDef,
  Vittix.DBGrid, Vittix.DBGrid.Export.Engine, Vittix.DBGrid.Print.PDF,
  Vittix.DBGrid.Exact.Aggregation, Vittix.DBGrid.Clipboard;

const
  Integers: array[0..9] of string = ('9007199254740991','9007199254740992',
    '9007199254740993','-9007199254740991','-9007199254740992',
    '-9007199254740993','9223372036854775807','-9223372036854775808','0','NULL');
  Decimals: array[0..19] of string = ('9007199254740991','9007199254740992',
    '9007199254740993','-9007199254740991','-9007199254740992',
    '-9007199254740993','9223372036854775807','-9223372036854775808',
    '0.00000001','1234567890.12345678','-1234567890.12345678',
    '1234.5678','123.123456','123.12345678',
    '123456789012345678901234567890.12345679',
    '-123456789012345678901234567890.12345679',
    '0','1.23000000','-0.00000001','NULL');
  Money: array[0..5] of string = ('1234.5678','-1234.5678','123456789.1234',
    '0.0001','0','NULL');

var OutputDir: string; Document: TJSONObject; Suites: TJSONArray;

function NativeText(Field: TField): string;
begin
  if Field.IsNull then Exit('NULL');
  if Field is TFMTBCDField then Exit(BcdToStr(TFMTBCDField(Field).AsBCD,TFormatSettings.Invariant));
  if Field is TBCDField then Exit(BcdToStr(TBCDField(Field).AsBCD,TFormatSettings.Invariant));
  if Field.DataType=ftCurrency then Exit(CurrToStr(Field.AsCurrency,TFormatSettings.Invariant));
  if Field.DataType=ftLargeint then Exit(IntToStr(Field.AsLargeInt));
  Result:=Field.AsString;
end;

procedure Require(Condition: Boolean; const Message: string);
begin if not Condition then raise Exception.Create(Message) end;

procedure Capture(Data: TDataSet; const Name, Kind: string; const Values: array of string);
const Formats: array[0..6] of TVittixExportFormat =
  (vefCSV,vefTSV,vefXML,vefJSON,vefExcelXLSX,vefHTML,vefText);
  Extensions: array[0..6] of string = ('csv','tsv','xml','json','xlsx','html','txt');
var Form: TForm; Grid: TVittixDBGrid; Source: TDataSource;
  E: TVittixDBGridExporter; Suite, Item: TJSONObject; Witnesses: TJSONArray;
  I, Saved: Integer; Native, BaseName: string; A,B: TBcd; F: TField;
  OriginalClipboard: string;
begin
  Form:=TForm.Create(nil); E:=nil;
  Suite:=TJSONObject.Create; Suites.AddElement(Suite);
  Suite.AddPair('name',Name); Suite.AddPair('kind',Kind);
  Suite.AddPair('datasetClass',Data.ClassName);
  Witnesses:=TJSONArray.Create; Suite.AddPair('source',Witnesses);
  try
    Source:=TDataSource.Create(Form); Source.DataSet:=Data;
    Grid:=TVittixDBGrid.Create(Form); Grid.Parent:=Form; Grid.DataSource:=Source;
    Grid.Width:=1200; Grid.Columns[0].Width:=90; Grid.Columns[1].Width:=700;
    E:=TVittixDBGridExporter.Create(Grid);
    Data.First; I:=0;
    while not Data.Eof do
    begin
      F:=Data.FieldByName('N'); Native:=NativeText(F);
      Require(I<Length(Values),'Unexpected source row');
      if Values[I]='NULL' then Require(F.IsNull,'Source NULL changed')
      else begin
        A:=StrToBcd(Values[I],TFormatSettings.Invariant);
        B:=StrToBcd(Native,TFormatSettings.Invariant);
        Require(BcdCompare(A,B)=0,'Source already lost literal: '+Name+' '+Values[I]+' => '+Native);
      end;
      Item:=TJSONObject.Create; Witnesses.AddElement(Item);
      Item.AddPair('caseId',Data.Fields[0].AsString);
      Item.AddPair('expectedLiteral',Values[I]); Item.AddPair('nativeActual',Native);
      Item.AddPair('fieldClass',F.ClassName); Item.AddPair('dataType',TJSONNumber.Create(Ord(F.DataType)));
      if F is TFMTBCDField then begin Item.AddPair('precision',TJSONNumber.Create(TFMTBCDField(F).Precision));
        Item.AddPair('scale',TJSONNumber.Create(TFMTBCDField(F).Size)) end;
      Item.AddPair('sourceVerifiedBeforeExport',TJSONBool.Create(True));
      Inc(I); Data.Next;
    end;
    Require(I=Length(Values),'Source rows missing');
    Data.First; Saved:=Data.RecNo;
    ForceDirectories(TPath.Combine(OutputDir,Name));
    BaseName:=TPath.Combine(TPath.Combine(OutputDir,Name),'raw');
    for I:=0 to High(Formats) do
    begin
      E.ExportToFile(BaseName+'.'+Extensions[I],Formats[I]);
      Require(Data.RecNo=Saved,'Export changed source cursor');
      Require(not Data.ControlsDisabled,'Export left controls disabled');
    end;
    // Preserve explicit display rounding as a separate existing contract.
    E.Options.ExportLocaleFormat:=True;
    E.ExportToFile(TPath.Combine(TPath.Combine(OutputDir,Name),'locale.csv'),vefCSV);
    E.Options.ExportLocaleFormat:=False;
    Grid.SelectedField:=Data.FieldByName('N');
    TFile.WriteAllText(TPath.Combine(TPath.Combine(OutputDir,Name),'copy-cell.tsv'),E.BuildCopyText(False),TEncoding.UTF8);
    OriginalClipboard:=VittixGetClipboardText;
    try
      E.ExportToClipboard(vefTSV);
      TFile.WriteAllText(TPath.Combine(TPath.Combine(OutputDir,Name),'clipboard.tsv'),VittixGetClipboardText,TEncoding.UTF8);
    finally VittixSetClipboardText(OriginalClipboard) end;
    // A small native PDF sample verifies the unchanged approved display route.
    if Kind='fmtbcd' then
    begin
      E.Options.MaxRows:=5; E.PDFOptions.DPI:=150;
      E.PDFOptions.Orientation:=vpoLandscape; E.ExportToPDF(BaseName+'.pdf');
    end;
    Suite.AddPair('rows',TJSONNumber.Create(Length(Values)));
    Suite.AddPair('datasetRestored',TJSONBool.Create(Data.RecNo=Saved));
    Writeln('CAPTURED ',Name,' rows=',Length(Values));
  finally E.Free; Form.Free end;
end;

procedure MemoryCase(FireDAC: Boolean; const Kind: string; const Values: array of string);
var Data: TDataSet; Def: TFieldDef; I: Integer; F: TField; C: Currency; Name: string;
begin
  if FireDAC then begin Data:=TFDMemTable.Create(nil); Name:='fdmem' end
  else begin Data:=TClientDataSet.Create(nil); Name:='cds' end;
  try
    Data.FieldDefs.Add('CaseId',ftString,12);
    Def:=Data.FieldDefs.AddFieldDef; Def.Name:='N';
    if Kind='int64' then Def.DataType:=ftLargeint
    else if Kind='currency' then Def.DataType:=ftCurrency
    else if Kind='bcd' then begin Def.DataType:=ftBCD; Def.Precision:=18; Def.Size:=4 end
    else begin Def.DataType:=ftFMTBcd; Def.Precision:=32; Def.Size:=8 end;
    if FireDAC then TFDMemTable(Data).CreateDataSet else TClientDataSet(Data).CreateDataSet;
    for I:=0 to High(Values) do
    begin
      Data.Append; Data.Fields[0].AsString:=Format('C%.3d',[I]); F:=Data.FieldByName('N');
      if Values[I]='NULL' then F.Clear
      else if Kind='int64' then F.AsLargeInt:=StrToInt64(Values[I])
      else if Kind='currency' then begin
        Require(TryStrToCurr(Values[I],C,TFormatSettings.Invariant),'Bad literal Currency'); F.AsCurrency:=C end
      else if F is TFMTBCDField then TFMTBCDField(F).AsBCD:=StrToBcd(Values[I],TFormatSettings.Invariant)
      else TBCDField(F).AsBCD:=StrToBcd(Values[I],TFormatSettings.Invariant);
      Data.Post;
    end;
    Capture(Data,Name+'-'+Kind,Kind,Values);
  finally Data.Free end;
end;

procedure FirebirdCase;
var Link: TFDPhysFBDriverLink; Conn: TFDConnection; Q: TFDQuery;
  DBFile,Client,Temp: string; I: Integer; Server: Variant;
begin
  Client:=GetEnvironmentVariable('VITTIX_FIREBIRD_CLIENT');
  Require(TFile.Exists(Client),'Matching Firebird client is required; no notice-only pass');
  Link:=TFDPhysFBDriverLink.Create(nil); Conn:=nil; Q:=nil;
  Temp:=IncludeTrailingPathDelimiter(TPath.GetTempPath);
  DBFile:=TPath.Combine(Temp,'vittix-stage2-export-'+TGuid.NewGuid.ToString+'.fdb');
  Require(SameText(Copy(TPath.GetFullPath(DBFile),1,Length(Temp)),Temp),'Unsafe synthetic DB path');
  try
    Link.VendorLib:=Client;
    Conn:=TFDConnection.Create(nil); Conn.DriverName:='FB'; Conn.LoginPrompt:=False;
    Conn.Params.Values['Database']:='localhost:'+DBFile;
    Conn.Params.Values['User_Name']:='SYSDBA'; Conn.Params.Values['Password']:='masterkey';
    Conn.Params.Values['OpenMode']:='OpenOrCreate'; Conn.Connected:=True;
    Server:=Conn.ExecSQLScalar('SELECT RDB$GET_CONTEXT(''SYSTEM'', ''ENGINE_VERSION'') FROM RDB$DATABASE');
    Document.AddPair('firebirdActualServerVersion',VarToStr(Server));
    Document.AddPair('firebirdClient',Client);
    Conn.ExecSQL('CREATE TABLE export_precision (CaseId VARCHAR(12), N DECIMAL(38,8))');
    for I:=0 to High(Decimals) do
      Conn.ExecSQL('INSERT INTO export_precision VALUES ('''+Format('C%.3d',[I])+''','+Decimals[I]+')');
    Q:=TFDQuery.Create(nil); Q.Connection:=Conn;
    Q.SQL.Text:='SELECT CaseId, N FROM export_precision ORDER BY CaseId'; Q.Open;
    Capture(Q,'firebird-query-decimal38','firebird-decimal38',Decimals);
    Document.AddPair('actualFirebirdCapture',TJSONBool.Create(True));
  finally Q.Free; Conn.Free; Link.Free;
    if TFile.Exists(DBFile) then TFile.Delete(DBFile);
  end;
end;

var I,J: Integer; MemoryDecimals: TArray<string>;
begin
  OutputDir:=ExpandFileName(ParamStr(1));
  if (ParamCount<>1) or (OutputDir='') then begin Writeln('Usage: ExportPrecisionProbe OUTPUT_DIRECTORY'); Halt(2) end;
  ForceDirectories(OutputDir); Application.Initialize; Application.ShowMainForm:=False;
  Document:=TJSONObject.Create;
  try
    Document.AddPair('probe','REL-045 / EXP-NUM-01 baseline source/export witness');
    Document.AddPair('compilerVersion',TJSONNumber.Create(CompilerVersion));
    {$IFDEF WIN64} Document.AddPair('platform','Win64'); {$ELSE} Document.AddPair('platform','Win32'); {$ENDIF}
    Document.AddPair('expectedValues','Literal strings; native stored representations independently checked before export; no floating literals');
    Suites:=TJSONArray.Create; Document.AddPair('suites',Suites);
    try
      SetLength(MemoryDecimals,18); J:=0;
      for I:=0 to High(Decimals) do if not (I in [14,15]) then begin MemoryDecimals[J]:=Decimals[I]; Inc(J) end;
      Document.AddPair('memoryHighPrecisionSourceBoundary','Memory fixtures use precision32/scale8; initial CDS precision38/scale8 assignment raised EDBClient before export.38-digit literals are separately required on actual Firebird DECIMAL(38,8).');
      for I:=0 to 1 do
      begin
        MemoryCase(I=1,'int64',Integers); MemoryCase(I=1,'fmtbcd',MemoryDecimals);
        MemoryCase(I=1,'currency',Money); MemoryCase(I=1,'bcd',Money);
      end;
      FirebirdCase;
      Document.AddPair('completed',TJSONBool.Create(True));
    except on E: Exception do begin
      Document.AddPair('errorClass',E.ClassName); Document.AddPair('error',E.Message);
      ExitCode:=1; Writeln(E.ClassName,': ',E.Message);
    end end;
    TFile.WriteAllText(TPath.Combine(OutputDir,'source-witness.json'),Document.ToJSON,TEncoding.UTF8);
  finally Document.Free end;
end.
