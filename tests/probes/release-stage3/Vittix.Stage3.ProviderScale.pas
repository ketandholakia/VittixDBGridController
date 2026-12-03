unit Vittix.Stage3.ProviderScale;
interface
procedure RunProviderScale(Rows, Samples: Integer; const OutputFile: string);
implementation
uses System.SysUtils, System.Classes, System.JSON, System.IOUtils,
  System.Diagnostics, System.Variants, Data.DB, Data.FmtBcd,
  FireDAC.Comp.Client, FireDAC.Stan.Def, FireDAC.Stan.Async, FireDAC.DApt,
  FireDAC.Phys.FB, FireDAC.Phys.FBDef,
  Vittix.DBGrid.Provider, Vittix.DBGrid.Provider.FireDAC,
  Vittix.DBGrid.Paging.FireDAC, Vittix.DBGrid.ColumnInfo, Vittix.DBGrid.Filter.Engine,
  Vittix.DBGrid.Exact.Aggregation, Vittix.DBGrid.Diagnostics,
  Vittix.Benchmarks.Stats, Vittix.Stage3.Common;

function DecimalUnits(Units: Int64): string;
begin Result := IntToStr(Units div 10000)+'.'+Format('%.4d',[Units mod 10000]) end;

  function Native(const V: Variant): string;
  begin
    if VarIsFMTBcd(V) then Exit(BcdToStr(VarToBcd(V),TFormatSettings.Invariant));
    if VarType(V)=varCurrency then Exit(CurrToStr(Currency(V),TFormatSettings.Invariant));
    Result := VarToStr(V);
  end;

procedure RunProviderScale(Rows, Samples: Integer; const OutputFile: string);
var Link: TFDPhysFBDriverLink; Conn: TFDConnection; Query: TFDQuery;
  Provider: IVittixDataProvider; Exact: IVittixExactAggregateProvider;
  Pager: TVittixFireDACPager; Writer: TStreamWriter; DBFile, Temp, Client, Server: string;
  Requests: TArray<TVittixAggRequest>; Legacy: TArray<TVittixAggResult>;
  Results: TArray<TVittixExactAggResult>; Meta: TArray<TVittixSQLFieldInfo>;
  Groups: TVittixFilterConditionGroups; Mode, LowerID, I, K: Integer;
  ExpectedSum, ExpectedRateUnits, ExpectedN: Int64; Filtered: Boolean;
  procedure Measure(const Operation, NumericMode: string; const Action,Verify: TProc);
  var Sample: TBenchSample; Stats: TBenchStats; Watch: TStopwatch;
    Before, After: TResources; Row: TJSONObject; Index: Integer;
  begin
    Writeln('START ',Operation,' ',NumericMode); Flush(Output);
    Sample := TBenchSample.Create(Samples); Before := TResources.Capture;
    TVittixDBGridDiagnostics.Reset;
    try
      for Index := 0 to Samples do begin
        Watch := TStopwatch.StartNew; Action();
        if Index>0 then Sample.Add(Watch.ElapsedTicks*1000000 div TStopwatch.Frequency);
        Verify();
      end;
      After := TResources.Capture; Stats := Sample.Compute;
      Row := TJSONObject.Create; Row.AddPair('operation',Operation);
      Row.AddPair('platform',PlatformName); Row.AddPair('configuration','Release');
      Row.AddPair('dataset','TFDQuery'); Row.AddPair('provider','TVittixFireDACProvider');
      Row.AddPair('server',Server); Row.AddPair('rows',TJSONNumber.Create(Rows));
      Row.AddPair('columns',TJSONNumber.Create(3)); Row.AddPair('lowerExclusiveID',TJSONNumber.Create(LowerID));
      Row.AddPair('numericMode',NumericMode); Row.AddPair('warmup',TJSONNumber.Create(1));
      Row.AddPair('samples',TJSONNumber.Create(Stats.Count));
      Row.AddPair('medianUs',TJSONNumber.Create(Stats.MedianMicros));
      Row.AddPair('minUs',TJSONNumber.Create(Stats.MinMicros)); Row.AddPair('maxUs',TJSONNumber.Create(Stats.MaxMicros));
      Row.AddPair('p95Us',TJSONNull.Create); Row.AddPair('before',Before.JSON); Row.AddPair('afterCleanup',After.JSON);
      Row.AddPair('queryCalls',TJSONNumber.Create(TVittixDBGridDiagnostics.Counter[vdcProviderQueryCalls]));
      Row.AddPair('expectedSum',IntToStr(ExpectedSum)); Row.AddPair('expectedNonNullCount',IntToStr(ExpectedN));
      Row.AddPair('expectedRateSum',DecimalUnits(ExpectedRateUnits));
      Row.AddPair('correctness','PASS independent closed-form sums/counts or every selected identity');
      WriteJSONLine(Writer,Row);
    finally Sample.Free end;
  end;
begin
  Require((Rows>=10000) and (Samples>=1),'Explicit provider scale sizes required');
  Client := GetEnvironmentVariable('VITTIX_FIREBIRD_CLIENT');
  Require(TFile.Exists(Client),'Native matching Firebird client required');
  Temp := IncludeTrailingPathDelimiter(TPath.GetTempPath);
  DBFile := TPath.Combine(Temp,'vittix-stage3-provider-'+TGuid.NewGuid.ToString+'.fdb');
  Require(SameText(Copy(TPath.GetFullPath(DBFile),1,Length(Temp)),Temp),'Synthetic path boundary');
  Link := TFDPhysFBDriverLink.Create(nil); Conn := nil; Query := nil; Pager := nil;
  Writer := TStreamWriter.Create(OutputFile,False,TEncoding.UTF8);
  try
    Link.VendorLib := Client; Conn := TFDConnection.Create(nil); Conn.DriverName := 'FB';
    Conn.LoginPrompt := False; Conn.Params.Values['Database'] := 'localhost:'+DBFile;
    Conn.Params.Values['User_Name'] := 'SYSDBA'; Conn.Params.Values['Password'] := 'masterkey';
    Conn.Params.Values['OpenMode'] := 'OpenOrCreate'; Conn.Connected := True;
    Server := VarToStr(Conn.ExecSQLScalar('SELECT RDB$GET_CONTEXT(''SYSTEM'',''ENGINE_VERSION'') FROM RDB$DATABASE'));
    Conn.ExecSQL('CREATE TABLE scale_rows (ID INTEGER NOT NULL PRIMARY KEY, Amount BIGINT, Rate DECIMAL(18,4))');
    Conn.ExecSQL('EXECUTE BLOCK AS DECLARE VARIABLE I INTEGER; BEGIN I=1; WHILE (I<='+IntToStr(Rows)+') DO BEGIN '+
      'INSERT INTO scale_rows VALUES (:I,CASE WHEN MOD(:I,11)=0 THEN NULL ELSE CAST(:I AS BIGINT)-500000 END,'+
      'CAST(:I AS DECIMAL(18,4))+0.0125); I=I+1; END END');
    Query := TFDQuery.Create(nil); Query.Connection := Conn;
    Query.SQL.Text := 'SELECT ID, Amount, Rate FROM scale_rows'; Query.Open;
    Provider := TVittixFireDACProvider.Create(Query);
    Require(Supports(Provider,IVittixExactAggregateProvider,Exact),'Exact provider interface');
    SetLength(Meta,3); for I := 0 to 2 do begin Meta[I].Name := Query.Fields[I].FieldName; Meta[I].DataType := Query.Fields[I].DataType end;
    SetLength(Requests,3); Requests[0].FieldName := 'AMOUNT'; Requests[0].AggType := vatSum;
    Requests[1].FieldName := 'AMOUNT'; Requests[1].AggType := vatCount;
    Requests[2].FieldName := 'RATE'; Requests[2].AggType := vatSum;
    TVittixDBGridDiagnostics.SetEnabled(True);
    SetLength(Groups,1); SetLength(Groups[0],1);
    Groups[0][0].FieldName := 'ID'; Groups[0][0].FilterText := '>=1';
    Require(Provider.ApplyFilter(Groups,'',Meta),'Establish provider SQL wrapper');
    for Filtered := False to True do begin
      LowerID := 0; if Filtered then LowerID := Rows div 2;
      ExpectedSum := ExpectedAmount(Rows)-ExpectedAmount(LowerID);
      ExpectedN := ExpectedCount(Rows)-ExpectedCount(LowerID);
      ExpectedRateUnits := (Int64(Rows)*(Rows+1) div 2-Int64(LowerID)*(LowerID+1) div 2)*10000+Int64(Rows-LowerID)*125;
      if Filtered then begin
        SetLength(Groups,1); SetLength(Groups[0],1);
        Groups[0][0].FieldName := 'ID'; Groups[0][0].FilterText := '>'+IntToStr(LowerID);
        Measure('provider_filter','legacy native integer',
          procedure begin Require(Provider.ApplyFilter(Groups,'',Meta),'Provider filter'); Query.Last; Query.First end,
          procedure var Count: Integer; begin
            Count := 0; Query.First; while not Query.Eof do begin
              Require(Query.Fields[0].AsInteger=LowerID+Count+1,'Provider selected identity'); Inc(Count); Query.Next;
            end; Require(Count=Rows-LowerID,'Provider selected count');
          end);
      end;
      for Mode := 0 to 1 do begin
        if Mode=0 then Measure('provider_aggregation','legacy',
          procedure begin Require(Provider.FetchAggregates(Requests,Legacy),'Legacy aggregates') end,
          procedure begin Require(Int64(Legacy[0].Value)=ExpectedSum,'Legacy independent integer sum'); Require(Legacy[1].Count-Legacy[1].NullCount=ExpectedN,'Legacy count') end)
        else Measure('provider_aggregation','exact',
          procedure begin Require(Exact.FetchExactAggregates(Requests,Results),'Exact aggregates') end,
          procedure var A,B: TBcd; J: Integer; begin
            for J := 0 to 2 do Require(Results[J].Result.Status=veasValid,'Exact provider status');
            A := StrToBcd(Native(Results[0].Result.Value),TFormatSettings.Invariant); B := StrToBcd(IntToStr(ExpectedSum),TFormatSettings.Invariant);
            Require(BcdCompare(A,B)=0,'Independent exact integer sum');
            Require(Int64(Results[1].Result.Value)=ExpectedN,'Exact non-null count');
            A := StrToBcd(Native(Results[2].Result.Value),TFormatSettings.Invariant); B := StrToBcd(DecimalUnits(ExpectedRateUnits),TFormatSettings.Invariant);
            Require(BcdCompare(A,B)=0,'Independent exact decimal sum');
          end);
      end;
    end;
    Provider.ClearFilter; Exact := nil; Provider := nil;
    Query.Close; Query.SQL.Text := 'SELECT ID, Amount, Rate FROM scale_rows ORDER BY ID'; Query.Open;
    LowerID := 0; Pager := TVittixFireDACPager.Create(Query,1000);
    Measure('paging_all_identities','native integer',
      procedure var K,I: Integer; begin for K := 0 to (Rows-1) div 1000 do begin
        Require(Pager.OpenPage(K),'Open supported page'); Query.Last; Query.First;
        for I := K*1000+1 to (K+1)*1000 do begin
          Require(not Query.Eof,'Page missing row'); Require(Query.Fields[0].AsInteger=I,'Page identity'); Query.Next;
        end; Require(Query.Eof,'Page extra row');
      end end,
      procedure begin Require(Pager.PageIndex=(Rows-1) div 1000,'Last page index') end);
    Pager.Disable; FreeAndNil(Pager);
  finally
    Pager.Free; Exact := nil; Provider := nil; Query.Free; Conn.Free; Link.Free; Writer.Free;
    if TFile.Exists(DBFile) then TFile.Delete(DBFile);
  end;
end;
end.
