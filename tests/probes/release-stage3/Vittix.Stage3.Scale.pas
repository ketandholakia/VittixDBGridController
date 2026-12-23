unit Vittix.Stage3.Scale;

interface
procedure RunScale(FireDAC: Boolean; Rows,Samples: Integer; const OutputDirectory: string);

implementation

uses Winapi.Windows, System.SysUtils, System.Classes, System.JSON, System.IOUtils,
  System.Diagnostics, System.Variants, Data.DB, Data.FmtBcd, Datasnap.DBClient,
  FireDAC.Comp.Client, Vcl.Forms, Vcl.DBGrids, Vittix.DBGrid,
  Vittix.DBGrid.Controller, Vittix.DBGrid.ColumnInfo, Vittix.DBGrid.Filter.Engine,
  Vittix.DBGrid.Sort.Engine, Vittix.DBGrid.Aggregation.Engine, Vittix.DBGrid.Exact.Aggregation,
  Vittix.DBGrid.Export.Engine, Vittix.DBGrid.Provider, Vittix.DBGrid.Diagnostics,
  Vittix.Benchmarks.Stats, Vittix.Stage3.Common;

type
  TPeakSampler = class(TThread)
  private FStopEvent: THandle;
  protected procedure Execute; override;
  public
    Peak: TResources;
    constructor Create;
    destructor Destroy; override;
    procedure Finish;
  end;

constructor TPeakSampler.Create;
begin FStopEvent := CreateEvent(nil,True,False,nil); inherited Create(False) end;
procedure TPeakSampler.Execute;
var Current: TResources;
begin
  repeat
    // Enumerating Delphi heap pools from a competing sampler can stall a
    // heavily allocating export. Heap snapshots belong to the main thread.
    Current := TResources.Capture(False);
    if Current.PrivateBytes>Peak.PrivateBytes then Peak.PrivateBytes := Current.PrivateBytes;
    if Current.WorkingSet>Peak.WorkingSet then Peak.WorkingSet := Current.WorkingSet;
    if Current.PeakWorkingSet>Peak.PeakWorkingSet then Peak.PeakWorkingSet := Current.PeakWorkingSet;
    if Current.PeakPagefileUsage>Peak.PeakPagefileUsage then Peak.PeakPagefileUsage := Current.PeakPagefileUsage;
    if Current.HeapAllocated>Peak.HeapAllocated then Peak.HeapAllocated := Current.HeapAllocated;
    if Current.Handles>Peak.Handles then Peak.Handles := Current.Handles;
    if Current.Gdi>Peak.Gdi then Peak.Gdi := Current.Gdi;
    if Current.User>Peak.User then Peak.User := Current.User;
  until WaitForSingleObject(FStopEvent,10)<>WAIT_TIMEOUT;
end;
procedure TPeakSampler.Finish;
begin SetEvent(FStopEvent); WaitFor end;
destructor TPeakSampler.Destroy;
begin Finish; CloseHandle(FStopEvent); inherited end;

procedure RunScale(FireDAC: Boolean; Rows,Samples: Integer; const OutputDirectory: string);
var
  Data,ScopeView: TDataSet; Form: TForm; Grid: TVittixDBGrid; Writer: TStreamWriter;
  Exporter: TVittixDBGridExporter; Filter: TVittixDBGridFilterEngine; Sort: TVittixDBGridSortEngine;
  Columns: TVittixDBGridColumns; Engine: TVittixDBGridAggregationEngine;
  Infos: array[1..5] of TVittixDBGridColumnInfo;
  I,J,MutationIndex,TotalMutations,Failures: Integer; Mode: TVittixAggregationNumericMode;
  LastBytes,ScansBefore,UpdatesBefore,GridScansBefore,MutationDelta: Int64;
  LastFile,ActualClass,Name,Scope,NumericMode: string;
  Row: TJSONObject; Started: TStopwatch;
  CheckFullAggregates: TProc; VerifyIdentities: TProc<Integer>;
  function NumericText(const V: Variant): string;
  begin
    if VarIsNull(V) then Exit('NULL');
    if VarIsFMTBcd(V) then Result := BcdToStr(VarToBcd(V),TFormatSettings.Invariant)
    else if VarType(V)=varCurrency then Result := CurrToStr(Currency(V),TFormatSettings.Invariant)
    else Result := VarToStr(V);
  end;
  procedure Measure(const Operation,OperationScope,NumberMode: string; const Action,Verify: TProc;
    ExternalOracle: Boolean=False);
  var Sample: TBenchSample; Stats: TBenchStats; Watch: TStopwatch; K: Integer;
    Before,After,Peak: TResources; Monitor: TPeakSampler; ResultRow: TJSONObject;
    ErrorClass,ErrorText: string; Values: TJSONArray; Item: TJSONObject; Index: Integer; ExactValue: TVittixExactAggregateResult;
  begin
    Writeln('START ',Operation); Flush(Output);
    Sample := TBenchSample.Create(Samples); Monitor := nil;
    Before := TResources.Capture; ErrorClass := ''; ErrorText := ''; LastBytes := 0;
    TVittixDBGridDiagnostics.Reset;
    ScansBefore := Engine.FullScanCount; UpdatesBefore := Grid.Controller.AggregationEngine.IncrementalUpdateCount;
    GridScansBefore := Grid.Controller.AggregationEngine.FullScanCount;
    try
      Monitor := TPeakSampler.Create;
      try
        for K := 0 to Samples do begin
          Watch := TStopwatch.StartNew; Action();
          if K>0 then Sample.Add(Watch.ElapsedTicks*1000000 div TStopwatch.Frequency);
          Verify();
        end;
      except on E:Exception do begin ErrorClass := E.ClassName; ErrorText := E.Message; Inc(Failures) end end;
      Monitor.Finish; Peak := Monitor.Peak; FreeAndNil(Monitor);
      After := TResources.Capture; Stats := Sample.Compute;
      ResultRow := TJSONObject.Create; ResultRow.AddPair('operation',Operation);
      ResultRow.AddPair('actualDatasetClass',ActualClass); ResultRow.AddPair('platform',PlatformName);
      ResultRow.AddPair('rows',TJSONNumber.Create(Rows)); ResultRow.AddPair('columns',TJSONNumber.Create(Data.FieldCount));
      ResultRow.AddPair('scope',OperationScope); ResultRow.AddPair('numericMode',NumberMode);
      ResultRow.AddPair('warmup',TJSONNumber.Create(1)); ResultRow.AddPair('samples',TJSONNumber.Create(Stats.Count));
      ResultRow.AddPair('medianUs',TJSONNumber.Create(Stats.MedianMicros));
      ResultRow.AddPair('minUs',TJSONNumber.Create(Stats.MinMicros)); ResultRow.AddPair('maxUs',TJSONNumber.Create(Stats.MaxMicros));
      if Stats.HasP95 then ResultRow.AddPair('p95Us',TJSONNumber.Create(Stats.P95Micros)) else ResultRow.AddPair('p95Us',TJSONNull.Create);
      ResultRow.AddPair('before',Before.JSON); ResultRow.AddPair('afterCleanup',After.JSON);
      ResultRow.AddPair('sampledPeak10ms',Peak.JSON);
      ResultRow.AddPair('fullScans',TJSONNumber.Create(Engine.FullScanCount-ScansBefore));
      ResultRow.AddPair('controllerFullScans',TJSONNumber.Create(Grid.Controller.AggregationEngine.FullScanCount-GridScansBefore));
      ResultRow.AddPair('filterFullScans',TJSONNumber.Create(TVittixDBGridDiagnostics.Counter[vdcFilterFullScans]));
      ResultRow.AddPair('incrementalUpdates',TJSONNumber.Create(Grid.Controller.AggregationEngine.IncrementalUpdateCount-UpdatesBefore));
      ResultRow.AddPair('exportRows',TJSONNumber.Create(TVittixDBGridDiagnostics.Counter[vdcExportRowsWritten]));
      ResultRow.AddPair('queryCalls',TJSONNumber.Create(TVittixDBGridDiagnostics.Counter[vdcProviderQueryCalls]));
      ResultRow.AddPair('bytes',TJSONNumber.Create(LastBytes)); ResultRow.AddPair('outputFile',LastFile);
      ResultRow.AddPair('errorClass',ErrorClass); ResultRow.AddPair('error',ErrorText);
      ResultRow.AddPair('expectedSum',IntToStr(ExpectedAmount(Rows)));
      ResultRow.AddPair('expectedNonNullCount',IntToStr(ExpectedCount(Rows)));
      ResultRow.AddPair('exactAverage',NumericText(Engine.GetExactAggregation(Infos[3]).Value));
      if Operation.StartsWith('full_aggregation_') then begin
        Values := TJSONArray.Create; ResultRow.AddPair('actualAggregates',Values);
        for Index := 1 to 5 do begin
          Item := TJSONObject.Create; Values.AddElement(Item);
          Item.AddPair('operationOrdinal',TJSONNumber.Create(Index));
          if Engine.NumericMode=vanExact then begin
            ExactValue := Engine.GetExactAggregation(Infos[Index]);
            Item.AddPair('value',NumericText(ExactValue.Value));
            Item.AddPair('status',TJSONNumber.Create(Ord(ExactValue.Status)));
            Item.AddPair('nonNullCount',TJSONNumber.Create(ExactValue.NonNullCount));
            Item.AddPair('nullCount',TJSONNumber.Create(ExactValue.NullCount));
          end else Item.AddPair('value',NumericText(Engine.GetAggregation(Infos[Index])));
        end;
      end;
      if ErrorClass<>'' then ResultRow.AddPair('correctness','FAILED')
      else if ExternalOracle then ResultRow.AddPair('correctness','PENDING_INDEPENDENT_FILE_ORACLE')
      else ResultRow.AddPair('correctness','PASS_INDEPENDENT_IDENTITY_OR_INTEGER_ORACLE');
      WriteJSONLine(Writer,ResultRow);
    finally Monitor.Free; Sample.Free end;
  end;
  procedure DoExport(Format: TVittixExportFormat; const Extension: string);
  var Stream: TFileStream;
  begin
    LastFile := TPath.Combine(OutputDirectory,'raw.'+Extension);
    Measure('export_'+Extension,'loaded unfiltered native view','native raw;display masks for HTML/text',
      procedure begin
        Stream := TFileStream.Create(LastFile,fmCreate);
        try Exporter.ExportToStream(Stream,Format); LastBytes := Stream.Size finally Stream.Free end;
      end,
      procedure begin Require(Data.State=dsBrowse,'Export edit state'); Require(not Data.ControlsDisabled,'Export controls'); end,True);
  end;
  procedure ScopeMeasure(const Operation: string; Requested: TVittixDataScope; LowID,HighID: Integer);
  begin
    Measure(Operation,'owned native snapshot;IDs '+IntToStr(LowID)+'..'+IntToStr(HighID),'native integer',
      procedure begin ScopeView := Grid.Controller.OpenDataScope(Requested) end,
      procedure
      var ID: Integer; Sum: Int64;
      begin
        try
          Sum := 0; ScopeView.First;
          for ID := LowID to HighID do begin
            Require(not ScopeView.Eof,'Scope missing ID'); Require(ScopeView.Fields[0].AsInteger=ID,'Scope wrong identity');
            if not ScopeView.Fields[1].IsNull then Inc(Sum,ScopeView.Fields[1].AsLargeInt);
            ScopeView.Next;
          end;
          Require(ScopeView.Eof,'Scope extra rows');
          Require(Sum=ExpectedAmount(HighID)-ExpectedAmount(LowID-1),'Independent scope total');
        finally FreeAndNil(ScopeView) end;
      end);
  end;
begin
  Writer := nil; Data := nil; ScopeView := nil; Form := nil; Exporter := nil;
  Filter := nil; Sort := nil; Columns := nil; Engine := nil;
  try
  CheckFullAggregates := procedure
  var V: Variant; Exact: TVittixExactAggregateResult; ExpectedMin,ExpectedMax: Int64; J: Integer;
  begin
    ExpectedMin := AmountAt(1); ExpectedMax := AmountAt(Rows);
    if Rows mod 11=0 then Dec(ExpectedMax);
    for J := 1 to 5 do begin
      if Mode=vanExact then begin
        Exact := Engine.GetExactAggregation(Infos[J]);
        Require(Exact.Status=veasValid,'Exact full status');
        Require(Exact.NonNullCount=ExpectedCount(Rows),'Exact full count');
        Require(Exact.NullCount=Rows-ExpectedCount(Rows),'Exact null count'); V := Exact.Value;
      end else V := Engine.GetAggregation(Infos[J]);
      case J of
        1: Require(Int64(V)=ExpectedCount(Rows),'Independent COUNT');
        2: Require(Int64(V)=ExpectedAmount(Rows),'Independent SUM');
        3: if Mode=vanLegacy then Require(Abs(Double(V)-ExpectedAmount(Rows)/ExpectedCount(Rows))<0.00000001,'Legacy AVG contract');
        4: Require(Int64(V)=ExpectedMin,'Independent MIN');
        5: Require(Int64(V)=ExpectedMax,'Independent MAX');
      end;
    end;
  end;
  VerifyIdentities := procedure(Which: Integer)
  var ID: Integer; Wanted: Boolean;
  begin
    Data.DisableControls;
    try
      Data.First;
      for ID := 1 to Rows do begin
        Wanted := (Which=0) or ((Which=1) and (ID>Rows div 2)) or
          ((Which=2) and Odd(ID) and (ID mod 7<>0));
        if Wanted then begin
          Require(not Data.Eof,'Missing selected identity'); Require(Data.Fields[0].AsInteger=ID,'Expected ID '+IntToStr(ID)+' got '+Data.Fields[0].AsString); Data.Next;
        end;
      end;
      Require(Data.Eof,'Unexpected selected identity'); Data.First;
    finally Data.EnableControls end;
  end;
  Require((Rows>=1000) and (Samples>=1),'Scale requires positive explicit rows/samples');
  Failures := 0;
  Require(ForceDirectories(OutputDirectory),'Cannot create scale output directory');
  Writer := TStreamWriter.Create(TPath.Combine(OutputDirectory,'results.jsonl'),False,TEncoding.UTF8);
    Started := TStopwatch.StartNew; Data := BuildNative(FireDAC,Rows); ActualClass := Data.ClassName;
    Grid := MakeGrid(Data,Form); TVittixDBGridDiagnostics.SetEnabled(True);
    Row := TResources.Capture.JSON; Row.AddPair('operation','generation'); Row.AddPair('actualDatasetClass',ActualClass);
    Row.AddPair('rows',TJSONNumber.Create(Rows)); Row.AddPair('microseconds',TJSONNumber.Create(Started.ElapsedTicks*1000000 div TStopwatch.Frequency));
    WriteJSONLine(Writer,Row);
    Columns := TVittixDBGridColumns.Create(nil);
    for I := 1 to 5 do begin Infos[I] := Columns.Add; Infos[I].FieldName := 'Amount'; Infos[I].AggregationType := TVittixAggregationType(I) end;
    Engine := TVittixDBGridAggregationEngine.Create(Data,Columns); Engine.ExactAvgOutputScale := 8;
    for Mode := vanLegacy to vanExact do begin
      Engine.NumericMode := Mode; Name := 'legacy'; if Mode=vanExact then Name := 'exact';
      Measure('full_aggregation_'+Name,'all loaded rows',Name,
        procedure begin Engine.Recalculate end,procedure begin CheckFullAggregates end);
    end;
    Sort := Grid.Controller.SortEngine;
    Grid.ColumnInfo.FindByFieldName('ID').SortOrder := vsoDesc;
    Grid.ColumnInfo.FindByFieldName('ID').SortIndex := 0;
    Measure('sort_descending_reset_and_apply','all loaded rows;reset index then sort','native integer',procedure begin
      Sort.ClearSorting;
      Grid.ColumnInfo.FindByFieldName('ID').SortOrder := vsoDesc;
      Grid.ColumnInfo.FindByFieldName('ID').SortIndex := 0;
      Sort.ApplySorting;
    end,
      procedure var ID: Integer; begin Data.First; for ID := Rows downto 1 do begin Require(Data.Fields[0].AsInteger=ID,'Sort identity'); Data.Next end; Require(Data.Eof,'Sort length') end);
    Sort.ClearSorting; Sort := nil; Grid.ColumnInfo.FindByFieldName('ID').SortOrder := vsoNone;
    Filter := Grid.Controller.FilterEngine;
    Grid.ColumnInfo.FindByFieldName('ID').HasFilter := True;
    Grid.ColumnInfo.FindByFieldName('ID').FilterText := '>'+IntToStr(Rows div 2);
    Filter.Active := True;
    Measure('filter_legacy','ID > N/2;materialized selected view','legacy native integer',procedure begin Filter.ApplyFilter; Data.Last; Data.First end,
      procedure begin VerifyIdentities(1) end);
    Filter.Clear; Grid.ColumnInfo.FindByFieldName('ID').HasFilter := False;
    Grid.ColumnInfo.FindByFieldName('Qty').HasFilter := True;
    Grid.ColumnInfo.FindByFieldName('Qty').FilterText := '>1234567890.12345677';
    Filter.NumericMode := vfnExact;
    Filter.Active := True;
    Measure('filter_exact','positive non-null quantities;materialized selected view','exact decimal operand',procedure begin Filter.ApplyFilter; Data.Last; Data.First end,
      procedure begin VerifyIdentities(2) end);
    Filter.Clear; Filter := nil; Grid.ColumnInfo.FindByFieldName('Qty').HasFilter := False;
    VerifyIdentities(0);
    Grid.ColumnInfo.FindByFieldName('Amount').AggregationType := vatSum;
    Grid.Controller.AggregationNumericMode := vanExact; Grid.IncrementalAggregation := True;
    Grid.Controller.AggregationEngine.Recalculate;
    Require(Grid.Controller.AggregationEngine.HasIncrementalCache,'Incremental admission');
    MutationIndex := 0; MutationDelta := 0; TotalMutations := 0;
    Data.First;
    Measure('incremental_current_record_commits','100 committed edits per sample;default unfiltered scope','exact integer',
      procedure var K: Integer; begin
        for K := 1 to 100 do begin
          Inc(MutationIndex);
          Data.Edit; Data.Fields[1].AsLargeInt := Data.Fields[1].AsLargeInt+1; Data.Post;
          Inc(MutationDelta); Inc(TotalMutations);
        end;
        Grid.Controller.Refresh;
      end,
      procedure begin
        Require(Int64(Grid.Controller.GetExactAggregation(Grid.ColumnInfo.FindByFieldName('Amount')).Value)=ExpectedAmount(Rows)+MutationDelta,'Incremental independent sum');
        Require(Grid.Controller.AggregationEngine.FullScanCount=GridScansBefore,'Admitted committed edits must not rescan');
      end);
    // Restore every changed record before the shared export fixture is used.
    Data.DisableControls;
    try Data.First; while not Data.Eof do begin
      if not Data.Fields[1].IsNull and (Data.Fields[1].AsLargeInt<>AmountAt(Data.Fields[0].AsInteger)) then begin Data.Edit; Data.Fields[1].AsLargeInt := AmountAt(Data.Fields[0].AsInteger); Data.Post end;
      Data.Next;
    end finally Data.EnableControls end;
    // The edits above leave the native change log populated. A populated log makes every
    // later full scan of a 1M-row source several times slower (worse on Win64), which would
    // make the scope-snapshot and export timings measure edit history, not the operation.
    if Data is TClientDataSet then TClientDataSet(Data).MergeChangeLog
    else if Data is TFDMemTable then TFDMemTable(Data).CommitUpdates;
    Grid.IncrementalAggregation := False; Data.First;
    Grid.Options := Grid.Options+[dgMultiSelect]; Grid.SelectionCheckboxes := True;
    Grid.ValidateRowSelection; Data.First;
    for I := 1 to 100 do begin Grid.SelectedRows.CurrentRowSelected := True; Data.Next end;
    Require(Grid.SelectedRows.Count=100,'One hundred certified selected rows');
    ScopeMeasure('selection_scope_100',vdsSelectedRows,1,100);
    Grid.SelectedRows.Clear; Grid.SelectionCheckboxes := False;
    ScopeMeasure('entire_scope_snapshot',vdsEntireDataset,1,Rows);
    Grid.ColumnInfo.FindByFieldName('ID').HasFilter := True;
    Grid.ColumnInfo.FindByFieldName('ID').FilterText := '>'+IntToStr(Rows div 2);
    Grid.Controller.FilterEngine.NumericMode := vfnLegacy; Grid.Controller.FilterEngine.Active := True;
    ScopeMeasure('filtered_scope_snapshot',vdsFilteredDataset,Rows div 2+1,Rows);
    Grid.Controller.ClearFilters; Data.First;
    // Native CDS posts can move the restored record to the end of its natural
    // order. Establish the export fixture's declared ID order explicitly.
    Grid.ColumnInfo.FindByFieldName('ID').SortOrder := vsoAsc;
    Grid.ColumnInfo.FindByFieldName('ID').SortIndex := 0;
    Grid.Controller.SortEngine.ApplySorting;
    VerifyIdentities(0);
    Exporter := TVittixDBGridExporter.Create(Grid); Exporter.Options.ExportVisibleOnly := False;
    DoExport(vefCSV,'csv'); DoExport(vefTSV,'tsv'); DoExport(vefText,'txt');
    DoExport(vefHTML,'html'); DoExport(vefXML,'xml'); DoExport(vefJSON,'json'); DoExport(vefExcelXLSX,'xlsx');
    if Failures<>0 then raise EInvalidOp.CreateFmt('%d scale operations failed;see results.jsonl',[Failures]);
  finally CheckFullAggregates := nil; VerifyIdentities := nil; ScopeView.Free; Engine.Free; Columns.Free; Exporter.Free; Form.Free; Data.Free; Writer.Free end;
end;

end.
