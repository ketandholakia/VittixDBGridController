unit Vittix.Stage3.Lifecycle;

interface
procedure RunLifecycle(FireDAC: Boolean; Cycles: Integer; const Scenario, OutputFile: string);

implementation

uses Winapi.Windows, System.SysUtils, System.Classes, System.JSON, System.Variants, System.IOUtils,
  Data.DB, Datasnap.DBClient, FireDAC.Comp.Client, FireDAC.Phys.SQLite, FireDAC.DApt,
  FireDAC.Stan.Def, FireDAC.Stan.Async, FireDAC.Stan.Pool,
  Vcl.Forms, Vcl.Controls, Vcl.DBGrids, Vittix.DBGrid, Vittix.DBGrid.Controller,
  Vittix.DBGrid.ColumnInfo, Vittix.DBGrid.Filter.Engine, Vittix.DBGrid.Aggregation.Engine,
  Vittix.DBGrid.Export.Engine, Vittix.DBGrid.Exact.Aggregation,
  Vittix.DBGrid.Provider, Vittix.DBGrid.Provider.FireDAC,
  Vittix.DBGrid.Grouping, Vittix.DBGrid.MasterDetail, Vittix.Stage3.Common;

type
  TWindowAccess = class(TVittixDBGrid);
  TExercise = class
    CancelExport, FailLoad: Boolean;
    Posts: Integer;
    procedure Progress(Sender: TObject; Current,Total: Integer; var Cancel: Boolean);
    procedure Posted(Data: TDataSet);
    procedure Load(Sender: TObject; const Key: Variant; Details: TClientDataSet);
    procedure NativeCycle(FireDAC: Boolean; const Scenario: string);
    procedure ProviderCycle;
  end;

procedure TExercise.Progress(Sender: TObject; Current,Total: Integer; var Cancel: Boolean);
begin Cancel := CancelExport and (Current>=1) end;
procedure TExercise.Posted(Data: TDataSet);
begin Inc(Posts) end;
procedure TExercise.Load(Sender: TObject; const Key: Variant; Details: TClientDataSet);
begin
  if FailLoad then raise EInvalidOp.Create('Synthetic detail callback exception');
  Details.FieldDefs.Add('Line',ftInteger); Details.FieldDefs.Add('Amount',ftLargeint);
  Details.CreateDataSet; Details.AppendRecord([1,9007199254740993]); Details.AppendRecord([2,-7]);
end;

procedure TExercise.ProviderCycle;
var Conn: TFDConnection; Query: TFDQuery; Provider: IVittixDataProvider;
  Meta: TArray<TVittixSQLFieldInfo>; Groups: TVittixFilterConditionGroups; State: TDataSetState;
begin
  Conn := TFDConnection.Create(nil); Query := nil;
  try
    Conn.DriverName := 'SQLite'; Conn.Params.Values['Database'] := ':memory:';
    Conn.LoginPrompt := False; Conn.Connected := True;
    Conn.ExecSQL('CREATE TABLE synthetic_rows (ID INTEGER, Amount BIGINT)');
    Conn.ExecSQL('INSERT INTO synthetic_rows VALUES (1,10),(2,20)');
    Query := TFDQuery.Create(nil); Query.Connection := Conn;
    Query.SQL.Text := 'SELECT ID, Amount FROM synthetic_rows'; Query.Open;
    Provider := TVittixFireDACProvider.Create(Query);
    SetLength(Meta,2); Meta[0].Name := 'ID'; Meta[0].DataType := Query.Fields[0].DataType;
    Meta[1].Name := 'Amount'; Meta[1].DataType := Query.Fields[1].DataType;
    SetLength(Groups,1); SetLength(Groups[0],1); Groups[0][0].FieldName := 'ID'; Groups[0][0].FilterText := '>=1';
    Require(Provider.ApplyFilter(Groups,'',Meta),'Synthetic provider filter');
    Query.Edit; Query.Fields[1].AsLargeInt := 99; State := Query.State;
    try Provider.ClearFilter except on E:EInvalidOp do ; end;
    Require(Query.State=State,'Provider must preserve editor');
    Provider := nil; Require(Query.State=State,'Provider teardown must preserve editor');
    Require(Query.Fields[1].AsLargeInt=99,'Provider teardown must preserve buffer');
    Query.Cancel;
  finally Provider := nil; Query.Free; Conn.Free end;
end;

procedure TExercise.NativeCycle(FireDAC: Boolean; const Scenario: string);
var Data,Other: TDataSet; Form: TForm; Grid: TVittixDBGrid; Exporter: TVittixDBGridExporter;
  Filter: TVittixDBGridFilterEngine; Stream: TMemoryStream; Source: TDataSource;
  Info: TVittixDBGridColumnInfo; Saved: Integer; Failed: Boolean; TempFile: string;
begin
  Data := BuildNative(FireDAC,140); Other := nil; Form := nil; Exporter := nil;
  Filter := nil; Stream := nil;
  try
    Data.AfterPost := Posted; Posts := 0;
    Grid := MakeGrid(Data,Form); Grid.Controller.AggregationNumericMode := vanExact;
    Info := Grid.ColumnInfo.FindByFieldName('Amount'); Info.AggregationType := vatSum;
    Grid.IncrementalAggregation := True; Grid.Controller.AggregationEngine.Recalculate;
    Require(Int64(Grid.Controller.GetExactAggregation(Info).Value)=ExpectedAmount(140),'Initial exact sum');
    Data.Edit; Data.Fields[1].AsLargeInt := 10; Data.Post;
    Grid.Controller.Refresh;
    Require(Int64(Grid.Controller.GetExactAggregation(Info).Value)=ExpectedAmount(140)-AmountAt(1)+10,'Committed delta');
    Require(Posts=1,'Application callback');
    Data.Edit; Data.Fields[1].AsLargeInt := AmountAt(1); Data.Post;
    if (Scenario='combined') or (Scenario='proxy') then begin
      Info := Grid.ColumnInfo.FindByFieldName('ID'); Info.FilterText := '>=1'; Info.HasFilter := True;
      Filter := TVittixDBGridFilterEngine.Create(Data,Grid.ColumnInfo); Filter.ApplyFilter;
      Data.Edit; Data.Fields[1].AsLargeInt := 777; Saved := Posts;
      FreeAndNil(Filter);
      Require((Data.State=dsEdit) and (Data.Fields[1].AsLargeInt=777),'Proxy teardown preserves buffer');
      Require(Posts=Saved,'No implicit Post'); Data.Cancel;
      Require(not Data.Filtered,'Deferred filter restored after cancel');
      Info.HasFilter := False; Info.FilterText := '';
    end;
    if (Scenario='combined') or (Scenario='projection') then begin
      Grid.Grouping.Fields.Add('Category'); Grid.Grouping.Enabled := True; Grid.RefreshGrouping;
      Require(Grid.GroupingView.Valid,'Grouping valid'); Grid.GroupingView.CollapseAll;
      Grid.GroupingView.ExpandAll; Grid.Grouping.Enabled := False;
      Grid.MasterDetail.KeyField := 'ID'; Grid.OnLoadDetails := Load;
      Grid.MasterDetail.Enabled := True; Grid.RefreshMasterDetail;
      Grid.DetailView.ExpandMaster(1); Grid.DetailView.CollapseAll;
      FailLoad := True; Failed := False;
      try Grid.DetailView.ExpandMaster(1) except on E:EInvalidOp do Failed := True end;
      Require(Failed,'Injected detail exception executed'); FailLoad := False;
      Grid.MasterDetail.Enabled := False;
    end;
    if (Scenario='combined') or (Scenario='export') or (Scenario='pdf') then begin
      Exporter := TVittixDBGridExporter.Create(Grid); Exporter.OnProgress := Progress;
      Exporter.Options.ExportVisibleOnly := False; Exporter.Options.MaxRows := 8;
      Stream := TMemoryStream.Create; Data.First; Saved := Data.Fields[0].AsInteger;
      CancelExport := False; Exporter.ExportToStream(Stream,vefCSV);
      Require(Stream.Size>0,'CSV output'); Require(Data.Fields[0].AsInteger=Saved,'Export cursor restored');
      CancelExport := True; Failed := False; Exporter.Options.MaxRows := 0;
      TempFile := TPath.Combine(TPath.GetTempPath,'vittix-stage3-'+TGuid.NewGuid.ToString+'.html');
      TFile.WriteAllText(TempFile,'ORIGINAL');
      try
        try Exporter.ExportToFile(TempFile,vefHTML) except on E:EAbort do Failed := True end;
        Require(Failed,'HTML cancellation executed'); Require(TFile.ReadAllText(TempFile)='ORIGINAL','Cancelled replacement is atomic');
      finally TFile.Delete(TempFile) end;
      CancelExport := False; Exporter.Options.MaxRows := 8;
      if (Scenario='combined') or (Scenario='pdf') then begin
        Exporter.PDFOptions.DPI := 96; Exporter.PDFOptions.FontSize := 8;
        Exporter.ExportToStream(Stream,vefPDF); Require(Stream.Size>0,'PDF output');
        CancelExport := True; Failed := False;
        try Exporter.ExportToStream(Stream,vefPDF) except on E:EAbort do Failed := True end;
        Require(Failed,'PDF cancellation executed'); CancelExport := False;
      end;
      FreeAndNil(Exporter); FreeAndNil(Stream);
    end;
    Grid.SelectionCheckboxes := True; Grid.ValidateRowSelection;
    Grid.SelectedRows.CurrentRowSelected := True; Data.Last; Grid.SelectedRows.CurrentRowSelected := True;
    Grid.SelectionCheckboxes := False;
    Info := Grid.ColumnInfo.FindByFieldName('Amount'); Info.SummaryExpression := 'SUM(Amount)';
    Grid.Controller.AggregationEngine.Recalculate; Info.SummaryExpression := '';
    TWindowAccess(Grid).RecreateWnd;
    Other := BuildNative(FireDAC,3); Source := TDataSource.Create(Form); Source.DataSet := Other;
    Grid.DataSource := Source; Grid.Controller.Refresh; Data.Close;
    Grid.DataSource.DataSet := nil; FreeAndNil(Other);
    if FireDAC then Data.Open else TClientDataSet(Data).CreateDataSet;
    Grid.DataSource.DataSet := Data; Grid.Controller.Refresh;
    FreeAndNil(Data); Require(Grid.DataSource.DataSet=nil,'Dataset destruction notification');
  finally Stream.Free; Exporter.Free; Filter.Free; Form.Free; Other.Free; Data.Free end;
end;

procedure RunLifecycle(FireDAC: Boolean; Cycles: Integer; const Scenario,OutputFile: string);
var Exercise: TExercise; Writer: TStreamWriter; I: Integer; Row: TJSONObject; Snapshot: TResources;
  Data: TDataSet; Form: TForm; Grid: TVittixDBGrid; Filter: TVittixDBGridFilterEngine;
begin
  Exercise := TExercise.Create; Writer := TStreamWriter.Create(OutputFile,False,TEncoding.UTF8);
  Data := nil; Form := nil; Filter := nil;
  try
    if Scenario='proxy-reuse' then begin
      Data := BuildNative(FireDAC,140); Data.AfterPost := Exercise.Posted;
      Grid := MakeGrid(Data,Form);
      Grid.ColumnInfo.FindByFieldName('ID').HasFilter := True;
      Grid.ColumnInfo.FindByFieldName('ID').FilterText := '>=1';
    end;
    for I := -19 to Cycles do begin
      if Scenario='proxy-reuse' then begin
        Filter := TVittixDBGridFilterEngine.Create(Data,Grid.ColumnInfo);
        Filter.Active := True; Filter.ApplyFilter;
        Data.Edit; Data.Fields[1].AsLargeInt := 777;
        FreeAndNil(Filter);
        Require((Data.State=dsEdit) and (Data.Fields[1].AsLargeInt=777),'Repeated proxy teardown preserves edit');
        Require(Exercise.Posts=0,'Repeated proxy teardown must not post');
        Data.Cancel;
        Require(not Data.Filtered,'Repeated proxy deferred removal');
      end
      else if Scenario='provider' then Exercise.ProviderCycle
      else begin Exercise.NativeCycle(FireDAC,Scenario); if Scenario='combined' then Exercise.ProviderCycle end;
      if (I=0) or ((I>0) and ((I mod 10=0) or (I=Cycles))) then begin
        Snapshot := TResources.Capture; Row := Snapshot.JSON;
        Row.AddPair('cycle',TJSONNumber.Create(I)); Row.AddPair('scenario',Scenario);
        Row.AddPair('platform',PlatformName); Row.AddPair('fireDAC',TJSONBool.Create(FireDAC));
        Row.AddPair('correctness','PASS'); WriteJSONLine(Writer,Row);
      end;
    end;
  finally Filter.Free; Form.Free; Data.Free; Writer.Free; Exercise.Free end;
end;

end.
