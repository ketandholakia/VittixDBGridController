unit Vittix.Stage3.Bounds;
interface
procedure RunBounds(FireDAC: Boolean; const OutputFile: string);
implementation
uses System.SysUtils, System.Classes, System.JSON, System.Variants,
  Data.DB, Datasnap.DBClient, Vcl.Forms, Vittix.DBGrid,
  Vittix.DBGrid.Grouping, Vittix.DBGrid.MasterDetail, Vittix.Stage3.Common;
type TDetails = class
  Count: Integer;
  procedure Load(Sender: TObject; const Key: Variant; Rows: TClientDataSet);
end;
procedure TDetails.Load(Sender: TObject; const Key: Variant; Rows: TClientDataSet);
var I: Integer;
begin
  Rows.FieldDefs.Add('Line',ftInteger); Rows.FieldDefs.Add('Units',ftLargeint);
  Rows.CreateDataSet;
  for I := 1 to Count do Rows.AppendRecord([I,Int64(9007199254740993)]);
end;
procedure RunBounds(FireDAC: Boolean; const OutputFile: string);
var Data: TDataSet; Form: TForm; Grid: TVittixDBGrid; Writer: TStreamWriter;
  Details: TDetails; Rejected: Boolean; I: Integer; Row: TJSONObject;
  procedure RecordResult(const Operation: string; Limit, Attempt: Integer);
  begin
    Row := TResources.Capture.JSON; Row.AddPair('platform',PlatformName);
    Row.AddPair('dataset',Data.ClassName); Row.AddPair('operation',Operation);
    Row.AddPair('documentedDefaultLimit',TJSONNumber.Create(Limit));
    Row.AddPair('attempted',TJSONNumber.Create(Attempt)); Row.AddPair('correctness','PASS checked rejection and retained state');
    WriteJSONLine(Writer,Row);
  end;
begin
  Data := nil; Form := nil; Details := TDetails.Create;
  Writer := TStreamWriter.Create(OutputFile,False,TEncoding.UTF8);
  try
    Data := BuildNative(FireDAC,100001); Grid := MakeGrid(Data,Form);
    Require(Grid.Grouping.MaxRecords=100000,'Unchanged grouping default');
    Grid.Grouping.Fields.Add('Category'); Grid.Grouping.Enabled := True; Rejected := False;
    try Grid.RefreshGrouping except on E:EVittixGroupingError do Rejected := True end;
    Require(Rejected,'Default grouping limit must reject 100001');
    Require(not Grid.GroupingView.Valid,'No partial grouping published');
    Require(not Data.ControlsDisabled,'Grouping controls balanced');
    Require(Data.Fields[0].AsInteger=1,'Grouping position retained');
    RecordResult('grouping_master_bound',100000,100001); Grid.Grouping.Enabled := False;
    Require(Grid.MasterDetail.MaxMasters=100000,'Unchanged master default');
    Grid.MasterDetail.KeyField := 'ID'; Grid.OnLoadDetails := Details.Load;
    Grid.MasterDetail.Enabled := True; Rejected := False;
    try Grid.RefreshMasterDetail except on E:EVittixMasterDetailError do Rejected := True end;
    Require(Rejected,'Default master limit must reject 100001');
    Require(not Grid.DetailView.Valid,'No partial master projection published');
    Require(not Data.ControlsDisabled,'Master controls balanced');
    Require(Data.Fields[0].AsInteger=1,'Master position retained');
    RecordResult('detail_master_bound',100000,100001); Grid.MasterDetail.Enabled := False;
    FreeAndNil(Form); FreeAndNil(Data);
    Data := BuildNative(FireDAC,12); Grid := MakeGrid(Data,Form);
    Grid.MasterDetail.KeyField := 'ID'; Grid.OnLoadDetails := Details.Load;
    Grid.MasterDetail.Enabled := True; Grid.RefreshMasterDetail;
    Require(Grid.MasterDetail.MaxDetailRows=1000,'Unchanged detail default');
    Details.Count := 1001; Rejected := False;
    try Grid.DetailView.ExpandMaster(1) except on E:EVittixMasterDetailError do Rejected := True end;
    Require(Rejected and (Grid.DetailView.ExpandedRows=0),'Oversized detail remains unpublished');
    RecordResult('detail_rows_bound',1000,1001);
    Require(Grid.MasterDetail.MaxExpandedRows=10000,'Unchanged expanded default');
    Details.Count := 1000;
    for I := 1 to 10 do Grid.DetailView.ExpandMaster(I);
    Require(Grid.DetailView.ExpandedRows=10000,'Accepted expansion boundary');
    Rejected := False;
    try Grid.DetailView.ExpandMaster(11) except on E:EVittixMasterDetailError do Rejected := True end;
    Require(Rejected and (Grid.DetailView.ExpandedRows=10000),'Combined bound retains earlier expansions');
    Require(not Grid.DetailView.IsExpanded(11),'Rejected expansion stays collapsed');
    RecordResult('expanded_detail_bound',10000,11000);
  finally Form.Free; Data.Free; Details.Free; Writer.Free end;
end;
end.
