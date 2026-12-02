unit Vittix.Tests.ReleaseStage2;

interface

uses System.Classes, System.SysUtils, Data.DB, Datasnap.DBClient,
  Vcl.Forms, DUnitX.TestFramework, Vittix.DBGrid, Vittix.DBGrid.Export.Engine;

type
  [TestFixture]
  TVittixReleaseStage2Tests = class
  private
    FForm: TForm;
    FData: TDataSet;
    FGrid: TVittixDBGrid;
    FExporter: TVittixDBGridExporter;
    FPosts: Integer;
    procedure Prepare(FireDAC: Boolean = False; IntegerField: Boolean = False);
    procedure Value(const Literal: string);
    procedure BeforePost(Data: TDataSet);
    procedure RecordState(const Action: string; Expected: TDataSetState);
    function Sheet: string;
  public
    [TearDown] procedure TearDown;
    [TestCase('CSV CDS','0,False')] [TestCase('CSV FD','0,True')]
    [TestCase('TSV CDS','1,False')] [TestCase('TSV FD','1,True')]
    [TestCase('XML CDS','4,False')] [TestCase('XML FD','4,True')]
    [TestCase('JSON CDS','5,False')] [TestCase('JSON FD','5,True')]
    procedure NativeDecimalRaw(Format: Integer; FireDAC: Boolean);
    [TestCase('HTML CDS','3,False')] [TestCase('HTML FD','3,True')]
    [TestCase('Text CDS','8,False')] [TestCase('Text FD','8,True')]
    [TestCase('Locale CSV CDS','0,False')] [TestCase('Locale CSV FD','0,True')]
    procedure ExplicitDisplayRoundingRetainsIntegralDigits(Format: Integer; FireDAC: Boolean);
    [TestCase('15 digits CDS','0,False')] [TestCase('15 digits FD','0,True')]
    [TestCase('16 digits CDS','1,False')] [TestCase('16 digits FD','1,True')]
    [TestCase('Int64 Max CDS','2,False')] [TestCase('Int64 Max FD','2,True')]
    [TestCase('Small quantity CDS','3,False')] [TestCase('Small quantity FD','3,True')]
    [TestCase('Rate CDS','4,False')] [TestCase('Rate FD','4,True')]
    [TestCase('18 digits CDS','5,False')] [TestCase('18 digits FD','5,True')]
    procedure ApprovedXlsxCellPolicy(Kind: Integer; FireDAC: Boolean);
    [TestCase('CDS','False')] [TestCase('FD','True')]
    procedure Int64XlsxLimitsUseText(FireDAC: Boolean);
    [TestCase('CSV edit','0,False')] [TestCase('CSV insert','0,True')]
    [TestCase('TSV edit','1,False')] [TestCase('TSV insert','1,True')]
    [TestCase('XLSX edit','2,False')] [TestCase('XLSX insert','2,True')]
    [TestCase('HTML edit','3,False')] [TestCase('HTML insert','3,True')]
    [TestCase('XML edit','4,False')] [TestCase('XML insert','4,True')]
    [TestCase('JSON edit','5,False')] [TestCase('JSON insert','5,True')]
    [TestCase('PDF edit','6,False')] [TestCase('PDF insert','6,True')]
    [TestCase('Text edit','8,False')] [TestCase('Text insert','8,True')]
    procedure ExportNeverPostsPendingEdits(Format: Integer; Insert: Boolean);
    [TestCase('Filter edit','0,False')] [TestCase('Filter insert','0,True')]
    [TestCase('Sort edit','1,False')] [TestCase('Sort insert','1,True')]
    procedure FilterSortNeverPostsPendingEdits(Operation: Integer; Insert: Boolean);
    [TestCase('Edit','False')] [TestCase('Insert','True')]
    procedure SelectionFooterNeverPostsPendingEdits(Insert: Boolean);
    [TestCase('Edit','False')] [TestCase('Insert','True')]
    procedure SelectionCopyNeverPostsPendingEdits(Insert: Boolean);
    [Test] procedure SingleCellCopyRetainsNativeDecimal;
    [Test] procedure SelectionCopyUsesCurrentBinding;
    [TestCase('Clear edit','False,False')] [TestCase('Clear insert','False,True')]
    [TestCase('Destroy edit','True,False')] [TestCase('Destroy insert','True,True')]
    procedure ClearingFilterNeverPostsPendingEdits(DestroyIt, Insert: Boolean);
  end;

implementation

uses System.Variants, System.JSON, System.Zip, System.IOUtils, Data.FmtBcd,
  FireDAC.Comp.Client, Vcl.DBGrids, Vcl.Grids,
  Vittix.Tests.TestData, Vittix.DBGrid.Controller, Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Filter.Engine, Vittix.DBGrid.Sort.Engine, Vittix.DBGrid.FooterPanel;

procedure TVittixReleaseStage2Tests.Prepare(FireDAC, IntegerField: Boolean);
begin
  FPosts:=0;
  if FireDAC then FData:=TFDMemTable.Create(nil) else FData:=TClientDataSet.Create(nil);
  with FData.FieldDefs.AddFieldDef do begin Name:='N';
    if IntegerField then DataType:=ftLargeint
    else begin DataType:=ftFMTBcd; Precision:=32; Size:=8 end;
  end;
  if FireDAC then TFDMemTable(FData).CreateDataSet else TClientDataSet(FData).CreateDataSet;
  FData.Append; if IntegerField then FData.Fields[0].AsLargeInt:=1
    else TFMTBCDField(FData.Fields[0]).AsBCD:=StrToBcd('1'); FData.Post;
  FGrid:=CreateHeadlessGrid(FData,FForm); FExporter:=TVittixDBGridExporter.Create(FGrid);
end;
procedure TVittixReleaseStage2Tests.TearDown;
begin FExporter.Free; FForm.Free; FData.Free end;
procedure TVittixReleaseStage2Tests.Value(const Literal: string);
begin FData.Edit;
  if FData.Fields[0].DataType=ftLargeint then FData.Fields[0].AsLargeInt:=StrToInt64(Literal)
  else TFMTBCDField(FData.Fields[0]).AsBCD:=StrToBcd(Literal,TFormatSettings.Invariant);
  FData.Post;
  if FData.Fields[0].DataType<>ftLargeint then
    Assert.AreEqual(0,Integer(BcdCompare(StrToBcd(Literal,TFormatSettings.Invariant),TFMTBCDField(FData.Fields[0]).AsBCD)),'Stored source representation')
  else Assert.AreEqual(StrToInt64(Literal),FData.Fields[0].AsLargeInt);
end;
procedure TVittixReleaseStage2Tests.BeforePost(Data: TDataSet);
begin Inc(FPosts) end;
procedure TVittixReleaseStage2Tests.RecordState(const Action: string; Expected: TDataSetState);
var FileName: string;
begin FileName:=GetEnvironmentVariable('VITTIX_STAGE2_LIFECYCLE_CAPTURE');
  if FileName<>'' then TFile.AppendAllText(FileName,Format('%s,expectedState=%d,actualState=%d,postCalls=%d',[Action,Ord(Expected),Ord(FData.State),FPosts])+sLineBreak);
end;
function TVittixReleaseStage2Tests.Sheet: string;
var M: TMemoryStream; Z: TZipFile; Bytes: TBytes;
begin M:=TMemoryStream.Create; Z:=TZipFile.Create;
  try FExporter.ExportToStream(M,vefExcelXLSX); M.Position:=0; Z.Open(M,zmRead);
    Z.Read('xl/worksheets/sheet1.xml',Bytes); Result:=TEncoding.UTF8.GetString(Bytes);
  finally Z.Free; M.Free end end;

procedure TVittixReleaseStage2Tests.NativeDecimalRaw(Format: Integer; FireDAC: Boolean);
const Literals: array[0..7] of string=('9007199254740993','-9007199254740993',
  '9223372036854775807','-9223372036854775808','1234567890.12345678',
  '-1234567890.12345678','0.00000001','123.123456');
var Literal,Text,Actual: string; Lines: TStringList; J: TJSONValue; V: TJSONValue;
  Start,Stop: Integer;
begin Prepare(FireDAC); Lines:=TStringList.Create;
  try for Literal in Literals do begin Value(Literal);
    Text:=FExporter.ExportToString(TVittixExportFormat(Format)); Actual:='';
    if Format in [0,1] then begin Lines.Text:=Text; Actual:=Trim(Lines[1]); end
    else if Format=4 then begin Start:=Pos('<N>',Text)+3; Stop:=Pos('</N>',Text); Actual:=Copy(Text,Start,Stop-Start) end
    else begin J:=TJSONObject.ParseJSONValue(Text);
      try Assert.IsNotNull(J); V:=TJSONArray(J).Items[0].GetValue<TJSONValue>('N');
        Assert.IsTrue(V is TJSONNumber,'JSON schema stays numeric'); Actual:=V.Value;
      finally J.Free end;
    end;
    Assert.AreEqual(0,Integer(BcdCompare(StrToBcd(Literal,TFormatSettings.Invariant),
      StrToBcd(Actual,TFormatSettings.Invariant))),Literal+' => '+Actual);
  end finally Lines.Free end;
end;

procedure TVittixReleaseStage2Tests.ExplicitDisplayRoundingRetainsIntegralDigits(Format: Integer; FireDAC: Boolean);
var Text: string;
begin Prepare(FireDAC); Value('9007199254740993.12345678'); FExporter.Options.ExportLocaleFormat:=True;
  FExporter.Options.FloatFormat:='0.00'; Text:=FExporter.ExportToString(TVittixExportFormat(Format));
  Assert.IsTrue(Text.Contains('9007199254740993.12'),Text);
end;
procedure TVittixReleaseStage2Tests.ApprovedXlsxCellPolicy(Kind: Integer; FireDAC: Boolean);
const Literals: array[0..5] of string=('123456789012345','9007199254740993',
  '9223372036854775807','0.00000001','123.123456','1234567890.12345678');
var Text: string;
begin Prepare(FireDAC); Value(Literals[Kind]); Text:=Sheet;
  if Kind in [1,2,5] then begin Assert.IsTrue(Text.Contains('<c r="A2" t="inlineStr">'),Text);
    Assert.IsTrue(Text.Contains(Literals[Kind]),Text) end
  else begin Assert.IsTrue(Text.Contains('<c r="A2" t="n">'),Text);
    Assert.IsTrue(Text.Contains('<v>'+Literals[Kind]),Text) end;
end;
procedure TVittixReleaseStage2Tests.Int64XlsxLimitsUseText(FireDAC: Boolean);
var Literal,Text: string;
begin Prepare(FireDAC,True);
  for Literal in ['9223372036854775807','-9223372036854775808'] do begin
    Value(Literal); Text:=Sheet; Assert.IsTrue(Text.Contains('<c r="A2" t="inlineStr">'),Text);
    Assert.IsTrue(Text.Contains(Literal),Text);
  end;
end;
procedure TVittixReleaseStage2Tests.ExportNeverPostsPendingEdits(Format: Integer; Insert: Boolean);
var M: TMemoryStream; Original: TDataSetState; Raised: Boolean;
begin Prepare; FData.BeforePost:=BeforePost;
  if Insert then FData.Append else FData.Edit; FData.Fields[0].AsString:='99'; Original:=FData.State;
  M:=TMemoryStream.Create;
  try Raised:=False; try FExporter.ExportToStream(M,TVittixExportFormat(Format)) except Raised:=True end;
    RecordState('export-'+IntToStr(Format),Original);
    Assert.AreEqual(0,FPosts,'Export posted the application edit'); Assert.IsTrue(Raised,'Pending edit must reject before traversal'); Assert.AreEqual(Original,FData.State); Assert.AreEqual(Int64(0),M.Size);
    Assert.IsTrue(FGrid.Enabled); Assert.IsFalse(FData.ControlsDisabled);
  finally M.Free end;
end;
procedure TVittixReleaseStage2Tests.FilterSortNeverPostsPendingEdits(Operation: Integer; Insert: Boolean);
var Filter: TVittixDBGridFilterEngine; Sort: TVittixDBGridSortEngine; State: TDataSetState; Raised: Boolean;
begin Prepare; FData.BeforePost:=BeforePost; Filter:=nil; Sort:=nil;
  FGrid.ColumnInfo[0].FilterText:='>0'; FGrid.ColumnInfo[0].HasFilter:=True;
  FGrid.ColumnInfo[0].SortOrder:=vsoAsc;
  if Insert then FData.Append else FData.Edit; FData.Fields[0].AsString:='99'; State:=FData.State;
  try Raised:=False;
    if Operation=0 then begin Filter:=TVittixDBGridFilterEngine.Create(FData,FGrid.ColumnInfo);
      try Filter.ApplyFilter except Raised:=True end end
    else begin Sort:=TVittixDBGridSortEngine.Create(FData,FGrid.ColumnInfo);
      try Sort.ApplySorting except Raised:=True end end;
    RecordState('filter-sort-'+IntToStr(Operation),State);
    Assert.AreEqual(0,FPosts,'Filter/sort posted the application edit'); Assert.IsTrue(Raised); Assert.AreEqual(State,FData.State);
  finally Filter.Free; Sort.Free end;
end;
procedure TVittixReleaseStage2Tests.SelectionFooterNeverPostsPendingEdits(Insert: Boolean);
var Footer: TVittixDBGridFooterPanel; State: TDataSetState;
begin Prepare; FGrid.Options:=FGrid.Options+[dgMultiSelect];
  FData.AppendRecord([2]); FData.First; FGrid.SelectedRows.CurrentRowSelected:=True;
  FData.Last; FGrid.SelectedRows.CurrentRowSelected:=True; Assert.AreEqual(2,FGrid.SelectedRows.Count);
  FData.BeforePost:=BeforePost; if Insert then FData.Append else FData.Edit;
  FData.Fields[0].AsString:='99'; State:=FData.State; Footer:=TVittixDBGridFooterPanel.Create(FForm);
  Footer.Attach(FGrid,FGrid.Controller.AggregationEngine);
  Footer.GetSelectionAggregateText(FGrid.Columns[0]); RecordState('selection-footer',State);
  Assert.AreEqual(0,FPosts,'Selection footer posted the application edit');
  Assert.IsFalse(Footer.SelectionAggregateActive); Assert.AreEqual('',Footer.GetSelectionAggregateText(FGrid.Columns[0])); Assert.AreEqual(State,FData.State);
end;
procedure TVittixReleaseStage2Tests.SelectionCopyNeverPostsPendingEdits(Insert: Boolean);
var State: TDataSetState; Raised: Boolean;
begin Prepare; FGrid.Options:=FGrid.Options+[dgMultiSelect];
  FData.AppendRecord([2]); FData.First; FGrid.SelectedRows.CurrentRowSelected:=True;
  FData.Last; FGrid.SelectedRows.CurrentRowSelected:=True; Assert.AreEqual(2,FGrid.SelectedRows.Count);
  FData.BeforePost:=BeforePost; if Insert then FData.Append else FData.Edit;
  FData.Fields[0].AsString:='99'; State:=FData.State;
  Raised:=False; try FExporter.BuildCopyText(False) except Raised:=True end;
  RecordState('selection-copy',State); Assert.AreEqual(0,FPosts,'Selection copy posted the application edit'); Assert.IsTrue(Raised); Assert.AreEqual(State,FData.State);
end;
procedure TVittixReleaseStage2Tests.SingleCellCopyRetainsNativeDecimal;
begin Prepare; Value('9007199254740993.12345678'); FGrid.SelectedField:=FData.Fields[0];
  Assert.AreEqual(0,Integer(BcdCompare(StrToBcd('9007199254740993.12345678',TFormatSettings.Invariant),
    StrToBcd(FExporter.BuildCopyText(False),TFormatSettings.Invariant))));
end;

procedure TVittixReleaseStage2Tests.SelectionCopyUsesCurrentBinding;
var Replacement: TClientDataSet; Text: string;
begin Prepare; Replacement:=TClientDataSet.Create(FForm);
  Replacement.FieldDefs.Add('N',ftLargeint); Replacement.CreateDataSet;
  Replacement.AppendRecord([10]); Replacement.AppendRecord([20]);
  FGrid.DataSource.DataSet:=Replacement; FGrid.Options:=FGrid.Options+[dgMultiSelect]; FGrid.ValidateRowSelection;
  Replacement.First; FGrid.SelectedRows.CurrentRowSelected:=True;
  Replacement.Last; FGrid.SelectedRows.CurrentRowSelected:=True;
  Assert.AreEqual(2,FGrid.SelectedRows.Count);
  Text:=FExporter.BuildCopyText(False);
  Assert.IsTrue(Text.Contains('10') and Text.Contains('20'),Text);
  Assert.AreEqual(Int64(20),Replacement.Fields[0].AsLargeInt);
end;
procedure TVittixReleaseStage2Tests.ClearingFilterNeverPostsPendingEdits(DestroyIt, Insert: Boolean);
var Filter: TVittixDBGridFilterEngine; State: TDataSetState;
begin Prepare; Filter:=TVittixDBGridFilterEngine.Create(FData,FGrid.ColumnInfo);
  try FGrid.ColumnInfo[0].FilterText:='>0'; FGrid.ColumnInfo[0].HasFilter:=True; Filter.ApplyFilter;
    FData.BeforePost:=BeforePost; if Insert then FData.Append else FData.Edit;
    FData.Fields[0].AsString:='99'; State:=FData.State;
    if DestroyIt then FreeAndNil(Filter)
    else try Filter.ClearFilter except on E: EInvalidOp do ; end;
    RecordState('clear-filter-'+BoolToStr(DestroyIt,True),State);
    Assert.AreEqual(0,FPosts); Assert.AreEqual(State,FData.State);
    FData.Cancel; Assert.IsFalse(FData.Filtered);
  finally if FData.State in dsEditModes then FData.Cancel; Filter.Free end;
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixReleaseStage2Tests);
end.
