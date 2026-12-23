unit Vittix.Tests.PDFPrint;

interface

uses System.Classes, System.SysUtils, Data.DB, Datasnap.DBClient, Vcl.Forms,
  DUnitX.TestFramework, Vittix.DBGrid, Vittix.DBGrid.Export.Engine,
  Vittix.DBGrid.Print.PDF;

type
  [TestFixture]
  TVittixPDFPrintTests = class
  private
    FForm: TForm;
    FGrid: TVittixDBGrid;
    FData: TClientDataSet;
    FExporter: TVittixDBGridExporter;
    FSource: TDataSource;
    procedure CancelPrint(Sender: TObject; Current, Total: Integer; var Cancel: Boolean);
    function BasicDocument(Count: Integer): TVittixPDFDocument;
    function Bytes(const Doc: TVittixPDFDocument; Options: TVittixPDFOptions): TBytes;
    function Expected(FirstRow, LastRow: Integer; Footer: Boolean = False): TBytes;
    function ExportBytes: TBytes;
    procedure SameBytes(const A, B: TBytes);
    procedure MustReject(const Doc: TVittixPDFDocument; Options: TVittixPDFOptions);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure NativeFileHasValidCrossReferencesAndRGBImage;
    [Test] procedure ExactIntegerAndCurrencyMatchLiteralDocument;
    [Test] procedure NativeBCDAndExactFooterMatchLiteralDocument;
    [Test] procedure SelectedRowsScopeMatchesOnlySelection;
    [Test] procedure WriterCancellationBeforeCommitKeepsStream;
    [Test] procedure NativeRasterStartsWithTitleAndEndsWithPageNumber;
    [Test] procedure FilteredScopeMatchesRowsAndTotals;
    [Test] procedure EntireScopeIgnoresFilterAndMatchesTotals;
    [Test] procedure CurrentPagePreservesSourcePosition;
    [Test] procedure DefaultScopeHonorsFilteredOnlyFalse;
    [Test] procedure ExcludedAndHiddenColumnsAreOmitted;
    [Test] procedure CaptionsAndBandPathsReachPrintedPages;
    [Test] procedure CancelledFileKeepsExistingTarget;
    [Test] procedure CancelledStreamKeepsExistingBytes;
    [Test] procedure LayoutFailureKeepsExistingStream;
    [Test] procedure ReuseAfterCancelSucceeds;
    [Test] procedure EditingSourceIsNeverPosted;
    [Test] procedure BinaryStringExportIsRejected;
    [Test] procedure EmptyDatasetStillHasOnePage;
    [Test] procedure WrappedRowsPaginateWithRepeatedHeaders;
    [Test] procedure FooterCanOccupyItsOwnPage;
    [Test] procedure OversizedRowRaisesInsteadOfClipping;
    [Test] procedure NumericColumnsCannotSilentlyClip;
    [Test] procedure MaxRowsWithFooterIsRejected;
    [Test] procedure RowLimitProducesMatchingSubset;
    [Test] procedure PageLimitRaisesBeforeOutput;
    [Test] procedure ColumnShapeIsValidated;
    [Test] procedure CellTextLimitIsValidated;
    [Test] procedure ControlsInTextAreRejected;
    [Test] procedure HeadersCanBeOmitted;
    [Test] procedure UnicodeAndLiteralAmpersandsProduceNativeSamples;
    [TestCase('A4 Portrait','0,0,595,842')]
    [TestCase('A4 Landscape','0,1,842,595')]
    [TestCase('Letter Portrait','1,0,612,792')]
    [TestCase('Letter Landscape','1,1,792,612')]
    procedure PaperDimensions(Paper, Orientation, Width, Height: Integer);
    [TestCase('Low DPI','0')] [TestCase('High DPI','1')]
    [TestCase('Small Font','2')] [TestCase('Large Font','3')]
    [TestCase('Small Margin','4')] [TestCase('Large Margin','5')]
    [TestCase('Zero Pages','6')] [TestCase('Excess Pages','7')]
    [TestCase('Blank Font','8')] [TestCase('Long Title','9')]
    procedure InvalidOptionsAreRejected(Kind: Integer);
    [Test] procedure OptionsAssignmentCopiesEverySetting;
  end;

implementation

uses System.Types, System.IOUtils, System.RegularExpressions, System.ZLib,
  Vcl.DBGrids, Vittix.DBGrid.ColumnInfo, Vittix.DBGrid.Controller,
  Vittix.DBGrid.Provider, Vittix.DBGrid.Exact.Aggregation, Data.FmtBcd, Vcl.Grids;

procedure TVittixPDFPrintTests.Setup;
begin
  FForm:=TForm.Create(nil); FData:=TClientDataSet.Create(FForm);
  FData.FieldDefs.Add('ID',ftLargeint);
  FData.FieldDefs.Add('Description',ftWideString,512);
  FData.FieldDefs.Add('Amount',ftCurrency); FData.CreateDataSet;
  FData.Append; FData.Fields[0].AsLargeInt:=9007199254740993;
  FData.Fields[1].AsString:='Alpha & Beta'; FData.Fields[2].AsCurrency:=1234.5678; FData.Post;
  FData.AppendRecord([2,'Second row',Currency(10.25)]); FData.First;
  TNumericField(FData.Fields[2]).DisplayFormat:='0.0000';
  FSource:=TDataSource.Create(FForm); FSource.DataSet:=FData;
  FGrid:=TVittixDBGrid.Create(FForm); FGrid.Parent:=FForm; FGrid.DataSource:=FSource;
  with FGrid.ColumnInfo.FindByFieldName('Amount') do begin AggregationType:=vatSum; DisplayFormat:='0.0000' end;
  FGrid.Columns[0].Width:=150; FGrid.Columns[1].Width:=240; FGrid.Columns[2].Width:=150;
  FExporter:=TVittixDBGridExporter.Create(FGrid);
  FExporter.PDFOptions.DPI:=96;
end;

procedure TVittixPDFPrintTests.TearDown;
begin FExporter.Free; FForm.Free end;

procedure TVittixPDFPrintTests.CancelPrint(Sender: TObject; Current, Total: Integer; var Cancel: Boolean);
begin Cancel:=True end;

function TVittixPDFPrintTests.Bytes(const Doc: TVittixPDFDocument; Options: TVittixPDFOptions): TBytes;
var S: TMemoryStream;
begin
  S:=TMemoryStream.Create;
  try TVittixPDFPrinter.Write(S,Doc,Options); SetLength(Result,S.Size);
    S.Position:=0; if S.Size>0 then S.ReadBuffer(Result[0],Length(Result));
  finally S.Free end;
end;

function TVittixPDFPrintTests.ExportBytes: TBytes;
var S: TMemoryStream;
begin S:=TMemoryStream.Create;
  try FExporter.ExportToStream(S,vefPDF); SetLength(Result,S.Size); S.Position:=0;
    if S.Size>0 then S.ReadBuffer(Result[0],Length(Result));
  finally S.Free end end;

procedure TVittixPDFPrintTests.SameBytes(const A,B: TBytes);
begin Assert.AreEqual(Length(A),Length(B)); Assert.IsTrue(CompareMem(@A[0],@B[0],Length(A))) end;

function TVittixPDFPrintTests.Expected(FirstRow,LastRow: Integer; Footer: Boolean): TBytes;
var Doc: TVittixPDFDocument; I,J: Integer;
begin
  Doc:=Default(TVittixPDFDocument); Doc.IncludeHeaders:=FExporter.Options.IncludeHeaders;
  SetLength(Doc.Columns,3);
  for I:=0 to 2 do
  begin Doc.Columns[I].Caption:=FGrid.Columns[I].Title.Caption;
    Doc.Columns[I].Width:=FGrid.Columns[I].Width; Doc.Columns[I].Alignment:=FGrid.Columns[I].Alignment;
    Doc.Columns[I].Numeric:=I<>1;
    if FGrid.ColumnBandsVisible then Doc.Columns[I].BandPath:=FGrid.ColumnInfo[I].HeaderBandPath;
  end;
  SetLength(Doc.Rows,LastRow-FirstRow+1);
  for J:=FirstRow to LastRow do
  begin SetLength(Doc.Rows[J-FirstRow],3);
    if J=0 then begin Doc.Rows[J-FirstRow][0]:='9007199254740993'; Doc.Rows[J-FirstRow][1]:='Alpha & Beta'; Doc.Rows[J-FirstRow][2]:='1234.5678' end
    else begin Doc.Rows[J-FirstRow][0]:='2'; Doc.Rows[J-FirstRow][1]:='Second row'; Doc.Rows[J-FirstRow][2]:='10.2500' end;
  end;
  if Footer then
  begin SetLength(Doc.Footer,3); Doc.Footer[2]:='1244.8178';
    if FirstRow=LastRow then
      if FirstRow=0 then Doc.Footer[2]:='1234.5678' else Doc.Footer[2]:='10.2500';
  end;
  Result:=Bytes(Doc,FExporter.PDFOptions);
end;

function TVittixPDFPrintTests.BasicDocument(Count: Integer): TVittixPDFDocument;
var I: Integer;
begin
  Result:=Default(TVittixPDFDocument); Result.IncludeHeaders:=True;
  SetLength(Result.Columns,2); Result.Columns[0].Caption:='Record'; Result.Columns[0].Width:=90;
  Result.Columns[0].Numeric:=True; Result.Columns[0].Alignment:=taRightJustify;
  Result.Columns[1].Caption:='Description'; Result.Columns[1].Width:=240;
  Result.Columns[0].BandPath:='Report'; Result.Columns[1].BandPath:='Report';
  SetLength(Result.Rows,Count);
  for I:=0 to Count-1 do begin SetLength(Result.Rows[I],2); Result.Rows[I][0]:=IntToStr(I+1);
    Result.Rows[I][1]:='First line'+#13#10+'Second line: Alpha & Beta'; end;
end;

procedure TVittixPDFPrintTests.MustReject(const Doc: TVittixPDFDocument; Options: TVittixPDFOptions);
var S: TMemoryStream;
begin S:=TMemoryStream.Create;
  try Assert.WillRaise(procedure begin TVittixPDFPrinter.Write(S,Doc,Options) end,EVittixPDFError);
    Assert.AreEqual(Int64(0),S.Size);
  finally S.Free end end;

procedure TVittixPDFPrintTests.NativeFileHasValidCrossReferencesAndRGBImage;
var Data, Raw: TBytes; Text,Entry: string; I,Offset,Start,N: Integer;
  Lines: TArray<string>; Enc: TEncoding; S, D: TMemoryStream; Z: TDecompressionStream;
begin
  Data:=Bytes(BasicDocument(1),FExporter.PDFOptions); Enc:=TEncoding.GetEncoding(28591);
  try Text:=Enc.GetString(Data); finally Enc.Free end;
  Assert.IsTrue(Text.StartsWith('%PDF-1.4')); Assert.IsTrue(Text.EndsWith('%%EOF'#10));
  Start:=StrToInt(TRegEx.Match(Text,'startxref\n(\d+)').Groups[1].Value);
  Assert.AreEqual('xref',Copy(Text,Start+1,4));
  Lines:=Copy(Text,Start+1).Split([#10]); N:=StrToInt(Lines[1].Split([' '])[1]);
  for I:=1 to N-1 do begin Entry:=Lines[I+2]; Offset:=StrToInt(Copy(Entry,1,10));
    Assert.AreEqual(IntToStr(I)+' 0 obj',Copy(Text,Offset+1,Length(IntToStr(I))+6)); end;
  Start:=Pos('stream'#10,Text)+Length('stream'#10)-1;
  S:=TMemoryStream.Create; D:=TMemoryStream.Create;
  try S.WriteBuffer(Data[Start],Length(Data)-Start); S.Position:=0;
    Z:=TDecompressionStream.Create(S);
    try D.CopyFrom(Z,0) finally Z.Free end;
    SetLength(Raw,D.Size); D.Position:=0; D.ReadBuffer(Raw[0],Length(Raw));
    Assert.AreEqual(793*1123*3,Integer(Length(Raw)));
    Assert.AreEqual(Byte(255),Raw[0]); Assert.AreEqual(Byte(255),Raw[1]); Assert.AreEqual(Byte(255),Raw[2]);
    Assert.IsTrue(TRegEx.IsMatch(Text,'/ColorSpace /DeviceRGB /BitsPerComponent 8 /Filter /FlateDecode'));
  finally D.Free; S.Free end;
end;

procedure TVittixPDFPrintTests.ExactIntegerAndCurrencyMatchLiteralDocument;
begin SameBytes(Expected(0,1),ExportBytes) end;
procedure TVittixPDFPrintTests.NativeBCDAndExactFooterMatchLiteralDocument;
var Doc: TVittixPDFDocument;
begin
  FGrid.Controller.Active:=False; FGrid.ColumnInfo.Clear;
  FGrid.Controller.AggregationNumericMode:=vanExact;
  FData.Close; FData.FieldDefs.Clear;
  with FData.FieldDefs.AddFieldDef do begin Name:='ExactValue'; DataType:=ftFMTBcd; Precision:=32; Size:=8 end;
  FData.CreateDataSet; FData.Append;
  TFMTBCDField(FData.Fields[0]).AsBCD:=StrToBcd('9007199254740993.12345678',TFormatSettings.Invariant); FData.Post;
  FGrid.Columns.Clear; FGrid.Columns.Add.FieldName:='ExactValue'; FGrid.Columns[0].Width:=250;
  FGrid.ColumnInfo.Clear;
  with FGrid.ColumnInfo.Add do begin FieldName:='ExactValue'; AggregationType:=vatSum; DisplayFormat:='0.00000000' end;
  TNumericField(FData.Fields[0]).DisplayFormat:='0.00000000';
  FGrid.Controller.AggregationNumericMode:=vanExact; FGrid.Controller.Active:=True; FExporter.Options.IncludeFooter:=True;
  Doc:=Default(TVittixPDFDocument); Doc.IncludeHeaders:=True; SetLength(Doc.Columns,1);
  Doc.Columns[0].Caption:=FGrid.Columns[0].Title.Caption; Doc.Columns[0].Width:=250;
  Doc.Columns[0].Alignment:=FGrid.Columns[0].Alignment; Doc.Columns[0].Numeric:=True;
  SetLength(Doc.Rows,1); SetLength(Doc.Rows[0],1); Doc.Rows[0][0]:='9007199254740993.12345678';
  SetLength(Doc.Footer,1); Doc.Footer[0]:=Doc.Rows[0][0]; SameBytes(Bytes(Doc,FExporter.PDFOptions),ExportBytes);
end;
procedure TVittixPDFPrintTests.SelectedRowsScopeMatchesOnlySelection;
begin
  FGrid.Options:=FGrid.Options+[dgMultiSelect]; FData.Last; FGrid.SelectedRows.CurrentRowSelected:=True;
  FExporter.Options.Scope:=vdsSelectedRows; SameBytes(Expected(1,1),ExportBytes);
  Assert.AreEqual(Int64(2),FData.Fields[0].AsLargeInt);
end;
procedure TVittixPDFPrintTests.WriterCancellationBeforeCommitKeepsStream;
var S: TStringStream; Doc: TVittixPDFDocument;
begin
  S:=TStringStream.Create('keep'); Doc:=BasicDocument(1);
  try Assert.WillRaise(procedure begin TVittixPDFPrinter.Write(S,Doc,FExporter.PDFOptions,
    procedure(Current,Total: Integer) begin if (Total=1) and (Current=1) then raise EAbort.Create('cancel') end) end,EAbort);
    Assert.AreEqual('keep',S.DataString);
  finally S.Free end;
end;
procedure TVittixPDFPrintTests.NativeRasterStartsWithTitleAndEndsWithPageNumber;
var Data: TBytes; Text: string; Enc: TEncoding; Start,X,Y,TopInk,BottomInk: Integer;
  Input,Output: TMemoryStream; Z: TDecompressionStream; Raw: TBytes;
begin
  Data:=Bytes(BasicDocument(1),FExporter.PDFOptions); Enc:=TEncoding.GetEncoding(28591);
  try Text:=Enc.GetString(Data) finally Enc.Free end;
  Start:=Pos('stream'#10,Text)+Length('stream'#10)-1;
  Input:=TMemoryStream.Create; Output:=TMemoryStream.Create;
  try Input.WriteBuffer(Data[Start],Length(Data)-Start); Input.Position:=0; Z:=TDecompressionStream.Create(Input);
    try Output.CopyFrom(Z,0) finally Z.Free end;
    SetLength(Raw,Output.Size); Output.Position:=0; Output.ReadBuffer(Raw[0],Length(Raw));
    TopInk:=0; BottomInk:=0;
    // Title is left-aligned near the top; page numbering is right-aligned below the body.
    for Y:=45 to 65 do for X:=45 to 250 do if Raw[(Y*793+X)*3]<128 then Inc(TopInk);
    for Y:=1060 to 1080 do for X:=600 to 750 do if Raw[(Y*793+X)*3]<128 then Inc(BottomInk);
    Assert.IsTrue(TopInk>20); Assert.IsTrue(BottomInk>20);
  finally Output.Free; Input.Free end;
end;
procedure TVittixPDFPrintTests.FilteredScopeMatchesRowsAndTotals;
begin FData.Filter:='ID = 2'; FData.Filtered:=True; FExporter.Options.IncludeFooter:=True;
  SameBytes(Expected(1,1,True),ExportBytes); Assert.IsTrue(FData.Filtered); Assert.AreEqual(Int64(2),FData.Fields[0].AsLargeInt) end;
procedure TVittixPDFPrintTests.EntireScopeIgnoresFilterAndMatchesTotals;
begin FData.Filter:='ID = 2'; FData.Filtered:=True; FExporter.Options.Scope:=vdsEntireDataset; FExporter.Options.IncludeFooter:=True;
  SameBytes(Expected(0,1,True),ExportBytes); Assert.IsTrue(FData.Filtered); Assert.AreEqual(Int64(2),FData.Fields[0].AsLargeInt) end;
procedure TVittixPDFPrintTests.CurrentPagePreservesSourcePosition;
begin FData.Last; FExporter.Options.Scope:=vdsCurrentPage; SameBytes(Expected(0,1),ExportBytes);
  Assert.AreEqual(Int64(2),FData.Fields[0].AsLargeInt); Assert.IsTrue(FGrid.Enabled); Assert.IsFalse(FData.ControlsDisabled) end;
procedure TVittixPDFPrintTests.DefaultScopeHonorsFilteredOnlyFalse;
begin FData.Filter:='ID = 2'; FData.Filtered:=True; FExporter.Options.ExportFilteredOnly:=False;
  SameBytes(Expected(0,1),ExportBytes); Assert.IsTrue(FData.Filtered) end;
procedure TVittixPDFPrintTests.ExcludedAndHiddenColumnsAreOmitted;
var Doc: TVittixPDFDocument;
begin FGrid.Columns[1].Visible:=False; FGrid.ColumnInfo[2].ExportInclude:=False;
  Doc:=Default(TVittixPDFDocument); Doc.IncludeHeaders:=True; SetLength(Doc.Columns,1);
  Doc.Columns[0].Caption:='ID'; Doc.Columns[0].Width:=150; Doc.Columns[0].Alignment:=taRightJustify; Doc.Columns[0].Numeric:=True;
  SetLength(Doc.Rows,2); SetLength(Doc.Rows[0],1); SetLength(Doc.Rows[1],1);
  Doc.Rows[0][0]:='9007199254740993'; Doc.Rows[1][0]:='2'; SameBytes(Bytes(Doc,FExporter.PDFOptions),ExportBytes) end;
procedure TVittixPDFPrintTests.CaptionsAndBandPathsReachPrintedPages;
var Before: TBytes;
begin Before:=ExportBytes; FGrid.ColumnBandsVisible:=True;
  FGrid.ColumnInfo[0].HeaderBandPath:='Identifiers'; FGrid.ColumnInfo[1].HeaderBandPath:='Details/Name';
  SameBytes(Expected(0,1),ExportBytes); Assert.IsTrue(Length(Before)<>Length(ExportBytes));
  FGrid.ColumnInfo[1].ExportCaption:='Custom caption'; Assert.IsTrue(Length(Before)<>Length(ExportBytes)) end;
procedure TVittixPDFPrintTests.CancelledFileKeepsExistingTarget;
var Name: string;
begin Name:=TPath.GetTempFileName;
  try TFile.WriteAllText(Name,'keep me'); FExporter.OnProgress:=CancelPrint;
    Assert.WillRaise(procedure begin FExporter.ExportToPDF(Name) end,EAbort);
    Assert.AreEqual('keep me',TFile.ReadAllText(Name)); Assert.IsTrue(FGrid.Enabled);
  finally TFile.Delete(Name) end end;
procedure TVittixPDFPrintTests.CancelledStreamKeepsExistingBytes;
var S: TStringStream;
begin S:=TStringStream.Create('keep me'); FExporter.OnProgress:=CancelPrint;
  try Assert.WillRaise(procedure begin FExporter.ExportToStream(S,vefPDF) end,EAbort);
    Assert.AreEqual('keep me',S.DataString);
  finally S.Free end end;
procedure TVittixPDFPrintTests.LayoutFailureKeepsExistingStream;
var S: TStringStream;
begin S:=TStringStream.Create('keep me'); FExporter.PDFOptions.DPI:=1;
  try Assert.WillRaise(procedure begin FExporter.ExportToStream(S,vefPDF) end,EVittixPDFError);
    Assert.AreEqual('keep me',S.DataString);
  finally S.Free end end;
procedure TVittixPDFPrintTests.ReuseAfterCancelSucceeds;
begin FExporter.OnProgress:=CancelPrint;
  Assert.WillRaise(procedure begin ExportBytes end,EAbort); FExporter.OnProgress:=nil;
  SameBytes(Expected(0,1),ExportBytes) end;
procedure TVittixPDFPrintTests.EditingSourceIsNeverPosted;
begin FData.Edit; FData.Fields[1].AsString:='unsaved';
  Assert.WillRaise(procedure begin ExportBytes end); Assert.AreEqual(dsEdit,FData.State);
  Assert.AreEqual('unsaved',FData.Fields[1].AsString) end;
procedure TVittixPDFPrintTests.BinaryStringExportIsRejected;
begin Assert.WillRaise(procedure begin FExporter.ExportToString(vefPDF) end,EVittixExportError) end;
procedure TVittixPDFPrintTests.EmptyDatasetStillHasOnePage;
var Data: TBytes;
begin FData.EmptyDataSet; Data:=ExportBytes; Assert.IsTrue(TEncoding.ASCII.GetString(Data).Contains('/Count 1 ')) end;
procedure TVittixPDFPrintTests.WrappedRowsPaginateWithRepeatedHeaders;
var Data: TBytes; Text: string; Count: Integer;
begin Data:=Bytes(BasicDocument(100),FExporter.PDFOptions); Text:=TEncoding.ASCII.GetString(Data);
  Count:=StrToInt(TRegEx.Match(Text,'/Count (\d+)').Groups[1].Value);
  Assert.IsTrue(Count>2); Assert.AreEqual(Count,TRegEx.Matches(Text,'/Subtype /Image').Count);
  Assert.AreEqual(Count,TRegEx.Matches(Text,'/MediaBox').Count) end;
procedure TVittixPDFPrintTests.FooterCanOccupyItsOwnPage;
var Doc: TVittixPDFDocument; I: Integer; Before,After: string; Found: Boolean;
begin Found:=False;
  for I:=15 to 40 do begin Doc:=BasicDocument(I); Before:=TEncoding.ASCII.GetString(Bytes(Doc,FExporter.PDFOptions));
    SetLength(Doc.Footer,2); Doc.Footer[1]:=StringOfChar('x',1)+StringOfChar(#10,6)+'Totals';
    After:=TEncoding.ASCII.GetString(Bytes(Doc,FExporter.PDFOptions));
    if TRegEx.Match(Before,'/Count (\d+)').Value<>TRegEx.Match(After,'/Count (\d+)').Value then begin Found:=True; Break end;
  end; Assert.IsTrue(Found) end;
procedure TVittixPDFPrintTests.OversizedRowRaisesInsteadOfClipping;
var Doc: TVittixPDFDocument;
begin Doc:=BasicDocument(1); Doc.Rows[0][1]:=StringOfChar(#10,200)+'End'; MustReject(Doc,FExporter.PDFOptions) end;
procedure TVittixPDFPrintTests.NumericColumnsCannotSilentlyClip;
var Doc: TVittixPDFDocument;
begin Doc:=BasicDocument(1); Doc.Rows[0][0]:=StringOfChar('9',200); MustReject(Doc,FExporter.PDFOptions) end;
procedure TVittixPDFPrintTests.MaxRowsWithFooterIsRejected;
begin FExporter.Options.MaxRows:=1; FExporter.Options.IncludeFooter:=True;
  Assert.WillRaise(procedure begin ExportBytes end,EVittixExportError) end;
procedure TVittixPDFPrintTests.RowLimitProducesMatchingSubset;
begin FExporter.Options.MaxRows:=1; SameBytes(Expected(0,0),ExportBytes) end;
procedure TVittixPDFPrintTests.PageLimitRaisesBeforeOutput;
begin FExporter.PDFOptions.MaxPages:=1; MustReject(BasicDocument(100),FExporter.PDFOptions) end;
procedure TVittixPDFPrintTests.ColumnShapeIsValidated;
var Doc: TVittixPDFDocument;
begin Doc:=BasicDocument(1); SetLength(Doc.Rows[0],1); MustReject(Doc,FExporter.PDFOptions);
  SetLength(Doc.Columns,0); MustReject(Doc,FExporter.PDFOptions) end;
procedure TVittixPDFPrintTests.CellTextLimitIsValidated;
var Doc: TVittixPDFDocument;
begin Doc:=BasicDocument(1); Doc.Rows[0][1]:=StringOfChar('a',65537); MustReject(Doc,FExporter.PDFOptions) end;
procedure TVittixPDFPrintTests.ControlsInTextAreRejected;
var Doc: TVittixPDFDocument;
begin Doc:=BasicDocument(1); Doc.Rows[0][1]:='bad'#0'text'; MustReject(Doc,FExporter.PDFOptions) end;
procedure TVittixPDFPrintTests.HeadersCanBeOmitted;
begin FExporter.Options.IncludeHeaders:=False; SameBytes(Expected(0,1),ExportBytes) end;
procedure TVittixPDFPrintTests.UnicodeAndLiteralAmpersandsProduceNativeSamples;
var Doc: TVittixPDFDocument; Dir,Name: string; S: TFileStream; Data: TBytes;
begin
  Doc:=BasicDocument(75); Doc.Columns[0].Caption:='No.'; Doc.Columns[1].Caption:='Customer / notes';
  Doc.Rows[0][1]:='Caf'+WideChar($00E9)+' - '+WideChar($0391)+WideChar($03B8)+WideChar($03AE)+WideChar($03BD)+WideChar($03B1)+
    ' - '+WideChar($20B9)+' 1,234.5678'+#13#10+'R&D: literal ampersand, second line';
  Doc.Rows[1][1]:='Wrapped notes: '+StringOfChar(' ',3)+'A customer message with enough words to wrap naturally across the available column width. '+
    'All the text remains on the page and the next record starts below it.';
  SetLength(Doc.Footer,2); Doc.Footer[1]:='75 records - end of report';
  FExporter.PDFOptions.Title:='Vittix grid PDF - Unicode, wrapping and repeated bands';
  FExporter.PDFOptions.DPI:=200;
  Data:=Bytes(Doc,FExporter.PDFOptions); Assert.IsTrue(Length(Data)>10000);
  Dir:=GetEnvironmentVariable('VITTIX_PDF_ARTIFACT');
  if Dir<>'' then
  begin ForceDirectories(Dir); Name:=TPath.Combine(Dir,'grid-print.pdf'); S:=TFileStream.Create(Name,fmCreate);
    try S.WriteBuffer(Data[0],Length(Data)) finally S.Free end;
    FExporter.PDFOptions.Paper:=vppLetter; FExporter.PDFOptions.Orientation:=vpoLandscape;
    Data:=Bytes(Doc,FExporter.PDFOptions); TFile.WriteAllBytes(TPath.Combine(Dir,'grid-print-letter-landscape.pdf'),Data);
  end;
end;
procedure TVittixPDFPrintTests.PaperDimensions(Paper,Orientation,Width,Height: Integer);
begin FExporter.PDFOptions.Paper:=TVittixPDFPaper(Paper); FExporter.PDFOptions.Orientation:=TVittixPDFOrientation(Orientation);
  Assert.IsTrue(TEncoding.ASCII.GetString(Bytes(BasicDocument(1),FExporter.PDFOptions)).Contains(
    '/MediaBox [0 0 '+IntToStr(Width)+' '+IntToStr(Height)+']')) end;
procedure TVittixPDFPrintTests.InvalidOptionsAreRejected(Kind: Integer);
begin
  case Kind of
    0: FExporter.PDFOptions.DPI:=95; 1: FExporter.PDFOptions.DPI:=301;
    2: FExporter.PDFOptions.FontSize:=5; 3: FExporter.PDFOptions.FontSize:=25;
    4: FExporter.PDFOptions.MarginMM:=4; 5: FExporter.PDFOptions.MarginMM:=51;
    6: FExporter.PDFOptions.MaxPages:=0; 7: FExporter.PDFOptions.MaxPages:=10001;
    8: FExporter.PDFOptions.FontName:=''; 9: FExporter.PDFOptions.Title:=StringOfChar('x',1025);
  end; MustReject(BasicDocument(1),FExporter.PDFOptions);
end;
procedure TVittixPDFPrintTests.OptionsAssignmentCopiesEverySetting;
var O: TVittixPDFOptions;
begin O:=TVittixPDFOptions.Create;
  try FExporter.PDFOptions.Paper:=vppLetter; FExporter.PDFOptions.Orientation:=vpoLandscape;
    FExporter.PDFOptions.FontSize:=12; FExporter.PDFOptions.MarginMM:=20;
    FExporter.PDFOptions.MaxPages:=5; FExporter.PDFOptions.Title:='Custom'; FExporter.PDFOptions.FontName:='Arial';
    O.Assign(FExporter.PDFOptions); SameBytes(Bytes(BasicDocument(3),O),Bytes(BasicDocument(3),FExporter.PDFOptions));
    Assert.AreEqual(5,O.MaxPages);
  finally O.Free end end;

initialization
  TDUnitX.RegisterTestFixture(TVittixPDFPrintTests);
end.
