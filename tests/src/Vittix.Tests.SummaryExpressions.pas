unit Vittix.Tests.SummaryExpressions;

interface

uses System.Classes, System.SysUtils, System.Types, System.Variants,
  Data.DB, Data.FmtBcd, Datasnap.DBClient, FireDAC.Comp.Client,
  Vcl.Forms, Vcl.Graphics, DUnitX.TestFramework,
  Vittix.DBGrid, Vittix.DBGrid.ColumnInfo, Vittix.DBGrid.Controller,
  Vittix.DBGrid.Aggregation.Engine, Vittix.DBGrid.Exact.Aggregation,
  Vittix.DBGrid.Summary.Expressions, Vittix.DBGrid.Provider, Vittix.DBGrid.Layout,
  Vittix.DBGrid.Grouping;

type
  [TestFixture]
  TVittixSummaryExpressionTests = class
  private
    FData: TDataSet;
    FColumns: TVittixDBGridColumns;
    FEngine: TVittixDBGridAggregationEngine;
    FForm: TForm;
    FGrid: TVittixDBGrid;
    FFormatted: string;
    FObservedPending: Boolean;
    procedure ObservePending(Data: TDataSet; Error: EDatabaseError; var Action: TDataAction);
    procedure FormatSummary(Sender: TObject; Info: TVittixDBGridColumnInfo;
      AggType: TVittixAggregationType; Value: Variant; var Text: string);
    procedure Prepare(FireDAC: Boolean = False);
    function Calculate(const Text: string; Scale: Integer = -1): TVittixExactAggregateResult;
    function Value(const Text: string; Scale: Integer = -1): string;
    procedure AttachGrid;
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [TestCase('Precedence', '1+2*3,7')]
    [TestCase('Parentheses', '(1+2)*3,9')]
    [TestCase('Unary', '-(2+3)/2,-2.5')]
    [TestCase('Subtract negative', '1--2,3')]
    [TestCase('Zero', '-0*123,0')]
    [TestCase('Decimal add', '0.1+0.2,0.3')]
    [TestCase('Decimal multiply', '1.2345*2,2.469')]
    [TestCase('Mixed scales', '10000000000000000000000000000000000+0.0000000000000000000000000001,10000000000000000000000000000000000.0000000000000000000000000001')]
    [TestCase('Division', '1/8,0.125')]
    [TestCase('Left associativity', '8/2/2,2')]
    [TestCase('Double unary', '--5,5')]
    [TestCase('Negative difference', '0.1-1.2345,-1.1345')]
    [TestCase('Product carry', '99999*99999,9999800001')]
    [TestCase('Scale division', '1.2/0.03,40')]
    [TestCase('Positive quotient', '-12.5/-0.5,25')]
    [TestCase('Zero quotient', '0/1,0')]
    [TestCase('Negative product', '-1.25*1.2,-1.5')]
    procedure ArithmeticLiterals(const Expression, Expected: string);
    [TestCase('Sum', 'SUM(Qty),5')]
    [TestCase('Average', 'AVG(Qty),2.5')]
    [TestCase('Minimum', 'MIN(Qty),2')]
    [TestCase('Maximum', 'MAX(Qty),3')]
    [TestCase('Count rows', 'COUNT(*),3')]
    [TestCase('Count field', 'COUNT(Qty),2')]
    [TestCase('Count text', 'COUNT([Name]),2')]
    [TestCase('Count row expression', 'COUNT(Qty*Price),2')]
    [TestCase('Products', 'SUM([Qty]*[Price]),9.969')]
    [TestCase('Difference', 'SUM(Price)-SUM(Cost),7.43449997')]
    [TestCase('Ratio', 'SUM(Qty*Price)/SUM(Qty),1.9938')]
    [TestCase('Large integers', 'SUM(Amount),18014398509481988')]
    [TestCase('Native decimals', 'SUM(Cost),0.30000003')]
    [TestCase('Case and whitespace', ' sum ( qty ) + 1 ,6')]
    procedure AggregateGrammar(const Expression, Expected: string);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure NativeSourcesAndLegacyExactModes(FireDAC: Boolean);
    [Test] procedure DivisionUsesExplicitHalfAwayRounding;
    [Test] procedure RefreshCalculatesAFormulaSetInCode;
    [TestCase('Bad token', '0')]
    [TestCase('Exponent', '1')]
    [TestCase('Grouping separator', '2')]
    [TestCase('Unknown field', '3')]
    [TestCase('Nested aggregate', '4')]
    [TestCase('Unknown function', '5')]
    [TestCase('Unaggregated field', '6')]
    [TestCase('Missing close', '7')]
    [TestCase('Trailing text', '8')]
    [TestCase('Empty input', '9')]
    [TestCase('Injection', '10')]
    [TestCase('Divide zero', '11')]
    procedure InvalidProgramsDoNotPublishNumbers(CaseIndex: Integer);
    [Test] procedure DecimalDomainOverflowNeverWraps;
    [Test] procedure EmptyAndAllNullSqlSemantics;
    [Test] procedure FilterPredicateAndBookmarkArePreserved;
    [Test] procedure ExpressionsAndBuiltinsShareOneScan;
    [Test] procedure DefinitionChangesInvalidateCachedResults;
    [Test] procedure EditDoesNotPostAndClearsOldResults;
    [Test] procedure CloseAndDestroyedSourceInvalidate;
    [Test] procedure IncrementalFallbackDoesNotServeStaleExpression;
    [Test] procedure IndependentColumnsKeepIndependentErrorStates;
    [Test] procedure ParserResourceLimits;
    [Test] procedure NonNumericFieldsAreUnsupported;
    [Test] procedure NativeFloatFieldsAreExplicitlyUnsupported;
    [Test] procedure DeepNativeDecimalArithmetic;
    [TestCase('Filtered', 'False')]
    [TestCase('Entire', 'True')]
    procedure ExplicitLocalScopesMatchExpressions(Entire: Boolean);
    [Test] procedure CustomNumericGettersAreNeverRead;
    [Test] procedure RestoreFailureBalancesControlsAndInvalidates;
    [Test] procedure DisplayFormatAndLiteralPrecision;
    [Test] procedure MetadataAssignAndDfmRoundTrip;
    [Test] procedure LayoutJsonRoundTrip;
    [Test] procedure ExplicitSelectedScopeUsesCheckedRows;
    [Test] procedure GroupSubtotalExpressions;
    [Test] procedure BuiltinChoiceClearsExpression;
    [Test] procedure ServerModeRejectsClientExpression;
    [Test] procedure ExplicitExportFooterUsesExpression;
    [Test] procedure ScopedSourceValidationPrecedesCopy;
    [Test] procedure AutomaticSelectionOverlayKeepsFormulaScope;
    [Test] procedure FooterCanClearAnExpression;
    [Test] procedure NativeExpressionFooterRendering;
    [Test] procedure OutputScaleChangeInvalidatesCachedFormula;
    [Test] procedure FormulaDoesNotHidePendingNativeMutation;
  end;

implementation

uses Vittix.Tests.TestData, Vittix.DBGrid.Export.Engine, System.JSON,
  Vittix.DBGrid.FooterPanel, Vcl.Imaging.pngimage;

type
  TTrapSummaryField = class(TLargeintField)
  protected function GetAsLargeInt: Largeint; override;
  end;
  TFailSummaryRestore = class(TClientDataSet)
  public FailRestore: Boolean;
  protected procedure InternalGotoBookmark(Bookmark: TBookmark); override;
  end;

function TTrapSummaryField.GetAsLargeInt: Largeint;
begin raise EAbort.Create('Custom getter must not run') end;

procedure TFailSummaryRestore.InternalGotoBookmark(Bookmark: TBookmark);
begin
  if FailRestore then raise EAbort.Create('restore fixture');
  inherited;
end;

procedure TVittixSummaryExpressionTests.Setup;
begin FData := nil; FColumns := nil; FEngine := nil; FForm := nil; FGrid := nil; FFormatted := ''; FObservedPending := False; Prepare end;

procedure TVittixSummaryExpressionTests.TearDown;
begin FreeAndNil(FForm); FreeAndNil(FEngine); FreeAndNil(FColumns); FreeAndNil(FData) end;

procedure TVittixSummaryExpressionTests.Prepare(FireDAC: Boolean);
var Def: TFieldDef;
begin
  FreeAndNil(FEngine); FreeAndNil(FColumns); FreeAndNil(FData);
  if FireDAC then FData := TFDMemTable.Create(nil) else FData := TClientDataSet.Create(nil);
  FData.FieldDefs.Add('Qty', ftInteger); FData.FieldDefs.Add('Price', ftCurrency);
  Def := FData.FieldDefs.AddFieldDef; Def.Name := 'Cost'; Def.DataType := ftFMTBcd;
  Def.Precision := 24; Def.Size := 8;
  FData.FieldDefs.Add('Amount', ftLargeint); FData.FieldDefs.Add('Name', ftString, 30);
  if FireDAC then TFDMemTable(FData).CreateDataSet else TClientDataSet(FData).CreateDataSet;
  FData.Append; FData.Fields[0].AsInteger := 2; FData.Fields[1].AsCurrency := 1.2345;
  TFMTBCDField(FData.Fields[2]).AsBcd := StrToBcd('0.10000001', TFormatSettings.Invariant);
  FData.Fields[3].AsLargeInt := 9007199254740993; FData.Fields[4].AsString := 'A'; FData.Post;
  FData.Append; FData.Fields[0].AsInteger := 3; FData.Fields[1].AsCurrency := 2.5;
  TFMTBCDField(FData.Fields[2]).AsBcd := StrToBcd('0.20000002', TFormatSettings.Invariant);
  FData.Fields[3].AsLargeInt := 9007199254740995; FData.Fields[4].AsString := 'B'; FData.Post;
  FData.Append; FData.Fields[1].AsCurrency := 4; FData.Post;
  FColumns := TVittixDBGridColumns.Create(nil); FColumns.Add.FieldName := 'Amount';
  FEngine := TVittixDBGridAggregationEngine.Create(FData, FColumns);
end;

function TVittixSummaryExpressionTests.Calculate(const Text: string; Scale: Integer): TVittixExactAggregateResult;
begin
  FColumns[0].SummaryExpression := Text; FEngine.ExactAvgOutputScale := Scale;
  FEngine.Recalculate; Result := FEngine.GetExactAggregation(FColumns[0]);
end;

function TVittixSummaryExpressionTests.Value(const Text: string; Scale: Integer): string;
var R: TVittixExactAggregateResult;
begin
  R := Calculate(Text, Scale);
  Assert.AreEqual(veasValid, R.Status, Text + ' => ' + FEngine.GetAggregationDisplayText(FColumns[0]));
  Result := BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant);
end;

procedure TVittixSummaryExpressionTests.ArithmeticLiterals(const Expression, Expected: string);
begin Assert.AreEqual(Expected, Value(Expression)) end;

procedure TVittixSummaryExpressionTests.AggregateGrammar(const Expression, Expected: string);
begin Assert.AreEqual(Expected, Value(Expression)) end;

procedure TVittixSummaryExpressionTests.NativeSourcesAndLegacyExactModes(FireDAC: Boolean);
begin
  Prepare(FireDAC); Assert.AreEqual('9.969', Value('SUM(Qty*Price)'));
  FEngine.NumericMode := vanExact; Assert.AreEqual('9.969', Value('SUM(Qty*Price)'));
end;

procedure TVittixSummaryExpressionTests.DivisionUsesExplicitHalfAwayRounding;
begin
  Assert.AreEqual('0.13', Value('1/8', 2)); Assert.AreEqual('-0.13', Value('-1/8', 2));
  Assert.AreEqual('1', Value('1/2', 0)); Assert.AreEqual('-1', Value('-1/2', 0));
  Assert.AreEqual('0.1428571428571428571428571429', Value('1/7', 28));
  Assert.AreEqual('10', Value('9.999/1', 2));
end;

procedure TVittixSummaryExpressionTests.InvalidProgramsDoNotPublishNumbers(CaseIndex: Integer);
const Inputs: array[0..11] of string = ('?', '1e3', '1,5', 'SUM(Missing)',
  'SUM(SUM(Qty))', 'EXEC(Qty)', 'Qty+1', 'SUM(Qty', 'COUNT(*) xxx', ' ',
  'SUM(Qty); DROP TABLE data', '1/0');
var R: TVittixExactAggregateResult;
begin
  Assert.AreEqual('5', Value('SUM(Qty)'));
  R := Calculate(Inputs[CaseIndex]); Assert.AreEqual(veasInvalid, R.Status);
  Assert.IsTrue(VarIsNull(R.Value)); Assert.AreEqual('Invalid value', FEngine.GetAggregationDisplayText(FColumns[0]));
  Assert.IsTrue(FEngine.GetSummaryError(FColumns[0]) <> '');
end;

procedure TVittixSummaryExpressionTests.DecimalDomainOverflowNeverWraps;
var R: TVittixExactAggregateResult;
begin
  Assert.AreEqual(StringOfChar('9', 63), Value(StringOfChar('9', 63)));
  R := Calculate(StringOfChar('9', 63) + '+1'); Assert.AreEqual(veasOverflow, R.Status);
  Assert.IsTrue(VarIsNull(R.Value));
  R := Calculate('0.0000000000000000000000000001*0.1'); Assert.AreEqual(veasOverflow, R.Status);
  Assert.AreEqual('Overflow', FEngine.GetAggregationDisplayText(FColumns[0]));
end;

procedure TVittixSummaryExpressionTests.EmptyAndAllNullSqlSemantics;
begin
  TClientDataSet(FData).EmptyDataSet;
  Assert.AreEqual('0', Value('COUNT(*)')); Assert.AreEqual('0', Value('COUNT(Qty)'));
  Assert.AreEqual(veasEmpty, Calculate('SUM(Qty)+1').Status);
  Assert.AreEqual(veasEmpty, Calculate('AVG(Qty)').Status);
  FData.Append; FData.Post;
  Assert.AreEqual('1', Value('COUNT(*)')); Assert.AreEqual('0', Value('COUNT(Qty)'));
  Assert.AreEqual(veasEmpty, Calculate('MIN(Qty)').Status);
end;

procedure TVittixSummaryExpressionTests.FilterPredicateAndBookmarkArePreserved;
var Mark: TBookmark;
begin
  FData.RecNo := 2; Mark := Copy(FData.Bookmark);
  FEngine.OnAcceptRecord := function: Boolean begin Result := FData.FieldByName('Name').AsString = 'A' end;
  Assert.AreEqual('2.469', Value('SUM(Qty*Price)'));
  Assert.AreEqual(0, FData.CompareBookmarks(Mark, FData.Bookmark)); Assert.IsFalse(FData.ControlsDisabled);
end;

procedure TVittixSummaryExpressionTests.ExpressionsAndBuiltinsShareOneScan;
var Before: Int64;
begin
  FColumns.Add.FieldName := 'Qty'; FColumns[1].AggregationType := vatSum;
  Before := FEngine.FullScanCount; Assert.AreEqual('9.969', Value('SUM(Qty*Price)'));
  Assert.AreEqual(Before + 1, FEngine.FullScanCount);
  Assert.AreEqual(Int64(5), Int64(FEngine.GetAggregation(FColumns[1])));
end;

procedure TVittixSummaryExpressionTests.DefinitionChangesInvalidateCachedResults;
begin
  Assert.AreEqual('5', Value('SUM(Qty)')); FColumns[0].SummaryExpression := 'SUM(Price)';
  Assert.AreEqual(veasInvalid, FEngine.GetExactAggregation(FColumns[0]).Status);
  Assert.AreEqual('7.7345', Value('SUM(Price)'));
end;

procedure TVittixSummaryExpressionTests.EditDoesNotPostAndClearsOldResults;
begin
  Assert.AreEqual('5', Value('SUM(Qty)')); FData.Edit; FData.Fields[0].AsInteger := 99;
  FEngine.Recalculate; Assert.AreEqual(dsEdit, FData.State);
  Assert.AreEqual(veasInvalid, FEngine.GetExactAggregation(FColumns[0]).Status); FData.Cancel;
end;

procedure TVittixSummaryExpressionTests.CloseAndDestroyedSourceInvalidate;
begin
  Assert.AreEqual('5', Value('SUM(Qty)')); FData.Close;
  Assert.AreEqual(veasInvalid, FEngine.GetExactAggregation(FColumns[0]).Status);
  FreeAndNil(FData); Assert.AreEqual(veasInvalid, FEngine.GetExactAggregation(FColumns[0]).Status);
end;

procedure TVittixSummaryExpressionTests.IncrementalFallbackDoesNotServeStaleExpression;
begin
  FEngine.CanIncrement := function: Boolean begin Result := True end;
  Assert.AreEqual('5', Value('SUM(Qty)')); Assert.IsFalse(FEngine.HasIncrementalCache);
  FData.First; FData.Edit; FData.Fields[0].AsInteger := 10; FData.Post;
  FEngine.RefreshIncremental;
  Assert.AreEqual('13', BcdToStr(VarToBcd(FEngine.GetExactAggregation(FColumns[0]).Value), TFormatSettings.Invariant));
end;

procedure TVittixSummaryExpressionTests.IndependentColumnsKeepIndependentErrorStates;
begin
  FColumns.Add.FieldName := 'Price'; FColumns[1].SummaryExpression := '1/0';
  Assert.AreEqual('5', Value('SUM(Qty)'));
  Assert.AreEqual(veasInvalid, FEngine.GetExactAggregation(FColumns[1]).Status);
end;

procedure TVittixSummaryExpressionTests.ParserResourceLimits;
var I: Integer; Text: string;
begin
  Assert.AreEqual(veasInvalid, Calculate(StringOfChar('(', 33) + '1' + StringOfChar(')', 33)).Status);
  Assert.AreEqual(veasInvalid, Calculate(StringOfChar('1', 4097)).Status);
  Assert.AreEqual(veasInvalid, Calculate(StringOfChar('-', 600) + '1').Status);
  Text := '1'; for I := 1 to 300 do Text := Text + '+1';
  Assert.AreEqual(veasInvalid, Calculate(Text).Status);
  Text := 'COUNT(*)'; for I := 1 to 32 do Text := Text + '+COUNT(*)';
  Assert.AreEqual(veasInvalid, Calculate(Text).Status);
end;

procedure TVittixSummaryExpressionTests.NonNumericFieldsAreUnsupported;
begin
  Assert.AreEqual(veasUnsupported, Calculate('SUM(Name)').Status);
  Assert.AreEqual('Unsupported', FEngine.GetAggregationDisplayText(FColumns[0]));
end;

procedure TVittixSummaryExpressionTests.CustomNumericGettersAreNeverRead;
var D: TClientDataSet; Field: TTrapSummaryField; Plan: TVittixSummaryProgram;
begin
  D := TClientDataSet.Create(nil);
  try
    D.FieldDefs.Add('Value', ftLargeint); Field := TTrapSummaryField.Create(D);
    Field.FieldName := 'Value'; Field.DataSet := D; D.CreateDataSet;
    Plan := TVittixSummaryProgram.Create('SUM(Value)', D, -1);
    try Plan.Observe; Plan.Publish; Assert.AreEqual(veasUnsupported, Plan.ResultValue.Status)
    finally Plan.Free end;
  finally D.Free end;
end;

procedure TVittixSummaryExpressionTests.RestoreFailureBalancesControlsAndInvalidates;
var D: TFailSummaryRestore;
begin
  FreeAndNil(FEngine); FreeAndNil(FData); D := TFailSummaryRestore.Create(nil); FData := D;
  D.FieldDefs.Add('Qty', ftInteger); D.CreateDataSet; D.AppendRecord([1]); D.AppendRecord([2]);
  FEngine := TVittixDBGridAggregationEngine.Create(D, FColumns); FColumns[0].SummaryExpression := 'SUM(Qty)';
  D.FailRestore := True;
  Assert.WillRaise(procedure begin FEngine.Recalculate; end, EAbort);
  Assert.IsFalse(D.ControlsDisabled); Assert.AreEqual(veasInvalid, FEngine.GetExactAggregation(FColumns[0]).Status);
  D.FailRestore := False; Assert.AreEqual('3', Value('SUM(Qty)'));
end;

procedure TVittixSummaryExpressionTests.DisplayFormatAndLiteralPrecision;
begin
  Assert.AreEqual('18014398509481988', Value('SUM(Amount)'));
  Assert.AreEqual('18014398509481988', FEngine.GetAggregationDisplayText(FColumns[0]));
  FColumns[0].DisplayFormat := '#,##0.00';
  Assert.IsTrue(FEngine.GetAggregationDisplayText(FColumns[0]).Contains('18'));
end;

procedure TVittixSummaryExpressionTests.AttachGrid;
begin
  FGrid := CreateHeadlessGrid(FData, FForm); FGrid.FooterVisible := False;
  FGrid.ColumnInfo.FindByFieldName('Amount').SummaryExpression := 'SUM(Qty*Price)';
end;

procedure TVittixSummaryExpressionTests.RefreshCalculatesAFormulaSetInCode;
var
  Info: TVittixDBGridColumnInfo;
  Engine: TVittixDBGridAggregationEngine;
  Scans: Int64;
begin
  AttachGrid; Info := FGrid.ColumnInfo.FindByFieldName('Amount');
  Engine := FGrid.Controller.AggregationEngine;
  Info.SummaryExpression := ''; Info.AggregationType := vatCount;
  FGrid.Controller.SetColumnAggregation(FGrid.Controller.FindColumnByFieldName('Amount'), vatCount);

  // The totals are up to date here; only the formula is new.
  Info.SummaryExpression := 'SUM(Qty*Price)'; FGrid.Controller.Refresh;
  Assert.AreEqual('9.969', Engine.GetAggregationDisplayText(Info));
  Info.SummaryExpression := 'SUM(Qty)'; FGrid.Controller.Refresh;
  Assert.AreEqual('5', Engine.GetAggregationDisplayText(Info), 'changed');

  Scans := Engine.FullScanCount; FGrid.Controller.Refresh;
  Assert.AreEqual(Scans, Int64(Engine.FullScanCount), 'nothing changed');

  Info.SummaryExpression := ''; FGrid.Controller.Refresh;
  Assert.AreEqual('2', Engine.GetAggregationDisplayText(Info), 'removed');
  Scans := Engine.FullScanCount; FGrid.Controller.Refresh;
  Assert.AreEqual(Scans, Int64(Engine.FullScanCount), 'still nothing changed');

  // A formula with an error is reported once, not recalculated forever.
  Info.SummaryExpression := '1/0'; FGrid.Controller.Refresh;
  Scans := Engine.FullScanCount; FGrid.Controller.Refresh;
  Assert.AreEqual(Scans, Int64(Engine.FullScanCount), 'failed formula');
end;

procedure TVittixSummaryExpressionTests.MetadataAssignAndDfmRoundTrip;
var CopyColumns: TVittixDBGridColumns; Grid: TVittixDBGrid; Stream: TMemoryStream;
begin
  AttachGrid; CopyColumns := TVittixDBGridColumns.Create(nil);
  Grid := TVittixDBGrid.Create(nil); Stream := TMemoryStream.Create;
  try
    CopyColumns.Assign(FGrid.ColumnInfo);
    Assert.AreEqual('SUM(Qty*Price)', CopyColumns.FindByFieldName('Amount').SummaryExpression);
    Stream.WriteComponent(FGrid); Stream.Position := 0; Stream.ReadComponent(Grid);
    Assert.AreEqual('SUM(Qty*Price)', Grid.ColumnInfo.FindByFieldName('Amount').SummaryExpression);
  finally Stream.Free; Grid.Free; CopyColumns.Free end;
end;

procedure TVittixSummaryExpressionTests.LayoutJsonRoundTrip;
var Stream: TMemoryStream;
begin
  AttachGrid; Stream := TMemoryStream.Create;
  try
    FGrid.Controller.SaveLayoutToStream(Stream);
    FGrid.ColumnInfo.FindByFieldName('Amount').SummaryExpression := '';
    Stream.Position := 0; FGrid.Controller.LoadLayoutFromStream(Stream);
    Assert.AreEqual('SUM(Qty*Price)', FGrid.ColumnInfo.FindByFieldName('Amount').SummaryExpression);
  finally Stream.Free end;
end;

procedure TVittixSummaryExpressionTests.ExplicitSelectedScopeUsesCheckedRows;
var Info: TVittixDBGridColumnInfo;
begin
  AttachGrid; Info := FGrid.ColumnInfo.FindByFieldName('Amount');
  FGrid.SelectionCheckboxes := True; FData.First; FGrid.ToggleCurrentRowSelection;
  FGrid.AggregationScope := vdsSelectedRows; FGrid.Controller.Refresh;
  Assert.AreEqual('2.469', BcdToStr(VarToBcd(FGrid.Controller.AggregationEngine.GetExactAggregation(Info).Value), TFormatSettings.Invariant));
end;

procedure TVittixSummaryExpressionTests.GroupSubtotalExpressions;
var I: Integer;
begin
  AttachGrid; FGrid.Grouping.Fields.Add('Name'); FGrid.Grouping.Enabled := True; FGrid.RefreshGrouping;
  for I := 0 to FGrid.GroupingView.VisibleCount - 1 do
    if FGrid.GroupingView.GroupRows[I].Kind = vgrSubtotal then
      if FGrid.GroupingView.GroupRows[I].Node.Caption = 'Name: A' then
      begin
        Assert.AreEqual('2.469', BcdToStr(VarToBcd(FGrid.GroupingView.Summary(I, 3).Value), TFormatSettings.Invariant)); Exit;
      end;
  Assert.Fail('Group subtotal not found');
end;

procedure TVittixSummaryExpressionTests.BuiltinChoiceClearsExpression;
begin
  AttachGrid; FGrid.Controller.SetColumnAggregation(FGrid.Columns[3], vatCount);
  Assert.AreEqual('', FGrid.ColumnInfo.FindByFieldName('Amount').SummaryExpression);
end;

procedure TVittixSummaryExpressionTests.ServerModeRejectsClientExpression;
begin
  AttachGrid;
  Assert.WillRaiseAny(procedure begin FGrid.FilterMode := vcmServer; FGrid.Controller.Refresh; end);
  Assert.IsTrue(VarIsNull(FGrid.Controller.AggregationEngine.GetExactAggregation(FGrid.ColumnInfo[3]).Value));
end;

procedure TVittixSummaryExpressionTests.ExplicitExportFooterUsesExpression;
var Exporter: TVittixDBGridExporter; Stream: TStringStream;
begin
  AttachGrid; Exporter := TVittixDBGridExporter.Create(FGrid); Stream := TStringStream.Create('', TEncoding.UTF8);
  try
    Exporter.Options.Scope := vdsCurrentPage; Exporter.Options.IncludeFooter := True;
    Exporter.ExportToJSONStream(Stream);
    Assert.IsTrue(Stream.DataString.Contains('9.969'), Stream.DataString);
  finally Stream.Free; Exporter.Free end;
end;

procedure TVittixSummaryExpressionTests.NativeFloatFieldsAreExplicitlyUnsupported;
begin
  FData.Close; FData.FieldDefs.Add('Approx', ftFloat); TClientDataSet(FData).CreateDataSet;
  Assert.AreEqual(veasUnsupported, Calculate('SUM(Approx)').Status);
end;

procedure TVittixSummaryExpressionTests.DeepNativeDecimalArithmetic;
var B: TBcd; P, S, I: Integer; Text: string;
begin
  FreeAndNil(FEngine); FreeAndNil(FData); FData := TFDMemTable.Create(nil);
  with FData.FieldDefs.AddFieldDef do
  begin Name := 'Amount'; DataType := ftFMTBcd; Precision := 63; Size := 28 end;
  TFDMemTable(FData).CreateDataSet;
  for I := 8 to 9 do
  begin
    Text := '12345678901234567890.123456789012345678901234567' + IntToStr(I);
    Assert.IsTrue(TryParseExactDecimalText(Text, TFormatSettings.Invariant, B, P, S));
    FData.Append; TFMTBCDField(FData.Fields[0]).AsBcd := B; FData.Post;
    Assert.AreEqual(Text, BcdToStr(TFMTBCDField(FData.Fields[0]).AsBcd, TFormatSettings.Invariant));
  end;
  FEngine := TVittixDBGridAggregationEngine.Create(FData, FColumns);
  Assert.AreEqual('24691357802469135780.2469135780246913578024691357', Value('SUM(Amount)'));
  Assert.AreEqual('12345678901234567890.1234567890123456789012345679', Value('AVG(Amount)', 28));
  Assert.AreEqual('12345678901234567890.1234567890123456789012345678', Value('MIN(Amount)'));
end;

procedure TVittixSummaryExpressionTests.ExplicitLocalScopesMatchExpressions(Entire: Boolean);
var Info: TVittixDBGridColumnInfo;
begin
  AttachGrid; Info := FGrid.ColumnInfo.FindByFieldName('Amount');
  FGrid.ColumnInfo[0].HasFilter := True; FGrid.ColumnInfo[0].FilterText := '=2';
  FGrid.Controller.RefreshFiltering;
  if Entire then FGrid.AggregationScope := vdsEntireDataset else FGrid.AggregationScope := vdsFilteredDataset;
  FGrid.Controller.Refresh;
  if Entire then Assert.AreEqual('9.969', FGrid.Controller.AggregationEngine.GetAggregationDisplayText(Info))
  else Assert.AreEqual('2.469', FGrid.Controller.AggregationEngine.GetAggregationDisplayText(Info));
end;

procedure TVittixSummaryExpressionTests.FormatSummary(Sender: TObject;
  Info: TVittixDBGridColumnInfo; AggType: TVittixAggregationType; Value: Variant; var Text: string);
begin
  if Info.SummaryExpression <> '' then
  begin FFormatted := BcdToStr(VarToBcd(Value), TFormatSettings.Invariant); Text := FFormatted end;
end;

procedure TVittixSummaryExpressionTests.ScopedSourceValidationPrecedesCopy;
var Field: TTrapSummaryField;
begin
  FreeAndNil(FEngine); FreeAndNil(FData); FData := TClientDataSet.Create(nil);
  FData.FieldDefs.Add('Amount', ftLargeint); Field := TTrapSummaryField.Create(FData);
  Field.FieldName := 'Amount'; Field.DataSet := FData; TClientDataSet(FData).CreateDataSet;
  FData.Append; Field.AsLargeInt := 5; FData.Post;
  FGrid := CreateHeadlessGrid(FData, FForm); FGrid.FooterVisible := False;
  FGrid.ColumnInfo[0].SummaryExpression := 'SUM(Amount)';
  // The original custom getter raises EAbort if a scope copy reaches it.
  Assert.WillRaise(procedure begin FGrid.AggregationScope := vdsCurrentPage; end, EInvalidOp);
  Assert.IsFalse(FData.ControlsDisabled);
end;

procedure TVittixSummaryExpressionTests.AutomaticSelectionOverlayKeepsFormulaScope;
begin
  AttachGrid; FGrid.SetBounds(0, 0, 760, 300);
  FForm.ClientWidth := 760; FForm.ClientHeight := 300;
  FGrid.Controller.AggregationNumericMode := vanExact;
  FGrid.SelectionCheckboxes := True; FData.First; FGrid.ToggleCurrentRowSelection;
  FData.Last; FGrid.ToggleCurrentRowSelection;
  FGrid.FooterVisible := True; FGrid.Controller.OnFormatAggregation := FormatSummary;
  FGrid.Controller.Refresh; FForm.Show;
  try Application.ProcessMessages finally FForm.Hide end;
  Assert.AreEqual('9.969', FFormatted, 'default formula scope remains dataset-wide');
end;

procedure TVittixSummaryExpressionTests.FooterCanClearAnExpression;
var I: Integer; Footer: TVittixDBGridFooterPanel;
begin
  AttachGrid; FGrid.FooterVisible := True; Footer := nil;
  for I := 0 to FForm.ControlCount - 1 do
    if FForm.Controls[I] is TVittixDBGridFooterPanel then Footer := TVittixDBGridFooterPanel(FForm.Controls[I]);
  Assert.IsNotNull(Footer);
  Assert.AreEqual('Expression', Footer.GetAggregationTextForColumn(FGrid.Columns[3]));
  Footer.ClearAllAggregations;
  Assert.AreEqual('', FGrid.ColumnInfo[3].SummaryExpression);
end;

procedure TVittixSummaryExpressionTests.NativeExpressionFooterRendering;
var Dir: string; Bitmap: TBitmap; Png: TPngImage;
begin
  AttachGrid; FGrid.SetBounds(0, 0, 760, 300);
  FGrid.Columns[0].Width := 70; FGrid.Columns[1].Width := 100;
  FGrid.Columns[2].Width := 170; FGrid.Columns[3].Width := 210; FGrid.Columns[4].Width := 90;
  TCurrencyField(FData.FieldByName('Price')).DisplayFormat := '0.0000';
  FGrid.FooterVisible := True; FGrid.Controller.Refresh;
  Assert.AreEqual('9.969', FGrid.Controller.AggregationEngine.GetAggregationDisplayText(FGrid.ColumnInfo[3]));
  Dir := GetEnvironmentVariable('VITTIX_EXPRESSION_ARTIFACT_DIR'); if Dir = '' then Exit;
  ForceDirectories(Dir); Bitmap := TBitmap.Create; Png := TPngImage.Create;
  try
    FForm.ClientWidth := FGrid.Width; FForm.ClientHeight := FGrid.Height; FForm.Show;
    try
      Application.ProcessMessages;
      Bitmap.SetSize(FForm.ClientWidth, FForm.ClientHeight); FForm.PaintTo(Bitmap.Canvas.Handle, 0, 0);
    finally FForm.Hide end;
    Png.Assign(Bitmap); Png.SaveToFile(IncludeTrailingPathDelimiter(Dir) + 'summary-expression.png');
  finally Png.Free; Bitmap.Free end;
end;


procedure TVittixSummaryExpressionTests.OutputScaleChangeInvalidatesCachedFormula;
begin
  Assert.AreEqual('0.13', Value('1/8', 2));
  FEngine.ExactAvgOutputScale := 3;
  Assert.AreEqual(veasInvalid, FEngine.GetExactAggregation(FColumns[0]).Status);
  FEngine.Recalculate;
  Assert.AreEqual('0.125', FEngine.GetAggregationDisplayText(FColumns[0]));
end;

procedure TVittixSummaryExpressionTests.ObservePending(Data: TDataSet;
  Error: EDatabaseError; var Action: TDataAction);
begin FObservedPending := FEngine.MutationPending; Action := daAbort end;

procedure TVittixSummaryExpressionTests.FormulaDoesNotHidePendingNativeMutation;
begin
  TClientDataSet(FData).AddIndex('UniqueQty', 'Qty', [ixUnique]);
  FData.OnPostError := ObservePending;
  FEngine.CanIncrement := function: Boolean begin Result := True end;
  FColumns.Add.FieldName := 'Qty'; FColumns[1].AggregationType := vatSum;
  Assert.AreEqual('5', Value('SUM(Qty)')); Assert.IsFalse(FEngine.HasIncrementalCache);
  FData.RecNo := 2; FData.Edit; FData.Fields[0].AsInteger := 2;
  Assert.WillRaiseAny(procedure begin FData.Post; end);
  Assert.IsTrue(FObservedPending, 'native OnPostError runs before pending mutation cleanup');
  FData.Cancel; FEngine.RefreshIncremental;
  Assert.AreEqual('5', FEngine.GetAggregationDisplayText(FColumns[0]));
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixSummaryExpressionTests);
end.
