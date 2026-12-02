unit Vittix.Tests.CellConditions;

interface

uses System.Classes, System.SysUtils, System.Types, System.Variants, System.DateUtils,
  Data.DB, Data.FmtBcd, Data.SqlTimSt, Datasnap.DBClient, FireDAC.Comp.Client,
  Vcl.Forms, Vcl.Graphics, Vcl.DBGrids, Vcl.Grids, DUnitX.TestFramework,
  Vittix.DBGrid, Vittix.DBGrid.Controller, Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Layout, Vittix.DBGrid.Exact.Aggregation;

type
  TTrapConditionInteger = class(TLargeintField)
  protected
    function GetAsLargeInt: Largeint; override;
  end;

  TTrapConditionMemo = class(TWideMemoField)
  protected
    function GetAsString: string; override;
  end;

  [TestFixture]
  TVittixCellConditionTests = class
  private
    FData: TDataSet;
    FGrid: TVittixDBGrid;
    FForm: TForm;
    FRule: TVittixDBGridCellCondition;
    FCalls: Integer;
    FRaise, FClearRules: Boolean;
    procedure Prepare(FieldType: TFieldType; FireDAC: Boolean = False);
    procedure SetValue(const Value: Variant);
    procedure SetDecimal(const Value: string);
    procedure FormatCell(Sender: TObject; Column: TColumn; Field: TField;
      var Background, Foreground: TColor);
    procedure Paint(Expected: Boolean; State: TGridDrawState = []);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [TestCase('Equals', '0,True')]
    [TestCase('Not equals', '1,False')]
    [TestCase('Greater', '5,False')]
    [TestCase('At least', '6,True')]
    [TestCase('Less', '7,False')]
    [TestCase('At most', '8,True')]
    procedure NativeIntegerEqualityBoundaries(Op: Integer; Expected: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure AdjacentWideIntegersAndFractionalThresholds(FireDAC: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure IntegralExtremesAndOutsideDomainOperands(FireDAC: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure DecimalDigitsBeyondFloatAndMixedScale(FireDAC: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure CurrencyComparisonsUseNativeFourPlaces(FireDAC: Boolean);
    [TestCase('Inside', '9,True')]
    [TestCase('Outside', '10,False')]
    procedure InclusiveRangesAndReversedBounds(Op: Integer; Expected: Boolean);
    [TestCase('Equals', '0')]
    [TestCase('Not equals', '1')]
    [TestCase('Greater', '5')]
    [TestCase('Between', '9')]
    [TestCase('Not between', '10')]
    procedure InvalidNumericOperandsNeverMatch(Op: Integer);
    [Test] procedure TypedOperandsIgnoreGlobalLocale;
    [TestCase('Null', '11,True')]
    [TestCase('Not null', '12,False')]
    procedure NullPredicatesAndNullComparisons(Op: Integer; Expected: Boolean);
    [TestCase('CDS Date', '9,False')]
    [TestCase('CDS Time', '10,False')]
    [TestCase('CDS DateTime', '11,False')]
    [TestCase('FD Date', '9,True')]
    [TestCase('FD Time', '10,True')]
    [TestCase('FD DateTime', '11,True')]
    procedure NativeDatesAndTimesUseIsoOperands(FieldType: Integer; FireDAC: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure TimestampKeepsNineFractionDigits(FireDAC: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure DatesBeforeDelphiEpochCompareCorrectly(FireDAC: Boolean);
    [TestCase('Timezone', '0')]
    [TestCase('Invalid leap day', '1')]
    [TestCase('Too many milliseconds', '2')]
    [TestCase('Invalid time', '3')]
    procedure InvalidDatesNeverMatch(CaseIndex: Integer);
    [Test] procedure BooleanEqualityUsesBooleanOperands;
    [Test] procedure TextModeRetainsTrimAndCaseRules;
    [Test] procedure TypedTextDoesNotBecomeNumeric;
    [Test] procedure CrossFieldAndMissingFieldRules;
    [Test] procedure FirstEnabledMatchWins;
    [Test] procedure CallbackRunsAfterRulesWithFacadeSender;
    [Test] procedure SelectedAndFixedCellsSkipRulesAndCallback;
    [Test] procedure CallbackExceptionsPropagate;
    [Test] procedure CallbacksSurviveDatasetReopen;
    [Test] procedure DisabledMemoRulesDoNotReadPayload;
    [Test] procedure EditBufferIsNotPostedOrNavigated;
    [Test] procedure ConditionsAssignCopiesIndependentMetadata;
    [Test] procedure JsonAndLayoutRoundTripTypedRules;
    [Test] procedure InvalidJsonPreservesExistingRules;
    [Test] procedure LegacyJsonDefaultsAndOperatorOrdinals;
    [Test] procedure TypedRuleDfmRoundTrip;
    [TestCase('Smallint', '0')]
    [TestCase('Integer', '1')]
    [TestCase('Word', '2')]
    [TestCase('LongWord', '3')]
    [TestCase('Shortint', '4')]
    [TestCase('Byte', '5')]
    [TestCase('AutoInc', '6')]
    procedure OtherNativeIntegerClasses(CaseIndex: Integer);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure FloatingFieldsKeepApproximateSemantics(FireDAC: Boolean);
    [Test] procedure CustomNumericAccessorsRequireCallback;
    [Test] procedure CallbackWorksWithoutRulesAndCanClearThem;
  end;

implementation

uses Vittix.Tests.TestData;

function TTrapConditionInteger.GetAsLargeInt: Largeint;
begin
  raise EInvalidOp.Create('Custom integer getter must not run');
end;

function TTrapConditionMemo.GetAsString: string;
begin
  raise EInvalidOp.Create('Unneeded memo payload read');
end;

procedure TVittixCellConditionTests.Setup;
begin
  FData := nil; FForm := nil; FGrid := nil; FCalls := 0; FRaise := False; FClearRules := False;
end;

procedure TVittixCellConditionTests.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FData);
end;

procedure TVittixCellConditionTests.Prepare(FieldType: TFieldType; FireDAC: Boolean);
var Def: TFieldDef;
begin
  if FireDAC then FData := TFDMemTable.Create(nil) else FData := TClientDataSet.Create(nil);
  Def := FData.FieldDefs.AddFieldDef;
  Def.Name := 'Value'; Def.DataType := FieldType;
  if FieldType in [ftString, ftWideString] then Def.Size := 80;
  if FieldType = ftFMTBcd then
  begin
    if FireDAC then Def.Precision := 63 else Def.Precision := 32;
    Def.Size := 28;
  end;
  FData.FieldDefs.Add('Other', ftLargeint);
  if FireDAC then TFDMemTable(FData).CreateDataSet else TClientDataSet(FData).CreateDataSet;
  FData.Append; FData.FieldByName('Other').AsLargeInt := 30; FData.Post;
  FGrid := CreateHeadlessGrid(FData, FForm);
  FGrid.AlternatingRowColors := False;
  FRule := FGrid.ColumnInfo.FindByFieldName('Value').CellConditions.Add;
  FRule.ValueMode := vccmTyped;
  FRule.BackgroundColor := clRed;
end;

procedure TVittixCellConditionTests.SetValue(const Value: Variant);
begin
  FData.Edit; FData.Fields[0].Value := Value; FData.Post;
end;

procedure TVittixCellConditionTests.SetDecimal(const Value: string);
var B: TBcd; P, S: Integer;
begin
  Assert.IsTrue(TryParseExactDecimalText(Value, TFormatSettings.Invariant, B, P, S));
  FData.Edit; TFMTBCDField(FData.Fields[0]).AsBcd := B; FData.Post;
  Assert.AreEqual(Value, BcdToStr(TFMTBCDField(FData.Fields[0]).AsBcd, TFormatSettings.Invariant),
    'fixture must retain the intended native decimal');
end;

procedure TVittixCellConditionTests.Paint(Expected: Boolean; State: TGridDrawState);
begin
  FGrid.Canvas.Brush.Color := clWhite;
  FGrid.Canvas.Font.Color := clBlack;
  FGrid.Controller.DoDrawColumnCell(Rect(0, 0, 100, 24), 0, FGrid.Columns[0], State);
  if Expected then Assert.AreEqual<TColor>(clRed, FGrid.Canvas.Brush.Color)
  else Assert.AreEqual<TColor>(clWhite, FGrid.Canvas.Brush.Color);
end;

procedure TVittixCellConditionTests.NativeIntegerEqualityBoundaries(Op: Integer; Expected: Boolean);
begin
  Prepare(ftLargeint);
  SetValue(Int64(9007199254740993));
  FRule.OperatorKind := TVittixCellConditionOperator(Op);
  FRule.Value := '9007199254740993'; Paint(Expected);
end;

procedure TVittixCellConditionTests.AdjacentWideIntegersAndFractionalThresholds(FireDAC: Boolean);
begin
  Prepare(ftLargeint, FireDAC); SetValue(Int64(9007199254740993));
  FRule.OperatorKind := vccoGreaterThan; FRule.Value := '9007199254740992'; Paint(True);
  FRule.Value := '9007199254740992.9999999999999999999999999999'; Paint(True);
  FRule.Value := '9007199254740993.0000000000000000000000000001'; Paint(False);
end;

procedure TVittixCellConditionTests.IntegralExtremesAndOutsideDomainOperands(FireDAC: Boolean);
begin
  Prepare(ftLargeint, FireDAC); SetValue(High(Int64));
  FRule.OperatorKind := vccoLessThan; FRule.Value := '9223372036854775808'; Paint(True);
  FRule.OperatorKind := vccoGreaterThan; FRule.Value := '9223372036854775806.9999'; Paint(True);
  SetValue(Low(Int64)); FRule.Value := '-9223372036854775809'; Paint(True);
  FRule.OperatorKind := vccoEquals; FRule.Value := '-9223372036854775808'; Paint(True);
end;

procedure TVittixCellConditionTests.DecimalDigitsBeyondFloatAndMixedScale(FireDAC: Boolean);
var Prefix: string;
begin
  Prepare(ftFMTBcd, FireDAC);
  if FireDAC then Prefix := '12345678901234567890' else Prefix := '1';
  SetDecimal(Prefix + '.1234567890123456789012345678');
  FRule.OperatorKind := vccoGreaterThan;
  FRule.Value := Prefix + '.1234567890123456789012345677'; Paint(True);
  FRule.Value := Prefix + '.1234567890123456789012345679'; Paint(False);
  FRule.OperatorKind := vccoBetween;
  FRule.Value := '-999999999999999999999999999999999999999999999999999999999999999';
  FRule.Value2 := '999999999999999999999999999999999999999999999999999999999999999'; Paint(True);
end;

procedure TVittixCellConditionTests.CurrencyComparisonsUseNativeFourPlaces(FireDAC: Boolean);
var C: Currency;
begin
  Prepare(ftCurrency, FireDAC); C := 1.2345;
  FData.Edit; FData.Fields[0].AsCurrency := C; FData.Post;
  FRule.OperatorKind := vccoEquals; FRule.Value := '1.2345'; Paint(True);
  FRule.OperatorKind := vccoGreaterThan; FRule.Value := '1.2344999999999999999999999999'; Paint(True);
end;

procedure TVittixCellConditionTests.InclusiveRangesAndReversedBounds(Op: Integer; Expected: Boolean);
begin
  Prepare(ftLargeint); SetValue(10);
  FRule.OperatorKind := TVittixCellConditionOperator(Op);
  FRule.Value := '10'; FRule.Value2 := '20'; Paint(Expected);
  SetValue(20); Paint(Expected);
  FRule.Value := '20'; FRule.Value2 := '10'; Paint(False);
end;

procedure TVittixCellConditionTests.InvalidNumericOperandsNeverMatch(Op: Integer);
const Invalid: array[0..6] of string = ('bad', '1,5', 'NaN', '1e10', '++1', '', '1.2.3');
var Text: string;
begin
  Prepare(ftLargeint); SetValue(10);
  FRule.OperatorKind := TVittixCellConditionOperator(Op);
  FRule.Value2 := '20';
  for Text in Invalid do begin FRule.Value := Text; Paint(False) end;
end;

procedure TVittixCellConditionTests.TypedOperandsIgnoreGlobalLocale;
var Saved: TFormatSettings;
begin
  Prepare(ftLargeint); SetValue(10);
  Saved := FormatSettings;
  try
    FormatSettings.DecimalSeparator := ','; FormatSettings.ThousandSeparator := '.';
    FRule.OperatorKind := vccoGreaterThan; FRule.Value := '9.5'; Paint(True);
  finally FormatSettings := Saved end;
end;

procedure TVittixCellConditionTests.NullPredicatesAndNullComparisons(Op: Integer; Expected: Boolean);
begin
  Prepare(ftLargeint);
  FRule.OperatorKind := TVittixCellConditionOperator(Op); Paint(Expected);
  FRule.OperatorKind := vccoNotEquals; FRule.Value := '0'; Paint(False);
  FRule.OperatorKind := vccoNotBetween; FRule.Value := '0'; FRule.Value2 := '1'; Paint(False);
end;

procedure TVittixCellConditionTests.NativeDatesAndTimesUseIsoOperands(FieldType: Integer; FireDAC: Boolean);
var D: TDateTime;
begin
  Prepare(TFieldType(FieldType), FireDAC);
  case FData.Fields[0].DataType of
    ftDate: begin D := EncodeDate(2026, 12, 2); FRule.Value := '2026-12-02' end;
    ftTime: begin D := EncodeTime(12, 34, 56, 789); FRule.Value := '12:34:56.789' end;
  else D := EncodeDateTime(2026, 12, 2, 12, 34, 56, 789); FRule.Value := '2026-12-02T12:34:56.789' end;
  FData.Edit; FData.Fields[0].AsDateTime := D; FData.Post;
  FRule.OperatorKind := vccoEquals; Paint(True);
  FRule.OperatorKind := vccoBetween; FRule.Value2 := FRule.Value; Paint(True);
end;

procedure TVittixCellConditionTests.TimestampKeepsNineFractionDigits(FireDAC: Boolean);
var T: TSQLTimeStamp;
begin
  Prepare(ftTimeStamp, FireDAC);
  T := DateTimeToSQLTimeStamp(EncodeDateTime(2026, 12, 2, 12, 0, 0, 0));
  T.Fractions := 123456789;
  FData.Edit; TSQLTimeStampField(FData.Fields[0]).AsSQLTimeStamp := T; FData.Post;
  Assert.AreEqual<Cardinal>(123456789, TSQLTimeStampField(FData.Fields[0]).AsSQLTimeStamp.Fractions);
  FRule.OperatorKind := vccoGreaterThan; FRule.Value := '2026-12-02T12:00:00.123456788'; Paint(True);
  FRule.OperatorKind := vccoEquals; FRule.Value := '2026-12-02T12:00:00.123456789'; Paint(True);
end;

procedure TVittixCellConditionTests.DatesBeforeDelphiEpochCompareCorrectly(FireDAC: Boolean);
begin
  Prepare(ftDateTime, FireDAC);
  FData.Edit; FData.Fields[0].AsDateTime := EncodeDateTime(1800, 1, 1, 12, 0, 0, 0); FData.Post;
  FRule.Value := '1800-01-01T12:00:00'; FRule.OperatorKind := vccoEquals; Paint(True);
  FRule.Value := '1800-01-01T06:00:00'; FRule.OperatorKind := vccoGreaterThan; Paint(True);
  FRule.Value := '1800-01-01T18:00:00'; FRule.OperatorKind := vccoLessThan; Paint(True);
  FRule.Value := '1800-01-01T06:00:00'; FRule.Value2 := '1800-01-01T18:00:00';
  FRule.OperatorKind := vccoBetween; Paint(True);
end;

procedure TVittixCellConditionTests.InvalidDatesNeverMatch(CaseIndex: Integer);
const Invalid: array[0..3] of string = ('2026-12-02T12:00:00Z', '2026-02-29',
  '2026-12-02T12:00:00.1234', '2026-12-02T25:00:00');
begin
  Prepare(ftDateTime); SetValue(VarFromDateTime(EncodeDate(2026, 12, 2)));
  FRule.Value := Invalid[CaseIndex]; FRule.OperatorKind := vccoNotEquals; Paint(False);
end;

procedure TVittixCellConditionTests.BooleanEqualityUsesBooleanOperands;
begin
  Prepare(ftBoolean); SetValue(True);
  FRule.Value := 'true'; Paint(True);
  FRule.Value := '1'; Paint(False);
  FRule.OperatorKind := vccoNotEquals; FRule.Value := 'false'; Paint(True);
end;

procedure TVittixCellConditionTests.TextModeRetainsTrimAndCaseRules;
begin
  Prepare(ftWideString); SetValue('  Paid  '); FRule.ValueMode := vccmText;
  FRule.Value := 'paid'; Paint(True);
  FRule.OperatorKind := vccoContains; FRule.Value := 'AI'; Paint(True);
end;

procedure TVittixCellConditionTests.TypedTextDoesNotBecomeNumeric;
begin
  Prepare(ftWideString); SetValue('10'); FRule.Value := '2';
  FRule.OperatorKind := vccoGreaterThan; Paint(False);
  FRule.OperatorKind := vccoEquals; FRule.Value := '10'; Paint(True);
end;

procedure TVittixCellConditionTests.CrossFieldAndMissingFieldRules;
begin
  Prepare(ftLargeint); SetValue(5);
  FRule.FieldName := 'Other'; FRule.OperatorKind := vccoGreaterThan; FRule.Value := '20'; Paint(True);
  FRule.FieldName := 'Missing'; Paint(False);
  FRule.FieldName := 'Other'; FRule.ValueMode := vccmText; Paint(False); // old FieldName behavior
end;

procedure TVittixCellConditionTests.FirstEnabledMatchWins;
var Next: TVittixDBGridCellCondition;
begin
  Prepare(ftLargeint); SetValue(5); FRule.Value := '5';
  Next := FGrid.ColumnInfo[0].CellConditions.Add;
  Next.Value := '5'; Next.BackgroundColor := clBlue;
  Paint(True);
  FRule.Enabled := False;
  FGrid.Canvas.Brush.Color := clWhite;
  FGrid.Controller.DoDrawColumnCell(Rect(0, 0, 100, 24), 0, FGrid.Columns[0], []);
  Assert.AreEqual<TColor>(clBlue, FGrid.Canvas.Brush.Color);
end;

procedure TVittixCellConditionTests.FormatCell(Sender: TObject; Column: TColumn; Field: TField;
  var Background, Foreground: TColor);
begin
  Assert.AreSame(FGrid.Controller, Sender);
  Assert.AreSame(FData.Fields[0], Field);
  Assert.AreSame(FGrid.Columns[0], Column);
  Inc(FCalls);
  if FRaise then raise EAbort.Create('application format callback');
  if FClearRules then FGrid.ColumnInfo[0].CellConditions.Clear;
  Background := clBlue; Foreground := clLime;
end;

procedure TVittixCellConditionTests.CallbackRunsAfterRulesWithFacadeSender;
begin
  Prepare(ftLargeint); SetValue(5); FRule.Value := '5';
  FGrid.OnFormatCell := FormatCell;
  FGrid.Controller.DoDrawColumnCell(Rect(0, 0, 100, 24), 0, FGrid.Columns[0], []);
  Assert.AreEqual(1, FCalls);
  Assert.AreEqual<TColor>(clBlue, FGrid.Canvas.Brush.Color);
  Assert.AreEqual<TColor>(clLime, FGrid.Canvas.Font.Color);
end;

procedure TVittixCellConditionTests.SelectedAndFixedCellsSkipRulesAndCallback;
begin
  Prepare(ftLargeint); SetValue(5); FRule.Value := '5'; FGrid.OnFormatCell := FormatCell;
  Paint(False, [gdSelected]); Paint(False, [gdFixed]);
  Assert.AreEqual(0, FCalls);
end;

procedure TVittixCellConditionTests.CallbackExceptionsPropagate;
begin
  Prepare(ftLargeint); SetValue(5); FGrid.OnFormatCell := FormatCell; FRaise := True;
  Assert.WillRaise(procedure begin
    FGrid.Controller.DoDrawColumnCell(Rect(0, 0, 100, 24), 0, FGrid.Columns[0], []);
  end, EAbort);
end;

procedure TVittixCellConditionTests.CallbacksSurviveDatasetReopen;
begin
  Prepare(ftLargeint); SetValue(5); FGrid.OnFormatCell := FormatCell;
  FData.Close; TClientDataSet(FData).CreateDataSet;
  FData.Append; FData.Fields[0].AsLargeInt := 7; FData.Post;
  FGrid.Controller.DoDrawColumnCell(Rect(0, 0, 100, 24), 0, FGrid.Columns[0], []);
  Assert.AreEqual(1, FCalls);
end;

procedure TVittixCellConditionTests.DisabledMemoRulesDoNotReadPayload;
var Trap: TTrapConditionMemo;
begin
  FData := TClientDataSet.Create(nil);
  FData.FieldDefs.Add('Value', ftWideMemo);
  Trap := TTrapConditionMemo.Create(FData); Trap.FieldName := 'Value'; Trap.DataSet := FData;
  TClientDataSet(FData).CreateDataSet;
  FData.Append; Trap.AsString := 'payload'; FData.Post;
  FGrid := CreateHeadlessGrid(FData, FForm); FGrid.AlternatingRowColors := False;
  FRule := FGrid.ColumnInfo[0].CellConditions.Add;
  FRule.Enabled := False; Paint(False);
  FRule.Enabled := True; FRule.OperatorKind := vccoIsNotNull; FRule.BackgroundColor := clRed; Paint(True);
end;

procedure TVittixCellConditionTests.EditBufferIsNotPostedOrNavigated;
var Bookmark: TBookmark;
begin
  Prepare(ftLargeint); SetValue(5); Bookmark := FData.Bookmark;
  FData.Edit; FData.Fields[0].AsLargeInt := 6; FRule.Value := '6'; Paint(True);
  Assert.AreEqual(dsEdit, FData.State);
  Assert.AreEqual(0, FData.CompareBookmarks(Bookmark, FData.Bookmark));
  FData.Cancel;
end;

procedure TVittixCellConditionTests.ConditionsAssignCopiesIndependentMetadata;
var Copy: TVittixDBGridColumns;
begin
  Prepare(ftLargeint); FRule.OperatorKind := vccoBetween; FRule.Value := '1'; FRule.Value2 := '9';
  Copy := TVittixDBGridColumns.Create(nil);
  try
    Copy.Assign(FGrid.ColumnInfo);
    Assert.AreEqual(vccmTyped, Copy[0].CellConditions[0].ValueMode);
    Assert.AreEqual('9', Copy[0].CellConditions[0].Value2);
    Copy[0].CellConditions[0].Value := '2';
    Assert.AreEqual('1', FRule.Value);
  finally Copy.Free end;
end;

procedure TVittixCellConditionTests.JsonAndLayoutRoundTripTypedRules;
var Text: string; Stream: TMemoryStream;
begin
  Prepare(ftLargeint); SetValue(5); FRule.OperatorKind := vccoBetween;
  FRule.Value := '1'; FRule.Value2 := '9';
  Text := CellConditionsToJson(FGrid.ColumnInfo[0].CellConditions);
  CellConditionsFromJson(FGrid.ColumnInfo[0].CellConditions, Text); Paint(True);
  Stream := TMemoryStream.Create;
  try
    FGrid.Controller.SaveLayoutToStream(Stream);
    FGrid.ColumnInfo[0].CellConditions.Clear;
    Stream.Position := 0; FGrid.Controller.LoadLayoutFromStream(Stream); Paint(True);
    Assert.AreEqual(vccmTyped, FGrid.ColumnInfo[0].CellConditions[0].ValueMode);
  finally Stream.Free end;
end;

procedure TVittixCellConditionTests.InvalidJsonPreservesExistingRules;
begin
  Prepare(ftLargeint); FRule.Value := '5';
  Assert.WillRaise(procedure begin
    CellConditionsFromJson(FGrid.ColumnInfo[0].CellConditions, '[{"operatorKind":999}]');
  end, EConvertError);
  Assert.AreSame(FRule, FGrid.ColumnInfo[0].CellConditions[0]);
  Assert.AreEqual('5', FRule.Value);
end;

procedure TVittixCellConditionTests.LegacyJsonDefaultsAndOperatorOrdinals;
begin
  Prepare(ftLargeint); SetValue(5);
  CellConditionsFromJson(FGrid.ColumnInfo[0].CellConditions,
    '[{"operatorKind":0,"value":"5","backgroundColor":255}]');
  Assert.AreEqual(vccmText, FGrid.ColumnInfo[0].CellConditions[0].ValueMode);
  Assert.AreEqual(8, Ord(vccoLessOrEqual)); Paint(True);
end;

procedure TVittixCellConditionTests.TypedRuleDfmRoundTrip;
var Binary: TMemoryStream; Copy: TVittixDBGrid;
begin
  FGrid := TVittixDBGrid.Create(nil);
  FForm := nil;
  FGrid.Columns.Clear; FGrid.Columns.Add.FieldName := 'Value';
  FGrid.ColumnInfo.Add.FieldName := 'Value';
  FRule := FGrid.ColumnInfo.FindByFieldName('Value').CellConditions.Add;
  FRule.ValueMode := vccmTyped;
  FRule.Value := '1'; FRule.Value2 := '9'; FRule.OperatorKind := vccoBetween;
  Binary := TMemoryStream.Create; Copy := TVittixDBGrid.Create(nil);
  try
    Binary.WriteComponent(FGrid); Binary.Position := 0;
    Binary.Position := 0; Binary.ReadComponent(Copy);
    Assert.AreEqual(1, Copy.ColumnInfo.Count, 'column info');
    Assert.AreEqual(1, Copy.ColumnInfo[0].CellConditions.Count, 'conditions');
    Assert.AreEqual(vccmTyped, Copy.ColumnInfo[0].CellConditions[0].ValueMode);
    Assert.AreEqual(vccoBetween, Copy.ColumnInfo[0].CellConditions[0].OperatorKind);
    Assert.AreEqual('9', Copy.ColumnInfo[0].CellConditions[0].Value2);
  finally Copy.Free; Binary.Free; FreeAndNil(FGrid) end;
end;

procedure TVittixCellConditionTests.OtherNativeIntegerClasses(CaseIndex: Integer);
const Types: array[0..6] of TFieldType = (ftSmallint, ftInteger, ftWord, ftLongWord,
  ftShortint, ftByte, ftAutoInc);
var Value: Int64;
begin
  Prepare(Types[CaseIndex]);
  if Types[CaseIndex] = ftAutoInc then Value := FData.Fields[0].AsLargeInt
  else
  begin
    Value := 123;
    if Types[CaseIndex] = ftLongWord then Value := High(Cardinal);
    FData.Edit; FData.Fields[0].AsLargeInt := Value; FData.Post;
  end;
  Assert.AreEqual(Value, FData.Fields[0].AsLargeInt);
  FRule.Value := IntToStr(Value); Paint(True);
end;

procedure TVittixCellConditionTests.FloatingFieldsKeepApproximateSemantics(FireDAC: Boolean);
var Rounded: Double;
begin
  Prepare(ftFloat, FireDAC); SetValue(1.5);
  FRule.Value := '1.5'; Paint(True);
  FRule.Value := '1.5000000000000000000000000001';
  Assert.IsTrue(TryStrToFloat(FRule.Value, Rounded, TFormatSettings.Invariant));
  Paint(FData.Fields[0].AsFloat = Rounded); // platform RTL Double semantics
  FRule.Value := '1.6'; FRule.OperatorKind := vccoLessThan; Paint(True);
  FRule.Value := 'NaN'; FRule.OperatorKind := vccoNotEquals; Paint(False);
end;

procedure TVittixCellConditionTests.CustomNumericAccessorsRequireCallback;
var Trap: TTrapConditionInteger;
begin
  FData := TClientDataSet.Create(nil); FData.FieldDefs.Add('Value', ftLargeint);
  Trap := TTrapConditionInteger.Create(FData); Trap.FieldName := 'Value'; Trap.DataSet := FData;
  TClientDataSet(FData).CreateDataSet;
  FData.Append; Trap.AsLargeInt := 5; FData.Post;
  FGrid := CreateHeadlessGrid(FData, FForm); FGrid.AlternatingRowColors := False;
  FRule := FGrid.ColumnInfo[0].CellConditions.Add;
  FRule.BackgroundColor := clRed; FRule.ValueMode := vccmTyped; FRule.Value := '5';
  Paint(False);
end;

procedure TVittixCellConditionTests.CallbackWorksWithoutRulesAndCanClearThem;
begin
  Prepare(ftLargeint); SetValue(5); FRule.Value := '5';
  FGrid.OnFormatCell := FormatCell; FClearRules := True;
  FGrid.Controller.DoDrawColumnCell(Rect(0, 0, 100, 24), 0, FGrid.Columns[0], []);
  Assert.AreEqual(0, FGrid.ColumnInfo[0].CellConditions.Count);
  FGrid.Controller.DoDrawColumnCell(Rect(0, 0, 100, 24), 0, FGrid.Columns[0], []);
  Assert.AreEqual(2, FCalls);
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixCellConditionTests);
end.
