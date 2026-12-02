unit Vittix.Tests.ExactFilter;

interface

uses
  System.SysUtils, System.Classes, System.Variants, System.IOUtils, Data.DB, Data.FmtBcd,
  Datasnap.DBClient, FireDAC.Comp.Client, FireDAC.Comp.DataSet, Vcl.Forms,
  DUnitX.TestFramework, Vittix.DBGrid, Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Filter.Engine, Vittix.DBGrid.Exact.Aggregation,
  Vittix.DBGrid.Diagnostics,
  Vittix.DBGrid.Aggregation.Engine, Vittix.Tests.TestData;

type
  [TestFixture]
  TVittixExactFilterTests = class
  private
    FData: TDataSet;
    FCols: TVittixDBGridColumns;
    FEngine: TVittixDBGridFilterEngine;
    FSavedLocale: TFormatSettings;
    procedure CreateData(MemoryTable: Boolean; Kind: TFieldType;
      const Values: array of string; Scale: Integer = 8);
    procedure Apply(const Expression: string);
    function IDs: string;
    procedure CustomText(Sender: TField; var Text: string; DisplayText: Boolean);
    procedure EvenIDs(DataSet: TDataSet; var Accept: Boolean);
    procedure CalculateLargeInt(DataSet: TDataSet);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [TestCase('Exact CDS', 'False,False')]
    [TestCase('Exact FD', 'True,False')]
    [TestCase('Default CDS', 'False,True')]
    [TestCase('Default FD', 'True,True')]
    procedure IntegralBoundaries(MemoryTable, Legacy: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure DefaultIntegerFractionalThresholds(MemoryTable: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure DefaultInvalidOperandFailsAndRecovers(MemoryTable: Boolean);
    [TestCase('CDS legacy totals', 'False,False')]
    [TestCase('FD legacy totals', 'True,False')]
    [TestCase('CDS exact totals', 'False,True')]
    [TestCase('FD exact totals', 'True,True')]
    procedure DefaultControllerReappliesAndInvalidatesTotals(MemoryTable, ExactTotals: Boolean);
    [TestCase('Exact CDS', 'False,False')]
    [TestCase('Exact FD', 'True,False')]
    [TestCase('Default CDS', 'False,True')]
    [TestCase('Default FD', 'True,True')]
    procedure DecimalOperatorsAndAggregation(MemoryTable, Legacy: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FDMemTable', 'True')]
    procedure DecimalScales(MemoryTable: Boolean);
    [TestCase('SmallInt', '2,-32768,32767')]
    [TestCase('Integer', '3,-2147483648,2147483647')]
    [TestCase('Word', '4,0,65535')]
    [TestCase('AutoInc', '14,1,2')]
    [TestCase('LongWord', '42,0,4294967295')]
    [TestCase('ShortInt', '43,-128,127')]
    [TestCase('Byte', '44,0,255')]
    procedure IntegralMappings(Kind: Integer; const LowValue, HighValue: string);
    [Test] procedure StrictLocaleGrammar;
    [Test] procedure InvalidInstallationAndRecovery;
    [Test] procedure SourceFailureInvalidatesAggregate;
    [Test] procedure DisplayCompatibilityAndModeSwitch;
    [Test] procedure GroupsAndApplicationFilter;
    [Test] procedure LocaleAndFieldLifetime;
    [Test] procedure ControllerModeIndependenceAndReapply;
    [TestCase('Special', '1')]
    [TestCase('Scale29', '2')]
    [TestCase('Precision64', '3')]
    [TestCase('ConversionError', '4')]
    [TestCase('InvalidDigit', '5')]
    procedure UntrustedNativeSourceValidationAndRecovery(InvalidKind: Integer);
    [Test] procedure SavedFiltersLayoutAndDatasetReplacement;
    [Test] procedure PersistentFieldRename;
    [Test] procedure CompilationCountsAndNullTransitions;
    [Test] procedure EmptyGroupAndUnusedColumnDoNotChangePredicates;
    [TestCase('Calculated', 'False')]
    [TestCase('Lookup', 'True')]
    procedure DerivedNumericFields(LookupField: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FDMemTable', 'True')]
    procedure LargeIntIntegratedAggregates(MemoryTable: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FDMemTable', 'True')]
    procedure FourDecimalNativeBcd(MemoryTable: Boolean);
  end;

implementation

type
  TInvalidExactSource = class(TFMTBCDField)
  public
    Invalid: Boolean;
    InvalidKind: Integer;
  protected
    function GetAsBCD: TBcd; override;
  end;

function TInvalidExactSource.GetAsBCD: TBcd;
begin
  Result := inherited GetAsBCD;
  if Invalid then
    case InvalidKind of
      1: Result.SignSpecialPlaces := Result.SignSpecialPlaces or $40;
      2: Result.SignSpecialPlaces := (Result.SignSpecialPlaces and $C0) or 29;
      3: Result.Precision := 64;
      4: raise EConvertError.Create('Synthetic exact source conversion failure');
      5: Result.Fraction[0] := $F0;
    end;
end;

procedure TVittixExactFilterTests.Setup;
begin
  FData := nil;
  FCols := nil;
  FEngine := nil;
  FSavedLocale := FormatSettings;
  FormatSettings := TFormatSettings.Create('en-US');
end;

procedure TVittixExactFilterTests.TearDown;
begin
  FreeAndNil(FEngine);
  FreeAndNil(FCols);
  FreeAndNil(FData);
  FormatSettings := FSavedLocale;
end;

procedure TVittixExactFilterTests.CreateData(MemoryTable: Boolean;
  Kind: TFieldType; const Values: array of string; Scale: Integer);
var
  Defs: TFieldDefs;
  Def: TFieldDef;
  I: Integer;
  B: TBcd;
  Precision, Places: Integer;
begin
  if MemoryTable then FData := TFDMemTable.Create(nil)
  else FData := TClientDataSet.Create(nil);
  Defs := FData.FieldDefs;
  Defs.Add('ID', ftInteger);
  Def := Defs.AddFieldDef;
  Def.Name := 'V';
  Def.DataType := Kind;
  if Kind in [ftBCD, ftFMTBcd] then
  begin
    Def.Precision := 63;
    Def.Size := Scale;
    if Kind = ftBCD then Def.Precision := 18;
  end;
  if MemoryTable then TFDMemTable(FData).CreateDataSet
  else TClientDataSet(FData).CreateDataSet;
  for I := 0 to High(Values) do
  begin
    FData.Append;
    FData.FieldByName('ID').AsInteger := I + 1;
    if Values[I] <> 'null' then
      if Kind in [ftBCD, ftFMTBcd] then
      begin
        Assert.IsTrue(TryParseExactDecimalText(Values[I], TFormatSettings.Invariant,
          B, Precision, Places), Values[I]);
        FData.FieldByName('V').AsBCD := B;
      end
      else if Kind = ftCurrency then
        FData.FieldByName('V').AsCurrency := StrToCurr(Values[I], TFormatSettings.Invariant)
      else
        FData.FieldByName('V').AsLargeInt := StrToInt64(Values[I]);
    FData.Post;
  end;
  FCols := CreateMatchingColumns(FData);
  FEngine := TVittixDBGridFilterEngine.Create(FData, FCols);
  FEngine.NumericMode := vfnExact;
end;

procedure TVittixExactFilterTests.Apply(const Expression: string);
begin
  FCols.FindByFieldName('V').HasFilter := True;
  FCols.FindByFieldName('V').FilterText := Expression;
  if FEngine.Active then FEngine.ApplyFilter else FEngine.Active := True;
end;

function TVittixExactFilterTests.IDs: string;
begin
  Result := '';
  FData.DisableControls;
  try
  FData.First;
  while not FData.Eof do
  begin
    Result := Result + FData.FieldByName('ID').AsString + ',';
    FData.Next;
  end;
  finally
    FData.EnableControls;
  end;
end;

procedure TVittixExactFilterTests.IntegralBoundaries(MemoryTable, Legacy: Boolean);
begin
  CreateData(MemoryTable, ftLargeint,
    ['-9223372036854775808', '-9007199254740993', '-9007199254740992',
     '-9007199254740991', '10', '11', '9007199254740991',
     '9007199254740992', '9007199254740993', '9223372036854775807', 'null']);
  if Legacy then FEngine.NumericMode := vfnLegacy;
  Apply('>9007199254740992'); Assert.AreEqual('9,10,', IDs);
  Apply('>=9007199254740992'); Assert.AreEqual('8,9,10,', IDs);
  Apply('<-9007199254740992'); Assert.AreEqual('1,2,', IDs);
  Apply('<=-9007199254740992'); Assert.AreEqual('1,2,3,', IDs);
  Apply('>9223372036854775807'); Assert.AreEqual('', IDs);
  Apply('<-9223372036854775808'); Assert.AreEqual('', IDs);
  Apply('<9223372036854775808'); Assert.AreEqual('1,2,3,4,5,6,7,8,9,10,', IDs);
  Apply('>-9223372036854775809'); Assert.AreEqual('1,2,3,4,5,6,7,8,9,10,', IDs);
  Apply('..10.5|11'); Assert.AreEqual('6,', IDs);
  Apply('!..10.5|11'); Assert.AreEqual('1,2,3,4,5,7,8,9,10,', IDs);
  Apply('..11|10'); Assert.AreEqual('', IDs);
  Apply('!..11|10'); Assert.AreEqual('1,2,3,4,5,6,7,8,9,10,', IDs);
  Apply('null'); Assert.AreEqual('11,', IDs);
end;

procedure TVittixExactFilterTests.IntegralMappings(Kind: Integer;
  const LowValue, HighValue: string);
begin
  CreateData(True, TFieldType(Kind), [LowValue, HighValue]);
  Apply('>' + LowValue);
  Assert.AreEqual('2,', IDs);
  Apply('<=' + LowValue);
  Assert.AreEqual('1,', IDs);
end;

procedure TVittixExactFilterTests.DefaultIntegerFractionalThresholds(MemoryTable: Boolean);
begin
  CreateData(MemoryTable, ftInteger, ['-1', '0', '1', '2', 'null']);
  FEngine.NumericMode := vfnLegacy;
  Apply('>0.9999999999999999999999999999'); Assert.AreEqual('3,4,', IDs);
  Apply('<1.0000000000000000000000000001'); Assert.AreEqual('1,2,3,', IDs);
  Apply('..0.9999999999999999999999999999|1.0000000000000000000000000001');
  Assert.AreEqual('3,', IDs);
  Apply('!..0.9999999999999999999999999999|1.0000000000000000000000000001');
  Assert.AreEqual('1,2,4,', IDs);
  Apply('<-0.9999999999999999999999999999'); Assert.AreEqual('1,', IDs);
  Apply('>=-0.9999999999999999999999999999'); Assert.AreEqual('2,3,4,', IDs);
end;

procedure TVittixExactFilterTests.DefaultInvalidOperandFailsAndRecovers(MemoryTable: Boolean);
begin
  CreateData(MemoryTable, ftLargeint, ['1', '2', 'null']);
  FEngine.NumericMode := vfnLegacy;
  Apply('>1'); Assert.AreEqual('2,', IDs);
  Assert.WillRaise(procedure begin Apply('>invalid') end, EVittixExactFilterError);
  Assert.IsFalse(FData.ControlsDisabled);
  Assert.IsFalse(FEngine.FilterHookInstalled);
  Assert.WillRaise(procedure begin FEngine.AcceptCurrentRecord end, EVittixExactFilterError);
  Apply('>=1'); Assert.AreEqual('1,2,', IDs);
  Assert.AreEqual('', FEngine.ExactFilterError);
end;

procedure TVittixExactFilterTests.DefaultControllerReappliesAndInvalidatesTotals(
  MemoryTable, ExactTotals: Boolean);
var
  Form: TForm;
  Grid: TVittixDBGrid;
  Info: TVittixDBGridColumnInfo;
begin
  CreateData(MemoryTable, ftLargeint, ['1', '2', 'null']);
  Grid := CreateHeadlessGrid(FData, Form);
  try
    if ExactTotals then Grid.Controller.AggregationNumericMode := vanExact;
    Info := Grid.ColumnInfo.FindByFieldName('V');
    Info.HasFilter := True; Info.FilterText := '>=1';
    Grid.Controller.SetColumnAggregation(Grid.Controller.FindColumnByFieldName('V'), vatSum);
    Grid.Controller.RefreshFiltering;
    Assert.AreEqual('1,2,', IDs);
    Info.FilterText := '>1';
    Grid.Controller.RefreshFiltering;
    Assert.AreEqual('2,', IDs, 'Active default filter must reapply');
    Assert.AreEqual('2', Grid.Controller.FooterDisplayText('V'));
    Info.FilterText := '>invalid';
    Assert.WillRaise(procedure begin Grid.Controller.RefreshFiltering end, EVittixExactFilterError);
    Assert.IsTrue(VarIsNull(Grid.Controller.AggregationEngine.GetAggregation(Info)));
    Assert.IsTrue(VarIsNull(Info.Aggregation.GetValue(vatSum)));
    Assert.IsFalse(FData.ControlsDisabled);
    Info.FilterText := '>=1';
    Grid.Controller.RefreshFiltering;
    Assert.AreEqual('1,2,', IDs);
    Assert.AreEqual('3', Grid.Controller.FooterDisplayText('V'));
  finally Form.Free; end;
end;

procedure TVittixExactFilterTests.DecimalOperatorsAndAggregation(MemoryTable, Legacy: Boolean);
var
  Agg: TVittixDBGridAggregationEngine;
  Info: TVittixDBGridColumnInfo;
  R: TVittixExactAggregateResult;
  K: Integer;
const
  Types: array[0..4] of TVittixAggregationType = (vatSum, vatCount, vatAvg, vatMin, vatMax);
  Expected: array[0..4] of string = ('2.00000003', '2', '1.000000015', '1.00000001', '1.00000002');
begin
  CreateData(MemoryTable, ftFMTBcd,
    ['-1.00000001', '1.00000000', '1.00000001', '1.00000002', 'null']);
  if Legacy then FEngine.NumericMode := vfnLegacy;
  Apply('>1'); Assert.AreEqual('3,4,', IDs);
  Apply('>=1.00000001'); Assert.AreEqual('3,4,', IDs);
  Apply('<1'); Assert.AreEqual('1,', IDs);
  Apply('<=1'); Assert.AreEqual('1,2,', IDs);
  Apply('!..1|1.00000001'); Assert.AreEqual('1,4,', IDs);
  Apply('..1.00000001|1.00000002'); Assert.AreEqual('3,4,', IDs);
  Agg := TVittixDBGridAggregationEngine.Create(FData, FCols);
  try
    Agg.NumericMode := vanExact;
    Agg.ExactAvgOutputScale := 9;
    Info := FCols.FindByFieldName('V');
    for K := 0 to High(Types) do
    begin
      Info.AggregationType := Types[K];
      Agg.Recalculate;
      R := Agg.GetExactAggregation(Info);
      Assert.AreEqual(Ord(veasValid), Ord(R.Status));
      if Types[K] = vatCount then Assert.AreEqual<Int64>(2, R.NonNullCount)
      else Assert.AreEqual(Expected[K], BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant));
    end;
    Apply('>2');
    Agg.Recalculate;
    Assert.AreEqual(Ord(veasEmpty), Ord(Agg.GetExactAggregation(Info).Status));
  finally
    Agg.Free;
  end;
end;

procedure TVittixExactFilterTests.DecimalScales(MemoryTable: Boolean);
begin
  CreateData(MemoryTable, ftFMTBcd,
    ['-0.0000000000000000000000000001', '0',
     '0.0000000000000000000000000001', '1.234567', '1.23456789',
     '1234.12345678'], 28);
  Apply('>0'); Assert.AreEqual('3,4,5,6,', IDs);
  Apply('..1.234567|1.2345678900000000000000000000'); Assert.AreEqual('4,5,', IDs);
  Apply('>1234.12345677'); Assert.AreEqual('6,', IDs);
end;

procedure TVittixExactFilterTests.StrictLocaleGrammar;
var
  B: TBcd;
  P, S: Integer;
  Settings: TFormatSettings;
  Text: string;
begin
  Settings := TFormatSettings.Create('en-US');
  for Text in ['+001.2300', '-0', '.5', '  $1,234.5000  ', '1,234.50$'] do
    Assert.IsTrue(TryParseExactDecimalText(Text, Settings, B, P, S), Text);
  for Text in ['1,2', '1,,234', '12,34.5', '1 2', '1$2', '1e3', 'NaN',
    'Infinity', '--1', '1.2.3', '.', '1.', '1,234,', '1.00000000000000000000000000001'] do
    Assert.IsFalse(TryParseExactDecimalText(Text, Settings, B, P, S), Text);
  Assert.IsFalse(TryParseExactDecimalText(StringOfChar('9', 64), Settings, B, P, S));
  Assert.IsTrue(TryParseExactDecimalText(StringOfChar('9', 63), Settings, B, P, S));
  Settings.DecimalSeparator := ','; Settings.ThousandSeparator := '.';
  Assert.IsTrue(TryParseExactDecimalText('-1.234,5000', Settings, B, P, S));
  Assert.AreEqual('-1234.5', BcdToStr(B, TFormatSettings.Invariant));
  Assert.IsFalse(TryParseExactDecimalText('1,234.50', Settings, B, P, S));
end;

procedure TVittixExactFilterTests.InvalidInstallationAndRecovery;
begin
  CreateData(True, ftInteger, ['10', '11']);
  Apply('>10'); Assert.AreEqual('2,', IDs);
  Assert.WillRaise(procedure begin Apply('>1,2'); end, EVittixExactFilterError);
  Assert.IsFalse(FData.ControlsDisabled);
  Assert.IsFalse(FEngine.FilterHookInstalled);
  Assert.IsTrue(FEngine.ExactFilterError <> '');
  Assert.WillRaise(procedure begin FEngine.AcceptCurrentRecord; end, EVittixExactFilterError);
  Apply('>10.5'); Assert.AreEqual('2,', IDs);
  Assert.AreEqual('', FEngine.ExactFilterError);
end;

procedure TVittixExactFilterTests.SourceFailureInvalidatesAggregate;
var
  Form: TForm;
  Grid: TVittixDBGrid;
  Info: TVittixDBGridColumnInfo;
begin
  CreateData(True, ftCurrency, ['1.0001', '1.0002']);
  Grid := CreateHeadlessGrid(FData, Form);
  try
    Grid.Controller.AggregationNumericMode := vanExact;
    Grid.Controller.FilterNumericMode := vfnExact;
    Info := Grid.ColumnInfo.FindByFieldName('V');
    Info.HasFilter := True; Info.FilterText := '>1';
    Assert.WillRaise(procedure begin Grid.Controller.RefreshFiltering; end,
      EVittixExactFilterError);
    Assert.AreEqual(Ord(veasInvalid),
      Ord(Grid.Controller.GetExactAggregation(Info).Status));
    Assert.IsTrue(VarIsNull(Grid.Controller.GetExactAggregation(Info).Value));
  finally
    Form.Free;
  end;
end;

procedure TVittixExactFilterTests.CustomText(Sender: TField; var Text: string;
  DisplayText: Boolean);
begin
  Text := 'label';
end;

procedure TVittixExactFilterTests.DisplayCompatibilityAndModeSwitch;
begin
  CreateData(True, ftLargeint, ['9007199254740992', '9007199254740993']);
  FData.FieldByName('V').OnGetText := CustomText;
  Apply('=label'); Assert.AreEqual('1,2,', IDs);
  Apply('<>label'); Assert.AreEqual('', IDs);
  Apply('^lab'); Assert.AreEqual('1,2,', IDs);
  Apply('el$'); Assert.AreEqual('', IDs); // DSL suffix is a prefix operator
  Apply('$bel'); Assert.AreEqual('1,2,', IDs);
  Apply('!lab'); Assert.AreEqual('', IDs);
  TNumericField(FData.FieldByName('V')).DisplayFormat := '0.00';
  Apply('>9007199254740992'); Assert.AreEqual('2,', IDs);
  FData.FieldByName('V').OnGetText := nil;
  TNumericField(FData.FieldByName('V')).DisplayFormat := '';
  FEngine.NumericMode := vfnLegacy; Assert.AreEqual('2,', IDs);
  FEngine.NumericMode := vfnExact; Assert.AreEqual('2,', IDs);
end;

procedure TVittixExactFilterTests.EvenIDs(DataSet: TDataSet; var Accept: Boolean);
begin
  Accept := (DataSet.FieldByName('ID').AsInteger mod 2) = 0;
end;

procedure TVittixExactFilterTests.GroupsAndApplicationFilter;
var
  Groups: TVittixFilterConditionGroups;
begin
  CreateData(True, ftInteger, ['1', '2', '3', '4', 'null']);
  FData.OnFilterRecord := EvenIDs;
  SetLength(Groups, 2); SetLength(Groups[0], 2); SetLength(Groups[1], 1);
  Groups[0][0].FieldName := 'V'; Groups[0][0].FilterText := '>1.5';
  Groups[0][1].FieldName := 'V'; Groups[0][1].FilterText := '<2.5';
  Groups[1][0].FieldName := 'V'; Groups[1][0].FilterText := '>=4';
  FEngine.SetFilterGroups(Groups); FEngine.Active := True;
  Assert.AreEqual('2,4,', IDs);
  FEngine.GlobalSearchText := '3'; FEngine.ApplyFilter;
  Assert.AreEqual('', IDs);
  FEngine.GlobalSearchText := ''; FEngine.ApplyFilter;
  Assert.AreEqual('2,4,', IDs);
end;

procedure TVittixExactFilterTests.LocaleAndFieldLifetime;
begin
  CreateData(True, ftInteger, ['1', '2']);
  Apply('>1.5'); Assert.AreEqual('2,', IDs);
  FData.Close;
  FData.Open;
  FData.AppendRecord([1, 1]);
  FData.AppendRecord([2, 2]);
  FEngine.ResetFieldCache;
  Apply('>1.5'); Assert.AreEqual('2,', IDs);
  FormatSettings.DecimalSeparator := ',';
  FormatSettings.ThousandSeparator := '.';
  Apply('>1,5'); Assert.AreEqual('2,', IDs);
  FCols.FindByFieldName('V').FieldName := 'missing';
  Assert.WillRaise(procedure begin FEngine.ApplyFilter; end, EVittixExactFilterError);
  FCols[1].FieldName := 'V';
  Apply('>1,5'); Assert.AreEqual('2,', IDs);
end;

procedure TVittixExactFilterTests.ControllerModeIndependenceAndReapply;
var
  Form: TForm;
  Grid: TVittixDBGrid;
  Info: TVittixDBGridColumnInfo;
begin
  CreateData(True, ftLargeint, ['9007199254740992', '9007199254740993']);
  Grid := CreateHeadlessGrid(FData, Form);
  try
    Assert.AreEqual(Ord(vfnLegacy), Ord(Grid.Controller.FilterNumericMode));
    Grid.Controller.AggregationNumericMode := vanExact;
    Assert.AreEqual(Ord(vfnLegacy), Ord(Grid.Controller.FilterNumericMode));
    Grid.Controller.FilterNumericMode := vfnExact;
    Info := Grid.ColumnInfo.FindByFieldName('V');
    Info.HasFilter := True; Info.FilterText := '>9007199254740992';
    Grid.Controller.SetColumnAggregation(Grid.Controller.FindColumnByFieldName('V'), vatSum);
    Grid.Controller.RefreshFiltering;
    Assert.AreEqual('2,', IDs);
    Assert.AreEqual<Int64>(9007199254740993,
      Int64(Grid.Controller.GetExactAggregation(Info).Value));
    Info.FilterText := '<0';
    Grid.Controller.RefreshFiltering;
    Assert.AreEqual('', IDs);
    Assert.AreEqual(Ord(veasEmpty), Ord(Grid.Controller.GetExactAggregation(Info).Status));
  finally
    Form.Free;
  end;
end;

procedure TVittixExactFilterTests.UntrustedNativeSourceValidationAndRecovery(InvalidKind: Integer);
var
  Field: TInvalidExactSource;
  ID: TIntegerField;
  Form: TForm;
  Grid: TVittixDBGrid;
  Info: TVittixDBGridColumnInfo;
  B: TBcd;
begin
  FData := TFDMemTable.Create(nil);
  ID := TIntegerField.Create(FData); ID.FieldName := 'ID'; ID.DataSet := FData;
  Field := TInvalidExactSource.Create(FData);
  Field.InvalidKind := InvalidKind;
  Field.FieldName := 'V'; Field.Precision := 18; Field.Size := 8; Field.DataSet := FData;
  TFDMemTable(FData).CreateDataSet;
  FData.AppendRecord([1, VarFMTBcdCreate('1.00000001', 18, 8)]);
  // Keep independent representation/conversion guard coverage. B9-A rejects
  // this custom accessor before installing an exact relational predicate.
  Field.Invalid := True;
  Assert.IsFalse(TryGetFieldBcd(Field, B));
  Field.Invalid := False;
  Assert.IsTrue(TryGetFieldBcd(Field, B));
  Grid := CreateHeadlessGrid(FData, Form);
  try
    Grid.Controller.AggregationNumericMode := vanExact;
    Grid.Controller.FilterNumericMode := vfnExact;
    Info := Grid.ColumnInfo.FindByFieldName('V');
    Info.HasFilter := True; Info.FilterText := '>1';
    Grid.Controller.SetColumnAggregation(Grid.Controller.FindColumnByFieldName('V'), vatSum);
    Assert.AreEqual(Ord(veasUnsupported), Ord(Grid.Controller.GetExactAggregation(Info).Status));
    Assert.WillRaise(procedure begin Grid.Controller.RefreshFiltering; end, EVittixExactFilterError);
    Assert.IsTrue(Grid.Controller.FilterEngine.ExactFilterError <> '');
    Assert.AreEqual(Ord(veasInvalid), Ord(Grid.Controller.AggregationEngine.GetExactAggregation(Info).Status));
    Assert.WillRaise(procedure begin Grid.Controller.RefreshFiltering; end, EVittixExactFilterError);
    Assert.IsFalse(FData.ControlsDisabled);
    // Reuse the controller with a trusted stored field and recover.
    Info.FieldName := 'ID'; Info.FilterText := '>0';
    Grid.Controller.RefreshFiltering;
    Assert.AreEqual('1,', IDs);
    Assert.AreEqual(Ord(veasValid), Ord(Grid.Controller.GetExactAggregation(Info).Status));
  finally
    Form.Free;
  end;
end;

procedure TVittixExactFilterTests.SavedFiltersLayoutAndDatasetReplacement;
var
  Form: TForm;
  Grid: TVittixDBGrid;
  Info: TVittixDBGridColumnInfo;
  Stream: TMemoryStream;
  TempFile: string;
  Other: TFDMemTable;
begin
  CreateData(True, ftLargeint, ['9007199254740992', '9007199254740993']);
  Grid := CreateHeadlessGrid(FData, Form);
  TempFile := TPath.Combine(TPath.GetTempPath, TGuid.NewGuid.ToString + '.json');
  Stream := TMemoryStream.Create;
  Other := TFDMemTable.Create(nil);
  try
    Grid.Controller.FilterSetsFileName := TempFile;
    Grid.Controller.FilterNumericMode := vfnExact;
    Info := Grid.ColumnInfo.FindByFieldName('V');
    Info.HasFilter := True; Info.FilterText := '>9007199254740992';
    Grid.Controller.RefreshFiltering;
    Grid.Controller.SaveCurrentFilterAs('Boundary');
    Grid.Controller.SaveLayoutToStream(Stream);
    Grid.Controller.ClearFilters;
    Assert.AreEqual('1,2,', IDs);
    Assert.IsTrue(Grid.Controller.ApplyFilterSet('Boundary'));
    Assert.AreEqual('2,', IDs);
    Grid.Controller.ClearFilters;
    Stream.Position := 0;
    Grid.Controller.LoadLayoutFromStream(Stream);
    Assert.AreEqual('2,', IDs);
    Other.FieldDefs.Add('ID', ftInteger); Other.FieldDefs.Add('V', ftLargeint);
    Other.CreateDataSet; Other.AppendRecord([7, Int64(9007199254740994)]);
    Grid.DataSource.DataSet := Other;
    Assert.AreEqual(Ord(vfnExact), Ord(Grid.Controller.FilterEngine.NumericMode));
    Grid.Controller.RefreshFiltering;
    Assert.AreEqual(1, CountVisibleRecords(Other));
    Assert.AreEqual(7, Other.FieldByName('ID').AsInteger);
    Grid.DataSource.DataSet := FData;
    Grid.Controller.RefreshFiltering;
    Assert.AreEqual('2,', IDs);
  finally
    Form.Free; Other.Free; Stream.Free;
    if TFile.Exists(TempFile) then TFile.Delete(TempFile);
  end;
end;

procedure TVittixExactFilterTests.PersistentFieldRename;
var
  Field: TLargeintField;
begin
  FData := TClientDataSet.Create(nil);
  FData.FieldDefs.Add('V', ftLargeint);
  Field := TLargeintField.Create(FData); Field.FieldName := 'V'; Field.DataSet := FData;
  TClientDataSet(FData).CreateDataSet; FData.AppendRecord([Int64(9007199254740993)]);
  FCols := CreateMatchingColumns(FData);
  FEngine := TVittixDBGridFilterEngine.Create(FData, FCols);
  FEngine.NumericMode := vfnExact;
  Apply('>9007199254740992');
  FData.Filtered := False; FData.Close;
  Field.FieldName := 'W'; FData.FieldDefs.Find('V').Name := 'W';
  TClientDataSet(FData).CreateDataSet; FData.AppendRecord([1]); FData.First;
  Assert.WillRaise(procedure begin FEngine.AcceptCurrentRecord; end, EVittixExactFilterError);
  FCols[0].FieldName := 'W'; FCols[0].FilterText := '>0';
  FEngine.ApplyFilter;
  Assert.IsTrue(FEngine.AcceptCurrentRecord);
end;

procedure TVittixExactFilterTests.CalculateLargeInt(DataSet: TDataSet);
begin
  DataSet.FieldByName('V').AsLargeInt := Int64(9007199254740992) + DataSet.FieldByName('ID').AsInteger;
end;

procedure TVittixExactFilterTests.DerivedNumericFields(LookupField: Boolean);
var
  Field: TField;
  Lookup: TClientDataSet;
  I: Integer;
begin
  Lookup := TClientDataSet.Create(nil);
  try
    Lookup.FieldDefs.Add('K', ftInteger); Lookup.FieldDefs.Add('N', ftLargeint);
    Lookup.CreateDataSet;
    for I := 0 to 2 do Lookup.AppendRecord([I, Int64(9007199254740992) + I]);
    FData := TClientDataSet.Create(nil);
    Field := TIntegerField.Create(FData); Field.FieldName := 'ID'; Field.DataSet := FData;
    Field := TLargeintField.Create(FData); Field.FieldName := 'V';
    if LookupField then
    begin
      Field.FieldKind := fkLookup; Field.KeyFields := 'ID'; Field.LookupDataSet := Lookup;
      Field.LookupKeyFields := 'K'; Field.LookupResultField := 'N';
    end
    else
    begin
      Field.FieldKind := fkCalculated; FData.OnCalcFields := CalculateLargeInt;
    end;
    Field.DataSet := FData;
    TClientDataSet(FData).CreateDataSet;
    for I := 0 to 2 do begin FData.Append; FData.FieldByName('ID').AsInteger := I; FData.Post; end;
    FCols := CreateMatchingColumns(FData);
    FEngine := TVittixDBGridFilterEngine.Create(FData, FCols);
    FEngine.NumericMode := vfnExact;
    Assert.WillRaise(procedure begin Apply('>9007199254740992'); end,
      EVittixExactFilterError);
    Assert.IsFalse(FEngine.FilterHookInstalled);
    FEngine.Active := False;
  finally
    Lookup.Free;
  end;
end;

procedure TVittixExactFilterTests.LargeIntIntegratedAggregates(MemoryTable: Boolean);
var
  Agg: TVittixDBGridAggregationEngine;
  Info: TVittixDBGridColumnInfo;
  R: TVittixExactAggregateResult;
  K: Integer;
  Text: string;
const
  Types: array[0..4] of TVittixAggregationType = (vatSum, vatCount, vatAvg, vatMin, vatMax);
  Expected: array[0..4] of string = ('18014398509481988', '2', '9007199254740994',
    '9007199254740993', '9007199254740995');
begin
  CreateData(MemoryTable, ftLargeint, ['-9007199254740995', '9007199254740993',
    '9007199254740995', 'null']);
  Apply('>9007199254740992'); Assert.AreEqual('2,3,', IDs);
  Agg := TVittixDBGridAggregationEngine.Create(FData, FCols);
  try
    Agg.NumericMode := vanExact;
    Info := FCols.FindByFieldName('V');
    for K := 0 to High(Types) do
    begin
      Info.AggregationType := Types[K]; Agg.Recalculate;
      R := Agg.GetExactAggregation(Info);
      Assert.AreEqual(Ord(veasValid), Ord(R.Status));
      if R.Kind = veakInt64 then Text := IntToStr(Int64(R.Value))
      else Text := BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant);
      Assert.AreEqual(Expected[K], Text);
    end;
  finally
    Agg.Free;
  end;
end;

procedure TVittixExactFilterTests.FourDecimalNativeBcd(MemoryTable: Boolean);
begin
  CreateData(MemoryTable, ftBCD, ['-1.0001', '1.0001', '1.0002', 'null'], 4);
  Apply('>1.0001'); Assert.AreEqual('3,', IDs);
  Apply('..-1.0001|1.0001'); Assert.AreEqual('1,2,', IDs);
end;

procedure TVittixExactFilterTests.CompilationCountsAndNullTransitions;
var
  Count: Int64;
begin
  CreateData(True, ftFMTBcd, ['1.00000001', 'null']);
  TVittixDBGridDiagnostics.Enabled := True;
  TVittixDBGridDiagnostics.Reset;
  try
    Apply('>1');
    Count := TVittixDBGridDiagnostics.Counter[vdcFilterConditionCompiles];
    Assert.AreEqual<Int64>(1, Count);
    Assert.AreEqual('1,', IDs);
    FEngine.AcceptCurrentRecord;
    Assert.AreEqual(Count, TVittixDBGridDiagnostics.Counter[vdcFilterConditionCompiles]);
    Assert.AreEqual<Int64>(0, TVittixDBGridDiagnostics.Counter[vdcFilterApproximateComparisons]);
    Assert.AreEqual<Int64>(0, TVittixDBGridDiagnostics.Counter[vdcFilterFallbackEvaluations]);
    FData.Filtered := False; FData.First;
    FData.Edit; FData.FieldByName('V').Clear; FData.Post;
    FData.Last; FData.Edit;
    FData.FieldByName('V').AsBCD := StrToBcd('1.00000002', TFormatSettings.Invariant);
    FData.Post;
    FEngine.ApplyFilter;
    Assert.AreEqual('2,', IDs);
  finally
    TVittixDBGridDiagnostics.Enabled := False;
  end;
end;

procedure TVittixExactFilterTests.EmptyGroupAndUnusedColumnDoNotChangePredicates;
var
  Groups: TVittixFilterConditionGroups;
begin
  CreateData(True, ftInteger, ['1', '2']);
  FCols.FindByFieldName('V').HasFilter := True;
  FCols.FindByFieldName('V').FilterText := '>invalid';
  SetLength(Groups, 2); SetLength(Groups[1], 1);
  Groups[1][0].FieldName := 'V'; Groups[1][0].FilterText := '>1.5';
  FEngine.SetFilterGroups(Groups);
  FEngine.Active := True;
  Assert.AreEqual('2,', IDs);
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixExactFilterTests);
end.
