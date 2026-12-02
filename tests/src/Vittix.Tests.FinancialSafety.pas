unit Vittix.Tests.FinancialSafety;

interface

uses System.SysUtils, Data.DB, DUnitX.TestFramework;

type
  [TestFixture]
  TVittixFinancialSafetyTests = class
  private
    FRestoreFailure: Boolean;
    FNavigationFailure: Boolean;
    procedure FailRestore(Data: TDataSet);
    procedure FailNavigation(Data: TDataSet);
  public
    [TestCase('CDS first', 'False,1')]
    [TestCase('CDS middle', 'False,2')]
    [TestCase('CDS last', 'False,3')]
    [TestCase('FD first', 'True,1')]
    [TestCase('FD middle', 'True,2')]
    [TestCase('FD last', 'True,3')]
    procedure FailedScanInvalidatesEveryColumn(Memory: Boolean; FailAt: Integer);
    [TestCase('Exact CDS', 'False,True')]
    [TestCase('Exact FD', 'True,True')]
    [TestCase('Legacy CDS', 'False,False')]
    [TestCase('Legacy FD', 'True,False')]
    procedure RestoreFailureBalancesControlsAndInvalidates(Memory, Exact: Boolean);
    [TestCase('CDS sum precision', 'False,0,2')]
    [TestCase('FD sum precision', 'True,0,2')]
    [TestCase('CDS avg precision', 'False,0,3')]
    [TestCase('FD avg precision', 'True,0,3')]
    [TestCase('CDS min precision', 'False,0,4')]
    [TestCase('FD min precision', 'True,0,4')]
    [TestCase('CDS max precision', 'False,0,5')]
    [TestCase('FD max precision', 'True,0,5')]
    [TestCase('CDS sum capacity', 'False,1,2')]
    [TestCase('FD sum capacity', 'True,1,2')]
    procedure LegacyDecimalRejectsLossAndRecovers(Memory: Boolean; Capacity, Operation: Integer);
    [TestCase('CDS legacy integer', 'False,0')]
    [TestCase('FD legacy integer', 'True,0')]
    [TestCase('CDS legacy currency', 'False,1')]
    [TestCase('FD legacy currency', 'True,1')]
    [TestCase('CDS legacy decimal', 'False,2')]
    [TestCase('FD legacy decimal', 'True,2')]
    [TestCase('CDS exact decimal', 'False,3')]
    [TestCase('FD exact decimal', 'True,3')]
    [TestCase('CDS exact currency', 'False,4')]
    [TestCase('FD exact currency', 'True,4')]
    [TestCase('CDS exact integer', 'False,5')]
    [TestCase('FD exact integer', 'True,5')]
    procedure SelectionArithmeticRespectsNumericMode(Memory: Boolean; Kind: Integer);
    [TestCase('CDS', 'False')]
    [TestCase('FDMemTable', 'True')]
    procedure SourceNavigationFailureInvalidatesAndRecovers(Memory: Boolean);
    [Test] procedure ClearCloseAndColumnChangeCannotReturnOldGeneration;
    [Test] procedure ProviderPublicationRebuildsAndRejectsMissingEntries;
    [TestCase('CDS positive', 'False,922337203685477.5807')]
    [TestCase('CDS negative', 'False,-922337203685477.5807')]
    [TestCase('FD positive', 'True,922337203685477.5807')]
    [TestCase('FD negative', 'True,-922337203685477.5807')]
    procedure CurrencyIsUnsupportedAndNativeBcdRecovers(Memory: Boolean; const Value: string);
    [TestCase('CDS custom', 'False,0')]
    [TestCase('FD custom', 'True,0')]
    [TestCase('CDS calculated', 'False,1')]
    [TestCase('FD calculated', 'True,1')]
    [TestCase('CDS internalcalc', 'False,2')]
    [TestCase('FD internalcalc', 'True,2')]
    [TestCase('CDS lookup', 'False,3')]
    [TestCase('FD lookup', 'True,3')]
    procedure UnprovenNumericSourcesAreRejected(Memory: Boolean; Kind: Integer);
    [TestCase('positive tie even', '5,2')]
    [TestCase('positive tie odd', '7,4')]
    [TestCase('negative tie even', '-5,-2')]
    [TestCase('negative tie odd', '-7,-4')]
    procedure DecimalAvgHonorsExplicitScale(const Sum, Expected: string);
  end;

implementation

uses System.Variants, Data.FmtBcd, Datasnap.DBClient, FireDAC.Comp.Client,
  Vcl.Forms, Vcl.DBGrids, Vittix.Tests.TestData, Vittix.DBGrid,
  Vittix.DBGrid.FooterPanel,
  Vittix.DBGrid.Provider,
  Vittix.DBGrid.ColumnInfo, Vittix.DBGrid.Aggregation.Engine,
  Vittix.DBGrid.Exact.Aggregation, Vittix.DBGrid.Filter.Engine;

type
  TVolatileSafetyField = class(TLargeintField)
  public
    Reads: Integer;
    function GetAsLargeInt: LargeInt; override;
  end;

function TVolatileSafetyField.GetAsLargeInt: LargeInt;
begin
  Inc(Reads);
  Result := 9007199254740992 + Int64(Reads);
end;

function NewData(Memory: Boolean; Kind: TFieldType): TDataSet;
var D: TFieldDef;
begin
  if Memory then Result := TFDMemTable.Create(nil)
  else Result := TClientDataSet.Create(nil);
  Result.FieldDefs.Add('ID', ftInteger);
  D := Result.FieldDefs.AddFieldDef;
  D.Name := 'V'; D.DataType := Kind;
  if Kind = ftFMTBcd then begin D.Precision := 24; D.Size := 4; end;
  if Memory then TFDMemTable(Result).CreateDataSet
  else TClientDataSet(Result).CreateDataSet;
end;

procedure TVittixFinancialSafetyTests.SelectionArithmeticRespectsNumericMode(
  Memory: Boolean; Kind: Integer);
var
  Data: TDataSet;
  Def: TFieldDef;
  Grid: TVittixDBGrid;
  Form: TForm;
  Footer: TVittixDBGridFooterPanel;
  Col: TColumn;
  I: Integer;
begin
  if Memory then Data := TFDMemTable.Create(nil)
  else Data := TClientDataSet.Create(nil);
  Form := nil;
  Footer := nil;
  try
    Data.FieldDefs.Add('ID', ftInteger);
    Def := Data.FieldDefs.AddFieldDef; Def.Name := 'V';
    case Kind of
      0, 5: Def.DataType := ftLargeint;
      1, 4: Def.DataType := ftCurrency;
    else
      Def.DataType := ftFMTBcd; Def.Precision := 28; Def.Size := 8;
    end;
    if Memory then TFDMemTable(Data).CreateDataSet
    else TClientDataSet(Data).CreateDataSet;
    for I := 1 to 2 do
    begin
      Data.Append; Data.FieldByName('ID').AsInteger := I;
      case Kind of
        0, 5:
          if I = 1 then Data.FieldByName('V').AsLargeInt := High(Int64)
          else Data.FieldByName('V').AsLargeInt := 1;
        1, 4: Data.FieldByName('V').AsCurrency := 500000000000000;
      else
        Data.FieldByName('V').AsBCD := StrToBcd('1.00000001', TFormatSettings.Invariant);
      end;
      Data.Post;
    end;
    Grid := CreateHeadlessGrid(Data, Form);
    if Kind >= 3 then Grid.Controller.AggregationNumericMode := vanExact;
    Grid.Options := Grid.Options + [dgMultiSelect];
    Data.First; Grid.SelectedRows.CurrentRowSelected := True;
    Data.Next; Grid.SelectedRows.CurrentRowSelected := True;
    Col := Grid.Controller.FindColumnByFieldName('V');
    Footer := TVittixDBGridFooterPanel.Create(nil);
    Footer.Attach(Grid, Grid.Controller.AggregationEngine);
    case Kind of
      0, 1: Assert.WillRaise(procedure begin Footer.GetSelectionAggregateText(Col) end, EIntOverflow);
      2: Assert.WillRaise(procedure begin Footer.GetSelectionAggregateText(Col) end, EInvalidOp);
      3: Assert.AreEqual('Sum: 2.00000002', Footer.GetSelectionAggregateText(Col));
      4: Assert.AreEqual('Sum: Unsupported', Footer.GetSelectionAggregateText(Col));
      5: Assert.AreEqual('Sum: 9223372036854775808', Footer.GetSelectionAggregateText(Col));
    end;
    Assert.IsFalse(Data.ControlsDisabled);
  finally Footer.Free; Form.Free; Data.Free; end;
end;

procedure TVittixFinancialSafetyTests.FailedScanInvalidatesEveryColumn(Memory: Boolean; FailAt: Integer);
var
  Data: TDataSet;
  Cols: TVittixDBGridColumns;
  Engine: TVittixDBGridAggregationEngine;
  SumInfo, MaxInfo: TVittixDBGridColumnInfo;
  Visits: Integer;
  SawValidDuringScan: Boolean;
  R: TVittixExactAggregateResult;
begin
  Data := NewData(Memory, ftLargeint);
  Cols := TVittixDBGridColumns.Create(nil);
  Engine := TVittixDBGridAggregationEngine.Create(Data, Cols);
  try
    Data.AppendRecord([1, Int64(1)]); Data.AppendRecord([2, Int64(2)]);
    Data.AppendRecord([3, Int64(3)]);
    SumInfo := Cols.Add; SumInfo.FieldName := 'V'; SumInfo.AggregationType := vatSum;
    MaxInfo := Cols.Add; MaxInfo.FieldName := 'ID'; MaxInfo.AggregationType := vatMax;
    Engine.NumericMode := vanExact; Engine.Recalculate;
    Assert.AreEqual<Int64>(6, Int64(Engine.GetExactAggregation(SumInfo).Value));
    Visits := 0; SawValidDuringScan := False;
    Engine.OnAcceptRecord := function: Boolean
      begin
        Inc(Visits);
        // Reentrant footer/getter must never see the previous generation.
        R := Engine.GetExactAggregation(SumInfo);
        SawValidDuringScan := SawValidDuringScan or (R.Status = veasValid);
        if Visits = FailAt then raise EInvalidOp.Create('B9-A scan failure');
        Result := True;
      end;
    Data.Locate('ID', 2, []);
    Data.DisableControls;
    try
      Assert.WillRaise(procedure begin Engine.Recalculate; end, EInvalidOp);
      Assert.IsTrue(Data.ControlsDisabled, 'Caller disable depth retained');
    finally Data.EnableControls; end;
    Assert.IsFalse(Data.ControlsDisabled);
    Assert.AreEqual(2, Data.FieldByName('ID').AsInteger, 'Bookmark restored');
    Assert.AreEqual(Ord(veasInvalid), Ord(Engine.GetExactAggregation(SumInfo).Status));
    Assert.IsTrue(VarIsNull(Engine.GetExactAggregation(SumInfo).Value));
    Assert.AreEqual(Ord(veasInvalid), Ord(Engine.GetExactAggregation(MaxInfo).Status));
    Assert.IsFalse(SawValidDuringScan, 'Old generation visible during scan');
    Assert.AreEqual('Invalid value', Engine.GetAggregationDisplayText(SumInfo));
    Engine.OnAcceptRecord := nil;
    Data.Edit; Data.FieldByName('V').AsLargeInt := 20; Data.Post;
    Engine.Recalculate;
    Assert.AreEqual<Int64>(24, Int64(Engine.GetExactAggregation(SumInfo).Value));
    Assert.AreEqual<Int64>(3, Int64(Engine.GetExactAggregation(MaxInfo).Value));
    Assert.AreEqual<Int64>(3, Engine.GetExactAggregation(SumInfo).NonNullCount);
  finally Engine.Free; Cols.Free; Data.Free; end;
end;

procedure TVittixFinancialSafetyTests.FailRestore(Data: TDataSet);
begin
  if FRestoreFailure and Data.Eof then
  begin
    FRestoreFailure := False;
    raise EInvalidOp.Create('B9-A bookmark restoration failure');
  end;
end;

procedure TVittixFinancialSafetyTests.FailNavigation(Data: TDataSet);
begin
  if FNavigationFailure and (Data.FieldByName('ID').AsInteger = 2) then
  begin
    FNavigationFailure := False;
    raise EDatabaseError.Create('B9-A source navigation failure');
  end;
end;

procedure TVittixFinancialSafetyTests.SourceNavigationFailureInvalidatesAndRecovers(Memory: Boolean);
var Data: TDataSet; Cols: TVittixDBGridColumns; Engine: TVittixDBGridAggregationEngine;
    Info: TVittixDBGridColumnInfo;
begin
  Data := NewData(Memory, ftLargeint); Cols := TVittixDBGridColumns.Create(nil);
  Engine := TVittixDBGridAggregationEngine.Create(Data, Cols);
  try
    Data.AppendRecord([1, Int64(1)]); Data.AppendRecord([2, Int64(2)]);
    Data.AppendRecord([3, Int64(3)]);
    Info := Cols.Add; Info.FieldName := 'V'; Info.AggregationType := vatSum;
    Engine.NumericMode := vanExact; Engine.Recalculate;
    Data.BeforeScroll := FailNavigation; FNavigationFailure := True;
    Assert.WillRaise(procedure begin Engine.Recalculate; end, EDatabaseError);
    Assert.AreEqual(Ord(veasInvalid), Ord(Engine.GetExactAggregation(Info).Status));
    Assert.IsTrue(VarIsNull(Engine.GetExactAggregation(Info).Value));
    Assert.IsFalse(Data.ControlsDisabled);
    Data.BeforeScroll := nil; Engine.Recalculate;
    Assert.AreEqual<Int64>(6, Int64(Engine.GetExactAggregation(Info).Value));
  finally Engine.Free; Cols.Free; Data.Free; end;
end;

procedure TVittixFinancialSafetyTests.RestoreFailureBalancesControlsAndInvalidates(Memory, Exact: Boolean);
var Data: TDataSet; Cols: TVittixDBGridColumns; Engine: TVittixDBGridAggregationEngine;
    Info: TVittixDBGridColumnInfo;
begin
  Data := NewData(Memory, ftLargeint); Cols := TVittixDBGridColumns.Create(nil);
  Engine := TVittixDBGridAggregationEngine.Create(Data, Cols);
  try
    Data.AppendRecord([1, Int64(1)]); Data.AppendRecord([2, Int64(2)]);
    Info := Cols.Add; Info.FieldName := 'V'; Info.AggregationType := vatSum;
    if Exact then Engine.NumericMode := vanExact;
    Engine.Recalculate;
    Data.BeforeScroll := FailRestore; FRestoreFailure := True;
    Assert.WillRaise(procedure begin Engine.Recalculate; end, EInvalidOp);
    Assert.IsFalse(Data.ControlsDisabled);
    if Exact then
      Assert.AreEqual(Ord(veasInvalid), Ord(Engine.GetExactAggregation(Info).Status))
    else Assert.IsTrue(VarIsNull(Engine.GetAggregation(Info)));
    Data.BeforeScroll := nil; Engine.Recalculate;
    if Exact then
      Assert.AreEqual<Int64>(3, Int64(Engine.GetExactAggregation(Info).Value))
    else Assert.AreEqual<Int64>(3, Int64(Engine.GetAggregation(Info)));
  finally Engine.Free; Cols.Free; Data.Free; end;
end;

procedure TVittixFinancialSafetyTests.LegacyDecimalRejectsLossAndRecovers(
  Memory: Boolean; Capacity, Operation: Integer);
var
  Data: TDataSet;
  Cols: TVittixDBGridColumns;
  Engine: TVittixDBGridAggregationEngine;
  Info: TVittixDBGridColumnInfo;
  Def: TFieldDef;
begin
  if Memory then Data := TFDMemTable.Create(nil)
  else Data := TClientDataSet.Create(nil);
  Cols := TVittixDBGridColumns.Create(nil);
  Engine := TVittixDBGridAggregationEngine.Create(Data, Cols);
  try
    Def := Data.FieldDefs.AddFieldDef;
    Def.Name := 'V'; Def.DataType := ftFMTBcd; Def.Precision := 28; Def.Size := 8;
    if Memory then TFDMemTable(Data).CreateDataSet
    else TClientDataSet(Data).CreateDataSet;
    Data.Append;
    if Capacity = 0 then
      TFMTBCDField(Data.FieldByName('V')).AsBCD := StrToBcd('1.00000001', TFormatSettings.Invariant)
    else
      TFMTBCDField(Data.FieldByName('V')).AsBCD := StrToBcd('9007199254740993.00000001', TFormatSettings.Invariant);
    Data.Post;
    Info := Cols.Add; Info.FieldName := 'V';
    Info.AggregationType := TVittixAggregationType(Operation);
    if Capacity = 0 then
      Assert.WillRaise(procedure begin Engine.Recalculate end, EInvalidOp)
    else
      Assert.WillRaise(procedure begin Engine.Recalculate end, EIntOverflow);
    Assert.IsTrue(VarIsNull(Engine.GetAggregation(Info)));
    Assert.IsFalse(Data.ControlsDisabled);
    Data.Edit;
    TFMTBCDField(Data.FieldByName('V')).AsBCD := StrToBcd('1.2345', TFormatSettings.Invariant);
    Data.Post;
    Engine.Recalculate;
    Assert.AreEqual(1.2345, Double(Engine.GetAggregation(Info)), 0.000000001);
    Assert.AreEqual(Integer(varCurrency), Integer(VarType(Engine.GetAggregation(Info))));
    Assert.IsFalse(Info.Aggregation.BCDAsFloat);
  finally Engine.Free; Cols.Free; Data.Free; end;
end;

procedure TVittixFinancialSafetyTests.ClearCloseAndColumnChangeCannotReturnOldGeneration;
var Data: TDataSet; Cols: TVittixDBGridColumns; Engine: TVittixDBGridAggregationEngine;
    Info: TVittixDBGridColumnInfo;
begin
  Data := NewData(True, ftLargeint); Cols := TVittixDBGridColumns.Create(nil);
  Engine := TVittixDBGridAggregationEngine.Create(Data, Cols);
  try
    Data.AppendRecord([1, Int64(3)]); Data.AppendRecord([2, Int64(4)]);
    Info := Cols.Add; Info.FieldName := 'V'; Info.AggregationType := vatSum;
    Engine.NumericMode := vanExact; Engine.Recalculate; Engine.Clear;
    Assert.IsTrue(Engine.GetExactAggregation(Info).Status <> veasValid, 'Clear');
    Engine.Recalculate; Info.AggregationType := vatMax;
    Assert.IsTrue(Engine.GetExactAggregation(Info).Status <> veasValid, 'Changed operation');
    Engine.Recalculate;
    Assert.AreEqual<Int64>(4, Int64(Engine.GetExactAggregation(Info).Value));
    Info.FieldName := 'ID';
    Assert.IsTrue(Engine.GetExactAggregation(Info).Status <> veasValid, 'Changed field');
    Engine.Recalculate;
    Assert.AreEqual<Int64>(2, Int64(Engine.GetExactAggregation(Info).Value));
    Data.Close;
    Assert.IsTrue(Engine.GetExactAggregation(Info).Status <> veasValid, 'Closed source');
    Engine.Recalculate;
    Assert.IsTrue(Engine.GetExactAggregation(Info).Status <> veasValid, 'Closed scan');
  finally Engine.Free; Cols.Free; Data.Free; end;
end;

procedure TVittixFinancialSafetyTests.CurrencyIsUnsupportedAndNativeBcdRecovers(Memory: Boolean; const Value: string);
var Data: TDataSet; Cols: TVittixDBGridColumns; Engine: TVittixDBGridAggregationEngine;
    Info: TVittixDBGridColumnInfo; Op: TVittixAggregationType; Stage: Integer;
begin
  // Same independently supplied scaled decimal, two source representations.
  for Stage := 0 to 1 do
  begin
    if Stage = 0 then Data := NewData(Memory, ftCurrency)
    else Data := NewData(Memory, ftFMTBcd);
    Cols := TVittixDBGridColumns.Create(nil);
    Engine := TVittixDBGridAggregationEngine.Create(Data, Cols);
    try
      Data.Append; Data.FieldByName('ID').AsInteger := 1;
      if Stage = 0 then Data.FieldByName('V').AsCurrency := StrToCurr(Value, TFormatSettings.Invariant)
      else Data.FieldByName('V').AsBCD := StrToBcd(Value, TFormatSettings.Invariant);
      Data.Post; Data.AppendRecord([2, Null]);
      Info := Cols.Add; Info.FieldName := 'V'; Engine.NumericMode := vanExact;
      for Op in [vatSum, vatAvg, vatMin, vatMax] do
      begin
        Info.AggregationType := Op; Engine.Recalculate;
        if Stage = 0 then
        begin
          Assert.AreEqual(Ord(veasUnsupported), Ord(Engine.GetExactAggregation(Info).Status));
          Assert.IsTrue(VarIsNull(Engine.GetExactAggregation(Info).Value));
          Assert.AreEqual('Unsupported', Engine.GetAggregationDisplayText(Info));
        end
        else
        begin
          Assert.AreEqual(Ord(veasValid), Ord(Engine.GetExactAggregation(Info).Status));
          Assert.AreEqual(Value, BcdToStr(VarToBcd(Engine.GetExactAggregation(Info).Value), TFormatSettings.Invariant));
        end;
      end;
      Info.AggregationType := vatCount; Engine.Recalculate;
      Assert.AreEqual<Int64>(1, Engine.GetExactAggregation(Info).NonNullCount);
      Assert.AreEqual<Int64>(1, Engine.GetExactAggregation(Info).NullCount);
      Assert.AreEqual<Int64>(1, Int64(Engine.GetExactAggregation(Info).Value));
    finally Engine.Free; Cols.Free; Data.Free; end;
  end;
end;

procedure TVittixFinancialSafetyTests.ProviderPublicationRebuildsAndRejectsMissingEntries;
var Data: TDataSet; Cols: TVittixDBGridColumns; Engine: TVittixDBGridAggregationEngine;
    Info, Other: TVittixDBGridColumnInfo; Results: TArray<TVittixExactAggResult>;
begin
  Data := NewData(True, ftLargeint); Cols := TVittixDBGridColumns.Create(nil);
  Engine := TVittixDBGridAggregationEngine.Create(Data, Cols);
  try
    Data.AppendRecord([1, Int64(2)]); Data.AppendRecord([2, Int64(3)]);
    Info := Cols.Add; Info.FieldName := 'V'; Info.AggregationType := vatSum;
    Other := Cols.Add; Other.FieldName := 'ID'; Other.AggregationType := vatSum;
    Engine.NumericMode := vanExact;
    SetLength(Results, 1); Results[0].FieldName := 'V'; Results[0].AggType := vatSum;
    Results[0].Result.Status := veasValid; Results[0].Result.Kind := veakInt64;
    Results[0].Result.Value := Int64(5); Results[0].Result.NonNullCount := 2;
    // No client scan is needed to construct the publication's current column map.
    Engine.ApplyExactProviderResults(Results);
    Assert.AreEqual(Ord(veasValid), Ord(Engine.GetExactAggregation(Info).Status));
    Assert.AreEqual<Int64>(5, Int64(Engine.GetExactAggregation(Info).Value));
    Assert.AreEqual(Ord(veasUnsupported), Ord(Engine.GetExactAggregation(Other).Status));
    Engine.Recalculate;
    SetLength(Results, 0); Engine.ApplyExactProviderResults(Results);
    Assert.AreEqual(Ord(veasUnsupported), Ord(Engine.GetExactAggregation(Info).Status));
    Assert.AreEqual(Ord(veasUnsupported), Ord(Engine.GetExactAggregation(Other).Status));
    Assert.IsTrue(VarIsNull(Engine.GetExactAggregation(Info).Value));
    Engine.Recalculate;
    Assert.AreEqual<Int64>(5, Int64(Engine.GetExactAggregation(Info).Value));
    Assert.AreEqual<Int64>(3, Int64(Engine.GetExactAggregation(Other).Value));
  finally Engine.Free; Cols.Free; Data.Free; end;
end;

procedure TVittixFinancialSafetyTests.UnprovenNumericSourcesAreRejected(Memory: Boolean; Kind: Integer);
var Data, Lookup: TDataSet; Field: TLargeintField; ID: TIntegerField;
    Cols: TVittixDBGridColumns; Engine: TVittixDBGridAggregationEngine;
    Filter: TVittixDBGridFilterEngine; Info: TVittixDBGridColumnInfo;
begin
  if Memory then Data := TFDMemTable.Create(nil) else Data := TClientDataSet.Create(nil);
  Cols := TVittixDBGridColumns.Create(nil);
  Engine := TVittixDBGridAggregationEngine.Create(Data, Cols);
  Filter := TVittixDBGridFilterEngine.Create(Data, Cols);
  Lookup := NewData(False, ftLargeint);
  try
    Lookup.AppendRecord([1, Int64(1)]);
    ID := TIntegerField.Create(Data); ID.FieldName := 'ID'; ID.DataSet := Data;
    if Kind = 0 then Field := TVolatileSafetyField.Create(Data)
    else Field := TLargeintField.Create(Data);
    Field.FieldName := 'V';
    case Kind of 1: Field.FieldKind := fkCalculated;
      2: Field.FieldKind := fkInternalCalc; 3: Field.FieldKind := fkLookup; end;
    if Kind = 3 then
    begin
      Field.KeyFields := 'ID'; Field.LookupDataSet := Lookup;
      Field.LookupKeyFields := 'ID'; Field.LookupResultField := 'V';
    end;
    Field.DataSet := Data;
    if Memory then TFDMemTable(Data).CreateDataSet else TClientDataSet(Data).CreateDataSet;
    Data.Append; ID.AsInteger := 1;
    if Kind = 0 then Field.AsLargeInt := 1;
    Data.Post;
    Info := Cols.Add; Info.FieldName := 'V'; Info.AggregationType := vatSum;
    Engine.NumericMode := vanExact; Engine.Recalculate;
    Assert.AreEqual(Ord(veasUnsupported), Ord(Engine.GetExactAggregation(Info).Status));
    if Kind = 0 then Assert.AreEqual(0, TVolatileSafetyField(Field).Reads, 'Unproven getter never read');
    Info.HasFilter := True; Info.FilterText := '>0'; Filter.NumericMode := vfnExact;
    Assert.WillRaise(procedure begin Filter.Active := True; end, EVittixExactFilterError);
    Assert.IsFalse(Data.ControlsDisabled);
    // Select a trusted stored source on the same engines and recover.
    Info.FieldName := 'ID'; Filter.ApplyFilter;
    Engine.Recalculate;
    Assert.AreEqual<Int64>(1, Int64(Engine.GetExactAggregation(Info).Value));
  finally Filter.Free; Engine.Free; Cols.Free; Data.Free; Lookup.Free; end;
end;

procedure TVittixFinancialSafetyTests.DecimalAvgHonorsExplicitScale(const Sum, Expected: string);
var Acc: TVittixExactAccumulator; R: TVittixExactAggregateResult;
begin
  Acc.Clear; Acc.AddBcd(StrToBcd(Sum, TFormatSettings.Invariant)); Acc.SetCounts(2, 1);
  R := Acc.Finish(3, 0);
  Assert.AreEqual(Ord(veasValid), Ord(R.Status));
  Assert.AreEqual(Expected, BcdToStr(VarToBcd(R.Value), TFormatSettings.Invariant));
  Assert.AreEqual<Int64>(2, R.NonNullCount); Assert.AreEqual<Int64>(1, R.NullCount);
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixFinancialSafetyTests);
end.
