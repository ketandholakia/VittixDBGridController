unit Vittix.Tests.FilterEngine;

interface

uses
  System.SysUtils,
  System.Variants,
  Datasnap.DBClient,
  Data.DB,
  System.IOUtils,
  Vcl.Forms,
  Vcl.DBGrids,
  DUnitX.TestFramework,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Filter.Popup,
  Vittix.DBGrid.Filter.Engine,
  Vittix.DBGrid.Exact.Aggregation,
  Vittix.DBGrid.Aggregation.Engine;

type
  [TestFixture]
  TVittixFilterEngineTests = class
  private
    FDataSet: TClientDataSet;
    FColumns: TVittixDBGridColumns;
    FEngine: TVittixDBGridFilterEngine;
    FOuterHandlerCalled: Boolean;
    procedure RejectAllButRowFour(DataSet: TDataSet; var Accept: Boolean);
    procedure AcceptLowIds(DataSet: TDataSet; var Accept: Boolean);
    procedure RejectAllFilters(Sender: TObject; const FieldName, FilterText: string;
      var IsValid: Boolean; var ErrorMessage: string);
  public
    [Test]
    procedure ClearFilterPreservesReplacementHandler;
    [Test]
    [TestCase('Date', 'date')]
    [TestCase('Time', 'time')]
    [TestCase('DateTime', 'datetime')]
    [TestCase('Timestamp', 'timestamp')]
    procedure DateFieldsCompareValuesIncludingNulls(const Kind: string);
    [Test]
    procedure InvalidDateFilterFallsBackToDisplayText;
    [Test]
    [TestCase('CommaLocaleDotDecimal', '44;46;>1.5;6', ';')]
    [TestCase('CommaLocaleCommaDecimal', '44;46;>1,5;6', ';')]
    [TestCase('CommaLocaleGrouped', '44;46;>1.000;3', ';')]
    [TestCase('DotLocaleGrouped', '46;44;>1,000;3', ';')]
    [TestCase('DotLocaleIndianGrouping', '46;44;>1,00,000;1', ';')]
    [TestCase('DotLocaleBadGrouping', '46;44;>1,5;0', ';')]
    procedure NumericNeedleHonoursSeparators(DecimalCode, ThousandCode: Integer;
      const Filter: string; Expected: Integer);
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure ColumnFilterIsCaseInsensitive;
    [Test]
    procedure MultipleColumnFiltersCombineWithAnd;
    [Test]
    procedure GlobalSearchMatchesAcrossColumns;
    [Test]
    procedure GlobalSearchSkipsMemoByDefault;
    [Test]
    procedure GlobalSearchIgnoresHiddenColumns;
    [Test]
    procedure ColumnFilterDirectEditRecompiles;
    [Test]
    procedure CompiledColumnPathBenchmark;
    [Test]
    procedure MemoFieldFilterUsesAsString;
    [Test]
    procedure InvalidFilterRaisesAndDoesNotEnableFiltering;
    [Test]
    procedure FilterChainsToExistingHandler;
    [Test]
    procedure ClearResetsState;
    [Test]
    procedure InvalidFilterRollsBackActiveState;
    [Test]
    procedure ClearAllowsFilterToBeReapplied;
    [Test]
    procedure FilterOperatorsSupportEqualsAndComparisonModes;
    [Test]
    procedure FilterOperatorsSupportBetweenRanges;
    [Test]
    procedure FilterOperatorsSupportNotBetweenRanges;
    [Test]
    procedure FilterOperatorsSupportNullChecks;
    [Test]
    procedure FilterOperatorsSupportEmptyChecks;
    [Test]
    procedure NotEqualsOperatorMatchesExactValue;
    [Test]
    procedure DoesNotContainOperatorExcludesSubstring;
    [Test]
    procedure ClearFilterRestoresOriginalFilteredState;
    [Test]
    procedure ClearFilterRestoresOriginalOnFilterRecord;
    [Test]
    procedure FilterPopupRestoresOperatorFromSavedText;
    [Test]
    procedure FilterPopupRestoresBetweenOperatorFromSavedText;
    [Test]
    procedure FilterPopupRestoresNotBetweenOperatorFromSavedText;
    [Test]
    procedure FilterPopupRestoresNullOperatorFromSavedText;
    [Test]
    procedure FilterPopupRestoresEmptyOperatorFromSavedText;
    [Test]
    procedure FilterPopupLoadsPersistedHistory;
    [Test]
    procedure FilterPopupCanClearPersistedHistory;
    [Test]
    procedure FilterPopupEnterCommitsCurrentValue;
    [Test]
    procedure FilterPopupReportsButtonShortcuts;
    [Test]
    procedure FilterPopupClearHistoryResetsCurrentState;
    [Test]
    procedure FilterPopupUsesConfiguredRootPath;
    [Test]
    procedure FilterPopupClearHistoryClearsInMemoryState;
    [Test]
    procedure FilterPopupUsesConfiguredFileName;
    [Test]
    procedure FilterPopupFileNameOverridesRootPath;
    [Test]
    procedure FilterPopupLoadsExplicitFileBeforeRootPath;
    [Test]
    procedure FilterPopupClearHistoryDeletesRootPathFile;
    [Test]
    procedure FilterPopupCanRestrictValuesToDistinctList;
    [Test]
    procedure FilterPopupDistinctScanPreservesCursorAndActiveEdit;
    [Test]
    procedure FilterPopupDistinctValuesIncludeBlankEntry;
    [Test]
    procedure FilterPopupListedValueMatchesFormattedColumn;
    [Test]
    procedure FilterPopupValueListFollowsOperatorParsing;
    [Test]
    procedure FilterPopupBlankDistinctSelectionPersistsCleanToken;
    [Test]
    procedure FilterPopupBlankDistinctSelectionReloadsAsDisplayLabel;
    [Test]
    procedure ExactLargeIntRelationalFilterBeyondDoublePrecision;
    [Test]
    procedure ExactFractionalOperandAgainstIntegerPreservesComparison;
    [Test]
    procedure ExactInvalidOperandRaisesBeforeFiltering;
    [Test]
    procedure LegacyAndExactNumericEqualityRemainCompatible;
    [Test]
    procedure ExactFilterAndAggregationUseSameAcceptedRecords;
  end;

implementation

uses
  System.Diagnostics,
  System.Classes,
  Vcl.StdCtrls,
  Vittix.DBGrid,
  Vittix.Tests.TestData;

// The popup's value box is the only editable combo; the operator box is a list.
function PopupCombo(APopup: TVittixDBGridFilterPopup;
  AStyle: TComboBoxStyle): TComboBox;
var
  I: Integer;
begin
  for I := 0 to APopup.ComponentCount - 1 do
    if (APopup.Components[I] is TComboBox) and
       (TComboBox(APopup.Components[I]).Style = AStyle) then
      Exit(TComboBox(APopup.Components[I]));
  Result := nil;
end;

procedure SelectOperator(APopup: TVittixDBGridFilterPopup; const APrefix: string);
var
  Combo: TComboBox;
begin
  Combo := PopupCombo(APopup, csDropDownList);
  Combo.ItemIndex := VittixFilterOperatorIndexByPrefix(APrefix);
  // Setting ItemIndex in code does not raise OnChange.
  if Assigned(Combo.OnChange) then
    Combo.OnChange(Combo);
end;

procedure TVittixFilterEngineTests.ClearFilterPreservesReplacementHandler;
var
  Expected, Actual: TFilterRecordEvent;
begin
  FEngine.Active := True;
  FDataSet.OnFilterRecord := AcceptLowIds;
  Expected := AcceptLowIds;
  FEngine.ClearFilter;
  Actual := FDataSet.OnFilterRecord;
  Assert.IsTrue((TMethod(Expected).Code = TMethod(Actual).Code) and
    (TMethod(Expected).Data = TMethod(Actual).Data));
end;

procedure TVittixFilterEngineTests.DateFieldsCompareValuesIncludingNulls(const Kind: string);
const
  Prefixes: array[0..8] of string = ('=', '<>', '<', '>', '<=', '>=', '..', '!..', 'null');
  Counts: array[0..8] of Integer = (1, 2, 1, 1, 2, 2, 2, 1, 1);
var
  DataSet: TClientDataSet;
  Columns: TVittixDBGridColumns;
  Engine: TVittixDBGridFilterEngine;
  FieldType: TFieldType;
  Dates: array[0..2] of TDateTime;
  SavedSettings: TFormatSettings;
  Needle, UpperBound, Text: string;
  I: Integer;
begin
  SavedSettings := FormatSettings;
  DataSet := TClientDataSet.Create(nil);
  Columns := nil;
  Engine := nil;
  try
    FormatSettings.ShortDateFormat := 'dd/MM/yyyy';
    FormatSettings.DateSeparator := '/';
    FormatSettings.LongTimeFormat := 'hh:nn:ss';
    FormatSettings.TimeSeparator := ':';
    FieldType := ftDateTime;
    if Kind = 'date' then FieldType := ftDate;
    if Kind = 'time' then FieldType := ftTime;
    if Kind = 'timestamp' then FieldType := ftTimeStamp;
    Dates[0] := EncodeDate(2025, 12, 25);
    Dates[1] := EncodeDate(2026, 1, 10);
    Dates[2] := EncodeDate(2026, 2, 15);
    if FieldType = ftTime then
    begin
      Dates[0] := EncodeTime(8, 0, 0, 0);
      Dates[1] := EncodeTime(12, 0, 0, 0);
      Dates[2] := EncodeTime(18, 0, 0, 0);
      Needle := TimeToStr(Dates[1], FormatSettings);
      UpperBound := TimeToStr(Dates[2], FormatSettings);
    end
    else
    begin
      Needle := DateToStr(Dates[1], FormatSettings);
      UpperBound := DateToStr(Dates[2], FormatSettings);
    end;
    DataSet.FieldDefs.Add('When', FieldType);
    DataSet.CreateDataSet;
    for I := 0 to 2 do
    begin
      DataSet.Append;
      DataSet.Fields[0].AsDateTime := Dates[I];
      DataSet.Post;
    end;
    DataSet.Append;
    DataSet.Post;
    if DataSet.Fields[0] is TDateTimeField then
      TDateTimeField(DataSet.Fields[0]).DisplayFormat := 'yyyy';
    Columns := CreateMatchingColumns(DataSet);
    Engine := TVittixDBGridFilterEngine.Create(DataSet, Columns);
    for I := 0 to High(Prefixes) do
    begin
      Engine.Clear;
      Text := Prefixes[I] + Needle;
      if I in [6, 7] then Text := Text + '|' + UpperBound;
      if I = 8 then Text := 'null';
      Columns[0].FilterText := Text;
      Columns[0].HasFilter := True;
      Engine.Active := True;
      Assert.AreEqual(Counts[I], CountVisibleRecords(DataSet), Kind + ': ' + Text);
    end;
  finally
    Engine.Free;
    Columns.Free;
    DataSet.Free;
    FormatSettings := SavedSettings;
  end;
end;

procedure TVittixFilterEngineTests.InvalidDateFilterFallsBackToDisplayText;
begin
  TDateTimeField(FDataSet.FieldByName('Created')).DisplayFormat := '"unparseable"';
  FColumns.FindByFieldName('Created').HasFilter := True;
  FColumns.FindByFieldName('Created').FilterText := '=unparseable';
  FEngine.Active := True;
  Assert.AreEqual(5, CountVisibleRecords(FDataSet));
end;

procedure TVittixFilterEngineTests.Setup;
begin
  FDataSet := CreateSampleDataSet;
  FColumns := CreateMatchingColumns(FDataSet);
  FEngine := TVittixDBGridFilterEngine.Create(FDataSet, FColumns);
end;

procedure TVittixFilterEngineTests.TearDown;
begin
  FEngine.Free;
  FColumns.Free;
  FDataSet.Free;
end;

procedure TVittixFilterEngineTests.RejectAllButRowFour(DataSet: TDataSet;
  var Accept: Boolean);
begin
  FOuterHandlerCalled := True;
  Accept := Accept and (DataSet.FieldByName('ID').AsInteger = 4);
end;

procedure TVittixFilterEngineTests.RejectAllFilters(Sender: TObject;
  const FieldName, FilterText: string; var IsValid: Boolean;
  var ErrorMessage: string);
begin
  IsValid := False;
  ErrorMessage := 'blocked in test';
end;

procedure TVittixFilterEngineTests.NumericNeedleHonoursSeparators(
  DecimalCode, ThousandCode: Integer; const Filter: string; Expected: Integer);
var
  Saved: TFormatSettings;
  DataSet: TClientDataSet;
  Columns: TVittixDBGridColumns;
  Engine: TVittixDBGridFilterEngine;
  Value: Double;
begin
  Saved := FormatSettings;
  DataSet := TClientDataSet.Create(nil);
  try
    FormatSettings.DecimalSeparator := Char(DecimalCode);
    FormatSettings.ThousandSeparator := Char(ThousandCode);
    DataSet.FieldDefs.Add('Price', ftFloat);
    DataSet.CreateDataSet;
    for Value in [1.0, 2.0, 10.0, 20.0, 1234.0, 1500.0, 200000.0] do
      DataSet.AppendRecord([Value]);
    Columns := CreateMatchingColumns(DataSet);
    try
      Engine := TVittixDBGridFilterEngine.Create(DataSet, Columns);
      try
        Columns.FindByFieldName('Price').FilterText := Filter;
        Columns.FindByFieldName('Price').HasFilter := True;
        Engine.Active := True;
        Assert.AreEqual(Expected, CountVisibleRecords(DataSet));
      finally
        Engine.Free;
      end;
    finally
      Columns.Free;
    end;
  finally
    DataSet.Free;
    FormatSettings := Saved;
  end;
end;

procedure TVittixFilterEngineTests.ColumnFilterIsCaseInsensitive;
var
  VisibleIds: string;
begin
  FColumns.FindByFieldName('Name').FilterText := 'ALPHA';
  FColumns.FindByFieldName('Name').HasFilter := True;
  FEngine.Active := True;

  Assert.AreEqual(2, CountVisibleRecords(FDataSet));
  VisibleIds := '';
  FDataSet.First;
  while not FDataSet.Eof do
  begin
    VisibleIds := VisibleIds + IntToStr(FDataSet.FieldByName('ID').AsInteger) + ';';
    FDataSet.Next;
  end;
  Assert.IsTrue((VisibleIds = '1;4;') or (VisibleIds = '4;1;'));
end;

procedure TVittixFilterEngineTests.MultipleColumnFiltersCombineWithAnd;
begin
  FColumns.FindByFieldName('Name').FilterText := 'ALPHA';
  FColumns.FindByFieldName('Name').HasFilter := True;
  FColumns.FindByFieldName('Notes').FilterText := 'dup';
  FColumns.FindByFieldName('Notes').HasFilter := True;
  FEngine.Active := True;

  Assert.AreEqual(1, CountVisibleRecords(FDataSet));
  Assert.AreEqual(4, FDataSet.FieldByName('ID').AsInteger);
end;

procedure TVittixFilterEngineTests.GlobalSearchMatchesAcrossColumns;
begin
  // The match lives in the Notes memo column; global search now skips memo
  // fields by default, so opt in explicitly for this cross-column check.
  FEngine.GlobalSearchIncludeMemo := True;
  FEngine.GlobalSearchText := 'GAMMA NOTES';
  FEngine.Active := True;

  Assert.AreEqual(1, CountVisibleRecords(FDataSet));
  Assert.AreEqual(3, FDataSet.FieldByName('ID').AsInteger);
end;

procedure TVittixFilterEngineTests.GlobalSearchSkipsMemoByDefault;
begin
  // 'gamma notes' exists only in the Notes memo column.
  FEngine.GlobalSearchText := 'GAMMA NOTES';
  FEngine.Active := True;
  Assert.AreEqual(0, CountVisibleRecords(FDataSet),
    'memo/blob columns are skipped by default');

  FEngine.Active := False;
  FEngine.GlobalSearchIncludeMemo := True;
  FEngine.Active := True;
  Assert.AreEqual(1, CountVisibleRecords(FDataSet),
    'opting in restores memo matching');
  Assert.AreEqual(3, FDataSet.FieldByName('ID').AsInteger);
end;

procedure TVittixFilterEngineTests.GlobalSearchIgnoresHiddenColumns;
begin
  // 'Gamma' lives in the Name column; hiding that column must hide the match.
  FEngine.IsFieldVisible :=
    function(AFieldName: string): Boolean
    begin
      Result := not SameText(AFieldName, 'Name');
    end;
  FEngine.GlobalSearchText := 'GAMMA';
  FEngine.Active := True;
  Assert.AreEqual(0, CountVisibleRecords(FDataSet),
    'a hidden column is not searched');

  FEngine.Active := False;
  FEngine.IsFieldVisible := nil;
  FEngine.Active := True;
  Assert.AreEqual(1, CountVisibleRecords(FDataSet),
    'the same search matches once the column is visible');
  Assert.AreEqual(3, FDataSet.FieldByName('ID').AsInteger);
end;

procedure TVittixFilterEngineTests.ColumnFilterDirectEditRecompiles;
var
  Info: TVittixDBGridColumnInfo;
begin
  Info := FColumns.FindByFieldName('Name');
  Info.FilterText := 'ALPHA';
  Info.HasFilter := True;
  FEngine.Active := True;

  // Keep the engine (and its hook) active but switch the dataset view off so
  // every record is navigable; AcceptCurrentRecord then exercises the
  // compiled matcher directly.
  FDataSet.Filtered := False;

  FDataSet.Locate('ID', 1, []); // Alpha
  Assert.IsTrue(FEngine.AcceptCurrentRecord);
  FDataSet.Locate('ID', 2, []); // beta
  Assert.IsFalse(FEngine.AcceptCurrentRecord);

  // Direct edit while the filter is active: the snapshot detects the changed
  // text and recompiles without an explicit ApplyFilter.
  Info.FilterText := 'BETA';
  FDataSet.Locate('ID', 1, []); // Alpha
  Assert.IsFalse(FEngine.AcceptCurrentRecord,
    'the edited condition replaced the old text');
  FDataSet.Locate('ID', 2, []); // beta
  Assert.IsTrue(FEngine.AcceptCurrentRecord);
end;

procedure TVittixFilterEngineTests.CompiledColumnPathBenchmark;
const
  RowCount = 100000;
var
  DataSet: TClientDataSet;
  Cols: TVittixDBGridColumns;
  Engine: TVittixDBGridFilterEngine;
  Info: TVittixDBGridColumnInfo;
  I, OperatorIndex: Integer;
  Watch: TStopwatch;
  NewMs, NaiveMs: Int64;
  Needle, Hay: string;
begin
  DataSet := TClientDataSet.Create(nil);
  Cols := nil;
  Engine := nil;
  try
    DataSet.FieldDefs.Add('ID', ftInteger);
    DataSet.FieldDefs.Add('Name', ftString, 50);
    DataSet.CreateDataSet;
    DataSet.DisableControls;
    try
      for I := 1 to RowCount do
        DataSet.AppendRecord([I, 'Row ' + IntToStr(I)]);
    finally
      DataSet.EnableControls;
    end;

    Cols := CreateMatchingColumns(DataSet);
    Engine := TVittixDBGridFilterEngine.Create(DataSet, Cols);
    Info := Cols.FindByFieldName('Name');
    Info.FilterText := 'Row 9999';
    Info.HasFilter := True;
    Engine.Active := True;
    // Navigate every record and ask the engine to decide it, so the compiled
    // matcher actually runs per row (a Filtered view would skip re-evaluation
    // after the initial pass).
    DataSet.Filtered := False;

    // Warm-up pass, then measure one full traversal.
    DataSet.First;
    while not DataSet.Eof do
    begin
      Engine.AcceptCurrentRecord;
      DataSet.Next;
    end;
    Watch := TStopwatch.StartNew;
    DataSet.First;
    while not DataSet.Eof do
    begin
      Engine.AcceptCurrentRecord;
      DataSet.Next;
    end;
    NewMs := Watch.ElapsedMilliseconds;
    Engine.Active := False;

    // Naive baseline approximating the old per-row path: parse the operator
    // and fold the needle for every record.
    Watch := TStopwatch.StartNew;
    DataSet.First;
    while not DataSet.Eof do
    begin
      Hay := UpperCase(DataSet.FieldByName('Name').DisplayText);
      VittixFilterTryParseOperatorText('Row 9999', OperatorIndex, Needle);
      if Pos(UpperCase(Needle), Hay) = 0 then
        ;
      DataSet.Next;
    end;
    NaiveMs := Watch.ElapsedMilliseconds;

    Writeln(Format('100k compiled column filter: %d ms (naive per-row parse: %d ms)',
      [NewMs, NaiveMs]));
    Assert.IsTrue(NewMs <= NaiveMs * 2 + 250,
      Format('compiled path (%d ms) must not exceed the per-row baseline (%d ms)',
        [NewMs, NaiveMs]));
    Assert.IsTrue(NewMs < 20000, Format('scan took %d ms', [NewMs]));
  finally
    Engine.Free;
    Cols.Free;
    DataSet.Free;
  end;
end;

procedure TVittixFilterEngineTests.MemoFieldFilterUsesAsString;
begin
  FColumns.FindByFieldName('Notes').FilterText := 'અમદાવાદ';
  FColumns.FindByFieldName('Notes').HasFilter := True;
  FEngine.Active := True;

  FDataSet.Locate('ID', 5, []);
  Assert.IsTrue(FEngine.AcceptCurrentRecord);
end;

procedure TVittixFilterEngineTests.InvalidFilterRaisesAndDoesNotEnableFiltering;
begin
  FColumns.FindByFieldName('Name').FilterText := 'bad';
  FColumns.FindByFieldName('Name').HasFilter := True;
  FEngine.OnValidateFilter := RejectAllFilters;

  Assert.WillRaise(
    procedure
    begin
      FEngine.Active := True;
    end,
    Exception
  );

  Assert.IsFalse(FDataSet.Filtered);
end;

procedure TVittixFilterEngineTests.FilterChainsToExistingHandler;
begin
  FDataSet.OnFilterRecord := RejectAllButRowFour;
  FColumns.FindByFieldName('Name').FilterText := 'Alpha';
  FColumns.FindByFieldName('Name').HasFilter := True;
  FEngine.Active := True;

  Assert.IsTrue(FOuterHandlerCalled);
  Assert.AreEqual(1, CountVisibleRecords(FDataSet));
  Assert.AreEqual(4, FDataSet.FieldByName('ID').AsInteger);
end;

procedure TVittixFilterEngineTests.ClearResetsState;
begin
  FColumns.FindByFieldName('Name').FilterText := 'Alpha';
  FColumns.FindByFieldName('Name').HasFilter := True;
  FEngine.GlobalSearchText := 'gamma';
  FEngine.Active := True;

  FEngine.Clear;

  Assert.IsFalse(FEngine.Active);
  Assert.AreEqual('', FEngine.GlobalSearchText);
  Assert.AreEqual('', FColumns.FindByFieldName('Name').FilterText);
  Assert.IsFalse(FColumns.FindByFieldName('Name').HasFilter);
end;

procedure TVittixFilterEngineTests.InvalidFilterRollsBackActiveState;
begin
  FColumns.FindByFieldName('Name').FilterText := 'bad';
  FColumns.FindByFieldName('Name').HasFilter := True;
  FEngine.OnValidateFilter := RejectAllFilters;

  Assert.WillRaise(
    procedure
    begin
      FEngine.Active := True;
    end,
    Exception
  );

  Assert.IsFalse(FEngine.Active);
  Assert.IsFalse(FDataSet.Filtered);
end;

procedure TVittixFilterEngineTests.ClearAllowsFilterToBeReapplied;
begin
  FColumns.FindByFieldName('Name').FilterText := 'Alpha';
  FColumns.FindByFieldName('Name').HasFilter := True;
  FEngine.Active := True;
  Assert.AreEqual(2, CountVisibleRecords(FDataSet));

  FEngine.Clear;
  Assert.IsFalse(FEngine.Active);
  Assert.IsFalse(FDataSet.Filtered);

  FColumns.FindByFieldName('Name').FilterText := 'beta';
  FColumns.FindByFieldName('Name').HasFilter := True;
  FEngine.Active := True;

  Assert.IsTrue(FEngine.Active);
  Assert.AreEqual(1, CountVisibleRecords(FDataSet));
  Assert.AreEqual(2, FDataSet.FieldByName('ID').AsInteger);
end;

procedure TVittixFilterEngineTests.FilterOperatorsSupportEqualsAndComparisonModes;
begin
  FColumns.FindByFieldName('Name').FilterText := '=Beta';
  FColumns.FindByFieldName('Name').HasFilter := True;
  FEngine.Active := True;
  Assert.AreEqual(1, CountVisibleRecords(FDataSet));
  Assert.AreEqual(2, FDataSet.FieldByName('ID').AsInteger);

  FEngine.Clear;
  FColumns.FindByFieldName('Name').FilterText := '!Alpha';
  FColumns.FindByFieldName('Name').HasFilter := True;
  FEngine.Active := True;
  // Does-not-contain: beta, Gamma, Delta remain visible
  Assert.AreEqual(3, CountVisibleRecords(FDataSet));

  FEngine.Clear;
  FColumns.FindByFieldName('Amount').FilterText := '>250';
  FColumns.FindByFieldName('Amount').HasFilter := True;
  FEngine.Active := True;
  // Amount values: 100.50, 200.00, NULL, 50.25, 400.00 — only 400 is > 250
  Assert.AreEqual(1, CountVisibleRecords(FDataSet));
  Assert.IsTrue(FDataSet.Locate('ID', 5, []));
end;

procedure TVittixFilterEngineTests.FilterOperatorsSupportBetweenRanges;
begin
  FColumns.FindByFieldName('Amount').FilterText := '..150|300';
  FColumns.FindByFieldName('Amount').HasFilter := True;
  FEngine.Active := True;

  // Only 200.00 lies between 150 and 300; the value-based comparison must
  // see through the currency display text.
  Assert.AreEqual(1, CountVisibleRecords(FDataSet));
  Assert.IsTrue(FDataSet.Locate('ID', 2, []));
end;

procedure TVittixFilterEngineTests.FilterOperatorsSupportNotBetweenRanges;
begin
  FColumns.FindByFieldName('Amount').FilterText := '!..150|300';
  FColumns.FindByFieldName('Amount').HasFilter := True;
  FEngine.Active := True;

  // 100.50, 50.25 and 400.00 are outside; the NULL amount is excluded
  // (SQL semantics: NULL not between yields NULL).
  Assert.AreEqual(3, CountVisibleRecords(FDataSet));
  FDataSet.First;
  Assert.AreEqual(1, FDataSet.FieldByName('ID').AsInteger);
end;

procedure TVittixFilterEngineTests.FilterOperatorsSupportNullChecks;
begin
  // Amount is NULL on record 3
  FColumns.FindByFieldName('Amount').FilterText := 'null';
  FColumns.FindByFieldName('Amount').HasFilter := True;
  FEngine.Active := True;
  Assert.AreEqual(1, CountVisibleRecords(FDataSet));
  FDataSet.First;
  Assert.IsTrue(FDataSet.FieldByName('Amount').IsNull);

  FEngine.Clear;
  FColumns.FindByFieldName('Amount').FilterText := '!null';
  FColumns.FindByFieldName('Amount').HasFilter := True;
  FEngine.Active := True;
  Assert.AreEqual(4, CountVisibleRecords(FDataSet));
end;

procedure TVittixFilterEngineTests.FilterOperatorsSupportEmptyChecks;
var
  LocalSet: TClientDataSet;
  LocalColumns: TVittixDBGridColumns;
  LocalEngine: TVittixDBGridFilterEngine;
begin
  // NULL and empty are distinct: build a dataset that actually contains both.
  LocalSet := TClientDataSet.Create(nil);
  try
    LocalSet.FieldDefs.Add('Name', ftString, 50);
    LocalSet.CreateDataSet;
    LocalSet.Open;
    LocalSet.AppendRecord(['Alpha']);
    LocalSet.AppendRecord(['']);      // empty string, not null
    LocalSet.AppendRecord([Null]);    // real null

    LocalColumns := CreateMatchingColumns(LocalSet);
    try
      LocalEngine := TVittixDBGridFilterEngine.Create(LocalSet, LocalColumns);
      try
        LocalColumns.FindByFieldName('Name').FilterText := 'empty';
        LocalColumns.FindByFieldName('Name').HasFilter := True;
        LocalEngine.Active := True;
        // Only the empty-string record; NULL must not count as empty
        Assert.AreEqual(1, CountVisibleRecords(LocalSet));
        LocalSet.First;
        Assert.IsFalse(LocalSet.FieldByName('Name').IsNull);
        Assert.AreEqual('', LocalSet.FieldByName('Name').AsString);

        LocalEngine.Clear;
        LocalColumns.FindByFieldName('Name').FilterText := '!empty';
        LocalColumns.FindByFieldName('Name').HasFilter := True;
        LocalEngine.Active := True;
        // Alpha and the NULL record are not empty
        Assert.AreEqual(2, CountVisibleRecords(LocalSet));
      finally
        LocalEngine.Free;
      end;
    finally
      LocalColumns.Free;
    end;
  finally
    LocalSet.Free;
  end;
end;

procedure TVittixFilterEngineTests.AcceptLowIds(DataSet: TDataSet;
  var Accept: Boolean);
begin
  Accept := DataSet.FieldByName('ID').AsInteger <= 2;
end;

procedure TVittixFilterEngineTests.ClearFilterRestoresOriginalOnFilterRecord;
var
  Info: TVittixDBGridColumnInfo;
  SavedHandler: TFilterRecordEvent;
begin
  // The application filters on its own before the engine hooks in
  SavedHandler := AcceptLowIds;
  FDataSet.OnFilterRecord := SavedHandler;
  FDataSet.Filtered := True;
  Assert.AreEqual(2, CountVisibleRecords(FDataSet), 'app filter active');

  Info := FColumns.FindByFieldName('Name');
  Assert.IsNotNull(Info);
  Info.FilterText := 'Alpha';
  Info.HasFilter := True;
  FEngine.Active := True;
  // Engine chain: Alpha rows are ID 1 and 4; the app handler drops ID 4
  Assert.AreEqual(1, CountVisibleRecords(FDataSet), 'engine chains the app filter');

  FEngine.Active := False;

  // Handler reference and Filtered=True must both be restored
  Assert.IsTrue(
    (TMethod(FDataSet.OnFilterRecord).Code = TMethod(SavedHandler).Code) and
    (TMethod(FDataSet.OnFilterRecord).Data = TMethod(SavedHandler).Data),
    'original OnFilterRecord restored');
  Assert.IsTrue(FDataSet.Filtered, 'original Filtered=True restored');
  Assert.AreEqual(2, CountVisibleRecords(FDataSet), 'app filter still applies');
end;

procedure TVittixFilterEngineTests.NotEqualsOperatorMatchesExactValue;
var
  Info: TVittixDBGridColumnInfo;
begin
  // A row whose value merely CONTAINS the needle must survive <>: the
  // operator used to behave as does-not-contain and wrongly exclude it.
  FDataSet.First;
  FDataSet.Edit;
  FDataSet.FieldByName('Name').AsString := 'AlphaX';
  FDataSet.Post;

  Info := FColumns.FindByFieldName('Name');
  Assert.IsNotNull(Info);
  Info.FilterText := '<>Alpha';
  Info.HasFilter := True;
  FEngine.Active := True;

  // Row 1 was edited to AlphaX: only the exact 'Alpha' (ID 4) drops out,
  // AlphaX survives. The old does-not-contain behaviour excluded it too.
  Assert.AreEqual(4, CountVisibleRecords(FDataSet),
    '<> keeps rows that contain but do not equal the needle');

  // Exact inequality still excludes the equal value
  Info.FilterText := '<>beta';
  FEngine.ApplyFilter;
  Assert.AreEqual(4, CountVisibleRecords(FDataSet),
    '<> excludes exactly the equal value');
end;

procedure TVittixFilterEngineTests.DoesNotContainOperatorExcludesSubstring;
var
  Info: TVittixDBGridColumnInfo;
begin
  FDataSet.First;
  FDataSet.Edit;
  FDataSet.FieldByName('Name').AsString := 'AlphaX';
  FDataSet.Post;

  Info := FColumns.FindByFieldName('Name');
  Assert.IsNotNull(Info);
  Info.FilterText := '!Alpha';
  Info.HasFilter := True;
  FEngine.Active := True;

  // '!' keeps its historic substring exclusion: AlphaX and Alpha both drop
  Assert.AreEqual(3, CountVisibleRecords(FDataSet),
    '! excludes every value containing the needle');
end;

procedure TVittixFilterEngineTests.ClearFilterRestoresOriginalFilteredState;
var
  Info: TVittixDBGridColumnInfo;
begin
  // The application was already filtering before the engine installed its
  // hook; clearing the engine's filter must not switch that off.
  FDataSet.Filtered := True;

  Info := FColumns.FindByFieldName('Name');
  Assert.IsNotNull(Info);
  Info.FilterText := 'Alpha';
  Info.HasFilter := True;
  FEngine.Active := True;
  Assert.IsTrue(FDataSet.Filtered);
  Assert.AreEqual(2, CountVisibleRecords(FDataSet));

  FEngine.Active := False;

  Assert.IsTrue(FDataSet.Filtered,
    'original Filtered=True must survive engine teardown');
end;

procedure TVittixFilterEngineTests.FilterPopupRestoresOperatorFromSavedText;
var
  OwnerForm: TForm;
  Info: TVittixDBGridColumnInfo;
  Popup: TVittixDBGridFilterPopup;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Info := FColumns.FindByFieldName('Amount');
    Info.FilterText := '>=250';
    Info.HasFilter := True;
    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Assert.AreEqual(7, Popup.OperatorIndex);
      Assert.AreEqual('250', Popup.FilterText);
    finally
      Popup.Free;
    end;
  finally
    OwnerForm.Free;
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupRestoresBetweenOperatorFromSavedText;
var
  OwnerForm: TForm;
  Info: TVittixDBGridColumnInfo;
  Popup: TVittixDBGridFilterPopup;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Info := FColumns.FindByFieldName('Amount');
    Info.FilterText := '..150|300';
    Info.HasFilter := True;
    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Assert.AreEqual(10, Popup.OperatorIndex);
      Assert.AreEqual('150|300', Popup.FilterText);
    finally
      Popup.Free;
    end;
  finally
    OwnerForm.Free;
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupRestoresNotBetweenOperatorFromSavedText;
var
  OwnerForm: TForm;
  Info: TVittixDBGridColumnInfo;
  Popup: TVittixDBGridFilterPopup;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Info := FColumns.FindByFieldName('Amount');
    Info.FilterText := '!..150|300';
    Info.HasFilter := True;
    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Assert.AreEqual(11, Popup.OperatorIndex);
      Assert.AreEqual('150|300', Popup.FilterText);
    finally
      Popup.Free;
    end;
  finally
    OwnerForm.Free;
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupRestoresNullOperatorFromSavedText;
var
  OwnerForm: TForm;
  Info: TVittixDBGridColumnInfo;
  Popup: TVittixDBGridFilterPopup;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Info := FColumns.FindByFieldName('Name');
    Info.FilterText := 'null';
    Info.HasFilter := True;
    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Assert.AreEqual(12, Popup.OperatorIndex);
      Assert.AreEqual('', Popup.FilterText);
    finally
      Popup.Free;
    end;
  finally
    OwnerForm.Free;
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupRestoresEmptyOperatorFromSavedText;
var
  OwnerForm: TForm;
  Info: TVittixDBGridColumnInfo;
  Popup: TVittixDBGridFilterPopup;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Info := FColumns.FindByFieldName('Name');
    Info.FilterText := 'empty';
    Info.HasFilter := True;
    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Assert.AreEqual(14, Popup.OperatorIndex);
      // "empty" filters reload as the distinct-list display label
      Assert.AreEqual('(Blank)', Popup.FilterText);
    finally
      Popup.Free;
    end;
  finally
    OwnerForm.Free;
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupLoadsPersistedHistory;
var
  OwnerForm: TForm;
  Info: TVittixDBGridColumnInfo;
  Popup: TVittixDBGridFilterPopup;
  TempFile: string;
begin
  TempFile := TPath.Combine(TPath.GetTempPath, 'VittixDBGridFilterHistory.test.ini');
  OwnerForm := TForm.CreateNew(nil);
  try
    Info := FColumns.FindByFieldName('Name');
    TVittixDBGridFilterPopup.HistoryFileName := TempFile;

    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Popup.PersistHistory;
    finally
      Popup.Free;
    end;

    Info.FilterText := '!Alpha';
    Info.HasFilter := True;
    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Popup.PersistHistory;
    finally
      Popup.Free;
    end;

    Info.FilterText := '';
    Info.HasFilter := False;
    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      // Persisted history restores the last used operator AND value text
      // (operator prefix split out, not shown raw)
      Assert.AreEqual(4, Popup.OperatorIndex);
      Assert.AreEqual('Alpha', Popup.FilterText);
      Popup.PersistHistory;
    finally
      Popup.Free;
    end;

    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Assert.AreEqual(4, Popup.OperatorIndex);
      Assert.AreEqual('Alpha', Popup.FilterText);
      Popup.PersistHistory;
    finally
      Popup.Free;
    end;
  finally
    TVittixDBGridFilterPopup.HistoryFileName := '';
    OwnerForm.Free;
    if FileExists(TempFile) then
      DeleteFile(TempFile);
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupCanClearPersistedHistory;
var
  OwnerForm: TForm;
  Info: TVittixDBGridColumnInfo;
  Popup: TVittixDBGridFilterPopup;
  TempFile: string;
begin
  TempFile := TPath.Combine(TPath.GetTempPath, 'VittixDBGridFilterHistory.clear.ini');
  TVittixDBGridFilterPopup.HistoryFileName := TempFile;
  OwnerForm := TForm.CreateNew(nil);
  try
    Info := FColumns.FindByFieldName('Name');
    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Popup.PersistHistory;
      Assert.IsTrue(FileExists(TempFile));
      Popup.ClearHistory;
      Assert.IsFalse(FileExists(TempFile));
    finally
      Popup.Free;
    end;
  finally
    TVittixDBGridFilterPopup.HistoryFileName := '';
    OwnerForm.Free;
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupEnterCommitsCurrentValue;
var
  OwnerForm: TForm;
  Info: TVittixDBGridColumnInfo;
  Popup: TVittixDBGridFilterPopup;
  TempFile: string;
begin
  TempFile := TPath.Combine(TPath.GetTempPath, 'VittixDBGridFilter.enter.test.ini');
  OwnerForm := TForm.CreateNew(nil);
  try
    Info := FColumns.FindByFieldName('Name');
    Info.FilterText := '';
    Info.HasFilter := False;
    // Isolated history file: the commit must not inherit an operator from
    // any earlier test's persisted state.
    TVittixDBGridFilterPopup.HistoryFileName := TempFile;
    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Popup.FilterText := 'Alpha';
      Popup.CommitCurrentValue;
      Assert.AreEqual('Alpha', Info.FilterText);
      Assert.IsTrue(Info.HasFilter);
    finally
      Popup.Free;
    end;
  finally
    TVittixDBGridFilterPopup.HistoryFileName := '';
    OwnerForm.Free;
    if FileExists(TempFile) then
      DeleteFile(TempFile);
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupReportsButtonShortcuts;
var
  OwnerForm: TForm;
  Info: TVittixDBGridColumnInfo;
  Popup: TVittixDBGridFilterPopup;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Info := FColumns.FindByFieldName('Name');
    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Assert.AreEqual('Clear Filter=none;Clear History=Ctrl+Shift+H', Popup.GetButtonShortcutSummaryText);
      Popup.ExecuteClearHistoryShortcut;
    finally
      Popup.Free;
    end;
  finally
    OwnerForm.Free;
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupClearHistoryResetsCurrentState;
var
  OwnerForm: TForm;
  Info: TVittixDBGridColumnInfo;
  Popup: TVittixDBGridFilterPopup;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Info := FColumns.FindByFieldName('Name');
    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Popup.FilterText := 'Alpha';
      Popup.ClearHistory;
      Assert.AreEqual('', Popup.FilterText);
      Assert.AreEqual(0, Popup.OperatorIndex);
    finally
      Popup.Free;
    end;
  finally
    OwnerForm.Free;
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupUsesConfiguredRootPath;
var
  OwnerForm: TForm;
  Info: TVittixDBGridColumnInfo;
  Popup: TVittixDBGridFilterPopup;
  RootPath: string;
  PersistedFile: string;
begin
  RootPath := TPath.Combine(TPath.GetTempPath, 'VittixDBGridFilterRoot.test');
  PersistedFile := TPath.Combine(RootPath, 'filter.ini');
  ForceDirectories(RootPath);
  OwnerForm := TForm.CreateNew(nil);
  try
    Info := FColumns.FindByFieldName('Name');
    TVittixDBGridFilterPopup.RootPath := RootPath;
    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Popup.PersistHistory;
      Assert.IsTrue(FileExists(PersistedFile));
    finally
      Popup.Free;
    end;
  finally
    TVittixDBGridFilterPopup.RootPath := '';
    OwnerForm.Free;
    if FileExists(PersistedFile) then
      DeleteFile(PersistedFile);
    if TDirectory.Exists(RootPath) then
      TDirectory.Delete(RootPath, True);
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupClearHistoryClearsInMemoryState;
var
  OwnerForm: TForm;
  Info: TVittixDBGridColumnInfo;
  Popup: TVittixDBGridFilterPopup;
  TempFile: string;
begin
  TempFile := TPath.Combine(TPath.GetTempPath, 'VittixDBGridFilterHistory.memory.ini');
  TVittixDBGridFilterPopup.HistoryFileName := TempFile;
  OwnerForm := TForm.CreateNew(nil);
  try
    Info := FColumns.FindByFieldName('Name');
    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Popup.PersistHistory;
      Popup.ClearHistory;
      Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
      try
        Assert.AreEqual('', Popup.FilterText);
        Assert.AreEqual(0, Popup.OperatorIndex);
      finally
        Popup.Free;
        Popup := nil;
      end;
    finally
      if Assigned(Popup) then
        Popup.Free;
    end;
  finally
    TVittixDBGridFilterPopup.HistoryFileName := '';
    OwnerForm.Free;
    if FileExists(TempFile) then
      DeleteFile(TempFile);
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupUsesConfiguredFileName;
var
  OwnerForm: TForm;
  Info: TVittixDBGridColumnInfo;
  Popup: TVittixDBGridFilterPopup;
  TempFile: string;
begin
  TempFile := TPath.Combine(TPath.GetTempPath, 'VittixDBGridFilterHistory.explicit.ini');
  TVittixDBGridFilterPopup.HistoryFileName := TempFile;
  OwnerForm := TForm.CreateNew(nil);
  try
    Info := FColumns.FindByFieldName('Name');
    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Popup.PersistHistory;
      Assert.IsTrue(FileExists(TempFile));
    finally
      Popup.Free;
    end;
  finally
    TVittixDBGridFilterPopup.HistoryFileName := '';
    OwnerForm.Free;
    if FileExists(TempFile) then
      DeleteFile(TempFile);
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupFileNameOverridesRootPath;
var
  OwnerForm: TForm;
  Info: TVittixDBGridColumnInfo;
  Popup: TVittixDBGridFilterPopup;
  RootPath: string;
  ExplicitFile: string;
  RootFile: string;
begin
  RootPath := TPath.Combine(TPath.GetTempPath, 'VittixDBGridFilterRoot.override.test');
  ExplicitFile := TPath.Combine(TPath.GetTempPath, 'VittixDBGridFilterExplicit.override.ini');
  RootFile := TPath.Combine(RootPath, 'filter.ini');
  ForceDirectories(RootPath);
  OwnerForm := TForm.CreateNew(nil);
  try
    Info := FColumns.FindByFieldName('Name');
    TVittixDBGridFilterPopup.RootPath := RootPath;
    TVittixDBGridFilterPopup.HistoryFileName := ExplicitFile;
    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Popup.PersistHistory;
      Assert.IsTrue(FileExists(ExplicitFile));
      Assert.IsFalse(FileExists(RootFile));
    finally
      Popup.Free;
    end;
  finally
    TVittixDBGridFilterPopup.RootPath := '';
    TVittixDBGridFilterPopup.HistoryFileName := '';
    OwnerForm.Free;
    if FileExists(ExplicitFile) then
      DeleteFile(ExplicitFile);
    if FileExists(RootFile) then
      DeleteFile(RootFile);
    if TDirectory.Exists(RootPath) then
      TDirectory.Delete(RootPath, True);
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupLoadsExplicitFileBeforeRootPath;
var
  OwnerForm: TForm;
  Info: TVittixDBGridColumnInfo;
  Popup: TVittixDBGridFilterPopup;
  RootPath: string;
  ExplicitFile: string;
begin
  RootPath := TPath.Combine(TPath.GetTempPath, 'VittixDBGridFilterRoot.load.test');
  ExplicitFile := TPath.Combine(TPath.GetTempPath, 'VittixDBGridFilterExplicit.load.ini');
  ForceDirectories(RootPath);
  OwnerForm := TForm.CreateNew(nil);
  try
    Info := FColumns.FindByFieldName('Name');
    TVittixDBGridFilterPopup.RootPath := RootPath;
    TVittixDBGridFilterPopup.HistoryFileName := ExplicitFile;

    Info.FilterText := '=Alpha';
    Info.HasFilter := True;
    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Popup.PersistHistory;
    finally
      Popup.Free;
    end;

    Info.FilterText := '';
    Info.HasFilter := False;
    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Assert.AreEqual('Alpha', Popup.FilterText);
      Assert.AreEqual(1, Popup.OperatorIndex);
    finally
      Popup.Free;
    end;
  finally
    TVittixDBGridFilterPopup.RootPath := '';
    TVittixDBGridFilterPopup.HistoryFileName := '';
    OwnerForm.Free;
    if FileExists(ExplicitFile) then
      DeleteFile(ExplicitFile);
    if TDirectory.Exists(RootPath) then
      TDirectory.Delete(RootPath, True);
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupClearHistoryDeletesRootPathFile;
var
  OwnerForm: TForm;
  Info: TVittixDBGridColumnInfo;
  Popup: TVittixDBGridFilterPopup;
  RootPath: string;
  PersistedFile: string;
begin
  RootPath := TPath.Combine(TPath.GetTempPath, 'VittixDBGridFilterRoot.clear.test');
  PersistedFile := TPath.Combine(RootPath, 'filter.ini');
  ForceDirectories(RootPath);
  OwnerForm := TForm.CreateNew(nil);
  try
    Info := FColumns.FindByFieldName('Name');
    TVittixDBGridFilterPopup.RootPath := RootPath;
    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Popup.PersistHistory;
      Assert.IsTrue(FileExists(PersistedFile));
      Popup.ClearHistory;
      Assert.IsFalse(FileExists(PersistedFile));
    finally
      Popup.Free;
    end;
  finally
    TVittixDBGridFilterPopup.RootPath := '';
    OwnerForm.Free;
    if FileExists(PersistedFile) then
      DeleteFile(PersistedFile);
    if TDirectory.Exists(RootPath) then
      TDirectory.Delete(RootPath, True);
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupCanRestrictValuesToDistinctList;
var
  OwnerForm: TForm;
  Grid: TDBGrid;
  Source: TDataSource;
  Info: TVittixDBGridColumnInfo;
  Popup: TVittixDBGridFilterPopup;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    // Distinct values only load when the popup owner is a grid bound to the
    // dataset; a plain form owner must not pass by accident via leftover
    // in-memory history from earlier tests.
    Grid := TDBGrid.Create(OwnerForm);
    Grid.Parent := OwnerForm;
    Source := TDataSource.Create(OwnerForm);
    Source.DataSet := FDataSet;
    Grid.DataSource := Source;

    Info := FColumns.FindByFieldName('Name');
    Popup := TVittixDBGridFilterPopup.CreatePopup(Grid, Info);
    try
      Popup.UseDistinctValuesOnly := True;
      Popup.FilterText := 'Alpha';
      Assert.IsTrue(Popup.ValidateCurrentInput);

      Popup.FilterText := 'NotInList';
      Assert.IsFalse(Popup.ValidateCurrentInput);
    finally
      Popup.Free;
    end;
  finally
    OwnerForm.Free;
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupDistinctScanPreservesCursorAndActiveEdit;
var
  OwnerForm: TForm;
  Grid: TDBGrid;
  Source: TDataSource;
  Popup: TVittixDBGridFilterPopup;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TDBGrid.Create(OwnerForm);
    Grid.Parent := OwnerForm;
    Source := TDataSource.Create(OwnerForm);
    Source.DataSet := FDataSet;
    Grid.DataSource := Source;

    FDataSet.Locate('ID', 3, []);
    Popup := TVittixDBGridFilterPopup.CreatePopup(Grid,
      FColumns.FindByFieldName('Name'));
    try
      Assert.AreEqual(3, FDataSet.FieldByName('ID').AsInteger);
      Popup.UseDistinctValuesOnly := True;
      Popup.FilterText := 'Alpha';
      Assert.IsTrue(Popup.ValidateCurrentInput);
    finally
      Popup.Free;
    end;

    FDataSet.Edit;
    FDataSet.FieldByName('Name').AsString := 'Pending edit';
    Popup := TVittixDBGridFilterPopup.CreatePopup(Grid,
      FColumns.FindByFieldName('Name'));
    try
      Assert.AreEqual(dsEdit, FDataSet.State);
      Assert.AreEqual('Pending edit', FDataSet.FieldByName('Name').AsString);
    finally
      Popup.Free;
      FDataSet.Cancel;
    end;
  finally
    OwnerForm.Free;
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupDistinctValuesIncludeBlankEntry;
var
  OwnerForm: TForm;
  Info: TVittixDBGridColumnInfo;
  Popup: TVittixDBGridFilterPopup;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Info := FColumns.FindByFieldName('Name');
    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Popup.UseDistinctValuesOnly := True;
      Assert.IsTrue(Popup.ValidateCurrentInput);
      Popup.FilterText := '(Blank)';
      Assert.IsTrue(Popup.ValidateCurrentInput);
      Assert.AreEqual(14, Popup.OperatorIndex);
    finally
      Popup.Free;
    end;
  finally
    OwnerForm.Free;
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupBlankDistinctSelectionPersistsCleanToken;
var
  OwnerForm: TForm;
  Info: TVittixDBGridColumnInfo;
  Popup: TVittixDBGridFilterPopup;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Info := FColumns.FindByFieldName('Name');
    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Popup.UseDistinctValuesOnly := True;
      Popup.FilterText := '(Blank)';
      Popup.CommitCurrentValue;
      Assert.AreEqual('empty', Info.FilterText);
      Assert.IsTrue(Info.HasFilter);
    finally
      Popup.Free;
    end;
  finally
    OwnerForm.Free;
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupBlankDistinctSelectionReloadsAsDisplayLabel;
var
  OwnerForm: TForm;
  Info: TVittixDBGridColumnInfo;
  Popup: TVittixDBGridFilterPopup;
  TempFile: string;
begin
  TempFile := TPath.Combine(TPath.GetTempPath, 'VittixDBGridFilter.blank.test.ini');
  OwnerForm := TForm.CreateNew(nil);
  try
    Info := FColumns.FindByFieldName('Name');
    TVittixDBGridFilterPopup.HistoryFileName := TempFile;
    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Popup.UseDistinctValuesOnly := True;
      Popup.FilterText := '(Blank)';
      Popup.CommitCurrentValue;
    finally
      Popup.Free;
    end;

    Popup := TVittixDBGridFilterPopup.CreatePopup(OwnerForm, Info);
    try
      Assert.AreEqual('(Blank)', Popup.FilterText);
      Assert.AreEqual(14, Popup.OperatorIndex);
    finally
      Popup.Free;
    end;
  finally
    TVittixDBGridFilterPopup.HistoryFileName := '';
    OwnerForm.Free;
    if FileExists(TempFile) then
      DeleteFile(TempFile);
  end;
end;

procedure TVittixFilterEngineTests.ExactLargeIntRelationalFilterBeyondDoublePrecision;
var
  DS: TClientDataSet;
  Cols: TVittixDBGridColumns;
  Engine: TVittixDBGridFilterEngine;
  Info: TVittixDBGridColumnInfo;
  Accepted: string;
begin
  DS := TClientDataSet.Create(nil);
  Cols := nil;
  Engine := nil;
  try
    DS.FieldDefs.Add('ID', ftInteger);
    DS.FieldDefs.Add('V', ftLargeint);
    DS.CreateDataSet;
    DS.Append; DS.FieldByName('ID').AsInteger := 1;
    DS.FieldByName('V').AsLargeInt := Int64(9007199254740992); DS.Post;
    DS.Append; DS.FieldByName('ID').AsInteger := 2;
    DS.FieldByName('V').AsLargeInt := Int64(9007199254740993); DS.Post;
    DS.Append; DS.FieldByName('ID').AsInteger := 3;
    DS.FieldByName('V').AsLargeInt := Int64(9007199254740994); DS.Post;

    Cols := CreateMatchingColumns(DS);
    Engine := TVittixDBGridFilterEngine.Create(DS, Cols);
    Engine.NumericMode := vfnExact;
    Engine.Active := True;
    Info := Cols.FindByFieldName('V');
    Info.HasFilter := True;
    Info.FilterText := '>9007199254740992';
    Engine.ApplyFilter;

    Accepted := '';
    DS.First;
    while not DS.Eof do
    begin
      if Engine.AcceptCurrentRecord then
        Accepted := Accepted + DS.FieldByName('ID').AsString + ',';
      DS.Next;
    end;
    Assert.AreEqual('2,3,', Accepted);
  finally
    Engine.Free;
    Cols.Free;
    DS.Free;
  end;
end;

procedure TVittixFilterEngineTests.ExactFractionalOperandAgainstIntegerPreservesComparison;
var
  DS: TClientDataSet;
  Cols: TVittixDBGridColumns;
  Engine: TVittixDBGridFilterEngine;
  Info: TVittixDBGridColumnInfo;
  Accepted: string;
begin
  DS := TClientDataSet.Create(nil);
  Cols := nil;
  Engine := nil;
  try
    DS.FieldDefs.Add('ID', ftInteger);
    DS.FieldDefs.Add('V', ftInteger);
    DS.CreateDataSet;
    DS.Append; DS.FieldByName('ID').AsInteger := 1;
    DS.FieldByName('V').AsInteger := 10; DS.Post;
    DS.Append; DS.FieldByName('ID').AsInteger := 2;
    DS.FieldByName('V').AsInteger := 11; DS.Post;

    Cols := CreateMatchingColumns(DS);
    Engine := TVittixDBGridFilterEngine.Create(DS, Cols);
    Engine.NumericMode := vfnExact;
    Engine.Active := True;
    Info := Cols.FindByFieldName('V');
    Info.HasFilter := True;
    Info.FilterText := '>10.5';
    Engine.ApplyFilter;

    Accepted := '';
    DS.First;
    while not DS.Eof do
    begin
      if Engine.AcceptCurrentRecord then
        Accepted := Accepted + DS.FieldByName('ID').AsString + ',';
      DS.Next;
    end;
    Assert.AreEqual('2,', Accepted);
  finally
    Engine.Free;
    Cols.Free;
    DS.Free;
  end;
end;

procedure TVittixFilterEngineTests.ExactInvalidOperandRaisesBeforeFiltering;
var
  DS: TClientDataSet;
  Cols: TVittixDBGridColumns;
  Engine: TVittixDBGridFilterEngine;
  Info: TVittixDBGridColumnInfo;
begin
  DS := TClientDataSet.Create(nil);
  Cols := nil;
  Engine := nil;
  try
    DS.FieldDefs.Add('V', ftInteger);
    DS.CreateDataSet;
    DS.Append; DS.FieldByName('V').AsInteger := 10; DS.Post;
    Cols := CreateMatchingColumns(DS);
    Engine := TVittixDBGridFilterEngine.Create(DS, Cols);
    Engine.NumericMode := vfnExact;
    Engine.Active := True;
    Info := Cols.FindByFieldName('V');
    Info.HasFilter := True;
    Info.FilterText := '>not-a-number';
    Assert.WillRaise(procedure begin Engine.ApplyFilter; end, EVittixExactFilterError);
  finally
    Engine.Free;
    Cols.Free;
    DS.Free;
  end;
end;

procedure TVittixFilterEngineTests.LegacyAndExactNumericEqualityRemainCompatible;
var
  DS: TClientDataSet;
  Cols: TVittixDBGridColumns;
  Engine: TVittixDBGridFilterEngine;
  Info: TVittixDBGridColumnInfo;
  Accepted: Integer;
begin
  DS := TClientDataSet.Create(nil);
  Cols := nil;
  Engine := nil;
  try
    DS.FieldDefs.Add('V', ftInteger);
    DS.CreateDataSet;
    DS.Append; DS.FieldByName('V').AsInteger := 10; DS.Post;
    DS.Append; DS.FieldByName('V').AsInteger := 11; DS.Post;
    Cols := CreateMatchingColumns(DS);
    Engine := TVittixDBGridFilterEngine.Create(DS, Cols);
    Engine.NumericMode := vfnExact;
    Engine.Active := True;
    Info := Cols.FindByFieldName('V');
    Info.HasFilter := True;
    Info.FilterText := '=10';
    Engine.ApplyFilter;
    Accepted := 0;
    DS.First;
    while not DS.Eof do
    begin
      if Engine.AcceptCurrentRecord then Inc(Accepted);
      DS.Next;
    end;
    Assert.AreEqual(1, Accepted);
  finally
    Engine.Free;
    Cols.Free;
    DS.Free;
  end;
end;

procedure TVittixFilterEngineTests.ExactFilterAndAggregationUseSameAcceptedRecords;
var
  DS: TClientDataSet;
  Cols: TVittixDBGridColumns;
  FilterEngine: TVittixDBGridFilterEngine;
  AggEngine: TVittixDBGridAggregationEngine;
  Info: TVittixDBGridColumnInfo;
  Result: TVittixExactAggregateResult;
begin
  DS := TClientDataSet.Create(nil);
  Cols := nil;
  FilterEngine := nil;
  AggEngine := nil;
  try
    DS.FieldDefs.Add('V', ftLargeint);
    DS.CreateDataSet;
    DS.Append; DS.FieldByName('V').AsLargeInt := Int64(1); DS.Post;
    DS.Append; DS.FieldByName('V').AsLargeInt := Int64(2); DS.Post;
    DS.Append; DS.FieldByName('V').AsLargeInt := Int64(3); DS.Post;
    Cols := CreateMatchingColumns(DS);
    FilterEngine := TVittixDBGridFilterEngine.Create(DS, Cols);
    FilterEngine.NumericMode := vfnExact;
    FilterEngine.Active := True;
    Info := Cols.FindByFieldName('V');
    Info.HasFilter := True;
    Info.FilterText := '>1';
    FilterEngine.ApplyFilter;

    AggEngine := TVittixDBGridAggregationEngine.Create(DS, Cols);
    AggEngine.NumericMode := vanExact;
    AggEngine.OnAcceptRecord :=
      function: Boolean
      begin
        Result := FilterEngine.AcceptCurrentRecord;
      end;
    Info.AggregationType := vatSum;
    AggEngine.Recalculate;
    Result := AggEngine.GetExactAggregation(Info);
    Assert.AreEqual(Ord(veasValid), Ord(Result.Status));
    Assert.AreEqual(Ord(veakInt64), Ord(Result.Kind));
    Assert.AreEqual<Int64>(5, Int64(Result.Value));
  finally
    AggEngine.Free;
    FilterEngine.Free;
    Cols.Free;
    DS.Free;
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupListedValueMatchesFormattedColumn;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Info: TVittixDBGridColumnInfo;
  Popup: TVittixDBGridFilterPopup;
  Field: TNumericField;
  Shown: string;
begin
  Field := FDataSet.FieldByName('Amount') as TNumericField;
  Field.DisplayFormat := '#,##0.00';
  Shown := FormatFloat('#,##0.00', 100.5);
  Grid := CreateHeadlessGrid(FDataSet, OwnerForm);
  try
    Grid.FilterHistoryFileName :=
      TPath.Combine(TPath.GetTempPath, TPath.GetRandomFileName);
    Info := FColumns.FindByFieldName('Amount');
    Popup := TVittixDBGridFilterPopup.CreatePopup(Grid, Info);
    try
      SelectOperator(Popup, '=');
      Assert.IsTrue(PopupCombo(Popup, csDropDown).Items.IndexOf(Shown) >= 0,
        'the list must offer the text the engine compares: ' + Shown);
    finally
      Popup.Free;
    end;

    Info.FilterText := '=' + Shown;
    Info.HasFilter := True;
    FEngine.Active := True;
    Assert.AreEqual(1, CountVisibleRecords(FDataSet));
  finally
    OwnerForm.Free;
  end;
end;

procedure TVittixFilterEngineTests.FilterPopupValueListFollowsOperatorParsing;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Popup: TVittixDBGridFilterPopup;
  Values: TComboBox;
  Amount: TNumericField;
  Created: TDateTimeField;
  Raw, Shown: string;

  procedure Check(const AFieldName, APrefix, AExpected, AUnexpected: string);
  begin
    Popup := TVittixDBGridFilterPopup.CreatePopup(Grid,
      FColumns.FindByFieldName(AFieldName));
    try
      Popup.FilterText := 'typed';
      SelectOperator(Popup, APrefix);
      Values := PopupCombo(Popup, csDropDown);
      Assert.IsTrue(Values.Items.IndexOf(AExpected) >= 0,
        AFieldName + ' ' + APrefix + ' must list ' + AExpected);
      Assert.AreEqual(-1, Values.Items.IndexOf(AUnexpected),
        AFieldName + ' ' + APrefix + ' must not list ' + AUnexpected);
      Assert.AreEqual('typed', Popup.FilterText,
        'changing the operator keeps the typed value');
    finally
      Popup.Free;
    end;
  end;

begin
  Amount := FDataSet.FieldByName('Amount') as TNumericField;
  Amount.DisplayFormat := '#,##0.00';
  Created := FDataSet.FieldByName('Created') as TDateTimeField;
  Created.DisplayFormat := 'yyyy"y"';
  Grid := CreateHeadlessGrid(FDataSet, OwnerForm);
  try
    Grid.FilterHistoryFileName :=
      TPath.Combine(TPath.GetTempPath, TPath.GetRandomFileName);

    // Relational operators parse the operand, so they get the stored value.
    FDataSet.First;
    Raw := Amount.AsString;
    Shown := Amount.DisplayText;
    Check('Amount', '>', Raw, Shown);
    Check('Amount', '', Shown, Raw);

    // Date equality is typed too; text operators match the shown text.
    Raw := Created.AsString;
    Shown := Created.DisplayText;
    Check('Created', '=', Raw, Shown);
    Check('Created', '', Shown, Raw);
  finally
    OwnerForm.Free;
  end;
end;

end.
