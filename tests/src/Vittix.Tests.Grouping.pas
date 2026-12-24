unit Vittix.Tests.Grouping;

interface

uses System.Classes, System.SysUtils, System.Types, System.Variants, Data.DB,
  Data.FmtBcd, Datasnap.DBClient, FireDAC.Comp.Client, Vcl.Forms, Vcl.Graphics,
  Vcl.Grids, Vcl.DBGrids, DUnitX.TestFramework, Vittix.DBGrid,
  Vittix.DBGrid.Controller, Vittix.DBGrid.ColumnInfo, Vittix.DBGrid.Grouping,
  Vittix.DBGrid.Exact.Aggregation;

type
  [TestFixture]
  TVittixGroupingTests = class
  private
    FData: TDataSet;
    FForm: TForm;
    FGrid: TVittixDBGrid;
    procedure Prepare(FireDAC: Boolean);
    procedure Add(const Region, Team: string; Amount: Integer; NullValue: Boolean = False);
    procedure Enable;
    function View: TVittixDBGridGroupView;
    procedure BadText(Sender: TField; var Text: string; DisplayText: Boolean);
  public
    [Setup] procedure Setup;
    [TearDown] procedure TearDown;
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure HierarchyMergesNoncontiguousGroups(FireDAC: Boolean);
    [TestCase('CDS Sum', 'False,2,80')]
    [TestCase('FD Sum', 'True,2,80')]
    [TestCase('CDS Min', 'False,4,10')]
    [TestCase('FD Min', 'True,4,10')]
    [TestCase('CDS Max', 'False,5,40')]
    [TestCase('FD Max', 'True,5,40')]
    [TestCase('CDS Count', 'False,1,3')]
    [TestCase('FD Count', 'True,1,3')]
    procedure NativeIntegerSummaries(FireDAC: Boolean; Op, Expected: Integer);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure DecimalCurrencyAndAverage(FireDAC: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure CollapseExpandRetainsSummariesWithoutRescan(FireDAC: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure NavigationUsesOriginalBookmarks(FireDAC: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure EditPostCancelInvalidateWithoutPosting(FireDAC: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure DeleteInsertAndFilterRebuild(FireDAC: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure WideSumKeepsIndependentExtrema(FireDAC: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure NullAndEmptyKeysAreDistinct(FireDAC: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure FailureClearsRowsAndBalancesControls(FireDAC: Boolean);
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure CloseReopenAndRebind(FireDAC: Boolean);
    [TestCase('Missing', '0')]
    [TestCase('Duplicate', '1')]
    [TestCase('Empty', '2')]
    [TestCase('Too many', '3')]
    procedure InvalidGroupingFieldsFailClosed(CaseIndex: Integer);
    [Test] procedure RecordLimitFailsAndRecovers;
    [Test] procedure SettingsDfmAndAssignRoundTrip;
    [Test] procedure DisabledByDefaultAndCanDisable;
    [Test] procedure NoSubtotalsAndHiddenColumns;
    [Test] procedure SubtotalsHavePrefixAndSuffix;
    [Test] procedure TwoGridsStayIndependent;
    [Test] procedure KeyPathsCannotCollide;
    [Test] procedure NativeWideIntegerKeysDoNotFold;
    [Test] procedure NativeBooleanAndDateKeys;
    [Test] procedure PureScrollDoesNotRebuild;
    [Test] procedure VisibleBandRendering;
    [TestCase('CDS', 'False')]
    [TestCase('FD', 'True')]
    procedure AllNullCountReturnsZero(FireDAC: Boolean);
    [Test] procedure DecimalOverflowAndIndependentMaximum;
    [Test] procedure DeepDecimalExtrema;
    [Test] procedure ColumnChangesInvalidate;
    [Test] procedure TimerCoalescesAndReportsErrors;
    [Test] procedure DefinitionChangeResetsCollapse;
    [Test] procedure RangeRejected;
    [Test] procedure TenThousandRowsHaveIndependentTotals;
    [Test] procedure LayoutJsonRoundTrip;
    [Test] procedure EnabledDfmRoundTrip;
    [TestCase('Wrong type', '0')]
    [TestCase('Duplicate', '1')]
    [TestCase('Empty enabled', '2')]
    [TestCase('Invalid limit', '3')]
    procedure InvalidLayoutGroupingPreservesView(CaseIndex: Integer);
    [Test] procedure LegacyLayoutDisablesGrouping;
    [Test] procedure GroupingBlocksNativeEditingKeys;
    [Test] procedure GroupHeadersHandleKeyboard;
    [Test] procedure CustomDatasetRejected;
    [Test] procedure InvalidSummaryColumnRejected;
    [Test] procedure ControllerRemovalKeepsGroupingSafe;
  end;

implementation

uses Vittix.Tests.TestData, Vcl.Imaging.pngimage, Winapi.Windows,
  Vittix.DBGrid.Layout;

type
  TGridKeyAccess = class(TVittixDBGrid);
  TGroupKeyAccess = class(TVittixDBGridGroupView);
  TCustomGroupingData = class(TClientDataSet);

procedure TVittixGroupingTests.Setup;
begin FData := nil; FForm := nil; FGrid := nil end;

procedure TVittixGroupingTests.TearDown;
begin FreeAndNil(FForm); FreeAndNil(FData) end;

procedure TVittixGroupingTests.Add(const Region, Team: string; Amount: Integer; NullValue: Boolean);
begin
  FData.Append;
  FData.FieldByName('Region').AsString := Region;
  FData.FieldByName('Team').AsString := Team;
  FData.FieldByName('ID').AsInteger := FData.RecordCount + 1;
  if not NullValue then
  begin
    FData.FieldByName('Amount').AsLargeInt := Amount;
    FData.FieldByName('Cost').AsCurrency := 1.2345;
    TFMTBCDField(FData.FieldByName('Decimal')).AsBcd := StrToBcd('1.00000001', TFormatSettings.Invariant);
  end;
  FData.Post;
end;

procedure TVittixGroupingTests.Prepare(FireDAC: Boolean);
var Def: TFieldDef;
begin
  if FireDAC then FData := TFDMemTable.Create(nil) else FData := TClientDataSet.Create(nil);
  FData.FieldDefs.Add('Region', ftString, 50); FData.FieldDefs.Add('Team', ftString, 50);
  FData.FieldDefs.Add('Amount', ftLargeint); FData.FieldDefs.Add('Cost', ftCurrency);
  Def := FData.FieldDefs.AddFieldDef; Def.Name := 'Decimal'; Def.DataType := ftFMTBcd;
  Def.Precision := 24; Def.Size := 8;
  FData.FieldDefs.Add('ID', ftInteger);
  FData.FieldDefs.Add('Flag', ftBoolean); FData.FieldDefs.Add('Day', ftDateTime);
  if FireDAC then TFDMemTable(FData).CreateDataSet else TClientDataSet(FData).CreateDataSet;
  Add('North', 'A', 10); Add('South', 'B', 20); Add('North', 'B', 30);
  Add('North', 'A', 40); Add('South', 'A', 0, True);
  FGrid := CreateHeadlessGrid(FData, FForm);
  FGrid.FooterVisible := False;
  FGrid.Controller.AggregationNumericMode := vanExact;
  FGrid.ColumnInfo.FindByFieldName('Amount').AggregationType := vatSum;
  FGrid.ColumnInfo.FindByFieldName('Cost').AggregationType := vatSum;
  FGrid.ColumnInfo.FindByFieldName('Decimal').AggregationType := vatSum;
  FGrid.Grouping.Fields.Add('Region'); FGrid.Grouping.Fields.Add('Team');
end;

procedure TVittixGroupingTests.Enable;
begin FGrid.Grouping.Enabled := True; FGrid.RefreshGrouping end;

function TVittixGroupingTests.View: TVittixDBGridGroupView;
begin Result := FGrid.GroupingView end;

procedure TVittixGroupingTests.HierarchyMergesNoncontiguousGroups(FireDAC: Boolean);
var Saved: TBookmark;
begin
  Prepare(FireDAC); FData.RecNo := 2; Saved := Copy(FData.Bookmark); Enable;
  Assert.IsTrue(View.Valid); Assert.AreEqual(17, View.VisibleCount);
  Assert.AreEqual(vgrHeader, View.GroupRows[0].Kind);
  Assert.AreEqual('Region: North', View.GroupRows[0].Node.Caption);
  Assert.AreEqual(Int64(3), View.GroupRows[0].Node.RecordCount);
  Assert.AreEqual(0, View.GroupRows[0].Node.Level);
  Assert.AreEqual(1, View.GroupRows[1].Node.Level);
  Assert.AreEqual(vgrDetail, View.GroupRows[2].Kind);
  Assert.AreEqual('10', View.Cells[2, 3]); Assert.AreEqual('40', View.Cells[2, 4]);
  Assert.AreEqual(vgrSubtotal, View.GroupRows[4].Kind);
  Assert.AreEqual(Int64(50), Int64(View.Summary(4, 2).Value));
  Assert.AreEqual(Int64(80), Int64(View.Summary(8, 2).Value));
  Assert.AreEqual(0, FData.CompareBookmarks(Saved, FData.Bookmark));
  Assert.IsFalse(FData.ControlsDisabled);
end;

procedure TVittixGroupingTests.NativeIntegerSummaries(FireDAC: Boolean; Op, Expected: Integer);
begin
  Prepare(FireDAC); FGrid.ColumnInfo.FindByFieldName('Amount').AggregationType := TVittixAggregationType(Op);
  Enable;
  Assert.AreEqual(veasValid, View.Summary(8, 2).Status);
  Assert.AreEqual(Int64(Expected), Int64(View.Summary(8, 2).Value));
end;

procedure TVittixGroupingTests.DecimalCurrencyAndAverage(FireDAC: Boolean);
begin
  Prepare(FireDAC); Enable;
  Assert.AreEqual(Currency(3.7035), Currency(View.Summary(8, 3).Value));
  Assert.AreEqual('3.00000003', BcdToStr(VarToBcd(View.Summary(8, 4).Value), TFormatSettings.Invariant));
  FGrid.ColumnInfo.FindByFieldName('Amount').AggregationType := vatAvg;
  FGrid.RefreshGrouping;
  Assert.AreEqual('26.66666667', BcdToStr(VarToBcd(View.Summary(8, 2).Value), TFormatSettings.Invariant));
end;

procedure TVittixGroupingTests.CollapseExpandRetainsSummariesWithoutRescan(FireDAC: Boolean);
var Builds: Int64;
begin
  Prepare(FireDAC); Enable; Builds := View.BuildCount;
  View.ToggleGroup(0); Assert.AreEqual(9, View.VisibleCount);
  Assert.AreEqual(Int64(80), Int64(View.Summary(0, 2).Value));
  View.ExpandAll; Assert.AreEqual(17, View.VisibleCount);
  View.CollapseAll; Assert.AreEqual(2, View.VisibleCount);
  View.ExpandAll; Assert.AreEqual(17, View.VisibleCount);
  Assert.AreEqual(Builds, View.BuildCount);
end;

procedure TVittixGroupingTests.NavigationUsesOriginalBookmarks(FireDAC: Boolean);
begin
  Prepare(FireDAC); Enable;
  Assert.IsFalse(View.NavigateRow(0)); Assert.IsTrue(View.NavigateRow(3));
  Assert.AreEqual(40, FData.FieldByName('Amount').AsInteger);
  Assert.IsTrue(View.Valid, 'navigation must not invalidate its own snapshot');
  Assert.IsTrue(View.NavigateRow(11)); Assert.AreEqual(20, FData.FieldByName('Amount').AsInteger);
end;

procedure TVittixGroupingTests.EditPostCancelInvalidateWithoutPosting(FireDAC: Boolean);
begin
  Prepare(FireDAC); Enable; FData.First; FData.Edit;
  FData.FieldByName('Amount').AsLargeInt := 99;
  Assert.IsFalse(View.Valid); Assert.AreEqual(0, View.VisibleCount);
  Assert.WillRaise(procedure begin FGrid.RefreshGrouping; end, EVittixGroupingError);
  Assert.AreEqual(dsEdit, FData.State); FData.Cancel; FGrid.RefreshGrouping;
  Assert.AreEqual(Int64(80), Int64(View.Summary(8, 2).Value));
  FData.Edit; FData.FieldByName('Amount').AsLargeInt := 99; FData.Post;
  Assert.IsFalse(View.Valid); FGrid.RefreshGrouping;
  Assert.AreEqual(Int64(169), Int64(View.Summary(8, 2).Value));
end;

procedure TVittixGroupingTests.DeleteInsertAndFilterRebuild(FireDAC: Boolean);
begin
  Prepare(FireDAC); Enable; FData.First; FData.Delete;
  Assert.IsFalse(View.Valid); Add('North', 'A', 15); FGrid.RefreshGrouping;
  Assert.AreEqual(Int64(85), Int64(View.Summary(16, 2).Value)); // North appears second after delete
  FData.Filter := 'Region = ''South'''; FData.Filtered := True; FGrid.RefreshGrouping;
  Assert.AreEqual(8, View.VisibleCount);
  Assert.AreEqual(Int64(20), Int64(View.Summary(7, 2).Value));
end;

procedure TVittixGroupingTests.WideSumKeepsIndependentExtrema(FireDAC: Boolean);
begin
  Prepare(FireDAC);
  FData.First; FData.Edit; FData.FieldByName('Amount').AsLargeInt := High(Int64); FData.Post;
  Enable;
  Assert.AreEqual(veasValid, View.Summary(8, 2).Status);
  Assert.AreEqual('9223372036854775877', BcdToStr(VarToBcd(View.Summary(8, 2).Value), TFormatSettings.Invariant));
  FGrid.ColumnInfo.FindByFieldName('Amount').AggregationType := vatMax;
  FGrid.RefreshGrouping;
  Assert.AreEqual(veasValid, View.Summary(8, 2).Status);
  Assert.AreEqual(High(Int64), Int64(View.Summary(8, 2).Value));
end;

procedure TVittixGroupingTests.NullAndEmptyKeysAreDistinct(FireDAC: Boolean);
begin
  Prepare(FireDAC); FData.First; FData.Edit; FData.FieldByName('Region').Clear; FData.Post;
  FData.Next; FData.Edit; FData.FieldByName('Region').AsString := ''; FData.Post;
  FGrid.Grouping.Fields.Delete(1); Enable;
  Assert.AreEqual('Region: (null)', View.GroupRows[0].Node.Caption);
  Assert.AreEqual('Region: ', View.GroupRows[3].Node.Caption);
end;

procedure TVittixGroupingTests.BadText(Sender: TField; var Text: string; DisplayText: Boolean);
begin raise EAbort.Create('format fixture') end;

procedure TVittixGroupingTests.FailureClearsRowsAndBalancesControls(FireDAC: Boolean);
var Saved: TBookmark;
begin
  Prepare(FireDAC); Enable; FData.RecNo := 2; Saved := Copy(FData.Bookmark);
  FData.FieldByName('ID').OnGetText := BadText;
  Assert.WillRaise(procedure begin FGrid.RefreshGrouping; end, EAbort);
  Assert.AreEqual(0, View.VisibleCount); Assert.IsFalse(View.Valid);
  Assert.AreEqual('', View.Cells[2, 1]);
  Assert.IsFalse(FData.ControlsDisabled);
  Assert.AreEqual(0, FData.CompareBookmarks(Saved, FData.Bookmark));
  FData.FieldByName('ID').OnGetText := nil; FGrid.RefreshGrouping;
  Assert.IsTrue(View.Valid);
end;

procedure TVittixGroupingTests.CloseReopenAndRebind(FireDAC: Boolean);
var Other: TDataSet;
begin
  Prepare(FireDAC); Enable; FData.Close;
  Assert.IsFalse(View.Valid); FData.Open; FGrid.RefreshGrouping;
  Assert.IsTrue(View.Valid);
  Other := FData; FData := nil;
  try
    FGrid.DataSource.DataSet := nil; Assert.IsFalse(View.Valid);
    FGrid.DataSource.DataSet := Other; FGrid.RefreshGrouping; Assert.IsTrue(View.Valid);
    Other.Free; Other := nil;
    Assert.IsFalse(View.Valid); Assert.AreEqual(0, View.VisibleCount);
  finally Other.Free end;
end;

procedure TVittixGroupingTests.InvalidGroupingFieldsFailClosed(CaseIndex: Integer);
var I: Integer;
begin
  Prepare(False);
  case CaseIndex of
    0: FGrid.Grouping.Fields[0] := 'missing';
    1: FGrid.Grouping.Fields[1] := 'Region';
    2: FGrid.Grouping.Fields.Clear;
    3: for I := 1 to 8 do FGrid.Grouping.Fields.Add('Region');
  end;
  Assert.WillRaise(procedure begin Enable; end, EVittixGroupingError);
  Assert.IsFalse(View.Valid); Assert.AreEqual(0, View.VisibleCount);
  Assert.IsFalse(FData.ControlsDisabled);
end;

procedure TVittixGroupingTests.RecordLimitFailsAndRecovers;
begin
  Prepare(False); FGrid.Grouping.MaxRecords := 4;
  Assert.WillRaise(procedure begin Enable; end, EVittixGroupingError);
  Assert.AreEqual(0, View.VisibleCount); Assert.IsFalse(FData.ControlsDisabled);
  FGrid.Grouping.MaxRecords := 5; FGrid.RefreshGrouping; Assert.IsTrue(View.Valid);
end;

procedure TVittixGroupingTests.SettingsDfmAndAssignRoundTrip;
var CopyGrid: TVittixDBGrid; S: TMemoryStream; Settings: TVittixGroupingSettings;
begin
  Prepare(False); FGrid.Grouping.ShowSubtotals := False; FGrid.Grouping.MaxRecords := 55;
  Settings := TVittixGroupingSettings.Create(nil); CopyGrid := TVittixDBGrid.Create(nil);
  S := TMemoryStream.Create;
  try
    Settings.Assign(FGrid.Grouping); Settings.Fields[0] := 'ID';
    Assert.AreEqual('Region', FGrid.Grouping.Fields[0]);
    S.WriteComponent(FGrid); S.Position := 0; S.ReadComponent(CopyGrid);
    Assert.AreEqual(2, CopyGrid.Grouping.Fields.Count);
    Assert.AreEqual('Team', CopyGrid.Grouping.Fields[1]);
    Assert.IsFalse(CopyGrid.Grouping.ShowSubtotals); Assert.AreEqual(55, CopyGrid.Grouping.MaxRecords);
    Assert.IsFalse(CopyGrid.Grouping.Enabled); Assert.IsNull(CopyGrid.GroupingView);
  finally S.Free; CopyGrid.Free; Settings.Free end;
end;

procedure TVittixGroupingTests.DisabledByDefaultAndCanDisable;
begin
  Prepare(False); Assert.IsFalse(FGrid.Grouping.Enabled); Assert.IsNull(View);
  Enable; Assert.IsNotNull(View); FGrid.Grouping.Enabled := False;
  Assert.IsNull(View); Assert.AreSame(FData, FGrid.DataSource.DataSet);
end;

procedure TVittixGroupingTests.SubtotalsHavePrefixAndSuffix;
begin
  Prepare(False);
  FGrid.ColumnInfo.FindByFieldName('Amount').FooterPrefix := '~ ';
  FGrid.ColumnInfo.FindByFieldName('Amount').FooterSuffix := ' kg';
  Enable;
  Assert.AreEqual('10', View.Cells[2, 3], 'detail rows stay as they are');
  Assert.AreEqual('~ 50 kg', View.Cells[2, 5]);
end;

procedure TVittixGroupingTests.NoSubtotalsAndHiddenColumns;
begin
  Prepare(False); FGrid.Grouping.ShowSubtotals := False;
  FGrid.Columns[3].Visible := False; Enable;
  Assert.AreEqual(11, View.VisibleCount); Assert.AreEqual(7, View.ColCount);
  Assert.AreEqual('Decimal', View.Cells[3, 0]);
end;

procedure TVittixGroupingTests.TwoGridsStayIndependent;
var Other: TVittixDBGrid;
begin
  Prepare(False); Enable;
  Other := TVittixDBGrid.Create(FForm); Other.Parent := FForm; Other.DataSource := FGrid.DataSource;
  Other.Grouping.Fields.Add('Team'); Other.Grouping.Enabled := True; Other.RefreshGrouping;
  Assert.AreEqual(9, Other.GroupingView.VisibleCount);
  Other.GroupingView.CollapseAll; Assert.AreEqual(2, Other.GroupingView.VisibleCount);
  Assert.AreEqual(17, View.VisibleCount);
end;

procedure TVittixGroupingTests.KeyPathsCannotCollide;
begin
  Prepare(False); Add('a:b', 'c', 1); Add('a', 'b:c', 2); Enable;
  Assert.AreEqual(27, View.VisibleCount);
  View.CollapseAll; Assert.AreEqual(4, View.VisibleCount);
end;

procedure TVittixGroupingTests.NativeWideIntegerKeysDoNotFold;
begin
  Prepare(False); FData.First; FData.Edit;
  FData.FieldByName('Amount').AsLargeInt := 9007199254740992; FData.Post;
  FData.Next; FData.Edit; FData.FieldByName('Amount').AsLargeInt := 9007199254740993; FData.Post;
  FGrid.Grouping.Fields.Clear; FGrid.Grouping.Fields.Add('Amount'); Enable;
  View.CollapseAll; Assert.AreEqual(5, View.VisibleCount);
end;

procedure TVittixGroupingTests.NativeBooleanAndDateKeys;
begin
  Prepare(False); FData.First; FData.Edit; FData.FieldByName('Flag').AsBoolean := True;
  FData.FieldByName('Day').AsDateTime := EncodeDate(2026, 12, 2); FData.Post;
  FGrid.Grouping.Fields.Clear; FGrid.Grouping.Fields.Add('Flag'); FGrid.Grouping.Fields.Add('Day'); Enable;
  View.CollapseAll; Assert.AreEqual(2, View.VisibleCount);
end;

procedure TVittixGroupingTests.PureScrollDoesNotRebuild;
var Builds: Int64;
begin
  Prepare(False); Enable; Builds := View.BuildCount;
  FData.First; FData.Next; FData.Last;
  Assert.IsTrue(View.Valid); Assert.AreEqual(Builds, View.BuildCount);
end;

procedure TVittixGroupingTests.VisibleBandRendering;
var B: Vcl.Graphics.TBitmap; Png: TPngImage; Dir: string;
begin
  Prepare(False); FGrid.SetBounds(0, 0, 860, 560); Enable;
  Assert.IsFalse(goEditing in View.Options);
  Assert.AreSame(FGrid, View.Parent); Assert.AreEqual(18, View.RowCount);
  Dir := GetEnvironmentVariable('VITTIX_GROUP_ARTIFACT_DIR');
  if Dir = '' then Exit;
  ForceDirectories(Dir); B := Vcl.Graphics.TBitmap.Create; Png := TPngImage.Create;
  try
    B.SetSize(View.Width, View.Height); View.PaintTo(B.Canvas.Handle, 0, 0);
    Png.Assign(B); Png.SaveToFile(IncludeTrailingPathDelimiter(Dir) + 'grouping.png');
  finally Png.Free; B.Free end;
end;

procedure TVittixGroupingTests.AllNullCountReturnsZero(FireDAC: Boolean);
begin
  Prepare(FireDAC); FGrid.ColumnInfo.FindByFieldName('Amount').AggregationType := vatCount;
  Enable;
  Assert.AreEqual(veasValid, View.Summary(15, 2).Status);
  Assert.AreEqual(Int64(0), Int64(View.Summary(15, 2).Value));
  Assert.AreEqual(Int64(1), View.Summary(15, 2).NullCount);
end;

procedure TVittixGroupingTests.DecimalOverflowAndIndependentMaximum;
var Def: TFieldDef; B: TBcd; Precision, Scale, I: Integer; Value: string;
begin
  FData := TFDMemTable.Create(nil);
  FData.FieldDefs.Add('Region', ftString, 20);
  Def := FData.FieldDefs.AddFieldDef; Def.Name := 'Amount'; Def.DataType := ftFMTBcd;
  Def.Precision := 63; Def.Size := 0;
  TFDMemTable(FData).CreateDataSet;
  Value := StringOfChar('9', 63);
  Assert.IsTrue(TryParseExactDecimalText(Value, TFormatSettings.Invariant, B, Precision, Scale));
  for I := 1 to 2 do
  begin
    FData.Append; FData.Fields[0].AsString := 'One'; TFMTBCDField(FData.Fields[1]).AsBcd := B; FData.Post;
  end;
  Assert.AreEqual(Value, BcdToStr(TFMTBCDField(FData.Fields[1]).AsBcd, TFormatSettings.Invariant));
  FGrid := CreateHeadlessGrid(FData, FForm); FGrid.FooterVisible := False;
  FGrid.Controller.AggregationNumericMode := vanExact;
  FGrid.Grouping.Fields.Add('Region');
  FGrid.ColumnInfo[1].AggregationType := vatSum; Enable;
  Assert.AreEqual(veasOverflow, View.Summary(3, 1).Status);
  Assert.IsTrue(VarIsNull(View.Summary(3, 1).Value));
  Assert.AreEqual('Overflow', View.Cells[1, 4]);
  FGrid.ColumnInfo[1].AggregationType := vatMax; FGrid.RefreshGrouping;
  Assert.AreEqual(veasValid, View.Summary(3, 1).Status);
  Assert.AreEqual(Value, BcdToStr(VarToBcd(View.Summary(3, 1).Value), TFormatSettings.Invariant));
end;

procedure TVittixGroupingTests.DeepDecimalExtrema;
var I: Integer; B: TBcd; P, S: Integer; Text: string;
begin
  FData := TFDMemTable.Create(nil);
  FData.FieldDefs.Add('Region', ftString, 20);
  with FData.FieldDefs.AddFieldDef do
  begin Name := 'Amount'; DataType := ftFMTBcd; Precision := 63; Size := 28 end;
  TFDMemTable(FData).CreateDataSet;
  for I := 1 to 2 do
  begin
    Text := '12345678901234567890.123456789012345678901234567' + IntToStr(I);
    Assert.IsTrue(TryParseExactDecimalText(Text, TFormatSettings.Invariant, B, P, S));
    FData.Append; FData.Fields[0].AsString := 'One'; TFMTBCDField(FData.Fields[1]).AsBcd := B; FData.Post;
    Assert.AreEqual(Text, BcdToStr(TFMTBCDField(FData.Fields[1]).AsBcd, TFormatSettings.Invariant));
  end;
  FGrid := CreateHeadlessGrid(FData, FForm); FGrid.FooterVisible := False;
  FGrid.Controller.AggregationNumericMode := vanExact;
  FGrid.Grouping.Fields.Add('Region'); FGrid.ColumnInfo[1].AggregationType := vatMax; Enable;
  Assert.AreEqual(Text, BcdToStr(VarToBcd(View.Summary(3, 1).Value), TFormatSettings.Invariant));
  FGrid.ColumnInfo[1].AggregationType := vatMin; FGrid.RefreshGrouping;
  Assert.AreEqual('12345678901234567890.1234567890123456789012345671',
    BcdToStr(VarToBcd(View.Summary(3, 1).Value), TFormatSettings.Invariant));
end;

procedure TVittixGroupingTests.ColumnChangesInvalidate;
begin
  Prepare(False); Enable; FGrid.Columns[3].Visible := False;
  Assert.IsFalse(View.Valid); FGrid.RefreshGrouping;
  Assert.AreEqual(7, View.ColCount); Assert.AreEqual('Decimal', View.Cells[3, 0]);
end;

procedure TVittixGroupingTests.TimerCoalescesAndReportsErrors;
var Builds: Int64; Deadline: UInt64;
begin
  Prepare(False); Enable; Builds := View.BuildCount;
  View.InvalidateRows; View.InvalidateRows; View.InvalidateRows;
  Deadline := GetTickCount64 + 1000;
  repeat Sleep(5); Application.ProcessMessages until View.Valid or (GetTickCount64 >= Deadline);
  Assert.IsTrue(View.Valid, 'queued refresh completed'); Assert.AreEqual(Builds + 1, View.BuildCount);
  FGrid.Grouping.Fields[0] := 'missing'; Deadline := GetTickCount64 + 1000;
  repeat Sleep(5); Application.ProcessMessages until (View.LastError <> '') or (GetTickCount64 >= Deadline);
  Assert.IsFalse(View.Valid); Assert.IsTrue(View.LastError.Contains('Unknown group field'));
  FGrid.Grouping.Fields[0] := 'Region'; FGrid.RefreshGrouping; Assert.IsTrue(View.Valid);
end;

procedure TVittixGroupingTests.DefinitionChangeResetsCollapse;
begin
  Prepare(False); Enable; View.CollapseAll; Assert.AreEqual(2, View.VisibleCount);
  FGrid.Grouping.Fields.Delete(0); FGrid.RefreshGrouping;
  Assert.AreEqual(9, View.VisibleCount);
end;

procedure TVittixGroupingTests.RangeRejected;
begin
  Prepare(False); TClientDataSet(FData).IndexFieldNames := 'Amount';
  TClientDataSet(FData).SetRange([10], [30]);
  Assert.WillRaise(procedure begin Enable; end, EVittixGroupingError);
  Assert.IsFalse(View.Valid); Assert.IsFalse(FData.ControlsDisabled);
  TClientDataSet(FData).CancelRange; FGrid.RefreshGrouping; Assert.IsTrue(View.Valid);
end;

procedure TVittixGroupingTests.TenThousandRowsHaveIndependentTotals;
var I: Integer; Builds: Int64;
begin
  Prepare(False); FGrid.DataSource.DataSet := nil;
  TClientDataSet(FData).EmptyDataSet;
  FData.DisableControls;
  try
    for I := 0 to 9999 do Add('R' + IntToStr(I mod 50), 'T' + IntToStr(I mod 4), I);
  finally FData.EnableControls end;
  FGrid.DataSource.DataSet := FData; Enable;
  // 50 parents, two children per parent (even/odd modulo correlation), 10K details.
  Assert.AreEqual(10300, View.VisibleCount);
  Builds := View.BuildCount; View.CollapseAll;
  Assert.AreEqual(50, View.VisibleCount);
  Assert.AreEqual(Int64(995000), Int64(View.Summary(0, 2).Value));
  Assert.AreEqual(Int64(200), View.GroupRows[0].Node.RecordCount);
  Assert.AreEqual(Builds, View.BuildCount);
end;


procedure TVittixGroupingTests.LayoutJsonRoundTrip;
var Stream: TMemoryStream;
begin
  Prepare(False); Enable; FGrid.Grouping.MaxRecords := 23456;
  FGrid.Grouping.ShowSubtotals := False; Stream := TMemoryStream.Create;
  try
    FGrid.Controller.SaveLayoutToStream(Stream);
    FGrid.Grouping.Enabled := False; FGrid.Grouping.Fields.Clear;
    Stream.Position := 0; FGrid.Controller.LoadLayoutFromStream(Stream);
    Assert.IsTrue(FGrid.Grouping.Enabled); Assert.AreEqual(2, FGrid.Grouping.Fields.Count);
    Assert.AreEqual(23456, FGrid.Grouping.MaxRecords); Assert.IsFalse(FGrid.Grouping.ShowSubtotals);
    FGrid.RefreshGrouping; Assert.AreEqual(11, View.VisibleCount);
  finally Stream.Free end;
end;

procedure TVittixGroupingTests.EnabledDfmRoundTrip;
var Stream: TMemoryStream; CopyGrid: TVittixDBGrid;
begin
  Prepare(False); Enable; Stream := TMemoryStream.Create; CopyGrid := TVittixDBGrid.Create(nil);
  try
    Stream.WriteComponent(FGrid); Stream.Position := 0; Stream.ReadComponent(CopyGrid);
    Assert.IsTrue(CopyGrid.Grouping.Enabled);
    Assert.AreEqual('Region', CopyGrid.Grouping.Fields[0]);
    Assert.IsNotNull(CopyGrid.GroupingView);
    Assert.IsFalse(CopyGrid.GroupingView.Valid);
  finally CopyGrid.Free; Stream.Free end;
end;

procedure TVittixGroupingTests.InvalidLayoutGroupingPreservesView(CaseIndex: Integer);
const Values: array[0..3] of string = ('[]', '{"fields":["Region","region"]}',
  '{"enabled":true,"fields":[]}', '{"maxRecords":0,"fields":["Region"]}');
var Stream: TStringStream;
begin
  Prepare(False); Enable; Stream := TStringStream.Create('{"grouping":' + Values[CaseIndex] + '}', TEncoding.UTF8);
  try
    Assert.WillRaiseAny(procedure begin FGrid.Controller.LoadLayoutFromStream(Stream); end);
    Assert.IsTrue(View.Valid); Assert.AreEqual(17, View.VisibleCount);
    Assert.AreEqual('Region', FGrid.Grouping.Fields[0]);
  finally Stream.Free end;
end;

procedure TVittixGroupingTests.LegacyLayoutDisablesGrouping;
var Stream: TStringStream;
begin
  Prepare(False); Enable; Stream := TStringStream.Create('{"version":2,"columns":[]}', TEncoding.UTF8);
  try FGrid.Controller.LoadLayoutFromStream(Stream) finally Stream.Free end;
  Assert.IsFalse(FGrid.Grouping.Enabled); Assert.IsNull(View);
end;

procedure TVittixGroupingTests.GroupingBlocksNativeEditingKeys;
var Key: Char; Code: Word;
begin
  Prepare(False); Enable; Key := 'a'; TGridKeyAccess(FGrid).KeyPress(Key);
  Assert.AreEqual<Char>(#0, Key); Assert.AreEqual(dsBrowse, FData.State);
  Code := VK_F2; TGridKeyAccess(FGrid).KeyDown(Code, []);
  Assert.AreEqual<Word>(0, Code); Assert.AreEqual(dsBrowse, FData.State);
end;

procedure TVittixGroupingTests.GroupHeadersHandleKeyboard;
var Code: Word;
begin
  Prepare(False); Enable; View.Row := 1; Code := VK_RETURN;
  TGroupKeyAccess(View).KeyDown(Code, []);
  Assert.AreEqual<Word>(0, Code); Assert.AreEqual(9, View.VisibleCount);
  Code := VK_SPACE; TGroupKeyAccess(View).KeyDown(Code, []);
  Assert.AreEqual(17, View.VisibleCount);
end;

procedure TVittixGroupingTests.CustomDatasetRejected;
begin
  FData := TCustomGroupingData.Create(nil); FData.FieldDefs.Add('Region', ftString, 20);
  TClientDataSet(FData).CreateDataSet; FData.Append; FData.Fields[0].AsString := 'One'; FData.Post;
  FGrid := CreateHeadlessGrid(FData, FForm); FGrid.Grouping.Fields.Add('Region');
  Assert.WillRaise(procedure begin Enable; end, EVittixGroupingError);
  Assert.IsFalse(View.Valid); Assert.IsFalse(FData.ControlsDisabled);
end;


procedure TVittixGroupingTests.InvalidSummaryColumnRejected;
begin
  Prepare(False); Enable;
  Assert.WillRaise(procedure begin View.Summary(0, -1); end, EArgumentOutOfRangeException);
  Assert.WillRaise(procedure begin View.Summary(0, 999); end, EArgumentOutOfRangeException);
end;

procedure TVittixGroupingTests.ControllerRemovalKeepsGroupingSafe;
begin
  Prepare(False); Enable; FGrid.Controller.Free;
  FGrid.RefreshGrouping; Assert.IsTrue(View.Valid);
  Assert.AreEqual(Int64(80), Int64(View.Summary(8, 2).Value));
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixGroupingTests);
end.
