unit Vittix.Tests.Layout;

interface

uses
  Winapi.Windows, // first: later units (SysUtils.DeleteFile) must win name clashes
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  System.IniFiles,
  Datasnap.DBClient,
  Vcl.Forms,
  Vcl.StdCtrls,
  Vcl.Clipbrd,
  Vcl.Graphics,
  Vcl.DBGrids,
  DUnitX.TestFramework,
  Vittix.DBGrid,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Controller,
  Vittix.DBGrid.Clipboard,
  Vittix.DBGrid.ColumnChooser,
  Vittix.DBGrid.Filter.Popup,
  Vittix.DBGrid.FooterPanel,
  Vittix.DBGrid.Layout;

type
  [TestFixture]
  TVittixLayoutTests = class
  private
    FDataSet: TClientDataSet;
    FOwnerForm: TForm;
    FGrid: TVittixDBGrid;
    FController: TVittixDBGridController;
    FInfoChanges: Integer;
    FReportedFile: string;
    procedure SetupGrid;
    procedure CountInfoChange(Sender: TObject);
    procedure RecordAutoSaveError(Sender: TObject; const FileName: string;
      E: Exception);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure CaptureLayout_StoresColumnOrder;
    [Test]
    procedure CaptureLayout_StoresWidthAndVisibility;
    [Test]
    procedure ApplyLayout_RestoresColumnOrder;
    [Test]
    procedure ApplyLayout_RestoresWidthAndVisibility;
    [Test]
    procedure ApplyLayout_RestoresFooterCustomization;
    [Test]
    procedure ApplyLayout_RestoresFooterVisible;
    [Test]
    procedure ApplyLayout_RestoresGridDisplayOptions;
    [Test]
    procedure ApplyLayout_RestoresFooterText;
    [Test]
    procedure ApplyLayout_IgnoresMissingFields;
    [Test]
    procedure ApplyLayout_IgnoresUnknownSavedFields;
    [Test]
    procedure SaveLoadLayout_IsIdempotent;
    [Test]
    procedure LayoutWorksWithoutActiveDataset;
    [Test]
    procedure FooterCaptionHelperUsesReadableNames;
    [Test]
    procedure ChooserStateRoundTripsThroughIni;
    [Test]
    procedure ChooserStateRoundTripsSelectedIndex;
    [Test]
    procedure ChooserStateUsesConfiguredFileName;
    [Test]
    procedure ChooserStateUsesConfiguredRootPath;
    [Test]
    procedure LayoutStorageUsesConfiguredFileName;
    [Test]
    procedure GridSurfaceConfiguresAllPersistencePaths;
    [Test]
    procedure GridPersistenceRootPathFanOutsToHelpers;
    [Test]
    procedure ExplicitPersistenceFilesOverrideRootPath;
    [Test]
    procedure GridPersistenceFilesOverrideRootPathWhenSetAfterRoot;
    [Test]
    procedure GridPersistenceFileNamesFanOutToHelpers;
    [Test]
    procedure GridCanSaveAndLoadLayoutToExplicitFile;
    [Test]
    procedure SaveLayoutToFile_OverwritesExistingFile;
    [Test]
    procedure GridExplicitLayoutFileOverridesRootPath;
    [Test]
    procedure GridUsesRootPathForLayoutWhenNoExplicitFileIsSet;
    [Test]
    procedure FooterCanClearAggregationThroughPublicApi;
    [Test]
    procedure ChooserResetRestoresOriginalLayout;
    [Test]
    procedure ChooserRevertTransientChangesRestoresWidthsAndOrder;
    [Test]
    procedure FooterCanClearAllAggregationsThroughPublicApi;
    [Test]
    procedure FooterClearAllAggregationsIsNoOpWhenAlreadyEmpty;
    [Test]
    procedure FooterPopupReportsShortcutSummary;
    [Test]
    procedure FooterPopupReportsCaptionSummary;
    [Test]
    procedure FooterCanClearAggregationAtClientX;
    [Test]
    procedure FooterCanCopyAggregationAtClientX;
    [Test]
    procedure FooterCanCopyAllAggregations;
    [Test]
    procedure FooterCanCopyFooterSummary;
    [Test]
    procedure ChooserAllowReorderDisablesDragOverWhenFalse;
    [Test]
    procedure CellConditionMatcherSupportsTextAndNumericRules;
    [Test]
    procedure LayoutSerializerPersistsCellConditions;
    [Test]
    procedure ChooserCanAdjustColumnWidthThroughPublicApi;
    [Test]
    procedure ChooserFocusSearchBoxSelectsSearchEdit;
    [Test]
    procedure ChooserClampsToMinimumSizeOnResize;
    [Test]
    procedure ChooserSearchSummaryReflectsMatches;
    [Test]
    procedure ChooserResetAlsoClearsSearchText;
    [Test]
    procedure ChooserSearchMatchesAllTerms;
    [Test]
    procedure ChooserEscapeClearsSearchText;
    [Test]
    procedure ChooserMoveSelectedItemReordersColumns;
    [Test]
    procedure ChooserReportsShortcutSummary;
    [Test]
    procedure AutoLayout_IsOffByDefault;
    [Test]
    procedure AutoLayout_LoadsOnDataSetOpen;
    [Test]
    procedure AutoLayout_SavesOnDataSetClose;
    [Test]
    procedure AutoLayout_SavesOnGridDestroy;
    [Test]
    procedure AutoLayout_NoOverwriteWhenDestroyedBeforeOpen;
    [Test]
    procedure AutoLayout_SchemaVersionMismatchKeepsBaseline;
    [Test]
    procedure AutoLayout_DynamicColumnsPersistOnClose;
    [Test]
    procedure AutoLayout_ManualLoadFromTargetKeepsBaselineInSync;
    [Test]
    procedure AutoLayout_ColumnChangeSavesAfterDebounce;
    [Test]
    procedure AutoLayout_SaveErrorFiresEventAndDoesNotRaise;
    [Test]
    procedure ColumnInfoSetters_NotifyCollectionOnChange;
    [Test]
    procedure LayoutState_WidthsAreNormalizedAndLegacyFilesLoadRaw;
  end;

implementation

uses
  Data.DB,
  Vittix.DBGrid.Controller.Persistence,
  Vittix.Tests.TestData;

// Bare TVittixDBGrid instances start with no useful columns (no dataset means
// at most one anonymous default column). Tests that index Columns[] or search
// by field name populate the sample field names instead of binding a dataset.
procedure PopulateSampleColumns(AGrid: TVittixDBGrid);
const
  FieldNames: array [0..6] of string = (
    'ID', 'Name', 'Amount', 'Score', 'Notes', 'Created', 'IsActive');
var
  K: Integer;
begin
  for K := Low(FieldNames) to High(FieldNames) do
    AGrid.Columns.Add.FieldName := FieldNames[K];
end;

procedure TVittixLayoutTests.Setup;
begin
  FDataSet := CreateSampleDataSet;
  SetupGrid;
end;

procedure TVittixLayoutTests.TearDown;
begin
  FController.Free;
  FOwnerForm.Free;
  FDataSet.Free;
end;

procedure TVittixLayoutTests.SetupGrid;
begin
  FGrid := CreateHeadlessGrid(FDataSet, FOwnerForm);
  FController := FGrid.Controller;
end;

procedure TVittixLayoutTests.CaptureLayout_StoresColumnOrder;
var
  State: TVittixDBGridLayoutState;
begin
  // Move column 3 (Score) to the front: ID,Name,Amount,Score,... -> Score,ID,Name,Amount,...
  FGrid.Columns[3].Index := 0;

  State := TVittixDBGridLayoutState.Create;
  try
    FController.CaptureLayout(State);
    Assert.IsTrue(State.Columns.Count > 0);
    Assert.AreEqual('Score', State.Columns[0].FieldName);
    Assert.AreEqual('ID', State.Columns[1].FieldName);
  finally
    State.Free;
  end;
end;

procedure TVittixLayoutTests.CaptureLayout_StoresWidthAndVisibility;
var
  State: TVittixDBGridLayoutState;
begin
  FGrid.Columns[1].Width := 222;
  FGrid.Columns[2].Visible := False;

  State := TVittixDBGridLayoutState.Create;
  try
    FController.CaptureLayout(State);
    Assert.AreEqual(222, State.Columns[1].Width);
    Assert.IsFalse(State.Columns[2].Visible);
  finally
    State.Free;
  end;
end;

procedure TVittixLayoutTests.ApplyLayout_RestoresColumnOrder;
var
  State: TVittixDBGridLayoutState;
begin
  State := TVittixDBGridLayoutState.Create;
  try
    FController.CaptureLayout(State);
    FGrid.Columns[0].Index := 2;
    FGrid.Columns[2].Index := 0;
    FController.ApplyLayout(State);
    Assert.AreEqual(State.Columns[0].FieldName, FGrid.Columns[State.Columns[0].DisplayIndex].FieldName);
  finally
    State.Free;
  end;
end;

procedure TVittixLayoutTests.ApplyLayout_RestoresWidthAndVisibility;
var
  State: TVittixDBGridLayoutState;
begin
  State := TVittixDBGridLayoutState.Create;
  try
    FController.CaptureLayout(State);
    FGrid.Columns[1].Width := 50;
    FGrid.Columns[2].Visible := True;
    FController.ApplyLayout(State);
    Assert.AreEqual(State.Columns[1].Width, FGrid.Columns[1].Width);
    Assert.AreEqual(State.Columns[2].Visible, FGrid.Columns[2].Visible);
  finally
    State.Free;
  end;
end;

procedure TVittixLayoutTests.ApplyLayout_RestoresFooterCustomization;
var
  State: TVittixDBGridLayoutState;
begin
  State := TVittixDBGridLayoutState.Create;
  try
    FController.CaptureLayout(State);

    FController.ShowFooter := False;
    FGrid.ColumnInfoByColumn(FGrid.Columns[1]).AggregationType := vatCount;
    FGrid.ColumnInfoByColumn(FGrid.Columns[2]).AggregationType := vatMax;

    FController.ApplyLayout(State);

    Assert.IsTrue(FController.ShowFooter);
    Assert.AreEqual(vatNone, FGrid.ColumnInfoByColumn(FGrid.Columns[1]).AggregationType);
    Assert.AreEqual(vatNone, FGrid.ColumnInfoByColumn(FGrid.Columns[2]).AggregationType);
  finally
    State.Free;
  end;
end;

procedure TVittixLayoutTests.ApplyLayout_RestoresFooterVisible;
var
  State: TVittixDBGridLayoutState;
begin
  State := TVittixDBGridLayoutState.Create;
  try
    FController.CaptureLayout(State);
    FController.ShowFooter := False;
    FController.ApplyLayout(State);
    Assert.IsTrue(FController.ShowFooter);
  finally
    State.Free;
  end;
end;

procedure TVittixLayoutTests.ApplyLayout_RestoresGridDisplayOptions;
var
  State: TVittixDBGridLayoutState;
begin
  State := TVittixDBGridLayoutState.Create;
  try
    FController.CaptureLayout(State);

    FGrid.FooterVisible := False;
    FGrid.AlternatingRowColors := False;
    FGrid.AlternateRowColor := clYellow;

    FController.ApplyLayout(State);

    Assert.IsTrue(FGrid.FooterVisible);
    Assert.IsTrue(FGrid.AlternatingRowColors);
    Assert.AreEqual(State.AlternateRowColor, FGrid.AlternateRowColor);
  finally
    State.Free;
  end;
end;

procedure TVittixLayoutTests.ApplyLayout_RestoresFooterText;
var
  State: TVittixDBGridLayoutState;
begin
  State := TVittixDBGridLayoutState.Create;
  try
    FController.CaptureLayout(State);
    FGrid.ColumnInfoByColumn(FGrid.Columns[1]).FooterText := 'Total A';
    FGrid.ColumnInfoByColumn(FGrid.Columns[2]).FooterText := 'Total B';

    FController.ApplyLayout(State);

    Assert.AreEqual('', FGrid.ColumnInfoByColumn(FGrid.Columns[1]).FooterText);
    Assert.AreEqual('', FGrid.ColumnInfoByColumn(FGrid.Columns[2]).FooterText);
  finally
    State.Free;
  end;
end;

procedure TVittixLayoutTests.ApplyLayout_IgnoresMissingFields;
var
  State: TVittixDBGridLayoutState;
  Col: TVittixDBGridLayoutColumnState;
begin
  State := TVittixDBGridLayoutState.Create;
  try
    FController.CaptureLayout(State);
    Col.FieldName := 'MissingField';
    Col.DisplayIndex := 99;
    Col.Width := 123;
    Col.Visible := False;
    Col.SortOrder := vsoAsc;
    Col.SortIndex := 0;
    Col.AggregationType := vatSum;
    State.Columns.Add(Col);
    FController.ApplyLayout(State);

    // The unknown entry must be skipped without touching existing columns
    Assert.AreEqual(7, FGrid.Columns.Count);
    Assert.IsNull(FGrid.ColumnInfo.FindByFieldName('MissingField'));
    Assert.IsTrue(FGrid.Columns[0].Visible);
  finally
    State.Free;
  end;
end;

procedure TVittixLayoutTests.ApplyLayout_IgnoresUnknownSavedFields;
var
  State: TVittixDBGridLayoutState;
  Col: TVittixDBGridLayoutColumnState;
begin
  State := TVittixDBGridLayoutState.Create;
  try
    FController.CaptureLayout(State);
    Col.FieldName := 'GhostField';
    Col.DisplayIndex := 7;
    Col.Width := 88;
    Col.Visible := True;
    Col.SortOrder := vsoDesc;
    Col.SortIndex := 0;
    Col.AggregationType := vatMax;
    State.Columns.Add(Col);
    FController.ApplyLayout(State);

    Assert.AreEqual(7, FGrid.Columns.Count);
    Assert.IsNull(FGrid.ColumnInfo.FindByFieldName('GhostField'));
  finally
    State.Free;
  end;
end;

procedure TVittixLayoutTests.SaveLoadLayout_IsIdempotent;
var
  State1, State2: TVittixDBGridLayoutState;
  Stream: TMemoryStream;
  Storage: IVittixDBGridLayoutStorage;
  ColState: TVittixDBGridLayoutColumnState;
begin
  State1 := TVittixDBGridLayoutState.Create;
  State2 := nil;
  Stream := TMemoryStream.Create;
  Storage := TVittixDBGridLayoutJsonStorage.Create;
  try
    FController.CaptureLayout(State1);
    State1.FooterVisible := False;
    ColState := State1.Columns[1];
    ColState.AggregationType := vatSum;
    ColState.FooterText := 'Total A';
    State1.Columns[1] := ColState;
    ColState := State1.Columns[2];
    ColState.AggregationType := vatMax;
    ColState.FooterText := 'Total B';
    State1.Columns[2] := ColState;
    Storage.SaveToStream(State1, Stream);
    Stream.Position := 0;
    State2 := Storage.LoadFromStream(Stream);
    Assert.AreEqual(State1.Columns.Count, State2.Columns.Count);
    Assert.AreEqual(State1.FooterVisible, State2.FooterVisible);
    Assert.AreEqual(State1.AlternatingRowColors, State2.AlternatingRowColors);
    Assert.AreEqual(State1.AlternateRowColor, State2.AlternateRowColor);
    Assert.AreEqual(State1.Columns[1].AggregationType, State2.Columns[1].AggregationType);
    Assert.AreEqual(State1.Columns[2].AggregationType, State2.Columns[2].AggregationType);
    Assert.AreEqual(State1.Columns[1].FooterText, State2.Columns[1].FooterText);
    Assert.AreEqual(State1.Columns[2].FooterText, State2.Columns[2].FooterText);
  finally
    State2.Free;
    Stream.Free;
    State1.Free;
  end;
end;

procedure TVittixLayoutTests.LayoutWorksWithoutActiveDataset;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Controller: TVittixDBGridController;
  State: TVittixDBGridLayoutState;
begin
  OwnerForm := TForm.CreateNew(nil);
  State := TVittixDBGridLayoutState.Create;
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.Parent := OwnerForm;
      Controller := Grid.Controller;
      Controller.CaptureLayout(State);
      Controller.ApplyLayout(State);
      Assert.IsNotNull(Controller);
    finally
      OwnerForm.Free;
    end;
  finally
    State.Free;
  end;
end;

procedure TVittixLayoutTests.FooterCaptionHelperUsesReadableNames;
begin
  Assert.AreEqual('Clear aggregation', TVittixDBGridFooterPanel.AggregationCaption(vatNone));
  Assert.AreEqual('Average', TVittixDBGridFooterPanel.AggregationCaption(vatAvg));
  Assert.AreEqual('Maximum', TVittixDBGridFooterPanel.AggregationCaption(vatMax));
end;

procedure TVittixLayoutTests.ChooserStateRoundTripsThroughIni;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Chooser: TVittixDBGridColumnChooserForm;
  TempFile: string;
  Ini: TIniFile;
begin
  TempFile := TPath.Combine(TPath.GetTempPath, 'VittixDBGridChooser.test.ini');
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.Parent := OwnerForm;
      TVittixDBGridColumnChooserForm.StateFileName := TempFile;
      Chooser := TVittixDBGridColumnChooserForm.CreateChooser(OwnerForm, Grid);
      try
        Chooser.Left := 123;
        Chooser.Top := 234;
        Chooser.Width := 345;
        Chooser.Height := 456;
        Chooser.SearchText := 'Amount';
        Chooser.AllowReorder := False;
        Chooser.SaveDialogState;
        Chooser.Left := 1;
        Chooser.Top := 2;
        Chooser.Width := 3;
        Chooser.Height := 4;
        Chooser.SearchText := '';
        Chooser.AllowReorder := True;
        Chooser.LoadDialogState;
        Assert.AreEqual(123, Chooser.Left);
        Assert.AreEqual(234, Chooser.Top);
        Assert.AreEqual(345, Chooser.Width);
        Assert.AreEqual(456, Chooser.Height);
        Assert.AreEqual('Amount', Chooser.SearchText);
        Assert.IsFalse(Chooser.AllowReorder);
      finally
        Chooser.Free;
      end;

      Ini := TIniFile.Create(TempFile);
      try
        Assert.AreEqual('Amount', Ini.ReadString('Chooser', 'SearchText', ''));
        Assert.IsFalse(Ini.ReadBool('Chooser', 'AllowReorder', True));
      finally
        Ini.Free;
      end;
    finally
      TVittixDBGridColumnChooserForm.StateFileName := '';
      OwnerForm.Free;
    end;
  finally
    if FileExists(TempFile) then
      DeleteFile(TempFile);
  end;
end;

procedure TVittixLayoutTests.ChooserStateRoundTripsSelectedIndex;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Chooser: TVittixDBGridColumnChooserForm;
  TempFile: string;
  Ini: TIniFile;
begin
  TempFile := TPath.Combine(TPath.GetTempPath, 'VittixDBGridChooser.selected.test.ini');
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.Parent := OwnerForm;
      PopulateSampleColumns(Grid);
      TVittixDBGridColumnChooserForm.StateFileName := TempFile;
      Chooser := TVittixDBGridColumnChooserForm.CreateChooser(OwnerForm, Grid);
      try
        Chooser.SelectColumnIndex(1);
        Chooser.SaveDialogState;
      finally
        Chooser.Free;
      end;

      Ini := TIniFile.Create(TempFile);
      try
        Assert.AreEqual(1, Ini.ReadInteger('Chooser', 'SelectedIndex', -1));
      finally
        Ini.Free;
      end;
    finally
      TVittixDBGridColumnChooserForm.StateFileName := '';
      Grid.Free;
      OwnerForm.Free;
    end;
  finally
    if FileExists(TempFile) then
      DeleteFile(TempFile);
  end;
end;

procedure TVittixLayoutTests.ChooserStateUsesConfiguredFileName;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Chooser: TVittixDBGridColumnChooserForm;
  TempFile: string;
begin
  TempFile := TPath.Combine(TPath.GetTempPath, 'VittixDBGridChooser.test.ini');
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.Parent := OwnerForm;
      Grid.ChooserStateFileName := TempFile;
      Chooser := TVittixDBGridColumnChooserForm.CreateChooser(OwnerForm, Grid);
      try
        Chooser.Left := 77;
        Chooser.Top := 88;
        Chooser.SaveDialogState;
      finally
        Chooser.Free;
      end;

      Assert.IsTrue(FileExists(TempFile));
    finally
      OwnerForm.Free;
    end;
  finally
    if FileExists(TempFile) then
      DeleteFile(TempFile);
  end;
end;

procedure TVittixLayoutTests.ChooserStateUsesConfiguredRootPath;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Chooser: TVittixDBGridColumnChooserForm;
  RootPath: string;
  PersistedFile: string;
begin
  RootPath := TPath.Combine(TPath.GetTempPath, 'VittixDBGridChooserRoot.test');
  PersistedFile := TPath.Combine(RootPath, 'chooser.ini');
  ForceDirectories(RootPath);
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.Parent := OwnerForm;
      Grid.PersistenceRootPath := RootPath;
      Chooser := TVittixDBGridColumnChooserForm.CreateChooser(OwnerForm, Grid);
      try
        Chooser.Left := 77;
        Chooser.Top := 88;
        Chooser.SaveDialogState;
      finally
        Chooser.Free;
      end;

      Assert.IsTrue(FileExists(PersistedFile));
    finally
      OwnerForm.Free;
    end;
  finally
    if FileExists(PersistedFile) then
      DeleteFile(PersistedFile);
    if TDirectory.Exists(RootPath) then
      TDirectory.Delete(RootPath, True);
  end;
end;

procedure TVittixLayoutTests.LayoutStorageUsesConfiguredFileName;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  TempFile: string;
  State: TVittixDBGridLayoutState;
  Loaded: TVittixDBGridLayoutState;
begin
  TempFile := TPath.Combine(TPath.GetTempPath, 'VittixGridLayout.test.json');
  OwnerForm := TForm.CreateNew(nil);
  Grid := TVittixDBGrid.Create(OwnerForm);
  State := TVittixDBGridLayoutState.Create;
  Loaded := nil;
  try
    Grid.LayoutStorageFileName := TempFile;
    Grid.Controller.CaptureLayout(State);
    // Controller-level save falls back to the configured LayoutStorageFileName
    Grid.Controller.SaveLayoutToFile;
    Assert.IsTrue(FileExists(TempFile));

    Loaded := TVittixDBGridLayoutJsonStorage.LoadFromFile(TempFile);
    Assert.IsNotNull(Loaded);
    Assert.AreEqual(State.Columns.Count, Loaded.Columns.Count);
  finally
    Loaded.Free;
    State.Free;
    Grid.Free;
    OwnerForm.Free;
    if FileExists(TempFile) then
      DeleteFile(TempFile);
  end;
end;

procedure TVittixLayoutTests.GridSurfaceConfiguresAllPersistencePaths;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.LayoutStorageFileName := 'C:\temp\layout.json';
      Grid.ChooserStateFileName := 'C:\temp\chooser.ini';
      Grid.FilterHistoryFileName := 'C:\temp\filter.ini';

      Assert.AreEqual('C:\temp\layout.json', Grid.LayoutStorageFileName);
      Assert.AreEqual('C:\temp\chooser.ini', Grid.ChooserStateFileName);
      Assert.AreEqual('C:\temp\filter.ini', Grid.FilterHistoryFileName);
    finally
      OwnerForm.Free;
    end;
  finally
  end;
end;

procedure TVittixLayoutTests.GridPersistenceRootPathFanOutsToHelpers;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.PersistenceRootPath := 'C:\temp\vittix';

      Assert.AreEqual('C:\temp\vittix', Grid.PersistenceRootPath);
    finally
      OwnerForm.Free;
    end;
  finally
  end;
end;

procedure TVittixLayoutTests.GridPersistenceFileNamesFanOutToHelpers;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  OriginalChooserStateFileName: string;
  OriginalFilterHistoryFileName: string;
begin
  OwnerForm := TForm.CreateNew(nil);
  OriginalChooserStateFileName := TVittixDBGridColumnChooserForm.StateFileName;
  OriginalFilterHistoryFileName := TVittixDBGridFilterPopup.HistoryFileName;
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.ChooserStateFileName := 'C:\temp\chooser.ini';
      Grid.FilterHistoryFileName := 'C:\temp\filter.ini';

      // Per-grid settings are passed to the dialogs directly when they open;
      // they must NOT overwrite the process-wide fallbacks, or two grids on
      // one form would corrupt each other's persistence targets.
      Assert.AreEqual(OriginalChooserStateFileName, TVittixDBGridColumnChooserForm.StateFileName);
      Assert.AreEqual(OriginalFilterHistoryFileName, TVittixDBGridFilterPopup.HistoryFileName);
      Assert.AreEqual('C:\temp\chooser.ini', Grid.ChooserStateFileName);
      Assert.AreEqual('C:\temp\filter.ini', Grid.FilterHistoryFileName);
    finally
      Grid.Free;
      OwnerForm.Free;
    end;
  finally
    TVittixDBGridColumnChooserForm.StateFileName := OriginalChooserStateFileName;
    TVittixDBGridFilterPopup.HistoryFileName := OriginalFilterHistoryFileName;
  end;
end;

procedure TVittixLayoutTests.ExplicitPersistenceFilesOverrideRootPath;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.PersistenceRootPath := 'C:\temp\vittix-root';
      Grid.LayoutStorageFileName := 'C:\temp\layout.json';
      Grid.ChooserStateFileName := 'C:\temp\chooser.ini';
      Grid.FilterHistoryFileName := 'C:\temp\filter.ini';

      Assert.AreEqual('C:\temp\layout.json', Grid.LayoutStorageFileName);
      Assert.AreEqual('C:\temp\chooser.ini', Grid.ChooserStateFileName);
      Assert.AreEqual('C:\temp\filter.ini', Grid.FilterHistoryFileName);
    finally
      Grid.Free;
      OwnerForm.Free;
    end;
  finally
  end;
end;

procedure TVittixLayoutTests.GridPersistenceFilesOverrideRootPathWhenSetAfterRoot;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.PersistenceRootPath := 'C:\temp\vittix-root';
      Grid.LayoutStorageFileName := 'C:\temp\layout.json';
      Grid.ChooserStateFileName := 'C:\temp\chooser.ini';
      Grid.FilterHistoryFileName := 'C:\temp\filter.ini';

      Assert.AreEqual('C:\temp\layout.json', Grid.LayoutStorageFileName);
      Assert.AreEqual('C:\temp\chooser.ini', Grid.ChooserStateFileName);
      Assert.AreEqual('C:\temp\filter.ini', Grid.FilterHistoryFileName);
    finally
      OwnerForm.Free;
    end;
  finally
  end;
end;

procedure TVittixLayoutTests.GridCanSaveAndLoadLayoutToExplicitFile;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  TempFile: string;
begin
  TempFile := TPath.Combine(TPath.GetTempPath, 'VittixDBGridLayout.explicit.json');
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      PopulateSampleColumns(Grid);
      Grid.LayoutStorageFileName := TempFile;
      Grid.Columns[0].Width := 180;
      Grid.Controller.SaveLayoutToFile;

      Grid.Columns[0].Width := 50;
      Grid.Controller.LoadLayoutFromFile;

      Assert.AreEqual(180, Grid.Columns[0].Width);
      Assert.IsTrue(FileExists(TempFile));
    finally
      Grid.Free;
      OwnerForm.Free;
    end;
  finally
    if FileExists(TempFile) then
      DeleteFile(TempFile);
  end;
end;

procedure TVittixLayoutTests.SaveLayoutToFile_OverwritesExistingFile;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  TempFile: string;
begin
  TempFile := TPath.Combine(TPath.GetTempPath, 'VittixDBGridLayout.overwrite.json');
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      PopulateSampleColumns(Grid);
      Grid.LayoutStorageFileName := TempFile;

      Grid.Columns[0].Width := 180;
      Grid.Controller.SaveLayoutToFile;
      Assert.IsTrue(FileExists(TempFile));

      // The second save replaces an existing file (the replace path) and
      // must leave a complete, loadable file behind — a crash mid-write
      // used to be able to corrupt the saved layout.
      Grid.Columns[0].Width := 90;
      Grid.Controller.SaveLayoutToFile;

      Grid.Columns[0].Width := 50;
      Grid.Controller.LoadLayoutFromFile;
      Assert.AreEqual(90, Grid.Columns[0].Width);
    finally
      Grid.Free;
      OwnerForm.Free;
    end;
  finally
    if FileExists(TempFile) then
      DeleteFile(TempFile);
  end;
end;

procedure TVittixLayoutTests.GridExplicitLayoutFileOverridesRootPath;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  RootPath: string;
  ExplicitFile: string;
  RootFile: string;
begin
  RootPath := TPath.Combine(TPath.GetTempPath, 'VittixDBGridLayoutRoot.test');
  ExplicitFile := TPath.Combine(TPath.GetTempPath, 'VittixDBGridLayoutExplicit.test.json');
  RootFile := TPath.Combine(RootPath, 'layout.json');
  ForceDirectories(RootPath);
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      PopulateSampleColumns(Grid);
      Grid.PersistenceRootPath := RootPath;
      Grid.LayoutStorageFileName := ExplicitFile;
      Grid.Columns[0].Width := 190;
      Grid.Controller.SaveLayoutToFile;
      Assert.IsTrue(FileExists(ExplicitFile));
      Assert.IsFalse(FileExists(RootFile));

      Grid.Columns[0].Width := 50;
      Grid.Controller.LoadLayoutFromFile;
      Assert.AreEqual(190, Grid.Columns[0].Width);
    finally
      Grid.Free;
      OwnerForm.Free;
    end;
  finally
    if FileExists(ExplicitFile) then
      DeleteFile(ExplicitFile);
    if FileExists(RootFile) then
      DeleteFile(RootFile);
    if TDirectory.Exists(RootPath) then
      TDirectory.Delete(RootPath, True);
  end;
end;

procedure TVittixLayoutTests.GridUsesRootPathForLayoutWhenNoExplicitFileIsSet;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  RootPath: string;
  RootFile: string;
begin
  RootPath := TPath.Combine(TPath.GetTempPath, 'VittixDBGridLayoutRoot.fallback.test');
  RootFile := TPath.Combine(RootPath, 'layout.json');
  ForceDirectories(RootPath);
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      PopulateSampleColumns(Grid);
      Grid.PersistenceRootPath := RootPath;
      Grid.Columns[0].Width := 210;
      Grid.Controller.SaveLayoutToFile;
      Assert.IsTrue(FileExists(RootFile));

      Grid.Columns[0].Width := 60;
      Grid.Controller.LoadLayoutFromFile;
      Assert.AreEqual(210, Grid.Columns[0].Width);
    finally
      Grid.Free;
      OwnerForm.Free;
    end;
  finally
    if FileExists(RootFile) then
      DeleteFile(RootFile);
    if TDirectory.Exists(RootPath) then
      TDirectory.Delete(RootPath, True);
  end;
end;

procedure TVittixLayoutTests.FooterCanClearAggregationThroughPublicApi;
var
  Footer: TVittixDBGridFooterPanel;
  Column: TColumn;
begin
  Footer := TVittixDBGridFooterPanel.Create(FOwnerForm);
  try
    Footer.Attach(FGrid, nil);
    Column := FGrid.Columns[1];
    FGrid.ColumnInfoByColumn(Column).AggregationType := vatSum;

    Footer.ClearAggregationForColumn(Column);

    Assert.AreEqual(vatNone, FGrid.ColumnInfoByColumn(Column).AggregationType);
  finally
    Footer.Free;
  end;
end;

procedure TVittixLayoutTests.ChooserResetRestoresOriginalLayout;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Chooser: TVittixDBGridColumnChooserForm;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.Parent := OwnerForm;
      PopulateSampleColumns(Grid);
      // Widths are the pre-chooser state: set them BEFORE the chooser opens
      // so its snapshot contains them and ResetLayout restores them.
      Grid.Columns[1].Width := 100;
      Grid.Columns[2].Width := 180;
      Chooser := TVittixDBGridColumnChooserForm.CreateChooser(OwnerForm, Grid);
      try
        Grid.Columns[0].Index := 2;
        Grid.Columns[1].Visible := False;
        Chooser.ResetLayout;

        Assert.AreEqual(0, Grid.Columns[0].Index);
        Assert.IsTrue(Grid.Columns[1].Visible);
        Assert.IsTrue(Grid.Columns[2].Visible);
        Assert.AreEqual(100, Grid.Columns[1].Width);
        Assert.AreEqual(180, Grid.Columns[2].Width);
      finally
        Chooser.Free;
      end;
    finally
      Grid.Free;
      OwnerForm.Free;
    end;
  finally
  end;
end;

procedure TVittixLayoutTests.ChooserRevertTransientChangesRestoresWidthsAndOrder;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Chooser: TVittixDBGridColumnChooserForm;
  First: string;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.Parent := OwnerForm;
      PopulateSampleColumns(Grid);
      // Widths are the pre-chooser state captured by the snapshot
      Grid.Columns[1].Width := 140;
      Grid.Columns[2].Width := 160;
      Chooser := TVittixDBGridColumnChooserForm.CreateChooser(OwnerForm, Grid);
      try
        First := Grid.Columns[0].FieldName;
        Grid.Columns[0].Index := 2;

        Chooser.RevertTransientChanges;

        Assert.AreEqual(First, Grid.Columns[0].FieldName);
        Assert.AreEqual(140, Grid.Columns[1].Width);
        Assert.AreEqual(160, Grid.Columns[2].Width);
      finally
        Chooser.Free;
      end;
    finally
      Grid.Free;
      OwnerForm.Free;
    end;
  finally
  end;
end;

procedure TVittixLayoutTests.FooterCanClearAllAggregationsThroughPublicApi;
var
  Footer: TVittixDBGridFooterPanel;
begin
  Footer := TVittixDBGridFooterPanel.Create(FOwnerForm);
  try
    Footer.Attach(FGrid, nil);
    FGrid.ColumnInfoByColumn(FGrid.Columns[1]).AggregationType := vatSum;
    FGrid.ColumnInfoByColumn(FGrid.Columns[2]).AggregationType := vatMax;

    Footer.ClearAllAggregations;

    Assert.AreEqual(vatNone, FGrid.ColumnInfoByColumn(FGrid.Columns[1]).AggregationType);
    Assert.AreEqual(vatNone, FGrid.ColumnInfoByColumn(FGrid.Columns[2]).AggregationType);
  finally
    Footer.Free;
  end;
end;

procedure TVittixLayoutTests.FooterClearAllAggregationsIsNoOpWhenAlreadyEmpty;
var
  Footer: TVittixDBGridFooterPanel;
begin
  Footer := TVittixDBGridFooterPanel.Create(FOwnerForm);
  try
    Footer.Attach(FGrid, nil);
    Footer.ClearAllAggregations;
    Assert.AreEqual(vatNone, FGrid.ColumnInfoByColumn(FGrid.Columns[1]).AggregationType);
    Assert.AreEqual(vatNone, FGrid.ColumnInfoByColumn(FGrid.Columns[2]).AggregationType);
  finally
    Footer.Free;
  end;
end;

procedure TVittixLayoutTests.FooterPopupReportsShortcutSummary;
var
  Footer: TVittixDBGridFooterPanel;
begin
  Footer := TVittixDBGridFooterPanel.Create(FOwnerForm);
  try
    Assert.AreEqual(
      'Clear aggregation=Del;Clear all aggregations=Ctrl+Del;Copy aggregation=Ctrl+C;Copy all aggregations=Ctrl+Shift+C;Copy footer summary=Ctrl+Shift+F',
      Footer.GetPopupShortcutSummaryText
    );
  finally
    Footer.Free;
  end;
end;

procedure TVittixLayoutTests.FooterPopupReportsCaptionSummary;
var
  Footer: TVittixDBGridFooterPanel;
begin
  Footer := TVittixDBGridFooterPanel.Create(FOwnerForm);
  try
    Assert.AreEqual(
      '&Clear aggregation|Clear &all aggregations|&Copy aggregation|Copy &all aggregations|Copy footer &summary|-|Count|Sum|Average|Minimum|Maximum',
      Footer.GetPopupCaptionSummaryText
    );
  finally
    Footer.Free;
  end;
end;

procedure TVittixLayoutTests.FooterCanCopyAggregationAtClientX;
var
  Footer: TVittixDBGridFooterPanel;
begin
  Footer := TVittixDBGridFooterPanel.Create(FOwnerForm);
  try
    Footer.Attach(FGrid, nil);
    FGrid.ColumnInfoByColumn(FGrid.Columns[1]).FooterText := 'Sum: 42';
    VittixSetClipboardText('');
    Footer.CopyAggregationForColumn(FGrid.Columns[1]);
    Assert.AreEqual('Sum: 42', VittixGetClipboardText);
  finally
    Footer.Free;
  end;
end;

procedure TVittixLayoutTests.FooterCanCopyAllAggregations;
var
  Footer: TVittixDBGridFooterPanel;
begin
  Footer := TVittixDBGridFooterPanel.Create(FOwnerForm);
  try
    Footer.Attach(FGrid, nil);
    FGrid.ColumnInfoByColumn(FGrid.Columns[1]).FooterText := 'Sum: 42';
    FGrid.ColumnInfoByColumn(FGrid.Columns[2]).FooterText := 'Avg: 5';
    VittixSetClipboardText('');
    Footer.CopyAllAggregations;
    Assert.IsTrue(VittixGetClipboardText.Contains('Name: Sum: 42'));
    Assert.IsTrue(VittixGetClipboardText.Contains('Amount: Avg: 5'));
  finally
    Footer.Free;
  end;
end;

procedure TVittixLayoutTests.FooterCanCopyFooterSummary;
var
  Footer: TVittixDBGridFooterPanel;
begin
  Footer := TVittixDBGridFooterPanel.Create(FOwnerForm);
  try
    Footer.Attach(FGrid, nil);
    FGrid.ColumnInfoByColumn(FGrid.Columns[1]).FooterText := 'Sum: 42';
    FGrid.ColumnInfoByColumn(FGrid.Columns[2]).FooterText := 'Avg: 5';
    VittixSetClipboardText('');
    Footer.CopyFooterSummary;
    Assert.IsTrue(VittixGetClipboardText.Contains('Sum: 42'#9'Avg: 5'));
  finally
    Footer.Free;
  end;
end;

procedure TVittixLayoutTests.FooterCanClearAggregationAtClientX;
var
  Footer: TVittixDBGridFooterPanel;
begin
  Footer := TVittixDBGridFooterPanel.Create(FOwnerForm);
  try
    Footer.Attach(FGrid, nil);
    FGrid.ColumnInfoByColumn(FGrid.Columns[1]).AggregationType := vatSum;
    // X inside column 1 (Name): indicator (~11px) + column 0 width (100px)
    Footer.ClearAggregationAtClientX(150);
    Assert.AreEqual(vatNone, FGrid.ColumnInfoByColumn(FGrid.Columns[1]).AggregationType);
  finally
    Footer.Free;
  end;
end;

procedure TVittixLayoutTests.ChooserAllowReorderDisablesDragOverWhenFalse;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Chooser: TVittixDBGridColumnChooserForm;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.Parent := OwnerForm;
      Chooser := TVittixDBGridColumnChooserForm.CreateChooser(OwnerForm, Grid);
      try
        Chooser.AllowReorder := False;
        Assert.IsFalse(Chooser.CanReorderColumns);
      finally
        Chooser.Free;
      end;
    finally
      Grid.Free;
      OwnerForm.Free;
    end;
  finally
  end;
end;

procedure TVittixLayoutTests.CellConditionMatcherSupportsTextAndNumericRules;
var
  Cond: TVittixDBGridCellCondition;
begin
  Cond := TVittixDBGridCellCondition.Create(nil);
  try
    Cond.Enabled := True;
    Cond.OperatorKind := vccoContains;
    Cond.Value := 'pha';
    Assert.IsTrue(Cond.Matches('Alpha'));

    Cond.OperatorKind := vccoGreaterOrEqual;
    Cond.Value := '100';
    Assert.IsTrue(Cond.Matches('120'));
    Assert.IsFalse(Cond.Matches('90'));
  finally
    Cond.Free;
  end;
end;

procedure TVittixLayoutTests.LayoutSerializerPersistsCellConditions;
var
  State1, State2: TVittixDBGridLayoutState;
  Storage: IVittixDBGridLayoutStorage;
  Stream: TMemoryStream;
  Col: TVittixDBGridLayoutColumnState;
begin
  State1 := TVittixDBGridLayoutState.Create;
  State2 := nil;
  Stream := TMemoryStream.Create;
  Storage := TVittixDBGridLayoutJsonStorage.Create;
  try
    FController.CaptureLayout(State1);
    Col := State1.Columns[1];
    Col.CellConditionsJson := '[{"fieldName":"Amount","enabled":true,"operatorKind":5,"value":"100","backgroundColor":16777215,"fontColor":0}]';
    State1.Columns[1] := Col;

    Storage.SaveToStream(State1, Stream);
    Stream.Position := 0;
    State2 := Storage.LoadFromStream(Stream);

    Assert.AreEqual(Col.CellConditionsJson, State2.Columns[1].CellConditionsJson);
  finally
    State2.Free;
    Stream.Free;
    State1.Free;
  end;
end;

procedure TVittixLayoutTests.ChooserCanAdjustColumnWidthThroughPublicApi;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Chooser: TVittixDBGridColumnChooserForm;
  Column: TColumn;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.Parent := OwnerForm;
      PopulateSampleColumns(Grid);
      Chooser := TVittixDBGridColumnChooserForm.CreateChooser(OwnerForm, Grid);
      try
        Column := Grid.Columns[1];
        Column.Width := 100;
        Chooser.SelectColumnIndex(1);
        Chooser.IncreaseSelectedColumnWidth;
        Assert.IsTrue(Column.Width > 100);
        Chooser.SelectColumnIndex(1);
        Chooser.AdjustSelectedColumnWidth(-16);
        Chooser.DecreaseSelectedColumnWidth;
        Assert.IsTrue(Column.Width <= 116);
      finally
        Chooser.Free;
      end;
    finally
      Grid.Free;
      OwnerForm.Free;
    end;
  finally
  end;
end;

procedure TVittixLayoutTests.ChooserFocusSearchBoxSelectsSearchEdit;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Chooser: TVittixDBGridColumnChooserForm;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.Parent := OwnerForm;
      Chooser := TVittixDBGridColumnChooserForm.CreateChooser(OwnerForm, Grid);
      try
        OwnerForm.Show;
        Chooser.Show;
        Application.ProcessMessages;
        Chooser.SearchText := 'abc';
        Chooser.FocusSearchBox;
        Assert.IsTrue(Assigned(Chooser.ActiveControl));
        Assert.AreEqual('abc', Chooser.SearchText);
        Assert.IsTrue(Chooser.ActiveControl is TEdit);
        Assert.IsTrue(Chooser.ActiveControl.Focused);
        Assert.AreEqual('abc', TEdit(Chooser.ActiveControl).SelText);
      finally
        Chooser.Free;
      end;
    finally
      Grid.Free;
      OwnerForm.Free;
    end;
  finally
  end;
end;

procedure TVittixLayoutTests.ChooserClampsToMinimumSizeOnResize;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Chooser: TVittixDBGridColumnChooserForm;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.Parent := OwnerForm;
      Chooser := TVittixDBGridColumnChooserForm.CreateChooser(OwnerForm, Grid);
      try
        Chooser.Width := 10;
        Chooser.Height := 10;
        Chooser.SetBounds(Chooser.Left, Chooser.Top, 10, 10);
        Assert.IsTrue(Chooser.Width >= 250);
        Assert.IsTrue(Chooser.Height >= 300);
      finally
        Chooser.Free;
      end;
    finally
      Grid.Free;
      OwnerForm.Free;
    end;
  finally
  end;
end;

procedure TVittixLayoutTests.ChooserSearchSummaryReflectsMatches;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Chooser: TVittixDBGridColumnChooserForm;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.Parent := OwnerForm;
      PopulateSampleColumns(Grid);
      Chooser := TVittixDBGridColumnChooserForm.CreateChooser(OwnerForm, Grid);
      try
        Chooser.SearchText := 'am';
        // 'am' matches both Name and Amount
        Assert.AreEqual('2 matches', Chooser.SearchSummaryText);
      finally
        Chooser.Free;
      end;
    finally
      Grid.Free;
      OwnerForm.Free;
    end;
  finally
  end;
end;

procedure TVittixLayoutTests.ChooserResetAlsoClearsSearchText;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Chooser: TVittixDBGridColumnChooserForm;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.Parent := OwnerForm;
      Chooser := TVittixDBGridColumnChooserForm.CreateChooser(OwnerForm, Grid);
      try
        Chooser.SearchText := 'Amount';
        Assert.AreEqual('Amount', Chooser.SearchText);
        Chooser.ResetLayout;
        Assert.AreEqual('', Chooser.SearchText);
      finally
        Chooser.Free;
      end;
    finally
      Grid.Free;
      OwnerForm.Free;
    end;
  finally
  end;
end;

procedure TVittixLayoutTests.ChooserSearchMatchesAllTerms;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Chooser: TVittixDBGridColumnChooserForm;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.Parent := OwnerForm;
      PopulateSampleColumns(Grid);
      Chooser := TVittixDBGridColumnChooserForm.CreateChooser(OwnerForm, Grid);
      try
        Chooser.SearchText := 'am';
        // 'am' matches both Name and Amount
        Assert.AreEqual('2 matches', Chooser.SearchSummaryText);
        Chooser.SearchText := 'am um';
        Assert.AreEqual('0 matches', Chooser.SearchSummaryText);
      finally
        Chooser.Free;
      end;
    finally
      Grid.Free;
      OwnerForm.Free;
    end;
  finally
  end;
end;

procedure TVittixLayoutTests.ChooserEscapeClearsSearchText;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Chooser: TVittixDBGridColumnChooserForm;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.Parent := OwnerForm;
      Chooser := TVittixDBGridColumnChooserForm.CreateChooser(OwnerForm, Grid);
      try
        Chooser.SearchText := 'Amount';
        Chooser.ClearSearchText;
        Assert.AreEqual('', Chooser.SearchText);
      finally
        Chooser.Free;
      end;
    finally
      Grid.Free;
      OwnerForm.Free;
    end;
  finally
  end;
end;

procedure TVittixLayoutTests.ChooserMoveSelectedItemReordersColumns;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
    MovedCol: TColumn;
  Chooser: TVittixDBGridColumnChooserForm;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.Parent := OwnerForm;
      PopulateSampleColumns(Grid);
      Chooser := TVittixDBGridColumnChooserForm.CreateChooser(OwnerForm, Grid);
      try
        MovedCol := Grid.Columns[1];
        Chooser.SelectColumnIndex(1);
        Chooser.MoveSelectedItem(1);
        Assert.AreEqual(2, MovedCol.Index);
      finally
        Chooser.Free;
      end;
    finally
      Grid.Free;
      OwnerForm.Free;
    end;
  finally
  end;
end;

procedure TVittixLayoutTests.ChooserReportsShortcutSummary;
var
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Chooser: TVittixDBGridColumnChooserForm;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    Grid := TVittixDBGrid.Create(OwnerForm);
    try
      Grid.Parent := OwnerForm;
      Chooser := TVittixDBGridColumnChooserForm.CreateChooser(OwnerForm, Grid);
      try
        Assert.AreEqual(
          'Ctrl+A=Select All;Ctrl+N=Select None;Ctrl+R=Reset Layout;Ctrl+Plus=Increase Width;Ctrl+Minus=Decrease Width;Ctrl+F=Search;Ctrl+Up=Move Up;Ctrl+Down=Move Down;Esc=Clear Search',
          Chooser.ShortcutSummaryText
        );
      finally
        Chooser.Free;
      end;
    finally
      Grid.Free;
      OwnerForm.Free;
    end;
  finally
  end;
end;


{ ---- Automatic runtime layout persistence ---- }

function AutoNewDataSet: TClientDataSet;
begin
  // Field definitions only: the dataset stays closed until AutoOpen. A
  // providerless TClientDataSet cannot be re-opened after Close, so every
  // scenario uses its own instance.
  Result := TClientDataSet.Create(nil);
  Result.FieldDefs.Add('ID', ftInteger);
  Result.FieldDefs.Add('Name', ftString, 50);
  Result.FieldDefs.Add('Score', ftFloat);
end;

procedure AutoOpen(ADataSet: TClientDataSet);
begin
  ADataSet.CreateDataSet;
  ADataSet.Append;
  ADataSet.FieldByName('ID').AsInteger := 1;
  ADataSet.FieldByName('Name').AsString := 'Alpha';
  ADataSet.FieldByName('Score').AsFloat := 1.5;
  ADataSet.Post;
end;

function AutoMakeGrid(ADataSet: TClientDataSet; const AFile: string;
  ASchemaVersion: Integer; AExplicitColumns: Boolean;
  out AForm: TForm): TVittixDBGrid;
var
  Source: TDataSource;
  I: Integer;
begin
  AForm := TForm.CreateNew(nil);
  Source := TDataSource.Create(AForm);
  Source.DataSet := ADataSet;
  Result := TVittixDBGrid.Create(AForm);
  Result.Parent := AForm;
  Result.DataSource := Source;
  if AExplicitColumns then
    for I := 0 to ADataSet.FieldDefs.Count - 1 do
      with Result.Columns.Add do
      begin
        FieldName := ADataSet.FieldDefs[I].Name;
        Width := 100;
      end;
  Result.LayoutStorageFileName := AFile;
  Result.LayoutSchemaVersion := ASchemaVersion;
  Result.AutoSaveLayout := True;
end;

function AutoTempFile: string;
begin
  Result := TPath.Combine(TPath.GetTempPath,
    'vx-auto-' + TGUID.NewGuid.ToString + '.json');
end;

// Width stored for AField in the layout file, or -1 when absent.
function AutoStoredWidth(const AFile, AField: string): Integer;
var
  State: TVittixDBGridLayoutState;
  I: Integer;
begin
  Result := -1;
  State := TVittixDBGridLayoutJsonStorage.LoadFromFile(AFile);
  if State = nil then Exit;
  try
    for I := 0 to State.Columns.Count - 1 do
      if SameText(State.Columns[I].FieldName, AField) then
        Exit(State.Columns[I].Width);
  finally
    State.Free;
  end;
end;

// Normalized (96 PPI) width the file should hold for a pixel width on Grid.
function AutoNormalized(AGrid: TVittixDBGrid; AWidth: Integer): Integer;
begin
  Result := MulDiv(AWidth, 96, AGrid.CurrentPPI);
end;

function AutoNear(AExpected, AActual: Integer): Boolean;
begin
  Result := Abs(AExpected - AActual) <= 2;
end;

procedure TVittixLayoutTests.CountInfoChange(Sender: TObject);
begin
  Inc(FInfoChanges);
end;

procedure TVittixLayoutTests.RecordAutoSaveError(Sender: TObject;
  const FileName: string; E: Exception);
begin
  FReportedFile := FileName;
end;

procedure TVittixLayoutTests.AutoLayout_IsOffByDefault;
var
  DS: TClientDataSet;
  Form: TForm;
  Grid: TVittixDBGrid;
  Dir: string;
begin
  DS := AutoNewDataSet;
  Form := TForm.CreateNew(nil);
  Dir := TPath.Combine(TPath.GetTempPath, 'vx-off-' + TGUID.NewGuid.ToString);
  try
    Grid := TVittixDBGrid.Create(Form);
    Assert.IsFalse(Grid.AutoSaveLayout);
    Assert.IsTrue(Grid.PersistTriggers = [vptOnDataOpen, vptOnDataClose, vptOnDestroy]);
    Assert.AreEqual(1, Grid.LayoutSchemaVersion);
    Assert.AreEqual(500, Integer(Grid.AutoSaveDebounceMs));
    Grid.PersistenceRootPath := Dir;     // configured, but AutoSaveLayout is off
    Form.Free;
    Form := nil;
    Assert.IsFalse(TDirectory.Exists(Dir), 'nothing written when disabled');
  finally
    Form.Free;
    DS.Free;
  end;
end;

procedure TVittixLayoutTests.AutoLayout_LoadsOnDataSetOpen;
var
  LFile: string;
  DS1, DS2: TClientDataSet;
  Form1, Form2: TForm;
  GridA, GridB: TVittixDBGrid;
begin
  LFile := AutoTempFile;
  DS1 := AutoNewDataSet;
  DS2 := AutoNewDataSet;
  try
    GridA := AutoMakeGrid(DS1, LFile, 1, True, Form1);
    AutoOpen(DS1);
    GridA.Columns[1].Width := 222;
    GridA.Controller.SaveLayoutToFile(LFile);   // seed
    Form1.Free;

    GridB := AutoMakeGrid(DS2, LFile, 1, True, Form2);
    try
      Assert.IsFalse(GridB.Controller.LayoutRestored, 'not before open');
      Assert.AreEqual(100, GridB.Columns[1].Width);
      AutoOpen(DS2);                              // open edge -> auto-load
      Assert.IsTrue(GridB.Controller.LayoutRestored);
      Assert.IsTrue(AutoNear(222, GridB.Columns[1].Width),
        'width restored: ' + IntToStr(GridB.Columns[1].Width));
    finally
      Form2.Free;
    end;
  finally
    DS2.Free;
    DS1.Free;
    if TFile.Exists(LFile) then TFile.Delete(LFile);
  end;
end;

procedure TVittixLayoutTests.AutoLayout_SavesOnDataSetClose;
var
  LFile: string;
  DS: TClientDataSet;
  Form: TForm;
  Grid: TVittixDBGrid;
begin
  LFile := AutoTempFile;
  DS := AutoNewDataSet;
  try
    Grid := AutoMakeGrid(DS, LFile, 1, True, Form);
    try
      AutoOpen(DS);
      Assert.IsTrue(Grid.Controller.LayoutRestored);
      Grid.Columns[2].Width := 333;
      Grid.Controller.NotifyLayoutDirty;
      Assert.IsFalse(TFile.Exists(LFile), 'no write before close (no column-change trigger)');
      DS.Close;                                   // vptOnDataClose
      Assert.IsTrue(TFile.Exists(LFile), 'saved on close');
      Assert.IsTrue(AutoNear(AutoNormalized(Grid, 333), AutoStoredWidth(LFile, 'Score')));
      Assert.IsFalse(Grid.Controller.LayoutRestored, 'a later open must reload');
    finally
      Form.Free;
    end;
  finally
    DS.Free;
    if TFile.Exists(LFile) then TFile.Delete(LFile);
  end;
end;

procedure TVittixLayoutTests.AutoLayout_SavesOnGridDestroy;
var
  LFile: string;
  DS: TClientDataSet;
  Form: TForm;
  Grid: TVittixDBGrid;
begin
  LFile := AutoTempFile;
  DS := AutoNewDataSet;
  try
    Grid := AutoMakeGrid(DS, LFile, 1, True, Form);
    AutoOpen(DS);
    Grid.Columns[1].Width := 444;
    Grid.Controller.NotifyLayoutDirty;
    Assert.IsFalse(TFile.Exists(LFile));
    Form.Free;                                    // vptOnDestroy (dataset still open)
    Assert.IsTrue(TFile.Exists(LFile), 'saved on destroy');
    Assert.IsTrue(AutoStoredWidth(LFile, 'Name') > 0);
  finally
    DS.Free;
    if TFile.Exists(LFile) then TFile.Delete(LFile);
  end;
end;

procedure TVittixLayoutTests.AutoLayout_NoOverwriteWhenDestroyedBeforeOpen;
const
  Sentinel = '{"version":2,"appLayoutVersion":1,"columns":[]}';
var
  LFile: string;
  DS: TClientDataSet;
  Form: TForm;
  Grid: TVittixDBGrid;
begin
  LFile := AutoTempFile;
  DS := AutoNewDataSet;
  try
    TFile.WriteAllText(LFile, Sentinel);
    Grid := AutoMakeGrid(DS, LFile, 1, True, Form);
    Assert.IsFalse(Grid.Controller.LayoutRestored);
    Form.Free;                                    // dataset never opened
    Assert.AreEqual(Sentinel, TFile.ReadAllText(LFile), 'file untouched');
  finally
    DS.Free;
    if TFile.Exists(LFile) then TFile.Delete(LFile);
  end;
end;

procedure TVittixLayoutTests.AutoLayout_SchemaVersionMismatchKeepsBaseline;
var
  LFile: string;
  DS1, DS2: TClientDataSet;
  Form1, Form2: TForm;
  GridA, GridB: TVittixDBGrid;
begin
  LFile := AutoTempFile;
  DS1 := AutoNewDataSet;
  DS2 := AutoNewDataSet;
  try
    GridA := AutoMakeGrid(DS1, LFile, 1, True, Form1);
    AutoOpen(DS1);
    GridA.Columns[1].Width := 222;
    GridA.Controller.SaveLayoutToFile(LFile);     // stamped appLayoutVersion = 1
    Form1.Free;

    GridB := AutoMakeGrid(DS2, LFile, 2, True, Form2);   // revision bumped
    try
      AutoOpen(DS2);
      Assert.AreEqual(100, GridB.Columns[1].Width, 'stale layout ignored');
      Assert.IsTrue(GridB.Controller.LayoutRestored, 'baseline can be saved');
    finally
      Form2.Free;                                 // overwrites with revision 2
    end;
    Assert.IsTrue(TFile.ReadAllText(LFile).Contains('"appLayoutVersion":2'));
  finally
    DS2.Free;
    DS1.Free;
    if TFile.Exists(LFile) then TFile.Delete(LFile);
  end;
end;

procedure TVittixLayoutTests.AutoLayout_DynamicColumnsPersistOnClose;
var
  LFile: string;
  DS: TClientDataSet;
  Form: TForm;
  Grid: TVittixDBGrid;
begin
  LFile := AutoTempFile;
  DS := AutoNewDataSet;
  try
    // No pre-created TColumn items: the VCL builds (and on close, drops) them.
    Grid := AutoMakeGrid(DS, LFile, 1, False, Form);
    try
      // A closed dataset leaves at most the VCL's single nameless column.
      Assert.IsTrue(Grid.Columns.Count <= 1);
      AutoOpen(DS);
      Assert.AreEqual(3, Grid.Columns.Count, 'dynamic columns built on open');
      Assert.IsTrue(Grid.Controller.LayoutRestored);
      Grid.Columns[1].Width := 333;
      Grid.Controller.NotifyLayoutDirty;
      DS.Close;
      Assert.IsTrue(TFile.Exists(LFile), 'saved on close');
      Assert.IsTrue(AutoStoredWidth(LFile, 'ID') > 0, 'ID column persisted');
      Assert.IsTrue(AutoNear(AutoNormalized(Grid, 333), AutoStoredWidth(LFile, 'Name')),
        'Name width from the pre-close snapshot: ' + IntToStr(AutoStoredWidth(LFile, 'Name')));
      Assert.IsTrue(AutoStoredWidth(LFile, 'Score') > 0, 'Score column persisted');
    finally
      Form.Free;
    end;
  finally
    DS.Free;
    if TFile.Exists(LFile) then TFile.Delete(LFile);
  end;
end;

procedure TVittixLayoutTests.AutoLayout_ManualLoadFromTargetKeepsBaselineInSync;
var
  LFile: string;
  DS: TClientDataSet;
  Form: TForm;
  Grid: TVittixDBGrid;
  Before: string;
begin
  LFile := AutoTempFile;
  DS := AutoNewDataSet;
  try
    Grid := AutoMakeGrid(DS, LFile, 1, True, Form);
    try
      AutoOpen(DS);
      Grid.Columns[1].Width := 250;
      Grid.Controller.SaveLayoutToFile(LFile);
      Before := TFile.ReadAllText(LFile);
      Grid.Columns[1].Width := 400;               // drift, never notified
      Grid.Controller.LoadLayoutFromFile;         // manual reload from the target
      Assert.IsTrue(AutoNear(250, Grid.Columns[1].Width));
      DS.Close;                                   // nothing changed since the load
      Assert.AreEqual(Before, TFile.ReadAllText(LFile), 'byte-diff skipped the write');
    finally
      Form.Free;
    end;
  finally
    DS.Free;
    if TFile.Exists(LFile) then TFile.Delete(LFile);
  end;
end;

procedure TVittixLayoutTests.AutoLayout_ColumnChangeSavesAfterDebounce;
var
  LFile: string;
  DS: TClientDataSet;
  Form: TForm;
  Grid: TVittixDBGrid;
  Waited: Integer;
begin
  LFile := AutoTempFile;
  DS := AutoNewDataSet;
  try
    Grid := AutoMakeGrid(DS, LFile, 1, True, Form);
    try
      Grid.PersistTriggers := [vptOnColumnChange];
      Grid.AutoSaveDebounceMs := 30;
      AutoOpen(DS);
      Assert.IsTrue(Grid.Controller.LayoutRestored);
      Grid.Columns[1].Width := 321;
      Grid.Controller.NotifyLayoutDirty;
      Grid.Controller.NotifyLayoutDirty;          // burst: one save
      Assert.IsFalse(TFile.Exists(LFile), 'debounced, not immediate');
      Waited := 0;
      while not TFile.Exists(LFile) and (Waited < 2000) do
      begin
        Sleep(10);
        Inc(Waited, 10);
        Application.ProcessMessages;
      end;
      Assert.IsTrue(TFile.Exists(LFile), 'debounce timer saved the layout');
    finally
      Form.Free;
    end;
  finally
    DS.Free;
    if TFile.Exists(LFile) then TFile.Delete(LFile);
  end;
end;

procedure TVittixLayoutTests.AutoLayout_SaveErrorFiresEventAndDoesNotRaise;
var
  Dir: string;
  DS: TClientDataSet;
  Form: TForm;
  Grid: TVittixDBGrid;
begin
  // A directory where the layout file should be: the atomic swap must fail.
  Dir := TPath.Combine(TPath.GetTempPath, 'vx-err-' + TGUID.NewGuid.ToString);
  TDirectory.CreateDirectory(Dir);
  DS := AutoNewDataSet;
  try
    Grid := AutoMakeGrid(DS, Dir, 1, True, Form);
    try
      FReportedFile := '';
      Grid.OnLayoutAutoSaveError := RecordAutoSaveError;
      AutoOpen(DS);
      Grid.Columns[1].Width := 123;
      Grid.Controller.NotifyLayoutDirty;
      DS.Close;                                   // must not raise
      Assert.AreEqual(Dir, FReportedFile, 'error event received the target');
    finally
      Form.Free;
    end;
  finally
    DS.Free;
    if TDirectory.Exists(Dir) then TDirectory.Delete(Dir, True);
  end;
end;

procedure TVittixLayoutTests.ColumnInfoSetters_NotifyCollectionOnChange;
var
  Info: TVittixDBGridColumnInfo;
begin
  PopulateSampleColumns(FGrid);
  FGrid.ColumnInfo.OnChange := CountInfoChange;
  Info := FGrid.ColumnInfo.Add;
  FInfoChanges := 0;
  Info.FooterText := 'x';
  Info.FooterText := 'x';                          // unchanged: no notification
  Info.WordWrap := True;
  Info.Pinned := True;
  Info.TitleCaption := 'T';
  Info.DisplayFormat := '0.00';
  Info.SummaryExpression := '1';
  Info.AggregationType := vatSum;
  Info.ExportInclude := False;
  Info.ExportCaption := 'C';
  Info.FooterPrefix := 'P';
  Info.FooterSuffix := 'S';
  Info.HeaderBandPath := 'A/B';
  Assert.AreEqual(12, FInfoChanges);
end;

procedure TVittixLayoutTests.LayoutState_WidthsAreNormalizedAndLegacyFilesLoadRaw;
var
  State: TVittixDBGridLayoutState;
  Item: TVittixDBGridLayoutColumnState;
begin
  FGrid.Columns[1].Width := 200;
  State := TVittixDBGridLayoutState.Create;
  try
    FController.CaptureLayout(State);
    Assert.AreEqual(96, State.WidthPpi);
    Assert.AreEqual(MulDiv(200, 96, FGrid.CurrentPPI), State.Columns[1].Width);

    // A file written before normalization carries no widthPpi: raw pixels.
    State.WidthPpi := 0;
    Item := State.Columns[1];
    Item.Width := 150;
    State.Columns[1] := Item;
    FController.ApplyLayout(State);
    Assert.AreEqual(150, FGrid.Columns[1].Width);
  finally
    State.Free;
  end;
end;

end.
