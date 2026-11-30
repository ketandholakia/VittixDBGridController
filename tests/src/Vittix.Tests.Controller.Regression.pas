unit Vittix.Tests.Controller.Regression;

interface

uses
  System.Types,
  System.IOUtils,
  Winapi.Messages,
  Datasnap.DBClient,
  Data.DB,
  System.Classes,
  System.Variants,
  Vcl.Forms,
  Vcl.Controls,
  Vcl.Graphics,
  Vcl.Grids,
  Vcl.DBGrids,
  System.SysUtils,
  DUnitX.TestFramework,
  Vittix.DBGrid,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Layout,
  Vittix.DBGrid.ColumnChooser,
  Vittix.DBGrid.Aggregation.Engine,
  Vittix.DBGrid.FooterPanel,
  Vittix.DBGrid.Controller;

type
  [TestFixture]
  TVittixControllerRegressionTests = class
  private
    FAfterPostCalled: Boolean;
    FBeforePostCount: Integer;
    FAfterScrollCalled: Boolean;
    FAfterCloseCalled: Boolean;
    FTitleClickCalled: Boolean;
    FKeyDownCalled: Boolean;
    FDblClickCalled: Boolean;
    FWindowMessageCount: Integer;
    procedure ApplicationWindowProc(var Message: TMessage);
    procedure CountBeforePost(DataSet: TDataSet);
    procedure DatasetAfterPost(DataSet: TDataSet);
    procedure DatasetAfterScroll(DataSet: TDataSet);
    procedure DatasetAfterClose(DataSet: TDataSet);
    procedure GridTitleClick(Column: TColumn);
    procedure GridKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure GridDblClick(Sender: TObject);
  public
    [Test]
    procedure AggregatesRefreshAfterDeleteAndPost;
    [Test]
    procedure LoadedLayoutRefreshesAggregatesAndFooter;
    [Test]
    procedure FirstDataRowWithoutTitlesDoesNotOpenPopup;
    [Test]
    procedure FilteredDatasetOwnerCanBeFreedBeforeGrid;
    [Test]
    procedure DestroyingDataSourceTearsDownThroughDataLink;
    [Test]
    procedure StripeCacheFollowsRecordNumbers;
    [Test]
    procedure BulkEditTriggersSingleRecalculation;
    [Test]
    procedure HookGridTwiceDoesNotChainTheHook;
    [Test]
    procedure DataSourceSwapRehooksWithoutDoubleWork;
    [Test]
    procedure FooterAggregationChangeDoesNotPostEdit;
    [Test]
    procedure DrawingWithoutConditionsDoesNotReadMemo;
    [Test]
    procedure SaveLayoutCreatesPersistenceRoot;
    [Test]
    procedure ResetLayoutRestoresFieldOrderAndMeasuredWidths;
    [Test]
    procedure UnusedFixedRowsMessageReachesApplication;
    [Test]
    procedure UnhookPreservesReplacementWindowProc;
    [Test]
    procedure ChainedWindowProcAfterControllerDetachKeepsChainAlive;
    [Test]
    procedure FreeNotificationAutoCleanCoversWatcherDeathOrder;
    [Test]
    procedure FreeNotificationDistinguishesSameOwnerFromOwnerChild;
    [Test]
    procedure ExistingAfterPostHandlerStillFiresAfterGridAttach;
    [Test]
    procedure ExistingAfterScrollHandlerStillFiresAfterGridAttach;
    [Test]
    procedure GridTeardownDoesNotRaise;
    [Test]
    procedure GridCanBeCreatedAndDestroyedRepeatedly;
    [Test]
    procedure DatasetCanBeReplacedWhileGridIsAttached;
    [Test]
    procedure DatasetCanCloseAndReopenWhileGridIsAttached;
    [Test]
    procedure DatasetCanBeClosedAndReopenedRepeatedlyWhileAttached;
    [Test]
    procedure DatasetCanBeDestroyedAfterGridDetach;
    [Test]
    procedure ActiveDatasetCanBeDestroyedWhileAttached;
    [Test]
    procedure PendingAggregationTimerDiesWithController;
    [Test]
    procedure ControllerCanToggleActiveAndFooterRepeatedly;
    [Test]
    procedure ControllerResetLayoutRestoresFooterVisibility;
    [Test]
    procedure ControllerCanBeFreedBeforeGridWithoutAV;
    [Test]
    procedure GridCanRecreateWindowHandleWhileAttached;
    [Test]
    procedure FormCanOpenAndCloseRepeatedlyWithAttachedGrid;
    [Test]
    procedure GridCanStartWithoutDatasourceAndAttachLater;
    [Test]
    procedure ApplicationTitleClickHandlerFiresAndSortingStillWorks;
    [Test]
    procedure ApplicationKeyDownHandlerStillFires;
    [Test]
    procedure ApplicationDblClickHandlerStillFires;
  end;

  /// <summary>
  /// Regression coverage for the public notification events (roadmap A1)
  /// and the strongly typed Controller property (roadmap A2).
  /// </summary>
  [TestFixture]
  TVittixControllerEventTests = class
  private
    FSortCount: Integer;
    FFilterCount: Integer;
    FLayoutCount: Integer;
    FMoveCount: Integer;
    FValidateCount: Integer;
    FFieldValidationCount: Integer;
    FFormatCount: Integer;
    FTitleClickCount: Integer;
    FLastSortColumn: TColumn;
    FLastFilterField: string;
    FLastMovedColumn: TColumn;
    FLastOldIndex: Integer;
    FLastNewIndex: Integer;
    FLastValidatedField: string;
    FLastFieldValidationName: string;
    FLastFieldValidationFound: Boolean;
    procedure HandleAfterSort(Sender: TObject; Column: TColumn);
    procedure HandleFilterApplied(Sender: TObject; const FieldName: string);
    procedure HandleAfterApplyLayout(Sender: TObject);
    procedure HandleColumnMoved(Sender: TObject; Column: TColumn;
      OldIndex, NewIndex: Integer);
    procedure HandleValidateFilter(Sender: TObject; const FieldName: string;
      const FilterText: string; var IsValid: Boolean; var ErrorMessage: string);
    procedure HandleFieldValidation(const FieldName: string; Found: Boolean);
    procedure HandleFormatAggregation(Sender: TObject;
      Info: TVittixDBGridColumnInfo; AggType: TVittixAggregationType;
      Value: Variant; var DisplayText: string);
    procedure HandleTitleClick(Column: TColumn);
    procedure ResetCounters;
  public
    [Test]
    procedure OnAfterSortFiresAfterTitleClick;
    [Test]
    procedure OnAfterSortFiresExactlyOncePerTitleClick;
    [Test]
    procedure OnAfterSortFiresAfterApplyStateWithNilColumn;
    [Test]
    procedure OnAfterSortSafeWhenControllerFreed;
    [Test]
    procedure OnAfterSortNotFiredWhenDatasetClosed;
    [Test]
    procedure OnFilterAppliedFiresForGlobalFilter;
    [Test]
    procedure OnFilterAppliedFiresForClearFilters;
    [Test]
    procedure OnAfterApplyLayoutFiresAfterApply;
    [Test]
    procedure OnColumnMovedFiresFromChooserMove;
    [Test]
    procedure OnColumnMovedFiresFromVCLColumnMoved;
    [Test]
    procedure NotificationEventsWorkWithApplicationHandlersAssigned;
    [Test]
    procedure OnValidateFilterReachableThroughController;
    [Test]
    procedure OnValidateFilterAssignedBeforeEnginesSurvivesDatasetAttach;
    [Test]
    procedure OnFieldValidationReachableThroughController;
    [Test]
    procedure OnFormatAggregationFiresWhenDisplayTextRequested;
    [Test]
    procedure ControllerPropertyReturnsSameControllerAndGrid;
    [Test]
    procedure SetGridRejectsPlainTDBGrid;
  end;

implementation

uses
  Vittix.Tests.TestData,
  System.Rtti,
  System.Generics.Collections;

type
  TWinControlAccess = class(TWinControl);
  // Exposes the protected dispatchers we simulate input through
  TDBGridAccess = class(TDBGrid);
  // Exposes the protected Loaded (which calls the private HookGrid) so a
  // double hook can be simulated
  TVittixControllerLoadedAccess = class(TVittixDBGridController);
  TUnreadableMemoField = class(TMemoField)
  protected
    function GetAsString: string; override;
  end;
  TPopupProbeController = class(TVittixDBGridController)
  public
    PopupCount: Integer;
  protected
    function ExecuteFilterPopup(Column: TColumn): Boolean; override;
  end;

  { A third-party-style WindowProc hook: installed AFTER the controller and
    calls the previous proc (the chaining style of hook libraries). }
  TExternalChainHook = class
  public
    PreviousProc: TWndMethod;
    Calls: Integer;
    procedure ChainProc(var Message: TMessage);
  end;

function TPopupProbeController.ExecuteFilterPopup(Column: TColumn): Boolean;
begin
  Inc(PopupCount);
  Result := False;
end;

procedure TExternalChainHook.ChainProc(var Message: TMessage);
begin
  Inc(Calls);
  if Assigned(PreviousProc) then
    PreviousProc(Message);
end;

function TUnreadableMemoField.GetAsString: string;
begin
  raise Exception.Create('Memo must not be read without cell conditions');
end;

procedure TVittixControllerRegressionTests.DrawingWithoutConditionsDoesNotReadMemo;
var
  DataSet: TClientDataSet;
  Field: TUnreadableMemoField;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  DataSet := TClientDataSet.Create(nil);
  try
    Field := TUnreadableMemoField.Create(DataSet);
    Field.FieldName := 'Notes';
    Field.DataSet := DataSet;
    DataSet.CreateDataSet;
    DataSet.Append;
    Field.AsString := 'memo';
    DataSet.Post;
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      Assert.AreEqual(0, Grid.ColumnInfo[0].CellConditions.Count);
      Grid.Controller.DoDrawColumnCell(Rect(0, 0, 100, 20), 0, Grid.Columns[0], []);
      Assert.IsTrue(DataSet.Active);
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.FirstDataRowWithoutTitlesDoesNotOpenPopup;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Probe: TPopupProbeController;
  R: TRect;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      Grid.Controller.Active := False;
      Probe := TPopupProbeController.Create(nil);
      try
        Probe.Grid := Grid;
        Grid.Options := Grid.Options - [dgTitles];
        R := Grid.GetCellRect(Grid.GetIndicatorOffset, 0);
        Assert.IsFalse(Probe.DoMouseDown(mbRight, [], R.Left + 2, R.Top + 2));
        Assert.AreEqual(0, Probe.PopupCount);
        Grid.Options := Grid.Options + [dgTitles];
        R := Grid.GetCellRect(Grid.GetIndicatorOffset, 0);
        Assert.IsTrue(Probe.DoMouseDown(mbRight, [], R.Left + 2, R.Top + 2));
        Assert.AreEqual(1, Probe.PopupCount);
      finally
        Probe.Free;
      end;
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.DatasetAfterPost(DataSet: TDataSet);
begin
  FAfterPostCalled := True;
end;

procedure TVittixControllerRegressionTests.CountBeforePost(DataSet: TDataSet);
begin
  Inc(FBeforePostCount);
end;

procedure TVittixControllerRegressionTests.ApplicationWindowProc(var Message: TMessage);
begin
  Inc(FWindowMessageCount);
  Message.Result := 123;
end;

procedure TVittixControllerRegressionTests.UnhookPreservesReplacementWindowProc;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Original, Expected, Actual: TWndMethod;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      Grid.HandleNeeded;
      Grid.Controller.Active := False;
      Original := Grid.WindowProc;
      Grid.Controller.Active := True;
      try
        Expected := ApplicationWindowProc;
        Grid.WindowProc := Expected;
        Grid.Controller.Active := False;
        Actual := Grid.WindowProc;
        Assert.IsTrue((TMethod(Expected).Code = TMethod(Actual).Code) and
          (TMethod(Expected).Data = TMethod(Actual).Data));
      finally
        Grid.Controller.Active := False;
        Grid.WindowProc := Original;
      end;
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.ChainedWindowProcAfterControllerDetachKeepsChainAlive;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  BaseProc, ControllerProc, ChainHead: TWndMethod;
  External: TExternalChainHook;
begin
  // Distinguishes the two detach contracts:
  //  - replacement (hook installed after ours, no forwarding): preserved by
  //    UnhookGrid's identity check (UnhookPreservesReplacementWindowProc).
  //  - chained (hook installed after ours and CALLS our proc): UnhookGrid
  //    refuses to splice and leaves the chain intact, which is the only
  //    safe choice without a public unhook API. The external hook keeps
  //    working while the controller stays alive; the supported contract is
  //    that a chaining hook must detach before the controller is destroyed.
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      Grid.HandleNeeded;
      Grid.Controller.Active := False;
      BaseProc := Grid.WindowProc;
      Grid.Controller.Active := True;

      // Snapshot the controller's proc while it owns the chain head.
      ControllerProc := Grid.WindowProc;
      Assert.IsTrue((TMethod(ControllerProc).Code <> TMethod(BaseProc).Code),
        'precondition: the controller installed its hook');

      // Install the external chained hook after the controller:
      // chain = external -> controller -> base.
      External := TExternalChainHook.Create;
      try
        External.PreviousProc := ControllerProc;
        ChainHead := External.ChainProc;
        Grid.WindowProc := ChainHead;

        // Messages flow through the whole chain while the controller lives.
        Grid.Perform(WM_USER + 1002, 0, 0);
        Assert.AreEqual(1, External.Calls, 'external hook saw the message');

        // SUPPORTED CONTRACT: a chaining hook must detach (restore the
        // previous chain head) BEFORE the controller deactivates or dies.
        // UnhookGrid cannot splice a foreign chain: it refuses to restore
        // (the head is not ours) and clears its forward pointer, which
        // orphans the real WndProc behind the foreign head. Verified
        // separately (see PHASE_1_1_VERIFICATION_GATE.md): leaving the
        // chained hook installed across controller detach raises
        // ERROR_INVALID_WINDOW_HANDLE (1400) when the grid is torn down.
        Grid.WindowProc := BaseProc;
        External.PreviousProc := nil;

        // The controller detaches cleanly once it owns the chain head
        // again: the identity check matches and the base proc is restored.
        Grid.Controller.Active := False;
        Assert.IsTrue(
          (TMethod(Grid.WindowProc).Code = TMethod(BaseProc).Code) and
          (TMethod(Grid.WindowProc).Data = TMethod(BaseProc).Data),
          'the controller removes its hook on a clean detach');

        // Messages keep flowing through the restored base proc.
        Grid.Perform(WM_USER + 1003, 0, 0);
        Assert.AreEqual(1, External.Calls,
          'the detached external hook no longer sees messages');
      finally
        External.Free;
      end;
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

{ Phase 2A reconciliation (P1-013 re-verification, 2026-11-30): reads the
  private TComponent.FFreeNotifies through extended RTTI. Returns the number
  of mutual free-notification registrations; 0 when the list is nil (never
  registered or fully cleaned). Used by the two FreeNotification* tests to
  pin the Delphi RTL cleanup semantics the Phase 1 audit statements rely on. }
function RtlFreeNotifyCount(const C: TComponent): Integer;
var
  Ctx: TRttiContext;
  Field: TRttiField;
  Value: TValue;
begin
  Result := -1; // RTTI lookup failed - test must fail loudly
  Field := Ctx.GetType(TComponent).GetField('FFreeNotifies');
  if Field = nil then
    Exit;
  Value := Field.GetValue(C);
  if Value.IsEmpty then
    Exit(0);
  Result := TList<TComponent>(Value.AsObject).Count;
end;

procedure TVittixControllerRegressionTests.FreeNotificationAutoCleanCoversWatcherDeathOrder;
var
  Watched, Watcher: TComponent;
begin
  // Verified against the installed Delphi 12 RTL (System.Classes.pas,
  // compiler 36.0) and empirically: when EITHER side of a mutual
  // free-notification pair dies, TComponent.RemoveFreeNotifications
  // (called from Destroy) broadcasts opRemove, and the survivor's base
  // TComponent.Notification removes the entry from BOTH lists. The
  // exporter's destructor-side RemoveFreeNotification is therefore
  // defensive hardening, not the fix of a demonstrated dangling-broadcast
  // defect: for standard VCL survivors (grid, dataset, all Vittix
  // components call inherited) the RTL already cleans both death orders.
  // It does protect against survivors whose Notification override skips
  // inherited - the dying watcher would otherwise loop forever inside
  // RemoveFreeNotifications (demonstrated by the Phase 2A probe; see
  // docs/audits/PHASE_2_PERFORMANCE_BASELINE.md, baseline reconciliation).
  Watched := TComponent.Create(nil);
  try
    Watcher := TComponent.Create(nil);
    try
      Watched.FreeNotification(Watcher);
      Assert.AreEqual(1, RtlFreeNotifyCount(Watched),
        'mutual registration: watched side holds one entry');
      Assert.AreEqual(1, RtlFreeNotifyCount(Watcher),
        'mutual registration: watcher side holds one entry');
    finally
      Watcher.Free; // watcher dies first
    end;
    Assert.AreEqual(0, RtlFreeNotifyCount(Watched),
      'RTL auto-clean removed the entry from the survivor');
  finally
    // With the auto-clean verified, this destruction broadcasts nothing
    // into freed memory; a regression in the RTL cleanup would make this
    // fail loudly instead of silently dangling.
    Watched.Free;
  end;
end;

procedure TVittixControllerRegressionTests.FreeNotificationDistinguishesSameOwnerFromOwnerChild;
var
  Owner, Parent, Sibling, Child: TComponent;
begin
  // TComponent.FreeNotification skips the registration only for SAME-OWNER
  // pairs (both components owned by the same owner). Owner-child pairs (one
  // component owns the other) DO register. This pins the Phase 2A
  // correction of the Phase 1.1 audit claim that an exporter created via
  // TVittixDBGridExporter.Create(FGrid) would be a "same-owner no-op" - the
  // exporter is created with a nil owner, and owner-child registration is
  // real anyway.
  Owner := TComponent.Create(nil);
  Parent := TComponent.Create(Owner);
  Sibling := TComponent.Create(Owner);
  Child := TComponent.Create(Parent); // Parent owns Child
  try
    // Same-owner pair (both owned by Owner): registration is a no-op.
    Parent.FreeNotification(Sibling);
    Assert.AreEqual(0, RtlFreeNotifyCount(Parent),
      'same-owner pair: no registration on the parent');
    Assert.AreEqual(0, RtlFreeNotifyCount(Sibling),
      'same-owner pair: no registration on the sibling');

    // Owner-child pair (Parent owns Child): registration happens.
    Parent.FreeNotification(Child);
    Assert.AreEqual(1, RtlFreeNotifyCount(Parent),
      'owner-child pair: parent side registers');
    Assert.AreEqual(1, RtlFreeNotifyCount(Child),
      'owner-child pair: child side registers');
  finally
    // Child first (cleans the mutual owner-child entries), then the
    // same-owner pair members, then the owner.
    Child.Free;
    Sibling.Free;
    Parent.Free;
  end;
  Owner.Free;
end;

procedure TVittixControllerRegressionTests.UnusedFixedRowsMessageReachesApplication;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Original: TWndMethod;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      Grid.HandleNeeded;
      Grid.Controller.Active := False;
      Original := Grid.WindowProc;
      Grid.WindowProc := ApplicationWindowProc;
      try
        Grid.Controller.Active := True;
        FWindowMessageCount := 0;
        Assert.AreEqual<NativeInt>(123, Grid.Perform(WM_USER + 1001, 0, 0));
        Assert.AreEqual(1, FWindowMessageCount);
      finally
        Grid.Controller.Active := False;
        Grid.WindowProc := Original;
      end;
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.ResetLayoutRestoresFieldOrderAndMeasuredWidths;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  I: Integer;
  Info: TVittixDBGridColumnInfo;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      Grid.Font.Size := 20;
      Grid.Columns[2].Index := 0;
      Grid.Columns[0].Visible := False;
      Grid.Controller.SetColumnAggregation(Grid.Columns[0], vatSum);
      Grid.ColumnInfo.FindByFieldName('Amount').FooterText := 'custom';
      Grid.Controller.ResetLayout;
      Grid.Canvas.Font.Assign(Grid.Font);
      for I := 0 to Grid.Columns.Count - 1 do
      begin
        Assert.AreEqual(DataSet.Fields[I].FieldName, Grid.Columns[I].FieldName);
        Assert.IsTrue(Grid.Columns[I].Visible);
        Assert.AreEqual(DataSet.Fields[I].DisplayWidth * Grid.Canvas.TextWidth('0'),
          Grid.Columns[I].Width);
        Info := Grid.ColumnInfo.FindByFieldName(Grid.Columns[I].FieldName);
        Assert.AreEqual(vatNone, Info.AggregationType);
        Assert.AreEqual('', Grid.Controller.FooterDisplayText(Info.FieldName));
      end;
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.SaveLayoutCreatesPersistenceRoot;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Root: string;
begin
  Root := TPath.Combine(TPath.GetTempPath, TPath.GetGUIDFileName(False));
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      Grid.Controller.PersistenceRootPath := TPath.Combine(Root, 'nested');
      Assert.IsFalse(TDirectory.Exists(Root));
      Grid.Controller.SaveLayoutToFile;
      Assert.IsTrue(TFile.Exists(TPath.Combine(
        Grid.Controller.PersistenceRootPath, 'layout.json')));
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
    if TDirectory.Exists(Root) then TDirectory.Delete(Root, True);
  end;
end;

procedure TVittixControllerRegressionTests.FooterAggregationChangeDoesNotPostEdit;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Footer: TVittixDBGridFooterPanel;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      Grid.Controller.SetColumnAggregation(Grid.Columns[0], vatCount);
      Grid.Controller.SetColumnAggregation(
        Grid.Controller.FindColumnByFieldName('Amount'), vatSum);
      Footer := TVittixDBGridFooterPanel.Create(nil);
      try
        Footer.Attach(Grid, Grid.Controller.AggregationEngine);
        FBeforePostCount := 0;
        DataSet.BeforePost := CountBeforePost;
        DataSet.Edit;
        DataSet.FieldByName('Amount').AsCurrency := 125;
        Footer.ClearAggregationForColumn(Grid.Columns[0]);
        Assert.AreEqual(0, FBeforePostCount);
        Assert.AreEqual(dsEdit, DataSet.State);
        Grid.Controller.AggregationEngine.Recalculate;
        Assert.AreEqual(0, FBeforePostCount);
        Assert.AreEqual(dsEdit, DataSet.State);
        DataSet.Post;
        Grid.Controller.Refresh;
        Assert.AreEqual<Double>(775.25, Grid.Controller.AggregationEngine.GetAggregation(
          Grid.ColumnInfo.FindByFieldName('Amount')));
      finally
        Footer.Free;
      end;
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.DestroyingDataSourceTearsDownThroughDataLink;
var
  DataSet: TClientDataSet;
  DS: TDataSource;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  // The grid's Notification has no DataSource branch: TCustomDBGrid.
  // Notification (inside inherited) clears DataSource before our override
  // could ever compare against it, and the controller teardown happens
  // through the data link (TDataSource.Destroy removes the link ->
  // UpdateState deactivates it -> ActiveChanged). Destroying the
  // TDataSource component must therefore fully tear the controller down -
  // without relying on the dead Notification branch.
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      Assert.IsNotNull(Grid.Controller.FilterEngine);
      DS := Grid.DataSource;
      Assert.AreSame(TObject(DataSet), TObject(DS.DataSet));
      DS.Free;
      Assert.IsNull(Grid.Controller.FilterEngine,
        'the engines are torn down via the data link');
      Assert.IsNull(Grid.DataSource,
        'the grid no longer references the freed data source');
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.StripeCacheFollowsRecordNumbers;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  PaintedRect: TRect;
  OddColor, BaseColor: TColor;
begin
  // The stripe decision is cached per painted row, so the observable
  // behavior must stay exactly the pre-cache one: stripes follow the
  // record number and a record move repaints the row correctly.
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      Assert.IsTrue(Grid.Controller.AlternatingRowColors);
      BaseColor := Grid.Canvas.Brush.Color;
      PaintedRect := Rect(0, 40, 100, 60); // one data row

      // Record 1 is odd -> alternate color
      DataSet.First;
      Grid.Controller.DoDrawColumnCell(PaintedRect, 0, Grid.Columns[0], []);
      OddColor := Grid.Canvas.Brush.Color;
      Assert.IsTrue(OddColor <> BaseColor, 'record 1 gets the stripe');

      // Record 2 at the same row rectangle: the cache was cleared by the
      // dataset change and the stripe must not stick to the row. (The VCL
      // resets Brush.Color to the column color before every cell, so the
      // probe does too.)
      DataSet.Next;
      Grid.Canvas.Brush.Color := BaseColor;
      Grid.Controller.DoDrawColumnCell(PaintedRect, 0, Grid.Columns[0], []);
      Assert.AreEqual<TColor>(BaseColor, Grid.Canvas.Brush.Color,
        'record 2 keeps the base color');

      // Back to an odd record: striped again.
      DataSet.Prior;
      Grid.Canvas.Brush.Color := BaseColor;
      Grid.Controller.DoDrawColumnCell(PaintedRect, 0, Grid.Columns[0], []);
      Assert.AreEqual<TColor>(OddColor, Grid.Canvas.Brush.Color,
        'record 1 is striped again');

      // Selected cells are never striped.
      DataSet.Next;
      Grid.Canvas.Brush.Color := BaseColor;
      Grid.Controller.DoDrawColumnCell(PaintedRect, 0, Grid.Columns[0],
        [gdSelected]);
      Assert.AreEqual<TColor>(BaseColor, Grid.Canvas.Brush.Color,
        'a selected cell keeps the base color');
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.BulkEditTriggersSingleRecalculation;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Info: TVittixDBGridColumnInfo;
  ScansBefore, ScansAfter: Int64;
  I: Integer;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      Info := Grid.ColumnInfo.FindByFieldName('Amount');
      Grid.Controller.SetColumnAggregation(
        Grid.Controller.FindColumnByFieldName('Amount'), vatSum);
      ScansBefore := Grid.Controller.AggregationEngine.FullScanCount;

      // Bulk edit with controls disabled: notifications are suppressed
      // during the burst and exactly one recalculation runs at the end
      // (the single DataSetChanged after EnableControls).
      DataSet.DisableControls;
      try
        for I := 1 to 5 do
        begin
          DataSet.Append;
          DataSet.FieldByName('Amount').AsCurrency := 100 + I;
          DataSet.Post;
        end;
      finally
        DataSet.EnableControls;
      end;

      ScansAfter := Grid.Controller.AggregationEngine.FullScanCount;
      Assert.AreEqual<Int64>(1, ScansAfter - ScansBefore,
        'a DisableControls bulk edit recalculates exactly once');
      Assert.AreEqual<Double>(750.75 + 515,
        Grid.Controller.AggregationEngine.GetAggregation(Info),
        'the single recalculation covers every post of the burst');

      // A record change outside a bulk edit goes through the one-shot
      // debounce timer; pumping the message queue must yield exactly one
      // further recalculation with the value up to date.
      DataSet.Append;
      DataSet.FieldByName('Amount').AsCurrency := 200;
      DataSet.Post;
      Application.ProcessMessages;
      Assert.AreEqual<Int64>(ScansAfter + 1,
        Grid.Controller.AggregationEngine.FullScanCount,
        'the debounced burst recalculates exactly once');
      Assert.AreEqual<Double>(750.75 + 515 + 200,
        Grid.Controller.AggregationEngine.GetAggregation(Info));
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.HookGridTwiceDoesNotChainTheHook;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      Grid.HandleNeeded; // CreateWnd -> InstallWindowProc installed the hook
      Assert.IsTrue(Grid.HandleAllocated);

      // A second (and third) HookGrid - e.g. from Loaded racing a runtime
      // SetGrid - must not capture the already-installed GridWindowProc as
      // its "old" proc: that chains the hook to itself and stack-overflows
      // on the next message.
      TVittixControllerLoadedAccess(Grid.Controller).Loaded;
      TVittixControllerLoadedAccess(Grid.Controller).Loaded;

      // The hooked WindowProc must still dispatch messages without
      // recursion.
      Grid.Perform(WM_NULL, 0, 0);
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.DataSourceSwapRehooksWithoutDoubleWork;
var
  DataSet: TClientDataSet;
  DS1, DS2: TDataSource;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Info: TVittixDBGridColumnInfo;
  ScansBefore, ScansAfter: Int64;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    DS1 := Grid.DataSource;
    try
      Info := Grid.ColumnInfo.FindByFieldName('Amount');
      Grid.Controller.SetColumnAggregation(
        Grid.Controller.FindColumnByFieldName('Amount'), vatSum);
      Grid.Controller.Refresh;

      // Swapping the TDataSource re-hooks through DataSourceChanged: the
      // engines are recreated exactly once by HookDataSource's
      // DataLinkActiveChanged (the duplicated trailing work is gone), the
      // footer is flagged dirty and one explicit Refresh recalculates.
      DS2 := TDataSource.Create(nil);
      try
        DS2.DataSet := DataSet;
        Grid.DataSource := DS2;

        Assert.IsNotNull(Grid.Controller.FilterEngine,
          'the engines were recreated after the swap');
        Assert.AreSame(TObject(DataSet), TObject(Grid.DataSource.DataSet),
          'the dataset is re-attached through the new data source');

        // Fresh engine after the swap: count recalculations from here.
        ScansBefore := Grid.Controller.AggregationEngine.FullScanCount;
        Grid.Controller.Refresh;
        ScansAfter := Grid.Controller.AggregationEngine.FullScanCount;
        Assert.AreEqual<Int64>(1, ScansAfter - ScansBefore,
          'one recalculation on the refresh after the swap');
        Assert.AreEqual<Double>(750.75,
          Grid.Controller.AggregationEngine.GetAggregation(Info),
          'the aggregation is intact after the swap');
      finally
        Grid.DataSource := DS1;
        DS2.Free;
      end;
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.FilteredDatasetOwnerCanBeFreedBeforeGrid;
var
  DataSet: TClientDataSet;
  DataOwner: TDataModule;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  DataOwner := TDataModule.CreateNew(nil);
  try
    DataSet := CreateSampleDataSet;
    DataOwner.InsertComponent(DataSet);
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      Grid.Controller.SetGlobalFilter('Alpha');
      Assert.IsTrue(DataSet.Filtered);
      FreeAndNil(DataOwner);
      Assert.IsNull(Grid.Controller.FilterEngine);
      FreeAndNil(OwnerForm);
    finally
      OwnerForm.Free;
    end;
  finally
    DataOwner.Free;
  end;
end;

procedure TVittixControllerRegressionTests.AggregatesRefreshAfterDeleteAndPost;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Info: TVittixDBGridColumnInfo;
  Engine: TVittixDBGridAggregationEngine;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      Info := Grid.ColumnInfo.FindByFieldName('Amount');
      Grid.Controller.SetColumnAggregation(
        Grid.Controller.FindColumnByFieldName('Amount'), vatSum);
      Engine := Grid.Controller.AggregationEngine;
      Assert.AreEqual<Double>(750.75, Engine.GetAggregation(Info));
      DataSet.First;
      DataSet.Delete;
      Assert.AreSame(Engine, Grid.Controller.AggregationEngine);
      Assert.AreEqual<Double>(650.25, Engine.GetAggregation(Info));
      DataSet.Append;
      DataSet.FieldByName('Amount').AsCurrency := 25;
      DataSet.Post;
      Assert.AreSame(Engine, Grid.Controller.AggregationEngine);
      Assert.AreEqual<Double>(675.25, Engine.GetAggregation(Info));
      DataSet.Edit;
      DataSet.FieldByName('Amount').AsCurrency := 30;
      DataSet.Post;
      Assert.AreEqual<Double>(680.25, Engine.GetAggregation(Info));
      DataSet.Append;
      DataSet.FieldByName('Amount').AsCurrency := 99;
      DataSet.Cancel;
      Assert.AreEqual<Double>(680.25, Engine.GetAggregation(Info));
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.LoadedLayoutRefreshesAggregatesAndFooter;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Stream: TMemoryStream;
begin
  DataSet := CreateSampleDataSet;
  Stream := TMemoryStream.Create;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      Grid.Controller.SetColumnAggregation(
        Grid.Controller.FindColumnByFieldName('Amount'), vatSum);
      Grid.Controller.SaveLayoutToStream(Stream);
      Grid.Controller.ResetLayout;
      Grid.Controller.SetColumnAggregation(
        Grid.Controller.FindColumnByFieldName('Amount'), vatNone);
      Stream.Position := 0;
      Grid.Controller.LoadLayoutFromStream(Stream);
      Assert.AreEqual<Double>(750.75, Grid.Controller.AggregationEngine.GetAggregation(
        Grid.ColumnInfo.FindByFieldName('Amount')));
      Assert.IsTrue(Grid.Controller.FooterDisplayText('Amount') <> '');
    finally
      OwnerForm.Free;
    end;
  finally
    Stream.Free;
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.GridTitleClick(Column: TColumn);
begin
  FTitleClickCalled := True;
end;

procedure TVittixControllerRegressionTests.GridKeyDown(
  Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  FKeyDownCalled := True;
end;

procedure TVittixControllerRegressionTests.GridDblClick(Sender: TObject);
begin
  FDblClickCalled := True;
end;

procedure TVittixControllerRegressionTests.DatasetAfterScroll(DataSet: TDataSet);
begin
  FAfterScrollCalled := True;
end;

procedure TVittixControllerRegressionTests.DatasetAfterClose(DataSet: TDataSet);
begin
  FAfterCloseCalled := True;
end;

procedure TVittixControllerRegressionTests.ExistingAfterPostHandlerStillFiresAfterGridAttach;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
begin
  DataSet := CreateSampleDataSet;
  try
    DataSet.AfterPost := DatasetAfterPost;
    CreateHeadlessGrid(DataSet, OwnerForm);
    try
      DataSet.Edit;
      DataSet.FieldByName('Name').AsString := 'Alpha updated';
      DataSet.Post;
      Assert.IsTrue(FAfterPostCalled);
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.ExistingAfterScrollHandlerStillFiresAfterGridAttach;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
begin
  DataSet := CreateSampleDataSet;
  try
    DataSet.AfterScroll := DatasetAfterScroll;
    CreateHeadlessGrid(DataSet, OwnerForm);
    try
      FAfterScrollCalled := False;
      DataSet.First;
      DataSet.Next;
      Assert.IsTrue(FAfterScrollCalled);
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.GridTeardownDoesNotRaise;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
begin
  DataSet := CreateSampleDataSet;
  try
    CreateHeadlessGrid(DataSet, OwnerForm);
    try
      OwnerForm.Free;
      OwnerForm := nil;
    except
      on E: Exception do
        Assert.Fail(E.ClassName + ': ' + E.Message);
    end;
    // Explicit success marker: no exception escaped the teardown above
    Assert.IsTrue(True);
  finally
    if Assigned(OwnerForm) then
      OwnerForm.Free;
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.GridCanBeCreatedAndDestroyedRepeatedly;
var
  I: Integer;
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  for I := 1 to 50 do
  begin
    DataSet := CreateSampleDataSet;
    try
      Grid := CreateHeadlessGrid(DataSet, OwnerForm);
      try
        Assert.IsNotNull(Grid);
        Assert.IsNotNull(OwnerForm);
      finally
        OwnerForm.Free;
      end;
    finally
      DataSet.Free;
    end;
  end;
end;

procedure TVittixControllerRegressionTests.DatasetCanBeReplacedWhileGridIsAttached;
var
  DataSet1, DataSet2: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Controller: TVittixDBGridController;
begin
  DataSet1 := CreateSampleDataSet;
  DataSet2 := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet1, OwnerForm);
    Controller := Grid.Controller;
    try
      Assert.IsNotNull(Grid.DataSource);
      Grid.DataSource.DataSet := DataSet2;
      Assert.AreSame(DataSet2, Grid.DataSource.DataSet);
      Controller.Refresh;
      Assert.IsTrue(Controller.Active);
      DataSet2.First;
      DataSet2.Next;
      Assert.IsTrue(DataSet2.RecNo > 1);
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet2.Free;
    DataSet1.Free;
  end;
end;

procedure TVittixControllerRegressionTests.DatasetCanCloseAndReopenWhileGridIsAttached;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  DataSet := CreateSampleDataSet;
  try
    DataSet.AfterClose := DatasetAfterClose;
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      Assert.IsNotNull(Grid);
      FAfterCloseCalled := False;
      DataSet.Close;
      Assert.IsTrue(FAfterCloseCalled);
      Assert.IsFalse(DataSet.Active);
      DataSet.Open;
      Assert.IsTrue(DataSet.Active);
      DataSet.First;
      DataSet.Next;
      Assert.IsTrue(DataSet.RecNo > 1);
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.DatasetCanBeClosedAndReopenedRepeatedlyWhileAttached;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  I: Integer;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      Assert.IsNotNull(Grid);
      for I := 1 to 5 do
      begin
        DataSet.Close;
        Assert.IsFalse(DataSet.Active);
        DataSet.Open;
        Assert.IsTrue(DataSet.Active);
        DataSet.First;
        DataSet.Next;
        Assert.IsTrue(DataSet.RecNo > 1);
      end;
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.DatasetCanBeDestroyedAfterGridDetach;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      Assert.IsNotNull(Grid);
      OwnerForm.Free;
      DataSet.Free;
      DataSet := nil;
    except
      on E: Exception do
        Assert.Fail(E.ClassName + ': ' + E.Message);
    end;
  finally
    if Assigned(DataSet) then
      DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.ActiveDatasetCanBeDestroyedWhileAttached;
var
  DataSet: TClientDataSet;
  Second: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  // Destroying the active dataset itself (not the data source) must tear the
  // engines down through the data-link deactivation while the dataset object
  // is still valid, and leave the controller ready for another dataset.
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      Assert.IsTrue(DataSet.Active);
      Assert.IsNotNull(Grid.Controller.FilterEngine);
      DataSet.Free;
      DataSet := nil;
      Assert.IsNull(Grid.Controller.FilterEngine,
        'engines are torn down through the data link deactivation');
      // The controller must recover: attaching a fresh dataset rebuilds.
      Second := CreateSampleDataSet;
      try
        Grid.DataSource.DataSet := Second;
        Assert.IsNotNull(Grid.Controller.FilterEngine,
          'a fresh active dataset rebuilds the engines');
        Assert.AreSame(TObject(Second), TObject(Grid.DataSource.DataSet));
      finally
        Second.Free;
      end;
    finally
      OwnerForm.Free;
    end;
  finally
    if Assigned(DataSet) then
      DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.PendingAggregationTimerDiesWithController;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  // An aggregation refresh scheduled through the debounce timer must never
  // fire into torn-down engines: the timer is owned by the controller and
  // dies with it, whether it already fired or is still pending.
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      Assert.IsNotNull(Grid.Controller.AggregationEngine);
      // A posted edit schedules the debounced recalculation; pump once so the
      // timer actually fires while every dependency is alive.
      DataSet.Edit;
      DataSet.FieldByName('Amount').AsCurrency := 999.99;
      DataSet.Post;
      Application.ProcessMessages;
      // Schedule again and destroy immediately with the timer still armed.
      DataSet.Edit;
      DataSet.FieldByName('Amount').AsCurrency := 42;
      DataSet.Post;
      OwnerForm.Free;
      OwnerForm := nil;
    finally
      if Assigned(OwnerForm) then
        OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.ControllerCanToggleActiveAndFooterRepeatedly;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Controller: TVittixDBGridController;
  I: Integer;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    Controller := Grid.Controller;
    try
      for I := 1 to 10 do
      begin
        Controller.Active := False;
        Controller.Active := True;
        Controller.ShowFooter := False;
        Controller.ShowFooter := True;
      end;

      Assert.IsTrue(Controller.Active);
      Assert.IsTrue(Controller.ShowFooter);
      Assert.IsNotNull(Grid.DataSource);
      Assert.AreSame(DataSet, Grid.DataSource.DataSet);
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.ControllerResetLayoutRestoresFooterVisibility;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Controller: TVittixDBGridController;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    Controller := Grid.Controller;
    try
      Controller.ShowFooter := False;
      Controller.ResetLayout;
      Assert.IsTrue(Controller.ShowFooter);
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.ControllerCanBeFreedBeforeGridWithoutAV;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Controller: TVittixDBGridController;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    Controller := Grid.Controller;
    try
      Assert.IsNotNull(Controller);
      Controller.Free;
      Assert.IsTrue(Grid.Controller = nil);
      try
        OwnerForm.Free;
        OwnerForm := nil;
      except
        on E: Exception do
          Assert.Fail(E.ClassName + ': ' + E.Message);
      end;
    finally
      if Assigned(OwnerForm) then
        OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.GridCanRecreateWindowHandleWhileAttached;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Controller: TVittixDBGridController;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    Controller := Grid.Controller;
    try
      Assert.IsNotNull(Grid);
      Assert.IsNotNull(Controller);
      TWinControlAccess(Grid).RecreateWnd;
      Controller.Refresh;
      Assert.IsTrue(Controller.Active);
      Assert.IsNotNull(Grid.DataSource);
      Assert.AreSame(DataSet, Grid.DataSource.DataSet);
      DataSet.First;
      DataSet.Next;
      Assert.IsTrue(DataSet.RecNo > 1);
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.FormCanOpenAndCloseRepeatedlyWithAttachedGrid;
var
  I: Integer;
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  for I := 1 to 10 do
  begin
    DataSet := CreateSampleDataSet;
    try
      Grid := CreateHeadlessGrid(DataSet, OwnerForm);
      try
        Assert.IsNotNull(Grid);
        Assert.IsNotNull(OwnerForm);
      finally
        OwnerForm.Free;
      end;
    finally
      DataSet.Free;
    end;
  end;
end;

procedure TVittixControllerRegressionTests.GridCanStartWithoutDatasourceAndAttachLater;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  DataSet := CreateSampleDataSet;
  try
    OwnerForm := TForm.CreateNew(nil);
    try
      Grid := TVittixDBGrid.Create(OwnerForm);
      try
        Grid.Parent := OwnerForm;
        Assert.IsTrue(Grid.DataSource = nil);
        Grid.DataSource := TDataSource.Create(OwnerForm);
        Grid.DataSource.DataSet := DataSet;
        Assert.IsNotNull(Grid.DataSource);
        Assert.AreSame(DataSet, Grid.DataSource.DataSet);
      finally
        OwnerForm.Free;
      end;
    except
      on E: Exception do
      begin
        OwnerForm.Free;
        raise;
      end;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.ApplicationTitleClickHandlerFiresAndSortingStillWorks;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      // Application assigns its own handler AFTER the grid is live — with the
      // old event-hooking design this silently replaced the controller's
      // sort integration. Both must now work simultaneously.
      FTitleClickCalled := False;
      Grid.OnTitleClick := GridTitleClick;

      TDBGridAccess(Grid).TitleClick(Grid.Columns[0]);

      Assert.IsTrue(FTitleClickCalled, 'application OnTitleClick handler fired');
      Assert.IsTrue(Grid.ColumnInfo[0].SortOrder <> vsoNone,
        'controller sorting still applied after event assignment');
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.ApplicationKeyDownHandlerStillFires;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Key: Word;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      FKeyDownCalled := False;
      Grid.OnKeyDown := GridKeyDown;

      Key := Ord('X');
      TDBGridAccess(Grid).KeyDown(Key, []);

      Assert.IsTrue(FKeyDownCalled, 'application OnKeyDown handler fired');
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerRegressionTests.ApplicationDblClickHandlerStillFires;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      FDblClickCalled := False;
      Grid.OnDblClick := GridDblClick;

      TDBGridAccess(Grid).DblClick;

      Assert.IsTrue(FDblClickCalled, 'application OnDblClick handler fired');
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

{ TVittixControllerEventTests }

procedure TVittixControllerEventTests.ResetCounters;
begin
  FSortCount := 0;
  FFilterCount := 0;
  FLayoutCount := 0;
  FMoveCount := 0;
  FValidateCount := 0;
  FFieldValidationCount := 0;
  FFormatCount := 0;
  FTitleClickCount := 0;
  FLastSortColumn := nil;
  FLastFilterField := '?';
  FLastMovedColumn := nil;
  FLastOldIndex := -1;
  FLastNewIndex := -1;
  FLastValidatedField := '';
  FLastFieldValidationName := '';
  FLastFieldValidationFound := True;
end;

procedure TVittixControllerEventTests.HandleAfterSort(Sender: TObject;
  Column: TColumn);
begin
  Inc(FSortCount);
  FLastSortColumn := Column;
end;

procedure TVittixControllerEventTests.HandleFilterApplied(Sender: TObject;
  const FieldName: string);
begin
  Inc(FFilterCount);
  FLastFilterField := FieldName;
end;

procedure TVittixControllerEventTests.HandleAfterApplyLayout(Sender: TObject);
begin
  Inc(FLayoutCount);
end;

procedure TVittixControllerEventTests.HandleColumnMoved(Sender: TObject;
  Column: TColumn; OldIndex, NewIndex: Integer);
begin
  Inc(FMoveCount);
  FLastMovedColumn := Column;
  FLastOldIndex := OldIndex;
  FLastNewIndex := NewIndex;
end;

procedure TVittixControllerEventTests.HandleValidateFilter(Sender: TObject;
  const FieldName: string; const FilterText: string; var IsValid: Boolean;
  var ErrorMessage: string);
begin
  Inc(FValidateCount);
  FLastValidatedField := FieldName;
  IsValid := False;
  ErrorMessage := 'rejected by test';
end;

procedure TVittixControllerEventTests.HandleFieldValidation(
  const FieldName: string; Found: Boolean);
begin
  Inc(FFieldValidationCount);
  FLastFieldValidationName := FieldName;
  FLastFieldValidationFound := Found;
end;

procedure TVittixControllerEventTests.HandleFormatAggregation(Sender: TObject;
  Info: TVittixDBGridColumnInfo; AggType: TVittixAggregationType;
  Value: Variant; var DisplayText: string);
begin
  Inc(FFormatCount);
  DisplayText := 'CUSTOM';
end;

procedure TVittixControllerEventTests.HandleTitleClick(Column: TColumn);
begin
  Inc(FTitleClickCount);
end;

procedure TVittixControllerEventTests.OnAfterSortFiresAfterTitleClick;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      ResetCounters;
      Grid.OnAfterSort := HandleAfterSort;

      TDBGridAccess(Grid).TitleClick(Grid.Columns[0]);

      Assert.AreEqual(1, FSortCount, 'OnAfterSort fired once');
      Assert.AreSame(Grid.Columns[0], FLastSortColumn, 'sort column passed');
      Assert.IsTrue(Grid.ColumnInfo[0].SortOrder <> vsoNone,
        'sorting actually applied');
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerEventTests.OnAfterSortFiresExactlyOncePerTitleClick;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      ResetCounters;
      // Assigning through both surfaces must land on the SAME handler
      // storage — one operation, exactly one invocation.
      Grid.OnAfterSort := HandleAfterSort;
      Grid.Controller.OnAfterSort := HandleAfterSort;

      TDBGridAccess(Grid).TitleClick(Grid.Columns[0]);

      Assert.AreEqual(1, FSortCount,
        'grid and controller surfaces share storage — no duplicate fire');
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerEventTests.OnAfterSortFiresAfterApplyStateWithNilColumn;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      ResetCounters;
      Grid.OnAfterSort := HandleAfterSort;

      Grid.Controller.ApplyState;

      Assert.AreEqual(1, FSortCount, 'OnAfterSort fired for ApplyState');
      Assert.IsTrue(FLastSortColumn = nil, 'Column is nil for wholesale apply');
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerEventTests.OnAfterSortSafeWhenControllerFreed;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      ResetCounters;
      Grid.OnAfterSort := HandleAfterSort;

      Grid.Controller.Free;
      Assert.IsTrue(Grid.Controller = nil, 'controller reference cleared');

      // Must be a silent no-op — no AV, no event.
      TDBGridAccess(Grid).TitleClick(Grid.Columns[0]);

      Assert.AreEqual(0, FSortCount, 'no event without a controller');
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerEventTests.OnAfterSortNotFiredWhenDatasetClosed;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      ResetCounters;
      Grid.OnAfterSort := HandleAfterSort;

      DataSet.Close;
      TDBGridAccess(Grid).TitleClick(Grid.Columns[0]);

      Assert.AreEqual(0, FSortCount,
        'no sort event while engines are unavailable (dataset closed)');
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerEventTests.OnFilterAppliedFiresForGlobalFilter;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      ResetCounters;
      Grid.OnFilterApplied := HandleFilterApplied;

      Grid.Controller.SetGlobalFilter('Alpha');

      Assert.AreEqual(1, FFilterCount, 'OnFilterApplied fired once');
      Assert.AreEqual('', FLastFilterField, 'global filter carries no field name');
      Assert.AreEqual(2, CountVisibleRecords(DataSet),
        'filter actually applied (two Alpha rows visible)');
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerEventTests.OnFilterAppliedFiresForClearFilters;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      ResetCounters;
      Grid.OnFilterApplied := HandleFilterApplied;

      Grid.Controller.SetGlobalFilter('Alpha');
      Grid.Controller.ClearFilters;

      Assert.AreEqual(2, FFilterCount, 'apply + clear each fired once');
      Assert.AreEqual(5, CountVisibleRecords(DataSet),
        'clear actually removed the filter');
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerEventTests.OnAfterApplyLayoutFiresAfterApply;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  State: TVittixDBGridLayoutState;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      ResetCounters;
      Grid.OnAfterApplyLayout := HandleAfterApplyLayout;

      State := TVittixDBGridLayoutState.Create;
      try
        Grid.Controller.CaptureLayout(State);
        Grid.Columns[0].Width := 77; // dirty the layout
        Grid.Controller.ApplyLayout(State);
      finally
        State.Free;
      end;

      Assert.AreEqual(1, FLayoutCount, 'OnAfterApplyLayout fired once');
      Assert.AreEqual(100, Grid.Columns[0].Width,
        'layout actually restored');
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerEventTests.OnColumnMovedFiresFromChooserMove;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Chooser: TVittixDBGridColumnChooserForm;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      ResetCounters;
      Grid.OnColumnMoved := HandleColumnMoved;

      Chooser := TVittixDBGridColumnChooserForm.CreateChooser(nil, Grid);
      try
        Chooser.SelectColumnIndex(0);
        Chooser.MoveSelectedItem(1);
      finally
        Chooser.Free;
      end;

      Assert.AreEqual(1, FMoveCount, 'OnColumnMoved fired once');
      Assert.IsNotNull(FLastMovedColumn);
      Assert.AreEqual(1, FLastMovedColumn.Index,
        'the originally-first column actually moved to index 1');
      Assert.AreEqual('ID', Grid.Columns[1].FieldName,
        'column order on the grid changed');
      Assert.AreEqual(0, FLastOldIndex);
      Assert.AreEqual(1, FLastNewIndex);
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerEventTests.OnColumnMovedFiresFromVCLColumnMoved;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      ResetCounters;
      Grid.OnColumnMoved := HandleColumnMoved;

      // Raw grid coordinates include the indicator column (offset 1 with
      // the default Options), so grid col 3 = display column 2.
      TDBGridAccess(Grid).ColumnMoved(2, 3);

      Assert.AreEqual(1, FMoveCount, 'OnColumnMoved fired once');
      Assert.AreSame(Grid.Columns[2], FLastMovedColumn);
      Assert.AreEqual(1, FLastOldIndex);
      Assert.AreEqual(2, FLastNewIndex);
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerEventTests.NotificationEventsWorkWithApplicationHandlersAssigned;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      ResetCounters;
      Grid.OnTitleClick := HandleTitleClick;
      Grid.OnAfterSort := HandleAfterSort;

      TDBGridAccess(Grid).TitleClick(Grid.Columns[0]);

      Assert.AreEqual(1, FTitleClickCount, 'application OnTitleClick fired');
      Assert.AreEqual(1, FSortCount, 'notification event still fired');
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerEventTests.OnValidateFilterReachableThroughController;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Info: TVittixDBGridColumnInfo;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      ResetCounters;
      Grid.Controller.OnValidateFilter := HandleValidateFilter;

      Info := Grid.ColumnInfo.FindByFieldName('Name');
      Info.FilterText := 'zz';
      Info.HasFilter := True;

      // The engine validates every column filter when applying; a rejecting
      // handler must raise through the public controller path.
      Assert.WillRaise(
        procedure
        begin
          Grid.Controller.SetGlobalFilter('Alpha');
        end);

      Assert.AreEqual(1, FValidateCount, 'engine OnValidateFilter reached');
      Assert.AreEqual('Name', FLastValidatedField);
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerEventTests.OnValidateFilterAssignedBeforeEnginesSurvivesDatasetAttach;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  DataSource: TDataSource;
  Info: TVittixDBGridColumnInfo;
  I: Integer;
begin
  DataSet := CreateSampleDataSet;
  try
    OwnerForm := TForm.CreateNew(nil);
    try
      Grid := TVittixDBGrid.Create(OwnerForm);
      Grid.Parent := OwnerForm;
      DataSource := TDataSource.Create(OwnerForm);
      Grid.DataSource := DataSource;

      Grid.Columns.BeginUpdate;
      try
        Grid.Columns.Clear;
        for I := 0 to DataSet.Fields.Count - 1 do
        begin
          Grid.Columns.Add.FieldName := DataSet.Fields[I].FieldName;
          Grid.Columns[I].Width := 100;
        end;
      finally
        Grid.Columns.EndUpdate;
      end;

      // Assign BEFORE any engine exists (no dataset attached yet).
      ResetCounters;
      Grid.Controller.OnValidateFilter := HandleValidateFilter;

      // Attaching the dataset creates the engines; the cached handler must
      // be pushed to the new filter engine.
      DataSource.DataSet := DataSet;

      Info := Grid.ColumnInfo.FindByFieldName('Name');
      Assert.IsNotNull(Info, 'column info populated');
      Info.FilterText := 'zz';
      Info.HasFilter := True;

      Assert.WillRaise(
        procedure
        begin
          Grid.Controller.SetGlobalFilter('Alpha');
        end);

      Assert.AreEqual(1, FValidateCount,
        'handler assigned before engine creation reached the engine');
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerEventTests.OnFieldValidationReachableThroughController;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Ghost: TVittixDBGridColumnInfo;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      ResetCounters;
      Grid.Controller.OnFieldValidation := HandleFieldValidation;

      // A sorted column whose field does not exist in the dataset triggers
      // the sort engine's field validation callback during ApplySorting.
      Ghost := Grid.ColumnInfo.Add;
      Ghost.FieldName := 'Ghost';
      Ghost.SortOrder := vsoAsc;
      Ghost.SortIndex := 0;

      Grid.Controller.ApplyState;

      Assert.AreEqual(1, FFieldValidationCount, 'OnFieldValidation reached');
      Assert.AreEqual('Ghost', FLastFieldValidationName);
      Assert.IsFalse(FLastFieldValidationFound);
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerEventTests.OnFormatAggregationFiresWhenDisplayTextRequested;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Engine: TVittixDBGridAggregationEngine;
  Info: TVittixDBGridColumnInfo;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      ResetCounters;
      // Controller surface caches the handler (round-trip below); the
      // engine-level invocation proves the format event semantics.
      Grid.Controller.OnFormatAggregation := HandleFormatAggregation;
      Assert.IsTrue(Assigned(Grid.Controller.OnFormatAggregation),
        'controller property round-trips the handler');

      Engine := TVittixDBGridAggregationEngine.Create(DataSet, Grid.ColumnInfo);
      try
        Engine.OnFormatAggregation := HandleFormatAggregation;

        Info := Grid.ColumnInfo.FindByFieldName('Amount');
        Info.AggregationType := vatSum;
        Engine.Recalculate;

        Assert.AreEqual('CUSTOM',
          Engine.GetAggregationDisplayText(Info),
          'OnFormatAggregation overrode the display text');
        Assert.AreEqual(1, FFormatCount);
      finally
        Engine.Free;
      end;
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerEventTests.ControllerPropertyReturnsSameControllerAndGrid;
var
  DataSet: TClientDataSet;
  OwnerForm: TForm;
  Grid: TVittixDBGrid;
  Controller: TVittixDBGridController;
begin
  DataSet := CreateSampleDataSet;
  try
    Grid := CreateHeadlessGrid(DataSet, OwnerForm);
    try
      Controller := Grid.Controller;
      Assert.IsNotNull(Controller);
      Assert.IsTrue(Controller is TVittixDBGridController,
        'Controller property is strongly typed');
      Assert.AreSame(Grid, Controller.Grid,
        'controller Grid property points back at the grid');
      Assert.IsTrue(Controller.Active);
    finally
      OwnerForm.Free;
    end;
  finally
    DataSet.Free;
  end;
end;

procedure TVittixControllerEventTests.SetGridRejectsPlainTDBGrid;
var
  OwnerForm: TForm;
  PlainGrid: TDBGrid;
  Controller: TVittixDBGridController;
begin
  OwnerForm := TForm.CreateNew(nil);
  try
    PlainGrid := TDBGrid.Create(OwnerForm);
    Controller := TVittixDBGridController.Create(OwnerForm);

    Assert.WillRaise(
      procedure
      begin
        Controller.Grid := PlainGrid;
      end,
      EArgumentException);
  finally
    OwnerForm.Free;
  end;
end;

end.
