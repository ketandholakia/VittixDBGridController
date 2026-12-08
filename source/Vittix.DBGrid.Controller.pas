unit Vittix.DBGrid.Controller;

{$REGION 'Documentation'}
/// <summary>
/// Controller for TVittixDBGrid: wires the grid to the sort, filter and
/// aggregation engines, owns the footer panel and syncs it through the
/// the grid virtual message handler.
///
/// THREAD SAFETY: Not thread-safe. Must be used from the main VCL thread only.
/// </summary>
{$ENDREGION}

interface

uses
  System.Classes,
  System.SysUtils,
  System.Variants,
  System.Math,
  System.TypInfo,
  Winapi.Windows,
  Winapi.Messages,
  Vcl.Controls,
  Vcl.Graphics,
  Vcl.Grids,
  Vcl.DBGrids,
  Vcl.ExtCtrls,
  Vcl.Forms,
  Data.DB,

  // Vittix
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.ColumnChooser,
  Vittix.DBGrid.Editors,
  Vittix.DBGrid.Sort.Engine,
  Vittix.DBGrid.Filter.Engine,
  Vittix.DBGrid.FilterSets,
  Vittix.DBGrid.Provider,
  Vittix.DBGrid.Aggregation.Engine,
  Vittix.DBGrid.Exact.Aggregation,
  Vittix.DBGrid.Filter.Popup,
  Vittix.DBGrid.FooterPanel,
  Vittix.DBGrid.Layout,
  Vittix.DBGrid.Renderer,
  Vittix.DBGrid.Controller.Search,
  Vittix.DBGrid.Controller.Persistence,
  Vittix.DBGrid.Controller.DataLink;

const
  DEFAULT_ALTERNATE_ROW_COLOR = $00F7F7F7;

  /// <summary>Window of the one-shot timer that coalesces bursts of
  /// record changes into a single footer recalculation.</summary>
  VITTIX_AGG_DEBOUNCE_MS = 100;

type
  TVittixDBGridController = class;
  TVittixFormatCellEvent = Vittix.DBGrid.Renderer.TVittixFormatCellEvent;

  /// <summary>Raised after a sort was applied to the dataset. Column is the
  /// column the user toggled, or nil when sorting was (re)applied wholesale
  /// (ApplyState / Clear / ApplyLayout).</summary>
  TVittixAfterSortEvent = procedure(Sender: TObject; Column: TColumn) of object;

  /// <summary>Raised after a filter was applied (popup commit, global filter,
  /// or clear-all). FieldName is the affected column's field name, or '' for
  /// global/clear operations.</summary>
  TVittixFilterAppliedEvent = procedure(Sender: TObject;
    const FieldName: string) of object;

  /// <summary>Raised after a column's display position changed (column
  /// chooser drag/keyboard moves, layout restore, VCL column moves).</summary>
  TVittixColumnMovedEvent = procedure(Sender: TObject; Column: TColumn;
    OldIndex, NewIndex: Integer) of object;

  /// <summary>Raised when a header-click sort failed (for example a dataset
  /// without IndexFieldNames support). Only fired from interactive title
  /// clicks; the exception is re-raised when no handler is assigned. The
  /// sort state is rolled back before this fires.</summary>
  TVittixSortErrorEvent = procedure(Sender: TObject; Column: TColumn;
    AError: Exception) of object;

  /// <summary>Raised after an incremental (type-ahead) search keystroke was
  /// processed. SearchText is the current search buffer ('' when the buffer
  /// was just reset); Found reports whether the buffer located a record.</summary>
  TVittixIncrementalSearchEvent = procedure(Sender: TObject;
    const SearchText: string; Found: Boolean) of object;

  /// <summary>When type-ahead search takes over printable keystrokes.
  /// ismAuto (default) searches only when the grid is not editable, so
  /// typing can still start in-place editing on a writable grid; ismAlways
  /// is the pre-2.1 behavior (search whenever IncrementalSearch is True);
  /// ismOff disables search like IncrementalSearch = False.</summary>
  TVittixIncrementalSearchMode = (ismAuto, ismAlways, ismOff);

  /// <summary>Raised after a saved filter set was applied
  /// (ApplyFilterSet / layout restore). AName is the applied set.</summary>
  TVittixFilterSetAppliedEvent = procedure(Sender: TObject;
    const AName: string) of object;

  /// <summary>Raised by every Vittix popup editor (memo, date, pick list,
  /// lookup, masked numeric) before a value is committed; the built-in
  /// Required/Min/Max rules run first. Accept = False keeps the editor
  /// open and shows Message. Declared in the editors unit as
  /// TVittixValidateCellEvent and re-exported here.</summary>
  TVittixValidateCellEvent = Vittix.DBGrid.Editors.TVittixValidateCellEvent;

  /// <summary>Fired when server-side filtering fell back to the client
  /// engine: AReason says why (no provider, unwrappable SQL, inexpressible
  /// filter, failing query). vcmAuto fires it too when a provider exists
  /// but declined - applications can log the reason.</summary>
  TVittixProviderFallbackEvent = procedure(Sender: TObject;
    const AReason: string) of object;

  /// <summary>Fired when the provider's re-query raised. Set Handled to
  /// True to swallow it; unhandled errors re-raise after the provider has
  /// restored the original SQL and re-opened the dataset.</summary>
  TVittixProviderErrorEvent = procedure(Sender: TObject; E: Exception;
    var Handled: Boolean) of object;

  /// <summary>Raised when an automatic layout save failed (disk full,
  /// read-only target, ...). The exception is swallowed afterwards: auto-save
  /// runs on dataset close and grid destruction and must never raise there.
  /// Exceptions from the handler itself are swallowed too.</summary>
  TVittixLayoutAutoSaveErrorEvent = procedure(Sender: TObject;
    const FileName: string; E: Exception) of object;

  TVittixGridDataLink = class(TVittixControllerDataLink)
  public
    constructor Create(AController: TVittixDBGridController);
  end;

  TVittixDBGridController = class(TComponent)
  private
    // FGrid is typed TDBGrid so this unit does not need Vittix.DBGrid in its
    // interface (TVittixDBGrid needs this unit in ITS interface to expose the
    // strongly typed Controller property). SetGrid enforces that the grid is
    // a TVittixDBGrid; VittixGrid gives typed access to its members.
    FGrid: TDBGrid;
    FDataset: TDataSet;
    FDataLink: TVittixGridDataLink;

    FActive: Boolean;
    FShowFooter: Boolean;
    FAutoRefresh: Boolean;
    FUpdating: Boolean;  // Re-entrance guard

    FAlternatingRowColors: Boolean;
    FAlternateRowColor: TColor;
    FPersistence: TVittixControllerPersistence;

    // Engines (logic only)
    FSortEngine: TVittixDBGridSortEngine;
    FFilterEngine: TVittixDBGridFilterEngine;
    FAggregationEngine: TVittixDBGridAggregationEngine;
    FGlobalSearchIncludeMemo: Boolean;
    FAggregationDirty: Boolean;
    FIncrementalAggregation: Boolean;
    FEnginesCreated: Boolean;
    FFooterPanel: TVittixDBGridFooterPanel;
    FAggregationBusy: Boolean;
    FDataScopeGeneration: UInt64;
    FAggregationScope: TVittixDataScope;
    FOpeningScope: Boolean;
    FAggregationNumericMode: TVittixAggregationNumericMode;
    FExactAvgOutputScale: Integer;
    FFilterNumericMode: TVittixFilterNumericMode;
    // One-shot timer that coalesces bursts of record changes into a
    // single footer recalculation (created on first use).
    FAggDebounceTimer: TTimer;

    // Runtime layout persistence (AutoSaveLayout)
    FAutoSaveLayout: Boolean;
    FPersistTriggers: TVittixPersistTriggers;
    FLayoutSchemaVersion: Integer;
    FAutoSaveDebounceMs: Cardinal;
    FLayoutRestored, FLayoutDirty, FLinkWasActive, FAutoPersistBusy: Boolean;
    FLayoutSnapshot, FLastPersisted: TBytes;
    FBaselineLayout: TVittixDBGridLayoutState;
    FAutoSaveTimer: TTimer;
    FOnLayoutAutoSaveError: TVittixLayoutAutoSaveErrorEvent;

    // Notification events. Handlers are cached here (assignment must survive
    // engine recreation while datasets close/reopen) and pushed to the
    // engines in CreateEngines / the property setters.
    FOnAfterSort: TVittixAfterSortEvent;
    FOnSortError: TVittixSortErrorEvent;
    FOnFilterApplied: TVittixFilterAppliedEvent;
    FOnAfterApplyLayout: TNotifyEvent;
    FOnColumnMoved: TVittixColumnMovedEvent;
    FOnValidateFilter: TFilterValidationEvent;
    FOnFormatAggregation: TFormatAggregationEvent;
    FOnFieldValidation: TFieldValidationEvent;
    FOnIncrementalSearch: TVittixIncrementalSearchEvent;
    FOnFormatCell: TVittixFormatCellEvent;

    // Incremental (type-ahead) search state. The stopwatch timestamps the
    // last keystroke so the buffer expires after the grid's timeout.
    FSearch: TVittixControllerSearch;

    // Saved filter sets. The list loads lazily from FilterSetsFileName on
    // first use; the active set name survives dataset churn because the
    // engine is re-bound from it in CreateEngines.
    FActiveFilterSetName: string;
    FOnFilterSetApplied: TVittixFilterSetAppliedEvent;
    FOnFilterSetsChanged: TNotifyEvent;
    FOnValidateCell: TVittixValidateCellEvent;

    // Server-side filter/sort provider state (v2.0). The provider is an
    // application-supplied interface; the server path is only taken when
    // the grid's FilterMode asks for it.
    FProvider: IVittixDataProvider;
    FOnProviderFallback: TVittixProviderFallbackEvent;
    FOnProviderError: TVittixProviderErrorEvent;
    FServerFilterActive: Boolean;
    FServerSortActive: Boolean;
    FPendingServerRoute: Boolean;

    // Last observed multi-select row count; the footer must repaint when the
    // selection changes so its selection aggregates stay current.
    FLastSelectionCount: Integer;

    // Row striping cache: DataSet.RecNo is read once per painted row
    // (keyed by the row's top pixel) instead of once per cell. Cleared
    // whenever the row-to-record mapping can change (dataset events,
    // scroll, layout).
    FRenderer: TVittixDBGridRenderer;

    // Runtime layout persistence helpers
    function CanAutoPersist(AAllowDestroying: Boolean = False): Boolean;
    function CaptureLayoutBytes: TBytes;
    procedure RefreshLayoutSnapshot;
    procedure SyncAutoPersistAfterManualLoad(AFromFile: Boolean;
      const ASourceFile: string);
    function TryAutoLoadLayout: Boolean;
    function TryAutoSaveLayout: Boolean;
    procedure AutoPersistOnOpen;
    procedure AutoPersistOnClose;
    procedure RestartAutoSaveTimer;
    procedure AutoSaveTimerExpired(Sender: TObject);
    procedure ApplyLayoutGuarded(State: TVittixDBGridLayoutState);

    // Internal helpers
    function GetLayoutStorageFileName: string;
    procedure SetLayoutStorageFileName(const Value: string);
    function GetPersistenceRootPath: string;
    procedure SetPersistenceRootPath(const Value: string);
    function GetFilterSetsFileName: string;
    procedure SetFilterSetsFileName(const Value: string);
    function GetSearchBuffer: string;
    function IsReady: Boolean;
    function FindInfoByColumn(AColumn: TColumn): TVittixDBGridColumnInfo;
    function FindColumnByField(AField: TField): TColumn;
    procedure InvalidateStripeCache;
    procedure SetAggregationNumericMode(
      Value: TVittixAggregationNumericMode);
    procedure SetExactAvgOutputScale(Value: Integer);
    procedure SetFilterNumericMode(Value: TVittixFilterNumericMode);
    procedure ExactFilterInvalid(Sender: TObject);

    /// <summary>True when the column carries a configured per-column
    /// editor (EditorKind &lt;&gt; veNone).</summary>
    function ColumnWantsEditor(AColumn: TColumn): Boolean;

    // Incremental search helpers
    procedure UpdateSearchHint(const AText: string);
    procedure DoIncrementalSearch(const SearchText: string; Found: Boolean);
    procedure UpdateSelectionFooterSync;

    // Saved filter sets
    procedure EnsureFilterSetListLoaded;
    function GetFilterSetList: TVittixFilterSetList;
    function ResolveFilterSetsFileName: string;
    procedure StoreSetInEngine(ASet: TVittixFilterSet);
    procedure ReapplyActiveFilterSetToEngine;
    procedure UpdateFilterSetHint;
    procedure DoFilterSetApplied(const AName: string);
    procedure DoFilterSetsChanged;

    // Server-side provider routing
    function FilterMode: TVittixFilterMode;
    function CollectFieldInfos: TArray<TVittixSQLFieldInfo>;
    function CollectSortColumns: TArray<TVittixSortColumn>;
    procedure DoProviderFallback(const AReason: string);
    procedure DoProviderError(E: Exception; var Handled: Boolean);
    procedure UpdateServerHint(const AText: string);
    procedure RestoreClientFiltering(const AReason: string;
      AFireFallback: Boolean);
    procedure DeactivateServerState;
    procedure SetProvider(const Value: IVittixDataProvider);
    procedure ApplyClientFiltering;
    procedure ApplyExactServerFiltering(const AGroups: TVittixFilterConditionGroups;
      const AGlobalSearch: string);

    procedure SetGrid(const Value: TDBGrid);
    procedure SetActive(const Value: Boolean);
    procedure SetShowFooter(const Value: Boolean);

    procedure HookGrid;
    procedure UnhookGrid;
    procedure HookDataSource;
    procedure UnhookDataSource;

    // Rebinds the FDataset field with matching FreeNotification bookkeeping
    // (the dataset usually outlives the controller's knowledge of it).
    procedure ReplaceDatasetPointer(ADataSet: TDataSet);
    procedure EnsureDatasetBinding;

    procedure DataLinkActiveChanged;
    procedure DataLinkDataSetChanged;
    procedure DataLinkRecordChanged(Field: TField);
    procedure DataLinkScrolled(Distance: Integer);

    procedure CreateEngines;
    procedure DestroyEngines;

    procedure SetIncrementalAggregation(Value: Boolean);
    procedure AggregationMutation(Sender: TObject);
    procedure SetAggregationDirty;
    procedure ScheduleAggregationRefresh;
    procedure AggDebounceTimerExpired(Sender: TObject);

    // Event dispatch helpers (no-ops without handlers)
    procedure DoAfterSort(Column: TColumn);
    procedure DoFilterApplied(const FieldName: string);
    procedure DoAfterApplyLayout;

    function GetOnValidateFilter: TFilterValidationEvent;
    procedure SetOnValidateFilter(const Value: TFilterValidationEvent);
    function GetOnFormatAggregation: TFormatAggregationEvent;
    procedure SetOnFormatAggregation(const Value: TFormatAggregationEvent);
    function GetOnFieldValidation: TFieldValidationEvent;
    procedure SetOnFieldValidation(const Value: TFieldValidationEvent);

  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    function ExecuteFilterPopup(Column: TColumn): Boolean; virtual;
    procedure Loaded; override;

  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    /// <summary>Recomputes the footer aggregates on the server provider
    /// (one aggregate SELECT against the active server WHERE). Returns
    /// False when the server path was not taken (no provider, no filter,
    /// provider decline/failure) - the caller then falls back to the
    /// client scan. Public so hosts can force a footer refresh after bulk
    /// data changes; also exercised directly by the provider regression
    /// tests.</summary>
    function ServerAggregateRefresh: Boolean;
    procedure SetAggregationScope(Value: TVittixDataScope);
    procedure RecalculateScopedAggregation(AScope: TVittixDataScope);
    function HasGridFilterConditions: Boolean;

    // Integration points called from TVittixDBGrid's virtual overrides.
    // DoMouseDown/DoDblClick/DoKeyDown/DoKeyPress return True when the event
    // was consumed and must not reach inherited VCL processing.
    procedure DoTitleClick(Column: TColumn);
    /// <summary>Opens the filter popup for Column and applies its result
    /// through the normal client/server filter path.</summary>
    procedure ShowFilterPopup(Column: TColumn);
    procedure DoDrawColumnCell(const Rect: TRect; DataCol: Integer;
      Column: TColumn; State: TGridDrawState);
    function DoMouseDown(Button: TMouseButton; Shift: TShiftState;
      X, Y: Integer): Boolean;
    function DoDblClick: Boolean;
    function DoKeyDown(var Key: Word; Shift: TShiftState): Boolean;
    function DoKeyPress(var Key: Char): Boolean;

    /// <summary>True when clipboard shortcuts must not be consumed by the
    /// grid copy because the in-place editor (or a pending dataset edit)
    /// owns them: EditorMode means the editor is up and its native
    /// copy/cut/paste/select-all must win; an edit/insert state without the
    /// editor leaves the keys unconsumed, which is still safer than the
    /// grid copy walking bookmarks (GotoBookmark would implicitly post the
    /// pending edit). Exposed for tests.</summary>
    class function ShouldBypassClipboardShortcut(AEditorMode: Boolean;
      AState: TDataSetState): Boolean; static;

    /// <summary>Current incremental search buffer (type-ahead locate). Empty
    /// when no search is in progress. Exposed for status displays and tests.
    /// </summary>
    property IncrementalSearchBuffer: string read GetSearchBuffer;

    // Called by TVittixDBGrid (chooser moves, VCL ColumnMoved) after a
    // column's display position changed; raises OnColumnMoved.
    procedure DoColumnMoved(Column: TColumn; OldIndex, NewIndex: Integer);

    /// <summary>Unhooks the grid before its destruction.</summary>
    procedure Detach;
    /// <summary>Compatibility entry point; message routing is virtual.</summary>
    procedure InstallWindowProc;
    /// <summary>Called after inherited grid message handling.</summary>
    procedure AfterGridMessage(const Message: TMessage);
    /// <summary>Reattaches runtime hooks after a grid reload.</summary>
    procedure RehookGrid;
    /// <summary>Realigns the runtime footer to the current grid layout.</summary>
    procedure GridLayoutChanged;

    /// <summary>Recalculates dirty footer aggregates when the dataset is
    /// active, then repaints the grid and footer.</summary>
    procedure Refresh;
    /// <summary>Clears filters and sorting, then refreshes aggregates.</summary>
    procedure Clear;
    /// <summary>Applies the current sort state and refreshes aggregates.
    /// Filter changes are routed through RefreshFiltering.</summary>
    procedure ApplyState;
    /// <summary>Opens the column chooser for the attached grid.</summary>
    procedure ShowColumnChooser;
    /// <summary>Sets the global search text used alongside column filters
    /// and refreshes the active filter route.</summary>
    procedure ApplyColumnFilterText(const FieldName, Text: string);
    procedure SetGlobalFilter(const Text: string);
    /// <summary>Removes column, global, and saved-set filters.</summary>
    procedure ClearFilters;
    /// <summary>Sets a column's footer aggregation and refreshes its
    /// displayed value. An unknown column has no effect.</summary>
    procedure SetColumnAggregation(Column: TColumn; Aggregation: TVittixAggregationType);
    /// <summary>Copies the current grid layout into State. Nil State is a
    /// no-op.</summary>
    procedure CaptureLayout(State: TVittixDBGridLayoutState);
    /// <summary>Restores a captured layout to the attached grid.</summary>
    procedure ApplyLayout(State: TVittixDBGridLayoutState);

    /// <summary>Marks the layout changed. With AutoSaveLayout and
    /// vptOnColumnChange it (re)starts the debounce timer. No-op before the
    /// layout was restored/baselined, while applying a layout and at design
    /// time.</summary>
    procedure NotifyLayoutDirty;
    /// <summary>Called first thing from TVittixDBGrid.BeforeDestruction while
    /// columns, ColumnInfo and Grouping are still alive.</summary>
    procedure NotifyGridDestroying;
    /// <summary>Re-applies the layout captured just before the saved layout
    /// was auto-loaded (the grid as designed). No-op without a baseline.</summary>
    procedure ApplyBaselineLayout;
    property AutoSaveLayout: Boolean read FAutoSaveLayout write FAutoSaveLayout;
    property PersistTriggers: TVittixPersistTriggers
      read FPersistTriggers write FPersistTriggers;
    property LayoutSchemaVersion: Integer
      read FLayoutSchemaVersion write FLayoutSchemaVersion;
    property AutoSaveDebounceMs: Cardinal
      read FAutoSaveDebounceMs write FAutoSaveDebounceMs;
    /// <summary>True once the current dataset open has a baselined/restored
    /// layout, so auto-save is allowed to write.</summary>
    property LayoutRestored: Boolean read FLayoutRestored;
    property OnLayoutAutoSaveError: TVittixLayoutAutoSaveErrorEvent
      read FOnLayoutAutoSaveError write FOnLayoutAutoSaveError;
    /// <summary>True while the controller is applying a guarded update.</summary>
    function IsUpdating: Boolean;
    /// <summary>Writes the current layout as JSON to Stream. Nil Stream is
    /// a no-op.</summary>
    procedure SaveLayoutToStream(Stream: TStream);
    /// <summary>Reads layout JSON from Stream and applies it. Nil Stream is
    /// a no-op.</summary>
    procedure LoadLayoutFromStream(Stream: TStream);
    /// <summary>Atomically saves layout JSON. An empty FileName uses
    /// LayoutStorageFileName, then PersistenceRootPath\layout.json; raises
    /// EVittixLayoutError if none is configured.</summary>
    procedure SaveLayoutToFile(const FileName: string = '');
    /// <summary>Loads layout JSON. An empty FileName uses
    /// LayoutStorageFileName, then PersistenceRootPath\layout.json; a missing
    /// file is ignored, but no configured path raises EVittixLayoutError.
    /// </summary>
    procedure LoadLayoutFromFile(const FileName: string = '');
    /// <summary>Restores column order, visibility, and widths, clears
    /// sorting/filtering and footer aggregates, and shows the footer.</summary>
    procedure ResetLayout;

    /// <summary>Finds a grid column by its FieldName; nil when not found.
    /// Public helper used by the export engine and tests.</summary>
    function FindColumnByFieldName(const FieldName: string): TColumn;

    /// <summary>Copies the current cell (or the selected rows when
    /// dgMultiSelect holds more than one row) to the clipboard as TSV.
    /// AIncludeHeaders prepends the visible-column header row regardless of
    /// the grid's CopyIncludeHeaders default.</summary>
    procedure CopySelectionToClipboard(AIncludeHeaders: Boolean);

    /// <summary>Saves the current per-column filters (AND-combined) as one
    /// named filter set and makes it the active set. Persists to the filter
    /// set file when one can be resolved.</summary>
    procedure SaveCurrentFilterAs(const AName: string);

    /// <summary>Applies a saved filter set by (case-insensitive) name.
    /// Returns False when no set carries the name (the layout restore uses
    /// that to skip silently). Conditions within the stored groups are
    /// ANDed, groups are ORed; the first group is mirrored to the per-column
    /// filter texts so titles, popup and exports stay consistent.</summary>
    function ApplyFilterSet(const AName: string): Boolean;

    /// <summary>Deletes a saved filter set; clears the active set name when
    /// it is the deleted one. Returns False when the name is unknown.</summary>
    function DeleteFilterSet(const AName: string): Boolean;

    /// <summary>Names of the saved filter sets, in stored order.</summary>
    function FilterSetNames: TArray<string>;

    /// <summary>Saves the filter set list to the resolved file; a no-op
    /// when no file can be resolved. Called after direct edits to the
    /// FilterSetList (the manager dialog edits it in place).</summary>
    procedure PersistFilterSets;

    /// <summary>Name of the currently applied filter set ('' when none).
    /// Survives dataset close/reopen cycles.</summary>
    property ActiveFilterSetName: string read FActiveFilterSetName;

    /// <summary>Lazily loaded saved filter sets (for the manager dialog).
    /// </summary>
    property FilterSetList: TVittixFilterSetList read GetFilterSetList;

    /// <summary>Application-supplied server provider. Assigning it does
    /// not switch modes by itself: the grid's FilterMode decides. When a
    /// provider is swapped while the server path is active, the old one
    /// restores the dataset's original SQL first.</summary>
    property Provider: IVittixDataProvider read FProvider write SetProvider;

    /// <summary>Routes the currently active filter conditions (column
    /// texts, applied filter set groups, global search) to the server
    /// provider or the client engine according to FilterMode. Called by
    /// every filter entry point; applications changing conditions directly
    /// can call it after their changes.</summary>
    procedure RefreshFiltering;

    /// <summary>Routes the current column sort state to the server
    /// provider or the client sort engine according to FilterMode. Called
    /// by the sort entry points (title click, ApplyState, layout).</summary>
    procedure RefreshSorting;

    /// <summary>True while the server provider owns the WHERE clause.
    /// </summary>
    property ServerFilterActive: Boolean read FServerFilterActive;

    /// <summary>True while the server provider owns the ORDER BY.
    /// </summary>
    property ServerSortActive: Boolean read FServerSortActive;

    /// <summary>Fired when server-side filtering fell back to the client
    /// engine. Shares storage with the grid's OnProviderFallback.</summary>
    property OnProviderFallback: TVittixProviderFallbackEvent
      read FOnProviderFallback write FOnProviderFallback;

    /// <summary>Fired when the provider's re-query raised. Shares storage
    /// with the grid's OnProviderError.</summary>
    property OnProviderError: TVittixProviderErrorEvent
      read FOnProviderError write FOnProviderError;

    /// <summary>File the filter sets persist to. Empty falls back to
    /// PersistenceRootPath\filtersets.json; empty both means in-memory
    /// only.</summary>
    property FilterSetsFileName: string read GetFilterSetsFileName
      write SetFilterSetsFileName;

    /// <summary>Returns the footer text that should appear for a column
    /// identified by field name: the aggregation display text when an
    /// aggregation is configured, otherwise the column's FooterText, or ''
    /// when neither is set. Used by the export engine when IncludeFooter is
    /// enabled.</summary>
    function FooterDisplayText(const FieldName: string): string;

    // Called by TVittixDBGrid when its DataSource property changes
    procedure DataSourceChanged;
    procedure SetGlobalSearchIncludeMemo(const Value: Boolean);

    /// <summary>Active client filter engine, or nil before runtime engine
    /// creation.</summary>
    property FilterEngine: TVittixDBGridFilterEngine read FFilterEngine;
    /// <summary>Active client sort engine, or nil before runtime engine
    /// creation.</summary>
    property SortEngine: TVittixDBGridSortEngine read FSortEngine;
    /// <summary>Footer aggregation engine, or nil before runtime engine
    /// creation.</summary>
    property IncrementalAggregation: Boolean read FIncrementalAggregation
      write SetIncrementalAggregation;
    property AggregationEngine: TVittixDBGridAggregationEngine read FAggregationEngine;
    /// <summary>Explicit page/filtered/full/selected footer scope. Default
    /// preserves client routing and uses SQL totals for an admitted server view.</summary>
    property AggregationScope: TVittixDataScope read FAggregationScope write SetAggregationScope;
    /// <summary>Caller owns the independent scope cursor/snapshot.</summary>
    function OpenDataScope(AScope: TVittixDataScope;
      const AContinue: TFunc<Boolean> = nil): TDataSet;
    property AggregationNumericMode: TVittixAggregationNumericMode
      read FAggregationNumericMode write SetAggregationNumericMode;
    property ExactAvgOutputScale: Integer
      read FExactAvgOutputScale write SetExactAvgOutputScale;
    property FilterNumericMode: TVittixFilterNumericMode
      read FFilterNumericMode write SetFilterNumericMode;
    function GetExactAggregation(
      Info: TVittixDBGridColumnInfo): TVittixExactAggregateResult;

    /// <summary>Include memo/blob columns in global search. Default False:
    /// global search only examines visible non-memo columns. The value is
    /// pushed to every newly created filter engine.</summary>
    property GlobalSearchIncludeMemo: Boolean
      read FGlobalSearchIncludeMemo write SetGlobalSearchIncludeMemo;

    /// <summary>Grid attached to this controller.</summary>
    property Grid: TDBGrid read FGrid write SetGrid;
    /// <summary>Default layout JSON path for SaveLayoutToFile and
    /// LoadLayoutFromFile.</summary>
    property LayoutStorageFileName: string read GetLayoutStorageFileName write SetLayoutStorageFileName;
    /// <summary>Root directory for default persistence files.</summary>
    property PersistenceRootPath: string read GetPersistenceRootPath write SetPersistenceRootPath;

    // Notification events. The controller is the implementation owner;
    // TVittixDBGrid re-publishes the first four as convenient surfaces over
    // this same storage (assigning either side reaches the same handlers,
    // so an operation fires exactly once). Sender is the controller.
    property OnAfterSort: TVittixAfterSortEvent
      read FOnAfterSort write FOnAfterSort;
    /// <summary>Handler for failed interactive sorts. Without a handler the
    /// underlying EVittixSortError is re-raised.</summary>
    property OnSortError: TVittixSortErrorEvent
      read FOnSortError write FOnSortError;
    property OnFilterApplied: TVittixFilterAppliedEvent
      read FOnFilterApplied write FOnFilterApplied;
    property OnAfterApplyLayout: TNotifyEvent
      read FOnAfterApplyLayout write FOnAfterApplyLayout;
    property OnColumnMoved: TVittixColumnMovedEvent
      read FOnColumnMoved write FOnColumnMoved;

    /// <summary>Formats an unselected data cell after declarative rules.
    /// Sender is the controller; handlers must not navigate the dataset.</summary>
    property OnFormatCell: TVittixFormatCellEvent read FOnFormatCell write FOnFormatCell;

    /// <summary>Fired after an incremental search keystroke; SearchText is
    /// the active buffer ('' after a reset) and Found reports a locate hit.
    /// The grid re-publishes this as OnIncrementalSearch over the same
    /// storage, so an assignment on either surface fires exactly once.</summary>
    property OnIncrementalSearch: TVittixIncrementalSearchEvent
      read FOnIncrementalSearch write FOnIncrementalSearch;

    /// <summary>Fired after a saved filter set was applied. The grid
    /// re-publishes this as OnFilterSetApplied over the same storage.</summary>
    property OnFilterSetApplied: TVittixFilterSetAppliedEvent
      read FOnFilterSetApplied write FOnFilterSetApplied;

    /// <summary>Fired after the saved filter sets changed (save, delete,
    /// rename, reorder). The grid re-publishes this as
    /// OnFilterSetsChanged over the same storage.</summary>
    property OnFilterSetsChanged: TNotifyEvent
      read FOnFilterSetsChanged write FOnFilterSetsChanged;

    /// <summary>Per-column validation for every Vittix popup editor; runs
    /// after the built-in Required/Min/Max rules. The grid re-publishes
    /// this as OnValidateCell over the same storage.</summary>
    property OnValidateCell: TVittixValidateCellEvent
      read FOnValidateCell write FOnValidateCell;

    // Engine callbacks, previously unreachable (the engines are private).
    // Handlers are cached and pushed to the engines when they (re)appear.
    property OnValidateFilter: TFilterValidationEvent
      read GetOnValidateFilter write SetOnValidateFilter;
    property OnFormatAggregation: TFormatAggregationEvent
      read GetOnFormatAggregation write SetOnFormatAggregation;
    property OnFieldValidation: TFieldValidationEvent
      read GetOnFieldValidation write SetOnFieldValidation;

  published
    property Active: Boolean read FActive write SetActive default True;
    property ShowFooter: Boolean read FShowFooter write SetShowFooter default True;
    property AutoRefresh: Boolean read FAutoRefresh write FAutoRefresh default True;

    property AlternatingRowColors: Boolean
      read FAlternatingRowColors write FAlternatingRowColors default True;

    property AlternateRowColor: TColor
      read FAlternateRowColor write FAlternateRowColor
      default DEFAULT_ALTERNATE_ROW_COLOR;
  end;

implementation

uses
  // Implementation-only on purpose: TVittixDBGrid needs this unit in its
  // interface (strongly typed Controller property), so this unit must not
  // reference Vittix.DBGrid in its own interface section.
  Data.FmtBcd,
  System.StrUtils,
  Vittix.DBGrid,
  Vittix.DBGrid.Export.Engine,
  Vittix.DBGrid.Diagnostics,
  Vittix.DBGrid.Paging.DataSet,
  Datasnap.DBClient;

function VittixGrid(AGrid: TDBGrid): TVittixDBGrid;
begin
  // SetGrid guarantees the type; the guard keeps the helper nil-safe for
  // teardown windows where the grid reference is already cleared.
  if AGrid is TVittixDBGrid then
    Result := TVittixDBGrid(AGrid)
  else
    Result := nil;
end;

{ TVittixGridDataLink }

constructor TVittixGridDataLink.Create(AController: TVittixDBGridController);
begin
  inherited Create(
    procedure begin if AController <> nil then AController.DataLinkActiveChanged end,
    procedure begin if AController <> nil then AController.DataLinkDataSetChanged end,
    procedure(Distance: Integer) begin if AController <> nil then AController.DataLinkScrolled(Distance) end,
    procedure(Field: TField) begin if AController <> nil then AController.DataLinkRecordChanged(Field) end);
end;

{ ============================================================================= }
{ LIFECYCLE }
{ ============================================================================= }

procedure TVittixDBGridController.SetFilterNumericMode(
  Value: TVittixFilterNumericMode);
var
  ExactProvider: IVittixExactFilterProvider;
begin
  if FFilterNumericMode = Value then Exit;
  if (Value = vfnExact) and (FilterMode <> vcmClient) and
    not Supports(FProvider, IVittixExactFilterProvider, ExactProvider) then
    raise EVittixExactFilterError.Create(
      'The provider does not implement exact server filtering');
  if (Value = vfnExact) and (FilterMode = vcmClient) and
    (FServerFilterActive or FServerSortActive) then DeactivateServerState;
  if Assigned(FFilterEngine) then
  begin
    // The server must admit the complete scope before evaluating any rows.
    if (Value = vfnExact) and (FilterMode <> vcmClient) then
    begin
      if FFilterEngine.HasApplicationFilter then
        raise EVittixExactFilterError.Create(
          'An application dataset filter requires client evaluation');
      FUpdating := True;
      try
        FFilterEngine.Active := False;
        FFilterEngine.NumericMode := Value;
      finally
        FUpdating := False;
      end;
    end
    else FFilterEngine.NumericMode := Value;
  end;
  FFilterNumericMode := Value;
  if Assigned(FAggregationEngine) then
    FAggregationEngine.SetExactFilterInvalid(False);
  SetAggregationDirty;
  if FActive and Assigned(FFilterEngine) and not FFilterEngine.Active then
    RefreshFiltering;
  if FActive then Refresh;
end;

procedure TVittixDBGridController.ExactFilterInvalid(Sender: TObject);
begin
  if Assigned(FAggregationEngine) then
  begin
    FAggregationEngine.Clear;
    FAggregationEngine.SetExactFilterInvalid(True);
  end;
  SetAggregationDirty;
end;

procedure TVittixDBGridController.SetAggregationNumericMode(
  Value: TVittixAggregationNumericMode);
begin
  if FAggregationNumericMode = Value then Exit;
  FAggregationNumericMode := Value;
  if Assigned(FAggregationEngine) then
    FAggregationEngine.NumericMode := Value;
  FAggregationDirty := True;
  if FActive then Refresh;
end;

procedure TVittixDBGridController.SetExactAvgOutputScale(Value: Integer);
begin
  if (Value < -1) or (Value > 28) then
    raise EArgumentOutOfRangeException.Create(
      'Exact AVG output scale must be between 0 and 28');
  if Assigned(FAggregationEngine) then
    FAggregationEngine.ExactAvgOutputScale := Value;
  FExactAvgOutputScale := Value;
  FAggregationDirty := True;
  if FActive then Refresh;
end;

function TVittixDBGridController.GetExactAggregation(
  Info: TVittixDBGridColumnInfo): TVittixExactAggregateResult;
begin
  if Assigned(FAggregationEngine) then
    Result := FAggregationEngine.GetExactAggregation(Info)
  else
  begin
    Result.Status := veasUnsupported;
    Result.Kind := veakNone;
    Result.Value := Null;
    Result.NonNullCount := 0;
    Result.NullCount := 0;
    Result.Precision := 0;
    Result.Scale := 0;
  end;
end;

constructor TVittixDBGridController.Create(AOwner: TComponent);
begin
  inherited;

  FPersistence := TVittixControllerPersistence.Create;
  FRenderer := TVittixDBGridRenderer.Create;
  FActive := True;
  FShowFooter := True;
  FAutoRefresh := True;
  FIncrementalAggregation := False;
  FAlternatingRowColors := True;
  FAlternateRowColor := DEFAULT_ALTERNATE_ROW_COLOR;
  FUpdating := False;
  FPersistTriggers := VITTIX_DEFAULT_PERSIST_TRIGGERS;
  FLayoutSchemaVersion := VITTIX_DEFAULT_LAYOUT_SCHEMA_VERSION;
  FAutoSaveDebounceMs := VITTIX_DEFAULT_AUTOSAVE_DEBOUNCE_MS;

  FAggregationDirty := True;
  FAggregationNumericMode := vanLegacy;
  FExactAvgOutputScale := -1;
  FFilterNumericMode := vfnLegacy;
  FDataLink := TVittixGridDataLink.Create(Self);
  FLastSelectionCount := -1;
  FSearch := TVittixControllerSearch.Create(
    procedure(Text: string) begin UpdateSearchHint(Text) end,
    procedure(Text: string; Found: Boolean) begin DoIncrementalSearch(Text, Found) end);
end;

destructor TVittixDBGridController.Destroy;
begin
  // Release the provider FIRST: its destructor may re-open the dataset,
  // which walks the data links - they must still be alive (and the grid
  // not half-torn-down) when the original SQL is restored.
  FProvider := nil;
  UnhookGrid;
  FreeAndNil(FDataLink);
  // The controller (owned by the grid) can die while the dataset it
  // watches lives on; without this Remove the dataset's later
  // destruction fires a notification into the freed controller.
  if Assigned(FDataset) then
    FDataset.RemoveFreeNotification(Self);
  DestroyEngines;
  FreeAndNil(FBaselineLayout);
  FreeAndNil(FPersistence);
  FreeAndNil(FSearch);
  FreeAndNil(FRenderer);
  inherited;
end;

procedure TVittixDBGridController.Detach;
begin
  if Assigned(FAutoSaveTimer) then FAutoSaveTimer.Enabled := False;
  UnhookGrid;
end;

procedure TVittixDBGridController.InstallWindowProc;
begin
  // Retained for source compatibility; no WindowProc ownership is required.
end;

procedure TVittixDBGridController.Loaded;
begin
  inherited;
  // DESIGN-TIME SAFETY: Do not hook anything while the IDE is loading.
  if csDesigning in ComponentState then Exit;

  if FActive and Assigned(FGrid) then
    HookGrid;
end;

procedure TVittixDBGridController.Notification(
  AComponent: TComponent; Operation: TOperation);
begin
  inherited;
  if Operation = opRemove then
  begin
    if AComponent = FGrid then
      SetGrid(nil)
    else if AComponent = FDataset then
    begin
      // The dataset died. Clear only the watched pointer: the data link must
      // stay registered with the grid's data source so a later
      // DataSource.DataSet assignment rebuilds the engines. Full
      // UnhookDataSource would detach the link from the data source and
      // leave the controller permanently deaf to the replacement.
      if Assigned(FDataset) then
        RemoveFreeNotification(FDataset);
      FDataset := nil;
    end
    else if AComponent = FFooterPanel then
      FFooterPanel := nil;
  end;
end;

{ ============================================================================= }
{ DATA SOURCE CHANGE HANDLER }
{ ============================================================================= }

procedure TVittixDBGridController.DataSourceChanged;
begin
  // DESIGN-TIME SAFETY: Never touch datasets or engines in the IDE.
  if Assigned(FGrid) and (csDesigning in FGrid.ComponentState) then Exit;

  // Re-entrance guard
  if FUpdating then Exit;
  FUpdating := True;
  try
    DestroyEngines;
    UnhookDataSource;
    HookDataSource;
    // HookDataSource -> DataLinkActiveChanged already recreates the
    // engines, marks the aggregation dirty and lays the footer out. The
    // trailing CreateEngines/Refresh/GridLayoutChanged this used to call
    // were all no-ops (CreateEngines exits when the engines exist;
    // Refresh and GridLayoutChanged exit while FUpdating is held), so
    // they only duplicated work.
  finally
    FUpdating := False;
  end;
end;

{ ============================================================================= }
{ GRID / DATASET HOOKING }
{ ============================================================================= }

procedure TVittixDBGridController.SetGrid(const Value: TDBGrid);
begin
  // The controller reaches TVittixDBGrid-specific members (ColumnInfo,
  // footer plumbing, geometry helpers), so reject other grids up front.
  if (Value <> nil) and not (Value is TVittixDBGrid) then
    raise EArgumentException.Create(
      'TVittixDBGridController requires a TVittixDBGrid instance');

  if FGrid = Value then Exit;

  UnhookGrid;
  if Assigned(FGrid) then
    RemoveFreeNotification(FGrid);
  FGrid := Value;

  if not Assigned(FGrid) then Exit;

  // The grid is typically not owned by the controller; without the
  // notification the controller keeps a dangling FGrid pointer when the
  // grid's owner destroys it first.
  FGrid.FreeNotification(Self);

  // PRIMARY GATE: csDesigning is set by Delphi 12.2 before any install
  // callback fires. Also block during streaming (csLoading).
  if csDesigning in FGrid.ComponentState then Exit;
  if csLoading in FGrid.ComponentState then Exit;

  if FActive then
    HookGrid;
end;

procedure TVittixDBGridController.SetActive(const Value: Boolean);
begin
  if FActive = Value then Exit;
  FActive := Value;

  // DESIGN-TIME SAFETY
  if Assigned(FGrid) and (csDesigning in FGrid.ComponentState) then Exit;

  if FActive then
    HookGrid
  else
    UnhookGrid;
end;

procedure TVittixDBGridController.SetShowFooter(const Value: Boolean);
begin
  if FShowFooter = Value then Exit;
  FShowFooter := Value;

  if not Assigned(FGrid) then Exit;

  // DESIGN-TIME SAFETY: Never create visual controls at design time.
  if csDesigning in FGrid.ComponentState then Exit;

  if FShowFooter then
  begin
    if Assigned(FAggregationEngine) and not Assigned(FFooterPanel) then
    begin
      FFooterPanel := TVittixDBGridFooterPanel.Create(Self);
      FFooterPanel.Attach(FGrid, FAggregationEngine);
    end;
  end
  else
    FreeAndNil(FFooterPanel);
end;

procedure TVittixDBGridController.HookGrid;
begin
  if not Assigned(FGrid) then Exit;

  // PRIMARY GATE: In Delphi 12.2 the IDE sets csDesigning reliably before
  // any component editor or package install callback fires. This is the
  // correct check for all design-time protection.
  if csDesigning in FGrid.ComponentState then Exit;

  // Secondary runtime check: never hook when not fully constructed.
  if csLoading in FGrid.ComponentState then Exit;

  // Grid input/draw integration no longer hooks events: TVittixDBGrid's
  // virtual overrides call the DoXxx methods directly, so application event
  // assignments can never unhook us.

  HookDataSource;
  CreateEngines;
end;

procedure TVittixDBGridController.UnhookGrid;
begin
  UnhookDataSource;
end;

procedure TVittixDBGridController.RehookGrid;
begin
  if not Assigned(FGrid) then Exit;
  if csDesigning in FGrid.ComponentState then Exit;
  if csLoading in FGrid.ComponentState then Exit;

  UnhookGrid;
  HookGrid;
end;

procedure TVittixDBGridController.ReplaceDatasetPointer(ADataSet: TDataSet);
begin
  if FDataset = ADataSet then Exit;
  Inc(FDataScopeGeneration);
  if Assigned(FDataset) then
    RemoveFreeNotification(FDataset);
  FDataset := ADataSet;
  if Assigned(FDataset) then
    FDataset.FreeNotification(Self);
end;

procedure TVittixDBGridController.HookDataSource;
begin
  if not Assigned(FGrid) or not Assigned(FGrid.DataSource) then Exit;

  FDataLink.DataSource := FGrid.DataSource;
  ReplaceDatasetPointer(FDataLink.DataSet);
  if not Assigned(FDataset) then Exit;
  if FDataset.Active then
    DataLinkActiveChanged;
end;

procedure TVittixDBGridController.EnsureDatasetBinding;
begin
  if FUpdating or FAggregationBusy or not Assigned(FDataLink) then Exit;
  if FDataLink.DataSet = FDataset then Exit;
  // A provider callback can change DataSource while aggregation suppresses
  // data-link re-entry. Rebind before retrying, rather than reusing engines
  // and server state belonging to the previous dataset.
  FUpdating := True;
  FAggregationBusy := True;
  try
    if FServerFilterActive or FServerSortActive then DeactivateServerState;
  finally
    FAggregationBusy := False;
    FUpdating := False;
  end;
  DataLinkDataSetChanged;
end;

procedure TVittixDBGridController.UnhookDataSource;
begin
  if Assigned(FDataLink) then
    FDataLink.DataSource := nil;
  if Assigned(FDataset) then
    RemoveFreeNotification(FDataset);
  FDataset := nil;
end;

procedure TVittixDBGridController.DataLinkActiveChanged;
var
  NowActive, OpenEdge: Boolean;
begin
  if not Assigned(FDataLink) then Exit;
  Inc(FDataScopeGeneration);
  if FAggregationBusy then Exit;

  NowActive := FDataLink.Active;
  OpenEdge := NowActive and not FLinkWasActive;
  // Close edge: persist while the layout is still known, before the engines
  // (and, for dynamic columns, possibly the TColumns) go away.
  if FLinkWasActive and not NowActive then
    AutoPersistOnClose;
  FLinkWasActive := NowActive;

  InvalidateStripeCache;
  ReplaceDatasetPointer(FDataLink.DataSet);
  if Assigned(FDataset) and FDataset.Active then
    CreateEngines
  else
    DestroyEngines;

  if Assigned(FDataset) and FDataset.Active then
  begin
    SetAggregationDirty;
    Refresh;
    GridLayoutChanged;
    if OpenEdge then
      AutoPersistOnOpen; // engines exist, so sort/filter restore works
  end;
end;

procedure TVittixDBGridController.DataLinkDataSetChanged;
begin
  if FAggregationBusy then Exit;
  if Assigned(FDataset) and (FDataset.State in dsEditModes) then Exit;
  if Assigned(FAggregationEngine) then
  begin
    if FAggregationEngine.Calculating or FAggregationEngine.MutationPending then Exit;
    FAggregationEngine.InvalidateIncremental;
  end;
  // Any deDataSetChange (content change, renumbering insert/delete, or a
  // cursor move that shifts the rows) can invalidate the row-to-record
  // mapping the stripe cache relies on.
  InvalidateStripeCache;
  // deDataSetChange arrives not only for real dataset swaps but also for
  // EnableControls and Filtered changes on the SAME open dataset. Tearing
  // the engines down for those notifications destroyed the engine that just
  // applied a filter (its destructor resets Filtered and unhooks
  // OnFilterRecord). Rebuild only when the dataset identity or state really
  // changed; otherwise the engines self-heal (field-cache stale guard) and
  // the footer just needs a recalculation.
  if Assigned(FDataLink) and Assigned(FDataset) and
     (FDataLink.DataSet = FDataset) and FDataset.Active then
  begin
    SetAggregationDirty;
    Refresh;
    Exit;
  end;

  ReplaceDatasetPointer(nil);
  DestroyEngines;

  if Assigned(FDataLink) then
    ReplaceDatasetPointer(FDataLink.DataSet);

  if Assigned(FDataset) and FDataset.Active then
    DataLinkActiveChanged;
end;

procedure TVittixDBGridController.DataLinkScrolled(Distance: Integer);
begin
  InvalidateStripeCache;
  if Assigned(FAggregationEngine) and
    (FAggregationEngine.Calculating or FAggregationEngine.MutationPending or
     FAggregationEngine.HasIncrementalCache) then Exit;
  DataLinkDataSetChanged;
end;

procedure TVittixDBGridController.DataLinkRecordChanged(Field: TField);
begin
  if not Assigned(FDataset) then
    Exit;

  if FDataset.State in dsEditModes then
    Exit;

  if FAggregationBusy then
    Exit;

  if Assigned(FAggregationEngine) then
  begin
    if FAggregationEngine.Calculating or FAggregationEngine.MutationPending then Exit;
    FAggregationEngine.InvalidateIncremental;
  end;
  // A field change outside an edit marks the footer dirty and schedules
  // the recalculation through the one-shot timer, so bursts of changes
  // cost one recalculation instead of one per notification. Explicit
  // Refresh calls stay synchronous, and DisableControls bulk operations
  // already end in exactly one synchronous DataSetChanged.
  SetAggregationDirty;
  ScheduleAggregationRefresh;
  // A server filter change requested during an edit applies now.
  if FPendingServerRoute then
    RefreshFiltering;
end;

{ ============================================================================= }
{ ENGINES }
{ ============================================================================= }

procedure TVittixDBGridController.CreateEngines;
begin
  if FEnginesCreated or not IsReady then Exit;

  // All-or-nothing: if any engine (or the footer) fails to initialize, the
  // partially created set is torn down so a later CreateEngines call cannot
  // leak the earlier instances or leave stale handlers behind.
  try
    FSortEngine :=
      TVittixDBGridSortEngine.Create(FDataset, VittixGrid(FGrid).ColumnInfo);

    FFilterEngine :=
      TVittixDBGridFilterEngine.Create(FDataset, VittixGrid(FGrid).ColumnInfo);

    FAggregationEngine :=
      TVittixDBGridAggregationEngine.Create(FDataset, VittixGrid(FGrid).ColumnInfo);
    FAggregationEngine.OnMutation := AggregationMutation;
    FAggregationEngine.NumericMode := FAggregationNumericMode;
    FAggregationEngine.ExactAvgOutputScale := FExactAvgOutputScale;

    // Engines are recreated on dataset churn — re-attach the cached engine
    // event handlers so assignments made earlier are not lost.
    FSortEngine.OnFieldValidation := FOnFieldValidation;
    FFilterEngine.OnValidateFilter := FOnValidateFilter;
    FFilterEngine.GlobalSearchIncludeMemo := FGlobalSearchIncludeMemo;
    FFilterEngine.NumericMode := FFilterNumericMode;
    FFilterEngine.OnExactFilterInvalid := ExactFilterInvalid;
    FAggregationEngine.OnFormatAggregation := FOnFormatAggregation;

    FAggregationEngine.OnAcceptRecord :=
      function: Boolean
      begin
        Result := not Assigned(FFilterEngine) or
                  FFilterEngine.AcceptCurrentRecord;
      end;
    // When the filter engine owns the dataset's OnFilterRecord hook, the
    // dataset is already filtered, so the aggregation scan can skip the
    // per-record callback above.
    FAggregationEngine.FilterHookActive :=
      function: Boolean
      begin
        Result := Assigned(FFilterEngine) and
                  FFilterEngine.FilterHookInstalled;
      end;
    FAggregationEngine.CanIncrement :=
      function: Boolean
      begin
        Result := FIncrementalAggregation and (FAggregationScope = vdsDefault) and
          not Assigned(FProvider) and not HasGridFilterConditions and
          Assigned(FFilterEngine) and not FFilterEngine.HasApplicationFilter and
          (not FDataset.Filtered or FFilterEngine.FilterHookInstalled);
      end;
    // Global search should only consider columns the user can see. The engine
    // stays UI-free; the controller answers the visibility question.
    FFilterEngine.IsFieldVisible :=
      function(AFieldName: string): Boolean
      var
        Col: TColumn;
      begin
        Col := FindColumnByFieldName(AFieldName);
        Result := (not Assigned(Col)) or Col.Visible;
      end;

    // Create Footer Panel if requested
    if FShowFooter and not Assigned(FFooterPanel) then
    begin
      FFooterPanel := TVittixDBGridFooterPanel.Create(Self);
      FFooterPanel.Attach(FGrid, FAggregationEngine);
    end;
  except
    DestroyEngines;
    raise;
  end;

  FEnginesCreated := True;
  SetAggregationDirty;
  Refresh;
  // The active filter set name survives dataset churn: re-bind its groups
  // to the freshly created engine, then re-route to the server provider
  // when the grid is in a server mode.
  ReapplyActiveFilterSetToEngine;
  RefreshFiltering;
  RefreshSorting;
end;

procedure TVittixDBGridController.DestroyEngines;
begin
  FreeAndNil(FFooterPanel);
  FreeAndNil(FSortEngine);
  FreeAndNil(FFilterEngine);
  FreeAndNil(FAggregationEngine);
  FEnginesCreated := False;
end;

{ ============================================================================= }
{ DRAWING }
{ ============================================================================= }

procedure TVittixDBGridController.InvalidateStripeCache;
begin
  if FRenderer <> nil then FRenderer.InvalidateStripeCache;
end;

procedure TVittixDBGridController.AfterGridMessage(const Message: TMessage);
begin
  if not FActive or not Assigned(FGrid) or
     (csDesigning in FGrid.ComponentState) or
     (csDestroying in ComponentState) then Exit;

  if (Message.Msg = WM_PAINT) or (Message.Msg = WM_SIZE) or
     (Message.Msg = WM_HSCROLL) or (Message.Msg = WM_VSCROLL) or
     (Message.Msg = WM_WINDOWPOSCHANGED) or
     (Message.Msg = CM_FONTCHANGED) or (Message.Msg = CM_VISIBLECHANGED) then
  begin
    if Assigned(FFooterPanel) then
      FFooterPanel.SyncLayout;
  end;

  if (FAggregationScope = vdsSelectedRows) and not FUpdating and not FAggregationBusy and
    ((Message.Msg = WM_LBUTTONUP) or (Message.Msg = WM_KEYUP)) then
  begin
    SetAggregationDirty;
    ScheduleAggregationRefresh;
  end;

  // A scroll or a layout change moves the records under the painted rows;
  // the stripe cache must not survive it. (WM_PAINT itself is excluded:
  // it only consumes the cache.)
  if (Message.Msg = WM_SIZE) or (Message.Msg = WM_HSCROLL) or
     (Message.Msg = WM_VSCROLL) or (Message.Msg = WM_WINDOWPOSCHANGED) or
     (Message.Msg = CM_FONTCHANGED) or (Message.Msg = CM_VISIBLECHANGED) then
    InvalidateStripeCache;
end;

procedure TVittixDBGridController.DoDrawColumnCell(
  const Rect: TRect; DataCol: Integer; Column: TColumn; State: TGridDrawState);
begin
  FRenderer.ApplyStyle(FGrid, VittixGrid(FGrid).ColumnInfo,
    FAlternatingRowColors, FAlternateRowColor, Rect, Column, State, Self, FOnFormatCell);
  UpdateSelectionFooterSync;
end;

{ ============================================================================= }
{ GRID EVENT INTEGRATION (called from TVittixDBGrid virtual overrides) }
{ ============================================================================= }

procedure TVittixDBGridController.DoTitleClick(Column: TColumn);
begin
  if Assigned(FSortEngine) then
  begin
    // In server/auto modes the client engine never writes IndexFieldNames:
    // a leftover client index would re-sort every re-opened result
    // client-side and silently override the server ORDER BY. ToggleSort
    // still maintains the column state for the UI arrows and fallbacks.
    FSortEngine.ClientApplyEnabled := FilterMode = vcmClient;
    try
      // Shift+click adds/removes a sort column (multi-sort). Ctrl is kept
      // as a backward-compatible alias for the old behavior.
      FSortEngine.ToggleSort(
        Column,
        ((GetKeyState(VK_SHIFT) and $8000) <> 0) or
        ((GetKeyState(VK_CONTROL) and $8000) <> 0)
      );
    except
      on E: EVittixSortError do
      begin
        // A header click on a dataset that cannot sort must not crash the
        // application: surface the error to a handler when one is assigned,
        // otherwise keep the failure loud. ToggleSort already rolled the
        // column sort state back.
        if Assigned(FOnSortError) then
        begin
          FOnSortError(Self, Column, E);
          Exit;
        end;
        raise;
      end;
    end;
    if FilterMode <> vcmClient then
      RefreshSorting;
    SetAggregationDirty;
    Refresh;
    // Reached only when ToggleSort applied without raising.
    DoAfterSort(Column);
    NotifyLayoutDirty;
  end;
end;

procedure TVittixDBGridController.ApplyColumnFilterText(const FieldName, Text: string);
var Info: TVittixDBGridColumnInfo; Source: TDataSet; Generation: UInt64; NewText: string;
begin
  if FUpdating then raise EInvalidOp.Create('A grid update is already running');
  EnsureDatasetBinding;
  if not (FGrid is TVittixDBGrid) or (FFilterEngine = nil) or not FActive then
    raise EInvalidOp.Create('An active grid filter controller is required');
  Source := FDataset; Generation := FDataScopeGeneration;
  if (Source = nil) or not Source.Active then raise EInvalidOp.Create('Open a dataset before filtering');
  if Source.State <> dsBrowse then raise EInvalidOp.Create('Post or cancel the dataset edit before filtering');
  if (FActiveFilterSetName <> '') or (Length(FFilterEngine.GetStoredGroups) > 0) then
    raise EInvalidOp.Create('Clear the saved/group filter before editing column filters');
  if FFilterEngine.GlobalSearchText <> '' then raise EInvalidOp.Create('Clear global search before editing column filters');
  Info := VittixGrid(FGrid).ColumnInfo.FindByFieldName(FieldName);
  if (Info = nil) or (Source.FindField(FieldName) = nil) then
    raise EArgumentException.Create('Unknown filter field: ' + FieldName);
  NewText := Trim(Text);
  if Length(NewText) > 4096 then raise EArgumentException.Create('Column filter exceeds 4096 characters');
  FFilterEngine.ValidateFilterText(FieldName, NewText);
  if (FDataset <> Source) or (FDataScopeGeneration <> Generation) or
    (Info <> VittixGrid(FGrid).ColumnInfo.FindByFieldName(FieldName)) or (Source.State <> dsBrowse) then
    raise EInvalidOp.Create('Filter context changed during validation');
  Info.FilterText := NewText; Info.HasFilter := NewText <> '';
  RefreshFiltering; SetAggregationDirty; Refresh;
  DoFilterApplied(FieldName);
end;

procedure TVittixDBGridController.ShowFilterPopup(Column: TColumn);
begin
  if not Assigned(Column) then Exit;
  if ExecuteFilterPopup(Column) then
  begin
    RefreshFiltering;
    if not FServerFilterActive and Assigned(FFilterEngine) then
      FFilterEngine.Active := True;
    SetAggregationDirty;
    Refresh;
    DoFilterApplied(Column.FieldName);
  end;
end;

function TVittixDBGridController.ExecuteFilterPopup(Column: TColumn): Boolean;
begin
  Result := TVittixDBGridFilterPopup.Execute(
    FGrid, FindInfoByColumn(Column), FOnValidateFilter);
end;

function TVittixDBGridController.DoMouseDown(Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer): Boolean;
var
  Coord: TGridCoord;
  ColIndex: Integer;
  Col: TColumn;
begin
  Result := False;
  if not Assigned(FGrid) then Exit;

  Coord := FGrid.MouseCoord(X, Y);

  // Right-click on the title row: filter popup / column chooser
  if (dgTitles in FGrid.Options) and (Coord.Y = 0) and (Button = mbRight) then
  begin
    if ssCtrl in Shift then
    begin
      ShowColumnChooser;
      Exit(True);
    end;

    ColIndex := Coord.X - VittixGrid(FGrid).GetIndicatorOffset;
    if (ColIndex >= 0) and (ColIndex < FGrid.Columns.Count) then
    begin
      Col := FGrid.Columns[ColIndex];
      // Live in-popup validation through the same handler the engine uses
      // at apply time, when one is assigned.
      if Assigned(Col) and
         ExecuteFilterPopup(Col) then
      begin
        if Assigned(FFilterEngine) then
        begin
          RefreshFiltering;
          if not FServerFilterActive then
            FFilterEngine.Active := True;
          SetAggregationDirty;
          Refresh;
          DoFilterApplied(Col.FieldName);
        end;
        Exit(True);
      end;
      Exit(True);
    end;
  end;
end;

function TVittixDBGridController.DoDblClick: Boolean;
var
  Field: TField;
  Column: TColumn;
begin
  Result := False;
  Field := nil;
  if Assigned(FGrid) then
    Field := FGrid.SelectedField;
  Column := FindColumnByField(Field);

  if Assigned(Column) and Assigned(Field) and
     (ColumnWantsEditor(Column) or
      (Field.DataType in [ftMemo, ftWideMemo, ftFmtMemo, ftDate, ftTime, ftDateTime])) and
     TVittixDBGridEditors.EditField(FGrid, Column, FOnValidateCell) then
  begin
    Refresh;
    Result := True; // consumed: the field editor handled it
  end;
end;

class function TVittixDBGridController.ShouldBypassClipboardShortcut(
  AEditorMode: Boolean; AState: TDataSetState): Boolean;
begin
  Result := AEditorMode or (AState in dsEditModes);
end;

function TVittixDBGridController.DoKeyDown(var Key: Word;
  Shift: TShiftState): Boolean;
var
  Field: TField;
  Column: TColumn;
  State: TDataSetState;
begin
  Result := False;

  // Copy selection (see CopySelectionToClipboard): Ctrl+C honors the grid's
  // CopyIncludeHeaders default, Ctrl+Shift+C always includes the header row.
  // While an edit is in progress the clipboard shortcuts belong to the
  // in-place editor's native handling (the focused editor normally consumes
  // them before the grid sees this; the guard covers routed/Perform'ed keys).
  if Assigned(FDataset) then
    State := FDataset.State
  else
    State := dsInactive;
  if Assigned(FGrid) and (Key = Ord('C')) and
     ([ssCtrl] * Shift = [ssCtrl]) and
     not ShouldBypassClipboardShortcut(FGrid.EditorMode, State) then
  begin
    CopySelectionToClipboard(ssShift in Shift);
    Key := 0;
    Exit(True);
  end;

  if Key <> VK_F2 then Exit;

  Field := nil;
  if Assigned(FGrid) then
    Field := FGrid.SelectedField;
  Column := FindColumnByField(Field);

  if Assigned(Column) and Assigned(Field) and
     (ColumnWantsEditor(Column) or
      (Field.DataType in [ftMemo, ftWideMemo, ftFmtMemo, ftDate, ftTime, ftDateTime])) and
     TVittixDBGridEditors.EditField(FGrid, Column, FOnValidateCell) then
  begin
    Refresh;
    Result := True;
  end;
end;

function TVittixDBGridController.ColumnWantsEditor(AColumn: TColumn): Boolean;
var
  Info: TVittixDBGridColumnInfo;
begin
  // A configured per-column editor opens regardless of the field type;
  // the dispatcher itself decides what the editor shows.
  Info := FindInfoByColumn(AColumn);
  Result := Assigned(Info) and (Info.EditorKind <> veNone);
end;

function TVittixDBGridController.GetSearchBuffer: string;
begin
  Result := FSearch.Buffer;
end;

function TVittixDBGridController.DoKeyPress(var Key: Char): Boolean;
var Grid: TVittixDBGrid;
begin
  Grid := VittixGrid(FGrid);
  if Grid = nil then Exit(False);
  Result := FSearch.KeyPress(Grid, FDataset, Grid.ColumnInfo,
    Grid.IncrementalSearch and (Grid.IncrementalSearchMode <> ismOff),
    Grid.IncrementalSearchMode = ismAuto, Grid.IncrementalSearchTimeout, Key);
end;

procedure TVittixDBGridController.UpdateSearchHint(const AText: string);
begin
  if Assigned(FFooterPanel) then
    FFooterPanel.SetSearchHint(AText);
end;

procedure TVittixDBGridController.UpdateSelectionFooterSync;
var
  Count: Integer;
begin
  if not Assigned(FFooterPanel) or not Assigned(FGrid) then Exit;
  Count := FGrid.SelectedRows.Count;
  if Count <> FLastSelectionCount then
  begin
    FLastSelectionCount := Count;
    if (FAggregationScope = vdsSelectedRows) and not FUpdating and not FAggregationBusy then
    begin
      SetAggregationDirty;
      ScheduleAggregationRefresh;
    end;
    FFooterPanel.Invalidate;
  end;
end;

procedure TVittixDBGridController.DoIncrementalSearch(const SearchText: string;
  Found: Boolean);
begin
  if Assigned(FOnIncrementalSearch) then
    FOnIncrementalSearch(Self, SearchText, Found);
end;

{ ============================================================================= }
{ DATASET EVENTS }
{ ============================================================================= }

{ ============================================================================= }
{ PUBLIC API }
{ ============================================================================= }

procedure TVittixDBGridController.SetIncrementalAggregation(Value: Boolean);
begin
  if FIncrementalAggregation = Value then Exit;
  FIncrementalAggregation := Value;
  if FAggregationEngine <> nil then FAggregationEngine.InvalidateIncremental;
  SetAggregationDirty;
  Refresh;
end;

procedure TVittixDBGridController.AggregationMutation(Sender: TObject);
begin
  SetAggregationDirty;
  Refresh;
  if Assigned(FGrid) then FGrid.Invalidate;
  if Assigned(FFooterPanel) then FFooterPanel.Invalidate;
end;

procedure TVittixDBGridController.SetAggregationDirty;
begin
  FAggregationDirty := True;
end;

procedure TVittixDBGridController.ScheduleAggregationRefresh;
begin
  // Coalesce repeated record-change notifications into one recalculation:
  // the one-shot timer restarts on every notification, so the footer
  // recalculates once at the first idle point after the burst. The timer
  // is created lazily (and owned by this controller) so the design-time
  // path and tests without a message pump never depend on it.
  if FAggDebounceTimer = nil then
  begin
    FAggDebounceTimer := TTimer.Create(Self);
    FAggDebounceTimer.Enabled := False;
    FAggDebounceTimer.Interval := VITTIX_AGG_DEBOUNCE_MS;
    FAggDebounceTimer.OnTimer := AggDebounceTimerExpired;
  end;
  FAggDebounceTimer.Enabled := False; // restart the window
  FAggDebounceTimer.Enabled := True;
end;

procedure TVittixDBGridController.AggDebounceTimerExpired(Sender: TObject);
begin
  FAggDebounceTimer.Enabled := False;
  if FAggregationDirty then
    Refresh;
end;

procedure TVittixDBGridController.Refresh;
begin
  TVittixDBGridDiagnostics.Inc(vdcControllerRefreshCalls);

  if FUpdating or FAggregationBusy then Exit;
  EnsureDatasetBinding;
  if FGrid is TVittixDBGrid then TVittixDBGrid(FGrid).ValidateRowSelection;

  if Assigned(FAggregationEngine) and FAggregationEngine.Calculating then Exit;
  if Assigned(FAggregationEngine) and FAggregationEngine.MutationPending then
  begin
    FAggregationEngine.RecoverPendingMutation;
    SetAggregationDirty;
  end;
  if Assigned(FDataset) and FDataset.ControlsDisabled then Exit;
  if FAggregationScope = vdsSelectedRows then SetAggregationDirty;
  // A plain footer refresh cannot admit a rejected filter scope. Keep all
  // public records empty and dirty until RefreshFiltering succeeds.
  if Assigned(FAggregationEngine) and FAggregationEngine.ExactFilterInvalid then
  begin
    FAggregationEngine.Clear;
    Exit;
  end;

  FAggregationBusy := True;
  try
    if FAggregationDirty and Assigned(FAggregationEngine) and
       Assigned(FDataset) and FDataset.Active and
       not (FDataset.State in dsEditModes) then
    begin
      // Server mode first: one SELECT COUNT/SUM/... against the applied
      // WHERE. Provider failures invalidate and propagate without changing scope.
      if FAggregationScope <> vdsDefault then
      begin
        if not (FAggregationScope in [vdsFilteredDataset, vdsEntireDataset]) or
          not ServerAggregateRefresh then RecalculateScopedAggregation(FAggregationScope);
      end
      else if not ServerAggregateRefresh then
        FAggregationEngine.RefreshIncremental;
      FAggregationDirty := False;
    end;
  finally
    FAggregationBusy := False;
    // Repaint invalid results on exceptional exits as well as success.
    if Assigned(FGrid) then
    begin
      TVittixDBGridDiagnostics.Inc(vdcGridInvalidationRequests);
      FGrid.Invalidate;
      if Assigned(FFooterPanel) then
        FFooterPanel.Invalidate;
    end;
  end;
end;

procedure TVittixDBGridController.GridLayoutChanged;
begin
  if not Assigned(FGrid) then
    Exit;

  if FUpdating then Exit;
  FUpdating := True;
  try
    if Assigned(FFooterPanel) then
    begin
      FFooterPanel.SyncLayout;
      FFooterPanel.Invalidate;
    end;
  finally
    FUpdating := False;
  end;
end;

procedure TVittixDBGridController.Clear;
begin
  ClearFilters;
  if Assigned(FSortEngine) then
    FSortEngine.ClearSorting;
  if FServerSortActive then
  begin
    if Assigned(FProvider) then
      FProvider.ClearSort;
    FServerSortActive := False;
    FSortEngine.ClientApplyEnabled := not FServerFilterActive;
  end;
  SetAggregationDirty;
  Refresh;
  // ClearFilters already raised OnFilterApplied for the filter side.
  if Assigned(FSortEngine) then
    DoAfterSort(nil);
end;

procedure TVittixDBGridController.ApplyState;
var
  SortingApplied: Boolean;
begin
  SortingApplied := False;
  if Assigned(FSortEngine) then
  begin
    // In server mode this routes the ORDER BY instead of writing
    // IndexFieldNames.
    if FServerSortActive or (FilterMode <> vcmClient) then
      RefreshSorting
    else
      FSortEngine.ApplySorting;
    SortingApplied := True;
  end;
  SetAggregationDirty;
  Refresh;
  if SortingApplied then
    DoAfterSort(nil);
end;

function TVittixDBGridController.IsUpdating: Boolean;
begin
  Result := FUpdating;
end;

procedure TVittixDBGridController.SetGlobalSearchIncludeMemo(
  const Value: Boolean);
begin
  if FGlobalSearchIncludeMemo = Value then Exit;
  FGlobalSearchIncludeMemo := Value;
  if Assigned(FFilterEngine) then
    FFilterEngine.GlobalSearchIncludeMemo := Value;
end;

procedure TVittixDBGridController.SetGlobalFilter(const Text: string);
begin
  if not Assigned(FFilterEngine) then
    Exit;

  FFilterEngine.GlobalSearchText := Text;
  RefreshFiltering;
  // When the server provider took the WHERE, the client engine stays off;
  // otherwise the client path applies here (which also fixed the pre-2.0
  // no-op when the engine was already active).
  if not FServerFilterActive then
  begin
    if FFilterEngine.Active and Assigned(FDataSet) and FDataSet.Active then
      FFilterEngine.ApplyFilter
    else
      FFilterEngine.Active := Text <> '';
  end;
  SetAggregationDirty;
  Refresh;
  DoFilterApplied('');
end;

procedure TVittixDBGridController.ClearFilters;
begin
  if not Assigned(FFilterEngine) then
    Exit;

  // Clearing also drops any applied filter set (the engine's Clear removes
  // the OR-groups and the per-column texts) and the server WHERE.
  FFilterEngine.Clear;
  if Assigned(FAggregationEngine) then
    FAggregationEngine.SetExactFilterInvalid(False);
  FActiveFilterSetName := '';
  if FServerFilterActive then
  begin
    if Assigned(FProvider) then
      FProvider.ClearFilter;
    FServerFilterActive := False;
    UpdateServerHint('');
  end;
  SetAggregationDirty;
  Refresh;
  DoFilterApplied('');
end;

procedure TVittixDBGridController.SetColumnAggregation(
  Column: TColumn; Aggregation: TVittixAggregationType);
var
  Info: TVittixDBGridColumnInfo;
begin
  Info := FindInfoByColumn(Column);
  if Assigned(Info) then
  begin
    Info.AggregationType := Aggregation;
    Info.SummaryExpression := '';
    SetAggregationDirty;
    Refresh;
    NotifyLayoutDirty;
  end;
end;

{ ============================================================================= }
{ HELPERS }
{ ============================================================================= }

function TVittixDBGridController.IsReady: Boolean;
begin
  Result :=
    FActive and
    Assigned(FGrid) and
    Assigned(FGrid.DataSource) and
    Assigned(FGrid.DataSource.DataSet) and
    FGrid.DataSource.DataSet.Active;
end;

function TVittixDBGridController.FindInfoByColumn(
  AColumn: TColumn): TVittixDBGridColumnInfo;
var
  I: Integer;
begin
  Result := nil;
  if not Assigned(FGrid) or not Assigned(AColumn) then Exit;

  if AColumn.FieldName = '' then Exit;

  for I := 0 to VittixGrid(FGrid).ColumnInfo.Count - 1 do
    if SameText(VittixGrid(FGrid).ColumnInfo[I].FieldName, AColumn.FieldName) then
      Exit(VittixGrid(FGrid).ColumnInfo[I]);
end;

function TVittixDBGridController.FindColumnByField(AField: TField): TColumn;
var
  I: Integer;
begin
  Result := nil;
  if not Assigned(FGrid) or not Assigned(AField) then
    Exit;

  for I := 0 to FGrid.Columns.Count - 1 do
    if FGrid.Columns[I].Field = AField then
      Exit(FGrid.Columns[I]);
end;

function TVittixDBGridController.FindColumnByFieldName(
  const FieldName: string): TColumn;
var
  I: Integer;
begin
  Result := nil;
  if not Assigned(FGrid) then Exit;
  for I := 0 to FGrid.Columns.Count - 1 do
    if SameText(FGrid.Columns[I].FieldName, FieldName) then
      Exit(FGrid.Columns[I]);
end;

procedure TVittixDBGridController.CaptureLayout(State: TVittixDBGridLayoutState);
var Grid: TVittixDBGrid;
begin
  if (State = nil) or (FGrid = nil) then Exit;
  Grid := VittixGrid(FGrid);
  FPersistence.CaptureColumns(FGrid, Grid.ColumnInfo, State,
    Grid.FooterVisible, Grid.AlternatingRowColors, Grid.AlternateRowColor, FActiveFilterSetName);
  State.Grouping.Assign(Grid.Grouping);
  State.MasterDetail.Assign(Grid.MasterDetail);
  State.SelectionCheckboxes := Grid.SelectionCheckboxes;
  State.FilterRowVisible := Grid.FilterRowVisible;
  State.ColumnBandsVisible := Grid.ColumnBandsVisible;
  State.DataRowLines := Grid.DataRowLines;
  State.AppLayoutVersion := FLayoutSchemaVersion;
end;

procedure TVittixDBGridController.ApplyLayout(State: TVittixDBGridLayoutState);
begin
  if (State = nil) or not Assigned(FGrid) then Exit;
  FUpdating := True;
  FGrid.Columns.BeginUpdate;
  try
    FPersistence.ApplyColumns(FGrid, VittixGrid(FGrid).ColumnInfo, State,
      procedure(Column: TColumn; OldIndex, NewIndex: Integer)
      begin DoColumnMoved(Column, OldIndex, NewIndex) end);
    // Grid visual properties delegate to this controller (single source of
    // truth), so pushing through the grid setters is sufficient.
    VittixGrid(FGrid).FooterVisible := State.FooterVisible;
    VittixGrid(FGrid).AlternatingRowColors := State.AlternatingRowColors;
    VittixGrid(FGrid).AlternateRowColor := State.AlternateRowColor;
    VittixGrid(FGrid).Grouping.Assign(State.Grouping);
    VittixGrid(FGrid).MasterDetail.Assign(State.MasterDetail);
    VittixGrid(FGrid).SelectionCheckboxes := State.SelectionCheckboxes;
    VittixGrid(FGrid).FilterRowVisible := State.FilterRowVisible;
    VittixGrid(FGrid).ColumnBandsVisible := State.ColumnBandsVisible;
    VittixGrid(FGrid).DataRowLines := State.DataRowLines;
    ApplyState;
  finally
    try
      FGrid.Columns.EndUpdate;
    finally
      FUpdating := False;
    end;
  end;
  // Restore the frozen region from the loaded Pinned flags; this must run
  // outside the FUpdating guard so its LayoutChanged can reapply FixedCols.
  VittixGrid(FGrid).RefreshFrozenColumns;
  // Restore the applied filter set when it still exists; unknown names are
  // skipped silently (ApplyFilterSet returns False).
  if State.ActiveFilterSetName <> '' then
    ApplyFilterSet(State.ActiveFilterSetName);
  SetAggregationDirty;
  Refresh;
  GridLayoutChanged;
  // Fire only after the state is fully applied (and FUpdating released) so
  // handlers observe the final layout. ApplyState above already raised
  // OnAfterSort for the restored sort.
  DoAfterApplyLayout;
end;

procedure TVittixDBGridController.SaveLayoutToStream(Stream: TStream);
begin
  if Stream = nil then Exit;
  FPersistence.SaveLayoutToStream(Stream,
    procedure(State: TVittixDBGridLayoutState) begin CaptureLayout(State) end);
end;

procedure TVittixDBGridController.SaveLayoutToFile(const FileName: string);
begin
  FPersistence.SaveLayoutToFile(FileName,
    procedure(State: TVittixDBGridLayoutState) begin CaptureLayout(State) end);
end;

procedure TVittixDBGridController.LoadLayoutFromStream(Stream: TStream);
begin
  if Stream = nil then Exit;
  FPersistence.LoadLayoutFromStream(Stream,
    procedure(State: TVittixDBGridLayoutState) begin ApplyLayout(State) end);
  SyncAutoPersistAfterManualLoad(False, '');
end;

procedure TVittixDBGridController.LoadLayoutFromFile(const FileName: string);
begin
  FPersistence.LoadLayoutFromFile(FileName,
    procedure(State: TVittixDBGridLayoutState) begin ApplyLayout(State) end);
  SyncAutoPersistAfterManualLoad(True, FileName);
end;

{ ============================================================================= }
{ AUTOMATIC RUNTIME LAYOUT PERSISTENCE }
{ ============================================================================= }

// AAllowDestroying: TComponent.Destroying marks every owned component
// csDestroying BEFORE their BeforeDestruction runs (form teardown), so the
// final destroy-time save must not reject that state.
function TVittixDBGridController.CanAutoPersist(AAllowDestroying: Boolean): Boolean;
begin
  Result := FAutoSaveLayout and Assigned(FGrid) and
    not (csDesigning in FGrid.ComponentState) and
    not (csLoading in FGrid.ComponentState) and
    (AAllowDestroying or not (csDestroying in FGrid.ComponentState));
end;

// Only a capture with at least one named column counts: an empty capture
// (closed dataset, dynamic columns already gone) must never overwrite a file.
function TVittixDBGridController.CaptureLayoutBytes: TBytes;
var
  State: TVittixDBGridLayoutState;
  Mem: TBytesStream;
  Storage: IVittixDBGridLayoutStorage;
begin
  Result := nil;
  if not Assigned(FGrid) then Exit;
  State := TVittixDBGridLayoutState.Create;
  try
    CaptureLayout(State);
    if State.Columns.Count = 0 then Exit;
    Storage := TVittixDBGridLayoutJsonStorage.Create;
    Mem := TBytesStream.Create;
    try
      Storage.SaveToStream(State, Mem);
      Result := Copy(Mem.Bytes, 0, Mem.Size); // Bytes is over-allocated
    finally
      Mem.Free;
    end;
  finally
    State.Free;
  end;
end;

procedure TVittixDBGridController.RefreshLayoutSnapshot;
var
  B: TBytes;
begin
  B := CaptureLayoutBytes;
  if Length(B) > 0 then FLayoutSnapshot := B;
end;

// A manual load keeps the auto-persist bookkeeping consistent. When the
// layout came from the auto-save target itself the file already holds it, so
// the byte-diff baseline moves with it. A load from any other source (another
// file, a stream) differs from the target file: keep the old baseline and mark
// the layout dirty so the next auto-save writes it.
procedure TVittixDBGridController.SyncAutoPersistAfterManualLoad(
  AFromFile: Boolean; const ASourceFile: string);
var
  Target: string;
  FromTarget: Boolean;
begin
  if not FLayoutRestored then Exit;
  RefreshLayoutSnapshot;
  Target := FPersistence.ResolveLayoutFileName;
  // An empty file name means "the default target" (see LoadLayoutFromFile).
  FromTarget := AFromFile and (Target <> '') and
    ((ASourceFile = '') or SameText(ExpandFileName(ASourceFile), ExpandFileName(Target)));
  if FromTarget then
  begin
    FLastPersisted := FLayoutSnapshot;
    FLayoutDirty := False;
  end
  else
    NotifyLayoutDirty;
end;

procedure TVittixDBGridController.ApplyLayoutGuarded(State: TVittixDBGridLayoutState);
var
  WasUpdating: Boolean;
begin
  // ApplyLayout ends with FUpdating := False; keep an outer
  // DataSourceChanged guard intact.
  WasUpdating := FUpdating;
  FUpdating := False;
  try
    ApplyLayout(State);
  finally
    FUpdating := WasUpdating;
  end;
end;

// False = a layout file exists but could not be read (never overwrite it).
function TVittixDBGridController.TryAutoLoadLayout: Boolean;
var
  Target: string;
  Applied: Boolean;
begin
  Result := True;
  Target := FPersistence.ResolveLayoutFileName;
  if (Target = '') or not FileExists(Target) then Exit;
  Applied := False;
  try
    FPersistence.LoadLayoutFromFile(Target,
      procedure(State: TVittixDBGridLayoutState)
      begin
        // Stale application revision: discard, keep the baseline defaults.
        if State.AppLayoutVersion <> FLayoutSchemaVersion then Exit;
        ApplyLayoutGuarded(State);
        Applied := True;
      end);
  except
    on Exception do Exit(False); // corrupt/locked file must not break Open
  end;
  if Applied then
  begin
    RefreshLayoutSnapshot;
    FLastPersisted := FLayoutSnapshot;
  end;
end;

function TVittixDBGridController.TryAutoSaveLayout: Boolean;
var
  Target: string;
  Bytes: TBytes;
begin
  Result := False;
  if FAutoPersistBusy then Exit;
  Target := FPersistence.ResolveLayoutFileName;
  if Target = '' then Exit;
  Bytes := CaptureLayoutBytes;
  if Length(Bytes) = 0 then Bytes := FLayoutSnapshot;
  if Length(Bytes) = 0 then Exit;
  if (Length(Bytes) = Length(FLastPersisted)) and
     CompareMem(@Bytes[0], @FLastPersisted[0], Length(Bytes)) and
     FileExists(Target) then
  begin
    FLayoutDirty := False; // unchanged since last save/load: skip the I/O
    Exit(True);
  end;
  FAutoPersistBusy := True;
  try
    try
      FPersistence.SaveBytesToFile(Target, Bytes);
      FLastPersisted := Bytes;
      FLayoutDirty := False;
      Result := True;
    except
      on E: Exception do
      begin
        // Close/destroy paths must not raise; the layout stays dirty.
        if Assigned(FOnLayoutAutoSaveError) then
          try FOnLayoutAutoSaveError(Self, Target, E) except end;
      end;
    end;
  finally
    FAutoPersistBusy := False;
  end;
end;

procedure TVittixDBGridController.AutoPersistOnOpen;
begin
  FLayoutRestored := False;
  FLayoutDirty := False;
  FLayoutSnapshot := nil;
  FLastPersisted := nil;
  if not CanAutoPersist or (FGrid.Columns.Count = 0) then Exit;

  VittixGrid(FGrid).EnsureColumnInfo;
  FreeAndNil(FBaselineLayout); // baseline BEFORE the saved user state loads
  FBaselineLayout := TVittixDBGridLayoutState.Create;
  CaptureLayout(FBaselineLayout);

  if vptOnDataOpen in FPersistTriggers then
    FLayoutRestored := TryAutoLoadLayout
  else
    FLayoutRestored := True;
  if FLayoutRestored then
  begin
    RefreshLayoutSnapshot;
    FLayoutDirty := False;
  end;
end;

procedure TVittixDBGridController.AutoPersistOnClose;
begin
  if Assigned(FAutoSaveTimer) then FAutoSaveTimer.Enabled := False;
  if FLayoutRestored and CanAutoPersist and
     ((vptOnDataClose in FPersistTriggers) or
      (FLayoutDirty and (vptOnColumnChange in FPersistTriggers))) then
    TryAutoSaveLayout;
  FLayoutRestored := False; // the next open reloads
  FLayoutDirty := False;
  FLayoutSnapshot := nil;
end;

procedure TVittixDBGridController.NotifyGridDestroying;
begin
  if Assigned(FAutoSaveTimer) then FAutoSaveTimer.Enabled := False; // flush
  if FLayoutRestored and CanAutoPersist(True) and
     ((vptOnDestroy in FPersistTriggers) or
      (FLayoutDirty and (vptOnColumnChange in FPersistTriggers))) then
    TryAutoSaveLayout;
  FLayoutRestored := False;
end;

procedure TVittixDBGridController.NotifyLayoutDirty;
begin
  if not FLayoutRestored or FUpdating or FAutoPersistBusy or
     not CanAutoPersist then Exit;
  FLayoutDirty := True;
  RefreshLayoutSnapshot;
  if vptOnColumnChange in FPersistTriggers then
    RestartAutoSaveTimer;
end;

procedure TVittixDBGridController.RestartAutoSaveTimer;
begin
  if FAutoSaveDebounceMs = 0 then
  begin
    TryAutoSaveLayout;
    Exit;
  end;
  if FAutoSaveTimer = nil then
  begin
    FAutoSaveTimer := TTimer.Create(Self);
    FAutoSaveTimer.Enabled := False;
    FAutoSaveTimer.OnTimer := AutoSaveTimerExpired;
  end;
  FAutoSaveTimer.Enabled := False; // restart the window
  FAutoSaveTimer.Interval := FAutoSaveDebounceMs;
  FAutoSaveTimer.Enabled := True;
end;

procedure TVittixDBGridController.AutoSaveTimerExpired(Sender: TObject);
begin
  FAutoSaveTimer.Enabled := False;
  if FLayoutRestored and FLayoutDirty and CanAutoPersist then
    TryAutoSaveLayout;
end;

procedure TVittixDBGridController.ApplyBaselineLayout;
begin
  if Assigned(FBaselineLayout) then ApplyLayoutGuarded(FBaselineLayout);
end;

procedure TVittixDBGridController.ResetLayout;
var
  I: Integer;
  Col: TColumn;
  Info: TVittixDBGridColumnInfo;
begin
  if not Assigned(FGrid) then Exit;

  // Freezing is part of the layout: clear it first so the setter's Pinned
  // sync runs before the column resets below.
  VittixGrid(FGrid).UnfreezeAll;
  VittixGrid(FGrid).ColumnBandsVisible := False;
  VittixGrid(FGrid).DataRowLines := 1;
  VittixGrid(FGrid).MasterDetail.Enabled := False;

  FGrid.Columns.BeginUpdate;
  try
    if Assigned(FGrid.DataSource) and Assigned(FGrid.DataSource.DataSet) then
      for I := 0 to FGrid.DataSource.DataSet.Fields.Count - 1 do
      begin
        Col := FindColumnByFieldName(FGrid.DataSource.DataSet.Fields[I].FieldName);
        if Assigned(Col) then Col.Index := Min(I, FGrid.Columns.Count - 1);
      end;
    FGrid.Canvas.Font.Assign(FGrid.Font);
    for I := 0 to FGrid.Columns.Count - 1 do
    begin
      Col := FGrid.Columns[I];
      Col.Visible := True;
      if Assigned(Col.Field) then
        Col.Width := Col.Field.DisplayWidth * FGrid.Canvas.TextWidth('0');
      Info := FindInfoByColumn(Col);
      if Assigned(Info) then
      begin
        Info.AggregationType := vatNone;
        Info.SummaryExpression := '';
        Info.WordWrap := False;
        Info.HeaderBandPath := '';
        Info.FooterText := '';
        Info.CellConditions.Clear;
      end;
    end;
  finally
    FGrid.Columns.EndUpdate;
  end;
  ShowFooter := True;
  if Assigned(FAggregationEngine) then FAggregationEngine.Clear;
  Clear;
  GridLayoutChanged;
end;

procedure TVittixDBGridController.ShowColumnChooser;
begin
  if not Assigned(FGrid) then
    Exit;

  if TVittixDBGridColumnChooserForm.Execute(FGrid) then
  begin
    // Hiding a frozen column must shrink the frozen region accordingly.
    VittixGrid(FGrid).RefreshFrozenColumns;
    SetAggregationDirty;
    Refresh;
    NotifyLayoutDirty;
  end;
end;

{ ============================================================================= }
{ SELECTION COPY (Ctrl+C / Ctrl+Shift+C, routed from TVittixDBGrid.KeyDown) }
{ ============================================================================= }

procedure TVittixDBGridController.CopySelectionToClipboard(
  AIncludeHeaders: Boolean);
var
  Grid: TVittixDBGrid;
  Exporter: TVittixDBGridExporter;
begin
  Grid := VittixGrid(FGrid);
  if not Assigned(Grid) then Exit;

  Exporter := TVittixDBGridExporter.Create(Grid);
  try
    // Full-precision invariant values (unless the exporter's locale opt-out
    // is set), visible columns in grid order, tab-delimited with proper
    // quoting — all owned by the exporter so copy and export never drift.
    Exporter.CopySelectionToClipboard(AIncludeHeaders);
  finally
    Exporter.Free;
  end;
end;

{ ============================================================================= }
{ SERVER-SIDE PROVIDER ROUTING (v2.0) }
{ ============================================================================= }

function TVittixDBGridController.FilterMode: TVittixFilterMode;
begin
  // The grid owns the published property; no grid or a design-time grid
  // means the safe default.
  Result := vcmClient;
  if Assigned(FGrid) and not (csDesigning in FGrid.ComponentState) then
    Result := VittixGrid(FGrid).FilterMode;
end;

function TVittixDBGridController.CollectFieldInfos: TArray<TVittixSQLFieldInfo>;
var
  I: Integer;
  Col: TColumn;
begin
  SetLength(Result, 0);
  if not Assigned(FDataset) or not FDataset.Active then
    Exit;
  for I := 0 to FDataset.Fields.Count - 1 do
  begin
    SetLength(Result, Length(Result) + 1);
    Result[High(Result)].Name := FDataset.Fields[I].FieldName;
    Result[High(Result)].DataType := FDataset.Fields[I].DataType;
    // Mirror the client global-search visibility rule
    // (FilterEngine.IsFieldVisible): a field whose column is hidden does
    // not participate in the server global search.
    Col := FindColumnByFieldName(FDataset.Fields[I].FieldName);
    Result[High(Result)].Hidden := Assigned(Col) and (not Col.Visible);
  end;
end;

function TVittixDBGridController.CollectSortColumns: TArray<TVittixSortColumn>;
var
  Infos: TArray<TVittixDBGridColumnInfo>;
  I, J, Count: Integer;
  Info: TVittixDBGridColumnInfo;
begin
  // Same ordering rule as the client sort engine: SortIndex ascending.
  SetLength(Infos, 0);
  if Assigned(FGrid) then
    for I := 0 to VittixGrid(FGrid).ColumnInfo.Count - 1 do
      if VittixGrid(FGrid).ColumnInfo[I].SortOrder <> vsoNone then
      begin
        SetLength(Infos, Length(Infos) + 1);
        Infos[High(Infos)] := VittixGrid(FGrid).ColumnInfo[I];
      end;
  for I := 1 to High(Infos) do
    for J := I downto 1 do
      if Infos[J].SortIndex < Infos[J - 1].SortIndex then
      begin
        Info := Infos[J];
        Infos[J] := Infos[J - 1];
        Infos[J - 1] := Info;
      end;

  SetLength(Result, Length(Infos));
  Count := 0;
  for I := 0 to High(Infos) do
  begin
    Result[Count].FieldName := Infos[I].FieldName;
    Result[Count].Descending := Infos[I].SortOrder = vsoDesc;
    Inc(Count);
  end;
end;

procedure TVittixDBGridController.DoProviderFallback(const AReason: string);
begin
  if Assigned(FOnProviderFallback) then
    FOnProviderFallback(Self, AReason);
end;

procedure TVittixDBGridController.DoProviderError(E: Exception;
  var Handled: Boolean);
begin
  if Assigned(FOnProviderError) then
    FOnProviderError(Self, E, Handled);
end;

procedure TVittixDBGridController.UpdateServerHint(const AText: string);
begin
  if Assigned(FFooterPanel) then
    FFooterPanel.SetServerHint(AText);
end;

procedure TVittixDBGridController.ApplyClientFiltering;
begin
  // The client engine takes over with the same texts (the per-column Info
  // texts and the stored groups stay in place).
  if FUpdating then Exit;
  if Assigned(FFilterEngine) and
     Assigned(FDataset) and FDataset.Active then
  begin
    FUpdating := True;
    try
    if not FFilterEngine.Active then
      FFilterEngine.Active := True
    else
      FFilterEngine.ApplyFilter;
    if Assigned(FAggregationEngine) then
      FAggregationEngine.SetExactFilterInvalid(False);
    finally
      FUpdating := False;
    end;
    SetAggregationDirty;
    Refresh;
  end;
end;

procedure TVittixDBGridController.RestoreClientFiltering(
  const AReason: string; AFireFallback: Boolean);
begin
  if FServerFilterActive then
  begin
    if Assigned(FProvider) then
      FProvider.ClearFilter;
    FServerFilterActive := False;
  end;
  ApplyClientFiltering;
  SetAggregationDirty;
  Refresh;

  if AReason <> '' then
    UpdateServerHint('Client filter (fallback)')
  else
    UpdateServerHint('');
  if AFireFallback and (AReason <> '') then
    DoProviderFallback(AReason);
end;

procedure TVittixDBGridController.DeactivateServerState;
begin
  // Mode switched back to client (or teardown): everything back to the
  // application's original SQL and the client engine.
  if Assigned(FProvider) then
    FProvider.RestoreOriginal;
  FServerFilterActive := False;
  FServerSortActive := False;
  if Assigned(FSortEngine) then
    FSortEngine.ClientApplyEnabled := True;
  UpdateServerHint('');
end;

procedure TVittixDBGridController.SetProvider(const Value: IVittixDataProvider);
begin
  if FProvider = Value then Exit;

  // A provider swap while the server path is live must not leave the old
  // wrapper SQL on the dataset.
  if FServerFilterActive or FServerSortActive then
  begin
    if Assigned(FProvider) then
      FProvider.RestoreOriginal;
    FServerFilterActive := False;
    FServerSortActive := False;
    if Assigned(FSortEngine) then
      FSortEngine.ClientApplyEnabled := True;
    ApplyClientFiltering;
    UpdateServerHint('');
  end;
  FProvider := Value;
end;

procedure TVittixDBGridController.ApplyExactServerFiltering(
  const AGroups: TVittixFilterConditionGroups; const AGlobalSearch: string);
var
  ExactProvider: IVittixExactFilterProvider;
  Provider: IVittixDataProvider;
  Source: TDataSet;
  Fields: TArray<TVittixSQLFieldInfo>;
  Reason: string;
begin
  try
    Provider := FProvider;
    Source := FDataset;
    if not Supports(Provider, IVittixExactFilterProvider, ExactProvider) then
      raise EVittixExactFilterError.Create(
        'The provider does not implement exact server filtering');
    if Assigned(FOnValidateFilter) or
      (Assigned(FFilterEngine) and FFilterEngine.HasApplicationFilter) then
      raise EVittixExactFilterError.Create(
        'Application filter callbacks/refinements require client evaluation');
    if not Provider.CanHandle(Source) then
      raise EVittixExactFilterError.Create(Provider.GetLastFallbackReason);
    Fields := CollectFieldInfos;
    if not ExactProvider.CanApplyExactFilter(AGroups, AGlobalSearch, Fields, Reason) then
      raise EVittixExactFilterError.Create(Reason);
    // Suppress intermediate close/open and hook-detach refreshes. The
    // completed provider scope becomes authoritative before totals resume.
    FUpdating := True;
    FAggregationBusy := True;
    try
      if Assigned(FFilterEngine) then FFilterEngine.Active := False;
      if not ExactProvider.ApplyExactFilter(AGroups, AGlobalSearch, Fields) then
        raise EVittixExactFilterError.Create(Provider.GetLastFallbackReason);
      if (FProvider <> Provider) or (FDataset <> Source) or
        (FDataLink.DataSet <> Source) or not Source.Active then
        raise EVittixExactFilterError.Create('Dataset/provider changed during exact filter apply');
      FServerFilterActive := True;
      if Assigned(FAggregationEngine) then
        FAggregationEngine.SetExactFilterInvalid(False);
      SetAggregationDirty;
      UpdateServerHint('Exact server filter (' + Provider.GetDialectName + ')');
    finally
      FAggregationBusy := False;
      FUpdating := False;
    end;
  except
    ExactFilterInvalid(Self);
    raise;
  end;
end;

procedure TVittixDBGridController.RefreshFiltering;
var
  Groups, ColumnGroup: TVittixFilterConditionGroups;
  GlobalSearch: string;
  Mode: TVittixFilterMode;
  Reason: string;
  Handled: Boolean;
  HasCondition, Applied: Boolean;
  G, C: Integer;
begin
  if FUpdating then Exit;
  EnsureDatasetBinding;
  if (FGrid is TVittixDBGrid) and (VittixGrid(FGrid).DetailView <> nil) then
    VittixGrid(FGrid).DetailView.InvalidateRows;

  Mode := FilterMode;
  if Mode = vcmClient then
  begin
    if FServerFilterActive or FServerSortActive then
    begin
      DeactivateServerState;
      ApplyClientFiltering;
      SetAggregationDirty;
      Refresh;
    end
    else
      // Pure client mode: keep the engine in step with the active
      // conditions (column texts, stored groups, global search).
      ApplyClientFiltering;
    Exit;
  end;

  // A running edit defers the re-query exactly like the aggregation
  // refresh does; DataLinkRecordChanged routes it after the post/cancel.
  if Assigned(FDataset) and (FDataset.State in dsEditModes) then
  begin
    FPendingServerRoute := True;
    Exit;
  end;
  FPendingServerRoute := False;

  if not (Assigned(FDataset) and FDataset.Active) then
    Exit;

  // Conditions: an applied filter set's groups win; otherwise the classic
  // per-column texts form one AND-group.
  Groups := nil;
  GlobalSearch := '';
  if Assigned(FFilterEngine) then
  begin
    Groups := FFilterEngine.GetStoredGroups;
    if Length(Groups) = 0 then
      Groups := FFilterEngine.GetColumnConditions;
    GlobalSearch := FFilterEngine.GlobalSearchText;
  end;

  HasCondition := GlobalSearch <> '';
  if not HasCondition then
    for G := 0 to High(Groups) do
      for C := 0 to High(Groups[G]) do
        if Trim(Groups[G][C].FilterText) <> '' then
        begin
          HasCondition := True;
          Break;
        end;

  if HasCondition and (FFilterNumericMode = vfnExact) then
  begin
    ApplyExactServerFiltering(Groups, GlobalSearch);
    Exit;
  end;

  if not HasCondition then
  begin
    // Nothing to filter: drop the server WHERE (sort survives) and let
    // the client side be the no-filter baseline.
    if FServerFilterActive then
    begin
      if Assigned(FProvider) then
        FProvider.ClearFilter;
      FServerFilterActive := False;
    end;
    ApplyClientFiltering;
    UpdateServerHint('');
    Exit;
  end;

  if FProvider = nil then
  begin
    if Mode = vcmServer then
      RestoreClientFiltering('no provider assigned', True)
    else
      RestoreClientFiltering('', False);
    Exit;
  end;

  if not FProvider.CanHandle(FDataset) then
  begin
    Reason := FProvider.GetLastFallbackReason;
    if Reason = '' then
      Reason := 'the provider cannot handle this dataset';
    RestoreClientFiltering(Reason, True);
    Exit;
  end;

  // The client validation hook belongs to the client engine; server mode
  // would silently skip it, so those setups stay client-side.
  if Assigned(FOnValidateFilter) then
  begin
    RestoreClientFiltering(
      'an OnValidateFilter hook requires client-side evaluation', True);
    Exit;
  end;

  try
    FUpdating := True; FAggregationBusy := True;
    try
      if Assigned(FFilterEngine) then FFilterEngine.Active := False;
      Applied := FProvider.ApplyFilter(Groups, GlobalSearch, CollectFieldInfos);
      if Applied then
      begin
        FServerFilterActive := True;
        if Assigned(FAggregationEngine) then FAggregationEngine.SetExactFilterInvalid(False);
        SetAggregationDirty;
        UpdateServerHint('Server filter (' + FProvider.GetDialectName + ')');
      end;
    finally FAggregationBusy := False; FUpdating := False end;
    if not Applied then RestoreClientFiltering(FProvider.GetLastFallbackReason, True);
  except
    on E: Exception do
    begin
      if Mode = vcmAuto then
      begin
        // Auto mode degrades to the client engine instead of raising
        // through the grid event handlers - the fallback event carries
        // the failure (failing wrap, dead connection, ...).
        RestoreClientFiltering('error: ' + E.Message, True);
        Exit;
      end;
      Handled := False;
      DoProviderError(E, Handled);
      if not Handled then
        raise;
      RestoreClientFiltering('error: ' + E.Message, True);
    end;
  end;
end;

procedure TVittixDBGridController.RefreshSorting;
var
  Columns: TArray<TVittixSortColumn>;
  Fields: TArray<TVittixSQLFieldInfo>;
  Mode: TVittixFilterMode;
  Reason: string;
  Handled, Applied: Boolean;
begin
  if FUpdating or not Assigned(FSortEngine) then Exit;
  if (FGrid is TVittixDBGrid) and (VittixGrid(FGrid).DetailView <> nil) then
    VittixGrid(FGrid).DetailView.InvalidateRows;

  Mode := FilterMode;
  Columns := CollectSortColumns;
  Fields := CollectFieldInfos;

  if (Mode = vcmClient) or (FProvider = nil) or
     (not FServerSortActive and not FServerFilterActive and
      (Mode = vcmAuto) and (Length(Columns) > 0) and
      not FProvider.CanHandle(FDataset)) then
  begin
    // Client path. An active server sort is torn down first.
    if FServerSortActive then
    begin
      FProvider.ClearSort;
      FServerSortActive := False;
    end;
    FSortEngine.ClientApplyEnabled := True;
    FSortEngine.ApplySorting;
    Exit;
  end;

  // Server path. ApplySorting is a no-op while ClientApplyEnabled is off,
  // so both entry points (ToggleSort, ApplyState) can call here safely.
  if Length(Columns) = 0 then
  begin
    if FServerSortActive then
    begin
      FProvider.ClearSort;
      FServerSortActive := False;
      FSortEngine.ClientApplyEnabled := FServerFilterActive;
    end;
    Exit;
  end;

  // A client sort may have left IndexFieldNames on the dataset; it would
  // re-sort the re-opened result client-side and override the ORDER BY.
  if (GetPropInfo(FDataset.ClassInfo, 'IndexFieldNames') <> nil) and
     (GetPropValue(FDataset, 'IndexFieldNames', True) <> '') then
  begin
    FDataset.DisableControls;
    try
      SetPropValue(FDataset, 'IndexFieldNames', '');
    finally
      FDataset.EnableControls;
    end;
  end;

  try
    FUpdating := True; FAggregationBusy := True;
    try Applied := FProvider.ApplySort(Columns, Fields)
    finally FAggregationBusy := False; FUpdating := False end;
    if Applied then
    begin
      FServerSortActive := True;
      FSortEngine.ClientApplyEnabled := False;
    end
    else
    begin
      Reason := FProvider.GetLastFallbackReason;
      FSortEngine.ClientApplyEnabled := True;
      FSortEngine.ApplySorting;
      if Mode = vcmAuto then
        FSortEngine.ClientApplyEnabled := False;
      DoProviderFallback(Reason);
    end;
  except
    on E: Exception do
    begin
      // The failed re-query closed the dataset, which tears the engines
      // down through the data link - FSortEngine can be nil here. The
      // rollback also removed the provider's ORDER BY from the dataset,
      // so the server no longer owns the sort.
      FServerSortActive := False;
      if Mode = vcmAuto then
      begin
        // Auto mode falls back to the client sort exactly like the
        // declined-apply path above; the re-raise handling of OnProviderError
        // stays a vcmServer concern.
        if Assigned(FSortEngine) then
        begin
          FSortEngine.ClientApplyEnabled := True;
          FSortEngine.ApplySorting;
          FSortEngine.ClientApplyEnabled := False;
        end;
        DoProviderFallback('error: ' + E.Message);
        Exit;
      end;
      Handled := False;
      DoProviderError(E, Handled);
      if not Handled then
        raise;
      if Assigned(FSortEngine) then
      begin
        FSortEngine.ClientApplyEnabled := True;
        FSortEngine.ApplySorting;
      end;
    end;
  end;
end;

function TVittixDBGridController.HasGridFilterConditions: Boolean;
var Groups: TVittixFilterConditionGroups; G, C: Integer;
begin
  Result := False;
  if FFilterEngine = nil then Exit;
  if FFilterEngine.GlobalSearchText <> '' then Exit(True);
  Groups := FFilterEngine.GetStoredGroups;
  if Length(Groups) = 0 then Groups := FFilterEngine.GetColumnConditions;
  for G := 0 to High(Groups) do
    for C := 0 to High(Groups[G]) do
      if Trim(Groups[G][C].FilterText) <> '' then Exit(True);
end;

function TVittixDBGridController.OpenDataScope(AScope: TVittixDataScope;
  const AContinue: TFunc<Boolean>): TDataSet;
var
  ScopeProvider: IVittixDataScopeProvider;
  View, Captured: TDataSet;
  LocalFilter: TVittixDBGridFilterEngine;
  Marks: TArray<TBookmark>;
  Reason: string;
  I: Integer;
  WasUpdating, WasBusy, Independent: Boolean;
  SourceField, TargetField: TField;
  procedure CopyDisplayFields;
  var K: Integer; Source, Target: TField;
  begin
    for K := 0 to FDataset.FieldCount - 1 do
    begin
      Source := FDataset.Fields[K]; Target := View.FindField(Source.FieldName);
      if Target = nil then Continue;
      if (Source is TNumericField) and (Target is TNumericField) then
        TNumericField(Target).DisplayFormat := TNumericField(Source).DisplayFormat
      else if (Source is TDateTimeField) and (Target is TDateTimeField) then
        TDateTimeField(Target).DisplayFormat := TDateTimeField(Source).DisplayFormat
      else if (Source is TSQLTimeStampField) and (Target is TSQLTimeStampField) then
        TSQLTimeStampField(Target).DisplayFormat := TSQLTimeStampField(Source).DisplayFormat;
      if (Source is TBooleanField) and (Target is TBooleanField) then
        TBooleanField(Target).DisplayValues := TBooleanField(Source).DisplayValues;
    end;
  end;
begin
  Result := nil;
  if FOpeningScope then raise EVittixDataScopeError.Create('A scope acquisition is already running');
  EnsureDatasetBinding;
  if (FDataset = nil) or not FDataset.Active then raise EVittixDataScopeError.Create('Scope source is not active');
  if FDataset.State in dsEditModes then raise EVittixDataScopeError.Create('Post or cancel the edit before a scoped operation');
  if (FAggregationEngine <> nil) and FAggregationEngine.ExactFilterInvalid and
    (AScope <> vdsEntireDataset) then
    raise EVittixDataScopeError.Create('Correct and reapply the invalid filter before a scoped operation');
  if (AScope = vdsSelectedRows) and (FGrid is TVittixDBGrid) then
    TVittixDBGrid(FGrid).ValidateRowSelection;
  if AScope = vdsDefault then AScope := vdsCurrentPage;
  WasUpdating := FUpdating; WasBusy := FAggregationBusy;
  FOpeningScope := True; FUpdating := True; FAggregationBusy := True;
  View := nil; LocalFilter := nil; Independent := False;
  try
    if AScope in [vdsCurrentPage, vdsSelectedRows] then
    begin
      if AScope = vdsSelectedRows then
      begin
        SetLength(Marks, FGrid.SelectedRows.Count);
        for I := 0 to High(Marks) do Marks[I] := Copy(FGrid.SelectedRows.Items[I]);
      end;
      View := VittixCaptureDataScope(FDataset, AScope, Marks, AContinue);
    end
    else
    begin
      if Supports(FProvider, IVittixDataScopeProvider, ScopeProvider) then
      begin
        Independent := True;
        if not ScopeProvider.OpenDataScope(FDataset, AScope, AContinue, View, Reason) then
          raise EVittixDataScopeError.Create(Reason);
      end
      else if Supports(FDataset, IVittixDataScopeProvider, ScopeProvider) then
      begin
        Independent := True;
        if not ScopeProvider.OpenDataScope(FDataset, AScope, AContinue, View, Reason) then
          raise EVittixDataScopeError.Create(Reason);
      end
      else
      begin
        // Unknown dataset families cannot prove that a loaded buffer is the
        // entire source. Native client containers are intrinsically complete.
        if not ((FDataset.ClassType = TClientDataSet) or
          (FDataset.QualifiedClassName = 'FireDAC.Comp.Client.TFDMemTable')) then
          raise EVittixDataScopeError.Create('Full-dataset scope requires a scope-capable provider/dataset');
        View := VittixCaptureDataScope(FDataset, AScope, nil, AContinue);
      end;
      if View = nil then raise EVittixDataScopeError.Create('Scope provider returned no dataset');
      CopyDisplayFields;
      if AScope = vdsFilteredDataset then
      begin
        if Independent and Assigned(FFilterEngine) and FFilterEngine.HasApplicationFilter then
          raise EVittixDataScopeError.Create('Application dataset refinements cannot be replayed on an independent scope');
        if not FServerFilterActive and HasGridFilterConditions then
        begin
          for I := 0 to FDataset.FieldCount - 1 do
          begin
            SourceField := FDataset.Fields[I];
            if (SourceField.FieldKind <> fkData) or Assigned(SourceField.OnGetText) then
              raise EVittixDataScopeError.Create('Scoped filtering requires stored fields without display callbacks');
            TargetField := View.FindField(SourceField.FieldName);
            if Assigned(TargetField) and (SourceField is TNumericField) and (TargetField is TNumericField) then
              TNumericField(TargetField).DisplayFormat := TNumericField(SourceField).DisplayFormat;
          end;
          LocalFilter := TVittixDBGridFilterEngine.Create(View, VittixGrid(FGrid).ColumnInfo);
          LocalFilter.NumericMode := FFilterNumericMode;
          LocalFilter.GlobalSearchIncludeMemo := FGlobalSearchIncludeMemo;
          LocalFilter.OnValidateFilter := FOnValidateFilter;
          LocalFilter.SetFilterGroups(FFilterEngine.GetStoredGroups);
          LocalFilter.GlobalSearchText := FFilterEngine.GlobalSearchText;
          LocalFilter.IsFieldVisible :=
            function(AFieldName: string): Boolean
            var Col: TColumn;
            begin
              Col := FindColumnByFieldName(AFieldName);
              Result := (Col = nil) or Col.Visible;
            end;
          LocalFilter.Active := True;
          Captured := VittixCaptureDataScope(View, vdsFilteredDataset, nil, AContinue);
          FreeAndNil(LocalFilter);
          View.Free;
          View := Captured;
        end;
      end;
    end;
    CopyDisplayFields;
    Result := View;
    View := nil;
  finally
    try LocalFilter.Free
    finally
      try View.Free
      finally
        FAggregationBusy := WasBusy; FUpdating := WasUpdating; FOpeningScope := False;
      end;
    end;
  end;
end;

procedure TVittixDBGridController.SetAggregationScope(Value: TVittixDataScope);
begin
  if FAggregationScope = Value then Exit;
  FAggregationScope := Value;
  if FAggregationEngine <> nil then FAggregationEngine.Clear;
  SetAggregationDirty;
  if FActive then Refresh;
end;

procedure TVittixDBGridController.RecalculateScopedAggregation(AScope: TVittixDataScope);
var
  View: TDataSet;
  Columns: TVittixDBGridColumns;
  Calculation: TVittixDBGridAggregationEngine;
  Exact: TArray<TVittixExactAggResult>;
  I: Integer;
  Generation: UInt64;
  Field: TField;
  HasRequests: Boolean;
begin
  FAggregationEngine.Clear;
  Generation := FDataScopeGeneration;
  View := nil; Columns := nil; Calculation := nil;
  try
    Columns := TVittixDBGridColumns.Create(nil);
    Columns.Assign(VittixGrid(FGrid).ColumnInfo);
    TVittixDBGridAggregationEngine.ValidateSummarySources(FDataset, Columns);
    HasRequests := False;
    for I := 0 to Columns.Count - 1 do
      if Columns[I].SummaryExpression <> '' then HasRequests := True
      else if Columns[I].AggregationType <> vatNone then
      begin
        HasRequests := True;
        Field := FDataset.FindField(Columns[I].FieldName);
        if (Field = nil) or (Field.FieldKind <> fkData) then
          raise EVittixDataScopeError.Create('Scoped aggregation requires stored source fields');
        if (FAggregationNumericMode = vanExact) and
          (Columns[I].AggregationType <> vatCount) and not IsTrustedStoredNumericField(Field) then
          raise EVittixDataScopeError.Create('Scoped exact aggregation requires trusted native numeric sources');
      end;
    if not HasRequests then Exit;
    View := OpenDataScope(AScope);
    Calculation := TVittixDBGridAggregationEngine.Create(View, Columns);
    Calculation.NumericMode := FAggregationNumericMode;
    Calculation.ExactAvgOutputScale := FExactAvgOutputScale;
    Calculation.Recalculate;
    if (FDataScopeGeneration <> Generation) or (Columns.Count <> VittixGrid(FGrid).ColumnInfo.Count) then
      raise EVittixDataScopeError.Create('Scope changed during calculation');
    for I := 0 to Columns.Count - 1 do
      if not SameText(Columns[I].FieldName, VittixGrid(FGrid).ColumnInfo[I].FieldName) or
        (Columns[I].AggregationType <> VittixGrid(FGrid).ColumnInfo[I].AggregationType) or
        (Columns[I].SummaryExpression <> VittixGrid(FGrid).ColumnInfo[I].SummaryExpression) then
        raise EVittixDataScopeError.Create('Aggregate mapping changed during calculation');
    if FAggregationNumericMode = vanExact then
    begin
      SetLength(Exact, Columns.Count);
      for I := 0 to Columns.Count - 1 do
      begin
        Exact[I].FieldName := Columns[I].FieldName;
        Exact[I].AggType := Columns[I].AggregationType;
        Exact[I].Result := Calculation.GetExactAggregation(Columns[I]);
      end;
      FAggregationEngine.ApplyExactProviderResults(Exact);
    end
    else
      for I := 0 to Columns.Count - 1 do VittixGrid(FGrid).ColumnInfo[I].Aggregation := Columns[I].Aggregation;
    for I := 0 to Columns.Count - 1 do
      if Columns[I].SummaryExpression <> '' then
        FAggregationEngine.ApplySummaryResult(VittixGrid(FGrid).ColumnInfo[I],
          Columns[I].SummaryExpression, Calculation.GetExactAggregation(Columns[I]), Calculation.GetSummaryError(Columns[I]));
  finally Calculation.Free; Columns.Free; View.Free end;
end;

function TVittixDBGridController.ServerAggregateRefresh: Boolean;
var
  Requests: TArray<TVittixAggRequest>;
  Results: TArray<TVittixAggResult>;
  I: Integer;
  Info: TVittixDBGridColumnInfo;
  Completed: TArray<TVittixAggregation>;
  LegacyRequests: TArray<TVittixAggRequest>;
  Used: TArray<Boolean>;
  Targets: TArray<TVittixDBGridColumnInfo>;
  Source: TDataSet;
  Engine: TVittixDBGridAggregationEngine;
  Provider: IVittixDataProvider;
  Generation: UInt64;
  Match, K: Integer;
  Present: Boolean;
  Field: TField;
  ExactProvider: IVittixExactAggregateProvider;
  ScopedProvider: IVittixScopedAggregateProvider;
  UseScoped, ExplicitScope: Boolean;
  OperationScope: TVittixDataScope;
  ScopeReason: string;
  ExactResults: TArray<TVittixExactAggResult>;
  ExactRequests: TArray<TVittixAggRequest>;
  ExactAcc: TVittixExactAccumulator;
  J: Integer;

  procedure CheckScope;
  begin
    if (FDataset <> Source) or (FAggregationEngine <> Engine) or
       (FProvider <> Provider) or (FDataScopeGeneration <> Generation) then
      raise EVittixProviderError.Create('Aggregate scope changed during provider execution');
  end;
begin
  // Server-side footer aggregates: one SELECT COUNT/SUM/... against the
  // same WHERE the provider applied. A failed authoritative server scope
  // must never be replaced by a possibly limited client fetch.
  Result := False;
  if (FAggregationEngine <> nil) and FAggregationEngine.HasSummaryExpressions then
  begin
    if (FilterMode <> vcmClient) or FServerFilterActive or
      ((FProvider <> nil) and (FAggregationScope in [vdsFilteredDataset, vdsEntireDataset])) then
    begin
      FAggregationEngine.Clear;
      raise EVittixDataScopeError.Create('Summary expressions require an explicit client/current-page or selected scope');
    end;
    Exit;
  end;
  if FProvider = nil then Exit;
  SetLength(Requests, 0);
  SetLength(Targets, 0);
  if Assigned(FGrid) then
    for I := 0 to VittixGrid(FGrid).ColumnInfo.Count - 1 do
    begin
      Info := VittixGrid(FGrid).ColumnInfo[I];
      if Info.AggregationType <> vatNone then
      begin
        SetLength(Requests, Length(Requests) + 1);
        Requests[High(Requests)].FieldName := Info.FieldName;
        Requests[High(Requests)].AggType := Info.AggregationType;
        SetLength(Targets, Length(Requests));
        Targets[High(Targets)] := Info;
      end;
    end;
  if Length(Requests) = 0 then
    Exit(False);

  ExplicitScope := FAggregationScope in [vdsFilteredDataset, vdsEntireDataset];
  OperationScope := FAggregationScope;
  if not ExplicitScope then OperationScope := vdsFilteredDataset;
  UseScoped := Supports(FProvider, IVittixScopedAggregateProvider, ScopedProvider) and
    ((ExplicitScope and ((OperationScope = vdsEntireDataset) or FServerFilterActive or not HasGridFilterConditions)) or
     (not ExplicitScope and not FServerFilterActive and (FilterMode <> vcmClient) and not HasGridFilterConditions));
  if ExplicitScope and not UseScoped then Exit;
  if not FServerFilterActive and not UseScoped then Exit;
  if (OperationScope = vdsFilteredDataset) and Assigned(FFilterEngine) and FFilterEngine.HasApplicationFilter then
  begin
    FAggregationEngine.Clear;
    raise EVittixDataScopeError.Create('Application filters require an explicit local/current-page scope');
  end;
  if UseScoped and not ScopedProvider.CanAggregateScope(FDataset, OperationScope, ScopeReason) then
  begin
    // Select the independent full-cursor plan before executing any SQL. A
    // failed aggregate execution never changes plan or substitutes page rows.
    RecalculateScopedAggregation(OperationScope);
    Exit(True);
  end;

  TVittixDBGridDiagnostics.Inc(vdcServerAggregateCalls);

  Source := FDataset;
  Engine := FAggregationEngine;
  Provider := FProvider;
  Generation := FDataScopeGeneration;
  if Assigned(FAggregationEngine) and
     (FAggregationEngine.NumericMode = vanExact) then
  begin
    FAggregationEngine.Clear;
    try
      if UseScoped or Supports(FProvider, IVittixExactAggregateProvider) then
      begin
        if not UseScoped then ExactProvider := FProvider as IVittixExactAggregateProvider;
        // Request exact SUM/count metadata so the engine's selected AVG
        // scale and half-even policy also apply to server results. The
        // existing provider interface and direct-provider AVG stay intact.
        ExactRequests := Copy(Requests);
        for I := 0 to High(ExactRequests) do
          if ExactRequests[I].AggType = vatAvg then
            ExactRequests[I].AggType := vatSum;
        if UseScoped then
          Present := ScopedProvider.FetchScopedExactAggregates(OperationScope, ExactRequests, ExactResults)
        else Present := ExactProvider.FetchExactAggregates(ExactRequests, ExactResults);
        if Present then
        begin
          CheckScope;
          for I := 0 to High(Requests) do
            if Requests[I].AggType = vatAvg then
              for J := 0 to High(ExactResults) do
                if SameText(ExactResults[J].FieldName, Requests[I].FieldName) and
                   (ExactResults[J].AggType = vatSum) then
                begin
                  if ExactResults[J].Result.Status = veasValid then
                  begin
                    ExactAcc.Clear;
                    case ExactResults[J].Result.Kind of
                      veakInt64: ExactAcc.AddInt(Int64(ExactResults[J].Result.Value));
                      veakCurrency: ExactAcc.AddCurrency(Currency(ExactResults[J].Result.Value));
                      veakDecimal: ExactAcc.AddBcd(VarToBcd(ExactResults[J].Result.Value));
                      veakApproximate: ExactAcc.AddApprox(Double(ExactResults[J].Result.Value));
                    else
                      ExactAcc.MarkUnsupported;
                    end;
                    ExactAcc.SetCounts(ExactResults[J].Result.NonNullCount,
                      ExactResults[J].Result.NullCount);
                    ExactResults[J].Result := ExactAcc.Finish(3, FExactAvgOutputScale);
                  end;
                  ExactResults[J].AggType := vatAvg;
                  Break;
                end;
          FAggregationEngine.ApplyExactProviderResults(ExactResults);
          Result := True;
          Exit;
        end;
      end;
    except
      // A failed server scope must never be replaced by a possibly partial
      // local fetch. Keep dirty for retry and preserve the original error.
      if Assigned(FAggregationEngine) then FAggregationEngine.Clear;
      raise;
    end;
    FAggregationEngine.MarkExactProviderUnsupported;
    // This is a final result, not permission for Refresh to publish a
    // client aggregate for a provider whose exact capability is unknown.
    Exit(True);
  end;

  FAggregationEngine.Clear;
  LegacyRequests := Copy(Requests);
  for I := 0 to High(LegacyRequests) do
    if LegacyRequests[I].AggType = vatAvg then LegacyRequests[I].AggType := vatSum;
  if UseScoped then
    Present := ScopedProvider.FetchScopedAggregates(OperationScope, LegacyRequests, Results)
  else Present := Provider.FetchAggregates(LegacyRequests, Results);
  if not Present then
    raise EVittixProviderError.Create('Provider cannot supply aggregates for the authoritative server scope');
  CheckScope;
  if Length(Results) <> Length(Requests) then
    raise EVittixProviderError.Create('Incomplete provider aggregate results');
  SetLength(Used, Length(Results));
  SetLength(Completed, Length(Requests));
  for I := 0 to High(Requests) do
  begin
    Present := False;
    for K := 0 to VittixGrid(FGrid).ColumnInfo.Count - 1 do
      if VittixGrid(FGrid).ColumnInfo[K] = Targets[I] then
      begin
        Present := SameText(Targets[I].FieldName, Requests[I].FieldName) and
          (Targets[I].AggregationType = Requests[I].AggType);
        Break;
      end;
    if not Present then
      raise EVittixProviderError.Create('Aggregate columns changed during provider execution');
    Match := -1;
    for J := 0 to High(Results) do
      if not Used[J] and SameText(Results[J].FieldName, LegacyRequests[I].FieldName) and
         (Results[J].AggType = LegacyRequests[I].AggType) then
      begin
        Match := J;
        Break;
      end;
    if Match < 0 then raise EVittixProviderError.Create('Missing provider aggregate mapping');
    Used[Match] := True;
    if (Results[Match].Count < 0) or (Results[Match].NullCount < 0) or
       (Results[Match].NullCount > Results[Match].Count) then
      raise EVittixProviderError.Create('Invalid provider aggregate counts');
    Field := FDataset.FindField(Requests[I].FieldName);
    Completed[I] := TVittixDBGridAggregationEngine.MapLegacyProviderValue(
      Field, Requests[I].AggType, Results[Match].Value,
      Int64(Results[Match].Count) - Results[Match].NullCount, Results[Match].NullCount);
  end;
  // No public record changes until all values, counts and mappings succeeded.
  for I := 0 to High(Completed) do Targets[I].Aggregation := Completed[I];
  Result := True;
end;

{ ============================================================================= }
{ SAVED FILTER SETS }
{ ============================================================================= }

function TVittixDBGridController.GetLayoutStorageFileName: string;
begin Result := FPersistence.LayoutStorageFileName end;

procedure TVittixDBGridController.SetLayoutStorageFileName(const Value: string);
begin FPersistence.LayoutStorageFileName := Value end;

function TVittixDBGridController.GetPersistenceRootPath: string;
begin Result := FPersistence.PersistenceRootPath end;

procedure TVittixDBGridController.SetPersistenceRootPath(const Value: string);
begin FPersistence.PersistenceRootPath := Value end;

function TVittixDBGridController.GetFilterSetsFileName: string;
begin Result := FPersistence.FilterSetsFileName end;

procedure TVittixDBGridController.SetFilterSetsFileName(const Value: string);
begin FPersistence.FilterSetsFileName := Value end;

procedure TVittixDBGridController.EnsureFilterSetListLoaded;
begin
  FPersistence.EnsureFilterSetListLoaded;
end;

function TVittixDBGridController.GetFilterSetList: TVittixFilterSetList;
begin
  EnsureFilterSetListLoaded;
  Result := FPersistence.FilterSets;
end;

function TVittixDBGridController.ResolveFilterSetsFileName: string;
begin
  Result := FPersistence.ResolveFilterSetsFileName;
end;

procedure TVittixDBGridController.StoreSetInEngine(ASet: TVittixFilterSet);
var
  Groups: TVittixFilterConditionGroups;
  G, C: Integer;
begin
  if not Assigned(ASet) or not Assigned(FFilterEngine) then
    Exit;

  SetLength(Groups, ASet.GroupCount);
  for G := 0 to ASet.GroupCount - 1 do
  begin
    SetLength(Groups[G], ASet[G].ConditionCount);
    for C := 0 to ASet[G].ConditionCount - 1 do
      Groups[G][C] := ASet[G][C];
  end;
  FFilterEngine.SetFilterGroups(Groups);
end;

procedure TVittixDBGridController.ReapplyActiveFilterSetToEngine;
var
  ActiveSet: TVittixFilterSet;
begin
  if FActiveFilterSetName = '' then Exit;
  EnsureFilterSetListLoaded;
  ActiveSet := FPersistence.FilterSets.FindByName(FActiveFilterSetName);
  if not Assigned(ActiveSet) then
  begin
    // The set vanished (file replaced, set deleted): drop the stale name
    // instead of keeping a filter nobody can see or clear by name.
    FActiveFilterSetName := '';
    UpdateFilterSetHint;
    Exit;
  end;
  StoreSetInEngine(ActiveSet);
  RefreshFiltering;
  if not FServerFilterActive then
  begin
    if Assigned(FFilterEngine) and not FFilterEngine.Active then
      FFilterEngine.Active := True;
  end;
  // The footer panel may have been recreated with the engines: restore its
  // hint for the active set.
  UpdateFilterSetHint;
end;

procedure TVittixDBGridController.SaveCurrentFilterAs(const AName: string);
var
  Set_: TVittixFilterSet;
  Group: TVittixFilterSetGroup;
  I: Integer;
  Info: TVittixDBGridColumnInfo;
  Grid: TVittixDBGrid;
begin
  if Trim(AName) = '' then
    raise EVittixFilterSetError.Create('A filter set needs a name');

  EnsureFilterSetListLoaded;
  Set_ := FPersistence.FilterSets.AddOrUpdate(Trim(AName));
  Group := Set_.AddGroup;

  Grid := VittixGrid(FGrid);
  if Assigned(Grid) then
    for I := 0 to Grid.ColumnInfo.Count - 1 do
    begin
      Info := Grid.ColumnInfo[I];
      if Info.HasFilter and (Trim(Info.FilterText) <> '') then
        Group.AddCondition(Info.FieldName, Info.FilterText);
    end;

  if ResolveFilterSetsFileName <> '' then
    FPersistence.FilterSets.SaveToFile(ResolveFilterSetsFileName);

  // The current filter state IS this set now, so it becomes the active one
  // without re-applying (the engine state already matches group 1).
  FActiveFilterSetName := Set_.Name;
  UpdateFilterSetHint;
  DoFilterSetsChanged;
end;

function TVittixDBGridController.ApplyFilterSet(const AName: string): Boolean;
var
  Set_: TVittixFilterSet;
  Grid: TVittixDBGrid;
  I, C: Integer;
  Info: TVittixDBGridColumnInfo;
  Col: TColumn;
begin
  Result := False;
  if AName = '' then Exit;

  EnsureFilterSetListLoaded;
  Set_ := FPersistence.FilterSets.FindByName(AName);
  if not Assigned(Set_) then Exit;

  Grid := VittixGrid(FGrid);

  // Reset the per-column filters first so removed conditions cannot linger.
  if Assigned(Grid) then
    for I := 0 to Grid.ColumnInfo.Count - 1 do
    begin
      Grid.ColumnInfo[I].FilterText := '';
      Grid.ColumnInfo[I].HasFilter := False;
    end;

  // The first group mirrors into the per-column texts so titles, the filter
  // popup and exports reflect it; extra groups live in the engine only.
  if Set_.GroupCount > 0 then
    for C := 0 to Set_[0].ConditionCount - 1 do
    begin
      if not Assigned(Grid) then
        Break;
      Col := Grid.Controller.FindColumnByFieldName(Set_[0][C].FieldName);
      if not Assigned(Col) then
        Continue;
      Info := Grid.ColumnInfoByColumn(Col);
      if Assigned(Info) then
      begin
        Info.FilterText := Set_[0][C].FilterText;
        Info.HasFilter := True;
      end;
    end;

  if Assigned(FFilterEngine) then
  begin
    StoreSetInEngine(Set_);
    // One routing point: server mode wraps the groups into the WHERE,
    // client mode activates/re-applies the engine.
    RefreshFiltering;
    if not FServerFilterActive then
    begin
      if FFilterEngine.Active and Assigned(FDataSet) and FDataSet.Active then
        FFilterEngine.ApplyFilter
      else
        FFilterEngine.Active := True;
    end;
  end;
  // With a closed dataset the engine is absent; the set name is kept and
  // CreateEngines re-binds the groups when the dataset reopens.

  FActiveFilterSetName := Set_.Name;
  SetAggregationDirty;
  Refresh;
  GridLayoutChanged;
  UpdateFilterSetHint;
  DoFilterSetApplied(Set_.Name);
  NotifyLayoutDirty;
  Result := True;
end;

function TVittixDBGridController.DeleteFilterSet(const AName: string): Boolean;
begin
  EnsureFilterSetListLoaded;
  Result := FPersistence.FilterSets.Delete(AName);
  if not Result then
    Exit;

  if ResolveFilterSetsFileName <> '' then
    FPersistence.FilterSets.SaveToFile(ResolveFilterSetsFileName);

  if SameText(FActiveFilterSetName, AName) then
  begin
    FActiveFilterSetName := '';
    UpdateFilterSetHint;
  end;
  DoFilterSetsChanged;
end;

procedure TVittixDBGridController.PersistFilterSets;
begin
  EnsureFilterSetListLoaded;
  if ResolveFilterSetsFileName <> '' then
    FPersistence.FilterSets.SaveToFile(ResolveFilterSetsFileName);
end;

function TVittixDBGridController.FilterSetNames: TArray<string>;
var
  I: Integer;
begin
  EnsureFilterSetListLoaded;
  SetLength(Result, FPersistence.FilterSets.Count);
  for I := 0 to FPersistence.FilterSets.Count - 1 do
    Result[I] := FPersistence.FilterSets[I].Name;
end;

procedure TVittixDBGridController.UpdateFilterSetHint;
begin
  if Assigned(FFooterPanel) then
  begin
    if FActiveFilterSetName <> '' then
      FFooterPanel.SetFilterSetHint('Filter set: ' + FActiveFilterSetName)
    else
      FFooterPanel.SetFilterSetHint('');
  end;
end;

procedure TVittixDBGridController.DoFilterSetApplied(const AName: string);
begin
  if Assigned(FOnFilterSetApplied) then
    FOnFilterSetApplied(Self, AName);
end;

procedure TVittixDBGridController.DoFilterSetsChanged;
begin
  if Assigned(FOnFilterSetsChanged) then
    FOnFilterSetsChanged(Self);
end;

{ ============================================================================= }
{ NOTIFICATION EVENTS }
{ ============================================================================= }

procedure TVittixDBGridController.DoAfterSort(Column: TColumn);
begin
  if (FGrid is TVittixDBGrid) and TVittixDBGrid(FGrid).SelectionCheckboxes then
    TVittixDBGrid(FGrid).ResetRowSelection;
  if Assigned(FOnAfterSort) then
    FOnAfterSort(Self, Column);
end;

procedure TVittixDBGridController.DoFilterApplied(const FieldName: string);
begin
  if FGrid is TVittixDBGrid then TVittixDBGrid(FGrid).RefreshFilterRow;
  if (FGrid is TVittixDBGrid) and TVittixDBGrid(FGrid).SelectionCheckboxes then
    TVittixDBGrid(FGrid).ResetRowSelection;
  if Assigned(FOnFilterApplied) then
    FOnFilterApplied(Self, FieldName);
end;

procedure TVittixDBGridController.DoAfterApplyLayout;
begin
  if Assigned(FOnAfterApplyLayout) then
    FOnAfterApplyLayout(Self);
end;

procedure TVittixDBGridController.DoColumnMoved(Column: TColumn;
  OldIndex, NewIndex: Integer);
begin
  if Assigned(FOnColumnMoved) then
    FOnColumnMoved(Self, Column, OldIndex, NewIndex);
  NotifyLayoutDirty;
end;

function TVittixDBGridController.GetOnValidateFilter: TFilterValidationEvent;
begin
  Result := FOnValidateFilter;
end;

procedure TVittixDBGridController.SetOnValidateFilter(
  const Value: TFilterValidationEvent);
begin
  FOnValidateFilter := Value;
  if Assigned(FFilterEngine) then
    FFilterEngine.OnValidateFilter := Value;
end;

function TVittixDBGridController.GetOnFormatAggregation: TFormatAggregationEvent;
begin
  Result := FOnFormatAggregation;
end;

procedure TVittixDBGridController.SetOnFormatAggregation(
  const Value: TFormatAggregationEvent);
begin
  FOnFormatAggregation := Value;
  if Assigned(FAggregationEngine) then
    FAggregationEngine.OnFormatAggregation := Value;
end;

function TVittixDBGridController.GetOnFieldValidation: TFieldValidationEvent;
begin
  Result := FOnFieldValidation;
end;

procedure TVittixDBGridController.SetOnFieldValidation(
  const Value: TFieldValidationEvent);
begin
  FOnFieldValidation := Value;
  if Assigned(FSortEngine) then
    FSortEngine.OnFieldValidation := Value;
end;

function TVittixDBGridController.FooterDisplayText(
  const FieldName: string): string;
var
  Col: TColumn;
  Info: TVittixDBGridColumnInfo;
begin
  Result := '';
  if not Assigned(FGrid) then Exit;

  Col := FindColumnByFieldName(FieldName);
  if not Assigned(Col) then Exit;

  Info := VittixGrid(FGrid).ColumnInfoByColumn(Col);
  if not Assigned(Info) then Exit;

  if Info.FooterText <> '' then
    Exit(Info.FooterText);

  if Assigned(FAggregationEngine) then
    Result := FAggregationEngine.GetAggregationDisplayText(Info);
end;

initialization
  System.Classes.RegisterClass(TVittixDBGridController);

finalization
  System.Classes.UnRegisterClass(TVittixDBGridController);

end.
