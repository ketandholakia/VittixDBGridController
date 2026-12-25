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
  Vittix.DBGrid.ColumnStyle,
  Vittix.DBGrid.ColumnSettings.Dialog,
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
  Vittix.DBGrid.Controller.State,
  Vittix.DBGrid.Controller.Search,
  Vittix.DBGrid.Controller.Persistence,
  Vittix.DBGrid.Controller.AutoPersist,
  Vittix.DBGrid.Controller.Aggregation,
  Vittix.DBGrid.Controller.Routing,
  Vittix.DBGrid.Controller.FilterSets,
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

  /// <summary>Declared in the auto-persist unit and re-exported here.</summary>
  TVittixLayoutAutoSaveErrorEvent =
    Vittix.DBGrid.Controller.AutoPersist.TVittixLayoutAutoSaveErrorEvent;

  TVittixGridDataLink = class(TVittixControllerDataLink)
  public
    constructor Create(AController: TVittixDBGridController);
  end;

  TVittixDBGridController = class(TComponent)
  private
    // Grid, dataset, engines, provider and guard flags, shared with the
    // collaborator units.
    FState: TVittixControllerState;
    FAggregation: TVittixControllerAggregation;
    FRouting: TVittixControllerRouting;
    FDataLink: TVittixGridDataLink;

    FActive: Boolean;
    FShowFooter: Boolean;
    FAutoRefresh: Boolean;

    FAlternatingRowColors: Boolean;
    FAlternateRowColor: TColor;
    FPersistence: TVittixControllerPersistence;

    // Engines (logic only)
    FIncrementalAggregation: Boolean;
    FEnginesCreated: Boolean;
    // One-shot timer that coalesces bursts of record changes into a
    // single footer recalculation (created on first use).
    FAggDebounceTimer: TTimer;

    // Runtime layout persistence (AutoSaveLayout)
    FAutoPersist: TVittixControllerAutoPersist;
    FLinkWasActive: Boolean;

    // Notification events. Handlers are cached here (assignment must survive
    // engine recreation while datasets close/reopen) and pushed to the
    // engines in CreateEngines / the property setters.
    FOnAfterSort: TVittixAfterSortEvent;
    FOnSortError: TVittixSortErrorEvent;
    FOnFilterApplied: TVittixFilterAppliedEvent;
    FOnAfterApplyLayout: TNotifyEvent;
    FOnColumnMoved: TVittixColumnMovedEvent;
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
    FFilterSets: TVittixControllerFilterSets;
    FOnFilterSetApplied: TVittixFilterSetAppliedEvent;
    FOnFilterSetsChanged: TNotifyEvent;
    FOnValidateCell: TVittixValidateCellEvent;

    // Server-side filter/sort provider state (v2.0). The provider is an
    // application-supplied interface; the server path is only taken when
    // the grid's FilterMode asks for it.
    FOnProviderFallback: TVittixProviderFallbackEvent;
    FOnProviderError: TVittixProviderErrorEvent;

    // Last observed multi-select row count; the footer must repaint when the
    // selection changes so its selection aggregates stay current.
    FLastSelectionCount: Integer;

    // Row striping cache: DataSet.RecNo is read once per painted row
    // (keyed by the row's top pixel) instead of once per cell. Cleared
    // whenever the row-to-record mapping can change (dataset events,
    // scroll, layout).
    FRenderer: TVittixDBGridRenderer;

    function GetGrid: TDBGrid;
    function GetAggregationScope: TVittixDataScope;
    function GetAggregationNumericMode: TVittixAggregationNumericMode;
    function GetExactAvgOutputScale: Integer;
    function GetFilterNumericMode: TVittixFilterNumericMode;
    function GetGlobalSearchIncludeMemo: Boolean;
    function GetFilterEngine: TVittixDBGridFilterEngine;
    function GetSortEngine: TVittixDBGridSortEngine;
    function GetAggregationEngine: TVittixDBGridAggregationEngine;
    function GetProvider: IVittixDataProvider;
    function GetServerFilterActive: Boolean;
    function GetServerSortActive: Boolean;

    // Runtime layout persistence accessors (state lives in FAutoPersist)
    function GetAutoSaveLayout: Boolean;
    procedure SetAutoSaveLayout(Value: Boolean);
    function GetPersistTriggers: TVittixPersistTriggers;
    procedure SetPersistTriggers(Value: TVittixPersistTriggers);
    function GetLayoutSchemaVersion: Integer;
    procedure SetLayoutSchemaVersion(Value: Integer);
    function GetAutoSaveDebounceMs: Cardinal;
    procedure SetAutoSaveDebounceMs(Value: Cardinal);
    function GetLayoutRestored: Boolean;
    function GetOnLayoutAutoSaveError: TVittixLayoutAutoSaveErrorEvent;
    procedure SetOnLayoutAutoSaveError(
      const Value: TVittixLayoutAutoSaveErrorEvent);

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
    function GetActiveFilterSetName: string;
    function GetFilterSetList: TVittixFilterSetList;
    procedure DoFilterSetApplied(const AName: string);
    procedure DoFilterSetsChanged;

    // Server-side provider routing
    function FilterMode: TVittixFilterMode;
    procedure DoProviderFallback(const AReason: string);
    procedure DoProviderError(E: Exception; var Handled: Boolean);
    procedure SetProvider(const Value: IVittixDataProvider);

    procedure SetGrid(const Value: TDBGrid);
    procedure SetActive(const Value: Boolean);
    procedure SetShowFooter(const Value: Boolean);

    procedure HookGrid;
    procedure UnhookGrid;
    procedure HookDataSource;
    procedure UnhookDataSource;

    // Rebinds the FState.Dataset field with matching FreeNotification bookkeeping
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
    /// <summary>Opens the column settings dialog with Column selected; nil
    /// selects the current column. Works whatever AllowColumnSettings is.
    /// Returns True when settings were applied.</summary>
    function ShowColumnSettings(Column: TColumn = nil): Boolean;
    /// <summary>Sets the global search text used alongside column filters
    /// and refreshes the active filter route.</summary>
    procedure ApplyColumnFilterText(const FieldName, Text: string);
    /// <summary>Clears one column's filter, also when an applied filter set
    /// supplies it. The set's other conditions stay in force, but no longer
    /// under the set's name.</summary>
    procedure ClearColumnFilter(const FieldName: string);
    /// <summary>True while a saved set drives filtering, so column filter
    /// texts have no effect.</summary>
    function ColumnFiltersOverridden: Boolean;
    /// <summary>Lifts one column's filter while its values are listed; see
    /// TVittixDBGridFilterEngine.BeginIgnoreField.</summary>
    function BeginValueScan(const FieldName: string): Boolean;
    procedure EndValueScan;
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
    property AutoSaveLayout: Boolean read GetAutoSaveLayout write SetAutoSaveLayout;
    property PersistTriggers: TVittixPersistTriggers
      read GetPersistTriggers write SetPersistTriggers;
    property LayoutSchemaVersion: Integer
      read GetLayoutSchemaVersion write SetLayoutSchemaVersion;
    property AutoSaveDebounceMs: Cardinal
      read GetAutoSaveDebounceMs write SetAutoSaveDebounceMs;
    /// <summary>True once the current dataset open has a baselined/restored
    /// layout, so auto-save is allowed to write.</summary>
    property LayoutRestored: Boolean read GetLayoutRestored;
    property OnLayoutAutoSaveError: TVittixLayoutAutoSaveErrorEvent
      read GetOnLayoutAutoSaveError write SetOnLayoutAutoSaveError;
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
    property ActiveFilterSetName: string read GetActiveFilterSetName;

    /// <summary>Lazily loaded saved filter sets (for the manager dialog).
    /// </summary>
    property FilterSetList: TVittixFilterSetList read GetFilterSetList;

    /// <summary>Application-supplied server provider. Assigning it does
    /// not switch modes by itself: the grid's FilterMode decides. When a
    /// provider is swapped while the server path is active, the old one
    /// restores the dataset's original SQL first.</summary>
    property Provider: IVittixDataProvider read GetProvider write SetProvider;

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
    property ServerFilterActive: Boolean read GetServerFilterActive;

    /// <summary>True while the server provider owns the ORDER BY.
    /// </summary>
    property ServerSortActive: Boolean read GetServerSortActive;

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
    property FilterEngine: TVittixDBGridFilterEngine read GetFilterEngine;
    /// <summary>Active client sort engine, or nil before runtime engine
    /// creation.</summary>
    property SortEngine: TVittixDBGridSortEngine read GetSortEngine;
    /// <summary>Footer aggregation engine, or nil before runtime engine
    /// creation.</summary>
    property IncrementalAggregation: Boolean read FIncrementalAggregation
      write SetIncrementalAggregation;
    property AggregationEngine: TVittixDBGridAggregationEngine read GetAggregationEngine;
    /// <summary>Explicit page/filtered/full/selected footer scope. Default
    /// preserves client routing and uses SQL totals for an admitted server view.</summary>
    property AggregationScope: TVittixDataScope read GetAggregationScope write SetAggregationScope;
    /// <summary>Caller owns the independent scope cursor/snapshot.</summary>
    function OpenDataScope(AScope: TVittixDataScope;
      const AContinue: TFunc<Boolean> = nil): TDataSet;
    property AggregationNumericMode: TVittixAggregationNumericMode
      read GetAggregationNumericMode write SetAggregationNumericMode;
    property ExactAvgOutputScale: Integer
      read GetExactAvgOutputScale write SetExactAvgOutputScale;
    property FilterNumericMode: TVittixFilterNumericMode
      read GetFilterNumericMode write SetFilterNumericMode;
    function GetExactAggregation(
      Info: TVittixDBGridColumnInfo): TVittixExactAggregateResult;

    /// <summary>Include memo/blob columns in global search. Default False:
    /// global search only examines visible non-memo columns. The value is
    /// pushed to every newly created filter engine.</summary>
    property GlobalSearchIncludeMemo: Boolean
      read GetGlobalSearchIncludeMemo write SetGlobalSearchIncludeMemo;

    /// <summary>Grid attached to this controller.</summary>
    property Grid: TDBGrid read GetGrid write SetGrid;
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
  Vittix.DBGrid.Strings, // Implementation-only on purpose: TVittixDBGrid needs this unit in its
  // interface (strongly typed Controller property), so this unit must not
  // reference Vittix.DBGrid in its own interface section.
  System.StrUtils,
  Vittix.DBGrid,
  Vittix.DBGrid.Export.Engine,
  Vittix.DBGrid.Diagnostics;

function VittixGrid(AGrid: TDBGrid): TVittixDBGrid;
begin
  // SetGrid guarantees the type; the guard keeps the helper nil-safe for
  // teardown windows where the grid reference is already cleared.
  if AGrid is TVittixDBGrid then
    Result := TVittixDBGrid(AGrid)
  else
    Result := nil;
end;

function TVittixDBGridController.GetGrid: TDBGrid;
begin
  Result := FState.Grid;
end;

function TVittixDBGridController.GetFilterEngine: TVittixDBGridFilterEngine;
begin
  Result := FState.FilterEngine;
end;

function TVittixDBGridController.GetSortEngine: TVittixDBGridSortEngine;
begin
  Result := FState.SortEngine;
end;

function TVittixDBGridController.GetAggregationEngine: TVittixDBGridAggregationEngine;
begin
  Result := FState.AggregationEngine;
end;

function TVittixDBGridController.GetProvider: IVittixDataProvider;
begin
  Result := FState.Provider;
end;

function TVittixDBGridController.GetServerFilterActive: Boolean;
begin
  Result := FState.ServerFilterActive;
end;

function TVittixDBGridController.GetServerSortActive: Boolean;
begin
  Result := FState.ServerSortActive;
end;

function TVittixDBGridController.GetAggregationScope: TVittixDataScope;
begin
  Result := FState.AggregationScope;
end;

function TVittixDBGridController.GetAggregationNumericMode: TVittixAggregationNumericMode;
begin
  Result := FState.AggregationNumericMode;
end;

function TVittixDBGridController.GetExactAvgOutputScale: Integer;
begin
  Result := FState.ExactAvgOutputScale;
end;

function TVittixDBGridController.GetFilterNumericMode: TVittixFilterNumericMode;
begin
  Result := FState.FilterNumericMode;
end;

function TVittixDBGridController.GetGlobalSearchIncludeMemo: Boolean;
begin
  Result := FState.GlobalSearchIncludeMemo;
end;

function TVittixDBGridController.FilterMode: TVittixFilterMode;
begin
  Result := FState.FilterMode;
end;

function TVittixDBGridController.FindColumnByFieldName(
  const FieldName: string): TColumn;
begin
  Result := FState.FindColumnByFieldName(FieldName);
end;

function TVittixDBGridController.HasGridFilterConditions: Boolean;
begin
  Result := FState.HasGridFilterConditions;
end;

function TVittixDBGridController.OpenDataScope(AScope: TVittixDataScope;
  const AContinue: TFunc<Boolean>): TDataSet;
begin
  Result := FAggregation.OpenDataScope(AScope, AContinue);
end;

procedure TVittixDBGridController.RecalculateScopedAggregation(AScope: TVittixDataScope);
begin
  FAggregation.RecalculateScopedAggregation(AScope);
end;

function TVittixDBGridController.ServerAggregateRefresh: Boolean;
begin
  Result := FAggregation.ServerAggregateRefresh;
end;

procedure TVittixDBGridController.SetProvider(const Value: IVittixDataProvider);
begin
  FRouting.SetProvider(Value);
end;

procedure TVittixDBGridController.RefreshFiltering;
begin
  FRouting.RefreshFiltering;
end;

procedure TVittixDBGridController.RefreshSorting;
begin
  FRouting.RefreshSorting;
end;

function TVittixDBGridController.GetActiveFilterSetName: string;
begin
  Result := FFilterSets.ActiveName;
end;

function TVittixDBGridController.GetFilterSetList: TVittixFilterSetList;
begin
  Result := FPersistence.FilterSets; // loads on first use
end;

procedure TVittixDBGridController.SaveCurrentFilterAs(const AName: string);
begin
  FFilterSets.SaveCurrentFilterAs(AName);
end;

function TVittixDBGridController.ApplyFilterSet(const AName: string): Boolean;
begin
  Result := FFilterSets.ApplyFilterSet(AName);
end;

function TVittixDBGridController.DeleteFilterSet(const AName: string): Boolean;
begin
  Result := FFilterSets.DeleteFilterSet(AName);
end;

function TVittixDBGridController.FilterSetNames: TArray<string>;
begin
  Result := FFilterSets.FilterSetNames;
end;

procedure TVittixDBGridController.PersistFilterSets;
begin
  FFilterSets.PersistFilterSets;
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
  if FState.FilterNumericMode = Value then Exit;
  if (Value = vfnExact) and (FilterMode <> vcmClient) and
    not Supports(FState.Provider, IVittixExactFilterProvider, ExactProvider) then
    raise EVittixExactFilterError.Create(
      'The provider does not implement exact server filtering');
  if (Value = vfnExact) and (FilterMode = vcmClient) and
    (FState.ServerFilterActive or FState.ServerSortActive) then FRouting.DeactivateServerState;
  if Assigned(FState.FilterEngine) then
  begin
    // The server must admit the complete scope before evaluating any rows.
    if (Value = vfnExact) and (FilterMode <> vcmClient) then
    begin
      if FState.FilterEngine.HasApplicationFilter then
        raise EVittixExactFilterError.Create(
          'An application dataset filter requires client evaluation');
      FState.Updating := True;
      try
        FState.FilterEngine.Active := False;
        FState.FilterEngine.NumericMode := Value;
      finally
        FState.Updating := False;
      end;
    end
    else FState.FilterEngine.NumericMode := Value;
  end;
  FState.FilterNumericMode := Value;
  if Assigned(FState.AggregationEngine) then
    FState.AggregationEngine.SetExactFilterInvalid(False);
  SetAggregationDirty;
  if FActive and Assigned(FState.FilterEngine) and not FState.FilterEngine.Active then
    RefreshFiltering;
  if FActive then Refresh;
end;

procedure TVittixDBGridController.ExactFilterInvalid(Sender: TObject);
begin
  if Assigned(FState.AggregationEngine) then
  begin
    FState.AggregationEngine.Clear;
    FState.AggregationEngine.SetExactFilterInvalid(True);
  end;
  SetAggregationDirty;
end;

procedure TVittixDBGridController.SetAggregationNumericMode(
  Value: TVittixAggregationNumericMode);
begin
  if FState.AggregationNumericMode = Value then Exit;
  FState.AggregationNumericMode := Value;
  if Assigned(FState.AggregationEngine) then
    FState.AggregationEngine.NumericMode := Value;
  FState.AggregationDirty := True;
  if FActive then Refresh;
end;

procedure TVittixDBGridController.SetExactAvgOutputScale(Value: Integer);
begin
  if (Value < -1) or (Value > 28) then
    raise EArgumentOutOfRangeException.Create(
      'Exact AVG output scale must be between 0 and 28');
  if Assigned(FState.AggregationEngine) then
    FState.AggregationEngine.ExactAvgOutputScale := Value;
  FState.ExactAvgOutputScale := Value;
  FState.AggregationDirty := True;
  if FActive then Refresh;
end;

function TVittixDBGridController.GetExactAggregation(
  Info: TVittixDBGridColumnInfo): TVittixExactAggregateResult;
begin
  if Assigned(FState.AggregationEngine) then
    Result := FState.AggregationEngine.GetExactAggregation(Info)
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

  FState := TVittixControllerState.Create;
  FPersistence := TVittixControllerPersistence.Create;
  FRenderer := TVittixDBGridRenderer.Create;
  FActive := True;
  FShowFooter := True;
  FAutoRefresh := True;
  FIncrementalAggregation := False;
  FAlternatingRowColors := True;
  FAlternateRowColor := DEFAULT_ALTERNATE_ROW_COLOR;
  FState.Updating := False;
  FAutoPersist := TVittixControllerAutoPersist.Create(Self, FState, FPersistence,
    procedure(State: TVittixDBGridLayoutState) begin CaptureLayout(State) end,
    procedure(State: TVittixDBGridLayoutState) begin ApplyLayout(State) end,
    procedure begin VittixGrid(FState.Grid).EnsureColumnInfo end);

  FState.AggregationDirty := True;
  FState.AggregationNumericMode := vanLegacy;
  FState.ExactAvgOutputScale := -1;
  FState.FilterNumericMode := vfnLegacy;
  FDataLink := TVittixGridDataLink.Create(Self);
  FAggregation := TVittixControllerAggregation.Create(FState,
    procedure begin EnsureDatasetBinding end);
  FRouting := TVittixControllerRouting.Create(FState,
    procedure begin EnsureDatasetBinding end,
    procedure begin Refresh end,
    procedure begin ExactFilterInvalid(Self) end,
    function: TDataSet begin Result := FDataLink.DataSet end,
    procedure(Reason: string) begin DoProviderFallback(Reason) end,
    procedure(E: Exception; var Handled: Boolean)
    begin DoProviderError(E, Handled) end);
  FFilterSets := TVittixControllerFilterSets.Create(FState, FPersistence, FRouting,
    procedure begin Refresh end,
    procedure begin GridLayoutChanged end,
    procedure begin NotifyLayoutDirty end,
    procedure begin DoFilterSetsChanged end,
    procedure(Name: string) begin DoFilterSetApplied(Name) end);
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
  FState.Provider := nil;
  UnhookGrid;
  FreeAndNil(FDataLink);
  // The controller (owned by the grid) can die while the dataset it
  // watches lives on; without this Remove the dataset's later
  // destruction fires a notification into the freed controller.
  if Assigned(FState.Dataset) then
    FState.Dataset.RemoveFreeNotification(Self);
  DestroyEngines;
  FreeAndNil(FAutoPersist);
  FreeAndNil(FAggregation);
  FreeAndNil(FFilterSets);
  FreeAndNil(FRouting);
  FreeAndNil(FPersistence);
  FreeAndNil(FSearch);
  FreeAndNil(FRenderer);
  // inherited destroys owned components, which can still call back into
  // Notification; the state object must outlive that.
  inherited;
  FreeAndNil(FState);
end;

procedure TVittixDBGridController.Detach;
begin
  FAutoPersist.StopTimer;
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

  if FActive and Assigned(FState.Grid) then
    HookGrid;
end;

procedure TVittixDBGridController.Notification(
  AComponent: TComponent; Operation: TOperation);
begin
  inherited;
  if Operation = opRemove then
  begin
    if AComponent = FState.Grid then
      SetGrid(nil)
    else if AComponent = FState.Dataset then
    begin
      // The dataset died. Clear only the watched pointer: the data link must
      // stay registered with the grid's data source so a later
      // DataSource.DataSet assignment rebuilds the engines. Full
      // UnhookDataSource would detach the link from the data source and
      // leave the controller permanently deaf to the replacement.
      if Assigned(FState.Dataset) then
        RemoveFreeNotification(FState.Dataset);
      FState.Dataset := nil;
    end
    else if AComponent = FState.FooterPanel then
      FState.FooterPanel := nil;
  end;
end;

{ ============================================================================= }
{ DATA SOURCE CHANGE HANDLER }
{ ============================================================================= }

procedure TVittixDBGridController.DataSourceChanged;
begin
  // DESIGN-TIME SAFETY: Never touch datasets or engines in the IDE.
  if Assigned(FState.Grid) and (csDesigning in FState.Grid.ComponentState) then Exit;

  // Re-entrance guard
  if FState.Updating then Exit;
  FState.Updating := True;
  try
    DestroyEngines;
    UnhookDataSource;
    HookDataSource;
    // HookDataSource -> DataLinkActiveChanged already recreates the
    // engines, marks the aggregation dirty and lays the footer out. The
    // trailing CreateEngines/Refresh/GridLayoutChanged this used to call
    // were all no-ops (CreateEngines exits when the engines exist;
    // Refresh and GridLayoutChanged exit while FState.Updating is held), so
    // they only duplicated work.
  finally
    FState.Updating := False;
  end;

  // Filtering and sorting exit while Updating is held, so the new engines
  // still have to take over the columns' filter and sort state.
  if FEnginesCreated and Assigned(FState.Dataset) and FState.Dataset.Active then
  begin
    FFilterSets.ReapplyActiveFilterSetToEngine;
    // Without conditions the dataset's Filtered flag is not touched.
    if FState.HasGridFilterConditions then RefreshFiltering;
    RefreshSorting;
    SetAggregationDirty;
    ScheduleAggregationRefresh;
    GridLayoutChanged;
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

  if FState.Grid = Value then Exit;

  UnhookGrid;
  if Assigned(FState.Grid) then
    RemoveFreeNotification(FState.Grid);
  FState.Grid := Value;

  if not Assigned(FState.Grid) then Exit;

  // The grid is typically not owned by the controller; without the
  // notification the controller keeps a dangling FState.Grid pointer when the
  // grid's owner destroys it first.
  FState.Grid.FreeNotification(Self);

  // PRIMARY GATE: csDesigning is set by Delphi 12.2 before any install
  // callback fires. Also block during streaming (csLoading).
  if csDesigning in FState.Grid.ComponentState then Exit;
  if csLoading in FState.Grid.ComponentState then Exit;

  if FActive then
    HookGrid;
end;

procedure TVittixDBGridController.SetActive(const Value: Boolean);
begin
  if FActive = Value then Exit;
  FActive := Value;

  // DESIGN-TIME SAFETY
  if Assigned(FState.Grid) and (csDesigning in FState.Grid.ComponentState) then Exit;

  if FActive then
    HookGrid
  else
    UnhookGrid;
end;

procedure TVittixDBGridController.SetShowFooter(const Value: Boolean);
begin
  if FShowFooter = Value then Exit;
  FShowFooter := Value;

  if not Assigned(FState.Grid) then Exit;

  // DESIGN-TIME SAFETY: Never create visual controls at design time.
  if csDesigning in FState.Grid.ComponentState then Exit;

  if FShowFooter then
  begin
    if Assigned(FState.AggregationEngine) and not Assigned(FState.FooterPanel) then
    begin
      FState.FooterPanel := TVittixDBGridFooterPanel.Create(Self);
      FState.FooterPanel.Attach(FState.Grid, FState.AggregationEngine);
    end;
  end
  else
    FreeAndNil(FState.FooterPanel);
end;

procedure TVittixDBGridController.HookGrid;
begin
  if not Assigned(FState.Grid) then Exit;

  // PRIMARY GATE: In Delphi 12.2 the IDE sets csDesigning reliably before
  // any component editor or package install callback fires. This is the
  // correct check for all design-time protection.
  if csDesigning in FState.Grid.ComponentState then Exit;

  // Secondary runtime check: never hook when not fully constructed.
  if csLoading in FState.Grid.ComponentState then Exit;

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
  if not Assigned(FState.Grid) then Exit;
  if csDesigning in FState.Grid.ComponentState then Exit;
  if csLoading in FState.Grid.ComponentState then Exit;

  UnhookGrid;
  HookGrid;
end;

procedure TVittixDBGridController.ReplaceDatasetPointer(ADataSet: TDataSet);
begin
  if FState.Dataset = ADataSet then Exit;
  Inc(FState.DataScopeGeneration);
  if Assigned(FState.Dataset) then
    RemoveFreeNotification(FState.Dataset);
  FState.Dataset := ADataSet;
  if Assigned(FState.Dataset) then
    FState.Dataset.FreeNotification(Self);
end;

procedure TVittixDBGridController.HookDataSource;
begin
  if not Assigned(FState.Grid) or not Assigned(FState.Grid.DataSource) then Exit;

  FDataLink.DataSource := FState.Grid.DataSource;
  ReplaceDatasetPointer(FDataLink.DataSet);
  if not Assigned(FState.Dataset) then Exit;
  if FState.Dataset.Active then
    DataLinkActiveChanged;
end;

procedure TVittixDBGridController.EnsureDatasetBinding;
begin
  if FState.Updating or FState.AggregationBusy or not Assigned(FDataLink) then Exit;
  if FDataLink.DataSet = FState.Dataset then Exit;
  // A provider callback can change DataSource while aggregation suppresses
  // data-link re-entry. Rebind before retrying, rather than reusing engines
  // and server state belonging to the previous dataset.
  FState.Updating := True;
  FState.AggregationBusy := True;
  try
    if FState.ServerFilterActive or FState.ServerSortActive then FRouting.DeactivateServerState;
  finally
    FState.AggregationBusy := False;
    FState.Updating := False;
  end;
  DataLinkDataSetChanged;
end;

procedure TVittixDBGridController.UnhookDataSource;
begin
  if Assigned(FDataLink) then
    FDataLink.DataSource := nil;
  if Assigned(FState.Dataset) then
    RemoveFreeNotification(FState.Dataset);
  FState.Dataset := nil;
end;

procedure TVittixDBGridController.DataLinkActiveChanged;
var
  NowActive, OpenEdge: Boolean;
begin
  if not Assigned(FDataLink) then Exit;
  Inc(FState.DataScopeGeneration);
  if FState.AggregationBusy then Exit;

  NowActive := FDataLink.Active;
  OpenEdge := NowActive and not FLinkWasActive;
  // Close edge: persist while the layout is still known, before the engines
  // (and, for dynamic columns, possibly the TColumns) go away.
  if FLinkWasActive and not NowActive then
    FAutoPersist.AutoPersistOnClose;
  FLinkWasActive := NowActive;

  InvalidateStripeCache;
  ReplaceDatasetPointer(FDataLink.DataSet);
  if Assigned(FState.Dataset) and FState.Dataset.Active then
    CreateEngines
  else
    DestroyEngines;

  if Assigned(FState.Dataset) and FState.Dataset.Active then
  begin
    SetAggregationDirty;
    Refresh;
    GridLayoutChanged;
    if OpenEdge then
      FAutoPersist.AutoPersistOnOpen; // engines exist, so sort/filter restore works
  end;
end;

procedure TVittixDBGridController.DataLinkDataSetChanged;
begin
  if FState.AggregationBusy then Exit;
  if Assigned(FState.FooterPanel) and FState.FooterPanel.ReadingSelection then Exit;
  if Assigned(FState.Dataset) and (FState.Dataset.State in dsEditModes) then Exit;
  if Assigned(FState.AggregationEngine) then
  begin
    if FState.AggregationEngine.Calculating or FState.AggregationEngine.MutationPending then Exit;
    FState.AggregationEngine.InvalidateIncremental;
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
  if Assigned(FDataLink) and Assigned(FState.Dataset) and
     (FDataLink.DataSet = FState.Dataset) and FState.Dataset.Active then
  begin
    SetAggregationDirty;
    Refresh;
    Exit;
  end;

  ReplaceDatasetPointer(nil);
  DestroyEngines;

  if Assigned(FDataLink) then
    ReplaceDatasetPointer(FDataLink.DataSet);

  if Assigned(FState.Dataset) and FState.Dataset.Active then
    DataLinkActiveChanged;
end;

procedure TVittixDBGridController.DataLinkScrolled(Distance: Integer);
begin
  InvalidateStripeCache;
  if Assigned(FState.AggregationEngine) and
    (FState.AggregationEngine.Calculating or FState.AggregationEngine.MutationPending or
     FState.AggregationEngine.HasIncrementalCache) then Exit;
  // Moving to another record changes no totals: only repaint. Totals that are
  // out of date, or follow the selection, still go the full way.
  if Assigned(FState.AggregationEngine) and not FState.AggregationBusy and
     not FState.AggregationDirty and
     not FState.AggregationEngine.SummariesChanged and
     not FState.AggregationEngine.ExactFilterInvalid and
     (FState.AggregationScope <> vdsSelectedRows) and
     Assigned(FState.Dataset) and (FDataLink.DataSet = FState.Dataset) and
     FState.Dataset.Active then
  begin
    TVittixDBGridDiagnostics.Inc(vdcGridInvalidationRequests);
    if Assigned(FState.Grid) then FState.Grid.Invalidate;
    if Assigned(FState.FooterPanel) then FState.FooterPanel.Invalidate;
    Exit;
  end;
  DataLinkDataSetChanged;
end;

procedure TVittixDBGridController.DataLinkRecordChanged(Field: TField);
begin
  if not Assigned(FState.Dataset) then
    Exit;

  if FState.Dataset.State in dsEditModes then
    Exit;

  if FState.AggregationBusy then
    Exit;

  if Assigned(FState.AggregationEngine) then
  begin
    if FState.AggregationEngine.Calculating or FState.AggregationEngine.MutationPending then Exit;
    FState.AggregationEngine.InvalidateIncremental;
  end;
  // A field change outside an edit marks the footer dirty and schedules
  // the recalculation through the one-shot timer, so bursts of changes
  // cost one recalculation instead of one per notification. Explicit
  // Refresh calls stay synchronous, and DisableControls bulk operations
  // already end in exactly one synchronous DataSetChanged.
  SetAggregationDirty;
  ScheduleAggregationRefresh;
  // A server filter change requested during an edit applies now.
  if FRouting.PendingRoute then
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
    FState.SortEngine :=
      TVittixDBGridSortEngine.Create(FState.Dataset, VittixGrid(FState.Grid).ColumnInfo);

    FState.FilterEngine :=
      TVittixDBGridFilterEngine.Create(FState.Dataset, VittixGrid(FState.Grid).ColumnInfo);

    FState.AggregationEngine :=
      TVittixDBGridAggregationEngine.Create(FState.Dataset, VittixGrid(FState.Grid).ColumnInfo);
    FState.AggregationEngine.OnMutation := AggregationMutation;
    FState.AggregationEngine.NumericMode := FState.AggregationNumericMode;
    FState.AggregationEngine.ExactAvgOutputScale := FState.ExactAvgOutputScale;

    // Engines are recreated on dataset churn — re-attach the cached engine
    // event handlers so assignments made earlier are not lost.
    FState.SortEngine.OnFieldValidation := FOnFieldValidation;
    FState.FilterEngine.OnValidateFilter := FState.OnValidateFilter;
    FState.FilterEngine.GlobalSearchIncludeMemo := FState.GlobalSearchIncludeMemo;
    FState.FilterEngine.NumericMode := FState.FilterNumericMode;
    FState.FilterEngine.OnExactFilterInvalid := ExactFilterInvalid;
    FState.AggregationEngine.OnFormatAggregation := FOnFormatAggregation;

    FState.AggregationEngine.OnAcceptRecord :=
      function: Boolean
      begin
        Result := not Assigned(FState.FilterEngine) or
                  FState.FilterEngine.AcceptCurrentRecord;
      end;
    // When the filter engine owns the dataset's OnFilterRecord hook, the
    // dataset is already filtered, so the aggregation scan can skip the
    // per-record callback above.
    FState.AggregationEngine.FilterHookActive :=
      function: Boolean
      begin
        Result := Assigned(FState.FilterEngine) and
                  FState.FilterEngine.FilterHookInstalled;
      end;
    FState.AggregationEngine.CanIncrement :=
      function: Boolean
      begin
        Result := FIncrementalAggregation and (FState.AggregationScope = vdsDefault) and
          not Assigned(FState.Provider) and not HasGridFilterConditions and
          Assigned(FState.FilterEngine) and not FState.FilterEngine.HasApplicationFilter and
          (not FState.Dataset.Filtered or FState.FilterEngine.FilterHookInstalled);
      end;
    // Global search should only consider columns the user can see. The engine
    // stays UI-free; the controller answers the visibility question.
    FState.FilterEngine.IsFieldVisible :=
      function(AFieldName: string): Boolean
      var
        Col: TColumn;
      begin
        Col := FindColumnByFieldName(AFieldName);
        Result := (not Assigned(Col)) or Col.Visible;
      end;

    // Create Footer Panel if requested
    if FShowFooter and not Assigned(FState.FooterPanel) then
    begin
      FState.FooterPanel := TVittixDBGridFooterPanel.Create(Self);
      FState.FooterPanel.Attach(FState.Grid, FState.AggregationEngine);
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
  FFilterSets.ReapplyActiveFilterSetToEngine;
  RefreshFiltering;
  RefreshSorting;
end;

procedure TVittixDBGridController.DestroyEngines;
begin
  FreeAndNil(FState.FooterPanel);
  FreeAndNil(FState.SortEngine);
  FreeAndNil(FState.FilterEngine);
  FreeAndNil(FState.AggregationEngine);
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
  if not FActive or not Assigned(FState.Grid) or
     (csDesigning in FState.Grid.ComponentState) or
     (csDestroying in ComponentState) then Exit;

  if (Message.Msg = WM_PAINT) or (Message.Msg = WM_SIZE) or
     (Message.Msg = WM_HSCROLL) or (Message.Msg = WM_VSCROLL) or
     (Message.Msg = WM_WINDOWPOSCHANGED) or
     (Message.Msg = CM_FONTCHANGED) or (Message.Msg = CM_VISIBLECHANGED) then
  begin
    if Assigned(FState.FooterPanel) then
      FState.FooterPanel.SyncLayout;
  end;

  if (FState.AggregationScope = vdsSelectedRows) and not FState.Updating and not FState.AggregationBusy and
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
  FRenderer.ApplyStyle(FState.Grid, VittixGrid(FState.Grid).ColumnInfo,
    FAlternatingRowColors, FAlternateRowColor, Rect, Column, State, Self, FOnFormatCell);
  UpdateSelectionFooterSync;
end;

{ ============================================================================= }
{ GRID EVENT INTEGRATION (called from TVittixDBGrid virtual overrides) }
{ ============================================================================= }

procedure TVittixDBGridController.DoTitleClick(Column: TColumn);
begin
  if Assigned(FState.SortEngine) then
  begin
    // In server/auto modes the client engine never writes IndexFieldNames:
    // a leftover client index would re-sort every re-opened result
    // client-side and silently override the server ORDER BY. ToggleSort
    // still maintains the column state for the UI arrows and fallbacks.
    FState.SortEngine.ClientApplyEnabled := FilterMode = vcmClient;
    try
      // Shift+click adds/removes a sort column (multi-sort). Ctrl is kept
      // as a backward-compatible alias for the old behavior.
      FState.SortEngine.ToggleSort(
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
  if FState.Updating then raise EInvalidOp.Create('A grid update is already running');
  EnsureDatasetBinding;
  if not (FState.Grid is TVittixDBGrid) or (FState.FilterEngine = nil) or not FActive then
    raise EInvalidOp.Create('An active grid filter controller is required');
  Source := FState.Dataset; Generation := FState.DataScopeGeneration;
  if (Source = nil) or not Source.Active then raise EInvalidOp.Create(SVittixOpenDatasetFirst);
  if Source.State <> dsBrowse then raise EInvalidOp.Create(SVittixFinishEditFirst);
  if (FFilterSets.ActiveName <> '') or (Length(FState.FilterEngine.GetStoredGroups) > 0) then
    raise EInvalidOp.Create(SVittixClearSetFirst);
  if FState.FilterEngine.GlobalSearchText <> '' then raise EInvalidOp.Create(SVittixClearSearchFirst);
  Info := VittixGrid(FState.Grid).ColumnInfo.FindByFieldName(FieldName);
  if (Info = nil) or (Source.FindField(FieldName) = nil) then
    raise EArgumentException.Create('Unknown filter field: ' + FieldName);
  NewText := Trim(Text);
  // Checklist filters name every value, so they are allowed to be longer.
  if (Length(NewText) > 4096) and
    (not VittixFilterIsListText(NewText) or (Length(NewText) > 65536)) then
    raise EArgumentException.Create('Column filter exceeds 4096 characters');
  FState.FilterEngine.ValidateFilterText(FieldName, NewText);
  if (FState.Dataset <> Source) or (FState.DataScopeGeneration <> Generation) or
    (Info <> VittixGrid(FState.Grid).ColumnInfo.FindByFieldName(FieldName)) or (Source.State <> dsBrowse) then
    raise EInvalidOp.Create('Filter context changed during validation');
  Info.FilterText := NewText; Info.HasFilter := NewText <> '';
  RefreshFiltering; SetAggregationDirty; Refresh;
  DoFilterApplied(FieldName);
end;

function TVittixDBGridController.ColumnFiltersOverridden: Boolean;
begin
  Result := (FFilterSets.ActiveName <> '') or
    (Assigned(FState.FilterEngine) and
     (Length(FState.FilterEngine.GetStoredGroups) > 0));
end;

function TVittixDBGridController.BeginValueScan(const FieldName: string): Boolean;
begin
  Result := Assigned(FState.FilterEngine) and
    FState.FilterEngine.BeginIgnoreField(FieldName);
end;

procedure TVittixDBGridController.EndValueScan;
begin
  if Assigned(FState.FilterEngine) then
    FState.FilterEngine.EndIgnoreField;
end;

procedure TVittixDBGridController.ShowFilterPopup(Column: TColumn);
begin
  if not Assigned(Column) then Exit;
  if ExecuteFilterPopup(Column) then
  begin
    RefreshFiltering;
    if not FState.ServerFilterActive and Assigned(FState.FilterEngine) then
      FState.FilterEngine.Active := True;
    SetAggregationDirty;
    Refresh;
    DoFilterApplied(Column.FieldName);
  end;
end;

function TVittixDBGridController.ExecuteFilterPopup(Column: TColumn): Boolean;
var
  Info: TVittixDBGridColumnInfo;
  SetName: string;
  HadFilter: Boolean;
begin
  Info := FindInfoByColumn(Column);
  SetName := FFilterSets.ActiveName;
  HadFilter := Assigned(Info) and Info.HasFilter;
  Result := TVittixDBGridFilterPopup.Execute(
    FState.Grid, Info, FState.OnValidateFilter);
  // Cleared in the popup, not by applying another saved set from its menu.
  if Result and HadFilter and not Info.HasFilter and ColumnFiltersOverridden and
     (SetName = FFilterSets.ActiveName) then
    FFilterSets.RemoveFieldConditions(Column.FieldName);
end;

procedure TVittixDBGridController.ClearColumnFilter(const FieldName: string);
var
  Info: TVittixDBGridColumnInfo;
begin
  if not (FState.Grid is TVittixDBGrid) then Exit;
  Info := VittixGrid(FState.Grid).ColumnInfo.FindByFieldName(FieldName);
  if Assigned(Info) then
  begin
    Info.FilterText := '';
    Info.HasFilter := False;
  end;
  if ColumnFiltersOverridden then
    FFilterSets.RemoveFieldConditions(FieldName);
  SetAggregationDirty;
  RefreshFiltering;
  Refresh;
end;

function TVittixDBGridController.DoMouseDown(Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer): Boolean;
var
  Coord: TGridCoord;
  ColIndex: Integer;
  Col: TColumn;
begin
  Result := False;
  if not Assigned(FState.Grid) then Exit;

  Coord := FState.Grid.MouseCoord(X, Y);

  // Right-click on the title row: filter popup / column chooser
  if (dgTitles in FState.Grid.Options) and (Coord.Y = 0) and (Button = mbRight) then
  begin
    if ssCtrl in Shift then
    begin
      ShowColumnChooser;
      Exit(True);
    end;

    ColIndex := Coord.X - VittixGrid(FState.Grid).GetIndicatorOffset;
    if (ColIndex >= 0) and (ColIndex < FState.Grid.Columns.Count) then
    begin
      Col := FState.Grid.Columns[ColIndex];
      // Live in-popup validation through the same handler the engine uses
      // at apply time, when one is assigned.
      if Assigned(Col) and
         ExecuteFilterPopup(Col) then
      begin
        if Assigned(FState.FilterEngine) then
        begin
          RefreshFiltering;
          if not FState.ServerFilterActive then
            FState.FilterEngine.Active := True;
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
  if Assigned(FState.Grid) then
    Field := FState.Grid.SelectedField;
  Column := FindColumnByField(Field);

  if Assigned(Column) and Assigned(Field) and
     (ColumnWantsEditor(Column) or
      (Field.DataType in [ftMemo, ftWideMemo, ftFmtMemo, ftDate, ftTime, ftDateTime])) and
     TVittixDBGridEditors.EditField(FState.Grid, Column, FOnValidateCell) then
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
  if Assigned(FState.Dataset) then
    State := FState.Dataset.State
  else
    State := dsInactive;
  if Assigned(FState.Grid) and (Key = Ord('C')) and
     ([ssCtrl] * Shift = [ssCtrl]) and
     not ShouldBypassClipboardShortcut(FState.Grid.EditorMode, State) then
  begin
    CopySelectionToClipboard(ssShift in Shift);
    Key := 0;
    Exit(True);
  end;

  if (((Key = Ord('V')) and ([ssCtrl, ssAlt, ssShift] * Shift = [ssCtrl])) or
      ((Key = VK_INSERT) and ([ssCtrl, ssAlt, ssShift] * Shift = [ssShift]))) and
     (FState.Grid is TVittixDBGrid) and TVittixDBGrid(FState.Grid).AllowPaste and
     not ShouldBypassClipboardShortcut(FState.Grid.EditorMode, State) then
  begin
    Key := 0;
    TVittixDBGrid(FState.Grid).PasteFromClipboard;
    Exit(True);
  end;

  if Key <> VK_F2 then Exit;

  Field := nil;
  if Assigned(FState.Grid) then
    Field := FState.Grid.SelectedField;
  Column := FindColumnByField(Field);

  if Assigned(Column) and Assigned(Field) and
     (ColumnWantsEditor(Column) or
      (Field.DataType in [ftMemo, ftWideMemo, ftFmtMemo, ftDate, ftTime, ftDateTime])) and
     TVittixDBGridEditors.EditField(FState.Grid, Column, FOnValidateCell) then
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
  Grid := VittixGrid(FState.Grid);
  if Grid = nil then Exit(False);
  Result := FSearch.KeyPress(Grid, FState.Dataset, Grid.ColumnInfo,
    Grid.IncrementalSearch and (Grid.IncrementalSearchMode <> ismOff),
    Grid.IncrementalSearchMode = ismAuto, Grid.IncrementalSearchTimeout, Key);
end;

procedure TVittixDBGridController.UpdateSearchHint(const AText: string);
begin
  if Assigned(FState.FooterPanel) then
    FState.FooterPanel.SetSearchHint(AText);
end;

procedure TVittixDBGridController.UpdateSelectionFooterSync;
var
  Count: Integer;
begin
  if not Assigned(FState.FooterPanel) or not Assigned(FState.Grid) then Exit;
  Count := FState.Grid.SelectedRows.Count;
  if Count <> FLastSelectionCount then
  begin
    FLastSelectionCount := Count;
    if (FState.AggregationScope = vdsSelectedRows) and not FState.Updating and not FState.AggregationBusy then
    begin
      SetAggregationDirty;
      ScheduleAggregationRefresh;
    end;
    FState.FooterPanel.Invalidate;
  end;
end;

procedure TVittixDBGridController.DoIncrementalSearch(const SearchText: string;
  Found: Boolean);
begin
  if Assigned(FOnIncrementalSearch) then
    FOnIncrementalSearch(Self, SearchText, Found);
end;

{ ============================================================================= }
{ PUBLIC API }
{ ============================================================================= }

procedure TVittixDBGridController.SetIncrementalAggregation(Value: Boolean);
begin
  if FIncrementalAggregation = Value then Exit;
  FIncrementalAggregation := Value;
  if FState.AggregationEngine <> nil then FState.AggregationEngine.InvalidateIncremental;
  SetAggregationDirty;
  Refresh;
end;

procedure TVittixDBGridController.AggregationMutation(Sender: TObject);
begin
  SetAggregationDirty;
  Refresh;
  if Assigned(FState.Grid) then FState.Grid.Invalidate;
  if Assigned(FState.FooterPanel) then FState.FooterPanel.Invalidate;
end;

procedure TVittixDBGridController.SetAggregationDirty;
begin
  FState.AggregationDirty := True;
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
  if FState.AggregationDirty then
    Refresh;
end;

procedure TVittixDBGridController.Refresh;
begin
  TVittixDBGridDiagnostics.Inc(vdcControllerRefreshCalls);

  if FState.Updating or FState.AggregationBusy then Exit;
  EnsureDatasetBinding;
  if FState.Grid is TVittixDBGrid then TVittixDBGrid(FState.Grid).ValidateRowSelection;

  if Assigned(FState.AggregationEngine) and FState.AggregationEngine.Calculating then Exit;
  if Assigned(FState.AggregationEngine) and FState.AggregationEngine.MutationPending then
  begin
    FState.AggregationEngine.RecoverPendingMutation;
    SetAggregationDirty;
  end;
  if Assigned(FState.Dataset) and FState.Dataset.ControlsDisabled then Exit;
  if FState.AggregationScope = vdsSelectedRows then SetAggregationDirty;
  if Assigned(FState.AggregationEngine) and FState.AggregationEngine.SummariesChanged then
    SetAggregationDirty;
  // A plain footer refresh cannot admit a rejected filter scope. Keep all
  // public records empty and dirty until RefreshFiltering succeeds.
  if Assigned(FState.AggregationEngine) and FState.AggregationEngine.ExactFilterInvalid then
  begin
    FState.AggregationEngine.Clear;
    Exit;
  end;

  FState.AggregationBusy := True;
  try
    if FState.AggregationDirty and Assigned(FState.AggregationEngine) and
       Assigned(FState.Dataset) and FState.Dataset.Active and
       not (FState.Dataset.State in dsEditModes) then
    begin
      // Server mode first: one SELECT COUNT/SUM/... against the applied
      // WHERE. Provider failures invalidate and propagate without changing scope.
      if FState.AggregationScope <> vdsDefault then
      begin
        if not (FState.AggregationScope in [vdsFilteredDataset, vdsEntireDataset]) or
          not ServerAggregateRefresh then RecalculateScopedAggregation(FState.AggregationScope);
      end
      else if not ServerAggregateRefresh then
        FState.AggregationEngine.RefreshIncremental;
      FState.AggregationDirty := False;
    end;
  finally
    FState.AggregationBusy := False;
    // Repaint invalid results on exceptional exits as well as success.
    if Assigned(FState.Grid) then
    begin
      TVittixDBGridDiagnostics.Inc(vdcGridInvalidationRequests);
      FState.Grid.Invalidate;
      if Assigned(FState.FooterPanel) then
        FState.FooterPanel.Invalidate;
    end;
  end;
end;

procedure TVittixDBGridController.GridLayoutChanged;
begin
  if not Assigned(FState.Grid) then
    Exit;

  if FState.Updating then Exit;
  FState.Updating := True;
  try
    if Assigned(FState.FooterPanel) then
    begin
      FState.FooterPanel.SyncLayout;
      FState.FooterPanel.Invalidate;
    end;
  finally
    FState.Updating := False;
  end;
end;

procedure TVittixDBGridController.Clear;
begin
  ClearFilters;
  if Assigned(FState.SortEngine) then
    FState.SortEngine.ClearSorting;
  if FState.ServerSortActive then
  begin
    if Assigned(FState.Provider) then
      FState.Provider.ClearSort;
    FState.ServerSortActive := False;
    if Assigned(FState.SortEngine) then
    begin
      FState.SortEngine.ClientApplyEnabled := not FState.ServerFilterActive;
      FState.SortEngine.RestoreClientIndex;
    end;
  end;
  SetAggregationDirty;
  Refresh;
  // ClearFilters already raised OnFilterApplied for the filter side.
  if Assigned(FState.SortEngine) then
    DoAfterSort(nil);
end;

procedure TVittixDBGridController.ApplyState;
var
  SortingApplied: Boolean;
begin
  SortingApplied := False;
  if Assigned(FState.SortEngine) then
  begin
    // In server mode this routes the ORDER BY instead of writing
    // IndexFieldNames.
    if FState.ServerSortActive or (FilterMode <> vcmClient) then
      RefreshSorting
    else
    begin
      // A server sort that was turned off can have left this disabled.
      FState.SortEngine.ClientApplyEnabled := True;
      FState.SortEngine.ApplySorting;
    end;
    SortingApplied := True;
  end;
  SetAggregationDirty;
  Refresh;
  if SortingApplied then
    DoAfterSort(nil);
end;

function TVittixDBGridController.IsUpdating: Boolean;
begin
  Result := FState.Updating;
end;

procedure TVittixDBGridController.SetGlobalSearchIncludeMemo(
  const Value: Boolean);
begin
  if FState.GlobalSearchIncludeMemo = Value then Exit;
  FState.GlobalSearchIncludeMemo := Value;
  if Assigned(FState.FilterEngine) then
    FState.FilterEngine.GlobalSearchIncludeMemo := Value;
end;

procedure TVittixDBGridController.SetGlobalFilter(const Text: string);
begin
  if not Assigned(FState.FilterEngine) then
    Exit;

  FState.FilterEngine.GlobalSearchText := Text;
  RefreshFiltering;
  // When the server provider took the WHERE, the client engine stays off;
  // otherwise the client path applies here (which also fixed the pre-2.0
  // no-op when the engine was already active).
  if not FState.ServerFilterActive then
  begin
    if FState.FilterEngine.Active and Assigned(FState.Dataset) and FState.Dataset.Active then
      FState.FilterEngine.ApplyFilter
    else
      FState.FilterEngine.Active := Text <> '';
  end;
  SetAggregationDirty;
  Refresh;
  DoFilterApplied('');
end;

procedure TVittixDBGridController.ClearFilters;
begin
  if not Assigned(FState.FilterEngine) then
    Exit;

  // Clearing also drops any applied filter set (the engine's Clear removes
  // the OR-groups and the per-column texts) and the server WHERE.
  FState.FilterEngine.Clear;
  if Assigned(FState.AggregationEngine) then
    FState.AggregationEngine.SetExactFilterInvalid(False);
  FFilterSets.ClearActiveName;
  FFilterSets.UpdateFilterSetHint;
  if FState.ServerFilterActive then
  begin
    if Assigned(FState.Provider) then
      FState.Provider.ClearFilter;
    FState.ServerFilterActive := False;
    FRouting.UpdateServerHint('');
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
    Assigned(FState.Grid) and
    Assigned(FState.Grid.DataSource) and
    Assigned(FState.Grid.DataSource.DataSet) and
    FState.Grid.DataSource.DataSet.Active;
end;

function TVittixDBGridController.FindInfoByColumn(
  AColumn: TColumn): TVittixDBGridColumnInfo;
var
  I: Integer;
begin
  Result := nil;
  if not Assigned(FState.Grid) or not Assigned(AColumn) then Exit;

  if AColumn.FieldName = '' then Exit;

  for I := 0 to VittixGrid(FState.Grid).ColumnInfo.Count - 1 do
    if SameText(VittixGrid(FState.Grid).ColumnInfo[I].FieldName, AColumn.FieldName) then
      Exit(VittixGrid(FState.Grid).ColumnInfo[I]);
end;

function TVittixDBGridController.FindColumnByField(AField: TField): TColumn;
var
  I: Integer;
begin
  Result := nil;
  if not Assigned(FState.Grid) or not Assigned(AField) then
    Exit;

  for I := 0 to FState.Grid.Columns.Count - 1 do
    if FState.Grid.Columns[I].Field = AField then
      Exit(FState.Grid.Columns[I]);
end;

procedure TVittixDBGridController.CaptureLayout(State: TVittixDBGridLayoutState);
var Grid: TVittixDBGrid;
begin
  if (State = nil) or (FState.Grid = nil) then Exit;
  Grid := VittixGrid(FState.Grid);
  FPersistence.CaptureColumns(FState.Grid, Grid.ColumnInfo, State,
    Grid.FooterVisible, Grid.AlternatingRowColors, Grid.AlternateRowColor, FFilterSets.ActiveName);
  State.Grouping.Assign(Grid.Grouping);
  State.MasterDetail.Assign(Grid.MasterDetail);
  State.SelectionCheckboxes := Grid.SelectionCheckboxes;
  State.FilterRowVisible := Grid.FilterRowVisible;
  State.ColumnBandsVisible := Grid.ColumnBandsVisible;
  State.DataRowLines := Grid.DataRowLines;
  State.AppLayoutVersion := FAutoPersist.LayoutSchemaVersion;
end;

procedure TVittixDBGridController.ApplyLayout(State: TVittixDBGridLayoutState);
begin
  if (State = nil) or not Assigned(FState.Grid) then Exit;
  FState.Updating := True;
  FState.Grid.Columns.BeginUpdate;
  try
    FPersistence.ApplyColumns(FState.Grid, VittixGrid(FState.Grid).ColumnInfo, State,
      procedure(Column: TColumn; OldIndex, NewIndex: Integer)
      begin DoColumnMoved(Column, OldIndex, NewIndex) end);
    VittixGrid(FState.Grid).ApplyColumnOverrides;
    // Grid visual properties delegate to this controller (single source of
    // truth), so pushing through the grid setters is sufficient.
    VittixGrid(FState.Grid).FooterVisible := State.FooterVisible;
    VittixGrid(FState.Grid).AlternatingRowColors := State.AlternatingRowColors;
    VittixGrid(FState.Grid).AlternateRowColor := State.AlternateRowColor;
    VittixGrid(FState.Grid).Grouping.Assign(State.Grouping);
    VittixGrid(FState.Grid).MasterDetail.Assign(State.MasterDetail);
    VittixGrid(FState.Grid).SelectionCheckboxes := State.SelectionCheckboxes;
    VittixGrid(FState.Grid).FilterRowVisible := State.FilterRowVisible;
    VittixGrid(FState.Grid).ColumnBandsVisible := State.ColumnBandsVisible;
    VittixGrid(FState.Grid).DataRowLines := State.DataRowLines;
    ApplyState;
  finally
    try
      FState.Grid.Columns.EndUpdate;
    finally
      FState.Updating := False;
    end;
  end;
  // Restore the frozen region from the loaded Pinned flags; this must run
  // outside the FState.Updating guard so its LayoutChanged can reapply FixedCols.
  VittixGrid(FState.Grid).RefreshFrozenColumns;
  // ApplyState ran under the Updating guard, which holds server sorting back.
  if FState.ServerSortActive or (FilterMode <> vcmClient) then
    RefreshSorting;
  // Restore the applied filter set when it still exists; unknown names are
  // skipped silently (ApplyFilterSet returns False).
  if State.ActiveFilterSetName <> '' then
    ApplyFilterSet(State.ActiveFilterSetName);
  SetAggregationDirty;
  Refresh;
  GridLayoutChanged;
  // Fire only after the state is fully applied (and FState.Updating released) so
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
  FAutoPersist.SyncAutoPersistAfterManualLoad(False, '');
end;

procedure TVittixDBGridController.LoadLayoutFromFile(const FileName: string);
begin
  FPersistence.LoadLayoutFromFile(FileName,
    procedure(State: TVittixDBGridLayoutState) begin ApplyLayout(State) end);
  FAutoPersist.SyncAutoPersistAfterManualLoad(True, FileName);
end;

procedure TVittixDBGridController.NotifyGridDestroying;
begin
  FAutoPersist.NotifyGridDestroying;
end;

procedure TVittixDBGridController.NotifyLayoutDirty;
begin
  FAutoPersist.NotifyLayoutDirty;
end;

procedure TVittixDBGridController.ApplyBaselineLayout;
begin
  FAutoPersist.ApplyBaselineLayout;
end;

function TVittixDBGridController.GetAutoSaveLayout: Boolean;
begin
  Result := FAutoPersist.AutoSaveLayout;
end;

procedure TVittixDBGridController.SetAutoSaveLayout(Value: Boolean);
begin
  FAutoPersist.AutoSaveLayout := Value;
end;

function TVittixDBGridController.GetPersistTriggers: TVittixPersistTriggers;
begin
  Result := FAutoPersist.PersistTriggers;
end;

procedure TVittixDBGridController.SetPersistTriggers(Value: TVittixPersistTriggers);
begin
  FAutoPersist.PersistTriggers := Value;
end;

function TVittixDBGridController.GetLayoutSchemaVersion: Integer;
begin
  Result := FAutoPersist.LayoutSchemaVersion;
end;

procedure TVittixDBGridController.SetLayoutSchemaVersion(Value: Integer);
begin
  FAutoPersist.LayoutSchemaVersion := Value;
end;

function TVittixDBGridController.GetAutoSaveDebounceMs: Cardinal;
begin
  Result := FAutoPersist.AutoSaveDebounceMs;
end;

procedure TVittixDBGridController.SetAutoSaveDebounceMs(Value: Cardinal);
begin
  FAutoPersist.AutoSaveDebounceMs := Value;
end;

function TVittixDBGridController.GetLayoutRestored: Boolean;
begin
  Result := FAutoPersist.LayoutRestored;
end;

function TVittixDBGridController.GetOnLayoutAutoSaveError: TVittixLayoutAutoSaveErrorEvent;
begin
  Result := FAutoPersist.OnLayoutAutoSaveError;
end;

procedure TVittixDBGridController.SetOnLayoutAutoSaveError(
  const Value: TVittixLayoutAutoSaveErrorEvent);
begin
  FAutoPersist.OnLayoutAutoSaveError := Value;
end;

procedure TVittixDBGridController.ResetLayout;
var
  I: Integer;
  Col: TColumn;
  Info: TVittixDBGridColumnInfo;
begin
  if not Assigned(FState.Grid) then Exit;

  // Freezing is part of the layout: clear it first so the setter's Pinned
  // sync runs before the column resets below.
  VittixGrid(FState.Grid).UnfreezeAll;
  VittixGrid(FState.Grid).ColumnBandsVisible := False;
  VittixGrid(FState.Grid).DataRowLines := 1;
  VittixGrid(FState.Grid).MasterDetail.Enabled := False;
  VittixGrid(FState.Grid).ClearColumnOverrides;

  FState.Grid.Columns.BeginUpdate;
  try
    if Assigned(FState.Grid.DataSource) and Assigned(FState.Grid.DataSource.DataSet) then
      for I := 0 to FState.Grid.DataSource.DataSet.Fields.Count - 1 do
      begin
        Col := FindColumnByFieldName(FState.Grid.DataSource.DataSet.Fields[I].FieldName);
        if Assigned(Col) then Col.Index := Min(I, FState.Grid.Columns.Count - 1);
      end;
    FState.Grid.Canvas.Font.Assign(FState.Grid.Font);
    for I := 0 to FState.Grid.Columns.Count - 1 do
    begin
      Col := FState.Grid.Columns[I];
      Col.Visible := True;
      if Assigned(Col.Field) then
        Col.Width := Col.Field.DisplayWidth * FState.Grid.Canvas.TextWidth('0');
      Info := FindInfoByColumn(Col);
      if Assigned(Info) then
      begin
        Info.AggregationType := vatNone;
        Info.SummaryExpression := '';
        Info.WordWrap := False;
        Info.HeaderBandPath := '';
        Info.FooterText := '';
        Info.FooterPrefix := '';
        Info.FooterSuffix := '';
        Info.CellConditions.Clear;
      end;
    end;
  finally
    FState.Grid.Columns.EndUpdate;
  end;
  ShowFooter := True;
  if Assigned(FState.AggregationEngine) then FState.AggregationEngine.Clear;
  Clear;
  GridLayoutChanged;
end;

function TVittixDBGridController.ShowColumnSettings(Column: TColumn): Boolean;
begin
  Result := False;
  if not Assigned(FState.Grid) or (FState.Grid.Columns.Count = 0) then Exit;
  if Column = nil then
    Column := FState.Grid.Columns[Max(0, FState.Grid.SelectedIndex)];
  Result := TVittixDBGridColumnSettingsForm.Execute(FState.Grid, Column.FieldName);
end;

procedure TVittixDBGridController.ShowColumnChooser;
begin
  if not Assigned(FState.Grid) then
    Exit;

  if TVittixDBGridColumnChooserForm.Execute(FState.Grid) then
  begin
    // Hiding a frozen column must shrink the frozen region accordingly.
    VittixGrid(FState.Grid).RefreshFrozenColumns;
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
  Grid := VittixGrid(FState.Grid);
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

procedure TVittixDBGridController.SetAggregationScope(Value: TVittixDataScope);
begin
  if FState.AggregationScope = Value then Exit;
  FState.AggregationScope := Value;
  if FState.AggregationEngine <> nil then FState.AggregationEngine.Clear;
  SetAggregationDirty;
  if FActive then Refresh;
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
  if (FState.Grid is TVittixDBGrid) and TVittixDBGrid(FState.Grid).SelectionCheckboxes then
    TVittixDBGrid(FState.Grid).ResetRowSelection;
  if Assigned(FOnAfterSort) then
    FOnAfterSort(Self, Column);
end;

procedure TVittixDBGridController.DoFilterApplied(const FieldName: string);
begin
  if FState.Grid is TVittixDBGrid then TVittixDBGrid(FState.Grid).RefreshFilterRow;
  if (FState.Grid is TVittixDBGrid) and TVittixDBGrid(FState.Grid).SelectionCheckboxes then
    TVittixDBGrid(FState.Grid).ResetRowSelection;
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
  Result := FState.OnValidateFilter;
end;

procedure TVittixDBGridController.SetOnValidateFilter(
  const Value: TFilterValidationEvent);
begin
  FState.OnValidateFilter := Value;
  if Assigned(FState.FilterEngine) then
    FState.FilterEngine.OnValidateFilter := Value;
end;

function TVittixDBGridController.GetOnFormatAggregation: TFormatAggregationEvent;
begin
  Result := FOnFormatAggregation;
end;

procedure TVittixDBGridController.SetOnFormatAggregation(
  const Value: TFormatAggregationEvent);
begin
  FOnFormatAggregation := Value;
  if Assigned(FState.AggregationEngine) then
    FState.AggregationEngine.OnFormatAggregation := Value;
end;

function TVittixDBGridController.GetOnFieldValidation: TFieldValidationEvent;
begin
  Result := FOnFieldValidation;
end;

procedure TVittixDBGridController.SetOnFieldValidation(
  const Value: TFieldValidationEvent);
begin
  FOnFieldValidation := Value;
  if Assigned(FState.SortEngine) then
    FState.SortEngine.OnFieldValidation := Value;
end;

function TVittixDBGridController.FooterDisplayText(
  const FieldName: string): string;
var
  Col: TColumn;
  Info: TVittixDBGridColumnInfo;
begin
  Result := '';
  if not Assigned(FState.Grid) then Exit;

  Col := FindColumnByFieldName(FieldName);
  if not Assigned(Col) then Exit;

  Info := VittixGrid(FState.Grid).ColumnInfoByColumn(Col);
  if not Assigned(Info) then Exit;

  if Info.FooterText <> '' then
    Exit(Info.FooterText);

  if Assigned(FState.AggregationEngine) then
    Result := FState.AggregationEngine.GetAggregationDisplayText(Info);
end;

initialization
  System.Classes.RegisterClass(TVittixDBGridController);

finalization
  System.Classes.UnRegisterClass(TVittixDBGridController);

end.
