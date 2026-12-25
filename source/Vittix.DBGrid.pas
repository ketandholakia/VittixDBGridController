unit Vittix.DBGrid;

{$I Vittix.DBGrid.Defines.inc}

interface

uses
  Winapi.Messages,
  Winapi.Windows,
  System.Classes,
  System.SysUtils,
  System.Types,
  Vcl.Grids,
  Vcl.DBGrids,
  Vcl.Graphics, // Needed for TColor
  Vcl.Controls,
  Vcl.Menus,
  Data.DB,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.ColumnStyle,
  Vittix.DBGrid.Filter.Engine, Vittix.DBGrid.Header.Bands,
  Vittix.DBGrid.Paging.GlobalScroll,
  Vittix.DBGrid.Provider,
  Vittix.DBGrid.Grouping, Vittix.DBGrid.Filter.Row, Vittix.DBGrid.MasterDetail,
  Vittix.DBGrid.Controller,
  Vittix.DBGrid.Controller.Persistence; // TVittixPersistTriggers (not transitive)

type
  TVittixDBGridPersistenceSettings = record
    LayoutStorageFileName: string;
    ChooserStateFileName: string;
    FilterHistoryFileName: string;
    FilterSetsFileName: string;
    PersistenceRootPath: string;
    AutoSaveLayout: Boolean;
    PersistTriggers: TVittixPersistTriggers;
    LayoutSchemaVersion: Integer;
    AutoSaveDebounceMs: Cardinal;
  end;

  // Horizontal arrangement while columns are frozen at the right; all
  // columns are raw grid columns.
  TSideLayout = record
    Scrolling: TArray<Integer>;
    Right: TArray<Integer>;
    Room: Integer;        // width available to the scrolling columns
    LineWidth: Integer;
    MaxScroll: Integer;
  end;

  /// <summary>VCL data grid with controller-owned sorting, filtering,
  /// aggregation, layout persistence, and export support.</summary>
  TVittixDBGrid = class(TDBGrid)
  private
    FColumnsInfo: TVittixDBGridColumns;
    FController: TVittixDBGridController;
    FDataRowLines: Integer;
    FSyncingDataRowHeight, FMultilineHeightActive: Boolean;
    FColumnBandsVisible, FBandMouseDown, FReleaseInBand: Boolean;
    FHeaderBandHeight, FHeaderLevelHeight, FHeaderLevelCount, FLeafTitleHeight: Integer;
    FFilterRow: TVittixDBGridFilterRow;
    FFilterRowVisible, FSyncingFilterRow: Boolean;
    FFilterBandHeight, FFilterTitleHeight: Integer;
    FMasterDetail: TVittixMasterDetailSettings;
    FDetailView: TVittixDBGridDetailView;
    FOnLoadDetails: TVittixLoadDetailsEvent;
    FGrouping: TVittixGroupingSettings;
    FGroupingView: TVittixDBGridGroupView;
    FPersistence: TVittixDBGridPersistenceSettings;
    // Incremental search / copy options (grid-owned settings; the controller
    // reads them through VittixGrid() when handling the routed events)
    FIncrementalSearch: Boolean;
    FIncrementalSearchMode: TVittixIncrementalSearchMode;
    FIncrementalSearchTimeout: Integer;
    FCopyIncludeHeaders: Boolean;
    FAllowPaste: Boolean;
    FAllowColumnSettings: Boolean;
    FOverrides: TVittixColumnOverrides;
    // Header decoration (sort arrows, filter funnels/buttons, context menu)
    FShowSortArrows: Boolean;
    FShowFilterIndicators: Boolean;
    FHeaderMenu: Boolean;
    FCellTooltips: Boolean;
    FTooltipCol, FTooltipRow: Integer;
    FFilterPopupStyle: TVittixFilterPopupStyle;
    FFilterListMaxValues: Integer;
    FOnGetFilterValues: TVittixGetFilterValuesEvent;
    FSelectionCheckboxes: Boolean;
    FSelectionContext: string;
    FHoverColumn: Integer;
    // Re-entrancy guard for AutoFitColumn: the width assignment and any
    // master-detail requery triggered by the scan must not restart it.
    FAutoFitActive: Boolean;
    FHeaderMenuColumn: TColumn;
    FHeaderMenuPopup: TPopupMenu;
    // Frozen (fixed left) column count over the visible columns; the
    // underlying TCustomGrid.FixedCols is derived, not stored.
    FFrozenColumns: Integer;
    FOnFrozenColumnsChanged: TNotifyEvent;
    // Columns frozen at the right. TCustomGrid cannot fix columns there, so
    // while the count is not zero the grid scrolls sideways itself: LeftCol
    // stays put, scrolled-out columns get a raw width of -1 (like hidden
    // ones) and the last scrolling column is cut to fit. Everything the VCL
    // derives from ColWidths then agrees. Column.Width keeps the real width.
    FRightFrozenColumns: Integer;
    // Frozen counts waiting for columns: columns made from the dataset's
    // fields disappear while it is closed. -1 means nothing is waiting.
    FPendingFrozen: Integer;
    FPendingRightFrozen: Integer;
    FSideScroll: Integer;             // scrolling columns hidden at the left
    FSideWidths: TArray<Integer>;     // raw widths as laid out; nil when off
    FSideUpdating: Boolean;
    // Bottom strip reserved for the sibling footer panel inside this grid's
    // client area (0 when the footer is hidden or absent).
    FFooterReserve: Integer;
    // Data routing mode: vcmClient (default) keeps the classic behavior.
    FFilterMode: TVittixFilterMode;
    procedure SetColumnBandsVisible(Value: Boolean);
    function BandColumns: TArray<TVittixHeaderBandColumn>;
    function ClippedHeaderColumn(ACol: Integer): TRect;
    function InBandArea(X,Y: Integer): Boolean;
    procedure PaintColumnBands;
    procedure DrawBandLeaf(ACol: Integer; const R: TRect);
    procedure DrawLeafTitle(ACol: Integer; const Cell: TRect);
    function PaintsOwnTitle(ACol: Integer): Boolean;
    function OverrideFontVisible: Boolean;
    procedure SetDataRowLines(Value: Integer);
    procedure SyncDataRowHeight;
    procedure SetFilterRowVisible(Value: Boolean);
    procedure SyncFilterRow;
    function ReadFilterRowText(const FieldName: string): string;
    procedure ApplyFilterRowText(const FieldName, Text: string);
    function FilterRowState: string;
    procedure SetSelectionCheckboxes(Value: Boolean);
    function GetSelectionCheckboxesActive: Boolean;
    procedure DrawSelectionCheckbox(ARow: Integer; const Cell: TRect);
    function CheckboxMouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer): Boolean;
    procedure SetMasterDetail(Value: TVittixMasterDetailSettings);
    procedure SetCellTooltips(Value: Boolean);
    procedure SetOnLoadDetails(Value: TVittixLoadDetailsEvent);
    procedure MasterDetailChanged(Sender: TObject);
    procedure SetGrouping(Value: TVittixGroupingSettings);
    procedure GroupingChanged(Sender: TObject);
    procedure DrawHeaderOverlay(ACol: Longint; const ARect: TRect);
    function ResolveHeaderColumn(ACol: Integer): TColumn;
    function HeaderButtonRect(const ACellRect: TRect): TRect;
    function ScalePx(AValue: Integer): Integer;
    procedure EnsureHeaderMenu;
    procedure ShowHeaderMenu(X, Y: Integer; Column: TColumn);
    procedure UpdateHeaderMenuState;
    procedure HeaderMenuItemClick(Sender: TObject);
    function GetIncrementalAggregation: Boolean;
    procedure SetIncrementalAggregation(Value: Boolean);
    function GetAggregationScope: TVittixDataScope;
    procedure SetAggregationScope(Value: TVittixDataScope);
    procedure SyncColumnInfo;
    procedure SetColumnInfo(const Value: TVittixDBGridColumns);
    function GetFooterVisible: Boolean;
    procedure SetFooterVisible(const Value: Boolean);
    function GetDataSource: TDataSource;
    procedure SetDataSource(Value: TDataSource);
    procedure SetFrozenColumns(const Value: Integer);
    procedure ApplyFrozenColumns(ANewCount: Integer; ASyncPins: Boolean);
    function RawFrozenColCount(ANewCount: Integer): Integer;
    function VisibleDataColumnCount: Integer;
    function ColumnsUnavailable: Boolean;
    procedure ApplyPendingFrozenColumns;
    function GetFrozenColumns: Integer;
    function GetRightFrozenColumns: Integer;
    procedure SyncPinnedFlags(ANewCount: Integer);
    procedure SetRightFrozenColumns(const Value: Integer);
    procedure SyncPinnedRightFlags;
    function SideScrollActive: Boolean;
    function SideLayout: TSideLayout;
    procedure LayoutSideScroll;
    procedure UpdateSideScrollBar(const ALayout: TSideLayout);
    procedure SetSideScroll(AValue: Integer);
    procedure ScrollColumnIntoView(ARawCol: Integer);
    procedure SideColumnResized;
    procedure SetFilterSetsFileName(const Value: string);
    function GetOnFilterSetApplied: TVittixFilterSetAppliedEvent;
    procedure SetOnFilterSetApplied(const Value: TVittixFilterSetAppliedEvent);
    function GetOnFilterSetsChanged: TNotifyEvent;
    procedure SetOnFilterSetsChanged(const Value: TNotifyEvent);
    function GetOnValidateCell: TVittixValidateCellEvent;
    procedure SetOnValidateCell(const Value: TVittixValidateCellEvent);
    function GetOnProviderFallback: TVittixProviderFallbackEvent;
    procedure SetOnProviderFallback(const Value: TVittixProviderFallbackEvent);
    function GetOnProviderError: TVittixProviderErrorEvent;
    procedure SetOnProviderError(const Value: TVittixProviderErrorEvent);

    // Delegated to the controller (single source of truth)
    function GetAlternatingRowColors: Boolean;
    procedure SetAlternatingRowColors(const Value: Boolean);
    function GetAlternateRowColor: TColor;
    procedure SetAlternateRowColor(const Value: TColor);
    procedure SetLayoutStorageFileName(const Value: string);
    procedure SetChooserStateFileName(const Value: string);
    procedure SetFilterHistoryFileName(const Value: string);
    procedure SetPersistenceRootPath(const Value: string);
    procedure SetAutoSaveLayout(const Value: Boolean);
    procedure SetPersistTriggers(const Value: TVittixPersistTriggers);
    procedure SetLayoutSchemaVersion(const Value: Integer);
    procedure SetAutoSaveDebounceMs(const Value: Cardinal);
    function GetOnLayoutAutoSaveError: TVittixLayoutAutoSaveErrorEvent;
    procedure SetOnLayoutAutoSaveError(const Value: TVittixLayoutAutoSaveErrorEvent);
    procedure ColumnInfoChanged(Sender: TObject);

    // Notification events delegate to the controller's storage so assigning
    // through the grid or the controller reaches the same handlers and an
    // operation fires exactly once.
    function GetOnAfterSort: TVittixAfterSortEvent;
    procedure SetOnAfterSort(const Value: TVittixAfterSortEvent);
    function GetOnSortError: TVittixSortErrorEvent;
    procedure SetOnSortError(const Value: TVittixSortErrorEvent);
    function GetOnFilterApplied: TVittixFilterAppliedEvent;
    procedure SetOnFilterApplied(const Value: TVittixFilterAppliedEvent);
    function GetOnAfterApplyLayout: TNotifyEvent;
    procedure SetOnAfterApplyLayout(const Value: TNotifyEvent);
    function GetOnColumnMoved: TVittixColumnMovedEvent;
    procedure SetOnColumnMoved(const Value: TVittixColumnMovedEvent);
    function GetOnFormatCell: TVittixFormatCellEvent;
    procedure SetOnFormatCell(const Value: TVittixFormatCellEvent);
    function GetOnIncrementalSearch: TVittixIncrementalSearchEvent;
    procedure SetOnIncrementalSearch(const Value: TVittixIncrementalSearchEvent);

  protected
    procedure Loaded; override;
    procedure Paint; override;
    procedure LayoutChanged; override;
    procedure LinkActive(Value: Boolean); override;
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    procedure CreateWnd; override;
    function CreateColumns: TDBGridColumns; override;
    procedure ColumnMoved(FromIndex, ToIndex: Longint); override;
    procedure ColWidthsChanged; override;
    procedure SetColumnAttributes; override;
    procedure ColEnter; override;
    procedure TimedScroll(Direction: TGridScrollDirection); override;

    // Controller integration via virtual overrides instead of event-hooking:
    // application code can freely assign OnTitleClick/OnDrawColumnCell/etc.
    // without silently unhooking sorting, colors, or the filter popup.
    procedure WndProc(var Message: TMessage); override;
    procedure TitleClick(Column: TColumn); override;
    procedure DrawColumnCell(const Rect: TRect; DataCol: Integer;
      Column: TColumn; State: TGridDrawState); override;
    procedure DrawCell(ACol, ARow: Longint; ARect: TRect;
      AState: TGridDrawState); override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState;
      X, Y: Integer); override;
    procedure MouseUp(Button: TMouseButton; Shift: TShiftState; X,Y: Integer); override;
    procedure MouseMove(Shift: TShiftState; X, Y: Integer); override;
    procedure DblClick; override;
    procedure KeyDown(var Key: Word; Shift: TShiftState); override;
    procedure KeyPress(var Key: Char); override;
    procedure ChangeScale(M, D: Integer; isDpiChange: Boolean); override;
    procedure WMVScroll(var Message: TWMVScroll); message WM_VSCROLL;
    procedure WMHScroll(var Message: TWMHScroll); message WM_HSCROLL;
    procedure WMDpiChanged(var Message: TMessage); message WM_DPICHANGED;
    procedure WMNCCalcSize(var Message: TWMNCCalcSize); message WM_NCCALCSIZE;
    procedure CMMouseLeave(var Message: TMessage); message CM_MOUSELEAVE;
    procedure CMHintShow(var Message: TCMHintShow); message CM_HINTSHOW;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure BeforeDestruction; override;
    /// <summary>Adds a ColumnInfo entry for every named column. Called by the
    /// controller before it captures a layout outside LayoutChanged.</summary>
    procedure EnsureColumnInfo;
    procedure RefreshColumnBands;
    function GetHeaderBandCells: TArray<TVittixHeaderBandCell>;
    function GetLeafTitleRect(ACol: Integer): TRect;
    property HeaderBandHeight: Integer read FHeaderBandHeight;
    property HeaderBandLevels: Integer read FHeaderLevelCount;
    procedure DefaultDrawWrappedCell(const Rect: TRect; DataCol: Integer;
      Column: TColumn; State: TGridDrawState);
    procedure ResetRowSelection;
    procedure ValidateRowSelection;
    function IsCurrentRowChecked: Boolean;
    function ToggleCurrentRowSelection: Boolean;
    property SelectionCheckboxesActive: Boolean read GetSelectionCheckboxesActive;
    procedure RefreshFilterRow;
    property FilterRow: TVittixDBGridFilterRow read FFilterRow;
    procedure RefreshMasterDetail;
    property DetailView: TVittixDBGridDetailView read FDetailView;
    procedure RefreshGrouping;
    property GroupingView: TVittixDBGridGroupView read FGroupingView;

    /// <summary>Returns the metadata for a column's field name, or nil when
    /// the column has no matching metadata.</summary>
    function ColumnInfoByColumn(Column: TColumn): TVittixDBGridColumnInfo;
    /// <summary>Width of the row indicator, or zero when it is hidden.</summary>
    function GetIndicatorWidth: Integer;

    /// <summary>Protected on TCustomDBGrid — exposes the indicator column
    /// offset (0 or 1) without needing a cracker class.</summary>
    function GetIndicatorOffset: Integer;

    /// <summary>Protected on TCustomGrid — exposes the first visible column
    /// index without needing a cracker class.</summary>
    function GetLeftCol: Integer;

    /// <summary>Protected on TCustomGrid — exposes cell pixel geometry
    /// without needing a cracker class.</summary>
    function GetCellRect(ACol, ARow: Integer): TRect;
    /// <summary>The text CellTooltips shows for a data cell, addressed as
    /// MouseCoord returns it; '' when the cell's text fits.</summary>
    function CellTooltipText(ACol, ARow: Integer): string;
    /// <summary>Pastes tab-separated text from the current cell on and returns
    /// the number of rows written. Works whatever AllowPaste is. Raises
    /// EVittixPasteError, before writing anything, when a cell is not
    /// acceptable.</summary>
    function PasteText(const AText: string): Integer;
    /// <summary>PasteText with the clipboard's text.</summary>
    function PasteFromClipboard: Integer;

    /// <summary>Maps an ABSOLUTE grid column index (as supplied by
    /// DrawCell and MouseCoord: the indicator column first, then the
    /// columns in order with the frozen region fixed at the left, scroll
    /// offset included) to its TColumn. Nil for the indicator column and
    /// out-of-range indices.</summary>
    function ColumnAtGridCol(ACol: Integer): TColumn;

    /// <summary>Raises OnColumnMoved through the controller. Call after a
    /// column's display position changed (used by the column chooser and
    /// this grid's ColumnMoved override).</summary>
    procedure NotifyColumnMoved(Column: TColumn; OldIndex, NewIndex: Integer);

    /// <summary>Freezes all visible columns from the left up to and
    /// including AColumn (inclusive). A nil or hidden column is a no-op.</summary>
    procedure FreezeUpToColumn(Column: TColumn);

    /// <summary>Freezes AColumn and all visible columns after it at the
    /// right. A nil or hidden column is a no-op.</summary>
    procedure FreezeFromColumn(Column: TColumn);

    /// <summary>Index in Columns of the first column frozen at the right;
    /// Columns.Count when there is none.</summary>
    function FirstRightFrozenIndex: Integer;

    /// <summary>Removes both frozen regions and clears every column's Pinned
    /// and PinnedRight flags.</summary>
    procedure UnfreezeAll;

    /// <summary>True when the multi-selection contains bookmarks that are
    /// no longer valid for the bound dataset — page-scoped wrappers whose
    /// page was replaced or reloaded, or whose virtual mode is suspended.
    /// The VCL's TBookmarkList.Delete raises only when it reaches a stale
    /// entry, after already deleting every entry processed before it, so a
    /// mixed selection would partially delete. Use
    /// DeleteSelectedRowsSafely for application-driven deletion, or prune
    /// with SelectedRows.Refresh. The grid's Ctrl+Delete path performs
    /// this check automatically.
    /// Always False for datasets that do not implement global page
    /// scrolling.</summary>
    function SelectionHasStaleEntries: Boolean;

    /// <summary>Deletes the selected rows only after every bookmark has
    /// been validated against the bound dataset. Raises EDatabaseError
    /// without deleting anything when the selection contains an invalid
    /// bookmark. An empty selection is a no-op. This protects callers
    /// from the VCL's partial-delete behavior with stale bookmarks.</summary>
    procedure DeleteSelectedRowsSafely;

    /// <summary>Recomputes the frozen region from the per-column Pinned
    /// flags (the leading run of pinned visible columns). Called by the
    /// controller after a layout restore or a column-chooser visibility
    /// change; applications hiding columns directly can call it too.</summary>
    procedure RefreshFrozenColumns;

    /// <summary>Puts each ColumnInfo's TitleCaption, DisplayFormat and Style
    /// on its column, and restores the original values for those that were
    /// emptied. Call it after changing them in code. OnlyApplied limits it to
    /// columns that already have an override in effect.</summary>
    procedure ApplyColumnOverrides(OnlyApplied: Boolean = False);
    /// <summary>Removes every Style, and the captions and formats in effect,
    /// and restores the original values.</summary>
    procedure ClearColumnOverrides;
    /// <summary>What a column looks like without overrides.</summary>
    function ColumnDefaults(Column: TColumn): TVittixColumnDefaults;

    /// <summary>Reserves AHeight pixels at the bottom of the grid's client
    /// area for the sibling footer panel. The reservation is applied in
    /// WM_NCCALCSIZE, so the grid's outer bounds, Align and Anchors are
    /// untouched; 0 restores the full client area. Called by the footer
    /// panel; not a published property.</summary>
    procedure SetFooterReserve(AHeight: Integer);

    /// <summary>Resizes AColumn to fit its title and the widest visible
    /// display text seen in the first rows of the current view.</summary>
    procedure AutoFitColumn(Column: TColumn);

    /// <summary>Auto-fits every visible column.</summary>
    procedure AutoFitAllColumns;

    /// <summary>Opens the existing filter popup for AColumn and applies its
    /// result through the controller.</summary>
    procedure ShowColumnFilterPopup(Column: TColumn);

    /// <summary>Controller that owns the grid's engines and operational
    /// methods. The grid owns its lifetime.</summary>
    property Controller: TVittixDBGridController read FController;

    /// <summary>Grid column index currently hovered in the title row
    /// (-1 when none). Exposed for tests and status displays.</summary>
    property HoverColumn: Integer read FHoverColumn;
  published
    /// <summary>Per-field sorting, filtering, aggregation, display, and
    /// export settings. Entries are matched by FieldName. Streamed into the
    /// DFM and editable with the collection editor; assigning a collection
    /// copies its entries rather than taking ownership.</summary>
    property ColumnInfo: TVittixDBGridColumns
      read FColumnsInfo write SetColumnInfo;

    /// <summary>Shows the aggregation footer at runtime and its static
    /// preview in the form designer. Default True.</summary>
    property FooterVisible: Boolean read GetFooterVisible write SetFooterVisible default True;

    /// <summary>Paints alternating data rows with AlternateRowColor when
    /// enabled. Default True.</summary>
    property AlternatingRowColors: Boolean
      read GetAlternatingRowColors write SetAlternatingRowColors default True;

    /// <summary>Background color for alternating rows.</summary>
    property AlternateRowColor: TColor
      read GetAlternateRowColor write SetAlternateRowColor default $00F7F7F7;

    /// <summary>Enables type-ahead locate: printable characters accumulate
    /// into a search buffer and the grid locates the first record whose
    /// primary sort column (or current column, when unsorted) starts with
    /// the buffer. Default True.</summary>
    property IncrementalSearch: Boolean
      read FIncrementalSearch write FIncrementalSearch default True;

    /// <summary>Idle period in milliseconds after which the incremental
    /// search buffer resets (default 1000). Zero or less expires the buffer
    /// after every keystroke.</summary>
    property IncrementalSearchTimeout: Integer
      read FIncrementalSearchTimeout write FIncrementalSearchTimeout default 1000;

    /// <summary>Controls when IncrementalSearch consumes printable keys.
    /// ismAuto (default) searches only when the grid cannot enter in-place
    /// editing (no dgEditing, or the grid/column/dataset is read-only), so
    /// typing starts an edit on a writable grid. ismAlways is the pre-2.1
    /// behavior (always search while IncrementalSearch is True). ismOff
    /// disables search. IncrementalSearch = False still turns search off
    /// regardless of this mode.</summary>
    property IncrementalSearchMode: TVittixIncrementalSearchMode
      read FIncrementalSearchMode write FIncrementalSearchMode default ismAuto;

    /// <summary>When True, a plain Ctrl+C copies the selection with a TSV
    /// header row of the visible column captions. Ctrl+Shift+C always
    /// includes headers regardless of this setting. Default False.</summary>
    property CopyIncludeHeaders: Boolean
      read FCopyIncludeHeaders write FCopyIncludeHeaders default False;

    /// <summary>Lets Ctrl+V and Shift+Insert paste copied spreadsheet cells
    /// into the rows and columns from the current cell on.</summary>
    property AllowPaste: Boolean read FAllowPaste write FAllowPaste default False;

    /// <summary>Adds "Column Settings..." to the header menu, so users can
    /// change captions, fonts, colors, alignment, order and more.</summary>
    property AllowColumnSettings: Boolean
      read FAllowColumnSettings write FAllowColumnSettings default False;

    /// <summary>Number of leading visible columns kept fixed while the rest
    /// of the grid scrolls horizontally (default 0). The setter clamps to
    /// 0..VisibleColumnCount-1 and marks the frozen columns as Pinned in
    /// ColumnInfo so the layout schema persists them.</summary>
    property FrozenColumns: Integer
      read GetFrozenColumns write SetFrozenColumns default 0;
    /// <summary>Number of visible columns frozen at the right edge. Clamped
    /// so that at least one column scrolls. When the grid is too narrow for
    /// them they scroll with the rest.</summary>
    property RightFrozenColumns: Integer
      read GetRightFrozenColumns write SetRightFrozenColumns default 0;

    /// <summary>Draws sort-direction arrows (and the sort index for
    /// multi-column sorts) in the title row. Default True.</summary>
    property ShowSortArrows: Boolean
      read FShowSortArrows write FShowSortArrows default True;

    /// <summary>Draws a funnel glyph on title cells whose column has an
    /// active filter, plus a filter button while the header cell is hovered.
    /// Default True.</summary>
    property ShowFilterIndicators: Boolean
      read FShowFilterIndicators write FShowFilterIndicators default True;

    /// <summary>Right-clicking the title row opens the header context menu
    /// (sort, filter, freeze, chooser, auto-fit). When False the legacy
    /// right-click behavior (filter popup / Ctrl+right-click chooser) is
    /// used. Default True.</summary>
    property HeaderMenu: Boolean
      read FHeaderMenu write FHeaderMenu default True;

    /// <summary>Shows a data cell's full text as a hint when it does not fit.
    /// Setting it also turns ShowHint on.</summary>
    property CellTooltips: Boolean
      read FCellTooltips write SetCellTooltips default False;

    /// <summary>vfpChecklist opens the column filter as a list of values with
    /// tick boxes.</summary>
    property FilterPopupStyle: TVittixFilterPopupStyle
      read FFilterPopupStyle write FFilterPopupStyle default vfpOperator;
    /// <summary>Most values a checklist shows; 0 is unlimited.</summary>
    property FilterListMaxValues: Integer
      read FFilterListMaxValues write FFilterListMaxValues default 10000;
    property OnGetFilterValues: TVittixGetFilterValuesEvent
      read FOnGetFilterValues write FOnGetFilterValues;

    // Notification events (storage owned by the controller; see private
    // getters/setters above). Sender in the handlers is the controller.
    property OnAfterSort: TVittixAfterSortEvent
      read GetOnAfterSort write SetOnAfterSort;
    property OnSortError: TVittixSortErrorEvent
      read GetOnSortError write SetOnSortError;
    property OnFilterApplied: TVittixFilterAppliedEvent
      read GetOnFilterApplied write SetOnFilterApplied;
    property OnAfterApplyLayout: TNotifyEvent
      read GetOnAfterApplyLayout write SetOnAfterApplyLayout;
    property OnColumnMoved: TVittixColumnMovedEvent
      read GetOnColumnMoved write SetOnColumnMoved;

    /// <summary>Formats an unselected data cell after declarative rules.
    /// Sender is the controller; handlers must not navigate the dataset.</summary>
    property OnFormatCell: TVittixFormatCellEvent read GetOnFormatCell write SetOnFormatCell;

    /// <summary>Fired after every incremental search keystroke was
    /// processed. Sender is the controller; SearchText is the active search
    /// buffer ('' after a reset) and Found reports whether it located a
    /// record. Shares storage with the controller's OnIncrementalSearch.</summary>
    property OnIncrementalSearch: TVittixIncrementalSearchEvent
      read GetOnIncrementalSearch write SetOnIncrementalSearch;

    /// <summary>Fired after the frozen region changed (FrozenColumns
    /// assignment, FreezeUpToColumn, UnfreezeAll, or a recompute from the
    /// Pinned flags). Sender is the grid.</summary>
    property OnFrozenColumnsChanged: TNotifyEvent
      read FOnFrozenColumnsChanged write FOnFrozenColumnsChanged;

    /// <summary>Data routing mode. vcmClient (default) evaluates filters
    /// and sorting in the client engine exactly as before; vcmServer
    /// pushes them through the assigned Controller.Provider; vcmAuto uses
    /// the server when the provider can handle the dataset and every
    /// condition is expressible. Old DFMs load as vcmClient.</summary>
    property IncrementalAggregation: Boolean
      read GetIncrementalAggregation write SetIncrementalAggregation default False;
    property AggregationScope: TVittixDataScope
      read GetAggregationScope write SetAggregationScope default vdsDefault;
    property FilterMode: TVittixFilterMode
      read FFilterMode write FFilterMode default vcmClient;

    /// <summary>Fired when server-side filtering fell back to the client
    /// engine. Shares storage with the controller's OnProviderFallback.
    /// </summary>
    property OnProviderFallback: TVittixProviderFallbackEvent
      read GetOnProviderFallback write SetOnProviderFallback;

    /// <summary>Fired when the provider's re-query raised; set Handled to
    /// swallow. Shares storage with the controller's OnProviderError.
    /// </summary>
    property OnProviderError: TVittixProviderErrorEvent
      read GetOnProviderError write SetOnProviderError;

    /// <summary>Fired after a saved filter set was applied. Shares storage
    /// with the controller's OnFilterSetApplied, so an assignment on either
    /// surface fires exactly once. Sender is the controller.</summary>
    property OnFilterSetApplied: TVittixFilterSetAppliedEvent
      read GetOnFilterSetApplied write SetOnFilterSetApplied;

    /// <summary>Fired after the saved filter sets changed. Shares storage
    /// with the controller's OnFilterSetsChanged.</summary>
    property OnFilterSetsChanged: TNotifyEvent
      read GetOnFilterSetsChanged write SetOnFilterSetsChanged;

    /// <summary>Per-column validation for every Vittix popup editor; runs
    /// after the built-in Required/Min/Max rules. Shares storage with the
    /// controller's OnValidateCell, so an assignment on either surface
    /// fires exactly once.</summary>
    property OnValidateCell: TVittixValidateCellEvent
      read GetOnValidateCell write SetOnValidateCell;

    /// <summary>Layout JSON file used by controller save/load calls when
    /// no explicit file name is passed.</summary>
    property LayoutStorageFileName: string
      read FPersistence.LayoutStorageFileName write SetLayoutStorageFileName;

    /// <summary>File for the column chooser's saved state.</summary>
    property ChooserStateFileName: string
      read FPersistence.ChooserStateFileName write SetChooserStateFileName;

    /// <summary>File for the filter popup's value history.</summary>
    property FilterHistoryFileName: string
      read FPersistence.FilterHistoryFileName write SetFilterHistoryFileName;

    /// <summary>File the saved filter sets persist to. Empty resolves to
    /// PersistenceRootPath\filtersets.json on the controller (per-grid
    /// instance setting, never a process-wide global).</summary>
    property FilterSetsFileName: string
      read FPersistence.FilterSetsFileName write SetFilterSetsFileName;

    /// <summary>Directory used for default layout, chooser, filter history,
    /// and filter set files when their individual paths are empty.</summary>
    property PersistenceRootPath: string
      read FPersistence.PersistenceRootPath write SetPersistenceRootPath;

    /// <summary>Master switch for automatic runtime layout save/restore
    /// (driven by PersistTriggers). Default False.</summary>
    property AutoSaveLayout: Boolean
      read FPersistence.AutoSaveLayout write SetAutoSaveLayout default False;

    /// <summary>When the layout is auto-loaded/saved. vptOnColumnChange adds
    /// a debounced save after resize/move/sort/visibility changes.</summary>
    property PersistTriggers: TVittixPersistTriggers
      read FPersistence.PersistTriggers write SetPersistTriggers
      default [vptOnDataOpen, vptOnDataClose, vptOnDestroy];

    /// <summary>Application revision of the saved layout. A file saved under
    /// a different value is ignored on auto-load (baseline kept).</summary>
    property LayoutSchemaVersion: Integer
      read FPersistence.LayoutSchemaVersion write SetLayoutSchemaVersion default 1;

    /// <summary>Debounce window (ms) for vptOnColumnChange saves; 0 saves
    /// immediately.</summary>
    property AutoSaveDebounceMs: Cardinal
      read FPersistence.AutoSaveDebounceMs write SetAutoSaveDebounceMs default 500;

    /// <summary>Fired when an automatic layout save failed; the exception is
    /// swallowed afterwards. Shares storage with the controller.</summary>
    property OnLayoutAutoSaveError: TVittixLayoutAutoSaveErrorEvent
      read GetOnLayoutAutoSaveError write SetOnLayoutAutoSaveError;

    property ColumnBandsVisible: Boolean read FColumnBandsVisible write SetColumnBandsVisible default False;
    property DataRowLines: Integer read FDataRowLines write SetDataRowLines default 1;
    property FilterRowVisible: Boolean read FFilterRowVisible write SetFilterRowVisible default False;

    property SelectionCheckboxes: Boolean read FSelectionCheckboxes write SetSelectionCheckboxes default False;

    property MasterDetail: TVittixMasterDetailSettings read FMasterDetail write SetMasterDetail;
    property OnLoadDetails: TVittixLoadDetailsEvent read FOnLoadDetails write SetOnLoadDetails;
    property Grouping: TVittixGroupingSettings read FGrouping write SetGrouping;

    property DataSource: TDataSource read GetDataSource write SetDataSource;

    property Align;
    property Anchors;
    property Options;
    property Columns;
    property Font;
    property TitleFont;
    property Color;
    property FixedColor;
    property PopupMenu;

    property OnTitleClick;
    property OnDrawColumnCell;
    property OnMouseDown;
    property OnKeyDown;
    property OnKeyUp;
    property OnDblClick;
    property OnColEnter;
    property OnColExit;
  end;

implementation

uses
  Vittix.DBGrid.Strings, Vittix.DBGrid.Paste, Vittix.DBGrid.Clipboard,
  Vcl.Forms, Vcl.Themes,
  System.Math, System.UITypes,
  Vittix.DBGrid.Styles,
  Vittix.DBGrid.Diagnostics, Vittix.DBGrid.Selection, Vittix.DBGrid.Renderer;

type
  // Observe native column font changes without replacing application events.
  TVittixMultilineColumns = class(TDBGridColumns)
  protected
    procedure Update(Item: TCollectionItem); override;
  end;

procedure TVittixMultilineColumns.Update(Item: TCollectionItem);
begin
  inherited;
  if Grid is TVittixDBGrid then TVittixDBGrid(Grid).SyncDataRowHeight;
end;

function TVittixDBGrid.CreateColumns: TDBGridColumns;
begin
  Result := TVittixMultilineColumns.Create(Self, TColumn);
end;

{ TVittixDBGrid }

procedure TVittixDBGrid.SetDataRowLines(Value: Integer);
begin
  Value := EnsureRange(Value, 1, 32);
  if Value = FDataRowLines then Exit;
  FDataRowLines := Value;
  SyncDataRowHeight;
  Invalidate;
end;

procedure TVittixDBGrid.SyncDataRowHeight;
var Measure: TBitmap; I, LineHeight, H: Integer; Titles: TArray<Integer>;
  Info: TVittixDBGridColumnInfo; Grown: Boolean;
begin
  if FSyncingDataRowHeight or (FDataRowLines < 1) or
    (csLoading in ComponentState) or (csDestroying in ComponentState) then Exit;
  Grown := OverrideFontVisible;
  if (FDataRowLines = 1) and not FMultilineHeightActive and not Grown then Exit;
  FSyncingDataRowHeight := True;
  try
    Measure := TBitmap.Create;
    try
      Measure.Canvas.Font.Assign(Font);
      LineHeight := Measure.Canvas.TextHeight('Wg');
      if (FDataRowLines > 1) or Grown then
        for I := 0 to Columns.Count - 1 do
          if Columns[I].Visible then
          begin
            if FDataRowLines = 1 then
            begin
              // Designed fonts keep the height the VCL gives a single line.
              Info := ColumnInfoByColumn(Columns[I]);
              if (Info = nil) or not (vcsFont in Info.Style.Assigned) then Continue;
            end;
            Measure.Canvas.Font.Assign(Columns[I].Font);
            LineHeight := Max(LineHeight, Measure.Canvas.TextHeight('Wg'));
          end;
      H := LineHeight * FDataRowLines + 3;
      if dgRowLines in Options then Inc(H, ActualGridLineWidth);
    finally Measure.Free end;
    if DefaultRowHeight <> H then
    begin
      // VCL clears all row extents when DefaultRowHeight changes. Preserve
      // title bands (including the filter row); data rows remain uniform.
      SetLength(Titles, FixedRows);
      for I := 0 to High(Titles) do Titles[I] := RowHeights[I];
      DefaultRowHeight := H;
      for I := 0 to High(Titles) do RowHeights[I] := Titles[I];
    end;
    FMultilineHeightActive := (FDataRowLines > 1) or Grown;
  finally FSyncingDataRowHeight := False end;
end;

function TVittixDBGrid.OverrideFontVisible: Boolean;
var
  I: Integer;
  Info: TVittixDBGridColumnInfo;
begin
  Result := False;
  if FColumnsInfo = nil then Exit;
  for I := 0 to Columns.Count - 1 do
    if Columns[I].Visible then
    begin
      Info := ColumnInfoByColumn(Columns[I]);
      if (Info <> nil) and (vcsFont in Info.Style.Assigned) then Exit(True);
    end;
end;

procedure TVittixDBGrid.ApplyColumnOverrides(OnlyApplied: Boolean);
var
  I: Integer;
  Info: TVittixDBGridColumnInfo;
begin
  if (FOverrides = nil) or (FColumnsInfo = nil) then Exit;
  Columns.BeginUpdate;
  try
    for I := 0 to FColumnsInfo.Count - 1 do
    begin
      Info := FColumnsInfo[I];
      if (Info.FieldName = '') or (OnlyApplied and not FOverrides.Applied(Info.FieldName)) then
        Continue;
      if FController <> nil then
        FOverrides.Apply(FController.FindColumnByFieldName(Info.FieldName),
          Info.TitleCaption, Info.DisplayFormat, Info.Style, CurrentPPI);
    end;
  finally
    Columns.EndUpdate;
  end;
end;

procedure TVittixDBGrid.ClearColumnOverrides;
var
  I: Integer;
  Info: TVittixDBGridColumnInfo;
begin
  if (FOverrides = nil) or (FColumnsInfo = nil) then Exit;
  FColumnsInfo.BeginUpdate;
  try
    for I := 0 to FColumnsInfo.Count - 1 do
    begin
      Info := FColumnsInfo[I];
      Info.Style := TVittixColumnStyle.Empty;
      if not FOverrides.Applied(Info.FieldName) then Continue;
      Info.TitleCaption := '';
      Info.DisplayFormat := '';
    end;
  finally
    FColumnsInfo.EndUpdate;
  end;
  ApplyColumnOverrides(True);
end;

function TVittixDBGrid.ColumnDefaults(Column: TColumn): TVittixColumnDefaults;
begin
  Result := FOverrides.Defaults(Column, CurrentPPI);
end;

procedure TVittixDBGrid.DefaultDrawWrappedCell(const Rect: TRect; DataCol: Integer;
  Column: TColumn; State: TGridDrawState);
begin
  if Column = nil then Exit;
  if not Enabled then Canvas.Font.Color := clGrayText;
  TVittixDBGridRenderer.DrawWrappedCell(Canvas, Rect, Column,
    (Column.BiDiMode = bdRightToLeft) and
    UseRightToLeftAlignmentForField(Column.Field, Column.Alignment));
end;

function TVittixDBGrid.ReadFilterRowText(const FieldName: string): string;
var Info: TVittixDBGridColumnInfo;
begin
  Result := ''; if FColumnsInfo = nil then Exit;
  Info := FColumnsInfo.FindByFieldName(FieldName);
  if (Info <> nil) and Info.HasFilter then Result := Info.FilterText;
end;

function TVittixDBGrid.FilterRowState: string;
begin
  Result := '';
  if (FController = nil) or not FController.Active or (FController.FilterEngine = nil) then
    Exit(SVittixEnableControllerFirst);
  if (DataSource = nil) or (DataSource.DataSet = nil) or not DataSource.DataSet.Active then
    Exit(SVittixOpenDatasetFirst);
  if DataSource.DataSet.State <> dsBrowse then Exit(SVittixFinishEditFirst);
  if (FController.ActiveFilterSetName <> '') or (Length(FController.FilterEngine.GetStoredGroups) > 0) then
    Exit(SVittixClearSetFirst);
  if FController.FilterEngine.GlobalSearchText <> '' then Exit(SVittixClearSearchFirst);
end;

procedure TVittixDBGrid.ApplyFilterRowText(const FieldName, Text: string);
begin
  if FController = nil then raise EInvalidOp.Create('Grid controller is not available');
  FController.ApplyColumnFilterText(FieldName, Text);
end;

procedure TVittixDBGrid.SetFilterRowVisible(Value: Boolean);
begin
  FFilterRowVisible := Value; SyncFilterRow;
end;

procedure TVittixDBGrid.RefreshFilterRow;
begin SyncFilterRow end;

procedure TVittixDBGrid.SetColumnBandsVisible(Value: Boolean);
begin FColumnBandsVisible:=Value; RefreshColumnBands end;

procedure TVittixDBGrid.RefreshColumnBands;
begin SyncFilterRow; Invalidate end;

function TVittixDBGrid.ClippedHeaderColumn(ACol: Integer): TRect;
var Clip, Fixed: TRect;
begin
  Result:=Rect(0,0,0,0);
  if (ACol<0) or (ACol>=ColCount) or not (dgTitles in Options) then Exit;
  Result:=GetCellRect(ACol,0); Clip:=ClientRect;
  if (FixedCols>0) and (ACol>=FixedCols) then
  begin
    Fixed:=GetCellRect(FixedCols-1,0);
    if UseRightToLeftAlignment then Clip.Right:=Fixed.Left-GridLineWidth
    else Clip.Left:=Fixed.Right+GridLineWidth;
  end;
  if not IntersectRect(Result,Result,Clip) then Result:=Rect(0,0,0,0);
end;

function TVittixDBGrid.BandColumns: TArray<TVittixHeaderBandColumn>;
var I,N,Raw: Integer; Info: TVittixDBGridColumnInfo;
begin
  SetLength(Result,Columns.Count); N:=0;
  for I:=0 to Columns.Count-1 do
    if Columns[I].Visible then
    begin
      Raw:=I+GetIndicatorOffset; Info:=nil;
      if (FColumnsInfo<>nil) and (Columns[I].FieldName<>'') then Info:=FColumnsInfo.FindByFieldName(Columns[I].FieldName);
      Result[N].Path:=nil;
      if Info<>nil then Result[N].Path:=TVittixHeaderBands.ParsePath(Info.HeaderBandPath);
      Result[N].ColumnIndex:=I;
      Result[N].Frozen:=(Raw<FixedCols) or (I>=FirstRightFrozenIndex);
      Result[N].Bounds:=ClippedHeaderColumn(Raw); Inc(N);
    end;
  SetLength(Result,N);
end;

function TVittixDBGrid.GetHeaderBandCells: TArray<TVittixHeaderBandCell>;
begin
  Result:=nil;
  if FHeaderBandHeight>0 then Result:=TVittixHeaderBands.Build(BandColumns,FHeaderLevelHeight);
end;

function TVittixDBGrid.GetLeafTitleRect(ACol: Integer): TRect;
begin
  Result:=Rect(0,0,0,0);
  if not (dgTitles in Options) or (FixedRows<>1) or (ACol<0) or (ACol>=ColCount) then Exit;
  Result:=GetCellRect(ACol,0);
  Inc(Result.Top,FHeaderBandHeight);
  if FLeafTitleHeight>0 then Result.Bottom:=Result.Top+FLeafTitleHeight;
end;

function TVittixDBGrid.InBandArea(X,Y: Integer): Boolean;
begin Result:=(FHeaderBandHeight>0) and (X>=0) and (X<ClientWidth) and (Y>=0) and (Y<FHeaderBandHeight) end;

procedure TVittixDBGrid.SyncFilterRow;
var Eligible, FilterActive: Boolean; OldReserve,I,N,Raw: Integer; R: TRect;
  ColumnsForRow: TArray<TVittixFilterRowColumn>; Measure: TBitmap;
begin
  if FSyncingFilterRow or (csLoading in ComponentState) or
    (csDesigning in ComponentState) or (csDestroying in ComponentState) then Exit;
  FSyncingFilterRow:=True;
  try
    OldReserve:=FHeaderBandHeight+FFilterBandHeight;
    Eligible:=(Parent<>nil) and (dgTitles in Options) and (FixedRows=1) and
      (FGroupingView=nil) and (FDetailView=nil);
    if not Eligible then
    begin
      if (OldReserve>0) and (dgTitles in Options) and (FixedRows=1) and
        (RowHeights[0]=FLeafTitleHeight+OldReserve) then RowHeights[0]:=FLeafTitleHeight;
      FHeaderBandHeight:=0; FHeaderLevelCount:=0; FFilterBandHeight:=0;
      if FFilterRow<>nil then FFilterRow.Visible:=False;
      if not FFilterRowVisible and (FFilterRow<>nil) and not FFilterRow.Applying then FreeAndNil(FFilterRow);
      Exit;
    end;
    if (OldReserve=0) or (RowHeights[0]<>FLeafTitleHeight+OldReserve) then FLeafTitleHeight:=RowHeights[0];
    FHeaderLevelCount:=0;
    if FColumnBandsVisible then FHeaderLevelCount:=TVittixHeaderBands.Depth(BandColumns);
    FHeaderLevelHeight:=0;
    if FHeaderLevelCount>0 then
    begin
      Measure:=TBitmap.Create;
      try Measure.Canvas.Font.Assign(TitleFont);
        FHeaderLevelHeight:=Max(MulDiv(18,CurrentPPI,96),Measure.Canvas.TextHeight('Wg')+MulDiv(6,CurrentPPI,96));
      finally Measure.Free end;
    end;
    FHeaderBandHeight:=FHeaderLevelCount*FHeaderLevelHeight;
    FFilterTitleHeight:=FLeafTitleHeight+FHeaderBandHeight;
    FilterActive:=FFilterRowVisible; FFilterBandHeight:=0;
    if FilterActive then FFilterBandHeight:=MulDiv(26,CurrentPPI,96);
    if RowHeights[0]<>FFilterTitleHeight+FFilterBandHeight then RowHeights[0]:=FFilterTitleHeight+FFilterBandHeight;
    if not FilterActive then
    begin
      if FFilterRow<>nil then FFilterRow.Visible:=False;
      if (FFilterRow<>nil) and not FFilterRow.Applying then FreeAndNil(FFilterRow);
      Exit;
    end;
    if FFilterRow=nil then begin FFilterRow:=TVittixDBGridFilterRow.Create(nil); FFilterRow.Parent:=Self end;
    FFilterRow.Font.Assign(Font); FFilterRow.Bind(DataSource,ReadFilterRowText,ApplyFilterRowText,FilterRowState);
    FFilterRow.SetBounds(0,FFilterTitleHeight,ClientWidth,FFilterBandHeight);
    SetLength(ColumnsForRow,Columns.Count); N:=0;
    for I:=0 to Columns.Count-1 do
    begin
      if Columns[I].FieldName='' then Continue;
      R:=Rect(0,0,0,FFilterBandHeight); Raw:=I+GetIndicatorOffset;
      if Columns[I].Visible then R:=ClippedHeaderColumn(Raw);
      ColumnsForRow[N].FieldName:=Columns[I].FieldName;
      ColumnsForRow[N].Caption:=Columns[I].Title.Caption;
      ColumnsForRow[N].Bounds:=R; ColumnsForRow[N].Enabled:=Columns[I].Field<>nil; Inc(N);
    end;
    SetLength(ColumnsForRow,N); FFilterRow.SyncColumns(ColumnsForRow); FFilterRow.Visible:=True;
  finally FSyncingFilterRow:=False end;
end;

function TVittixDBGrid.GetSelectionCheckboxesActive: Boolean;
begin
  Result := FSelectionCheckboxes and (FGroupingView = nil) and (FDetailView = nil) and
    (dgIndicator in Options) and (dgMultiSelect in Options);
end;

procedure TVittixDBGrid.SetSelectionCheckboxes(Value: Boolean);
begin
  FSelectionCheckboxes := Value;
  if Value then Options := Options + [dgIndicator, dgMultiSelect];
  ValidateRowSelection; LayoutChanged; Invalidate;
end;

procedure TVittixDBGrid.ResetRowSelection;
var Changed: Boolean;
begin
  Changed := SelectedRows.Count > 0;
  SelectedRows.Clear; FSelectionContext := ''; ValidateRowSelection;
  Invalidate;
  if Changed and (FController <> nil) then FController.Refresh;
end;

procedure TVittixDBGrid.ValidateRowSelection;
var Context: string; Info: TVittixDBGridColumnInfo; I: Integer;
begin
  if not FSelectionCheckboxes then Exit;
  if not TVittixRowSelection.ScopeSafe(Self) then
  begin SelectedRows.Clear; FSelectionContext := ''; Exit end;
  Context := TVittixRowSelection.ContextKey(Self);
  if (FController <> nil) and (FController.FilterEngine <> nil) then
    Context := Context + #0 + FController.FilterEngine.GlobalSearchText;
  if FColumnsInfo <> nil then
    for I := 0 to FColumnsInfo.Count - 1 do
    begin
      Info := FColumnsInfo[I];
      if Info.HasFilter then Context := Context + #0 + Info.FieldName + ':' + Info.FilterText;
    end;
  if (FSelectionContext <> '') and (Context <> FSelectionContext) then
    SelectedRows.Clear;
  FSelectionContext := Context;
end;

function TVittixDBGrid.IsCurrentRowChecked: Boolean;
begin
  ValidateRowSelection;
  Result := SelectionCheckboxesActive and TVittixRowSelection.Checked(Self);
end;

function TVittixDBGrid.ToggleCurrentRowSelection: Boolean;
begin
  ValidateRowSelection;
  Result := SelectionCheckboxesActive and TVittixRowSelection.Toggle(Self);
  if Result then
  begin
    Invalidate;
    if FController <> nil then FController.Refresh;
  end;
end;

procedure TVittixDBGrid.DrawSelectionCheckbox(ARow: Integer; const Cell: TRect);
var BufferRow, Saved: Integer; Checked, Available: Boolean;
begin
  Canvas.Brush.Color := FixedColor; Canvas.FillRect(Cell);
  BufferRow := ARow - Ord(dgTitles in Options);
  if (BufferRow < 0) or (DataLink = nil) or not DataLink.Active or
    (DataLink.DataSet = nil) or (BufferRow >= DataLink.RecordCount) or
    DataLink.DataSet.IsEmpty then Exit;
  Saved := DataLink.ActiveRecord;
  try
    DataLink.ActiveRecord := BufferRow;
    Available := TVittixRowSelection.Available(Self);
    Checked := TVittixRowSelection.Checked(Self);
    TVittixRowSelection.Draw(Self, Canvas, Cell, Checked, Available);
  finally DataLink.ActiveRecord := Saved end;
end;

function TVittixDBGrid.CheckboxMouseDown(Button: TMouseButton; Shift: TShiftState;
  X, Y: Integer): Boolean;
var Coord: TGridCoord; BufferRow, Saved: Integer; Mark: TBookmark; D: TDataSet;
begin
  Result := False;
  if not SelectionCheckboxesActive or (Button <> mbLeft) then Exit;
  Coord := MouseCoord(X, Y);
  if Coord.X <> 0 then Exit;
  Result := True; // consume header/blank/editing clicks without native posting
  if Assigned(OnMouseDown) then OnMouseDown(Self, Button, Shift, X, Y);
  if ssDouble in Shift then Exit;
  if (DataLink = nil) or not DataLink.Active or not TVittixRowSelection.Available(Self) then Exit;
  BufferRow := Coord.Y - Ord(dgTitles in Options);
  if (BufferRow < 0) or (BufferRow >= DataLink.RecordCount) then Exit;
  if Showing and CanFocus then SetFocus;
  if not TVittixRowSelection.Available(Self) then Exit;
  D := DataLink.DataSet; Saved := DataLink.ActiveRecord;
  try DataLink.ActiveRecord := BufferRow; Mark := Copy(D.Bookmark)
  finally DataLink.ActiveRecord := Saved end;
  if not D.BookmarkValid(Mark) then Exit;
  D.GotoBookmark(Mark);
  ToggleCurrentRowSelection;
end;

procedure TVittixDBGrid.SetMasterDetail(Value: TVittixMasterDetailSettings);
begin if Value <> nil then FMasterDetail.Assign(Value) end;

procedure TVittixDBGrid.SetOnLoadDetails(Value: TVittixLoadDetailsEvent);
begin FOnLoadDetails := Value; MasterDetailChanged(Self) end;

procedure TVittixDBGrid.MasterDetailChanged(Sender: TObject);
begin
  if (FMasterDetail = nil) or (csLoading in ComponentState) or
    (csDesigning in ComponentState) or (csDestroying in ComponentState) then Exit;
  if not FMasterDetail.Enabled or ((FGrouping <> nil) and FGrouping.Enabled) or (Parent = nil) then
  begin
    if FDetailView <> nil then
      if FDetailView.Busy then begin FDetailView.InvalidateRows; FDetailView.Visible := False end
      else begin FreeAndNil(FDetailView); LayoutChanged end;
    SyncFilterRow; Exit;
  end;
  if FDetailView = nil then
  begin
    FDetailView := TVittixDBGridDetailView.Create(nil);
    FDetailView.Parent := Self; FDetailView.Align := alClient;
  end;
  FDetailView.Configure(Self, FMasterDetail, FOnLoadDetails,
    function: Boolean
    begin
      Result := True;
      if Assigned(FController) and Assigned(FController.FilterEngine) then
        Result := FController.FilterEngine.AcceptCurrentRecord;
    end);
  FDetailView.Visible := True; FDetailView.BringToFront;
  SyncFilterRow;
end;

procedure TVittixDBGrid.RefreshMasterDetail;
begin
  if (FDetailView <> nil) and FDetailView.Busy then raise EVittixMasterDetailError.Create('Master-detail is busy');
  MasterDetailChanged(Self);
  if FDetailView <> nil then FDetailView.RefreshMasters;
end;

procedure TVittixDBGrid.SetGrouping(Value: TVittixGroupingSettings);
begin
  if Value <> nil then FGrouping.Assign(Value);
end;

procedure TVittixDBGrid.GroupingChanged(Sender: TObject);
var OutputScale: Integer;
begin
  if (FGrouping = nil) or (csLoading in ComponentState) or
    (csDesigning in ComponentState) or (csDestroying in ComponentState) then Exit;
  if not FGrouping.Enabled then
  begin
    if FGroupingView <> nil then begin FreeAndNil(FGroupingView); LayoutChanged end;
    MasterDetailChanged(Self);
    Exit;
  end;
  MasterDetailChanged(Self);
  if FGroupingView = nil then
  begin
    FGroupingView := TVittixDBGridGroupView.Create(nil);
    FGroupingView.Parent := Self;
    FGroupingView.Align := alClient;
    FGroupingView.BringToFront;
  end;
  OutputScale := -1;
  if FController <> nil then OutputScale := FController.ExactAvgOutputScale;
  FGroupingView.Configure(Self, FColumnsInfo, FGrouping,
    function: Boolean
    begin
      Result := True;
      if Assigned(FController) and Assigned(FController.FilterEngine) then
        Result := FController.FilterEngine.AcceptCurrentRecord;
    end, OutputScale);
  SyncFilterRow;
end;

procedure TVittixDBGrid.RefreshGrouping;
begin
  GroupingChanged(Self);
  if FGroupingView <> nil then FGroupingView.RefreshGroups;
end;



constructor TVittixDBGrid.Create(AOwner: TComponent);
var
  Ctrl: TVittixDBGridController;
begin
  inherited;
  FColumnsInfo := TVittixDBGridColumns.Create(Self);
  FColumnsInfo.OnChange := ColumnInfoChanged;
  FOverrides := TVittixColumnOverrides.Create;
  FGrouping := TVittixGroupingSettings.Create(GroupingChanged);
  FMasterDetail := TVittixMasterDetailSettings.Create(MasterDetailChanged);

  // Defaults for the grid-owned behavior options; matching `default` clauses
  // in the published section keep existing DFMs streaming the same.
  FDataRowLines := 1;
  FIncrementalSearch := True;
  FIncrementalSearchMode := ismAuto;
  FIncrementalSearchTimeout := 1000;
  FCopyIncludeHeaders := False;
  FShowSortArrows := True;
  FShowFilterIndicators := True;
  FHeaderMenu := True;
  FFilterPopupStyle := vfpOperator;
  FFilterListMaxValues := 10000;
  FTooltipCol := -1;
  FTooltipRow := -1;
  FHoverColumn := -1;
  FHeaderMenuColumn := nil;
  FFrozenColumns := 0;
  FPendingFrozen := -1;
  FPendingRightFrozen := -1;
  FFooterReserve := 0;
  FFilterMode := vcmClient;
  // Record fields start zeroed; match the published defaults.
  FPersistence.PersistTriggers := VITTIX_DEFAULT_PERSIST_TRIGGERS;
  FPersistence.LayoutSchemaVersion := VITTIX_DEFAULT_LAYOUT_SCHEMA_VERSION;
  FPersistence.AutoSaveDebounceMs := VITTIX_DEFAULT_AUTOSAVE_DEBOUNCE_MS;

  // Create controller with Self as owner so it is freed automatically.
  // The controller's own constructor defaults (ShowFooter/AlternatingRowColors
  // = True, AlternateRowColor = $00F7F7F7) are the single source of truth for
  // the delegated visual properties — no local copies to keep in sync.
  Ctrl := TVittixDBGridController.Create(Self);
  FController := Ctrl;

  // SetGrid / SetShowFooter must NOT hook anything during construction.
  // The guards inside those methods check csDesigning, but csDesigning is
  // only set AFTER the constructor returns when placed in the IDE.
  // We call them last so all other fields are initialised first,
  // and Loaded will do the actual hooking at the right time.
  Ctrl.Grid := Self;

end;

procedure TVittixDBGrid.BeforeDestruction;
begin
  // Must come first: the layout capture reads Columns, ColumnInfo, Grouping
  // and MasterDetail, which are freed below.
  if Assigned(FController) then
    FController.NotifyGridDestroying;
  if Assigned(FColumnsInfo) then
    FColumnsInfo.OnChange := nil;
  FreeAndNil(FDetailView);
  FreeAndNil(FMasterDetail);
  FreeAndNil(FFilterRow);
  FreeAndNil(FGroupingView);
  FreeAndNil(FGrouping);
  if Assigned(FController) then
    FController.Detach;

  FreeAndNil(FOverrides);
  FreeAndNil(FColumnsInfo);

  inherited;
end;

destructor TVittixDBGrid.Destroy;
begin
  FController := nil;
  inherited;
end;

function TVittixDBGrid.GetDataSource: TDataSource;
begin
  if (csDestroying in ComponentState) then
    Exit(nil);

  if (inherited DataSource <> nil) and
     not (csDestroying in inherited DataSource.ComponentState) then
    Result := inherited DataSource
  else
    Result := nil;
end;

procedure TVittixDBGrid.SetDataSource(Value: TDataSource);
begin
  if inherited DataSource <> Value then
  begin
    inherited DataSource := Value;
    // DESIGN-TIME SAFETY: Object Inspector changes must not trigger engine init.
    if csDesigning in ComponentState then Exit;
    if Assigned(FController) then
      FController.DataSourceChanged;
    GroupingChanged(Self);
  end;
end;

function TVittixDBGrid.GetFooterVisible: Boolean;
begin
  if Assigned(FController) then
    Result := FController.ShowFooter
  else
    Result := True; // default when the controller is absent (early teardown)
end;

procedure TVittixDBGrid.SetFooterVisible(const Value: Boolean);
begin
  if GetFooterVisible = Value then Exit;
  if Assigned(FController) then
    FController.ShowFooter := Value;
  if csDesigning in ComponentState then
    Invalidate;
end;

// --- Delegated visual properties (controller is the source of truth) ---

function TVittixDBGrid.GetAlternatingRowColors: Boolean;
begin
  if Assigned(FController) then
    Result := FController.AlternatingRowColors
  else
    Result := True;
end;

procedure TVittixDBGrid.SetAlternatingRowColors(const Value: Boolean);
begin
  if GetAlternatingRowColors = Value then Exit;
  if Assigned(FController) then
  begin
    FController.AlternatingRowColors := Value;
    Invalidate;
  end;
end;

function TVittixDBGrid.GetAlternateRowColor: TColor;
begin
  if Assigned(FController) then
    Result := FController.AlternateRowColor
  else
    Result := $00F7F7F7;
end;

procedure TVittixDBGrid.SetAlternateRowColor(const Value: TColor);
begin
  if GetAlternateRowColor = Value then Exit;
  if Assigned(FController) then
  begin
    FController.AlternateRowColor := Value;
    if GetAlternatingRowColors then Invalidate;
  end;
end;
// ------------------------

procedure TVittixDBGrid.CreateWnd;
begin
  inherited;
  LayoutSideScroll;
  ScrollColumnIntoView(Col);
  if Assigned(FController) then
    FController.GridLayoutChanged;
  if (FMasterDetail <> nil) and FMasterDetail.Enabled and (FDetailView = nil) then MasterDetailChanged(Self);
end;

{ Controller integration — virtual overrides instead of event hooking.
  Each override lets the application's own OnXxx handler fire through
  inherited, and gives the controller a stable integration point that
  cannot be overwritten by later event assignments. }

procedure TVittixDBGrid.WndProc(var Message: TMessage);
begin
  if Message.Msg = VITTIX_MASTER_DETAIL_IDLE then
  begin MasterDetailChanged(Self); Message.Result := 0; Exit end;
  // Footer teardown can resize during a datasource's inactive notification,
  // before the VCL visual link has consumed that notification. Its RecordCount
  // getter assumes a dataset whenever Active is true. LinkActive's ensuing
  // layout change handles the final row count once that transition completes.
  if (Message.Msg = WM_SIZE) and Assigned(DataLink) and DataLink.Active and
    not Assigned(DataLink.DataSet) then
  begin
    Message.Result := 0;
    Exit;
  end;
  if (Message.Msg = WM_PAINT) and (FFilterRow <> nil) then FFilterRow.RefreshValues;
  inherited WndProc(Message);
  if Message.Msg = WM_SIZE then LayoutSideScroll;
  if (Message.Msg = WM_SIZE) or (Message.Msg = WM_HSCROLL) or
    (Message.Msg = WM_WINDOWPOSCHANGED) or (Message.Msg = CM_FONTCHANGED) then SyncFilterRow;
  if Assigned(FController) and (FController.Grid = Self) and
     not (csDestroying in ComponentState) then
    FController.AfterGridMessage(Message);
end;

procedure TVittixDBGrid.TitleClick(Column: TColumn);
begin
  if FReleaseInBand then Exit;
  inherited TitleClick(Column);
  if Assigned(FController) then
    FController.DoTitleClick(Column);
end;

procedure TVittixDBGrid.DrawColumnCell(const Rect: TRect; DataCol: Integer;
  Column: TColumn; State: TGridDrawState);
var Info: TVittixDBGridColumnInfo;
begin
  TVittixDBGridDiagnostics.Inc(vdcCellDrawCalls);
  if SelectionCheckboxesActive and TVittixRowSelection.Checked(Self) then
    Include(State, gdSelected);

  // Controller tweaks Brush/Font (alternate rows, cell conditions) before
  // any drawing; the application handler (or the default) paints on top.
  if Assigned(FController) then
    FController.DoDrawColumnCell(
      Rect, DataCol, Column, State);
  if Assigned(OnDrawColumnCell) then
    inherited DrawColumnCell(Rect, DataCol, Column, State)
  else
  begin
    Info := nil;
    if (Column <> nil) and (FColumnsInfo <> nil) then Info := FColumnsInfo.FindByFieldName(Column.FieldName);
    if (Info <> nil) and Info.WordWrap then DefaultDrawWrappedCell(Rect, DataCol, Column, State)
    else DefaultDrawColumnCell(Rect, DataCol, Column, State);
  end;
end;

procedure TVittixDBGrid.DrawCell(ACol, ARow: Longint; ARect: TRect;
  AState: TGridDrawState);
begin
  if (ARow=0) and (FHeaderBandHeight>0) then
  begin DrawBandLeaf(ACol,ARect); Exit end;
  if (ARow = 0) and (FFilterBandHeight > 0) then
    ARect.Bottom := ARect.Top + FFilterTitleHeight;
  if (ARow = 0) and PaintsOwnTitle(ACol) then
  begin DrawLeafTitle(ACol, ARect); Exit end;
  if SelectionCheckboxesActive and (ACol = 0) then ValidateRowSelection;
  inherited DrawCell(ACol, ARow, ARect, AState);
  if SelectionCheckboxesActive and (ACol = 0) then
  begin DrawSelectionCheckbox(ARow, ARect); Exit end;
  // Row 0 is the title row while dgTitles is set. The overlay is painted
  // over the VCL's title cell so captions, styles and BiDi stay intact.
  if (ARow = 0) and (dgTitles in Options) and
     (ShowSortArrows or ShowFilterIndicators) then
    DrawHeaderOverlay(ACol, ARect);
end;

procedure TVittixDBGrid.DrawBandLeaf(ACol: Integer; const R: TRect);
var Cell: TRect;
begin
  Cell:=R; Cell.Top:=FHeaderBandHeight; Cell.Bottom:=FFilterTitleHeight;
  DrawLeafTitle(ACol,Cell);
end;

// The VCL ignores a title's color in themed drawing, and its font color while
// a VCL style is active.
function TVittixDBGrid.PaintsOwnTitle(ACol: Integer): Boolean;
var
  Info: TVittixDBGridColumnInfo;
begin
  Result := False;
  if not (dgTitles in Options) or (FColumnsInfo = nil) then Exit;
  Info := ColumnInfoByColumn(ColumnAtGridCol(ACol));
  if Info = nil then Exit;
  Result := (vcsTitleColor in Info.Style.Assigned) or
    ((vcsTitleFont in Info.Style.Assigned) and
     TVittixStylePalette.IsCustomStyleActive(Self));
end;

procedure TVittixDBGrid.DrawLeafTitle(ACol: Integer; const Cell: TRect);
var TextRect: TRect; Column: TColumn; Flags: Cardinal; Align: TAlignment; Text: string;
  Info: TVittixDBGridColumnInfo; Reserve: Integer;
begin
  Canvas.Brush.Style:=bsSolid; Canvas.Brush.Color:=TVittixStylePalette.FaceColor(Self);
  if FixedColor<>clBtnFace then Canvas.Brush.Color:=FixedColor;
  Column:=ResolveHeaderColumn(ACol);
  if Column<>nil then
    if Column.Title.Color<>clBtnFace then Canvas.Brush.Color:=Column.Title.Color;
  Canvas.FillRect(Cell); Canvas.Pen.Color:=TVittixStylePalette.ShadowColor(Self);
  Canvas.MoveTo(Cell.Left,Cell.Bottom-1); Canvas.LineTo(Cell.Right,Cell.Bottom-1);
  Canvas.MoveTo(Cell.Right-1,Cell.Top); Canvas.LineTo(Cell.Right-1,Cell.Bottom);
  if Column=nil then Exit;
  Canvas.Font.Assign(Column.Title.Font);
  if ((Canvas.Font.Color=clWindowText) or (Canvas.Font.Color=clBtnText)) then Canvas.Font.Color:=TVittixStylePalette.TextColor(Self);
  TextRect:=Cell; InflateRect(TextRect,-3,-2); Reserve:=0;
  if ShowFilterIndicators then Inc(Reserve,ScalePx(18));
  Info:=ColumnInfoByColumn(Column);
  if ShowSortArrows and (Info<>nil) and (Info.SortOrder<>vsoNone) then Inc(Reserve,ScalePx(18));
  Dec(TextRect.Right,Reserve);
  Align:=Column.Title.Alignment;
  if UseRightToLeftAlignment then ChangeBiDiModeAlignment(Align);
  Flags:=DT_SINGLELINE or DT_VCENTER or DT_END_ELLIPSIS or DT_NOPREFIX;
  case Align of taCenter: Flags:=Flags or DT_CENTER; taRightJustify: Flags:=Flags or DT_RIGHT end;
  if UseRightToLeftAlignment then Flags:=Flags or DT_RTLREADING;
  Text:=Column.Title.Caption;
  if TextRect.Right>TextRect.Left then
    Winapi.Windows.DrawText(Canvas.Handle,PChar(Text),Length(Text),TextRect,Flags);
  if ShowSortArrows or ShowFilterIndicators then DrawHeaderOverlay(ACol,Cell);
end;

procedure TVittixDBGrid.PaintColumnBands;
var Cell: TVittixHeaderBandCell; Cells: TArray<TVittixHeaderBandCell>; R, Area: TRect; Saved: Integer;
begin
  if FHeaderBandHeight<1 then Exit;
  Cells:=GetHeaderBandCells; Saved:=SaveDC(Canvas.Handle);
  try
    Area:=Rect(0,0,ClientWidth,FHeaderBandHeight);
    IntersectClipRect(Canvas.Handle,Area.Left,Area.Top,Area.Right,Area.Bottom);
    Canvas.Brush.Style:=bsSolid; Canvas.Brush.Color:=TVittixStylePalette.FaceColor(Self);
    if FixedColor<>clBtnFace then Canvas.Brush.Color:=FixedColor;
    Canvas.FillRect(Area);
    Canvas.Font.Assign(TitleFont);
    if (Canvas.Font.Color=clWindowText) or (Canvas.Font.Color=clBtnText) then
      Canvas.Font.Color:=TVittixStylePalette.TextColor(Self);
    for Cell in Cells do
    begin
      Canvas.Brush.Color:=TVittixStylePalette.ShadowColor(Self); Canvas.FrameRect(Cell.Bounds);
      R:=Cell.Bounds; InflateRect(R,-4,-2);
      SetBkMode(Canvas.Handle,TRANSPARENT);
      Winapi.Windows.DrawText(Canvas.Handle,PChar(Cell.Caption),Length(Cell.Caption),R,
        DT_SINGLELINE or DT_VCENTER or DT_CENTER or DT_END_ELLIPSIS or DT_NOPREFIX or DrawTextBiDiModeFlagsReadingOnly);
    end;
  finally RestoreDC(Canvas.Handle,Saved) end;
end;

function TVittixDBGrid.ScalePx(AValue: Integer): Integer;
begin
  Result := Vittix.DBGrid.Styles.ScaleForPPI(AValue, Self);
end;

function TVittixDBGrid.ColumnAtGridCol(ACol: Integer): TColumn;
var
  DataCol: Integer;
begin
  // DrawCell and MouseCoord both supply absolute columns, and
  // TCustomDBGrid.DrawCell maps them with Dec(ACol, FIndicatorOffset) +
  // Columns[ACol], so ACol - IndicatorOffset is the Columns[] index for
  // every non-fixed grid column - frozen region, scrolled or not. (The
  // previous GetLeftCol + (ACol - FixedCols) arithmetic was off by one
  // whenever the indicator column was shown and double-counted the scroll
  // offset, because TCustomGrid.MouseCoord already returns absolute
  // indices with LeftCol >= FixedCols.)
  Result := nil;
  DataCol := ACol - GetIndicatorOffset;
  if (DataCol >= 0) and (DataCol < Columns.Count) then
    Result := Columns[DataCol];
end;

function TVittixDBGrid.ResolveHeaderColumn(ACol: Integer): TColumn;
begin
  Result := ColumnAtGridCol(ACol);
end;

function TVittixDBGrid.HeaderButtonRect(const ACellRect: TRect): TRect;
var
  W: Integer;
begin
  W := ScalePx(18);
  Result := Rect(ACellRect.Right - W, ACellRect.Top + ScalePx(2),
    ACellRect.Right - ScalePx(2), ACellRect.Bottom - ScalePx(2));
  if Result.Right <= Result.Left then
    Result := Rect(ACellRect.Right, ACellRect.Top, ACellRect.Right, ACellRect.Bottom);
end;

procedure TVittixDBGrid.DrawHeaderOverlay(ACol: Longint;
  const ARect: TRect);
var
  Column: TColumn;
  Info: TVittixDBGridColumnInfo;
  Tri: array[0..2] of TPoint;
  Funnel: array[0..3] of TPoint;
  Btn: TRect;
  GlyphSize, X, ArrowX, Count, I, SortIndex: Integer;
  Up, Hovered, HasFilter, MultiSort: Boolean;
begin
  Column := ResolveHeaderColumn(ACol);
  if not Assigned(Column) then Exit;
  Info := ColumnInfoByColumn(Column);
  if not Assigned(Info) then Exit;

  Canvas.Font.Assign(TitleFont);
  Canvas.Brush.Style := bsSolid;
  Canvas.Brush.Color := Canvas.Font.Color;
  Canvas.Pen.Color := Canvas.Font.Color;

  GlyphSize := ScalePx(7);
  Btn := HeaderButtonRect(ARect);
  Hovered := FHoverColumn = Column.Index;
  HasFilter := Info.HasFilter and (Trim(Info.FilterText) <> '');

  // Count sorted columns to decide whether the SortIndex is meaningful.
  Count := 0;
  for I := 0 to FColumnsInfo.Count - 1 do
    if FColumnsInfo[I].SortOrder <> vsoNone then
      Inc(Count);
  MultiSort := Count > 1;

  // Filter area: the button frame appears on hover; the funnel marks an
  // active filter even when the cell is not hovered.
  if ShowFilterIndicators then
  begin
    if Hovered then
      Canvas.FrameRect(Btn);
    if HasFilter or Hovered then
    begin
      X := (Btn.Left + Btn.Right - GlyphSize) div 2;
      Funnel[0] := Point(Btn.Left + ScalePx(3), Btn.Top + ScalePx(3));
      Funnel[1] := Point(Btn.Right - ScalePx(3), Btn.Top + ScalePx(3));
      Funnel[2] := Point((Btn.Left + Btn.Right) div 2 + ScalePx(1),
        (Btn.Top + Btn.Bottom) div 2);
      Funnel[3] := Point((Btn.Left + Btn.Right) div 2 - ScalePx(1),
        (Btn.Top + Btn.Bottom) div 2);
      Canvas.Polygon(Funnel);
    end;
  end;

  if not ShowSortArrows then Exit;
  if Info.SortOrder = vsoNone then Exit;

  // Sort arrow to the left of the filter button area.
  ArrowX := Btn.Left - GlyphSize - ScalePx(4);
  if ArrowX < ARect.Left + ScalePx(2) then
    ArrowX := ARect.Left + ScalePx(2);
  Up := Info.SortOrder = vsoAsc;
  X := (ARect.Top + ARect.Bottom - GlyphSize) div 2;
  if Up then
  begin
    Tri[0] := Point(ArrowX + GlyphSize div 2, X);
    Tri[1] := Point(ArrowX, X + GlyphSize);
    Tri[2] := Point(ArrowX + GlyphSize, X + GlyphSize);
  end
  else
  begin
    Tri[0] := Point(ArrowX, X);
    Tri[1] := Point(ArrowX + GlyphSize, X);
    Tri[2] := Point(ArrowX + GlyphSize div 2, X + GlyphSize);
  end;
  Canvas.Polygon(Tri);

  if MultiSort and (Info.SortIndex >= 0) then
  begin
    SortIndex := Info.SortIndex + 1;
    // The glyphs are filled in the text color, so the number needs a
    // transparent background to stay visible.
    Canvas.Brush.Style := bsClear;
    Canvas.TextOut(ArrowX - Canvas.TextWidth(IntToStr(SortIndex)) - ScalePx(1),
      ARect.Top, IntToStr(SortIndex));
    Canvas.Brush.Style := bsSolid;
  end;
end;

procedure TVittixDBGrid.EnsureHeaderMenu;
const
  // nil is a separator.
  Captions: array[0..14] of PResStringRec = (
    @SVittixMenuSortAsc, @SVittixMenuSortDesc, @SVittixMenuClearSort, nil,
    @SVittixMenuFilter, @SVittixClearFilter, nil,
    @SVittixMenuFreeze, @SVittixMenuFreezeRight, @SVittixMenuUnfreeze, nil,
    @SVittixMenuChooseColumns, @SVittixMenuColumnSettings, @SVittixMenuAutoFitColumn, @SVittixMenuAutoFitAll);
  Tags: array[0..14] of Integer = (1, 2, 3, 0, 4, 5, 0, 6, 11, 7, 0, 8, 12, 9, 10);
var
  I: Integer;
  Item: TMenuItem;
begin
  if Assigned(FHeaderMenuPopup) then Exit;
  FHeaderMenuPopup := TPopupMenu.Create(Self);
  for I := Low(Captions) to High(Captions) do
  begin
    Item := TMenuItem.Create(FHeaderMenuPopup);
    if Captions[I] = nil then
      Item.Caption := '-'
    else
      Item.Caption := LoadResString(Captions[I]);
    Item.Tag := Tags[I];
    if Item.Tag <> 0 then
      Item.OnClick := HeaderMenuItemClick;
    FHeaderMenuPopup.Items.Add(Item);
  end;
end;

procedure TVittixDBGrid.UpdateHeaderMenuState;
var
  Info: TVittixDBGridColumnInfo;
  I: Integer;
begin
  Info := nil;
  if Assigned(FHeaderMenuColumn) then
    Info := ColumnInfoByColumn(FHeaderMenuColumn);
  for I := 0 to FHeaderMenuPopup.Items.Count - 1 do
    case FHeaderMenuPopup.Items[I].Tag of
      5: FHeaderMenuPopup.Items[I].Enabled :=
           Assigned(Info) and Info.HasFilter;
      6, 11: FHeaderMenuPopup.Items[I].Enabled := Assigned(FHeaderMenuColumn);
      7: FHeaderMenuPopup.Items[I].Enabled :=
           (FrozenColumns > 0) or (RightFrozenColumns > 0);
      12: FHeaderMenuPopup.Items[I].Visible := FAllowColumnSettings;
    end;
end;

procedure TVittixDBGrid.HeaderMenuItemClick(Sender: TObject);
var
  Info, Other: TVittixDBGridColumnInfo;
  I: Integer;
begin
  case (Sender as TMenuItem).Tag of
    1, 2:
      begin
        for I := 0 to FColumnsInfo.Count - 1 do
        begin
          Other := FColumnsInfo[I];
          Other.SortOrder := vsoNone;
          Other.SortIndex := -1;
        end;
        Info := nil;
        if Assigned(FHeaderMenuColumn) then
          Info := ColumnInfoByColumn(FHeaderMenuColumn);
        if Assigned(Info) then
        begin
          if (Sender as TMenuItem).Tag = 1 then
            Info.SortOrder := vsoAsc
          else
            Info.SortOrder := vsoDesc;
          Info.SortIndex := 0;
          if Assigned(FController) then
            FController.ApplyState;
        end;
      end;
    3:
      begin
        for I := 0 to FColumnsInfo.Count - 1 do
        begin
          Other := FColumnsInfo[I];
          Other.SortOrder := vsoNone;
          Other.SortIndex := -1;
        end;
        if Assigned(FController) then
          FController.ApplyState;
      end;
    4: ShowColumnFilterPopup(FHeaderMenuColumn);
    5:
      begin
        if Assigned(FHeaderMenuColumn) and Assigned(FController) then
          FController.ClearColumnFilter(FHeaderMenuColumn.FieldName);
      end;
    6: FreezeUpToColumn(FHeaderMenuColumn);
    7: UnfreezeAll;
    8: if Assigned(FController) then FController.ShowColumnChooser;
    9: AutoFitColumn(FHeaderMenuColumn);
    10: AutoFitAllColumns;
    11: FreezeFromColumn(FHeaderMenuColumn);
    12: if Assigned(FController) then FController.ShowColumnSettings(FHeaderMenuColumn);
  end;
  // Sort (1-3), freeze (6/7), chooser (8) and auto-fit (9/10) change the
  // persisted layout; the menu has no direct visibility toggle (the chooser
  // owns visibility).
  if Assigned(FController) and
     ((Sender as TMenuItem).Tag in [1, 2, 3, 6, 7, 8, 9, 10, 11]) then
    FController.NotifyLayoutDirty;
end;

procedure TVittixDBGrid.ShowHeaderMenu(X, Y: Integer; Column: TColumn);
var
  Where: TPoint;
begin
  if not Assigned(Column) then Exit;
  EnsureHeaderMenu;
  FHeaderMenuColumn := Column;
  UpdateHeaderMenuState;
  Where := ClientToScreen(Point(X, Y));
  FHeaderMenuPopup.Popup(Where.X, Where.Y);
end;

procedure TVittixDBGrid.ShowColumnFilterPopup(Column: TColumn);
begin
  if not Assigned(Column) or not Assigned(FController) then Exit;
  FController.ShowFilterPopup(Column);
end;

procedure TVittixDBGrid.AutoFitColumn(Column: TColumn);
var
  W, TestW, Row: Integer;
  Bookmark: TBookmark;
  DataSet: TDataSet;
  DiagScope: TVittixDiagScope;
begin
  // Re-entrancy guard: assigning the width (LayoutChanged) and any
  // master-detail requery triggered while walking the dataset must not
  // restart the scan. The scan itself runs with DisableControls, so the
  // grid is not driven by the cursor moves either way.
  if not Assigned(Column) or FAutoFitActive then Exit;
  FAutoFitActive := True;
  TVittixDBGridDiagnostics.Inc(vdcAutoFitCalls);
  DiagScope := TVittixDiagScope.Start(vdtAutoFitElapsed);
  try
    // Measure in the fonts the cells are actually drawn with: the title
    // caption in the title font, the data in the column font - the grid
    // canvas' current font is whatever the last draw left behind.
    Canvas.Font.Assign(Column.Title.Font);
    W := Canvas.TextWidth(Column.Title.Caption) + ScalePx(28);

    DataSet := nil;
    if Assigned(DataSource) then
      DataSet := DataSource.DataSet;
    if Assigned(DataSet) and DataSet.Active and Assigned(Column.Field) then
    begin
      Canvas.Font.Assign(Column.Font);
      Bookmark := nil;
      DataSet.DisableControls;
      try
        if not DataSet.IsEmpty then
          Bookmark := DataSet.GetBookmark;
        try
          DataSet.First;
          Row := 0;
          // Cap the scan: auto-fit is a convenience, not a full pass over
          // hundreds of thousands of rows.
          while not DataSet.Eof and (Row < 500) do
          begin
            TestW := Canvas.TextWidth(Column.Field.DisplayText) + ScalePx(18);
            if TestW > W then
              W := TestW;
            DataSet.Next;
            Inc(Row);
          end;
          TVittixDBGridDiagnostics.Inc(vdcAutoFitRowsVisited, Row);
        finally
          if Assigned(Bookmark) then
          begin
            try
              if DataSet.BookmarkValid(Bookmark) then
                DataSet.GotoBookmark(Bookmark);
            finally
              DataSet.FreeBookmark(Bookmark);
            end;
          end;
        end;
      finally
        DataSet.EnableControls;
      end;
    end;

    if W < ScalePx(24) then
      W := ScalePx(24);
    Column.Width := W;
  finally
    DiagScope.Stop;
    FAutoFitActive := False;
  end;
end;

procedure TVittixDBGrid.AutoFitAllColumns;
var
  I: Integer;
begin
  for I := 0 to Columns.Count - 1 do
    if Columns[I].Visible then
      AutoFitColumn(Columns[I]);
end;

procedure TVittixDBGrid.MouseDown(Button: TMouseButton; Shift: TShiftState;
  X, Y: Integer);
var
  Coord: TGridCoord;
  Column: TColumn;
  CellRect, ButtonRect: TRect;
  P: TPoint;
begin
  FBandMouseDown:=InBandArea(X,Y);
  if FBandMouseDown then
  begin
    if Assigned(OnMouseDown) then OnMouseDown(Self,Button,Shift,X,Y);
    if (ssDouble in Shift) and Assigned(OnDblClick) then OnDblClick(Self);
    Exit;
  end;
  if CheckboxMouseDown(Button, Shift, X, Y) then Exit;
  // Header decorations intercept the title row: a right-click opens the
  // header menu (HeaderMenu) and a left-click on the hover filter button
  // opens the filter popup. inherited MouseDown runs first so the
  // application's OnMouseDown still fires.
  if (dgTitles in Options) and (Button in [mbLeft, mbRight]) then
  begin
    Coord := MouseCoord(X, Y);
    if Coord.Y = 0 then
    begin
      Column := ResolveHeaderColumn(Coord.X);
      if Assigned(Column) then
      begin
        if (Button = mbRight) and FHeaderMenu then
        begin
          inherited MouseDown(Button, Shift, X, Y);
          ShowHeaderMenu(X, Y, Column);
          Exit;
        end;
        if (Button = mbLeft) and ShowFilterIndicators then
        begin
          CellRect := GetLeafTitleRect(Coord.X);
          ButtonRect := HeaderButtonRect(CellRect);
          P := Point(X, Y);
          if PtInRect(ButtonRect, P) then
          begin
            inherited MouseDown(Button, Shift, X, Y);
            ShowColumnFilterPopup(Column);
            Exit;
          end;
        end;
      end;
    end;
  end;

  // Controller intercepts right-clicks on the title row (filter popup,
  // column chooser). Everything else goes through normal VCL processing.
  if Assigned(FController) and
     FController.DoMouseDown(Button, Shift, X, Y) then
    Exit;
  inherited MouseDown(Button, Shift, X, Y);
end;

procedure TVittixDBGrid.MouseUp(Button: TMouseButton; Shift: TShiftState; X,Y: Integer);
begin
  if FBandMouseDown then
  begin
    FBandMouseDown:=False; MouseCapture:=False;
    if Assigned(OnMouseUp) then OnMouseUp(Self,Button,Shift,X,Y);
    Exit;
  end;
  FReleaseInBand:=InBandArea(X,Y);
  try inherited MouseUp(Button,Shift,X,Y) finally FReleaseInBand:=False end;
end;

procedure TVittixDBGrid.MouseMove(Shift: TShiftState; X, Y: Integer);
var
  Coord: TGridCoord;
  Column: TColumn;
  NewHover: Integer;
begin
  if FBandMouseDown or (InBandArea(X,Y) and not MouseCapture) then
  begin
    if Assigned(OnMouseMove) then OnMouseMove(Self,Shift,X,Y);
    if FHoverColumn<>-1 then begin FHoverColumn:=-1; InvalidateRow(0) end;
    Exit;
  end;
  inherited MouseMove(Shift, X, Y);
  if FCellTooltips then
  begin
    Coord := MouseCoord(X, Y);
    if (Coord.X <> FTooltipCol) or (Coord.Y <> FTooltipRow) then
    begin
      FTooltipCol := Coord.X;
      FTooltipRow := Coord.Y;
      // Restart the hint timer so the next cell is asked for its own text.
      Application.CancelHint;
    end;
  end;
  NewHover := -1;
  if dgTitles in Options then
  begin
    Coord := MouseCoord(X, Y);
    if Coord.Y = 0 then
    begin
      Column := ResolveHeaderColumn(Coord.X);
      if Assigned(Column) then
        NewHover := Column.Index;
    end;
  end;
  if NewHover <> FHoverColumn then
  begin
    FHoverColumn := NewHover;
    // Only the header overlay reacts to the hover - repainting the whole
    // grid on every column change repaints every visible cell for nothing.
    InvalidateRow(0);
  end;
end;

procedure TVittixDBGrid.SetCellTooltips(Value: Boolean);
begin
  FCellTooltips := Value;
  if Value then
    ShowHint := True;
end;

function TVittixDBGrid.CellTooltipText(ACol, ARow: Integer): string;
const
  MaxTooltipText = 2000;
var
  Column: TColumn;
  Info: TVittixDBGridColumnInfo;
  Cell, Measured: TRect;
  BufferRow, Saved, Visible: Integer;
  Text: string;
  Fits: Boolean;
begin
  Result := '';
  if not HandleAllocated or (DataLink = nil) or not DataLink.Active then
    Exit;
  Column := ColumnAtGridCol(ACol);
  BufferRow := ARow - Ord(dgTitles in Options);
  if (Column = nil) or (Column.Field = nil) or (BufferRow < 0) or
     (BufferRow >= DataLink.RecordCount) then
    Exit;
  Cell := CellRect(ACol, ARow);
  Visible := Min(Cell.Right, ClientWidth) - Max(Cell.Left, 0);
  if Visible <= 0 then
    Exit;

  Info := nil;
  if FColumnsInfo <> nil then
    Info := FColumnsInfo.FindByFieldName(Column.FieldName);
  Saved := DataLink.ActiveRecord;
  try
    DataLink.ActiveRecord := BufferRow;
    Text := TVittixDBGridRenderer.CellDisplayText(Column.Field);
    if Text = '' then
      Exit;
    Canvas.Font.Assign(Column.Font);
    if (Info <> nil) and Info.WordWrap and not Assigned(OnDrawColumnCell) then
    begin
      // The same padding and flags as DrawWrappedCell.
      Measured := Rect(0, 0, Max(Cell.Width - 6, 1), 0);
      Winapi.Windows.DrawText(Canvas.Handle, PChar(Text), Length(Text),
        Measured, DT_CALCRECT or DT_WORDBREAK or DT_NOPREFIX or
        DT_EXPANDTABS or DT_EDITCONTROL);
      Fits := (Measured.Height <= Cell.Height - 3) and
        (Measured.Width <= Visible - 6);
    end
    else
      // A memo drawn as a placeholder never shows its text.
      Fits := ((Text = Column.Field.DisplayText) or
          Assigned(OnDrawColumnCell)) and
        (Text.IndexOfAny([#10, #13]) < 0) and
        (Canvas.TextWidth(Text) + 4 <= Visible) and
        // A clipped cell hides the end that right-aligned text sits against.
        ((Column.Alignment = taLeftJustify) or (Visible >= Cell.Width));
  finally
    DataLink.ActiveRecord := Saved;
  end;
  if Fits then
    Exit;
  if Length(Text) > MaxTooltipText then
    Text := Copy(Text, 1, MaxTooltipText) + '...';
  Result := Text;
end;

function TVittixDBGrid.PasteText(const AText: string): Integer;
begin
  if (FGroupingView <> nil) or
     ((FDetailView <> nil) and FDetailView.Visible) then
    raise EVittixPasteError.Create(SVittixPasteUngroup);
  Result := TVittixGridPaste.Execute(Self, AText, OnValidateCell);
end;

function TVittixDBGrid.PasteFromClipboard: Integer;
begin
  Result := PasteText(VittixGetClipboardText);
end;

procedure TVittixDBGrid.CMHintShow(var Message: TCMHintShow);
var
  Coord: TGridCoord;
  Text: string;
begin
  inherited;
  if not FCellTooltips then
    Exit;
  Coord := MouseCoord(Message.HintInfo.CursorPos.X, Message.HintInfo.CursorPos.Y);
  Text := CellTooltipText(Coord.X, Coord.Y);
  if Text = '' then
    Exit; // the grid's own Hint, if any, still applies
  Message.HintInfo.HintStr := Text;
  Message.HintInfo.CursorRect := CellRect(Coord.X, Coord.Y);
  Message.HintInfo.HintMaxWidth := ScalePx(500);
  Message.Result := 0;
end;

procedure TVittixDBGrid.CMMouseLeave(var Message: TMessage);
begin
  inherited;
  // Without this the hover frame stuck to the last hovered header forever
  // after the cursor left the grid.
  if FHoverColumn <> -1 then
  begin
    FHoverColumn := -1;
    InvalidateRow(0);
  end;
end;

procedure TVittixDBGrid.DblClick;
var
  P: TPoint;
  Coord: TGridCoord;
  CellRect: TRect;
  Column: TColumn;
begin
  P:=ScreenToClient(Mouse.CursorPos);
  if InBandArea(P.X,P.Y) then
  begin if Assigned(OnDblClick) then OnDblClick(Self); Exit end;
  if SelectionCheckboxesActive then
  begin
    P := ScreenToClient(Mouse.CursorPos); Coord := MouseCoord(P.X, P.Y);
    if Coord.X = 0 then Exit;
  end;
  // Double-clicking a column border in the title row auto-fits that column.
  if dgTitles in Options then
  begin
    P := ScreenToClient(Mouse.CursorPos);
    Coord := MouseCoord(P.X, P.Y);
    if Coord.Y = 0 then
    begin
      CellRect := GetCellRect(Coord.X, Coord.Y);
      if Abs(P.X - CellRect.Right) <= ScalePx(4) then
      begin
        Column := ResolveHeaderColumn(Coord.X);
        if Assigned(Column) then
        begin
          AutoFitColumn(Column);
          Exit;
        end;
      end;
    end;
  end;

  // Controller consumes double-clicks on memo/date fields (opens the
  // field editor); anything else fires the application's OnDblClick.
  if Assigned(FController) and
     FController.DoDblClick then
    Exit;
  inherited DblClick;
end;

procedure TVittixDBGrid.KeyDown(var Key: Word; Shift: TShiftState);
var
  Paged: IVittixGlobalPageScroll;
  NextKeyEvent: TKeyEvent;
  Raw, Step: Integer;
begin
  if (FDetailView <> nil) and FDetailView.Visible then
  begin
    if FDetailView.Showing and FDetailView.CanFocus then
    begin FDetailView.SetFocus; FDetailView.Perform(WM_KEYDOWN, Key, 0) end;
    Key := 0; Exit;
  end;
  if FGroupingView <> nil then
  begin
    if FGroupingView.Showing and FGroupingView.CanFocus then
    begin FGroupingView.SetFocus; FGroupingView.Perform(WM_KEYDOWN, Key, 0) end;
    Key := 0; Exit;
  end;
  if SelectionCheckboxesActive and not EditorMode and (Key = VK_SPACE) and
    ((Shift = []) or (Shift = [ssCtrl])) then
  begin
    if Assigned(OnKeyDown) then OnKeyDown(Self, Key, Shift);
    if Key = VK_SPACE then ToggleCurrentRowSelection
    else if Key <> 0 then
    begin
      NextKeyEvent := OnKeyDown; OnKeyDown := nil;
      try KeyDown(Key, Shift) finally OnKeyDown := NextKeyEvent end;
    end;
    Key := 0; Exit;
  end;
  // Controller consumes F2 (memo/date field editor) and the selection copy
  // shortcuts; everything else goes through normal VCL key processing.
  if Assigned(FController) and
     FController.DoKeyDown(Key, Shift) then
  begin
    Key := 0;
    Exit;
  end;
  // Ctrl+Home/Ctrl+End call the non-virtual TDataSet.First/Last, which stay
  // on the loaded page of a paged dataset. Route them through global seeks
  // for datasets that implement global page scrolling.
  if (ssCtrl in Shift) and (Key in [VK_HOME, VK_END]) and (DataSource <> nil)
    and Supports(DataSource.DataSet, IVittixGlobalPageScroll, Paged)
    and Paged.GlobalScrollActive then
  begin
    // Mirror the VCL's movement-key selection reset (its ClearSelection is
    // a private local procedure; SelectedRows is the public equivalent).
    if dgMultiSelect in Options then
      SelectedRows.Clear;
    if Key = VK_HOME then
      Paged.GlobalFirst
    else
      Paged.GlobalLast;
    Key := 0;
    Exit;
  end;
  // Selection delete (Ctrl+VK_DELETE) must be all-or-nothing: the VCL's
  // TBookmarkList.Delete iterates its sorted list from the end and raises
  // only when it reaches a stale page-scoped bookmark, after already
  // deleting every entry processed before it — a mixed selection would
  // partially delete (verified). Validate every entry first and refuse the
  // whole operation before any row is deleted. Datasets without global
  // page scrolling use native bookmark semantics and are untouched.
  if (Key = VK_DELETE) and (ssCtrl in Shift) and
     (dgMultiSelect in Options) and
     (SelectedRows.Count > 0) and (DataSource <> nil) and
     Supports(DataSource.DataSet, IVittixGlobalPageScroll, Paged) and
     SelectionHasStaleEntries then
    raise EDatabaseError.Create(
      SVittixSelectionUnloaded);
  // The VCL's arrow, Home and End handling skips columns without a width.
  // Bring the column it should reach into view first.
  if SideScrollActive and not (dgRowSelect in Options) then
    case Key of
      VK_LEFT, VK_RIGHT:
        if ssCtrl in Shift then
        begin
          if (Key = VK_LEFT) <> UseRightToLeftAlignment then SetSideScroll(0);
        end
        else
        begin
          if (Key = VK_LEFT) <> UseRightToLeftAlignment then Step := -1 else Step := 1;
          Raw := Col + Step;
          while (Raw >= GetIndicatorOffset) and (Raw < ColCount) and
            not Columns[Raw - GetIndicatorOffset].Visible do Inc(Raw, Step);
          if (Raw >= GetIndicatorOffset) and (Raw < ColCount) then
            ScrollColumnIntoView(Raw);
        end;
      VK_HOME: if not (ssCtrl in Shift) then SetSideScroll(0);
    end;
  inherited KeyDown(Key, Shift);
end;

procedure TVittixDBGrid.ChangeScale(M, D: Integer; isDpiChange: Boolean);
begin
  inherited ChangeScale(M, D, isDpiChange);
  SyncDataRowHeight;
  SyncFilterRow;
  if FGroupingView <> nil then FGroupingView.InvalidateRows;
  if FDetailView <> nil then MasterDetailChanged(Self);
  // Header glyphs and the design-time footer preview are drawn with
  // DPI-scaled sizes; repaint them at the new scale.
  Invalidate;
end;

procedure TVittixDBGrid.WMDpiChanged(var Message: TMessage);
begin
  Invalidate;
  if Assigned(FController) then
    FController.GridLayoutChanged;
end;

procedure TVittixDBGrid.SetFooterReserve(AHeight: Integer);
begin
  if AHeight < 0 then
    AHeight := 0;
  if FFooterReserve = AHeight then Exit;
  FFooterReserve := AHeight;
  if HandleAllocated then
  begin
    // Recalculate the non-client area synchronously so ClientHeight (and the
    // footer's placement) reflect the new reservation immediately.
    SetWindowPos(Handle, 0, 0, 0, 0, 0,
      SWP_NOMOVE or SWP_NOSIZE or SWP_NOZORDER or SWP_NOACTIVATE or
      SWP_FRAMECHANGED);
    Invalidate;
  end;
end;

procedure TVittixDBGrid.WMNCCalcSize(var Message: TWMNCCalcSize);
begin
  // VCL computes the border/bevel client rect; DefWindowProc (called by the
  // inherited handler) accounts for the native scrollbars. The footer's
  // strip is taken from the bottom of that client rect, which places it
  // between the data area and the horizontal scrollbar.
  inherited;
  if (FFooterReserve > 0) and (Message.CalcSize_Params <> nil) then
    Dec(Message.CalcSize_Params^.rgrc[0].Bottom, FFooterReserve);
end;

procedure TVittixDBGrid.WMVScroll(var Message: TWMVScroll);
var
  Paged: IVittixGlobalPageScroll;
  SI: TScrollInfo;
begin
  // TCustomDBGrid.WMVScroll routes the scrollbar endpoints and edge thumb
  // positions through the non-virtual TDataSet.First/Last, which stay on
  // the loaded page of a paged dataset. Intercept those codes for datasets
  // that implement global page scrolling; line and page scrolling and
  // in-range thumb seeks keep the inherited behavior (the dataset's RecNo
  // setter and MoveBy seek across pages on their own).
  if (DataSource <> nil)
    and Supports(DataSource.DataSet, IVittixGlobalPageScroll, Paged)
    and Paged.GlobalScrollActive then
  begin
    // Mirror the VCL's AcquireFocus before scrolling (private on
    // TCustomDBGrid). Best effort: a disabled or hidden window keeps the
    // old focus and the navigation still runs.
    try
      if CanFocus and not Focused then
        SetFocus;
    except
      on E: EInvalidOperation do;
    end;
    case Message.ScrollCode of
      SB_TOP:
      begin
        Paged.GlobalFirst;
        Exit;
      end;
      SB_BOTTOM:
      begin
        Paged.GlobalLast;
        Exit;
      end;
      SB_THUMBPOSITION, SB_THUMBTRACK:
        if (dgThumbTracking in Options) or
          (Message.ScrollCode = SB_THUMBPOSITION) then
        begin
          SI.cbSize := SizeOf(SI);
          SI.fMask := SIF_ALL;
          GetScrollInfo(Handle, SB_VERT, SI);
          if SI.nTrackPos <= 1 then
            Paged.GlobalFirst
          else if SI.nTrackPos >= Paged.GlobalRecordCount then
            Paged.GlobalLast
          else
          begin
            // The dataset's RecNo setter seeks across pages.
            DataSource.DataSet.RecNo := SI.nTrackPos;
          end;
          Exit;
        end;
    end;
  end;
  inherited;
end;

procedure TVittixDBGrid.KeyPress(var Key: Char);
begin
  if (FGroupingView <> nil) or (FDetailView <> nil) then begin Key := #0; Exit end;
  if SelectionCheckboxesActive and (Key = ' ') and not EditorMode then
  begin Key := #0; Exit end;
  // While the in-place editor is open every keystroke belongs to it — the
  // type-ahead search must not steal or consume anything.
  if EditorMode then
  begin
    inherited KeyPress(Key);
    Exit;
  end;

  // Controller consumes printable characters for the incremental search and
  // Esc/Backspace buffer management; everything else falls through.
  if Assigned(FController) and
     FController.DoKeyPress(Key) then
  begin
    Key := #0;
    Exit;
  end;
  inherited KeyPress(Key);
end;

procedure TVittixDBGrid.SetLayoutStorageFileName(const Value: string);
begin
  if FPersistence.LayoutStorageFileName <> Value then
  begin
    FPersistence.LayoutStorageFileName := Value;
    if Assigned(FController) then
      FController.LayoutStorageFileName := Value;
  end;
end;

procedure TVittixDBGrid.SetChooserStateFileName(const Value: string);
begin
  if FPersistence.ChooserStateFileName <> Value then
    FPersistence.ChooserStateFileName := Value;
end;

procedure TVittixDBGrid.SetFilterHistoryFileName(const Value: string);
begin
  if FPersistence.FilterHistoryFileName <> Value then
    FPersistence.FilterHistoryFileName := Value;
end;

procedure TVittixDBGrid.SetFilterSetsFileName(const Value: string);
begin
  if FPersistence.FilterSetsFileName = Value then Exit;
  FPersistence.FilterSetsFileName := Value;
  // The controller owns the filter set list; keep its target in sync.
  if Assigned(FController) then
    FController.FilterSetsFileName := Value;
end;

function TVittixDBGrid.GetOnFilterSetApplied: TVittixFilterSetAppliedEvent;
begin
  if Assigned(FController) then
    Result := FController.OnFilterSetApplied
  else
    Result := nil;
end;

procedure TVittixDBGrid.SetOnFilterSetApplied(
  const Value: TVittixFilterSetAppliedEvent);
begin
  if Assigned(FController) then
    FController.OnFilterSetApplied := Value;
end;

function TVittixDBGrid.GetOnFilterSetsChanged: TNotifyEvent;
begin
  if Assigned(FController) then
    Result := FController.OnFilterSetsChanged
  else
    Result := nil;
end;

procedure TVittixDBGrid.SetOnFilterSetsChanged(const Value: TNotifyEvent);
begin
  if Assigned(FController) then
    FController.OnFilterSetsChanged := Value;
end;

function TVittixDBGrid.GetOnValidateCell: TVittixValidateCellEvent;
begin
  if Assigned(FController) then
    Result := FController.OnValidateCell
  else
    Result := nil;
end;

procedure TVittixDBGrid.SetOnValidateCell(const Value: TVittixValidateCellEvent);
begin
  if Assigned(FController) then
    FController.OnValidateCell := Value;
end;

function TVittixDBGrid.GetOnProviderFallback: TVittixProviderFallbackEvent;
begin
  if Assigned(FController) then
    Result := FController.OnProviderFallback
  else
    Result := nil;
end;

procedure TVittixDBGrid.SetOnProviderFallback(
  const Value: TVittixProviderFallbackEvent);
begin
  if Assigned(FController) then
    FController.OnProviderFallback := Value;
end;

function TVittixDBGrid.GetOnProviderError: TVittixProviderErrorEvent;
begin
  if Assigned(FController) then
    Result := FController.OnProviderError
  else
    Result := nil;
end;

procedure TVittixDBGrid.SetOnProviderError(
  const Value: TVittixProviderErrorEvent);
begin
  if Assigned(FController) then
    FController.OnProviderError := Value;
end;

procedure TVittixDBGrid.SetAutoSaveLayout(const Value: Boolean);
begin
  FPersistence.AutoSaveLayout := Value;
  if Assigned(FController) then FController.AutoSaveLayout := Value;
end;

procedure TVittixDBGrid.SetPersistTriggers(const Value: TVittixPersistTriggers);
begin
  FPersistence.PersistTriggers := Value;
  if Assigned(FController) then FController.PersistTriggers := Value;
end;

procedure TVittixDBGrid.SetLayoutSchemaVersion(const Value: Integer);
begin
  FPersistence.LayoutSchemaVersion := Value;
  if Assigned(FController) then FController.LayoutSchemaVersion := Value;
end;

procedure TVittixDBGrid.SetAutoSaveDebounceMs(const Value: Cardinal);
begin
  FPersistence.AutoSaveDebounceMs := Value;
  if Assigned(FController) then FController.AutoSaveDebounceMs := Value;
end;

function TVittixDBGrid.GetOnLayoutAutoSaveError: TVittixLayoutAutoSaveErrorEvent;
begin
  if Assigned(FController) then
    Result := FController.OnLayoutAutoSaveError
  else
    Result := nil;
end;

procedure TVittixDBGrid.SetOnLayoutAutoSaveError(
  const Value: TVittixLayoutAutoSaveErrorEvent);
begin
  if Assigned(FController) then FController.OnLayoutAutoSaveError := Value;
end;

procedure TVittixDBGrid.ColumnInfoChanged(Sender: TObject);
begin
  if Assigned(FController) and not (csLoading in ComponentState) and
     not (csDestroying in ComponentState) then
    FController.NotifyLayoutDirty;
end;

procedure TVittixDBGrid.EnsureColumnInfo;
begin
  SyncColumnInfo;
end;

procedure TVittixDBGrid.ColWidthsChanged;
begin
  // The raw widths are not the column widths while the grid scrolls sideways
  // itself, so the VCL must not copy them into Columns.
  if FSideUpdating then Exit;
  if FSideWidths <> nil then SideColumnResized
  else inherited;
  if Assigned(FController) and not (csLoading in ComponentState) and
     not FController.IsUpdating then
    FController.NotifyLayoutDirty;
end;

procedure TVittixDBGrid.SetPersistenceRootPath(const Value: string);
begin
  if FPersistence.PersistenceRootPath <> Value then
  begin
    FPersistence.PersistenceRootPath := Value;
    if Assigned(FController) then
      FController.PersistenceRootPath := Value;
  end;
end;

procedure TVittixDBGrid.Loaded;
begin
  inherited;
  SyncColumnInfo;
  if FRightFrozenColumns > 0 then
  begin
    SyncPinnedRightFlags;
    if not (csDesigning in ComponentState) then
      ScrollBars := System.UITypes.TScrollStyle.ssNone;
  end;
  ApplyPendingFrozenColumns;
  GroupingChanged(Self);
  SyncDataRowHeight;
  SyncFilterRow;

  // DESIGN-TIME SAFETY: Never trigger engine/dataset initialization while
  // the IDE is streaming the DFM. Only do this at true runtime.
  if csDesigning in ComponentState then Exit;

  if Assigned(FController) then
  begin
    FController.RehookGrid;
    FController.DataSourceChanged;
    FController.GridLayoutChanged;
  end;
end;

procedure TVittixDBGrid.Paint;
var
  FooterRect: TRect;
  FooterHeight: Integer;
  I: Integer;
  CellBounds: TRect;
  DiagScope: TVittixDiagScope;
begin
  TVittixDBGridDiagnostics.Inc(vdcGridPaintCalls);
  DiagScope := TVittixDiagScope.Start(vdtPaintElapsed);
  try
    inherited;
    PaintColumnBands;
    if SideScrollActive and (Length(SideLayout.Right) > 0) then
    begin
      // Marks where the frozen columns begin.
      CellBounds := CellRect(SideLayout.Right[0], 0);
      if UseRightToLeftAlignment then I := CellBounds.Right else I := CellBounds.Left - 1;
      Canvas.Pen.Color := TVittixStylePalette.ShadowColor(Self);
      Canvas.Pen.Width := 1;
      Canvas.MoveTo(I, FHeaderBandHeight);
      Canvas.LineTo(I, GridHeight);
    end;
    if not (csDesigning in ComponentState) or not GetFooterVisible then
      Exit;

    // The IDE needs only a visual indication of the footer. Painting directly
    // on the grid avoids creating a child control or starting runtime engines.
    Canvas.Font.Assign(Font);
    Canvas.Font.Style := Canvas.Font.Style + [fsBold];
    FooterHeight := Canvas.TextHeight('Hg') + 8;
    FooterRect := Rect(0, ClientHeight - FooterHeight, ClientWidth, ClientHeight);
    if FooterRect.Top < 0 then
      FooterRect.Top := 0;

    Canvas.Brush.Color := FixedColor;
    Canvas.FillRect(FooterRect);
    Canvas.Pen.Color := clBtnShadow;
    Canvas.MoveTo(FooterRect.Left, FooterRect.Top);
    Canvas.LineTo(FooterRect.Right, FooterRect.Top);
    if RowCount > 1 then
      for I := 0 to ColCount - 1 do
      begin
        CellBounds := CellRect(I, 1);
        if (CellBounds.Right > FooterRect.Left) and
           (CellBounds.Right < FooterRect.Right) then
        begin
          Canvas.MoveTo(CellBounds.Right - 1, FooterRect.Top);
          Canvas.LineTo(CellBounds.Right - 1, FooterRect.Bottom);
        end;
      end;

    Canvas.Brush.Style := bsClear;
    Canvas.TextOut(FooterRect.Left + 5, FooterRect.Top + 4, 'Footer preview');
    Canvas.Brush.Style := bsSolid;
  finally
    DiagScope.Stop;
  end;
end;

procedure TVittixDBGrid.LinkActive(Value: Boolean);
begin
  inherited;
  // Opening creates new columns when they come from the dataset.
  if Value then
  begin
    ApplyColumnOverrides(True);
    ApplyPendingFrozenColumns;
  end;
end;

procedure TVittixDBGrid.LayoutChanged;
begin
  inherited;
  if not (csLoading in ComponentState) then
  begin
    SyncColumnInfo;

    if Assigned(FController) then
      if not FController.IsUpdating then
        FController.GridLayoutChanged;
    if FGroupingView <> nil then FGroupingView.InvalidateRows;
    if FDetailView <> nil then FDetailView.InvalidateRows;
  end;

  // TCustomDBGrid resets FixedCols to the bare indicator offset on every
  // layout change; re-derive the frozen region on top of it. Recomputing
  // the count is deliberately NOT done here (a mid-move or mid-layout
  // recompute would fight the caller) — only the raw FixedCols value is
  // made consistent again.
  if not (csLoading in ComponentState) and not (csDesigning in ComponentState) then
    if GetIndicatorOffset + FFrozenColumns <> FixedCols then
      ApplyFrozenColumns(FFrozenColumns, False);
  if SelectionCheckboxesActive then ColWidths[0] := MulDiv(22, CurrentPPI, 96);
  LayoutSideScroll;
  SyncDataRowHeight;
  SyncFilterRow;
end;

procedure TVittixDBGrid.Notification(AComponent: TComponent;
  Operation: TOperation);
begin
  inherited;

  if csDestroying in ComponentState then
    Exit;

  // NOTE: there is deliberately no opRemove branch for the DataSource.
  // TCustomDBGrid.Notification (inside the inherited call) already sets
  // DataSource := nil for a dying data source, so "AComponent =
  // DataSource" could never match here - the branch was dead. The
  // controller is torn down through the data link instead: TDataSource.
  // Destroy removes the link, whose UpdateState deactivates it and fires
  // ActiveChanged -> DataLinkActiveChanged (no double DataSourceChanged).
  if (Operation = opRemove) and (AComponent = FController) then
  begin
    FController := nil;
    if FDetailView <> nil then FDetailView.InvalidateRows;
  end;
end;

procedure TVittixDBGrid.SyncColumnInfo;
var
  I: Integer;
  Col: TColumn;
  Info: TVittixDBGridColumnInfo;
  InfoIndex: TStringList;
  Added: Boolean;
begin
  Added := False;
  // CRITICAL: FColumnsInfo may be nil if LayoutChanged is called by
  // TDBGrid.Create (via inherited) before we create FColumnsInfo.
  if not Assigned(FColumnsInfo) then Exit;
  if Columns.Count = 0 then Exit;

  InfoIndex := TStringList.Create;
  try
    InfoIndex.CaseSensitive := False;
    InfoIndex.Sorted := True;
    InfoIndex.Duplicates := dupIgnore;

    // Index existing entries once. FindByFieldName uses SameText and returns
    // the first matching item, so dupIgnore preserves that lookup behavior.
    for I := 0 to FColumnsInfo.Count - 1 do
    begin
      Info := FColumnsInfo[I];
      if Info.FieldName <> '' then
        InfoIndex.AddObject(Info.FieldName, Info);
    end;

    for I := 0 to Columns.Count - 1 do
    begin
      Col := Columns[I];
      if Col.FieldName = '' then Continue;

      if InfoIndex.IndexOf(Col.FieldName) < 0 then
      begin
        Info := FColumnsInfo.Add;
        Info.FieldName := Col.FieldName;
        InfoIndex.AddObject(Info.FieldName, Info);
        Added := True;
      end;
    end;
  finally
    InfoIndex.Free;
  end;
  // A count set before the metadata existed still has to reach the layout.
  if Added and (FRightFrozenColumns > 0) then SyncPinnedRightFlags;
end;

procedure TVittixDBGrid.SetColumnInfo(const Value: TVittixDBGridColumns);
begin
  if (Value = nil) or (Value = FColumnsInfo) then Exit;
  // Copy the entries; the grid keeps ownership of its own collection so a
  // streamed DFM instance and an application-assigned instance never share
  // lifetime.
  FColumnsInfo.Assign(Value);
end;

function TVittixDBGrid.ColumnInfoByColumn(Column: TColumn): TVittixDBGridColumnInfo;
begin
  Result := nil;
  if (Column = nil) or (Column.FieldName = '') then Exit;
  Result := FColumnsInfo.FindByFieldName(Column.FieldName);
end;

function TVittixDBGrid.GetIndicatorWidth: Integer;
begin
  if SelectionCheckboxesActive then Result := ColWidths[0]
  else if dgIndicator in Options then
    Result := IndicatorWidth
  else
    Result := 0;
end;

function TVittixDBGrid.GetIndicatorOffset: Integer;
begin
  Result := IndicatorOffset;
end;

function TVittixDBGrid.GetLeftCol: Integer;
begin
  Result := LeftCol;
end;

function TVittixDBGrid.GetCellRect(ACol, ARow: Integer): TRect;
begin
  Result := CellRect(ACol, ARow);
end;

{ --- Notification event delegation (storage lives on the controller) --- }

function TVittixDBGrid.GetOnAfterSort: TVittixAfterSortEvent;
begin
  if Assigned(FController) then
    Result := FController.OnAfterSort
  else
    Result := nil;
end;

function TVittixDBGrid.GetOnSortError: TVittixSortErrorEvent;
begin
  if Assigned(FController) then
    Result := FController.OnSortError
  else
    Result := nil;
end;

procedure TVittixDBGrid.SetOnSortError(const Value: TVittixSortErrorEvent);
begin
  if Assigned(FController) then
    FController.OnSortError := Value;
end;

procedure TVittixDBGrid.SetOnAfterSort(const Value: TVittixAfterSortEvent);
begin
  if Assigned(FController) then
    FController.OnAfterSort := Value;
end;

function TVittixDBGrid.GetOnFilterApplied: TVittixFilterAppliedEvent;
begin
  if Assigned(FController) then
    Result := FController.OnFilterApplied
  else
    Result := nil;
end;

procedure TVittixDBGrid.SetOnFilterApplied(const Value: TVittixFilterAppliedEvent);
begin
  if Assigned(FController) then
    FController.OnFilterApplied := Value;
end;

function TVittixDBGrid.GetOnAfterApplyLayout: TNotifyEvent;
begin
  if Assigned(FController) then
    Result := FController.OnAfterApplyLayout
  else
    Result := nil;
end;

procedure TVittixDBGrid.SetOnAfterApplyLayout(const Value: TNotifyEvent);
begin
  if Assigned(FController) then
    FController.OnAfterApplyLayout := Value;
end;

function TVittixDBGrid.GetOnColumnMoved: TVittixColumnMovedEvent;
begin
  if Assigned(FController) then
    Result := FController.OnColumnMoved
  else
    Result := nil;
end;

procedure TVittixDBGrid.SetOnColumnMoved(const Value: TVittixColumnMovedEvent);
begin
  if Assigned(FController) then
    FController.OnColumnMoved := Value;
end;

function TVittixDBGrid.GetOnFormatCell: TVittixFormatCellEvent;
begin
  if FController <> nil then Result := FController.OnFormatCell else Result := nil;
end;

procedure TVittixDBGrid.SetOnFormatCell(const Value: TVittixFormatCellEvent);
begin
  if FController <> nil then FController.OnFormatCell := Value;
end;

function TVittixDBGrid.GetOnIncrementalSearch: TVittixIncrementalSearchEvent;
begin
  if Assigned(FController) then
    Result := FController.OnIncrementalSearch
  else
    Result := nil;
end;

procedure TVittixDBGrid.SetOnIncrementalSearch(
  const Value: TVittixIncrementalSearchEvent);
begin
  if Assigned(FController) then
    FController.OnIncrementalSearch := Value;
end;

{ --- Frozen (fixed left) columns --- }

function TVittixDBGrid.ColumnsUnavailable: Boolean;
begin
  Result := (Columns.State = csDefault) and
    ((DataLink = nil) or not DataLink.Active);
end;

function TVittixDBGrid.GetFrozenColumns: Integer;
begin
  if FPendingFrozen >= 0 then
    Result := FPendingFrozen
  else
    Result := FFrozenColumns;
end;

function TVittixDBGrid.GetRightFrozenColumns: Integer;
begin
  if FPendingRightFrozen >= 0 then
    Result := FPendingRightFrozen
  else
    Result := FRightFrozenColumns;
end;

procedure TVittixDBGrid.ApplyPendingFrozenColumns;
var
  Count: Integer;
begin
  if (csLoading in ComponentState) or ColumnsUnavailable then Exit;
  // The right region first: the left one is clamped against it.
  if FPendingRightFrozen >= 0 then
  begin
    Count := FPendingRightFrozen;
    FPendingRightFrozen := -1;
    SetRightFrozenColumns(Count);
  end;
  if FPendingFrozen >= 0 then
  begin
    Count := FPendingFrozen;
    FPendingFrozen := -1;
    ApplyFrozenColumns(Count, True);
  end;
end;

function TVittixDBGrid.VisibleDataColumnCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to Columns.Count - 1 do
    if Columns[I].Visible then
      Inc(Result);
end;

procedure TVittixDBGrid.SyncPinnedFlags(ANewCount: Integer);
var
  I, Seen: Integer;
  Info: TVittixDBGridColumnInfo;
  Pinned: Boolean;
begin
  // The per-column Pinned flags mirror the frozen region: the first
  // ANewCount visible columns are pinned, everything after is not.
  Seen := 0;
  for I := 0 to Columns.Count - 1 do
  begin
    if Columns[I].Visible then
      Inc(Seen);
    Pinned := (Seen <= ANewCount) and Columns[I].Visible;
    Info := ColumnInfoByColumn(Columns[I]);
    if Assigned(Info) then
      Info.Pinned := Pinned;
  end;
end;

function TVittixDBGrid.RawFrozenColCount(ANewCount: Integer): Integer;
var
  I, Seen: Integer;
begin
  // TCustomGrid.FixedCols counts RAW grid columns (indicator included) and
  // hidden columns keep raw slots, so the count must cover the first
  // ANewCount VISIBLE columns.
  Result := GetIndicatorOffset;
  if ANewCount <= 0 then
    Exit;

  Seen := 0;
  for I := 0 to Columns.Count - 1 do
  begin
    if Columns[I].Visible then
      Inc(Seen);
    if Seen = ANewCount then
      Exit(GetIndicatorOffset + I + 1);
  end;

  // Fewer visible columns than requested: freeze the whole column area.
  Result := GetIndicatorOffset + Columns.Count;
end;

procedure TVittixDBGrid.ApplyFrozenColumns(ANewCount: Integer; ASyncPins: Boolean);
var
  FixedColsValue: Integer;
begin
  if (csLoading in ComponentState) or ColumnsUnavailable then
  begin
    // No columns to count against yet: keep the number for later.
    if ASyncPins then
      FPendingFrozen := Max(0, ANewCount)
    else if (FPendingFrozen < 0) and (FFrozenColumns > 0) then
      FPendingFrozen := FFrozenColumns;
    if csLoading in ComponentState then Exit;
    ANewCount := 0;
  end;

  // Clamp to 0..VisibleColumnCount-1: freezing every visible column would
  // leave nothing to scroll.
  if ANewCount < 0 then
    ANewCount := 0;
  if ANewCount > VisibleDataColumnCount - 1 - FRightFrozenColumns then
    ANewCount := VisibleDataColumnCount - 1 - FRightFrozenColumns;
  if ANewCount < 0 then
    ANewCount := 0;

  FixedColsValue := RawFrozenColCount(ANewCount);
  // SetFixedCols raises when the value reaches ColCount; clamp instead so
  // a degenerate column set degrades to "no frozen region".
  if (ColCount > 0) and (FixedColsValue > ColCount - 1) then
    FixedColsValue := ColCount - 1;
  if FixedColsValue < 0 then
    FixedColsValue := 0;
  if FixedColsValue <> FixedCols then
  begin
    FixedCols := FixedColsValue;
    LayoutSideScroll;
  end;

  // Sync even when the count is unchanged: UnfreezeAll on an already
  // unfrozen grid must still clear any stray Pinned flags.
  if ASyncPins then
    SyncPinnedFlags(ANewCount);

  if ANewCount <> FFrozenColumns then
  begin
    FFrozenColumns := ANewCount;
    if (FPendingFrozen < 0) and Assigned(FOnFrozenColumnsChanged) then
      FOnFrozenColumnsChanged(Self);
  end;
end;

procedure TVittixDBGrid.SetFrozenColumns(const Value: Integer);
begin
  ApplyFrozenColumns(Value, True);
end;

procedure TVittixDBGrid.FreezeUpToColumn(Column: TColumn);
var
  I, Count: Integer;
begin
  if Column = nil then Exit;

  // Count the visible columns up to and including the target.
  Count := 0;
  for I := 0 to Columns.Count - 1 do
  begin
    if Columns[I].Visible then
      Inc(Count);
    if Columns[I] = Column then
    begin
      // Freezing up to a hidden column has no visual meaning.
      if Column.Visible then
        SetFrozenColumns(Count);
      Exit;
    end;
  end;
end;

procedure TVittixDBGrid.UnfreezeAll;
begin
  SetRightFrozenColumns(0);
  SetFrozenColumns(0);
end;

function TVittixDBGrid.SelectionHasStaleEntries: Boolean;
var
  I: Integer;
  Paged: IVittixGlobalPageScroll;
begin
  Result := False;
  if (DataSource = nil) or (DataSource.DataSet = nil) then
    Exit;
  if not Supports(DataSource.DataSet, IVittixGlobalPageScroll, Paged) then
    Exit;
  for I := 0 to SelectedRows.Count - 1 do
    if not DataSource.DataSet.BookmarkValid(SelectedRows[I]) then
      Exit(True);
end;

procedure TVittixDBGrid.DeleteSelectedRowsSafely;
var
  I: Integer;
  DataSet: TDataSet;
begin
  if SelectedRows.Count = 0 then
    Exit;
  if (DataSource = nil) or (DataSource.DataSet = nil) or
    not DataSource.DataSet.Active then
    raise EDatabaseError.Create('Cannot delete selected rows without an active dataset.');
  DataSet := DataSource.DataSet;
  for I := 0 to SelectedRows.Count - 1 do
    if not DataSet.BookmarkValid(SelectedRows[I]) then
      raise EDatabaseError.Create(
        SVittixSelectionStale);
  SelectedRows.Delete;
end;

procedure TVittixDBGrid.RefreshFrozenColumns;
var
  I, Count, RightCount: Integer;
  Info: TVittixDBGridColumnInfo;
begin
  if ColumnsUnavailable then Exit;
  // The leading run of pinned VISIBLE columns defines the frozen region;
  // hiding one of them (chooser or application code) shrinks it naturally.
  Count := 0;
  for I := 0 to Columns.Count - 1 do
  begin
    if not Columns[I].Visible then
      Continue;
    Info := ColumnInfoByColumn(Columns[I]);
    if Assigned(Info) and Info.Pinned then
      Inc(Count)
    else
      Break;
  end;
  // The right region first: the left one is clamped against it.
  RightCount := 0;
  for I := Columns.Count - 1 downto 0 do
  begin
    if not Columns[I].Visible then
      Continue;
    Info := ColumnInfoByColumn(Columns[I]);
    if Assigned(Info) and Info.PinnedRight then
      Inc(RightCount)
    else
      Break;
  end;
  SetRightFrozenColumns(RightCount);
  ApplyFrozenColumns(Count, False);
end;

{ --- Columns frozen at the right --- }

function TVittixDBGrid.FirstRightFrozenIndex: Integer;
var
  I, Left: Integer;
begin
  Result := Columns.Count;
  Left := Min(FRightFrozenColumns, VisibleDataColumnCount - 1 - FFrozenColumns);
  for I := Columns.Count - 1 downto 0 do
  begin
    if Left <= 0 then Exit;
    if Columns[I].Visible then
    begin
      Dec(Left);
      Result := I;
    end;
  end;
end;

procedure TVittixDBGrid.SyncPinnedRightFlags;
var
  I, First: Integer;
  Info: TVittixDBGridColumnInfo;
begin
  if FColumnsInfo = nil then Exit;
  First := FirstRightFrozenIndex;
  for I := 0 to Columns.Count - 1 do
  begin
    Info := ColumnInfoByColumn(Columns[I]);
    if Assigned(Info) then
      Info.PinnedRight := (I >= First) and Columns[I].Visible;
  end;
end;

procedure TVittixDBGrid.SetRightFrozenColumns(const Value: Integer);
var
  Count, I: Integer;
  Changed: Boolean;
begin
  Count := Max(0, Value);
  if ColumnsUnavailable and not (csLoading in ComponentState) then
  begin
    FPendingRightFrozen := Count;
    if Count > 0 then Exit;
  end;
  if not (csLoading in ComponentState) then
    Count := Max(0, Min(Count, VisibleDataColumnCount - 1 - FFrozenColumns));
  Changed := Count <> FRightFrozenColumns;
  FRightFrozenColumns := Count;
  if csLoading in ComponentState then Exit;
  SyncPinnedRightFlags;
  if not Changed then Exit;
  if not (csDesigning in ComponentState) then
  begin
    if Count = 0 then
    begin
      FSideScroll := 0;
      FSideWidths := nil;
      LayoutChanged; // real widths back before the VCL reads them again
      ScrollBars := System.UITypes.TScrollStyle.ssHorizontal; // the VCL default
    end
    else
    begin
      if FSideWidths = nil then
        // Carry on from where the VCL has scrolled to.
        for I := FixedCols to LeftCol - 1 do
          if ColWidths[I] > 0 then Inc(FSideScroll);
      ScrollBars := System.UITypes.TScrollStyle.ssNone; // this class drives it
      LayoutChanged;
      ScrollColumnIntoView(Col);
    end;
  end;
  if Assigned(FOnFrozenColumnsChanged) then
    FOnFrozenColumnsChanged(Self);
end;

procedure TVittixDBGrid.FreezeFromColumn(Column: TColumn);
var
  I, Count: Integer;
begin
  if (Column = nil) or not Column.Visible then Exit;
  Count := 0;
  for I := Column.Index to Columns.Count - 1 do
    if Columns[I].Visible then
      Inc(Count);
  SetRightFrozenColumns(Count);
end;

function TVittixDBGrid.SideScrollActive: Boolean;
begin
  Result := (FRightFrozenColumns > 0) and HandleAllocated and
    ([csLoading, csDesigning, csDestroying] * ComponentState = []) and
    (ColCount = Columns.Count + GetIndicatorOffset);
end;

function TVittixDBGrid.SideLayout: TSideLayout;
var
  I, First, Used, W: Integer;
begin
  Result := Default(TSideLayout);
  if dgColLines in Options then Result.LineWidth := ActualGridLineWidth;
  Result.Room := ClientWidth;
  for I := 0 to FixedCols - 1 do
    if ColWidths[I] >= 0 then
      Dec(Result.Room, ColWidths[I] + Result.LineWidth);

  First := FirstRightFrozenIndex;
  W := 0;
  for I := First to Columns.Count - 1 do
    if Columns[I].Visible then
      Inc(W, Columns[I].Width + Result.LineWidth);
  // Too narrow to keep them and still scroll the rest: scroll them too.
  if Result.Room - W < ScalePx(40) then First := Columns.Count
  else Dec(Result.Room, W);

  for I := FixedCols - GetIndicatorOffset to Columns.Count - 1 do
    if Columns[I].Visible then
      if I >= First then
        Result.Right := Result.Right + [I + GetIndicatorOffset]
      else
        Result.Scrolling := Result.Scrolling + [I + GetIndicatorOffset];

  // Scrolling stops once the last column is in full view.
  Used := 0;
  Result.MaxScroll := Max(0, High(Result.Scrolling));
  for I := High(Result.Scrolling) downto 0 do
  begin
    Inc(Used, Columns[Result.Scrolling[I] - GetIndicatorOffset].Width + Result.LineWidth);
    if Used > Result.Room then Break;
    Result.MaxScroll := I;
  end;
end;

procedure TVittixDBGrid.LayoutSideScroll;
var
  Layout: TSideLayout;
  Widths: TArray<Integer>;
  I, W, Left, LastShown: Integer;
  Changed: Boolean;
begin
  if FSideUpdating or not SideScrollActive then Exit;
  Layout := SideLayout;
  FSideScroll := EnsureRange(FSideScroll, 0, Layout.MaxScroll);

  SetLength(Widths, ColCount);
  for I := 0 to High(Widths) do
    if I < FixedCols then Widths[I] := ColWidths[I]
    else Widths[I] := -1;
  for I in Layout.Right do
    Widths[I] := Columns[I - GetIndicatorOffset].Width;
  Left := Layout.Room;
  LastShown := -1;
  for I := FSideScroll to High(Layout.Scrolling) do
  begin
    W := Min(Columns[Layout.Scrolling[I] - GetIndicatorOffset].Width,
      Left - Layout.LineWidth);
    if W < 1 then Break;
    LastShown := Layout.Scrolling[I];
    Widths[LastShown] := W;
    Dec(Left, W + Layout.LineWidth);
  end;
  // At the end of the scroll range the last column takes up the slack, so
  // that the frozen columns stay at the edge.
  if (Layout.MaxScroll > 0) and (Length(Layout.Right) > 0) and (Left > 0) and
     (LastShown >= 0) then
    Inc(Widths[LastShown], Left);

  Changed := False;
  FSideUpdating := True;
  BeginUpdate;
  try
    for I := FixedCols to High(Widths) do
      if ColWidths[I] <> Widths[I] then
      begin
        ColWidths[I] := Widths[I];
        Changed := True;
      end;
    FSideWidths := Widths;
    if LeftCol <> FixedCols then
    begin
      LeftCol := FixedCols;
      Changed := True;
    end;
    // Moves an open in-place editor along; locked, it leaves Columns alone.
    if Changed then inherited ColWidthsChanged;
  finally
    EndUpdate;
    FSideUpdating := False;
  end;

  if Changed then
  begin
    Invalidate;
    SyncFilterRow;
    if Assigned(FController) and not FController.IsUpdating then
      FController.GridLayoutChanged;
  end;
  UpdateSideScrollBar(Layout);
end;

procedure TVittixDBGrid.UpdateSideScrollBar(const ALayout: TSideLayout);
var
  Old, New: TScrollInfo;
  I, Page: Integer;
begin
  New := Default(TScrollInfo);
  New.cbSize := SizeOf(New);
  New.fMask := SIF_RANGE or SIF_PAGE or SIF_POS;
  if ALayout.MaxScroll > 0 then
  begin
    Page := 0;
    for I in ALayout.Scrolling do
      if FSideWidths[I] >= 0 then Inc(Page);
    New.nPage := Max(1, Page);
    New.nMax := ALayout.MaxScroll + Integer(New.nPage) - 1;
    New.nPos := FSideScroll;
    if UseRightToLeftAlignment then New.nPos := ALayout.MaxScroll - FSideScroll;
  end;
  Old := Default(TScrollInfo);
  Old.cbSize := SizeOf(Old);
  Old.fMask := New.fMask;
  GetScrollInfo(Handle, SB_HORZ, Old);
  if (Old.nMin = New.nMin) and (Old.nMax = New.nMax) and
     (Old.nPage = New.nPage) and (Old.nPos = New.nPos) then Exit;
  SetScrollInfo(Handle, SB_HORZ, New, True);
  if TStyleManager.IsCustomStyleActive then Perform(WM_NCPAINT, 0, 0);
end;

procedure TVittixDBGrid.SetSideScroll(AValue: Integer);
begin
  AValue := EnsureRange(AValue, 0, SideLayout.MaxScroll);
  if AValue = FSideScroll then Exit;
  FSideScroll := AValue;
  LayoutSideScroll;
end;

procedure TVittixDBGrid.ScrollColumnIntoView(ARawCol: Integer);
var
  Layout: TSideLayout;
  I, Target, First, Used: Integer;
begin
  if not SideScrollActive then Exit;
  Layout := SideLayout;
  Target := -1;
  for I := 0 to High(Layout.Scrolling) do
    if Layout.Scrolling[I] = ARawCol then Target := I;
  if Target < 0 then Exit; // frozen, so always in view
  // The leftmost start that still shows all of the target.
  First := Target;
  Used := 0;
  for I := Target downto 0 do
  begin
    Inc(Used, Columns[Layout.Scrolling[I] - GetIndicatorOffset].Width + Layout.LineWidth);
    if Used > Layout.Room then Break;
    First := I;
  end;
  if FSideScroll > Target then SetSideScroll(Target)
  else if FSideScroll < First then SetSideScroll(First);
end;

procedure TVittixDBGrid.SideColumnResized;
var
  I, Resized, NewWidth: Integer;
begin
  // Hold the VCL off (see ColWidthsChanged), then find out what changed.
  FSideUpdating := True;
  BeginUpdate;
  try
    inherited ColWidthsChanged;
  finally
    EndUpdate;
    FSideUpdating := False;
  end;
  Resized := -1;
  if Length(FSideWidths) = ColCount then
    for I := GetIndicatorOffset to ColCount - 1 do
      if ColWidths[I] <> FSideWidths[I] then
      begin
        Resized := I;
        Break;
      end;
  if Resized >= 0 then
  begin
    NewWidth := ColWidths[Resized];
    // Equal means that Column.Width itself was assigned. Otherwise the user
    // dragged the border; a cut or stretched column changes by the distance.
    if NewWidth <> Columns[Resized - GetIndicatorOffset].Width then
    begin
      if FSideWidths[Resized] >= 0 then
        NewWidth := Max(ScalePx(8), Columns[Resized - GetIndicatorOffset].Width +
          NewWidth - FSideWidths[Resized]);
      FSideWidths[Resized] := ColWidths[Resized];
      Columns[Resized - GetIndicatorOffset].Width := NewWidth;
    end;
  end;
  LayoutSideScroll;
end;

procedure TVittixDBGrid.SetColumnAttributes;
var
  WasUpdating: Boolean;
begin
  // Restores every raw width; LayoutChanged arranges them again.
  WasUpdating := FSideUpdating;
  if FSideWidths <> nil then FSideUpdating := True;
  try
    inherited;
  finally
    FSideUpdating := WasUpdating;
  end;
end;

procedure TVittixDBGrid.ColEnter;
begin
  ScrollColumnIntoView(Col);
  inherited;
end;

procedure TVittixDBGrid.TimedScroll(Direction: TGridScrollDirection);
begin
  if SideScrollActive and (Direction * [sdLeft, sdRight] <> []) then
  begin
    if sdLeft in Direction then SetSideScroll(FSideScroll - 1)
    else SetSideScroll(FSideScroll + 1);
    Direction := Direction - [sdLeft, sdRight];
    if Direction = [] then Exit;
  end;
  inherited TimedScroll(Direction);
end;

procedure TVittixDBGrid.WMHScroll(var Message: TWMHScroll);
var
  Info: TScrollInfo;
  Position, MaxScroll: Integer;
begin
  if not SideScrollActive then
  begin
    inherited;
    Exit;
  end;
  if Visible and CanFocus and TabStop then SetFocus;
  MaxScroll := SideLayout.MaxScroll;
  Info := Default(TScrollInfo);
  Info.cbSize := SizeOf(Info);
  Info.fMask := SIF_ALL;
  GetScrollInfo(Handle, SB_HORZ, Info);
  Position := Info.nPos;
  case Message.ScrollCode of
    SB_LINELEFT: Dec(Position);
    SB_LINERIGHT: Inc(Position);
    SB_PAGELEFT: Dec(Position, Max(1, Integer(Info.nPage) - 1));
    SB_PAGERIGHT: Inc(Position, Max(1, Integer(Info.nPage) - 1));
    SB_THUMBPOSITION, SB_THUMBTRACK: Position := Message.Pos;
    SB_LEFT: Position := 0;
    SB_RIGHT: Position := MaxScroll;
  end;
  if UseRightToLeftAlignment then Position := MaxScroll - Position;
  SetSideScroll(Position);
  Message.Result := 0;
end;

{ --- Column move notifications --- }

procedure TVittixDBGrid.ColumnMoved(FromIndex, ToIndex: Longint);
var
  FromData, ToData: Integer;
  ColIndex: Integer;
  Frozen, FirstRight: Integer;
begin
  // Translate raw grid coordinates into column display indexes (the
  // indicator column occupies raw column 0 when shown).
  FromData := FromIndex - GetIndicatorOffset;
  ToData := ToIndex - GetIndicatorOffset;
  Frozen := FFrozenColumns;
  FirstRight := FirstRightFrozenIndex;

  inherited ColumnMoved(FromIndex, ToIndex);

  // A frozen column cannot leave the frozen region and a scrolling column
  // cannot enter it. The inherited handler has already moved the column;
  // undo it through the same path (TColumn.SetIndex never re-enters
  // MoveColumn, so this cannot recurse) and report nothing.
  if ((Frozen > 0) and
      (((FromData < Frozen) and (ToData >= Frozen)) or
       ((FromData >= Frozen) and (ToData < Frozen)))) or
     ((FromData >= FirstRight) <> (ToData >= FirstRight)) then
  begin
    if (ToData >= 0) and (ToData < Columns.Count) then
      Columns[ToData].Index := FromData;
    Exit;
  end;

  if (ToData >= 0) and (ToData < Columns.Count) then
    NotifyColumnMoved(Columns[ToData], FromData, ToData);
end;

procedure TVittixDBGrid.NotifyColumnMoved(Column: TColumn;
  OldIndex, NewIndex: Integer);
begin
  if Assigned(FController) then
    FController.DoColumnMoved(Column, OldIndex, NewIndex);
end;

function TVittixDBGrid.GetIncrementalAggregation: Boolean;
begin
  Result := (FController <> nil) and FController.IncrementalAggregation;
end;

procedure TVittixDBGrid.SetIncrementalAggregation(Value: Boolean);
begin
  if FController <> nil then FController.IncrementalAggregation := Value;
end;

function TVittixDBGrid.GetAggregationScope: TVittixDataScope;
begin
  if FController = nil then Result := vdsDefault else Result := FController.AggregationScope;
end;

procedure TVittixDBGrid.SetAggregationScope(Value: TVittixDataScope);
begin
  if FController <> nil then FController.AggregationScope := Value;
end;


end.
