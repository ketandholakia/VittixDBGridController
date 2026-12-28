unit Vittix.DBGrid.Filter.Engine;

interface

uses
  System.Classes,
  System.SysUtils,
  Data.DB,
  Data.FmtBcd,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Exact.Aggregation,
  Vittix.DBGrid.Paging.GlobalScroll;

type
  /// <summary>
  /// Internal cache record to map a column info directly to a TField.
  /// Prevents slow FindField lookups during record iteration.
  /// </summary>
  TFilterFieldMap = record
    Info: TVittixDBGridColumnInfo;
    Field: TField;
    // Memo/blob fields are excluded from global search unless the caller
    // opts in.
    IsMemo: Boolean;
  end;

  /// <summary>One filter condition in a group: the dataset field name and
  /// the filter text in the existing operator-prefix syntax. Parsing and
  /// matching reuse the single operator table and the per-column match
  /// code — nothing is duplicated.</summary>
  TVittixFilterCondition = record
    FieldName: string;
    FilterText: string;
  end;

  /// <summary>An ordered list of filter groups. Conditions inside one group
  /// are ANDed, groups are ORed. An empty array falls back to the classic
  /// per-column AND behavior.</summary>
  TVittixFilterConditionGroups = TArray<TArray<TVittixFilterCondition>>;

  TVittixFilterMatchMode = (
    vfmContains, vfmEquals, vfmStartsWith, vfmEndsWith,
    vfmNotEquals, vfmGreaterThan, vfmGreaterOrEqual, vfmLessThan, vfmLessOrEqual,
    vfmBetween, vfmNotBetween, vfmIsNull, vfmIsNotNull, vfmIsEmpty, vfmIsNotEmpty,
    vfmDoesNotContain,
    // Checklist filters: the value is a JSON array of display texts.
    vfmInList, vfmNotInList
  );

  /// <summary>Which editor the column filter popup opens with.</summary>
  TVittixFilterPopupStyle = (vfpOperator, vfpChecklist);

  /// <summary>Supplies a checklist's values instead of scanning loaded rows.
  /// Values are display texts; an empty string is blank. Set Handled to use
  /// them.</summary>
  TVittixGetFilterValuesEvent = procedure(Sender: TObject;
    const FieldName: string; Values: TStrings; var Handled: Boolean) of object;

  /// <summary>Additive numeric comparison policy. vfnLegacy preserves the
  /// existing numeric/financial relational behavior; vfnExact uses lossless
  /// integral and bounded TBcd comparisons for relational operators.</summary>
  EVittixExactFilterError = class(Exception);

  TVittixFilterNumericMode = (
    vfnLegacy,
    vfnExact
  );

  /// <summary>
  /// Single authoritative description of one filter operator: the DSL prefix,
  /// the popup display caption, the match mode it selects, and whether it is
  /// a "word" operator. Word operators (the null/empty family) match only
  /// when they are the ENTIRE filter text and take no value, which keeps
  /// inputs like "nullity" parsing as a plain Contains filter.
  /// The definition order is the filter popup's combo order and MUST stay
  /// stable: the persisted operator memory stores combo indexes.
  /// </summary>
  TVittixFilterOperatorDefinition = record
    Mode: TVittixFilterMatchMode;
    Prefix: string;
    DisplayName: string;
    IsWordOperator: Boolean;
  end;

  /// <summary>One precompiled group condition: the operator parse, folded
  /// needle and typed needle values are computed once at ApplyFilter time
  /// so DoFilterRecord never parses per record.</summary>
  TVittixCompiledFilterCondition = record
    Field: TField;
    FieldName: string;
    Mode: TVittixFilterMatchMode;
    Needle: string;
    NeedleUpper: string;
    NumNeedle: Extended;
    HasNumNeedle: Boolean;
    NumLow, NumHigh: Extended;
    HasNumRange: Boolean;
    DateNeedle, DateHigh: TDateTime;
    HasDateNeedle: Boolean;
    ExactNeedle, ExactLow, ExactHigh: TBcd;
    HasExactNeedle, HasExactRange: Boolean;
    // Checklist filters: upper-cased values in ordinal order.
    ListValues: TArray<string>;
    ListHasBlank: Boolean;
  end;

  // Filter validation event
  TFilterValidationEvent = procedure(
    Sender: TObject;
    const FieldName: string;
    const FilterText: string;
    var IsValid: Boolean;
    var ErrorMessage: string
  ) of object;

  /// <summary>
  /// Logic-only dataset filtering engine.
  /// Uses OnFilterRecord and supports:
  /// - Per-column filters (AND)
  /// - Global search (OR)
  /// Also exposes AcceptCurrentRecord for aggregation/footer.
  /// </summary>
  TVittixDBGridFilterEngine = class
  private
    FDataSet: TDataSet;
    FColumns: TVittixDBGridColumns;

    FGlobalSearchText: string;
    FGlobalSearchUpper: string;
    FActive: Boolean;

    FOldOnFilterRecord: TFilterRecordEvent;
    FFilterInstalled: Boolean;
    // The dataset's Filtered value captured when the engine hook was
    // installed, restored on clear so an application's own filter state
    // (Filter string, OnFilterRecord) survives engine teardown.
    FSavedFiltered: Boolean;
    FUpdating: Boolean;

    // Performance optimization: Cache fields instead of looking them up every row
    FFieldCache: TArray<TFilterFieldMap>;
    FOnValidateFilter: TFilterValidationEvent;

    // OR-group filtering: when FFilterGroups is non-empty the classic
    // per-column AND loop is replaced by the compiled group evaluation.
    FFilterGroups: TVittixFilterConditionGroups;
    FCompiledGroups: TArray<TArray<TVittixCompiledFilterCondition>>;

    // Classic per-column filters compiled into one AND group. The snapshot
    // arrays detect direct edits to Info.FilterText/HasFilter while active
    // so the group recompiles without an explicit ApplyFilter.
    FCompiledColumns: TArray<TVittixCompiledFilterCondition>;
    FColumnSnapshotHasFilter: TArray<Boolean>;
    FColumnSnapshotText: TArray<string>;
    FColumnSnapshotName: TArray<string>;
    FColumnSnapshotInfo: TArray<TVittixDBGridColumnInfo>;
    FCompiledLocale: TFormatSettings;
    FFieldWatch: TComponent;
    FFieldsStale: Boolean;
    FNumericMode: TVittixFilterNumericMode;
    FNativeNumericActive: Boolean;
    FExactFilterError: string;
    // Column condition left out while the popup lists that column's values.
    FIgnoredField: string;
    FOnExactFilterInvalid: TNotifyEvent;

    // Global search options
    FGlobalSearchIncludeMemo: Boolean;
    FIsFieldVisible: TFunc<string, Boolean>;

    function MatchCondition(const ACond: TVittixCompiledFilterCondition): Boolean;
    procedure ExactFilterFailed(const MessageText: string);
    function PlainField(AField: TField): Boolean;
    procedure SetActive(const Value: Boolean);
    procedure SetNumericMode(const Value: TVittixFilterNumericMode);
    procedure SetGlobalSearchText(const Value: string);
    procedure SetGlobalSearchIncludeMemo(const Value: Boolean);
    procedure DoFilterRecord(DataSet: TDataSet; var Accept: Boolean);

    function InternalAcceptRecord(DataSet: TDataSet): Boolean;
    function MatchText(const SearchUpper, ValueUpper: string): Boolean;
    function MatchCompiled(const ACond: TVittixCompiledFilterCondition;
      AField: TField; const ValueText: string): Boolean;
    function MatchExactNumeric(const ACond: TVittixCompiledFilterCondition): Boolean;
    function CompileCondition(const ACond: TVittixFilterCondition;
      out ACompiled: TVittixCompiledFilterCondition): Boolean;
    procedure RebuildCompiledGroups;
    procedure CompileColumnConditions;
    function ColumnsNeedRecompile: Boolean;
    function FieldIsMemo(AField: TField): Boolean;
    function TryParseDateText(AField: TField; const Text: string;
      out Value: TDateTime): Boolean;
    function GetFieldDisplayText(AField: TField): string;
    function TryParseNumericText(const S: string; out V: Extended): Boolean;
    function TryGetFieldNumeric(AField: TField; out V: Extended): Boolean;

    procedure RebuildFieldCache;

  public
    /// <summary>Runs application validation; raises on rejection.</summary>
    function ValidateFilterText(
      const FieldName: string;
      const FilterText: string
    ): Boolean;

  public
    constructor Create(ADataSet: TDataSet; AColumns: TVittixDBGridColumns);
    destructor Destroy; override;

    procedure ApplyFilter;
    procedure ClearFilter;
    procedure Clear;

    /// <summary>Sets the OR-group filter model (conditions within a group
    /// AND, groups OR). An empty array restores the classic per-column AND
    /// behavior. Applies immediately while the engine is active.</summary>
    procedure SetFilterGroups(const Groups: TVittixFilterConditionGroups);

    /// <summary>True while OR-groups drive the engine (a filter set is
    /// applied).</summary>
    function FilterGroupsActive: Boolean;

    /// <summary>Re-evaluates the view without AFieldName's own column
    /// filter, so its other values can be listed. False when there is
    /// nothing to lift; otherwise call EndIgnoreField afterwards.</summary>
    function BeginIgnoreField(const AFieldName: string): Boolean;
    procedure EndIgnoreField;

    /// <summary>The per-column HasFilter texts as one AND-group (what the
    /// classic client path evaluates). Read-only view for the server
    /// provider routing.</summary>
    function GetColumnConditions: TVittixFilterConditionGroups;

    /// <summary>A copy of the stored OR-groups (a filter set applied via
    /// SetFilterGroups). Empty when the classic column path is active.
    /// </summary>
    function GetStoredGroups: TVittixFilterConditionGroups;

    /// <summary>
    /// Returns TRUE if the CURRENT dataset record
    /// passes all active filters.
    /// Used by aggregation engine.
    /// </summary>
    function AcceptCurrentRecord: Boolean;

    /// <summary>True while this engine's DoFilterRecord is installed as the
    /// dataset's OnFilterRecord hook. When it is (and the dataset is
    /// Filtered), iterating the dataset already yields only accepted rows.
    /// </summary>
    function FilterHookInstalled: Boolean;
    /// <summary>Application refinements which SQL cannot reproduce, including
    /// the saved callback while the grid owns the dataset hook.</summary>
    function HasApplicationFilter: Boolean;

    /// <summary>
    /// Drops the cached TField references and (while active on an open
    /// dataset) rebuilds them. Call after dataset close/reopen cycles that do
    /// not go through the controller, which recreates the engines instead.
    /// InternalAcceptRecord also self-checks cache validity per record.
    /// </summary>
    procedure ResetFieldCache;

    property Active: Boolean read FActive write SetActive;
    property GlobalSearchText: string read FGlobalSearchText write SetGlobalSearchText;
    property ExactFilterError: string read FExactFilterError;
    property OnExactFilterInvalid: TNotifyEvent
      read FOnExactFilterInvalid write FOnExactFilterInvalid;
    property NumericMode: TVittixFilterNumericMode
      read FNumericMode write SetNumericMode;

    /// <summary>Include memo/blob fields in the global search. Default
    /// False: global search matches visible non-memo columns only.</summary>
    property GlobalSearchIncludeMemo: Boolean
      read FGlobalSearchIncludeMemo write SetGlobalSearchIncludeMemo;

    /// <summary>Optional callback telling the engine whether a field is
    /// currently visible. Global search only examines visible columns when
    /// it is assigned; nil treats every column as visible.</summary>
    property IsFieldVisible: TFunc<string, Boolean>
      read FIsFieldVisible write FIsFieldVisible;

    property OnValidateFilter: TFilterValidationEvent
      read FOnValidateFilter write FOnValidateFilter;
  end;

/// Number of defined filter operators (equals the popup combo item count).
function VittixFilterOperatorCount: Integer;
/// <summary>Definition by operator index (popup combo order). Out-of-range
/// indexes return the default Contains definition.</summary>
function VittixFilterOperatorDefinition(Index: Integer): TVittixFilterOperatorDefinition;
/// <summary>Operator index for an exact prefix match; 0 (Contains) when the
/// prefix is unknown.</summary>
function VittixFilterOperatorIndexByPrefix(const APrefix: string): Integer;
/// <summary>Splits filter text into operator index + value using the shared
/// operator table. Returns False when the text carries no operator prefix
/// (plain Contains; AValue receives the trimmed text). Word operators consume
/// the whole text (AValue = ''). Longer prefixes win over shorter ones
/// ('&gt;=' before '&gt;', '!..' before '!').</summary>
function VittixFilterTryParseOperatorText(const AText: string;
  out AOperatorIndex: Integer; out AValue: string): Boolean;

/// <summary>Reads a checklist payload: a JSON array of strings, where null
/// stands for blank. False for anything else.</summary>
function VittixFilterTryParseList(const APayload: string;
  out AValues: TArray<string>; out AIncludesBlank: Boolean): Boolean;
/// <summary>Filter text keeping (or, with AExclude, hiding) the values.</summary>
function VittixFilterBuildListText(const AValues: TArray<string>;
  AIncludesBlank, AExclude: Boolean): string;
/// <summary>True when AText is a checklist filter.</summary>
function VittixFilterIsListText(const AText: string): Boolean;

implementation

uses
  System.JSON,
  System.Generics.Collections,
  System.Generics.Defaults,
  Vittix.DBGrid.Strings, Vittix.DBGrid.Diagnostics;

type
  // Dataset-owned, reusable deferred cleanup. It never retains the filter
  // engine and never takes over application Post/Cancel event handlers.
  TVittixFilterDataSetAccess = class(TDataSet)
  public
    procedure SetBaseFilterRecord(const Handler: TFilterRecordEvent);
  end;

  TVittixDeferredFilterRestore = class(TComponent)
  private
    FSource: TDataSource;
    FPending, FObservedFiltered, FTargetFiltered: Boolean;
    FPreviousHandler: TFilterRecordEvent;
    procedure FilterRecord(Data: TDataSet; var Accept: Boolean);
    procedure StateChanged(Sender: TObject);
  public
    constructor Create(AOwner: TComponent); override;
    class procedure Schedule(Data: TDataSet; TargetFiltered: Boolean;
      const PreviousHandler: TFilterRecordEvent); static;
  end;

  TVittixFilterFieldWatch = class(TComponent)
  public
    Engine: TVittixDBGridFilterEngine;
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  end;

constructor TVittixDeferredFilterRestore.Create(AOwner: TComponent);
begin
  inherited;
  FSource := TDataSource.Create(Self);
  FSource.AutoEdit := False;
  FSource.OnStateChange := StateChanged;
  FSource.DataSet := TDataSet(AOwner);
end;

procedure TVittixFilterDataSetAccess.SetBaseFilterRecord(const Handler: TFilterRecordEvent);
begin
  // The native CDS/FD override calls CheckBrowseMode when Filtered. The base RTL
  // setter only updates the callback. Keep a non-nil dataset-owned proxy until
  // normal browse-state teardown can remove the native filter safely.
  inherited SetOnFilterRecord(Handler);
end;

procedure TVittixDeferredFilterRestore.FilterRecord(Data: TDataSet; var Accept: Boolean);
begin
  Accept := True;
  if Assigned(FPreviousHandler) and not (csDestroying in Data.ComponentState) then
    FPreviousHandler(Data,Accept);
end;

class procedure TVittixDeferredFilterRestore.Schedule(Data: TDataSet;
  TargetFiltered: Boolean; const PreviousHandler: TFilterRecordEvent);
var I: Integer; Restore: TVittixDeferredFilterRestore;
begin
  Restore := nil;
  for I := 0 to Data.ComponentCount-1 do
    if Data.Components[I] is TVittixDeferredFilterRestore then
    begin
      Restore := TVittixDeferredFilterRestore(Data.Components[I]);
      if not Restore.FPending and (Restore.FTargetFiltered=TargetFiltered) and
         (TMethod(Restore.FPreviousHandler).Code=TMethod(PreviousHandler).Code) and
         (TMethod(Restore.FPreviousHandler).Data=TMethod(PreviousHandler).Data) then Break;
      Restore := nil;
    end;
  if Restore=nil then
  begin
    Restore := TVittixDeferredFilterRestore.Create(Data);
    Restore.FPreviousHandler := PreviousHandler;
    Restore.FTargetFiltered := TargetFiltered;
  end;
  Restore.FObservedFiltered := Data.Filtered;
  Restore.FPending := True;
  TVittixFilterDataSetAccess(Data).SetBaseFilterRecord(Restore.FilterRecord);
end;

procedure TVittixDeferredFilterRestore.StateChanged(Sender: TObject);
var Data: TDataSet; Handler, Proxy: TFilterRecordEvent;
begin
  if not FPending then Exit;
  Data := FSource.DataSet;
  if (Data=nil) or (csDestroying in Data.ComponentState) or
     (Data.State in dsEditModes) then Exit;
  if not (Data.State in [dsBrowse, dsInactive]) then Exit;
  FPending := False; // nested data-source events cannot repeat the restoration
  Handler := Data.OnFilterRecord; Proxy := FilterRecord;
  if (TMethod(Handler).Code<>TMethod(Proxy).Code) or
     (TMethod(Handler).Data<>TMethod(Proxy).Data) or
     (Data.Filtered<>FObservedFiltered) then Exit; // application/new engine owns it
  if Data.Active then Data.Filtered := False;
  Data.OnFilterRecord := FPreviousHandler;
  Data.Filtered := FTargetFiltered;
  // Keep the tiny helper owned by the dataset and reuse it. Freeing a source or
  // callback receiver during its own notification would endanger native dispatch.
end;

procedure TVittixFilterFieldWatch.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited;
  if (Operation = opRemove) and Assigned(Engine) then
    Engine.FFieldsStale := True;
end;

{ =============================================================================
  SHARED FILTER OPERATOR TABLE
  One authoritative definition of the operator prefix DSL. The engine parses
  filter text through it, and the popup builds its combo, generates prefixes
  and restores persisted text through it — the three copies that used to be
  kept in sync by hand are gone.
  ============================================================================= }

var
  // Built once in the initialization section; treated as read-only after.
  GFilterOperators: TArray<TVittixFilterOperatorDefinition>;
  // Loaded on demand, so a language set after start-up applies.
  GFilterOperatorNames: TArray<PResStringRec>;
  GFilterOperatorParseOrder: TArray<Integer>;

procedure AddFilterOperator(AMode: TVittixFilterMatchMode;
  const APrefix: string; ADisplayName: PResStringRec; AWordOperator: Boolean);
begin
  SetLength(GFilterOperators, Length(GFilterOperators) + 1);
  GFilterOperators[High(GFilterOperators)].Mode := AMode;
  GFilterOperators[High(GFilterOperators)].Prefix := APrefix;
  GFilterOperatorNames := GFilterOperatorNames + [ADisplayName];
  GFilterOperators[High(GFilterOperators)].IsWordOperator := AWordOperator;
end;

procedure BuildFilterOperators;
begin
  // Order = popup combo order = persisted OperatorIndex values. Do not
  // reorder or insert; only append is safe for forward compatibility.
  AddFilterOperator(vfmContains,       '',      @SVittixOpContains,         False);
  AddFilterOperator(vfmEquals,         '=',     @SVittixOpEquals,           False);
  AddFilterOperator(vfmStartsWith,     '^',     @SVittixOpStartsWith,      False);
  AddFilterOperator(vfmEndsWith,       '$',     @SVittixOpEndsWith,        False);
  AddFilterOperator(vfmDoesNotContain, '!',     @SVittixOpDoesNotContain, False);
  AddFilterOperator(vfmNotEquals,      '<>',    @SVittixOpNotEquals,       False);
  AddFilterOperator(vfmGreaterThan,    '>',     @SVittixOpGreaterThan,     False);
  AddFilterOperator(vfmGreaterOrEqual, '>=',    @SVittixOpGreaterOrEqual, False);
  AddFilterOperator(vfmLessThan,       '<',     @SVittixOpLessThan,        False);
  AddFilterOperator(vfmLessOrEqual,    '<=',    @SVittixOpLessOrEqual,    False);
  AddFilterOperator(vfmBetween,        '..',    @SVittixOpBetween,          False);
  AddFilterOperator(vfmNotBetween,     '!..',   @SVittixOpNotBetween,      False);
  AddFilterOperator(vfmIsNull,         'null',  @SVittixOpIsNull,          True);
  AddFilterOperator(vfmIsNotNull,      '!null', @SVittixOpIsNotNull,      True);
  AddFilterOperator(vfmIsEmpty,        'empty', @SVittixOpIsEmpty,         True);
  AddFilterOperator(vfmIsNotEmpty,     '!empty',@SVittixOpIsNotEmpty,     True);
  // Checklist operators stay last: the popup's operator combo omits them.
  AddFilterOperator(vfmInList,         '@in:',   @SVittixOpInList,         False);
  AddFilterOperator(vfmNotInList,      '@notin:',@SVittixOpNotInList,     False);
end;

procedure BuildFilterOperatorParseOrder;
var
  I, J, Key: Integer;
begin
  // Longest prefix first so '>=', '<=', '<>' and '!..' win over the 1-char
  // prefixes they start with. Word operators match the whole text only, so
  // they cannot collide with shorter prefixes ('=null' still parses as
  // Equals with value 'null'); the stable sort keeps their order
  // deterministic anyway.
  SetLength(GFilterOperatorParseOrder, Length(GFilterOperators));
  for I := 0 to High(GFilterOperators) do
    GFilterOperatorParseOrder[I] := I;

  for I := 1 to High(GFilterOperatorParseOrder) do
  begin
    Key := GFilterOperatorParseOrder[I];
    J := I - 1;
    while (J >= 0) and
          (Length(GFilterOperators[GFilterOperatorParseOrder[J]].Prefix) <
           Length(GFilterOperators[Key].Prefix)) do
    begin
      GFilterOperatorParseOrder[J + 1] := GFilterOperatorParseOrder[J];
      Dec(J);
    end;
    GFilterOperatorParseOrder[J + 1] := Key;
  end;
end;

function VittixFilterOperatorCount: Integer;
begin
  Result := Length(GFilterOperators);
end;

function VittixFilterOperatorDefinition(
  Index: Integer): TVittixFilterOperatorDefinition;
begin
  if (Index < 0) or (Index >= Length(GFilterOperators)) then
  begin
    Result.Mode := vfmContains;
    Result.Prefix := '';
    Result.DisplayName := '';
    Result.IsWordOperator := False;
    Exit;
  end;
  Result := GFilterOperators[Index];
  Result.DisplayName := LoadResString(GFilterOperatorNames[Index]);
end;

function VittixFilterOperatorIndexByPrefix(const APrefix: string): Integer;
var
  I: Integer;
begin
  for I := 0 to High(GFilterOperators) do
    if GFilterOperators[I].Prefix = APrefix then
      Exit(I);
  Result := 0;
end;

function VittixFilterTryParseOperatorText(const AText: string;
  out AOperatorIndex: Integer; out AValue: string): Boolean;
var
  Text: string;
  I, DefIndex: Integer;
  Def: TVittixFilterOperatorDefinition;
begin
  Result := False;
  AOperatorIndex := 0;
  Text := Trim(AText);
  AValue := Text;
  if Text = '' then
    Exit(False);

  for I := 0 to High(GFilterOperatorParseOrder) do
  begin
    DefIndex := GFilterOperatorParseOrder[I];
    Def := GFilterOperators[DefIndex];
    if Def.Prefix = '' then
      Continue; // Contains is the fallback, never a prefix match

    if Def.IsWordOperator then
    begin
      // Length-delimited: the WHOLE text must equal the prefix, so inputs
      // like 'nullity' or '!nullable' never parse as null operators.
      if Text = Def.Prefix then
      begin
        Result := True;
        AOperatorIndex := DefIndex;
        AValue := '';
        Exit;
      end;
    end
    else if Copy(Text, 1, Length(Def.Prefix)) = Def.Prefix then
    begin
      // A list prefix without a well-formed array is ordinary search text.
      if Def.Mode in [vfmInList, vfmNotInList] then
      begin
        var Values: TArray<string>;
        var Blank: Boolean;
        if not VittixFilterTryParseList(
          Copy(Text, Length(Def.Prefix) + 1, MaxInt), Values, Blank) then
          Continue;
      end;
      Result := True;
      AOperatorIndex := DefIndex;
      AValue := Trim(Copy(Text, Length(Def.Prefix) + 1, MaxInt));
      Exit;
    end;
  end;
end;

function VittixFilterTryParseList(const APayload: string;
  out AValues: TArray<string>; out AIncludesBlank: Boolean): Boolean;
var
  Parsed: TJSONValue;
  Item: TJSONValue;
  I, Count: Integer;
begin
  Result := False;
  AValues := nil;
  AIncludesBlank := False;
  Parsed := TJSONObject.ParseJSONValue(Trim(APayload));
  try
    if not (Parsed is TJSONArray) then
      Exit;
    SetLength(AValues, TJSONArray(Parsed).Count);
    Count := 0;
    for I := 0 to TJSONArray(Parsed).Count - 1 do
    begin
      Item := TJSONArray(Parsed).Items[I];
      if Item is TJSONNull then
        AIncludesBlank := True
      // TJSONNumber descends from TJSONString, so it is excluded by name.
      else if (Item is TJSONString) and not (Item is TJSONNumber) then
      begin
        AValues[Count] := TJSONString(Item).Value;
        Inc(Count);
      end
      else
      begin
        AValues := nil;
        AIncludesBlank := False;
        Exit;
      end;
    end;
    SetLength(AValues, Count);
    Result := True;
  finally
    Parsed.Free;
  end;
end;

function VittixFilterBuildListText(const AValues: TArray<string>;
  AIncludesBlank, AExclude: Boolean): string;
var
  List: TJSONArray;
  Value: string;
begin
  List := TJSONArray.Create;
  try
    for Value in AValues do
      List.Add(Value);
    if AIncludesBlank then
      List.AddElement(TJSONNull.Create);
    if AExclude then
      Result := '@notin:' + List.ToJSON
    else
      Result := '@in:' + List.ToJSON;
  finally
    List.Free;
  end;
end;

function VittixFilterIsListText(const AText: string): Boolean;
var
  OperatorIndex: Integer;
  Value: string;
begin
  Result := VittixFilterTryParseOperatorText(AText, OperatorIndex, Value) and
    (VittixFilterOperatorDefinition(OperatorIndex).Mode in
      [vfmInList, vfmNotInList]);
end;

{ TVittixDBGridFilterEngine }

constructor TVittixDBGridFilterEngine.Create(
  ADataSet: TDataSet;
  AColumns: TVittixDBGridColumns);
begin
  inherited Create;
  FDataSet := ADataSet;
  FColumns := AColumns;
  FActive := False;
  FGlobalSearchText := '';
  FOldOnFilterRecord := nil;
  FFilterInstalled := False;
  FUpdating := False;
  FGlobalSearchIncludeMemo := False;
  FIsFieldVisible := nil;
  FFieldsStale := True;
  FNumericMode := vfnLegacy;
  FExactFilterError := '';
end;

procedure TVittixDBGridFilterEngine.SetNumericMode(
  const Value: TVittixFilterNumericMode);
var
  Previous: TVittixFilterNumericMode;
begin
  if FNumericMode = Value then Exit;
  Previous := FNumericMode;
  FNumericMode := Value;
  FExactFilterError := '';
  FFieldsStale := True;
  try
    if FActive then ApplyFilter;
  except
    FNumericMode := Previous;
    FFieldsStale := True;
    raise;
  end;
end;

destructor TVittixDBGridFilterEngine.Destroy;
begin
  try
    ClearFilter;
  finally
    FFieldWatch.Free;
    inherited Destroy;
  end;
end;

procedure TVittixDBGridFilterEngine.SetActive(const Value: Boolean);
begin
  if FActive = Value then Exit;
  if FUpdating then Exit;

  FUpdating := True;
  try
    if Value then
    begin
      FActive := True;
      try
        ApplyFilter;
      except
        FActive := False;
        ClearFilter;
        raise;
      end;
    end
    else
    begin
      ClearFilter;
      FActive := False;
    end;
  finally
    FUpdating := False;
  end;
end;

procedure TVittixDBGridFilterEngine.SetGlobalSearchText(const Value: string);
begin
  FGlobalSearchText := Value;
  FGlobalSearchUpper := AnsiUpperCase(Value);
end;

procedure TVittixDBGridFilterEngine.SetGlobalSearchIncludeMemo(const Value: Boolean);
begin
  if FGlobalSearchIncludeMemo = Value then Exit;
  FGlobalSearchIncludeMemo := Value;
  // Eligibility is snapshotted in RebuildFieldCache; refresh the view while
  // active so toggling the option takes effect immediately.
  if FActive and Assigned(FDataSet) and FDataSet.Active then
    ApplyFilter;
end;

function TVittixDBGridFilterEngine.FieldIsMemo(AField: TField): Boolean;
begin
  Result := Assigned(AField) and
    (AField.DataType in [ftMemo, ftWideMemo, ftFmtMemo, ftBlob, ftGraphic,
      ftTypedBinary, ftOraBlob, ftOraClob]);
end;

procedure TVittixDBGridFilterEngine.RebuildFieldCache;
var
  I: Integer;
  Field: TField;
begin
  FreeAndNil(FFieldWatch);
  FFieldWatch := TVittixFilterFieldWatch.Create(nil);
  TVittixFilterFieldWatch(FFieldWatch).Engine := Self;
  FFieldsStale := False;
  FCompiledLocale := FormatSettings;
  FNativeNumericActive := False;
  SetLength(FFieldCache, 0);

  if not Assigned(FDataSet) or not Assigned(FColumns) then
    Exit;

  // Pre-fetch TField references.
  // This is done ONCE when filter is applied, not per record.
  for I := 0 to FColumns.Count - 1 do
  begin
    Field := FDataSet.FindField(FColumns[I].FieldName);
    if Assigned(Field) then
    begin
      SetLength(FFieldCache, Length(FFieldCache) + 1);
      FFieldCache[High(FFieldCache)].Info := FColumns[I];
      FFieldCache[High(FFieldCache)].Field := Field;
      Field.FreeNotification(FFieldWatch);
      FFieldCache[High(FFieldCache)].IsMemo := FieldIsMemo(Field);
    end;
  end;

  // The compiled OR-groups reference dataset fields too; keep them in sync
  // with every cache rebuild (dataset churn invalidates both).
  if Length(FFilterGroups) > 0 then
    RebuildCompiledGroups;

  // Compile the classic per-column filters once; the per-record path then
  // only evaluates them. Direct metadata edits are detected by
  // ColumnsNeedRecompile and recompiled lazily.
  if Length(FCompiledGroups) = 0 then
    CompileColumnConditions
  else
    SetLength(FCompiledColumns, 0);
end;

procedure TVittixDBGridFilterEngine.SetFilterGroups(
  const Groups: TVittixFilterConditionGroups);
begin
  FFilterGroups := Groups;
  SetLength(FCompiledGroups, 0);
  // Re-apply while active so the view updates immediately; otherwise the
  // groups compile on the next ApplyFilter (activation or re-apply).
  if FActive and Assigned(FDataSet) and FDataSet.Active then
    ApplyFilter;
end;

function TVittixDBGridFilterEngine.FilterGroupsActive: Boolean;
begin
  Result := Length(FCompiledGroups) > 0;
end;

function TVittixDBGridFilterEngine.BeginIgnoreField(
  const AFieldName: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  if not FFilterInstalled or (Length(FCompiledGroups) > 0) or
     not Assigned(FDataSet) or not FDataSet.Active or
     not FDataSet.Filtered or (FDataSet.State in dsEditModes) then
    Exit;
  for I := 0 to High(FCompiledColumns) do
    if SameText(FCompiledColumns[I].FieldName, AFieldName) then
      Result := True;
  if not Result then
    Exit;
  FIgnoredField := AFieldName;
  FDataSet.Filtered := False;
  FDataSet.Filtered := True;
end;

procedure TVittixDBGridFilterEngine.EndIgnoreField;
begin
  if FIgnoredField = '' then
    Exit;
  FIgnoredField := '';
  FDataSet.Filtered := False;
  FDataSet.Filtered := True;
end;

function TVittixDBGridFilterEngine.GetColumnConditions: TVittixFilterConditionGroups;
var
  I, Count: Integer;
begin
  SetLength(Result, 1);
  SetLength(Result[0], 0);
  if not Assigned(FColumns) then
    Exit;
  Count := 0;
  for I := 0 to FColumns.Count - 1 do
    if FColumns[I].HasFilter and (Trim(FColumns[I].FilterText) <> '') then
    begin
      SetLength(Result[0], Count + 1);
      Result[0][Count].FieldName := FColumns[I].FieldName;
      Result[0][Count].FilterText := FColumns[I].FilterText;
      Inc(Count);
    end;
end;

function TVittixDBGridFilterEngine.GetStoredGroups: TVittixFilterConditionGroups;
var
  G, C: Integer;
begin
  SetLength(Result, Length(FFilterGroups));
  for G := 0 to High(FFilterGroups) do
  begin
    SetLength(Result[G], Length(FFilterGroups[G]));
    for C := 0 to High(FFilterGroups[G]) do
      Result[G][C] := FFilterGroups[G][C];
  end;
end;

function TVittixDBGridFilterEngine.TryParseDateText(AField: TField;
  const Text: string; out Value: TDateTime): Boolean;
begin
  Result := TryStrToDateTime(Trim(Text), Value, FormatSettings) or
    TryStrToDate(Trim(Text), Value, FormatSettings);
  if not Result and (AField.DataType = ftTime) then
    Result := TryStrToTime(Trim(Text), Value, FormatSettings);
end;

function TVittixDBGridFilterEngine.CompileCondition(
  const ACond: TVittixFilterCondition;
  out ACompiled: TVittixCompiledFilterCondition): Boolean;
var
  OperatorIndex: Integer;
  Field: TField;
  Parts: TArray<string>;
  P, S: Integer;
  NativeSource: Boolean;
begin
  Result := False;
  ACompiled := Default(TVittixCompiledFilterCondition);

  // Empty condition texts are pass-through no-ops; skip them so the
  // per-record evaluation keeps the same semantics.
  if Trim(ACond.FilterText) = '' then Exit;
  if not Assigned(FDataSet) then Exit;

  Field := FDataSet.FindField(ACond.FieldName);
  if not Assigned(Field) then
  begin
    if FNumericMode = vfnExact then
      raise EVittixExactFilterError.CreateFmt('Unknown exact filter field "%s"',
        [ACond.FieldName]);
    Exit;
  end;

  TVittixDBGridDiagnostics.Inc(vdcFilterConditionCompiles);
  if Assigned(FFieldWatch) then Field.FreeNotification(FFieldWatch);
  ACompiled.Field := Field;
  ACompiled.FieldName := ACond.FieldName;

  if VittixFilterTryParseOperatorText(ACond.FilterText, OperatorIndex,
    ACompiled.Needle) then
    ACompiled.Mode := VittixFilterOperatorDefinition(OperatorIndex).Mode
  else
  begin
    ACompiled.Mode := vfmContains;
    ACompiled.Needle := Trim(ACond.FilterText);
  end;

  if ACompiled.Mode in [vfmInList, vfmNotInList] then
  begin
    VittixFilterTryParseList(ACompiled.Needle, ACompiled.ListValues,
      ACompiled.ListHasBlank);
    for S := 0 to High(ACompiled.ListValues) do
      ACompiled.ListValues[S] := AnsiUpperCase(Trim(ACompiled.ListValues[S]));
    TArray.Sort<string>(ACompiled.ListValues, TStringComparer.Ordinal);
    Exit(True);
  end;

  // Keep group and classic-column substring matching on the same
  // case-folded needle representation.
  ACompiled.NeedleUpper := AnsiUpperCase(ACompiled.Needle);
  Parts := ACompiled.Needle.Split(['|']);
  NativeSource := IsTrustedStoredNumericField(Field) and
    (Field.DataType in [ftShortint, ftByte, ftSmallint, ftWord,
      ftInteger, ftLongWord, ftLargeint, ftAutoInc, ftBCD, ftFMTBcd]);
  if not (((FNumericMode = vfnExact) or NativeSource) and
    (Field.DataType in [ftShortint, ftByte, ftSmallint, ftWord,
      ftInteger, ftLongWord, ftLargeint, ftAutoInc, ftBCD, ftFMTBcd, ftCurrency]) and
    (ACompiled.Mode in [vfmGreaterThan, vfmGreaterOrEqual,
      vfmLessThan, vfmLessOrEqual, vfmBetween, vfmNotBetween])) then
  begin
    ACompiled.HasNumNeedle := TryParseNumericText(ACompiled.Needle,
      ACompiled.NumNeedle);
    if (Length(Parts) = 2) and
       TryParseNumericText(Trim(Parts[0]), ACompiled.NumLow) and
       TryParseNumericText(Trim(Parts[1]), ACompiled.NumHigh) then
      ACompiled.HasNumRange := True;
  end;

  if ((FNumericMode = vfnExact) or NativeSource) and
     (ACompiled.Mode in [vfmGreaterThan, vfmGreaterOrEqual,
       vfmLessThan, vfmLessOrEqual, vfmBetween, vfmNotBetween]) then
  begin
    if Field.DataType = ftCurrency then
      raise EVittixExactFilterError.Create(
        'Exact filtering requires native BCD; floating-backed Currency is unsupported');
    if Field.DataType in [ftShortint, ftByte, ftSmallint, ftWord,
      ftInteger, ftLongWord, ftLargeint, ftAutoInc, ftBCD, ftFMTBcd] then
    begin
      // CDS does not make calculated/lookup values available consistently
      // during dsFilter. Do not mistake an unavailable value for a real NULL.
      if not IsTrustedStoredNumericField(Field) then
        raise EVittixExactFilterError.Create(
          'Exact relational filtering requires a trusted stored numeric field; derived and custom accessors are unsupported');
      if ACompiled.Mode in [vfmBetween, vfmNotBetween] then
      begin
        if (Length(Parts) <> 2) or
           not TryParseExactDecimalText(Parts[0], FormatSettings,
             ACompiled.ExactLow, P, S) or
           not TryParseExactDecimalText(Parts[1], FormatSettings,
             ACompiled.ExactHigh, P, S) then
          raise EVittixExactFilterError.Create('Invalid exact numeric range operand');
        ACompiled.HasExactRange := True;
      end
      else
      begin
        if not TryParseExactDecimalText(ACompiled.Needle, FormatSettings,
          ACompiled.ExactNeedle, P, S) then
          raise EVittixExactFilterError.Create('Invalid exact numeric operand');
        ACompiled.HasExactNeedle := True;
      end;
      FNativeNumericActive := True;
    end;
  end;

  if (Field.DataType in [ftDate, ftTime, ftDateTime, ftTimeStamp]) and
     (ACompiled.Mode in [vfmEquals, vfmNotEquals, vfmLessThan, vfmGreaterThan,
       vfmLessOrEqual, vfmGreaterOrEqual, vfmBetween, vfmNotBetween]) then
  begin
    if ACompiled.Mode in [vfmBetween, vfmNotBetween] then
    begin
      if (Length(Parts) = 2) and
         TryParseDateText(Field, Parts[0], ACompiled.DateNeedle) and
         TryParseDateText(Field, Parts[1], ACompiled.DateHigh) then
        ACompiled.HasDateNeedle := True;
    end
    else if TryParseDateText(Field, ACompiled.Needle, ACompiled.DateNeedle) then
      ACompiled.HasDateNeedle := True;
  end;

  Result := True;
end;

procedure TVittixDBGridFilterEngine.RebuildCompiledGroups;
var
  G, C: Integer;
  Cond: TVittixFilterCondition;
  Compiled: TVittixCompiledFilterCondition;

  procedure AddCompiled;
  begin
    SetLength(FCompiledGroups[High(FCompiledGroups)],
      Length(FCompiledGroups[High(FCompiledGroups)]) + 1);
    FCompiledGroups[High(FCompiledGroups)][High(FCompiledGroups[High(FCompiledGroups)])] := Compiled;
  end;

begin
  SetLength(FCompiledGroups, 0);
  if (not Assigned(FDataSet)) or (Length(FFilterGroups) = 0) then
    Exit;

  // Groups are ORed, so an EMPTY group would vacuously match every record
  // and OR the whole filter away. Empty groups are dropped at compile time;
  // when every group ends up empty the array stays empty and the engine
  // falls back to the classic per-column path (no conditions -> pass all).
  for G := 0 to High(FFilterGroups) do
  begin
    SetLength(FCompiledGroups, Length(FCompiledGroups) + 1);
    SetLength(FCompiledGroups[High(FCompiledGroups)], 0);
    for C := 0 to High(FFilterGroups[G]) do
    begin
      Cond := FFilterGroups[G][C];
      if CompileCondition(Cond, Compiled) then
        AddCompiled;
    end;

    // Drop the group when none of its conditions compiled to anything.
    if Length(FCompiledGroups[High(FCompiledGroups)]) = 0 then
      SetLength(FCompiledGroups, Length(FCompiledGroups) - 1);
  end;
end;

procedure TVittixDBGridFilterEngine.CompileColumnConditions;
var
  I: Integer;
  Cond: TVittixFilterCondition;
  Compiled: TVittixCompiledFilterCondition;
begin
  SetLength(FCompiledColumns, 0);
  SetLength(FColumnSnapshotHasFilter, 0);
  SetLength(FColumnSnapshotText, 0);
  if not Assigned(FColumns) then Exit;

  SetLength(FColumnSnapshotHasFilter, FColumns.Count);
  SetLength(FColumnSnapshotText, FColumns.Count);
  SetLength(FColumnSnapshotName, FColumns.Count);
  SetLength(FColumnSnapshotInfo, FColumns.Count);
  for I := 0 to FColumns.Count - 1 do
  begin
    FColumnSnapshotHasFilter[I] := FColumns[I].HasFilter;
    FColumnSnapshotText[I] := FColumns[I].FilterText;
    FColumnSnapshotName[I] := FColumns[I].FieldName;
    FColumnSnapshotInfo[I] := FColumns[I];
    if not (FColumns[I].HasFilter and
            (Trim(FColumns[I].FilterText) <> '')) then
      Continue;

    Cond.FieldName := FColumns[I].FieldName;
    Cond.FilterText := FColumns[I].FilterText;
    if CompileCondition(Cond, Compiled) then
    begin
      SetLength(FCompiledColumns, Length(FCompiledColumns) + 1);
      FCompiledColumns[High(FCompiledColumns)] := Compiled;
    end;
  end;
end;

function TVittixDBGridFilterEngine.ColumnsNeedRecompile: Boolean;
var
  I: Integer;
  Info: TVittixDBGridColumnInfo;
begin
  Result := False;
  if not Assigned(FColumns) then Exit;
  if Length(FColumnSnapshotHasFilter) <> FColumns.Count then Exit(True);

  // Direct edits to FilterText/HasFilter while filtering is active must
  // take effect without an explicit ApplyFilter; detect and recompile.
  for I := 0 to FColumns.Count - 1 do
  begin
    Info := FColumns[I];
    if (FColumnSnapshotInfo[I] <> Info) or
       (FColumnSnapshotName[I] <> Info.FieldName) or
       (FColumnSnapshotHasFilter[I] <> Info.HasFilter) or
       (FColumnSnapshotText[I] <> Info.FilterText) then
      Exit(True);
  end;
end;

function TVittixDBGridFilterEngine.PlainField(AField: TField): Boolean;
var
  K: TClass;
begin
  Result := False;
  if (AField = nil) or (AField.FieldKind <> fkData) or
     Assigned(AField.OnGetText) then Exit;
  K := AField.ClassType;
  Result := (K = TIntegerField) or (K = TSmallintField) or
    (K = TWordField) or (K = TLongWordField) or (K = TAutoIncField) or
    (K = TShortintField) or (K = TByteField) or (K = TLargeintField) or
    (K = TFloatField) or (K = TSingleField) or (K = TExtendedField) or
    (K = TCurrencyField) or (K = TBCDField) or (K = TFMTBCDField) or
    (K = TDateField) or (K = TTimeField) or (K = TDateTimeField) or
    (K = TSQLTimeStampField) or (K = TBooleanField) or
    (K = TStringField) or (K = TWideStringField);
  if not Result then Exit;
  if AField is TNumericField then
    Result := (TNumericField(AField).DisplayFormat = '') and
      (TNumericField(AField).EditFormat = '')
  else if AField is TDateTimeField then
    Result := TDateTimeField(AField).DisplayFormat = ''
  else if AField is TSQLTimeStampField then
    Result := TSQLTimeStampField(AField).DisplayFormat = '';
end;

function TVittixDBGridFilterEngine.MatchCondition(
  const ACond: TVittixCompiledFilterCondition): Boolean;
var
  Typed, LegacyNumeric, ExactNumeric: Boolean;
  Shown: string;
  Found: Boolean;
  Position: {$IF CompilerVersion >= 35}NativeInt{$ELSE}Integer{$IFEND};
begin
  if ACond.Mode in [vfmInList, vfmNotInList] then
  begin
    TVittixDBGridDiagnostics.Inc(vdcFilterFallbackEvaluations);
    if ACond.Field.IsNull then
      Shown := ''
    else
      Shown := Trim(GetFieldDisplayText(ACond.Field));
    if Shown = '' then
      Found := ACond.ListHasBlank
    else
      Found := TArray.BinarySearch<string>(ACond.ListValues,
        AnsiUpperCase(Shown), Position, TStringComparer.Ordinal);
    Exit(Found = (ACond.Mode = vfmInList));
  end;

  // Reject display-dependent modes/types before doing class/format checks.
  Typed := ACond.HasDateNeedle or
    (ACond.Mode in [vfmIsNull, vfmIsNotNull]) or
    ((ACond.Field.DataType in [ftSmallint, ftInteger, ftWord, ftLongWord,
      ftAutoInc, ftShortint, ftByte, ftSingle, ftFloat, ftExtended]) and
      (((ACond.Mode in [vfmGreaterThan, vfmGreaterOrEqual,
        vfmLessThan, vfmLessOrEqual]) and ACond.HasNumNeedle) or
       ((ACond.Mode in [vfmBetween, vfmNotBetween]) and ACond.HasNumRange)));
  LegacyNumeric := (ACond.Field.DataType in [ftLargeint, ftCurrency, ftBCD, ftFMTBcd]) and
    (((ACond.Mode in [vfmGreaterThan, vfmGreaterOrEqual,
      vfmLessThan, vfmLessOrEqual]) and ACond.HasNumNeedle) or
     ((ACond.Mode in [vfmBetween, vfmNotBetween]) and ACond.HasNumRange));
  ExactNumeric := (ACond.Field.DataType in [ftShortint, ftByte, ftSmallint, ftWord,
      ftInteger, ftLongWord, ftLargeint, ftAutoInc, ftBCD, ftFMTBcd]) and
    (((ACond.Mode in [vfmGreaterThan, vfmGreaterOrEqual,
      vfmLessThan, vfmLessOrEqual]) and ACond.HasExactNeedle) or
     ((ACond.Mode in [vfmBetween, vfmNotBetween]) and ACond.HasExactRange));
  if Typed or LegacyNumeric then
    if not PlainField(ACond.Field) then begin Typed := False; LegacyNumeric := False; end;
  if ExactNumeric then
  begin
    // Preserve legacy display callbacks and their observable side effects
    // when formatting/custom text prevents the plain-field fast path.
    if (FNumericMode = vfnLegacy) and not PlainField(ACond.Field) then
    begin
      GetFieldDisplayText(ACond.Field);
      TVittixDBGridDiagnostics.Inc(vdcFilterFallbackEvaluations);
    end
    else
      TVittixDBGridDiagnostics.Inc(vdcFilterTypedEvaluations);
    TVittixDBGridDiagnostics.Inc(vdcFilterExactComparisons);
    Result := MatchExactNumeric(ACond);
  end
  else if Typed then
  begin
    TVittixDBGridDiagnostics.Inc(vdcFilterTypedEvaluations);
    Result := MatchCompiled(ACond, ACond.Field, '');
  end
  else
  begin
    TVittixDBGridDiagnostics.Inc(vdcFilterFallbackEvaluations);
    // Preserve the legacy AsFloat comparison for exact numeric types.
    // Only its unused display conversion is elided; this is not exact arithmetic.
    if LegacyNumeric then
    begin
      TVittixDBGridDiagnostics.Inc(vdcFilterLegacyNumericElisions);
      Result := MatchCompiled(ACond, ACond.Field, '');
    end
    else
      Result := MatchCompiled(ACond, ACond.Field,
        AnsiUpperCase(GetFieldDisplayText(ACond.Field)));
  end;
end;

function TVittixDBGridFilterEngine.MatchExactNumeric(
  const ACond: TVittixCompiledFilterCondition): Boolean;
var
  FieldBcd: TBcd;
  FieldInt: Int64;
  Comparison: Integer;
begin
  Result := False;
  if ACond.Field = nil then Exit;
  if ACond.Field.IsNull then Exit;

  try
  if ACond.Field.DataType in [ftShortint, ftByte, ftSmallint, ftWord,
    ftInteger, ftLongWord, ftLargeint, ftAutoInc] then
  begin
    FieldInt := ACond.Field.AsLargeInt;
    FieldBcd := StrToBcd(IntToStr(FieldInt),
      TFormatSettings.Invariant);
  end
  else if ACond.Field.DataType in [ftBCD, ftFMTBcd] then
  begin
    if not TryGetFieldBcd(ACond.Field, FieldBcd) then
      raise EVittixExactFilterError.CreateFmt(
        'Invalid or unsupported exact source representation for "%s"',
        [ACond.FieldName]);
  end
  else
    Exit;

  if ACond.Mode in [vfmGreaterThan, vfmGreaterOrEqual,
    vfmLessThan, vfmLessOrEqual] then
  begin
    if not ACond.HasExactNeedle then Exit;
    Comparison := BcdCompare(FieldBcd, ACond.ExactNeedle);
    case ACond.Mode of
      vfmGreaterThan: Result := Comparison > 0;
      vfmGreaterOrEqual: Result := Comparison >= 0;
      vfmLessThan: Result := Comparison < 0;
      vfmLessOrEqual: Result := Comparison <= 0;
    end;
  end
  else if ACond.Mode in [vfmBetween, vfmNotBetween] then
  begin
    if not ACond.HasExactRange then Exit;
    case ACond.Mode of
      vfmBetween:
        Result := (BcdCompare(FieldBcd, ACond.ExactLow) >= 0) and
          (BcdCompare(FieldBcd, ACond.ExactHigh) <= 0);
      vfmNotBetween:
        Result := (BcdCompare(FieldBcd, ACond.ExactLow) < 0) or
          (BcdCompare(FieldBcd, ACond.ExactHigh) > 0);
    end;
  end;
  except
    on E: Exception do
      raise EVittixExactFilterError.CreateFmt('Exact comparison failed for "%s": %s',
        [ACond.FieldName, E.Message]);
  end;
end;

function TVittixDBGridFilterEngine.MatchCompiled(
  const ACond: TVittixCompiledFilterCondition; AField: TField;
  const ValueText: string): Boolean;
var
  Hay: string;
  VN: Extended;
  StartPos: Integer;
  FieldIsNull: Boolean;
  DateValue: TDateTime;
begin
  Hay := Trim(ValueText);
  FieldIsNull := Assigned(AField) and AField.IsNull;

  // Typed date comparisons with the needle parsed at apply time; an
  // unparseable date text leaves HasDateNeedle False and falls into the
  // display-text operators, exactly like MatchFilter.
  if ACond.HasDateNeedle then
  begin
    // A missing date is not a comparable value, including for inequality.
    if FieldIsNull then
      Exit(False);
    DateValue := AField.AsDateTime;
    case ACond.Mode of
      vfmEquals: Result := DateValue = ACond.DateNeedle;
      vfmNotEquals: Result := DateValue <> ACond.DateNeedle;
      vfmLessThan: Result := DateValue < ACond.DateNeedle;
      vfmGreaterThan: Result := DateValue > ACond.DateNeedle;
      vfmLessOrEqual: Result := DateValue <= ACond.DateNeedle;
      vfmGreaterOrEqual: Result := DateValue >= ACond.DateNeedle;
      vfmBetween: Result := (DateValue >= ACond.DateNeedle) and (DateValue <= ACond.DateHigh);
      vfmNotBetween: Result := (DateValue < ACond.DateNeedle) or (DateValue > ACond.DateHigh);
    else
      Result := False;
    end;
    Exit;
  end;

  case ACond.Mode of
    vfmContains: Result := Pos(ACond.NeedleUpper, Hay) > 0;
    vfmEquals: Result := ACond.NeedleUpper = Hay;
    vfmStartsWith: Result := Copy(Hay, 1, Length(ACond.NeedleUpper)) = ACond.NeedleUpper;
    vfmEndsWith:
      begin
        StartPos := Length(Hay) - Length(ACond.Needle) + 1;
        // A needle longer than the haystack can never be a suffix of it.
        if StartPos < 1 then
          Exit(False);
        Result := Copy(Hay, StartPos, MaxInt) = ACond.NeedleUpper;
      end;
    vfmNotEquals: Result := ACond.NeedleUpper <> Hay;
    vfmDoesNotContain: Result := Pos(ACond.NeedleUpper, Hay) = 0;
    vfmGreaterThan,
    vfmGreaterOrEqual,
    vfmLessThan,
    vfmLessOrEqual:
      begin
        if ACond.HasNumNeedle and TryGetFieldNumeric(AField, VN) then
          case ACond.Mode of
            vfmGreaterThan: Result := VN > ACond.NumNeedle;
            vfmGreaterOrEqual: Result := VN >= ACond.NumNeedle;
            vfmLessThan: Result := VN < ACond.NumNeedle;
            vfmLessOrEqual: Result := VN <= ACond.NumNeedle;
          else
            Result := False;
          end
        else
          Result := False;
      end;
    vfmBetween:
      Result := ACond.HasNumRange and TryGetFieldNumeric(AField, VN) and
        (VN >= ACond.NumLow) and (VN <= ACond.NumHigh);
    vfmNotBetween:
      Result := ACond.HasNumRange and TryGetFieldNumeric(AField, VN) and
        ((VN < ACond.NumLow) or (VN > ACond.NumHigh));
    vfmIsNull:
      Result := FieldIsNull;
    vfmIsNotNull:
      Result := not FieldIsNull;
    vfmIsEmpty:
      Result := (not FieldIsNull) and (Hay = '');
    vfmIsNotEmpty:
      Result := FieldIsNull or (Hay <> '');
  else
    Result := False;
  end;
end;

function TVittixDBGridFilterEngine.ValidateFilterText(
  const FieldName: string;
  const FilterText: string): Boolean;
var
  ErrMsg: string;
begin
  Result := True;
  ErrMsg := '';

  if Assigned(FOnValidateFilter) then
  begin
    FOnValidateFilter(Self, FieldName, FilterText, Result, ErrMsg);

    // Engines must never call ShowMessage or any VCL UI directly.
    // This violated the separation of concerns the architecture is built on.
    // Raise an exception instead so the calling UI layer can catch and display
    // the error however it chooses (MessageDlg, status bar, inline label, etc.)
    if not Result then
      raise Exception.CreateFmt(
        'Invalid filter for field "%s": %s', [FieldName, ErrMsg]);
  end;
end;

procedure TVittixDBGridFilterEngine.ApplyFilter;
var
  I, G, C: Integer;
  HasConditions: Boolean;
  DiagScope: TVittixDiagScope;
begin
  if not Assigned(FDataSet) or not FDataSet.Active then Exit;
  if not Assigned(FColumns) then Exit;
  if FDataSet.State in dsEditModes then
    raise EInvalidOp.Create('Post or cancel the dataset edit before filtering');

  TVittixDBGridDiagnostics.Inc(vdcFilterApplyCalls);
  FExactFilterError := '';
  try

    // Validate all filters before applying; raises on invalid input
    for I := 0 to FColumns.Count - 1 do
    begin
      if FColumns[I].HasFilter then
      begin
        try
          ValidateFilterText(FColumns[I].FieldName, FColumns[I].FilterText);
        except
          on E: Exception do
          begin
            // Surface validation error to caller; do not apply broken filter
            raise;
          end;
        end;
      end;
    end;

    // For page-backed datasets (global page scrolling) an apply without any
    // condition must not set Filtered := True: it would hijack the
    // application's Filtered flag for a no-op pass, and virtual mode
    // legitimately treats an active Filtered as "not global" (positions
    // would be meaningless). Verified in the demo self test: dataset churn
    // (close + reopen under a bound grid) ran RefreshFiltering in client
    // mode, which engaged the engine without conditions and silently
    // flipped Filtered on the bound paged TClientDataSet. Datasets without
    // global page scrolling keep the shipped behavior unchanged.
    if Supports(FDataSet, IVittixGlobalPageScroll) then
    begin
      HasConditions := Trim(FGlobalSearchText) <> '';
      if not HasConditions then
        for G := 0 to High(FFilterGroups) do
          for C := 0 to High(FFilterGroups[G]) do
            if Trim(FFilterGroups[G][C].FilterText) <> '' then
              HasConditions := True;
      if not HasConditions then
        for I := 0 to FColumns.Count - 1 do
          if FColumns[I].HasFilter and (Trim(FColumns[I].FilterText) <> '') then
            HasConditions := True;
      if not HasConditions then
      begin
        // The last condition is gone: give the Filtered flag back.
        if FFilterInstalled then
          ClearFilter;
        Exit;
      end;
    end;

    // Group conditions go through the same validation
    for G := 0 to High(FFilterGroups) do
      for C := 0 to High(FFilterGroups[G]) do
        ValidateFilterText(FFilterGroups[G][C].FieldName, FFilterGroups[G][C].FilterText);

    // 1. Rebuild cache before enabling filter to ensure field pointers are fresh
    RebuildFieldCache;

    // 2. Install the hook if not already done
    if not FFilterInstalled then
    begin
      FOldOnFilterRecord := FDataSet.OnFilterRecord;
      FSavedFiltered := FDataSet.Filtered;
      FDataSet.OnFilterRecord := DoFilterRecord;
      FFilterInstalled := True;
    end;

    // The Filtered toggle below re-evaluates every record through
    // DoFilterRecord - that pass, not the compile above, is the application
    // cost, so the timing scope wraps exactly this block.
    FDataSet.DisableControls;
    DiagScope := TVittixDiagScope.Start(vdtFilterElapsed);
    try
      TVittixDBGridDiagnostics.Inc(vdcFilterFullScans);
      if FDataSet.Filtered then
      begin
        // Already filtered (the application's own filter): assigning True
        // again is a no-op and would never re-evaluate the records against
        // the new filter. Toggle to force a fresh pass.
        FDataSet.Filtered := False;
        FDataSet.Filtered := True;
      end
      else
        FDataSet.Filtered := True;
      // Some datasets evaluate lazily. Validate every selected candidate now,
      // while ApplyFilter is the explicit error boundary, before success returns.
      if (FNumericMode = vfnExact) or FNativeNumericActive then
      begin
        FDataSet.First;
        while not FDataSet.Eof do FDataSet.Next;
        FDataSet.First;
        if FExactFilterError <> '' then
          raise EVittixExactFilterError.Create(FExactFilterError);
      end;
    finally
      DiagScope.Stop;
      FDataSet.EnableControls;
    end;
  except
    on E: Exception do
    begin
      if (FNumericMode = vfnExact) or FNativeNumericActive or
         (E is EVittixExactFilterError) then
      begin
        ExactFilterFailed(E.Message);
        // Failed installations are explicitly invalid, detached, and require
        // a successful reapply. Application controls/events are restored.
        ClearFilter;
      end;
      raise;
    end;
  end;
end;

procedure TVittixDBGridFilterEngine.ExactFilterFailed(const MessageText: string);
begin
  FExactFilterError := MessageText;
  if Assigned(FOnExactFilterInvalid) then FOnExactFilterInvalid(Self);
end;

procedure TVittixDBGridFilterEngine.ClearFilter;
var
  CurrentHandler, OurHandler: TFilterRecordEvent;
  DiagScope: TVittixDiagScope;
begin
  if not Assigned(FDataSet) then Exit;
  if FFilterInstalled and (FDataSet.State in dsEditModes) then
  begin
    // Changing Filtered here invokes native CheckBrowseMode and posts the user's
    // buffer. Detach immediately, then restore the original view only after the
    // application explicitly posts/cancels/closes. This also makes Destroy safe.
    CurrentHandler := FDataSet.OnFilterRecord;
    OurHandler := DoFilterRecord;
    if (TMethod(CurrentHandler).Code=TMethod(OurHandler).Code) and
       (TMethod(CurrentHandler).Data=TMethod(OurHandler).Data) then
    begin
      TVittixDeferredFilterRestore.Schedule(FDataSet,FSavedFiltered,FOldOnFilterRecord);
    end;
    FOldOnFilterRecord := nil;
    FFilterInstalled := False;
    Exit;
  end;

  FDataSet.DisableControls;
  DiagScope := TVittixDiagScope.Start(vdtFilterElapsed);
  try
    if FFilterInstalled then
    begin
      // Force a re-evaluation pass: assigning the same Filtered value the
      // dataset already has would be a no-op and would leave the engine's
      // filtered view on screen.
      FDataSet.Filtered := False;

      // Restore the user's original event handler...
        CurrentHandler := FDataSet.OnFilterRecord;
        OurHandler := DoFilterRecord;
        // A later application assignment owns the event from that point on.
        if (TMethod(CurrentHandler).Code = TMethod(OurHandler).Code) and
           (TMethod(CurrentHandler).Data = TMethod(OurHandler).Data) then
          FDataSet.OnFilterRecord := FOldOnFilterRecord;
      FOldOnFilterRecord := nil;
      FFilterInstalled := False;

      // ...then restore the Filtered value the dataset had before the
      // engine hook was installed: an application that was already
      // filtering (its own Filter string or OnFilterRecord) keeps
      // filtering after the engine's filter is cleared.
      FDataSet.Filtered := FSavedFiltered;
    end;
  finally
    DiagScope.Stop;
    FDataSet.EnableControls;
  end;
end;

procedure TVittixDBGridFilterEngine.Clear;
var
  I: Integer;
begin
  FExactFilterError := '';
  SetGlobalSearchText('');
  // Clearing all filters also removes any applied filter set
  SetLength(FFilterGroups, 0);
  SetLength(FCompiledGroups, 0);
  if Assigned(FColumns) then
    for I := 0 to FColumns.Count - 1 do
    begin
      FColumns[I].FilterText := '';
      FColumns[I].HasFilter := False;
    end;
  Active := False;
end;

procedure TVittixDBGridFilterEngine.ResetFieldCache;
begin
  FFieldsStale := True;
  SetLength(FFieldCache, 0);
  if FActive and Assigned(FDataSet) and FDataSet.Active then
    RebuildFieldCache;
end;

procedure TVittixDBGridFilterEngine.DoFilterRecord(
  DataSet: TDataSet; var Accept: Boolean);
begin
  TVittixDBGridDiagnostics.Inc(vdcFilterRowsEvaluated);

  // Data-dependent exact failures invalidate the result. Raise from ApplyFilter
  // or AcceptCurrentRecord, never from a dataset callback invoked by painting.
  if FExactFilterError <> '' then
  begin
    Accept := False;
    Exit;
  end;
  try
    Accept := InternalAcceptRecord(DataSet);
  except
    on E: EVittixExactFilterError do
    begin
      ExactFilterFailed(E.Message);
      Accept := False;
    end;
  end;
  if Accept then
    TVittixDBGridDiagnostics.Inc(vdcFilterRowsAccepted);

  // 2. If our filter passes, AND the user had their own filter event, check that too.
  // This allows your grid filter to coexist with developer code.
  if Accept and Assigned(FOldOnFilterRecord) then
    FOldOnFilterRecord(DataSet, Accept);
end;

function TVittixDBGridFilterEngine.AcceptCurrentRecord: Boolean;
begin
  if FExactFilterError <> '' then
    raise EVittixExactFilterError.Create(FExactFilterError);
  if not Assigned(FDataSet) or not FActive then
    Exit(True);

  try
    Result := InternalAcceptRecord(FDataSet);
  except
    on E: EVittixExactFilterError do
    begin
      ExactFilterFailed(E.Message);
      raise;
    end;
  end;
end;

function TVittixDBGridFilterEngine.FilterHookInstalled: Boolean;
begin
  Result := FFilterInstalled;
end;

function TVittixDBGridFilterEngine.HasApplicationFilter: Boolean;
var
  CurrentHandler, OurHandler: TFilterRecordEvent;
begin
  Result := False;
  if not Assigned(FDataSet) then Exit;
  if FFilterInstalled then
  begin
    CurrentHandler := FDataSet.OnFilterRecord;
    OurHandler := DoFilterRecord;
    Result := Assigned(FOldOnFilterRecord) or (Trim(FDataSet.Filter) <> '') or
      (Assigned(CurrentHandler) and
       ((TMethod(CurrentHandler).Code <> TMethod(OurHandler).Code) or
        (TMethod(CurrentHandler).Data <> TMethod(OurHandler).Data)));
  end
  else
    Result := FDataSet.Filtered and
      (Assigned(FDataSet.OnFilterRecord) or (Trim(FDataSet.Filter) <> ''));
end;

function TVittixDBGridFilterEngine.InternalAcceptRecord(
  DataSet: TDataSet): Boolean;
var
  I, G, C: Integer;
  ValueUpper: string;
  GlobalMatched: Boolean;
  GroupMatched: Boolean;
begin
  TVittixDBGridDiagnostics.Inc(vdcFilterEvaluationCalls);

  Result := True;

  if not FActive then Exit;

  if FFieldsStale or not CompareMem(@FCompiledLocale, @FormatSettings,
    SizeOf(TFormatSettings)) then
    RebuildFieldCache;
  // OR groups own their predicates; unrelated classic column metadata
  // cannot affect them. Global search still needs the column field map.
  if ((Length(FCompiledGroups) = 0) or (FGlobalSearchText <> '')) and
     ColumnsNeedRecompile then
    RebuildFieldCache;

  // SAFETY: Check if cache is populated
  if Length(FFieldCache) = 0 then Exit;

  // The watcher invalidates destroyed fields before any dereference.
  // Validate dataset/name bindings only for fields actually evaluated below;
  // a second walk over all unused columns on every record is unnecessary.
  // STALE-GROUP GUARD: the compiled group conditions hold TField pointers
  // with the same lifetime as the field cache.
  for G := 0 to High(FCompiledGroups) do
    for C := 0 to High(FCompiledGroups[G]) do
      if (FCompiledGroups[G][C].Field = nil) or
         (FCompiledGroups[G][C].Field.DataSet <> DataSet) or
         ((FCompiledGroups[G][C].Field.FieldName <> FCompiledGroups[G][C].FieldName) and
          not SameText(FCompiledGroups[G][C].Field.FieldName, FCompiledGroups[G][C].FieldName)) then
      begin
        RebuildFieldCache;
        Exit(InternalAcceptRecord(DataSet));
      end;

  // We iterate the CACHE, not the Columns collection.
  // This avoids calling FindField hundreds of times.

  // ------------------------------------------------
  // OR-group filters (filter sets): conditions AND within a group,
  // groups OR. An empty group is ignored; when every group ends up empty
  // everything passes, like a filter with no active conditions.
  // ------------------------------------------------
  if Length(FCompiledGroups) > 0 then
  begin
    if FGlobalSearchText <> '' then
    begin
      // Same semantics as the legacy path: the global search decides on
      // its own (an OR across all columns that replaces the group result).
      Result := False;
    end
    else
    begin
      // Group evaluation: conditions AND within a group, groups OR. An
      // empty group never reaches here (dropped at compile time).
      for G := 0 to High(FCompiledGroups) do
      begin
        GroupMatched := True;
        for C := 0 to High(FCompiledGroups[G]) do
        begin
          if not MatchCondition(FCompiledGroups[G][C]) then
          begin
            GroupMatched := False;
            Break; // failed an AND condition inside this group
          end;
        end;
        if GroupMatched then
          Exit(True);
      end;
      Exit(False);
    end;
  end
  else
  begin
    // ------------------------------------------------
    // Per-column filters (AND), evaluated from the compiled group
    // ------------------------------------------------
    for I := 0 to High(FCompiledColumns) do
    begin
      if (FCompiledColumns[I].Field = nil) or
         (FCompiledColumns[I].Field.DataSet <> DataSet) or
         ((FCompiledColumns[I].Field.FieldName <> FCompiledColumns[I].FieldName) and
          not SameText(FCompiledColumns[I].Field.FieldName, FCompiledColumns[I].FieldName)) then
      begin
        RebuildFieldCache;
        Exit(InternalAcceptRecord(DataSet));
      end;
      if (FIgnoredField <> '') and
         SameText(FCompiledColumns[I].FieldName, FIgnoredField) then
        Continue;
      if not MatchCondition(FCompiledColumns[I]) then
        Exit(False); // Failed an AND condition
    end;

    if FGlobalSearchText = '' then
      Exit(True);
  end;

  // ------------------------------------------------
  // Global search (OR) over visible, non-memo columns
  // ------------------------------------------------
  GlobalMatched := False;
  for I := 0 to High(FFieldCache) do
  begin
    if (FFieldCache[I].Field = nil) or (FFieldCache[I].Field.DataSet <> DataSet) or
       ((FFieldCache[I].Field.FieldName <> FFieldCache[I].Info.FieldName) and
        not SameText(FFieldCache[I].Field.FieldName, FFieldCache[I].Info.FieldName)) then
    begin
      RebuildFieldCache;
      Exit(InternalAcceptRecord(DataSet));
    end;
    if FFieldCache[I].IsMemo and not FGlobalSearchIncludeMemo then
      Continue;
    if Assigned(FIsFieldVisible) and
       not FIsFieldVisible(FFieldCache[I].Info.FieldName) then
      Continue;
    ValueUpper := AnsiUpperCase(GetFieldDisplayText(FFieldCache[I].Field));
    if MatchText(FGlobalSearchUpper, ValueUpper) then
    begin
      GlobalMatched := True;
      Break; // Found a match in one column, so the row is valid
    end;
  end;

  Result := GlobalMatched;
end;

function TVittixDBGridFilterEngine.MatchText(
  const SearchUpper, ValueUpper: string): Boolean;
begin
  Result := (SearchUpper = '') or (Pos(SearchUpper, ValueUpper) > 0);
end;

// True when thousands separators stand where grouping puts them: three digits
// at the end, two or three between (Indian grouping), none after the decimal.
function VittixGroupingIsValid(const Text: string): Boolean;
var
  Whole: string;
  Groups: TArray<string>;
  I, P: Integer;
begin
  Whole := Text;
  P := Pos(FormatSettings.DecimalSeparator, Whole);
  if P > 0 then
  begin
    if Pos(FormatSettings.ThousandSeparator, Copy(Whole, P + 1, MaxInt)) > 0 then
      Exit(False);
    SetLength(Whole, P - 1);
  end;
  Groups := Whole.Split([FormatSettings.ThousandSeparator]);
  for I := 1 to High(Groups) do
    if (I = High(Groups)) and (Length(Groups[I].TrimRight([')'])) <> 3) or
       (I < High(Groups)) and not (Length(Groups[I]) in [2, 3]) then
      Exit(False);
  Result := True;
end;

function TVittixDBGridFilterEngine.TryParseNumericText(const S: string;
  out V: Extended): Boolean;
var
  Text, Symbol, Cleaned: string;
  Ch: Char;
begin
  Text := Trim(S);
  Result := TryStrToFloat(Text, V);
  if Result then Exit;

  // Display text can carry grouping separators, currency symbols and
  // spaces ("$1,234.56"). Strip them so formatted values still compare
  // numerically instead of silently failing the parse (and the record).
  // The currency symbol goes as a whole: symbols such as 'Rs.' or 'kr.'
  // contain characters that also belong to the number.
  Symbol := Trim(FormatSettings.CurrencyString);
  if Symbol <> '' then
    Text := StringReplace(Text, Symbol, '', [rfReplaceAll, rfIgnoreCase]);
  Cleaned := '';
  for Ch in Text do
    if (Ch <> ' ') and (Ch <> #160) then
      Cleaned := Cleaned + Ch;
  // A misplaced separator is not grouping: "1.5" typed where the decimal
  // separator is a comma means one and a half, as the server path reads it,
  // and must never become 15.
  if not VittixGroupingIsValid(Cleaned) then
    Exit(TryStrToFloat(Cleaned, V, TFormatSettings.Invariant));
  Cleaned := Cleaned.Replace(FormatSettings.ThousandSeparator, '');
  Result := (Cleaned <> '') and TryStrToFloat(Cleaned, V);
end;

function TVittixDBGridFilterEngine.TryGetFieldNumeric(AField: TField;
  out V: Extended): Boolean;
begin
  Result := False;
  V := 0;
  if not Assigned(AField) or AField.IsNull then Exit;

  case AField.DataType of
    ftSmallint, ftInteger, ftWord, ftLongWord, ftAutoInc, ftLargeint,
    ftShortint, ftByte, ftSingle, ftFloat, ftCurrency, ftBCD, ftFMTBcd,
    ftExtended:
      begin
        TVittixDBGridDiagnostics.Inc(vdcFilterApproximateComparisons);
        V := AField.AsFloat;
        Result := True;
      end;
  else
    // Textual fields: compare through their (possibly formatted) display text.
    Result := TryParseNumericText(GetFieldDisplayText(AField), V);
  end;
end;

function TVittixDBGridFilterEngine.GetFieldDisplayText(
  AField: TField): string;
begin
  TVittixDBGridDiagnostics.Inc(vdcFilterDisplayReads);
  if not Assigned(AField) then Exit('');

  case AField.DataType of
    ftMemo, ftWideMemo, ftFmtMemo:
      Result := AField.AsString;
  else
    Result := AField.DisplayText;
  end;
end;

initialization
  BuildFilterOperators;
  BuildFilterOperatorParseOrder;

end.
