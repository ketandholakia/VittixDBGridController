unit Vittix.DBGrid.Aggregation.Engine;

interface

uses
  Winapi.Windows,
  System.Classes, System.Generics.Collections,
  System.Diagnostics,
  System.SysUtils,
  System.Math,
  System.Variants,
  Data.DB, Data.FmtBcd,
  Vittix.DBGrid.ColumnInfo,
  Vittix.DBGrid.Exact.Aggregation,
  Vittix.DBGrid.Provider,
  Vittix.DBGrid.Mutations, Vittix.DBGrid.Summary.Expressions;

type
  /// <summary>
  /// Internal cache map to link a column to its dataset field.
  /// Used to avoid FindField calls inside the record loop.
  /// </summary>
  TAggregationFieldMap = record
    Info: TVittixDBGridColumnInfo;
    Field: TField;
  end;

  TFormatAggregationEvent = procedure(
    Sender: TObject;
    Info: TVittixDBGridColumnInfo;
    AggType: TVittixAggregationType;
    Value: Variant;
    var DisplayText: string
  ) of object;

  /// <summary>
  /// Logic-only aggregation engine.
  /// Calculates per-column aggregations based on dataset content.
  /// Grid-agnostic, filter-safe, footer-safe.
  /// </summary>
  TVittixDBGridAggregationEngine = class(TComponent)
  private type
    TIncrementalStat = record
      Info: TVittixDBGridColumnInfo;
      Name: string;
      FieldClass: TClass;
      Operation: TVittixAggregationType;
      Count, NullCount, Sum, Bound: Int64;
      Kind: TVittixMutationValueKind;
      DecimalSum, DecimalBound, DecimalXor: TBcd;
      Precision, Scale: Integer;
    end;
  private
    FPrograms: TObjectDictionary<TVittixDBGridColumnInfo, TVittixSummaryProgram>;
    FSummaryResults: TDictionary<TVittixDBGridColumnInfo, TVittixExactAggregateResult>;
    FSummaryTexts: TDictionary<TVittixDBGridColumnInfo, string>;
    FSummaryPublished: Boolean;
    FSummaryErrors: TDictionary<TVittixDBGridColumnInfo, string>;
    FJournal: TVittixMutationJournal;
    FIncrementalStats: TArray<TIncrementalStat>;
    FIncrementalValid, FSeeding, FCalculating: Boolean;
    FScanToken: UInt64;
    FSeedViewKey: string;
    FSeedToken, FCacheToken: UInt64;
    FIncrementalUpdateCount: Int64;
    FCanIncrement: TFunc<Boolean>;
    FOnMutation: TNotifyEvent;
    FDataSet: TDataSet;
    FColumns: TVittixDBGridColumns;
    
    // Performance: Cache active aggregations so we don't iterate 
    // all columns or call FindField during the loop.
    FCache: TArray<TAggregationFieldMap>;
    FFullScanCount: Int64;
    FNumericMode: TVittixAggregationNumericMode;
    FExactAvgOutputScale: Integer;
    FExactAccums: TArray<TVittixExactAccumulator>;
    FExactResults: TArray<TVittixExactAggregateResult>;
    FExactFilterInvalid: Boolean;
    FExactPublicationInvalid: Boolean;
    FExactAggTypes: TArray<TVittixAggregationType>;
    FExactFieldNames: TArray<string>;
    FExactSourceSupported: TArray<Boolean>;

    // Optional callback to decide whether a record participates
    // (filters, selection, etc.)
    FAcceptRecord: TFunc<Boolean>;
    // Reports whether the filter engine currently owns the dataset's
    // OnFilterRecord hook. With FDataSet.Filtered True, iteration already
    // yields only accepted rows, so the per-record FAcceptRecord callback is
    // redundant and is skipped during the scan.
    FFilterHookActive: TFunc<Boolean>;
    FOnFormatAggregation: TFormatAggregationEvent;
    function TotalText(Info: TVittixDBGridColumnInfo; out HasValue: Boolean): string;

    procedure ObserveSummaries;
    procedure PublishSummaries;
    procedure VerifyScan;
    procedure JournalChanged(Sender: TObject);
    procedure BeginIncrementalSeed;
    procedure ObserveIncrementalRow;
    function ChangeCell(var Stat: TIncrementalStat; const Cell: TVittixMutationCell;
      Direction: Integer): Boolean;
    function DecimalCachePublishable: Boolean;
    procedure EndIncrementalSeed;
    procedure PublishIncremental;
    function IncrementalEligible: Boolean;
    function IncrementalMetadataMatches: Boolean;
    function ChangeContribution(var Stat: TIncrementalStat; IsNull: Boolean;
      Value: Int64; Direction: Integer): Boolean;

    class function IsNumericField(AField: TField): Boolean; static;
    class function IsStringField(AField: TField): Boolean; static;
    class function IsDateField(AField: TField): Boolean; static;
    
    procedure SetAcceptRecord(const Value: TFunc<Boolean>);
    procedure SetFilterHookActive(const Value: TFunc<Boolean>);
    procedure BuildCache;

    procedure AggregateExactField(
      AField: TField;
      var Acc: TVittixExactAccumulator;
      AggType: TVittixAggregationType
    );
    procedure RecalculateExact;
    procedure PrepareExactCalculation;
    procedure PublishExactResults;

  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  public
    destructor Destroy; override;
    procedure InvalidateIncremental;
    function HasIncrementalCache: Boolean;
    function MutationPending: Boolean;
    procedure RecoverPendingMutation;
    property CanIncrement: TFunc<Boolean> read FCanIncrement write FCanIncrement;
    property OnMutation: TNotifyEvent read FOnMutation write FOnMutation;
    property Calculating: Boolean read FCalculating;
    property IncrementalUpdateCount: Int64 read FIncrementalUpdateCount;
    class function MapLegacyProviderValue(AField: TField;
      AOperation: TVittixAggregationType; const AValue: Variant;
      ANonNullCount, ANullCount: Int64): TVittixAggregation; static;
    // Shared typed accumulation for dataset and selection scopes. Caller
    // handles nullness; successful non-null additions advance Count once.
    class procedure AggregateField(
      AField: TField;
      var Agg: TVittixAggregation;
      AggType: TVittixAggregationType
    ); static;
    constructor Create(
      ADataSet: TDataSet;
      AColumns: TVittixDBGridColumns
    ); reintroduce;
    procedure SetNumericMode(Value: TVittixAggregationNumericMode);
    procedure SetExactAvgOutputScale(Value: Integer);

    class procedure ValidateSummarySources(Data: TDataSet; Columns: TVittixDBGridColumns); static;
    function HasSummaryExpressions: Boolean;
    /// <summary>True when a formula was added, changed or removed after the
    /// last calculation.</summary>
    function SummariesChanged: Boolean;
    function GetSummaryError(Info: TVittixDBGridColumnInfo): string;
    procedure ApplySummaryResult(Info: TVittixDBGridColumnInfo; const Expression: string;
      const Value: TVittixExactAggregateResult; const ErrorText: string = '');
    procedure Clear;
    procedure Recalculate;
    procedure RefreshIncremental;

    function GetAggregation(
      Info: TVittixDBGridColumnInfo
    ): Variant;
    function GetExactAggregation(
      Info: TVittixDBGridColumnInfo
    ): TVittixExactAggregateResult;
    procedure ApplyExactProviderResults(
      const AResults: TArray<TVittixExactAggResult>);
    procedure MarkExactProviderUnsupported;
    procedure SetExactFilterInvalid(Value: Boolean);
    property ExactFilterInvalid: Boolean read FExactFilterInvalid;

    function GetAggregationDisplayText(
      Info: TVittixDBGridColumnInfo
    ): string;

    function GetActiveAggregationSummaryText: string;

    /// <summary>Number of full dataset scans performed by this engine.</summary>
    property FullScanCount: Int64 read FFullScanCount;
    property NumericMode: TVittixAggregationNumericMode
      read FNumericMode write SetNumericMode;
    property ExactAvgOutputScale: Integer
      read FExactAvgOutputScale write SetExactAvgOutputScale;

    property OnAcceptRecord: TFunc<Boolean>
      read FAcceptRecord write SetAcceptRecord;

    /// <summary>Optional callback telling the engine that the filter
    /// engine's own OnFilterRecord hook is installed. When it returns True
    /// and the dataset is Filtered, the per-record OnAcceptRecord callback
    /// is skipped because dataset iteration already respects the filter.
    /// </summary>
    property FilterHookActive: TFunc<Boolean>
      read FFilterHookActive write SetFilterHookActive;

    property OnFormatAggregation: TFormatAggregationEvent
      read FOnFormatAggregation write FOnFormatAggregation;
  end;

implementation

uses
  Vittix.DBGrid.Diagnostics, Vittix.DBGrid.Strings;

function LocalAggregationTypeToString(Value: TVittixAggregationType): string;
begin
  case Value of
    vatCount: Result := 'Count';
    vatSum: Result := 'Sum';
    vatAvg: Result := 'Avg';
    vatMin: Result := 'Min';
    vatMax: Result := 'Max';
  else
    Result := 'None';
  end;
end;

{ TVittixDBGridAggregationEngine }

class function TVittixDBGridAggregationEngine.MapLegacyProviderValue(
  AField: TField; AOperation: TVittixAggregationType; const AValue: Variant;
  ANonNullCount, ANullCount: Int64): TVittixAggregation;
var
  NativeInt: Int64;
  NativeCurrency: Currency;
  Approx: Double;
begin
  Result.Clear;
  if (ANonNullCount < 0) or (ANullCount < 0) then
    raise EVittixProviderError.Create('Invalid negative aggregate count');
  if (ANonNullCount > High(Integer)) or (ANullCount > High(Integer)) then
    raise EIntOverflow.Create('Aggregate count exceeds legacy Integer capacity');
  Result.Count := Integer(ANonNullCount);
  Result.NullCount := Integer(ANullCount);
  if AField = nil then
    raise EVittixProviderError.Create('Unknown aggregate result field');
  if (AOperation = vatCount) or (ANonNullCount = 0) then Exit;
  if VarIsNull(AValue) then
  begin
    if IsNumericField(AField) then
      raise EVittixProviderError.Create('Missing numeric aggregate value for non-null scope');
    Exit;
  end;
  case AField.DataType of
    ftShortint, ftByte, ftSmallint, ftWord, ftInteger, ftLongWord, ftLargeint, ftAutoInc:
      begin
        NativeInt := VittixVariantToNativeInt64(AValue);
        Result.HasInt := True;
        case AOperation of
          vatSum, vatAvg: Result.SumInt := NativeInt;
          vatMin: Result.MinInt := NativeInt;
          vatMax: Result.MaxInt := NativeInt;
        end;
      end;
    ftCurrency, ftBCD, ftFMTBcd:
      begin
        NativeCurrency := VittixVariantToNativeCurrency(AValue);
        if AField.DataType = ftCurrency then
        begin
          Result.HasCurrency := True;
          case AOperation of
            vatSum, vatAvg: Result.SumCurrency := NativeCurrency;
            vatMin: Result.MinCurrency := NativeCurrency;
            vatMax: Result.MaxCurrency := NativeCurrency;
          end;
        end
        else
        begin
          Result.HasBCD := True;
          case AOperation of
            vatSum, vatAvg: Result.SumBCD := NativeCurrency;
            vatMin: Result.MinBCD := NativeCurrency;
            vatMax: Result.MaxBCD := NativeCurrency;
          end;
        end;
      end;
    ftFloat, ftSingle, ftExtended:
      begin
        Approx := Double(AValue);
        Result.HasFloat := True;
        case AOperation of
          vatSum, vatAvg: Result.SumFloat := Approx;
          vatMin: Result.MinFloat := Approx;
          vatMax: Result.MaxFloat := Approx;
        end;
      end;
    ftDate, ftTime, ftDateTime, ftTimeStamp:
      if AOperation in [vatMin, vatMax] then
      begin
        Result.HasDate := True;
        if AOperation = vatMin then Result.MinDate := VittixVariantToDateTime(AValue)
        else Result.MaxDate := VittixVariantToDateTime(AValue);
      end;
    ftString, ftWideString, ftMemo, ftWideMemo, ftFixedChar, ftFixedWideChar:
      if AOperation in [vatMin, vatMax] then
      begin
        Result.HasString := True;
        if AOperation = vatMin then Result.MinString := VarToStr(AValue)
        else Result.MaxString := VarToStr(AValue);
      end;
  end;
end;

constructor TVittixDBGridAggregationEngine.Create(
  ADataSet: TDataSet;
  AColumns: TVittixDBGridColumns);
begin
  inherited Create(nil);
  FPrograms := TObjectDictionary<TVittixDBGridColumnInfo, TVittixSummaryProgram>.Create([doOwnsValues]);
  FSummaryResults := TDictionary<TVittixDBGridColumnInfo, TVittixExactAggregateResult>.Create;
  FSummaryTexts := TDictionary<TVittixDBGridColumnInfo, string>.Create;
  FSummaryErrors := TDictionary<TVittixDBGridColumnInfo, string>.Create;
  FDataSet := ADataSet;
  if FDataSet <> nil then FDataSet.FreeNotification(Self);
  FColumns := AColumns;
  FNumericMode := vanLegacy;
  FExactAvgOutputScale := -1;
end;


destructor TVittixDBGridAggregationEngine.Destroy;
begin
  if FJournal <> nil then FJournal.Unsubscribe(Self);
  if FDataSet <> nil then FDataSet.RemoveFreeNotification(Self);
  FPrograms.Free; FSummaryResults.Free; FSummaryTexts.Free; FSummaryErrors.Free;
  inherited;
end;

procedure TVittixDBGridAggregationEngine.Notification(AComponent: TComponent;
  Operation: TOperation);
begin
  inherited;
  if (Operation = opRemove) and (AComponent = FDataSet) then
  begin FDataSet := nil; Clear end;
  if (Operation = opRemove) and (AComponent = FJournal) then
  begin
    FJournal := nil;
    FDataSet := nil;
    Clear;
  end;
end;

procedure TVittixDBGridAggregationEngine.SetAcceptRecord(const Value: TFunc<Boolean>);
begin
  FAcceptRecord := Value;
  FCanIncrement := nil;
  InvalidateIncremental;
end;

procedure TVittixDBGridAggregationEngine.SetFilterHookActive(const Value: TFunc<Boolean>);
begin
  FFilterHookActive := Value;
  FCanIncrement := nil;
  InvalidateIncremental;
end;

procedure TVittixDBGridAggregationEngine.InvalidateIncremental;
begin
  FIncrementalValid := False;
  FSeeding := False;
end;

procedure TVittixDBGridAggregationEngine.RecoverPendingMutation;
begin
  if MutationPending then
  begin
    FJournal.AbandonPending;
    InvalidateIncremental;
  end;
end;

function TVittixDBGridAggregationEngine.MutationPending: Boolean;
begin
  Result := (FJournal <> nil) and FJournal.HooksIntact and FJournal.Pending;
end;

function TVittixDBGridAggregationEngine.IncrementalEligible: Boolean;
var Key: string;
begin
  // The controller certifies its scope and callback policy. Standalone engines
  // require an explicit policy too; an arbitrary accept-record closure is opaque.
  Result := not HasSummaryExpressions and (FJournal <> nil) and FJournal.HooksIntact and not FJournal.Pending and
    (FDataSet <> nil) and FDataSet.Active and not FExactFilterInvalid and
    not Assigned(FDataSet.BeforeScroll) and not Assigned(FDataSet.AfterScroll) and
    not Assigned(FDataSet.OnCalcFields) and
    FJournal.ViewKey(Key) and (FDataSet.Filter = '') and
    Assigned(FCanIncrement) and FCanIncrement();
end;

function TVittixDBGridAggregationEngine.IncrementalMetadataMatches: Boolean;
var I, N: Integer; Info: TVittixDBGridColumnInfo; Field: TField; Key: string;
begin
  Result := False;
  if FColumns = nil then Exit;
  if not FJournal.ViewKey(Key) or (Key <> FSeedViewKey) then Exit;
  N := 0;
  for I := 0 to FColumns.Count - 1 do
  begin
    Info := FColumns[I];
    if Info.SummaryExpression <> '' then Exit;
    if Info.AggregationType = vatNone then Continue;
    if N >= Length(FIncrementalStats) then Exit;
    if (FIncrementalStats[N].Info <> Info) or
      (FIncrementalStats[N].Name <> Info.FieldName) or
      (FIncrementalStats[N].Operation <> Info.AggregationType) then Exit;
    Field := FDataSet.FindField(Info.FieldName);
    if (Field = nil) or (Field.ClassType <> FIncrementalStats[N].FieldClass) or
      (Field.FieldKind <> fkData) then Exit;
    Inc(N);
  end;
  Result := N = Length(FIncrementalStats);
end;

function TVittixDBGridAggregationEngine.HasIncrementalCache: Boolean;
begin
  Result := FIncrementalValid and IncrementalEligible and
    (FJournal.Token = FCacheToken) and IncrementalMetadataMatches;
  if not Result then FIncrementalValid := False;
end;

procedure TVittixDBGridAggregationEngine.BeginIncrementalSeed;
var I: Integer; Field: TField; Cell: TVittixMutationCell;
begin
  InvalidateIncremental;
  if (FJournal = nil) and Assigned(FCanIncrement) and FCanIncrement() then
  begin
    FJournal := TVittixMutationJournal.Acquire(FDataSet);
    if FJournal <> nil then
    begin
      FJournal.FreeNotification(Self);
      FJournal.Subscribe(Self, JournalChanged);
      FScanToken := FJournal.Token;
    end;
  end;
  if not IncrementalEligible or (Length(FCache) = 0) then Exit;
  FSeedToken := FJournal.Token;
  if not FJournal.ViewKey(FSeedViewKey) then Exit;
  SetLength(FIncrementalStats, Length(FCache));
  for I := 0 to High(FCache) do
  begin
    Field := FCache[I].Field;
    Cell := TVittixMutationJournal.CaptureCell(Field);
    if not (FCache[I].Info.AggregationType in [vatCount, vatSum, vatAvg]) or
      not Cell.Stored then Exit;
    if FCache[I].Info.AggregationType <> vatCount then
    begin
      if Cell.Kind = mvNone then Exit;
      if (FNumericMode = vanExact) and (Cell.Kind = mvCurrency) then Exit;
    end;
    FIncrementalStats[I] := Default(TIncrementalStat);
    FIncrementalStats[I].Kind := Cell.Kind;
    FIncrementalStats[I].Info := FCache[I].Info;
    FIncrementalStats[I].Name := Field.FieldName;
    FIncrementalStats[I].FieldClass := Field.ClassType;
    FIncrementalStats[I].Operation := FCache[I].Info.AggregationType;
  end;
  FSeeding := True;
end;

function TVittixDBGridAggregationEngine.ChangeContribution(
  var Stat: TIncrementalStat; IsNull: Boolean; Value: Int64;
  Direction: Integer): Boolean;
var Magnitude, Term: Int64;
begin
  Result := False;
  if IsNull then
  begin
    if (Direction < 0) and (Stat.NullCount = 0) then Exit;
    if (Direction > 0) and (Stat.NullCount = MaxInt) then Exit;
    Inc(Stat.NullCount, Direction);
    Exit(True);
  end;
  if (Direction < 0) and (Stat.Count = 0) then Exit;
  if (Direction > 0) and (Stat.Count = MaxInt) then Exit;
  if Stat.Operation <> vatCount then
  begin
    // Every scan prefix and every delta intermediate must fit Int64. This
    // deliberately declines cancellation-heavy totals and decimal promotion.
    if Value = Low(Int64) then Exit;
    Magnitude := Abs(Value);
    Term := Value;
    if Direction < 0 then Term := -Term;
    if ((Term > 0) and (Stat.Sum > High(Int64) - Term)) or
      ((Term < 0) and (Stat.Sum < Low(Int64) - Term)) then Exit;
    if Direction > 0 then
    begin
      if Magnitude > High(Int64) - Stat.Bound then Exit;
      Inc(Stat.Bound, Magnitude);
      Inc(Stat.Sum, Value);
    end
    else
    begin
      if Magnitude > Stat.Bound then Exit;
      Dec(Stat.Bound, Magnitude);
      Dec(Stat.Sum, Value);
    end;
  end;
  Inc(Stat.Count, Direction);
  Result := True;
end;

function TVittixDBGridAggregationEngine.ChangeCell(var Stat: TIncrementalStat;
  const Cell: TVittixMutationCell; Direction: Integer): Boolean;
var Units: Int64; CurrencyValue: Currency; Value, Magnitude, Sum, Bound: TBcd;
  P, S, I: Integer;
begin
  Result := False;
  if not Cell.Stored or (Cell.FieldClass <> Stat.FieldClass) then Exit;
  if Cell.IsNull or (Stat.Operation = vatCount) then
    Exit(ChangeContribution(Stat, Cell.IsNull, 0, Direction));
  if Cell.Kind <> Stat.Kind then Exit;
  Units := Cell.Value;
  if (Cell.Kind = mvDecimal) and (FNumericMode = vanLegacy) then
  begin
    try
      CurrencyValue := VittixVariantToNativeCurrency(VarFMTBcdCreate(Cell.DecimalValue));
      Move(CurrencyValue, Units, SizeOf(Units));
    except Exit end;
  end;
  if (Cell.Kind <> mvDecimal) or (FNumericMode = vanLegacy) then
    Exit(ChangeContribution(Stat, False, Units, Direction));
  if (Direction < 0) and (Stat.Count = 0) then Exit;
  if (Direction > 0) and (Stat.Count = MaxInt) then Exit;
  Value := Cell.DecimalValue;
  if not TryValidateExactBcd(Value, P, S) then Exit;
  Magnitude := Value;
  Magnitude.SignSpecialPlaces := Magnitude.SignSpecialPlaces and $7F;
  if (Stat.Count = 0) and (Direction > 0) then
  begin
    Stat.DecimalSum := Value;
    Stat.DecimalBound := Magnitude;
    Stat.DecimalXor := Value;
    Stat.Precision := P;
    Stat.Scale := S;
    Stat.Count := 1;
    Exit(True);
  end;
  // RTL BcdAdd preserves equal headers but normalizes mixed headers. Admit a
  // uniform header and an absolute bound that cannot carry beyond it, so the
  // delta has precisely the same scale/precision as every full-scan prefix.
  if (P <> Stat.Precision) or (S <> Stat.Scale) then Exit;
  try
    if Direction > 0 then
    begin
      BcdAdd(Stat.DecimalSum, Value, Sum);
      BcdAdd(Stat.DecimalBound, Magnitude, Bound);
    end
    else
    begin
      BcdSubtract(Stat.DecimalSum, Value, Sum);
      BcdSubtract(Stat.DecimalBound, Magnitude, Bound);
    end;
    if not TryValidateExactBcd(Sum, P, S) or (P <> Stat.Precision) or (S <> Stat.Scale) then Exit;
    if not TryValidateExactBcd(Bound, P, S) or (P <> Stat.Precision) or (S <> Stat.Scale) then Exit;
    if BcdCompare(Bound, StrToBcd('0', TFormatSettings.Invariant)) < 0 then Exit;
    Magnitude := Sum;
    Magnitude.SignSpecialPlaces := Magnitude.SignSpecialPlaces and $7F;
    if BcdCompare(Magnitude, Bound) > 0 then Exit;
  except Exit end;
  for I := 0 to SizeOf(TBcd) - 1 do
    PByte(NativeUInt(@Stat.DecimalXor) + NativeUInt(I))^ :=
      PByte(NativeUInt(@Stat.DecimalXor) + NativeUInt(I))^ xor
      PByte(NativeUInt(@Value) + NativeUInt(I))^;
  Inc(Stat.Count, Direction);
  Stat.DecimalSum := Sum;
  Stat.DecimalBound := Bound;
  // Recover the native single surviving payload, including its signed zero.
  if Stat.Count = 1 then Stat.DecimalSum := Stat.DecimalXor;
  Result := True;
end;

function TVittixDBGridAggregationEngine.DecimalCachePublishable: Boolean;
var Stat: TIncrementalStat;
begin
  Result := True;
  if FNumericMode <> vanExact then Exit;
  for Stat in FIncrementalStats do
    if (Stat.Kind = mvDecimal) and (Stat.Operation <> vatCount) and
      (Stat.Count > 1) and
      (BcdCompare(Stat.DecimalSum, StrToBcd('0', TFormatSettings.Invariant)) = 0) then
      Exit(False); // signed-zero representation can depend on scan order
end;

procedure TVittixDBGridAggregationEngine.ObserveIncrementalRow;
var I: Integer; Cell: TVittixMutationCell;
begin
  if not FSeeding then Exit;
  for I := 0 to High(FCache) do
  begin
    Cell := TVittixMutationJournal.CaptureCell(FCache[I].Field);
    if not ChangeCell(FIncrementalStats[I], Cell, 1) then
    begin FSeeding := False; Exit end;
  end;
end;

procedure TVittixDBGridAggregationEngine.EndIncrementalSeed;
begin
  FIncrementalValid := FSeeding and IncrementalEligible and
    (FSeedToken = FJournal.Token) and IncrementalMetadataMatches and DecimalCachePublishable;
  if FJournal <> nil then FCacheToken := FJournal.Token;
  FSeeding := False;
end;

procedure TVittixDBGridAggregationEngine.PublishIncremental;
var I, Operation: Integer; Agg: TVittixAggregation;
  Acc: TVittixExactAccumulator; Completed: TArray<TVittixExactAggregateResult>;
begin
  if FNumericMode = vanExact then
  begin
    SetLength(Completed, Length(FIncrementalStats));
    for I := 0 to High(FIncrementalStats) do
    begin
      Acc.Clear;
      if FIncrementalStats[I].Count > 0 then
        if FIncrementalStats[I].Operation = vatCount then Acc.AddCount
        else if FIncrementalStats[I].Kind = mvDecimal then Acc.AddBcd(FIncrementalStats[I].DecimalSum)
        else Acc.AddInt(FIncrementalStats[I].Sum);
      Acc.SetCounts(FIncrementalStats[I].Count, FIncrementalStats[I].NullCount);
      case FIncrementalStats[I].Operation of
        vatCount: Operation := 1;
        vatSum: Operation := 2;
      else Operation := 3 end;
      Completed[I] := Acc.Finish(Operation, FExactAvgOutputScale);
    end;
    FExactResults := Completed;
    FExactPublicationInvalid := False;
  end
  else
    for I := 0 to High(FIncrementalStats) do
    begin
      Agg.Clear;
      Agg.Count := FIncrementalStats[I].Count;
      Agg.NullCount := FIncrementalStats[I].NullCount;
      if (Agg.Count > 0) and (FIncrementalStats[I].Operation <> vatCount) then
        case FIncrementalStats[I].Kind of
          mvInteger: begin Agg.HasInt := True; Agg.SumInt := FIncrementalStats[I].Sum end;
          mvCurrency:
            begin
              Agg.HasCurrency := True;
              Move(FIncrementalStats[I].Sum, Agg.SumCurrency, SizeOf(Int64));
            end;
          mvDecimal:
            begin
              Agg.HasBCD := True;
              Move(FIncrementalStats[I].Sum, Agg.SumBCD, SizeOf(Int64));
            end;
        end;
      FIncrementalStats[I].Info.Aggregation := Agg;
    end;
end;

procedure TVittixDBGridAggregationEngine.JournalChanged(Sender: TObject);
var Mutation: TVittixCommittedMutation; Next: TArray<TIncrementalStat>;
  function ApplyRow(const Row: TVittixMutationRow; Direction: Integer): Boolean;
  var I, J: Integer; Found: Boolean;
  begin
    Result := False;
    for I := 0 to High(Next) do
    begin
      Found := False;
      for J := 0 to High(Row.Cells) do
        if Row.Cells[J].Name = Next[I].Name then
        begin
          if not ChangeCell(Next[I], Row.Cells[J], Direction) then Exit;
          Found := True;
          Break;
        end;
      if not Found then Exit;
    end;
    Result := True;
  end;
begin
  Mutation := FJournal.Last;
  if FCalculating then
  begin
    InvalidateIncremental;
    Exit;
  end;
  try
    FSeeding := False;
    if not Mutation.Certain or not FIncrementalValid or not IncrementalEligible or
      not IncrementalMetadataMatches then InvalidateIncremental
    else if Mutation.Kind = vmCancel then
    begin
      if Mutation.Token <> FCacheToken then InvalidateIncremental;
    end
    else if (FCacheToken = High(UInt64)) or (Mutation.Token <> FCacheToken + 1) then
      InvalidateIncremental
    else
    begin
      Next := Copy(FIncrementalStats);
      if ((Mutation.Kind in [vmUpdate, vmDelete]) and not ApplyRow(Mutation.OldRow, -1)) or
        ((Mutation.Kind in [vmUpdate, vmInsert]) and not ApplyRow(Mutation.NewRow, 1)) then
        InvalidateIncremental
      else
      begin
        FIncrementalStats := Next;
        if not DecimalCachePublishable then InvalidateIncremental
        else
        begin
          FCacheToken := Mutation.Token;
          PublishIncremental;
          Inc(FIncrementalUpdateCount);
        end;
      end;
    end;
  except
    // An optimization must not replace application Post/Delete exceptions.
    Clear;
  end;
  if not FIncrementalValid then Clear;
  // Bulk changes are coalesced at EnableControls. The controller callback
  // refreshes synchronously after the native commit. Journal finally blocks
  // preserve application After* handlers if the fallback scan raises.
  if Assigned(FOnMutation) and not FDataSet.ControlsDisabled then FOnMutation(Self);
end;

procedure TVittixDBGridAggregationEngine.SetNumericMode(
  Value: TVittixAggregationNumericMode);
begin
  if FNumericMode = Value then Exit;
  FNumericMode := Value;
  SetLength(FExactAccums, 0);
  SetLength(FExactResults, 0);
  Clear;
end;

procedure TVittixDBGridAggregationEngine.SetExactAvgOutputScale(
  Value: Integer);
begin
  if (Value < -1) or (Value > 28) then
    raise EArgumentOutOfRangeException.Create(
      'Exact AVG output scale must be between 0 and 28');
  if FExactAvgOutputScale = Value then Exit;
  FExactAvgOutputScale := Value;
  FSummaryPublished := False;
  InvalidateIncremental;
  SetLength(FExactAccums, 0);
  SetLength(FExactResults, 0);
end;

procedure TVittixDBGridAggregationEngine.Clear;
var
  I: Integer;
  Agg: TVittixAggregation;
begin
  InvalidateIncremental;
  FSummaryPublished := False;
  if FPrograms <> nil then FPrograms.Clear;
  if FSummaryResults <> nil then FSummaryResults.Clear;
  if FSummaryTexts <> nil then FSummaryTexts.Clear;
  if FSummaryErrors <> nil then FSummaryErrors.Clear;
  // Invalid during calculation, including reentrant footer/getter reads.
  FExactPublicationInvalid := True;
  SetLength(FExactResults, 0);
  SetLength(FExactAccums, 0);
  if Assigned(FColumns) then
    for I := 0 to FColumns.Count - 1 do
    begin
      // Shuttle the property-backed record through a local so the
      // mutation lands on the item, not on a compiler temporary
      Agg := FColumns[I].Aggregation;
      Agg.Clear;
      FColumns[I].Aggregation := Agg;
    end;
end;

function TVittixDBGridAggregationEngine.GetSummaryError(Info: TVittixDBGridColumnInfo): string;
begin
  Result := '';
  if FSummaryPublished and not FCalculating and (Info <> nil) and
    FSummaryTexts.ContainsKey(Info) and (FSummaryTexts[Info] = Info.SummaryExpression) then
    FSummaryErrors.TryGetValue(Info, Result);
end;

function TVittixDBGridAggregationEngine.HasSummaryExpressions: Boolean;
var I: Integer;
begin
  Result := False;
  if FColumns <> nil then for I := 0 to FColumns.Count - 1 do
    if FColumns[I].SummaryExpression <> '' then Exit(True);
end;

function TVittixDBGridAggregationEngine.SummariesChanged: Boolean;
var
  I: Integer;
  Calculated: string;
begin
  Result := False;
  if FColumns = nil then Exit;
  for I := 0 to FColumns.Count - 1 do
  begin
    if not FSummaryTexts.TryGetValue(FColumns[I], Calculated) then
      Calculated := '';
    if Calculated <> FColumns[I].SummaryExpression then Exit(True);
  end;
end;

class procedure TVittixDBGridAggregationEngine.ValidateSummarySources(Data: TDataSet; Columns: TVittixDBGridColumns);
var I: Integer; Plan: TVittixSummaryProgram;
begin
  for I := 0 to Columns.Count - 1 do
    if Columns[I].SummaryExpression <> '' then
    begin
      Plan := TVittixSummaryProgram.Create(Columns[I].SummaryExpression, Data, -1);
      try
        if Plan.Status = veasUnsupported then
          raise EInvalidOp.Create('Unsupported source for summary expression: ' + Plan.ErrorText);
      finally Plan.Free end;
    end;
end;

procedure TVittixDBGridAggregationEngine.ObserveSummaries;
var Plan: TVittixSummaryProgram;
begin for Plan in FPrograms.Values do Plan.Observe end;

procedure TVittixDBGridAggregationEngine.PublishSummaries;
var Pair: TPair<TVittixDBGridColumnInfo, TVittixSummaryProgram>;
begin
  for Pair in FPrograms do
  begin Pair.Value.Publish; ApplySummaryResult(Pair.Key, Pair.Value.Text, Pair.Value.ResultValue, Pair.Value.ErrorText) end;
  FSummaryPublished := True;
end;

procedure TVittixDBGridAggregationEngine.ApplySummaryResult(Info: TVittixDBGridColumnInfo;
  const Expression: string; const Value: TVittixExactAggregateResult; const ErrorText: string);
begin
  if (Info = nil) or (Info.Collection <> FColumns) or (Info.SummaryExpression <> Expression) then
    raise EInvalidOp.Create('Summary mapping changed during calculation');
  FSummaryResults.AddOrSetValue(Info, Value); FSummaryTexts.AddOrSetValue(Info, Expression);
  FSummaryErrors.AddOrSetValue(Info, ErrorText);
  FSummaryPublished := True;
end;

procedure TVittixDBGridAggregationEngine.BuildCache;
var
  I: Integer;
  Field: TField;
  Info: TVittixDBGridColumnInfo;
begin
  SetLength(FCache, 0);
  FPrograms.Clear;
  if not Assigned(FDataSet) or not Assigned(FColumns) then Exit;

  // Only cache columns that explicitly require aggregation
  for I := 0 to FColumns.Count - 1 do
  begin
    Info := FColumns[I];
    if Info.SummaryExpression <> '' then
    begin
      FPrograms.Add(Info, TVittixSummaryProgram.Create(Info.SummaryExpression, FDataSet, FExactAvgOutputScale));
      Continue;
    end;
    if Info.AggregationType = vatNone then Continue;

    Field := FDataSet.FindField(Info.FieldName);
    if Assigned(Field) then
    begin
      SetLength(FCache, Length(FCache) + 1);
      FCache[High(FCache)].Info := Info;
      FCache[High(FCache)].Field := Field;
    end;
  end;
end;

class function TVittixDBGridAggregationEngine.IsNumericField(
  AField: TField): Boolean;
begin
  // Every numeric field type the server-side SQL aggregates cover, so the
  // client SUM/AVG/MIN/MAX match ServerAggregateRefresh exactly.
  // ftSingle/ftExtended take the float path; all integer-like types take
  // the Int64 path (see AggregateField).
  Result := (AField.DataType in [
    ftShortint, ftByte, ftSmallint, ftWord,
    ftInteger, ftLongWord, ftLargeint, ftAutoInc,
    ftFloat, ftSingle, ftExtended, ftCurrency, ftBCD, ftFMTBcd
  ]);
end;

class function TVittixDBGridAggregationEngine.IsDateField(
  AField: TField): Boolean;
begin
  Result := (AField.DataType in [
    ftDate, ftTime, ftDateTime, ftTimeStamp
  ]);
end;

class function TVittixDBGridAggregationEngine.IsStringField(
  AField: TField): Boolean;
begin
  Result := (AField.DataType in [
    ftString, ftWideString, ftFixedChar,
    ftFixedWideChar, ftMemo, ftWideMemo
  ]);
end;

class procedure TVittixDBGridAggregationEngine.AggregateField(
  AField: TField;
  var Agg: TVittixAggregation;
  AggType: TVittixAggregationType);
var
  IntVal: Int64;
  FloatVal: Double;
  CurrVal: Currency;
  SumUnits, ValueUnits: Int64;
  StrVal: string;
  NativeBcd, CurrencyBcd: TBcd;
begin
  case AggType of
    vatCount:
      begin
        Inc(Agg.Count);
        Exit;
      end;

    vatSum, vatAvg, vatMin, vatMax:
      begin
        Inc(Agg.Count);

        // ---------- Numeric ----------
        if IsNumericField(AField) then
        begin
          case AField.DataType of
            ftShortint, ftByte, ftSmallint, ftWord,
            ftInteger, ftLongWord, ftLargeint, ftAutoInc:
              begin
                IntVal := AField.AsLargeInt;
                Agg.HasInt := True;
                if AggType in [vatSum, vatAvg] then
                begin
                  if ((IntVal > 0) and (Agg.SumInt > High(Int64) - IntVal)) or
                     ((IntVal < 0) and (Agg.SumInt < Low(Int64) - IntVal)) then
                    raise EIntOverflow.Create('Integral aggregation overflow');
                  Agg.SumInt := Agg.SumInt + IntVal;
                end;
                // Clear() seeds MinInt/MaxInt with proper sentinels, so the
                // plain comparison is correct for every record including the
                // first one.
                if IntVal < Agg.MinInt then Agg.MinInt := IntVal;
                if IntVal > Agg.MaxInt then Agg.MaxInt := IntVal;
              end;

            ftCurrency:
              begin
                CurrVal := AField.AsCurrency;
                Agg.HasCurrency := True;
                if AggType in [vatSum, vatAvg] then
                begin
                  // Check the scaled units before any Currency expression can
                  // overflow (Win32 and Win64 otherwise produce different values).
                  Move(Agg.SumCurrency, SumUnits, SizeOf(SumUnits));
                  Move(CurrVal, ValueUnits, SizeOf(ValueUnits));
                  if ((ValueUnits > 0) and (SumUnits > High(Int64) - ValueUnits)) or
                     ((ValueUnits < 0) and (SumUnits < Low(Int64) - ValueUnits)) then
                    raise EIntOverflow.Create('Currency aggregation overflow');
                  SumUnits := SumUnits + ValueUnits;
                  Move(SumUnits, Agg.SumCurrency, SizeOf(SumUnits));
                end;
                if CurrVal < Agg.MinCurrency then Agg.MinCurrency := CurrVal;
                if CurrVal > Agg.MaxCurrency then Agg.MaxCurrency := CurrVal;
              end;

            ftFloat, ftSingle, ftExtended:
              begin
                FloatVal := AField.AsFloat;
                Agg.HasFloat := True;
                Agg.SumFloat := Agg.SumFloat + FloatVal;
                if FloatVal < Agg.MinFloat then Agg.MinFloat := FloatVal;
                if FloatVal > Agg.MaxFloat then Agg.MaxFloat := FloatVal;
              end;

            ftBCD, ftFMTBcd:
              begin
                // Admit only decimals that round-trip through Currency.
                // AsFloat cannot establish decimal capacity or precision.
                if not TryGetFieldBcd(AField, NativeBcd) then
                  raise EInvalidOp.Create('Invalid native decimal aggregation source');
                if not TryStrToCurr(BcdToStr(NativeBcd, TFormatSettings.Invariant),
                  CurrVal, TFormatSettings.Invariant) then
                  raise EIntOverflow.Create('Decimal exceeds legacy Currency capacity; use exact aggregation');
                CurrencyBcd := StrToBcd(CurrToStr(CurrVal, TFormatSettings.Invariant),
                  TFormatSettings.Invariant);
                if BcdCompare(NativeBcd, CurrencyBcd) <> 0 then
                  raise EInvalidOp.Create('Decimal loses precision in legacy Currency; use exact aggregation');
                if AggType in [vatSum, vatAvg] then
                begin
                  Move(Agg.SumBCD, SumUnits, SizeOf(SumUnits));
                  Move(CurrVal, ValueUnits, SizeOf(ValueUnits));
                  if ((ValueUnits > 0) and (SumUnits > High(Int64) - ValueUnits)) or
                     ((ValueUnits < 0) and (SumUnits < Low(Int64) - ValueUnits)) then
                    raise EIntOverflow.Create('Decimal aggregation exceeds legacy Currency capacity; use exact aggregation');
                  SumUnits := SumUnits + ValueUnits;
                  Move(SumUnits, Agg.SumBCD, SizeOf(SumUnits));
                end;
                if not Agg.HasBCD then
                begin
                  Agg.HasBCD := True;
                  Agg.MinBCD := CurrVal;
                  Agg.MaxBCD := CurrVal;
                end
                else
                begin
                  if CurrVal < Agg.MinBCD then Agg.MinBCD := CurrVal;
                  if CurrVal > Agg.MaxBCD then Agg.MaxBCD := CurrVal;
                end;
              end;
          end;

          Exit;
        end;

        // ---------- Date / time (Min / Max only) ----------
        if IsDateField(AField) and (AggType in [vatMin, vatMax]) then
        begin
          FloatVal := AField.AsDateTime;
          if not Agg.HasDate then
          begin
            Agg.HasDate := True;
            Agg.MinDate := FloatVal;
            Agg.MaxDate := FloatVal;
          end
          else
          begin
            if FloatVal < Agg.MinDate then Agg.MinDate := FloatVal;
            if FloatVal > Agg.MaxDate then Agg.MaxDate := FloatVal;
          end;
          Exit;
        end;

        // ---------- String (Min / Max only) ----------
        if IsStringField(AField) and (AggType in [vatMin, vatMax]) then
        begin
          StrVal := AField.AsString;
          // HasString flags the first record: an empty string is a valid
          // Min/Max value and must not be skipped.
          if not Agg.HasString then
          begin
            Agg.HasString := True;
            Agg.MinString := StrVal;
            Agg.MaxString := StrVal;
          end
          else
          begin
            if StrVal < Agg.MinString then Agg.MinString := StrVal;
            if StrVal > Agg.MaxString then Agg.MaxString := StrVal;
          end;
        end;
      end;
  end;
end;

procedure TVittixDBGridAggregationEngine.AggregateExactField(
  AField: TField;
  var Acc: TVittixExactAccumulator;
  AggType: TVittixAggregationType);
var
  BcdValue: TBcd;
begin
  if AggType = vatCount then
  begin
    Acc.AddCount;
    Exit;
  end;

  case AField.DataType of
    ftShortint, ftByte, ftSmallint, ftWord,
    ftInteger, ftLongWord, ftLargeint, ftAutoInc:
      Acc.AddInt(AField.AsLargeInt);
    ftCurrency:
      Acc.AddCurrency(AField.AsCurrency);
    ftBCD, ftFMTBcd:
      if TryGetFieldBcd(AField, BcdValue) then
        Acc.AddBcd(BcdValue)
      else
        Acc.MarkInvalid;
    ftFloat, ftSingle, ftExtended:
      Acc.AddApprox(AField.AsFloat);
    ftDate, ftTime, ftDateTime, ftTimeStamp:
      if AggType in [vatMin, vatMax] then
        Acc.AddTemporal(AField.AsDateTime);
    ftString, ftWideString, ftFixedChar,
    ftFixedWideChar, ftMemo, ftWideMemo:
      if AggType in [vatMin, vatMax] then
        Acc.AddText(AField.AsString);
  else
    // Unsupported numeric or field types never become exact.
    Acc.AddApprox(NaN);
  end;
end;

procedure TVittixDBGridAggregationEngine.PrepareExactCalculation;
var I: Integer;
begin
  Clear;
  BuildCache;
  SetLength(FExactAccums, Length(FCache));
  SetLength(FExactAggTypes, Length(FCache));
  SetLength(FExactFieldNames, Length(FCache));
  SetLength(FExactSourceSupported, Length(FCache));
  for I := 0 to High(FCache) do
  begin
    FExactAccums[I].Clear;
    FExactAggTypes[I] := FCache[I].Info.AggregationType;
    FExactFieldNames[I] := FCache[I].Info.FieldName;
    FExactSourceSupported[I] := (FExactAggTypes[I] = vatCount) or
      not IsNumericField(FCache[I].Field) or
      IsTrustedStoredNumericField(FCache[I].Field);
    if not FExactSourceSupported[I] then
      FExactAccums[I].MarkUnsupported;
  end;
end;

procedure TVittixDBGridAggregationEngine.RecalculateExact;
var
  Bookmark: TBookmark;
  I: Integer;
  SkipAccept: Boolean;
  RowsVisited: Integer;
begin
  FExactPublicationInvalid := True;
  if not Assigned(FDataSet) or not FDataSet.Active then
  begin
    Clear;
    Exit;
  end;
  if FDataSet.State in dsEditModes then
  begin
    Clear;
    Exit;
  end;

  PrepareExactCalculation;
  if (Length(FCache) = 0) and (FPrograms.Count = 0) then Exit;

  SkipAccept := Assigned(FFilterHookActive) and FFilterHookActive() and
    FDataSet.Filtered;
  RowsVisited := 0;
  BeginIncrementalSeed;
  Bookmark := nil;
  if not FDataSet.IsEmpty then Bookmark := FDataSet.GetBookmark;
  FDataSet.DisableControls;
  try
    Inc(FFullScanCount);
    FDataSet.First;
    while FDataSet.Active and not FDataSet.Eof do
    begin
      Inc(RowsVisited);
      if (not SkipAccept) and Assigned(FAcceptRecord) and
         not FAcceptRecord() then
      begin
        FDataSet.Next;
        Continue;
      end;
      if not FDataSet.Active then
        raise EInvalidOp.Create('Exact aggregation source closed during callback');
      ObserveIncrementalRow;
      ObserveSummaries;
      for I := 0 to High(FCache) do
      begin
        if not FExactSourceSupported[I] then Continue;
        if FCache[I].Field.IsNull then
          FExactAccums[I].AddNull
        else
          AggregateExactField(
            FCache[I].Field,
            FExactAccums[I],
            FExactAggTypes[I]
          );
      end;
      FDataSet.Next;
    end;
    if not FDataSet.Active then
      raise EInvalidOp.Create('Exact aggregation source closed during scan');
  finally
    try
      if Bookmark <> nil then
      begin
        try
          if FDataSet.Active and FDataSet.BookmarkValid(Bookmark) then
            FDataSet.GotoBookmark(Bookmark);
        finally
          FDataSet.FreeBookmark(Bookmark);
        end;
      end;
    finally
      FDataSet.EnableControls;
    end;
  end;
  VerifyScan;
  PublishExactResults;
  PublishSummaries;
  EndIncrementalSeed;
  TVittixDBGridDiagnostics.Inc(vdcAggregationRowsVisited, RowsVisited);
  TVittixDBGridDiagnostics.Inc(vdcAggregationFullScans);
end;

procedure TVittixDBGridAggregationEngine.PublishExactResults;
var
  I, Operation: Integer;
  Completed: TArray<TVittixExactAggregateResult>;
begin
  SetLength(Completed, Length(FCache));
  for I := 0 to High(FCache) do
  begin
    case FExactAggTypes[I] of
      vatCount: Operation := 1;
      vatSum: Operation := 2;
      vatAvg: Operation := 3;
      vatMin: Operation := 4;
      vatMax: Operation := 5;
    else
      Operation := 0;
    end;
    Completed[I] := FExactAccums[I].Finish(
      Operation, FExactAvgOutputScale);
  end;
  FExactResults := Completed;
  FExactPublicationInvalid := False;
end;

procedure TVittixDBGridAggregationEngine.VerifyScan;
begin
  if (FDataSet = nil) or not FDataSet.Active or
    ((FJournal <> nil) and (FScanToken <> FJournal.Token)) then
  begin
    Clear;
    raise EInvalidOp.Create('Aggregation source changed during scan');
  end;
end;

procedure TVittixDBGridAggregationEngine.RefreshIncremental;
begin
  if not HasIncrementalCache then Recalculate;
end;

procedure TVittixDBGridAggregationEngine.Recalculate;
var
  Bookmark: TBookmark;
  I: Integer;
  // One local accumulator per cached column: the property-backed record is
  // copied in once and written back once, instead of on every row.
  Accums: TArray<TVittixAggregation>;
  SkipAccept, Completed: Boolean;
  RowsVisited: Integer;
  DiagScope: TVittixDiagScope;
{$IFDEF DEBUG}
  Stopwatch: TStopwatch;
{$ENDIF}
begin
  if FCalculating then Exit;
  Completed := False;
  RecoverPendingMutation;
  FCalculating := True;
  if FJournal <> nil then FScanToken := FJournal.Token;
  try
    if FExactFilterInvalid then
    begin
      Clear;
      Exit;
    end;
    if FNumericMode = vanExact then
    begin
      RecalculateExact;
      Completed := True; Exit;
    end;
    if not Assigned(FDataSet) or not FDataSet.Active then begin Clear; Exit end;
    // Navigation would implicitly post an edit or insert before scanning.
    if FDataSet.State in dsEditModes then begin Clear; Exit end;

    // Explicit oracle/fallback path; RefreshIncremental may instead reuse a cache.
{$IFDEF DEBUG}
    Stopwatch := TStopwatch.StartNew;
{$ENDIF}

    RowsVisited := 0;
    TVittixDBGridDiagnostics.Inc(vdcAggregationCalls);
    DiagScope := TVittixDiagScope.Start(vdtAggregationElapsed);
    try
      // 1. Reset all aggregators
      Clear;

      // 2. Prepare the optimized field list
      BuildCache;
      if (Length(FCache) = 0) and (FPrograms.Count = 0) then Exit; // Nothing to calculate

      SetLength(Accums, Length(FCache));
      for I := 0 to High(Accums) do
        Accums[I].Clear;

      // When the filter engine's own OnFilterRecord hook is installed and the
      // dataset is Filtered, iteration already yields only accepted rows, so the
      // per-record callback is redundant. Otherwise it still runs.
      SkipAccept := Assigned(FFilterHookActive) and FFilterHookActive() and
        FDataSet.Filtered;

      BeginIncrementalSeed;
      // 3. Disable controls and save position
      Bookmark := nil;
      // Safety: If dataset is empty, GetBookmark might fail on some DB components
      if not FDataSet.IsEmpty then
        Bookmark := FDataSet.GetBookmark;

      FDataSet.DisableControls;
      try
        Inc(FFullScanCount);
        TVittixDBGridDiagnostics.Inc(vdcAggregationFullScans);
        FDataSet.First;
        // A dataset event handler fired during traversal (e.g. OnCalcFields) can
        // deactivate the dataset mid-scan; stop instead of walking a dead cursor.
        while FDataSet.Active and not FDataSet.Eof do
        begin
          Inc(RowsVisited);
          // Filter / selection awareness
          // (This callback checks the FilterEngine)
          if (not SkipAccept) and Assigned(FAcceptRecord) and
             not FAcceptRecord() then
          begin
            FDataSet.Next;
            Continue;
          end;

          ObserveIncrementalRow;
          ObserveSummaries;
          // Iterate ONLY the cached active aggregation fields
          for I := 0 to High(FCache) do
          begin
            if FCache[I].Field.IsNull then
            begin
              Inc(Accums[I].NullCount);
              Continue;
            end;

            AggregateField(
              FCache[I].Field,
              Accums[I],
              FCache[I].Info.AggregationType
            );
          end;

          FDataSet.Next;
        end;
      finally
        try
          if Bookmark <> nil then
          begin
            try
              if FDataSet.Active and FDataSet.BookmarkValid(Bookmark) then
                FDataSet.GotoBookmark(Bookmark);
            finally
              FDataSet.FreeBookmark(Bookmark);
            end;
          end;
        finally
          FDataSet.EnableControls;
        end;
      end;

      VerifyScan;
      // Write the finished accumulators back once per column.
      for I := 0 to High(FCache) do
        FCache[I].Info.Aggregation := Accums[I];
      PublishSummaries;
      EndIncrementalSeed;
    finally
      // Flush the scan's row count (partial when an exception aborted the
      // scan - counters are diagnostics, never correctness state) and stop
      // the exception-safe timing scope.
      TVittixDBGridDiagnostics.Inc(vdcAggregationRowsVisited, RowsVisited);
      DiagScope.Stop;
    end;

{$IFDEF DEBUG}
    OutputDebugString(PChar(Format(
      'Vittix aggregation recalculated in %d ms for %d active aggregation columns',
      [Stopwatch.ElapsedMilliseconds, Length(FCache)]
    )));
{$ENDIF}
    Completed := True;
  finally
    if not Completed then FSummaryPublished := False;
    FCalculating := False;
  end;
end;

function TVittixDBGridAggregationEngine.GetAggregation(
  Info: TVittixDBGridColumnInfo): Variant;
begin
  if FExactFilterInvalid then Exit(Null);
  if (Info <> nil) and (Info.SummaryExpression <> '') then
    Exit(GetExactAggregation(Info).Value);
  if Assigned(Info) then
    Result := Info.Aggregation.GetValue(Info.AggregationType)
  else
    Result := Null;
end;

procedure TVittixDBGridAggregationEngine.MarkExactProviderUnsupported;
var
  I: Integer;
begin
  PrepareExactCalculation;
  SetLength(FExactResults, Length(FCache));
  for I := 0 to High(FExactResults) do
  begin
    FExactResults[I].Status := veasUnsupported;
    FExactResults[I].Kind := veakNone;
    FExactResults[I].Value := Null;
    FExactResults[I].NonNullCount := 0;
    FExactResults[I].NullCount := 0;
    FExactResults[I].Precision := 0;
    FExactResults[I].Scale := 0;
  end;
  FExactPublicationInvalid := False;
end;

procedure TVittixDBGridAggregationEngine.ApplyExactProviderResults(
  const AResults: TArray<TVittixExactAggResult>);
var
  I, J: Integer;
  Completed: TArray<TVittixExactAggregateResult>;
begin
  // Rebuild changed columns even when no client scan preceded this request.
  // Missing entries remain Unsupported rather than retaining old values.
  MarkExactProviderUnsupported;
  FExactPublicationInvalid := True;
  Completed := Copy(FExactResults);
  for I := 0 to High(AResults) do
    for J := 0 to High(FCache) do
      if SameText(FCache[J].Info.FieldName, AResults[I].FieldName) and
         (FCache[J].Info.AggregationType = AResults[I].AggType) then
      begin
        if FExactSourceSupported[J] then
          Completed[J] := AResults[I].Result;
        Break;
      end;
  FExactResults := Completed;
  FExactPublicationInvalid := False;
end;

function TVittixDBGridAggregationEngine.GetExactAggregation(
  Info: TVittixDBGridColumnInfo): TVittixExactAggregateResult;
var
  I: Integer;
begin
  Result.Status := veasEmpty;
  Result.Kind := veakNone;
  Result.Value := Null;
  Result.NonNullCount := 0;
  Result.NullCount := 0;
  Result.Precision := 0;
  Result.Scale := 0;
  if FExactFilterInvalid then
  begin
    Result.Status := veasInvalid;
    Exit;
  end;
  if not Assigned(Info) then Exit;
  if Info.SummaryExpression <> '' then
  begin
    Result.Status := veasInvalid;
    if not FSummaryPublished or FCalculating or (FDataSet = nil) or not FDataSet.Active then Exit;
    if not FSummaryTexts.ContainsKey(Info) or (FSummaryTexts[Info] <> Info.SummaryExpression) then Exit;
    FSummaryResults.TryGetValue(Info, Result);
    Exit;
  end;
  if FNumericMode <> vanExact then
  begin
    Result.Status := veasUnsupported;
    Exit;
  end;
  if FExactPublicationInvalid or not Assigned(FDataSet) or not FDataSet.Active then
  begin
    Result.Status := veasInvalid;
    Exit;
  end;
  for I := 0 to High(FCache) do
    if FCache[I].Info = Info then
    begin
      if (I > High(FExactAggTypes)) or
         (FExactAggTypes[I] <> Info.AggregationType) or
         not SameText(FExactFieldNames[I], Info.FieldName) or
         (FDataSet.FindField(Info.FieldName) <> FCache[I].Field) then
      begin
        Result.Status := veasInvalid;
        Exit;
      end;
      if I <= High(FExactResults) then
        Result := FExactResults[I]
      else
        Result.Status := veasEmpty;
      Exit;
    end;
end;

procedure TVittixDBGridAggregationEngine.SetExactFilterInvalid(Value: Boolean);
begin
  FExactFilterInvalid := Value;
end;

function IsIntegerDataType(AType: TFieldType): Boolean;
begin
  Result := AType in [
    ftShortint, ftByte, ftSmallint, ftWord,
    ftInteger, ftLongWord, ftLargeint, ftAutoInc
  ];
end;

/// <summary>Returns the field's custom display format when it has one.
/// DisplayFormat lives on the concrete numeric and date field classes, not
/// on TField, so this checks the relevant ones.</summary>
function TryFieldDisplayFormat(AField: TField; out AFormat: string): Boolean;
begin
  AFormat := '';
  if AField is TNumericField then
    AFormat := TNumericField(AField).DisplayFormat
  else if AField is TDateTimeField then
    AFormat := TDateTimeField(AField).DisplayFormat
  else if AField is TSQLTimeStampField then
    AFormat := TSQLTimeStampField(AField).DisplayFormat;
  Result := AFormat <> '';
end;

function TVittixDBGridAggregationEngine.GetAggregationDisplayText(
  Info: TVittixDBGridColumnInfo): string;
var
  HasValue: Boolean;
begin
  Result := TotalText(Info, HasValue);
  // Not around messages such as 'Overflow'.
  if HasValue and (Result <> '') then
    Result := Info.FooterPrefix + Result + Info.FooterSuffix;
end;

function TVittixDBGridAggregationEngine.TotalText(
  Info: TVittixDBGridColumnInfo; out HasValue: Boolean): string;
var
  V: Variant;
  Field: TField;
  Fmt: string;
  HasFmt: Boolean;
  Exact: TVittixExactAggregateResult;
begin
  Result := '';
  HasValue := False;
  if not Assigned(Info) then Exit;

  if (FNumericMode = vanExact) or (Info.SummaryExpression <> '') then
  begin
    Exact := GetExactAggregation(Info);
    case Exact.Status of
      veasEmpty: Exit;
      veasOverflow:
        begin
          Result := SVittixOverflow;
          Exit;
        end;
      veasInvalid:
        begin
          Result := SVittixInvalidValue;
          Exit;
        end;
      veasUnsupported:
        begin
          Result := SVittixUnsupported;
          Exit;
        end;
    end;
    V := Exact.Value;
  end
  else
    V := GetAggregation(Info);

  if VarIsNull(V) then Exit;
  HasValue := True;

  // Allow custom formatting
  if Assigned(FOnFormatAggregation) then
  begin
    FOnFormatAggregation(Self, Info, Info.AggregationType, V, Result);
    Exit;
  end;

  if Info.SummaryExpression <> '' then
  begin
    if Info.DisplayFormat <> '' then Result := FormatVittixNumericValue(Info.DisplayFormat, V)
    else Result := BcdToStr(VarToBcd(V), TFormatSettings.Invariant);
    Exit;
  end;
  Field := nil;
  if Assigned(FDataSet) then
    Field := FDataSet.FindField(Info.FieldName);
  HasFmt := Assigned(Field) and TryFieldDisplayFormat(Field, Fmt);

  case Info.AggregationType of
    vatCount:
      Result := IntToStr(V);

    vatSum, vatAvg:
      begin
        if (FNumericMode = vanExact) and
           (VarType(V) = varFMTBcd) then
          Result := BcdToStr(VarToBcd(V), TFormatSettings.Invariant)
        else if HasFmt then
          Result := FormatVittixNumericValue(Fmt, V)
        else if Assigned(Field) and IsIntegerDataType(Field.DataType) then
        begin
          // Integers carry no fractional part; SUM must not add ".00".
          if Info.AggregationType = vatSum then
            Result := FormatVittixNumericValue('#,##0', V)
          else
            Result := FormatVittixNumericValue('#,##0.00', V);
        end
        else
          Result := FormatVittixNumericValue('#,##0.00', V);
      end;

    vatMin, vatMax:
      begin
        if VarType(V) = varDate then
        begin
          if HasFmt then
            Result := FormatDateTime(Fmt, V)
          else
            Result := DateTimeToStr(V);
        end
        else if HasFmt and IsNumericField(Field) then
          Result := FormatVittixNumericValue(Fmt, V)
        else
          Result := VarToStr(V);
      end;
  end;
end;

function TVittixDBGridAggregationEngine.GetActiveAggregationSummaryText: string;
var
  Parts: TStringList;
  I: Integer;
  Info: TVittixDBGridColumnInfo;
begin
  Result := '';
  if not Assigned(FColumns) then Exit;

  Parts := TStringList.Create;
  try
    for I := 0 to FColumns.Count - 1 do
    begin
      Info := FColumns[I];
      if Info.SummaryExpression <> '' then Parts.Add(Info.FieldName + ':Expression')
      else if Info.AggregationType <> vatNone then
        Parts.Add(Format('%s:%s', [Info.FieldName, LocalAggregationTypeToString(Info.AggregationType)]));
    end;
    Result := Parts.CommaText;
  finally
    Parts.Free;
  end;
end;

end.
