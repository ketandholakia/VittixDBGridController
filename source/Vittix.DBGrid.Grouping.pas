unit Vittix.DBGrid.Grouping;

interface

uses System.Classes, System.SysUtils, System.Types, System.Generics.Collections,
  Data.DB, Vcl.Controls, Vcl.Grids, Vcl.DBGrids, Vcl.ExtCtrls, Vcl.Graphics,
  Vittix.DBGrid.ColumnInfo, Vittix.DBGrid.Exact.Aggregation, Vittix.DBGrid.Mutations, Vittix.DBGrid.Summary.Expressions;

type
  EVittixGroupingError = class(Exception);
  TVittixGroupRowKind = (vgrHeader, vgrDetail, vgrSubtotal);

  TVittixGroupingSettings = class(TPersistent)
  private
    FFields: TStringList;
    FEnabled, FShowSubtotals: Boolean;
    FMaxRecords: Integer;
    FOnChange: TNotifyEvent;
    procedure Changed(Sender: TObject);
    function GetFields: TStrings;
    procedure SetFields(Value: TStrings);
    procedure SetEnabled(Value: Boolean);
    procedure SetSubtotals(Value: Boolean);
    procedure SetMaxRecords(Value: Integer);
  public
    constructor Create(AOnChange: TNotifyEvent);
    destructor Destroy; override;
    procedure Assign(Source: TPersistent); override;
  published
    property Fields: TStrings read GetFields write SetFields;
    property Enabled: Boolean read FEnabled write SetEnabled default False;
    property ShowSubtotals: Boolean read FShowSubtotals write SetSubtotals default True;
    property MaxRecords: Integer read FMaxRecords write SetMaxRecords default 100000;
  end;

  TVittixGroupDetail = class
    Bookmark: TBookmark;
    Cells: TArray<string>;
  end;

  TVittixGroupNode = class
  private
    FChildren: TObjectList<TVittixGroupNode>;
    FIndex: TDictionary<string, TVittixGroupNode>;
    FDetails: TObjectList<TVittixGroupDetail>;
    FAccumulators: TArray<TVittixExactAccumulator>;
    FResults: TArray<TVittixExactAggregateResult>;
    FPrograms: TArray<TVittixSummaryProgram>;
  public
    Path, Caption: string;
    Level: Integer;
    RecordCount: Int64;
    constructor Create;
    destructor Destroy; override;
  end;

  TVittixGroupRow = record
    Kind: TVittixGroupRowKind;
    Node: TVittixGroupNode;
    Detail: TVittixGroupDetail;
  end;

  TVittixDBGridGroupView = class;
  TVittixGroupingDataLink = class(TDataLink)
  private
    FView: TVittixDBGridGroupView;
  protected
    procedure ActiveChanged; override;
    procedure DataSetChanged; override;
    procedure DataSetScrolled(Distance: Integer); override;
    procedure RecordChanged(Field: TField); override;
    procedure EditingChanged; override;
  public
    constructor Create(View: TVittixDBGridGroupView);
  end;

  // Read-only projection. Synthetic bands never enter the application's dataset.
  TVittixDBGridGroupView = class(TStringGrid)
  private
    FLink: TVittixGroupingDataLink;
    FJournal: TVittixMutationJournal;
    FToken: UInt64;
    FViewKey, FDefinition: string;
    FBoundData: TDataSet;
    FTimer: TTimer;
    FRoot: TVittixGroupNode;
    FRows: TList<TVittixGroupRow>;
    FCollapsed: TDictionary<string, Boolean>;
    FGrid: TDBGrid;
    FColumns: TVittixDBGridColumns;
    FSettings: TVittixGroupingSettings;
    FAccept: TFunc<Boolean>;
    FNames, FTitles, FFormats, FPrefixes, FSuffixes: TArray<string>;
    FOperations: TArray<TVittixAggregationType>;
    FExpressions: TArray<string>;
    FWidths: TArray<Integer>;
    FOutputScale: Integer;
    FBuilding, FUpdating, FValid: Boolean;
    FLastError: string;
    FBuildCount: Int64;
    procedure MutationChanged(Sender: TObject);
    procedure DataChanged;
    procedure AttachJournal(Data: TDataSet);
    function CurrentViewKey: string;
    procedure Tick(Sender: TObject);
    procedure ClearRows;
    procedure Flatten(Node: TVittixGroupNode);
    procedure FillRows;
    procedure CaptureColumns;
    procedure Build;
    function GetVisibleCount: Integer;
    function GetRow(Index: Integer): TVittixGroupRow;
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    function SelectCell(ACol, ARow: Longint): Boolean; override;
    procedure DblClick; override;
    procedure KeyDown(var Key: Word; Shift: TShiftState); override;
    procedure DrawCell(ACol, ARow: Longint; ARect: TRect;
      AState: TGridDrawState); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure Configure(Grid: TDBGrid; Columns: TVittixDBGridColumns;
      Settings: TVittixGroupingSettings; const Accept: TFunc<Boolean>;
      OutputScale: Integer);
    procedure InvalidateRows;
    procedure RefreshGroups;
    procedure ToggleGroup(Index: Integer);
    procedure ExpandAll;
    procedure CollapseAll;
    function NavigateRow(Index: Integer): Boolean;
    function Summary(Index, ColumnIndex: Integer): TVittixExactAggregateResult;
    property VisibleCount: Integer read GetVisibleCount;
    property GroupRows[Index: Integer]: TVittixGroupRow read GetRow;
    property Valid: Boolean read FValid;
    property LastError: string read FLastError;
    property BuildCount: Int64 read FBuildCount;
  end;

implementation

uses Winapi.Windows, Vcl.Themes, Vittix.DBGrid.Strings, Vittix.DBGrid.Styles, System.Math, System.Variants, Data.FmtBcd, Data.SqlTimSt,
  Datasnap.DBClient;

constructor TVittixGroupingSettings.Create(AOnChange: TNotifyEvent);
begin
  inherited Create;
  FFields := TStringList.Create; FFields.OnChange := Changed;
  FShowSubtotals := True; FMaxRecords := 100000; FOnChange := AOnChange;
end;

destructor TVittixGroupingSettings.Destroy;
begin
  FFields.Free; inherited;
end;

procedure TVittixGroupingSettings.Changed(Sender: TObject);
begin
  if Assigned(FOnChange) then FOnChange(Self);
end;

function TVittixGroupingSettings.GetFields: TStrings;
begin Result := FFields end;

procedure TVittixGroupingSettings.SetFields(Value: TStrings);
begin
  if Value <> nil then FFields.Assign(Value) else FFields.Clear;
end;

procedure TVittixGroupingSettings.SetEnabled(Value: Boolean);
begin
  if FEnabled = Value then Exit;
  FEnabled := Value; Changed(Self);
end;

procedure TVittixGroupingSettings.SetSubtotals(Value: Boolean);
begin
  if FShowSubtotals = Value then Exit;
  FShowSubtotals := Value; Changed(Self);
end;

procedure TVittixGroupingSettings.SetMaxRecords(Value: Integer);
begin
  if Value < 1 then raise EVittixGroupingError.Create('MaxRecords must be positive');
  if FMaxRecords = Value then Exit;
  FMaxRecords := Value; Changed(Self);
end;

procedure TVittixGroupingSettings.Assign(Source: TPersistent);
var S: TVittixGroupingSettings;
begin
  if Source = Self then Exit;
  if not (Source is TVittixGroupingSettings) then begin inherited; Exit end;
  S := TVittixGroupingSettings(Source);
  FEnabled := S.Enabled; FShowSubtotals := S.ShowSubtotals; FMaxRecords := S.MaxRecords;
  FFields.Assign(S.Fields);
end;

constructor TVittixGroupNode.Create;
begin
  inherited;
  FChildren := TObjectList<TVittixGroupNode>.Create(True);
  FIndex := TDictionary<string, TVittixGroupNode>.Create;
  FDetails := TObjectList<TVittixGroupDetail>.Create(True);
end;

destructor TVittixGroupNode.Destroy;
var Plan: TVittixSummaryProgram;
begin
  for Plan in FPrograms do Plan.Free;
  FDetails.Free; FIndex.Free; FChildren.Free; inherited;
end;

constructor TVittixGroupingDataLink.Create(View: TVittixDBGridGroupView);
begin
  inherited Create; FView := View;
end;

procedure TVittixGroupingDataLink.ActiveChanged;
begin
  if FView <> nil then FView.InvalidateRows;
end;

procedure TVittixGroupingDataLink.DataSetChanged;
begin
  if FView <> nil then FView.DataChanged;
end;

procedure TVittixGroupingDataLink.DataSetScrolled(Distance: Integer);
begin
  // Scrolling cannot change group membership or totals.
end;

procedure TVittixGroupingDataLink.RecordChanged(Field: TField);
begin
  if FView <> nil then
    if Field <> nil then FView.InvalidateRows else FView.DataChanged;
end;

procedure TVittixGroupingDataLink.EditingChanged;
begin
  if FView <> nil then FView.InvalidateRows;
end;

constructor TVittixDBGridGroupView.Create(AOwner: TComponent);
begin
  inherited;
  FRows := TList<TVittixGroupRow>.Create;
  FCollapsed := TDictionary<string, Boolean>.Create;
  FLink := TVittixGroupingDataLink.Create(Self);
  FTimer := TTimer.Create(Self); FTimer.Enabled := False;
  FTimer.Interval := 1; FTimer.OnTimer := Tick;
  FixedCols := 0; FixedRows := 1; ColCount := 1; RowCount := 2;
  Options := [goFixedVertLine, goFixedHorzLine, goVertLine, goHorzLine,
    goRangeSelect, goColSizing, goRowSelect, goThumbTracking];
  DefaultDrawing := False; DefaultRowHeight := 24;
end;

destructor TVittixDBGridGroupView.Destroy;
begin
  FTimer.Enabled := False; FAccept := nil;
  AttachJournal(nil);
  FLink.FView := nil; FLink.Free;
  FRows.Free; FRoot.Free; FCollapsed.Free; inherited;
end;

procedure TVittixDBGridGroupView.AttachJournal(Data: TDataSet);
begin
  if (FJournal <> nil) and (FJournal.Owner = Data) then Exit;
  if FJournal <> nil then
  begin FJournal.Unsubscribe(Self); FJournal.RemoveFreeNotification(Self); FJournal := nil end;
  if Data <> nil then
  begin
    FJournal := TVittixMutationJournal.Acquire(Data);
    if FJournal <> nil then
    begin FJournal.FreeNotification(Self); FJournal.Subscribe(Self, MutationChanged) end;
  end;
end;

procedure TVittixDBGridGroupView.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited;
  if (Operation = opRemove) and (AComponent = FJournal) then
  begin FJournal := nil; InvalidateRows end;
end;

function TVittixDBGridGroupView.CurrentViewKey: string;
var D: TDataSet; Native: string; Handler: TMethod;
begin
  Result := ''; D := FLink.DataSet;
  if (D = nil) or not D.Active or (FJournal = nil) or
    (FJournal.Owner <> D) or not FJournal.HooksIntact or
    not FJournal.ViewKey(Native) then Exit;
  Handler := TMethod(D.OnFilterRecord);
  Result := Native + #0 + D.Filter + #0 + BoolToStr(D.Filtered, True) + #0 +
    IntToStr(D.RecordCount) + #0 + BoolToStr(foCaseInsensitive in D.FilterOptions, True) +
    BoolToStr(foNoPartialCompare in D.FilterOptions, True) + #0 +
    UIntToStr(NativeUInt(Handler.Code)) + ':' + UIntToStr(NativeUInt(Handler.Data));
end;

procedure TVittixDBGridGroupView.DataChanged;
begin
  // Native First/GotoBookmark and other readers' Disable/EnableControls can
  // publish DataSetChanged without a write. Reuse only a tracked native view.
  if FValid and (FJournal <> nil) and (FToken = FJournal.Token) and
    (FViewKey <> '') and (CurrentViewKey = FViewKey) then Exit;
  InvalidateRows;
end;

procedure TVittixDBGridGroupView.MutationChanged(Sender: TObject);
begin InvalidateRows end;

procedure TVittixDBGridGroupView.Configure(Grid: TDBGrid;
  Columns: TVittixDBGridColumns; Settings: TVittixGroupingSettings;
  const Accept: TFunc<Boolean>; OutputScale: Integer);
begin
  if FBuilding then raise EVittixGroupingError.Create('Grouping is busy');
  if (FGrid <> Grid) or (FLink.DataSource <> Grid.DataSource) or
    (FDefinition <> Settings.Fields.Text) then FCollapsed.Clear;
  FDefinition := Settings.Fields.Text;
  FGrid := Grid; FColumns := Columns; FSettings := Settings;
  FAccept := Accept; FOutputScale := OutputScale;
  FLink.DataSource := Grid.DataSource;
  InvalidateRows;
end;

procedure TVittixDBGridGroupView.ClearRows;
var I: Integer;
begin
  FValid := False; FRows.Clear; FreeAndNil(FRoot);
  FUpdating := True;
  try
    RowCount := 2;
    for I := 0 to ColCount - 1 do Cells[I, 1] := '';
  finally FUpdating := False end;
end;

procedure TVittixDBGridGroupView.InvalidateRows;
var I: Integer;
begin
  if FBuilding or (csDestroying in ComponentState) then Exit;
  ClearRows;
  for I := 0 to ColCount - 1 do Cells[I, 1] := '';
  Cells[0, 1] := SVittixGroupingPending;
  FTimer.Enabled := True;
end;

procedure TVittixDBGridGroupView.Tick(Sender: TObject);
begin
  FTimer.Enabled := False;
  if (FLink.DataSet <> nil) and (FLink.DataSet.State in dsEditModes) then
  begin Cells[0, 1] := SVittixGroupingFinishEdit; Exit end;
  try RefreshGroups except on E: Exception do begin { LastError already published } end end;
end;

procedure TVittixDBGridGroupView.CaptureColumns;
var I, N: Integer; C: TColumn; Info: TVittixDBGridColumnInfo;
begin
  N := 0;
  for I := 0 to FGrid.Columns.Count - 1 do if FGrid.Columns[I].Visible then Inc(N);
  SetLength(FNames, N); SetLength(FTitles, N); SetLength(FWidths, N);
  SetLength(FFormats, N); SetLength(FOperations, N); SetLength(FExpressions, N);
  SetLength(FPrefixes, N); SetLength(FSuffixes, N);
  N := 0;
  for I := 0 to FGrid.Columns.Count - 1 do
  begin
    C := FGrid.Columns[I]; if not C.Visible then Continue;
    FNames[N] := C.FieldName; FTitles[N] := C.Title.Caption; FWidths[N] := C.Width;
    FOperations[N] := vatNone; FFormats[N] := ''; FExpressions[N] := '';
    FPrefixes[N] := ''; FSuffixes[N] := '';
    Info := FColumns.FindByFieldName(C.FieldName);
    if Info <> nil then
    begin FOperations[N] := Info.AggregationType; FFormats[N] := Info.DisplayFormat;
      FExpressions[N] := Info.SummaryExpression;
      FPrefixes[N] := Info.FooterPrefix; FSuffixes[N] := Info.FooterSuffix end;
    Inc(N);
  end;
  if N = 0 then raise EVittixGroupingError.Create('Grouping requires a visible column');
end;

function FieldKey(Field: TField): string;
var K: TClass; B: TBcd; V: Double; Bits: UInt64; Stamp: TSQLTimeStamp;
begin
  if Field.FieldKind <> fkData then raise EVittixGroupingError.Create('Stored group fields required');
  if Field.IsNull then Exit('null');
  K := Field.ClassType;
  Result := IntToStr(Ord(Field.DataType)) + ':';
  if IsTrustedStoredNumericField(Field) or (K = TCurrencyField) then
    case Field.DataType of
      ftSmallint, ftInteger, ftWord, ftLongWord, ftAutoInc, ftShortint, ftByte, ftLargeint:
        Exit(Result + IntToStr(Field.AsLargeInt));
      ftCurrency: Exit(Result + CurrToStr(Field.AsCurrency, TFormatSettings.Invariant));
      ftBCD, ftFMTBcd:
        begin
          if not TryGetFieldBcd(Field, B) then raise EVittixGroupingError.Create('Invalid decimal group key');
          Exit(Result + BcdToStr(B, TFormatSettings.Invariant));
        end;
      ftFloat, ftSingle, ftExtended:
        begin
          V := Field.AsFloat;
          if IsNan(V) or IsInfinite(V) then raise EVittixGroupingError.Create('Invalid floating group key');
          if V = 0 then V := 0;
          Move(V, Bits, SizeOf(Bits)); Exit(Result + IntToHex(Bits, 16));
        end;
    end;
  if (K = TStringField) or (K = TWideStringField) then Exit(Result + Field.AsString);
  if K = TBooleanField then Exit(Result + BoolToStr(Field.AsBoolean, True));
  if (K = TDateField) or (K = TTimeField) or (K = TDateTimeField) then
  begin
    V := Field.AsDateTime;
    if IsNan(V) or IsInfinite(V) then raise EVittixGroupingError.Create('Invalid date group key');
    if V < 0 then V := Trunc(V) - Frac(V);
    if V = 0 then V := 0;
    Move(V, Bits, SizeOf(Bits)); Exit(Result + IntToHex(Bits, 16));
  end;
  if K = TSQLTimeStampField then
  begin
    Stamp := TSQLTimeStampField(Field).AsSQLTimeStamp;
    Exit(Result + Format('%d/%d/%d/%d/%d/%d/%d', [Stamp.Year, Stamp.Month,
      Stamp.Day, Stamp.Hour, Stamp.Minute, Stamp.Second, Stamp.Fractions]));
  end;
  raise EVittixGroupingError.CreateFmt('Unsupported group field: %s', [Field.FieldName]);
end;

procedure ReadNumeric(Field: TField; var Acc: TVittixExactAccumulator);
var B: TBcd;
begin
  if (Field.FieldKind <> fkData) or not (IsTrustedStoredNumericField(Field) or
    (Field.ClassType = TCurrencyField)) then begin Acc.MarkUnsupported; Exit end;
  case Field.DataType of
    ftSmallint, ftInteger, ftWord, ftLongWord, ftAutoInc, ftShortint, ftByte, ftLargeint:
      Acc.AddInt(Field.AsLargeInt);
    ftCurrency: Acc.AddCurrency(Field.AsCurrency);
    ftBCD, ftFMTBcd:
      if TryGetFieldBcd(Field, B) then Acc.AddBcd(B) else Acc.MarkInvalid;
    ftFloat, ftSingle, ftExtended: Acc.AddApprox(Field.AsFloat);
  else Acc.MarkUnsupported end;
end;

function DecimalValue(const V: Variant): string;
begin
  if VarIsFMTBcd(V) then Exit(BcdToStr(VarToBcd(V), TFormatSettings.Invariant));
  if VarType(V) = varCurrency then Exit(CurrToStr(Currency(V), TFormatSettings.Invariant));
  Result := IntToStr(Int64(V));
end;

procedure AddField(Field: TField; Operation: TVittixAggregationType;
  var Acc: TVittixExactAccumulator);
var Candidate: TVittixExactAccumulator; Current, Next: TVittixExactAggregateResult;
  Comparison: Integer;
begin
  if Operation = vatNone then Exit;
  if Field.IsNull then begin Acc.AddNull; Exit end;
  if Operation = vatCount then begin Acc.AddCount; Exit end;
  if not (Operation in [vatMin, vatMax]) then begin ReadNumeric(Field, Acc); Exit end;
  // Extrema never add unrelated values: a SUM domain overflow must not poison
  // a valid MIN/MAX. Retain only the best native value and separate row counts.
  Current := Acc.Finish(Ord(Operation), -1);
  if Current.Status in [veasInvalid, veasUnsupported, veasOverflow] then Exit;
  Candidate.Clear; ReadNumeric(Field, Candidate);
  Next := Candidate.Finish(Ord(Operation), -1);
  if Next.Status <> veasValid then begin Acc.MarkUnsupported; Exit end;
  Comparison := 0;
  if Current.Status = veasValid then
    if Next.Kind = veakApproximate then
    begin
      if Double(Next.Value) < Double(Current.Value) then Comparison := -1
      else if Double(Next.Value) > Double(Current.Value) then Comparison := 1;
    end
    else Comparison := CompareVittixDecimalText(DecimalValue(Next.Value), DecimalValue(Current.Value));
  if (Current.Status = veasEmpty) or ((Operation = vatMin) and (Comparison < 0)) or
    ((Operation = vatMax) and (Comparison > 0)) then
  begin Candidate.SetCounts(Current.NonNullCount + 1, Current.NullCount); Acc := Candidate end
  else Acc.SetCounts(Current.NonNullCount + 1, Current.NullCount);
end;

procedure TVittixDBGridGroupView.Build;
var D: TDataSet; Keys, Fields: TArray<TField>; I, J, Seen: Integer;
  Saved: TBookmark; Candidate, Node, Child: TVittixGroupNode;
  Detail: TVittixGroupDetail; Key, Path: string;
  procedure Finish(Node: TVittixGroupNode);
  var N: TVittixGroupNode; C: Integer;
  begin
    SetLength(Node.FResults, Length(FOperations));
    for C := 0 to High(FOperations) do
      if FExpressions[C] <> '' then
      begin
        Node.FPrograms[C].Publish; Node.FResults[C] := Node.FPrograms[C].ResultValue;
      end
      else if FOperations[C] <> vatNone then
      begin
        Node.FResults[C] := Node.FAccumulators[C].Finish(Ord(FOperations[C]), FOutputScale);
        if (FOperations[C] = vatCount) and (Node.FResults[C].Status = veasEmpty) then
        begin
          Node.FResults[C].Status := veasValid; Node.FResults[C].Kind := veakInt64;
          Node.FResults[C].Value := Int64(0);
        end;
      end;
    for N in Node.FChildren do Finish(N);
  end;
begin
  D := FLink.DataSet;
  if (D = nil) or not D.Active then Exit;
  if D.State <> dsBrowse then raise EVittixGroupingError.Create('Finish editing before grouping');
  if not ((D.ClassType = TClientDataSet) or
    (D.ClassType.QualifiedClassName = 'FireDAC.Comp.Client.TFDMemTable')) then
    raise EVittixGroupingError.Create('Grouping requires a native ClientDataSet or FDMemTable');
  if (FSettings.Fields.Count < 1) or (FSettings.Fields.Count > 8) then
    raise EVittixGroupingError.Create('Choose between one and eight group fields');
  AttachJournal(D);
  if (FJournal = nil) or (CurrentViewKey = '') then
    raise EVittixGroupingError.Create('Grouping requires an independent tracked native view');
  if FBoundData <> D then begin FCollapsed.Clear; FBoundData := D end;
  CaptureColumns;
  SetLength(Keys, FSettings.Fields.Count); SetLength(Fields, Length(FNames));
  for I := 0 to High(Keys) do
  begin
    Keys[I] := D.FindField(FSettings.Fields[I]);
    if Keys[I] = nil then raise EVittixGroupingError.Create('Unknown group field: ' + FSettings.Fields[I]);
    for J := 0 to I - 1 do if Keys[I] = Keys[J] then
      raise EVittixGroupingError.Create('Duplicate group field');
  end;
  for I := 0 to High(Fields) do
  begin
    Fields[I] := D.FindField(FNames[I]);
    if Fields[I] = nil then raise EVittixGroupingError.Create('Unknown visible field: ' + FNames[I]);
  end;
  Candidate := TVittixGroupNode.Create; Saved := nil;
  try
    if not D.IsEmpty then
    begin
      Saved := D.GetBookmark;
      if not D.BookmarkValid(Saved) then raise EVittixGroupingError.Create('Grouping requires stable bookmarks');
    end;
    D.DisableControls;
    try
      Seen := 0; D.First;
      while not D.Eof do
      begin
        Inc(Seen);
        if Seen > FSettings.MaxRecords then raise EVittixGroupingError.Create('Grouping record limit exceeded');
        if not Assigned(FAccept) or FAccept() then
        begin
          Node := Candidate; Path := '';
          for I := 0 to High(Keys) do
          begin
            Key := FieldKey(Keys[I]); Path := Path + IntToStr(Length(Key)) + ':' + Key;
            if not Node.FIndex.TryGetValue(Key, Child) then
            begin
              Child := TVittixGroupNode.Create;
              Node.FChildren.Add(Child); Node.FIndex.Add(Key, Child);
              Child.Level := I; Child.Path := Path;
              Child.Caption := Keys[I].DisplayLabel + ': ';
              if Keys[I].IsNull then Child.Caption := Child.Caption + SVittixNullGroup
              else Child.Caption := Child.Caption + Keys[I].DisplayText;
              SetLength(Child.FAccumulators, Length(Fields));
              SetLength(Child.FPrograms, Length(Fields));
              for J := 0 to High(Fields) do
              begin
                Child.FAccumulators[J].Clear;
                if FExpressions[J] <> '' then Child.FPrograms[J] :=
                  TVittixSummaryProgram.Create(FExpressions[J], D, FOutputScale);
              end;
            end;
            Node := Child; Inc(Node.RecordCount);
            for J := 0 to High(Fields) do
              if Node.FPrograms[J] <> nil then Node.FPrograms[J].Observe
              else AddField(Fields[J], FOperations[J], Node.FAccumulators[J]);
          end;
          Detail := TVittixGroupDetail.Create; Node.FDetails.Add(Detail);
          Detail.Bookmark := Copy(D.Bookmark);
          SetLength(Detail.Cells, Length(Fields));
          for J := 0 to High(Fields) do Detail.Cells[J] := Fields[J].DisplayText;
        end;
        if not D.Active or (D.State <> dsBrowse) or (FLink.DataSet <> D) then
          raise EVittixGroupingError.Create('Dataset changed during grouping');
        D.Next;
      end;
    finally
      try
        if (Saved <> nil) and D.Active then
        begin
          if not D.BookmarkValid(Saved) then raise EVittixGroupingError.Create('Grouping bookmark expired');
          D.GotoBookmark(Saved);
        end;
      finally D.EnableControls end;
    end;
    for Node in Candidate.FChildren do Finish(Node);
    FToken := FJournal.Token; FViewKey := CurrentViewKey;
    FRoot := Candidate; Candidate := nil;
  finally
    try D.FreeBookmark(Saved) finally Candidate.Free end;
  end;
end;

procedure TVittixDBGridGroupView.RefreshGroups;
begin
  if FBuilding then raise EVittixGroupingError.Create('Grouping is busy');
  FTimer.Enabled := False; ClearRows; FLastError := ''; FBuilding := True;
  try
    try
      Build;
      FValid := (FLink.DataSet <> nil) and FLink.DataSet.Active;
      Inc(FBuildCount); FillRows;
    except
      on E: Exception do
      begin
        ClearRows; FLastError := E.Message; Cells[0, 1] := Format(SVittixGroupingError, [FLastError]);
        raise;
      end;
    end;
  finally FBuilding := False end;
end;

procedure TVittixDBGridGroupView.Flatten(Node: TVittixGroupNode);
var R: TVittixGroupRow; Child: TVittixGroupNode; Detail: TVittixGroupDetail;
begin
  R := Default(TVittixGroupRow); R.Kind := vgrHeader; R.Node := Node; FRows.Add(R);
  if FCollapsed.ContainsKey(Node.Path) then Exit;
  for Child in Node.FChildren do Flatten(Child);
  for Detail in Node.FDetails do
  begin R.Kind := vgrDetail; R.Detail := Detail; FRows.Add(R) end;
  if FSettings.ShowSubtotals then
  begin R.Kind := vgrSubtotal; R.Detail := nil; FRows.Add(R) end;
end;

procedure TVittixDBGridGroupView.FillRows;
var I, J: Integer; R: TVittixGroupRow; N: TVittixGroupNode;
  S: string; V: TVittixExactAggregateResult;
begin
  FUpdating := True;
  try
    FRows.Clear;
    if FRoot <> nil then for N in FRoot.FChildren do Flatten(N);
    ColCount := Max(1, Length(FNames)); RowCount := Max(2, FRows.Count + 1);
    Font.Assign(FGrid.Font); FixedColor := FGrid.FixedColor; Color := FGrid.Color;
    DefaultRowHeight := Max(20, Canvas.TextHeight('Hg') + MulDiv(8, CurrentPPI, 96));
    for I := 0 to High(FNames) do
    begin Cells[I, 0] := FTitles[I]; ColWidths[I] := Max(30, FWidths[I]) end;
    for I := 0 to FRows.Count - 1 do
    begin
      R := FRows[I];
      for J := 0 to ColCount - 1 do
      begin
        S := '';
        if R.Kind = vgrDetail then S := R.Detail.Cells[J]
        else if R.Kind = vgrSubtotal then
        begin
          if (FOperations[J] <> vatNone) or (FExpressions[J] <> '') then
          begin
            V := R.Node.FResults[J];
            case V.Status of
              veasEmpty: S := '';
              veasValid:
                begin
                  if FFormats[J] <> '' then S := FormatVittixNumericValue(FFormats[J], V.Value)
                  else S := VarToStr(V.Value);
                  if S <> '' then S := FPrefixes[J] + S + FSuffixes[J];
                end;
              veasOverflow: S := SVittixOverflow;
              veasUnsupported: S := SVittixUnsupported;
            else S := SVittixInvalid end;
          end;
        end;
        Cells[J, I + 1] := S;
      end;
      if R.Kind = vgrHeader then
      begin
        if FCollapsed.ContainsKey(R.Node.Path) then S := '+ ' else S := '- ';
        Cells[0, I + 1] := StringOfChar(' ', R.Node.Level * 2) + S +
          R.Node.Caption + ' (' + IntToStr(R.Node.RecordCount) + ')';
      end
      else if R.Kind = vgrSubtotal then
      begin
        S := StringOfChar(' ', R.Node.Level * 2) + Format(SVittixGroupTotal, [R.Node.RecordCount]);
        if Cells[0, I + 1] <> '' then S := S + ': ' + Cells[0, I + 1];
        Cells[0, I + 1] := S;
      end;
    end;
    if FRows.Count = 0 then
    begin
      for J := 0 to ColCount - 1 do Cells[J, 1] := '';
      Cells[0, 1] := SVittixNoGroupedRecords;
    end;
  finally FUpdating := False end;
  Invalidate;
end;

function TVittixDBGridGroupView.GetVisibleCount: Integer;
begin Result := FRows.Count end;

function TVittixDBGridGroupView.GetRow(Index: Integer): TVittixGroupRow;
begin Result := FRows[Index] end;

function TVittixDBGridGroupView.Summary(Index, ColumnIndex: Integer): TVittixExactAggregateResult;
begin
  if (ColumnIndex < 0) or (ColumnIndex >= Length(FOperations)) then
    raise EArgumentOutOfRangeException.Create('Grouping column index');
  Result := FRows[Index].Node.FResults[ColumnIndex];
end;

procedure TVittixDBGridGroupView.ToggleGroup(Index: Integer);
var R: TVittixGroupRow;
begin
  R := FRows[Index]; if R.Kind <> vgrHeader then Exit;
  if FCollapsed.ContainsKey(R.Node.Path) then FCollapsed.Remove(R.Node.Path)
  else FCollapsed.Add(R.Node.Path, True);
  FillRows;
end;

procedure TVittixDBGridGroupView.ExpandAll;
begin FCollapsed.Clear; FillRows end;

procedure TVittixDBGridGroupView.CollapseAll;
var R: TVittixGroupRow;
begin
  for R in FRows do if R.Kind = vgrHeader then FCollapsed.AddOrSetValue(R.Node.Path, True);
  FillRows;
end;

function TVittixDBGridGroupView.NavigateRow(Index: Integer): Boolean;
var D: TDataSet; R: TVittixGroupRow;
begin
  Result := False; if not FValid then Exit;
  R := FRows[Index]; if R.Kind <> vgrDetail then Exit;
  D := FLink.DataSet;
  if (D = nil) or not D.Active or (D.State <> dsBrowse) then Exit;
  if not D.BookmarkValid(R.Detail.Bookmark) then begin InvalidateRows; Exit end;
  D.GotoBookmark(R.Detail.Bookmark); Result := True;
end;

function TVittixDBGridGroupView.SelectCell(ACol, ARow: Longint): Boolean;
begin
  Result := inherited;
  if not FUpdating and FValid and (ARow > 0) and (ARow <= FRows.Count) and
    (FRows[ARow - 1].Kind = vgrDetail) then Result := NavigateRow(ARow - 1);
end;

procedure TVittixDBGridGroupView.DblClick;
begin
  if (Row > 0) and (Row <= FRows.Count) then ToggleGroup(Row - 1);
  inherited;
end;

procedure TVittixDBGridGroupView.KeyDown(var Key: Word; Shift: TShiftState);
begin
  if (Key in [VK_RETURN, VK_SPACE]) and (Row > 0) and (Row <= FRows.Count) and
    (FRows[Row - 1].Kind = vgrHeader) then
  begin ToggleGroup(Row - 1); Key := 0 end;
  inherited;
end;

procedure TVittixDBGridGroupView.DrawCell(ACol, ARow: Longint; ARect: TRect;
  AState: TGridDrawState);
var Band: Boolean; Style: TCustomStyleServices;
begin
  if (ARow > 0) and (ARow <= FRows.Count) and (FRows[ARow - 1].Kind = vgrHeader) then
  begin
    if ACol <> LeftCol then Exit;
    ARect.Left := 0; ARect.Right := ClientWidth; ACol := 0;
  end;
  Band := (ARow > 0) and (ARow <= FRows.Count) and (FRows[ARow - 1].Kind <> vgrDetail);
  Style := TVittixStylePalette.ServicesFor(Self);
  Canvas.Font.Assign(Font); Canvas.Font.Color := TVittixStylePalette.ColorOf(Style, Font.Color);
  Canvas.Brush.Color := TVittixStylePalette.ColorOf(Style, Color);
  if (ARow = 0) or Band then
  begin Canvas.Brush.Color := TVittixStylePalette.ColorOf(Style, FixedColor); Canvas.Font.Style := Canvas.Font.Style + [fsBold] end;
  if gdSelected in AState then
  begin
    Canvas.Brush.Color := TVittixStylePalette.SelectionColor(Self);
    Canvas.Font.Color := TVittixStylePalette.SelectionTextColor(Self);
  end;
  Canvas.FillRect(ARect);
  Canvas.TextRect(ARect, ARect.Left + MulDiv(4, CurrentPPI, 96), ARect.Top + MulDiv(3, CurrentPPI, 96), Cells[ACol, ARow]);
end;

end.
