unit Vittix.DBGrid.MasterDetail;

interface

uses Winapi.Messages, System.Classes, System.SysUtils, System.Types, System.Variants,
  System.Generics.Collections, Data.DB, Datasnap.DBClient,
  Vcl.Controls, Vcl.Grids, Vcl.DBGrids, Vcl.ExtCtrls,
  Vittix.DBGrid.Mutations;

const VITTIX_MASTER_DETAIL_IDLE = WM_APP + $31D;

type
  EVittixMasterDetailError = class(Exception);
  TVittixLoadDetailsEvent = procedure(Sender: TObject; const MasterKey: Variant;
    Details: TClientDataSet) of object;
  TVittixMasterDetailRowKind = (vmdMaster, vmdDetailHeader, vmdDetail, vmdEmpty);
  TVittixMasterDetailRow = record
    Kind: TVittixMasterDetailRowKind;
    MasterIndex, DetailIndex: Integer;
  end;

  TVittixMasterDetailSettings = class(TPersistent)
  private
    FEnabled: Boolean;
    FKeyField: string;
    FMaxMasters, FMaxDetailRows, FMaxExpandedRows: Integer;
    FOnChange: TNotifyEvent;
    procedure Changed;
    procedure SetEnabled(Value: Boolean);
    procedure SetKeyField(const Value: string);
    procedure SetMaxMasters(Value: Integer);
    procedure SetMaxDetailRows(Value: Integer);
    procedure SetMaxExpandedRows(Value: Integer);
  public
    constructor Create(Change: TNotifyEvent);
    procedure Assign(Source: TPersistent); override;
  published
    property Enabled: Boolean read FEnabled write SetEnabled default False;
    property KeyField: string read FKeyField write SetKeyField;
    property MaxMasters: Integer read FMaxMasters write SetMaxMasters default 100000;
    property MaxDetailRows: Integer read FMaxDetailRows write SetMaxDetailRows default 1000;
    property MaxExpandedRows: Integer read FMaxExpandedRows write SetMaxExpandedRows default 10000;
  end;

  TVittixDetailSnapshot = class
    Titles: TArray<string>;
    Rows: TArray<TArray<string>>;
  end;
  TVittixMasterSnapshot = class
    Key: Variant;
    Bookmark: TBookmark;
    Cells: TArray<string>;
    Details: TVittixDetailSnapshot;
    destructor Destroy; override;
  end;

  TVittixDBGridDetailView = class;
  TVittixDetailDataLink = class(TDataLink)
  private FView: TVittixDBGridDetailView;
  protected
    procedure ActiveChanged; override;
    procedure EditingChanged; override;
    procedure DataSetChanged; override;
    procedure DataSetScrolled(Distance: Integer); override;
    procedure RecordChanged(Field: TField); override;
  public constructor Create(View: TVittixDBGridDetailView);
  end;

  // Independent read-only projection: synthetic rows never enter the source.
  TVittixDBGridDetailView = class(TStringGrid)
  private
    FLink: TVittixDetailDataLink;
    FJournal: TVittixMutationJournal;
    FGrid: TDBGrid;
    FSettings: TVittixMasterDetailSettings;
    FLoad: TVittixLoadDetailsEvent;
    FAccept: TFunc<Boolean>;
    FTimer: TTimer;
    FMasters: TObjectList<TVittixMasterSnapshot>;
    FIndex: TDictionary<string,Integer>;
    FRows: TList<TVittixMasterDetailRow>;
    FNames, FTitles: TArray<string>;
    FWidths: TArray<Integer>;
    FViewKey, FLastError: string;
    FToken, FRevision: UInt64;
    FScanSource: TDataSet;
    FBuilding, FLoading, FNavigating, FUpdating, FValid, FDirty, FIntegerKey: Boolean;
    FBuildCount: Int64;
    FLastMouseGutter: Boolean;
    FErrorMaster: Integer;
    procedure AttachJournal(Data: TDataSet);
    procedure MutationChanged(Sender: TObject);
    procedure DataChanged;
    procedure Tick(Sender: TObject);
    function CurrentViewKey: string;
    function SnapshotCurrent: Boolean;
    procedure ClearSnapshot;
    procedure FillRows;
    procedure CaptureColumns;
    procedure Build;
    function EncodeKey(const Value: Variant): string;
    function FindMaster(const Key: Variant): Integer;
    function GetBusy: Boolean;
    function GetVisibleCount: Integer;
    function GetMasterCount: Integer;
    function GetExpandedCount: Integer;
    function GetExpandedRows: Integer;
    function GetDetailRow(Index: Integer): TVittixMasterDetailRow;
    procedure CMWantSpecialKey(var Message: TMessage); message CM_WANTSPECIALKEY;
    procedure SetError(const MessageText: string);
    procedure NotifyIdle;
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    function SelectCell(ACol, ARow: Longint): Boolean; override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X,Y: Integer); override;
    procedure DblClick; override;
    procedure KeyDown(var Key: Word; Shift: TShiftState); override;
    procedure DrawCell(ACol, ARow: Longint; ARect: TRect; AState: TGridDrawState); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure Configure(Grid: TDBGrid; Settings: TVittixMasterDetailSettings;
      Load: TVittixLoadDetailsEvent; const Accept: TFunc<Boolean>);
    procedure InvalidateRows;
    procedure RefreshMasters;
    procedure ExpandMaster(const Key: Variant);
    procedure CollapseMaster(const Key: Variant);
    procedure CollapseAll;
    procedure ReloadDetails(const Key: Variant);
    procedure ToggleMaster(Index: Integer);
    function IsExpanded(const Key: Variant): Boolean;
    function MasterKey(Index: Integer): Variant;
    function NavigateRow(Index: Integer): Boolean;
    property Busy: Boolean read GetBusy;
    property Valid: Boolean read FValid;
    property LastError: string read FLastError;
    property MasterCount: Integer read GetMasterCount;
    property ExpandedCount: Integer read GetExpandedCount;
    property ExpandedRows: Integer read GetExpandedRows;
    property VisibleCount: Integer read GetVisibleCount;
    property DetailRows[Index: Integer]: TVittixMasterDetailRow read GetDetailRow;
    property BuildCount: Int64 read FBuildCount;
  end;

implementation

uses Winapi.Windows, Vcl.Graphics, Vittix.DBGrid.Strings, System.Math,
  Vittix.DBGrid.Styles, Vittix.DBGrid.Renderer;

constructor TVittixMasterDetailSettings.Create(Change: TNotifyEvent);
begin
  inherited Create; FOnChange:=Change; FMaxMasters:=100000;
  FMaxDetailRows:=1000; FMaxExpandedRows:=10000;
end;
procedure TVittixMasterDetailSettings.Changed;
begin if Assigned(FOnChange) then FOnChange(Self) end;
procedure TVittixMasterDetailSettings.SetEnabled(Value: Boolean);
begin if FEnabled=Value then Exit; FEnabled:=Value; Changed end;
procedure TVittixMasterDetailSettings.SetKeyField(const Value: string);
begin if FKeyField=Value then Exit; FKeyField:=Value; Changed end;
procedure CheckLimit(Value: Integer);
begin if (Value<1) or (Value>1000000) then raise EVittixMasterDetailError.Create('Master-detail limits must be between 1 and 1000000') end;
procedure TVittixMasterDetailSettings.SetMaxMasters(Value: Integer);
begin CheckLimit(Value); if FMaxMasters=Value then Exit; FMaxMasters:=Value; Changed end;
procedure TVittixMasterDetailSettings.SetMaxDetailRows(Value: Integer);
begin CheckLimit(Value); if FMaxDetailRows=Value then Exit; FMaxDetailRows:=Value; Changed end;
procedure TVittixMasterDetailSettings.SetMaxExpandedRows(Value: Integer);
begin CheckLimit(Value); if FMaxExpandedRows=Value then Exit; FMaxExpandedRows:=Value; Changed end;
procedure TVittixMasterDetailSettings.Assign(Source: TPersistent);
var S: TVittixMasterDetailSettings;
begin
  if Source is TVittixMasterDetailSettings then
  begin S:=TVittixMasterDetailSettings(Source); FEnabled:=S.Enabled; FKeyField:=S.KeyField;
    FMaxMasters:=S.MaxMasters; FMaxDetailRows:=S.MaxDetailRows; FMaxExpandedRows:=S.MaxExpandedRows; Changed end
  else inherited;
end;
destructor TVittixMasterSnapshot.Destroy;
begin Details.Free; inherited end;
constructor TVittixDetailDataLink.Create(View: TVittixDBGridDetailView);
begin inherited Create; FView:=View end;
procedure TVittixDetailDataLink.ActiveChanged;
begin if FView<>nil then FView.InvalidateRows end;
procedure TVittixDetailDataLink.EditingChanged;
begin if FView<>nil then FView.InvalidateRows end;
procedure TVittixDetailDataLink.DataSetChanged;
begin if FView<>nil then FView.DataChanged end;
procedure TVittixDetailDataLink.DataSetScrolled(Distance: Integer);
begin end;
procedure TVittixDetailDataLink.RecordChanged(Field: TField);
begin if FView<>nil then if Field<>nil then FView.InvalidateRows else FView.DataChanged end;

constructor TVittixDBGridDetailView.Create(AOwner: TComponent);
begin
  inherited;
  FMasters:=TObjectList<TVittixMasterSnapshot>.Create(True);
  FIndex:=TDictionary<string,Integer>.Create; FRows:=TList<TVittixMasterDetailRow>.Create;
  FLink:=TVittixDetailDataLink.Create(Self);
  FTimer:=TTimer.Create(Self); FTimer.Enabled:=False; FTimer.Interval:=1; FTimer.OnTimer:=Tick;
  ColCount:=2; FixedCols:=1; FixedRows:=1; RowCount:=2; ColWidths[0]:=22;
  Options:=[goFixedVertLine,goFixedHorzLine,goVertLine,goHorzLine,goRowSelect,goThumbTracking];
  FErrorMaster:=-1; DefaultDrawing:=False; DefaultRowHeight:=24; ShowHint:=True;
end;
destructor TVittixDBGridDetailView.Destroy;
begin
  FTimer.Enabled:=False; FAccept:=nil; FLoad:=nil;
  AttachJournal(nil); FLink.FView:=nil; FLink.Free;
  if FScanSource<>nil then FScanSource.RemoveFreeNotification(Self);
  FMasters.Free; FIndex.Free; FRows.Free; inherited;
end;
function TVittixDBGridDetailView.GetBusy: Boolean;
begin Result:=FBuilding or FLoading or FNavigating end;
procedure TVittixDBGridDetailView.AttachJournal(Data: TDataSet);
begin
  if (FJournal<>nil) and (FJournal.Owner=Data) then Exit;
  if FJournal<>nil then begin FJournal.Unsubscribe(Self); FJournal.RemoveFreeNotification(Self); FJournal:=nil end;
  if Data<>nil then begin FJournal:=TVittixMutationJournal.Acquire(Data);
    if FJournal<>nil then begin FJournal.FreeNotification(Self); FJournal.Subscribe(Self,MutationChanged) end end;
end;
procedure TVittixDBGridDetailView.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited;
  if Operation<>opRemove then Exit;
  if AComponent=FScanSource then FScanSource:=nil;
  if AComponent=FJournal then begin FJournal:=nil; InvalidateRows end;
end;
function TVittixDBGridDetailView.CurrentViewKey: string;
var D: TDataSet; Native: string; Handler: TMethod;
begin
  Result:=''; D:=FLink.DataSet;
  if (D=nil) or not D.Active or (FJournal=nil) or (FJournal.Owner<>D) or
    not FJournal.HooksIntact or not FJournal.ViewKey(Native) then Exit;
  Handler:=TMethod(D.OnFilterRecord);
  Result:=Native+#0+D.Filter+#0+BoolToStr(D.Filtered,True)+#0+IntToStr(D.RecordCount)+#0+
    BoolToStr(foCaseInsensitive in D.FilterOptions,True)+BoolToStr(foNoPartialCompare in D.FilterOptions,True)+#0+
    UIntToStr(NativeUInt(Handler.Code))+':'+UIntToStr(NativeUInt(Handler.Data));
end;
function TVittixDBGridDetailView.SnapshotCurrent: Boolean;
begin
  Result:=FValid and (FLink.DataSet<>nil) and FLink.DataSet.Active and
    (FLink.DataSet.State=dsBrowse) and (FJournal<>nil) and not FJournal.Pending and
    (FJournal.Token=FToken) and (FViewKey<>'') and (CurrentViewKey=FViewKey);
end;
procedure TVittixDBGridDetailView.DataChanged;
begin
  if FBuilding and (FLink.DataSet=FScanSource) then
  begin
    if CurrentViewKey<>FViewKey then InvalidateRows;
    Exit;
  end;
  if SnapshotCurrent then Exit;
  InvalidateRows;
end;
procedure TVittixDBGridDetailView.MutationChanged(Sender: TObject);
begin InvalidateRows end;
procedure TVittixDBGridDetailView.NotifyIdle;
begin
  if ((FSettings<>nil) and not FSettings.Enabled) or not Visible then
    if (FGrid<>nil) and FGrid.HandleAllocated and not (csDestroying in FGrid.ComponentState) then
      PostMessage(FGrid.Handle,VITTIX_MASTER_DETAIL_IDLE,0,0);
end;
procedure TVittixDBGridDetailView.SetError(const MessageText: string);
begin FLastError:=MessageText; Hint:=MessageText; Invalidate end;
procedure TVittixDBGridDetailView.ClearSnapshot;
var I: Integer;
begin
  FValid:=False; FErrorMaster:=-1; FRows.Clear; FIndex.Clear; FMasters.Clear;
  FUpdating:=True;
  try
    RowCount:=2;
    for I:=0 to ColCount-1 do Cells[I,1]:='';
    Cells[1,1]:=SVittixMasterDetailPending;
  finally FUpdating:=False end;
end;
procedure TVittixDBGridDetailView.InvalidateRows;
begin
  if csDestroying in ComponentState then Exit;
  Inc(FRevision); FDirty:=True; FValid:=False;
  if Busy then Exit;
  ClearSnapshot; FTimer.Enabled:=True;
end;
procedure TVittixDBGridDetailView.Tick(Sender: TObject);
begin
  FTimer.Enabled:=False;
  if Busy or (FSettings=nil) or not FSettings.Enabled then Exit;
  if (FLink.DataSet<>nil) and (FLink.DataSet.State in dsEditModes) then
  begin Cells[1,1]:=SVittixMasterDetailFinishEdit; Exit end;
  try RefreshMasters except on E: Exception do begin { inline status and LastError } end end;
end;
procedure TVittixDBGridDetailView.Configure(Grid: TDBGrid; Settings: TVittixMasterDetailSettings;
  Load: TVittixLoadDetailsEvent; const Accept: TFunc<Boolean>);
begin
  FGrid:=Grid; FSettings:=Settings; FLoad:=Load; FAccept:=Accept;
  FLink.DataSource:=Grid.DataSource; Font.Assign(Grid.Font);
  DefaultRowHeight:=Max(MulDiv(24,Grid.CurrentPPI,96),Canvas.TextHeight('Wg')+6);
  ColWidths[0]:=MulDiv(22,Grid.CurrentPPI,96);
  InvalidateRows;
end;
procedure TVittixDBGridDetailView.CaptureColumns;
var I,N: Integer; C: TColumn;
begin
  N:=0; for I:=0 to FGrid.Columns.Count-1 do if FGrid.Columns[I].Visible then Inc(N);
  if (N<1) or (N>64) then raise EVittixMasterDetailError.Create('Master-detail requires 1..64 visible master columns');
  SetLength(FNames,N); SetLength(FTitles,N); SetLength(FWidths,N); N:=0;
  for I:=0 to FGrid.Columns.Count-1 do begin C:=FGrid.Columns[I]; if not C.Visible then Continue;
    FNames[N]:=C.FieldName; FTitles[N]:=C.Title.Caption; FWidths[N]:=C.Width; Inc(N) end;
end;
function TVittixDBGridDetailView.EncodeKey(const Value: Variant): string;
var Kind: Integer;
begin
  Kind:=VarType(Value) and varTypeMask;
  if FIntegerKey then
  begin
    if not (Kind in [varSmallint,varInteger,varShortInt,varByte,varWord,varLongWord,varInt64]) then
      raise EVittixMasterDetailError.Create('An exact integer master key is required');
    Result:='i:'+IntToStr(Int64(Value));
  end
  else begin
    if not VarIsStr(Value) then raise EVittixMasterDetailError.Create('A string master key is required');
    Result:='s:'+string(Value);
  end;
end;
function PaintText(Field: TField): string;
begin
  Result:=TVittixDBGridRenderer.CellDisplayText(Field);
  if Length(Result)>4096 then begin SetLength(Result,4096);
    if (Ord(Result[4096])>=$D800) and (Ord(Result[4096])<=$DBFF) then SetLength(Result,4095) end;
end;
procedure TVittixDBGridDetailView.Build;
var D: TDataSet; Key: TField; Saved, CurrentRow: TBookmark; StartToken, Revision: UInt64;
  View: string; Seen,I: Integer; M: TVittixMasterSnapshot; Code: string; Accepted: Boolean;
  procedure CheckSource;
  begin
    if (FScanSource<>D) or (FLink.DataSet<>D) or not D.Active or (D.State<>dsBrowse) or
      (FRevision<>Revision) or (FJournal=nil) or FJournal.Pending or
      (FJournal.Token<>StartToken) or (CurrentViewKey<>View) or
      (D.CompareBookmarks(CurrentRow,D.Bookmark)<>0) then
    begin InvalidateRows; raise EVittixMasterDetailError.Create('Master context changed during refresh') end;
  end;
begin
  D:=FLink.DataSet;
  if (D=nil) or not D.Active then raise EVittixMasterDetailError.Create('Open a master dataset first');
  if D.State<>dsBrowse then raise EVittixMasterDetailError.Create('Finish editing before refreshing master-detail');
  if not ((D.ClassType=TClientDataSet) or
    (D.ClassType.QualifiedClassName='FireDAC.Comp.Client.TFDMemTable')) then
    raise EVittixMasterDetailError.Create('Master-detail requires a native ClientDataSet or FDMemTable');
  AttachJournal(D); View:=CurrentViewKey;
  if (FJournal=nil) or FJournal.Pending or (View='') then
    raise EVittixMasterDetailError.Create('An independent tracked native master view is required');
  Key:=D.FindField(FSettings.KeyField);
  if (Key=nil) or (Key.FieldKind<>fkData) then raise EVittixMasterDetailError.Create('Choose a stored master KeyField');
  FIntegerKey:=TVittixMutationJournal.NativeInteger(Key);
  if not FIntegerKey and (Key.ClassType<>TStringField) and (Key.ClassType<>TWideStringField) then
    raise EVittixMasterDetailError.Create('Master keys must be native stored integers or strings');
  CaptureColumns; StartToken:=FJournal.Token; Revision:=FRevision; FViewKey:=View;
  Saved:=nil; Seen:=0; FScanSource:=D; D.FreeNotification(Self);
  try
    Saved:=D.GetBookmark; D.DisableControls;
    try
      D.First;
      while not D.Eof do begin
        Inc(Seen); if Seen>FSettings.MaxMasters then raise EVittixMasterDetailError.Create('Master row limit exceeded');
        CurrentRow:=Copy(D.Bookmark);
        Accepted:=True; if Assigned(FAccept) then Accepted:=FAccept();
        CheckSource;
        if Accepted then begin
          if Key.IsNull then raise EVittixMasterDetailError.Create('Null master keys are not supported');
          M:=TVittixMasterSnapshot.Create; FMasters.Add(M);
          if FIntegerKey then M.Key:=Key.AsLargeInt else M.Key:=Key.AsString;
          Code:=EncodeKey(M.Key);
          if FIndex.ContainsKey(Code) then raise EVittixMasterDetailError.Create('Duplicate master keys are not supported');
          FIndex.Add(Code,FMasters.Count-1); M.Bookmark:=Copy(D.Bookmark); SetLength(M.Cells,Length(FNames));
          for I:=0 to High(FNames) do begin M.Cells[I]:=PaintText(D.FindField(FNames[I])); CheckSource end;
        end;
        if (FScanSource<>D) or (FLink.DataSet<>D) or not D.Active or (D.State<>dsBrowse) or
          (FRevision<>Revision) then raise EVittixMasterDetailError.Create('Master context changed during refresh');
        D.Next;
      end;
    finally
      if FScanSource=D then begin
        try
          // Never restore a positional bookmark across a filter/sort/rebind or
          // mutation that occurred in application display/filter callbacks.
          if (Saved<>nil) and D.Active and (D.State=dsBrowse) and (FLink.DataSet=D) and
            (FJournal<>nil) and not FJournal.Pending and (FJournal.Token=StartToken) and
            (FRevision=Revision) and (CurrentViewKey=View) then begin
            if not D.BookmarkValid(Saved) then raise EVittixMasterDetailError.Create('Master bookmark expired');
            D.GotoBookmark(Saved);
          end;
        finally D.EnableControls end;
      end;
    end;
    if (FScanSource<>D) or (FLink.DataSet<>D) or (FJournal=nil) or FJournal.Pending or
      (FJournal.Token<>StartToken) or (FRevision<>Revision) or (CurrentViewKey<>View) then
      raise EVittixMasterDetailError.Create('Master context changed during refresh');
    FToken:=StartToken; FViewKey:=View;
  finally
    if FScanSource=D then begin D.FreeBookmark(Saved); D.RemoveFreeNotification(Self); FScanSource:=nil end;
  end;
end;
procedure TVittixDBGridDetailView.RefreshMasters;
begin
  if Busy then raise EVittixMasterDetailError.Create('Master-detail is busy');
  FTimer.Enabled:=False; ClearSnapshot; FLastError:=''; FDirty:=False; FBuilding:=True;
  try
    try Build; FValid:=True; Inc(FBuildCount); FillRows;
    except on E: Exception do begin ClearSnapshot; SetError(E.Message); Cells[1,1]:=Format(SVittixMasterDetailError,[E.Message]); raise end end;
  finally FBuilding:=False; NotifyIdle end;
end;
function TVittixDBGridDetailView.FindMaster(const Key: Variant): Integer;
begin
  if not SnapshotCurrent then begin InvalidateRows; raise EVittixMasterDetailError.Create('Refresh the master-detail view before expanding rows') end;
  if not FIndex.TryGetValue(EncodeKey(Key),Result) then raise EVittixMasterDetailError.Create('Master key is not in the current view');
end;
procedure TVittixDBGridDetailView.ExpandMaster(const Key: Variant);
var Index,I,J,Count: Integer; M: TVittixMasterSnapshot; Candidate: TVittixDetailSnapshot;
  Data: TClientDataSet; Revision, DetailToken: UInt64; D: TDataSet;
  DetailJournal: TVittixMutationJournal; DetailView, DetailViewAfter: string;
begin
  if Busy then raise EVittixMasterDetailError.Create('Master-detail is busy');
  Candidate:=nil; Data:=nil; Index:=-1;
  try
    Index:=FindMaster(Key); M:=FMasters[Index]; if M.Details<>nil then Exit;
    if not Assigned(FLoad) then raise EVittixMasterDetailError.Create('Assign OnLoadDetails before expanding a master');
    FLoading:=True; Revision:=FRevision; D:=FLink.DataSet; FScanSource:=D; D.FreeNotification(Self);
    try
      Data:=TClientDataSet.Create(nil); FLoad(FGrid,M.Key,Data);
      if (FScanSource<>D) or (FLink.DataSet<>D) or (FRevision<>Revision) or not SnapshotCurrent then
        raise EVittixMasterDetailError.Create('Master context changed while loading details');
      if not Data.Active or (Data.State<>dsBrowse) then raise EVittixMasterDetailError.Create('The loader must return an active detail dataset in browse state');
      DetailJournal:=TVittixMutationJournal.Acquire(Data);
      if (DetailJournal=nil) or not DetailJournal.ViewKey(DetailView) or not DetailJournal.HooksIntact then
        raise EVittixMasterDetailError.Create('The loader must supply independent detail records');
      DetailToken:=DetailJournal.Token;
      if (Data.FieldCount<1) or (Data.FieldCount>64) then raise EVittixMasterDetailError.Create('Details require 1..64 fields');
      Count:=Data.RecordCount;
      if (Count>FSettings.MaxDetailRows) or (Count>FSettings.MaxExpandedRows-ExpandedRows) then
        raise EVittixMasterDetailError.Create('Expanded detail row limit exceeded');
      Candidate:=TVittixDetailSnapshot.Create; SetLength(Candidate.Titles,Data.FieldCount);
      for I:=0 to Data.FieldCount-1 do Candidate.Titles[I]:=Data.Fields[I].DisplayLabel;
      SetLength(Candidate.Rows,Count); Data.First; I:=0;
      while not Data.Eof do begin
        if I>=Count then raise EVittixMasterDetailError.Create('Detail dataset changed while reading');
        SetLength(Candidate.Rows[I],Data.FieldCount);
        for J:=0 to Data.FieldCount-1 do begin
          Candidate.Rows[I][J]:=PaintText(Data.Fields[J]);
          if not Data.Active or (Data.State<>dsBrowse) or (DetailJournal.Token<>DetailToken) or
            DetailJournal.Pending or not DetailJournal.HooksIntact then
            raise EVittixMasterDetailError.Create('Detail state changed while reading');
        end;
        Inc(I); Data.Next;
      end;
      if (I<>Count) or (FRevision<>Revision) or not SnapshotCurrent or
        not DetailJournal.ViewKey(DetailViewAfter) or (DetailViewAfter<>DetailView) or
        (DetailJournal.Token<>DetailToken) or DetailJournal.Pending then
        raise EVittixMasterDetailError.Create('Detail context changed while reading');
      M.Details:=Candidate; Candidate:=nil; FErrorMaster:=-1; FLastError:=''; Hint:=''; FillRows;
    finally
      if FScanSource=D then begin D.RemoveFreeNotification(Self); FScanSource:=nil end;
      Data.Free; Candidate.Free; Data:=nil; Candidate:=nil; FLoading:=False;
      if FDirty then InvalidateRows;
      NotifyIdle;
    end;
    if not SnapshotCurrent then raise EVittixMasterDetailError.Create('Master context changed while releasing details');
  except on E: Exception do begin if FValid then FErrorMaster:=Index; SetError(E.Message); raise end end;
end;
procedure TVittixDBGridDetailView.CollapseMaster(const Key: Variant);
var Index: Integer;
begin if Busy then raise EVittixMasterDetailError.Create('Master-detail is busy');
  Index:=FindMaster(Key); FreeAndNil(FMasters[Index].Details); FillRows end;
procedure TVittixDBGridDetailView.CollapseAll;
var M: TVittixMasterSnapshot;
begin if Busy then raise EVittixMasterDetailError.Create('Master-detail is busy');
  for M in FMasters do FreeAndNil(M.Details); if FValid then FillRows end;
procedure TVittixDBGridDetailView.ReloadDetails(const Key: Variant);
begin CollapseMaster(Key); ExpandMaster(Key) end;
procedure TVittixDBGridDetailView.ToggleMaster(Index: Integer);
var R: TVittixMasterDetailRow; Key: Variant;
begin
  if not FValid or (Index<0) or (Index>=FRows.Count) then Exit;
  R:=FRows[Index]; if R.Kind<>vmdMaster then Exit; Key:=FMasters[R.MasterIndex].Key;
  if FMasters[R.MasterIndex].Details=nil then ExpandMaster(Key) else CollapseMaster(Key);
end;
function TVittixDBGridDetailView.IsExpanded(const Key: Variant): Boolean;
var Index: Integer;
begin Result:=False; if not SnapshotCurrent then Exit;
  if FIndex.TryGetValue(EncodeKey(Key),Index) then Result:=FMasters[Index].Details<>nil end;
function TVittixDBGridDetailView.MasterKey(Index: Integer): Variant;
begin Result:=FMasters[Index].Key end;
function TVittixDBGridDetailView.GetVisibleCount: Integer;
begin Result:=FRows.Count end;
function TVittixDBGridDetailView.GetMasterCount: Integer;
begin Result:=FMasters.Count end;
function TVittixDBGridDetailView.GetExpandedCount: Integer;
var M: TVittixMasterSnapshot;
begin Result:=0; for M in FMasters do if M.Details<>nil then Inc(Result) end;
function TVittixDBGridDetailView.GetExpandedRows: Integer;
var M: TVittixMasterSnapshot;
begin Result:=0; for M in FMasters do if M.Details<>nil then Inc(Result,Length(M.Details.Rows)) end;
function TVittixDBGridDetailView.GetDetailRow(Index: Integer): TVittixMasterDetailRow;
begin Result:=FRows[Index] end;
procedure TVittixDBGridDetailView.FillRows;
var M: TVittixMasterSnapshot; R: TVittixMasterDetailRow; I,J,N: Integer; Values: TArray<string>;
begin
  FUpdating:=True;
  try
    FRows.Clear; N:=Length(FNames);
    for I:=0 to FMasters.Count-1 do begin
      M:=FMasters[I]; R:=Default(TVittixMasterDetailRow); R.Kind:=vmdMaster; R.MasterIndex:=I; FRows.Add(R);
      if M.Details=nil then Continue;
      N:=Max(N,Length(M.Details.Titles)); R.Kind:=vmdDetailHeader; FRows.Add(R);
      if Length(M.Details.Rows)=0 then begin R.Kind:=vmdEmpty; FRows.Add(R) end
      else for J:=0 to High(M.Details.Rows) do begin R.Kind:=vmdDetail; R.DetailIndex:=J; FRows.Add(R) end;
    end;
    ColCount:=Max(2,N+1); RowCount:=Max(2,FRows.Count+1);
    for J:=1 to ColCount-1 do begin
      Cells[J,0]:=''; ColWidths[J]:=120;
      if J<=Length(FTitles) then begin Cells[J,0]:=FTitles[J-1]; ColWidths[J]:=FWidths[J-1] end;
    end;
    for I:=0 to FRows.Count-1 do begin
      R:=FRows[I]; M:=FMasters[R.MasterIndex]; Values:=nil; Cells[0,I+1]:='';
      case R.Kind of
        vmdMaster: begin Values:=M.Cells; if M.Details=nil then Cells[0,I+1]:='+' else Cells[0,I+1]:='-' end;
        vmdDetailHeader: Values:=M.Details.Titles;
        vmdDetail: Values:=M.Details.Rows[R.DetailIndex];
      end;
      for J:=1 to ColCount-1 do begin
        if J<=Length(Values) then Cells[J,I+1]:=Values[J-1] else Cells[J,I+1]:='';
      end;
      if R.Kind=vmdEmpty then Cells[1,I+1]:=SVittixNoDetailRecords;
    end;
    if FRows.Count=0 then Cells[1,1]:=SVittixNoMasterRecords;
  finally FUpdating:=False end;
  Invalidate;
end;
function TVittixDBGridDetailView.NavigateRow(Index: Integer): Boolean;
var D: TDataSet; Bookmark: TBookmark;
begin
  Result:=False;
  if Busy or (Index<0) or (Index>=FRows.Count) then Exit;
  if not SnapshotCurrent then begin InvalidateRows; Exit end;
  D:=FLink.DataSet; Bookmark:=Copy(FMasters[FRows[Index].MasterIndex].Bookmark);
  if not D.BookmarkValid(Bookmark) then begin InvalidateRows; Exit end;
  FNavigating:=True;
  try D.GotoBookmark(Bookmark); Result:=SnapshotCurrent;
  finally FNavigating:=False; if FDirty then InvalidateRows; NotifyIdle end;
end;
function TVittixDBGridDetailView.SelectCell(ACol, ARow: Longint): Boolean;
begin
  Result:=inherited SelectCell(ACol,ARow);
  if Result and not FUpdating and (ARow>0) and FValid then Result:=NavigateRow(ARow-1);
end;
procedure TVittixDBGridDetailView.MouseDown(Button: TMouseButton; Shift: TShiftState; X,Y: Integer);
var C,R: Longint;
begin
  inherited;
  if Button<>mbLeft then Exit;
  MouseToCell(X,Y,C,R); FLastMouseGutter:=C=0;
  if (ssDouble in Shift) or (C<>0) or (R<1) or (R>FRows.Count) then Exit;
  try
    if Row<>R then Row:=R else if not NavigateRow(R-1) then Exit;
    ToggleMaster(R-1);
  except on E: Exception do SetError(E.Message) end;
end;
procedure TVittixDBGridDetailView.DblClick;
begin
  inherited;
  if FLastMouseGutter then Exit;
  if Row>0 then try ToggleMaster(Row-1) except on E: Exception do SetError(E.Message) end;
end;
procedure TVittixDBGridDetailView.CMWantSpecialKey(var Message: TMessage);
begin inherited; if Message.WParam=VK_RETURN then Message.Result:=1 end;
procedure TVittixDBGridDetailView.KeyDown(var Key: Word; Shift: TShiftState);
var K: Variant; Handler: TKeyEvent;
begin
  if not ((Key in [VK_RETURN,VK_SPACE,VK_LEFT,VK_RIGHT]) and (Shift=[]) and FValid and
    (Row>0) and (Row<=FRows.Count) and (FRows[Row-1].Kind=vmdMaster)) then
  begin inherited; Exit end;
  if Assigned(OnKeyDown) then OnKeyDown(Self,Key,Shift);
  if not (Key in [VK_RETURN,VK_SPACE,VK_LEFT,VK_RIGHT]) then
  begin
    if Key<>0 then begin Handler:=OnKeyDown; OnKeyDown:=nil;
      try inherited KeyDown(Key,Shift) finally OnKeyDown:=Handler end end;
    Exit;
  end;
  if (Key=0) or (Shift<>[]) or not FValid or (Row<1) or (Row>FRows.Count) then Exit;
  if FRows[Row-1].Kind<>vmdMaster then Exit;
  K:=FMasters[FRows[Row-1].MasterIndex].Key;
  try
    case Key of
      VK_RETURN,VK_SPACE: begin Key:=0; ToggleMaster(Row-1) end;
      VK_RIGHT: begin Key:=0; ExpandMaster(K) end;
      VK_LEFT: begin Key:=0; CollapseMaster(K) end;
    end;
  except on E: Exception do SetError(E.Message) end;
end;
procedure TVittixDBGridDetailView.DrawCell(ACol, ARow: Longint; ARect: TRect; AState: TGridDrawState);
var R: TRect; Flags: Cardinal; Header: Boolean; Text: string;
begin
  Header:=(ARow=0) or (FValid and (ARow>0) and (ARow<=FRows.Count) and
    (FRows[ARow-1].Kind=vmdDetailHeader));
  Canvas.Font.Assign(Font);
  Canvas.Brush.Color:=TVittixStylePalette.WindowColor(Self);
  Canvas.Font.Color:=TVittixStylePalette.TextColor(Self);
  if Header then Canvas.Brush.Color:=TVittixStylePalette.FaceColor(Self)
  else if gdSelected in AState then 
  begin
    Canvas.Brush.Color:=TVittixStylePalette.SelectionColor(Self);
    Canvas.Font.Color:=TVittixStylePalette.SelectionTextColor(Self);
  end;
  Canvas.FillRect(ARect); R:=ARect; InflateRect(R,-4,-2);
  Flags:=DT_SINGLELINE or DT_VCENTER or DT_END_ELLIPSIS or DT_NOPREFIX;
  if UseRightToLeftReading then Flags:=Flags or DT_RTLREADING;
  Text:=Cells[ACol,ARow];
  if (ACol=0) and FValid and (ARow>0) and (ARow<=FRows.Count) and
    (FRows[ARow-1].Kind=vmdMaster) and (FRows[ARow-1].MasterIndex=FErrorMaster) then
  begin Text:='!'; Canvas.Font.Color:=TVittixStylePalette.ErrorColor(Self) end;
  Winapi.Windows.DrawText(Canvas.Handle,PChar(Text),Length(Text),R,Flags);
end;

end.
