unit Vittix.DBGrid.Controller.AutoPersist;

interface

uses
  System.Classes,
  System.SysUtils,
  Vcl.ExtCtrls,
  Vittix.DBGrid.Layout,
  Vittix.DBGrid.Controller.State,
  Vittix.DBGrid.Controller.Persistence;

type
  /// <summary>Raised when an automatic layout save failed (disk full,
  /// read-only target, ...). The exception is swallowed afterwards: auto-save
  /// runs on dataset close and grid destruction and must never raise there.
  /// Exceptions from the handler itself are swallowed too.</summary>
  TVittixLayoutAutoSaveErrorEvent = procedure(Sender: TObject;
    const FileName: string; E: Exception) of object;

  // Decides when the runtime layout is loaded and saved (AutoSaveLayout).
  // Serialization and file access belong to TVittixControllerPersistence.
  TVittixControllerAutoPersist = class
  private
    FOwner: TComponent; // the controller: owns the timer, is the event Sender
    FState: TVittixControllerState;
    FPersistence: TVittixControllerPersistence;
    FCapture: TProc<TVittixDBGridLayoutState>;
    FApply: TProc<TVittixDBGridLayoutState>;
    FPrepareColumns: TProc;

    FAutoSaveLayout: Boolean;
    FPersistTriggers: TVittixPersistTriggers;
    FLayoutSchemaVersion: Integer;
    FAutoSaveDebounceMs: Cardinal;
    FLayoutRestored, FLayoutDirty, FAutoPersistBusy: Boolean;
    FLayoutSnapshot, FLastPersisted: TBytes;
    FBaselineLayout: TVittixDBGridLayoutState;
    FAutoSaveTimer: TTimer;
    FOnLayoutAutoSaveError: TVittixLayoutAutoSaveErrorEvent;

    function CanAutoPersist(AAllowDestroying: Boolean = False): Boolean;
    function CaptureLayoutBytes: TBytes;
    procedure RefreshLayoutSnapshot;
    function TryAutoLoadLayout: Boolean;
    function TryAutoSaveLayout: Boolean;
    procedure RestartAutoSaveTimer;
    procedure AutoSaveTimerExpired(Sender: TObject);
    procedure ApplyLayoutGuarded(State: TVittixDBGridLayoutState);
  public
    constructor Create(AOwner: TComponent; AState: TVittixControllerState;
      APersistence: TVittixControllerPersistence;
      const ACapture, AApply: TProc<TVittixDBGridLayoutState>;
      const APrepareColumns: TProc);
    destructor Destroy; override;

    procedure AutoPersistOnOpen;
    procedure AutoPersistOnClose;
    procedure SyncAutoPersistAfterManualLoad(AFromFile: Boolean;
      const ASourceFile: string);
    procedure NotifyLayoutDirty;
    procedure NotifyGridDestroying;
    procedure ApplyBaselineLayout;
    procedure StopTimer;

    property AutoSaveLayout: Boolean read FAutoSaveLayout write FAutoSaveLayout;
    property PersistTriggers: TVittixPersistTriggers
      read FPersistTriggers write FPersistTriggers;
    property LayoutSchemaVersion: Integer
      read FLayoutSchemaVersion write FLayoutSchemaVersion;
    property AutoSaveDebounceMs: Cardinal
      read FAutoSaveDebounceMs write FAutoSaveDebounceMs;
    property LayoutRestored: Boolean read FLayoutRestored;
    property OnLayoutAutoSaveError: TVittixLayoutAutoSaveErrorEvent
      read FOnLayoutAutoSaveError write FOnLayoutAutoSaveError;
  end;

implementation

uses
  Winapi.Windows;

constructor TVittixControllerAutoPersist.Create(AOwner: TComponent;
  AState: TVittixControllerState; APersistence: TVittixControllerPersistence;
  const ACapture, AApply: TProc<TVittixDBGridLayoutState>;
  const APrepareColumns: TProc);
begin
  inherited Create;
  FOwner := AOwner;
  FState := AState;
  FPersistence := APersistence;
  FCapture := ACapture;
  FApply := AApply;
  FPrepareColumns := APrepareColumns;
  FPersistTriggers := VITTIX_DEFAULT_PERSIST_TRIGGERS;
  FLayoutSchemaVersion := VITTIX_DEFAULT_LAYOUT_SCHEMA_VERSION;
  FAutoSaveDebounceMs := VITTIX_DEFAULT_AUTOSAVE_DEBOUNCE_MS;
end;

destructor TVittixControllerAutoPersist.Destroy;
begin
  FreeAndNil(FAutoSaveTimer);
  FreeAndNil(FBaselineLayout);
  inherited;
end;

procedure TVittixControllerAutoPersist.StopTimer;
begin
  if Assigned(FAutoSaveTimer) then FAutoSaveTimer.Enabled := False;
end;

// AAllowDestroying: TComponent.Destroying marks every owned component
// csDestroying BEFORE their BeforeDestruction runs (form teardown), so the
// final destroy-time save must not reject that state.
function TVittixControllerAutoPersist.CanAutoPersist(AAllowDestroying: Boolean): Boolean;
begin
  Result := FAutoSaveLayout and Assigned(FState.Grid) and
    not (csDesigning in FState.Grid.ComponentState) and
    not (csLoading in FState.Grid.ComponentState) and
    (AAllowDestroying or not (csDestroying in FState.Grid.ComponentState));
end;

// Only a capture with at least one named column counts: an empty capture
// (closed dataset, dynamic columns already gone) must never overwrite a file.
function TVittixControllerAutoPersist.CaptureLayoutBytes: TBytes;
var
  State: TVittixDBGridLayoutState;
  Mem: TBytesStream;
  Storage: IVittixDBGridLayoutStorage;
begin
  Result := nil;
  if not Assigned(FState.Grid) then Exit;
  State := TVittixDBGridLayoutState.Create;
  try
    FCapture(State);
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

procedure TVittixControllerAutoPersist.RefreshLayoutSnapshot;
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
procedure TVittixControllerAutoPersist.SyncAutoPersistAfterManualLoad(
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

procedure TVittixControllerAutoPersist.ApplyLayoutGuarded(State: TVittixDBGridLayoutState);
var
  WasUpdating: Boolean;
begin
  // ApplyLayout ends with FState.Updating := False; keep an outer
  // DataSourceChanged guard intact.
  WasUpdating := FState.Updating;
  FState.Updating := False;
  try
    FApply(State);
  finally
    FState.Updating := WasUpdating;
  end;
end;

// False = a layout file exists but could not be read (never overwrite it).
function TVittixControllerAutoPersist.TryAutoLoadLayout: Boolean;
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

function TVittixControllerAutoPersist.TryAutoSaveLayout: Boolean;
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
          try FOnLayoutAutoSaveError(FOwner, Target, E) except end;
      end;
    end;
  finally
    FAutoPersistBusy := False;
  end;
end;

procedure TVittixControllerAutoPersist.AutoPersistOnOpen;
begin
  FLayoutRestored := False;
  FLayoutDirty := False;
  FLayoutSnapshot := nil;
  FLastPersisted := nil;
  if not CanAutoPersist or (FState.Grid.Columns.Count = 0) then Exit;

  FPrepareColumns();
  FreeAndNil(FBaselineLayout); // baseline BEFORE the saved user state loads
  FBaselineLayout := TVittixDBGridLayoutState.Create;
  FCapture(FBaselineLayout);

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

procedure TVittixControllerAutoPersist.AutoPersistOnClose;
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

procedure TVittixControllerAutoPersist.NotifyGridDestroying;
begin
  if Assigned(FAutoSaveTimer) then FAutoSaveTimer.Enabled := False; // flush
  if FLayoutRestored and CanAutoPersist(True) and
     ((vptOnDestroy in FPersistTriggers) or
      (FLayoutDirty and (vptOnColumnChange in FPersistTriggers))) then
    TryAutoSaveLayout;
  FLayoutRestored := False;
end;

procedure TVittixControllerAutoPersist.NotifyLayoutDirty;
begin
  if not FLayoutRestored or FState.Updating or FAutoPersistBusy or
     not CanAutoPersist then Exit;
  FLayoutDirty := True;
  RefreshLayoutSnapshot;
  if vptOnColumnChange in FPersistTriggers then
    RestartAutoSaveTimer;
end;

procedure TVittixControllerAutoPersist.RestartAutoSaveTimer;
begin
  if FAutoSaveDebounceMs = 0 then
  begin
    TryAutoSaveLayout;
    Exit;
  end;
  if FAutoSaveTimer = nil then
  begin
    FAutoSaveTimer := TTimer.Create(FOwner);
    FAutoSaveTimer.Enabled := False;
    FAutoSaveTimer.OnTimer := AutoSaveTimerExpired;
  end;
  FAutoSaveTimer.Enabled := False; // restart the window
  FAutoSaveTimer.Interval := FAutoSaveDebounceMs;
  FAutoSaveTimer.Enabled := True;
end;

procedure TVittixControllerAutoPersist.AutoSaveTimerExpired(Sender: TObject);
begin
  FAutoSaveTimer.Enabled := False;
  if FLayoutRestored and FLayoutDirty and CanAutoPersist then
    TryAutoSaveLayout;
end;

procedure TVittixControllerAutoPersist.ApplyBaselineLayout;
begin
  if Assigned(FBaselineLayout) then ApplyLayoutGuarded(FBaselineLayout);
end;

end.
