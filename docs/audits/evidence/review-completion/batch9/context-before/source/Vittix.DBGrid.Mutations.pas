unit Vittix.DBGrid.Mutations;

interface

uses System.Classes, System.SysUtils, System.Generics.Collections, Data.DB;

type
  TVittixMutationKind = (vmInsert, vmUpdate, vmDelete, vmCancel);
  TVittixMutationCell = record
    Name: string;
    FieldClass: TClass;
    DataType: TFieldType;
    Stored, IsNull, IntegerValue: Boolean;
    Value: Int64;
  end;
  TVittixMutationRow = record
    Bookmark: TBookmark;
    Cells: TArray<TVittixMutationCell>;
  end;
  TVittixCommittedMutation = record
    Kind: TVittixMutationKind;
    Token: UInt64;
    Certain: Boolean;
    OldRow, NewRow: TVittixMutationRow;
  end;

  // Native CDS only. A dataset-owned journal survives consumers and wrappers
  // that have captured its event methods. It never owns a grid or controller.
  TVittixMutationJournal = class(TComponent)
  private type
    TSubscription = record
      Owner: TComponent;
      Handler: TNotifyEvent;
      ID: UInt64;
    end;
  private
    FData: TDataSet;
    FSubscribers: TList<TSubscription>;
    FNextID, FToken: UInt64;
    FLast: TVittixCommittedMutation;
    FOld: TVittixMutationRow;
    FHasOld, FInsert, FPending: Boolean;
    FBeforeCount: Integer;
    FOnPostError, FOnDeleteError: TDataSetErrorEvent;
    FBeforeEdit, FAfterInsert, FBeforePost, FAfterPost: TDataSetNotifyEvent;
    FBeforeDelete, FAfterDelete, FBeforeCancel, FAfterCancel: TDataSetNotifyEvent;
    procedure PostError(Data: TDataSet; E: EDatabaseError; var Action: TDataAction);
    procedure DeleteError(Data: TDataSet; E: EDatabaseError; var Action: TDataAction);
    procedure BeforeEdit(Data: TDataSet);
    procedure AfterInsert(Data: TDataSet);
    procedure BeforePost(Data: TDataSet);
    procedure AfterPost(Data: TDataSet);
    procedure BeforeDelete(Data: TDataSet);
    procedure AfterDelete(Data: TDataSet);
    procedure BeforeCancel(Data: TDataSet);
    procedure AfterCancel(Data: TDataSet);
    function Snapshot: TVittixMutationRow;
    procedure Publish(Kind: TVittixMutationKind; Certain: Boolean);
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    class function Acquire(Data: TDataSet): TVittixMutationJournal; static;
    class function NativeInteger(Field: TField): Boolean; static;
    procedure AbandonPending;
    procedure Subscribe(Consumer: TComponent; Handler: TNotifyEvent);
    procedure Unsubscribe(Consumer: TComponent);
    function HooksIntact: Boolean;
    property Pending: Boolean read FPending;
    property Token: UInt64 read FToken;
    property Last: TVittixCommittedMutation read FLast;
  end;

implementation

uses Datasnap.DBClient;

function SameError(const A, B: TDataSetErrorEvent): Boolean;
begin
  Result := (TMethod(A).Code = TMethod(B).Code) and
    (TMethod(A).Data = TMethod(B).Data);
end;

function SameEvent(const A, B: TDataSetNotifyEvent): Boolean;
begin
  Result := (TMethod(A).Code = TMethod(B).Code) and
    (TMethod(A).Data = TMethod(B).Data);
end;

class function TVittixMutationJournal.NativeInteger(Field: TField): Boolean;
var K: TClass;
begin
  K := Field.ClassType;
  Result := (Field.FieldKind = fkData) and
    ((K = TSmallintField) or (K = TIntegerField) or (K = TWordField) or
     (K = TLongWordField) or (K = TAutoIncField) or (K = TShortintField) or
     (K = TByteField) or (K = TLargeintField));
end;

class function TVittixMutationJournal.Acquire(Data: TDataSet): TVittixMutationJournal;
var I: Integer;
begin
  Result := nil;
  // Descendants can redefine Post, bookmark and buffer semantics.
  if (Data = nil) or (Data.ClassType <> TClientDataSet) then Exit;
  for I := 0 to Data.ComponentCount - 1 do
    if Data.Components[I] is TVittixMutationJournal then
      Exit(TVittixMutationJournal(Data.Components[I]));
  Result := TVittixMutationJournal.Create(Data);
end;

constructor TVittixMutationJournal.Create(AOwner: TComponent);
begin
  inherited;
  FSubscribers := TList<TSubscription>.Create;
  FData := AOwner as TDataSet;
  FOnPostError := FData.OnPostError;
  FOnDeleteError := FData.OnDeleteError;
  FData.OnPostError := PostError;
  FData.OnDeleteError := DeleteError;
  FBeforeEdit := FData.BeforeEdit;
  FAfterInsert := FData.AfterInsert;
  FBeforePost := FData.BeforePost;
  FAfterPost := FData.AfterPost;
  FBeforeDelete := FData.BeforeDelete;
  FAfterDelete := FData.AfterDelete;
  FBeforeCancel := FData.BeforeCancel;
  FAfterCancel := FData.AfterCancel;
  FData.BeforeEdit := BeforeEdit;
  FData.AfterInsert := AfterInsert;
  FData.BeforePost := BeforePost;
  FData.AfterPost := AfterPost;
  FData.BeforeDelete := BeforeDelete;
  FData.AfterDelete := AfterDelete;
  FData.BeforeCancel := BeforeCancel;
  FData.AfterCancel := AfterCancel;
end;

destructor TVittixMutationJournal.Destroy;
begin
  if Assigned(FData) and not (csDestroying in FData.ComponentState) then
  begin
    if SameError(FData.OnPostError, PostError) then FData.OnPostError := FOnPostError;
    if SameError(FData.OnDeleteError, DeleteError) then FData.OnDeleteError := FOnDeleteError;
    if SameEvent(FData.BeforeEdit, BeforeEdit) then FData.BeforeEdit := FBeforeEdit;
    if SameEvent(FData.AfterInsert, AfterInsert) then FData.AfterInsert := FAfterInsert;
    if SameEvent(FData.BeforePost, BeforePost) then FData.BeforePost := FBeforePost;
    if SameEvent(FData.AfterPost, AfterPost) then FData.AfterPost := FAfterPost;
    if SameEvent(FData.BeforeDelete, BeforeDelete) then FData.BeforeDelete := FBeforeDelete;
    if SameEvent(FData.AfterDelete, AfterDelete) then FData.AfterDelete := FAfterDelete;
    if SameEvent(FData.BeforeCancel, BeforeCancel) then FData.BeforeCancel := FBeforeCancel;
    if SameEvent(FData.AfterCancel, AfterCancel) then FData.AfterCancel := FAfterCancel;
  end;
  FreeAndNil(FSubscribers);
  inherited;
end;

function TVittixMutationJournal.HooksIntact: Boolean;
begin
  Result := SameError(FData.OnPostError, PostError) and
    SameError(FData.OnDeleteError, DeleteError) and
    SameEvent(FData.BeforeEdit, BeforeEdit) and
    SameEvent(FData.AfterInsert, AfterInsert) and
    SameEvent(FData.BeforePost, BeforePost) and
    SameEvent(FData.AfterPost, AfterPost) and
    SameEvent(FData.BeforeDelete, BeforeDelete) and
    SameEvent(FData.AfterDelete, AfterDelete) and
    SameEvent(FData.BeforeCancel, BeforeCancel) and
    SameEvent(FData.AfterCancel, AfterCancel);
end;

procedure TVittixMutationJournal.Subscribe(Consumer: TComponent; Handler: TNotifyEvent);
var S: TSubscription;
begin
  Unsubscribe(Consumer);
  if FNextID = High(UInt64) then raise EInvalidOp.Create('Mutation subscription exhausted');
  Inc(FNextID);
  S.Owner := Consumer; S.Handler := Handler; S.ID := FNextID;
  FSubscribers.Add(S);
  Consumer.FreeNotification(Self);
end;

procedure TVittixMutationJournal.Unsubscribe(Consumer: TComponent);
var I: Integer;
begin
  if FSubscribers = nil then Exit;
  for I := FSubscribers.Count - 1 downto 0 do
    if FSubscribers[I].Owner = Consumer then FSubscribers.Delete(I);
  Consumer.RemoveFreeNotification(Self);
end;

procedure TVittixMutationJournal.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited;
  if Operation = opRemove then Unsubscribe(AComponent);
end;

function TVittixMutationJournal.Snapshot: TVittixMutationRow;
var I: Integer; Field: TField;
begin
  Result := Default(TVittixMutationRow);
  if not FData.Active or FData.IsEmpty then Exit;
  Result.Bookmark := FData.Bookmark;
  SetLength(Result.Cells, FData.FieldCount);
  for I := 0 to FData.FieldCount - 1 do
  begin
    Field := FData.Fields[I];
    Result.Cells[I].Name := Field.FieldName;
    Result.Cells[I].FieldClass := Field.ClassType;
    Result.Cells[I].DataType := Field.DataType;
    Result.Cells[I].Stored := (Field.FieldKind = fkData) and
      (Field.ClassType.UnitName = 'Data.DB');
    // Never invoke custom getters merely because an unrelated field is used.
    if not Result.Cells[I].Stored then Continue;
    Result.Cells[I].IsNull := Field.IsNull;
    Result.Cells[I].IntegerValue := NativeInteger(Field);
    if Result.Cells[I].IntegerValue and not Field.IsNull then
      Result.Cells[I].Value := Field.AsLargeInt;
  end;
end;

procedure TVittixMutationJournal.Publish(Kind: TVittixMutationKind; Certain: Boolean);
var SnapshotSubscribers: TArray<TSubscription>; S, Current: TSubscription;
  Live: Boolean;
  Failure: TObject;
begin
  FLast.Kind := Kind;
  if Kind <> vmCancel then
  begin
    if FToken = High(UInt64) then Certain := False else Inc(FToken);
  end;
  FLast.Token := FToken;
  FLast.Certain := Certain and HooksIntact and not FData.ControlsDisabled;
  FPending := False;
  FHasOld := False;
  FOld := Default(TVittixMutationRow);
  Failure := nil;
  SnapshotSubscribers := FSubscribers.ToArray;
  for S in SnapshotSubscribers do
  begin
    Live := False;
    for Current in FSubscribers do
      if Current.ID = S.ID then begin Live := True; Break end;
    if Live then
      try
        S.Handler(Self);
      except
        // Notify every consumer even if one fallback scan fails. Retain the
        // first exception using the RTL synchronization ownership pattern.
        if Failure = nil then Failure := AcquireExceptionObject;
      end;
  end;
  if Failure <> nil then raise Failure;
end;

procedure TVittixMutationJournal.AbandonPending;
begin
  FPending := False;
  FHasOld := False;
  FOld := Default(TVittixMutationRow);
end;

procedure TVittixMutationJournal.PostError(Data: TDataSet; E: EDatabaseError;
  var Action: TDataAction);
begin
  try
    if Assigned(FOnPostError) then FOnPostError(Data, E, Action);
  except
    AbandonPending;
    raise;
  end;
  if Action <> daRetry then FPending := False;
end;

procedure TVittixMutationJournal.DeleteError(Data: TDataSet; E: EDatabaseError;
  var Action: TDataAction);
begin
  try
    if Assigned(FOnDeleteError) then FOnDeleteError(Data, E, Action);
  except
    AbandonPending;
    raise;
  end;
  if Action <> daRetry then AbandonPending;
end;

procedure TVittixMutationJournal.BeforeEdit(Data: TDataSet);
begin
  if Assigned(FBeforeEdit) then FBeforeEdit(Data);
  AbandonPending;
  try
    FOld := Snapshot;
    FHasOld := Length(FOld.Bookmark) > 0;
  except AbandonPending end;
  FInsert := False;
end;

procedure TVittixMutationJournal.AfterInsert(Data: TDataSet);
begin
  FHasOld := False;
  FInsert := True;
  if Assigned(FAfterInsert) then FAfterInsert(Data);
end;

procedure TVittixMutationJournal.BeforePost(Data: TDataSet);
begin
  if Assigned(FBeforePost) then FBeforePost(Data);
  FPending := True;
  FBeforeCount := FData.RecordCount;
  FInsert := FData.State = dsInsert;
end;

procedure TVittixMutationJournal.AfterPost(Data: TDataSet);
var Certain: Boolean;
begin
  FLast := Default(TVittixCommittedMutation);
  Certain := FPending;
  try
    FLast.NewRow := Snapshot;
    Certain := Certain and (Length(FLast.NewRow.Bookmark) > 0);
    if FInsert then
      Certain := Certain and (FData.RecordCount = FBeforeCount + 1)
    else
    begin
      FLast.OldRow := FOld;
      Certain := Certain and FHasOld and (FData.RecordCount = FBeforeCount) and
        (Length(FOld.Bookmark) = Length(FLast.NewRow.Bookmark));
      if Certain then Certain := (FData.CompareBookmarks(FOld.Bookmark, FLast.NewRow.Bookmark) = 0);
    end;
  except Certain := False end;
  try
    if FInsert then Publish(vmInsert, Certain) else Publish(vmUpdate, Certain);
  finally
    if Assigned(FAfterPost) then FAfterPost(Data);
  end;
end;

procedure TVittixMutationJournal.BeforeDelete(Data: TDataSet);
begin
  if Assigned(FBeforeDelete) then FBeforeDelete(Data);
  AbandonPending;
  try
    FOld := Snapshot;
    FHasOld := Length(FOld.Bookmark) > 0;
  except AbandonPending end;
  FBeforeCount := FData.RecordCount;
  FPending := True;
end;

procedure TVittixMutationJournal.AfterDelete(Data: TDataSet);
begin
  FLast := Default(TVittixCommittedMutation);
  FLast.OldRow := FOld;
  try
    Publish(vmDelete, FPending and FHasOld and
      (FData.RecordCount = FBeforeCount - 1));
  finally
    if Assigned(FAfterDelete) then FAfterDelete(Data);
  end;
end;

procedure TVittixMutationJournal.BeforeCancel(Data: TDataSet);
begin
  if Assigned(FBeforeCancel) then FBeforeCancel(Data);
  FPending := True;
end;

procedure TVittixMutationJournal.AfterCancel(Data: TDataSet);
begin
  FLast := Default(TVittixCommittedMutation);
  try
    Publish(vmCancel, FPending);
  finally
    if Assigned(FAfterCancel) then FAfterCancel(Data);
  end;
end;

end.
