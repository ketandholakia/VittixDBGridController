unit Vittix.DBGrid.Controller.DataLink;

interface

uses System.SysUtils, Data.DB;

type
  // Dispatch only. Dataset/engine ownership and refresh policy stay with the
  // facade. Clear callbacks before native teardown can disconnect the source.
  TVittixControllerDataLink = class(TDataLink)
  private
    FActiveChanged, FDataSetChanged: TProc;
    FScrolled: TProc<Integer>;
    FRecordChanged: TProc<TField>;
  protected
    procedure ActiveChanged; override;
    procedure DataSetChanged; override;
    procedure DataSetScrolled(Distance: Integer); override;
    procedure RecordChanged(Field: TField); override;
  public
    constructor Create(const AActiveChanged, ADataSetChanged: TProc;
      const AScrolled: TProc<Integer>; const ARecordChanged: TProc<TField>);
    destructor Destroy; override;
  end;

implementation

constructor TVittixControllerDataLink.Create(const AActiveChanged,
  ADataSetChanged: TProc; const AScrolled: TProc<Integer>;
  const ARecordChanged: TProc<TField>);
begin
  inherited Create;
  FActiveChanged := AActiveChanged;
  FDataSetChanged := ADataSetChanged;
  FScrolled := AScrolled;
  FRecordChanged := ARecordChanged;
end;

destructor TVittixControllerDataLink.Destroy;
begin
  FActiveChanged := nil;
  FDataSetChanged := nil;
  FScrolled := nil;
  FRecordChanged := nil;
  inherited;
end;

procedure TVittixControllerDataLink.ActiveChanged;
begin
  inherited;
  if Assigned(FActiveChanged) then FActiveChanged();
end;

procedure TVittixControllerDataLink.DataSetChanged;
begin
  inherited;
  if Assigned(FDataSetChanged) then FDataSetChanged();
end;

procedure TVittixControllerDataLink.DataSetScrolled(Distance: Integer);
begin
  if Assigned(FScrolled) then FScrolled(Distance);
end;

procedure TVittixControllerDataLink.RecordChanged(Field: TField);
begin
  inherited;
  if Assigned(FRecordChanged) then FRecordChanged(Field);
end;

end.
