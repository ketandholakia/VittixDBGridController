program RtlNotifyHang;

{ Phase 2A / A3 evidence: when a component whose FFreeNotifies list contains a
  survivor whose Notification override does NOT call the base implementation
  is freed, TComponent.RemoveFreeNotifications cannot remove the entry (the
  removal is performed by the notified survivor's base handler) and loops
  forever. This is the actual failure mode the destructor-side
  RemoveFreeNotification calls guard against - NOT a silent dangling entry.
  Run with a timeout; the process is expected NOT to terminate. }

{$APPTYPE CONSOLE}

uses
  System.Classes;

type
  TBadSurvivor = class(TComponent)
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  end;

procedure TBadSurvivor.Notification(AComponent: TComponent; Operation: TOperation);
begin
  // deliberately no inherited call
end;

var
  W: TComponent;
  Bad: TBadSurvivor;
begin
  W := TComponent.Create(nil);
  Bad := TBadSurvivor.Create(nil);
  W.FreeNotification(Bad);
  Writeln('registered; freeing the watcher now (expected to hang)...');
  W.Free; // infinite loop inside TComponent.RemoveFreeNotifications
  Writeln('NOT REACHED');
end.
