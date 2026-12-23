program RtlNotifyProbe;

{ Phase 2A / A3 reconciliation probe: empirically verifies the Delphi 12 RTL
  free-notification semantics that the Phase 1 / 1.1 audit statements rely on.
  Not part of the product or the test suite - evidence for the documentation
  correction only. Compiled with dcc32 36.0 (Studio 23.0).

  Findings this probe pins (see docs/audits/PHASE_2_PERFORMANCE_BASELINE.md):
  1. Cross-owner pairs register mutually.
  2. Same-owner pairs do NOT register (nil lists) - the RTL no-op.
  3. Owner-child pairs DO register (owner-child is not "same owner").
  4. A dying watcher is unsubscribed from its survivors by the RTL itself
     (the survivor's base TComponent.Notification performs the mutual removal),
     provided the survivor's Notification chain reaches the base.
  5. A dying watched component is likewise auto-cleaned from the watcher.
  6. A survivor whose Notification override does not call inherited does not
     leave a dangling entry silently: if that survivor dies first, the watcher
     (standard TComponent) still cleans both lists; if the watcher dies first,
     TComponent.RemoveFreeNotifications cannot shrink its list and LOOPS
     FOREVER (demonstrated separately by rtl-notify-hang.dpr with a timeout). }

{$APPTYPE CONSOLE}

uses
  System.SysUtils,
  System.Classes,
  System.Rtti,
  System.Generics.Collections;

type
  TBadSurvivor = class(TComponent)
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  end;

procedure TBadSurvivor.Notification(AComponent: TComponent; Operation: TOperation);
begin
  // deliberately no inherited call
end;

function NotifyCount(const C: TComponent): Integer;
var
  Ctx: TRttiContext;
  F: TRttiField;
  V: TValue;
  L: TList<TComponent>;
begin
  Result := -1; // RTTI lookup failed
  F := Ctx.GetType(TComponent).GetField('FFreeNotifies');
  if F = nil then
    Exit;
  V := F.GetValue(C);
  if V.IsEmpty then
    Exit(0); // field is nil: zero registrations
  L := TList<TComponent>(V.AsObject);
  if L = nil then
    Result := 0
  else
    Result := L.Count;
end;

var
  O, A, B, W: TComponent;
  Bad: TBadSurvivor;
begin
  // Case 1: cross-owner pair, both nil-owner - mutual registration.
  A := TComponent.Create(nil);
  B := TComponent.Create(nil);
  A.FreeNotification(B);
  Writeln(Format('1 cross-owner register: A=%d B=%d (expect 1 1)',
    [NotifyCount(A), NotifyCount(B)]));
  A.Free;
  B.Free;

  // Case 2: same-owner pair - registration is a no-op (nil lists).
  O := TComponent.Create(nil);
  A := TComponent.Create(O);
  B := TComponent.Create(O);
  A.FreeNotification(B);
  Writeln(Format('2 same-owner no-op:    A=%d B=%d (expect 0 0)',
    [NotifyCount(A), NotifyCount(B)]));
  A.Free;
  B.Free;

  // Case 3: owner-child pair (A owns B) - registration happens.
  A := TComponent.Create(O);
  B := TComponent.Create(A);
  A.FreeNotification(B);
  Writeln(Format('3 owner-child:         A=%d B=%d (expect 1 1)',
    [NotifyCount(A), NotifyCount(B)]));
  A.Free; // frees owned B as well - single free, no double free

  // Case 4: watcher dies first (cross-owner) - RTL auto-cleans the survivor.
  A := TComponent.Create(nil);
  W := TComponent.Create(nil);
  A.FreeNotification(W);
  Writeln(Format('4a watcher registered: A=%d W=%d (expect 1 1)',
    [NotifyCount(A), NotifyCount(W)]));
  W.Free;
  Writeln(Format('4b watcher died first: A=%d (expect 0 - RTL auto-clean)',
    [NotifyCount(A)]));
  A.Free;

  // Case 5: watched dies first - RTL auto-cleans the watcher.
  A := TComponent.Create(nil);
  W := TComponent.Create(nil);
  A.FreeNotification(W);
  A.Free;
  Writeln(Format('5 watched died first:  W=%d (expect 0 - RTL auto-clean)',
    [NotifyCount(W)]));
  W.Free;

  // Case 6: a survivor that overrides Notification without calling inherited,
  // dying FIRST - the standard watcher's base handler still cleans both lists.
  Bad := TBadSurvivor.Create(nil);
  W := TComponent.Create(nil);
  Bad.FreeNotification(W);
  Bad.Free;
  Writeln(Format('6 bad survivor died first: W=%d (expect 0 - watcher base cleans)',
    [NotifyCount(W)]));
  W.Free;
  O.Free;

  Writeln('PROBE DONE');
end.
