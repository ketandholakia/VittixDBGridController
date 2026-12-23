# RTL verification probes

Standalone console programs used as evidence for the Phase 2A baseline
reconciliation of the Phase 1 / Phase 1.1 free-notification audit claims
(`docs/audits/PHASE_1_CORE_STABILITY_AUDIT.md` P1-013/P1-014 and
`docs/audits/PHASE_1_1_VERIFICATION_GATE.md` §4). They are **not** part of
the regression suite (the hang probe cannot be a test by construction); the
permanent regression coverage for the same semantics lives in
`tests/src/Vittix.Tests.Controller.Regression.pas`
(`FreeNotificationAutoCleanCoversWatcherDeathOrder`,
`FreeNotificationDistinguishesSameOwnerFromOwnerChild`).

## Building and running

With the Delphi 12 (Studio 23.0) command-line environment (`rsvars.bat`):

```
dcc32 -Q -B rtl-notify-probe.dpr
rtl-notify-probe.exe

dcc32 -Q -B rtl-notify-hang.dpr
rtl-notify-hang.exe   # expected NOT to terminate; run under a timeout
```

## What each probe shows (Delphi 12 Athens, RTL 36.0)

`rtl-notify-probe.exe` prints:

| Case | Observed | Meaning |
| --- | --- | --- |
| 1 cross-owner register | A=1 B=1 | cross-owner pairs register mutually |
| 2 same-owner no-op | A=0 B=0 | same-owner pairs do not register (the RTL no-op) |
| 3 owner-child | A=1 B=1 | owner-child pairs **do** register — owner-child is not the same-owner case |
| 4b watcher died first | A=0 | the dying watcher is unsubscribed by the RTL itself (survivor's base `TComponent.Notification` performs the mutual removal) |
| 5 watched died first | W=0 | the dying watched component is likewise auto-cleaned |
| 6 bad survivor died first | W=0 | even with a survivor that skips `inherited`, the standard watcher's base handler cleans both lists |

`rtl-notify-hang.exe` registers a component whose `Notification` override
does **not** call `inherited` and then frees the *watcher*: the watcher's
`TComponent.RemoveFreeNotifications` cannot shrink its own list (the
removal is performed by the notified side's base handler) and loops
forever. Run it under a watchdog; the process never terminates.

Together these pin the corrected audit semantics: the destructor-side
`RemoveFreeNotification` calls added in Phase 1 (exporter, pager bar) are
**defensive** — for standard VCL survivors the RTL auto-cleans both death
orders (no dangling broadcast is reachable), and the hazard the
deregistration actually guards against is the non-inherited-survivor
infinite loop demonstrated by the hang probe.

## Checkpoint B exact arithmetic and mapping probe

Build `ExactAggregationProbe.dproj` with Delphi 12 MSBuild for the desired
platform/configuration, then run:

```text
build\Win32\Release\probes\ExactAggregationProbe.exe benchmarks\results\checkpoint-b\prototype-Win32-Release.json
```

Outputs contain checks, observations, arithmetic-only timings, characterized
existing defects, and actual Firebird field/result mappings. `known-defect` is
an observation of an existing production limitation, not a claim of exactness.
The probe exits nonzero for failed checks/unexpected errors or an exact mapping
mismatch. Approximate Single/Double results are not compared as exact decimals.
A missing matching Firebird client is a SKIPPED event and does not count as real
integration coverage. Databases use synthetic bound values in a GUID-named temp
file and are deleted after connection teardown. Production databases are untouched.

The strict parser and bounded accumulator are test-only feasibility code. Default
TBcd parsing/division are not assumed safe financial policies. Production design
and owner decisions are in `docs/design/TYPED_AGGREGATION_DESIGN.md`.
