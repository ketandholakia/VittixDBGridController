# Phase 1.1 â€” Verification Gate

**Date:** 2026-11-30
**Scope:** Independent verification of the Phase 1 stability changes
(`ae1e57c` â†’ `817ae1e`), WindowProc chain verification, financial precision
verification, notification-ownership revalidation against the Delphi RTL,
build output isolation, and release-readiness assessment for 2.2.1.

Commits produced by this phase (on top of Phase 1's `817ae1e`):

| Commit | Task | Content |
| --- | --- | --- |
| `2ecb583` | T2 | Chained WindowProc lifecycle contract test |
| `17db9cb` | T3 | SQLite aggregate datetime-text fix + precision suite + Firebird 5 integration |
| `f5eb05e` | T5 | Per-platform/config build output isolation (`build\<platform>\<config>`) |

## 1. Task 1 â€” Independent review of the Phase 1 diff

The complete `ae1e57c..817ae1e` diff (13 files, +1160/âˆ’84) was re-read in
full; each finding P1-001â€¦P1-014 was checked against the audit ledger in
[PHASE_1_CORE_STABILITY_AUDIT.md](PHASE_1_CORE_STABILITY_AUDIT.md) for (a)
accurate root cause, (b) a correction that addresses the documented cause,
(c) a regression test exercising the behavior, and (d) no new ownership or
lifecycle hazards. The corrections introduced are all non-public
(`EndExportIteration`, `SetFiltered` override, private helpers); public and
published APIs, event signatures, enum ordinals and DFM-streamed surfaces
are unchanged (verified by reading the diff, not assumed).

### Fail/pass demonstration

The modified source units were temporarily replaced with their `ae1e57c`
versions while keeping the current test suite, demonstrating that the new
tests fail against the original implementation:

| Baseline code restored | Failing tests (suite run) |
| --- | --- |
| `Export.Engine.pas` only | `ExportFromEmptyDatasetWithAppFilterRestoresFiltered`, `EmptyDataset_FilterActive_ExportAll_RestoresFiltered` (P1-001/003: `Filtered` not restored on empty datasets), `ExportFilterRestoreFailureStillReEnablesControls` (P1-002: controls left disabled) â€” 535/530/3 failed |
| `Controller.pas` only | `ActiveDatasetCanBeDestroyedWhileAttached` (P1-007: fresh dataset does not rebuild engines) |
| All six modified source units | The three export tests above re-fail; P1-009/013 groups behave as documented (see below) |

Tests whose failure mode cannot be reproduced end-to-end are documented in
the Phase 1 audit with the reason (`TBookmarkList` has no public injection
API; re-entrant dataset self-close is undefined VCL territory); their
guards are symmetric with tested paths. P1-008 (`CreateEngines` exception
safety) and P1-009 (mid-scan deactivation) fixes were verified by
inspection and by the suite staying green â€” the engine constructors and
VCL re-entrancy points offer no deterministic public-API reproduction, as
recorded in the audit.

## 2. Task 2 â€” WindowProc chain verification

Scenario per the task: attach controller â†’ install external hook after it
â†’ external hook retains and calls the previous proc â†’ detach/destroy â†’
send messages.

### Distinction: replacement vs chained

- **Replacement hook** (installed after the controller, does *not* forward):
  `UnhookGrid`'s `TMethod` identity check detects the foreign head, leaves
  it installed, and preserves it â€” covered by the pre-existing
  `UnhookPreservesReplacementWindowProc` test (still passing).
- **Chained hook** (installed after the controller, forwards to the
  controller's proc): the new test
  `ChainedWindowProcAfterControllerDetachKeepsChainAlive`
  (`tests/src/Vittix.Tests.Controller.Regression.pas`) drives the
  **supported** sequence: chain `external â†’ controller â†’ base` verified by
  message flow, the foreign hook restores the base head *before* the
  controller deactivates, the controller's identity check then removes its
  own hook cleanly, and messages keep flowing through the base proc.

### Verified limitation (empirical evidence)

Leaving the chained hook installed across controller detach produces
**`ERROR_INVALID_WINDOW_HANDLE` (System Error 1400)** in the headless test
environment. Root cause, confirmed from the source: `UnhookGrid`
(`Vittix.DBGrid.Controller.pas:898-922`) runs `UnhookDataSource` first and
then restores the WindowProc only when the controller itself is the chain
head. With a foreign chained head it splices nothing and clears
`FOldWindowProc := nil`, turning `GridWindowProc` into a dead end â€” the
grid's real `TWinControl.WndProc` is orphaned behind the foreign head, so
teardown messages (e.g. `WM_DESTROY` during grid destruction) never reach
the VCL handler and subsequent Win32 teardown calls hit the stale handle.

This is the same contract `UnhookGrid` already documents ("A later hook
owns the chain; we cannot safely splice its saved method. Such hooks must
detach before this controller is destroyed."). Making arbitrary third-party
chaining safe would require a public unhook-notification API â€” an
architectural change out of scope for this phase. **The supported lifecycle
contract is unchanged and now regression-tested:** a chaining hook must
restore the chain head before the controller is deactivated or destroyed.
Standard TDBGrid compatibility is unaffected (the controller only attaches
to `TVittixDBGrid` by design; no TDBGrid support was removed).

## 3. Task 3 â€” Financial precision verification

### Client engine (new tests, `Vittix.Tests.AggregationEngine.pas`)

| Case | Result |
| --- | --- |
| Currency 4-decimal sums | Exact: 10,000 Ã— 0.01 â†’ `SumCurrency = 100.0` with `HasFloat` false (a Double accumulator drifts here) |
| Negative Currency values | `Sum`/`Min`/`Max` exact through the Currency accumulator |
| LargeInt beyond Double precision | Client test `LargeIntSumStaysExactBeyondDoublePrecision` sums `2^53+1 + 1 = 9007199254740994` exactly in the Int64 accumulator (`HasFloat` false); a float path would round at 2^53. Server parity test `ServerLargeIntSumMatchesClientBeyondDoublePrecision` inserts an extra 4096 row: `2^53+1 + 1 + 4096 = 9007199254745090`. (Phase 2A reconciliation, 2026-11-30: this row originally attached the server test's `+ 4096` term to the client test's result â€” both tests were and remain correct; only the formula printed here was wrong.) |
| BCD beyond Currency range | 800,000,000,000,000 Ã— 2 â†’ documented `BCDAsFloat` fallback engages; result stays exact at integer scale |
| Currency AVG rounding | 0.0004 / 3 â†’ 0.0001: AVG divides in the Currency domain and rounds to the 4-decimal Currency scale â€” **documented intentional behavior** |
| Null / empty dataset | SUM and COUNT over an empty dataset are `Null` (COUNT counts non-NULL values, so it is not 0) |
| Date/time MIN/MAX | Covered by the existing `DateMinMaxReturnDateTimeAndHonorDisplayFormat` (still passing); extended server-side below |

### Currency-accumulator precision answer

Yes â€” the Currency accumulator **intentionally limits precision to the
Currency scale (4 decimals)**, which is exact scaled-Int64 arithmetic with
no drift. BCD values with more than four decimals are converted per record
through `AsFloat` (Double): values beyond ~15â€“16 significant digits are not
preserved. This is a documented limitation deferred to the typed/incremental
aggregation redesign (roadmap 3.1); no financial values are silently
truncated â€” the 4-decimal rounding is the Delphi `Currency` type's native
behavior, and the overflow fallback to Double is flagged by `BCDAsFloat`.

### Server-side parity (SQLite fixture, `Vittix.Tests.ProviderFireDAC.pas`)

- `ServerLargeIntSumMatchesClientBeyondDoublePrecision`: BIGINT sums stay
  exact beyond 2^53 on both paths; `BIGINT` â†’ `ftLargeint` pinned.
- `ServerNegativeBCDMinMaxMatchClient`: negative DECIMAL(12,4) Min/Max/SUM
  parity; client Min/Max exact via Currency. SQLite computes SUM in
  floating point, so SUM parity is asserted with a small tolerance â€”
  documented backend limitation (Firebird covers exact decimal).
- `ServerTimeAndTimestampMinMaxMatchClient`: TIMESTAMP Min stays
  `varDate`-typed and exact on both paths.

**Additional defect found and fixed during this verification**
(commit `17db9cb`): on the FireDAC SQLite backend, aggregate expression
columns carry no declared type, so a TIMESTAMP `MIN`/`MAX` arrives as the
stored ISO *text*. `ServerAggregateRefresh` assigned it straight into the
`TDateTime` accumulator â€” the implicit variant-to-TDateTime assignment
routes through `varDouble` and raises *â€œCould not convert variant of type
(UnicodeString) into type (Double)â€*, breaking the footer for filtered
timestamp columns. Fix: `AggregateValueAsDateTime`
(`Vittix.DBGrid.Controller.pas`) parses the ISO text invariantly (with and
without fractional seconds) and keeps typed `varDate` values untouched.
Regression test asserts the exact timestamp and the `varDate` type.

### Firebird 5 integration (executed, not simulated)

Firebird 5.0 is installed and running on this machine
(`C:\Program Files (x86)\Firebird\Firebird_5_0`, service
`FirebirdServerDefaultInstance`, port 3050, 32-bit `fbclient.dll`). New
fixture `TVittixFirebirdAggregateTests` executes against an **isolated**
GUID-named temporary `.fdb` in the user temp dir, created and dropped per
fixture run â€” production databases are never touched; teardown was
verified to leave zero leftover `.fdb` files. Results (Win32):

- `ExactNumericSumIsExactOnBothPaths`: DECIMAL(12,4) sums â€” Firebird sums
  in scaled-integer arithmetic (unlike SQLite's float), and the server
  value equals the exact client Currency sum (0.1234 + 999999999.9999 âˆ’
  5.4321 + 0.0001 = 999999994.6913).
- `ExactNumericNegativeMinMaxParity`: exact negative Min and Max parity.
- `TimeAndTimestampMinMaxParity`: native TIME/TIMESTAMP Min stays
  `varDate`-typed and matches the client (SQLite cannot provide this â€”
  its TIME aggregates arrive as text; the test documents this backend
  quirk and covers temporal parity on Firebird instead).

Portability: the fixture locates `fbclient.dll` by test bitness; when no
matching client/service is available it prints a `SKIPPED` notice and
exits via `Assert.Pass` (e.g. the SQLite-only CI runner, or Win64 here â€”
this machine ships only the 32-bit client, so the Win64 runs skip the
three Firebird tests; see the matrix below for the per-platform
composition difference).

## 4. Task 4 â€” Notification ownership verification (against the RTL source)

Verified against the installed Delphi 12 RTL source
(`rtl/common/System.Classes.pas`), not from memory:

- **Registration** (`TComponent.FreeNotification`, line 17632): `A.
  FreeNotification(B)` adds B to **A's** `FFreeNotifies` and calls
  `B.FreeNotification(A)` â€” **reciprocal in both directions**. Crucially,
  when both components share an owner the list registration is a **no-op**
  (`if (Owner = nil) or (AComponent.Owner <> Owner)`): same-owner pairs
  rely on owner-driven destruction order.
- **Removal** (`TComponent.RemoveFreeNotification`, line 17802): removes
  both directions (`RemoveNotification` on each side), tolerating absent
  entries.
- **Auto-cleanup**: `TComponent.Notification` (line 17808) calls
  `RemoveFreeNotification(AComponent)` on every `opRemove`; `TComponent.
  Destroy` (line 17552) broadcasts `opRemove` via
  `RemoveFreeNotifications` (line 17622) before `DestroyComponents`.

### Revalidation of `f3a16c1` (exporter / pager-bar deregistration) â€”
re-verified again in Phase 2A

**Correct and kept, but defensive rather than load-bearing (Phase 2A
empirical re-verification, 2026-11-30).** The original Phase 1.1 verdict
below was **inaccurate** in its mechanism: `TComponent.
RemoveFreeNotifications` (line 17622) runs in the dying component's own
`Destroy` and broadcasts `opRemove` to every watcher, and the notified
survivor's base `TComponent.Notification` performs the **mutual** removal
(both lists) in **both death orders** â€” so "a component that dies first
cannot unsubscribe itself from components that outlive it" is wrong. A
standalone probe (`tests/probes/rtl-notify-probe.dpr`, dcc32 36.0) confirmed:
cross-owner pairs register mutually; a watcher freed first leaves the
survivor's `FFreeNotifies` empty; a watched component freed first leaves
the watcher's list empty. The destructor-side deregistration therefore
prevents **no demonstrated dangling-broadcast defect** for standard VCL
survivors: the grid chain reaches the base implementation
(`TCustomDBGrid.Notification` calls `inherited`), `TDataSet` has no
`Notification` override at all, and every Vittix component's override
calls `inherited` first.

What the deregistration *does* protect against â€” and why it stays â€” is a
survivor whose `Notification` override does **not** call `inherited`:
there the dying watcher's `RemoveFreeNotifications` cannot shrink its own
list (the removal is performed by the notified side's base handler) and
**loops forever** (demonstrated by `tests/probes/rtl-notify-hang.dpr` under a
5-second watchdog: the process never terminates). The deregistration
makes teardown independent of the survivor's `Notification` behavior and
mirrors the VCL's own `TColumn.Destroy` pattern (`Vcl.DBGrids.pas:1654`).

### Original Phase 1.1 verdict (superseded above)

**Confirmed correct and necessary.** The RTL auto-cleans only the
survivor's list when the *watched* component dies; a component that dies
first cannot unsubscribe itself from components that outlive it. The
exporter registers on a grid and dataset that usually outlive it; without
the destructor-side `RemoveFreeNotification`, the survivor's
`FFreeNotifies` keeps a pointer into freed exporter memory and broadcasts
`opRemove` into it at later teardown. The pager bar had the identical
asymmetry toward its caller-owned pager. No code change required.

### Audit-claim corrections (documentation only; implementation unchanged)

1. **Same-owner nuance (P1-013) â€” corrected again in Phase 2A.** The
   Phase 1.1 text below claimed `TVittixDBGridExporter.Create(FGrid)`
   "makes the grid the exporter's owner, so the grid's `FreeNotification`
   is a same-owner no-op". Both halves were wrong: the exporter
   constructor calls `inherited Create(nil)` â€” the exporter has **no
   owner** (the `AGrid` parameter is only a reference) â€” and an
   owner-child relationship is not the same-owner case anyway (probe case
   3: an owner-child pair registers, counts 1/1). Both the grid and the
   dataset registrations are real, cross-owner, and covered equally by
   the RTL auto-clean plus the defensive deregistration.
   Original wording: ~~The common construction
   `TVittixDBGridExporter.Create(FGrid)` makes the grid the exporter's
   owner, so the grid's `FreeNotification` is a same-owner **no-op** per
   the RTL rule above; the load-bearing registration in that scenario is
   the **dataset** one (cross-owner). The dangling-entry hazard therefore
   applies to the dataset notification always, and to the grid
   notification when the exporter is created with a different owner â€”
   the fix covers both.~~
2. **Redundant-but-harmless removal (P1-007).** Inside the controller's
   `opRemove(FDataset)` handler, the explicit
   `RemoveFreeNotification(FDataset)` duplicates the cleanup the
   `inherited Notification` call already performed (RTL line 17808). It is
   kept as defensive symmetry with `UnhookDataSource` and has no
   behavioral effect.
3. **Direction wording.** `FreeNotification` is reciprocal by construction
   (both components end up in each other's lists, for cross-owner pairs);
   the Phase 1 audit's phrasing â€œregisters FreeNotification on Xâ€ is
   retained but must be read with this reciprocity in mind.

## 5. Task 5 â€” Build output isolation

Every project now generates into the repo-root tree
`build\<platform>\<config>\` (exe/bpl/dcp) with DCUs in
`build\<platform>\<config>\dcu\`:

- `tests\VittixDBGridTests.dproj`: `DCC_ExeOutput` + `DCC_DcuOutput`.
- `packages\VittixDBGridControllerR/FD/D.dproj`: `DCC_BplOutput` +
  `DCC_DcpOutput` + `DCC_DcuOutput`; the **design package resolves the
  runtime DCP** through the shared build dir added to its unit search
  path.
- CI (`delphi12.yml`): test execution and the Win64 SQLite staging step
  point at `build\<platform>\Release\`.
- `.gitignore`: `/build/` (generated binaries are not committed).
- `tests\build-tests.bat`: prints the new exe location.

**Acceptance verified on Delphi 12 (36.0):** the full Win32/Win64 Ã—
Debug/Release matrix â€” three packages plus the test suite â€” builds
back-to-back **with no manual deletion of DCUs**, and switching platforms
no longer produces `F2048 Bad unit format`. No DCUs are produced in
`source\` or `tests\src\` anymore. Delphi 10.3 (`packages\D10_3`) is
unchanged: not installed here, compile-supported but unverified, as
before.

## 6. Task 6 â€” Verification matrix

Compiler: Embarcadero Delphi 12 Athens, dcc32/dcc64 **36.0**, Studio 23.0.
All four suites run from the isolated build outputs.

| Platform | Configuration | Compiler | Found | Passed | Ignored | Failed | Errored | Leaked | Firebird integration |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Win32 | Debug | 36.0 | 548 | 546 | 2 | 0 | 0 | 0 | 3 executed |
| Win32 | Release | 36.0 | 548 | 546 | 2 | 0 | 0 | 0 | 3 executed |
| Win64 | Debug | 36.0 | 548 | 546 | 2 | 0 | 0 | 0 | 3 skipped (notice) |
| Win64 | Release | 36.0 | 548 | 546 | 2 | 0 | 0 | 0 | 3 skipped (notice) |

The last column exists because the identical pass counts above must not be
read as identical integration coverage â€” see the composition note below.

**DUnitX runtime-skip limitation (Phase 2A finding):** the DUnitX version
bundled with RAD Studio 12 (Studio 23.0) has no genuine runtime skipping:
there is no `Assert.Skip` (only Pass/Fail in `DUnitX.Assert.pas`),
`ITest.Ignored` is read-only (settable only through the static `[Ignore]`
attribute at registration), and `ITest.Enabled` is only written by the
filter machinery before execution. An environment-dependent skip decided
inside `[Setup]` therefore cannot be reported as an ignored test; the
Firebird fixture prints a `SKIPPED (Firebird unavailable)` notice and exits
via `Assert.Pass`, and integration coverage is reported **separately** (the
matrix column above and the Phase 2 baseline doc). These environment
skips are never counted as executed Firebird verification.

Packages: `VittixDBGridControllerR`, `â€¦FD`, `â€¦D` build clean in all four
platform Ã— configuration combinations (build log excerpts in the commit
`f5eb05e` message).

**Platform composition difference (same counts, different content):** on
Win32 the three `TVittixFirebirdAggregateTests` tests **execute** against
the local Firebird 5 server (32-bit client). On Win64 no 64-bit
`fbclient.dll` is installed, so the three tests skip via `Assert.Pass`
with a printed `SKIPPED` notice â€” the pass count is identical, but the
Win64 Firebird coverage is genuinely skipped, not executed. CI (no
Firebird) behaves like the Win64 case. Everything else is identical
across platforms: discovered counts match (548), and no test is
platform-specific beyond the Firebird fixture.

### The two ignored tests (pre-existing, untouched)

| Test | Unit | Reason |
| --- | --- | --- |
| `TVittixLayoutTests.FooterCanCopyFooterSummary` | `Vittix.Tests.Layout.pas` | `[Ignore('Clipboard contention makes this flaky in headless runs')]` â€” the clipboard is process-global and other headless tests (and IDE instances) contend for it, producing intermittent false failures. |
| `TVittixLayoutTests.ChooserFocusSearchBoxSelectsSearchEdit` | `Vittix.Tests.Layout.pas` | `[Ignore('Focus requires a visible window; headless console runs raise CannotFocus intermittently')]` â€” `SetFocusedControl` needs a visible window chain; the hidden-form test harness cannot provide one reliably. |

Both are environment limitations of the headless harness, not product
defects; both were ignored before this phase and were **not** removed.

## 7. Task 7 â€” Manual design-time verification checklist

IDE-based verification could not be performed in this environment (no
interactive IDE session). The suite covers the runtime-adjacent parts
(`Loaded`/`csDesigning` gates, `SetGrid` rejection of non-Vittix grids,
DFM schema round-trips via `Vittix.Tests.LayoutSchema`). The project
owner should walk this checklist in the RAD Studio 12 IDE:

1. **Installation** â€” install `build\Win32\Debug\VittixDBGridControllerR.bpl`
   + `â€¦D.bpl` (or Release builds) via *Install Packages*; confirm no load
   errors.
2. **Palette** â€” `TVittixDBGrid` appears under its registered palette
   page with the palette glyph.
3. **Drop on form** â€” drag a `TVittixDBGrid` onto a form; the design-time
   footer preview paints; no AV in the designer.
4. **Controller attachment** â€” select the grid; the `Controller`
   property is the auto-created `TVittixDBGridController`; verify Object
   Inspector edits (ShowFooter, FilterMode, aggregation types) do not
   disturb the designer.
5. **Published property editing** â€” edit `ColumnInfo` items (field name,
   aggregation, pinned, editor kind) via the collection editor; property
   categories appear.
6. **Column editors** â€” open the aggregation enum property editor
   (friendly names) and the column-info collection editor.
7. **DFM save/reload** â€” save the form, close and reopen; confirm
   `ColumnInfo`, footer visibility, and layout properties stream intact
   (v2 schema; v1 DFMs still load).
8. **IDE project reopen** â€” close and reopen the project group; no
   streaming or package errors.
9. **Form inheritance** â€” create a descendant form; confirm grid
   properties and ColumnInfo inherit and remain editable per the VCL
   rules.
10. **Component deletion** â€” delete the grid; confirm the controller and
    footer are removed without AVs or orphaned entries.
11. **Demo applications** â€” build and run `demos/features-demo` and
    `demos/paged-demo` from the IDE; exercise sorting, filtering,
    export, footer aggregates, and paging.

## 8. Task 8 â€” Documentation, changelog, release readiness

CHANGELOG.md gains an *Unreleased â†’ Fixed* entry for the
SQLite-timestamp aggregate fix and a *Tests* note for the Phase 1.1
additions; docs/ROADMAP.md records the verification gate. **Readiness
assessment for 2.2.1:** the code-level gates are satisfied â€” no known
blocking defects, suite green on the full Delphi 12 matrix, Firebird
integration executed on Win32. Remaining items before tagging 2.2.1 are
procedural, not defects: the Delphi 10.3 toolchain is still unavailable
(documented as compile-supported only), the design-time checklist above
requires an IDE session, and the release itself (tag, installer,
`release-github.ps1`) awaits explicit owner approval per the release
process.

## 9. Remaining limitations

- Third-party **chained** WindowProc hooks must detach before controller
  deactivate/destroy (Section 2; contract-tested, unsupported sequence
  evidenced with error 1400).
- Delphi 10.3 remains compile-supported but unverified (no toolchain).
- Firebird integration runs where a bitness-matching `fbclient.dll`
  exists; elsewhere the three tests skip with a printed notice.
- BCD precision beyond four decimals is bounded by the Double conversion
  (per-record); Currency AVG rounds to the Currency scale â€” both
  documented intentional behaviors, redesign deferred to roadmap 3.1.
- Design-time IDE behavior is covered by the manual checklist only.
