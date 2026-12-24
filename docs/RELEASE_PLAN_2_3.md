# Proposed v2.3.0 release plan

Prepared 2026-12-02, Asia/Calcutta. Owner approved this plan in principle and
Stages1 and2. Stage1 inventory/preservation is complete. Owner-authorized Stage2
corrections and verification are complete for conditional owner review;support
scope/performance acceptance and later release gates remain open. Stage3 has not
started. See the [Stage2 report](releases/V2_3_0_RELEASE_STAGE_2_REPORT.md).

The [Stage1 report](releases/V2_3_0_RELEASE_STAGE_1_REPORT.md) records the actual
checkpoint. The [release blocker ledger](releases/V2_3_0_RELEASE_BLOCKER_LEDGER.md)
is the authoritative checklist for subsequent gates, superseding informal next-feature lists.
Export to VittixReport is **on hold by user direction** and is excluded from
this release. This plan authorizes no publishing, pushing or tagging.

## Target and scope

The latest local release tag is v2.2.0. Propose v2.3.0 for the accumulated fixes
and opt-in features since that tag, subject to the compatibility review below.
Use v2.3.0-rc.1 for the first release candidate. Do not assign a stable release
date until the required evidence and installer smoke tests are complete.

Include all relevant changes since v2.2.0, including the committed numerical,
filtering, scope, incremental aggregation and lifecycle work, controller
extraction, conditional formatting, grouping/subtotals, checkbox selection,
summary expressions, filter row and automatic runtime layout persistence
(`AutoSaveLayout`, `PersistTriggers`, `AutoSaveDebounceMs`, `LayoutSchemaVersion`,
`OnLayoutAutoSaveError`, `ApplyBaselineLayout` and 96-PPI width normalization;
implemented and documented in the README). Include currently uncommitted batches 16–19:
multi-line cells, master-detail rows, column band headers and raster PDF printing.
Review the full tag-to-candidate diff; the four newest features alone are not the
release scope. Keep the current source/provider/precision bounds for each feature.

Exclude VittixReport integration, searchable/vector/tagged PDF, hierarchical PDF
presentation, grouped editing and other documented future extensions. Record
these as deferred features, not missing release implementations. A verified bug
inside the advertised scope cannot be deferred merely by listing a limitation.

## Current evidence and gaps

- Historical HEAD is 7b50c5c, which commits review batches 1–15. Batches 16–19
  and their documentation, tests and evidence are still in the working tree.
- Batch 19 records 1445 discovered tests: 1443 passes and two existing ignores in
  each Win32/Win64 Debug/Release configuration, with 23 actual Firebird cases
  per configuration. Twenty matrix rebuilds and four demo rebuilds pass.
- These are verified implementation results, not final release certification.
  The [review tracker](audits/REVIEW_COMPLETION_TRACKER.md) still has open source/
  backend financial, bookmark, leak, scale, IDE, DPI and installation checks.
- Release files disagree: the installer script defaults to 2.1.0, Inno Setup to
  2.2.0, and runtime project metadata contains 1.1.0.0. Support statements also
  differ across README, CONTRIBUTING and installer documentation.
- Local CI configuration covers Release on Win32/Win64, not the full four-build
  final matrix. Its workflow does not itself enforce the actual Firebird evidence
  required by the local verification script. Its run history was not checked.
- Actual Delphi 10.3 and IDE/install smoke verification remain unproven. Compiler
  36.0 evidence alone must not be described as proof of a particular 12.x update.

## Ordered work and exit criteria

| Stage | Work | Required exit evidence |
| --- | --- | --- |
| 1. Preserve and review | Create a release-preparation branch, preserve batches 16–19, reconcile the full v2.2.0 diff, and map every open tracker item to a release task or an explicit out-of-scope contract. | Reviewable commits, complete change inventory and an open-blocker list. |
| 2. Close correctness and compatibility | Audit the supported numeric/backend paths, source admission, bookmarks, API/DFM/layout compatibility and recovery behavior. Fix confirmed defects with independent regressions. | No unresolved known wrong-result, data-loss or lifecycle defects within the supported scope; migration and source contracts reviewed. |
| 3. Verify lifecycle, scale and UI | Run leak/lifecycle stress, 10K/100K/1M benchmarks, DPI/style/keyboard smoke tests, IDE streaming and real application integration. | Retained logs, measurements and screenshots; failures resolved or support claims narrowed with a documented decision. |
| 4. Prepare release packaging | Reconcile version/support metadata, notes and migration guidance; build fresh payloads and test clean installation, upgrade and uninstall. | A complete, tested installer and source/demo bundle with hashes and correct versions. |
| 5. Freeze and validate candidate | Freeze the candidate source/version inputs and run the final four-configuration matrix plus package/demo/installer/PDF checks. | Candidate-specific source and artifact hashes, zero failures/errors, reviewed ignores, actual Firebird execution and no stale payloads. |
| 6. Candidate review and publication | Prepare the complete RC packet, review it in a real consumer application, fix RC issues and prepare the stable packet. | Explicit user approval of the exact commit, tag, notes and assets before any remote publication. |

### Stage 1: preserve changes and establish scope

- [x] Use a branch such as codex/release-2.3. Preserve the current work; do not
  reset/stash away the uncommitted features or replace their captured evidence.
- [x] Review and commit the four remaining feature batches with their tests,
  documentation and evidence. Keep release preparation changes reviewable.
- [x] Inventory all changes from local v2.2.0, including earlier B7/B8/B9/B9-A
  changes and batches 1–19. Separate historical findings from current blockers.
- [x] Build a requirement-to-evidence table from the open review tracker. Mark
  items implemented, verified, deferred or blocking; never equate implemented
  with verified. Link every deferred feature to its documented boundary.

Exit: reproducible source checkpoints and a finite, agreed release scope.

### Stage 2: correctness, compatibility and support claims

- [ ] Finish the supported-source/backend audit for legacy integral/Currency/BCD
  SUM/AVG, extrema, exact aggregation, selection, local/server filters, scoped
  exports and failed-result publication. Exercise overflow, nulls, precision
  boundaries, filter context changes, rejection, recovery and callback contracts.
- [x] Confirm actual Firebird 5 identities/totals/errors against independent
  expectations; do not treat a client-availability notice or SQLite affinity as
  proof of native financial behavior. Unsupported sources must reject safely.
- [x] Audit all scanning paths for bookmark/restore exceptions, balanced controls
  and protection against implicit posting of source edits.
- [ ] Compare public/published APIs and defaults with v2.2.0; load old DFM/layout
  files, inherited forms and persisted settings. Verify enum ordinals, new-unit
  package dependencies, and clean rebuild/upgrade instructions.
- [x] Keep v2.3.0 provisional. If the audit finds an intentional incompatible
  public contract, either preserve compatibility or propose v3.0.0 with migration
  instructions. Requiring dependent package rebuilds must be stated explicitly.
- [ ] Establish one support matrix: propose the verified Delphi 12 installation
  for Win32/Win64 runtime/tests, with Win32 IDE/installer payloads. Record the
  exact compiler/IDE update. Claim Delphi 12.2 specifically only after testing it.
- [ ] Test Delphi 10.3 on an actual compiler/IDE if it is to be advertised as
  supported. Otherwise explicitly mark those source projects experimental and
  exclude unverified compiled payloads; reconcile every public support statement.
- [ ] Resolve the existing financial production NO-GO through this audit and its
  remaining gates. Do not remove it merely because feature tests are green.

Exit: no known correctness/lifecycle release blockers and accurate compatibility
claims. Supported limits are explicit; unverified claims are not promoted.

### Stage 3: lifecycle, performance and user-visible integration

- [ ] Enable ReportMemoryLeaksOnShutdown in test applications with captured
  headless reporting. Repeat create/bind/rebind/open/close/destroy cycles with
  grouping, details, incremental aggregation, filter row, export and cancellation.
  Require no unexplained component leaks or monotonic handle/memory growth.
- [ ] Run Release 10K/100K/1M scenarios on Win32/Win64, recording elapsed time,
  peak memory, handles, dataset/provider configuration and result correctness.
  Compare matching existing baselines where available; investigate regressions
  before accepting them. Do not invent an absolute timing target or speedup.
- [ ] Cover sorting/filtering, full and incremental aggregation, scopes, export,
  paging and repeated lifecycle work. For bounded grouping/details/PDF, verify
  their limits/rejection paths rather than promise one-million-row projections.
- [ ] Test 100/125/150/200% DPI with native/light/dark appearance, keyboard/mouse,
  scrolling/frozen columns, filter drafts, grouping/details transitions, bands,
  multiline cells and PDF dialog cancellation. Capture reproducible defects.
- [ ] Install the design package in a disposable IDE profile, edit/stream new
  properties, reopen inherited forms, rebuild a consumer application and verify
  uninstall/teardown. Record any steps requiring the user's installed IDE.
- [ ] Run the feature demo interactively and validate one representative consumer
  application with its actual dataset/provider and saved layouts.

Exit: final lifecycle, resource, scalability and visual evidence; no unexplained
regressions in the release scope.

### Stage 4: versioning, documentation and installer

- [ ] Make the approved version consistent in installer defaults, Inno Setup,
  applicable project/resource metadata, README, release notes and artifact names.
  Avoid changing unrelated project metadata. Use one version input where practical.
- [ ] Consolidate Unreleased notes into a readable release summary, retaining
  numerical behavior changes and links to detailed evidence. Add upgrade steps:
  rebuild dependent packages, remove stale package outputs and check source paths.
- [ ] State the bounded grouping/details/selection/incremental contracts and the
  raster-only PDF limitation. Keep VittixReport listed as on hold.
- [ ] Update CONTRIBUTING and docs to reference the actual workflow/support
  matrix; distinguish local verification from observed CI runs.
- [ ] Build fresh R/FD/D payloads only for admitted compiler/platform combinations.
  Require all advertised BPL/DCP files; do not use SkipMissing or optional payload
  guards as evidence that an advertised installation was verified.
- [ ] Test source-only installation, package registration and demo compilation
  from the installed tree, including paths with spaces. Verify upgrade from
  v2.2.0 and uninstall restore only installer-owned paths/registration.
- [ ] Record installer and payload hashes/version metadata. Package a source
  archive, demo, changelog/migration notes and SHA-256 checksums; omit stale build
  outputs and user-specific state from the distributable payload.

Exit: a locally reviewable distribution built from the candidate inputs.

### Stage 5: candidate freeze and final checks

- [ ] Freeze versioned source and packaging inputs before the final run. Use
  tests/Verify-FinancialSafety.ps1 for serialized Debug/Release Win32/Win64 tests,
  R/FD/D packages, benchmarks and probes, with actual Firebird clients of each
  bitness. Preserve tracked generated-resource bytes intentionally.
- [ ] Rebuild all four feature-demo configurations from those same inputs. Retain
  separate native/UI, IDE, leak and installer evidence; package compilation does
  not substitute for IDE registration or installed-application testing.
- [ ] Regenerate PDF samples and independently parse/render them, checking
  numeric values/totals, page order, repeated headers, wrapping and cancellation.
- [ ] Confirm zero failures/errors and no unexplained new ignores. The present
  baseline is 1443 passed + two existing ignores per configuration; update the
  expected count when meaningful release regressions are added.
- [ ] Verify final hashes against source, payloads and installer. Tie evidence to
  the candidate commit. Any later relevant source/build-input change invalidates
  affected results and requires rechecking before reusing the release claim.
- [ ] Align CI with these gates where runner resources exist, using serialized
  desktop tests and explicit actual-backend evidence. Retain local evidence for
  manual/IDE steps and unsupported CI environments.

Exit: a complete evidence packet identifying exactly what will ship.

### Stage 6: RC and stable release

- [ ] Prepare v2.3.0-rc.1 notes, candidate commit, installer/source/demo assets,
  checksums, supported-target matrix, migration guide and remaining limitations.
- [ ] Review the RC in the representative consumer application. Fix only release
  defects on the release branch; a changed candidate gets fresh applicable tests
  and an incremented RC identifier. Stable release requires no open blockers.
- [ ] Present the exact publication packet for user approval. Planning and local
  preparation do not authorize remote actions.
- [ ] After explicit authorization, publish the approved tag/assets against the
  verified commit, then check downloadable asset hashes and release notes.
  Keep the previous release available for rollback and describe any layout/data
  migration constraints rather than promising a universally reversible downgrade.

The current installer/release-github.ps1 can create and push tags/branches even
when Draft is specified. Draft is **not a dry run**. Do not invoke it during
planning or local candidate preparation. Review its side effects and tag/branch/
commit relationship before an authorized publication.

## Immediate next task

Stage1 preserved batches16–19 in aa8eec8 and produced the scope, ledger,
compatibility and evidence inventories. Stop here. Proposed next work is Stage2
financial/source/compatibility verification, including REL-045 non-PDF numeric
export precision; it requires a new owner authorization. VittixReport stays on
hold. No release date, tag, push or publication is authorized.

## Stage2 execution checkpoint

The [report](releases/V2_3_0_RELEASE_STAGE_2_REPORT.md),
[upgrade draft](releases/V2_3_0_UPGRADE_DRAFT.md) and
[all45 dispositions](releases/V2_3_0_STAGE_2_EXECUTION_TABLE.md) supersede planning
assumptions with actual evidence. The source/backend audit and automated API/
DFM/persistence work are performed to the reported bounded scope;owner support
acceptance, actual IDE/inherited-form work and public metadata reconciliation
remain open. Financial production NO-GO remains. The report's exact Stage3 list
is a proposal only;no Stage3/installer/release action was started.

## RC1 preparation checkpoint, 2026-12-24

Prepared locally at the owner's request: 2.3.0-rc.1 version metadata, changelog,
[release notes](releases/V2_3_0_RC1_RELEASE_NOTES.md), upgrade guide and a
Delphi 12 Win32 installer. Nothing was tagged or published.

- Tests: 1710 found, no ignores. Win32 Debug and Release pass. Win64 Debug and
  Release pass except 3 Firebird tests, because no 64-bit Firebird client was
  installed; the 20 Firebird aggregate tests skip themselves without one.
- The installer faults found and fixed are listed in the changelog.
- Delphi 10.3 is described as experimental and has no installer payload. This
  follows the plan's default; the owner can still decide otherwise.

Open before publishing rc.1:

- Install the setup on a machine or IDE profile without the packages: check that
  the IDE loads the design package from the payload folder, then upgrade from
  2.2.0 and uninstall.

Open before stable 2.3.0: the Stage 3 gates (leaks, scale, DPI, IDE streaming, a
real application), Win64 Firebird, CI, evidence storage (REL-017), and the owner's
decisions on financial scope (REL-001) and export speed (REL-006).
