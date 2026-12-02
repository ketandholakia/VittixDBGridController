# v2.3.0 API, persistence, environment and packaging inventory

2026-12-02. Base: local v2.2.0. Preserved implementation:
`aa8eec8998362d4f16aead042debbc1d081d1a0d`.
Disposition: **CONDITIONAL PASS for static inventory; compatibility certification open**.
No major-version migration or final version metadata is approved here.

## Public surface and classifications

[api-surface.json](stage1/api-surface.json) records exact base/current interface
text for all 31 changed Pascal units, including private sections to avoid losing
context, exported class/record/interface/event declarations, properties/defaults,
added/removed lines and enum members/ordinals. It is a static inventory, not an
AST/source-compatibility proof. Helper/accessor moves are not automatically public
API removals. Unchanged public units remain available at v2.2.0 and the candidate.
The [release items](stage1/release-items.json) map each affected feature to source,
commits, tests, public/published changes and persistence implications.

| Surface | Actual comparison | Classification and remaining check |
| --- | --- | --- |
| Existing provider interface | IVittixDataProvider retains GUID `{8E1F2C7A-5B4D-4E63-9A2F-0C7D8E1B2A3F}` and existing signatures. New optional exact-filter, exact-aggregate, scope and scoped-aggregate capabilities supplement it. | Additive/source-compatible intent; rebuild and test third-party provider consumers, REL-003/041. |
| Provider records | TVittixSQLFieldInfo, SortColumn, AggRequest, AggResult and SQLParam record declarations remain unchanged. Separate numeric-domain/exact-result records are new. | No claim that all records/classes are binary-compatible. |
| Aggregation/filter records | TVittixAggregation and existing filter condition/operator definitions retain declarations; TVittixCompiledFilterCondition changes. Exact result/accumulator/native mutation records are new. | Requires dependent package/application rebuild; compiled-record consumers need review. |
| Layout state | TVittixDBGridLayoutColumnState expands for summary expression, wrapping and band metadata; layout state also holds optional feature settings. | Additive source intent; changed record/class sizes prohibit assuming binary layout compatibility. |
| Controller facade | Existing public search/persistence names retained through getters/setters. TVittixGridDataLink.Create(Controller) remains as a wrapper over the new dispatch collaborator. Private search/window/persistence helpers moved. | No confirmed removal from the inspected facade; compile old consumers/subclasses in Stage 2. |
| New unit dependencies | Conditions, Controller.DataLink/Search/Persistence, Diagnostics, Exact.Aggregation, Filter.Row, Grouping, Header.Bands, MasterDetail, Mutations, Print.PDF, Renderer, Selection, Summary.Expressions. | 15 added units; both package source sets must ship together. No external commercial PDF library; core/FD boundary remains explicit. |
| Existing enums | Static comparison found zero changed ordinals for pre-existing members. Conditional operators append Between=9, NotBetween=10, IsNull=11, IsNotNull=12; vccoEquals..LessOrEqual remain 0..8. Existing sort/editor/aggregation/filter/export enums retain their old members. | Additive where extended. New-mode enums/ordinals are fully listed in the JSON; ordinal checks are not a guarantee of arbitrary binary ABI compatibility. |
| Export enum | CSV=0, TSV=1, XLSX=2, HTML=3, XML=4, JSON=5, PDF=6, Clipboard=7, Text=8 remain. PDF changes from rejected stub to implemented binary output. | Behavioral change at the retained ordinal. ExportToString/clipboard PDF explicitly reject; no textual interpretation of binary pages. |
| Exact numeric API | AggregationNumericMode, ExactAvgOutputScale, FilterNumericMode, exact result states/kinds, native decimal helpers and optional provider capabilities are additive since v2.2.0. | Legacy defaults remain; invalid/unsafe operations now reject/invalidate instead of wrapping, demoting or publishing stale results. Document observable failure/recovery contracts. |
| Calculation scopes | TVittixDataScope: Default=0, CurrentPage=1, FilteredDataset=2, EntireDataset=3, SelectedRows=4; OpenDataScope, AggregationScope and export Options.Scope added. | Behavioral scope contract is explicit. PDF-only default resolution is filtered/all dataset; other formats retain default loaded-view behavior. |
| Feature properties | IncrementalAggregation=False, SelectionCheckboxes=False, FilterRowVisible=False, ColumnBandsVisible=False, DataRowLines=1, WordWrap=False, empty HeaderBandPath/SummaryExpression. Grouping/MasterDetail settings default disabled. | Additive/published defaults. Tests cover default JSON/DFM behavior, assignment/reset and native interactions; final IDE/consumer coverage remains open. |
| Events | OnFormatCell and OnLoadDetails are new; existing facade event declarations retained by extraction. Complete event signatures are in the interface capture. | Additive. Callback ownership/reentry/source restrictions remain part of each feature contract. |
| Native rendering/subclass hooks | Column/font collection observation and three-argument DPI scaling override introduced; virtual message routing replaces unsafe controller hook capture. | Requires rebuild; protected subclass behavior and external hooks need consumer smoke testing, not just interface comparison. |

## DFM and saved settings

- Layout JSON remains schema **2**. Optional feature members include grouping,
  masterDetail, selectionCheckboxes, filterRowVisible, columnBandsVisible,
  dataRowLines, per-column summaryExpression/wordWrap/headerBandPath and typed
  condition metadata. Defaults avoid unnecessary members; old layout/reset paths
  use disabled/empty/1 defaults as appropriate. See Layout and the feature contracts.
- Saved filter sets remain schema **1**. Numeric modes do not silently redefine
  textual equality; existing filter grammar/operator identity is retained.
- New published properties and writable-owned CellConditions assignment alter
  available DFM surface. Automated round-trip/legacy fixtures are execution
  evidence; they do not certify installed-IDE editing, inherited-form handling,
  every third-party stream or reading a new form with old component binaries.
- Expansion state, loaded detail data, runtime errors, callback code and mutation
  caches are not persisted. Layout settings are not a serialized database result.
- No mandatory storage-schema migration is established by Stage 1. Old-to-new
  application/DFM/layout/filter compatibility must be checked under REL-003.
  Back up old forms/layouts; do not promise universal downgrade support.

## Compatibility verdict and owner options

No confirmed incompatible *public source signature removal* was established by
this static review. Changed class/record layouts **do require rebuilding dependent
packages/applications**. Numerical rejection/error behavior, provider scope
fallback policy and PDF defaults are observable behavioral changes and must be
documented and exercised against old consumers.

v2.3.0 remains provisional. If Stage 2 confirms an incompatible public contract,
present the concrete affected call/DFM/record and choose with the owner:

1. Restore compatibility.
2. Provide an explicitly approved migration.
3. Reconsider the release as v3.0.0.

Stage 1 makes no automatic major-version decision and does not change default
financial semantics.

## Actual environment and level of evidence

| Environment | Evidence | Actual status |
| --- | --- | --- |
| Delphi compiler | Retained matrix logs: Delphi12 / compiler36.0, Studio23.0; local bds/dcc32/dcc64 executable FileVersion29.0.55362.2017. | Compilation/execution evidence. Exact IDE marketing update is not inferred; **no specific Delphi12.2 certification**. Local file inspection is not an IDE session. |
| Win32 runtime | Matching batch19 Debug/Release tests, R/FD/D package builds and demos. | 1443 passes +2 existing ignores per configuration; supported within the admitted operation/source contracts. |
| Win64 runtime | Same four-build matrix and actual backend evidence. | Same results; does not mean the Win32 installer registers Win64 design packages. |
| Design-time packages | R/FD/D compile in all four configurations. | Actual IDE registration/editing/inheritance/uninstall **unverified**, REL-008. |
| FireDAC | Provider fixtures, native TFDMemTable tests, SQLite and actual Firebird cases in matrix. | Bounded tested types/routes; no claim for every driver/version. |
| Firebird clients | Installed Win32 and portable Win64 DLLs report WI-V5.0.4.1812 /5.0.4.1812. Their file hashes are recorded; matrix separately retains tested-client hashes. | Existing bitness-matched actual tests; no new database connection or server query in Stage 1. |
| Firebird server | B9-A audit reports actual Firebird5.0.4.1812 on isolated GUID temporary databases; latest matrix records23 actual/0 unavailable per configuration. | Retained execution evidence. Server version was not newly queried; final gate must record its current exact version. |
| SQLite | Provider/affinity/date/integer tests executed on both architectures. | Original native high-scale decimal retention is **not** established by SQLite NUMERIC/REAL; keep storage semantics explicit. Exact SQLite library version is not established by the retained matrix summary. |
| Demos | Debug/Release Win32/Win64 rebuilds with isolated outputs. | Compilation proven; batch19 interactiveRuntimeExercised=false, REL-009. |
| Installer payload | Local files inventoried separately from source/build manifests. | Presence is not candidate provenance, installation or upgrade proof; installer is Win32-only in its current build contract. |
| Delphi10.3 | Project files and conditional source exist. | **Unverified** without actual compiler/IDE evidence. Do not equate source flags or Delphi12 compilation of similar code with Rio certification. |
| BDE/ADO/third-party datasets | Generic README mentions coexist with narrow feature admission rules. | No universal feature certification; scope wording must be reconciled under REL-041. |

[Environment file versions/hashes](stage1/environment-local.json),
[Win64 client](stage1/firebird64-local.json),
[version/resource inventory](stage1/version-metadata.json) and
[local installer files](stage1/installer-payload-local.json) distinguish observed
files from execution/installation evidence. Raw version resources were read only;
no binaries, generated resources or version values were rewritten in Stage 1.

## Version/support discrepancies and proposed authority

| Location | Observed declaration | Later release work |
| --- | --- | --- |
| Local tag and released changelog | v2.2.0; CHANGELOG Unreleased now contains accumulated review work. | Preserve historical notes; prepare approved RC/stable sections only at the packaging stage. |
| installer/build-installer.ps1 | Default Version2.1.0; Versions10.3 and12; ValidateSet Win32. | Consume one approved release version and explicit verified payload target list. |
| installer/VittixDBGridController.iss | MyAppVersion2.2.0; optional per-IDE payload guards. | Version must match actual assets; missing advertised payload must fail release verification, not masquerade as successful support. |
| Both R/FD/D project sets and tracked version resources | FileVersion/ProductVersion1.1.0.0. | Reconcile intentionally with candidate version and rebuilt package resource metadata. |
| Feature demo project/resource | 1.0.4.0. | Declare whether demo has independent versioning or follows the package; reconcile before shipping. |
| Benchmark environment source | benchmarks/src/Vittix.Benchmarks.Env.pas reports componentVersion2.2.0. | Reconcile future candidate reporting with the authoritative version input; never rewrite historical measurement JSON. |
| Test/benchmark resources | Some fixed version data0.0.0.0; some resources contain no fixed-version block. | Distinguish nonshipping test metadata from advertised installer payload; do not blindly rewrite historical evidence resources. |
| README / CONTRIBUTING / installer README | README says Delphi10.3+ with unverified Rio and mixed Win32/Win64 wording; CONTRIBUTING describes Delphi12 Win32 and an outdated workflow path; installer README advertises10.3/12 payload support. | One explicit compiler × runtime × IDE × payload support table, with unverified targets clearly marked. |
| .github/workflows/delphi12.yml | Release Win32/Win64 jobs; actual CI run history not inspected. | Align gate wording with observed runs and actual-backend requirements; do not label local results as CI runs. |

Propose one small authoritative release-version input, supplied explicitly to
installer builds and used to validate/project shipping project/resource metadata,
asset names, notes and checksums. Candidate commit identity remains separate.
Implement the mechanism later under REL-010; **no version metadata finalized now**.

## Publication script side effects — static inspection only

installer/release-github.ps1 was **not invoked**. It can:

- Contact origin with git ls-remote to check tag existence.
- Build installers/payloads and write local release-note/output files.
- Create an annotated local tag at current HEAD and push TargetBranch and tag.
- Use gh release create or authenticated REST POST to create a GitHub release,
  potentially creating a remote tag if absent; upload the installer asset.

Draft changes release visibility and **is not a dry run**. SkipTagPush does not
make release creation/upload nonpublishing or guarantee that a remote tag is not
created. The tagged HEAD, named target branch and verified candidate must be
checked for exact agreement before an explicitly authorized invocation. No token
was read, remote endpoint called, branch pushed or tag created during Stage 1.

## Stage2 actual consumer and persistence verification

The owner-authorized [Stage2 report](V2_3_0_RELEASE_STAGE_2_REPORT.md) supersedes
the Stage1-only execution gaps to the following extent. Actual v2.2.0 demo form
source compiled against current components on Win32 and Win64. Its unmodified
copied67-component DFM loaded and rewrote successfully using CreateNew (demo
OnCreate, database setup and persisted-state access were not invoked).
[Original and rewritten fixtures/harness](evidence/stage2/compatibility) and
[run/build logs](evidence/stage2/verification) are retained. Current canonical
legacy/default/layout/filter-set/corrupt-file tests pass in all four configs.
This does not certify actual IDE registration, interactive inherited forms or
every third-party consumer;REL-008/009 remain Stage3.

Stage2 adds two private exporter methods and implementation-only filter restore
helpers. Old public signatures/ordinals/provider GUIDs/defaults and layout2/
filter-set1 remain. Existing class/record-layout rebuild requirements since
v2.2.0 remain. Observable changes:exact native raw tokens;owner-approved XLSX
high-precision text cells;pending-edit traversal rejection and deferred filter
restoration. The existing explicit-scope exception type remains intact. No
mandatory persistence schema migration or confirmed public signature removal
was found. Keep v2.3.0 proposed;see [upgrade draft](V2_3_0_UPGRADE_DRAFT.md).

Verified environment:compiler36.0,Studio23.0 local executable file29.0.55362.2017,
Win32/Win64 Debug/Release;R/FD/D packages compile. Actual Firebird5.0.4 and matching
client5.0.4.1812 x86/x64 are verified. Do not infer marketing12.2 or actual10.3
support. The proposed unverified/experimental10.3 boundary and feature-specific
native/SQLite/Firebird/provider contracts require owner acceptance;public
metadata alignment and installed IDE verification retain their assigned gates.

Stage2 provider follow-up (`954138c`): direct SQL-changing operations reject
pending query edits;provider destruction preserves the editor/current SQL view
(including wrapper SQL) instead of cancelling it. Browse-state original-SQL
restoration is retained. Twelve cases fail before on both targets and pass after;
the final matrix includes110 new cases. Applications should finish edits before
releasing a provider when original-SQL teardown restoration is required.
