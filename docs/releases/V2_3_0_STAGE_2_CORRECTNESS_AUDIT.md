# v2.3.0 Stage 2 correctness and compatibility audit

The owner authorized Stage 2 from `26361fa66dad952c4862934a4677b6ed6f85fb5a`.
The export/local-lifecycle correction is `2f09e9e`; the final provider-lifecycle
checkpoint is `954138c` on `codex/release-2.3`.
Financial production remains **NO-GO**. This audit does not authorize Stage 3.

## REL-045 / EXP-NUM-01: exact retained values

The independent native probe checks stored source values against decimal string
literals before invoking the real exporter. Its Python oracle parses CSV, TSV,
HTML, text, XML, JSON and ZIP/XML workbook output using Decimal; expected values
never originate in Double. Nine suites per architecture cover TClientDataSet,
TFDMemTable and an actual isolated Firebird 5.0.4 TFDQuery. Each architecture has
100 verified source rows and 909 export/copy comparisons. BCD memory fixtures
use precision 32/scale 8; assigning precision 38 in the initial CDS fixture failed
before export. Actual Firebird DECIMAL(38,8) separately covers the 38-digit values.

Baseline Win32 had 237 mismatches and Win64 had 255. Raw CSV/TSV/XML/JSON/XLSX
and clipboard TSV each had 32 mismatches per architecture. Single-cell copying
had three. Explicit display HTML/text/locale CSV each had 14 Win32 and 20 Win64
mismatches. The oracle respects the selected two-decimal display mask: its
expected display value is intentionally rounded, rather than the raw literal.

`NativeNumericText` now serializes native integral access, retained Currency and
typed BCD/FMTBCD directly. `FormatFieldValue` formats retained native decimal
representations before applying explicit display masks. `DoExportToJSON` keeps
numeric JSON tokens; it does not change the schema to strings. `BuildCopyText`
uses the same exact raw path. Floating fields retain their existing approximate
15-significant-digit formatting contract. This does not reconstruct digits
already lost while loading a floating-backed source.

The owner explicitly approved text cells for high-precision XLSX values while
keeping ordinary values numeric. `AddDataCell` classifies native numeric tokens
without converting them to floating point. Values with more than 15 significant
digits after insignificant edge zeroes are removed become inline strings.
Dates, times, booleans, nulls and ordinary numeric styles retain their contracts.
The existing explicit locale-format branch remains text. Text cells preserve
digits but lose ordinary numeric formula behavior. A JSON consumer or automatic
CSV/clipboard spreadsheet import may independently round exact exported tokens.

The baseline application check used LibreOffice Calc 26.8.3.1 with isolated
profiles and 18 actual workbooks: 88 source-value mismatches after resaving,
including originally exact numeric Int64 XML. Excel is not registered here;
Calc evidence is not Excel execution. Microsoft's documented 15-digit boundary
informs the approved policy; arbitrary OOXML numeric text alone is not proof of
spreadsheet retention.

## REL-002 / REL-039: editing and scan ownership

The shared before fixture has 58 cases, with 52 failures and six passes on each
architecture against the original production source. Captured BeforePost/state
traces demonstrate implicit posts, rather than inferring them from navigation.
The same assertions are retained after correction. An additional 20 cases check
deferred filter restoration on both native containers, explicit Post/Cancel,
edit/insert, Close, callback identity, and repeated reuse without component growth.

| Path | Entry and cleanup contract | Regression source |
| --- | --- | --- |
| Legacy/exact aggregation | Pending edits yield unavailable/invalid results without navigation. Nested finally blocks restore valid bookmarks, free them and balance controls. Partial results are not published on failure. | FinancialSafety, AggregationEngine, ExactNumeric, IncrementalAggregation |
| Scope snapshots / provider execution | OpenDataScope and snapshot acquisition reject edit/insert; snapshot filter restoration, bookmark release and controls use nested finally blocks. Independent server scope errors propagate without an exact client-scan fallback. | DataScopes, ProviderFireDAC, FinancialSafety |
| Export / printing | ExecuteExport rejects edit/insert before disabling the grid or acquiring a scope. Existing explicit-scope EVittixDataScopeError remains; default export uses EVittixExportError. Cancellation, atomic destination replacement, source removal, progress/reentry and restoration retain their existing tests. PDF still renders raster pages through scoped snapshots. | ExportEngine, PdfPrinting, DataScopes, ReleaseStage2 |
| Selection totals / copying | SelectionAggregateActive requires browse state; pending multi-selection copy rejects before selection validation/navigation. Single-cell copying reads the current field. Exporter binding is refreshed before using replacement-source bookmarks. | CheckboxSelection, ReleaseStage2 |
| Filtering / sorting | ApplyFilter and ApplySorting reject pending edits before native setter/index navigation. Filter clear/destruction during editing detach the engine through a dataset-owned callback and defer native restoration. | FilterEngine, SortEngine, ReleaseStage2, ReleaseStage2.DeferredFilter |
| Grouping / subtotals | Native source admission excludes pending edits; build snapshots reject changed source/mutation context. Candidate snapshots are published only after successful build; bookmarks/controls are released during errors. Subtotals consume those snapshots. | Grouping |
| Summary expressions | Stored source and explicit scope admission; expression accumulator failure invalidates the publication. Traversal belongs to the aggregation/scope/grouping owner rather than an independent hidden scan. | SummaryExpressions |
| Master-detail | Browse/source/token checks guard bounded native snapshots. Reentry and callback source changes reject; positional bookmark restoration requires unchanged context. Details are copied, caller ownership remains explicit. | MasterDetail |
| Search | Pending editors are excluded. Prefix fallback frees bookmarks and balances controls; a found match intentionally moves the cursor. Failed search restoration exceptions retain the existing best-effort behavior. | ControllerContracts, Controller.Regression |
| Paging | Page load/scope guards reject edits; independent owned page copies have cancellation/error cleanup. No cross-page selection or arbitrary provider traversal guarantee is added. | Paging, DataScopes |

Native CDS SetOnFilterRecord calls CheckBrowseMode while filtered; setting it
directly during an edit can post. A non-nil dataset-owned proxy is installed via
the base TDataSet callback setter, without native navigation. After explicit
Post/Cancel/Close, its data link restores the old native filter and callback only
if the proxy still owns the observed state. An application replacement callback
is not overwritten. Existing AfterPost/BeforePost events remain untouched.
Idle helpers are reused for identical contexts and freed with the dataset.
This implementation detail adds no public API or generic custom-dataset claim.

The table maps inspected code and bounded execution assertions. DUnitX leak
counts do not establish process-heap, handle or long-running stress clearance;
those remain REL-005, Stage 3.

## REL-030: incremental correctness

Existing deterministic committed-sequence, independent complete-recalculation,
typed decimal, null, failure/recovery, source replacement, reopen, callback,
configuration and 100K-row cases are retained. The new fixed seed `$5EED2045`
uses an explicitly bounded LCG, 240 mutations in each of 20 combinations:
CDS/FD x legacy/exact x COUNT/SUM/AVG/MIN/MAX. After every step, a separate
bounded Int64 full scan computes count, null count, sum and extrema. Exact AVG
uses independently implemented integer rational half-even rounding to eight
places. Insert/post/edit/delete/cancel and null transitions are mixed. SUM,
COUNT and AVG assert initial incremental admission; MIN/MAX retain conservative
full-scan fallback. Existing tests separately verify uncertain mutation and
overflow invalidation, scopes, filters, selection and configuration changes.
The randomized test does not claim a new incremental operator or source domain.

## REL-001 / REL-041: proposed source and backend boundary

| Source / execution | Verified and proposed boundary | Exclusion |
| --- | --- | --- |
| TClientDataSet / TFDMemTable | Stored native integral, validated BCD/FMTBCD within existing arithmetic bounds; legacy retained Currency; admitted committed-mutation incremental SUM/COUNT/AVG. Exact extraction checks concrete trusted field classes and stored field kind. | Floating-backed Currency is not newly trusted for exact operations. Custom accessors, calculated/lookup/internal-calculated numeric values are not automatically admitted. |
| TFDQuery / Firebird 5.0.4 | Actual native typed-source, exact relation/operand binding, guarded aggregate SUM/non-null COUNT/normalized AVG, widened integral result, error propagation and retry fixtures. The extra export probe independently checks DECIMAL(38,8). | Not a promise for every Firebird field/type, expression, precision, transaction or arbitrary query projection. |
| SQLite / FireDAC | Existing actual SQLite provider, parameter, filter and aggregate regression fixtures; exact admission rejects representations whose storage/metadata cannot prove the required domain. | SQLite REAL/NUMERIC affinity does not establish exact fixed decimal arithmetic. No universal SQLite decimal claim. |
| Optional provider capabilities | Existing interface GUID/signatures retained; exact/filter/scope capabilities are explicit and checked. Unknown exact providers reject safely instead of silently changing execution scope. | No inferred exact capability for BDE, ADO or third-party TDataSet/provider subclasses. |

The full FIN-001..021 reconciliation remains in the evidence matrix and B9 ledger.
No additional arithmetic default is changed here. The proposed boundary requires
owner acceptance under REL-001/004/041. Existing accepted limitations retain
their approved boundaries; this audit does not enlarge them automatically.

Native precision admission is separate from operation capacity. Existing exact
BCD validation requires precision 1..63, scale 0..28, valid decimal nibbles,
zero unused padding and no special-value flag. The selected operation must still
fit its checked arithmetic/result representation; validation alone does not
promise every possible sum/product fits. Integral source limits remain native
field limits; legacy integral/scaled Currency overflow rejects rather than wraps.
Exact AVG configuration accepts -1 (existing domain default) or explicit 0..28;
half-even rounding and non-null count remain authoritative. Firebird exact
parameter/aggregate preflight also checks declared backend domain and native
result metadata. The export DECIMAL(38,8) witness does not broaden the arithmetic
capacity contract merely because its retained digits can be serialized.

## REL-002 follow-up: direct provider operations and pending query teardown

Final audit independently reproduced twelve additional failures in the actual
SQLite provider fixture on both architectures: direct ApplyFilter/ApplySort,
ClearFilter/ClearSort/RestoreOriginal changed dsEdit/dsInsert to browse; grid
destruction changed them to inactive. Each lost the application's pending
query buffer. The unchanged provider source was still present at 2f09e9e.
The new shared cases retain their pending-state/value/control assertions.

At `954138c`, RequireBrowseState rejects SQL-changing public provider operations
before changing state, and ApplySQL also guards its requery boundary. Best-effort
rollback avoids closing an editor. During provider destruction, preserving the
application buffer takes precedence: pending edits retain the active SQL/view,
including any existing wrapper. Browse-state teardown keeps the existing original
SQL restoration contract. Applications that require original SQL restoration
must finish the edit and restore/release the provider before destroying the grid,
or explicitly restore application SQL after finishing the retained edit. No
automatic post/cancel or delayed write into an application-owned query is added.
The provider helper is private; interface GUIDs/signatures are unchanged.

## Compatibility classification

Stage 1 retains the actual v2.2.0 interface/enum/default comparison. Stage 2 adds
two private exporter helpers and implementation-only filter helpers; published
properties, old enum ordinals, provider GUIDs, package dependency declarations,
layout schema 2 and filter-set schema 1 remain unchanged. Class/record layouts
have changed since v2.2.0: rebuild dependent packages and applications. No binary
compatibility promise follows from package compilation.

Observable differences are exact retained export tokens, the approved XLSX cell
types, explicit rejection of pending-edit traversal and deferred filter teardown.
The old XLSX assertion was changed only for the approved cell-type policy; it
still checks every original digit. A full run caught the existing scoped error
type contract, which was restored before final verification. Earlier failed
runs are preserved, not relabeled as passes. No mandatory persistence-schema
migration or confirmed public source-signature removal was found. v2.3.0 remains
the proposed version; installed-IDE inheritance and consumer signoff remain open.
