# Vittix.DBGrid performance benchmarks

Standalone benchmark application for the Vittix.DBGrid VCL component. It is
separate from the DUnitX regression suite: functional tests never assert on
wall-clock time, and these benchmarks never run as part of a functional build.

Results produced by this tool feed
`docs/audits/PHASE_2_PERFORMANCE_BASELINE.md`.

## Prerequisites

- Delphi 12 Athens (Studio 23.0, dcc32/dcc64 36.0). Other versions are not
  verified for benchmarking.
- Windows 64-bit or 32-bit. Build **Release** and run with the debugger
  detached for the numbers you report; Debug builds are supported but their
  timings are not comparable with Release.
- FireDAC (shipped with Delphi) for the `provider` scenario. The SQLite
  client (`sqlite3.dll` from the Delphi `bin`/`bin64` folder) must sit next to
  the executable or be on `PATH`; stage it like the test CI does.
- Firebird 5 is optional. When no bitness-matching `fbclient.dll` is
  installed the Firebird cases are recorded as **NOT MEASURED** with the
  reason - they are never silently reported as passes.

## Build

From the repository root, with the Delphi environment initialized
(`rsvars.bat` from the Studio 23.0 `bin` folder):

```
msbuild benchmarks\VittixDBGridBenchmarks.dproj /p:Config=Release /p:Platform=Win32
msbuild benchmarks\VittixDBGridBenchmarks.dproj /p:Config=Release /p:Platform=Win64
```

Outputs stay isolated per platform/configuration:
`build\Win32\Release\VittixDBGridBenchmarks.exe`,
`build\Win64\Release\VittixDBGridBenchmarks.exe`, and so on (same layout as
the packages and tests).

The project links the component sources directly (unit search path `src` +
`..\source`), so no package installation is needed.

## Running

B8 adds `--scenario=exactfilter`, a paired legacy/exact identity-correctness
matrix over deterministic integral, LargeInt and native eight-place BCD values,
AND/OR, ranges and repeated application. Use explicit rows 1000/10000/50000/100000,
either dataset kind, Release, warmup 2, iterations 5 and diagnostics on. Results
and reproducible commands are in `results/b8/README.md`. A `LEGACY DEFECT` verdict
records an independent mathematical identity mismatch; it is not an exact pass.

```
cd <repo root>
build\Win32\Release\VittixDBGridBenchmarks.exe --scenario=all
build\Win32\Release\VittixDBGridBenchmarks.exe --scenario=aggregation --size=large
build\Win32\Release\VittixDBGridBenchmarks.exe --scenario=filter --size=medium --diag=on
build\Win32\Release\VittixDBGridBenchmarks.exe --scenario=render --size=large --iterations=5
build\Win32\Release\VittixDBGridBenchmarks.exe --scenario=export --size=large
build\Win32\Release\VittixDBGridBenchmarks.exe --scenario=provider --rows=20000 --provider=sqlite
build\Win32\Release\VittixDBGridBenchmarks.exe --scenario=memory --size=medium --cycles=10
build\Win32\Release\VittixDBGridBenchmarks.exe --scenario=overhead --size=medium
```

`--list` prints the scenario ids, `--help` the full option list.

## Configuration

| Option | Meaning |
| --- | --- |
| `--scenario=<id>` | `all` (default), `aggregation`, `filter`, `sort`, `render`, `export`, `provider`, `memory`, `overhead` |
| `--size=<name>` | `small` (1,000 × 10), `medium` (10,000 × 20), `large` (50,000 × 30), `verylarge` (100,000 × 40), `stress` (1,000,000 × 40, opt-in) |
| `--rows=N` / `--cols=N` | explicit sizes; overrides `--size`, marked `custom` in the results |
| `--dataset=<kind>` | `clientdataset` (default) or `fdmemtable` |
| `--selected=N` | selected-row count for the selection copy case (default 100) |
| `--warmup=N` | unrecorded warm-up iterations per case (default 2) |
| `--iterations=N` | measured iterations per case (default 7; p95 needs ≥ 20) |
| `--seed=N` | deterministic dataset seed (default 12345) |
| `--output=<dir>` | result directory (default `benchmarks\results`) |
| `--diag=off\|on\|both` | diagnostics state; `on` records per-case counters, `both` is accepted for the overhead scenario |
| `--provider=none\|sqlite\|firebird` | which server fixtures the `provider` scenario creates |
| `--cycles=N` | lifecycle cycles for the `memory` scenario |
| `--verbose` | prints each case as it runs |
| `--stress` | opt-in 1,000,000 × 40 dataset (long; not part of default runs) |

Datasets are deterministic: the same `--seed`, `--rows` and `--cols` produce
identical data on every run and platform. Synthetic business fields
(InvoiceNo, CustomerName, amounts, status, remarks) are generated with a
32-bit LCG; no real customer or accounting record is ever used.

Column-count note: the standard case set needs the 13 business columns. Small
runs (`--cols` below 13) degrade the categorical cases to `ProductName` and
report `filter_null` and `agg_bcd_sum` as NOT MEASURED, because the nullable
`Remarks` and the BCD extra column do not exist there.

## Firebird setup

The `provider` scenario creates an **isolated** GUID-named database in the
user temp folder (`vittix-bench-<guid>.fdb`), inserts the synthetic rows,
creates the test indexes and drops the file on teardown. It never touches a
production database.

Requirements: the Firebird 5 server running on `localhost:3050` and a
bitness-matching `fbclient.dll` (`C:\Program Files\Firebird\Firebird_5_0` for
Win64 builds, `C:\Program Files (x86)\Firebird\Firebird_5_0` for Win32). The
fixture uses `SYSDBA`/`masterkey` on the isolated temp database only.

## Output formats

Every run writes two files into the output directory:

- `bench-<platform>-<config>-<timestamp>.json` - primary format: an
  `environment` block (CPU, memory, OS, compiler, commit, DPI/style for
  rendering) plus a `results` array. Each row carries scenario, case id,
  parameters, dataset kind/size, row/column counts, iterations, warmup,
  diagnostics state, `minUs`/`medianUs`/`maxUs`/`p95Us`, `rowsPerSecond`,
  diagnostic counters, the correctness verdict and notes.
- `bench-<platform>-<config>-<timestamp>.csv` - flat projection of the same
  rows for spreadsheets.

Numbers are written with `TFormatSettings.Invariant`, so a comma-decimal
locale cannot corrupt them. `p95Us` is `null` below 20 samples by design.

Correctness verdicts: `OK (...)`, `FAIL: ...` or `NOT MEASURED` (with the
reason in `notes`). A run exits with code 1 only when a real `FAIL` appears -
`NOT MEASURED` rows are documented states, not failures.

## Interpreting results

- `medianUs` is the primary figure; `min` shows the best case, `max` the
  worst observed. Do not compare across machines: CPU, memory pressure and
  the session DPI change the numbers.
- Compare only runs with the same `datasetKind`, `datasetSize`, `rows`,
  `cols`, `iterations`, `warmup`, `diag` and platform/configuration.
- `render` rows are **visible-window** measurements (a real shown `TForm`);
  every other scenario is headless logic timing. The two are never mixed.
- `provider` rows that hit the server include the round trip; client rows
  under `sort`/`aggregation` measure local engine work.
- Counter values (`AggregationFullScans`, `FilterRowsEvaluated`, ...) are
  process-wide and only meaningful when `diagnostics` is true in the row.

## Comparing future runs

A comparison is a keyed join on `scenario` + `case` + the configuration keys
above:

```
powershell -NoProfile -Command @'
$a = Get-Content <baseline>.json | ConvertFrom-Json
$b = Get-Content <candidate>.json | ConvertFrom-Json
foreach ($rb in $b.results) {
  $ra = $a.results | Where-Object {
    $_.scenario -eq $rb.scenario -and $_.case -eq $rb.case -and
    $_.rows -eq $rb.rows -and $_.cols -eq $rb.cols -and
    $_.diagnostics -eq $rb.diagnostics
  } | Select-Object -First 1
  if ($ra -and $ra.medianUs -gt 0) {
    '{0,-40} {1,10} -> {2,10} us  {3,7:N1}%' -f $rb.case, $ra.medianUs,
      $rb.medianUs, (100.0 * ($rb.medianUs - $ra.medianUs) / $ra.medianUs)
  }
}
'@
```

Rules that keep comparisons honest:

- Same machine, same session type (DPI, power plan), same build
  configuration, debugger detached.
- Re-run the baseline whenever the host, the Delphi version or the operating
  system changes; a stored baseline from another machine is not comparable.
- Treat small deltas (roughly below 10%) as noise on a shared desktop; check
  `min`/`max` spread and re-run before declaring a regression.
- Phase 3 and later optimizations must record a before/after pair of runs
  with identical options; the reference pair lives in
  `benchmarks/results/baseline/`.

## Troubleshooting

- **`sqlite3.dll` not found** - copy it next to the executable (Delphi
  `bin`/`bin64`) or add the Delphi bin folder to `PATH`.
- **Firebird "unavailable" NOT MEASURED rows** - no bitness-matching
  `fbclient.dll`, or the Firebird service is not running on port 3050. The
  remaining cases still run.
- **All timings much higher than the reference** - check host memory
  pressure, antivirus scanning, and whether the debugger is attached; the
  emulator/VM case is documented in the baseline.
- **`render` scenario shows no window** - the scenario needs an interactive
  desktop session; on a service session the measurement aborts with the
  Windows error.
- **Empty `p95Us`** - `--iterations` below 20.

## Phase 3 Checkpoint A

Paired Checkpoint A results are stored separately in `results/phase3/`; Phase 2
reference files are unchanged. See that directory's README and
`docs/audits/PHASE_3_PERFORMANCE_OPTIMIZATION.md`.

The sort cases apply the same specification after warmup. They measure an
identical re-apply; `sort_toggle_asc_desc` measures actual changed sorting.
`SortCalls` counts requests; `SortIndexBuilds` counts expensive ClientDataSet
index-build attempts; `SortSkipped` counts effective-state short circuits.
Counters include warmup and the existing final verification apply (where used).

Export can capture the last output of each format outside the measured region:

```powershell
$env:VITTIX_EXPORT_CAPTURE = 'C:\temp\export-reference'
build\Win32\Release\VittixDBGridBenchmarks.exe --scenario=export --rows=101 --cols=30 --warmup=0 --iterations=1
Remove-Item Env:VITTIX_EXPORT_CAPTURE
# Repeat with the candidate executable and a different capture directory.
benchmarks\Verify-ExportCapture.ps1 -Reference C:\temp\export-reference -Candidate C:\temp\export-candidate
```

The verifier compares six text formats byte for byte and every XLSX ZIP entry
after decompression, including worksheet XML and styles. Archive timestamps are
excluded. Keep the seed, locale and options identical. Ordinary regression tests
cover special characters, Unicode, nulls, cancellation, filtered views, atomic
replacement and write failures. `ExportCSVNumericParses` counts numeric probes
needed for leading-sign formula protection; it stays zero with diagnostics off.

## Checkpoint B measurements and probes

`results/checkpoint-b/` preserves the separate before/after filter scaling matrix
and 20-sample runs for p95. Diagnostics on/off comparisons are separate. The
reference algorithm is 6cdb18a with counter-only instrumentation and the same
corrected harness; the audit records source provenance and measurement variability.

The old core fixture ignored `--dataset=fdmemtable`. Core aggregation/filter/sort
now construct that dataset when requested and report the actual runtime class.
Export and memory scenarios still have their own ClientDataSet fixtures: do not
interpret `--dataset=fdmemtable` as FireDAC coverage for those scenarios. Provider
scenarios use their own query fixtures. Original historical results are unchanged.

Filter cases now include integer, approximate float, Currency and LargeInt, and
compare accepted record identities against independent numeric/date/string/compound
oracles. The LargeInt performance fixture values stay within Double integer
precision; beyond-2^53 correctness limitations are characterized separately.
New counters: FilterConditionCompiles, FilterTypedEvaluations,
FilterFallbackEvaluations, FilterLegacyNumericElisions, FilterDisplayReads and
FilterFullScans. LegacyNumericElisions remains a fallback arithmetic path and
does not mean exact financial comparison. Counters include warmup/verification.

The standalone `tests/probes/ExactAggregationProbe.dproj` builds to
`build/<platform>/<config>/probes/`. Run its executable with an output JSON path.
It tests decimal arithmetic and creates/drops only a GUID-named synthetic Firebird
database. Missing clients are explicitly SKIPPED. It is not production code or
part of the ordinary DUnitX suite. Timing events are arithmetic-only; mapping
events distinguish exact decimal/Int64 comparisons from approximate float values.
The prototype does not authorize production aggregation implementation.
