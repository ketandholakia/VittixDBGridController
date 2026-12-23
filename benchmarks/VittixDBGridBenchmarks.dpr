program VittixDBGridBenchmarks;

{

  Vittix.DBGrid standalone performance benchmark (Phase 2).

  Runs outside the regression suite: no assertions on wall-clock time,
  deterministic data, Release build recommended with the debugger detached.
  Results are written to benchmarks\results\ as JSON and CSV.

  See benchmarks\README.md for prerequisites, options and interpretation.

}

{$APPTYPE CONSOLE}
{$STRONGLINKTYPES ON}

uses
  System.SysUtils,
  System.IOUtils,
  System.Classes,
  System.DateUtils,
  Vcl.Forms,
  Vcl.Themes,
  FireDAC.Stan.Def,
  FireDAC.Stan.Async,
  FireDAC.DApt,
  FireDAC.VCLUI.Wait,
  Vittix.DBGrid,
  Vittix.DBGrid.Diagnostics,
  Vittix.Benchmarks.Options,
  Vittix.Benchmarks.Stats,
  Vittix.Benchmarks.Env,
  Vittix.Benchmarks.Report,
  Vittix.Benchmarks.Runner,
  Vittix.Benchmarks.Dataset,
  Vittix.Benchmarks.Fixtures,
  Vittix.Benchmarks.Scenarios.Core,
  Vittix.Benchmarks.Scenarios.ExactFilter,
  Vittix.Benchmarks.Scenarios.Render,
  Vittix.Benchmarks.Scenarios.Export,
  Vittix.Benchmarks.Scenarios.Provider,
  Vittix.Benchmarks.Scenarios.Memory;

procedure PrintUsage;
begin
  Writeln('VittixDBGridBenchmarks - standalone performance benchmark');
  Writeln;
  Writeln('Usage: VittixDBGridBenchmarks [options]');
  Writeln;
  Writeln('  --scenario=<id>   all|aggregation|filter|sort|render|export|');
  Writeln('                    provider|memory|exactfilter|overhead   (default: all)');
  Writeln('  --size=<name>     small|medium|large|verylarge|stress');
  Writeln('  --rows=N          explicit row count (overrides --size)');
  Writeln('  --cols=N          explicit column count (overrides --size)');
  Writeln('  --dataset=<kind>  clientdataset|fdmemtable (default clientdataset)');
  Writeln('  --selected=N      rows selected for selection benchmarks');
  Writeln('  --warmup=N        warm-up iterations (default 2)');
  Writeln('  --iterations=N    measured iterations (default 7)');
  Writeln('  --seed=N          deterministic dataset seed (default 12345)');
  Writeln('  --output=<dir>    result directory (default benchmarks\results)');
  Writeln('  --diag=on|off|both  diagnostics state (both = overhead comparison)');
  Writeln('  --visible         render scenarios use a visible window');
  Writeln('  --provider=none|sqlite|firebird');
  Writeln('  --cycles=N        lifecycle cycles for the memory scenario');
  Writeln('  --stress          opt-in 1,000,000 x 40 dataset');
  Writeln('  --quick           fewer iterations for a smoke run');
  Writeln('  --list            list scenario ids');
  Writeln('  --help            this text');
  Writeln;
  Writeln('Results: <output>\bench-<platform>-<config>-<timestamp>.json/.csv');
end;

function RunScenario(const AName: string; AOptions: TBenchOptions;
  AReport: TBenchReport; var AEnv: TBenchEnvInfo): Boolean;
begin
  Result := True;
  if SameText(AName, 'aggregation') then
    RunAggregation(AOptions, AReport, AEnv)
  else if SameText(AName, 'filter') then
    RunFiltering(AOptions, AReport, AEnv)
  else if SameText(AName, 'exactfilter') then
    RunExactFiltering(AOptions, AReport)
  else if SameText(AName, 'sort') then
    RunSorting(AOptions, AReport, AEnv)
  else if SameText(AName, 'render') then
    RunRendering(AOptions, AReport, AEnv)
  else if SameText(AName, 'export') then
    RunExport(AOptions, AReport, AEnv)
  else if SameText(AName, 'provider') then
    RunProvider(AOptions, AReport, AEnv)
  else if SameText(AName, 'memory') then
    RunMemory(AOptions, AReport, AEnv)
  else
    Result := False;
end;

var
  Options: TBenchOptions;
  Report: TBenchReport;
  Env: TBenchEnvInfo;
  I: Integer;
  BaseName, OutDir: string;
  CommandLine: string;
  ExitCode: Integer;

begin
  ExitCode := 0;
  Application.Initialize;
  Application.ShowMainForm := False;

  Options := TBenchOptions.Create;
  Report := TBenchReport.Create;
  try
    try
      Options.Parse;
    except
      on E: Exception do
      begin
        Writeln('Error: ' + E.Message);
        ExitCode := 2;
      end;
    end;

    if (ExitCode <> 0) or (Options.ExitCode <> 0) then
    begin
      PrintUsage;
      ExitCode := 2;
      Exit;
    end;

    if Options.Help then
    begin
      PrintUsage;
      Exit;
    end;

    if Options.ListOnly then
    begin
      for I := Low(BENCH_SCENARIOS) to High(BENCH_SCENARIOS) do
        Writeln(BENCH_SCENARIOS[I]);
      Writeln('overhead');
      Exit;
    end;

    CommandLine := '';
    for I := 1 to ParamCount do
      CommandLine := CommandLine + ParamStr(I) + ' ';

    Env := TBenchEnv.Collect;
    Report.Environment := Env;
    Report.CommandLine := Trim(CommandLine);

    Writeln('Vittix.DBGrid benchmark');
    Writeln('  ' + Options.Describe);
    Writeln(Format('  host: %s (%d logical CPUs), %s, %s',
      [Env.CpuModel, Env.LogicalProcessors, Env.OSVersion, Env.Platform]));
    Writeln(Format('  compiler %s, %s build, commit %s',
      [Env.CompilerVersion, Env.BuildConfig, Env.ComponentCommit]));
    Writeln(Format('  rows=%d cols=%d seed=%d  diagnostics=%s',
      [Options.Rows, Options.Cols, Options.Seed,
       BoolToStr(Options.DiagnosticsEnabled, True)]));
    Writeln;

    if Options.Quick and (Options.Iterations > 3) then
      Writeln('Note: --quick is advisory; pass --iterations=3 to shorten.');

    TVittixDBGridDiagnostics.Enabled := Options.DiagnosticsEnabled;

    if Options.EffectiveScenario = 'all' then
    begin
      for I := Low(BENCH_SCENARIOS) to High(BENCH_SCENARIOS) do
      begin
        Writeln(Format('=== scenario: %s ===', [BENCH_SCENARIOS[I]]));
        if not RunScenario(BENCH_SCENARIOS[I], Options, Report, Env) then
          Writeln('  (not implemented)');
      end;
    end
    else if SameText(Options.EffectiveScenario, 'overhead') then
    begin
      // Compare separate PROCESS runs: run this scenario once with
      // --diag=off and once with --diag=on (same --size), then compare the
      // case medians. --diag=both keeps the legacy single-process double
      // run for a quick look (order-biased; not used for the baseline).
      if Options.DiagnosticsOverhead then
      begin
        TVittixDBGridDiagnostics.Enabled := False;
        Writeln('  diagnostics OFF');
        RunAggregation(Options, Report, Env);
        RunFiltering(Options, Report, Env);
        TVittixDBGridDiagnostics.Enabled := True;
        Writeln('  diagnostics ON');
        RunAggregation(Options, Report, Env);
        RunFiltering(Options, Report, Env);
        TVittixDBGridDiagnostics.Enabled := False;
      end
      else
      begin
        // Diagnostics state comes from the command line; each state is a
        // separate process run so warm-cache ordering cannot bias the pair.
        RunAggregation(Options, Report, Env);
        RunFiltering(Options, Report, Env);
        RunSorting(Options, Report, Env);
      end;
    end
    else if not RunScenario(Options.EffectiveScenario, Options, Report, Env) then
    begin
      Writeln('Error: unknown scenario ' + Options.EffectiveScenario);
      ExitCode := 2;
    end;

    // Results: JSON + CSV, timestamped, in the requested directory.
    OutDir := Options.OutputDir;
    if not TDirectory.Exists(OutDir) then
      TDirectory.CreateDirectory(OutDir);
    BaseName := Format('bench-%s-%s-%s',
      [Env.Platform, Env.BuildConfig, FormatDateTime('yyyymmdd-hhnnsszzz', Now)]);
    Report.WriteJson(TPath.Combine(OutDir, BaseName + '.json'));
    Report.WriteCsv(TPath.Combine(OutDir, BaseName + '.csv'));

    Report.WriteConsoleSummary;
    Writeln(Format('%d results written to %s', [Report.Count,
      TPath.Combine(TPath.GetFullPath(OutDir), BaseName)]));

    if not Report.AllCorrect then
    begin
      Writeln('CORRECTNESS FAILURES: ' + Report.WorstCorrectness);
      ExitCode := 1;
    end;
  finally
    Report.Free;
    Options.Free;
  end;
  if ExitCode <> 0 then
    Halt(ExitCode);
end.
