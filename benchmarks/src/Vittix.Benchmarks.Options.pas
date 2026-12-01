unit Vittix.Benchmarks.Options;

{

  Command-line options for the standalone benchmark application.

  Values are parsed manually (no third-party dependency). Every option is
  also settable from the environment? No - command line only, so a run is
  fully described by the command line recorded in the results.

  Examples:
    VittixDBGridBenchmarks.exe --scenario=all
    VittixDBGridBenchmarks.exe --scenario=aggregation --rows=50000 --cols=30
    VittixDBGridBenchmarks.exe --scenario=filter --dataset=medium --iterations=9
    VittixDBGridBenchmarks.exe --scenario=render --visible --iterations=5
    VittixDBGridBenchmarks.exe --scenario=provider --provider=sqlite
    VittixDBGridBenchmarks.exe --scenario=memory --cycles=20
    VittixDBGridBenchmarks.exe --list

}

interface

uses
  System.SysUtils,
  System.Classes,
  System.Generics.Collections;

type
  /// <summary>Which dataset container the benchmark builds.</summary>
  TBenchDatasetKind = (
    bdkClientDataSet,
    bdkFDMemTable
  );

  /// <summary>Named synthetic dataset sizes (row/column pairs) from the
  /// phase definition; overridden by explicit --rows/--cols.</summary>
  TBenchDatasetSize = (
    bdsSmall,    // 1,000 x 10
    bdsMedium,   // 10,000 x 20
    bdsLarge,    // 50,000 x 30
    bdsVeryLarge,// 100,000 x 40
    bdsStress,   // 1,000,000 x 40 (opt-in, --stress)
    bdsCustom    // --rows/--cols explicitly
  );

  TBenchServerKind = (
    bskNone,
    bskSQLite,
    bskFirebird
  );

  TBenchOptions = class
  private
    FScenario: string;
    FDatasetKind: TBenchDatasetKind;
    FDatasetSize: TBenchDatasetSize;
    FRows: Integer;
    FCols: Integer;
    FSelectedRows: Integer;
    FWarmup: Integer;
    FIterations: Integer;
    FSeed: Integer;
    FOutputDir: string;
    FDiagnosticsEnabled: Boolean;
    FDiagnosticsOverhead: Boolean;
    FVisibleWindow: Boolean;
    FServerKind: TBenchServerKind;
    FCycles: Integer;
    FQuick: Boolean;
    FVerbose: Boolean;
    FListOnly: Boolean;
    FHelp: Boolean;
    FExitCode: Integer;

    procedure ApplySizeDefaults;
    procedure ParseArg(const AArg: string);
    function IntArg(const AValue, AName: string; ADefault: Integer): Integer;
  public
    constructor Create;
    /// <summary>Parses the command line. Unknown options raise
    /// EArgumentException so a typo can never silently narrow a run.</summary>
    procedure Parse;

    property Scenario: string read FScenario write FScenario;
    property DatasetKind: TBenchDatasetKind read FDatasetKind;
    property DatasetSize: TBenchDatasetSize read FDatasetSize;
    property Rows: Integer read FRows;
    property Cols: Integer read FCols;
    property SelectedRows: Integer read FSelectedRows;
    property Warmup: Integer read FWarmup;
    property Iterations: Integer read FIterations;
    property Seed: Integer read FSeed;
    property OutputDir: string read FOutputDir;
    property DiagnosticsEnabled: Boolean read FDiagnosticsEnabled;
    property DiagnosticsOverhead: Boolean read FDiagnosticsOverhead;
    property VisibleWindow: Boolean read FVisibleWindow;
    property ServerKind: TBenchServerKind read FServerKind;
    property Cycles: Integer read FCycles;
    property Quick: Boolean read FQuick;
    property Verbose: Boolean read FVerbose;
    property ListOnly: Boolean read FListOnly;
    property Help: Boolean read FHelp;
    property ExitCode: Integer read FExitCode;

    function DatasetSizeName: string;
    function DatasetKindName: string;
    function ServerKindName: string;
    function EffectiveScenario: string;
    function Describe: string;
  end;

const
  /// <summary>Scenario identifiers implemented by this application.</summary>
  BENCH_SCENARIOS: array[0..7] of string = (
    'aggregation', 'filter', 'sort', 'render', 'export', 'provider', 'memory', 'exactfilter'
  );

implementation

function ScenarioKnown(const AName: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := Low(BENCH_SCENARIOS) to High(BENCH_SCENARIOS) do
    if SameText(AName, BENCH_SCENARIOS[I]) then
      Exit(True);
end;

function ScenarioListText: string;
var
  I: Integer;
begin
  Result := '';
  for I := Low(BENCH_SCENARIOS) to High(BENCH_SCENARIOS) do
  begin
    if I > Low(BENCH_SCENARIOS) then
      Result := Result + ', ';
    Result := Result + BENCH_SCENARIOS[I];
  end;
end;

constructor TBenchOptions.Create;
begin
  inherited Create;
  FScenario := 'all';
  FDatasetKind := bdkClientDataSet;
  FDatasetSize := bdsMedium;
  FRows := 0;
  FCols := 0;
  FSelectedRows := 100;
  FWarmup := 2;
  FIterations := 7;
  FSeed := 12345;
  FOutputDir := 'benchmarks\results';
  FDiagnosticsEnabled := False;
  FDiagnosticsOverhead := False;
  FVisibleWindow := False;
  FServerKind := bskNone;
  FCycles := 10;
  FQuick := False;
  FVerbose := False;
  FListOnly := False;
  FHelp := False;
  FExitCode := 0;
  ApplySizeDefaults;
end;

procedure TBenchOptions.ApplySizeDefaults;
begin
  case FDatasetSize of
    bdsSmall:     begin FRows := 1000;   FCols := 10; end;
    bdsMedium:    begin FRows := 10000;  FCols := 20; end;
    bdsLarge:     begin FRows := 50000;  FCols := 30; end;
    bdsVeryLarge: begin FRows := 100000; FCols := 40; end;
    bdsStress:    begin FRows := 1000000; FCols := 40; end;
  end;
end;

function TBenchOptions.IntArg(const AValue, AName: string; ADefault: Integer): Integer;
var
  S: string;
begin
  S := AValue;
  if S = '' then
    raise EArgumentException.CreateFmt('Option --%s needs a value', [AName]);
  if not TryStrToInt(S, Result) then
    raise EArgumentException.CreateFmt('Option --%s expects an integer, got "%s"',
      [AName, S]);
end;

procedure TBenchOptions.ParseArg(const AArg: string);
var
  Name, Value: string;
  P: Integer;
begin
  if AArg = '' then
    Exit;
  if AArg[1] <> '-' then
    raise EArgumentException.CreateFmt('Unexpected argument "%s"', [AArg]);
  Name := AArg;
  while (Name <> '') and (Name[1] = '-') do
    Name := Name.Substring(1);
  P := Name.IndexOf('=');
  if P >= 0 then
  begin
    Value := Name.Substring(P + 1);
    Name := Name.Substring(0, P);
  end
  else
    Value := '';
  Name := Name.ToLower;

  if Name = 'scenario' then
  begin
    if Value = '' then
      raise EArgumentException.Create('Option --scenario needs a value');
    FScenario := Value.ToLower;
  end
  else if Name = 'dataset' then
  begin
    Value := Value.ToLower;
    if Value = 'clientdataset' then FDatasetKind := bdkClientDataSet
    else if Value = 'fdmemtable' then FDatasetKind := bdkFDMemTable
    else
      raise EArgumentException.CreateFmt('Unknown --dataset "%s" ' +
        '(clientdataset|fdmemtable)', [Value]);
  end
  else if Name = 'size' then
  begin
    Value := Value.ToLower;
    FDatasetSize := bdsCustom;
    if Value = 'small' then FDatasetSize := bdsSmall
    else if Value = 'medium' then FDatasetSize := bdsMedium
    else if Value = 'large' then FDatasetSize := bdsLarge
    else if Value = 'verylarge' then FDatasetSize := bdsVeryLarge
    else if Value = 'stress' then FDatasetSize := bdsStress
    else
      raise EArgumentException.CreateFmt('Unknown --size "%s" ' +
        '(small|medium|large|verylarge|stress)', [Value]);
    if FDatasetSize <> bdsCustom then
      ApplySizeDefaults;
  end
  else if Name = 'rows' then
  begin
    FRows := IntArg(Value, 'rows', FRows);
    FDatasetSize := bdsCustom;
  end
  else if Name = 'cols' then
  begin
    FCols := IntArg(Value, 'cols', FCols);
    FDatasetSize := bdsCustom;
  end
  else if Name = 'selected' then
    FSelectedRows := IntArg(Value, 'selected', FSelectedRows)
  else if Name = 'warmup' then
    FWarmup := IntArg(Value, 'warmup', FWarmup)
  else if Name = 'iterations' then
    FIterations := IntArg(Value, 'iterations', FIterations)
  else if Name = 'seed' then
    FSeed := IntArg(Value, 'seed', FSeed)
  else if Name = 'cycles' then
    FCycles := IntArg(Value, 'cycles', FCycles)
  else if Name = 'output' then
    FOutputDir := Value
  else if Name = 'diag' then
  begin
    Value := Value.ToLower;
    if Value = 'on' then FDiagnosticsEnabled := True
    else if Value = 'off' then FDiagnosticsEnabled := False
    else if Value = 'both' then FDiagnosticsOverhead := True
    else
      raise EArgumentException.CreateFmt('Unknown --diag "%s" (on|off|both)',
        [Value]);
  end
  else if (Name = 'visible') or (Name = 'vis') then
    FVisibleWindow := True
  else if Name = 'provider' then
  begin
    Value := Value.ToLower;
    if Value = 'none' then FServerKind := bskNone
    else if Value = 'sqlite' then FServerKind := bskSQLite
    else if Value = 'firebird' then FServerKind := bskFirebird
    else
      raise EArgumentException.CreateFmt('Unknown --provider "%s" ' +
        '(none|sqlite|firebird)', [Value]);
  end
  else if Name = 'quick' then
    FQuick := True
  else if Name = 'verbose' then
    FVerbose := True
  else if Name = 'stress' then
  begin
    FDatasetSize := bdsStress;
    ApplySizeDefaults;
  end
  else if Name = 'list' then
    FListOnly := True
  else if (Name = 'help') or (Name = '?') then
    FHelp := True
  else
    raise EArgumentException.CreateFmt('Unknown option --%s', [Name]);
end;

procedure TBenchOptions.Parse;
var
  I: Integer;
  Arg: string;
begin
  if ParamCount = 0 then
    Exit; // defaults: all scenarios, medium dataset
  for I := 1 to ParamCount do
  begin
    Arg := ParamStr(I);
    try
      ParseArg(Arg);
    except
      on E: EArgumentException do
      begin
        Writeln('Error: ' + E.Message);
        FExitCode := 2;
      end;
    end;
  end;

  if FRows < 1 then
    FRows := 1;
  if FCols < 3 then
    FCols := 3;
  if FIterations < 1 then
    FIterations := 1;
  if FWarmup < 0 then
    FWarmup := 0;
  if FSelectedRows < 0 then
    FSelectedRows := 0;
  if FCycles < 1 then
    FCycles := 1;

  if (FScenario <> 'all') and (FScenario <> '') then
  begin
    // Validate early: a typo must not produce an empty results file.
    if not SameText(FScenario, 'overhead') and
       not ScenarioKnown(FScenario) then
    begin
      Writeln(Format('Error: unknown scenario "%s". Known: all, overhead, %s',
        [FScenario, ScenarioListText]));
      FExitCode := 2;
    end;
  end;
end;

function TBenchOptions.DatasetSizeName: string;
begin
  case FDatasetSize of
    bdsSmall: Result := 'small';
    bdsMedium: Result := 'medium';
    bdsLarge: Result := 'large';
    bdsVeryLarge: Result := 'verylarge';
    bdsStress: Result := 'stress';
  else
    Result := 'custom';
  end;
end;

function TBenchOptions.DatasetKindName: string;
begin
  case FDatasetKind of
    bdkFDMemTable: Result := 'TFDMemTable';
  else
    Result := 'TClientDataSet';
  end;
end;

function TBenchOptions.ServerKindName: string;
begin
  case FServerKind of
    bskSQLite: Result := 'SQLite';
    bskFirebird: Result := 'Firebird 5';
  else
    Result := 'none';
  end;
end;

function TBenchOptions.EffectiveScenario: string;
begin
  if FScenario = '' then
    Result := 'all'
  else
    Result := FScenario;
end;

function TBenchOptions.Describe: string;
begin
  Result := Format('scenario=%s rows=%d cols=%d dataset=%s warmup=%d ' +
    'iterations=%d seed=%d diag=%s visible=%s provider=%s',
    [EffectiveScenario, FRows, FCols, DatasetKindName, FWarmup, FIterations,
     FSeed, BoolToStr(FDiagnosticsEnabled, True), BoolToStr(FVisibleWindow, True),
     ServerKindName]);
end;

end.
