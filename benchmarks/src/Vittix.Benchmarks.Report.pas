unit Vittix.Benchmarks.Report;

{

  Machine-readable benchmark output (Phase 2O).

  Every result row carries: scenario id, case id, dataset kind/size, record
  and column counts, platform, build configuration, iteration count,
  min/median/max/p95 durations, rows/second where meaningful, diagnostic
  counters, correctness verdict, and notes (including NOT MEASURED markers).

  JSON is the primary format (nested environment block + results array);
  CSV is a flat projection for spreadsheet comparison. Both use
  TFormatSettings.Invariant, so a comma-decimal locale can never corrupt a
  number. A companion baseline/comparison procedure lives in the README:
  compare two JSON files with the same scenario/case ids and configuration
  keys.

}

interface

uses
  System.SysUtils,
  System.Classes,
  System.Generics.Collections,
  Vittix.Benchmarks.Stats,
  Vittix.Benchmarks.Env;

type
  TBenchResult = record
    Scenario: string;
    CaseId: string;
    Params: string;
    DatasetKind: string;
    DatasetSize: string;
    Rows: Integer;
    Cols: Integer;
    Iterations: Integer;
    Warmup: Integer;
    Stats: TBenchStats;
    RowsPerSecond: Double;
    Counters: string;       // 'Name=Value;Name=Value'
    Correctness: string;    // 'OK' or 'FAIL: reason'
    Notes: string;          // 'NOT MEASURED' reasons etc.
    DiagEnabled: Boolean;
  end;

  TBenchReport = class
  private
    FResults: TList<TBenchResult>;
    FEnv: TBenchEnvInfo;
    FCommandLine: string;
    FStartedAt: TDateTime;
    function ResultJson(const R: TBenchResult): string;
    function EnvJson: string;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Add(const R: TBenchResult);
    function Count: Integer;
    function AllCorrect: Boolean;
    function WorstCorrectness: string;

    procedure WriteJson(const AFileName: string);
    procedure WriteCsv(const AFileName: string);
    procedure WriteConsoleSummary;

    property Environment: TBenchEnvInfo read FEnv write FEnv;
    property CommandLine: string read FCommandLine write FCommandLine;
    property Results: TList<TBenchResult> read FResults;
  end;

function JsonEscape(const S: string): string;
function JsonNum(const V: Double): string;
function JsonInt(const V: Int64): string;
function CsvQuote(const S: string): string;
function Micr(unsigned: Int64): string;

implementation

uses
  System.IOUtils,
  System.JSON,
  System.DateUtils,
  System.Math,
  System.StrUtils;

function JsonEscape(const S: string): string;
var
  I: Integer;
  Ch: Char;
begin
  Result := '';
  for I := 1 to Length(S) do
  begin
    Ch := S[I];
    case Ch of
      '"': Result := Result + '\"';
      '\': Result := Result + '\\';
      #8: Result := Result + '\b';
      #9: Result := Result + '\t';
      #10: Result := Result + '\n';
      #12: Result := Result + '\f';
      #13: Result := Result + '\r';
    else
      if Ord(Ch) < 32 then
        Result := Result + Format('\u%.4x', [Ord(Ch)])
      else
        Result := Result + Ch;
    end;
  end;
end;

function JsonNum(const V: Double): string;
var
  FS: TFormatSettings;
begin
  FS := TFormatSettings.Invariant;
  if IsNan(V) or IsInfinite(V) then
    Exit('null');
  Result := FloatToStr(V, FS);
  // Normalise a possible locale-neutral exponent and drop a leading zero
  // exponent sign if the RTL emitted one.
  Result := Result.Replace(',', '.');
end;

function JsonInt(const V: Int64): string;
begin
  Result := IntToStr(V);
end;

function CsvQuote(const S: string): string;
begin
  Result := '"' + S.Replace('"', '""') + '"';
end;

function Micr(unsigned: Int64): string;
begin
  Result := IntToStr(unsigned);
end;

{ TBenchReport }

constructor TBenchReport.Create;
begin
  inherited Create;
  FResults := TList<TBenchResult>.Create;
  FStartedAt := Now;
end;

destructor TBenchReport.Destroy;
begin
  FResults.Free;
  inherited;
end;

procedure TBenchReport.Add(const R: TBenchResult);
begin
  FResults.Add(R);
end;

function TBenchReport.Count: Integer;
begin
  Result := FResults.Count;
end;

function TBenchReport.AllCorrect: Boolean;
var
  R: TBenchResult;
begin
  Result := True;
  for R in FResults do
    // NOT MEASURED is a documented state (unavailable environment or
    // headless limitation), not a failure; only real correctness verdicts
    // starting with FAIL count against the run.
    if R.Correctness.StartsWith('FAIL') then
      Exit(False);
end;

function TBenchReport.WorstCorrectness: string;
var
  R: TBenchResult;
begin
  Result := 'OK';
  for R in FResults do
    if R.Correctness.StartsWith('FAIL') then
      Exit(R.CaseId + ': ' + R.Correctness);
end;

function TBenchReport.EnvJson: string;
var
  SB: TStringBuilder;
begin
  SB := TStringBuilder.Create;
  try
    SB.Append('  "environment": {');
    SB.Append('"cpuModel": "' + JsonEscape(FEnv.CpuModel) + '", ');
    SB.Append('"cpuArchitecture": "' + JsonEscape(FEnv.CpuArchitecture) + '", ');
    SB.Append('"logicalProcessors": ' + IntToStr(FEnv.LogicalProcessors) + ', ');
    SB.Append('"totalMemoryMB": ' + IntToStr(FEnv.TotalMemoryMB) + ', ');
    SB.Append('"availableMemoryMB": ' + IntToStr(FEnv.AvailableMemoryMB) + ', ');
    SB.Append('"osVersion": "' + JsonEscape(FEnv.OSVersion) + '", ');
    SB.Append('"compilerVersion": "' + JsonEscape(FEnv.CompilerVersion) + '", ');
    SB.Append('"platform": "' + JsonEscape(FEnv.Platform) + '", ');
    SB.Append('"buildConfig": "' + JsonEscape(FEnv.BuildConfig) + '", ');
    SB.Append('"componentVersion": "' + JsonEscape(FEnv.ComponentVersion) + '", ');
    SB.Append('"componentCommit": "' + JsonEscape(FEnv.ComponentCommit) + '", ');
    SB.Append('"workingSetMBAtStart": ' + IntToStr(FEnv.WorkingSetMB) + ', ');
    SB.Append('"monitorCount": ' + IntToStr(FEnv.MonitorCount) + ', ');
    SB.Append('"dpi": ' + IntToStr(FEnv.Dpi) + ', ');
    SB.Append('"vclStyle": "' + JsonEscape(FEnv.VclStyle) + '"');
    SB.Append('}');
    Result := SB.ToString;
  finally
    SB.Free;
  end;
end;

function TBenchReport.ResultJson(const R: TBenchResult): string;
var
  SB: TStringBuilder;
  Stat: TBenchStats;
begin
  Stat := R.Stats;
  SB := TStringBuilder.Create;
  try
    SB.Append('    {');
    SB.Append('"scenario": "' + JsonEscape(R.Scenario) + '", ');
    SB.Append('"case": "' + JsonEscape(R.CaseId) + '", ');
    SB.Append('"params": "' + JsonEscape(R.Params) + '", ');
    SB.Append('"datasetKind": "' + JsonEscape(R.DatasetKind) + '", ');
    SB.Append('"datasetSize": "' + JsonEscape(R.DatasetSize) + '", ');
    SB.Append('"rows": ' + IntToStr(R.Rows) + ', ');
    SB.Append('"cols": ' + IntToStr(R.Cols) + ', ');
    SB.Append('"iterations": ' + IntToStr(R.Iterations) + ', ');
    SB.Append('"warmup": ' + IntToStr(R.Warmup) + ', ');
    SB.Append('"diagnostics": ' + IfThen(R.DiagEnabled, 'true', 'false') + ', ');
    SB.Append('"count": ' + IntToStr(Stat.Count) + ', ');
    SB.Append('"minUs": ' + JsonInt(Stat.MinMicros) + ', ');
    SB.Append('"medianUs": ' + JsonInt(Stat.MedianMicros) + ', ');
    SB.Append('"maxUs": ' + JsonInt(Stat.MaxMicros) + ', ');
    if Stat.HasP95 then
      SB.Append('"p95Us": ' + JsonInt(Stat.P95Micros) + ', ')
    else
      SB.Append('"p95Us": null, ');
    SB.Append('"rowsPerSecond": ' + JsonNum(R.RowsPerSecond) + ', ');
    SB.Append('"counters": "' + JsonEscape(R.Counters) + '", ');
    SB.Append('"correctness": "' + JsonEscape(R.Correctness) + '", ');
    SB.Append('"notes": "' + JsonEscape(R.Notes) + '"');
    SB.Append('}');
    Result := SB.ToString;
  finally
    SB.Free;
  end;
end;

procedure TBenchReport.WriteJson(const AFileName: string);
var
  SB: TStringBuilder;
  I: Integer;
  R: TBenchResult;
  Dir: string;
begin
  Dir := TPath.GetDirectoryName(TPath.GetFullPath(AFileName));
  if (Dir <> '') and not TDirectory.Exists(Dir) then
    TDirectory.CreateDirectory(Dir);

  SB := TStringBuilder.Create;
  try
    SB.AppendLine('{');
    SB.AppendLine('  "schema": "vittix-benchmark/1",');
    SB.AppendLine('  "startedAt": "' + JsonEscape(FormatDateTime('yyyy-mm-dd"T"hh:nn:ss',
      FStartedAt)) + '",');
    SB.AppendLine('  "commandLine": "' + JsonEscape(FCommandLine) + '",');
    SB.AppendLine(EnvJson + ',');
    SB.AppendLine('  "results": [');
    for I := 0 to FResults.Count - 1 do
    begin
      R := FResults[I];
      if I < FResults.Count - 1 then
        SB.AppendLine(ResultJson(R) + ',')
      else
        SB.AppendLine(ResultJson(R));
    end;
    SB.AppendLine('  ]');
    SB.AppendLine('}');
    TFile.WriteAllText(AFileName, SB.ToString, TEncoding.UTF8);
  finally
    SB.Free;
  end;
end;

procedure TBenchReport.WriteCsv(const AFileName: string);
var
  Lines: TStringList;
  R: TBenchResult;
  Stat: TBenchStats;
  Dir: string;
begin
  Dir := TPath.GetDirectoryName(TPath.GetFullPath(AFileName));
  if (Dir <> '') and not TDirectory.Exists(Dir) then
    TDirectory.CreateDirectory(Dir);

  Lines := TStringList.Create;
  try
    Lines.Add('scenario,case,params,datasetKind,datasetSize,rows,cols,' +
      'iterations,warmup,diagnostics,minUs,medianUs,maxUs,p95Us,' +
      'rowsPerSecond,counters,correctness,notes');
    for R in FResults do
    begin
      Stat := R.Stats;
      Lines.Add(
        CsvQuote(R.Scenario) + ',' +
        CsvQuote(R.CaseId) + ',' +
        CsvQuote(R.Params) + ',' +
        CsvQuote(R.DatasetKind) + ',' +
        CsvQuote(R.DatasetSize) + ',' +
        IntToStr(R.Rows) + ',' +
        IntToStr(R.Cols) + ',' +
        IntToStr(R.Iterations) + ',' +
        IntToStr(R.Warmup) + ',' +
        BoolToStr(R.DiagEnabled, True) + ',' +
        IntToStr(Stat.MinMicros) + ',' +
        IntToStr(Stat.MedianMicros) + ',' +
        IntToStr(Stat.MaxMicros) + ',' +
        IntToStr(Stat.P95Micros) + ',' +
        JsonNum(R.RowsPerSecond) + ',' +
        CsvQuote(R.Counters) + ',' +
        CsvQuote(R.Correctness) + ',' +
        CsvQuote(R.Notes));
    end;
    TFile.WriteAllLines(AFileName, Lines.ToStringArray, TEncoding.UTF8);
  finally
    Lines.Free;
  end;
end;

procedure TBenchReport.WriteConsoleSummary;
var
  R: TBenchResult;
  Stat: TBenchStats;
begin
  Writeln;
  Writeln(Format('%-46s %10s %10s %10s %10s  %s',
    ['case', 'min us', 'median us', 'max us', 'p95 us', 'correct']));
  for R in FResults do
  begin
    Stat := R.Stats;
    Writeln(Format('%-46s %10d %10d %10d %10s  %s',
      [R.CaseId, Stat.MinMicros, Stat.MedianMicros, Stat.MaxMicros,
       IfThen(Stat.HasP95, IntToStr(Stat.P95Micros), '-'),
       IfThen(R.Correctness.StartsWith('OK'), 'OK', R.Correctness)]));
  end;
  Writeln;
end;

end.
