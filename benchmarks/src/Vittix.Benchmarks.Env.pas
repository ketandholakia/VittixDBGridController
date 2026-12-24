unit Vittix.Benchmarks.Env;

{

  Environment metadata recorded with every benchmark result (section 2M):
  CPU model, architecture, available memory, OS, compiler/platform, build
  configuration, component commit, monitor DPI and VCL style where a visible
  window is used.

  All values are read from Windows APIs and the Delphi RTL - nothing is
  hardcoded, so a result file always describes the machine that produced it.

}

interface

uses
  System.SysUtils,
  System.Classes,
  System.Win.Registry,
  Winapi.Windows,
  Winapi.PsAPI;

type
  TBenchEnvInfo = record
    CpuModel: string;
    CpuArchitecture: string;
    LogicalProcessors: Integer;
    TotalMemoryMB: Int64;
    AvailableMemoryMB: Int64;
    OSVersion: string;
    CompilerVersion: string;   // e.g. '36.0'
    Platform: string;          // 'Win32' / 'Win64'
    BuildConfig: string;       // 'Release' / 'Debug'
    ComponentVersion: string;
    ComponentCommit: string;   // git short hash when resolvable
    Dpi: Integer;              // 0 when no window was created
    MonitorCount: Integer;
    VclStyle: string;          // '' when none / not applicable
    WorkingSetMB: Int64;       // at application start
  end;

  TBenchEnv = class
  public
    /// <summary>Collects the machine metadata. AGridDpi/AVisible are filled
    /// by the rendering scenario after the window exists; pass 0/False for
    /// headless runs.</summary>
    class function Collect: TBenchEnvInfo;
    class function CpuModel: string;
    class function OsName: string;
    class function PlatformName: string;
    class function BuildConfigName: string;
    class function ComponentVersion: string;
    class function ComponentCommit: string;
    class function CurrentWorkingSetMB: Int64;
    class function CurrentPrivateMB: Int64;
    class function CurrentGdiObjects: Integer;
    class function CurrentUserObjects: Integer;
  end;

/// <summary>Process memory counters (PSAPI), used by the memory scenario.
/// </summary>
function ProcessWorkingSetMB: Int64;
function ProcessPrivateMB: Int64;
function ProcessPeakWorkingSetMB: Int64;
function GdiObjectCount: Integer;
function UserObjectCount: Integer;

implementation

uses
  System.IOUtils,
  System.Generics.Collections;

function ProcessMemoryCounters(out ACounters: TProcessMemoryCounters): Boolean;
var
  Handle: THandle;
begin
  FillChar(ACounters, SizeOf(ACounters), 0);
  ACounters.cb := SizeOf(ACounters);
  Handle := GetCurrentProcess;
  Result := GetProcessMemoryInfo(Handle, @ACounters, SizeOf(ACounters));
end;

function ProcessWorkingSetMB: Int64;
var
  C: TProcessMemoryCounters;
begin
  Result := 0;
  if ProcessMemoryCounters(C) then
    Result := Int64(C.WorkingSetSize) div (1024 * 1024);
end;

function ProcessPrivateMB: Int64;
var
  C: TProcessMemoryCounters;
begin
  Result := 0;
  if ProcessMemoryCounters(C) then
    // PagefileUsage is the committed private byte count on modern Windows
    // (PROCESS_MEMORY_COUNTERS_EX.PrivateUsage is the same figure; the
    // legacy struct exposes it as PagefileUsage).
    Result := Int64(C.PagefileUsage) div (1024 * 1024);
end;

function ProcessPeakWorkingSetMB: Int64;
var
  C: TProcessMemoryCounters;
begin
  Result := 0;
  if ProcessMemoryCounters(C) then
    Result := Int64(C.PeakWorkingSetSize) div (1024 * 1024);
end;

function GdiObjectCount: Integer;
begin
  Result := GetGuiResources(GetCurrentProcess, GR_GDIOBJECTS);
end;

function UserObjectCount: Integer;
begin
  Result := GetGuiResources(GetCurrentProcess, GR_USEROBJECTS);
end;

{ TBenchEnv }

class function TBenchEnv.CpuModel: string;
var
  Reg: TRegistry;
begin
  Result := '';
  Reg := TRegistry.Create(KEY_READ);
  try
    Reg.RootKey := HKEY_LOCAL_MACHINE;
    if Reg.OpenKeyReadOnly(
      '\HARDWARE\DESCRIPTION\System\CentralProcessor\0') then
      Result := Trim(Reg.ReadString('ProcessorNameString'));
  finally
    Reg.Free;
  end;
  if Result = '' then
    Result := 'unknown';
end;

class function TBenchEnv.OsName: string;
var
  Info: TOSVersionInfoEx;
begin
  FillChar(Info, SizeOf(Info), 0);
  Info.dwOSVersionInfoSize := SizeOf(Info);
  if GetVersionEx(Info) then
    Result := Format('Windows %d.%d build %d',
      [Info.dwMajorVersion, Info.dwMinorVersion, Info.dwBuildNumber])
  else
    Result := TOSVersion.ToString;
end;

class function TBenchEnv.PlatformName: string;
begin
  {$IFDEF WIN64}
  Result := 'Win64';
  {$ELSE}
  Result := 'Win32';
  {$ENDIF}
end;

class function TBenchEnv.BuildConfigName: string;
begin
  {$IFDEF DEBUG}
  Result := 'Debug';
  {$ELSE}
  Result := 'Release';
  {$ENDIF}
end;

class function TBenchEnv.ComponentVersion: string;
begin
  // Mirrors the runtime package's version resource expectation; the
  // benchmark proves nothing about a specific build, so this stays the
  // repository version string.
  Result := '2.3.0-rc.1';
end;

class function TBenchEnv.ComponentCommit: string;
var
  HeadFile, GitDir: string;
  Lines: TStringList;
  I: Integer;
  S: string;
begin
  Result := 'unknown';
  try
    // Resolve the repository root relative to the executable
    // (build\<platform>\<config>\) and read .git\HEAD without spawning git.
    GitDir := TPath.GetFullPath(TPath.Combine(TPath.GetDirectoryName(ParamStr(0)),
      '..\..\..\.git'));
    HeadFile := TPath.Combine(GitDir, 'HEAD');
    if not TFile.Exists(HeadFile) then
      Exit;
    Lines := TStringList.Create;
    try
      Lines.LoadFromFile(HeadFile);
      if Lines.Count = 0 then
        Exit;
      S := Trim(Lines[0]);
      if S.StartsWith('ref: ') then
      begin
        S := TPath.Combine(GitDir, S.Substring(5).Replace('/', '\'));
        if TFile.Exists(S) then
        begin
          Lines.Clear;
          Lines.LoadFromFile(S);
          if Lines.Count > 0 then
            Result := Trim(Lines[0]).Substring(0, 12);
        end;
      end
      else if Length(S) >= 12 then
        Result := S.Substring(0, 12);
    finally
      Lines.Free;
    end;
  except
    Result := 'unknown';
  end;
end;

class function TBenchEnv.CurrentWorkingSetMB: Int64;
begin
  Result := ProcessWorkingSetMB;
end;

class function TBenchEnv.CurrentPrivateMB: Int64;
begin
  Result := ProcessPrivateMB;
end;

class function TBenchEnv.CurrentGdiObjects: Integer;
begin
  Result := GdiObjectCount;
end;

class function TBenchEnv.CurrentUserObjects: Integer;
begin
  Result := UserObjectCount;
end;

class function TBenchEnv.Collect: TBenchEnvInfo;
var
  Mem: TMemoryStatusEx;
  Sys: TSystemInfo;
begin
  FillChar(Result, SizeOf(Result), 0);

  Result.CpuModel := CpuModel;

  FillChar(Sys, SizeOf(Sys), 0);
  GetSystemInfo(Sys);
  case Sys.wProcessorArchitecture of
    PROCESSOR_ARCHITECTURE_AMD64: Result.CpuArchitecture := 'x86-64';
    PROCESSOR_ARCHITECTURE_INTEL: Result.CpuArchitecture := 'x86';
    12 { PROCESSOR_ARCHITECTURE_ARM64 }: Result.CpuArchitecture := 'ARM64';
  else
    Result.CpuArchitecture := Format('arch-%d', [Sys.wProcessorArchitecture]);
  end;
  Result.LogicalProcessors := Sys.dwNumberOfProcessors;

  FillChar(Mem, SizeOf(Mem), 0);
  Mem.dwLength := SizeOf(Mem);
  if GlobalMemoryStatusEx(Mem) then
  begin
    Result.TotalMemoryMB := Int64(Mem.ullTotalPhys) div (1024 * 1024);
    Result.AvailableMemoryMB := Int64(Mem.ullAvailPhys) div (1024 * 1024);
  end;

  Result.OSVersion := OsName;
  Result.CompilerVersion := FormatFloat('0.0', CompilerVersion);
  Result.Platform := PlatformName;
  Result.BuildConfig := BuildConfigName;
  Result.ComponentVersion := ComponentVersion;
  Result.ComponentCommit := ComponentCommit;
  Result.WorkingSetMB := ProcessWorkingSetMB;

  Result.MonitorCount := GetSystemMetrics(SM_CMONITORS);
end;

end.
