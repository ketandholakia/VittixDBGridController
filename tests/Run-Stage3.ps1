<#
.SYNOPSIS
    Builds and runs the Stage 3 probes and verifies scale evidence.
.DESCRIPTION
    1. Builds VittixStage3Probe and VittixStage3UI via rsvars.bat + MSBuild.
    2. Runs `bounds` (CDS and FireDAC) and `scale` (CDS and FireDAC) for each row count.
    3. Runs verify_scale.py on each scale output directory.
    4. Optionally runs the interactive UI probe (-RunUIProbe).
    Exits non-zero on any failure. Output goes to build\stage3-evidence\<Platform>-<Config>.
    Does not commit, tag, push or touch the release pipeline.
#>
[CmdletBinding()]
param(
    [ValidateSet('Win32', 'Win64')][string]$Platform = 'Win32',
    [ValidateSet('Debug', 'Release')][string]$Config = 'Release',
    [string]$DelphiRoot = 'C:\Program Files (x86)\Embarcadero\Studio\23.0',
    [int[]]$Rows = @(10000, 100000),
    [int]$Samples = 3,
    [switch]$IncludeFireDAC,
    [switch]$RunUIProbe,
    [int]$StressCycles = 0,
    [switch]$SkipBuild,
    [string]$PythonExe
)

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'

# Without an explicit -PythonExe: prefer a real `python`, skip the Microsoft
# Store stub (it lives in %LOCALAPPDATA%\Microsoft\WindowsApps and only opens
# the Store), then the `py` launcher, then plain `python` as a last resort.
function Resolve-PythonExe {
    $storeDir = Join-Path $env:LOCALAPPDATA 'Microsoft\WindowsApps'
    $python = Get-Command python -CommandType Application -ErrorAction SilentlyContinue | Select-Object -First 1
    if ($python -and -not $python.Source.StartsWith($storeDir, [StringComparison]::OrdinalIgnoreCase)) {
        return $python.Source
    }
    if (Get-Command py -CommandType Application -ErrorAction SilentlyContinue) { return 'py' }
    return 'python'
}
if (-not $PSBoundParameters.ContainsKey('PythonExe') -or [string]::IsNullOrWhiteSpace($PythonExe)) {
    $PythonExe = Resolve-PythonExe
}

$repo      = Split-Path $PSScriptRoot -Parent
$probesDir = Join-Path $PSScriptRoot 'probes\release-stage3'
$binDir    = Join-Path $repo "build\$Platform\$Config\probes\release-stage3"
$outDir    = Join-Path $repo "build\stage3-evidence\$Platform-$Config"
$rsvars    = Join-Path $DelphiRoot 'bin\rsvars.bat'

function Write-Step([string]$Message) { Write-Host "`n==> $Message" -ForegroundColor Cyan }

function Invoke-Checked([string]$FilePath, [string[]]$Arguments, [string]$LogFile) {
    Write-Host "Running: $FilePath $($Arguments -join ' ')" -ForegroundColor DarkGray
    & $FilePath @Arguments 2>&1 | Tee-Object -FilePath $LogFile
    if ($LASTEXITCODE -ne 0) { throw "Failed (exit $LASTEXITCODE): $FilePath $($Arguments -join ' ')" }
}

function Build-Project([string]$Name) {
    Write-Step "Building $Name [$Config|$Platform]"
    $proj = Join-Path $probesDir "$Name.dproj"
    $cmd = 'call "' + $rsvars + '" >nul && msbuild "' + $proj +
        '" /t:Build /p:Config=' + $Config + ' /p:Platform=' + $Platform + ' /v:minimal /nologo'
    & $env:ComSpec /c $cmd
    if ($LASTEXITCODE -ne 0) { throw "MSBuild failed for $Name" }
}

try {
    if (-not (Test-Path -LiteralPath $rsvars)) { throw "rsvars.bat not found: $rsvars (use -DelphiRoot)" }
    New-Item -ItemType Directory -Force -Path $outDir | Out-Null

    if ($SkipBuild) { Write-Step 'Skipping build' }
    else { Build-Project 'VittixStage3Probe'; Build-Project 'VittixStage3UI' }

    $probe = Join-Path $binDir 'VittixStage3Probe.exe'
    $ui    = Join-Path $binDir 'VittixStage3UI.exe'
    foreach ($exe in @($probe, $ui)) {
        if (-not (Test-Path -LiteralPath $exe)) { throw "Missing build output: $exe" }
    }

    # Backends: 'cds' = ClientDataSet; 'fd' = FireDAC (needs the matching Firebird/SQLite client).
    $backends = @('cds'); if ($IncludeFireDAC) { $backends += 'fd' }

    foreach ($b in $backends) {
        Write-Step "Bounds probe ($b)"
        Invoke-Checked $probe @('bounds', $b, (Join-Path $outDir "bounds-$b.jsonl")) (Join-Path $outDir "bounds-$b.log")
    }

    $scaleDirs = @()
    foreach ($b in $backends) {
        foreach ($n in $Rows) {
            $dir = Join-Path $outDir "scale-$b-$n"
            New-Item -ItemType Directory -Force -Path $dir | Out-Null
            Write-Step "Scale probe ($b, $n rows)"
            Invoke-Checked $probe @('scale', $b, "$n", "$Samples", $dir) (Join-Path $outDir "scale-$b-$n.log")
            $scaleDirs += $dir
        }
    }

    Write-Step 'verify_scale.py'
    Invoke-Checked $PythonExe (@((Join-Path $probesDir 'verify_scale.py')) + $scaleDirs) (Join-Path $outDir 'verify_scale.log')

    if ($StressCycles -gt 0) {
        # Lifecycle/leak stress: the probe enables ReportMemoryLeaksOnShutdown and logs per-cycle
        # memory, handle, GDI and USER counts to JSONL.
        foreach ($b in $backends) {
            foreach ($s in @('combined', 'provider', 'proxy-reuse')) {
                Write-Step "Lifecycle stress ($b, $s, $StressCycles cycles)"
                $f = Join-Path $outDir "stress-$b-$s.jsonl"
                Invoke-Checked $probe @('stress', $b, "$StressCycles", $s, $f) (Join-Path $outDir "stress-$b-$s.log")
            }
        }
    }

    if ($RunUIProbe) {
        Write-Step 'UI probe (interactive)'
        Invoke-Checked $ui @((Join-Path $outDir 'ui.log')) (Join-Path $outDir 'ui-console.log')
    } else {
        Write-Host "`nUI probe built at $ui (use -RunUIProbe to launch)." -ForegroundColor Yellow
    }

    Write-Host "`nStage 3 probes passed. Evidence: $outDir" -ForegroundColor Green
    exit 0
}
catch {
    Write-Host $_ -ForegroundColor Red
    exit 1
}
