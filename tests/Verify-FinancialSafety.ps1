param(
  [string]$Firebird32Client = 'C:\Program Files (x86)\Firebird\Firebird_5_0\fbclient.dll',
  [string]$Firebird64Client,
  [string]$DelphiRoot = 'C:\Program Files (x86)\Embarcadero\Studio\23.0',
  [string]$MSBuild = 'C:\Program Files (x86)\Microsoft Visual Studio\2022\BuildTools\MSBuild\Current\Bin\MSBuild.exe'
)
$ErrorActionPreference = 'Stop'
$repo = Split-Path $PSScriptRoot -Parent
Set-Location -LiteralPath $repo
if (!$Firebird64Client) { $Firebird64Client = Join-Path $repo 'build/b9a-verification/firebird-x64/fbclient.dll' }
foreach ($client in @($Firebird32Client, $Firebird64Client)) {
  if (!(Test-Path -LiteralPath $client)) { throw "Matching Firebird client required: $client" }
}
$logs = Join-Path $repo 'build/b9a-verification/matrix'
New-Item -ItemType Directory -Force -Path $logs | Out-Null
$commit = git rev-parse HEAD
$entries = [Collections.Generic.List[object]]::new()
$sourceFiles = @(git ls-files --cached --others --exclude-standard source packages tests benchmarks/src benchmarks/VittixDBGridBenchmarks.dpr benchmarks/VittixDBGridBenchmarks.dproj | Where-Object {$_ -notlike '*.res'})
$resources = @{}
foreach ($path in @(git ls-files packages tests benchmarks | Where-Object {$_ -like '*.res'})) {
  $resources[$path] = [IO.File]::ReadAllBytes((Join-Path $repo $path))
}
$hashes = @($sourceFiles | ForEach-Object {
  [pscustomobject]@{path=$_; sha256=(Get-FileHash -LiteralPath $_ -Algorithm SHA256).Hash}
})
function Build([string]$project, [string]$platform, [string]$config) {
  $name = [IO.Path]::GetFileNameWithoutExtension($project)
  $log = Join-Path $logs "$name-$platform-$config-build.log"
  $command = 'call "'+$DelphiRoot+'\bin\rsvars.bat" >nul && "'+$MSBuild+
    '" "'+$project+'" /t:Rebuild /p:Config='+$config+' /p:Platform='+$platform+' /v:quiet /nologo'
  & $env:ComSpec /c $command > $log 2>&1
  if ($LASTEXITCODE -ne 0) { Get-Content -LiteralPath $log -Tail 20; throw "Build failed: $project $platform $config" }
  $entries.Add([pscustomobject]@{kind='build'; project=$project; platform=$platform; configuration=$config; passed=$true; log=$log})
}
$previousClient = $env:VITTIX_FIREBIRD_CLIENT
$previousAudit = $env:VITTIX_FIREBIRD_AUDIT_FILE
try {
  foreach ($platform in @('Win32','Win64')) {
    foreach ($config in @('Debug','Release')) {
      Build 'tests/VittixDBGridTests.dproj' $platform $config
      $exe = Join-Path $repo "build/$platform/$config/VittixDBGridTests.exe"
      $xml = Join-Path $logs "tests-$platform-$config.xml"
      $log = Join-Path $logs "tests-$platform-$config.log"
      $audit = Join-Path $logs "firebird-$platform-$config.txt"
      [IO.File]::WriteAllText($audit, '')
      if ($platform -eq 'Win64') { $env:VITTIX_FIREBIRD_CLIENT = $Firebird64Client }
      else { $env:VITTIX_FIREBIRD_CLIENT = $Firebird32Client }
      $env:VITTIX_FIREBIRD_AUDIT_FILE = $audit
      # Stage the existing Delphi SQLite client for a fresh build directory.
      $sqlite = Join-Path $DelphiRoot 'bin/sqlite3.dll'
      if ($platform -eq 'Win64') { $sqlite = Join-Path $DelphiRoot 'bin64/sqlite3.dll' }
      if (Test-Path -LiteralPath $sqlite) {
        Copy-Item -LiteralPath $sqlite -Destination (Join-Path (Split-Path $exe -Parent) 'sqlite3.dll') -Force
      }
      # ClientDataSet loads MIDAS at run time, and bin64 is not on the search path.
      $midas = Join-Path $DelphiRoot 'bin/midas.dll'
      if ($platform -eq 'Win64') { $midas = Join-Path $DelphiRoot 'bin64/midas.dll' }
      if (Test-Path -LiteralPath $midas) {
        Copy-Item -LiteralPath $midas -Destination (Join-Path (Split-Path $exe -Parent) 'midas.dll') -Force
      }
      & $exe -cm:Quiet "-xml:$xml" > $log 2>&1
      if ($LASTEXITCODE -ne 0) { Get-Content -LiteralPath $log -Tail 50; throw "Tests failed: $platform $config" }
      $availability = @(Get-Content -LiteralPath $audit)
      $executed = @($availability | Where-Object {$_ -eq 'available'}).Count
      $skipped = @($availability | Where-Object {$_ -eq 'unavailable'}).Count
      if ($executed -lt 12 -or $skipped -ne 0) { throw "Actual Firebird execution required: $platform $config executed=$executed skipped=$skipped" }
      [xml]$document = Get-Content -LiteralPath $xml
      $root = $document.'test-results'
      if ([int]$root.errors -ne 0 -or [int]$root.failures -ne 0) { throw 'Nonzero errors/failures in XML' }
      $entries.Add([pscustomobject]@{kind='tests'; platform=$platform; configuration=$config; passed=$true;
        executed=[int]$root.total; ignored=[int]$root.ignored; failures=[int]$root.failures; errors=[int]$root.errors;
        firebirdExecuted=$executed; firebirdSkipped=$skipped; exeSHA256=(Get-FileHash -LiteralPath $exe -Algorithm SHA256).Hash;
        clientSHA256=(Get-FileHash -LiteralPath $env:VITTIX_FIREBIRD_CLIENT -Algorithm SHA256).Hash; log=$log; xml=$xml})
      Write-Output "PASS tests $platform ${config}: executed=$($root.total), ignored=$($root.ignored), Firebird=$executed actual/$skipped skipped"
    }
  }
  foreach ($platform in @('Win32','Win64')) {
    foreach ($config in @('Debug','Release')) {
      foreach ($package in @('R','FD','D')) { Build "packages/VittixDBGridController$package.dproj" $platform $config }
      Write-Output "PASS packages R/FD/D $platform $config"
    }
    Build 'benchmarks/VittixDBGridBenchmarks.dproj' $platform 'Release'
    Build 'tests/probes/ExactAggregationProbe.dproj' $platform 'Release'
    Write-Output "PASS benchmark/arithmetic probe builds $platform Release"
  }
  foreach ($entry in $hashes) {
    if ((Get-FileHash -LiteralPath $entry.path -Algorithm SHA256).Hash -ne $entry.sha256) { throw "Source changed during matrix: $($entry.path)" }
  }
  [pscustomobject]@{schema='vittix-b9a-verification/1'; sourceCommit=$commit; compiler='Delphi 12 / 36.0';
    sourceFiles=$hashes; entries=$entries.ToArray()} | ConvertTo-Json -Depth 7 |
    Set-Content -LiteralPath (Join-Path $logs 'manifest.json') -Encoding UTF8
} finally {
  # MSBuild regenerates tracked project version resources per platform. Preserve
  # the caller's original bytes; they are build outputs, not edited DFM assets.
  foreach ($path in $resources.Keys) { [IO.File]::WriteAllBytes((Join-Path $repo $path), $resources[$path]) }
  $env:VITTIX_FIREBIRD_CLIENT = $previousClient
  $env:VITTIX_FIREBIRD_AUDIT_FILE = $previousAudit
}
