param(
  [string]$DelphiRoot = 'C:\Program Files (x86)\Embarcadero\Studio\23.0',
  [string]$MSBuild = 'C:\Program Files (x86)\Microsoft Visual Studio\2022\BuildTools\MSBuild\Current\Bin\MSBuild.exe'
)
$ErrorActionPreference = 'Stop'
$repo = Split-Path $PSScriptRoot -Parent
$logs = Join-Path $repo 'build/b8-verification'
New-Item -ItemType Directory -Path $logs -Force | Out-Null
Set-Location -LiteralPath $repo
$sha = git rev-parse HEAD
$entries = [Collections.Generic.List[object]]::new()
function Build-Project([string]$project, [string]$platform, [string]$config) {
  $name = [IO.Path]::GetFileNameWithoutExtension($project)
  $log = Join-Path $logs "$name-$platform-$config-build.log"
  $command = 'call "' + $DelphiRoot + '\bin\rsvars.bat" >nul && "' + $MSBuild +
    '" "' + $project + '" /t:Rebuild /p:Config=' + $config + ' /p:Platform=' + $platform + ' /v:quiet /nologo'
  & $env:ComSpec /c $command > $log 2>&1
  if ($LASTEXITCODE -ne 0) { Get-Content -LiteralPath $log -Tail 20; throw "Build failed: $name $platform $config" }
  $entries.Add([pscustomobject]@{ kind='build'; project=$project; platform=$platform; config=$config; passed=$true; log=$log; sourceCommit=$sha })
}
foreach ($platform in @('Win32','Win64')) {
  foreach ($config in @('Debug','Release')) {
    Build-Project 'tests/VittixDBGridTests.dproj' $platform $config
    $exe = Join-Path $repo "build/$platform/$config/VittixDBGridTests.exe"
    $log = Join-Path $logs "tests-$platform-$config.log"
    $xml = Join-Path $logs "tests-$platform-$config.xml"
    $availability = Join-Path $logs "firebird-$platform-$config.txt"
    [IO.File]::WriteAllText($availability, '')
    $previousAuditFile = $env:VITTIX_FIREBIRD_AUDIT_FILE
    try {
      $env:VITTIX_FIREBIRD_AUDIT_FILE = $availability
      & $exe -cm:Quiet "-xml:$xml" > $log 2>&1
    } finally {
      $env:VITTIX_FIREBIRD_AUDIT_FILE = $previousAuditFile
    }
    if ($LASTEXITCODE -ne 0) { Get-Content -LiteralPath $log -Tail 30; throw "Tests failed: $platform $config" }
    $states = @(Get-Content -LiteralPath $availability)
    $notices = @($states | Where-Object { $_ -eq 'unavailable' }).Count
    $integrations = @($states | Where-Object { $_ -eq 'available' }).Count
    $entries.Add([pscustomobject]@{ kind='tests'; platform=$platform; config=$config; sourceCommit=$sha; passed=$true; firebirdEnvironmentSkips=$notices; firebirdExecuted=$integrations; exeSHA256=(Get-FileHash -LiteralPath $exe -Algorithm SHA256).Hash; log=$log; xml=$xml; firebirdAvailability=$availability })
    Write-Output "PASS tests $platform $config; Firebird executed=$integrations; environment skipped=$notices"
  }
}
foreach ($platform in @('Win32','Win64')) {
  foreach ($config in @('Debug','Release')) {
    foreach ($package in @('R','FD','D')) {
      Build-Project "packages/VittixDBGridController$package.dproj" $platform $config
    }
    Write-Output "PASS packages R/FD/D $platform $config"
  }
  Build-Project 'benchmarks/VittixDBGridBenchmarks.dproj' $platform 'Release'
  Build-Project 'tests/probes/ExactAggregationProbe.dproj' $platform 'Release'
  Write-Output "PASS benchmark and arithmetic probe builds $platform Release"
}
$entries | ConvertTo-Json -Depth 5 | Set-Content -LiteralPath (Join-Path $logs 'manifest.json')
