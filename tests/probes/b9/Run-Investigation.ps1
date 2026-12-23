param([switch]$SkipPerformance)
$ErrorActionPreference='Stop'
$repo=Split-Path (Split-Path (Split-Path $PSScriptRoot -Parent) -Parent) -Parent
Set-Location -LiteralPath $repo
$results=Join-Path $repo 'benchmarks/results/b9'
$logs=Join-Path $repo 'build/b9-verification'
New-Item -ItemType Directory -Path $logs -Force|Out-Null
$sha=git rev-parse HEAD
$before=@(git diff --name-only cf5ede9 -- source packages)
if($before.Count -ne 0){throw 'B9 investigation requires unchanged production source/packages'}
& node tests/probes/b9/Prepare-Prototype.cjs
if($LASTEXITCODE -ne 0){throw 'Prototype generation failed'}
$buildTool='C:\Program Files (x86)\Microsoft Visual Studio\2022\BuildTools\MSBuild\Current\Bin\MSBuild.exe'
$delphi='C:\Program Files (x86)\Embarcadero\Studio\23.0\bin\rsvars.bat'
function Build([string]$project,[string]$platform,[string]$config,[string]$log){
  $command='call "'+$delphi+'" >nul && "'+$buildTool+'" "'+$project+'" /t:Rebuild /p:Platform='+$platform+' /p:Config='+$config+' /v:quiet /nologo'
  & $env:ComSpec /c $command >$log 2>&1
  if($LASTEXITCODE -ne 0){Get-Content $log -Tail 20;throw "Build failed: $project $platform $config"}
}
$previousCommit=$env:VITTIX_B9_RUN_COMMIT
$manifest=[Collections.Generic.List[object]]::new()
try{
  $env:VITTIX_B9_RUN_COMMIT=$sha
  foreach($platform in @('Win32','Win64')){
    foreach($config in @('Debug','Release')){
      $tag="$platform-$config"
      $out=Join-Path $results $tag.ToLowerInvariant()
      Build 'tests/probes/b9/B9FinancialProbe.dproj' $platform $config (Join-Path $logs "$tag-build.log")
      $exe=Join-Path $repo "build/$platform/$config/b9/B9FinancialProbe.exe"
      & $exe $out all > (Join-Path $logs "$tag-probes.log") 2>&1
      if($LASTEXITCODE -ne 0){throw "Unexpected probe failure: $tag"}
      $json=Get-Content (Join-Path $out 'all.json') -Raw|ConvertFrom-Json
      $backend=@($json.events|Where-Object{$_.category -eq 'environment' -and $_.name -eq 'Firebird'})
      $manifest.Add([pscustomobject]@{kind='probes';platform=$platform;configuration=$config;exeSHA256=(Get-FileHash $exe).Hash;firebird=$backend[0].verdict;unexpectedFailures=$json.unexpectedFailures})
      Write-Output "PASS B9 probes $tag; Firebird=$($backend[0].verdict)"
    }
    Build 'tests/VittixDBGridTests.dproj' $platform 'Release' (Join-Path $logs "baseline-$platform-build.log")
    $previousAudit=$env:VITTIX_FIREBIRD_AUDIT_FILE
    try{
      $env:VITTIX_FIREBIRD_AUDIT_FILE=Join-Path $logs "baseline-$platform-firebird.txt"
      [IO.File]::WriteAllText($env:VITTIX_FIREBIRD_AUDIT_FILE,'')
      & (Join-Path $repo "build/$platform/Release/VittixDBGridTests.exe") -cm:Quiet "-xml:$logs/baseline-$platform.xml" > (Join-Path $logs "baseline-$platform.log") 2>&1
      if($LASTEXITCODE -ne 0){throw "Baseline failed: $platform"}
      $states=@(Get-Content $env:VITTIX_FIREBIRD_AUDIT_FILE)
      $manifest.Add([pscustomobject]@{kind='baseline';platform=$platform;configuration='Release';firebirdExecuted=@($states|Where-Object{$_ -eq 'available'}).Count;firebirdEnvironmentSkipped=@($states|Where-Object{$_ -eq 'unavailable'}).Count})
    }finally{$env:VITTIX_FIREBIRD_AUDIT_FILE=$previousAudit}
    Write-Output "PASS unchanged Release regression suite $platform"
  }
  $exe=Join-Path $repo 'build/Win32/Release/b9/B9FinancialProbe.exe'
  & $exe (Join-Path $results 'win32-release') profile > (Join-Path $logs 'profile.log') 2>&1
  if($LASTEXITCODE -ne 0){throw 'Profile failure'}
  if(-not $SkipPerformance){
    & $exe (Join-Path $results 'win32-release') performance
    if($LASTEXITCODE -ne 0){throw 'Performance prototype correctness failure'}
  }
}finally{$env:VITTIX_B9_RUN_COMMIT=$previousCommit}
$hashes=@(Get-ChildItem tests/probes/b9 -File|Where-Object{$_.Extension -ne '.res'}|ForEach-Object{[pscustomobject]@{file=$_.Name;sha256=(Get-FileHash $_.FullName).Hash}})
[ordered]@{productionBaseline='cf5ede9018d2eddeea597538021a491f4c63d173';probeSourceCommit=$sha;artifacts=@($manifest);probeSourceSHA256=$hashes}|ConvertTo-Json -Depth 8|Set-Content (Join-Path $results 'verification.json')
if(@(git diff --name-only cf5ede9 -- source packages).Count -ne 0){throw 'Production files changed during investigation'}
