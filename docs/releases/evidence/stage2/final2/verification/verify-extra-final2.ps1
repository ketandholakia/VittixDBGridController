$ErrorActionPreference='Stop'
$dir=Get-Content build/release-stage2-current.txt
$entries=@()
function BuildExtra($project,$platform,$config,$name,$extra='') {
  $log=Join-Path $dir "final2-$name-$platform-$config-build.log"
  $cmd='call "C:\Program Files (x86)\Embarcadero\Studio\23.0\bin\rsvars.bat" >nul && "C:\Program Files (x86)\Microsoft Visual Studio\2022\BuildTools\MSBuild\Current\Bin\MSBuild.exe" "'+$project+'" /t:Rebuild /p:Config='+$config+' /p:Platform='+$platform+' '+$extra+' /v:quiet /nologo'
  & $env:ComSpec /c $cmd > $log 2>&1
  if($LASTEXITCODE){throw "Build failed: $name $platform $config"}
}
$resource=Join-Path $pwd 'demos/features-demo/VittixDBGridFullDemo.res'
$bytes=[IO.File]::ReadAllBytes($resource)
$oldClient=$env:VITTIX_FIREBIRD_CLIENT
try {
  foreach($platform in @('Win32','Win64')) {
    BuildExtra 'tests/probes/release-stage2/ExportPrecisionProbe.dproj' $platform Debug precision
    BuildExtra "$dir/compat-v220/LegacyConsumerProbe.dproj" $platform Debug compatibility
    if($platform -eq 'Win32'){$env:VITTIX_FIREBIRD_CLIENT='C:\Program Files (x86)\Firebird\Firebird_5_0\fbclient.dll'}
    else{$env:VITTIX_FIREBIRD_CLIENT=Join-Path $pwd 'build/b9a-verification/firebird-x64/fbclient.dll'}
    & "build/$platform/Debug/probes/release-stage2/ExportPrecisionProbe.exe" "$dir/precision-final2/$platform" > "$dir/final2-precision-$platform-run.log" 2>&1
    if($LASTEXITCODE){throw 'Native precision failed'}
    & "$dir/compat-v220/$platform/Debug/LegacyConsumerProbe.exe" "$dir/compat-v220/VittixDBGridForm.dfm" "$dir/compat-v220/final2-rewritten-$platform.dfm" > "$dir/final2-compatibility-$platform-run.log" 2>&1
    if($LASTEXITCODE){throw 'Actual old DFM streaming failed'}
    foreach($config in @('Debug','Release')) {
      $out="$dir/demo-final2/$platform/$config"
      New-Item -ItemType Directory -Force "$out/dcu" | Out-Null
      BuildExtra 'demos/features-demo/VittixDBGridFullDemo.dproj' $platform $config demo ('/p:DCC_ExeOutput="'+$out+'" /p:DCC_DcuOutput="'+$out+'/dcu" /p:PostBuildEvent=')
      $entries+=[pscustomobject]@{kind='demo';platform=$platform;configuration=$config;passed=$true;exeSHA256=(Get-FileHash "$out/VittixDBGridFullDemo.exe").Hash}
    }
    foreach($probe in @('precision','compatibility')) {
      $exe=if($probe -eq 'precision'){"build/$platform/Debug/probes/release-stage2/ExportPrecisionProbe.exe"}else{"$dir/compat-v220/$platform/Debug/LegacyConsumerProbe.exe"}
      $entries+=[pscustomobject]@{kind=$probe;platform=$platform;configuration='Debug';passed=$true;exeSHA256=(Get-FileHash $exe).Hash}
    }
    "PASS extra builds/native probes $platform"
  }
} finally {
  [IO.File]::WriteAllBytes($resource,$bytes)
  $env:VITTIX_FIREBIRD_CLIENT=$oldClient
}
if(Test-Path tests/probes/release-stage2/ExportPrecisionProbe.res) {
  Move-Item -LiteralPath tests/probes/release-stage2/ExportPrecisionProbe.res -Destination "$dir/ExportPrecisionProbe-final2-generated.res"
}
$entries | ConvertTo-Json -Depth 4 | Set-Content "$dir/final2-extra-builds.json" -Encoding UTF8
$python='C:\Program Files\WindowsApps\OpenAI.CodexPrimaryRuntime.v26-1123-915-0_26.1123.915.0_x64__3k8sg7r9htsxt\dependencies\python\python.exe'
& $python tests/probes/release-stage2/verify_export_precision.py "$dir/precision-final2/Win32" "$dir/precision-final2/Win64"
if($LASTEXITCODE){throw 'Independent final precision failed'}
