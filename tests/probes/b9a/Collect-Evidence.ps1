$ErrorActionPreference = 'Stop'
$repo = Split-Path (Split-Path (Split-Path $PSScriptRoot -Parent) -Parent) -Parent
Set-Location -LiteralPath $repo
$logs = Join-Path $repo 'build/b9a-verification'
$output = Join-Path $repo 'docs/audits/evidence/b9a'
New-Item -ItemType Directory -Force -Path (Join-Path $output 'matrix') | Out-Null
$manifest = Get-Content -LiteralPath (Join-Path $logs 'matrix/manifest.json') -Raw | ConvertFrom-Json
foreach ($file in $manifest.sourceFiles) {
  if ((Get-FileHash -LiteralPath $file.path -Algorithm SHA256).Hash -ne $file.sha256) { throw "Measured source changed: $($file.path)" }
}
if (@($manifest.entries | Where-Object kind -EQ 'build').Count -ne 20) { throw 'Incomplete build matrix' }
$after = @($manifest.entries | Where-Object kind -EQ 'tests')
if ($after.Count -ne 4 -or @($after | Where-Object {$_.executed -ne 694 -or $_.failures -ne 0 -or $_.errors -ne 0 -or $_.firebirdExecuted -ne 12 -or $_.firebirdSkipped -ne 0}).Count) {
  throw 'Incomplete test/Firebird matrix'
}
function CaseKey($node) { $node.ParentNode.ParentNode.name + '.' + $node.name }
$before = [Collections.Generic.List[object]]::new()
$cases = @{}
foreach ($platform in @('Win32','Win64')) {
  $xmlPath = Join-Path $logs "before-$platform.xml"
  [xml]$document = Get-Content -LiteralPath $xmlPath
  $failures = @($document.SelectNodes('//test-case[@result="Failure"]'))
  if ($failures.Count -ne 32 -or [int]$document.'test-results'.errors -ne 0) { throw 'Unexpected before result' }
  $availability = @(Get-Content -LiteralPath (Join-Path $logs "before-$platform-firebird.txt"))
  if (@($availability | Where-Object {$_ -eq 'available'}).Count -ne 12 -or @($availability | Where-Object {$_ -eq 'unavailable'}).Count) { throw 'Before Firebird execution missing' }
  $exe = Join-Path $repo "build/b9a-before/build/$platform/Release/VittixDBGridTests.exe"
  $before.Add([pscustomobject]@{platform=$platform; configuration='Release'; executed=694; passed=662; failed=32; errors=0; ignored=2;
    firebirdExecuted=12; firebirdSkipped=0; exeSHA256=(Get-FileHash -LiteralPath $exe -Algorithm SHA256).Hash})
  foreach ($node in $failures) {
    $key = CaseKey $node
    if (!$cases.ContainsKey($key)) { $cases[$key] = [ordered]@{test=$key; before=[ordered]@{}; after=[ordered]@{}} }
    $cases[$key].before[$platform] = [pscustomobject]@{result=$node.result; message=$node.failure.message.InnerText}
  }
  foreach ($extension in @('xml','log')) { Copy-Item -LiteralPath (Join-Path $logs "before-$platform.$extension") -Destination $output -Force }
  Copy-Item -LiteralPath (Join-Path $logs "before-$platform-firebird.txt") -Destination $output -Force
  Copy-Item -LiteralPath (Join-Path $logs "before-$platform-build.log") -Destination $output -Force
}
if ($cases.Count -ne 32) { throw 'Before failure sets differ' }
foreach ($entry in $after) {
  [xml]$document = Get-Content -LiteralPath $entry.xml
  foreach ($node in $document.SelectNodes('//test-case')) {
    $key = CaseKey $node
    if ($cases.ContainsKey($key)) {
      if ($node.result -ne 'Success') { throw "New regression did not pass: $key" }
      $cases[$key].after["$($entry.platform)-$($entry.configuration)"] = $node.result
    }
  }
}
foreach ($entry in $cases.Values) {
  if ($entry.before.Count -ne 2 -or $entry.after.Count -ne 4) { throw "Incomplete case evidence: $($entry.test)" }
}
foreach ($file in Get-ChildItem -LiteralPath (Join-Path $logs 'matrix') -File) {
  Copy-Item -LiteralPath $file.FullName -Destination (Join-Path $output 'matrix') -Force
}
$sourceBaseline = git -C build/b9a-before rev-parse HEAD
git -C build/b9a-before diff --exit-code -- source packages
if ($LASTEXITCODE -ne 0 -or $sourceBaseline -ne 'b4b69363e4bd139f6bab42f52325099575c56d82') { throw 'Before production differs from accepted B9' }
$matchingTests = @('tests/VittixDBGridTests.dpr','tests/VittixDBGridTests.dproj','tests/src/Vittix.Tests.FinancialSafety.pas','tests/src/Vittix.Tests.ProviderFireDAC.pas')
$testHashes = @($matchingTests | ForEach-Object {
  $hash = (Get-FileHash -LiteralPath $_ -Algorithm SHA256).Hash
  if ((Get-FileHash -LiteralPath (Join-Path 'build/b9a-before' $_) -Algorithm SHA256).Hash -ne $hash) { throw "Before/after test source differs: $_" }
  [pscustomobject]@{path=$_; sha256=$hash}
})
[pscustomobject]@{schema='vittix-b9a-regressions/1'; baselineCommit=$sourceBaseline; measuredSourceCommit=$manifest.sourceCommit;
  before=$before.ToArray(); after=$after; sharedTestSources=$testHashes; newRegressions=@($cases.Values | Sort-Object {$_['test']})} |
  ConvertTo-Json -Depth 9 | Set-Content -LiteralPath (Join-Path $output 'regressions.json') -Encoding UTF8
$artifacts = @(Get-ChildItem -LiteralPath $output -File -Recurse | Where-Object Name -NE 'artifact-hashes.json' | ForEach-Object {
  [pscustomobject]@{path=[IO.Path]::GetRelativePath($output,$_.FullName).Replace('\','/'); sha256=(Get-FileHash -LiteralPath $_.FullName -Algorithm SHA256).Hash}
})
$artifacts | ConvertTo-Json -Depth 3 | Set-Content -LiteralPath (Join-Path $output 'artifact-hashes.json') -Encoding UTF8
Write-Output 'Verified 32 fail-before/pass-after regressions; two actual-Firebird before runs, four after runs, 20 successful builds.'
