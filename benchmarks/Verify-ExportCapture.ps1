param(
  [Parameter(Mandatory=$true)][string]$Reference,
  [Parameter(Mandatory=$true)][string]$Candidate
)
$ErrorActionPreference = 'Stop'
Add-Type -AssemblyName System.IO.Compression.FileSystem
foreach ($format in @('csv','tsv','text','html','xml','json')) {
  $a = Get-FileHash -Algorithm SHA256 -LiteralPath (Join-Path $Reference "$format.out")
  $b = Get-FileHash -Algorithm SHA256 -LiteralPath (Join-Path $Candidate "$format.out")
  if ($a.Hash -ne $b.Hash) { throw "$format differs" }
  Write-Output "$format byte-identical ($($a.Hash))"
}
$a = [IO.Compression.ZipFile]::OpenRead((Join-Path (Resolve-Path $Reference) 'xlsx.out'))
$b = [IO.Compression.ZipFile]::OpenRead((Join-Path (Resolve-Path $Candidate) 'xlsx.out'))
try {
  if ($a.Entries.Count -ne $b.Entries.Count) { throw 'XLSX entry count differs' }
  foreach ($entry in $a.Entries) {
    $other = $b.GetEntry($entry.FullName)
    if ($null -eq $other) { throw "Missing XLSX entry: $($entry.FullName)" }
    $x = $entry.Open()
    $y = $other.Open()
    $hash = [Security.Cryptography.SHA256]::Create()
    try {
      $left = [BitConverter]::ToString($hash.ComputeHash($x))
      $right = [BitConverter]::ToString($hash.ComputeHash($y))
      if ($left -ne $right) { throw "XLSX entry differs: $($entry.FullName)" }
      Write-Output "xlsx/$($entry.FullName) byte-identical"
    } finally { $hash.Dispose(); $x.Dispose(); $y.Dispose() }
  }
} finally { $a.Dispose(); $b.Dispose() }
