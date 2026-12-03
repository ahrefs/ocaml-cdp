# Follows a program's DLL imports the way Windows searches for them (program folder, System32, Windows, then PATH)
# and prints, for each DLL, which copy is found and which imported functions that copy lacks.
param([Parameter(Mandatory)][string]$Program)

$ErrorActionPreference = 'Stop'

$objdumpCandidates = @('x86_64-w64-mingw32-objdump', 'objdump')
$objdump = $objdumpCandidates | ForEach-Object { Get-Command $_ -ErrorAction SilentlyContinue } | Select-Object -First 1
if (-not $objdump) {
  $opamRoot = & opam var root 2>$null
  $extraDirs = @("$opamRoot\.cygwin\root\bin", 'C:\msys64\mingw64\bin', 'C:\msys64\usr\bin')
  $objdump = $extraDirs | ForEach-Object { Join-Path $_ 'x86_64-w64-mingw32-objdump.exe'; Join-Path $_ 'objdump.exe' } |
    Where-Object { Test-Path -LiteralPath $_ } | Select-Object -First 1
}
if (-not $objdump) { throw 'no objdump found' }
$objdumpPath = if ($objdump -is [string]) { $objdump } else { $objdump.Source }
Write-Output "objdump: $objdumpPath"

$programPath = (Resolve-Path -LiteralPath $Program).Path
$programDir = Split-Path -Parent $programPath
$windowsDir = $env:WINDIR
$searchDirs = @($programDir, [Environment]::SystemDirectory, $windowsDir) + ($env:PATH -split ';' | Where-Object { $_ })

function Find-Dll([string]$name) {
  foreach ($dir in $searchDirs) {
    $candidate = Join-Path $dir $name
    if (Test-Path -LiteralPath $candidate -PathType Leaf) { return $candidate }
  }
  return $null
}

function Get-Imports([string]$path) {
  $imports = @{}
  $current = $null
  foreach ($line in (& $objdumpPath -p $path)) {
    if ($line -match '^\s*DLL Name: (\S+)') { $current = $Matches[1]; $imports[$current] = @(); continue }
    if ($line -match '^The ' -or $line -match '^PE File') { $current = $null; continue }
    if ($current -and $line -match '^\s+[0-9a-fA-F]+\s+\d+\s+(\S+)\s*$') { $imports[$current] += $Matches[1] }
  }
  return $imports
}

function Get-Exports([string]$path) {
  $names = New-Object 'System.Collections.Generic.HashSet[string]'
  $inTable = $false
  foreach ($line in (& $objdumpPath -p $path)) {
    if ($line -match '^\[Ordinal/Name Pointer\] Table') { $inTable = $true; continue }
    if ($inTable) {
      if ($line -match '^\s*\[\s*\d+\].*\s(\S+)\s*$') { [void]$names.Add($Matches[1]) }
      elseif ($line -match '^\s*$') { $inTable = $false }
    }
  }
  return ,$names
}

$queue = New-Object System.Collections.Queue
$visited = @{}
$queue.Enqueue($programPath)
while ($queue.Count -gt 0) {
  $module = $queue.Dequeue()
  $imports = Get-Imports $module
  foreach ($dll in $imports.Keys) {
    $lower = $dll.ToLower()
    if ($lower.StartsWith('api-ms-win-') -or $lower.StartsWith('ext-ms-')) { continue }
    $found = Find-Dll $dll
    if (-not $found) { Write-Output ("{0,-30} <- {1,-28} NOT FOUND" -f $dll, (Split-Path -Leaf $module)); continue }
    $exports = Get-Exports $found
    $missing = @($imports[$dll] | Where-Object { -not $exports.Contains($_) })
    $status = if ($missing.Count -gt 0) { "LACKS $($missing.Count): $($missing -join ', ')" } else { 'ok' }
    Write-Output ("{0,-30} <- {1,-28} {2}  [{3}]" -f $dll, (Split-Path -Leaf $module), $found, $status)
    $foundLower = $found.ToLower()
    if (-not $visited.ContainsKey($foundLower) -and -not $foundLower.StartsWith($windowsDir.ToLower())) {
      $visited[$foundLower] = $true
      $queue.Enqueue($found)
    }
  }
}
