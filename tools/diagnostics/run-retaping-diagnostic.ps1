# Windows supervisor for one synthetic retaping diagnostic, with hard limits.
# Uses an explicitly selected isolated R library. No registry/WER changes,
# package installation, source edits, automatic fallback or automatic retry.
param(
  [Parameter(Mandatory)][string]$Library,
  [Parameter(Mandatory)][string]$Output,
  [string]$Root = (Resolve-Path (Join-Path $PSScriptRoot '..\..')).Path,
  [string]$Rscript = 'C:\Program Files\R\R-4.6.0\bin\x64\Rscript.exe',
  [ValidateSet('three-compartment', 'advan6', 'advan13')][string]$Scenario = 'three-compartment',
  [ValidateSet('nonmem_compatibility', 'liber_optimized')][string]$Policy = 'nonmem_compatibility',
  [ValidateSet('native', 'r')][string]$Coordinator = 'native',
  [ValidateRange(1, 20)][int]$Subjects = 20,
  [ValidateRange(1, 300)][int]$Seconds = 60,
  [ValidateRange(128, 4096)][int]$MemoryMB = 2048
)
$ErrorActionPreference = 'Stop'
$exe = (Resolve-Path -LiteralPath $Rscript).Path
$libraryPath = (Resolve-Path -LiteralPath $Library).Path
$rootPath = (Resolve-Path -LiteralPath $Root).Path
$outputPath = [IO.Path]::GetFullPath($Output)
$outputDirectory = Split-Path -Parent $outputPath
if (-not (Test-Path -LiteralPath $outputDirectory -PathType Container)) {
  throw 'Create the diagnostic output directory explicitly before running.'
}
foreach ($path in @($outputPath, "$outputPath.stdout.log", "$outputPath.stderr.log", "$outputPath.supervisor.json")) {
  if (Test-Path -LiteralPath $path) { throw "Refusing to overwrite diagnostic evidence: $path" }
}
if (-not ('LibeRDiagnostic.ProcessErrorMode' -as [type])) {
  Add-Type -TypeDefinition @'
using System.Runtime.InteropServices;
namespace LibeRDiagnostic {
  public static class ProcessErrorMode {
    [DllImport("kernel32.dll")] public static extern uint SetErrorMode(uint mode);
  }
}
'@
}
$info = New-Object Diagnostics.ProcessStartInfo
$info.FileName = $exe
$info.UseShellExecute = $false
$info.CreateNoWindow = $true
$info.RedirectStandardOutput = $true
$info.RedirectStandardError = $true
$info.WorkingDirectory = $rootPath
$arguments = @('--vanilla', (Join-Path $PSScriptRoot 'trace-population-retaping.R'),
  "--library=$libraryPath", "--root=$rootPath", "--output=$outputPath",
  "--scenario=$Scenario", "--policy=$Policy", "--coordinator=$Coordinator", "--subjects=$Subjects")
# ArgumentList avoids quoting bugs; older Windows PowerShell/.NET needs a
# quoted argument string. Paths here may contain spaces but never quotes.
if ($null -ne $info.PSObject.Properties['ArgumentList']) {
  foreach ($argument in $arguments) { $info.ArgumentList.Add($argument) }
} else {
  if (@($arguments | Where-Object { $_.Contains('"') }).Count) { throw 'Quotes are not supported in diagnostic paths.' }
  $info.Arguments = ($arguments | ForEach-Object { '"' + $_ + '"' }) -join ' '
}
$process = New-Object Diagnostics.Process
$process.StartInfo = $info
$clock = [Diagnostics.Stopwatch]::StartNew()
$reason = 'completed'
$peak = 0L
$started = $false
$previous = [LibeRDiagnostic.ProcessErrorMode]::SetErrorMode(0x8003)
try {
  # Child inherits only this process's error mode. No persistent Windows setting
  # is changed. Start Rscript's actual x64 executable, not the parent launcher.
  if (-not $process.Start()) { throw 'Unable to start isolated R diagnostic.' }
  $started = $true
  $stdout = $process.StandardOutput.ReadToEndAsync()
  $stderr = $process.StandardError.ReadToEndAsync()
  while (-not $process.WaitForExit(250)) {
    $process.Refresh()
    if ($process.HasExited) { break }
    $peak = [Math]::Max($peak, $process.WorkingSet64)
    if ($clock.Elapsed.TotalSeconds -ge $Seconds) { $reason = 'time-limit'; break }
    if ($process.WorkingSet64 -gt ([long]$MemoryMB * 1MB)) { $reason = 'memory-limit'; break }
  }
  if ($reason -ne 'completed' -and -not $process.HasExited) {
    # Only the exact Process object created above is terminated; no broad name
    # lookup, process sweep, or unrelated R session is involved.
    $process.Kill()
    $process.WaitForExit()
  }
  $exitCode = $process.ExitCode
  $exitUnsigned = [BitConverter]::ToUInt32([BitConverter]::GetBytes([int]$exitCode), 0)
  $exitHex = '0x{0:X8}' -f $exitUnsigned
  if ($reason -eq 'completed') {
    if ($exitHex -in @('0xC0000005', '0xC0000374', '0xC0000409', '0xC00000FD', '0xC000001D', '0xC0000094')) {
      $reason = 'native-exception-exit'
    } elseif ($exitCode -eq 2) { $reason = 'observed-fit-error' }
    elseif ($exitCode -ne 0) { $reason = 'tool-error' }
  }
  [IO.File]::WriteAllText("$outputPath.stdout.log", $stdout.Result)
  [IO.File]::WriteAllText("$outputPath.stderr.log", $stderr.Result)
  $summary = [ordered]@{
    reason = $reason; exit_code = $exitCode; exit_code_hex = $exitHex; elapsed_seconds = $clock.Elapsed.TotalSeconds
    process_id = $process.Id; process_started_utc = $process.StartTime.ToUniversalTime().ToString('o')
    executable = $exe; library = $libraryPath; source_root = $rootPath
    observed_peak_working_set_bytes = $peak; limit_seconds = $Seconds; limit_memory_mb = $MemoryMB
    scenario = $Scenario; policy = $Policy; coordinator = $Coordinator; subjects = $Subjects
  }
  [IO.File]::WriteAllText("$outputPath.supervisor.json", ($summary | ConvertTo-Json))
  $summary | ConvertTo-Json
} finally {
  try {
    if ($started -and -not $process.HasExited) {
      $process.Kill()
      $process.WaitForExit()
    }
  } finally {
    # Restoration must also happen if process inspection/cleanup itself fails.
    [LibeRDiagnostic.ProcessErrorMode]::SetErrorMode($previous) | Out-Null
    $process.Dispose()
  }
}
if ($reason -eq 'time-limit') { exit 124 }
if ($reason -eq 'memory-limit') { exit 125 }
exit $exitCode
