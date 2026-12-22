[CmdletBinding()]
param(
  [string]$RscriptPath = '',
  [string]$OutputRoot = (Join-Path $env:LOCALAPPDATA 'rsmFlow-validation'),
  [string]$PandocDir = '',
  [string]$LatexDir = '',
  [string]$AppendixCsv = '',
  [switch]$SkipDependencyInstall
)
$ErrorActionPreference = 'Stop'
$run = $null; $evidence = $null; $exitCode = 4
$vars = @('R_LIBS','R_LIBS_USER','R_LIBS_SITE','R_PROFILE_USER','R_ENVIRON_USER','R_CHECK_ENVIRON','R_BUILD_ENVIRON','RSTUDIO_PANDOC','PATH','_R_CHECK_FORCE_SUGGESTS_')
$old = @{}; foreach ($v in $vars) { $old[$v] = [Environment]::GetEnvironmentVariable($v,'Process') }
try {
  $version = ''
  $manifest = Join-Path $PSScriptRoot 'SOURCE_SHA256.txt'
  if (!(Test-Path -LiteralPath $manifest -PathType Leaf)) { throw 'Missing source manifest.' }
  $line = (Get-Content -LiteralPath $manifest -Raw).Trim()
  if ($line -match '^([a-fA-F0-9]{64})\s+\*?(rsmFlow_(?:0\.99\.1\.9002_11C(?:_repair_[a-z0-9-]{1,40})?|1\.0\.0_11C_candidate)_source_snapshot\.tar\.gz)$') {
    $expected = $Matches[1].ToUpperInvariant(); $archiveName = $Matches[2]; $version = if ($archiveName.StartsWith('rsmFlow_1.0.0_')) {'1.0.0'} else {'0.99.1.9002'}
  } else { throw 'Invalid 11C source manifest.' }
  $archive = Join-Path $PSScriptRoot $archiveName
  if (!(Test-Path -LiteralPath $archive -PathType Leaf)) { throw 'Missing snapshot.' }
  $actual = (Get-FileHash -LiteralPath $archive -Algorithm SHA256).Hash
  if ($actual -ne $expected) { throw 'Source SHA-256 mismatch. Do not extract.' }
  $os = Get-CimInstance Win32_OperatingSystem
  if ([int]$os.BuildNumber -lt 22000 -or [int]$os.ProductType -ne 1) { throw 'This launcher is intended for Windows 11 desktop.' }
  if (!$RscriptPath) {
    $cmd = Get-Command Rscript.exe -ErrorAction SilentlyContinue
    if ($cmd) { $RscriptPath = $cmd.Source }
    else {
      $base = Join-Path $env:ProgramFiles 'R'
      if (Test-Path -LiteralPath $base) {
        $candidates = @(Get-ChildItem -LiteralPath $base -Directory | Where-Object { $_.Name -match '^R-\d+(\.\d+){1,3}$' -and (Test-Path (Join-Path $_.FullName 'bin\Rscript.exe')) } | Sort-Object { [version]($_.Name.Substring(2)) } -Descending)
        if ($candidates.Count -gt 0) { $RscriptPath = Join-Path $candidates[0].FullName 'bin\Rscript.exe' }
      }
    }
  }
  if (!$RscriptPath -or !(Test-Path -LiteralPath $RscriptPath -PathType Leaf)) { throw 'Rscript.exe not found. Install R or specify -RscriptPath.' }
  $RscriptPath = (Resolve-Path -LiteralPath $RscriptPath).Path
  if ($PandocDir) { if (!(Test-Path (Join-Path $PandocDir 'pandoc.exe'))) { throw 'Invalid PandocDir.' }; $env:RSTUDIO_PANDOC = (Resolve-Path $PandocDir).Path }
  if ($LatexDir) { if (!(Test-Path (Join-Path $LatexDir 'xelatex.exe'))) { throw 'Invalid LatexDir.' }; $env:PATH = (Resolve-Path $LatexDir).Path + ';' + $env:PATH }
  if ($AppendixCsv) { $AppendixCsv = (Resolve-Path -LiteralPath $AppendixCsv).Path }
  $OutputRoot = [IO.Path]::GetFullPath($OutputRoot)
  $run = Join-Path $OutputRoot (('run-' + (Get-Date -Format 'yyyyMMdd-HHmmss') + '-' + [guid]::NewGuid().ToString('N').Substring(0,8)))
  $evidence = Join-Path $run 'evidence'; $lib = Join-Path $run 'library'; $site = Join-Path $run 'empty-site'; $source = Join-Path $run 'source'
  foreach ($p in @($evidence,$lib,$site,$source)) { New-Item -ItemType Directory -Path $p -Force | Out-Null }
  Copy-Item -LiteralPath $manifest -Destination $evidence
  @("Windows: $($os.Caption), build $($os.BuildNumber)","Rscript: $RscriptPath","Snapshot: $archiveName","SHA256: $actual","Start: $(Get-Date -Format o)","Library: $lib","Appendix: $(if($AppendixCsv){'local input supplied'}else{'not supplied'})") | Set-Content -LiteralPath (Join-Path $evidence 'launcher.txt') -Encoding UTF8
  Copy-Item -LiteralPath (Join-Path $PSScriptRoot 'REVISAO_MANUAL.csv') -Destination $evidence
  # Windows tar is used only after checking the known snapshot digest.
  $tar = Get-Command tar.exe -ErrorAction Stop
  & $tar.Source -xzf $archive -C $source
  if ($LASTEXITCODE -ne 0) { throw 'Snapshot extraction failed.' }
  $root = Join-Path $source 'rsmFlow'; $desc = Join-Path $root 'DESCRIPTION'
  if (!(Test-Path $desc) -or !(Select-String -LiteralPath $desc -Pattern ('^Version: ' + [regex]::Escape($version) + '$') -Quiet)) { throw 'Extracted source version mismatch.' }
  $env:R_LIBS = $lib; $env:R_LIBS_USER = $lib; $env:R_LIBS_SITE = $site
  $empty = Join-Path $run 'empty-startup'; New-Item -ItemType File -Path $empty | Out-Null
  $env:R_PROFILE_USER = $empty; $env:R_ENVIRON_USER = $empty; $env:R_CHECK_ENVIRON = $empty; $env:R_BUILD_ENVIRON = $empty; $env:_R_CHECK_FORCE_SUGGESTS_ = 'true'
  $mode = if($SkipDependencyInstall) {'noinstall'} else {'install'}
  $script = Join-Path $root 'scripts\VALIDATE_WINDOWS11.R'
  # Quote arguments for Start-Process, including directories with spaces.
  function Quote-Arg([string]$s) { if ($s.Contains('"')) { throw 'Unexpected quote in path.' }; return ('"' + $s + '"') }
  $arguments = @('--vanilla',(Quote-Arg $script),(Quote-Arg $evidence),$mode)
  if ($AppendixCsv) { $arguments += (Quote-Arg $AppendixCsv) }
  Write-Host "Validation folder: $run"
  Write-Host "Progress: $evidence\gates.csv (created by R). Logs: $evidence\logs"
  $p = Start-Process -FilePath $RscriptPath -ArgumentList ($arguments -join ' ') -WorkingDirectory $root -NoNewWindow -Wait -PassThru -RedirectStandardOutput (Join-Path $evidence 'orchestrator.stdout.log') -RedirectStandardError (Join-Path $evidence 'orchestrator.stderr.log')
  $exitCode = $p.ExitCode
  if ($exitCode -notin @(2,3)) { $exitCode = 4; Add-Content -LiteralPath (Join-Path $evidence 'launcher.txt') 'Unexpected R exit; inspect logs.' }
} catch {
  Write-Host "Launcher failure: $($_.Exception.Message)" -ForegroundColor Red
  if ($evidence -and (Test-Path $evidence)) { $_ | Out-String | Add-Content -LiteralPath (Join-Path $evidence 'launcher-error.log') }
} finally {
  foreach ($v in $vars) { [Environment]::SetEnvironmentVariable($v,$old[$v],'Process') }
  if ($evidence -and (Test-Path $evidence)) {
    try {
      Add-Content -LiteralPath (Join-Path $evidence 'launcher.txt') "Exit: $exitCode; End: $(Get-Date -Format o); Release: NOT APPROVED"
      $base = (Resolve-Path -LiteralPath $evidence).Path
      $entries = Get-ChildItem -LiteralPath $evidence -Recurse -File -Force | ForEach-Object { [pscustomobject]@{path=$_.FullName.Substring($base.Length+1); bytes=$_.Length; sha256=(Get-FileHash -LiteralPath $_.FullName -Algorithm SHA256).Hash} }
      $entries | Export-Csv -LiteralPath (Join-Path $evidence 'evidence_index.csv') -NoTypeInformation -Encoding UTF8
      # tar preserves nested logs and hidden files; archive only evidence, not the private library.
      $zip = Join-Path $run 'reports.zip'; $tar = Get-Command tar.exe -ErrorAction Stop
      & $tar.Source -a -cf $zip -C $run evidence
      if ($LASTEXITCODE -ne 0 -or !(Test-Path $zip)) { throw 'Evidence ZIP failed.' }
      (Get-FileHash -LiteralPath $zip -Algorithm SHA256).Hash + '  reports.zip' | Set-Content -LiteralPath (Join-Path $run 'reports.sha256.txt') -Encoding ASCII
      Write-Host "Keep evidence locally: $zip"
      Write-Host 'Manual review remains open. No automatic release.'
    } catch { Write-Host "Evidence packaging error: $($_.Exception.Message)" -ForegroundColor Red; $exitCode = 4 }
  }
}
exit $exitCode
