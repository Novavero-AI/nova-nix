<#
.SYNOPSIS
  Fails unless nova-nix self uninstall removes an install that the installer
  made for one user, and what it was asked to remove alone.

.DESCRIPTION
  Installs a nova-nix with the installer for the account that runs the script,
  and removes it with the program itself. The installer sets up C:\nix, which
  the script removes at the end, so it is for a machine that is thrown away.

  A dry run has to change nothing, and so does an uninstall that nobody can be
  asked about. An uninstall that a file held open stops has to say so and leave
  an install that the next run removes. Without --remove-store the store stays,
  and with it nothing of nova-nix does. A setting that nova-nix pc holds is
  given back. No file of the program may be left where the program deleted
  itself.

.PARAMETER Release
  The folder with the bin and share of the nova-nix to install.

.PARAMETER Installer
  The installer, install.ps1 of install-nova-nix.
#>
[CmdletBinding()]
param(
  [Parameter(Mandatory)]
  [string]$Release,
  [Parameter(Mandatory)]
  [string]$Installer
)

$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest

$archive = 'nova-nix-windows-x64'
$programs = Join-Path $env:LOCALAPPDATA 'Programs'
$root = Join-Path $programs 'nova-nix'
$program = Join-Path $root 'bin\nova-nix.exe'
$app = 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Uninstall\nova-nix'
$work = Join-Path ([IO.Path]::GetTempPath()) 'nova-nix-check-uninstall'
$key = 'HKCU:\Software\nova-nix-check-uninstall'
$record = Join-Path $env:LOCALAPPDATA 'nova-nix\pc'

# The installer runs as a user runs it, in Windows PowerShell.
function Install-Release {
  & powershell.exe -NoProfile -ExecutionPolicy Bypass -File (Convert-Path -LiteralPath $Installer) -From $work | Out-Host
  if ($LASTEXITCODE -ne 0) { throw "the installer exited $LASTEXITCODE" }
}

# The user's Path, as it is written.
function Get-PathValue {
  (Get-Item -LiteralPath 'HKCU:\Environment').GetValue('Path', '', 'DoNotExpandEnvironmentNames')
}

# Run an uninstall and hold it to its exit code and to texts it has to print.
function Assert-Uninstall([int]$ExitCode, [string[]]$Arguments, [string[]]$Says) {
  # Nothing answers a question: the input is a pipe.
  $output = @('' | & $program self uninstall @Arguments 2>&1 | ForEach-Object { "$_" }) -join "`n"
  Write-Host "> nova-nix self uninstall $Arguments`n$output`n"
  if ($LASTEXITCODE -ne $ExitCode) { throw "nova-nix self uninstall $Arguments exited $LASTEXITCODE, not $ExitCode" }
  foreach ($text in $Says) {
    if (-not $output.Contains($text)) { throw "nova-nix self uninstall $Arguments does not say '$text'" }
  }
}

function Assert-Equal([string]$What, $Expected, $Actual) {
  if ($Expected -cne $Actual) { throw "${What}: expected`n$Expected`nfound`n$Actual" }
}

function Assert-There([string[]]$Paths, [bool]$There) {
  foreach ($path in $Paths) {
    if ((Test-Path -LiteralPath $path) -ne $There) { throw "$path is $(if ($There) { 'gone' } else { 'still there' })" }
  }
}

# The copy that deletes the program, and the program it renamed, go a moment
# after the command ends.
function Assert-NoLeftover {
  $deadline = (Get-Date).AddSeconds(30)
  do {
    $left = @(Get-ChildItem -LiteralPath $programs -Filter '.nova-nix-removed-*' -Force)
    if ($left.Count -eq 0) { return }
    Start-Sleep -Milliseconds 100
  } while ((Get-Date) -lt $deadline)
  throw "left behind: $($left.FullName -join ', ')"
}

Assert-There @($root, $app, $work, $key, $record, 'C:\nix') $false

# The release as its archive holds it, with the list of hashes beside it.
$unpacked = Join-Path $work $archive
[void][IO.Directory]::CreateDirectory($unpacked)
foreach ($folder in 'bin', 'share') {
  Copy-Item -LiteralPath (Join-Path $Release $folder) -Destination $unpacked -Recurse
}
Compress-Archive -LiteralPath $unpacked -DestinationPath "$unpacked.zip"
$hash = (Get-FileHash -LiteralPath "$unpacked.zip").Hash.ToLowerInvariant()
[IO.File]::WriteAllText((Join-Path $work 'SHA256SUMS'), "$hash  $archive.zip`n")
$before = Get-PathValue
Install-Release
$installed = Get-PathValue
[IO.File]::WriteAllText((Join-Path $work 'added'), 'kept in the store')
$added = "$(& $program store add --store C:\nix\store (Join-Path $work 'added'))".Trim()
if ($LASTEXITCODE -ne 0) { throw "store add exited $LASTEXITCODE" }

Assert-Uninstall 0 @('--dry-run', '--remove-store') @('Nothing was changed.', 'remove the store in C:\nix\store', 'remove the program and the folder')
Assert-Uninstall 1 @('--remove-store') @('there is no terminal to ask in')
Assert-There @($program, (Join-Path $root 'uninstall.ps1'), $app, $added) $true
Assert-Equal 'the Path after what changes nothing' $installed (Get-PathValue)

$held = [IO.File]::Open((Join-Path $root 'share\nova-nix\nix\fetchurl.nix'), 'Open', 'Read', 'None')
try {
  Assert-Uninstall 1 @('--yes') @('Waiting for another program to let go of', "could not remove nova-nix's files", 'Done:', 'Not done:', 'To carry on, run:')
} finally {
  $held.Dispose()
}
Assert-There @($program, $app) $true

Assert-Uninstall 0 @('--yes') @('nova-nix is uninstalled.', 'The store in C:\nix\store is kept')
Assert-There @($root, $app) $false
Assert-There @($added) $true
Assert-Equal 'the Path after the uninstall' $before (Get-PathValue)
Assert-NoLeftover

# Over the store that stayed, with a setting that nova-nix pc holds.
Install-Release
$plan = Join-Path $work 'pc.nix'
[IO.File]::WriteAllText($plan, '{ form = "pc-1"; changes = [ { kind = "registry"; key = "HKCU\\Software\\nova-nix-check-uninstall"; name = "Setting"; type = "dword"; value = 1; } ]; }')
& $program --store C:\nix\store pc switch $plan | Out-Host
if ($LASTEXITCODE -ne 0) { throw "pc switch exited $LASTEXITCODE" }
Assert-There @($key, $record) $true
Assert-Uninstall 0 @('--yes', '--remove-store') @('give back the settings nova-nix pc holds', 'nova-nix is uninstalled.')
Assert-There @($root, $app, $key, $record, 'C:\nix') $false
Assert-Equal 'the Path after the uninstall with the store' $before (Get-PathValue)
Assert-NoLeftover
Remove-Item -LiteralPath $work -Recurse -Force
