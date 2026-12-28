<#
.SYNOPSIS
  Fails unless nova-nix self uninstall removes an install for one user, what it
  was asked to remove alone, and nova-nix self install installs the release it
  is part of, over nothing and over an install that the installer made.

.DESCRIPTION
  Installs a nova-nix for the account that runs the script, with the installer
  and with the program itself, and removes it with the program. Both set up
  C:\nix, which the script removes at the end, so it is for a machine that is
  thrown away.

  A dry run of the uninstall has to change nothing, and so does an uninstall
  that nobody can be asked about. An uninstall that a file held open stops has
  to say so and leave an install that the next run removes. Without
  --remove-store the store stays, and with it nothing of nova-nix does. A
  setting that nova-nix pc holds is given back. No file of the program may be
  left where the program deleted itself.

  An install by the program is held to the files of the release archive, to
  what a new session finds, to the entry in Installed apps and to a second run
  from inside it that has nothing to do. The entry's own command line removes
  it. An install over one of the installer's takes away what its release has
  no more.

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
$work = Join-Path ([IO.Path]::GetTempPath()) 'nova-nix-check-self'
$key = 'HKCU:\Software\nova-nix-check-self'
$record = Join-Path $env:LOCALAPPDATA 'nova-nix\pc'
$unpacked = Join-Path $work $archive
$unpackedProgram = Join-Path $unpacked 'bin\nova-nix.exe'

# Archive a folder that holds a release, with the list of hashes beside it, as
# the installer takes it.
function Compress-Release([string]$From) {
  $zip = Join-Path $From "$archive.zip"
  Compress-Archive -LiteralPath (Join-Path $From $archive) -DestinationPath $zip
  $hash = (Get-FileHash -LiteralPath $zip).Hash.ToLowerInvariant()
  [IO.File]::WriteAllText((Join-Path $From 'SHA256SUMS'), "$hash  $archive.zip`n")
}

# The installer runs as a user runs it, in Windows PowerShell.
function Install-Release([string]$From = $work) {
  & powershell.exe -NoProfile -ExecutionPolicy Bypass -File (Convert-Path -LiteralPath $Installer) -From $From | Out-Host
  if ($LASTEXITCODE -ne 0) { throw "the installer exited $LASTEXITCODE" }
}

# The user's Path, as it is written.
function Get-PathValue {
  (Get-Item -LiteralPath 'HKCU:\Environment').GetValue('Path', '', 'DoNotExpandEnvironmentNames')
}

# Run a self command and hold it to its exit code and to texts it has to print.
function Assert-Self([int]$ExitCode, [string[]]$Arguments, [string[]]$Says, [string]$Exe = $program) {
  # Nothing answers a question: the input is a pipe.
  $output = @('' | & $Exe self @Arguments 2>&1 | ForEach-Object { "$_" }) -join "`n"
  Write-Host "> $Exe self $Arguments`n$output`n"
  if ($LASTEXITCODE -ne $ExitCode) { throw "self $Arguments exited $LASTEXITCODE, not $ExitCode" }
  foreach ($text in $Says) {
    if (-not $output.Contains($text)) { throw "self $Arguments does not say '$text'" }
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

# The files of a folder, by their path in it.
function Get-Files([string]$Folder) {
  $base = (Get-Item -LiteralPath $Folder).FullName
  Get-ChildItem -LiteralPath $base -Recurse -File -Force | ForEach-Object { $_.FullName.Substring($base.Length + 1) } | Sort-Object
}

# Fails unless the install is the release, file for file, listed with the
# command lines of the program, and a session that starts now finds it.
function Assert-Installed([string]$Version) {
  # Beside a release, an install has its lock and the releases it replaced.
  $installed = @(Get-Files $root | Where-Object { $_ -ne 'upgrade.lock' -and $_ -notlike 'previous\*' })
  Assert-Equal 'the files installed' (@(Get-Files $unpacked) -join "`n") ($installed -join "`n")
  Assert-Equal 'the release installed' "nova-nix $Version" "$(& $program --version)"
  $entry = Get-ItemProperty -LiteralPath $app
  Assert-Equal 'DisplayVersion' $Version $entry.DisplayVersion
  Assert-Equal 'InstallLocation' $root $entry.InstallLocation
  Assert-Equal 'UninstallString' "`"$program`" self uninstall" $entry.UninstallString
  Assert-Equal 'QuietUninstallString' "`"$program`" self uninstall --yes" $entry.QuietUninstallString
  $path = [Environment]::GetEnvironmentVariable('Path', 'Machine'), [Environment]::GetEnvironmentVariable('Path', 'User') -join ';'
  $found = "$(& pwsh -NoProfile -Command "`$env:Path = '$($path -replace "'", "''")'; (Get-Command nova-nix).Source")"
  Assert-Equal 'the nova-nix that a new session finds' $program $found
}

Assert-There @($root, $app, $work, $key, $record, 'C:\nix') $false

# The release as its archive holds it. The publish workflow makes the notices
# from its build's plan, so a file stands in for them here.
[void][IO.Directory]::CreateDirectory($unpacked)
foreach ($folder in 'bin', 'share') {
  Copy-Item -LiteralPath (Join-Path $Release $folder) -Destination $unpacked -Recurse
}
foreach ($document in Get-Content -LiteralPath (Join-Path $PSScriptRoot '..\executables\documents.txt')) {
  Copy-Item -LiteralPath (Join-Path $PSScriptRoot "..\..\$document") -Destination $unpacked
}
[IO.File]::WriteAllText((Join-Path $unpacked 'THIRD-PARTY-NOTICES.txt'), 'notices')
Compress-Release $work
$before = Get-PathValue
Install-Release
$installed = Get-PathValue
[IO.File]::WriteAllText((Join-Path $work 'added'), 'kept in the store')
$added = "$(& $program store add --store C:\nix\store (Join-Path $work 'added'))".Trim()
if ($LASTEXITCODE -ne 0) { throw "store add exited $LASTEXITCODE" }

Assert-Self 0 @('uninstall', '--dry-run', '--remove-store') @('Nothing was changed.', 'remove the store in C:\nix\store', 'remove the program and the folder')
Assert-Self 1 @('uninstall', '--remove-store') @('there is no terminal to ask in')
Assert-There @($program, (Join-Path $root 'uninstall.ps1'), $app, $added) $true
Assert-Equal 'the Path after what changes nothing' $installed (Get-PathValue)

$held = [IO.File]::Open((Join-Path $root 'share\nova-nix\nix\fetchurl.nix'), 'Open', 'Read', 'None')
try {
  Assert-Self 1 @('uninstall', '--yes') @('Waiting for another program to let go of', "could not remove nova-nix's files", 'Done:', 'Not done:', 'To carry on, run:')
} finally {
  $held.Dispose()
}
Assert-There @($program, $app) $true

Assert-Self 0 @('uninstall', '--yes') @('nova-nix is uninstalled.', 'The store in C:\nix\store is kept')
Assert-There @($root, $app) $false
Assert-There @($added) $true
Assert-Equal 'the Path after the uninstall' $before (Get-PathValue)
Assert-NoLeftover

# Over the store that stayed, with a setting that nova-nix pc holds.
Install-Release
$plan = Join-Path $work 'pc.nix'
[IO.File]::WriteAllText($plan, '{ form = "pc-1"; changes = [ { kind = "registry"; key = "HKCU\\Software\\nova-nix-check-self"; name = "Setting"; type = "dword"; value = 1; } ]; }')
& $program --store C:\nix\store pc switch $plan | Out-Host
if ($LASTEXITCODE -ne 0) { throw "pc switch exited $LASTEXITCODE" }
Assert-There @($key, $record) $true
Assert-Self 0 @('uninstall', '--yes', '--remove-store') @('give back the settings nova-nix pc holds', 'nova-nix is uninstalled.')
Assert-There @($root, $app, $key, $record, 'C:\nix') $false
Assert-Equal 'the Path after the uninstall with the store' $before (Get-PathValue)
Assert-NoLeftover

# By the program of the unpacked release, over nothing.
$version = "$(& $unpackedProgram --version)" -replace '^nova-nix '
Assert-Self 0 @('install', '--yes') @("nova-nix $version is installed.") $unpackedProgram
Assert-Installed $version
Assert-Self 0 @('install') @('is installed already')

# The quiet command line of the entry, started as Windows starts it.
$quiet = (Get-ItemProperty -LiteralPath $app).QuietUninstallString
if ($quiet -notmatch '^"([^"]+)" (.*)$') { throw "cannot read the command line $quiet" }
$uninstall = Start-Process -FilePath $Matches[1] -ArgumentList $Matches[2] -NoNewWindow -Wait -PassThru
Assert-Equal 'the exit code of the quiet uninstall' 0 $uninstall.ExitCode
Assert-There @($root, $app) $false
Assert-Equal 'the Path after the quiet uninstall' $before (Get-PathValue)

# Over an install of the installer's, of this release with one more file, which
# the install of the release has to take away.
$older = Join-Path $work 'older'
[void][IO.Directory]::CreateDirectory($older)
Copy-Item -LiteralPath $unpacked -Destination $older -Recurse
$extra = 'share\nova-nix\another-release'
[IO.File]::WriteAllText((Join-Path $older "$archive\$extra"), '')
Compress-Release $older
Install-Release $older
Assert-There @((Join-Path $root $extra), (Join-Path $root 'uninstall.ps1')) $true

Assert-Self 0 @('install', '--yes') @("nova-nix $version is installed.") $unpackedProgram
Assert-Installed $version

Assert-Self 0 @('uninstall', '--yes', '--remove-store') @('nova-nix is uninstalled.')
Assert-There @($root, $app, 'C:\nix') $false
Assert-NoLeftover
Remove-Item -LiteralPath $work -Recurse -Force
