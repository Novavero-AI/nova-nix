<#
.SYNOPSIS
  Fails unless nova-nix self uninstall removes an install for one user, or for
  every user, what it was asked to remove alone, and nova-nix self install
  installs the release it is part of, for either, over nothing and over an
  install that the installer made.

.DESCRIPTION
  Installs a nova-nix for the account that runs the script, with the installer
  and with the program itself, and one for every user with the installer, and
  removes each with the program. They set up C:\nix, which the script removes
  at the end, so it is for a machine that is thrown away, and the process has
  to be elevated.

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

  An install for every user by the program is held to the same, and its
  service has to answer and take a path into the store.

  An uninstall of the install for every user has to leave nothing of the
  service, its build accounts and groups, the folder in Program Files, the
  machine's two Path entries or the entry in Installed apps. Without
  --remove-store the store stays and is the account's own, and with it C:\nix
  goes.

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
$sharedRoot = Join-Path $env:ProgramW6432 'nova-nix'
$sharedProgram = Join-Path $sharedRoot 'bin\nova-nix.exe'
. (Join-Path $PSScriptRoot 'service-release.ps1')
$sharedApp = 'HKLM:\Software\Microsoft\Windows\CurrentVersion\Uninstall\nova-nix'
$settings = Join-Path $env:ProgramData 'nix'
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
function Install-Release([string]$From = $work, [switch]$EveryUser) {
  $scope = @(if ($EveryUser) { '-Daemon' })
  & powershell.exe -NoProfile -ExecutionPolicy Bypass -File (Convert-Path -LiteralPath $Installer) -From $From @scope | Out-Host
  if ($LASTEXITCODE -ne 0) { throw "the installer exited $LASTEXITCODE" }
}

# The Path of the user, or of the machine, as it is written.
function Get-PathValue([string]$Key = 'HKCU:\Environment') {
  (Get-Item -LiteralPath $Key).GetValue('Path', '', 'DoNotExpandEnvironmentNames')
}

function Get-MachinePathValue {
  Get-PathValue 'HKLM:\SYSTEM\CurrentControlSet\Control\Session Manager\Environment'
}

# The services, build accounts and groups of an install for every user.
function Get-ServiceParts {
  @(Get-Service -Name 'nova-nix*' | ForEach-Object Name) +
  @(Get-LocalUser | Where-Object Name -Match '^nix(bld|fod)\d+$' | ForEach-Object Name) +
  @(Get-LocalGroup | Where-Object Name -In 'nixbld', 'nixfod' | ForEach-Object Name)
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
function Assert-NoLeftover([string]$Folder = $programs) {
  $deadline = (Get-Date).AddSeconds(30)
  do {
    $left = @(Get-ChildItem -LiteralPath $Folder -Filter '.nova-nix-removed-*' -Force)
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

# Fails unless the install in a folder is the release, file for file, listed
# with the command lines of its program, and a session that starts now finds it.
function Assert-Installed([string]$Version, [string]$Folder = $root, [string]$Listed = $app, [string]$Flags = '') {
  $exe = Join-Path $Folder 'bin\nova-nix.exe'
  # Beside a release, an install has its lock and the releases it replaced.
  $installed = @(Get-Files $Folder | Where-Object { $_ -ne 'upgrade.lock' -and $_ -notlike 'previous\*' })
  Assert-Equal 'the files installed' (@(Get-Files $unpacked) -join "`n") ($installed -join "`n")
  Assert-Equal 'the release installed' "nova-nix $Version" "$(& $exe --version)"
  $entry = Get-ItemProperty -LiteralPath $Listed
  Assert-Equal 'DisplayVersion' $Version $entry.DisplayVersion
  Assert-Equal 'InstallLocation' $Folder $entry.InstallLocation
  Assert-Equal 'UninstallString' "`"$exe`" self uninstall$Flags" $entry.UninstallString
  Assert-Equal 'QuietUninstallString' "`"$exe`" self uninstall$Flags --yes" $entry.QuietUninstallString
  $path = [Environment]::GetEnvironmentVariable('Path', 'Machine'), [Environment]::GetEnvironmentVariable('Path', 'User') -join ';'
  $found = "$(& pwsh -NoProfile -Command "`$env:Path = '$($path -replace "'", "''")'; (Get-Command nova-nix).Source")"
  Assert-Equal 'the nova-nix that a new session finds' $exe $found
}

# The same of the install for every user, whose service has to be that release
# and to take a path into the store. A second run has nothing to do.
function Assert-InstalledForEveryUser([string]$Version) {
  Assert-Installed $Version $sharedRoot $sharedApp ' --daemon'
  Assert-Equal 'the service' 'Running' "$((Get-Service -Name nova-nix).Status)"
  Assert-Equal 'the release that the service says it is' "nova-nix $Version" (Read-ServiceRelease)
  & $sharedProgram store add --store daemon (Join-Path $work 'added') | Out-Host
  if ($LASTEXITCODE -ne 0) { throw "store add through the service exited $LASTEXITCODE" }
  Assert-Self 0 @('install', '--daemon') @('is installed already, and nothing is missing') $sharedProgram
}

Assert-There @($root, $app, $sharedRoot, $sharedApp, $settings, $work, $key, $record, 'C:\nix') $false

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
Assert-Self 1 @('uninstall', '--daemon', '--yes') @('nova-nix self uninstall removes the one for you')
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

# For every user, over an install of the installer's, of this release with one
# more file.
$machinePath = Get-MachinePathValue
Install-Release $older -EveryUser
$sharedPath = Get-MachinePathValue
$running = "$((Get-Service -Name nova-nix).Status)"
$added = "$(& $sharedProgram store add --store daemon (Join-Path $work 'added'))".Trim()
if ($LASTEXITCODE -ne 0) { throw "store add exited $LASTEXITCODE" }

Assert-Self 1 @('uninstall', '--yes') @('nova-nix self uninstall --daemon') $sharedProgram
Assert-Self 0 @('uninstall', '--daemon', '--dry-run', '--remove-store') @('Nothing was changed.', 'take down the service nova-nix', 'stopping the service nova-nix', 'remove the store in C:\nix\store', 'once the service has handed it back') $sharedProgram
Assert-There @($sharedProgram, $sharedApp, $added) $true
Assert-Equal 'the service after the dry run' $running "$((Get-Service -Name nova-nix).Status)"
Assert-Equal "the machine's Path after what changes nothing" $sharedPath (Get-MachinePathValue)

Assert-Self 1 @('install', '--yes') @('nova-nix self install --daemon') $unpackedProgram
Assert-Self 0 @('install', '--daemon', '--dry-run') @('Nothing was changed.', 'stop the service nova-nix', 'add nova-nix to Installed apps') $unpackedProgram
Assert-There @((Join-Path $sharedRoot $extra), (Join-Path $sharedRoot 'uninstall.ps1')) $true
Assert-Equal 'the service after the dry run of an install' $running "$((Get-Service -Name nova-nix).Status)"
Assert-Self 0 @('install', '--daemon', '--yes') @("nova-nix $version is installed.") $unpackedProgram
Assert-InstalledForEveryUser $version

Assert-Self 0 @('uninstall', '--daemon', '--yes') @('nova-nix is uninstalled.', 'The store in C:\nix\store is kept') $sharedProgram
Assert-Equal 'the services, accounts and groups after the uninstall' '' ((Get-ServiceParts) -join ' ')
Assert-There @($sharedRoot, $sharedApp) $false
Assert-There @($added) $true
Assert-Equal "the machine's Path after the uninstall" $machinePath (Get-MachinePathValue)
Assert-NoLeftover $env:ProgramW6432
# It takes the store only where that is this account's alone.
Assert-Self 0 @('install', '--store-only', '--yes') @() $unpackedProgram

# Over the store that stayed, and then with the store.
Install-Release -EveryUser
Assert-Self 0 @('uninstall', '--daemon', '--yes', '--remove-store') @('nova-nix is uninstalled.') $sharedProgram
Assert-Equal 'the services, accounts and groups after the uninstall with the store' '' ((Get-ServiceParts) -join ' ')
Assert-There @($sharedRoot, $sharedApp, 'C:\nix') $false
Assert-Equal "the machine's Path after the uninstall with the store" $machinePath (Get-MachinePathValue)
Assert-NoLeftover $env:ProgramW6432

# By the program of the unpacked release, over nothing.
Assert-Self 0 @('install', '--daemon', '--dry-run') @('Nothing was changed.', 'set up the service nova-nix') $unpackedProgram
Assert-There @($sharedRoot, $sharedApp, 'C:\nix') $false
Assert-Self 0 @('install', '--daemon', '--yes') @("nova-nix $version is installed.") $unpackedProgram
Assert-InstalledForEveryUser $version
Assert-Self 0 @('uninstall', '--daemon', '--yes', '--remove-store') @('nova-nix is uninstalled.') $sharedProgram
Assert-Equal 'the services, accounts and groups after the last uninstall' '' ((Get-ServiceParts) -join ' ')
Assert-There @($sharedRoot, $sharedApp, 'C:\nix') $false
Assert-Equal "the machine's Path after the last uninstall" $machinePath (Get-MachinePathValue)
Assert-NoLeftover $env:ProgramW6432

Remove-Item -LiteralPath $settings -Recurse -Force
Remove-Item -LiteralPath $work -Recurse -Force
