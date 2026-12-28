<#
.SYNOPSIS
  Fails unless nova-nix self install puts the release it is part of in the
  place of an install that the installer made, whole or not at all, and nova-nix
  self upgrade refuses a release that has no self install.

.DESCRIPTION
  Installs a nova-nix with the installer, for the account that runs the
  script or for every user, and installs over that with the program of a copy
  of the release, unpacked, as self upgrade does with a release it downloads.
  The installer sets up C:\nix, which the script removes at the end with
  everything else, so it is for a machine that is thrown away.

  A self upgrade to a published release with no self install has to be refused,
  changing nothing. A dry run of the install has to change nothing, and so does
  an install that a file held open stops. An install then has to go through
  while a nova-nix runs from the install and while the working directory is its
  bin folder, neither of which lets Windows rename or delete all that is there.
  The install then has to hold the new release's files, and nothing of the old
  one or that earlier upgrades left, one of them cut short. The list of
  installed apps has to show the release. A self upgrade to the release that is
  installed then has to do what is missing of the install, and the program's own
  uninstall has to remove everything.

  An install for every user runs the daemon as a service, and refuses a store of
  the user's own. After every install, the service has to run the release that
  is then installed, with the build accounts and the nix.conf there were, and
  start with Windows. An install whose service cannot listen has to bring the
  old release and its service back, and Windows, which plans to start the
  service that failed again, must not do so meanwhile. One that was cut short
  leaves the service stopped and disabled, and the next one sets it up and
  starts it. A service that was stopped on purpose stays stopped.

.PARAMETER Release
  The folder with the bin and share of the nova-nix to install.

.PARAMETER Installer
  The installer, install.ps1 of install-nova-nix.

.PARAMETER Refused
  A published release with no self install, which self upgrade refuses.

.PARAMETER EveryUser
  Install for every user of the machine, which takes an elevated process.
#>
[CmdletBinding()]
param(
  [Parameter(Mandatory)]
  [string]$Release,
  [Parameter(Mandatory)]
  [string]$Installer,
  [Parameter(Mandatory)]
  [string]$Refused,
  [switch]$EveryUser
)

$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest

$archive = 'nova-nix-windows-x64'
$root = if ($EveryUser) { Join-Path $env:ProgramW6432 'nova-nix' } else { Join-Path $env:LOCALAPPDATA 'Programs\nova-nix' }
$program = Join-Path $root 'bin\nova-nix.exe'
$previous = Join-Path $root 'previous'
$next = Join-Path $root 'next'
$app = "$(if ($EveryUser) { 'HKLM' } else { 'HKCU' }):\Software\Microsoft\Windows\CurrentVersion\Uninstall\nova-nix"
$settings = Join-Path $env:ProgramData 'nix'
$setting = "# kept`n"
$work = Join-Path ([IO.Path]::GetTempPath()) 'nova-nix-check-upgrade'
$unpacked = Join-Path $work $archive
$new = Join-Path $work "new\$archive"
$newProgram = Join-Path $new 'bin\nova-nix.exe'
# What the installed release has and the new one does not.
$extra = 'share\nova-nix\another-release'
$scope = @(if ($EveryUser) { '--daemon' })

# The installer and the uninstaller run as a user runs them, in Windows
# PowerShell.
function Invoke-Script([string[]]$Arguments) {
  & powershell.exe -NoProfile -ExecutionPolicy Bypass -File @Arguments | Out-Host
  if ($LASTEXITCODE -ne 0) { throw "$Arguments exited $LASTEXITCODE" }
}

# Every file of a folder with its hash, but for those by the names given, which
# are relative to the folder.
function Get-Listing([string]$Folder, [string[]]$Except) {
  $lines = foreach ($file in Get-ChildItem -LiteralPath $Folder -Recurse -File -Force) {
    $name = [IO.Path]::GetRelativePath($Folder, $file.FullName)
    if ($name -notin $Except) { "$name $((Get-FileHash -LiteralPath $file.FullName).Hash)" }
  }
  ($lines | Sort-Object) -join "`n"
}

# Run a self command of a program and hold it to its exit code and to texts it
# has to print.
function Assert-Self([int]$ExitCode, [string]$Exe, [string[]]$Arguments, [string[]]$Says) {
  $output = @(& $Exe self @Arguments 2>&1 | ForEach-Object { "$_" }) -join "`n"
  Write-Host "> $Exe self $Arguments`n$output`n"
  if ($LASTEXITCODE -ne $ExitCode) { throw "nova-nix self $Arguments exited $LASTEXITCODE, not $ExitCode" }
  foreach ($text in $Says) {
    if (-not $output.Contains($text)) { throw "nova-nix self $Arguments does not say '$text'" }
  }
}

# Install the unpacked new release over the install, as an upgrade does.
function Assert-NewInstall([int]$ExitCode, [string[]]$Says) {
  Assert-Self $ExitCode $newProgram (@('install') + $scope + '--yes') $Says
}

function Assert-Equal([string]$What, $Expected, $Actual) {
  if ($Expected -cne $Actual) { throw "${What}: expected`n$Expected`nfound`n$Actual" }
}

# The process of the service, or nothing where there is no service.
function Get-ServiceProcess {
  Get-CimInstance -ClassName Win32_Service -Filter "Name = 'nova-nix'" | ForEach-Object ProcessId
}

. (Join-Path $PSScriptRoot 'service-release.ps1')

# Fails unless the service of an install for every user is a release, with the
# build accounts and the settings that the script gave it, and starts with
# Windows, and every file of the install is the administrators', as the service
# asks.
function Assert-Service([string]$Version) {
  if (-not $EveryUser) { return }
  Assert-Equal 'the release that the service says it is' "nova-nix $Version" (Read-ServiceRelease)
  $accounts = Get-LocalUser | Where-Object Name -Match '^nix(bld|fod)\d+$' | ForEach-Object Name | Sort-Object
  Assert-Equal 'the build accounts' 'nixbld1 nixbld2 nixbld3 nixfod1 nixfod2' ($accounts -join ' ')
  Assert-Equal 'the startup type of the service' 'AutomaticDelayedStart' "$((Get-Service -Name nova-nix).StartupType)"
  Assert-Equal 'the settings' $setting ([IO.File]::ReadAllText((Join-Path $settings 'nix.conf')))
  $others = Get-ChildItem -LiteralPath $root -Recurse -Force | Where-Object { (Get-Acl -LiteralPath $_.FullName).Owner -cne 'BUILTIN\Administrators' } | ForEach-Object FullName
  Assert-Equal 'what does not belong to the administrators' '' ($others -join "`n")
}

# Installs the release that the script packaged, over any other.
function Install-Release {
  Invoke-Script (@((Convert-Path -LiteralPath $Installer), '-From', $work) + @(if ($EveryUser) { '-Daemon' }))
  if (-not $EveryUser) { return }
  [IO.File]::WriteAllText((Join-Path $settings 'nix.conf'), $setting)
  # Fewer build accounts than an install makes by itself.
  & $program daemon install --store C:\nix\store --build-accounts 3 --fixed-output-accounts 2 | Out-Host
  if ($LASTEXITCODE -ne 0) { throw "daemon install exited $LASTEXITCODE" }
  Start-Service -Name nova-nix
}

foreach ($path in @($root, $app, $work, 'C:\nix') + @(if ($EveryUser) { $settings })) {
  if (Test-Path -LiteralPath $path) { throw "$path is there already" }
}

# The release as its archive holds it, with the list of hashes beside it, which
# the installer installs, and a copy of it that is the new release. The publish
# workflow makes the notices from its build's plan, so a file stands in for them.
[void][IO.Directory]::CreateDirectory($unpacked)
foreach ($folder in 'bin', 'share') {
  Copy-Item -LiteralPath (Join-Path $Release $folder) -Destination $unpacked -Recurse
}
foreach ($document in Get-Content -LiteralPath (Join-Path $PSScriptRoot '..\executables\documents.txt')) {
  Copy-Item -LiteralPath (Join-Path $PSScriptRoot "..\..\$document") -Destination $unpacked
}
[IO.File]::WriteAllText((Join-Path $unpacked 'THIRD-PARTY-NOTICES.txt'), 'notices')
[void][IO.Directory]::CreateDirectory((Split-Path -Parent $new))
Copy-Item -LiteralPath $unpacked -Destination $new -Recurse
[IO.File]::WriteAllText((Join-Path $unpacked $extra), '')
Compress-Archive -LiteralPath $unpacked -DestinationPath "$unpacked.zip"
$hash = (Get-FileHash -LiteralPath "$unpacked.zip").Hash.ToLowerInvariant()
[IO.File]::WriteAllText((Join-Path $work 'SHA256SUMS'), "$hash  $archive.zip`n")
Install-Release
$version = "$(& $program --version)" -replace '^nova-nix '
Assert-Service $version

# The store of an install for every user is its service's, so no user sets up
# one of their own beside it.
if ($EveryUser) {
  $output = @(& $program self install --store-only --yes 2>&1 | ForEach-Object { "$_" }) -join "`n"
  Write-Host "> nova-nix self install --store-only --yes`n$output`n"
  Assert-Equal 'the exit code of self install --store-only' 1 $LASTEXITCODE
  if (-not $output.Contains('nova-nix is installed for every user of this machine, and its store belongs to its service')) {
    throw 'nova-nix self install does not say that nova-nix is installed for every user'
  }
}

$before = Get-Listing $root 'upgrade.lock'
$process = Get-ServiceProcess
Assert-Self 1 $program @('upgrade', $Refused) @("nova-nix $Refused has no self install command")
# Which release is the newest changes, so this one may have nothing to do.
Assert-Self 0 $program @('upgrade', '--dry-run') @('nova-nix')
Assert-Self 0 $newProgram (@('install') + $scope + '--dry-run') (@('Nothing was changed.', "put nova-nix $version") + @(if ($EveryUser) { 'stop the service nova-nix' }))
Assert-Equal 'the install after a refused upgrade and the dry runs' $before (Get-Listing $root 'upgrade.lock')
Assert-Equal 'the process of the service after them' $process (Get-ServiceProcess)

$held = [IO.File]::Open((Join-Path $root 'share\nova-nix\nix\fetchurl.nix'), 'Open', 'Read', 'Read')
try {
  Assert-NewInstall 1 @("Waiting for another program to let go of $(Join-Path $root 'share').", "cannot move $(Join-Path $root 'share') ", 'Nothing was changed.')
} finally {
  $held.Dispose()
}
Assert-Equal 'the install after an install that a held file stopped' $before (Get-Listing $root 'upgrade.lock')
Assert-Service $version

if ($EveryUser) {
  # Has the service's pipe from when the service stops until the old program is
  # back in its place, so that the new service cannot listen and the old one can.
  # A file of the new release that it has open then keeps the upgrade from going
  # on until the time at which Windows planned to start the service that failed
  # again has passed, or it has started it.  It answers what the service is then.
  $holder = Start-ThreadJob -ArgumentList $program, (Join-Path $root 'share\nova-nix\nix\fetchurl.nix'), (Get-Date) -ScriptBlock {
    param([string]$Program, [string]$File, [datetime]$Begun)
    $ErrorActionPreference = 'Stop'
    $old = [IO.File]::GetLastWriteTimeUtc($Program)
    $pipe = $null
    while ($null -eq $pipe) {
      try { $pipe = [IO.Pipes.NamedPipeServerStream]::new('nova-nix-daemon', 'InOut', 1) } catch { Start-Sleep -Milliseconds 20 }
    }
    $open = $null
    try {
      while ([IO.File]::GetLastWriteTimeUtc($Program) -eq $old) { Start-Sleep -Milliseconds 20 }
      # The program is the last that comes in, so this is the new release's.
      $open = [IO.File]::Open($File, 'Open', 'Read', 'Read')
      while ([IO.File]::GetLastWriteTimeUtc($Program) -ne $old) { Start-Sleep -Milliseconds 20 }
      $pipe.Dispose()
      # The event of a service that failed names it first, and third the
      # milliseconds after which Windows starts it again.
      $failures = @{ LogName = 'System'; ProviderName = 'Service Control Manager'; Id = 7031; StartTime = $Begun }
      $deadline = (Get-Date).AddMinutes(1)
      do {
        if ((Get-Date) -gt $deadline) { throw 'no event says that the service failed' }
        Start-Sleep -Milliseconds 20
        $failed = Get-WinEvent -FilterHashtable $failures -ErrorAction SilentlyContinue | Where-Object { $_.Properties[0].Value -eq 'nova-nix daemon' } | Select-Object -First 1
      } while ($null -eq $failed)
      $planned = $failed.TimeCreated.AddMilliseconds([int]$failed.Properties[2].Value)
      $passed = $planned.AddSeconds(1)
      do {
        Start-Sleep -Milliseconds 20
        $status = "$((Get-Service -Name nova-nix).Status)"
      } while ($status -eq 'Stopped' -and (Get-Date) -lt $passed)
      $status
    } finally {
      $pipe.Dispose()
      if ($null -ne $open) { $open.Dispose() }
    }
  }
  try {
    Assert-NewInstall 1 @('the service does not work with the new release. The old one is back in its place. The service nova-nix runs again.', 'The new release failed with: ')
    Assert-Equal 'the service that failed, once Windows had planned to start it again' 'Stopped' (Receive-Job -Job $holder -Wait)
  } finally {
    Remove-Job -Job $holder -Force
  }
  Assert-Equal 'the install after an install whose service could not listen' $before (Get-Listing $root 'upgrade.lock')
  Assert-Service $version
}

# What an upgrade that ended leaves, and one that was cut short.
foreach ($leftover in (Join-Path $previous '7\bin'), (Join-Path $next 'release\bin')) {
  [void][IO.Directory]::CreateDirectory($leftover)
  Copy-Item -LiteralPath $program -Destination $leftover
}

# A nova-nix that runs until it is given its expression.
$start = [Diagnostics.ProcessStartInfo]::new($program, 'eval -')
$start.UseShellExecute = $false
$start.RedirectStandardInput = $true
$start.RedirectStandardOutput = $true
$running = [Diagnostics.Process]::Start($start)
try {
  # Both releases have one version, so the entry is given another to be written.
  Set-ItemProperty -LiteralPath $app -Name DisplayVersion -Value '0.0.0.0'
  Push-Location -LiteralPath (Join-Path $root 'bin')
  try {
    Assert-NewInstall 0 @("nova-nix $version is installed.")
  } finally {
    Pop-Location
  }
  Assert-Equal 'the release after the install' "nova-nix $version" "$(& $program --version)"
  Assert-Equal 'the release in the list of installed apps' $version (Get-ItemPropertyValue -LiteralPath $app -Name 'DisplayVersion')
  Assert-Equal 'what stays of the old release while it runs' (Join-Path $previous '1\bin\nova-nix.exe') (@(Get-ChildItem -LiteralPath $previous -Recurse -File -Force | ForEach-Object FullName) -join "`n")
  Assert-Equal 'the files of the release' (Get-Listing $new @()) (Get-Listing $root 'upgrade.lock', 'previous\1\bin\nova-nix.exe')
  if (Test-Path -LiteralPath $next) { throw 'the folder that the release arrived in is still there' }
  Assert-Service $version

  if ($running.HasExited) { throw "the nova-nix to keep running ended with $($running.ExitCode)" }
  # To the stream itself, since the writer around it may begin with a mark.
  $expression = [Text.Encoding]::ASCII.GetBytes('20 + 1')
  $running.StandardInput.BaseStream.Write($expression, 0, $expression.Length)
  $running.StandardInput.BaseStream.Close()
  Assert-Equal 'what the nova-nix that ran meanwhile printed' '21' $running.StandardOutput.ReadToEnd().Trim()
  $running.WaitForExit()
  Assert-Equal 'its exit code' 0 $running.ExitCode
} finally {
  if (-not $running.HasExited) { $running.Kill() }
}

# An upgrade to the release that runs does what an install left undone.
Remove-Item -LiteralPath $app
Assert-Self 0 $program @('upgrade', $version) @("nova-nix $version is installed.")
Assert-Equal 'the release in the list of installed apps after it' $version (Get-ItemPropertyValue -LiteralPath $app -Name 'DisplayVersion')
Assert-Self 0 $program @('upgrade', $version) @('nothing is missing')
Assert-Service $version

if ($EveryUser) {
  # Over what the install left.
  Install-Release
  Assert-Service $version
  # A service that was stopped on purpose is left stopped.
  Stop-Service -Name nova-nix
  Assert-NewInstall 0 @('The service nova-nix is stopped, and is not started.')
  Assert-Equal 'the service that was stopped' 'Stopped' "$((Get-Service -Name nova-nix).Status)"
  Start-Service -Name nova-nix
  Assert-Service $version
  # An install that waits for a file is ended as a machine that goes off ends it.
  $held = [IO.File]::Open((Join-Path $root 'share\nova-nix\nix\fetchurl.nix'), 'Open', 'Read', 'Read')
  $cut = Start-Process -FilePath $newProgram -ArgumentList 'self', 'install', '--daemon', '--yes' -NoNewWindow -PassThru
  try {
    (Get-Service -Name nova-nix).WaitForStatus('Stopped', [timespan]::FromMinutes(5))
  } finally {
    $cut.Kill()
    $cut.WaitForExit()
    $held.Dispose()
  }
  Assert-Equal 'the service after an install that was cut short' 'Stopped Disabled' (Get-Service -Name nova-nix | ForEach-Object { "$($_.Status) $($_.StartupType)" })
  Assert-NewInstall 0 @("nova-nix $version is installed.")
  Assert-Service $version
}

Assert-Self 0 $program (@('uninstall') + $scope + '--yes', '--remove-store') @('nova-nix is uninstalled.')
foreach ($path in $root, $app, 'C:\nix') {
  if (Test-Path -LiteralPath $path) { throw "$path is still there after the uninstall" }
}
if ($EveryUser) {
  if ($null -ne (Get-ServiceProcess)) { throw 'the service is still there after the uninstall' }
  Remove-Item -LiteralPath $settings -Recurse -Force
}
Remove-Item -LiteralPath $work -Recurse -Force
