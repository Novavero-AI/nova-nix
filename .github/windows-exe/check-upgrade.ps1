<#
.SYNOPSIS
  Fails unless nova-nix upgrade puts a published release in the place of an
  install that the installer made, whole or not at all.

.DESCRIPTION
  Installs a nova-nix with the installer, for the account that runs the
  script or for every user, and upgrades that install.  The installer sets up
  C:\nix, which the script removes at the end with everything else, so it is
  for a machine that is thrown away.

  A dry run has to change nothing, and so does an upgrade that a file held
  open stops.  An upgrade then has to go through while a nova-nix runs from
  the install and while the working directory is its bin folder, neither of
  which lets Windows rename or delete all that is there.  The install then has
  to hold the release's files as they are published, and nothing that earlier
  upgrades left, one of them cut short.  The list of installed apps has to
  show the release, and the installer's own uninstaller has to remove
  everything.

  An install for every user runs the daemon as a service.  After every upgrade,
  the service has to run the release that is then installed, with the build
  accounts and the nix.conf there were.  An upgrade whose service cannot listen
  has to bring the old release and its service back, and one that finds the
  service stopped has to leave it so.

.PARAMETER Release
  The folder with the bin and share of the nova-nix to install.

.PARAMETER Installer
  The installer, install.ps1 of install-nova-nix.

.PARAMETER To
  The published release to upgrade to, another one than the installed.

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
  [string]$To,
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

# Run an upgrade and hold it to its exit code and to texts it has to print.
function Assert-Upgrade([int]$ExitCode, [string[]]$Arguments, [string[]]$Says) {
  $output = @(& $program upgrade @Arguments 2>&1 | ForEach-Object { "$_" }) -join "`n"
  Write-Host "> nova-nix upgrade $Arguments`n$output`n"
  if ($LASTEXITCODE -ne $ExitCode) { throw "nova-nix upgrade $Arguments exited $LASTEXITCODE, not $ExitCode" }
  foreach ($text in $Says) {
    if (-not $output.Contains($text)) { throw "nova-nix upgrade $Arguments does not say '$text'" }
  }
}

function Assert-Equal([string]$What, $Expected, $Actual) {
  if ($Expected -cne $Actual) { throw "${What}: expected`n$Expected`nfound`n$Actual" }
}

# The process of the service, or nothing where there is no service.
function Get-ServiceProcess {
  Get-CimInstance -ClassName Win32_Service -Filter "Name = 'nova-nix'" | ForEach-Object ProcessId
}

# The release that the service says it is, in the greeting that the daemon's
# protocol begins with.
function Read-ServiceRelease {
  $pipe = [IO.Pipes.NamedPipeClientStream]::new('.', 'nova-nix-daemon', 'InOut', 'None', 'Identification')
  try {
    $pipe.Connect(10000)
    $writer = [IO.BinaryWriter]::new($pipe)
    $reader = [IO.BinaryReader]::new($pipe)
    $writer.Write([uint64]0x6e697863)
    if ($reader.ReadUInt64() -ne 0x6478696f) { throw 'the service does not speak the protocol of a daemon' }
    [void]$reader.ReadUInt64()
    # Version 1.35 of the protocol, no processor to run on and no reserved space.
    foreach ($word in 0x123, 0, 0) { $writer.Write([uint64]$word) }
    [Text.Encoding]::UTF8.GetString($reader.ReadBytes($reader.ReadUInt64()))
  } finally {
    $pipe.Dispose()
  }
}

# Fails unless the service of an install for every user is a release, with the
# build accounts and the settings that the script gave it, and every file of the
# install is the administrators', as the service asks.
function Assert-Service([string]$Version) {
  if (-not $EveryUser) { return }
  Assert-Equal 'the release that the service says it is' "nova-nix $Version" (Read-ServiceRelease)
  $accounts = Get-LocalUser | Where-Object Name -Match '^nix(bld|fod)\d+$' | ForEach-Object Name | Sort-Object
  Assert-Equal 'the build accounts' 'nixbld1 nixbld2 nixbld3 nixfod1 nixfod2' ($accounts -join ' ')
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

# The release as its archive holds it, with the list of hashes beside it.
$unpacked = Join-Path $work $archive
[void][IO.Directory]::CreateDirectory($unpacked)
foreach ($folder in 'bin', 'share') {
  Copy-Item -LiteralPath (Join-Path $Release $folder) -Destination $unpacked -Recurse
}
Compress-Archive -LiteralPath $unpacked -DestinationPath "$unpacked.zip"
$hash = (Get-FileHash -LiteralPath "$unpacked.zip").Hash.ToLowerInvariant()
[IO.File]::WriteAllText((Join-Path $work 'SHA256SUMS'), "$hash  $archive.zip`n")
Install-Release
$version = "$(& $program --version)" -replace '^nova-nix '
Assert-Service $version

# The release to upgrade to, as it is published.
Invoke-WebRequest -Uri "https://github.com/Novavero-AI/nova-nix/releases/download/v$To/$archive.zip" -OutFile (Join-Path $work 'published.zip')
Expand-Archive -LiteralPath (Join-Path $work 'published.zip') -DestinationPath (Join-Path $work 'published')

$before = Get-Listing $root 'upgrade.lock'
$process = Get-ServiceProcess
Assert-Upgrade 0 @('--dry-run', $To) (@('Nothing was changed.', "nova-nix $To") + @(if ($EveryUser) { 'stopping the service nova-nix', 'setting up the service nova-nix' }))
# Which release is the newest changes, so this one may have nothing to do.
Assert-Upgrade 0 @('--dry-run') @('nova-nix')
Assert-Equal 'the install after the dry runs' $before (Get-Listing $root 'upgrade.lock')
Assert-Equal 'the process of the service after the dry runs' $process (Get-ServiceProcess)

$held = [IO.File]::Open((Join-Path $root 'share\nova-nix\nix\fetchurl.nix'), 'Open', 'Read', 'Read')
try {
  Assert-Upgrade 1 @($To) @("Waiting for another program to let go of $(Join-Path $root 'share').", "cannot move $(Join-Path $root 'share') ", 'Nothing was changed.')
} finally {
  $held.Dispose()
}
Assert-Equal 'the install after an upgrade that a held file stopped' $before (Get-Listing $root 'upgrade.lock')
Assert-Service $version

if ($EveryUser) {
  # Has the service's pipe from when the service stops until the old program is
  # back in its place, so that the new service cannot listen and the old one can.
  $holder = Start-ThreadJob -ArgumentList $program -ScriptBlock {
    param([string]$Program)
    $old = [IO.File]::GetLastWriteTimeUtc($Program)
    $pipe = $null
    while ($null -eq $pipe) {
      try { $pipe = [IO.Pipes.NamedPipeServerStream]::new('nova-nix-daemon', 'InOut', 1) } catch { Start-Sleep -Milliseconds 20 }
    }
    try {
      while ([IO.File]::GetLastWriteTimeUtc($Program) -eq $old) { Start-Sleep -Milliseconds 20 }
      while ([IO.File]::GetLastWriteTimeUtc($Program) -ne $old) { Start-Sleep -Milliseconds 20 }
    } finally {
      $pipe.Dispose()
    }
  }
  try {
    Assert-Upgrade 1 @($To) @('the service does not work with the new release. The old one is back in its place. The service nova-nix runs again.', 'The new release failed with: ')
  } finally {
    Remove-Job -Job $holder -Force
  }
  Assert-Equal 'the install after an upgrade whose service could not listen' $before (Get-Listing $root 'upgrade.lock')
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
  Push-Location -LiteralPath (Join-Path $root 'bin')
  try {
    Assert-Upgrade 0 @($To) @('an earlier upgrade was cut short', "nova-nix $To is installed")
  } finally {
    Pop-Location
  }
  Assert-Equal 'the release after the upgrade' "nova-nix $To" "$(& $program --version)"
  Assert-Equal 'the release in the list of installed apps' $To (Get-ItemPropertyValue -LiteralPath $app -Name 'DisplayVersion')
  Assert-Equal 'what stays of the old release while it runs' (Join-Path $previous '1\bin\nova-nix.exe') (@(Get-ChildItem -LiteralPath $previous -Recurse -File -Force | ForEach-Object FullName) -join "`n")
  Assert-Equal 'the files of the release' (Get-Listing (Join-Path $work "published\$archive") @()) (Get-Listing $root 'upgrade.lock', 'uninstall.ps1', 'previous\1\bin\nova-nix.exe')
  if (Test-Path -LiteralPath $next) { throw 'the folder that the release arrived in is still there' }
  Assert-Service $To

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

if ($EveryUser) {
  # Over what the upgrade left, which has no upgrade command of its own.
  Install-Release
  Assert-Service $version
  Stop-Service -Name nova-nix
  Assert-Upgrade 0 @($To) @("nova-nix $To is installed", 'The service nova-nix was stopped, and the upgrade did not start it.')
  Assert-Equal 'the service that was stopped' 'Stopped' "$((Get-Service -Name nova-nix).Status)"
  Start-Service -Name nova-nix
  Assert-Service $To
}

Invoke-Script @((Join-Path $root 'uninstall.ps1'), '-RemoveStore')
foreach ($path in $root, $app, 'C:\nix') {
  if (Test-Path -LiteralPath $path) { throw "$path is still there after the uninstall" }
}
if ($EveryUser) {
  if ($null -ne (Get-ServiceProcess)) { throw 'the service is still there after the uninstall' }
  Remove-Item -LiteralPath $settings -Recurse -Force
}
Remove-Item -LiteralPath $work -Recurse -Force
