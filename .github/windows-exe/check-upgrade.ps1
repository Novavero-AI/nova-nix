<#
.SYNOPSIS
  Fails unless nova-nix upgrade puts a published release in the place of an
  install that the installer made, whole or not at all.

.DESCRIPTION
  Installs a nova-nix with the installer, for the account that runs the
  script, and upgrades that install.  The installer sets up C:\nix, which the
  script removes at the end with everything else, so it is for a machine that
  is thrown away.

  A dry run has to change nothing, and so does an upgrade that a file held
  open stops.  An upgrade then has to go through while a nova-nix runs from
  the install and while the working directory is its bin folder, neither of
  which lets Windows rename or delete all that is there.  The install then has
  to hold the release's files as they are published, and nothing that earlier
  upgrades left, one of them cut short.  The list of installed apps has to
  show the release, and the installer's own uninstaller has to remove
  everything.

.PARAMETER Release
  The folder with the bin and share of the nova-nix to install.

.PARAMETER Installer
  The installer, install.ps1 of install-nova-nix.

.PARAMETER To
  The published release to upgrade to, another one than the installed.
#>
[CmdletBinding()]
param(
  [Parameter(Mandatory)]
  [string]$Release,
  [Parameter(Mandatory)]
  [string]$Installer,
  [Parameter(Mandatory)]
  [string]$To
)

$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest

$archive = 'nova-nix-windows-x64'
$root = Join-Path $env:LOCALAPPDATA 'Programs\nova-nix'
$program = Join-Path $root 'bin\nova-nix.exe'
$previous = Join-Path $root 'previous'
$next = Join-Path $root 'next'
$app = 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Uninstall\nova-nix'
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

foreach ($path in $root, $app, $work, 'C:\nix') {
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
Invoke-Script @((Convert-Path -LiteralPath $Installer), '-From', $work)

# The release to upgrade to, as it is published.
Invoke-WebRequest -Uri "https://github.com/Novavero-AI/nova-nix/releases/download/v$To/$archive.zip" -OutFile (Join-Path $work 'published.zip')
Expand-Archive -LiteralPath (Join-Path $work 'published.zip') -DestinationPath (Join-Path $work 'published')

$before = Get-Listing $root 'upgrade.lock'
Assert-Upgrade 0 @('--dry-run', $To) @('Nothing was changed.', "nova-nix $To")
# Which release is the newest changes, so this one may have nothing to do.
Assert-Upgrade 0 @('--dry-run') @('nova-nix')
Assert-Equal 'the install after the dry runs' $before (Get-Listing $root 'upgrade.lock')

$held = [IO.File]::Open((Join-Path $root 'share\nova-nix\nix\fetchurl.nix'), 'Open', 'Read', 'Read')
try {
  Assert-Upgrade 1 @($To) @("Waiting for another program to let go of $(Join-Path $root 'share').", "cannot move $(Join-Path $root 'share') ", 'Nothing was changed.')
} finally {
  $held.Dispose()
}
Assert-Equal 'the install after an upgrade that a held file stopped' $before (Get-Listing $root 'upgrade.lock')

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

Invoke-Script @((Join-Path $root 'uninstall.ps1'), '-RemoveStore')
foreach ($path in $root, $app, 'C:\nix') {
  if (Test-Path -LiteralPath $path) { throw "$path is still there after the uninstall" }
}
Remove-Item -LiteralPath $work -Recurse -Force
