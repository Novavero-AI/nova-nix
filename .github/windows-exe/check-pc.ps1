<#
.SYNOPSIS
  Fails unless nova-nix pc sets the account's own settings and gives them back.

.DESCRIPTION
  Runs the commands as a user does, on the profile folder and the registry of
  the account that runs the script, so it is for a machine that is thrown
  away.  The settings are one of each kind: a file in the place of one that is
  there, a file in a folder that is not, a variable, an entry of the Path, a
  registry value in a key that is not there, and the numbers the mouse moves
  by, which have to be in force at once.  Once they are removed, the account
  has to be as it was: the file with its times and its access list, and the
  Path with its bytes and its type.

.PARAMETER Exe
  The nova-nix to check.
#>
[CmdletBinding()]
param(
  [Parameter(Mandatory)]
  [string]$Exe
)

$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest

# By its full path, since one command runs from another folder.
$program = Convert-Path -LiteralPath $Exe
$userFolder = [Environment]::GetFolderPath('UserProfile')
$record = Join-Path ([Environment]::GetFolderPath('LocalApplicationData')) 'nova-nix\pc'
$ownPlan = Join-Path ([Environment]::GetFolderPath('ApplicationData')) 'nova-nix\pc.nix'
$theirs = Join-Path $userFolder '.nova-nix-check'
$newFolder = Join-Path $userFolder 'nova-nix-check'
$key = 'HKCU:\Software\nova-nix-check'
$entry = 'C:\nova-nix-check'
$work = Join-Path ([IO.Path]::GetTempPath()) 'nova-nix-check-pc'

Add-Type -Namespace NovaNixCheck -Name User32 -MemberDefinition @'
[DllImport("user32.dll", SetLastError = true)]
public static extern bool SystemParametersInfoW(uint action, uint size, int[] values, uint flags);
'@

# The thresholds and the speed that the session's mouse moves by.
function Get-Mouse {
  $spiGetMouse = 3
  $values = [int[]]::new(3)
  if (-not [NovaNixCheck.User32]::SystemParametersInfoW($spiGetMouse, 0, $values, 0)) { throw 'SPI_GETMOUSE failed' }
  "$values"
}

function Get-UserPath {
  $environment = Get-Item -LiteralPath 'HKCU:\Environment'
  if ($environment.GetValueNames() -notcontains 'Path') { return 'none' }
  '{0}: {1}' -f $environment.GetValueKind('Path'), $environment.GetValue('Path', '', 'DoNotExpandEnvironmentNames')
}

# What the commands can change, as text.
function Get-Settings {
  $file = Get-Item -LiteralPath $theirs -Force
  @(
    "file: $([IO.File]::ReadAllText($theirs)), $($file.LastWriteTimeUtc.Ticks), $((Get-Acl -LiteralPath $theirs).Sddl)"
    "new folder: $(Test-Path -LiteralPath $newFolder)"
    "variables: $((Get-Item -LiteralPath 'HKCU:\Environment').GetValueNames() | Sort-Object)"
    "Path: $(Get-UserPath)"
    "key: $(Test-Path -LiteralPath $key)"
    "mouse: $(Get-Mouse)"
  ) -join "`n"
}

# Run a command and hold it to its exit code and to texts it has to print.
function Assert-Pc([int]$ExitCode, [string[]]$Arguments, [string[]]$Says) {
  $output = @(& $program pc @Arguments 2>&1 | ForEach-Object { "$_" }) -join "`n"
  Write-Host "> nova-nix pc $Arguments`n$output`n"
  if ($LASTEXITCODE -ne $ExitCode) { throw "nova-nix pc $Arguments exited $LASTEXITCODE, not $ExitCode" }
  foreach ($text in $Says) {
    if (-not $output.Contains($text)) { throw "nova-nix pc $Arguments does not say '$text'" }
  }
}

function Assert-Equal([string]$What, $Expected, $Actual) {
  if ($Expected -cne $Actual) { throw "${What}: expected`n$Expected`nfound`n$Actual" }
}

foreach ($path in $record, $ownPlan, $theirs, $newFolder, $key) {
  if (Test-Path -LiteralPath $path) { throw "$path is there already" }
}

try {
  [void][IO.Directory]::CreateDirectory($work)
  [IO.File]::WriteAllText((Join-Path $work 'ours.txt'), 'ours')
  [IO.File]::WriteAllText($theirs, 'theirs')
  (Get-Item -LiteralPath $theirs -Force).LastWriteTimeUtc = [DateTime]::new(2001, 2, 3, 4, 5, 6, [DateTimeKind]::Utc)
  $plan = Join-Path $work 'pc.nix'
  [IO.File]::WriteAllText($plan, @'
{
  form = "pc-1";
  changes = [
    { kind = "file"; path = ".nova-nix-check"; source = toString ./ours.txt; }
    { kind = "file"; path = "nova-nix-check/new.txt"; text = "new"; }
    { kind = "variable"; name = "NOVA_NIX_CHECK"; value = "%USERPROFILE%\\x"; expand = true; }
    { kind = "pathEntry"; entry = "C:\\nova-nix-check"; }
    { kind = "registry"; key = "HKCU\\Software\\nova-nix-check\\Inner"; name = "Setting"; type = "dword"; value = 1; }
    { kind = "registry"; key = "HKCU\\Control Panel\\Mouse"; name = "MouseThreshold1"; type = "string"; value = "0"; }
    { kind = "registry"; key = "HKCU\\Control Panel\\Mouse"; name = "MouseThreshold2"; type = "string"; value = "0"; }
    { kind = "registry"; key = "HKCU\\Control Panel\\Mouse"; name = "MouseSpeed"; type = "string"; value = "0"; }
  ];
}
'@)
  $before = Get-Settings

  Assert-Pc 0 @('plan', $plan) @('8 changes; nothing was changed')
  Assert-Pc 0 @('history') @('there is no generation yet')
  Assert-Pc 0 @('remove') @('nothing to give back')
  Assert-Pc 1 @('rollback') @('no generation is current')
  Assert-Equal 'before a switch' $before (Get-Settings)
  Assert-Equal 'a record before a switch' $false (Test-Path -LiteralPath $record)

  # Windows finds the record by this variable, and the profile folder without.
  $env:USERPROFILE = $work
  try {
    Assert-Pc 1 @('plan', $plan) @('USERPROFILE does not name your profile folder')
    # The folder has no AppData, which stops no other command.
    Assert-Equal 'a command in a profile with no AppData' '2' "$(& $program eval --expr '1 + 1')"
  } finally {
    $env:USERPROFILE = $userFolder
  }

  # The working directory has a pc.nix, which has to be named to be read.
  Push-Location -LiteralPath $work
  try {
    Assert-Pc 1 @('switch') @("there is no file of settings at $ownPlan")
  } finally {
    Pop-Location
  }
  Assert-Equal 'after a switch to no file' $before (Get-Settings)

  Assert-Pc 0 @('switch', $plan) @('generation 1 is current')
  Assert-Equal 'the file' 'ours' ([IO.File]::ReadAllText($theirs))
  Assert-Equal 'the new file' 'new' ([IO.File]::ReadAllText((Join-Path $newFolder 'new.txt')))
  Assert-Equal 'the variable' (Join-Path $userFolder 'x') ([Environment]::GetEnvironmentVariable('NOVA_NIX_CHECK', 'User'))
  Assert-Equal 'the entry' $entry (@([Environment]::GetEnvironmentVariable('Path', 'User') -split ';' | Where-Object { $_ })[-1])
  Assert-Equal 'the value' 1 (Get-ItemPropertyValue -LiteralPath "$key\Inner" -Name 'Setting')
  Assert-Equal 'the mouse' '0 0 0' (Get-Mouse)

  Assert-Pc 0 @('switch', $plan) @('nothing to change; generation 1 is current')

  Set-ItemProperty -LiteralPath "$key\Inner" -Name 'Setting' -Value 5
  Assert-Pc 1 @('switch', $plan) @('nothing was changed', 'nova-nix-check\Inner [Setting]')
  Assert-Equal 'the value changed by hand' 5 (Get-ItemPropertyValue -LiteralPath "$key\Inner" -Name 'Setting')
  Assert-Pc 0 @('switch', '--force', $plan) @('generation 2 is current')

  Assert-Pc 0 @('rollback') @('generation 1 is current')
  Assert-Pc 0 @('history') @('1  ', '2  ', '  current')

  Assert-Pc 0 @('remove') @('given back: 8 of 8 settings')
  Assert-Equal 'after the removal' $before (Get-Settings)
} finally {
  Remove-Item -LiteralPath $work, $record, $theirs -Recurse -Force -ErrorAction SilentlyContinue
}
