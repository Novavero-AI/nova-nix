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
  Path with its bytes and its type.  A dry run comes before the command it is
  of, and has to leave the settings and the record as they are.

  Packages come next, small ones that are built here: the Path has to find the
  program of the generation that is current, a collection has to leave the
  packages of every generation, a package that cannot be had has to change
  nothing, and once all is removed a collection has to delete them, but for
  those of a generation that a rollback has brought back.

.PARAMETER Exe
  The nova-nix to check.

.PARAMETER Store
  The folder of a store for the packages, which is not there yet.
#>
[CmdletBinding()]
param(
  [Parameter(Mandatory)]
  [string]$Exe,

  [Parameter(Mandatory)]
  [string]$Store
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
  $output = @(& $program --store $Store pc @Arguments 2>&1 | ForEach-Object { "$_" }) -join "`n"
  Write-Host "> nova-nix pc $Arguments`n$output`n"
  if ($LASTEXITCODE -ne $ExitCode) { throw "nova-nix pc $Arguments exited $LASTEXITCODE, not $ExitCode" }
  foreach ($text in $Says) {
    if (-not $output.Contains($text)) { throw "nova-nix pc $Arguments does not say '$text'" }
  }
}

function Assert-Equal([string]$What, $Expected, $Actual) {
  if ($Expected -cne $Actual) { throw "${What}: expected`n$Expected`nfound`n$Actual" }
}

# The files that nova-nix keeps for the account, the record among them, as text.
function Get-Record {
  if (-not (Test-Path -LiteralPath $record)) { return 'none' }
  @(Get-ChildItem -LiteralPath $record -Recurse -Force | Sort-Object -Property FullName | ForEach-Object {
      if ($_.PSIsContainer) { $_.FullName } else { "$($_.FullName): $((Get-FileHash -LiteralPath $_.FullName).Hash), $($_.LastWriteTimeUtc.Ticks)" }
    }) -join "`n"
}

# Run a command as a dry run, hold it to texts it has to print, and hold what
# it could change to what that was.
function Assert-DryRun([string[]]$Arguments, [string[]]$Says) {
  $settings = Get-Settings
  $recorded = Get-Record
  Assert-Pc 0 ($Arguments + '--dry-run') $Says
  Assert-Equal "the settings after a dry run of pc $Arguments" $settings (Get-Settings)
  Assert-Equal "the record after a dry run of pc $Arguments" $recorded (Get-Record)
}

# Write a file of settings whose packages are this list.  A tool has one
# program, which says which tool it is of.
function Set-Packages([string]$Path, [string]$Packages) {
  [IO.File]::WriteAllText($Path, @'
let
  package = name: command: derivation {
    inherit name;
    system = builtins.currentSystem;
    builder = "cmd.exe";
    args = [ "/c" command ];
  };
  tool = name: package "check-${name}" "mkdir %out%\\bin && echo @echo tool ${name}>%out%\\bin\\nova-nix-check.cmd";
in
{
  form = "pc-1";
  changes = map (package: {
    kind = "package";
    path = package.outPath;
    inherit (package) drvPath;
    output = package.outputName;
  }) [ PACKAGES ];
}
'@.Replace('PACKAGES', $Packages))
}

# What a program that is started now finds as nova-nix-check, by what it says.
function Get-Tool {
  $own = $env:Path
  $env:Path = 'Machine', 'User' | ForEach-Object { [Environment]::GetEnvironmentVariable('Path', $_) } | Join-String -Separator ';'
  try {
    if (Get-Command nova-nix-check -ErrorAction SilentlyContinue) { "$(& nova-nix-check)" } else { 'none' }
  } finally {
    $env:Path = $own
  }
}

# The packages that a collection leaves in the store.
function Get-CollectedStore {
  & $program --store $Store store gc | Out-Host
  if ($LASTEXITCODE -ne 0) { throw "nova-nix store gc exited $LASTEXITCODE" }
  "$(Get-ChildItem -LiteralPath $Store -Directory -Filter '*-check-*' | ForEach-Object { $_.Name -replace '^[^-]*-' } | Sort-Object)"
}

foreach ($path in $record, $ownPlan, $theirs, $newFolder, $key, $Store) {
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
    { kind = "file"; path = "nova-nix-check/new.txt"; text = builtins.readFile (builtins.toFile "new.txt" "new"); }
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

  # The file reads a path that only its own evaluation makes.
  Assert-DryRun @('switch', $plan) @('8 changes; nothing was changed')
  Assert-Pc 0 @('history') @('there is no generation yet')
  Assert-Pc 0 @('remove') @('nothing to give back')
  Assert-Pc 1 @('rollback') @('no generation is current')
  Assert-Equal 'before a switch' $before (Get-Settings)
  Assert-Equal 'a record before a switch' $false (Test-Path -LiteralPath $record)

  # Windows finds the record by this variable, and the profile folder without.
  $env:USERPROFILE = $work
  try {
    Assert-Pc 1 @('switch', '--dry-run', $plan) @('USERPROFILE does not name your profile folder')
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
  Assert-DryRun @('switch', $plan) @('a switch is refused because of:', 'nova-nix-check\Inner [Setting]', '0 changes; nothing was changed')
  Assert-DryRun @('switch', '--force', $plan) @('5 -> 1', '1 change; nothing was changed')
  Assert-Equal 'the value changed by hand' 5 (Get-ItemPropertyValue -LiteralPath "$key\Inner" -Name 'Setting')
  Assert-Pc 0 @('switch', '--force', $plan) @('generation 2 is current')

  Assert-Pc 0 @('rollback') @('generation 1 is current')
  Assert-Pc 0 @('history') @('1  ', '2  ', '  current')

  Assert-DryRun @('remove') @('8 changes; nothing was changed')
  Assert-Pc 0 @('remove') @('given back: 8 of 8 settings')
  Assert-Equal 'after the removal' $before (Get-Settings)

  $packages = Join-Path $work 'packages.nix'
  Set-Packages $packages '(tool "one")'
  Assert-DryRun @('switch', $packages) @('package  check-one  added', 'the store lacks check-one', '1 change; nothing was changed')
  Assert-Equal 'a package that a dry run built' $false (Test-Path -Path (Join-Path $Store '*-check-one'))
  Assert-Pc 0 @('switch', $packages) @('building what the store lacks: check-one', 'generation 3 is current')
  Assert-Equal 'the first tool' 'tool one' (Get-Tool)
  Assert-Pc 0 @('switch', $packages) @('nothing to change; generation 3 is current')

  Set-Packages $packages '(tool "two")'
  Assert-Pc 0 @('switch', $packages) @('package  check-two  added', 'package  check-one  taken out', 'generation 4 is current')
  Assert-Equal 'the second tool' 'tool two' (Get-Tool)
  Assert-Equal 'what the generations keep' 'check-one check-two' (Get-CollectedStore)
  Assert-DryRun @('rollback') @('a rollback goes to generation 3', 'package  check-one  added', 'package  check-two  taken out', '2 changes; nothing was changed')
  Assert-Pc 0 @('rollback') @('generation 3 is current')
  Assert-Equal 'the tool after a rollback' 'tool one' (Get-Tool)

  $current = Get-Settings
  foreach ($refused in @(
      @('(tool "three") (package "check-broken" "exit 1")', 'check-broken'),
      @('(tool "three") (package "check-empty" "mkdir %out%")', 'check-empty has no program'),
      @('(tool "one") (tool "two")', 'both have the program nova-nix-check.cmd')
    )) {
    Set-Packages $packages $refused[0]
    Assert-Pc 1 @('switch', $packages) @('nothing was changed', $refused[1])
    Assert-Equal 'after a switch that is refused' $current (Get-Settings)
    Assert-Equal 'the tool after a switch that is refused' 'tool one' (Get-Tool)
  }
  # The packages of the last one are both in the store, so the dry run knows.
  Assert-DryRun @('switch', $packages) @('a switch is refused because of:', 'both have the program nova-nix-check.cmd')
  Assert-Equal 'what is kept after them' 'check-one check-two' (Get-CollectedStore)

  Assert-Pc 0 @('remove') @('package  check-one  taken out', 'given back: 1 of 1 settings')
  Assert-Equal 'after the packages are removed' $before (Get-Settings)

  Assert-Pc 0 @('rollback', '--to', '3') @('package  check-one  added', 'generation 3 is current')
  Assert-Equal 'what a rollback after a removal keeps' 'check-one' (Get-CollectedStore)
  Assert-Equal 'the tool after a rollback after a removal' 'tool one' (Get-Tool)
  Assert-Pc 0 @('remove') @('given back: 1 of 1 settings')
  Assert-Equal 'what is kept in the end' '' (Get-CollectedStore)
  Assert-DryRun @('rollback', '--to', '3') @('the store lacks check-one; a rollback first fetches or builds what it lacks, and is refused where it cannot')
  Assert-Pc 1 @('rollback', '--to', '3') @('nothing was changed', 'no longer has the derivation that builds check-one')
  Assert-Equal 'after a rollback to a package that is gone' $before (Get-Settings)
} finally {
  Remove-Item -LiteralPath $work, $record, $theirs, $Store -Recurse -Force -ErrorAction SilentlyContinue
}

# Explicit, so that the status of the last command, which is refused as it
# should be, is not the script's.
exit 0
