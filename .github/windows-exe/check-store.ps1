<#
.SYNOPSIS
  Fails unless nova-nix self install --store-only sets up C:\nix, and the
  volume mounted there where one is.

.DESCRIPTION
  Makes C:\nix with the program, then mounts a new NTFS volume on a virtual
  disk in it and holds the program to each refusal such a volume meets until
  its root is put right, and to the access list it then writes to the folder
  and to the volume's root. It needs an elevated PowerShell, and removes C:\nix
  and the disk at the end, so it is for a machine that is thrown away.

.PARAMETER Exe
  The nova-nix to run.
#>
[CmdletBinding()]
param(
  [Parameter(Mandatory)]
  [string]$Exe
)

$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest

$program = Convert-Path -LiteralPath $Exe
$store = 'C:\nix'
$work = Join-Path ([IO.Path]::GetTempPath()) 'nova-nix-check-store'
$disk = Join-Path $work 'store.vhdx'
$diskMegabytes = 1024

# Run an install of the store and hold it to its exit code and to texts it has
# to print.
function Assert-Install([int]$ExitCode, [string[]]$Arguments, [string[]]$Says) {
  # Nothing answers a question: the input is a pipe.
  $output = @('' | & $program self install --store-only @Arguments 2>&1 | ForEach-Object { "$_" }) -join "`n"
  Write-Host "> nova-nix self install --store-only $Arguments`n$output`n"
  if ($LASTEXITCODE -ne $ExitCode) { throw "nova-nix self install exited $LASTEXITCODE, not $ExitCode" }
  foreach ($text in $Says) {
    if (-not $output.Contains($text)) { throw "nova-nix self install does not say '$text'" }
  }
}

# The owner and access list of an entry.
function Get-Security([string]$Path) {
  (Get-Acl -LiteralPath $Path).GetSecurityDescriptorSddlForm('Owner, Access')
}

# The access list of an entry.
function Get-Access([string]$Path) {
  (Get-Acl -LiteralPath $Path).GetSecurityDescriptorSddlForm('Access')
}

# A refused install, which leaves the folder and the volume's root as they were.
function Assert-Refused([string]$Says, [string]$VolumeRoot) {
  $before = "$(Get-Security $store)`n$(Get-Security $VolumeRoot)"
  Assert-Install 1 @('--yes') @('nothing was changed:', $Says)
  $after = "$(Get-Security $store)`n$(Get-Security $VolumeRoot)"
  if ($before -cne $after) { throw "a refusal changed an access list:`n$before`n$after" }
}

function Invoke-Icacls([string[]]$Arguments) {
  & icacls.exe @Arguments | Out-Host
  if ($LASTEXITCODE -ne 0) { throw "icacls exited $LASTEXITCODE" }
}

if (Test-Path -LiteralPath $store) { throw "$store is there already" }

Assert-Install 0 @('--dry-run') @('Nothing was changed.', 'make C:\nix for the store')
Assert-Install 1 @() @('there is no terminal to ask in')
if (Test-Path -LiteralPath $store) { throw "$store was made by a run that changes nothing" }
Assert-Install 0 @('--yes') @('C:\nix is ready for your store.')
if (-not (Get-Acl -LiteralPath $store).AreAccessRulesProtected) { throw "$store takes the list of the drive's root" }
Assert-Install 0 @() @('already has the access list of your store')

# diskpart makes the virtual disk's file, which the Storage module attaches;
# neither needs Hyper-V.
[void][IO.Directory]::CreateDirectory($work)
$number = $null
$script = Join-Path $work 'diskpart.txt'
[IO.File]::WriteAllText($script, "create vdisk file=`"$disk`" maximum=$diskMegabytes type=expandable`r`n")
& diskpart.exe /s $script | Out-Host
if ($LASTEXITCODE -ne 0) { throw "diskpart exited $LASTEXITCODE" }
try {
  $number = (Mount-DiskImage -ImagePath $disk -PassThru | Get-Disk).Number
  Initialize-Disk -Number $number -PartitionStyle GPT
  $partition = New-Partition -DiskNumber $number -UseMaximumSize -AssignDriveLetter
  [void]($partition | Format-Volume -FileSystem NTFS -NewFileSystemLabel nix -Confirm:$false)
  $partition | Add-PartitionAccessPath -AccessPath "$store\"
  $root = "$($partition.DriveLetter):\"

  Assert-Refused 'the root of the volume mounted at C:\nix belongs to' $root
  Invoke-Icacls @($root, '/setowner', '*S-1-5-32-544')
  Assert-Refused 'the root of the volume mounted at C:\nix lets' $root
  Invoke-Icacls @($root, '/remove:g', '*S-1-3-0', '*S-1-5-32-545', '*S-1-5-11')
  Assert-Refused "the volume mounted at C:\nix is also at $root" $root
  # The lists differ now, so reading them as equal below is reading each.
  if ((Get-Access $store) -ceq (Get-Access $root)) { throw 'the folder and the volume''s root have one access list already' }
  $partition | Remove-PartitionAccessPath -AccessPath $root

  Assert-Install 0 @('--yes') @('the root of the volume mounted there', 'C:\nix is ready for your store.')
  Assert-Install 0 @() @('already has the access list of your store')
  $partition | Add-PartitionAccessPath -AssignDriveLetter
  $root = "$((Get-Partition -DiskNumber $number -PartitionNumber $partition.PartitionNumber).DriveLetter):\"
  $folderList = Get-Access $store
  $rootList = Get-Access $root
  if (-not $rootList.StartsWith('D:P') -or $folderList -cne $rootList) {
    throw "the folder has $folderList and the volume's root $rootList"
  }
} finally {
  if ($null -ne $number) {
    Get-Partition -DiskNumber $number |
      Where-Object { $_.AccessPaths -contains "$store\" } |
      Remove-PartitionAccessPath -AccessPath "$store\"
    [void](Dismount-DiskImage -ImagePath $disk)
  }
  Remove-Item -LiteralPath $work -Recurse -Force
}
Remove-Item -LiteralPath $store
