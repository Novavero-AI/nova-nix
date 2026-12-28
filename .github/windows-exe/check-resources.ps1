<#
.SYNOPSIS
  Fails unless each Windows executable carries an icon, its version details and
  an application manifest that names the Windows versions it supports.

.DESCRIPTION
  Maps the file's resource section as a data file, which runs nothing in it,
  and looks for what an executable of a release ships with: an icon group and
  its images (RT_GROUP_ICON and RT_ICON, which Windows shows in Installed apps,
  Explorer and the taskbar), the application manifest the process loader
  reads as resource 1 (RT_MANIFEST), and the details that Windows shows in the
  file's Properties and in Task Manager, with the version that nova-nix.cabal
  names.

.PARAMETER Path
  The executables to check. The details of each have to name it by its file name.
#>
[CmdletBinding()]
param(
  [Parameter(Mandatory)]
  [string[]]$Path
)

$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest

Add-Type -TypeDefinition @'
using System;
using System.ComponentModel;
using System.Runtime.InteropServices;
using System.Text;

public static class NovaNixResources
{
    private const uint LOAD_LIBRARY_AS_DATAFILE = 0x00000002;
    private const int ERROR_RESOURCE_DATA_NOT_FOUND = 1812;
    private const int ERROR_RESOURCE_TYPE_NOT_FOUND = 1813;

    public const int RT_ICON = 3;
    public const int RT_GROUP_ICON = 14;
    public const int RT_MANIFEST = 24;
    public const int CREATEPROCESS_MANIFEST_RESOURCE_ID = 1;

    private delegate bool EnumNameProc(IntPtr module, IntPtr type, IntPtr name, IntPtr param);

    [DllImport("kernel32.dll", SetLastError = true, CharSet = CharSet.Unicode)]
    private static extern IntPtr LoadLibraryEx(string fileName, IntPtr file, uint flags);

    [DllImport("kernel32.dll", SetLastError = true)]
    [return: MarshalAs(UnmanagedType.Bool)]
    private static extern bool FreeLibrary(IntPtr module);

    [DllImport("kernel32.dll", SetLastError = true, CharSet = CharSet.Unicode)]
    [return: MarshalAs(UnmanagedType.Bool)]
    private static extern bool EnumResourceNames(IntPtr module, IntPtr type, EnumNameProc proc, IntPtr param);

    [DllImport("kernel32.dll", SetLastError = true, CharSet = CharSet.Unicode)]
    private static extern IntPtr FindResource(IntPtr module, IntPtr name, IntPtr type);

    [DllImport("kernel32.dll", SetLastError = true)]
    private static extern IntPtr LoadResource(IntPtr module, IntPtr resource);

    [DllImport("kernel32.dll")]
    private static extern IntPtr LockResource(IntPtr loaded);

    [DllImport("kernel32.dll", SetLastError = true)]
    private static extern uint SizeofResource(IntPtr module, IntPtr resource);

    // The number of resources of a type, 0 when the file has none.
    public static int Count(string path, int type)
    {
        IntPtr module = Open(path);
        try
        {
            int count = 0;
            EnumNameProc proc = delegate { count++; return true; };
            if (!EnumResourceNames(module, (IntPtr)type, proc, IntPtr.Zero))
            {
                int error = Marshal.GetLastWin32Error();
                if (error != ERROR_RESOURCE_TYPE_NOT_FOUND && error != ERROR_RESOURCE_DATA_NOT_FOUND)
                {
                    throw new Win32Exception(error);
                }
            }
            return count;
        }
        finally
        {
            FreeLibrary(module);
        }
    }

    // The UTF-8 text of the resource of a type and a numeric name, empty when
    // the file has none.
    public static string Text(string path, int type, int name)
    {
        IntPtr module = Open(path);
        try
        {
            IntPtr resource = FindResource(module, (IntPtr)name, (IntPtr)type);
            if (resource == IntPtr.Zero)
            {
                return "";
            }
            IntPtr loaded = LoadResource(module, resource);
            if (loaded == IntPtr.Zero)
            {
                throw new Win32Exception(Marshal.GetLastWin32Error());
            }
            byte[] bytes = new byte[SizeofResource(module, resource)];
            Marshal.Copy(LockResource(loaded), bytes, 0, bytes.Length);
            return Encoding.UTF8.GetString(bytes);
        }
        finally
        {
            FreeLibrary(module);
        }
    }

    private static IntPtr Open(string path)
    {
        IntPtr module = LoadLibraryEx(path, IntPtr.Zero, LOAD_LIBRARY_AS_DATAFILE);
        if (module == IntPtr.Zero)
        {
            throw new Win32Exception(Marshal.GetLastWin32Error());
        }
        return module;
    }
}
'@

$version = (Select-String -LiteralPath "$PSScriptRoot/../../nova-nix.cabal" -Pattern '^version:\s*(\S+)').Matches[0].Groups[1].Value
$failed = $false
foreach ($file in $Path) {
  $exe = (Resolve-Path -LiteralPath $file).ProviderPath
  $program = [IO.Path]::GetFileNameWithoutExtension($exe)
  $groups = [NovaNixResources]::Count($exe, [NovaNixResources]::RT_GROUP_ICON)
  $images = [NovaNixResources]::Count($exe, [NovaNixResources]::RT_ICON)
  $manifest = [NovaNixResources]::Text($exe, [NovaNixResources]::RT_MANIFEST, [NovaNixResources]::CREATEPROCESS_MANIFEST_RESOURCE_ID)
  Write-Host "${exe}: $groups icon group(s), $images icon image(s), manifest:"
  Write-Host $manifest
  if ($groups -eq 0 -or $images -eq 0) {
    Write-Host "::error::$file carries no icon (RT_GROUP_ICON and RT_ICON), so Windows shows its placeholder"
    $failed = $true
  }
  if (-not $manifest) {
    Write-Host "::error::$file carries no application manifest (RT_MANIFEST 1)"
    $failed = $true
  } elseif ($manifest -notmatch '<supportedOS ') {
    Write-Host "::error::the manifest of $file names no supported Windows version"
    $failed = $true
  }
  $details = [System.Diagnostics.FileVersionInfo]::GetVersionInfo($exe)
  $numbers = '{0}.{1}.{2}.{3}' -f $details.FileMajorPart, $details.FileMinorPart, $details.FileBuildPart, $details.FilePrivatePart
  foreach ($detail in @(
      @('FileDescription', $details.FileDescription, $program),
      @('InternalName', $details.InternalName, $program),
      @('OriginalFilename', $details.OriginalFilename, "$program.exe"),
      @('ProductName', $details.ProductName, 'nova-nix'),
      @('CompanyName', $details.CompanyName, 'Novavero AI Inc.'),
      @('FileVersion', $details.FileVersion, $version),
      @('ProductVersion', $details.ProductVersion, $version),
      @('FILEVERSION', $numbers, $version)
    )) {
    $name, $found, $expected = $detail
    Write-Host "${name}: $found"
    if ($found -cne $expected) {
      Write-Host "::error::$file has '$found' as its $name (VERSIONINFO), not '$expected'"
      $failed = $true
    }
  }
}
if ($failed) { exit 1 }
# Explicit, so that a stale $LASTEXITCODE of an earlier command is not the
# step's code, which the runner takes from it.
exit 0
