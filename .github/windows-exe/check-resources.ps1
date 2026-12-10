<#
.SYNOPSIS
  Fails unless a Windows executable carries an icon and an application manifest.

.DESCRIPTION
  Maps the file's resource section as a data file, which runs nothing in it,
  and looks for what nova-nix.exe ships with: an icon group and its images
  (RT_GROUP_ICON and RT_ICON, which Windows shows in Installed apps,
  Explorer and the taskbar) and the application manifest the process loader
  reads as resource 1 (RT_MANIFEST).

.PARAMETER Path
  The executable to check.
#>
[CmdletBinding()]
param(
  [Parameter(Mandatory)]
  [string]$Path
)

$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest

Add-Type -TypeDefinition @'
using System;
using System.ComponentModel;
using System.Runtime.InteropServices;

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

    // Whether the file has the resource of a type and a numeric name.
    public static bool Has(string path, int type, int name)
    {
        IntPtr module = Open(path);
        try
        {
            return FindResource(module, (IntPtr)name, (IntPtr)type) != IntPtr.Zero;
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

$exe = (Resolve-Path -LiteralPath $Path).ProviderPath

$groups = [NovaNixResources]::Count($exe, [NovaNixResources]::RT_GROUP_ICON)
$images = [NovaNixResources]::Count($exe, [NovaNixResources]::RT_ICON)
$manifest = [NovaNixResources]::Has($exe, [NovaNixResources]::RT_MANIFEST, [NovaNixResources]::CREATEPROCESS_MANIFEST_RESOURCE_ID)
Write-Host "${exe}: $groups icon group(s), $images icon image(s), manifest: $manifest"

$failed = $false
if ($groups -eq 0 -or $images -eq 0) {
  Write-Host "::error::$Path carries no icon (RT_GROUP_ICON and RT_ICON), so Windows shows its placeholder"
  $failed = $true
}
if (-not $manifest) {
  Write-Host "::error::$Path carries no application manifest (RT_MANIFEST 1)"
  $failed = $true
}
if ($failed) { exit 1 }
# Explicit, so that a stale $LASTEXITCODE of an earlier command is not the
# step's code, which the runner takes from it.
exit 0
