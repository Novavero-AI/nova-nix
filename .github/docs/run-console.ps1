<#
.SYNOPSIS
Runs the console sessions a documentation page shows, in order, and fails
when a command fails or prints other than the page says.

.DESCRIPTION
A session is a fenced block tagged `console`. A line starting with "> " is
a command; the lines after it, up to the next command or the end of the
block, are what the command prints to standard output. A command with no
lines after it is checked only for success. Every command of the page runs
in this one PowerShell session, so a change of folder carries on to the
next, as it does for a reader who types them.

Before each command, Path is read again from the registry, machine entries
then the user's, as a terminal opened at that point reads it: a page that
installs nova-nix and then tells the reader to open a new terminal works
the same here. Standard error is shown and not compared, since progress
and warnings there vary between runs. A command fails when it throws, and
a command that starts a program also fails on a nonzero exit status.

With -List the sessions are printed as the parser reads them, and nothing
runs.
#>
param(
    [Parameter(Mandatory = $true)]
    [string] $Page,
    [switch] $List
)

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'

$CommandPrompt = '> '
$OpenFence = '^```console\s*$'
$CloseFence = '^```\s*$'

function Get-ConsoleStep {
    param([string[]] $Lines, [string] $Source)
    $steps = New-Object System.Collections.Generic.List[object]
    $inSession = $false
    $current = $null
    $number = 0
    foreach ($line in $Lines) {
        $number++
        if (-not $inSession) {
            if ($line -match $OpenFence) { $inSession = $true }
            continue
        }
        if ($line -match $CloseFence) {
            $inSession = $false
            $current = $null
            continue
        }
        if ($line.StartsWith($CommandPrompt)) {
            $current = [pscustomobject]@{
                Line     = $number
                Command  = $line.Substring($CommandPrompt.Length)
                Expected = New-Object System.Collections.Generic.List[string]
            }
            $steps.Add($current)
        } elseif ($null -ne $current) {
            $current.Expected.Add($line)
        } else {
            throw "${Source}:${number}: a console session line before its first command: $line"
        }
    }
    if ($inSession) { throw "${Source}: a console session is not closed" }
    return , $steps
}

# Whether a command line starts a program rather than a PowerShell command.
# Only a program's exit status says whether the line worked: a PowerShell
# command such as an installer piped to Invoke-Expression reports failure
# by throwing, and leaves behind the exit status of whatever program it
# last ran, which can be a probe it expected to fail.
function Test-StartsProgram {
    param([string] $CommandLine)
    $tokens = [System.Management.Automation.PSParser]::Tokenize($CommandLine, [ref] $null)
    $first = $tokens | Where-Object { $_.Type -eq 'Command' } | Select-Object -First 1
    if ($null -eq $first) { return $false }
    $resolved = Get-Command -Name $first.Content -ErrorAction SilentlyContinue | Select-Object -First 1
    return ($null -ne $resolved) -and ($resolved.CommandType -eq 'Application')
}

function Update-SessionPath {
    $entries = @(
        [Environment]::GetEnvironmentVariable('Path', 'Machine'),
        [Environment]::GetEnvironmentVariable('Path', 'User')
    ) | Where-Object { $_ }
    $env:Path = $entries -join ';'
}

$lines = Get-Content -LiteralPath $Page -Encoding UTF8
$steps = Get-ConsoleStep -Lines $lines -Source $Page

if ($List) {
    foreach ($step in $steps) {
        "$CommandPrompt$($step.Command)"
        $step.Expected
    }
    return
}

if ($steps.Count -eq 0) { throw "${Page}: no console session to run" }

foreach ($step in $steps) {
    Update-SessionPath
    Write-Host "${Page}:$($step.Line): $CommandPrompt$($step.Command)"
    $startsProgram = Test-StartsProgram -CommandLine $step.Command
    $global:LASTEXITCODE = 0
    # A child scope, so a script the command runs (an installer piped to
    # Invoke-Expression) cannot overwrite this script's variables, and
    # PowerShell's defaults inside it, as a reader's terminal has them,
    # rather than this script's strict mode and stop-on-error.
    $command = [scriptblock]::Create("Set-StrictMode -Off; `$ErrorActionPreference = 'Continue'`n" + $step.Command)
    $output = @(& $command | ForEach-Object { "$_" })
    $status = $global:LASTEXITCODE
    $output | ForEach-Object { Write-Host $_ }
    if ($startsProgram -and $status -ne 0) {
        throw "${Page}:$($step.Line): exit status $status from: $($step.Command)"
    }
    if ($step.Expected.Count -gt 0) {
        $want = ($step.Expected | ForEach-Object { $_.TrimEnd() }) -join "`n"
        $got = ($output | ForEach-Object { $_.TrimEnd() }) -join "`n"
        if ($got -ne $want) {
            throw "${Page}:$($step.Line): $($step.Command) printed`n$got`nwhere the page shows`n$want"
        }
    }
}
Write-Host "${Page}: $($steps.Count) commands ran as the page shows"
