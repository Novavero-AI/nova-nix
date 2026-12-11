<#
.SYNOPSIS
Runs the console sessions a documentation page shows, in order, and fails
when a command fails or prints other than the page says.

.DESCRIPTION
A session is a fenced block tagged `console`. A line starting with "> " is
a command; the lines after it, up to the next command or the end of the
block, are what the command prints to standard output, compared exactly. A
command with no lines after it is checked only for success. A fenced block
whose info string has file="PATH" is a file the reader saves: its lines are
written to PATH, a relative path under the current folder, before the
commands after it run. Every step of the page runs in this one PowerShell
session, so a change of folder carries on to the next, as it does for a
reader who types them.

Only fences of three backticks at the start of a line are read. A fence
Markdown also renders (indented, of tildes, or of four backticks or more)
is refused, so no session on the page goes unrun.

Before each command, Path is read again from the registry, machine entries
then the user's, as a terminal opened at that point reads it: a page that
installs nova-nix and then tells the reader to open a new terminal works
the same here. A program's standard error is shown and not compared, since
progress and warnings there vary between runs. A command fails when it
writes an error, as a command PowerShell cannot find, a cmdlet that fails or
a script that throws does, and a command that starts a program also fails
on a nonzero exit status.

When RC_DONE_FILE is set, the file it names is created once every step has
run, so a caller can tell a finished run from one a page's `exit` ended
early.

With -List the steps are printed as the parser reads them, a file as
"= PATH" and its lines, and nothing runs.
#>
param(
    [Parameter(Mandatory = $true)]
    [string] $Page,
    [switch] $List
)

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'

$CommandPrompt = '> '
$FileMarker = '= '
$AnyFence = '^\s*(```|~~~)'
$ReadFence = '^```(?<info>[^`].*)?$'
$CloseFence = '^```\s*$'
$FileAttribute = '(^|\s)file="(?<path>[^"]+)"'
# The widest line an object's formatted view is given, so a reader's
# terminal width does not wrap what the page compares.
$OutputWidth = 4096

function Test-RelativeFile {
    param([string] $Path)
    if ([System.IO.Path]::IsPathRooted($Path) -or $Path.StartsWith('~')) { return $false }
    return -not (($Path -split '[\\/]') -contains '..')
}

function Get-PageStep {
    param([string[]] $Lines, [string] $Source)
    $steps = New-Object System.Collections.Generic.List[object]
    # prose, console (a session), file (a file to save) or other (a block
    # that is neither, skipped).
    $mode = 'prose'
    $current = $null
    $number = 0
    foreach ($line in $Lines) {
        $number++
        if ($mode -eq 'prose') {
            if ($line -match $AnyFence) {
                if ($line -cnotmatch $ReadFence) {
                    throw "${Source}:${number}: a fence this runner does not read (indented, of tildes or of four backticks or more): $line"
                }
                $info = ''
                if ($Matches.ContainsKey('info')) { $info = $Matches['info'].Trim() }
                $language = ($info -split '\s+', 2)[0]
                if ($info -match $FileAttribute) {
                    $path = $Matches['path']
                    if (-not (Test-RelativeFile $path)) {
                        throw "${Source}:${number}: a file to save is a relative path under the current folder: $path"
                    }
                    $current = [pscustomobject]@{
                        Kind    = 'file'
                        Line    = $number
                        Path    = $path
                        Content = New-Object System.Collections.Generic.List[string]
                    }
                    $steps.Add($current)
                    $mode = 'file'
                } elseif ($language -ceq 'console') {
                    $current = $null
                    $mode = 'console'
                } elseif ($language -ieq 'console') {
                    throw "${Source}:${number}: a console session is tagged console, in lower case: $line"
                } else {
                    $mode = 'other'
                }
            }
            continue
        }
        if ($line -match $CloseFence) {
            $mode = 'prose'
            $current = $null
            continue
        }
        if ($mode -eq 'file') {
            $current.Content.Add($line)
        } elseif ($mode -eq 'console') {
            if ($line.StartsWith($CommandPrompt)) {
                $current = [pscustomobject]@{
                    Kind     = 'command'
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
    }
    if ($mode -ne 'prose') { throw "${Source}: a fenced block is not closed" }
    return , $steps
}

# Whether a command line starts a program rather than a PowerShell command.
# Only a program's exit status says whether the line worked: a PowerShell
# command such as an installer piped to Invoke-Expression reports failure
# by writing an error, and leaves behind the exit status of whatever
# program it last ran, which can be a probe it expected to fail.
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

# Lines joined for comparison: trailing whitespace off each, and trailing
# blank lines off the end, on both sides alike.
function Join-Compared {
    param([string[]] $Lines)
    return ((@($Lines) | ForEach-Object { $_.TrimEnd() }) -join "`n").TrimEnd("`n")
}

$lines = Get-Content -LiteralPath $Page -Encoding UTF8
$steps = Get-PageStep -Lines $lines -Source $Page

if ($List) {
    foreach ($step in $steps) {
        if ($step.Kind -eq 'file') {
            "$FileMarker$($step.Path)"
            $step.Content
        } else {
            "$CommandPrompt$($step.Command)"
            $step.Expected
        }
    }
    return
}

if (@($steps | Where-Object { $_.Kind -eq 'command' }).Count -eq 0) {
    throw "${Page}: no console session to run"
}

foreach ($step in $steps) {
    if ($step.Kind -eq 'file') {
        # Written as a reader's editor writes it on Windows: UTF-8 without a
        # byte order mark, each line ended by CRLF.
        $target = Join-Path (Get-Location).Path $step.Path
        New-Item -ItemType Directory -Force -Path (Split-Path -Parent $target) | Out-Null
        [IO.File]::WriteAllLines($target, [string[]] $step.Content)
        Write-Host "${Page}:$($step.Line): saved $($step.Path)"
        continue
    }
    Update-SessionPath
    Write-Host "${Page}:$($step.Line): $CommandPrompt$($step.Command)"
    $startsProgram = Test-StartsProgram -CommandLine $step.Command
    $global:LASTEXITCODE = 0
    # A child scope, so a script the command runs (an installer piped to
    # Invoke-Expression) cannot overwrite this script's variables, and
    # PowerShell's defaults inside it, as a reader's terminal has them.
    # Its error stream is gathered with its output: a program's standard
    # error arrives as records PowerShell wraps it in, shown and not
    # judged, and any other error record is an error the command wrote.
    $command = [scriptblock]::Create("Set-StrictMode -Off; `$ErrorActionPreference = 'Continue'`n" + $step.Command)
    $objects = New-Object System.Collections.Generic.List[object]
    $errors = New-Object System.Collections.Generic.List[object]
    # An error that ends the command's statement, as a command PowerShell
    # cannot find does, arrives here as an exception rather than a record,
    # and is reported as the same failure.
    try {
        $items = @(& $command 2>&1)
    } catch {
        throw "${Page}:$($step.Line): $($step.Command) wrote an error: $($_.Exception.Message)"
    }
    foreach ($item in $items) {
        if ($item -is [System.Management.Automation.ErrorRecord]) {
            if ($item.Exception -is [System.Management.Automation.RemoteException]) {
                Write-Host $item.Exception.Message
            } else {
                $errors.Add($item)
            }
        } else {
            $objects.Add($item)
        }
    }
    $status = $global:LASTEXITCODE
    $output = @($objects | Out-String -Stream -Width $OutputWidth)
    $output | ForEach-Object { Write-Host $_ }
    if ($errors.Count -gt 0) {
        throw "${Page}:$($step.Line): $($step.Command) wrote an error: $($errors[0])"
    }
    if ($startsProgram -and $status -ne 0) {
        throw "${Page}:$($step.Line): exit status $status from: $($step.Command)"
    }
    if ($step.Expected.Count -gt 0) {
        $want = Join-Compared $step.Expected
        $got = Join-Compared $output
        if ($got -cne $want) {
            throw "${Page}:$($step.Line): $($step.Command) printed`n$got`nwhere the page shows`n$want"
        }
    }
}
Write-Host "${Page}: $($steps.Count) steps ran as the page shows"
if ($env:RC_DONE_FILE) { New-Item -ItemType File -Force -Path $env:RC_DONE_FILE | Out-Null }
# A program the last command ran can leave a nonzero exit status the run
# has already judged; the caller's shell would otherwise report it.
$global:LASTEXITCODE = 0
