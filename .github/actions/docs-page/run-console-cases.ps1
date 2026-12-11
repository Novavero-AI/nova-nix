<#
.SYNOPSIS
Checks how run-console.ps1 reads and runs console sessions, on pages
written here, before any page's commands run.
#>
Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'

$runner = Join-Path $PSScriptRoot 'run-console.ps1'
$scratch = Join-Path ([IO.Path]::GetTempPath()) ("run-console-cases-" + [Guid]::NewGuid())
New-Item -ItemType Directory -Path $scratch | Out-Null
$failures = 0

function New-Page {
    param([string] $Name, [string[]] $Page)
    $file = Join-Path $scratch "$Name.md"
    Set-Content -LiteralPath $file -Value $Page -Encoding UTF8
    return $file
}

function Write-Result {
    param([string] $Name, [bool] $Passed, [string] $Detail)
    if ($Passed) {
        Write-Host "ok   $Name"
    } else {
        Write-Host "FAIL ${Name}: $Detail"
        $script:failures++
    }
}

# The page reads as Want.
function Test-Reads {
    param([string] $Name, [string[]] $Page, [string[]] $Want)
    $got = @(& $runner -Page (New-Page $Name $Page) -List) -join "`n"
    Write-Result $Name ($got -ceq ($Want -join "`n")) "got: $got | want: $($Want -join ' | ')"
}

# The page fails, reading or running, with an error holding Message.
function Test-Fails {
    param([string] $Name, [string[]] $Page, [string] $Message, [switch] $Read)
    $file = New-Page $Name $Page
    try {
        if ($Read) { & $runner -Page $file -List | Out-Null } else { & $runner -Page $file | Out-Null }
        Write-Result $Name $false 'ran without an error'
    } catch {
        Write-Result $Name ($_.Exception.Message -like "*$Message*") $_.Exception.Message
    }
}

# The page runs every step as it shows.
function Test-Runs {
    param([string] $Name, [string[]] $Page)
    try {
        & $runner -Page (New-Page $Name $Page) | Out-Null
        Write-Result $Name $true ''
    } catch {
        Write-Result $Name $false $_.Exception.Message
    }
}

$here = Get-Location
try {
    Test-Reads 'output-follows-its-command' @(
        '```console', '> one', 'first', 'second', '> two', '```'
    ) @('> one', 'first', 'second', '> two')

    Test-Reads 'only-console-blocks' @(
        '```powershell', '> not a command', '```',
        'prose > not a command either',
        '```console', '> run', '```'
    ) @('> run')

    Test-Reads 'a-command-keeps-its-quotes' @(
        '```console', "> nova-nix build '<nova-pkgs>' -A hello", '```'
    ) @("> nova-nix build '<nova-pkgs>' -A hello")

    Test-Reads 'a-file-to-save' @(
        '```text file="src/hello.txt"', 'line one', '', 'line three', '```',
        '```console', '> Get-Content src/hello.txt', '```'
    ) @('= src/hello.txt', 'line one', '', 'line three', '> Get-Content src/hello.txt')

    Test-Fails 'output-before-a-command' @('```console', 'stray', '> a', '```') 'before its first command' -Read
    Test-Fails 'an-unclosed-session' @('```console', '> a') 'is not closed' -Read
    Test-Fails 'an-indented-fence-is-refused' @('- item', '', '  ```console', '  > a', '  ```') 'a fence this runner does not read' -Read
    Test-Fails 'a-tilde-fence-is-refused' @('~~~console', '> a', '~~~') 'a fence this runner does not read' -Read
    Test-Fails 'a-four-backtick-fence-is-refused' @('````text', '```', '````') 'a fence this runner does not read' -Read
    Test-Fails 'a-capitalised-console-tag-is-refused' @('```Console', '> a', '```') 'in lower case' -Read
    Test-Fails 'an-absolute-file-is-refused' @('```text file="C:\x.txt"', 'x', '```') 'a relative path under the current folder' -Read
    Test-Fails 'a-file-above-the-folder-is-refused' @('```text file="a\..\..\x.txt"', 'x', '```') 'a relative path under the current folder' -Read

    Set-Location $scratch
    Test-Runs 'output-that-matches' @('```console', '> Write-Output ok', 'ok', '```')
    Test-Fails 'output-that-differs-in-case' @('```console', '> Write-Output HELLO', 'hello', '```') 'where the page shows'
    Test-Fails 'a-program-that-fails' @('```console', '> cmd /c exit 3', '```') 'exit status 3'
    Test-Fails 'a-command-that-is-not-found' @('```console', '> no-such-command-for-run-console-cases', '```') 'wrote an error'
    Test-Fails 'a-cmdlet-that-fails' @('```console', '> Get-Item no-such-file-for-run-console-cases', '```') 'wrote an error'
    Test-Runs 'a-saved-file-is-there-for-the-next-command' @(
        '```c file="src/hello.c"', 'int main(void) { return 0; }', '```',
        '```console', '> Get-Content src/hello.c', 'int main(void) { return 0; }', '```'
    )
    Test-Runs 'a-program-writing-to-standard-error-is-not-an-error' @(
        '```console', '> cmd /c "echo progress 1>&2"', '```'
    )

    # An exit in a page ends the run before the steps after it, so it runs
    # in a process of its own; the run does not mark itself done, which is
    # how the action tells it from a finished one.
    $done = Join-Path $scratch 'exit.done'
    $page = New-Page 'exit' @('```console', '> exit 0', '> Write-Output never', '```')
    $env:RC_DONE_FILE = $done
    & powershell -NoProfile -ExecutionPolicy Bypass -File $runner -Page $page | Out-Null
    Write-Result 'an-exit-leaves-the-run-unmarked' (-not (Test-Path -LiteralPath $done)) 'the run marked itself done'
    $done = Join-Path $scratch 'finished.done'
    $env:RC_DONE_FILE = $done
    & $runner -Page (New-Page 'finished' @('```console', '> Write-Output ok', '```')) | Out-Null
    Write-Result 'a-finished-run-is-marked-done' (Test-Path -LiteralPath $done) 'the run did not mark itself done'
} finally {
    Remove-Item Env:\RC_DONE_FILE -ErrorAction SilentlyContinue
    Set-Location $here
    Remove-Item -LiteralPath $scratch -Recurse -Force
}

if ($failures -gt 0) { throw "$failures case(s) failed" }
