<#
.SYNOPSIS
Checks how run-console.ps1 reads console sessions, on pages written here,
before any page's commands run.
#>
Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'

$runner = Join-Path $PSScriptRoot 'run-console.ps1'
$scratch = Join-Path ([IO.Path]::GetTempPath()) ("run-console-cases-" + [Guid]::NewGuid())
New-Item -ItemType Directory -Path $scratch | Out-Null
$failures = 0

function Test-Reads {
    param([string] $Name, [string[]] $Page, [string[]] $Want)
    $file = Join-Path $scratch "$Name.md"
    Set-Content -LiteralPath $file -Value $Page -Encoding UTF8
    $got = @(& $runner -Page $file -List) -join "`n"
    if ($got -ne ($Want -join "`n")) {
        Write-Host "FAIL $Name`n  got:  $got`n  want: $($Want -join ' | ')"
        $script:failures++
    } else {
        Write-Host "ok   $Name"
    }
}

function Test-Refuses {
    param([string] $Name, [string[]] $Page, [string] $Message)
    $file = Join-Path $scratch "$Name.md"
    Set-Content -LiteralPath $file -Value $Page -Encoding UTF8
    try {
        & $runner -Page $file -List | Out-Null
        Write-Host "FAIL ${Name}: read without an error"
        $script:failures++
    } catch {
        if ($_.Exception.Message -like "*$Message*") {
            Write-Host "ok   $Name"
        } else {
            Write-Host "FAIL ${Name}: $($_.Exception.Message)"
            $script:failures++
        }
    }
}

try {
    Test-Reads 'output-follows-its-command' @(
        '```console', '> one', 'first', 'second', '> two', '```'
    ) @('> one', 'first', 'second', '> two')

    Test-Reads 'only-console-blocks' @(
        '```powershell', '> not a command', '```',
        'prose > not a command either',
        '```console', '> run', '```'
    ) @('> run')

    Test-Reads 'sessions-in-page-order' @(
        '```console', '> a', '```', 'text', '```console', '> b', 'b out', '```'
    ) @('> a', '> b', 'b out')

    Test-Reads 'a-command-keeps-its-quotes' @(
        '```console', "> nova-nix build '<nova-pkgs>' -A hello", '```'
    ) @("> nova-nix build '<nova-pkgs>' -A hello")

    Test-Reads 'a-file-to-save' @(
        '```text file="src/hello.txt"', 'line one', '', 'line three', '```',
        '```console', '> Get-Content src/hello.txt', '```'
    ) @('= src/hello.txt', 'line one', '', 'line three', '> Get-Content src/hello.txt')

    Test-Refuses 'output-before-a-command' @(
        '```console', 'stray', '> a', '```'
    ) 'before its first command'

    Test-Refuses 'an-unclosed-session' @(
        '```console', '> a'
    ) 'is not closed'
} finally {
    Remove-Item -LiteralPath $scratch -Recurse -Force
}

if ($failures -gt 0) { throw "$failures case(s) failed" }
