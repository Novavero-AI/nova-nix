# One step of rust-windows-experiment.yml, named by -Step.  Each step writes
# a section of the job summary (what it did, how long it took, the key lines
# of its tools' output) and fails the step when it did not do its work.
[CmdletBinding()]
param(
    [Parameter(Mandatory)]
    [ValidateSet(
        'runner', 'rust-download', 'rust-version', 'gcc-diagnostics', 'libgcc-eh',
        'checks-build', 'checks-diagnostics', 'checks-run', 'checks-imports', 'checks-link-line', 'controls',
        'rg-download', 'rg-build', 'rg-run', 'verdict')]
    [string]$Step
)

$ErrorActionPreference = 'Stop'

$Triple = 'x86_64-pc-windows-gnu'
$MingwTriple = 'x86_64-w64-mingw32'
$RustVersion = '1.100.1'
$RustDist = 'https://static.rust-lang.org/dist/2026-11-27'
$Components = @(
    @{ Name = 'rustc'; Payload = 'rustc'; Sha256 = '3e84b041b5b76875d43338a2cb995cf3e1fdf6f304b924b4ee7511cec29df7fd' },
    @{ Name = 'rust-std'; Payload = "rust-std-$Triple"; Sha256 = '49923c3f324b2aec63e5bfc0da27f7c8481b07ea08814eb06ace468e5ad55915' },
    @{ Name = 'cargo'; Payload = 'cargo'; Sha256 = '1c7b751ed40c744358beccc09cd037663ccc25a351c03ed1ab4c19defd4fecf6' }
)
$RgVersion = '16.0.0'
$RgUri = "https://static.crates.io/crates/ripgrep/ripgrep-$RgVersion.crate"
$RgSha256 = 'bc0622e53bb9c097500ebbd2db7f00e4ec332cd1a2432cad3f127ee21655f41b'

# The members of libgcc.a that libgcc_eh.a is made of.
$EhMembers = @('unwind-seh.o', 'unwind-sjlj.o', 'unwind-c.o', 'gthr-win32-thread.o')

# Windows' own tar, the same on every runner; Git's would shadow it on PATH.
$Tar = Join-Path $env:SystemRoot 'System32\tar.exe'

$Temp = $env:RUNNER_TEMP
$Workspace = $env:GITHUB_WORKSPACE
$RustDir = Join-Path $Temp 'rust'
$DownloadDir = Join-Path $Temp 'downloads'
$LibDir = Join-Path $Temp 'rust-lib'
$LogDir = Join-Path $Temp 'logs'
$ChecksDir = Join-Path $Workspace 'test\data\rust-checks'
$ChecksTarget = Join-Path $Temp 'target-checks'
$RgSource = Join-Path $Temp 'rg-source'
$RgTarget = Join-Path $Temp 'target-rg'

# The most lines of a failed tool's output put in the summary.
$FailureTailLines = 150
$TailLines = 30

# ---------------------------------------------------------------------------
# Summary and process helpers
# ---------------------------------------------------------------------------

$script:Details = [System.Collections.Generic.List[string]]::new()
$script:LastLines = @()

function Add-Summary {
    param([Parameter(Mandatory)][string]$Text)
    Add-Content -LiteralPath $env:GITHUB_STEP_SUMMARY -Value $Text -Encoding utf8
}

function Add-Detail {
    param([Parameter(Mandatory)][AllowEmptyString()][string]$Line)
    $script:Details.Add($Line)
    Write-Host $Line
}

function Add-Tail {
    param([int]$Count = $TailLines)
    foreach ($line in ($script:LastLines | Select-Object -Last $Count)) {
        $script:Details.Add($line)
    }
}

function Format-Seconds {
    param([Parameter(Mandatory)][timespan]$Span)
    '{0:N1} s' -f $Span.TotalSeconds
}

# Runs a step's body, and writes its section of the summary whether it
# passed or threw.
function Invoke-Step {
    param(
        [Parameter(Mandatory)][string]$Title,
        [Parameter(Mandatory)][scriptblock]$Body
    )
    $script:Details.Clear()
    $watch = [System.Diagnostics.Stopwatch]::StartNew()
    $failure = $null
    try {
        & $Body
    } catch {
        $failure = $_.Exception.Message
        Write-Host "::error::${Title}: $failure"
    }
    $watch.Stop()
    $verdict = if ($failure) { 'FAILED' } else { 'ok' }
    Add-Summary ('### {0}: {1}, {2}' -f $Title, $verdict, (Format-Seconds $watch.Elapsed))
    if ($failure) { Add-Summary "Failure: $failure" }
    if ($script:Details.Count -gt 0) {
        Add-Summary '```text'
        Add-Summary ($script:Details -join "`n")
        Add-Summary '```'
    }
    if ($failure) { exit 1 }
    # GitHub's pwsh wrapper ends a step with the last native exit code, which a
    # step that ran a failing program on purpose must not leave behind.
    $global:LASTEXITCODE = 0
}

# Runs a program, echoing and keeping its output in $script:LastLines and in
# a log file, and returns its exit code.
function Invoke-Native {
    param(
        [Parameter(Mandatory)][string]$Command,
        [string[]]$Arguments = @(),
        [Parameter(Mandatory)][string]$Log,
        [switch]$Quiet
    )
    if (-not (Get-Command $Command -ErrorAction SilentlyContinue)) {
        throw "$Command is not a program that can be run"
    }
    New-Item -ItemType Directory -Force -Path (Split-Path -Parent $Log) | Out-Null
    Write-Host ("> $Command " + ($Arguments -join ' '))
    $lines = [System.Collections.Generic.List[string]]::new()
    $previous = $ErrorActionPreference
    $ErrorActionPreference = 'Continue'
    try {
        & $Command @Arguments 2>&1 | ForEach-Object {
            $text = "$_"
            if (-not $Quiet) { Write-Host $text }
            $lines.Add($text)
        }
        $code = $LASTEXITCODE
    } finally {
        $ErrorActionPreference = $previous
    }
    $script:LastLines = $lines.ToArray()
    Set-Content -LiteralPath $Log -Value ($script:LastLines -join "`n") -Encoding utf8
    return $code
}

# Invoke-Native for a query whose failure is a finding, not the end of the
# step: a non-zero exit code is noted in the summary.
function Invoke-Reported {
    param(
        [Parameter(Mandatory)][string]$Command,
        [string[]]$Arguments = @(),
        [Parameter(Mandatory)][string]$Log,
        [switch]$Quiet
    )
    $code = Invoke-Native -Command $Command -Arguments $Arguments -Log $Log -Quiet:$Quiet
    if ($code -ne 0) { Add-Detail ('{0} {1} exited with {2}' -f (Split-Path -Leaf $Command), ($Arguments -join ' '), $code) }
}

# Invoke-Native that throws on a non-zero exit code, with the output's tail
# in the summary.
function Invoke-Checked {
    param(
        [Parameter(Mandatory)][string]$Command,
        [string[]]$Arguments = @(),
        [Parameter(Mandatory)][string]$Log,
        [switch]$Quiet
    )
    $code = Invoke-Native -Command $Command -Arguments $Arguments -Log $Log -Quiet:$Quiet
    if ($code -ne 0) {
        Add-Tail -Count $FailureTailLines
        throw ('{0} exited with {1} (0x{2:X8})' -f (Split-Path -Leaf $Command), $code, $code)
    }
}

function Get-VerifiedFile {
    param(
        [Parameter(Mandatory)][string]$Uri,
        [Parameter(Mandatory)][string]$Path,
        [Parameter(Mandatory)][string]$Sha256
    )
    $ProgressPreference = 'SilentlyContinue'
    $watch = [System.Diagnostics.Stopwatch]::StartNew()
    Invoke-WebRequest -Uri $Uri -OutFile $Path -MaximumRetryCount 3 -RetryIntervalSec 5
    $downloaded = $watch.Elapsed
    $actual = (Get-FileHash -Algorithm SHA256 -LiteralPath $Path).Hash.ToLowerInvariant()
    if ($actual -ne $Sha256) { throw "$Uri has SHA-256 $actual, not $Sha256" }
    Add-Detail ('{0}: {1:N1} MiB in {2}, sha256 {3} matches' -f (Split-Path -Leaf $Path), ((Get-Item -LiteralPath $Path).Length / 1MB), (Format-Seconds $downloaded), $actual)
}

function Expand-TarGz {
    param(
        [Parameter(Mandatory)][string]$Archive,
        [Parameter(Mandatory)][string]$Destination,
        [Parameter(Mandatory)][string]$Log
    )
    New-Item -ItemType Directory -Force -Path $Destination | Out-Null
    $watch = [System.Diagnostics.Stopwatch]::StartNew()
    Invoke-Checked -Command $Tar -Arguments @('-xzf', $Archive, '-C', $Destination) -Log $Log
    Add-Detail ('unpacked {0} in {1}' -f (Split-Path -Leaf $Archive), (Format-Seconds $watch.Elapsed))
}

# ---------------------------------------------------------------------------
# The environment the design gives cargo
# ---------------------------------------------------------------------------

function Set-RustPath {
    $env:PATH = (Join-Path $RustDir 'bin') + ';' + (Join-Path $env:SystemRoot 'System32')
    $env:CARGO_HOME = Join-Path $Temp 'cargo-home'
}

function Get-RustFlags {
    param(
        [Parameter(Mandatory)][string]$Dlltool,
        [Parameter(Mandatory)][string]$Library
    )
    @(
        '-C link-self-contained=no',
        "-C dlltool=$Dlltool",
        '-C link-arg=-Wl,--no-insert-timestamp',
        "-L native=$Library"
    ) -join ' '
}

function Set-RustEnvironment {
    Set-RustPath
    $env:CARGO_TARGET_X86_64_PC_WINDOWS_GNU_LINKER = Join-Path $env:GCC_NATIVE 'bin\gcc.exe'
    $env:CARGO_TARGET_X86_64_PC_WINDOWS_GNU_RUSTFLAGS = Get-RustFlags -Dlltool (Join-Path $env:BINUTILS_NATIVE 'bin\dlltool.exe') -Library $LibDir
}

function Add-RustEnvironment {
    foreach ($name in 'PATH', 'CARGO_HOME', 'CARGO_TARGET_DIR', 'CARGO_TARGET_X86_64_PC_WINDOWS_GNU_LINKER', 'CARGO_TARGET_X86_64_PC_WINDOWS_GNU_RUSTFLAGS') {
        Add-Detail ("$name=" + [Environment]::GetEnvironmentVariable($name))
    }
}

function Get-ImportedDll {
    param([Parameter(Mandatory)][string]$Executable, [Parameter(Mandatory)][string]$Log)
    $objdump = Join-Path $env:BINUTILS_NATIVE 'bin\objdump.exe'
    Invoke-Checked -Command $objdump -Arguments @('-p', $Executable) -Log $Log -Quiet
    $format = $script:LastLines | Where-Object { $_ -match 'file format' } | Select-Object -First 1
    $dlls = $script:LastLines |
        Where-Object { $_ -match 'DLL Name:' } |
        ForEach-Object { ($_ -split ':', 2)[1].Trim() } |
        Sort-Object -Unique
    [pscustomobject]@{ Format = "$format".Split(':')[-1].Trim(); Dlls = @($dlls) }
}

function Add-ImportedDll {
    param([Parameter(Mandatory)][string]$Executable, [Parameter(Mandatory)][string]$Log)
    $info = Get-ImportedDll -Executable $Executable -Log $Log
    Add-Detail "$(Split-Path -Leaf $Executable): $($info.Format)"
    Add-Detail ('imported DLLs: ' + ($info.Dlls -join ', '))
}

function Add-Hash {
    param([Parameter(Mandatory)][string]$Path)
    Add-Detail ('{0} sha256 {1}' -f (Split-Path -Leaf $Path), (Get-FileHash -Algorithm SHA256 -LiteralPath $Path).Hash.ToLowerInvariant())
}

# ---------------------------------------------------------------------------
# Steps
# ---------------------------------------------------------------------------

function Step-Runner {
    Add-Summary "## $env:LEG_NAME"
    Invoke-Step 'Runner' {
        $info = [System.Runtime.InteropServices.RuntimeInformation]
        Add-Detail "image: $env:ImageOS $env:ImageVersion"
        Add-Detail "os: $($info::OSDescription)"
        Add-Detail "os architecture: $($info::OSArchitecture), this process: $($info::ProcessArchitecture)"
        Add-Detail "cores: $env:NUMBER_OF_PROCESSORS, temp: $Temp"
        foreach ($drive in Get-PSDrive -PSProvider FileSystem) {
            if ($null -ne $drive.Free) {
                Add-Detail ('{0}: free {1:N1} GiB' -f $drive.Name, ($drive.Free / 1GB))
            }
        }
    }
}

function Step-RustDownload {
    Invoke-Step 'Rust toolchain: download, verify, unpack, lay out' {
        New-Item -ItemType Directory -Force -Path $RustDir | Out-Null
        foreach ($component in $Components) {
            $stem = "$($component.Name)-$RustVersion-$Triple"
            $archive = Join-Path $DownloadDir "$stem.tar.gz"
            New-Item -ItemType Directory -Force -Path $DownloadDir | Out-Null
            Get-VerifiedFile -Uri "$RustDist/$stem.tar.gz" -Path $archive -Sha256 $component.Sha256
            $unpacked = Join-Path $DownloadDir "$($component.Name)-unpacked"
            Expand-TarGz -Archive $archive -Destination $unpacked -Log (Join-Path $LogDir "tar-$($component.Name).log")
            $payload = Join-Path $unpacked "$stem\$($component.Payload)"
            if (-not (Test-Path -LiteralPath $payload)) { throw "$payload does not exist" }
            $watch = [System.Diagnostics.Stopwatch]::StartNew()
            Copy-Item -Path (Join-Path $payload '*') -Destination $RustDir -Recurse -Force
            Add-Detail ('copied {0} into {1} in {2}' -f $component.Payload, $RustDir, (Format-Seconds $watch.Elapsed))
        }
        $bin = Join-Path $RustDir 'bin'
        Add-Detail ('bin: ' + ((Get-ChildItem -LiteralPath $bin | Sort-Object Name | ForEach-Object Name) -join ', '))
        $stdLib = Join-Path $RustDir "lib\rustlib\$Triple\lib"
        Add-Detail ('std rlibs in rustlib: ' + (@(Get-ChildItem -LiteralPath $stdLib -Filter 'libstd-*.rlib').Count))
        Add-Detail ('self-contained directories: ' + ((Get-ChildItem -LiteralPath (Join-Path $RustDir "lib\rustlib\$Triple") -Directory | ForEach-Object Name) -join ', '))
    }
}

function Step-RustVersion {
    Invoke-Step 'rustc and cargo start, and rustc finds its sysroot' {
        Set-RustPath
        Invoke-Checked -Command 'rustc' -Arguments @('-vV') -Log (Join-Path $LogDir 'rustc-vV.log')
        Add-Tail
        Invoke-Checked -Command 'rustc' -Arguments @('--print', 'sysroot') -Log (Join-Path $LogDir 'rustc-sysroot.log')
        Add-Tail
        Invoke-Checked -Command 'cargo' -Arguments @('-vV') -Log (Join-Path $LogDir 'cargo-vV.log')
        Add-Tail
    }
}

function Step-GccDiagnostics {
    Invoke-Step 'The ladder toolchain, asked with nothing on PATH but Rust and System32' {
        Set-RustPath
        $gcc = Join-Path $env:GCC_NATIVE 'bin\gcc.exe'
        $bin = Join-Path $env:BINUTILS_NATIVE 'bin'
        Add-Detail "GCC_NATIVE=$env:GCC_NATIVE"
        Add-Detail "BINUTILS_NATIVE=$env:BINUTILS_NATIVE"
        Invoke-Reported -Command $gcc -Arguments @('-v') -Log (Join-Path $LogDir 'gcc-v.log')
        Add-Tail
        Invoke-Reported -Command $gcc -Arguments @('-print-search-dirs') -Log (Join-Path $LogDir 'gcc-search-dirs.log')
        Add-Tail
        foreach ($query in '-print-prog-name=ld', '-print-prog-name=as', '-print-file-name=libgcc.a', '-print-file-name=libmsvcrt.a', '-print-file-name=libkernel32.a') {
            Invoke-Reported -Command $gcc -Arguments @($query) -Log (Join-Path $LogDir 'gcc-query.log')
            Add-Detail "gcc $query -> $($script:LastLines -join ' ')"
        }
        foreach ($tool in 'ld', 'ar', 'dlltool', 'objdump', 'nm') {
            Invoke-Reported -Command (Join-Path $bin "$tool.exe") -Arguments @('--version') -Log (Join-Path $LogDir "$tool-version.log")
            Add-Detail "$tool.exe: $($script:LastLines | Select-Object -First 1)"
        }
        $mingwLib = Join-Path $env:GCC_NATIVE "$MingwTriple\lib"
        $names = Get-ChildItem -LiteralPath $mingwLib | ForEach-Object Name
        Add-Detail "$mingwLib holds $($names.Count) entries"
        foreach ($wanted in 'libmsvcrt.a', 'libmingw32.a', 'libmingwex.a', 'libkernel32.a', 'libuser32.a', 'libntdll.a', 'libadvapi32.a', 'libbcrypt.a', 'libws2_32.a', 'libuserenv.a', 'libsynchronization.a', 'libpthread.a', 'libwinpthread.a', 'libgcc_eh.a', 'libgcc_s.a', 'crt2.o', 'dllcrt2.o', 'crtbegin.o') {
            $state = if ($names -contains $wanted) { 'present' } else { 'absent' }
            Add-Detail "  $wanted $state"
        }
    }
}

function Step-LibgccEh {
    Invoke-Step 'libgcc_eh.a made from libgcc.a, and an empty libpthread.a' {
        Set-RustPath
        $bin = Join-Path $env:BINUTILS_NATIVE 'bin'
        $ar = Join-Path $bin 'ar.exe'
        $nm = Join-Path $bin 'nm.exe'
        $versions = @(Get-ChildItem -LiteralPath (Join-Path $env:GCC_NATIVE "lib\gcc\$MingwTriple") -Directory)
        Add-Detail ('libgcc version directories: ' + ($versions.Name -join ', '))
        $libgcc = Join-Path $versions[0].FullName 'libgcc.a'
        Add-Detail "libgcc.a: $libgcc ($((Get-Item -LiteralPath $libgcc).Length) bytes)"

        Invoke-Checked -Command $ar -Arguments @('t', $libgcc) -Log (Join-Path $LogDir 'libgcc-members.log')
        $members = $script:LastLines | ForEach-Object { $_.Trim() }
        Add-Detail "libgcc.a has $($members.Count) members"
        Add-Detail ('members named for unwinding or threads: ' + (($members | Where-Object { $_ -match 'unwind|gthr|emutls|personality' }) -join ', '))
        $absent = @($EhMembers | Where-Object { $members -notcontains $_ })
        $present = @($EhMembers | Where-Object { $members -contains $_ })
        Add-Detail ('design members present: ' + ($present -join ', '))
        Add-Detail ('design members absent: ' + ($absent -join ', '))
        if ($present.Count -eq 0) { throw 'none of the design members is in libgcc.a' }

        Invoke-Native -Command $nm -Arguments @('-A', '--defined-only', '-g', $libgcc) -Log (Join-Path $LogDir 'libgcc-nm.log') | Out-Null
        $interesting = $script:LastLines | Where-Object { $_ -match '_Unwind_RaiseException|__gcc_personality_seh0|__gcc_personality_sj0|__gthr_win32' }
        Add-Detail 'defining members of the unwinder and thread symbols:'
        foreach ($line in ($interesting | Select-Object -First 40)) { Add-Detail "  $line" }

        $work = Join-Path $Temp 'libgcc-eh-work'
        New-Item -ItemType Directory -Force -Path $work, $LibDir | Out-Null
        Push-Location $work
        try {
            Invoke-Checked -Command $ar -Arguments (@('x', $libgcc) + $present) -Log (Join-Path $LogDir 'ar-x.log')
            Invoke-Checked -Command $ar -Arguments (@('rcD', 'libgcc_eh.a') + $present) -Log (Join-Path $LogDir 'ar-rcD.log')
            Invoke-Checked -Command $ar -Arguments @('rc', 'libpthread.a') -Log (Join-Path $LogDir 'ar-rc.log')
        } finally {
            Pop-Location
        }
        Copy-Item -LiteralPath (Join-Path $work 'libgcc_eh.a'), (Join-Path $work 'libpthread.a') -Destination $LibDir -Force
        foreach ($archive in 'libgcc_eh.a', 'libpthread.a') {
            $path = Join-Path $LibDir $archive
            Invoke-Checked -Command $ar -Arguments @('t', $path) -Log (Join-Path $LogDir "ar-t-$archive.log")
            Add-Detail ("$path ($((Get-Item -LiteralPath $path).Length) bytes) members: " + ($script:LastLines -join ', '))
        }
    }
}

function Step-ChecksBuild {
    Invoke-Step 'cargo build --release of the test workspace (local crates only)' {
        Set-RustEnvironment
        $env:CARGO_TARGET_DIR = $ChecksTarget
        Add-RustEnvironment
        Push-Location $ChecksDir
        try {
            Invoke-Checked -Command 'cargo' -Arguments @('build', '--release', '--offline') -Log (Join-Path $LogDir 'checks-build.log')
        } finally {
            Pop-Location
        }
        Add-Tail
        Add-Detail ("checks.exe: " + ((Get-Item -LiteralPath (Join-Path $ChecksTarget 'release\checks.exe')).Length) + ' bytes')
    }
}

function Step-ChecksDiagnostics {
    Invoke-Step 'The same build with the linker verbose' {
        Set-RustEnvironment
        $env:CARGO_TARGET_DIR = Join-Path $Temp 'target-checks-verbose'
        $env:CARGO_TARGET_X86_64_PC_WINDOWS_GNU_RUSTFLAGS += ' -C link-arg=-v'
        Add-RustEnvironment
        Push-Location $ChecksDir
        try {
            $code = Invoke-Native -Command 'cargo' -Arguments @('build', '--release', '--offline', '-vv') -Log (Join-Path $LogDir 'checks-build-verbose.log')
        } finally {
            Pop-Location
        }
        Add-Detail "cargo exited with $code"
        $keep = $script:LastLines | Where-Object { $_ -match 'COLLECT_GCC|collect2|[\\/]ld\.exe|undefined reference|multiple definition|cannot find|error(\[|:)|dlltool|note: ' }
        foreach ($line in ($keep | Select-Object -First 80)) { Add-Detail $line }
    }
}

function Step-ChecksRun {
    Invoke-Step 'The test workspace binary runs, and what it imports' {
        Set-RustEnvironment
        $exe = Join-Path $ChecksTarget 'release\checks.exe'
        Invoke-Checked -Command $exe -Log (Join-Path $LogDir 'checks-run.log')
        $got = @($script:LastLines)
        $want = @(Get-Content -LiteralPath (Join-Path $ChecksDir 'expected.txt'))
        foreach ($line in $got) { Add-Detail $line }
        $difference = Compare-Object -ReferenceObject $want -DifferenceObject $got
        if ($difference) { throw 'the binary printed lines other than expected.txt' }
        Add-Detail 'output equals expected.txt'
        Add-Hash -Path $exe
        Add-ImportedDll -Executable $exe -Log (Join-Path $LogDir 'checks-objdump.log')
    }
}

function Step-ChecksImports {
    Invoke-Step 'What each program and DLL of the Rust toolchain and of the build imports' {
        Set-RustPath
        $scratch = Join-Path $Temp 'scratch'
        New-Item -ItemType Directory -Force -Path $scratch | Out-Null
        $isImage = { $_.Extension -in '.exe', '.dll' }
        $images = @(Get-ChildItem -LiteralPath (Join-Path $RustDir 'bin') -File | Where-Object $isImage) +
            @(Get-ChildItem -LiteralPath (Join-Path $ChecksTarget 'release') -File -Recurse | Where-Object $isImage)
        foreach ($image in $images) {
            $info = Get-ImportedDll -Executable $image.FullName -Log (Join-Path $scratch "$($image.Name).objdump.txt")
            Add-Detail ('{0}: {1}' -f $image.FullName.Substring($Temp.Length + 1), ($info.Dlls -join ', '))
        }
    }
}

function Step-ChecksLinkLine {
    Invoke-Step 'The link line of checks.exe, and which archive members the linker loads' {
        Set-RustEnvironment
        $env:CARGO_TARGET_DIR = Join-Path $Temp 'target-checks-link'
        # Forward slashes: gcc reads a backslash in an argument as an escape.
        $map = (Join-Path $LogDir 'checks.map').Replace('\', '/')
        Add-RustEnvironment
        Push-Location $ChecksDir
        try {
            $code = Invoke-Native -Command 'cargo' -Log (Join-Path $LogDir 'checks-link-line.log') -Arguments @(
                'rustc', '--release', '--offline', '-p', 'checks', '--bin', 'checks', '--',
                '--print', 'link-args', '-W', 'linker-messages', '-C', 'link-arg=-v', '-C', "link-arg=-Wl,-Map=$map")
        } finally {
            Pop-Location
        }
        Add-Detail "cargo exited with $code"
        $linkLine = $script:LastLines | Where-Object { $_ -match '^"[^"]*gcc\.exe" ' } | Select-Object -First 1
        if ($linkLine) {
            Add-Detail 'arguments rustc passes to the linker, one to a line:'
            foreach ($argument in ($linkLine -split '" "')) { Add-Detail ('  ' + $argument.Trim('"')) }
        } else {
            Add-Detail 'no --print link-args line found; see the log'
        }
        $driver = $script:LastLines | Where-Object { $_ -match 'collect2|COLLECT_GCC_OPTIONS' }
        foreach ($line in ($driver | Select-Object -First 6)) { Add-Detail ('  gcc -v: ' + $line.Trim()) }
        if ($code -ne 0) { throw "cargo rustc exited with $code" }

        $mapLines = @(Get-Content -LiteralPath $map)
        $end = [array]::FindIndex($mapLines, [Predicate[string]] { param($l) $l -match '^(Discarded input sections|Memory Configuration)' })
        if ($end -lt 1) { $end = $mapLines.Count }
        $included = $mapLines[0..($end - 1)]
        Add-Detail ("archive members the linker loaded, by archive (of $($included.Count) lines in the map's inclusion list):")
        $members = $included | Where-Object { $_ -match '^\S.*\.a\(.+\)$' }
        $byArchive = $members | Group-Object { ($_ -replace '\(.+\)$', '') | Split-Path -Leaf } | Sort-Object Count -Descending
        foreach ($group in $byArchive) { Add-Detail ('  {0} loaded {1} members' -f $group.Name, $group.Count) }
        Add-Detail 'members of libgcc_eh.a, libpthread.a and libgcc.a, with the file and symbol that needed each:'
        for ($i = 0; $i -lt $included.Count - 1; $i++) {
            if ($included[$i] -match 'libgcc_eh\.a\(|libpthread\.a\(|libgcc\.a\(|libgcc_s') {
                Add-Detail ('  ' + $included[$i].Trim() + '  <-  ' + $included[$i + 1].Trim())
            }
        }
    }
}

function Step-Controls {
    Invoke-Step 'Controls: the test workspace built without one piece of the design at a time' {
        Set-RustEnvironment
        $dlltool = Join-Path $env:BINUTILS_NATIVE 'bin\dlltool.exe'
        $controlLibs = Join-Path $Temp 'control-libs'
        $variants = @(
            @{ Name = 'neither libgcc_eh.a nor libpthread.a'; Files = @(); Dlltool = $dlltool },
            @{ Name = 'libgcc_eh.a only'; Files = @('libgcc_eh.a'); Dlltool = $dlltool },
            @{ Name = 'libpthread.a only'; Files = @('libpthread.a'); Dlltool = $dlltool },
            @{ Name = 'both, but no dlltool where -C dlltool points'; Files = @('libgcc_eh.a', 'libpthread.a'); Dlltool = (Join-Path $Temp 'no-such-dlltool.exe') }
        )
        $index = 0
        foreach ($variant in $variants) {
            $index++
            $library = Join-Path $controlLibs "variant-$index"
            New-Item -ItemType Directory -Force -Path $library | Out-Null
            foreach ($file in $variant.Files) { Copy-Item -LiteralPath (Join-Path $LibDir $file) -Destination $library -Force }
            $env:CARGO_TARGET_DIR = Join-Path $Temp "target-control-$index"
            $env:CARGO_TARGET_X86_64_PC_WINDOWS_GNU_RUSTFLAGS = Get-RustFlags -Dlltool $variant.Dlltool -Library $library
            Push-Location $ChecksDir
            try {
                $code = Invoke-Native -Command 'cargo' -Arguments @('build', '--release', '--offline') -Log (Join-Path $LogDir "control-$index.log") -Quiet
            } finally {
                Pop-Location
            }
            Add-Detail ('{0}: cargo exited with {1}' -f $variant.Name, $code)
            $errors = $script:LastLines | Where-Object { $_ -match 'error|cannot find|undefined reference|dlltool' } | Select-Object -First 8
            foreach ($line in $errors) { Add-Detail ('    ' + $line.Trim()) }
        }
    }
}

function Step-RgDownload {
    Invoke-Step "ripgrep $RgVersion source from crates.io" {
        New-Item -ItemType Directory -Force -Path $DownloadDir | Out-Null
        $archive = Join-Path $DownloadDir "ripgrep-$RgVersion.crate"
        Get-VerifiedFile -Uri $RgUri -Path $archive -Sha256 $RgSha256
        Expand-TarGz -Archive $archive -Destination $RgSource -Log (Join-Path $LogDir 'tar-ripgrep.log')
        $root = Join-Path $RgSource "ripgrep-$RgVersion"
        Add-Detail ('Cargo.lock present: ' + (Test-Path -LiteralPath (Join-Path $root 'Cargo.lock')))
    }
}

function Step-RgBuild {
    Invoke-Step "cargo build --release --locked of ripgrep $RgVersion" {
        Set-RustEnvironment
        $env:CARGO_TARGET_DIR = $RgTarget
        Add-RustEnvironment
        Push-Location (Join-Path $RgSource "ripgrep-$RgVersion")
        try {
            Invoke-Checked -Command 'cargo' -Arguments @('build', '--release', '--locked') -Log (Join-Path $LogDir 'rg-build.log')
        } finally {
            Pop-Location
        }
        Add-Tail
        Add-Detail ('compiled crates: ' + (@($script:LastLines | Where-Object { $_ -match '^\s*Compiling ' }).Count))
    }
}

function Step-RgRun {
    Invoke-Step 'rg runs, and what it imports' {
        Set-RustEnvironment
        $exe = Join-Path $RgTarget 'release\rg.exe'
        $sources = Join-Path $RgSource "ripgrep-$RgVersion\crates\core"
        Invoke-Checked -Command $exe -Arguments @('--version') -Log (Join-Path $LogDir 'rg-version.log')
        Add-Tail
        Invoke-Checked -Command $exe -Arguments @('-F', '-n', '--no-heading', 'fn main', $sources) -Log (Join-Path $LogDir 'rg-search.log')
        Add-Detail "rg -F -n --no-heading 'fn main' $sources"
        Add-Tail
        if (-not ($script:LastLines | Where-Object { $_ -match 'fn main' })) { throw "no line of $sources matched fn main" }
        Add-Hash -Path $exe
        Add-ImportedDll -Executable $exe -Log (Join-Path $LogDir 'rg-objdump.log')
    }
}

function Step-Verdict {
    $steps = $env:STEPS_JSON | ConvertFrom-Json
    $rows = foreach ($entry in $steps.PSObject.Properties) {
        '| {0} | {1} |' -f $entry.Name, $entry.Value.outcome
    }
    Add-Summary "### Outcome of each step, $env:LEG_NAME"
    Add-Summary '| step | outcome |'
    Add-Summary '| --- | --- |'
    foreach ($row in $rows) { Add-Summary $row }
    $failed = @($steps.PSObject.Properties | Where-Object { $_.Value.outcome -eq 'failure' })
    if ($failed.Count -gt 0) {
        Write-Host ('::error::failed steps: ' + (($failed | ForEach-Object Name) -join ', '))
        exit 1
    }
}

switch ($Step) {
    'runner' { Step-Runner }
    'rust-download' { Step-RustDownload }
    'rust-version' { Step-RustVersion }
    'gcc-diagnostics' { Step-GccDiagnostics }
    'libgcc-eh' { Step-LibgccEh }
    'checks-build' { Step-ChecksBuild }
    'checks-diagnostics' { Step-ChecksDiagnostics }
    'checks-run' { Step-ChecksRun }
    'checks-imports' { Step-ChecksImports }
    'checks-link-line' { Step-ChecksLinkLine }
    'controls' { Step-Controls }
    'rg-download' { Step-RgDownload }
    'rg-build' { Step-RgBuild }
    'rg-run' { Step-RgRun }
    'verdict' { Step-Verdict }
}
