# The Windows bootstrap

nova-nix builds a C and C++ toolchain for Windows, and a stdenv on it,
on Windows itself, from the 1,623-byte seed of [stage0-pe32]. The
recipes are [`pkgs/windows`]: each rung of the ladder is an ordinary
derivation that nova-nix builds with the seed or with programs earlier
rungs built, so that beyond Windows and nova-nix itself, a build in the
stdenv's closure runs no program the ladder did not build but the seed.
This page says how the ladder is written and run, why it targets what
it does, how CI checks it, and what is still open. [Windows](windows.md)
says how nova-nix itself runs on Windows, and its
[package set](windows.md#the-windows-package-set) section describes the
two stdenvs the ladder ends in.

## What is trusted

The goal is a Windows stdenv bootstrapped from source on Windows itself,
with no prebuilt toolchain and no Cygwin or MSYS2 runtime, WSL or Wine,
that builds unmodified nixpkgs. Two things stay trusted. One is Windows
itself: its kernel and its own DLLs, which the goal names as
`ntdll.dll`, `kernel32.dll` and `msvcrt.dll`, and of which the rungs
also import others, such as `user32.dll` and `advapi32.dll`. The other
is the nova-nix executable, which evaluates the recipes, starts every
builder, and runs two builders itself: `builtin:fetchurl`, which
downloads a source, and `builtin:unpack`, which unpacks the first
archives. Every other program a build runs is to be built from source,
starting from the seed. The Rust toolchain is the exception: `rustc` and
`cargo` are upstream's prebuilt binaries ([below](#rust)).

The derivation graph carries this. A derivation names its builder, and
in the stdenv's closure every builder is the output of an earlier rung,
except hex0's, which is the seed, and the two builtins. Every leaf
derivation of the graph is a fixed-output fetch, of the seed or of a
source: an archive, or a single file, such as MinGW-w64's `dirent.c`
and the MinGW-w64 runtime sources busybox-w32 compiles. The
derivations' other inputs are files from the repository, such as the
stdenvs' `setup.sh` and the patches, and scripts evaluation writes.
[`test/Test/Pkgs.hs`][pkgs-test] pins this stage by stage: that each
stage0 step is run by an input, the program its command runs; which
leaves each stage adds and which input sources it reads; and that the
leaves of Hello's closure on the seed stdenv are the seed and the
ladder's sources, all fetched fixed-output.

`nova-nix trust` reads the same graph and reports what a closure relies
on: its fixed-output inputs, which of them a build runs as its builder
and which hold prebuilt code, and the builders that come from outside
the closure. The [command-line reference][cli] says what the report
holds, and [`src/Nix/Trust.hs`][trust] how it is made. A fixed-output
input a builtin fetches or the closure builds is held to the hash its
recipe states; one downloaded from a binary cache is held to the
NarHash the cache's narinfo declares, and to a content address only
when the narinfo states one
([substitution](store-and-builds.md#substitution-and-trust)).

Source archives hold prebuilt files no build uses. GNU's GCC and
binutils releases carry zlib's MASM objects, test-suite inputs and Go
test data, and stage0-pe32's archive holds
`x86/Development/hex0_32-original.exe`, a 2,048-byte PE that is not the
seed, besides a copy of the seed itself.
[`pkgs/windows/unused-prebuilt.json`][unused] lists each such file with
why no build uses it, and every build that unpacks its archive removes
it: the stdenvs' unpack phase removes the files its `unusedPrebuilt`
names, and `builtin:unpack` leaves out those its derivation's `omit`
names in stage0-pe32's trees. The report still finds them, since it
scans the fetched archives.

The Stdenv stage's CI job runs
`nova-nix trust pkgs/windows/hello.nix --json`, whose closure is the
whole ladder, and checks the report ([`prebuilt-code.sh`][prebuilt-code]
lists each rule). It fails unless
the inputs a build runs as its builder are the seed and hex0, which
has the seed's hash, and unless every prebuilt file the report finds is
a copy of the seed or a file the list names, so stage0-pe32's copy of
the seed passes as the seed and the original hex0 as a listed file.
Windows' own DLLs are no derivation's output, so they are not in the
graph, and the report cannot see them. That no rung starts a program
from outside the store, CI checks as the builds run
([below](#the-process-audit)).

## The rungs

![The seed ladder's rungs in the eleven stages of rungs.nix, from the
1,623-byte seed through stage0, GNU Mes, TinyCC, GCC 4.6.4, 10 and 16
and the x86_64 cross and native toolchains to the stdenv and the bash it
builds, with an arrow from what builds each rung to the
rung](windows-bootstrap-ladder.svg)

The ladder follows nixpkgs' minimal bootstrap rung for rung where it has
one, and a rung's comment names the nixpkgs recipe it follows, where
there is one, and says where it differs. Its stages are the eleven
lists of [`pkgs/windows/rungs.nix`][rungs], one CI job each:

1. **Mes.** [stage0-pe32][stage0]: the seed assembles hex0
   ([below](#the-seed-and-hex0)), then come hex1, hex2, catm, M0, cc_x86,
   M2-Planet, M1, hex2 again written in C, and kaem, each step one
   command of stage0-pe32's `x86/mescc-tools-mini.cmd` in its order,
   each built by the steps before it, and mescc-tools-extra's programs
   (`ungz`, `untar`, `cp`, `chmod` and the rest), built by those. They
   are 32-bit programs that reach Windows through ntdll. Then
   [GNU Mes][mes] 0.28: `mes-m2`, built by the stage0 tools from Mes's
   own kaem script, then the Mes C library and `mes.exe`, compiled by
   MesCC, Mes's C compiler in Scheme, running on mes-m2.
2. **TinyCC.** janneke's bootstrappable TinyCC compiled by MesCC on
   mes, writing PE from that first round, then by each round's `tcc`
   into the next (boot0 to boot3, then bootstrappable), the rounds
   handing tcc more of C ([`tinycc`][tinycc]). Then upstream TinyCC's
   source, compiled by the last of those rounds and then by itself
   ([`tinycc-mes`][tinycc-mes]). [`tinycc-native`][tinycc-native] is that
   source as a native Windows compiler linking `msvcrt.dll` and
   `kernel32.dll`, compiled twice, so that the second build is the
   compiler compiling itself; CI checks the two are the same bytes.
   tinycc-native compiles GNU make 4.4.1 and busybox-w32, and the three
   make the [seed stdenv](windows.md#the-windows-package-set).
3. **GCC 4.6.4.** binutils 2.41 and GCC 4.6.4's C compiler
   (`gcc-core`), built by tinycc-native in the seed stdenv, with
   MinGW-w64 8.0.3's headers and its `dirent` functions; MinGW-w64
   8.0.3's runtime, built by that compiler; and `gcc46`, the compiler
   and the runtime laid out in one prefix.
4. **GCC 4.6.4 C++**, built by gcc46.
5. **GCC 10.** GCC 10.4.0 with C and C++, built by GCC 4.6.4's C++
   compiler, then MinGW-w64 14.0.0's headers, and its runtime compiled
   by GCC 10.
6. **GCC 16.** GCC 16.2.0 with C and C++, built by GCC 10 against
   MinGW-w64 14.0.0.
7. **x86_64.** Everything so far runs as i686 and writes i686.
   binutils 2.46 for `x86_64-w64-mingw32` and GCC 16's C compiler for
   it, both built by GCC 16 and running on i686, then MinGW-w64 14.0.0's
   runtime for x86_64, compiled by that compiler.
8. **GCC 16 x86_64.** GCC 16.2.0 with C and C++ for x86_64, built by
   GCC 16, still running on i686. This completes the cross toolchain.
9. **Native x86_64.** binutils 2.46 and GCC 16.2.0 that run on x86_64
   and write x86_64, built by the cross toolchain, with the programs
   GCC's own build runs on the build machine compiled by GCC 16.
10. **Stdenv.** The stdenv's compiler and linker wrappers over that
    toolchain, with the seed stdenv's shell, applets and make
    ([`pkgs/windows/stdenv`][stdenv]).
11. **Bash.** GNU Bash 5.3, built by the stdenv ([below](#bash)).

Each stage's job also builds checks that run what it built (a
`--version`, C and C++ programs linked and run, GNU Hello on each
stdenv) and checks their output: against strings in
[`ladder.yml`][ladder] for Mes and TinyCC, and against answer files in
[`test/data`][test-data] from GCC 4.6.4 on.

## The seed and hex0

The seed is `hex0-seed.exe`, 1,623 bytes of 32-bit PE: a program that
reads a file of hexadecimal digit pairs, with comments, and writes the
bytes they spell. It imports nothing. It finds ntdll through the process
environment block and looks up the routines it calls in ntdll's export
table. stage0-pe32 also holds its source, `x86/hex0_x86.hex0`, the same
bytes written as commented hex. The seed enters the store as a fetch
pinned by its own hash ([`stage0-pe32/sources.nix`][stage0-sources]):

```nix
seed = fetchurl {
  name = "hex0-seed.exe";
  url = "https://raw.githubusercontent.com/Novavero-AI/stage0-pe32/${stage0-pe32Rev}/bootstrap-seeds/PE32/i386/hex0-seed.exe";
  sha256 = "b9db7be0fed7770be9fca46b7aa551b611fc60eaf1112a053531aae14aa46742";
};
```

A `fetchurl` with one URL that is not a `mirror://` one goes to the
bundled `<nix/fetchurl.nix>`, whose derivation's builder is
`builtin:fetchurl`, its output hashed flat with SHA-256. The output's
path follows from that hash and the name alone, before anything is
downloaded.

hex0 is the first step ([`stage0-pe32/package.nix`][stage0]):

```nix
hex0 =
  stepWith
    {
      outputHashMode = "flat";
      inherit (seed) outputHashAlgo outputHash;
    }
    "hex0.exe"
    seed
    [
      "${x86}/hex0_x86.hex0"
      out
    ];
```

`stepWith` makes a plain `derivation` with that name, `system =
"i686-windows"`, the program as `builder` and the list as `args`, with
the attributes given added. So hex0's builder is the seed's store path,
its first argument is the source inside stage0-pe32's unpacked tree, and
`out` is `builtins.placeholder "out"`, which nova-nix replaces with the
output's path when it starts the builder. hex0's output is fixed, flat,
to the seed's own SHA-256.

`nova-nix build pkgs/windows/default.nix -A stage0-pe32.hex0` realises
it. The seed's fetch runs, and its bytes are checked against the hash;
stage0-pe32's archive is fetched and unpacked by `builtin:unpack`. Then
nova-nix starts the seed in a fresh build directory, with `/nix/store/`
in its builder and arguments respelled as the store's directory
([path spellings](windows.md#path-spellings)), on x64 through WoW64,
since the derivation is `i686-windows`. The seed reads the source and
writes `$out`. nova-nix hashes what it wrote and registers it only if
the hash is the seed's.

So the first build succeeds only if the seed, assembling its own source,
writes exactly its own bytes, and a seed that does not fails there,
before any later rung runs it. Whether the source spells those bytes
can be checked by hand or with any other hex decoder. CI's Stage0 jobs
also compare each of the ten stage0 programs, hex0 to kaem, with the
SHA-256 stage0-pe32's own CI prints for the same commit, where `cmd.exe`
runs the `.cmd` ([`ci.yml`][ci]).

hex1 is then built by hex0 from `hex1_x86.hex0`, hex2 by hex1 from
`hex2_x86.hex1`, and so on: each step's builder is the earlier step
whose program its command runs, and its arguments are the files it
reads and `$out`.

## How a rung is written

A rung is a `derivation` call, or a function that makes one: in a
`package.nix` under [`pkgs/windows/by-name`][by-name], or for two of
them, the seed stdenv's applets and the stdenv's wrappers, in
[`seed-stdenv`][seed-stdenv] and [`stdenv`][stdenv-nix]. Its inputs are
earlier rungs' outputs, named by interpolating them into its
attributes: a store path in a string carries its derivation as context,
so the `.drv` lists that derivation as an input and nova-nix builds it
first. What changes as the ladder climbs is the builder, since each
rung builds with programs earlier rungs made:

| Rungs | Builder | What it runs |
| --- | --- | --- |
| stage0's steps, hex0 to kaem, and mescc-tools-extra's programs | the program the step's command runs | the step's files, as arguments |
| stage0's bin directories, then Mes, TinyCC, GNU make, busybox-w32 and MinGW-w64's `dirent` | kaem | a script that runs earlier rungs' programs by their store paths |
| binutils, MinGW-w64's headers and runtimes, and the GCC rungs but gcc46 | busybox-w32's `busybox.exe sh` | the seed stdenv's `setup.sh`: unpack, patch, configure, build and install |
| the seed stdenv's applets, gcc46 and the stdenv's wrappers | busybox-w32's `busybox.exe sh` | a script of their own |
| the stdenv's packages | busybox-w32's `busybox.exe sh` | the stdenv's `setup.sh`: the seed stdenv's phases, then a fixup phase |

Nothing else starts a build. No `cmd.exe` runs, and until busybox-w32
exists, no shell but kaem.

Most kaem rungs are a `kaem.runCommand`, which makes a derivation whose
builder is `kaem.exe`, whose script is written by `writeText`, and whose
`PATH` holds kaem's, mescc-tools' and mescc-tools-extra's directories.
A TinyCC round shows the shape ([`tinycc/common.nix`][tinycc-common]):

```nix
compiler = kaem.runCommand "${pname}-${version}" prev.env ''
  catm config.h
  mkdir -p ''${out}/bin
  ${prev.compiler}/bin/tcc.exe \
    -B ${prev.libs}/lib \
    ...
    ${prev.libs}/lib/crt1.o \
    ${src}/tcc.c \
    -lc \
    -ltcc1
  chmod 555 ''${out}/bin/tcc.exe
'';
```

`prev` is the round before: its `tcc.exe` compiles this round's tcc and
links it against the libraries `prev` compiled. `prev.compiler`,
`prev.libs` and `src` are store paths in the script, so the rung depends
on them through it.

binutils, MinGW-w64's headers and runtimes, and the GCC rungs but gcc46
call the seed stdenv's `mkDerivation`
([`seed-stdenv/default.nix`][seed-stdenv]), which gives every package
the same builder and tools:

```nix
builder = "${busybox-w32}/bin/busybox.exe";
args = [
  "sh"
  ./setup.sh
];
initialPath = [
  applets
  gnumake
  tinycc-native.compiler
];
```

Its `CC` is tinycc-native, which compiles binutils and GCC 4.6.4. A GCC
rung after that names the GCC before it in its inputs and configures
with it, so each GCC is compiled by the one below it.

## Sources

Every source the ladder reads is a fixed-output derivation. A fetch
must produce the hash its recipe states; a source downloaded from a
binary cache instead is held to the cache's narinfo
([above](#what-is-trusted)). Each is fetched through
[`pkgs/windows/fetchurl.nix`][fetchurl]: the bundled
`<nix/fetchurl.nix>` interface plus nixpkgs' two extensions, an ordered
`urls` list and `mirror://` URLs. It expands those at evaluation, since
`builtin:fetchurl` runs no shell, and hands a plain single URL to the
bundled `<nix/fetchurl.nix>`, so that derivation is upstream's. Either
way the builder is `builtin:fetchurl`. Each package lists its fetches in
`srcs`, [`pkgs/windows/sources.nix`][sources] collects them, and the
test suite checks that list against every fetch in the set's closure.

A package outside the ladder that wants the tree an archive unpacks to,
not the archive, fetches it with [`pkgs/windows/fetchzip.nix`][fetchzip]:
nixpkgs' `fetchzip` interface on `builtin:fetchzip`, whose
[`runBuiltinFetchzip`][fetchzip-builtin] downloads the archive, unpacks it
inside nova-nix and strips the root, and fixes the tree by a recursive
hash. A zip is read through its central directory, as nixpkgs' `unzip`
reads it, so a file's mode is the one the archive gives, and `mirror://`
URLs expand as `fetchurl.nix` expands them. The cases where the tree can
differ from nixpkgs' are listed in the Haddock of `Nix.Builder.Fetchzip`.

Nothing in the store can unpack an archive before the ladder has built a
tool that can, and the system's `tar.exe` is not pinned. So the five
archives stage0-pe32's chain reads (stage0-pe32 and the four
repositories it builds from) are unpacked by `builtin:unpack`, inside
nova-nix ([`src/Nix/Builder/Unpack.hs`][unpack]). From Mes on, each rung
unpacks its own sources with tools the rungs below it built:
mescc-tools-extra's `ungz` and `untar` in kaem scripts, then busybox's
`tar` in the stdenvs' unpack phase.

A source's changes for Windows live in one of two places. A source built
from git comes from a fork that carries them as commits: stage0-pe32,
the M2-Planet, M2libc and mescc-tools it builds, and GNU Mes, each under
Novavero-AI. mescc-tools-extra is upstream's, unchanged. A release
archive, such as GNU's binutils, GCC and make, MinGW-w64's or
busybox-w32's, is fetched as released, and its edits stay in its
package: patch files beside the `package.nix`, compatibility headers,
and a script's edits. TinyCC's two sources, janneke's fork and an
upstream commit, are archives too, edited by `replace` commands in
their kaem scripts. A release archive carries generated files its git
tree lacks, such as `configure` scripts, and the ladder could not
regenerate them without Autoconf, Perl and M4, none of which it builds.

`nova-nix trust` reads all of this from the derivations: the fetches
are its fixed-output inputs, `builtin:unpack`'s trees are builtin
derivations over them, and the patches and headers are input sources.

## The GNU target

The stdenv builds for the system `x86_64-windows` and the GNU triple
`x86_64-w64-mingw32`.

`x86_64-windows` is the system nova-nix reports on x64 Windows
(`builtins.currentSystem`), and on ARM64 Windows too, where the same x64
executable runs under emulation. It is the system upstream Nix gives
itself when built for Windows, its `NIX_LOCAL_SYSTEM` being the CPU and
Meson's host system, and the double nixpkgs makes of a `*-w64-mingw32`
triple, whose `mingw32` its `lib/systems/parse.nix` reads as the kernel
`windows`. Every rung before the Stdenv stage is an `i686-windows`
derivation, the native x86_64 toolchain included, since the seed
stdenv's 32-bit tools build it, and x64 Windows runs those through
WoW64. The stdenv's wrappers, and what the stdenv builds, are
`x86_64-windows`.

`x86_64-w64-mingw32` is MinGW-w64's own triple, the one its build guide
configures binutils and GCC for, and the one nixpkgs'
`mingw-msvcrt-x86_64` platform uses. GCC's configuration selects
MinGW-w64's features by the `w64` vendor, and takes a `mingw32` target
with any other vendor for the older mingw.org runtime. The i686 rungs
target `i686-w64-mingw32` the same way, with `i686-pc-mingw32`, what
`config.guess` answers for an i686 MinGW host, as the machine they build
on.

MinGW-w64 provides what GCC needs to write Windows programs: the C
library's and the Windows API's headers, startup objects, and import
libraries for Windows' own DLLs. A program it links imports those DLLs
directly, `msvcrt.dll` for its C library and `kernel32.dll` among them,
which are trusted as part of Windows. The ladder builds MinGW-w64 from
source: v8.0.3, the newest whose runtime GCC 4.6.4 can compile, and
v14.0.0, whose i686 runtime GCC 10 compiles and whose x86_64 runtime the
x86_64 stage's GCC 16 C compiler compiles. Its headers configure and
install with no compiler.

Cygwin and MSYS2 would put a POSIX emulation layer under every program:
`cygwin1.dll`, or MSYS2's fork of it, `msys-2.0.dll`. The goal rules
that runtime out, and one built from source on the ladder is still that
runtime, so it is not used either.

GCC is the compiler because it can be bootstrapped from the seed.
TinyCC compiles GCC 4.6.4, which is written in C; GCC 4.6.4 compiles its
own C++ compiler. GCC is written in C++ from 4.8 on. GCC 10 is the last
series a C++98 compiler builds, and of it 10.4.0, since 10.5.0 fails to
build with GCC 4.6 ([`gcc10`][gcc10]). GCC 16 needs C++14, which GCC 10
has. That is the chain nixpkgs' minimal bootstrap takes on Linux.
Microsoft's compiler has no source to bootstrap.

## Reproducibility

A rung's output is meant to depend on its derivation alone, not on the
machine, the user or the time. The ladder removes each such dependence
at its source:

- A build runs in `C:\nix\store\.nova-nix\builds\<hash>`, named by the
  hash of the derivation's first output
  ([`src/Nix/Builder/BuildDir.hs`][builddir]), with `TMPDIR`, `TEMPDIR`,
  `TMP` and `TEMP` pointed there ([`src/Nix/Builder.hs`][builder]), so
  a path a build records is the same wherever it runs.
- tcc's debugging information names the directory tcc ran in and each
  file by the path it opened, a header from the store by the store's
  physical path, so tcc compiles with no `-g`. CI checks that no TinyCC
  round's `tcc.exe`, and no GNU Hello, names the store or its build
  directory ([`no-build-path.sh`][no-build-path]).
- ld stamps a PE image with the time unless told not to, so the GCC
  rungs and the stdenv link with `--no-insert-timestamp`, and CI checks
  the stamp in the programs of each rung GCC links. tcc writes none.
- The GMP in GCC 4.6.4's tree writes a table of digits per bit at build
  time with the build machine's `log` and `printf`, whose last digit
  differs under the ARM64 emulator's x87 arithmetic, so the two GCC 4.6.4
  rungs patch it to write the table from fixed digits
  ([`gmp-bases-digits.patch`][gmp-patch]).
- tinycc-native is checked to compile itself into the same bytes.

The rungs do depend on the store's directory. Store paths
are hashed with `/nix/store` wherever the store is
([store paths](store-and-builds.md#store-paths)), but GCC has its
assembler's and linker's paths compiled into its driver, and the
stdenv's wrappers name the compilers by path, each spelled with the
store's real directory, `C:/nix/store/...`. A store at another directory
writes its own directory there, so its rungs differ from those built at
`C:\nix\store` at the same store paths.

The daily run builds every rung from the seed on x64 and on ARM64
Windows. Both legs run x86 code: on ARM64 the i686 rungs run under
Windows' x86 emulator, and nova-nix and the x86_64 rungs under its x64
emulator. Each stage records the NAR hash of each of its rungs, as its
handoff's narinfo states it ([`rung-hashes.sh`][rung-hashes]), and in a
run from the seed, `Ladder (NAR hashes)` in
[`seed-ladder.yml`][seed-ladder] compares the legs' records
([`compare-rung-hashes.sh`][compare-hashes]). It fails on a rung whose
hash or store path differs between the legs, and on a rung or stage a
leg did not record, and when a leg failed it compares the stages both
reached. A match shows that a rung does not depend on its host, the
processor, the emulator or the machine. It shows nothing about ARM64
code generation, since no rung writes ARM64 code. Nothing yet rebuilds
a rung to compare it with itself.

## The process audit

A build could start a program from outside the store that no derivation
names, by an absolute path such as `C:\Windows\System32\cmd.exe`, or by
a bare name, which Windows looks up in its own directories before
`PATH`. The graph cannot show that, so each stage's CI job checks what
ran ([`process-audit.sh`][audit]). Before it builds anything, the job
turns on Windows' audit of process creation, with command lines, and
makes the Security log large enough for the stage. After its builds and
checks it reads every process created since and fails on each one
whose creator's image is under `C:\nix\store\` and whose own is not,
naming both and the command line. Build directories are under the
store, so a program a build compiled and runs there counts as in it.
The check also fails if the log no longer holds every event since the
start, and if no program from the store started any process, since
every stage starts some and a log with none audited nothing.
`process-audit-cases.sh` runs the decision against its cases first.

One program from outside the store passes: `conhost.exe`, the console
host Windows starts for a console program that has no console, which the
log names as that program's child. It runs no build's code, the program
does not choose it, and the check allows it only with the one command
line Windows gives it.

Windows Error Reporting would be another. A process that meets an
unhandled exception, as a configure test that divides by zero to see
whether that raises `SIGFPE` does, has Windows start `WerFault.exe` from
inside it, which can also wait on a dialog no one answers. The job
object every Windows builder runs in has
`JOB_OBJECT_LIMIT_DIE_ON_UNHANDLED_EXCEPTION`, so such a process ends
with the exception's code as its exit status and no reporter starts
([`src/Nix/Builder/Job.hs`][job]), as upstream has a crashing builder
dump no core. The process library starts the builder before it hands
back the job, so the limit is set a moment after the builder starts;
the audit also turns Windows Error Reporting off in the runner's
registry, which covers that moment on CI. An error mode
(`SEM_NOGPFAULTERRORBOX`) would not hold: a process passes its own to
the processes it starts, and each may replace it, as busybox-w32 does
when it starts, while the job's limit applies to every process in the
job.

## How CI runs the ladder

[`ladder.yml`][ladder] builds one Windows leg as a chain of eleven jobs,
one for each list in `rungs.nix`. Each builds its stage's rungs with
`nova-nix build`, runs its checks and the audit, and hands its store to
the next job. The test suite checks each list against the builds its
job's steps name.

Each job runs on a fresh runner, so the handoff between stages is a
binary cache ([`handoff-serve.sh`][handoff]). A job serves one with
nova-cache's server on the runner's loopback, pushes its store to it and
uploads it as an artifact; the next job downloads it, serves it and
names it as a substituter, and its builds take from it what they reach.
A NAR keeps what a copy of the directory would lose: the executable bit,
which nova-nix keeps on Windows in an NTFS alternate data stream that an
artifact's zip does not carry. The handoff signs with a key of its own
and is served on one leg's loopback only. The public cache cannot be the
handoff: its write token is admitted on main alone, so a pull request's
jobs could not hand each other the rungs it changes, and a run from the
seed would name a cache that holds rungs it did not build.

[`seed-ladder.yml`][seed-ladder] decides once per run whether the ladder
runs and how, by the rules of [`ladder-mode.sh`][ladder-mode]. In
substitute mode, the x64 leg's stages take from cache.novavero.ai every
rung the cache holds and build the ones a change alters.
[`substitute-rungs.sh`][substitute] fails a stage if a rung the cache
holds is built all the same: nova-nix passes over a narinfo no trusted
key signs and builds instead, so a key the cache no longer signs with
would otherwise turn every run into a build from the seed that stays
green. In seed mode, which the daily run ([`seed.yml`][seed-yml]) uses,
both legs build every rung from the seed, and their builds name no
substituter but the handoff.

In every mode the first stage takes every source the set fetches but
Rust's from cache.novavero.ai ([`realise-sources.sh`][realise]), and the
handoff carries them to the stages after it; a source the cache lacks is
fetched from its upstream host. So CI's sources are held to the cache's
narinfos, and to their recipes' hashes only where a narinfo states the
content address ([above](#what-is-trusted)).

On a push to main, each stage of the x64 leg pushes what it holds to
cache.novavero.ai once its checks pass, so a stage that fails a check
publishes nothing, and the cache holds the bytes one leg's checks ran
on. A user who names the cache as a substituter downloads the ladder
instead of building it, as the README's
[Windows example](../../README.md#build-gnu-hello-on-windows) does. The
cache's rungs are right only for a store at `C:\nix\store`: a store at
another directory computes the same store paths, and a cache answers
for them, but the cache's GCC and wrappers name `C:/nix/store`
([above](#reproducibility)). Such a store has to build the ladder from
the seed rather than name the cache.

## bash

Both stdenvs run busybox-w32's `sh`, which is not bash, and nixpkgs'
`setup.sh` needs bash 5. The Bash stage builds GNU Bash 5.3 for x86_64
Windows with the stdenv. It runs on msvcrt, with no Cygwin or MSYS2
runtime under it ([`bash`][bash]).

Windows has no fork. Where bash would fork and exec a program, this
bash starts the program as a new process, with the descriptors a forked
child would keep. A program runs with its pipes and redirections, and
so does a `#!` script. A subshell, a command substitution or a pipeline
holding a builtin needs a copy of the running shell, and fails with
"fork: Function not implemented". `setup.sh` uses command substitution
throughout, so the stdenvs keep busybox's `sh`.

## Rust

`rustPlatform` ([`rust`][rust]) builds Rust programs with the stdenv.
Its `rustc` and `cargo` are upstream's prebuilt 1.100.1 binaries for
`x86_64-pc-windows-gnu`, fetched fixed-output as `.tar.gz` archives, since
busybox's `xz` reads dictionaries of 64 MiB at most and the `.xz`
archives of `rustc` and `rust-std` use 128 MiB. The ladder does not
build them.

`rustc` links with the ladder's tools, not the ones upstream's toolchain
brings. Its linker is the native GCC's `gcc.exe`, run with
`-C link-self-contained=no` so that the C runtime and import libraries
are the ladder's MinGW-w64, as in every program the stdenv builds. The
link line names two archives the ladder does not install. `libgcc_eh.a`
is four members of the native GCC's `libgcc.a`, which is configured
`--disable-shared` and so keeps its unwinder there, archived on their
own. `libpthread.a` is MinGW-w64's winpthreads, built static by the
stdenv. For an import a crate declares `raw-dylib`, as the standard
library does for `bcryptprimitives.dll`, which the stdenv's fixup counts
as one of Windows' own DLLs, `rustc` runs the native binutils'
`dlltool.exe`. The flags are the target's, set in the environment with
no `--target`, so they apply to build scripts and procedural macros as
well as to the program.

`importCargoLock` reads a `Cargo.lock` as data and fetches each crates.io
crate it names, at the checksum the lock records, into one directory
source. `buildRustPackage` runs `cargo build --release --frozen` against
it, and refuses a crate from anywhere but crates.io. A crate whose build
script compiles C, through the `cc` crate for instance, is not supported
yet: `cc` runs the compiler `CC` names, and the `stdenv`'s compilers are
`sh` scripts Windows cannot start. A crate's archive is
in the package's `srcs`, so `sources.nix` lists it;
[`ladder-sources.nix`][ladder-sources] is the same list without the
Rust toolchain's archives, which only the Stdenv stage reads, after its
handoff push, so no handoff carries them.

cargo reads the `.cargo/config.toml` and `.cargo/config` of every
directory above the one it runs in, and a Windows build has no filesystem
of its own to keep the store's directories from holding one, so
`buildRustPackage` refuses a build when a directory above the build's has
either, naming the file.

The Stdenv stage builds a Rust program with the toolchain the stage's own
rungs made, after it hands its store to the Bash stage, so a change to a
rung under the native x86_64 GCC is shown to still link Rust, and the
handoff does not carry the Rust toolchain.

## What is open

What remains of the goal includes:

- Packages from a pinned, unpatched nixpkgs building natively on the
  stdenv, in CI on x64 and ARM64. nixpkgs' stdenv needs a bash that
  runs subshells and command substitutions ([above](#bash)).
- Every rung rebuilding to the same bytes, across rebuilds and across
  x64 and ARM64 hosts.
- An outsider reproducing the ladder from written instructions.

The GCC 4.6.4 C++ rung fails intermittently on the ARM64 leg.

[cli]: https://novavero.ai/docs/nova-nix/cli
[stage0-pe32]: https://github.com/Novavero-AI/stage0-pe32
[`pkgs/windows`]: ../../pkgs/windows
[audit]: ../../.github/bootstrap/process-audit.sh
[bash]: ../../pkgs/windows/by-name/ba/bash/package.nix
[builddir]: ../../src/Nix/Builder/BuildDir.hs
[builder]: ../../src/Nix/Builder.hs
[by-name]: ../../pkgs/windows/by-name
[ci]: ../../.github/workflows/ci.yml
[compare-hashes]: ../../.github/cache/compare-rung-hashes.sh
[fetchurl]: ../../pkgs/windows/fetchurl.nix
[fetchzip]: ../../pkgs/windows/fetchzip.nix
[fetchzip-builtin]: ../../src/Nix/Builder.hs
[gcc10]: ../../pkgs/windows/by-name/gc/gcc10/package.nix
[gmp-patch]: ../../pkgs/windows/by-name/gc/gcc-core/gmp-bases-digits.patch
[handoff]: ../../.github/cache/handoff-serve.sh
[job]: ../../src/Nix/Builder/Job.hs
[ladder]: ../../.github/workflows/ladder.yml
[ladder-mode]: ../../.github/cache/ladder-mode.sh
[ladder-sources]: ../../pkgs/windows/ladder-sources.nix
[mes]: ../../pkgs/windows/by-name/me/mes/package.nix
[no-build-path]: ../../.github/bootstrap/no-build-path.sh
[pkgs-test]: ../../test/Test/Pkgs.hs
[prebuilt-code]: ../../.github/bootstrap/prebuilt-code.sh
[realise]: ../../.github/cache/realise-sources.sh
[rung-hashes]: ../../.github/cache/rung-hashes.sh
[rungs]: ../../pkgs/windows/rungs.nix
[rust]: ../../pkgs/windows/rust
[seed-ladder]: ../../.github/workflows/seed-ladder.yml
[seed-stdenv]: ../../pkgs/windows/seed-stdenv/default.nix
[seed-yml]: ../../.github/workflows/seed.yml
[sources]: ../../pkgs/windows/sources.nix
[stage0]: ../../pkgs/windows/by-name/st/stage0-pe32/package.nix
[stage0-sources]: ../../pkgs/windows/by-name/st/stage0-pe32/sources.nix
[stdenv]: ../../pkgs/windows/stdenv
[stdenv-nix]: ../../pkgs/windows/stdenv/default.nix
[substitute]: ../../.github/cache/substitute-rungs.sh
[test-data]: ../../test/data
[tinycc]: ../../pkgs/windows/by-name/ti/tinycc/package.nix
[tinycc-common]: ../../pkgs/windows/by-name/ti/tinycc/common.nix
[tinycc-mes]: ../../pkgs/windows/by-name/ti/tinycc-mes/package.nix
[tinycc-native]: ../../pkgs/windows/by-name/ti/tinycc-native/package.nix
[trust]: ../../src/Nix/Trust.hs
[unpack]: ../../src/Nix/Builder/Unpack.hs
[unused]: ../../pkgs/windows/unused-prebuilt.json
