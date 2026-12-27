# Trust and rebuild checks

Using a package runs code someone else wrote, built by programs you did not
build, often from a binary cache you do not run. nova-nix gives you three views
of that trust: the signature check a download goes through, `nova-nix trust`,
which reports what a closure relies on, and `build --check`, which builds a
derivation again and compares. This page says what each shows and what it
leaves open, and how the Windows toolchain of nova-pkgs is built from a
1,623-byte seed.

## What a binary cache asks you to trust

A cache serves two files for a store path. The narinfo names the path and gives
its references, the hash and size of its NAR, and its signatures. The NAR holds
the path's bytes.

nova-nix accepts a narinfo in one of three cases:

- A key in `trusted-public-keys`, or the public key of a file in
  `secret-key-files`, verifies one of its signatures.
- Its content address makes its path.
- `require-sigs` is off.

It then streams the NAR into the store and checks its hash and size against the
narinfo's as it unpacks.

The signature vouches for the narinfo, and the NAR hash binds the bytes to it.
A signature says that the holder of the key stands behind those bytes under
that name. It does not show how they were made, so trusting a key is trusting
how its holder builds. A key is not bound to a cache: a signature by any
trusted key is enough, whichever cache served it, as in upstream Nix. A narinfo
that no trusted key signed is ignored with a warning, and nova-nix asks the next
cache or builds the path.

On Linux and macOS the default key is cache.nixos.org-1, and on Windows it is
cache.novavero.ai-1. `trusted-public-keys` replaces the default and
`extra-trusted-public-keys` adds to it, as
[the configuration reference](../reference/configuration.md) says.

A narinfo can also state a content address. nova-nix hashes the unpacked tree as
the address says and refuses a tree that differs, and an address that makes the
path needs no signature. A fixed-output path whose narinfo states none is held
to the narinfo's NAR hash alone, not to the hash its recipe states, so for it
the cache's signature is what you rely on. A fixed-output path that nova-nix
fetches itself is checked against the recipe's hash before it is registered.

## What a closure relies on

Most of a closure ends in fixed-output derivations: the fetches of sources
and, in nova-pkgs, the seed. The rest ends in what nothing inside it builds:
a builder outside the closure, such as a program on the host, a builtin that
nova-nix runs itself, and input sources, which can hold builders. The hash in each
fixed-output recipe names its output whatever fetches or builds it. `nova-nix
trust` evaluates a target and reports on them, so you can see where code you
did not build enters. Its report has five parts:

- The fixed-output inputs that a build runs as builders: a derivation's builder
  is inside the input's output, or inside a tree that a builtin such as
  `builtin:unpack` makes from it.
- Those whose files hold prebuilt code, each file named with its kind.
- Those not fully read, with what was not.
- How many hold no prebuilt code.
- The builders the closure does not contain, such as a program on the host, the
  builders in its input sources and the builtins nova-nix runs itself, and how
  many input sources it takes.

Each input says whether a builtin fetched it or the closure built it, and names
any other input with the same hash.

The scan finds prebuilt code by its header: a PE image, an ELF or Mach-O file, a
COFF object, or an ar archive, whose members it does not read. It looks in each
fetched file, each file of a fetched tree, and each file of a tar archive,
plain or compressed with gzip, bzip2, xz or zstd. It reads a tar archive as
`fetchTarball` does. An archive or a compressed file inside a tar archive is
neither opened nor reported as not read.

The scan reports these as not read, never as free of prebuilt code:

- a file in an archive format it knows and does not open, such as zip
- a compressed file that is damaged, is cut short, has bytes other than zeros
  after it, or decompresses to more than 4 GiB
- a tar archive from where it is damaged, ends inside a member, or holds a
  sparse file: the members after that are not read
- bytes other than zeros after the end of a tar archive, such as a second
  archive
- a member of a tar archive whose headers are not written plainly, such as a
  hard link that carries bytes, a directory that states a size, or a file whose
  pax header gives another size than its own header: other tar programs may read
  it differently from `fetchTarball`

A file in a format the scan does not know is read as a plain file. A tar archive
that ends between two members, without an end marker, counts as read.

```sh
nova-nix trust --expr 'derivation { name = "greeting"; system = "x86_64-linux"; builder = "/bin/sh"; args = [ "-c" "echo hello > $out" ]; }'
```

```text
Fixed-output inputs run as builders: 0
Fixed-output inputs holding prebuilt code: 0
Fixed-output inputs not fully read: 0
Fixed-output inputs holding no prebuilt code: 0
Builders outside the closure: 1
  /bin/sh, for 1 derivation
Builders in input sources: 0
Builtin builders: 0
Input sources: 0
This reports what the closure relies on, not whether any of it is safe.
```

This closure has no fixed-output input, and its builder is a program on the
host. From a clone of nova-pkgs, `nova-nix trust . -A hello` reports on GNU
Hello the same way, and `--json` prints the same facts as one JSON document for
a script to check.

The last line says what the report is. A closure with prebuilt code in it is not
a defect: the report shows where trust enters, and whether to accept it is your
decision. It names a builder that is a program on the host but cannot read it,
and it cannot see Windows' own DLLs, which no derivation produces. A
fixed-output derivation that a builtin fetches, with no inputs of its own, is
fetched first so that its bytes can be read. Any other is only downloaded from a
cache that holds it, since making it would run its builder.

## What a rebuild proves

`build --check` holds what you have to a build. For each derivation the target
holds, nova-nix downloads each output selected that is not valid from a cache
that holds it, builds or downloads the derivation's inputs as in any build,
and then builds the derivation itself again, beside its valid outputs. The
rebuild is always built, never downloaded. It compares each output that is
valid in the store with its rebuild, by NAR hash, and builds any other without
comparing it. The rebuild registers nothing, and what it wrote is removed. When
an output selected is not valid and no cache holds it, there is nothing to
compare, and the check fails with `some outputs of 'DRV' are not valid, so
checking is not possible`, where `DRV` is the derivation's path, followed by
upstream's hint to remove the flag to build it.

```sh
nova-nix build '<nova-pkgs>' -A hello --check
```

On Windows that downloads GNU Hello from cache.novavero.ai if your store lacks
it, downloads or builds what Hello is built from, then builds Hello again and
fails if its output comes out different. A difference fails the command with
status 104, so a caller can tell it from a build that broke. The
[command-line reference](https://novavero.ai/docs/nova-nix/cli) says how a
daemon changes the status, what `--keep-failed` keeps for comparison, and how a
passing check signs an output.

When a check passes, the output in your store has the bytes that a build of that
derivation produces on your machine from those inputs. For a path from a cache,
that shows the cache's output is what the derivation builds. When it fails, the
output and the rebuild differ, and the check cannot say which is at fault: a
build that does not repeat itself fails it too.

A pass leaves three things open:

- Only the derivation you name is rebuilt. Its inputs are downloaded or built as
  in any build, so a check does not look at what they hold.
- A pass shows that a build repeats, not that its sources or its builder are
  benign. `trust` is the tool for what a closure is made of.
- Bytes depend on where the store is. A build writes its store's directory into
  an output that records its own path, so such an output matches only a build
  made in a store at the same directory. The nova-pkgs cache holds what CI
  builds for a store at `C:\nix\store`.

## A toolchain built from a seed

nova-pkgs builds its Windows toolchain on Windows from the 1,623-byte seed of
[stage0-pe32](https://github.com/Novavero-AI/stage0-pe32), a 32-bit PE program
that reads pairs of hexadecimal digits and writes the bytes they spell. Each
later rung is an ordinary derivation that nova-nix builds with the seed or with
programs earlier rungs built, so the `trust` report over the stdenv's closure
shows the seed, and hex0 with the seed's hash, as the inputs a build runs as
builders, and CI fails unless that holds. Beyond Windows and the nova-nix
executable, a build in that closure runs no program the ladder did not build
except the seed; the Rust toolchain is the exception, since `rustc` and `cargo`
are upstream Rust's prebuilt binaries. Building the ladder yourself, with
`substituters =` in `nix.conf`, takes hours and asks no binary cache.

The
[bootstrap guide](https://github.com/Novavero-AI/nova-pkgs/blob/main/docs/bootstrap.md)
covers each rung, what the build trusts, and how CI runs and checks the ladder.

## Where to go next

- [Substitution and trust](../architecture/store-and-builds.md#substitution-and-trust):
  how a substitution is accepted, step by step.
- [nova-nix and upstream Nix](upstream-differences.md): what nova-nix matches
  and where it differs.
- [The command-line reference](https://novavero.ai/docs/nova-nix/cli): every
  flag and setting of `trust`, `build` and the signature settings.
