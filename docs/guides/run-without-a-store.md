# Run a program on a PC without nova-nix

`nova-nix bundle` builds a package and copies it to a folder whose programs run
on a Windows PC that has no Nix store. A program in the store asks for its DLLs
by their paths there. In the folder it finds them beside it.

## What you need

- nova-nix on Windows, installed as [the Get started page](../get-started/windows.md)
  describes.
- A `default.nix` that builds the program. `nova-nix init` writes one for a
  Rust or CMake project, and [Pin a package set in a project](use-in-a-project.md)
  shows one written by hand.

## Make the folder

In the project folder:

```powershell
nova-nix bundle
```

The programs are in `result-bundle\bin`. The license files of the packages that
the DLLs come from are in `result-bundle\share\licenses`. Copy the whole folder
to the other PC.

`nova-nix bundle` takes the options of `nova-nix build` that choose a package,
so `-A` picks one of several. It never writes to a folder that is there
already. Remove the old one first, or name another:

```powershell
nova-nix bundle . -A app -o app-1.2
```

## Read the notes

A note names a store path that the folder's files still hold, with the first
file that holds it and how many others do:

```text
note: result-bundle\bin\app.exe holds the store path C:\nix\store\...-app-1.2; if a program reads it, the program may not run on another PC
```

A path in a message or in debug information does no harm. A program that opens
its data files by such a path does not find them on the other PC. Have it look
for them from its own folder instead.

Another note names a program or DLL that asks for a DLL by a path outside the
store. The other PC needs that DLL at the same path.

## Add what the DLLs load themselves

`nova-nix bundle` takes from other packages the DLLs that a program or DLL is
linked with, and their license files. It does not take a data file or a plugin
that the package of such a DLL holds, such as OpenSSL's `legacy.dll`. If your
program needs one, copy it into the folder and tell the program where it is.

## Keep the folder out of the project's source

A recipe that takes the whole project folder as its source takes
`result-bundle` with it, and the next build starts over. The recipe that
`nova-nix init` writes names `result-bundle` in its source filter, which leaves
the folder out. If your recipe does not name it, make the folder outside the
project:

```powershell
nova-nix bundle . -o ..\app
```

## Where to go next

- [The command-line reference](https://novavero.ai/docs/nova-nix/cli): what
  `nova-nix bundle` copies and what it refuses, and every other command.
- [Use binary caches](binary-caches.md): give the package to a PC that has
  nova-nix.
