/* What nova-nix asks of the machine it runs on. */
#ifndef NN_CPUS_H
#define NN_CPUS_H

/* The processor count upstream Nix's C++ runtime reports for
 * std::thread::hardware_concurrency, which upstream's default for its
 * `cores` setting is built on: sysconf(_SC_NPROCESSORS_ONLN), the call
 * libc++ makes for it.  libstdc++ calls glibc's get_nprocs instead, the
 * function glibc's sysconf answers that name with.  Returns the count, or
 * -1 when sysconf has no answer.  Windows compiles a constant -1 stub
 * because the cabal c-sources entry is unconditional; the Haskell side
 * counts processors through GHC's RTS there and never calls it. */
long nn_online_processors(void);

/* Whether this is Windows on an ARM64 processor, which runs a program
 * built for another under emulation: 1 or 0, and 0 on every other
 * system. */
int nn_windows_on_arm64(void);

/* Whether this is Linux under WSL1, whose kernel release ends in
 * "-Microsoft", as upstream's Settings::isWSL1 reads it: 1 or 0, and 0 on
 * every other system. */
int nn_wsl1(void);

/* Whether Rosetta 2 is installed on macOS: its runtime file is there, a
 * link not followed, as upstream's default extra-platforms checks it at
 * 2.34.9 and 2.36.0 (2.24.9 runs `arch -arch x86_64 /usr/bin/true`
 * instead).  1 or 0, and 0 on every other system. */
int nn_rosetta_installed(void);

#ifdef __APPLE__
/* The kernel's limit on the files one process may have open, sysctl's
 * kern.maxfilesperproc, which caps a process's descriptors whatever its
 * soft and hard limits say.  Returns the count, or -1 when sysctl has no
 * answer.  Only macOS has it, and only macOS's Haskell side reads it. */
int nn_files_per_process(void);
#endif

/* The x86-64 microarchitecture level libcpuid 0.8.1 gives a processor
 * whose CPUID registers are given, as its feature_level, which upstream
 * Nix's computeLevels reads at 2.34.9 and 2.36.0 (2.24.9 checks every
 * feature of each level instead): 0 for none, or 1 to 4 for x86-64-v1 to
 * x86-64-v4.  The registers are leaf 0's vendor in EBX, EDX and ECX, leaf
 * 1's ECX and EDX, leaf 7's EBX and leaf 0x80000001's EDX, each zero
 * where the processor has no such leaf.  It reads nothing but them, so it
 * runs on every system. */
int nn_x86_64_level_of(unsigned int vendor_ebx, unsigned int vendor_edx,
                       unsigned int vendor_ecx, unsigned int leaf1_ecx,
                       unsigned int leaf1_edx, unsigned int leaf7_ebx,
                       unsigned int ext1_edx);

/* nn_x86_64_level_of this processor's registers, read with CPUID.  It is
 * 0 on a processor that is not x86. */
int nn_x86_64_level(void);

#endif
