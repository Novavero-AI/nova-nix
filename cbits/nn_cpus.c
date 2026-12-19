#include "nn_cpus.h"

#include <string.h>

#if defined(__x86_64__) || defined(__i386__)
#include <cpuid.h>
#endif

#ifdef __linux__
#include <sys/utsname.h>
#endif

#ifdef __APPLE__
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/sysctl.h>
#endif

#ifndef _WIN32

#include <unistd.h>

long nn_online_processors(void) { return sysconf(_SC_NPROCESSORS_ONLN); }

int nn_windows_on_arm64(void) { return 0; }

#else /* _WIN32 */

#include <windows.h>

typedef BOOL(WINAPI *nn_is_wow64_process2)(HANDLE, USHORT *, USHORT *);

/* Windows has no sysconf. */
long nn_online_processors(void) { return -1; }

int nn_windows_on_arm64(void) {
  HMODULE kernel32;
  nn_is_wow64_process2 is_wow64_process2;
  USHORT process_machine;
  USHORT native_machine;

  /* IsWow64Process2 gives the machine's own processor, where
   * GetNativeSystemInfo gives an emulated program the one it is built
   * for.  It is resolved dynamically because it came after the first
   * Windows 10, and a Windows without it is older than any on ARM64. */
  kernel32 = GetModuleHandleW(L"kernel32.dll");
  if (kernel32 == NULL) {
    return 0;
  }
  is_wow64_process2 =
      (nn_is_wow64_process2)GetProcAddress(kernel32, "IsWow64Process2");
  if (is_wow64_process2 == NULL) {
    return 0;
  }
  if (!is_wow64_process2(GetCurrentProcess(), &process_machine,
                         &native_machine)) {
    return 0;
  }
  return native_machine == IMAGE_FILE_MACHINE_ARM64 ? 1 : 0;
}

#endif

int nn_wsl1(void) {
#ifdef __linux__
  static const char suffix[] = "-Microsoft";
  struct utsname name;
  size_t length;

  if (uname(&name) != 0) {
    return 0;
  }
  length = strlen(name.release);
  return length >= sizeof suffix - 1 &&
                 strcmp(name.release + length - (sizeof suffix - 1),
                        suffix) == 0
             ? 1
             : 0;
#else
  return 0;
#endif
}

int nn_rosetta_installed(void) {
#ifdef __APPLE__
  struct stat status;

  return lstat("/Library/Apple/usr/libexec/oah/libRosettaRuntime",
               &status) == 0
             ? 1
             : 0;
#else
  return 0;
#endif
}

#ifdef __APPLE__

int nn_files_per_process(void) {
  int count;
  size_t length = sizeof count;

  if (sysctlbyname("kern.maxfilesperproc", &count, &length, NULL, 0) != 0) {
    return -1;
  }
  return count;
}

#endif

/* Bit b of a register. */
static int bit_set(unsigned int reg, int b) { return (reg >> b) & 1u; }

/* The CPUID bits libcpuid's levels read: long mode in leaf 0x80000001's
 * EDX, SSE2 in leaf 1's EDX, SSSE3 and OSXSAVE in leaf 1's ECX, and
 * AVX512VL in leaf 7's EBX. */
enum {
  LONG_MODE_BIT = 29,
  SSE2_BIT = 26,
  SSSE3_BIT = 9,
  OSXSAVE_BIT = 27,
  AVX512VL_BIT = 31
};

/* How many vendors libcpuid decides a level for. */
enum { LEVEL_VENDOR_COUNT = 4 };

/* The vendors libcpuid decides a level for, as CPUID leaf 0 spells each in
 * EBX, EDX and ECX, four bytes of the name in each, the first lowest:
 * GenuineIntel, AuthenticAMD, HygonGenuine and CentaurHauls. */
static const unsigned int level_vendors[LEVEL_VENDOR_COUNT][3] = {
    {0x756e6547u, 0x49656e69u, 0x6c65746eu},
    {0x68747541u, 0x69746e65u, 0x444d4163u},
    {0x6f677948u, 0x6e65476eu, 0x656e6975u},
    {0x746e6543u, 0x48727561u, 0x736c7561u},
};

int nn_x86_64_level_of(unsigned int vendor_ebx, unsigned int vendor_edx,
                       unsigned int vendor_ecx, unsigned int leaf1_ecx,
                       unsigned int leaf1_edx, unsigned int leaf7_ebx,
                       unsigned int ext1_edx) {
  int known = 0;
  int v;

  for (v = 0; v < LEVEL_VENDOR_COUNT; v++) {
    if (vendor_ebx == level_vendors[v][0] &&
        vendor_edx == level_vendors[v][1] &&
        vendor_ecx == level_vendors[v][2]) {
      known = 1;
    }
  }
  if (!known) {
    return 0;
  }
  /* A processor without long mode has an IA-32 level, not one of these. */
  if (!bit_set(ext1_edx, LONG_MODE_BIT)) {
    return 0;
  }
  /* libcpuid 0.8.1's decode_architecture_version_x86 gives a level when
   * the last feature its list names is there, and stops at the first
   * level whose last feature is not: SSE2, SSSE3, OSXSAVE and AVX512VL. */
  if (!bit_set(leaf1_edx, SSE2_BIT)) {
    return 0;
  }
  if (!bit_set(leaf1_ecx, SSSE3_BIT)) {
    return 1;
  }
  if (!bit_set(leaf1_ecx, OSXSAVE_BIT)) {
    return 2;
  }
  if (!bit_set(leaf7_ebx, AVX512VL_BIT)) {
    return 3;
  }
  return 4;
}

#if defined(__x86_64__) || defined(__i386__)

int nn_x86_64_level(void) {
  unsigned int eax;
  unsigned int ebx;
  unsigned int ecx;
  unsigned int edx;
  unsigned int max_basic;
  unsigned int vendor_ebx;
  unsigned int vendor_edx;
  unsigned int vendor_ecx;
  unsigned int ecx1 = 0;
  unsigned int edx1 = 0;
  unsigned int ebx7 = 0;
  unsigned int edx81 = 0;

  /* A leaf the processor does not have is read as zeros. */
  __cpuid(0, max_basic, vendor_ebx, vendor_ecx, vendor_edx);
  if (max_basic >= 1) {
    __cpuid(1, eax, ebx, ecx1, edx1);
  }
  if (max_basic >= 7) {
    __cpuid_count(7, 0, eax, ebx7, ecx, edx);
  }
  __cpuid(0x80000000u, eax, ebx, ecx, edx);
  if (eax >= 0x80000001u) {
    __cpuid(0x80000001u, eax, ebx, ecx, edx81);
  }
  return nn_x86_64_level_of(vendor_ebx, vendor_edx, vendor_ecx, ecx1, edx1,
                            ebx7, edx81);
}

#else

int nn_x86_64_level(void) { return 0; }

#endif
