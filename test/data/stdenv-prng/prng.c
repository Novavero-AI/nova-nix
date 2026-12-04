/* Fills a buffer through ProcessPrng, which bcryptprimitives.dll exports and
   Rust's standard library calls to seed its hash maps.  The import library
   is MinGW-w64's libbcryptprimitives.a.  */
#include <windows.h>
#include <stdio.h>

__declspec (dllimport) BOOL WINAPI ProcessPrng (PBYTE data, SIZE_T size);

int
main (void)
{
  BYTE bytes[16];

  if (!ProcessPrng (bytes, sizeof bytes))
    {
      puts ("ProcessPrng failed");
      return 1;
    }
  puts ("ProcessPrng filled 16 bytes");
  return 0;
}
