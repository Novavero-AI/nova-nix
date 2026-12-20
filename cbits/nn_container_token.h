/* What a process's token says of the AppContainer it runs in, which the
 * sandbox helper checks of the builder it has started before the builder
 * runs, and the tests check of their own tokens.
 *
 * The file is built on every platform and holds code on Windows alone, as
 * nn_sweep.h is: the C99 strict job lints every C file under cbits on
 * Linux.  The sandbox helper's Windows build lists it among its sources. */
#ifndef NN_CONTAINER_TOKEN_H
#define NN_CONTAINER_TOKEN_H

/* Declares something on every platform, so that nn_container_token.c is not
 * an empty translation unit where the rest of the file is not built. */
#include <stddef.h>

#ifdef _WIN32

#include <windows.h>

/* What a token is, as far as its container goes. */
enum nn_container_verdict {
  /* A token of the less privileged AppContainer asked for: the one with the
   * SID given, whose access checks pass over what ALL APPLICATION PACKAGES
   * is granted. */
  NN_CONTAINER_PLANNED,
  /* A token of no AppContainer. */
  NN_CONTAINER_NONE,
  /* A token of an AppContainer that is not a less privileged one, which
   * ALL APPLICATION PACKAGES lets in wherever it is granted. */
  NN_CONTAINER_NOT_LESS_PRIVILEGED,
  /* A token of a less privileged AppContainer with another SID. */
  NN_CONTAINER_OTHER,
  /* A token that could not be asked, for the Win32 error in *ERROR. */
  NN_CONTAINER_UNREAD
};

/* The name of the security attribute the system puts on the token of a less
 * privileged AppContainer. */
#define NN_LESS_PRIVILEGED_ATTRIBUTE L"WIN://NOALLAPPPKG"

/* The version of the layout below, the only one read. */
#define NN_ATTRIBUTES_VERSION_1 1

/* The type the system gives an attribute whose values are 64-bit unsigned,
 * and the flag that marks an attribute disabled. */
#define NN_ATTRIBUTE_TYPE_UINT64 2
#define NN_ATTRIBUTE_DISABLED 0x0010

/* What GetTokenInformation(TokenSecurityAttributes) answers: the header and,
 * in the same buffer, an array of attributes with the name and the values of
 * each, reached by pointers into the buffer.  The Windows SDK's headers do
 * not declare the layout.  A name's length is in bytes and the name has no
 * terminator. */
struct nn_attribute_name {
  USHORT length;
  USHORT capacity;
  WCHAR *buffer;
};

struct nn_security_attribute {
  struct nn_attribute_name name;
  USHORT type;
  USHORT reserved;
  ULONG flags;
  ULONG count;
  ULONG64 *values;
};

struct nn_security_attributes {
  USHORT version;
  USHORT reserved;
  ULONG count;
  struct nn_security_attribute *attributes;
};

/* Read the SIZE bytes at BUFFER, which GetTokenInformation answers for
 * TokenSecurityAttributes, for the attribute that marks a less privileged
 * container.  Answers 1 where the buffer is read, and 0 where it is not: it
 * is smaller than the header, its version is not NN_ATTRIBUTES_VERSION_1, or
 * the array of attributes, where the header counts any, leads outside it.
 * *LESS_PRIVILEGED is 1 only where the buffer is read and holds the
 * attribute enabled, as the system makes it, and 0 for any other buffer.
 * An attribute that is disabled, one whose first value is 0, and one whose
 * name or values lead outside the buffer is no mark, and the answer for it
 * is 1 with *LESS_PRIVILEGED 0, as it is for a header that counts no
 * attributes. */
int nn_attributes_less_privileged(const void *buffer, size_t size,
                                  int *less_privileged);

/* Say what TOKEN, a token opened for TOKEN_QUERY, is of the AppContainer
 * with the SID CONTAINER: only a token of that container, less privileged,
 * is NN_CONTAINER_PLANNED.  Any answer but that is a refusal, and a query
 * that fails is one: *ERROR is the Win32 error of the call that failed for
 * NN_CONTAINER_UNREAD, and 0 for any other answer. */
enum nn_container_verdict nn_token_container(HANDLE token, PSID container,
                                             DWORD *error);

#endif

#endif
