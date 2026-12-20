/* What a token says of its AppContainer: see nn_container_token.h. */
#include "nn_container_token.h"

#ifdef _WIN32

#include <stdint.h>
#include <string.h>

/* The security attribute the system puts on the token of a less privileged
 * AppContainer, which makes an access check pass over what ALL APPLICATION
 * PACKAGES grants.  It is a 64-bit unsigned attribute of value 1 on such a
 * token and is on no other token of an AppContainer. */
static const WCHAR less_privileged_attribute[] = NN_LESS_PRIVILEGED_ATTRIBUTE;

/* A token's AppContainer SID: a TOKEN_APPCONTAINER_INFORMATION and the SID
 * it points at, which follows it in the buffer and is at most
 * SECURITY_MAX_SID_SIZE bytes, so one call fills it.  The union aligns the
 * buffer for the structure. */
union container_sid {
  TOKEN_APPCONTAINER_INFORMATION information;
  BYTE bytes[sizeof(TOKEN_APPCONTAINER_INFORMATION) + SECURITY_MAX_SID_SIZE];
};

/* Ask TOKEN a question that is answered with a flag, which is nonzero for
 * yes.  A call that fails leaves its error in *ERROR and answers 0. */
static int flag_of(HANDLE token, TOKEN_INFORMATION_CLASS question,
                   DWORD *error, DWORD *flag) {
  DWORD size = 0;

  *flag = 0;
  if (!GetTokenInformation(token, question, flag, sizeof *flag, &size)) {
    *error = GetLastError();
    return 0;
  }
  return 1;
}

/* Whether COUNT elements of SIZE bytes each, at POINTER, lie inside the
 * BUFFER_SIZE bytes at BUFFER.  The arithmetic is on integers, since
 * pointers to different objects are not comparable. */
static int lies_inside(const void *buffer, size_t buffer_size,
                       const void *pointer, size_t count, size_t size) {
  uintptr_t start = (uintptr_t)buffer;
  uintptr_t at = (uintptr_t)pointer;

  if (size != 0 && count > buffer_size / size) {
    return 0;
  }
  return at >= start && at - start <= buffer_size &&
         count * size <= buffer_size - (at - start);
}

/* Whether ATTRIBUTE is the one that marks a less privileged container: by
 * its name, a type of 64-bit unsigned values, a first value that is set and
 * flags that do not mark it disabled, since what a disabled attribute does
 * to an access check is not relied on.  BUFFER holds it, BUFFER_SIZE bytes,
 * and what it points at has to be in there too. */
static int marks_less_privileged(
    const void *buffer, size_t buffer_size,
    const struct nn_security_attribute *attribute) {
  if (attribute->name.length != sizeof less_privileged_attribute -
                                    sizeof(WCHAR) ||
      !lies_inside(buffer, buffer_size, attribute->name.buffer,
                   attribute->name.length, 1) ||
      memcmp(attribute->name.buffer, less_privileged_attribute,
             attribute->name.length) != 0) {
    return 0;
  }
  return attribute->type == NN_ATTRIBUTE_TYPE_UINT64 &&
         (attribute->flags & NN_ATTRIBUTE_DISABLED) == 0 &&
         attribute->count >= 1 &&
         lies_inside(buffer, buffer_size, attribute->values, 1,
                     sizeof *attribute->values) &&
         attribute->values[0] != 0;
}

int nn_attributes_less_privileged(const void *buffer, size_t size,
                                  int *less_privileged) {
  const struct nn_security_attributes *attributes = buffer;
  ULONG index;

  *less_privileged = 0;
  /* Only the first layout is read: a later one may place its fields
   * elsewhere, and an answer from them would be a guess. */
  if (size < sizeof *attributes ||
      attributes->version != NN_ATTRIBUTES_VERSION_1 ||
      (attributes->count != 0 &&
       !lies_inside(buffer, size, attributes->attributes, attributes->count,
                    sizeof *attributes->attributes))) {
    return 0;
  }
  for (index = 0; index < attributes->count && !*less_privileged; index++) {
    *less_privileged =
        marks_less_privileged(buffer, size, &attributes->attributes[index]);
  }
  return 1;
}

/* Ask TOKEN whether it is of a less privileged AppContainer, by the
 * attribute that marks one: *LESS_PRIVILEGED is 1 where it has it.  A call
 * that fails, or an answer that is not laid out as expected, leaves its
 * error in *ERROR and answers 0. */
static int less_privileged_of(HANDLE token, DWORD *error,
                              int *less_privileged) {
  DWORD size = 0;
  DWORD sizing_error;
  void *buffer;
  int read;

  *less_privileged = 0;
  /* A query for no bytes that succeeds answers nothing: the error to read
   * belongs to a call that failed. */
  if (GetTokenInformation(token, TokenSecurityAttributes, NULL, 0, &size)) {
    *error = ERROR_INVALID_DATA;
    return 0;
  }
  sizing_error = GetLastError();
  if (sizing_error != ERROR_INSUFFICIENT_BUFFER) {
    *error = sizing_error;
    return 0;
  }
  buffer = LocalAlloc(LMEM_FIXED, size);
  if (buffer == NULL) {
    *error = ERROR_NOT_ENOUGH_MEMORY;
    return 0;
  }
  if (!GetTokenInformation(token, TokenSecurityAttributes, buffer, size,
                           &size)) {
    *error = GetLastError();
    LocalFree(buffer);
    return 0;
  }
  read = nn_attributes_less_privileged(buffer, size, less_privileged);
  if (!read) {
    *error = ERROR_INVALID_DATA;
  }
  LocalFree(buffer);
  return read;
}

enum nn_container_verdict nn_token_container(HANDLE token, PSID container,
                                             DWORD *error) {
  DWORD contained;
  int less_privileged;
  DWORD size = 0;
  union container_sid own;

  *error = ERROR_SUCCESS;
  if (!flag_of(token, TokenIsAppContainer, error, &contained)) {
    return NN_CONTAINER_UNREAD;
  }
  if (contained == 0) {
    return NN_CONTAINER_NONE;
  }
  if (!less_privileged_of(token, error, &less_privileged)) {
    return NN_CONTAINER_UNREAD;
  }
  if (!less_privileged) {
    return NN_CONTAINER_NOT_LESS_PRIVILEGED;
  }
  if (!GetTokenInformation(token, TokenAppContainerSid, &own, sizeof own,
                           &size)) {
    *error = GetLastError();
    return NN_CONTAINER_UNREAD;
  }
  if (own.information.TokenAppContainer == NULL ||
      !EqualSid(own.information.TokenAppContainer, container)) {
    return NN_CONTAINER_OTHER;
  }
  return NN_CONTAINER_PLANNED;
}

#endif
