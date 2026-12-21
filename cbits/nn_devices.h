/* The devices a build in a container opens (Nix.Builder.Devices), and the
 * grant that lets it.  A container of a build holds the capability
 * novaNixStore and, being less privileged, the group ALL RESTRICTED
 * APPLICATION PACKAGES (S-1-15-2-2), and Windows lets either open a device
 * only where the device's access list grants it.  The lists of Windows 11
 * build 26300 grant S-1-15-2-2 the access to two devices, the null device,
 * which programs open by the name NUL for /dev/null, and the mount point
 * manager, which turns a handle into the path with its drive letter that
 * GetFinalPathNameByHandleW gives; those of Windows Server 2025, build
 * 26100, grant it nothing there, so on it a container can open neither.
 * Each device's access list is rebuilt at every boot and only SYSTEM and
 * administrators may change it.  nn_devices_grant gives the capability the
 * same access, as one more entry the access list keeps until the machine
 * restarts, and nn_devices_revoke takes the entry off again.
 *
 * The devices are a fixed table of two, each with the NT name it is opened
 * by, so that no DOS device link is followed, and the access its entry
 * grants, which is the access the lists of Windows 11 build 26300 give
 * S-1-15-2-2 there.  The
 * decision whether an access list already grants it is
 * nn_devices_acl_grants, which the Haskell side makes again over the
 * descriptor nn_devices_read gives (Nix.Builder.Devices.grantsAccess), so
 * that a build is refused for want of the grant without a call that needs
 * more than the right to read the list.
 *
 * Each call that changes or reads a device answers 0, or the Win32 error
 * of the step that failed, or ERROR_SERVICE_SPECIFIC_ERROR where that step
 * has no Win32 error (a native status Windows maps to none), with *step
 * naming the step and the device it was made for as NN_DEVICES_STEP says.
 *
 * Only the Windows side of the Haskell imports these calls, so they are
 * declared and defined on Windows alone, and cabal lists the file under its
 * Windows conditional. */
#ifndef NN_DEVICES_H
#define NN_DEVICES_H

#include <wchar.h>

#ifdef _WIN32

/* The devices of the table, which index it: the null device, and the mount
 * point manager's. */
#define NN_DEVICE_NULL 0U
#define NN_DEVICE_MOUNT_POINT_MANAGER 1U
#define NN_DEVICE_COUNT 2U

/* The name the capability the grant is for is derived from: nova-nix's
 * store capability, which a container of every build holds
 * (Nix.Store.Access.storeCapability derives the same SID from the same
 * name). */
#define NN_DEVICES_CAPABILITY_NAME L"novaNixStore"

/* The steps a call can fail at, which the low byte of a step names, and
 * the device the step was made for, which the second byte names as the
 * device's number from 1, or 0 for a step that is made for none. */
#define NN_DEVICES_STEP_NONE 0UL
#define NN_DEVICES_STEP_CAPABILITY 1UL
#define NN_DEVICES_STEP_LOOKUP 2UL
#define NN_DEVICES_STEP_OPEN 3UL
#define NN_DEVICES_STEP_READ 4UL
#define NN_DEVICES_STEP_REWRITE 5UL
#define NN_DEVICES_STEP_WRITE 6UL
#define NN_DEVICES_STEP(step, device)                                          \
  ((step) | (((unsigned long)(device) + 1UL) << 8))

/* The access, as the mask its entry holds, that the device grants a
 * container where Windows grants it: how many bits, and the NT name the
 * device is opened by.  A device number outside the table has the mask 0
 * and no name. */
unsigned long nn_devices_mask(unsigned device);
const wchar_t *nn_devices_name(unsigned device);

/* Derive the SID of the capability NN_DEVICES_CAPABILITY_NAME, written to
 * *SID as a SID the caller releases with LocalFree. */
unsigned long nn_devices_capability(void **sid);

/* Whether the access list ACL, which is a null one where ACL is NULL,
 * grants a container of a build every right of MASK, written to *GRANTS as
 * 1 or 0, where the capability is the SID CAPABILITY.  A null list grants
 * every account every right.  Otherwise the rights are the union of the
 * plain allow entries that name S-1-15-2-2 or the capability, and none is
 * granted where an entry that is not a plain allow entry names either, as
 * a deny entry does, since the rights it takes depend on the order of the
 * entries; an inherit-only entry applies to no device and is passed over,
 * and an entry of a type whose layout this does not read counts as one
 * that names them, so the answer is the cautious one.  ERROR_INVALID_ACL
 * where ACL is not a valid access list. */
unsigned long nn_devices_acl_grants(const void *acl, const void *capability,
                                    unsigned long mask, int *grants);

/* Read the access list of DEVICE as a self-relative security descriptor that
 * holds it, the form Nix.Store.Access.parseSecurityDescriptor reads, into
 * BUFFER, which has SIZE bytes, and write the bytes the descriptor takes to
 * *NEEDED.  ERROR_INSUFFICIENT_BUFFER where it does not fit.  The right the
 * device is opened for is the right to read the list. */
unsigned long nn_devices_read(unsigned device, void *buffer,
                              unsigned long size, unsigned long *needed,
                              unsigned long *step);

/* For each device of the table, give the capability the access the device
 * has the mask of, unless the access list already grants a container it,
 * which the lists of Windows 11 build 26300 do: the list is written as it
 * is with every entry for the capability taken out and one allow entry for
 * the capability with the mask put at its end, and its owner, its group,
 * its system access list, whether it is protected from inheritance and
 * every other entry stay as they are.  A
 * device that has been done stays so where a later one fails.  The
 * process holds the right to change the devices' access lists: SYSTEM and
 * administrators do. */
unsigned long nn_devices_grant(unsigned long *step);

/* For each device of the table, take every entry for the capability off
 * its access list, and change nothing of a list that has none, nor any entry
 * of another account.  A device whose list cannot be read or changed does
 * not stop the devices after it from being done; the answer is the first
 * failure, with its step. */
unsigned long nn_devices_revoke(unsigned long *step);

#endif

#endif
