#ifndef NN_FILTER_H
#define NN_FILTER_H

/* The system call filter nn_protect.c puts on a builder, as the program for
 * each architecture's kernel.  They are all here, whichever one a build
 * takes, so that the test suite runs every one of them.  Linux's alone. */

#include <errno.h>
#include <linux/audit.h>
#include <linux/filter.h>
#include <linux/seccomp.h>
#include <stddef.h>
#include <stdint.h>
#include <sys/stat.h>

/* The filter refuses three kinds of call and allows every other:
 *
 *   chmod, fchmod, fchmodat and fchmodat2 with a setuid or setgid bit, with
 *   EPERM, so no build makes a program that runs as whoever owns it;
 *
 *   getxattr, setxattr, listxattr and their l and f forms, with ENOTSUP,
 *   which a program takes for a filesystem without extended attributes or
 *   ACLs: a store path's hash covers none, so none may sway a build;
 *
 *   add_key, request_key and keyctl, with ENOSYS, which a program takes for
 *   a kernel without keyrings: a builder that runs as the invoking user owns
 *   that user's keyrings, and could link one into its own and read the keys
 *   it holds.
 *
 * A program tells a call by its number, which depends on the architecture
 * the call is made for, so it has rules for each architecture its kernel
 * runs, and ends a thread that calls as any other. */

#define LOAD(field) BPF_STMT(BPF_LD | BPF_W | BPF_ABS, (field))
#define MASK(bits) BPF_STMT(BPF_ALU | BPF_AND | BPF_K, (bits))
#define SKIP(count) BPF_STMT(BPF_JMP | BPF_JA, (count))
#define IF_EQUAL(value, yes, no) BPF_JUMP(BPF_JMP | BPF_JEQ | BPF_K, (value), (yes), (no))
#define IF_AT_LEAST(value, yes, no) BPF_JUMP(BPF_JMP | BPF_JGE | BPF_K, (value), (yes), (no))
#define IF_ABOVE(value, yes, no) BPF_JUMP(BPF_JMP | BPF_JGT | BPF_K, (value), (yes), (no))
#define IF_ANY_BIT(bits, yes, no) BPF_JUMP(BPF_JMP | BPF_JSET | BPF_K, (bits), (yes), (no))
#define ANSWER(action) BPF_STMT(BPF_RET | BPF_K, (action))
#define REFUSE(error) ANSWER(SECCOMP_RET_ERRNO | ((error) & SECCOMP_RET_DATA))

#define CALL_ARCHITECTURE ((uint32_t)offsetof(struct seccomp_data, arch))
#define CALL_NUMBER ((uint32_t)offsetof(struct seccomp_data, nr))

/* The low half of an argument, which holds the whole of a mode.  Every
 * architecture below is little-endian, so it comes first. */
#define CALL_ARGUMENT(index) ((uint32_t)(offsetof(struct seccomp_data, args) + (index) * sizeof(uint64_t)))

/* fchmodat2 is newer than some kernel headers, and has one number on every
 * architecture below. */
#define FCHMODAT2 452

/* The rules for one architecture, given its numbers for the calls, with the
 * call's number loaded.  The nine extended attribute calls have
 * consecutive numbers on each, and so do the three key calls.  A jump
 * counts the instructions it passes over. */
#define RULES_LENGTH 17
#define RULES(chmod, fchmod, fchmodat, first_xattr, last_xattr, first_key, last_key) \
  IF_EQUAL(chmod, 8, 0), \
  IF_EQUAL(fchmod, 7, 0), \
  IF_EQUAL(fchmodat, 8, 0), \
  IF_EQUAL(FCHMODAT2, 7, 0), \
  IF_AT_LEAST(first_xattr, 0, 1), \
  IF_ABOVE(last_xattr, 0, 9), \
  IF_AT_LEAST(first_key, 0, 1), \
  IF_ABOVE(last_key, 0, 8), \
  ANSWER(SECCOMP_RET_ALLOW), \
  LOAD(CALL_ARGUMENT(1)), \
  SKIP(1), \
  LOAD(CALL_ARGUMENT(2)), \
  IF_ANY_BIT(S_ISUID | S_ISGID, 0, 1), \
  REFUSE(EPERM), \
  ANSWER(SECCOMP_RET_ALLOW), \
  REFUSE(ENOTSUP), \
  REFUSE(ENOSYS)

/* RULES where the call's architecture, which is loaded, is AUDIT_ARCH, and
 * otherwise what follows them, with the architecture still loaded. */
#define RULES_FOR(audit_arch, chmod, fchmod, fchmodat, first_xattr, last_xattr, first_key, last_key) \
  IF_EQUAL(audit_arch, 0, RULES_LENGTH + 1), \
  LOAD(CALL_NUMBER), \
  RULES(chmod, fchmod, fchmodat, first_xattr, last_xattr, first_key, last_key)

#define RULES_FOR_I386 RULES_FOR(AUDIT_ARCH_I386, 15, 94, 306, 226, 234, 286, 288)
#define RULES_FOR_ARM RULES_FOR(AUDIT_ARCH_ARM, 15, 94, 333, 226, 234, 309, 311)

/* An x32 call is an x86_64 one with this bit set in its number, and the
 * calls above have the same numbers in both. */
#define X32_CALL_BIT 0x40000000U

#define X86_64_FILTER \
  LOAD(CALL_ARCHITECTURE), \
  IF_EQUAL(AUDIT_ARCH_X86_64, 0, RULES_LENGTH + 2), \
  LOAD(CALL_NUMBER), \
  MASK(~X32_CALL_BIT), \
  RULES(90, 91, 268, 188, 196, 248, 250), \
  RULES_FOR_I386, \
  ANSWER(SECCOMP_RET_KILL)

#define I386_FILTER LOAD(CALL_ARCHITECTURE), RULES_FOR_I386, ANSWER(SECCOMP_RET_KILL)

#define ARM_FILTER LOAD(CALL_ARCHITECTURE), RULES_FOR_ARM, ANSWER(SECCOMP_RET_KILL)

/* The 64-bit architectures that number their calls by the kernel's generic
 * table, which has no chmod: fchmod's number stands in its place. */
#define RULES_FOR_GENERIC(audit_arch) RULES_FOR(audit_arch, 52, 52, 53, 5, 13, 217, 219)

#define AARCH64_FILTER \
  LOAD(CALL_ARCHITECTURE), RULES_FOR_GENERIC(AUDIT_ARCH_AARCH64), RULES_FOR_ARM, ANSWER(SECCOMP_RET_KILL)

#define RISCV64_FILTER LOAD(CALL_ARCHITECTURE), RULES_FOR_GENERIC(AUDIT_ARCH_RISCV64), ANSWER(SECCOMP_RET_KILL)

#endif
