/*
 * The builder's system call filter as the test suite calls it: the program
 * for each architecture's kernel, whichever one this is built for, run over
 * one call as the kernel runs it.
 */

#include <stddef.h>
#include <stdint.h>

/* What a program that is not one the kernel takes answers, which no action
 * is. */
#define MALFORMED INT64_C(-1)

#if defined(__linux__)

#include "nn_filter.h"

static const struct sock_filter x86_64_filter[] = {X86_64_FILTER};
static const struct sock_filter i386_filter[] = {I386_FILTER};
static const struct sock_filter arm_filter[] = {ARM_FILTER};
static const struct sock_filter aarch64_filter[] = {AARCH64_FILTER};
static const struct sock_filter riscv64_filter[] = {RISCV64_FILTER};

struct program {
    const struct sock_filter *instructions;
    size_t length;
};

#define PROGRAM(filter) {filter, sizeof filter / sizeof filter[0]}

/* In the order Test.SyscallFilter numbers them. */
static const struct program programs[] = {PROGRAM(x86_64_filter), PROGRAM(i386_filter), PROGRAM(arm_filter),
                                          PROGRAM(aarch64_filter), PROGRAM(riscv64_filter)};

/* The word of CALL at OFFSET, as a load reads it: 1 with it in *WORD, or 0
 * where the kernel takes no such load. */
static int load_word(const struct seccomp_data *call, uint32_t offset, uint32_t *word)
{
    const unsigned char *bytes = (const unsigned char *)call;
    if (offset % sizeof *word != 0 || offset > sizeof *call - sizeof *word)
        return 0;
    *word = (uint32_t)bytes[offset] | (uint32_t)bytes[offset + 1] << 8 | (uint32_t)bytes[offset + 2] << 16
        | (uint32_t)bytes[offset + 3] << 24;
    return 1;
}

static int64_t run(const struct program *program, const struct seccomp_data *call)
{
    uint32_t loaded = 0;
    size_t at = 0;
    while (at < program->length) {
        const struct sock_filter *next = &program->instructions[at++];
        switch (next->code) {
        case BPF_LD | BPF_W | BPF_ABS:
            if (!load_word(call, next->k, &loaded))
                return MALFORMED;
            break;
        case BPF_ALU | BPF_AND | BPF_K: loaded &= next->k; break;
        case BPF_JMP | BPF_JA: at += next->k; break;
        case BPF_JMP | BPF_JEQ | BPF_K: at += loaded == next->k ? next->jt : next->jf; break;
        case BPF_JMP | BPF_JGE | BPF_K: at += loaded >= next->k ? next->jt : next->jf; break;
        case BPF_JMP | BPF_JGT | BPF_K: at += loaded > next->k ? next->jt : next->jf; break;
        case BPF_JMP | BPF_JSET | BPF_K: at += (loaded & next->k) != 0 ? next->jt : next->jf; break;
        case BPF_RET | BPF_K: return (int64_t)next->k;
        default: return MALFORMED;
        }
    }
    return MALFORMED;
}

/* The action the program numbered PROGRAM takes on the call NUMBER made for
 * the audit architecture ARCHITECTURE with SECOND and THIRD as its second
 * and third arguments, or -1 where no program has the number or it is not
 * one the kernel takes. */
int64_t nova_test_filter_action(int program, uint32_t architecture, int32_t number, uint64_t second, uint64_t third)
{
    struct seccomp_data call = {0, 0, 0, {0, 0, 0, 0, 0, 0}};
    if (program < 0 || (size_t)program >= sizeof programs / sizeof programs[0])
        return MALFORMED;
    call.nr = number;
    call.arch = architecture;
    call.args[1] = second;
    call.args[2] = third;
    return run(&programs[program], &call);
}

#else

int64_t nova_test_filter_action(int program, uint32_t architecture, int32_t number, uint64_t second, uint64_t third)
{
    (void)program;
    (void)architecture;
    (void)number;
    (void)second;
    (void)third;
    return MALFORMED;
}

#endif
