/*
 * nn_failure.h - The failure a value keeps for nova-nix.
 *
 * A value whose force failed keeps the failure, and a later force raises
 * it again without evaluating, as upstream's failed value holds the
 * exception its force threw (Value::Failed in value.hh, and
 * handleEvalExceptionForThunk in eval.cc, from 2.34.0).  A thunk holds
 * one under NN_THUNK_FAILED (nn_thunk.h): the kind of failure, the status
 * the command exits with, the message, and the lines of context the
 * failure has gathered, innermost first.
 *
 * Upstream's values hold the exception object itself, which every frame
 * it goes on to unwind through adds its line to.  A failure here is that
 * object: every value the failure unwinds through holds the one, and it
 * takes each line as the evaluator adds it (nn_failure_add_line).  The
 * evaluator's exception names it by serial and not by address: no serial
 * is given twice in a process, so one that outlives its failure finds
 * nothing (nn_failure_find), where an address could find another object.
 *
 * A failure holds bytes, and of the data layer only the cell it was
 * found forcing again, where it is that infinite recursion
 * (nn_thunk_mark_reentered).  Failures are malloc'd and tracked
 * (nn_tracker.h) for bulk cleanup via nn_failure_free_all() at arena
 * teardown, and the region collector frees one once no value holds it
 * (nn_region.h).  Not thread-safe.
 */

#ifndef NN_FAILURE_H
#define NN_FAILURE_H

#include "nn_tracker.h"

#include <stddef.h>
#include <stdint.h>

struct nn_thunk;

/* --- Kinds --- */

/* What builtins.tryEval catches: builtins.throw and a failed assert. */
#define NN_FAILURE_THROWN 0
/* Any other error of the expression's own. */
#define NN_FAILURE_ERROR  1
/* builtins.abort and infinite recursion. */
#define NN_FAILURE_ABORT  2
/* An error that is not the expression's: a file, a build, the policy. */
#define NN_FAILURE_OUTSIDE 3
/* The refusal of an import from derivation. */
#define NN_FAILURE_IMPORT 4

/* --- Types --- */

/* A message's or a line's bytes: len of them, with no terminator. */
typedef struct nn_failure_text {
    uint32_t len;
    char     bytes[];
} nn_failure_text_t;

/* A failure.  `lines` holds line_count lines in the order they were
 * added, innermost first, with room for line_cap, and is NULL while there
 * is none.  text_bytes is what the message and the lines hold from the
 * allocator.
 *
 * `reentered` is the cell a force found forcing again while the cell's
 * own force ran, where the failure is that infinite recursion or one made
 * of it raised again (nn_failure_set_reentered), which the failure holds,
 * and NULL for any other failure.  `work`, with its form
 * and instruction, is what that cell ran, kept from the inner force that
 * left the cell FAILED until the force running it ends, which puts it
 * back in the cell if it puts the cell back to work, and NULL from then
 * (nn_thunk_mark_reentered, nn_thunk_mark_pending).  No walk follows
 * `work`: what it points at was made before the cell, so before every
 * region that force opens, and none of them frees it. */
typedef struct nn_failure {
    uint64_t            serial;
    uint64_t            text_bytes;
    nn_failure_text_t  *message;
    nn_failure_text_t **lines;
    struct nn_thunk    *reentered;
    void               *work;
    uint32_t            line_count;
    uint32_t            line_cap;
    uint32_t            work_bc_idx;
    int32_t             status;
    uint8_t             kind;
    uint8_t             work_form;
} nn_failure_t;

/* --- Lifecycle --- */

/* A failure of an NN_FAILURE_* kind with no line yet, whose message is a
 * copy of the `len` bytes at `message`.  Returns NULL on allocation
 * failure, outside an evaluation session, or for a message longer than
 * UINT32_MAX bytes.  A kind that is none of the above aborts
 * (NN_ASSERT). */
nn_failure_t *nn_failure_new(uint8_t kind, int32_t status, const char *message, size_t len);

/* Add a line outside the ones the failure holds: a copy of the `len`
 * bytes at `line`.  Returns 0, or -1 with the failure unchanged on
 * allocation failure or for a line longer than UINT32_MAX bytes. */
int nn_failure_add_line(nn_failure_t *failure, const char *line, size_t len);

/* The failure with a serial, or NULL once it is freed. */
nn_failure_t *nn_failure_find(uint64_t serial);

/* Name `cell`, not NULL, as the one a failure made of infinite recursion
 * raised again was found forcing again, as the recursion it was made of
 * names it, as upstream's copy of an error names the value the error
 * named.  The failure holds the cell, older than the failure, so regions
 * need no record of the store.  A failure that names a cell already
 * aborts (NN_ASSERT). */
void nn_failure_set_reentered(nn_failure_t *failure, struct nn_thunk *cell);

/* Free every tracked failure.  Call once at evaluation end. */
void nn_failure_free_all(void);

/* --- Accessors --- */

/* The serial, which no other failure of the process has had or will
 * have, and which is never 0. */
uint64_t nn_failure_serial(const nn_failure_t *failure);

uint8_t nn_failure_kind(const nn_failure_t *failure);
int32_t nn_failure_status(const nn_failure_t *failure);

/* The cell the failure names as the one it was found forcing again, or
 * NULL. */
struct nn_thunk *nn_failure_reentered(const nn_failure_t *failure);

/* The message's bytes, with their count in *len. */
const char *nn_failure_message(const nn_failure_t *failure, uint32_t *len);

uint32_t nn_failure_line_count(const nn_failure_t *failure);

/* Line `i`'s bytes, the innermost line's at 0, with their count in *len.
 * `i` must be below the line count: an index past it aborts
 * (NN_ASSERT). */
const char *nn_failure_line(const nn_failure_t *failure, uint32_t i, uint32_t *len);

/* --- Census (nn_stats.h) --- */

/* Every failure allocated and not yet freed, in the order of their
 * serials: the module's own tracker, whose array moves when the next
 * failure is made and is freed by nn_failure_free_all. */
const nn_tracker_t *nn_failure_tracked(void);

/* Free the failures from place `from` of the tracker on that `keep`
 * refuses, and close up the rest (nn_tracker_sweep). */
void nn_failure_sweep(uint32_t from, nn_tracker_keep_t keep, void *ctx);

/* Bytes a failure holds from the allocator. */
uint64_t nn_failure_bytes(const nn_failure_t *failure);

#endif /* NN_FAILURE_H */
