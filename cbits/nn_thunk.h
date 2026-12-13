/*
 * nn_thunk.h - Arena-allocated thunk memoization cells for nova-nix.
 *
 * Thunks are the core memoization mechanism in Nix evaluation.  A thunk
 * starts as PENDING (holding a bytecode index and the C environment it
 * runs in, or a deferred application's cells) and transitions to COMPUTED
 * (holding the result value) on first force.  A BLACKHOLE state detects
 * infinite recursion; a cell for a value that holds it starts there, with
 * nothing to run, until a setter fills it (nn_thunk_new_blackhole).  A
 * thunk whose force failed is FAILED, holding the failure, which every
 * later force raises again (nn_failure.h).
 *
 * Each thunk is a 16-byte C struct in an arena, invisible to GHC's GC.
 *
 * Arena: chunked bump allocator.  The region collector frees a line of
 * thunks once nothing reaches any of them, and hands it out again
 * (nn_region.h); the rest are freed at once when the arena is destroyed.
 * A pointer to a thunk stays valid while the thunk is reachable, and
 * until nn_thunk_destroy() while no collector runs.
 *
 * A PENDING payload is the nn_env_t * the code runs in, or the cells of
 * a deferred application, a builtin's per-element application of a
 * function (map, mapAttrs and the like) as upstream's app value is a
 * function and its argument (value.hh at 2.24.9); either lives in the env
 * pages, so a pending thunk holds no reference into the GHC heap.  A
 * recursive frame (rec attrs, let, a formals set) is allocated with its
 * slot array before the thunks that point at it, and its slots are
 * filled after, as upstream allocates env2 before filling its values.
 * COMPUTED payloads are inline scalars (int/float/bool/null via val_tag
 * 0-3), C objects (str/path/list/attrs/ctxstr/lambda via val_tag 4-9, a
 * builtin's partial application via 11), or a builtin's index (10), so
 * every value lives in C and holds nothing in GHC's heap.
 *
 * Lifecycle: nn_thunk_init() before evaluation, nn_thunk_destroy()
 * after.  Not thread-safe - single-threaded evaluation only.
 */

#ifndef NN_THUNK_H
#define NN_THUNK_H

#include <stdint.h>

/* --- Thunk states --- */

#define NN_THUNK_PENDING   0
#define NN_THUNK_COMPUTED  1
#define NN_THUNK_BLACKHOLE 2
#define NN_THUNK_FAILED    3

/* --- Pending forms (valid when state is PENDING or BLACKHOLE) --- */

/* Code: the instruction at bc_idx, run in the env at payload. */
#define NN_PENDING_CODE   0
/* A deferred application of a function to one argument, or to two in
 * turn, as upstream's mapAttrs nests two app values: the payload is the
 * cells, the function's first, one more than the form's number of
 * arguments (nn_env_alloc_app_cells). */
#define NN_PENDING_APPLY1 1
#define NN_PENDING_APPLY2 2
/* Nothing to run: a cell made BLACKHOLE for a value that holds it, which
 * a setter fills once the value exists (nn_thunk_new_blackhole).  The
 * payload is NULL, and the cell is never PENDING.  A FAILED cell has the
 * form too, and its failure for a payload. */
#define NN_PENDING_NONE   3

/* --- Value tags (valid when state == COMPUTED) --- */

#define NN_VALUE_INT     0   /* payload = (void*)(intptr_t)int64_value */
#define NN_VALUE_FLOAT   1   /* payload = memcpy'd double */
#define NN_VALUE_BOOL    2   /* payload = (void*)(intptr_t)(0 or 1) */
#define NN_VALUE_NULL    3   /* payload = NULL */
#define NN_VALUE_STR     4   /* payload = nn_str_t* (no context) */
#define NN_VALUE_PATH    5   /* payload = nn_str_t* (the path's UTF-8 text) */
#define NN_VALUE_LIST    6   /* payload = nn_list_t* */
#define NN_VALUE_ATTRS   7   /* payload = nn_attrset_t* */
#define NN_VALUE_CTXSTR  8   /* payload = nn_ctxstr_t* (string with context) */
#define NN_VALUE_LAMBDA  9   /* payload = nn_lambda_t* (lambda closure) */
#define NN_VALUE_PRIMOP  10  /* payload = (void*)(uintptr_t)builtin index */
#define NN_VALUE_PRIMOP_APP 11 /* payload = nn_primop_app_t* (nn_primop.h) */

/* --- Types --- */

/* A thunk: mutable cell holding either pending work or a computed value.
 * 16 bytes: state(1) + val_tag(1) + form(1) + _pad(1) + bc_idx(4) +
 * payload(8).  val_tag is valid only when state == COMPUTED, and form
 * only when it is PENDING or BLACKHOLE.
 *
 * PENDING:   form selects interpretation of bc_idx and payload:
 *            CODE: bc_idx = bytecode instruction index,
 *                  payload = nn_env_t * the code runs in
 *            APPLY1, APPLY2: payload = the application's cells,
 *                  bc_idx unused
 * COMPUTED:  val_tag selects interpretation of payload:
 *            INT/BOOL: (intptr_t) cast of scalar
 *            FLOAT: memcpy'd double
 *            NULL: ignored
 *            PRIMOP: (uintptr_t) cast of the builtin's index
 *            others: a pointer to the C object
 * BLACKHOLE: a code thunk whose code runs, its form, bc_idx and payload
 *            as they were PENDING, kept for nn_thunk_mark_pending, which
 *            puts the thunk back to work; or NONE, with no payload, for a
 *            cell made BLACKHOLE (nn_thunk_new_blackhole), which has no
 *            work to go back to.  An application is never BLACKHOLE, as
 *            upstream marks no app value (nn_thunk_mark_blackhole).
 * FAILED:    payload = the nn_failure_t * the thunk keeps, and form is
 *            NONE: what it ran is gone, as upstream's failed value holds
 *            its exception where the thunk's env and expression were;
 *            a code thunk an inner force left FAILED while its own force
 *            runs has its work in the failure until that force ends
 *            (nn_thunk_mark_reentered), and an application's force
 *            holds the application's work until it ends
 *            (nn_thunk_restore_application) */
typedef struct nn_thunk {
    uint8_t   state;
    uint8_t   val_tag;
    uint8_t   form;      /* PENDING and BLACKHOLE: an NN_PENDING_* form */
    uint8_t   _pad;
    uint32_t  bc_idx;    /* PENDING code: bytecode index; otherwise never read */
    void     *payload;
} nn_thunk_t;

/* C99-compatible compile-time check of the 16 bytes above. */
typedef char nn_thunk_size_check_[(sizeof(nn_thunk_t) == 16) ? 1 : -1];

/* Nix integers are int64_t, stored inline via (intptr_t) cast into payload.
 * This requires pointers to be at least 64 bits.  32-bit targets would
 * silently truncate large integers.  C99-compatible compile-time check: */
typedef char nn_thunk_ptr_size_check_[(sizeof(void *) >= sizeof(int64_t)) ? 1 : -1];

/* --- Blocks --- */

/* The cells each block of the arena holds. */
#define NN_THUNK_BLOCK_CELLS 65536u

/* --- Lifecycle --- */

/* Initialize the global thunk arena with its first block.  Called only
 * while the arena is not live (nn_thunk_live is 0), as a second init
 * would leak the live arena's blocks, and before any thunk allocation:
 * outside the init .. destroy window every allocator returns NULL. */
void nn_thunk_init(void);

/* Nonzero between nn_thunk_init and nn_thunk_destroy. */
int nn_thunk_live(void);

/* Destroy the global thunk arena, freeing all block memory.  The
 * objects a cell points to belong to their own allocators.  Every
 * nn_thunk_t pointer into the arena becomes invalid after this call; the
 * static cells (below) do not. */
void nn_thunk_destroy(void);

/* --- Allocation --- */

/* No instruction's index, which nn_thunk_get_bc_idx answers for a thunk
 * that runs none: the bytecode emitters answer it only for an append
 * that failed (nn_bytecode.h). */
#define NN_THUNK_NO_CODE UINT32_MAX

/* Allocate a new PENDING thunk with a bytecode index + env payload.
 * Returns a pointer into arena memory, valid as the arena's are, or NULL
 * when the thunk cannot be allocated.
 * bc_idx is the root instruction index in the bytecode store, never
 * NN_THUNK_NO_CODE (asserted).
 * env is the nn_env_t * the code runs in.  It must already exist, but
 * its slots need not be filled yet: nothing reads them until the thunk
 * is forced. */
nn_thunk_t *nn_thunk_new_bc(uint32_t bc_idx, void *env);

/* Allocate a new PENDING thunk deferring the application of the function
 * in `fn` to the argument in `arg`, or, for nn_thunk_new_apply2, to
 * `first` and then the result to `second`.  No cell is NULL (asserted).
 * Returns NULL when the thunk or its cells cannot be allocated. */
nn_thunk_t *nn_thunk_new_apply1(nn_thunk_t *fn, nn_thunk_t *arg);
nn_thunk_t *nn_thunk_new_apply2(nn_thunk_t *fn, nn_thunk_t *first, nn_thunk_t *second);

/* Allocate a BLACKHOLE thunk with nothing to run (NN_PENDING_NONE), for
 * a value that holds its own cell, as the builtins set holds itself
 * (addConstant in upstream's eval.cc): the cell exists before the value,
 * a setter fills it once the value does, and a force before then finds
 * it BLACKHOLE and reports infinite recursion, which reading a value
 * while it is being made is.  Returns NULL when the thunk cannot be
 * allocated. */
nn_thunk_t *nn_thunk_new_blackhole(void);

/* Read the bytecode index of a PENDING or BLACKHOLE code thunk, or
 * NN_THUNK_NO_CODE for any other form, an application or a cell with
 * nothing to run, so that one read tells a code thunk, nearly every thunk
 * forced, from the rest. */
uint32_t nn_thunk_get_bc_idx(const nn_thunk_t *thunk);

/* Read the form of a PENDING or BLACKHOLE thunk (NN_PENDING_*). */
uint8_t nn_thunk_pending_form(const nn_thunk_t *thunk);

/* Cell `i` of a PENDING application, the function's at 0.  A thunk of
 * another state or form, or `i` past its cells, aborts (NN_ASSERT). */
nn_thunk_t *nn_thunk_apply_cell(const nn_thunk_t *thunk, uint32_t i);

/* Allocate pre-COMPUTED thunks with inline scalar values. */
nn_thunk_t *nn_thunk_new_computed_int(int64_t value);
nn_thunk_t *nn_thunk_new_computed_float(double value);
nn_thunk_t *nn_thunk_new_computed_primop(uint32_t primop);

/* Allocate pre-COMPUTED thunks pointing at C objects. */
nn_thunk_t *nn_thunk_new_computed_str(void *str);
nn_thunk_t *nn_thunk_new_computed_path(void *str);
nn_thunk_t *nn_thunk_new_computed_list(void *list);
nn_thunk_t *nn_thunk_new_computed_attrs(void *attrset);
nn_thunk_t *nn_thunk_new_computed_ctxstr(void *ctxstr);
nn_thunk_t *nn_thunk_new_computed_lambda(void *lambda);
nn_thunk_t *nn_thunk_new_computed_primop_app(void *app);

/* --- Shared constants --- */

/* The COMPUTED null, true and false cells and the empty list's, as
 * upstream shares one vNull, vTrue, vFalse and vEmptyList per EvalState.  They are file-scope statics, not
 * arena memory, so each has one address in every init .. destroy window
 * and outside all of them: a constant built from one before
 * nn_thunk_init, or kept across nn_thunk_destroy, still reads correctly.
 * Every state transition refuses a static cell, so nothing writes
 * them.  nn_thunk_bool answers the true cell for any nonzero value. */
nn_thunk_t *nn_thunk_null(void);
nn_thunk_t *nn_thunk_bool(uint8_t value);
nn_thunk_t *nn_thunk_empty_list(void);

/* The builtins the static cells can name: one more than the highest
 * index nn_thunk_primop answers for. */
#define NN_PRIMOP_CELLS 256u

/* The COMPUTED cell of the builtin at `primop`, as upstream binds one
 * value per primop (EvalState::addPrimOp at 2.24.9): a static, like the
 * null and Boolean cells, so the builtin bound in every environment is
 * the one cell, valid in every init .. destroy window and outside all of
 * them.  NULL for an index from NN_PRIMOP_CELLS on.  A cell is filled the
 * first time it is asked for, with values that never change after, so
 * nothing reads one in another state. */
nn_thunk_t *nn_thunk_primop(uint32_t primop);

/* Nonzero for a static cell: the null, true, false and empty list cells
 * and the builtins' cells, which no arena holds. */
int nn_thunk_is_static(const nn_thunk_t *thunk);

/* --- State queries --- */

/* Read the current state (NN_THUNK_PENDING/COMPUTED/BLACKHOLE/FAILED). */
uint8_t nn_thunk_state(const nn_thunk_t *thunk);

/* Read the payload pointer.  For a COMPUTED thunk of a C object (val_tag
 * 4-9 and 11) it is that object, for the reader to cast to the type its
 * tag names; for a PENDING or BLACKHOLE one, its env or its application's
 * cells, or NULL for a cell with nothing to run (NN_PENDING_NONE); for a
 * FAILED one, its failure (nn_failure_t *). */
void *nn_thunk_payload(const nn_thunk_t *thunk);

/* Read the value tag (valid when state == COMPUTED). */
uint8_t nn_thunk_value_tag(const nn_thunk_t *thunk);

/* Read inline values from a COMPUTED thunk: a scalar or a builtin's
 * index. */
int64_t  nn_thunk_get_int(const nn_thunk_t *thunk);
double   nn_thunk_get_float(const nn_thunk_t *thunk);
uint8_t  nn_thunk_get_bool(const nn_thunk_t *thunk);
uint32_t nn_thunk_get_primop(const nn_thunk_t *thunk);

/* --- State transitions --- */

/* Transition a code thunk PENDING -> BLACKHOLE (its code is being run).
 * Payload remains unchanged (caller reads it before this call).  An
 * application is never marked, as upstream's forceValue marks no app
 * value (eval-inline.hh at 2.24.9 and 2.36.0).
 * Returns 1 on success, 0 if the thunk is not PENDING or not code. */
int nn_thunk_mark_blackhole(nn_thunk_t *thunk);

/* Transition BLACKHOLE -> PENDING (a force was interrupted, or ended in
 * what is no failure of the evaluation, which no value keeps).
 * Form, payload and bc_idx are preserved, so the thunk is re-forceable,
 * as upstream puts a thunk back when its force is interrupted
 * (handleEvalExceptionForThunk in eval.cc from 2.34.0).  A thunk an inner
 * force left FAILED while this force ran (nn_thunk_mark_reentered) goes
 * back to PENDING too, taking back its form, payload and bc_idx from the
 * failure, as upstream's force puts back a thunk of the env and
 * expression it saved, over the failed value.
 * Returns 1 on success, 0 if thunk is neither, or has nothing to run
 * (NN_PENDING_NONE), as no force made it BLACKHOLE. */
int nn_thunk_mark_pending(nn_thunk_t *thunk);

/* Transition a BLACKHOLE thunk a force found forcing again while the
 * thunk's own force runs to FAILED, keeping `failure`, the infinite
 * recursion that force raises, an nn_failure_t * that is not NULL and
 * names no cell yet (asserted), as upstream's force of a black hole
 * makes the value failed (handleEvalExceptionForThunk with no env, in
 * eval.cc from 2.34.0): a later force while the thunk's own force runs
 * raises the failure again.  The failure takes the thunk as the cell it
 * was found forcing again, and what the thunk ran, its form, bc_idx and
 * payload, until the thunk's own force ends: back in the thunk if that
 * force puts it back to work (nn_thunk_mark_pending), dropped if it
 * fails or stores a value (nn_thunk_mark_failed, nn_thunk_set_computed_*).
 * Returns 1 on success, 0 with neither changed if the thunk is not
 * BLACKHOLE or has nothing to run (NN_PENDING_NONE), as no force made it
 * BLACKHOLE. */
int nn_thunk_mark_reentered(nn_thunk_t *thunk, void *failure);

/* Transition a thunk whose force failed to FAILED, keeping `failure`, an
 * nn_failure_t * that is not NULL (asserted), as upstream's forceValue
 * makes a value whose force threw a failed one, a thunk and an app value
 * alike (handleEvalExceptionForThunk and handleEvalExceptionForApp in
 * eval.cc from 2.34.0).  The thunk is BLACKHOLE, as its force made it; or
 * PENDING, as a force that marks nothing leaves it; or FAILED already, as
 * a force that re-entered it left it, whose failure this one replaces, as
 * upstream's mkFailed writes over the value.  What the thunk ran is
 * dropped, from the thunk or from the failure a re-entry left it
 * (nn_thunk_mark_reentered): the env pages own it, so there is nothing to
 * hand back or free.  Returns 1 on success, 0 with the thunk unchanged if
 * it is COMPUTED, or BLACKHOLE with nothing to run (NN_PENDING_NONE), as
 * no force made it so. */
int nn_thunk_mark_failed(nn_thunk_t *thunk, void *failure);

/* Make a PENDING application of a function to two arguments in turn
 * apply `inner`, the cell holding the value the function gave for the
 * first, to the second, as upstream's outer app value applies its inner
 * one once that holds a value (prim_mapAttrs and prim_zipAttrsWith at
 * 2.24.9 and 2.36.0): its cells become a new array of two in the env
 * pages, `inner` and its last cell, and its form NN_PENDING_APPLY1.  One
 * a force that re-entered it made so already takes `inner` in place of
 * the cell it applies, as upstream's inner app value takes each value
 * written into it.  The new array is a pointer stored into a cell that
 * may be older than the force making it, which a census of regions
 * records, as a setter's store is.  Returns 1, 0 with the thunk unchanged
 * if it is no PENDING application, or -1 with the thunk unchanged when
 * the array cannot be allocated.  `inner` is not NULL (asserted). */
int nn_thunk_set_inner_applied(nn_thunk_t *thunk, nn_thunk_t *inner);

/* A new array of two in the env pages, `inner` and the last of `cells`,
 * the cells of an application of form `form` (NN_PENDING_APPLY1 or
 * NN_PENDING_APPLY2): the cells of the application of the value the
 * function gave for the first argument to the second, as
 * nn_thunk_set_inner_applied makes them.  NULL when the array cannot be
 * allocated.  The form, `cells` and `inner` are asserted. */
void **nn_thunk_inner_applied_cells(uint8_t form, void *const *cells, nn_thunk_t *inner);

/* Set a non-COMPUTED thunk to COMPUTED, the setter naming the value
 * kind: an inline scalar, a builtin's index, or a C object.  Accepts PENDING or BLACKHOLE state (skips
 * blackhole for direct memoization, and fills a cell made BLACKHOLE by
 * nn_thunk_new_blackhole), and FAILED, as upstream writes a value over
 * whatever the value was.  The payload is overwritten: it is an env or an
 * application's cells, which the env pages own, or a failure, which its
 * tracker owns, so there is nothing to hand back or free; a failure a
 * re-entry left the thunk drops what the thunk ran
 * (nn_thunk_mark_reentered).  Returns 1, or 0 with the thunk unchanged if
 * it is already COMPUTED. */
int nn_thunk_set_computed_int(nn_thunk_t *thunk, int64_t value);
int nn_thunk_set_computed_float(nn_thunk_t *thunk, double value);
int nn_thunk_set_computed_bool(nn_thunk_t *thunk, uint8_t value);
int nn_thunk_set_computed_null(nn_thunk_t *thunk);
int nn_thunk_set_computed_str(nn_thunk_t *thunk, void *str);
int nn_thunk_set_computed_path(nn_thunk_t *thunk, void *str);
int nn_thunk_set_computed_list(nn_thunk_t *thunk, void *list);
int nn_thunk_set_computed_attrs(nn_thunk_t *thunk, void *attrset);
int nn_thunk_set_computed_ctxstr(nn_thunk_t *thunk, void *ctxstr);
int nn_thunk_set_computed_lambda(nn_thunk_t *thunk, void *lambda);
int nn_thunk_set_computed_primop(nn_thunk_t *thunk, uint32_t primop);
int nn_thunk_set_computed_primop_app(nn_thunk_t *thunk, void *app);

/* Replace the value of a COMPUTED cell with the value the COMPUTED cell
 * `value` holds: an application's store over the value a force that
 * re-entered the application stored first, as upstream's callFunction
 * writes an app value's result over whatever it holds by then
 * (forceValue in eval-inline.hh at 2.36.0).  A store of an object is
 * recorded for regions, as a setter's is.  Returns 1, or 0 with the cell
 * unchanged if it is not COMPUTED, is a static cell, or `value` is not
 * COMPUTED. */
int nn_thunk_replace_computed(nn_thunk_t *thunk, const nn_thunk_t *value);

/* Replace the value of a COMPUTED cell with `failure`, an nn_failure_t *
 * that is not NULL (asserted), leaving the cell FAILED: an application's
 * force that fails after a force that re-entered the application stored
 * a value first, as upstream's handleEvalExceptionForApp makes the app
 * value failed whatever it holds by then (eval.cc from 2.34.0).  The
 * store is recorded for regions, as nn_thunk_mark_failed's is.  Returns
 * 1, or 0 with the cell unchanged if it is not COMPUTED or is a static
 * cell. */
int nn_thunk_replace_failed(nn_thunk_t *thunk, void *failure);

/* Put an application back to work: PENDING with `form`, NN_PENDING_APPLY1
 * or NN_PENDING_APPLY2, and `cells`, the application's cells (both
 * asserted).  The force of an application holds that work until it ends,
 * as it found it or as it has kept the value its function gave for the
 * first of two arguments (nn_thunk_inner_applied_cells), and puts it back
 * when it is interrupted, or ends in what is no failure of the
 * evaluation, which no value keeps, over whatever is in the cell then:
 * the failure or the value a force that re-entered the application left,
 * or the work such a force kept, as upstream's force of an app value
 * makes the app it saved the value's recovery, its inner app value as
 * that force left it (handleEvalExceptionForApp in eval.cc from 2.34.0).
 * The store is recorded for regions, as nn_thunk_set_inner_applied's is.
 * Returns 1, or 0 with the cell unchanged if it is BLACKHOLE, which no
 * application is, or a static cell. */
int nn_thunk_restore_application(nn_thunk_t *thunk, uint8_t form, void *cells);

/* --- Census (nn_stats.h) --- */

/* The arena's blocks, oldest first: for each of the first `max`, its
 * first slot and one past the last slot it has ever handed out go to
 * `slots` and `counts`.
 * Returns the number of blocks, which may exceed `max`; 0 outside the
 * init .. destroy window. */
uint32_t nn_thunk_blocks(nn_thunk_t **slots, uint32_t *counts, uint32_t max);

/* Bytes the arena holds from the allocator: every block, header and
 * unused slots included. */
uint64_t nn_thunk_reserved_bytes(void);

/* The cells the arena has handed out since nn_thunk_init. */
uint64_t nn_thunk_cells_allocated(void);

/* Where the next cell comes from in the block cells are bumped from, in
 * bytes from its first slot (nn_region.h). */
uint64_t nn_thunk_cursor(void);

#endif /* NN_THUNK_H */
