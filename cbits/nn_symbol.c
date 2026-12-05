/*
 * nn_symbol.c - Interned string symbol table.
 *
 * Implementation: open-addressed hash table with linear probing.
 * String data is stored in a contiguous arena (bulk allocation,
 * no per-string malloc/free).  Symbols are 1-indexed uint32_t
 * values; 0 is the invalid sentinel.
 *
 * The table doubles before its load reaches 75%.  Deletion is not
 * supported - symbols live for the entire evaluation lifetime.
 */

#include "nn_symbol.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* --- Configuration --- */

#define NN_SYMBOL_INITIAL_CAPACITY   4096u
#define NN_SYMBOL_LOAD_PERCENT         75
#define NN_SYMBOL_ARENA_INITIAL  (256 * 1024)  /* 256 KB */

/* The slot table starts at twice the entries, and its mask needs a power
 * of two.  C99-compatible compile-time check: */
typedef char nn_symbol_capacity_check_[
    ((NN_SYMBOL_INITIAL_CAPACITY & (NN_SYMBOL_INITIAL_CAPACITY - 1)) == 0) ? 1 : -1];

/* --- Internal types --- */

/* Per-symbol metadata stored in a flat array indexed by symbol ID.  The
 * hash lives in the symbol's slot, where a probe compares it. */
typedef struct {
    uint32_t offset;    /* byte offset into string arena */
    uint32_t len;       /* byte length of the string */
} nn_symbol_entry_t;

/* Hash table slot: maps hash -> symbol ID.  Empty slots have id == 0. */
typedef struct {
    uint32_t hash;
    uint32_t id;        /* 1-based symbol ID, 0 = empty */
} nn_slot_t;

/* Global symbol table state. */
static struct {
    /* Symbol metadata array (1-indexed; index 0 unused). */
    nn_symbol_entry_t *entries;
    uint32_t           count;       /* number of interned symbols */
    uint32_t           entries_cap; /* allocated entry slots */

    /* Hash table (open addressing, linear probing). */
    nn_slot_t         *slots;
    uint32_t           slots_cap;   /* always a power of two */
    uint32_t           slots_mask;  /* slots_cap - 1 */

    /* Contiguous string arena. */
    char              *arena;
    size_t             arena_used;  /* never above NN_SYMBOL_ARENA_LIMIT */
    size_t             arena_cap;
} g_sym;

/* --- FNV-1a hash --- */

static uint32_t fnv1a(const char *data, size_t len)
{
    uint32_t h = 2166136261u;
    size_t i;
    for (i = 0; i < len; i++) {
        h ^= (uint8_t)data[i];
        h *= 16777619u;
    }
    return h;
}

/* --- Growth --- */

/* Each reserve step returns 0, or -1 when the table cannot grow, and
 * changes no symbol, so nn_symbol_intern can refuse after any of them. */

/* Room for `needed` more arena bytes; the caller has kept the total
 * within NN_SYMBOL_ARENA_LIMIT, which fits size_t on every 64-bit
 * target. */
static int arena_reserve(size_t needed)
{
    size_t want = g_sym.arena_used + needed;
    size_t new_cap = g_sym.arena_cap;
    if (want <= new_cap) return 0;

    while (new_cap < want) {
        new_cap = new_cap > SIZE_MAX / 2 ? want : new_cap * 2;
    }
    char *grown = (char *)realloc(g_sym.arena, new_cap);
    if (!grown) return -1;
    g_sym.arena = grown;
    g_sym.arena_cap = new_cap;
    return 0;
}

/* Room for one more entry.  Entries are 1-indexed, so count + 1 must
 * stay below the capacity. */
static int entries_reserve(void)
{
    if (g_sym.count + 1 < g_sym.entries_cap) return 0;
    if (g_sym.entries_cap > UINT32_MAX / 2) return -1;

    uint32_t new_cap = g_sym.entries_cap * 2;
    nn_symbol_entry_t *grown = (nn_symbol_entry_t *)realloc(
        g_sym.entries, (size_t)new_cap * sizeof(nn_symbol_entry_t));
    if (!grown) return -1;
    g_sym.entries = grown;
    g_sym.entries_cap = new_cap;
    return 0;
}

/* Rebuild the hash table at double capacity.  The slot capacity is a
 * uint32_t power of two, so it stops at 2^31; with the load kept under
 * NN_SYMBOL_LOAD_PERCENT that bounds the symbol count well below
 * UINT32_MAX, which is why no separate ID ceiling is checked. */
static int slots_grow(void)
{
    if (g_sym.slots_cap > UINT32_MAX / 2) return -1;

    uint32_t new_cap = g_sym.slots_cap * 2;
    uint32_t new_mask = new_cap - 1;
    nn_slot_t *new_slots = (nn_slot_t *)calloc((size_t)new_cap, sizeof(nn_slot_t));
    if (!new_slots) return -1;

    uint32_t i;
    for (i = 0; i < g_sym.slots_cap; i++) {
        if (g_sym.slots[i].id == 0) continue;
        uint32_t idx = g_sym.slots[i].hash & new_mask;
        while (new_slots[idx].id != 0) {
            idx = (idx + 1) & new_mask;
        }
        new_slots[idx] = g_sym.slots[i];
    }

    free(g_sym.slots);
    g_sym.slots = new_slots;
    g_sym.slots_cap = new_cap;
    g_sym.slots_mask = new_mask;
    return 0;
}

/* --- Probe --- */

/* The id the table holds the string under, or 0, with the slot the
 * probe stopped at: the string's, or the empty one an insert takes. */
static uint32_t probe(const char *str, size_t len, uint32_t hash, uint32_t *slot)
{
    uint32_t idx = hash & g_sym.slots_mask;
    for (;;) {
        uint32_t id = g_sym.slots[idx].id;
        if (id == 0) break;  /* empty slot: not found */

        if (g_sym.slots[idx].hash == hash) {
            nn_symbol_entry_t *e = &g_sym.entries[id];
            if (e->len == len &&
                memcmp(g_sym.arena + e->offset, str, len) == 0) {
                *slot = idx;
                return id;
            }
        }
        idx = (idx + 1) & g_sym.slots_mask;
    }
    *slot = idx;
    return 0;
}

/* --- Public API --- */

void nn_symbol_init(void)
{
    /* Entry 0 is unused, so the entries hold one symbol fewer than their
     * capacity before entries_reserve grows the array. */
    g_sym.entries_cap = NN_SYMBOL_INITIAL_CAPACITY;
    g_sym.entries = (nn_symbol_entry_t *)calloc(
        (size_t)g_sym.entries_cap, sizeof(nn_symbol_entry_t));
    if (!g_sym.entries) { fprintf(stderr, "nn_symbol_init: entries alloc failed\n"); abort(); }
    g_sym.count = 0;

    /* Hash table at 2x entries for low load factor. */
    g_sym.slots_cap = NN_SYMBOL_INITIAL_CAPACITY * 2;
    g_sym.slots_mask = g_sym.slots_cap - 1;
    g_sym.slots = (nn_slot_t *)calloc(
        (size_t)g_sym.slots_cap, sizeof(nn_slot_t));
    if (!g_sym.slots) { fprintf(stderr, "nn_symbol_init: slots alloc failed\n"); abort(); }

    /* String arena. */
    g_sym.arena_cap = NN_SYMBOL_ARENA_INITIAL;
    g_sym.arena = (char *)malloc(g_sym.arena_cap);
    if (!g_sym.arena) { fprintf(stderr, "nn_symbol_init: arena alloc failed\n"); abort(); }
    g_sym.arena_used = 0;
}

int nn_symbol_live(void)
{
    return g_sym.slots != NULL;
}

void nn_symbol_destroy(void)
{
    free(g_sym.entries);
    free(g_sym.slots);
    free(g_sym.arena);
    memset(&g_sym, 0, sizeof(g_sym));
}

nn_symbol_t nn_symbol_intern(const char *str, size_t len)
{
    /* No table before nn_symbol_init or after nn_symbol_destroy: the
     * probe below would dereference a NULL slot array.  The invalid
     * sentinel is the one value the Haskell boundary refuses to wrap. */
    if (!g_sym.slots) return NN_SYMBOL_INVALID;

    /* A length past uint32_t can be neither stored nor already present;
     * truncated into the entry it would read back as a shorter string.
     * Refused here, before a byte of str is read. */
    if ((uint64_t)len > UINT32_MAX) return NN_SYMBOL_INVALID;

    /* (NULL, 0) is the empty string (nn_symbol.h), and memcpy/memcmp
     * require valid pointers even for a zero length, so an empty string
     * is read from a literal instead.  Empty symbols are reachable from
     * evaluated input ({ "" = 1; }), so this is a case to handle, not an
     * invariant to assert. */
    if (len == 0) {
        str = "";
    }
    uint32_t hash = fnv1a(str, len);
    uint32_t idx;
    uint32_t found = probe(str, len, hash, &idx);
    if (found != 0) return (nn_symbol_t)found;

    /* Not found - insert.  Everything the insert needs is reserved before
     * any of it is committed, so a refusal leaves the table as it was.
     * The slot table grows ahead of the insert that would reach the load
     * limit, which keeps an empty slot for every later probe to stop at. */
    if ((uint64_t)len >= NN_SYMBOL_ARENA_LIMIT - (uint64_t)g_sym.arena_used)
        return NN_SYMBOL_INVALID;
    if (arena_reserve(len + 1) != 0) return NN_SYMBOL_INVALID;
    if (entries_reserve() != 0) return NN_SYMBOL_INVALID;
    if ((uint64_t)(g_sym.count + 1) * 100 >= (uint64_t)g_sym.slots_cap * NN_SYMBOL_LOAD_PERCENT) {
        if (slots_grow() != 0) return NN_SYMBOL_INVALID;
        idx = hash & g_sym.slots_mask;
        while (g_sym.slots[idx].id != 0) {
            idx = (idx + 1) & g_sym.slots_mask;
        }
    }

    g_sym.count++;
    uint32_t new_id = g_sym.count;  /* 1-based */
    uint32_t offset = (uint32_t)g_sym.arena_used;

    memcpy(g_sym.arena + offset, str, len);
    g_sym.arena[offset + len] = '\0';
    g_sym.arena_used += len + 1;

    g_sym.entries[new_id].offset = offset;
    g_sym.entries[new_id].len = (uint32_t)len;

    g_sym.slots[idx].hash = hash;
    g_sym.slots[idx].id = new_id;

    return (nn_symbol_t)new_id;
}

nn_symbol_t nn_symbol_find(const char *str, size_t len)
{
    uint32_t idx;
    /* No table outside the init .. destroy window, which is said apart
     * from a string the table does not hold, and a length past uint32_t
     * is held by none, as nn_symbol_intern refuses it. */
    if (!g_sym.slots) return NN_SYMBOL_NO_TABLE;
    if ((uint64_t)len > UINT32_MAX) return NN_SYMBOL_INVALID;
    if (len == 0) {
        str = "";
    }
    return (nn_symbol_t)probe(str, len, fnv1a(str, len), &idx);
}

const char *nn_symbol_text(nn_symbol_t sym)
{
    if (sym == NN_SYMBOL_INVALID || sym > g_sym.count) return NULL;
    return g_sym.arena + g_sym.entries[sym].offset;
}

size_t nn_symbol_len(nn_symbol_t sym)
{
    if (sym == NN_SYMBOL_INVALID || sym > g_sym.count) return 0;
    return (size_t)g_sym.entries[sym].len;
}

uint32_t nn_symbol_count(void)
{
    return g_sym.count;
}

/* --- Census --- */

void nn_symbol_footprint(uint64_t *text, uint64_t *reserved)
{
    *text = g_sym.arena_used;
    *reserved = g_sym.arena_cap
              + (uint64_t)g_sym.entries_cap * sizeof(nn_symbol_entry_t)
              + (uint64_t)g_sym.slots_cap * sizeof(nn_slot_t);
}
