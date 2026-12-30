/*
 * nn_failure.c - The failure a value keeps for nova-nix.
 *
 * Each nn_failure_t is a malloc'd header, its message and each line a
 * block of its own, and the array of lines one that doubles as it fills.
 * Failures are tracked (nn_tracker.h) for bulk cleanup at evaluation
 * end.
 */

#include "nn_failure.h"
#include "nn_assert.h"
#include "nn_region.h"

#include <stdlib.h>
#include <string.h>

/* The first capacity of a failure's array of lines, which doubles from
 * there. */
#define NN_FAILURE_INITIAL_LINES 4u

/* Every failure allocated, for bulk cleanup.  The tracker keeps the
 * order failures were added in, so it is sorted by serial. */
static nn_tracker_t g_tracked;

/* The serials given so far.  It outlives every arena, so that a serial
 * kept from one session finds no failure of another. */
static uint64_t g_serials;

/* A copy of `len` bytes as a text, or NULL when it cannot be held. */
static nn_failure_text_t *
text_new(const char *bytes, size_t len)
{
    nn_failure_text_t *text;
    if (len > UINT32_MAX) return NULL;
    text = (nn_failure_text_t *)malloc(sizeof(nn_failure_text_t) + len);
    if (!text) return NULL;
    text->len = (uint32_t)len;
    if (len > 0) memcpy(text->bytes, bytes, len);
    return text;
}

static uint64_t
text_bytes(const nn_failure_text_t *text)
{
    return sizeof(nn_failure_text_t) + (uint64_t)text->len;
}

static void
failure_free(void *object)
{
    nn_failure_t *failure = (nn_failure_t *)object;
    uint32_t i;
    for (i = 0; i < failure->line_count; i++) free(failure->lines[i]);
    free(failure->lines);
    free(failure->message);
    free(failure);
}

/* --- Lifecycle --- */

nn_failure_t *
nn_failure_new(uint8_t kind, int32_t status, const char *message, size_t len)
{
    nn_failure_t *failure;
    NN_ASSERT(kind <= NN_FAILURE_IMPORT, "nn_failure_new: no failure has this kind");
    failure = (nn_failure_t *)calloc(1, sizeof(nn_failure_t));
    if (!failure) return NULL;
    failure->message = text_new(message, len);
    if (!failure->message || nn_tracker_add(&g_tracked, failure) != 0) {
        failure_free(failure);
        return NULL;
    }
    failure->serial = ++g_serials;
    failure->text_bytes = text_bytes(failure->message);
    failure->status = status;
    failure->kind = kind;
    if (nn_region_mode)
        nn_region_tracked(NN_REGION_FAILURE, failure, g_tracked.count - 1, nn_failure_bytes(failure));
    return failure;
}

int
nn_failure_add_line(nn_failure_t *failure, const char *line, size_t len)
{
    uint64_t before = nn_failure_bytes(failure);
    nn_failure_text_t *text;
    if (failure->line_count == failure->line_cap) {
        uint32_t cap;
        nn_failure_text_t **grown;
        if (failure->line_cap > UINT32_MAX / 2) return -1;
        cap = failure->line_cap ? failure->line_cap * 2 : NN_FAILURE_INITIAL_LINES;
        grown = (nn_failure_text_t **)realloc(failure->lines, (size_t)cap * sizeof(nn_failure_text_t *));
        if (!grown) return -1;
        failure->lines = grown;
        failure->line_cap = cap;
    }
    text = text_new(line, len);
    if (text) {
        failure->lines[failure->line_count++] = text;
        failure->text_bytes += text_bytes(text);
    }
    /* The array may have grown even where the line could not be made. */
    if (nn_region_mode) nn_region_tracked_grew(NN_REGION_FAILURE, failure, nn_failure_bytes(failure) - before);
    return text ? 0 : -1;
}

nn_failure_t *
nn_failure_find(uint64_t serial)
{
    uint32_t low = 0, high = g_tracked.count;
    while (low < high) {
        uint32_t mid = low + (high - low) / 2;
        nn_failure_t *failure = (nn_failure_t *)g_tracked.objects[mid];
        if (failure->serial == serial) return failure;
        if (failure->serial < serial)
            low = mid + 1;
        else
            high = mid;
    }
    return NULL;
}

void
nn_failure_set_reentered(nn_failure_t *failure, struct nn_thunk *cell)
{
    NN_ASSERT(cell != NULL, "nn_failure_set_reentered: no cell to name");
    NN_ASSERT(failure->reentered == NULL, "nn_failure_set_reentered: the failure names a cell already");
    failure->reentered = cell;
}

void
nn_failure_free_all(void)
{
    nn_tracker_free_all(&g_tracked, failure_free);
}

void
nn_failure_sweep(uint32_t from, nn_tracker_keep_t keep, void *ctx)
{
    nn_tracker_sweep(&g_tracked, from, keep, ctx, failure_free);
}

/* --- Accessors --- */

uint64_t
nn_failure_serial(const nn_failure_t *failure)
{
    return failure->serial;
}

uint8_t
nn_failure_kind(const nn_failure_t *failure)
{
    return failure->kind;
}

int32_t
nn_failure_status(const nn_failure_t *failure)
{
    return failure->status;
}

struct nn_thunk *
nn_failure_reentered(const nn_failure_t *failure)
{
    return failure->reentered;
}

const char *
nn_failure_message(const nn_failure_t *failure, uint32_t *len)
{
    *len = failure->message->len;
    return failure->message->bytes;
}

uint32_t
nn_failure_line_count(const nn_failure_t *failure)
{
    return failure->line_count;
}

const char *
nn_failure_line(const nn_failure_t *failure, uint32_t i, uint32_t *len)
{
    NN_ASSERT(i < failure->line_count, "nn_failure_line: index past the lines held");
    *len = failure->lines[i]->len;
    return failure->lines[i]->bytes;
}

/* --- Census --- */

const nn_tracker_t *
nn_failure_tracked(void)
{
    return &g_tracked;
}

uint64_t
nn_failure_bytes(const nn_failure_t *failure)
{
    return sizeof(*failure) + (uint64_t)failure->line_cap * sizeof(nn_failure_text_t *) + failure->text_bytes;
}
