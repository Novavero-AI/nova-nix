/*
 * nn_figures.h - Copying a census's figures into the buffer its reader's
 * caller sized.
 *
 * Each reader of a census (nn_stats.h, nn_region.h) writes the first `max`
 * of the figures it has and answers how many it has, so a caller whose
 * buffer is smaller than the layout, or is not given, is never written
 * past, and a caller that expects a count can tell that the layout moved.
 */

#ifndef NN_FIGURES_H
#define NN_FIGURES_H

#include <stdint.h>
#include <string.h>

/* The first `max` of `n` figures from `from` to `to`.  No copy for none:
 * memcpy takes no NULL, whatever the length. */
static inline void nn_copy_figures(uint64_t *to, const uint64_t *from, uint32_t n, uint32_t max)
{
    uint32_t k = max < n ? max : n;
    if (k > 0) memcpy(to, from, (size_t)k * sizeof(uint64_t));
}

#endif /* NN_FIGURES_H */
