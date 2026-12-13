/*
 * out-of-heap.c - What nova-nix says when its heap reaches the cap that
 * GHCRTS=-M<size> sets.  GHC's runtime calls OutOfHeapHook as the program
 * ends for want of heap, and its own hook advises relinking with -rtsopts
 * and using +RTS -M<size>, which nova-nix does not take: it is linked with
 * -rtsopts=ignore, so +RTS on its command line is an argument like any
 * other, and its runtime reads its options from GHCRTS alone.  A hook the
 * executable defines replaces the runtime's, as GHC's User's Guide says
 * (Hooks to change RTS behaviour, runtime_control.rst at 9.14.1).  This
 * says what the runtime's hook says (rts/hooks/OutOfHeap.c), with advice
 * nova-nix's runtime takes.
 */

#include "Rts.h"

void OutOfHeapHook(W_ request_size, W_ heap_size);

/* Both sizes are in bytes.  The runtime reports an overflow with no
 * request size, and with a heap size of 0 where no cap is set. */
void OutOfHeapHook(W_ request_size, W_ heap_size)
{
    (void)request_size;
    if (heap_size > 0) {
        errorBelch("Heap exhausted;");
        errorBelch("Current maximum heap size is %" FMT_Word " bytes (%" FMT_Word " MB).",
                   heap_size, heap_size / (1024 * 1024));
        errorBelch("Use `GHCRTS=-M<size>' to increase it.");
    } else {
        errorBelch("Out of memory\n");
    }
}
