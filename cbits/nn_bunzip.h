/* Decoding one bzip2 stream a call at a time, as libarchive's zip reader
 * decodes an entry that bzip2 compresses: each call decodes the input it
 * is given into the output buffer it is given and says how much of each
 * it used, so the caller knows where the stream ends among the bytes that
 * hold it.  The decoder is libbz2's, as bzip2-clib builds it, started with
 * the arguments libarchive's zip reader passes. */
#ifndef NN_BUNZIP_H
#define NN_BUNZIP_H

#include <bzlib.h>

/* A decoder ready for a stream's first byte, or NULL when it cannot be
 * made, with *status set to libbz2's status for the start, BZ_MEM_ERROR
 * when the decoder's own memory cannot be had. */
bz_stream *nn_bunzip_new(int *status);

/* Release a decoder, whatever state it is in. */
void nn_bunzip_free(bz_stream *stream);

/* Decode input_len bytes of input into at most output_len bytes of
 * output, setting how many of each the call used, and return libbz2's
 * status: BZ_OK while the stream goes on, BZ_STREAM_END once it has
 * ended, and an error otherwise. */
int nn_bunzip_call(bz_stream *stream, char *input, unsigned int input_len,
                   char *output, unsigned int output_len,
                   unsigned int *consumed, unsigned int *produced);

#endif
