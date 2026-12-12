#include "nn_bunzip.h"

#include <stdlib.h>

/* libarchive's zip reader asks for no messages and for libbz2's
 * smaller, slower decoding, which gives the same bytes. */
#define NN_BUNZIP_VERBOSITY 0
#define NN_BUNZIP_SMALL 1

/* calloc, so the allocator hooks are NULL, which libbz2 reads as malloc
 * and free, and the state is NULL until the start makes one. */
bz_stream *nn_bunzip_new(int *status) {
  bz_stream *stream = (bz_stream *)calloc(1, sizeof(bz_stream));

  if (stream == NULL) {
    *status = BZ_MEM_ERROR;
    return NULL;
  }
  *status = BZ2_bzDecompressInit(stream, NN_BUNZIP_VERBOSITY, NN_BUNZIP_SMALL);
  if (*status != BZ_OK) {
    free(stream);
    return NULL;
  }
  return stream;
}

/* Ending a stream libbz2 has already ended is a harmless BZ_PARAM_ERROR,
 * so this is safe in every state. */
void nn_bunzip_free(bz_stream *stream) {
  if (stream != NULL) {
    (void)BZ2_bzDecompressEnd(stream);
    free(stream);
  }
}

int nn_bunzip_call(bz_stream *stream, char *input, unsigned int input_len,
                   char *output, unsigned int output_len,
                   unsigned int *consumed, unsigned int *produced) {
  int status;

  stream->next_in = input;
  stream->avail_in = input_len;
  stream->next_out = output;
  stream->avail_out = output_len;
  status = BZ2_bzDecompress(stream);
  *consumed = input_len - stream->avail_in;
  *produced = output_len - stream->avail_out;
  return status;
}
