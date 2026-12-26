#include "tiffconf.h"

#define HAVE_ASSERT_H 1
#define HAVE_FCNTL_H 1
#define HAVE_SYS_TYPES_H 1
#define SIZEOF_SIZE_T __SIZEOF_SIZE_T__
#define WORDS_BIGENDIAN 0

#if SIZEOF_SIZE_T == 8
#define TIFF_SSIZE_FORMAT PRId64
#else
#define TIFF_SSIZE_FORMAT PRId32
#endif

#define jpeg_CreateCompress unused_jpeg_CreateCompress
#define jpeg_finish_compress unused_jpeg_finish_compress
#define jpeg_set_colorspace unused_jpeg_set_colorspace
#define jpeg_set_defaults unused_jpeg_set_defaults
#define jpeg_set_quality unused_jpeg_set_quality
#define jpeg_start_compress unused_jpeg_start_compress
#define jpeg_suppress_tables unused_jpeg_suppress_tables
#define jpeg_write_raw_data unused_jpeg_write_raw_data
#define jpeg_write_scanlines unused_jpeg_write_scanlines
#define jpeg_write_tables unused_jpeg_write_tables
