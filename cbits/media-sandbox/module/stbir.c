#include <limits.h>
#define STBIR_ASSERT(x)
#define STB_IMAGE_RESIZE_IMPLEMENTATION
#include "stb_image_resize2.h"
#include "guest.h"

#if !defined(STBIR_WASM) || !defined(STBIR_SIMD)
#error "stb_image_resize2 is built without its WebAssembly SIMD path"
#endif

void resize_whole_rows(int whole)
{
  stbir_l2_cache_size_override = whole ? INT_MAX : 0;
}
