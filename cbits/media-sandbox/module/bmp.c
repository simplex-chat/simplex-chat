#include <stdlib.h>
#include "guest.h"

#define WUFFS_IMPLEMENTATION
#define WUFFS_CONFIG__MODULES
#define WUFFS_CONFIG__MODULE__BMP
#include "wuffs/release/c/wuffs-v0.3.c"

static const char *open_bmp(const uint8_t *data, size_t size, wuffs_bmp__decoder *decoder, wuffs_base__io_buffer *source, uint32_t *width,
                            uint32_t *height)
{
  wuffs_base__image_config image;
  wuffs_base__status status = wuffs_bmp__decoder__initialize(decoder, sizeof(*decoder), WUFFS_VERSION, 0);

  if (status.repr)
    return wuffs_base__status__message(&status);
  *source = wuffs_base__ptr_u8__reader((uint8_t *)data, size, true);
  status = wuffs_bmp__decoder__decode_image_config(decoder, &image, source);
  if (wuffs_base__status__is_error(&status))
    return wuffs_base__status__message(&status);
  if (status.repr)
    return "bmp: unsupported BMP file";
  *width = wuffs_base__pixel_config__width(&image.pixcfg);
  *height = wuffs_base__pixel_config__height(&image.pixcfg);
  if (*width == 0 || *height == 0)
    return "no image in BMP";
  if (*width > SANDBOX_MAX_SIDE || *height > SANDBOX_MAX_SIDE)
    return "image side exceeds 16384";
  return NULL;
}

const char *bmp_header(const uint8_t *data, size_t size, uint32_t *width, uint32_t *height)
{
  wuffs_bmp__decoder decoder;
  wuffs_base__io_buffer source;

  return open_bmp(data, size, &decoder, &source, width, height);
}

const char *bmp_pixels(const uint8_t *data, size_t size, uint8_t **pixels, uint32_t *width, uint32_t *height)
{
  wuffs_bmp__decoder decoder;
  wuffs_base__io_buffer source;
  wuffs_base__pixel_config config;
  wuffs_base__pixel_buffer buffer;
  wuffs_base__status status;
  size_t bytes;
  const char *error = open_bmp(data, size, &decoder, &source, width, height);

  if (error)
    return error;
  bytes = (size_t)*width * *height * 4;
  if (!(*pixels = malloc(bytes)))
    return "image is too large";
  wuffs_base__pixel_config__set(&config, WUFFS_BASE__PIXEL_FORMAT__RGBA_NONPREMUL, WUFFS_BASE__PIXEL_SUBSAMPLING__NONE, *width, *height);
  status = wuffs_base__pixel_buffer__set_from_slice(&buffer, &config, wuffs_base__make_slice_u8(*pixels, bytes));
  if (!status.repr)
    status = wuffs_bmp__decoder__decode_frame(&decoder, &buffer, &source, WUFFS_BASE__PIXEL_BLEND__SRC, wuffs_base__empty_slice_u8(), NULL);
  return wuffs_base__status__message(&status);
}
