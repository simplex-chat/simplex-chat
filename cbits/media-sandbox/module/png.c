#include <stdlib.h>
#include <string.h>
#include "guest.h"
#include "png_rows.h"

#define MAX_PROFILE_SIZE 8000000

static const char *spng_error(int rc)
{
  return rc == SPNG_EUSER_WIDTH || rc == SPNG_EUSER_HEIGHT ? guest_too_large : guest_message(spng_strerror(rc));
}

typedef struct {
  uint64_t offset, size;
} Stream;

static int read_stream(spng_ctx *ctx, void *user, void *destination, size_t length)
{
  Stream *stream = user;

  (void)ctx;
  if (stream->offset >= stream->size || length > stream->size - stream->offset)
    return SPNG_IO_EOF;
  input_read(stream->offset, destination, (uint32_t)length);
  stream->offset += length;
  return 0;
}

static const char *open_decoder(Stream *stream, spng_ctx **ctx, struct spng_ihdr *ihdr)
{
  int rc;

  if (!(*ctx = spng_ctx_new(0)))
    return "out of memory";
  if ((rc = spng_set_png_stream(*ctx, read_stream, stream)) || (rc = spng_set_image_limits(*ctx, SANDBOX_MAX_SIDE, SANDBOX_MAX_SIDE)) ||
      (rc = spng_set_chunk_limits(*ctx, 64 * 1048576, 64 * 1048576)) || (rc = spng_get_ihdr(*ctx, ihdr)))
    return spng_error(rc);
  return NULL;
}

const char *png_header(size_t size, uint32_t *width, uint32_t *height, DecodeMemory *memory)
{
  Stream stream = {0, size};
  spng_ctx *ctx;
  struct spng_ihdr ihdr;
  const char *error = open_decoder(&stream, &ctx, &ihdr);

  if (!error) {
    *width = ihdr.width;
    *height = ihdr.height;
    memory->held = ihdr.interlace_method ? (uint64_t)ihdr.width * ihdr.height * 4 : 0;
    memory->layout = LAYOUT_RGBA8;
  }
  spng_ctx_free(ctx);
  return error;
}

static void read_icc_profile(const struct spng_iccp *iccp, Image *image)
{
  uint8_t *profile;

  if (!iccp->profile || iccp->profile_len > MAX_PROFILE_SIZE || !(profile = malloc(iccp->profile_len)))
    return;
  memcpy(profile, iccp->profile, iccp->profile_len);
  image->icc = profile;
  image->icc_size = iccp->profile_len;
}

static const char *read_colour(spng_ctx *ctx, const struct spng_ihdr *ihdr, int four_channels, Image *image, struct spng_iccp *iccp)
{
  struct spng_trns trns;
  int rc = spng_get_trns(ctx, &trns), alpha;

  if (rc && rc != SPNG_ECHUNKAVAIL)
    return spng_error(rc);
  alpha = rc != SPNG_ECHUNKAVAIL || ihdr->color_type == SPNG_COLOR_TYPE_GRAYSCALE_ALPHA || ihdr->color_type == SPNG_COLOR_TYPE_TRUECOLOR_ALPHA;
  image->layout = alpha ? LAYOUT_RGBA8 : four_channels ? LAYOUT_RGBX8 : LAYOUT_RGB8;
  if ((rc = spng_get_iccp(ctx, iccp)) && rc != SPNG_ECHUNKAVAIL)
    return spng_error(rc);
  return NULL;
}

const char *png_colour(size_t size, Image *image)
{
  Stream stream = {0, size};
  spng_ctx *ctx;
  struct spng_ihdr ihdr;
  struct spng_iccp iccp = {0};
  const char *error = open_decoder(&stream, &ctx, &ihdr);

  if (!error && !(error = read_colour(ctx, &ihdr, 1, image, &iccp))) {
    read_icc_profile(&iccp, image);
    colour_prepare(image, image->layout);
  }
  spng_ctx_free(ctx);
  return error;
}

typedef struct {
  uint32_t width;
  uint32_t layout;
  int converted;
} Strip;

static void emit_strip(void *context, unsigned char *rows, uint32_t count)
{
  const Strip *strip = context;

  if (strip->converted)
    colour_apply(rows, (size_t)strip->width * count);
  still_rows(rows, count, strip->layout);
}

const char *png_decode(size_t size, uint32_t width, uint32_t height, int four_channels, Image *image, int streamed)
{
  Stream stream = {0, size};
  spng_ctx *ctx;
  struct spng_ihdr ihdr;
  struct spng_iccp iccp = {0};
  Strip strip = {width, 0, 0};
  int rc;
  size_t channels;
  const char *error = open_decoder(&stream, &ctx, &ihdr);

  if (!error && (width < 1 || width > ihdr.width || height < 1 || height > ihdr.height))
    error = "invalid decode options";
  if (!error)
    error = read_colour(ctx, &ihdr, four_channels, image, &iccp);
  channels = image->layout == LAYOUT_RGB8 ? 3 : 4;
  if (!error && streamed) {
    read_icc_profile(&iccp, image);
    strip.layout = image->layout;
    strip.converted = colour_prepare(image, image->layout);
  }
  if (!error && !(image->pixels = malloc((size_t)width * (streamed ? STRIP_ROWS : height) * channels)))
    error = "image is too large";
  if (!error && ((rc = png_scaled_rows(ctx, channels == 3 ? SPNG_FMT_RGB8 : SPNG_FMT_RGBA8, image->pixels, width, height, streamed ? emit_strip : NULL,
                                       &strip)) ||
                 ((rc = spng_decode_chunks(ctx)) && rc != SPNG_IO_EOF)))
    error = spng_error(rc);
  if (!error && !streamed)
    read_icc_profile(&iccp, image);
  spng_ctx_free(ctx);
  if (!error && !streamed)
    colour_convert(image, (size_t)width * height);
  return error;
}
