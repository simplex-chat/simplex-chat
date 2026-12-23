#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "guest.h"
#include "src/webp/decode.h"
#include "src/webp/demux.h"

#define MAX_SCALE_DOWN 256
#define FRAME_ROWS 32

static const char *status_error(VP8StatusCode status)
{
  char text[32];

  switch (status) {
  case VP8_STATUS_OUT_OF_MEMORY:
    return "out of memory";
  case VP8_STATUS_INVALID_PARAM:
    return "invalid parameter";
  case VP8_STATUS_BITSTREAM_ERROR:
    return "bitstream error";
  case VP8_STATUS_UNSUPPORTED_FEATURE:
    return "unsupported feature";
  case VP8_STATUS_USER_ABORT:
    return "output aborted";
  case VP8_STATUS_NOT_ENOUGH_DATA:
    return "not enough data";
  default:
    snprintf(text, sizeof(text), "decoding status %d", (int)status);
    return guest_message(text);
  }
}

static const char *open_demuxer(const uint8_t *data, size_t size, WebPDemuxState *state, WebPDemuxer **demux, uint32_t *width, uint32_t *height)
{
  WebPData input = {data, size};

  if (!(*demux = state ? WebPDemuxPartial(&input, state) : WebPDemux(&input)) || (state && *state < WEBP_DEMUX_PARSED_HEADER))
    return "invalid WebP container";
  *width = WebPDemuxGetI(*demux, WEBP_FF_CANVAS_WIDTH);
  *height = WebPDemuxGetI(*demux, WEBP_FF_CANVAS_HEIGHT);
  if (*width > SANDBOX_MAX_SIDE || *height > SANDBOX_MAX_SIDE)
    return guest_too_large;
  return NULL;
}

static uint64_t held_bytes(const WebPDemuxer *demux, uint32_t width, uint32_t height)
{
  WebPIterator iter;
  WebPBitstreamFeatures features;
  int bytes = 4;

  if (WebPDemuxGetFrame(demux, 1, &iter)) {
    if (WebPGetFeatures(iter.fragment.bytes, iter.fragment.size, &features) == VP8_STATUS_OK && features.format == 1)
      bytes = features.has_alpha;
    WebPDemuxReleaseIterator(&iter);
  }
  return (uint64_t)width * height * bytes;
}

static void read_chunk(const WebPDemuxer *demux, const char *fourcc, const uint8_t **payload, size_t *size);

const char *webp_header(const uint8_t *data, size_t size, uint32_t *width, uint32_t *height, uint32_t *frames, uint32_t *loops, uint32_t *orientation,
                        DecodeMemory *memory)
{
  WebPDemuxer *demux;
  WebPDemuxState state;
  const uint8_t *exif = NULL;
  size_t exif_size = 0;
  const char *error = open_demuxer(data, size, &state, &demux, width, height);

  if (!error) {
    read_chunk(demux, "EXIF", &exif, &exif_size);
    if (!exif && state != WEBP_DEMUX_DONE && WebPDemuxGetI(demux, WEBP_FF_FORMAT_FLAGS) & EXIF_FLAG)
      error = "WebP orientation past the input";
  }
  if (!error) {
    *frames = WebPDemuxGetI(demux, WEBP_FF_FRAME_COUNT);
    if (*frames < 1)
      *frames = 1;
    *loops = WebPDemuxGetI(demux, WEBP_FF_FORMAT_FLAGS) & ANIMATION_FLAG ? WebPDemuxGetI(demux, WEBP_FF_LOOP_COUNT) : 1;
    *orientation = (uint32_t)exif_orientation(exif, exif_size);
    memory->held = held_bytes(demux, *width, *height);
    memory->layout = LAYOUT_RGBA8;
  }
  WebPDemuxDelete(demux);
  return error;
}

static void scaled_span(uint32_t side, uint32_t scaled_side, int offset, int size, int *start, int *length)
{
  *start = (int)((uint64_t)offset * scaled_side / side);
  *length = (int)(((uint64_t)(offset + size) * scaled_side + side - 1) / side) - *start;
}

static void read_chunk(const WebPDemuxer *demux, const char *fourcc, const uint8_t **payload, size_t *size)
{
  WebPChunkIterator chunk;

  if (WebPDemuxGetChunk(demux, fourcc, 1, &chunk)) {
    *payload = chunk.chunk.bytes;
    *size = chunk.chunk.size;
    WebPDemuxReleaseChunkIterator(&chunk);
  }
}

static const char *decode_frame(const WebPIterator *iter, uint32_t canvas_width, uint32_t canvas_height, uint32_t width, uint32_t height,
                                int animated, int four_channels, Image *image)
{
  WebPDecoderConfig config;
  VP8StatusCode status;
  size_t channels, stride, bytes, offset, i;
  int x, y, w, h, alpha;

  if (!WebPInitDecoderConfig(&config))
    return status_error(VP8_STATUS_INVALID_PARAM);
  if ((status = WebPGetFeatures(iter->fragment.bytes, iter->fragment.size, &config.input)) != VP8_STATUS_OK)
    return status_error(status);
  alpha = animated || config.input.has_alpha;
  channels = alpha || four_channels ? 4 : 3;
  image->layout = alpha ? LAYOUT_RGBA8 : four_channels ? LAYOUT_RGBX8 : LAYOUT_RGB8;
  scaled_span(canvas_width, width, iter->x_offset, config.input.width, &x, &w);
  scaled_span(canvas_height, height, iter->y_offset, config.input.height, &y, &h);
  stride = width * channels;
  bytes = stride * height;
  offset = (size_t)y * stride + (size_t)x * channels;
  if (!(image->pixels = calloc(bytes, 1)))
    return "image is too large";
  config.output.colorspace = channels == 4 ? MODE_RGBA : MODE_RGB;
  config.output.is_external_memory = 1;
  config.output.u.RGBA.rgba = image->pixels + offset;
  config.output.u.RGBA.stride = (int)stride;
  config.output.u.RGBA.size = bytes - offset;
  if (w != config.input.width || h != config.input.height) {
    config.options.use_scaling = 1;
    config.options.scaled_width = w;
    config.options.scaled_height = h;
  }
  if ((status = WebPDecode(iter->fragment.bytes, iter->fragment.size, &config)) != VP8_STATUS_OK)
    return status_error(status);
  if (image->layout == LAYOUT_RGBX8)
    for (i = 3; i < bytes; i += 4)
      image->pixels[i] = 255;
  return NULL;
}

const char *webp_colour(const uint8_t *data, size_t size, Image *image)
{
  WebPDemuxer *demux;
  WebPIterator iter;
  WebPBitstreamFeatures features;
  VP8StatusCode status;
  uint32_t canvas_width, canvas_height;
  const char *error = open_demuxer(data, size, NULL, &demux, &canvas_width, &canvas_height);

  if (!error && !WebPDemuxGetFrame(demux, 1, &iter))
    error = "invalid WebP container";
  if (!error) {
    status = WebPGetFeatures(iter.fragment.bytes, iter.fragment.size, &features);
    WebPDemuxReleaseIterator(&iter);
    if (status != VP8_STATUS_OK)
      error = status_error(status);
  }
  if (!error) {
    image->layout = (WebPDemuxGetI(demux, WEBP_FF_FORMAT_FLAGS) & ANIMATION_FLAG) || features.has_alpha ? LAYOUT_RGBA8 : LAYOUT_RGBX8;
    read_chunk(demux, "ICCP", &image->icc, &image->icc_size);
    colour_prepare(image, image->layout);
  }
  WebPDemuxDelete(demux);
  return error;
}

typedef struct {
  uint8_t *rows;
  uint32_t width;
  uint32_t x;
  uint32_t frame_width;
  uint32_t layout;
  int converted;
} Canvas;

static void canvas_rows(const Canvas *canvas, const uint8_t *decoded, uint32_t count)
{
  const size_t bytes = (size_t)canvas->width * count * 4;
  size_t i;

  memset(canvas->rows, 0, bytes);
  for (i = 0; decoded && i < count; i++)
    memcpy(canvas->rows + (i * canvas->width + canvas->x) * 4, decoded + i * canvas->frame_width * 4, (size_t)canvas->frame_width * 4);
  for (i = 3; canvas->layout == LAYOUT_RGBX8 && i < bytes; i += 4)
    canvas->rows[i] = 255;
  if (canvas->converted)
    colour_apply(canvas->rows, (size_t)canvas->width * count);
  still_rows(canvas->rows, count, canvas->layout);
}

static void blank_rows(const Canvas *canvas, uint32_t from, uint32_t to)
{
  uint32_t y, count;

  for (y = from; y < to; y += count) {
    count = to - y < FRAME_ROWS ? to - y : FRAME_ROWS;
    canvas_rows(canvas, NULL, count);
  }
}

static void frame_rows(void *opaque, const uint8_t *rows, int y, int count)
{
  (void)y;
  canvas_rows(opaque, rows, (uint32_t)count);
}

static const char *stream_frame(const WebPIterator *iter, uint32_t canvas_width, uint32_t canvas_height, uint32_t width, uint32_t height, int animated,
                                Image *image)
{
  WebPDecoderConfig config;
  VP8StatusCode status;
  Canvas canvas;
  uint8_t *rows;
  int x, y, w, h;

  if (!WebPInitDecoderConfig(&config))
    return status_error(VP8_STATUS_INVALID_PARAM);
  if ((status = WebPGetFeatures(iter->fragment.bytes, iter->fragment.size, &config.input)) != VP8_STATUS_OK)
    return status_error(status);
  image->layout = animated || config.input.has_alpha ? LAYOUT_RGBA8 : LAYOUT_RGBX8;
  scaled_span(canvas_width, width, iter->x_offset, config.input.width, &x, &w);
  scaled_span(canvas_height, height, iter->y_offset, config.input.height, &y, &h);
  canvas = (Canvas){malloc((size_t)width * FRAME_ROWS * 4), width, (uint32_t)x, (uint32_t)w, image->layout, colour_prepare(image, image->layout)};
  rows = malloc((size_t)w * FRAME_ROWS * 4);
  if (!canvas.rows || !rows) {
    free(rows);
    free(canvas.rows);
    return "image is too large";
  }
  config.output.colorspace = MODE_RGBA;
  config.output.is_external_memory = 1;
  config.output.u.RGBA.rgba = rows;
  config.output.u.RGBA.stride = w * 4;
  config.output.u.RGBA.size = (size_t)w * h * 4;
  if (w != config.input.width || h != config.input.height) {
    config.options.use_scaling = 1;
    config.options.scaled_width = w;
    config.options.scaled_height = h;
  }
  blank_rows(&canvas, 0, (uint32_t)y);
  status = WebPDecodeRows(iter->fragment.bytes, iter->fragment.size, &config, rows, frame_rows, &canvas);
  if (status == VP8_STATUS_OK)
    blank_rows(&canvas, (uint32_t)(y + h), height);
  free(rows);
  free(canvas.rows);
  return status == VP8_STATUS_OK ? NULL : status_error(status);
}

const char *webp_decode(const uint8_t *data, size_t size, uint32_t width, uint32_t height, int four_channels, Image *image, int streamed)
{
  WebPDemuxer *demux;
  WebPIterator iter;
  uint32_t canvas_width, canvas_height;
  int animated;
  const char *error = open_demuxer(data, size, NULL, &demux, &canvas_width, &canvas_height);

  if (!error && ((uint64_t)width * MAX_SCALE_DOWN < canvas_width || width > canvas_width || (uint64_t)height * MAX_SCALE_DOWN < canvas_height ||
                 height > canvas_height))
    error = "invalid decode options";
  if (!error) {
    animated = (WebPDemuxGetI(demux, WEBP_FF_FORMAT_FLAGS) & ANIMATION_FLAG) != 0;
    read_chunk(demux, "ICCP", &image->icc, &image->icc_size);
    if (!WebPDemuxGetFrame(demux, 1, &iter)) {
      error = "invalid WebP container";
    } else {
      error = streamed ? stream_frame(&iter, canvas_width, canvas_height, width, height, animated, image)
                       : decode_frame(&iter, canvas_width, canvas_height, width, height, animated, four_channels, image);
      WebPDemuxReleaseIterator(&iter);
    }
  }
  if (!error && !streamed)
    colour_convert(image, (size_t)width * height);
  WebPDemuxDelete(demux);
  return error;
}

typedef struct {
  WebPAnimDecoder *decoder;
  uint32_t timestamp;
} Animated;

static void rewind_animation(void *state)
{
  Animated *animated = state;

  WebPAnimDecoderReset(animated->decoder);
  animated->timestamp = 0;
}

static const char *next_frame(void *state, const uint8_t **canvas, uint32_t *duration)
{
  Animated *animated = state;
  uint8_t *pixels;
  int timestamp;

  if (!WebPAnimDecoderGetNext(animated->decoder, &pixels, &timestamp))
    return "invalid WebP frame";
  *duration = (uint32_t)timestamp - animated->timestamp;
  animated->timestamp = (uint32_t)timestamp;
  *canvas = pixels;
  return NULL;
}

static void close_animation(void *state)
{
  Animated *animated = state;

  WebPAnimDecoderDelete(animated->decoder);
  free(animated);
}

const char *webp_animation(const uint8_t *data, size_t size, Animation *animation, Image *metadata)
{
  WebPData input = {data, size};
  WebPAnimDecoderOptions options;
  WebPAnimInfo info;
  Animated *animated;

  if (!WebPAnimDecoderOptionsInit(&options))
    return status_error(VP8_STATUS_INVALID_PARAM);
  options.color_mode = MODE_rgbA;
  if (!(animated = calloc(1, sizeof(*animated))))
    return "image is too large";
  if (!(animated->decoder = WebPAnimDecoderNew(&input, &options)) || !WebPAnimDecoderGetInfo(animated->decoder, &info)) {
    close_animation(animated);
    return "invalid WebP container";
  }
  read_chunk(WebPAnimDecoderGetDemuxer(animated->decoder), "ICCP", &metadata->icc, &metadata->icc_size);
  animation->state = animated;
  animation->width = info.canvas_width;
  animation->height = info.canvas_height;
  animation->next = next_frame;
  animation->rewind = rewind_animation;
  animation->close = close_animation;
  return NULL;
}
