#include <stdlib.h>
#include <string.h>
#include "guest.h"
#include "src/dsp/dsp.h"
#include "src/utils/rescaler_utils.h"

static struct {
  Animation animation;
  uint32_t width;
  uint32_t height;
  uint32_t length;
  uint32_t decodable;
  uint32_t shown;
  int converted;
  uint32_t orientation;
  uint8_t *pixels;
  uint8_t *oriented;
  uint32_t emitted;
  uint32_t pending;
} frames;

typedef struct {
  WebPRescaler rescaler;
  rescaler_t *work;
} Scaler;

static const char *start_scaler(Scaler *scaler, uint32_t source_width, uint32_t source_height, uint8_t *destination, uint32_t width, uint32_t height,
                                int streamed)
{
  scaler->work = malloc((size_t)WebPRescalerWorkSize((int)source_width, (int)source_height, (int)width, (int)height, 4));
  if (!scaler->work || !WebPRescalerInit(&scaler->rescaler, (int)source_width, (int)source_height, destination, (int)width, (int)height,
                                         streamed ? 0 : (int)width * 4, 4, scaler->work))
    return "image is too large";
  return NULL;
}

static void scale_rows(Scaler *scaler, const uint8_t *rows, uint32_t count, int streamed, int convert)
{
  const int stride = scaler->rescaler.src_width * 4;
  int y = 0;

  while (y < (int)count) {
    y += WebPRescalerImport(&scaler->rescaler, (int)count - y, rows + (size_t)y * stride, stride);
    while (WebPRescalerHasPendingOutput(&scaler->rescaler)) {
      WebPRescalerExportRow(&scaler->rescaler);
      if (convert)
        colour_apply(scaler->rescaler.dst, (size_t)scaler->rescaler.dst_width);
      if (streamed)
        still_rows(scaler->rescaler.dst, 1, LAYOUT_RGBA8_PREMULTIPLIED);
    }
  }
}

static const char *scale_pixels(const uint8_t *source, uint32_t source_width, uint32_t source_height, uint8_t *destination, uint32_t width,
                                uint32_t height)
{
  Scaler scaler;
  const char *error = start_scaler(&scaler, source_width, source_height, destination, width, height, 0);

  if (!error)
    scale_rows(&scaler, source, source_height, 0, 0);
  free(scaler.work);
  return error;
}

void unpremultiply(uint8_t *pixels, size_t count)
{
  size_t i;
  int c;

  for (i = 0; i < count; i++, pixels += 4)
    for (c = 0; c < 3; c++)
      pixels[c] = pixels[3] ? (uint8_t)(pixels[c] >= pixels[3] ? 255 : (pixels[c] * 255u + pixels[3] / 2u) / pixels[3]) : 0;
}

static void finish_premultiplied(Image *image, size_t count, int four_channels)
{
  if (four_channels) {
    image->layout = LAYOUT_RGBA8_PREMULTIPLIED;
  } else {
    unpremultiply(image->pixels, count);
    image->layout = LAYOUT_RGBA8;
  }
}

static const char *scale_canvas(Image *image, uint32_t canvas_width, uint32_t canvas_height, uint32_t width, uint32_t height, int four_channels)
{
  const char *error = NULL;

  if (width != canvas_width || height != canvas_height)
    error = scale_pixels(image->pixels, canvas_width, canvas_height, image->pixels, width, height);
  if (!error)
    finish_premultiplied(image, (size_t)width * height, four_channels);
  return error;
}

static const char *check_size(uint32_t width, uint32_t height, uint32_t canvas_width, uint32_t canvas_height)
{
  return width < 1 || width > canvas_width || height < 1 || height > canvas_height ? "invalid decode options" : NULL;
}

const char *gif_decode(const uint8_t *data, size_t size, uint32_t width, uint32_t height, int four_channels, Image *image)
{
  uint32_t canvas_width, canvas_height;
  const char *error = gif_first_frame(data, size, &image->pixels, &canvas_width, &canvas_height);

  if (!error)
    error = check_size(width, height, canvas_width, canvas_height);
  return error ? error : scale_canvas(image, canvas_width, canvas_height, width, height, four_channels);
}

void premultiply(uint8_t *p, uint32_t layout, size_t count)
{
  size_t i;

  switch (layout) {
  case LAYOUT_RGBA8:
    for (i = 0; i < count; i++, p += 4) {
      if (p[3] == 255)
        continue;
      p[0] = premultiplied(p[0], p[3]);
      p[1] = premultiplied(p[1], p[3]);
      p[2] = premultiplied(p[2], p[3]);
    }
    break;
  case LAYOUT_CMYK8:
    for (i = 0; i < count; i++, p += 4) {
      p[0] = cmyk_channel(p[0], p[3]);
      p[1] = cmyk_channel(p[1], p[3]);
      p[2] = cmyk_channel(p[2], p[3]);
      p[3] = 255;
    }
    break;
  }
}

const char *bmp_decode(const uint8_t *data, size_t size, uint32_t width, uint32_t height, int four_channels, Image *image)
{
  uint32_t canvas_width, canvas_height;
  const char *error = bmp_pixels(data, size, &image->pixels, &canvas_width, &canvas_height);

  image->layout = LAYOUT_RGBA8;
  if (!error)
    error = check_size(width, height, canvas_width, canvas_height);
  if (error || (width == canvas_width && height == canvas_height))
    return error;
  premultiply(image->pixels, image->layout, (size_t)canvas_width * canvas_height);
  return scale_canvas(image, canvas_width, canvas_height, width, height, four_channels);
}

const char *tiff_decode(size_t size, uint32_t width, uint32_t height, int four_channels, Image *image, int streamed)
{
  Tiff *tiff;
  Scaler scaler = {0};
  uint8_t *band = NULL, *rows;
  uint32_t canvas_width, canvas_height, band_height, y, count;
  int reduced, converted;
  const char *error = tiff_open(size, &tiff, &canvas_width, &canvas_height, &band_height, image);

  if (!error)
    error = check_size(width, height, canvas_width, canvas_height);
  reduced = !error && streamed && (width != canvas_width || height != canvas_height);
  converted = !error && tiff_prepare_colour(tiff, image, reduced ? LAYOUT_RGBA8_PREMULTIPLIED : image->layout);
  if (!error && !(image->pixels = malloc((size_t)width * (streamed ? 1 : height) * 4)))
    error = "image is too large";
  if (!error && (width != canvas_width || height != canvas_height))
    error = start_scaler(&scaler, canvas_width, canvas_height, image->pixels, width, height, streamed);
  if (!error && (scaler.work || streamed) && !(band = malloc((size_t)canvas_width * band_height * 4)))
    error = "image is too large";
  for (y = 0; !error && y < canvas_height; y += count) {
    count = canvas_height - y < band_height ? canvas_height - y : band_height;
    rows = band ? band : image->pixels + (size_t)y * canvas_width * 4;
    if (!(error = tiff_rows(tiff, rows, y, count))) {
      if (converted && !reduced)
        colour_apply(rows, (size_t)canvas_width * count);
      premultiply(rows, image->layout, (size_t)canvas_width * count);
      if (scaler.work)
        scale_rows(&scaler, rows, count, streamed, converted && reduced);
      else if (streamed)
        still_rows(rows, count, LAYOUT_RGBA8_PREMULTIPLIED);
    }
  }
  free(band);
  free(scaler.work);
  if (!error && !streamed)
    tiff_metadata(tiff, image);
  tiff_close(tiff);
  if (!error)
    finish_premultiplied(image, (size_t)width * height, four_channels);
  return error;
}

void frames_close(void)
{
  if (frames.animation.close)
    frames.animation.close(frames.animation.state);
  free(frames.pixels);
  free(frames.oriented);
  memset(&frames, 0, sizeof(frames));
}

static void emit(const uint8_t *rows, uint32_t count)
{
  emit_rows(rows, frames.emitted, count);
  frames.emitted += count;
}

void still_begin(uint32_t width, uint32_t height)
{
  frames_close();
  frames.width = width;
  frames.height = height;
}

void still_rows(uint8_t *rows, uint32_t count, uint32_t layout)
{
  premultiply(rows, layout, (size_t)frames.width * count);
  emit(rows, count);
}

static void emit_pending(void)
{
  if (frames.converted)
    colour_apply(frames.pixels, (size_t)frames.width * frames.pending);
  emit(frames.pixels, frames.pending);
}

uint8_t *still_row(void)
{
  if (frames.pending == STRIP_ROWS) {
    emit_pending();
    frames.pending = 0;
  }
  return frames.pixels + (size_t)frames.pending++ * frames.width * 4;
}

int still_reduced(uint32_t width, uint32_t height)
{
  return width != frames.width || height != frames.height;
}

const char *still_source(uint32_t width, uint32_t height, RowSource source, void *context, int converted)
{
  const uint8_t *rows;
  uint32_t y, count;
  const char *error;

  if (!still_reduced(width, height)) {
    for (y = 0; y < height; y += count) {
      rows = source(context, y, &count);
      emit(rows, count);
    }
    return NULL;
  }
  if (!(frames.pixels = malloc((size_t)frames.width * STRIP_ROWS * 4)))
    return "image is too large";
  frames.converted = converted;
  if ((error = resize_rows(width, height, frames.width, frames.height, LAYOUT_RGBA8_PREMULTIPLIED, NULL, source, context)))
    return error;
  emit_pending();
  return NULL;
}

const char *frames_animate(const uint8_t *data, size_t size, uint32_t format, uint32_t width, uint32_t height, uint32_t length, uint32_t orientation,
                           Image *metadata)
{
  const char *error;

  memset(&frames, 0, sizeof(frames));
  error = format == FORMAT_WEBP  ? webp_animation(data, size, &frames.animation, metadata)
          : format == FORMAT_GIF ? gif_animation(data, size, &frames.animation)
                                 : "invalid decode options";
  frames.width = width;
  frames.height = height;
  frames.length = frames.decodable = length;
  frames.orientation = orientation;
  frames.converted = !error && colour_prepare(metadata, LAYOUT_RGBA8_PREMULTIPLIED);
  if (!error && !(frames.pixels = malloc((size_t)width * height * 4))) {
    frames_close();
    error = "image is too large";
  }
  return error;
}

static void restart_frames(void)
{
  frames.animation.rewind(frames.animation.state);
  frames.shown = 0;
}

const char *frames_next(const uint8_t **pixels, uint32_t *duration)
{
  const uint8_t *canvas;
  const char *error;
  uint32_t width = frames.width, height = frames.height;

  *pixels = frames.oriented ? frames.oriented : frames.pixels;
  *duration = 0;
  if (!frames.animation.next)
    return NULL;
  if (frames.shown == frames.length)
    restart_frames();
  if (frames.shown < frames.decodable && (error = frames.animation.next(frames.animation.state, &canvas, duration))) {
    if (frames.shown == 0)
      return error;
    frames.decodable = frames.shown;
  }
  frames.shown++;
  if (frames.shown > frames.decodable)
    return NULL;
  if (frames.width == frames.animation.width && frames.height == frames.animation.height)
    memcpy(frames.pixels, canvas, (size_t)frames.width * frames.height * 4);
  else if ((error = scale_pixels(canvas, frames.animation.width, frames.animation.height, frames.pixels, frames.width, frames.height)))
    return error;
  if (frames.converted)
    colour_apply(frames.pixels, (size_t)frames.width * frames.height);
  if (frames.orientation >= 2) {
    free(frames.oriented);
    if (!(frames.oriented = orient(frames.pixels, &width, &height, 4, (int)frames.orientation)))
      return "image is too large";
    *pixels = frames.oriented;
  }
  return NULL;
}
