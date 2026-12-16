#include <stdlib.h>
#include <string.h>
#include "guest.h"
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
} frames;

typedef struct {
  WebPRescaler rescaler;
  rescaler_t *work;
} Scaler;

static const char *start_scaler(Scaler *scaler, uint32_t source_width, uint32_t source_height, uint8_t *destination, uint32_t width, uint32_t height)
{
  scaler->work = malloc((size_t)WebPRescalerWorkSize((int)source_width, (int)source_height, (int)width, (int)height, 4));
  if (!scaler->work ||
      !WebPRescalerInit(&scaler->rescaler, (int)source_width, (int)source_height, destination, (int)width, (int)height, (int)width * 4, 4, scaler->work))
    return "image is too large";
  return NULL;
}

static void scale_rows(Scaler *scaler, const uint8_t *rows, uint32_t count)
{
  const int stride = scaler->rescaler.src_width * 4;
  int y = 0;

  while (y < (int)count) {
    y += WebPRescalerImport(&scaler->rescaler, (int)count - y, rows + (size_t)y * stride, stride);
    WebPRescalerExport(&scaler->rescaler);
  }
}

static const char *scale_pixels(const uint8_t *source, uint32_t source_width, uint32_t source_height, uint8_t *destination, uint32_t width,
                                uint32_t height)
{
  Scaler scaler;
  const char *error = start_scaler(&scaler, source_width, source_height, destination, width, height);

  if (!error)
    scale_rows(&scaler, source, source_height);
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

static void premultiply(uint8_t *p, uint32_t layout, size_t count)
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

const char *tiff_decode(size_t size, uint32_t width, uint32_t height, int four_channels, Image *image)
{
  Tiff *tiff;
  Scaler scaler = {0};
  uint8_t *band = NULL, *rows;
  uint32_t canvas_width, canvas_height, band_height, y, count;
  const char *error = tiff_open(size, &tiff, &canvas_width, &canvas_height, &band_height, image);

  if (!error)
    error = check_size(width, height, canvas_width, canvas_height);
  if (!error && !(image->pixels = malloc((size_t)width * height * 4)))
    error = "image is too large";
  if (!error && (width != canvas_width || height != canvas_height)) {
    error = start_scaler(&scaler, canvas_width, canvas_height, image->pixels, width, height);
    if (!error && !(band = malloc((size_t)canvas_width * band_height * 4)))
      error = "image is too large";
  }
  for (y = 0; !error && y < canvas_height; y += count) {
    count = canvas_height - y < band_height ? canvas_height - y : band_height;
    rows = band ? band : image->pixels + (size_t)y * canvas_width * 4;
    if (!(error = tiff_rows(tiff, rows, y, count))) {
      premultiply(rows, image->layout, (size_t)canvas_width * count);
      if (band)
        scale_rows(&scaler, rows, count);
    }
  }
  free(band);
  free(scaler.work);
  if (!error)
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

const char *frames_still(Image *image, uint32_t decode_width, uint32_t decode_height, uint32_t width, uint32_t height, uint32_t orientation)
{
  const char *error;

  memset(&frames, 0, sizeof(frames));
  frames.width = width;
  frames.height = height;
  premultiply(image->pixels, image->layout, (size_t)decode_width * decode_height);
  if ((decode_width != width || decode_height != height) && (error = resize_premultiplied(&image->pixels, decode_width, decode_height, width, height)))
    return error;
  frames.pixels = image->pixels;
  image->pixels = NULL;
  if (orientation >= 2) {
    if (!(frames.oriented = orient(frames.pixels, &width, &height, 4, (int)orientation)))
      return "image is too large";
    free(frames.pixels);
    frames.pixels = NULL;
  }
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
