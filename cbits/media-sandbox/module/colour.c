#include <stdlib.h>
#include <string.h>
#include "guest.h"
#include "profiles.h"
#include "skcms.h"

#define TRANSFORM_PIXELS (1u << 20)

static struct {
  skcms_ICCProfile source;
  skcms_ICCProfile target;
  const skcms_ICCProfile *destination;
  skcms_PixelFormat format;
  skcms_AlphaFormat alpha;
  size_t bytes;
} colour;

static int pixel_format(uint32_t layout)
{
  switch (layout) {
  case LAYOUT_Y8:
    colour.format = skcms_PixelFormat_G_8;
    colour.alpha = skcms_AlphaFormat_Opaque;
    colour.bytes = 1;
    return 1;
  case LAYOUT_RGB8:
    colour.format = skcms_PixelFormat_RGB_888;
    colour.alpha = skcms_AlphaFormat_Opaque;
    colour.bytes = 3;
    return 1;
  case LAYOUT_RGBX8:
    colour.format = skcms_PixelFormat_RGBA_8888;
    colour.alpha = skcms_AlphaFormat_Opaque;
    colour.bytes = 4;
    return 1;
  case LAYOUT_RGBA8:
    colour.format = skcms_PixelFormat_RGBA_8888;
    colour.alpha = skcms_AlphaFormat_Unpremul;
    colour.bytes = 4;
    return 1;
  case LAYOUT_RGBA8_PREMULTIPLIED:
    colour.format = skcms_PixelFormat_RGBA_8888;
    colour.alpha = skcms_AlphaFormat_PremulAsEncoded;
    colour.bytes = 4;
    return 1;
  default:
    return 0;
  }
}

static int wider_than_srgb(const skcms_ICCProfile *srgb)
{
  static const uint8_t corners[] = {255, 0, 0, 0, 255, 0, 0, 0, 255, 0, 255, 255, 255, 0, 255, 255, 255, 0};
  float converted[sizeof(corners)];
  size_t i;

  if (!skcms_Transform(corners, skcms_PixelFormat_RGB_888, skcms_AlphaFormat_Opaque, &colour.source, converted, skcms_PixelFormat_RGB_fff,
                       skcms_AlphaFormat_Opaque, srgb, sizeof(corners) / 3))
    return 0;
  for (i = 0; i < sizeof(corners); i++)
    if (converted[i] < -0.5f / 255 || converted[i] > 1 + 0.5f / 255)
      return 1;
  return 0;
}

static const uint8_t *target_profile(uint32_t layout, size_t *size)
{
  skcms_ICCProfile srgb;

  if (colour.source.data_color_space == skcms_Signature_Gray) {
    *size = sizeof(srgb_grey_profile);
    return srgb_grey_profile;
  }
  if (colour.source.data_color_space != skcms_Signature_RGB || layout == LAYOUT_Y8 || !skcms_Parse(srgb_profile, sizeof(srgb_profile), &srgb))
    return NULL;
  if (wider_than_srgb(&srgb)) {
    *size = sizeof(display_p3_profile);
    return display_p3_profile;
  }
  *size = sizeof(srgb_profile);
  return srgb_profile;
}

const uint8_t *colour_display_p3(size_t *size)
{
  *size = sizeof(display_p3_profile);
  return display_p3_profile;
}

static uint8_t *parsed_source(const uint8_t *icc, size_t icc_size)
{
  uint8_t *source = calloc(icc_size + 2, 1);

  if (!source)
    return NULL;
  memcpy(source, icc, icc_size);
  if (skcms_Parse(source, icc_size + 2, &colour.source))
    return source;
  free(source);
  return NULL;
}

int colour_prepare(Image *image, uint32_t layout)
{
  uint8_t pixel[4] = {0}, *source;
  const uint8_t *target;
  size_t size;

  if (!image->icc || !pixel_format(layout) || !(source = parsed_source(image->icc, image->icc_size)))
    return 0;
  if (!(target = target_profile(layout, &size)) || !skcms_Parse(target, size, &colour.target) ||
      skcms_ApproximatelyEqualProfiles(&colour.source, &colour.target) ||
      !skcms_Transform(pixel, colour.format, colour.alpha, &colour.source, pixel, colour.format, colour.alpha, &colour.target, 1)) {
    free(source);
    return 0;
  }
  image->icc = target;
  image->icc_size = size;
  return 1;
}

void colour_apply(uint8_t *pixels, size_t count)
{
  size_t done, n;

  for (done = 0; done < count; done += n) {
    n = count - done < TRANSFORM_PIXELS ? count - done : TRANSFORM_PIXELS;
    skcms_Transform(pixels + done * colour.bytes, colour.format, colour.alpha, &colour.source, pixels + done * colour.bytes, colour.format, colour.alpha,
                    &colour.target, n);
  }
}

void colour_convert(Image *image, size_t count)
{
  if (colour_prepare(image, image->layout))
    colour_apply(image->pixels, count);
}

static const uint8_t *float_target(size_t *size)
{
  static const float pixel[4] = {0};
  uint8_t rgba[4];
  const uint8_t *target = target_profile(LAYOUT_RGBA8, size);

  if (!target || !skcms_Parse(target, *size, &colour.target))
    return NULL;
  colour.destination = skcms_ApproximatelyEqualProfiles(&colour.source, &colour.target) ? &colour.source : &colour.target;
  return skcms_Transform(pixel, colour.format, colour.alpha, &colour.source, rgba, skcms_PixelFormat_RGBA_8888, skcms_AlphaFormat_Unpremul,
                         colour.destination, 1)
             ? target
             : NULL;
}

int colour_prepare_floats(Image *image, const uint8_t *icc, size_t icc_size, int half, int alpha, int premultiplied)
{
  uint8_t *source = icc ? parsed_source(icc, icc_size) : NULL;
  const uint8_t *target = NULL;
  size_t size;

  colour.format = half    ? (alpha ? skcms_PixelFormat_RGBA_hhhh : skcms_PixelFormat_RGB_hhh)
                  : alpha ? skcms_PixelFormat_RGBA_ffff
                          : skcms_PixelFormat_RGB_fff;
  colour.alpha = !alpha ? skcms_AlphaFormat_Opaque : premultiplied ? skcms_AlphaFormat_PremulAsEncoded : skcms_AlphaFormat_Unpremul;
  if (source && !(target = float_target(&size)))
    free(source);
  if (!target && (!skcms_Parse(srgb_profile, sizeof(srgb_profile), &colour.source) || !(target = float_target(&size))))
    return 0;
  image->icc = target;
  image->icc_size = size;
  return 1;
}

void colour_apply_floats(const void *floats, uint8_t *rgba, size_t count)
{
  skcms_Transform(floats, colour.format, colour.alpha, &colour.source, rgba, skcms_PixelFormat_RGBA_8888, skcms_AlphaFormat_Unpremul, colour.destination,
                  count);
}
