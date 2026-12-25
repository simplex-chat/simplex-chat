#include <math.h>
#include <stdlib.h>
#include <string.h>
#include "guest.h"
#include "profiles.h"
#include "skcms.h"

#define TRANSFORM_PIXELS (1u << 20)
#define LINEAR_BITS 14
#define LINEAR_ONE (1 << LINEAR_BITS)
#define CHECKED_PIXELS 65536

static struct {
  skcms_ICCProfile source;
  uint8_t *parsed;
  skcms_ICCProfile target;
  const skcms_ICCProfile *destination;
  skcms_PixelFormat format;
  skcms_AlphaFormat alpha;
  size_t bytes;
  int tabled;
  int greyed;
  int32_t linear[3][256];
  int32_t matrix[3][3];
  uint8_t encoded[LINEAR_ONE + 1];
  uint8_t grey[3][256];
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
  case LAYOUT_CMYK8:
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

  if (colour.source.data_color_space == skcms_Signature_Gray && layout != LAYOUT_CMYK8) {
    *size = sizeof(srgb_grey_profile);
    return srgb_grey_profile;
  }
  if (colour.source.data_color_space != (layout == LAYOUT_CMYK8 ? skcms_Signature_CMYK : skcms_Signature_RGB) || layout == LAYOUT_Y8 ||
      !skcms_Parse(srgb_profile, sizeof(srgb_profile), &srgb))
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

void colour_close(void)
{
  free(colour.parsed);
  colour.parsed = NULL;
}

void colour_free_copy(Image *image)
{
  if (image->icc == image->icc_copy) {
    image->icc = NULL;
    image->icc_size = 0;
  }
  free(image->icc_copy);
  image->icc_copy = NULL;
}

static uint8_t *parsed_source(const uint8_t *icc, size_t icc_size)
{
  uint8_t *source;

  colour_close();
  if (!(source = calloc(icc_size + 2, 1)))
    return NULL;
  memcpy(source, icc, icc_size);
  if (skcms_Parse(source, icc_size + 2, &colour.source))
    return source;
  free(source);
  return NULL;
}

static int parametric(const skcms_Curve *curve)
{
  return curve->table_entries == 0 && skcms_TransferFunction_getType(&curve->parametric) == skcms_TFType_sRGBish;
}

static int same_curve(const skcms_Curve *a, const skcms_Curve *b)
{
  return !memcmp(&a->parametric, &b->parametric, sizeof(a->parametric));
}

static int identity_curve(const skcms_Curve *curve)
{
  const skcms_TransferFunction *f = &curve->parametric;

  return f->g == 1 && f->a == 1 && f->b == 0 && f->c == 0 && f->d == 0 && f->e == 0 && f->f == 0;
}

static int tabled(void)
{
  static const skcms_Matrix3x3 identity = {{{1, 0, 0}, {0, 1, 0}, {0, 0, 1}}};
  const skcms_ICCProfile *source = &colour.source, *target = &colour.target;
  skcms_TransferFunction inverse;
  skcms_Matrix3x3 from_target, matrix;
  float level, value;
  int r, c, i;

  if ((colour.format != skcms_PixelFormat_RGB_888 && colour.format != skcms_PixelFormat_RGBA_8888) || colour.alpha == skcms_AlphaFormat_PremulAsEncoded ||
      source->data_color_space != skcms_Signature_RGB || target->data_color_space != skcms_Signature_RGB || source->has_A2B || source->has_CICP ||
      source->has_HAGC || target->has_B2A || target->has_CICP || !source->has_trc || !source->has_toXYZD50 || !target->has_trc || !target->has_toXYZD50 ||
      !parametric(&source->trc[0]) || !parametric(&source->trc[1]) || !parametric(&source->trc[2]) || !parametric(&target->trc[0]) ||
      !same_curve(&target->trc[0], &target->trc[1]) || !same_curve(&target->trc[0], &target->trc[2]) ||
      !skcms_TransferFunction_invert(&target->trc[0].parametric, &inverse) || !skcms_Matrix3x3_invert(&target->toXYZD50, &from_target))
    return 0;
  matrix = memcmp(&target->toXYZD50, &source->toXYZD50, sizeof(skcms_Matrix3x3)) ? skcms_Matrix3x3_concat(&from_target, &source->toXYZD50) : identity;
  for (r = 0; r < 3; r++)
    for (c = 0; c < 3; c++) {
      if (!(fabsf(matrix.vals[r][c]) < 2))
        return 0;
      colour.matrix[r][c] = (int32_t)lrintf(matrix.vals[r][c] * LINEAR_ONE);
    }
  for (c = 0; c < 3; c++)
    for (i = 0; i < 256; i++) {
      level = (float)i * (1 / 255.0f);
      value = identity_curve(&source->trc[c]) ? level : skcms_TransferFunction_eval(&source->trc[c].parametric, level);
      if (!(value > -0.001f && value < 1.001f))
        return 0;
      colour.linear[c][i] = (int32_t)lrintf(fminf(fmaxf(value, 0), 1) * LINEAR_ONE);
    }
  for (i = 0; i <= LINEAR_ONE; i++) {
    value = skcms_TransferFunction_eval(&inverse, (float)i / LINEAR_ONE) * 255 + 0.5f;
    colour.encoded[i] = !(value > 0) ? 0 : value >= 255 ? 255 : (uint8_t)value;
  }
  return 1;
}

static int diagonal(const skcms_Matrix3x3 *m)
{
  return m->vals[0][1] == 0 && m->vals[0][2] == 0 && m->vals[1][0] == 0 && m->vals[1][2] == 0 && m->vals[2][0] == 0 && m->vals[2][1] == 0;
}

static int greyed(void)
{
  const skcms_ICCProfile *source = &colour.source, *target = &colour.target;
  const size_t channels = colour.bytes == 1 ? 1 : 3;
  uint8_t ramp[256 * 4];
  size_t i, c;

  if (source->data_color_space != skcms_Signature_Gray || colour.alpha == skcms_AlphaFormat_PremulAsEncoded ||
      (colour.format != skcms_PixelFormat_G_8 && colour.format != skcms_PixelFormat_RGB_888 && colour.format != skcms_PixelFormat_RGBA_8888) ||
      (colour.format != skcms_PixelFormat_G_8 && (source->has_A2B || source->has_CICP || target->has_B2A || target->has_CICP ||
                                                  !diagonal(&source->toXYZD50) || !diagonal(&target->toXYZD50))))
    return 0;
  for (i = 0; i < 256; i++)
    for (c = 0; c < colour.bytes; c++)
      ramp[i * colour.bytes + c] = c < 3 ? (uint8_t)i : 255;
  if (!skcms_Transform(ramp, colour.format, colour.alpha, &colour.source, ramp, colour.format, colour.alpha, &colour.target, 256))
    return 0;
  for (i = 0; i < 256; i++)
    for (c = 0; c < channels; c++)
      colour.grey[c][i] = ramp[i * colour.bytes + c];
  return 1;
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
  colour.tabled = tabled();
  colour.greyed = !colour.tabled && greyed();
  colour.parsed = source;
  colour_free_copy(image);
  image->icc = target;
  image->icc_size = size;
  return 1;
}

static uint8_t encode(int32_t linear)
{
  const int32_t index = (linear + (1 << (LINEAR_BITS - 1))) >> LINEAR_BITS;

  return colour.encoded[index < 0 ? 0 : index > LINEAR_ONE ? LINEAR_ONE : index];
}

static void apply_tables(uint8_t *pixels, size_t count)
{
  const int32_t (*m)[3] = colour.matrix;
  const int opaque = colour.bytes == 4 && colour.alpha == skcms_AlphaFormat_Opaque;
  uint8_t *p = pixels;
  int32_t r, g, b;
  size_t i;

  for (i = 0; i < count; i++, p += colour.bytes) {
    r = colour.linear[0][p[0]];
    g = colour.linear[1][p[1]];
    b = colour.linear[2][p[2]];
    p[0] = encode(m[0][0] * r + m[0][1] * g + m[0][2] * b);
    p[1] = encode(m[1][0] * r + m[1][1] * g + m[1][2] * b);
    p[2] = encode(m[2][0] * r + m[2][1] * g + m[2][2] * b);
    if (opaque)
      p[3] = 255;
  }
}

static void apply_grey(uint8_t *pixels, size_t count)
{
  const int opaque = colour.bytes == 4 && colour.alpha == skcms_AlphaFormat_Opaque;
  uint8_t *p = pixels;
  size_t i;

  if (colour.bytes == 1) {
    for (i = 0; i < count; i++)
      p[i] = colour.grey[0][p[i]];
    return;
  }
  for (i = 0; i < count; i++, p += colour.bytes) {
    p[0] = colour.grey[0][p[0]];
    p[1] = colour.grey[1][p[1]];
    p[2] = colour.grey[2][p[2]];
    if (opaque)
      p[3] = 255;
  }
}

void colour_apply(uint8_t *pixels, size_t count)
{
  size_t done, n;

  if (colour.tabled) {
    apply_tables(pixels, count);
    return;
  }
  if (colour.greyed) {
    apply_grey(pixels, count);
    return;
  }
  for (done = 0; done < count; done += n) {
    n = count - done < TRANSFORM_PIXELS ? count - done : TRANSFORM_PIXELS;
    skcms_Transform(pixels + done * colour.bytes, colour.format, colour.alpha, &colour.source, pixels + done * colour.bytes, colour.format, colour.alpha,
                    &colour.target, n);
  }
}

void colour_convert(Image *image, size_t count)
{
  if (colour_prepare(image, image->layout)) {
    colour_apply(image->pixels, count);
    if (image->layout == LAYOUT_CMYK8)
      image->layout = LAYOUT_RGBX8;
  } else if (image->layout == LAYOUT_CMYK8) {
    colour_free_copy(image);
  }
}

uint32_t colour_table_error(void)
{
  uint8_t *tabled = malloc(CHECKED_PIXELS * 4), *transformed = malloc(CHECKED_PIXELS * 4);
  uint32_t error = 0, red, i;
  int difference;

  if (!colour.tabled || colour.bytes != 4 || !tabled || !transformed) {
    free(tabled);
    free(transformed);
    return UINT32_MAX;
  }
  for (red = 0; red < 256; red++) {
    for (i = 0; i < CHECKED_PIXELS; i++) {
      tabled[4 * i] = (uint8_t)red;
      tabled[4 * i + 1] = (uint8_t)(i >> 8);
      tabled[4 * i + 2] = (uint8_t)i;
      tabled[4 * i + 3] = 255;
    }
    memcpy(transformed, tabled, CHECKED_PIXELS * 4);
    apply_tables(tabled, CHECKED_PIXELS);
    skcms_Transform(transformed, colour.format, colour.alpha, &colour.source, transformed, colour.format, colour.alpha, &colour.target, CHECKED_PIXELS);
    for (i = 0; i < CHECKED_PIXELS * 4; i++) {
      difference = abs(tabled[i] - transformed[i]);
      error = (uint32_t)difference > error ? (uint32_t)difference : error;
    }
  }
  free(tabled);
  free(transformed);
  return error;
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
  if (source && (target = float_target(&size)))
    colour.parsed = source;
  else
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
