#include <math.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "guest.h"
#include "tiffiop.h"
#include "jpeglib.h"
#include "zlib.h"

#define PHOTOMETRIC_LINEARRAW 34892

typedef struct {
  uint64_t size;
  uint64_t offset;
} Input;

typedef struct {
  uint16_t bits;
  uint16_t colours;
  uint16_t alpha;
  uint16_t channels;
  uint16_t planes;
  uint16_t chunk_samples;
} FloatLayout;

typedef struct {
  FloatLayout layout;
  int to_srgb;
  double matrix[3][3];
  double alpha_thresholds[255];
  double colour_thresholds[255];
} FloatConversion;

struct Tiff {
  Input input;
  TIFF *tif;
  uint32_t width;
  int scanlines;
  int floats;
  TIFFRGBAImage rgba;
  FloatConversion conversion;
  uint8_t *raw;
  uint8_t *samples;
  tmsize_t chunk_size;
  uint32_t chunk_width;
  void *profile;
  uint32_t profile_size;
  int converted;
};

static const int32_t srgb_colorants[3][3] = {{0x6FA2, 0x6299, 0x24A0}, {0x38F5, 0xB785, 0x0F84}, {0x0390, 0x18DA, 0xB6CF}};

static char reported[SANDBOX_MESSAGE_SIZE];

static void report(const char *module, const char *format, va_list arguments)
{
  char text[SANDBOX_MESSAGE_SIZE];

  if (reported[0])
    return;
  vsnprintf(text, sizeof(text), format, arguments);
  snprintf(reported, sizeof(reported), "%s: %s", module ? module : "tiff", text);
  guest_message(reported);
}

TIFFErrorHandler _TIFFwarningHandler = NULL;

TIFFErrorHandler _TIFFerrorHandler = report;

void *_TIFFmalloc(tmsize_t size)
{
  return size ? malloc((size_t)size) : NULL;
}

void *_TIFFcalloc(tmsize_t count, tmsize_t size)
{
  return count && size ? calloc((size_t)count, (size_t)size) : NULL;
}

void *_TIFFrealloc(void *pointer, tmsize_t size)
{
  return realloc(pointer, (size_t)size);
}

void _TIFFfree(void *pointer)
{
  free(pointer);
}

void _TIFFmemset(void *pointer, int value, tmsize_t size)
{
  memset(pointer, value, (size_t)size);
}

void _TIFFmemcpy(void *destination, const void *source, tmsize_t size)
{
  memcpy(destination, source, (size_t)size);
}

int _TIFFmemcmp(const void *a, const void *b, tmsize_t size)
{
  return memcmp(a, b, (size_t)size);
}

int TIFFFlush(TIFF *tif)
{
  (void)tif;
  __builtin_trap();
}

int TIFFFlushData1(TIFF *tif)
{
  (void)tif;
  __builtin_trap();
}

int TIFFSetupStrips(TIFF *tif)
{
  (void)tif;
  __builtin_trap();
}

int deflateInit_(z_streamp stream, int level, const char *version, int size)
{
  (void)stream;
  (void)level;
  (void)version;
  (void)size;
  __builtin_trap();
}

int deflate(z_streamp stream, int flush)
{
  (void)stream;
  (void)flush;
  __builtin_trap();
}

int deflateEnd(z_streamp stream)
{
  (void)stream;
  __builtin_trap();
}

int deflateReset(z_streamp stream)
{
  (void)stream;
  __builtin_trap();
}

int deflateParams(z_streamp stream, int level, int strategy)
{
  (void)stream;
  (void)level;
  (void)strategy;
  __builtin_trap();
}

void unused_jpeg_CreateCompress(j_compress_ptr cinfo, int version, size_t size)
{
  (void)cinfo;
  (void)version;
  (void)size;
  __builtin_trap();
}

void unused_jpeg_finish_compress(j_compress_ptr cinfo)
{
  (void)cinfo;
  __builtin_trap();
}

void unused_jpeg_set_colorspace(j_compress_ptr cinfo, J_COLOR_SPACE colorspace)
{
  (void)cinfo;
  (void)colorspace;
  __builtin_trap();
}

void unused_jpeg_set_defaults(j_compress_ptr cinfo)
{
  (void)cinfo;
  __builtin_trap();
}

void unused_jpeg_set_quality(j_compress_ptr cinfo, int quality, boolean baseline)
{
  (void)cinfo;
  (void)quality;
  (void)baseline;
  __builtin_trap();
}

void unused_jpeg_start_compress(j_compress_ptr cinfo, boolean tables)
{
  (void)cinfo;
  (void)tables;
  __builtin_trap();
}

void unused_jpeg_suppress_tables(j_compress_ptr cinfo, boolean suppress)
{
  (void)cinfo;
  (void)suppress;
  __builtin_trap();
}

JDIMENSION unused_jpeg_write_raw_data(j_compress_ptr cinfo, JSAMPIMAGE data, JDIMENSION lines)
{
  (void)cinfo;
  (void)data;
  (void)lines;
  __builtin_trap();
}

JDIMENSION unused_jpeg_write_scanlines(j_compress_ptr cinfo, JSAMPARRAY rows, JDIMENSION lines)
{
  (void)cinfo;
  (void)rows;
  (void)lines;
  __builtin_trap();
}

void unused_jpeg_write_tables(j_compress_ptr cinfo)
{
  (void)cinfo;
  __builtin_trap();
}

static tmsize_t read_input(thandle_t handle, void *buffer, tmsize_t size)
{
  Input *input = handle;
  uint64_t count = input->offset < input->size ? input->size - input->offset : 0;

  if (count > (uint64_t)size)
    count = (uint64_t)size;
  if (count)
    input_read(input->offset, buffer, (uint32_t)count);
  input->offset += count;
  return (tmsize_t)count;
}

static tmsize_t write_nothing(thandle_t handle, void *buffer, tmsize_t size)
{
  (void)handle;
  (void)buffer;
  (void)size;
  return 0;
}

static toff_t seek_input(thandle_t handle, toff_t offset, int whence)
{
  Input *input = handle;

  input->offset = whence == SEEK_END ? input->size + offset : whence == SEEK_CUR ? input->offset + offset : offset;
  return input->offset;
}

static int close_input(thandle_t handle)
{
  (void)handle;
  return 0;
}

static toff_t input_size(thandle_t handle)
{
  return ((Input *)handle)->size;
}

static uint64_t unsigned_at(const uint8_t *bytes, int n, int little_endian)
{
  uint64_t value = 0;
  int i;

  for (i = 0; i < n; i++)
    value = value << 8 | bytes[little_endian ? n - 1 - i : i];
  return value;
}

static void read_first_directory(uint64_t size, Image *image)
{
  uint8_t header[8], count[2], *exif;
  uint64_t directory, length;
  int little_endian;

  if (size < 8)
    return;
  input_read(0, header, sizeof(header));
  little_endian = header[0] == 'I';
  directory = unsigned_at(header + 4, 4, little_endian);
  if (directory < 8 || directory > size || size - directory < 2)
    return;
  input_read(directory, count, sizeof(count));
  length = 2 + 12 * unsigned_at(count, 2, little_endian);
  if (length + 4 > size - directory || !(exif = malloc(8 + length + 4)))
    return;
  memcpy(exif, header, 4);
  exif[4] = little_endian ? 8 : 0;
  exif[5] = exif[6] = 0;
  exif[7] = little_endian ? 0 : 8;
  input_read(directory, exif + 8, (uint32_t)length);
  memset(exif + 8 + length, 0, 4);
  image->exif = exif;
  image->exif_size = 8 + length + 4;
}

static const char *failure(void)
{
  return guest_message(reported[0] ? reported : "invalid TIFF");
}

static int has_float_samples(TIFF *tif)
{
  uint16_t format;

  TIFFGetFieldDefaulted(tif, TIFFTAG_SAMPLEFORMAT, &format);
  return format == SAMPLEFORMAT_IEEEFP;
}

static const char *float_layout(TIFF *tif, FloatLayout *layout)
{
  uint16_t compression, samples, planar, photometric, extras, *extra;

  TIFFGetFieldDefaulted(tif, TIFFTAG_COMPRESSION, &compression);
  TIFFGetFieldDefaulted(tif, TIFFTAG_BITSPERSAMPLE, &layout->bits);
  TIFFGetFieldDefaulted(tif, TIFFTAG_SAMPLESPERPIXEL, &samples);
  TIFFGetFieldDefaulted(tif, TIFFTAG_PLANARCONFIG, &planar);
  TIFFGetFieldDefaulted(tif, TIFFTAG_EXTRASAMPLES, &extras, &extra);
  if (!TIFFIsCODECConfigured(compression))
    return "Sorry, requested compression method is not configured";
  if (layout->bits != 16 && layout->bits != 32)
    return "unsupported floating-point sample size";
  layout->colours = !TIFFGetField(tif, TIFFTAG_PHOTOMETRIC, &photometric) ? 0 : photometric == PHOTOMETRIC_RGB ? 3 : photometric == PHOTOMETRIC_MINISBLACK ? 1 : 0;
  if (extras && (extra[0] == EXTRASAMPLE_ASSOCALPHA || extra[0] == EXTRASAMPLE_UNASSALPHA))
    layout->alpha = extra[0];
  else if ((extras && extra[0] == EXTRASAMPLE_UNSPECIFIED && samples > 3) || (!extras && samples == 4 && layout->colours == 3))
    layout->alpha = EXTRASAMPLE_ASSOCALPHA;
  else
    layout->alpha = 0;
  layout->channels = layout->colours + (layout->alpha ? 1 : 0);
  if (layout->colours == 0 || samples < layout->channels)
    return "unsupported floating-point photometric interpretation";
  layout->planes = planar == PLANARCONFIG_SEPARATE ? layout->channels : 1;
  layout->chunk_samples = planar == PLANARCONFIG_SEPARATE ? 1 : samples;
  return NULL;
}

static const char *open_tiff(Input *input, TIFF **tif, uint32_t *width, uint32_t *height)
{
  char refusal[1024];
  FloatLayout layout;
  uint16_t compression;

  reported[0] = 0;
  if (!(*tif = TIFFClientOpen("tiff", "rm", input, read_input, write_nothing, seek_input, close_input, input_size, NULL, NULL)))
    return failure();
  TIFFGetField(*tif, TIFFTAG_IMAGEWIDTH, width);
  TIFFGetField(*tif, TIFFTAG_IMAGELENGTH, height);
  if (*width > SANDBOX_MAX_SIDE || *height > SANDBOX_MAX_SIDE)
    return guest_too_large;
  TIFFGetFieldDefaulted(*tif, TIFFTAG_COMPRESSION, &compression);
  if (compression == COMPRESSION_SGILOG || compression == COMPRESSION_SGILOG24)
    TIFFSetField(*tif, TIFFTAG_SGILOGDATAFMT, SGILOGDATAFMT_8BIT);
  if (has_float_samples(*tif))
    return float_layout(*tif, &layout);
  if (!TIFFRGBAImageOK(*tif, refusal))
    return guest_message(refusal);
  return NULL;
}

static int decodes_rows(uint16_t compression)
{
  switch (compression) {
  case COMPRESSION_NONE:
  case COMPRESSION_CCITTRLE:
  case COMPRESSION_CCITTRLEW:
  case COMPRESSION_CCITTFAX3:
  case COMPRESSION_LZW:
  case COMPRESSION_NEXT:
  case COMPRESSION_ADOBE_DEFLATE:
  case COMPRESSION_DEFLATE:
  case COMPRESSION_SGILOG:
  case COMPRESSION_SGILOG24:
    return 1;
  default:
    return 0;
  }
}

static int reads_scanlines(TIFF *tif)
{
  uint16_t compression, planar, samples, photometric, horizontal, vertical;

  TIFFGetFieldDefaulted(tif, TIFFTAG_COMPRESSION, &compression);
  TIFFGetFieldDefaulted(tif, TIFFTAG_PLANARCONFIG, &planar);
  TIFFGetFieldDefaulted(tif, TIFFTAG_SAMPLESPERPIXEL, &samples);
  TIFFGetFieldDefaulted(tif, TIFFTAG_YCBCRSUBSAMPLING, &horizontal, &vertical);
  return !TIFFIsTiled(tif) && (planar == PLANARCONFIG_CONTIG || samples == 1) && decodes_rows(compression) &&
         !(TIFFGetField(tif, TIFFTAG_PHOTOMETRIC, &photometric) && photometric == PHOTOMETRIC_YCBCR && (horizontal != 1 || vertical != 1));
}

static uint32_t chunk_rows(TIFF *tif, uint32_t height)
{
  uint32_t rows = height;

  if (TIFFIsTiled(tif))
    TIFFGetField(tif, TIFFTAG_TILELENGTH, &rows);
  else
    TIFFGetFieldDefaulted(tif, TIFFTAG_ROWSPERSTRIP, &rows);
  return rows < height ? rows : height;
}

static uint64_t raw_bytes(TIFF *tif, uint64_t size)
{
  uint16_t compression;
  uint64_t largest = 0, bytes;
  uint32_t i;

  if (tif->tif_flags & TIFF_NOREADRAW)
    return 0;
  TIFFGetFieldDefaulted(tif, TIFFTAG_COMPRESSION, &compression);
  if (TIFFIsTiled(tif) && compression == COMPRESSION_NONE)
    return TIFFTileSize64(tif);
  for (i = 0; i < tif->tif_dir.td_nstrips; i++)
    if ((bytes = TIFFGetStrileByteCount(tif, i)) > largest)
      largest = bytes;
  return largest < size ? largest : size;
}

static uint64_t held_bytes(TIFF *tif, uint64_t size, uint32_t width, uint32_t height)
{
  const int scanlines = reads_scanlines(tif);
  uint16_t planar, samples;
  uint64_t chunk;

  TIFFGetFieldDefaulted(tif, TIFFTAG_PLANARCONFIG, &planar);
  TIFFGetFieldDefaulted(tif, TIFFTAG_SAMPLESPERPIXEL, &samples);
  chunk = scanlines ? TIFFScanlineSize64(tif)
                    : (planar == PLANARCONFIG_SEPARATE && samples > 1 ? 4 : 1) * (TIFFIsTiled(tif) ? TIFFTileSize64(tif) : TIFFStripSize64(tif));
  return raw_bytes(tif, size) + chunk + (uint64_t)width * (scanlines ? 1 : chunk_rows(tif, height)) * 4;
}

int tiff_camera_raw(size_t size)
{
  uint8_t header[11], count[2], *entries;
  uint64_t directory, length, i, tag, kind, value;
  int little_endian, raw = 0, sub_images = 0, reduced = 0;

  if (size < sizeof(header))
    return 0;
  input_read(0, header, sizeof(header));
  if (!memcmp(header + 8, "CR\2", 3))
    return 1;
  little_endian = header[0] == 'I';
  directory = unsigned_at(header + 4, 4, little_endian);
  if (directory < 8 || directory > size || size - directory < 2)
    return 0;
  input_read(directory, count, sizeof(count));
  length = 12 * unsigned_at(count, 2, little_endian);
  if (length > size - directory - 2 || !(entries = malloc(length + 1)))
    return 0;
  input_read(directory + 2, entries, (uint32_t)length);
  for (i = 0; !raw && i < length; i += 12) {
    tag = unsigned_at(entries + i, 2, little_endian);
    kind = unsigned_at(entries + i + 2, 2, little_endian);
    value = kind == 3 ? unsigned_at(entries + i + 8, 2, little_endian) : kind == 4 ? unsigned_at(entries + i + 8, 4, little_endian) : 0;
    sub_images |= tag == TIFFTAG_SUBIFD;
    reduced |= tag == TIFFTAG_SUBFILETYPE && (value & FILETYPE_REDUCEDIMAGE);
    raw = tag == TIFFTAG_DNGVERSION || (tag == TIFFTAG_PHOTOMETRIC && (value == PHOTOMETRIC_CFA || value == PHOTOMETRIC_LINEARRAW));
  }
  free(entries);
  return raw || (sub_images && reduced);
}

const char *tiff_header(size_t size, uint32_t *width, uint32_t *height, uint32_t *orientation, DecodeMemory *memory)
{
  Input input = {size, 0};
  TIFF *tif;
  uint16_t value;
  const char *error = open_tiff(&input, &tif, width, height);

  if (!error) {
    TIFFGetFieldDefaulted(tif, TIFFTAG_ORIENTATION, &value);
    *orientation = value >= ORIENTATION_TOPLEFT && value <= ORIENTATION_LEFTBOT ? value : ORIENTATION_TOPLEFT;
    memory->held = held_bytes(tif, size, *width, *height);
    memory->layout = LAYOUT_RGBA8;
  }
  if (tif)
    TIFFClose(tif);
  return error;
}

static const char *reserve_raw(Tiff *t)
{
  const uint64_t size = raw_bytes(t->tif, t->input.size);

  if (size == 0)
    return NULL;
  if (size > (uint64_t)TIFF_TMSIZE_T_MAX || !(t->raw = malloc((size_t)size)))
    return "image is too large";
  return TIFFReadBufferSetup(t->tif, t->raw, (tmsize_t)size) ? NULL : failure();
}

static const char *reserve_samples(Tiff *t, tmsize_t size, uint16_t planes)
{
  if (size <= 0)
    return failure();
  if ((uint64_t)size * planes > SIZE_MAX || !(t->samples = malloc((size_t)size * planes)))
    return "image is too large";
  return NULL;
}

static const char *start_rgba(Tiff *t, Image *image)
{
  char refusal[1024];

  if (!TIFFRGBAImageBegin(&t->rgba, t->tif, 1, refusal))
    return guest_message(refusal);
  t->rgba.req_orientation = t->rgba.orientation;
  image->layout = t->rgba.isContig && t->rgba.samplesperpixel == 2 && t->rgba.alpha == EXTRASAMPLE_UNASSALPHA ? LAYOUT_RGBA8 : LAYOUT_RGBA8_PREMULTIPLIED;
  return t->scanlines ? reserve_samples(t, TIFFScanlineSize(t->tif), 1) : NULL;
}

static const char *rgba_band(Tiff *t, uint8_t *pixels, uint32_t y, uint32_t count)
{
  t->rgba.row_offset = (int)y;
  return TIFFRGBAImageGet(&t->rgba, (uint32_t *)pixels, t->width, count) ? NULL : failure();
}

static const char *rgba_scanlines(Tiff *t, uint8_t *pixels, uint32_t y, uint32_t count)
{
  uint32_t i;

  for (i = 0; i < count; i++) {
    if (TIFFReadScanline(t->tif, t->samples, y + i, 0) < 0)
      return failure();
    t->rgba.put.contig(&t->rgba, (uint32_t *)pixels + (size_t)i * t->width, 0, y + i, t->width, 1, 0, 0, t->samples);
  }
  return NULL;
}

static uint32_t be32(const uint8_t *p)
{
  return (uint32_t)p[0] << 24 | (uint32_t)p[1] << 16 | (uint32_t)p[2] << 8 | p[3];
}

static const uint8_t *icc_tag(const uint8_t *profile, uint32_t size, const char *signature, uint32_t *length)
{
  const uint32_t count = size >= 132 ? be32(profile + 128) : 0;
  uint32_t i, offset;

  for (i = 0; i < count && i < (size - 132) / 12; i++) {
    const uint8_t *entry = profile + 132 + 12 * i;

    if (memcmp(entry, signature, 4))
      continue;
    offset = be32(entry + 4);
    *length = be32(entry + 8);
    return offset <= size && *length <= size - offset ? profile + offset : NULL;
  }
  return NULL;
}

static int linear_curve(const uint8_t *profile, uint32_t size, const char *signature)
{
  uint32_t length;
  const uint8_t *curve = icc_tag(profile, size, signature, &length);

  if (!curve || length < 12)
    return 0;
  if (!memcmp(curve, "curv", 4))
    return be32(curve + 8) == 0 || (be32(curve + 8) == 1 && length >= 14 && curve[12] == 1 && curve[13] == 0);
  return !memcmp(curve, "para", 4) && length >= 16 && curve[8] == 0 && curve[9] == 0 && be32(curve + 12) == 0x10000;
}

static int colorants(const uint8_t *profile, uint32_t size, double xyz[3][3])
{
  static const char *const signatures[3] = {"rXYZ", "gXYZ", "bXYZ"};
  uint32_t length;
  int c, i;

  for (c = 0; c < 3; c++) {
    const uint8_t *tag = icc_tag(profile, size, signatures[c], &length);

    if (!tag || length < 20 || memcmp(tag, "XYZ ", 4))
      return 0;
    for (i = 0; i < 3; i++)
      xyz[i][c] = (int32_t)be32(tag + 8 + 4 * i) / 65536.0;
  }
  return 1;
}

static void srgb_matrix(const double xyz[3][3], double matrix[3][3])
{
  double srgb[3][3], inverse[3][3], determinant;
  int i, j, k;

  for (i = 0; i < 3; i++)
    for (j = 0; j < 3; j++)
      srgb[i][j] = srgb_colorants[i][j] / 65536.0;
  determinant = srgb[0][0] * (srgb[1][1] * srgb[2][2] - srgb[1][2] * srgb[2][1]) - srgb[0][1] * (srgb[1][0] * srgb[2][2] - srgb[1][2] * srgb[2][0]) +
                srgb[0][2] * (srgb[1][0] * srgb[2][1] - srgb[1][1] * srgb[2][0]);
  for (i = 0; i < 3; i++)
    for (j = 0; j < 3; j++)
      inverse[i][j] = (srgb[(j + 1) % 3][(i + 1) % 3] * srgb[(j + 2) % 3][(i + 2) % 3] - srgb[(j + 1) % 3][(i + 2) % 3] * srgb[(j + 2) % 3][(i + 1) % 3]) /
                      determinant;
  for (i = 0; i < 3; i++)
    for (j = 0; j < 3; j++)
      for (matrix[i][j] = 0, k = 0; k < 3; k++)
        matrix[i][j] += inverse[i][k] * xyz[k][j];
}

static int linear_light(const uint8_t *profile, uint32_t size, uint16_t colours, double matrix[3][3])
{
  double xyz[3][3];

  if (size < 132)
    return 0;
  if (colours == 1)
    return !memcmp(profile + 16, "GRAY", 4) && linear_curve(profile, size, "kTRC");
  if (memcmp(profile + 16, "RGB ", 4) || !linear_curve(profile, size, "rTRC") || !linear_curve(profile, size, "gTRC") ||
      !linear_curve(profile, size, "bTRC") || !colorants(profile, size, xyz))
    return 0;
  srgb_matrix(xyz, matrix);
  return 1;
}

static void level_thresholds(double thresholds[255], int to_srgb)
{
  int k;

  for (k = 1; k < 256; k++) {
    const double encoded = (k - 0.5) / 255;

    thresholds[k - 1] = !to_srgb ? encoded : encoded <= 0.04045 ? encoded / 12.92 : pow((encoded + 0.055) / 1.055, 2.4);
  }
}

static uint8_t level(const double thresholds[255], double value)
{
  uint32_t found = 0, step;

  for (step = 128; step; step >>= 1)
    if (thresholds[found + step - 1] <= value)
      found += step;
  return (uint8_t)found;
}

static double sample_value(const uint8_t *sample, uint16_t bits)
{
  uint16_t half;
  float single;
  int exponent;
  double magnitude;

  if (bits == 32) {
    memcpy(&single, sample, sizeof(single));
    return single;
  }
  memcpy(&half, sample, sizeof(half));
  exponent = half >> 10 & 0x1F;
  magnitude = exponent == 0x1F ? (half & 0x3FF ? NAN : INFINITY) : ldexp(exponent ? (half & 0x3FF) | 0x400 : half & 0x3FF, (exponent ? exponent : 1) - 25);
  return half & 0x8000 ? -magnitude : magnitude;
}

static void float_pixel(const FloatConversion *conversion, double samples[4], uint8_t *rgba)
{
  const FloatLayout *layout = &conversion->layout;
  const double alpha = layout->alpha ? samples[layout->colours] : 1, coverage = alpha > 0 ? (alpha < 1 ? alpha : 1) : 0;
  int c, i;

  if (layout->alpha == EXTRASAMPLE_ASSOCALPHA)
    for (c = 0; c < layout->colours; c++)
      samples[c] = coverage > 0 ? samples[c] / coverage : 0;
  for (c = 0; c < 3; c++) {
    double value = samples[layout->colours == 3 ? c : 0];

    if (layout->colours == 3 && conversion->to_srgb)
      for (value = 0, i = 0; i < 3; i++)
        value += conversion->matrix[c][i] * samples[i];
    rgba[c] = level(conversion->colour_thresholds, value);
  }
  rgba[3] = level(conversion->alpha_thresholds, alpha);
}

static int read_chunk(Tiff *t, uint8_t *chunk, uint32_t x, uint32_t y, uint16_t plane)
{
  if (t->scanlines)
    return TIFFReadScanline(t->tif, chunk, y, 0) > 0;
  return (TIFFIsTiled(t->tif) ? TIFFReadEncodedTile(t->tif, TIFFComputeTile(t->tif, x, y, 0, plane), chunk, t->chunk_size)
                              : TIFFReadEncodedStrip(t->tif, TIFFComputeStrip(t->tif, y, plane), chunk, t->chunk_size)) >= 0;
}

static const char *float_rows(Tiff *t, uint8_t *rgba, uint32_t y0, uint32_t count)
{
  const FloatLayout *layout = &t->conversion.layout;
  const uint32_t bytes = layout->bits / 8;
  uint32_t x0, x, y, s;
  uint16_t p;
  double samples[4];

  for (x0 = 0; x0 < t->width; x0 += t->chunk_width) {
    for (p = 0; p < layout->planes; p++)
      if (!read_chunk(t, t->samples + (size_t)t->chunk_size * p, x0, y0, p))
        return failure();
    for (y = 0; y < count; y++)
      for (x = x0; x < t->width && x - x0 < t->chunk_width; x++) {
        const size_t at = ((size_t)y * t->chunk_width + (x - x0)) * layout->chunk_samples;

        for (s = 0; s < layout->channels; s++)
          samples[s] = sample_value(layout->planes > 1 ? t->samples + (size_t)t->chunk_size * s + at * bytes : t->samples + (at + s) * bytes, layout->bits);
        float_pixel(&t->conversion, samples, rgba + ((size_t)y * t->width + x) * 4);
      }
  }
  return NULL;
}

static const char *start_floats(Tiff *t, Image *image)
{
  FloatConversion *conversion = &t->conversion;
  uint32_t profile_size;
  void *profile;
  const char *error = float_layout(t->tif, &conversion->layout);

  if (error)
    return error;
  conversion->to_srgb = TIFFGetField(t->tif, TIFFTAG_ICCPROFILE, &profile_size, &profile) && profile &&
                        linear_light(profile, profile_size, conversion->layout.colours, conversion->matrix);
  level_thresholds(conversion->alpha_thresholds, 0);
  level_thresholds(conversion->colour_thresholds, conversion->to_srgb);
  image->layout = LAYOUT_RGBA8;
  t->chunk_width = t->width;
  if (TIFFIsTiled(t->tif))
    TIFFGetField(t->tif, TIFFTAG_TILEWIDTH, &t->chunk_width);
  t->chunk_size = t->scanlines ? TIFFScanlineSize(t->tif) : TIFFIsTiled(t->tif) ? TIFFTileSize(t->tif) : TIFFStripSize(t->tif);
  return reserve_samples(t, t->chunk_size, conversion->layout.planes);
}

static void prepare_colour(Tiff *t, Image *image)
{
  if ((t->floats && t->conversion.to_srgb) || !TIFFGetField(t->tif, TIFFTAG_ICCPROFILE, &t->profile_size, &t->profile) || !t->profile)
    return;
  image->icc = t->profile;
  image->icc_size = t->profile_size;
  t->converted = colour_prepare(image, image->layout);
  if (!t->converted) {
    image->icc = NULL;
    image->icc_size = 0;
  }
}

const char *tiff_open(size_t size, Tiff **tiff, uint32_t *width, uint32_t *height, uint32_t *rows, Image *image)
{
  Tiff *t = *tiff = calloc(1, sizeof(Tiff));
  const char *error;

  if (!t)
    return "out of memory";
  t->input.size = size;
  if ((error = open_tiff(&t->input, &t->tif, width, height)) || (error = reserve_raw(t)))
    return error;
  t->width = *width;
  t->scanlines = reads_scanlines(t->tif);
  t->floats = has_float_samples(t->tif);
  *rows = t->scanlines ? 1 : chunk_rows(t->tif, *height);
  if ((error = t->floats ? start_floats(t, image) : start_rgba(t, image)))
    return error;
  prepare_colour(t, image);
  return NULL;
}

const char *tiff_rows(Tiff *tiff, uint8_t *pixels, uint32_t y, uint32_t count)
{
  const char *error = tiff->floats      ? float_rows(tiff, pixels, y, count)
                      : tiff->scanlines ? rgba_scanlines(tiff, pixels, y, count)
                                        : rgba_band(tiff, pixels, y, count);

  if (!error && tiff->converted)
    colour_apply(pixels, (size_t)tiff->width * count);
  return error;
}

void tiff_metadata(const Tiff *tiff, Image *image)
{
  uint8_t *copy;

  if (tiff->profile && !tiff->converted && (copy = malloc(tiff->profile_size))) {
    memcpy(copy, tiff->profile, tiff->profile_size);
    image->icc = copy;
    image->icc_size = tiff->profile_size;
  }
  read_first_directory(tiff->input.size, image);
}

void tiff_close(Tiff *tiff)
{
  if (!tiff)
    return;
  TIFFRGBAImageEnd(&tiff->rgba);
  if (tiff->tif)
    TIFFClose(tiff->tif);
  free(tiff->samples);
  free(tiff->raw);
  free(tiff);
}
