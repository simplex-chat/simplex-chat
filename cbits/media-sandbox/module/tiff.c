#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "guest.h"
#include "tiffiop.h"
#include "jpeglib.h"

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

struct Tiff {
  Input input;
  TIFF *tif;
  uint32_t width;
  int scanlines;
  int floats;
  TIFFRGBAImage rgba;
  FloatLayout layout;
  uint8_t *row;
  uint8_t *raw;
  uint8_t *samples;
  tmsize_t chunk_size;
  uint32_t chunk_width;
  void *profile;
  uint32_t profile_size;
  int converted;
};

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
  return raw_bytes(tif, size) + chunk + (uint64_t)width * (scanlines ? 1 : chunk_rows(tif, height)) * 4 +
         (has_float_samples(tif) ? (uint64_t)width * 16 : 0);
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

static int read_chunk(Tiff *t, uint8_t *chunk, uint32_t x, uint32_t y, uint16_t plane)
{
  if (t->scanlines)
    return TIFFReadScanline(t->tif, chunk, y, 0) > 0;
  return (TIFFIsTiled(t->tif) ? TIFFReadEncodedTile(t->tif, TIFFComputeTile(t->tif, x, y, 0, plane), chunk, t->chunk_size)
                              : TIFFReadEncodedStrip(t->tif, TIFFComputeStrip(t->tif, y, plane), chunk, t->chunk_size)) >= 0;
}

static const char *float_rows(Tiff *t, uint8_t *rgba, uint32_t y0, uint32_t count)
{
  const FloatLayout *layout = &t->layout;
  const uint32_t bytes = layout->bits / 8, outputs = layout->alpha ? 4 : 3;
  uint32_t x0, x, y, c, s, n;
  uint16_t p;

  for (x0 = 0; x0 < t->width; x0 += t->chunk_width) {
    for (p = 0; p < layout->planes; p++)
      if (!read_chunk(t, t->samples + (size_t)t->chunk_size * p, x0, y0, p))
        return failure();
    n = t->width - x0 < t->chunk_width ? t->width - x0 : t->chunk_width;
    for (y = 0; y < count; y++) {
      for (x = 0; x < n; x++) {
        const size_t at = ((size_t)y * t->chunk_width + x) * layout->chunk_samples;

        for (c = 0; c < outputs; c++) {
          s = c == 3 ? layout->colours : layout->colours == 3 ? c : 0;
          memcpy(t->row + ((size_t)x * outputs + c) * bytes,
                 layout->planes > 1 ? t->samples + (size_t)t->chunk_size * s + at * bytes : t->samples + (at + s) * bytes, bytes);
        }
      }
      colour_apply_floats(t->row, rgba + ((size_t)y * t->width + x0) * 4, n);
    }
  }
  return NULL;
}

static const char *start_floats(Tiff *t, Image *image)
{
  FloatLayout *layout = &t->layout;
  uint32_t profile_size = 0;
  void *profile = NULL;
  const char *error = float_layout(t->tif, layout);

  if (error)
    return error;
  image->layout = LAYOUT_RGBA8;
  TIFFGetField(t->tif, TIFFTAG_ICCPROFILE, &profile_size, &profile);
  if (!colour_prepare_floats(image, profile, profile_size, layout->bits == 16, layout->alpha != 0, layout->alpha == EXTRASAMPLE_ASSOCALPHA))
    return "unsupported colour profile";
  t->chunk_width = t->width;
  if (TIFFIsTiled(t->tif))
    TIFFGetField(t->tif, TIFFTAG_TILEWIDTH, &t->chunk_width);
  t->chunk_size = t->scanlines ? TIFFScanlineSize(t->tif) : TIFFIsTiled(t->tif) ? TIFFTileSize(t->tif) : TIFFStripSize(t->tif);
  if (!(t->row = malloc((size_t)t->width * 4 * (layout->bits / 8))))
    return "image is too large";
  return reserve_samples(t, t->chunk_size, layout->planes);
}

static void put_ink_row(uint32_t *row, const uint8_t *cyan, const uint8_t *magenta, const uint8_t *yellow, const uint8_t *black, uint32_t width, size_t step)
{
  uint8_t *p = (uint8_t *)row;
  size_t i;

  for (i = 0; i < width; i++, p += 4) {
    p[0] = (uint8_t)~cyan[i * step];
    p[1] = (uint8_t)~magenta[i * step];
    p[2] = (uint8_t)~yellow[i * step];
    p[3] = (uint8_t)~black[i * step];
  }
  colour_apply((uint8_t *)row, width);
}

static void put_inks(TIFFRGBAImage *img, uint32_t *cp, uint32_t x, uint32_t y, uint32_t w, uint32_t h, int32_t fromskew, int32_t toskew, unsigned char *pp)
{
  (void)x;
  (void)y;
  for (; h > 0; h--, cp += (tmsize_t)w + toskew, pp += ((tmsize_t)w + fromskew) * img->samplesperpixel)
    put_ink_row(cp, pp, pp + 1, pp + 2, pp + 3, w, img->samplesperpixel);
}

static void put_separate_inks(TIFFRGBAImage *img, uint32_t *cp, uint32_t x, uint32_t y, uint32_t w, uint32_t h, int32_t fromskew, int32_t toskew,
                              unsigned char *cyan, unsigned char *magenta, unsigned char *yellow, unsigned char *black)
{
  const tmsize_t next = (tmsize_t)w + fromskew;

  (void)img;
  (void)x;
  (void)y;
  for (; h > 0; h--, cp += (tmsize_t)w + toskew, cyan += next, magenta += next, yellow += next, black += next)
    put_ink_row(cp, cyan, magenta, yellow, black, w, 1);
}

int tiff_prepare_colour(Tiff *t, Image *image, uint32_t layout)
{
  int inks;

  if (t->floats || !TIFFGetField(t->tif, TIFFTAG_ICCPROFILE, &t->profile_size, &t->profile) || !t->profile)
    return 0;
  image->icc = t->profile;
  image->icc_size = t->profile_size;
  inks = t->rgba.photometric == PHOTOMETRIC_SEPARATED;
  t->converted = colour_prepare(image, inks ? LAYOUT_CMYK8 : layout);
  if (!t->converted) {
    image->icc = NULL;
    image->icc_size = 0;
  } else if (inks && t->rgba.isContig) {
    t->rgba.put.contig = put_inks;
  } else if (inks) {
    t->rgba.put.separate = put_separate_inks;
  }
  return t->converted && !inks;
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
  return t->floats ? start_floats(t, image) : start_rgba(t, image);
}

const char *tiff_rows(Tiff *tiff, uint8_t *pixels, uint32_t y, uint32_t count)
{
  return tiff->floats      ? float_rows(tiff, pixels, y, count)
         : tiff->scanlines ? rgba_scanlines(tiff, pixels, y, count)
                           : rgba_band(tiff, pixels, y, count);
}

void tiff_metadata(const Tiff *tiff, Image *image)
{
  uint8_t *copy;

  if (tiff->profile && !tiff->converted && tiff->rgba.photometric != PHOTOMETRIC_SEPARATED && (copy = malloc(tiff->profile_size))) {
    memcpy(copy, tiff->profile, tiff->profile_size);
    image->icc = image->icc_copy = copy;
    image->icc_size = tiff->profile_size;
  }
}

const char *tiff_colour(size_t size, Image *image)
{
  Tiff *tiff;
  uint32_t width, height, rows;
  const char *error = tiff_open(size, &tiff, &width, &height, &rows, image);

  if (!error) {
    tiff_prepare_colour(tiff, image, image->layout);
    tiff_metadata(tiff, image);
  }
  tiff_close(tiff);
  image->layout = LAYOUT_RGBA8_PREMULTIPLIED;
  return error;
}

void tiff_close(Tiff *tiff)
{
  if (!tiff)
    return;
  TIFFRGBAImageEnd(&tiff->rgba);
  if (tiff->tif)
    TIFFClose(tiff->tif);
  free(tiff->samples);
  free(tiff->row);
  free(tiff->raw);
  free(tiff);
}
