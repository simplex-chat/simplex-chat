#include <setjmp.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "guest.h"
#include "jinclude.h"
#define JPEG_INTERNALS
#include "jpeglib.h"
#include "jerror.h"

#define INPUT_CHUNK 65536
#define SCAN_LIMIT 500

typedef struct {
  struct jpeg_source_mgr pub;
  uint64_t offset, size;
  JOCTET buffer[INPUT_CHUNK];
} Source;

typedef struct {
  struct jpeg_error_mgr pub;
  jmp_buf jump;
  const char *message;
} ErrorManager;

typedef struct {
  struct jpeg_decompress_struct cinfo;
  ErrorManager jerr;
  struct jpeg_progress_mgr progress;
  Source source;
} Decoder;

_Noreturn void guest_longjmp(void)
{
  __builtin_trap();
}

static void error_exit(j_common_ptr cinfo)
{
  char message[JMSG_LENGTH_MAX];

  (*cinfo->err->format_message)(cinfo, message);
  ((ErrorManager *)cinfo->err)->message = guest_message(cinfo->err->msg_code == JERR_NO_BACKING_STORE ? guest_too_large : message);
  longjmp(((ErrorManager *)cinfo->err)->jump, 1);
}

static void emit_message(j_common_ptr cinfo, int level)
{
  if (level < 0)
    cinfo->err->num_warnings++;
}

static void limit_scans(j_common_ptr cinfo)
{
  char message[JMSG_LENGTH_MAX];

  if (((j_decompress_ptr)cinfo)->input_scan_number > SCAN_LIMIT) {
    snprintf(message, sizeof(message), "Progressive JPEG image has more than %d scans", SCAN_LIMIT);
    ((ErrorManager *)cinfo->err)->message = guest_message(message);
    longjmp(((ErrorManager *)cinfo->err)->jump, 1);
  }
}

static void init_source(j_decompress_ptr cinfo)
{
  (void)cinfo;
}

static boolean fill_input_buffer(j_decompress_ptr cinfo)
{
  static const JOCTET eoi[4] = {0xFF, JPEG_EOI, 0, 0};
  Source *source = (Source *)cinfo->src;
  const uint64_t left = source->offset < source->size ? source->size - source->offset : 0;
  const uint32_t n = left < INPUT_CHUNK ? (uint32_t)left : INPUT_CHUNK;

  if (n == 0) {
    WARNMS(cinfo, JWRN_JPEG_EOF);
    source->pub.next_input_byte = eoi;
    source->pub.bytes_in_buffer = 2;
    return TRUE;
  }
  input_read(source->offset, source->buffer, n);
  source->offset += n;
  source->pub.next_input_byte = source->buffer;
  source->pub.bytes_in_buffer = n;
  return TRUE;
}

static void skip_input_data(j_decompress_ptr cinfo, long num_bytes)
{
  struct jpeg_source_mgr *source = cinfo->src;

  if (num_bytes > 0) {
    while (num_bytes > (long)source->bytes_in_buffer) {
      num_bytes -= (long)source->bytes_in_buffer;
      (void)(*source->fill_input_buffer)(cinfo);
    }
    source->next_input_byte += (size_t)num_bytes;
    source->bytes_in_buffer -= (size_t)num_bytes;
  }
}

static void term_source(j_decompress_ptr cinfo)
{
  (void)cinfo;
}

static void open_decoder(Decoder *d, size_t size)
{
  d->cinfo.err = jpeg_std_error(&d->jerr.pub);
  d->jerr.pub.error_exit = error_exit;
  d->jerr.pub.emit_message = emit_message;
  jpeg_create_decompress(&d->cinfo);
  if (size == 0)
    ERREXIT(&d->cinfo, JERR_INPUT_EMPTY);
  d->source.size = size;
  d->source.pub.init_source = init_source;
  d->source.pub.fill_input_buffer = fill_input_buffer;
  d->source.pub.skip_input_data = skip_input_data;
  d->source.pub.resync_to_restart = jpeg_resync_to_restart;
  d->source.pub.term_source = term_source;
  d->cinfo.src = &d->source.pub;
}

static void close_decoder(Decoder *d)
{
  jpeg_destroy_decompress(&d->cinfo);
  free(d);
}

static const char *read_header(Decoder *d, int require_image)
{
  j_decompress_ptr cinfo = &d->cinfo;

  if (jpeg_read_header(cinfo, require_image) == JPEG_HEADER_TABLES_ONLY)
    return "no image in JPEG";
  switch (cinfo->jpeg_color_space) {
  case JCS_GRAYSCALE:
  case JCS_RGB:
  case JCS_YCbCr:
  case JCS_CMYK:
  case JCS_YCCK:
    break;
  default:
    return "Could not determine colorspace of JPEG image";
  }
  if (cinfo->data_precision != 8)
    return "unsupported data precision";
  if (cinfo->master->lossless)
    return "unsupported lossless JPEG";
  return NULL;
}

static uint64_t coefficient_bytes(j_decompress_ptr cinfo)
{
  const jpeg_component_info *c;
  uint64_t bytes = 0;
  int i;

  if (!cinfo->inputctl->has_multiple_scans)
    return 0;
  for (i = 0, c = cinfo->comp_info; i < cinfo->num_components; i++, c++)
    bytes += (uint64_t)jround_up(c->width_in_blocks, c->h_samp_factor) * jround_up(c->height_in_blocks, c->v_samp_factor) * sizeof(JBLOCK);
  return bytes;
}

static uint32_t marker_orientation(j_decompress_ptr cinfo)
{
  jpeg_saved_marker_ptr marker;

  for (marker = cinfo->marker_list; marker; marker = marker->next)
    if (marker->marker == JPEG_APP0 + 1 && marker->data_length >= 6 && !memcmp(marker->data, "Exif\0\0", 6))
      return (uint32_t)exif_orientation(marker->data + 6, marker->data_length - 6);
  return 1;
}

const char *jpeg_header(size_t size, uint32_t *width, uint32_t *height, uint32_t *orientation, DecodeMemory *memory)
{
  Decoder *d = calloc(1, sizeof(Decoder));
  const char *error;

  if (!d)
    return "out of memory";
  if (setjmp(d->jerr.jump)) {
    error = d->jerr.message;
    close_decoder(d);
    return error;
  }
  open_decoder(d, size);
  jpeg_save_markers(&d->cinfo, JPEG_APP0 + 1, 0xFFFF);
  error = read_header(d, FALSE);
  *width = d->cinfo.image_width;
  *height = d->cinfo.image_height;
  if (!error) {
    *orientation = marker_orientation(&d->cinfo);
    memory->held = coefficient_bytes(&d->cinfo);
    memory->layout = d->cinfo.jpeg_color_space == JCS_GRAYSCALE                                      ? LAYOUT_Y8
                     : d->cinfo.jpeg_color_space == JCS_CMYK || d->cinfo.jpeg_color_space == JCS_YCCK ? LAYOUT_CMYK8
                                                                                                      : LAYOUT_RGB8;
  }
  close_decoder(d);
  return error;
}

static void read_markers(j_decompress_ptr cinfo, jpeg_saved_marker_ptr last, Image *image)
{
  const jpeg_saved_marker_ptr first = last ? cinfo->marker_list : NULL, end = last ? last->next : NULL;
  jpeg_saved_marker_ptr marker, chunks[256] = {0};
  size_t total = 0, at;
  uint32_t count = 0, found = 0, n;
  uint8_t *bytes;

  for (marker = first; marker != end; marker = marker->next) {
    if (marker->marker != JPEG_APP0 + 2 || marker->data_length < 14 || memcmp(marker->data, "ICC_PROFILE", 12))
      continue;
    n = marker->data[12];
    count = found ? count : marker->data[13];
    if (n == 0 || n > count || marker->data[13] != count || chunks[n])
      return;
    chunks[n] = marker;
    total += marker->data_length - 14;
    found++;
  }
  if (found == 0 || found != count || total == 0 || !(bytes = malloc(total)))
    return;
  for (at = 0, n = 1; n <= count; at += chunks[n]->data_length - 14, n++)
    memcpy(bytes + at, chunks[n]->data + 14, chunks[n]->data_length - 14);
  image->icc = bytes;
  image->icc_size = total;
}

static jpeg_saved_marker_ptr last_marker(j_decompress_ptr cinfo)
{
  jpeg_saved_marker_ptr last;

  for (last = cinfo->marker_list; last && last->next; last = last->next)
    ;
  return last;
}

const char *jpeg_colour(size_t size, Image *image)
{
  Decoder *d = calloc(1, sizeof(Decoder));
  const char *error;

  if (!d)
    return "out of memory";
  if (setjmp(d->jerr.jump)) {
    error = d->jerr.message;
    close_decoder(d);
    return error;
  }
  open_decoder(d, size);
  jpeg_save_markers(&d->cinfo, JPEG_APP0 + 2, 0xFFFF);
  if (!(error = read_header(d, TRUE))) {
    image->layout = d->cinfo.jpeg_color_space == JCS_CMYK || d->cinfo.jpeg_color_space == JCS_YCCK ? LAYOUT_CMYK8 : LAYOUT_RGBX8;
    read_markers(&d->cinfo, last_marker(&d->cinfo), image);
    colour_prepare(image, image->layout);
  }
  close_decoder(d);
  return error;
}

static int scale_of(j_decompress_ptr cinfo, uint32_t width, uint32_t height, unsigned int *denominator)
{
  static const unsigned int factors[][2] = {{1, 1}, {7, 8}, {3, 4}, {5, 8}, {1, 2}, {3, 8}, {1, 4}, {1, 8}};
  size_t i;
  uint64_t w, h;

  for (i = 0; i < sizeof(factors) / sizeof(factors[0]); i++) {
    w = ((uint64_t)cinfo->image_width * factors[i][0] + factors[i][1] - 1) / factors[i][1];
    h = ((uint64_t)cinfo->image_height * factors[i][0] + factors[i][1] - 1) / factors[i][1];
    if (w <= width && h <= height) {
      cinfo->scale_num = factors[i][0];
      *denominator = factors[i][1];
      return w == width && h == height;
    }
  }
  return 0;
}

static void invert_cmyk(j_decompress_ptr cinfo, uint8_t *pixels, size_t bytes)
{
  size_t i;

  if (cinfo->out_color_space == JCS_CMYK)
    for (i = 0; i < bytes; i++)
      pixels[i] = (uint8_t)~pixels[i];
}

typedef struct {
  j_decompress_ptr cinfo;
  Image *image;
  JSAMPROW rows[STRIP_ROWS];
  size_t row_bytes;
  uint32_t width;
  uint32_t first;
  uint32_t filled;
  int converted;
} Strip;

static const uint8_t *strip_rows(void *context, uint32_t y, uint32_t *count)
{
  Strip *strip = context;
  j_decompress_ptr cinfo = strip->cinfo;
  uint8_t *pixels = strip->image->pixels;

  while (y >= strip->first + strip->filled) {
    strip->first += strip->filled;
    for (strip->filled = 0; strip->filled < STRIP_ROWS && cinfo->output_scanline < cinfo->output_height;)
      strip->filled += jpeg_read_scanlines(cinfo, strip->rows + strip->filled, STRIP_ROWS - strip->filled);
    invert_cmyk(cinfo, pixels, strip->row_bytes * strip->filled);
    if (strip->converted)
      colour_apply(pixels, (size_t)strip->width * strip->filled);
    premultiply(pixels, strip->image->layout, (size_t)strip->width * strip->filled);
  }
  *count = strip->first + strip->filled - y;
  return pixels + (y - strip->first) * strip->row_bytes;
}

static const char *stream_rows(j_decompress_ptr cinfo, Image *image, uint32_t width, uint32_t height, size_t channels)
{
  Strip strip = {cinfo, image, {0}, (size_t)width * channels, width, 0, 0, colour_prepare(image, image->layout)};
  uint32_t i;

  for (i = 0; i < STRIP_ROWS; i++)
    strip.rows[i] = image->pixels + i * strip.row_bytes;
  return still_source(width, height, 0, strip_rows, &strip);
}

const char *jpeg_decode(size_t size, uint32_t width, uint32_t height, uint32_t memory_mb, int four_channels, Image *image, int streamed)
{
  Decoder *d = calloc(1, sizeof(Decoder));
  j_decompress_ptr cinfo;
  jpeg_saved_marker_ptr last;
  JSAMPROW row;
  unsigned int denominator;
  size_t channels, bytes;
  const char *error;

  if (!d)
    return "out of memory";
  if (setjmp(d->jerr.jump)) {
    error = d->jerr.message;
    close_decoder(d);
    return error;
  }
  open_decoder(d, size);
  cinfo = &d->cinfo;
  d->progress.progress_monitor = limit_scans;
  cinfo->progress = &d->progress;
  cinfo->mem->max_memory_to_use = (long)(memory_mb < 2047 ? memory_mb : 2047) * 1048576L;
  jpeg_save_markers(cinfo, JPEG_APP0 + 2, 0xFFFF);
  error = read_header(d, TRUE);
  last = last_marker(cinfo);
  if (!error && !scale_of(cinfo, width, height, &denominator))
    error = "invalid decode options";
  if (!error) {
    cinfo->scale_denom = denominator;
    cinfo->out_color_space = cinfo->jpeg_color_space == JCS_CMYK || cinfo->jpeg_color_space == JCS_YCCK ? JCS_CMYK
                             : four_channels                                                          ? JCS_EXT_RGBA
                             : cinfo->jpeg_color_space == JCS_GRAYSCALE                               ? JCS_GRAYSCALE
                                                                                                      : JCS_EXT_RGB;
    image->layout = cinfo->out_color_space == JCS_GRAYSCALE ? LAYOUT_Y8
                    : cinfo->out_color_space == JCS_CMYK    ? LAYOUT_CMYK8
                    : four_channels                         ? LAYOUT_RGBX8
                                                            : LAYOUT_RGB8;
    channels = cinfo->out_color_space == JCS_GRAYSCALE ? 1 : cinfo->out_color_space == JCS_EXT_RGB ? 3 : 4;
    cinfo->do_fancy_upsampling = TRUE;
    cinfo->dct_method = JDCT_ISLOW;
    bytes = (size_t)width * (streamed ? STRIP_ROWS : height) * channels;
    if (!(image->pixels = malloc(bytes)))
      error = "image is too large";
  }
  if (!error && streamed) {
    jpeg_start_decompress(cinfo);
    read_markers(cinfo, last, image);
    error = cinfo->output_width != width || cinfo->output_height != height ? "invalid decode options" : stream_rows(cinfo, image, width, height, channels);
    if (!error)
      jpeg_finish_decompress(cinfo);
  } else if (!error) {
    jpeg_start_decompress(cinfo);
    while (cinfo->output_scanline < cinfo->output_height) {
      row = image->pixels + (size_t)cinfo->output_scanline * width * channels;
      jpeg_read_scanlines(cinfo, &row, 1);
    }
    read_markers(cinfo, last, image);
    jpeg_finish_decompress(cinfo);
    invert_cmyk(cinfo, image->pixels, bytes);
  }
  close_decoder(d);
  if (!error && !streamed)
    colour_convert(image, (size_t)width * height);
  return error;
}
