#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "sandbox.h"

#define TIMEOUT_NS ((uint64_t)60000000000)
#define HEADER_CPU_NS ((uint64_t)50000000)
#define SMALL_BOX 128
#define SHARE_SIDE 2000
#define FILE_BYTES ((uint32_t)262144)
#define DATA_URI_BYTES 14000
#define PLAYED_FRAMES 8
#define MAX_ANIMATION_FRAMES 1000
#define MAX_ANIMATION_SIDE 4096
#define MAX_ANIMATION_PIXELS ((uint64_t)1920 * 1920)
#define MAX_ANIMATION_BYTES ((size_t)32 << 20)

typedef struct {
  uint64_t memory_mb;
  uint64_t max_pixels;
  size_t max_file_bytes;
} Limits;

static const Limits others = {128, (uint64_t)SANDBOX_DISPLAY_SIDE * SANDBOX_DISPLAY_SIDE, (size_t)128 << 20};

static const Limits previews = {40, (uint64_t)2048 * 2048, 65536};

static unsigned headers_read, pictures_decoded, pictures_prepared;

static int open_input(const uint8_t *data, size_t size, const Limits *limits, uint32_t call, sandbox **session, sandbox_header *header)
{
  const sandbox_limits call_limits = {limits->memory_mb << 20, TIMEOUT_NS, HEADER_CPU_NS, call, INPUT_FILE};
  int status;

  *session = NULL;
  status = sandbox_open(data, size, &call_limits, session, header);
  if (status == 0 && (uint64_t)header->width * header->height > limits->max_pixels)
    status = SANDBOX_MEMORY_LIMIT;
  return status;
}

static int read_header(const uint8_t *data, size_t size, const Limits *limits)
{
  sandbox *session;
  sandbox_header header;
  const int status = open_input(data, size, limits, CALL_HEADER, &session, &header);

  sandbox_close(session);
  return status == 0;
}

static int animated(const sandbox_header *header, size_t size)
{
  return header->frames >= 2 && header->frames <= MAX_ANIMATION_FRAMES && header->width <= MAX_ANIMATION_SIDE && header->height <= MAX_ANIMATION_SIDE &&
         (uint64_t)header->width * header->height <= MAX_ANIMATION_PIXELS && size <= MAX_ANIMATION_BYTES;
}

static int decode(const uint8_t *data, size_t size, const Limits *limits, uint32_t box)
{
  sandbox *session;
  sandbox_header header;
  sandbox_frames frames;
  uint8_t *pixels = NULL;
  uint32_t playback = PLAYBACK_STILL, duration, frame = 0, count = 0;

  if (open_input(data, size, limits, CALL_DISPLAY, &session, &header) == 0) {
    playback = animated(&header, size) ? PLAYBACK_ANIMATION : PLAYBACK_STILL;
    if (sandbox_start(session, box, box, playback, TIMEOUT_NS, &frames) == 0 && (pixels = malloc((size_t)frames.width * frames.height * 4)))
      count = playback == PLAYBACK_ANIMATION ? PLAYED_FRAMES : 1;
    for (frame = 0; frame < count && sandbox_next(session, TIMEOUT_NS, PIXELS_RGBA, pixels, (size_t)frames.width * 4, frames.height, &duration) == 0;
         frame++)
      ;
  }
  free(pixels);
  sandbox_close(session);
  return count > 0 && frame == count;
}

static int prepare(const uint8_t *data, size_t size, const Limits *limits, uint32_t max_side, uint32_t options)
{
  static const sandbox_prepare_request requests[SANDBOX_MAX_PREPARED] = {{PREPARE_AUTO, FILE_BYTES}, {PREPARE_AUTO | PREPARE_DATA_URI, DATA_URI_BYTES}};
  sandbox *session;
  sandbox_header header;
  sandbox_prepared prepared[SANDBOX_MAX_PREPARED];
  int status = open_input(data, size, limits, CALL_PREPARE, &session, &header);

  if (status == 0)
    status = sandbox_prepare(session, max_side, options, SANDBOX_MAX_PREPARED, requests, TIMEOUT_NS, prepared);
  sandbox_close(session);
  return status == 0;
}

static void run(const uint8_t *data, size_t size, const Limits *limits)
{
  if (size > limits->max_file_bytes)
    return;
  headers_read += read_header(data, size, limits);
  pictures_decoded += decode(data, size, limits, SANDBOX_DISPLAY_SIDE);
  pictures_decoded += decode(data, size, limits, SMALL_BOX);
  pictures_prepared += prepare(data, size, limits, SANDBOX_DISPLAY_SIDE, 0);
  pictures_prepared += prepare(data, size, limits, SHARE_SIDE, PREPARE_FITTED | PREPARE_SQUARE);
}

#ifdef FUZZER
int LLVMFuzzerTestOneInput(const uint8_t *data, size_t size)
{
  run(data, size, &others);
  run(data, size, &previews);
  return 0;
}
#else
static uint8_t *read_file(const char *path, size_t *size)
{
  FILE *file = fopen(path, "rb");
  uint8_t *data = NULL;
  long length;

  if (file && fseek(file, 0, SEEK_END) == 0 && (length = ftell(file)) >= 0 && fseek(file, 0, SEEK_SET) == 0 &&
      (data = malloc((size_t)length)) && fread(data, 1, (size_t)length, file) == (size_t)length)
    *size = (size_t)length;
  else {
    free(data);
    data = NULL;
  }
  if (file)
    fclose(file);
  return data;
}

int main(int argc, char **argv)
{
  uint8_t *data;
  size_t size = 0;
  int i, read = 0;
  const uint64_t start = sandbox_now_ns();
  const char *minimum;

  for (i = 1; i < argc; i++) {
    printf("%s\n", argv[i]);
    fflush(stdout);
    if (!(data = read_file(argv[i], &size))) {
      fprintf(stderr, "cannot read %s\n", argv[i]);
      return 1;
    }
    run(data, size, &others);
    run(data, size, &previews);
    free(data);
    read++;
  }
  printf("%d inputs in %.1f s: %u headers read, %u pictures decoded, %u prepared\n", read, (double)(sandbox_now_ns() - start) / 1e9, headers_read,
         pictures_decoded, pictures_prepared);
  if ((minimum = getenv("MIN_DECODED")) && pictures_decoded < strtoul(minimum, NULL, 10)) {
    fprintf(stderr, "fewer than %s pictures decoded\n", minimum);
    return 1;
  }
  return 0;
}
#endif
