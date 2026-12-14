#ifndef SANDBOX_H
#define SANDBOX_H

#include <stddef.h>
#include <stdint.h>

#define SANDBOX_TRAP (-1)
#define SANDBOX_INVALID_OUTPUT (-2)
#define SANDBOX_OUT_OF_MEMORY (-3)
#define SANDBOX_INVALID_ARGUMENT (-4)
#define SANDBOX_DEADLINE (-6)
#define SANDBOX_DECODER (-7)
#define SANDBOX_MEMORY_LIMIT (-8)
#define SANDBOX_INPUT (-9)
#define SANDBOX_SIGNAL_HANDLER (-10)
#define SANDBOX_UNSUPPORTED (-11)

#define SANDBOX_MESSAGE_SIZE 256

enum { FORMAT_JPEG = 1, FORMAT_PNG = 2, FORMAT_WEBP = 3, FORMAT_GIF = 4, FORMAT_BMP = 5, FORMAT_TIFF = 6 };

enum { LAYOUT_Y8 = 1, LAYOUT_RGB8 = 2, LAYOUT_RGBA8 = 3, LAYOUT_CMYK8 = 4 };

enum { PLAYBACK_STILL = 0, PLAYBACK_ANIMATION = 1 };

enum { PIXELS_RGBA = 0, PIXELS_BGRA = 1 };

enum { PREPARE_AUTO = 0, PREPARE_JPEG = 1, PREPARE_PNG = 2, PREPARE_DATA_URI = 4 };

enum { PREPARE_SQUARE = 1, PREPARE_FITTED = 2 };

enum { CALL_DISPLAY = 0, CALL_PREPARE = 1 };

#define SANDBOX_MAX_PREPARED 2

typedef struct {
  uint64_t memory_limit;
  uint64_t deadline_ns;
  uint32_t call;
} sandbox_limits;

typedef struct {
  uint32_t format;
  uint32_t width;
  uint32_t height;
  uint32_t frames;
  uint32_t loops;
  uint32_t orientation;
} sandbox_header;

typedef struct {
  uint32_t width;
  uint32_t height;
  const uint8_t *pixels;
  uint32_t layout;
  const uint8_t *icc;
  uint32_t icc_size;
  const uint8_t *exif;
  uint32_t exif_size;
} sandbox_image;

typedef struct {
  uint32_t alpha;
  uint32_t profile;
  uint32_t width;
  uint32_t height;
} sandbox_frames;

typedef struct {
  uint32_t request;
  uint32_t max_size;
} sandbox_prepare_request;

typedef struct {
  uint32_t format;
  const uint8_t *bytes;
  uint32_t size;
  char message[SANDBOX_MESSAGE_SIZE];
} sandbox_prepared;

typedef struct sandbox sandbox;

typedef int (*sandbox_reader)(void *context, uint64_t offset, uint8_t *bytes, uint32_t size);

uint64_t sandbox_now_ns(void);

int sandbox_open(const uint8_t *data, size_t size, const sandbox_limits *limits, sandbox **session, sandbox_header *header);

int sandbox_open_reader(sandbox_reader reader, void *context, uint64_t size, const sandbox_limits *limits, sandbox **session, sandbox_header *header);

int sandbox_decode(sandbox *session, uint32_t box_width, uint32_t box_height, uint64_t deadline_ns, sandbox_image *image);

int sandbox_start(sandbox *session, uint32_t box_width, uint32_t box_height, uint32_t playback, uint64_t deadline_ns, sandbox_frames *frames);

int sandbox_next(sandbox *session, uint64_t deadline_ns, uint32_t order, uint8_t *pixels, size_t row_bytes, uint32_t *duration);

int sandbox_prepare(sandbox *session, uint32_t max_side, uint32_t options, uint32_t count, const sandbox_prepare_request *requests, uint64_t deadline_ns,
                    sandbox_prepared *prepared);

void sandbox_rewind(sandbox *session);

void sandbox_close(sandbox *session);

const char *sandbox_message(const sandbox *session);

uint64_t sandbox_initial_memory(void);

int sandbox_load(const sandbox_limits *limits, uint32_t address, uint32_t *value, char *message);

int sandbox_spin(const sandbox_limits *limits, char *message);

int sandbox_tree(const sandbox_limits *limits, uint32_t depth, uint32_t *value, char *message);

int sandbox_grow(const sandbox_limits *limits, uint32_t iterations, uint32_t *pages, char *message);

int sandbox_trap_after_failures(const sandbox_limits *limits, const uint8_t *data, size_t size, char *message);

int sandbox_read_header(const sandbox_limits *limits, uint32_t address, const uint8_t *data, uint32_t length, sandbox_header *header, char *message);

int sandbox_read_output(const sandbox_limits *limits, uint32_t size, uint32_t format, uint32_t width, uint32_t height, uint32_t address,
                        const uint8_t *data, uint32_t length, char *message);

int sandbox_read_start(const sandbox_limits *limits, uint32_t width, uint32_t height, uint32_t address, const uint8_t *data, uint32_t length,
                       char *message);

int sandbox_read_frame(const sandbox_limits *limits, uint32_t width, uint32_t height, uint32_t address, const uint8_t *data, uint32_t length,
                       char *message);

int sandbox_load_replaced(const sandbox_limits *limits, uint32_t replaced, char *message);

#endif
