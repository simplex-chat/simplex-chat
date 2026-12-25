#ifndef SANDBOX_H
#define SANDBOX_H

#include <stddef.h>
#include <stdint.h>

#ifdef _WIN32
#define SANDBOX_HIDDEN
#else
#define SANDBOX_HIDDEN __attribute__((visibility("hidden")))
#endif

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
#define SANDBOX_UNKNOWN_FORMAT (-12)

#define SANDBOX_MESSAGE_SIZE 256

#define SANDBOX_MAX_PIXELS ((1u << 30) - 1)

#define SANDBOX_DISPLAY_SIDE 4320

enum { FORMAT_UNSUPPORTED = 0, FORMAT_JPEG = 1, FORMAT_PNG = 2, FORMAT_WEBP = 3, FORMAT_GIF = 4, FORMAT_BMP = 5, FORMAT_TIFF = 6, FORMAT_UNKNOWN = 7 };

enum { LAYOUT_Y8 = 1, LAYOUT_RGB8 = 2, LAYOUT_RGBA8 = 3, LAYOUT_CMYK8 = 4 };

enum { PLAYBACK_STILL = 0, PLAYBACK_ANIMATION = 1 };

enum { PIXELS_RGBA = 0, PIXELS_BGRA = 1 };

enum { PREPARE_AUTO = 0, PREPARE_JPEG = 1, PREPARE_PNG = 2, PREPARE_DATA_URI = 4 };

#define SANDBOX_DATA_URI_PREFIX 22

enum { PREPARE_SQUARE = 1, PREPARE_FITTED = 2 };

enum { CALL_DISPLAY = 0, CALL_PREPARE = 1, CALL_HEADER = 2 };

enum { INPUT_FILE = 0, INPUT_DIB = 1 };

#define SANDBOX_MAX_PREPARED 2

typedef struct {
  uint64_t memory_limit;
  uint64_t timeout_ns;
  uint64_t header_cpu_ns;
  uint32_t call;
  uint32_t input;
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

typedef struct {
  uint32_t message;
  sandbox_header header;
} sandbox_module_header;

typedef struct {
  uint32_t message;
  sandbox_frames frames;
} sandbox_module_start;

typedef struct {
  uint32_t message;
  uint32_t width;
  uint32_t height;
  uint32_t pixels;
  uint32_t duration;
} sandbox_module_frame;

typedef struct {
  uint32_t message;
  uint32_t format;
  uint32_t bytes;
  uint32_t size;
} sandbox_module_output;

typedef struct {
  uint32_t message;
  uint32_t count;
  sandbox_module_output outputs[SANDBOX_MAX_PREPARED];
} sandbox_module_prepared;

typedef struct sandbox sandbox;

typedef int (*sandbox_reader)(void *context, uint64_t offset, uint8_t *bytes, uint32_t size);

SANDBOX_HIDDEN uint64_t sandbox_now_ns(void);

SANDBOX_HIDDEN int sandbox_open(const uint8_t *data, size_t size, const sandbox_limits *limits, sandbox **session, sandbox_header *header);

SANDBOX_HIDDEN int sandbox_open_reader(sandbox_reader reader, void *context, uint64_t size, const sandbox_limits *limits, sandbox **session,
                                       sandbox_header *header);

SANDBOX_HIDDEN int sandbox_start(sandbox *session, uint32_t box_width, uint32_t box_height, uint32_t playback, uint64_t timeout_ns,
                                 sandbox_frames *frames);

SANDBOX_HIDDEN int sandbox_next(sandbox *session, uint64_t timeout_ns, uint32_t order, uint8_t *pixels, size_t row_bytes, uint32_t height,
                                uint32_t *duration);

SANDBOX_HIDDEN int sandbox_prepare(sandbox *session, uint32_t max_side, uint32_t options, uint32_t count, const sandbox_prepare_request *requests,
                                   uint64_t timeout_ns, sandbox_prepared *prepared);

SANDBOX_HIDDEN void sandbox_close(sandbox *session);

SANDBOX_HIDDEN const char *sandbox_message(const sandbox *session);

SANDBOX_HIDDEN const char *sandbox_status_message(int status);

SANDBOX_HIDDEN uint64_t sandbox_initial_memory(void);

#endif
