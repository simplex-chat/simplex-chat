#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

extern void hs_init_with_rtsopts(int *argc, char **argv[]);
extern char *chat_prepare_image(const char *path, int fd, const char *options);
extern void *chat_image_open(const char *source, const char *key, const char *nonce, int origin, int max_w, int max_h, int32_t *info);
extern int chat_image_next_frame(void *image, uint8_t *pixels, int row_bytes, int height, int bgra);
extern void chat_image_close(void *image);

static const char *tiny_png = "data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg==";

static double now_us(void)
{
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return t.tv_sec * 1e6 + t.tv_nsec / 1e3;
}

static int by_value(const void *a, const void *b)
{
  const double x = *(const double *)a, y = *(const double *)b;
  return (x > y) - (x < y);
}

static void report(const char *source, const char *phase, double *us, int count)
{
  qsort(us, count, sizeof(*us), by_value);
  printf("PROFILE | %s | %s | %.0f | %.0f | %.0f |\n", source, phase, us[count / 2], us[count * 9 / 10], us[count - 1]);
}

static char *preview_of(const char *path)
{
  char *prepared = chat_prepare_image(path, -1, "{\"picked\":true,\"square\":false,\"previewMaxSize\":14000}");
  char *start = prepared ? strstr(prepared, "\"preview\":\"") : NULL;
  char *end;

  if (!start) {
    fprintf(stderr, "no preview: %s\n", prepared ? prepared : "(null)");
    exit(1);
  }
  start += strlen("\"preview\":\"");
  if (!(end = strchr(start, '"')))
    exit(1);
  *end = 0;
  return start;
}

static void measure(const char *name, const char *source, int origin, int count)
{
  double *open_us = calloc(count, sizeof(double)), *frame_us = calloc(count, sizeof(double));
  double *close_us = calloc(count, sizeof(double)), *total_us = calloc(count, sizeof(double));
  int32_t info[7];
  uint8_t *pixels = NULL;
  size_t capacity = 0;

  for (int i = -20; i < count; i++) {
    const double t0 = now_us();
    void *image = chat_image_open(source, NULL, NULL, origin, 4320, 4320, info);
    const double t1 = now_us();
    const size_t needed = (size_t)info[1] * info[2] * 4;

    if (!image) {
      fprintf(stderr, "%s: status %d\n", name, info[0]);
      exit(1);
    }
    if (needed > capacity) {
      pixels = realloc(pixels, needed);
      capacity = needed;
    }
    const double t2 = now_us();
    const int duration = chat_image_next_frame(image, pixels, info[1] * 4, info[2], 0);
    const double t3 = now_us();
    if (duration < 0) {
      fprintf(stderr, "%s: frame status %d\n", name, duration);
      exit(1);
    }
    chat_image_close(image);
    const double t4 = now_us();
    if (i >= 0) {
      open_us[i] = t1 - t0;
      frame_us[i] = t3 - t2;
      close_us[i] = t4 - t3;
      total_us[i] = (t1 - t0) + (t4 - t2);
    }
  }
  printf("PROFILE | %s | %d x %d, %zu characters |\n", name, info[1], info[2], strlen(source));
  report(name, "chat_image_open", open_us, count);
  report(name, "chat_image_next_frame", frame_us, count);
  report(name, "chat_image_close", close_us, count);
  report(name, "total", total_us, count);
  fflush(stdout);
}

int main(int argc, char **argv)
{
  int rts_argc = 5;
  char *rts_argv[] = {"simplex", "+RTS", "-A4m", "-kc4k", "-xn", NULL};
  char **rts = rts_argv;

  if (argc < 3) {
    fprintf(stderr, "usage: %s <picture> <rounds> [preview|full|tiny|all]\n", argv[0]);
    return 2;
  }
  hs_init_with_rtsopts(&rts_argc, &rts);
  const int count = atoi(argv[2]);
  const char *which = argc > 3 ? argv[3] : "all";
  char *preview = preview_of(argv[1]);
  if (strcmp(which, "all") == 0 || strcmp(which, "preview") == 0)
    measure("preview", preview, 2, count);
  if (strcmp(which, "all") == 0 || strcmp(which, "full") == 0)
    measure("full size", argv[1], 0, count);
  if (strcmp(which, "all") == 0 || strcmp(which, "tiny") == 0)
    measure("1 x 1 PNG", tiny_png, 2, count);
  fflush(stdout);
  _exit(0);
}
