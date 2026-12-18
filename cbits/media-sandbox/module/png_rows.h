#ifndef SANDBOX_PNG_ROWS_H
#define SANDBOX_PNG_ROWS_H

#include <stdint.h>
#include "guest.h"
#include "spng.h"

typedef void (*PngRows)(void *context, unsigned char *rows, uint32_t count);

int png_scaled_rows(spng_ctx *ctx, int fmt, unsigned char *out, uint32_t width, uint32_t height, PngRows rows, void *context);

#endif
