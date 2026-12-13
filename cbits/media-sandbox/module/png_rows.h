#ifndef SANDBOX_PNG_ROWS_H
#define SANDBOX_PNG_ROWS_H

#include <stdint.h>
#include "spng.h"

int png_scaled_rows(spng_ctx *ctx, int fmt, unsigned char *out, uint32_t width, uint32_t height);

#endif
