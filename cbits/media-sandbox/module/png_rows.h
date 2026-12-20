#ifndef SANDBOX_PNG_ROWS_H
#define SANDBOX_PNG_ROWS_H

#include <stdint.h>
#include "guest.h"

typedef void (*PngRows)(void *context, unsigned char *rows, uint32_t count);

struct scaler;

struct scaler *png_scaler(uint32_t width, uint32_t height, int channels, uint32_t scaled_width, uint32_t scaled_height, unsigned char *out, PngRows rows,
                          void *context);

void png_scaler_row(struct scaler *s, const unsigned char *row, uint32_t y);

void png_scaler_finish(struct scaler *s);

void png_scaler_free(struct scaler *s);

#endif
