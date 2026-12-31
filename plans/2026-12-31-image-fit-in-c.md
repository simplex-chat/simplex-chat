# Image fit in C

A JPEG preview allocates 6.5 MB and a PNG preview 123 MB in Haskell pixel loops,
and the size flags of the app cores raise the JPEG preview to 29 MB.

## Decisions

| Part | Where |
|---|---|
| size search, JPEG quality bisection, scaling, sharpening, premultiplied alpha, encoding | cbits/image_fit.c, one safe call from `fitImage` |
| display size, kept colour profile, sharpening weights, data URI | Image.hs, as on master |
| quality, bits per pixel of the first width, data URI prefix | Image.hs, passed to the call |
| result | copied into a `ByteString`, the C buffer freed |
| resize | `stbir_resize_region` of JuicyPixels-stbir, with the arguments and limits of `STBIR.resize` |
| JPEG encoding | `jpeg_turbo_encode` of jpeg-turbo, as `encodeRGB` calls it |
| PNG encoding | spng, as `Spng.encodePng` calls it |
| headers | `install-includes` of jpeg-turbo, JuicyPixels-spng and JuicyPixels-stbir, on fork branches pinned here |
| C options | `-O2 -ffp-contract=off -DSPNG_STATIC` |
| `scaleRGB8`, `scaleRGBA8` and their tests | removed; the digests test the scaling |

- A fit runs to its end: `timeout` stops it only after the call returns; no caller of the fit uses `timeout`.
- Errors of the encoders are returned as `Left` with new texts, in place of exceptions;
  only the CLI shows them, in the errors of a profile image file.

The C is the fit of cbits/media-sandbox/module/prepare.c of #8538,
with stb_image_resize 0.97 in place of stb_image_resize2 and spng in place of libpng.

```mermaid
flowchart LR
  R[resizeImage<br>resizeImageDataUri] --> F[fitImage:<br>display size, profile]
  F -->|one safe call| C[image_fit:<br>size search, scale, sharpen, encode]
  C --> S[stbir_resize_region]
  C --> J[jpeg_turbo_encode]
  C --> P[spng encoder]
  F --> U[toDataUri]
```

## Acceptance

| Check | Where |
|---|---|
| master's bytes for 8 images with 7 outputs each, 8 images with a preview and a full-size image (EXIF orientations 2–8, an opaque RGBA PNG), and the halving fallback | `/Image resize/image data/should keep the bytes of each output/`, recorded from master |
| ImageTests | x86-64 Linux, box 1 and CI<br>aarch64 macOS and Linux, a workflow of the fork |
| time, allocation and peak live heap of the JPEG and PNG previews and of the full-size fit; code size | A/B against master, box 1 |

The halving fallback, for the noise image of 300x200 and a JPEG of at most 350 bytes,
logged by a copy of master's `fitSize` and by a build of the C fit with prints to stderr, the same in both:

| Step | Width | Bytes |
|---|---|---|
| search 1–8 | 68, 59, 52, 47, 45, 44, 42, 40 | 432, 420, 417, 365, 365, 366, 381, 379 |
| fallback, from the smallest width 40 | 20 | 349, fits |

## Measured

x86-64, C API, 3 interleaved rounds, the minimum of 7 runs each:

| | master | C fit |
|---|---|---|
| preview of 12,500 bytes from a 140 KB JPEG | 110.4 ms<br>6.54 MB allocated<br>4.11 MB peak live heap<br>22.2 MB maximum RSS | 93.0 ms (−16%)<br>3.49 MB allocated<br>2.84 MB peak live heap<br>20.4 MB maximum RSS |
| preview of 12,500 bytes from a PNG with alpha | 131.7 ms<br>123.1 MB allocated<br>6.65 MB peak live heap<br>28.2 MB maximum RSS | 102.3 ms (−22%)<br>3.66 MB allocated<br>3.14 MB peak live heap<br>22.5 MB maximum RSS |
| image of 255 KB, JPEG | 597.8 ms<br>13.22 MB allocated | 587.5 ms<br>12.61 MB allocated |
| image of 255 KB, PNG | 91.6 ms<br>4.51 MB allocated | 91.8 ms<br>4.53 MB allocated |

Peak live heap: the largest live heap at a collection, with `+RTS -G1 -A1m`;
the C buffers are outside it and inside the maximum RSS.

| Code, x86-64 | master | C fit |
|---|---|---|
| Image.o at `-O2` | 392,504 bytes | 335,564 bytes, and 7,099 bytes of image_fit.o |
| Image.o with the size flags of the app cores | 76,490 bytes | 54,090 bytes, and 7,099 bytes of image_fit.o |
| the CLI | 113,923,208 bytes | 113,870,656 bytes |

With the size flags, the C fit made the JPEG preview in the time and allocation of `-O2`:
93.2 ms and 3.48 MB, measured before the result was copied.

On aarch64, macOS and Linux, master and the C fit give the same bytes for every output;
the JPEG of 10,000 bytes from preview-issue1.png has 9,838 bytes there and 9,837 on x86-64, on master too.
