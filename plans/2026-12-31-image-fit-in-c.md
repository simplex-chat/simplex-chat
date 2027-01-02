# Image fit in C

A JPEG preview allocates 6.5 MB and a PNG preview 123 MB in Haskell pixel loops,
and the size flags of the app cores raise the JPEG preview to 29 MB.
At 4000×3000 with the size flags, the EXIF orientation of a photo takes 1.1 s and 5.8 GB of allocation,
and the conversion of an opaque RGBA PNG, such as a screenshot, to RGB for its JPEG preview 1.3 s and 7.1 GB.

## Decisions

| Part | Where |
|---|---|
| size search, JPEG quality bisection, scaling, sharpening, premultiplied alpha, encoding | cbits/image_fit.c, one safe call from `fitImage` |
| alpha removal of an RGBA image fitted to JPEG | `image_fit`, from the channel count of its input |
| EXIF orientation | `image_orient`, one safe call from `orientImage` |
| alpha scan of `imageFormat` | `image_opaque`, one safe call from `alphaFormat` |
| calls of `image_orient` and `image_opaque` | `unsafeDupablePerformIO`, as both read only the immutable pinned pixels |
| display size, kept colour profile, data URI | Image.hs, as on master |
| sharpening weights | C, from sigma 0.6 by master's expression and summation order |
| quality, bits per pixel of the first width, data URI prefix | Image.hs, passed to the call |
| result | copied into a `ByteString`, the C buffer freed |
| resize | `stbir_resize_region` of JuicyPixels-stbir, with the arguments and limits of `STBIR.resize` |
| JPEG encoding | `jpeg_turbo_encode` of jpeg-turbo, as `encodeRGB` calls it |
| PNG encoding | spng, as `Spng.encodePng` calls it |
| headers | `install-includes` of jpeg-turbo, JuicyPixels-spng and JuicyPixels-stbir, on fork branches pinned here |
| C options | `-O2 -ffp-contract=off -DSPNG_STATIC` |
| cbits in CI | `cbits/**` beside `src/**` in the change globs, core artifact names and cache keys; ios-core scope; Docker contexts that build the library |
| `scaleRGB8`, `scaleRGBA8` | `image_scale`, exported, the scaling of every fitted size;<br>master's scaling tests call it through test-suite bindings of these names |

- A fit runs to its end: `timeout` stops it only after the call returns; no caller of the fit uses `timeout`.
- Errors of the encoders are returned as `Left` with new texts, in place of exceptions;
  only the CLI shows them, in the errors of a profile image file.

The C is the fit of cbits/media-sandbox/module/prepare.c of #8538,
with stb_image_resize 0.97 in place of stb_image_resize2 and spng in place of libpng.

```mermaid
flowchart LR
  R[resizeImage<br>resizeImageDataUri] --> F[fitImage:<br>display size, profile]
  F -->|one safe call| C[image_fit:<br>size search, encode]
  C -->|each scaled size| SC[image_scale:<br>premultiply, resize, sharpen]
  T[ImageTests:<br>scaleRGB8, scaleRGBA8] -->|foreign import| SC
  SC --> S[stbir_resize_region]
  C --> J[jpeg_turbo_encode]
  C --> P[spng encoder]
  F --> U[toDataUri]
  D[decodeResizable] -->|one safe call| O[image_orient]
  I[imageFormat] -->|one safe call| Q[image_opaque]
```

## Acceptance

| Check | Where |
|---|---|
| master's bytes for 8 images with 7 outputs each, 8 images with a preview and a full-size image (EXIF orientations 2–8, an opaque RGBA PNG), and the halving fallback | `testOutputDigests` of 76b36394f1, recorded from master, removed after it |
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

The C loops, x86-64, 4000×3000 images, the C fit before and after them,
the fastest of 3 interleaved rounds, each the fastest of 5 measurements, the rounds within 1% of each other:

| | before, `-O2` | after, `-O2` | before, size flags | after, size flags |
|---|---|---|---|---|
| decode of a JPEG with EXIF orientation 6 | 246 ms<br>72.1 MB allocated | 238 ms<br>72.0 MB | 1,336 ms<br>5,832 MB | 230 ms<br>72.0 MB |
| preview of 12,500 bytes from an opaque RGBA PNG | 1,874 ms<br>7,140 MB | 618 ms<br>11 KB | 1,878 ms<br>7,140 MB | 621 ms<br>11 KB |
| `imageFormat` of that PNG | 7.8 ms | 5.8 ms | 23.7 ms | 5.8 ms |
| preview of 12,500 bytes from the oriented JPEG, a path these loops leave unchanged | 790 ms | 838 ms | 789 ms | 847 ms |

The 72 MB are the decoded and the oriented image.
The path of the last row runs the same code before and after, so its difference is between builds:
in the build before the opaque check of one test per pixel, it took 788 ms, and the preview from the PNG 593 ms.
