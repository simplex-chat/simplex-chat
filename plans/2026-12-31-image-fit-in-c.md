# Image fit in C

A JPEG preview allocates 6.5 MB and a PNG preview 123 MB in Haskell pixel loops,
and the size flags of the app cores raise the JPEG preview to 29 MB.

## Decisions

| Part | Where |
|---|---|
| size search, JPEG quality bisection, scaling, sharpening, premultiplied alpha, encoding | cbits/image_fit.c, one safe call from `fitImage` |
| display size, kept colour profile, sharpening weights, data URI | Image.hs, as on master |
| resize | `stbir_resize_region` of JuicyPixels-stbir, with the arguments and limits of `STBIR.resize` |
| JPEG encoding | `jpeg_turbo_encode` of jpeg-turbo, as `encodeRGB` calls it |
| PNG encoding | spng, as `Spng.encodePng` calls it |
| headers | `install-includes` of jpeg-turbo, JuicyPixels-spng and JuicyPixels-stbir, on fork branches pinned here |
| C options | `-O2 -ffp-contract=off -DSPNG_STATIC` |
| `scaleRGB8`, `scaleRGBA8` | wrappers of the C scaling, for the tests |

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
| master's bytes for 5 images and 7 outputs each | `/Image resize/image data/should keep the bytes of each output/`, recorded from master |
| ImageTests | x86-64 Linux, box 1 and CI |
| time, allocation and peak live heap of the JPEG and PNG previews and of the full-size fit; code size | A/B against master, box 1 |
