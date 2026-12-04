# Pictures shown by the apps from the core's sandbox

The Android, desktop and iOS apps show pictures whose bytes the app did not make from pixels that the core decodes in its WebAssembly sandbox, in place of the platform's decoders.
A picked file in a format that the sandbox does not decode is still decoded by the platform, and the app sends it as the JPEG or PNG that the core makes from its pixels.
On desktop, a pasted or dropped picture that the source app offers only as a bitmap is read as its clipboard bytes by the app's native library and decoded in the sandbox, a Windows bitmap as BMP and a macOS one as TIFF.
It follows [2026-11-28-core-image-sandbox.md](2026-11-28-core-image-sandbox.md), where the core decodes the pictures it resizes in the same sandbox.

## Decisions

| | Decision | Date |
|---|---|---|
| D1 | Pictures, received ones included, are decoded by the core in a sandbox. | 2026-11-26 |
| D2 | The sandbox is wasm2c, in the app process, on every platform. | 2026-11-26 |
| D9 | The deadline of a decode is 10 s. | 2026-11-26 |
| D14 | Two sets of limits, the same for every format: higher for pictures the user picks, lower for pictures from others. | 2026-11-28 |
| D15 | A decode stopped at a limit shows the picture as failed. | 2026-11-28 |
| D16 | Every picture goes through the sandbox, unless its bytes are structurally secure. | 2026-11-28 |
| C3 | On desktop, a picture that the source app offers only as a bitmap is read as its clipboard bytes by the app's native library on Windows and macOS and decoded in the sandbox, which decodes BMP. | 2026-11-28 |
| C3-TIFF | On macOS, a picture that the source app offers only as TIFF is decoded in the sandbox by libtiff, limited to the codecs that macOS apps write. | 2026-12-01 |
| C5 | A picked animation outside the bounds of animations is sent as its file, without resizing. | 2026-11-30 |
| C7 | Animations of 2 to 1,000 frames are played. | 2026-11-30 |

## Pull requests

| Repository | Contents |
|---|---|
| hs-jpeg-turbo | sessions that stay open across frames; animated WebP by libwebp's animation decoder; GIF by Wuffs 0.3.6, the decoder of Chrome 158; BMP by the BMP decoder of Wuffs at the same commit; TIFF by libtiff 4.7.2 with the codecs none, LZW, PackBits, Deflate (zlib's inflate), CCITT RLE, CCITT Group 3, CCITT Group 4, NeXT, SGILog, JPEG and old-style JPEG (the module's libjpeg-turbo), its floating-point samples converted to 8 bits |
| simplex-chat, core | the image API below, with the two limit sets |
| simplex-chat, android and desktop | every picture through the core; one animation player for both; a cache of decoded pictures |
| simplex-chat, ios | every picture through the core; an animation view on the core's frames; a cache of decoded pictures |

```mermaid
flowchart LR
  V["app view"] -->|"open: chat file, picked file or data URI,<br>box in pixels"| API["core image API"]
  API -->|"bytes read and decrypted,<br>limit set of the open"| SB["sandbox session:<br>JPEG, PNG, WebP, GIF, BMP, TIFF"]
  SB -->|"frames at the box size,<br>or above it for JPEG and WebP stills"| API
  API -->|"stills oriented and resized to the box;<br>each frame copied once into the app's bitmap"| BMP["platform bitmap"]
  BMP --> V
  V -->|"next frame, close"| API
```

## Core image API

```c
typedef struct {
  int32_t width;
  int32_t height;
  int32_t frame_count;
  int32_t loop_count;
  int32_t has_alpha;
  int32_t status;
  int32_t colour_profile;
} chat_image_info;

void *chat_image_open_file(const char *path, const char *key, const char *nonce, int max_w, int max_h, chat_image_info *info);
void *chat_image_open_picked_file(const char *path, int max_w, int max_h, chat_image_info *info);
void *chat_image_open_data_uri(const char *uri, int max_w, int max_h, chat_image_info *info);
int chat_image_next_frame(void *image, uint8_t *pixels, int row_bytes, int format);
void chat_image_close(void *image);
void chat_image_bmp_header(const uint8_t *dib, int len, uint8_t *header);
```

- `open_file`: a file of a chat item, decrypted by the core when `key` and `nonce` are given, or the website picture of a link preview; the limits of pictures from others.
- `open_picked_file`: a file that the user picks, pastes, drops or shares to the app, or a wallpaper file; the limits of picked pictures.
- `open_data_uri`: a `data:image/...;base64,` picture of a message, a profile, a link preview or a Markdown file; the limits of pictures from others.
- `width` and `height`: the size of the frames, the picture's size after the EXIF orientation of a still picture, scaled down to fit `max_w` x `max_h` with its aspect ratio.
- `frame_count`: the number of frames of an animation within the bounds of animations, 1 for a still picture; `loop_count`: the number of plays of a GIF animation and the loop count of a WebP animation, 0 for an endless one, 1 for a still picture.
- `has_alpha`: 1 for an animation, a GIF, a BMP, a TIFF and a still picture with an alpha channel.
- `status`: 0 opened; 1 the bytes begin with none of the signatures of JPEG, PNG, GIF, WebP, BMP and TIFF other than BigTIFF; 2 refused or stopped: a box below 1 x 1, a file or data URI that cannot be read or decrypted, a file above the memory limit, or a decode that the sandbox refuses or stops; 3 opened as a still picture of its first frame: a GIF or WebP animation outside the bounds of animations, which the apps send as its file when the user picks it. The handle is NULL unless `status` is 0 or 3.
- `colour_profile`: 1 for an ICC profile with the primaries of Display P3, 0 otherwise; the pixels keep the picture's colours, and the apps tag their bitmaps with the profile.
- `next_frame` writes the next frame, premultiplied, as RGBA (`format` 0) or BGRA (1) rows of `row_bytes`, and returns its duration in milliseconds as the file declares it, 0 for a still picture, or -1 for an error. After the last frame the first follows; a still picture is written again at each call.
- `close` frees the handle. Each function may be called from any thread, with different handles at the same time.
- `bmp_header` writes the 14-byte file header of a BMP file whose remaining `len` bytes are `dib`, a BMP without its file header, as in the Windows clipboard formats CF_DIB and CF_DIBV5. The desktop app writes the header and the DIB of a pasted bitmap into a file, which it opens and sends as a picked file; for a DIB without that header, the core returns status 1.

```mermaid
sequenceDiagram
  participant N as desktop app's native library
  participant A as desktop app
  participant C as core
  N->>A: DIB bytes of the clipboard
  A->>C: chat_image_bmp_header(DIB)
  C-->>A: 14-byte BMP file header
  A->>A: temporary file: header, then DIB
  A->>C: chat_image_open_picked_file, chat_resize_image_file_uri, chat_resize_image_file
```

### Decode size

- A still JPEG is decoded at the smallest DCT scale, 1/8, 1/4 or 1/2, that covers the picture fitted to the box in its EXIF orientation, which the core reads from the file before the decode; when none covers it, at full size.
- A still TIFF is decoded at the picture's size fitted to the box in its orientation, which the core reads from the first directory of the file before the decode.
- A still WebP is decoded at a size that covers the picture fitted to the box in either orientation, because its EXIF is read in the decode.
- PNG, GIF and BMP stills and all animations are decoded at the picture's size fitted to the box.
- A still picture with an EXIF orientation, or decoded above that size, is oriented and resized by the core.

## Limits

| Limit | Pictures the user picks | Pictures from others |
|---|---|---|
| pixels of the picture | 2^28 | 4320 x 4320, the largest picture the apps send |
| file | the memory limit | 128 MiB |
| memory of a decode | 512 MiB in the phone apps, 1024 MiB on desktop | 128 MiB |
| deadline | 10 s each for reading the header, starting the decode and each frame | as picked pictures |
| work budget | 1 Mi, 16 per input byte, and per pixel of the picture and of the frame: JPEG and TIFF 256, PNG, WebP, GIF and BMP 64; for the start and for each frame | as picked pictures |

Animations: canvas sides of at most 4096, a canvas of at most 1920 x 1920 pixels, a file of at most 32 MiB, and 2 to 1,000 frames; any other animation opens as its first frame.

## What users see

| Who | Before | After |
|---|---|---|
| a user shown a picture from others | decoded by the platform | the same picture, decoded in the sandbox |
| a user shown a received image that the sandbox stops or refuses, or that is in another format | the platform's behaviour | the preview with the mark of a failed picture, on iOS a grey rectangle with the mark when the preview is missing; a tap shows that it cannot be shown |
| a user shown a picture from others with more pixels than 4320 x 4320 | shown | the preview with the mark of a failed picture |
| a user shown an animation | played by Coil (Android), Skia (desktop) or SwiftyGif (iOS) | played from the sandbox's frames by the rules of the desktop app on every platform: frames declared at 10 ms or less shown for 100 ms, others for at least 20 ms; a frame decoded in more than 100 ms adds 2 to a debt and any other takes 1 from it, and the animation stops on its frame at a debt of 4, after a frame decoded in more than 1 s, or after a frame error |
| a user shown a Display P3 photo | colour-managed by the platform | colour-managed by the platform, from the core's profile |
| a user shown a photo with an ICC profile other than sRGB and Display P3 | colour-managed by the platform | its colours shown as sRGB |
| a user who picks a picture in another format, such as HEIC on iOS | converted by the platform | converted by the platform after the core's status 1 |
| a user who picks a TIFF picture | decoded by the platform where it decodes TIFF | decoded in the sandbox; refused when the sandbox refuses its layout, such as LZMA or ZSTD compression or floating-point samples of 24 or 64 bits; a BigTIFF, a format that the sandbox does not decode, is converted by the platform after the core's status 1 |
| a user who picks a GIF or WebP animation outside the bounds of animations | sent as its file | sent as its file, after the core's status 3, and shown as its first frame |
| a user who pastes or drops on desktop a picture that the source app offers only as a bitmap | decoded by Java | read as its clipboard bytes and decoded in the sandbox, a Windows bitmap as a BMP file and a macOS one as TIFF; a TIFF of floating-point samples, which macOS writes for an EXR or HDR picture, is converted to 8-bit samples, from linear light to sRGB when its colour profile is linear |

Out of scope: videos, which the platform players play; icons and preset wallpapers that the apps ship; QR codes that the apps draw; photos that the iOS camera returns as pixels; the icon of the Android app that opens a file; decodes in other processes, such as the system share sheet.

## Tests

- hs-jpeg-turbo: every frame of animations made from libwebp's test images and of the GIF test suite, the files of BMP Suite, the TIFF test images of libtiff and the TIFF files that macOS writes for copied images, against native builds of the same decoder sources, in the C harness of its CI; per-frame budget and deadline; still sessions at 4320 x 4320 within 128 MiB; the outputs equal to those of the reference build with the C compilers of the core's Android and iOS builds; sanitizers.
- Core: `/Mobile API Tests/` for each function, each status, both limit sets, animations, colour profiles, BMP and TIFF pictures, the BMP file header of a DIB, and the decode size of JPEG and of TIFF in its orientation; `/Image resize/` for BMP and TIFF pictures resized for sending; both suites for TIFF pictures with Deflate, JPEG or CCITT Group 4 compression and with floating-point samples; the results recorded in tests/fixtures/api for the app tests.
- Apps: desktopTest and SimpleX Unit Tests on the recorded results; desktop-linux and ios-sim with picked pictures and an animation; android-emu with picked pictures, and the 32-bit core and app built.
