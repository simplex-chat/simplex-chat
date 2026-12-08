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
| R5 | Camera RAW files are still sent: the platform converts them after the core's status 1, as HEIC. | 2026-12-04 |
| R3, R4, R30 | JPEGs are decoded past the warnings of libjpeg-turbo, as browsers decode them; of a cut-off JPEG, and of a PNG cut off after its pixels, what was received is shown; Adobe CMYK JPEGs are shown and sent in their colours. | 2026-12-05 |
| R22 | A picked animation beyond the limits of pictures from others is sent as a file attachment, not as a picture. | 2026-12-05 |
| Q4 | The colours of pictures with ICC profiles other than sRGB and Display P3 are converted in the sandbox into the profile that the apps show, sRGB, or Display P3 when the picture's gamut is wider than sRGB. | 2026-12-05 |
| P1 | One pull request per repository: hs-jpeg-turbo #4 for the package, simplex-chat #8315 for the core and the apps. | 2026-12-05 |
| Q9 | At most 5 animations play at once in each app, on every platform; the others show their first frame until a playing one leaves the screen. | 2026-12-06 |
| Q10 | The memory of the iOS share extension is measured on a real iPhone in AWS Device Farm before any change. | 2026-12-06 |
| R11 | Link-preview icons in ICO and SVG wait for the work on link previews after this work is merged. | 2026-12-06 |

## Rules

Rules of 2026-12-04, by which the work is checked:
- Pictures from others are decoded only in the sandbox, within the limits of pictures from others.
- A change of what users see from the current release is decided by its user stories: who is affected, when and how often.
- Camera formats stay supported: the platform converts the picked files of status 1.
- What the apps send is shown by the apps of whoever receives it; a minor deviation is decided by the project owner.
- Each claim has a test that can fail, and a limit is measured before it is set.

## Pull requests

| Repository | Contents |
|---|---|
| hs-jpeg-turbo #4 | sessions that stay open across frames; animated WebP by libwebp's animation decoder; GIF by Wuffs 0.3.6, the decoder of Chrome 158; BMP by the BMP decoder of Wuffs at the same commit; TIFF by libtiff 4.7.2 with the codecs none, LZW, PackBits, Deflate (zlib's inflate), CCITT RLE, CCITT Group 3, CCITT Group 4, NeXT, SGILog, JPEG and old-style JPEG (the module's libjpeg-turbo), its floating-point samples converted to 8 bits; the colours of ICC profiles converted by skcms, the colour library of Chrome 158, into sRGB, Display P3 or the grey of sRGB; JPEGs decoded past the warnings of libjpeg-turbo; the samples of 4-component JPEGs inverted, as Adobe writes them; the pixels of PNGs cut off after them; a frame of an animation after the first that fails to decode, and the frames after it, written as the last frame decoded, so that every loop keeps the frame count of the header; the pixels of a PNG with an ICC profile of more than 8,000,000 bytes, and of a JPEG, PNG or TIFF whose profile does not fit in the memory limit beside them, decoded without the profile; pictures prepared for sending in one sandbox call by the core's resize code ported to C, byte-equal to master's on x86-64 Linux; JPEG and PNG read from their file in parts |
| simplex-chat #8315, core | the image API below, with the two limit sets; pictures prepared in the sandbox in place of the core's resize code |
| simplex-chat #8315, android and desktop | every picture through the core; one animation player for both; a cache of decoded pictures |
| simplex-chat #8315, ios | every picture through the core; an animation view on the core's frames; a cache of decoded pictures |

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
char *chat_image_prepare(const char *path, int share, int max_size, int preview_max_size, int memory_mb);
char *chat_image_prepare_fd(int fd, int share, int max_size, int preview_max_size, int memory_mb);
```

- `open_file`: a file of a chat item, decrypted by the core when `key` and `nonce` are given, or the website picture of a link preview; the limits of pictures from others.
- `open_picked_file`: a file that the user picks, pastes, drops or shares to the app, or a wallpaper file; the limits of picked pictures.
- `open_data_uri`: a `data:image/...;base64,` picture of a message, a profile, a link preview, a Markdown file or an imported theme's wallpaper, in every format that the sandbox decodes; the limits of pictures from others.
- `width` and `height`: the size of the frames, the picture's size after the EXIF orientation of a still picture, scaled down to fit `max_w` x `max_h` with its aspect ratio.
- `frame_count`: the number of frames of an animation within the bounds of animations, 1 for a still picture; `loop_count`: the number of plays of a GIF animation and the loop count of a WebP animation, 0 for an endless one, 1 for a still picture.
- `has_alpha`: 1 for an animation, a GIF, a BMP, a TIFF and a still picture with an alpha channel.
- `status`: 0 opened; 1 the bytes begin with none of the signatures of JPEG, PNG, GIF, WebP, BMP and TIFF other than BigTIFF, or they are a camera RAW file in the structure of TIFF: a Canon CR2 file, or a file whose first directory has the tag DNGVersion or SubIFDs, a NewSubfileType of a reduced image, or the photometric interpretation CFA or LinearRaw, as DNG, NEF, ARW, PEF and other RAW files have; 2 refused or stopped: a box below 1 x 1, a file or data URI that cannot be read or decrypted, a file above the memory limit, or a decode that the sandbox refuses or stops; 3 opened as a still picture of its first frame: a GIF or WebP animation outside the bounds of animations, which the apps send as its file when the user picks it; 4, of `open_picked_file` only, a picture of status 3 beyond the limits of pictures from others, opened as status 3, which the apps send as a file attachment; the core opens a picture of status 3 with the limits of pictures from others only after it closed its open with the limits of picked pictures, so that one of these opens is held at a time. The handle is NULL unless `status` is 0, 3 or 4.
- `colour_profile`: 1 when the ICC profile of the pixels, after the sandbox converted their colours, has the primaries of Display P3, 0 otherwise, for sRGB; the apps tag their bitmaps with the profile, and the core embeds Display P3 in the pictures it makes from such pixels when the profile takes at most a tenth of their size limit.
- `next_frame` writes the next frame, premultiplied, as RGBA (`format` 0) or BGRA (1) rows of `row_bytes` into a buffer of at least (`height` - 1) x `row_bytes` + `width` x 4 bytes, and returns its duration in milliseconds as the file declares it, 0 for a still picture, or -1 for an error; a frame after the first that fails to decode, and each frame after it, is written as the last frame decoded, with duration 0. After the last frame the first follows; a still picture is written again at each call.
- `close` frees the handle, once, after the last `next_frame` of it has returned. Each function may be called from any thread, with different handles at the same time.
- `prepare` decodes a picked file once and returns, as JSON, the picture to send, of at most `max_size` bytes, in base64 (`preparedImage`), and its preview, a data URI of at most `preview_max_size` bytes (`preparedPreview`), or `prepareError`; both are made in the sandbox by the core's resize code of master, ported to C, from the picture halved until both sides are at most 4320, or, with `share` 1, fitted within 2000 as the share extension's thumbnail; `memory_mb`, when above 0, lowers the memory limit of picked pictures. The outputs equal those of `chat_resize_image_file` and `chat_resize_image_file_uri`. `prepare_fd` reads the file of `fd`, as Android opens a picked file, and closes it. Both refuse a file above 512 MB on mobile and 1024 MB on desktop, and a TIFF file above the memory limit before reading it whole; the sandbox reads a JPEG or PNG file from the file as it decodes, and another file whole into its memory; of a TIFF file, the core reads only the header and directory 0, to refuse a camera RAW file; the core reads whole only the input of an `fd` without a size.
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
| memory of a decode, the input included | 512 MiB in the phone apps, 1024 MiB on desktop | 128 MiB |
| deadline | 10 s each for reading the header, starting the decode and each frame | as picked pictures |
| work budget | 1 Mi, 16 per input byte, and per pixel of the picture and of the frame: JPEG and TIFF 256, PNG, WebP, GIF and BMP 64; for the start and for each frame | as picked pictures |

Animations: canvas sides of at most 4096, a canvas of at most 1920 x 1920 pixels, a file of at most 32 MiB, and 2 to 1,000 frames; any other animation opens as its first frame, and a picked one beyond the limits of pictures from others with status 4. At most 5 animations play at once in each app.

The previews that the core makes take the same sets: the limits of picked pictures for a file that the user sends with `/image` of the terminal app, and the limits of pictures from others for a file forwarded with `/imgf`.

## What users see

| Who | Before | After |
|---|---|---|
| a user shown a picture from others | decoded by the platform | the same picture, decoded in the sandbox |
| a user shown a received image that the sandbox stops or refuses, or that is in another format | the platform's behaviour | the preview with the mark of a failed picture, on iOS a grey rectangle with the mark when the preview is missing; a tap shows that it cannot be shown; on desktop, a picture refused in a decode during which the system slept is decoded again, and so is every refused picture shown again after a wake; on iOS, likewise after a return to the foreground |
| a user shown a picture from others with more pixels than 4320 x 4320 | shown | the preview with the mark of a failed picture |
| a user shown an animation | played by Coil (Android), Skia (desktop) or SwiftyGif (iOS) | played from the sandbox's frames by the rules of the desktop app on every platform: frames declared at 10 ms or less shown for 100 ms, others for at least 20 ms; a frame decoded in more than 100 ms adds 2 to a debt and any other takes 1 from it, and the animation stops on its frame at a debt of 4 or after a frame decoded in more than 1 s; a frame after the first that fails to decode, and the frames after it, are shown as the last frame decoded, so that each pass keeps the frame count and a finite loop count is kept; on Android and desktop, the frames before a frame that the core stops at a limit keep playing; on iOS, the animation stops after an error of the first or second frame of a pass, an error of a later frame ends the pass, and the animation is opened again for the next one, its open timed as a frame; a frame decoded while the app entered the background or returned to the foreground is not timed, and a picture refused then is decoded again |
| a user shown more than 5 animations at once, such as a group where members post GIFs | each played | at most 5 play at once in the app; the others show their first frame until a playing one leaves the screen, in the order they wait; an animation covered by the full-screen view, or hidden, stops at once, also during a long frame, and plays again from its first frame once it can be seen |
| a user shown a Display P3 photo | colour-managed by the platform | colour-managed by the platform, from the core's profile |
| a user shown a photo with an ICC profile other than sRGB and Display P3, such as Adobe RGB | colour-managed by the platform | its colours converted in the sandbox into sRGB, or into Display P3 when its gamut is wider than sRGB; these colours, and the profile Display P3 when they are in Display P3, are kept in a picture sent from it; the colours of a PNG with a profile of more than 8,000,000 bytes, and of a JPEG, PNG or TIFF whose profile does not fit in the memory limit beside its pixels, are shown as decoded, without the profile |
| a user shown or sending a JPEG that libjpeg-turbo warns of, such as a Galaxy photo with bytes before a restart marker or a scan header of Samsung's encoder | shown by the platform; sent from the platform's decode | shown and sent from the sandbox's decode past the warnings, as browsers decode it |
| a user shown a cut-off JPEG or PNG | the platform's behaviour | what was received: the blocks of a JPEG without data are grey, the pixels of a PNG cut off after them are shown, and a JPEG cut off before its first scan is refused |
| a user shown or sending an Adobe CMYK JPEG, such as an Illustrator export | shown by the platform; sent nearly black | shown and sent in its colours; a CMYK JPEG written with the inks of other encoders, 0 as no ink, is shown inverted, as in Chrome |
| a user shown a GIF, WebP, BMP or TIFF picture of a data URI, such as a profile picture or a quote | shown by the platform where it decodes the format | decoded in the sandbox on every platform, as JPEG and PNG; on Android and desktop, laid out at the size read from its header until it is decoded, as JPEG and PNG; a picture of a data URI whose size cannot be read is laid out at the size of the error picture, and drawn as the error picture when it is refused |
| a user who shares to SimpleX from another iOS app | the chats listed once the platform decoded the pictures of all of them | the chats listed at once; the picture of each chat decoded in the sandbox when its row is shown |
| a user who picks a picture in another format, such as HEIC on iOS | converted by the platform | converted by the platform after the core's status 1 |
| a user who picks, pastes or shares a camera RAW file, such as a DNG, NEF, ARW, CR2 or PEF | converted by the platform | converted by the platform after the core's status 1, as HEIC |
| a user who picks a TIFF picture | decoded by the platform where it decodes TIFF | decoded in the sandbox; refused when the sandbox refuses its layout, such as LZMA or ZSTD compression or floating-point samples of 24 or 64 bits; a BigTIFF, a format that the sandbox does not decode, is converted by the platform after the core's status 1 |
| a user who picks a GIF or WebP animation outside the bounds of animations | sent as its file | sent as its file, after the core's status 3, and shown as its first frame |
| a user who picks a GIF or WebP animation beyond the limits of pictures from others, such as a canvas of more than 4320 x 4320 pixels or a file of more than 128 MiB | sent as its file, played by the platform | sent as a file attachment, after the core's status 4, and shown as its first frame before it is sent |
| a user who opens a Markdown file with pictures on iOS | its JPEG and PNG pictures shown, within the pixel budget of a file | at most 100 of them shown, within the same budget, the opaque ones re-encoded as JPEG and the others as PNG |
| a user who imports a theme whose wallpaper is beyond the limits of pictures from others | imported | not imported, on every platform |
| a user who pastes a link whose website picture is beyond the limits of pictures from others, such as a camera photo of more than 4320 x 4320 pixels | a link preview with the picture | the message without a link preview; link previews are changed after this work |
| a user who pastes a link whose page has no og:image picture and only ICO or SVG icons, or a link to an ICO, AVIF or HEIC picture | a link preview with the picture where the platform decodes its format | the message without a link preview; of a page's icons, the first one in neither ICO nor SVG is taken |
| a user of the terminal app who forwards a picture with `/imgf` | its preview made from the picture | its preview made within the limits of pictures from others, or the app's fixed preview of a picture beyond them |
| a user who picks, pastes or takes with the Android camera a still picture to send | its file and its preview resized by the core's Haskell code, each from its own decode | both prepared in the sandbox from one decode, when the picture is added, by master's resize code ported to C: the same bytes on Linux x86-64 for the pictures of the tests; a picture that the core does not prepare is sent from the platform's bitmap, as before |
| a user who shares a still picture to SimpleX from another iOS app | decoded by ImageIO as a thumbnail within 2000 pixels, re-encoded and resized by the core | prepared in the sandbox from its file, fitted within 2000 pixels as ImageIO's thumbnail, within the memory that iOS leaves to the extension less 16 MiB; a picture that does not fit in it is refused with an error, where the extension was closed by iOS; HEIC and camera RAW files are converted by the platform, as before |
| a user who pastes or drops on desktop a picture that the source app offers only as a bitmap | decoded by Java | read as its clipboard bytes and decoded in the sandbox, a Windows bitmap as a BMP file and a macOS one as TIFF; a TIFF of floating-point samples, which macOS writes for an EXR or HDR picture, is converted to 8-bit samples, from linear light to sRGB when its colour profile is linear |

Decoded by the platform in the app process: picked, pasted and shared files of status 1, such as HEIC and camera RAW files, converted before they are sent; videos, which the platform players play, on desktop by libVLC in the app process; icons and preset wallpapers that the apps ship; QR codes that the apps draw; photos that the iOS camera returns as pixels; the icon of the Android app that opens a file. Out of scope: decodes in other processes, such as the system share sheet.

## Tests

- hs-jpeg-turbo: every frame of animations made from libwebp's test images and of the GIF test suite, the files of BMP Suite, the TIFF test images of libtiff and the TIFF files that macOS writes for copied images, against native builds of the same decoder sources, in the C harness of its CI; per-frame budget and deadline; still sessions at 4320 x 4320 within 128 MiB; the outputs equal to those of the reference build with the C compilers of the core's Android and iOS builds; sanitizers.
- Core: `/Mobile API Tests/` for each function, each status, both limit sets, the pixel limit of pictures from others in every format, a picture within that limit above their memory limit, animations, a GIF frame that fails to decode, picked animations of status 4, colour profiles, BMP and TIFF pictures, the BMP file header of a DIB, and the decode size of JPEG and of TIFF in its orientation; `/Image resize/` for BMP and TIFF pictures resized for sending, JPEGs past the warnings of libjpeg-turbo and cut off, PNGs cut off after their pixels, and JPEG, PNG and TIFF pictures whose colour profile does not fit in the memory limit; both suites for TIFF pictures with Deflate, JPEG or CCITT Group 4 compression and with floating-point samples, for camera RAW files, a DNG and a NEF of raw.pixls.us and TIFF files with each tag and with the header of camera RAW files, for Adobe CMYK JPEGs and for colours converted from other profiles; a chat test for the preview of a forwarded picture; the results recorded in tests/fixtures/api for the app tests, data URIs of every format, a DNG and an animation of status 4 included.
- Apps: desktopTest and SimpleX Unit Tests on the recorded results, with the list of the sites where the Android and desktop apps decode pictures with the platform; desktop-linux and ios-sim with picked pictures and an animation, desktop-linux also with pasted ones; android-emu with pictures picked in Google Photos and in the system photo picker, in messages and as group pictures, a picture whose file name is an emoji, and the 32-bit core and app built; on desktop and Android, the colour of the previews of pictures of one colour, and the memory of 10, 20 and 40 animations open at the bounds of animations; desktop-linux also with the memory of a picked animation outside the bounds, which the core opens once at a time, and with the JNI functions of the desktop app on a fake JNIEnv; desktopTest and SimpleX Unit Tests with at most 5 animations playing at once, in the player of the Android and desktop apps and in that of iOS; SimpleX SE Tests with the chats of the iOS share sheet listed before their pictures are decoded, on the recorded chat list.
- Before a release: a bitmap copied on Windows from another app, such as Paint, is pasted and sent, as CI tests the clipboard of Windows only by an emulation on X11.
