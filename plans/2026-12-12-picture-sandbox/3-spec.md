# Pictures decoded in a sandbox: specification

Part 3 of the plan, for the agents who implement it and for code reviewers. Part 1:
[1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md).

Line numbers are of master e574221e16.
Kotlin paths start at `apps/multiplatform/common/src/`, iOS paths at `apps/ios/`.

## 1. Types

The core's API over the sandbox, the module `Simplex.Chat.Picture` over the host's C calls:

```haskell
data Input
  = InputBytes ByteString
  | InputHandle Handle -- a descriptor is read through fdToHandle
  | InputFile FilePath -- a chat file, opened and closed by the module
  | InputEncrypted FilePath CryptoFileArgs -- an encrypted chat file, decrypted as it is read
  | InputReader Word64 (Word64 -> Ptr Word8 -> Int -> IO Bool) -- the size, and a read of n bytes at an offset
  | InputDIB Input -- a DIB of the Windows clipboard; the module writes the 14 bytes of its BMP file header

data Limits = Limits {maxPixels :: Int, maxFileBytes :: Int64, memoryMB :: Int, displayTime :: TimeLimit, prepareTime :: TimeLimit}

data TimeLimit = TimeLimit {baseMs :: Double, msPerMegapixel :: Double, maxMs :: Double}

pickedLimits :: Limits -- 2^28 pixels; maxDecodeMemoryMB, as master's (512 MiB on phones, 1024 MiB on desktop), for the file and the memory
othersLimits :: Limits -- 4320 × 4320 pixels; 128 MiB for the file and the memory
previewLimits :: Limits -- 2048 × 2048 pixels; 64 KiB for the file; 40 MiB for the memory; previews and Markdown pictures from others

data Opened
  = OpenedStill
  | OpenedAnimation
  | OpenedFirstFrame -- an animation outside the bounds of animations
  | OpenedBeyondOthers -- an animation beyond othersLimits by its pixels, file size or memory estimate (a received one only by the estimate), opened as OpenedFirstFrame

data Failure = FUnsupported | FUnknownFormat String | FTooLarge | FRefused String | FTransient String -- FUnknownFormat: another signature of no decoded format; FTransient: not the picture's (R6)

-- the box and the outputs are PrepareBox (HalvedWithin 4320, master's display size; FittedWithin 2000, the share
-- extension's) and PrepareOutput

open :: Limits -> Input -> (Int, Int) -> IO (Either Failure (Opened, Frames))
framesSize :: Frames -> (Int, Int) -- after the EXIF orientation; the decode size that the sandbox computes from the box (§6.1, readers)
framesHeader :: Frames -> ImageHeader -- format, size, frame count, loop count (0 for an endless animation), orientation
uprightSize :: ImageHeader -> (Int, Int) -- the size after the EXIF orientation: the stored media size, and chat_image_open's with a box of 0 × 0
framesAlpha :: Frames -> Bool
framesProfile :: Frames -> ColourProfile -- of the pixels after the colour conversion
nextFrame :: Frames -> PixelFormat -> Ptr Word8 -> Int -> Int -> IO (Either Failure Int) -- row bytes and rows of the buffer; the frame's duration in ms
closeFrames :: Frames -> IO ()
prepare :: Limits -> Input -> PrepareBox -> Bool -> (Opened -> [PrepareOutput]) -> IO (Either Failure (Opened, [Either String ByteString])) -- Bool: square
```

`open` and `prepare` share one sequence, `withSession`: the input, the call's limits, the header and its pixel check.
Master's Image.hs is renamed into the test suite as master's reference; it imports `ColourProfile`, `maxDisplaySide` and
`maxDecodeMemoryMB` from `Simplex.Chat.Picture`, which defines them with master's values.
The command `SendImage` carries its `Limits`: `pickedLimits` for `/img`, `othersLimits` when `ForwardImage` sends it.
The host's test calls are compiled only into the test suite, from cbits/media-sandbox/host-tests.c, except `host_fail_next_worker_set` in host.c,
which makes the next new worker fail to store itself.

Deadlines, of each sandbox call from when a host thread takes it, by the call, the limits and the pixels of the header,
at most `maxMs`; each `TimeLimit`, and every other time limit of this section, is the number for a normal phone, and
`timeoutNs` multiplies each time limit that the host gets by `slowPhoneFactor`: 1.5 in 32-bit builds, today Android
armv7a, where GHC's `Int` has 32 bits, and 1 in other builds (ep, 25 Dec):

| Call | `othersLimits` | `pickedLimits` | `previewLimits` |
|---|---|---|---|
| reading the header (`chat_image_open` with a box of 0 × 0): of an input up to 64 KiB, 50 ms of its host thread's CPU time in the module, `header_cpu_ns` of `sandbox_limits`, set by `withCallLimits`; the call, `baseMs` of `displayTime`, and for a file's first 16 KB in each set that of the core's file read, `displayTime` of `mediaLimits` of `fileMediaTimeoutMs` (D35) | 1 s | 2 s | 50 ms |
| `open` (the header within `baseMs`, then the start) and each `nextFrame`: `displayTime` | 1 s + 0.15 s per megapixel, at most 5 s | 2 s + 0.25 s per megapixel, at most 40 s | 50 ms |
| `prepare` (the header within `baseMs`, then the prepare): `prepareTime` | 2 s + 0.3 s per megapixel, at most 10 s | 4 s + 0.5 s per megapixel, at most 60 s | 50 ms |

`chat_image_open` opens a preview from others or a picture in a received Markdown file (`origin` 2) with `previewLimits`, refusing one over 64 KiB before it is read; a data URI of origin 0, such as a theme's picture, with `othersLimits`.

A media size read: a preview 5 ms, a file's first 16 KB 20 ms, of wall time from when a host thread takes the call,
each with `othersLimits`, 16 KB of input and that time as `displayTime`; `ChatConfig`'s
`previewMediaTimeoutMs` and `fileMediaTimeoutMs`, 10 s in the chat tests; the apps' size read of a file, `chat_image_open`
in a box of 0 × 0, reads the same 16 KB within the same time. A read that fails, ends past its time or
throws leaves no size; a failed update of the item's size is reported as an error, and the completion event carries
the item as it was.

Media sizes, on chat items (Messages.hs):

```haskell
data CIMedia = CIMedia {width :: Int, height :: Int, sizeFrom :: CIMediaSize} -- upright pixels, after the EXIF orientation
data CIMediaSize = CIMSPreview | CIMSFile -- JSON "preview" | "file"
ChatItem {..., media :: Maybe CIMedia} -- omitted from JSON when Nothing
```

Image, video and link items have their preview's size, measured when they are received or sent and when an edit
changes the picture their size was read from (section 3), after the app opts in with `/_start ... media_sizes=on`,
from a data URI of type jpg or png whose bytes start with that format's signature;
an image's file replaces it with the size from the file's first 16 KB, when
the file is received or when the item is sent. The iOS notification extension does not opt in, as on master (ep, 23 Dec,
Y33 A): an item it receives has no `media`. Loading a chat measures nothing; the apps size the box of a shown item
without the file's size in `media` by the flow of section 3, the size of a picture's, a video's or a link preview's box
(ep, 25 Dec). A WebP's header is read from a prefix with `WebPDemuxPartial`, once its canvas is parsed,
with one frame when the prefix ends before its first image; a WebP whose EXIF chunk lies past the prefix keeps the
preview's size. Decodes need the whole WebP (`WebPDemux`).

Animations within these bounds are played: sides of at most 4096, at most 1920 × 1920 pixels, a file of at most
32 MiB, 2 to 1,000 frames.

## 2. State machines

A sandbox call, in the host:

```mermaid
stateDiagram-v2
  [*] --> Waiting: request from any thread
  Waiting --> Running: a host thread is free, for a prepare one of its 2; deadline armed
  Running --> Done: outputs copied and size-checked
  Running --> Refused: memory limit
  Running --> Refused: watchdog at the deadline
  Running --> Refused: trap, guard-page fault, call depth limit
  Running --> Refused: invalid input
  Running --> Unsupported: a HEIC/HEIF or camera RAW signature, a TIFF matched as camera RAW (ep, 24 Dec, S1 b)
  Running --> UnknownFormat: another signature of no decoded format, a BigTIFF included (ep, 24 Dec, S1 b)
  Running --> Failed: the host's memory, a replaced signal handler, a read of the input
  Done --> [*]
  Refused --> [*]
  Unsupported --> [*]
  UnknownFormat --> [*]
  Failed --> [*]
```

| State | Owner | Exit |
|---|---|---|
| Waiting | the caller's thread, blocked | a host thread takes the request |
| Running | a host thread with an 8 MiB stack, which holds wasm2c's call depth limit of 128 | the module returns, traps, or the watchdog interrupts it |
| Done, Refused, Unsupported | the caller's thread | the result is returned |
| UnknownFormat | the caller's thread | `FUnknownFormat` returned: `unknownFormat` from `chat_prepare_image` (ep, 25 Dec, S72 b), status 1 from `chat_image_open` (awaiting ep's re-approval), and the error "unsupported image format" from `prepareOne`, which `chat_resize_image` and the CLI call |
| Failed | the caller's thread | `FTransient`, status 5, returned; the funnels keep no refusal of the picture (R6) |

An animation in an app, by the timing of master's desktop player (AnimatedImage.desktop.kt:24-31, :130-141, :194):

```mermaid
stateDiagram-v2
  [*] --> Waiting: shown
  Waiting --> Playing: fewer than five playing (R7)
  Waiting --> Waiting: five playing; the first frame shown
  Playing --> Playing: next frame at its duration; debt + 2 for a decode over 100 ms, - 1 otherwise
  Playing --> Stopped: debt 4, a decode over 1 s, or a refusal
  Playing --> Waiting: hidden or covered
  Stopped --> [*]
```

A refused picture in a funnel (R6): the funnel keeps the key (data URI, or file and box)
in the set of the chat or screen that shows the picture; a key in the set returns the error placeholder without a call.
A still preview from others that the sandbox refuses, at its open or its frame, is decoded once more 300 ms later, on the same decoding thread, before its key is kept, also in a received Markdown file, where only the file's first such picture waits the 300 ms and later ones are decoded again at once; a preview whose decoded bytes exceed the 64 KiB preview limit is not decoded again. The pause, checked every 10 ms, ends without the second decode and without keeping the key once no view waits for the decode: on Android and desktop when its `PictureRequest` has no requesters left, on iOS when its task is cancelled. Once the pause has ended this way, the preview is decoded anew at its next request: on Android and desktop the ended `PictureRequest`, marked cancelled, is not joined, and on iOS its decode is removed as its task is cancelled. A Markdown picture's pause runs to its end, as its decode is no view's request: on Android and desktop the file's `DataImageTransformer` decodes each picture once and keeps it for every row that shows it, and on iOS the pictures are decoded before the file's view opens.
An animation's playback keeps its own key (its data URI or file) in the same set when the sandbox refuses its open or
a frame, or the picture is not animated; the picture then shows its first frame without opening again.
On 32-bit Android, a key that fails transiently twice in a set is kept in it as refused.
A 32-bit Android process on a device whose primary ABI, the first of `Build.SUPPORTED_ABIS`, is x86 or x86_64,
where the app's ARM code runs translated (`SUPPORTED_ABIS` is read from the device's `ro.product.cpu.abilist` in AOSP's
Build.java, "an ordered list of ABIs supported by this device" in Android's `Build` reference, and the primary ABI is
the one "corresponding to the machine code used in the system image itself" in the NDK's ABI guide),
from its start, decodes in the background a still of each format of previews,
built by the app: JPEG, PNG and WebP of 8 × 8 by Android's encoders, GIF, BMP and TIFF of 1 × 1,
each with the limits of pictures from others until a decode ends within 20 ms, at most five times;
the first decode of a preview waits for this warm-up.
Each chat and screen has its own set, new when it opens: a chat's, each time the chat opens;
the chat list's, new for each profile; each modal screen's, the full screen included;
on iOS also the set of each alert that shows an avatar, as the alert that opens a chat from a link, new each time the alert is shown (ep, 25 Dec, S69 b);
on Android also the ongoing call's notification's; notifications of messages and call invitations,
and other pictures, use the app's set.
All sets are cleared when the app returns to the foreground (Android, iOS) and when the system wakes (desktop);
a refusal during a decode across a sleep is not kept.
Where Java reports no system sleep, as on Linux, whose desktop peer supports no `APP_EVENT_SYSTEM_SLEEP`, a wake is a wall clock
ahead of the monotonic clock by 5 s or more since the last check, checked when the window gains focus or is shown, and every 10 s in any window state (`WakeClock`).
On Android and desktop, a set is a `PictureScope`, which a screen provides as `LocalPictureScope`.

## 3. Flows

Display, data URI or file:

```mermaid
sequenceDiagram
  participant F as App funnel
  participant C as Core export
  participant A as Sandbox API
  participant M as Module
  F->>F: cache hit, or key in the refused set?
  F->>C: chat_image_open(source, key, nonce, origin, box)
  C->>A: open limits input box
  A->>M: header, then the first frame's decode
  M-->>F: info, or status 1 or 2
  F->>F: bitmap of info's size
  F->>C: chat_image_next_frame(bitmap's pixels)
  C-->>F: pixels written into the bitmap
  F->>C: chat_image_close
  F->>F: bitmap into master's cache, or key into the refused set
```

Display in a Kotlin view:

```mermaid
sequenceDiagram
  participant V as View, UI thread
  participant D as PictureDecoder, 2 workers
  participant F as App funnel
  V->>V: cache hit: the bitmap shown at once
  V->>F: miss: the preview's header, chat_image_open in a box of 0 x 0, for the layout
  V->>F: a received picture without its file's saved size: the file's first 16 KB off the UI thread, the layout again for another shape
  V->>V: placeholder: the preview for a picture, the default for an avatar or a link preview
  V->>D: request by key and the screen's refused set, previews before pictures
  D->>F: one decode per key and set, for all its requesters, its refusal kept in that set
  F-->>D: bitmap
  D-->>V: state set, recomposition
  V->>D: left the composition: an unstarted decode without requesters dropped
```

The size of a picture's, a video's or a link preview's box in a chat row or the chat list, `rememberMediaSize` on
Kotlin and `mediaSize` on iOS (ep, 25 Dec):

```mermaid
flowchart TD
  A{"media from the file?"} -->|yes| B["the saved file size"]
  A -->|no| C{"a picture whose file is received and exists?"}
  C -->|no| F{"media from the preview?"}
  C -->|yes| D["the file's first 16 KB, read off the UI thread; the next steps until it returns"]
  D -->|a size| E["the read size, kept per file"]
  D -->|none| F
  F -->|yes| G["the saved preview size"]
  F -->|no| H["the preview's size: decoded, else its header's"]
  H -->|none| I["16:9"]
```

The picture of a notification, Android and desktop:

```mermaid
sequenceDiagram
  participant L as Receive loop
  participant N as NtfManager
  participant D as PictureDecoder, 2 workers
  participant S as System
  L->>N: message or call invitation
  N->>N: cache hit: the sender's picture, else the app icon
  N->>S: Android, a message: posted at once
  N->>D: miss: decode in a box of 256 x 256, its refusal kept in the app's set
  D-->>N: icon, kept with the last 16
  N->>S: Android, a message: posted again without an alert, unless cancelled, dismissed or replaced
  N->>S: Android, a call: posted once with the icon, or after 250 ms with the app icon, unless cancelled
  N->>S: desktop: posted with the icon, or after 1 s with the app icon, a call unless cancelled
```

Sending, picked, pasted, dropped, camera or shared:

```mermaid
sequenceDiagram
  participant E as Entry point
  participant C as Core export
  participant M as Module
  participant P as Platform
  E->>C: chat_prepare_image(path or fd, options: sizes, share memory left)
  C->>M: one call: decode, resize, sharpen, search, encode both outputs
  M-->>C: sent picture and preview data URI, or failure
  C-->>E: JSON
  alt unsupported
    E->>P: convert (HEIC/HEIF, camera RAW)
    P-->>E: the app's own JPEG or PNG
    E->>C: master's chat_resize_image
  else animation or animationBeyondOthers
    E->>E: the file sent as it is, or as a file attachment
  end
  E->>E: compose shows the preview; the sent picture waits in a temporary file
```

Desktop paste or drop of a picture without a file:

```mermaid
sequenceDiagram
  participant A as Desktop app
  participant J as JDK clipboard
  participant C as Core
  participant M as Module
  A->>J: bytes of PNG, JPEG, GIF, WebP, BMP or TIFF, else of CF_DIB
  J-->>A: bytes
  A->>A: temporary file
  A->>C: chat_prepare_image of the file, as a picked file, with "dib" for CF_DIB
  C->>M: the file, as a DIB
  M->>M: the BMP file header from the DIB's header, then the BMP reader
```

Media sizes of new items, after the app's `/_start ... media_sizes=on`:

```mermaid
sequenceDiagram
  participant S as Sender
  participant C as Core
  participant X as Sandbox
  participant D as Database
  participant A as App
  S->>C: message with an image, video or link preview
  C->>X: header of the preview's data URI (saveRcvChatItem')
  X-->>C: width, height, orientation
  C->>D: insert the item with media from the preview
  C->>A: newChatItems with media
  Note over C: image file complete (XFTP RFDONE, last SMP chunk)
  C->>C: the file's first 16 KB, decrypted when encrypted
  C->>X: header of the 16 KB
  X-->>C: width, height, orientation, or a failure
  C->>D: update media from the file, only after a read
  C->>A: rcvFileComplete with media
```

A sent item (saveSndChatItems, createLocalChatItems) is measured from its image file, else from its preview, before
it is inserted; a forward is measured from its file in the same way. An item made without a message (createChatItems:
a welcome message, a contact request message, an address auto-reply) is measured from its preview.
An item's picture (`itemPicture`) is an image's file and image data, a video's image data or a link preview's image.
A sent or received edit of an item, an update of its priority or as new, and a contact request whose message is replaced
keep the item's size while the picture it was read from remains (`pictureChanged`), as the core reads each picture's size once (D31),
also while measuring is off, as in the iOS notification extension: the size from the file while the
item is an image, whose file an edit cannot change, and any other size, or none, while the item's picture is unchanged;
one that changes that picture measures it in the same way before the item is updated,
and leaves the item without a size while measuring is off.

The CLI and bots: `loadImageData` (Commands.hs:208) and `SendImage` (Commands.hs:3640) call `prepare` with
`pickedLimits`; `ForwardImage` (Commands.hs:3650), with `othersLimits`, and `fixedImagePreview` (Commands.hs:229)
beyond them.

## 4. API

Core exports in Mobile.hs, declared in SimpleXChat/SimpleX.h, Core.kt and libsimplex.dll.def:

```c
typedef struct {
  int32_t status; // 0 a still; 1 unsupported format; 2 refused; 3 the first frame of an animation outside the bounds
                  // or beyond othersLimits by pixels, file size or memory estimate; 4 an animation to play;
                  // 5 a failure other than the picture's, not kept as refused (R6)
  int32_t width;
  int32_t height;
  int32_t frame_count;
  int32_t loop_count;
  int32_t has_alpha;
  int32_t colour_profile; // 1 Display P3
} chat_image_info;

void *chat_image_open(const char *source, const char *key, const char *nonce, int origin, int max_w, int max_h, chat_image_info *info);
int chat_image_next_frame(void *image, uint8_t *pixels, int row_bytes, int height, int bgra);
void chat_image_close(void *image);
char *chat_prepare_image(const char *path, int fd, const char *options);
```

| Export | Behaviour |
|---|---|
| `chat_resize_image`, `chat_resize_image_uri` (Mobile.hs:170-172) | kept, for the iOS, Android and desktop apps (`resizeImageToDataSize` and `resizeImageToStrSizeSync` of ImageUtils.swift, `resizeImageToDataSize` and `resizeImageToStrSize` of Images.kt) and the Node.js and Python packages: one `prepare` call with one output and `pickedLimits`; same arguments and results |
| `chat_resize_image_file`, `chat_resize_image_file_uri`, `chat_resize_image_fd`, `chat_resize_image_fd_uri` | removed: the apps call `chat_prepare_image` in their place, and no package calls them |
| `chat_image_open` | `origin` is 0 for a picture from others, 1 for the user's own picture and 2 for a preview from others in a message, a link, a profile or a quote, or a picture in a received Markdown file; another value refuses the call with status 2; `info`'s width and height are the size that the sandbox computes from the box; `source` is a `data:image/...;base64,` URI, with the limits of its origin: `previewLimits` for 2 (over 64 KiB refused before it is read), `othersLimits` for 0, such as a theme's picture; or a file path: a chat file, decrypted with `key` and `nonce` as `chat_read_file` takes them (both NULL for a file that is not encrypted, status 2 when only one is NULL), with the limits of its origin: `othersLimits` for 0, `previewLimits` for 2, `pickedLimits` for 1; an encrypted file is decrypted in chunks of 64 KiB as the sandbox reads it, each read from the state of the decryption at the last chunk boundary or read end before it; its authentication tag is checked after a still's frame, an animation's start or a prepare, by decrypting the rest of the file, and a tag that differs refuses the call, discarding the frame, the animation or the outputs: status 2 from `chat_image_open`, -1 from `chat_image_next_frame`; a header read does not check the tag; or, with `origin` 1, a file the user picked, pasted, dropped or shared, or a wallpaper file, with `pickedLimits`; the handle is NULL unless `status` is 0, 3 or 4; for 0 and 3 the app shows one frame, for 4 it plays the frames; with `max_w` and `max_h` 0, only the header is read in the sandbox: of a data URI from its bytes, with the limits of its origin; of a file only from its first 16 KB, decrypted when encrypted, which `filePrefix` of Internal.hs reads before the call, as for the size the core stores (D31), with the limits of its origin and the time of the core's file read as `displayTime` (`displayTime` of `mediaLimits` of `fileMediaTimeoutMs` of `defaultChatConfig`, as `chat_image_open` takes no controller; D35), so that a file whose size lies past those bytes, such as a JPEG whose frame header follows a longer segment, has no size (status 2), and the status, the frame count and the loop count are those of the frames within them (ep, 25 Dec: "we would never read more than 16-64kb to learn image size, and if we cannot learn it from these bytes, we would simply use preview bytes"); no frames are decoded or kept, the handle is NULL, and `info` holds the status, the width and height as shown, after the EXIF orientation, the frame count and the loop count, with `has_alpha` and `colour_profile` 0; a box with one side 0 is refused, as before |
| `chat_image_next_frame` | writes the next frame, premultiplied, as RGBA or BGRA rows of `row_bytes` into a buffer of `height` rows, -1 when `height` is below the frame's; returns its duration in ms, 0 for a still, -1 for an error of the picture, -2 for another failure, such as a read of its file or the memory of the process, which the apps do not record as a refusal; after the last frame the first follows; a still's instance is freed after its frame, and a later call returns -1 |
| `chat_image_close` | frees the handle once, after its last `next_frame` returned; handles may be used from any thread |
| `chat_prepare_image` | the file at `path`, or of `fd` when `path` is NULL; `options` is the JSON of `PrepareImageOptions` below; with `picked` true, `pickedLimits`, with false `othersLimits`, as for the website picture of a link preview; with `shareMemoryMB`, the share extension's call: `FittedWithin 2000` and the memory `shareMemoryMB` less 16 MiB, else `HalvedWithin 4320`; with `square` true, cropped to the centre square, as for a profile picture; with `dib` true, the file is a DIB of the Windows clipboard, a BMP without its file header, which the module writes; without `picture`, the preview only, as for a profile picture or the website picture of a link preview; JSON of `PreparedPicture` by `sumTypeJSON`: `prepared` with `picture` (base64), omitted without the option `picture`, and `preview` (data URI); `animation` and `animationBeyondOthers` with `preview`; `unsupported`; `unknownFormat`, for a signature that the sandbox does not recognise (ep, 25 Dec, S72 b); `tooLarge`; `refused` with `refusal`, also for options that do not parse; `transient` with `failure` |

The options of `chat_prepare_image`, in Mobile/File.hs, by `defaultJSON`:

```haskell
data PrepareImageOptions = PrepareImageOptions
  { picked :: Bool,
    square :: Bool,
    picture :: Maybe PictureOptions, -- omitted: the preview only
    previewMaxSize :: Int,
    shareMemoryMB :: Maybe Int, -- the share extension's memory left
    dib :: Maybe Bool -- true: a DIB of the Windows clipboard
  }

data PictureOptions = PictureOptions
  { maxSize :: Int,
    format :: PrepareFormat -- "auto", "jpeg" or "png"
  }
```

For example, a picked picture to send:
`{"picked": true, "square": false, "picture": {"maxSize": 261120, "format": "auto"}, "previewMaxSize": 14000}`.

Chat commands and items:

- `/_start main=on|off[ snd_files=off][ service_requests=on][ media_sizes=on]`: `media_sizes=on` opts in to media
  sizes; the iOS, Android and desktop apps and the iOS share extension send it, the iOS notification extension, the CLI,
  the Haskell bots and the Node.js and Python SDKs do not.
- A chat item's JSON has `"media": {"width": 3024, "height": 4032, "sizeFrom": "file"}` when its size is known.

Why the new exports are necessary: master's exports return one encoded output per call and no pixels;
`open` and `next_frame` write pixels into the app's own bitmap, one copy for stills and frames alike;
`prepare` makes both outputs of a sent picture from one decode (D8, D12); a Windows bitmap has no file header.

## 5. Database

Migration `20261221_chat_item_media`, SQLite and Postgres, with its down migration:

```
chat_items
  media_width      INTEGER   -- BIGINT in Postgres; upright pixels
  media_height     INTEGER   -- BIGINT in Postgres
  media_from_file  INTEGER   -- SMALLINT in Postgres; 0 the preview's size, 1 the file's
```

The columns are written when an item is inserted or updated and when its image file is measured, and read by the
three item SELECTs of Store/Messages.hs.

## 6. Changes by module

### 6.1 The sandbox, `cbits/media-sandbox` of the simplex-chat package (D17)

The layout of simplexmq's cbits: our C files beside the third-party libraries as submodules, compiled through the
library's `c-sources` (simplexmq.cabal:348-371).

| Path | Contents |
|---|---|
| `cbits/media-sandbox/<library>` | the submodules of the table below, with the nested ones of hs-jpeg-turbo and wabt; a library with changes of ours is a fork in simplex-chat, whose branch simplex is an upstream commit that ep chooses, and our changes are commits on it, each through a pull request ep merges into the branch simplex, so that the pinned commits stay reachable; the others are upstream's |
| `cbits/media-sandbox/module/*.c` | the module's own sources: the readers of the table below, frames, colour conversion, master's pipeline in C with stb_image_resize2 as its resizer (resize, sharpen, size and quality search, encode); a JPEG still, and a PNG prepared smaller than the PNG, resized as it is decoded, through stb_image_resize2's input and output callbacks, in one column slice (`stbir_l2_cache_size_override`), so that its rows are read and written in order, the PNG's rows queued as libpng's progressive reader inflates each slice of image data, the slice sized so that its rows take at most 1 MiB; stb_image_resize2 built without its SIMD code (`STBIR_NO_SIMD`), as its scalar code, compiled through wasm2c, is faster than its WebAssembly SIMD code there (test.jpg shown in 20 against 29 ms, preview-issue1.png sent in 481 against 526 ms, aarch64), and the build fails if its SIMD code is selected; mozjpeg's jsimd functions in WebAssembly SIMD (`jsimd.c`, `*-wasm.c`, used with the commit of hs-jpeg-turbo's `jconfigint.h`), the inverse DCTs to 8, 4 and 2 pixels and YCbCr to RGB after libjpeg-turbo's Neon functions, with the pixels of mozjpeg's C functions in every JPEG the test suite decodes at a DCT scale, the area scaling of PNG rows (`decode.c`) to the alpha-weighted average of the area of each pixel, with its sums of four channels and of 64-bit rows in WebAssembly SIMD, the entries `probe`, `start`, `next`, `prepare`, `error` and `oversize`, and the test entries `load`, `spin`, `tree`, `grow` and `colour_error`, which only the host's test calls reach |
| `cbits/media-sandbox/tools/generate.sh` | libpng's `pnglibconf.h` made by its `options.awk` and `dfn.awk` from `module/libpng.dfa`: the progressive reader with the transformations the module calls, tRNS and iCCP, and the writer, without stdio, setjmp and other chunks; clang of wasi-sdk to WebAssembly, then wasm2c, into `cbits/media-sandbox/generated`, ignored by git; checks that no memory access can end more than 2 MiB past its address, that the module imports only the host's functions, and that it calls each SIMDe function that `module.c` replaces |
| `cbits/media-sandbox/tools/prepare.sh` | the step each build outside Nix runs before the core is compiled: wasi-sdk of `tools/wasi-sdk.txt` downloaded and checked by its hash, wasm2c built from the wabt submodule, then `generate.sh`, skipped when cbits/media-sandbox has no uncommitted change and its committed tree and the tools are those of the last generation (`generated/inputs`), so that a library build after the CLI's in one job generates nothing |
| `cbits/media-sandbox/tools/fuzz.c`, `sanitize.sh` | the host and the module, without GHC, through the host's C API on bytes: for each input, under the memory of othersLimits (128 MiB) and of previewLimits (40 MiB, inputs up to 64 KiB), the header read of a box of 0 × 0, the decode of a still into a box of 4320 and of 128 or of an animation's first 8 frames, and the prepare of a file of at most 256 KiB with a data URI of 14000 characters, halved within 4320 and fitted square within 2000; every call has a deadline of 60 s in place of the limits' times, because ASan slows the module and deadline refusals would hide memory errors, so the harness does not test deadlines, while a header read of an input up to 64 KiB keeps 50 ms of module CPU time, as in 64-bit apps, and 320 KiB above the module's initial memory, as in the apps; `sanitize.sh` generates the module and builds the harness with clang, `-fsanitize=address,undefined -fno-sanitize-recover=undefined`, once with the memory of 32-bit builds, `WASM_RT_USE_MMAP=0`, which allocates the module's linear memory by calloc, grows it by realloc, which may move it, and checks its accesses by bounds, and once with the guard pages of 64-bit builds and `ASAN_OPTIONS=handle_segv=0:handle_sigbus=0:allow_user_segv_handler=1`, which leaves the host's SIGSEGV and SIGBUS handlers in place, as a replay of files and as a libFuzzer target (`LLVMFuzzerTestOneInput`); it replays the test images on disk of the sandbox tests, printing how many header reads, decodes and prepares succeeded, and failing when fewer decodes succeed than these images give (`MIN_DECODED`), and fuzzes from them for the seconds of its first argument, in the builds its other arguments name (`bounds`, `guard`, both by default), with libFuzzer's limit for one input (`-timeout`) above the deadlines of the at most 50 calls made for it, so that a slow call is refused at its deadline before libFuzzer ends the run; ASan checks the memory of the host and of the generated code's stacks, heap and globals, while the module's linear memory is checked by the bounds checks or the guard pages, and in `bounds`, where that memory is a heap block, ASan also reports a host access just past its end and a use of it after realloc moved it; `bounds` is a 64-bit build, x86-64 in CI, so it differs from the armv7a core in its pointers and sizes, its instructions and compiler, and the code that only 32-bit Android compiles: the conversions of `aeabi.c`, `__builtin_setjmp` (host.h) and the signal masks set by `rt_sigprocmask` (host.c) |
| `flake.nix` builds (`scripts/ci/android/build-core.sh`, `scripts/android/build-android.sh`, ios.yml) | the flake built as `.?submodules=1` with Nix 2.35.6, so nix reads cbits/media-sandbox's submodules from the checkout, each script first checking out every submodule recursively; Nix before 2.23 leaves out the submodules of submodules (wabt's picosha2 and simde, hs-jpeg-turbo's mozjpeg); the submodules' commits in the tree are the only pins (ep, 24 Dec, S16), and the jobs that name a cached core before checking out submodules add the tree of `cbits` to its name |
| `cbits/media-sandbox/host.c`, `sandbox.h`, `host.h` | the host of the table below; `sandbox.h` also defines the module's result records (`sandbox_module_*`), which the module writes and the host copies whole after checking that they lie in the module's memory; `host.h` declares the session and the host's functions that the test calls use; the `host_` and `sandbox_` functions have hidden visibility, so that the shared libraries do not export them; the wasm2c runtime's and the module's functions (`w2c_`, `wasm2c_`, `wasm_rt_`) and the read callback (`media_sandbox_read_input`) are made local by `hidden-symbols.map`, the version script of the Linux link, and `hidden-symbols.txt`, the `-unexported_symbols_list` of the macOS link; the Android links export only `chat_*` and `hs_init*`; `scripts/desktop/build-lib-linux.sh` checks all six prefixes with `nm -D` after its link |
| `cbits/media-sandbox/host-tests.c` | the host's test calls, in the test suite's `c-sources` only: loads, endless loops, recursions and memory growth in the module, the largest difference of its integer colour tables from skcms over every colour of a profile, a trap after a probe and a refused growth in one instance, an instance's memory size, a replaced signal handler, the deadline signal sent to the host threads every millisecond on Linux and macOS, on Linux the nice and ID of the host thread that runs a call and the process confined to one CPU shared with busy threads, the saturating truncation of f32x4 to u32x4 lanes as `module.c` compiles it, and the checks of the module's records placed in its memory, a probe record after the formats that the test passes to the import `format` (ep, 25 Dec, S63 d) |
| `cbits/media-sandbox/aeabi.c` | the conversions between 64-bit integers and floating point of the 32-bit Arm ABI (`__aeabi_l2f`, `__aeabi_ul2f`, `__aeabi_l2d`, `__aeabi_ul2d`, `__aeabi_f2lz`, `__aeabi_f2ulz`, `__aeabi_d2lz`, `__aeabi_d2ulz`), which the generated module calls on armv7a: GHC's loader in the core's armv7a build, which loads the core's objects for Template Haskell, found no `__aeabi_ul2f` and `__aeabi_f2lz`; weak and hidden, so that another definition in a link replaces them and the core's library does not export them; compared with GCC's conversions for armv7 by `tools/aeabi-check.c`, run under qemu-user in the Linux Arm job |
| `scripts/nix/media-sandbox.nix` | wasi-sdk, wasm2c from the wabt submodule, and the generation from the submodules of the flake's source before the core in each nix build; in an impure evaluation, `SANDBOX_CC` adds C options to simplex-chat's Android library (`flake.nix`), for the variants of android-emu's benchmark |

Submodules:

| Library | Commit | Use |
|---|---|---|
| hs-jpeg-turbo | `7b5e69a3`, master: `c1b5080e` with the commit of `jconfigint.h` (WebAssembly SIMD), mozjpeg from the fork, and libspng `8dc9b966` and miniz `347653fb`, their master heads, merged from simplex-chat/hs-jpeg-turbo#5, mozjpeg at its merge of #4, merged from #6, and mozjpeg at its merge of #5, merged from #7 | master's encode.c, mozjpeg's configuration headers, and the files of mozjpeg's 12- and 16-bit functions (`jpeg-turbo/cbits/wrapper/j*.c`); its submodule mozjpeg is the module's, and the test suite reads the test images of its libspng; cabal.project and `scripts/nix/sha256map.nix` keep master's `d0a4d954`, whose packages only the test suite and picture-bench build, as master's reference |
| mozjpeg | `58683690`: master `08265790`, its head, with 11 of the 12 encoder changes of the table below as commits, merged into the branch simplex of the fork simplex-chat/mozjpeg from #1, the fork's CI workflow from #2 and #3, Huffman codes decoded from a 64-bit buffer in WebAssembly, as on 64-bit platforms, from #4, and the revert of 0004 from #5 (ep, 25 Dec); the submodule `jpeg-turbo/cbits/mozjpeg` of hs-jpeg-turbo | JPEG decode and master's encoder |
| libpng | `cd952f49` (1.6.59), the latest release of pnggroup/libpng, without patches, configured by `module/libpng.dfa` | PNG decode, row by row through its progressive reader's row callbacks, an interlaced PNG whole; the module passes it the contents of only the chunks it reads, as the progressive reader holds a whole chunk other than IDAT before handling it: an ancillary chunk other than tRNS and iCCP, the only ancillary chunks that `module/libpng.dfa` reads, and an ancillary chunk over 8,000,000 bytes, are skipped unread and passed to libpng as an empty chunk of their type, so that libpng sees every chunk in its order, and a critical chunk other than IDAT over 8,000,000 bytes is refused; the encoder of master's pipeline, at zlib level 8 with memLevel 9, in place of master's libspng 0.7.4 and miniz 3.1.2 |
| stb_image_resize | `a4f303e3`, v2.51, the latest of nothings/stb_image_resize, without patches | stb_image_resize2, the resize of master's pipeline, in place of master's stb_image_resize 0.97 (JuicyPixels-stbir `e0090e14`) |
| libwebp | `e8985531`, the branch simplex of the fork simplex-chat/libwebp: upstream `64bfe6ee` with the rows of a lossy and of a lossless picture as 2 commits (#1) and the fork's CI workflow | WebP stills and animations |
| Wuffs | `04a296e3`, the head of wuffs-mirror-release-c, whose `release/c/wuffs-v0.3.c` (0.3.6, upstream's stable version) the module includes | GIF and BMP |
| libtiff, zlib | `d01a94be` (4.7.2) from gitlab.com/libtiff/libtiff, `3a4e5156`, the head of zlib's default branch develop, compiled with `Z_UNALIGNED_FAST` and `Z_REG64`, which select inflate's loop of 64-bit loads | TIFF; zlib also for libpng |
| skcms | `074a8d43`, the head of skia.googlesource.com/skcms | colour conversion |
| Compact-ICC-Profiles | `bdd84663`, the head | sRGB, Display P3 and grey profiles |
| wabt | `6307d75a`, the branch simplex of the fork simplex-chat/wabt: 1.0.42 (`ff0ef7e0`) with wasm2c's check of the largest offset of a memory access against the 2 MiB guard as a commit (#1) and the fork's CI trigger | wasm2c and its runtime, with its nested SIMDe `71fd833d` (0.8.2), whose `simde_wasm_u32x4_trunc_sat_f32x4` `module.c` replaces where SIMDe takes its SSE2 code (x86-64 without AVX-512VL), as that code returns 2^31 for values from 2^31 to 2^32, which SIMDe's `8afeac15` fixed after 0.8.2 |
| emscripten | not added | SSE2 headers for libwebp, to be added only with a measurable gain (D11) |

The forks' changes, measured as patches before they became commits, by their gain in picture-bench on Linux aarch64
(ubuntu-24.04-arm): the change of the median time of the
branch's send when the patch is added to the patches of the second column, both measured in one job, 7 rounds each;
"faster" when all 7 rounds with the patch were faster than all 7 without it, "slower" when all were slower, "mixed"
otherwise. mozjpeg/0003, 0005, 0011 and 0017 were measured in these steps and removed, as they were slower.

| Patch | Added to | Baseline JPEG | Progressive JPEG | Screenshot PNG | Alpha PNG | test.jpg | logo PNG | preview PNG |
|---|---|---|---|---|---|---|---|---|
| hs-jpeg-turbo/0001 | none | -1.0% faster | -1.2% faster | -0.5% faster | +0.3% slower | -1.6% faster | -1.0% faster | -2.0% faster |
| mozjpeg/0001 | none | -0.4% faster | -0.2% faster | -0.9% faster | -0.3% faster | -1.7% faster | -3.1% faster | -1.0% faster |
| mozjpeg/0002 | none | -0.1% mixed | -0.7% faster | -1.3% faster | +0.2% mixed | -2.3% faster | 0.0% mixed | -1.0% faster |
| mozjpeg/0004 | 0002, 0003 | -1.4% faster | -1.0% faster | -1.7% faster | -0.3% faster | -0.7% faster | -2.1% mixed | -1.2% faster |
| mozjpeg/0010 | 0002 to 0005 | -2.0% faster | -1.7% faster | -2.2% faster | -0.1% mixed | -2.2% faster | -0.3% faster | -2.0% faster |
| mozjpeg/0006, the prerequisite of 0007 to 0009 and 0013 to 0016 | none | +0.7% slower | +0.7% slower | +0.1% slower | -0.1% mixed | +1.5% slower | +0.3% mixed | +1.4% slower |
| mozjpeg/0007 | 0006 | -0.4% faster | -0.4% faster | -2.2% faster | +0.1% mixed | -3.5% faster | -0.3% mixed | -2.0% faster |
| mozjpeg/0008 | 0006, 0007 | -3.8% faster | -5.1% faster | -1.6% faster | -0.1% mixed | -7.0% faster | 0.0% mixed | -7.7% faster |
| mozjpeg/0009 | 0006 to 0008 | -0.2% mixed | -0.4% faster | -2.2% faster | +0.2% mixed | -4.9% faster | 0.0% mixed | -2.6% faster |
| mozjpeg/0013 | 0006 to 0009 | -1.0% faster | -1.3% faster | -0.3% faster | +0.1% mixed | -0.5% faster | 0.0% mixed | -1.2% faster |
| mozjpeg/0014 | 0006 to 0013 | -7.7% faster | -12.2% faster | -5.7% faster | -0.2% mixed | -16.5% faster | +0.3% mixed | -18.2% faster |
| mozjpeg/0015 | 0006 to 0014 | -0.7% faster | -0.8% faster | -0.6% faster | 0.0% mixed | -2.9% faster | 0.0% mixed | -1.0% mixed |
| mozjpeg/0016 | 0006 to 0015 | -1.1% faster | -2.0% faster | -0.7% faster | -0.1% mixed | -3.2% faster | -0.3% mixed | -2.9% faster |
| mozjpeg/0006 to 0009, 0013 to 0016 | none | -13.6% faster | -20.2% faster | -12.5% faster | -0.2% mixed | -32.4% faster | 0.0% mixed | -30.6% faster |
| mozjpeg/0004, the current series | all other patches | -0.3% faster | -0.3% mixed | -0.1% mixed | +0.3% slower | -0.9% faster | +2.5% slower | -0.6% faster |
| mozjpeg/0010, the current series | all other patches | -1.0% faster | -1.6% faster | -0.8% faster | 0.0% mixed | -2.9% faster | +0.4% mixed | -3.0% mixed |

The rows of the current series are of run 49646578606, each on its own runner, 0004 on part 0 and 0010 on part 1.
0004 is reverted (simplex-chat/mozjpeg#5, ep, 25 Dec): its gain in the current series lies within the runners' noise (D11).
The alpha and logo PNGs are sent as PNG, which mozjpeg does not encode, so their changes are the runner's noise.
The branch's send against master's differed between these two runners: with all patches, 0.88 for the baseline JPEG
and 0.84 for the screenshot PNG on part 0, and 1.01 and 1.07 on part 1, or 1.03 and 1.09 without 0010.
The phone benchmarks of parts 4 and 5 decide D11 for these sends.

The five patches of stb_image_resize 0.97 went with it, when stb_image_resize2 replaced it (ep, 19 Dec).
hs-jpeg-turbo/0002 and 0003, of miniz and libspng, went with them, when libpng replaced them.

The phone benchmark of part 5, on 16 Dec: a Samsung Galaxy A34 (Dimensity 1080, Android 13) in Device Farm,
one session, android-emu's `android-bench-apps` of run 49735962601 in this order: all patches, without stb's,
all patches with `-O3` in simplex-chat's C options (`bench_cc`), all patches again.
`chat_prepare_image` of a picked picture, the median of 7 rounds after 2, in ms:

| Core | Photo 4032 × 3024 JPEG | Photo 1600 × 1200 JPEG | Screenshot 1179 × 2556 PNG |
|---|---|---|---|
| all patches, first | 2550.7 | 824.2 | 1356.8 |
| without stb's | 2502.4 | 805.9 | 1368.2 |
| all patches, `-O3` | 2551.1 | 814.8 | 1364.3 |
| all patches, last | 2545.1 | 813.0 | 1371.1 |

Against the mean of the two rounds with all patches, which differ by up to 1.4%, the sends without stb's patches
change by -1.8%, -1.6% and +0.3%, and with `-O3` by +0.1%, -0.5% and 0.0%.
So Android's C stays at -O2.

Memory added by animations shown at once, 480 × 360, 30 frames, in MB, master's player against the core's:

| Run | 10 | 20 | 40 |
|---|---|---|---|
| desktop, run 49651557296 | 29 / 41 | 75 / 47 | 110 / 48 |
| desktop, run 49705938492 | 66 / 20 | 131 / 47 | 171 / 76 |
| Android emulator, run 49705935815 | 28 / 20 | 49 / 25 | 100 / 45 |
| Android emulator, run 49716645381 | 26 / 16 | 51 / 33 | 96 / 44 |
| Galaxy A34 | 27 / 16 | 50 / 24 | 99 / 37 |

The desktop rows are the RSS that the test JVM adds, which moved by up to 61 MB between runners for the same
player. The core's player added less than master's in every row but the first desktop run's 10 animations.

The iOS previews' cache of 64 MiB, measured in an x86_64 iPhone simulator on macos-15-intel (run 49749155074):
the app's memory and the time of each scroll step over a chat of 60 received pictures, the median of 3 rounds:

| App | Peak, MB | Step median, ms | Step p95, ms |
|---|---|---|---|
| master | 250.3 | 7.8 | 51.8 |
| previews within 64 MiB | 233.7 | 6.9 | 53.1 |

The same chat with its 60 pictures received, in an arm64 iPhone 17 simulator, iOS 26.5, on macos-26 (run 50078730240,
attempt 3), the median of 3 rounds. Master is 7232f692d3; the branch is 0e55c10c01 with previews read for their size
(as 8492fc2abc) and the item menu's Save decoding when tapped (as e5fbd0d115); both start the core with -A64m -H64m.
Memory is phys_footprint, sampled every millisecond. The branch's frames are the pixel buffers of the core's frames
that are alive, counted where they are allocated and released. The sandbox's dirty memory is
(pages_dirtied + pages_swapped_out) × vm_page_size of the pages committed in live reservations of 4 GiB and 2 MiB.
The branch rows of runs 49871708851 and 49904081674 counted pictures that the ledger itself kept alive, as it read the
weak map outside an autorelease pool.

| App | Peak, MiB | End of the scroll, MiB | Step median, ms | Step p95, ms | Step max, ms | Frames alive at the end | Sandbox dirty, MiB |
|---|---|---|---|---|---|---|---|
| master | 290.4 | 262.9 | 3.9 | 63.1 | 109.2 | – | 0 |
| branch, cache of 128 MiB | 434.0 | 417.5 | 3.7 | 81.3 | 139.5 | 51: 127.1 MiB | 0 |
| branch, cache of 128 MiB, rows aligned to 64 bytes | 360.4 | 344.0 | 3.3 | 76.2 | 135.6 | 51: 128.2 MiB | 0 |
| branch, cache of 32 MiB, rows aligned to 64 bytes | 270.2 | 255.8 | 3.4 | 97.5 | 144.3 | 12: 30.2 MiB | 0 |
| branch, weak map, rows aligned to 64 bytes | 240.9 | 226.9 | 3.4 | 87.6 | 136.0 | 4: 10.1 MiB | 0 |

Readers, by the signature of the bytes:

| Format | Reads | Decode size | Behaviour |
|---|---|---|---|
| JPEG | in parts, 64 KiB at a time | a still at the smallest DCT scale of 1/8, 1/4, 1/2 and 1 that covers the picture fitted to the box in the EXIF orientation, then fitted to the box by stb_image_resize2's default filter, as the rows are decoded | past libjpeg-turbo's warnings; missing blocks grey; refused before the first scan; at most 500 scans; Adobe CMYK inverted, other CMYK as Chrome (D26) |
| PNG | in parts | fitted to the box | a PNG cut off after its pixels is shown; one cut off within them is refused (D26) |
| WebP | whole | a still fitted to the box by libwebp's scaled decode, at least 1/256 of each side, as libwebp scales by at most 256 | EXIF orientation as Android's decoder; animations by libwebp's animation decoder |
| GIF, BMP | whole | fitted to the box | |
| TIFF | in parts: header, directory, a strip or tile at a time | fitted to the box in its orientation | codecs none, LZW, PackBits, Deflate, CCITT RLE, Group 3 and 4, NeXT, SGILog, JPEG and old-style JPEG; floating-point samples to 8 bits by skcms, from the picture's profile or, without a usable one, from sRGB; LZMA, ZSTD and 24- or 64-bit floats refused; camera RAW unsupported; a BigTIFF as any other signature (ep, 24 Dec, S1 b) |
| HEIC/HEIF and camera RAW | the first 12 bytes; a TIFF's directory | | unsupported, converted by the platform after `chat_prepare_image` of a picked file (R12): an ISO BMFF file whose major brand is `heic`, `heix`, `hevc`, `hevx`, `heim`, `heis`, `mif1`, `msf1` or `crx ` (CR3), RAF (`FUJIFILM`), ORF (`IIRO`, `IIRS`, `MMOR`, `MMSR`), RW2 (`IIU\0`, `MM\0U`), and a TIFF matched as camera RAW: a first directory with DNGVersion, with the photometric interpretation CFA or LinearRaw, or of a reduced image with SubIFDs, or `CR\2` at byte 8 (CR2) (ep, 24 Dec, S1 b) |
| Any other signature | the first 12 bytes | | an unknown format, AVIF, JPEG XL, ICO, PSD and BigTIFF included: refused as "unsupported image format" by `prepare` (ep, 24 Dec, S1 b), which `chat_prepare_image` returns as `unknownFormat` (ep, 25 Dec, S72 b), and unsupported, status 1, from `chat_image_open`, a box of 0 × 0 included (awaiting ep's re-approval) |
| Any | | | ICC profiles other than sRGB and Display P3 converted to sRGB or Display P3 (D27), 8-bit RGB with a profile of a matrix and parametric curves through integer tables (each source curve at 256 levels in steps of 1/16384, the 3 × 3 matrix in steps of 1/16384 with every coefficient under 2, the target curve's inverse at 16385 levels, every index clamped), within 1 level of skcms for every 8-bit colour of each v4 RGB profile of Compact-ICC-Profiles that converts, 8-bit pixels with a grey profile that skcms converts channel by channel through a 256-level table of skcms's own conversion of each level, other profiles through skcms, CMYK pixels of a JPEG or TIFF with a CMYK profile included, in place of the plain conversion (ep's S66 a, 25 Dec): libjpeg-turbo's samples unchanged and a TIFF's samples inverted, as CMYK samples are inverted by skcms, into Display P3 when one of the colours of full cyan, magenta and yellow and of their pairs without black is outside sRGB, else into sRGB, before a still's reduction, as in the plain conversion; a profile that is not CMYK in a CMYK or YCCK JPEG or a CMYK TIFF ignored: its pixels get the plain conversion into sRGB, as without a profile, and are not tagged Display P3 (ep, 25 Dec, S71 b); an RGB or grey still shown smaller converted after its reduction, the order of master's Android, whose BitmapFactory keeps the file's colour space and whose Skia converts after the GPU filters the texture (SkAndroidCodec.cpp:330-338, GrGLSLShaderBuilder.cpp:124-127 at Chrome m120), while master's desktop ignores profiles (JDK 17's PNGImageReader decodes to sRGB image types, :1751-1776) and master's sends drop profiles other than Display P3 without converting (Image.hs:181-185); a PNG profile over 8,000,000 bytes, one whose colour space is not the PNG's (RGB for colour, grey for grey) or whose header or tag table libpng refuses, or one that does not fit in the memory beside the pixels, ignored; a frame after the first that fails written as the last frame decoded |

Animations play at their canvas size, in a box of 4320 × 4320 on all three platforms (4096 × 4096 on Android 8, the largest side of a played animation; ep, 25 Dec, S67 a): neither libwebp's animation decoder nor wuffs' GIF decoder decodes scaled, and rescaling each frame costs about 11 ms per megapixel (run 51220707783).

`prepare` with `HalvedWithin` decodes the picture as Image.hs decodes it (Image.hs:69-104), halved until both sides are
within 4320, then fits each output as `fitImage` (Image.hs:222-308), with stb_image_resize2 in place of master's resize.
Master fits a PNG from the whole picture (Image.hs:73), each output resized once with Catmull-Rom and sharpened; a PNG
over 4320 is reduced to its display size with Catmull-Rom, from its rows as they are decoded when the whole picture does
not fit in memory, and its output of that size is sharpened as the smaller ones are.
With `FittedWithin 2000`, the picture
is decoded at the smallest DCT scale, or size, that covers it within twice the box and fits in the memory limit, down to
the largest scale M/8 whose phases fit, and resized by stb_image_resize2's Catmull-Rom filter, as ImageIO's thumbnail.

Host:

| Part | Behaviour |
|---|---|
| Instance | one per call or animation, and one per still until its frame is written; the input read through a callback while the instance opens, prepares or starts frames, and while it writes a still's frame: a still's file, encrypted or not, is kept open from its open until its frame, and an animation's is released after its start |
| Probe | the module passes the picture's format to the import `format` after reading its signature, a TIFF's first directory, and the whole file of a WebP, GIF or BMP or of a DIB, and before any picture library reads the picture; the host keeps the instance's first format and refuses as invalid output a probe record whose format differs from it, or that follows no format, so that only a first format of HEIC/HEIF or camera RAW gives `FUnsupported`, and only a first unknown format `FUnknownFormat` (ep, 25 Dec, S63 d) |
| Rows | a still is decoded at its first `next_frame`; the module passes each strip of its rows, fitted to the box, to the import `rows`, and the host writes the strip into the app's bitmap in the picture's EXIF orientation, flipped or transposed, as RGBA or BGRA, after checking that it lies in the module's memory, starts at the row after the rows written before it and ends within the frame; the host refuses the strip outside a still's `next_frame`, and the frame unless all its rows were written; JPEG, PNG without interlacing, TIFF and WebP are decoded strip by strip and reduced to the box row by row: a JPEG through stb_image_resize2's row callbacks, a PNG through the area scaler of decode.c, a TIFF through libwebp's rescaler, a WebP through libwebp's row output (the fork's commits); interlaced PNG, GIF and BMP from their whole frame |
| Memory | 64-bit: 4 GiB and 2 MiB of address space reserved, pages committed as the call grows, guard pages, in the iOS app and share extension with the Extended Virtual Addressing entitlement; 32-bit: the module's initial size, grown within the limit, bounds checks |
| Threads | calls run on at most 5 host threads with 8 MiB stacks, which hold wasm2c's call depth limit of 128; all calls but the header reads of inputs up to 64 KiB (`chat_image_open` with a box of 0 × 0, such as the size of a preview, which the apps read on the main thread, and of a file's first 16 KB, which they read off it) run on at most 4 of them, so that such a header read waits only behind other such reads, and it runs with at most 320 KiB (5 pages) of memory above the module's initial memory, one and a half times the most an input up to 64 KiB from an encoder needs (192 KiB, a JPEG with an EXIF segment of 64 KiB), refused as too large beyond it, at most 50 ms of its host thread's CPU time in the module on a normal phone, counted from the probe's start without the host's reads of the input, so that preemption on a busy device does not count; the watchdog reads that CPU time (`pthread_getcpuclockid` on Linux and Android, `thread_info` on Apple platforms, `GetThreadTimes`, in clock ticks, on Windows) when all of it could have passed, and again when the rest could, at least 1 ms apart, within the call's own deadline (`baseMs` of its limits' `displayTime` on a normal phone), which counts instantiation, the growth of memory and reads from when a host thread takes the call; the caller passes the timeout and that CPU time, each applied 1.5 times in 32-bit builds (`timeoutNs`, section 1), and the host sets the deadline then, so that the time before, such as a wait for a host thread or for the processor, does not count; the calls of instances opened for `prepare` run on at most 2 of them, so that display calls (`open`, `next_frame`) of pictures from others wait only behind other display calls; the calls of instances whose input exceeds 64 KiB run on at most 3 of them, so that previews, profile pictures and link previews (at most 14000 characters) wait only behind each other; a call waits for a free host thread, and its deadline starts when one takes it; a new host thread first stores its worker in a thread-local value, which the deadline and trap handlers read, and when the store fails, the thread ends before any call, and the call that created it fails with `FTransient` ("out of memory"); calls with a memory limit above othersLimits' (pickedLimits) run one at a time, under one lock of `Simplex.Chat.Picture`, so that `open` with `origin` 1 (a picked, pasted, dropped or shared file, or a wallpaper), and the frame of such a still, also wait behind a picked prepare; the memory of running calls is at most 4 × 128 MiB = 512 MiB for pictures from others, and 512 MiB + 3 × 128 MiB = 896 MiB with a picked picture on phones (1024 MiB + 3 × 128 MiB = 1408 MiB on desktop, where maxDecodeMemoryMB is 1024), and with a header read on the fifth thread its initial memory and 320 KiB more; an animation's instance keeps its memory between its calls until `chat_image_close`, within the bounds of played animations (R7: at most five); a still's instance is freed after its frame, and its handle keeps only the stable pointer until `chat_image_close`; the SIGSEGV and SIGBUS handlers are checked at each call on 64-bit POSIX systems; 32-bit builds, which check memory by bounds, install and check neither; Windows has no query of its vectored exception handlers |
| Clock | on Android, the host thread sets its uclamp.min with `sched_setattr` before each call: 1024 for header reads and for the calls of a display instance until its first frame is read (open, start and the first `next_frame`), so that the picture is decoded at the full clock of a big core, as BitmapFactory decodes on the busy calling thread; 0 for the next frames of an animation and for prepare calls; a kernel without uclamp refuses the request, and the call runs without it; each call runs at its caller's priority: before it, the host thread takes the caller's nice on Linux and Android, so that a host thread created by the UI thread does not keep the UI thread's nice for later calls, and the caller's QoS class on Apple platforms; where a thread may not lower its nice, as on Linux for a thread without CAP_SYS_NICE whose RLIMIT_NICE does not allow the lower nice, `setpriority` fails and the host ignores the failure, so that a host thread keeps the highest nice of its creator and of its callers so far, and `testCallerPriority` then prints the host thread's nice in place of checking that a later caller's lower nice is set; the watchdog thread sets a fixed priority, not that of the call that started it: nice 0 on Linux and Android, except that, where a thread may not lower its nice, it keeps the nice of the host thread that created it when that nice is above 0, with uclamp.min 0 on Android, `QOS_CLASS_USER_INTERACTIVE` on Apple platforms, and the normal priority of `CreateThread` on Windows |
| Size | start and prepare take the box, and the module computes the decode size by the readers' table; the host refuses a frame larger than the box, in the picture's orientation, except a WebP still, each of whose sides may reach 1/256 of the picture's side, as libwebp scales by at most 256 |
| Deadline | one watchdog thread, started by the first call, or by the next call after a start that failed, which fails its own call with `FTransient` ("out of memory"); the handler of the deadline signal is installed once; on Windows its vectored exception handler, and the one for faults in the module's memory, are installed once too, and a call after an installation that failed tries it again; at the deadline it interrupts the host thread, again every 50 ms until the call ends: `SIGUSR1` on Apple platforms, `SIGRTMAX - 4` on Linux and Android, whose handler ends the call; on Windows, `SuspendThread`, then the trap flag by `SetThreadContext`, caught by a vectored exception handler; a call fails with `FTransient`, status 5, not a refusal, while another handler replaces the host's handler of the signal or, on 64-bit POSIX systems, of SIGSEGV or SIGBUS; a read of the input file (the path or file descriptor of `chat_prepare_image`, the path of `chat_image_open`) runs outside the module and is not interrupted: a call whose deadline passes during a read fails with the deadline when the read returns; so a picked regular file that its provider serves slowly holds the lock of picked calls and one of the 2 prepare threads until its read returns; an input of another type, such as the pipe of a content URI on Android, is copied before the call and outside the lock, in chunks of 64 KiB, to a file in the temporary directory, which the call reads and which is deleted when the input is released; a copy beyond maxFileBytes is refused with `FTooLarge`; a copy has no deadline, so a provider that streams slowly, such as a cloud photo still downloading, delays only its caller; the Android core links its own libc, whose environment the app's `setenv` does not reach, so the app passes its cache directory to `chat_set_temp_directory` once the core has started, which sets the core's `TMPDIR` |
| Outputs | pixels, frames and encoded bytes copied out of the instance and checked against their sizes |

### 6.2 Core

| File | Change |
|---|---|
| `src/Simplex/Chat/Image.hs` | renamed to `tests/Simplex/Chat/Image.hs`, master's reference in the test suite; its callers use `Simplex.Chat.Picture`, which defines `ColourProfile` (:48), `maxDisplaySide` (:312) and `maxDecodeMemoryMB` (:318) as master, and the reference imports these three from it in place of its own definitions |
| `src/Simplex/Chat/Mobile/File.hs` | `cResizeImage` (:204) calls `prepare`; `readFilePath`, `readFd` (:171-178) give an `Input`; `hGetImage` (:179) goes; the new exports |
| `src/Simplex/Chat/Mobile.hs` | the exports of section 4 |
| `src/Simplex/Chat/Library/Commands.hs` | `loadImageData` (:208) and `SendImage` (:3640) with `pickedLimits`; `loadImageData` also accepts `.webp`; `ForwardImage` (:3650) with `othersLimits` |
| `src/Simplex/Chat/Messages.hs` | `CIMedia`, `CIMediaSize`, `ChatItem`'s `media` |
| `src/Simplex/Chat/Library/Internal.hs` | `itemMedia` before the inserts of `saveRcvChatItem'`, `saveSndChatItems`, `createLocalChatItems` and `createChatItems`, and before the updates of edits and of replaced request messages that change the picture the item's size was read from (`pictureChanged`) in Commands.hs and Subscriber.hs; `updateFileMedia` for a received image file; the reads over `openHeader`: a data URI, or a file's first 16 KB through `CF.withFile` and `CF.hGet` (`filePrefix`, which `chat_image_open`'s header read of a file also calls) |
| `src/Simplex/Chat/Library/Subscriber.hs` | `updateFileMedia` before `CEvtRcvFileComplete`, after XFTP `RFDONE` and the last SMP chunk |
| `src/Simplex/Chat/Store/Messages.hs` | the media columns in the item insert, the three item SELECTs and `updateChatItemMedia` |
| `src/Simplex/Chat/Controller.hs`, `Library/Commands.hs` | `StartChat`'s `mediaSizes` and `measureMediaSizes`, set by `startChatController` as `serviceRequests` |
| `src/Simplex/Chat/Controller.hs`, `Chat.hs` | `ChatConfig`'s `previewMediaTimeoutMs` 5 and `fileMediaTimeoutMs` 20 |
| `src/Simplex/Chat/Picture.hsc` | `TimeLimit`'s fields in `Double`, as `msForPixels` adds parts of a millisecond per pixel and `timeoutNs` multiplies by `slowPhoneFactor` |
| `libsimplex.dll.def` | the new exports |
| `simplex-chat.cabal` | the library gets `c-sources` (host, wasm2c runtime, generated module) and `include-dirs` of cbits/media-sandbox, with the headers they include in `extra-source-files`, among them SIMDe's in `simde/` and `simde/wasm/`, so that cabal-install rebuilds the package after a change to a header alone; in that rebuild, Cabal recompiles a C source, or runs hsc2hs on Picture.hsc, only when the source is newer than its output, as in CI, where the checkout is newer than the restored dist-newstyle, while locally the objects and Picture.hs of the earlier build are kept; the library drops JuicyPixels, JuicyPixels-jpeg-turbo, JuicyPixels-spng and JuicyPixels-stbir (:398-401); the test suite keeps them as master's reference, and gets the host's test calls; the C is compiled at -O2, and at -O3 on Linux x86-64 only, the one measured case, where GCC sent pictures 6–38% faster at -O3 in picture-bench, with module.o's text 5.3% and the library's archive 0.2% larger; Linux aarch64 (GCC) and macOS aarch64 (Apple clang) showed no gain |
| `cabal.project`, `scripts/nix/sha256map.nix` | simplexmq at `e8112160` (simplexmq #2159, on its master), whose `hGetPosn` and `hSetPosn` of `CryptoFileHandle` let `decrypting` read an encrypted file from saved positions, with its hash in sha256map.nix; the hs-jpeg-turbo and JuicyPixels-stbir pins (:79-88) stay for the test suite |
| `.gitmodules`, `.gitignore` | the submodules of cbits/media-sandbox; `cbits/media-sandbox/generated` |
| `src/Simplex/Chat/Picture.hsc`, test seams | `CallKind (..)`, `withSession`, `withCallLimits`, `decrypting`, `peekHeader` and `statusFailure` exported, though in the core only Picture.hsc uses them, for MediaSandboxTests.hsc: `testCallDeadlines` reads through `withSession` the deadline that each call kind gives a picture's pixels, `stillPeak` (`testStillPeaks`, and `testLargePngChunks`, `testLargePngProfile` and `testLargeCmykJpegProfile` of ImageTests.hs) the module's memory after a still's frame, `headerPeak` (`testHeaderReadMemory` of ImageTests.hs) after a display call's probe, and `headerOf` a header; `CallKind` is the kind of these calls and of `testCallAs`, which runs each host test call of host-tests.c that takes limits with the limits of `withCallLimits` and maps its status to a `Failure` by `statusFailure`, as the module's calls are mapped, and `testSlowPhoneFactor` reads from the limits of `withCallLimits` the timeout and the CPU time of a header read that the host gets; `testEncryptedCheckAfterEnd` and `testEncryptedReadAfterException` read an encrypted file through `decrypting` at offsets they choose, as through `open` the module chooses them; `readSandboxHeader` of `testModuleOutputChecks` reads through `peekHeader` the header that the host returns from a record placed in the module's memory; `Input`'s constructor `InputReader`, which only `readerInput` of MediaSandboxTests.hsc constructs, for the tests whose input is read through a function of their own: slow, stalled and busy reads (`testHeaderDeadline`, `testDeadlineInReadCallback`, and `testMediaSizeTimeLimits` of ChatTests/Files.hs), reads held until released (`testDisplayBesidePrepares`, `testSmallBesideLarge`, `testHeaderBesideDecodes`, `testPickedCallsOneAtATime`), counted reads (`testInputLifetime`, `testReaderSameAsBytes`), and failing and throwing reads (`testReaderFailures`, and `testImageTransientFrameCApi` of MobileTests.hs) (awaiting ep's re-approval) |
| `src/Simplex/Chat/Mobile/File.hs`, test seams | `PreparedPicture`'s derived `Eq` and `Show` instances, though the core only encodes it as `chat_prepare_image`'s JSON (`cChatPrepareImage`), and the export of its constructors, as master's of `WriteFileResult` and `ReadFileResult`, for MobileTests.hs, which decodes that JSON by a `FromJSON` instance of its own, matches the constructors, as in `PPPrepared Nothing uri <-`, and compares the results by `shouldReturn` and `shouldBe` (`testPrepareImageFdCApi`, `testPrepareImageCApi`, `testPreparePreviewCApi`, `testPrepareImageBoxesCApi`, `testPrepareImageStatusesCApi`, `testOthersPixelLimitCApi`, `testPrepareDibCApi`) (awaiting ep's re-approval) |

### 6.3 iOS

| File | Change |
|---|---|
| `SimpleXChat/ImageUtils.swift` | `imageFromBase64` (:429) and `getLoadedImage` (:22) replaced by decodes through `chat_image_open`, a `UIImage` tagged with the profile, its rows aligned to 64 bytes, which lowered the end of the scroll of section 6.1 by 73.5 MiB with the cache of 128 MiB; the views show pictures through `PictureView`: on the main thread a cache lookup only, previews in a cache of 64 MiB and pictures in one of 128 MiB, and on a miss the placeholder while `loadPicture` decodes the picture in a background task, or the frame already shown of the same picture while its new box decodes, as after a rotation, that frame kept without a decode when it covers the new box, as after narrowing, or is the whole picture, as it does not cover the box it was decoded for (`LoadedPicture.whole`, Kotlin's `CachedChatPicture.whole`), and kept when the new box's decode fails, as on Kotlin (`pictureCovers`, CIImageView.kt), at most 2 at once, previews before pictures, one decode per picture for all the views that wait for it, a decode not yet started dropped when its last view disappears, and none started for a request whose task is cancelled before it reaches the decoder, as when a rotation cancels the full screen's task while it reads the file's size; the placeholders: a bubble's preview, itself shown as an empty frame of its size until decoded, as a video's preview is (`CIVideoView`), the bubble's picture for full screen, and on a swipe the widest frame of the next picture's file in the cache, whatever box it was decoded for, such as its bubble's, which a narrower frame decoded later, such as the chat list's square, does not replace (`largestCachedPicture`), with no decode in the screen's box when that frame covers the screen or is the whole picture (`fills`; ep, 25 Dec, S62 a), and its preview in place of a cached frame narrower than the width that the preview's header gives (`previewSize`), from the cache or decoded before the slide, the frame kept when the preview does not decode (ep, 25 Dec, S68 b), else its preview from the cache, else its preview decoded before the slide, else the file decoded in the screen's box, an item with neither skipped (`swipeTarget`), a preview shown still, never played, and, when an item's file does not decode in the screen's box, the widest frame of its file in the cache shown in place of its preview, and an item without such a frame skipped in the swipe's direction, or full screen closed when no item remains, as master skipped it and Kotlin drops the page (`skipUndecodable`), a decode ended by its task's cancellation, as after a rotation, counting as no failure, the mark cleared when the item changes or decodes, and the next item shown unzoomed, the default image of an avatar or a link preview; a preview that fails to decode left out of a quote, of a chat bubble, of a link preview, of compose and of the share extension, as on master (`failure` of `PictureView`), while a video's keeps its empty frame, which shows the play button and the duration; a picture's preview read for its size only (`previewSize`), from its header in a box of 0 × 0, on the main thread, as the chat bubble needs its aspect ratio before the picture is shown (through `mediaSize` in `ChatItemView`, `CIImageView`, `CILinkView` and `CIVideoView` (ep, 25 Dec: "we know which size we have in meta - file's or preview's ... so we should use this knowledge when rendering"): the item's `media` when its `sizeFrom` is `file`; else, for a picture whose file is received and exists, the size in the file's first 16 KB, read by `chat_image_open` in a box of 0 × 0 off the main thread, one read at a time, when `ChatItemView` or `CIImageView` appears (`loadedPictureSize`), the bubble laid out from the next step until the read returns and again when it gives another shape, a read size kept per file and a refusal kept in the view's picture scope (R6); else the item's `media` when its `sizeFrom` is `preview`; else this read; for a video and a link preview, without the file's step), and avatars, quotes and the chat list's squares of items without `media` need it for the box that covers their side (`previewCoverBox` in `ProfileImage`, `FramedItemView`, `ChatPreviewView`, `CIVideoView`, the reaction menu's `profileMenuItem` and the share extension's chat avatars in `ShareView`; a square of an item with `media` in the shape that `mediaSize` gives it), and a swipe needs its width to compare it with a cached frame (`swipeTarget`), at 16:9 when the header is not read, until the preview is decoded; the refused set (R6), with a refused preview of at most 64 KiB (`previewWithinLimit`) decoded once more after a pause of 300 ms (`PREVIEW_RETRY_PAUSE_MS`), which `pauseBeforePreviewRetry` waits on the decode's thread in steps of 10 ms, timed by `DispatchTime`, a monotonic clock, ending it when the view's request is cancelled, without the second decode and without keeping the key; a received picture for full screen decoded in the box of the screen's pixels, an animation played from its bubble's frame without that decode, as on Kotlin, and whole once a zoom passes that frame's resolution, within the device's texture side below (`wholePictureRequest`), a failed whole decode tried again only after the zoom drops below that resolution or a swipe resets it, as on Kotlin, only a frame decoded from the file stopping either decode (`fileFrame`), so a preview, however large or animated, is shown only until the file's frame, as Kotlin's placeholder, and neither decode made for a file frame decoded for the whole-picture box (`LoadedPicture.decodedWhole`, Kotlin's `sourceBox`) or at the file's size, the item's `media` when its `sizeFrom` is `file`, and for an item without `media` the size in the file's first 16 KB, read by `chat_image_open` in a box of 0 × 0 off the main thread on each visit to the item, none when it lies past them, so that the frame is then not taken as whole (`filePictureSize`; D31, D32), as on Kotlin, while Share, Copy and Save decode it at its own size, as master's `getLoadedImage`, in a box of 65535 × 65535 (`PictureBox.fullSize`), which othersLimits bound to 4320 × 4320 pixels, and in a view's box, such as the chat list's square, within 4320 per side, a side the view leaves open, as a bubble's height, within the device's largest 2D texture side (`MAX_TEXTURE_SIDE`, read once): 16384 where `MTLCreateSystemDefaultDevice()?.supportsFamily(.apple3)`, else 8192, the side of Apple2, the A8 GPUs of iPad mini 4 and iPad Air 2, which run the app on iPadOS 15 (Metal feature set tables, 23 Oct 2026, p. 8), since Apple's documentation and headers do not state that Core Animation draws a larger image, so that a picture taller than 4320 per bubble width is decoded at the bubble's width, or within the texture side when it is taller than that side at that width; the share extension's picture preview decoded in a box 4320 pixels wide and 60 pt high, so that the extension creates no Metal device; the GIF of `getLoadedImage` (:30) opened as frames; `getLinkPreview` (:455-489) writes the picture's data to a temporary file, prepared with `picked` false and without `picture`; `downsampleImage` (:199) used only after `unsupported` from `chat_prepare_image` |
| `Shared/Views/Chat/ChatItem/AnimatedImageView.swift` | the view of core frames in place of `SwiftyGif` (:52), with the timing of section 2 and at most five playing (R7) |
| `Shared/Views/Chat/ChatItem/CIImageView.swift`, `FullScreenMediaView.swift` | the core frames view in place of `SwiftyGif` (:110, :128; :127) |
| `Shared/Views/Chat/ChatView.swift` | the item menu's Save (:2488 of master) decodes the picture at its own size when tapped (`savePicture` in CIFileView.swift): a still's decoded pixels are written to Photos by `UIImageWriteToSavedPhotosAlbum`, as on master; an animation or a picture that does not decode is shared as a file, as on master; building the menu, which SwiftUI does with every row, decodes nothing, as master's `getLoadedImage` there returned a `UIImage` decoded only when drawn; Share and Copy decode when tapped, as on master (:2654, :2670 of master) |
| `Shared/Views/Chat/ComposeMessage/ComposeView.swift` | `loadFromURL` (:366-381) and the preview (:345) from `chat_prepare_image`, the prepared picture kept as its bytes; `unsupported` decoded by `UIImage`, as now; `animation` sent as an animation, and `animationBeyondOthers` as a file attachment (part 1, §8), both copied by path and named IMG_<time>.gif or .webp, as master names a picked GIF, while Kotlin keeps the file's name for `animationBeyondOthers`, as a pasted picture's data has none here; sending (:1669) uses the prepared file; `tooLarge`, `refused` and `transient` show the decoding alert, and `unsupported` content that `UIImage` does not decode is skipped without it, as now; a picture of any other signature that the sandbox does not decode is refused (ep, 24 Dec, S1 b) with the alert that `loadImageFileFromURL` is given (`unknownFormatAlert`): for a message "This picture format can't be added" / "Save the picture as a file and attach it." (ep, 25 Dec, S61 b), for a profile picture or a wallpaper picked in the library (`LibraryImagePicker`, `WallpaperImporter`) "This picture format can't be used" / "Choose a picture in another format." (ep, 25 Dec, S73 c); "Paste image" (:669) loads only the pasteboard items of a type conforming to `public.image`, as their image representation, so a pasted text or another item that is not a picture is skipped without the alert, as on master; an animation above the maximum file size shows the large file alert, as on Kotlin |
| `Shared/Views/Chat/ComposeMessage/NativeTextEditor.swift` | a pasted or dropped attachment (:241) whose file wrapper's name has the extension of a type conforming to `public.image`, or whose bytes begin with the signature of a format the sandbox decodes or of one its probe reports unsupported, HEIC/HEIF and camera RAW (`isImageFile` of ImageUtils.swift, master's :64: the signatures of `ImageFileType`, and those of guest.c's `heif_or_camera_raw` in `heifOrCameraRaw`), kept as a file and prepared as a picked one, off the main thread, and another attachment removed from the text without the alert, as on master; Paste (:201) loads only the pasteboard items of a type conforming to `public.image`, as "Paste image" of ComposeView.swift |
| `Shared/Views/Helpers/ImagePicker.swift` | `loadObject(ofClass: UIImage.self)` (:71, :99) replaced by the file representation; a profile picture picked in the library (`LibraryImagePicker`, in the five views CreateProfile.swift, UserProfile.swift, GroupProfileView.swift, AddChannelView.swift, AddGroupView.swift) prepared with `square` true and without `picture`, as a pasted one; the camera's photo cropped and resized by UIKit, as now |
| `Shared/Views/UserSettings/AppearanceSettings.swift` | `WallpaperImporter` (:1120) writes the bytes prepared with `maxSize` MAX_WALLPAPER_SIZE to the wallpaper file; an animation's first frame through `chat_image_open` with `origin` 1; the preview that `chat_prepare_image` makes for every picture is unused here, a cost accepted once per picked wallpaper |
| `Shared/Theme/Theme.swift`, `ThemeManager.swift`, `Shared/Views/Helpers/ThemeModeEditor.swift` | a theme's wallpaper decoded off the main thread: an imported theme's (`importFromString`) in a detached task before the theme is applied, its picture by `loadThemeImage` with origin 0, others' limits at any size, its `imageFile` kept as its last path component, or dropped when that is empty, `.`, `..` or `/`, and every wallpaper path made of the last path component of its name in the wallpaper directory (`getWallpaperFilePath`), also for a theme imported before, a stored name whose last component is empty, `.`, `..` or `/` naming no file, neither decoded, copied nor deleted; an exported theme's (`withFilledWallpaperBase64`) loaded and encoded in a detached task; an imported theme's colors compared without its wallpaper (`currentThemeColorsForExport`) |
| `Shared/Views/UserSettings/UserProfile.swift`, `Shared/Views/Chat/Group/GroupProfileView.swift` | a pasted picture (:115; :96) written as its data to a temporary file and prepared with `square` true and without `picture`, in place of `UIPasteboard.general.image`; `tooLarge`, `refused` and `transient` show the decoding alert (`pastedProfileImage` of ImagePicker.swift), and `unknownFormat` the alert "This picture format can't be used" / "Choose a picture in another format." (ep, 25 Dec, S73 c), as for a profile picture picked in the library |
| `Shared/Views/Chat/ChatItem/MarkdownFileView.swift` | each picture of `imagesWithinBudget` (:114-130) opened in the sandbox with origin 2, within `previewLimits`, at most 100, and re-encoded from its pixels: opaque as JPEG, others as PNG; a refused picture of at most 64 KiB opened once more, the first one in a file after the same pause and later ones at once, so that a file waits at most one pause |
| `SimpleXChat/Theme/ChatWallpaperTypes.swift` | a wallpaper file (:335) through `chat_image_open` with `origin` 1, off the main thread: the chat shows its background colour until the picture is ready; a wallpaper the sandbox refuses or reports unsupported is not shown, and no platform decoder reads it (`loadPickedImage`) |
| `SimpleX SE/ShareModel.swift`, `ShareView.swift` | a shared file that the system gives as a copy, not in place, linked under its name into a new directory of temp_files during a coordinated read, as the system deletes its copy once no coordinator reads it, and the directory removed when the content is prepared; the picture (:435) through `chat_prepare_image` with the memory left as `shareMemoryMB`; a picture shared without a file, such as a screenshot, written from its data representation to a temporary file and prepared alike, in place of `loadItem` as `UIImage` (:532): the representation of the first registered type that the sandbox reads, else of HEIC or HEIF, converted by the platform as a picked HEIC (R12), else of `public.image`; a file that is a keyed archive of a `UIImage`, as an item holding only a `UIImage` object gives (`archivedPictureData`): within the memory left, its root decoded by `NSKeyedUnarchiver` with secure coding, the class `UIImage` mapped to `ArchivedPicture`, which reads only the data of `UIImageData`, so that no `UIImage` is made, and that data written to a temporary file and prepared alike; an archive without it, or whose root is of another class, refused as a picture in an unknown format, with its alert below (`testSharedImageArchiveSentAsItsPictureFile`, `testSharedImageArchiveWithoutItsPictureRefused`) (awaiting ep's re-approval); either temporary file named IMG_<time> with the extension of the format whose signature its bytes begin with, jpg, png, gif, webp, bmp or tiff, else data, as master named a shared picture, so that a picture too large to prepare (`testSharedImageArchiveOfferedUnderTheExtensionOfItsPicture`) and an animation beyond others' limits are sent with that extension; `tooLarge` shows the alert of part 1 (D13); `unknownFormat` shows the alert "This picture format can't be added" / "Save the picture as a file and attach it." in place of "Error preparing message" (ep, 25 Dec, S76 b; `testSharedPictureInAnUnknownFormatShowsTheFormatAlert`); an animation sent as a picture, its file named IMG_<time> with the extension of its format and holding its bytes (`saveAnimImage`, `testSharedAnimationSentAsAPictureWithItsBytes`), and an animation beyond others' limits and the file offered for `tooLarge` sent as a file with its bytes, named IMG_<time> with the extension of the file it is read from, as master named every shared picture (`saveFileFromURL` with that name; ep, 25 Dec, S77 b), and not by the name of a copy the system gives, not in place, such as `.com.apple.Foundation.NSItemProvider.<random>.gif` (`testSharedAnimationBeyondOthersLimitsSentAsItsFile`, `testSharedPictureOverMemoryLeft`); the original file offered for `tooLarge` and `animationBeyondOthers` checked against the maximum file size, as a shared file; the chats listed before their pictures are decoded (:111; :151, :166) |
| `SimpleX SE/SimpleX SE.entitlements` | `com.apple.developer.kernel.extended-virtual-addressing` (D7), in master since 3af314b54f; on an iPhone the extension made 15 reservations of 4 GiB and 2 MiB (measured by ep), so it checks memory with guard pages as the app does, without a bounds-checked build; its calls follow the host's rules of the app, and only the memory left, as `shareMemoryMB`, bounds a picture there |
| `SimpleXChat/SimpleX.h`, `SimpleX.xcodeproj` | the exports; SwiftyGif removed |
| `SimpleXChat/ImageUtils.swift`, test seams | `chatImageOpen`, `chatImageNextFrame` and `chatImageClose` as replaceable functions, for the app tests, as on Kotlin |
| `SimpleXChat/ImageUtils.swift`, test seam | `chatPrepareImage` replaceable: testSharedPictureOverTheFileSizeLimit makes it return a prepared animation beyond the limits of others' pictures for a file over the size limit, so that the large file alert is checked for that result too, as Kotlin's `chatPrepareImage` (awaiting ep's re-approval) |
| `SimpleXChat/ImageUtils.swift`, test seam | `pictureDecodesPending`, read only by the tests: every snapshot scene and the picture tests wait on it until the queued decodes end, as no test-side signal sees a decode waiting for a slot (ep's decision of 23 Dec) |
| `SimpleXChat/ImageUtils.swift`, test seam | `imageCache` and `CachedPicture` internal, where master's cache was private: `testPictureViewKeepsItsContentWhenTheCacheDropsItsPicture` and `testPictureViewKeepsItsRequestsPictureWhenAnEarlierRequestsDecodeEndsLater` clear the cache to check that `PictureView` keeps its frame without a new decode when the cache drops the picture, as NSCache evicts in no fixed order (ep's decision of 23 Dec); `testPreviewRequestedAgainAfterItsRetryPauseEndedWithItsRequestIsDecodedAgain` clears it so that its last request opens the preview again, which shows that the decode whose retry pause ended with its cancelled request kept no refusal of the key, as `loadPicture` returns a cached preview without a decode and the cache keys it by the request alone, not by its scope |
| `SimpleXChat/ImageUtils.swift`, test seam | `linkPicturePreview` internal, though in the app only `getLinkPreview` calls it: in testLinkPicturePreparedAsAPreviewFromItsData, a picture's data is prepared as a link preview, and none is made of a broken JPEG, as `getLinkPreview` prepares only the image that `LPMetadataProvider` fetches over the network for a link, and that image cannot be set in a test (awaiting ep's re-approval) |
| `Shared/Views/Chat/ChatItem/AnimatedImageView.swift`, test seams | `frameDuration`, `frameWait`, `slowFrameDebt` and `animationStops` internal, though in the app only the player's private `playFrame` calls them: testFrameTiming, testSlowFramesStopTheAnimation and testAnimationStopsAfterAStallAndAfterItsLastLoop check the timing of section 2 on them as pure functions, as `frameWait`, `slowFrameDebt` and `frameDuration` of master's Kotlin player are internal for AnimatedImageBoundsTest (awaiting ep's re-approval) |
| `Shared/Views/Chat/ChatItem/CIFileView.swift`, test seam | `addToPhotos` replaceable: a test checks that Save writes the decoded still at its own size, as `UIImageWriteToSavedPhotosAlbum` returns nothing a test reads and asks for Photos access on the CI simulator (ep's decision of 23 Dec) |
| `Shared/Views/Chat/ChatItem/FullScreenMediaView.swift`, test seam | `swipeTarget` static and internal: seven gallery tests reach the swipe's choice of frame through it, as XCTest cannot drive the view's drag gesture (ep's decision of 23 Dec) |
| `SimpleX SE/ShareModel.swift`, test seams | `getSharedContent` internal, where master's was fileprivate, and `archivedPictureData` internal, where its neighbours `archivedPicture` and `shareMemoryLeftMB` are fileprivate: PictureSandboxTests run the share extension's preparation of shared content and its reading of a `UIImage` archive on ShareModel.swift compiled into SimpleX Snapshots (R4) (awaiting ep's re-approval) |

### 6.4 Android and desktop

| File | Change |
|---|---|
| `androidMain/.../platform/Images.android.kt`, `desktopMain/.../platform/Images.desktop.kt` | `base64ToBitmap` (:37) through `chatImageOpen` and the refused set, in the box of its view (`pictureBox`, 4320 × 4320 within `maxDrawnSide`, by default of `rememberPreview`); `decodeBase64Image` (:58; :64) one function in `commonMain/.../platform/Images.kt`, through `chatImageOpen` of the data URI within the view's width and 4320 high, both within `maxDrawnSide` (4096 × 4096 on Android 8; ep, 25 Dec, S74 a), a Markdown picture with origin 2, within `previewLimits`; `loadImageBitmap` (:122; :180) removed with its two callers' changes below; `isAnimImage` (:115; :175) removed, as `chatPrepareImage` says whether a picked picture is an animation; `startPreviewWarmUp`, called by `SimplexApp.onCreate` after `initHaskell`, starts the 32-bit warm-up of preview decodes, which `decodePicture` awaits for origin 2 |
| `commonMain/.../platform/Images.kt`, `Core.kt` | `chatImageOpen`, `chatImageNextFrame` and `chatImageClose` as replaceable functions, for the app tests; a frame written into the bitmap's own pixels, with its row bytes and height: `AndroidBitmap_lockPixels` on Android, the Skia bitmap's address on desktop |
| `androidMain/.../helpers/Utils.android.kt` | `getLoadedImage` (:209) through `chatImageOpen` in the box of `chatPictureBox`, returning whether the picture plays; `boundedImageSize` (:255), `getBitmapFromByteArray` and `getDrawableFromUri` (:330-358) removed, as no caller remains; `getBitmapFromUri` (:314) used only after `unsupported` from `chatPrepareImage`; Coil's `imageMemoryCache` (:180) removed and `loadedImageCache` (:187), of file bytes, made an `LruCache` of bitmaps; a frame larger than half of the cache is not put in it, as on master a file larger than half of it was not |
| `desktopMain/.../helpers/Utils.desktop.kt` | `getLoadedImage` (:136) through `chatImageOpen` in the box of `chatPictureBox`; `getBitmapFromByteArray` (:177) and the bounded ImageIO decode removed, as no caller remains; `getBitmapFromUri` (:163) used only after `unsupported` from `chatPrepareImage` |
| `androidMain/.../item/CIImageView.android.kt`, `ImageFullScreenView.android.kt` | Coil's painters (:36-60; :29-35) replaced by the player of `AnimatedImage.kt` |
| `commonMain/.../platform/Images.kt`, `commonMain/.../item/CIImageView.kt`, `CIVideoView.kt`, `FramedItemView.kt`, `ImageFullScreenView.kt`, `commonMain/.../chatlist/ChatPreviewView.kt`, `commonMain/.../helpers/ChatInfoImage.kt`, `LinkPreviews.kt`, `commonMain/.../chat/ComposeImageView.kt` | previews and chat pictures decoded off the UI thread, as the flow "Display in a Kotlin view": `rememberPreview`, in the box its view shows it in, cached per data URI and box: a profile picture, a quote (68 dp) and a chat list's square in the box that covers their side (`previewCoverBox`), a square in the shape of its item's `media` when the item has it, compose previews within 80 × 60 dp (`previewFitBox`), a row and the full screen whole; an item laid out from `rememberMediaSize` (ep, 25 Dec: "we know which size we have in meta - file's or preview's ... so we should use this knowledge when rendering"): its `media` when its `sizeFrom` is `file`; else, for a picture whose file is received and exists (`getLoadedFilePath`), on a desktop linked to a mobile once the file arrives from the mobile, the size in the file's first 16 KB, read by `chat_image_open` in a box of 0 × 0 off the UI thread, one read at a time, the row laid out from the next step until the read returns and again when it gives another shape, a read size kept per file and a refusal kept in the view's picture scope (R6); else its `media` when its `sizeFrom` is `preview`; else `rememberPreviewSize`: the decoded preview's size, else its header's (a box of 0 × 0), else 16:9, with a refusal kept in the view's picture scope (R6); for a video and a link preview, without the file's step; `chatPictureBox`, a chat picture's box: the width in pixels that the item's layout gives it, in bubbles, channels and the Terminal layout (`onSizeChanged`, tested by `BackgroundDecodeTest`), its cached frame shown from its first frame, whatever box it was decoded for, and its decode starting once the item is laid out, and as high as the platform draws a bitmap (`maxDrawnSide`): 16384, the module's largest side, on desktop and on Android 9 and later, whose Skia pipeline tiles a bitmap larger than the GPU's texture, and 4096 on Android 8, whose OpenGL pipeline draws no bitmap with a side over the GPU's texture size ("Bitmap too large to be uploaded into a texture"), so a picture taller than 4320 at that width is decoded at that width, or fitted within `maxDrawnSide` when it is taller than that at that width, chat-list squares and the full screen's whole decode (`sourceBox`) within `maxDrawnSide` too, as iOS's box, each picture fitted to it (ep, 22 Dec: "decoding to larger size than needed was silly"), and `pictureBox` too, the box of a row's picture or video preview, a chat item's link preview, the full screen's placeholder and video preview, a wallpaper and an imported theme's picture: 4096 × 4096 on Android 8 (ep, 25 Dec, S67 a); a frame decoded for `sourceBox` counts as whole (`CachedChatPicture.whole`), so a zoom never decodes it again, as iOS's `decodedWhole`; `squarePictureBox`, the box of a chat list's square (`smallView`): the box that covers its side in pixels (`smallContentPreviewSide`), as iOS's, the square's picture cached apart from the item's; a preview that fails to decode shown as the error icon, whole, within that box, a link preview's picture cropped to the height of its item as before, `cachedLoadedImage`: one frame per file, with the box it was decoded for, reused for a box it covers (at least as wide as the picture fitted to that box, or the whole picture) and decoded again for a wider box, such as after a rotation or a wider window (`CachedChatPicture`); after narrowing, a row keeps showing the larger frame, shrunk by the GPU, until the cache drops it, the trade against a decode at every resize; and `PictureDecoder` on `Dispatchers.IO`; `Base64AsyncImage` and the `async` parameter of `ProfileImage` removed; a video's player composed once its preview is decoded |
| `android/.../app/CallService.kt`, `commonMain/.../usersettings/Appearance.kt`, `commonMain/.../helpers/ThemeModeEditor.kt`, `ChatWallpaper.kt` | the call's notification shows the contact's cached notification icon, else the app icon until `cachedNotificationIconOrDecode` decodes the icon through `notificationIcon` and the notification is posted again, whatever the size of the preview; a theme's wallpaper decoded for export and import, and a custom wallpaper read when its type is chosen, in coroutines off the UI thread (`WallpaperType.loadImage`); an imported theme's picture by `decodeThemeImage` with origin 0, others' limits at any size, its `imageFile` kept as its last path component, or dropped when that is empty, `.` or `..` (`importFromString`), and every wallpaper path made of the last path component of its name in the wallpaper directory (`getWallpaperFilePath`), also for a theme imported before, a stored name whose last component is empty, `.` or `..` naming no file, neither decoded nor deleted (`wallpaperFileName`); a picked wallpaper prepared off the UI thread (`savePickedWallpaper`) and stored as the JPEG or PNG of `chatPrepareImage` within 5 MB, an animation as its file, a HEIC/HEIF or camera RAW picture as the platform's JPEG, a picture of another format the sandbox does not read refused (ep, 24 Dec, S1 b) with the alert "This picture format can't be used" / "Choose a picture in another format." (`unknownFormat`; ep, 25 Dec, S73 c), and a picture whose file cannot be written refused with the error alert, as on master; the color editor's wallpaper through `loadedImage` |
| `android/.../model/NtfManager.android.kt`, `desktopMain/.../model/NtfManager.desktop.kt`, `commonMain/.../platform/Images.kt`, `commonMain/.../platform/NtfManager.kt`, `commonMain/.../call/CallManager.kt`, `IncomingCallAlertView.kt`, `android/.../call/CallActivity.kt`, `android/.../app/SimplexApp.kt`, `desktopMain/.../platform/AppCommon.desktop.kt` | a notification of a message or a call invitation shows the sender's cached picture, decoded in any box whose frame covers 256 × 256 or is the whole picture, such as the chat list's avatar of a small picture (`cachedIconPreview`), else the app icon, without a decode on the thread that posts it: `notificationIcon` decodes the picture in a box of 256 × 256 on `PictureDecoder`, keeping its refusal in the app's set and the last 16 icons, and the decode for a notification posted at a time limit (`withNotificationIcon`) keeps a requester until the decode ends, so that its retry pause continues past the limit and the picture is cached for the next notification; on Android a message's notification is posted at once and posted again with the picture, without a second alert, unless it was cancelled, dismissed or replaced; a call invitation's is posted once, when the picture is decoded or after 250 ms (`CALL_ICON_WAIT_MS`) with the app icon, unless the call ended meanwhile: Android 10 and later stop the ringing of an insistent notification updated with `setOnlyAlertOnce`; on desktop, whose notifications cannot be changed, it is posted once the picture is decoded, or after 1 s with the app icon, and a call invitation's only if its own call has not ended meanwhile, regardless of other calls: while `callInvitations` holds the invitation, from which the invitation of a call accepted, rejected or ended is removed, and `cancelCallNotification` of that invitation, as when its call is ignored, has not run; a waiting invitation is kept under its contact's id |
| `commonMain/.../chat/ChatView.kt`, `commonMain/.../item/ImageFullScreenView.kt` | the gallery's picture (`getMedia`, :3696) found without a decode; the full screen shows the chat's cached picture, else the preview, until its own decode off the UI thread in the box of its page's pixels, which a cached picture that covers that box or is at the size of its file replaces (`filePictureSize`: the item's `media` when its `sizeFrom` is `file`, else, for an item without `media`, the size in the file's first 16 KB, read by `chat_image_open` in a box of 0 × 0 off the UI thread, none when it lies past them, so that the picture is then decoded; D31, D32), an animation playing from the chat's cached frame without that decode, as on iOS, and a decoded animation not decoded again for a wider page, decoded again for a page it does not cover, as after a rotation, and decodes the whole picture once the zoom, the pinch's on Android and the wheel's or the trackpad's on desktop (`onZoom`), shows more than one view pixel per pixel of that frame, unless that frame is already whole (`CachedChatPicture.whole`) or an animation, whose frames play at canvas size, as on iOS; each fits the view at the zoom of the picture it replaces, tested on desktop by `ImageFullScreenZoomTest`; a picture that does not decode keeps the chat's picture, else its page is dropped, as when `getMedia` returns null |
| `desktopMain/.../platform/Images.desktop.kt`, `desktopMain/.../helpers/Utils.desktop.kt` | the caches bounded by bytes: 64 MiB of previews in place of 200, 128 MiB of pictures in place of 30 |
| `desktopMain/.../platform/AnimatedImage.desktop.kt` | renamed to `commonMain/.../platform/AnimatedImage.kt`, a file rename (D15); frames from the core in place of Skia's `Codec` (:76); at most five playing; the key `animation <file>` kept in the screen's `PictureScope` when the open or a frame is refused, or the picture is not animated |
| `desktopMain/.../item/ImageFullScreenView.desktop.kt` | the still (:42) is decoded in the box of its page, and whole once a wheel or trackpad zoom, reported by `onZoom`, passes that frame's resolution, through `chatImageOpen`, in `commonMain/.../item/ImageFullScreenView.kt`; a picture that opens full screen by itself after its download fits the window without the zoom overshoot (ep, 20 Dec): scroll zooms only after 300 ms without scroll events since it opened, so a trackpad scroll begun in the chat, with its momentum, does not zoom it, tested by `ImageFullScreenZoomTest` |
| `commonMain/.../chat/ComposeView.kt`, `androidMain/.../chat/ComposeView.android.kt`, `commonMain/.../helpers/Utils.kt` | picked media (:379-393) through `chatPrepareImage`, and the camera's picture (:25-26) through the same picked media; `unsupported`, a HEIC/HEIF or camera RAW picture, through the platform, as now; `tooLarge`, `refused` and `transient` show the decoding alert, unless another alert is shown, and a picture of any other signature that the sandbox does not decode is refused (ep, 24 Dec, S1 b) with the alert "This picture format can't be added" / "Save the picture as a file and attach it." (`unknownFormat`; ep, 25 Dec, S61 b), unless another alert is shown; `animation` as an animation, `animationBeyondOthers` as a file attachment; sending (:934; :188-235) uses the prepared file |
| `androidMain/.../helpers/GetImageView.android.kt`, `desktopMain/.../helpers/GetImageView.desktop.kt` | the profile picture (:151; :38) through `chatPrepareImage` with `square` true and without `picture`; `unsupported` decoded by the platform and cropped to its centre square; `tooLarge`, `refused` and `transient` show the decoding alert, and a picture of any other signature that the sandbox does not decode is refused (ep, 24 Dec, S1 b) with the alert "This picture format can't be used" / "Choose a picture in another format." (`unknownFormat`; ep, 25 Dec, S73 c); the five views that crop and resize the bitmap (WelcomeView.kt:79, GroupProfileView.kt:95, AddChannelView.kt:254, AddGroupView.kt:99, UserProfileView.kt:85) take the preview |
| `desktopMain/.../platform/PlatformTextField.desktop.kt`, `Modifier.desktop.kt` | a pasted (:178) or dropped (:40-63) picture without a file: the bytes of section 3, written by `transferredPictureFile` of `Images.desktop.kt` to a temporary file, a CF_DIB as a `.dib` file without the JDK's palette, and prepared by `processPickedMedia` with `transferred` true, with `dib` true for a `.dib` file; a picture offered only in other forms, such as Java's image object, ICO or AVIF, shows the alert "This picture format can't be added", and a paste of such a picture beside text pastes the text; `saveInTmpFile` and `BufferedImage.hasAlpha` removed, as no caller remains |
| `commonMain/.../helpers/ChatWallpaper.kt`, `LinkPreviews.kt` | a wallpaper file (:289) with `origin` 1, off the UI thread for the chat and the theme settings: they show the cached bitmap of the file at once, else the background colour until the picture is ready; a wallpaper the sandbox refuses or reports unsupported is not shown, and no platform decoder reads it; a website picture (:128) written to a temporary file and prepared with `picked` false and without `picture` |
| `commonMain/.../platform/Core.kt`, `commonMain/cpp/android/simplex-api.c`, `commonMain/cpp/desktop/simplex-api.c` | the JNI of the new exports |
| `common/build.gradle.kts` | Coil removed (:113-114) |
| `desktopMain/.../DesktopApp.kt`, `commonMain/.../platform/Images.kt`, `Core.kt`, `androidMain/.../platform/Images.android.kt`, `commonMain/.../App.kt`, `desktopMain/.../platform/Images.desktop.kt`, test seams | `WakeClock` internal, though in the app only DesktopApp.kt uses it, with its clocks as parameters, `System::currentTimeMillis` and `System::nanoTime` by default, as the app constructs it: `aWallClockAheadOfTheMonotonicClockByASuspendIsAWake` and `aWatchedWakeClockReportsAWakeWithoutAWindowEvent` of BackgroundDecodeTest advance the wall clock past the monotonic one, as a suspend does, since a test cannot suspend the machine; `PictureScope`'s `failuresRecur`, `transientFailuresRecur` by default, as the app constructs every scope: `aPictureThatFailsTwiceIsRefusedOnlyWhereFailuresRecur` of BackgroundDecodeTest and `anAnimationThatFailsTwiceIsNotOpenedAgainWhereFailuresRecur` of AnimationPlayerTest check the rule of 32-bit Android on desktop; `chatPrepareImage` replaceable, as master's `chatSendCmdRetry`, `chatParseMarkdown` and `chatParseUri` are: PickedPicturesTest and `aWallpaperPickedOverThePresetIsAppliedAndSaved` of ChatWallpaperTest run picked pictures, profile pictures and wallpapers on its JSON, as the JVM of `:common:desktopTest` loads the core library only in PictureSandboxTest and PictureBenchTest, with `PICTURE_SANDBOX_LIBS`, which CI sets only in the step that runs these two; `previewWarmUpInputs` public, though in the app only `previewWarmUp` of its file calls it: `theSixWarmUpInputsDecodeAsStills` of Android's PictureSandboxTest decodes each input, as the warm-up runs only in a 32-bit process on an x86 device, starts with the app before a test runs and keeps no result, and an instrumented test of the android module sees no `internal` declaration of the common module; `rememberUserPictureScope` internal, though in the app only `StartPartOfScreen` of its file calls it: `aRefusalInTheChatListIsTriedAgainAfterASwitchToAnotherProfileAndBack` of BackgroundDecodeTest composes a profile picture in its scope and switches to another profile and back, as `StartPartOfScreen` provides it to the whole chat list, `ChatListView`; `pictureSize` public, though in the app only `filePictureSize` of its file calls it: the PictureSandboxTest of desktop and of Android, and Android's PictureBenchTest, read the size of a file, a data URI and a saved wallpaper through it, as an instrumented test of the android module sees no `internal` declaration of the common module; `previewSize` public, though in the app only `previewCoverBox` and `rememberPreviewSize` of its file call it: Android's PictureSandboxTest, and desktop's PictureSandboxTest and BackgroundDecodeTest, read a preview's size through it, public for the same reason as `pictureSize`; `MAX_PICTURE_SIDE` public, though in the app only Images.kt reads it: Android's PictureSandboxTest sizes a chat picture's box by it, and the PictureBenchTest of Android and of desktop master's decode, public for the same reason as `pictureSize`; `offersPictureWithoutText` of Images.desktop.kt internal, though in the app only `clipboardOffersPictureWithoutText` of its file calls it: PickedPicturesTest gives it transferables of a picture, a picture with text, text and none, without the system clipboard (awaiting ep's re-approval) |

### 6.5 Builds and documents

- The module is generated by `cbits/media-sandbox/tools/generate.sh` before the core is compiled, in each build of
  each environment (D19): in the builds of `flake.nix` (iOS, Android, macOS and Linux libraries) through
  `scripts/nix/media-sandbox.nix`, with wasi-sdk and wasm2c as its derivations and its assertion that the submodules
  are present, CI's Nix steps checking out every submodule recursively; in the other builds through
  `cbits/media-sandbox/tools/prepare.sh`: the Dockerfiles of the CLI, the relay, the store service, support-bot-light, the
  support bot and the calculator bot, the CLI's and the last four leaving `cbits/media-sandbox/generated` out of their build
  context (the CLI's by `Dockerfile.dockerignore`) and the last four copying cbits without `.git`, where prepare.sh builds wasm2c
  in each build, as in the job `sandbox-sanitizers` with guard pages, whose checkout's `.git` is removed first; the desktop and iOS
  build scripts, the Windows one included; the reproduction script; and CI, whose checkouts take the submodules
  through scripts/ci/submodules.sh, without the test submodules of wabt and simde.
  wasi-sdk and wabt are pinned in each.
- `scripts/desktop/build-lib-linux.sh` links libsimplex.so with `cbits/media-sandbox/hidden-symbols.map` as its version script,
  and `scripts/desktop/build-lib-mac.sh` with `hidden-symbols.txt` as its `-unexported_symbols_list`.
  Both Android libraries of `flake.nix` export only `chat_*` and `hs_init*` (master's `libsimplexExports`),
  Windows only the names of `libsimplex.dll.def`, and the iOS framework only those of `exported_symbols.txt`.
- `docs/dependencies/README.md` and `docs/dependencies/licences/apps/<library>`: the notices of each library compiled
  into the module, of wasi-libc (musl, cloudlibc) and of wasm2c and simde.
- `docs/guide/send-messages.md`: the share sheet's alert, animations sent as files, pictures in other formats.
- `docs/CHAT-RELAY.md`, `Options.hs`: `.webp` for profile pictures.

## 7. Tests

| Rule | Test |
|---|---|
| R1 | sandbox tests: every reader on valid, truncated and altered inputs returns a picture, a refusal or "unsupported"; the probe reports only the HEIC/HEIF and camera RAW signatures of the readers' table as unsupported, and AVIF, JPEG XL, ICO, PSD, BigTIFF and other signatures as an unknown format (`testUnsupported`; ep, 24 Dec, S1 b); a probe record whose format differs from the first passed to the import `format`, such as an unsupported one after JPEG, or that follows no format, is refused as invalid output, and a later format does not replace the first (`testModuleOutputChecks`; ep, 25 Dec, S63 d); a module trap, a guard-page fault and a recursion past the call depth limit return a refusal; sanitizers: the two CI jobs `sandbox-sanitizers` build the host and the module with ASan and UBSan, one with the memory of 32-bit builds and one with the guard pages of 64-bit builds, and replay every test image on disk of the sandbox tests through header reads, decodes and prepares without a report and with at least the decodes these images give (`tools/fuzz.c`, `tools/sanitize.sh`), with deadlines of 60 s, so not testing deadlines; its libFuzzer target runs on demand outside CI; iOS `check-picture-decoders.py` and Kotlin `PlatformDecodersTest`: the platform decodes only at the sites of part 1, section 8 |
| R2 | app tests: the funnels draw pixels from the core and a refusal shows the placeholder, on replaced core functions in desktopTest (`ReceivedPicturesTest`, `PickedPicturesTest`; a prepared picture sent from a draft and after a failed send, `ComposedPicturesTest`), and on the core in desktop-linux's JVM and android-emu's app process (`PictureSandboxTest`) |
| R3 | picture-bench `--quality` (dispatch input `bench_quality`): the pictures of scripts/ci/picture-quality.tsv prepared by master's pipeline and by the module, scored with SSIMULACRA 2 against the source resized by Lanczos, at the same output size and at the sizes the search reaches, with the bytes of each output; `/Image resize/`: the digest of each output of `prepare` on tests/fixtures pictures and on generated ones, and of the pixels shown and prepared of libspng's test images and of PNGs with RGB and grey profiles, the same on every platform, as a regression test of the module's own output, and one call with a file and a preview equal to separate calls; `/Mobile API Tests/` for each export and status |
| R4 | `testSharedPictureOverMemoryLeft` of PictureSandboxTests, with the share extension's ShareModel.swift compiled into SimpleX Snapshots: a picture over the memory left gives the alert and its file to send as a file, and within it the picture and its preview |
| R5 | sandbox tests: an endless loop ends at its deadline and an allocation over the limit is refused, on every CI platform, the core's Android and iOS compilers included; the module memory that the probe of each input up to 64 KiB needs, measured after the probe of a display call, which has no header read's memory cap, is printed with the input's size and format, and its header read gives the header or is refused as too large (`testHeaderReadMemory` of ImageTests.hs: the inputs of `testHeaderMemory`, previews of 14000 characters that `prepare` makes, JPEGs with an EXIF segment and an ICC profile, a progressive JPEG, a PNG with an ICC profile, a GIF and a WebP of many small frames, a TIFF with an ICC profile, and a JPEG of 14000 empty APP1 segments); in 64-bit builds, where the factor of section 1 is 1, the host gets the deadlines of the three limit sets and the CPU time of a header read for a normal phone (`testSlowPhoneFactor`), and the tests that time a deadline expect these values; the size reads' 5 ms and 20 ms are `ChatConfig`'s defaults (`testMediaSizeTimeLimits`); on 64-bit and 32-bit Android, a preview's frame that outlasts its deadline in the module, a progressive JPEG of 500 scans, ends within a third of its decode under pickedLimits (`aStillDecodeOutlastingItsDeadlineIsStoppedInItsModule`); decodes complete while their host threads receive the deadline signal from elsewhere every millisecond (`testDecodesUnderSignals`, Linux and macOS); Android's `PictureSandboxTest` skips this test, as Android CI runs the app only under ARM translation, whose translator stops delivering signals to threads under that rate, a rate the app's own calls do not reach |
| R6 | app tests: a preview refused once and then decoded is shown; a preview requested again after its retry pause ended, as no view waited for it, is decoded again, not shown as the error placeholder; a refused key is not decoded again while its chat stays open; it is decoded again in another chat, when its chat opens again, after the foreground or the wake, and in the chat list after a switch to another profile and back; a key that the chat list and a chat request together is refused in both sets, and decoded again in neither while they stay open; a notification's picture is decoded once, off the thread that posts the notification, in a box of 256 × 256, and not again after its refusal; a notification that waits for its picture is shown once, with the picture decoded within the limit, else at the limit without it; an animation refused at its open or at a frame is not opened again in its set, and is opened again in another; a picture or an animation that fails transiently twice is not opened again in a set where failures recur (32-bit Android), and is opened again in a set where they do not |
| R7 | desktopTest and PictureSandboxTests of SimpleX Snapshots: a sixth animation shows its first frame, also one that played before it was hidden (`anAnimationThatPlayedShowsItsFirstFrameWhileItWaitsForASlot`) or left the window (`testSixthAnimationShowsItsFirstFrame`); the timing of section 2 |
| R8 | `picture-bench` (tests/PictureBench.hs), on a dispatch of build.yml with input `bench`, at -O2, on Linux x86-64, Linux aarch64 and macOS aarch64: master's send, two decodes and resizes by master's code in tests/Simplex/Chat/Image.hs, against one `chat_prepare_image`, alternating on one runner, with the peak RSS of each in a child process, and the time of `chat_image_open` with its frame; its job summary is linked in the pull request's description; library changes each with their own A/B; the display against the platforms' decoders, and the NDK's clang, in parts 4 and 5; memory of 10, 20 and 40 animations on desktop and Android |
| R11 | `/Mobile API Tests/`: both limit sets, the pixel limit of pictures from others in every format, picked animations beyond othersLimits opened as status 3 |
| R12 | `/Mobile API Tests/` and app tests: HEIC, a DNG and a NEF are reported `unsupported` by `chat_prepare_image` and converted by the platform, and a desktop pick of a DNG-tagged TIFF is converted by the JDK; an AVIF, a PDF and a BigTIFF are refused by `chat_prepare_image` as `unknownFormat` (ep, 25 Dec, S72 b), and a desktop pick of a WBMP for a message shows the alert "This picture format can't be added" (ep, 25 Dec, S61 b), for a wallpaper or a profile picture the alert "This picture format can't be used" (ep, 25 Dec, S73 c), and no wallpaper file is written (ep, 24 Dec, S1 b), and on replaced core functions a picture picked to send, a profile picture or a wallpaper of `unknownFormat` shows its alert and one of `refused` the decoding alert (`aPickedPictureInAnUnknownFormatShowsTheFormatAlertAndARefusedOneTheDecodingAlert`, `aProfilePictureOrWallpaperInAnUnknownFormatCannotBeUsedAndARefusedOneShowsTheDecodingAlert` of `PickedPicturesTest`); an ICO and an AVIF return status 1 from `chat_image_open`, the AVIF in a box of 0 × 0, and a preview of an ICO is opened once, without the retry pause, and its 16:9 size is read once, in any chat and after `clearRefusedPictures` (`aPreviewInAFormatTheCoreDoesNotDecodeIsOpenedOnceAndItsSizeIsReadOnlyOnce` of desktop's `PictureSandboxTest`, `testPreviewInAFormatTheCoreDoesNotDecodeIsOpenedOnceAndItsSizeIsReadOnlyOnce` of iOS's `PictureSandboxTests`) (awaiting ep's re-approval); on iOS a picked ICO is `unknownFormat` and shows an alert (`testComposedPictures`); on iOS a text pasted beside a picture by the editor's Paste, and a text attachment beside a named JPEG attachment and a HEIC attachment without a file name, are skipped without the decoding alert, and the pictures are attached (`testPastedTextBesideAPictureSkippedWithoutTheDecodingAlert`, `testPastedTextAttachmentBesideAPictureSkippedWithoutTheDecodingAlert`), as is a JPEG attachment without a file name (`testPastedOrDroppedPicturePreparedOffTheMainThread`), and `isImageFile`, the check of an attachment not named as a picture, returns true for the HEIC/HEIF brands and camera RAW signatures of `testUnsupported` and false for an AVIF and a text (`testHeifAndCameraRawAreImageFilesButAvifAndTextAreNot` of SimpleX Unit Tests); a pasted profile picture that the sandbox refuses shows the decoding alert, and one in an unknown format an alert (`testPastedProfilePictureIsASquarePreview`); a picked wallpaper is stored as JPEG or PNG, also when the platform converts it, and a wallpaper file of a format the sandbox does not read is not shown; an imported theme's wallpaper names only a file of the wallpapers, and a stored path such as `../x` resolves inside the wallpaper directory, and one whose last component is empty, `.` or `..` names no file |
| R13 | `/Image resize/` and the sandbox tests: JPEGs past warnings and cut off, PNGs cut off, a PNG's private chunk of 32 MiB skipped within 8 MiB of module memory, a PNG still with a converted 4 MiB colour profile shown within 16 MiB of module memory above the same PNG without it, a CMYK JPEG still of 16384 × 64 shown at 12288 × 48 and at 16384 × 64 with a converted 768 KiB CMYK profile in 13 APP2 chunks within 2688 KiB of module memory above the same JPEG without it, Adobe CMYK, the colours of a CMYK and a YCCK JPEG and of a contiguous and a planar CMYK TIFF in strips with a CMYK profile, and of both JPEGs without one, shown whole and reduced and prepared whole and within 8 × 8, as PNG and as JPEG, the JPEGs and TIFFs with a CMYK profile shown and prepared in sRGB, or in Display P3 when the profile's full cyan is outside sRGB (ep's S66 a, 25 Dec), the colour of every pixel of a contiguous and a planar CMYK TIFF in tiles with a CMYK profile and a tile clipped at the picture's right edge, shown and prepared, the plain colours without Display P3 of the CMYK JPEG and the TIFFs in strips with an RGB Display P3 profile, with its own curves and with linear ones, shown whole and reduced and prepared (ep, 25 Dec, S71 b), colours of other profiles, TIFF codecs |
| Without an iOS app test | a full screen picture whose item was swiped away during its decode is not shown, its screen-size frame (`chatItem.id` in the `.task` of `FullScreenMediaView`) and its whole picture (`chatItem.id` in `loadWholeWhenZoomedPast`), and a zoom after a swipe back decodes the whole picture, also after a failed whole decode, as the swipe clears `wholeFailed` with the zoom, and an item whose file does not decode is skipped toward older items after a swipe that way, as only the view's drag gesture changes its item and sets that direction; the mark of an item whose file did not decode cleared when the item changes or decodes (`undecodable`), as a skip on the mark happens only at the end of a slide, which the drag gesture starts; the widest cached frame of an item whose file does not decode shown in place of its preview while its slide runs (`nextImage`), as only the drag gesture starts a slide; a screen-size frame that ends after the whole picture leaves it (`fills` before the `.task` assigns), as only a rotation during a whole decode orders them so; the widest frame of a file shown after a swipe once the cache has dropped a wider one (`largestCachedPicture`), as `loadedPictureCache` is private and NSCache evicts in no fixed order; the box of a reaction menu's avatar (`profileMenuItem`, with the menu's `displayScale` and `pictureScope`), shown only in a context menu; the own set (`NewPictureScope`) of a chat's forward and item info sheets, of the new chat sheets of the chat list's banner and of the address sheet of What's New, as each is presented by a private state of its view, which only a button or a menu item sets, while `testEachPresentedSharePickerRefusesWithinItsOwnScope` checks the share pickers' own sets; the large file alert for an animation (`withinMaxFileSize`) and an `animationFile` sent as a file (`mediaContent` in `sendMessageAsync`), as both run only in private methods of `ComposeView`, which read its compose state and environment objects; which alert a picture in an unknown format shows when it is picked to send, as a profile picture or as a wallpaper (`unknownFormatAlert` of `loadImageFileFromURL`, `pastedProfileImage`), as `AlertManager` keeps a SwiftUI `Alert`, whose title a test cannot read, while `testComposedPictures` and `testPastedProfilePictureIsASquarePreview` check that an alert is shown; the pasteboard items that "Paste image" of the attach menu loads, as its button runs only in the body of `ComposeView`, by the rule of the editor's Paste, which `testPastedTextBesideAPictureSkippedWithoutTheDecodingAlert` checks; ShareView's Cancel of a picture too large to prepare and the share list's chats shown before their pictures are decoded, as ShareView.swift is not compiled into SimpleX Snapshots; `getLinkPreview`'s read of the website's picture, which needs the network |
| Without an Android app test | the translated 32-bit warm-up's start with the app, its rule of at most five decodes per input until one ends within 20 ms, and the wait of a preview's first decode for it: the warm-up starts in `SimplexApp.onCreate`, before an instrumented test can replace `chatImageOpen` to hold it or to start a decode before it ends, and a test of its effect, a first preview of each format opened once, would depend on the previews earlier tests decode and on the translator's slow windows; `theSixWarmUpInputsDecodeAsStills` checks that each input decodes as a still; the 4096 pixels per side of the boxes on Android 8.0–8.1, `maxDrawnSide` there: `pictureBox` (a row's picture or video preview, a chat item's link preview, the full screen's placeholder and video preview, a wallpaper and an imported theme's saved picture), a Markdown picture's box, `chatPictureBox`, `squarePictureBox` and `sourceBox`, as CI runs the Android app tests on emulators of API 34 and 30 (`scripts/ci/android/install-sdk.sh`) and `maxDrawnSide` is set once, from `Build.VERSION.SDK_INT` on Android and as 16384 on desktop; `aChatJpegIsDecodedFittedToItsShownWidth` and `aPreviewMarkdownAndThemePictureAreDecodedWithin4096PixelsPerSideOnlyOnAndroid8` check `chatPictureBox`, `pictureBox` and a Markdown picture's box at 4096 on an Android 8 device only, and desktop's `aMarkdownPictureIsOpenedInTheWindowsWidthWithinTheModulesLargestSideAnd4320PixelsHigh` a Markdown picture's width within desktop's 16384; the factor of 32-bit builds (`slowPhoneFactor` of section 1), as CI runs the core's tests only in 64-bit builds, where `testSlowPhoneFactor` and the tests that time a deadline expect the factor 1, and android-armv7a, the one CI workflow that tests a 32-bit build, runs the app's smoke test and `PictureSandboxTest`, which check no time limit's value: `aStillDecodeOutlastingItsDeadlineIsStoppedInItsModule` compares two durations |
| App workflows | desktop-linux: picked, pasted and dropped pictures and an animation; android-emu: pictures picked in Google Photos, which answers the app's `ACTION_PICK`, the 32-bit core; ios-sim: picked pictures, with animations in PictureSandboxTests (R7) |
| Media sizes | `/media sizes/`: the preview's size of image, video and link items; an image's file size when sent, forwarded, and received over XFTP and in SMP chunks, plain and encrypted, in its orientation; a size beyond the first 16 KB keeps the preview's, a bad preview has none; a WebP file over 16 KB has its size; an edit that replaces a link preview, sent and received, direct and in a group for its sender and members, and a later update of its priority alone while measuring is off keeping its size, direct and in a group, as does a later edit of its text alone in a group; an edit of an image's caption or image data keeping the file's size on both sides without reading the file again, which the test replaces once the size is stored, also while measuring is off, and an edit of the image into a text leaving no size (D31); a contact request whose message is replaced by a request with the same message id, and one whose text alone is replaced while measuring is off keeping its size; a business request's replaced message is not tested, as a later request reaches it only after the first acceptance failed; the welcome message of an address; note folder items, also after an edit, and after an edit of the text alone while measuring is off; nothing measured without the opt-in, nor when a chat loads; a read past its time limit has no size; the apps' read of a file's size, `chat_image_open` in a box of 0 × 0: a WebP whose bytes past its first 16 KB are invalid has its size, plain and encrypted, and a JPEG whose frame header lies past them has none (`testImageHeaderPrefixCApi` of MobileTests.hs); the apps' box of a row: the file's saved size, without a read, else the size in the file's first 16 KB once read, the row laid out from the preview until then, read once in a scope and kept, a missing file not read, else the preview's saved size when those bytes give none, a refusal read again only in another scope, else the preview's size, else 16:9 (`aRowTakesItsShapeFromTheFilesSavedSizeElseTheFilesFirstBytesElseThePreviewsSavedSizeElseThePreviewElse16To9` of BackgroundDecodeTest; `testMediaSizeFromTheFilesSavedSizeElseTheFilesFirstBytesElseThePreviewsSavedSizeElseThePreviewElse16To9`, `testLoadedPictureSizeReadOnceFromTheFilesFirstBytesWhenItsSavedSizeIsNotTheFiles` and `testBubbleTakesTheShapeInItsFilesFirstBytesOnceTheyAreReadUnlessItsFilesSizeIsSaved` of PictureSandboxTests), and on a desktop linked to a mobile the size in the file's first 16 KB once the file arrives from the mobile (`aRowTakesTheShapeInItsFilesFirstBytesOnceItsRemoteFileRequestEnds` of BackgroundDecodeTest); the first 16 KB of the rows' files read one at a time on Android and desktop (`rowsReadTheSizesInTheirFilesFirstBytesOneAtATime` of BackgroundDecodeTest); a chat list's square of a picture, a video or a link preview with `media` opens no preview in a box of 0 × 0 (`aChatListSquareOfAnItemWithASavedSizeReadsNoPreviewSize` of BackgroundDecodeTest, `testChatListSquareOfAnItemWithASavedSizeReadsNoPreviewSize` of PictureSandboxTests), and the square of a picture that replaces a chat's last picture takes the shape of its own preview until its own file's first 16 KB are read, not the shape read for the previous picture (`testChatListSquareOfAPictureReplacingTheLastOneTakesTheShapeOfItsPreviewThenOfItsFilesFirstBytes` of PictureSandboxTests); `/media sizes recorded for the apps/` writes tests/fixtures/api/media; the iOS notification extension starts the chat without `media_sizes` (`testExtensionStartsChatWithoutReadingPictureSizes` of SimpleX Unit Tests), and the share extension with it (`testShareExtensionStartsChatReadingPictureSizes` of PictureSandboxTests) |

Before a release: a bitmap copied on Windows from another app, such as Paint, is pasted and sent.

## 8. Order of work

```mermaid
flowchart LR
  P1["1. sandbox: module, host, API, generation in every build, tests"] --> P2["2. core: exports and callers through the sandbox"]
  P2 --> P3["3. library patches with measurable gains"]
  P2 --> P4["4. iOS"]
  P2 --> P5["5. Android and desktop"]
```

The five parts are commits of one pull request, #8538 (D30). Each part is reviewed by an agent that did not write it,
against R9 and D14-D16, before it reaches the user.
