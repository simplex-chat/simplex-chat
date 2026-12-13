# Pictures decoded in a sandbox: specification

Part 3 of the plan, for the agents who implement it and for code reviewers. Part 1:
[1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

This specification follows the recommended answer of Q1 (the module generated during each build).
A different answer changes only the build steps of section 6.5.

## 1. Types

The sandbox's Haskell API, module `Simplex.Chat.MediaSandbox`:

```haskell
data Input = InputBytes ByteString | InputHandle Handle | InputFd Fd

data Source = SourceReceived | SourcePicked

data PictureFormat = PFJpeg | PFPng | PFWebp | PFGif | PFBmp | PFTiff

data Header = Header {width :: Int, height :: Int, format :: PictureFormat, animated :: Bool}

data Picture = Picture {width :: Int, height :: Int, rgba :: ByteString}

data OutputFormat = OFAuto | OFJpeg | OFPng

data Output
  = OutputFile {maxBytes :: Int, format :: OutputFormat}
  | OutputDataUri {maxChars :: Int, square :: Bool}

data Refusal = RTooLarge | RDeadline | RMemory | RTrap | RFormat | RInvalid Text

readHeader :: Source -> Input -> IO (Either Refusal Header)
decode :: Source -> Input -> Int -> IO (Either Refusal Picture) -- the longest side of the box
prepare :: Source -> Input -> [Output] -> Maybe Int -> IO (Either Refusal [ByteString]) -- the memory left, in MB
openFrames :: Source -> Input -> Int -> IO (Either Refusal Frames)
nextFrame :: Frames -> IO (Either Refusal (Maybe (Picture, Int))) -- the frame and its delay in ms
closeFrames :: Frames -> IO ()
```

Limits, computed by the API from the source and the header (R5):

| | Received | Picked |
|---|---|---|
| Memory | `maxDecodeMemoryMB` of Image.hs: 512 MB on mobile, 1024 MB elsewhere; the share extension's memory left, when lower | as received |
| Deadline | 10 s + 2 µs per pixel of the header | 10 s + 50 µs per pixel of the header |
| Sides | master's: JPEG 65,500 px, PNG 16,384 px, 268 MP | as received |

## 2. State machines

A sandbox call, in the host:

```mermaid
stateDiagram-v2
  [*] --> Waiting: request from any thread
  Waiting --> Running: a host thread is free; deadline armed
  Running --> Done: outputs copied and size-checked
  Running --> Refused: memory limit (RMemory)
  Running --> Refused: watchdog at the deadline (RDeadline)
  Running --> Refused: trap or guard-page fault (RTrap)
  Running --> Refused: unsupported or invalid input (RFormat, RInvalid)
  Done --> [*]
  Refused --> [*]
```

| State | Owner | Exit |
|---|---|---|
| Waiting | the caller's thread, blocked | a host thread takes the request |
| Running | a host thread, with a stack sized from the module's call-graph bound | the module returns, traps, or the watchdog interrupts it |
| Done, Refused | the caller's thread | the result is returned |

An animation in an app:

```mermaid
stateDiagram-v2
  [*] --> Closed
  Closed --> Open: shown, and fewer than five open (R7)
  Open --> Open: next frame at its delay
  Open --> Closed: hidden, ended, or refused
  Closed --> Still: five already open: the first frame is shown
```

A refused picture in a funnel (R6): the funnel keeps the key (data URI, or file and size) in a set for the session;
a key in the set returns the error placeholder without a call. The set is cleared when the app returns to the
foreground (iOS) or the system wakes (Android, desktop).

## 3. Flows

Display, data URI or received file:

```mermaid
sequenceDiagram
  participant F as App funnel
  participant C as Core export
  participant A as Sandbox API
  participant H as Host thread
  participant M as Module
  F->>F: cache hit, or key in the refused set?
  F->>C: chat_decode_image(source, crypto args, max side)
  C->>A: decode SourceReceived input side
  A->>H: header, then decode, with limits
  H->>M: decode within the box
  M-->>H: RGBA, or trap
  H-->>F: width, height, RGBA, or refusal
  F->>F: bitmap into master's cache, or key into the refused set
```

Sending, picked, pasted, dropped, camera or shared:

```mermaid
sequenceDiagram
  participant E as Entry point
  participant C as Core export
  participant M as Module
  E->>C: chat_prepare_image(path or fd, sizes, memory left)
  C->>M: one call: decode, resize, sharpen, search, encode both outputs
  M-->>C: sent picture and preview data URI, or refusal
  C-->>E: JSON
  E->>E: compose shows the preview through its funnel
```

The CLI and bots: `loadImageData` (Commands.hs:208) and `imagePreview` (Commands.hs:232) call `prepare` with one output.

## 4. API

Core exports in Mobile.hs, by the decision to keep existing APIs (D16):

| Export | Status | Behaviour |
|---|---|---|
| `chat_resize_image`, `chat_resize_image_uri` | kept (Mobile.hs:167, :169) | one `prepare` call with one output; same arguments and results |
| `chat_resize_image_file`, `chat_resize_image_file_uri` | kept (Mobile.hs:171, :173) | as above, the file read by handle |
| `chat_resize_image_fd`, `chat_resize_image_fd_uri` | kept (Mobile.hs:175, :177) | as above, the file read by fd |
| `chat_prepare_image(char *path, int fd, int maxSize, int png, int maxPreviewSize, int memoryMB)` | new | one `prepare` call with both outputs; JSON `{"image": base64, "preview": dataUri}` or `{"error": text, "tooLarge": bool}`; `fd` is used when `path` is NULL |
| `chat_decode_image(char *source, char *cryptoArgs, int maxSide, int *width, int *height, uint8_t **rgba)` | new | `source` is a data URI or a file path; returns 0, or a refusal code; the caller frees `rgba` with `chat_free` |
| `chat_open_frames(char *path, char *cryptoArgs, int maxSide)` | new | a handle, or 0 |
| `chat_next_frame(int64 handle, int *width, int *height, uint8_t **rgba, int *delayMs)` | new | 1 for a frame, 0 at the end, a refusal code otherwise |
| `chat_close_frames(int64 handle)` | new | |

Why the new exports are necessary: master's exports return one encoded output per call,
so the two outputs of a sent picture would decode it twice, against D8; display needs pixels,
which no master export returns.

## 5. Database

No change.

## 6. Changes by module

### 6.1 The sandbox, `cbits/media-sandbox` of the simplex-chat package (D17)

The layout of simplexmq's cbits: our C files beside the third-party libraries as submodules, compiled through the
library's `c-sources` (simplexmq.cabal:348-371).

| Path | Contents |
|---|---|
| `cbits/media-sandbox/<library>` | submodules: mozjpeg, libspng, miniz, libwebp, wuffs, libtiff, zlib, skcms, stb, wabt (wasm2c runtime), simde, Compact-ICC-Profiles (sRGB, Display P3 and grey profiles), emscripten (SSE2 headers for libwebp, kept only with a measurable gain, D11) |
| `cbits/media-sandbox/patches/<library>/*.patch` | patches with a measurable gain (D11), applied when the module is generated |
| `cbits/media-sandbox/module/*.c` | the module's own sources: one reader per format (decode within a box, header), colour profiles converted for display, frames, master's pipeline in C (resize, sharpen, size and quality search, encode), the entries `header`, `decode`, `frames_open`, `frames_next`, `prepare` |
| `cbits/media-sandbox/generate.sh` | clang of wasi-sdk to WebAssembly, then wasm2c, into `cbits/media-sandbox/generated`, ignored by git; checks that no memory access can end more than 2 MiB past its address |
| `cbits/media-sandbox/host.c`, `host.h` | an instance per call; the input callback; output copies checked for size; memory with guard pages (4 GiB + 2 MiB per instance; bounds checks on 32-bit); one watchdog thread; host threads for calls |
| `src/Simplex/Chat/MediaSandbox.hsc` | the API of section 1 |

### 6.2 Core

| File | Change |
|---|---|
| `src/Simplex/Chat/Image.hs` | `decodeResizable` (:69), `resizeImage` (:216), `resizeImageDataUri` (:219) and the pipeline under them (:222-460) are replaced by `prepare`; `maxDecodeMemoryMB` stays |
| `src/Simplex/Chat/Mobile/File.hs` | `cResizeImage` (:204) calls `prepare`; `readFilePath`, `readFd` (:171-177) give an `Input` in place of reading the whole file; `hGetImage` (:179) goes |
| `src/Simplex/Chat/Mobile.hs` | the exports of section 4 |
| `src/Simplex/Chat/Library/Commands.hs` | `loadImageData` (:208) and `imagePreview` (:232) call `prepare` |
| `simplex-chat.cabal` | the library gets `c-sources` (host, wasm2c runtime, generated module) and `include-dirs` of cbits/media-sandbox, and drops JuicyPixels-jpeg-turbo, JuicyPixels-spng and JuicyPixels-stbir (:399-401); the test suite keeps them as master's reference |
| `cabal.project` | the hs-jpeg-turbo and JuicyPixels-stbir pins (:79-88) stay for the test suite |
| `.gitmodules` | the submodules of cbits/media-sandbox |

### 6.3 iOS

| File | Change |
|---|---|
| `SimpleXChat/ImageUtils.swift` | `imageFromBase64` (:429) and `getLoadedImage` (:22) call `chat_decode_image` and make a `UIImage` from the pixels; master's `imageCache` stays; the refused set (R6) |
| `Shared/Views/Chat/ChatItem/AnimatedImageView.swift` | frames from `chat_open_frames` and `chat_next_frame` in place of SwiftyGif's GIF data; at most five open (R7) |
| `Shared/Views/Chat/ComposeMessage/ComposeView.swift` | `loadFromURL` (:366-381) keeps the file and calls `chat_prepare_image`; the compose view shows the returned preview |
| `Shared/Views/Chat/ComposeMessage/NativeTextEditor.swift` | a pasted GIF (:241) is kept as a file, as picked ones are |
| `SimpleX SE/ShareModel.swift` | the picture (:435) goes to `chat_prepare_image` with the memory left; `tooLarge` shows the alert of part 1 (D13) |
| `SimpleXChat/ImageUtils.swift` | `downsampleImage` (:199) goes |
| `Shared/Views/Chat/ChatItem/MarkdownFileView.swift` | the size of an embedded picture (:124) from `chat_decode_image` |
| `SimpleXChat/Theme/ChatWallpaperTypes.swift` | a wallpaper file (:335) through `chat_decode_image` |

### 6.4 Android and desktop

| File | Change |
|---|---|
| `common/src/androidMain/.../platform/Images.android.kt` | `base64ToBitmap` (:37) from `chatDecodeImage` pixels; master's caches stay; the refused set |
| `common/src/desktopMain/.../platform/Images.desktop.kt` | `base64ToBitmap` (:37) and `loadImageBitmap` (:180) from `chatDecodeImage` pixels |
| `common/src/androidMain/.../helpers/Utils.android.kt` | `getLoadedImage` (:209) from `chatDecodeImage`; `getBitmapFromUri` (:317-343) replaced by `chatPrepareImage` on the content URI's fd |
| `common/src/desktopMain/.../helpers/Utils.desktop.kt` | `getLoadedImage` (:136) from `chatDecodeImage` |
| `common/src/androidMain/.../item/CIImageView.android.kt`, `ImageFullScreenView.android.kt` | Coil's GIF and image decoders (:37-60, :33-74) replaced by frames from the core |
| `common/src/desktopMain/.../platform/AnimatedImage.desktop.kt` | `rememberAnimatedImage` (:47) takes frames from the core in place of Skia's `Codec` (:76) |
| `common/src/androidMain/.../chat/ComposeView.android.kt` | the picked picture (:26) through `chatPrepareImage` |
| `common/src/commonMain/.../platform/Core.kt`, `cpp/android/simplex-api.c`, `cpp/desktop/simplex-api.c` | the JNI of the new exports |

### 6.5 Builds

The module is generated before the core is compiled, in each environment: `flake.nix` (iOS, Android,
macOS and Linux libraries), `Dockerfile.build` (Linux CLI and desktop), the Windows build script,
and CI. wasi-sdk and wabt are pinned in each.

The generated C is the same for every target. `generate.sh` writes the hash of its inputs (the submodule commits,
the patches, the module's sources, the tool versions and itself) beside the generated C,
and skips the generation when the hash matches. CI caches `cbits/media-sandbox/generated` by that hash.

## 7. Tests

| Rule | Test |
|---|---|
| R1 | sandbox tests: every format reader on valid, truncated and altered inputs returns a picture or a refusal; a module trap and a guard-page fault return `RTrap` |
| R2 | app tests on recorded responses: the funnels draw pixels from the core and call no platform decoder; a refusal shows the placeholder |
| R3 | `/Image resize/`: `prepare` equals master's pipeline byte for byte, with master's packages as the reference, on tests/fixtures pictures and on generated ones |
| R4 | iOS unit test of the share extension: a picture over the memory left gives `tooLarge` and the alert |
| R5 | sandbox tests: an endless loop ends at its deadline, an allocation over the limit is refused, on every CI platform |
| R6 | app tests: a refused key is not decoded again until the foreground or the wake |
| R7 | app tests: a sixth animation shows its first frame |
| R8 | a benchmark job, A/B on one runner against master, reported in the pull request; library patches each with their own A/B |

## 8. Order of work

```mermaid
flowchart LR
  P1["1. sandbox: module, host, API, generation in every build, tests"] --> P2["2. core: exports and callers through the sandbox"]
  P2 --> P3["3. library patches with measurable gains"]
  P2 --> P4["4. iOS"]
  P2 --> P5["5. Android and desktop"]
```

Each pull request is reviewed by an agent that did not write it, against R9 and D14-D16, before it reaches the user.
