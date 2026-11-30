# WebP images decoded by the core

A desktop user who picks a WebP image gets the alert "Decoding error", and the image is dropped from the message.
Link previews made by the core (#8297) fail for a page with a WebP `og:image` and for a link to a WebP image; the apps preview both today.
Bots get an error from `resizeImage` for WebP input; CLI users get one from `/set profile image file` and `--user-image-file` for a `.webp` file.
On Android 9 and later and on iOS, a picked WebP image is decoded by the platform after the core returns `""`; on Android 8.0 and 8.1, every picked `.webp` is sent as its file, with the preview decoded by the platform.

WebP input is decoded in the core by libwebp at commit `68dd1c30`, the commit of Chrome stable 158 and 159: still images, the first frame of animations, alpha and the ICC profile; the EXIF orientation is applied as for JPEG. Encoding WebP is out of scope.
libwebp's decoder and demuxer are compiled into the sandbox of [2026-11-28-core-image-sandbox.md](2026-11-28-core-image-sandbox.md).
libwebp decodes the image at the display size in one pass, as JPEG input is decoded. Output formats and colour profiles are unchanged.
The C functions are unchanged; the apps and the bots call them as now.

References are to branch `ep/core-webp` at the commit of this plan, based on master `8f5dfa3d4`.
Haskell paths without a directory are in `src/Simplex/Chat/`.
Kotlin paths start at `apps/multiplatform/common/src/`: `common/` is `commonMain/kotlin/chat/simplex/common/`, `desktop/` is `desktopMain/kotlin/chat/simplex/common/`, `android/` is `androidMain/kotlin/chat/simplex/common/`.
libwebp paths are at `68dd1c30`; a file name without a directory is in `src/dec`, `src/demux`, `src/dsp`, `src/utils` or `src/webp`.
Other sources:

| Name | Source |
|---|---|
| hs-jpeg-turbo | simplex-chat/hs-jpeg-turbo master `c1b5080`; pinned at `d0a4d95` (cabal.project:76-80) |
| libwebp, pinned | main at `68dd1c30`, 9 Oct 2026 (chromium.googlesource.com/webm/libwebp, mirrored at github.com/webmproject/libwebp, the submodule's URL until the fork in simplex-chat exists) |
| libwebp release | `v1.6.0`, commit `4fa21912`, 7 Jul 2025 |
| Chrome | chromium/src at tags `158.0.8127.88` and `159.0.8154.34` |
| libwebp test data | chromium.googlesource.com/webm/libwebp-test-data at `06ddd96e` |
| link previews | branch `ep/link-previews` of evgeny-simplex/simplex-chat at `3771cd6a`, simplex-chat/simplex-chat#8297 |
| SwiftyGif | kirualex/SwiftyGif at `5e861933`, pinned in apps/ios/SimpleX.xcodeproj/project.pbxproj:2883-2890 |
| Android | android.googlesource.com, tag `android-9.0.0_r1`: platform/external/skia and platform/frameworks/base |

## Acceptance

| Who | Before | After |
|---|---|---|
| desktop user, still WebP | alert "Decoding error", image dropped | compose preview; sent as `IMG_*.jpg` or `IMG_*.png` (Q2 b) |
| desktop user, animated WebP | alert "Decoding error", image dropped | compose preview of frame 1; the file sent as it is (Q2 b) |
| Android 9 and later (SDK 28+) user, still WebP | preview and image from the platform decode, upright by the EXIF orientation; log line `core returned no image` | preview and image from the core, upright by the EXIF orientation; the log line is absent |
| Android 8.0 and 8.1 (SDK 26–27) user, WebP | animated by its extension (android/platform/Images.android.kt:102-107): the file sent as it is, preview from `BitmapFactory` (Utils.android.kt:290) | the file sent as it is, preview from the core (D11) |
| iOS user, WebP file from the photo picker | preview and image from `UIImage`, after `""` from the core | preview and image from the core, upright by the EXIF orientation |
| user who types a link to a page with a WebP `og:image` (#8297) | preview fails | preview with the image |
| bot on the Node or Python library | `resizeImage` error | JPEG or PNG, with the next pinned core release |
| CLI user, `/set profile image file x.webp` | `unsupported image extension` | profile image set |
| user who picks a WebP image above 4320 pixels per side | as in the rows above | decoded by the core at the display size, as JPEG |
| user who picks a WebP image with a canvas side above 16384, or one that the sandbox stops at a limit of [2026-11-28-core-image-sandbox.md](2026-11-28-core-image-sandbox.md) | as in the rows above | as on master: the platform decode on Android 9 and later and on iOS, the alert "Decoding error" on desktop |

Evidence at review:
- the groups `/Image resize/` and `/Mobile API Tests/`, the test `/SimpleX chat client/profile tests/user profiles/set profile image from file/` and desktopTest pass in the reduced build; in desktopTest, a picked animated WebP image gets the core's recorded preview (Tests, "Apps");
- the test "should apply EXIF orientation of WebP" fails at `2c4ca02`, the commit before the fix, with sides 1000×307 for the expected 307×1000 ([run](https://github.com/simplex-chat/simplex-chat/actions/runs/45287298996));
- the test of display sizes fails at the commit with the tests alone, before the change (Tests; [run](https://github.com/evgeny-simplex/simplex-chat/actions/runs/45468115635) of `4e4e757cb2` on `ep/core-webp-tests`: decoded at 8641×16 for the expected 4320×8);
- the desktop-linux smoke test picks, previews and sends `webp/lossy.webp` and `webp/animated.webp`; desktop-linux, android-emu with the input `armv7a` and ios-sim run once at the head of the pull request, with the links and results in its description.

## Decode paths today

Core:

| Path | Input | WebP input today |
|---|---|---|
| `decodeResizable` (Image.hs:69-77) | bytes | `Left "unsupported image format"` (:77) |
| `cChatResizeImage`, `cChatResizeImageUri`, file and descriptor variants (Mobile/File.hs:153-169, 204-207), exported at Mobile.hs:167-177 | buffer, path, descriptor | `""` |
| `imagePreview` (Library/Commands.hs:232-238), for `/img` (:3578-3586) | file | refused by extension (:204-205, :3582) |
| `loadImageData` (Library/Commands.hs:208-224), for `/set profile image file` (:3699-3702) and `--user-image-file` (Core.hs:227-228) | file | refused by extension (:209-211) |
| `imageDataPreview` (Image.hs:229-232 at `3771cd6a`), for link previews (LinkPreview.hs:119, 125) | fetched bytes, at most 5 MiB (:88-89) | `Left`; a page of type `image/webp` refused (:505) |

Apps, with the platform decode after `""` from the core:

| App | Path | WebP input today |
|---|---|---|
| iOS | picker, `.imageFile`: `resizeImageFileToStrSize`, then `resizeImageToStrSize` of the `UIImage` (Shared/Views/Chat/ComposeMessage/ComposeView.swift:315-320); sending: `saveImageFile`, then `saveImage` (:1609-1614) | `""`, then `UIImage` encoded as JPEG or PNG for the core (SimpleXChat/ImageUtils.swift:132-158) |
| iOS | animated: `setGifFromData` throws without `kCGImagePropertyGIFDictionary` (SwiftyGif UIImage+SwiftyGif.swift:170-177), so `loadFromURL` returns `.simpleImage` (ComposeView.swift:336-353) | the first frame, as above |
| iOS | file type from the picker: `public.jpeg` when offered for items other than PNG and GIF, otherwise the file itself (Shared/Views/Helpers/ImagePicker.swift:92-95) | the WebP file, when `public.jpeg` is absent |
| iOS share extension | `downsampleImage`, then `saveImage` of the `UIImage` (SimpleX SE/ShareModel.swift:442-447, 525-534) | platform decode |
| Android | still, SDK 28 and later: `SimpleImage`, preview `resizeImageFileToStrSize(uri) ?: bitmapPreview()` (common/views/chat/ComposeView.kt:382); sending: `resizeImageFromUri` (common/views/helpers/Utils.kt:218-227) | `""`, log line, then `ImageDecoder` |
| Android | animated: `AnimatedImageDrawable` on SDK 28 and later; below SDK 28, every `.gif` and `.webp` by its extension (android/platform/Images.android.kt:102-107) | the file sent as it is (Utils.kt:229-254); preview from the bitmap (ComposeView.kt:375) |
| desktop | `.webp` is animated by extension (desktop/platform/Images.desktop.kt:175-178) | `bitmapPreview`: `ImageIO.read` returns null, `toComposeImageBitmap` throws, alert "Decoding error", media dropped (desktop/views/helpers/Utils.desktop.kt:163-175; ComposeView.kt:370-376, 397-399; apps/multiplatform/product/gaps.md:231) |

Link previews of the apps on master, replaced by #8297: Android and desktop decode the image with `loadImageBitmap`, WebP included (common/views/helpers/LinkPreviews.kt:43, 92-96, 124-128); iOS with `LPMetadataProvider` and `UIImage` (SimpleXChat/ImageUtils.swift:455-489).

## Design

Decided by the product owner, 2026-11-24:
- D6 (b): "then obviously we must be doing it, and for PNG too, if possible";
- the desktop picker in this pull request (D11): "We need to have desktop picker to test sending and receiving";
- the libwebp commit (Q1): "so I think we should clone/fork webp and use the same commit in our branch, and reference chrome using the same commit."

The other rows are recommendations to the product owner.

| ID | Choice | Options, recommended first |
|---|---|---|
| D3 | **First frame of an animation through the demuxer.** Frame 1 of `WebPDemuxGetFrame`, decoded by `WebPDecode` into a zeroed canvas at the frame offset: the pixels of `WebPAnimDecoderGetNext` for frame 1 (anim_decode.c:205-206, 357-386). | (a) demuxer and decoder: one canvas.<br>(b) `WebPAnimDecoder`: two canvases allocated at creation (anim_decode.c:140-145), then a copy out.<br>(c) `Left` for animations: link previews of animated images fail. |
| D4 | **RGB for opaque still images, RGBA otherwise.** The output format is chosen by `imageFormat` (Image.hs:51-67), unchanged. | (a) RGB or RGBA by the frame's alpha.<br>(b) RGBA always: a third more memory for opaque images. |
| D5 | **ICC profile and EXIF orientation as for JPEG.** The payload of the first `ICCP` chunk is passed to `colourProfile` (Image.hs:181-185): `CPDisplayP3` or `CPNone` (plan 2026-10-23, D25). The payload of the first `EXIF` chunk is passed to `exifOrientation` (Image.hs:107-129), and the image is turned by `orientImage` (:154-166), as JPEG input (plan 2026-10-23, D6). The payload is read as TIFF data from its first byte, tag `0x0112` of IFD0, as by the WebP codec of Android's `ImageDecoder` (Android: SkWebpCodec.cpp:102-108, SkJpegCodec.cpp:63-103, ImageDecoder.cpp:110-111), which decodes still WebP images picked on SDK 28 and later on master (Utils.android.kt:278-283, Utils.kt:218-227). `XMP ` chunks are ignored. | (a) EXIF orientation applied.<br>(b) EXIF ignored, as by dwebp (imageio/tiffdec.c:266-267, imageio/image_enc.c:413): a still WebP with orientation 6, picked on Android SDK 28 and later, sent upright on master, sent turned by 90 degrees. |
| D6 | **Decoded at the display size in one pass (b), decided by the product owner.** The canvas sides halved while a side exceeds 4320, as `displaySize` (Image.hs:90-96); libwebp's rescaler scales frame 1 to that size while it is decoded. Limits in [2026-11-28-core-image-sandbox.md](2026-11-28-core-image-sandbox.md). | (a) full size, halved by `fitImage`, as PNG: the canvas at full size, up to 768 MiB for 16384×16384 RGB.<br>(b) libwebp scaled decoding to the display size: the output at most 4320×4320; the pixel buffers of lossless frames and of alpha a window of rows (vp8l_dec.c:1200-1222, 1846-1894; alpha_dec.c:129-146). |
| D8 | **App fallbacks kept; iOS unchanged.** The platform path is kept for formats other than JPEG, PNG and WebP: HEIC on Android (Images.android.kt:99-100, ComposeView.kt:382), pasted and camera images on iOS (`.simpleImage`, ComposeView.swift:1596-1597), other types picked on iOS (ImagePicker.swift:92-95). Each app ships with its core; the fallbacks are kept for those formats. | (a) all kept.<br>(b) Android and iOS fallbacks removed: HEIC, pasted and camera images fail. |
| D9 | **CLI profile images from WebP; `/img` unchanged.** `loadImageData` accepts `.webp`; `/img` keeps `.jpg .jpeg .png .gif` (Library/Commands.hs:204-205), because a WebP file is sent as it is and desktop shows a received WebP file only as its preview (product/gaps.md:231). Bot libraries are unchanged and accept WebP with the next pinned core release (packages/simplex-chat-nodejs/src/release.ts:3 `core-7.1.4.0`, packages/simplex-chat-python/src/simplex_chat/_version.py:8 `core-7.1.3.0`). | (a) profile images only.<br>(b) `/img` too: WebP files that desktop recipients open only as previews. |
| D10 | **Link previews in the second merge.** In whichever of #8297 and this pull request is merged second, `image/webp` is added to the image types of `pageContent` (LinkPreview.hs:505) and to `Accept` (:388), with two cases in `/SimpleX chat client/link preview tests/` (tests/ChatTests/LinkPreviews.hs). `og:image` responses are decoded by signature (plans/2026-11-21-link-previews-core.md:274 on `ep/link-previews`). | (a) in the second merge.<br>(b) a commit on `ep/link-previews` now: its tests fail until WebP decoding is in master. |
| D11 | **Desktop picker (Q2 b).** Desktop: `.webp` is animated only with the animation flag of its `VP8X` chunk; the preview of an `AnimatedImage` with the WebP signature is made by the core first, on Android and desktop; the preview of a GIF is made from the bitmap alone, as now. Details in "Apps". | Q2. |
| D12 | **Licence notices.** libwebp's BSD-3-Clause `COPYING` and its `PATENTS` grant; details in "Licence notices". | |

## Open questions

```mermaid
flowchart TD
  Q1["Q1 libwebp commit:<br>68dd1c30, decided"] --> FK["fork of libwebp in simplex-chat"]
  FK --> Q4{"Q4 five commits after 68dd1c30"}
  Q4 -->|"a, recommended: all five"| F5["submodule: the fork's commit of 68dd1c30, the five and WEBP_ALWAYS_INLINE"]
  Q4 -->|"b: none"| F0["submodule: 68dd1c30 in the fork"]
  F5 --> B["merge"]
  F0 --> B
  Q3{"Q3 desktop picker<br>after this pull request"} -->|"a, recommended: kept"| B
  Q3 -->|"b: commented out"| P["separate pull request"]
```

| Q | Question | Options | Recommendation |
|---|---|---|---|
| Q1 | libwebp commit | (a) the release `v1.6.0`.<br>(b) `v1.6.0` until a release with `e7a90451`, `4391fdb0` and `bb3ad5bc`, then that release.<br>(c) main at `68dd1c30`, the commit of Chrome stable.<br>(d) `v1.6.0` with backported commits. | decided (c) by the product owner |
| Q2 | Desktop picker in this pull request | (a) core only: desktop keeps the alert for every WebP image.<br>(b) core and desktop picker (D11): about 20 lines of Kotlin, desktopTest cases and WebP cases in the desktop-linux smoke test. | decided (b) by the product owner |
| Q3 | Desktop picker after this pull request | (a) kept: a still WebP sent as JPEG or PNG, an animated WebP as its file, so that recipients of every version receive the kinds of images of master.<br>(b) commented out until the next version, in a separate pull request, as the product owner proposed. | (a) |
| Q4 | Commits of libwebp main after `68dd1c30` in the fork's commit | (a) the `src` and `sharpyuv` changes of `1844042d`, `85755959`, `90ffd412`, `f9c049d5` and `5c8c69eb`, in this order, with the definition of `WEBP_ALWAYS_INLINE` in src/webp/types.h from `bd19f549`, 7 lines, which `90ffd412` uses and `68dd1c30` lacks: 13 files changed, none added or removed, `utils.c` unchanged; their `tests/fuzzer` changes conflict with `68dd1c30` and are left out; `JuicyPixels-libwebp` of hs-jpeg-turbo branch `ep/webp-measure` is built with them, and its tests and the armv7 and sanitizer checks pass in CI ([run](https://github.com/evgeny-simplex/hs-jpeg-turbo/actions/runs/45529153591)).<br>(b) `68dd1c30` alone, the commit of Chrome 158 and 159. | (a) |

Implemented with Q1 (c), Q2 (b) and Q4 (b) until the fork exists; with Q4 (a), only the submodule's URL and commit change.

### Q1: libwebp commit

Decided (c), main at `68dd1c30` (9 Oct 2026). The product owner, 2026-11-24: "so I think we should clone/fork webp and use the same commit in our branch, and reference chrome using the same commit."

- Chrome stable 158 and 159 are built with `68dd1c30`: `src/third_party/libwebp/src` at `68dd1c3040d500f56fe7ffb754b1813fb64b5887` in [DEPS:2713-2714 at 158.0.8127.88](https://chromium.googlesource.com/chromium/src/+/refs/tags/158.0.8127.88/DEPS#2713) and [DEPS:2681-2682 at 159.0.8154.34](https://chromium.googlesource.com/chromium/src/+/refs/tags/159.0.8154.34/DEPS#2681).
- The submodule's URL stays `https://github.com/webmproject/libwebp` until the fork exists in simplex-chat; `68dd1c30` is an ancestor of its main.
- The 49 C files of libwebp's decoder and demuxer exist at `68dd1c30`; from `v1.6.0`, `src/utils/bounds_safety.h` and `sharpyuv/sharpyuv_avx2.c` are the files added in `src` and `sharpyuv`, and none is removed; `COPYING` and `PATENTS` are unchanged.
- At `68dd1c30`, the pixel buffers of a lossless frame and of lossless-coded alpha hold a window of rows (vp8l_dec.c:1200-1222, 1846-1894), and the alpha plane of a lossy frame a window of rows (frame_dec.c:729-731, alpha_dec.c:129-146).
- Q4 tested: the jobs `later-fixes-tests` and `later-fixes-check` of `ep/webp-measure` apply the changes of Q4 (a) onto the submodule from github.com/webmproject/libwebp, then run the tests of `JuicyPixels-libwebp` and `webp-check.sh` ([run](https://github.com/evgeny-simplex/hs-jpeg-turbo/actions/runs/45529153591)); without `WEBP_ALWAYS_INLINE`, src/dsp/dsp.h of `90ffd412` does not compile at `68dd1c30` ([run](https://github.com/evgeny-simplex/hs-jpeg-turbo/actions/runs/45514832350)).

## Apps (Q2 b)

```mermaid
flowchart LR
  subgraph Before
    W1["desktop: .webp picked"] --> A1["animated by extension"] --> B1["AnimatedImage"] --> C1["bitmapPreview: ImageIO.read returns null"] --> D1["alert Decoding error, media dropped"]
  end
  subgraph After
    W2["desktop: .webp picked"] --> A2{"VP8X animation flag"}
    A2 -->|unset| S2["SimpleImage: preview and JPEG or PNG file from the core"]
    A2 -->|set| N2["AnimatedImage: preview of frame 1 from the core, the file sent as it is"]
  end
```

- `readFileHeader(uri, size)` in common/platform/Images.kt: the first `size` bytes of the file, read through `URI.inputStream` (common/platform/Files.kt:192); `null` for a shorter file or a read error. `isWebpFile(uri)`: the first 12 bytes match `ImageFileType.WEBP` (Images.kt:32-41).
- `isAnimImage` of desktop (desktop/platform/Images.desktop.kt:175-178): true for `.gif`, and for `.webp` when `readFileHeader(uri, 21)` returns `RIFF`, 4 bytes, `WEBP`, `VP8X`, 4 bytes, and a byte with bit `0x02`.
- `processPickedMedia`, `AnimatedImage` branch (common/views/chat/ComposeView.kt:375): `preview = if (isWebpFile(uri)) resizeImageFileToStrSize(uri, maxDataSize = 14000) ?: bitmapPreview() else bitmapPreview()`, on Android and desktop. The preview of a GIF is made by `bitmapPreview` alone, as on master.
- Sending is unchanged: `SimpleImage` through `saveImage` or `desktopSaveImageInTmp` (Utils.kt:174-216), `AnimatedImage` as the file (ComposeView.kt:922-924).
- Specs: `apps/multiplatform/spec/client/compose.md:318`, step 2 of `processPickedMedia`; `apps/multiplatform/product/gaps.md:231`, the clause on picked WebP images.
- User guide: the image steps of `docs/guide/send-messages.md:34-50` stay true and unchanged.

## Link previews, after both merges (D10)

```mermaid
flowchart LR
  R["response to a link"] --> T{"Content-Type"}
  T -->|"text/html, application/xhtml+xml"| H["head scanner, then og:image"]
  T -->|"image/jpeg, image/png, image/webp: new"| I["the image itself"]
  T -->|other| F["failure with the type"]
  H --> D["imageDataPreview: decoded by signature"]
  I --> D
```

- `pageContent` (LinkPreview.hs:505): `["image/jpeg", "image/png", "image/webp"]`.
- `Accept` (LinkPreview.hs:388): `text/html,application/xhtml+xml,image/png,image/webp,image/jpeg;q=0.9,*/*;q=0.1`.
- Cases in `/SimpleX chat client/link preview tests/` (tests/ChatTests/LinkPreviews.hs at `3771cd6a`, the fetch tests with a local HTTPS server; `/Link preview/` holds the unit tests without servers):
  - a route `/image.webp` with `Content-Type: image/webp` beside `/image.png` (:340-341, :364);
  - a direct link to `/image.webp`, as `testImagePreview` (:141-148): a preview titled `image.webp`;
  - a page whose `og:image` is `/image.webp`, as `testPagePreview` (:121-130): a preview with the image.

## Licence notices

- `docs/dependencies/README.md`, after libspng:
  `[libwebp](https://chromium.googlesource.com/webm/libwebp): WebP decoding of resized images ([BSD-3-clause](./licences/apps/libwebp/COPYING) and [patent grant](./licences/apps/libwebp/PATENTS))`
- `docs/dependencies/licences/apps/libwebp/COPYING` and `PATENTS`: copies from the pinned commit.
- `docs/dependencies/README.md`, after the list: the WebP test images in `tests/fixtures/webp` are made from the repository's own test images and from images of one colour (Tests, "Fixtures"), under the licence of this repository.

## Tests

`tests/ImageTests.hs`, group "Image resize" (tests/Test.hs:98), new group "WebP decoding":
- decoding, each with `CPNone`, the samples written as dwebp writes PAM or PPM with the md5 of the output of dwebp 1.6.0 (Fixtures), and its data URI with limit 14000:

  | Fixture | Image | md5 | Data URI |
  |---|---|---|---|
  | `lossy.webp`, lossy | `ImageRGB8` 128×128 | `33817498…` of the PPM | `data:image/jpg;base64,` |
  | `lossless-alpha.webp`, lossless with alpha | `ImageRGBA8` 1000×307 | `16ddf590…` of the PAM | `data:image/png;base64,` |
  | `lossy-alpha.webp`, lossy with an `ALPH` chunk | `ImageRGBA8` 1000×307 | `ea2f149f…` of the PAM | `data:image/png;base64,` |

- animation, containers assembled in the test (`VP8X` with the animation flag, `ANIM`, two `ANMF`), decoded as `ImageRGBA8` of the canvas size with frame 1 at its offset and transparent pixels elsewhere:
  - `lossy.webp` at (0, 0) and at (32, 0) on 160×128, equal to the fixture `animated.webp`: the left 128 columns with the samples of `lossy.webp` and alpha 255
  - `lossless-alpha.webp` at (34, 16) and `lossy.webp` at (0, 0) on 1034×323: the samples of `lossless-alpha.webp` at the offset
- colour profile: a `VP8X` container with an `ICCP` chunk of `p3Profile` and the `VP8 ` chunk of `lossy.webp` is decoded with `CPDisplayP3`, and its JPEG and PNG image data with limit 261120 read back as `CPDisplayP3`; with rX 3/65536 above Display P3, `CPNone`
- EXIF orientation: a `VP8X` container with the `VP8L` chunk of `lossless-alpha.webp` and an `EXIF` chunk of orientation 6, the little-endian TIFF data of `orientationTiff`, which `testJpegOrientation` also uses, is decoded as `ImageRGBA8` 307×1000, the pixels of `lossless-alpha.webp` turned by 90 degrees clockwise
- chunks without their flags: a `VP8X` container with the alpha flag only, an `ICCP` chunk of `p3Profile`, the `VP8L` chunk of `lossless-alpha.webp` and the `EXIF` chunk of orientation 6 is decoded upright with `CPNone`, as the demuxer stores these chunks only with their flags (src/demux/demux.c:508-515)
- display size, as the JPEG test of display sizes: each image decoded by `decodeResizable` at the size of `displaySize`, every sample within 2 of its colour, the tolerance of the scaled-decoding test of JuicyPixels-sandbox (`unit_jpegScales`, JuicyPixels-sandbox/test/SandboxTest.hs:61-73 at `1c6626e`, with the same colour); an animation canvas of 16384×16384 with `lossy.webp` as frame 1 decoded at 4096×4096:

  | Fixture | Decoded size | Colour |
  |---|---|---|
  | `lossy-8641x16.webp`, lossy | 4320×8 | (200, 100, 50) |
  | `lossless-alpha-16383x16.webp`, lossless with alpha | 4096×4 | (200, 100, 50, 128) |
  | `lossy-alpha-4321x16.webp`, lossy with an `ALPH` chunk | 2160×8 | (200, 100, 50, 128) |
  | `lossless-alpha-9000x9000.webp`, lossless with alpha | 2250×2250 | (200, 100, 50, 128) |

- refusals, `Left`:
  - an animation canvas of 16385×128, frame 1 inside it: `image side exceeds 16384`
  - `lossy.webp` cut at half its length and by its last byte, and with the `RIFF` size increased by 1: `invalid WebP container`
  - `RIFF`, 4 bytes, `WAVE`: `unsupported image format`

`tests/MobileTests.hs`, "Images" (:103-110), cases added to the existing tests:
- `cChatResizeImageUri` on `lossy.webp`, limit 14000: `data:image/jpg;base64,`
- `cChatResizeImageFile` with `png = -1`, limit 100000, on `lossless-alpha.webp`: the PNG signature
- `cChatResizeImageFileUri` on `animated.webp`, limit 14000: `data:image/png;base64,`, recorded by `writeFixture` in `tests/fixtures/api/images/resize-file-uri.json`, keyed by `webp/animated.webp`, for desktopTest

`tests/ChatTests/Profiles.hs`, "set profile image from file" (:76, :1250-1255): `/set profile image file ./tests/fixtures/webp/lossy.webp` sets a `data:image/jpg;base64,` image of at most 12500 characters. Pattern `/SimpleX chat client/profile tests/user profiles/set profile image from file/`, added to the `ci-tests` block with the code.

Fixtures, `tests/fixtures/webp/`, made from the repository's own test images and from images of one colour by cwebp of the libwebp 1.6.0 release archive for Linux x86-64 (sha256 `1c5ffab7…`, signature of the WebP release key `6B0E6B70976DE303EDF2F601F9C3D6BDB8232B5D` verified), in CI (`.github/scripts/measure-fixtures.sh` of branch `ep/webp-measure`: the first three in [run](https://github.com/evgeny-simplex/hs-jpeg-turbo/actions/runs/45103156185), the images of one colour in [run](https://github.com/evgeny-simplex/hs-jpeg-turbo/actions/runs/45467468343), which also wrote the first three byte for byte); the md5 sums are of dwebp 1.6.0's output in the first run; dwebp 1.6.0 scales the images of one colour to their display sizes with samples within 1 of their colours, in the second. `animated.webp` is assembled from `lossy.webp`, and `testWebpAnimation` checks it against `webpAnimation`. In libwebp-test-data at `06ddd96e`, the only licence notice is "This file distributed under the same terms as libwebp" in each of the three `test_*.sh` scripts, which covers those scripts; its images are therefore used in hs-jpeg-turbo CI only, cloned at run time.

| Fixture | Command | Source, master `8f5dfa3d4` |
|---|---|---|
| `lossy.webp` | `cwebp -q 75 -crop 80 152 128 128` | tests/fixtures/test.jpg |
| `lossless-alpha.webp` | `cwebp -lossless -exact -crop 315 80 1000 307`; decoded, equal to the crop of the source pixels | tests/fixtures/logo-large-rgba.png |
| `lossy-alpha.webp` | `cwebp -q 75 -crop 315 80 1000 307` | tests/fixtures/logo-large-rgba.png |
| `animated.webp` | two `ANMF` frames of the `VP8 ` chunk of `lossy.webp`, at (0, 0) and (32, 0) on 160×128, as `webpAnimation` of ImageTests.hs assembles them | tests/fixtures/webp/lossy.webp |
| `lossy-8641x16.webp` | `cwebp -q 100` | 8641×16 of (200, 100, 50), PPM |
| `lossless-alpha-16383x16.webp` | `cwebp -lossless` | 16383×16 of (200, 100, 50, 128), PAM |
| `lossy-alpha-4321x16.webp` | `cwebp -q 100` | 4321×16 of (200, 100, 50, 128), PAM |
| `lossless-alpha-9000x9000.webp` | `cwebp -lossless -z 0` | 9000×9000 of (200, 100, 50, 128), PAM |

Apps (Q2 b):
- desktopTest, `ImageFileTypeTest`:
  - desktop `isAnimImage` on temporary files: a `VP8X` header with the animation flag, true; without it, false; a simple `VP8 ` file, false; `.gif`, true;
  - `isWebpFile` on temporary files: a WebP header in a `.gif` file, true; a GIF in a `.webp` file, false; 11 bytes of a WebP header, false;
  - `processPickedMedia` (ComposeView.kt:375), with the seams `chatResizeImageFileUri` and `chatResizeImageUri` of common/platform/Core.kt, as `chatParseUri`: `animated.webp`, an `AnimatedImage` with the recorded data URI of the core as its preview, requested once for its path with limit 14000; a `.gif`, an `AnimatedImage` with the preview from the bitmap, without a request for its file.
- desktop-linux, `send_images` (scripts/ci/desktop-linux/smoke-test.sh:395-403): `webp/lossy.webp` sent as `.jpg`, and `webp/animated.webp` sent as `.webp`; each with the compose preview and the unchanged count of `core returned no image`; `send_image` takes a shot label besides the extension; README: `scripts/ci/desktop-linux/README.md:27`.
- android-emu and ios-sim: their smoke tests, unchanged, with the core of the branch: the Android app with its core for arm64 and, with the input `armv7a`, the core for armv7a built; the iOS app in the simulator.
- Each workflow runs once at the head of the pull request, with the app uploaded.

Link previews (D10): cases in `/SimpleX chat client/link preview tests/` in the second merge ("Link previews, after both merges").

## Mechanics

simplex-chat, branch `ep/core-webp`:
- `Library/Commands.hs`:
  - `loadImageData` (:209-211): `.webp` accepted; error text `(only .png, .jpg, .jpeg, .webp)`
  - comment (:207): `.webp` named
- `Controller.hs:671`, comment: `.webp` named.
- `Options.hs:493`, help: `.png/.jpg/.jpeg/.webp`.
- `docs/CHAT-RELAY.md`:
  - `--user-image-file` (:110): `.png`, `.jpg`, `.jpeg` or `.webp`
  - Docker picture (:172): `.png`/`.jpg`/`.jpeg`/`.webp`
- `docs/dependencies`: "Licence notices".
- Tests and fixtures: "Tests".
- Apps (Q2 b):
  - `common/platform/Images.kt`: `isWebpFile`, `readFileHeader`
  - `desktop/platform/Images.desktop.kt:175-178`
  - `common/views/chat/ComposeView.kt:375`
  - `common/platform/Core.kt`: the seams `chatResizeImageUri` and `chatResizeImageFileUri`; `apps/multiplatform/spec/architecture.md`, rows 20 and 22
  - `apps/multiplatform/common/src/desktopTest/kotlin/chat/simplex/app/ImageFileTypeTest.kt`
  - specs of "Apps"
- desktop-linux smoke test and README: "Tests", "Apps".
- `docs/contributing/TESTS.md`, "App fixtures", and `scripts/ci/README.md`, "core": the recording of `images/resize-file-uri` and the image seams.

## Out of scope

- WebP encoding.
- Display of received WebP files on desktop (product/gaps.md:231; Images.desktop.kt:31-35).
- Animation of WebP on iOS: an animated WebP is sent as its first frame, as today (SwiftyGif UIImage+SwiftyGif.swift:170-177).
- `/img` with WebP files (D9).
- GIF, HEIC and other formats in the core.
