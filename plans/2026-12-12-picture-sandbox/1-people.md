# Pictures decoded in a sandbox

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Specification:
[3-spec.md](3-spec.md).

## 1. Problem

Users receive pictures from people they do not control and attach picture files that other apps made. The app must show
and send these pictures as it does today, while their bytes are parsed only inside an isolated module.

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | A user who receives a picture in a chat | Sees its preview at once and the picture after download, as today |
| U2 | A user who sees contacts' and groups' pictures, link previews, quotes, themes and Markdown files with pictures | Sees them as today |
| U3 | A user who receives a GIF or WebP animation | Sees it play on every platform, with at most five playing at once |
| U4 | A user who sends a picture picked from the gallery or files, pasted, dropped or taken with the camera | Recipients get the picture and the preview that the app sends today |
| U5 | An iPhone user who shares a picture from another app into SimpleX | It is sent from the share sheet; a picture too large to prepare there is offered to send as a file |
| U6 | A user who receives a picture that cannot be decoded within its limits | Sees the app's error placeholder; the app stays responsive and does not decode the picture again each time it is shown |
| U7 | A desktop user who pastes or drops a picture, a bitmap of Windows or a TIFF of macOS included | Sends it as a picture |
| U8 | A user who picks or shares a HEIC photo or a camera RAW file | Sends it as a picture, as today |
| U9 | A user who receives a damaged or cut-off JPEG or PNG, an Adobe CMYK JPEG or a photo with a colour profile | Sees it as browsers show it |
| U10 | A user who picks a GIF or WebP animation | Sends it as its file, as today |
| U11 | A user of the terminal app who sends or forwards a picture | Recipients get its preview, as today |

## 3. Product surface

| Where | What |
|---|---|
| Chats, chat list, profiles, link previews, full screen, gallery | unchanged |
| A picture from others that is refused by its limits or is in a format the sandbox does not decode | the existing error placeholder |
| A picked animation beyond the limits of pictures from others | sent as a file attachment |
| The iOS share sheet, a picture too large to prepare there | an alert: "Picture is too large" / "It is too large to prepare here. You can send it as a picture from SimpleX." / Send as file, Cancel |

## 4. Flows

Showing a picture from others:

```mermaid
sequenceDiagram
  participant V as App view
  participant F as App funnel
  participant C as Core
  participant S as Sandbox
  V->>F: picture (data URI or received file)
  F->>F: cached bitmap or refusal?
  F->>C: open within the view's size
  C->>S: header, then the first frame
  S-->>C: pixels, or refused
  C-->>F: pixels, or refused
  F-->>V: bitmap, or the error placeholder
```

Sending a picture:

```mermaid
sequenceDiagram
  participant A as App entry point
  participant C as Core
  participant S as Sandbox
  participant P as Platform
  A->>C: the picked file
  C->>S: one call: decode, resize, sharpen, search size and quality, encode
  S-->>C: sent file and preview, or refused
  C-->>A: sent file and preview, or "unsupported format"
  A->>P: HEIC or camera RAW, after "unsupported format": convert
  P-->>A: pixels
  A->>C: master's resize of the app's own JPEG or PNG
  A->>A: compose shows the preview
```

An animation:

```mermaid
sequenceDiagram
  participant V as Animation view
  participant C as Core
  participant S as Sandbox
  V->>C: open (at most five playing)
  C->>S: open the animation
  loop each frame
    V->>C: next frame
    C->>S: next frame
    S-->>V: pixels and delay
  end
  V->>C: close
```

## 5. Principles and rules

| | Rule |
|---|---|
| R1 (U1–U11) | The bytes of a picture that the app did not make are parsed only inside the sandbox, except picked HEIC/HEIF and camera RAW files (R12; ep, 24 Dec, S1 b). |
| R2 (U1, U2, U3, U6, U9) | The apps draw these pictures from the pixels and frames that the core returns. |
| R3 (U4, U5, U7, U11) | A sent picture and its preview are at least the quality of master's at the same byte size, measured with SSIMULACRA 2, from one sandbox call that decodes, resizes, sharpens, searches the size and quality, and encodes. A sent PNG and a PNG preview are compressed at zlib level 8 (ep, Y14). |
| R4 (U5) | The share extension passes the memory it has left; a picture that does not fit is refused, and the extension offers to send it as a file. |
| R5 (U6) | Each sandbox call has a memory limit and a deadline by its kind of call and the picture's pixels (section 9); a call over either is refused. |
| R6 (U6) | A refused picture is not decoded again at the same size while its chat or screen stays open; it is decoded again after the chat or screen opens again, or the app returns to the foreground (on desktop, after the system wakes). |
| R7 (U3) | At most five animations play at once. |
| R8 (U1–U11) | Pictures are prepared and shown at least as fast as before this change, and the app uses less memory than master to prepare them. |
| R9 | The change is the smallest that meets these rules: no duplication, master's code and APIs kept wherever they serve, code changed where it is. |
| R10 | Third-party code is included only as git submodules, and our changes to it as commits on its fork in simplex-chat (changed 22 Dec: ep's decisions of 19 and 20 Dec); nothing generated is stored in git. |
| R11 (U1–U11) | Pictures from others and pictures the user picks have separate limits (section 9). |
| R12 (U8) | A picked HEIC/HEIF or camera RAW file is converted by the platform, as today; a picked file in any other format the sandbox does not decode, a BigTIFF included, is refused, with the alert "This picture format can't be added" when it is picked to send (ep, 25 Dec, S61 b) and "This picture format can't be used" when it is chosen as a profile picture or a wallpaper (ep, 25 Dec, S73 c), and the user can send it as a file; a picture from others in any of these formats shows the error placeholder (ep, 24 Dec, S1 b). |
| R13 (U9) | The sandbox shows what browsers show: JPEGs past the warnings of libjpeg-turbo, what was received of a cut-off picture, Adobe CMYK JPEGs in their colours, and other colour profiles converted to sRGB, or to Display P3 when the picture's gamut is wider. |

## 6. System design

```mermaid
flowchart LR
  subgraph Apps
    FN["Display funnels<br>iOS PictureView, loadPicture<br>Kotlin base64ToBitmap, decodeBase64Image,<br>getLoadedImage"]
    AV["Animation views"]
    EP["Sending entry points<br>pick, paste, drop, camera"]
    SE["iOS share extension"]
  end
  subgraph Core
    EX["C exports<br>chat_resize_image* (master's)<br>chat_prepare_image<br>chat_image_open, _next_frame, _close"]
    IM["Picture.hs, Mobile/File.hs"]
  end
  subgraph Package["Sandbox, cbits/media-sandbox"]
    API["Haskell API"]
    H["Host: instance, input callback,<br>output checks, guard pages,<br>watchdog, call threads"]
    M["Module, generated during the build:<br>decoders, master's pipeline in C,<br>frames"]
  end
  FN --> EX
  AV --> EX
  EP --> EX
  SE --> EX
  EX --> IM --> API --> H --> M
```

The display funnels are named as built (changed 22 Dec: iOS imageFromBase64 and getLoadedImage, and Kotlin
loadImageBitmap, were replaced as the apps' code was written).

The module is the only place where the bytes of pictures from others or from other apps are parsed. What leaves it is
data that the host checks: pixels and frames with their sizes, and the encoded sent picture and preview.

A sandbox call:

```mermaid
stateDiagram-v2
  [*] --> Running: call on a host thread, with limits
  Running --> Done: outputs within their sizes
  Running --> Refused: memory limit reached
  Running --> Refused: deadline reached
  Running --> Refused: the module traps
  Running --> Refused: unsupported or invalid picture
  Done --> [*]
  Refused --> [*]
```

## 7. Core types

The Haskell API and the C exports: [3-spec.md](3-spec.md), sections 1 and 4.

## 8. What users see, compared with master

| Who | Master | With this change |
|---|---|---|
| A user shown a picture from others | decoded by the platform | the same picture, decoded in the sandbox |
| A user shown a picture smaller than it is, such as in a chat row | decoded at its full size on Android and desktop, and at the size shown on iOS | decoded for the size shown, within the largest side the device draws, a JPEG at DCT scale 1/8, 1/4, 1/2 or 1, then resized exactly to the size shown in the sandbox (changed 22 and 23 Dec: ep's decisions of 22 and 23 Dec) |
| A user opening a picture full screen | decoded at its full size | decoded at the screen's size, and decoded whole, within the largest side the device draws, once a zoom passes the screen's resolution, its extra sharpness shown after that decode (changed 23 Dec: ep's decision of 23 Dec) |
| A user shown a picture from others that the sandbox refuses, that is in another format, or that has more pixels than 4320 × 4320 | the platform's behaviour | the error placeholder; decoded again after its chat or screen opens again, or the app returns to the foreground; on desktop, after the system wakes |
| A user shown an animation | played by Coil (Android), Skia (desktop) or SwiftyGif (iOS, GIF only) | played from the sandbox's frames on every platform, by the timing of the desktop app (section 10) |
| A user shown more than 5 animations at once | each played | at most 5 play; the others show their first frame until a playing one leaves the screen, in the order they wait; a hidden or covered animation stops at once |
| A user shown a Display P3 photo | colour-managed by the platform | colour-managed by the platform, from the core's profile |
| A user shown a photo with another colour profile, such as Adobe RGB | colour-managed by the platform | converted in the sandbox to sRGB, or to Display P3 when its gamut is wider; kept in a picture sent from it |
| A user shown or sending a JPEG that libjpeg-turbo warns of, such as a Galaxy photo | shown by the platform; sent from the platform's decode | shown and sent from the sandbox's decode past the warnings, as browsers decode it |
| A user shown a cut-off JPEG or PNG | the platform's behaviour | what was received: grey blocks of a JPEG without data, a PNG cut off after its pixels; a JPEG cut off before its first scan, and a PNG cut off within its pixels, are refused (D26) |
| A user shown or sending an Adobe CMYK JPEG, such as an Illustrator export | shown by the platform; sent nearly black | shown and sent in its colours; a CMYK JPEG of other encoders is shown inverted, as in Chrome |
| A user shown a GIF, WebP, BMP or TIFF picture in a profile, a quote or a link preview | shown where the platform decodes the format | decoded in the sandbox on every platform |
| A user who shares to SimpleX from another iOS app | the chats listed after the platform decoded the pictures of all of them | the chats listed at once; the picture of each chat decoded when its row is shown |
| A user who picks a HEIC/HEIF photo or a camera RAW file (DNG, NEF, ARW, CR2, CR3, RAF, ORF, RW2, PEF) | converted by the platform | converted by the platform after the core's "unsupported format" |
| A user who picks a picture in another format the sandbox does not decode, such as AVIF, JPEG XL, ICO or PSD | converted by the platform where it decodes the format | the alert "This picture format can't be added" (ep, 25 Dec, S61 b), also in the iOS share sheet (ep, 25 Dec, S76 b); the user can send it as a file (ep, 24 Dec, S1 b) |
| A user who picks a TIFF | decoded by the platform where it decodes TIFF | decoded in the sandbox; refused for LZMA or ZSTD compression and 24- or 64-bit floating-point samples; a BigTIFF is refused (ep, 24 Dec, S1 b) |
| A user who picks a GIF or WebP animation outside the bounds of animations | sent as its file | sent as its file, shown as its first frame |
| A user who picks a GIF or WebP animation beyond the limits of pictures from others | sent as its file | sent as a file attachment, shown as its first frame |
| A user who opens a Markdown file with pictures on iOS | its JPEG and PNG pictures shown, within the pixel budget of a file | at most 100 shown, within the same budget, re-encoded from the sandbox's pixels: opaque ones as JPEG, others as PNG |
| A user who opens a received Markdown file with pictures | its pictures shown | each picture shown within the limits of previews: at most 64 KiB, 2048 × 2048 pixels and 40 MiB of memory; a larger one not shown (ep, 22 Dec) |
| A user who imports a theme whose wallpaper is beyond the limits of pictures from others | imported | not imported |
| A user who pastes a link whose website picture is beyond the limits of pictures from others | a link preview with the picture | the message without a link preview, until link previews move into the core (#8297) |
| A user who pastes a link to a page with only ICO or SVG icons, or to an ICO, AVIF or HEIC picture | a link preview where the platform decodes the format | the message without a link preview, until the work on link previews |
| A user of the terminal app who forwards a picture (`/imgf`) | its preview made from the picture | its preview made within the limits of pictures from others, or the fixed preview beyond them |
| A user of the terminal app who sends a GIF (`/img`) | the fixed preview | a preview of its first frame |
| A user who picks, pastes or takes with the camera a still picture to send | its file and preview resized by the core, each from its own decode | both from one sandbox call, with master's bytes |
| A user who shares a still picture from another iOS app | decoded by ImageIO as a thumbnail within 2000 pixels | prepared in the sandbox, fitted within 2000 pixels as ImageIO's thumbnail, within the memory the extension has left less 16 MiB; beyond it, the alert of section 3 |
| A desktop user who pastes or drops a picture that the source app offers only as a bitmap | decoded by Java | its clipboard bytes decoded in the sandbox: a Windows bitmap as BMP, a macOS one as TIFF; a floating-point TIFF of macOS converted to 8 bits from its profile, to sRGB or, for wider colours, Display P3 |

Decoded by the platform, as in master: picked, pasted and shared HEIC/HEIF and camera RAW files (R12; ep, 24 Dec,
S1 b), converted before they are sent; videos and their frames, until the video sandbox; icons and preset wallpapers that the
apps ship; QR codes; photos that the iOS camera returns as pixels. Decodes in other processes, such as the system share
sheet, are out of scope.

## 9. Limits

| Limit | Pictures the user picks | Pictures from others | Previews and Markdown pictures from others |
|---|---|---|---|
| Pixels | 2^28 | 4320 × 4320, the largest picture the apps send | 2048 × 2048 |
| File | the memory limit | 128 MiB | 64 KiB |
| Memory of a call, the input included | 512 MiB in the phone apps, 1024 MiB on desktop; in the iOS share extension, the memory it has left less 16 MiB | 128 MiB | 40 MiB |
| Deadline of reading the header, on a normal phone | 2 s | 1 s | 50 ms |
| Deadline of a decode and of each frame, on a normal phone | 2 s + 0.25 s per megapixel, at most 40 s | 1 s + 0.15 s per megapixel, at most 5 s | 50 ms |
| Deadline of preparing a picture to send, on a normal phone | 4 s + 0.5 s per megapixel, at most 60 s | 2 s + 0.3 s per megapixel, at most 10 s | 50 ms |

On 32-bit devices, the apps apply 1.5 times the deadlines on a normal phone and the processor time below (ep, 25 Dec).
The sandbox also stops reading the header of a file of at most 64 KiB after 50 ms of processor time inside the sandbox,
on a normal phone.

Animations within these bounds are played: sides of at most 4096, at most 1920 × 1920 pixels, a file of at most 32 MiB,
and 2 to 1,000 frames. Any other animation is shown as its first frame.

## 10. Animation timing

The rules of the desktop app, on every platform:

- A frame declared at 10 ms or less is shown for 100 ms; any other frame for its delay, at least 20 ms.
- A frame decoded in more than 100 ms adds 2 to a debt, any other takes 1 from it; the animation stops on its frame at a
  debt of 4, or after a frame decoded in more than 1 s.
- A frame after the first that fails to decode, and each frame after it, is shown as the last frame decoded, so that a
  loop keeps its frame count and a finite loop count is kept.
