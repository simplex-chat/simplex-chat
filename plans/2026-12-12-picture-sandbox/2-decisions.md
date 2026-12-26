# Pictures decoded in a sandbox: decisions

The user's decisions, made in the conversation of this work from 2026-11-24 to 2026-12-23 (changed 23 Dec: the end
date of D31–D39). D20–D29 are the decisions
of the earlier plans on #8315 (plans/2026-11-22-core-webp-decoding.md, 2026-11-28-core-image-sandbox.md and
2026-11-29-image-sandbox-apps.md), with their identifiers there.

## Scope

### D1. Pictures from others and from other apps decoded only in the sandbox
- Decision: every picture whose bytes the app did not make is decoded only in the core's sandbox,
  and the apps get these pictures from the core.
- Shapes: R1, R2

### D2. Order of work
- Decision: the picture sandbox first, then link previews in the core, then videos;
  video work waits until both are merged.
- Shapes: none in this plan

### D3. A new implementation
- Decision: the earlier branches are kept as they are; this work restarts from master with this plan,
  and takes parts from those branches only where they fit it.
- Shapes: R9

## Isolation

### D4 (S2). In the app's process
- Decision: software isolation inside the app's process on every platform.
- Shapes: R1

### D5 (S3). wasm2c
- Decision: the sandbox is a WebAssembly module translated to C by wasm2c, on every platform.
- Shapes: R1, R10

### D6 (S1; 20 Dec; changed 25 Dec, conversation). Time limits by call, limit set and pixels
- Decision: a call's time is bounded, without a count of work in the module, by a limit for its kind of call and
  limit set: a base, a part per megapixel and a maximum, for a normal phone, set for 95–99% of legitimate pictures
  rather than for the largest; a rare legitimate picture beyond its limit is refused. On 32-bit devices every time
  limit, the processor time of a header read included, is applied 1.5 times, in one place; the code holds only the
  limits for a normal phone.
- Shapes: R5

### D55 (21 Dec, launch page, E3). The time limits
- Decision: on a normal phone, a picture from others gets 1 s + 0.15 s per megapixel, at most 5 s, to be shown, and
  2 s + 0.3 s per megapixel, at most 10 s, to be forwarded; a picture the user picks gets 2 s + 0.25 s per megapixel,
  at most 40 s, to be shown, and 4 s + 0.5 s per megapixel, at most 60 s, to be sent; a preview gets 50 ms, at most
  64 KB and 2048 × 2048 pixels.
- Shapes: R5, R11

### D56 (22 Dec, launch page, Y22). The memory of a preview's decode
- Decision: one decode of a preview gets at most 40 MB of memory.
- Shapes: R5

### D40 (24 Dec, decisions page, B1). Pictures from others within 4320 × 4320
- Decision: a picture from others with more than 4320 × 4320 pixels is refused; the file and memory limits of
  pictures from others stay 128 MiB.
- Shapes: R5, R11

### D41 (24 Dec, decisions page, P5). Sides over 16384
- Decision: a PNG, WebP, GIF, BMP or TIFF with a side over 16384 is refused under every limit set, picked pictures
  included; a JPEG is accepted within 2^28 pixels; a picked file larger than the memory limit is refused.
- Shapes: R5, R11

### D42 (25 Dec, decisions page, S24). Calls stopped by a signal
- Decision: a call past its limit is stopped by a signal on Android, Linux and macOS; the test of a flood of signals
  runs only natively.
- Shapes: R5

### D43 (25 Dec, decisions page, S63). The type of a picture reported before any library reads it
- Decision: right after reading the signature and the first TIFF directory, before any picture library runs, the
  sandbox reports the picture's type to the host; the host keeps only the first report and refuses a result without
  one or with another type.
- Shapes: R1, R12

### D7. Guard pages
- Decision: memory accesses are checked by guard pages where the address space allows,
  with the Extended Virtual Addressing entitlement in the iOS app and share extension; 32-bit builds keep bounds checks.
- Shapes: R5, R8

## Quality and speed

### D8. Master's pipeline in one sandbox call
- Decision: master's whole picture pipeline (decode, resize, sharpen, size and quality search, encode),
  with its parameters, runs in one sandbox call.
- Shapes: R3, R8

### D9. Master's quality
- Decision: sent pictures and previews keep master's quality on every path;
  a degradation is accepted only as a trade-off the user has understood.
- Shapes: R3

### D57 (20 Dec, launch page, Y10, Y14). Quality at the same byte size, PNGs at level 8
- Decision: a sent picture and its preview are at least master's quality at the same byte size, measured with
  SSIMULACRA 2; sent PNGs and PNG previews are compressed at zlib level 8.
- Shapes: R3

### D10 (V1). Share-sheet previews
- Decision: the share sheet's previews are accepted as measured:
  higher than master's on 15 of 25 test pictures and lower on 10, median +0.08.
- Shapes: R3, R4

### D11. Faster than before
- Decision: preparing pictures is faster than before this work;
  library patches are kept only where their gain is measurable.
- Shapes: R8

### D58 (20 Dec, launch page, Y7). mozjpeg decodes and encodes
- Decision: mozjpeg decodes and encodes JPEG pictures, until a decoder fix of libjpeg-turbo reaches the calls this work
  makes.
- Shapes: R3, R8

### D44 (25 Dec, conversation). mozjpeg without change 0004
- Decision: mozjpeg's change 0004 is reverted (simplex-chat/mozjpeg#5), and hs-jpeg-turbo pins mozjpeg at that
  revert (simplex-chat/hs-jpeg-turbo#7).
- Shapes: R8

## Share extension

### D12 (Q8). Large pictures within the extension's memory
- Decision: large TIFFs and progressive JPEGs shared from other apps are prepared within the extension's memory.
- Shapes: R4

### D13 (Q7). Send as file
- Decision: a picture too large to prepare in the share extension is offered to send as a file, with Cancel.
- Shapes: R4

### D45 (25 Dec, decisions page, S77). Names of shared pictures sent as files
- Decision: a picture that the iOS share sheet sends as a file is named `IMG_<time>.<extension>`.
- Shapes: R4

## How the change is made

### D14. Third-party code and generated code
- Decision: third-party code only as git submodules; generated code is not committed without the user's agreement.
- Shapes: R10

### D15. Pull requests
- Decision: pull requests prepared by agents do not move code from one place to another; renaming a file is allowed.
- Shapes: R9

### D16. Simplicity over size
- Decision: minimalism and simplicity are the goal, not a number of lines;
  every change is checked for duplication and kept close to master's code,
  and existing APIs change only where necessary.
- Shapes: R9

### D17 (Q3). The sandbox in cbits/media-sandbox
- Decision: the sandbox is `cbits/media-sandbox` at the top level of simplex-chat, compiled by the core's library;
  its libraries are git submodules there.
- Shapes: R9, R10

### D18 (Q2). The earlier pull requests stay open
- Decision: simplex-chat #8315 and hs-jpeg-turbo #4 stay open until this work is merged.
- Shapes: none in this plan

### D19 (Q1). The module generated in each build
- Decision: the module's C is generated during each build of the core, from the submodules, our changes being
  commits on their forks (changed 22 Dec: ep's decisions of 19 and 20 Dec, D36),
  without a cache: the generation took 32–102 s in CI.
- Shapes: R10

### D46 (24 Dec, decisions page, S16). Nix builds from the submodules
- Decision: Nix builds build the flake with its submodules and read the sandbox's libraries from them; the separate
  list of library pins is removed.
- Shapes: R10

### D47 (25 Dec, decisions page, W1). Cherry-picks in review rounds
- Decision: the fix branches of a review round of this pull request may be combined by cherry-pick onto a new staging
  branch.
- Shapes: none in this plan

### D48 (25 Dec, decisions page, S65). The header of this part
- Decision: the header of this part keeps its dates.
- Shapes: none in this plan

### D65 (23 Dec, launch page, Y41, Y47). Test-only code
- Decision: minimal test-only code is allowed sparingly, each case confirmed by the user: on iOS, the decoder counter
  that the tests wait on, and the three test seams of part 3, section 6.3.
- Shapes: R9

## Behaviour carried over from the earlier plans

### D20 (D14, 28 Nov). Two sets of limits
- Decision: two sets of limits, the same for every format: higher for pictures the user picks,
  lower for pictures from others.
- Shapes: R11

### D21 (D15, 28 Nov). Stopped decodes shown as failed
- Decision: a decode stopped at a limit shows the picture as failed.
- Shapes: R6

### D22 (R5, 4 Dec). Camera formats
- Decision: picked HEIC and camera RAW files are converted by the platform after the core's "unsupported format".
- Re-confirmed 24 Dec (S1, option b): other signatures the sandbox does not decode, a BigTIFF included, are refused.
- Shapes: R12

### D49 (25 Dec, decisions page, S61, S72, S73, S76). Pictures in a format the sandbox does not recognise
- Decision: the core reports such a picture as of an unknown format. Picked, pasted, dropped or shared to send, on
  every platform and in the iOS share sheet, it shows the alert "This picture format can't be added" / "Save the
  picture as a file and attach it."; chosen as a profile picture or a wallpaper, the alert "This picture format can't
  be used" / "Choose a picture in another format."; the user guide names the first alert.
- Shapes: R12

### D50 (24 Dec, decisions page, S1). SVG
- Decision: SVG pictures get first-class support, in this work or, if processing them in the sandbox is complex, in
  follow-up work.
- Shapes: R1

### D23 (C3, 28 Nov; C3-TIFF, 1 Dec). Desktop bitmaps
- Decision: on desktop, a picture that the source app offers only as a bitmap is read as its clipboard bytes and decoded
  in the sandbox: a Windows bitmap as BMP, a macOS one as TIFF, limited to the codecs that macOS apps write.
- Shapes: R1

### D24 (C5, 30 Nov; R22, 5 Dec). Picked animations
- Decision: a picked animation outside the bounds of animations is sent as its file, without resizing;
  one beyond the limits of pictures from others is sent as a file attachment.
- Shapes: R11

### D59 (21 Dec, launch page, Y16). Still GIFs sent like other pictures
- Decision: a GIF that does not move is resized like any other picture when it is sent, on every platform.
- Shapes: R3

### D66 (C2, 28 Nov). The desktop app's bounds of animations on every platform
- Decision: the desktop app's bounds of played animations, sides of at most 4096, at most 1920 × 1920 pixels and a
  file of at most 32 MiB, and its playback apply on every platform; an animation outside the bounds shows its first
  frame.
- Shapes: R7

### D25 (C7, 30 Nov). Frames of animations
- Decision: animations of 2 to 1,000 frames are played.
- Shapes: R7

### D26 (R3, R4, R30, 5 Dec). Damaged pictures and CMYK
- Decision: JPEGs are decoded past the warnings of libjpeg-turbo, as browsers decode them; of a cut-off JPEG, and of a
  PNG cut off after its pixels, what was received is shown; Adobe CMYK JPEGs are shown and sent in their colours.
- Shapes: R13

### D60 (21 Dec, launch page, Y15). Pictures damaged before they were sent
- Decision: of a received JPEG or PNG that was damaged before it was sent, the part that decodes is shown; a picture in
  another format damaged so shows the error placeholder.
- Shapes: R13

### D61 (22 Dec, launch page, Y13). Pictures in received Markdown files
- Decision: pictures in received Markdown files get the limits of previews, and one over 64 KB is not shown; imported
  themes keep the limits of pictures from others.
- Shapes: R5, R11

### D27 (Q4, 5 Dec). Colour profiles
- Decision: the colours of pictures with ICC profiles other than sRGB and Display P3 are converted in the sandbox into
  sRGB, or into Display P3 when the picture's gamut is wider than sRGB.
- Shapes: R13

### D51 (25 Dec, decisions page, S66, S70, S71). CMYK colours
- Decision: the CMYK profiles of JPEG and TIFF pictures are converted with skcms, into Display P3 when the profile
  reaches beyond sRGB, else into sRGB; a profile other than CMYK on CMYK pixels is ignored, and those pixels get the
  plain conversion into sRGB.
- Shapes: R13

### D28 (Q9, 6 Dec). Five animations
- Decision: at most 5 animations play at once in each app, on every platform; the others show their first frame until a
  playing one leaves the screen.
- Shapes: R7

### D62 (21 Dec, launch page, Y17). Animations out of sight
- Decision: an animation that goes out of sight starts again from its first frame when it comes back.
- Shapes: R7

### D29 (Q1 and Q4 of the WebP plan, 24 and 30 Nov; R11, 6 Dec). libwebp and link previews
- Decision: libwebp is commit `68dd1c30`, the commit of Chrome 158 and 159, from a fork in simplex-chat, without later
  commits (changed 20 Dec by D36: upstream `64bfe6ee` with our commits); link-preview icons in ICO and SVG wait for
  the work on link previews.
- Shapes: R10

### D30 (13 Dec). One pull request
- Decision: the plan's pull request, #8538, takes all the code of this work, and the plan is not merged on its own.
- Shapes: section 8 of part 3

## Picture sizes

### D31 (ep, 21 Dec). Each picture's size read once
- Decision: the core reads each picture's size once, when its message arrives or is sent and when its file completes,
  and stores it with the message.
- Shapes: R1, R8

### D32 (ep, 21 Dec; changed 25 Dec, conversation). The size of a picture's box
- Decision: no size is read when a chat loads. When a picture message is drawn, its box takes the first size of:
  the saved size from the file; with the file downloaded, the size read from the file's first 16 KB; the saved size
  from the image preview; the size read from the whole image preview, up to 64 KB; a 16:9 box.
- Shapes: R8

### D63 (20 Dec, launch page, Y19). A box drawn before the file's size is known
- Decision: a box drawn from the image preview's size adjusts by a pixel or two when the file's size becomes known;
  the picture is never stretched to the box.
- Shapes: R2

### D64 (21 Dec, launch page, Y18). Previews decoded in the background
- Decision: previews are decoded in the background, so scrolling never waits for them, and a preview may appear shortly
  after its message.
- Shapes: R8

### D33 (ep, 21 Dec). The CLI and bots opt in
- Decision: the CLI and bots read sizes only if they opt in (`media_sizes=on`), which the apps send.
- Shapes: R8

### D34 (ep, 21 Dec). The notification extension
- Decision: the iPhone notification extension opts in (changed 23 Dec by D39).
- Shapes: R8

### D35 (ep, 21 Dec). Time of a size read
- Decision: a size read gets at most 5 ms for a preview and 20 ms for a file's first 16 KB, on a normal phone,
  measured from when a sandbox thread takes the call.
- Shapes: R5, R8

## Later decisions (added 22 and 23 Dec)

### D36 (ep, 19 and 20 Dec). Library changes as fork commits
- Decision: our changes to a third-party library are commits on its fork in simplex-chat, pinned as the submodule;
  a pull request to a fork carries only our commits, and ep moves a fork to newer upstream code.
- Shapes: R10

### D37 (ep, 22 and 23 Dec). Pictures decoded at the size shown
- Decision: a picture shown smaller than it is is decoded for the size shown (Y29, option A). A JPEG in a chat row is
  decoded at DCT scale 1/8, 1/4, 1/2 or 1, then resized exactly to the row inside the module, on every platform
  (changed 23 Dec: Y32, option A, "the sharpest, on every platform: decode larger, shrink exactly inside the decoder",
  in place of the nearest eighth shrunk the rest of the way by the graphics chip).
- Shapes: R8

### D38 (ep, 23 Dec). Full screen at the screen's size
- Decision: a picture opened full screen is decoded at the screen's size, and decoded whole, within the largest side
  the device draws, once a zoom passes the screen's resolution, on Android, desktop and iOS (Y30, option A, "screen
  size first, full decode on zoom") (changed 23 Dec: ep's decision of 23 Dec, Y42, option A: 4096 on Android 8.0–8.1,
  8192 on A8 iPads, 16384 on iPhones from the A9 on, Android 9 and later and desktop; rows get the same limit).
- Confirmed 23 Dec (Y36, option A) after the corrected figures: opening 1.08–1.25 times faster than the whole decode,
  not 2.2 times; memory 8–14 times smaller.
- Shapes: R8

### D39 (ep, 23 Dec). The notification extension reads no picture sizes
- Decision: the notification extension reads no picture sizes, as on master; messages received in the background get
  their size when first shown in the app (Y33, option A).
- Shapes: R8

### D52 (25 Dec, decisions page, S67, S74, S75). Android 8.0–8.1
- Decision: on Android 8.0–8.1, previews, link previews, full screen's placeholder and video preview, wallpapers and
  pictures in Markdown files are decoded within 4096 pixels per side; an imported theme's wallpaper is saved there
  within 4096 pixels per side and stays so after an upgrade.
- Shapes: R8

### D53 (25 Dec, decisions page, S62, S68). iOS full screen after a swipe
- Decision: after a swipe, iOS full screen shows the widest cached frame of the picture's file, or its preview when the
  preview is wider; a smaller frame decoded later does not replace it; the screen-size decode is skipped when the shown
  frame covers the screen or is the whole picture.
- Shapes: R8

### D54 (25 Dec, decisions page, S69). iOS alerts that show an avatar
- Decision: each iOS alert that shows an avatar has its own set of refused pictures, as a modal screen has.
- Shapes: R6
