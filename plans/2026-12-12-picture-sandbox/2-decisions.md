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

### D6 (S1; 20 Dec). Time limits by call, limit set and pixels
- Decision: a call's time is bounded, without a count of work in the module, by a limit for its kind of call and
  limit set: a base, a part per megapixel and a maximum, for a normal phone, applied 1.5 times for slow phones;
  a rare legitimate picture beyond its limit is refused.
- Words (20 Dec): "I'd use 1.5x for "slow" phones (what's defined as slow), and rough limits for everything else …
  apply slow phone factor to all caps"; "I'd not try to optimize caps for max, but rather for 95-99%..."; "others
  pictures - I think 0.5-1s for images is low, we need to be ready for high res, and they run off main thread."
- Shapes: R5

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

### D10 (V1). Share-sheet previews
- Decision: the share sheet's previews are accepted as measured:
  higher than master's on 15 of 25 test pictures and lower on 10, median +0.08.
- Shapes: R3, R4

### D11. Faster than before
- Decision: preparing pictures is faster than before this work;
  library patches are kept only where their gain is measurable.
- Shapes: R8

## Share extension

### D12 (Q8). Large pictures within the extension's memory
- Decision: large TIFFs and progressive JPEGs shared from other apps are prepared within the extension's memory.
- Shapes: R4

### D13 (Q7). Send as file
- Decision: a picture too large to prepare in the share extension is offered to send as a file, with Cancel.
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

### D23 (C3, 28 Nov; C3-TIFF, 1 Dec). Desktop bitmaps
- Decision: on desktop, a picture that the source app offers only as a bitmap is read as its clipboard bytes and decoded
  in the sandbox: a Windows bitmap as BMP, a macOS one as TIFF, limited to the codecs that macOS apps write.
- Shapes: R1

### D24 (C5, 30 Nov; R22, 5 Dec). Picked animations
- Decision: a picked animation outside the bounds of animations is sent as its file, without resizing;
  one beyond the limits of pictures from others is sent as a file attachment.
- Shapes: R11

### D25 (C7, 30 Nov). Frames of animations
- Decision: animations of 2 to 1,000 frames are played.
- Shapes: R7

### D26 (R3, R4, R30, 5 Dec). Damaged pictures and CMYK
- Decision: JPEGs are decoded past the warnings of libjpeg-turbo, as browsers decode them; of a cut-off JPEG, and of a
  PNG cut off after its pixels, what was received is shown; Adobe CMYK JPEGs are shown and sent in their colours.
- Shapes: R13

### D27 (Q4, 5 Dec). Colour profiles
- Decision: the colours of pictures with ICC profiles other than sRGB and Display P3 are converted in the sandbox into
  sRGB, or into Display P3 when the picture's gamut is wider than sRGB.
- Shapes: R13

### D28 (Q9, 6 Dec). Five animations
- Decision: at most 5 animations play at once in each app, on every platform; the others show their first frame until a
  playing one leaves the screen.
- Shapes: R7

### D29 (Q1 and Q4 of the WebP plan, 24 and 30 Nov; R11, 6 Dec). libwebp and link previews
- Decision: libwebp is commit `68dd1c30`, the commit of Chrome 158 and 159, from a fork in simplex-chat, without later
  commits (changed 20 Dec by D36: upstream `64bfe6ee` with our commits); link-preview icons in ICO and SVG wait for
  the work on link previews.
- Shapes: R10

### D30 (13 Dec). One pull request
- Decision: the plan's pull request, #8538, takes all the code of this work, and the plan is not merged on its own.
- Words: "I don't think it needs merging, add all code to the same pr".
- Shapes: section 8 of part 3

## Picture sizes

### D31 (ep, 21 Dec). Each picture's size read once
- Decision: the core reads each picture's size once, when its message arrives or is sent and when its file completes,
  and stores it with the message.
- Shapes: R1, R8

### D32 (ep, 21 Dec). No reads when a chat loads
- Decision: no size is read when a chat loads; older items use the on-demand preview read.
- Shapes: R8

### D33 (ep, 21 Dec). The CLI and bots opt in
- Decision: the CLI and bots read sizes only if they opt in (`media_sizes=on`), which the apps send.
- Shapes: R8

### D34 (ep, 21 Dec). The notification extension
- Decision: the iPhone notification extension opts in (changed 23 Dec by D39).
- Shapes: R8

### D35 (ep, 21 Dec). Time of a size read
- Decision: a size read gets at most 5 ms for a preview and 20 ms for a file's first 16 KB, measured from when a sandbox
  thread takes the call (7.5 and 30 in code).
- Shapes: R5, R8

## Later decisions (added 22 and 23 Dec)

### D36 (ep, 19 and 20 Dec). Library changes as fork commits
- Decision: our changes to a third-party library are commits on its fork in simplex-chat, pinned as the submodule;
  a pull request to a fork carries only our commits, and ep moves a fork to newer upstream code.
- Words (20 Dec): "PRs exist ONLY for your code, not to merge code of other people that exists upstream."
- Shapes: R10

### D37 (ep, 22 and 23 Dec). Pictures decoded at the size shown
- Decision: a picture shown smaller than it is is decoded for the size shown (Y29, option A). A JPEG in a chat row is
  decoded at DCT scale 1/8, 1/4, 1/2 or 1, then resized exactly to the row inside the module, on every platform
  (changed 23 Dec: Y32, option A, "the sharpest, on every platform: decode larger, shrink exactly inside the decoder",
  in place of the nearest eighth shrunk the rest of the way by the graphics chip).
- Words (22 Dec): "yes, good spot, decoding to larger size than needed was silly, and no reason to replicate it."
- Words (23 Dec): "I accepted y32 and y30 recommendations."
- Shapes: R8

### D38 (ep, 23 Dec). Full screen at the screen's size
- Decision: a picture opened full screen is decoded at the screen's size, and decoded whole, within the largest side
  the device draws, once a zoom passes the screen's resolution, on Android, desktop and iOS (Y30, option A, "screen
  size first, full decode on zoom") (changed 23 Dec: ep's decision of 23 Dec, Y42, option A: 4096 on Android 8.0–8.1,
  8192 on A8 iPads, 16384 on iPhones from the A9 on, Android 9 and later and desktop; rows get the same limit).
- Confirmed 23 Dec (Y36, option A) after the corrected figures: opening 1.08–1.25 times faster than the whole decode,
  not 2.2 times; memory 8–14 times smaller.
- Words (23 Dec): "I accepted y32 and y30 recommendations."
- Shapes: R8

### D39 (ep, 23 Dec). The notification extension reads no picture sizes
- Decision: the notification extension reads no picture sizes, as on master; messages received in the background get
  their size when first shown in the app (Y33, option A).
- Words (23 Dec): "answered all other questions".
- Shapes: R8
