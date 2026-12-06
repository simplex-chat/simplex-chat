# Pictures decoded by the core in a sandbox

The core decodes JPEG, PNG and WebP pictures in a WebAssembly sandbox, in place of the native decoders of libjpeg-turbo, libspng and libwebp.
The same decoders are compiled to WebAssembly and translated to C by wasm2c, in package `JuicyPixels-sandbox` of hs-jpeg-turbo.
Each decode runs in a new instance: every memory access is checked against the instance's own memory, which has a limit; the work is counted against a budget; a deadline ends the decode.

It covers every picture the core decodes:
- pictures the apps resize through the core: `chat_resize_image` and its file, descriptor and URI forms (Mobile/File.hs);
- profile pictures from files: `/set profile image file`, `--user-image-file` (Library/Commands.hs, `loadImageData`);
- previews of image files sent by the CLI and bots (Library/Commands.hs, `imagePreview`);
- with #8297, the pictures of link previews.

Haskell paths without a directory are in `src/Simplex/Chat/`.
The package is pinned in cabal.project at a commit of evgeny-simplex/hs-jpeg-turbo, branch `ep/image-sandbox-frames`, until it is merged into simplex-chat/hs-jpeg-turbo.
This plan replaces the decoder of plans/2026-11-22-core-webp-decoding.md; its app changes, fixtures and tests stay.

## Decisions

| | Decision | Date |
|---|---|---|
| D1 | Pictures, received ones included, are decoded by the core in a sandbox. | 2026-11-26 |
| D2 | The sandbox is wasm2c, in the app process, on every platform. | 2026-11-26 |
| D8 | A decode is ended at its budget by a counter at every loop of the compiled WebAssembly. | 2026-11-26 |
| D9 | The deadline of a decode is 10 s. | 2026-11-26 |
| D11 | PNG and WebP are decoded and scaled to the display size in one pass, as JPEG is. | 2026-11-24 |
| D12 | libwebp is the commit that Chrome is built with, `68dd1c30`. | 2026-11-24 |
| D14 | Two sets of limits, the same for every format: higher for pictures the user picks, lower for pictures from others. | 2026-11-28 |
| D15 | A decode stopped at a limit shows the picture as failed. | 2026-11-28 |

## Decode

```mermaid
flowchart TD
  IN["bytes of a picture"] --> S["Sandbox.decodeImage:<br>a new instance per decode"]
  S --> H{"header: format, width, height"}
  H -->|"above 2^28 pixels"| E["Left: image is too large"]
  H -->|"another format"| U["Left: unsupported image format"]
  H -->|"JPEG"| J["output: the DCT scale of the display size"]
  H -->|"PNG, WebP"| P["output: the display size"]
  J --> D["pixels, ICC profile, EXIF payload"]
  P --> D
  D --> R["JPEG: scaled to the display size"]
  R --> O["oriented by the EXIF payload"]
  O --> C["colour profile: Display P3 or none"]
```

- The display size: the sides halved while a side exceeds 4320 (`displaySize`, Image.hs), as before.
- The format is recognised by its first bytes inside the sandbox.
- Encoding and scaling stay outside the sandbox, on the pixels that the sandbox returned (`encodeRGB`, `Spng.encodePng`, `STBIR.resize`).

## Limits of the pictures the core decodes

Only pictures that the user picks are decoded by the callers of this change, so it uses that set of D14; the set for pictures from others is added with its first caller, such as the link previews of #8297.

| Limit | Value |
|---|---|
| pixels | 2^28, every format |
| memory | `maxDecodeMemoryMB`: 512 MiB in the phone apps, 1024 MiB elsewhere, every format |
| deadline | 10 s |
| work budget | 1 Mi, 16 per input byte, and per pixel of the image and of the output: JPEG 256, PNG and WebP 64 |

- The memory of a decode is allocated at the module's initial size and grown as the decode needs it on 32-bit Android and iOS (the flag `grow-memory` in the core's iOS builds, flake.nix); on other targets the address space is reserved at the limit and pages are committed as the decode needs them.
- WebP has no file limit of its own: the input is copied into the sandbox's memory, within its limit.

## What users see

| Who | Before | After |
|---|---|---|
| a user who picks a PNG that needs more than half of `maxDecodeMemoryMB` at full size | refused | decoded at the display size, or stopped at 10 s; an interlaced PNG whose pixels at full size do not fit in `maxDecodeMemoryMB` with the input and the output: refused, as before |
| a user who picks a WebP | the alert "Decoding error" on desktop; the platform decode on Android and iOS | decoded by the core: "Acceptance" of plans/2026-11-22-core-webp-decoding.md |
| a user who picks a picture that the sandbox stops | | refused, as other refused pictures |

## Tests

- `/Image resize/`: the JPEG, PNG and WebP tests; PNG at the display size, interlaced PNG and its refusal above the memory limit.
- `/Mobile API Tests/`: the resize calls of the apps.
- `/SimpleX chat client/profile tests/user profiles/set profile image from file/`.
- hs-jpeg-turbo: the package tests on every target the core is built for, with `grow-memory` on macOS aarch64; each decoder in the sandbox against a native build of the same sources and against the md5 sums of the libwebp and libjpeg-turbo tests, in the C harness (.github/scripts/sandbox-bench.c); the sanitizers.
- App workflows: desktop-linux, android-emu with the 32-bit core, ios-sim.
