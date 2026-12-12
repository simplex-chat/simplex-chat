# Linux: app hangs at start when a web font has no family

## Problem

On Linux the desktop app uses one CPU core at 100% and opens no window
when fontconfig lists a WOFF or WOFF2 font without a family.
Reported on Kubuntu 26.04 with the Flatpak app; reproduced with fontconfig 2.17.1 and 2.18.4.

## Cause

`GetFamilyNames` of Skia m138 (src/ports/SkFontMgr_fontconfig.cpp:645-662) reads the families of each font
until `FcPatternGetString` returns `FcResultNoId`.
For a font without a family it returns `FcResultNoMatch`, so the loop does not end.
Skiko 0.9.24 creates this font manager for `FontMgr.default` and again for its fallback font manager,
each time with `FcInitLoadConfigAndFonts`, which loads the file named by `FONTCONFIG_FILE`.

## Fix

`main` of the desktop app calls `rejectWebFonts(dataDir)` on Linux, after the single-instance check:

- `dataDir/fontconfig.conf` is written when its text differs:
  - `<include>fonts.conf</include>`: the default configuration, found in `FONTCONFIG_PATH`, then in the directory of the loaded fontconfig;
  - `<rejectfont>` of `/*.woff`, `/*.woff2`, `/*.WOFF` and `/*.WOFF2`:
    fontconfig globs are case-sensitive,
    and fontconfig 2.14.2 and 2.15.0 prepend the working directory to a glob without a leading `/` (`FcConfigGlobAdd`).
- `FONTCONFIG_FILE` is set to that file by libc `setenv`, without overwrite.

```mermaid
sequenceDiagram
  participant M as main
  participant L as libc
  participant S as Skia
  participant F as fontconfig
  M->>M: acquireSingleInstance
  M->>M: write dataDir/fontconfig.conf
  M->>L: setenv FONTCONFIG_FILE, overwrite 0
  M->>S: showApp
  S->>F: FcInitLoadConfigAndFonts
  F->>F: load fontconfig.conf, include fonts.conf
  F->>F: load caches, skip WOFF and WOFF2 files
  F-->>S: fonts with families
```

Effects:

- A `FONTCONFIG_FILE` of the user is kept, and the fix is then off.
- WOFF and WOFF2 fonts are hidden from the app and from the processes it starts, which inherit the variable.
- Fontconfig caches are unchanged: fontconfig applies `<rejectfont>` when it loads a cache (`FcConfigAddCache`, src/fccfg.c), and its scan keeps every font.

The fix is removed when Skiko includes the fix of the loop (https://issues.skia.org/issues/571626895).

## Tests

`FallbackFontTest`, with child processes started outside, and `FONTCONFIG_PATH` set to, a temporary directory whose fonts.conf lists the bundled Inter Regular as `inter.ttf` and as `inter.woff`, with the family of `inter.woff` deleted by a scan rule, and a cache built by `fc-cache`:

- `textIsLaidOutWhenAWebFontHasNoFamily`: a child JVM calls `rejectWebFonts`, then lays out U+2603 within 60 s;
- `layoutHangsWhenAWebFontWithoutFamilyIsLoaded`: a child JVM lays out U+2603 without `rejectWebFonts` and does not end within 10 s;
  it fails once Skiko includes the fix of the loop.
