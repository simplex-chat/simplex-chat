# Smaller Android core libraries

## Problem

On master-914 the release APKs are 93.6 MB (arm64-v8a) and 105.9 MB (armeabi-v7a).
Installed, with the native libraries extracted, they take 281.9 MB and 311.1 MB.
libsimplex.so is 188.2 MB and 205.1 MB of that:

- it exports 369,009 symbols (arm64), every Haskell closure and every global C symbol;
  their tables take 49.9 MB, while libapp-lib.so imports 21 `chat_*` functions and `hs_init_with_rtsopts`;
- its relocations are stored unpacked: 20.5 MB of `R_AARCH64_RELATIVE` entries;
- it contains all code of every Haskell package it depends on:
  haskell.nix compiles packages for Android without split sections (overlays/linux-cross.nix:43),
  so the linker can remove only whole objects.

## Change

flake.nix, both Android cores:

- a version script exports `chat_*` and `hs_init*` only;
- `--gc-sections`: the linker keeps only the sections reachable from the exports and the initializers;
- `--pack-dyn-relocs=android`: relocations in Android's packed format, read by Android 6 and newer (minSdk is 26);
- `configureFlags = pkgs.lib.mkForce [ ]` removes haskell.nix's `--disable-split-sections`,
  so every Haskell package is compiled with split sections, one section per top-level definition.

```mermaid
flowchart LR
  P["Haskell packages<br>split sections"] --> L["lld: --gc-sections"]
  C["C libraries"] --> L
  V["version script:<br>chat_*, hs_init*"] -->|roots| L
  I[".init_array:<br>foreign export registration"] -->|roots| L
  L --> S["libsimplex.so<br>35 exports, packed relocations"]
  S -->|"chat_*, hs_init_with_rtsopts"| A["libapp-lib.so (JNI)"]
```

The Haskell code, the app code and the build scripts are unchanged.

## Tests

- Both cores built twice, on different runners: equal libsimplex.so.
- android-emu: the arm64 app's smoke test.
- The armeabi-v7a debug app in the API 30 emulator, whose image translates 32-bit Arm code:
  onboarding, a local group and both chat list layouts; its image pickers are not scripted, so no image is sent.
- Release APKs of both ABIs built by scripts/android/build-android.sh with these cores,
  in the container of Dockerfile.build that the reproduce script uses: onboarding in the emulator.
- The exports cover the undefined symbols of libapp-lib.so,
  and each `external fun` of Core.kt called on Android is a JNI function of libapp-lib.so.
- Build time of simplexmq and simplex-chat in the core jobs, against the same jobs of master-914.

## Results

Bytes, master-914 → this change; release APKs packed by `compressApk` at compression level 5, as releases are.

| | arm64-v8a | armeabi-v7a |
|---|---|---|
| libsimplex.so | 188,230,200 → 77,015,880 | 205,121,616 → 82,605,156 |
| APK | 93,607,576 → 72,230,552 | 105,907,874 → 77,649,570 |
| APK with its native libraries extracted | 281,899,664 → 149,308,320 | 311,074,154 → 160,299,390 |

- Each core is equal in two builds on different runners: arm64 be9b5e48…, armv7a afa43001….
- Every test above passed.
- Build time, two core jobs of each, minutes, master-914 → this change:

  | | arm64-v8a | armeabi-v7a |
  |---|---|---|
  | simplexmq | 3.1, 3.0 → 2.1, 2.7 | 5.9, 7.0 → 8.2, 9.3 |
  | simplex-chat | 9.6, 9.5 → 7.1, 7.5 | 15.4, 17.9 → 25.6, 19.3 |

  On armv7a the increase is in the first module of each package that runs Template Haskell,
  where GHC starts its interpreter under qemu-arm:
  in simplex-chat 14 and 17 s → 733 and 253 s, in simplexmq 5 s (one build of master-914) → 191 and 192 s.
  haskell.nix gives this cost as its reason to build GHC's own libraries for Android without split sections
  ("loading split sections through iserv on qemu-aarch64, is particularly slow", compiler/ghc/default.nix:340).
