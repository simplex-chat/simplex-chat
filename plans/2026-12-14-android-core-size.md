# Smaller Android core libraries

## Problem

The release APKs of v7.2.0-beta.914 (master-914 sources) are 93.6 MB (arm64-v8a) and 105.9 MB (armeabi-v7a).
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
- The armeabi-v7a app's smoke test in the API 30 emulator, whose image translates 32-bit Arm code.
- Release APKs of both ABIs built by scripts/android/build-android.sh with these cores,
  in the container of Dockerfile.build that the reproduce script uses, started in the emulator.
- The exports cover the undefined symbols of libapp-lib.so,
  and each `external fun` of Core.kt called on Android is a JNI function of libapp-lib.so.
- Build time of simplexmq and simplex-chat in the core jobs, against the same jobs of master-914.
