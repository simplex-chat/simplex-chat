# Smaller Android core libraries

## Problem

On master-914 the release APKs are 93.6 MB (arm64-v8a) and 105.9 MB (armeabi-v7a).
Installed, with the native libraries extracted, they take 281.9 MB and 311.1 MB.
libsimplex.so is 188.2 MB and 205.1 MB of that:

- it exports 369,009 symbols (arm64), every Haskell closure and every global C symbol;
  their tables take 49.9 MB, while libapp-lib.so imports 21 `chat_*` functions and `hs_init_with_rtsopts`;
- its relocations are stored unpacked: 20.5 MB of `R_AARCH64_RELATIVE` entries;
- it contains all code of each Haskell module it links:
  haskell.nix compiles packages for Android without split sections (overlays/linux-cross.nix:43),
  so the linker can remove only whole objects.

## Change

flake.nix, both Android cores:

- a version script exports `chat_*` and `hs_init*` only;
- `--gc-sections`: the linker keeps only the sections reachable from the exports and the initializers;
- `--pack-dyn-relocs=android`: relocations in Android's packed format, read by Android 6 and newer (minSdk is 26);
- `configureFlags = pkgs.lib.mkForce [ ]` removes haskell.nix's `--disable-split-sections`,
  so the Haskell packages that the core build compiles have one section per top-level definition,
  except network, whose configure line keeps `--disable-split-sections`.
  GHC's own libraries, such as base, ghc-internal, bytestring, text and containers, come compiled with the cross GHC,
  without split sections (hadrian's default flavour), so the linker removes only their whole objects.

CI, android-emu:

- the armeabi-v7a app runs in the emulator, with the Google APIs image of API 30,
  as the image of API 34 runs no 32-bit Arm code;
- check-imports.py also checks libapp-lib.so,
  so it fails when libsimplex.so does not export a function that the JNI bridge calls.

```mermaid
flowchart LR
  P["Haskell packages<br>split sections"] --> L["lld: --gc-sections"]
  G["GHC's libraries<br>whole objects"] --> L
  C["C libraries"] --> L
  V["version script:<br>chat_*, hs_init*"] -->|roots| L
  I[".init_array:<br>foreign export registration"] -->|roots| L
  L --> S["libsimplex.so<br>35 exports, packed relocations"]
  S -->|"chat_*, hs_init_with_rtsopts"| A["libapp-lib.so (JNI)"]
```

```mermaid
flowchart LR
  K["core-armv7a"] --> B["app-armv7a:<br>debug APK"]
  B --> U["upload APK"]
  U --> X["check-imports.py<br>libsimplex.so, libapp-lib.so"]
  X --> E["emulator, API 30"]
  E --> T["smoke-test.sh:<br>onboarding, local group,<br>both layouts"]
```

The Haskell code, the app code and scripts/android are unchanged.

## Tests

- Both cores built twice, on different runners: equal libsimplex.so.
- android-emu: the arm64 app's smoke test;
  the armeabi-v7a app in the emulator of API 30, whose image translates 32-bit Arm code:
  onboarding, a local group and both chat list layouts; its image pickers are not scripted, so no image is sent.
- check-imports.py in both app jobs: the exports of libsimplex.so cover the imports of libapp-lib.so.
- Release APKs of both ABIs built by scripts/android/build-android.sh with these cores,
  in the container of Dockerfile.build that the reproduce script uses: onboarding in the emulator.
- Each `external fun` of Core.kt called on Android is a JNI function of libapp-lib.so.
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
- Build time of simplexmq and simplex-chat together, two core jobs of each, minutes, master-914 → this change.
  The runners differed in speed, so each job's time is also scaled by the time of the cross GHC,
  which this change leaves unchanged, to that of the paired master-914 job:

  | | arm64-v8a | armeabi-v7a |
  |---|---|---|
  | measured | 12.7, 12.5 → 9.2, 10.2 | 21.3, 24.9 → 33.8, 28.6 |
  | cross GHC | 61.6, 62.4 → 39.0, 51.7 | 91.8, 113.9 → 72.7, 90.2 |
  | at the speed of the master-914 job | 12.7, 12.5 → 14.5, 12.3 | 21.3, 24.9 → 42.7, 36.1 |

  On armv7a the increase is in the first module of each package that runs Template Haskell,
  where GHC starts its interpreter under qemu-arm:
  in simplex-chat 14 and 17 s → 733 and 253 s, in simplexmq 5 s (one build of master-914) → 191 and 192 s.
  haskell.nix notes this cost where it sets split sections off for GHC's own libraries on Android
  ("loading split sections through iserv on qemu-aarch64, is particularly slow", compiler/ghc/default.nix:340).
