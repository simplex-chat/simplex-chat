# Android: the core in one library

## Problem

The Android app contains libsupport.so beside libsimplex.so, for two functions called from `initHaskell` before the core starts. libsupport.so is built from simplex-chat/android-support, which cabal.project pins, by two outputs of flake.nix and a step of each Android build script. It contains its own copy of base: 20,076,904 bytes for arm64-v8a and 19,469,080 bytes for armeabi-v7a, 3,686,609 and 4,703,187 bytes deflated at level 5, as scripts/android/build-android.sh compresses the APK.

| Function | Library | Effect |
|---|---|---|
| `pipe_std_to_socket` | libsupport.so, C | stdout and stderr of the process connected to the abstract Unix socket that `initHaskell` reads into logcat |
| `setLineBuffering` | libsupport.so, Haskell | line buffering of the Haskell handles `stdout` and `stderr` |

## Decisions

- `pipe_std_to_socket`: a static function of apps/multiplatform/common/src/commonMain/cpp/android/simplex-api.c, with the body of android-support 11fcd62e and the parameter `const char *name`.
- `setLineBuffering`: the foreign export `cSetLineBuffering` of src/Simplex/Chat/Mobile.hs, with the body of android-support's `setLineBuffering`.
- flake.nix: `setLineBuffering` in the `-u` symbols of `aarch64-android:lib:simplex-chat`; the outputs `aarch64-android:lib:support` and `armv7a-android:lib:support` removed.
- libsimplex.dll.def: `setLineBuffering`, as scripts/desktop/build-lib-*.sh require each export of Mobile.hs there and in flake.nix.
- Removed with libsupport.so:
  - android-support in cabal.project and scripts/nix/sha256map.nix;
  - libsupport.so in CMakeLists.txt;
  - its steps in scripts/android: prepare.sh, download-libs.sh, build-android.sh, build-android-bundle.sh, lib.txt;
  - its build and check in scripts/ci/android: build-core.sh, check-imports.py, README.md.
- Desktop and iOS: unchanged; their libraries export `setLineBuffering`, which they do not call.

```mermaid
flowchart LR
  subgraph Before
    K1["initHaskell"] --> A1["libapp-lib.so<br>simplex-api.c"]
    A1 -->|"pipe_std_to_socket<br>setLineBuffering"| S1["libsupport.so<br>android-support, base"]
    A1 -->|"hs_init_with_rtsopts<br>chat_*"| C1["libsimplex.so"]
  end
  subgraph After
    K2["initHaskell"] --> A2["libapp-lib.so<br>simplex-api.c<br>pipe_std_to_socket"]
    A2 -->|"hs_init_with_rtsopts<br>setLineBuffering<br>chat_*"| C2["libsimplex.so"]
  end
```

## Tests

- android-emu with armv7a: both cores built, the arm64 smoke test passes, the armeabi-v7a APK built.
- `llvm-nm -D` of libsimplex.so of both ABIs lists `setLineBuffering`.
- The emulator's logcat of the smoke test has lines of the process's stdout and stderr as `(stdout/stderr) …`.
- app-interop with the arm64 and armeabi-v7a APKs.
