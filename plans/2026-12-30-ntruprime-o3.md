# libntruprime at -O3 in the cores

simplexmq: https://github.com/simplex-chat/simplexmq/pull/2180

## Problem

In the Linux CLI and desktop cores, built with gcc, the C files of libntruprime are compiled at -O2,
where gcc does not vectorise their loops.
simplexmq #2180 compiles them in its internal library `ntruprime`, at -O3 under `os(linux)`;
its plan has the times of sntrup761 at -O2 and -O3.

## Decisions

- `cabal.project`: simplexmq pinned to commit `82242928` of the simplexmq fork during review;
  it also contains simplexmq #2176, merged after the current pin `3c607d36`.
- `scripts/nix/sha256map.nix`: the hash of that commit with its submodules.
- `scripts/desktop/build-lib-mac.sh`: the libcrypto path changed in each file of `libHSsmplxmq-*.dylib`.
  - On macOS, cabal-install 3.16.1.0 names a library in its store by the package name without vowels, the version
    and a hash (`hashedInstalledPackageIdVeryShort`), so the glob matches the libraries `simplexmq` and `ntruprime`.
  - `install_name_tool` takes one file and ignores `-change` for a file without the old name.
- Libraries of the other builds, unchanged:

  | Build | Libraries |
  |---|---|
  | build-lib-linux.sh, its PostgreSQL build in build.yml, apps/simplex-support-bot-light/Dockerfile | `ldd libsimplex.so \| grep ghc`: every Haskell library that libsimplex.so loads |
  | build-lib-mac.sh | `copy_deps`: the `@rpath` dependencies of each library |
  | build-lib-windows.sh, scripts/ci/ios-sim/build-core.sh, flake.nix (Android, iOS, Windows) | the static archives of all dependencies, linked by `-shared` or `-staticlib` |
  | build.yml release libraries, sign-libs-mac.sh, `appResourcesRootDir` of desktop/build.gradle.kts | every file of the libraries' directory |

```mermaid
flowchart LR
  S["libsimplex.dylib"] --> M["libHSsmplxmq-…dylib<br>simplexmq"]
  M --> N["libHSsmplxmq-…dylib<br>ntruprime"]
  M -->|"before: libcrypto of Homebrew<br>after: @rpath/libcrypto.3.0.dylib"| C["libcrypto.3.0.dylib"]
```

- After the simplexmq pull request in simplex-chat/simplexmq is merged:
  - the pin is replaced by the merged simplex-chat/simplexmq commit;
  - `scripts/nix/sha256map.nix` is updated.

## Tests

- Reduced build with `/SimpleX chat client/direct tests/`: the core, the Nix cores of Android and iOS, the Linux apps.
- build-lib-mac.sh runs in build-macos, on a push to master or stable of simplex-chat/simplex-chat,
  and in desktop-macos of internal-release.yml.
