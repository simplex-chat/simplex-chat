# Linux CLI and desktop packages identical across machines with GHC 9.14

## Problem

Built with GHC 9.14.1 by the release steps of build-linux for Ubuntu 22.04 x86-64, the CLI differs between machines whose file systems list directories in different orders: a87815c7… with ext4 hash seed A, c896a856… with seed B (evgeny-simplex/simplex-chat run 47889045899). So do 77 of the 177 libraries that scripts/desktop/build-lib-linux.sh puts into the desktop packages, libsimplex.so among them: 457926fb… with seed A, a1d65519… with seed B (run 47924885517). On a machine other than the release runner, scripts/simplex-chat-reproduce-builds.sh, the procedure of docs/REPRODUCE.md, prints "sha256sum hash doesn't match" for the CLI, its deb and the desktop packages.

GHC 9.14.1 links the packages of an executable or a shared library (compiler/GHC/Linker/Static.hs:100, compiler/GHC/Linker/Dynamic.hs:53) in the order of the unique numbers of their unit ids (`nonDetKeysUniqMap`, compiler/GHC/Unit/State.hs:1682). A unique number is the next value of a counter when GHC first interns a name (compiler/GHC/Data/FastString.hs:477-492), and GHC interns unit ids as it converts the units read from package.cache (compiler/GHC/Unit/State.hs:792, compiler/GHC/Unit/Info.hs:84). `ghc-pkg recache`, which GHC's installation and cabal's store registrations run, writes package.cache in the order of `getDirectoryContents` (utils/ghc-pkg/Main.hs:877, 940, 950, 1519-1524); on ext4 this order depends on the directory hash seed of the file system. GHC master sorts these packages (ghc/ghc@a8aa18688d2a, GHC #26838), without a 9.14 backport; the Android cores use that patch through haskell.nix.

## Decisions

- Dockerfile.build compiles readdir-sorted.so before GHC is installed and sets `LD_PRELOAD` to it: in every process of the image, `readdir` returns the entries of a directory in name order.
- `readdir` reads the whole directory at its first call, sorts the entries by name and returns them one by one; `closedir` and `rewinddir` discard them.
- GHC's installation and cabal's store registrations write package.cache in name order on every machine.
- The same Dockerfile change is in simplexmq, for the servers.
- build.yml, scripts/simplex-chat-reproduce-builds.sh, the code, cabal.project and the build commands: unchanged.

```mermaid
flowchart LR
  D["Dockerfile.build<br>LD_PRELOAD=readdir-sorted.so"] --> I["ghcup installs GHC<br>ghc-pkg recache --global"]
  D --> B["cabal build<br>ghc-pkg recache --package-db=store"]
  I --> C["package.cache in name order"]
  B --> C
  C --> L["GHC: same link order on every machine"]
```

## Tests

- The release steps of build-linux for the CLI once per file system, with Docker's storage, the cabal directory and the project on ext4 with hash seed A or B, or on the runner's own disk, on separate runners, for Ubuntu 22.04 and 24.04 on x86-64.
- The steps of build-linux, build-linux-full and build-linux-push on a tag, once on hash seed A and once on seed B, on separate runners, for Ubuntu 22.04 and 24.04 on x86-64 and aarch64: the CLI, its deb, the desktop deb and, on 22.04, the AppImage.
- scripts/desktop/build-lib-linux.sh without this change, for Ubuntu 22.04 x86-64 on hash seeds A and B.
- The reduced build of this branch.
