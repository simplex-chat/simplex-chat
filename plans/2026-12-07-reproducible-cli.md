# Linux CLI identical across machines with GHC 9.14

## Problem

Built with GHC 9.14.1 by the release method (build.yml, Dockerfile.build), the Linux CLI differs between machines whose file systems list directories in different orders: 784c00a1… on two runners with one ext4 hash seed, ab5ef081… on a runner with another (evgeny-simplex/simplex-chat run 47718368444). A release cannot be reproduced on another machine, as docs/REPRODUCE.md states.

GHC 9.14.1 links the packages of an executable in the order of the unique numbers of their unit ids (`nonDetKeysUniqMap`, compiler/GHC/Unit/State.hs:1682). A unique number is the next value of a counter when GHC first interns a name (compiler/GHC/Data/FastString.hs:477-492), and GHC interns unit ids as it converts the units read from package.cache (compiler/GHC/Unit/State.hs:792, compiler/GHC/Unit/Info.hs:84). `ghc-pkg recache`, which cabal runs after each registration in the store, writes package.cache in the order of `getDirectoryContents` (utils/ghc-pkg/Main.hs:877, 1519-1523); on ext4 this order depends on the directory hash seed of the file system. GHC master sorts these packages (ghc/ghc@a8aa18688d2a, GHC #26838), without a 9.14 backport; the Android cores use that patch through haskell.nix.

## Decisions

- disorderfs, of the Reproducible Builds project, lists the entries of a directory in name order (`--sort-dirents=yes --reverse-dirents=no`).
- scripts/ci/sort-dir-listings.sh, in the builder container, as root: the project, the cabal directory and GHC's global package database are mounted through disorderfs over their own paths, with `-o nonempty,hard_remove` and access for the build user (`--multi-user=yes`); then `ghc-pkg recache --global` writes the global package.cache in name order.
- Dockerfile.build installs disorderfs beside fuse3.
- build.yml runs the script after the container starts, in every Linux job of `linux-steps`.
- scripts/simplex-chat-reproduce-builds.sh runs the script of a tag that has it.
- The same script and Dockerfile change are in simplexmq, for the servers.
- Code, cabal.project and the build commands: unchanged.

```mermaid
flowchart LR
  H["host directories<br>workspace, ~/.cabal"] -->|"docker run -v"| C["/project, /home/builder/.cabal"]
  I["image<br>GHC global package database"] --> G["package.conf.d"]
  C -->|"mount --rbind"| U["/unsorted/..."]
  G -->|"mount --rbind"| U
  U -->|"disorderfs, name order"| S["/project, /home/builder/.cabal, package.conf.d"]
  S --> R["ghc-pkg recache --global"]
  S --> B["cabal build: package.cache in name order"]
  R --> L["GHC: same link order on every machine"]
  B --> L
```

## Tests

- The release steps of build-linux for the CLI twice per configuration, with Docker's storage, the cabal directory and the project on ext4 with hash seed A or B, on separate runners: master-914 and this branch.
- The reduced build of this branch: the script runs in the builder container, and the CLI and the tests build through it.
