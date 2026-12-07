# zstd symbols hidden in the core

## Problem

The desktop app of master-914 (GHC 9.14.1) stops at start on Debian 13 with Mesa 25.0.7 and the system libzstd 1.5.7: SIGSEGV in libHSzstd (`ZSTD_customFree`, called from `ZSTD_freeDDict`) on the AWT event thread, while skiko creates the OpenGL context. With `SKIKO_RENDER_API=SOFTWARE` the app starts.

The zstd package 0.1.3.0 compiles its bundled zstd 1.5.0 (flag `standalone`, default) and exports its C functions from libHSzstd: the `ZSTD_`, `ZDICT_`, `XXH32`, `XXH64`, `FSE_`, `HUF_`, `HIST_`, `POOL_`, `COVER_` and `ERR_` names, 403 in all. The system libzstd 1.5.7 exports the same names.

## Decisions

- cabal.project: `package zstd` with `ghc-options` passing `-fvisibility=hidden` and empty `ZSTDLIB_VISIBILITY`, `ZDICTLIB_VISIBILITY` and `ZSTDERRORLIB_VISIBILITY` to the C compiler. `cc-options` is not a field of a package stanza in cabal.project.
- The Haskell modules of zstd call the C functions inside libHSzstd, so hidden symbols serve them; simplex-chat and simplexmq import only `Codec.Compression.Zstd`.

```mermaid
flowchart LR
  subgraph Before
    G1["Mesa, system libzstd 1.5.7"] -.->|"same names"| Z1["libHSzstd<br>zstd 1.5.0, 403 exported C names"]
    C1["libsimplex.so"] --> Z1
  end
  subgraph After
    G2["Mesa, system libzstd 1.5.7"]
    C2["libsimplex.so"] --> Z2["libHSzstd<br>zstd 1.5.0, C names hidden"]
  end
```

## Tests

- A program with zstd 0.1.3.0 and GHC 9.14.1, linked dynamically: 0 exported C names in libHSzstd; 9,000 compress and decompress round trips on 1 and 8 threads.
- The desktop app of a branch of master-914 with other changes and this one started on the Debian 13 host with OpenGL and an existing profile; the same branch without this change stopped at start there.
- Reduced build: the message batching and protocol tests.
