# OpenSSL usable at exit

## Problem

An app that exits while other threads write to its databases can crash:
in 300 exits of a GHC program with 2–8 threads writing through keyed connections,
10 crashed in OpenSSL's random number lock, which OpenSSL's cleanup at exit had released.

## Decisions

- cabal.project and scripts/nix/sha256map.nix: direct-sqlcipher of simplex-chat/direct-sqlcipher at 4cd53db5 (#6).
  That commit adds to 2330df3d a constructor that makes the first OpenSSL initialisation
  with `OPENSSL_INIT_NO_ATEXIT`, so OpenSSL registers no cleanup at exit,
  and, from #7, a CI check of the amalgamation.
- cabal.project and scripts/nix/sha256map.nix: simplexmq at master a7e0b49e (#2183, with #2181 and #2176),
  which pins the same direct-sqlcipher.
- Unchanged: SQLCipher 4.5.2 on SQLite 3.39.2, the code, the Nix patches of direct-sqlcipher and the cipher settings.

```mermaid
flowchart LR
  C[simplex-chat] --> D[direct-sqlcipher 4cd53db5]
  C --> M[simplexmq a7e0b49e]
  M --> D
  D --> S[SQLCipher 4.5.2]
  D --> O[OpenSSL: no cleanup at exit]
```

## Tests

- Reduced build with all tests.
- android-emu and desktop-linux, with the constructor in each libsimplex.
