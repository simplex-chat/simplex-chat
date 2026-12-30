# OpenSSL usable at exit

## Problem

An app that exits while other threads write to its databases can crash:
in 300 exits of a GHC program with 2–8 threads writing through keyed connections,
10 crashed in OpenSSL's random number lock, which OpenSSL's cleanup at exit had released.

## Decisions

- cabal.project and scripts/nix/sha256map.nix: direct-sqlcipher of evgeny-simplex/direct-sqlcipher at f7d645a4,
  branch ep/openssl-no-atexit, until its pull request is merged, then the merged commit of simplex-chat/direct-sqlcipher.
  That commit is master 2330df3d with a constructor that makes the first OpenSSL initialisation
  with `OPENSSL_INIT_NO_ATEXIT`, so OpenSSL registers no cleanup at exit.
- simplexmq: master's pin.
- Unchanged: SQLCipher 4.5.2 on SQLite 3.39.2, the code, the Nix patches of direct-sqlcipher and the cipher settings.

```mermaid
flowchart LR
  C[simplex-chat] --> D[direct-sqlcipher f7d645a4]
  M[simplexmq, master's pin] --> D
  D --> S[SQLCipher 4.5.2]
  D --> O[OpenSSL: no cleanup at exit]
```

## Tests

- Reduced build with all tests.
- android-emu and desktop-linux, with the constructor in each libsimplex.
