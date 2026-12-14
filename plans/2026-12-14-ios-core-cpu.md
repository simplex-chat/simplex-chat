# The iOS core runs on every iPhone that iOS 15 supports

## Problem

The iOS app's deployment target is iOS 15.0, which runs on iPhones from the 6s and SE (A9).
The GHC 9.14 iOS core that flake.nix builds (`aarch64-darwin-ios:lib:simplex-chat`) has 493 instructions in C compiler output that the A9 lacks.
Source: the core of evgeny-simplex/simplex-chat run 49104030548 (flake inputs of master-914), `llvm-objdump --mcpu=apple-a7`.

| Instructions | Extension | Count | First CPU with it | In |
|---|---|---|---|---|
| CRC32 | CRC | 44 | A10 | zlib `crc32_z`, of nixpkgs' `libz.a` |
| LDADD, LDSET, LDCLR | LSE atomics | 202 | A11 | OpenSSL, crypton |
| LDAPR | RCpc | 9 | A12 | OpenSSL, crypton |
| LDAPUR, STLUR | RCpc2 | 42 | A13 | OpenSSL |
| EOR3, BCAX | SHA-3 | 166 | A13 | crypton, OpenSSL, simplexmq, GMP |
| UDOT | dot product | 30 | A13 | sqlite3, sntrup761, bitvec, libjpeg-turbo |

An A9 to A12 CPU (iPhone 6s to XS and XR) raises an undefined-instruction exception at the first of these that it executes,
such as UDOT in `sntrup761_dec` or LDADDA and LDAPUR in OpenSSL's `ossl_rcu_read_lock`; no device run has shown it yet.

- OpenSSL: nixpkgs builds openssl with `__structuredAttrs` (pkgs/development/libraries/openssl/default.nix:373), so the derivation attribute `CFLAGS` of #3577 is no longer in the build environment.
- C code of Haskell packages, GMP and zlib: clang compiles it for its default CPU of arm64 macOS.
  haskell.nix passes `-mcpu=apple-a7` only when it builds GHC's own libraries (compiler/ghc/default.nix:578).

The GHC 9.6.3 iOS core of Hydra build 2539760, of the flake inputs of v7.1.7, has none.
In the Android cores of master-914 and of v7.1.7 such words are only data and, in master-914's arm64 core, compiler-rt's atomics that check the CPU at run time.

## Decisions

- The two aarch64-darwin jobs compile all C code for the A7, with `-mcpu=apple-a7 -march=armv8-a+norcpc`, the flags of #3577 and of haskell.nix for GHC's libraries:
  - OpenSSL, GMP, libffi, and zlib, which the `zlib` and `digest` packages link through pkg-config: `env.NIX_CFLAGS_COMPILE`;
    OpenSSL keeps its own `-O3`;
  - every package of the plan: `-optc` for C, `-optcxx` for C++ and `-opta` for assembly,
    so that the C and the assembly see the same `__ARM_FEATURE_*` macros.
- Each Nix build of a core disassembles it twice, with all features of the architecture and with the minimum CPU of its platform,
  and fails on a word that the first decodes and the second does not:
  - iOS: the objects of the C compiler in the five archives of the package, A7:
    objects marked `MH_SUBSECTIONS_VIA_SYMBOLS`, which GHC's native code generator and hand-written assembly leave out,
    without the `_info$def` labels of GHC's LLVM backend;
  - Android: the code of libsimplex.so, by its mapping symbols, before the strip; ARMv8.0 for arm64; ARMv7 with VFPv3 and NEON, GHC's own target, for armv7a.
- Exempt from the check:
  - hand-written assembly and GHC's objects on iOS: their constant tables are in `__text`, and their extension instructions run after a CPU check;
  - functions that check the CPU at run time: compiler-rt's outline atomics (`__aarch64_*`) and blst's `blst_sha256_block_armv8`;
  - functions of GHC's LLVM backend (`$def`), compiled for GHC's own target features, whose constants are in their code on armv7a.
- The check replaces the two otool scans of iosPostInstall, which only printed.

```mermaid
flowchart LR
  F["-mcpu=apple-a7<br>-march=armv8-a+norcpc"] --> O["OpenSSL, GMP, libffi, zlib<br>NIX_CFLAGS_COMPILE"]
  F --> H["every package<br>-optc, -optcxx, -opta"]
  O --> P["iOS package: 5 archives"]
  H --> P
  P --> C{"llvm-objdump: all features, --mcpu=apple-a7<br>C compiler objects"}
  C -->|"no word only the first decodes"| Z["pkg-ios-aarch64-*.zip"]
  C -->|"otherwise"| X["build fails"]
  A["libsimplex.so before strip"] --> D{"llvm-objdump<br>ARMv8.0 / ARMv7+NEON"}
  D --> S["strip, zip"]
  D -->|"otherwise"| X
```

## Tests

- The check on the iOS core of master-914: fails, 493 instructions; on the GHC 9.6.3 core of Hydra build 2539760: passes;
  on the LLVM-built core of evgeny-simplex/simplex-chat run 49194621692: fails on its C objects only, 463 instructions.
- The Nix iOS core of this branch on a macOS runner: the check passes; ios-sim with that core.
- android-emu with `armv7a`: both Nix cores built with the check, the arm64 app's smoke test.
