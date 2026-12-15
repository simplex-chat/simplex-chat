# The iOS core runs on every iPhone and iPad that iOS 15 supports

## Problem

The iOS app's deployment target is iOS 15.0, which runs on iPhones from the 6s and SE (A9),
and, as an iPhone app, on iPads from the iPad Air 2 and iPad mini 4 (A8X, A8).
LLVM models the A8 and the A9 as the A7 (AArch64Processors.td).
The GHC 9.14 iOS core that flake.nix builds (`aarch64-darwin-ios:lib:simplex-chat`)
has 498 instructions in C compiler output that these CPUs lack:
493 in C objects and 5 in the C code that GHC joins into hashable's object.
Source: the core of evgeny-simplex/simplex-chat run 49104030548 (flake inputs of master-914),
`llvm-objdump --mcpu=apple-a7`, scripts/nix/check-cpu.awk.

| Instructions | Extension | Count | First CPU with it | In |
|---|---|---|---|---|
| CRC32 | CRC | 44 | A10 | zlib `crc32_z`, of nixpkgs' `libz.a` |
| LDADD, LDSET, LDCLR | LSE atomics | 202 | A11 | OpenSSL, crypton |
| LDAPR | RCpc | 9 | A12 | OpenSSL, crypton |
| LDAPUR, STLUR | RCpc2 | 42 | A13 | OpenSSL |
| EOR3, BCAX | SHA-3 | 171 | A13 | crypton, OpenSSL, simplexmq, GMP, hashable (xxHash) |
| UDOT | dot product | 30 | A13 | sqlite3, sntrup761, bitvec, libjpeg-turbo |

An A8 to A12 CPU (iPad Air 2, iPad mini 4, iPhone 6s to XS and XR) raises an undefined-instruction exception
at the first of these that it executes,
such as UDOT in `sntrup761_dec` or LDADDA and LDAPUR in OpenSSL's `ossl_rcu_read_lock`; no device run has shown it yet.

- OpenSSL: nixpkgs builds openssl with `__structuredAttrs` (pkgs/development/libraries/openssl/default.nix:373),
  so the derivation attribute `CFLAGS` of #3577 is no longer in the build environment.
- C code of Haskell packages, GMP and zlib: clang compiles it for its default CPU of arm64 macOS.
  haskell.nix passes `-mcpu=apple-a7` only when it builds GHC's own libraries (compiler/ghc/default.nix:578).

The GHC 9.6.3 iOS core of Hydra build 2539760, of the flake inputs of v7.1.7, has none.
In the Android cores of master-914 and of v7.1.7 such words are only data and,
in master-914's arm64 core, compiler-rt's atomics that check the CPU at run time.

## Decisions

- The two aarch64-darwin jobs compile all C code for the A7, with `-mcpu=apple-a7 -march=armv8-a+norcpc`,
  the flags of #3577 and of haskell.nix for GHC's libraries:
  - OpenSSL, GMP, libffi, and zlib, which the `zlib` and `digest` packages link through pkg-config:
    `env.NIX_CFLAGS_COMPILE`; OpenSSL keeps its own `-O3`;
  - every package of the plan: `-optc` for C, `-optcxx` for C++ and `-opta` for assembly,
    so that the C and the assembly see the same `__ARM_FEATURE_*` macros;
  - the simplex-chat library: its `.override` appends its options to the component's.
- Each Nix build of a core disassembles it twice,
  with all features of the architecture and with the minimum CPU of its platform,
  and fails on a word that the first decodes and the second does not:
  - iOS: the five archives of the package, A7:
    - objects marked `MH_SUBSECTIONS_VIA_SYMBOLS`, the C compiler's;
    - in an object with GHC's symbols (`_info`, or `$def` of the LLVM backend), the C code that GHC joins after its own
      (capi wrappers, foreign-export stubs): the words after the last GHC symbol, from the first named symbol after it;
  - Android: the code of libsimplex.so, by its mapping symbols, before the strip;
    ARMv8.0 for arm64; ARMv7 with VFPv3 and NEON, GHC's own target, for armv7a.
- Not checked:
  - iOS objects without the flag and without GHC's symbols: hand-written assembly,
    whose constant tables are in `__text` and whose extension instructions run after a CPU check;
  - GHC's own code: its info tables are in `__text` on iOS;
    the native code generator emits none of these extensions (GHC 9.14.2 AArch64 Instr.hs: LDAR, STLR);
    GHC's LLVM target for arm64-apple-darwin has v8.3a, LSE, RCpc and CRC (llvm-targets),
    so LLVM-built GHC code is A7 code only with `-mcpu=apple-a7` for llc;
  - functions that check the CPU at run time: compiler-rt's outline atomics (`__aarch64_*`)
    and blst's `blst_sha256_block_armv8`;
  - functions of GHC's LLVM backend (`$def`) on armv7a, compiled for GHC's own target features,
    with constants in their code;
  - PSTATE writes (`msr DIT, #1` and others), which LLVM decodes for every CPU.
- The check replaces the two otool scans of iosPostInstall, which only printed.
- CI: build-ios builds `aarch64-darwin-ios:lib:simplex-chat` with Nix for a change of the Nix files or cabal.project
  (scope `ios-core`), and uploads the core as `ios-core-nix`.

```mermaid
flowchart LR
  F["-mcpu=apple-a7<br>-march=armv8-a+norcpc"] --> O["OpenSSL, GMP, libffi, zlib<br>NIX_CFLAGS_COMPILE"]
  F --> H["every package, simplex-chat's override<br>-optc, -optcxx, -opta"]
  O --> P["iOS package: 5 archives"]
  H --> P
  P --> C{"llvm-objdump: all features, --mcpu=apple-a7<br>C objects, C stubs in GHC objects"}
  C -->|"no word only the first decodes"| Z["pkg-ios-aarch64-*.zip"]
  C -->|"otherwise"| X["build fails"]
  A["libsimplex.so before strip"] --> D{"llvm-objdump<br>ARMv8.0 / ARMv7+NEON"}
  D --> S["strip, zip"]
  D -->|"otherwise"| X
  R["pull request: Nix files, cabal.project"] --> B["build-ios: nix build"]
  B --> P
  Z --> U["artifact ios-core-nix"]
```

## Tests

- The check on the iOS core of master-914: fails, 498 instructions;
  on the GHC 9.6.3 core of Hydra build 2539760: passes;
  on the LLVM-built core of evgeny-simplex/simplex-chat run 49194621692: fails, 498 instructions, none in GHC's code.
- The check on assembled AArch64 and ARM objects: fails on LSE, CRC, dot product, RCpc, SDIV and LDA;
  skips the exempt functions and data.
- build-ios on this branch: the Nix iOS core built, the check passes; ios-sim with that core.
- android-emu with `armv7a`: both Nix cores built with the check, the arm64 app's smoke test.
