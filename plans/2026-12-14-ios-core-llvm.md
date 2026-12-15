# Smaller iOS core with GHC's LLVM backend

## Problem

On master-914 the iOS app bundle is 194.7 MB uncompressed;
the SimpleXChat framework, which contains the core, is 129.9 MB of it.
App Store Connect warns when the download size of a device variant exceeds 200 MB.
Xcode's linker removes unused code per atom, and in an object without the Mach-O flag `MH_SUBSECTIONS_VIA_SYMBOLS`
each section is one atom.
GHC's native code generator does not set this flag on aarch64 (GHC issue 24962),
so the linker keeps the whole code of each Haskell module that it links.

## Change

flake.nix, job `aarch64-darwin-ios:lib:simplex-chat`, the iOS release core:

- every package of the build plan and the core library are compiled with `iosLlvmGhcOptions`:
  - `-fllvm`, with opt and llc of LLVM 19.1.7 and the stdenv clang as the assembler;
  - llc through a wrapper that replaces GHC's `-mcpu` and `-mattr` with `-mcpu=apple-a7`,
    as GHC's LLVM target of aarch64-darwin is ARMv8.3 with LSE and RCpc (llvm-targets:48),
    which the A9 to A11 iPhones of iOS 15 lack in part;
  - `-dno-llvm-mangler`, so that GHC's LLVM mangler is skipped and `.subsections_via_symbols` is kept in the assembly.
- LLVM 19 places a linker-private label before the prefix data of each function, GHC's info table,
  and marks the function symbol `.alt_entry` (AsmPrinter.cpp:902–921), so an info table and its code are one atom.
- The other jobs, the `strip -x` of the core archive and the build of OpenSSL are unchanged.

Xcode project: the Debug configuration of SimpleXChat has the export list of Release (`EXPORTED_SYMBOLS_FILE`),
so the simulator app of ios-sim is linked with the core's unused code removed, as the release app is.

CI:

- scripts/ci/ios-sim/llvm-options.sh: the same options for cabal, with LLVM 19.1.7 of Homebrew,
  as a cabal.project stanza;
- ios-sim: build-core.sh compiles the simulator core with this stanza;
- llvm-tests.yml, job llvm-tests of build.yml: simplex-chat-test compiled with this stanza on macos-latest aarch64,
  the whole suite, on pushes to master and stable that change the core's sources (`CORE_SOURCES`)
  and for pull requests that change the workflow or the script;
  the runs of pushes wait in a queue (`queue: max`), so that none is cancelled.

```mermaid
flowchart LR
  G["GHC -fllvm<br>info table = prefix data"] --> O["opt, LLVM 19"]
  O --> L["llc wrapper<br>-mcpu=apple-a7"]
  L -->|"-dno-llvm-mangler"| A["clang, assembler"]
  A --> F["object with MH_SUBSECTIONS_VIA_SYMBOLS<br>label + alt_entry per function"]
  F --> S["-staticlib, mac2ios, strip -x"]
  S --> K["Xcode ld -dead_strip<br>export list of SimpleXChat"]
```

```mermaid
flowchart LR
  N["flake.nix<br>iosLlvmGhcOptions"] --> H["Nix: iOS release core"]
  C["llvm-options.sh<br>cabal stanza"] --> I["ios-sim: simulator core,<br>Debug export list, smoke test"]
  C --> T["llvm-tests: simplex-chat-test"]
```

## Conditions

- `-dno-llvm-mangler` is a hidden debugging flag of GHC 9.14.2 (Driver/Session.hs:1661, Driver/Pipeline/Execute.hs:240).
- GHC's mangler removes `.subsections_via_symbols` so that dead stripping keeps the info tables
  (CmmToLlvm/Mangler.hs:49–54).
  With LLVM 19.1.7 each live `_info` symbol of a package compiled with LLVM lies inside an atom of its own object
  in the link map of the framework.
- The mangler's other rewrites have no effect on aarch64-darwin: Mach-O assembly has no `.type` lines,
  and the call and jump rewrites are limited to RISC-V and LoongArch (Mangler.hs:75–130).
- An upgrade of GHC or LLVM is checked against Mangler.hs and by llvm-tests and ios-sim.

## Tests

- llvm-tests: simplex-chat-test, each package compiled with these options, on macos-latest aarch64;
  simplexmq-test compiled the same way in the experiment before this branch.
- ios-sim with the core of build-core.sh: onboarding, both layouts, images resized by the core and sent, snapshots.
- build-ios: SimpleX Unit Tests with the export list in the Debug configuration.
- Nix release core built from this branch, the app archived in the Release configuration, and its sizes.
- Before merge: the app with the release core of this branch on an iPhone.

## Results

Measured at 4cf3411ec, before master-914 with #8554 and #8560 was merged into this branch.

Bytes, master-914 → this change: the Nix release core of each, and the app of this branch archived with it
by `xcodebuild archive`, Release, arm64, on the macos-26 image, in two runs of one workflow.

| | master-914 | this change |
|---|---|---|
| SimpleXChat framework | 129,907,280 | 96,722,224 (−25.5%) |
| — `__text` | 110,524,000 | 83,460,744 |
| App bundle | 194,713,878 | 161,528,822 (−17.0%) |
| Zip of the bundle | 58,817,625 | 51,737,518 (−12.0%) |

- Each live `_info` symbol of the packages compiled with LLVM (24,747) lies inside an atom of its own object
  in the link map of the framework.
- Each of the 185 ARMv8.1 and later instructions of the framework lies in a C or assembly object:
  OpenSSL, crypton_sysdrg.o and assembly.o.

| Test | Result |
|---|---|
| llvm-tests: simplex-chat-test, LLVM | 2,951 examples, 0 failures, 9 pending, 1,637.1 s |
| simplexmq-test, LLVM, in the experiment before this branch | 1,324 examples, 0 failures, 598.7 s |
| ios-sim, core of build-core.sh | onboarding, both layouts, 3 × 32 snapshot tests and 512 snapshots equal to the references, images sent; simulator framework `__text` 82,951,136 against 110,005,008 with the native code generator |
| build-ios, Debug export list | 199 tests, 0 failures |
| android-emu, cores rebuilt as flake.nix changed | arm64 and armeabi-v7a apps passed |

Build time, minutes, on GitHub's runners:

| | master-914 | this change |
|---|---|---|
| Nix iOS release core, macos-26, 3 CPUs: simplexmq and simplex-chat, built for each core | 19.9 | 51.6 |
| — the dependencies, built once per change of a dependency, GHC or LLVM | 25.4, 83 fetched from caches | 51.1–52.0, all built |
| — the whole `nix build` | 45 | 96–103 |
| ios-sim, core of build-core.sh | 29.9 | 79.2; 95.5 in the pull request's build |
| llvm-tests, nothing cached | — | 146.5: setup 8.4, build 109.7, suite 27.9; 148.8 in the pull request's build |
| llvm-tests, build of the same commit cached | — | 45 in the experiment, of which the suite 32.9 |

The pull request's build of cb7aa4104, with master-914 merged: llvm-tests 2,951 examples, 0 failures, 9 pending;
ios-sim, android-emu and the jobs of the full matrix passed, except one test of build-ios,
ModerationTests.testContactRowMoreOptions, which failed the same way on two other branches that day.
