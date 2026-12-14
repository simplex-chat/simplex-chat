# Smaller iOS core with GHC's LLVM backend

## Problem

On master-914 the iOS app bundle is 194.7 MB uncompressed; the SimpleXChat framework, which contains the core, is 129.9 MB of it.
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

- scripts/ci/ios-sim/llvm-options.sh: the same options for cabal, with LLVM 19.1.7 of Homebrew, as a cabal.project stanza;
- ios-sim: build-core.sh compiles the simulator core with this stanza;
- llvm-tests.yml, job llvm-tests of build.yml: simplex-chat-test compiled with this stanza on macos-latest aarch64,
  the whole suite, on pushes to master and stable and for pull requests that change the workflow or the script.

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
  N["flake.nix<br>iosLlvmGhcOptions"] --> H["Hydra: iOS release core"]
  C["llvm-options.sh<br>cabal stanza"] --> I["ios-sim: simulator core,<br>Debug export list, smoke test"]
  C --> T["llvm-tests: simplex-chat-test"]
```

## Conditions

- `-dno-llvm-mangler` is a hidden debugging flag of GHC 9.14.2 (Driver/Session.hs:1661, Driver/Pipeline/Execute.hs:240).
- GHC's mangler removes `.subsections_via_symbols` so that dead stripping keeps the info tables (CmmToLlvm/Mangler.hs:49–54).
  With LLVM 19.1.7 each live `_info` symbol of the linked framework lies in the atom of its function's code (link map).
- The mangler's other rewrites have no effect on aarch64-darwin: Mach-O assembly has no `.type` lines,
  and the call and jump rewrites are limited to RISC-V and LoongArch (Mangler.hs:75–130).
- An upgrade of GHC or LLVM is checked against Mangler.hs and by llvm-tests and ios-sim.

## Tests

- simplex-chat-test and simplexmq-test, each package compiled with these options, on macos-latest aarch64.
- ios-sim with the Nix-built release core and with the core of build-core.sh:
  onboarding, both layouts, images resized by the core and sent, snapshots.
- build-ios: SimpleX Unit Tests with the export list in the Debug configuration.
- Nix release core built from this branch, the app archived in the Release configuration, and its sizes.
- Before merge: the app with the release core of this branch on an iPhone.

## Results

Measured in the experiment that preceded this branch, with the same options; to be replaced by the runs of this branch.

Bytes, master-914 → this change; `xcodebuild archive`, Release, arm64, Xcode 26.6.

| | master-914 | this change |
|---|---|---|
| SimpleXChat framework | 129,907,280 | 96,722,224 |
| — `__text` | 110,524,000 | 83,460,744 |
| App bundle | 194,713,878 | 161,528,822 |

| Test | Result |
|---|---|
| simplex-chat-test, LLVM | 2,951 examples, 0 failures, 1,919.5 s; native code generator on the same runner type: 1,798.0 s |
| simplexmq-test, LLVM | 1,324 examples, 0 failures, 598.7 s |
| ios-sim, Nix core without `strip -x` | onboarding, 512 snapshots equal to the references, images sent |
| ios-sim, core of build-core.sh | the same; framework `__text` 82,951,128 against 110,005,008 with the native code generator |
| build-ios, Debug export list | 199 tests, 0 failures |

Build time, minutes:

| | master-914 | this change |
|---|---|---|
| Nix iOS core, macos-26, 3 CPUs | 45, 102 derivations | 103, 190 derivations |
| simplexmq and simplex-chat in that build | 19.9 | 51.8 |
| ios-sim, core of build-core.sh | 29.9 | 74.8 |
| llvm-tests, nothing cached | — | 166: setup 9.1, dependencies 37.4, simplexmq 17.9, simplex-chat 35.7, test suite 32.2, tests 32.9 |
| llvm-tests, build of the same commit cached | — | 45, of which tests 32.9 |
