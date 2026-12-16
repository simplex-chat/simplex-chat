# Smaller iOS core with GHC's native code generator

## Problem

The iOS app bundle is 194.7 MB uncompressed; the SimpleXChat framework, which contains the core, is 129.9 MB of it.
Xcode's linker removes unused code per atom, and in an object without the Mach-O flag `MH_SUBSECTIONS_VIA_SYMBOLS`
each section is one atom.
GHC's native code generator does not set this flag on aarch64 (GHC issue 24962),
so the linker keeps the whole code of each Haskell module that it links, GHC's own libraries included.

## Change

- simplex-chat/haskell.nix#13 patches GHC 9.14 for aarch64-darwin targets:
  GHC flags each object it assembles, marks each info label `.alt_entry`, and places jump tables in `__text`,
  so that a proc, its info tables and its continuations are one atom.
- flake.nix and flake.lock pin that pull request's branch; after its merge, they pin simplex-chat/haskell.nix `simplex`.
  The derivations of the other platforms are unchanged.
- scripts/nix/check-cpu.awk: GHC's objects, now flagged as the C compiler's are, are recognised by their
  dead strip preventer labels (`_dsp__…_dsp`), so their info tables are not read as instructions.

```mermaid
flowchart LR
  P["haskell.nix #13<br>alt_entry per info label<br>subsections via symbols"] --> G["GHC 9.14.2<br>aarch64-darwin"]
  G --> N["Nix: iOS release core<br>every object flagged"]
  N --> X["Xcode ld -dead_strip"]
  X --> S["framework 129.9 → 69.1 MB"]
```

## Tests

- build-ios: both Nix iOS cores built with the patched GHC, with the A7 CPU check.
- Fork runs of the same pin: simplex-chat-test 2,951 examples and simplexmq-test 1,326, 0 failures;
  the app with the release core in the simulator: onboarding, 512 snapshots unchanged, images sent.
- Before merge: the app with this core on an iPhone.
