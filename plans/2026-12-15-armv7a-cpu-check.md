# The armv7a core passes its CPU check

## Problem

The Nix build of the armv7a core (`armv7a-android:lib:simplex-chat`) fails on master-914 in its CPU check
(`checkCpu` in flake.nix, scripts/nix/check-cpu.awk): "25 instructions beyond the minimum CPU",
in https://github.com/simplex-chat/simplex-chat/actions/runs/49623346728 (job "core library for Android armv7a").
The flagged words are data of GHC's code, such as `fe5dca87`, which LLVM decodes as `vselvs.f32` of ARMv8,
and `01ec4e98`, which it decodes as `stlexheq` of ARMv8.

## Cause

- GHC's LLVM backend emits each info table as the prefix data of its function: `.p2align 2`, `.long` words, then code.
- LLVM's ARM assembler marks such data from its second word:
  when a section starts with `.p2align` and data, its `$d` mapping symbol is at offset 4 and `$a` is at the code.
- With split sections, which #8551 turned on for the Haskell packages, each info table starts its own section;
  before, only the first info table of each module did.
- In libsimplex.so the first word of such a section follows the previous section's code,
  so llvm-objdump decodes it as an instruction,
  and the check fails when it is an encoding that only ARMv8 has:
  the offset of a constructor's name (`fe…`) or of an SRT (`01…`).

## Fix

- The armv7a link writes its map: `-optl-Wl,-Map=libsimplex.map`.
- check-cpu.awk reads the map given in `map`, and skips the words of each input section of `.text`
  that are before the section's first mapping symbol.
- `checkCpu` takes the map as its last argument: `libsimplex.map` for armv7a, empty for arm64 and iOS,
  whose checks are unchanged.

```mermaid
flowchart LR
  G["GHC info table:<br>.p2align 2, .long, code"] --> A["ARM assembler:<br>$d at offset 4, $a at the code"]
  A --> L["lld: libsimplex.so<br>and libsimplex.map"]
  L --> O["llvm-objdump -d<br>all features, ARMv7+NEON"]
  L -->|"input sections,<br>mapping symbols"| S["words before the first<br>mapping symbol of a section"]
  O --> K{"check-cpu.awk:<br>decoded with all features only"}
  S -->|skipped| K
  K -->|none| P["strip, zip"]
  K -->|otherwise| X["build fails"]
```

## Tests

- Libraries linked by lld from objects of llvm-mc, all LLVM 21.1.8:
  two GHC-like sections whose first words are `fe5dca87` and `01ec4e98`, after a function:
  the check fails without the map and passes with it;
  with a function of `lda` and `vselvs.f32` added: the check fails on these two instructions.
- An arm64 Mach-O object with `ldadd`: the same output of the iOS check before and after the change.
- The armv7a core of master-914 with its map: the check before the change fails, and with the map it passes;
  with an ARMv8 instruction written into a C function of the library, it fails on that word.
- android-emu with `armv7a` on the fork branch: both cores built with their checks, both apps' smoke tests.
