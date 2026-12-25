# NSE memory with the GHC 9.14 core

## Problem

The notification service extension (NSE) uses more memory with the GHC 9.14 core than with the GHC 9.6.3 core: with 9.14.2, 0.48 MiB more after start, 0.50 MiB more at the peak with one notification and 0.72 MiB more with five; with 9.14.1, 0.35 to 0.61 MiB more after start in seven runs (macOS harness of the NSE's core API flow).

In each major collection, the RTS writes the static link field of every reachable static closure that can refer to a CAF, so the pages of the core's data segment that hold these closures become dirty: 7.88 MiB with 9.6.3, 8.42 MiB with 9.14.1 and 9.14.2, of 10.45, 10.97 and 11.05 MiB. With page-in linking (iOS 16 and newer), a page of the core's data that the process does not write stays clean.

## Decisions

- RTS option `--keep-cafs`, a GHC patch in simplex-chat/haskell.nix for the darwin targets of GHC 9.14:
  - `RtsFlags.GcFlags.keepCAFs`, set by the option;
  - `initStorage` sets `keepCAFs`, the variable of the link option `-fkeep-cafs`: `newCAF` puts each entered CAF on `dyn_caf_list`, and every collection evacuates the values of the CAFs on that list (`markCAFs`);
  - `evacuate` returns at a static closure in every collection, as it does in minor collections;
  - `rtsSupportsKeepCAFs()` returns true.
- `haskell_init_nse` passes `--keep-cafs` on iOS 16 and newer when `rtsSupportsKeepCAFs()` returns true. hs_init.c defines `rtsSupportsKeepCAFs` as a weak function that returns false; the definition of a patched RTS replaces it at link time. A core whose RTS lacks the patch starts without the option; with it, such an RTS exits at the unknown option (rts/RtsFlags.c, `errorUsage`). The ios-sim core, built by cabal with the GHC of setup-haskell-action, is such a core.
- The Nix build of the iOS core fails when its RTS lacks `rtsSupportsKeepCAFs`.
- flake.nix pins the haskell.nix branch until its pull request is merged.

```mermaid
flowchart TD
  B["Nix build of the iOS core"] --> C{"rtsSupportsKeepCAFs in the core archive?"}
  C -->|no| F["build fails"]
  C -->|yes| N
  N["NSE: haskell_init_nse"] --> Q{"iOS 16 or newer?"}
  Q -->|no| O
  Q -->|yes| S{"rtsSupportsKeepCAFs()"}
  S -->|"true: patched RTS"| K["+RTS -A256k -kc4k -H512k -F0.5 -Fd0.3 -c --keep-cafs"]
  S -->|"false: weak definition of hs_init.c"| O["+RTS -A256k -kc4k -H512k -F0.5 -Fd0.3 -c"]
  K --> R1["newCAF: entered CAF on dyn_caf_list"]
  R1 --> G1["each collection: values of the listed CAFs evacuated;<br>static closures skipped"]
  G1 --> P1["static closures other than entered CAFs: unwritten"]
  O --> R2["newCAF: entered CAF on the mutable list"]
  R2 --> G2["major collection: reachable static closures traversed,<br>their link fields written"]
  G2 --> P2["static closures reached in a major collection: written"]
```

## Tests

- The Nix-built iOS core in the macOS harness of the NSE flow, with one notification and with five notifications of text, group and file messages over more than two minutes: 9.6.3, 9.14.2 as on master-914, this core without the option and with it.
- The macOS harness with hs_init.c compiled at -O0 with LTO and linked with the framework's export list: the RTS's `keepCAFs` after `haskell_init_nse`, true with this core and false with the 9.14.1 core.
- The SimpleXChat framework, with hs_init.c compiled at -Os with full LTO, in Debug and in Release, which also links with the export list: `haskell_init_nse` calls `rtsSupportsKeepCAFs` of this core and tests its result.
- The core tests, built with this compiler: the whole suite with `+RTS --keep-cafs`; the Mobile API and direct chat tests with the options of the NSE, with and without `--keep-cafs`.
- ios-sim smoke test: `haskell_init_nse` of the app's framework, run in a process of the simulator, returns, and the RTS's `keepCAFs` is 0 with the ios-sim core and 1 with the Nix core of this change.
- On one device with iOS 16 or newer: page-in linking active in the NSE process: the NSE's footprint is below 11 MiB when `haskell_init_nse` starts. When dyld applies all fixups at launch, the footprint at that point includes the 706 pages of the SimpleXChat framework's `__DATA` that have fixups (11.03 MiB with the 9.14.2 core), resident or compressed.
