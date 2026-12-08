# NSE memory with the GHC 9.14 core

## Problem

The notification service extension (NSE) uses more memory with the GHC 9.14.1 core than with the GHC 9.6.3 core: 0.35 to 0.61 MiB more after start in seven runs, and from the third notification on 1 MiB more in 5 of 6 rounds of one run (macOS harness of the NSE's core API flow).

In each major collection, the RTS writes the static link field of every reachable static closure that can refer to a CAF, so the pages of the core's data segment that hold these closures become dirty: 7.88 MiB with 9.6.3, 8.42 MiB with 9.14.1, of 10.45 and 10.97 MiB. With page-in linking (iOS 16 and newer), a page of the core's data that the process does not write stays clean.

## Decisions

- RTS option `--keep-cafs`, a GHC patch in simplex-chat/haskell.nix for the darwin targets of GHC 9.14:
  - `RtsFlags.GcFlags.keepCAFs`, set by the option;
  - `initStorage` sets `keepCAFs`, the variable of the link option `-fkeep-cafs`: `newCAF` puts each entered CAF on `dyn_caf_list`, and every collection evacuates the values of the CAFs on that list (`markCAFs`);
  - `evacuate` returns at a static closure in every collection, as it does in minor collections.
- `haskell_init_nse` passes `--keep-cafs` on iOS 16 and newer.
- The Nix build of the iOS core fails when its RTS lacks `--keep-cafs`, because a process whose RTS lacks the option exits at the unknown option.
- flake.nix pins the haskell.nix branch until its pull request is merged.

```mermaid
flowchart TD
  B["Nix build of the iOS core"] --> C{"--keep-cafs in the RTS options of the core archive?"}
  C -->|no| F["build fails"]
  C -->|yes| N
  N["NSE: haskell_init_nse"] --> Q{"iOS 16 or newer?"}
  Q -->|yes| K["+RTS -A256k -H512k -F0.5 -Fd0.3 -c --keep-cafs"]
  Q -->|no| O["+RTS -A256k -H512k -F0.5 -Fd0.3 -c"]
  K --> R1["newCAF: entered CAF on dyn_caf_list"]
  R1 --> G1["each collection: values of the listed CAFs evacuated;<br>static closures skipped"]
  G1 --> P1["static closures other than entered CAFs: unwritten"]
  O --> R2["newCAF: entered CAF on the mutable list"]
  R2 --> G2["major collection: reachable static closures traversed,<br>their link fields written"]
  G2 --> P2["static closures reached in a major collection: written"]
```

## Tests

- The Nix-built iOS core in the macOS harness of the NSE flow, with one notification and with five notifications of text, group and file messages over more than two minutes: 9.6.3, 9.14.1 as on master-914, this core without the option and with it.
- The core tests, built with this compiler: the whole suite with `+RTS --keep-cafs`; the Mobile API and direct chat tests with the options of the NSE, with and without `--keep-cafs`.
- On one device with iOS 16 or newer: page-in linking active in the NSE process.
