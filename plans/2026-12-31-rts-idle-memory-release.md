# Idle memory released to the OS by the GHC runtime

## Problem

GHC's runtime returns memory to the OS only as whole free megablocks (1 MiB).
Free block groups inside partly used megablocks and the empty nursery stay resident while the core is idle.

Measured 31 Dec on Linux x86_64, CLI with 481 connections, GHC 9.14.2, after a burst of 200 messages and 45 s idle:
RssAnon 27.8 MiB with the apps' -xn -A4m, of it about 6 MiB of free block groups and 4 MiB of nursery;
17.3 MiB with the NSE's -A256k -H512k -F0.5 -Fd0.3 -c.

## Change

A GHC 9.14 patch in simplex-chat/haskell.nix (overlays/patches/ghc/ghc-9.14-rts-idle-memory-release.patch),
for all targets; this branch pins it.

- RTS option `--return-unused-memory=<secs>`: the runtime releases the pages of the free block groups
  and of the empty nursery blocks: MADV_DONTNEED on Linux and Android, MADV_FREE_REUSABLE on iOS and macOS,
  nothing on other systems. The pages stay mapped; whole OS pages only (16 KiB on iOS).

  | Value | Released |
  |---|---|
  | absent | nothing: the runtime is unchanged |
  | 0 | the free block groups at every major GC that returns memory; both at every idle GC |
  | N > 0 | both, when the core has been idle for N s after an idle GC |

- With N > 0, the stopped timer thread waits N s instead of indefinitely;
  if no Haskell thread ran, it starts one more idle GC, which releases the pages.
  With -I0, in the non-threaded runtime and with other timers, nothing is released.
- The apps set the option per process:

  | Process | Initialization | Option |
  |---|---|---|
  | iOS app | haskell_init, apps/ios/SimpleXChat/hs_init.c | 5 |
  | iOS NSE | haskell_init_nse | 0 |
  | iOS share extension | haskell_init_se | 0 |
  | Android app | initHS, apps/multiplatform/common/src/commonMain/cpp/android/simplex-api.c | 5 |
  | iOS simulator | the same functions | none |
  | desktop app | initHS, apps/multiplatform/common/src/commonMain/cpp/desktop/simplex-api.c | none |

- The desktop cores and the iOS simulator core are built with cabal and ghcup's GHC
  (scripts/desktop/build-lib-*.sh, scripts/ci/ios-sim/build-core.sh), whose runtime stops at an unknown option.
- N = 5 is below the 15 s timeout of the iOS app's chat_recv_msg_wait (apps/ios/SimpleXChat/API.swift).

```mermaid
stateDiagram-v2
  [*] --> Active
  Active --> Active: major GC that returns memory, with 0: free block groups released
  Active --> IdleGC: idle for -I (0.3 s)
  IdleGC --> Released: with 0
  IdleGC --> Waiting: with N, timer stopped
  Waiting --> Active: a Haskell thread runs
  Waiting --> Released: N s with no thread run, one more idle GC
  Released --> Active: a Haskell thread runs
```

## Measurements

Interleaved batch of 31 Dec, 3 rounds, CLI relinked with the patched runtime objects
(the stock objects of the same GHC build give a binary byte-identical to the released toolchain's),
before the option: the delayed build releases as the value 5 does, the other as the value 0.

| Options | Build | RssAnon at idle | CPU per message, 1 every 1.5 s | CPU per message, 1 every 5 s |
|---|---|---|---|---|
| -xn -A4m | delayed 5 s | 27.82 → 18.50 MiB | 33.33 → 33.50 ms | 38.33 → 38.61 ms |
| NSE options | delayed 5 s | 17.33 → 14.85 MiB | 77.00 → 77.00 ms | 81.39 → 82.50 ms |
| NSE options | at every major GC and idle GC | 17.33 → 13.76 MiB | 77.00 → 77.67 ms | 81.39 → 83.61 ms |

CPU is counted in 10 ms ticks: 0.5 ms per message at 1.5 s, 0.83 ms at 5 s.
Releasing at every idle GC with -xn -A4m saved 9.6 MiB but cost 2.2–2.8 ms per message (700 page faults).

## Tests

- GHC's RTS testsuite (testsuite/tests/rts) in the normal, threaded, sanity (-DS) and non-moving ways,
  without the option and with each value, against the unpatched runtime.
- Stress tests with data checked after each idle period, passed: 13 runtime configurations with 0, 10 with 5,
  with -DS among them; without the option, as many MADV_DONTNEED calls as the unpatched runtime.
- Invalid values (-1, x, empty) stop the program with "bad value for --return-unused-memory".
- This branch: the Nix cores, iOS on a dispatch of build.yml, and the Android app with the option
  in the emulator (arm64 in the Linux apps job, armv7a).
