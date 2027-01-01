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
  and of the empty nursery blocks, whole OS pages only (16 KiB on iOS):
  MADV_DONTNEED on Linux and Android, so that later writes get zero-filled pages;
  MADV_FREE_REUSABLE on iOS and macOS, nothing on other systems. A failed call is reported, and the runtime continues.

  | Value | Released |
  |---|---|
  | absent | nothing; on Linux and Android the runtime runs stock code, on iOS and macOS almost: a flag test per nursery block opened and at the block allocator's exits, and the flag kept in freeGroup |
  | 0 | the free block groups at every major GC that returns memory; both at every idle GC |
  | N > 0 | both, when the core has been idle for N s after an idle GC |

- On iOS and macOS a released page stays mapped and outside the footprint until MADV_FREE_REUSE,
  also after a write, so each released range gets MADV_FREE_REUSE, over every page it touches,
  before the runtime writes to it:

  | Released range | Marked | MADV_FREE_REUSE |
  |---|---|---|
  | free block group | the group, kept through coalescing and splits | when the block allocator hands the group out; a released megablock before it is split |
  | empty nursery block | the block, after the nursery is sorted by address | when the block is opened, with up to 15 following marked blocks: the heap check's next block, allocate(), pinned blocks, a nursery assigned to a capability |
  | decommitted megablock, large address space only | none | when the megablock is committed again |

  A mmap over the range would not free the pages: the old ones stay in the mapping's VM object until it is unmapped.
  Stock GHC's MADV_FREE keeps pages in the footprint until the system reclaims them.

  ```mermaid
  flowchart LR
    R["release: MADV_FREE_REUSABLE"] --> M["mark on the group or block"]
    M --> K["coalescing and splits keep the mark"]
    M --> H["group handed out or block opened"]
    K --> H
    H --> U["MADV_FREE_REUSE, mark cleared"]
    U --> W["runtime writes to the range"]
  ```

- With N > 0, after an idle GC the stopped timer thread waits the larger of N s and -Iw instead of indefinitely;
  if no Haskell thread ran, it starts one more idle GC, which releases the pages,
  and then waits without a timeout, as stock does, until a Haskell thread runs: one release per idle period.
  A Haskell thread running during the wait ends it, so the release comes only after N s of complete idleness,
  and activity more often than every N s, messages or background timers, postpones it.
  With -I0, in the non-threaded runtime and with other timers, nothing is released.
- Not released: megablocks kept by -F and -Fd, the empty pinned block, the GC threads' free blocks,
  free non-moving segments and -n chunks.
- The timer's wait on iOS and macOS is relative already (libpthread converts the deadline at the call),
  so after a suspension longer than N s it ends at resume, and the release follows then.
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
  Waiting --> Released: max(N, -Iw) s with no thread run, one more idle GC
  Released --> Active: a Haskell thread runs, the timer waits without a timeout until then
```

## Measurements

Interleaved batch of 1 Jan, 5 rounds, CLI relinked with the runtime of each GHC build;
stock is the unpatched runtime of the same GHC build.
Each round: start, a burst of 200 messages, 45 s idle (C), 20 messages (D), 10 s idle (E),
20 messages 1.5 s apart, 30 messages 5 s apart. Means, MiB and ms per received message:

| -xn -A4m | stock | option 5 |
|---|---|---|
| RssAnon after start | 21.88 | 16.01 |
| RssAnon at C | 27.90 | 18.51 |
| RssAnon at D | 28.06 | 26.91 |
| RssAnon at E | 28.06 | 18.50 |
| RssAnon peak in the burst | 27.90 | 27.92 |
| CPU, burst | 9.15 | 9.32 |
| CPU, 1 every 1.5 s | 35.70 | 35.90 |
| CPU, 1 every 5 s | 40.47 | 40.80 |
| page faults per message, 1 every 5 s | 0.56 | 1.31 |
| longest GC pause | 1.24 | 1.20 |

| NSE options | stock | option 0 |
|---|---|---|
| RssAnon after start | 14.53 | 11.56 |
| RssAnon at C | 17.02 | 13.70 |
| RssAnon at D | 17.11 | 14.11 |
| RssAnon at E | 17.11 | 13.77 |
| RssAnon peak in the burst | 17.02 | 14.28 |
| CPU, burst | 74.32 | 74.97 |
| CPU, 1 every 1.5 s | 99.00 | 100.80 |
| CPU, 1 every 5 s | 102.93 | 101.87 |
| page faults per message, 1 every 5 s | 0.42 | 477 |
| longest GC pause | 13.96 | 13.60 |

- CPU is counted in 10 ms ticks: 1 every 5 s takes 121–122 ticks per round on stock, 122–123 with 5.
- With 5, the first messages after the 35 s idle re-fault the released pages once, about 1,100 faults.
- The option builds give the same results as the builds without the option that they replace:
  the delayed 5 s build with -xn -A4m (C 18.36 MiB, 40.87 ms at 5 s),
  the release at every major GC and idle GC with the NSE options (C 13.70 MiB, 102.67 ms at 5 s).
- In the batch of 31 Dec, releasing at every idle GC with -xn -A4m saved 9.6 MiB
  but cost 2.2–2.8 ms per message (700 page faults).
- One message at a time, 10 s apart, after the start and 15 s idle (1 Jan, -xn -A4m, RssAnon in KiB):

  | | idle | after message 1 | 9 s later | after message 2 |
  |---|---|---|---|---|
  | stock | 21,444 | 22,336 | 22,336 | 22,844 |
  | option 5 | 16,232 | 20,420 | 16,840 | 19,608 |

  One received message re-faults 3–4 MiB, about the whole nursery.
  9 s after a message, 3 of 6 releases did not happen: background activity in the 5 s wait postponed them.
  With 30 messages 5 s apart, no release happened between the messages.
- The calls on macOS 26.7.3 arm64 (fork run 53121937391, scripts/ci/darwin-release-test.c, 3 rounds), µs per call:

  | Range | REUSABLE | REUSE after a write | REUSE before a write | REUSE, nothing released |
  |---|---|---|---|---|
  | 16 KiB | 0.63–0.74 | 0.18–0.20 | 0.51–0.67 | 0.16–0.19 |
  | 64 KiB | 1.06–1.35 | 0.31–0.32 | 1.20–1.61 | 0.17–0.19 |
  | 1 MiB | 7.4–14.6 | 2.5–3.1 | 16.7–30.0 | 0.17 |

  A write costs 0.007–0.012 µs per page normally and after REUSE, 0.47–0.77 µs after REUSABLE alone (a fault).
  An unaligned REUSE restored the footprint of its edge pages, and an unaligned REUSABLE released them:
  XNU rounds both outward, so the runtime rounds the release inward itself.
- Per release and one message after it, with the counts of the test build and the idle free list of 5.7 MiB,
  estimated from these times: REUSABLE on about 45 free groups and 6 nursery runs, 0.10–0.16 ms;
  REUSE of 30–42 nursery runs of 64 KiB and 79–116 free groups, 0.13–0.21 ms; together 0.23–0.37 ms,
  without page faults.

## Tests

- GHC's RTS testsuite (testsuite/tests/rts) in the normal, threaded, sanity (-DS) and non-moving ways,
  without the option and with 0 and 5 compiled in (-with-rtsopts): the same failures as the unpatched runtime,
  besides the tests that print the -with-rtsopts value or warn about it with -no-hs-main.
  The field was then moved to the end of RTS_FLAGS, so that no existing field moves;
  after the move, T12870g, T12870h and traceEvent, which read the flags from Haskell, pass in all eight ways.
- Stress tests with data checked after each idle period, passed before and after the move:
  13 runtime configurations with 0, 10 with 5,
  with -DS among them; without the option, as many MADV_DONTNEED calls as the unpatched runtime.
- Invalid values (-1, x, empty) stop the program with "bad value for --return-unused-memory".
- The iOS and macOS bookkeeping, compiled on Linux in a test build with the release as mprotect(PROT_NONE)
  and MADV_FREE_REUSE as mprotect(PROT_READ|PROT_WRITE), so that a write before MADV_FREE_REUSE faults:
  the testsuite in the eight ways with 0 and the stress tests show the failures of the unpatched runtime.
  Per release with -xn -A4m it counts 5–6 nursery runs released and 25–76 free groups;
  after one message, 30–42 MADV_FREE_REUSE calls for 1.9–2.5 MiB of nursery and 64–116 for free groups;
  after timers only, 1–2 calls for 64–88 KiB.
- This branch: the Nix cores, iOS on a dispatch of build.yml, and the Android app with the option
  in the emulator (arm64 in the Linux apps job, armv7a).
- Observation: when a branch changes apps/ios and the Nix files, the macOS job's snapshot step leaves two simulators
  booted through the Nix step (.github/workflows/ios.yml:156-160, 398-402), and GHC then builds in 228 min
  instead of 107 min; the iOS core is therefore built from a branch that changes the pin only.
