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

- When the core has been idle for 5 s after an idle GC, the runtime releases the pages of the free block groups
  and of the empty nursery blocks: MADV_DONTNEED on Linux and Android, MADV_FREE_REUSABLE on iOS and macOS,
  nothing on other systems. The pages stay mapped; whole OS pages only (16 KiB on iOS).
- The stopped timer thread waits 5 s instead of indefinitely; if no Haskell thread ran,
  it starts one more idle GC, which releases the pages.
- With -I0, in the non-threaded runtime and with other timers, nothing changes.

```mermaid
stateDiagram-v2
  [*] --> Active
  Active --> IdleGC: idle for -I (0.3 s)
  IdleGC --> Waiting: idle GC, timer stopped
  Waiting --> Active: a Haskell thread runs
  Waiting --> Released: 5 s with no thread run: one more idle GC releases the pages
  Released --> Active: a Haskell thread runs
```

## Measurements

Interleaved batch of 31 Dec, 3 rounds, CLI relinked with the patched runtime objects
(the stock objects of the same GHC build give a binary byte-identical to the released toolchain's):

| Options | RssAnon at idle | CPU per message, 1 every 1.5 s | CPU per message, 1 every 5 s |
|---|---|---|---|
| -xn -A4m | 27.82 → 18.50 MiB | 33.33 → 33.50 ms | 38.33 → 38.61 ms |
| NSE options | 17.33 → 14.85 MiB | 77.00 → 77.00 ms | 81.39 → 82.50 ms |

CPU is counted in 10 ms ticks: 0.5 ms per message at 1.5 s, 0.83 ms at 5 s.
Releasing at every idle GC without the delay saved 9.6 MiB but cost 2.2–2.8 ms per message (700 page faults).

## Tests

- GHC's RTS testsuite (testsuite/tests/rts) in the normal, threaded, sanity (-DS) and non-moving ways:
  the same failures as the unpatched runtime.
- A stress test with 6.5 s idle periods and data checked after each, in 10 runtime configurations with -DS.
- This branch: the Nix cores, iOS on a dispatch of build.yml and Android in its Linux apps job.
