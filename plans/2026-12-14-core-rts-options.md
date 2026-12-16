# Less memory used by the core in the apps

## Problem

The iOS app, the Android app and the desktop app start the core's runtime with `-A64m -H64m`,
with `-xn` except on Windows.
Measured with the CLI v7.2.0-beta.914 of the fork and these options, Linux aarch64, 350 connections
(evgeny-simplex/simplex-chat runs 49136052147 and 49141191672):

- the 64 MiB allocation area becomes resident once 64 MiB has been allocated, and `-H64m` keeps at least 64 MiB;
  the desktop app allocates that much while it starts with 300 contacts,
  and in the iOS app the area is in the footprint from the start;
- large objects accumulate between collections up to the size of the allocation area;
- a thread whose stack grows beyond 1 KiB is given a 32 KiB stack chunk,
  and two such threads remain for each contact whose message was received: 66 KiB per contact.

## Change

- iOS app, Android, desktop on Linux, macOS and Windows: `-A4m -kc4k` in place of `-A64m -H64m`; `-xn` is kept.
- NSE and SE: `-kc4k` added.
- The Node.js and Python packages and the relay keep their options.

```mermaid
flowchart LR
  B1["haskell_init, Android, desktop:<br>-A64m -H64m -xn"] --> A1["-A4m -kc4k -xn"]
  B2["desktop on Windows:<br>-A64m -H64m"] --> A2["-A4m -kc4k"]
  B3["haskell_init_nse:<br>-A256k -H512k -F0.5 -Fd0.3 -c"] --> A3["-A256k -kc4k -H512k -F0.5 -Fd0.3 -c"]
  B4["haskell_init_se:<br>-A1m -H1m -F0.5 -Fd1 -c"] --> A4["-A1m -kc4k -H1m -F0.5 -Fd1 -c"]
  A3 -->|"simplex-chat#8486, iOS 16+"| A5["... --keep-cafs"]
```

## Tests

- Memory in the apps, by a workflow of the fork:
  each app is built twice from one core build, with the init files of master-914 and with this change,
  and each runner measures both builds in alternating order.
  The app's user has 300 contacts on a local SMP server.
  Samples: at rest, 60 s after the app is idle; R1, 500 messages from one contact, at most 100 without a receipt;
  R2, one message from each contact; after each round, 45 s after the app is idle again.
  - Android: debug APK with the Nix core, emulator of API 34 with ARM translation, 3 runners.
  - Desktop on Linux: the core of scripts/desktop/build-lib-linux.sh, 3 runners.
  - iOS: Debug build with the Nix iOS core, iPhone 17 simulator, 3 pairs of sessions on each of 2 runners.
- NSE and SE options: the notification flow of the NSE memory harness on macOS,
  with the Nix iOS core of master-914, and for `--keep-cafs` the core of simplex-chat#8486;
  one notification (8 rounds) and five notifications (6 rounds).
- android-emu, desktop-linux and ios-sim; the reduced build.

## Results

MiB, master-914 → this change; medians of 3 runners, and on iOS of 6 session pairs on 2 runners.
In every session every message was received, as counted by the delivery receipts at the sender.

| | at rest | after R1 | after R2 | peak during R1 |
|---|---|---|---|---|
| desktop, GHC heap | 72.4 → 10.7 | 114.5 → 19.3 | 134.4 → 31.4 | |
| desktop, process RSS | 515.4 → 456.5 | | 693.6 → 584.9 | 698.1 → 595.3 |
| Android, unnamed writable memory | 87.6 → 31.9 | 117.6 → 46.6 | 161.2 → 70.3 | |
| Android, process RSS | 637.7 → 580.6 | | 771.8 → 679.9 | 773.4 → 663.4 |
| iOS, VM_ALLOCATE in the footprint | 72.4 → 11.2 | 78.0 → 16.1 | 124.8 → 27.2 | |
| iOS, footprint | 163.9 → 102.6 | 172.6 → 111.0 | 259.0 → 147.4 | 225.2 → 111.4 |

- Desktop: after R1, 41.0 MiB of the GHC heap of master-914 is LazyFree, returned to the system with MADV_FREE.
  Two builds with equal options differ by at most 0.6 MiB of GHC heap and by −81 to +52 MiB of process RSS.
- Android: the core's runtime has no fixed address range, so its heap is counted with the other unnamed writable memory.
- CPU of the app process over a session, s: desktop 80.1 → 79.1, Android 144.1 → 141.7, iOS 154.6 → 171.7;
  the median of the paired differences is +0.2, +1.6 and +0.1 s.
  On iOS, the threads other than the main thread used 28.7 → 26.2 s during R2 (second run, which records them).
- Longest GC pauses: desktop, minor 16 → 3 ms, major 12 → 2 ms; iOS, minor 42.0 → 26.5 ms, major 52.5 → 10.0 ms.

NSE memory harness, peak physical footprint, MiB, medians of 8 rounds (one notification) and 6 rounds (five):

| options | one notification | five notifications |
|---|---|---|
| NSE | 16.24 | 17.52 |
| NSE `-kc4k` | 16.15 | 16.28 |
| NSE `--keep-cafs` | 11.24 | 11.65 |
| NSE `--keep-cafs -kc4k` | 10.28 | 11.56 |
| SE | 17.15 | 18.31 |
| SE `-kc4k` | 17.24 | 18.35 |

The SE rounds with and without `-kc4k` overlap.
`-kc4k` is kept in the SE for the delivery workers started by a message to a group, one per member's queue;
this case is not measured.

All tests passed.
