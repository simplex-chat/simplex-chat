# Internal releases: release what passed

## Problem

A daily internal release goes out only when all its 22 jobs pass, on four kinds of runners. The first release on master-test-release needed three attempts to reach the approval, although all apps were fine: Maven Central answered 429 Too Many Requests, Ubuntu's package snapshot server answered 502, and a runner lost its connection. After the approval, TestFlight received the iOS build, while the simplex-chat-test release stopped on two defects: Google Play answered HTTP 400 to a request whose response the script hides, and the Windows build made its UI update with desktop build 176 in place of 177.

## User stories

- U1. A tester gets the day's build of their platform whenever that platform's build passed, whatever failed on other platforms.
- U2. The owner approves a release knowing what passed, what failed and what changed since the last release.
- U3. The owner can hold a release back to repeat a failed build, when that platform matters that day.
- U4. Testers have the day's builds at the start of the working day.
- U5. A release of a change that leaves the core library unchanged compiles no core library again.
- U6. Release files are not kept downloadable after the owner's decision.

## Flow

```mermaid
flowchart LR
  S[02:00 UTC<br>or a manual run] --> N[build numbers]
  N --> B1[desktop builds:<br>Ubuntu ×4, macOS ×2, Windows]
  N --> B2[iOS archive]
  N --> AC[Android core libraries]
  AC --> B3[Android APKs and Play bundle]
  AC --> T1[Android test]
  N --> T2[desktop test]
  N --> T3[iOS test]
  B1 --> R[results: each build and test]
  B2 --> R
  B3 --> R
  T1 --> R
  T2 --> R
  T3 --> R
  R --> A{owner's approval}
  A -->|iOS archive built| TF[TestFlight]
  A -->|any desktop or Android build passed| P[simplex-chat-test release:<br>what passed, the rest named]
  TF --> C[release files deleted]
  P --> C
```

Today every upload waits for every build and every test, and the Android build waits for the Android test, which builds the Android core libraries.

## Rules

- R1 (U1). TestFlight takes the iOS archive alone. The simplex-chat-test release takes the desktop packages that passed and, when the Android build passed, the test APKs and the Play link; the Android build needs both core libraries, 64-bit and 32-bit.
- R2 (U1). No build waits for a test. The release builds the Android core libraries, and the Android build and the Android test both take them.
- R3 (U2). The approval is requested when every build and test has finished and at least one build passed. The run summary lists each build and test with its result, before the approval.
- R4 (U1, U2). The release notes name the platforms missing from the release.
- R5 (U3). To repeat a failed build first, the owner cancels the run at the approval, then re-runs its failed jobs: builds that passed keep their files, and the approval is requested again.
- R6 (U4). The schedule starts at 02:00 UTC. The iOS test of a release stops after 3 hours 30 minutes. A release does not wait for build.yml: its result and failed jobs are among the results before the approval.
- R7 (U5). When the core sources and toolchain are unchanged, a release takes the Android, macOS, Windows and iOS core libraries of the last release the owner approved. It builds the Linux core libraries each time, on their cached build directories, and the others otherwise, with the Haskell caches. Tagged public releases keep building from source without caches.
- R8 (U6). After a rejection, or after both uploads passed, the release files of the run are deleted. After a failed upload or a cancellation they stay for 30 days, for a re-run.
- R9 (U1). Each published file is still checked against the digest that its build job gave.

## System design

| Part | Depends on | Gives |
|---|---|---|
| build numbers | build.yml's run on the commit | the numbers of the release |
| each desktop build | build numbers | packages and their digests |
| iOS archive | build numbers | the archive and its digest |
| Android core libraries | build numbers | arm64 and armv7a cores |
| Android build | Android core libraries | APKs, bundle, their digests |
| Android, desktop, iOS tests | build numbers; the Android test also the Android cores | results only |
| results | every build and test | the summary for the owner, the list of missing platforms |
| TestFlight | results, iOS archive | upload for internal testing |
| simplex-chat-test release | results, the builds that passed | release, Play link |
| clean-up | the owner's decision, both uploads | release files deleted or kept |

## Pull requests

0. Fixes of the first test release: Google's reply printed when a Play request fails; the Windows build with the release's desktop build number, checked after the msi.
1. Release what passed: R1–R6, R8, R9; the Android test without the 32-bit test app.
2. Caches for internal releases: R7's core libraries of the last approved release and Haskell caches, a Gradle dependency cache.
3. macOS signing and notarization in a macOS job after the approval.
4. Into master: a revert of the test commits of #8414, then master-test-release merged into master.

Planned after these: an Internal channel in the FOSS Android build that downloads the newer test APK and opens Android's installer; the release bot that announces releases.
