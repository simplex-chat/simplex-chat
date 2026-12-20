# Core size budget in CI

## Problem

The chat core is most of the apps' size.
A pull request that grows it is not seen before it merges, so the core grew close to iOS's 200 MB limit,
and the Android app's install size made people remove it.

## What CI builds that holds the core

| Artifact | Job, step | Built in | Stands for users' download |
|---|---|---|---|
| Android arm64-v8a libsimplex.so | `linux-apps`, "Build Android core" or "Download Android core", then "Install Android core" | every run of linux-apps except a push: `android: github.event_name != 'push'` (build.yml:1427); linux-apps runs for a core change, kotlin, android and desktop-linux (build.yml:1415) | yes: Nix job `hydraJobs.x86_64-linux.aarch64-android:lib:simplex-chat` (scripts/ci/android/build-core.sh:14), the job of the release script (scripts/android/build-android.sh:108) |
| Android armeabi-v7a libsimplex.so | `android-armv7a`, "Build core library" or "Download core library", then "Install core library" | the android scope; a core change outside the reduced build (build.yml:1432) | yes: `hydraJobs.x86_64-linux.armv7a-android:lib:simplex-chat` |
| Desktop core, libsimplex.so with the GHC libraries beside it | `build-linux`, "Build library" (build.yml:487) | a core change on x86_64 | no for this budget: a dynamic build of every dependency library whole (scripts/desktop/build-lib-linux.sh:47) |
| iOS simulator core, static archives | `ios`, "Build core library" (ios.yml:258) | ios-sim; a core change outside the reduced build; a push | no: -O0 (scripts/ci/ios-sim/build-core.sh:44), unlinked `.a` files |
| Nix iOS cores | `ios`, "Build iOS core with Nix" (ios.yml:390) | ios-core scope on a push or a dispatch only (build.yml:88) | the release core, but absent from pull request runs, and unlinked: the framework size is set by the app's link with dead stripping |

The budget measures the two Android cores.
The app stores libsimplex.so uncompressed in the APK and does not extract it
(`compression.level` 0 by default, apps/multiplatform/build.gradle.kts:27; android/build.gradle.kts:35, :88),
so the library's file size is its share of the installed size.

## Measurement

- Measured: the file size of libsimplex.so in bytes, in each ABI, after the core is installed.
  The core package holds only libsimplex.so.
- Printed to the job summary, unbudgeted: the sizes of its sections (code, read-only data, dynamic symbol tables, relocations).
- Recorded: scripts/ci/android/core-size.json, master's sizes:

  ```json
  {
    "arm64-v8a": 77863896,
    "armeabi-v7a": 82824000
  }
  ```

  These are the sizes of sources `730a603…` (artifact names `android-core-730a603…`, `android-core-armeabi-v7a-730a603…`);
  the pull request commits the sizes its first run measures on current master.
- Rule: the step fails when the measured size differs from the recorded size by more than 512 KiB, up or down.
  Within 512 KiB it passes and reports the difference.

```mermaid
flowchart LR
  A["Install Android core"] --> B["Check core size:<br>size of libsimplex.so"]
  J["scripts/ci/android/core-size.json<br>of the tested commit"] --> B
  B -->|"|size − recorded| ≤ 512 KiB"| P["pass<br>summary: size, recorded, difference, sections"]
  B -->|"|size − recorded| > 512 KiB"| F["fail<br>summary: the JSON line to commit"]
  F --> E["the pull request commits the new size<br>reviewers see the change"]
  E --> B
```

### Run-to-run variation

Equal sources gave equal libraries in the runs of different branches, read through the GitHub API and unpacked:

| Artifact | Run | Branch | libsimplex.so bytes | sha256 |
|---|---|---|---|---|
| android-core-730a603… | 50625521418 | ep/release-docs-tighten | 77863896 | d472859ba6fce38e… |
| android-core-730a603… | 50519550725 | ep/merge-stable-2 | 77863896 | d472859ba6fce38e… |
| android-core-730a603… | 50554755522 | master-test-release | 77863896 | d472859ba6fce38e… |
| android-core-armeabi-v7a-730a603… | 50519550725 | ep/merge-stable-2 | 82824000 | d36bfa88d289577c… |
| android-core-armeabi-v7a-730a603… | 50554755522 | master-test-release | 82824000 | d36bfa88d289577c… |

Only the gzip packages differ, by up to 687 bytes.
The check compares sizes, not hashes, and needs no noise margin:
512 KiB is the growth a pull request adds without a change of the recorded sizes,
0.7% of the arm64 core, half the size of the profile word lists.
Growths below it add up against the recorded size, so their sum is never above 512 KiB unseen.

## Where it runs

| Job | Step after | Runs in |
|---|---|---|
| `linux-apps` | "Install Android core" | draft and ready pull requests, the merge queue, dispatches |
| `android-armv7a` | "Install core library" | ready pull requests and the merge queue for a core change; any run for the android scope |

- Step "Check core size": `python3 scripts/ci/android/check-core-size.py <libs dir>/libsimplex.so <abi> scripts/ci/android/core-size.json`.
- It reads the ELF header and the section table; cost: seconds, measured in the first run.
- Jobs and runners added: none.
- The merge queue builds the merged commit (run 50479355407, `gh-readonly-queue/master/pr-8616-…`),
  so two pull requests whose growths pass alone and exceed 512 KiB together fail in the queue.

## Accepting a deliberate growth

The pull request changes scripts/ci/android/core-size.json to the sizes its run printed.
CODEOWNERS requests the code owners' review of every file (.github/CODEOWNERS:1), this one included.
A shrink beyond 512 KiB is recorded the same way.

## Changes

| File | Change |
|---|---|
| scripts/ci/android/check-core-size.py | new: the size, the sections and the comparison; exit 1 on a difference above 512 KiB |
| scripts/ci/android/core-size.json | new: the recorded sizes |
| .github/workflows/linux-apps.yml | step "Check core size" after "Install Android core", `if: steps.android-core.outcome == 'success'` |
| .github/workflows/android-armv7a.yml | step "Check core size" after "Install core library" |
| scripts/ci/packages_release.py | `SCOPE_CHANGES["ci-scripts"]`: scripts/ci/android/check-core-size.py |
| scripts/ci/test_packages_release.py | `CoreSizeTest`: growth and shrink within and beyond 512 KiB, a missing ABI, sections of a 32-bit and a 64-bit ELF file |
| scripts/ci/README.md | app workflows: the step in the job table; a paragraph "Core size" on the rule and the update |
| docs/contributing/TESTS.md | "Tests for a change": a row "Change that grows or shrinks the Android core by more than 512 KiB → scripts/ci/android/core-size.json" |

The scripts in scripts/ci/android are in the android scope (packages_release.py:90),
so a change of the check or the recorded sizes runs both Android jobs.

## Alternatives

| Option | Cost |
|---|---|
| Master's last size read from master's runs | master pushes build no Android core (build.yml:1427); merge queue artifacts are reused only by their own branch (scripts/ci/desktop-linux/earlier-run.sh:15) |
| Exact recorded size, no window | every core pull request edits the same two lines and conflicts with every other |
| Percentage window | the same check in less readable numbers |
| APK size | includes Kotlin code and resources, which R8 and assets change |
| Desktop core | dependency libraries whole, not what mobile users install |
| iOS simulator core | -O0 and unlinked |
| Nix iOS core in pull requests | a macOS runner and up to 300 min per run (ios.yml:393) |
| A new job | a runner per pull request for seconds of work |

## Questions

Q1. Does a size difference beyond 512 KiB fail the job or only report?
- Premises: the user's decision of 20 Dec: a pull request that grows the core is seen before it merges.
  `all-ok`, the check for branch protection to require, passes only when every other job passed or was skipped
  (scripts/ci/README.md, "Reduced build").
- Fail: the pull request cannot merge until it commits the new size; a reviewer sees the growth in the diff. Cost: one line edited per such pull request.
- Report: a notice in the job summary and the run's annotations; a growth merges unless someone opens them.
- Recommendation: fail.

Q2. Do the Android cores stand for the iOS framework in pull request runs?
- Premises: the iOS framework is linked from the Nix iOS core with dead stripping at the app's build; pull request runs do not build it.
  Both cores are built from the same Haskell sources.
- Yes: the budget covers the shared code; an iOS-only growth, such as iOS C flags, is seen after the merge.
- No: the iOS core and the app's link are added to a macOS job, with a runner and hours per core change.
- Recommendation: yes.
