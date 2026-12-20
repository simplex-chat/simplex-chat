# Core size budget in CI

## Problem

The chat core is most of the apps' size.
A pull request that grows it is not seen before it merges, so the core grew close to iOS's 200 MB limit,
and the Android app's install size made people remove it.

## What CI builds that holds the core

| Artifact | Job, step | Built in | Stands for users' download |
|---|---|---|---|
| Android arm64-v8a libsimplex.so | `linux-apps`, "Build Android core" or "Download Android core" | every run of linux-apps except a push: `android: github.event_name != 'push'` (build.yml:1427); linux-apps runs for a core change, kotlin, android and desktop-linux (build.yml:1415) | yes: Nix job `hydraJobs.x86_64-linux.aarch64-android:lib:simplex-chat` (scripts/ci/android/build-core.sh:14), the job of the release script (scripts/android/build-android.sh:108) |
| the same library | `nix-cache`, "Build core library" (nix-cache.yml:49) | a push to master that changes flake.nix, flake.lock, cabal.project or scripts/nix, and the weekly schedule, when the Nix store of that key is not yet cached (nix-cache.yml:7-15, :50) | yes, the same job |
| Android armeabi-v7a libsimplex.so | `android-armv7a`, "Build core library" or "Download core library" | the android scope; a core change outside the reduced build (build.yml:1432) | yes: `hydraJobs.x86_64-linux.armv7a-android:lib:simplex-chat` |
| Desktop core, libsimplex.so with the GHC libraries beside it | `build-linux`, "Build library" (build.yml:487) | a core change on x86_64 | no for this budget: a dynamic build that copies every GHC library it loads (scripts/desktop/build-lib-linux.sh:47) |
| iOS simulator core, static archives | `ios`, "Build core library" (ios.yml:258) | ios-sim; a core change outside the reduced build; a push | no: -O0 (scripts/ci/ios-sim/build-core.sh:44), unlinked `.a` files |
| Nix iOS cores | `ios`, "Build iOS core with Nix" (ios.yml:390) | ios-core scope on a push or a dispatch only (build.yml:88) | the release core, but absent from pull request runs, and unlinked: the framework size is set by the app's link with dead stripping |

The budget measures the arm64 core and reports the armeabi-v7a core.

## Measurement

- Size: libsimplex.so uncompressed, in bytes. The release APK extracts the library on install
  (scripts/android/build-android.sh:101-102 set `extract_native_libs` and `jniLibs.useLegacyPackaging` to true),
  so this size is the library's share of the installed size.
- Download size, reported: the library deflated at level 5, as the release repacks the APK (build-android.sh:139).
- Sections, reported: code, read-only data, dynamic symbol tables, relocations.
- The core package holds only libsimplex.so (five artifacts unpacked, listed below).

## Baseline: the measured core of the base's sources

- Sources id of a commit: the sha256 of the git object ids of the paths that name the Android core artifact
  (linux-apps.yml:113): src, cabal.project, simplex-chat.cabal, PRIVACY.md, flake.nix, flake.lock, scripts/nix,
  scripts/ci/android/build-core.sh; `git rev-parse <commit>:<path>` for each.
- A push to master or stable whose sources id has no measurement measures the arm64 core
  and saves it as the Actions cache `core-size-arm64-v8a-<sources id>`, path `~/core-size.json` in every workflow.
- A pull request or merge queue run looks up the sources id of its base, HEAD^1.
  Caches of master are readable by runs of every branch, caches of stable by runs of stable's pull requests.
- An exact key is the whole proof that the baseline is the base's core:
  a missed, cancelled or later measurement, a rerun, a feature branch and a sources change still being measured
  all give a lookup miss, and the run reports.

| Push | Measured by | Added runner time |
|---|---|---|
| sources id unmeasured, the Nix store of its exact key cached | `linux-apps`, which already runs on a push for Kotlin (build.yml:138, :1415): "Look up core size", the Android core steps, "Record core size" | about 14 min: "Restore Nix store from cache" 1.6 min, "Build Android core" 11.4 min (job 156212929922) |
| sources id unmeasured, the Nix store of its exact key not cached | `nix-cache`, building that key on the push or the schedule (nix-cache.yml:49-57): "Record core size" after the build | seconds |
| sources id measured | none | seconds of the lookup |

- From 6 to 20 Dec master received 17 commits that change the core; 10 left the Nix files and cabal.project unchanged.
  That is about 5 builds a week, about 70 min of an ubuntu-24.04 runner a week, with no job added.
- linux-apps on a push restores the Nix store by its exact key only, without restore-keys,
  so a miss downloads nothing.
- A push whose sources id stays unmeasured, such as a source push during a nix-cache build,
  is measured as part of a later push to the same branch, whose sources include it.

## Accepted size

scripts/ci/core-size.json holds the arm64 size that a pull request accepts:

```json
{
  "arm64-v8a": 77863896
}
```

The value is that of sources `730a603…`; the pull request commits the size its first run measures on master.
The file counts only in the run of the pull request that changes it,
so a wrong value has no effect on later runs.
The file is outside every scope of packages_release.py, so its change runs no job of its own.

## Rule

```
base = core-size-arm64-v8a-<sources id of HEAD^1>
if scripts/ci/core-size.json at HEAD != at HEAD^1:
  limit = core-size.json at HEAD + 512 KiB
elif base is cached:
  limit = base.size + 512 KiB
else:
  report
event pull_request, merge_group: fail when size > limit
other events: report
```

- HEAD^1 is the base: the merge commit's first parent in a pull request run, the previous queue commit in the merge queue.
- A decrease passes; the base's next measurement lowers the baseline.
- After a core change reaches master, pull request runs report only until its measurement is saved:
  - a source change: about 31 min, the 17 min of linux-apps on a push (run 50533103389) and the 14 min build;
  - a change of flake.nix, flake.lock, cabal.project or scripts/nix: the nix-cache run, 37 min to 2 h (runs 50465963764, 50507805993, 50407612736);
  - a push left unmeasured: until the next push to the branch is measured.
- A push to master or stable reports the difference from its first parent's measurement, when cached,
  with a warning annotation above 512 KiB, as a direct push bypasses review.
- 512 KiB is the growth a pull request adds without a change of the accepted size:
  0.7% of the arm64 core, half the size of the profile word lists.

```mermaid
sequenceDiagram
  participant M as push to master
  participant N as nix-cache
  participant L as linux-apps
  participant C as Actions cache
  participant P as pull request run
  M->>L: look up core-size-arm64-v8a-<sources id>
  L->>C: miss, Nix store cached: build, record
  M->>N: Nix files changed: build core of the key
  N->>C: core-size-arm64-v8a-<sources id>
  P->>C: look up core-size-arm64-v8a-<sources id of HEAD^1>
  P->>P: hit: size vs limit, fail above it
  P-->>P: miss: report only
```

## Run-to-run variation

Equal sources gave equal libraries in runs of different branches, read through the GitHub API and unpacked:

| Artifact | Run | Branch | libsimplex.so bytes | sha256 |
|---|---|---|---|---|
| android-core-730a603… | 50625521418 | ep/release-docs-tighten | 77863896 | d472859ba6fce38e… |
| android-core-730a603… | 50519550725 | ep/merge-stable-2 | 77863896 | d472859ba6fce38e… |
| android-core-730a603… | 50554755522 | master-test-release | 77863896 | d472859ba6fce38e… |
| android-core-armeabi-v7a-730a603… | 50519550725 | ep/merge-stable-2 | 82824000 | d36bfa88d289577c… |
| android-core-armeabi-v7a-730a603… | 50554755522 | master-test-release | 82824000 | d36bfa88d289577c… |

These builds compiled the simplex-chat package and took its dependencies from one restored Nix store:
job 156212929922 built `simplex-chat-lib-simplex-chat-aarch64-unknown-linux-android-7.2.0.0.drv`
and copied 499 paths from `file:///home/runner/nix-cache`, restored from `nix-android-aarch64-aae9974c…` (4100783986 B).
A rebuild of the dependencies can differ: on 30 Nov builds of the whole chain gave different libraries
(runs 46321443590, 46279026887, 46354721905).
The 512 KiB window absorbs such a difference.

## Where it runs

| Workflow, job | Step | Events | arm64 | armv7a |
|---|---|---|---|---|
| build.yml, `linux-apps` | "Check core size", after "Install Android core" | pull_request, merge_group | fail above the limit | — |
| build.yml, `linux-apps` | "Check core size" | workflow_dispatch | report | — |
| build.yml, `linux-apps` | "Look up core size", then "Record core size" | push to master or stable | record, report | — |
| nix-cache.yml, `android`, aarch64 | "Record core size", after "Build core library" | push, schedule | record, report | — |
| build.yml, `android-armv7a` | "Report core size", the last step | all | — | report |
| android-emu.yml, through linux-apps and android-armv7a | as above | workflow_dispatch | report | report |

- linux-apps: `if: ${{ !cancelled() && steps.android-core.outcome == 'success' }}`, as every later step of the job (linux-apps.yml:151, :208).
- android-armv7a: the last step, `if: ${{ !cancelled() && steps.install-core.outcome == 'success' }}`, with `id: install-core` added to "Install core library" (android-armv7a.yml:80),
  so the report never skips the app build and the smoke test.
- The script reads the core package (`~/core/android-core-<abi>.tar.gz`), not the installed directory,
  so "Record core size" on a push needs no app build.
- armv7a is reported only: it runs in a draft only for the android scope (build.yml:1432),
  so a failure there would come after the arm64 update, in a second push.
- In the merge queue, only the first entry behind master's measured head is checked;
  an entry behind another core-changing entry has an unpushed base, whose sources id is unmeasured, so it reports.
- On a push, "Look up core size", the Android core steps, "Record core size" and "Save core size" run under
  `${{ !cancelled() && inputs.record-core-size && … }}`, so a failed Kotlin step does not skip them.
- nix-cache's concurrency group cancels a running build for a newer push or the schedule (nix-cache.yml:22-23);
  the newer run builds the same or a later key and records it.
- Cost in pull request and queue runs: seconds per job.
- Jobs and runners added: none.

## Accepting a deliberate growth

The pull request changes scripts/ci/core-size.json to the size its run printed; reviewers see it in the diff,
and git history keeps each accepted growth.
CODEOWNERS covers every file (.github/CODEOWNERS:1).
The commit is a push, which reruns the pull request's jobs.

## Changes

| File | Change |
|---|---|
| scripts/ci/android/check-core-size.py | new: sources id, size, deflate size, sections, the rule; modes `check`, `record`, `report` |
| scripts/ci/core-size.json | new: the accepted arm64 size |
| .github/workflows/build.yml | linux-apps: input `record-core-size: ${{ github.event_name == 'push' }}` |
| .github/workflows/linux-apps.yml | input `record-core-size`; on a push: "Look up core size" (exact key, `lookup-only`), then on a miss the Android core steps, the Nix store restored by its exact key (`id` added to "Restore Nix store from cache", linux-apps.yml:172) and built only on a hit, "Record core size", "Save core size"; in other runs: "Restore base core size", "Check core size" |
| .github/workflows/nix-cache.yml | aarch64: "Record core size" and "Save core size" after "Build core library" |
| .github/workflows/android-armv7a.yml | `id: install-core`; last step "Report core size" |
| scripts/ci/packages_release.py | `SCOPE_CHANGES["ci-scripts"]`: scripts/ci/android/check-core-size.py |
| scripts/ci/test_packages_release.py | `CoreSizeTest`: the rule's branches, growth within and beyond 512 KiB, a decrease, a missing base, the sources id of a commit, the script's path list equal to the globs of the artifact name (linux-apps.yml:113), sections of a 32-bit and a 64-bit ELF file; ChangesTest: scripts/ci/core-size.json builds nothing |
| scripts/ci/README.md | app workflows: the steps in the job table and the push row; a paragraph "Core size" on the baseline, the rule and the update |
| docs/contributing/TESTS.md | "Tests for a change": a row "Change that grows the Android core by more than 512 KiB over its base → scripts/ci/core-size.json" |

scripts/ci/android/check-core-size.py is in the android scope (packages_release.py:90),
so its change runs both Android jobs.

## Alternatives

| Option | Cost |
|---|---|
| Committed size alone as the baseline | master receives core changes no pull request run measured: direct pushes (d57f346560, 8 Dec, without a pull request into master), admin merges past a failed check (PR 8616, merged 19 Dec after queue run 50479355407 failed); the drift fails the next pull request, also a Kotlin-only one |
| Newest measurement of the base branch, keyed by commit | needs an ancestor check and a check of the sources changed since, per branch |
| Master's core artifact as the baseline | artifacts are reused only by their own branch (scripts/ci/desktop-linux/earlier-run.sh:15) |
| The base's core built in each pull request run | about 14 min more per core pull request run, more than the master builds |
| linux-apps measures every core push, Nix changes included | builds the dependencies again beside nix-cache: runs 50507805993 44 min, 50465963764 37 min, 50407612736 2 h |
| Fail on armv7a too | a second update push in a draft core pull request |
| Exact accepted size, no window | every core pull request edits the same line and conflicts with every other |
| APK size | includes Kotlin code and resources, which R8 and assets change |
| Nix iOS core in pull requests | a macOS runner and up to 300 min per run (ios.yml:393) |
| A new job | a runner per run for seconds of work |

## Questions

Q1. Does an arm64 growth of more than 512 KiB over the base's measured core, without an accepted size, fail the pull request's run or only report?
- Premises: the user's decision of 20 Dec: a pull request that grows the core is seen before it merges, against master's size.
  A run fails only when its base's sources were measured; otherwise it reports, so a pull request never pays for another change's growth.
  `all-ok` is required for non-admins only (`enforcement_level: non_admins` of master's protection).
- Fail: the pull request cannot merge without an admin's bypass until it commits the accepted size.
  Each accepted growth costs one commit and a rerun of the pull request's jobs; reviewers see the value in the diff.
  After a core change on master, runs only report: about 31 min after a source change,
  37 min to 2 h after a Nix change, and until the next measured push after a push left unmeasured.
- Report: a warning annotation and the job summary; the growth merges unless someone opens them.
- Recommendation: fail.

Q2. Do the Android cores stand for the iOS framework in pull request runs?
- Premises: both are built from the same Haskell sources; the iOS core differs by the `swift` flags
  (flake.nix:523-524, simplex-chat.cabal:428-429), the GHC patch for dead stripping and the app's link.
  No CI step measures the iOS core or framework, also after the merge.
- Yes: an iOS-only growth is seen at the next release build, by hand.
- No: the Nix iOS core and the app's link are added to the macOS job for core changes, with a macOS runner for hours.
- Recommendation: yes.
