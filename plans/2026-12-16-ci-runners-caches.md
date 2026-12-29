# CI: one runner per platform, faster tests, every build and download cached

## Problem

A ready pull request's CI took 243 min and 992 runner-minutes (run 49623346728, #8446).
macOS jobs waited up to 113 min for runners; every build cache missed;
Maven Central refused Gradle downloads (429) in four pull requests on 15 Dec.

## Decisions

- One runner per platform; a parallel runner only when it saves much time. macOS: one runner.
- PostgreSQL tests: their own runner, within 50 min.
- A full pull request run: at most 50 min from runner start, 65 tolerable; 20 the goal.
- Slow tests are made faster, not split over runners.
- Every component is built once; every download is cached in GitHub's Actions cache, with a stale fallback.
- Cache use is planned so that no needed entry is evicted; its size is not saved.
- A pull request runs at most one macOS job.
  The macOS core tests, macOS Intel, the Nix iOS cores and Ubuntu 22.04 run after the merge.
- Android armv7a: in a draft for the android scope; ready for review, also for every core change.
- SQLite tests: 8 at once.
- One run per pull request: a newer push cancels the older run.
  A closed pull request's runs are cancelled and its caches deleted.
- Each runner is one job of steps: the deciding job, Linux core, PostgreSQL, Linux apps, Android armv7a, macOS, Windows.
  The desktop core library is built once, by Linux core.

## Changes

| Area | Change | Files |
|---|---|---|
| PostgreSQL tests | each client's database is a copy of a migrated template database, in place of its own schemas migrated per client | tests/ChatClient.hs, tests/Test.hs |
| Build image | the GHC, cabal and ghcup arguments follow the apt steps, so a GHC change keeps the apt layers | Dockerfile.build |
| Android cores | the Nix store of each core's build kept in the Actions cache as a binary cache, keyed by the Nix files and cabal.project, with an older entry as fallback; the core builds use it as a substituter; a workflow on master saves it when those files change and weekly | linux-apps.yml, android-armv7a.yml, nix-cache.yml, scripts/ci/android/build-core.sh |
| Gradle | the downloaded dependencies and the wrapper (~/.gradle/caches/modules-2, ~/.gradle/wrapper) restored in each Gradle job, keyed by the job (apps, android) and the Gradle files' hash, with any older Gradle entry as fallback; saved when the key missed | linux-apps.yml, android-armv7a.yml |
| iOS previews | rendered in the macOS job with the stub libraries, on two simulators in parallel, after the unit tests from the same build; the core's responses recorded by a core test in tests/fixtures/api/previews.json; ios-sim no longer runs for the ios scope or a core change | build.yml, ios-sim.yml, scripts/ci/ios-sim/snapshots.sh, scripts/ci/ios-stub-libs.sh, SnapshotTests.swift, RecordedCore.swift, tests/MobileTests.hs |
| Ready pull requests | build-linux-full (24.04) in place of build-linux (22.04), with its library, package and scope tests; on a push to master or stable, build-linux-full also builds the library and saves its build directory, from which a ready pull request's library build starts; build-macos only on pushes, without its pull request steps and -O0 caches; the Nix iOS cores on dispatches and on the pushes to master or stable that change them | build.yml |
| Android armv7a | the armv7a job also for a core change in a ready pull request and in the merge queue | build.yml |
| SQLite tests | `--jobs=8` in build-linux and build-linux-full | build.yml |
| Closed and superseded pull requests | one concurrency group for a pull request's runs; pr-cleanup cancels a closed pull request's runs and deletes its caches, with `actions: write` and no checkout | build.yml, pr-cleanup.yml, test_packages_release.py |
| One job per runner | maybe-release takes the outputs of the former job `variables`; Linux core loses the Kotlin steps and saves the desktop core library in the Actions cache under its sources' hash whenever it builds the library; Linux apps (linux-apps.yml): the Kotlin tests and snapshots, the desktop core from that cache, waiting for it when Linux core of the run builds it, the desktop app, its OpenGL check and smoke test, the Android arm64 core, app and emulator smoke test, and on request the released apps, the backend and the Claude sessions; Android armv7a (android-armv7a.yml); macOS (ios.yml): the stub libraries' steps, the simulator core, app and smoke test, the Nix iOS cores, and on request the backend and the Claude sessions; android-emu, desktop-linux and ios-sim run these jobs by hand | build.yml, linux-apps.yml, android-armv7a.yml, ios.yml, android-emu.yml, desktop-linux.yml, ios-sim.yml, packages_release.py |

```mermaid
flowchart LR
  T["template database<br>migrated once per run"] -->|"CREATE DATABASE … TEMPLATE"| C1["client database"]
  T --> C2["client database"]
  I["build image: apt layers"] --> G["GHC layer"] --> B["build"]
  M["push to master"] -->|"save"| K["Actions cache: Gradle, cabal store, image"]
  K -->|"restore, older entry on a miss"| P["pull request jobs"]
  R["core test: /previews recorded for the apps/"] -->|"tests/fixtures/api/previews.json"| S["macOS job: previews on 2 simulators, no core"]
  LC["Linux core: library"] -->|"desktop core in the Actions cache"| LA["Linux apps: Kotlin, desktop, Android arm64"]
  D["draft push"] --> DJ["22.04; armv7a for the android scope"]
  PR["ready pull request push"] -->|"cancels the older run"| PJ["24.04, PostgreSQL, Windows, one macOS job; armv7a for a core change"]
  MS["push to master or stable"] --> MJ["also 22.04, macOS core tests, Intel, Nix iOS cores"]
  C["pull request closed"] -->|"pr-cleanup"| CJ["runs cancelled, caches deleted"]
```

## Tests

- PostgreSQL suite on a fork runner: time against 40.6–66.4 min today, examples and failures unchanged.
- Build image built twice with different GHC arguments: the apt layers cached in the second build.
- SQLite suite with `--jobs=8` in a dispatch on 22.04: time, examples and failures.
- pr-cleanup on a closed fork pull request: its runs cancelled, its caches deleted.
- Fork runs of build.yml, android-emu, desktop-linux and ios-sim: one job per runner, the time of each.
