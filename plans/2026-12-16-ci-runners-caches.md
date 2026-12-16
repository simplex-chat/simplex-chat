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

## Changes

| Area | Change | Files |
|---|---|---|
| PostgreSQL tests | each client's database is a copy of a migrated template database, in place of its own schemas migrated per client | tests/ChatClient.hs, tests/Test.hs |
| iOS snapshots | each render waits until the window stops changing (0.15 s unchanged, at most 0.6 s), in place of fixed 0.6 s waits | apps/ios/SimpleX Snapshots/SnapshotTests.swift |
| Build image | the GHC, cabal and ghcup arguments follow the apt steps, so a GHC change keeps the apt layers | Dockerfile.build |
| Gradle | the downloaded dependencies and the wrapper (~/.gradle/caches/modules-2, ~/.gradle/wrapper) restored in each Gradle job, keyed by the job kind (kotlin, desktop, android) and the Gradle files' hash, with any older Gradle entry as fallback; saved when the key missed; build-linux mounts ~/.gradle into its container | build.yml, android-emu.yml, desktop-linux.yml |

```mermaid
flowchart LR
  T["template database<br>migrated once per run"] -->|"CREATE DATABASE … TEMPLATE"| C1["client database"]
  T --> C2["client database"]
  I["build image: apt layers"] --> G["GHC layer"] --> B["build"]
  M["push to master"] -->|"save"| K["Actions cache: Gradle, cabal store, image"]
  K -->|"restore, older entry on a miss"| P["pull request jobs"]
```

## Tests

- PostgreSQL suite on a fork runner: time against 40.6–66.4 min today, examples and failures unchanged.
- iOS simulator smoke test on a fork runner: preview time against 922 s for the first size today, renders equal to the references.
- Build image built twice with different GHC arguments: the apt layers cached in the second build.
