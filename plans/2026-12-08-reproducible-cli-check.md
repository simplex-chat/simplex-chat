# Release CLI and library built twice in CI

## Problem

A change of Dockerfile.build, cabal.project, build.yml, GHC or a dependency can make the Linux CLI and desktop packages differ between machines again, as GHC 9.14.1 did before the preload of Dockerfile.build. Each CI run builds them once, so a difference shows only when a release is reproduced on another machine.

With GHC 9.14.2 and without the preload, the CLI and its deb are identical across directory orders, while libsimplex.so and 60–66 of the 148 libraries of cabal's store in the desktop packages differ, so a check of the CLI alone does not detect a missing preload.

## Decisions

- Job `release-cli` of build.yml builds the CLI, its deb and the library of the desktop packages for Ubuntu 22.04 x86-64 twice, each on its own runner, with the steps of a tag: the Docker image without cache, no cabal caches, the GHC options of a push. The deb's version is taken from simplex-chat.cabal in place of the tag's name. The library is built by `SKIP_VLC=1 scripts/desktop/build-lib-linux.sh` after the CLI, as make-deb-linux.sh builds it on a tag: libsimplex.so and the libraries that the script copies beside it.
  - `first`: on the runner's disk, as a release.
  - `again`: Docker's storage, the cabal directory and the project on ext4 with the directory hash seed 5e1f0c2a-7d3b-4f6e-9a81-2c4b6d8e0f13.
- The steps "Start container", "Prepare cabal.project.local" and "Build CLI" run the commands of build-linux, through YAML anchors.
- Job `reproducible` compares the two builds and fails when the CLI, its deb or one of these libraries differs.
- The desktop packages themselves are left out: Gradle and the repacking of the deb add 7–15 minutes and downloads from Maven Central to each build.
- Both jobs run:
  - on a push of master, master-914 or stable in simplex-chat/simplex-chat, and of a tag;
  - in the merge queue, when the core is built;
  - on a pull request ready for review that changes Dockerfile.build, cabal.project, build.yml, scripts/desktop/build-cli-deb.sh or scripts/desktop/build-lib-linux.sh (`BUILD_CHANGES["reproducible"]` of packages_release.py);
  - on a manual run with the input `reproduce`.
- Other changes, simplex-chat.cabal included, are checked in the merge queue when the core is built, or at the push of the branch they are merged into.
- On a push of master-914, maybe-release prints no `haskell`, and build-linux-push requires it: only these jobs build the core.
- all-ok needs both jobs.

```mermaid
flowchart LR
  E["push of master, master-914 or stable<br>tag, merge queue building the core<br>ready pull request changing the build files<br>manual run with reproduce"] --> M["maybe-release<br>reproducible: changed files"]
  M --> F["release-cli, first<br>runner's disk"]
  M --> A["release-cli, again<br>ext4, hash seed 5e1f0c2a"]
  F --> R["reproducible<br>sha256 of the CLI, its deb and the libraries"]
  A --> R
  R --> OK["all-ok"]
```

## Tests

- test_packages_release.py: the changed files that select the check.
- A manual run with `reproduce` on this branch: the job `reproducible` passes.
- The same on this branch without the preload of Dockerfile.build: the job `reproducible` fails.
- The same on this branch with the GHC 9.14.2 changes of #8473 (GHC_VER, Dockerfile.build, cabal.project, build-lib-linux.sh): with the preload, `reproducible` passes; without it, `reproducible` fails on the libraries.
- The reduced build of this branch.
