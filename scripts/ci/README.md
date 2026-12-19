# CI on GitHub's runners

`build.yml` tests the apps in three jobs, one runner each ([app workflows](#app-workflows)):
Linux apps (`linux-apps.yml`: Kotlin, desktop and Android arm64), Android armv7a (`android-armv7a.yml`)
and macOS (`ios.yml`).
The workflows `ios-sim`, `desktop-linux` and `android-emu` run the same jobs by hand, on any branch:
a scripted smoke test and, on request, Claude following a test plan, with a test backend.
Details: [iOS](ios-sim/README.md), [desktop](desktop-linux/README.md), [Android](android/README.md).

## Reduced build

GitHub runs the reduced build on a dispatch, on each push to a draft pull request
and on a push to master or stable in a fork; once a pull request is ready for review, the full matrix.
The step "Linux matrix" of maybe-release chooses the environments of build-linux:

| Run | build-linux | Also |
|---|---|---|
| reduced build | ubuntu-22.04 x86_64 | |
| ready pull request, merge queue | ubuntu-24.04 x86_64 | for a core change: the simulator core in the macOS job, armv7a |
| push to master or stable in simplex-chat/simplex-chat | ubuntu-22.04 and 24.04, x86_64 and aarch64 | build-macos, the simulator core, the Nix iOS cores for ios-core |

On a push to master or stable in a fork, the release steps and tests are skipped; build-linux saves the -O0 build caches, and on master the Docker image cache, that the fork's dispatches restore.

On a draft pull request, the tests are selected by a fenced block with the info string `ci-tests` in the description, one hspec match pattern per line; the block is read at each push. `/` runs the whole suite; without a block, the reduced build runs no tests.

GitHub runs `build.yml` on every pull request: the jobs of its changed scopes run, and the others are skipped. In the merge queue of any branch, GitHub runs `build.yml` on the queue's commit (`merge_group`) as on a pull request ready for review, with the scopes of its changes over the commit before it in the queue. A queue run keys its build caches by the full ref of its target branch, such as `refs/heads/master`, and restores the newest cache of its toolchain through the fallback key.

The last job, `all-ok`, runs in every run, as GitHub counts a skipped job as passed.
It passes only when every other job passed or was skipped,
and names the others, such as `abandoned` jobs that no runner took.
It is the one check for branch protection to require;
`test_all_ok_needs_every_other_job_of_build_yml` checks that its `needs` lists every other job.

A newer push to a pull request cancels its older run.
When a pull request is closed, `pr-cleanup` cancels its runs, those of its merge queue included,
and deletes their caches.
It runs on `pull_request_target` with `actions: write` and checks out no code;
`test_pull_request_target_workflows_run_no_code_or_text_of_the_pull_request` checks such workflows.

### Dispatch

```sh
curl -fsS -X POST \
  -H "Authorization: Bearer $GH_TOKEN" \
  -H "Accept: application/vnd.github+json" \
  https://api.github.com/repos/<owner>/simplex-chat/actions/workflows/build.yml/dispatches \
  -d '{"ref": "<branch>", "inputs": {"tests": "/SimpleX chat client/group tests/\n/Message batching/"}}'
```

Endpoint: https://docs.github.com/en/rest/actions/workflows#create-a-workflow-dispatch-event. Inputs:

| Input | Default | Value |
|---|---|---|
| `tests` | empty | hspec match patterns, one per line (`\n` in JSON); `/` runs the whole suite, and an empty value builds without tests |
| `base` | `master` | the branch that the changes are compared with:<br>`stable` for a branch cut from stable<br>the parent branch for a stacked branch |

A newer dispatch on the same branch cancels the unfinished jobs of the older one.

Results:
- Run and jobs: `GET /repos/<owner>/simplex-chat/actions/runs?head_sha=<commit>&event=workflow_dispatch` returns the run id; `GET /repos/<owner>/simplex-chat/actions/runs/<run id>/jobs` returns each step with its start, end and conclusion.
- Job log: `GET /repos/<owner>/simplex-chat/actions/jobs/<job id>/logs` returns a redirect to a text file, valid for 1 minute (https://docs.github.com/en/rest/actions/workflow-jobs#download-job-logs-for-a-workflow-run). The test summary is printed as "Finished in N seconds" and "N examples, N failures".
- Generated files: `GET /repos/<owner>/simplex-chat/actions/runs/<run id>/artifacts` lists an artifact `generated-files-<job>` for each job in which a test changed a tracked file or wrote a new file in tests/fixtures (step "Check generated files"). It holds generated-files.patch, which `git apply` applies to the tested commit.

### Scopes

The reduced build runs build-linux for every scope except ios and ios-core, test-postgres for core,
and the macOS job for ios, ios-sim and, on a dispatch, ios-core.
Both builds run Linux apps for kotlin, android, desktop-linux and a core change (`CORE_SOURCES` of packages_release.py),
and armv7a for android.

#### core

- Globs: `BUILD_CHANGES["haskell"]` in packages_release.py.
- CI, in build-linux:
  - Docker image (step "Build and cache Docker image"), from the image cache that a push to master saved in the current week or the week before;
  - caches (the steps "Restore ... from cache");
  - `cabal build -j --enable-tests --ghc-options=-O0` (step "Build CLI");
  - the store service web app, `npm ci` and `npm run build` in apps/simplex-store-service/web with Node.js 22, for the test "serves the built web app" (step "Build badge web app for tests");
  - simplex-chat-test with the selected tests (step "Run tests"), 8 at once (`--jobs=8`), each attempt limited to 35 minutes by `timeout`; an attempt that reaches the limit fails, and "Attempt <n> timed out." is printed;
  - step "Check generated files": it fails if a test changed a tracked file or wrote a new file in tests/fixtures, and uploads the change as artifact `generated-files-<job>`. The tests "verify and overwrite schema dump", "verify and overwrite query plans" and the "generate ..." tests of the API docs overwrite their files, so a stale file fails here even when the test passes on retry.
- App test fixtures: core tests write the core's responses and events that the app tests use to tests/fixtures/api (`/names tests/` to tests/fixtures/api/names; `/contact via address/`, `/should validate link type/` and `/reject contact and notify the sender/` to tests/fixtures/api/connect; `/updated item event has the previous item/`, `/should send updated item with mentions added and removed by edit/`, `/mark call invitation missed when the caller ends the call/`, `/update as new shows the item last and unread/`, `/silent update as new/` and `/live message recorded for the apps/` to tests/fixtures/api/updates; `/record upload/` and `/send and receive small standalone file with extra information/` to tests/fixtures/api/files; `/silent, high priority and raised messages recorded for the apps/` to tests/fixtures/api/priority; `/app fixtures:`, `/should prevent removed member with notice from re-joining/` and `/blocked pending member can't be accepted/` to tests/fixtures/api/bans; `/chain addresses in a received message/`, `/chain addresses in group messages are signed/` and `/should sign as-channel post with a chain address/` to tests/fixtures/api/chain-addresses; `/phone link/` to tests/fixtures/api/links; `/should refuse pending migrations without applying them via C API/` to tests/fixtures/api/migrations; `/start chat recorded for the apps/` to tests/fixtures/api/database); every recording is written, and the run fails after all tests when one differs from the committed file, listing each one; hspec reports that failure under the last test of the run, such as "verify and overwrite query plans"; the rewritten files are committed, and the kotlin and ios scopes run for them.
  - `/read more recorded for the apps/` writes to tests/fixtures/api and tests/fixtures/api/updates.
  - `/previews recorded for the apps/` writes tests/fixtures/api/previews.json, for the iOS previews.
- CI, in test-postgres, except on stable and v* tags: the steps of build-linux with the matrix parameter `postgres` and these job settings:
  - the Docker image and dependency cache of build-linux, and its own build directory cache `dist-postgres-<target>`;
  - simplex-chat-test built with `--constraint 'simplexmq +client_postgres' --constraint 'simplex-chat +client_postgres'` at -O0 (step "Build CLI");
  - PostgreSQL 17 in Docker, with trust authentication and `max_connections=3000`, and postgresql-client-17 for pg_dump;
  - the selected tests with `PGHOST=localhost`, each attempt limited to 90 minutes; `ALLOW_EMPTY=true` omits `--fail-on=empty`, so a selection of SQLite-only tests runs nothing here;
  - in the reduced build, for a change in `BUILD_CHANGES["store-service"]` of packages_release.py: the store service tests, `--fail-on=empty -m "Supporter badges" -m "SimpleX store service" -m "StoreService names"`, after the selected tests (step "Run store tests"); the full matrix runs them in the whole suite;
  - step "Check generated files", artifact `generated-files-ubuntu-22.04-ghc<version>-postgres`.
- Query plans: the test "verify and overwrite query plans" runs on Linux only. It explains the queries recorded in the run and the queries of the saved files (src/Simplex/Chat/Store/SQLite/Migrations/*_query_plans.txt), writes each query once, and fails when a file changed: a recorded query was missing, a plan changed, or a merge left two entries of one query. Saved queries that the run did not record are kept, except those whose plan became an error. Queries that run only on retries or other timing-dependent paths are added by the first run that records them.
- Local:
  ```sh
  cp scripts/cabal.project.local.linux cabal.project.local
  cabal build --enable-tests --ghc-options=-O0
  mkdir -p tests/tmp
  cabal test simplex-chat-test --ghc-options=-O0 --test-option=-m --test-option='/SimpleX chat client/group tests/'
  ```
  The selection runs as in CI with scripts/ci/run-tests.sh, which appends the patterns of `TESTS` to the test binary:
  ```sh
  TESTS='/SimpleX chat client/group tests/' scripts/ci/run-tests.sh "$(cabal list-bin simplex-chat-test --ghc-options=-O0)"
  ```
  `--ghc-options=-O0` matches the reduced build; the library and test-suite stanzas of simplex-chat.cabal set -O2. Test directories are created under tests/tmp (`tmpBracket` in tests/Test.hs).

  On PostgreSQL, with pg_dump 17 or newer on PATH:
  ```sh
  docker run -d -p 5432:5432 -e POSTGRES_HOST_AUTH_METHOD=trust postgres:17 -c max_connections=3000
  cabal build --enable-tests --ghc-options=-O0 --constraint 'simplexmq +client_postgres' --constraint 'simplex-chat +client_postgres' test:simplex-chat-test
  PGHOST=localhost ALLOW_EMPTY=true TESTS='/SimpleX chat client/group tests/' scripts/ci/run-tests.sh "$(cabal list-bin --enable-tests --ghc-options=-O0 --constraint 'simplexmq +client_postgres' --constraint 'simplex-chat +client_postgres' test:simplex-chat-test)"
  ```

#### kotlin

- Globs: `BUILD_CHANGES["kotlin"]` in packages_release.py.
- CI: the Linux apps job, steps "Build and test Kotlin apps", "Compare desktop snapshots"
  and "Shrink and obfuscate the Android app";
  a render that differs from its reference ([desktop snapshots](../../docs/contributing/TESTS.md#desktop-snapshots))
  fails the job, and the renders and diffs are uploaded as `desktop-snapshots`.
  On a push to master or stable, the job runs these steps alone.
- CI, R8: step "Shrink and obfuscate the Android app" runs R8 on the release builds of both flavors,
  as releases are built, and fails on an R8 error;
  when the job also builds the Android app, the step runs it on the google flavor only,
  as the app's release APK runs it on foss.
  On a `v*` tag, which runs no Linux apps job, build-linux runs a step of the same name,
  and its step "Upload Android mappings" adds R8's mapping of each flavor to the release:

  | Asset | Decodes |
  |---|---|
  | `simplex-android-foss-mapping.txt.gz` | the release's APKs and F-Droid's APKs, of both ABIs |
  | `simplex-android-google-mapping.txt.gz` | the app from Google Play; the bundle also contains it for Play Console |

  The mapping decodes a stack trace of its build: `retrace <mapping.txt> <trace>`,
  with retrace of the Android SDK's command-line tools.
- Local:
  ```sh
  cd apps/multiplatform
  ./gradlew --no-daemon --max-workers=1 -Psimplex.assets.dir=../../assets :common:desktopTest :desktop:compileKotlinJvm -x :desktop:cmakeBuildAndCopy :android:compileGoogleDebugKotlin :android:testFossDebugUnitTest
  ./gradlew --no-daemon --max-workers=1 -Dorg.gradle.jvmargs="-Xmx4096m -Dfile.encoding=UTF-8" -Psimplex.assets.dir=../../assets :android:minifyFossReleaseWithR8 :android:minifyGoogleReleaseWithR8
  ```
  JDK 17 and an Android SDK in ANDROID_HOME are required, and on Linux fontconfig's `fc-cache` for `FallbackFontTest`
  and, for the snapshots, the fonts of the step "Install tools" of the Linux apps job.

#### ios

- Globs:
  - apps/ios/**
  - tests/fixtures/api/**
  - scripts/ci/ios-stub-libs.sh
  - scripts/ci/ios-sim/snapshots.sh
- CI: the macOS job (`ios.yml`), with stub libraries in place of the core:
  the app and its test targets built (step "Build iOS app and tests"),
  SimpleX Unit Tests in a new simulator (step "Run iOS unit tests"),
  then `testPreviews` and `VoicePlaybackTests` on that simulator and its clone (step "Compare iOS snapshots"),
  with the core's responses from tests/fixtures/api/previews.json ([ios-sim README](ios-sim/README.md), "Snapshots").
  A render that differs from its reference fails the job; the renders and diffs are uploaded as `ios-snapshots`.
- Local, on macOS: `scripts/ci/ios-stub-libs.sh`, then the commands of these steps.

#### ios-core

- Globs: `BUILD_CHANGES["ios-core"]` in packages_release.py:
  the Nix files (flake.nix, flake.lock, scripts/nix/**), cabal.project and simplex-chat.cabal,
  which set the C code of the iOS core and its compiler flags.
- CI, in the macOS job, on a dispatch and on a push to master or stable that changes these files;
  that job has a concurrency group of its own commit, so a later push or dispatch does not cancel it;
  a pull request is tested by a [dispatch](#dispatch) on its branch:
  Nix 2.35.6 with the zw3rk Hydra's cache,
  then `aarch64-darwin-ios:lib:simplex-chat` of flake.nix, the iOS core that Hydra builds for releases
  (step "Build iOS core with Nix"),
  and `aarch64-darwin:lib:simplex-chat`, the same core with tagged JSON
  (step "Build iOS core with tagged JSON with Nix").
  Each build fails when its C compiler output has an instruction that the A7 lacks
  (`checkCpu` in flake.nix, scripts/nix/check-cpu.awk;
  code outside the check: [plan](../../plans/2026-12-14-ios-core-cpu.md#decisions)).
  The core with Swift JSON is uploaded as the artifact `ios-core-nix` (14 days),
  the package that scripts/ios/prepare.sh takes for a build on a device.
- Local, on an Apple-silicon Mac with Nix:
  ```sh
  nix build '.#hydraJobs.aarch64-darwin."aarch64-darwin-ios:lib:simplex-chat"' '.#hydraJobs.aarch64-darwin."aarch64-darwin:lib:simplex-chat"'
  ```

#### app workflows

- Globs: `BUILD_CHANGES["android"]`, `["desktop-linux"]` and `["ios-sim"]` in packages_release.py: each workflow file, the reusable workflow of its job and its scripts in scripts/ci, without their README; for android also `scripts/ci/desktop-linux/earlier-run.sh`, which the Android steps run, the Nix files (flake.nix, flake.lock, scripts/nix/**) and cabal.project, which change the Android core; for desktop-linux also cabal.project, which sets the build of the C code in the core's dependencies, such as the hidden symbols of zstd ([OpenGL](desktop-linux/README.md#opengl)).
- CI: build.yml runs each app job as a reusable workflow on one runner, with the inputs off;
  each reuses the cores and backends of earlier runs of the branch, also of a pull request from a fork.

  | Job | Runs for | Steps |
  |---|---|---|
  | `linux-apps` (ubuntu-24.04) | kotlin, android, desktop-linux, a core change (`CORE_SOURCES`) | Kotlin tests and desktop snapshots; the desktop app with its OpenGL check and smoke test; the Android arm64 core and app in the emulator; on a push to master or stable, Kotlin alone |
  | `android-armv7a` (ubuntu-24.04) | android; a core change in the full matrix | the 32-bit core and app on the API 30 emulator |
  | `ios` (macos-26) | ios, ios-sim; ios-core on a dispatch or a push; a core change in the full matrix; a push to master or stable | [ios](#ios) for ios; the simulator core, the app, its smoke test with images and the snapshot tests other than the previews, for ios-sim, a core change and a push; the Nix iOS cores for ios-core |

  The desktop core library comes from the cache that build-linux saves; for a core change, linux-apps waits for it.
  The simulator core is built at -O0 with the GHC, cabal store and build directory that a push to master or stable saves.
- Local: [Starting a run](#starting-a-run), on the pushed branch.

#### packages

- Globs:
  - packages/simplex-chat-nodejs/**
  - packages/simplex-chat-client/types/typescript/**
  - packages/simplex-chat-python/**
  - scripts/ci/package-tests.sh
- CI, in build-linux:
  - Node 22 and Python 3.12 (steps "Setup Node.js" and "Setup Python");
  - libsimplex, when `CORE_SOURCES` of packages_release.py also changed (step "Build library");
  - `package-tests.sh build linux-x86_64` and `package-tests.sh test` (step "Package tests (pull request)").
- With libsimplex built, SIMPLEX_LIBS_DIR is set to it for the nodejs tests; the python tests run with it unset (package-tests.sh). Without SIMPLEX_LIBS_DIR, the pinned release libraries are downloaded (packages/simplex-chat-nodejs/src/libs.ts).
- Local:
  ```sh
  scripts/ci/package-tests.sh build linux-x86_64
  scripts/ci/package-tests.sh test
  ```

#### vlc

- Globs: `BUILD_CHANGES["vlc"]` in packages_release.py: the VLC scripts of scripts/desktop, among them the plugin allowlist vlc-plugins.txt, scripts/ci/vlc-test.py, the test media tests/fixtures/vlc, the action .github/actions/vlc-test, and RecAndPlay.desktop.kt, whose `VLC_DEMUX` the test reads. The scripts of scripts/desktop, the media and the action are also in the core globs, and RecAndPlay.desktop.kt and the action in the kotlin globs.
- CI: step "Test VLC" of the build job of each environment, with the action .github/actions/vlc-test: the bundle made by prepare-vlc-linux.sh, prepare-vlc-mac.sh or prepare-vlc-windows.sh (in the MSYS2 of build-windows), then the commands of the matrix field `vlc_checks`, after the tests of the job:

  | Job | Environment | Commands |
  |---|---|---|
  | build-linux | ubuntu-22.04 x86_64 | `audio` |
  | build-linux | ubuntu-24.04 x86_64 | `check audio` |
  | build-linux | ubuntu-24.04 aarch64 | `check audio` |
  | build-macos | macos-latest aarch64<br>macos-15-intel x86_64 | `check` |
  | build-windows | windows-latest x86_64 | `check` |

  - `vlc-test.py check`: it fails on a plugin outside the allowlist and on other files in the plugins directory; it checks, with the bundled libVLC and the arguments of `vlcPreviewFactory`, that each test file and each call sound of the desktop app is parsed, that its video is shown in frame callbacks as the previews show it, upright for a rotated video, and that its audio is recorded into an AAC M4A file by the voice message chain of RecAndPlay.desktop.kt; it fails when a libVLC log message comes from a container module outside `VLC_DEMUX` or from a stream module other than these containers, filesystem, cache_read and skiptags;
  - `vlc-test.py audio`, on Linux, where the action starts PulseAudio: the plugin checks,
    then the voice message test file and the call sounds played with the arguments of `vlcFactory`,
    with decoded and played audio; the voice message test file is played again at rate 2,
    which ends within three quarters of the time at rate 1 and loads the `scaletempo` filter, which keeps the pitch.
  - build-linux runs for a change of the vlc scope alone, build-windows for a core change, build-macos on a push;
    a change of only vlc-test.py or RecAndPlay.desktop.kt reaches macOS and Windows
    at the next push to master or stable.
  - On Ubuntu 22.04 the avcodec plugin of the Linux bundle does not load: the bundled libpango-1.0.so.0 requires a HarfBuzz newer than that of Ubuntu 22.04, which the bundle takes from the system. There the step runs only `vlc-test.py audio`.
- Test media: tests/fixtures/vlc, 2-second files of the formats the apps send and an FLV file, made with FFmpeg by `python3 scripts/ci/vlc-test.py media tests/fixtures/vlc`.
- Local, with Python 3.10 or newer:
  ```sh
  scripts/desktop/prepare-vlc-linux.sh
  python3 scripts/ci/vlc-test.py check apps/multiplatform/common/src/commonMain/cpp/desktop/libs/linux-x86_64/vlc tests/fixtures/vlc
  python3 scripts/ci/vlc-test.py audio apps/multiplatform/common/src/commonMain/cpp/desktop/libs/linux-x86_64/vlc tests/fixtures/vlc
  ```

#### badge-web

- Globs:
  - apps/simplex-store-service/web/**, also in the core globs (apps/simplex-store-service/**); web/src/catalog.ts is read by core tests (tests/Bots/StoreService/CatalogTests.hs, WebTests.hs);
  - tests/fixtures/store-service/rest-api/**: the badge page's test/service-refusals.test.ts reads the refusals that WebTests.hs records there.
- CI, in build-linux: core build and tests, then `scope-tests.sh badge-web` (step "Test changed scopes").
- Selected core tests: `/SimpleX store service/`, which includes `/SimpleX store service e2e/`.
- Local:
  ```sh
  cd apps/simplex-store-service/web
  npm ci
  npm test
  ```

#### ci-scripts

- Globs:
  - scripts/ci/packages_release.py
  - scripts/ci/test_packages_release.py
- CI, in build-linux: `scope-tests.sh ci-scripts` (step "Test changed scopes").
- Local: `python3 scripts/ci/test_packages_release.py`; Python 3.11 or newer is required for tomllib (packages_release.py).

#### website

- Globs:
  - website/src/js/simplex-lib.jsc
  - website/test/**
  - website/package.json
- CI:
  - in build-linux: `scope-tests.sh website` (step "Test changed scopes");
  - on master pushes: build and deploy of website/**, images/**, blog/**, docs/** and PRIVACY.md (web.yml).
- Local:
  ```sh
  cd website
  npm test
  ```

#### mcp

- Globs: packages/simplex-chat-mcp/**.
- CI:
  - in build-linux: `scope-tests.sh mcp` (step "Test changed scopes"), with the published `simplex-chat` and `@simplex-chat/types` of package-lock.json:
    - `npm ci`;
    - `npx tsc` and `npx tsc -p test/tsconfig.json --noEmit`;
    - `npm test`, the unit tests;
    - `npm run test:e2e`, the end-to-end tests. They download libsimplex and the add-on pinned by the installed `simplex-chat`, and smp-server and xftp-server of the simplexmq release in test/e2e/smpServer.ts;
  - before a publication: the package with its published dependencies, type-checked and unit tested in job `publish` of build.yml (docs/contributing/RELEASES.md, "MCP server release").
- Local: `scripts/ci/scope-tests.sh mcp`.

#### support-bot

- Globs: apps/simplex-support-bot/**.
- CI, in build-linux: `scope-tests.sh support-bot` (step "Test changed scopes"): `npm ci`, `npm run build` and `npm test`, with the published `simplex-chat` and `@simplex-chat/types` of package-lock.json.
- The Docker image (scripts/support-bot/Dockerfile) is not built in CI.
- Local: `scripts/ci/scope-tests.sh support-bot`.

#### support-bot-light

- Globs:
  - apps/simplex-support-bot-light/**
  - packages/simplex-chat-python/**
- CI, in build-linux: `scope-tests.sh support-bot-light` (step "Test changed scopes"): the Python library of the branch and the bot installed in a virtual environment, then ruff, pyright and pytest. The tests use a fake API, without libsimplex.
- Local: `scripts/ci/scope-tests.sh support-bot-light`.

#### names-page

- Globs:
  - apps/simplex-domains
  - tests/fixtures/store-service/rest-api/**
- CI, in build-linux: `scope-tests.sh names-page` (step "Test changed scopes"): `npm ci` in apps/simplex-domains/webapp, at the commit the submodule pins, which build-linux checks out with the submodules, then `npx vitest run test/contract test/terms-vectors.test.ts` with STORE_FIXTURES set to tests/fixtures/store-service/rest-api. These are the page's only tests that read STORE_FIXTURES: they read the answers and vectors the store service's tests record there, and without it they are skipped.
- Store fixtures: the store service's tests write their answers to tests/fixtures/store-service/rest-api, and the run fails after all tests when an answer differs from the committed file; the rewritten files are committed.
- The page's other unit tests, its build and its browser tests run in the CI of its own repository (simplex-chat/simplex.domains, webapp.yml); its cases run against the store service in names-e2e.
- Local: `scripts/ci/scope-tests.sh names-page`.

#### names-e2e

- Globs:
  - apps/simplex-store-service/**
  - tests/Bots/StoreService/**
  - tests/fixtures/store-service/rest-api/**
  - apps/simplex-domains
  - scripts/store-service/**

  These paths are also in the core globs, as the cases run against the service of the core build.
- CI, in build-linux: core build, then `scope-tests.sh names-e2e` (step "Test changed scopes"):
  - anvil and the compiled contracts from the `anvil` and `contracts` stages of the page's webapp/dev/Dockerfile, at the versions it pins;
  - `npm ci` and Playwright's Chromium with its system packages, in apps/simplex-domains/webapp;
  - scripts/store-service/dev/contract-run.sh with the job's simplex-chat-test: the page's end-to-end cases in Chromium against the service, with the fake BTCPay and Stripe of its tests (apps/simplex-store-service/README.md, "Running the webapp's cases against the service");
  - on a failure, the run's folder (logs, the service's database, Playwright's results and traces) uploaded as the artifact `names-e2e`, kept 14 days (step "Names page cases' results").
- Local: `scripts/ci/scope-tests.sh names-e2e`, with Docker; or contract-run.sh with anvil and the compiled contracts, as the README states.

#### internal-release

- Globs:
  - .github/workflows/internal-release.yml
  - scripts/ci/internal-release/**
  - scripts/ci/desktop-linux/ui-update.py
  - apps/multiplatform/common/src/desktopTest/kotlin/chat/simplex/app/AppUpdaterTest.kt: the base of `testUiBase` is also the expected base of ui-update.py for the same inputs.
  - .github/workflows/linux-apps.yml and ios.yml, scripts/ci/ios-sim/**, scripts/ci/ios-stub-libs.sh, scripts/ci/desktop-linux/earlier-run.sh, scripts/ci/build-desktop-mac.sh, scripts/desktop/build-lib-mac.sh, scripts/desktop/prepare-vlc-mac.sh and scripts/ios/**: the workflows and scripts of the macOS jobs, for the check of their shell.
- CI, in build-linux: `scope-tests.sh internal-release` (step "Test changed scopes"): scripts/ci/internal-release/test_internal_release.py runs the scripts of [Internal releases](#internal-releases) in temporary git repositories, with openssl, and with fake gh, curl, sleep, apksigner, keytool, jarsigner, xcodebuild, security and plutil, and fakes of the build scripts and Gradle, that record their arguments. It also checks that the shell scripts of the macOS jobs of internal-release.yml and of the workflows it calls, and the scripts they call, use none of the listed features of bash 4 and 5 (`BASH_3_2_MISSING`), as `/bin/bash` of macOS is bash 3.2, and that the Gradle caches of setup-java hash the Gradle build files without gradle.properties.
- Local: `scripts/ci/scope-tests.sh internal-release`, with git, jq, openssl 3, zip, unzip and perl.

#### Scopes lacking CI tests

| Scope | Paths | CI |
|---|---|---|
| types package | packages/simplex-chat-client/types/typescript/** | compile only |
| ts-client | packages/simplex-chat-client/typescript/** | - |
| webrtc | packages/simplex-chat-webrtc/** | - |
| calculator-bot | apps/simplex-calculator-bot/** | - |
| prices | scripts/prices/** | - |
| nft | eth/nft/** | - |

CI coverage of such a scope is added in the pull request that changes it (Adding CI coverage).

### Adding CI coverage

For a scope lacking CI tests, in the pull request that changes it:
1. scripts/ci/packages_release.py: an entry `"<scope>": ["<glob>", ...]` in SCOPE_CHANGES.
2. scripts/ci/scope-tests.sh: a `<scope>)` case with the build and test commands, and the scope name in the usage line.
3. scripts/ci/test_packages_release.py, ChangesTest: a case asserting that the scope is printed in `scopes` for a change to one of its files.
4. This file, "Scopes": a subsection for the scope, in place of its row in "Scopes lacking CI tests".
5. Checks: `python3 scripts/ci/test_packages_release.py`, the new case of scope-tests.sh locally, then a dispatch of the reduced build.

The scope commands run in build-linux after the core tests, with Node 22 and Python 3.12
(steps "Setup Node.js" and "Setup Python").
For a scope that needs other versions, a setup step is added before "Test changed scopes",
conditioned on the scope name in `needs.maybe-release.outputs.scopes`.
A scope that needs macOS is a BUILD_CHANGES entry with a separate maybe-release output, as ios is,
and a step in `ios.yml`, enabled by the `if` and an input of the job ios in build.yml.
A scope tested in several environments is a BUILD_CHANGES entry with its own output
and a step in the build job of each environment, as vlc is, so that a run takes one runner per environment.

## Starting a run

build.yml runs the app jobs for the pull requests of their scopes and on pushes to master or stable
([app workflows](#app-workflows)); otherwise a run is started by hand, on any branch,
with inputs that are off by default and combine.

| Input | iOS | Desktop | Android |
|---|---|---|---|
| no input | scripted test, the app uploaded | scripted test, the app uploaded | scripted test, the app uploaded |
| `claude` | scripted test, then Claude | scripted test, then Claude | scripted test, then Claude |
| `backend` | also the test backend | also the test backend | also the test backend |
| `release` | — | also the latest release's onboarding, to tell a branch's failure from the runner's | also the latest release's onboarding, to tell a branch's failure from the runner's |
| `armv7a` | — | — | also the core library and the app for 32-bit Arm (armeabi-v7a), with the scripted test on API 30, without images |
| `previews` | also the app with stub libraries, its unit tests and the previews | — | — |

In the Actions tab: `ios-sim`, `desktop-linux` or `android-emu` → Run workflow, choose the branch and tick the inputs. With the GitHub CLI, each input is a field:

```sh
gh workflow run ios-sim.yml --ref <branch>
gh workflow run ios-sim.yml --ref <branch> -f claude=true
gh workflow run desktop-linux.yml --ref <branch> -f claude=true -f backend=true -f release=true
gh workflow run android-emu.yml --ref <branch> -f claude=true
```

A newer run of a workflow on the same branch cancels the older one.

Each run uploads the app it built, for manual tests, as an artifact kept 14 days: `ios-sim-app` (SimpleX.app.tar.gz, for the iOS simulator on an Apple-silicon Mac), `desktop-app` (desktop-app.tar.gz, for Linux x86-64) and `android-app` (the release APK, shrunk and obfuscated by R8 and signed with a key made for the run, arm64-v8a only), with `armv7a` also `android-app-armeabi-v7a` (the debug APK, armeabi-v7a only, installed beside the released app as SimpleX Debug). The run's page lists it under Artifacts; `gh run download <run id> -n <artifact>` downloads it.

`scripts/ci/wait-runs.py [<commit>]` waits until every run for a commit, HEAD by default, has completed, then prints each run and the jobs that did not succeed. If the commit has no runs, it waits for the first one, without a time limit.

An agent that runs these workflows in a fork follows [app-tests-agent.md](app-tests-agent.md).

## How long a run takes

| Run | iOS | Desktop | Android |
|---|---|---|---|
| Scripted test, builds reused | about 25 min, plus the wait for a macOS runner, which the team's builds share (minutes to an hour) | about 15 min | about 15 min |
| The core rebuilt, after Haskell changes | 30–45 min more | about 25 min more | about 27 min more |
| With the test backend | 20–45 min more when it is rebuilt, then about 10 min to start | about 30 min more when it is rebuilt, then a few minutes to start | as desktop, whose backend it shares |
| With Claude on the smoke plan | 10–15 min more | about 4 min more | about 5 min more |

## The Claude steps

They need the GitHub environment `app-sim-claude` with the secret `CLAUDE_CODE_OAUTH_TOKEN`,
a Claude subscription token, and run after the scripted test.
The environment's branch rule decides which branches may use it:
elsewhere, a run that asks for Claude fails at the job's environment check, before the scripted test.
The job summary gives the tokens and the cost at API prices.

## Internal releases

`internal-release.yml` releases master's latest commit to the testers: TestFlight's internal group, a link of Google Play's internal app sharing, and a release of simplex-chat/simplex-chat-test with the desktop apps, the test APKs and that link. It commits nothing to master.

```mermaid
flowchart LR
  D[02:00 UTC: master's latest commit,<br>not the commit of release.json<br>and not approved or rejected before] --> R
  P[Person: manual run] --> R[internal-release.yml:<br>build numbers above master's<br>and release.json's]
  N[release.json of simplex-chat-test] -->|build numbers| R
  R --> C[Android core libraries]
  R --> B[desktop and iOS builds,<br>macOS apps signed and notarized on master]
  C --> AB[Android build]
  C --> S[linux-apps.yml and ios.yml<br>on the commit]
  R --> S
  B --> Q[report: each build and test]
  AB --> Q
  S --> Q
  Q -->|approval, iOS archive built| I[TestFlight internal testing]
  Q -->|approval, Android built| A[Play internal app sharing]
  Q -->|approval, a desktop or Android build| T[simplex-chat-test release:<br>the builds that passed]
  A -->|link| T
  I -->|build numbers,<br>before the upload| N
  T -->|build numbers,<br>before the release| N
  I --> X[release files deleted]
  T --> X
```

### Start

| Starts on | Does |
|---|---|
| 02:00 UTC, when master's latest commit is not the commit of release.json in simplex-chat-test, and no scheduled run of it was approved or rejected<br>a manual run | builds the commit with the release scripts of build.yml and runs the app workflows on it, then signs and uploads the apps that were built |

A release starts without waiting for build.yml. The job `report` shows the result of build.yml's push run on the commit, with its failed jobs, among the results before the approval, and waits up to 3 hours for that run to complete (scripts/ci/internal-release/build-passed.sh); a failed build.yml does not stop the release.

GitHub runs a scheduled workflow only from the default branch, master. A run waits while an earlier run is unfinished, and a newer run replaces a waiting one, so that the latest commit is released.

The summary of the job `start` shows the reviewer the commit, the link to its changes since the commit of the last approved release, the build numbers, the event and the account that started the run.

The job `start` also lists the changes for the testers (scripts/ci/internal-release/changes.sh): the first-parent commit subjects from the commit of the last approved release (scripts/ci/internal-release/approved-run.sh without a core name) to the released commit, newest first, at most 50, under the heading "Changes since <tag of its simplex-chat-test release, or its commit>:", and a last line with the compare page of the whole range. A subject's `(#NNNN)` becomes `(https://github.com/simplex-chat/simplex-chat/pull/NNNN)`, which the release page of simplex-chat-test shows as a reference to the pull request, SimpleX apps show as a link, and the desktop update alert shows as text. The release notes contain the list after the versions. Without an approved release, or when a lookup fails, the list is omitted with a notice; a commit missing from the history of the checkout is not fetched (`GIT_NO_LAZY_FETCH`, git 2.45 or newer), and the list is omitted in the same way. After a failure of either of these two steps of `start`, or 5 minutes without a result, the release is made without the list. The notes contain no line "Commits:", as the desktop update alert shows the notes only up to such a line.

### Build numbers

| Number | Of an internal release | Of a public release |
|---|---|---|
| `android.version_code`, apps/multiplatform/gradle.properties | one above master's and release.json's | two above master's, as F-Droid uses two version codes, and one above release.json's |
| `desktop.version_code`, apps/multiplatform/gradle.properties | one above master's and release.json's | one above master's and release.json's |
| `CURRENT_PROJECT_VERSION`, apps/ios/SimpleX.xcodeproj/project.pbxproj | one above master's and release.json's | one above master's and release.json's |

- The job `start` computes the numbers of a release (`scripts/ci/internal-release/build-numbers.sh next`), and each build job writes them into its checkout (`build-numbers.sh set`). The version names are master's.
- The job `desktop-windows` writes the numbers right before the msi, and after it fails unless the files still have them and the msi's name ends with the desktop build number (`build-numbers.sh check`), as one Windows build packaged master's desktop build number, which later builds of the same commit did not repeat.
- The jobs `ios` and `publish` write the numbers to release.json in their first step, before any upload, each number the higher of release.json's and the run's, unless release.json has the same or higher numbers (`build-numbers.sh record`), so that a later release takes no number of an upload again.
- A release stops in the job `start` when a number of release.json is more than 1000 above master's.
- A public release commit changes the version names, then takes its numbers from `scripts/ci/internal-release/build-numbers.sh bump`, run with the GitHub CLI of an account that can push to simplex-chat-test: it records the numbers in release.json, writes them into the files and prints the commit subject, as `7.1.6: android 402, desktop 179, ios 376`. App Store Connect refuses a build number used before in a version, TestFlight's included.

### Jobs

The builds use the scripts of build.yml's tag builds. The Android, macOS, Windows and iOS jobs take their core library from the last release the owner approved when that release has a core of the same name, and build it otherwise (scripts/ci/internal-release/approved-run.sh), also when a request of this lookup or the download fails; a taken core and a failed lookup are shown as notices. The Linux jobs build theirs each time, on their cached build directories. The name contains a hash of the core's sources, build scripts and toolchain. The last approved release is the newest completed run of internal-release.yml, started by a push, the schedule or a dispatch, with an approval and no rejection in the environment `internal-release`, whose latest attempt ran the job `TestFlight` or `simplex-chat-test release` to success or failure; a re-run after the approval counts only once it is approved again. Each of the Android, macOS, Windows and iOS jobs uploads the core it used, built or taken, for the next release; a re-run's upload is the newest artifact of its name, and downloads take the newest. The job `clean-up` keeps the cores, which expire after 30 days. The jobs `android-core-arm64` and `android-core-armv7a` take or build the Android cores, and the job `test-android` tests the 64-bit one (input `android-core` of linux-apps.yml). No build waits for a test. Each build job gives the SHA-256 of each file it uploaded as a job output (`scripts/ci/internal-release/digests.py print`), after the upload, so that a job that uploaded nothing gives no digests. The jobs `ios` and `publish` check the downloaded files against them before the first upload, and a missing, added or changed file fails the job (`digests.py check`); a build job without digests adds no files to the check.

A job that builds a core library restores these caches before the build (`actions/cache`), and saves each at the end of a passing job when its key had no cache:
- cabal's store, `deps-<platform>-ghc<version>-<toolchain>-<branch>-<hash of cabal.project and simplex-chat.cabal>`, restored also from the newest cache of the prefix `deps-<platform>-ghc<version>-<toolchain>-`, so that build.yml's caches serve the releases;
- on Ubuntu, the build directory, `dist-core-<platform>-ghc<version>-<toolchain>-<branch>-<commit>`, whose libraries copied for the core (`build/deps` of simplex-chat) are deleted before each build, so that the core holds only the libraries of its own build; build-lib-mac.sh and build-lib-windows.sh delete the build directory of simplex-chat, so on macOS and Windows it is compiled in full;
- on macOS, GHC and cabal of ghcup, under build.yml's key, `ghcup-<runner>-<arch>-ghc<version>-cabal<version>-<toolchain>`;
- on macOS, the libffi that build-lib-mac.sh builds, by the hash of the script, the architecture and the toolchain; the script downloads libffi, with retries, only when the cache is empty;
- on Windows, the OpenSSL that scripts/desktop/prepare-openssl-windows.sh builds, by the hash of the script and the toolchain.

The Android and iOS cores are built with Nix, from its binary caches; the Android cores also from the Nix store that nix-cache.yml saves on master, `nix-android-<arch>-<hash of the Nix files and cabal.project>`, restored as linux-apps.yml restores it. desktop-linux builds the Dockerfile.build container without an image cache, in up to three attempts a minute apart. The Gradle builds of desktop-macos, desktop-windows and android-build use the Gradle cache of actions/setup-java, keyed by the hash of the Gradle build files and the wrapper's properties of apps/multiplatform, without gradle.properties, which each release changes with its build numbers, and its cache of the Gradle wrapper, keyed by the hash of every gradle-wrapper.properties of the repository; desktop-linux restores Gradle's caches by the hash of the Gradle build files and the committed gradle.properties, or else the newest cache of its platform, saves them when that hash has no cache yet, and mounts them into its container. Tagged public releases, built by build.yml, use none of these caches.

A release publishes what was built:
- The job `report` starts when every build and test has finished, passed or not. Its summary lists each build, each app test and build.yml with its result, before the approval, and its outputs name the builds that are missing (scripts/ci/internal-release/report.sh).
- The jobs `ios` and `publish` run in the environment `internal-release`, after a reviewer approves them, both at once. `ios` runs when the iOS archive was built; `publish` when a desktop build or the Android build passed, with the packages that were built, and its release notes name the missing builds. The notes name the iOS build when `ios` runs for it, as both jobs take the condition from the jobs `start` and `ios-build` (TestFlight's train open, the archive built), and contain "iOS: not in TestFlight" otherwise; a failed upload of `ios` leaves the iOS build in the notes until "Re-run failed jobs" uploads it. The Android build needs both core libraries.
- The job `clean-up` deletes the release files of the run, its packages, APKs, bundle and archive, after a rejection, or when no upload failed (scripts/ci/internal-release/clean-up.sh). After a failed upload or a cancelled run, they stay for a re-run until they expire, after 30 days.

internal-release.yml and the app workflows it calls use each action at the commit of its tag:

| Action | Tag |
|---|---|
| actions/checkout | v6.1.0 |
| actions/upload-artifact | v7.0.2 |
| actions/download-artifact | v8.0.2 |
| actions/setup-java | v5.7.0 |
| simplex-chat/setup-haskell-action | v2.7.10 |
| simplex-chat/setup-msys2 | v2.27.0 |
| simplex-chat/configure-pagefile-action | v1.4 |
| actions/cache, actions/cache/restore, actions/cache/save | v6.1.0 in internal-release.yml, v4.3.0 in linux-apps.yml and ios.yml |

| Job | Builds or does | Core library | Secrets |
|---|---|---|---|
| `android-core-arm64`, `android-core-armv7a` | the Android core library of arm64-v8a and of armeabi-v7a: from the last approved release, or built by scripts/ci/android/build-core.sh | | |
| `test-android`, `test-desktop`, `test-ios` | on the commit, as manual runs of android-emu, desktop-linux and ios-sim do: linux-apps.yml with `android`, linux-apps.yml with `kotlin` and `desktop`, and ios.yml with `core`, its job limited to 210 minutes (`timeout`) | `test-android`: the core of `android-core-arm64` (`android-core`); the others their own | |
| `desktop-linux` | the desktop deb of Ubuntu 22.04 and 24.04, x86_64 and aarch64, and the AppImage of 22.04: scripts/desktop/make-deb-linux.sh and make-appimage-linux.sh in the Dockerfile.build container (scripts/ci/internal-release/build-linux-packages.sh), named by scripts/ci/internal-release/name-linux-packages.sh | built by scripts/ci/desktop-linux/build-core.sh in the container; then install-core.sh | |
| `desktop-macos` | the dmg of aarch64 and x86_64: scripts/ci/build-desktop-mac.sh, signed with the Developer ID and notarized on master; unsigned elsewhere (scripts/ci/internal-release/build-macos-dmg.sh) | from the last approved release, or built by scripts/ci/internal-release/build-core.sh with scripts/desktop/build-lib-mac.sh | `APPLE_SIMPLEX_*`, the repository secrets of build.yml |
| `desktop-windows` | the msi: `packageMsi` | from the last approved release, or built by scripts/ci/internal-release/build-core.sh with scripts/desktop/build-lib-windows.sh | |
| `android-build` | the foss APKs (`assembleFossRelease`) and the Play bundle (`bundleGoogleRelease`), unsigned | the cores of `android-core-arm64` and `android-core-armv7a`, by the names in their outputs, checked against their digests | |
| `ios-build` | the iOS archive: scripts/ci/internal-release/ios-archive.sh, with the brand assets of simplex-chat-art, and each bundle signed ad hoc with its entitlements | from the last approved release, or built by the Nix job `aarch64-darwin-ios:lib:simplex-chat` | `SIMPLEX_ART_SSH_KEY`, a repository secret: a read-only deploy key of simplex-chat-art; without it, the archive lacks the illustrations that the app draws with the compilation condition SIMPLEX_ASSETS |
| `ios` | the build numbers written to release.json; the archive exported with the certificate of `IOS_DISTRIBUTION_CERTIFICATE`, named by its SHA-1 in ExportOptions.plist, and uploaded for internal testing only (`testFlightInternalTestingOnly`) | | `SIMPLEX_CHAT_TEST_TOKEN`, `IOS_*`, `APP_STORE_CONNECT_*` |
| `publish` | the build numbers written to release.json; the Play bundle signed with a key made for the run and uploaded to Google Play's internal app sharing (scripts/ci/internal-release/google-play.sh), whose link, valid for 60 days, is in the job summary and the release notes; the `ui.json` of each `simplex-desktop-ui-<base>.zip` signed; the test APKs signed as `simplex.apk` and `simplex-armv7a.apk`; in simplex-chat-test, `release.json` with the version names, the build numbers and the commit, and the release `<desktop.version_name>-<desktop.version_code>` with the desktop apps, their UI updates and the APKs, and the change list in its notes. A failed Play upload leaves the link out of the release and fails the job, with Google's reply as its error | | `GOOGLE_PLAY_SERVICE_ACCOUNT`, `DESKTOP_UI_UPDATE_KEY`, `ANDROID_TEST_*`, `SIMPLEX_CHAT_TEST_TOKEN` |

A step without its secrets skips with a notice, so that the workflow runs in a fork without keys. The `ios` job is skipped with a notice while `MARKETING_VERSION` is not above the version in the App Store, whose TestFlight train is closed (scripts/ci/internal-release/testflight-train.sh).

Each desktop job writes `core-hash` into the app's resources: a hash of the core's sources, of its JNI library and of the app's fixed part (job `start`). After the package, scripts/ci/internal-release/ui-zip.py saves `simplex-desktop-ui-<base>.zip`: the app's own jars and `ui.json`, with the base of the package's app as scripts/ci/desktop-linux/ui-update.py computes it. An app on the Internal channel with the same base offers the zip as the first button of its update alert, before the packages, and downloads it when the tester taps it.

The msi version of an internal release is `<major>.<minor>.<desktop.version_code>` (`SIMPLEX_INTERNAL_RELEASE` in apps/multiplatform/desktop/build.gradle.kts); public releases keep `<major>.<minor>.<patch>`. jpackage derives the msi's product code from its version, and Windows Installer refuses an msi whose product is installed from another msi. jpackage's msi removes an installed build of any other version, higher or lower, so a public msi replaces an internal one.

### Setup

1. The environment, with a reviewer, for master only:
   ```sh
   gh api -X PUT repos/simplex-chat/simplex-chat/environments/internal-release --input - << EOF
   {"reviewers": [{"type": "User", "id": $(gh api users/<reviewer> --jq .id)}],
    "deployment_branch_policy": {"protected_branches": false, "custom_branch_policies": true}}
   EOF
   gh api -X POST repos/simplex-chat/simplex-chat/environments/internal-release/deployment-branch-policies -f name=master -f type=branch
   ```
2. The secrets of the environment. `gh secret set` reads the value from its standard input, or asks for it:

   | Secret | Value | Command |
   |---|---|---|
   | `IOS_DISTRIBUTION_CERTIFICATE` | a distribution certificate of the team, of either type, Apple Distribution or iOS Distribution, with its private key, a .p12 file, in base64; the export signs with it by its SHA-1, and the three profiles below are made for it | `base64 < distribution.p12 \| gh secret set IOS_DISTRIBUTION_CERTIFICATE --env internal-release` |
   | `IOS_DISTRIBUTION_CERTIFICATE_PASSWORD` | the password of the .p12 file | `gh secret set IOS_DISTRIBUTION_CERTIFICATE_PASSWORD --env internal-release` |
   | `IOS_PROFILE_APP` | the App Store profile of chat.simplex.app, in base64 | `base64 < app.mobileprovision \| gh secret set IOS_PROFILE_APP --env internal-release` |
   | `IOS_PROFILE_NSE` | the App Store profile of chat.simplex.app.SimpleX-NSE, in base64 | `base64 < nse.mobileprovision \| gh secret set IOS_PROFILE_NSE --env internal-release` |
   | `IOS_PROFILE_SE` | the App Store profile of chat.simplex.app.SimpleX-SE, in base64 | `base64 < se.mobileprovision \| gh secret set IOS_PROFILE_SE --env internal-release` |
   | `APP_STORE_CONNECT_KEY` | a team key of App Store Connect with the role Developer, the .p8 file | `gh secret set APP_STORE_CONNECT_KEY --env internal-release < AuthKey_<key id>.p8` |
   | `APP_STORE_CONNECT_KEY_ID` | its key ID | `gh secret set APP_STORE_CONNECT_KEY_ID --env internal-release --body <key id>` |
   | `APP_STORE_CONNECT_ISSUER_ID` | the issuer ID of the team keys | `gh secret set APP_STORE_CONNECT_ISSUER_ID --env internal-release --body <issuer id>` |
   | `GOOGLE_PLAY_SERVICE_ACCOUNT` | the JSON key of a service account with the permissions "View app information (read-only)" and "Release apps to testing tracks" for chat.simplex.app; the second authorizes uploads to internal app sharing | `gh secret set GOOGLE_PLAY_SERVICE_ACCOUNT --env internal-release < service-account.json` |
   | `ANDROID_TEST_KEYSTORE` | the keystore of the test key, in base64 | `base64 < test.jks \| gh secret set ANDROID_TEST_KEYSTORE --env internal-release` |
   | `ANDROID_TEST_KEYSTORE_PASSWORD` | its password, also of the key, as a PKCS12 keystore has one password | `gh secret set ANDROID_TEST_KEYSTORE_PASSWORD --env internal-release` |
   | `ANDROID_TEST_KEY_ALIAS` | the alias of the test key | `gh secret set ANDROID_TEST_KEY_ALIAS --env internal-release --body <alias>` |
   | `SIMPLEX_CHAT_TEST_TOKEN` | a fine-grained token, resource owner simplex-chat, repository simplex-chat-test only, permission Contents read and write | `gh secret set SIMPLEX_CHAT_TEST_TOKEN --env internal-release` |
   | `DESKTOP_UI_UPDATE_KEY` | the Ed25519 key that signs the UI updates, PEM; its public key, `openssl pkey -in ui-update.pem -pubout -outform DER \| base64`, is `desktop.ui_update_key` in apps/multiplatform/gradle.properties; made with OpenSSL 3, as the openssl of macOS, LibreSSL 3.3.6, lacks Ed25519 | `openssl genpkey -algorithm ed25519 -out ui-update.pem`, then `gh secret set DESKTOP_UI_UPDATE_KEY --env internal-release < ui-update.pem` |

   The macOS jobs use the repository secrets `APPLE_SIMPLEX_SIGNING_KEYCHAIN`, `APPLE_SIMPLEX_NOTARIZATION_APPLE_ID` and `APPLE_SIMPLEX_NOTARIZATION_PASSWORD` of build.yml, and the iOS job the repository secret `SIMPLEX_ART_SSH_KEY`.
3. In App Store Connect, a TestFlight internal group that receives new builds automatically; its testers are users of the team with the role Developer, limited to the app.
4. In App Store Connect, TestFlight, Test Information, the link https://github.com/simplex-chat/simplex-chat-test/releases/latest in the beta app description, set once by hand; the notes of each release there contain its iOS build and its changes.
5. In Google Cloud, the Google Play Developer API enabled in the project of the service account; in Play Console, Users and permissions, the service account invited with "View app information (read-only)" and "Release apps to testing tracks" for chat.simplex.app, a service account of its own, not the one of the store service; the account owner accepts the Internal app sharing Terms of Service at https://play.google.com/console/internal-app-sharing/, as Google refuses each upload with `TOS_NOT_ACCEPTED` until then. The certificate with which Google signs the shared builds, `0E:F8:E0:…:C0:17`, and the test key's are in website/src/.well-known/assetlinks.json, so that simplex.chat links open in the test builds.
6. In simplex-chat/simplex-chat-test, every account that can push publishes releases that the desktop apps on Internal offer, as the token does: `gh api "repos/simplex-chat/simplex-chat-test/collaborators?affiliation=all" --jq '.[] | select(.permissions.push) | .login'` lists them.

### Running by hand

- `gh workflow run internal-release.yml --ref master`: releases master's latest commit with the next build numbers, also a commit released before.
- A failed run: "Re-run failed jobs" on its page, which uses the run's builds and build numbers; a new run builds again with the next build numbers.
- A build that failed and is needed in that release: "Cancel workflow" while the run waits for the approval, then "Re-run this job" on the failed build job's page. GitHub also re-runs the jobs that depend on it, the approval included; the builds that passed keep their files and outputs. A rejection deletes the release files, so a rejected run is not re-run.
- In a fork with internal-release.yml on its default branch, `gh workflow run internal-release.yml --ref <branch>` runs the release of the branch up to the signing steps, which print their notices; the job `start` requires a push run of build.yml on the branch, which a fork runs on master and stable.
