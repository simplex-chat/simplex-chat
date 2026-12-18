# CI on GitHub's runners

`build.yml` builds the apps from a branch's own code and tests them in three jobs, each one job on one runner
([app workflows](#app-workflows)):
Linux apps (`linux-apps.yml`: the Kotlin tests, the desktop app and the Android arm64 app),
Android armv7a (`android-armv7a.yml`) and the macOS job (`ios.yml`: the iOS app).
Three workflows run the same jobs by hand, on any branch: `ios-sim` (the iOS app in a simulator on a macOS runner),
`desktop-linux` (the desktop app on a Linux runner)
and `android-emu` (the Android app in an emulator on a Linux runner).
Each runs a scripted smoke test and, on request, a Claude session that follows a test plan,
and a test backend (relay, directory, names server, peers).
Details: [iOS](ios-sim/README.md), [desktop](desktop-linux/README.md), [Android](android/README.md).

## Reduced build

GitHub runs the reduced build of `build.yml` on a dispatch (workflow_dispatch), on each push to a draft pull request
and on a push to master or stable in a fork.
Once the pull request is marked ready for review, GitHub runs the full matrix on each push.
build-linux takes its matrix from the step "Linux matrix" of maybe-release, which lists the environments of the event.
In a pull request and in the merge queue, the full matrix runs build-linux on ubuntu-24.04 x86_64
in place of ubuntu-22.04 x86_64, with the steps for the core, the library, the packages and the scopes;
one macOS job, `ios`, with the stub libraries for ios and, for a change of the core, with the core in the simulator;
and the armv7a job also for a change of the core (`CORE_SOURCES` of packages_release.py).
build-linux on ubuntu-22.04 x86_64 and on aarch64, build-macos (the core tests on macOS arm64, and macOS Intel),
the iOS simulator core with its smoke test
and the Nix iOS cores of the ios-core scope run on a push to master or stable in simplex-chat/simplex-chat.

On a push to master or stable in a fork, the release steps and tests are skipped; build-linux saves the -O0 build caches, and on master the Docker image cache, that the fork's dispatches restore.

On a draft pull request, the tests are selected by a fenced block with the info string `ci-tests` in the description, one hspec match pattern per line; the block is read at each push. `/` runs the whole suite; without a block, the reduced build runs no tests.

GitHub runs `build.yml` on every pull request: the jobs of its changed scopes run, and the others are skipped. In the merge queue of any branch, GitHub runs `build.yml` on the queue's commit (`merge_group`) as on a pull request ready for review, with the scopes of its changes over the commit before it in the queue. A queue run keys its build caches by the full ref of its target branch, such as `refs/heads/master`, and restores the newest cache of its toolchain through the fallback key.

The last job, `all-ok`, runs in every run, a cancelled one included, as GitHub counts a skipped job as passed; it passes only when every other job passed or was skipped, and fails on any other result, such as `abandoned` for a job that no runner took, and names those jobs; it is the one check for the branch protection of each branch to require. Every other job of `build.yml` is in its `needs`, as `test_all_ok_needs_every_other_job_of_build_yml` of test_packages_release.py checks.

The runs of `build.yml` for one pull request share one concurrency group, so a newer push cancels the older run;
every other run has a group of its own.
When a pull request is closed, merged or not, the workflow `pr-cleanup` cancels its runs that are queued or in progress,
those of its merge queue entries included, waits until they complete,
and deletes the Actions caches of `refs/pull/<number>/merge` and of its merge queue refs.
It runs on `pull_request_target`, which GitHub takes from the default branch for a pull request into any branch,
with the base repository's token, limited to `actions: write`, and checks out no code;
`test_pull_request_target_workflows_run_no_code_or_text_of_the_pull_request` of test_packages_release.py checks that
such a workflow checks out no code and passes the pull request's fields to its scripts only in `env`.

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

When a newer dispatch on the same branch starts build-linux, test-postgres, ios, linux-apps or android-armv7a, GitHub cancels the unfinished job of the older one (`cancel-in-progress`).

Results:
- Run and jobs: `GET /repos/<owner>/simplex-chat/actions/runs?head_sha=<commit>&event=workflow_dispatch` returns the run id; `GET /repos/<owner>/simplex-chat/actions/runs/<run id>/jobs` returns each step with its start, end and conclusion.
- Job log: `GET /repos/<owner>/simplex-chat/actions/jobs/<job id>/logs` returns a redirect to a text file, valid for 1 minute (https://docs.github.com/en/rest/actions/workflow-jobs#download-job-logs-for-a-workflow-run). The test summary is printed as "Finished in N seconds" and "N examples, N failures".
- Generated files: `GET /repos/<owner>/simplex-chat/actions/runs/<run id>/artifacts` lists an artifact `generated-files-<job>` for each job in which a test changed a tracked file or wrote a new file in tests/fixtures (step "Check generated files"). It holds generated-files.patch, which `git apply` applies to the tested commit.

### Scopes

The reduced build runs the Linux job build-linux (ubuntu-22.04 x86_64) for every scope except ios and ios-core, the Linux job test-postgres (ubuntu-22.04 x86_64) for core, and the macOS job ios (macos-26) for ios and ios-sim, and on a dispatch also for ios-core. The reduced build and the full matrix run the Linux apps job for kotlin, android, desktop-linux and a change of `CORE_SOURCES` of packages_release.py, and the armv7a job for android.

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
  - `/previews recorded for the apps/` writes tests/fixtures/api/previews.json,
    the responses to the iOS previews' requests.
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
- CI: Gradle on the runner of the Linux apps job (step "Build and test Kotlin apps"), then step "Compare desktop snapshots": a preview render that differs from its reference ([desktop snapshots](../../docs/contributing/TESTS.md#desktop-snapshots)) fails the job, and the renders and diff images are uploaded as `desktop-snapshots`, in `snapshots/` and `snapshots-diff/`. On a push to master or stable, the Linux apps job runs these steps alone.
- Local:
  ```sh
  cd apps/multiplatform
  ./gradlew --no-daemon --max-workers=1 -Psimplex.assets.dir=../../assets :common:desktopTest :desktop:compileKotlinJvm -x :desktop:cmakeBuildAndCopy :android:compileGoogleDebugKotlin :android:testFossDebugUnitTest
  ```
  JDK 17 and an Android SDK in ANDROID_HOME are required, and on Linux fontconfig's `fc-cache` for `FallbackFontTest` and, for the snapshots, the fonts that the step "Install tools" of the Linux apps job installs.

#### ios

- Globs:
  - apps/ios/**
  - tests/fixtures/api/**
  - scripts/ci/ios-stub-libs.sh
  - scripts/ci/ios-sim/snapshots.sh
- CI: the macOS job ios (`ios.yml`): stub libraries, then `xcodebuild build-for-testing` of the app and the targets SimpleX Unit Tests and SimpleX Snapshots for the iOS Simulator (step "Build iOS app and tests"), then SimpleX Unit Tests, hosted by the app, in a new simulator (step "Run iOS unit tests"). The stubs return an empty string, 0 from `chat_json_length`, and `chat_migrate_init_key` also a chat controller, so the app opens its database error screen and calls the core no more, and a call preview gets a controller.
- CI, previews: step "Compare iOS snapshots" of the same job:
  `snapshots.sh`, whose `xcodebuild build-for-testing` finds SimpleX Snapshots built,
  runs `testPreviews` and `VoicePlaybackTests` on that iPhone 17 simulator and its clone in parallel,
  at the three content sizes,
  with the core's responses recorded in tests/fixtures/api/previews.json
  ([ios-sim README](ios-sim/README.md), "Snapshots").
  A render that differs from its reference fails the job;
  the renders and diff images are uploaded as the artifact `ios-snapshots`, in `snapshots/` and `snapshots-diff/`.
- Local, on macOS: `scripts/ci/ios-stub-libs.sh`, then the commands of these steps of `ios.yml`.

#### ios-core

- Globs: `BUILD_CHANGES["ios-core"]` in packages_release.py:
  the Nix files (flake.nix, flake.lock, scripts/nix/**), cabal.project and simplex-chat.cabal,
  which set the C code of the iOS core and its compiler flags.
- CI, in the macOS job ios, on a dispatch,
  and on a push to master or stable in simplex-chat/simplex-chat
  that changes these files since the branch's previous head (`github.event.before`);
  a pull request does not build them, so a change of these files is tested before the merge
  by a [dispatch](#dispatch) of build.yml on its branch:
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
- CI: build.yml runs each app job as a reusable workflow, one job on one runner, with the inputs off:
  - `linux-apps` (`linux-apps.yml`, ubuntu-24.04)
    for kotlin, android, desktop-linux and a change of `CORE_SOURCES` of packages_release.py:
    the Kotlin tests and desktop snapshots, the Android arm64 core,
    the desktop app with its OpenGL check and smoke test,
    and the Android arm64 app with its emulator smoke test; on a push to master or stable, the Kotlin steps alone.
    The desktop core library is restored from the Actions cache that Linux core saves when it builds the library;
    for a change of `CORE_SOURCES`, the job waits until Linux core of the same run has saved it.
  - `android-armv7a` (`android-armv7a.yml`, ubuntu-24.04) for android,
    and in the full matrix of a pull request and of the merge queue also for a change of `CORE_SOURCES`:
    the 32-bit core and app, with the emulator of API 30.
  - `ios` (`ios.yml`, macos-26) for ios, ios-sim, ios-core on a dispatch and a push,
    and in the full matrix of a pull request and of the merge queue also for a change of `CORE_SOURCES`:
    the steps of [ios](#ios) for ios; the simulator core, the app and its smoke test with images for ios-sim,
    a change of the core and a push to master or stable, with the previews for ios-sim only;
    the Nix iOS cores for ios-core.
    The simulator core is built at -O0 from the cabal store and build directory that a push to master or stable saves.
  Each reuses the cores and backends that earlier runs of the pull request's branch built,
  also for a pull request from a fork.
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
  - build-linux runs for a change of the vlc scope alone; build-windows runs when the core changed, and build-macos on a push to master or stable, so a change of only vlc-test.py or RecAndPlay.desktop.kt is tested on macOS and Windows at the next push to master or stable.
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

The scope commands run in build-linux after the core tests, with Node 22 and Python 3.12 (steps "Setup Node.js" and "Setup Python"). For a scope that needs other versions, a setup step is added before "Test changed scopes", conditioned on the scope name in `needs.maybe-release.outputs.scopes`. A scope that needs macOS is a BUILD_CHANGES entry with a separate maybe-release output, as ios is, and a step in `ios.yml`; the `if` and an input of the job ios in build.yml include that output. A scope tested in several environments is a BUILD_CHANGES entry with its own output and a step in the build job of each environment, as vlc is, so that a run takes one runner per environment.

## Starting a run

Pushes start none of the app workflows. build.yml runs their jobs for the pull requests of their scopes ([app workflows](#app-workflows)), and on a push to master or stable the Kotlin steps alone; otherwise a run is started by hand, on any branch, with inputs that are off by default and combine.

| Input | iOS | Desktop | Android |
|---|---|---|---|
| no input | scripted test, the app uploaded | scripted test, the app uploaded | scripted test, the app uploaded |
| `claude` | scripted test, then Claude | scripted test, then Claude | scripted test, then Claude |
| `backend` | also the test backend | also the test backend | also the test backend |
| `release` | — | also the latest release's onboarding, to tell a branch's failure from the runner's | also the latest release's onboarding, to tell a branch's failure from the runner's |
| `armv7a` | — | — | also the core library and the app for 32-bit Arm (armeabi-v7a), with the scripted test on API 30, without images |

In the Actions tab: `ios-sim`, `desktop-linux` or `android-emu` → Run workflow, choose the branch and tick the inputs. With the GitHub CLI, each input is a field:

```sh
gh workflow run ios-sim.yml --ref <branch>
gh workflow run ios-sim.yml --ref <branch> -f claude=true
gh workflow run desktop-linux.yml --ref <branch> -f claude=true -f backend=true -f release=true
gh workflow run android-emu.yml --ref <branch> -f claude=true
```

A newer run of a workflow on the same branch cancels the older one.

Each run uploads the app it built, for manual tests, as an artifact kept 14 days: `ios-sim-app` (SimpleX.app.tar.gz, for the iOS simulator on an Apple-silicon Mac), `desktop-app` (desktop-app.tar.gz, for Linux x86-64) and `android-app` (the debug APK, arm64-v8a only), with `armv7a` also `android-app-armeabi-v7a` (the debug APK, armeabi-v7a only, installed beside the released app as SimpleX Debug). The run's page lists it under Artifacts; `gh run download <run id> -n <artifact>` downloads it.

`scripts/ci/wait-runs.py [<commit>]` waits until every run for a commit, HEAD by default, has completed, then prints each run and the jobs that did not succeed. If the commit has no runs, it waits for the first one, without a time limit.

An agent that runs these workflows in a fork follows [app-tests-agent.md](app-tests-agent.md).

## How long a run takes

| Run | iOS | Desktop | Android |
|---|---|---|---|
| Scripted test, builds reused | about 25 min, plus the wait for a macOS runner, which the team's builds share (minutes to an hour) | about 15 min | about 11 min |
| The core rebuilt, after Haskell changes | 30–45 min more | about 25 min more | about 27 min more |
| With the test backend | 20–45 min more when it is rebuilt, then about 10 min to start | about 30 min more when it is rebuilt, then a few minutes to start | as desktop, whose backend it shares |
| With Claude on the smoke plan | 10–15 min more | about 4 min more | about 5 min more |

## The Claude steps

They need the GitHub environment `app-sim-claude` with the secret `CLAUDE_CODE_OAUTH_TOKEN`, a Claude subscription token. The job references the environment only when the run asks for Claude, and runs the Claude steps last, after the scripted test. The environment's branch rule alone decides which branches may use it: on a branch it doesn't allow, a run that asks for Claude fails at the job's environment check, before the scripted test. Each run spends the subscription's usage limits; the job summary gives its tokens and cost estimated at API prices.
