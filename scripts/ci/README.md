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
| reduced build | ubuntu-22.04 x86_64<br>for a core change: ubuntu-24.04-arm aarch64, the picture tests and the aeabi check | for a sandbox change: [sandbox-sanitizers](#sandbox-sanitizers) |
| ready pull request, merge queue | ubuntu-24.04 x86_64<br>for a core change: ubuntu-24.04-arm aarch64, the picture tests and the aeabi check | for a core change: the simulator core in the macOS job, armv7a<br>for a sandbox change: [sandbox-sanitizers](#sandbox-sanitizers) |
| push to master or stable in simplex-chat/simplex-chat | ubuntu-22.04 and 24.04, x86_64 and aarch64 | build-macos, the simulator core, the Nix iOS cores for ios-core |

On a push to master or stable in a fork, the release steps and tests are skipped; build-linux runs on ubuntu-22.04 x86_64 and on ubuntu-24.04-arm aarch64 and saves the -O0 build caches, and on master the Docker image caches, that the fork's dispatches restore.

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

The jobs that build the core check out the submodules recursively with scripts/ci/submodules.sh,
without wabt's testsuite, gtest, ply, wasm-c-api and uvwasi and simde's munit, which the module's build does not use,
and the Nix builds check out every submodule recursively and build the flake as `.?submodules=1`, which reads them from the checkout:
libtiff from gitlab.com and skcms from skia.googlesource.com, the others from GitHub,
libwebp, wabt and mozjpeg from their forks in simplex-chat, which hold our changes as commits,
and mozjpeg as the submodule of hs-jpeg-turbo;
the jobs also check out its libspng, whose test images the test suite reads, and its miniz.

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
| `bench` | `false` | `true`: the build at -O2, then [picture-bench](#picture-benchmark) in build-linux on ubuntu-22.04 x86_64 and ubuntu-24.04-arm, without the iOS simulator and sandbox-sanitizers |
| `bench_macos` | `false` | with `bench`: also picture-bench in build-macos on macos-latest aarch64, which uses paid minutes, without the macos-15-intel build and the macOS tests |
| `bench_arm` | `false` | `true`: the job picture-bench-arm builds at -O2 and runs picture-bench on an ubuntu-24.04-arm runner; maybe-release skips the check of changes, so the dispatch runs no other build or test job |
| `bench_quality` | `false` | with `bench_arm`: in place of the sends, picture-bench prepares the pictures of scripts/ci/picture-quality.tsv, downloaded from Wikimedia Commons and checked by SHA-1, with master's pipeline and the branch's: the largest picture without a size limit, the picture sent within 261120 bytes and the preview within 14000 characters; scripts/ci/picture-quality.py scores each against the source resized by Lanczos with SSIMULACRA 2 of libjxl v0.11.1, and writes the tables and the bytes to the job summary |
| `bench_previews` | `false` | with `bench_arm`: in place of the sends, picture-bench prepares the preview within 14000 characters of each picture of scripts/ci/picture-quality.tsv and of 7 generated ones, opens it as received with `previewLimits` (header, open and frame, 3 rounds each), writes the times to the job summary, and fails when a preview is refused |
| `bench_cc` | empty | with `bench` or `bench_arm`: C options, such as `-O3`, for one more run; each becomes an `-optc` option in simplex-chat's `ghc-options` in cabal.project.local, after the package's own `cc-options`; module.c is touched, as Cabal recompiles a C source only when it is newer than its object, and the job prints the `-optc-O` options of its compile, and the sizes of module.o and of the library's archive before and after |

A newer dispatch on the same branch cancels the unfinished jobs of the older one.

Results:
- Run and jobs: `GET /repos/<owner>/simplex-chat/actions/runs?head_sha=<commit>&event=workflow_dispatch` returns the run id; `GET /repos/<owner>/simplex-chat/actions/runs/<run id>/jobs` returns each step with its start, end and conclusion.
- Job log: `GET /repos/<owner>/simplex-chat/actions/jobs/<job id>/logs` returns a redirect to a text file, valid for 1 minute (https://docs.github.com/en/rest/actions/workflow-jobs#download-job-logs-for-a-workflow-run). The test summary is printed as "Finished in N seconds" and "N examples, N failures".
- Generated files: `GET /repos/<owner>/simplex-chat/actions/runs/<run id>/artifacts` lists an artifact `generated-files-<job>` for each job in which a test changed a tracked file or wrote a new file in tests/fixtures (step "Check generated files"). It holds generated-files.patch, which `git apply` applies to the tested commit.

#### Picture benchmark

The benchmark `picture-bench` of simplex-chat.cabal (tests/PictureBench.hs) times sending and showing pictures:

- master's send: two decodes and resizes, to the file of at most 261120 bytes and to the preview data URI of 14000,
  by master's code kept in tests/Simplex/Chat/Image.hs, as the apps call `chat_resize_image_file` and
  `chat_resize_image_file_uri` on master;
- the branch's send: one `chat_prepare_image` call;
- the branch's show: `chat_image_open` of a picture from others within 1080 × 1920, then its frame.

The pictures: five generated at the start, a 4320 × 4320 baseline JPEG, the same photo as a CMYK JPEG
with a CMYK profile of 9 grid points per ink, a 4032 × 3024 progressive JPEG,
a 5120 × 2880 PNG screenshot and a 2000 × 2000 PNG with alpha, and three of tests/fixtures: test.jpg (1280 × 720,
140 KB), logo-large-rgba.png (1630 × 466, 29 KB) and preview-issue1.png (1200 × 600, 83 KB).
A picture that master cannot decode is shown only, in a second table:
the 2048 × 396 lossless WebP of the libwebp submodule, webp_js/test_webp_wasm.webp (1.3 MB).
Each send is timed in 7 rounds after 2 warm-up rounds, master's and the branch's alternating,
and each in a child process for its peak RSS, with the apps' RTS options `-A4m -kc4k -xn`:
VmHWM on Linux, where `ru_maxrss` keeps the parent's peak across `fork` and `exec`, and `ru_maxrss` on macOS.
The table is written to the job summary.
An A/B of a library change compares tables of one runner, with the library's commit before and after the change,
as the runners of one label differ in speed.

Local, after `cbits/media-sandbox/tools/prepare.sh`: `cabal bench picture-bench`, which writes picture-bench.md.

### Scopes

The reduced build runs build-linux for every scope except ios and ios-core,
build-linux on ubuntu-24.04-arm (aarch64) and test-postgres for core,
and the macOS job for ios, ios-sim and, on a dispatch, ios-core.
Both builds run Linux apps for kotlin, android, desktop-linux and a core change (`CORE_SOURCES` of packages_release.py),
armv7a for android, and the two sanitizer jobs for sandbox-sanitizers.

#### core

- Globs: `BUILD_CHANGES["haskell"]` in packages_release.py.
- CI, in build-linux:
  - Docker image (step "Build and cache Docker image"), from the image cache that a push to master saved in the current week or the week before;
  - caches (the steps "Restore ... from cache");
  - the module of the picture sandbox generated by cbits/media-sandbox/tools/prepare.sh, then `cabal build -j --enable-tests --ghc-options=-O0` (step "Build CLI"); the library build of the job reuses the module, as prepare.sh generates nothing for the same committed sources;
  - the store service web app, `npm ci` and `npm run build` in apps/simplex-store-service/web with Node.js 22, for the test "serves the built web app" (step "Build badge web app for tests");
  - simplex-chat-test with the selected tests (step "Run tests"), 8 at once (`--jobs=8`), each attempt limited to 35 minutes by `timeout`; an attempt that reaches the limit fails, and "Attempt <n> timed out." is printed;
  - on ubuntu-24.04-arm (aarch64), in the runs for a pull request, the merge queue and a dispatch,
    in the reduced build and in the full matrix:
    the same build, from the -O0 build directory that a push to master or stable saves on that runner,
    in simplex-chat/simplex-chat or, for a fork's dispatches, in the fork, then `/Media sandbox/` and `/Image resize/` (matrix field `tests`) in place of the `ci-tests` block.
    Each picture prepared through the sandbox must have the format, size, dimensions and SHA-256 digest
    of its row in `preparedDigestTable` of tests/ImageTests.hs, the same on every platform that runs these tests;
    master's pipeline is compared only on the pictures that both refuse (`testRefusedAsMaster`).
    Then the conversions of cbits/media-sandbox/aeabi.c are compared with GCC's for armv7 (matrix field `aeabi_check`):
    gcc-arm-linux-gnueabihf and qemu-user are installed in the build container,
    and cbits/media-sandbox/tools/aeabi-check.c is compiled for armv7 and run under qemu-arm.
    Each conversion must equal GCC's at 0, ±1, the powers of two, the extremes of int64 and uint64,
    the rounding boundaries and random values within the range of the result;
    NaN must give 0, and an infinity the extreme of its sign;
  - step "Check generated files": it fails if a test changed a tracked file or wrote a new file in tests/fixtures, and uploads the change as artifact `generated-files-<job>`. The tests "verify and overwrite schema dump", "verify and overwrite query plans" and the "generate ..." tests of the API docs overwrite their files, so a stale file fails here even when the test passes on retry.
- App test fixtures: core tests write the core's responses and events that the app tests use to tests/fixtures/api (`/names tests/` to tests/fixtures/api/names; `/contact via address/`, `/should validate link type/` and `/reject contact and notify the sender/` to tests/fixtures/api/connect; `/updated item event has the previous item/`, `/should send updated item with mentions added and removed by edit/`, `/mark call invitation missed when the caller ends the call/`, `/update as new shows the item last and unread/`, `/silent update as new/` and `/live message recorded for the apps/` to tests/fixtures/api/updates; `/call invitations recorded for the apps/` to tests/fixtures/api/calls; `/record upload/`, `/send and receive small standalone file with extra information/` and `/cancel receiving file before accepting it/` to tests/fixtures/api/files; `/silent, high priority and raised messages recorded for the apps/` to tests/fixtures/api/priority; `/app fixtures:`, `/should prevent removed member with notice from re-joining/` and `/blocked pending member can't be accepted/` to tests/fixtures/api/bans; `/chain addresses in a received message/`, `/chain addresses in group messages are signed/` and `/should sign as-channel post with a chain address/` to tests/fixtures/api/chain-addresses; `/phone link/`, `/received links/` and `/should deliver channel web page to subscribers/` to tests/fixtures/api/links; `/should refuse pending migrations without applying them via C API/` to tests/fixtures/api/migrations; `/start chat recorded for the apps/` to tests/fixtures/api/database); every recording is written, and the run fails after all tests when one differs from the committed file, listing each one; hspec reports that failure under the last test of the run, such as "verify and overwrite query plans"; the rewritten files are committed, and the kotlin and ios scopes run for them.
  - `/read more recorded for the apps/` writes to tests/fixtures/api and tests/fixtures/api/updates.
  - `/previews recorded for the apps/` writes tests/fixtures/api/previews.json, for the iOS previews.
  - `/media sizes recorded for the apps/` writes tests/fixtures/api/media.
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
  cbits/media-sandbox/tools/prepare.sh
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
  with the core's responses from tests/fixtures/api/previews.json ([ios-sim README](ios-sim/README.md), "Snapshots")
  and the previews' pictures decoded by ImageIO in place of the core's picture sandbox.
  A render that differs from its reference fails the job; the renders and diffs are uploaded as `ios-snapshots`.
- Local, on macOS: `scripts/ci/ios-stub-libs.sh`, then the commands of these steps.

#### ios-core

- Globs: `BUILD_CHANGES["ios-core"]` in packages_release.py:
  the Nix files (flake.nix, flake.lock, scripts/nix/**), cabal.project and simplex-chat.cabal,
  which set the C code of the iOS core and its compiler flags, and cbits/media-sandbox/**, the picture sandbox's C code in that core.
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
- Local, on an Apple-silicon Mac with Nix 2.23 or later:
  ```sh
  git submodule update --init --recursive
  nix build '.?submodules=1#hydraJobs.aarch64-darwin."aarch64-darwin-ios:lib:simplex-chat"' '.?submodules=1#hydraJobs.aarch64-darwin."aarch64-darwin:lib:simplex-chat"'
  ```

#### app workflows

- Globs: `BUILD_CHANGES["android"]`, `["desktop-linux"]` and `["ios-sim"]` in packages_release.py: each workflow file, the reusable workflow of its job and its scripts in scripts/ci, without their README; for android also `scripts/ci/desktop-linux/earlier-run.sh`, which the Android steps run, the Nix files (flake.nix, flake.lock, scripts/nix/**) and cabal.project, which change the Android core; for desktop-linux also cabal.project, which sets the build of the C code in the core's dependencies, such as the hidden symbols of zstd ([OpenGL](desktop-linux/README.md#opengl)); for ios-sim also cbits/media-sandbox/**, the picture sandbox, whose `PictureSandboxTests` run in the app's process only in the macOS job's snapshot tests with the core.
- CI: build.yml runs each app job as a reusable workflow on one runner, with the inputs off;
  each reuses the cores and backends of earlier runs of the branch, also of a pull request from a fork.

  | Job | Runs for | Steps |
  |---|---|---|
  | `linux-apps` (ubuntu-24.04) | kotlin, android, desktop-linux, a core change (`CORE_SOURCES`) | Kotlin tests and desktop snapshots; the desktop app with its OpenGL check, the desktop picture tests with the core and the smoke test; the Android arm64 core and app in the emulator, with the picture sandbox tests; on a push to master or stable, Kotlin alone |
  | `android-armv7a` (ubuntu-24.04) | android; a core change in the full matrix | the 32-bit core and app on the API 30 emulator, with the picture sandbox tests |
  | `ios` (macos-26) | ios, ios-sim; ios-core on a dispatch or a push; a core change in the full matrix; a push to master or stable | [ios](#ios) for ios; the simulator core, the app, its smoke test with images and the snapshot tests other than the previews, `PictureSandboxTests` among them, for ios-sim, a core change and a push; the Nix iOS cores for ios-core |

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

#### sandbox-sanitizers

- Globs: `BUILD_CHANGES["sandbox-sanitizers"]` in packages_release.py:
  - cbits/media-sandbox/**: the picture sandbox, its submodules with their test images, and the harness in tools;
  - tests/fixtures/*.jpg, tests/fixtures/*.png, tests/fixtures/gif/*.gif and tests/fixtures/webp/*.webp: the other test images that the harness replays;
  - scripts/ci/submodules.sh and .github/workflows/build.yml, which check out and run them.
- CI: the two jobs `sandbox-sanitizers` of build.yml on ubuntu-24.04, one per memory mode (matrix field `memory`),
  in the reduced build and in the full matrix, except on a dispatch with `bench`:
  the submodules checked out by scripts/ci/submodules.sh,
  then `cbits/media-sandbox/tools/sanitize.sh 0 <memory>` (step "Build the sandbox with ASan and UBSan and replay the test images"):
  the module generated, the host and the module compiled by clang with ASan and UBSan
  into the replay and the libFuzzer target of tools/fuzz.c,
  and the test images replayed through header reads, decodes and prepares, under othersLimits and previewLimits:
  - `bounds`: the memory of 32-bit builds, allocated by calloc, grown by realloc and checked by bounds (`WASM_RT_USE_MMAP=0`);
  - `guard`: the guard pages of 64-bit builds, with the host's SIGSEGV and SIGBUS handlers in place of ASan's,
    from a checkout whose `.git` files and directories are removed first (step "Remove the git metadata"),
    as in the images of the store service, support-bot-light, the support bot and the calculator bot, which CI does not build:
    there prepare.sh's git commands fail, and it builds wasm2c and generates the module at each call.

  The replay prints how many header reads, decodes and prepares succeeded.
  A sanitizer report fails the job, and so do fewer decodes than `MIN_DECODED` of sanitize.sh, the decodes of these images.
  The harness's fuzzing runs only outside CI.
- Local, on Linux with clang, or the compiler of `SANITIZE_CC`: `cbits/media-sandbox/tools/sanitize.sh 0 bounds`;
  without a memory argument it builds both, and a number of seconds in place of 0 also fuzzes from the test images
  for that time in each build, writing each input that libFuzzer reports to cbits/media-sandbox/generated/sanitize/crashes.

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

#### relay

- Globs: scripts/relay/**.
- CI, in build-linux, for a change of these files,
  and not at a push to master or stable (`CHANGED_ONLY_SCOPES` in packages_release.py):
  `scope-tests.sh relay` (step "Test changed scopes"), the steps of docs/CHAT-RELAY.md, "Run with Docker":
  - .env made from .env.example, with `RELAY_OWN_SERVER_DOMAINS` set;
  - the image built by `docker compose build`, from the commit of `CHAT_REF` in the Dockerfile;
  - the containers started by `docker compose up -d`; the relay creates its address on a preset SMP server.
  The test passes when the address is written to out/relay-address.txt within 5 minutes,
  and the relay container runs 30 seconds later without a restart.
- Outside dependencies: the Docker Hub images docker/dockerfile (the Dockerfile's syntax line), ubuntu, debian,
  postgres and burningalchemist/sql_exporter, the Ubuntu and Debian package archives, ghcup and its downloads, Hackage,
  GitHub (simplex-chat and the repositories of its cabal.project) and a preset SMP server.
- The image is built from the pinned commit, not from the branch:
  a pull request that adds a relay option to both the core and entrypoint.py fails this test
  when the test passes the option, so a `RELAY_*` variable that adds an option is also set in scope-tests.sh,
  and the entrypoint change goes in the later pull request that moves the pin.
- Local: `scripts/ci/scope-tests.sh relay`, with Docker and sudo;
  it writes .env and out/ in scripts/relay, and /var/www/relay-web-channels.
  With the Compose project relay-test (`COMPOSE_PROJECT_NAME`),
  the test's volume and network are separate from a relay's;
  the containers have the relay's fixed names, so `up` fails while a relay's containers exist on the machine,
  and `docker compose build` replaces the image chat-relay:latest.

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
| `armv7a` | — | — | also the core library and the app for 32-bit Arm (armeabi-v7a), with the scripted test on API 30, without images, then the picture sandbox tests in the same emulator |
| `bench` | — | also the time and memory of pictures shown through the core against master's decoders, in the job summary | also the time and memory of pictures shown through the core against master's decoders, in the job summary |
| `profile` | — | also the core's open, frame and close of a preview and of test.jpg at its full size timed, and of the preview profiled with perf and bpftrace, in the job summary | also the same calls timed in the emulator, also pinned to its fastest and slowest CPUs, with simpleperf; the harness and the core as the artifact `android-picture-profile`, and the app with its test APK as `android-bench-apps`, for a device |
| `bench_cc` | — | — | with `bench`: also a core with these C options for simplex-chat, such as `-O3`; the times of sending and showing pictures with it, after the default's, in the same emulator; the APKs as the artifact `android-bench-apps` |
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
