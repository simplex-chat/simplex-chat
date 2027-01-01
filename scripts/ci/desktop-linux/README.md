# Desktop app CI on Linux

`.github/workflows/desktop-linux.yml` runs the Kotlin and desktop steps of the Linux apps job (`.github/workflows/linux-apps.yml`): it builds the desktop app from the branch on a GitHub runner (Ubuntu 24.04), starts it twice in Debian 13 with Mesa's OpenGL ([OpenGL](#opengl)), runs its JVM tests (`:common:desktopTest`), and drives the app on a virtual display: onboarding to the chat list, then the chat list with the toolbar at the bottom (the default) and at the top. On request it also runs Claude Code driving the same path, a test backend, and the latest release as a baseline.
After the build, it tests the app's JNI library with the JVM's checks ([JNI library](#jni-library)).
The smoke test also checks the update channels and UI updates ([Scripts](#scripts)).

## Running it

build.yml runs these steps in the Linux apps job for the pull requests of its scopes
([app workflows](../README.md#app-workflows));
by hand, on any branch, as [Starting a run](../README.md#starting-a-run) says.

Every run takes the core library built from the branch's own Haskell code, and builds the backend when it's asked for. The core library, `desktop-core-linux-x86_64-<hash>`, is kept in the Actions cache under a hash of `src/**`, `cabal.project`, `simplex-chat.cabal`, `PRIVACY.md` and `scripts/desktop/build-lib-linux.sh`: Linux core of `build.yml` saves it whenever it builds the library, also on every push to master and stable, and the job restores it. In a `build.yml` run that changes the core, the job waits until Linux core of the same run has saved it; otherwise, when the cache lacks it, the job builds it with `build-core.sh` and saves it. The backend is reused only as an artifact of the same branch named after a hash of its sources (30 days): `src/**`, the CLI's and the directory's sources, `cabal.project`, `simplex-chat.cabal` and its build script. So a branch that changes core and app code together tests both.

## Steps

| Steps | Do | Time |
|---|---|---|
| Kotlin tests | `:common:desktopTest` with the snapshots, and the desktop and Android compilations and Android unit tests that `build.yml` runs | 6.5–8.5 min |
| desktop core | restored from the cache, waited for, or `scripts/desktop/build-lib-linux.sh` via `build-core.sh` | built: about 24 min |
| desktop app | the app (`:desktop:createDistributable`) with the VLC bundle of `scripts/desktop/prepare-vlc-linux.sh`, `jni-test.java`, `opengl-test.sh`, `smoke-test.sh` | build 0.4 after the Kotlin tests, 4.5 without them, OpenGL test 1.7, smoke test 3.3–5.2 |
| UI updates | the app's jars with the next build number, staged by `ui-update.py` in the smoke test | build 2.4, cases about 13 |
| Claude (opt-in) | after the smoke test: the distributable at the first screen with new app data, then Claude Code drives it | about 4 min, Claude 3 |
| backend (opt-in) | `build-backend.sh`: `simplex-chat`, `simplex-directory-service`, and `smp-server` from the simplexmq commit `cabal.project` pins | about 30 min, skipped when reused |
| release (opt-in) | the latest release's .deb for this Ubuntu, onboarding only, to tell a branch's failure from the runner's | 1.5 min |

Queueing for a runner adds from under a minute to 20 minutes. Results are artifacts: `desktop-smoke-test` (numbered screenshots, the text OCR read from each, `steps.log`, `checks.txt`, `app.log`), `desktop-test-report`, `desktop-snapshots` (below), `desktop-opengl-test` ([OpenGL](#opengl)), `desktop-claude-test`, and the backend's logs; `desktop-app`, the distributable for manual tests, is kept 14 days. The job summary lists the checks, the desktopTest results and the Claude usage.

## Scripts

- `ui`: the UI driver. Compose for Desktop has no accessibility tree on Linux, so it finds text on screenshots by OCR (tesseract) and acts with xdotool on an Xvfb display. `ui` alone prints its commands: start (with app settings), shot, text, find, wait, click, right-click, click-text, scroll, type, key, avatar (a profile image's colour), ink (a text's height), do (several in a row), stop. `screen-text.py`, `screen-colour.py` and `screen-ink.py` are its helpers.
- `smoke-test.sh <app dir> <out dir> [start|onboarding|setup|backend]`: the scripted cases;
  the default is onboarding, a local group, both layouts,
  and `tests/fixtures/test.jpg` and `logo-large-rgba.png` picked in the file dialog, resized by the core, previewed and sent in the group.
  Between the layouts, a 1-time link: the subscription indicator's percentage, shown with the setting
  `ShowSubscriptionPercentage` and read by OCR, reads 100% within 30 s of it and not before.
  The app starts with `AppUpdateNoticeShown` and `LANoticeShown`, as with the link's chat the list has four chats,
  and the app would show its update and SimpleX Lock notices over the chat list at the next start.
  `setup` also creates a local group and makes the test SMP server the app's only names server;
  `backend` does that, connects to the seeded name, and goes on as the default case after the local group.
  The default case also checks:
  - update channels: Alpha is offered only while "Allow alpha builds" is on in Developer tools,
    and turning it off resets the channel to Stable; `ui start` sends the app's HTTPS requests to a closed proxy port,
    so its update checks fail at every run, whatever releases GitHub has;
  - UI updates, with `UI_UPDATE_JARS` (the job's jars with the next build number) and `UI_UPDATE_KEY_FILE`:
    updates staged by `ui-update.py` run after a restart, and are confirmed, marked failed or removed.
- `ui-update.py <app dir> <jars dir> <key> <build number> <update dir> [--without <entry>]`:
  stages the jars as a UI update, as the app stages a downloaded one: `ui.json` and its signature.
- `jni-test.java <libapp-lib.so> <image>`: each function of the app's JNI library that takes strings,
  a null string, and the functions of the core's model ([JNI library](#jni-library)).
- `opengl-test.sh <app dir> <out dir>`: two starts of the app with Mesa's OpenGL, in a Debian 13 container ([OpenGL](#opengl)).
- `backend.sh start <tar.gz> <dir>` / `stop <dir>`: the test backend, below.
- `claude-test.sh`, `claude-test.md` (the prompt), `claude-scope` (whether the prompt uses the test backend, and optionally the session's turns and budget), `claude-guard.py`, `claude-usage.py`: the Claude steps.
- `build-core.sh`, `install-core.sh`, `build-backend.sh`, `earlier-run.sh`, `release-app.sh`, `test-summary.py`: builds, reuse and reports.

## JNI library

The step "Test JNI library with -Xcheck:jni and NMT" runs `jni-test.java` in Java's source-file mode with the job's JDK
and the options `-Xcheck:jni` and `-XX:NativeMemoryTracking=summary`.
The program loads the distributable's `libapp-lib.so`, as the app does, starts the core's runtime (`initHS`)
and opens a new database.
It then calls each function of the library that takes strings, and `chatJsonLength` with a null string,
for which the core receives an empty string.
It observes the cell of the subscription totals with `chatModelObserve` before the chat and its model start,
by `/_start main=on` and `/_model on`,
waits with `chatModelWait` for the wake of the writer's first write, reads the totals from the buffers returned by
`chatModelPassBegin`, and reads them again in the zone of a remote host:
a second database is opened as a phone, which the first core controls through a remote session,
and the totals are read until a read carries the zone of that host.
After the session and the phone's chat are stopped, it calls the model's other functions, then stops the chat.
Its class has the package and the JVM class name of the app's CoreBindings.kt, `chat.simplex.common.platform.CoreKt`,
as the names of the library's functions contain them.
When a string is released through a call that the JVM's checks reject, the JVM ends the program with a fatal error,
and the step fails. The step is limited to 5 minutes.

## OpenGL

The step "Start desktop app with OpenGL on Debian 13" runs `opengl-test.sh` in a `debian:trixie` container, with the distributable, Xvfb and Mesa's llvmpipe. The app starts twice with one home directory, for 40 s each, as the crash without the hidden zstd symbols (`package zstd` in cabal.project) occurs only at the second start, when Mesa's shader cache exists in that directory. The step fails when the app stops within 40 s, and prints the crashing frame and thread from the JVM's crash report, or when the last renderer info in the app's log names a graphics API other than `OPENGL`. With `-Dskiko.hardwareInfo.enabled=true`, a renderer info is printed by skiko for each graphics context, also after a fallback to software rendering. For each start, skiko's renderer info is printed in the job log: the graphics API, the vendor and the renderer's name. The step is limited to 5 minutes. The artifact `desktop-opengl-test` holds the app's logs and crash reports.

- skiko renders with software when the OpenGL renderer is named `llvmpipe` (`notSupportedAdapters` in skiko's GraphicsApi.jvm.kt); Mesa's option `force_gl_renderer`, set in the environment, renames it.
- The distributable loads the system's libcrypto.so.3, as the .deb does; Debian 13's requires libzstd.so.1, which is then loaded with the core's libraries.
- The smoke test renders with software (`-Dskiko.renderApi=SOFTWARE` in `ui`).

## Snapshots

`:common:desktopTest` runs `SnapshotTest` (`apps/multiplatform/common/src/desktopTest/kotlin/chat/simplex/app/SnapshotTest.kt`). It renders each preview listed in `previewScenes` with Compose's `ImageComposeScene`, 402 dp wide at density 1, one pixel per dp, as tall as the preview's content up to 874 dp, so a preview that fills any height is 874 pixels tall. It renders the light and dark themes without a wallpaper, over the theme's background, and keeps the fourth frame, 3 s of frame time after the first. The scene's coroutine context sets the animation duration scale (`MotionDurationScale`) to 0, so each animation ends at its first frame and a spinner is drawn the same in every run. As the app does for its screens, the test provides an `AppBarHandler` (`LocalAppBarHandler`), the window state (`simplexWindowState`, sized as the scene) and the app bar height in pixels (`AppBarHandler.appBarMaxHeightPx`, which `AppScreen` sets), and restores the height when it finishes. Each preview is rendered at the default font size; the chat item previews (package `views.chat.item`) also at 1.4 and 1.5, the two largest values of the desktop app's font size setting.

`everyPreviewIsRendered` reads the Kotlin sources of `commonMain` and `desktopMain` without comments, and fails when a `@Preview` function is missing from both `previewScenes` and `previewsCallingCore`, or when either names a function absent from the sources; a scene is named `<file>.<function>`. `previewsCallingCore` lists the previews whose layouts validate names or descriptions with the core library (`chatValidName`, `chatJsonLength`), which the test JVM does not load, so they are not rendered. The previews of `androidMain` and of the Android app module are left out too, since they use Android APIs.

The test runs in UTC and en_US (the JVM's default `TimeZone` and `Locale`), and replaces the theme overrides with ones without a wallpaper. It sets the app's theme and font size for each render, sets the density scale, the one-hand UI, the chat toolbar position, the message shape, the media blur and the bars' blur and opacity to their defaults, and restores these settings and defaults when it finishes. Before each render it clears the terminal's items, which previews that send commands to the core add with the time they are sent, so that `PreviewTerminalLayout` shows an empty terminal. Previews show `previewDate` (`ChatItemView.kt`) in place of the current time, and `PreviewSettingsLayout` shows version 7.1 (172) in place of the build's version, so a version bump changes no render. The test provides `LocalFixedQRCode` (`QRCode.kt`) with the bitmap that `qrCodeBitmap` draws for a short address link in the theme of the render, so every QR code draws this bitmap.

The images go to `SNAPSHOT_DIR`, otherwise to `apps/multiplatform/common/build/snapshots`, as PNG files named `<file>.<function>-<light|dark>-font-<100|140|150>.png`, with `index-desktop.json` listing each file's scene, theme, font scale, and pixel width and height. The job sets `SNAPSHOT_DIR` to `snapshots/` of the artifact `desktop-snapshots`, then the step "Compare desktop snapshots" runs `scripts/ci/snapshots-compare.py` with the references in `apps/multiplatform/common/src/desktopTest/snapshots`, as the iOS workflow does ([iOS](../ios-sim/README.md), "Snapshots"): a missing, extra or resized render, or a pixel beyond the tolerance, fails the step, and the diff images go to `snapshots-diff/` of the same artifact.

`scripts/ci/snapshots-remote.py desktop record|check [branch]` starts `desktop-linux.yml` on a pushed branch, waits for the run and downloads `snapshots/` and `snapshots-diff/` of its `desktop-snapshots`: `record` replaces the PNG files in `apps/multiplatform/common/src/desktopTest/snapshots` with the run's renders, for review and commit; `check` prints the files that failed the run's comparison.

## The test backend

`backend.sh` starts, on the runner, with CLI peers:

- a chat relay (`--relay --headless`) and a directory service on the preset servers;
- a group `ci_group` and a channel `ci_channel` with letter avatars as large as the apps make them (`avatar`), registered and approved by the admin `ci_admin`, and found by a new user who sends the directory "ci seed";
- an SMP server on 127.0.0.1:5223 whose `[NAMES]` section asks `names-resolver.py`, and a contact `ci_contact` whose address it resolves as `seeded.testing`, checked with a connect plan from another client.

It writes the directory's address to `<dir>/directory-link` and the SMP server's to `<dir>/names-server`. The app reaches the names server only with private routing set to unknown servers (`ui start … NetworkSMPProxyMode=Unknown`), since the preset proxies can't reach 127.0.0.1, and with the test server's receiving role off: a directory can't answer requests whose reply queue is on it.

## The Claude steps

They need the GitHub environment `app-sim-claude` with the secret `CLAUDE_CODE_OAUTH_TOKEN`, a Claude subscription token; the job references the environment only when the run asks for Claude, and checks out without persisting its GitHub token. Which branches may use it is decided only by that environment's branch rule in the repository settings: on a branch the rule doesn't allow, a requested Claude run fails at the environment check. They run after the smoke test, on the job's distributable with new app data, one run per branch at a time. Before Claude starts, the job copies two images from `tests/fixtures` to `images` in Claude's working directory, for the prompt's image part. The token goes only to the step that runs `claude`; `claude-test.sh` passes it to the `claude` process alone, and every `ui` call unsets it too. The job starts the test backend when `claude-scope` says `backend: yes`; a run that asks for Claude must then ask for the backend too, or the step "Claude scope" fails. On master it says `no`, since this prompt doesn't use the backend. The job installs Claude Code at the version the iOS workflow pins too, and runs `claude-haiku-5-5` with the turns and budget `claude-scope` sets (`--max-turns 60` and `--max-budget-usd 3` unless it sets `max-turns:` or `max-budget-usd:`) and the iOS sessions' other flags (`--restricted`, `--permission-prompts none`, `--effort high`). Its Bash runs only single `ui` commands (`claude-guard.py`, a PreToolUse hook: Claude Code runs read-only commands without asking in every permission mode). Before anything the session wrote is printed or uploaded, `claude-test.sh` checks it for the token; if it's there, the output, transcript, Claude Code's stderr and the guard log are deleted and the job fails. It passes when Claude's final message ends with `CLAUDE-TEST: PASS`; `report.md`, the transcript, the guard's log and `claude-usage.json` are in `desktop-claude-test`.

## Cost

The runners are free for this public repository. A Claude run spends the subscription's usage limits, which interactive sessions share: Haiku 5.5 does this smoke path in 15 to 30 turns, 0.01 to 0.02 USD estimated at API prices (Claude Code's estimate, not a bill on a subscription).
