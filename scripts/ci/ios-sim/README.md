# iOS app in the simulator on GitHub's runners

`.github/workflows/ios-sim.yml` runs the steps of the macOS job (`.github/workflows/ios.yml`) that build the core library and the iOS app from the branch's code on a macOS runner, start the app in an iPhone 17 simulator, and drive it through onboarding to the chat list with a scripted smoke test; the smoke test (`images`) then turns off the encryption of local files, creates a group and sends `tests/fixtures/test.jpg` and `logo-large-rgba.png`, each added to the photo library, picked, resized by the core, previewed and sent, and checks the pixel size of each sent file with `sips`. Before onboarding, the smoke test compiles `nse-init.c` against the app's SimpleXChat framework and runs it in the simulator with `xcrun simctl spawn`: it calls `haskell_init_nse`, with which the notification service extension starts the core, and the test fails unless the call returns, as an RTS exits at an option it does not know; it then prints the RTS's `keepCAFs`, 1 when `--keep-cafs` is on. A push sent with `xcrun simctl push` does not start the extension in the simulator of this workflow (no process of the extension within 60 s, iOS 26.5). On request it also runs a Claude session that follows a device test plan, and a test backend (relay, directory, names server, contacts) for tests that need servers and peers.

## Running it

build.yml runs these steps in the macOS job for the pull requests of the ios-sim scope, for a core change
in the full matrix and on pushes to master or stable ([app workflows](../README.md#app-workflows));
by hand, on any branch, as [Starting a run](../README.md#starting-a-run) says.

Results: the job log, its summary (Claude's usage) and the artifacts `ios-sim-smoke-test` (a screenshot, a 1000-px view and an accessibility tree per step, the app log), with `previews` `ios-snapshots` (the renders in `snapshots/`), `ios-sim-backend-logs` and `ios-sim-claude-test` (the Claude steps' smoke test in `smoke-test/`, and per session: `prompt.md`, `report.md`, `shots/`, `transcript.jsonl`, `usage.json`). Read them with `gh run view <id> --log` and `gh run download <id> -n <artifact>`.

## How long it takes, what it costs

- The job, in its steps "Artifact names" to "Choose builds" (10 s), reads what the run asks for, names the core library and the backend after their sources, `hashFiles` over the Haskell sources, `cabal.project`, `simplex-chat.cabal` and the build script, and reuses an artifact of the same name that an earlier run of the same branch uploaded (30 days). So every run builds the core library, and the backend when asked, from the branch's own Haskell code, and rebuilds only when those sources change.
- It then builds what no earlier run built, and uploads it for later runs: `build-core.sh` (30–45 min) builds `lib:simplex-chat` with cabal and the iOS flags, as the Nix iOS build does, into the package `scripts/ios/prepare.sh` expects; `build-backend.sh` (20–45 min, only when asked) builds `simplex-chat`, `simplex-directory-service` and `smp-server`. `prepare-libs.sh` then marks the core library for the simulator (`mac2ios`). The RTS of `setup-haskell-action`'s GHC lacks the option `--keep-cafs` of the Nix build's GHC (simplex-chat/haskell.nix), so the notification service extension of this app starts its core without it: `haskell_init_nse` passes it only when the RTS defines `rtsSupportsKeepCAFs`. The Xcode build takes 8–22 min, the smoke test about 10 min, the snapshot tests with the core about 2 min, the backend start about 10 min when asked.
- The Claude steps (only when asked, after the smoke test): a new simulator with the job's build and the smoke test, about 7 min, then the sessions (the smoke plan's took 2.6 min).

A run with reused builds and no extras takes about 25 minutes plus the wait for a macOS runner. Everything, the Claude sessions included, runs on one macOS runner, so a run waits for one runner, not one per build. Hosted minutes are free for this public repository; the limit is the repository's five concurrent macOS jobs, shared with PR builds (a pull request's `build.yml` run takes at most one), so queue waits can be long. The workflow saves no Actions caches, which this repository evicts within hours and shares with `build.yml`: builds are reused only as the artifacts above, and a core or backend rebuild compiles its dependencies too.

The job runs on `macos-26`, the image with Xcode 26 and the iPhone 17 simulator; `macos-latest` moves to each new macOS and its Xcode.

## The Claude session

Its steps run last in the same job, after the smoke test: they install the job's build (also the artifact `ios-sim-app`, kept 14 days) in a new simulator, run the smoke test to reach the sessions' starting state, add the plan's images to the photo library (`tests/fixtures/test.jpg`, `tests/fixtures/logo-large-rgba.png`, and a HEIC of the first turned to portrait when `sips` can write HEIC), then one session per layout listed in `claude-scope`, with Claude Code installed from npm at the version the desktop workflow pins too. The job references the environment `app-sim-claude` only when the run asks for Claude; it holds the secret `CLAUDE_CODE_OAUTH_TOKEN` (a Claude subscription token) and admits the branches its rule allows; one run per branch at a time. Only the Claude step gets the token, and `claude-test.sh` passes it to the `claude` processes alone. The job checks out without persisting its GitHub token and installs a pinned AXe (`install-axe.sh`), since it can hold the Claude token. It starts the test backend when `claude-scope` says `backend: yes`; a run that asks for Claude must then ask for the backend too, or the step "Claude scope" fails. On master it says `no`, since the smoke plan doesn't use the backend.

Each session's final message ends with `CLAUDE-TEST: PASS`, or `CLAUDE-TEST: FAIL` and the failed cases; the step fails unless every session passes.

- `claude-scope`: whether the cases use the test backend, the model, the layouts, the cases per layout, optional entries per layout, `max-turns` and `max-budget-usd` per session.
- `device-test-plan.md`: the plan (`| ID | Do | Expect |` tables). On master it is a three-case smoke plan; a feature branch replaces it with its own and names its cases in `claude-scope`.
- `claude-prompt.md`: what any session needs to know about the app, the `ui` helper and the test backend; `claude-test.sh` adds the `ui` help, the session's cases, layout, start state and limits, the seeded backend and the plan.
- `claude-guard.py`: a PreToolUse hook that lets through only one plain `ui` command per Bash call, since read-only commands run without asking in every permission mode and Bash inherits the token. Read, Write and Edit are allowed only in the session's own directory, so a session can't change `ui` or the scripts it runs. After each session `claude-test.sh` deletes the session's files, and fails, if the token appears in them or the check for it fails.
- `claude-usage.sh`: each session's turns, duration, tokens and cost "estimated at API prices" (Claude Code's own estimate, not a bill) to the job summary and `claude-usage.json`, or why they are unknown (a session cut short before its token check is not uploaded).

Haiku 5.5 drives the app well: the smoke plan takes a few dozen turns and cents; a 50-case feature plan took 300–450 turns, 30–60 minutes and $1.1–1.7 per session, estimated at API prices. Every run spends the subscription's usage limits, which interactive sessions share.

## Driving the app: `ui`

`ui` wraps AXe (`install-axe.sh`) for scripts and for Claude: tap by label, value or point, long-press, swipe, type, paste, keys, wait for text, find, screenshots with trees, switch the layout (one-hand UI or top bar), relaunch, text size, and the backend's directory (`ui` with no arguments lists them). It needs `SIM_UDID` and `UI_OUT`, which the smoke test exports to the job. Lessons kept in its comments and in the smoke test: text fields have no label (tap them by value), the keyboard capitalizes and autocorrects (compare typed text case-insensitively), the closed user picker is always in the tree, "Cancel" clears the search field and its "Close" image doesn't, the keyboard's keys are below the screen.

## Snapshots: `snapshots.sh`

The previews are rendered only with the stub libraries: the step "Compare iOS snapshots" of the macOS job runs `snapshots.sh`,
`testPreviews` and `VoicePlaybackTests` only, on the simulator `ci-iphone` of the unit tests and its clone,
whose first start and app installation are already done; `ios-sim.yml` runs it with the input `previews`.
With the core, after the smoke test, `core-tests.sh <derived data>` runs the other tests of SnapshotTests
on the smoke test's simulator, where the chat runs, without renders.

`snapshots.sh` builds the unit-test target `SimpleX Snapshots` (`apps/ios/SimpleX Snapshots/SnapshotTests.swift`, hosted by the app) with `xcodebuild build-for-testing`, then runs it, or the tests that `SNAPSHOT_TESTS` names, after `xcrun simctl ui <udid> content_size` `large`, `extra-extra-extra-large` and `accessibility-medium`, and sets `large` back. With one simulator in `SIM_UDID`, it runs the three sizes there one after another.
With more, it runs them in parallel: the simulators split the previews at `large` (`SNAPSHOT_SHARD` of `SNAPSHOT_SHARDS`),
all but the first running `testPreviews` only,
and the last two simulators then render `extra-extra-extra-large` and `accessibility-medium`.
`testPreviews` answers the previews' core requests from `tests/fixtures/api/previews.json` (`RecordedCore`):
commands, markdown, server addresses, valid names and JSON lengths,
which the core test `/previews recorded for the apps/` records from a controller made as the app makes it,
with the app's preset operators and servers, a user and the operators' conditions accepted;
a request without a recording fails the test, naming the request.
Before the previews, it loads from the same recording the state that the app has once its chat started
(operators and conditions, users, chats, notification token, the badge purchases checked),
sets the chat running and the network to wired,
and sets what the first start and onboarding set: a database passphrase in the keychain,
contact deletion `notify` and the file encryption indicator off, each restored after the test.
The test hosts each preview listed in `previewScenes()` (the `previews` of a `PreviewProvider`, in a `VStack`) in a `UIHostingController` in a window of the screen's width and of the larger of two heights, the preview's ideal height and its height in a frame of the screen's size, in the light and dark themes without a wallpaper, waits until every core command sent through `sendSimpleXCmdStr` has returned and 0.3 s have passed with no command sent or returned, so that a preview is drawn with the results of its core calls (after 10 s, the test fails with the scene and the pending commands), ends text editing and removes the running animations, so a text cursor or a spinner is drawn the same in every run, and draws it with `drawHierarchy` at scale 1, one pixel per point. The previews marked `device`, the screens shown in the user guide, are rendered as on the device instead: in a window of the screen's size with the device's safe areas, and with a status bar drawn over them (9:41, full cellular, Wi-Fi and battery icons), so that `scripts/docs/frame-ios-renders.py` places them in the iPhone bezel unchanged. The previews marked `fitting`, sheets that the app sizes to their content (the user picker, in `SheetRepresentable`), are rendered at their ideal height (`fixedSize` vertically), so that flexible rows are not stretched to the screen. The chat item previews (`allSizes`) are rendered at the three sizes, the other previews at `large` only. For the previews marked `alert`, which present a centred alert, the test unhides the subviews of the alert's presentation container before the drawing, as they are hidden in the test's window.

`previewScenes()` lists every `PreviewProvider` in `apps/ios` except those in `EXCLUDED` of `apps/ios/SimpleX Snapshots/check-previews.py`, whose renders differ between runs and can be made identical only by a change of the app's code. The iOS job of `build.yml` runs `check-previews.py`, which fails when a `PreviewProvider` is neither listed nor excluded, or when a file has a `#Preview`, since the test renders previews by their type.

The test runs in UTC (`NSTimeZone.default`) and en_US (`-testLanguage en -testRegion US`), so the renders do not depend on the runner's time zone or locale; a preview that shows the current date or time differs between runs, so the previews and the sample contact use `previewDate` (`SimpleXChat/ChatTypes.swift`) in place of the current time. The previews also fix what depends on the build: `SettingsView_Previews` shows version 7.1, and `BadgesSupportSimplexView_Previews` the App Store layout, which `BadgeStore.servedByAppStore` otherwise chooses from the build's receipt. The test sets the environment value `fixedQRCode` (`QRCode.swift`) to the image that `generateImage` draws for a short address link, so every QR code draws this image. The keyboard autocorrects the profile name typed in the smoke test differently between runs, so the test sets the app's current user to the sample user.

The images go to `snapshots/` of the artifact `ios-snapshots`, uploaded on a failure and on a dispatch, as 8-bit sRGB PNG files without alpha (`preferredRange = .standard`, `opaque`), named `<preview>-<light|dark>-<size>.png`, with `index-<size>-<shard>.json` listing each file's scene, theme, size, pixel width and height, scale and the content size category the app saw.

When `apps/ios/SimpleX Snapshots/References` exists, `snapshots.sh` then runs `scripts/ci/snapshots-compare.py <references> <renders> <diff dir>`. It compares each render listed in `index-*.json` with the reference of the same name: a render passes when its file is identical to the reference, or when no channel of any pixel differs from it by more than 8 of 255. A missing or extra render, a changed size or a pixel beyond the tolerance fails: the script writes `compare.json` (each file's result and the failed files) next to the renders and, per failed file, `snapshots-diff/<file>` with the reference, the render and the changed pixels in red side by side, lists the failed files in the job summary and exits with 1, which fails the step that runs `snapshots.sh`.

`scripts/ci/snapshots-remote.py ios record|check [branch]` renders the snapshots of a pushed branch (the current one by default) on GitHub's runner: it starts `ios-sim.yml` on the branch with `previews`, waits for the run and downloads `snapshots/` and `snapshots-diff/` of its `ios-snapshots` to a temporary folder. `record` replaces the PNG files in `apps/ios/SimpleX Snapshots/References` with the run's renders and prints the folder's `git status`, for review and commit; `check` prints the files that failed the run's comparison and the folder of their diff images, and exits with 1 when any failed. It takes the token from `GITHUB_TOKEN` or `GH_TOKEN`, otherwise from `gh auth token`; the token must be allowed to start workflows.

## The test backend

`backend.sh start <backend zip> <work dir>` (with the `backend` input) starts, on the runner, against the preset SMP and XFTP servers:

- a chat relay for channels, and a SimpleX Directory whose address it writes to `<work dir>/directory-link`;
- a CLI peer `ci_admin` that creates, registers and gets approved groups and channels with the profile JSON the app sends: `ci_group` and `ci_channel` ("ci seed"), `ci_cards`, six entries with app-size avatars made by `avatar.swift` ("ci avatar"), a long name, markdown in a description, and `cinews`, `cinews_digest`, `cinews_weekly`;
- a local SMP server with a `[NAMES]` section and `names-resolver.py`, the names `cinews.testing`, `ciboth.testing`, `cialice.testing` and `cibobby.testing` claimed by their owners, and the contacts cialice and Robert, online and accepting connections; its address goes to `<work dir>/names-server`;
- checks before the app starts: a search sent to the directory as a message must list `ci_group` and `ci_channel`, and `/_connect plan` must resolve each name from a fresh peer.

On master's code it starts and passes these checks (the directory answers searches sent as messages); service requests to the directory, which only `f/directory-search` answers, are not checked here.

It writes what it seeded to `<work dir>/seed.md` (the Claude sessions get it) and logs to `<work dir>/*.log`; `stop`, `directory-stop`, `directory-start` and `listings` are its other commands. The app reaches it through the simulator, which shares the runner's network; pointing the app at the names server is a few steps in Settings, described in `claude-prompt.md`. Before the app first starts, the smoke test sets private routing to unknown servers only (`networkSMPProxyMode` `unknown` in the app group's defaults), since the preset proxies can't reach 127.0.0.1.

## Other files

- `use-macos26-sdk.sh`: runner images from 20261013 add Command Line Tools with a macOS 27 SDK that Xcode 26.6's linker can't read; every macOS job points the default SDK back at macOS 26.5. The pinned `macos-26` label runs such an image.
- `earlier-run.sh <artifact name>`: finds the newest run of this branch with that artifact, of the pull request's head repository or else of this repository, of build.yml, internal-release.yml or an app workflow, on a push, a schedule, a dispatch or, for a pull request, a pull request, whose commit is in the history of the current one; artifacts of other branches, repositories, workflows, events and commits are never used.
