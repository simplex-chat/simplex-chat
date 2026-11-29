# CI: VLC bundle tests in the build jobs

## Change

The tests of the desktop VLC bundles run as a step of the build job of each environment, one runner per environment. The jobs vlc-media and vlc are removed.

| Environment | Job | Commands of vlc-test.py |
|---|---|---|
| ubuntu-22.04 x86_64 | build-linux | `audio` |
| ubuntu-24.04 x86_64 | build-linux-full | `check audio` |
| ubuntu-24.04 arm64 | build-linux-push | `check audio` |
| macos-latest aarch64<br>macos-15-intel x86_64 | build-macos | `check` |
| windows-latest x86_64 | build-windows | `check` |

```mermaid
flowchart LR
  MR["maybe-release<br>output vlc"] --> BL["build-linux"]
  MR --> BLF["build-linux-full"]
  MR --> BLP["build-linux-push"]
  MR --> BM["build-macos"]
  MR --> BW["build-windows"]
  BL --> A[".github/actions/vlc-test"]
  BLF --> A
  BLP --> A
  BM --> A
  BW --> A
  F["tests/fixtures/vlc"] --> A
  A --> P["prepare-vlc-&lt;platform&gt;.sh"]
  P --> T["vlc-test.py &lt;commands&gt;"]
```

## Mechanics

- `.github/actions/vlc-test`: inputs `libs`, the directory of the platform's desktop libraries, and `checks`, the commands of vlc-test.py. Steps: prepare-vlc-linux.sh, prepare-vlc-mac.sh or prepare-vlc-windows.sh (in the MSYS2 of build-windows); on Linux, the system libraries of the bundle and PulseAudio; Python 3.12; vlc-test.py with each command.
- Matrix field `vlc_checks` in each entry of the table, set when `maybe-release.outputs.vlc` is true. The step "Test VLC" runs when it is set, after the tests of the job, also when they fail.
- Test media: `tests/fixtures/vlc`, made by `vlc-test.py media` and committed. In the vlc globs, and in the core globs as `tests/**`.
- `.github/actions/vlc-test/**`: in the vlc globs, and in the core and kotlin globs as `.github/actions/**`.
- build-linux and build-linux-full also run when only the vlc scope changed; build-macos and build-windows run when the core changed, as before.

## Runs

| Run | Environments with VLC tests |
|---|---|
| reduced build | ubuntu-22.04 x86_64 |
| full matrix | ubuntu-22.04 x86_64<br>ubuntu-24.04 x86_64<br>macOS and Windows, when the core changed: every change of the VLC scripts of scripts/desktop |
| push to master or stable | every environment of the table |
