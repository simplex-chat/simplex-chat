# Desktop app with OpenGL in desktop-linux

## Problem

The desktop app stopped at start on Debian 13 when it rendered with OpenGL; #8443 hid the zstd symbols in cabal.project. desktop-linux did not run that path:

- its app runs on Ubuntu 24.04, whose libcrypto.so.3 does not require libzstd.so.1;
- skiko 0.9.24 renders with software when the OpenGL renderer is llvmpipe, as on Xvfb;
- the smoke test sets `-Dskiko.renderApi=SOFTWARE`;
- build.yml runs desktop-linux only for a pull request that changes its CI files.

## Decisions

- desktop-linux.yml, app job, after "Upload app":
  - step "Start app with OpenGL on Debian 13", limited to 5 minutes: opengl-test.sh in `debian:trixie`, with the distributable read-only;
  - step "Upload OpenGL test results": artifact `desktop-opengl-test`.
- opengl-test.sh:
  - Xvfb, Mesa, the app's libraries, libssl3t64 and libzstd1;
  - two starts with one home directory, 40 s each, with `force_gl_renderer="CI llvmpipe"` and `-Dskiko.hardwareInfo.enabled=true`;
  - failure when the app stops within 40 s, or when the last `GraphicsApi:` line of its log is not `OPENGL`.
- packages_release.py: cabal.project in `BUILD_CHANGES["desktop-linux"]`.

```mermaid
flowchart LR
  PR["pull request:<br>desktop-linux CI files<br>or cabal.project"] --> P["plan:<br>earlier core build?"]
  P -->|no| C["core job"]
  P -->|yes| A["app job:<br>Build app, Upload app"]
  C --> A
  A --> G["debian:trixie, opengl-test.sh:<br>start 1, start 2"]
  G --> R{"app running and<br>last GraphicsApi OPENGL?"}
  R -->|yes| OK["step passes"]
  R -->|no| F["step fails:<br>crash frame or renderer info"]
  A --> T["desktopTest, snapshots,<br>smoke test"]
```

## Tests

- desktop-linux on this branch: the step passes, with `GraphicsApi: OPENGL` at both starts.
- build.yml on a commit that only removes `package zstd` from cabal.project: desktop-linux runs, and the step fails at the second start in libHSzstd.
- test_packages_release.py: cabal.project selects desktop-linux.
