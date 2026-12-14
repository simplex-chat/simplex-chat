# Calls and the device link: open questions

Each question states what is true now, the options with what users get and what each costs, and a recommendation.
The answers of 14 Dec are decisions D11 and D43 to D53 in [2-decisions.md](2-decisions.md). The questions below came
from writing part 3, [3-spec.md](3-spec.md); Q21 and Q22 change what part 1 or users see, and T1 and T2 are technical
dependencies, built as recommended.

```mermaid
flowchart TD
  Q21["Q21. The WebRTC version"]
  Q22["Q22. The simplex.chat/call page"]
  T1["T1. Desktop call video in the helper process"]
  T2["T2. Pull request 6 of simplex-chat/WebRTC"]
```

## Q21. The WebRTC version

- Premise: part 1 builds every app from Google WebRTC M156 (branch 8078), the version of the iOS release 156.0.0
  ("WebRTC source and build"). The desktop binding, webrtc-java, builds M158 (branch 8127) at its current commit
  `045b78d89b` (webrtc-jni/pom.xml:15). Its history went from M155 (`74ab80e0`, branch 8059) to M158 (`28322b66`), so
  no commit of it builds M156. One version for every app is a rule (R2). The iOS framework is built again in this work
  in any case, with our code in it (3-spec.md, 6.1).
- Options:
  - (a) recommended. M158 (branch 8127, head `fb1c41a93d92`) for every app.
    The desktop binding builds as its authors test it. iOS moves from M156 to M158, measured against master as every
    change is (D38). Our iOS patch applies to 8127 with line offsets only (checked with `git apply --check`). Costs:
    the citations of the H.264 frame format, read at 8078, are checked again at 8127 in the first pull request; part
    1 then says M158.
  - (b) M156 for every app; webrtc-java's code adapted to M156 by patch files.
    Costs: the size of these patches is known only after a build, and every update of webrtc-java needs them again.
  - (c) M155 with webrtc-java v1.0.1, its last release on M155.
    Costs: iOS moves back to an older WebRTC than the apps ship today.
- Recommendation: (a), as it is the one combination built and tested by the binding's authors, and iOS is rebuilt
  anyway.

## Q22. The simplex.chat/call page

- Premise: the terminal app of this work shows one line per call event (D5). Earlier terminal versions show a link to
  https://simplex.chat/call, where call.js runs in the browser (View.hs:2723-2726). The website copies call.js from the
  published npm package into website/src/call (website/copy_call.sh; website/package.json:10, 21), and these copies
  are committed. call.js is removed from the apps in this work (D9).
- Options:
  - (a) recommended. The page is removed with call.js.
    Calls from earlier terminal versions stop at the link; the apps are not affected.
  - (b) The page stays, built from the published npm package.
    Earlier terminal versions keep browser calls. Costs: call.js stays in the website, compatible only while the call
    messages and the frame format of VP8 stay as today (R1).
- Recommendation: (a), as calls in the terminal served testing (D5).

## T1. Desktop call video in the helper process

- Premise: on desktop, a call's video is decoded in the video-sandbox plan's restricted helper process (D7). That
  helper reads a file of a chat item through a pipe, one process per played file (video-sandbox plan, 3-spec.md,
  step 6 on `ep/video-sandbox`); a call needs a stream of VP8 frames decoded as they arrive.
- Recommended: the video-sandbox plan adds a call mode to its helper, with the same restrictions: encoded frames in
  through the pipe, decoded frames out through the shared memory. The desktop app's VP8 decoder, a Kotlin class set
  in webrtc-java, talks to it (3-spec.md, 6.4). Pull request 5 needs it for desktop video (R9).

## T2. Pull request 6 of simplex-chat/WebRTC

- Premise: pull request 6 of simplex-chat/WebRTC is open and changes the iOS build and release, the files that
  pull request 2 of this plan builds on.
- Recommended: pull request 6 is merged or closed first; pull request 2 then builds iOS from the shared submodule.
  Pull request 1, for Android and desktop, does not wait for it.
