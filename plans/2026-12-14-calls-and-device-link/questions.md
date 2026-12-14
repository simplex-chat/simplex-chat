# Calls and the device link: open questions

Each question states what is true now, the options with what users get and what each costs, and a recommendation.
The answers of 14 Dec are decisions D11 and D43 to D53 in [2-decisions.md](2-decisions.md). Q21 came from writing
part 3, [3-spec.md](3-spec.md), which follows its recommended answer until it is decided. The changes of part 1
listed under "Pending approval" were made without your consultation and wait for your approval. T1 and T2 are
technical dependencies, built as recommended.

```mermaid
flowchart TD
  Q21["Q21. The WebRTC version<br>recommended: (a) M158"]
  P["Pending approval:<br>three changes of part 1"]
  T1["T1. Desktop call video in the helper process"]
  T2["T2. Pull request 6 of simplex-chat/WebRTC"]
  Q21 -->|"(a)"| PA["P1, P2 approved with it"]
  Q21 -->|"(b) or (c)"| PR["P1, P2 reverted;<br>part 3 back to that version"]
```

## Q21. The WebRTC version

- Premise: part 1, as you accepted it, builds every app from Google WebRTC M156 (branch 8078), the version of the iOS
  release 156.0.0 ("WebRTC source and build" in section 6). The desktop binding, webrtc-java, builds M158 (branch
  8127) at its current commit `045b78d89b` (webrtc-jni/pom.xml:15). Its history went from M155 (`74ab80e0`, branch
  8059) to M158 (`28322b66`), so no commit of it builds M156. One version for every app is a rule (R2). The iOS
  framework is built again in this work in any case, with our code in it (3-spec.md, 6.1).
- Options:
  - (a) recommended. M158 (branch 8127, head `fb1c41a93d92`) for every app.
    Users of every app get the same WebRTC, two releases newer than the one iOS ships today; iOS calls are measured
    against master as every change is (D38), and the iOS tests and ios-sim verify the move in pull request 2. Costs:
    none found so far; our iOS patch applies to 8127 with line offsets only (checked with `git apply --check`), and
    the code that part 3 cites is the same at 8127, at the same lines or moved.
  - (b) M156 for every app; webrtc-java's code adapted to M156 by patch files.
    Users get what (a) gives, on the version iOS ships today. Costs: the size of these patches is known only after a
    build, and every update of webrtc-java needs them again.
  - (c) M155 with webrtc-java v1.0.1, its last release on M155.
    iOS users move back to an older WebRTC than the one they have today.
- Recommendation: (a), as it is the one combination built and tested by the binding's authors, and iOS is rebuilt
  anyway.

## Pending approval: changes of part 1

These changes of [1-people.md](1-people.md) were made after you accepted part 1, without your consultation. Each is
kept until you approve or reject it; a rejected change is reverted. For P3, a third answer keeps the simplex.chat/call
page for earlier terminal versions: they keep browser calls, and call.js stays in the website, built from the
published npm package, compatible only while the call messages and the frame format of VP8 stay as today (R1).

| # | Place in 1-people.md | Change | Commit | Follows |
|---|---|---|---|---|
| P1 | section 6, Parts, "WebRTC source and build" | "Google WebRTC M156, the version iOS ships" became "Google WebRTC M158 (branch-heads/8127), the version that the desktop binding builds; iOS moves to it from M156, the version it ships today" | `baed55edf8` | Q21 (a) |
| P2 | section 4 under U2, and section 6, Parts, "Screen capture" | the citation of the Wayland portal moved from base_capturer_pipewire.cc:198-212 at branch-heads/8078 to 197-211 at branch-heads/8127, the same code | `baed55edf8` | Q21 (a) |
| P3 | section 3, Product surface, two rows after "Terminal app" | "Earlier terminal app versions, a call": the link opens no call once the simplex.chat/call page is removed with call.js (D5), from the website's deployment when the removal is merged, before the apps' release. "An app user who calls a contact on the terminal app": the call is not answered; the caller's app shows "waiting for answer…" until the caller ends the call, as when a contact does not pick up | `0b499b305f` | D5; the page removed with call.js (3-spec.md, 6.6) |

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
