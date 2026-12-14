# Calls and the device link: open questions

Each question: the problem, the options with what users get, and a recommendation. The facts behind each, with their
sources, are at the end. Part 3, [3-spec.md](3-spec.md), follows the recommended answers until you decide.

```mermaid
flowchart TD
  Q21["Q21. WebRTC version<br>(a) recommended"]
  Q22["Q22. A desktop's request during a call on the phone<br>(a) recommended"]
  Q23["Q23. Answering on the iPhone's lock screen during a session<br>(a) recommended"]
  Q24["Q24. Closing the desktop call's own window<br>(a) recommended"]
  P["P1 to P5. Changes of parts 1 and 2<br>approve recommended"]
  Q21 -->|"(a)"| P12["P1, P2 approved"]
  Q21 -->|"(b), (c)"| P12r["P1, P2 reverted"]
```

## Q21. The WebRTC version

- Problem: the library that desktop calls use cannot be built with M156, the WebRTC version that part 1 names.
- (a) recommended: M158 in every app: one WebRTC everywhere; iPhone calls move two versions up, checked against master.
- (b) M156 in every app, with our own changes to that library: the same for users; more work at every update.
- (c) M155 in every app: iPhone calls move to an older WebRTC than today's.
- Recommendation: (a), the combination that library's authors build and test.

## Q22. A desktop's request during a call on the phone

- Problem: part 1 does not say what happens when a desktop asks to connect while the phone is in a call.
- (a) recommended: the phone shows the request; connecting asks to end the call first, and never happens without a
  tap.
- (b) the phone declines while in a call; the desktop says the phone is busy.
- Recommendation: (a): the user chooses, and a call is never ended without asking.

## Q23. Answering on the iPhone's lock screen during a session

- Problem: answering a call on the phone ends the session after a confirmation (R24), but the iPhone's lock-screen
  call screen answers before the app can ask.
- (a) recommended: answering there ends the session at once; in the app, a confirmation first.
- (b) the call waits, silent, until the user confirms in the app.
- Recommendation: (a), as answering is itself the user's choice.

## Q24. Closing the desktop call's own window

- Problem: part 1 does not say what closing the call's own window does (D50), or whether the tile keeps its place.
- (a) recommended: closing it brings the call back into the app; the tile keeps its corner and size until the app
  restarts.
- (b) closing it ends the call; the tile as in (a).
- (c) as (a), and the tile keeps its corner and size after a restart.
- Recommendation: (a), as closing a window should not end a call.

## P1 to P5. Changes of parts 1 and 2 for your approval

- Problem: P1 to P3 were made in part 1 after you accepted it, without asking you; P4 and P5 are proposed only.
- Approve keeps or makes a change; reject reverts or drops it.

| # | Change | Status | Recommendation |
|---|---|---|---|
| P1 | part 1 names WebRTC M158 in place of M156 | made, `baed55edf8` | approve with Q21 (a) |
| P2 | part 1's citation of the Wayland screen dialog moves to M158, the same code | made, `baed55edf8` | approve with Q21 (a) |
| P3 | part 1 says that earlier terminal versions' call links stop working when the call page is removed with call.js, and that their callers get no answer | made, `0b499b305f` | approve; a third answer keeps the page for earlier terminal versions |
| P4 | part 1's sentence on the earlier plans says where they are kept | proposed | approve |
| P5 | part 2 says where the earlier library plan is kept | proposed | approve |

## T1 and T2. Technical dependencies, built as recommended

- T1: desktop call video needs a call mode in the video-sandbox plan's helper process (D7); desktop calls wait for it.
- T2: the iOS framework's pull request follows the open pull request 6 of simplex-chat/WebRTC.

## Facts

Q21:
- webrtc-java, the desktop binding, builds branch-heads/8127, M158 (webrtc-jni/pom.xml:15 at `045b78d89b`); its
  history went from M155 (`74ab80e0`) to M158 (`28322b66`), so none of its commits builds M156 (branch 8078).
- The iOS app ships M156 (simplex-chat/WebRTC `7771ab09`, release 156.0.0; project.pbxproj:2907-2914).
- Our iOS patch applies to 8127 with line offsets only (`git apply --check`); every WebRTC block that part 3 cites is
  the same at 8127, five at moved lines. Part 1 asks for one version of WebRTC in every app (R2).

Q22:
- During a session the phone's core sends its events to the desktop (chat:Controller.hs:1826-1837), so a call's offer,
  answer and candidates would go there; when a session ends, the phone's core ends the calls it holds, except
  unanswered invitations (3-spec.md, 2.1).
- Today the phone refuses a second session only while another one runs (chat:Remote.hs:452-461).
- With "Connect without asking" on and the app open, the phone accepts without a tap (D26, D49).

Q23:
- R24 (1-people.md, section 5): "opening one on the phone, or answering a call there, ends the session after a
  confirmation"; D52 says that answering on the phone ends the session.
- On a locked iPhone, CallKit's call screen answers the call and then tells the app
  (ios:Shared/Views/Call/CallController.swift:66).

Q24:
- D50: an eject button opens the call in a window of its own, "which has a button that brings it back"; closing that
  window, and the tile's place after a restart, are not decided. Part 3, 2.3, follows (a).

P1 to P5:
- P1, P2: 1-people.md, section 6, "WebRTC source and build" and "Screen capture", and section 4 under U2;
  base_capturer_pipewire.cc:198-212 at 8078 is the same code as 197-211 at 8127.
- P3: 1-people.md, section 3, two rows after "Terminal app"; earlier terminal versions link to simplex.chat/call
  (chat:View.hs:2724-2726), and the website is deployed from master (.github/workflows/web.yml:3-13); the caller's app
  shows "waiting for answer…" until the caller ends the call (WebRTC.kt:64; WebRTC.swift:86). The third answer keeps
  call.js in the website, built from the published npm package, compatible only while the call messages and the frame
  format of VP8 stay as today (R1).
- P4: 1-people.md, section 6, after Parts, now: "The library plan (plans/2026-12-13-webrtc-library) and the
  device-link plan (`ep/device-link`) hold the detail that part 3 of this plan will take over." Proposed: "Part 3 takes
  over the detail of the library plan and of the device-link plan, which this plan supersedes; the library plan is in
  git history (plans/2026-12-13-webrtc-library at `23c9de8481`), and the device-link plan is on `ep/device-link`."
- P5: 2-decisions.md, lines 4-5, now: "(plans/2026-12-13-webrtc-library)". Proposed: "(plans/2026-12-13-webrtc-library,
  in git history at `23c9de8481`)". The folder was removed from the branch in `9d8cbf34fc`.

T1, T2:
- T1: the video-sandbox helper reads a file through a pipe, one process per played file (video-sandbox plan,
  3-spec.md, step 6 on `ep/video-sandbox`); the desktop app's VP8 decoder would pass frames to it (3-spec.md, 6.4).
- T2: pull request 6 of simplex-chat/WebRTC changes the iOS build and release, which pull request 2 builds on.
