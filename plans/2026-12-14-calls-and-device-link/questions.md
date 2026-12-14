# Calls and the device link: open questions

Each question: the problem, the options with what users get, and a recommendation. The facts behind each, with their
sources, are at the end. Part 3, [3-spec.md](3-spec.md), follows the recommended answer until you decide.

```mermaid
flowchart TD
  Q22["Q22. A desktop's request during a call on the phone<br>(a) recommended"]
  T["T1, T2. Technical dependencies<br>built as recommended"]
```

## Q22. A desktop's request during a call on the phone

- Problem: part 1 does not say what happens when a desktop asks to connect while the phone is in a call.
- (a) recommended: the phone shows the request; connecting asks to end the call first, and never happens without a
  tap.
- (b) the request waits until the call ends, and expires after 2 minutes.
- (c) the phone declines while in a call; the desktop says the phone is busy.
- Recommendation: (a): the user chooses, and a call is never ended without asking.

## T1 and T2. Technical dependencies, built as recommended

- T1: desktop call video needs a call mode in the video-sandbox plan's helper process (D7); desktop calls wait for it.
- T2: the iOS framework's pull request follows the open pull request 6 of simplex-chat/WebRTC.

## Facts

Q22:
- During a session the phone's core sends its events to the desktop (chat:Controller.hs:1826-1837), so a call's offer,
  answer and candidates would go there; when a session ends, the phone's core ends the calls it holds, except
  unanswered invitations (3-spec.md, 2.1).
- Today the phone refuses a second session only while another one runs (chat:Remote.hs:452-461).
- With "Connect without asking" on and the app open, the phone accepts without a tap (D26, D49).

T1, T2:
- T1: the video-sandbox helper reads a file through a pipe, one process per played file (video-sandbox plan,
  3-spec.md, step 6 on `ep/video-sandbox`); the desktop app's VP8 decoder would pass frames to it (3-spec.md, 6.4).
- T2: pull request 6 of simplex-chat/WebRTC changes the iOS build and release, which pull request 2 builds on.
