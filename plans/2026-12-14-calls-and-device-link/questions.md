# Calls and the device link: open questions

No question is open. The answers of 14 Dec are decisions D11 and D43 to D53 in [2-decisions.md](2-decisions.md).
The two dependencies below came from writing part 3, [3-spec.md](3-spec.md); they are technical and built as
recommended.

```mermaid
flowchart TD
  T1["T1. Desktop call video in the helper process"]
  T2["T2. Pull request 6 of simplex-chat/WebRTC"]
```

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
