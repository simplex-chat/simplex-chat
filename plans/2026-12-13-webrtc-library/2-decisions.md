# WebRTC library for all calls: decisions

The user's decisions on calls, WebRTC and the way this work is made, from the conversations of 24 Oct to 13 Dec 2026.
The questionnaire of 24–25 Oct numbered its questions; an answer is named here by that number.

## Scope

### D1. No WebView for calls
- Decision: Android calls use a native WebRTC library in place of the WebView, so that frame encryption no longer
  depends on the device, and it can become mandatory once old devices are no longer supported.
- Date and place: 25 Oct 2026, conversation, answer 9.
- Shapes: R2, R3

### D2. Not a browser, not inside libsimplex
- Decision: desktop calls do not run in a browser, and WebRTC is not linked into libsimplex.
- Date and place: 25 Oct 2026, conversation, answers 4 and 10.
- Shapes: R2, R7

### D3. Frame encryption compatible with today
- Decision: frames are encrypted in the format of today's calls, so that new and earlier apps call each other.
- Date and place: 25 Oct 2026, conversation, answer 8.
- Shapes: R1

### D4. Codecs as today
- Decision: calls use VP8 and Opus, as today.
- Date and place: 25 Oct 2026, conversation, answer 6.
- Shapes: R1

### D5. No Oboe on Android
- Decision: Android calls do not use the Oboe audio module.
- Date and place: 5 Nov 2026, conversation, question 7 of the device-link questionnaire.
- Shapes: the Android audio choice of part 1

### D16. No calls in the terminal app
- Decision: the terminal app no longer supports calls, as its call support served testing.
- Date and place: 13 Dec 2026, conversation.
- Shapes: R6

### D18 (Q2). Calls with apps that do not encrypt frames, as today
- Decision: a call with an app that does not encrypt frames works as today: the invitation shows "no e2e encryption",
  and the caller chooses in the alert "Call is not encrypted"; until a release that the user names.
- Date and place: 13 Dec 2026, the plan's page, option (a) of Q2.
- Shapes: R3, U4

### D20 (Q8). Video decoded outside the app's process; packets and audio in it
- Decision: on Android, a call's video is decoded by the system's decoders outside the app's process, and on desktop
  in the video-sandbox plan's restricted helper process; packets and audio are handled in the app's process; iOS is
  unchanged.
- Date and place: 13 Dec 2026, the plan's page, option (d) of Q8, 23:03 UTC.
- Shapes: R11, Packaging, Media placement, the Android and desktop bindings

### D21 (Q1). Each app drives WebRTC; Android and desktop share one engine
- Decision: calls stay per platform, as iOS calls depend on CallKit: iOS keeps its call engine, and Android and desktop
  share one Kotlin engine.
- Date and place: 13 Dec 2026, the plan's page, option (a) of Q1, 23:04 UTC.
- Shapes: the Call engine part

### D23 (Q5). call.js improvements not merged
- Decision: changes to call.js are not merged, as call.js is removed in this work; the native engine is built to
  their purpose instead.
- Date and place: 13 Dec 2026, the plan's page, option (b) of Q5, 23:41 UTC.
- Shapes: the Work this builds on table

### D6. Relay credentials as today
- Decision: the credentials of the TURN relays stay static, as today (D7 of the device-link plan).
- Date and place: 25 Oct 2026, conversation, answer 17.
- Shapes: R5

## Order

### D7. After link previews and video, planned now
- Decision: this work comes after link previews and video; its plan and page are made now, and the work may proceed
  in parallel with them, as they do not overlap.
- Date and place: 13 Dec 2026, conversation.
- Shapes: none in this plan

### D15. Both cores first, two betas in one stable release
- Decision: the core of the device link and the core of the calls are both built first, to show that both work; they
  are released as two beta releases within one stable release, in an order decided then.
- Date and place: 25 Oct 2026, conversation, answer 2.
- Replaced: the two beta releases are replaced by D24.

### D24 (Q6). Calls and the device link in one beta release
- Decision: calls and the device link go into one beta release, so that both are shown to work, the library needs no
  changes after it, and nothing is tested twice; while daily internal releases start, the WebRTC work stays on its
  beta branch until it is complete. It replaces the two beta releases of D15.
- Date and place: 13 Dec 2026, the plan's page, a comment on Q6, 23:43 UTC.
- Shapes: the release

### D8. Calls and the device link before the in-app browser
- Decision: work on the in-app browser waits; calls and the device link come first.
- Date and place: 21 Nov 2026, conversation.
- Shapes: none in this plan

## How the change is made

### D9. Third-party code and generated code
- Decision: third-party code only as git submodules, our changes as patch files; generated code is not committed
  without the user's agreement.
- Date and place: 12 Dec 2026, conversation.
- Shapes: R8

### D17 (Q9). WebRTC prebuilt and pinned by hash
- Decision: WebRTC, its library and its Java classes, is built in simplex-chat/WebRTC and pinned by hash in the apps,
  as VLC is on desktop; reproducing an app checks WebRTC by its hash, and reproducing WebRTC is a separate run.
- Date and place: 13 Dec 2026, the plan's page, option (a) of Q9.
- Shapes: R8, the Build part

### D10. Pull requests do not move code
- Decision: pull requests prepared by agents do not move code from one place to another; renaming a file is allowed.
- Date and place: 12 Dec 2026, conversation.
- Shapes: R9

### D11. The simplest design, approved before code
- Decision: every design option is considered and the simplest design that meets the requirements is chosen; the user
  approves it before code is written.
- Date and place: 12 Dec 2026, conversation.
- Shapes: R9

### D12. Measured against master
- Decision: every change is measured against master on what users see; a degradation is accepted only as a trade-off
  the user understands.
- Date and place: 7 Dec 2026, conversation.
- Shapes: R4

### D19. Battery use in calls goes down
- Decision: battery use in calls goes down compared with master, not up.
- Date and place: 13 Dec 2026, conversation, on Q8.
- Shapes: R4, D20, D22

### D22 (Q11). Measured on what users experience
- Decision: native calls are measured against master on the time to connect, recovery after a network change, video
  resolution and frame rate, audio gaps, CPU time for battery, memory and the app's start time, and app size; on
  clean, lossy and slow networks and through relays only; on desktop runners, the Android emulator, the iPhone
  simulator and one real older Android phone with the 32-bit app (D14). Master is measured in the same runs.
- Date and place: 13 Dec 2026, the plan's page, all options of Q11, 23:36 UTC.
- Shapes: R4, the Measurement part

### D13. Built from the end state
- Decision: only what the end architecture uses is built; a problem is removed at its source by design.
- Date and place: 29 Nov and 7 Dec 2026, conversation.
- Shapes: R7, R9

### D14. Device minutes
- Decision: measurements run in the iOS simulator and the Android emulator; a real device only when they cannot
  answer, on one device.
- Date and place: 6 Dec 2026, conversation.
- Shapes: the measurement choice of part 1
