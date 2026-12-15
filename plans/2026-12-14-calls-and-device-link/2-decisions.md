# Calls and the device link: decisions

The user's decisions on calls, the device link and the way this work is made, from the conversations of 24 Oct to
14 Dec 2026 and the pages of the plans. Each decision names its earlier id: "library" for the WebRTC library plan
(plans/2026-12-13-webrtc-library, in git history at `23c9de8481`), "device link" for the device-link plan
(plans/2026-11-21-device-link.md on `ep/device-link`). The questionnaire of 24–25 Oct numbered its questions; an
answer is named by that number.

## Scope and UX

### D1. UX first, in one plan
- Decision: no work on calls or the device link starts until the user accepts their UX, presented in one high-level
  structured plan of both.
- Date and place: 13 Dec 2026, the library plan's page, a comment on Q3, 23:46 UTC; and conversation, on the
  device-link plan's pull request 8295.
- Earlier id: none.
- Shapes: this plan and the order of work

### D2 (Q3). A desktop call opens as on the phones
- Decision: on desktop, a call opens in the app as on the phones, with a way to leave it back to the chats.
- Date and place: 13 Dec 2026, the library plan's page, a comment on Q3, 23:46 UTC.
- Earlier id: none; it answers library Q3.
- Shapes: R6

### D3. No WebView for calls
- Decision: Android calls use a native WebRTC library in place of the WebView, so that frame encryption no longer
  depends on the device, and it can become mandatory once old devices are no longer supported.
- Date and place: 25 Oct 2026, conversation, answer 9.
- Earlier id: library D1.
- Shapes: R2, R3

### D4. Not a browser, not inside libsimplex
- Decision: calls and the device link do not run in a browser, and WebRTC is not linked into libsimplex.
- Date and place: 25 Oct 2026, conversation, answers 4 and 10.
- Earlier id: library D2; the first part of device link D8.
- Shapes: R2

### D5. No calls in the terminal app
- Decision: the terminal app no longer supports calls, as its call support served testing.
- Date and place: 13 Dec 2026, conversation.
- Earlier id: library D16.
- Shapes: R8

### D6 (Q2). Calls with apps that do not encrypt frames, as today
- Decision: a call with an app that does not encrypt frames works as today: the invitation shows "no e2e encryption",
  and the caller chooses in the alert "Call is not encrypted"; until a release that the user names.
- Date and place: 13 Dec 2026, the library plan's page, option (a) of Q2.
- Earlier id: library D18.
- Shapes: R3

### D7 (Q8). Video decoded outside the app's process; packets and audio in it
- Decision: on Android, a call's video is decoded by the system's decoders outside the app's process, and on desktop
  in the video-sandbox plan's restricted helper process; packets and audio are handled in the app's process; iOS is
  unchanged.
- Date and place: 13 Dec 2026, the library plan's page, option (d) of Q8, 23:03 UTC.
- Earlier id: library D20.
- Shapes: R9

### D8 (Q1). Each app drives WebRTC; Android and desktop share one engine
- Decision: calls stay per platform, as iOS calls depend on CallKit: iOS keeps its call engine, and Android and desktop
  share one Kotlin engine.
- Date and place: 13 Dec 2026, the library plan's page, option (a) of Q1, 23:04 UTC.
- Earlier id: library D21.
- Shapes: the call engine of the system design

### D9 (Q5). call.js improvements not merged
- Decision: changes to call.js are not merged, as call.js is removed in this work; the native engine is built to
  their purpose instead.
- Date and place: 13 Dec 2026, the library plan's page, option (b) of Q5, 23:41 UTC.
- Earlier id: library D23.
- Shapes: the work this builds on

### D54. The designs are approximate
- Decision: the designs shown in this plan indicate the change approximately; the apps stay as close to their current
  design as possible, as all of them will be redesigned.
- Date and place: 14 Dec 2026, conversation.
- Earlier id: none.
- Shapes: part 1, all screens

### D42. Both devices at once: further work
- Decision: using the phone's chats on both devices at once is further work, in another pull request, outside this plan.
- Date and place: 5 Nov 2026, conversation, item 51.
- Earlier id: none.
- Shapes: the problem of part 1

## Calls

### D10. Frame encryption compatible with today
- Decision: frames are encrypted in the format of today's calls, so that new and earlier apps call each other.
- Date and place: 25 Oct 2026, conversation, answer 8.
- Earlier id: library D3.
- Shapes: R1

### D11 (Q4). H.264 between new phone apps, VP8 otherwise
- Decision: calls between two phone apps of this work use H.264 where both phones encode it in hardware; other calls,
  those with earlier apps and with desktops included, use VP8 in today's format; audio is Opus, as today.
- Date and place: 14 Dec 2026, the plan's page, option (b) of Q4, 17:40 UTC; it changes the decision of 25 Oct 2026
  (conversation, answer 6) that calls use VP8 and Opus, as today.
- Earlier id: library D4.
- Shapes: R1

### D12. No Oboe on Android
- Decision: Android calls do not use the Oboe audio module.
- Date and place: 5 Nov 2026, conversation, question 7 of the device-link questionnaire.
- Earlier id: library D5.
- Shapes: the audio part of the system design

### D13. Relay credentials as today
- Decision: the credentials of the TURN relays stay static, as today, for calls and for the device link.
- Date and place: 25 Oct 2026, conversation, answer 17.
- Earlier id: library D6; device link D7.
- Shapes: R5, R12

### D43 (Q7). Desktop audio through Signal's cubeb module
- Decision: desktop calls open microphones and speakers through Signal's cubeb audio module from RingRTC, as Signal
  Desktop does; on Linux it loads the PulseAudio library only when a call starts.
- Date and place: 14 Dec 2026, the plan's page, option (b) of Q7, 18:00 UTC.
- Earlier id: none.
- Shapes: R7

### D44 (Q10). BoringSSL in the WebRTC library
- Decision: WebRTC agrees calls' keys with its own TLS library, BoringSSL, inside the WebRTC library.
- Date and place: 14 Dec 2026, the plan's page, option (a) of Q10, 18:00 UTC.
- Earlier id: none.
- Shapes: the WebRTC build of the system design

### D45 (Q12). Calls through the SOCKS proxy
- Decision: when the app uses a SOCKS proxy, calls reach the TURN relay over TCP through the proxy, and send nothing
  over UDP.
- Date and place: 14 Dec 2026, the plan's page, option (b) of Q12, 18:12 UTC.
- Earlier id: none.
- Shapes: R5, R21

### D53 (Q20). A desktop call ends with its session
- Decision: a call to the phone's profile taken on the desktop goes on while its own connection holds and ends when its
  session ends, and the phone's core then ends it with the contact; Disconnect during such a call asks first on the
  desktop and on the phone's session screen, and the Disconnect of the phone's Live Activity or notification ends both
  without asking.
- Date and place: 14 Dec 2026, the plan's page, option (a) of Q20, 18:11 UTC.
- Earlier id: none.
- Shapes: R25

### D50 (Q17). The contact's video after leaving a desktop call
- Decision: after Back, the contact's video stays in a tile inside the app's window, which the user drags to any corner
  and resizes; an eject button, two overlapping rectangles, in the top right corner of the full call and of the tile
  opens the call in a window of its own, which has a button that brings it back.
- Date and place: 14 Dec 2026, the plan's page, option (a) of Q17 with a comment, 17:40 UTC.
- Earlier id: none.
- Shapes: R6

### D14. Battery use in calls goes down
- Decision: battery use in calls goes down compared with master, not up.
- Date and place: 13 Dec 2026, conversation, on library Q8.
- Earlier id: library D19.
- Shapes: R4, D7, D39

## Device link

### D15. Phone next to the desktop, on networks that block a direct link
- Decision: the main case is a phone next to its desktop, when the router or the desktop's firewall blocks a direct
  link between them; using the phone from a desktop on another network is supported and rare.
- Date and place: 25 Oct 2026, conversation, answer 1.
- Earlier id: device link D1.
- Shapes: R12

### D16. One SMP connection per linked pair
- Decision: each linked phone and desktop have a connection of their own, so that later sessions need no QR code.
- Date and place: 25 Oct 2026, conversation, answer 12.
- Earlier id: device link D2.
- Shapes: R11, R13

### D17. The linked device's entity chosen by analysis
- Decision: a linked device is a new entity or a contact with a flag, chosen by analysis of both.
- Date and place: 25 Oct 2026, conversation, answer 12.
- Earlier id: device link D3.
- Shapes: the device link part of the system design

### D18. Session messages as call messages
- Decision: the messages that start a session are in the `x.` namespace, as `x.rtc.*` with the suffixes of the call
  messages, built on the call types.
- Date and place: 24 Oct 2026, conversation; 25 Oct 2026, conversation, answer 13.
- Earlier id: device link D4.
- Shapes: the device link part of the system design

### D19. The pairing code: a one-time invitation with its own path
- Decision: the pairing QR code is a one-time invitation with a new link path (`/d`), recognised without reading its
  data; its data contains the first offer, and later sessions start over the connection of the pair.
- Date and place: 25 Oct 2026, conversation, answer 14.
- Earlier id: device link D5.
- Shapes: R11

### D20. Direct, with a relay as fallback
- Decision: devices connect directly, with a relay as fallback; on one local network they connect over it through
  WebRTC's own candidates, without a separate local mechanism unless experiments require one.
- Date and place: 25 Oct 2026, conversation, answer 16.
- Earlier id: device link D6.
- Shapes: R12, R15

### D21. The session runs over the data channel
- Decision: simplex-chat opens the WebRTC data channel and passes it to simplexmq as a stream; the remote-control
  session runs over HTTP/2 on that stream.
- Date and place: 24 Oct 2026, conversation; 25 Oct 2026, conversation, answer 11.
- Earlier id: device link D9.
- Shapes: R12

### D22. No new local-network links
- Decision: new links are made only by the new pairing; the local-network pairing is no longer offered.
- Date and place: 5 Nov 2026, conversation.
- Earlier id: device link D10.
- Shapes: R18

### D23. Old links kept, upgraded with a confirmation
- Decision: an existing local-network link keeps working with a notice that it is deprecated; its upgrade requires a
  confirmation and a QR code scan.
- Date and place: 5 Nov 2026, conversation.
- Earlier id: device link D11.
- Shapes: R18

### D24. No linking without internet
- Decision: linking over a local network without internet access is discontinued.
- Date and place: 5 Nov 2026, conversation.
- Earlier id: device link D12.
- Shapes: R18

### D25. iPhone sessions in the background
- Decision: during a session, the iOS app keeps running in the background with silent audio and a Live Activity, on
  the branch `ep/ios-desktop-background`.
- Date and place: 5 Nov 2026, conversation.
- Earlier id: device link D13.
- Shapes: R17

### D26. Either device starts a session
- Decision: either device starts a session; the phone accepts without a tap when the app is open and "Connect without
  asking" is on for that desktop, otherwise with one tap.
- Date and place: 5 Nov 2026, conversation, the device-link questionnaire, option 1b.
- Earlier id: device link D14.
- Shapes: R13

### D27. "Connect without asking" off by default
- Decision: "Connect without asking" is off for a new link.
- Date and place: 5 Nov 2026, conversation, the device-link questionnaire, option 2a.
- Earlier id: device link D15.
- Shapes: R13

### D28. A hidden agent user owns the link
- Decision: on each device, a hidden agent user owns the device connection.
- Date and place: 5 Nov 2026, conversation, the device-link questionnaire, option 4a.
- Earlier id: device link D16.
- Shapes: R22

### D46 (Q13). A session that the phone starts: asked on the desktop by default
- Decision: the desktop has a setting for each linked phone, "Connect without confirmation", off by default; with it
  on, the desktop accepts a session that the phone starts without asking, and otherwise it asks; a session on the
  desktop thus starts only with a confirmation on the desktop unless the user turned the setting on.
- Date and place: 14 Dec 2026, the plan's page, a comment on Q13, 18:08 UTC.
- Earlier id: none.
- Shapes: R13

### D47 (Q14). A desktop's code opened elsewhere points to Use from desktop
- Decision: a desktop's code opened outside Link a desktop shows an alert that points to Use from desktop, without
  linking; the open pull request that recognises links everywhere and points each to its screen is enough, and links
  that work everywhere come with the redesign.
- Date and place: 14 Dec 2026, the plan's page, option (a) of Q14 with a comment, 18:04 UTC.
- Earlier id: none.
- Shapes: R11

### D48 (Q15). A tap on a request's notification connects
- Decision: a tap on the notification of a desktop's request connects, after the phone's lock and SimpleX Lock.
- Date and place: 14 Dec 2026, the plan's page, option (a) of Q15, 18:05 UTC.
- Earlier id: none.
- Shapes: R13

### D49 (Q16). Android in the background asks with a notification
- Decision: with "Connect without asking" on, Android in the background shows a notification to tap, as the iPhone
  does; the phone connects without a tap only while the app is open.
- Date and place: 14 Dec 2026, the plan's page, option (a) of Q16, 18:05 UTC.
- Earlier id: none.
- Shapes: R13

### D51 (Q18). Old local-network links stop one stable release after this work
- Decision: old local-network links stop working in the stable release after the one that brings this work; the notice
  says so.
- Date and place: 14 Dec 2026, the plan's page, option (b) of Q18, 18:09 UTC.
- Earlier id: none.
- Shapes: R18

### D52 (Q19). The phone notifies during a session too
- Decision: during a session the phone also shows the notifications of its messages and calls; opening a notification or
  answering a call on the phone ends the session.
- Date and place: 14 Dec 2026, the plan's page, option (b) of Q19, 18:02 UTC.
- Earlier id: none.
- Shapes: R10, R24
- Pending your answer to Q22: with its option (a), answering a call on the phone keeps the session, and the call runs on
  the phone; opening a notification still ends the session.

### D29. The device link with a SOCKS proxy
- Decision: with a SOCKS proxy on, the local path is allowed, and the relay is reached through the proxy over TCP.
- Date and place: 5 Nov 2026, conversation, the device-link questionnaire, option 5a.
- Earlier id: device link D17.
- Shapes: R21

## Order and release

### D30. After link previews and video, planned now
- Decision: this work comes after link previews and video; its plan is made now, and the work may proceed in parallel
  with them, as they do not overlap.
- Date and place: 13 Dec 2026, conversation.
- Earlier id: library D7.
- Shapes: none in this plan

### D31. Both cores first
- Decision: the core of the device link and the core of the calls are both built first, to show that both work.
- Date and place: 25 Oct 2026, conversation, answer 2.
- Earlier id: library D15, its first part; its release part is replaced by D32.
- Shapes: the order of work

### D32 (Q6). Calls and the device link in one beta release
- Decision: calls and the device link go into one beta release, so that both are shown to work, the library needs no
  changes after it, and nothing is tested twice; while daily internal releases start, the WebRTC work stays on its
  beta branch until it is complete.
- Date and place: 13 Dec 2026, the library plan's page, a comment on Q6, 23:43 UTC.
- Earlier id: library D24, which replaced the two beta releases of library D15.
- Shapes: the release

### D33. Calls and the device link before the in-app browser
- Decision: work on the in-app browser waits; calls and the device link come first.
- Date and place: 21 Nov 2026, conversation.
- Earlier id: library D8.
- Shapes: none in this plan

## How the change is made

### D34. Third-party code and generated code
- Decision: third-party code only as git submodules, our changes as patch files; generated code is not committed
  without the user's agreement.
- Date and place: 12 Dec 2026, conversation.
- Earlier id: library D9.
- Shapes: R23

### D35 (Q9). WebRTC prebuilt and pinned by hash
- Decision: WebRTC, its library and its Java classes, is built in simplex-chat/WebRTC and pinned by hash in the apps,
  as VLC is on desktop; reproducing an app checks WebRTC by its hash, and reproducing WebRTC is a separate run.
- Date and place: 13 Dec 2026, the library plan's page, option (a) of Q9.
- Earlier id: library D17.
- Shapes: R2

### D55 (Q21). WebRTC M158 in every app
- Decision: every app is built on Google WebRTC M158 (branch-heads/8127), the version that the desktop binding builds;
  iOS moves to it from M156.
- Date and place: 14 Dec 2026, the plan's page, option (a) of Q21, 22:18 UTC.
- Earlier id: none.
- Shapes: R2, the WebRTC build of the system design

### D36. Pull requests do not move code
- Decision: pull requests prepared by agents do not move code from one place to another; renaming a file is allowed.
- Date and place: 12 Dec 2026, conversation.
- Earlier id: library D10.
- Shapes: R23

### D37. The simplest design, approved before code
- Decision: every design option is considered and the simplest design that meets the requirements is chosen; the user
  approves it before code is written.
- Date and place: 12 Dec 2026, conversation.
- Earlier id: library D11.
- Shapes: R23

### D38. Measured against master
- Decision: every change is measured against master on what users see; a degradation is accepted only as a trade-off
  the user understands.
- Date and place: 7 Dec 2026, conversation.
- Earlier id: library D12.
- Shapes: R4

### D39 (Q11). Measured on what users experience
- Decision: native calls are measured against master on the time to connect, recovery after a network change, video
  resolution and frame rate, audio gaps, CPU time for battery, memory and the app's start time, and app size; on
  clean, lossy and slow networks and through relays only; on desktop runners, the Android emulator, the iPhone
  simulator and one real older Android phone with the 32-bit app (D41). Master is measured in the same runs.
- Date and place: 13 Dec 2026, the library plan's page, all options of Q11, 23:36 UTC.
- Earlier id: library D22.
- Shapes: R4

### D40. Built from the end state
- Decision: only what the end architecture uses is built; a problem is removed at its source by design.
- Date and place: 29 Nov and 7 Dec 2026, conversation.
- Earlier id: library D13.
- Shapes: R23

### D41. Device minutes
- Decision: measurements run in the iOS simulator and the Android emulator; a real device only when they cannot
  answer, on one device.
- Date and place: 6 Dec 2026, conversation.
- Earlier id: library D14.
- Shapes: R4
