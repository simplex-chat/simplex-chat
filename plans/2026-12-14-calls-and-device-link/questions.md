# Calls and the device link: open questions

Each question: the problem, the options with what users get, and a recommendation. The facts behind each, with their
sources, are at the end. The proposal of Q22 is written into parts 1–3 on a separate commit, marked as pending your
answer, so that your yes selects finished work and your no reverts that commit.

## Q22. Calls on the phone during a session

- Problem: during a session the phone's core sends every event to the desktop and none to the phone's app, so a call
  on the phone gets none of its events. That is why answering on the phone ends the session (D52), and why a desktop
  cannot connect during a phone call without ending it. You asked whether this can be solved, as people do use both
  devices.
- (a) recommended: each call runs on the device that took it.
  - An incoming call rings on both devices; either device answers, the session stays, and the other stops ringing.
  - A desktop's request during a call on the phone is shown over the call; connecting keeps the call.
  - A call taken on the desktop still ends with its session (D53); a call taken on the phone does not.
  - Opening a chat notification on the phone still ends the session: chats on both devices at once stay further work
    (D42).
- (b) keep D52: answering on the phone ends the session; a desktop's request during a phone call asks to end the call
  first.
- Recommendation: (a): calls work on both devices as people expect, for a contained change in the core.

How events are routed under (a):

```mermaid
flowchart LR
  C["Contact"] -->|"x.call.inv"| PC["Phone's core"]
  PC -->|"invitation: to both"| P["Phone's app"]
  PC -->|"invitation: to both"| D["Desktop"]
  P -->|"answer (local command)"| PC
  D -->|"answer (session command)"| PC
  PC -->|"call taken on the phone: its events"| P
  PC -->|"call taken on the desktop: its events"| D
  PC -->|"CEvtCallHandledElsewhere"| X["the device that did not answer: stops ringing"]
  PC -->|"chat events, as today"| D
```

What changes in each pull request:

| PR | Change |
|---|---|
| 4, core | each call records the device that took it: the phone (a local command) or the desktop (a session's command); its events go to that device only, and an invitation goes to both; one event, `CEvtCallHandledElsewhere`, stops the other device's ringing, in place of `CEvtCallHandledOnDesktop`; when a session ends, only the desktop's calls end; the command's source, which the core has today and drops before a command runs, is kept while the command runs |
| 5, Android and desktop calls | the phone's call screen runs during a session, as at any time; the desktop and the phone stop ringing on `CEvtCallHandledElsewhere` |
| 6, iOS calls | CallKit takes the call during a session and ends a ringing call as answered elsewhere |
| 7, Android device link screens | a desktop's request is shown over a call, without saying that the call ends; the session screen and its foreground service with its notification stay during a call on the phone |
| 8, iOS device link screens | as 7; the background session's silent audio stops during a call on the phone and starts again when it ends; the Live Activity stays during the call |

Added effort: in the core, a field of the call, a field that keeps a command's source, the routing of five call
events, and their tests, about 150 lines. In the apps, about as much as (b): one handler of `CEvtCallHandledElsewhere`
in place of the code that would end the session on an answer, and on the iPhone the background audio around a call.

Two calls at once: each device holds one call, as today, and answering a second call on the same device replaces the
first; a second call answered on the other device runs beside the first.

## T1 and T2. Technical dependencies, built as recommended

- T1: desktop call video needs a call mode in the video-sandbox plan's helper process (D7); desktop calls wait for it.
- T2: the iOS framework's pull request follows the open pull request 6 of simplex-chat/WebRTC.

## Facts

Q22:
- Events: during a session `toView_` sends each event to the session's queue, except the eight that `allowRemoteEvent`
  excludes, such as the session's own, which go to the phone's local queue (chat:Controller.hs:1121-1131, 1826-1837;
  `chat:` is src/Simplex/Chat/ at master `e574221e16`).
- Command source: the core knows where a command came from: `CSLocal` for the phone's own app
  (chat:Mobile.hs:398), `CSRemoteCtrl` for the desktop's commands through the session (chat:Remote.hs:553-558;
  chat:Library/Commands.hs:3818). `execChatCommand` drops it before the command runs
  (chat:Library/Commands.hs:434-451), and `processChatCommand` has no source (chat:Library/Commands.hs:473).
- Calls today: the core holds one call per contact (chat:Controller.hs:327), and a new invitation from the same contact
  replaces the old one (chat:Library/Subscriber.hs:3157-3163); the Android and desktop app ends its call before it
  accepts another (CallManager.kt:27-43); the iOS app holds one call in CallKit (CallController.swift:29-30) and
  replaces its call with the one it answers (CallManager.swift:55-58).
- Call events: emitted in chat:Library/Subscriber.hs:3164, 3183, 3201, 3215, 3220 and 3230; calls are built at
  chat:Library/Commands.hs:1598, chat:Library/Subscriber.hs:3156 and chat:Store/Profiles.hs:1118.
- iPhone in the background during a session: the keep-alive of `ep/ios-desktop-background` starts its silent audio
  and its Live Activity only without an active call (RemoteCtrlKeepAlive.swift:66-72 on that branch) and restarts the
  audio when an interruption ends (:207-233).
- Android: the session's service and the call's service are separate foreground services (AndroidManifest.xml:191-206;
  CallService.kt:100-115); the call's bar shows over the app's screens and its full-screen modals
  (App.kt:167-170, 204-207, 297-309).

T1, T2:
- T1: the video-sandbox helper reads a file through a pipe, one process per played file (video-sandbox plan,
  3-spec.md, step 6 on `ep/video-sandbox`); the desktop app's VP8 decoder would pass frames to it (3-spec.md, 6.4).
- T2: pull request 6 of simplex-chat/WebRTC changes the iOS build and release, which pull request 2 builds on.
