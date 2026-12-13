# WebRTC library for all calls: open questions

Principles first, then the questions that concern the work of other contributors. Each question names the decisions
around it; the recommended option is marked.

```mermaid
flowchart TD
  Q1["Q1. Who runs calls on Android and desktop"] --> Q6["Q6. Release"]
  Q2["Q2. Calls with apps that do not encrypt frames"]
  Q3["Q3. The desktop call view"]
  Q4["Q4. H.264 in this work"]
  Q5["Q5. call.js improvements before this work"] --> Q6
```

## Q1. Who runs calls on Android and desktop

- Open: which code drives WebRTC for calls in the Android and desktop apps, once the WebView and the browser are gone
  (D1, D2).
- Around it: iOS drives WebRTC from Swift through WebRTC's iOS SDK, and the core does the signalling and the frame
  encryption (WebRTCClient.swift; Mobile/WebRTC.hs). On 24 Oct you wrote that the core needs to do only the signalling
  and the frame encryption; on 25 Oct, answer 7, you asked for the pros and cons of the options.
- Options:
  - (a) recommended. Each app through its platform's WebRTC layer: iOS as today; Android and desktop share one call
    engine in Kotlin, the logic of call.js, over WebRTC's Android SDK and over webrtc-java. The core signals and
    encrypts frames.
    Users: iOS calls stay as they are. Android and desktop calls behave the same as each other. A change of call
    behaviour is made twice, in Swift and in Kotlin, as today in Swift and in JavaScript. The desktop engine of
    `sh/desktop-native-calls` is reused, so the first release comes soonest.
  - (b) One call engine in C++ inside the native library, under all three apps.
    Users: the same behaviour on every platform, and a change made once. iOS calls, which work today, are rewritten
    and tested again. Android's camera, audio and video views still come from WebRTC's Android SDK. The first release
    comes latest.
  - (c) The core runs the call through WebRTC, as it will for the device link.
    Users: as (b); in addition, every event of the media passes through the core, and calls depend on its threads.
- Recommendation: (a).

## Q2. Calls with apps that do not encrypt frames

- Open: what the new apps do when the other app reports that it does not encrypt frames.
- Around it: every app of this work encrypts frames (R3). Today the Android app encrypts only where the WebView has
  encoded streams (call.ts:690, 1509-1514), and the desktop app only where the browser has them; otherwise the call
  connects and shows "no e2e encryption" (WebRTC.kt:35-43; Call.hs:180-184). D1: frame encryption becomes mandatory
  once old devices are no longer supported.
- Options:
  - (a) recommended. Allowed and shown as "no e2e encryption", as today, until a later release that you name.
    Users: calls with contacts whose earlier app does not encrypt keep working.
  - (b) Refused from this release.
    Users: a contact with an earlier app on such a WebView or browser can neither call nor be called until they
    update; both see an error that asks to update.
- Recommendation: (a).

## Q3. The desktop call view

- Open: where a call shows on desktop.
- Around it: today each call opens a browser window (CallView.desktop.kt:179), which users can place beside the chats.
  D2: not in a browser. `sh/desktop-native-calls` shows the call over the main window, collapsible to the floating call
  avatar, as on Android. The two options are drawn in images/1-01-desktop-call.svg.
- Options:
  - (a) recommended. A separate window of the app, closed when the call ends.
    Users: the call and the chats side by side, as with the browser today; the window can be moved to another screen.
  - (b) Over the main window, collapsible to the floating call avatar.
    Users: one window; the chats are hidden while the call view is open, and the video is hidden while it is
    collapsed.
- Recommendation: (a), as it keeps what desktop users have today (R10).

## Q4. H.264 in this work

- Open: whether this work adds H.264 video.
- Around it: D4: VP8 and Opus, as today. gitsper's series on `calls/tip` adds H.264 when both apps support it: a
  frame format of H.264 for the frame encryption, an optional list of codecs in `x.call.inv` and `x.call.offer`
  (`fb8824af84`), and code in call.js and in the iOS client (`97f1ed7bfa`, `70d25fad6b`, `ce3c6f3e8f`). Phones encode
  H.264 in their hardware and VP8 in software.
- Options:
  - (a) recommended. VP8 and Opus in this work, as D4 decided; H.264 a separate change after it, written once in the
    Kotlin engine and once in the iOS client.
    Users: video calls on phones are encoded in software, as today, until that change.
  - (b) H.264 in this work.
    Users: video calls between new phones with hardware H.264 use less battery and heat the phone less; this work is
    larger and its first release later; calls between new phones and earlier apps use VP8.
- Recommendation: (a).

## Q5. call.js improvements before this work

- Open: whether gitsper's changes of call.js are merged before this work removes call.js from the Android and desktop
  apps.
- Around it: gitsper measured, on master's call.js: connected in 0.8 s in place of 1.6 s with STUN and TURN servers;
  media after a path change in 4.2–4.4 s in place of 7.6–8.2 s; received video 960x540 at 30 fps in place of
  720x541 at 23 fps; audio concealed at 2% loss 0.03% in place of 1.6% (#8403). D7: this work is built after link
  previews and video. D12: the native engines are measured against master.
- Options:
  - (a) recommended. Merged as gitsper sends them; this work then matches master with them, in the same measurements.
    Users: the improvements arrive in the next releases; this work adds the same parameters to the Kotlin engine.
  - (b) Not merged; this work builds them into the native engine.
    Users: the improvements arrive with this work, after link previews and video.
- Recommendation: (a).

## Q6. Release

- Open: how Android and desktop users get the native engine.
- Around it: under Q1 (a) Android and desktop share one engine. D13: build from the end state.
- Options:
  - (a) recommended. Android and desktop in the same beta release; the WebView and browser call code is removed in it.
    Users: one change of calls on both platforms; a defect of the engine reaches both.
  - (b) Each platform in the first beta after its tests pass.
    Users: one platform may get it a release earlier.
  - (c) As (a), with the old call code kept behind a setting for one release.
    Users: those with a problem can return to the old calls during the beta; both are tested in that release.
- Recommendation: (a).
