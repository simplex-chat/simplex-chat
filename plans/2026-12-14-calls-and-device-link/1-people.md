# Calls and the device link

Part 1 of the plan, for people: what users see and do, then the design at the level of its parts. Decisions:
[2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md), one open: Q22. The UX was accepted
with the answers of 14 Dec (D1); the specification, part 3, follows.

Pending your answer to Q22: this version includes Q22's proposal, calls on the phone during a session; each place it
changes is marked "(Q22, pending)", and the commit that made them is reverted if you choose (b).

The screens drawn here show the change approximately: the apps stay as close to their current design as possible, as
all of them will be redesigned (D54).

Citations are files of this repository at master `e574221e16` (12 Dec 2026).

## 1. Problem

On desktop, each call opens the browser, and on Android, frame encryption and call quality depend on the WebView the
phone has. A phone and a desktop link only on a local network that lets them connect, each session needs a new scan
or a search on both devices, and a session ends at any network change or when the phone's screen closes.

Not in this plan: the in-app browser (D33), and using the phone's chats on both devices at once (D42).

Not covered, as nothing changes for them: the iPad, which runs the iPhone app (the app targets the iPhone:
project.pbxproj:2379); a tablet or a second phone linked in place of a desktop, which the apps do not offer, as only the
desktop app links a mobile (UserPicker.kt:379, 393-404); group calls, which the apps do not have.

## 2. User stories

Calls:

| | Who, when | Outcome |
|---|---|---|
| U1 | An Android or iPhone user who makes or receives a call, also from the lock screen or in the background | The call as today: the call screen, Back to the chats with a green bar to return, video in picture-in-picture; on Android, frame encryption on every phone |
| U2 | A desktop user who makes or receives a call | The call opens in the app as on the phones (D2): it fills the window, Back leads to the chats with the contact's video in a tile, and a bar at the top returns to the call; the call can move to a window of its own and back (D50); no browser opens |
| U3 | A desktop user in a call | Chooses the microphone, speaker and camera, and shares a screen or a window, in the call |
| U4 | A user who calls a contact with an earlier app version, or is called by one | The call connects as today, with the encryption status shown as today (D6) |
| U5 | A user on a lossy or slow network, or whose network changes during a call | The call connects and recovers at least as on master, with less battery use (D14); between two new phone apps, video in H.264 in hardware (D11) |
| U6 | A user who set their own ICE servers, "always use relay", or a SOCKS proxy | Calls use the servers and the relay setting as today, and the proxy when it is on (D45) |
| U7 | A terminal app user whom a contact calls | One line says that the contact calls; calls are made in the mobile and desktop apps (D5) |
| U8 | A user whose desktop uses the phone's chats when a contact calls the phone's profile | The call rings on the desktop and on the phone; either device answers, the session stays, and the other stops ringing; on the desktop its audio and video run between the desktop and the contact, as today (Q22, pending) |

The device link:

| | Who, when | Outcome |
|---|---|---|
| U9 | A user who links a phone and a desktop for the first time, on any networks | One scan of a code on the desktop, and one check of a code on both devices; never again |
| U10 | A user at the desktop who wants the phone's chats | One click on the desktop; the phone accepts with one tap, or without a tap if the user allowed it for that desktop |
| U11 | A user at the phone who wants to use the desktop | One tap on the phone and a confirmation on the desktop, or none if the user allowed it for that phone (D46); the desktop shows the phone's chats |
| U12 | A user in a session | Sees how the devices are connected; after a network change the session comes back by itself, or both devices say it ended |
| U13 | A user whose phone is locked or shows another app during a session | The session continues, with a notice on the phone and a way to disconnect from it |
| U14 | A user with an old local-network link | Keeps using it, with a notice that it stops working in the stable release after this work (D51); upgrades it with one scan and a confirmation |
| U15 | A user who unlinks on either device | The link is removed on both |
| U16 | A user with several desktops | One session at a time; another desktop's request asks to switch |
| U17 | A user whose phone is offline, or whose app is closed with notifications off | The desktop says so, with a hint and then "No response" |
| U18 | A user whose phone is locked or away from the desk during a session | Messages and calls reach the user on both devices; opening a message on the phone ends the session (D52), and answering a call there keeps it (Q22, pending) |
| U19 | A user in a call on the desktop when the session reconnects or ends | The call goes on through a short loss, and ends with the session (D53) |

## 3. Product surface

| Where | Master | With this plan |
|---|---|---|
| Android call screen | the app's controls over a WebView page (CallView.android.kt:701-784) | the same screen; the video drawn by the app |
| Calls on Android 8 and 9 | as on other Android versions, in the WebView | as on other Android versions: the WebRTC library is built for Android 6 and later (WebRTC's .gn:59, 70), and the first pull request tests it on Android 8, the app's minimum (android/build.gradle.kts:17) |
| iOS call screen | native calls | unchanged |
| Desktop call | a page of a local server in the default browser (CallView.desktop.kt:176-179); a floating avatar in the chat list opens the contact's chat (ChatListView.desktop.kt:107-151) | the call fills the app's window; Back leads to the chats; a green bar at the top returns to the call; the contact's video in a tile over the chats, dragged to any corner and resized; an eject button in the top right corner of the call and of the tile moves the call to a window of its own, with a button that brings it back (D50); closing that window brings the call back and never ends it |
| Desktop, an incoming call while the window is not focused | a system notification with Accept and Reject (NtfManager.desktop.kt:24-53; only when not focused, :25) | the same notification; Accept brings the window forward with the call |
| Desktop chat list and chat header in a call | a floating call avatar (ChatListView.desktop.kt:107-151); the header's duration and end button (ChatView.kt:1277-1305) | the green bar at the top in place of the avatar; the header's duration and end button stay |
| Desktop devices and screen sharing | the browser's devices and screen picker | a device menu in the call; the app's picker of screens and windows on Windows, macOS and Linux with X11; the system's dialog under Wayland; on macOS, the system's permission dialogs for the app |
| Terminal app | a link to a call page at simplex.chat/call, with browser instructions (View.hs:2721-2758) | one line per call event: the first line of today's output, such as "alice wants to connect with you via WebRTC video call (e2e encrypted)" (View.hs:2723) |
| Earlier terminal app versions, a call | the link opens the call in the browser (View.hs:2724-2726) | the link opens no call: the page is removed with call.js (D5), and the website is deployed from master when the removal is merged (.github/workflows/web.yml:3-13), before the apps' release |
| An app user who calls a contact on the terminal app | the contact answers in a browser | the call is not answered: the caller's app shows "waiting for answer…" until the caller ends the call, as when a contact does not pick up (WebRTC.kt:64; WebRTC.swift:86) |
| Phone "Use from desktop" | "Connect to desktop", scan or a search on the local network; leaving the screen disconnects (ConnectDesktopView.swift:105-110, 163; ConnectDesktopView.kt:117-124) | the list of linked desktops with Connect, "Link a desktop", per-desktop settings; old links in their own section; the session continues off the screen |
| Desktop "Link a mobile" | a QR code with the address and port, with port, firewall and discovery settings | a code for one use, valid 10 minutes, without network settings |
| Desktop "Linked mobiles" | Connect: a new QR code or a search | Connect starts a session from any network; the connection's label; per phone, "Connect without confirmation", off by default (D46) |
| Desktop, a phone's request | none | a dialog with Connect and Not now, unless "Connect without confirmation" is on for that phone (D46) |
| Phone, a desktop's request | none | a sheet with Connect and Not now; a notification when the app is closed; during a call on the phone, over the call screen, and connecting keeps the call (Q22, pending) |
| Both devices in a session | no label of the connection | Local network, Direct or Via relay; Reconnecting; Disconnected with Connect again |
| Phone in the background | iOS: the session stops; Android: a service only while the screen is open (ConnectDesktopView.kt:61-68) | iPhone: a Live Activity, or a notification on iOS 15 to 16.0; Android: a notification for the whole session |
| Notifications of the phone's profiles during a session | on the desktop, as the phone's core sends its events there (Controller.hs:1832-1837); the phone stays on its session screen | on both devices; opening a message on the phone ends the session (D52); a call rings on both, either answers, and the session stays (Q22, pending) |
| A desktop call when the session is lost | not handled: the call goes on with no path for its messages | it goes on while its own connection holds and ends with the session; Disconnect during it asks first on the desktop (D53) |
| A desktop's code opened outside "Link a desktop" | not recognised | an alert that points to Use from desktop (D47) |
| Old local-network links | the only links | a notice that they stop working in the stable release after this work, and "Upgrade link" (D51) |
| Unlink | removes the link on one device (Remote.hs:335-344, 710-718) | removes it on both |

## 4. Flows

Calls on Android and iPhone stay as today; the Android video is drawn by the app.

![U1: a call on the phones](images/1-01-call-phone.svg)

A desktop call opens in the app as on the phones (D2); after Back, the contact's video stays in a tile that the user
drags and resizes, and the call can move to a window of its own and back (D50).

![U2: a desktop call](images/1-02-call-desktop.svg)

![U2: the call in a window of its own](images/1-18-call-desktop-window.svg)

![U2: an incoming call on desktop](images/1-03-call-desktop-incoming.svg)

Under Wayland the system's dialog chooses the screen, as WebRTC leaves the choice to it
(base_capturer_pipewire.cc:197-211 at branch-heads/8127); on macOS the system asks for the app's permissions.

![U3: devices and screen sharing](images/1-04-call-desktop-devices.svg)

While the desktop uses the phone's chats, a call to the phone's profile rings on the desktop, as today: the phone's
core sends its events to the desktop during a session (Controller.hs:1832-1837). The desktop runs the call's audio and
video, and the phone's core sends the call's messages (CallView.desktop.kt:40-59). The phone rings too (D52); either
device answers, and the session stays (Q22, pending).

![U8: a call during a session](images/1-05-call-during-session.svg)

A desktop and a phone are linked once (D16, D19).

![U9: linking](images/1-06-link-first.svg)

![U9: when linking does not work](images/1-15-link-errors.svg)

Either device starts a session (D26); each asks, unless its setting for the other allows it (D27, D46). During a call
on the phone, the request shows over the call, and the call goes on (Q22, pending).

![U10: from the desktop](images/1-07-session-from-desktop.svg)

![U11: from the phone](images/1-08-session-from-phone.svg)

![U12: the path and reconnection](images/1-09-path-and-reconnect.svg)

![U13: in the background](images/1-10-background.svg)

![U14: upgrade of an old link](images/1-11-upgrade-old-link.svg)

![U15: unlink](images/1-12-unlink.svg)

![U16: several desktops](images/1-13-several-desktops.svg)

![U17: no response](images/1-14-no-response.svg)

The phone during a session (D52), and a desktop call when the session is lost (D53).

![U18: the phone during a session](images/1-16-phone-during-session.svg)

![U19: a desktop call when the session is lost](images/1-17-call-session-lost.svg)

What each story does on master, in code:

| Story | Master |
|---|---|
| U1 | Android: a call opens `CallActivity`, full screen (App.kt:227-235; CallActivity.kt:248-260); Back leaves it (CallView.android.kt:358; CallActivity.kt:129-141); a video call continues in picture-in-picture (CallActivity.kt:224-227); the chats show a green bar with the name and the duration (App.kt:167-170, 296-310; ChatListView.android.kt:75-117), whose tap returns (ChatListView.android.kt:47, 52, 61). iOS: `ActiveCallView` over the app (ContentView.swift:70-92); Back (ActiveCallView.swift:321-327, 393-404); a 40-point green bar (ContentView.swift:203-215); picture-in-picture (CallViewRenderers.swift:41-64). Android's video: a WebView page under the app's controls (CallView.android.kt:701-784), with frame encryption only where the WebView has encoded streams (call.ts:690, 1322-1346). |
| U2 | The call page opens in the default browser (CallView.desktop.kt:176-179); closing its tab ends the call (CallView.desktop.kt:299-301); a floating avatar opens the contact's chat (ChatListView.desktop.kt:107-151, 118-123); the chat header shows the duration and an end button (ChatView.kt:1277-1305); an incoming call shows a banner with Reject, Ignore and Accept (IncomingCallAlertView.kt:57-71). |
| U3 | The browser's devices and screen picker; the page's buttons for screen sharing, microphone, end, speaker and camera (packages/simplex-chat-webrtc/src/desktop/call.html:59-75); the macOS app describes the microphone for voice messages only (desktop/build.gradle.kts:90-91). |
| U4 | The invitation shows "no e2e encryption" (WebRTC.kt:132-135); an encrypted call answered without encryption shows the caller "Call is not encrypted" (Subscriber.hs:3182; SimpleXAPI.kt:3521-3523, 3799-3816; SimpleXAPI.swift:3081-3084). |
| U5 | The party that sent the first offer restarts ICE every 10 s; the call ends when it does not reconnect in 30 s (call.ts:312-314, 517-618; WebRTCClient.swift:20-21, 311-346). |
| U6 | ICE servers and the relay policy (CallManager.kt:59-67; SimpleXAPI.kt:82); the relay setting on by default (SimpleXAPI.kt:127; AppAPITypes.swift:2468). |
| U7 | A link to simplex.chat/call with browser instructions (View.hs:2721-2758). |
| U8 | The phone's core sends its events to the desktop (Controller.hs:1832-1837); the desktop takes the invitation with the phone's host id (SimpleXAPI.kt:3515-3516; CallManager.kt:29-49) and sends the call's messages through the phone (CallView.desktop.kt:40-59). |
| U9 | The phone dials the IPv4 address and port of the QR code (device-link plan, section 1); the desktop shows port, firewall and discovery settings (strings.xml:2897, 2904-2905); a failed link points to the local network and the firewall (strings.xml:2870). |
| U10, U11 | Each session needs a new scan or a search on the local network (device-link plan, section 1); leaving the phone's screen disconnects (ConnectDesktopView.swift:105-110; ConnectDesktopView.kt:117-124). |
| U12 | A network change ends the session (device-link plan, section 1); no label of the connection. |
| U13 | iOS: suspending the core stops the session (device-link plan, section 1); Android: the service runs only while the screen is open (ConnectDesktopView.kt:61-68). |
| U14 | Every link is a local-network link. |
| U15 | Unlink removes the record on one device (Remote.hs:335-344, 710-714); the phone refuses it during a session (Remote.hs:718). |
| U16 | The phone refuses a second session while busy (Remote.hs:458). |
| U17 | A search on the local network lasts 60 s on the desktop and 30 s on the phone (device-link plan, section 1). |
| U18 | Android's notifications of messages and calls come from the core's events (SimpleXAPI.kt:3170; CallManager.kt:11-17), which go to the desktop during a session, so the phone shows none. With the iOS background change (D25), the chat stays active in the background (SimpleXApp.swift on `ep/ios-desktop-background`), so the notification extension shows each push as it arrives (NotificationService.swift:366): "Encrypted message or another app event" (simplexmq at `475c496eae`, Notifications/Server/Push/APNS.hs:301); CallKit's call screen comes only when the extension processes messages (NotificationService.swift:652-705). |
| U19 | When a session stops, the desktop switches to its own profiles (SimpleXAPI.kt:3621-3624); nothing ends a call whose messages went through the phone. |

## 5. Principles and rules

| | Rule |
|---|---|
| R1 (U1, U2, U4) | Calls are compatible with master in both directions: the same call messages, VP8 and Opus, and the same format of encrypted frames (D10). Two phone apps of this work use H.264 where both phones encode it in hardware, with a frame format of its own; they tell each other so in the call's messages, and every other call uses VP8 (D11). |
| R2 (U1, U2) | Android and desktop calls use no WebView or browser; every app has one version of WebRTC, built once from one source (D3, D4, D35). |
| R3 (U1, U2, U4) | The apps of this plan encrypt the frames of every call; a call with an app that does not encrypt frames works as today (D6). |
| R4 (U5) | What users experience in calls is at least master's, and battery use is lower, measured against master in the same runs (D14, D38, D39). |
| R5 (U6) | Calls use the user's ICE servers and relay setting as today; with a SOCKS proxy on, a call reaches the relay over TCP through the proxy and sends nothing over UDP (D45). |
| R6 (U2) | A desktop call fills the app's window; Back leads to the chats; a green bar at the top with the contact and the duration returns to the call (D2). After Back, the contact's video stays in a tile that the user drags to any corner and resizes; an eject button, two overlapping rectangles, in the top right corner of the call and of the tile moves the call to a window of its own, which has a button that brings it back (D50); closing that window brings the call back into the app and never ends it. |
| R7 (U3) | Desktop calls keep what the browser gives: audio and video, screen sharing and the choice of devices, which follows the system's default and falls back to it when a device is unplugged (D43). Under Wayland the system's dialog chooses the screen; on macOS the system asks for the app's permission for the camera at the first video call, for the microphone unless allowed for voice messages, and for the screen at the first share. |
| R8 (U7) | The terminal app shows one line per call event (D5). |
| R9 (U1, U2) | A call's video is decoded outside the app's process on Android and desktop, and its packets and audio in it; iOS as today (D7). |
| R10 (U8) | During a session, a call to the phone's profile rings on the desktop and is taken there: its audio and video run between the desktop and the contact, and its messages pass through the phone's core; calls of the desktop's own profiles ring and run on the desktop as today. The phone rings too; a call answered on the phone runs on the phone, with its events there, and the session stays; the device that did not answer stops ringing (Q22, pending). |
| R11 (U9) | One scan of a code for one use, valid 10 minutes, links a desktop; the code of the connection is checked on both devices at the first link only (D16, D19). A desktop's code opened elsewhere on the phone shows an alert that points to Use from desktop (D47). |
| R12 (U9–U12) | Linked devices connect on any networks: directly when they can, through a SimpleX relay otherwise, and over the local network when both are on it (D15, D20, D21). |
| R13 (U10, U11) | Either device starts a session. The phone asks with one tap when the app is open, and with a notification otherwise, whose tap connects; it accepts without a tap only when the app is open and "Connect without asking" is on for that desktop, off by default (D26, D27, D48, D49). The desktop asks for a session that the phone starts, unless "Connect without confirmation" is on for that phone, off by default (D46). During a call on the phone, the request is shown over the call screen, and the session starts with the call going on (Q22, pending). |
| R14 (U10, U17) | A request expires after 2 minutes; the desktop shows a hint after 20 seconds and "No response" when it expires. |
| R15 (U12) | Both devices show how they are connected, Local network, Direct or Via relay, with one line on what each means. |
| R16 (U12) | After a network change, the session reconnects without action for up to 2 minutes; then both devices say it ended, with Connect again. |
| R17 (U13) | A session continues while the phone is locked or in the background (D25): on iOS 17 and later with a Live Activity with Disconnect; on iOS 16.1 to 16.x with a Live Activity whose tap opens the desktop screen; on iOS 15 to 16.0, or with Live Activities off, with a notification with Disconnect; on Android with a notification for the whole session, with Disconnect. |
| R18 (U14) | No new local-network links; an old link keeps working with a notice until the stable release after this work (D51), and one scan with a confirmation on the phone upgrades it, keeping its files (D22, D23, D24). |
| R19 (U15) | Unlinking on either device removes the link on both, also during a session. |
| R20 (U16) | The phone has one session at a time; another desktop's request asks to switch, never without a tap; during a call on the connected desktop, the switch says that the call ends, as Disconnect asks first (D53); a call on the phone goes on (Q22, pending). |
| R21 (U9–U17) | With a SOCKS proxy on, the local path is allowed, and the relay is reached through the proxy over TCP (D29), as for calls (D45). |
| R22 (U9–U16) | A link stays when chat profiles are deleted, and a desktop without a profile can link (D28). |
| R23 | The design is the simplest that meets these rules, built for the end state, without moved code; third-party code as submodules with patch files (D34, D36, D37, D40). |
| R24 (U18) | During a session, both devices show the notifications of the phone's profiles; opening a message notification of the phone's profiles on the phone ends the session at once, in the app and on the lock screen alike (D52); answering a call there keeps the session; a call that rings on both stops on one when the other answers (Q22, pending). |
| R25 (U19) | A desktop call during a session goes on while its own connection holds and ends when its session ends; the phone's core then ends the call with the contact. Disconnect during the call asks first on the desktop and on the phone's session screen; the Disconnect of the phone's Live Activity or notification ends both without asking (D53). A call taken on the phone goes on when the session ends (Q22, pending). |

## 6. System design

The parts and their links, on all platforms:

```mermaid
flowchart TB
  subgraph APP["App process: iOS, Android or desktop"]
    UI["Swift or Kotlin screens:<br>calls, Use from desktop, Linked mobiles"]
    ENG["Call engine<br>iOS: WebRTCClient.swift (D8)<br>Android and desktop: one Kotlin engine"]
    LIB["WebRTC library, one build (D35)<br>peer connections, data channel, frame cryptor"]
    subgraph CORE["libsimplex"]
      CALL["calls: x.call.* signalling,<br>media key, frame encryption"]
      DEV["device link: linked devices, x.rtc.*,<br>sessions, hidden agent user"]
      RC["remote control session over a stream"]
      MQ["simplexmq: SMP agent, remote control, TLS"]
    end
  end
  DEC["video decoding outside the app (D7):<br>Android MediaCodec, desktop helper process"]
  UI --> ENG --> LIB
  UI -->|"commands, events"| CALL
  UI -->|"commands, events"| DEV
  LIB -->|"frames"| CALL
  LIB -->|"video frames"| DEC
  DEV -->|"data channel as a stream (D21)"| RC
  RC --> MQ
  DEV --> LIB
  CALL --> MQ
  DEV --> MQ
  MQ -->|"SMP"| SRV["SMP servers"]
  LIB -->|"ICE, DTLS"| NET["the contact or the linked device;<br>STUN and TURN relays"]
```

The call and the session, drawn together, as both run on the same library and a call can arrive during a session; the
transitions marked D53 end a desktop call with its session:

```mermaid
stateDiagram-v2
  state Call {
    [*] --> Invited: x.call.inv
    Invited --> Connecting: offer, answer
    Connecting --> Connected: ICE connected
    Connected --> Reconnecting: path lost
    Reconnecting --> Connected: ICE restart
    Reconnecting --> Ended: 30 s
    Connected --> Ended: end, either party
    Connected --> Ended: its session ends (D53)
    Reconnecting --> Ended: its session ends (D53)
  }
  note right of Call
    A desktop call of the phone's profile sends its
    messages through the session. While the session
    reconnects, the call keeps its audio and video,
    and its own ICE restart waits for the session.
  end note
  state Session {
    [*] --> Requested: Connect on the desktop, x.rtc.inv
    [*] --> Offered: Connect on the phone, x.rtc.offer
    Offered --> [*]: the desktop declines (D46)
    Requested --> Offered: the phone accepts
    Offered --> SessionConnecting: x.rtc.answer
    SessionConnecting --> SessionConnected: data channel open, remote control connected
    SessionConnected --> SessionReconnecting: path lost
    SessionReconnecting --> SessionConnected: ICE restart
    SessionReconnecting --> [*]: 2 min
    SessionConnected --> [*]: Disconnect, unlink, another desktop, a chat opened on the phone (D52; Q22, pending)
    Requested --> [*]: 2 min, declined
  }
```

During a session the desktop runs the call's media, and the phone's core sends the call's messages.

| Part | Design |
|---|---|
| WebRTC source and build | Google WebRTC M158 (branch-heads/8127), the version that the desktop binding builds; iOS moves to it from M156, the version it ships today (D55); as a submodule of simplex-chat/WebRTC with patch files; one pipeline builds every target, with data channels, and the apps pin each artefact by hash (D34, D35). |
| Packaging | On Android and desktop, one native library of its own, loaded at the first call or session; `app-lib` stays as it is; iOS as today. You asked on 25 Oct why WebRTC cannot be added to the JNI library that links libsimplex; it was considered. That library, `app-lib`, is loaded at every start of the app, also when Android starts it in the background (SimplexApp.kt:76; AppCommon.android.kt:69; desktop Main.kt:66): WebRTC's native code, about 11 MB, would load at every start, a failure to load it would stop the whole app, and `app-lib` would be built with WebRTC's toolchain. A library of its own leaves the start and `app-lib` as today, and a failure to load it stops only calls and the device link; it costs one more library per target. Proposed: the library of its own. |
| Call engine | iOS as today; Android and desktop share one Kotlin engine over the WebRTC Android SDK and webrtc-java; the call screens and their commands stay (D8). |
| Media | Video decoded outside the app's process: Android by MediaCodec, desktop in the video-sandbox helper process; packets and audio in the app's process (D7). Desktop audio: Signal's cubeb module from RingRTC, with PulseAudio loaded when a call starts on Linux (D43). Codecs: Opus; H.264 from the phones' hardware encoders between two phone apps of this work, VP8 otherwise (D11). |
| Frame encryption | One C++ frame cryptor calls the core's encryption, as iOS does today, in today's format (D10), with a frame format of H.264 for calls between new phone apps (D11). |
| TLS of WebRTC | BoringSSL inside the WebRTC library (D44). |
| Linked devices | A linked device has its own SMP connection (D16), owned by a hidden agent user (D28); its entity is chosen by analysis (D17). |
| Pairing | The desktop shows a one-time invitation with the path `/d`, whose data holds the first offer (D19); the phone joins, and the code of the connection is checked once. |
| Built in, as recommended in the device-link plan | The code expires after 10 minutes; a request after 2 minutes, with the desktop's hint at 20 seconds; reconnection lasts up to 2 minutes. A `/d` link, on the host of the SMP server that holds it, opened in a browser shows that server's page, on servers updated for `/d` links: "Open this link in SimpleX Chat on your phone, in Use from desktop." (strip U9); pairing works without the page, as the code is scanned in the app. |
| Sessions | `x.rtc.*` messages over the pair's connection start a session (D18); WebRTC connects directly, over the local network or through a relay (D20); the remote-control session runs over the data channel as a stream, with HTTP/2 (D21). Each device has a setting per link for sessions that the other starts: "Connect without asking" on the phone (D27), "Connect without confirmation" on the desktop (D46). |
| During a session | The phone's core sends its events to the desktop and also passes the notifications of its messages to the phone's app; opening one on the phone ends the session (D52); each call runs on the device that took it, with its events sent there, and an invitation goes to both (Q22, pending); a desktop call ends with its session (D53). |
| Old links | Local-network links keep today's code and their files, with a notice, until the stable release after this work (D51); the upgrade reuses their records (D23). |
| Network | Calls and sessions use the ICE servers and static TURN credentials (D13); with a SOCKS proxy, calls and the device link reach the relay through it over TCP (D29, D45). |
| Background | iPhone: silent audio and a Live Activity, or a notification on iOS 15 to 16.0 (D25); Android: the foreground service for the whole session. |
| Screen capture | Windows, macOS and Linux with X11: the app lists screens and windows; Linux with Wayland: the system's portal dialog (base_capturer_pipewire.cc:197-211 at branch-heads/8127), which webrtc-java builds for Linux (its dependencies/webrtc/CMakeLists.txt:166-170 at `045b78d89b`); macOS: the system's permission dialogs, with the app's descriptions of the camera and the microphone, which today describes voice messages only (desktop/build.gradle.kts:90-91). |
| Measurement | The measures of D39 against master, on desktop runners, the Android emulator, the iPhone simulator and one real older Android phone (D41). |
| Release | Calls and the device link in one beta release; until then the work stays on its beta branch (D32). |
| Removed | call.js, its pages and tests, the desktop's local call server, the Android call WebView, and the terminal app's call command (D5). |

Part 3 takes over the detail of the library plan and of the device-link plan, which this plan supersedes; the library
plan is in git history (plans/2026-12-13-webrtc-library at `23c9de8481`), and the device-link plan is on
`ep/device-link`.

## 7. Core types

Types that cross components, unchanged:

```kotlin
// call screens ↔ call engine (WebRTC.kt:89-117)
@Serializable sealed class WCallCommand   // capabilities, start, offer, answer, ice, media, end, camera
@Serializable sealed class WCallResponse  // capabilities, offer, answer, ice, connection, connected, peerMedia, end, ended
```

```c
// frame cryptor ↔ core (SimpleX.h:33-34)
extern char *chat_encrypt_media(chat_ctrl ctl, char *key, char *frame, int len);
extern char *chat_decrypt_media(char *key, char *frame, int len);
```

New, for the device link:

```haskell
data LinkedDevice = LinkedDevice
  { linkedDeviceId :: LinkedDeviceId,
    deviceRole :: DeviceRole,          -- mobile or desktop: the role of the other device
    linkStatus :: LinkStatus,          -- invited, joined, linked
    localName :: Maybe Text,
    connectWithoutAsking :: Bool
  }

data DevicePath = DPLocal | DPDirect | DPRelay

data RtcEndReason = RERDisconnected | RERDeclined | RERSwitched | RERExpired | RERFailed
```
