# Calls and the device link

Part 1 of the plan, for people: what users see and do, then the design at the level of its parts. Decisions:
[2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md). No work starts before this part is
accepted (D1); the specification, part 3, follows.

Citations are files of this repository at master `e574221e16` (12 Dec 2026).

## 1. Problem

On desktop, each call opens the browser, and on Android, frame encryption and call quality depend on the WebView the
phone has. A phone and a desktop link only on a local network that lets them connect, each session needs a new scan
or a search on both devices, and a session ends at any network change or when the phone's screen closes.

Not in this plan: the in-app browser (D33), and using the phone's own chats while a desktop uses them, which is later
work.

## 2. User stories

Calls:

| | Who, when | Outcome |
|---|---|---|
| U1 | An Android or iPhone user who makes or receives a call, also from the lock screen or in the background | The call as today: the call screen, Back to the chats with a green bar to return, video in picture-in-picture; on Android, frame encryption on every phone |
| U2 | A desktop user who makes or receives a call | The call opens in the app as on the phones (D2): it fills the window, Back leads to the chats, and a bar at the top returns to the call; no browser opens |
| U3 | A desktop user in a call | Chooses the microphone, speaker and camera, and shares a screen or a window, in the call |
| U4 | A user who calls a contact with an earlier app version, or is called by one | The call connects as today, with the encryption status shown as today (D6) |
| U5 | A user on a lossy or slow network, or whose network changes during a call | The call connects and recovers at least as on master, with less battery use (D14) |
| U6 | A user who set their own ICE servers or "always use relay" | Calls use them as today |
| U7 | A terminal app user whom a contact calls | One line says that the contact calls; calls are made in the mobile and desktop apps (D5) |
| U8 | A user whose desktop uses the phone's chats when a contact calls | The call rings on the desktop and is taken there, as today |

The device link:

| | Who, when | Outcome |
|---|---|---|
| U9 | A user who links a phone and a desktop for the first time, on any networks | One scan of a code on the desktop, and one check of a code on both devices; never again |
| U10 | A user at the desktop who wants the phone's chats | One click on the desktop; the phone accepts with one tap, or without a tap if the user allowed it for that desktop |
| U11 | A user at the phone who wants to use the desktop | One tap on the phone; the desktop shows the phone's chats |
| U12 | A user in a session | Sees how the devices are connected; after a network change the session comes back by itself, or both devices say it ended |
| U13 | A user whose phone is locked or shows another app during a session | The session continues, with a notice on the phone and a way to disconnect from it |
| U14 | A user with an old local-network link | Keeps using it, with a notice; upgrades it with one scan and a confirmation |
| U15 | A user who unlinks on either device | The link is removed on both |
| U16 | A user with several desktops | One session at a time; another desktop's request asks to switch |
| U17 | A user whose phone is offline, or whose app is closed with notifications off | The desktop says so, with a hint and then "No response" |

## 3. Product surface

| Where | Master | With this plan |
|---|---|---|
| Android call screen | the app's controls over a WebView page (CallView.android.kt:701-784) | the same screen; the video drawn by the app |
| iOS call screen | native calls | unchanged |
| Desktop call | a page of a local server in the default browser (CallView.desktop.kt:176-179); a floating avatar in the chat list opens the contact's chat (ChatListView.desktop.kt:107-151) | the call fills the app's window; Back leads to the chats; a green bar at the top returns to the call; the contact's video meanwhile: question Q17 |
| Desktop devices and screen sharing | the browser's devices and screen picker | a device menu and a picker of screens and windows in the call |
| Terminal app | a link to a call page at simplex.chat/call | one line per call event |
| Phone "Use from desktop" | "Connect to desktop", scan or a search on the local network; leaving the screen disconnects (ConnectDesktopView.swift:105-110, 163; ConnectDesktopView.kt:117-124) | the list of linked desktops with Connect, "Link a desktop", per-desktop settings; old links in their own section; the session continues off the screen |
| Desktop "Link a mobile" | a QR code with the address and port, with port, firewall and discovery settings | a code for one use, valid 10 minutes, without network settings |
| Desktop "Linked mobiles" | Connect: a new QR code or a search | Connect starts a session from any network; the connection's label |
| Phone, a desktop's request | none | a sheet with Connect and Not now; a notification when the app is closed |
| Both devices in a session | no label of the connection | Local network, Direct or Via relay; Reconnecting; Disconnected with Connect again |
| Phone in the background | iOS: the session stops; Android: a service only while the screen is open (ConnectDesktopView.kt:61-68) | iPhone: a Live Activity; Android: a notification for the whole session |
| Unlink | removes the link on one device (Remote.hs:335-344, 710-718) | removes it on both |

## 4. Flows

Calls on Android and iPhone stay as today; the Android video is drawn by the app.

![U1: a call on the phones](images/1-01-call-phone.svg)

A desktop call opens in the app as on the phones (D2).

![U2: a desktop call](images/1-02-call-desktop.svg)

![U2: an incoming call on desktop](images/1-03-call-desktop-incoming.svg)

![U3: devices and screen sharing](images/1-04-call-desktop-devices.svg)

While the desktop uses the phone's chats, a call to the phone's profile rings on the desktop, as today: the phone's
core sends its events to the desktop during a session (Controller.hs:1832-1837).

![U8: a call during a session](images/1-05-call-during-session.svg)

A desktop and a phone are linked once (D16, D19).

![U9: linking](images/1-06-link-first.svg)

Either device starts a session (D26).

![U10: from the desktop](images/1-07-session-from-desktop.svg)

![U11: from the phone](images/1-08-session-from-phone.svg)

![U12: the path and reconnection](images/1-09-path-and-reconnect.svg)

![U13: in the background](images/1-10-background.svg)

![U14: upgrade of an old link](images/1-11-upgrade-old-link.svg)

![U15: unlink](images/1-12-unlink.svg)

![U16: several desktops](images/1-13-several-desktops.svg)

![U17: no response](images/1-14-no-response.svg)

## 5. Principles and rules

| | Rule |
|---|---|
| R1 (U1, U2, U4) | Calls are compatible with master in both directions: the same call messages, VP8 and Opus, and the same format of encrypted frames (D10, D11). |
| R2 (U1, U2) | Android and desktop calls use no WebView or browser; every app has one version of WebRTC, built once from one source (D3, D4, D35). |
| R3 (U1, U2, U4) | The apps of this plan encrypt the frames of every call; a call with an app that does not encrypt frames works as today (D6). |
| R4 (U5) | What users experience in calls is at least master's, and battery use is lower, measured against master in the same runs (D14, D38, D39). |
| R5 (U6) | Calls use the user's ICE servers and relay setting as today. |
| R6 (U2) | A desktop call fills the app's window; Back leads to the chats; a green bar at the top with the contact and the duration returns to the call (D2). |
| R7 (U3) | Desktop calls keep what the browser gives: audio and video, screen sharing and the choice of devices. |
| R8 (U7) | The terminal app shows one line per call event (D5). |
| R9 (U1, U2) | A call's video is decoded outside the app's process on Android and desktop, and its packets and audio in it; iOS as today (D7). |
| R10 (U8) | During a session, calls of the phone's profiles ring on the desktop and are taken there, as today. |
| R11 (U9) | One scan of a code for one use, valid 10 minutes, links a desktop; the code of the connection is checked on both devices at the first link only (D16, D19). |
| R12 (U9–U12) | Linked devices connect on any networks: directly when they can, through a SimpleX relay otherwise, and over the local network when both are on it (D15, D20, D21). |
| R13 (U10, U11) | Either device starts a session. The phone asks with one tap when the app is open, and with a notification otherwise; it accepts without a tap only when the app is open and "Connect without asking" is on for that desktop, off by default (D26, D27). A session that the phone starts: question Q13. |
| R14 (U10, U17) | A request expires after 2 minutes; the desktop shows a hint after 20 seconds and "No response" when it expires. |
| R15 (U12) | Both devices show how they are connected, Local network, Direct or Via relay, with one line on what each means. |
| R16 (U12) | After a network change, the session reconnects without action for up to 2 minutes; then both devices say it ended, with Connect again. |
| R17 (U13) | A session continues while the phone is locked or in the background: the iPhone with a Live Activity (D25), Android with a notification for the whole session, both with Disconnect. |
| R18 (U14) | No new local-network links; an old link keeps working with a notice, and one scan with a confirmation on the phone upgrades it, keeping its files (D22, D23, D24). |
| R19 (U15) | Unlinking on either device removes the link on both, also during a session. |
| R20 (U16) | The phone has one session at a time; another desktop's request asks to switch, never without a tap. |
| R21 (U9–U17) | With a SOCKS proxy on, the local path is allowed, and the relay is reached through the proxy over TCP (D29); calls through the proxy: question Q12. |
| R22 (U9–U16) | A link stays when chat profiles are deleted, and a desktop without a profile can link (D28). |
| R23 | The design is the simplest that meets these rules, built for the end state, without moved code; third-party code as submodules with patch files (D34, D36, D37, D40). |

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

The call and the session, drawn together, as both run on the same library and a call can arrive during a session:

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
  }
  state Session {
    [*] --> Requested: Connect on the desktop, x.rtc.inv
    [*] --> Offered: Connect on the phone, x.rtc.offer
    Requested --> Offered: the phone accepts
    Offered --> SessionConnecting: x.rtc.answer
    SessionConnecting --> SessionConnected: data channel open, remote control connected
    SessionConnected --> SessionReconnecting: path lost
    SessionReconnecting --> SessionConnected: ICE restart
    SessionReconnecting --> [*]: 2 min
    SessionConnected --> [*]: Disconnect, unlink, another desktop
    Requested --> [*]: 2 min, declined
  }
```

During a session the desktop runs the call's media, and the phone's core sends the call's messages.

| Part | Design |
|---|---|
| WebRTC source and build | Google WebRTC M156, the version iOS ships, as a submodule of simplex-chat/WebRTC with patch files; one pipeline builds every target, with data channels, and the apps pin each artefact by hash (D34, D35). |
| Packaging | On Android and desktop, one native library of its own, loaded at the first call or session; `app-lib` stays as it is; iOS as today. |
| Call engine | iOS as today; Android and desktop share one Kotlin engine over the WebRTC Android SDK and webrtc-java; the call screens and their commands stay (D8). |
| Media | Video decoded outside the app's process: Android by MediaCodec, desktop in the video-sandbox helper process; packets and audio in the app's process (D7). Desktop audio: question Q7. Codecs: question Q4. |
| Frame encryption | One C++ frame cryptor calls the core's encryption, as iOS does today, in today's format (D10). |
| TLS of WebRTC | question Q10. |
| Linked devices | A linked device has its own SMP connection (D16), owned by a hidden agent user (D28); its entity is chosen by analysis (D17). |
| Pairing | The desktop shows a one-time invitation with the path `/d`, whose data holds the first offer (D19); the phone joins, and the code of the connection is checked once. A `/d` link opened in a browser shows a server page that says to open it in Use from desktop. |
| Sessions | `x.rtc.*` messages over the pair's connection start a session (D18); WebRTC connects directly, over the local network or through a relay (D20); the remote-control session runs over the data channel as a stream, with HTTP/2 (D21). |
| Old links | Local-network links keep today's code and their files, with a notice; the upgrade reuses their records (D23). |
| Network | Calls and sessions use the ICE servers and static TURN credentials (D13); with a SOCKS proxy, the device link reaches the relay through it over TCP (D29); calls: question Q12. |
| Background | iPhone: silent audio and a Live Activity (D25); Android: the foreground service for the whole session. |
| Measurement | The measures of D39 against master, on desktop runners, the Android emulator, the iPhone simulator and one real older Android phone (D41). |
| Release | Calls and the device link in one beta release; until then the work stays on its beta branch (D32). |
| Removed | call.js, its pages and tests, the desktop's local call server, the Android call WebView, and the terminal app's call command (D5). |

The library plan (plans/2026-12-13-webrtc-library) and the device-link plan (`ep/device-link`) hold the detail that
part 3 of this plan will take over.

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
