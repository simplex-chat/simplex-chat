# WebRTC library for all calls

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions:
[questions.md](questions.md). The specification (part 3) follows the answers to the questions.

Citations are files of this repository at master `e574221e16` (13 Dec 2026), unless another repository is named.

## 1. Problem

Calls run on four different WebRTC engines: the WebRTC library in the iOS app, the system WebView on Android, the
user's browser on desktop, and the simplex.chat/call page for the terminal app. On Android and desktop, frame
encryption, quality and reconnection depend on the WebView or the browser that the user has, and each desktop call
opens a browser tab.

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | An Android user who makes or receives an audio or video call, also from the lock screen, in the background or in picture-in-picture | The call works as today, with frame encryption on every phone, whatever its WebView |
| U2 | A desktop user who makes or receives a call | The call shows in the app, with the microphone, speaker, camera and shared screen chosen in the app; no browser opens |
| U3 | An iPhone user | Calls work as today, with CallKit and VoIP pushes, also with contacts on Android and desktop |
| U4 | A user who calls a contact with an earlier app version, or is called by one | The call connects as today, with the encryption status shown as today |
| U5 | A user on a lossy or slow network, or whose network changes during a call | The call connects, looks, sounds and recovers at least as on master |
| U6 | A user who set their own ICE servers or "always use relay" | The call uses them as today |
| U7 | A user of the terminal app | Calls through the simplex.chat/call page, as today |

## 3. Product surface

| Where | Master | With this change |
|---|---|---|
| Android call screen | a WebView page under the app's controls (CallView.android.kt:701-784) | the same controls; videos drawn by the app |
| Desktop call | a browser tab at `localhost:50395` (CallView.desktop.kt:26-28, 179) | the app's own call view: videos, controls, a menu of microphone, speaker and camera, a picker of screens and windows to share; its place is question Q3 |
| iOS call screen | WebRTC's iOS SDK (WebRTCClient.swift) | unchanged |
| Settings | ICE servers, relay, CallKit | unchanged |
| Alerts | "Error initializing WebView" on Android (CallView.android.kt:772-778), "Unable to open browser" on desktop (CallView.desktop.kt:180-186) | removed, as nothing they report remains |

![The two options for the desktop call view, question Q3](images/1-01-desktop-call.svg)

## 4. Flows

Signalling and the order of messages stay as on master: only the call engine in the middle of each app changes, from
call.js in a WebView or browser to a native engine on the same library as iOS.

```mermaid
sequenceDiagram
  participant UA as Caller's app
  participant EA as Caller's call engine
  participant CA as Caller's core
  participant CB as Callee's core
  participant EB as Callee's call engine
  participant UB as Callee's app
  UA->>EA: capabilities
  EA-->>UA: encryption: true
  UA->>CA: apiSendCallInvitation
  CA->>CB: x.call.inv with a DH key
  CB-->>UB: callInvitation with the shared key
  UB->>EB: start: key, ICE servers, relay
  EB-->>UB: offer, candidates gathered in 750 ms
  UB->>CB: apiSendCallOffer
  CB->>CA: x.call.offer
  CA-->>UA: callOffer with the shared key
  UA->>EA: offer
  EA-->>UA: answer, candidates
  UA->>CA: apiSendCallAnswer
  CA->>CB: x.call.answer
  CB-->>UB: callAnswer
  UB->>EB: answer
  EA-->>EB: ICE, DTLS-SRTP, frames encrypted with the shared key
  EA-->>UA: connection: connected
  UA->>CA: apiCallStatus connected
```

The call engine is WebRTCClient.swift on iOS (unchanged) and the native engine of this change on Android and desktop.
Later candidates follow every 1.5 s for 12 s (call.ts:381-432; WebRTCClient.swift:292-309).

A frame of audio or video:

```mermaid
flowchart LR
  E["encoder: VP8 or Opus"] --> F["frame cryptor"]
  F -->|"key, frame"| C["core: chat_encrypt_media"]
  C -->|"clear header, ciphertext, tag, IV"| F
  F --> P["packetizer, SRTP"]
```

Reconnection, unchanged: a connected call that loses its path shows "reconnecting"; the party that sent the first offer
restarts ICE every 10 s; the call ends when it does not reconnect in 30 s (call.ts:312-314, 517-618;
WebRTCClient.swift:20-21, 311-346).

```mermaid
stateDiagram-v2
  [*] --> Connecting: offer or answer set
  Connecting --> Connected: ICE connected
  Connecting --> Ended: not connected in 30 s
  Connected --> Reconnecting: ICE disconnected or failed, peer from version 22
  Connected --> Ended: ICE disconnected or failed, earlier peer
  Reconnecting --> Connected: ICE restart succeeded
  Reconnecting --> Ended: 30 s
  Connected --> Ended: end, either party
```

## 5. Principles and rules

| | Rule |
|---|---|
| R1 (U3, U4) | Calls are compatible with master in both directions: the `x.call.*` messages, SDP in LZ-string JSON, the 4 transceivers by mid (microphone, camera, screen audio, screen video), VP8 and Opus, and the frame format: clear header of 1 byte (audio), 10 bytes (VP8 key frame) or 3 bytes (VP8 delta frame), AES-256-GCM ciphertext, 16-byte tag, 12-byte IV (Mobile/WebRTC.hs:46-79; call.ts:1768-1833). |
| R2 (U1, U2) | The Android and desktop apps use no WebView or browser for calls; every app runs one version of WebRTC, built by one pipeline from the same source and patch files. |
| R3 (U1, U2) | Every app of this change encrypts frames on every call; a call with an app that does not encrypt frames is handled as the answer to question Q2 states. |
| R4 (U5) | Connection time, video resolution and frame rate, audio concealment and recovery after a path change are at least master's, measured in the same network scenarios before release. |
| R5 (U6) | ICE servers, the relay policy and the reconnection of peers from version 22 are used as on master (CallManager.kt:59-67; SimpleXAPI.kt:82). |
| R6 (U7) | The terminal app's calls through simplex.chat/call are unchanged (View.hs:2721-2742). |
| R7 (U1, U2) | Each Android and desktop app has one copy of WebRTC, inside its existing JNI library, so that the device link later uses the same copy (D2). |
| R8 | Third-party code is a git submodule with our changes as patch files; the libraries built from it are made by our CI and pinned by hash (D9). |
| R9 | The change is the smallest that meets these rules: the call screens and the command and response types between the apps and the engine are kept; code is changed where it is, never moved (D10, D11). |
| R10 (U2) | Desktop keeps everything the browser call has: screen sharing, choice of devices, audio and video calls. |

## 6. System design

Today and with this change, per platform:

```mermaid
flowchart TB
  subgraph iOS["iOS: unchanged"]
    IV["SwiftUI call views"] --> IW["WebRTCClient.swift"]
    IW --> IF["WebRTC.framework<br>M156 + frame encryption patch"]
  end
  subgraph AND["Android"]
    AV["Compose call views"] --> AE["call engine, Kotlin<br>was: call.js in WebView"]
    AE --> AS["WebRTC Android SDK"]
    AS --> AL["app-lib: JNI, libwebrtc,<br>frame cryptor"]
  end
  subgraph DSK["Desktop"]
    DV["Compose call view<br>was: browser tab"] --> DE["call engine, Kotlin<br>was: call.js in a browser"]
    DE --> DJ["webrtc-java"]
    DJ --> DL["app-lib: JNI, libwebrtc,<br>frame cryptor"]
  end
  CORE["libsimplex: x.call.* signalling,<br>media key, chat_encrypt_media"]
  IF -->|"frames"| CORE
  AL -->|"frames"| CORE
  DL -->|"frames"| CORE
```

The Android and desktop engine in this diagram is the recommended answer to question Q1; part 3 follows the answer.

One build of WebRTC for every app:

```mermaid
flowchart LR
  SRC["Google WebRTC<br>branch-heads/8078, M156"] --> REPO["simplex-chat/WebRTC:<br>build scripts, patch files"]
  REPO --> CI["its CI"]
  CI --> X1["iOS: xcframework, as today"]
  CI --> X2["Android: static libraries per ABI,<br>Android SDK classes"]
  CI --> X3["Linux, macOS, Windows:<br>static libraries"]
  X1 -->|"revision and checksum"| APP1["iOS app target"]
  X2 -->|"hash"| APP2["Android app-lib"]
  X3 -->|"hash"| APP3["desktop app-lib"]
```

What exists today, in code:

| Platform | Engine | WebRTC | Frame encryption | Code |
|---|---|---|---|---|
| iOS | WebRTCClient.swift | Google M156 (`branch-heads/8078`) with one patch that adds frame encryption to the iOS SDK, built by simplex-chat/WebRTC on macOS runners, as a binary package | the core's `chat_encrypt_media` and `chat_decrypt_media`, from the patch's delegate | project.pbxproj:2907-2914; simplex-chat/WebRTC `7771ab09`: Package.swift, webrtc-build.yml, patches/0001-Frame-encryption-in-non-native-API.patch; WebRTCClient.swift:626-660 |
| Android | call.js in the system WebView | the WebView's | WebCrypto in JavaScript, only where the WebView has encoded streams | CallView.android.kt:701-784; call.ts:690, 1322-1346, 1509-1514 |
| Desktop | call.js in the default browser, through a local server and a WebSocket | the browser's | WebCrypto, in a worker where the browser allows | CallView.desktop.kt:168-280; ui.ts:2-3 |
| Terminal | call.js on simplex.chat/call, commands pasted by the user | the browser's | WebCrypto | View.hs:2721-2742; packages/simplex-chat-webrtc/src/webcall.html |
| Core | signalling `x.call.*`, call versions, media key by HKDF | none | `chat_encrypt_media`, `chat_decrypt_media` | Call.hs:47-91; Commands.hs:1581-1677; Subscriber.hs:3137-3257; Mobile.hs:158-160; Mobile/WebRTC.hs:46-79 |

The JNI library of the Android and desktop apps, `app-lib`, is linked with libsimplex and contains only the JNI
functions of the core today (cpp/android/CMakeLists.txt:17-24, 70-78; cpp/desktop/CMakeLists.txt:47-76;
AppCommon.android.kt:69; desktop Main.kt:66).

### Parts

The parts below are the design proposed for approval with this part; the options each part was chosen over, with
their costs, are on the plan's page.

| Part | Mechanics |
|---|---|
| Source | Google WebRTC `branch-heads/8078` (M156), the version iOS ships, with our patch files. |
| Build | simplex-chat/WebRTC builds every target from that source and the patch files in its CI; the apps pin each artefact by hash. |
| Packaging | On Android and desktop, libwebrtc is linked statically into `app-lib`, which exports only its JNI functions; iOS keeps WebRTC.framework in the app target only (project.pbxproj:782, 1428). |
| TLS library | WebRTC's BoringSSL stays inside `app-lib` with hidden symbols; a build of WebRTC against the app's OpenSSL is measured in the first pull request and replaces it if it needs no patches of WebRTC's sources. |
| Android binding | WebRTC's Android SDK: its Java classes, and its JNI compiled into `app-lib`. |
| Desktop binding | webrtc-java as a git submodule with patch files, its JNI compiled into `app-lib` against our libwebrtc. |
| Call engine | One Kotlin engine in common code (question Q1), on a platform interface implemented over the Android SDK and over webrtc-java; it takes `WCallCommand` and returns `WCallResponse`, so the call screens stay. |
| Frame encryption | One C++ frame cryptor in `app-lib` calls the core's `chat_encrypt_media` and `chat_decrypt_media`, as iOS does (WebRTCClient.swift:626-660). |
| Audio | Android: WebRTC's Java audio module (D5). Desktop: WebRTC's own audio modules, measured against master on each OS. |
| Windows | `app-lib` built with clang-cl and Microsoft's C runtime; libsimplex exports `chat_free` for the strings that `app-lib` frees (cpp/desktop/simplex-api.c:71). |
| Android NDK | `app-lib` built with the NDK and C++ library of the libwebrtc build, in place of NDK 23.1 (android/build.gradle.kts:127); the minimum stays Android 8 (common/build.gradle.kts:163). |
| Measurement | master's call.js in Chromium and two native engines on desktop Linux, through the relays and network scenarios of #8403, in CI; then the Android emulator and the iOS simulator; a real device only with approval (D14). |

### Work this builds on

| Work | What it has | How this plan uses it |
|---|---|---|
| iOS, master (`c16200e57`, 5 Nov) | native calls on M156, VP8 and Opus only | unchanged; the same build feeds Android and desktop |
| simplex-chat/WebRTC | build scripts and the frame encryption patch for iOS | extended to Android and desktop targets |
| `sh/desktop-native-calls` (shum, 22–24 Oct, not merged) | a Kotlin engine on webrtc-java with today's commands and responses, a desktop call view, device menu, screen picker; Signal's M154, cubeb audio, Java frame encryption | the engine and views, taken into common code on our libwebrtc; frame encryption through the core |
| #8403 and the series on `calls/tip` (gitsper, 30 Nov–9 Dec, open) | measurements of call setup and quality; changes of call.js, of the iOS client and of the core | the measurements as master's baseline; the changes: questions Q4 and Q5 |

## 7. Core types

Unchanged types that cross components:

```kotlin
// call screens ↔ call engine, as JSON (WebRTC.kt:89-117; iOS: WebRTC.swift:119-325, without the last four commands)
@Serializable sealed class WCallCommand   // capabilities, start, offer, answer, ice, media, end, camera, description, layout, permission
@Serializable sealed class WCallResponse  // capabilities, offer, answer, ice, connection, connected, peerMedia, end, ended, ok, error
```

```c
// frame cryptor ↔ core (SimpleX.h:33-34; Mobile.hs:158-160; exported in flake.nix:471-473 and libsimplex.dll.def:24-25)
// the frame is changed in place; the result is an error message or ""
extern char *chat_encrypt_media(chat_ctrl ctl, char *key, char *frame, int len);
extern char *chat_decrypt_media(char *key, char *frame, int len);
```

```haskell
-- core ↔ apps (Call.hs:197-200)
data CallCapabilities = CallCapabilities {encryption :: Bool}
```

The platform interface of the Kotlin engine is declared in part 3, after question Q1.

## 8. What users see, compared with master

| Who | Master | With this change |
|---|---|---|
| An Android user in a call | call.js in the WebView; video in the page | the same screens and controls; video from the native engine; picture-in-picture as today |
| An Android user whose WebView has no encoded streams | the call without frame encryption, shown as "no e2e encryption" | the call with frame encryption |
| An Android user whose WebView fails to start | the alert "Error initializing WebView" | calls work |
| A desktop user who makes or answers a call | a browser tab; the browser asks for the microphone and camera; frame encryption where the browser supports it | the app's call view; the system asks once for the app's microphone and camera on macOS; frame encryption always |
| A desktop user who chooses devices | the browser's default devices | a menu of microphone, speaker and camera in the call |
| A desktop user who shares the screen | the browser's picker | the app's picker of screens and windows |
| A desktop user without a default browser | the alert "Unable to open browser" | calls work |
| An iPhone user | native calls | unchanged |
| A contact with an earlier version | calls work | calls work (R1); without frame encryption, question Q2 |
| A terminal app user | simplex.chat/call | unchanged |
| An Android or desktop user who installs the app | the app without WebRTC | larger by WebRTC: about 11.5 MB on Android arm64, 6.6 MB on armv7 and 11.3 MB on Linux x64, as measured on 24 Oct in the earlier WebRTC work; measured again in the first pull request |
