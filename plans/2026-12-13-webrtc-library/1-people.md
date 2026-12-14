# WebRTC library for all calls

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions:
[questions.md](questions.md). The specification (part 3) follows the answers to the questions.

Citations are files of this repository at master `e574221e16` (13 Dec 2026), unless another repository is named;
"branch-heads/8078" is Google's WebRTC M156 at webrtc.googlesource.com.

## 1. Problem

Calls run on four different WebRTC engines: the WebRTC library in the iOS app, the system WebView on Android, the
user's browser on desktop, and the simplex.chat/call page for the terminal app. On Android and desktop, frame
encryption, quality and reconnection depend on the WebView or the browser that the user has, and each desktop call
opens the browser.

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | An Android user who makes or receives an audio or video call, also from the lock screen, in the background or in picture-in-picture | The call works as today, with frame encryption on every phone, whatever its WebView |
| U2 | A desktop user who makes or receives a call | The call shows in the app, with the microphone, speaker, camera and shared screen chosen in the app; no browser opens |
| U3 | An iPhone user | Calls work as today, with CallKit and VoIP pushes, also with contacts on Android and desktop |
| U4 | A user who calls a contact with an earlier app version, or is called by one | The call connects as today (D18), with the encryption status shown as today |
| U5 | A user on a lossy or slow network, or whose network changes during a call | The call connects, looks, sounds and recovers at least as on master |
| U6 | A user who set their own ICE servers or "always use relay" | The call uses them as today |
| U7 | A user of the terminal app whom a contact calls | Sees one line saying that the contact calls; calls are made in the mobile and desktop apps (D16) |

## 3. Product surface

| Where | Master | With this change |
|---|---|---|
| Android call screen | a WebView page under the app's controls (CallView.android.kt:701-784) | the same controls; videos drawn by the app |
| Desktop call | the call page at `localhost:50395` in the default browser, in a tab or a window as the browser chooses (CallView.desktop.kt:26-28, 179) | the app's own call view: videos, controls, a menu of microphone, speaker and camera, a picker of screens and windows to share; its place is question Q3 |
| iOS call screen | WebRTC's iOS SDK (WebRTCClient.swift) | unchanged |
| Settings | ICE servers, relay, CallKit | unchanged |
| Alerts | "Error initializing WebView" on Android (CallView.android.kt:772-778), "Unable to open browser" on desktop (CallView.desktop.kt:180-186) | replaced by one alert on both platforms when the WebRTC library fails to load at a call |

![The options for the desktop call view, question Q3](images/1-02-desktop-call-as-phones.svg)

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
  Connecting --> Ended: ICE failed or disconnected
  Connected --> Reconnecting: ICE disconnected or failed, peer from version 22
  Connected --> Ended: ICE disconnected or failed, earlier peer
  Reconnecting --> Connected: ICE restart succeeded
  Reconnecting --> Ended: 30 s
  Connected --> Ended: end, either party
```

Before the first connection, call.js reports the state after 30 s and ends the call only in the states failed or
disconnected (call.ts:500, 514, 550-561); the iOS client fails ICE after 30 s without a response
(WebRTCClient.swift:163).

## 5. Principles and rules

| | Rule |
|---|---|
| R1 (U3, U4) | Calls are compatible with master in both directions: the `x.call.*` messages, SDP in LZ-string JSON, the 4 transceivers by mid (microphone, camera, screen audio, screen video), peers of earlier versions with 2 transceivers (call.ts:765, 793, 1589-1614; WebRTCClient.swift:225, 256, 473-490), VP8 and Opus, and the frame format: clear header of 1 byte (audio), 10 bytes (VP8 key frame) or 3 bytes (VP8 delta frame), AES-256-GCM ciphertext, 16-byte tag, 12-byte IV (Mobile/WebRTC.hs:46-79; call.ts:1768-1833). |
| R2 (U1, U2) | The Android and desktop apps use no WebView or browser for calls; every app runs one version of WebRTC, built by one pipeline from the same source commit and patch files. |
| R3 (U1, U2, U4) | Every app of this change encrypts frames on every call; a call with an app that does not encrypt frames works as today (D18): the invitation shows "no e2e encryption" (WebRTC.kt:132-135), and when the contact answers an encrypted call without encryption, the caller chooses in the alert "Call is not encrypted" (Subscriber.hs:3182; SimpleXAPI.kt:3521-3523, 3799-3816; SimpleXAPI.swift:3081-3084); until a release that the user names. |
| R4 (U5) | What users experience in calls is at least master's (D12), and battery use in calls is lower than master's (D19), on the measures, networks and devices of D22, with master measured in the same runs before release. |
| R5 (U6) | ICE servers, the relay policy and the reconnection of peers from version 22 are used as on master (CallManager.kt:59-67; SimpleXAPI.kt:82). |
| R6 (U7) | The terminal app's `/call` command (Commands.hs:6992) and the browser instructions and links of its call output (View.hs:2721-2758) are removed (D16), and each call event is shown as one line; the core's `/_call` commands, which the apps use, stay in the parser that the terminal app shares (Commands.hs:6991, 6993-6999). |
| R7 (U1, U2) | Each Android and desktop app has one copy of WebRTC, with data channels built in, which the device link later uses too. |
| R8 | Third-party code, WebRTC's source and webrtc-java included, is a git submodule with our changes as patch files (D9); the dependencies that WebRTC's DEPS file pins at that commit, git repositories and 39 CIPD packages of prebuilt tools, are fetched by gclient when it builds, not as git submodules, within D9's purpose: fetched at the versions that the pinned commit's DEPS fixes, nothing third-party copied into our repositories; the libraries and Java classes built from it are pinned by hash in the apps (D17). |
| R9 | The change is the smallest that meets these rules: the call screens and the command and response types between the apps and the engine are kept, except the commands that only the web page uses (`permission`, `description`, `layout`; WebRTC.kt:92, 99, 100), which are removed with it (D13); code is changed where it is, never moved (D10, D11). |
| R10 (U2) | Desktop keeps everything the browser call has: screen sharing, choice of devices, audio and video calls; on macOS the system asks for the app's permission to record the screen, as it asks for the browser's today; on Linux, screens are captured with PipeWire under Wayland and with X11 otherwise. |
| R11 (U1, U2, U3) | A call's video is decoded outside the app's process on Android and desktop, and its packets and audio are handled in the app's process (D20); on master all of it is in the WebView's or the browser's own process on Android and desktop, and in the app's process on iOS, which is unchanged. |
| R12 (U1, U2) | The frame cryptor checks a frame's length before it decrypts the frame, and drops a frame that fails to decrypt, as the iOS client does (WebRTCClient.swift:626-642). |

## 6. System design

Today and with this change, per platform, under the recommended answers:

```mermaid
flowchart TB
  subgraph iOS["iOS: as today"]
    IV["SwiftUI call views"] --> IW["WebRTCClient.swift"]
    IW --> IF["WebRTC.framework<br>M156 + frame encryption patch"]
  end
  subgraph AND["Android"]
    AV["Compose call views"] --> AE["call engine, Kotlin<br>was: call.js in WebView"]
    AE --> AS["WebRTC Android SDK"]
    AS --> AL["WebRTC library: libwebrtc,<br>SDK JNI, frame cryptor"]
  end
  subgraph DSK["Desktop"]
    DV["Compose call view<br>was: browser"] --> DE["call engine, Kotlin<br>was: call.js in a browser"]
    DE --> DJ["webrtc-java"]
    DJ --> DL["WebRTC library: libwebrtc,<br>webrtc-java JNI, frame cryptor"]
  end
  CORE["libsimplex: x.call.* signalling,<br>media key, chat_encrypt_media"]
  IF -->|"frames"| CORE
  AL -->|"frames"| CORE
  DL -->|"frames"| CORE
```

The Android and desktop engine follows D21; where packets are parsed and media decoded follows D20.

One build of WebRTC for every app:

```mermaid
flowchart LR
  SRC["Google WebRTC<br>branch-heads/8078, pinned commit"] --> REPO["simplex-chat/WebRTC:<br>build scripts, patch files"]
  REPO --> CI["its CI"]
  CI --> X1["iOS: xcframework, as today"]
  CI --> X2["Android arm64, armv7:<br>library, SDK classes"]
  CI --> X3["Linux x64, arm64; macOS x64, arm64;<br>Windows x64: libraries, webrtc-java classes"]
  X1 -->|"revision and checksum"| APP1["iOS app target"]
  X2 -->|"hash"| APP2["Android app"]
  X3 -->|"hash"| APP3["desktop apps"]
```

What exists today, in code:

| Platform | Engine | WebRTC | Frame encryption | Code |
|---|---|---|---|---|
| iOS | WebRTCClient.swift | Google M156 (`branch-heads/8078`) with one patch that adds frame encryption to the iOS SDK, built by simplex-chat/WebRTC on macOS runners, as a binary package | the core's `chat_encrypt_media` and `chat_decrypt_media`, from the patch's delegate | project.pbxproj:2907-2914; simplex-chat/WebRTC `7771ab09`: Package.swift, webrtc-build.yml, patches/0001-Frame-encryption-in-non-native-API.patch; WebRTCClient.swift:626-660 |
| Android | call.js in the system WebView | the WebView's | WebCrypto in JavaScript, only where the WebView has encoded streams | CallView.android.kt:701-784; call.ts:690, 1322-1346, 1509-1514 |
| Desktop | call.js in the default browser, through a local server and a WebSocket | the browser's | WebCrypto, in a worker where the browser allows | CallView.desktop.kt:168-280; ui.ts:2-3 |
| Terminal | call.js on simplex.chat/call, commands pasted by the user | the browser's | WebCrypto | View.hs:2721-2742; packages/simplex-chat-webrtc/src/webcall.html |
| Core | signalling `x.call.*`, call versions, media key by HKDF | none | `chat_encrypt_media`, `chat_decrypt_media` | Call.hs:47-91; Commands.hs:1581-1677; Subscriber.hs:3137-3257; Mobile.hs:158-160; Mobile/WebRTC.hs:46-79 |

The JNI library of the Android and desktop apps, `app-lib`, is linked with libsimplex, contains only the JNI functions
of the core today, and is loaded when the app starts (cpp/android/CMakeLists.txt:17-24, 70-78;
cpp/desktop/CMakeLists.txt:47-76; AppCommon.android.kt:69; desktop Main.kt:66).

### Removed

With the Android and desktop calls on the native engine and no calls in the terminal app (D16), call.js has no user,
and these are removed:

| What | Where |
|---|---|
| call.js, its TypeScript source, its pages and its tests | packages/simplex-chat-webrtc; apps/multiplatform/common/src/commonMain/resources/assets/www |
| The simplex.chat/call page | website/src/call; website/copy_call.sh; the `@simplex-chat/webrtc` dependency and the call of copy_call.sh in website/package.json:10, 21; the copy of src/call in website/.eleventy.js:458 |
| The terminal app's `/call` command and the browser instructions and links of its call output | the command `SendCallInvitation` (Controller.hs:452; Commands.hs:1604-1606, 6992) and its entry in bots/src/API/Docs/Commands.hs:295; View.hs:2721-2758, whose first lines stay as one line per call event, with the types `WCCallStart`, `WCCallOffer`, `WCCallAnswer` (View.hs:89-92) and `supporedBrowsers` (View.hs:2771), which only that output uses |
| The desktop app's local call server | CallView.desktop.kt:168-319; its tests CallServerAuthTest.kt and CallServerTokenTest.kt (common/src/desktopTest); nanohttpd (common/build.gradle.kts:145; apps/multiplatform/external/nanohttpd; its submodule in .gitmodules:1-3; `:external:nanohttpd` in apps/multiplatform/settings.gradle.kts:21; the setup note of apps/multiplatform/README.md:9-16) |
| The Android WebView of calls | CallView.android.kt:60-71, 701-838; its call in SimplexApp.kt:341; androidx.webkit (common/build.gradle.kts:110), which only the call's WebView uses (CallView.android.kt:40-41) |
| The rows of the webrtc scope | docs/contributing/TESTS.md:308; scripts/ci/README.md:258; if #8403 is merged first, the webrtc scope that it adds to scripts/ci/packages_release.py, scope-tests.sh and test_packages_release.py |

The core's call commands and events (Commands.hs:1581-1603, 1607-1677; Subscriber.hs:3137-3257) stay, as the apps use
them; the core's call tests change only in the terminal lines they read (tests/ChatTests/Direct.hs:1590-1720). The user
guide's sentence on desktop calls in a browser tab (docs/guide/audio-video-calls.md:73-74) is rewritten for the app's
call view in the same pull request.

### Parts

The parts below are the design proposed with this part, under the recommended answers to the questions; the options
each part was chosen over, with their costs, are on the plan's page.

| Part | Mechanics |
|---|---|
| Source | Google WebRTC `branch-heads/8078` (M156), the version iOS ships, as a git submodule of simplex-chat/WebRTC at one commit, with our changes as patch files (D9). Its build runs gclient with that checkout as an unmanaged solution, so that gclient fetches the dependencies that the commit's DEPS file pins, and leaves the commit as it is. The iOS build fetches the head of the branch today and records the commit after the build (simplex-chat/WebRTC scripts/build.sh:124-126, 262). |
| Build | simplex-chat/WebRTC builds every target from that commit and the patch files in its CI, with data channels (`rtc_enable_sctp`, on by default, webrtc.gni:272); its artefacts are the WebRTC library of each target and the Java classes of WebRTC's Android SDK and of webrtc-java, and the apps pin each artefact by hash (D17); a script in simplex-chat/WebRTC rebuilds them, and the first pull request checks whether the rebuild is bit for bit the same. Reproducing an Android or Linux desktop app (docs/REPRODUCE.md; scripts/simplex-chat-reproduce-builds-android.sh:175-198; scripts/simplex-chat-reproduce-builds.sh) checks WebRTC by its hash, as it checks VLC on desktop (scripts/desktop/prepare-vlc-linux.sh:15-26); reproducing WebRTC is a separate run. |
| Packaging | On Android and desktop: libwebrtc, the platform SDK's JNI and the frame cryptor in one native library of their own, loaded at the first call, so that the app starts as today and `app-lib` stays as it is; once loaded it stays until the app's process ends. The device link registers its table of functions when it loads the same library at its first session, in place of the registration at start that the device-link plan describes (its 3.8). Media placement: the next row (D20). On iOS: WebRTC.framework in the app target only, as today (project.pbxproj:782, 1428). |
| Media placement | D20. Packets are read in the app's process: WebRTC starts its own network thread with a socket server (pc/connection_context.cc:38-52 at branch-heads/8078). Android: the SDK's hardware VP8 decoder with Android's software decoder as its fallback (`VideoDecoderFallback`, composed as DefaultVideoDecoderFactory.java:48-51 composes it, with `PlatformSoftwareVideoDecoderFactory` in place of libvpx); MediaCodec runs both outside the app's process; Codec2 codecs report the colour formats that WebRTC accepts (Codec2InfoBuilder.cpp:259, 311-312 at AOSP main; MediaCodecUtils.java:43-44), and a decoder with other formats, possible among the OMX codecs of Android 8 and 9, is not used (MediaCodecVideoDecoderFactory.java:102-111). Desktop: VP8 decoded in the video-sandbox plan's restricted helper process, which decodes VP8 with FFmpeg (its 3-spec.md:242), through a video decoder factory of our own in webrtc-java (PeerConnectionFactory.java:544 at `045b78d89b`); decoded frames are copied back, and the process starts at a call's first video frame. Audio is decoded in the app's process, on the path that plays sound (audio_transport_impl.cc:214, 235; neteq_impl.cc:437, 668 at branch-heads/8078). Decoding in the core's sandbox may be added later as an opt-in; it would need decoder factories set on WebRTC, with patch files where an SDK sets only WebRTC's own audio decoders (webrtc-java's `AudioDecoderFactory`; the iOS SDK's RTCPeerConnectionFactory.h:44-60). |
| TLS library | question Q10. |
| Android binding | WebRTC's Android SDK: its Java classes, and its JNI in the WebRTC library, named with `PeerConnectionFactory.InitializationOptions.Builder.setNativeLibraryName` (PeerConnectionFactory.java:116 at branch-heads/8078); the video decoder of the Media placement row, set with `setVideoDecoderFactory` (:226). |
| Android 8 and 9 | WebRTC's build targets Android 10 by default (`default_min_sdk_version = 29`, build/config/android/config.gni:72 in the Chromium build that branch-heads/8078 pins, DEPS:76-77); the library is built for Android 8, which the build allows (`min_supported_sdk_version = 23`, :134) and upstream does not test. The first pull request checks it; if it fails, calls on Android 8 and 9 are put to you. |
| Desktop binding | webrtc-java of its upstream repository (devopvoid/webrtc-java) at `045b78d89b` as a git submodule of simplex-chat/WebRTC with patch files, its JNI compiled against branch-heads/8078 into the WebRTC library; upstream builds it against branch-heads/8127, M158 (webrtc-jni/pom.xml:15). webrtc-java's own patches of WebRTC, which its build applies (dependencies/webrtc/CMakeLists.txt:203-206, 441-463), become patch files of simplex-chat/WebRTC, each checked to apply at 8078 in the first pull request: common/vad_allocation_failure, linux/pulseaudio_reinitialization (without it, the PulseAudio module plays and records nothing after the module is terminated and initialised again, as `Init` leaves `quit_` set: audio_device_pulse_linux.cc:206, 2002, 2175 at 8078), linux/pipewire_force_shm, macos/patch_for_mac_deviceId, macos/stream_format_change, windows/wasapi_mix_format and windows/clang_fpm_scale_linkage. The patches of webrtc-java load that library in place of webrtc-java's own (its `MediaDevices` loads "webrtc-java" when the class loads) and set the frame cryptor on senders and receivers, for which webrtc-java has only an encoded-frame transform (`setTransform`: RTCRtpSender.java:193, RTCRtpReceiver.java:156 at `045b78d89b`). A video decoder of our own, for the helper process of D20, is a Java class that receives each frame through JNI (VideoDecoderFactoryWrapper.cpp:72-80), set with `setVideoDecoderFactory` without a patch. The fork simplex-chat/webrtc-java of `sh/desktop-native-calls` builds Google WebRTC branch-heads/7977 (webrtc-jni/pom.xml:15 at `0a002215`) and adds RingRTC's cubeb module, with one file of Signal's WebRTC fork; under Q7 (b), that module is taken as pinned submodules with patch files (D9). |
| Call engine | D21: one Kotlin engine in common code, on an interface of peer connections, transceivers, senders, receivers, tracks, statistics and capture, implemented over the Android SDK and over webrtc-java; it takes `WCallCommand` and returns `WCallResponse`, so the call screens stay. |
| Frame encryption | One C++ frame cryptor in the WebRTC library calls the core's `chat_encrypt_media` and `chat_decrypt_media`, as iOS does (WebRTCClient.swift:626-660), with R12's checks. |
| Audio | Android: WebRTC's Java audio module (D5). Desktop: question Q7. Under Q7 (b), recommended: RingRTC's cubeb module, built into the desktop binding as the fork of `sh/desktop-native-calls` builds it, with libpulse loaded at runtime; it needs the PulseAudio API on Linux. Under Q7 (a), devices are chosen by their ids, which webrtc-java needs (JNI_AudioDeviceModuleBase.cpp:50-68 at `045b78d89b`): the macOS module gets them from webrtc-java's patch_for_mac_deviceId, and the PulseAudio module from a patch of this work that gives each device's PulseAudio name as its id; with ALSA alone, Linux calls use the default devices. |
| Windows | The WebRTC library is a DLL built with clang-cl and Microsoft's C runtime, which libwebrtc requires; `app-lib` and libsimplex stay MinGW builds; libsimplex exports `chat_free`, so that strings it returns are freed by its own C runtime (the desktop JNI frees them with `free` today, cpp/desktop/simplex-api.c:71). |
| Linux | The WebRTC library is linked with lld: GNU ld 2.42 does not read the relocations of Chromium's objects, as measured on 23 Oct in the earlier WebRTC work; the desktop JNI is built with gcc today (cpp/desktop/toolchains/x86_64-linux-gnu-gcc.cmake). |
| Android NDK | The WebRTC library is built with the NDK and C++ library of WebRTC's build; `app-lib` keeps NDK 23.1 (android/build.gradle.kts:127). |
| Measurement | The measures, networks and devices of D22, run by a harness of our own on a Linux runner, on demand and not in CI: master's call.js in Chromium, measured before call.js is removed, and the native engines, through the same relays, which add loss, delay and rate limits and change the network path during a call. Android functions in the emulator, which runs under ARM translation, so Android's call quality is measured on one real device, with approval (D14): the 32-bit app (armeabi-v7a) on one real, older Android phone on Device Farm. On that phone, battery use is the CPU time per decoded second of all the app's processes and of Android's media processes that decode its video (D20), against master's app and the WebView's processes that run its calls, required lower (D19); on desktop, the CPU time of the app and of the helper process against master's browser processes. Each desktop OS: two calls, one after the other, in one process; echo cancellation, and devices plugged in during a call, against master. Start time, and memory before and after a call, against master on each platform. |
| Release | D24: calls and the device link ship in one beta release; until the work is complete it stays on its beta branch, out of the daily internal releases. |

### Work this builds on

| Work | What it has | How this plan uses it |
|---|---|---|
| iOS, master (`c16200e57`, 5 Nov) | native calls on M156, VP8 and Opus only | unchanged (D20, D21); the same build feeds Android and desktop |
| simplex-chat/WebRTC | build scripts and the frame encryption patch for iOS | extended to Android and desktop targets |
| Picture-sandbox plan (`ep/picture-sandbox`, `ea3d2c80f7`) | the core's WebAssembly sandbox: a module of decoders with the entries `header`, `open`, `next_frame` and `prepare` (its 3-spec.md:210), the Haskell API `Simplex.Chat.MediaSandbox` (:9-44), and a host that runs calls on host threads (:253) | none under D20; only an opt-in decoding of calls in the core's sandbox, if added later, would add VP8 and Opus decoders in its module; an entry for WebRTC's decoder factories; a host thread for a call's audio, apart from the call's video and from pictures |
| #8086 (draft, 9 Nov) | a proposed plan of the device link and native calls: its steps 2, 3c and 7 build WebRTC for Android and desktop and move their calls to it | this plan replaces those steps; the device link stays with its own plan |
| Device-link plan (`ep/device-link`), its pull request 3 | WebRTC builds per target, linking, export checks, Windows clang-cl and `chat_free`, and a C wrapper for the core | the builds and the linking are done here; the C wrapper and the table of functions stay with the device link |
| `sh/desktop-native-calls` (shum, 22–24 Oct, not merged) | a Kotlin engine on webrtc-java with today's commands and responses, a desktop call view, device menu, screen picker; Google WebRTC branch-heads/7977 through its webrtc-java fork, RingRTC's cubeb audio module, Java frame encryption | the engine's logic and the views are taken into common code on our WebRTC; frame encryption through the core; audio as Q7 decides |
| #8403 and the series on `calls/tip` (gitsper, an outside GitHub account, 30 Nov–9 Dec; #8403 open, the series not submitted) | a harness that measures call setup and quality of call.js, with gitsper's numbers, not verified by us; changes of call.js, of the Android call view and commands, of the iOS client and of the core | its harness: one way to run the measures of D22, its numbers not used; its call.js changes are not merged (D23), and H.264 is question Q4; the Android call view and the commands that `c42829c425` and `4719764501` change are implemented in the native engine if they are merged first; the ICE server test in settings (`454cf70b23`) can then use WebRTC's own gathering of candidates, the code that calls use, in place of its own STUN and TURN client |

## 7. Core types

Unchanged types that cross components:

```kotlin
// call screens ↔ call engine, as JSON (WebRTC.kt:89-117; iOS: WebRTC.swift:119-126, the first seven commands)
// the commands permission, description and layout are removed with the web page (R9)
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

The platform interface of the Kotlin engine is declared in part 3.

## 8. What users see, compared with master

| Who | Master | With this change |
|---|---|---|
| An Android user in a call | call.js in the WebView; video in the page | the same screens and controls; video from the native engine; picture-in-picture as today |
| An Android user whose WebView has no encoded streams | the call without frame encryption, shown as "no e2e encryption" | the call with frame encryption |
| An Android user whose WebView fails to start | the alert "Error initializing WebView" | calls work |
| An Android 8 or 9 user | calls in the WebView | calls on the native engine, if the library built for Android 8 passes the first pull request's tests; otherwise this is put to you |
| A desktop user who makes or answers a call | the browser opens the call page from a local server; the browser asks for the microphone and camera; frame encryption where the browser supports it | the app's call view; on macOS the system asks once for the app's microphone and camera; frame encryption always; no local server |
| A desktop user who chooses devices | the browser's default devices | a menu of microphone, speaker and camera in the call; on Linux without PulseAudio, the default microphone and speaker |
| A desktop user who shares the screen | the browser's picker; on macOS the browser's permission to record the screen | the app's picker of screens and windows; on macOS the app's permission to record the screen |
| A desktop user without a default browser | the alert "Unable to open browser" | calls work |
| An iPhone user | native calls | unchanged (D20, D21) |
| A contact with an earlier version | calls work; an unencrypted answer shows the caller the alert "Call is not encrypted" | unchanged (D18, R1, R3) |
| A terminal app user whom a contact calls | a link to open the call in a browser at simplex.chat/call | one line saying that the contact calls; no calls in the terminal app (D16) |
| A user of an earlier terminal app version whom a contact calls | a link to open the call in a browser at simplex.chat/call | the link opens no call once the page is removed: the website is deployed from master when the removal is merged (.github/workflows/web.yml:3-13), before the apps' release |
| An app user who calls a contact on the terminal app | the contact answers in a browser | the contact cannot answer, and the call stays unanswered, as when a contact does not pick up |
| An Android or desktop user who installs the app | the app without WebRTC | larger by the WebRTC library: a third-party Android build of WebRTC (stream-webrtc-android 1.3.10) has 11.5 MB of native code on arm64 and 6.6 MB on armv7, and a Linux x64 build without data channels and H.264 was 11.3 MB (23 Oct, earlier WebRTC work); our build is measured in the first pull request |
| An Android or desktop user who opens the app | the app's start and memory | the same: the WebRTC library is loaded at the first call (R4) |
| An Android or desktop user in a call | packets and media parsed and decoded in the WebView's or the browser's process | video decoded outside the app's process, packets and audio in it (D20, R11); battery use required lower than master's (D19) |
