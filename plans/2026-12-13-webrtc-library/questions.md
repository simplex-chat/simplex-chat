# WebRTC library for all calls: open questions

Principles first, then the questions that depend on them, then those that concern the work of other contributors.
Each question names the decisions around it; the recommended option is marked. Identifiers are stable, so the order
of the tree is not the order of the numbers.

```mermaid
flowchart TD
  Q8["Q8. Where calls' packets and media are parsed and decoded"] --> Q1["Q1. Who runs calls on Android and desktop"]
  Q8 --> Q10["Q10. The TLS library of WebRTC"]
  Q8 --> Q4["Q4. H.264"]
  Q9["Q9. What users can reproduce from source"]
  Q2["Q2. Calls with apps that do not encrypt frames"]
  Q1 --> Q6["Q6. Release"]
  Q7["Q7. Desktop audio"]
  Q3["Q3. The desktop call view"]
  Q5["Q5. call.js improvements before this work"] --> Q4
  Q5 --> Q6
```

## Q8. Where calls' packets and media are parsed and decoded

- Open: in which process the Android and desktop apps parse the packets of a call and decode its VP8 video and Opus
  audio. The packets come from the contact, from the TURN relays, and from any sender that reaches a host candidate.
- Around it: on master the Android app does this in the WebView (CallView.android.kt:736-767), which Android runs in a
  separate process from Android 8, the app's minimum (common/build.gradle.kts:163), except on devices with little
  memory; the desktop app does it in the user's browser (CallView.desktop.kt:179). The iOS app does it in the app's
  process, with libvpx for VP8 (project.pbxproj:782, 1428; WebRTCClient.swift:1276-1288). D1 and D2: neither a WebView
  nor a browser, and not inside libsimplex. The video-sandbox plan decided that video playback is not decoded in
  WebAssembly (its D1), that the desktop app decodes videos from others in a separate process that the OS restricts
  (its D3), that phones play them with the platform players (its D4), and that voice messages are played as videos
  are (its D8). The camera, the microphone and the audio devices need the app's permissions, so they stay in the app's
  process in every option. The device link's WebRTC is driven by the core (device-link plan).
- Options:
  - (a) In the app's process, as on iOS: WebRTC's own decoders, MediaCodec on Android where the phone has a VP8 decoder
    and libvpx otherwise (DefaultVideoDecoderFactory.java:42-54 at branch-heads/8078), libvpx on desktop.
    Users: one process: the least memory and battery; hardware decoding on Android phones that have it; a call starts
    without another process. The smallest work. The device link uses the same copy of WebRTC.
  - (b) In a separate process with the restrictions of each OS, for packets, video and audio.
    Users: one more process during a call, with memory as the WebView's process today; a call starts after that
    process starts; more battery for the frames copied between the processes, captured frames to it and decoded frames
    back. The largest work: the process and its restrictions on Android, Linux, macOS and Windows; the network sockets
    and the audio devices in the app's process, with their data passed through shared memory and a pipe; the frame
    encryption in that process with the call's key, a second implementation of the format. The device link either uses
    the same process, with its data passed to the core as a byte stream, or has its own copy of WebRTC in the app.
  - (c) In the app's process, with VP8 and Opus decoded in the core's WebAssembly sandbox, as pictures are, on every
    platform, iOS included: a change of the video-sandbox plan's D1 for calls.
    Users: video decoded in software only, without hardware decoders; each Opus frame decoded by a call into the
    sandbox on the audio playout path, waiting for a sandbox thread that pictures also use, so audio can break up while
    pictures are decoded, most on 32-bit phones, where the sandbox checks bounds in software. Medium work, after the
    media sandbox is merged.
  - (d) recommended. As the video-sandbox plan decides for videos: packets and Opus in the app's process; VP8 decoded
    by the platform's decoders on Android, through MediaCodec only (WebRTC's `HardwareVideoDecoderFactory` and
    `PlatformSoftwareVideoDecoderFactory`, without libvpx), and in the desktop video sandbox's restricted process on
    desktop; iOS unchanged, with VP8 decoded by libvpx in the app's process, which is not one of the platform players
    of the video-sandbox plan's D4.
    Users: hardware decoding on Android phones that have it, MediaCodec's software decoder otherwise; one process on
    Android; on desktop, decoded frames copied from the restricted process, and its start at a call's first video
    frame. Smaller work than (b): a decoder factory of two existing classes on Android; VP8 in the desktop process that
    the video sandbox builds. A phone whose MediaCodec has no VP8 decoder receives no video; the first pull request
    checks the phones of the test matrix.
- Recommendation: (d), by battery, hardware decoding, memory, the start of a call and the size of the work; the
  differences between the placements are set out on the plan's page.

## Q9. What users can reproduce from source

- Open: how a release of the Android and Linux desktop apps with WebRTC is reproduced from source.
- Around it: today anyone can rebuild the Android APKs and the Linux desktop apps from source and compare them bit for
  bit with a release (docs/REPRODUCE.md; scripts/simplex-chat-reproduce-builds-android.sh:175-198;
  scripts/simplex-chat-reproduce-builds.sh). The desktop apps already include one pinned prebuilt library, VLC,
  checked by hash (scripts/desktop/prepare-vlc-linux.sh:15-26); the Android APK has no prebuilt native code today.
  WebRTC is built from Google's checkout with toolchains that gclient downloads from Google (clang, the NDK, the
  sysroot), which takes hours; whether that build is bit-identical is not checked. D9: third-party code as submodules
  with patch files.
- Options:
  - (a) recommended. The WebRTC library as a release artefact of simplex-chat/WebRTC, pinned by hash in the app, as VLC
    on desktop, and the first prebuilt native code of the APK; a script in simplex-chat/WebRTC rebuilds the artefact,
    and the first pull request checks whether the rebuild is bit-identical.
    Users: reproducing an app takes as long as today and checks WebRTC by its hash; reproducing WebRTC itself is a
    second, longer run.
  - (b) The app's reproduction scripts build WebRTC from source.
    Users: one run verifies everything, and it takes hours more, with the disk of WebRTC's checkout.
- Recommendation: (a).

## Q2. Calls with apps that do not encrypt frames

- Open: what the new apps do when the other app does not encrypt frames.
- Around it: every app of this work encrypts frames (R3). Today the Android app encrypts only where the WebView has
  encoded streams (call.ts:690, 1509-1514), and the desktop app only where the browser has them. A call invitation
  without encryption is shown as an audio or video call "no e2e encryption" (WebRTC.kt:132-135). When the contact
  answers an encrypted call without encryption, the caller's app shows the alert "Call is not encrypted" with "End
  call" and "Continue" (Subscriber.hs:3182; SimpleXAPI.kt:3521-3523, 3799-3816; SimpleXAPI.swift:3081-3084). Rejecting
  an invitation sends nothing to the caller (Commands.hs:1607-1618). D1: frame encryption becomes mandatory once old
  devices are no longer supported.
- Options:
  - (a) recommended. As today: the invitation shows "no e2e encryption", and the caller chooses in the alert; until a
    later release that you name.
    Users: calls with contacts whose earlier app does not encrypt keep working, after the caller's choice.
  - (b) Refused from this release.
    Users: an invitation from such an app is rejected, and its caller sees a call that nobody answers; when the new
    app calls and the contact answers without encryption, the new app ends the call, which the contact's app shows
    as ended. Only the new app can tell its user why; the contact sees no request to update.
- Recommendation: (a).

## Q1. Who runs calls on Android and desktop

- Open: which code drives WebRTC for calls in the Android and desktop apps, once the WebView and the browser are gone
  (D1, D2).
- Around it: iOS drives WebRTC from Swift through WebRTC's iOS SDK, and the core does the signalling and the frame
  encryption (WebRTCClient.swift; Mobile/WebRTC.hs). On 24 Oct you wrote that the core needs to do only that; on
  25 Oct you asked for the pros and cons of the options. The device link later drives WebRTC from the core through a
  table of functions (device-link plan). Under Q8 (b) the call engine runs in the call process.
- Options:
  - (a) recommended. Each app through its platform's WebRTC layer: iOS as today; Android and desktop share one call
    engine in Kotlin, the logic of call.js, over an interface of peer connections, transceivers, senders, receivers,
    tracks, statistics and capture, implemented once over WebRTC's Android SDK and once over webrtc-java. The core
    signals and encrypts frames.
    Users: iOS calls stay as they are. Android and desktop calls behave the same as each other. A change of call
    behaviour is made twice, in Swift and in Kotlin, as today in Swift and in JavaScript. Three layers drive WebRTC
    in the end: Swift for iOS calls, Kotlin for Android and desktop calls, the core for the device link. The desktop
    engine of `sh/desktop-native-calls`, written on webrtc-java, is rewritten over the interface.
  - (b) One call engine in C++ in the native library, under all three apps.
    Users: the same behaviour on every platform, and a change made once. iOS calls, which work today, are rewritten
    and tested again. Android's camera, audio and video views still come from WebRTC's Android SDK. The first release
    comes later. Under Q8 (b) this engine fits the desktop call process, which has no Kotlin.
  - (c) The core runs the call through WebRTC, with the device link's table of functions.
    Users: as (b), and one layer drives WebRTC for calls and the device link. The media stays on WebRTC's threads;
    the control events of calls reach the core, which already encrypts every frame in each option.
- Recommendation: (a).

## Q10. The TLS library of WebRTC

- Open: which library WebRTC uses for the DTLS of calls.
- Around it: WebRTC builds with its own copy of BoringSSL by default (webrtc.gni:280 at branch-heads/8078). On 24 and
  25 Oct you asked whether it can use the OpenSSL that the app already includes, and said that this is worth trying
  (answer 5). WebRTC uses OpenSSL's TLS library, libssl, while the desktop apps ship only its crypto library,
  libcrypto (desktop Main.kt:103-111 on Windows; scripts/desktop/build-lib-mac.sh:111-115). In WebRTC M156 some
  features of DTLS compile only with BoringSSL (rtc_base/openssl_stream_adapter.cc:108-112, 960-967, 1443-1449); the
  design page lists them. Under Q8 (b) the TLS library is in the call process. D9: patch files are allowed.
- Options:
  - (a) recommended. BoringSSL inside the WebRTC library, its symbols hidden from the core.
    Users: the app is larger by BoringSSL, measured in the first pull request.
  - (b) The app's OpenSSL.
    Users: the app is smaller by BoringSSL and larger by libssl, both measured in the first pull request; patches of
    WebRTC's build files.
- Recommendation: (a); the size difference is measured in the first pull request, so that the choice is yours with
  the numbers.

## Q6. Release

- Open: how users get the native calls.
- Around it: on 25 Oct you decided that the core of both the device link and the calls is built first, to show that
  both work, and that they ship as two beta releases within one stable release, the order decided then (D15). On
  13 Dec you expected to start with the library. Under Q1 (a) Android and desktop share one engine. D13: build from
  the end state.
- Options:
  - (a) recommended. As D15: native calls on Android and desktop in one beta, the WebView and browser call code removed
    in it; the device link in the other beta of the same stable release.
    Users: one change of calls on both platforms; a defect of the engine reaches both.
  - (b) As (a), with each platform in the first beta after its tests pass.
    Users: one platform may get it a release earlier.
  - (c) As (a), with the old call code kept behind a setting for one release.
    Users: those with a problem can return to the old calls during the beta; both are tested in that release.
  - (d) Native calls in a stable release of their own, before the device link is built: a change of D15.
    Users: native calls sooner; the device link later.
- Recommendation: (a).

## Q7. Desktop audio

- Open: which audio module the desktop apps use for calls.
- Around it: on 25 Oct you wrote that calls need an audio module, and that Signal keeps it apart from WebRTC (answer
  3). On 5 Nov question 7 proposed WebRTC's Java module on Android and Signal's cubeb module on desktop; you answered
  that Oboe is not used, and only that is recorded (D5). Google's WebRTC has its own audio modules for Linux, macOS
  and Windows, built by default (modules/audio_device/linux, mac and win; webrtc.gni:287 at branch-heads/8078).
  `sh/desktop-native-calls` uses the cubeb module of Signal's RingRTC, built with Signal's fork of WebRTC; its device
  menu, its fallback to the system's default device and its notices of disconnected devices use that module
  (NativeCallEngine.kt:34-46, 89-94).
- Options:
  - (a) recommended. WebRTC's own audio modules.
    Users: devices listed and chosen in the call, and changes of devices reported, through webrtc-java's device
    functions (MediaDevices.java:38-48; AudioDeviceModuleBase.java:169-194); the fallback to the default device is
    written in the call engine. Echo cancellation, device choice and devices plugged in during a call are measured
    against master on each OS before release.
  - (b) RingRTC's cubeb module, as proposed on 5 Nov.
    Users: Signal Desktop's audio code and the device behaviour of the desktop branch; Rust and RingRTC in the
    desktop build; its use with Google's WebRTC is not checked.
- Recommendation: (a), and (b) only where (a) measures worse than master.

## Q3. The desktop call view

- Open: where a call shows on desktop.
- Around it: today each call opens the call page in the default browser (CallView.desktop.kt:179), in a tab or a
  window as the browser chooses, which users can place beside the chats. D2: not in a browser.
  `sh/desktop-native-calls` shows the call over the main window, collapsible to the floating call avatar. The two
  options are drawn in images/1-01-desktop-call.svg.
- Options:
  - (a) recommended. A separate window of the app, closed when the call ends.
    Users: the call and the chats side by side, as with the browser today; the window can be moved to another screen.
  - (b) Over the main window, collapsible to the floating call avatar.
    Users: one window; the chats are hidden while the call view is open, and the video is hidden while it is
    collapsed.
- Recommendation: (a), as it keeps what desktop users have today (R10).

## Q5. call.js improvements before this work

- Open: whether gitsper's changes of call.js are merged before this work removes call.js; H.264 is question Q4.
- Around it: gitsper measured on master's call.js (#8403): connected in 0.8 s in place of 1.6 s with STUN and TURN
  servers; media after a path change in 4.2–4.4 s in place of 7.6–8.2 s; received video 960x540 at 30 fps in place of
  720x541 at 23 fps; audio concealed at 2% loss 0.03% in place of 1.2–1.6%, as its table and its summary give.
  D7: this work comes after link previews and video. D12: the native engines are measured against master. D16: the
  terminal app has no calls, so call.js has no user once Android and desktop move to the native engine, and it is
  removed in this work with its package and the simplex.chat/call page.
- Options:
  - (a) recommended. Merged as gitsper sends them; this work then matches master with them, in the same measurements.
    Users: Android and desktop calls connect and recover sooner, with sharper video, from the next releases until this
    work replaces call.js; the native engine then has to match them; each change is reviewed for code that this work
    removes later.
  - (b) Not merged; this work builds them into the native engine.
    Users: Android and desktop calls stay as on master until this work ships, after link previews and video; the
    review is spent once, on the native engine.
- Recommendation: (a), as users get the improvements for all the time until this work ships.

## Q4. H.264

- Open: whether calls use H.264 video, in master's call.js and in this work.
- Around it: D4: VP8 and Opus, as today. gitsper's series adds H.264 when both apps support it: a frame format of
  H.264 for the frame encryption, an optional list of codecs in `x.call.inv` and `x.call.offer` (`fb8824af84`), and
  code in call.js and in the iOS client (`97f1ed7bfa`, `70d25fad6b`, `ce3c6f3e8f`). The iOS app encodes VP8 in software
  (WebRTCClient.swift:1276-1288). WebRTC's Android SDK encodes VP8 in hardware where the phone reports a hardware VP8
  encoder (HardwareVideoEncoderFactory.java:187-214 at branch-heads/8078). If Q5 (a) merged gitsper's H.264 commits,
  removing H.264 later would be a regression against master (D12). The decoders of H.264 follow Q8: hardware decoders
  of phones under (a) and (d), none under (c).
- Options:
  - (a) recommended. VP8 and Opus, as D4: gitsper's H.264 commits are not merged under Q5 (a); H.264 is a separate
    change after this work, written once in the Kotlin engine and once in the iOS client.
    Users: iPhones encode video in software, as today; Android phones with a hardware VP8 encoder use it once on the
    native engine.
  - (b) H.264 now: gitsper's commits merged, and this work implements H.264 too.
    Users: video calls between iPhones, and between phones with hardware H.264 and without a hardware VP8 encoder, use
    less battery for encoding, and for decoding under Q8 (a) or (d); this work is larger and its first release later;
    calls with earlier apps use VP8.
- Recommendation: (a).
