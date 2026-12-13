# WebRTC library for all calls: open questions

Principles first; each question comes after the questions that it depends on. Each question states what is true now,
the options with what users get and what each costs, and a recommendation. Identifiers are stable, so the order of the
tree is not the order of the numbers. The facts behind each question, with their sources, and how each option works
are in the last section.

```mermaid
flowchart TD
  Q11["Q11. What is measured against master"] --> Q8
  Q8["Q8. Where calls' packets and media are parsed and decoded"] --> Q1["Q1. Who runs calls on Android and desktop"]
  Q8 --> Q10["Q10. The TLS library of WebRTC"]
  Q8 --> Q4["Q4. H.264"]
  Q1 --> Q6["Q6. Release"]
  Q7["Q7. Desktop audio"]
  Q3["Q3. The desktop call view"]
  Q5["Q5. call.js improvements before this work"] --> Q4
  Q5 --> Q6
```

## Q11. What is measured against master

- Premise: native calls are compared with master on what users experience (D12); which measures, on which networks and
  devices, is not yet agreed. Master is measured in the same runs as native calls.
- Options, any number of them:
  - (a) recommended. Time to connect, from answering to first sound and picture.
    Tells how long users wait after answering. Costs little: timestamps of the call's own events.
  - (b) recommended. Recovery after a network change.
    Tells whether a call survives a switch of network or relay path, and how long sound and picture stop. Costs a
    harness that changes the network path during a call.
  - (c) recommended. Video resolution and frame rate.
    Tells how sharp and smooth the contact's video is. Costs little: WebRTC's own statistics.
  - (d) recommended. Audio gaps.
    Tells whether speech breaks up. Costs little: WebRTC's own statistics of concealed audio.
  - (e) recommended. CPU time, for battery, required lower than master's (D19).
    Tells battery drain and heat. Costs little on desktop runners and in the iPhone simulator; on a phone it takes
    Device Farm minutes (D14).
  - (f) recommended. Memory, and the app's start time.
    Tells whether the system closes the app sooner, and whether a call leaves memory behind. Costs little.
  - (g) recommended. App size.
    Tells the download and the storage that users give up. Costs nothing beyond the builds.
  - (h) recommended. Networks: clean, lossy, slow, and through relays only.
    Tells how calls behave where quality differs most. Costs network shaping in the harness, built once; each network
    adds a run.
  - (i) recommended. Devices: desktop runners, the Android emulator, the iPhone simulator, and one real older Android
    phone with the 32-bit app (D14).
    Tells phone results that the emulator cannot show. Costs Device Farm minutes for one phone.
- Recommendation: all of (a)–(i): each shows something users notice; the costs are the harness's network shaping, built
  once, and one phone (D14).

## Q8. Where calls' packets and media are parsed and decoded

- Premise: on Android and desktop, a call's packets, video and audio are handled today outside the app's process, by
  the WebView (in its own process, except on phones with little memory) and by the browser; on iOS, inside it. Without
  the WebView and the browser (D1, D2), they need a new place. Battery use in calls goes down against master (D19).
- Options:
  - (a) In the app's process, as on iOS.
    Least battery and memory, hardware video decoding where the phone has it, the least work. On Android and desktop,
    a call's packets and media are then handled in the app's process, as on iOS, and no longer in a separate process as
    today.
  - (b) In a separate restricted process: packets, video and audio.
    Keeps today's separation on Android and desktop; iOS unchanged. Costs another process in each call (more memory,
    a slower start of the call) and the most work; every captured and decoded frame is copied between the processes,
    CPU that (a) and (d) do not spend, so it may fail to lower battery use below master's (D19).
  - (d) recommended. Video as the video-sandbox plan decides; packets and audio in the app's process.
    On Android, video is decoded by the system's decoders outside the app, in hardware where the phone has one, so
    battery use goes down against master's WebView; on desktop, in the video sandbox's helper process, at a cost of
    memory, a later first frame and some CPU for copies. Audio stays in the app's process, as call audio is decoded as
    it plays, unlike voice messages (its D8); iOS unchanged.
  - (c), video and audio decoded in the core's WebAssembly sandbox, is not an option for the default: you answered on
    13 Dec that it is a bad idea as the default, as it raises battery use (D19). It can be added as an opt-in setting,
    now or later; it is not recommended as a default.
- Under (a) and (d), and under an opt-in (c), packets are read in the app's process, because WebRTC's network code needs
  threads and sockets that the sandbox does not provide.
- Recommendation: (d): video is decoded outside the app on Android and desktop; on Android in hardware where the phone
  has one, so battery use goes down (D19), measured as Q11 decides.

## Q1. Who runs calls on Android and desktop

- Premise: without the WebView and the browser, new code drives WebRTC on Android and desktop. On iOS the app drives it,
  and the core signals and encrypts frames; on 24 Oct you wrote that the core needs to do only that, and on 25 Oct you
  asked for the pros and cons. The device link will drive WebRTC from the core.
- Options:
  - (a) recommended. Each app drives WebRTC; Android and desktop share one engine.
    iOS's call engine stays as it is; Android and desktop behave alike. A change of call behaviour is made twice, for
    iOS and for Android and desktop, as today.
  - (b) One engine in the native library, under all three apps.
    The same behaviour everywhere, each change made once. iOS calls, which work today, are rewritten and tested again,
    and the first release comes later.
  - (c) The core runs calls, as it will run the device link.
    As (b), and one place drives WebRTC for calls and the device link; the core's wrapper of WebRTC, planned for the
    device link's data, also has to cover calls' media and devices, so the first release comes later still.
- Recommendation: (a).

## Q10. The TLS library of WebRTC

- Premise: WebRTC builds with its own TLS library, BoringSSL. You asked whether it can use the OpenSSL that the app
  already includes, and said that this is worth trying; built that way, it needs OpenSSL's TLS library, which the
  desktop apps do not ship today.
- Options:
  - (a) recommended. BoringSSL inside the WebRTC library.
    Nothing that users see changes; the app is larger by BoringSSL.
  - (b) The app's OpenSSL.
    Calls without DTLS 1.3 and with OpenSSL's handshake timers, so a lost handshake packet may delay the connection;
    the app is smaller by BoringSSL and larger by OpenSSL's TLS library; WebRTC's build files are patched.
- Recommendation: (a), as (b) may delay connections by OpenSSL's handshake timers; the first pull request measures the
  sizes.

## Q7. Desktop audio

- Premise: desktop calls need an audio module. On 25 Oct you noted that Signal keeps its audio module apart from WebRTC;
  on 5 Nov only "no Oboe" was answered (D5). WebRTC has its own modules for Linux, macOS and Windows; the desktop
  branch `sh/desktop-native-calls` uses Signal's (cubeb).
- Options:
  - (a) recommended. WebRTC's own audio modules.
    No dependency beyond WebRTC; device choice on Linux comes from a patch of WebRTC's PulseAudio module, included in
    this work; on Linux without PulseAudio, the default microphone and speaker.
  - (b) Signal's cubeb module, as proposed on 5 Nov.
    The device behaviour of Signal Desktop and of the desktop branch; Rust and Signal's call library in the desktop
    build, not yet checked with Google's WebRTC.
- Recommendation: (a), and (b) only where (a) measures worse than master.

## Q3. The desktop call view

- Premise: today a call opens in the default browser, which users can place beside the chats. Without the browser (D2)
  the app shows the call itself; the desktop branch `sh/desktop-native-calls` shows it over the main window.
- Options:
  - (a) recommended. A separate window, closed when the call ends.
    The call and the chats side by side, as with the browser today; the window can be moved to another screen. Costs
    a second window to place, which other windows can cover.
  - (b) Over the main window, collapsible to the floating call avatar.
    One window; the chats are hidden while the call is open, and the video while it is collapsed.
- Recommendation: (a), as it keeps what desktop users have today.

## Q5. call.js improvements before this work

- Premise: gitsper, an outside GitHub account, has changes to today's call.js in their fork
  ([calls/tip](https://github.com/gitsper/simplex-chat/tree/calls/tip)); in their pull request #8403 they report that
  these connect calls in half the time, recover from a network change in about half the time, and give sharper,
  smoother video and fewer gaps in audio on lossy networks. We have not verified these numbers. This work replaces
  call.js after link previews and video (D7), and then has to match master (D12).
- Options:
  - (a) recommended. Merged as gitsper sends them, without H.264 (Q4).
    Android and desktop users get faster and sharper calls, if our measurement confirms gitsper's reported gains, from
    the next releases until this work ships; the native engine then has to match them, and code is reviewed that this
    work later removes.
  - (b) Not merged; built into the native engine instead.
    Calls stay as on master until this work ships, after link previews and video; the review is spent once.
- Recommendation: (a), if our own measurement of master's call.js with their changes (Q11) shows the gains; otherwise
  (b).

## Q6. Release

- Premise: on 25 Oct you decided that the cores of the device link and of calls are built first and ship as two beta
  releases within one stable release (D15); on 13 Dec you chose to begin the WebRTC work with this library, before the
  device link, and to build it after link previews and video (D7).
- Options:
  - (a) recommended. Native calls on Android and desktop in one beta, with the old call code removed; the device link
    in the other beta.
    One change of calls on both platforms; a defect of the engine reaches both.
  - (b) As (a), with each platform in the first beta after its tests pass.
    One platform may get native calls a release earlier; the two platforms' calls then differ for a release, and the
    old call code is kept a release longer.
  - (c) As (a), with the old calls behind a setting for one release.
    Users with a problem can switch back during the beta; both kinds of call are tested in that release.
  - (d) Native calls in a stable release of their own, before the device link: a change of D15.
    Native calls sooner; the device link later.
- Recommendation: (a).

## Q4. H.264

- Premise: you decided on VP8 and Opus, as today (D4). gitsper, an outside GitHub account, has unsubmitted changes to
  call.js in their fork ([calls/tip](https://github.com/gitsper/simplex-chat/tree/calls/tip)); one adds H.264, used when
  both apps in a call support it. Today's master has no H.264, so native calls without it are no regression. The
  question is whether native calls add H.264 now or after this work.
- Options:
  - (a) recommended. VP8 and Opus only (D4); H.264 after this work.
    iPhones keep encoding video in software; Android phones use a hardware VP8 encoder where they have one. Costs no
    battery saving from hardware H.264 until after this work.
  - (b) H.264 in native calls now: a change of D4.
    Less battery for video between phones with hardware H.264, also to decode under Q8 (a) or (d); this work grows
    and ships later.
- Recommendation: (a).

## Facts behind the questions

Citations are files of simplex-chat at master `e574221e16` unless another source is named; "branch-heads/8078" is
Google's WebRTC M156.

| Question | Facts and sources; how the options work |
|---|---|
| Q11 | D12: every change is measured against master on what users see; no measures, networks or devices have been agreed for calls. Master's calls run in the WebView on Android and in the user's browser on desktop (CallView.android.kt:736-767; CallView.desktop.kt:179), so master is measured on those paths, in the same runs and on the same devices as native calls. Proposed harness: our own, on a Linux runner, run on demand: two clients, each with master's call.js in Chromium or with the native engine, calling through relays of the harness that add loss, delay and rate limits and change the network path during a call, with statistics read from WebRTC on both sides. gitsper's harness in their pull request #8403 is another way: two Chromium peers with call.js through such relays, about 400 lines added to the call tests of packages/simplex-chat-webrtc (harness.js, quality.js, bench.js, quality.test.js); against our own, it runs call.js only, so the native engines need a client in it, and it lives in the package that this work removes (D16). Its numbers are gitsper's and are not used here. Devices: D14 allows one real device, only where the emulator and the simulator cannot answer; the Android emulator runs the app under ARM translation, so phone results come from one real older Android phone with the 32-bit app (armeabi-v7a) on Device Farm, and the iPhone runs in the simulator on Apple silicon. |
| Q8, now | Android: the WebView, which Android runs in a separate process from Android 8, the app's minimum, except on devices with little memory (CallView.android.kt:736-767; common/build.gradle.kts:163). Desktop: the user's browser (CallView.desktop.kt:179). iOS: the app's process, VP8 by libvpx (project.pbxproj:782, 1428; WebRTCClient.swift:1276-1288). The camera, the microphone and the audio devices need the app's permissions, so they stay in the app's process in every option. The device link's WebRTC is driven by the core (device-link plan). |
| Q8, decisions | D1 and D2: neither a WebView nor a browser, and not inside libsimplex. The video-sandbox plan: video playback is not decoded in WebAssembly (its D1); the desktop app decodes videos from others in a separate process that the OS restricts (its D3); phones play them with the platform players (its D4); voice messages are played as videos are (its D8). |
| Q8, packets | WebRTC starts its own network thread with a socket server (pc/connection_context.cc:38-52 at branch-heads/8078). The sandbox module imports only the host's functions, and each call into it is a request that a host thread runs under a deadline (picture-sandbox plan, 3-spec.md:211, 251-254). |
| Q8 (a) | WebRTC's own decoders: on Android, a hardware VP8 decoder with libvpx as its fallback, and libvpx where the phone has no hardware VP8 decoder (DefaultVideoDecoderFactory.java:42-54 at branch-heads/8078); libvpx on desktop. The device link uses the same copy of WebRTC. |
| Q8 (b) | The process and its restrictions on Android (an isolated service), Linux, macOS and Windows (with the video sandbox's desktop process); the network sockets and the audio devices stay in the app's process, with their data passed through shared memory and a pipe; the frame encryption in that process with the call's key, a second implementation of the format. The device link uses the same process, with its data passed to the core as a byte stream, or has its own copy of WebRTC in the app. |
| Q8 (c), as an opt-in | As far as known, native call apps (Signal through RingRTC, WhatsApp, Telegram) run WebRTC in the app's process, and browsers in a restricted renderer process; no call app is known to decode call media in a WebAssembly sandbox. VP8 and Opus decoders compiled into the core's sandbox module, reached through decoder factories in the WebRTC library. Android's SDK takes both factories (PeerConnectionFactory.java:211, 226 at branch-heads/8078); upstream webrtc-java takes a video decoder factory of our own (PeerConnectionFactory.java:544 at `045b78d89b`) but only WebRTC's own audio decoders (AudioDecoderFactory.java), and the iOS SDK takes only a video decoder factory (RTCPeerConnectionFactory.h:44-60 at branch-heads/8078), so the audio decoder needs patch files on desktop and iOS. On desktop, a video decoder of our own in Java receives each frame through JNI (`VideoDecoderWrapper`), and webrtc-java creates natively only WebRTC's own decoders (VideoDecoderFactoryWrapper.cpp:72-80 at `045b78d89b`), so the same patch also sets a native video decoder factory. Each Opus frame is decoded by a blocking call on the path that plays sound (audio_transport_impl.cc:214, 235; neteq_impl.cc:437, 668 at branch-heads/8078), for 10 ms of audio per callback (audio_transport_impl.cc:230-231); a sandbox request waits until a host thread is free and then runs to its end (picture-sandbox plan, 3-spec.md:57-77), a picture's call may run until its deadline (:50-51), and a VP8 frame's decode may take longer than 10 ms; so a call's audio gets a host thread of its own, apart from the call's video and from pictures. On 32-bit phones the sandbox checks bounds in software (:252), and libvpx has no SIMD code for WebAssembly (its vpx_dsp has SIMD code for Arm, x86, MIPS, PowerPC and LoongArch only, at libvpx main), so video decoded there takes more CPU than WebRTC's own decoders; on the iPhone, master already decodes VP8 in software in the app's process (WebRTCClient.swift:1276-1288). The VP8 and Opus decoders make the core larger, in the app and in its iOS notification and share extensions, which link it (SimpleX NSE/NotificationService.swift, SimpleX SE/ShareAPI.swift). The work follows the media sandbox. |
| Q8, battery | With the 32-bit app (armeabi-v7a) on one real, older Android phone on Device Farm (D14): the CPU time per decoded second of all the app's processes, and under (d) of Android's media processes that decode its video, against master's app and the WebView's processes that run its calls, required lower (D19). On desktop under (d), the CPU time of the app and of the helper process against master's browser processes. The Android emulator is not used for these, as it runs the app under ARM translation. |
| Q8 (d) | Android: a video decoder of the SDK's hardware decoder, with Android's software decoder as its fallback (`VideoDecoderFallback`, as DefaultVideoDecoderFactory.java:48-51 composes them, with `PlatformSoftwareVideoDecoderFactory` in place of libvpx at branch-heads/8078); MediaCodec runs both outside the app's process. Codec2 codecs report the colour formats that WebRTC accepts (Codec2InfoBuilder.cpp:259, 311-312 at AOSP main; MediaCodecUtils.java:43-44 at branch-heads/8078); a decoder with other formats, possible among the OMX codecs of Android 8 and 9, is not used (MediaCodecVideoDecoderFactory.java:102-111). A phone shows no video only where neither its hardware nor Android's software VP8 decoder can be used. Desktop: VP8 decoded in the video sandbox's restricted process, which decodes VP8 with FFmpeg (video-sandbox plan, 3-spec.md:242), through a video decoder factory of our own in upstream webrtc-java (PeerConnectionFactory.java:544 at `045b78d89b`); the decoded frames are copied back, and the process starts at a call's first video frame. Contacts' audio stays in the app's process: the video-sandbox plan's D8 plays voice messages from others as videos, from files; a call's audio is decoded on the path that plays sound (audio_transport_impl.cc:214, 235; neteq_impl.cc:437, 668 at branch-heads/8078), so decoded in the desktop process or by MediaCodec, each audio frame would wait for another process there, and each platform would need an audio decoder of its own. |
| Q1 | iOS: WebRTCClient.swift drives WebRTC's iOS SDK; the core signals and encrypts frames (Mobile/WebRTC.hs). The device link drives WebRTC from the core through a table of functions (device-link plan). Under (a), one Kotlin engine in common code, the logic of call.js, over an interface of peer connections, transceivers, senders, receivers, tracks, statistics and capture, implemented over WebRTC's Android SDK and over webrtc-java; the engine of `sh/desktop-native-calls`, written on webrtc-java, is rewritten over it. Under (b), a C++ engine; Android's camera, audio and video views still come from WebRTC's Android SDK, and under Q8 (b) it fits the desktop call process, which has no Kotlin. Under (c), the media stays on WebRTC's threads, and the control events of calls reach the core; the device-link plan's C wrapper of WebRTC (`sxrtc`) covers peer connections and the data channel, its events ending at "data channel open, message, closed" (device-link plan, lines 619-646). |
| Q10 | BoringSSL is WebRTC's default (webrtc.gni:280 at branch-heads/8078). Questions of 24 and 25 Oct, answer 5. The desktop apps ship only OpenSSL's crypto library, libcrypto (desktop Main.kt:103-111 on Windows; scripts/desktop/build-lib-mac.sh:111-115). DTLS 1.3, the choice of key-exchange groups and WebRTC's own handshake retransmission timeouts (`DTLSv1_set_initial_timeout_duration`) compile only with BoringSSL (rtc_base/openssl_stream_adapter.cc:108-112, 609-627, 960-967, 1443-1449 at branch-heads/8078); with OpenSSL, a lost handshake packet is resent on OpenSSL's own timer. Under Q8 (b), the TLS library is in the call process. D9: patch files are allowed. |
| Q7 | Answer 3 of 25 Oct; question 7 of 5 Nov proposed WebRTC's Java module on Android and Signal's cubeb module on desktop, and only "no Oboe" is recorded (D5). WebRTC's modules: modules/audio_device/linux, mac and win, built by default (webrtc.gni:287 at branch-heads/8078). The device menu of `sh/desktop-native-calls`, its fallback to the system's default device and its notices of disconnected devices use cubeb (NativeCallEngine.kt:34-46, 89-94). Under (a), devices are listed and chosen, and their changes reported, through webrtc-java's device functions (MediaDevices.java:45-55; AudioDeviceModuleBase.java:169-210 at `045b78d89b`), and the fallback to the default device is written in the engine. webrtc-java finds a device by its id, and where no device has an id it uses the default device for any request (JNI_AudioDeviceModuleBase.cpp:50-68, 235, 272). The ids are left empty by WebRTC's PulseAudio and ALSA modules (audio_device_pulse_linux.cc:716-718, 754-756; audio_device_alsa_linux.cc:645-646, 664-665 at branch-heads/8078) and by its macOS module (audio_device_mac.cc:771-772, 790-791), and filled by its Windows module (audio_device_core_win.cc:1541-1543, 1617-1619). webrtc-java's patch_for_mac_deviceId.patch fills them on macOS; the PulseAudio module reads each device's name (:1361, 1390), which a patch of this work gives as its id; with ALSA alone, Linux calls use the default devices. A change of device is refused on most platforms while audio plays (AudioDeviceModuleBase.java:189-191, 206-208), so the engine stops and restarts audio to switch. Under (b), the cubeb module of Signal's RingRTC, built with Signal's fork of WebRTC. |
| Q3 | The desktop app opens the call page in the default browser (CallView.desktop.kt:179). The two options are drawn in images/1-01-desktop-call.svg. |
| Q5 | gitsper's claims in their pull request #8403, not verified by us: connected in 0.8 s in place of 1.6 s with STUN and TURN servers; media after a path change in 4.2–4.4 s in place of 7.6–8.2 s; received video 960x540 at 30 fps in place of 720x541 at 23 fps; audio concealed at 2% loss 0.03% in place of 1.2–1.6%, as its table and its summary give. The changes are in their branch calls/tip, not submitted. D16: call.js has no user once Android and desktop move to the native engine, and it is removed in this work with its package and the simplex.chat/call page. |
| Q6 | D15 (25 Oct, answer 2). D13: built from the end state. Under Q1 (a), Android and desktop share one engine. |
| Q4 | gitsper's series: a frame format of H.264 for the frame encryption, an optional list of codecs in `x.call.inv` and `x.call.offer` (`fb8824af84`), and code in call.js and in the iOS client (`97f1ed7bfa`, `70d25fad6b`, `ce3c6f3e8f`). The iOS app encodes VP8 in software (WebRTCClient.swift:1276-1288); WebRTC's Android SDK encodes VP8 in hardware where the phone reports a hardware VP8 encoder (HardwareVideoEncoderFactory.java:187-214 at branch-heads/8078). H.264 decoding follows Q8: the phones' decoders under (a) and (d), a decoder in the sandbox under an opt-in (c). Under (a), gitsper's H.264 commits are not merged under Q5 (a), and H.264 is later written once in the Kotlin engine and once in the iOS client; under (b), calls with earlier apps stay on VP8. |
