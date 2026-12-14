# WebRTC library for all calls: open questions

Each question states what is true now, the options with what users get and what each costs, and a recommendation.
Identifiers are stable, so the order of the questions is not the order of the numbers. The facts behind each question,
with their sources, and how each option works are in the last section. Decided questions are in
[2-decisions.md](2-decisions.md).

```mermaid
flowchart TD
  Q4["Q4. H.264"]
  Q10["Q10. The TLS library of WebRTC"]
  Q12["Q12. Calls when the app uses a SOCKS proxy"]
  Q7["Q7. Desktop audio"]
  Q3["Q3. The desktop call view"]
```

## Q4. H.264

- Premise: you decided on VP8 and Opus, as today (D4). Every iPhone the app supports encodes and decodes H.264 in
  hardware and has no VP8 hardware, so iPhones handle VP8 in software. Android requires every phone to encode and decode
  both codecs, in hardware or not: every Android chip examined (Qualcomm, MediaTek, Samsung Exynos, Google Tensor, 2016
  to 2025) has hardware H.264; hardware VP8 is on Exynos, Tensor G1 to G4 and Snapdragon up to the 865, and not on
  Snapdragon 888 (2021) and later, nor for sending on any MediaTek examined. Today's master has no H.264, so native
  calls without it are no regression; gitsper, an outside GitHub account, has unsubmitted changes to call.js
  ([calls/tip](https://github.com/gitsper/simplex-chat/tree/calls/tip)) that add it.
- Options:
  - (a) recommended. VP8 and Opus only (D4); H.264 after this work.
    Video as today: in software on every iPhone, on Snapdragon 888 and later, and for sending on MediaTek; in hardware
    elsewhere. Costs the battery that hardware H.264 saves: Apple measured up to an hour more on a 720p call on an
    iPhone 7 Plus.
  - (b) H.264 in native calls now, VP8 kept for earlier apps: a change of D4.
    Video between two new apps in hardware on every phone examined, so less battery and heat; calls with earlier apps
    stay on VP8. Costs: a new rule in the frame encryption, which today leaves only VP8's header in the clear; iOS
    calls change too; this work grows and ships later.
- Recommendation: (a) for the first release, as H.264 needs a new rule in the frame encryption and changes iOS calls;
  then H.264 as the next change, for the battery of iPhones and of newer Snapdragon and MediaTek phones.

## Q10. The TLS library of WebRTC

- Premise: WebRTC agrees a call's media keys with DTLS, the form of TLS over datagrams, which it builds with its own TLS
  library, BoringSSL. You asked whether it can use the OpenSSL that the app already includes, and said that this is
  worth trying; built that way, it needs OpenSSL's TLS library, which the desktop apps do not ship today. You also asked
  whether it can use our own TLS stack.
- Options:
  - (a) recommended. BoringSSL inside the WebRTC library.
    Nothing that users see changes; the app is larger by BoringSSL.
  - (b) The app's OpenSSL.
    Calls without DTLS 1.3 and with OpenSSL's handshake timers, so a lost handshake packet may delay the connection;
    the app is smaller by BoringSSL and larger by OpenSSL's TLS library; WebRTC's build files are patched.
  - (c) The core's own TLS library.
    Calls on a DTLS written for this work, as the core's TLS library has none: the most work, and a new implementation
    of a security protocol to review.
- Recommendation: (a), as (b) may delay connections by OpenSSL's handshake timers and (c) needs a new DTLS; the first
  pull request measures the sizes.

## Q12. Calls when the app uses a SOCKS proxy

- Premise: users can set a SOCKS proxy, such as Tor, for the app's connections. Calls do not use it today: by default a
  call goes only through the TURN relay, so the contact sees the relay's address and the relay sees the user's IP
  address; with the relay setting off, the contact can see it too. WebRTC has no SOCKS support of its own; a socket
  factory of ours can send a call to the relay over TCP through the proxy, as the device link plans.
- Options:
  - (a) As today: calls do not use the proxy.
    Calls as fast as today; the relay sees the user's IP address even when the app's other connections use the proxy.
  - (b) recommended. Calls through the proxy when it is on: to the relay over TCP, nothing over UDP.
    The relay sees the proxy's address and not the user's; calls are slower to connect and have more delay, most
    through Tor, measured in the first pull request.
- Recommendation: (b), as a proxy is set to hide the user's IP address from servers, and a call's relay is one of them;
  the delay through Tor is measured in the first pull request.

## Q7. Desktop audio

- Premise: desktop calls need an audio module that opens microphones and speakers; echo cancellation is WebRTC's own in
  both options, except on Windows under (a). On 25 Oct you noted that Signal keeps its audio module apart from WebRTC.
  Signal Desktop moved from WebRTC's modules to cubeb, Mozilla's audio library, in 2024 and 2025; Firefox uses cubeb;
  Chrome and Telegram Desktop use their own; the desktop branch `sh/desktop-native-calls` uses Signal's cubeb module,
  built on Google's WebRTC.
- Options:
  - (a) WebRTC's own audio modules, through webrtc-java.
    No dependency beyond WebRTC. On Windows the microphone goes through Windows' echo canceller at mono 16 kHz; on
    macOS and Windows a call stays on the old device when the system default changes, and sound stops when the device
    in use is unplugged, until the engine restarts it; on Linux, choosing a device needs a new patch.
  - (b) recommended. Signal's cubeb module from RingRTC, as Signal Desktop uses it since 2025.
    Microphones and speakers chosen on every system; the call follows the system default and falls back to it when a
    device is unplugged; echo cancellation at 48 kHz everywhere. Costs: Rust in the desktop build, 1.1 to 2.6 MB more,
    and no call audio on Linux without a PulseAudio-compatible sound server (PipeWire provides one).
- Recommendation: (b), as it keeps what the browser gives desktop users today, device choice and following the default,
  as Signal Desktop does; its forks become pinned submodules with patch files (D9), and it loads libpulse at runtime.

## Q3. The desktop call view

- Premise: today a desktop call opens in the default browser, and the app's chat list shows a floating call avatar that
  opens the contact's chat. Without the browser (D2) the app shows the call itself. On the phones, a call fills the
  screen, a back arrow returns to the chats, a green bar with the contact and the duration returns to the call, and a
  video call continues in picture-in-picture. You answered "neither" to a separate window and to a view over the main
  window collapsible to the floating avatar. The options are drawn in images/1-02-desktop-call-as-phones.svg.
- Options:
  - (c) As on the phones: the call fills the window; back to the chats, a bar at the top returns.
    The same call screen and way back as on the user's phone, in one window; the chats are usable after leaving the
    call. Costs: the video is hidden while the chats show.
  - (d) recommended. As (c), with the contact's video in a small tile over the chats.
    As on the phones, whose video calls continue in picture-in-picture; Signal Desktop shows calls this way. Costs:
    the tile covers part of the chats, and more work than (c).
  - (e) The call in the chat pane, beside the chat list.
    The chat list stays visible during the call. Costs: a smaller call view, and not as on the phones.
- Recommendation: (d), as it is the phones' call, picture-in-picture included.

## Facts behind the questions

Citations are files of simplex-chat at master `e574221e16` unless another source is named; "branch-heads/8078" is
Google's WebRTC M156.

| Question | Facts and sources; how the options work |
|---|---|
| Q4, iPhone | The app supports iOS 15.0 and later (project.pbxproj:2365), that is iPhone 6s and later (Apple, supported iPhone models, iOS 15). "On iOS, AVKit, AVFoundation and Video Toolbox will all use hardware codecs" (WWDC 2014, session 513). WebRTC's iOS H.264 encoder and decoder are VideoToolbox (sdk/objc/components/video_codec/RTCVideoEncoderH264.mm:712-723, RTCVideoDecoderH264.mm:269 at branch-heads/8078), and its VP8 is libvpx (RTCVideoEncoderVP8.mm:34; modules/video_coding/codecs/vp8/libvpx_vp8_decoder.cc:93). Apple's codec types list VP9 and no VP8 (CMVideoCodecType). WebKit: "on an iPhone 7 Plus in laboratory conditions, the use of H.264 on a 720p video call increases the battery life by up to an hour compared to VP8" (webkit.org/blog/8672). The app sends and receives VP8 only (WebRTCClient.swift:1276-1288). |
| Q4, Android CDD | Android 8.1 CDD 5.2: "Handheld device implementations MUST support the following encoding … [H-0-1] H.264 AVC … [H-0-2] VP8"; 5.3: [H-0-1] H.264 and [H-0-4] VP8 decoding; 5.2.3 and 5.3.6: "SHOULD use a hardware VP8 codec" (platform/compatibility/cdd at android-8.1.0_r3, 5_multimedia). Android 17 CDD 2.2.2: the same encoding and decoding requirements; hardware video codecs are required only under Media Performance Class (2.2.7.1), whose list names AVC, HEVC, VP9 and AV1, and not VP8 (source.android.com, android-17-cdd). |
| Q4, chips | Hardware H.264 encode and decode: every chip examined. Hardware VP8: Qualcomm Snapdragon 821 to 865 (kona: a VP8 encoder and decoder in the 4.19 video driver); none on Snapdragon 888, 778G, 695, 680 and the 8 Gen 1 to 8 Elite generations (the codec enums of the lahaina-era and current Qualcomm video drivers have no VP8; the stock media_codecs XMLs of Snapdragon 8 Gen 3 and 8 Elite list c2.qti.avc and no VP8); MediaTek MT6768, MT6789, MT6833, MT6893, MT6895, MT6983: VP8 decoding only; MT6765, MT6989: none (vendor media_codecs XMLs); Exynos 9611 to 1380 and Tensor G1 to G4: both (c2.exynos.vp8 in the media_codecs of device/google/gs101 and zumapro). Not verified: Tensor G5, the newest Exynos and Dimensity parts. |
| Q4, WebRTC | Android SDK at branch-heads/8078: from Android 10, any encoder that MediaCodec marks hardware-accelerated is used (HardwareVideoEncoderFactory.java:188-190); below it, only Qualcomm and Exynos OMX names (:206-231). Decoding takes any hardware decoder (HardwareVideoDecoderFactory.java:23). WebRTC builds no software H.264 on Android (webrtc.gni:173-174), so H.264 is sent only from a hardware encoder; VP8 falls back to libvpx. With Codec2 codecs, Android negotiates H.264 Constrained Baseline only (HardwareVideoEncoderFactory.java:268-271). A phone that cannot send H.264 does not offer it, so the call uses VP8 (pc/codec_vendor.cc:784, 1709-1726). |
| Q4, encryption | The frame encryption leaves VP8's header in the clear, 10 bytes for a key frame and 3 for others (WebRTCClient.swift:628-629, 646-647; call.ts:1769-1771); WebRTC packetizes an encrypted H.264 frame at its NAL start codes (rtp_format_h264.cc:45), and the iOS code records: "with the default factories two apps on WebRTC M156 chose H.264, and no video arrived" (WebRTCClient.swift:1276-1277). H.264 needs an H.264 rule for the clear bytes, or raw packetization. |
| Q4, battery | On one Android phone (Galaxy A70, video playback), hardware H.264 decoding used 4.3 to 4.5% of the battery per hour, hardware VP8 4.7 to 5.3%, and software VP8 5.0 to 7.4%, from 480p to 1080p (Kazantsev and Vatolin 2021, arxiv.org/pdf/2110.06529, figure 4, read from the bars). An encoder is a small share of a call's battery: "AV1 encoder itself increased CPU usage three-fold … the increase in battery usage was 5-6 percent" (engineering.fb.com, 2024-03-20). Not measured: VP8 against H.264 in a WebRTC call on the same Android phone. |
| Q4, gitsper | gitsper's series adds a frame format of H.264, an optional list of codecs in `x.call.inv` and `x.call.offer` (`fb8824af84`), and code in call.js and the iOS client (`97f1ed7bfa`, `70d25fad6b`, `ce3c6f3e8f`); it is not merged (D23). |
| Q10 | BoringSSL is WebRTC's default (webrtc.gni:280 at branch-heads/8078). Questions of 24 and 25 Oct, answer 5. The desktop apps ship only OpenSSL's crypto library, libcrypto (desktop Main.kt:103-111 on Windows; scripts/desktop/build-lib-mac.sh:111-115). DTLS 1.3, the choice of key-exchange groups and WebRTC's own handshake retransmission timeouts (`DTLSv1_set_initial_timeout_duration`) compile only with BoringSSL (rtc_base/openssl_stream_adapter.cc:108-112, 609-627, 960-967, 1443-1449 at branch-heads/8078); with OpenSSL, a lost handshake packet is resent on OpenSSL's own timer. D9: patch files are allowed. |
| Q10 (c) | The core's TLS is the Haskell tls library, `tls >=1.9.0 && <1.10` (simplexmq.cabal:420 at `475c496eae`, the commit that cabal.project pins), described as "Currently implement the TLS1.0, TLS1.1, TLS1.2 and TLS 1.3 protocol" (tls.cabal of tls-1.9.0), without DTLS. WebRTC creates its DTLS only as `OpenSSLStreamAdapter` (rtc_base/ssl_stream_adapter.cc:90-101 at branch-heads/8078), whose interface needs DTLS mode, retransmission timers, peer certificate digests and the export of SRTP keying material (rtc_base/ssl_stream_adapter.h:94-311). |
| Q12 | The app's SOCKS proxy setting, "Use SOCKS proxy" (AdvancedNetworkSettings.swift:111; SimpleXAPI.kt:3967-4002, passed to the core). Master's call code passes no proxy to calls: none in call.ts, the call views or WebRTCClient.swift. The relay setting is on by default (SimpleXAPI.kt:127; AppAPITypes.swift:2468) and sets the ICE transport policy to relay (call.ts:369; WebRTCClient.swift:161); the default relay is `turns:turn.simplex.im:443` over TCP (call.ts:359; WebRTCClient.swift:92). WebRTC M156 has no SOCKS support: its socket adapters are only `BufferedReadAdapter` and `AsyncSSLSocket` (rtc_base/socket_adapters.h:29, 60 at branch-heads/8078), and its port allocator has no proxy setting; `PORTALLOCATOR_DISABLE_UDP_RELAY` exists because "proxy servers usually don't handle UDP, using UDP will leak the IP address" (p2p/base/port_allocator.h:68-70). Under (b), as the device-link plan designs it (its 3.9): "SOCKS for TURN is implemented in the wrapper as a PacketSocketFactory for TCP sockets", host candidates of private addresses only, and no UDP to public addresses. |
| Q7, apps | Answer 3 of 25 Oct; question 7 of 5 Nov proposed Signal's cubeb module on desktop, and only "no Oboe" is recorded (D5). Signal Desktop: "Add new Audio Device Module option – Implement ADM using cubeb" (signalapp/ringrtc v2.48.1, 24 Sep 2024, CHANGELOG.md:906-913); production behind remote config from 3 Apr 2025 (Signal-Desktop `811a4c98da`); "Always use ringrtc ADM" (v2.54.0, 24 Jun 2025, CHANGELOG.md:649-659); no commit gives a reason, and an engineer wrote of a "completely new audio backend for calls, which has resolved quite a few unrelated audio issues, but seems to have created a couple more" (Signal-Desktop #7335). Chromium excludes WebRTC's modules (`rtc_include_internal_audio_device = !build_with_chromium`, webrtc.gni:283, 287 at branch-heads/8078) and uses its own `WebRtcAudioDeviceImpl`. Firefox opens devices through cubeb (dom/media/GraphDriver.cpp:534) with WebRTC's AEC3 (MediaEngineWebRTCAudio.cpp:1309-1319). Telegram Desktop uses its own OpenAL module (desktop-app/lib_webrtc, webrtc_create_adm.cpp:24-34). |
| Q7, echo | WebRTC enables echo cancellation by default (media/engine/webrtc_voice_engine.cc:133-146) and uses a module's built-in canceller instead when it reports one (:676-693). (a) on Linux and macOS reports none (audio_device_generic.cc:17-19), so AEC3 runs. (a) on Windows: webrtc-java creates the module with `kPlatformDefaultAudio` (JNI_PeerConnectionFactory.cpp:139 at `045b78d89b`), that is `AudioDeviceWindowsCore` (audio_device_impl.cc:183-190), which creates Windows' Voice Capture DSP (win/audio_device_core_win.cc:464-477), reports it (:2593-2595) and records through it in mono at 16 kHz (:2044-2062, 2131-2133); read from code, not run. (b): RingRTC's module reports no built-in canceller (simplex-chat/webrtc-signal, audio_device.h:161-164), so AEC3 runs at 48 kHz; macOS voice processing is off in the fork (simplex-chat/ringrtc, audio_device_module.rs:671, 1335). |
| Q7, devices | (a): device ids are empty on Linux and macOS (audio_device_pulse_linux.cc:716-718; audio_device_mac.cc:771-772), and webrtc-java then uses the default device for any request (JNI_AudioDeviceModuleBase.cpp:50-68); macOS gets numeric ids from webrtc-java's patch (patch_for_mac_deviceId.patch:15-18), while Apple documents only the device UID as persistent (AudioHardwareBase.h:623-629); Windows ids are filled (audio_device_core_win.cc:1532-1549). A switch is refused while audio is set up (audio_device_pulse_linux.cc:677-679; audio_device_mac.cc:732-734; audio_device_core_win.cc:1386-1388); on macOS the module stops when the device in use dies (:1868-1914), and on Windows the render thread ends on an error (:2838-2842). (b): real ids on all systems (cubeb_wasapi.cpp:3393-3394; cubeb-coreaudio-rs mod.rs:1934-1939; cubeb-pulse-rs context.rs:407-420); a stream with no chosen device follows the system default (cubeb_wasapi.cpp:2912-2927; cubeb-coreaudio-rs mod.rs:4700-4766), and the fork falls back to the default when the chosen device is missing (simplex-chat/ringrtc, audio_device_module.rs:398-400, 1348). |
| Q7, Linux | Neither option talks to PipeWire natively; both reach it through pipewire-pulse. (a) loads libpulse at runtime (audio_device_pulse_linux.cc:1560-1566); WebRTC's default on Linux is PulseAudio without a fallback, so an ALSA-only system needs the engine to create the ALSA module (audio_device_impl.cc:218-226). (b) needs the PulseAudio API: cubeb's ALSA backend offers only "default" and no device events (cubeb_alsa.c:1474-1498, 1537), and RingRTC's module then fails to start (Signal-Desktop #7937: "Anything that presents the pulse API should work, e.g. pipewire-pulse"); the fork links libpulse.so.0 at load. Bluetooth: neither sets `media.role`; PipeWire's WirePlumber switches a headset to its microphone profile for any capture stream (autoswitch-bluetooth-profile.lua:14-18), PulseAudio only for `media.role=phone` (module-bluetooth-policy.c:38-39). |
| Q7, cost | (b): Rust 1.97.1 (the fork's rust-toolchain.toml:2), cmake and libpulse-dev; the native library is larger by 2.57 MB on Linux x64, 2.55 MB on macOS arm64 and 1.08 MB on Windows x64 (webrtc-java 0.19.0 against the fork's 0.19.0-simplex.3, measured); RingRTC and its bridge are AGPL-3.0-only, as SimpleX Chat is AGPL-3.0, and cubeb is ISC; today four forks with commits and files copied from RingRTC, which become pinned submodules with patch files (D9). The fork of `sh/desktop-native-calls` builds Google WebRTC branch-heads/7977 (simplex-chat/webrtc-java, webrtc-jni/pom.xml:15 at `0a002215`), and only RingRTC's audio module files are compiled, with one file of Signal's WebRTC fork (cubeb-adm/CMakeLists.txt:10-11); the module implements WebRTC 8078's `AudioDeviceModule` interface (api/audio/audio_device.h:70-161). (a): webrtc-java's four audio patches and a new Linux id patch. Issues Signal had after the switch: silent 5.1 speakers (#7379, fixed), keyboard noise on Windows (#7335, open), hiss (#7719, fixed). |
| Q3, phones | Android: a call opens `CallActivity`, a full-screen activity (App.kt:227-235; CallActivity.kt:248-260); its back arrow, and the system Back, leave it (CallView.android.kt:358; CallActivity.kt:129-141); a video call then continues in picture-in-picture (CallActivity.kt:224-227); the chats show a green bar with the contact's name and the duration (App.kt:167-170, 296-310; ChatListView.android.kt:75-117), whose tap returns to the call (ChatListView.android.kt:47, 52, 61). iOS: `ActiveCallView` over the app (ContentView.swift:70-92); "Back" leaves it (ActiveCallView.swift:321-327, 393-404); a 40-point green bar with the name and the duration returns (ContentView.swift:203-215); a video call continues in picture-in-picture (CallViewRenderers.swift:41-64). |
| Q3, desktop | Today the call page opens in the default browser (CallView.desktop.kt:176-179); the chat list shows a floating call avatar whose click opens the contact's chat (ChatListView.desktop.kt:107-151, 118-123); the chat header shows the duration and an end-call button (ChatView.kt:1277-1305). Signal Desktop: the call fills the main window (Signal-Desktop at `9ba3cfacff`, stylesheets/_modules.scss:2810-2823); "Minimize call" leaves a draggable tile in the window, and "Fullscreen call" returns (CallingPip.dom.tsx:110-117, 657-739). Telegram Desktop: a separate call window and a call bar over the chat column (tdesktop at `dfb6feeb3d`, calls/calls_panel.cpp:104-107; calls_top_bar.cpp:266-274). Element Desktop: the call replaces the room's timeline, and a floating tile appears in another room (element-web at `d8f410b157`, RoomView.tsx:2741-2753; PipContainer.tsx:57-61). WhatsApp Desktop: calls "in a resizable standalone window … set to be always on top" (WhatsApp blog, 2021-03-04). Compose Desktop 1.8.2, which the app uses, offers `alwaysOnTop` for a window. |
