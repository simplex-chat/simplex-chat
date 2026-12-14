# Calls and the device link: open questions

Each question states what is true now, the options with what users get and what each costs, and a recommendation.
The questions on what users see come first, then the technical ones. Identifiers are stable, and Q4, Q7, Q10 and Q12
keep the ids of the library plan, so the order is not the order of the numbers. The facts behind each question, with
their sources, are in the last section. Decided questions are in [2-decisions.md](2-decisions.md).

```mermaid
flowchart TD
  Q19["Q19. The phone's notifications during a session"]
  Q20["Q20. A desktop call when its session is lost"]
  Q13["Q13. A session that the phone starts"]
  Q14["Q14. A desktop's code opened outside Link a desktop"]
  Q15["Q15. A tap on the notification of a request"]
  Q16["Q16. Android in the background, Connect without asking on"]
  Q17["Q17. The contact's video after leaving a desktop call"]
  Q18["Q18. When old local-network links stop"]
  Q4["Q4. H.264"]
  Q10["Q10. The TLS library of WebRTC"]
  Q12["Q12. Calls when the app uses a SOCKS proxy"]
  Q7["Q7. Desktop audio"]
```

## Q19. The phone's notifications during a session

- Premise: during a session, the phone's core sends its events to the desktop, so the desktop shows the notifications
  of the phone's profiles, as today (R10). Today the phone stays on its session screen, as leaving it ends the session;
  with this plan the session continues while the phone is locked (R17), and the phone then shows no notification that
  names the chat: Android shows none, and the iPhone shows "Encrypted message or another app event" for each message
  and call, without a call screen. Using the chats on both devices at once is further work (D42). The options are drawn
  in images/q-19-phone-notifications.svg.
- Options:
  - (a) Only the desktop notifies.
    No notification twice at the desk; away from the desk, messages and calls reach the user only on the desktop until
    the session ends. Costs: the iPhone's notifications of these messages are hidden during a session.
  - (b) recommended. The phone notifies too; opening a notification or answering a call on the phone ends the session.
    Nothing is missed away from the desk; at the desk, notifications come on both devices; the chats stay on one device
    at a time (D42). Costs: during a session the core also passes notifications to the phone's app, and a call that
    rings on both stops on one when the other answers.
  - (c) The phone rings for calls only.
    Calls are not missed away from the desk; messages show only on the desktop. Costs: as (b), for calls.
- Recommendation: (b), as a session now continues with the phone in a pocket, and a missed call costs users more than a
  second notification.

## Q20. A desktop call when its session is lost

- Premise: a call to the phone's profile taken on the desktop sends its messages through the phone's core, while its
  audio and video go between the desktop and the contact (R10). While the session reconnects (R16), the call keeps its
  audio and video but cannot restart its own connection; when the session ends, the desktop switches to its own
  profiles, and today nothing ends the call. The recommended answer is drawn in images/1-17-call-session-lost.svg.
- Options:
  - (a) recommended. The call goes on while its own connection holds and ends with the session; Disconnect during a
    call asks first.
    A short loss of the session does not drop the call; the call never outlives its session, so the phone's record of
    it stays right. When the session ends, the phone's core ends the call and tells the contact, at once when the
    phone is online; otherwise the contact's call ends by itself after 30 s without a connection. Disconnect on the
    phone ends the call with the session: the session screen asks first, and the Disconnect of the Live Activity and of
    the notification does not. Costs: if the call's own connection breaks while the session reconnects, the call waits
    for the session up to its own 30 s, then ends.
  - (b) The call ends as soon as the session is lost.
    Calls drop at every network change of the session.
- Recommendation: (a), as it keeps calls through short losses and ends them with the session.

## Q13. A session that the phone starts

- Premise: either device starts a session (D26). When the desktop starts it, the phone asks, unless "Connect without
  asking" is on for that desktop (D27). When the phone starts it, the desktop switches to the phone's chats. The options
  are drawn in images/q-13-desktop-accepts.svg.
- Options:
  - (a) recommended. The desktop accepts without asking.
    One tap on the phone shows its chats on the desktop, as the phone's owner asked; whoever is at the desktop then
    sees them, as after the desktop's own Connect.
  - (b) The desktop asks, for a phone set to "Ask before connecting" on that desktop.
    A second confirmation at the desktop, for desktops that other people use. Costs: a setting and a dialog.
- Recommendation: (a), as the session is asked for by the user who holds the phone and its chats.
- Earlier id: device-link plan Q3.

## Q14. A desktop's code opened outside Link a desktop

- Premise: the pairing code is a link with the path `/d` (D19); it can also reach the phone in a chat, from the
  clipboard or from a web page. A linked desktop shows the phone's chats in each session. Today a desktop is linked only
  from the phone's desktop screen. The options are drawn in images/q-14-device-link-elsewhere.svg.
- Options:
  - (a) recommended. An alert that points to Use from desktop, without linking.
    Desktops are linked only where the user expects it, by a scan in Use from desktop. Costs: a code that reaches the
    phone as a link cannot be used; the user scans it from the desktop's screen.
  - (b) An alert "Link a desktop?" that links.
    A code opened anywhere links after one confirmation.
- Recommendation: (a), as linking gives a desktop all the phone's chats, and the scan in Use from desktop serves the
  user's own desktop.
- Earlier id: device-link plan Q1.

## Q15. A tap on the notification of a request

- Premise: when the app is closed or in the background, a desktop's request shows a notification, "<desktop> wants to
  connect", with Decline (R13). The phone's lock screen and SimpleX Lock apply before the app opens.
- Options:
  - (a) recommended. The tap connects.
    One tap, as the notification says: "Tap to use SimpleX Chat from this desktop." Costs: the session starts without a
    second look at the app.
  - (b) The tap opens the app's sheet with Connect and Not now.
    Two taps for every session started from the desktop.
- Recommendation: (a), as the notification already names the desktop and asks.
- Earlier id: device-link plan Q2.

## Q16. Android in the background, Connect without asking on

- Premise: the phone accepts without a tap only when the app is open and "Connect without asking" is on (D26). With
  notifications "Always on", the Android app keeps running in the background, so it could accept there too.
- Options:
  - (a) recommended. A notification to tap, as on the iPhone.
    The same on both phones; a tap whenever the app is not on the screen.
  - (b) Accepted without a tap.
    No tap; a session can start while the user is not looking at the phone.
- Recommendation: (a), as D26 limits sessions without a tap to an open app.
- Earlier id: device-link plan Q4.

## Q17. The contact's video after leaving a desktop call

- Premise: a desktop call opens as on the phones (D2). On the phones, Back leads to the chats, and a video call
  continues in the system's picture-in-picture window, which also stays above other apps. The options are drawn in
  images/q-17-desktop-video.svg.
- Options:
  - (a) recommended. A tile inside the app's window, with mute and end; a click on it returns to the call.
    The video stays in view over the chats, in one window, as Signal Desktop shows calls; it is hidden with the window.
  - (b) A small window of its own, above other apps.
    The video stays visible over other apps and on another monitor, as on the phones. Costs: a second window, and a
    window above other apps does not work in every Linux desktop.
  - (c) The bar only.
    No video until the user returns to the call.
- Recommendation: (a), as it keeps the video in view at the least cost; (b) can follow.

## Q18. When old local-network links stop

- Premise: old local-network links keep working with a notice that they will be removed (D23); the notice can name
  when.
- Options:
  - (a) recommended. In the second stable release after this one.
    Users have two releases to upgrade each link with one scan. Costs: the old code and its tests are kept for two
    releases.
  - (b) In the next stable release.
    One release to upgrade.
  - (c) No release named yet; the notice says "in a future version".
    No deadline; the old code and its tests stay until a release is named.
- Recommendation: (a), as it gives time to upgrade and removes the old code soon.
- Earlier id: device-link plan Q5.

## Q4. H.264

- Premise: you decided on VP8 and Opus, as today (D11), and that battery use in calls goes down compared with master
  (D14). Today iPhones send and receive VP8 in software, as they have no VP8 hardware; Android and desktop calls use
  the WebView's and the browser's WebRTC, with VP8 first. Every phone chip examined has hardware H.264; Snapdragon 888
  and later have no VP8 hardware, and the MediaTek parts examined no VP8 hardware encoder. Today's master has no
  H.264, so native calls without it are no regression; gitsper, an outside GitHub account, has unsubmitted changes
  that add it ([calls/tip](https://github.com/gitsper/simplex-chat/tree/calls/tip)).
- Options:
  - (a) VP8 and Opus only (D11); H.264 after this work.
    iPhone calls keep master's software video (D7, D8), so their battery use does not go down (D14); Android against
    master is known only from the measurement (D39). Video on slow networks and calls with earlier apps as today.
  - (b) recommended. H.264 now between two new phone apps, VP8 otherwise: a change of D11.
    Video in hardware on every iPhone and every Android chip examined, so less battery: Apple measured up to an hour
    more on a 720p call on an iPhone 7 Plus. Video on slow networks may be worse: Meta found phones' hardware encoders
    often worse than software ones at 320×180, 7 fps and 200 kbps. Earlier apps and desktops stay on VP8 in today's
    format (D10). Costs: an H.264 frame format in the encryption, each app's codecs in the call invitation, iOS calls
    change, and the work grows.
- Recommendation: (b), a change of D11: with VP8 alone, iPhone calls keep master's software video, so their battery
  use does not go down (D14); D39's runs compare resolution and frame rate on slow networks with master's, and a loss
  comes to you as a trade-off (D38).
- Earlier: on the library plan's page you asked which phones support H.264, and whether Android does too; the premise
  and the facts answer it.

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
- Earlier: on the library plan's page you asked whether WebRTC can use our own TLS stack, and whether BoringSSL can use
  the app's SOCKS proxy. Option (c) answers the first. A call's traffic goes through WebRTC's own sockets, whatever the
  TLS library, so the proxy is question Q12.

## Q12. Calls when the app uses a SOCKS proxy

- Premise: users can set a SOCKS proxy, such as Tor, for the app's connections. Calls do not use it today: by default a
  call goes only through the TURN relay, so the contact sees the relay's address and the relay sees the user's IP
  address; with the relay setting off, the contact can see it too. WebRTC has no SOCKS support of its own; the app can
  send a call to the relay over TCP through the proxy, as the device link does (D29).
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
  built on Google's WebRTC. On 13 Dec you chose (a), writing that the page gave you no information to choose; the
  options now state what users get on each system.
- Options:
  - (a) WebRTC's own audio modules, through webrtc-java.
    No dependency beyond WebRTC. On Windows the microphone goes through Windows' echo canceller at mono 16 kHz; on
    macOS and Windows a call stays on the old device when the system default changes, and sound stops when the device
    in use is unplugged, until the engine restarts it; on Linux, choosing a device needs a new patch.
  - (b) recommended. Signal's cubeb module from RingRTC, as Signal Desktop uses it since 2025.
    Microphones and speakers chosen on every system; the call follows the system default and falls back to it when a
    device is unplugged; echo cancellation at 48 kHz everywhere. Costs: Rust in the desktop build, 1.1 to 2.6 MB more,
    a patch to load libpulse only when a call starts, and no call audio on Linux without a PulseAudio-compatible sound
    server (PipeWire provides one).
- Recommendation: (b), as it keeps what the browser gives desktop users today, device choice and following the default,
  as Signal Desktop does.

## Facts behind the questions

Citations are files of simplex-chat at master `e574221e16` unless another source is named; "branch-heads/8078" is
Google's WebRTC M156; "device-link plan" is plans/2026-11-21-device-link.md on `ep/device-link`.

| Question | Facts and sources; how the options work |
|---|---|
| Q19 | During a session the phone's core sends its events to the desktop (Controller.hs:1832-1837; `allowRemoteEvent` holds back only session events, :1121-1131). Android's notifications of messages and calls come from those events (SimpleXAPI.kt:3170; CallManager.kt:11-17), so the phone shows none during a session. The iOS background change (D25) keeps the chat active in the background during a session (SimpleXApp.swift on `ep/ios-desktop-background`); with the chat active, the notification extension shows each push as it arrives (NotificationService.swift:366), and the push reads "Encrypted message or another app event" (simplexmq at `475c496eae`, Notifications/Server/Push/APNS.hs:301); CallKit's call screen is shown only when the extension processes messages (NotificationService.swift:652-705). The extension may hide notifications (the filtering entitlement, SimpleX NSE.entitlements:13). The desktop shows a system notification of a call when its window is not focused (NtfManager.desktop.kt:24-53). |
| Q20 | A desktop call of the phone's profile sends its offer, answer, candidates and status through the phone's core (CallView.desktop.kt:40-59, 78); its audio and video go between the desktop and the contact. When a session stops, the desktop switches to its own profiles (SimpleXAPI.kt:3621-3624), and nothing ends the call. A call restarts ICE every 10 s through its messages and ends when it does not reconnect in 30 s (call.ts:312-314, 517-618). The iOS background change runs the Live Activity's Disconnect as an App Intent, without a dialog (RemoteCtrlLiveActivity.swift:72 on `ep/ios-desktop-background`). |
| Q13 | Today a session needs the desktop's action: it shows a QR code, or announces itself on the local network after Connect, and the phone connects to it (device-link plan, section 1). The device-link plan's flow of a session that the phone starts: the desktop accepts while its app runs, switches to the phone and shows "Connected to <phone>" (its 2.3). "Connect without asking" is a setting of the phone, per desktop, off by default (D27). |
| Q14 | Today the phone reads a desktop's address only in its desktop screen: by a scan, or, with developer tools on, by "Paste desktop address" (ConnectDesktopView.swift:159-161, 333-339); chats and the new-chat scanner do not recognise a desktop's address (Markdown.hs and the NewChatView files contain no `xrcp`). The `/d` path is recognised without reading the link's data (D19), so the app can tell a desktop's code from a contact's invitation wherever it is opened. |
| Q15 | The notification: title "<desktop> wants to connect", body "Tap to use SimpleX Chat from this desktop.", action "Decline"; on Android in the channel "Desktop connection requests"; a request older than 2 minutes shows neither a notification nor a sheet, and a tap after that asks "Request expired … Connect now?" (device-link plan, 2.2). |
| Q16 | With notifications "Always on" ("Instant" in onboarding: strings.xml:340, 1415), the Android app's service runs in the background (`NotificationsMode.SERVICE`; the desktop screen starts the service itself only in the other modes, ConnectDesktopView.kt:61-68). |
| Q17 | Phones: Android enters picture-in-picture on Back in a video call (CallActivity.kt:224-227), iOS through `AVPictureInPictureController` (CallViewRenderers.swift:41-64); the chats show a green bar with the name and the duration (App.kt:167-170, 296-310; ContentView.swift:203-215). Signal Desktop: "Minimize call" leaves a draggable tile inside the window, and "Fullscreen call" returns (Signal-Desktop at `9ba3cfacff`, CallingPip.dom.tsx:110-117, 657-739); an outside contribution of a separate always-on-top call window was closed unmerged on 5 Nov 2026 (Signal-Desktop #8086). Telegram Desktop: a separate call window with a pin-on-top button, except on Wayland (tdesktop at `dfb6feeb3d`, calls/calls_panel.cpp:394-397, 1249-1298). WhatsApp Desktop: calls "in a resizable standalone window … set to be always on top" (WhatsApp blog, 2021-03-04). Compose Desktop 1.8.2, which the app uses, offers `alwaysOnTop` for a window (Window.desktop.kt:333-344). |
| Q18 | Old links keep today's local-network flow, its discovery and its three phone settings, shown only under "Old links"; the upgrade keeps the records of the pairing, so the phone's files on the desktop are kept (device-link plan, 2.6). |
| Q4, master | iOS sends and receives VP8 only, encoded and decoded by libvpx (WebRTCClient.swift:16, 1276-1288; RTCVideoEncoderVP8.mm:34 and modules/video_coding/codecs/vp8/libvpx_vp8_encoder.cc:295-297 at branch-heads/8078). Android and desktop: call.js puts VP8 first among the codecs of the WebView's or the browser's WebRTC (call.ts:1094-1109), and iOS offers VP8 only, so calls use VP8. Not checked: whether a WebView or a browser encodes and decodes VP8 in hardware. |
| Q4, iPhone | The app supports iOS 15.0 and later (project.pbxproj:2365), that is iPhone 6s and later (Apple, supported iPhone models, iOS 15). "On iOS, AVKit, AVFoundation and Video Toolbox will all use hardware codecs" (WWDC 2014, session 513). WebRTC's iOS H.264 encoder and decoder are VideoToolbox (sdk/objc/components/video_codec/RTCVideoEncoderH264.mm:712-723, RTCVideoDecoderH264.mm:269 at branch-heads/8078), and its VP8 is libvpx (RTCVideoEncoderVP8.mm:34; modules/video_coding/codecs/vp8/libvpx_vp8_decoder.cc:93). Apple's codec types list VP9 and no VP8 (CMVideoCodecType). WebKit: "on an iPhone 7 Plus in laboratory conditions, the use of H.264 on a 720p video call increases the battery life by up to an hour compared to VP8" (webkit.org/blog/8672). The app sends and receives VP8 only (WebRTCClient.swift:1276-1288). |
| Q4, Android CDD | Android 8.1 CDD 5.2: "Handheld device implementations MUST support the following encoding … [H-0-1] H.264 AVC … [H-0-2] VP8"; 5.3: [H-0-1] H.264 and [H-0-4] VP8 decoding; 5.2.3 and 5.3.6: "SHOULD use a hardware VP8 codec" (platform/compatibility/cdd at android-8.1.0_r3, 5_multimedia). Android 17 CDD 2.2.2: the same encoding and decoding requirements; hardware video codecs are required only under Media Performance Class (2.2.7.1), whose list names AVC, HEVC, VP9 and AV1, and not VP8 (source.android.com, android-17-cdd). |
| Q4, chips | Hardware H.264 encode and decode: every chip examined. Hardware VP8: Qualcomm Snapdragon 821 to 865 (kona: a VP8 encoder and decoder in the 4.19 video driver); none on Snapdragon 888, 778G, 695, 680 and the 8 Gen 1 to 8 Elite generations (Qualcomm's video driver for the Snapdragon 888, lahaina: decoders H.264, HEVC, VP9 and MPEG-2, encoders H.264 and HEVC, msm/vidc/msm_vidc_platform.c:142-146, 2228; its current driver has no VP8 in its codec enum, driver/vidc/inc/msm_vidc_internal.h:463-469 on video-kernel.lnx.4.0.r4-rel, and for the Snapdragon 8 Gen 3 lists encoders H.264, HEVC and HEIC, decoders H.264, HEVC, VP9, AV1 and HEIC, msm_vidc_pineapple.c:285-286; the stock media_codecs XMLs of Snapdragon 8 Gen 3 and 8 Elite list c2.qti.avc and no VP8); MediaTek MT6768, MT6789, MT6833, MT6893, MT6895, MT6983: VP8 decoding only; MT6765, MT6989: none (vendor media_codecs XMLs); Exynos 9611 to 1380 and Tensor G1 to G4: both (c2.exynos.vp8 in the media_codecs of device/google/gs101 and zumapro). Not verified: Tensor G5, the newest Exynos and Dimensity parts. |
| Q4, WebRTC | Android SDK at branch-heads/8078: from Android 10, any encoder that MediaCodec marks hardware-accelerated is used (HardwareVideoEncoderFactory.java:188-190); below it, only Qualcomm and Exynos OMX names (:206-231). Decoding takes any hardware decoder (HardwareVideoDecoderFactory.java:23). WebRTC builds no software H.264 on Android (webrtc.gni:173-174), so H.264 is sent only from a hardware encoder; VP8 falls back to libvpx. With Codec2 codecs, Android negotiates H.264 Constrained Baseline only (HardwareVideoEncoderFactory.java:268-271). A phone that cannot send H.264 does not offer it, as a send-and-receive offer lists only the codecs both sent and received, so the call uses VP8 (pc/codec_vendor.cc:1622-1630, 1709-1725). |
| Q4, quality | Meta on phones' H.264 and H.265 hardware encoders: "those encoders are designed for common use cases such as camera capture … the results of encoding a 7 FPS, 320×180, 200 Kbps video are often worse than those of software encoders running on the same mobile device" (engineering.fb.com, 2024-03-20). WebRTC builds no software H.264 for Android and iOS (webrtc.gni:173-174), so H.264 on phones has no software encoder to fall back to; Android's Codec2 encoders send Constrained Baseline only, as WebRTC offers High profile only for `OMX.Exynos.` encoders (HardwareVideoEncoderFactory.java:132-151, 268-271; MediaCodecUtils.java:28). Not measured: VP8 against H.264 on slow networks in the app's calls. |
| Q4, encryption | The frame encryption leaves VP8's header in the clear, 10 bytes for a key frame and 3 for others (WebRTCClient.swift:628-629, 646-647; call.ts:1769-1771); WebRTC splits an H.264 frame at every start code, 00 00 01, that it finds in the frame (common_video/h264/h264_common.cc:25-46, called at modules/rtp_rtcp/source/rtp_format_h264.cc:45): the encryption hides the frame's start codes after its first bytes, and the encrypted bytes can contain new ones. The iOS code records: "with the default factories two apps on WebRTC M156 chose H.264, and no video arrived" (WebRTCClient.swift:1276-1277). H.264 needs an H.264 rule for the clear bytes, or WebRTC's raw packetization, which sends a frame without parsing it (modules/rtp_rtcp/source/rtp_format.cc:61-62). |
| Q4, work | Under (b): a frame format of H.264 in the frame cryptor and in the iOS client (WebRTCClient.swift:626-660); each app's codecs in the call invitation and offer, so that H.264 is chosen only between two apps with that format, as gitsper's `fb8824af84` does; on iOS, encoder and decoder factories with VideoToolbox H.264 besides VP8 (WebRTCClient.swift:16, 1276-1288); tests of new apps on H.264, and of new apps with earlier apps and desktops on VP8. Desktops stay on VP8: WebRTC's H.264 on desktop is OpenH264 and FFmpeg, in software (webrtc.gni:158-174), so it saves no battery there. |
| Q4, licensing | Not researched. WebRTC's build file: "CHECK THE OPENH264, FFMPEG AND H.264 LICENSES/PATENTS BEFORE BUILDING" (webrtc.gni:165 at branch-heads/8078), for its software H.264, which it builds only off Android and iOS (:173-174). Under (b), phones use their own encoders and decoders (VideoToolbox, MediaCodec), and desktops stay on VP8 with WebRTC built without `rtc_use_h264`, so the apps ship no H.264 encoder or decoder of their own. |
| Q4, battery | On one Android phone (Galaxy A70, video playback), hardware H.264 decoding used 4.3 to 4.5% of the battery per hour, hardware VP8 4.7 to 5.3%, and software VP8 5.0 to 7.4%, from 480p to 1080p (Kazantsev and Vatolin 2021, arxiv.org/pdf/2110.06529, figure 4, read from the bars). An encoder is a small share of a call's battery: "AV1 encoder itself increased CPU usage three-fold … the increase in battery usage was 5-6 percent" (engineering.fb.com, 2024-03-20). Not measured: VP8 against H.264 in a WebRTC call on the same Android phone. |
| Q4, gitsper | gitsper's series adds a frame format of H.264, an optional list of codecs in `x.call.inv` and `x.call.offer` (`fb8824af84`), and code in call.js and the iOS client (`97f1ed7bfa`, `70d25fad6b`, `ce3c6f3e8f`); it is not merged (D9). |
| Q10 | BoringSSL is WebRTC's default (webrtc.gni:280 at branch-heads/8078). Questions of 24 and 25 Oct, answer 5. The desktop apps ship only OpenSSL's crypto library, libcrypto (desktop Main.kt:103-111 on Windows; scripts/desktop/build-lib-mac.sh:111-115). DTLS 1.3, the choice of key-exchange groups and WebRTC's own handshake retransmission timeouts (`DTLSv1_set_initial_timeout_duration`) compile only with BoringSSL (rtc_base/openssl_stream_adapter.cc:108-112, 609-627, 960-967, 1443-1449 at branch-heads/8078); with OpenSSL, a lost handshake packet is resent on OpenSSL's own timer. D34: patch files are allowed. |
| Q10 (c) | The core's TLS is the Haskell tls library, `tls >=1.9.0 && <1.10` (simplexmq.cabal:420 at `475c496eae`, the commit that cabal.project pins), described as "Currently implement the TLS1.0, TLS1.1, TLS1.2 and TLS 1.3 protocol" (tls.cabal of tls-1.9.0), without DTLS. WebRTC creates its DTLS only as `OpenSSLStreamAdapter` (rtc_base/ssl_stream_adapter.cc:90-101 at branch-heads/8078), whose interface needs DTLS mode, retransmission timers, peer certificate digests and the export of SRTP keying material (rtc_base/ssl_stream_adapter.h:94-311). |
| Q12 | The app's SOCKS proxy setting, "Use SOCKS proxy" (AdvancedNetworkSettings.swift:111; SimpleXAPI.kt:3967-4002, passed to the core). Master's call code passes no proxy to calls: none in call.ts, the call views or WebRTCClient.swift. The relay setting is on by default (SimpleXAPI.kt:127; AppAPITypes.swift:2468) and sets the ICE transport policy to relay (call.ts:369; WebRTCClient.swift:161); the default relay is `turns:turn.simplex.im:443` over TCP (call.ts:359; WebRTCClient.swift:92). WebRTC M156 has no SOCKS support: its socket adapters are only `BufferedReadAdapter` and `AsyncSSLSocket` (rtc_base/socket_adapters.h:29, 60 at branch-heads/8078), and its port allocator has no proxy setting; `PORTALLOCATOR_DISABLE_UDP_RELAY` exists because "proxy servers usually don't handle UDP, using UDP will leak the IP address" (p2p/base/port_allocator.h:68-70). Under (b), as the device-link plan designs it (its 3.9): "SOCKS for TURN is implemented in the wrapper as a PacketSocketFactory for TCP sockets", host candidates of private addresses only, and no UDP to public addresses. |
| Q7, apps | Answer 3 of 25 Oct; question 7 of 5 Nov proposed Signal's cubeb module on desktop, and only "no Oboe" is recorded (D12). Signal Desktop: "Add new Audio Device Module option – Implement ADM using cubeb" (signalapp/ringrtc v2.48.1, 24 Sep 2024, CHANGELOG.md:906-913); production behind remote config from 3 Apr 2025 (Signal-Desktop `811a4c98da`); "Always use ringrtc ADM" (v2.54.0, 24 Jun 2025, CHANGELOG.md:649-659); no commit gives a reason, and an engineer wrote of a "completely new audio backend for calls, which has resolved quite a few unrelated audio issues, but seems to have created a couple more" (Signal-Desktop #7335). Chromium excludes WebRTC's modules (`rtc_include_internal_audio_device = !build_with_chromium`, webrtc.gni:283, 287 at branch-heads/8078) and uses its own `WebRtcAudioDeviceImpl`. Firefox opens devices through cubeb (dom/media/GraphDriver.cpp:534) with WebRTC's AEC3 (MediaEngineWebRTCAudio.cpp:1309-1319). Telegram Desktop uses its own OpenAL module (desktop-app/lib_webrtc, webrtc_create_adm.cpp:24-34). |
| Q7, echo | WebRTC enables echo cancellation by default (media/engine/webrtc_voice_engine.cc:133-146) and uses a module's built-in canceller instead when it reports one (:676-693). (a) on Linux and macOS reports none (audio_device_generic.cc:17-19), so AEC3 runs. (a) on Windows: webrtc-java creates the module with `kPlatformDefaultAudio` (JNI_PeerConnectionFactory.cpp:139 at `045b78d89b`), that is `AudioDeviceWindowsCore` (audio_device_impl.cc:183-190), which creates Windows' Voice Capture DSP (win/audio_device_core_win.cc:464-477), reports it (:2593-2595) and records through it in mono at 16 kHz (:2044-2062, 2131-2133); read from code, not run. (b): RingRTC's module reports no built-in canceller (simplex-chat/webrtc-signal, audio_device.h:161-164), so AEC3 runs at 48 kHz; macOS voice processing is off in the fork (simplex-chat/ringrtc, audio_device_module.rs:671, 1335). |
| Q7, devices | (a): device ids are empty on Linux and macOS (audio_device_pulse_linux.cc:716-718; audio_device_mac.cc:771-772), and webrtc-java then uses the default device for any request (JNI_AudioDeviceModuleBase.cpp:50-68); macOS gets numeric ids from webrtc-java's patch (patch_for_mac_deviceId.patch:15-18), while Apple documents only the device UID as persistent (AudioHardwareBase.h:623-629); Windows ids are filled (audio_device_core_win.cc:1532-1549). A switch is refused while audio is set up (audio_device_pulse_linux.cc:677-679; audio_device_mac.cc:732-734; audio_device_core_win.cc:1386-1388); on macOS the module stops when the device in use dies (:1868-1914), and on Windows the render thread ends on an error (:2838-2842). (b): real ids on all systems (cubeb_wasapi.cpp:3393-3394; cubeb-coreaudio-rs mod.rs:1934-1939; cubeb-pulse-rs context.rs:407-420); a stream with no chosen device follows the system default (cubeb_wasapi.cpp:2912-2927; cubeb-coreaudio-rs mod.rs:4700-4766), and the fork falls back to the default when the chosen device is missing (simplex-chat/ringrtc, audio_device_module.rs:398-400, 1348). |
| Q7, Linux | Neither option talks to PipeWire natively; both reach it through pipewire-pulse. (a) loads libpulse at runtime (audio_device_pulse_linux.cc:1560-1566); WebRTC's default on Linux is PulseAudio without a fallback, so an ALSA-only system needs the engine to create the ALSA module (audio_device_impl.cc:218-226). (b) needs the PulseAudio API: cubeb's ALSA backend offers only "default" and no device events (cubeb_alsa.c:1474-1498, 1537), and RingRTC's module then fails to start (Signal-Desktop #7937: "Anything that presents the pulse API should work, e.g. pipewire-pulse"); the fork links libpulse.so.0 at load. Bluetooth: neither sets `media.role`; PipeWire's WirePlumber switches a headset to its microphone profile for any capture stream (autoswitch-bluetooth-profile.lua:14-18), PulseAudio only for `media.role=phone` (module-bluetooth-policy.c:38-39). |
| Q7, cost | (b): Rust 1.97.1 (the fork's rust-toolchain.toml:2), cmake and libpulse-dev; the native library is larger by 2.57 MB on Linux x64, 2.55 MB on macOS arm64 and 1.08 MB on Windows x64 (webrtc-java 0.19.0 against the fork's 0.19.0-simplex.3, measured); RingRTC and its bridge are AGPL-3.0-only, as SimpleX Chat is AGPL-3.0, and cubeb is ISC; today four forks with commits and files copied from RingRTC, which become pinned submodules with patch files (D34). The fork of `sh/desktop-native-calls` builds Google WebRTC branch-heads/7977 (simplex-chat/webrtc-java, webrtc-jni/pom.xml:15 at `0a002215`), and only RingRTC's audio module files are compiled, with one file of Signal's WebRTC fork (cubeb-adm/CMakeLists.txt:10-11); the module implements WebRTC 8078's `AudioDeviceModule` interface (api/audio/audio_device.h:70-161). (a): webrtc-java's four audio patches and a new Linux id patch. Issues Signal had after the switch: silent 5.1 speakers (#7379, fixed), keyboard noise on Windows (#7335, open), hiss (#7719, fixed). |
| Q7, libpulse | (b) as the fork builds it: its Linux library lists `libpulse.so.0` as a dependency (DT_NEEDED, measured), as cubeb's PulseAudio bindings link libpulse unless built with dlopen (cubeb-pulse-rs, pulse-ffi/src/ffi_funcs.rs:12-17); Firefox builds them with `pulse-dlopen` (toolkit/library/rust/shared/Cargo.toml:28); Signal's Linux package depends on libpulse0 (Signal-Desktop package.json:559). In one WebRTC library for calls and the device link, a load-time dependency would stop both on a system without libpulse; loaded when a call starts, only call audio is missing there. |
