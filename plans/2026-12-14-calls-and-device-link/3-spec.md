# Calls and the device link: specification

Part 3 of the plan, for the agents who implement the work and for code reviewers. It follows part 1
([1-people.md](1-people.md)) and the decisions ([2-decisions.md](2-decisions.md)). It includes the proposal of the
open question Q22 in [questions.md](questions.md), calls on the phone during a session, pending ep's answer: each place
it changes is marked "(Q22, pending)". questions.md also holds the dependencies T1 and T2 of section 8.

Citations:

| Prefix | Source |
|---|---|
| `chat:` | simplex-chat `src/Simplex/Chat/` at master `e574221e16` |
| `mq:` | simplexmq `src/Simplex/` at `475c496eae`, the commit that cabal.project:27 pins |
| `kt:` | simplex-chat `apps/multiplatform/common/src/` at `e574221e16` |
| `ios:` | simplex-chat `apps/ios/` at `e574221e16` |
| `w:` | Google WebRTC `branch-heads/8127` (M158) at `fb1c41a93d92`, the version of every app (D55; 6.1) |
| `wj:` | devopvoid/webrtc-java at `045b78d89b`, from the repository root |
| `sw:` | simplex-chat/WebRTC at `7771ab09`, the commit the iOS app pins (ios:SimpleX.xcodeproj/project.pbxproj:2907-2914) |

## 1. Types

### 1.1 Core: calls

`CallCapabilities` (chat:Call.hs:197-200) gains one field. An absent field is read as `False`, as `BoolDef` does
(chat:Types.hs:2318-2323), so earlier apps' messages parse unchanged.

```haskell
data CallCapabilities = CallCapabilities
  { encryption :: Bool,
    h264 :: BoolDef
  }
```

`h264` is `True` when the sending app's call engine sends and receives H.264 in the frame format of 4.1: the Android
and iOS apps of this work. The desktop app sends `False` (D11).

Each call records the device that took it (Q22, pending). `Call` (chat:Call.hs:37-45) gains one field, `Nothing` for
an invitation not yet answered and for a call read from the database (chat:Store/Profiles.hs:1118):

```haskell
data CallDevice = CDLocal | CDRemoteCtrl

data Call = Call
  { ...,
    callDevice :: Maybe CallDevice
  }
```

`ChatController` (chat:Controller.hs:307) gains `commandSource :: CommandSource` (chat:Controller.hs:745-748),
`CSLocal` in `newChatController` (src/Simplex/Chat.hs:221), and set for each command in `execChatCommand` (3.2).

A new event is sent to the device that did not take a call that rang on both, when the other device answered or
rejected it (D52; Q22, pending):

```haskell
  | CEvtCallHandledElsewhere {user :: User, contact :: Contact}
```

### 1.2 Core: the device link

A linked device is an entity of its own, in its own table (5), whose agent connection is referenced directly, without
a chat user and without a `connections` row (D17, D28). Its messages are encoded by `encodeChatMessage` with
`maxEncodedMsgLengthPQ` (chat:Protocol.hs:1011-1012, 1056-1064) and sent with the agent's `sendMessage`
(mq:Messaging/Agent.hs:629) with `MsgFlags {notification = hasNotification tag}`, without chat items and without the
`messages` and `msg_deliveries` rows.

```haskell
data DeviceRole = DRMobile | DRDesktop

data LinkStatus = LSInvited | LSJoined | LSLinked

data LinkedDevice = LinkedDevice
  { linkedDeviceId :: LinkedDeviceId,
    deviceRole :: DeviceRole,
    linkStatus :: LinkStatus,
    agentConnId :: AgentConnId,
    pairing :: Maybe DevicePairing,
    peerChatVRange :: VersionRangeChat,
    localName :: Maybe Text,
    connectWithoutAsking :: Bool
  }

data DevicePairing = DPMobile RemoteHostId | DPDesktop RemoteCtrlId

data DevicePath = DPLocal | DPDirect | DPRelay

data RtcEndReason = RERDisconnected | RERDeclined | RERSwitched | RERExpired | RERFailed

data DeviceSession
  = DSPairing {callId :: CallId, pc :: PeerConnId}
  | DSRequested {callId :: CallId, sentAt :: UTCTime}
  | DSRequestReceived {callId :: CallId, request :: DeviceRequest, expiresAt :: UTCTime}
  | DSOffered {callId :: CallId, pc :: PeerConnId}
  | DSConnecting {callId :: CallId, pc :: PeerConnId, dc :: DataChannel}
  | DSConnected {callId :: CallId, pc :: PeerConnId, dc :: DataChannel, path :: DevicePath}
  | DSReconnecting {callId :: CallId, pc :: PeerConnId, dc :: DataChannel, since :: UTCTime}

data DeviceRequest = DRInvitation | DROffer WebRTCSession

data DeviceShortLinkData = DeviceShortLinkData
  { deviceName :: Text,
    appVersionRange :: AppVersionRange,
    sessionId :: CallId,
    offer :: WebRTCSession,
    rcInvitation :: RCSignedInvitation
  }

data DeviceLinkPlan
  = DLPNew {deviceName :: Text}
  | DLPKnown {linkedDevice :: LinkedDevice}
  | DLPUpgrade {remoteCtrl :: RemoteCtrlInfo}
  | DLPIncompatible {appVersionRange :: AppVersionRange}

data DeviceSettings = DeviceSettings {localName :: Maybe Text, connectWithoutAsking :: Bool}
```

Notes on these types:

| Item | Design | Reason |
|---|---|---|
| `connectWithoutAsking` | stored on both devices: on the phone for sessions that its desktop starts, shown as "Connect without asking" (D27); on the desktop for sessions that its phone starts, shown as "Connect without confirmation" (D46). The core passes it in the request event, and the app accepts at once when it is on (2.2) | D26, D46, D49 |
| `DSRequestReceived` | holds the request: an invitation on the phone, or the phone's offer on the desktop | D46 |
| `ChatLockEntity` | `CLDevice Int64` (chat:Store/Shared.hs:71-81), with its case in `DebugLocks` (chat:Library/Commands.hs:3846-3855) | the exhaustive match |
| `ConnectionPlan` | `CPDeviceLink DeviceLinkPlan` (chat:Controller.hs:1180-1185) | the plan of a `/d` link (D47) |
| `NtfConn` | an alternative for a device connection (chat:Controller.hs:1409-1418), as `connEntity` requires a chat user | the hidden agent user (D28) |
| `ChatErrorType` | `CEDeviceLinkUnavailable`, returned by device commands while the WebRTC library is not loaded | the library is loaded at the first call or session |

### 1.3 simplexmq

```haskell
data InvitationConnType = ICTContact | ICTDevice

CSLInvitation :: ShortLinkScheme -> InvitationConnType -> SMPServer -> SMP.LinkId -> LinkKey -> ConnShortLink 'CMInvitation

data RCTransport
  = RCTLan {addrPrefs :: Maybe RCCtrlAddress, port :: Maybe Word16, multicast :: Bool}
  | RCTStream {backend :: IO TLS.Backend}
```

`CSLInvitation` is today `ShortLinkScheme -> SMPServer -> SMP.LinkId -> LinkKey -> ConnShortLink 'CMInvitation`
(mq:Messaging/Agent/Protocol.hs:1620-1622); its positional uses change with it (4.3). `RCInvitation`'s `host` and
`port` become `address :: Maybe (TransportHost, Word16)` (mq:RemoteControl/Invitation.hs:32-96).

### 1.4 Apps and call engines

The call screens keep `WCallCommand` and `WCallResponse`
(kt:commonMain/kotlin/chat/simplex/common/views/call/WebRTC.kt:89-117; ios:Shared/Views/Call/WebRTC.swift:119-126,
235-246), with these changes:

| Type | Change |
|---|---|
| `CallCapabilities` (WebRTC.kt:144; ios:SimpleXChat/CallTypes.swift:104-110) | `h264: Boolean = false` |
| `WCallCommand.Start`, `WCallCommand.Offer` (WebRTC.kt:93-94; WebRTC.swift:121-122, 162-175, 200-213) | `capabilities: CallCapabilities?`, the peer's, from the invitation or the offer; `proxy: CallProxy?` (D45) |
| `WCallCommand.Permission`, `Description`, `Layout` (WebRTC.kt:92, 99-100) | removed with the web page |
| `CallProxy` (new) | `host`, `port`, `username?`, `password?`: the app's SOCKS proxy with its credentials; with isolation by credentials, the app's default (mq:Messaging/Transport/Client.hs:245-249), a random username per call |

The Kotlin engine of Android and desktop (D8) is one class in common code over this interface, implemented once over
WebRTC's Android SDK and once over webrtc-java:

```kotlin
interface RtcPlatform {
  fun createPeerConnection(config: RtcConfig, observer: RtcObserver): RtcPeerConnection
  fun audioTrack(): RtcTrack
  fun cameraTrack(camera: VideoCamera): RtcTrack
  fun screenTrack(source: ScreenSource): RtcTrack
  fun attachCryptor(pc: RtcPeerConnection, key: String, h264: Boolean)
}
```

`RtcConfig` holds the ICE servers, the relay policy, the codec preferences of 4.1 and the proxy. `RtcPeerConnection`,
`RtcTrack` and `RtcObserver` wrap the SDK's objects with the methods the engine calls: offer, answer, set remote, add
candidates, transceivers by mid, statistics, close.

### 1.5 The WebRTC library's C interface

Our code in simplex-chat/WebRTC (6.1) and the core are joined at runtime, so the library links without libsimplex,
and `app-lib` stays as it is (part 1, Packaging):

```c
typedef uint64_t sxrtc_id;

typedef enum {
  SXRTC_LOCAL_SDP = 1,
  SXRTC_LOCAL_CANDIDATE = 2,
  SXRTC_ICE_STATE = 3,
  SXRTC_SELECTED_PAIR = 4,
  SXRTC_DC_OPEN = 5,
  SXRTC_DC_MESSAGE = 6,
  SXRTC_CLOSED = 7
} sxrtc_event_type;

typedef struct {
  uint32_t type;
  sxrtc_id pc;
  int64_t value;
  uint8_t *data;
  size_t len;
} sxrtc_event;

typedef struct {
  uint32_t abi_version;
  sxrtc_id (*pc_create)(const char *config_json);
  int (*pc_create_offer)(sxrtc_id pc, int ice_restart);
  int (*pc_create_answer)(sxrtc_id pc);
  int (*pc_set_remote)(sxrtc_id pc, const char *sdp_json);
  int (*pc_add_candidates)(sxrtc_id pc, const char *candidates_json);
  int (*dc_send)(sxrtc_id pc, const uint8_t *buf, size_t len);
  void (*pc_close)(sxrtc_id pc);
  void (*events_arm)(void (*wake)(int, void *), void *stable_ptr);
  size_t (*events_poll)(sxrtc_event *out, size_t max);
  void (*free)(void *p);
} sxrtc_api;

typedef struct {
  void *ctl;
  char *(*encrypt_media)(void *ctl, char *key, char *frame, int len);
  char *(*decrypt_media)(char *key, char *frame, int len);
  void (*free)(void *p);
  void (*set_webrtc_api)(const sxrtc_api *api);
} sx_core_api;

int sx_webrtc_init(const sx_core_api *core);
```

`sxrtc_api` is the table that the core drives a session's peer connection with:

| Function | Contract |
|---|---|
| `pc_create` | a peer connection with one data channel, from the JSON configuration `{iceServers, iceTransportPolicy, hostCandidates, udp, proxy}` of 4.7; 0 on error |
| `pc_create_offer`, `pc_create_answer` | the local SDP comes as an event; `ice_restart` makes an ICE restart offer |
| `pc_set_remote`, `pc_add_candidates` | JSON of the remote SDP and of a candidate list, as `WebRTCSession` holds them (4.2); 0 on success |
| `dc_send` | one message on the data channel; returns when at most 1 MiB is buffered; 0 on success; a `safe` import in the core |
| `pc_close` | closes the data channel and the peer connection; `SXRTC_CLOSED` follows |
| `events_arm`, `events_poll` | WebRTC's threads only append events to the library's queue and call `wake`, which the core sets to `hs_try_putmvar`, `void hs_try_putmvar(int capability, HsStablePtr sp)` in GHC's HsFFI.h (rts/include/HsFFI.h:140 of GHC 9.6.3), with its `StablePtr`; one Haskell thread drains the queue with `events_poll`; WebRTC's threads never call Haskell |
| `free` | frees the `data` of an event |

| Event | `value` | `data` |
|---|---|---|
| `SXRTC_LOCAL_SDP` | 0 | JSON of the offer or answer |
| `SXRTC_LOCAL_CANDIDATE` | 0 | JSON of a candidate |
| `SXRTC_ICE_STATE` | the ICE connection state as WebRTC's `IceConnectionState` numbers it, 0 new to 6 closed (w:api/peer_connection_interface.h:229-238) | none |
| `SXRTC_SELECTED_PAIR` | the path: 1 local, 2 direct, 3 relay | none |
| `SXRTC_DC_OPEN` | 0 | none |
| `SXRTC_DC_MESSAGE` | 0 | the received message |
| `SXRTC_CLOSED` | 0 | none |

The path of a selected pair: a pair with a relay candidate is relay; a pair of host or peer-reflexive candidates with
private addresses, whose local candidate's network is Ethernet or Wi-Fi (WebRTC's `ADAPTER_TYPE_ETHERNET` and
`ADAPTER_TYPE_WIFI`, w:rtc_base/network_constants.h:60-73), is local; any other pair is direct, a VPN or cellular
network included. Each device sets its own label from its local candidate.

- `sx_webrtc_init` keeps the core's functions for the frame cryptor and passes the library's `sxrtc_api` to the core
  with `set_webrtc_api`, which keeps it in an `IORef`; while it is unset, device commands return
  `CEDeviceLinkUnavailable`, as in the notification and share extensions, the terminal app and the tests without the
  loopback of section 7.
- Android and desktop: `WebRTCNative.init(ctrl)`, a JNI function of the library, fills `sx_core_api` with the controller
  and with the functions of libsimplex, which `app-lib` has loaded (android/CMakeLists.txt:48-73;
  desktop/CMakeLists.txt:56-76, under kt:commonMain/cpp), found by name with `dlopen(..., RTLD_NOLOAD)` and `dlsym`,
  or `GetModuleHandle` and `GetProcAddress` on Windows.
- iOS: the app fills `sx_core_api` in Swift, as libsimplex and the framework are both linked into it.
- libsimplex exports two new functions: `chat_set_webrtc_api` and `chat_free`, so that the strings that
  `chat_encrypt_media` returns (chat:Mobile/WebRTC.hs:37-44) are freed by the core's C runtime, which differs from the
  library's on Windows. Exports: chat:Mobile.hs:118-180, libsimplex.dll.def:3-35, flake.nix:469-498,
  ios:SimpleXChat/SimpleX.h.

## 2. State machines

### 2.1 A call, with its session

The core's `CallState` (chat:Call.hs:114-144) is unchanged. The engine's connection states are those of master
(packages/simplex-chat-webrtc/src/call.ts:312-314, 500-636; ios:Shared/Views/Call/WebRTCClient.swift:20-21, 311-346):

| From | Event | To |
|---|---|---|
| none | offer or answer set | Connecting |
| Connecting | connection failed, at once or when 30 s pass | Ended |
| Connecting | ICE connected | Connected |
| Connected | ICE disconnected or failed, the contact's chat version 22 or later (`callReconnectSupported`, kt:commonMain/kotlin/chat/simplex/common/model/ChatModel.kt:2074) | Reconnecting |
| Connected | ICE disconnected or failed, an earlier contact | Ended |
| Reconnecting | ICE restart succeeded | Connected |
| Reconnecting | 30 s | Ended |
| Connected, Reconnecting | end, either party | Ended |
| Connected, Reconnecting | its session ends, a desktop call of the phone's profile (D53) | Ended |

The messages of a desktop call of the phone's profile are sent through the session
(kt:desktopMain/kotlin/chat/simplex/common/views/call/CallView.desktop.kt:40-59, 78). While the session reconnects, the
call's audio and video continue; a failed send of its ICE restart is retried until the session returns or the call's
30 s pass.

The phone's core, when a session ends:

```
on session end (any reason) on the phone:
  for each call in currentCalls:
    if callDevice is Just CDRemoteCtrl: send x.call.end; delete from currentCalls; toView CEvtCallEnded
    else: keep        -- an invitation the phone may still answer, or a call taken on the phone (Q22, pending)
```

`cancelActiveRemoteCtrl` (chat:Remote.hs:677-691) gains this step. Today a session's end leaves `currentCalls` as it
is: the map (chat:Controller.hs:327) is read only by chat:Library/Commands.hs:384, 1587, 1663, 4407 and
chat:Library/Subscriber.hs:3157, 3235. The desktop's calls are those whose `callDevice` is `CDRemoteCtrl` (1.1, 3.2;
Q22, pending). The desktop ends what it holds of that phone when the session ends (D53): the handler of
`RemoteHostStopped` (kt:commonMain/kotlin/chat/simplex/common/model/SimpleXAPI.kt:3588-3625) ends an active call
whose `remoteHostId` is the stopped host, with the alert of strip 1-17, and removes that host's ringing invitations
(`callInvitations`, `activeCallInvitation`) with their notification, as the handler of `CallEnded` does for one
invitation (kt:commonMain/kotlin/chat/simplex/common/model/SimpleXAPI.kt:3539-3543).

### 2.2 A device session

Per linked device, in `deviceSessions :: TMap LinkedDeviceId (SessionSeq, DeviceSession)`, beside
`remoteHostSessions` and `remoteCtrlSession` (chat:Controller.hs:331-333):

| From | Event | To | Side |
|---|---|---|---|
| none | `/d` link created | DSPairing | desktop |
| none | Connect | DSRequested | desktop |
| none | `x.rtc.inv` valid | DSRequestReceived DRInvitation | phone |
| none | Connect | DSOffered | phone |
| none | `x.rtc.offer` valid | DSRequestReceived (DROffer offer) | desktop |
| DSRequestReceived | accept: a tap (D26), a tap on the notification (D48), or the app's own accept when the setting is on (D26, D46, D49) | DSOffered on the phone; DSConnecting on the desktop | both |
| DSRequested | `x.rtc.offer` | DSConnecting | desktop |
| DSOffered | `x.rtc.answer` | DSConnecting | phone |
| DSPairing | CONF with `x.rtc.answer` | DSConnecting | desktop |
| DSConnecting | data channel open, remote control connected | DSConnected | both |
| DSConnected | selected pair changed | DSConnected with the new path | both |
| DSConnected | ICE disconnected or failed | DSReconnecting | both |
| DSReconnecting | selected pair | DSConnected | both |
| DSReconnecting | 2 minutes | none, `x.rtc.end failed` | both |
| DSRequestReceived | Not now, decline | none, `x.rtc.end declined` | both |
| DSRequested, DSRequestReceived, DSOffered | 2 minutes | none, `x.rtc.end expired` | both |
| DSConnected | a chat opened on the phone (D52; Q22, pending) | none, `x.rtc.end disconnected` | phone |
| any | Disconnect, `x.rtc.end`, unlink, another desktop | none | both |

```
on deviceConnect d:
  desktop: send x.rtc.inv; DSRequested; timer 2 min -> end expired
  phone:   pc <- pcCreate cfg; offer <- createOffer pc; send x.rtc.offer; DSOffered; timer 2 min -> end expired

on x.rtc.inv d callId sentAt meta:                       -- phone
  unless valid(sentAt, brokerTs meta) -> drop
  if state of d is DSOffered: drop                       -- both pressed Connect: the phone's offer wins
  if another request is shown: queue it; drop it when it expires before it is shown
  else DSRequestReceived DRInvitation
       event CEvtDeviceSessionRequest {device, callId, expiresAt, connectWithoutAsking, busyWith, callWith}
  busyWith: the connected desktop, if any
  callWith: the contact of a call that runs now on the connected desktop (R20)

on APIAcceptDeviceSession d callId while busyWith or callWith:   -- phone, never without a tap
  the app's sheet says that the call ends, when callWith is set (R20, D53)
  connected to a: send x.rtc.end switched to a; end the session with a, which ends a's call (2.1)
  then as accept for d          -- a call on the phone goes on (Q22, pending)
on APIRejectDeviceSession d:
  send x.rtc.end declined to d; none

on x.rtc.offer d callId offer meta:                      -- desktop
  unless valid(brokerTs meta) -> drop
  if state is DSRequested: answerOffer d offer, under the offer's callId
  else DSRequestReceived (DROffer offer); event CEvtDeviceSessionRequest {device, callId, expiresAt, connectWithoutAsking}

on APIAcceptDeviceSession d callId:
  phone:   as deviceConnect, with callId; accepted also without DSRequestReceived, when the request came through the
           notification extension (6.5) and expiresAt has not passed
  desktop: answerOffer d offer

answerOffer d offer:                                     -- desktop
  pc <- pcCreate cfg; setRemote pc offer; answer <- createAnswer pc
  inv <- rcConnectHost pairing (RCTStream (waitOpen dc))
  send x.rtc.answer callId answer inv; DSConnecting

on x.rtc.answer d callId answer inv:                     -- phone
  setRemote pc answer; on dataChannelOpen dc:
    rcConnectCtrl inv pairing (RCTStream (pure (backend dc)))
    link_status = linked: the core confirms the session code
    otherwise, the first link: the user compares the codes, and the app sends VerifyRemoteCtrlSession (4.5)

on dataChannelOpen and remote control connected: DSConnected path
on iceState failed or disconnected: DSReconnecting; the phone sends an ICE restart in x.rtc.extra
on timeout, x.rtc.end, Disconnect: close pc; cancel the remote control session; none
```

The app accepts at once, without showing the request, when `connectWithoutAsking` is on and `busyWith` and `callWith`
are absent: on
the desktop always (D46), on the phone while the app is open (D26, D49). It first loads the WebRTC library (4.6). The
phone has one session at a time, as today (chat:Remote.hs:452-461). During a call on the phone, the request's sheet
shows over the call screen, and the call goes on when the session starts: its `callDevice` is `CDLocal` (Q22,
pending). A repeated `MSG` (`MsgMeta.redelivered`, mq:Messaging/Agent/Protocol.hs:843) of an `x.rtc.*` message is
acknowledged and dropped when its `callId` belongs to a state the session has left.

### 2.3 The desktop call view

| From | Event | To |
|---|---|---|
| none | call started or accepted | Full: the call fills the window |
| Full | Back | Chats with the bar and the tile |
| Chats with the bar and the tile | bar or tile clicked | Full |
| Full, Chats with the bar and the tile | eject | Window: the call in a window of its own; the bar on the chats |
| Window | bring back, or the window closed | Full |
| any | call ended, or its session ended (D53) | none |

The tile is dragged to any corner and resized (D50), and keeps its corner and size until the app restarts. The window
of its own is a second Compose `Window`; closing it brings the call back and never ends it (R6).

## 3. Flows

### 3.1 A call and its codec

```mermaid
sequenceDiagram
  participant A as Caller's app
  participant CA as Caller's core
  participant CB as Callee's core
  participant B as Callee's app
  A->>CA: /_call invite, capabilities {encryption, h264}
  CA->>CB: x.call.inv
  CB-->>B: callInvitation with the caller's capabilities
  B->>B: start: preferences H.264, VP8 if both set h264, else VP8
  B->>CB: /_call offer, capabilities {encryption, h264}
  CB->>CA: x.call.offer
  CA-->>A: callOffer with the callee's capabilities
  A->>A: offer: the same rule on the same two values; answer
  A->>CA: /_call answer
  CA->>CB: x.call.answer
```

The preferences are set on the camera and screen transceivers before the offer and before the answer; every later
offer, an ICE restart included, is made from them (w:pc/sdp_offer_answer.cc:1017-1029).

### 3.2 A call during a session

```mermaid
sequenceDiagram
  participant C as Contact
  participant PC as Phone's core
  participant P as Phone's app
  participant D as Desktop
  C->>PC: x.call.inv
  PC-->>D: CEvtCallInvitation (remote queue)
  PC-->>P: CEvtCallInvitation (local queue, D52)
  alt answered on the desktop
    D->>PC: /_call offer (through the session): callDevice CDRemoteCtrl
    PC-->>P: CEvtCallHandledElsewhere
    P->>P: stop ringing
    PC->>C: x.call.offer
    C->>PC: x.call.answer, x.call.extra, x.call.end
    PC-->>D: CEvtCallAnswer, CEvtCallExtraInfo, CEvtCallEnded (remote queue only)
  else answered on the phone (Q22, pending)
    P->>PC: /_call offer (local): callDevice CDLocal
    PC-->>D: CEvtCallHandledElsewhere
    D->>D: stop ringing
    PC->>C: x.call.offer
    C->>PC: x.call.answer, x.call.extra, x.call.end
    PC-->>P: CEvtCallAnswer, CEvtCallExtraInfo, CEvtCallEnded (local queue only)
  end
```

Answered on the phone, on the app's call screen, from a call notification or on the iPhone's system call screen
(CallKit, ios:Shared/Views/Call/CallController.swift:66), the call runs on the phone and the session stays; a call the
phone starts runs on the phone too (Q22, pending). A notification of the phone's profiles opened on the phone ends the
session at once (R24).

The device that took a call (Q22, pending):

```
on execChatCommand src cmd:                              -- chat:Library/Commands.hs:434-451
  run cmd with commandSource = src                       -- local, so that each command has its own
on APISendCallInvitation, APISendCallOffer:              -- chat:Library/Commands.hs:1581-1603, 1619-1631
  callDevice = Just (CDRemoteCtrl if commandSource is CSRemoteCtrl, else CDLocal)
on APISendCallOffer, APIRejectCall during a session:     -- chat:Library/Commands.hs:1607-1631
  CEvtCallHandledElsewhere to the other device's queue

toCallView callDevice event:                             -- beside toView_, chat:Controller.hs:1826-1837
  no session:         local queue, as toView_
  Nothing:            both queues                        -- ringing on both
  Just CDLocal:       local queue
  Just CDRemoteCtrl:  remote queue
```

`CSLocal` comes from the phone's app (chat:Mobile.hs:398), `CSRemoteCtrl` from the desktop's commands through the
session (chat:Library/Commands.hs:3818). Today `execLocal` drops the source before `processChatCommand`
(chat:Library/Commands.hs:446-456), which has no source (473). It is set with the reader's `local`: a parameter of
`processChatCommand` would change the 95 lines of chat:Library/Commands.hs that name it, and setting the device after
a command returns would leave a moment in which the contact's reply goes to both devices.

`toCallView` sends the call events that chat:Library/Subscriber.hs emits: `CEvtCallInvitation` (3164) with `Nothing`,
`CEvtCallOffer` (3183), `CEvtCallAnswer` (3201), `CEvtCallExtraInfo` (3215, 3220) and `CEvtCallEnded` (3230) with the
call's `callDevice`.

A second call rings on both devices. Each device holds one call, as today: the Android and desktop app ends its call
before it accepts another (kt:commonMain/…/views/call/CallManager.kt:27-43), and the iOS app, whose CallKit holds one
call (ios:Shared/Views/Call/CallController.swift:29-30), replaces its call with the one it answers
(ios:Shared/Views/Call/CallManager.swift:55-58). A second call answered on the other device runs beside the first. The
core holds one call per contact, as today (chat:Controller.hs:327): a new invitation from the same contact replaces
that contact's call on either device (chat:Library/Subscriber.hs:3157-3163).

### 3.3 The session ends during a desktop call

```mermaid
sequenceDiagram
  participant D as Desktop
  participant PC as Phone's core
  participant C as Contact
  Note over D,PC: session lost; reconnecting up to 2 minutes; the call's audio and video go on
  alt session restored
    D->>PC: retried ICE restart, if any
  else session ended
    PC->>C: x.call.end
    D->>D: call ended, alert
  end
```

### 3.4 Pairing, and a session that the phone starts

```mermaid
sequenceDiagram
  actor U as User
  participant D as Desktop
  participant S as SMP server
  participant P as Phone
  U->>D: Link a mobile
  D->>S: one-time queue, link data: name, offer, remote control invitation
  D-->>U: /d QR code, valid 10 minutes
  U->>P: Use from desktop, Link a desktop, scan
  P->>S: LKEY, link data
  P->>S: join; the confirmation contains x.rtc.answer
  S->>D: CONF
  D->>S: allow, x.ok
  P-->>D: ICE, data channel; remote control over it
  U->>P: Confirm the code
  Note over U,P: later, at the phone
  U->>P: Connect
  P->>D: x.rtc.offer
  alt Connect without confirmation on
    D->>D: the app accepts at once
  else off (default, D46)
    D-->>U: "My phone wants to connect"
    U->>D: Connect
  end
  D->>P: x.rtc.answer with the remote control invitation
```

A session that the desktop starts, reconnection, several desktops and a phone that does not answer follow the state
machine of 2.2; their screens and texts are in part 1, section 4: strips 1-07, 1-09, 1-13 and 1-14.

### 3.5 Upgrade of an old local-network link

```mermaid
sequenceDiagram
  actor U as User
  participant D as Desktop
  participant S as SMP server
  participant P as Phone
  U->>D: Upgrade link, on an old link's row
  D->>D: APICreateDeviceLink (Just remoteHostId)
  D->>S: one-time queue; link data with a remote control invitation of the existing pairing
  U->>P: Upgrade link, scan
  P->>S: LKEY, link data
  P->>P: plan DLPUpgrade
  U->>P: Upgrade
  P->>S: join; the confirmation contains x.rtc.answer
  S->>D: CONF
  D->>S: allow, x.ok
  P-->>D: ICE, data channel; remote control over it; the code confirmed
```

- The plan is `DLPUpgrade` when the invitation's `ca` equals `ctrl_fingerprint` of a stored desktop that has no
  `linked_devices` row, the lookup that the phone makes today (chat:Remote.hs:467).
- Both new `linked_devices` rows reference the existing `remote_hosts` and `remote_controllers` rows, so the phone's
  files on the desktop are kept. Screens and texts: part 1, strip 1-11.

### 3.6 Unlink

```mermaid
sequenceDiagram
  actor U as User
  participant A as Unlinking device
  participant B as Other device
  U->>A: Unlink, confirmed
  A->>B: x.rtc.end disconnected, during a session
  A->>B: x.direct.del
  A->>A: deletes the linked_devices row; deletes the agent connection after the delivery of x.direct.del
  B->>B: on receipt: ends the session, deletes the connection and the row
  B-->>B: CEvtDeviceUnlinked
```

- The agent connection is deleted with `deleteAgentConnectionsAsync' [connId] True`, whose `waitDelivery` keeps it
  until the queued `x.direct.del` is delivered, as a contact's deletion does (chat:Library/Commands.hs:1427-1431;
  chat:Library/Internal.hs:3243-3246; mq:Messaging/Agent.hs:1029-1041). A device that is offline receives
  `x.direct.del` when it connects.
- The hidden agent user of the last link is deleted after its connection's deletion completes, which the agent reports
  with `DEL_CONNS` (mq:Messaging/Agent.hs:3050, 3074; chat:Library/Subscriber.hs:140-141), as deleting the user would
  delete the connection with its undelivered message (4.5).
- The desktop also deletes the `remote_hosts` row and the phone's files, as today (chat:Remote.hs:335-344); the phone
  deletes the `remote_controllers` row (chat:Remote.hs:710-714). Unlinking is allowed during a session, which today is
  refused (chat:Remote.hs:716-718). Screens and texts: part 1, strip 1-12.

## 4. Protocol and API

### 4.1 Calls: capability and the H.264 frame format

Both engines apply this rule to the same two values:

| Both apps set `h264` | Video codec preferences |
|---|---|
| yes | H.264 (packetization mode 1), VP8, RTX, RED, ULPFEC |
| no | VP8, RTX, RED, ULPFEC |

The encoder and decoder factories list VP8 and H.264 on the phones and VP8 on desktop. The Android hardware factory
lists VP9, AV1 and H.265 as well (w:sdk/android/api/org/webrtc/HardwareVideoEncoderFactory.java:134-138); they are left
out. A phone without a hardware H.264 encoder leaves H.264 out of its SDP (w:pc/codec_vendor.cc:1622-1656, 1709-1726),
so its calls use VP8.

A video frame that starts with `00 00 01 h` or `00 00 00 01 h`, where h < 0x80, is H.264; any other video frame is VP8
in today's format; audio is unchanged (R1). A VP8 frame is never read as H.264: byte 0 of a VP8 delta frame is odd,
and bytes 3-5 of a key frame are `9d 01 2a` (RFC 6386, 9.1). The type is read per frame, as the send codec can change
during a call (w:media/engine/webrtc_video_engine.cc:1271-1293).

| Step | Rule |
|---|---|
| NAL units | found as WebRTC finds them (w:common_video/h264/h264_common.cc:25-69) |
| Unencrypted bytes of a NAL unit of type t | t = 7 (SPS) or 8 (PPS): the whole unit; t = 1-5 (slices): the NAL header and the next 8 bytes; other t: the NAL header |
| Encrypted parts | the other bytes of each NAL unit |
| Message | the encrypted parts, in frame order, encrypted as one message by `chat_encrypt_media` with the call's key; each part replaced in place by its ciphertext; the 16-byte tag and the 12-byte IV appended |
| Check | the NAL units found in the result equal those of the plaintext; otherwise the frame is encrypted again with a new IV, and after 8 attempts it is not sent |
| Decryption | the parts found by the same rule in the frame without its last 28 bytes; a frame that fails is dropped |
| Calls without `h264` on both sides | an H.264 frame is not sent, so an earlier app never receives one |

Grounds:

- WebRTC's H.264 depacketizer parses SPS and PPS and drops a packet whose SPS, PPS ids or slice header do not parse
  (w:modules/rtp_rtcp/source/video_rtp_depacketizer_h264.cc:113-212); the 8 slice bytes hold `first_mb_in_slice`,
  `slice_type` and `pic_parameter_set_id` up to 1080p.
- SPS may be rewritten, and SPS and PPS prepended, on receipt (w:modules/video_coding/h264_sps_pps_tracker.cc:74-109,
  154-192); this changes only unencrypted units.
- Decryption follows frame assembly (w:video/rtp_video_stream_receiver2.cc:1187-1188) and is in place; the frame grows
  by 28 bytes, the iOS adapter's size change (ios:Shared/Views/Call/WebRTCClient.swift:18, 119).
- Raw packetization was not chosen: it needs SDP munging or a constraint that applies to VP8 too, and a
  frame-descriptor header extension that is not negotiated by default
  (w:modules/rtp_rtcp/source/video_rtp_depacketizer_raw.cc:21-26; w:video/rtp_video_stream_receiver2.cc:525-631).

### 4.2 The device link's messages

| Tag | Sender | Fields | Types |
|---|---|---|---|
| `x.rtc.inv` | desktop | `callId`, `sentAt` | `CallId` (chat:Call.hs:146-162), `UTCTime` |
| `x.rtc.offer` | phone | `callId`, `offer` | `WebRTCSession` (chat:Call.hs:226-230) |
| `x.rtc.answer` | desktop; phone in the pairing | `callId`, `answer`, `rcInvitation` (desktop only) | `CallAnswer` (chat:Call.hs:216-219), `RCSignedInvitation` |
| `x.rtc.extra` | both | `callId`, `extra` | `CallExtraInfo` (chat:Call.hs:221-224) |
| `x.rtc.end` | both | `callId`, `reason` | `RtcEndReason` |
| `x.direct.del` | both | `silent = False`, `notice = Nothing`, encoded as `{}` | chat:Protocol.hs:498, 1612 |

- `XRtcInv_` is added to `hasNotification` (chat:Protocol.hs:1408-1417); the senders call `eventHasNotification`
  (chat:Protocol.hs:1419-1422), so the phone is woken.
- `rtcSession` and `rtcIceCandidates` are JSON of the SDP and of the candidate list, without LZ-string; the core treats
  them as opaque `Text` (chat:Call.hs:226-236).
- Earlier apps parse the tags as `XUnknown_` (chat:Protocol.hs:1329); device connections exist only between new apps.
- `x.rtc.inv` is accepted when `sentAt` and the broker's time are both within 2 minutes plus 60 s of the phone's clock;
  `x.rtc.offer` when the broker's time is.

### 4.3 The `/d` link

| Encoding | Contact invitation (today) | Device invitation |
|---|---|---|
| String | `<scheme>i#<linkId>/<key>` (mq:Messaging/Agent/Protocol.hs:1736, 1739-1751) | `<scheme>d#<linkId>/<key>` |
| Binary | `I`, server, link ID, key (mq:Messaging/Agent/Protocol.hs:1793) | `D`, server, link ID, key |

- The string encoder takes the letter from `InvitationConnType` in place of the constant `'i'` (1736). The parser's
  `contactTypeP :: Parser (Maybe ContactConnType)` (1777-1780) becomes a parser of three results: invitation, device
  invitation, or contact link of a `ContactConnType`.
- The binary parser of `AConnShortLink` reads the tag character itself (1798-1809), as `ConnectionMode`'s parser
  (1368-1376) is shared by three other encodings (1248-1261, 2041-2058, 2060-2076), which stay unchanged.
- The agent returns `ICTContact` (mq:Messaging/Agent.hs:1302, 1463). The chat sets `ICTDevice` on the link it creates,
  as `setShortLinkType_` does for contact links (chat:Types.hs:589-590).
- The letter is outside the signed data, so `shortLinkDataP` (chat:Library/Internal.hs:1739-1754) requires device data
  for `ICTDevice` and rejects it for `ICTContact`, with `CEInvalidConnReq` (1737).
- Positional uses of `CSLInvitation` that change: mq:Messaging/Agent.hs:1302, 1334, 1379, 1463;
  mq:Messaging/Agent/Protocol.hs:1630, 1736, 1766, 1793, 1805, 1835, 1858, 1887; simplexmq
  tests/AgentTests/ConnectionRequestTests.hs:323, 324, 328, 329 and tests/AgentTests/FunctionalAPITests.hs:2307;
  chat:Markdown.hs:591; chat:Library/Commands.hs:4986; chat:Library/Internal.hs:2348.
- The server's page: `"d"` added to `smpLinkPages` (simplexmq apps/smp-server/SMPWeb.hs:23-24), and a branch in
  simplexmq apps/common/Web/static/link.html (502-519) that tests `location.pathname`, as `url.includes('/d')` would
  also match hosts and keys. Its text: "Open this link in SimpleX Chat on your phone, in Use from desktop."
- A `/d` link opened outside Link a desktop has the plan `CPDeviceLink`; the app shows the alert of D47 and links
  nothing.

Link data: `DeviceShortLinkData`, encoded by `encodeShortLinkData` (chat:Library/Internal.hs:1765-1773) and read once
by `LKEY` (mq:Messaging/Server.hs:1667). 13,709 of the 13,784 padded bytes (mq:Messaging/Crypto/ShortLink.hs:45-46)
are left for it, after the signature, the mode, the version range and the length prefixes. The candidates gathered
within 750 ms are included in the first offer; later candidates are sent in `x.rtc.extra` after `CON`.
The phone's plan of a `/d` link already sends `LKEY` (chat:Library/Commands.hs:4615-4620;
chat:Library/Internal.hs:1730-1737, 1756-1763; mq:Messaging/Agent.hs:1332-1348), so the phone reads it as the hidden
agent user, which it creates first when it has none.

### 4.4 Remote control over a stream

| Site | Change |
|---|---|
| mq:Messaging/Transport.hs:353-360 `connectTLS` | `Socket` replaced by `T.HasBackend b => b`; tls 1.9.0 has instances for `Socket`, `Handle` and `Backend` (Network/TLS/Backend.hs:50, 72, 102) |
| mq:Messaging/Transport/Client.hs:166-195, 288-309 | `runTLSTransportBackend`: `mkTLSClientParams` and `connectTLS` over a `Backend`, as `runTLSTransportClient` over a socket |
| mq:Messaging/Transport/Server.hs:174-183 | `runTransportServerBackend`, as `runTransportServerSocket` per accepted socket |
| mq:RemoteControl/Client.hs:106-196 | `RCTStream`: the TLS server over the backend with the hooks of 158-175, without `getLocalAddress` (125-128) and multicast; `RCHostConnection` (106) without addresses for a stream |
| mq:RemoteControl/Client.hs:259-312 | `RCTStream`: the TLS client over the backend with the pinned CA |
| mq:RemoteControl/Client.hs:181-196, 384-394 | `mkInvitation` without an address for a stream; `discoverRCCtrl` refuses an invitation without an address |
| mq:RemoteControl/Invitation.hs:32-96 | `address :: Maybe (TransportHost, Word16)`; the string form without an address is `xrcp:/<ca>#/?…` |
| mq:Messaging/Agent.hs:866-874 | `rcConnectHost`, `rcConnectCtrl` take `RCTransport` |
| simplexmq tests/RemoteControl.hs:97, 284 | the invitation's address |
| chat:Remote.hs:151, 470-471; chat:Library/Commands.hs:3805-3806 | `RCTLan` for old links; the port shown only for them |

The chat module `Simplex.Chat.Remote.WebRTC` builds the `Backend` from a data channel: `backendSend` writes one TLS
record per `dc_send`, which returns once at most 1 MiB is buffered; `backendRecv n` returns exactly `n` bytes from the
`SXRTC_DC_MESSAGE` events of the channel, kept in a queue; `backendFlush` is `pure ()`; `backendClose` closes the
session's peer connection with `pc_close`.

### 4.5 Core API

Commands, all local: `allowRemoteCommand` returns `False` for them (chat:Controller.hs:750-789).

| Command | Response | Side |
|---|---|---|
| `APICreateDeviceLink (Maybe RemoteHostId)` | `CRDeviceLinkCreated {linkedDevice, link}`; `Just` for an upgrade | desktop |
| `APIConnectDeviceLink (ConnShortLink 'CMInvitation)` | `CRDeviceLinkJoining` | phone |
| `APIConnectDevice LinkedDeviceId` | `CRDeviceSessionStarting` | both |
| `APIAcceptDeviceSession LinkedDeviceId CallId` | `CRDeviceSessionStarting` | both (D46) |
| `APIRejectDeviceSession LinkedDeviceId CallId` | `CRCmdOk` | both (D46) |
| `VerifyRemoteCtrlSession` (chat:Library/Commands.hs:3818), unchanged | as today | phone, at the first link: the user compares the codes on both devices (R11) |
| `APIDisconnectDevice LinkedDeviceId` | `CRCmdOk` | both |
| `APIDeleteDevice LinkedDeviceId` | `CRCmdOk` | both |
| `APISetDeviceSettings LinkedDeviceId DeviceSettings` | `CRLinkedDevice` | both |
| `APIListDevices` | `CRLinkedDevices` | both |

Events: `CEvtDeviceLinked`,
`CEvtDeviceSessionRequest {device, callId, expiresAt, connectWithoutAsking, busyWith, callWith}`,
`CEvtDeviceSessionState {device, state, path}`, `CEvtDeviceSessionEnded {device, reason}`,
`CEvtDeviceUnlinked {device}`, and `CEvtCallHandledElsewhere` (1.1). `allowRemoteEvent` (chat:Controller.hs:1121-1131)
returns `False` for every device event, so that a second desktop's request reaches the phone and not the connected
desktop.

Events during a session (D52): `toView_` (chat:Controller.hs:1826-1837) sends each event to the session's queue as
today, and also to the phone's local queue when the phone's app shows or removes a notification for it:
`CEvtNewChatItems` (996), `CEvtChatItemUpdated` (998), `CEvtGroupChatItemsDeleted` (1001), `CEvtChatItemsDeleted`
(1002), `CEvtReceivedContactRequest` (1011) and `CEvtContactConnected` (1044)
(kt:commonMain/kotlin/chat/simplex/common/model/SimpleXAPI.kt:3043, 3090, 3170, 3187, 3217-3219, 3859-3861;
ios:Shared/Model/SimpleXAPI.swift:2684, 2730, 2793). The call events go by the call's device through
`toCallView` (3.2): `CEvtCallInvitation` (1077) to both queues, the others to the device that took the call, and
`CEvtCallHandledElsewhere` to the device that did not (Q22, pending); the phone's app handles `CEvtCallInvitation`
and `CEvtCallEnded` as today (kt:commonMain/kotlin/chat/simplex/common/model/SimpleXAPI.kt:3515, 3539;
ios:Shared/Model/SimpleXAPI.swift:3070, 3100).
The phone's app handles these copies as today, its chat model and notifications included, except that it does not
receive files automatically while a session runs
(kt:commonMain/kotlin/chat/simplex/common/model/SimpleXAPI.kt:3160-3169; ios:Shared/Model/SimpleXAPI.swift:2787-2791),
as the desktop asks the phone's core for them through the session.

The hidden agent user (D28) is created with `createUser` (mq:Messaging/Agent.hs:368-370), with the active user's
servers, or the preset ones without a user (chat:Library/Commands.hs:504-516). It is included:

- in `agentServers` at every start (src/Simplex/Chat.hs:298-306), as the agent fails to choose a server for a user
  without servers (mq:Messaging/Agent/Client.hs:2603-2612);
- in `syncConnections'` and `ShowConnectionsDiff` (chat:Library/Commands.hs:263-269, 643-648), as `syncConnections'`
  of the agent deletes unknown agent users (mq:Messaging/Agent.hs:1873-1878);
- in `APIGetNtfConns` (chat:Library/Commands.hs:1752-1763), with the device `NtfConn`.

It is deleted with the agent's `deleteUser` (mq:Messaging/Agent.hs:373-375) once the last link's connection is
deleted (3.6).

Dispatch: in `processAgentMessage` (chat:Library/Subscriber.hs:135-154), before `getChatLockEntity` (147), an agent
connection with a `linked_devices` row is handled by `processDeviceMessage` under `withEntityLock (CLDevice id)`;
`agentSubscriber` (chat:Library/Commands.hs:6644-6659) is unchanged.

### 4.6 Apps and engines

| Command or response | Change |
|---|---|
| `start`, `offer` | the peer's `capabilities`; `proxy` (D45) |
| `capabilities` response, `offer` response | `capabilities.h264` |
| `permission`, `description`, `layout` | removed |
| device session | the apps call the core's API of 4.5; the core drives WebRTC through `sxrtc_api` (1.5) |

The WebRTC library is loaded at the first call or session, and before the app accepts a session request:

- Android: `PeerConnectionFactory.initialize` with `setNativeLibraryName("webrtc-simplex")`
  (w:sdk/android/api/org/webrtc/PeerConnectionFactory.java:116, 325-327), then `WebRTCNative.init(ctrl)` (1.5).
- Desktop: the property `webrtc.java.library.dir` set to the app's resources directory before webrtc-java's first class
  loads (wj:webrtc/src/main/java/dev/onvoid/webrtc/internal/NativeLoader.java:171-173, 253-280), then
  `WebRTCNative.init(ctrl)`.
- iOS: the framework is linked; the app calls `sx_webrtc_init` at the first call or session.

### 4.7 Network policy

| Setting | Calls without proxy | Calls with SOCKS (D45) | Device link without proxy | Device link with SOCKS (D29) |
|---|---|---|---|---|
| ICE transport policy | the relay setting, as on master | relay | all | all |
| Host candidates | all interfaces | none | all non-loopback, IPv6 on | private addresses only |
| STUN | as on master | none | `stuns:stun.simplex.im:443` | none |
| TURN | as on master | TCP, through the proxy | `turns:turn.simplex.im:443?transport=tcp` | TCP, through the proxy |
| UDP | allowed | none | allowed | none to public addresses |
| Path labels | — | — | Local network, Direct, Via relay | Local network, Via relay |

The proxy is the app's SOCKS proxy in the mode "always"; the mode "onion only" (mq:Messaging/Client.hs:295-301) is
treated as without proxy, as for SMP servers. TURN over TCP through SOCKS is our `PacketSocketFactory` (6.1), set in
`PeerConnectionFactoryDependencies::packet_socket_factory` (w:api/peer_connection_interface.h:1492-1494) of each
factory:

| Factory | How the socket factory is set |
|---|---|
| Android calls | our JNI builds the native factory with it and with the SDK's codec factories and audio module, and wraps it for Java with `NativeToJavaPeerConnectionFactory` (w:sdk/android/native_api/peerconnection/peer_connection_factory.h:27-34), as the Java builder sets none |
| desktop calls | the webrtc-java patch of 6.1 (wj:webrtc-jni/src/main/cpp/src/JNI_PeerConnectionFactory.cpp:157-160) |
| iOS calls | `initWithMediaAndDependencies:` (w:sdk/objc/api/peerconnection/RTCPeerConnectionFactory+Native.h:36-37), from our Objective-C entry in the framework |
| the device link | `sxrtc`'s own factory |

- The proxy and its credentials are set on the socket factory before each peer connection is created; one call and
  one session run at a time, each on its own factory, so a call's credentials hold for that call.
- While the proxy is on, it refuses UDP sockets for calls, and for the device link its UDP sockets send only to
  private addresses.
- Its `CreateAsyncDnsResolver` returns a resolver that fails, so that TURN over TCP connects by host name and the
  proxy resolves the name (w:p2p/base/turn_port.cc:905-927); no DNS query leaves the device for a call or a session.

## 5. Database

`linked_devices`, in SQLite and PostgreSQL, a migration `M2026MMDD_linked_devices` after `M20261124_chat_list_indexes`
(chat:Store/SQLite/Migrations.hs:188, 374; chat:Store/Postgres/Migrations.hs:64, 126; simplex-chat.cabal:183, 370):

```sql
CREATE TABLE linked_devices(
  linked_device_id INTEGER PRIMARY KEY AUTOINCREMENT,
  device_role TEXT NOT NULL CHECK(device_role IN ('mobile', 'desktop')),
  link_status TEXT NOT NULL CHECK(link_status IN ('invited', 'joined', 'linked')),
  agent_user_id INTEGER NOT NULL,
  agent_conn_id BLOB NOT NULL UNIQUE,
  remote_host_id INTEGER REFERENCES remote_hosts ON DELETE CASCADE,
  remote_ctrl_id INTEGER REFERENCES remote_controllers ON DELETE CASCADE,
  short_link_inv BLOB,
  peer_chat_min_version INTEGER NOT NULL DEFAULT 1,
  peer_chat_max_version INTEGER NOT NULL DEFAULT 1,
  local_name TEXT,
  connect_without_asking INTEGER NOT NULL DEFAULT 0,
  created_at TEXT NOT NULL,
  updated_at TEXT NOT NULL,
  CHECK(link_status != 'linked' OR (device_role = 'mobile') = (remote_host_id IS NOT NULL)),
  CHECK(remote_host_id IS NULL OR remote_ctrl_id IS NULL)
) STRICT;
CREATE UNIQUE INDEX idx_linked_devices_remote_host_id ON linked_devices(remote_host_id);
CREATE UNIQUE INDEX idx_linked_devices_remote_ctrl_id ON linked_devices(remote_ctrl_id);
```

PostgreSQL types as in M20261107_link_notices: `BIGINT GENERATED ALWAYS AS IDENTITY`, `BYTEA`, `TIMESTAMPTZ`,
`SMALLINT`. A `remote_hosts` or `remote_controllers` row (chat:Store/SQLite/Migrations/chat_schema.sql:684-709) without
a `linked_devices` row is an old local-network link. The `calls` table is unchanged.

## 6. Changes by module

### 6.1 simplex-chat/WebRTC

| Path | Change |
|---|---|
| `webrtc/src` | a git submodule of webrtc.googlesource.com/src at `fb1c41a93d92`, the head of `branch-heads/8127` (M158), the branch that webrtc-java builds (D55); iOS moves to it from M156 (`branch-heads/8078`, release 156.0.0); `.gclient` written by the build script, unmanaged, with `checkout_instrumented_libraries` false and the unnamed test-resources hook suppressed; gclient syncs DEPS without moving the submodule (verified by a run at 8078's `19576e37`) |
| `third_party/depot_tools` | a submodule at `b1c2e86792a7`, the commit that DEPS pins (DEPS:542-543 at `fb1c41a93d92`), with `DEPOT_TOOLS_UPDATE=0`; today sw:scripts/build.sh:105-113 clones and pulls the head of `main` in `depot_tools` at the root, so the submodule is not placed there |
| `third_party/webrtc-java` | a submodule of devopvoid/webrtc-java at `045b78d89b`, whose branch is 8127 (wj:webrtc-jni/pom.xml:15); its six WebRTC patches applied from that path; `windows/clang_fpm_scale_linkage.patch` not applied, as it serves Windows arm64 |
| `third_party/ringrtc`, `cubeb-rs`, `cubeb`, `cubeb-pulse-rs`, `signal-webrtc` | submodules at the upstream bases of the forks of `sh/desktop-native-calls`: ringrtc `v2.73.0`, cubeb-rs `cubeb-v0.38.0` with its nested cubeb and cubeb-pulse-rs, Signal's webrtc `e47f2d878f`, checked out sparsely for `ringrtc/rffi`; the forks' commits as patch files (D34) |
| `patches/` | `0001-Frame-encryption-in-non-native-API.patch` (iOS; it applies to 8127 with line offsets, checked with `git apply --check`); new: webrtc-java's native frame cryptor setters on `RTCRtpSender` and `RTCRtpReceiver`; its factory's `packet_socket_factory` (wj:webrtc-jni/src/main/cpp/src/JNI_PeerConnectionFactory.cpp:157-160); its CMake using the WebRTC that the build script builds in its build tree (`patches/webrtc-java/`) and linking our code; cubeb's PulseAudio loaded at runtime (`pulse-dlopen` in cubeb-pulse-rs, libcubeb's CMake and cubeb-sys's build.rs; `pulse` removed from the cubeb-adm link) |
| `simplex/` | our code, copied to `webrtc/src/simplex` before `gn gen`: `BUILD.gn`; the frame cryptor (`FrameEncryptorInterface`, `FrameDecryptorInterface`) with the formats of R1 and 4.1; `sxrtc` (the data channel API of the device link); the SOCKS `PacketSocketFactory` (4.7); the Android factory with it (4.7); `sx_webrtc_init` (1.5); JNI glue of `chat.simplex.common.platform.WebRTCNative`; Objective-C entries for iOS; tests: the frame-format vectors of today's VP8 and audio and of 4.1's H.264, with a test encryption of BoringSSL's AES-256-GCM in place of the core's, as the core encrypts the bytes it is given and holds no format (chat:Mobile/WebRTC.hs:46-53) |
| `scripts/build-lib.sh` (new) | one entry per target: `android-arm64`, `android-arm`, `linux-x64`, `linux-arm64`, `macos` (arm64, and x64 cross-compiled), `windows-x64`; `ios` (with `simplex/` in the framework) in PR 2, which removes `scripts/build.sh` |
| `.github/workflows/lib-build.yml` (new) | a job per target: Android and Linux on ubuntu-22.04 (Linux arm64 cross-compiled), macOS on macos-latest, Windows on windows-2022 with the Windows SDK 10.0.28000.0 |
| `.github/workflows/webrtc-build.yml` | iOS as today, on changes of its own inputs only: `scripts/build.sh`, `scripts/clean.sh`, `patches/*.patch` and the workflow file |
| `.github/workflows/webrtc-release.yml`, `scripts/release.py` | one release per source commit and patch set with every target's assets, as simplex-chat/vlc publishes (its `.github/workflows/build.yml:459-487`) |

GN arguments:

| Target | Arguments |
|---|---|
| all | `is_debug=false is_component_build=false rtc_include_tests=false rtc_build_examples=false rtc_build_tools=false rtc_enable_protobuf=false` |
| Android | `target_os="android"`; `target_cpu="arm64"`, or `"arm"` with `arm_version=7`; `android_static_analysis="off"`; root target `//simplex`; built for API 23, WebRTC's default (`default_min_sdk_version` and `android_ndk_api_level`, w:.gn:59, 70), below the app's 26 (apps/multiplatform/android/build.gradle.kts:17); outputs `libwebrtc-simplex.so`, the SDK's JNI with our code, exporting only JNI symbols, and the SDK's `libwebrtc.jar` |
| desktop | webrtc-java's arguments (wj:webrtc-jni/src/main/cpp/dependencies/webrtc/CMakeLists.txt:144-177), `rtc_rust=false` among them, with `rtc_use_h264=false` (D11), so that neither FFmpeg nor OpenH264 is built in, and `mac_deployment_target="11.0"` as webrtc-java's toolchain; `rtc_use_h265=true`, as webrtc-java's JNI includes WebRTC's H.265 parsers without a condition (wj:webrtc-jni/src/main/cpp/include/media/video/codec/EncoderOutputProcessor.h:25; VideoEncoderWrapper.h:29) and WebRTC compiles them only with it (w:common_video/BUILD.gn:49-64); they stay unreachable, as only webrtc-java's hardware factories list H.265 (wj:webrtc-jni/src/main/cpp/src/media/video/codec/nvenc/NvencVideoEncoderFactory.cpp:54; nvdec/NvdecVideoDecoderFactory.cpp:51; linux/VaapiVideoEncoderFactory.cpp:78; linux/VaapiVideoDecoderFactory.cpp:76; windows/MFVideoEncoderFactory.cpp:101; windows/MFVideoDecoderFactory.cpp:130; macos/VTVideoEncoderFactory.cpp:73; macos/VTVideoDecoderFactory.cpp:82) and the desktop engine's factories list VP8 only (6.4); outputs `webrtc-java-<os>-<arch>` with webrtc-java's JNI, the cubeb module and our code, exporting only JNI symbols, and webrtc-java's classes jar |
| iOS | as today (sw:scripts/build.sh:19, 27), with `simplex/` in `framework_objc` and `sx_webrtc_init` exported |

Every target keeps BoringSSL (`rtc_build_ssl`, w:webrtc.gni:280) inside the library (D44), with data channels
(`rtc_enable_sctp`, w:webrtc.gni:272). Assets: one library per target, the two jars, the iOS xcframework and its dSYM,
licence texts, and `SHA256SUMS` with per-file hashes. Archives have fixed timestamps and sorted entries, as only the
timestamps of archive entries differed between two iOS builds of one commit.

### 6.2 simplexmq

`InvitationConnType` and the `/d` link (4.3); remote control over a `Backend` (4.4); the server page (4.3).

### 6.3 Core

| Module | Change |
|---|---|
| chat:Call.hs:197-200 | `h264 :: BoolDef` in `CallCapabilities`; `defaultCallType` (180-181) with `BoolDef False` |
| chat:Call.hs:37-45; chat:Store/Profiles.hs:1118 | `CallDevice` and `callDevice` (1.1), `Nothing` for a call read from the database (Q22, pending) |
| chat:Protocol.hs | `x.rtc.*` tags, constructors and encodings beside `x.call.*` (533-537, 1196-1200, 1259-1263, 1323-1327, 1383-1387, 1579-1583, 1653-1657); `hasNotification` (1408-1417) |
| chat:Controller.hs | the commands and events of 4.5; `deviceSessions` beside 331-333; `toView_` (1826-1837) with the local copies of D52; `toCallView` beside it and `commandSource` in `ChatController` (307), set to `CSLocal` in src/Simplex/Chat.hs:221 (3.2; Q22, pending); `allowRemoteEvent` (1121-1131); `allowRemoteCommand` (750-789); `CPDeviceLink` (1180-1185); the device `NtfConn` (1409-1418) |
| chat:Store/Shared.hs:71-81 | `CLDevice Int64` |
| chat:Library/Commands.hs | device commands; `commandSource` set in `execChatCommand` (434-451); `callDevice` in `APISendCallInvitation` and `APISendCallOffer` (1581-1603, 1619-1631); `CEvtCallHandledElsewhere` in `APISendCallOffer` and `APIRejectCall` (1607-1631) (3.2; Q22, pending); the hidden agent user in `syncConnections'`, `ShowConnectionsDiff` and `APIGetNtfConns` (263-269, 643-648, 1752-1763); `connectPlan` for `/d` (4612-4633); `DebugLocks` (3846-3855) |
| chat:Library/Subscriber.hs:135-154 | the device dispatch before `getChatLockEntity` |
| chat:Library/Subscriber.hs:3156-3230 | `callDevice = Nothing` for a received invitation; the call events through `toCallView` (3.2; Q22, pending) |
| chat:Library/Internal.hs:1730-1773 | `shortLinkDataP` and the device link data |
| src/Simplex/Chat.hs:298-306 | the hidden agent user in `agentServers` |
| chat:Remote.hs | `RCTLan` for old links (151, 470-471); the desktop's calls ended with the session in `cancelActiveRemoteCtrl` (677-691; 2.1) |
| chat:Remote/WebRTC.hs (new) | the `sxrtc_api` table in an `IORef`, the event queue drained by one thread woken by `hs_try_putmvar`, the TLS `Backend` of 4.4, the device session state machine |
| chat:Mobile.hs:118-180 | `chat_set_webrtc_api` and `chat_free` exported; also in libsimplex.dll.def, flake.nix:469-498 and ios:SimpleXChat/SimpleX.h |
| chat:View.hs | one line per call event, the first line of today's output (2723, 2739, 2755); `WCallCommand` (89-94), the links and `supporedBrowsers` (2724-2735, 2740-2751, 2756-2758, 2771-2774) removed; `/call` removed (chat:Library/Commands.hs:6992) with its documentation entry (bots/src/API/Docs/Commands.hs:295) |
| chat:Store/…/Migrations | `linked_devices` (5) |
| docs/protocol/simplex-chat.md, simplex-chat.schema.json | `h264`; the H.264 frame format; `x.rtc.*` |

### 6.4 Android and desktop

| Place | Change |
|---|---|
| kt:commonMain/…/views/call/WebRTC.kt:89-144 | the types of 1.4 |
| kt:commonMain/…/views/call/CallManager.kt:61-67; kt:commonMain/…/model/SimpleXAPI.kt:3785-3797 | the peer's capabilities and the proxy passed to `start` and `offer` |
| kt:commonMain/…/platform/NtfManager.kt:70 | during a session on the phone, opening a notification ends the session at once (R24); accepting a call, in the app or from its notification (kt:commonMain/…/views/call/CallManager.kt:27-43; NtfManager.kt:99), is unchanged, and the call runs on the phone during the session (Q22, pending) |
| kt:commonMain/…/views/call/engine/ (new) | the Kotlin engine: commands in, responses out to the handlers that call.js answered (kt:androidMain/…/CallView.android.kt:113-283; kt:desktopMain/…/CallView.desktop.kt:33-151); reconnection as in 2.1 |
| kt:androidMain/…/views/call/ (new) | `RtcPlatform` over WebRTC's Android SDK, its factory made by our JNI with the SOCKS socket factory (4.7): the hardware decoders with `PlatformSoftwareVideoDecoderFactory` as fallback, both outside the app's process (D7); encoders limited to VP8 and H.264; the C++ cryptor attached with `setFrameEncryptor` and `setFrameDecryptor` |
| kt:desktopMain/…/views/call/ (new) | `RtcPlatform` over webrtc-java: VP8 only; a Kotlin VP8 decoder factory, set with webrtc-java's `setVideoDecoderFactory` (wj:webrtc/src/main/java/dev/onvoid/webrtc/PeerConnectionFactory.java:544; wj:webrtc-jni/src/main/cpp/src/media/video/codec/VideoDecoderFactoryWrapper.cpp:47-80), whose decoder passes each encoded frame to the call's helper process and returns the decoded frame (D7, T1); cubeb audio (D43); the device menu; the screen picker; the call view of 2.3 |
| kt:androidMain/…/CallView.android.kt:60-71, 700-800, 811-838; apps/multiplatform/android/src/main/java/chat/simplex/app/SimplexApp.kt:341 | the WebView removed; the call screen (113-699) kept |
| kt:desktopMain/…/CallView.desktop.kt:29, 152-319 | the local server, its WebSocket and its token removed, with desktopTest CallServerAuthTest.kt and CallServerTokenTest.kt |
| kt:desktopMain/…/chatlist/ChatListView.desktop.kt:106-164 | the floating avatar replaced by the bar of R6 |
| kt:desktopMain/…/model/NtfManager.desktop.kt:24-54 | Accept brings the window forward with the call |
| kt:commonMain/…/model/SimpleXAPI.kt | device types, commands and events; `CEvtCallHandledElsewhere` removes the invitation, its notification and its ringing, on the phone and on the desktop, as the handler of `CallEnded` does (3539-3543; Q22, pending); `RemoteHostStopped` ends a call of that host and removes its ringing invitations (3588-3625; 2.1); no automatic file receipt while a session runs (3160-3169; 4.5); a request with `busyWith` or `callWith` never accepted without a tap, its sheet saying that a call ends (2.2) |
| kt:commonMain/…/views/remote/ConnectDesktopView.kt, ConnectMobileView.kt | the screens of part 1; "Connect without asking" on the phone and "Connect without confirmation" on the desktop; during a call on the phone, the request's sheet over the call screen, and the session screen under the call's bar, as the app's other screens (kt:commonMain/…/App.kt:167-170, 204-207, 297-309; Q22, pending) |
| kt:androidMain/… | the foreground service for the whole session; today it runs while the screen is open (kt:commonMain/…/views/remote/ConnectDesktopView.kt:61-68); during a call on the phone it runs beside the call's service, each with its notification (apps/multiplatform/android/src/main/AndroidManifest.xml:191-206; Q22, pending) |
| apps/multiplatform/desktop/build.gradle.kts:90-91 | the microphone description names calls; a camera description added |
| apps/multiplatform/common/build.gradle.kts:110, 145; apps/multiplatform/settings.gradle.kts:21; .gitmodules:1-3 | androidx.webkit and nanohttpd removed, with nanohttpd's submodule |
| scripts/desktop, scripts/android | the WebRTC artefacts fetched and checked by hash, as VLC is (scripts/desktop/prepare-vlc-linux.sh:15-26) |

### 6.5 iOS

| Place | Change |
|---|---|
| ios:SimpleXChat/CallTypes.swift:104-110 | `h264` |
| ios:Shared/Views/Call/WebRTC.swift:121-122, 162-175, 200-213 | the peer's capabilities and the proxy in `start` and `offer` |
| ios:Shared/Views/Call/WebRTCClient.swift:14-17, 1276-1288 | encoder and decoder factories of VP8 and VideoToolbox H.264 |
| ios:Shared/Views/Call/WebRTCClient.swift:188, 202 | `h264: true` |
| ios:Shared/Views/Call/WebRTCClient.swift:96-166, 525-670 | codec preferences of 4.1; the framework's C++ cryptor in place of the Swift delegates, so that the formats have one implementation; the factory with the SOCKS socket factory (4.7) |
| ios:Shared/Views/Call/CallController.swift | during a session, a local `CEvtCallInvitation` reported to CallKit (D52); `CEvtCallHandledElsewhere` ends that report with the reason `answeredElsewhere`, as 345 and 354 end a report with `remoteEnded`; an answer on the system's call screen (66) takes the call on the phone, and the session stays (3.2; Q22, pending) |
| ios:Shared/Model/NtfManager.swift:54-85 | during a session, a notification opened ends the session at once (77-84; R24); a call accepted from a notification (71-76) runs on the phone, and the session stays (Q22, pending) |
| ios:SimpleX NSE/NotificationService.swift:366 | during a session, the pushes passed on as received are hidden (the filtering entitlement, ios:SimpleX NSE/SimpleX NSE.entitlements:13), as the app shows the notifications from its events |
| ios:SimpleX NSE/NotificationService.swift:503-515, 1048-1110 | a desktop's request with the app suspended or closed: the extension's entities include the device `NtfConn`, without a chat user; `CEvtDeviceSessionRequest` becomes the request's notification (R13), with the device, `callId` and `expiresAt` in its user info; its tap opens the app, which loads the WebRTC library and sends `APIAcceptDeviceSession` with them (2.2) |
| ios:Shared/Views/RemoteAccess/ | the screens of part 1, with the background change of `ep/ios-desktop-background`; during a call on the phone, the request's sheet over the call screen (Q22, pending) |
| `RemoteCtrlKeepAlive.swift` of `ep/ios-desktop-background` | its Live Activity starts with the session also during a call on the phone; its silent audio stops when a call starts on the phone, whose audio keeps the app running, and starts when the call ends, also for a session that started during a call; on that branch both start only without an active call (66-72) (Q22, pending) |
| ios:Shared/Model/SimpleXAPI.swift | device types, commands and events; no automatic file receipt while a session runs (2787-2791; 4.5) |

### 6.6 Removed and documentation

| What | Where |
|---|---|
| call.js, its pages and tests | packages/simplex-chat-webrtc; kt:commonMain/resources/assets/www |
| the simplex.chat/call page (D5): earlier terminal versions link to it (chat:View.hs:2724-2726), and their links open no call once the website, deployed from master when website/** changes (.github/workflows/web.yml:3-13), no longer has it | website/src/call; website/copy_call.sh; website/package.json:10, 21; website/.eleventy.js:458 |
| the webrtc scope's rows | docs/contributing/TESTS.md:308; scripts/ci/README.md:258 |
| user guide | docs/guide/audio-video-calls.md:73-74 rewritten for the app's call view; a page for linking a desktop; docs/FAQ.md, "My mobile app does not connect to desktop app" |

## 7. Tests per rule

| Rule | Test |
|---|---|
| R1 | the frame-format vectors of today's VP8 and audio and of 4.1's H.264, in simplex-chat/WebRTC's tests of the C++ cryptor (6.1), run in its CI from PR 1; the core's encryption itself stays tested by `/WebRTC encryption/` (tests/WebRTCTests.hs); a call between a new app and master's call.js in Chromium, in both directions, on VP8; two new phone apps on H.264 in the emulator and the simulator where they encode H.264, otherwise on one device (D41) |
| R2 | a CI check fails on a WebView library or call.js among the apps' dependencies and assets; the prepare scripts check the WebRTC artefacts' hashes |
| R3 | the statistics of every call of the harness show frame encryption; a new app with an app without frame encryption shows "no e2e encryption" |
| R4 | the measures of D39 against master in the same runs (D41) |
| R5 | the engine's configuration holds the ICE servers and the relay setting (app tests); with SOCKS, a call through a local SOCKS server in the harness, with no UDP sent |
| R6, R7 | desktop snapshots of the call view, the tile and the window of its own; a scripted case in desktop-linux; the device menu and the picker |
| R8 | `/SimpleX chat client/direct tests/webrtc calls api/` (tests/ChatTests/Direct.hs:123-127, 1567-1720) read the one-line output |
| R9 | the decoder implementation that the call's statistics report: a MediaCodec decoder on Android; the Kotlin decoder of the helper process on desktop, with frames counted by the helper |
| R10, R24 | `/Device link/`: a call during a session; the invitation in both queues; the events of a call taken on each device, incoming and outgoing, in that device's queue only; `CEvtCallHandledElsewhere` in the other device's queue after an offer and after a rejection on each device; two calls at once, one on each device (Q22, pending); app tests: the phone's app does not receive files automatically during a session; an opened notification ends the session at once, with no dialog (R24); an answer in the app, from a call notification and, on iOS, through CallKit, keeps the session; `CEvtCallHandledElsewhere` stops the ringing on the phone and on the desktop (Q22, pending) |
| R11-R20, R22 | `/Device link/` (tests/DeviceLinkTests.hs, new) over an in-process loopback: pairing with the code verified, plan, `/d` rewritten to `/i` and back, sessions from each side with each setting (D46), decline, expiry, reconnect, path events, unlink from each side with the other offline, receiving `x.direct.del` when it connects, and the hidden agent user deleted after the last link's connection, a second desktop, its request during a call on the connected desktop (`callWith`), both devices pressing Connect at once, a request during a call on the phone accepted with the call going on (Q22, pending), the path label on a VPN, the upgrade of a local-network link made by `startRemote` (tests/RemoteTests.hs:624-641), the last chat profile deleted on the phone; iOS SimpleX Unit Tests: a recorded `x.rtc.inv` through the notification extension's flow gives the request's notification, and its tap sends `APIAcceptDeviceSession` with its `callId` |
| R21 | with a SOCKS proxy: host candidates of private addresses only, TURN through the proxy, and no DNS query or UDP packet to a public address, in the library's loopback test |
| R23 | the review of each pull request |
| R25 | `/Device link/`: a session stopped during a desktop call ends that call with `x.call.end`; an invitation not yet answered and a call taken on the phone are kept (Q22, pending); desktop app tests: the stopped host's call and ringing invitations end |

App fixtures: the device events recorded in `tests/fixtures/api/device/` by a recorder beside `recordItemEvent`
(`eventsFixture` writes under `api/`, tests/ChatTests/Utils.hs:1069-1073), replayed by Kotlin and iOS tests for the
request sheet, the notification, the session states and the alerts.

## 8. Order of work

```mermaid
flowchart LR
  P1["1 WebRTC library:<br>Android and desktop"] --> P5
  P2["2 WebRTC library:<br>iOS framework"] --> P6
  P3["3 simplexmq: /d,<br>remote control over a stream"] --> P4
  P4["4 core: h264, calls with sessions,<br>device link, tests"] --> P5
  P4 --> P6
  P5["5 Android and desktop:<br>engine, calls, measurement"] --> P7
  P6["6 iOS: H.264, SOCKS,<br>C++ cryptor"] --> P8
  P7["7 Android and desktop:<br>device link screens"] --> P9
  P8["8 iOS: device link screens,<br>background"] --> P9
  P9["9 call.js removed,<br>docs, beta"]
  T1["T1: the video-sandbox helper's call mode"] --> P5
  T2["T2: simplex-chat/WebRTC #6"] --> P2
```

| # | Repository | Content | Tested by |
|---|---|---|---|
| 1 | simplex-chat/WebRTC | 6.1 for Android and desktop: submodules, builds, our C++ code, patches, CI, release | the library's own tests: the frame-format vectors, two peer connections over loopback with a data channel, SOCKS through a local server; on Android also in an API 26 emulator, the app's minimum; the exported symbols; a rebuild compared file by file |
| 2 | simplex-chat/WebRTC | 6.1 for iOS: the framework from the same submodule with our code, after PR #6 (T2); iOS moves from M156 to M158 | the same tests in the iOS simulator; the framework's exported symbols; the move to M158 verified by SimpleX Unit Tests and ios-sim on a simplex-chat branch that pins the new framework |
| 3 | simplexmq | 4.3, 4.4 | ShortLinkTests, ConnectionRequestTests, RemoteControl over a pair of pipes |
| 4 | simplex-chat | 6.3, with simplexmq of PR 3; the device transport in tests is an in-process loopback | `/Device link/`, `/Remote session/`, `/SimpleX chat protocol/`, `/WebRTC encryption/`, `/SimpleX chat client/direct tests/webrtc calls api/`, schema dumps, Bot API docs |
| 5 | simplex-chat | 6.4 for calls, with the library of PR 1 pinned by hash; the measurement harness (D39); after T1 | app tests, desktop snapshots, android-emu and desktop-linux, the measures against master |
| 6 | simplex-chat | 6.5 for calls, with the framework of PR 2 | SimpleX Unit Tests, ios-sim |
| 7 | simplex-chat | 6.4 for the device link | fixtures, snapshots, android-emu, desktop-linux |
| 8 | simplex-chat | 6.5 for the device link, with the background change | fixtures, snapshots, ios-sim |
| 9 | simplex-chat | 6.6; the beta release (D32) | CI of the removed scopes; the beta |

Each pull request adds its tests and its CI coverage. PR 5 decodes desktop video in the call's helper process, which
the video-sandbox plan provides (D7, D30, T1). PR 8 includes the background change of `ep/ios-desktop-background`
(D25). The removal of old local-network links (D51) is a pull request of the stable release after this work.
