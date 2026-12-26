# Verified handshake: the security code of version-4 connections, the apps: specification

Part 3 of the plan, for the agents who implement the change and for code reviewers.
Rules R1-R16: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md).
Questions: [questions.md](questions.md); this part is built on the recommended option of each: Q1 b, Q2 a, Q4 a, Q5 a.
The library part is simplexmq#2169 (the library plan, its RFC and its 3-spec.md); its rules are cited as "library R<n>".

Paths: `C` is `src/Simplex/Chat/`, `L` is `src/Simplex/Chat/Library/`, `I` is `apps/ios/`,
`K` is `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`.
Line numbers are of simplex-chat master at `5aa41bca95`, and of simplexmq at `ad446b796`, a commit of `ep/e2e-v4-code`.

Scope:
- the shown code of a contact and of a member of a group without chat relays (R1, R2, R11);
- the flag of "Upgrade security code" with the code, the action on the security code screen and its renegotiation (R8);
- the option of version 4: a command of the core, a startup option of the terminal app and bots, a setting of the
  apps, Developer tools (R16);
- addresses with the bundle published once more at a start of the main app and at a change of the option (R13, R14);
- tests, app fixtures, previews, the user guide.

The bindings' values are unchanged, as Q4 a and R9 state: in the four functions in which `codeAD` is read for the
bindings of badges, link owner signatures and badges of large files, it is taken from `verifyCodes` of the agent's new
result type (section 4): `directPresHeader`, with the codes of `connsPresHeaders` (`L/Internal.hs:2341-2355`),
`directChatBinding` (`L/Internal.hs:2438-2441`), `shareChatBinding` (`L/Commands.hs:4998-5003`) and the check of a
received owner signature in `newContentMessage` (`L/Subscriber.hs:1989-1995`). The agent computes `codeAD` for every
connection, of either version (`ratchetVerifyCodes`, simplexmq `AgentStore.hs:1504-1506`). The terminal output of
`/code` and `/verify` is unchanged.

## 1. Types

Core, new and changed:

```haskell
-- C/Controller.hs, ChatCommand; new, after APISetEncryptLocalFiles (:402)
  | APISetE2EVersion4 Bool -- /_e2e_v4 on|off
  | APIUpdateAddressKeySets -- /_update_address_keys

-- C/Controller.hs, ChatResponse (:859-860); codeUpgrade is new
  | CRContactCode {user :: User, contact :: Contact, connectionCode :: Text, codeUpgrade :: BoolDef}
  | CRGroupMemberCode {user :: User, groupInfo :: GroupInfo, member :: GroupMember, connectionCode :: Text, codeUpgrade :: BoolDef}

-- C/Controller.hs, ChatController; new, after subscriptionMode (:324): set by startChatController
    mainAppStarted :: TVar Bool,

-- C/Options.hs, CoreChatOpts (:60-82); new, after maintenance: --e2e-version-4
    e2eVersion4 :: Bool

-- L/Commands.hs, in processChatCommand; the result of master's version is the code alone (:3939-3940)
getConnectionCode :: ConnId -> CM (Text, Bool) -- the shown code and upgradeVersion4

-- L/Commands.hs, top level; new
startUpdateAddressKeySets :: CM' ()
```

`e2eVersion4` is applied in `newChatController` (`src/Simplex/Chat.hs:160-178`), before the chat starts:
`setE2EVersionSwitches smpAgent E2EVersionSwitches {version4On = e2eVersion4, refuseVersion3 = False}`;
the start step of R13 is run with it.
The option's help: "for testing: offer and choose end-to-end encryption version 4".
The apps set `False` (`C/Mobile.hs:293`) and send the command of section 4.

`codeUpgrade` is a `BoolDef` (`C/Types.hs:2329-2334`), read as `False` when omitted: the core of a linked desktop of
the first release decodes the responses of a mobile of an earlier release with the derived `FromJSON`
(`C/Controller.hs:1993`).

iOS, new and changed:

```swift
// I/SimpleXChat/AppGroup.swift; new, registered false in groupAppDefaults
public let GROUP_DEFAULT_E2E_VERSION_4 = "e2eVersion4"
public let e2eVersion4GroupDefault = BoolDefault(defaults: groupDefaults, forKey: GROUP_DEFAULT_E2E_VERSION_4)

// I/Shared/Model/AppAPITypes.swift, ChatCommand; new, after apiSetEncryptLocalFiles (:36)
case apiSetE2EVersion4(on: Bool) // "/_e2e_v4 \(onOff(on))"

// I/Shared/Model/AppAPITypes.swift, ChatResponse0 (:808-809); codeUpgrade is new
case contactCode(user: UserRef, contact: Contact, connectionCode: String, codeUpgrade: Bool)
case groupMemberCode(user: UserRef, groupInfo: GroupInfo, member: GroupMember, connectionCode: String, codeUpgrade: Bool)

// I/Shared/Model/SimpleXAPI.swift; the results of master's versions are pairs (:1027-1037)
func apiSetE2EVersion4(_ on: Bool) throws
func apiGetContactCode(_ contactId: Int64) async throws -> (Contact, String, Bool)
func apiGetGroupMemberCode(_ groupId: Int64, _ groupMemberId: Int64) async throws -> (GroupMember, String, Bool)

// I/Shared/Views/UserSettings/DeveloperView.swift; new, internal, at file scope
// apiSetE2EVersion4(on), then e2eVersion4GroupDefault.set(on); an error logged and shown by showErrorAlert
func setE2EVersion4(_ on: Bool)

// I/Shared/Views/Chat/VerifyCodeView.swift; new property, after verificationText
var upgrade: (() -> Void)? = nil

// I/SimpleX NSE/NSEAPITypes.swift, I/SimpleX SE/ShareAPI.swift; new, as apiSetEncryptLocalFiles in each
case apiSetE2EVersion4(on: Bool)
func apiSetE2EVersion4(_ on: Bool) throws // NotificationService.swift, ShareAPI.swift
```

Kotlin, new and changed:

```kotlin
// K/model/SimpleXAPI.kt, AppPreferences; new, as confirmDBUpgrades (:235, :518)
val e2eVersion4 = mkBoolPreference(SHARED_PREFS_E2E_VERSION_4, false) // SHARED_PREFS_E2E_VERSION_4 = "E2EVersion4"

// K/model/SimpleXAPI.kt; the results of master's versions are pairs (:1649-1661)
suspend fun apiSetE2EVersion4(on: Boolean) // sendCommandOkResp, as apiSetEncryptLocalFiles (:1171)
suspend fun apiGetContactCode(rh: Long?, contactId: Long): Triple<Contact, String, Boolean>?
suspend fun apiGetGroupMemberCode(rh: Long?, groupId: Long, groupMemberId: Long): Triple<GroupMember, String, Boolean>?
class ApiSetE2EVersion4(val on: Boolean): CC() // "/_e2e_v4 ${onOff(on)}", cmdType "apiSetE2EVersion4"

// K/model/SimpleXAPI.kt, CR (:6942-6943); codeUpgrade is new, false when omitted
class ContactCode(val user: UserRef, val contact: Contact, val connectionCode: String, val codeUpgrade: Boolean = false): CR()
class GroupMemberCode(val user: UserRef, val groupInfo: GroupInfo, val member: GroupMember, val connectionCode: String, val codeUpgrade: Boolean = false): CR()

// K/views/chat/VerifyCodeView.kt; upgrade is new, last
fun VerifyCodeView(displayName: String, connectionCode: String?, connectionVerified: Boolean, verify: ..., close: () -> Unit,
  verifyDescription: StringResource = MR.strings.to_verify_compare, upgrade: (() -> Unit)? = null)

// K/views/chat/ChatInfoView.kt; codeUpgrade is new, after connectionCode
fun ChatInfoView(..., connectionCode: String?, codeUpgrade: Boolean, close: () -> Unit, onSearchClicked: () -> Unit)
fun showUpgradeSecurityCodeAlert(upgrade: () -> Unit) // new, beside showSyncConnectionForceAlert (:1426-1434)

// K/views/chat/group/GroupMemberInfoView.kt; codeUpgrade is new, after connectionCode
fun GroupMemberInfoView(..., connectionCode: State<String?>, codeUpgrade: State<Boolean>, connectionLoaded: State<Boolean>, ...)
```

The core of a linked desktop of an earlier release decodes the responses of a mobile of the first release into its own
`ChatResponse` (`C/Remote/Protocol.hs:144-147`), so `codeUpgrade` is dropped there.

## 2. State machines

The shown code and the action, by the result of `getConnectionVerifyCodes` (simplexmq `Agent.hs:631-637`):
`codeTranscript` of its `verifyCodes`, and its `upgradeVersion4`, set only without `codeTranscript` (library R12):

| Connection | `codeTranscript` | `upgradeVersion4` | Shown code (R1) | `codeUpgrade` (R8) |
|---|---|---|---|---|
| version 4 | `Just t` | `False` | `verificationCode t` | `false` |
| version 3, this agent with version 4 on, the other agent's last header maximum at least 4 | `Nothing` | `True` | `verificationCode codeAD` | `true` |
| version 3, other cases | `Nothing` | `False` | `verificationCode codeAD` | `false` |
| member of a group with chat relays | not read | not read | `channelMemberCode` (`L/Commands.hs:3941-3945`) | `false` |

The verification of a connection is kept as on master: a verified code that differs from the shown code is cleared by
`APIGetContactCode` and `APIGetGroupMemberCode` (`L/Commands.hs:2105-2143`), and on `RSYNC RSAgreed` the code of a
verified connection is cleared and "security code changed" is added (`L/Subscriber.hs:720-729`, `:1227-1238`).
The shown code of a version-3 connection is `codeAD` before and after the update, so verifications made before it are
kept (R5). Transitions: part 1, section 6.

The step of R13, `APIUpdateAddressKeySets`, and its triggers:

```
APIUpdateAddressKeySets:
  for each user of getUsers:                             -- an error of one user: eToView, then the next user
    withUserProfileLock "updateAddressKeySets":
      user = getUser userId                              -- read again under the lock
      ucl  = getUserAddress user                         -- without an address: the next user
      conn = getUserAddressConnection user
      when addressKeySetOutdated conn:                   -- library: False without key sets
        setMyAddressData False Nothing user ucl          -- same link; profile, settings and welcome message of now
  ok

startUpdateAddressKeySets:                               -- in a new thread
  waitChatStartedAndActivated
  processChatCommand cxt NRMBackground APIUpdateAddressKeySets

triggers:
  startChatController mainApp                            -> mainAppStarted := mainApp;
                                                            with mainApp: startUpdateAddressKeySets (R13, R14)
  APISetE2EVersion4 on                                   -> setE2EVersionSwitches;
                                                            when chatStarted && mainAppStarted: startUpdateAddressKeySets
```

`setMyAddressData` (`L/Commands.hs:4265-4280`) is a function of `processChatCommand`, with `contactShortLinkData` and
`relayShortLinkData` (`:5021-5030`), so the step is a command of the core, run on both triggers and open to testers.
`APIAddMyAddressShortLink` is limited to the active user (`withUserId'`, `L/Internal.hs:3525-3528`), while the step
is run for every user. The profile lock, taken by profile updates (`L/Commands.hs:1680`) and, with this change, by
`APISetAddressSettings` (`:2623`), is held for the step, so link data of a profile update, of a change of address
settings and of the step are published in order.
The extensions send the setting before each start and each activation of the chat, so that a change in the app is
used by them from their next activation (R16): the notification extension before `/_start main=off`
(`I/SimpleX NSE/NotificationService.swift:923-929`) and before `apiActivateChat` (`:952-963`), the share extension
before `apiStartChat` and before `apiActivateChat` (`I/SimpleX SE/ShareModel.swift:182-195`). The extensions start the
chat with `main=off`, so `mainAppStarted` is false in them, and the step is run by the main app only (R14);
`chatStarted` alone is true in a suspended extension (`L/Internal.hs:3538-3539`; `APISuspendChat`,
`L/Commands.hs:639-644`, keeps `agentAsync`).

## 3. Flows

"Upgrade security code" (R7, R8; U9):

```mermaid
sequenceDiagram
  participant P as Person
  participant A as App
  participant C as Core
  participant G as Agent
  participant H as Contact's agent
  P->>A: contact info, Verify security code
  A->>C: /_get code @id
  C->>G: getConnectionVerifyCodes
  G-->>C: codeAD, codeTranscript Nothing, upgradeVersion4 True
  C-->>A: contactCode: current code, codeUpgrade true
  A->>P: Upgrade security code, above Scan code and Mark verified
  P->>A: tap, then Upgrade in the alert
  A->>C: /_sync @id force=on
  C->>G: synchronizeRatchet force
  G->>H: ratchet key message, maximum 4
  H-->>G: ratchet key message, maximum 4
  Note over G,H: renegotiated at version 4 (library R14)
  G-->>C: RSYNC RSAgreed
  C->>C: verified code cleared, security code changed
  P->>A: Verify security code
  C-->>A: transcript code, codeUpgrade false
```

The member's flow is the same with `/_get code #<groupId> <memberId>` and `/_sync #<groupId> <memberId> force=on`.

The option and the start (R13, R14, R16):

```mermaid
sequenceDiagram
  participant A as App, terminal or bot
  participant C as Core
  participant G as Agent
  participant S as SMP router
  A->>C: /_e2e_v4 on|off (apps: before each start and activation, and from Developer tools; terminal and bots: --e2e-version-4 at start)
  C->>G: setE2EVersionSwitches
  A->>C: /_start main=on (terminal and bots: startChatController)
  C->>C: new thread: waitChatStartedAndActivated
  loop each user with an address
    C->>G: addressKeySetOutdated
    opt outdated
      C->>G: setConnShortLink, initial keys Nothing
      G->>S: link data with the key set of the offered range
      S-->>G: OK
      G->>G: key set recorded as published
    end
  end
```

## 4. Protocol and API

The chat protocol is unchanged. Core API:

| Command or response | Change |
|---|---|
| `/_e2e_v4 on\|off`, `APISetE2EVersion4` | new: the agent's switches are set to `E2EVersionSwitches {version4On, refuseVersion3 = False}` (Q5 a); while a chat started as the main app runs, the step of R13 is started; `ok`; refused from a linked desktop (`allowRemoteCommand`, as `APISetEncryptLocalFiles`, `C/Controller.hs:763`) |
| `/_update_address_keys`, `APIUpdateAddressKeySets` | new: the step of R13, for all users; `ok`; refused from a linked desktop |
| `/_get code @<id>`, `/_get code #<g> <m>` | `contactCode`, `groupMemberCode`: `connectionCode` is the transcript code of a version-4 connection; `codeUpgrade` new |
| `/_verify code ...`, `/code`, `/verify` | compared with the shown code; output unchanged |
| `/_sync @<id> force=on`, `/_sync #<g> <m> force=on` | unchanged; sent by "Upgrade security code" |

Both commands are added to `undocumentedCommands` (`bots/src/API/Docs/Commands.hs:361-522`); `CRContactCode` and
`CRGroupMemberCode` are in `undocumentedResponses` (`bots/src/API/Docs/Responses.hs:165`, `:181`), so the generated
docs and types are unchanged.

Library interfaces used, from the commits of simplexmq#2169:

| Interface | Commit | Use |
|---|---|---|
| `getConnectionVerifyCodes :: AgentClient -> ConnId -> AE ConnVerifyCodesInfo` and `getConnectionsVerifyCodes :: AgentClient -> [ConnId] -> AE (Map ConnId ConnVerifyCodesInfo)` (`Agent.hs:631-637`); `ConnVerifyCodesInfo {verifyCodes :: ConnVerifyCodes, upgradeVersion4 :: Bool}`, `ConnVerifyCodes {codeAD, codePQ, codeTranscript}` (`Agent/Protocol.hs:1425-1435`) | 2; the flag beside the codes since 9fdd793ff | the shown code, `codeUpgrade`, and `codeAD` for the bindings |
| `setE2EVersionSwitches :: AgentClient -> E2EVersionSwitches -> IO ()` (`Agent.hs:664-665`) | 3; `refuseVersion3` in 6 | the option |
| `synchronizeRatchet`, unchanged signature | 4: renegotiation at the lower maximum | "Upgrade security code" |
| `addressKeySetOutdated :: AgentClient -> ConnId -> AE Bool` | 5 | the step of R13 |
| `setConnShortLink`, unchanged signature: with initial keys `Nothing`, a new key set when the newest one's range differs from the offered range, its KEM key as the newest one's; an address without key sets kept without them | 5 | the step of R13 |

The behaviour of `setConnShortLink` with `Nothing` in the last row is a condition on commit 5: on master, the current
key set is kept with `Nothing` (simplexmq `Agent.hs:1200-1205`).

## 5. Database

Unchanged in simplex-chat. The verified code is stored as the text of the shown code, as today (R15). The agent's
migration is the library's (library section 5).

## 6. Changes by module

### Core

| File | Function | Change |
|---|---|---|
| `C/Controller.hs` | `ChatCommand`, `ChatResponse`, `ChatController`, `allowRemoteCommand` (:753) | section 1; both commands `False` in `allowRemoteCommand` |
| `src/Simplex/Chat.hs` | `newChatController` (:160-178), `mkChatController` (:180-) | `mainAppStarted <- newTVarIO False`, beside `subscriptionMode` (:188); the switches of `e2eVersion4` set on `smpAgent` (section 1) |
| `C/Options.hs` | `CoreChatOpts` (:60-82), `coreChatOptsP` (:102-) | `e2eVersion4`, a `switch` with `long "e2e-version-4"`, after `maintenance` (:344-349), and in the record (:350-) |
| `C/Mobile.hs` | `CoreChatOpts` (:293-316) | `e2eVersion4 = False` |
| `L/Commands.hs` | `getConnectionCode` (:3939-3940) | section 1: `(verificationCode $ fromMaybe codeAD codeTranscript, upgradeVersion4)` of one `getConnectionVerifyCodes` call, from `ConnVerifyCodesInfo {verifyCodes = ConnVerifyCodes {codeAD, codeTranscript}, upgradeVersion4}` |
| | `shareChatBinding` (:5003) | `(CBDirect,) . codeAD . verifyCodes <$> ...`; the binding unchanged |
| | `APIGetContactCode` (:2105-2118) | `(code, upgrade) <- getConnectionCode ...`; `CRContactCode user ct' code (BoolDef upgrade)` |
| | `APIGetGroupMemberCode` (:2119-2143) | connections: as `APIGetContactCode`; groups with chat relays: `BoolDef False` |
| | `verifyConnectionCode` (:3946-3955) | the code of the pair |
| | `APISetE2EVersion4` | new, after `APISetEncryptLocalFiles` (:676): `lift $ withAgent' (`setE2EVersionSwitches` E2EVersionSwitches {version4On = on, refuseVersion3 = False})`, then `whenM (lift $ (&&) <$> chatStarted <*> chatReadVar' mainAppStarted) $ lift startUpdateAddressKeySets`, then `ok_` |
| | `APIUpdateAddressKeySets` | new, after `APIRotateAddressRatchetKeys` (:2611-2612): section 2 |
| | `APISetAddressSettings` (:2623) | under `withUserProfileLock "setAddressSettings"`, as `APISetProfileAddress` (:2613) |
| | `startUpdateAddressKeySets` | new, top level, section 2: `void . forkIO . void . runExceptT`, as the thread of `startFilesToReceive` (:282) |
| | `startChatController` (:251-292) | `chatWriteVar' mainAppStarted mainApp` beside `subscriptionMode` (:256); `startUpdateAddressKeySets` in the `mainApp` branch (:279-290) |
| | `chatCommandP` | `"/_e2e_v4 " *> (APISetE2EVersion4 <$> onOffP)` after `/_files_encrypt` (:6939); `"/_update_address_keys" $> APIUpdateAddressKeySets` after `/_rotate_address_keys` (:7234) |
| `L/Subscriber.hs` | `newContentMessage` (:1993) | `codeAD . verifyCodes <$> ...`; the binding unchanged |
| `L/Internal.hs` | `directChatBinding` (:2441) | `encodeChatBinding CBDirect . codeAD . verifyCodes <$> ...`; the binding unchanged |
| | `connsPresHeaders` (:2355) | `M.map (directPresHeader . CRBRatchet . verifyCodes)`; the binding unchanged |
| `C/View.hs` | `CRContactCode`, `CRGroupMemberCode` (:160-161) | the new field matched with `_` |
| `bots/src/API/Docs/Commands.hs` | `undocumentedCommands` | `"APISetE2EVersion4"`, `"APIUpdateAddressKeySets"`, in alphabetical order |
| `cabal.project`, `scripts/nix/sha256map.nix` | simplexmq | the head of #2169 while the pull request is a draft, from the fork's location; the merge commit of simplexmq#2169 before the merge; the Nix hash from the Nix job's mismatch report; simplexmq master adopted before, in a separate change unless it is adopted on simplex-chat master by then (section 8, step 1) |

### iOS

| File | Function | Change |
|---|---|---|
| `I/SimpleXChat/AppGroup.swift` | defaults (:63-111, :280) | section 1 |
| `I/Shared/Model/AppAPITypes.swift` | `ChatCommand` (:36, :240, :465), `ChatResponse0` (:808-809, :843-844, :882-883) | section 1; `details` with `codeUpgrade` |
| `I/Shared/Model/SimpleXAPI.swift` | `apiSetE2EVersion4` | new, `sendCommandOkRespSync`, as `apiSetEncryptLocalFiles` (:393-395) |
| | `apiGetContactCode`, `apiGetGroupMemberCode` (:1027-1037) | section 1 |
| | `initializeChat` (:2380-2422) | `try apiSetE2EVersion4(e2eVersion4GroupDefault.get())` after `apiSetEncryptLocalFiles` (:2393) |
| `I/Shared/Views/Chat/VerifyCodeView.swift` | `verifyCodeView` (:27-92) | with `upgrade`, the first row of the actions section (:51-78), above "Clear verification" or "Scan code": `Label("Upgrade security code", systemImage: "arrow.up.circle")`; on a tap, `showUpgradeAlert` is set, for an alert on that row: "Upgrade security code?", its text, `.default(Text("Upgrade"), action: upgrade)` and `.cancel()` |
| | `VerifyCodeView_Upgrade_Previews` | new: the preview of master with `upgrade: {}` |
| `I/Shared/Views/Chat/ChatInfoView.swift` | state (:103-113), `onAppear` (:313-328) | `@State private var codeUpgrade = false`, set from the third value of `apiGetContactCode` |
| | `syncContactConnectionForce` | new private function, with the body of the alert's action (:337-343); the alert's action is a call of it |
| | `verifyCodeButton` (:446-474) | `upgrade: codeUpgrade ? syncContactConnectionForce : nil` |
| `I/Shared/Views/Chat/Group/GroupMemberInfoView.swift` | state (:24-26), `task` (:300-309) | `@State private var codeUpgrade = false`, set from the third value of `apiGetGroupMemberCode`; `(member, nil, false)` without a code |
| | `verifyCodeButton` (:580-614) | `upgrade: codeUpgrade ? { syncMemberConnection(force: true) } : nil` (:812-828) |
| `I/Shared/Views/UserSettings/DeveloperView.swift` | `body`, the section "Developer options" (:56-69) | the last row of the section: `Toggle("Use encryption version 4", isOn: $e2eVersion4)` in `settingsRow("lock.shield", ...)`, of `@AppStorage(GROUP_DEFAULT_E2E_VERSION_4, store: groupDefaults)`; the note of Q5 a as the section's footer; on change, `setE2EVersion4`; the view's state as on master (:13-17) |
| | `setE2EVersion4`, beside `hintDefaultsUnchanged` (:105) | section 1; the error logged and shown by `showErrorAlert` (`ChatListNavLink.swift:779-787`) with the title "Error changing setting" of `DatabaseView.swift:619`, as in `syncContactConnection` (`ChatInfoView.swift:727-741`); the switch keeps its value, as with `setEncryptLocalFiles` (`PrivacySettings.swift:348-356`); reached by the unit test through `@testable import SimpleX` |
| `I/SimpleX NSE/NSEAPITypes.swift`, `NotificationService.swift` | `doStartChat` (:906-949), `activateChat` (:952-963) | section 1; `try apiSetE2EVersion4(e2eVersion4GroupDefault.get())` after `apiSetEncryptLocalFiles` (:923), before `apiStartChat` (:929); before `apiActivateChat` (:956), its error logged |
| `I/SimpleX SE/ShareAPI.swift`, `ShareModel.swift` | `initChat` (:180-202) | section 1; `try apiSetE2EVersion4(e2eVersion4GroupDefault.get())` before `apiActivateChat` (:183) and before `apiStartChat` (:195), as the share extension encrypts the messages it sends |
| `I/SimpleX Snapshots/SnapshotTests.swift` | `previewScenes()` (:1028-1226) | `VerifyCodeView_Upgrade_Previews` with `device: true`; `DeveloperView_DeveloperOptions_Previews`, new: `DeveloperView` with `.defaultAppStorage` of a `UserDefaults` suite in which `DEFAULT_DEVELOPER_TOOLS` is true, as `TerminalDeletedRoundness_Previews` (:1442-1449) |

### Kotlin

| File | Function | Change |
|---|---|---|
| `K/model/SimpleXAPI.kt` | preference, commands, responses | section 1 |
| `K/platform/Core.kt` | `initChatController` | `controller.apiSetE2EVersion4(controller.appPrefs.e2eVersion4.get())` after `apiSetEncryptLocalFiles` (:154) |
| `K/views/chat/VerifyCodeView.kt` | `VerifyCodeLayout` (:55-131) | with `upgrade`, a centred row above the buttons (:101-128): `SimpleButton(upgrade_security_code, ic_upgrade) { showUpgradeSecurityCodeAlert(upgrade) }` |
| | `PreviewVerifyCodeLayoutUpgrade` | new `@Preview` of `VerifyCodeLayout` with the row |
| `K/views/chat/ChatInfoView.kt` | `ChatInfoView` (:62-199) | section 1; `fun syncContactConnectionForce()`, the body of the confirmed action (:160-163), called by the alert and by `upgrade`; `verifyClicked` (:166-193): `upgrade = if (codeUpgrade) ({ close(); syncContactConnectionForce() }) else null` |
| | `showUpgradeSecurityCodeAlert` | new: `showAlertDialog` with `upgrade_security_code_question`, `upgrade_security_code_desc`, `upgrade_security_code_confirm`, not destructive |
| `K/views/chat/ChatView.kt` | `info` (:404-478), `showMemberInfo` (:522-554) | the code and its flag kept from the triple: `preloadedCodeUpgrade` beside `preloadedCode`, a `codeUpgrade` state beside `code`, passed to `ChatInfoView`; a `codeUpgrade` state beside `connectionCode`, passed to `GroupMemberInfoView` |
| `K/views/chat/group/GroupMemberInfoView.kt` | `syncMemberConnection` (:75-89) | a parameter `force`; called with `true` by the forced action (:203-219), whose body it replaces, and by `upgrade` |
| | `verifyClicked` (:220-250) | `upgrade = if (codeUpgrade.value) ({ close(); syncMemberConnection(force = true) }) else null` |
| `K/views/chat/group/GroupChatInfoView.kt`, `MemberSupportChatView.kt` | `showMemberInfo` (:128-151), `onTitleClick` (:78-101) | a `codeUpgrade` state beside `connectionCode`, set from the triple, passed to `GroupMemberInfoView` |
| `K/views/usersettings/DeveloperView.kt` | `DeveloperView`, the section "Developer options" (:42-64) | the last item of the section: `SettingsPreferenceItem(ic_security, use_e2e_version_4, appPrefs.e2eVersion4, onChange = { withBGApi { apiSetE2EVersion4(it) } })`, as the encryption of local files (`PrivacySettings.kt:167-169`); after the section, `SectionTextFooter(use_e2e_version_4_desc)` |
| `common/src/commonMain/moko-resources/base/strings.xml` | strings | `upgrade_security_code`, `upgrade_security_code_question`, `upgrade_security_code_desc`, `upgrade_security_code_confirm`, `use_e2e_version_4`, `use_e2e_version_4_desc` |
| `common/src/desktopTest/.../SnapshotTest.kt` | `previewScenes` (:67) | `PreviewVerifyCodeLayoutUpgrade` |
| `common/src/desktopTest/.../QRCodeTest.kt`, `ModerationTest.kt` | `ChatInfoView` (:82), `GroupMemberInfoView` (:1100-1110) | `codeUpgrade = false`, `codeUpgrade = remember { mutableStateOf(false) }` |

Texts, for the owner's confirmation with Q1 ("text to be decided"): "Upgrade security code"; "Upgrade security code?";
"The encryption of this connection will be renegotiated with version 4. You and your contact will get a new security
code to compare."; "Upgrade". The option's texts are those of Q5 a. The export of the iOS strings to the localizations
is left to the maintainers, as for the features of master.

### Tests and docs

| File | Change |
|---|---|
| `tests/ProtocolTests.hs` (:147-148) | `testE2ERatchetParams = E2ERatchetParamsUri (mkVersionRange (VersionE2E 3) (VersionE2E 3)) testDhPubKey testDhPubKey Nothing`, as `crAgentVRange` (:139). The fixture is built from `supportedE2EEncryptVRange`, which is 3..4 since library commit 3, while the test's JSON has `e2e=v%3D3` (:360, :369, :399, :402, :435, :438, :486, :489), parsed as 3..3 and checked in both directions by `#==#` (:199-202); it is the only use of `supportedE2EEncryptVRange` in compiled code of simplex-chat. |
| `tests/ChatClient.hs` (:343-350) | `testAgentCfgVPrev`: the commented `e2eEncryptVRange = prevRange supportedE2EEncryptVRange` (:348) restored, with `import Simplex.Messaging.Crypto.Ratchet (supportedE2EEncryptVRange)`, so that clients of the previous version accept 3..3, as earlier releases do |
| `tests/ChatClient.hs` (:217-) | `testCoreOpts`: `e2eVersion4 = False`; tests that start with version 4 on use `testCoreOpts {e2eVersion4 = True}` |
| `tests/ChatTests/Utils.hs` | `stableJSON` (:1111): `"connectionCode"` among the strings replaced by their key; `setE2EVersion4 :: HasCallStack => TestCC -> Bool -> IO ()`, the command and its `ok` |
| `tests/ChatTests/Direct.hs`, `Profiles.hs`, `Files.hs` | section 7 |
| `src/Simplex/Chat/Store/SQLite/Migrations/agent_query_plans.txt` | the queries of the library's agent, from the artifact `generated-files-<job>` |
| `tests/fixtures/api/codes/*.json` | written by the recording test in CI, committed from the run's patch |
| `scripts/ci/README.md` | `/security code recorded for the apps/` to tests/fixtures/api/codes, in the list of app fixtures |
| `docs/guide/privacy-security.md` | "Security code verification" (:26-52): the code of a connection made when both apps use encryption version 4 is computed over the whole setup, and the code of other connections is kept; with "Upgrade security code", when it is shown, the encryption is renegotiated, and both of you compare the new code |
| `docs/guide/making-connections.md` | "Active attacks on connection links" (:91): "doing so proves that the keys were not substituted, and, for a connection made with encryption version 4, that the whole setup, the link included, was not substituted"; the note on the code (:95): for a connection made with encryption version 4, the code is the SHA3-256 hash of the whole setup: keys, versions, the queues of the offer, and the post-quantum key and ciphertext when the setup has them |
| `I/spec/api.md` | `apiSetE2EVersion4` beside `apiSetEncryptLocalFiles` (:77); the results of `apiGetContactCode` (:282) and `apiGetGroupMemberCode` (:283) |
| `apps/multiplatform/spec/api.md` | `apiSetE2EVersion4` beside `apiSetEncryptLocalFiles` (:116); the result of `apiGetContactCode` (:205) |
| `apps/multiplatform/spec/client/chat-view.md` | the preload of `apiGetContactCode` (:437): the code and its flag |

## 7. Tests

| Rule | Test | Platform |
|---|---|---|
| R1, R2, R4 | "version 4 connection shows the transcript code": alice and bob with version 4 on, `connectUsers`; `/code` equal on both, and equal to `verificationCode` of `rc_verify_code_transcript` of each agent (`withCCAgentTransaction`, `Utils.hs:677-678`); `/verify` with it verifies | core, `Direct.hs`, "connection verification code" |
| R1, R3 | "version 4 on one side shows the current code": alice on, bob off: equal codes, `rc_verify_code_transcript` NULL on both; the same with bob of `testCfgVPrev` | core |
| R1 | "group member transcript code": `createGroup2` with version 4 on: member codes equal and transcript codes; `testChannelMemberSecurityCode` unchanged | core |
| R5, R11 | "codes kept when version 4 is turned off and on": the code and verification of a version-4 connection are kept after alice turns version 4 off, and those of a version-3 connection after both turn it on | core |
| R7, R8, R6 | "upgrade security code": a version-3 connection verified on both; both on; a message each way; alice `/sync bob force=on`; "security code changed" on both; equal transcript codes; `/i bob` not verified | core |
| R12 | "renegotiated with version 4 off": a version-4 connection; bob off; alice `/sync bob force=on`; `rc_verify_code_transcript` NULL on both; equal current codes | core |
| R9 | `testShareAddressViaChat`, `testUserBadgeBroadcast`, `testXFTPFileBadgeProof` run once more with version 4 on in every client: signatures verified, badges shown, files accepted, as with version 3 | core, `Profiles.hs`, `Files.hs` |
| R13, R16 | "address with the bundle published again when version 4 is turned on and off": `/ad pq_ratchet=on`; one key set, 3..3, published; `/_e2e_v4 on`; eventually a newest key set 3..4, published, the link of `/sa` unchanged; bob, on, connects by the short link: transcript codes; `/_e2e_v4 off`: a newest key set 3..3; cath, on, connects: current codes | core, `Profiles.hs`, "address key sets" |
| R13 | "address with the bundle published at a start without a record of publication": `published_at` set to NULL in the agent's database; after a restart, `published_at` set, the key sets' count unchanged | core |
| R13 | "address without the bundle unchanged by the option": `/ad`; `/_e2e_v4 on`; no key set in the agent's database | core |
| R14 | "extension does not publish": as `testSubscribeAppNSE` (`Direct.hs:2096-2128`): `published_at` NULL; the maintenance client sends `/_e2e_v4 on`, `/_start main=off`, then `/_app suspend 1`, `/_e2e_v4 off` and `/_app activate restore=off`, as a suspended extension; `published_at` NULL after 1 s; the main app's start sets it | core |
| R13, R16 | "startup option keeps version 4 on across restarts": alice with `testCoreOpts {e2eVersion4 = True}`, `/ad pq_ratchet=on`; after a restart with the option, the key sets' count is unchanged; bob, on, connects: transcript codes | core |
| R8, R16 | "security code recorded for the apps": `apiFixture` of `codes/contact-upgrade` (`/_get code @2` with `codeUpgrade` true: a version-3 connection, both on, a message each way), `codes/member-upgrade` (`/_get code #1 2`), `codes/contact-version4` (`/_get code @2` of a version-4 connection), `codes/e2e-version4` (`/_e2e_v4 on`) | core |
| R8 | `SecurityCodeTest`: on `codes/contact-upgrade`, the third value of `apiGetContactCode` is `true`; the row is shown in `VerifyCodeView` with `upgrade`; after a click and the alert's confirmation, `/_sync @2 force=on` is requested, left unanswered and checked with `assertRequested`; on `codes/contact-version4`, `false`, and the row is hidden | Kotlin desktopTest |
| R16 | `SecurityCodeTest`: on `codes/e2e-version4`, `DeveloperView` with `appPrefs.developerTools` set, restored in `@AfterTest` with `appPrefs.e2eVersion4`: the option's switch is in the section "Developer options"; after a click on it, `/_e2e_v4 on` is left unanswered and checked with `assertRequested`, as in the R8 row, and `appPrefs.e2eVersion4` is true | Kotlin desktopTest |
| R8, R16 | `SecurityCodeTests` (new, added to project.pbxproj): `apiGetContactCode` and `apiGetGroupMemberCode` on the recordings; `/_sync @2 force=on` requested by `syncContactConnection(contact, force: true)`; answered: on `codes/e2e-version4`, `setE2EVersion4(true)`: `requests()` empty, no alert shown, `e2eVersion4GroupDefault` true; unanswered: `recorded("codes/e2e-version4", unanswered: ["/_e2e_v4 on"])`, `setE2EVersion4(true)`: `assertRequested(["/_e2e_v4 on"])` (`NameAlertsTests.swift:324-328`), an alert shown, `e2eVersion4GroupDefault` false; each case a test, `e2eVersion4GroupDefault` restored in `tearDown`; the switch rendered by `DeveloperView_DeveloperOptions_Previews` (section 6) | iOS SimpleX Unit Tests |
| R8, R16 | previews of section 6, their references taken from the renders of the CI runs: `desktop-snapshots` of the Linux apps job, `ios-snapshots` of the macOS job; the references of master unchanged | both |
| - | `/SimpleX chat protocol/` with the fixture of section 6 | core |

The NSE and the share extension send one command more before each start and activation; the extensions' start is
checked by the core test of R14 and by the `ios-sim` smoke test.

## 8. Order of work

```mermaid
flowchart LR
  L["simplexmq#2169: library commits 1-7"] --> P["1 simplexmq pin, protocol test fixture, agent query plans"]
  M["separate change: simplexmq master adopted"] --> P
  P --> K["2 core: codes, option, step of R13, tests, app fixtures"]
  K --> A["3 apps: iOS and Kotlin, unit tests, previews"]
  A --> D["4 snapshots, guide, app specs, CI guide"]
  D --> W["5 ios-sim, desktop-linux, android-emu"]
```

1. On a working branch of the fork, `ep/security-code-v4-code`, after the library change is complete: the pin of
   section 6, with `. verifyCodes` at the five reads of the codes (`L/Commands.hs:3940`, `:5003`;
   `L/Internal.hs:2355`, `:2441`; `L/Subscriber.hs:1993`), `getConnectionCode` still returning `codeAD`;
   `ProtocolTests.hs` and `testAgentCfgVPrev`; the reduced build by dispatch with `/`, as every connection is set up
   by the changed library; `agent_query_plans.txt` from the run's artifact.
   Step 1 starts from simplex-chat with simplexmq master adopted, as simplexmq master is merged into simplexmq#2169.
   Unless it is adopted on simplex-chat master by then, it is adopted first in a separate simplex-chat change:
   the pin moved to simplexmq master; `queue` of `ProtocolTests.hs` (:125-127) with the range 1..4;
   `testAgentCfgV1` (`ChatClient.hs:353-355`) at SMP client version 3, the lowest supported;
   the tests adapted to the order of events of simplexmq#2162 and #2164;
   `agent_query_plans.txt` from the run's artifact.
2. The core of sections 1, 2 and 6, `getConnectionCode` returning the pair of section 1, with the core tests of
   section 7; the fixtures of `codes/` from the run's patch.
3. The apps of section 6 with the Kotlin and iOS tests.
4. The snapshot references recorded by CI; the guide, the app specs and the CI guide.
5. One run each of `ios-sim`, `desktop-linux` and `android-emu` on the head commit, with the app uploaded.

Each step is committed with its tests and run in the fork's reduced build; the complete change is pushed to #8648.
