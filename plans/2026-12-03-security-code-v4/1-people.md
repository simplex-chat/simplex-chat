# Verified handshake: the security code of version-4 connections, the apps

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

This plan is the apps part (simplex-chat) of the verified handshake. The messaging library part (simplexmq) has its own plan, the library plan: end-to-end encryption version 4, in which the keys of a connection, and its security code, are derived from the whole setup. In this plan: what the apps show, what is bound to which code, the publication of addresses at each start of the app, and the option in Developer tools. Both parts are built and tested as one change, and parts of it are turned on in later releases (D8).

What two people see when they compare security codes:

![What two people see when they compare security codes](images/1-01-codes-by-pair.svg)

Words used in this plan:
- Agent: the messaging library inside each app. It sets up connections, encrypts messages and computes the codes.
- Encryption of a connection: the keys that the two apps create for a connection in a setup, the exchange in which they agree on them. A renegotiation is a new setup for a working connection, with "Fix connection" or in Chat console.
- Offer and choice: in a setup, one app offers its versions and keys, in a link, an address or an invitation, and the other app chooses a version; in a renegotiation, each app does both (library plan).
- Version 3: today's end-to-end encryption. Version 4: the verified handshake of the library plan. A version-3 connection is one whose encryption was created with version 3, and a version-4 connection one whose encryption was created with version 4.
- Current code: the security code that the apps show today. Every connection has it.
- Transcript code: the code of a version-4 connection, computed over its whole setup: its keys, its versions, the queues of its offer, and its post-quantum key and ciphertext when it has them.
- Version 4 on: an app that offers and chooses version 4. It is off in the first release, unless it is turned on with the option in Developer tools; in the release in which version 4 is turned on, it is on in every app. Version 4 is used when the offer and the choice are both made by apps with version 4 on (library plan R9).
- First release: the release that contains all of this change; earlier release: a release before it. Return: the installation of an earlier release in place of a later one.
- Developer tools: the settings screen "Developer tools" of the Android and desktop apps; in the iOS app, the screen "Developer", opened from the app version row of the settings.
- Main app: the iOS, Android and desktop apps, the terminal app and bots; not the iOS notification and share extensions.
- Address with the bundle: a user address whose link data has a key set, the keys and version range with which the person who connects encrypts the request from its first message (library plan R15). A key set can have a KEM key, the post-quantum key (sntrup761) of the address. Today, the core adds the bundle only on a command: the option `pq_ratchet` of the address commands, or `/_rotate_address_keys`; the address of the store service is made with it.

The related changes of the post-quantum program: post-quantum contact addresses, with the bundle for every user address (the addresses plan); post-quantum groups (the groups plan).

## 1. Problem

People compare security codes to make sure that both devices of a connection have one and the same setup. The code of a version-4 connection is computed over the whole setup that each device received: its keys, its versions, the queues of its offer, and its post-quantum key and ciphertext when it has them (R4). People with apps of different releases still need to verify each other, and to have their badges and signed chat links accepted; these are bound to the code.

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | Two people compare their security codes; the offer and the choice of their encryption were both made by apps with version 4 on | With equal codes, they confirm the whole setup of their connection: its keys, versions and the queues of its offer, and its post-quantum keys when the setup has them |
| U2 | A person whose contact or group member uses an app with version 4 off, or of an earlier release, compares codes | Both apps show the same code, and they verify each other as today |
| U3 | A person who verified contacts or group members before the update | They stay verified after the update, without any step |
| U4 | People who exchange badges, shared chat links with owner signatures, or large files with badges, between apps of different releases | Badges and signatures are accepted as today |
| U5 | A person whose verified contact or member gets new encryption, by a renegotiation or by a new connection through a group | Sees "security code changed", and verifies the code of the new encryption |
| U6 | The owner of an address with the bundle, a bot's included, and a person who connects to it through its link data published with version 4 on, both apps with version 4 on | Their connection is version 4, and both apps show its transcript code, also when the address was made earlier; the owner takes no step, and the link and the published profile are kept |
| U7 | A person who returns to an earlier release | Keeps every version-3 connection with its code and verification (library plan U8) |
| U8 | A tester who turns version 4 on in Developer tools of the first release | New connections and repairs with apps that also have version 4 on are made with version 4, and both apps show the transcript code; when the option is turned off, every connection and its code are kept |
| U9 | Two people with an existing version-3 connection, both apps with version 4 on | One of them taps "Upgrade security code" on the security code screen; the connection is renegotiated at version 4, and both apps show its transcript code; when the connection was verified, both see "security code changed" and verify the new code |

## 3. Product surface

| Connection | Code on both apps | Verification |
|---|---|---|
| Made with an offer or a choice made with version 4 off | current code | kept on an update |
| Made with the offer and the choice made with version 4 on | transcript code | made on the transcript code |
| Renegotiated when either app has version 4 off | current code, new | when verified: cleared, with "security code changed" |
| Renegotiated when both apps have version 4 on | transcript code, new | when verified: cleared, with "security code changed" |
| A version-3 connection upgraded with "Upgrade security code", both apps with version 4 on | transcript code, new | when verified: cleared, with "security code changed" |
| An existing contact, connected again through a group member's invitation | the code of the new connection, as in the rows above | when verified: cleared; "security code changed" in every case |

Where the change is shown:
- Security code screen of a contact or a group member, in the iOS, Android and desktop apps: for a version-4 connection, the digits and the QR code are those of the transcript code; the layout is kept (Q2).
- Security code screen of a version-3 connection: the action "Upgrade security code" (R8; Q1, recommended b), shown when this app has version 4 on and the contact's app sends version 4 as its maximum, and hidden while version 4 is off. On the right of the mockup, option b of Q1:

![Security code screen: today, and options b of Q1 and Q2](images/1-02-code-screen-options.svg)

- Terminal app: the same code is shown by `/code` and checked by `/verify`.
- Developer tools, in the first release: version 4 is turned on with an option, for testing (R16). Its place and text, options a, recommended, and b of Q5, on the iOS screen:

![Developer tools: the option of version 4](images/1-03-developer-option.svg)

- User guide: both codes are described in making-connections.md and privacy-security.md.
- Addresses with the bundle, in the apps, the terminal app and bots: published once more at a start of the main app, and when the option is changed, when the version range of the newest key set differs from the range that the agent offers, or when that key set has no record of publication. The link, the QR code, the profile, the settings and the welcome message are kept (R13, R14).

Kept as they are:
- "security code changed" in the conversation: after a renegotiation of a verified connection, and after an existing contact is connected again through a group member's invitation.
- Badges, owner signatures of shared chat links, badges of large files.
- Codes of members of groups with chat relays, computed from member keys.
- Session codes of linked desktops.

## 4. Flows

```mermaid
flowchart LR
  info["Contact or member info"] --> verify["Verify security code"]
  verify --> screen["Security code screen:<br/>the code of this connection"]
  screen --> scan["Scan code"]
  screen --> mark["Mark verified"]
  scan --> verified["Verified"]
  mark --> verified
  screen -->|"version-3 connection,<br/>both apps with version 4 on"| upgrade["Upgrade security code"]
  upgrade --> reneg
  reneg["New encryption:<br/>Upgrade security code, Fix connection, /sync,<br/>or a group member's invitation"] --> item["Conversation:<br/>security code changed"]
  item --> info
```

- U1, U2: today's screens, with the code of the connection (R1).
- U3: after the update, contacts and members verified before it are shown as verified.
- U4: badges and signatures are shown as today.
- U5: from "security code changed" to the verification of the new code.
- U9: from the security code screen of a version-3 connection, "Upgrade security code", then "security code changed" and the verification of the transcript code.

An address with the bundle at a start of the main app, or when the option is changed (U6):

```mermaid
flowchart LR
  start["Start of the main app:<br/>iOS, Android or desktop app,<br/>terminal app or bot;<br/>or the option changed"] --> cmp{"Version range of the newest key set<br/>differs from the range<br/>that the agent offers?"}
  cmp -->|"yes"| pubNew["Published once more<br/>with a new key set (library plan R15)"]
  cmp -->|"no"| rec{"Newest key set recorded<br/>as published?"}
  rec -->|"yes"| keep["Address kept as published"]
  rec -->|"no"| pubSame["Published once more<br/>with the newest key set"]
  pubNew --> res{"Link data accepted<br/>by the server?"}
  pubSame --> res
  res -.->|"no: earlier key sets are kept in use;<br/>repeated at the next start"| start
  res -->|"yes"| req["Key set recorded as published;<br/>same link, profile, settings and welcome message;<br/>requests made with it: version 4 when it was published<br/>with version 4 on and both apps have version 4 on,<br/>with the transcript code (R1; library plan R9, R15)"]
```

- U6: at the first start of the first release, and when version 4 is turned on or off, addresses with the bundle are published once more, with no step (R13, R14).
- U8: the tester turns the option on in Developer tools; new connections and repairs with apps that have version 4 on are made with version 4; addresses with the bundle are published once more (R13, R16).

## 5. Principles and rules

The threat model is the one of the library plan (D7). In it, the whole setup of a version-4 connection is confirmed by equal transcript codes on two devices (R4).

| | Principle |
|---|---|
| P1 | Both devices of a connection show the same kind of code, in every release that includes this change, from the first release (D4, D5, D8). |
| P2 | Codes and verifications are kept on an app update (D6). |
| P3 | Everything bound to the security code is accepted between apps of all releases (D5). |

| | Rule |
|---|---|
| R1 (U1, U2) | **Which code is shown.** For a contact, or a member of a group without chat relays, the app shows the transcript code of a version-4 connection and the current code of every other connection (D4). The agent computes both codes (library plan R12). |
| R2 (U1, U2) | **One kind of code on both devices.** Both devices create the encryption of a connection with one version, so both apps show the same kind of code (D4, D5; library plan). |
| R3 (U2) | **Version 4 off.** An app with version 4 off, or of an earlier release, offers and chooses version 3 (library plan), and both apps show the current code of a version-3 connection (D5). |
| R4 (U1) | **What is covered by the transcript code.** The transcript code is computed over the whole setup that each device received: its keys, its versions, the queues of its offer, and its post-quantum key and ciphertext when it has them (library plan). |
| R5 (U3, U7) | **Existing connections kept.** The encryption and the current code of existing connections are kept, and verifications made before the update stay valid (D6). |
| R6 (U3, U5) | **When a code is changed.** A code is changed only by new encryption: a renegotiation, or a new connection with an existing contact. When the version of existing encryption is raised (library plan), its code is kept (D6). |
| R7 (U5) | **Security code changed.** After a renegotiation of a verified connection, and after an existing contact is connected again through a group member's invitation, the app clears the verification and adds "security code changed" to the conversation, as today (D6). |
| R8 (U3, U5, U9) | **Upgrade security code.** On the security code screen of a version-3 connection, the app shows the action "Upgrade security code" (text to be decided) when this app has version 4 on and the contact's app sends version 4 as its maximum, as the agent returns with the codes (library plan R12). On a tap, the app renegotiates working encryption; the transcript code is shown after the new encryption, with "security code changed" when the connection was verified (R7). The action is built in the first release and hidden while version 4 is off. An existing connection is moved to version 4 only by new encryption that a user starts: this action, "Fix connection" or Chat console (D6, D10; Q1, recommended b). |
| R9 (U4) | **Bindings kept.** The bindings of badge presentations, owner signatures of shared chat links and badges of large files are kept as today in every connection: to the current code, and, for a badge in an address request sent through the requester's invitation, to the code of that request (D5; Q4, recommended). |
| R10 (U1, U2) | **Form of the code.** The transcript code is shown in the form and length of the current code: up to 78 digits in groups of five, and a QR code of the same text. The screen, "Scan code" (iOS and Android) and "Mark verified" are kept (Q2, recommended; library plan). |
| R11 (U1, U2, U8) | **Every version-4 connection.** Apps of the first release and later show the transcript code of every version-4 connection they hold, also with version 4 off (D5, D8). |
| R12 (U5, U8) | **Renegotiated with version 4 off.** A version-4 connection renegotiated while one of the two apps has version 4 off is given version-3 encryption, and both apps show its current code (library plan). |
| R13 (U6, U8) | **Addresses published at a start.** At each start of the main app, and when the option of version 4 is changed, a link is published once more with a new key set when the version range of its newest key set differs from the range that the agent offers, and otherwise with its newest key set when that key set has no record of publication. A failed update is thus repeated at the next start, with the same key set while the range that the agent offers is unchanged. A new key set has a KEM key when the newest key set before it has one (library plan R15). In this change, the links are the addresses with the bundle; the link, the published profile, settings and welcome message are kept. A request made with an earlier key set, also through a full link, is answered while that key set is kept with the address: each key set is kept until three newer ones are recorded as published (library plan R15), and the key sets of full links as decided in the library plan's Q7. It is answered while that key set has, up to the requesting app's maximum version, the versions of the newest key set recorded as published, and a KEM key when the newest has one (library plan R4). |
| R14 (U6) | **Where addresses are published.** R13 is applied in the iOS, Android and desktop apps, the terminal app and bots. Nothing is published by the iOS notification and share extensions. |
| R15 (U3, U7) | **Verified code as text.** The verified code of a connection is stored and compared as the text of the code shown, as today. |
| R16 (U8) | **The option in Developer tools.** In the first release, version 4 is turned on in this app with an option in Developer tools, for testing (D8), as decided in Q5. When the option is changed, the new maximum is used at once in new offers, replies and renegotiations, and addresses with the bundle are published once more (R13). When it is turned off, every connection and its code are kept (R11, R12). The iOS notification and share extensions use the same setting as the app, from their next start or activation. The terminal app and bots get it as an option at start, kept across restarts. |

Earlier releases are not changed. After a return to one (U7), the app shows the current code of a version-4 connection, and clears its verification, without an item in the conversation, when the code is read: when contact or member info is opened, or with `/code`. Renegotiation is needed for the connection at its next ratchet step (library plan Q1).

## 6. System design

```mermaid
flowchart LR
  subgraph agent["simplexmq agent (library plan)"]
    enc["Encryption of a connection,<br/>created with version 3 or 4"]
    codes["Codes stored with it:<br/>current code, always<br/>transcript code, for version 4;<br/>for version 3, whether it can be upgraded"]
    keys["Key sets of an address,<br/>each with its version range"]
    sw["Version 4 on or off"]
    enc --> codes
    keys -->|"requests set up within<br/>the range of their key set"| enc
    sw --> enc
  end
  subgraph core["simplex-chat core (this change)"]
    shown["Shown code:<br/>the transcript code when present,<br/>else the current code"]
    store["Verified code, per connection"]
    bind["Bindings of badges, link owner signatures,<br/>badges of large files: as today"]
    repub["Start of the main app, or the option changed:<br/>addresses with the bundle published once more<br/>when the range of the newest key set differs<br/>from the range that the agent offers,<br/>or that key set has no record of publication (R13, R14)"]
  end
  repub -->|"link data"| keys
  subgraph apps["Apps and terminal"]
    ui["Security code screen,<br/>/code, /verify;<br/>Upgrade security code (R8)"]
    opt["Developer tools:<br/>option of version 4 (R16)"]
  end
  opt --> sw
  opt --> repub
  codes --> shown
  codes --> bind
  shown --> ui
  ui -->|"Scan code, Mark verified"| store
  ui -->|"Upgrade security code:<br/>renegotiation"| enc
  shown -->|"not equal to the verified code: cleared"| store
  ui -.->|"compared out of band"| peer["Contact's device:<br/>the same code"]
```

The encryption of a connection (agent, library plan) and its verification (core, this change), drawn together; the state is kept on an app update:

```mermaid
flowchart LR
  start(("connected"))
  subgraph v3["Version-3 connection: current code"]
    v3n["not verified"]
    v3v["verified"]
  end
  subgraph v4["Version-4 connection: transcript code"]
    v4n["not verified"]
    v4v["verified"]
  end
  start -->|"an offer or a choice<br/>made with version 4 off"| v3n
  start -->|"the offer and the choice<br/>made with version 4 on"| v4n
  v3n -->|"codes equal"| v3v
  v3v -->|"cleared"| v3n
  v3v -->|"renegotiated, either app with version 4 off:<br/>security code changed"| v3n
  v3n -->|"renegotiated or upgraded,<br/>both apps with version 4 on"| v4n
  v3v -->|"renegotiated or upgraded, both apps with version 4 on:<br/>security code changed"| v4n
  v4n -->|"codes equal"| v4v
  v4v -->|"cleared"| v4n
  v4v -->|"renegotiated, both apps with version 4 on:<br/>security code changed"| v4n
  v4n -->|"renegotiated, either app<br/>with version 4 off"| v3n
  v4v -->|"renegotiated, either app with version 4 off:<br/>security code changed"| v3n
```

Releases, with the related changes:

```mermaid
flowchart LR
  s1["First release:<br/>this change, codes and R13;<br/>version 4 off, on with the option;<br/>addresses with the bundle published<br/>once more at the first start"] --> s2["Release in which version 4 is turned on<br/>(library plan Q1):<br/>addresses with the bundle published<br/>once more at the first start;<br/>first version-4 connections outside testing"]
  s2 --> s3["Later releases:<br/>both kinds of code while<br/>version-3 connections exist"]
  s2 -.->|"a person returns: addresses with<br/>the bundle published once more"| s1
  s1 -->|"with it or after it (addresses plan R17)"| c2["Post-quantum contact addresses:<br/>R13 for user and business addresses"]
  c2 -->|"with it or after it<br/>(groups plan R18, Q24 a)"| c1["Post-quantum groups:<br/>R13 for the group links<br/>of groups without chat relays"]
```

Links to other changes:
- Library plan: the agent returns the current code of every connection, as today, and the transcript code only for a connection whose encryption was created with version 4 (library plan R12).
- Library plan: with the codes, the agent returns whether a version-3 connection can be upgraded: the agent has version 4 on, and the maximum in the header of the other agent's last message is 4 or higher (library plan R12); "Upgrade security code" is shown on it (R8).
- Library plan: the transcript code is 32 bytes, as the current code is, and equal on both devices of one setup (library plan R12; R4, R10).
- Library plan: agents of the first release and later return the transcript codes of their version-4 connections, also with version 4 off (R11).
- Library plan: when the version of existing encryption is raised, both codes are kept (library plan R8).
- Library plan: R13 is the app's step of library plan R15. The agent publishes a new key set with its range, or publishes its newest key set again when it has no record of publication, and checks a request against the range of the key set with which it is made.
- Library plan: version 4 is turned on in the agent with the option of R16 (library plan R9, R10); working connections are moved to version 4 with "Upgrade security code" (R8; Q1, recommended b).
- This change is in the first release (D8), so R13 is in the app at the first start of the first release, when the option is changed, when version 4 is turned on, and after a return to the first release.
- R13 is applied to user and business addresses by post-quantum contact addresses, and to the group links of groups without chat relays by post-quantum groups (groups plan R3). The links of groups with chat relays, and the links and addresses of chat relays, are kept without the bundle (groups plan D15; addresses plan R14).
- This change and the first release of the library plan are required by post-quantum groups (library plan section 6): R13 is applied to group links by groups plan R3, and codes are kept unchanged by KEM steps under groups plan R13, as stated in R6. Post-quantum groups are released with post-quantum contact addresses or after them (groups plan R18, Q24 a), and those with this change or after it (addresses plan R17), so with the first release or after it. Under groups plan Q24 b, the release in which post-quantum keys are turned on in groups is made after version 4 is turned on. Every connection set up with an offer or a choice made with version 4 off is made at version 3, and is kept at version 3 until the user renegotiates it (library plan R5, R9, R11). So the setups with a post-quantum key in post-quantum groups (groups plan D20, D22) are made at version 3 until the offer and the choice are both made by apps with version 4 on (groups plan R18). Their connections are kept at version 3, library plan R1 to R3 apply neither to them nor to the later steps of their ratchets, and both apps show the current code of these connections (R1, R3).

## 7. Core types

```haskell
-- simplexmq agent: the codes of a connection, returned by getConnectionVerifyCodes with the flag of R8
data ConnVerifyCodesInfo = ConnVerifyCodesInfo
  { verifyCodes :: ConnVerifyCodes,
    upgradeVersion4 :: Bool -- a version-3 connection that can be upgraded (library plan R12; R8)
  }

data ConnVerifyCodes = ConnVerifyCodes -- also the binding of badges in address requests, as on master
  { codeAD :: ByteString, -- current code, every connection
    codePQ :: Maybe ByteString, -- as on master
    codeTranscript :: Maybe ByteString -- transcript code, encryption created with version 4 only (library plan)
  }

-- simplex-chat core to the apps: the shown code as text, unchanged under Q2 a, and the action of R8 under Q1 b
data ChatResponse
  = ...
  | CRContactCode
      { user :: User,
        contact :: Contact,
        connectionCode :: Text,
        codeUpgrade :: Bool -- "Upgrade security code" shown (R8)
      }
  | CRGroupMemberCode
      { user :: User,
        groupInfo :: GroupInfo,
        member :: GroupMember,
        connectionCode :: Text,
        codeUpgrade :: Bool
      }

-- simplex-chat core, unchanged: the verified code of a connection
data SecurityCode = SecurityCode
  { securityCode :: Text,
    verifiedAt :: UTCTime
  }

-- simplex-chat core: the option of R16, kept by the core and passed to the agent (library plan, E2EVersionSwitches)
data ChatCommand
  = ...
  | APISetE2EVersion4 {on :: Bool}

-- simplex-chat terminal app and bots: the option of R16 at start
data CoreChatOpts = CoreChatOpts
  { ...,
    e2eVersion4 :: Bool -- --e2e-version-4
  }
```

The app shows `codeTranscript` when present, else `codeAD`. Each binding is kept on its code of today (R9). The names are illustrative; the agent's type is fixed in the library plan.
