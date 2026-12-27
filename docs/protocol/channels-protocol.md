Revision 2, 2026-12-17

# SimpleX Channels Protocol

For architecture, design rationale, security properties, and threat model, see [SimpleX Channels Overview](./channels-overview.md).

## Table of contents

- [Protocol](#protocol)
  - [Channel creation](#channel-creation)
  - [Relay acceptance](#relay-acceptance)
  - [Relay addition](#relay-addition)
  - [Relay rejection](#relay-rejection)
  - [Relay test](#relay-test)
  - [Relay capabilities and web preview](#relay-capabilities-and-web-preview)
  - [Subscriber connection](#subscriber-connection)
  - [Message signing](#message-signing)
  - [Rosters](#rosters)
  - [Message forwarding](#message-forwarding)
  - [Binary batch format](#binary-batch-format)
  - [Delivery pipeline](#delivery-pipeline)
  - [Message deduplication](#message-deduplication)
  - [Channel-as-sender messages](#channel-as-sender-messages)
  - [Member support scope](#member-support-scope)
  - [Reports to relay operators](#reports-to-relay-operators)
  - [Relay notices](#relay-notices)


## Protocol

This document describes the channel protocol as currently implemented. It builds on the [SimpleX Chat Protocol](./simplex-chat.md), using the same message format and connection model, with extensions for relay-mediated distribution and cryptographic message signing.

### Channel creation

Creating a channel involves generating cryptographic material, creating the channel link, and connecting relay members:

1. **Key generation.** The owner generates an Ed25519 root key pair. The entity ID is computed as `sha256(rootPubKey)`. A separate member key pair is generated for message signing, and an `OwnerAuth` entry is created, signed by the root key.

2. **Link creation.** The owner calls the agent's `prepareConnectionLink` API with the root key pair and entity ID. This returns a prepared link (including a `ConnShortLink` address) without any network calls. The link address is deterministic, derived from the fixed data hash, so it can be embedded in the group profile immediately.

3. **Link data upload.** The owner calls `createConnectionForLink`, which makes a single network call to create the SMP queue and upload the encrypted link data. The link's fixed data contains the root public key and connection request. The mutable user data contains the `OwnerAuth` array, the channel profile (including the entity ID and the link itself), and the initial subscriber count.

4. **Relay invitation.** For each selected relay,
   the owner sends a contact request containing an `x.grp.relay.inv` message with the channel's short link.
   The relay retrieves the link data, checks its owner signature, the entity ID and the owner's key,
   creates its own relay link
   (with its member ID as the entity ID and its member key as the root key in its immutable data),
   and responds with `x.grp.relay.acpt` containing its relay link.

5. **Link update.** As each relay accepts and provides its relay link,
   the owner checks that the entity ID of the relay link equals the member ID it assigned to the relay,
   then adds the relay link to the channel link's mutable data.

6. **Local record.** The channel is stored on the owner's device with the root private key, member private key, and channel profile. This local record is the authoritative state of the channel.

### Relay acceptance

When a relay receives an invitation to serve a channel, it checks the channel's link data and creates its own relay link.
This flow is used when the channel is created,
and when the owner adds a relay to it (see [Relay addition](#relay-addition)).

1. Owner sends `x.grp.relay.inv` to the relay's contact address.
   This message includes the owner's member ID and role, the owner's profile, the relay's member ID,
   the channel's short link, the channel's public group ID, and the owner's member key.
   The message is signed with the owner's member key over the public group ID and the owner's member ID.

2. Relay receives the invitation and creates a relay request record. From chat protocol version 22 of the owner, an invitation without a valid signature is ignored. The owner's badge is verified under the public group ID, the owner's member ID and the owner's member key from a signed invitation. A relay request worker processes it asynchronously.

3. The worker retrieves the channel's link data from the SMP server and checks its owner signature.
   The request fails when the link's entity ID differs from the public group ID in the invitation,
   or when the owner's key in the link data differs from the owner's member key in the invitation.
   The content of the channel profile is not validated.

4. The relay creates its own contact address link (the relay link),
   with its member ID as the entity ID and its member key as the root key in the immutable fixed data.
   The user data of the relay link contains the relay profile.

5. The relay accepts the owner's connection request, sending its relay link in the acceptance,
   and `relayCap` - the domain of its web previews, when it publishes them
   (see [Relay capabilities and web preview](#relay-capabilities-and-web-preview)).

6. The owner retrieves the relay link data and checks that its entity ID equals the member ID
   that the owner assigned to the relay in `x.grp.relay.inv`.
   The owner takes the relay's member key from the root key of the link,
   and adds the relay link to the channel link's user data.

Relays retrieve the link data of the channels they serve, several at once, 5 minutes after the previous pass by default.
A relay whose link is listed sets its own status to active,
and an active relay whose link is not listed sets it to inactive.
A relay deletes the connections of a channel after it is inactive for a day, by default.

### Relay addition

When the owner adds a relay to an existing channel:

1. **Acceptance.** The new relay accepts the invitation following the [Relay acceptance](#relay-acceptance) flow.
   When the relay connects, the owner sends it the roster (see [Rosters](#rosters)),
   and adds the relay link to the channel link's data after the relay acknowledges the roster;
   a relay with chat version below 19 is added when it connects.
   The owner promotes the relay to active when the channel link's updated relay list is confirmed.

2. **Announce.** If the channel has at least one subscriber, the owner sends `x.grp.relay.new` (carrying the new relay's short link) to every other currently-connected relay of the channel.

3. **Forward.** Each relay forwards `x.grp.relay.new` to its subscribers. The relay does not create a member record for the announced relay — relays do not connect to other relays of the same channel.

4. **Connect.** On receipt, the subscriber resolves the announced short link and connects to the new relay asynchronously.

The announce is an optimisation. When it does not reach a subscriber — because the channel had no subscribers at announce time, because an older client or relay sits in the path, or because of a transient network failure — the subscriber reaches the same end state on the next channel open via its relay sync against the channel's link data.

### Relay rejection

When a relay operator removes the relay from a channel, the relay marks the channel as rejected and refuses future invitations from the same channel link:

1. **Leave.** The relay operator runs `/leave #channel`. The relay marks the channel as rejected locally, keyed by the channel's short link.

2. **Refuse.** When the owner later sends `x.grp.relay.inv` for the same channel link — typically from a re-invitation — the relay does not accept the invitation as a relay. Instead it replies with `x.grp.relay.reject` over the owner-relay direct contact channel, carrying a rejection reason. The current reason is `rejoin_rejected`; older relays or future reasons fall through to an unknown reason for forward compatibility.

3. **Owner handling.** The owner marks the corresponding relay as rejected and notifies the operator UI. The owner also sets the relay member's status to `GSMemLeft` so the UI treats the rejected relay identically to one that ran `/leave`. The owner's next user-initiated relay addition for the same channel creates a fresh invitation, which the relay rejects again unless the rejection has been cleared.

4. **Clear.** The relay operator runs `/group allow <groupId>` to clear the rejection for the channel. After the next user-initiated relay addition, the relay accepts the invitation and rejoins as a relay.

An older owner client that does not recognise `x.grp.relay.reject` ignores the message and leaves the relay invitation in an invited state indefinitely — the same end state as a relay that does not respond. An older relay binary does not enforce rejection; in mixed-version deployments the operator can re-run `/leave` under the new binary to re-establish rejection.

### Relay test

A client tests a chat relay address:

1. The client retrieves the data of the relay address link, which contains the relay profile.
2. The client sends a contact request to the relay address with `x.grp.relay.test` message
   containing `challenge` - 32 random bytes.
3. The relay signs the challenge with the private key of its address link,
   and accepts the request with `x.grp.relay.test` message containing the `challenge` and the `signature`.
4. The client verifies the signature of the challenge with the root key of the relay address link.
   The test passes when the signature verifies, and fails when it is absent or invalid,
   or when the reply does not arrive within 40 seconds. The client then deletes the connection.

### Relay capabilities and web preview

A relay started with a web domain and a directory for web previews
writes a JSON file for each channel it serves, named by the public group ID of the channel, base64url-encoded.
The file contains:
- the channel profile, with the short description and the welcome message parsed as markdown;
- the member ID, name and image of the owners, and of the members whose messages are included or quoted;
- the number of subscribers;
- the last messages, 50 by default, without disappearing messages and reports;
- the time of the update.

The relay updates the file when the channel content or profile changes, and every 5 minutes by default.
The relay also writes a CORS configuration for Caddy:
the web preview can be loaded from any web page
when `allowEmbedding` of `publicGroupAccess` in the channel profile is true,
and from the origin of `groupWebPage` otherwise.

The relay sends its web domain to owners in `relayCap` of `x.grp.relay.acpt`, and in `x.grp.relay.cap` message
to owners with chat version 18 or later, when the domain differs from the one it last sent in this message.
Owners store the web domain of each relay.

### Subscriber connection

A subscriber joins a channel through the following flow:

1. **Link retrieval.** The subscriber scans or receives the channel's short link. The client retrieves the link data, which contains the channel profile, owner authorization chain, and list of relay links.

2. **Relay link resolution.** For each relay link listed, the client resolves the `ConnectionRequestUri` from the relay's short link.
   The client takes the relay's member ID and member key from the entity ID and the root key of the relay link.

3. **Connection.** The client connects to relays - the first synchronously, the rest asynchronously. Each connection sends an `x.member` message with the subscriber's profile (or an incognito profile, created once and shared with all relays), member ID, and member signing key.
   The message also contains the member ID of the relay, and it is signed with the member key.

4. **Relay acceptance.** Each relay accepts the connection, creates a member record for the subscriber with the configured subscriber role (default `observer`), and sends an `x.grp.link.inv` message with the channel profile and group link invitation data.

5. **Introduction.** The relay introduces the new subscriber to the channel's moderators and owners by sending an `x.grp.mem.new` message. It also sends moderator/owner profiles to the subscriber.
   The relay sends the roster after the profiles of owners and before the profiles of admins and moderators
   (see [Rosters](#rosters)).

6. **History.** If the channel has history sharing enabled, the relay sends recent cached history to the new subscriber.

The subscriber is functional (can receive messages) as soon as at least one relay connection succeeds. Additional relay connections provide redundancy and cross-relay consistency checking.

### Message signing

Messages that alter the channel's roster, profile, or administrative state
are cryptographically signed by the sending owner.
Content messages are not signed by default;
see [Signing scope](./channels-overview.md#signing-scope-roster-only-content-optional) for the rationale.

**Which messages require signatures:**

| Message | Description | Signed |
|---|---|---|
| `x.grp.del` | Delete channel | Required |
| `x.grp.info` | Update channel profile | Required |
| `x.grp.prefs` | Update channel preferences | Required |
| `x.grp.mem.del` | Remove member | Required |
| `x.grp.mem.role` | Change member role | Required |
| `x.grp.mem.restrict` | Restrict member | Required |
| `x.grp.relay.new` | Announce new relay to subscribers | Required |
| `x.grp.leave` | Leave channel | Required (unverified allowed between subscribers) |
| `x.info` | Update member profile | Required (unverified allowed between subscribers) |
| `x.msg.new` | Content message | Optional |
| `x.msg.update` | Edit message | Optional |
| `x.msg.del` | Delete message | Optional |

Senders sign content messages by the rules of [Signed messages](./simplex-chat.md#signed-messages):
for example, `x.msg.new` when the sender chooses to sign it, when the channel preference `signMessages` is on,
or when its text contains a blockchain address.
Senders also sign `x.grp.roster`, `x.grp.link.mem`, `x.grp.relay.inv` and `x.member`.

**Signing process:**

The signing context binds the signature to a specific channel and sender:

```
bindingPrefix = smpEncode(CBGroup) <> smpEncode(publicGroupId, memberId)
signedBytes   = bindingPrefix <> messageBody
signature     = Ed25519.sign(memberPrivKey, signedBytes)
```

The binding prefix includes the chat binding tag (`"G"` for group), the channel's entity ID, and the sender's member ID. This prevents cross-channel and cross-member replay attacks - a signature valid in one channel cannot be reused in another.

**Verification process:**

When a subscriber receives a signed message:

1. The signature is present: reconstruct the binding prefix from the channel's stored entity ID and the sender's member ID. Verify all signatures against the sender's stored public key. If all verify, the message is accepted as verified.

2. The signature is present but the sender's key is unknown: the message is accepted as signed-but-unverified only if the event does not require a signature. For `x.grp.leave` and `x.info` between subscribers whose keys haven't been exchanged yet, unverified signatures are permitted as a temporary measure.

3. No signature is present: the message is accepted only if the event does not require a signature (i.e., the channel does not use relays, or the event is a content message).

If a group signature fails verification against the sender's known key, the message is rejected for every event,
and a bad signature event is shown to the user.

### Rosters

The roster of a channel is the list of members with `member`, `moderator` and `admin` roles and their member keys.
Owners are not in the roster: their keys are in the channel link.
The owner sends the roster to relays, and relays send it to subscribers.

The roster version is a counter of roster changes kept by the owner, starting from 0.
When the owner changes the role of a member from or to `member`, `moderator` or `admin`, or removes such a member:
1. The owner increments the roster version and sends to relays the signed `x.grp.roster` message
   with `version` and `fileInv` - the size and the SHA-512 digest of the roster blob.
   The blob follows as file chunks with the message ID of `x.grp.roster`
   (see [Binary format for sending files](./simplex-chat.md#binary-format-for-sending-files)).
2. The owner sends `x.grp.mem.role` or `x.grp.mem.del` with this version in `rosterVersion`;
   `x.grp.mem.role` also contains the key of the member in `memberKey`.

The syntax of the roster blob is defined by the following ABNF notation:

```abnf
rosterBlob = memberCount *rosterMember
memberCount = 2*2 OCTET ; 16-bit big-endian number of members, up to 256
rosterMember = memberId memberKey memberRole privileges
memberId = idLength *OCTET
memberKey = keyLength *OCTET ; X.509 Ed25519 public key
memberRole = roleLength *OCTET ; "member", "moderator" or "admin"
privileges = 2*2 OCTET ; reserved, sent as 0
idLength = 1*1 OCTET
keyLength = 1*1 OCTET
roleLength = 1*1 OCTET
```

The roster includes members whose keys the owner has, up to 256;
owners do not assign roles that would make the roster longer.

When a relay with chat version 19 or later connects, the owner sends it the current roster,
with version 0 when the channel has no roster yet.
The relay replies with `x.grp.roster.ack` with the `version` when it saves the roster while it is being added,
and with `error` when the blob does not match its digest or does not parse.
The owner then sets the relay status to `acknowledged_roster` and adds the relay link to the channel link's data,
or sets the relay status to `rejected` on error.

Relays send the stored roster to each new subscriber with chat version 19 or later:
the owner's signed `x.grp.roster` message, forwarded with its original bytes, followed by the blob chunks.
Relays also send it before the pending messages when delivery to a member resumes.

A subscriber sends `x.grp.roster.request` to a relay to receive the roster again;
`version` is the last roster version that the subscriber holds completely.
The relay sends its stored roster when it is newer than this version
and than the version it last sent to this subscriber.

### Message forwarding

Content originates on the owner's device and flows through relays to subscribers. The forwarding mechanism preserves the original message bytes, including any signature, without re-encoding:

**Owner to Relay:** The owner sends messages directly to each relay over their SMP connection. Messages are encoded in binary batch format.

**Relay processing:** When a relay receives a message from an owner, it:

1. Parses and processes the message locally (updating its cached state, e.g. for roster changes).
2. If the relay is configured to forward for this channel, creates a **delivery task** for each message that should be forwarded to subscribers. The task records the message ID, the sender's member ID, the broker timestamp, and whether the message was sent as the channel (not attributed to a specific owner).
3. The delivery task is persisted to the database for delivery reliability - ensuring forwarding can resume after a relay crash.

**Relay to Subscribers:** A delivery task worker reads pending tasks, batches them into delivery jobs, and a delivery job worker sends each job to subscribers in paginated batches (using a cursor over group member IDs).

The relay wraps each message it delivers in a forwarding envelope:

```
forwardEnvelope = ">" <> smpEncode(GrpMsgForward) <> encodeBatchElement(signedMsg, msgBody)
```

This preserves the original message's signature bytes verbatim.

Before the messages of a sender who is not an owner, the relay puts into the batch `x.grp.mem.new` message
with the sender's profile, for the recipients that have not received this profile from the relay.
When these profiles do not fit into the batch, the relay sends them in separate batches before it.

### Binary batch format

Channels use a binary batch format that preserves exact message bytes for signature verification.
Groups without relays use it for members with chat version 18 or later,
and JSON array batching for other members (see [SimpleX Chat Protocol](./simplex-chat.md#batches)).

```abnf
binaryBatch    = %s"=" elementCount *batchElement
elementCount   = 1*1 OCTET                    ; 1-255 elements
batchElement   = elementLen elementBody
elementLen     = 2*2 OCTET                    ; 16-bit big-endian length

elementBody    = signedElement / forwardElement / plainElement / fileElement

signedElement  = %s"/" chatBinding sigCount *msgSignature jsonBody
forwardElement = %s">" grpMsgForward (signedElement / plainElement / fileElement)
plainElement   = %s"{" *OCTET                 ; JSON message body
fileElement    = %s"F" *OCTET                 ; binary file chunk

chatBinding    = 1*1 OCTET                    ; "G" (group), "D" (direct), "C" (channel)
sigCount       = 1*1 OCTET                    ; number of signatures (1-255)
msgSignature   = keyRef sigLength sigBytes
keyRef         = %s"M"                        ; member key reference
sigLength      = %x40                         ; signature length, 64
sigBytes       = 64*64 OCTET                  ; Ed25519 signature

grpMsgForward  = fwdSender brokerTs
fwdSender      = memberFwd / channelFwd
memberFwd      = %s"M" memberId memberName    ; attributed to specific member
channelFwd     = %s"C"                        ; attributed to channel as sender
memberId       = 1*1 OCTET *OCTET             ; length and bytes
memberName     = 1*1 OCTET *OCTET             ; length and UTF-8 bytes
brokerTs       = 8*8 OCTET                    ; 64-bit big-endian seconds since 1970-01-01 UTC
```

The parser (`parseChatMessages`) dispatches on the first byte:

- `'='` -> binary batch (used in channels, and in groups for members with chat version 18 or later)
- `'X'` -> compressed (decompress, then re-parse)
- `'['` -> JSON array (legacy group format)
- `'{'` -> single JSON message
- `'/'`, `'>'`, `'F'` -> single signed, forwarded or file element

Forward elements contain the original message bytes verbatim. The relay does not re-encode the inner message. This is what makes signature verification possible after forwarding: the exact bytes that were signed by the owner are preserved through the relay.

Nested forwarding (`>` inside `>`) is explicitly rejected by the parser.

### Delivery pipeline

The relay's delivery pipeline has two stages, both backed by persistent database tables for delivery reliability (not for authoritative storage - the relay's database is a delivery queue, not a content database):

**Stage 1: Delivery tasks.** When the relay receives a message from an owner that should be forwarded, it creates a `delivery_task` record:

```
delivery_task:
  group_id, worker_scope,
  job_scope_spec_tag, job_scope_include_pending, job_scope_support_gm_id,
  sender_group_member_id, message_id,
  message_from_channel (bool),
  update_notification (bool),
  task_status (new -> processed, or error), task_err_reason, failed
```

A **task worker** (one per group per scope) reads pending tasks, batches multiple tasks into a single binary batch body, and creates a delivery job.

**Stage 2: Delivery jobs.** A delivery job contains the pre-encoded batch body and a cursor for paginated delivery:

```
delivery_job:
  group_id, worker_scope,
  job_scope_spec_tag, job_scope_include_pending, job_scope_support_gm_id,
  body (pre-encoded binary batch),
  sender_group_member_ids,
  notification (bool),
  cursor_group_member_id,
  job_status (pending -> complete, or error), job_err_reason, failed
```

Worker scopes are `group` and `member_support`.
Jobs of `group` scope are `delivery_job` (to all members), `moderators` (messages of blocked members),
and `relay_removed` (the deletion of the channel or the removal of the relay;
after its delivery the relay deletes its connections of the channel).
Jobs of `member_support` scope deliver to the member of a support chat and to moderators.

A **job worker** reads the body and delivers it to subscribers in paginated batches. For each page, it loads a bucket of subscribers by cursor position, sends the body to all of them, advances the cursor, and continues until all subscribers have been served. This avoids loading all subscribers into memory at once.

For subsequent subscribers in a batch, the agent uses a value reference to the first subscriber's message body, avoiding redundant data transmission to the SMP server.

Messages and events of a blocked member are delivered only to moderators and owners, without notifications. As with other senders, the relay adds the member's profile in `x.grp.mem.new` for a recipient that has no record of the member, with the block in `memberRestrictions`, so that a moderator who joined after the block shows the messages as blocked.

### Message deduplication

When multiple relays serve the same channel, each subscriber receives the same message from each relay independently. Deduplication is performed at the subscriber's client level using the message's shared message ID:

- When saving a received message, the client checks whether a message with the same shared ID already exists for this group.
- If a duplicate is found, the message is silently dropped (in channels with relays).
- In non-relay groups, duplicate detection triggers a `x.grp.mem.con` notification to the forwarding member.

This is essentially cache coherence verification - comparing what was received from one cache node against another. TODO: Currently, deduplication only detects the presence of duplicates. The protocol design includes provisions for detecting differences between relay-delivered copies of the same message (hash comparison, UI indicators for discrepancies). This is described in the [channels forwarding RFC](../rfcs/2025-08-11-channels-forwarding.md) and is not yet implemented.

### Channel-as-sender messages

Owners can send messages attributed to the channel rather than to themselves, with `asGroup = True` in the message container.
The relay forwards such a message without a signature with the channel-as-sender tag (`C`), without the sender.
The relay forwards a signed one as the owner's message, with the owner's member ID and name in the forward header (`M`).
On the subscriber side, both are displayed as coming from the channel (using the channel's profile image and name).

This will be useful for channels with multiple owners (not yet implemented at application level) where the identity of the specific sender should not be visible to subscribers. The relay must respect this directive; ignoring it and revealing the sending owner's identity is a threat vector (detectable out-of-band by members communicating with the owner).

The owner signs a message sent as the channel as other messages,
with the binding `CBGroup` over the channel's entity ID and the owner's member ID:

```
bindingPrefix = smpEncode(CBGroup) <> smpEncode(publicGroupId, memberId)
```

### Member support scope

Channels support a **member support scope** - a private side-channel between a subscriber and the channel's moderators/owners. Messages sent in the support scope are delivered only to moderators and the scoped subscriber, not to all subscribers.

A support-scoped message includes the target member's ID. The delivery pipeline uses a separate job scope for support messages, loading only the scoped member and moderators rather than all subscribers.

Support scope messages are visible only to the subscriber who initiated the support conversation and to the channel's moderators. Other subscribers cannot see them. This allows subscribers to report issues, appeal moderation decisions, or communicate with administrators without revealing their identity to other subscribers.

### Reports to relay operators

A subscriber reports a channel with `x.grp.relay.report`, sent to each relay of the channel
with a connection to the subscriber, with `reason` (`spam`, `content` or `other`)
and `text` of at most 300 characters and 8 lines.

A relay of chat version 24 or later accepts one report from a member ID in 12 hours.
It records each accepted report as an item in the notes chat of its user and prints it in its output,
and it sends a delivery receipt for every report, also for one it does not accept.
A relay of an earlier version ignores the message and sends no receipt.

The subscriber's client keeps one report per channel, with its status for each relay:
sent when the relay's server accepted the message, received when the relay's receipt arrived.

### Relay notices

A relay sends `x.grp.relay.notice` to the current owners of a channel of chat version 24 or later,
with `notice` of type `suspended`, `resumed`, or `text` with the field `text`.

A relay that suspended the delivery of a channel stores the messages it receives in the channel
and does not forward them, also after it resumes the delivery,
except `x.msg.del` of an owner, `x.grp.del`, and `x.grp.mem.del` that removes the relay;
it sends no history to new subscribers.
It forwards no `x.msg.update` or `x.msg.del` of a post received while the delivery was suspended,
also after it resumes the delivery.
Its status in the channel stays unchanged,
and its history and web preview of the channel leave out the posts received while the delivery was suspended.
It sends `suspended` to all current owners when it suspends the delivery, and again to an owner
whose message it does not forward; it sends `resumed` to all current owners when it resumes the delivery.

The owner's client records `suspended` and `resumed` of a relay as an item only when the state of that relay changes,
and every `text` notice as an item. A notice of an unknown type is recorded as an item with its JSON.
