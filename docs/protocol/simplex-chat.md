---
title: SimpleX Chat Protocol
revision: 17.12.2026
---
Revision 3, 2026-12-17

Evgeny Poberezkin

# SimpleX Chat Protocol

## Abstract

SimpleX Chat Protocol is a protocol used by SimpleX Chat clients to exchange messages. This protocol relies on lower level SimpleX protocols - SimpleX Messaging Protocol (SMP) and SimpleX Messaging Agent protocol. SimpleX Chat Protocol describes the format of messages and the client operations that should be performed when receiving such messages.

## Scope

The scope of SimpleX Chat Protocol is application level messages, both for chat functionality, related to the conversations between the clients, and extensible for any other application functions. Currently supported chat functions:

- direct and group messages,
- message replies (quoting), message editing, forwarded messages and message deletions,
- message reactions, and reports of messages to group moderators,
- message attachments: images, videos, voice messages and files,
- creating and managing chat groups,
- channels: groups where relays deliver messages to subscribers,
- invitation and signalling for audio/video WebRTC calls.

## General message format

SimpleX Chat protocol supports these message formats:

- JSON-based format for chat and application messages.
- compressed format for messages that do not fit into the message envelope of SMP agent.
- binary format for batches of signed and forwarded messages, and for file chunks.

JSON-based message format supports batching inside a single container message, by encoding list of messages as JSON array.
The binary format supports batches of JSON messages with signatures and forwarding headers (see [Batches](#batches)).

Current implementation of chat protocol in SimpleX Chat uses SimpleX File Transfer Protocol (XFTP) for file transfer, with passing file description as chat protocol messages, instead passing files in binary format via SMP connections.

### JSON format for chat and application messages

This document uses JTD schemas [RFC 8927](https://www.rfc-editor.org/rfc/rfc8927.html) to define the properties of chat messages, with some additional restrictions on message properties included in metadata member of JTD schemas. In case of any contradiction between JSON examples and JTD schema the latter MUST be considered correct.

Whitespace is used in JSON examples for readability, SimpleX Chat Protocol clients MUST avoid using whitespace when encoding JSON messages.

General message format is defined by this JTD schema:

```JSON
{
  "properties": {
    "event": {
      "type": "string"
    },
    "params": {
      "optionalProperties": {}
    }
  },
  "optionalProperties": {
    "v": {
      "type": "string",
      "metadata": {
        "format": "chat protocol version range of the sender, `<min>-<max>` or `<version>`"
      }
    },
    "msgId": {
      "type": "string",
      "metadata": {
        "format": "base64url-encoded random message ID"
      }
    }
  }
}
```

For example, this message defines a simple text message `"hello!"`:

```JSON
{
  "event": "x.msg.new",
  "msgId": "abcd",
  "params": {
    "content": {
      "type": "text",
      "text": "hello!"
    }
  }
}
```

`msgId` property is a base64url-encoded random message ID that the clients can use to reference the message
in the future, e.g. when editing, quoting or deleting it.
Messages sent as connection information during the connection handshake have no `msgId`.

`v` property is the range of chat protocol versions that the sender supports
(see [Chat protocol versions](#chat-protocol-versions)).
Senders include it in every JSON message; receivers use version 9 for a message without it.

`event` property is the type of the message that defines the semantics of the message and the allowed format of `params` property.

`params` property includes message data, depending on `event`, as defined below and in [JTD schema](./simplex-chat.schema.json).

### Compressed format

The syntax of compressed message is defined by the following ABNF notation:

```abnf
compressedMessage = %s"X" itemCount 1*compressedItem
itemCount = OCTET ; number of items, 1-255
compressedItem = plainItem / zstdItem
plainItem = %s"0" plainLength *OCTET ; uncompressed bytes, as many as plainLength
plainLength = OCTET
zstdItem = %s"1" zstdLength zstdFrame
zstdLength = 2*2 OCTET ; 16-bit big-endian length of zstdFrame
zstdFrame = *OCTET ; zstd frame with the size of the decompressed content
```

Each item is decompressed into an uncompressed message: a single message, a JSON batch or a binary batch.
Receivers reject a compressed message when the decompressed size of any item, or the total of all items,
exceeds 65536 bytes.

Senders compress a message only when it does not fit into the size limit, as one zstd item compressed at level 3.
A message that does not fit into the limit after compression is not sent.

Compressed message is required to fit into 15602 bytes,
or into 13380 bytes when any connection it is sent to supports PQ encryption,
accounting for agent overhead (see Protocol's maxEncodedMsgLength and maxEncodedMsgLengthPQ).

The actual JSON message is required to fit into 15602 bytes,
accounting for group message forwarding overhead (see Protocol's maxEncodedMsgLength).

Messages sent as connection information are required to fit into 16384 bytes before compression,
and are compressed in the same format when they do not fit into the connection information of SMP agent.

### Binary format for sending files

> Note: SimpleX Chat clients send files via XFTP.
> The binary format is used to send the roster of a channel
> (see [SimpleX Channels Protocol](./channels-protocol.md#rosters)),
> and to receive files that other clients offer to send inline. Files are not sent via separate connections.

File chunks are sent in the chat connection, as single messages or as elements of binary batches.
File chunk size send in each message MUST NOT be bigger than 15,780 bytes
to fit into 16kb (16384 bytes) transport block.

The syntax of each message used to send files is defined by the following ABNF notation:

```abnf
fileMessage = %s"F" %x00 sharedMsgId (fileChunk / cancelFile)
sharedMsgId = idLength *OCTET ; ID of the message with the file invitation or the roster
idLength = OCTET
fileChunk = chunkNo chunk
cancelFile = %x00
chunkNo = %x01-FF ; sequential chunk number, starting from 1
chunk = 1*15780 OCTET ; file data, up to 15,780 bytes
```

The first chunk number MUST be 1.

### Batches

A batch contains several messages in one container message.
Receivers reject a container message with more than 255 messages, in any format.
A single message is sent without a batch.

JSON batch is a JSON array of messages. The syntax of binary batch is defined by the following ABNF notation:

```abnf
binaryBatch = %s"=" elementCount *batchElement
elementCount = OCTET ; number of elements
batchElement = elementLength element
elementLength = 2*2 OCTET ; 16-bit big-endian length of element
element = signedMessage / forwardedMessage / jsonMessage / fileMessage
jsonMessage = %s"{" *OCTET ; JSON message
```

A single message can also be sent as `signedMessage` or `forwardedMessage` (see below).

Senders use binary batches in groups with relays, to group members with chat version 18 or later,
for forwarded messages and for the history sent to new group members.
Senders use JSON batches to other group members and in direct chats.

### Signed messages

The syntax of signed message is defined by the following ABNF notation:

```abnf
signedMessage = %s"/" chatBinding signatureCount 1*signature jsonMessage
chatBinding = %s"G" / %s"D" / %s"C" ; group, direct chat, channel
signatureCount = OCTET ; number of signatures, 1-255
signature = %s"M" %x40 64OCTET ; member key, signature length, Ed25519 signature
```

The signature is computed over `chatBinding`, the binding data and `jsonMessage`; the binding data is not sent.
A member signs group messages with the binding `G` and these binding data:
- in channels: the public group ID and the member ID of the signing member;
- in groups without relays: the member ID and the member key of the signing member.

Each value of the binding data is encoded as 1-byte length and its bytes;
the member key is encoded as X.509 public key.
The bindings `D` and `C` are used in the presentation headers of badges
(see [SimpleX Supporter Badges](./badges-overview.md#presentation)) and in signed links (see `chat` content type).

Senders sign these messages:
`x.grp.del`, `x.grp.info`, `x.grp.prefs`, `x.grp.mem.del`, `x.grp.mem.role`, `x.grp.mem.restrict`, `x.grp.leave`,
`x.grp.relay.new`, `x.grp.roster`, `x.info`, `x.grp.link.mem`, `x.grp.relay.inv` and `x.member`.

Senders also sign:
- `x.msg.new`, when the user chooses to sign it, when the group preference `signMessages` is on,
  or when its text contains a blockchain address;
- `x.msg.update`, when the updated message was signed, or when the new text contains a blockchain address;
- `x.msg.del`, when it deletes a message from history, when it deletes a message of another member,
  and when the deleted message was signed;
- `x.grp.mem.info` and `x.grp.acpt`, when the profile includes a badge.

Signatures are sent only in binary format; messages sent in JSON format have no signatures.
Connection information of group connections is signed by the same rules,
when the group uses relays or the member has chat version 18 or later.

### Forwarded messages

The syntax of forwarded message is defined by the following ABNF notation:

```abnf
forwardedMessage = %s">" forwardHeader (signedMessage / jsonMessage / fileMessage)
forwardHeader = (memberSender / channelSender) brokerTs
memberSender = %s"M" memberId memberName
channelSender = %s"C" ; an unsigned message sent as the channel
memberId = idLength *OCTET
memberName = nameLength *OCTET ; display name of the sender, UTF-8
nameLength = OCTET
brokerTs = 8OCTET ; time of the message, 64-bit big-endian seconds since 1970-01-01 UTC
```

Receivers reject a forwarded message that contains another forwarded message.

Members that forward messages, relays in channels, and admins and owners in groups without relays,
send them as forwarded messages in binary batches.
A forwarded signed message keeps the bytes that were signed; a message without signature is encoded again.
`memberName` is the first 16 characters of the display name, followed by "…" when the name is longer.

## Messages and chat items

While users usually use the term "message" to refer to the objects presented in the conversation, the expected functionality of these objects makes it a wrong term. "Messages" are supposed to be immutable; they cannot be modified or deleted once sent. The objects in the conversation are expected to be mutable. This document and implementation use the term "chat item" to refer to these objects to differentiate them from the messages sent between the clients.

## Supported JSON message types and SimpleX Chat sub-protocols

Message types are sent as a string in `event` property of JSON messages. General syntax of event string is defined by this ABNF:

```abnf
event = namespace "." subprotocol *("." eventWord)
namespace = eventWord ; 1-letter recommended
subprotocol = eventWord
eventWord = 1* ALPHA
```

All SimpleX Chat Protocol messages related to chat functions are defined in `x` namespace.

Sub-protocol is a group of messages for related message functions - e.g. sending files, managing groups or negotiating WebRTC calls.

SimpleX Chat Protocol supports the following message types passed in `event` property:

- `x.contact` - contact profile and additional data sent as part of contact request to a long-term contact address.
- `x.member` - member profile and key sent as part of the request to join a channel via a relay.
- `x.info*` - messages to send, update and de-duplicate contact profiles.
- `x.msg.*` - messages to create, update and delete content chat items, and to add and remove reactions.
- `x.msg.file.descr` - message to transfer XFTP file description.
- `x.file*` - messages to offer, accept and cancel sending files (see files sub-protocol).
- `x.direct.del` - message to notify about contact deletion.
- `x.grp.*` - messages used to manage groups and group members (see group sub-protocol).
- `x.call.*` - messages to invite to WebRTC calls and send signalling messages.
- `x.ok` - message sent during connection handshake.

JTD schema defining messages for all chat functions is available in [this file](./simplex-chat.schema.json) – please refer to this document for all properties of the message `params`.

## x.contact - sending connection request

The message is sent as part of the connection request to the long-term user address. `contactReqId` property is used to identify a duplicate contact request - the receiving client MAY put repeated request on top of the list in the UI.

Optional properties:
- `welcomeMsgId` - the message ID that the sender assigned to the welcome message of the address.
  The address owner sends its automatic reply as `x.msg.update` of this message ID.
- `msgId` and `content` - the ID and the content of the message that the sender sends with the request.
- `memberKey` - the member key of the sender, when the request is sent to a group link.

## Sub-protocol for contact profile

### x.info - contact profile

This message is sent by both sides of the connection during the connection handshake, and can be sent later as well when contact profile is updated.

In groups, `x.info` includes the member key of the sender in `memberKey` property.

Profile properties (see `/definitions/profile` in [JTD schema](./simplex-chat.schema.json)):
- `displayName` and `fullName` - the names of the user.
- `shortDescr` - short description.
- `description` - long description of the user, business or bot.
- `image` - profile image as data URI.
- `contactLink` - the address of the user.
- `preferences` - contact preferences:
  `timedMessages`, `fullDelete`, `reactions`, `voice`, `files`, `calls` and `sessions`,
  each with `allow` property (`always`, `yes` or `no`), and `commands` of bots.
- `peerType` - `human`, `bot`, `business` or `agent`; clients keep other values.
- `badge` - the proof of the supporter badge (see [SimpleX Supporter Badges](./badges-overview.md)).
- `contactDomain` - the SimpleX name of the user and its proof
  (see [SimpleX Names](./names-overview.md#claiming-and-verification)).

### Probing for duplicate contacts

As there are no globally unique user identifiers, when the contact a user is already connected to is added to the group by some other group member, this contact will be added to user's list of contacts as a new contact. To allow merging such contacts, "a probe" (random base64url-encoded 32 bytes) SHOULD be sent to all new members as part of `x.info.probe` message and, in case there is a contact with the same profile, the hash of the probe MAY be sent to it as part of `x.info.probe.check` message. In case both the new member and the existing contact are the same user (they would receive both the probe and its hash), the contact would send back the original probe as part of `x.info.probe.ok` message via the previously existing contact connection – proving to the sender that this new member and the existing contact are the same user, in which case the sender SHOULD merge these two contacts.

Sending clients MAY disable this functionality, and receiving clients MAY ignore probe messages.

If the sending client uses `x.info.probe` messages, it MUST send them to all new members, rather than only when there is a matching contact profile. This is to avoid leaking information that the matching contact profile exists.

## Sub-protocol for content messages

### x.msg.new - a new content message

When chat clients receive or send this message, they MUST create a new chat item in the conversation. Top level `msgId` property is defined to allow referencing this chat item or message in the future, e.g. to delete, update or quote chat item, or to accept file.

This message uses `params` property of the message as content message container, without any top level properties for the container. Message container (`params`) includes message `content` property, an optional "invitation" to receive file or image attachment in `file` property (that is interpreted depending on message content type) and optional indication whether this message is forwarded (`"forward": true` property of container) or sent in reply to other message (`"quote": {<quoted message>}`). See `/definition/msgContainer` in [JTD schema](./simplex-chat.schema.json) for message container format.

Other optional properties of message container:
- `mentions` - an object with the names of the mentioned members, as in the text, and their member IDs.
- `ttl` - time in seconds after which the message disappears.
- `live` - `true` for a live message, which the sender updates while typing it.
- `scope` - `{"type": "member", "memberId": <member ID>}` for a message in the chat of this member with group admins.
- `asGroup` - `true` for a message sent as the channel.
- `forwardLink` - for a message forwarded from a channel: the channel name, its link and public group ID,
  the ID of the member who sent the message, and the message ID.
- `parent` - reserved for a reference to the post that a comment replies to; clients do not send it.

Clients do not send `quote` and `forward` in the same message.

Message content can be one of these types:

- `text` - no file attachment is expected for this format, `text` property MUST be non-empty.
- `file` - attached file is required, `text` property MAY be empty.
- `image` - attached file is required, `text` property MAY be empty.
- `video` - attached file is required, `text` property MAY be empty.
- `voice` - attached file is required, `text` property MAY be empty.
- `link` - no file attachment is expected, `text` property MUST be non-empty. `preview` property contains information about link preview.
- `report` - a report of the quoted message to group moderators, sent in the chat of the reporting member with admins.
  `reason` property is `spam`, `content`, `community`, `profile` or `other`; clients keep other values.
- `chat` - a link to a chat: `chatLink` property contains the link with the profile of the contact or group.
  `ownerSig` property is included when the sender owns the link: the signature of the chat binding
  of the conversation where the link is sent, and of the link, by the owner key of the link.

Clients keep a message with an unknown content type as a text message, with the text from its `text` property.

See `/definition/msgContent` in [JTD schema](./simplex-chat.schema.json) for message container format.

Optional `priority` property: -1 is silent (no notification), 0 or absent is normal, 1 is high (notifies as a mention). High priority is accepted only in groups, from the roles allowed by the group preference `msgPriority`; otherwise the message is received as normal.

Optional `moreParts` property: the text continues in `x.msg.cont` messages, one for each entry.
Each entry contains:
- `partLength`: the length of the continuation's text, in Unicode code points;
- `partHash`: the SHA-256 hash of the continuation's text in UTF-8.

The text then ends with the line `!- ... (long message, upgrade the app)!` for clients without continuations.

### x.msg.update - update of the previously sent message

This message is used to update previously created chat item. Its `params` property contains `msgId` of the previously sent message that this one is updating and `content` with the message content that the clients must use to replace the content of the original chat item.

If the referenced message does not exist, the clients MUST create a new chat item with the ID of the referenced message. If the referenced message is not a content message, the clients MUST ignore this message.

Optional `priority` property sets the priority of the chat item, as in `x.msg.new`; an update without it makes the item normal. Optional `asNew` property with the value `true` moves the item to the time of the update and marks it unread, in groups only.
Optional `moreParts` property, as in `x.msg.new`.

### x.msg.cont - continuation of a long message

This message continues the text of the preceding `x.msg.new` or `x.msg.update` of the same sender.
Its `params` property contains:
- `msgId`: the message ID of the chat item, as `msgId` of `x.msg.update`;
- `text`: the next text.

Clients send continuations right after the message they continue, in order.
Receiving clients show the message at once, without its last line for clients without continuations.
They append the text of each continuation that matches the next entry of `moreParts`, whenever it arrives.
When another `x.msg.new`, `x.msg.update` or `x.msg.del` of the sender is received first, they show the text received.
They do the same when the sender leaves (`x.grp.leave`, `x.direct.del`) or is removed (`x.grp.mem.del`).

Optional properties `mentions`, `ttl`, `live`, `scope` and `asGroup` are the same as in `x.msg.new`.

### x.msg.del - request to delete previously sent message

This message is used to delete previously sent chat items. Receiving clients MUST implement it as soft-delete, replacing the original chat item with a special chat item indicating that "message is deleted" that can be fully deleted by the user. If the referenced message does not exist or was sent by the different user than the one sending `x.msg.del`, the receiving clients MUST ignore this message. Clients are also RECOMMENDED to limit the time during which message deletion is allowed, both for senders and for the recipients.

Optional properties:
- `memberId` - the ID of the member who sent the deleted message;
  moderators include it to delete a message of another member.
- `scope` - the scope of the deleted message, as in `x.msg.new`.
- `onlyHistory` - `true` when a channel owner or moderator deletes own message
  from the history that relays send to new subscribers.

### x.msg.react - message reaction

This message is used to add or remove a reaction to a message.
Its `params` property contains `msgId` of the message, `reaction`,
and `add` (`true` to add the reaction, `false` to remove it).
`reaction` is `{"type": "emoji", "emoji": <emoji>}`,
where the emoji is one character: 👍, 👎, 😀, 😂, 😢, ❤ (U+2764), 🚀 or ✅.
In groups, optional `memberId` is the ID of the member who sent the message, and optional `scope` is as in `x.msg.new`.

### Reserved messages

`x.msg.deleted` and `x.grp.mem.con.all` messages are reserved: clients parse them and do not send them.

## Sub-protocol for sending and receiving files

When content message `x.msg.new` contains file attachment (the invitation to receive the file),
this sub-protocol is used to send XFTP file description, to accept the file offered inline,
or to notify the recipient that sending the file was cancelled.

File invitation (`file` property of message container) includes `fileName`, `fileSize` and these optional properties:
- `fileDescr` - an empty XFTP file description with part number 0, for a file sent via XFTP.
- `fileDigest` - SHA-512 digest of the file; senders include it in signed messages in channels.
- `fileInline` - `offer` when the file can be sent inline after it is accepted,
  `sent` when its chunks follow without acceptance.
- `fileBadge` - the proof of the sender's badge for a file larger than the default limit,
  bound to the conversation and to the file size (see [SimpleX Supporter Badges](./badges-overview.md#presentation)).
- `fileConnReq` - connection address to receive the file;
  clients do not send it, and do not receive files via separate connections.

SimpleX Chat clients send files via XFTP.

`x.file.acpt.inv` message is used to accept the file offered inline, without `fileConnReq` property.
It is sent in the same connection where the file was offered and must reference the original message.
The file chunks are then sent in [binary format](#binary-format-for-sending-files).

`x.file.acpt` message was used to accept the file via a separate connection,
and `x.file` message was used to send the file invitation in direct chats.
Clients do not send these messages; they process `x.file` received in direct chats.

`x.file.cancel` message is sent to notify the recipient that sending of the file was cancelled.
It is sent in the same connection where the file was offered.

`x.msg.file.descr` message is used to send XFTP file description. File descriptions that don't fit into a single chat protocol message are sent in parts, with messages including part number (`fileDescrPartNo`) and description completion marker (`fileDescrComplete`). Recipient client accumulates description parts and starts file download upon completing file description.
Optional `fileExpires` property is the time when the file expires on XFTP servers.
Optional `fileBadge` property, in the last part, is the badge proof
bound in addition to the hash of the description and to `fileExpires`.

## Sub-protocol for chat groups

### Decentralized design for chat groups

SimpleX Chat groups are fully decentralized and do not have any globally unique group identifiers - they are only defined on client devices as a group profile and a set of bi-directional SimpleX connections with other group members. When a new member accepts group invitation or joins via group link, the inviting member introduces a new member to all existing members and forwards the connection addresses so that they can establish direct and group member connections.

There is a possibility of the attack here: as the introducing member forwards the addresses, they can substitute them with other addresses, performing MITM attack on the communication between existing and introduced members - this is similar to the communication operator being able to perform MITM on any connection between the users. To mitigate this attack this group sub-protocol will be extended to allow validating security of the connection by sending connection verification out-of-band.

Clients are RECOMMENDED to indicate in the UI whether the connection to a group member or contact was made directly or via another user.

Each member in the group is identified by a group-wide unique identifier used by all members in the group. This is to allow referencing members in the messages and to allow group message integrity validation.

The diagram below shows the sequence of messages sent between the users' clients to add the new member to the group.

While introduced members establish connection inside group,
inviting member forwards messages between them as [forwarded messages](#forwarded-messages).
When introduced members finalize connection, they notify inviting member to stop forwarding via `x.grp.mem.con` message.

![Adding member to the group](./diagrams/group.svg)

### Member roles

Members can have one of these roles:
`owner`, `admin`, `moderator`, `member`, `author` (reserved), `observer` and `relay` (a relay in channels);
clients keep other values.
The user that created the group is self-assigned owner role,
the new members are assigned role by the member who adds them -
only `owner` and `admin` members can add new members; only `owner` members can add members with `owner` role.
`Observer` members only receive messages and aren't allowed to send messages.

### Messages to manage groups and add members

`x.grp.inv` message is sent to invite contact to the group via contact's direct connection and includes group member connection address. This message MUST only be sent by members with `admin` or `owner` role. Optional `groupLinkId` is included when this message is sent to contacts connected via the user's group link. This identifier is a random byte sequence, with no global or even local uniqueness - it is only used for the user's invitations to a given group to provide confirmation to the contact that the group invitation is for the same group the contact was connecting to via the group link, so that the invitation can be automatically accepted by the contact - the contact compares it with the group link id contained in the group link uri's data field.
SimpleX Chat clients do not include `groupLinkId`:
members join via group links with `x.grp.link.inv` message (see below).
`x.grp.inv` also includes the member key of the inviting member in `fromMemberKey`,
`business` for business chats, and `groupSize` - the number of current members.

`x.grp.inv` message can also be sent to a group member via the member connection, to invite the member to another group. In this case, the message MUST only be sent when direct messages are allowed for the sender in the group of the member connection, and receiving clients MUST ignore it otherwise.

`x.grp.acpt` message is sent as part of group member connection handshake, only to the inviting user. It optionally includes the invited member's group profile. The inviting user replies with `x.grp.mem.info` that includes the inviting member's group profile.
`x.grp.acpt` includes the member key of the invited member in `memberKey`.

`x.grp.link.inv` message is sent as part of connection handshake to member joining via group link, and contains group profile and initial information about inviting and joining member.
It includes the member key of the inviting member in `fromMemberKey`, `business` for business chats, `groupSize`,
and `accepted` - the decision of the inviting member: `accepted`, `pending` (the joining member waits for approval)
or `pending_review` (the joining member waits for review by moderators).

`x.grp.link.mem` message is sent as part of connection handshake to member joining via group link,
and contains remaining information about inviting member, with its member key in `memberKey`.

`x.grp.link.reject` message is sent in place of `x.grp.link.inv` when the inviting member rejects the joining member.
It contains the group profile, member IDs and roles of the inviting and the joining member,
and `rejectionReason` - `long_name`, `blocked_name` or another text.
Clients send it to joining members with chat version 14 or later.

`x.grp.link.acpt` message is sent to a member who joined via group link and waited for approval.
It contains `acceptance`, the assigned `role` and `memberId` of the member:
- `accepted`, sent by the inviting member when it approves the member,
  or sent by a moderator to the member and to moderators, in the chat of the member with admins,
  when it accepts the member after review;
- `pending_review`, sent by the inviting member when the member waits for review by moderators.

`x.grp.mem.new` message is sent by the inviting user to all connected members (and scheduled as pending to all announced but not yet connected members) to announce a new member to the existing members. This message MUST only be sent by members with `admin` or `owner` role. Receiving clients MUST ignore this message if it is received from member with `member` role.
`memberInfo` of `x.grp.mem.new` includes the member key (`memberKey`)
and the chat version range (`v`) of the new member.
Optional `scope` is the chat of the new member with admins,
when the inviting member announces the new member to moderators for review.

`x.grp.mem.intro` messages are sent by the inviting user to the invited member, via their group member connection, one message for each existing member. When this message is sent by any other member than the one who invited the recipient it MUST be ignored.
`memberInfo` of `x.grp.mem.intro` includes the member key and the chat version range of the introduced member.
In channels, relays send `x.grp.mem.intro` messages of owners, admins and moderators to a new subscriber.

`x.grp.mem.new` and `x.grp.mem.intro` messages MAY include `memberRestrictions` of the announced or introduced member. Relays include them when they send a member's profile with the member's messages.

`x.grp.mem.inv` messages are sent by the invited user to the inviting user, one message for each existing member previously introduced with `x.grp.mem.intro` message. When this message is sent by any other member than the one who was invited by the recipient it MUST be ignored.

`x.grp.mem.fwd` message is used by the inviting user to forward the invitations received from invited member in `x.grp.mem.inv` messages to all other members. This message can only be sent by the member who previously announced the new member, otherwise the recipients MUST ignore it.

`x.grp.mem.info` this message is sent as part of member connection handshake - it includes group member profile.

`x.grp.mem.role` message is sent to update group member role - it is sent to all members by the member who updated the role of the member referenced in this message. This message MUST only be sent by members with `admin` or `owner` role. Receiving clients MUST ignore this message if it is received from member with role less than `admin`.
Channel owners include optional `memberKey` and `rosterVersion` when the role change changes the roster
(see [SimpleX Channels Protocol](./channels-protocol.md#rosters)).
Clients do not send `x.grp.mem.role` with `relay` role, or for relays.

`x.grp.mem.restrict` message is sent to group members to communicate group member restrictions, such as member being blocked for sending messages. A block lasts until the member is unblocked, and it does not apply to a member who leaves and joins again. Clients forward messages of a blocked member only to members with `moderator` role or above, without notifications.

`x.grp.mem.con` message is sent by members connecting inside group to inviting member, to notify the inviting member they have completed the connection and no longer require forwarding messages between them.

`x.grp.mem.del` message is sent to delete a member - it is sent to all members by the member who deletes the member referenced in this message. This message MUST only be sent by members with `admin` or `owner` role. Receiving clients MUST ignore this message if it is received from member with `member` role. The client of the deleted member applies optional `notice` property to the group link (see [Link notices](#link-notices)).
Optional `messages` property is `true` when the sender deletes the messages of the member as well.
Channel owners include optional `rosterVersion` when the removal changes the roster.

`x.grp.leave` message is sent to all members by the member leaving the group. If the only group `owner` leaves the group, it will not be possible to delete it with `x.grp.del` message - but all members can still leave the group with `x.grp.leave` message and then delete a local copy of the group.

`x.grp.del` message is sent to all members by the member who deletes the group. Clients who received this message SHOULD keep a local copy of the deleted group, until it is deleted by the user. This message MUST only be sent by members with `owner` role. Receiving clients MUST ignore this message if it is received from member other than with `owner` role.

`x.grp.info` message is sent to all members by the member who updated group profile. Only group owners can update group profiles. Clients MAY implement some conflict resolution strategy - it is currently not implemented by SimpleX Chat client. This message MUST only be sent by members with `owner` role. Receiving clients MUST ignore this message if it is received from member other than with `owner` role.

Group profile can include optional `chatLayout` property (`classic` or `terminal`) set by a group owner. Clients use it as the layout of the group chat, also after it is changed by `x.grp.info`, unless the user chose another layout for this chat. Clients MUST treat unknown values as absent.

Other properties of group profile (see `/definitions/groupProfile` in [JTD schema](./simplex-chat.schema.json)):
- `displayName`, `fullName`, `shortDescr` and `image`, as in user profiles.
- `description` - the welcome message of the group.
- `memberAdmission` - `{"review": "all"}` when moderators review new members before they join.
- `publicGroup` - for channels: `groupType` (`channel` or `group`), `groupLink` - the link of the channel,
  `publicGroupId` - the identity of the channel,
  and optional `publicGroupAccess` - its web page, SimpleX name and web preview settings.
- `groupPreferences` - group preferences.

Group preferences are `timedMessages`, `directMessages`, `fullDelete`, `reactions`, `voice`, `files`, `simplexLinks`,
`reports`, `history`, `support`, `sessions`, `comments`, `signMessages`, `msgPriority` and `editing`.
Each preference has `enable` property (`on` or `off`);
some have `role` - the lowest role for which the preference is on,
and `ttl` (`timedMessages`) or `duration` (`comments` and `editing`) in seconds.
`commands` property of group preferences contains bot commands.

`x.grp.prefs` message is sent by owners of business chats when group preferences change,
to members with chat version 11 or later, in place of `x.grp.info`.

`x.grp.direct.inv` message is sent to a group member to propose establishing a direct connection between members, thus creating a contact with another member.
Optional `content` property is the first message to the member. Clients do not send optional `scope` property.

`x.grp.msg.forward` message is sent by inviting member to forward messages between introduced members, while they are connecting. This message MUST NOT contain another `x.grp.msg.forward` message.
It contains the forwarded message in `msg`, its time in `msgTs`,
and the ID and the name of the sender in `memberId` and `memberName`;
without `memberId`, the message was sent as the channel.
SimpleX Chat clients receive `x.grp.msg.forward` messages,
and send [forwarded messages](#forwarded-messages) in binary format in their place.

### Link notices

`x.grp.mem.del` and `x.direct.del` messages MAY include `notice` property with optional `ttl` (positive seconds; clients MUST NOT store a notice with `ttl` 0 or negative). The receiving client stores the notice for the link it joined or connected through, as recorded in its own group or contact record, and does not connect via this link until the notice expires. The notice expires `ttl` seconds after the earlier of the server timestamp of the message and the time the client receives it, rounded up to a whole hour; a notice without `ttl` does not expire. A new notice for the same link replaces the previous one. Clients MUST ignore a malformed notice and process the message.

`x.grp.mem.del` and `x.direct.del` messages MAY include `"silent": true` property:
- the client of the deleted contact does not delete the contact and shows nothing.
- the client of the removed member shows nothing, keeps the group and stops sending messages to its members. A client that forwards group messages (an admin or owner in a group without relays, a relay in a channel) processes its own removal as without this property.
- clients of other members do not show the removal.

Clients use `silent` and `notice` of a forwarded `x.grp.mem.del` message only when it is forwarded by a relay with a verified signature or, in a group without relays, by a member with `admin` role or above and not below the removed member's role. Clients send `notice` only with `silent`, only for removed members below `moderator` role, and only for removed members and deleted contacts with chat protocol version 23 or later.

### Channels: relay-mediated groups

Channels are groups where message delivery is mediated by dedicated relay members rather than by direct connections between all members. Channels extend the group sub-protocol with additional roles (`relay`, `observer`), message signing for administrative actions, a binary batch format for signed and forwarded messages, and an asynchronous delivery pipeline.

Messages used in channels only:
- `x.grp.relay.inv`, `x.grp.relay.acpt`, `x.grp.relay.reject`, `x.grp.relay.new` and `x.grp.relay.cap` -
  to add relays to channels.
- `x.grp.relay.test` - to test a chat relay before adding it.
- `x.grp.roster`, `x.grp.roster.ack` and `x.grp.roster.request` -
  to send the roster of members with `member`, `moderator` and `admin` roles.
- `x.member` - sent by a subscriber joining a channel, in the connection request to each relay.
  It contains the subscriber's `profile`, its member ID `newMemberId`, its member key `newMemberKey`,
  and the member ID of the relay `viaRelay`, and it is signed with the member key.

For architecture and design rationale, see [SimpleX Channels Overview](./channels-overview.md). For protocol-level detail - wire formats, message types, signing mechanics, delivery pipeline - see [SimpleX Channels Protocol](./channels-protocol.md).

## Sub-protocol for WebRTC audio/video calls

This sub-protocol is used to send call invitations and to negotiate end-to-end encryption keys and pass WebRTC signalling information.

These message are used for WebRTC calls:

1. `x.call.inv`: the client initiating the call sends `x.call.inv` message in direct connection to invite another client to the call. At this point WebRTC session is not initialized yet, this message only contains call type and DH key for key agreement.

2. `x.call.offer`: to accept the call, the receiving client sends `x.call.offer` message. This message contains WebRTC offer and collected ICE candidates. Additional ICE candidates can be sent in `x.call.extra` message.

3. `x.call.answer`: to continue with call connection the initiating clients must reply with `x.call.answer` message. This message contains WebRTC answer and collected ICE candidates. Additional ICE candidates can be sent in `x.call.extra` message.

4. `x.call.extra` with `rtcSession` property: when an established connection is lost, the client that sent `x.call.offer` restarts ICE and sends the new offer in `rtcSession` of `x.call.extra`. The other client replies with the answer in `rtcSession` of `x.call.extra`. Clients restart ICE only when the peer supports chat protocol version 22 or later, otherwise the call ends when the connection is lost.

5. `x.call.end` message is sent to notify the other party that the call is terminated.

Call messages have their own version, independent of the chat protocol version. The initiating client sends the range of call versions it supports in `callVRange` property of `x.call.inv`. The receiving client chooses the highest version supported by both clients and sends it in `callVersion` property of `x.call.offer`. The initiating client rejects the offer if this version is not in the range it sent. A missing range or version means version 1.

Media frames are encrypted with AES-256-GCM using the key agreed via X25519 DH keys in `x.call.inv` and `x.call.offer`:
- version 1: the key is the DH shared secret.
- version 2: the key is 32 bytes of HKDF-SHA512 output, using the DH shared secret as input key material, call ID as salt and `SimpleXCallMediaKey` as info.

## Chat protocol versions

Clients send the range of chat protocol versions they support in `v` property of JSON messages,
and use the highest version supported by both sides of a connection.
SimpleX Chat clients support versions 9 to 23. Version 13 is not used.

| Version | Date | Changes |
|---|---|---|
| 1 | 2023-09-01 | chat versions in connections |
| 2 | 2023-09-16 | contacts of group members created only via `x.grp.direct.inv` |
| 3 | 2023-10-30 | faster joining via group links without creating a contact |
| 4 | 2023-11-18 | group message forwarding |
| 5 | 2023-12-23 | batches of messages |
| 6 | 2023-12-29 | group welcome message sent after the history |
| 7 | 2024-01-15 | updates of member profiles |
| 8 | 2024-03-08 | compressed messages, post-quantum encryption |
| 9 | 2024-07-24 | batches in direct connections |
| 10 | 2024-11-29 | business chats |
| 11 | 2024-12-05 | `x.grp.prefs` in business chats |
| 12 | 2025-01-03 | `report` content type |
| 14 | 2025-02-24 | `x.grp.link.reject` |
| 15 | 2025-03-12 | message scopes, `x.grp.link.acpt` |
| 16 | 2025-06-10 | short link data in invitation, contact and group links |
| 17 | 2026-02-10 | voice messages of the host to members waiting for approval |
| 18 | 2026-05-31 | `x.grp.relay.cap`; signed messages and binary batches in groups without relays |
| 19 | 2026-06-18 | rosters of channels, `x.grp.roster.ack`, `x.grp.roster.request` |
| 20 | 2026-07-26 | member keys for signing in groups without relays; no behaviour depends on this version |
| 21 | 2026-09-27 | bot command keywords with any characters |
| 22 | 2026-10-10 | signed `x.grp.relay.inv`, `x.grp.inv` via member connections |
| 23 | 2026-10-20 | link notices, chain address links, message priority, updates as new, edit time limits |

## Threat model

This threat model complements SMP, XFTP, push notifications and XRCP protocols threat models, as well as the channel-specific threat model:

- [SimpleX Messaging Protocol threat model](https://github.com/simplex-chat/simplexmq/blob/master/protocol/overview-tjr.md#threat-model);
- [SimpleX File Transfer Protocol threat model](https://github.com/simplex-chat/simplexmq/blob/master/protocol/xftp.md#threat-model);
- [Push notifications threat model](https://github.com/simplex-chat/simplexmq/blob/master/protocol/push-notifications.md#threat-model);
- [SimpleX Remote Control Protocol threat model](https://github.com/simplex-chat/simplexmq/blob/master/protocol/xrcp.md#threat-model);
- [SimpleX Channels threat model](./channels-overview.md#threat-model).

#### A user's contact

*can:*

- send messages prohibited by user's preferences or otherwise act non-compliantly with user's preferences (for example, if message with updated preferences was lost or failed to be processed, or with modified client), in which case user client should treat such messages and actions as prohibited.

- by exchanging special messages with user's client, match user's contact with existing group members and/or contacts that have identical user profile (see [Probing for duplicate contacts](#probing-for-duplicate-contacts)).

- identify that and when a user is using SimpleX, in case user has delivery receipts enabled, or based on other automated client responses.

*cannot:*

- match user's contact with existing group members and/or contacts with different or with incognito profiles.

- match user's contact without communicating with the user's client.

#### A group member

*can:*

- send messages prohibited by group's preferences and member restrictions or otherwise act non-compliantly with preferences and restrictions (for example, if decentralized group state diverged, or with modified client), in which case user client should treat such messages and actions as prohibited.

- create a direct contact with a user if group permissions allow it.

- by exchanging special messages with user's client, match user's group member record with the existing group members and/or contacts that have identical user profile.

- undetectably send different messages to different group members, or selectively send messages to some members and not send to others.

- identify that and when a user is using SimpleX, in case user has delivery receipts enabled, or based on other automated client responses.

- join the same group several times, from the same or from different user profile, and pretend to be different members.

*cannot:*

- match user's contact with existing group members and/or contacts with different or with incognito profiles.

- match user's group member record with existing group members and/or contacts without communication of user's client.

- determine whether two group members with different or with incognito profiles are the same user.

#### A group admin

*can:*

- carry out MITM attack between user and other group member(s) when forwarding invitations for group connections (user can detect such attack by verifying connection security codes out-of-band).

- undetectably forward different messages to different group members, selectively adding, modifying, and dropping forwarded messages.

- disrupt decentralized group state by sending different messages that change group state (such as adding or removing members, member role changes, etc.) to different group members, or sending such messages selectively.

*cannot:*

- prove that two group members with incognito profiles is the same user.

#### A channel relay

For the full channel threat model, see [SimpleX Channels: threat model](./channels-overview.md#threat-model).

*can:*

- send arbitrary unsigned content messages to subscribers, effectively fabricating the content stream while the channel identity and signed profile remain intact.

- selectively drop any messages, both content and signed administrative events, for some or all subscribers.

- ignore the "message from channel" directive, revealing which specific owner sent a message.

- fabricate subscriber connections, inflating subscriber counts.

*cannot:*

- impersonate an owner - administrative messages (roster changes, profile updates, channel deletion) require valid cryptographic signatures that the relay cannot produce.

- substitute the channel profile - profile changes require a valid owner signature.

- redirect joining subscribers to a different channel -
  a joining subscriber accepts the relay's `x.grp.link.inv` only with the public group ID of the channel link.

- determine the real-world identity of subscribers - subscriber connections carry no persistent identity.
