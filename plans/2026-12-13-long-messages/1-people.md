# Long messages

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md). Part 3 follows the approval of part 1.

It replaces `plans/2026-12-05-message-parts/` of the branch `ep/message-parts` (D1). Read more has its own plan, `plans/2026-12-07-read-more/` of the branch `ep/read-more-ui`.

Paths: core `src/Simplex/Chat/`, Kotlin `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`, iOS `apps/ios/`, simplexmq at the commit of `cabal.project`, 475c496e. Lines are of master e574221e1.

## 1. Problem

A message contains at most 15,602 bytes of JSON (`Protocol.hs:997-1000`); a longer one is refused (`Store/Messages.hs:245-249`). Beside an image preview of up to 14,000 bytes (`Library/Commands.hs:179-180`), about 1,300 Latin characters fit, 750 Cyrillic or 500 Chinese. An image with a long text is the main case (D4).

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | Anyone posting an image with a long text, in a channel, a group or a contact chat | Sends it as one message |
| U2 | Anyone sending a long text, such as a log or an article, up to two times today's size | Sends it as one message |
| U3 | The author of a long message | Edits it; recipients get the new text |
| U4 | A recipient with an older app | Sees the whole message |
| U5 | Anyone replying to a long message | The reply is sent |
| U6 | A channel owner whose relay has an older version | Is told which relay prevents a long post |

## 3. Product surface

| Where | Today | After |
|---|---|---|
| Compose, a message over 15,602 bytes of JSON | Refused: "Message is too large!" on Android and desktop (Kotlin `model/SimpleXAPI.kt:1286-1296`), "Error sending message" on iOS (`Shared/Model/SimpleXAPI.swift:587-601, 648-654`) | Sent when it has up to 31,204 bytes and compresses into one message; otherwise refused as today |
| Edit, live message, forward | As compose | As compose (D3) |
| Reply | The quote contains the whole quoted text (`Library/Internal.hs:374-400`) | The quote contains its first 1,000 characters |
| A post over one message to a channel with an older relay | Refused as above | Refused with the alert of D6 |
| Older apps | — | Show the whole message, since 5.7 |
| The message in the chat | Drawn whole | As today |

What fits, measured:

![Characters in one message](images/1-01-what-fits.svg)

The alert of D6, decided for the earlier plan:

![The relay alert](images/1-03-relay-alert.svg)

## 4. Flows

### 4.1. A long message (U1, U2, U3)

```mermaid
sequenceDiagram
  participant A as Sender's app
  participant SC as Sender's core
  participant N as SMP server, channel relay
  participant RC as Recipient's core, any app since 5.7
  participant B as Recipient's app
  A->>SC: a message of up to 31,204 bytes of JSON, new or edited
  SC->>SC: over 15,602 bytes: compressed; refused when it does not fit one message
  SC->>N: one message
  N->>RC: one message; a relay forwards it compressed
  RC->>RC: decompressed, up to 65,536 bytes
  RC->>B: one item with the whole text
```

### 4.2. The sender's check (R1, R4)

```mermaid
flowchart LR
  M["Encoded message"] --> S{"Size of its JSON"}
  S -->|"up to 15,602 bytes"| T["Sent as today"]
  S -->|"15,603 to 31,204 bytes"| C{"Compressed, fits one message?"}
  S -->|"over 31,204 bytes"| E["Refused, today's alert"]
  C -->|"no"| E
  C -->|"yes, to a contact or a group"| Z["Sent compressed"]
  C -->|"yes, to a channel"| R{"Every relay of the new version?"}
  R -->|"yes"| Z
  R -->|"no"| AL["Refused, alert of D6"]
```

One message: 15,602 bytes; 13,380 to a contact with post-quantum encryption.

## 5. Principles and rules

| | Principle | Source |
|---|---|---|
| P1 | A long message is one message, compressed: it is sent, edited and received as a message is today. | D1, D2, D3 |

| | Rule | Source |
|---|---|---|
| R1 (U1, U2) | A message of up to 31,204 bytes of JSON, two times 15,602, is sent when its compressed body fits one message: 15,602 bytes, or 13,380 to a contact with post-quantum encryption, the limits with which messages are compressed on delivery today (`Library/Internal.hs:2557-2563, 2639-2649`). Otherwise it is refused before its item is saved, with today's alert. | D2 |
| R2 (U3) | An edit, a live message and a forward send the whole message, within R1. | D3 |
| R3 (U4) | Recipients accept up to 65,536 bytes after decompression, about four times one message, as every app since 6.4.10 does (`Protocol.hs:1014-1015, 1092-1099`); unchanged. | D2 |
| R4 (U1, U6) | Channel relays forward such a message, and send it in history, compressed. A post over 15,602 bytes to a channel whose relay has an older version is refused with the alert of D6. | D5, D6 |
| R5 | Group admins forward such a message compressed to members not yet connected to its author, and send it in history compressed. | D2 |
| R6 (U5) | A quote contains the first 1,000 characters of the quoted text. | D2 |

## 6. System design

```mermaid
flowchart LR
  subgraph S["Sender's device"]
    SA["App: unchanged, but the alert of D6"] --> SC["Core: compresses a message over 15,602 bytes; refuses one that does not fit"]
  end
  SC -->|"one message"| N["SMP servers"]
  N --> F["Channel relay, group admin: forwards and sends history compressed"]
  N --> RC["Recipient's core: decompresses, as since 5.7"]
  F --> RC
  RC --> RA["App: unchanged"]
```

The paths, beside option B of Q1:

![The paths](images/1-02-paths.svg)

Older apps and relays:

| Apps | A message over 15,602 bytes, compressed |
|---|---|
| 5.6 and older | Not read: 5.6 decompresses up to 15,610 bytes (v5.6.0 `Protocol.hs:577`) |
| 5.7 to 6.4.8 | Read, without a size limit (v6.4.8 `Protocol.hs:711`) |
| 6.4.10 and later | Read, up to 65,536 bytes (v6.4.10 `Protocol.hs:676, 715`) |
| Relays and group admins of released versions | Not forwarded: 6.4.11 encodes a forward within 15,602 bytes (v6.4.11 `Library/Subscriber.hs:1000-1006`); 7.1.6 marks such a forward "large" (v7.1.6 `Library/Subscriber.hs:4257-4263`) |

The chat versions of the core start at 9, of 6.0 (`Types.hs:2303-2304`).

What fits, in characters. Texts: blog posts (Latin), a CI log, the website and app translations (Cyrillic, Arabic, Chinese, Japanese), random base64. Image: 12 JPEG files of the repository cut to 14,000 bytes as previews; ranges are by image. Compression: zstd level 3, as the core compresses (simplexmq `src/Simplex/Messaging/Compression.hs:31, 43-45`).

| Text | Today | Today, image | R1 | R1, image | R1, image, to a contact |
|---|---|---|---|---|---|
| Latin | 15,100 | 1,300 | 30,500 | 10,200–16,500 | 5,000–14,800 |
| CI log | 13,900 | 1,200 | 28,000 | 15,200 | 7,800–15,200 |
| Cyrillic | 9,000 | 750 | 18,200 | 6,300–9,800 | 2,600–9,700 |
| Arabic | 9,200 | 740 | 18,700 | 6,500–10,000 | 2,800–9,600 |
| Chinese | 7,200 | 510 | 14,000 (13,400 to a contact) | 2,900–6,800 | 1,100–4,500 |
| Japanese | 6,600 | 540 | 13,500 | 3,700–7,200 | 1,800–5,600 |
| Random base64 | 15,500 | 1,300 | 20,600 (17,600 to a contact) | 6,400–11,300 | 3,400–8,400 |

One SMP message cannot be larger: the block is 16,384 bytes (simplexmq `src/Simplex/Messaging/Transport.hs:155-156`), and an agent message within it is at most 15,840 bytes, or 13,618 with post-quantum encryption (simplexmq `src/Simplex/Messaging/Agent/Protocol.hs:352-356`); a larger block changes every server and client.

## 7. Core types

```haskell
-- Protocol.hs
maxSndMsgLength :: Int
maxSndMsgLength = 2 * maxEncodedMsgLength -- 31,204 bytes of JSON, before compression

compressedFwdVersion :: VersionChat
compressedFwdVersion = VersionChat 24 -- relays forward messages over one message, compressed

maxQuotedTextLength :: Int
maxQuotedTextLength = 1000 -- characters

-- Controller.hs
data ChatErrorType
  = ...
  | CELargeMsgRelays {relays :: NonEmpty GroupMember} -- relays below compressedFwdVersion
```

Unchanged: `maxEncodedMsgLength`, 15,602; `maxEncodedMsgLengthPQ`, 13,380; `maxDecompressedMsgLength`, 65,536; the protocol messages; the API types, but the error.
