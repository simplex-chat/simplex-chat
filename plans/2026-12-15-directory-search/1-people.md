# Directory search over streamed service replies

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Specification: [3-spec.md](3-spec.md).
Open questions: [questions.md](questions.md).
It builds on the plan of streamed replies in simplexmq, `plans/2026-12-15-rpc-continuation/`:
a service request is answered by opaque blobs in order, the first returned by the call,
the others passed to a handler, the last one marked final.

Words:

- *Line*: one JSON value of a response; a response is a sequence of lines, as in JSONL.
- *Frame*: one line compressed alone, with its length before it.
- *Blob*: the bytes of one reply message; frames are packed into blobs, and a frame can span two blobs.
- *Stream reference*: the app's name of one request, in its first response and in the events of the others.
- *Directory*: the SimpleX Directory bot, `apps/simplex-directory-service`.
- *#7939*: the draft pull request of directory search in the apps, by spaced4ndy.

Line numbers are of simplex-chat master at f596a3cac.

## 1. Problem

People search the directory only in a chat with its bot.
In the draft [#7939][pr7939], the apps search it over one service reply,
so a page of results with pictures is cut to what fits one message, often one entry.
A page of 10 should be sent in a few messages and shown as they arrive.

| What | Today | Code |
|---|---|---|
| Directory search | text in a chat with the bot; `/next` for the next 10 | [README.md:130-137][dreadme] |
| Next page | the contact's search and last group, kept 5 minutes | [Service.hs:1076-1088][ds1076] |
| Requester's command | `/_service_request` waits for one response, a JSON object | [Commands.hs:1576-1577][cm1576] |
| Bot's command | `/_service_response`: one response, a JSON object | [Commands.hs:1578-1581][cm1578] |
| #7939, a draft | one response of a page cut to fit; the apps' search with its consent switch | [#7939][pr7939] |
| Compression | zstd at level 3 of one value at a time, with its length | [Compression.hs:28-66][mqz] |

## 2. User stories

| | Who, when | Outcome needed |
|---|---|---|
| U1 | A person searching the directory in the app | Up to 10 results with pictures, shown as they arrive |
| U2 | The same person, for more results | The next 10 with Load more, without repeats |
| U3 | A person who changes the search text | The old search stops |
| U4 | A directory operator | Serves search without keeping a session for each person |
| U5 | A bot author | Answers with many lines, read by the requester's core line by line |

## 3. Product surface

- Apps: the search of #7939, with results added as they arrive ([1-03](images/1-03-filling.svg)).
- Chat API, requester: `/_service_request` with `stream=<ref>` returns the lines of the first reply;
  the lines of each later reply are an event with the reference; the last one is marked final.
- Chat API, requester: `/_cancel_service_request <ref>`.
- Chat API, bot: with `/_service_response_lines` a bot sends a response of lines; the core packs them into blobs.
- Directory: the search request of #7939, answered as a stream of lines.
- Bot API docs and the TypeScript and Python types: the new commands and events.

## 4. Flows

A search on a slow network, 1 s a round trip, with the first page of the directory's listing
([1-01](images/1-01-layers.svg), [1-03](images/1-03-filling.svg)):

```mermaid
sequenceDiagram
  participant A as App
  participant C as Requester's core
  participant D as Directory's core
  participant S as Directory service
  A->>C: /_service_request stream=s1 search "privacy"
  C->>D: request, through the agents
  D->>S: serviceRequest
  S->>D: /_service_response_lines: the page line, then 10 entries
  D->>C: blob 1: the page line and entry 1, at 2.5 s
  C->>A: the command returns: the page line, entry 1
  D->>C: blob 2, at 3.5 s
  C->>A: event s1: entries 2 and 3
  D->>C: blobs 3 to 6, 1 s apart
  C->>A: events s1 with entries 4 to 10, the last one final at 7.5 s
  Note over A,C: Load more: a new request with the text and the cursor
```

## 5. Principles and rules

- **R1** (U1, U5; D6). A streamed response is a sequence of lines, each one JSON value.
- **R2** (U1, U5; D7). Each line is compressed alone and framed with its length.
  Frames are packed into blobs, as many as fit; a frame can span two blobs.
- **R3** (U1; D5). The requester's core decodes each line as soon as its frame is complete,
  and passes the lines of each blob to the app at once.
- **R4** (U1; D2). The command returns the lines of the first blob;
  the lines of each later blob are an event with the stream reference, and the last event is marked final.
- **R5** (U3). The app cancels a search by its reference; the core deletes the request's reply queue.
- **R6** (U1, U2; D6). A search response is the page line first, with the cursor and the number of matches left,
  then up to 10 entries.
- **R7** (U2, U4). The next page is requested with the same text and the cursor of the page before;
  the directory keeps nothing between requests.
- **R8** (U1; #7939). The apps treat entries as data: plain text, checked pictures,
  and links of groups and channels only.
- **R9** (U5). A line is at most 65,535 bytes after compression and 65,536 before;
  a larger line ends the stream with an error.
- **R10** (U1; #7939). The search text is sent only after the person agrees, with the switch of #7939.
- **R11** (U1; D3). The core keeps nothing of a request after its end.

## 6. System design

The layers of a search response ([1-01](images/1-01-layers.svg)):

```mermaid
flowchart TB
  subgraph App["Directory and app: the search protocol"]
    L["Lines: the page line, then the entries"]
  end
  subgraph Core["Chat core, both ends: the line stream"]
    F["Each line compressed alone, framed with its length"]
    P["Frames packed into blobs; a frame can span two blobs"]
  end
  subgraph Agent["Agent, simplexmq: streamed replies"]
    B["Opaque blobs in order; the first returned, the rest to the handler, the last final"]
  end
  L --> F --> P --> B
```

| Component | Change |
|---|---|
| Chat core | `stream=` on `/_service_request`; events of later lines; cancel; `/_service_response_lines` |
| Chat core | the line stream: frames of compressed lines packed into blobs, and decoded as blobs arrive |
| Directory | the search of #7939, answered as lines; no fitting of a page to one message |
| Apps | the results of #7939's search added from the events; Load more with the cursor |
| Bot API | the commands and events, in docs and in the TypeScript and Python types |

How the entries compress, measured on the directory's listing ([1-02](images/1-02-packing.svg)).
Data: [directory.simplex.chat/data/listing.json][listing] and its pictures, on 2026-12-16:
532 groups and channels, 520 with a picture; pages of 10 by members, 54 pages.
zstd at level 3, as the core compresses today; times at 1 s a round trip, the first message at 2.5 s.

| Measure | Median | 10% | 90% | Largest |
|---|---|---|---|---|
| An entry as a line, with its picture | 12,327 bytes | 9,979 | 12,822 | 13,059 |
| The entry compressed alone | 8,875 bytes | 6,260 | 9,512 | 9,889 |
| Messages for a page of 10 | 7 | 6 | 7 | 8 |
| All 10 shown | 8.5 s | 7.5 s | 8.5 s | 9.5 s |

- The first entry is in the first message on every page: shown at 2.5 s, and at 0.25 s at 100 ms a round trip.
- A later message contains 1.6 entries on average; 307 of the 532 entries are split between two messages.
- The pictures are JPEG and PNG in base64; with compression its overhead is removed, and lines are 28% smaller.
- A page compressed as one stream is 5.3% smaller, and one message shorter on 12 of 54 pages.
- Without pictures, the entries compressed alone are 2.17 times one stream a page: 180,020 against 82,967 bytes
  for all pages; a page of 10 fits the first message either way.
- With a dictionary trained on the listing's text, the text is 61% smaller, but whole entries only 2% smaller.
- With thumbnails of up to 4,000 bytes, a page would take 4 messages, and all 10 would be shown at 5.5 s.

What the directory learns of a search: the text and the cursor; the time; the host of the reply router.
Profiles and IP addresses stay unknown to it; two searches can be linked only by their text and cursor.

Design choices, each with its reason:

- **Each line compressed alone (D7).** An entry is decoded as soon as its frame is complete, without the blobs
  before it; the cost against one stream is 5.3% of bytes and one message on 12 of 54 pages.
  A trained dictionary is left out: whole entries are 2% smaller, and every app and the directory
  would keep the same dictionary.
- **The frame of the core's compression.** A frame is a `Compressed` value of simplexmq, as in compressed batches
  ([Protocol.hs:1123-1124][cp1123]): a tag, a 2-byte length, the bytes; a line of up to 180 bytes is not compressed.
- **The page line first.** The page, its cursor and the number of matches left come from one query
  ([Store.hs:347-406][dstore]), so they are known before the first entry and take about 100 bytes of the first message.
  The end of the page is the final mark of the reply, so it needs no line.
- **The line stream in the chat core (D8).** The apps and the directory both run the chat core,
  so the encoding of blobs is written once, above the agent.
- **Blobs filled by the core.** The bot passes all lines of a response; the core frames them and cuts the frames
  into blobs of the largest size the agent states. The bot needs no blob sizes.
- **The cursor of #7939.** It is the sort key and the group ID of the last entry; with the text repeated,
  the next page is read as `/next` reads it, and the directory keeps no session, because a service request
  has no contact to keep it for ([Service.hs:99][ds99]).
- **A stream asked for by the request.** With `stream=`, the core accepts more than one blob and decodes lines,
  as R9 of the streamed replies plan requires. Without it, a request gets one JSON object as today.
- **The stream reference given by the app.** The app matches events to the search, and cancels it, by it.
- **Pictures as in #7939 (Q6).** Each entry has the group's picture, and the apps show it as #7939 does,
  so the look of the results is the look of #7939.

## 7. Core types

```haskell
-- Controller.hs, the requester
newtype StreamRef = StreamRef Text

APISendServiceRequest -- the fields of today, and:
  { ...
    streamRef :: Maybe StreamRef -- with it, the response is a stream of lines
  }
APICancelServiceRequest {streamRef :: StreamRef}

CRServiceResponseLines -- the lines of the first blob
  { user :: User,
    streamRef :: StreamRef,
    lines :: [J.Value],
    replyEnd :: ServiceReplyEnd
  }
CEvtServiceResponseLines -- the lines of each later blob, with the same fields
  { user :: User,
    streamRef :: StreamRef,
    lines :: [J.Value],
    replyEnd :: ServiceReplyEnd
  }
CEvtServiceStreamError {user :: User, streamRef :: StreamRef, chatError :: ChatError}

-- Controller.hs, the bot
APISendServiceResponseLines {userId :: UserId, requestId :: AgentInvId, lines :: NonEmpty J.Value}

-- Directory/Rpc.hs, the lines of a search response
data DirectoryResponseLine
  = DRLSearchPage {searchCursor :: Maybe SearchCursor, moreCount :: Int}
  | DRLEntry {entry :: DirectorySearchEntry} -- the entry of #7939
  | DRLError {errorMessage :: Text}
```

Commands:

- `/_service_request <userId> <target> [timeout=<s>] [sign_key=<key>] [stream=<ref>] <json>`
- `/_cancel_service_request <ref>`
- `/_service_response_lines <userId> <requestId> <json array of lines>`

[pr7939]: https://github.com/simplex-chat/simplex-chat/pull/7939
[listing]: https://directory.simplex.chat/data/listing.json
[dreadme]: ../../apps/simplex-directory-service/README.md#1-searching
[ds99]: ../../apps/simplex-directory-service/src/Directory/Service.hs#L99
[ds1076]: ../../apps/simplex-directory-service/src/Directory/Service.hs#L1076-L1088
[dstore]: ../../apps/simplex-directory-service/src/Directory/Store.hs#L347-L406
[cm1576]: ../../src/Simplex/Chat/Library/Commands.hs#L1576-L1577
[cm1578]: ../../src/Simplex/Chat/Library/Commands.hs#L1578-L1581
[cp1123]: ../../src/Simplex/Chat/Protocol.hs#L1123-L1124
[mqz]: https://github.com/simplex-chat/simplexmq/blob/ab2e289d/src/Simplex/Messaging/Compression.hs#L28-L66
