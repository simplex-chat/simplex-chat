# Directory search over streamed service replies: specification

Part 3 of the plan. Rules and reasons: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md).
Line numbers are of simplex-chat master at f596a3cac. The agent API is that of the streamed replies plan
in simplexmq, `plans/2026-12-15-rpc-continuation/3-spec.md`.
The directory's request, entry and cursor are those of [#7939][pr7939]; so is the apps' search.

## 1. Types

```haskell
-- Controller.hs

newtype StreamRef = StreamRef Text
  deriving (Eq, Ord, Show)

data ChatCommand
  = ...
  | APISendServiceRequest
      { userId :: UserId,
        sendTarget :: ConnectTarget 'CMContact,
        requestTimeout :: Maybe NominalDiffTime,
        signKey :: Maybe (C.StoredPrivateKey 'C.Ed25519),
        streamRef :: Maybe StreamRef,
        request :: J.Object
      }
  | APICancelServiceRequest {streamRef :: StreamRef}
  | APISendServiceResponseLines {userId :: UserId, requestId :: AgentInvId, lines :: NonEmpty J.Value}
  | ...

data ChatResponse
  = ...
  | CRServiceResponseLines
      { user :: User,
        streamRef :: StreamRef,
        lines :: [J.Value],
        replyEnd :: ServiceReplyEnd
      }
  | ...

data ChatEvent
  = ...
  | CEvtServiceResponseLines
      { user :: User,
        streamRef :: StreamRef,
        lines :: [J.Value],
        replyEnd :: ServiceReplyEnd
      }
  | CEvtServiceStreamError {user :: User, streamRef :: StreamRef, chatError :: ChatError}
  | ...

-- in ChatController: the open streams
serviceStreams :: TMap StreamRef ServiceStream

data ServiceStream = ServiceStream
  { laterBlobs :: TQueue ServiceStreamInput, -- written by the agent's handler and by cancel
    replyConnId :: TMVar ConnId -- filled when the first blob is received
  }

data ServiceStreamInput
  = SSIReply (Either AgentErrorType ServiceReply)
  | SSICancel

-- Protocol.hs: the line stream

data LineStream
  = LSBoundary -- every frame so far is complete
  | LSPartial (ByteString -> A.Result Compressed) -- a frame split between blobs: the parser's continuation

-- frames the lines and cuts them into blobs of firstReplyBlobLength, then nextReplyBlobLength
serviceLineBlobs :: NonEmpty J.Value -> Either String (NonEmpty ServiceReply)

-- decodes the lines completed by a blob; after a final blob, LSBoundary is required
decodeServiceLines :: LineStream -> ServiceReply -> Either String (LineStream, [J.Value])

-- Directory/Rpc.hs, in place of DirectoryResponse of #7939

data DirectoryResponseLine
  = DRLSearchPage {searchCursor :: Maybe SearchCursor, moreCount :: Int}
  | DRLEntry {entry :: DirectorySearchEntry}
  | DRLError {errorMessage :: Text}
```

## 2. State machines

The requester's core, for one stream. The agent's handler only writes each later blob to `laterBlobs`,
because it can be called before the command's thread has decoded the first blob.
The stream's thread, started by the command after the first blob, decodes the later blobs in order.

| State | `serviceStreams` | `replyConnId` | Thread | Next |
|---|---|---|---|---|
| Waiting | the reference | empty | the command's | Open, Closed |
| Open | the reference | filled | the stream's | Open, Closed |
| Closed | removed | — | none | — |

```text
command, the reference in use       -> error, nothing sent
command                             -> Waiting: the reference added; the agent call with the handler
Waiting + the first blob, more      -> Open:    the stream's thread started; the command returns its lines, more
Waiting + the first blob, final     -> Closed:  the command returns its lines, final
Waiting + the call fails            -> Closed:  the command fails
Waiting + cancel                    -> Closed:  the reference removed; at the first blob, cancelServiceRequest,
                                                and the command fails
Open    + SSIReply a blob, more     -> Open:    CEvtServiceResponseLines, more
Open    + SSIReply a blob, final    -> Closed:  CEvtServiceResponseLines, final
Open    + a frame or line not decoded -> Closed: cancelServiceRequest; CEvtServiceStreamError
Open    + SSIReply an error         -> Closed:  CEvtServiceStreamError
Open    + cancel                    -> Closed:  cancelServiceRequest; SSICancel ends the thread; no event
```

An event is sent for each blob in which a line is completed, and for the final blob.
Events of a stream can be received by the app before the command's result, so the app adds them
after the result's lines.

The directory, for one search request: the query of the page, then `APISendServiceResponseLines`
with the page line and the entries, or with one error line; it keeps nothing after it.

## 3. Flows

```mermaid
sequenceDiagram
  participant A as App
  participant C as Requester's core
  participant RA as Requester's agent
  participant DA as Directory's agent
  participant DC as Directory's core
  participant S as Directory service
  A->>C: APISendServiceRequest, streamRef s1, search
  C->>RA: sendServiceRequestAsync, handler
  RA->>DA: request
  DA->>DC: SREQ
  DC->>S: CEvtServiceRequest
  S->>DC: APISendServiceResponseLines: page line, 10 entries
  DC->>DA: sendServiceReplyAsync (more, blob 1)
  DC->>DA: sendServiceReplyNext (more, blob 2) ... (final, blob 6)
  DA->>RA: blob 1
  RA->>C: (replyConnId, more, blob 1)
  C->>A: CRServiceResponseLines s1: page line, entry 1, more
  DA->>RA: blobs 2 to 6
  RA->>C: handler: each blob
  C->>A: CEvtServiceResponseLines s1 with the entries of each blob, the last one final
```

## 4. Protocol and API

The line stream, in the blobs of one reply:

```abnf
stream = 1*frame ; the blobs' bytes in order; a frame can span blobs
frame = %s"0" shortLength line / %s"1" length2 compressedLine ; a Compressed value of simplexmq
shortLength = 1*1 OCTET ; a line of up to 180 bytes, not compressed
length2 = 2*2 OCTET ; Word16
compressedLine = <a zstd frame of the line, level 3>
line = <one JSON value, UTF-8, at most 65,536 bytes>
```

Packing: the frames are concatenated and cut into blobs: the first of `firstReplyBlobLength` bytes,
each later one of `nextReplyBlobLength`; the last blob, final, has the rest. Every blob is non-empty.

Decoding: a frame is parsed with attoparsec's `parse` of `Compressed`; `Partial` keeps the continuation
for the next blob, `Done` gives the frame and the rest of the blob. A frame is decompressed with
`limitDecompress1 maxDecompressedMsgLength` ([Protocol.hs:1014-1015][cp1014]); a line is parsed as JSON
with the nesting depth bounded as #7939 bounds service bodies.

The directory's response, one line each:

```json
{
  "type": "searchPage",
  "searchCursor": {"type": "members", "lastMembers": 1234, "lastGroupId": 567},
  "moreCount": 522
}
{
  "type": "entry",
  "entry": {"entryType": {"type": "group", "summary": {"currentMembers": 1234}}, "displayName": "…"}
}
{"type": "error", "errorMessage": "…"}
```

Each value is one line on the wire; it is shown here on several lines.

The page line is first; an error line is the only line of its response.
The request is that of #7939: `{"type": "search", "searchText": "…", "searchCursor": …}`.

Commands, with their responses:

- `/_service_request <userId> <target> [timeout=<s>] [sign_key=<key>] [stream=<ref>] <json>`:
  `CRServiceResponseLines` with `stream=`; `CRServiceResponse` without;
- `/_cancel_service_request <ref>`: `CRCmdOk`;
- `/_service_response_lines <userId> <requestId> <json array>`: `CRServiceReplyAccepted`.

Without `stream=`, one blob is read as before. When more follow, the request is cancelled and the command fails.
`CRServiceResponse` and `/_service_response` are unchanged.

## 5. Database

None.

## 6. Changes by module

src/Simplex/Chat/Controller.hs:

- the types of section 1 ([Controller.hs:449-450][ct449], [Controller.hs:888-889][ct888],
  [Controller.hs:1012-1013][ct1012]); `serviceStreams` in `ChatController`.

src/Simplex/Chat/Protocol.hs:

- `LineStream`, `serviceLineBlobs` and `decodeServiceLines`, beside the compressed batches
  ([Protocol.hs:1123-1128][cp1123]).

src/Simplex/Chat/Library/Commands.hs:

- `APISendServiceRequest` ([Commands.hs:1576-1577][cm1576]):
  - without a reference: through `sendServiceRequestTo`, as today;
  - with a reference: adds a `ServiceStream`; calls `sendServiceRequestAsync` with a handler that writes
    to `laterBlobs`; decodes the first blob; when more follow, starts the stream's thread, which decodes
    each later blob and sends its event with `toView'`; returns the first blob's lines.
- `sendServiceRequestBytes` ([Commands.hs:6570-6585][cm6570]): its handler is unused, as one blob is read;
  a request whose first blob is not final is cancelled, and the command fails.
- `APICancelServiceRequest`: removes the reference; calls `cancelServiceRequest` when `replyConnId` is filled,
  and writes `SSICancel`.
- `APISendServiceResponseLines`: `serviceLineBlobs`, then `sendServiceReplyAsync` for the first blob
  and `sendServiceReplyNext` for each later one.
- The parsers of the three commands ([Commands.hs:6982][cm6982], [Commands.hs:6991][cm6991]).

src/Simplex/Chat/View.hs:

- the terminal views of the new response and events, beside the service views ([View.hs:192-193][v192]).

bots/src/API/Docs/Commands.hs and Events.hs:

- `APISendServiceResponseLines` in "Service commands" ([Commands.hs:212-214][bd212]);
  `APICancelServiceRequest` and the new events among the undocumented ones, as `APISendServiceRequest` is;
- bots/api/COMMANDS.md, EVENTS.md and the TypeScript and Python types, regenerated.

apps/simplex-directory-service, from #7939:

- Directory/Rpc.hs: `DirectoryResponseLine`; every entry of a page of up to 10 is sent, in place of the page
  cut to fit one message.
- Directory/Service.hs: the search request answered with `APISendServiceResponseLines`.

The apps, from #7939, iOS and Kotlin alike:

- DirectorySearch: a line is decoded as `DirectoryResponseLine`; an entry is checked as #7939 checks it.
- OnlineSearchModel: the search is sent with a new stream reference; the cursor and the count are taken
  from the page line; entries are added from the command's result, then from each event of the reference,
  in order; events received before the command's result are kept until it; the search ends at the final event;
  at an error event, "Search failed, tap to retry" is shown with the results kept.
- On a change of the text, or when the search is left, the stream is cancelled by its reference.
- The API types: the new response and events.

cabal.project and scripts/nix/sha256map.nix: the simplexmq commit of the streamed replies.

## 7. Tests

| Rule | Test |
|---|---|
| R1, R2 | `serviceLineBlobs` then `decodeServiceLines`: the lines back, for blobs split at every byte of a frame |
| R2 | a line of up to 180 bytes is not compressed; a line over 65,536 bytes is refused before sending |
| R3, R4 | 12 lines in several blobs: the first blob's lines are returned; the rest are events; the last is final |
| R3 | a stream that ends inside a frame: `CEvtServiceStreamError` |
| R4 | without `stream=`, a one-blob response is `CRServiceResponse`, as the store service's tests check today |
| R5 | cancel after the first blob: `CRCmdOk`; the bot's next blob is not delivered; no event after it |
| R6 | the directory: the page line first, then 10 entries |
| R7 | the directory: the page after the cursor has the next 10 entries, without repeats |
| R6 | the directory: a page of 10 entries with full pictures is sent whole, in 6 or more blobs |
| R8 | the apps, on recorded core responses: an entry with a link that is not a group's or a channel's is skipped |
| R3 | the apps, on recorded core responses: rows are added after each event; the final event ends the spinner |
| R4 | the apps, on recorded core responses: an event before the command's result is added after its lines |
| R5 | the core: cancel before the first blob; at the first blob the request is cancelled, and no event follows |
| R5 | the apps: a change of the text sends `/_cancel_service_request` with the reference |

The core and directory tests are in tests/ChatTests and tests/Bots/DirectoryTests.hs;
the apps' tests are the snapshot tests of iOS and of Kotlin desktop, as in #7939.

## 8. Order of work

One pull request in simplex-chat, from branch `ep/directory-search`, titled `DO NOT MERGE` until the pull request
of the streamed replies in simplexmq is merged, with cabal.project referencing its commit:

1. The core:
   - the line stream with its tests;
   - the commands and events;
   - the views;
   - the bot API docs.
2. The directory: the search answered as lines, with its tests.
3. The apps: the changes of #7939 merged into the branch, once the owner confirms it;
   then the search filling in, with the tests on recorded core responses.

[pr7939]: https://github.com/simplex-chat/simplex-chat/pull/7939
[ct449]: ../../src/Simplex/Chat/Controller.hs#L449-L450
[ct888]: ../../src/Simplex/Chat/Controller.hs#L888-L889
[ct1012]: ../../src/Simplex/Chat/Controller.hs#L1012-L1013
[cp1014]: ../../src/Simplex/Chat/Protocol.hs#L1014-L1015
[cp1123]: ../../src/Simplex/Chat/Protocol.hs#L1123-L1128
[cm1576]: ../../src/Simplex/Chat/Library/Commands.hs#L1576-L1577
[cm6570]: ../../src/Simplex/Chat/Library/Commands.hs#L6570-L6585
[cm6982]: ../../src/Simplex/Chat/Library/Commands.hs#L6982
[cm6991]: ../../src/Simplex/Chat/Library/Commands.hs#L6991
[v192]: ../../src/Simplex/Chat/View.hs#L192-L193
[bd212]: ../../bots/src/API/Docs/Commands.hs#L212-L214
