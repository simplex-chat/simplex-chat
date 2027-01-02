# Directory search over streamed service replies: specification

Part 3 of the plan. Rules and reasons: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md).
Line numbers are of simplex-chat master at f596a3cac. The agent API is that of the streamed replies plan
in simplexmq, `plans/2026-12-15-rpc-continuation/3-spec.md`.
The directory's request, entry and cursor are those of [#7939][pr7939]; so is the apps' search.
The line limit, the results kept after an error and the base of the branch are as Q8, Q9 and Q10 recommend.

## 1. Types

```haskell
-- Controller.hs

newtype StreamRef = StreamRef Text
  deriving (Eq, Ord, Show)

data StreamParams = StreamParams
  { streamRef :: StreamRef,
    maxLines :: Int
  }

data ServiceResponseBody
  = SRBObject J.Object
  | SRBLines (NonEmpty J.Value)

data ChatCommand
  = ...
  | APISendServiceRequest
      { userId :: UserId,
        sendTarget :: ConnectTarget 'CMContact,
        requestTimeout :: Maybe NominalDiffTime,
        signKey :: Maybe (C.StoredPrivateKey 'C.Ed25519),
        streamParams :: Maybe StreamParams,
        request :: J.Object
      }
  | APISendServiceResponse {userId :: UserId, requestId :: AgentInvId, responseData :: ServiceResponseBody}
  | APICancelServiceRequest {streamRef :: StreamRef}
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
  { laterParts :: TQueue (Either AgentErrorType ServiceReply), -- written by the agent's handler
    replyConnId :: TMVar ConnId -- filled when the first part is received
  }

-- Protocol.hs: the line stream

data LineStream
  = LSBoundary -- every frame so far is complete
  | LSPartial (ByteString -> A.Result Compressed) -- a frame split between parts: the parser's continuation

-- the frames of the lines, one after another: one reply
encodeServiceLines :: NonEmpty J.Value -> Either String MsgBody

-- the first part: frames, or one object in a final part when it starts with '{' or 'X'
startServiceLines :: ServiceReply -> Either String (LineStream, [J.Value])

-- each later part: the lines completed in it; after the final part, LSBoundary is required
decodeServiceLines :: LineStream -> ServiceReply -> Either String (LineStream, [J.Value])

-- Directory/Rpc.hs, in place of DirectoryResponse of #7939

data DirectoryResponseLine
  = DRLEntry {entry :: DirectorySearchEntry}
  | DRLSearchPage {searchCursor :: Maybe SearchCursor, moreCount :: Int}
  | DRLError {errorMessage :: Text}
```

## 2. State machines

The requester's core, for one stream. The agent's handler only writes each later part to `laterParts`,
because it can be called before the command's thread has decoded the first part.
The stream's thread, started by the command after the first part, decodes the later parts in order.

| State | `serviceStreams` | `replyConnId` | Thread | Next |
|---|---|---|---|---|
| Waiting | the reference | empty | the command's | Open · Closed |
| Open | the reference | filled | the stream's | Open · Closed |
| Closed | removed | — | none | — |

```text
command, the reference in use     -> error, nothing sent
command                           -> Waiting: the reference added; the agent call with the handler
Waiting + the first part, more    -> Open:    the stream's thread started; the command returns its lines, more
Waiting + the first part, final   -> Closed:  the command returns its lines, final
Waiting + the first part with more lines than maxLines, or not decoded -> Closed:
                                              cancelServiceRequest when more follow; the command fails
Waiting + the call fails          -> Closed:  the command fails
Waiting + cancel                  -> Closed:  the reference removed; at the first part, cancelServiceRequest,
                                              and the command fails
Open    + a part, more            -> Open:    CEvtServiceResponseLines, more
Open    + a part, final           -> Closed:  CEvtServiceResponseLines, final
Open    + more lines than maxLines -> Closed: cancelServiceRequest; CEvtServiceStreamError
Open    + a frame or line not decoded -> Closed: cancelServiceRequest; CEvtServiceStreamError
Open    + the handler's error     -> Closed:  CEvtServiceStreamError
Open    + cancel                  -> Closed:  the reference removed; cancelServiceRequest; no event
any     + stop of chat            -> Closed:  serviceStreams cleared; the threads end; then the agent is closed,
                                              and it passes INACTIVE to the handlers of the open exchanges
```

The stream's thread reads `laterParts` and checks its reference in `serviceStreams` in one STM transaction,
and it ends when the reference is removed; so no event is sent after a cancel or a stop.
An event is sent for each part in which a line is completed, and for the final part.
Events of a stream can be received by the app before the command's result, so the app adds them
after the result's lines.

Without `stream=`, the reply is one part: the command returns its JSON object as `CRServiceResponse` as today.
A first part that more follow is cancelled, and the command fails.

The directory, for one search request: the query of the page, then `APISendServiceResponse` with `SRBLines`:
the entries and the page line, or one error line; it keeps nothing after it.
The directory's core receives `ERR`, `MERR` and `MERRS` of a reply connection, which it does not store,
as the error of an unknown connection, as for the reply of today ([Subscriber.hs:146-154][sb146]).

## 3. Flows

```mermaid
sequenceDiagram
  participant A as App
  participant C as Requester's core
  participant RA as Requester's agent
  participant DA as Directory's agent
  participant DC as Directory's core
  participant S as Directory service
  A->>C: APISendServiceRequest with stream s1 and at most 11 lines, search
  C->>RA: sendServiceRequestAsync, handler
  RA->>DA: request
  DA->>DC: SREQ
  DC->>S: CEvtServiceRequest
  S->>DC: APISendServiceResponse, SRBLines with 10 entries and the page line
  DC->>DA: sendServiceReplyAsync, the frames as one reply
  Note over DA: the reply cut into 6 parts
  DA->>RA: part 1
  RA->>C: (replyConnId, more, part 1)
  C->>A: CRServiceResponseLines s1 with entry 1, more
  DA->>RA: parts 2 to 6
  RA->>C: handler, each part
  C->>A: CEvtServiceResponseLines s1 with the entries of each part, the page line in the final one
```

## 4. Protocol and API

The line stream, in one reply:

```abnf
reply = 1*frame / object ; frames, or one object in one part, as before
frame = %s"0" shortLength line / %s"1" length2 compressedLine ; a Compressed value of simplexmq
shortLength = 1*1 OCTET ; a line of up to 180 bytes, not compressed
length2 = 2*2 OCTET ; Word16
compressedLine = <a zstd frame of the line, level 3>
line = <one JSON value, UTF-8, at most 65,536 bytes>
object = <a JSON object starting with "{", or "X" with a compressed batch of one, as in #7939>
```

The agent cuts the reply into parts; a frame can span parts.

Decoding: the first byte of the first part sets the form: `0` or `1`, frames; `{` or `X`, one object,
in a part that is final.
A frame is parsed with attoparsec's `parse` of `Compressed`; `Partial` keeps the continuation for the next part,
and `Done` gives the frame and the rest of the part, so each byte is read once.
A frame is decompressed with `limitDecompress1 maxDecompressedMsgLength` ([Protocol.hs:1014-1015][cp1014]);
a line is parsed as JSON with the nesting depth bounded as #7939 bounds service bodies.

The directory's response, one line each:

```json
{
  "type": "entry",
  "entry": {"entryType": {"type": "group", "summary": {"currentMembers": 1234}}, "displayName": "…"}
}
{
  "type": "searchPage",
  "searchCursor": {"type": "members", "lastMembers": 1234, "lastGroupId": 567},
  "moreCount": 522
}
{"type": "error", "errorMessage": "…"}
```

Each value is one line on the wire; it is shown here on several lines.

The entries come first and the page line last; an error line is the only line of its response.
The request is that of #7939: `{"type": "search", "searchText": "…", "searchCursor": …}`.
A request of this type is answered with lines; its requester reads them (R14).

Commands, with their responses:

- `/_service_request <userId> <target> [timeout=<s>] [sign_key=<key>] [stream=<ref> max_lines=<n>] <json>`:
  `CRServiceResponseLines` with `stream=`; `CRServiceResponse` without;
- `/_cancel_service_request <ref>`: `CRCmdOk`;
- `/_service_response <userId> <requestId> [stream=on] <json>`: `CRServiceReplyAccepted`, as today;
  the JSON is an object, or with `stream=on` an array of lines.

## 5. Database

None.

## 6. Changes by module

src/Simplex/Chat/Controller.hs:

- the types of section 1 ([Controller.hs:449-450][ct449], [Controller.hs:888-889][ct888],
  [Controller.hs:1012-1013][ct1012]); `serviceStreams` in `ChatController`.

src/Simplex/Chat/Protocol.hs:

- the line stream, beside the compressed batches ([Protocol.hs:1123-1128][cp1123]):
  - `LineStream`;
  - `encodeServiceLines`;
  - `startServiceLines`;
  - `decodeServiceLines`.

src/Simplex/Chat/Library/Commands.hs:

- `APISendServiceRequest` ([Commands.hs:1576-1577][cm1576]):
  - without stream parameters: through `sendServiceRequestTo`, as today;
  - with them: adds a `ServiceStream`; calls `sendServiceRequestAsync` with a handler that writes to `laterParts`;
    decodes the first part with `startServiceLines`; when more follow, starts the stream's thread, which decodes
    each later part, counts the lines and sends its event with `toView'`; returns the first part's lines.
- `sendServiceRequestBytes` ([Commands.hs:6570-6585][cm6570]): passes a handler that ignores later parts;
  a first part that more follow is cancelled with `cancelServiceRequest`, and the command fails.
- `APISendServiceResponse` ([Commands.hs:1578-1581][cm1578]): `SRBObject` compressed to one message
  with `compressServiceBody` of #7939, as #7939 does; `SRBLines` with `encodeServiceLines`;
  either is one body for `sendServiceReplyAsync`.
- `APICancelServiceRequest`: removes the reference, and calls `cancelServiceRequest` when `replyConnId` is filled.
- `stopChatController` clears `serviceStreams` before `disconnectAgentClient`, so that no event follows
  the handlers' `INACTIVE` ([Commands.hs:388-418][cm388]).
- The parsers of the commands ([Commands.hs:6982][cm6982], [Commands.hs:6991][cm6991]).

src/Simplex/Chat/View.hs:

- the terminal views of the new response and events, beside the service views ([View.hs:192-193][v192]).

bots/src/API/Docs/Commands.hs and Events.hs:

- the `stream=on` option of `APISendServiceResponse` in "Service commands" ([Commands.hs:212-214][bd212]);
- `APICancelServiceRequest` and the new events among the undocumented ones, as `APISendServiceRequest` is;
- bots/api/COMMANDS.md, EVENTS.md and the TypeScript and Python types, regenerated.

apps/simplex-directory-service, from #7939:

- Directory/Rpc.hs: `DirectoryResponseLine`; every entry of a page of up to 10 is sent, then the page line,
  in place of the page cut to fit one message.
- Directory/Service.hs: the search request answered with `APISendServiceResponse` and `SRBLines`.

The apps, from #7939, iOS and Kotlin alike:

- DirectorySearch: a line is decoded as `DirectoryResponseLine`; an entry is checked as #7939 checks it.
- OnlineSearchModel:
  - the search is sent with a new stream reference and 11 lines at most;
  - entries are added from the command's result, then from each event of the reference, in order;
    events received before the command's result are kept until it;
  - the cursor and the count are taken from the page line, at the end of the page;
  - at an error event, "Search failed, tap to retry" is shown with the results kept; Retry sends the request
    with the cursor of the page before, and entries already shown are skipped by their link, as #7939 does.
- On a change of the text, or when the search is left, the stream is cancelled by its reference.
- The API types: the new response and events.

cabal.project and scripts/nix/sha256map.nix: the simplexmq commit of the streamed replies.

## 7. Tests

| Rule | Test |
|---|---|
| R1, R2 | the encoded lines cut at every byte, then decoded part by part: the same lines back |
| R2 | a line of up to 180 bytes is not compressed |
| R9 | a line over 65,536 bytes: refused before sending, and a received frame over the limit ends the stream |
| R3, R4 | 12 lines in several parts: the first part's lines are returned; the rest are events; the last is final |
| R3 | a stream that ends inside a frame: `CEvtServiceStreamError` |
| R14 | without `stream=`, a reply of lines in several parts: the request is cancelled, and the command fails |
| R4 | without `stream=`, the store service's tests pass as today |
| R5 | cancel after the first part: `CRCmdOk`; no event after it |
| R5 | cancel before the first part: at the first part the request is cancelled, and no event follows |
| R6 | the directory: 10 entries, then the page line |
| R7 | the directory: the page after the cursor has the next 10 entries, without repeats |
| R6 | the directory: a page of 10 entries with full pictures is sent whole, in 6 or more parts |
| R11 | `serviceStreams` is empty after a final part, an error, a cancel and a stop |
| R12 | a reply of more lines than `max_lines`: `CEvtServiceStreamError`, and the request is cancelled |
| R12 | more lines than `max_lines` in a first part that more follow: the request is cancelled; the command fails |
| R14 | a `stream=` request answered with one object: one line, final |
| R14 | `startServiceLines` on a first part that starts with `{` and that more follow: an error |
| R14 | a bot's reply of one object longer than one message: the reply command fails, as in #7939 |
| R8 | the apps, on recorded core responses: an entry with a link that is not a group's or a channel's is skipped |
| R3 | the apps, on recorded core responses: rows are added after each event; the final event ends the spinner |
| R4 | the apps, on recorded core responses: an event before the command's result is added after its lines |
| R13 | the apps, on recorded core responses: an error after 3 entries keeps them; Retry adds the other 7 once |
| R5 | the apps: a change of the text sends `/_cancel_service_request` with the reference |
| R10 | the apps: the consent tests of #7939 pass |

The core and directory tests are in tests/ChatTests and tests/Bots/DirectoryTests.hs;
the apps' tests are the snapshot tests of iOS and of Kotlin desktop, as in #7939.

## 8. Order of work

One pull request in simplex-chat, titled `DO NOT MERGE` until the pull request of the streamed replies
in simplexmq is merged, with cabal.project referencing its commit.
The branch continues #7939 from its head, once the owner confirms it (Q10), and every step waits for that answer:
step 1 builds on #7939's service bodies, its option to answer service requests and its rejection with a reason;
step 2 on its directory `search`, its cursor and its `deServiceRequest`; step 3 on its apps' search.

1. The core:
   - the line stream with its tests;
   - the commands and events, with one part without `stream=`;
   - the views;
   - the bot API docs.
2. The directory: the search answered as lines, with its tests.
3. The apps: the search filling in, with the tests on recorded core responses.

[pr7939]: https://github.com/simplex-chat/simplex-chat/pull/7939
[ct449]: ../../src/Simplex/Chat/Controller.hs#L449-L450
[ct888]: ../../src/Simplex/Chat/Controller.hs#L888-L889
[ct1012]: ../../src/Simplex/Chat/Controller.hs#L1012-L1013
[cp1014]: ../../src/Simplex/Chat/Protocol.hs#L1014-L1015
[cp1123]: ../../src/Simplex/Chat/Protocol.hs#L1123-L1128
[cm388]: ../../src/Simplex/Chat/Library/Commands.hs#L388-L418
[cm1576]: ../../src/Simplex/Chat/Library/Commands.hs#L1576-L1577
[cm1578]: ../../src/Simplex/Chat/Library/Commands.hs#L1578-L1581
[cm6570]: ../../src/Simplex/Chat/Library/Commands.hs#L6570-L6585
[cm6982]: ../../src/Simplex/Chat/Library/Commands.hs#L6982
[cm6991]: ../../src/Simplex/Chat/Library/Commands.hs#L6991
[sb146]: ../../src/Simplex/Chat/Library/Subscriber.hs#L146-L154
[v192]: ../../src/Simplex/Chat/View.hs#L192-L193
[bd212]: ../../bots/src/API/Docs/Commands.hs#L212-L214
