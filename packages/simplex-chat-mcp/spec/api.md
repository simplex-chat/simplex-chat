# SimpleX MCP server: API

> The seven MCP tools, the agent control chat commands, replies and cards, and the CLI of `@simplex-chat/mcp` 0.3.0. The Claude Code plugin's tools, groups, channel, socket protocol, commands and files are in section 4.
>
> Related specs: [README](README.md) | [Architecture](architecture.md) | [Flows](flows.md)

**Source:** [`tools.ts`](../src/tools.ts) | [`control.ts`](../src/control.ts) | [`cli.ts`](../src/cli.ts) | [`messages.ts`](../src/messages.ts) | [`actions.ts`](../src/actions.ts) | [`session.ts`](../src/session.ts) | [`service.ts`](../src/service.ts) | [`hub.ts`](../src/hub.ts) | [`main-group.ts`](../src/main-group.ts) | [`hook.ts`](../src/hook.ts) | [`owner.ts`](../src/owner.ts) | [`protocol.ts`](../src/protocol.ts)

---

## Table of contents

1. [Tools](#1-tools)
   - [1.1 Common rules](#11-common-rules)
   - [1.2 `connect`](#12-connect)
   - [1.3 `send`](#13-send)
   - [1.4 `receive`](#14-receive)
   - [1.5 `download`](#15-download)
   - [1.6 `list`](#16-list)
   - [1.7 `leave`](#17-leave)
   - [1.8 Message, file and command objects](#18-message-file-and-command-objects)
   - [1.9 Action refusals](#19-action-refusals)
   - [1.10 `search`](#110-search)
2. [Agent control chat](#2-agent-control-chat)
   - [2.1 Commands and replies](#21-commands-and-replies)
   - [2.2 Cards](#22-cards)
   - [2.3 Other posts](#23-other-posts)
   - [2.4 Membership messages](#24-membership-messages)
   - [2.5 Group profile](#25-group-profile)
3. [CLI](#3-cli)
   - [3.1 `serve`](#31-serve)
   - [3.2 `register`](#32-register)
   - [3.3 Exit codes and messages](#33-exit-codes-and-messages)
   - [3.4 Terminal lines](#34-terminal-lines)
4. [Claude Code plugin](#4-claude-code-plugin)
   - [4.1 Tools in the plugin](#41-tools-in-the-plugin)
   - [4.2 Main group](#42-main-group)
   - [4.3 Session groups](#43-session-groups)
   - [4.4 Tool results in the plugin](#44-tool-results-in-the-plugin)
   - [4.5 Channel](#45-channel)
   - [4.6 Socket protocol](#46-socket-protocol)
   - [4.7 Plugin commands](#47-plugin-commands)
   - [4.8 Plugin options, files and hook output](#48-plugin-options-files-and-hook-output)

---

## 1. Tools

### 1.1 Common rules

<a id="common-rules"></a>

| Rule | Code |
|---|---|
| Tools are registered on each per-request `McpServer` with description, input schema, output schema and, in mode `host`, `_meta: {"anthropic/requiresUserInteraction": true}` for `connect`, `send`, `download` and `leave` | [`definitions`, `registerTools`, `AgentTools.register`](../src/tools.ts) |
| Tool descriptions and server instructions; the instructions name the agent's display name | [`connectDescription` to `leaveDescription`, `instructions`](../src/tools.ts), [`startAgent`](../src/serve.ts) |
| Arguments are validated by the SDK; a failure is a result with `isError: true` and the text `Input validation error: Invalid arguments for tool NAME: ERRORS` | [`McpServer.validateToolInput`](../node_modules/@modelcontextprotocol/server/dist/mcp-BumlNux0.cjs) |
| `additionalProperties: false` is set in every input schema | [`connectSchema`, `sendSchema`, `receiveSchema`, `listSchema`, `leaveSchema`, `downloadSchema`](../src/tools.ts) |
| A result is sent as `structuredContent` and as its JSON in one text item | [`AgentTools.call`](../src/tools.ts) |
| A tool error is sent as `isError: true` with one text item: the `ToolError` text, or the `errorText` of other errors | [`AgentTools.call`](../src/tools.ts), [`errorText`](../src/log.ts) |
| An aborted call ends with the result `Cancelled.`, `isError: true`, which the SDK discards | [`cancelled`, `registerTools`](../src/tools.ts) |
| With a `progressToken` in `_meta`, `notifications/progress` is sent at the start of each wait and every 60 s, with `progress` 0, 1, 2, ... and a `message` | [`toolCall`](../src/tools.ts), [`reportProgress`](../src/messages.ts) |
| The call is aborted when the client closes the response stream or sends `notifications/cancelled`; the action is kept | [`Protocol._oncancel`, `_onclose`](../node_modules/@modelcontextprotocol/server/dist/src-BhnGYybN.cjs) |
| A call with the same tool and action fields as an action in memory is attached to it. The key is the JSON array of the session number, the tool and the fields, with the session number `undefined` for `serve` | [`actionKey`, `AgentTools.action`](../src/tools.ts), [`Actions.find`](../src/actions.ts) |
| Messages are marked read after the last wait of a call that is not aborted | [`AgentTools.connectedChat`, `sendResult`, `receive`](../src/tools.ts) |

Action fields of the key:

| Tool | Fields |
|---|---|
| `connect` | `target`<br>`incognito` (default `false`)<br>`message` (default `null`) |
| `send` | `chat`<br>`text` (default `null`)<br>`file` (default `null`)<br>`as` (default `null`)<br>`reply_to` (default `null`)<br>`mention` (default `null`) |
| `download` | `chat`<br>`item` |
| `leave` | `chat` |

Result status of the four action tools ([`actionResult`](../src/tools.ts)):

| Status | Meaning | Extra fields |
|---|---|---|
| `done` | performed | per tool |
| `failed` | failure of the card post, the counter write or the perform, or loss of the control chat | `error` |
| `rejected` | an approver sent `/reject` | |
| `expired` | no decision before the expiry time | |
| `known` | `connect` only: the target is an existing chat past the prepared state; no action | chat fields |
| `performing` | `download` only: `wait` passed after the approval; the download continues | |

### 1.2 `connect`

<a id="tool-connect"></a>Handler: [`AgentTools.connect`](../src/tools.ts). Perform: [`performConnect`](../src/tools.ts). Schemas: input [`connectSchema`](../src/tools.ts), output [`connectOutput`](../src/tools.ts).

Input:

| Field | Type | Range | Default | Rule |
|---|---|---|---|---|
| `target` | string | 1 character or more | required | SimpleX link (`https://...`, `simplex:/...`), contact name `@name.simplex` or channel name `#name.simplex`; whitespace refused |
| `incognito` | boolean | | `false` | `true`: the join methods take `incognito` true |
| `message` | string | 1 to 2000 characters | | first message of a contact request; plans with `takesMessage` only |
| `wait` | number | 0 to 86400 | 60 | seconds from the approval: for the other side to accept and, with `message`, for its first reply |
| `idle` | number | 1 to 300 | 30 | seconds without a new message, after which the server ends the wait for messages |

Output fields by case:

| Case | Fields | Code |
|---|---|---|
| `known` | `status` and the chat fields of the known chat. The plugin's rules for a known chat are in [4.1](#41-tools-in-the-plugin) | [`AgentTools.connect`, `ownChat`](../src/tools.ts) |
| `done`, chat unknown | `action`, `status`, `type`, `connected: false`, plan fields `name`, `peer_type`, `description`, `welcome`, `commands`, `known_as` when present | [`AgentTools.connectResult`, `planFields`](../src/tools.ts) |
| `done`, chat known | `action`, `status`, chat fields, `messages` | [`AgentTools.connectedChat`](../src/tools.ts) |
| `failed` | `action`, `status`, `error` | [`AgentTools.actionResult`](../src/tools.ts) |
| `rejected`, `expired` | `action`, `status` | [`AgentTools.actionResult`](../src/tools.ts) |

<a id="chat-fields"></a>Chat fields ([`chatFields`](../src/tools.ts)):

| Field | Contact | Group, business chat or channel |
|---|---|---|
| `chat` | `@contactId` | `#groupId` |
| `type` | `contact` | `business` with `businessChat`; `channel` with `useRelays` or group type `channel`; otherwise `group` |
| `name` | profile display name | group display name |
| `simplex_name` | `@` + `contactDomain.domain` when verified | `#` + `groupDomainClaim.domain` when verified |
| `peer_type` | profile peer type, when present | from the plan, when present |
| `description` | profile `shortDescr` | group `shortDescr` |
| `welcome` | from the plan: link data message | group `description` |
| `commands` | profile `preferences.commands` | `groupPreferences.commands` |
| `known_as` | incognito: `customUserProfile` of `apiContactInfo` | incognito: the membership's display name |
| `role` | | the agent's member role |
| `connected` | active connection status `ready` | membership status `connected` or `complete` |

`messages`: message items among the last 50 items of the chat when the result is built, replaced by their collected copies, followed by the items collected since the connection; live items are left out; new items are marked read ([`AgentTools.connectedChat`](../src/tools.ts)).

Tool errors:

| Text | Condition | Code |
|---|---|---|
| `Not a SimpleX link or name: TARGET` | whitespace in `target`, or `invalidConnReq` from `apiConnectPlan` | [`AgentTools.plan`](../src/tools.ts) |
| an app error text, for example `Name not found: This SimpleX name is not registered. Please check the name.`, or `SimpleX error: CHAIN: DETAILS` | other errors of `apiConnectPlan`, or a plan of type `error` | [`AgentTools.plan`, `classifyPlan`](../src/tools.ts), [`chatErrorText`](../src/log.ts) |
| `TARGET can't be joined now: PLAN.` | `invitationLink` other than `ok` and `known`<br>`contactAddress` other than `ok`, `known`, `contactViaAddress` and `connectingConfirmReconnect`<br>`groupLink` other than `ok`, `known` and `connectingConfirmReconnect` | `notJoinable` in [`classifyPlan`](../src/tools.ts) |
| `message: TARGET is not a contact or business address with short link data, or its contact exists without a connection.` | `message` given and the plan has `takesMessage: false` | [`AgentTools.connect`](../src/tools.ts) |
| refusals | see [1.9](#19-action-refusals) | |

`takesMessage` is `true` for a contact address with short link data, for a known prepared contact, and for a known prepared business group ([`classifyPlan`](../src/tools.ts)).

### 1.3 `send`

<a id="tool-send"></a>Handler: [`AgentTools.send`](../src/tools.ts). Result: [`sendResult`](../src/tools.ts). Perform: [`performSend`](../src/tools.ts). Schemas: input [`sendSchema`](../src/tools.ts), output [`sendOutput`](../src/tools.ts).

Input:

| Field | Type | Range | Default | Rule |
|---|---|---|---|---|
| `chat` | string | | required | `@N` or `#N` of the agent |
| `text` | string | 1 to 12000 characters | required without `file` | the message text, or the caption of `file` |
| `file` | string | 1 character or more | | absolute path of a file of this computer |
| `as` | string | `file` | | sends an image or video unchanged, as a file; only with `file` |
| `reply_to` | integer | 1 or more | | item ID of a message in `chat` |
| `mention` | integer array | 1 to 3, unique, each 1 or more | | member IDs of a group; names missing from `text` are prefixed as `@name` |
| `wait` | number | 0 to 86400 | 60 | seconds from the send; from the call when it attaches to a done action |
| `idle` | number | 1 to 300 | 30 | seconds without a new response, once one arrived |
| `limit` | integer | 1 to 100 | 50 | most responses returned |

<a id="file-types"></a>File types by extension, lower-cased ([`attachmentTypes`, `otherFile`, `attachmentMedia`](../src/tools.ts)):

| Extension | Message type | Sent file | Preview and duration |
|---|---|---|---|
| `.jpg`, `.jpeg`, `.png` | image | `core.resizeImage(..., Image)`, written to `DATA/files/sent/`; the original when resizing fails | `core.resizeImage(..., MessagePreview)`; the fixed preview when it fails |
| `.gif`, `.webp` | image | unchanged | the fixed preview |
| `.mp4`, `.mov` | video | unchanged | the first frame from `ffmpeg`, resized as a preview; duration from `ffprobe`, rounded; the fixed preview and 0 when they fail |
| other, or `as: "file"` | file | unchanged | |

The fixed preview is a 16 × 9 mid-gray PNG ([`fixedPreview`](../src/tools.ts)). `ffmpeg` and `ffprobe` run with `-protocol_whitelist file -f mov`, 30 s and 64 MB of output each ([`videoFrame`, `videoDuration`, `commandOutput`](../src/tools.ts)).

Output:

| Field | Presence | Value |
|---|---|---|
| `action` | always | action number |
| `status` | always | `done`, `failed`, `rejected`, `expired` |
| `chat` | `done` | the chat reference |
| `item` | `done` | item ID of the sent message |
| `responses` | `done` | received message items with IDs above `item`, in arrival order, live items left out, at most `limit` |
| `more` | `done` | collected responses not returned, live ones and overflow included |
| `error` | `failed` | error text |

Tool errors:

| Text | Condition | Code |
|---|---|---|
| `text: required without file.` | neither `text` nor `file` | [`AgentTools.send`](../src/tools.ts) |
| `as: applies only with file.` | `as` without `file` | [`AgentTools.send`](../src/tools.ts) |
| `No chat CHAT. list shows the agent's chats.` | invalid reference, the control chat, or a store error when the chat is read | [`AgentTools.knownChat`, `unknownChat`](../src/tools.ts) |
| `The agent is not connected to CHAT and can't post; list shows connected: false.` | the chat is not connected | [`AgentTools.send`](../src/tools.ts) |
| `The agent has role ROLE in CHAT and can't post.` | membership role `observer` or `relay` | [`AgentTools.send`](../src/tools.ts) |
| `reply_to: CHAT has no item N.` | the read of `around=N` fails, or the item is absent from it | [`AgentTools.quotedItem`](../src/tools.ts) |
| `reply_to: item N in CHAT is not a message.` | the item's content is not `rcvMsgContent` or `sndMsgContent` | [`AgentTools.quotedItem`](../src/tools.ts) |
| `reply_to: item N in CHAT is deleted.` | the message has `itemDeleted`: deleted or moderated, and kept marked | [`AgentTools.quotedItem`](../src/tools.ts) |
| `mention: CHAT is a contact chat; mentions apply to groups and channels.` | `mention` with `@N` | [`AgentTools.mentionedMembers`](../src/tools.ts) |
| `mention: CHAT has no member N.` | ID absent from `apiListMembers` | [`AgentTools.mentionedMembers`](../src/tools.ts) |
| `mention: members N and M have the same name.` | two mentioned members with the same display name | [`AgentTools.mentionedMembers`](../src/tools.ts) |
| `file: an absolute path is expected.`<br>`file: no file at FILE.`<br>`file: PATH is not a file.`<br>`file: PATH can't be read.` | the path, after symbolic links | [`realFile`](../src/tools.ts) |
| `file: PATH is refused: private keys and the server's own files are not sent.` | a file named `id_*`, `*.pem`, `*.key`, `*.p12` or `*.pfx`, or under `~/.ssh`, `~/.gnupg`, or the data folder or `~/.simplex-mcp` outside `DATA/files/`; each folder by its real path | [`AgentTools.attachment`, `isRefused`](../src/tools.ts) |
| `file: PATH is empty.` | size 0 | [`AgentTools.attachment`](../src/tools.ts) |
| `text: too long for the message with its quote; shorten it.`<br>`text: too long for a message with this TYPE; shorten it.` | the message, as the core sends it, above 15602 bytes | [`AgentTools.send`, `tooLongText`, `fitsMessage`, `quoteContent`](../src/tools.ts) |
| refusals | see [1.9](#19-action-refusals) | |

The message is measured as 600 bytes plus the JSON of its content, the file's name, the quote and the mentioned names. The quote is the quoted text, or its file's name when the text is empty; a sent image or video quotes it as text, otherwise an image's preview is kept ([`fitsMessage`, `quoteContent`](../src/tools.ts)).

The perform fails with `file: PATH changed after the request.` when the file's real path, size, inode or change time differs from the request ([`AgentTools.fileToSend`](../src/tools.ts)). A resized copy is deleted at `sndFileCompleteXFTP`, at `sndFileError` and after a failed send ([`AgentTools.performSend`, `onSentFile`, `deleteSentCopy`, `isSentCopy`, `onEvent`](../src/tools.ts)).

### 1.4 `receive`

<a id="tool-receive"></a>Handler: [`AgentTools.receive`](../src/tools.ts). History: [`historyMessages`](../src/tools.ts), [`historyItems`](../src/messages.ts). Schemas: input [`receiveSchema`](../src/tools.ts), output [`receiveOutput`](../src/tools.ts).

Input:

| Field | Type | Range | Default | Rule |
|---|---|---|---|---|
| `chat` | string | | required | `@N` or `#N` of the agent |
| `wait` | number | 0 to 86400 | 0 | seconds to wait when no message is new |
| `limit` | integer | 1 to 100 | 50 | most messages returned |
| `history` | integer | 1 to 50 | | most message items returned in `history` |

Output (`history` only with its input):

| Field | Value |
|---|---|
| `chat` | the chat reference |
| `messages` | unread received messages in chat order, then received messages that arrived during the call; live items left out; at most `limit` |
| `more` | new messages not returned, overflow, and unread items left unread by the page reads |
| `history` | at most `history` message items: the last ones before the first item of `messages`, or the last ones of the chat when `messages` is empty, in chat order; sent items included; new and live items, and items with `itemDeleted` (deleted, blocked or moderated), left out; read after the wait |

Tool errors: `No chat CHAT. list shows the agent's chats.` for an invalid reference, the control chat, or a store error of the first read, `initial` 1 ([`AgentTools.receive`](../src/tools.ts)); other chat errors, a store error of a later page read included, as their error text ([`errorText`, `chatErrorText`](../src/log.ts)).

Messages are read by `receive` without an action or an approval.

### 1.5 `download`

<a id="tool-download"></a>Handler: [`AgentTools.download`](../src/tools.ts). Result: [`downloadResult`](../src/tools.ts). Perform: [`performDownload`](../src/tools.ts), [`downloadFile`](../src/tools.ts). Schemas: input [`downloadSchema`](../src/tools.ts), output [`downloadOutput`](../src/tools.ts).

Input:

| Field | Type | Range | Default | Rule |
|---|---|---|---|---|
| `chat` | string | | required | `@N` or `#N` of the agent |
| `item` | integer | 1 or more | required | item ID of a received message with a file |
| `wait` | number | 0 to 86400 | 60 | seconds from the call to wait for the sender's upload before the card; seconds from the start of the perform, or from a call that attaches to a performing action, for the download |

Output:

| Field | Presence | Value |
|---|---|---|
| `action` | always | action number |
| `status` | always | `done`, `performing`, `failed`, `rejected`, `expired` |
| `chat`, `item` | `done` | the message |
| `path` | `done` | `DATA/files/FOLDER/<file ID><extension>` |
| `error` | `failed` | error text |

FOLDER is `group-N` for `#N` and `contact-N` for `@N`; the extension is the file name's extension when it has 1 to 16 ASCII letters and digits ([`filePaths`, `storedName`, `chatFolder`](../src/messages.ts)). `/forward` downloads a file to `DATA/forwarded/FOLDER/` under the same name; a later perform of the download moves it to the download path, after the copy for the post is made ([`AgentTools.downloadFile`, `forwardFile`](../src/tools.ts)).

Steps before the action:

| Step | Code |
|---|---|
| a file in status `rcvInvitation`, or an XFTP file: the file's servers from `apiGetChatItemInfo`; while none, the call waits for `rcvFileDescrReady` until `wait` seconds after the call, with the progress `The sender is uploading the file of item N in CHAT; waiting until TIME.` | [`AgentTools.fileServers`](../src/tools.ts) |
| unknown servers: the file's servers that are not among the XFTP servers of `apiGetUserServers`, of no operator or of an enabled one, compared without their passwords | [`AgentTools.unknownServers`](../src/tools.ts) |
| without unknown servers, and for a file ID not in rejected files, the chat's files approval, read again, makes the action performed at once | [`AgentTools.download`](../src/tools.ts) |

Perform: `apiReceiveFile(fileId, path, approvedRelays)`, for a file in status `rcvInvitation`. `approvedRelays` is true when the action's mode is `requests` and unknown servers are named on its card, and false otherwise. The core then checks the complete description ([`AgentTools.downloadTo`, `startDownload`](../src/tools.ts)). The download ends at `rcvFileComplete`, `rcvFileError`, `rcvFileSndCancelled` or `chatItemUpdated` of its file, or at a check every 60 s ([`AgentTools.onFile`, `onFileComplete`, `onFileError`, `onFileCancelled`, `checkDownload`, `currentFile`, `settleFile`, `settleReceived`, `moveReceived`, `failDownload`, `settleDownload`](../src/tools.ts)).

Failure texts of the perform:

| Text | Condition | Code |
|---|---|---|
| the file's error, as in the file field | the file failed | [`AgentTools.settleFile`](../src/tools.ts) |
| `The sender cancelled the file.` | `rcvFileSndCancelled` | [`AgentTools.onFileCancelled`](../src/tools.ts) |
| `The message or its chat was deleted.` | a check finds no message, contact or group | [`deletedItem`, `AgentTools.currentFile`](../src/tools.ts) |
| `The download made no progress for 30 minutes and was cancelled.` | no rise of `rcvProgress` for 30 minutes; the file is cancelled | [`stalledDownload`, `AgentTools.checkDownload`](../src/tools.ts) |
| `The received file is not in the agent's files folder.` | the file is received and neither the download path nor the forwarded path has a file | [`missingFile`](../src/messages.ts), [`AgentTools.settleReceived`](../src/tools.ts) |
| `Your owner deleted the files of this chat.` | `/delete CHAT files` | [`deletedFiles`, `AgentTools.deleteChatFiles`](../src/tools.ts) |
| `The file is on unknown servers that were not approved.` | a check reads an accepted file in status `rcvInvitation`: the core returned it to the offer when its description completed | [`unapprovedServers`, `AgentTools.checkDownload`](../src/tools.ts) |
| `Unknown servers! Without Tor or VPN, your IP address will be visible to these XFTP relays: HOST, HOST.` | the core refuses the servers of the complete description at the acceptance | [`chatErrorTypeText`](../src/log.ts) |

Tool errors:

| Text | Condition | Code |
|---|---|---|
| `No chat CHAT. list shows the agent's chats.` | invalid reference, the control chat, or a store error when the chat is read | [`AgentTools.download`](../src/tools.ts) |
| `item: CHAT has no item N.` | the item is not found | [`AgentTools.download`](../src/tools.ts) |
| `item: item N in CHAT has no received file.` | the item is not received or has no file | [`AgentTools.download`](../src/tools.ts) |
| `item: the file of item N in CHAT failed: ERROR` | the file field has status `failed` | [`AgentTools.download`](../src/tools.ts) |
| `item: the sender has not uploaded the file of item N in CHAT yet; call download again later.` | no servers by the end of `wait`, also for a file invited without a description, whose servers the core does not list; no action is created | [`AgentTools.download`, `fileServers`](../src/tools.ts) |
| refusals | see [1.9](#19-action-refusals) | |

A file ID whose download returned `rejected` or `expired` shows status `rejected` until a download of it is done or the server restarts ([`AgentTools.downloadResult`](../src/tools.ts)).

### 1.6 `list`

<a id="tool-list"></a>Handler: [`AgentTools.listChats`](../src/tools.ts). Schemas: input [`listSchema`](../src/tools.ts), output [`listOutput`](../src/tools.ts).

Input: an empty object.

Output:

| Field | Item fields |
|---|---|
| `chats` | `chat`<br>`type`<br>`name`<br>`simplex_name`, when verified<br>`peer_type`, when present<br>`incognito`<br>`known_as`, when incognito<br>`connected`<br>`unread`: `chatStats.unreadCount`<br>`approved: true`, only under a standing approval of messages in mode `requests` |
| `actions` | `action`<br>`tool`<br>`input`: the input of the creating call<br>`state`<br>`open`: `true` while a call waits on it |

`chats`: the contacts and groups of the main conversations from one read, `apiGetChats(USER, last 1000000)`, except the control chat. In the plugin, only the chats of the calling session are listed ([`AgentTools.agentChats`, `owns`](../src/tools.ts)). `actions`: the actions in memory of the calling session other than its mode and tool-use cards, or all actions for `serve` ([`AgentTools.listChats`](../src/tools.ts)).

### 1.7 `leave`

<a id="tool-leave"></a>Handler: [`AgentTools.leave`](../src/tools.ts). Perform: [`leaveChat`](../src/tools.ts). Schemas: input [`leaveSchema`](../src/tools.ts), output [`leaveOutput`](../src/tools.ts).

Input: `chat`, string, required, `@N` or `#N` of the agent.

Output:

| Field | Presence | Value |
|---|---|---|
| `action` | always | action number |
| `status` | always | `done`, `failed`, `rejected`, `expired` |
| `chat` | `done` | the deleted chat |
| `error` | `failed` | error text |

Perform:

| Chat | Methods |
|---|---|
| `@N` | `apiDeleteChat(Direct, N, full, notify)` |
| `#N` | `apiLeaveGroup(N)` while the membership is current, `pending_approval` or `pending_review`<br>`apiDeleteChat(Group, N, full, notify)` |

Tool errors: `No chat CHAT. list shows the agent's chats.` when no action with the same key is in memory and the chat is invalid, the control chat or unknown ([`AgentTools.leave`](../src/tools.ts)); refusals.

### 1.8 Message, file and command objects

<a id="message-object"></a>Message ([`Message`, `toMessage`](../src/messages.ts), schema [`messageSchema`](../src/tools.ts)):

| Field | Type | Presence | Source |
|---|---|---|---|
| `chat` | string | always | chat reference of the item |
| `item` | integer | always | `meta.itemId` |
| `from` | string | always | `groupRcv`: member display name<br>`directRcv`: contact display name<br>`channelRcv`: channel display name<br>sent items in `connect` and in `history` of `receive`: the agent's name in that chat |
| `from_member` | integer | `groupRcv` | `groupMemberId` |
| `from_type` | string | when the profile has a peer type | sender's `peerType`; the agent's own for its non-incognito items in `connect` and in `history` of `receive` |
| `time` | string | always | `meta.itemTs` |
| `text` | string | always | `msgContent.text` |
| `file` | object | a received item with a file | below |
| `new` | boolean | always | item status `rcvNew` when read |
| `reply_to` | object | a quoted item | below |
| `mentions_me` | boolean | always | `meta.userMention` |

<a id="quote-object"></a>Quote, `reply_to` ([`toReplyTo`, `replyText`, `trimmed`](../src/messages.ts)):

| Field | Presence | Value |
|---|---|---|
| `chat` | always | chat reference of the item |
| `item` | the quoted item is in the chat | `quotedItem.itemId` |
| `from` | the sender is known | by `quotedItem.chatDir`:<br>`groupRcv`: member display name<br>`directRcv`: contact display name<br>`groupSnd`, `directSnd`: the agent's name in that chat, its incognito name in an incognito chat<br>`channelRcv`, a member unknown to the chat: absent |
| `type` | a quoted message other than a text | `quotedItem.content.type`: `link`, `image`, `video`, `voice`, `file`, `report` or `chat`; absent for `text` and `unknown` |
| `text` | always | the first line of `quotedItem.content.text`, trimmed, up to 200 characters, and `…` when the line is longer or more lines follow. A line ends at `\n`, `\r`, `\r\n`, `\v`, `\f`, U+0085, U+2028 or U+2029. The bidi controls U+202A-U+202E and U+2066-U+2069 are removed. Characters are grapheme clusters, by `Intl.Segmenter`, so an emoji sequence is never split, and the space before `…` is dropped. The replier's core puts the file name in place of an empty text for a quoted image or file |

`connect`, `send` and `receive` name the agent by the chat of the returned items: its profile name, or its incognito name in an incognito chat, as `known_as` ([`AgentTools.selfSender`, `toMessages`](../src/tools.ts)). When the incognito name of a contact can't be read, the profile name is used and the error is logged, so the result keeps the messages that the call marked read.

<a id="file-object"></a>File ([`messageFile`, `receivedFileError`](../src/messages.ts)):

| Field | Value |
|---|---|
| `name` | `fileName` |
| `size` | `fileSize`, bytes |
| `type` | `image`, `video` or `voice` from the message type; `file` otherwise |
| `status` | first match:<br>`rejected`: the file ID is in rejected files<br>`failed`: `fileProhibited` is set, the status is `rcvCancelled`, `rcvAborted`, `rcvError` or `invalid`, or the status is `rcvComplete` and neither the download path nor the forwarded path has a file<br>`received`: `rcvComplete`, a file at the download path, and `fileSource` at the download path or the forwarded path<br>`offered`: otherwise, a file that `/forward` downloaded included |
| `path` | `received`: the download path |
| `error` | `failed`: the error text ([`fileError`, `fileStatusError`, `fileErrorText`, `srvErrorText`](../src/log.ts)) |

Only received message items (`rcvMsgContent`) are returned in `responses` of `send` and in `messages` of `receive`; `connect` and `history` of `receive` also return sent ones (`sndMsgContent`) ([`ChatItemsWatch.collect`, `historyItems`](../src/messages.ts), [`AgentTools.connectedChat`, `historyMessages`](../src/tools.ts)).

<a id="command-object"></a>Command ([`commandsOf`](../src/tools.ts), schema [`commandSchema`](../src/tools.ts)):

| Form | Fields |
|---|---|
| command | `keyword`<br>`label`<br>`params`, when present |
| menu | `label`<br>`commands`: commands and menus |

### 1.9 Action refusals

The plugin's refusals are in [4.4](#44-tool-results-in-the-plugin). Refusals of a new `connect`, `send`, `download` or `leave` action of `serve`, first match ([`Actions.create`](../src/actions.ts), [`Control.refusal`, `hasApprover`](../src/control.ts)):

| Text | Condition |
|---|---|
| `The server is stopping.` | `Actions.stop` has started |
| `The agent lost its control chat. The person who runs it has to restart it with --reset-owners.` | control chat lost |
| `20 actions are pending; wait for the owner's decisions.` | 20 actions in state `pending` |
| `20 actions are being performed; wait for their results.` | 20 actions in state `performing` |
| `text: too long for its approval card; shorten it.` | `send` whose largest card form exceeds 15000 bytes |
| `message: too long for its approval card; shorten it.` | `connect` whose largest card form exceeds 15000 bytes without the link texts |
| `item: the names of its file and chat are too long for its approval card.` | `download` whose largest card form exceeds 15000 bytes |
| `The agent has no owner. The person who runs it has to join its control chat with the link the server printed.` | no approver, `--owners` absent |
| `The agent has no approving owner. The person who runs it has to restart it with the --owners options it printed.` | no approver, `--owners` given |

Largest card form ([`largestCard`, `encodedLength`](../src/control.ts)): the maximum of the creation form, the `done` form and a `failed` form with an error of 600 × `€`, with the action's own decider or the longest current approver name; each form is measured as JSON-escaped UTF-8: `"`, `\`, `\n`, `\r`, `\t` 2 bytes, other characters below U+0020 6 bytes.

The link texts of a `connect` card are its description and welcome lines. These lines, and the input preview lines of a tool-use card in the plugin, are fitted into 15000 bytes minus the largest form without them ([`Control.refusal`, `fittedLines`](../src/control.ts)). Lines are kept while they fit. The next line is cut to the bytes left and ends in `…`, and later lines are left out. Both link texts are whole in the tool result.

### 1.10 `search`

<a id="tool-search"></a>Handler: [`AgentTools.search`](../src/tools.ts). Search: [`matchingItems`, `getChat`](../src/messages.ts). Schemas: input [`searchSchema`](../src/tools.ts), output [`searchOutput`](../src/tools.ts).

Input:

| Field | Type | Range | Default | Rule |
|---|---|---|---|---|
| `text` | string | 1 to 12000 characters | required | a part of the text of the messages to find |
| `chat` | string | | the session's group | `@N` or `#N` of the agent; without it, the SimpleX group of the plugin's session, and the tool error `chat: required, as this server has no group of its own.` in `serve` |
| `limit` | integer | 1 to 100 | 20 | most messages returned |
| `before` | integer | 1 or more | | item ID of the chat: only older items are searched; the item of the oldest message returned continues a search. An item that the chat does not have gets the tool error `before: CHAT has no item N.` |

Output:

| Field | Value |
|---|---|
| `chat` | the chat reference, with the input `chat` |
| `messages` | the newest `limit` messages, received or sent and not deleted, of the items that the core's search finds in pages of 100, `/_get chat CHAT count=100 search=TEXT`, or `before=BEFORE count=100` with `before`, and then `before=ITEM` with the oldest item read, until `limit` messages, the chat's start or 10 pages; in chat order; each with `item`, `from`, `time`, and as `text` the first line of its text, up to 200 characters, with `…` when the text continues, as `reply_to.text` of [1.8](#18-message-file-and-command-objects) |

The core compares `LOWER(item_text)` with `LIKE '%' || LOWER(TEXT) || '%'`, so the case of Latin letters is ignored, and `%` and `_` in TEXT match any text and any one character; it finds items before a compaction of Claude's context too. The client's `apiGetChat` sends no search, so `getChat` sends the command by `sendChatCmd`. The core of the locked `simplex-chat` 7.1.4, `core-7.1.4.0`, has it: at tag v7.1.4, the `/_get chat` parser of `Commands.hs` takes ` search=`, and `getChatItemIDs` of `Store/Messages.hs` applies it with `last` and `before`.

A `chat` is checked as for `receive` ([1.4](#14-receive)), with the tool error `No chat CHAT. list shows the agent's chats.`, so the chats of other sessions, the Main group and the session groups are not searched by reference. Messages are searched without an action or an approval, and nothing is marked read. The `item` of a message takes `reply_to` of `send` in that chat, and, from the session's group, `reply_to` of `reply` ([4.1](#41-tools-in-the-plugin)).

---

## 2. Agent control chat

### 2.1 Commands and replies

<a id="control-commands"></a>Accepted text ([`parseCommand`, `ownerRequest`](../src/control.ts)):

```
message   one line, an optional trailing newline
line      spaces, "/", KEYWORD, PARAMS
KEYWORD   characters up to the first whitespace
PARAMS    the rest, trimmed, split on whitespace
CHAT      @N or #N, 1 to 15 digits
requests
  approve N
  approve CHAT N
  reject N
  reject CHAT N
  receive N
  receive CHAT N
  receive CHAT N all
  receive CHAT off
  forward N
  forward CHAT N
  approve CHAT all
  revoke CHAT
  leave CHAT
  delete CHAT files
  pending
  list
  give CHAT N         in a plugin session group only
  observer #G ID      in a plugin session group only
```

The server reads commands from members' messages in the main conversation of the control chat ([`startAgent`](../src/serve.ts), [`Control.onMessage`](../src/control.ts)). It answers a command with a reply that quotes it, one command after another, and it runs the expiry check before each command ([`Control.onMessage`, `ownerCommand`](../src/control.ts)).

| Request | Condition | Reply | Code |
|---|---|---|---|
| one-line `/` text outside the requests | any sender | `Commands: /approve, /reject, /receive, /forward, /revoke, /leave, /delete, /pending, /list. Each card shows its commands.` The reply in a plugin session group is in [4.3](#43-session-groups) | [`commandsReply`, `unknownCommand`, `Control.ownerCommand`](../src/control.ts) |
| any request | sender not an approver, `--owners` absent | `Only owners approve actions.` | [`Control.ownerCommand`](../src/control.ts) |
| any request | sender not an approver, `--owners` given | `Only the owners listed in --owners approve actions.` | [`Control.ownerCommand`](../src/control.ts) |
| `approve`, `reject`, `receive`, `forward` with N | action N absent, not `pending`, or without a card | `Action N is not pending.` | [`Control.ownerCommand`](../src/control.ts) |
| the same with CHAT | action N is a `connect`, or for another chat | `Action N is not for CHAT.` | [`Control.ownerCommand`](../src/control.ts) |
| `approve` | action N is a download | `Action N is a download: COMMANDS.`, COMMANDS the card's command line | [`Control.ownerCommand`](../src/control.ts) |
| `receive`, `forward`, `receive CHAT N all` | action N is not a download | `Action N is not a download.` | [`Control.ownerCommand`](../src/control.ts) |
| `approve`, `reject`, `receive`, `forward` | accepted | none; the card is edited at the outcome; `forward` posts the file, as a reply to the card when the message with the card as its quote is within 15602 bytes, and the card stays pending | [`Control.ownerCommand`, `forward`](../src/control.ts) |
| `approve CHAT all` | mode `host`; nothing is stored | `Approvals apply in mode requests; this server runs in mode host.` | [`Control.ownerCommand`](../src/control.ts) |
| `approve CHAT all`, `receive CHAT N all` | CHAT unknown or the control chat | `No chat CHAT. /list shows the agent's chats.` | [`Control.approveChat`](../src/control.ts) |
| `approve CHAT all` | accepted; the pending sends of CHAT with a card are approved | `Approved for KIND NAME (CHAT) by APPROVER. /'revoke CHAT'` | [`Control.approveChat`](../src/control.ts) |
| `receive CHAT N all` | accepted; download N is performed, and the other pending downloads of CHAT stay pending | `Files approved for KIND NAME (CHAT) by APPROVER. /'receive CHAT off'` | [`Control.ownerCommand`, `approveChat`](../src/control.ts) |
| `revoke CHAT` | CHAT unknown, or without a standing approval | `Messages to CHAT have no standing approval.` | [`Control.revoke`](../src/control.ts) |
| `revoke CHAT` | accepted | `Messages to KIND NAME (CHAT) need approval again.` | [`Control.revoke`](../src/control.ts) |
| `receive CHAT off` | CHAT unknown, or without a files approval | `Files from CHAT have no standing approval.` | [`Control.revoke`](../src/control.ts) |
| `receive CHAT off` | accepted | `Files from KIND NAME (CHAT) need approval again.` | [`Control.revoke`](../src/control.ts) |
| `leave CHAT` | CHAT unknown or the control chat | `No chat CHAT. /list shows the agent's chats.` | [`Control.leave`](../src/control.ts) |
| `leave CHAT` | accepted, at once in both modes; the pending actions of CHAT with a card are rejected by the sender | `Left KIND NAME (CHAT), requested by NAME.`, or `Deleted ...` for a contact; logged too | [`Control.leave`](../src/control.ts) |
| `delete CHAT files` | the chat's downloads in memory fail and are cancelled; its other files in status `rcvAccepted`, `rcvTransfer` or `rcvWarning`, such as downloads the core continues after a restart, are cancelled; the folder of CHAT and its forwarded folder are deleted, for a current or a left chat | `Deleted K files from CHAT, SIZE.` (`1 file`), or `No files from CHAT.` | [`Control.deleteFiles`](../src/control.ts), [`AgentTools.deleteChatFiles`](../src/tools.ts), [`receivingFiles`](../src/messages.ts) |
| `pending` | no pending action with a card | `No pending actions.` | [`Control.ownerCommand`](../src/control.ts) |
| `pending` | otherwise | one line per action: `N  WHAT  expires YYYY-MM-DD HH:MM UTC` | [`Control.ownerCommand`, `pendingLine`](../src/control.ts) |
| `list` | no chats | `No chats.` | [`Control.chatsText`](../src/control.ts) |
| `list` | otherwise | one line per chat of the 100 most recent: `CHAT  KIND NAME`, then `, approved for this chat by APPROVER`, `, files approved by APPROVER` and `, not connected` when applicable, cut to 100 bytes with `…`; then `K older chats are not shown.` (`1 older chat is not shown.`) | [`Control.chatsText`](../src/control.ts) |

KIND is `contact`, `bot`, `agent`, `business`, `group` or `channel` ([`contactKind`, `groupKind`](../src/tools.ts)). WHAT is `connect to SUBJECT`, `send to SUBJECT`, `download NAME from SUBJECT`, `delete SUBJECT` or `leave SUBJECT` ([`summary`](../src/actions.ts)). SIZE is in bytes, KB, MB or GB, by 1000, with one decimal ([`sizeText`](../src/control.ts)). Names are shown by [`safeName`](../src/control.ts).

A standing approval is stored in the chat's custom data, `simplexMcp` for messages and `simplexMcpFiles` for files, as `{approvedBy, approvedById, approvedAt}`; it applies in mode `requests` while member `approvedById` is an approver ([`standings`, `Control.standingApprover`](../src/control.ts)).

### 2.2 Cards

<a id="cards"></a>Card text: request lines, then one last line ([`cardText`, `requestLines`](../src/control.ts)).

Request lines:

| Tool | First line | Further lines |
|---|---|---|
| `connect` | `I want to connect to SUBJECT, as myself.` or `, incognito.`<br>done and connected: `I connected to ...`<br>done and not connected: `I asked to connect to ...` | link description, one code span per line<br>welcome, one code span per line<br>both cut to fit the card ([1.9](#19-action-refusals))<br>with `message`: `With the message:` and its lines |
| `send` | `I want to send a message to SUBJECT:`, with `, where I am incognito` before the colon in incognito chats<br>done: `I sent a message to ...` | text, one code span per line<br>with `file`: ``attaching TYPE `PATH`, SIZE``<br>`replying to NAME: QUOTE` with `reply_to`, the quote cut to 100 characters<br>`mentioning @A, @'B C'` with `mention` |
| `download` | `I want to download a file from SENDER in KIND NAME (CHAT):`, without `SENDER in ` outside groups<br>done: `I downloaded a file from ...` | ``` `NAME`, SIZE ```<br>an XFTP file: `Servers: known.`, or ``Servers: `HOST`, `HOST`, unknown: downloading shows them this computer's IP address.`` (`it` for one) |
| `leave` | `I want to delete KIND NAME (@N).` or `I want to leave KIND NAME (#N).`<br>done: `I deleted ...` or `I left ...` | |

SUBJECT is `KIND NAME`, or `an unnamed KIND`, followed by ` (SIMPLEX_NAME)` when known ([`subjectText`](../src/actions.ts)). For `connect`, SIMPLEX_NAME is the target when it is a name; for `send`, the chat's verified SimpleX name.

A card of a `send` with an image or video file, or of a `download` of an image or video, is an image or video message. Its image is the file's preview, and its caption is the card text. The preview is resized when it is too large for the card, and the card is text when the preview can't be resized ([`Control.cardContent`, `fittedImage`](../src/control.ts)).

In a plugin session group, the core can refuse a card with `feature not allowed NAME` ([`Control.postCardContent`, `sessionRefusal`, `postRefusal`, `outcome`, `refusedCardSubject`](../src/control.ts), [`refusedFeature`, `featureOff`](../src/tools.ts), [`Actions.runPerform`, `create`, `approve`](../src/actions.ts)):
- A card refused with `feature not allowed Files and media`, as when files and media are off in the group's preferences, is posted as text, and its later edits are text.
- When the core refuses a card for another preference, even after the change to text, the card is not posted. In its place, Claude posts `Action N: NAME are off in the group of this session; its owners can turn them on in the group's preferences.` An action that waits for approval then fails with the text after `Action N: `.
- After the decision, the action stays as it was, and `Action N: ` is replaced by a prefix with the outcome and the card. The outcome card of an action performed in mode `host` or under a standing approval is posted after the action, and its prefix is `Action N was performed; its card was not posted: ` or `Action N failed; its card was not posted: `. When the core refuses an edit this way, the prefix is `Action N OUTCOME; its card was not updated: `, with OUTCOME `was performed`, `failed`, `was rejected`, `expired` or `ended`.
- At a stop, the prefix of a posted or edited card is `Action N: `.

In `serve`, an action that waits for approval fails with the core's error, and a refused outcome card or edit is logged.

Last line:

| State | Condition | Last line |
|---|---|---|
| `pending` | | command line |
| `pending` | interrupted | `Cancelled: the server stopped.` |
| `performing` | interrupted | `DECIDER; interrupted: the server stopped.` |
| `done` | standing | `Approved for this chat by NAME. /'revoke CHAT'` |
| `done` | | `DECIDER.` |
| `failed` | | ``DECIDER; failed: `ERROR`.`` |
| `rejected` | | `Rejected by NAME.` |
| `expired` | | `Expired.` |
| `expired` | ended in the plugin, see [4.3](#43-session-groups) | `Ended.` |

DECIDER is `Performed without approval (mode host)` in mode `host`, `Approved for this chat by NAME` for a standing action, and `Approved by NAME` otherwise ([`cardText`](../src/control.ts)).

Command lines ([`commandsLine`](../src/control.ts)):

| Tool | Command line |
|---|---|
| `connect` | `/'approve N' or /'reject N'` |
| `send` | `/'approve CHAT N', /'approve CHAT all' or /'reject CHAT N'` |
| `download` | `/'receive CHAT N', /'receive CHAT N all', /'forward CHAT N' or /'reject CHAT N'`, without `/'receive CHAT N all'` for unknown servers |
| `leave` | `/'approve CHAT N' or /'reject CHAT N'` |

The app shows `/'approve N'` as the tappable command `/approve N` ([PLAN, What the owner sees](../../../plans/2026-10-19-mcp-server.md#what-the-owner-sees-the-agent-control-chat)).

An action performed without a card, in mode `host` or under a standing approval, gets its outcome as a new message; a `download` without a card gets none ([`Control.outcome`, `hasOutcomeCard`](../src/control.ts)).

A card is posted with priority 1. Its edits and outcome messages have no priority, so the core makes them normal, and a card decided before a member read it is no longer counted as important ([`Control.postCard`, `postCardContent`, `outcome`](../src/control.ts)).

### 2.3 Other posts

<a id="other-posts"></a>

| Situation | Text | Code |
|---|---|---|
| `send` with a refused file; logged too | ``Refused to send `PATH` to KIND NAME (CHAT): private keys and the server's own files are not sent.`` | [`Control.refusedFile`](../src/control.ts) |
| `sndFileError` of a sent file; logged too | ``The file `NAME` was not sent to KIND NAME (CHAT): `REASON`.`` | [`Control.fileNotSent`](../src/control.ts), [`startAgent`](../src/serve.ts) |
| `/forward` of a file that is not received or not posted | ``Action N: the file was not received: `ERROR`.`` | [`Control.forward`](../src/control.ts) |
| `/forward` in a plugin session group, when the core refuses the post with `feature not allowed NAME`, as for `Files and media` or `Voice messages` | `Action N: NAME are off in the group of this session; its owners can turn them on in the group's preferences.` | [`Control.forward`](../src/control.ts), [`refusedFeature`, `featureOff`](../src/tools.ts) |
| after the reply to `/leave CHAT`, and after the outcome of a done `leave`, when the folder of CHAT has files | ``Files from KIND NAME (CHAT) are kept in `FOLDER`: K files, SIZE. /'delete CHAT files'`` | [`Control.outcome`, `leave`, `leftChatFilesNote`](../src/control.ts) |

### 2.4 Membership messages

<a id="membership-messages"></a>Posted in the chat and logged; in the chat, names are shown by `safeName` and the `--owners ...` part is a code span; in the log, names are folded to one line ([`Control.announce`, `inLog`, `inChat`](../src/control.ts)).

| Situation | Text | Code |
|---|---|---|
| owner joined, `--owners` absent | `I'm your agent. I ask here before I connect, send, download a file or leave a chat.` (chat only) | [`greeting`, `Control.ownerJoined`](../src/control.ts) |
| member joined, `--owners` without a list | `NAME joined (member ID). Restart the server with --owners ENTRIES` | [`Control.observerJoined`](../src/control.ts) |
| start with `--owners` without a list and humans present | `A joined (member ID). B joined (member ID). Restart the server with --owners ENTRIES` | [`Control.startObserver`](../src/control.ts) |
| a human became owner outside the list | `NAME (member ID) is now an owner and can't approve actions yet. Restart the server with --owners ENTRIES` | [`Control.reportOwnerChanges`](../src/control.ts) |
| a listed owner stopped being a human owner | `NAME (member ID) is no longer an owner. Restart the server with --owners ENTRIES`<br>none remains: `NAME (member ID) is no longer an owner. No owners remain: restart the server with --reset-owners --owners` | [`Control.reportOwnerChanges`](../src/control.ts) |

ENTRIES: `ID:NAME` of each human, or of each human owner, joined by commas; an entry with characters other than letters, digits, `_` and `-` is quoted for the shell ([`entryText`, `ownersText`, `restartText`](../src/control.ts)).

### 2.5 Group profile

<a id="group-profile"></a>

| Field | Value | Code |
|---|---|---|
| display name | the agent's display name, updated at start when it differs from the display name in the group's profile read at the start. The other fields of that profile are kept, as in 0.2 | [`Control.load`, `updateProfile`, `changeGroupProfile`](../src/control.ts) |
| full name | empty | [`createControlChat`](../src/control.ts) |
| description | `Supervise your AI agent here: approve or reject its connections and messages with one tap.` | [`createControlChat`](../src/control.ts) |
| history | on | [`createControlChat`](../src/control.ts) |
| command menu | `/pending` "Pending actions"<br>`/list` "Chats and approvals"<br>`/leave` "Leave a chat", params `<chat ID>`<br>updated at start when it differs | [`controlCommands`, `Control.load`](../src/control.ts) |

---

## 3. CLI

Binary: `simplex-mcp`, compiled `dist/cli.js` ([`bin`](../package.json)). Help text: [`helpText`](../src/cli.ts).

```
simplex-mcp --help
simplex-mcp serve NAME [options]
simplex-mcp register NAME [options]
```

The plugin's commands are in [4.7](#47-plugin-commands).

NAME: 1 to 32 characters of `[a-z0-9]` and single hyphens, starting with a letter or digit ([`validAgentName`](../src/cli.ts)).

### 3.1 `serve`

<a id="serve-options"></a>

| Option | Value | Default | Rule | Code |
|---|---|---|---|---|
| `--data` | folder | `~/.simplex-mcp/NAME` | resolved to an absolute path; `dataGiven` is set | [`serveOptions`](../src/cli.ts) |
| `--display-name` | text | NAME when the user is created | must equal `validName(text)` | [`serveOptions`, `displayName`](../src/cli.ts) |
| `--approve` | `requests` or `host` | `requests` | | [`serveOptions`](../src/cli.ts) |
| `--owners` | absent value, or `ID:NAME,...` | absent | the value is absent when the next argument is missing or starts with `--`; it is split at each comma followed by `ID:`, so a name may hold commas; entries match `^([1-9]\d*):(.+)$` | [`serveOptions`, `ownerEntry`](../src/cli.ts) |
| `--expire` | hours | 23 | integer 1 to 23 | [`serveOptions`](../src/cli.ts) |
| `--stop-wait` | seconds | 10 | integer 0 to 60 | [`serveOptions`](../src/cli.ts) |
| `--reset-owners` | flag | off | refused with an `--owners` list | [`serveOptions`](../src/cli.ts) |
| `--new-token` | flag | off | | [`serveOptions`](../src/cli.ts) |
| `--port` | number | 5226 | integer 1 to 65535 | [`serveOptions`](../src/cli.ts) |
| `--qr-code` | `small` or `large` | `small` | | [`serveOptions`](../src/cli.ts) |

### 3.2 `register`

| Option | Value | Default | Code |
|---|---|---|---|
| `--scope` | `user` or `local` | `user` | [`registerOptions`](../src/cli.ts) |
| `--data` | folder | `~/.simplex-mcp/NAME` | [`registerOptions`](../src/cli.ts) |

Entry ([`registryEntry`](../src/register.ts)):

| Field | Value |
|---|---|
| `type` | `http` |
| `url` | `http://127.0.0.1:PORT/mcp` |
| `headersHelper` | `cat DATA/headers.json`, Windows `type DATA\headers.json`, path shell-quoted |
| `timeout` | `(expireHours + 24) × 3600000 + 600000` ms |

Server name: `simplex-NAME` ([`register`](../src/register.ts)).

### 3.3 Exit codes and messages

<a id="exit-codes"></a>

| Code | Message | Code location |
|---|---|---|
| 0 | `--help` text on stdout; a stop after a signal | [`main`](../src/cli.ts), [`serve`](../src/serve.ts) |
| 2 | `Usage: simplex-mcp serve NAME [options] or simplex-mcp register NAME [options]. Run simplex-mcp --help.` | [`parseCommand`](../src/cli.ts) |
| 2 | `NAME: 1 to 32 lowercase letters, digits and single hyphens, starting with a letter or digit.` | [`parseCommand`](../src/cli.ts) |
| 2 | `OPTION: a value expected.` | [`OptionReader.value`](../src/cli.ts) |
| 2 | `Unknown option OPTION. Run simplex-mcp --help.` | [`unknownOption`](../src/cli.ts) |
| 2 | `--display-name: not a valid SimpleX name; try VALID` | [`displayName`](../src/cli.ts) |
| 2 | `--approve: requests or host expected, got VALUE` | [`approveMode`](../src/cli.ts) |
| 2 | `--qr-code: small or large expected, got VALUE` | [`qrCodeSize`](../src/cli.ts) |
| 2 | `--scope: user or local expected, got VALUE` | [`scope`](../src/cli.ts) |
| 2 | `--owners: ID:NAME expected, got ENTRY` | [`ownerEntry`](../src/cli.ts) |
| 2 | `--expire: hours from 1 to 23 expected, got VALUE` | [`serveOptions`, `integer`](../src/cli.ts) |
| 2 | `--stop-wait: seconds from 0 to 60 expected, got VALUE` | [`serveOptions`, `integer`](../src/cli.ts) |
| 2 | `--port: a port from 1 to 65535 expected, got VALUE` | [`serveOptions`, `integer`](../src/cli.ts) |
| 2 | `--reset-owners takes --owners without a list: member IDs change in a new agent control chat.` | [`serveOptions`](../src/cli.ts) |
| 2 | `--owners: member ENTRY is not in the agent control chat. Start with --reset-owners --owners, or use the IDs of current members.` | [`Control.startListed`](../src/control.ts) |
| 1 | `Another server uses DATA (PID N). If no server runs, remove DATA/lock.` | [`acquireLock`, `lockedError`](../src/files.ts) |
| 1 | `Port PORT is in use. Start with --port N.` | [`listen`](../src/serve.ts) |
| 1 | `Agent "NAME" was never started. Start it with: npx -y @simplex-chat/mcp serve NAME` | [`register`](../src/register.ts) |
| 1 | `Add this entry under LOCATION in ~/.claude.json: {"simplex-NAME": ENTRY}` | [`manualEntryText`](../src/register.ts) |
| 1 | `claude mcp add-json failed: STDERR` | [`register`](../src/register.ts) |
| 1 | `simplex-mcp: ERROR` for other errors, `stop: ERROR` for a failed stop | top-level catch of `main` in [`cli.ts`](../src/cli.ts), [`serve`](../src/serve.ts) |

LOCATION is `"mcpServers"` for scope `user`, and `"projects" > "PROJECT" > "mcpServers"` for scope `local` ([`manualEntryText`](../src/register.ts)).

### 3.4 Terminal lines

<a id="terminal-lines"></a>

stdout ([`log`](../src/log.ts)):

| Moment | Line | Code |
|---|---|---|
| start | `SimpleX MCP server VERSION, agent "NAME"`<br>`Data folder: DATA`<br>`Approval mode: MODE` | [`startServer`](../src/serve.ts) |
| control chat created | `Agent control chat "DISPLAY" created.` | [`createControlChat`](../src/control.ts) |
| link opened | `Join the agent control chat in the SimpleX app. The link works once:`<br>QR code<br>link<br>small QR code: `If the QR code does not scan, restart with --qr-code large, or paste the link into the app.`<br>role line | [`Control.openLink`](../src/control.ts) |
| listening | `Listening on http://127.0.0.1:PORT/mcp` | [`startAgent`](../src/serve.ts) |
| owner setup done | `Add the agent to Claude Code:`<br>`  npx -y @simplex-chat/mcp register NAME [--data DATA]` | [`registerHint`](../src/serve.ts) |
| owner joined | `NAME joined (member ID) and is now an owner. The link is deleted.` | [`Control.ownerJoined`](../src/control.ts) |
| listed owners set | `Owners: ENTRIES.` | [`Control.startListed`](../src/control.ts) |
| approvers gone, `--owners` absent | `No owners in the agent control chat.` | [`noOwners`, `Control.onEvent`, `startOwners`](../src/control.ts) |
| control chat lost | `The agent lost its control chat. Restart the server with --reset-owners.` | [`Control.lose`](../src/control.ts) |
| action created | `Action N: WHAT` with `, as itself` or `, incognito` for `connect` and ` (CHAT)` for the other tools | [`Actions.create`, `summary`](../src/actions.ts) |
| counter write or card post failed | `Action N: failed: ERROR.` | [`Actions.post`](../src/actions.ts) |
| perform ended, not interrupted by the stop, mode `requests` | `Action N approved by NAME: RESULT` with RESULT `sent.`, `downloaded.`, `deleted.`, `left.`, `connected.`, `connection requested.` or `failed: ERROR.` | [`Actions.runPerform`, `performedText`](../src/actions.ts) |
| perform ended, not interrupted by the stop, mode `host` | `Action N: performed without approval (mode host).`, or `...; failed: ERROR.` | [`performedText`](../src/actions.ts) |
| rejected | `Action N rejected by NAME.` | [`Actions.reject`](../src/actions.ts) |
| expired | `Action N expired.` | [`Actions.expire`](../src/actions.ts) |
| `/leave CHAT` | `Left KIND NAME (CHAT), requested by NAME.` or `Deleted ...` | [`Control.leave`](../src/control.ts) |
| refused file, file not sent | as in [2.3](#23-other-posts), names and paths on one line | [`Control.refusedFile`, `fileNotSent`](../src/control.ts) |
| stop | `Cancelled K action.` or `Cancelled K actions.` when K > 0<br>`Stopping: sending K cancelled card(s), up to S s. Ctrl-C to stop now.` when cards were edited or posted and S > 0<br>`Stopped.` | `stop` in [`startAgent`](../src/serve.ts), [`waitForCancelledCards`](../src/serve.ts) |
| membership messages | see [2.4](#24-membership-messages) | |

In the plugin's lines with `failed: ERROR.`, logged for the actions of a session, the last period is added only when ERROR does not end with one ([`sentence`](../src/actions.ts)). In `serve`, a period is added after every ERROR of these lines, and after every REASON of the line of a file not sent, as in 0.2.

stderr: `CONTEXT: ERROR` from [`logError`](../src/log.ts), with CONTEXT one of `action N`, `action N card`, `action N card image`, `action N file`, `control chat command`, `EVENT in the agent control chat`, `EVENT event`, `refused file`, `file not sent`, `download of file N`, `file N`, `moving file N`, `cancelling file N`, `resizing PATH`, `preview`, `MCP`, `HTTP request`, `stop`, `simplex-mcp`. The library's download lines are written to stderr.

---

## 4. Claude Code plugin

### 4.1 Tools in the plugin

<a id="plugin-tools"></a>

| Rule | Code |
|---|---|
| The seven tools of [1](#1-tools), `reply` and `goal` are registered on the session's `McpServer`. Claude Code names them `mcp__plugin_simplex_simplex__NAME` | [`startSession`](../src/session.ts), the `PreToolUse` matcher of [`hooks`](../hooks/hooks.json) |
| The four action tools are registered with `_meta: {"anthropic/requiresUserInteraction": true}` when the option `approve` is `host` at the start of the session process | [`startSession`](../src/session.ts), [`registerTools`](../src/tools.ts) |
| `pre_tool_use`, with input `{tool}`, answers the PreToolUse hook of type `mcp_tool` of [4.8](#48-plugin-options-files-and-hook-output). For a tool in the approved tools of the session server's current attachment ([4.6](#46-socket-protocol)), its text is `{"hookSpecificOutput":{"hookEventName":"PreToolUse","permissionDecision":"allow","permissionDecisionReason":"Approved for this session by NAME in the session's SimpleX group."}}`; otherwise it is empty. It sends no request to the service and returns no error, also in a run that is not interactive and with an invalid option. Its description, which Claude sees, says that Claude never needs to call it, and what it returns. | [`hookTool`, `startSession`, `ServiceLink.approvedBy`, `hookOutput`](../src/session.ts) |
| The tools of the hooks module, [in 4.5](#hooks-module-tools) | [`promptTool`, `turnTool`](../src/session.ts) |
| Instructions: those of [1.1](#11-common-rules), with the display name `Claude` and the host `SimpleX service`, then a blank line and the channel instructions of [4.5](#45-channel) | [`channelInstructions`, `startSession`](../src/session.ts), [`instructions`](../src/tools.ts) |
| `send`, `receive`, `search`, `download`, `leave` and `list` see only the session's own chats, never the Main group or a session group, even with an owner key; `search` without `chat` searches the session's own group. For any other chat, `send`, `receive`, `download` and `leave` return `No chat CHAT. list shows the agent's chats.` | [`AgentTools.owns`, `knownChat`, `isHubGroup`](../src/tools.ts) |
| At `connect`, a known chat without an owner becomes the session's chat. `connect` to a chat of another session returns the tool error `The chat of TARGET belongs to another session; an admin or owner of that session's group can give it to this session with /give.` `connect` to the Main group or a session group returns the tool error `The chat of TARGET is the Main group or a session's group, not one of the agent's chats.`, and sets no owner | [`AgentTools.ownChat`, `claim`, `hubGroupChat`](../src/tools.ts) |
| Actions are numbered from 1 in each session group. The session number is part of the action key, see [1.1](#11-common-rules) | [`Session`](../src/hub.ts) constructor, [`actionKey`](../src/tools.ts) |
| Downloads are saved under `ROOT/_sessions/ID/files/` | the `agent` of the [`Session`](../src/hub.ts) constructor, [`chatFolder`](../src/messages.ts) |
| A run is not interactive when `CLAUDE_CODE_SESSION_ATTENDED` is `0`, which Claude Code sets for the hooks of a run nobody attends, or when `CLAUDE_CODE_ENTRYPOINT` is `sdk-cli`, which Claude Code sets for `claude -p`, or `sdk-ts` or `sdk-py`, for the Agent SDK. Such a run has no session. Its session process does not connect to the service, and every tool returns `This Claude Code run is not interactive, so it has no SimpleX group; the SimpleX tools work in interactive sessions.`, even when an option is invalid. Its hooks return `{}`, and the turn hooks send no request | [`unattendedEntrypoints`, `interactiveEntrypoint`, `interactive`](../src/config.ts), [`unattendedRun`, `startSession`](../src/session.ts), [`sessionStart`, `turn`](../src/hook.ts) |
| A run with `CLAUDE_CODE_SESSION_ATTENDED` `0` and an entrypoint other than those three is, for example, a `claude -p` run started by a command of a VS Code or desktop-app session. Its SessionStart hook starts the service and sends `/title` with `unattended` for its `CLAUDE_PID`. The session server of that run gets the values of the attended session, `1` and its entrypoint. The service refuses it with status 403 when it registers from that process within 10 s of the mark. The refused server then answers every call with the same text, relays no permission request and registers no more | [`markUnattended`](../src/hook.ts), [`Service.markUnattended`, `refuseUnattended`](../src/service.ts), [`ServiceLink.connect`, `start`, `permission`, `call`, `open`](../src/session.ts) |

<a id="session-measure"></a>`session_measure` answers the plugin's hooks module ([4.8](#hooks-module)):
- its input is `{week?}`, the plan's weekly window `{percent, resetsAt}`;
- its result is an empty text;
- the session server sends the input as `limits` of `POST /turn` ([4.6](#46-socket-protocol));
- it sends nothing in a run that is not interactive or with an invalid option;
- its description, which Claude sees, says that Claude never needs to call it.

Code:
- [`measureTool`, `startSession`, `ServiceLink.measure`](../src/session.ts)
- [`hooks/usage.ts`](../hooks/usage.ts)

`reply` ([`replyTool`, `AgentTools.reply`](../src/tools.ts)):

| Field | Type | Range | Default | Rule |
|---|---|---|---|---|
| `file` | string | 1 character or more | | path of a file of this computer |
| `text` | string | 1 to 12000 characters | required without `file` | the message's text, or the caption of `file` |
| `reply_to` | integer | 1 or more | | item ID of a message of the group to reply to: an `item` of `search` without `chat` ([1.10](#110-search)), or of a prompt ([4.5](#45-channel)) |

The file is checked and sent as for `send` ([1.3](#13-send)). The same rules apply to the file types, refused paths, empty files, the size of the message with the caption and the file's preview, and the change check. Without a group, the tool error is `reply: this server has no group to reply to.` The quote of `reply_to` is read and checked as for `reply_to` of `send`, in the session's group.

```
on reply {file?, text?, reply_to?}:
  neither text nor file:
    tool error "text: required without file."
  reply_to and the group has no message ITEM:
    tool error "reply_to: #G has no item ITEM.", "reply_to: item ITEM in #G is not a message." or "reply_to: item ITEM in #G is deleted."
  file checked
  the message with the caption, the file's preview and the quote does not fit by fitsMessage:
    tool error "text: too long for a message with this TYPE; shorten it."
    or, without file, "text: too long for the message with its quote; shorten it."
  sent at once, without a card, in both modes, quoting reply_to      -> {item}
  the core refuses it with "feature not allowed NAME", as "Files and media" for the file or "SimpleX links" for a link in the caption:
    tool error "NAME are off in the group of this session; its owners can turn them on in the group's preferences."
  the core refuses it otherwise:
    tool error, the core's text
```

`goal` ([`goalTool`, `AgentTools.report`](../src/tools.ts), [`Session.report`](../src/hub.ts)), described to Claude as in [the plan's D28](../../../plans/2026-12-06-plugin-goal/2-decisions.md), without an action:

| Field | Type | Range | Default | Rule |
|---|---|---|---|---|
| `status` | string | `completed`, `blocked`, `failed` | required | Claude's report on the goal of the session's group |
| `reason` | string | 1 to 1000 characters | | why, posted with the status |

The result is `{}` once the report is kept for the answer of the turn, or dropped as made for a goal that a newer one replaced ([4.3](#goals)). Without a goal, and after its end, the tool error is `No goal is set.` Without a session group, as in `serve`, it is `goal: this server has no session group.`

Sources: [`AgentTools.reply`, `quotedItem`, `sendReply`, `refusedFeature`, `featureOff`, `AgentTools.call`](../src/tools.ts), the `replyChat` of the [`Session`](../src/hub.ts) constructor. The core checks the preference at the send, and only owners change it. Claude changes only its own fields of a group's profile, so the owners' preferences stay ([`Control.load`, `rename`, `describe`, `updateProfile`, `updateGroupProfile`, `changeGroupProfile`](../src/control.ts), [`MainGroup.load`](../src/main-group.ts)). The profile updates are in [4.2](#42-main-group) and [4.3](#43-session-groups).

### 4.2 Main group

<a id="main-group"></a>Commands from any member, one line `/KEYWORD PARAMS` as in [2.1](#21-commands-and-replies) ([`MainGroup.command`](../src/main-group.ts)):

| Request | Condition | Reply | Code |
|---|---|---|---|
| `/sessions` | | the text of the list of sessions, below, fitted to one message with the quote of the command | [`Hub.sessionsText`](../src/hub.ts) |
| `/join N` | no session N | `No session N. /sessions lists the sessions.` | [`Hub.join`](../src/hub.ts) |
| `/join N` | the sender is a member of its group | `You are a member of "N · NAME".` | [`Hub.join`](../src/hub.ts) |
| `/join N` | otherwise: the sender is invited through the Main group, as `owner` when the sender is an owner of the Main group, else as `admin` | `Sent you an invitation to "N · NAME".` | [`Hub.join`, `Session.invite`](../src/hub.ts) |
| other one-line `/` text | | `Unknown command.` | [`unknownCommand`, `MainGroup.command`](../src/main-group.ts) |

Posts:

| Moment | Text | Code |
|---|---|---|
| the first owner joined | `I'm Claude. Each Claude Code session has its own group, and you get its invitation here. /sessions lists the sessions; /join N joins the group of session N.` | [`greeting`, `MainGroup.ownerJoined`](../src/main-group.ts) |
| each `joinedGroupMember` or `connectedToGroupMember` of a human who is found among the members read again. For the first owner, it is posted after the greeting | `NAME joined. They can join the group of any Claude Code session here, prompt Claude and approve its actions.` | [`joinRights`, `MainGroup.handleEvent`](../src/main-group.ts) |
| a running session without a message on the board, while the group has an owner, so after the greeting; a message whose edit the core refuses with `invalidChatItemUpdate` or `chatItemNotFound` | the session's message of the board, below, with `priority: -1` | [`MainGroup.showBoard`, `renderEntry`, `postEntry`](../src/main-group.ts) |
| the first render with a session message while the group has an owner; a summary whose edit the core refuses | the summary of the board, below, with `priority: -1` | [`MainGroup.showBoard`, `renderSummary`](../src/main-group.ts) |

<a id="session-board"></a>The board of sessions ([`Hub.showSessions`, `Session.boardSession`, `waitingGoal`, `reminding`, `answered`, `workingStates`, `stoppedState`](../src/hub.ts), [`MainGroup.showBoard`, `BoardSession`, `summaryText`, `boardAge`](../src/main-group.ts)):

- Each running session has one message, and each session that stopped keeps its message
  until 23 hours after its post or last move, when it is deleted for everyone.
  A session is running while it has a line in the list of sessions below.
- The message of a session has these lines, the unknown ones left out:
  - the state: the session's line of the list of sessions below, or `⚪ N · NAME: stopped`;
  - the title in bold: `**TITLE**`, Claude Code's title of the conversation, when it differs from NAME;
    without the bold marks when it has `*`;
  - the recap: the description of the session group;
  - in small print, the agents line while subagents or workflows work ([4.3](#agent-messages));
  - the details: the short description of the session group ([4.3](#43-session-groups)), with the group's goal as `goal active`, `goal completed` or `goal failed`, and without it while the first line shows a blocked or paused goal; a stopped session shows `goal blocked` or `goal paused` here;
    in small print, with `week: N% D.Dd` after the account, as in the [end line](#end-line),
    from the newest report among the sessions of the account, or the session's own without a known account,
    while that week has not reset.
- The summary is `N sessions` and the state emoji of each session with a message, by number, separated by spaces, as `4 sessions 🟠 🟢 ⛔️ ⚪`; `1 session` for one; `No sessions.` without a message.
- Every 2 s, and once at the service's stop before the wait for the cancelled cards,
  the hub renders the board by session number.
  A message is edited only when its text differs from its text last posted or edited;
  the first render after a start edits each once.
  A session's message is edited with priority 0 when the emoji of its first line differs
  from the one last posted or edited in this run of the service,
  unless the two are `🟢` and `🤖`, which both mean working, and with -1 otherwise.
  Its edit is sent as new, so the message moves to the end of the group, unread:
  - with priority 0, when the new emoji is `⛔️`, `🟠`, `⏱️`, `🔴` or `⚪`:
    Claude waits for a person or for the reset of a usage limit, or the session stopped
    ([`attentionEmoji`](../src/hub.ts));
  - when a message that is not of the board follows it
    ([`MainGroup.mustMove`](../src/main-group.ts), [`followedByOthers`](../src/messages.ts));
  - 23 hours after its post or last move, also without a change,
    so that SimpleX still allows its edits and its deletion,
    which it refuses 30 hours after the message's time while edits are off in the group.

  Other edits leave the message in place, so the board at the end of the group keeps its order,
  and a change into another state there does not notify.
  The summary is edited with priority -1 after the sessions' messages, when its text differs
  or a session's message was posted or moved in the render.
  After such a post or move it waits 1 s and is edited as new, so it stays the last message of the board:
  the core gives every move within one second the same time and orders those moves by item ID
  ([`asNewItemTs`](../../../src/Simplex/Chat/Library/Internal.hs)).
  Otherwise it is edited as new only when a message that is not of the board follows it,
  or 23 hours after its post or last move, also without a change.
  A message whose edit is refused is deleted for everyone and, for a running session,
  posted again with the priority of that edit; a refused summary is deleted and posted again.
  Posts that follow the summary, such as an invitation or a reply, leave it above them
  until the next render that posts or moves a message or changes the summary's text.
  A refused deletion is logged as `old message of the board: ERROR` or `old summary of the board: ERROR`.
- The items and the times of their post or last move are kept in the Main group's custom data as `simplexMcpBoard`.
  When they can't be saved, the messages posted in that render are deleted for everyone,
  the failure is logged as `board of sessions: ERROR`, and the next render tries again.
  A message of a session the hub does not have is deleted.
- The list of the earlier version, `simplexMcpList`, is deleted for everyone at the first render, and its key is removed with the save of the board.

<a id="list-of-sessions"></a>The list of sessions, the reply to `/sessions` ([`Hub.sessionsText`, `Session.stateLine`](../src/hub.ts)):

| Part | Text | Condition |
|---|---|---|
| a running session | `🟠 N · NAME: goal blocked` or `goal paused`, with `, K approvals` for K pending cards | the group's goal is blocked or paused, and the session is attached ([Goals](#goals)) |
| | `🟠 N · NAME: waiting for you, K approvals`, `1 approval` for one | K pending cards of the session, without those cancelled by a stop, whatever Claude Code's state: a subagent's tool-use card has no dialog in the terminal, so Claude Code's state stays `busy` while it waits |
| | `⏱️ N · NAME: LIMIT until YYYY-MM-DD HH:MM UTC` | no card; attached; Claude's usage limit, below, whatever Claude Code's state: its `waiting` is Claude Code's usage menu |
| | `⛔️ N · NAME: waiting for you in Claude Code` | no card; attached; state `waiting` |
| | `⏱️ N · NAME: LIMIT of K agents until YYYY-MM-DD HH:MM UTC`, `1 agent` for one | no card; attached; the usage limits of K agents, below, with the earliest reset |
| | `🟢 N · NAME: working` | no card; attached; state `busy` without the condition of the next row, or state `idle` while the reminder of an active goal is due, is being posted, or was sent and the record has not been read since, and Claude Code's own goal is not set and no monitor of a WebSocket that Claude started runs |
| | `🤖 N · NAME: agents working` | no card; attached; state `busy` with a `statusUpdatedAt` before the latest answer's hook, no turn record at or after that hook, and no step of the main conversation whose hook started then or later: Claude Code's turn has ended, and its agents still work. A change of the status from `busy` to `waiting` and back, as at a dialog, keeps the earlier `statusUpdatedAt`. A turn that a teammate's message starts makes no turn record, so its first step ends this state. A record without `statusUpdatedAt`, or one that turned `busy` after the answer, as when an idle teammate starts working, gives `working` |
| | `🔴 N · NAME: idle` | no card; attached; state `idle` while no monitor of a WebSocket that Claude started runs |
| | `⚙️ N · NAME: working in the background` | no card; attached; state `shell`, or `idle` while a monitor of a WebSocket that Claude started runs |
| | `▶️ N · NAME: running` | no card; attached; no record path, no record file, or another state |
| the other sessions | `⚪ Not running: N · NAME, N · NAME, K older sessions`, newest first | sessions without a card and without an attachment, or all of them while the service stops |
| no session | `No sessions.` | |

- A session is attached while its session server is attached and the service does not stop. Its state is the `status` of Claude Code's record of the session server's parent, `CLAUDE_CONFIG_DIR` or `~/.claude`, then `sessions/PID.json`, with the record's `statusUpdatedAt`, the time of the last change of `status`, read every 2 s for each attached session. A record that does not parse keeps the last state read; a path that is not a regular file, such as a FIFO, gives no state. A render waits at most 1 s for a read; a read that takes longer keeps the last state, and no new read of that record starts until it ends ([`Session.readRecord`, `recordStatus`](../src/hub.ts)). A status other than `busy`, `waiting`, `idle` and `shell` is unknown.
- Claude Code writes `shell` in place of `idle` while a background shell task runs, a monitor of a command included, and `idle` while only a monitor of a WebSocket runs. So the hub reads `idle` as `shell` while a monitor of a WebSocket that Claude started with the `Monitor` tool runs: from the PostToolUse hook of that tool use, which sends the monitor's task ID, until a Stop hook of the lead that started no earlier than that PostToolUse hook lists the monitor no more among Claude Code's background tasks, in either order of their requests, or until another Claude Code process registers the session. Claude Code runs no Stop hook for a turn ended with Esc, and its StopFailure hook, for a turn ended by an API error, has no background tasks, so a monitor that ended in such a turn is counted until the next Stop hook. The monitors are kept in memory only, so they are lost at a restart of the service. The hub derives the state from the last status read and the current monitors at each use, so a monitor that a Stop hook dropped is not counted, also before the next read. An artifact's watch, which Claude Code also lists as a monitor, is never counted ([`Session.onMonitor`, `dropMonitors`, `status`, `readStatus`](../src/hub.ts), [`Service.onSession`](../src/service.ts), [`monitorStart`, `runningMonitors`](../src/hook.ts)).
- A usage limit is read every 2 s, for each attached session, from the last 256 KiB of a transcript:
  its last assistant entry, past entries of the model `<synthetic>` without an API error,
  is an API error whose `quotaLimits` has `status` `rejected`, a finite `resetsAt` in Unix seconds,
  and neither `isUsingOverage` nor `overageInUse`, as Claude Code counts a usage limit.
  LIMIT comes from `rateLimitType`
  ([`lastApiError`](../src/claude-code.ts),
  [`Session.readLimit`, `reachedLimit`, `sessionLimit`, `limitText`](../src/hub.ts)).
  - Claude's limit is read from the lead's transcript.
  - The agents' limits are read from the transcripts of the agents with a live message
    and of the started agents of a workflow with a live message ([4.3](#agent-messages)),
    with their tokens ([`Session.readAgent`, `readWorkflow`](../src/hub.ts)).
  - A limit whose reset has passed is not shown.
  - An agent's limit of a type for the whole account, `five_hour`, `seven_day` or `overage`,
    is not shown after an answer of Claude to a request sent after the entry's `timestamp`:
    the answer shows that the account is no longer limited ([`accountLimits`](../src/hub.ts)).
    The request's time is that of the lead's latest step or prompt hook before the answer's Stop hook,
    as both hooks start before Claude's request is sent (`Session.answerRequestAt`).
- LIMIT follows Claude Code's names ([`limitNames`, `limitName`](../src/hub.ts)):
  - `session limit` for `five_hour`;
  - `weekly limit` for `seven_day`;
  - `Opus limit` for `seven_day_opus`;
  - `Sonnet limit` for `seven_day_sonnet`, and `weekly limit` on the Pro and Enterprise plans,
    `organizationType` `claude_pro` or `claude_enterprise` of `oauthAccount` in Claude Code's global config
    ([`AccountReader`](../src/claude-code.ts));
  - `Fable limit` for `seven_day_overage_included`;
  - `usage credit limit` for `overage`;
  - `usage limit` for another type or none.
- The lines of running sessions come by number, then the line of the other sessions. Lines are joined by line breaks.
- The text fits one message, by `fitsMessage`. The lines of running sessions are kept whole. The last line keeps the most names, newest first, for which the text, with `, K older sessions` for the K left out (`1 older session` for one), still fits. When no name fits, it is `⚪ Not running: K older sessions`.

The session groups stay as they are when the membership or a role in the Main group is changed, and when the Main group is replaced by a reset of the owners. Members invited through the old Main group keep their roles in the session groups, with the rights of those roles ([`MainGroup.handleEvent`, `replace`](../src/main-group.ts), [`Session.approves`](../src/hub.ts)).

<a id="main-group-profile"></a>Group profile ([`createMainGroup`, `MainGroup.load`](../src/main-group.ts)):

| Field | Value |
|---|---|
| display name | option `main_group`, followed by ` - MACHINE` when `SIMPLEX_MCP_MACHINE` is set, updated when it differs |
| short description | `Everyone in this group can join the groups of your Claude Code sessions, prompt Claude and approve what it does.`, set when the group is created |
| description | `Everyone in this group can join the groups of your Claude Code sessions, prompt Claude and approve what it does. Invite only people you trust with that.`, set when the group is created |
| history | on |
| direct messages | on for the role `owner` |
| command menu | `/sessions` "Claude Code sessions"<br>`/join` "Join the group of a session", params `<session number>` |
| custom data | `{simplexMcpMain: true}`, and `simplexMcpBoard: {summary?: {item, at}, sessions: [{session, item, at}]}`, the items of the board and the times they were posted |

Claude updates only the display name and the command menu, starting each time from the group's current profile in the chat database. So the short description, the description and the preferences that owners set stay ([`MainGroup.load`](../src/main-group.ts), [`updateGroupProfile`, `changeGroupProfile`](../src/control.ts)).

The hub's profile `Claude` posts in the group, with peer type `agent` ([`profileName`, `Hub.open`](../src/hub.ts), [`openCore`](../src/core.ts)).

### 4.3 Session groups

<a id="session-groups"></a>

Commands and replies are those of [2.1](#21-commands-and-replies), from approvers as defined in [architecture 8.5](architecture.md#85-approval-model), with these changes:

| Request | Condition | Reply | Code |
|---|---|---|---|
| any request | the sender is not an approver: a moderator, member, author or observer, or `User`. `Control` drops a request of `User` before this check. A moderator, member or author gets the reply of the last row instead | none, and nothing is performed | [`Control.onMessage`, `ownerCommand`](../src/control.ts) |
| `/give CHAT N` | CHAT is not a chat of this session | `No chat CHAT. /list shows the agent's chats.` | [`Control.give`](../src/control.ts) |
| `/give CHAT N` | no session N | `No session N. /sessions in the Main group lists the sessions.` | [`Control.give`](../src/control.ts) |
| `/give CHAT N` | accepted: CHAT's owner is set to session N, and the pending actions of CHAT with a card are rejected by the sender | `Gave KIND NAME (CHAT) to session N.` | [`Control.give`](../src/control.ts) |
| `/list`, `/revoke CHAT`, `/leave CHAT` | | only the chats of this session, even while the session is closed | [`AgentTools.agentChats`, `knownChat`](../src/tools.ts) |
| `/give CHAT N` in the control chat of `serve` | any sender | the help reply, as in 0.2 | [`Control.ownerCommand`, `ownerRequest`](../src/control.ts) |
| `/observer #G ID` | #G is not this group | `#G is not this group.` | [`Control.setObserver`](../src/control.ts) |
| `/observer #G ID` | member ID is neither current nor pending, as it is absent, gone, or invited and not joined yet | `No member ID in this group.` | [`Control.setObserver`](../src/control.ts), [`memberCurrent`, `memberCurrentOrPending`](../src/tools.ts) |
| `/observer #G ID` | ID is Claude, the sender, a relay or a member pending approval or review | `NAME's role can't be changed.` | [`Control.setObserver`](../src/control.ts) |
| `/observer #G ID` | the sender's role is below admin or below the member's role, as SimpleX requires for a role change | `Your role does not let you change the role of NAME.` | [`Control.setObserver`, `roleRank`](../src/control.ts) |
| `/observer #G ID` | accepted: the member's role is set to `observer`, and the members are read again. The standing approvals that this member gave are kept in the chat's custom data, and are ignored until the member is an admin or owner again | `NAME is an observer and can't send messages.` | [`Control.setObserver`, `rightsText`, `Control.standingApprover`](../src/control.ts) |
| `/approve N all` | action N is not pending or has no card | `Action N is not pending.` | [`Control.ownerCommand`](../src/control.ts) |
| `/approve N all` | action N is not a tool use | `Action N is not a tool use.` | [`Control.ownerCommand`](../src/control.ts) |
| `/approve N all` | accepted: the tool of action N is approved by the sender for the rest of the session, the session's attachments get the approved tools ([4.6](#46-socket-protocol)), and action N is approved as by `/approve N` | ``Approved `TOOL` for the rest of this session by NAME. /'revoke TOOL'`` | [`Control.approveTool`](../src/control.ts), [`Session.sendTools`](../src/hub.ts) |
| `/revoke TOOL` | TOOL, of letters, digits, `_` and `-`, is approved | ``Uses of `TOOL` need approval again.`` | [`Control.revokeTool`](../src/control.ts) |
| `/revoke TOOL` | TOOL is not approved | ``Uses of `TOOL` have no standing approval.`` | [`Control.revokeTool`](../src/control.ts) |
| `/list` | | the chats of [2.1](#21-commands-and-replies), then one line per approved tool: `` `TOOL`  approved for this session by NAME `` | [`Control.chatsText`, `Control.approvedTools`](../src/control.ts) |
| `/login` | an admin or owner | the sign-in, [below](#sign-in) | [`Session.pass`, `signInCommand`](../src/hub.ts) |
| one-line `/` text outside the requests | an admin or owner | `Unknown command.` | [`unknownCommand`, `Control.ownerCommand`](../src/control.ts) |
| any one-line `/` text | a moderator, member or author. The session replies before `Control`, and the text is passed to neither `Control` nor Claude | `Only admins and owners of this group can send / commands.`, quoting the message | [`commandsApproversOnly`, `Session.onMessage`, `refusesCommand`](../src/hub.ts) |

The requests `give CHAT N` and `observer #G ID` of [2.1](#21-commands-and-replies), `approve N all` and `revoke TOOL` are parsed only in a plugin session group ([`ownerRequest`](../src/control.ts)). Approvers are the active members of the session group with the role `admin` or `owner`, other than Claude and `User`, however they joined. An observer can't send, because the core refuses an observer's message ([`Session.approves`, `isUser`](../src/hub.ts), [`sessionApproverRoles`, `Control.approvers`, `isHuman`, `isApprover`](../src/control.ts)). The core accepts an observer's reaction, and the hub ignores it ([`Session.onReaction`](../src/hub.ts), [`canSend`](../src/control.ts)).

The hub handles other messages by these rules, in arrival order, one at a time ([`Session.onMessage`, `prompt`, `queue`, `refusesCommand`, `approves`](../src/hub.ts), [`Control.onMessage`](../src/control.ts)):

```
on a received message in the session group, by its text:
  the code of the group's waiting sign-in, from its starter  -> the code of the sign-in, below
  one line "/KEYWORD ...", or "/goal ..." of any length, the sender neither an admin, an owner nor User
                                                           -> reply "Only admins and owners of this group can send / commands."
  "/goal ...", parsed by parseGoal                         -> the goal command of Goals, below; from User, ignored
  one line "/login"                                        -> the sign-in, below; from User, ignored
  one line "/KEYWORD ..."                                  -> a command, above; from User, ignored
  sender User                                              -> ignored
  other text                                               -> the prompt as sent, after the quote line of a reply (4.5)
the sender's role is the role in the session group of the message's member
```

The hub handles reactions in the same order as the messages ([`reactionEmoji`, `unsupportedReaction`, `Session.onReaction`, `prompt`, `refuseReaction`, `Hub.onEvent`](../src/hub.ts)):

```
on chatItemReaction in the session group, outside a member support scope:
  a removed reaction                                       -> ignored
  the reacting member an observer or a relay               -> ignored
  the reacting member User                                 -> ignored
  the reacted item not a message                           -> ignored
  an emoji of the apps: 👍 👎 😀 😂 😢 ❤ 🚀 ✅             -> the prompt EMOJI, after the quote line of the reacted message (4.5)
  any other reaction, to "This reaction is not supported." -> ignored
  any other reaction, replied before for this member and the reacted message
                                                           -> ignored
  any other reaction                                       -> reply "This reaction is not supported.", quoting the reacted message
on chatItemReaction in the Main group                      -> ignored
```

A reaction is never a command or an approval: a reaction to a pending card leaves the card pending.

The hub handles live and updated messages in the same order ([`Session.onMessage`, `onUpdate`, `keepLive`, `passLive`, `prompt`, `Hub.onEvent`](../src/hub.ts)):

```
on newChatItems in the session group, from a member:
  first, each pending live message of that member -> handled as a new message, at its current text
  a message typed in live mode                    -> kept in liveItems with its text, nothing passed
on chatItemUpdated in the session group, outside a member support scope:
  not a member's received message                 -> ignored
  a live version                                  -> kept in liveItems with its text, nothing passed
  the first version after live of a pending item  -> handled as a new message
  the goal's message                              -> the edit of Goals, below, on the delivery chain; then, for another text, as here
  a / command, or "/goal ..."                     -> ignored
  the item not in prompted                        -> ignored: a message of User, a command or a message not passed
  the same text as in prompted                    -> ignored
  another text                                    -> the prompt with the new text, the same item and edited (4.5)
on chatItemUpdated in the Main group              -> ignored
```

A live message that never gets its final version, as when the sender's app closes while they type, reaches Claude at its last text before the member's next message. Its final version, when it arrives later, reaches Claude as an edit.

An edit is never a command or an approval: a member who edits a message into a `/` command gets no reply.

Any member who can send messages in the group can prompt Claude, however they joined: through the Main group, or added to the group directly.

The approved tools of a session are kept in memory, in its `Control`, with the name and the member ID of the approver. A tool counts as approved only while its approver is an admin or owner of the group, and counts again when that member becomes one again. The hub sends the approved tools to the session's attachments when they change: at `/approve N all`, at `/revoke TOOL`, after `/observer`, and after each membership event of the group, before the rights post. A new attachment gets them at once. The approvals belong to the Claude Code process of the session: they are kept when that process attaches again, as after a failed call, and dropped when `/session` comes from another process and when the session closes. A process is identified by its ID and its start time, read on Linux, macOS and Windows. A `/session` with a process ID whose start time is unknown, on other systems or after a failed read, counts as another process. While attachments of two processes are open, only those of the process of the last `/session` get the approved tools; the others get the empty list. They also end when the session's group is lost: deleted, Claude removed, or Claude no longer its owner, found at an event or at a load ([`Control.approvedTools`, `endToolApprovals`, `onEvent`, `load`, `lose`](../src/control.ts), [`Session.onLine`, `sendTools`, `endToolApprovals`, `Hub.onEvent`](../src/hub.ts), [`Service.onSession`, `onAttach`, `scheduleIdle`, `processStart`](../src/service.ts)).

The cards are those of [2.2](#22-cards), and two more:

| Tool | Request lines | Command line |
|---|---|---|
| `mode` | `I want to run in mode host: Claude Code asks you before each of my actions, and they are performed without approval here.`<br>done: `I run in mode host: ...` | `/'approve N' or /'reject N'` |
| `permission` | ``I want to use `TOOL`: `DESCRIPTION` ``, then the input preview, one code span per line, cut to fit the card ([1.9](#19-action-refusals)). For a subagent's prompt of the PermissionRequest hook, ``Subagent `TYPE` asks to use `TOOL`: `DESCRIPTION` ``. Without a description, the first line ends with `:` after TOOL. For `terminalOnly`, ``I want to use `TOOL`, and Claude Code takes its approval only in its terminal:``. When TOOL was approved for the session as the card was created, a last line `` `TOOL` is approved for this session, and Claude Code still asks for this use. `` | `/'approve N', /'approve N all' or /'reject N'`; for an approved TOOL, `/'approve N' or /'reject N'`; for `terminalOnly`, `Approve it there, or /'reject N' here.` |
| `question` | one question: `❓ QUESTION`, then one line per option, `K. LABEL: DESCRIPTION`, or `K. LABEL` without a description, each followed by `/'answer N K'` for a question of one choice. Several questions: `❓ Claude Code asks COUNT questions:`, then `K. QUESTION` and one line per option, indented by three spaces. A question of several choices ends with ` (any of them)` | one question of one choice: `Reply to this message to answer in your own words, or /'reject N'.`; otherwise `Reply to this message with your answers, or /'reject N'.` |
| `plan` | `📋 Claude Code asks to approve this plan.`, posted as a reply to the first part of the plan, which Claude posts before the card, silent, in parts of a message each | `/'approve N' to start, or reply to this message to keep planning with your changes; /'reject N'` |
| `link` | ``🔗 MCP server `SERVER` asks you to open: URL``, then the server's message | `Open it, then /'approve N', or /'reject N' to decline.` |

The last line of an answered question or plan is `Answered by NAME: LABEL.` for `/answer N K` and `Answered by NAME in a reply.` for a reply ([`cardText`, `answeredLine`](../src/control.ts)). Replies:

| Request | Condition | Reply |
|---|---|---|
| `/answer N K` | action N is not pending or has no card | `Action N is not pending.` |
| `/answer N K` | action N is not a question of one question of one choice, or has no option K | `Action N has no option K.` |
| `/approve N` or `/approve N all` | action N is a question | `Action N is a question; reply to its card to answer it.` |
| a reply to a pending question or plan card | the sender is an admin or owner | none: the text answers the card, and is not a prompt ([`Session.pass`, `repliedCard`](../src/hub.ts), [`Control.reply`](../src/control.ts)) |

<a id="sign-in"></a>Sign-in. An owner signs Claude Code in to an account with `/login`. The service runs Claude Code's `claude auth login` for the session's config folder, posts its link, and passes it the code that the owner pastes. Every Claude Code session of that folder takes the new account at its next request ([`signInTexts`, `signInCodeMs`, `signInCheckMs`, `defaultConfigDir`, `numbersText`, `sessionNotRunning`, `Session.pass`, `signInCommand`, `showLink`, `enterCode`, `setSignInDeadline`, `signInEndText`, `showSignInEnd`, `Hub.sharing`, `endSignIn`, `stop`](../src/hub.ts), [`SignIn`, `signInCode`](../src/claude-code.ts)):

| Event | Condition | Post |
|---|---|---|
| `/login` | User | none |
| `/login` | an admin | `Only owners can use /login.`, quoting it |
| `/login` | an owner; the session is not attached | `Session N is not running.`, with priority 1, quoting it |
| `/login` | an owner; a sign-in checks its code | `Another sign-in is finishing.`, quoting it |
| `/login` | an owner; the session's project folder is missing | ``❌ The project folder `FOLDER` is missing.``, quoting it |
| `/login` | an owner | the sign-in waiting for its code ends as replaced; `claude auth login` starts |
| the process prints a URL with `state` | | ``🔑 [Sign in](URL), then paste the code here.`` and ``All sessions of `FOLDER` switch, 2 and 5 too.``, quoting `/login`. FOLDER is the session's config folder, or `~/.claude` without one; the numbers are the other attached sessions with the same folder, left out without them |
| a message of the group | from the owner who sent `/login`; exactly `CODE#STATE`, STATE of the link | the message moderated: marked deleted, its text kept in the chat databases; the code written to the process; the message not passed to Claude. Any other message is handled as before |
| the process exits 0 | | `✅ Signed in as *EMAIL*.`, EMAIL of Claude Code's global config, or `✅ Signed in.` |
| the process exits otherwise | stderr has text | `❌ TEXT`, Claude Code's text after `Login failed: `, or the first line of stderr, cut to 200 characters |
| the process exits otherwise | stderr is empty | `❌ claude auth login ended with EXIT.`, EXIT the exit code or the signal |
| the process can't start | `claude` is not found | `❌ claude is not on the service's PATH.` |
| no code 10 min after `/login`, or no end 1 min after the code | | `⏹️ Sign-in timed out.`; the process is killed |
| a new `/login` | the sign-in waits for its code | `⏹️ Replaced by a newer /login.`, in place, with priority -1; the process is killed |
| the service stops | | `⏹️ Service stopped.`; the process is killed |

The service runs one sign-in at a time. The link's message takes the end's text, as new with priority 0, so it moves to the end; without the link, or when that update fails, the text is a reply to `/login`. The process runs `claude` from the service's `PATH`, with `auth login`, in the project folder of the session's last `/session`, with the service's environment, `BROWSER=true` and `CLAUDE_CONFIG_DIR` exactly as the session's `/session` sent it, unset without one. A watcher process kills it when the service exits without ending it.

<a id="waiting-lines"></a>Lines that Claude posts when Claude Code waits, each with priority 1 ([`Session.fail`, `postFailure`, `lastItemId`, `waits`, `failureLine`, `limitTexts`, `usagePage`, `usagePages`, `cardQuietMs`, `waitingKinds`, `limitResetLine`, `noContinueLine`](../src/hub.ts)). USAGE is `https://claude.ai/admin-settings/usage` for the `organizationType` `claude_team` or `claude_enterprise` of the account in Claude Code's global config, as Claude Code links them, and `https://claude.ai/settings/usage` otherwise:

| Event | Line |
|---|---|
| StopFailure `rate_limit`, automatic continue not armed | `⛔ Claude Code stopped: TEXT` and `Send a message after the reset, or after [more usage](USAGE) or /login.`, with `Press Esc in its terminal to close the usage menu first.` when Claude Code's record shows `dialog open` |
| StopFailure `rate_limit`, automatic continue armed | `⛔ Claude Code stopped: TEXT` and `Continues at the reset; sooner after [more usage](USAGE) or /login and a message.` |
| StopFailure `authentication_failed` | `⛔ Claude Code stopped: TEXT` and `Send /login, then a message here.` |
| another StopFailure | `⛔ Claude Code stopped: TEXT` and `Send a message here to try again.` |
| Notification `quota_auto_resume_stale` | `🔄 The usage limit has reset. Send a message here to continue.` |
| Notification `quota_auto_resume_disabled` | `⛔ Claude Code will not continue by itself after the usage limit. Send a message here when the limit has reset.` |
| Notification `permission_prompt`, `worker_permission_prompt`, `elicitation_dialog`, `elicitation_url_dialog` or `agent_needs_input`, without a card created in the 30 s before the hook started | `⏸️ Claude Code waits in its terminal: MESSAGE` |

TEXT is the first line of Claude Code's text, cut at 200 characters with `…`, or the error type when it is empty. A failure line with the text of the last one is not posted again until an answer or a prompt that gets an opening message, unless another item follows that line in the group, read by `apiGetChat` of the group's last item; after a failed read, and after a line whose post was refused, it is not posted. Failures are handled one at a time, so of two at once with one text one line is posted. A failure also ends the turn's steps and cards, and its opening message gets `⏹️ Stopped`.

`mode`, `permission`, `question`, `plan` and `link` are exempt from the card size check ([`Control.refusal`, `requestLines`, `questionLines`, `commandsLine`](../src/control.ts)). In `/pending`, their WHAT is `run in mode MODE`, `use TOOL`, `answer a question`, `approve a plan` and `open a link of SERVER` ([`summary`](../src/actions.ts)). `/approve N` and `/approve N all` of a `terminalOnly` card get `Action N is approved only in Claude Code's terminal.` ([`Control.ownerCommand`](../src/control.ts)). A `permission` card comes from the channel ([4.5](#45-channel)) or from the PermissionRequest hook ([4.6](#46-socket-protocol), [flow 41](flows.md#41-a-tool-prompt-of-the-permissionrequest-hook)). The last line of a `mode` or `permission` card is `Ended.` when the hub ends the card, and `Expired.` when it expires. The hub ends a `permission` card at an answer, or at a prompt that is not mid-turn, whose hook started after the card was created, and at the last detach, except the card of a subagent's prompt; it ends a card of the PermissionRequest hook when the hook's request closes, and a `mode` card at the option `requests` ([`Session.requestMode`, `turn`, `endPermissions`](../src/hub.ts), [`Service.onAttach`](../src/service.ts), [`Actions.end`](../src/actions.ts), [`cardText`](../src/control.ts)).

Posts. Claude updates its posts with priority -1 unless a row names another priority, and sends only the updates of subagent and workflow messages as new ([`Session.updateItem`](../src/hub.ts)):

| Poster | Text | Code |
|---|---|---|
| Claude | the opening message of a turn: at a prompt that starts a turn, that `User` posts or that matches a member's prompt, an empty live message with priority -1, quoting the member's prompt or reacted message when the quote fits and the group's last item, read by `apiGetChat` at the send, is another item or can't be read; a prompt that is still the group's last item gets no quote, as the turn's posts follow it. It is kept before `User`'s post and sent after it, so a post of the turn that arrives meanwhile waits for it. The first post of the turn whose hook started no earlier than the prompt's hook fills it: the start of a step, the first text, the first part of an answer, or the end line of a blank answer. A post that a group preference refuses fills it with the text in its place, or with `⏹️ Stopped` when that update fails too. When its update fails for another reason, as after its deletion, the hub drops it, logs the failure, updates it with `⏹️ Stopped` and `liveMessage: false`, and sends that post as a new message. A prompt that starts the next turn bounds it, so posts of hooks that started from then on leave it. An opening message that no post filled is updated with `⏹️ Stopped` and `liveMessage: false` at the first answer whose hook started no earlier than that bound, or than its own start while it has no bound, at the last detach, at the hub's stop, and 23 hours after its send by the wall clock | [`Session.turn`, `openTurn`, `promptQuote`, `lastItemId`, `boundOpenings`, `takeOpening`, `closeOpenings`, `startLine`, `fill`, `expireLive`, `quoteOf`](../src/hub.ts) |
| Claude | `text` of a `/turn` request, a batch of Claude's text from the MessageDisplay hook. The hub applies the batches of a message in index order, in one queue with the starts of steps, and sends its first text that is not blank as a live message with priority -1, filling the opening message. It updates the message at most once per 3 s with the text applied so far, and at once with the whole text at the final batch, still live. The message is updated with `liveMessage: false` 10 s after the final batch, before the next step or the first batch of the next text, or at Stop with the end line when the text is the answer's message. A text that outgrows a message is finalized at the part that fits, measured by `textParts`, and continues in a new live message. A batch of a message that ended is dropped, and so is the first batch of a message whose hook started before the last answer's hook. At a prompt that starts a turn, at the last detach and at the hub's stop, each live text is finalized with its own text, and so is a live text 23 hours after the send of its message, by the wall clock. For a text that fills the opening message, that send is the opening message's | [`textUpdateMs`, `textEndMs`, `Session.text`, `queueLive`, `addBatch`, `completeText`, `endComplete`, `showText`, `updateText`, `endPart`, `endText`, `endTexts`, `step`, `expireLive`](../src/hub.ts) |
| Claude | the final answer of each turn. The newest text whose first batch's hook started after the turn's start and before the Stop hook, live or among the last 20 ended that have a message or were refused, is the answer's message when its trimmed text starts the trimmed answer. Its message is then finalized with the answer after the text's earlier parts and the end line, when the text was not refused; parts that the message can't hold are sent as new messages, with priority -1, and priority 1 for the last, or the update has priority 1 when it holds the end line. Without such a text, the answer is sent in parts with the end line, with priority -1, and priority 1 for the last, the first part filling the opening message, or, without it or after a failed update of it, quoting the turn's prompt from the group, chosen by the hub from the turn records below, when the quote fits with the answer's first character and the group's last item, read at the send, is another item or can't be read, as for the opening message. A changed short description is set after the answer | [`Session.turn`, `turnQuote`, `answer`, `postAnswer`, `promptQuote`, `claim`, `endText`, `endPart`, `postRefusal`, `post`](../src/hub.ts) |
| Claude | the end line of a non-blank answer, [below](#end-line) | [below](#end-line) |
| Claude | the lines of switches, before the other posts of the request, with priority -1: `!- Model changed to MODEL!` for a request with `switched` whose model differs from the shown model, and `!- Effort changed to LEVEL!` for an effort level that differs from a known shown level. A value older than the one taken last gets no line, as for the description, and so does a hook's effort level once the status line reports. Each `!` of the text is shown as `ǃ` | [`Session.turn`, `newer`, `small`](../src/hub.ts) |
| Claude | `Session N is not running.`, with priority 1, as a reply to a prompt, or to the reacted message of a reaction, when the session is not attached at the prompt's delivery. The hub delivers the prompt after the earlier prompts and after the prompt's own file. In the first 30 s after the service's start, the reply is posted only when the session does not attach by their end | [`Session.onMessage`, `onReaction`, `deliver`, `Hub.open`](../src/hub.ts) |
| Claude | with priority -1: `!- ▶️ Claude Code started (process PID).!` at a `/session` of another Claude Code process than the recorded one, the first included, whose start time is read, after `!- ⏹️ Claude Code ended (process PID).!` of the recorded one when it had a start time; and `!- ⏹️ Claude Code ended (process PID).!` with priority 1 when the start time of the recorded process changes within 10 s after the session's last attachment closed, read once a second. A reconnection of the same process and a service restart post neither | [`Service.onSession`, `noteExit`](../src/service.ts), [`Session.postNote`](../src/hub.ts) |
| Claude | `The file of this message was not received: ERROR`, as a reply to a prompt whose file was not received, see [4.5](#45-channel) | [`Session.deliver`, `receive`](../src/hub.ts) |
| Claude | the reply to the one-line `/` texts of the rules above, quoting the message | [`commandsApproversOnly`, `Session.onMessage`](../src/hub.ts) |
| Claude | `This reaction is not supported.`, as a reply to the reacted message of a reaction other than the apps' eight emoji, after the earlier prompts. The session gets nothing for it. The reply is posted once for each member and reacted message while the service runs, and never for a reaction to this reply | [`reactionEmoji`, `unsupportedReaction`, `Session.refusedReactions`, `onReaction`, `refuseReaction`](../src/hub.ts) |
| Claude | `note` of a `/turn` request, a line about one of Claude Code's own prompts, without a quote, with priority -1, before the other posts of the request. See the hook's notes below | [`Session.turn`](../src/hub.ts), [`recordKind`, `noteOf`, `taskNote`, `peerName`](../src/hook.ts), [`teammateStopLine`, `shortened`](../src/messages.ts) |
| Claude | `note` of a PostCompact request, `⚙️ Context summarised automatically: PRE → POST tokens`, or `on request` for a summary after `/compact`, without a quote, with priority -1. A group preference never refuses it: it has no SimpleX link, file, voice message or report | [`Session.turn`](../src/hub.ts), [`compactionNote`](../src/hook.ts), `prohibitedGroupContent` in [`Internal.hs`](../../../src/Simplex/Chat/Library/Internal.hs) |
| Claude | `step` of a `/turn` request, the line of a tool use, [below](#step-lines) | [below](#step-lines) |
| `User` | each prompt typed in the terminal, also one typed during a turn, in parts. A prompt with `typed: false` is left out, such as a notification of a background task. A request without `typed`, from an older plugin, is posted as typed. Blank prompts, prompts made only of this server's channel tags, the prompts pushed from the group and one-line `/` commands are left out too. `User` posts in the group that is marked with the session's number | [`Session.turn`](../src/hub.ts), [`User.post`](../src/user.ts) |
| Claude | a text in place of an answer, a note, the line of a step or a terminal prompt that the core refuses with `feature not allowed NAME`, as `SimpleX links` for a SimpleX link. The text for an answer is `Claude's answer was not posted: NAME are off in the group of this session; its owners can turn them on in the group's preferences.`, quoting the turn's prompt by the rule of an answer posted as a new message, read when the text is posted. A note, or the line of a step, is replaced by `Claude's note was not posted: ` and the same preference text. A text of Claude whose send or update is refused gets `Claude's text was not posted: ` and the same preference text, once; its message is finalized with the text accepted last, and its later batches are dropped. Such a text, also one that outgrows a message, ends at once, and an update scheduled before its end is skipped. At Stop it counts as the answer's message when its trimmed text starts the trimmed answer, so the answer is not posted again. When a refused post of Claude would fill the turn's opening message, its text in place fills the opening message, updated with `liveMessage: false` and priority 0, or 1 with the end line, and is not posted separately. A terminal prompt is replaced by `User's prompt was not posted: NAME are not allowed for User in the group of this session; its owners can allow them in the group's preferences.`, even while NAME is on only for roles above that of `User`. Claude is an owner of the group, so its answers and notes get only the texts with `are off`. The turn goes on | [`Session.turn`, `answer`, `postAnswer`, `promptQuote`, `step`, `startLine`, `fill`, `refused`, `updateText`, `refuseText`, `claim`, `postRefusal`, `notAllowedForUser`](../src/hub.ts), [`refusedFeature`, `featureOff`](../src/tools.ts) |
| Claude | messages and files sent by `reply`, at once, quoting the message of `reply_to` | [`AgentTools.reply`, `sendReply`](../src/tools.ts), the `replyChat` of the [`Session`](../src/hub.ts) constructor |
| Claude | the rights of the member's role, below. They are posted once for each join and each role change of a member other than `User`, at its `joinedGroupMember`, `connectedToGroupMember` or `memberRole` | [`Session.announceRights`, `Hub.onEvent`](../src/hub.ts), [`approverRights`, `senderRights`, `observerRights`, `sessionApproverRoles`, `canSend`, `rightsText`](../src/control.ts) |

<a id="step-lines"></a>The line of a step, `step` of a `/turn` request. Source:
- [hub.ts](../src/hub.ts):
  - `Session.turn`
  - `step`
  - `showSteps`
  - `showStep`
  - `startLine`
  - `endStep`
  - `endSteps`
  - `endLive`
  - `expireLive`
  - `watchLive`
  - `remember`
  - `Hub.stop`
  - `liveLineMs`, `stepCheckMs`, `stepPostMs`
- [`Service.onAttach`](../src/service.ts)
- [`stepOf`, `stepText`, `displayPath`](../src/hook.ts)
- [`duration`](../src/messages.ts)

Posts:
- At the step's end, its final text is sent with priority -1.
- A step without an end is sent as a live message with priority -1:
  - 10 s after its start;
  - at a batch of Claude's text whose hook started after the step's, before that text.

  At the step's end, that message is updated with the final text and `liveMessage: false`.
- An end that arrives before its start is sent as a message with priority -1,
  and the hub then posts nothing for the start.
- The line of a step without an end is updated, or sent without a message, with its own text and `liveMessage: false`:
  - at an answer or a prompt that is not mid-turn, for each step whose hook started before that request's hook;
  - at the last detach and at the hub's stop, for every step.

  The hub then posts nothing for the step's later end.
- The hub keeps the IDs of the last 100 finished steps.
- A line still live 23 hours after the step's start, by the wall clock,
  is updated with its own text and `liveMessage: false`.
  The step's later end is sent as a new message with priority -1.
  For a line that fills the opening message, that time starts at the opening message's send.
- The hub checks the ages before each step, and every minute while a step, an opening message or a text is live.
- For a live line that the core refuses or that fails, the hub posts nothing at its end.
  A failed send and a failed update are logged.
- The hub's stop waits for the updates in progress.

<a id="end-line"></a>The end line of a non-blank answer:
- `!- Done in FIGURES!`, appended to the answer's last part after a line break.
- When the last part with the line does not fit one message, measured by `textParts`,
  the last part is cut before its last N + 1 characters, N the line's length,
  and those characters start a new last part with the line.
- The message that ends with the line gets priority 1: in its send, or in the update that adds the line.
- FIGURES is the request's `usage`, such as `2 min 51 s · 16K output tokens · 673K tokens in context`.
  Without `usage` it is DURATION, from the newest turn record not after the Stop hook whose prompt started a turn
  to the Stop hook, in the format of the step lines.
  Without both, the line is `!- Done!`.
- The weekly window of the newest `limits` follows until its `resetsAt`, as ` · week: N% D.Dd` with no-break spaces:
  - N rounded down, followed by `❗️` at 95% or more;
  - D.Dd the days passed since its week's start, 7 days before `resetsAt`, rounded down to a tenth;
  - 0.0 before that start.
- The machine's state follows, read by the service when the Stop request is handled:
  ` · RAM SIZE free` and ` · disk SIZE free` of the data root,
  each followed by `❗️` (U+2757 U+FE0F) when low, as `machineParts` makes them.
- `❗️` is not an ASCII `!`, so the core's parser of `!- TEXT!` ends the small-print span only at the line's last `!`
  (`styledP` in [`Markdown.hs`](../../../src/Simplex/Chat/Markdown.hs)).
- A blank answer adds no line, and an empty opening message is finalized with the end line's text.
- A refused answer gets the end line after its refusal text,
  which fills the opening message or is posted, with priority 1.
- A refused streamed text and a refusal whose update of the opening message fails get no end line.

Code:
- [`Session.turn`, `answer`, `postAnswer`, `claim`, `endPart`, `fill`, `updateText`, `updateItem`](../src/hub.ts)
- [`postRefusal`, `turnStart`, `endLine`, `withLine`, `small`, `Hub.machine`](../src/hub.ts)
- [`weekParts`, `machineState`, `machineParts`](../src/status-line.ts)
- [`duration`](../src/messages.ts)

<a id="agent-messages"></a>Agents and workflows. Source:
- [hub.ts](../src/hub.ts):
  - `Session.onAgents`
  - `onAgent`
  - `readAgents`
  - `showCard`
  - `moveCards`
- [`Agents`, `cardText`, `agentsLine`, `small`](../src/agents.ts)
- [`cardState`](../src/agents.ts)
- [`agentEvent`, `agentRole`, `leadTask`, `taskOf`](../src/hook.ts)

| State | Text | Live |
|---|---|---|
| a subagent working | `!- 🤖 TYPE · DESCRIPTION!`, then `!- N steps · X tokens · since HH:MM UTC · last: STEP!` | on |
| a named agent or a teammate | as a subagent, with `@NAME` in place of TYPE | on |
| a teammate idle between its turns | `!- 🤖 @NAME · DESCRIPTION!`, then `!- idle since HH:MM UTC · N steps · X tokens!` | on |
| stalled | `!- 🤖 TYPE · DESCRIPTION!`, then `!- N steps · X tokens · ⚠️ no step since HH:MM UTC · last: STEP!` | on |
| ended | `!- 🤖 TYPE · DESCRIPTION · ✅ M:SS · N steps · X tokens!`, then `!- RESULT!`, the first line of its hand-back or its answer; `❌` for a failure, `⏹️` for a kill, a stop, the last detach, the hub's stop or 23 hours | off |
| a workflow working | `!- ⚙️ NAME · since HH:MM UTC!`; the board line shows its last phase | on |
| a workflow ended | `!- ⚙️ NAME · ✅ M:SS · PHASE d/t · … · X tokens!` | off |

- Each line is its own small-print span, with each `!` of the line replaced with `ǃ` (`small`): one span over several lines is left unformatted when a later line starts a block, such as `- ` of a list item (`paragraphP` in [`Markdown.hs`](../../../src/Simplex/Chat/Markdown.hs)).
- One message, with priority -1, sent live, is posted for each of these:
  - an agent that SubagentStart reports with its record;
  - an agent whose first event comes while it has no message, as after a restart of the service;
  - a workflow that the lead starts.

  Workflow agents get none.
  The lead's `Agent` and `Workflow` tool uses get no step line.
- An agent's record, `subagents/agent-ID.meta.json`, gives its role:
  - a teammate for `taskKind` `in_process_teammate`, named by the record's `name`, else `agent_type`;
  - no message for another `taskKind`;
  - a named agent for a non-blank `name`;
  - else a subagent.
- The fields of the texts:
  - TYPE is `agent_type`;
  - NAME is the agent's name, quoted as `'NAME'` when it has white space or ends with a punctuation mark (`viewName`);
  - DESCRIPTION is the record's;
  - steps are the agent's tool uses;
  - X is the input, cache and output tokens of its latest request in its transcript, read every 2 s,
    and at the end the figures of the lead's result or task notification;
  - while working, `N steps` is left out when N is 0, and `X tokens` when X is 0 or not yet read;
  - M:SS, at the end, is the time since its start or its resumption;
  - stalled is an agent with no event for over 2 min with no open step, or for over 10 min with one;
  - HH:MM is a time in UTC:
    - while working, of the start or the resumption;
    - while idle, of a teammate's last turn's end;
    - while stalled, of the last event, in place of the start;
  - STEP is the step open at the message's last edit, else the last step that ended;
  - an idle teammate's message has no clock and no stall;
  - in a workflow's text, d is the ended agents of a phase and t its started ones;
  - RESULT of a failed teammate is its error.
- A live message is edited only when its state changes between working, stalled and a teammate's idle state,
  or after each answer of Claude.
  Its counts and times show the values of that edit.
  A stall is found at the next read of the agents, every 2 s while the session is attached.
  Its end is edited at once with `liveMessage: false`, and again when the task's figures arrive.
  The note of a task notification of a known agent or workflow is not posted.
  A subagent resumed after its end gets a new message.
- Each edit has priority -1.
  It is sent as new, so the message moves to the end of the group, unread,
  when a message follows it that is not of the session's agents and workflows, ended ones included (`followedByOthers`).
  Otherwise it stays in place, so the agents' messages at the end of the group keep their order.
  An idle teammate's message always stays in place.
- After each answer of Claude, each live message other than an idle teammate's is edited with its current text,
  as new with priority -1 and without a read, so the working agents and workflows show below the answer.
  A blank answer that completes no opening message posts nothing, and moves no message.
- A teammate goes idle at the end of each of its turns, and ends at its approved shutdown.
  An idle teammate works again in its own message at a start, step, report or message no older than its idle time.
- An agent whose message ended gets a new message, as a subagent does, at any event no older than that end.
  The one exception is the turn end that follows a teammate's shutdown, the end of the turn that approved it.
- Events are ordered by the start of their hooks, so a late event of an earlier turn changes no state.
- A message ends `⏹️` 23 hours after its post; the next event of a named agent or a teammate then posts a new message.
- While agents or workflows work, the session's message on the board has a line
  `🤖 NAME · NAME · N agents working · K stalled since HH:MM UTC · ⚙️ NAME PHASE d/t`:
  - the names of the working named agents and teammates, in the order of their messages;
  - then the count of the working subagents and workflow agents;
  - HH:MM, the last event of the agent stalled longest, so the line changes only with the agents' states.

  An idle teammate is neither named nor counted.
  The session group's short description shows no counts.

<a id="named-agents"></a>Named agents and teammates.
What they say is Claude's message, marked with the agent's name by the plugin.
Source:
- [`Session.onAgent`, `changeAgent`, `postReleased`, `postMarked`, `postBetween`, `claudeRecipients`](../src/hub.ts)
- [`Agents.newText`, `Agents.named`, `Agents.hold`, `endTurn`, `closeTurn`, `closeTurns`, `release`](../src/agents.ts)
- [`agentChange`, `messageOf`, `stepText`](../src/hook.ts)

| Post | Text | Priority |
|---|---|---|
| an agent's message to all teammates (`*`), or to a recipient that is neither Claude nor an agent of the session | `*@NAME:* TEXT` | -1 |
| an agent's hand-back, and the result of each of its turns, or its last message to Claude without a result | `*@NAME:* TEXT` | -1 |
| an agent's message to another agent of the session | `!- @FROM → @TO: SUMMARY!` | -1 |
| Claude's message to an agent of the session, the step line of the lead's `SendMessage` | `!- → @TO: SUMMARY!` | -1 |

- `*@NAME:* TEXT` holds the whole text; each part of a long text is marked and cut to fit with its mark.
- SUMMARY is the message's `summary`, else its first line. TO is the agent's name.
- Another agent of the session is a named agent or a teammate of the records beside the session's transcript
  (`subagents/agent-ID.meta.json`), by its name in any letter case or its ID, with a message or without one.
- Claude's step line shows also when Claude passes on a member's message.
- A turn's result equal, trimmed, to the agent's last posted text is not posted again,
  so a result that repeats its message is posted once.
  A message or a report is posted each time.
  Blank texts are not posted.
- A message to Claude (`team-lead` or `main`) is held until the end of its turn.
  A turn without a result posts it when the turn ends, fails or is stopped, also at the last detach and the hub's stop.
- A message that arrives after a later turn's end with a result is not posted.
- An agent's `SendMessage` gets no step on its message. At its PostToolUse with success:
  - a string `message` is its message, in full;
  - a `shutdown_response` with `approve` true, in `message` or in the input, ends a teammate;
  - other structured messages post nothing.
- The lead's `SendMessage` keeps the step line `🔧 SendMessage`
  for a recipient that is no agent of the session, as `*`, another session or an unnamed subagent,
  and for a structured message.
  So the plugin's posts name only the session's named agents and teammates.
- A teammate's message gets no `✉️ Message from NAME` note.
- The note of a peer prompt (`📋 Report from subagent NAME`, `✉️ Message from NAME`) is not posted
  when its sender, `origin.from` else `origin.name`, is a named agent or a teammate with a message.
- Unnamed subagents post no marked message.
- A member's message to agents, one that starts with their `@names` or replies to an agent's post,
  reaches Claude as every message does.
  Claude's instructions tell it to send the message to those agents, and to ask when a name looks misspelt
  ([4.5](#45-channel)).

Stops of agents and teammates. Source:
- [`Session.stopAtError`, `failTeammate`](../src/hub.ts)
- [`Agents.fail`](../src/agents.ts)
- [`lastApiError`](../src/claude-code.ts)
- [`agentChange`](../src/hook.ts)

Stops at a usage limit keep their notes, priority 1:
- `⛔ Agent "…" stopped: REASON` of a task notification;
- `⛔ Teammate "NAME" stopped: REASON`:
  - of a teammate whose turn ends at an API error of type `rate_limit`, the teammate then idle;
  - of a failed idle notification of a teammate whose transcript ends so (`lastApiError`, `usageLimit`);
  - of a teammate without a message.

Other stops of a teammate:
- Another API error at the end of a teammate's turn, in its StopFailure or in its failed idle notification,
  ends its message `❌`, with REASON, the first line of the error, as its last line.
  It posts neither a note nor the error as its marked message.
- A failed idle notification of a teammate whose transcript ends without an API error,
  as after an exception in the teammate's loop, ends its message `❌` with REASON.
  It keeps its note `⛔ Teammate "NAME" stopped: REASON`, priority 1.

A teammate's turn that ends at an API error runs the StopFailure hook with the teammate's `agent_id`.
Its SubagentStop does not run.
The hook sends it as the teammate's `stop` with the `error` type,
in place of the session's `⛔ Claude Code stopped` line.
The StopFailure of another agent keeps that line.
One stop of a teammate is alerted once, whether its StopFailure or its failed idle notification comes first.

Rights posts, by the member's role in the session group:

| Role | Post |
|---|---|
| `owner` | `NAME is an owner and can send prompts to Claude and the group's commands, and approve tool use.` |
| `admin` | `NAME is an admin and can send prompts to Claude and the group's commands, and approve tool use. You can change role to observer to stop it: /'observer #G ID'` |
| `moderator`, `member`, `author` | `NAME is a member and can send prompts to Claude; the group's commands and approvals need the role admin or owner. You can change role to observer to stop it: /'observer #G ID'`, with `a moderator` or `an author` for those roles |
| `observer` | `NAME is an observer and can't send messages.` |

#G is the session group, and ID is the member. The core raises no `memberRole` event for a role change that Claude makes itself, with `/observer`. The reply to `/observer` is the observer's post instead.

Parts ([`textParts`](../src/hub.ts), [`fitsMessage`](../src/tools.ts)): the hub cuts the text into the longest runs of whole characters that `fitsMessage` accepts as one message. `fitsMessage` is the measure of `send` in [1.3](#13-send), in UTF-8 bytes. The first part is measured with its quote. The hub puts up to 14962 bytes of text into a part without a quote: 14962 Latin, 7481 Cyrillic or 4987 CJK characters, fewer for characters escaped in JSON.

Claude can quote a message in its answer and its replies. When the core refuses such a post with `errorStore` `invalidQuote` or `chatItemNotFound`, as for a deleted prompt, or with `largeMsg`, as for a reply that quotes a message near the size limit, the post is sent again without the quote ([`Session.post`, `isRefusedQuote`](../src/hub.ts)).

<a id="goals"></a>Goals ([`Session.goalCommand`, `setGoal`, `editGoal`, `dropGoal`, `confirmGoal`, `goalLine`, `goalStatus`, `reportLine`, `reminderPrompt`, constants from `goalReminderLine` to `checkInWaits`](../src/hub.ts), [`parseGoal`, `maxGoal`](../src/control.ts), [`goalTool`, `AgentTools.report`](../src/tools.ts)). A session group has one goal at most, kept in its custom data ([architecture 8.3](architecture.md#83-state)). `/goal` is a command of the group's admins and owners, on one line or more, handled on the `delivery` chain in arrival order; a moderator, member or author gets the one refusal of the commands, and `User`'s is ignored. Replies quote the command and have no priority unless a row names another:

| Message | Condition | Reply | The goal |
|---|---|---|---|
| `/goal TEXT` | TEXT over 4,000 characters | `A goal is limited to 4000 characters (got N).` | unchanged |
| `/goal TEXT`, `/goal`, `/goal clear` | Claude Code's own goal is set | `Claude Code's own goal is set; clear it in its terminal with /goal clear.` | unchanged |
| `/goal TEXT` | Claude Code does not run | `Session N is not running.`, with priority 1 | unchanged |
| `/goal TEXT` | otherwise, with or without a goal in any state | a ✅ reaction on the command, or `!- ✅ Goal set!` while the group's preference refuses reactions; Claude gets the message as a prompt from its sender | `active`, TEXT, 0 turns |
| `/goal` | a goal | `!- goal STATE · DURATION · N turns!`, `1 turn` for one, quoting the goal's message; DURATION by `duration` from the time the goal was set to now, or to its end | unchanged |
| `/goal`, `/goal clear` | no goal | `!- No goal set!` | none |
| `/goal clear`, or `stop`, `off`, `reset`, `none` or `cancel`, in any letter case | a goal, also while Claude Code does not run | a ✅ reaction on the command, or `!- ✅ Goal cleared!` while reactions are refused | none |

| Event of the goal's message | Condition | Post | The goal |
|---|---|---|---|
| an edit into `/goal TEXT` | from an admin or owner, TEXT differs, Claude Code runs | `!- ✅ Goal set!`, quoting it; Claude gets the edit marked edited | `active`, TEXT, set anew at the edit's time with 0 turns |
| an edit into `/goal TEXT` | the same TEXT | none | unchanged |
| an edit into `/goal TEXT` | over 4,000 characters, Claude Code's own goal set, or Claude Code not running | the reply of the table above | unchanged |
| an edit into `/goal ...` | from a moderator, member or author | `Only admins and owners of this group can send / commands.`, quoting it | unchanged |
| an edit into `/goal` or `/goal clear` | from an admin or owner | `!- ✅ Goal cleared!`, quoting it | none |
| an edit into another text | | `!- ✅ Goal cleared!`, quoting it; Claude gets the edit as any edited prompt | none |
| a deletion | | `!- ✅ Goal cleared!`, without a quote | none |

An edit of another message into `/goal ...` passes nothing, as an edit into a command. Claude reports with the tool `goal` ([4.1](#41-tools-in-the-plugin)), and the report is applied at the answer of its turn:

```
after an answer, also a blank one or one whose post failed, while the goal has not ended:   turns + 1
  with a report:                    blocked, keeping resend; or completed or failed at the answer's time
                                    post "!- goal STATUS!" or "!- goal STATUS: REASON!", priority 1, quoting the goal's message
  blocked or paused:                unchanged
  active:                           toolUses 0, the answer's turn quoting the last reminder or check-in: count + 1
                                    toolUses above 0: count 0; toolUses absent: count unchanged
    count 3:                        paused; post "!- ⏸️ Goal paused: 3 turns without a tool use. Send a message here to continue.!",
                                    priority 1, quoting the goal's message
    subagents or workflows working: no reminder
    otherwise:                      the reminder is due, after this answer
at each read of Claude Code's record, every 2 s while the session is attached:
  due or held, with a report in the turn under way, or a later answer, prompt to the session or turn start than its answer:
                                    dropped; the next one is made at that turn's answer, and none after a turn ended with Esc
  due, state busy or waiting, or Claude Code's own goal set:                kept
  due, state shell:                 held until 30 minutes from now, 1 hour after one check-in, 2 hours after more
  due, another state or none:       the reminder: post "!- ↻ goal reminder!", priority -1, quoting the goal's message,
                                    then the prompt line from Claude, item the line's, replyTo the goal's message and sender
  held, state waiting or Claude Code's own goal set:                        kept
  held, at its time:                state busy: no reminder; shell: the check-in, as the reminder with its text; otherwise: the reminder
a prompt of a person delivered, or typed in the terminal, while the goal is blocked or paused:
                                    active, count 0; post "!- ▶️ Goal resumed!", priority -1, quoting the goal's message
at the end of a turn with a failure, at an attachment and at the last detach:     no reminder
```

The state is the one of the list of sessions ([4.2](#42-main-group)), so `idle` is read as `shell` while a monitor of a WebSocket that Claude started runs: such a monitor holds the reminder, with the same check-ins, as a background command does.

The prompt of a reminder is the quote line of `/goal TEXT`, then ``Continue working on the goal in the quoted message. If it is done, if you cannot continue until a member answers, or if it cannot be done, call the `goal` tool.``, or for a check-in ``A background command is still running. Check its output now. If it is stuck, fix it or stop it. Then continue working on the goal in the quoted message, or call the `goal` tool.``. After a summary of the context, a `/clear` or a `/resume`, until the next reminder is sent, `The goal:` and TEXT follow on two more lines. Each line of a goal is one small-print span, with each `!` replaced with `ǃ`; a REASON is on one line, trimmed. A refused reminder, report, pause or resumed line is replaced as a note is. The reminder is kept in memory only, and nothing is written to the group's custom data for a change of the reminder alone, so after a restart of the service no reminder is sent and no turn starts until the next answer.

Turn records, added at a `/turn` with `prompt`, are read and changed before the first await of each `/turn` ([`Session.turns`, `turn`, `turnQuote`](../src/hub.ts)):

```
on /turn {at, prompt, midTurn, takenAt}:
  item = oldest pushed prompt that prompt contains in a channel tag of this server,
         or that equals prompt and was pushed in the last 60 s; else null
  turns += {at, item}, unless at is below answeredAt, or midTurn is true and nothing matched
  turns += {takenAt, null}, when takenAt is given and not below answeredAt
  the matched pushed prompts are removed
on /turn {at, answer}, also an empty answer:
  earlier = turns with at below the answer's at
  earlier not empty:
    quote = the item of the newest of earlier; null gives no quote
    turns = turns without earlier
  earlier empty:
    quote = the oldest pushed prompt not quoted yet and pushed at or after answeredAt, marked quoted; it stays in pushed for its prompt
  answeredAt = max(answeredAt, at)
at = performance.timeOrigin of the hook process; absent: Infinity for an answer's quote, now otherwise
```

<a id="session-group-profile"></a>Group profile ([`Hub.createSessionGroup`, `Session.details`, `goalParts`](../src/hub.ts), [`sessionCommands`, `Control.load`, `describe`, `updateProfile`](../src/control.ts)):

| Field | Value |
|---|---|
| display name | `N · NAME`, folded to a valid display name, renamed at a new title |
| description | the latest recap of Claude Code, none before the first; a group is created without one |
| short description | `ACCOUNT · MODEL · effort LEVEL · goal STATE`, the parts known so far: ACCOUNT the email of Claude Code's OAuth account; STATE of the group's goal, `set` while it is active, blocked or paused, `completed` or `failed`, or, while the group has none or Claude Code's own goal is set, of Claude Code's goal, `set`, `met` or `failed`; none without a goal |
| history | on |
| direct messages | off |
| command menu | as in [2.5](#25-group-profile), then `/goal` "Set a goal for Claude", with empty params, so a tap puts `/goal ` in the message field, and `/login` "Sign in to Claude"; updated at each load when it differs |
| chat layout | `terminal`, which the apps name Flat, set only when the group is created |
| members | `Claude`, the members invited through the Main group, the members others added directly, `User` |
| peer types | `Claude` `agent`; `User` `human`, set at each service start ([`User.open`](../src/user.ts), [`updatedUser`](../src/core.ts)). A member who joined while `User` had `agent`, as in 0.3.0, gets `human` with `User`'s next post in the group, with the event `updated profile`: the core sends a member's profile to a group before the next message after a change of its name, full name, short description, description, image or peer type |

Claude makes the profile updates one at a time. It starts each from the group's current profile in the chat database and changes only the display name, the short description, the description or the command menu. So a rename and a model change that overlap both stay. The short description and the description are set together, when the model, the effort level, the account, the goal state or the recap changes; so a description an owner wrote, or the one of an earlier version, is replaced then. After an update that changed the profile, the next one waits until a minute has passed and then sets the values of that time, because each update shows `updated group profile` to every member ([`Session.describe`, `profileEveryMs`](../src/hub.ts)).
At the service's stop, a waiting update is set at once ([`Session.endDescribing`, `Hub.stop`](../src/hub.ts)).

The hub reads the account, the goal state, the recap and the title of each attached session every 2 s, with its record, by `AccountReader` and `TranscriptReader` ([architecture](architecture.md#claude-code-transcriptreader)), and keeps them in the session's `session.json` ([`Session.readClaudeCode`](../src/hub.ts)).

The hub takes the model and the effort level of a `/turn` only when its `at` is not older than the `at` of the value it took last. It keeps the two times apart, one for the model and one for the effort level. The model of a `/title` comes with the `at` of its SessionStart hook, as described in [4.6](#46-socket-protocol). A request without `at` counts as the current time. So when a Stop request that waited for its transcript entry arrives after a later model switch, the model of the switch stays ([`Session.turn`, `newer`](../src/hub.ts)). The model of a request with an answer that equals the shown model without a final `[1m]` counts as the shown model, because the transcript names the 1M context variant without that suffix ([`Session.turn`](../src/hub.ts)).

After the first request with `statusLine` in a session, the hub takes the effort level only from requests with `statusLine`. The hooks send the level of the turn, which is `xhigh` after `ultrathink` and can be a skill's or the prompt's own level, while the status line command sends the session's level. So the level of one turn posts no line once the status line reports ([`Session.turn`](../src/hub.ts)).

The hub keeps the `limits` of the request whose `at` is not older than that of the limits it keeps, in memory, for the end line ([`Session.turn`, `endLine`](../src/hub.ts)).

### 4.4 Tool results in the plugin

<a id="plugin-results"></a>

Refusals of a new action, first match, in place of those of [1.9](#19-action-refusals):

| Text | Condition | Code |
|---|---|---|
| `The SimpleX service is stopping.` | the service stops | [`hubTexts`](../src/hub.ts) |
| `The group of this session is lost. Start a new Claude Code session.` | the session group was deleted, Claude was removed from it or lost its owner role | [`hubTexts`](../src/hub.ts), [`losesControl`, `isLost`](../src/control.ts) |
| `20 actions are pending; wait for the approvers' decisions.` | 20 actions of the session in state `pending` | [`hubTexts`](../src/hub.ts), [`Actions.create`](../src/actions.ts) |
| the texts of [1.9](#19-action-refusals) for 20 actions being performed and for the card size | as in 1.9, with the actions counted per session | [`Actions.create`](../src/actions.ts) |
| `The group of this session has no admin or owner to approve actions. Members of the Main group join it by /join N there; without members, run npx -y @simplex-chat/mcp@VERSION link in a terminal.`, with VERSION the plugin's version | the session group has no approver | [`noSessionApprover`, `Control.refusal`](../src/control.ts), [`linkCommand`](../src/owner.ts) |

Errors of the session process ([`startSession`, `ServiceLink.call`, `forward`, `failureText`, `toolError`](../src/session.ts)):

| Text | Condition |
|---|---|
| `This Claude Code run is not interactive, so it has no SimpleX group; the SimpleX tools work in interactive sessions.` | every call of a run that is not interactive, or of a session process that the service refused with status 403 |
| `Plugin option KEY: EXPECTED expected, got VALUE. Change it in /plugin > Installed > simplex > Configure options.` | every call after an invalid option at the session's start |
| `The SimpleX service stopped; repeat the call.` | the service is not running or is stopping (503), or the call's stream ended without a result |
| `Restart Claude Code to update the SimpleX plugin.` | the service speaks another protocol version |
| `The SimpleX service of ROOT belongs to opencode. Set another SIMPLEX_MCP_HOME for Claude Code.` | the service of ROOT runs the sessions of another application |
| `The SimpleX service exited; see ROOT/service.log`, `The SimpleX service did not start in 5 minutes.`, or the service's error text | the service could not start |
| `Unknown session; restart the Claude Code session.` | the service has no folder for the session, even after one repeat |
| `Cancelled.` | the service returned `{result: null}` for a call that was not aborted |

The session server attaches again when its `/attach` ends or its start fails, a spawn error included, and first starts the service when none runs. It tries after 1 s, and after each failure twice as late, up to 30 s. It stops trying when its stdin closes, when the service refuses it with status 403, or when the service speaks another protocol version, the `ProtocolError` ([`ServiceLink.start`, `close`, `reconnect`, `open`](../src/session.ts), [`ProtocolError`, `ServiceClient.ensureService`](../src/client.ts)).

### 4.5 Channel

<a id="channel"></a>Capabilities of the session server: `experimental: {"claude/channel": {}, "claude/channel/permission": {}}` ([`startSession`](../src/session.ts)).

Notifications to Claude Code, in [`session.ts`](../src/session.ts):
- `notifications/claude/channel` of a prompt, by `Withdrawals.passed` with the message of `promptMessage`:
  - `content`: the prompt's text, after the quote line of a reply or a reaction;
  - `meta.from`: the sender's display name;
  - `meta.item`: the item ID in the session group, as a string; for a reaction, the reacted message's ID;
  - `meta.file`: the path of the prompt's file, when it has one;
  - `meta.reply_to`: the quoted item's ID, as a string, when the group has it;
    for a reaction, the reacted message's ID;
  - `meta.reply_to_from`: the quoted message's sender, when the group knows it;
    for a reaction, the reacted message's sender;
  - `meta.edited`: `"true"` for the new text of an edited message.
- `notifications/claude/channel` of the notice of a withdrawn prompt, by `notice`:
  - `content`: `Withdrawn by its sender.` (`withdrawnText`);
  - after a stop, `content` goes on with ` Your turn that worked on it was stopped.` (`stoppedText`);
  - `meta.from`: the sender of the withdrawn prompt;
  - `meta.item`: its item;
  - `meta.withdrawn`: `"true"`.
- `notifications/claude/channel/permission`, by `startSession`:
  - `request_id`;
  - `behavior`: `allow` or `deny`.

Notifications from Claude Code:

| Direction | Method | Params | Code |
|---|---|---|---|
| from Claude Code | `notifications/claude/channel/permission_request` | `request_id`, `tool_name`, `description`, `input_preview`, all strings | [`permissionFields`, `permissionRequest`, `startSession`](../src/session.ts) |

A `{tools}` line of `/attach` sends no notification.
The session server keeps it as the approved tools of that attachment,
and `pre_tool_use` answers from the list of the current attachment only,
so the list is dropped when the attachment ends or is dropped after a failed call
([`ServiceLink.open`, `ServiceLink.approvedBy`](../src/session.ts)).

<a id="withdrawn-prompts"></a>A member withdraws a prompt by deleting it for everyone,
while it is that member's newest prompt passed to Claude since the service started
([`Session.withdraw`, `deletedBySender`](../src/hub.ts)).
These withdraw nothing:
- a moderation by another member;
- a deletion of an older prompt;
- a deletion while the session's Claude Code is not attached.

A prompt that its sender deleted before the service passed it is not passed, also while its file is received.
The group shows the app's own deletion, and the plugin posts nothing for it.
The session server then acts by the state of the prompt in Claude Code
([`Withdrawals`](../src/session.ts), [`hooks/withdraw.ts`](../hooks/withdraw.ts)):
- Not yet passed to Claude: Claude Code drops it at the turn's start or the step that would pass it,
  when the plugin's hooks module answers `prompt_submit` with a drop.
  Each later edit or reaction of it is dropped too.
- In the running turn: the session server writes the [withdrawals file](architecture.md#files-withdrawalsfile).
  The module reads its text every second, and at a change stops the turn with `$.turn.abort`, as Esc does.
  The turn's running tools and foreground subagents stop.
  Background agents and background commands keep running.
  Then Claude gets the notice with the stop.
- Answered: Claude gets the notice 2 s later, or at once at a check of a turn without it.
  The notice starts a turn when Claude Code is idle.
- Without the module, Claude gets the notice at once.
  Claude Code passes the prompt too when it was still queued.

<a id="hooks-module-tools"></a>The tools of the hooks module answer in every run, without the service.
Their descriptions, which Claude sees, say that Claude never needs to call them.
- `prompt_submit`, with input `{items}`, answers before Claude Code passes Claude a prompt of this channel:
  - `{"drop":true}` when one of the items was withdrawn before Claude read it;
  - `{"drop":false}` otherwise;
  - with `signal`, the path of the withdrawals file.
- `turn_check`, with input `{items, stopped?}`, answers when that file changed during a turn:
  - `{"stop":[...]}`: the items of the turn withdrawn since;
  - with `stopped`: the items whose turn the module stopped get their notice.

Limits:
- Hosts on stream-json merge queued channel messages into one prompt.
  When such a prompt is dropped, its other prompts are sent to the channel again.
  A notice in it is lost, as is a prompt passed before a restart of the session server.
- A restart of the session server forgets the withdrawals and the module's calls:
  - a prompt still queued then reaches Claude with its notice;
  - until the next prompt of the group passes the module, a withdrawal in the running turn only tells Claude.

Claude Code loads the module in the versions of [4.8](#hooks-module),
while its rollout flag of plugin hooks modules, `tengu_plugin_hooks_modules`, is on.
Under managed settings with `allowManagedModsOnly`, it loads only when managed settings:
- enable the plugin from a local marketplace that they declare;
- or list it in `prependPlugins` or `appendPlugins`.

Channel instructions, in Markdown ([`channelInstructions`](../src/session.ts)):
- the attributes of a prompt;
- the quote line of a reply with examples;
- edits;
- withdrawn messages: Claude stops acting on them and says in short what it stopped or will not use;
- reactions;
- the posts of a turn and of `reply`;
- the language name after the opening backticks of every code block, and `text` for output and other text that is not code;
- messages to Claude's agents: a message that starts with their `@names` or replies to an agent's post is for them;
  Claude sends it to them, and asks when a name looks misspelt;
- goals:
  - the goal as a message;
  - the reminder after each answer as a reply to the goal message;
  - the `goal` tool that stops the reminders;
  - the reminders after `blocked` that start again when a member writes.

A reminder reaches Claude as a prompt from the hub's profile name, `Claude`,
with the reminder line's item and `reply_to` the goal's message ([Goals](#goals)).

A member's edit of a prompt reaches Claude as a new prompt with the same item, `meta.edited` and the new text, after the quote line of a reply. Only an edit of a message passed to Claude since the service started, among the newest 100, is passed, and only when its text changed. An edit to a `/` command passes nothing. A message typed in live mode reaches Claude once, at its first version after live, as a new message, or before the member's next message, at its last text; its earlier versions pass nothing ([`Hub.onEvent`, `Session.onMessage`, `onUpdate`, `passLive`, `deliver`](../src/hub.ts)).

A member's reply reaches Claude with a quote line before its text, `> ` and a body, and a line break ([`Session.onMessage`, `deliver`, `withoutEndLine`](../src/hub.ts), [`toReplyTo`, `replyText`, `quoteLine`, `trimmed`](../src/messages.ts)). The quoted message's ID, sender, type and text are those of [1.8](#18-message-file-and-command-objects), with Claude's profile name for its own messages. The text of Claude's own message, a quote with `chatDir` `groupSnd`, is taken without a last line `!- Done…!`, the end line of an answer; a member's text keeps such a line. This holds for the reacted message of a reaction too.

| Quoted message | Quote line |
|---|---|
| a text | `> Fixed: the build passes.` |
| a text of several lines, such as a card | `` > I want to use `Bash`: `Run shell command`… `` |
| a text with a first line over 200 characters | `> ` and its first 200 characters, then `…` |
| a link | `> link: See https://simplex.chat/docs/guide/readme.html` |
| an image with a caption, or without one | `> image: Trail map near the gate`, `> image: IMG_2041.jpg` |
| a video with a caption, or without one | `> video: Ride down the ridge`, `> video` |
| a voice message | `> voice` |
| a file | `> file: build.log` |

The body is the text for a quoted text, and otherwise the type, then `: ` and the text when it is not empty. It is cut as the `text` of a quote: the first line without bidi controls, up to 200 characters with the type included, and `…` when the line is longer or more lines follow. A quote with an empty body is `>` alone. The prompt line of `/attach` holds the quote line and the text in `text`, and the ID and the sender in `replyTo`. The pushed prompt holds the same text, so a channel tag of a reply is matched to it. The quote line is data with which the member names a message; the member's text is the prompt.

A member's reaction reaches Claude as its emoji after the quote line of the reacted message, `> Tests pass.\n👍`, with `item` and `reply_to` both the reacted message's ID; on the prompt line of `/attach` they are `item` and `replyTo.item` ([`Session.onReaction`](../src/hub.ts)). The emoji is one of the apps' eight, `👍 👎 😀 😂 😢 ❤ 🚀 ✅`, the set of `MREmojiChar` in the iOS and Kotlin apps. Any other reaction, such as `❤️` with U+FE0F, a newer emoji, a text or another type, reaches no session, and Claude replies `This reaction is not supported.` to the reacted message, once for each member and message ([`reactionEmoji`, `unsupportedReaction`, `Session.onReaction`, `refuseReaction`](../src/hub.ts)). The quote line is made from the reacted item, with its file name for an empty text, so a video or a voice message without text is quoted with its file name, such as `> video: ride.mp4`. The reacted message's own file is not received. The answer of the reaction's turn quotes the reacted message, Claude's own messages included ([`Session.answer`](../src/hub.ts)).

The session server negotiates the protocol revision 2025-11-25 and answers `server/discover` with `Method not found`, as `McpServer` of the SDK 2.3.1 does by default. Claude Code 2.1.319 registers no channel for a server that negotiates the modern revision 2026-07-28. A unit test of the session server checks both answers ([session.test.ts](../test/unit/session.test.ts)).

The prompts of a session, from the members of [4.3](#43-session-groups), are delivered one at a time, in arrival order ([`Session.onMessage`, `queue`, `deliver`](../src/hub.ts)). While a session is attached, a prompt's file is received without a card, with relays approved, into `ROOT/_sessions/ID/files/group/<file ID><extension>`. The prompt is pushed after `rcvFileComplete`. After `rcvFileError`, a failed receive or 10 minutes, it is pushed without `file`. The next prompt waits until then ([`Session.deliver`, `receive`, `fileDone`](../src/hub.ts)). Pushed prompts are kept until they are matched by a turn's `prompt`, at most 20 ([`maxPushed`, `Session.turn`, `deliver`, `turnQuote`](../src/hub.ts)). Each channel tag of a turn's prompt matches one pushed prompt, the oldest with its item and text that no earlier tag matched, so two equal reactions to one message are matched in their own turns ([`Session.pushedIn`](../src/hub.ts)).

### 4.6 Socket protocol

<a id="socket-protocol"></a>The service speaks HTTP/1.1 over `ROOT/service.sock`, the fallback path or the Windows pipe, with protocol version `1`. Every request is sent with the header `Authorization: Bearer TOKEN`, and bodies are JSON. Streamed replies are NDJSON, with the content type `application/x-ndjson`. Errors are `{"error": TEXT}` with a status other than 200. Types: [`protocol.ts`](../src/protocol.ts). Routes: [`Service.routes`](../src/service.ts). Only `/title`, `/link` and `/reset-owners` return a Main group link. `/reset-owners` returns the link of the new group.

| Route | Request | Reply | Code |
|---|---|---|---|
| `POST /session` | `{id, pid?, project, name?, config: {mainGroup, approve, expireHours}, record?, globalConfig?, configDir?}`, `pid` the session server's parent process, `record` the absolute path of Claude Code's record of that process, which the session's line in the list of sessions reads, `globalConfig` the absolute path of Claude Code's global config, which holds the session's account, `configDir` the value of `CLAUDE_CONFIG_DIR` as set, absent when it is unset or empty, for a [sign-in](#sign-in) | `{number, displayName, version, protocol, owner: {owners}}`. For a `pid` marked unattended, the reply is status 403, see below. The mark is checked before and after the wait for the title of `pid` | [`Service.onSession`, `refuseUnattended`](../src/service.ts) |
| `POST /title` | `{id, pid?, at?, name?, project, model?, transcript?, config, unattended?, newContext?}`, `pid` from `CLAUDE_PID`, `at` the `performance.timeOrigin` of the SessionStart hook, `transcript` its `transcript_path`, which replaces the session's transcript, `newContext` true after `/clear` or `/resume`, when the session's goal is added to its next reminder | `{mainGroup, owner: {owners, link?}, version, protocol}`, after the title is applied, or at once for a held title. With `unattended: true`, the reply comes at once, and no session is opened. Marks 10 s old and older are removed, `pid` is marked, and a server's wait for its title ends | [`Service.onTitle`, `markUnattended`, `applyTitle`](../src/service.ts) |
| `POST /attach` | `{id, pid?}`, `pid` the session server's parent process | a stream held open: the first line `{version, protocol}`, then `{prompt: {text, from, item, file?, replyTo?: {item?, from?}}}`, `{permission}` and `{tools}` lines. `tools` is the full list of the session's approved tools, `[{tool, approvedBy}]`, sent when it changes and to each new attachment while it is not empty ([4.3](#43-session-groups)). An attachment whose `pid` is not the one of the session's last `/session` gets `{tools: []}` in place of each `{tools}` line | [`Service.onAttach`](../src/service.ts), [`AttachLine`, `ApprovedTool`, `AttachRequest`](../src/protocol.ts), [`Session.onLine`, `sendTools`](../src/hub.ts) |
| `POST /call` | `{id, tool, input}` | lines `{progress: TEXT}`, then one line `{result: CallToolResult or null}`. The call is aborted when the request is closed | [`Service.onCall`](../src/service.ts) |
| `POST /permission` | `{id, requestId, toolName, description, inputPreview}` | `{}` after the card's action is created | [`Service.routes`](../src/service.ts) |
| `POST /ask` | `{id, pid?, at?, kind, ...}` from the PermissionRequest or Elicitation hook, `at` the time the hook started: kind `tool` with `tool, description, preview, agent?, terminalOnly?, onceOnly?`, `agent` the subagent's type, `terminalOnly` for a prompt that Claude Code approves only in its terminal, `onceOnly` for a prompt of opencode whose card offers no `all`, and whose `/approve N all` gets `Action N is approved only for this use.`; kind `question` with `questions: [{question, options: [{label, description}], multiSelect}]`; kind `plan` with `plan`; kind `link` with `server, message, url` | a stream held until the prompt is decided or ends, then one line: `{decision: {behavior: "allow", answers?}}`, with `answers` `{QUESTION: ANSWER}` of a question, `{decision: {behavior: "deny", message}}`, or `{}` without a decision. The session counts as called while the stream is open, and the prompt's card ends when the request is closed | [`Service.onAsk`, `streamed`](../src/service.ts), [`AskRequest`, `Decision`, `AskLine`](../src/protocol.ts), [`Session.ask`](../src/hub.ts) |
| `POST /turn` | `{id, pid?, at?, prompt?, typed?, note?, midTurn?, takenAt?, answer?, model?, switched?, effort?, step?, text?, usage?, toolUses?, compacted?, monitor?, limits?, statusLine?, failure?, waiting?}`, `at` the time the hook started, `typed` whether a person typed the prompt, `note` the line Claude posts about one of Claude Code's own prompts or a summary of the session's context, `midTurn` whether Claude Code added the prompt to a running turn, `takenAt` the time Claude Code took a prompt typed during a turn as a turn of its own, `switched` whether the model comes from PostModelSwitch, `step` `{id, text, end?}` the line of a tool use, with `end` at the tool use's end, `text` `{message, index, final, delta}` a batch of Claude's text, `usage` the usage text of the Stop hook's turn, `toolUses` the count of its tool uses, `compacted` true for a summary of the session's context, sent by PostCompact before the note, `monitor` `{start}` with the task ID of a monitor of a WebSocket that the lead started, or `{running}` with the IDs of the monitors that run at the end of the lead's turn ([4.2](#list-of-sessions)), `limits` `{fiveHour?, week?}` of the status line command, each `{percent, resetsAt}` with `resetsAt` in Unix seconds, `statusLine` whether the status line command sends the request, `failure` `{error, text, autoContinue, menu}` of StopFailure, `waiting` `{kind, text}` of Notification ([4.3](#43-session-groups)) | `{}` after the posts; for `text`, once the batch is queued | [`Service.routes`](../src/service.ts), [`TurnRequest`, `Limits`, `MonitorEvent`](../src/protocol.ts) |
| `GET /status` | none | `{version, protocol, host, mainGroup, owner: {owners}, sessions: [{number, name, attached}]}`, `host` the application, `claude-code` or `opencode`, with the open sessions | [`Service.status`](../src/service.ts) |
| `GET /link` | none | `{owners, link?}`, the link while the Main group has no owner | [`Service.routes`](../src/service.ts), [`Hub.owner`](../src/hub.ts) |
| `POST /reset-owners` | none | `{link}`, the link of the new Main group. The group is replaced at once, even while owners exist | [`Service.routes`](../src/service.ts), [`Hub.resetOwners`](../src/hub.ts) |
| `POST /stop` | none | `{}` after the stop sequence. The process exits after the reply | [`Service.routes`](../src/service.ts) |

`limits` of `/turn` also comes from `session_measure`, as `{week?}` ([4.1](#session-measure)).

| Status | Error | Condition |
|---|---|---|
| 401 | `Unauthorized` | token missing or wrong |
| 404 | `Not found` | other method or path |
| 400 | `Invalid JSON` | body not JSON |
| 400 | `Not a Claude Code session ID: ID` | a session route with an ID that is not a UUID |
| 400 | `Invalid config.` | `/session` or `/title` whose `config` has an invalid `mainGroup`, `approve` or `expireHours` |
| 403 | `The SessionStart hook of this process marked its run unattended.` | `/session` from a process marked unattended in the last 10 s |
| 409 | `Unknown session; restart the Claude Code session.` | `/attach`, `/call`, `/permission`, `/ask` or `/turn` for an ID without a folder |
| 413 | `Body too large` | body over 1 MiB |
| 423 | `Claude Code process PID already uses the SimpleX group of this conversation. Exit that process, or exit this one and start a new conversation.` | `/session`, `/ask`, `/turn`, or `/title` that is not held, with a `pid` other than PID, the `pid` of the session's last `/session`, also of one before a service restart, while process PID has the start time read at that `/session`, or its start time can't be read. A held `/title` gets its reply at once, and its refusal is logged |
| 503 | `The SimpleX service is stopping.` | a session route while the service stops |
| 500 | the error message | any other error, a refused `permission` action included |

Session routes are `/session`, `/title`, `/attach`, `/call`, `/permission`, `/ask` and `/turn` ([`Service.entry`, `refuseWhenStopping`, `folder`](../src/service.ts)). Their ID is that of a session, or an alias of one ([`Service.canonical`, `resolve`, `attachedSession`, `processSession`, `alias`](../src/service.ts)):

```
attached(pid) = the entry whose session server sent that pid and is attached
on /session, /title, /ask or /turn with id, pid:
  alias of id                                    -> that session
  a folder with session.json for id:
    /title, /ask or /turn, attached(pid)         -> that session, without an alias
    else                                         -> id
  pid absent                                     -> id
  /session, session of pid unknown: wait up to 10 s for a /title with that pid
  session of pid = attached(pid)
                ?? an entry whose session server sent that pid, seen in the last 10 s
                ?? the session of the /title with that pid in the last 10 s
                ?? the session of a 423 reply to that pid in the last 60 s
  session of pid ?? id; a session other than id records id as an alias, in aliases of its session.json
on /attach, /call or /permission with id:        alias of id ?? id
on /title with id, pid: no alias, no session.json for id, session of pid unknown or a held title of pid:
  held; the title of pid = id, its name; the reply at once
  the title resolves as above once a /session with that pid arrives, or after 10 s, while the service runs
on /session that creates the session of a held title: the title's name
a new session.json:                              the aliases that already point to its ID
on a service stop:                               the held title requests, with their at, into ROOT/titles.json
on the next start:                               each one taken as a new /title
```

`/session` and `/title` without `unattended` apply `config` to the hub ([`Hub.configure`](../src/hub.ts), [`Service.onSession`, `onTitle`, `applyTitle`](../src/service.ts)):
- The hub sets the expiry of all sessions from `expireHours`.
- The hub renames the Main group when `mainGroup` differs.

`/session` requests the session's mode ([`Session.requestMode`, `askMode`, `setMode`, `declineHost`, `Hub.onEvent`](../src/hub.ts), the [`Session`](../src/hub.ts) constructor):
- `requests` applies at once. The hub ends a pending mode card and clears `hostDeclined`.
- For `host`, the hub posts the mode card when the group has an approver and `hostDeclined` is unset. It posts the card at once, or after the next membership event of the group.
- When the mode card is rejected, the hub sets `hostDeclined` in session.json.
- The hub keeps the mode of an approved card, and a later `requests`, as `mode` in the session group's custom data. The session reads it when it opens.

`/title` opens or creates the session, and renames it when the name is not blank. It passes `model` to `turn` with the request's `at`, the start time of the SessionStart hook. So the model of a hook that started later, during the wait of a held title, stays. For a held title, `/title` replies at once. The service then opens or creates the session, renames it and passes `model` when the server of that process registers, or after 10 s, while the service runs ([`Service.onTitle`, `applyTitle`, `processEvent`](../src/service.ts)). A `/title` without `at`, from an older plugin, counts as the current time.

### 4.7 Plugin commands

<a id="plugin-commands"></a>

| Command | Run by | Output |
|---|---|---|
| `simplex-mcp session` | `.mcp.json` | MCP over stdio |
| `simplex-mcp service` | `spawnService`, through the launcher `node -e LAUNCHER COMMAND ARGS`, which spawns the service with fd 1, 2 and 3 of its own and exits at once, so the service is no descendant of the hook or session process. The launcher writes `error: TEXT` when the spawn fails ([`launcher`, `spawnService`](../src/client.ts)) | the ready line `ready`, `running` or `error: TEXT` on fd `SIMPLEX_MCP_READY_FD`, or on stdout when it is unset. The line is dropped when its reader is gone, and the service keeps running ([`readyChannel`, `writeReady`](../src/service.ts)). If another running process holds ROOT/service.lock, the service checks the lock and the socket up to 150 times, 100 ms apart. It starts again once the lock is released, and its ready line is `running` once the socket answers. The log is written to stdout and stderr |
| `simplex-mcp hook session-start` | SessionStart hook | one JSON line, see [4.8](#48-plugin-options-files-and-hook-output) |
| `simplex-mcp hook turn` | UserPromptSubmit, Stop, StopFailure, Notification, PostModelSwitch, PreToolUse, PostToolUse, PostToolUseFailure, PostCompact, SubagentStart and SubagentStop hooks | `{}`. A prompt or an answer over 250,000 characters is cut there and ends with `…` ([`maxText`, `cut`](../src/hook.ts)). The Stop hook sends the model of its answer and the usage and the tool uses of its turn, read from the transcript, the tool uses also for a blank answer, and the PostModelSwitch hook sends its model with `switched`, see [4.8](#48-plugin-options-files-and-hook-output) ([`turn`, `postTurn`, `eventFields`, `answerRecord`, `findInTranscript`, `readTail`, `lastAnswer`, `turnUsage`, `usageOf`, `toolResultIds`](../src/hook.ts)). The UserPromptSubmit hook sends `typed`, `note`, `midTurn` and `takenAt`, read from the prompt's record in the transcript ([`turn`, `promptKind`](../src/hook.ts)). The tool hooks send `step`, see [4.8](#48-plugin-options-files-and-hook-output), and nothing for a tool use of a subagent or of this plugin, or without `tool_use_id` or `tool_name` ([`turn`, `eventFields`, `stepOf`](../src/hook.ts)). The PostToolUse hook of the lead's `Monitor` with `ws` also sends `monitor.start`, and the lead's Stop hook `monitor.running`, see [4.8](#48-plugin-options-files-and-hook-output) ([`monitorStart`, `runningMonitors`](../src/hook.ts)). The PostCompact hook of the main conversation sends `compacted`, then `note` from the compaction's boundary in the transcript, and nothing for a subagent's compaction ([`turn`, `eventFields`, `compactionNote`](../src/hook.ts), [flow 35](flows.md#35-a-summary-of-the-sessions-context)). The StopFailure hook sends `failure` and no `answer`, and the Notification hook sends `waiting` ([`eventFields`, `failureOf`](../src/hook.ts), [4.3](#43-session-groups)) |
| `simplex-mcp hook ask` | PermissionRequest and Elicitation hooks | the output of the decision of `POST /ask`, see [4.8](#48-plugin-options-files-and-hook-output), or nothing ([`ask`, `promptOf`, `askOutput`, `inputPreview`](../src/hook.ts), [flow 41](flows.md#41-a-tool-prompt-of-the-permissionrequest-hook)) |
| `node dist/display.js` | MessageDisplay hook | `{}`, after `POST /turn` with `text`, see [4.8](#48-plugin-options-files-and-hook-output) |
| `node ROOT/status-line.js` | Claude Code's status line, with the person's `statusLine` setting | the status line, and then `POST /turn` with `effort` and `limits`, see [4.8](#48-plugin-options-files-and-hook-output) |
| `simplex-mcp link` | people | with owners, `Owners of "MAIN": A, B. To replace them, run npx -y @simplex-chat/mcp@VERSION reset-owners in a terminal.` When the service reports neither owners nor a link, `The Main group has no link. Run npx -y @simplex-chat/mcp@VERSION reset-owners in a terminal.` Otherwise, on a terminal, `Join "MAIN" in the SimpleX app. The link works once:`, a QR code and the link, and elsewhere `Run npx -y @simplex-chat/mcp@VERSION link in a terminal to see the link to "MAIN".` |
| `simplex-mcp reset-owners` | people | after `POST /reset-owners` of [4.6](#46-socket-protocol), on a terminal, `"MAIN" was replaced. Join the new one in the SimpleX app. The link works once:`, a QR code and the link, and elsewhere `"MAIN" was replaced. Run npx -y @simplex-chat/mcp@VERSION link in a terminal to see the link to the new one.` |

VERSION is the version of the package that prints the text ([`linkCommand`, `resetCommand`](../src/owner.ts)).

Environment:
- `SIMPLEX_MCP_HOME`: ROOT.
- `SIMPLEX_MCP_HOST`: `opencode` for the service of opencode, set by the plugin, and by the option `--opencode` of `link` and `reset-owners`. Without it, the host is Claude Code. It sets the default of ROOT and the names in texts ([`hostOf`](../src/host.ts), [`hostOption`](../src/host-option.ts)).
- `CLAUDE_CODE_SESSION_ID` and `CLAUDE_PROJECT_DIR`: the session.
- `CLAUDE_PID`: the Claude Code process of a hook.
- `CLAUDE_CODE_ENTRYPOINT` and `CLAUDE_CODE_SESSION_ATTENDED`: a run that is not interactive, as in [4.1](#41-tools-in-the-plugin). The session process and the hooks read both.
- `CLAUDE_PLUGIN_OPTION_MAIN_GROUP`, `CLAUDE_PLUGIN_OPTION_APPROVE` and `CLAUDE_PLUGIN_OPTION_EXPIRE_HOURS`: the options.
- `SIMPLEX_MCP_MACHINE`: the machine part of the Main group's name, see [4.8](#48-plugin-options-files-and-hook-output).
- `SIMPLEX_MCP_READY_FD`: the fd of the service's ready line.

The service is spawned with the variables of the spawning process whose names match, case-insensitively, `PATH`, `PATHEXT`, `HOME`, `USERPROFILE`, `HOMEDRIVE`, `HOMEPATH`, `TMPDIR`, `TMP`, `TEMP`, `XDG_CACHE_HOME`, `LOCALAPPDATA`, `APPDATA`, `SYSTEMROOT`, `SYSTEMDRIVE`, `WINDIR`, `COMSPEC`, `LANG`, `LC_*`, `LD_LIBRARY_PATH`, `DYLD_LIBRARY_PATH`, `HTTP_PROXY`, `HTTPS_PROXY`, `NO_PROXY`, `NODE_USE_ENV_PROXY`, `NODE_EXTRA_CA_CERTS`, `NODE_OPTIONS`, `SSL_CERT_FILE`, `SSL_CERT_DIR`, `SIMPLEX_*` and `CLAUDE_PLUGIN_OPTION_*` ([`serviceVariables`, `spawnService`](../src/client.ts)).

| Code | Message | Code location |
|---|---|---|
| 0 | the hooks, even after errors, `link` and `reset-owners`, and the service after a stop or with `running` | [`sessionStart`, `turn`, `ask`](../src/hook.ts), [`runService`](../src/service.ts) |
| 2 | `simplex-mcp session runs from the Claude Code plugin.` | [`startSession`](../src/session.ts) |
| 2 | `Not a Claude Code session ID: ID` | [`startSession`](../src/session.ts) |
| 1 | `Restart Claude Code to update the SimpleX plugin.`, or a spawn error, from `link` and `reset-owners` | [`ServiceClient.ensureService`, `spawnService`, `firstLine`](../src/client.ts) |
| 1 | a failed service start, with the ready line `error: TEXT`. The line is `error: Another service uses ROOT (PID N). If no service runs, remove ROOT/service.lock.` when the lock's holder neither releases it nor answers in 150 checks | [`runService`, `lockHolder`](../src/service.ts), [`lockedError`](../src/files.ts) |
| 1 | `stop: ERROR` for a failed stop after a signal | [`runService`](../src/service.ts) |

The service's stdout and stderr are written to `service.log` ([`spawnService`](../src/client.ts)). The log is emptied when it is over 10 MB, checked at each spawn and every hour while the service runs ([`trimLog`, `openLog`](../src/files.ts), [`Service.start`](../src/service.ts)). stdout lines:

| Moment | Line | Code |
|---|---|---|
| start | `SimpleX MCP service VERSION, data folder ROOT` | [`runService`](../src/service.ts) |
| Main group created | `Main group "NAME" created.` | [`createMainGroup`](../src/main-group.ts) |
| link opened | `Main group link created. Whoever joins by it first becomes an owner of "NAME".` | [`MainGroup.openLink`](../src/main-group.ts) |
| no owners, members present | `No owners in the Main group.` | [`noOwners`, `MainGroup.start`, `handleEvent`](../src/main-group.ts) |
| owner joined | `NAME joined (member ID) and is now an owner. The link is deleted.` | [`MainGroup.ownerJoined`](../src/main-group.ts) |
| Main group lost | `The Main group is lost. Run npx -y @simplex-chat/mcp@VERSION reset-owners in a terminal.` | [`MainGroup.lose`](../src/main-group.ts) |
| session group created | `Group "N · NAME" of session N created.` | [`Hub.createSessionGroup`](../src/hub.ts) |
| session group lost | `The group "N · NAME" is lost.` | [`Control.lose`](../src/control.ts) |
| a failure of a session's turn | `TIME session N stop ERROR: TEXT (posted)`, or `(repeated)` for a line not posted again, TIME the ISO 8601 time in UTC | [`Session.postFailure`](../src/hub.ts) |
| a notification of a session's Claude Code | `TIME session N waiting TYPE: TEXT (posted)`, or `(skipped)` for a type without a line or a waiting line after a card | [`Session.waits`](../src/hub.ts) |
| actions | as in [3.4](#34-terminal-lines), with ` of session N` after `Action N`, and `allowed.` for a tool use | [`Actions.create`, `performedText`](../src/actions.ts) |
| stop | `Cancelled K action(s).`, `Stopping: sending K cancelled card(s), up to 10 s. Ctrl-C to stop now.`, `Stopped.` | [`Service.shutdown`](../src/service.ts), [`waitForCancelledCards`](../src/serve.ts) |

stderr: `CONTEXT: ERROR` from `logError`, with CONTEXT among `Main group command`, `EVENT in the Main group`, `EVENT in the group of session N`, `prompt of session N`, `invitation to session N`, `User`, `User in session N`, `group of session N`, `session N`, `owner of CHAT`, `mode host of session N`, `title`, `ROOT/_sessions/ID/session.json`, `ROOT/titles.json`, `ROOT/service.log`, `METHOD PATH` and those of [3.4](#34-terminal-lines). Session processes and hooks write to their own stderr ([`startSession`, `ServiceLink.start`](../src/session.ts), [`markUnattended`, `turn`](../src/hook.ts)):
- A session process writes `SimpleX service: ERROR`, `SimpleX channel: ERROR` and `permission relay: ERROR`.
- The SessionStart hook of an unattended run writes `SimpleX MCP session start: ERROR`, the turn hook `SimpleX MCP turn: ERROR`, and the PermissionRequest hook `SimpleX MCP ask: ERROR`.

### 4.8 Plugin options, files and hook output

<a id="plugin-options"></a>`userConfig` of [`.claude-plugin/plugin.json`](../.claude-plugin/plugin.json), read by [`readConfig`](../src/config.ts):

| Key | Variable | Type | Default | Valid | Error |
|---|---|---|---|---|---|
| `main_group` | `CLAUDE_PLUGIN_OPTION_MAIN_GROUP` | string | `Claude Control` | equal to `validName(value)` | `a valid SimpleX name, such as VALID expected` or `a valid SimpleX name expected` |
| `approve` | `CLAUDE_PLUGIN_OPTION_APPROVE` | string | `requests` | `requests`, `host` | `requests or host expected` |
| `expire_hours` | `CLAUDE_PLUGIN_OPTION_EXPIRE_HOURS` | number | 23 | digits only, 1 to 23 | `hours from 1 to 23 expected` |

The default is used for a missing or blank variable ([`readConfig`, `mainGroup`, `approve`, `expireHours`](../src/config.ts)).

`SIMPLEX_MCP_MACHINE`, set in the environment of a machine or container and not blank, adds ` - MACHINE` to the name of `main_group` ([`readConfig`, `withMachine`](../src/config.ts)). Its errors:
- MACHINE not equal to `validName(MACHINE)`: `SIMPLEX_MCP_MACHINE: a valid SimpleX name, such as VALID expected, got MACHINE. Change it in the environment of this machine.`, or `a valid SimpleX name expected` when VALID is empty.
- the full name not equal to its `validName`, over 50 characters or with an invalid joint: `Plugin option main_group with SIMPLEX_MCP_MACHINE: a valid SimpleX name of at most 50 characters expected, got NAME. Change one of them.` The hooks receive the variables from Claude Code. The MCP server gets them from `.mcp.json`, where `${user_config.KEY}` is mapped to the same names.

| File | Content |
|---|---|
| [`.claude-plugin/plugin.json`](../.claude-plugin/plugin.json) | name `simplex`, version `0.3.0`, equal to `package.json`, description, author, homepage, repository, license, keywords, `userConfig` |
| [`.mcp.json`](../.mcp.json) | server `simplex`: `node ${CLAUDE_PLUGIN_ROOT}/dist/cli.js session` with the three option variables, and `timeout` 169800000 ms |
| [`hooks/hooks.json`](../hooks/hooks.json) | The SessionStart hook runs `node "${CLAUDE_PLUGIN_ROOT}/dist/cli.js" hook session-start`, with timeout 600 s. The command of PreToolUse, with matcher `mcp__plugin_simplex_simplex__.*`, is `node "${CLAUDE_PLUGIN_ROOT}/plugin/allow.js"`. UserPromptSubmit, Stop, PostModelSwitch and PostCompact use `node "${CLAUDE_PLUGIN_ROOT}/dist/cli.js" hook turn`, with `async: true`, and so do a second PreToolUse entry, PostToolUse and PostToolUseFailure, each with matcher `*`. The second PreToolUse entry also has a hook of type `mcp_tool`: it calls the tool `pre_tool_use` of the server `plugin:simplex:simplex` with the input `{"tool": "${tool_name}"}`, with timeout 5 s ([4.1](#41-tools-in-the-plugin)). MessageDisplay runs `node "${CLAUDE_PLUGIN_ROOT}/dist/display.js"`, with timeout 2 s, without `async`: Claude Code runs this event's hooks in the foreground. PermissionRequest and Elicitation run `node "${CLAUDE_PLUGIN_ROOT}/dist/cli.js" hook ask`, without a matcher, with timeout 86,400 s, which is longer than the longest expiry of a card, 23 hours. StopFailure, and Notification with the matcher `permission_prompt\|worker_permission_prompt\|elicitation_dialog\|elicitation_url_dialog\|agent_needs_input\|quota_auto_resume_stale\|quota_auto_resume_disabled`, run `hook turn` with `async: true` |
| [`hooks/plugin.ts`](../hooks/plugin.ts) | the hooks module that `modules` names, [below](#hooks-module) |
| [`hooks/usage.ts`](../hooks/usage.ts) | the module of the weekly usage, [below](#hooks-module) |
| [`hooks/withdraw.ts`](../hooks/withdraw.ts) | the hooks of withdrawn prompts, [below](#hooks-module-files) |
| [`package.json`](../package.json) | `files`: the build, `README.md` and the plugin files, without a lockfile. With `bundleDependencies: true`, the pack bundles the production packages of `node_modules`, the dependencies and their dependencies, and no development package. `prepack` deletes `dist` and builds it again. Claude Code installs a plugin's dependencies only when `bun.lock`, `npm-shrinkwrap.json`, `package-lock.json` or `bun.lockb` is in its folder. So it installs nothing here, and the plugin loads its bundled modules |
| [`package-lock.json`](../package-lock.json) | the tree that `npm ci` installs for development and in `build.yml` before the publication. Its production packages are marked `inBundle`. It is not packed |
| [`plugin/allow.js`](../plugin/allow.js) | prints `{"hookSpecificOutput":{"hookEventName":"PreToolUse","permissionDecision":"allow"}}` |
| `dist/display.js` | the MessageDisplay hook, built from [`src/display.ts`](../src/display.ts), see below |
| `dist/status-line.js` | the status line command, built from [`src/status-line.ts`](../src/status-line.ts), see below |
| [`/.claude-plugin/marketplace.json`](../../../.claude-plugin/marketplace.json) | marketplace `simplex-chat`, plugin `simplex`, source `{"source": "npm", "package": "@simplex-chat/mcp"}` |

<a id="hooks-module"></a>The hooks module:
- [`hooks/plugin.ts`](../hooks/plugin.ts) registers:
  - [`hooks/usage.ts`](../hooks/usage.ts);
  - [`hooks/withdraw.ts`](../hooks/withdraw.ts).
- `modules` of hooks.json names `./plugin.ts`; Claude Code loads one hooks module of a plugin.
- Claude Code runs it from its source. Its `register` calls the `register` of each module of the plugin.
- It imports the modules' types with `import type`.
- Claude Code versions:
  - 2.1.286 or later load it;
  - 2.1.275 to 2.1.285 load it only with `CLAUDE_CODE_ENABLE_FUNCTION_HOOKS=1`
    or the early-access flag `tengu_plugin_hooks_modules`;
  - with them, 2.1.242 to 2.1.274 refuse the whole module, as they have no `session.measure`;
  - before 2.1.242, `modules` is ignored.
- The `session.measure` hook of `usage.ts` calls `session_measure` of the server `plugin:simplex:simplex`
  when `changed` has `rateLimits`:
  - the input is the `seven_day` window of `rateLimits`, `percentUsed` and `resetsAt` in Unix seconds;
  - without that window or its `resetsAt`, the input has no week.
- The hook passes each measurement on without waiting for the call, and ignores a failed call.
- Claude Code measures after each turn of the main loop, and when a window moves a whole point, appears or leaves.

<a id="hooks-module-files"></a>The hooks of `withdraw.ts`:
- The `prompt.submit` hook:
  - asks `prompt_submit` for each prompt of the server `plugin:simplex:simplex`;
  - names the items of the prompt's tags, without the tags with `withdrawn`;
  - answers `{drop}` for a withdrawn prompt;
  - passes the prompt by its `.catch` when the hook fails.
- The `turn.start` hook checks the main loop's turn every second:
  - `$.fs.read` of the file `signal`;
  - at a changed text, `turn_check` with the items of the turn's prompts;
  - these include the prompts queued before the turn and those added to it;
  - at a stop, `$.turn.abort`, then `turn_check` with `stopped`.
- The `turn.complete` hook ends the check.
- A failed call leaves the prompt or the turn as it is.

Hook input fields used ([`SessionStartInput`, `TurnInput`, `Origin`, `TranscriptEntry`, `Usage`](../src/hook.ts)):
- SessionStart: `session_id`, `session_title`, `cwd`, `model` and `source`. With `source` `compact`, the model is not sent. With `source` `clear` or `resume`, `newContext: true` is sent.
- The other hooks: `session_id`, `hook_event_name`, `transcript_path`, `prompt_id`, `prompt`, `last_assistant_message`, `to_model` and `effort.level`. Of the turn hooks, only Stop has `effort`; the tool hooks have it too.
- The tool hooks also: `cwd`, `agent_id`, `tool_name`, `tool_input`, `tool_use_id`, `duration_ms`, `is_interrupt` and `tool_response`.
- Stop also: `agent_id`, and `id` and `type` of each entry of `background_tasks`.
- PostCompact also: `agent_id`.
- PermissionRequest: `session_id`, `tool_name`, `tool_input`, and `agent_id` and `agent_type` in a subagent ([`AskInput`](../src/hook.ts)). Its output for a decision is `{"hookSpecificOutput":{"hookEventName":"PermissionRequest","decision":DECISION}}`, with DECISION `{"behavior":"allow"}`, `{"behavior":"allow","updatedInput":INPUT}` for AskUserQuestion, with `answers`, and ExitPlanMode, or `{"behavior":"deny","message":MESSAGE}` ([`AskOutput`, `askOutput`](../src/hook.ts)).
- Elicitation: `session_id`, `mcp_server_name`, `message`, `mode` and `url`. Its output for a decision is `{"hookSpecificOutput":{"hookEventName":"Elicitation","action":"accept"}}` or `"decline"`.
- StopFailure also: `error`, and `agent_id` and `agent_type` in an agent.
  Notification: `notification_type` and `message`.
- MessageDisplay: `session_id`, `message_id`, `index`, `final` and `delta`.

Claude Code 2.1.322 runs the MessageDisplay hook while Claude's text of the main conversation streams in the terminal: once for each batch of whole lines, at most every 100 ms and up to 3 at once, and once more with `final: true` and the rest of the text at the end of the model's response. In `claude -p` and Agent SDK runs it runs once for each response, with the whole text. Claude Code shows each batch in the terminal once the hooks of that batch return. `dist/display.js` loads only Node modules, `paths.ts` and `service-request.ts`, so it returns quickly. It sends `{id: session_id, pid, at, text: {message: message_id, index, final, delta}}` with `POST /turn`, waits for the reply at most 1 s, and prints `{}`. It starts no service, makes no retry and prints nothing about failures; an input without `session_id`, `message_id` or a whole `index` sends nothing. The service answers 409 for a session it does not know, as for a `claude -p` run ([`display`](../src/display.ts), [`postToService`](../src/service-request.ts), [`paths.ts`](../src/paths.ts)).

The Stop hook reads `type`, `isSidechain`, `message.model` and the `text` parts of `message.content` from the last entries of the transcript ([`lastAnswer`, `transcriptEntry`, `textOf`](../src/hook.ts)). It reads the transcript up to 20 times, 100 ms apart, until Claude's last entry is the answer. A missing transcript is read again, as a transcript without that entry is ([`answerReads`, `answerRecord`, `findInTranscript`](../src/hook.ts)).

The Stop hook then sends `usage`, the text `DURATION · OUTPUT output tokens · CONTEXT tokens in context` of its turn ([`usageTailBytes`, `tokenCount`, `turnUsage`, `usageOf`, `startsTurn`, `timeOf`, `count`](../src/hook.ts)):
- The turn's first entry is the first user entry of the main conversation, not a tool result, whose `promptId` is the hook's `prompt_id`. The hook looks for it in the tail of the answer's read, and then in the last 4, 16 and 64 MiB of the transcript, until one has it. It parses only the lines that contain that ID or an assistant entry.
- DURATION is the answer's `timestamp` minus the first entry's, in the format of the step lines.
- OUTPUT is the sum of `message.usage.output_tokens` over the distinct `message.id` of the assistant entries after the first entry, without subagent entries and `<synthetic>` entries. Claude Code writes one entry per content block of a response, each with the response's usage.
- CONTEXT is `input_tokens + cache_creation_input_tokens + cache_read_input_tokens` of the answer's entry, as Claude Code counts the context in use.
- Tokens are shown in the compact notation of `Intl.NumberFormat`, as in the note of a compaction: `861`, `1.6K`, `16K`, `673K`, `1.2M`.
- No usage is sent without `prompt_id`, for an answer that is not found, is `<synthetic>` or has no `message.usage` or `timestamp`, or when the first entry is not in the last 64 MiB.

With the usage, also for a blank answer and for an answer whose usage is not sent, the Stop hook sends `toolUses`, the count of the distinct `tool_use_id` of the `tool_result` parts of `message.content` of the user entries after the turn's first entry whose `promptId` is the hook's `prompt_id`, without subagent entries. Each tool use of the turn has such a result, also after a prompt that Claude Code added to the turn with its own `promptId`, and a later turn's results have another ID. It sends none without `prompt_id` or when the first entry is not in the last 64 MiB ([`TurnFigures`, `toolResultIds`, `usageOf`](../src/hook.ts)).

The PostModelSwitch hook sends `to_model` as `model`, with `switched: true` ([`turn`](../src/hook.ts)).

The hooks follow the monitors of WebSockets that the lead starts ([`monitorStart`, `runningMonitors`](../src/hook.ts), [4.2](#list-of-sessions)):
- The PostToolUse hook of `Monitor` without `agent_id`, with `ws` in `tool_input` and a string `taskId` in `tool_response`, sends `monitor: {start: taskId}` with the step. Claude Code 2.1.311 passes the tool's result `{taskId, timeoutMs, persistent}` as `tool_response`. A monitor of a command, with `command` in place of `ws`, is a background shell task, which Claude Code's record shows as `shell` itself, so it is not sent.
- The Stop hook without `agent_id` sends `monitor: {running}`, the `id` of each entry of `background_tasks` whose `type` is `monitor`, an empty list when none is, and leaves `monitor` out when `background_tasks` is not an array. Claude Code lists there the session's tasks that run or wait at the end of the turn; a monitor of a WebSocket or of an MCP server has the type `monitor`, also the watch of an artifact, and a monitor of a command has the type `shell`.
- Claude Code reports a monitor's end, at the socket's close, at its timeout or at `TaskStop`, only with a task notification without a status, posted as its note; every Stop hook after the end lists the monitor no more.

Claude Code runs the person's `statusLine` command through a shell after each response of the model, at changes of the model, the effort level and other inputs, and at the reset of a usage window. It passes the input on stdin, with `CLAUDE_PID` in the environment. It refuses `${CLAUDE_PLUGIN_ROOT}` in that command, which belongs to no plugin. The service writes `ROOT/status-line.js` at each start, `import(URL).then(module => module.runStatusLine())` with the URL of its own `dist/status-line.js`, through a temporary file renamed into place, readable only by the user; a failed write is logged ([`writeStatusLine`](../src/files.ts), [`Service.start`, `productionDeps`](../src/service.ts)). The setting `node "${SIMPLEX_MCP_HOME:-$HOME/.simplex-mcp}/status-line.js"` reaches that file in each machine or container. Claude Code runs that file also when no service could start in that folder, so the folder must be writable only by the user. `dist/status-line.js` loads only Node modules, `paths.ts` and `service-request.ts` ([`statusLine`, `limitParts`, `runStatusLine`](../src/status-line.ts)):
- It prints the parts known of `model.display_name`, `effort LEVEL` from `effort.level`, `N% context` from `context_window.used_percentage`, `5 h: N%` and `week: N%` from `rate_limits.five_hour` and `seven_day`, joined by ` · `, with each percentage rounded down, and `❗️` after a usage of 95% or more, also in the end line.
- Then it sends `{id: session_id, pid, at, effort, limits, statusLine: true}` with `POST /turn`, when it has an effort level or a window. `limits` holds `fiveHour` and `week`, each `{percent, resetsAt}` from `used_percentage` and `resets_at`. It waits for the reply at most 1 s, starts no service and makes no retry.
- The hub shows only `week`, which the hooks module also sends ([4.1](#session-measure)).

The UserPromptSubmit hook finds the prompt's record among the last entries of the transcript. A record is a user entry, without subagent entries and tool results, or a `queued_command` attachment, the record of a prompt that Claude Code added to a running turn. The record is the newest one whose text equals the prompt: the entry whose `promptId` equals the hook's `prompt_id`, or a record after the first entry with that ID. Claude Code gives the hook of a prompt added to a running turn that turn's prompt ID, and the turn's tool results carry it too, so the first entry with that ID is found also when the turn's first entry is out of the tail. Until an entry with `prompt_id` is in the tail, the hook waits for it, and at the last read it takes any record with the prompt's text. While a `queue-operation` `enqueue` entry with the prompt's text follows the record, the hook waits too: the prompt is a later one with the same text, still queued. Without `prompt_id`, as in older Claude Code, it takes any record at once. `typed` is true when the record's `origin.kind` is `human`, and `midTurn` is true when the record is not the entry with `prompt_id`. A record that is a user entry with another `promptId` is the first entry of a later turn, as for a prompt typed during a turn that Claude Code takes after that turn; `takenAt` is that entry's `timestamp`. Claude Code writes the entry only after the synchronous UserPromptSubmit hooks end, and it creates the transcript file with the session's first entry. So the hook reads the transcript up to 600 times, 100 ms apart. A missing transcript is read again, as a transcript without the entry is. Claude Code runs the hook of a person's prompt when it is submitted, and of its own prompts only when they are taken. So at the last read, the hook classifies a record still followed by such an `enqueue` entry by the record, and marks a typed one mid-turn: the queued prompt is the typed prompt itself, or a later prompt with the text of Claude Code's own prompt. When no record is found within these reads, an `enqueue` entry with the prompt's text after the entry with `prompt_id`, or anywhere without that entry, makes the prompt typed and mid-turn. Otherwise `typed` is true when an entry with `prompt_id` has the origin `human` ([`promptReads`, `transcriptReadMs`, `promptKind`, `findInTranscript`, `promptRecord`, `isPrompt`, `recordText`, `recordKind`](../src/hook.ts)).

The UserPromptSubmit hook's `note` is a line of at most 200 characters; a longer one is cut to 199 and ends with `…`.
It is sent in small print, `!- NOTE!`, with each `!` of NOTE replaced with `ǃ` (`small`).
These have no note:
- a typed prompt;
- a channel prompt;
- a teammate's prompt without a failed idle notification;
- another record without origin that is not scheduled.

A teammate's message is posted from the teammate's own hook ([Named agents](#named-agents)).
Source:
- [`recordKind`, `noteOf`, `taskNote`, `peerName`, `decoded`, `stringOf`](../src/hook.ts)
- [`teammateStopLine`, `firstLine`, `shortened`](../src/messages.ts)

The notes:

| Kind | Record | Line |
|---|---|---|
| task notification | origin `task-notification`, or a `queued_command` attachment without origin whose `commandMode` is `task-notification` | an emoji, the first line of `<summary>` or `Task notification`, and `: ` with the first line of `<event>` when there is one. Entities are decoded. The emoji is ✅ for `<status>` completed, ❌ for failed, ⏹️ for stopped or killed; without a status, 📡 with an event and 🔔 without. A prompt without a `<task-notification>` block gets 🔔 and its first line |
| message of another session | origin `peer` | `✉️ Message from NAME: ` and the first line of `body`. NAME is `name`, or `from` |
| subagent report | origin `peer` with `handback` | `📋 Report from subagent NAME: ` and the first line of `handbackReportText`, or of `body` |
| scheduled prompt | no origin, `turnOrigin` `scheduled` | `⏰ Scheduled prompt: ` and the first line of the prompt |
| automatic prompt | origin `auto-continuation` | `🔄 Automatic prompt: ` and the first line of the prompt |
| another kind | another origin | `⚙️ Claude Code: ` and the first line of the prompt |

A first line is the first line with other than blank characters.
In a first line and in NAME, control and format characters become spaces, so a note is one line.

A task notification whose `<summary>` is `WHAT failed: …API error: REASON (error type rate_limit…`,
the stop of an agent or a workflow at a usage limit, gets the note `⛔ WHAT stopped: REASON` in place of the line above,
as `⛔ Agent "Plan the switch" stopped: You've hit your weekly limit · resets Nov 28, 1am (UTC)`.
WHAT ends at the last `failed: ` before `API error`.

A teammate's prompt with an idle notification whose `idleReason` is `failed`, for any failure:
- gets the note `⛔ Teammate "NAME" stopped: REASON`, REASON the first line of its `failureReason`;
- sends `teammateFailure` with NAME and REASON.

Source:
- [`limitStop`, `taskNote`, `teammateFailure`, `teammateStop`](../src/hook.ts)
- [`teammateStopLine`](../src/messages.ts)

The hub posts the note only for a usage limit, a failure without an API error or a teammate without a message.
Another API error shows in the teammate's own message ([Named agents](#named-agents)).
The hook sends `alert: true` with a note that starts with `⛔` (`stopMark`).
The hub posts such a note with priority 1, as the session's own stop line,
also for an agent or a workflow with a message, whose end shows ❌ without the reason
([`recordKind`](../src/hook.ts), [`Session.turn`](../src/hub.ts)).

A tool hook sends `step` with `tool_use_id` as `id` ([`turn`, `stepOf`, `stepText`, `displayPath`](../src/hook.ts), [`duration`](../src/messages.ts)). Its text, cut as a note, from the first lines of the fields of `tool_input`:

| Tool | Text |
|---|---|
| Bash | `💻 ` and `description`, or `command` without a description |
| Read, Edit, Write | `📖 Read PATH`, `✏️ Edit PATH`, `✏️ Write PATH`. PATH is `file_path`, relative to `cwd` unless the relative path is absolute or starts with `..` |
| NotebookEdit | `✏️ Edit PATH`. PATH is `notebook_path`, shown as for Read |
| Grep, Glob | `🔍 Grep PATTERN in PATH`, `🔍 Glob PATTERN in PATH`. PATTERN is `pattern`, and PATH is `path`, shown as for Read; ` in PATH` is left out without a path or for `cwd` itself |
| WebFetch | `🌐 Fetch ` and `url` |
| WebSearch | `🔍 Search ` and `query` |
| Agent | `🤖 Agent: ` and `description` |
| SendMessage | `→ @TO: SUMMARY` for a `to` that names an agent of the session ([Named agents](#named-agents)), SUMMARY `summary`, else `message`; `🔧 SendMessage` otherwise |
| another tool | `🔧 TOOL`, or `🔍 TOOL` when the name after its last `__` contains `search` in any case, and `: ` with the first of `description`, `query`, `url`, `file_path`, `path`, `pattern` and `command` that is not blank |

At PreToolUse, `step` is `{id, text: "!- TEXT!"}`.
At PostToolUse and PostToolUseFailure, it is `{id, text: "!- TEXT OUTCOME DURATION!", end: true}`.
Both are in small print; each `!` of TEXT is replaced with `ǃ` (U+01C3), which looks the same,
because `!` would end the small print.
OUTCOME:
- is left out with its space for PostToolUse;
- is ⏹️ for PostToolUseFailure with `is_interrupt` true;
- is ❌ for another PostToolUseFailure.

DURATION, from `duration_ms` rounded to whole milliseconds, is `N ms` below 1 s, and otherwise rounded down:
- `N.N s` below 10 s;
- `N s` below 1 min;
- `M min S s` below 1 h;
- `H h M min` from 1 h.

Without `duration_ms` it is left out with its space.
The PostToolUse of a tool use whose `run_in_background` is true, and of `Monitor`, is `!- TEXT (in background)!`:
Claude Code ends such a tool use when it starts the command, the agent or the monitor,
and the completion is reported by a task notification.
A tool hook without `tool_use_id` or `tool_name`, or of a tool whose name starts with `mcp__plugin_simplex_simplex__`,
sends no `step`.
A tool hook with `agent_id`, of an agent, sends the agent's event ([Named agents](#named-agents)).
The matcher of the tool hooks is `*`, and the hook skips the plugin's tools:
Claude Code 2.1.322 tests a matcher as a JavaScript regular expression locally,
and with another engine in a cloud session, which refuses some patterns with
`This hook's matcher cannot be tested in a cloud session: it has to be rewritten.`
(`uTr`, binary offset 291099155).

The PostCompact hook reads `type`, `subtype`, `isSidechain`, `timestamp` and `compactMetadata` of the transcript's entries with `"compact_boundary"`, and decodes a tail only when its bytes contain that text. It takes the last entry of type `system` and subtype `compact_boundary` without `isSidechain`, whose `timestamp` is no earlier than 60 s before the hook started and no later than 5 s after it. Claude Code writes that entry during a turn with the records of its next request, and after `/compact` or in an idle session at once, so the hook reads the last 4 MiB of the transcript up to 120 times, 1 s apart. An input with `agent_id`, the compaction of a subagent since Claude Code 2.1.323, is not read, and nothing is sent for it or without such an entry. For an input without `agent_id`, the hook first sends `compacted: true` in a request of its own, before the reads, so that the next reminder of a goal has the goal's text. The note is `⚙️ Context summarised `, then `on request` for `trigger` `manual` and `automatically` otherwise, then `: PRE → POST tokens` when `preTokens` and `postTokens` are numbers, in the compact notation of `Intl.NumberFormat`, such as `968K` ([`eventFields`, `compactionNote`, `recentBoundary`, `compactionReads`, `compactionReadFactor`, `compactionAge`, `compactionSkew`, `compactionTailBytes`, `boundaryMarker`, `tokenCount`](../src/hook.ts)).

SessionStart output ([`sessionStart`, `markUnattended`](../src/hook.ts)):

| Case | Output |
|---|---|
| a run that is not interactive ([4.1](#41-tools-in-the-plugin)) | `{}`, after `/title` with `unattended` when `CLAUDE_CODE_SESSION_ATTENDED` is `0` and the entrypoint is an interactive one |
| Node.js below 22 | `{"systemMessage": "SimpleX MCP needs Node.js 22 or later; found V."}` |
| owners present, or no link | `{}` |
| no owner, a link | `systemMessage`: `SimpleX MCP: scan this QR code with the SimpleX app and tap Join to supervise your agents in "MAIN":`, the `plain` QR code and the link |
| service not running after the start | `{"systemMessage": "SimpleX MCP: The SimpleX service stopped; it starts again with the next tool call."}` |
| other errors, invalid options included | `{"systemMessage": "SimpleX MCP: TEXT"}` |
