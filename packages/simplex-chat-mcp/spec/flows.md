# SimpleX MCP server: flows

> Sequence diagrams of the main flows of `@simplex-chat/mcp` 0.3.0, each with notes and source locations.
> `serve` is shown in flows 1-16, and the Claude Code plugin in flows 17-46.
>
> Related specs: [README](README.md) | [Architecture](architecture.md) | [API](api.md)

Participants:

| Letter | Participant |
|---|---|
| P | the person at the terminal |
| A | the agent in Claude Code |
| H | the HTTP listener with the MCP SDK |
| T | `AgentTools` |
| X | `Actions` |
| K | `Control` |
| C | the SimpleX core behind `ChatApi` |
| O | the owner in the SimpleX app |
| D | a peer |

In flows 1-16, `#G` is the agent control chat, `USER` the agent's user ID, `DATA` the data folder. Calls to the core are shown as the `ChatApi` methods the server calls, with their arguments in short. Card and progress texts with a semicolon are shown with a comma in the diagrams; the exact texts are in [API](api.md).

---

## Table of contents

1. [First start and the owner joins](#1-first-start-and-the-owner-joins)
2. [`register`](#2-register)
3. [`connect` with approval](#3-connect-with-approval)
4. [`send` with responses](#4-send-with-responses)
5. [`receive` with `wait`](#5-receive-with-wait)
6. [`send` under a standing approval, and `/revoke`](#6-send-under-a-standing-approval-and-revoke)
7. [`leave`](#7-leave)
8. [Mode `host`](#8-mode-host)
9. [Expiry](#9-expiry)
10. [A lost call and its re-attachment](#10-a-lost-call-and-its-re-attachment)
11. [Shutdown with pending actions](#11-shutdown-with-pending-actions)
12. [`--owners` setup](#12---owners-setup)
13. [`download` with approval](#13-download-with-approval)
14. [`/forward`](#14-forward)
15. [`send` with a file](#15-send-with-a-file)
16. [`/leave` and `/delete CHAT files`](#16-leave-and-delete-chat-files)

Claude Code plugin ([participants](#claude-code-plugin-flows)):

17. [First session start and the owner joins](#17-first-session-start-and-the-owner-joins)
18. [Session process start and attach](#18-session-process-start-and-attach)
19. [A tool call with approval in the session group](#19-a-tool-call-with-approval-in-the-session-group)
20. [A prompt from the session group](#20-a-prompt-from-the-session-group)
21. [A terminal prompt and the answer](#21-a-terminal-prompt-and-the-answer)
22. [A tool use approved in the session group](#22-a-tool-use-approved-in-the-session-group)
23. [Mode `host` for a session](#23-mode-host-for-a-session)
24. [`/give`](#24-give)
25. [`reset-owners`](#25-reset-owners)
26. [Idle close, idle stop and a newer version](#26-idle-close-idle-stop-and-a-newer-version)
27. [`/clear`, `--continue` and `/resume` in one session](#27-clear---continue-and-resume-in-one-session)
28. [A member joins the Main group and a session's group, and a person is added to it](#28-a-member-joins-the-main-group-and-a-sessions-group-and-a-person-is-added-to-it)
29. [`reply`](#29-reply)
30. [A run that is not interactive](#30-a-run-that-is-not-interactive)
31. [A prompt of Claude Code](#31-a-prompt-of-claude-code)
32. [The steps of a turn](#32-the-steps-of-a-turn)
33. [A reaction in the session group](#33-a-reaction-in-the-session-group)
34. [A tool approved for the rest of a session](#34-a-tool-approved-for-the-rest-of-a-session)
35. [A summary of the session's context](#35-a-summary-of-the-sessions-context)
36. [The board of sessions](#36-the-board-of-sessions)
37. [The texts of a turn](#37-the-texts-of-a-turn)
38. [The status line command](#38-the-status-line-command)
39. [An edit and a live message in the session group](#39-an-edit-and-a-live-message-in-the-session-group)
40. [A subagent and a workflow in the session group](#40-a-subagent-and-a-workflow-in-the-session-group)
41. [A tool prompt of the PermissionRequest hook](#41-a-tool-prompt-of-the-permissionrequest-hook)
42. [Claude's question, a plan and an MCP server's link](#42-claudes-question-a-plan-and-an-mcp-servers-link)
43. [A failed turn and a waiting Claude Code](#43-a-failed-turn-and-a-waiting-claude-code)
44. [A goal in the session group](#44-a-goal-in-the-session-group)
45. [Named agents in the session group](#45-named-agents-in-the-session-group)
46. [A sign-in from the session group](#46-a-sign-in-from-the-session-group)

---

## 1. First start and the owner joins

```mermaid
sequenceDiagram
  participant P as Person
  participant S as serve.ts
  participant C as Core
  participant K as Control
  participant O as Owner
  P->>S: simplex-mcp serve my-agent --display-name "My Agent"
  S->>S: DATA mode 0700, lock, token, headers.json
  S->>C: ChatApi.init DATA/simplex
  S->>P: version line, data folder, approval mode
  S->>C: apiGetActiveUser (none)
  S->>C: apiCreateActiveUser {displayName: "My Agent", fullName: "", peerType: agent}
  S->>C: apiSetNetworkConfig smpProxyMode always, smpProxyFallback allowProtected
  S->>C: /_temp_folder DATA/tmp
  S->>S: DATA/files/sent deleted
  S->>C: startChat, events buffered
  S->>C: apiListGroups USER (no control marker)
  S->>C: apiNewGroup USER {My Agent, history on, menu pending, list and leave}
  S->>C: apiSetGroupCustomData #35;G {"simplexMcp":{"control":true,"nextAction":1}}
  S->>P: Agent control chat "My Agent" created.
  S->>K: load
  K->>C: apiListMembers #35;G
  S->>S: HTTP listens on 127.0.0.1:5226, /mcp answers 503 until the control chat is started
  S->>S: server.json
  K->>C: apiDeleteGroupLink #35;G (groupLinkNotFound ignored)
  K->>C: apiCreateGroupLink #35;G member
  K->>P: join line, QR code, link, QR hint, owner line
  S->>P: Listening on http://127.0.0.1:5226/mcp
  O->>C: joins by the link
  C->>S: joinedGroupMember
  S->>K: onEvent, queued
  K->>C: apiListMembers #35;G
  K->>C: apiDeleteGroupLink #35;G
  K->>C: apiSetMembersRole #35;G [3] owner
  K->>C: apiListMembers #35;G
  K->>O: I'm your agent. I ask here before I connect, send, download a file or leave a chat.
  K->>P: Alice joined (member 3) and is now an owner. The link is deleted.
  K->>P: Add the agent to Claude Code: npx -y @simplex-chat/mcp register my-agent
```

Notes:

- At first use, libsimplex and the Node.js add-on are downloaded, with one `Downloading ...` line each on stderr ([`installLibs`, `installAddon`](../../simplex-chat-nodejs/src/libs.ts)).
- With `--data`, `--data <folder>` is appended to the register hint, shell-quoted ([`registerHint`](../src/serve.ts)).
- With `--qr-code small`, the line `If the QR code does not scan, ...` is printed after the link ([`Control.openLink`](../src/control.ts)).
- Events that arrive before the HTTP listener starts are buffered and handled in order ([`bufferEvents`](../src/core.ts)).
- The server runs `ownerJoined` for every `joinedGroupMember` event of a human without `--owners`, and the link is deleted in that handler ([`Control.onEvent`, `ownerJoined`](../src/control.ts)).

Source: [`main`, `readStdin`](../src/cli.ts), [`startServer`, `startAgent`](../src/serve.ts), [`prepareCore`, `deletePresetContacts`, `updatedUser`, `bufferEvents`, `setTempFolder`](../src/core.ts), [`createDataFolder`, `acquireLock`, `releaseLock`, `serverToken`, `headersFile`, `writeHeadersFile`, `writeServerFile`](../src/files.ts), [`startHttp`](../src/http.ts), [`Control.load`, `rename`, `describe`, `updateProfile`, `start`, `startOwners`, `openLink`, `deleteLink`, `findControlGroup`, `controlDataOf`, `createControlChat`, `createGroup`](../src/control.ts).

---

## 2. `register`

```mermaid
sequenceDiagram
  participant P as Person
  participant R as register.ts
  participant L as claude CLI
  participant CC as Claude Code
  participant H as HTTP
  P->>R: simplex-mcp register my-agent [--scope local] [--data DIR]
  R->>R: read DATA/server.json
  alt server.json missing
    R->>P: Agent "my-agent" was never started. Start it with: ... (exit 1)
  end
  R->>L: claude mcp remove --scope user simplex-my-agent
  R->>L: claude mcp add-json --scope user simplex-my-agent {"type":"http","url":"http://127.0.0.1:5226/mcp","headersHelper":"cat DATA/headers.json","timeout":169800000}
  alt claude not found
    R->>P: Add this entry under "mcpServers" in ~/.claude.json: {...} (exit 1)
  else add-json exit status other than 0
    R->>P: claude mcp add-json failed: STDERR (exit 1)
  end
  R->>P: Added to Claude Code: scope user, server simplex-my-agent.
  CC->>CC: headersHelper: cat DATA/headers.json
  CC->>H: POST /mcp with Authorization: Bearer TOKEN
```

Notes:

- `simplex-mcp` ignores the exit status of `claude mcp remove` and stops at that step only when the `claude` binary is missing ([`register`](../src/register.ts)).
- On Windows, a missing `claude` is run again through `cmd.exe`, with each argument quoted for it ([`runCommand`, `runInCmd`, `cmdArgument`](../src/register.ts)).
- `timeout` is `(expireHours + 24) × 3600000 + 600000` ms from `server.json` ([`registryEntry`](../src/register.ts)).
- With `--scope local`, the project folder in the manual entry is the git repository root, the main repository of a worktree, or the current folder outside a repository ([`manualEntryText`, `projectRoot`, `gitRoot`, `repositoryRoot`](../src/register.ts)).

Source: [`registerOptions`, `main`](../src/cli.ts), [`register`, `registryEntry`, `manualEntryText`](../src/register.ts), [`readServerFile`](../src/files.ts).

---

## 3. `connect` with approval

```mermaid
sequenceDiagram
  participant A as Agent
  participant H as HTTP and SDK
  participant T as AgentTools
  participant X as Actions
  participant K as Control
  participant C as Core
  participant O as Owner
  participant D as Peer
  A->>H: tools/call connect {target: "@directory.simplex", wait, idle}
  H->>T: validated input, abort signal, progress token
  T->>X: find(key): none
  T->>C: apiConnectPlan USER @directory.simplex
  C-->>T: contactAddress ok, planSimplexName
  T->>T: classifyPlan: prepareContact with domain
  T->>X: create(key, connect fields)
  X->>K: refusal: none
  X->>K: saveCounter: apiSetGroupCustomData #35;G
  X->>K: postCard
  K->>O: I want to connect to bot X (@directory.simplex), as myself. /'approve N' or /'reject N'
  T->>X: decided(action, call)
  X-->>A: progress: Action N waits for an approver until TIME.
  O->>C: /approve N
  C->>K: newChatItems
  K->>X: approve(action, "Alice")
  X->>T: performConnect
  T->>C: apiConnectPlan USER @directory.simplex
  T->>C: apiPrepareContact USER LINK linkData directory.simplex
  T->>C: apiConnectPreparedContact @C incognito false
  C-->>T: startedConnectionToContact
  D->>C: accepts the request
  C->>T: contactConnected: markConnected, collect @C
  T-->>X: perform ends
  X->>K: outcome
  K->>O: card edited: I connected to bot X (@directory.simplex), as myself. Approved by Alice.
  T->>C: apiGetChat @C count 50
  T->>T: wait until idle or startedAt + wait
  T->>C: apiChatItemsRead @C, new item IDs
  T->>X: remove(action)
  T-->>A: {action: N, status: done, chat: @C, connected: true, messages}
```

Notes:

- The plan is read again in the perform step ([`AgentTools.performConnect`](../src/tools.ts)).
- Join methods per plan ([`AgentTools.join`, `classifyPlan`](../src/tools.ts)):

| Plan | Methods |
|---|---|
| known prepared contact or group | `apiConnectPreparedContact(C, incognito, message)`<br>`apiConnectPreparedGroup(G, incognito, message)` |
| channel link (`direct` false, with link data) | `apiPrepareGroup(USER, LINK, false, linkData, domain)`<br>`apiConnectPreparedGroup(G, incognito)` |
| contact address with link data, and a SimpleX name or a message | `apiPrepareContact(USER, LINK, linkData, domain)`<br>`apiConnectPreparedContact(C, incognito, message)`, or `apiConnectPreparedGroup` for a business |
| `contactViaAddress` | `apiConnectContactViaAddress(USER, incognito, CONTACT_ID)` |
| other links | `apiConnectPreparedLink(USER, incognito, LINK)` |

- After a failed prepared connect, the server deletes the prepared chat without notifying ([`AgentTools.connectPrepared`](../src/tools.ts)).
- The connection is matched by `contactConnected` or `userJoinedGroup`: by contact or group ID, or by the pending connection ID ([`AgentTools.onContactConnected`, `onUserJoinedGroup`, `completeConnect`](../src/tools.ts)). In the plugin, the pending connection ID is also recorded in the session group's custom data. When the connection completes after the call returned, within a day of the record, its chat becomes the session's ([`AgentTools.performConnect`](../src/tools.ts), [`Session.claimPending`, `Hub.onEvent`](../src/hub.ts)).
- In the perform step the server waits for the other side until `startedAt + wait`, at most until `created + 23 h 50 min`, and then reports `connected: false` ([`editWindow`, `AgentTools.performConnect`](../src/tools.ts)).
- Without `message`, the idle time is counted from the connection; with `message`, from the first reply ([`AgentTools.markConnected`](../src/tools.ts), [`awaitResponses`](../src/messages.ts)).
- For a target the agent is connected to, the result is `status: known` with its chat fields, and no action is created ([`AgentTools.connect`](../src/tools.ts)). In the plugin, the chat becomes the session's when it has no owner, and the Main group and the session groups are refused ([`AgentTools.ownChat`](../src/tools.ts)).
- Exact progress texts: `Action N waits for an approver until TIME.`, then `Action N waits for the connection until TIME.`, then `K messages in CHAT; waiting until TIME.` ([`progressText`](../src/actions.ts), [`AgentTools.connectedChat`](../src/tools.ts)).

Source: [`AgentTools.connect`, `action`, `ownChat`, `connectResult`, `actionResult`, `connectedChat`, `plan`, `performConnect`, `join`, `connectPrepared`, `completeConnect`, `markConnected`](../src/tools.ts), [`Actions.create`, `decided`, `approve`](../src/actions.ts), [`Control.postCard`, `outcome`](../src/control.ts).

---

## 4. `send` with responses

```mermaid
sequenceDiagram
  participant A as Agent
  participant T as AgentTools
  participant X as Actions
  participant K as Control
  participant C as Core
  participant O as Owner
  participant D as Peer
  A->>T: send {chat: #35;15, text, reply_to, mention: [44], wait, idle, limit}
  T->>C: apiGetChat #35;15 count 0
  T->>C: apiGetChat #35;15 around REPLY_TO count 0
  T->>C: apiListMembers #35;15
  T->>C: apiGetChat #35;15 count 0
  T->>K: standingApprover(chatInfo, messages): none
  T->>X: create(key, send fields)
  X->>K: card size check and approvers
  K->>O: I want to send a message to group X: `text` replying to ... mentioning @Switchback /'approve #35;15 N', /'approve #35;15 all' or /'reject #35;15 N'
  O->>C: /approve #35;15 N
  K->>X: approve(action, "Alice")
  X->>T: performSend
  T->>T: collect #35;15 items with ID above the sent item
  T->>C: apiSendMessages #35;15 [{msgContent, mentions, quotedItemId}]
  C-->>T: sent item S
  D->>C: replies S+1, S+2
  C->>T: newChatItems: collected
  X->>K: outcome
  K->>O: card edited: I sent a message to group X: `text` ... Approved by Alice.
  T->>T: wait until idle seconds after the last reply, or sentAt + wait
  T->>C: apiChatItemsRead #35;15 [S+1, S+2]
  T->>X: remove(action)
  T-->>A: {action: N, status: done, chat: #35;15, item: S, responses, more: 0}
```

Notes:

- Checks before the action: `text` or `file`, the chat connected, role `observer` or `relay` refused, `reply_to` item a message that is not deleted, mentioned members present and the chat a group, and the message length with its quote ([`AgentTools.send`](../src/tools.ts)).
- The server starts collecting before the send and, after it, drops items with IDs up to the sent item ([`AgentTools.performSend`](../src/tools.ts)).
- Mentioned names missing from the text are prefixed as `@name` ([`messageText`](../src/tools.ts)).
- While a collected message is live, the server waits for its final update; live items are left out of `responses` and counted in `more` ([`awaitResponses`](../src/messages.ts), [`AgentTools.sendResult`](../src/tools.ts)).
- At most 100 replies are kept per action; later ones are counted as overflow ([`maxCollected`, `ChatItemsWatch.collect`](../src/messages.ts)).

Source: [`AgentTools.send`, `sendResult`, `performSend`](../src/tools.ts), [`ChatItemsWatch.collect`, `awaitResponses`](../src/messages.ts), [`requestLines`](../src/control.ts).

---

## 5. `receive` with `wait`

```mermaid
sequenceDiagram
  participant A as Agent
  participant T as AgentTools
  participant W as ChatItemsWatch
  participant C as Core
  participant D as Peer
  A->>T: receive {chat: #35;12, wait: 3600, limit: 50, history: 20}
  T->>W: collect #35;12 into arrived
  T->>C: apiGetChat #35;12 initial 1
  C-->>T: chatStats.unreadCount 0
  T-->>A: progress: No new messages in #35;12, waiting until TIME.
  D->>C: post, item 40
  C->>W: newChatItems: arrived
  T->>C: apiGetChat #35;12 before 40 count 100
  T->>C: apiChatItemsRead #35;12 [40]
  T->>W: stop collecting
  T-->>A: {chat: #35;12, messages: [40], more: 0, history}
```

Notes:

- With unread items the server reads `around` the first unread item, `count` 0, then pages of `after` the last item, `count` 100, until it holds `limit + 1` unread, non-live messages or a page is short ([`unreadItems`, `isNewMessage`](../src/messages.ts)).
- Unread items other than messages in the read pages are marked read with the returned messages ([`AgentTools.receive`](../src/tools.ts)).
- `more`: the arrived messages not returned, the overflow and the unread items not read ([`AgentTools.receive`](../src/tools.ts)).
- Items received while the pages are read are returned once ([`AgentTools.receive`](../src/tools.ts)).
- Exact progress text: `No new messages in CHAT; waiting until TIME.` ([`AgentTools.receive`](../src/tools.ts)).
- With `history`, after the wait the server reads pages of 100 items: `before` the first returned message, or `last` when none is returned, then `before` the first item of the previous page, until it holds `history` message items that are not new or live and have no `itemDeleted`, or a page is short; the agent's own items are named as in `connect` ([`AgentTools.receive`, `historyMessages`](../src/tools.ts), [`historyItems`](../src/messages.ts)).

Source: [`AgentTools.receive`, `historyMessages`](../src/tools.ts), [`unreadItems`, `isNewMessage`, `historyItems`, `reportProgress`, `nextChange`, `awaitResponses`](../src/messages.ts).

---

## 6. `send` under a standing approval, and `/revoke`

```mermaid
sequenceDiagram
  participant A as Agent
  participant T as AgentTools
  participant X as Actions
  participant K as Control
  participant C as Core
  participant O as Owner
  O->>C: /approve #35;9 all (on a pending send card)
  C->>K: newChatItems
  K->>C: apiGetChat #35;9 count 0
  K->>C: apiSetGroupCustomData #35;9 {"simplexMcp":{"approvedBy":"Alice","approvedById":3,"approvedAt":"..."}}
  K->>X: approve each pending send to #35;9 with a card
  K->>O: Approved for business X (#35;9) by Alice. /'revoke #35;9'
  A->>T: send {chat: #35;9, text}
  T->>C: apiGetChat #35;9 count 0
  T->>K: standingApprover: Alice
  T->>X: create(key, fields, "Alice"): performing, standing
  X->>K: saveCounter (no card)
  X->>T: performSend
  T->>C: apiSendMessages #35;9 [...]
  X->>K: outcome
  K->>O: I sent a message to business X: `text` Approved for this chat by Alice. /'revoke #35;9'
  T-->>A: {action, status: done, chat: #35;9, item, responses, more}
  O->>C: /revoke #35;9
  K->>C: apiGetChat #35;9 count 0
  K->>C: apiSetGroupCustomData #35;9 {other keys}
  K->>O: Messages to business X (#35;9) need approval again.
```

Notes:

- The approval is used in mode `requests` while member `approvedById` is an approver ([`Control.standingApprover`](../src/control.ts)).
- For sends that were pending at `/approve CHAT all`, the card ends with the plain `Approved by Alice.` ([`cardText`](../src/control.ts)).
- `connect` and `leave` actions are created without the standing approver, so they stay pending ([`AgentTools.connect`, `leave`](../src/tools.ts)).
- `/receive CHAT N all` and `/receive CHAT off` work the same way for downloads, with the key `simplexMcpFiles`, except that download N alone is performed, and the other pending downloads of the chat stay pending ([`standings`, `Control.approveChat`](../src/control.ts), [`AgentTools.download`](../src/tools.ts)).

Source: [`Control.approveChat`, `revoke`, `setCustomData`](../src/control.ts), [`AgentTools.send`](../src/tools.ts), [`Actions.create`, `afterPosting`, `runPerform`](../src/actions.ts).

---

## 7. `leave`

```mermaid
sequenceDiagram
  participant A as Agent
  participant T as AgentTools
  participant X as Actions
  participant K as Control
  participant C as Core
  participant O as Owner
  A->>T: leave {chat: #35;9}
  T->>X: find(key): none
  T->>C: apiGetChat #35;9 count 0
  T->>X: create(key, leave fields)
  K->>O: I want to leave business X (#35;9). /'approve #35;9 N' or /'reject #35;9 N'
  O->>C: /approve #35;9 N
  K->>X: approve(action, "Alice")
  X->>T: leaveChat(#35;9)
  T->>C: apiGetChat #35;9 count 0
  T->>C: apiLeaveGroup #35;9 (membership current or pending)
  T->>C: apiDeleteChat #35;9 full, notify
  T->>T: DATA/forwarded/group-9 deleted
  X->>K: outcome
  K->>O: card edited: I left business X (#35;9). Approved by Alice.
  K->>O: Files from business X (#35;9) are kept in `DATA/files/group-9`: K files, SIZE. /'delete #35;9 files' (when the folder has files)
  T-->>A: {action: N, status: done, chat: #35;9}
```

Notes:

- For a contact, the card text is `I want to delete KIND NAME (@N).`, and the perform step calls `apiDeleteChat` for the contact, full, with notify ([`requestLines`](../src/control.ts), [`AgentTools.leaveChat`](../src/tools.ts)).
- The delete notifies, so the core notifies the contact or the members ([`AgentTools.leaveChat`](../src/tools.ts)).
- The server looks for an attached action before it reads the chat, so a repeated call after the deletion is attached to the done action ([`AgentTools.leave`](../src/tools.ts)).

Source: [`AgentTools.leave`, `leaveResult`, `leaveChat`](../src/tools.ts), [`Control.outcome`, `leftChatFilesNote`](../src/control.ts).

---

## 8. Mode `host`

```mermaid
sequenceDiagram
  participant P as Person
  participant A as Agent
  participant H as HTTP and SDK
  participant T as AgentTools
  participant X as Actions
  participant K as Control
  participant O as Owner
  Note over P,H: the person started serve my-agent --approve host
  A->>H: tools/list
  H-->>A: connect, send, download, leave with _meta {"anthropic/requiresUserInteraction": true}
  A->>A: Claude Code asks its user
  A->>T: send {chat: @4, text}
  T->>X: create: performing
  X->>K: saveCounter (no card)
  X->>T: performSend
  X->>P: Action N: performed without approval (mode host).
  X->>K: outcome
  K->>O: I sent a message to bot X: `text` Performed without approval (mode host).
  T-->>A: {action: N, status: done, ...}
```

Notes:

- New actions are still refused unless the control chat has an approver ([`Control.refusal`](../src/control.ts)).
- In mode `host`, `standingApprover` returns `undefined`, so standing approvals are ignored by `send`, `download`, `list` and `/list`, and `/approve CHAT all` stores nothing; downloads get no card, so `/receive CHAT N all` has no card to act on ([`Control.standingApprover`, `ownerCommand`](../src/control.ts)).
- A download in mode `host` is received without the approval of unknown servers, and it gets no card and no outcome post ([`AgentTools.downloadTo`, `startDownload`](../src/tools.ts), [`hasOutcomeCard`](../src/control.ts)).
- The kept-files message also follows a done `leave` in mode `host` ([`Control.outcome`](../src/control.ts)).

Source: [`AgentTools.register`](../src/tools.ts), [`Actions.create`, `runPerform`](../src/actions.ts), [`Control.outcome`, `cardText`](../src/control.ts).

---

## 9. Expiry

```mermaid
sequenceDiagram
  participant A as Agent
  participant X as Actions
  participant K as Control
  participant O as Owner
  A->>X: send call creates pending action N at T
  K->>O: card N
  Note over X: expires = T + expireHours, timer set for expires - now, at most 60 s
  X->>X: timer fires, or expireDue before an owner command
  X->>X: pending and due: expired
  X->>K: outcome
  K->>O: card edited: ... Expired.
  X-->>A: {action: N, status: expired}
  X->>X: removed with the result
  O->>K: /approve N
  K->>O: Action N is not pending.
```

Notes:

- A decided action with an open count of 0 is removed at its timer, at a later decision or at the close of its last call, once its expiry time has passed ([`Actions.forgetExpired`](../src/actions.ts)). A pending action of `serve` that expires without a call stays until the next owner command, or until its check 60 s later. A repeated call before then attaches to it, and its status is `expired`, as in 0.2 ([`Actions.expire`, `expireDue`](../src/actions.ts)).
- A timer waits at most 60 s, on the monotonic clock. When it fires before the expiry time, it is set again. So an action whose expiry time passes while the computer sleeps expires within 60 s after the computer wakes ([`expiryCheck`, `Actions.expire`](../src/actions.ts)).
- Expiry times are listed in the `/pending` reply ([`pendingLine`](../src/control.ts)).
- The server ends the connect wait at `created + 23 h 50 min`, within the 24 hours in which a message can be edited ([`editWindow`, `AgentTools.performConnect`](../src/tools.ts)).

Source: [`Actions.create`, `expireDue`, `scheduleExpiry`, `expire`, `forgetExpired`](../src/actions.ts), [`Control.ownerCommand`](../src/control.ts).

---

## 10. A lost call and its re-attachment

```mermaid
sequenceDiagram
  participant A as Agent
  participant H as HTTP and SDK
  participant T as AgentTools
  participant X as Actions
  participant O as Owner
  A->>H: send {chat: @4, text: "t"}
  H->>T: call
  T->>X: create: pending, open 1
  A->>H: closes the response stream
  H->>T: ctx.mcpReq.signal aborted
  T->>X: decided: false, open 0
  Note over H: result discarded by the SDK
  A->>T: list
  T-->>A: actions: [{action: N, tool: send, input, state: pending, open: false}]
  O->>X: /approve N
  X->>X: perform, done, replies collected
  A->>T: send {chat: @4, text: "t"}
  T->>X: find(key): action N
  T->>T: doneAtCall: wait counted from now
  T->>X: remove(action)
  T-->>A: {action: N, status: done, item, responses, more}
```

Notes:

- The key is made of the session number, `undefined` for `serve`, the tool name and the action fields ([`AgentTools.connect`, `send`, `leave`, `download`, `actionKey`](../src/tools.ts)):
  - `connect`: `target`, `incognito`, `message`
  - `send`: `chat`, `text`, `file`, `as`, `reply_to`, `mention`
  - `download`: `chat`, `item`
  - `leave`: `chat`
- The `wait`, `idle` and `limit` of the attaching call are used ([`AgentTools.sendResult`](../src/tools.ts)).
- For a call aborted before `create`, the server returns before it creates an action ([`AgentTools.connect`, `send`, `leave`, `download`](../src/tools.ts)).
- Abort path in the SDK: on `res` close the web request is aborted ([`toNodeHandler`](../node_modules/@modelcontextprotocol/node/dist/index.cjs)); the per-request transport is closed ([`PerRequestHTTPServerTransport.handleMessage`](../node_modules/@modelcontextprotocol/server/dist/index.cjs)); the handler signal is aborted ([`Protocol._onclose`](../node_modules/@modelcontextprotocol/server/dist/src-BhnGYybN.cjs)).

Source: [`AgentTools.actionResult`, `sendResult`, `listChats`](../src/tools.ts), [`Actions.decided`](../src/actions.ts), [`nextChange`](../src/messages.ts).

---

## 11. Shutdown with pending actions

```mermaid
sequenceDiagram
  participant P as Person
  participant S as serve.ts
  participant X as Actions
  participant K as Control
  participant H as HTTP
  participant C as Core
  participant O as Owner
  P->>S: Ctrl-C (SIGINT)
  S->>S: stopped: events ignored
  par actions
    S->>X: stop()
    X->>X: stopping, timer cleared, cards being posted awaited
    X->>X: pending and performing: interrupted, performs aborted
    X->>K: outcome of each
    K->>O: pending: ... Cancelled: the server stopped.
    K->>O: performing: ... Approved by Alice, interrupted: the server stopped.
  and HTTP
    S->>H: close, closeAllConnections (open calls aborted)
  end
  S->>P: Cancelled 2 actions.
  S->>P: Stopping: sending 2 cancelled cards, up to 10 s. Ctrl-C to stop now.
  S->>S: wait 10 s, or until a second Ctrl-C
  S->>C: close
  S->>S: remove DATA/lock
  S->>P: Stopped.
  Note over P,O: next start: counter continues, /approve of an old number: Action N is not pending.
```

Notes:

- The interrupted card line is `DECIDER; interrupted: the server stopped.` ([`cardText`](../src/control.ts)).
- An action of mode `host` or of a standing approval whose counter is being written at the stop is set to `pending` and cancelled without a perform ([`Actions.afterPosting`](../src/actions.ts)).
- After a crash, the cards of that run are left with their commands; `/approve` of their numbers gets the reply `Action N is not pending.` ([`Control.ownerCommand`](../src/control.ts)).
- The stop signal of the performs is aborted after the actions are marked interrupted: a `connect` waiting for its connection ends, and an interrupted perform logs no line ([`Actions.stop`, `runPerform`](../src/actions.ts), [`AgentTools.performConnect`](../src/tools.ts)).
- The wait applies only when cards were edited or posted at the stop, a `download` without a card excluded, and `--stop-wait` is above 0 (`stop` in [`startAgent`](../src/serve.ts), [`waitForCancelledCards`](../src/serve.ts)).

Source: [`serve`, `startAgent`, `waitForCancelledCards`](../src/serve.ts), [`Actions.stop`](../src/actions.ts), [`stopHttp`](../src/http.ts), [`cardText`](../src/control.ts).

---

## 12. `--owners` setup

```mermaid
sequenceDiagram
  participant P as Person
  participant K as Control
  participant C as Core
  participant O as Owner Alice
  participant B as Member Bob
  P->>K: serve my-agent --owners
  K->>C: apiCreateGroupLink #35;G observer
  K->>P: The link adds an observer. Its ID and name are printed when it joins.
  O->>C: joins by the link
  C->>K: joinedGroupMember
  K->>C: apiDeleteGroupLink #35;G
  K->>P: Alice joined (member 3). Restart the server with --owners 3:Alice
  K->>O: Alice joined (member 3). Restart the server with `--owners 3:Alice`
  P->>K: Ctrl-C, then serve my-agent --owners 3:Alice
  K->>C: apiSetMembersRole #35;G [3] owner
  K->>C: apiRemoveMembers #35;G [ID], for each other human
  K->>C: apiDeleteGroupLink #35;G
  K->>P: Owners: 3:Alice.
  K->>P: Add the agent to Claude Code: ...
  O->>C: adds Bob, makes Bob an owner
  C->>K: memberRole
  K->>P: Bob (member 7) is now an owner and can't approve actions yet. Restart ... --owners 3:Alice,7:Bob
  K->>O: same line, the --owners part as code
  B->>K: /approve N
  K->>B: Only the owners listed in --owners approve actions.
```

Notes:

- Until the restart with a list, new actions are refused: `The agent has no approving owner. ...` ([`Control.refusal`](../src/control.ts)).
- An entry must match a human by member ID and display name, folded to one line as the restart line prints it, or the server exits with code 2 ([`Control.startListed`, `listsMember`](../src/control.ts)).
- With `--reset-owners`, the server deletes the control chat for all members and creates a new one with the same counter; the CLI refuses the option with an `--owners` list ([`resetControlChat`, `deleteGroup`](../src/control.ts), [`controlGroup`](../src/serve.ts), [`serveOptions`](../src/cli.ts)).
- When a listed owner leaves and none remains: `... is no longer an owner. No owners remain: restart the server with --reset-owners --owners` ([`Control.reportOwnerChanges`](../src/control.ts)).

Source: [`Control.startObserver`, `startListed`, `observerJoined`, `reportOwnerChanges`, `openLink`, `listsMember`, `sameMember`, `memberText`, `joinedText`, `entryText`, `ownersText`, `restartText`](../src/control.ts).

---

## 13. `download` with approval

```mermaid
sequenceDiagram
  participant A as Agent
  participant T as AgentTools
  participant X as Actions
  participant K as Control
  participant C as Core
  participant O as Owner
  A->>T: download {chat: #35;15, item: 30}
  T->>X: find(key): none
  T->>C: apiGetChat #35;15 count 0
  T->>C: apiGetChat #35;15 around 30 count 0
  T->>C: apiGetChatItemInfo #35;15 30: fileXftpServers
  opt no servers yet
    T-->>A: progress: The sender is uploading the file of item 30 in #35;15, waiting until TIME.
    C->>T: rcvFileDescrReady
    T->>C: apiGetChatItemInfo #35;15 30
  end
  T->>C: apiGetUserServers USER: no unknown servers
  T->>C: apiGetChat #35;15 count 0
  T->>K: standingApprover(chatInfo, files): none
  T->>X: create(key, download fields)
  K->>O: I want to download a file from Switchback in group Trail (#35;15): `report.pdf`, 2.4 MB, Servers: known. /'receive #35;15 N', /'receive #35;15 N all', /'forward #35;15 N' or /'reject #35;15 N'
  O->>C: /receive #35;15 N
  K->>X: approve(action, "Alice")
  X->>T: performDownload: downloadFile
  T->>C: apiGetChat #35;15 around 30 count 0
  T->>C: apiReceiveFile 7 DATA/files/group-15/7.pdf
  C->>T: rcvFileComplete
  T->>T: a file at the download path: resolved
  X->>K: outcome
  K->>O: card edited: I downloaded a file from ... Approved by Alice.
  T-->>A: {action: N, status: done, chat: #35;15, item: 30, path}
```

Notes:

- A check every 60 s reads the item: a deleted message or chat fails the download; 30 minutes without a rise of `rcvProgress` fail and cancel it ([`AgentTools.checkDownload`, `currentFile`](../src/tools.ts)).
- A download still running `wait` seconds after the perform starts returns `status: performing`; the same call again attaches to the action ([`AgentTools.downloadResult`](../src/tools.ts)).
- `/approve #15 N` on a download card gets the reply `Action N is a download: ...` with the card's command line ([`Control.ownerCommand`](../src/control.ts)).
- A file on unknown servers gets a card that names their hosts and leaves out `/'receive CHAT N all'` ([`requestLines`, `commandsLine`, `serversLine`](../src/control.ts)). Only such a card approves the relays; the core checks the complete description of every other download, which fails at the acceptance, or at the next check when the description completes later ([`AgentTools.downloadTo`, `checkDownload`](../src/tools.ts)).
- The card of an image or video shows the sender's preview ([`Control.cardContent`, `fittedImage`](../src/control.ts)).
- In a plugin session group, the core refuses a card that the group's preferences do not allow ([`Control.postCardContent`, `sessionRefusal`, `postRefusal`, `refusedCardSubject`](../src/control.ts), [`Actions.runPerform`](../src/actions.ts)):
  - While the group's preference does not allow files and media, a card with a preview is posted as text and edited as text.
  - A card refused by another preference before the decision is replaced by `Action N: ` and the text that names the preference. The action then fails.
  - The outcome card of an action performed in mode `host` or under a standing approval is posted after the decision. When it is refused, it is replaced by `Action N was performed; its card was not posted: ` or `Action N failed; its card was not posted: `, and that text.
  - A refused edit of a card is replaced by `Action N OUTCOME; its card was not updated: ` and that text. OUTCOME is `was performed`, `failed`, `was rejected`, `expired` or `ended`.
  - After the decision, the action is not changed by a refused card.
- A file the core receives without a request, a short voice message, also in a member chat of a group, is moved into the chat's folder at `rcvFileComplete`; one whose transfer started before a restart, only when it has its full size. Its message then shows it as `offered`, and `download` returns its path after the approval ([`AgentTools.onNewItems`, `onFile`, `onFileComplete`, `moveReceived`](../src/tools.ts), [`messageFile`, `receivedFileError`](../src/messages.ts)).

Source: [`AgentTools.download` to `settleDownload`, `AgentTools.onEvent`](../src/tools.ts), [`requestLines`, `commandsLine`](../src/control.ts).

---

## 14. `/forward`

```mermaid
sequenceDiagram
  participant A as Agent
  participant T as AgentTools
  participant K as Control
  participant C as Core
  participant O as Owner
  O->>C: /forward #35;15 N (on a pending download card)
  C->>K: newChatItems
  K->>T: forwardFile(action N)
  T->>C: apiReceiveFile 7 DATA/forwarded/group-15/7.pdf
  C->>T: rcvFileComplete: resolved with the forwarded path
  T->>T: copy for the post: DATA/files/sent/send-XXXXXX/report.pdf
  K->>C: apiSendMessages #35;G [{fileSource: the copy, msgContent: file, quotedItemId: card N when the message fits}]
  C->>T: sndFileCompleteXFTP: the copy's folder deleted
  Note over K,O: the card stays pending#59; the agent's message shows the file as offered
  O->>C: /receive #35;15 N
  K->>T: performDownload: downloadFile
  T->>T: the forwarded file moved to DATA/files/group-15/7.pdf
  T-->>A: {action: N, status: done, chat: #35;15, item: 30, path}
```

Notes:

- `/forward` gets no reply; a download or post that fails is posted as ``Action N: the file was not received: `ERROR`.``, and a failed post deletes the copy ([`Control.forward`](../src/control.ts)). In a plugin session group, the core may refuse the post with `feature not allowed NAME`, as for `Files and media` or `Voice messages`. Claude then posts `Action N: NAME are off in the group of this session; its owners can turn them on in the group's preferences.`
- The copy is named by the name the sender gave ([`AgentTools.copyForSending`](../src/tools.ts)).
- The post keeps the sender's preview of an image or video; it replies to the card when the message, with the card as its quote, is within 15602 bytes by the length rule of `send` ([`Control.forward`](../src/control.ts), [`fitsMessage`, `quoteContent`](../src/tools.ts)).
- The download is shared with the agent's: one download per file ID; the move to the download path waits for the copy of the post ([`AgentTools.downloadFile`, `forwardFile`, `downloadTo`](../src/tools.ts)).
- The forwarded path is outside `DATA/files/`, so `send` refuses the file there; it is deleted when the agent leaves the chat, and by `/delete CHAT files` ([`AgentTools.isRefused`, `deleteChatFiles`, `leaveChat`](../src/tools.ts)).

Source: [`Control.ownerCommand`, `forward`](../src/control.ts), [`AgentTools.downloadFile`, `forwardFile`, `onSentFile`, `deleteSentCopy`, `isSentCopy`, `copyForSending`](../src/tools.ts).

---

## 15. `send` with a file

```mermaid
sequenceDiagram
  participant A as Agent
  participant T as AgentTools
  participant X as Actions
  participant K as Control
  participant C as Core
  participant O as Owner
  A->>T: send {chat: #35;15, text: "trail map", file: "/home/alice/trail.jpg"}
  T->>C: apiGetChat #35;15 count 0
  T->>T: real path, size, inode, change time
  T->>T: refused paths checked
  T->>T: preview: core.resizeImage(file, MessagePreview)
  T->>T: message length checked
  T->>X: create(key, send fields with the file)
  K->>O: image card with the preview: I want to send a message to group Trail: `trail map`, attaching image `/home/alice/trail.jpg`, SIZE /'approve #35;15 N', ...
  O->>C: /approve #35;15 N
  X->>T: performSend
  T->>T: the file again: same real path, size, inode, change time
  T->>T: core.resizeImage(file, Image): DATA/files/sent/send-XXXXXX/trail.jpg
  T->>C: apiSendMessages #35;15 [{fileSource: the copy, msgContent: image with the preview}]
  C->>T: sndFileCompleteXFTP: the copy's folder deleted
```

Notes:

- A refused file ends the call with an error, and the refusal is posted to the control chat and logged ([`AgentTools.attachment`](../src/tools.ts), [`Control.refusedFile`](../src/control.ts)).
- A video's preview is the first frame from `ffmpeg` and its duration comes from `ffprobe`; a GIF or WebP gets the fixed preview ([`attachmentMedia`, `messagePreview`, `videoFrame`, `videoDuration`](../src/tools.ts)).
- A changed file fails the perform: ``file: PATH changed after the request.`` ([`AgentTools.fileToSend`](../src/tools.ts)).
- `sndFileError` deletes the copy too, and the failure is posted to the control chat and logged ([`AgentTools.onEvent`](../src/tools.ts), [`startAgent`](../src/serve.ts), [`Control.fileNotSent`](../src/control.ts)).

Source: [`AgentTools.send`, `performSend`, `onSentFile`, `deleteSentCopy`, `isSentCopy`, `attachment`, `isRefused`, `fileToSend`, `resizedCopy`](../src/tools.ts), [`Control.cardContent`, `fittedImage`, `requestLines`](../src/control.ts).

---

## 16. `/leave` and `/delete CHAT files`

```mermaid
sequenceDiagram
  participant P as Person
  participant T as AgentTools
  participant X as Actions
  participant K as Control
  participant C as Core
  participant O as Owner
  participant D as Peer
  O->>C: /leave #35;9
  K->>T: knownChat #35;9
  K->>T: leaveChat #35;9
  T->>C: apiLeaveGroup #35;9, apiDeleteChat #35;9 full, notify
  C->>D: the agent left the group
  T->>T: DATA/forwarded/group-9 deleted
  K->>P: Left business Ridgeline (#35;9), requested by Alice.
  K->>X: reject each pending action of #35;9 with a card
  K->>O: Left business Ridgeline (#35;9), requested by Alice.
  K->>O: Files from business Ridgeline (#35;9) are kept in `DATA/files/group-9`: 3 files, 2.1 MB. /'delete #35;9 files'
  O->>C: /delete #35;9 files
  K->>T: deleteChatFiles #35;9
  T->>T: each download of #35;9: failed, apiCancelFile, its partial file deleted
  T->>C: apiGetChat #35;9 count 100, then before the first item, while a page has 100
  T->>C: apiCancelFile for each other file in rcvAccepted, rcvTransfer or rcvWarning
  T->>T: DATA/files/group-9 and DATA/forwarded/group-9 deleted
  K->>O: Deleted 3 files from #35;9, 2.1 MB.
```

Notes:

- `/leave` acts at once in both modes, and works for a contact as `Deleted bot X (@4), requested by Alice.` ([`Control.leave`](../src/control.ts)).
- The line `Left ...` goes to the log and to the owners; the members of #9 see only that the agent left.
- The files message is posted after the reply, and only when the folder has files ([`Control.leave`, `queueAfterReplies`](../src/control.ts)).
- `/delete CHAT files` works for a current or a left chat; the failed downloads return `Your owner deleted the files of this chat.`, and the reply counts the forwarded files too ([`AgentTools.deleteChatFiles`](../src/tools.ts)).
- The paged reads find the downloads the core continues after a restart, which have no download in memory; for a left chat they find none ([`receivingFiles`](../src/messages.ts), [`AgentTools.deleteChatFiles`](../src/tools.ts)).

Source: [`Control.leave`, `leftChatFilesNote`, `deleteFiles`](../src/control.ts), [`AgentTools.chatFiles`, `deleteChatFiles`, `leaveChat`](../src/tools.ts).

---

## Claude Code plugin flows

Participants of the plugin flows:

| Letter | Participant |
|---|---|
| CC | Claude Code |
| HK | a hook, `node dist/cli.js hook ...` in the plugin's folder |
| DH | the display hook, `node dist/display.js` in the plugin's folder |
| S | the session process, `simplex-mcp session` |
| D | the service, with its socket routes and entries |
| M | `MainGroup` |
| N | the `Session` of session N, with its `Control` and `Actions` |
| T | the session's `AgentTools` |
| C | the core `_hub` with the profile `Claude` |
| U | `User` with the core `_user` |
| O | an owner in the SimpleX app |

`#M` is the Main group, `#G` the group of session N, ROOT the data root.

---

## 17. First session start and the owner joins

```mermaid
sequenceDiagram
  participant CC as Claude Code
  participant HK as SessionStart hook
  participant D as Service
  participant M as MainGroup
  participant N as Session 1
  participant C as Core _hub
  participant U as User
  participant O as Owner
  CC->>HK: {session_id, session_title, cwd, model}
  HK->>D: GET /status: not running
  HK->>D: spawn simplex-mcp service through a launcher, which exits at once
  D->>D: lock, stored sessions, socket listens
  D->>C: openCore ROOT/_hub "Claude" agent
  D->>C: apiNewGroup "Claude Control", short description and welcome of trust, {simplexMcpMain: true}
  M->>C: apiGetGroupLinkStr #35;M: none, apiCreateGroupLink #35;M member
  D->>U: openCore ROOT/_user "User" human
  U->>C: joins the hub's one-time link#59; the contact of its connection marked simplexMcpUser
  D-->>HK: ready
  HK->>D: POST /title {id, pid, at, name, project, model, config}
  D->>D: ROOT/_sessions/ID/session.json {number: 1, name}
  D->>N: Hub.session
  N->>C: apiNewGroup "1 · NAME", {simplexMcpSession: {session: 1}}
  N->>C: apiAddMember #35;G User
  U->>C: apiJoinGroup #35;G, marked {simplexMcpSession: 1}
  N->>C: apiUpdateGroupProfile #35;G shortDescr MODEL
  D-->>HK: {mainGroup, owner: {owners: [], link}}
  HK-->>CC: systemMessage: scan this QR code ..., QR code, link
  O->>C: joins #35;M by the link
  C->>M: joinedGroupMember
  M->>C: apiDeleteGroupLink #35;M, apiSetMembersRole #35;M owner
  M->>O: I'm Claude. Each Claude Code session has its own group ...
  M->>O: Alice joined. They can join the group of any Claude Code session here, prompt Claude and approve its actions.
  M->>N: inviteOwner: apiAddMemberViaGroup #35;G via #35;M, role owner
  O->>C: joins #35;G from the invitation in #35;M
  C->>N: joinedGroupMember
  N->>O: Alice is an owner and can send prompts to Claude and the group's commands, and approve tool use.
  M->>O: within 2 s, the board of sessions, silent, as in flow 36
```

Notes:

- Only the person gets the link. It is passed in the hook's `systemMessage`, and it is in no hook context or tool result ([`sessionStart`](../src/hook.ts)).
- The service is spawned by a launcher, `node -e LAUNCHER COMMAND ARGS`, which exits at once, so the service is no descendant of the hook. When Claude Code exits during the hook, it ends the hook and the hook's descendants, and the service keeps starting. The service drops its ready line when the hook is gone, and the next session start shows the link ([`launcher`, `spawnService`](../src/client.ts), [`writeReady`](../src/service.ts)).
- The Main group's name is `main_group`, `Claude Control` by default, followed by ` - MACHINE` when `SIMPLEX_MCP_MACHINE` is set ([`readConfig`, `withMachine`](../src/config.ts)).
- The service deletes the preset contact of a new profile, in `_hub` and in `_user` ([`openCore`, `deletePresetContacts`](../src/core.ts)).
- At each start, `openCore` sets the peer type of each profile: `agent` for Claude and `human` for `User`. In a data folder of 0.3.0, `User` is changed from `agent` to `human` at the first start, and the core sends the change to the hub's contact of `User` at once. Members who join a session group later get `human`; members already in a session group get it with `User`'s next post there, as the event `updated profile` ([`openCore`, `updatedUser`](../src/core.ts), [`Hub.open`](../src/hub.ts), [`User.open`](../src/user.ts)).
- `User` connects only at the first start. At later starts, the service finds the hub's contact marked `simplexMcpUser`, the contact whose connection belongs to the invitation that the hub created. When `User` does not connect within 60 s, the service runs without it, and terminal prompts are not posted ([`User.open`, `connect`, `userContact`](../src/user.ts), [`Hub.open`](../src/hub.ts)).
- At a later start without owners, the service keeps the Main group's link ([`MainGroup.start`](../src/main-group.ts)).
- Owners are invited to the groups of the open sessions when they join the Main group. The groups of closed sessions are joined with `/join N` ([`Hub.inviteOwner`, `join`](../src/hub.ts)).
- The trust given to the Main group's members is stated in the group's short description and welcome message, which Claude sets when it creates the group ([`welcome`, `joinRights`, `shortDescr`, `createMainGroup`](../src/main-group.ts)). Claude also states it in a post at each human's `joinedGroupMember` or `connectedToGroupMember` ([`MainGroup.handleEvent`](../src/main-group.ts)). The joiner is found as in [flow 28](#28-a-member-joins-the-main-group-and-a-sessions-group-and-a-person-is-added-to-it).
- Claude changes only the name and the menu of the Main group's profile, and starts each change from the group's current profile. So the short description, the welcome message and the preferences that owners set are kept ([`MainGroup.load`](../src/main-group.ts), [`updateGroupProfile`, `changeGroupProfile`](../src/control.ts)).
- At each join other than `User`'s, Claude posts in the session group the rights of the joiner's role. For a role that can send, other than owner, the post ends with the command that makes the joiner an observer ([`Session.announceRights`, `Hub.onEvent`](../src/hub.ts)).
- The service reads the hub's contact of `User` after `User` opens, so that the sessions recognize `User`'s messages ([`Hub.open`](../src/hub.ts)).

Source: [`sessionStart`](../src/hook.ts), [`ServiceClient.ensureService`, `stopService`, `status`, `serviceCommand`, `spawnService`](../src/client.ts), [`Service.start`, `onTitle`, `markUnattended`, `refuseUnattended`, `applyTitle`](../src/service.ts), [`Hub.open`, `session`, `createSessionGroup`](../src/hub.ts), [`MainGroup.handleEvent`, `ownerJoined`](../src/main-group.ts), [`User.open`, `post`, `close`, `connect`, `onEvent`](../src/user.ts).

---

## 18. Session process start and attach

```mermaid
sequenceDiagram
  participant CC as Claude Code
  participant S as Session process
  participant D as Service
  participant N as Session N
  CC->>S: node dist/cli.js session, with CLAUDE_CODE_SESSION_ID
  CC->>S: initialize
  S-->>CC: tools, instructions, capabilities claude/channel and claude/channel/permission
  S->>D: GET /status, version and protocol
  S->>D: POST /session {id, pid: parent process, project, config}
  D->>D: resolve id: alias#59; id with session.json#59; session of pid, or a wait of up to 10 s for the title of pid
  D->>N: configure, requestMode(approve)
  D-->>S: {number, displayName, owner}
  S->>D: POST /attach {id}
  D-->>S: {version, protocol}
  D->>N: onLine = the entry's writers
  D-->>S: the /attach stream ends: the service stopped
  S->>S: after 1 s, then twice as late after each failure, up to 30 s
  S->>D: GET /status, spawn when none runs, POST /session, POST /attach
```

Notes:

- With an invalid option, or in a run that is not interactive, the session process does not connect to the service, even at a permission request of Claude Code. For every call, it returns the option's error. In a run that is not interactive, the text of [flow 30](#30-a-run-that-is-not-interactive) is returned instead, also with an invalid option ([`startSession`](../src/session.ts)).
- For a session without a folder, the service creates the folder at `/session`, and answers `/attach`, `/call`, `/permission` and `/turn` with 409. After a 409 to a call, the session process registers again in `call` and repeats the call once ([`Service.openAgent`](../src/service.ts), [`ServiceLink.call`](../src/session.ts)).
- When the `/attach` stream ends, or a connection or a spawn fails, the session process drops the connection and connects again. So the channel works again without a tool call. A single timer is set for each attempt, so the delay doubles once per failed attempt. The session process stops retrying at another protocol version, the `ProtocolError`, and at a 403 of `/session` ([`ServiceLink.start`, `close`, `reconnect`, `open`](../src/session.ts), [`ServiceClient.ensureService`](../src/client.ts)).

Source: [`startSession`, `ServiceLink.open`](../src/session.ts), [`Service.onSession`, `onTitle`, `markUnattended`, `refuseUnattended`, `applyTitle`, `canonical`, `resolve`, `attachedSession`, `processSession`, `alias`, `rename`, `onAttach`](../src/service.ts).

---

## 19. A tool call with approval in the session group

```mermaid
sequenceDiagram
  participant CC as Claude Code
  participant S as Session process
  participant D as Service
  participant T as AgentTools
  participant N as Session N
  participant C as Core _hub
  participant O as Owner
  CC->>S: tools/call connect {target}
  S->>D: POST /call {id, tool: connect, input}
  D->>T: call, signal of the request
  T->>N: Actions.create, mode of the session
  N->>O: card in #35;G: I want to connect to bot X, as myself. /'approve N' or /'reject N'
  D-->>S: {progress: Action N waits for an approver until TIME.}
  S-->>CC: notifications/progress
  O->>C: /approve N in #35;G
  C->>N: newChatItems: Control.onMessage
  N->>T: perform: performConnect
  T->>C: apiSetContactCustomData @C {simplexMcpOwner: {session: ID}}
  N->>O: card edited: I connected to bot X, as myself. Approved by Alice.
  D-->>S: {result}
  S-->>CC: the result
```

Notes:

- Approvers in the session group are its active members with the role `admin` or `owner`, other than Claude and `User`, however they joined ([`Session.approves`, `isUser`](../src/hub.ts), [`Control.approvers`](../src/control.ts)).
- Without an approver in `#G`, the action is refused with the text of [API 4.4](api.md#44-tool-results-in-the-plugin).
- The session's ID is set as the owner of the connected chat ([`AgentTools.claim`, `performConnect`](../src/tools.ts)).

Source: [`Service.onCall`](../src/service.ts), the constructor of [`Session`](../src/hub.ts), [`AgentTools.connect`, `action`, `ownChat`](../src/tools.ts).

---

## 20. A prompt from the session group

```mermaid
sequenceDiagram
  participant O as Member
  participant C as Core _hub
  participant N as Session N
  participant D as Service
  participant S as Session process
  participant CC as Claude Code
  O->>C: message in #35;G, with a file
  C->>N: newChatItems: Session.onMessage
  alt one-line "/" text from a moderator, member or author
    N->>N: delivery = delivery then the reply
    N->>O: reply: Only admins and owners of this group can send / commands.
  else one-line "/" text
    N->>N: Control.onMessage: from User, dropped, else a command of the group, queued
  else another message
    N->>N: replyTo of a reply = toReplyTo of its quote
    N->>N: delivery = delivery then prompt: after the earlier messages of the session
    alt from User
      N->>N: nothing
    else a prompt
      opt no attachment, in the first 30 s after the hub opened
        N->>N: wait for an attachment until then
      end
      opt attached, with a file
        N->>C: apiReceiveFile FILE_ID ROOT/_sessions/ID/files/group/FILE_ID.EXT, relays approved
        alt rcvFileComplete within 10 minutes
          C->>N: rcvFileComplete: fileDone
        else rcvFileError, a failed receive, or 10 minutes
          N->>O: reply: The file of this message was not received: ERROR
        end
      end
      alt no attachment now
        N->>O: reply: Session N is not running.
      else attached
        N->>N: text = quote line of replyTo, a line break and the text, for a reply
        N->>N: pushed += (text, item), at most 20
        N->>D: onLine {prompt: {text, from, item, file?, replyTo?: {item?, from?}}}
        D->>S: the line on /attach
        S->>CC: notifications/claude/channel {content, meta: {from, item, file?, reply_to?, reply_to_from?}}
      end
    end
  end
```

Notes:

- Every message of a member other than `User` is a prompt, however the member joined, except a one-line `/` text. Claude answers a one-line `/` text of a moderator, member or author with `Only admins and owners of this group can send / commands.` From an admin or owner, a one-line `/` text is a command of the group. For one outside the group's requests, such as `/model sonnet`, the reply is `Unknown command.` ([`Session.onMessage`, `prompt`, `refusesCommand`, `approves`](../src/hub.ts), [`Control.ownerCommand`, `parseCommand`](../src/control.ts)).
- The session handles messages in arrival order. So a prompt is delivered after the file of an earlier prompt. The reply to a one-line `/` text of a moderator, member or author is posted after the earlier prompts ([`Session.onMessage`, `queue`](../src/hub.ts)).
- After a service start, a prompt that arrives before its session attaches again is held up to 30 s from the hub's open. So a prompt sent while the service was stopped is still delivered to the session ([`Session.deliver`, `Hub.open`](../src/hub.ts)).
- In a session started without the channel flag, Claude Code receives the notification and drops it.
- A reply reaches Claude after a quote line, `> ` and the type of a quoted message other than a text and the first line of its text, up to 200 characters with `…` when it is cut. `reply_to` is the quoted item's ID when the group has it, and `reply_to_from` its sender when the group knows it. The pushed prompt holds the quote line, so the channel tag of the reply matches it ([`Session.onMessage`, `deliver`](../src/hub.ts), [`toReplyTo`, `replyText`, `quoteLine`, `trimmed`](../src/messages.ts), [`channelNotification`](../src/session.ts)).

Source: [`Session.onMessage`, `prompt`, `deliver`, `receive`](../src/hub.ts), [`Service.onAttach`](../src/service.ts), [`startSession`, `channelNotification`](../src/session.ts).

---

## 21. A terminal prompt and the answer

```mermaid
sequenceDiagram
  participant P as Person
  participant CC as Claude Code
  participant HK as Turn hook
  participant T as Transcript
  participant D as Service
  participant N as Session N
  participant U as User
  participant C as Core _hub
  participant O as Owner
  P->>CC: prompt typed in the terminal
  CC->>HK: UserPromptSubmit {session_id, transcript_path, prompt_id, prompt}, in the background
  CC->>T: the prompt's entry, with origin human, after the synchronous UserPromptSubmit hooks
  loop up to 600 reads, 100 ms apart, until the entry of prompt_id is found
    HK->>T: read the last 1 MiB and twice the prompt's bytes, a missing file as empty
  end
  HK->>D: ensureService, POST /turn {id, pid, at, prompt, typed}
  D->>N: turn
  N->>N: end pending permissions created before at
  N->>N: no pushed prompt matched: turns += (at, null), unless at is below answeredAt
  N->>U: post(N, parts), when typed and not a "/" command
  U->>O: the prompt in #35;G, from User
  N->>C: apiSendMessages #35;G [{text: "", priority: -1}], live: the opening message, after User's post
  C->>O: the opening message, from Claude, with typing dots
  CC->>CC: turn ends
  CC->>HK: Stop {session_id, transcript_path, prompt_id, last_assistant_message, effort}
  CC->>T: the answer's entry, within about 100 ms
  loop up to 20 reads, 100 ms apart, until Claude's last entry is the answer
    HK->>T: read the last 1 MiB and twice the answer's bytes
  end
  opt the tail has no prompt entry of prompt_id
    HK->>T: read the last 4, 16 and 64 MiB, until one has it
  end
  HK->>D: ensureService, POST /turn {id, pid, at, answer, model, effort, usage}
  D->>N: turn
  N->>N: end pending permissions created before at
  N->>N: quote = the newest turn record before at#59; it and the older ones leave turns
  N->>N: a changed model or effort, when at is not older than that of the value taken last: description, session.json
  opt a known effort level changed
    N->>C: apiSendMessages #35;G [{text: "!- Effort changed to LEVEL!", priority: -1}]
  end
  N->>N: claim: no text of Claude streamed the answer, as without the display hook (flow 37)
  N->>N: available memory, and statfsSync of ROOT or its nearest existing parent
  N->>N: parts = withLine(parts(answer), "!- Done in USAGE · week: N% D.Dd · RAM SIZE free · disk SIZE free!")
  alt the opening message of the turn was posted
    N->>C: apiUpdateChatItem #35;G the opening message, the first part, live off, priority 1 when it is the only part
    N->>C: apiSendMessages #35;G the other parts, priority -1, the last priority 1
  else
    N->>C: apiGetChat #35;G last 1, when the quote came from the group and fits with the first character
    N->>C: apiSendMessages #35;G parts, priority -1, the last priority 1, the first quoting the quote unless it is the last item
    opt the core refuses the quote
      N->>C: apiSendMessages #35;G parts without the quote
    end
  end
  C->>O: the answer ending with the end line, from Claude, one alert
  N->>C: apiUpdateGroupProfile #35;G shortDescr MODEL · effort LEVEL, when it changed
```

Notes:

- `at` is `performance.timeOrigin` of the hook process, the hook's start time. In an answer, the hub quotes the newest prompt record whose hook started before the answer's hook. This record is quoted also when the request of the next prompt arrives first, and while the answer's request waits for the short description ([`turn`](../src/hook.ts), [`Session.turn`, `turnQuote`](../src/hub.ts)).
- `User` does not post a prompt that came from the group. The hub matches a pushed prompt to the terminal prompt in either case:
  - its item and its text are in a `<channel source="plugin:simplex:simplex" ... item="I" ...>` tag of the prompt;
  - its text is equal to the raw prompt, and it was pushed in the last 60 s.

  Matched prompts are removed from the pushed prompts, and the oldest of them becomes the item of the turn record ([`promptEcho`, `channelPrompt`, `Session.turn`, `pushedIn`](../src/hub.ts)).
- For an answer without an earlier turn record, the hub quotes the oldest pushed prompt not quoted yet that was pushed at or after the latest answer's hook start, and marks it quoted. An older prompt that no prompt request matched belongs to an earlier turn and is not quoted. The quoted prompt stays pushed, so the hub still matches it to a prompt request handled after the Stop request, and `User` does not post it ([`Session.turnQuote`](../src/hub.ts)).
- For an empty answer, the hub removes the turn record as for any other answer. It posts nothing, and fills the turn's opening message, when one is open, with the end line, live off and priority 1, the turn's alert ([`Session.turn`, `answer`](../src/hub.ts)).
- At a prompt that starts a turn, Claude posts the opening message: empty, live and silent. The hub keeps it before `User`'s post and sends it after that post, so a text or a step that arrives meanwhile waits for it. It replies to the member's prompt that the terminal prompt matched, when the quote fits and the group's last item, read at the send, is another item or can't be read; a prompt that is still the group's last item gets no quote. An answer posted as a new message follows the same rule ([`Session.promptQuote`](../src/hub.ts)). It is not posted for a prompt added to the running turn, a `/` command, a prompt that `User` does not post and that matched no pushed prompt, as Claude Code's own prompts, or a prompt whose hook started before the latest answer's hook. The turn's first post fills it: a text of Claude, a step's line, the answer's first part, or the end line of an empty answer, of a hook that started no earlier than the prompt's hook and before the next prompt's hook that starts a turn. When a group preference refuses that post, the text in its place fills the opening message. When the update fails for another reason, as after an admin deleted the opening message, the hub drops the opening message, logs the failure, updates it with `⏹️ Stopped`, and sends that post as a new message. That update fails without harm for a deleted message, and after a transient failure it ends the message's live state. An opening message that no post fills gets `⏹️ Stopped` at the first answer of a hook that started no earlier than the next prompt's hook that starts a turn, or than its own prompt's hook while no such prompt came, at the last detach, at the hub's stop, or 23 hours after its send by the wall clock ([`Session.openTurn`, `takeOpening`, `fill`, `closeOpenings`](../src/hub.ts)).
- The last part of a non-empty answer ends with the end line `!- Done in USAGE!` after a line break.
  - When the line does not fit in the last part, the last part's last N + 1 characters, N the line's length,
    move into a new last part before the line.
  - A posted last part has priority 1, the turn's alert, and the other parts priority -1.
    A last part that fills the opening message, or completes a streamed text, is an update with priority 1.
  - The chat list shows the answer, not the end line.
  - USAGE is the Stop hook's usage text, such as `2 min 51 s · 16K output tokens · 673K tokens in context`.
    Without it, the line has DURATION, the time from the newest turn record not added mid-turn to the Stop hook's start,
    as `duration` formats it, and the line is `!- Done!` without such a record.
  - The weekly usage of the newest report follows, as ` · week: 35% 2.3d`, with 2.3 of the week's 7 days passed,
    until the week resets ([flow 38](#38-the-status-line-command)).
  - Last come the free memory and the free disk of the data folder's volume on the service's machine,
    read when the Stop request is handled, as ` · RAM 12 GB free · disk 3.4 GB free❗️`,
    each followed by `❗️` below 5% of the memory or 5 GB of disk, inside the small-print span.

  Source:
  - [`Session.turn`, `answer`, `postAnswer`, `endLine`, `withLine`, `small`, `Hub.machine`](../src/hub.ts)
  - [`machineState`, `machineParts`](../src/status-line.ts)
  - [`duration`](../src/messages.ts)
- No turn record is made for a prompt request whose hook started before an answer that was already handled. So that prompt is not quoted in a later answer ([`Session.turn`](../src/hub.ts)).
- The UserPromptSubmit hook runs for every prompt of the session that queries the model, also for Claude Code's own prompts. It marks a prompt as typed only when the prompt's record in the transcript has the origin `human`. Task notifications, messages of other sessions and channel prompts have other origins. The record is the newest one whose text is the prompt: a user entry, or a `queued_command` attachment of a prompt that Claude Code added to a running turn. It is the entry with `prompt_id` as `promptId`, or a record after the first entry with that ID, tool results included, so a long turn whose first entry is out of the tail is found by its tool results. While a `queue-operation` `enqueue` entry with the prompt's text follows the record, the hook waits: the prompt is a later one with that text, still queued. Claude Code writes the entry only after the synchronous UserPromptSubmit hooks end, such as a slow hook in the user's settings, and it creates the transcript file with the session's first entry. So the hook reads the transcript up to 600 times, 100 ms apart, and it treats a missing file as empty. Until the entry with `prompt_id` is in the tail, the hook waits for it; at the last read it takes any record with the prompt's text, and without `prompt_id` it does so at once. Claude Code runs the hook of a person's prompt when it is submitted, and of its own prompts only when they are taken. So at the last read, the hook classifies a record still followed by such an `enqueue` entry by the record, and marks a typed one mid-turn: the queued prompt is the typed prompt itself, or a later prompt with the text of Claude Code's own prompt, as a repeated monitor event. When no record is written within the reads, an `enqueue` entry with the prompt's text after the entry with `prompt_id`, or anywhere without that entry, makes the prompt typed and mid-turn. Otherwise the prompt is typed when an entry with `prompt_id` has the origin `human` ([`promptReads`, `transcriptReadMs`, `turn`, `promptKind`, `findInTranscript`, `promptRecord`, `isPrompt`, `recordText`, `recordKind`](../src/hook.ts)).
- Claude Code adds a prompt that arrives during a turn to that turn, and gives its hook the running turn's prompt ID. The hook sends `midTurn: true` for a prompt whose record is not the entry with `prompt_id`. A mid-turn prompt ends no tool-use card. A prompt adds a turn record only when its hook started no earlier than the hook of the last answer handled (`answeredAt`), and a mid-turn prompt only when it also matched a pushed prompt. So the answer of the turn quotes the turn's prompt, or an owner's prompt added to the turn ([`Session.turn`](../src/hub.ts)).
- The hook sends `note`, a line about one of Claude Code's own prompts, and Claude posts it without a quote, silent.
  Source:
  - [`recordKind`, `noteOf`, `taskNote`, `limitStop`, `teammateFailure`, `teammateStop`, `peerName`](../src/hook.ts)
  - [`shortened`, `teammateStopLine`](../src/messages.ts)
  - [`Session.turn`](../src/hub.ts)

  These have no note:
  - a typed prompt;
  - a channel prompt;
  - a teammate's prompt without a failed idle notification;
  - another record without origin that is not scheduled.

  The line is cut to 200 characters and ends with `…`.
  A note that a group preference refuses is replaced by `Claude's note was not posted: ` and the preference's text.

  | Kind | Record | Line |
  |---|---|---|
  | task notification | origin `task-notification`, or a `queued_command` attachment without origin whose `commandMode` is `task-notification` | an emoji, the first line of `<summary>`, and `: ` with the first line of `<event>` when there is one, with entities decoded. The emoji is ✅ for `<status>` completed, ❌ for failed, ⏹️ for stopped or killed, and without a status 📡 with an event or 🔔 without. Without a `<task-notification>` block: 🔔 and the first line. A summary `WHAT failed: …API error: REASON (error type rate_limit…` gets `⛔ WHAT stopped: REASON` |
  | message of another session | origin `peer` | `✉️ Message from NAME: ` and the first line of `body` |
  | message of a teammate | no origin, a `<teammate-message teammate_id="NAME" ...>` tag after `Another Claude session sent a message` | nothing: the teammate's own hook sends it (flow 45). A failed idle notification: `⛔ Teammate "NAME" stopped: ` and the first line of its `failureReason` |
  | subagent report | origin `peer` with `handback` | `📋 Report from subagent NAME: ` and the first line of `handbackReportText`, or of `body` |
  | scheduled prompt | no origin, `turnOrigin` `scheduled` | `⏰ Scheduled prompt: ` and the first line |
  | automatic prompt | origin `auto-continuation` | `🔄 Automatic prompt: ` and the first line |
  | another kind | another origin | `⚙️ Claude Code: ` and the first line |
- These terminal prompts are not posted ([`Session.turn`](../src/hub.ts)):
  - a prompt with `typed: false`, such as a notification of a background task. A request without `typed`, from an older plugin, is posted as typed;
  - a blank prompt, which Claude Code sends for a prompt with images only;
  - a prompt made only of this plugin's channel tags, as after the pushed prompts were lost in a service restart;
  - a one-line `/` command, such as `/compact`.
- An answer and a terminal prompt are posted in parts. Each part is the longest run of whole characters that fits in one message, as `send` measures it, and the first part of an answer is measured with its quote. The hub searches each part among the next 15602 characters. No command reply is posted to a part that `User` posts and that starts with `/` ([`Session.turn`, `answer`, `postRefusal`, `textParts`](../src/hub.ts), [`fitsMessage`](../src/tools.ts), [`Control.onMessage`](../src/control.ts)).
- When the core refuses the quote of an answer with `invalidQuote` or `chatItemNotFound`, as for a deleted prompt, Claude posts the answer without the quote. It does the same when the core refuses the message with the quote as too large, with `largeMsg`. Claude also posts these replies without the quote in the same cases ([`Session.post`, `isRefusedQuote`](../src/hub.ts)):
  - `Session N is not running.`
  - `The file of this message was not received: ERROR`
  - the reply to a one-line `/` text of a moderator, member or author
  - the opening message of a turn
- When the core refuses an answer or a terminal prompt with `feature not allowed NAME`, Claude posts a text in its place, and the turn goes on ([`Session.turn`, `answer`, `postRefusal`, `notAllowedForUser`](../src/hub.ts)). NAME is, for example, `SimpleX links` for a SimpleX link while that preference is off. A prompt of `User` is also refused while the preference is on only for roles above that of `User`. The texts are:
  - for an answer, `Claude's answer was not posted: NAME are off in the group of this session; its owners can turn them on in the group's preferences.`, quoting the turn's prompt as the answer would, with the end line on its next line and priority 1. When the answer's first part would fill the turn's opening message, this text fills it in place of a post, or `⏹️ Stopped` does, without the end line, when that update fails too;
  - for a terminal prompt, `User's prompt was not posted: NAME are not allowed for User in the group of this session; its owners can allow them in the group's preferences.`
- The hook cuts a prompt or an answer over 250,000 characters at that length and appends `…`, so that the request fits within the socket's limit of 1 MiB ([`maxText`, `cut`](../src/hook.ts)).
- A card of a tool use that started after the hook stays pending, because the hook's start time `at` is earlier than the card's creation ([`turn`](../src/hook.ts), [`Session.endPermissions`](../src/hub.ts)).
- The Stop hook sends the model of its answer and the usage of its turn ([`answerReads`, `transcriptReadMs`, `transcriptTailBytes`, `usageTailBytes`, `syntheticModel`, `turn`, `answerRecord`, `findInTranscript`, `readTail`, `lastAnswer`, `turnUsage`, `usageOf`, `tokenCount`](../src/hook.ts)):
  - The model is the `message.model` of Claude's last entry in the transcript, an entry of type `assistant` without `isSidechain`. It is taken once the text of that entry is equal to the answer.
  - Only the end of the transcript is read, 1 MiB plus twice the answer's size in bytes. The hook reads it up to 20 times, 100 ms apart, as Claude Code writes the transcript every 100 ms.
  - No model and no usage are sent for the model `<synthetic>`, for an answer without text, for an empty `transcript_path` or an unreadable transcript, and when the answer's entry is not written within the reads.
  - The usage runs from the turn's first entry, the first user entry with the hook's `prompt_id` that is not a tool result, to the answer. When the tail of the answer's read lacks that entry, the hook reads the last 4, 16 and 64 MiB, until one has it. It sums the output tokens of the distinct responses of the main conversation after that entry, and takes the context tokens of the answer's response. No usage is sent without `prompt_id`, for an answer without `message.usage` or `timestamp`, and when the entry is not in the last 64 MiB.
- PostModelSwitch sends `{id, pid, at, model, switched: true}`, with `effort` when the hook's input has it ([`turn`](../src/hook.ts)). When the model differs from the shown one, Claude posts `!- Model changed to MODEL!`, silent, and the hub writes the model to `session.json` and updates the short description ([`Session.turn`](../src/hub.ts)).
- A known effort level that changes, from the Stop hook, a tool hook or the status line command, gets `!- Effort changed to LEVEL!`, silent, before the other posts of its request. Once the status line command reports, only its level counts ([flow 38](#38-the-status-line-command)). The first model and the first effort level of a session get no line.
- An answer's model equal to the shown model without a final `[1m]` keeps the shown model, as the transcript names the 1M context variant without that suffix, so the first answer after a start with `X[1m]` changes no description.
- The hub takes a model or an effort level only from a request whose `at` is not older than the `at` of the value it took last. It keeps the two times apart, one for the model and one for the effort level. The model of a `/title` comes with the `at` of its SessionStart hook, so a hook that started during the wait of a held title keeps its model ([flow 27](#27-clear---continue-and-resume-in-one-session)). A request without `at` counts as the current time. So when a Stop request that waited for its transcript entry arrives after a later PostModelSwitch request, the model of the switch stays ([`Session.newer`](../src/hub.ts)).
- For a Stop request with a changed model or effort, the hub posts the answer before it updates the short description. So the prompt of a request handled meanwhile is posted after the answer. The description is updated also when a post fails ([`Session.turn`](../src/hub.ts)).
- A turn hook starts the service when none runs. It repeats a turn refused with 409 up to 15 times, 1 s apart, which is longer than the 10 s wait of a held title. It prints `{}` and logs errors on its stderr ([`turn`](../src/hook.ts)). Claude Code gives a hook without `timeout` 600 s, more than the 60 s of a prompt's reads, the 2 minutes of a compaction's reads of [flow 35](#35-a-summary-of-the-sessions-context) and the 15 s of repeats.

Source: the `UserPromptSubmit`, `Stop` and `PostModelSwitch` entries of [`hooks`](../hooks/hooks.json), [`Session.turn`, `turnQuote`, `answer`, `postRefusal`, `post`, `textParts`](../src/hub.ts), [`User.post`](../src/user.ts).

---

## 22. A tool use approved in the session group

```mermaid
sequenceDiagram
  participant CC as Claude Code
  participant S as Session process
  participant D as Service
  participant N as Session N
  participant O as Owner
  CC->>S: notifications/claude/channel/permission_request {request_id, tool_name, description, input_preview}
  CC->>CC: the terminal dialog stays open
  S->>D: POST /permission {id, requestId, toolName, description, inputPreview}
  D->>N: permission
  N->>O: card in #35;G: I want to use `Bash`: `DESCRIPTION`, preview, /'approve N', /'approve N all' or /'reject N'
  O->>N: /approve N
  N->>N: performing
  N->>D: onLine {permission: {requestId, behavior: allow}}
  D->>S: the line on /attach
  S->>CC: notifications/claude/channel/permission {request_id, behavior: allow}
  N->>N: done, removed
  N->>O: card edited: ... Approved by Alice.
```

Notes:

- On `/reject N`, the session pushes `deny`, and the card ends with `Rejected by NAME.` ([`Session.permission`](../src/hub.ts)).
- The first answer, in the terminal or in the group, applies. The last line of a card that is still pending becomes `Ended.` at an answer, or at a prompt that is not mid-turn, whose hook started after the card was created, and when the last attachment of the session ends. A prompt that Claude Code adds to the running turn ends no card ([`Session.turn`, `endPermissions`](../src/hub.ts), [`Service.onAttach`](../src/service.ts), [`cardText`](../src/control.ts)).
- The input preview is cut to fit the card ([`Control.refusal`, `fittedLines`](../src/control.ts)).
- The card is posted in mode `requests` also for a session in mode `host` ([`Session.permission`](../src/hub.ts)).
- `/approve N all` also approves the tool for the rest of the session, see [flow 34](#34-a-tool-approved-for-the-rest-of-a-session).

Source: the notification handler of [`startSession`](../src/session.ts), [`ServiceLink.permission`](../src/session.ts), the `POST /permission` route of [`Service.routes`](../src/service.ts), [`Session.permission`](../src/hub.ts), [`requestLines`](../src/control.ts).

---

## 23. Mode `host` for a session

```mermaid
sequenceDiagram
  participant S as Session process
  participant D as Service
  participant N as Session N
  participant O as Owner
  S->>D: POST /session {config: {approve: host}}
  D->>N: requestMode(host): requested = host
  alt the group has no approver
    O->>N: joins #35;G as an admin or owner, or gets one of these roles: membership event, Control.onEvent, announceRights, askMode
  end
  N->>O: card in #35;G: I want to run in mode host ... /'approve N' or /'reject N'
  O->>N: /approve N
  N->>N: perform: setMode(host), mode host in the custom data of #35;G
  N->>O: card edited: I run in mode host ... Approved by Alice.
  S->>D: POST /session {config: {approve: requests}}
  D->>N: requestMode(requests): a pending mode card ends with Ended.#59; at once, mode requests in the custom data of #35;G
```

Notes:

- At most one `mode` card is pending at a time. After a card is rejected or expires, the request is forgotten until the next `/session` ([`Session.askMode`](../src/hub.ts)).
- When a card is rejected, the hub sets `hostDeclined` in `session.json`. While it is set, no card is posted for a `/session` request of `host`, also after a service restart. It is cleared at a `/session` with `requests` (the constructor of [`Session`](../src/hub.ts), [`Session.requestMode`, `askMode`, `declineHost`](../src/hub.ts)).
- When the session opens, the approved mode is read from the custom data of `#G`, and is `requests` when none is stored. No mode is stored in `session.json` (the constructor of [`Session`](../src/hub.ts), [`Session.setMode`](../src/hub.ts)).
- An idle session is closed also while a `mode` card is pending ([`Session.busy`](../src/hub.ts)).
- The session process marks the action tools for Claude Code's confirmation by the option read at its own start, before the owner decides ([`startSession`](../src/session.ts)).

Source: [`Session.requestMode`, `askMode`, `setMode`, `declineHost`, `store`, `Hub.onEvent`](../src/hub.ts), [`AgentTools.perform`](../src/tools.ts).

---

## 24. `/give`

```mermaid
sequenceDiagram
  participant O as Owner
  participant K as Control of session 1
  participant T as AgentTools of session 1
  participant C as Core _hub
  O->>K: /give @4 2 in the group of session 1
  K->>T: agentChat @4: a chat of session 1
  K->>K: session 2 has an ID
  K->>T: giveChat @4 ID2
  T->>C: apiSetContactCustomData @4 {simplexMcpOwner: {session: ID2}}
  K->>K: pending actions of @4 with a card rejected by Alice
  K->>O: Gave bot X (@4) to session 2.
```

Source: [`Control.give`](../src/control.ts), [`AgentTools.giveChat`](../src/tools.ts), [`Hub.sessionId`](../src/hub.ts).

---

## 25. `reset-owners`

```mermaid
sequenceDiagram
  participant P as Person
  participant R as reset-owners
  participant D as Service
  participant M as MainGroup
  participant N as Sessions
  participant O as Owner
  P->>R: npx -y @simplex-chat/mcp@VERSION reset-owners in a terminal
  R->>D: POST /reset-owners
  D->>M: replace, also while owners exist
  M->>O: the Main group deleted for all its members
  M->>M: a new Main group with a link
  Note over M,N: the session groups and the roles of their members stay as they are
  D-->>R: {link}
  alt on a terminal
    R-->>P: "Claude Control" was replaced. Join the new one in the SimpleX app. The link works once:, QR code, link
  else without a terminal, as by Claude's tools
    R-->>P: "Claude Control" was replaced. Run npx -y @simplex-chat/mcp@VERSION link in a terminal to see the link to the new one.
  end
```

Notes:

- VERSION is the plugin's version, so that the command runs the service's version ([`linkCommand`, `resetCommand`](../src/owner.ts)).
- `reset-owners` replaces the group at once, also while owners exist, without their approval. On a terminal, it prints the new link with a QR code. Without a terminal, it names the `link` command instead, so the link is never in Claude's context ([`resetOwnersText`, `resetOwners`](../src/owner.ts), [`Hub.resetOwners`](../src/hub.ts)).
- The members who joined the session groups from the old Main group stay there with their roles and the rights of those roles ([`Session.approves`](../src/hub.ts)).

Source: [`MainGroup.replace`](../src/main-group.ts).

---

## 26. Idle close, idle stop and a newer version

```mermaid
sequenceDiagram
  participant S as Session process
  participant D as Service
  participant N as Session N
  participant S2 as Session process of a newer plugin
  S->>D: the /attach stream ends with Claude Code
  D->>N: onLine = undefined, endPermissions, endLive: steps, opening messages and texts ended
  D->>D: idle timer, 10 min
  D->>N: no call, no action in memory: entry closed, open false
  D->>D: no entry: stop timer, 10 min
  D->>D: stop: actions cancelled, cards edited, cores closed, lock released
  S2->>D: GET /status: version lower than its own
  S2->>D: POST /stop
  S2->>D: spawn a service of its version
```

Notes:

- The service cancels the stop timer when it creates an entry for a call or an attachment ([`Service.entry`](../src/service.ts)).
- A service of a higher version is kept. When the service speaks another protocol version, clients fail with `Restart Claude Code to update the SimpleX plugin.` ([`ServiceClient.ensureService`](../src/client.ts)).

Source: [`Service.shutdown`, `onAttach`, `scheduleIdle`, `scheduleStop`](../src/service.ts), [`Hub.stop`](../src/hub.ts).

---

## 27. `/clear`, `--continue` and `/resume` in one session

Claude Code keeps the session server's `CLAUDE_CODE_SESSION_ID` from its spawn. After `/clear` and `/resume`, it gives the hooks a new `session_id`. With `--continue`, it may spawn the server with a startup ID other than the resumed one. The hooks send `CLAUDE_PID`, and the session server sends its parent process. Both are the same Claude Code process.

```mermaid
sequenceDiagram
  participant CC as Claude Code, process P
  participant S as Session process
  participant HK as Hooks
  participant D as Service
  participant N as Session of A
  Note over CC,N: /clear in session A, the server attached as A
  CC->>HK: SessionStart {session_id: B, source: clear}, CLAUDE_PID P
  HK->>D: POST /title {id: B, pid: P}
  D->>D: B unknown#59; entry A has pid P and is attached: alias B to A, in A's session.json
  D->>N: rename, model
  HK->>D: POST /turn {id: B, pid: P, answer}
  D->>N: turn, posted in A's group
  Note over CC,N: claude --continue: the server spawned with startup ID X, the resumed session R
  CC->>S: CLAUDE_CODE_SESSION_ID X
  S->>D: POST /session {id: X, pid: P}
  D->>D: X unknown, no folder: wait up to 10 s for a /title of P
  CC->>HK: SessionStart {session_id: R, source: resume}, CLAUDE_PID P
  HK->>D: POST /title {id: R, pid: P}
  D->>D: the session of R opened, the title of P recorded
  D->>D: the wait of X ends: alias X to R
  D-->>S: {number of R}
  S->>D: POST /attach {id: X}: the entry of R
  Note over CC,N: /resume R2 in session A, R2 with its own session.json
  CC->>HK: SessionStart {session_id: R2, source: resume}, CLAUDE_PID P
  HK->>D: POST /title {id: R2, pid: P}
  D->>D: R2 has session.json#59; entry A has pid P and is attached: A, without an alias
  HK->>D: POST /turn {id: R2, pid: P, answer}
  D->>N: turn, posted in A's group
  Note over CC,N: later, claude --resume R2 in process Q
  S->>D: POST /session {id: R2, pid: Q}
  D-->>S: {number of R2}: its own group and chats
  Note over CC,N: the title of a new ID F before the server of P registers, as with --fork-session or /clear during a re-attach
  HK->>D: POST /title {id: F, pid: P}
  D->>D: F unknown, no session of P: title of P = F#59; the title is held
  D-->>HK: the reply
  S->>D: POST /session {id: A, pid: P}
  D->>D: A has session.json: A#59; the held title resumes: entry A has pid P: alias F to A
  D->>N: rename, model
```

Notes:

- The service maps a process to the session of its session server while the server is attached, and for 10 s after it detached. It maps a process to the session of its title for 10 s. So a new Claude Code process with a reused PID later starts its own session ([`Service.processSession`](../src/service.ts)).
- The service gives an alias only to an ID without `session.json`. A hook of an ID with `session.json` goes to the session attached from its process, without an alias, or else to its own session. A session server with such an ID registers its own session ([`Service.resolve`](../src/service.ts)).
- The service answers a title of a new ID from a process without a known session at once, and holds the title. It applies the title when the session server of that process registers, or after 10 s without one. In the second case, the service opens a session of its own for the title's ID. So after `/clear` during the re-attach of a session server after a service start, and after `--fork-session` in either order, the new ID is joined to the session that the server registers ([`Service.onSession`, `onTitle`, `markUnattended`, `refuseUnattended`, `applyTitle`, `processEvent`](../src/service.ts)).
- While the Claude Code process of a session's last `/session` runs, by its start time, the service refuses `/session`, `/title`, `/ask` and `/turn` of another process for that session with 423 and the PID of the running process. So the session start of a second `claude --continue` or `claude --resume` of the session shows the refusal, its tools return it, and its hooks post nothing. Of two processes that register at once, one is refused. The refused process is mapped to the session for 60 s, longer than the 30 s between registrations of its server, so after `--fork-session` of the session, the held title of the fork's ID, and a title after `/clear` in the refused process, are joined to the session and refused, and no session is opened for those IDs. Its session server registers again at most 30 s apart, and its first registration after the first process ended is served. The recorded process and its start time are kept in `session.json`, so it keeps the session across a service restart. Claude posts `!- ▶️ Claude Code started (process PID).!` when another process than the recorded one registers with a start time read, and `!- ⏹️ Claude Code ended (process PID).!` when the recorded process ends, read for 10 s after its last detach, or at the registration of the next process ([`Service.refuseOtherProcess`, `onSession`, `noteExit`, `entry`](../src/service.ts), [`ServiceLink.start`, `reconnect`](../src/session.ts), [`Session.postNote`](../src/hub.ts)).
- When a session is created for an ID, the existing aliases of that ID are written to its first `session.json` ([`Service.openAgent`](../src/service.ts)).
- Turn hooks of an ID whose title is held get 409, and repeat the turn as in [flow 21](#21-a-terminal-prompt-and-the-answer) ([`turnAttempts`](../src/hook.ts)).
- A second title of a process whose title is held is held too. So after two `/clear` within the wait, both new IDs are joined to the session that the server registers. At a stop, the service saves the held title requests in `ROOT/titles.json`, each with its `at`, and at its next start it takes them as new titles ([`Service.start`, `shutdown`, `onTitle`](../src/service.ts)).
- Aliases are read from `session.json` at the service's start, so the service routes later hooks and calls with B or X to the same session (the constructor of [`Service`](../src/service.ts), [`Service.alias`](../src/service.ts)).
- Without `CLAUDE_PID`, before Claude Code 2.1.214, a new session server waits the 10 s and then registers its own ID.

Source: [`sessionStart`, `turn`, `claudePid`](../src/hook.ts), [`startSession`](../src/session.ts), [`Service.onSession` to `alias`](../src/service.ts).

---

## 28. A member joins the Main group and a session's group, and a person is added to it

```mermaid
sequenceDiagram
  participant A as Owner Alice
  participant B as Bob
  participant G as Carol
  participant C as Core _hub
  participant M as MainGroup
  participant N as Session N
  A->>B: a group link of #35;M, or an invitation of a contact
  B->>C: joins #35;M
  C->>M: connectedToGroupMember, or joinedGroupMember by the hub's link
  M->>C: apiListMembers #35;M: Bob a current member
  M->>B: Bob joined. They can join the group of any Claude Code session here, prompt Claude and approve its actions.
  B->>M: /join N in #35;M
  M->>N: Hub.join: role admin, or owner for an owner of #35;M
  N->>C: apiAddMemberViaGroup #35;G via #35;M, role admin
  M->>B: Sent you an invitation to "N · NAME".
  B->>C: joins #35;G
  C->>N: joinedGroupMember: Control.onEvent, announceRights, askMode
  N->>B: Bob is an admin and can send prompts to Claude and the group's commands, and approve tool use. You can change role to observer to stop it: /'observer #35;G ID'
  A->>G: a group link of #35;G with role member, or an invitation of a contact with a role
  G->>C: joins #35;G
  C->>N: connectedToGroupMember: Control.onEvent, announceRights, askMode
  N->>B: Carol is a member and can send prompts to Claude ... You can change role to observer to stop it: /'observer #35;G ID'
  G->>C: a message in #35;G, /pending, /!ls
  C->>N: newChatItems: Session.onMessage, a prompt of Carol
  N->>G: to /pending: Only admins and owners of this group can send / commands.
  N->>G: to /!ls: Only admins and owners of this group can send / commands.
  A->>C: Carol's role set to admin in the app
  C->>N: memberRole: Control.onEvent, announceRights, askMode
  N->>A: Carol is an admin and can send prompts to Claude and the group's commands, and approve tool use. You can change role to observer to stop it: /'observer #35;G ID'
  A->>N: /observer #35;G ID of Carol
  N->>C: apiSetMembersRole #35;G [ID] observer, apiListMembers #35;G
  N->>A: Carol is an observer and can't send messages.
  Note over G,C: Carol's app refuses to send as an observer
  Note over A,N: Bob leaves #35;M, is removed from it, or gets another role there
  C->>M: leftMember, deletedMember or memberRole in #35;M
  M->>C: apiListMembers #35;M#59; the session groups stay as they are
```

Notes:

- A member's rights depend on the member's role in the session group, not on the way the member joined or on the member's role in the Main group. Admins and owners approve and send the group's `/` commands. The session groups stay as they are at changes in the Main group ([`Session.invite`, `approves`](../src/hub.ts), [`MainGroup.handleEvent`](../src/main-group.ts)).
- With `/join N`, a member of the Main group gets an invitation as an admin, and an owner of the Main group as an owner ([`Hub.join`](../src/hub.ts)).
- When a member of the group changes a member's role, the core raises `memberRole`, and Claude posts the new rights. For a role change by Claude, as with `/observer`, the core raises no event, and Claude states the observer's rights in its reply to `/observer` ([`Session.announceRights`](../src/hub.ts), [`Control.setObserver`, `rightsText`](../src/control.ts)).
- `/observer #G ID` is accepted from a sender whose role is admin or owner and not below the member's role, as SimpleX requires for a role change. Only a current member's role changes ([`Control.setObserver`](../src/control.ts), [`memberCurrentOrPending`](../src/tools.ts)):
  - For a member with the status `pending_approval` or `pending_review`, Claude replies `NAME's role can't be changed.`
  - `No member ID in this group.` is the reply for a member who is neither current nor pending, such as an invited member who has not joined.

  After the role change, the members are read again. So the standing approvals that the new observer gave are not counted while that member is not an admin or owner. They stay in the chat's custom data and are counted again when the member becomes one again ([`Control.standingApprover`](../src/control.ts)).
- Claude finds the joiner of the Main group's post among the refreshed members, because in `connectedToGroupMember` the member's status is the one before the connection. The post is made only for a human joiner ([`MainGroup.handleEvent`](../src/main-group.ts)).
- Claude posts nothing when `User` joins a session group or when its role changes ([`Session.announceRights`, `isUser`](../src/hub.ts)).
- One post is made for each join. For each connection, the core raises one of two events:
  - `joinedGroupMember` for a member who joined through the hub, by its invitation or link;
  - `connectedToGroupMember` for a member whom another member added.

  The end-to-end test counts one post for each join in both groups ([test/e2e/service.test.ts](../test/e2e/service.test.ts)).
- A person added to the group directly has the rights of the role that the adding member set, as a member from the Main group has the rights of its role ([`Session.prompt`, `approves`](../src/hub.ts)).
- Claude answers `/join N` from a member of the group of session N with `You are a member of "N · NAME".` ([`Hub.join`](../src/hub.ts)).
- At a reset of the owners, the session groups and their members stay as they are ([flow 25](#25-reset-owners)).

Source: [`MainGroup.command`, `handleEvent`](../src/main-group.ts), [`Session.invite`, `announceRights`, `Hub.join`, `onEvent`](../src/hub.ts), [`Control.setObserver`, `canSend`, `rightsText`](../src/control.ts).

---

## 29. `reply`

```mermaid
sequenceDiagram
  participant CC as Claude Code
  participant T as AgentTools
  participant N as Session N
  participant C as Core _hub
  participant A as Owner Alice
  CC->>T: reply {file, text}
  T->>T: the file checked, and its message with the caption and the preview by fitsMessage
  T-->>CC: too long: text: too long for a message with this TYPE#59; shorten it.
  T->>C: apiSendMessages #35;G with the file, its caption and its preview
  alt the group's preference for files and media allows the files of Claude's role
    C-->>T: the sent item
    T-->>CC: {item}
  else it does not
    C-->>T: error: feature not allowed Files and media
    T-->>CC: Files and media are off in the group of this session#59; its owners can turn them on in the group's preferences.
  end
  A->>C: the group's preferences changed in the app
  N->>C: a later profile update of #35;G, for the model or the name: apiGetChat #35;G count 0
  N->>C: apiUpdateGroupProfile #35;G, the current profile with Claude's fields changed
```

Notes:

- `reply` creates no action and posts no card, in both modes. It is not an action tool, so Claude Code does not ask before it either ([`AgentTools.reply`, `sendFile`, `replyTool`](../src/tools.ts)).
- The core checks the preference at the send, by the sender's role. Only owners change the preference.
- At each profile update of `#G`, Claude sends the whole profile. It starts each update from the group's current profile in the chat database, and changes only the name, the short description and the commands. So the owners' preferences are kept ([`Control.load`, `rename`, `describe`, `updateProfile`, `updateGroupProfile`, `changeGroupProfile`](../src/control.ts)).

Source: [`AgentTools.reply`, `sendFile`, `call`](../src/tools.ts), the `replyChat` of the [`Session`](../src/hub.ts) constructor, [`updateGroupProfile`, `changeGroupProfile`](../src/control.ts).

---

## 30. A run that is not interactive

```mermaid
sequenceDiagram
  participant CC as Claude Code, claude -p
  participant HK as Hooks
  participant S as Session process
  participant D as Service
  Note over CC,D: claude -p or the Agent SDK: CLAUDE_CODE_ENTRYPOINT sdk-cli, sdk-ts or sdk-py for the hooks and the server
  CC->>HK: SessionStart, UserPromptSubmit, Stop
  HK-->>CC: {}, without a request
  CC->>S: tools/call
  S-->>CC: This Claude Code run is not interactive, so it has no SimpleX group ...
  Note over CC,D: claude -p from a command of a VS Code session: entrypoint claude-vscode#59; the hooks get ATTENDED 0 and CLAUDE_PID P, the server ATTENDED 1 and the parent process P
  CC->>HK: SessionStart
  HK->>D: ensureService, POST /title {id, pid: P, project, config, unattended: true}
  D->>D: marks of 10 s ago and older removed#59; P marked#59; a /session of P waiting for its title ends its wait
  HK-->>CC: {}
  S->>D: POST /session {id, pid: P}, before or after the mark
  D-->>S: 403
  CC->>S: tools/call
  S-->>CC: This Claude Code run is not interactive, so it has no SimpleX group ...
  CC->>HK: UserPromptSubmit, Stop
  HK-->>CC: {}, without a request
```

Notes:

- Claude Code sets `CLAUDE_CODE_ENTRYPOINT` for its hooks and its MCP servers. The value is `sdk-cli` for `claude -p`, and `cli` for an interactive session. The Agent SDK sets `sdk-ts` or `sdk-py`. Claude Code keeps an entrypoint already in the environment, except `cli`. So a `claude -p` run started by a command of a VS Code or desktop-app session keeps `claude-vscode` or `claude-desktop`.
- For its hooks, Claude Code sets `CLAUDE_CODE_SESSION_ATTENDED` to `1` or `0`, and to `0` for a run nobody attends. Its MCP servers get the variable only from the environment of the command that started Claude Code. In the run recorded with Claude Code 2.1.319 in [`claude-p-runs.jsonl`](../test/unit/claude-p-runs.jsonl), the hooks got `0` and a `CLAUDE_PID` equal to the server's parent process. The server got the parent session's `1` and `CLAUDE_PID`.
- The service checks the mark before and after the wait of `/session` for the title of its process. So the session server is refused whether its `/session` arrives before or after the hook's mark. A mark is valid for 10 s, and after that it is removed at the next mark ([`Service.onSession`, `markUnattended`, `refuseUnattended`](../src/service.ts)).
- A refused server answers every call with that text, relays no permission request and does not register again ([`ServiceLink.connect`, `start`, `permission`, `call`, `open`](../src/session.ts)).
- A hook without `CLAUDE_PID` sends no mark. A failed mark is logged as `SimpleX MCP session start` ([`markUnattended`](../src/hook.ts)).

Source: [`unattendedEntrypoints`, `interactiveEntrypoint`, `interactive`](../src/config.ts), [`sessionStart`, `turn`](../src/hook.ts), [`Service.onTitle`, `markUnattended`, `refuseUnattended`](../src/service.ts), [`startSession`](../src/session.ts).

---

## 31. A prompt of Claude Code

```mermaid
sequenceDiagram
  participant CC as Claude Code
  participant HK as UserPromptSubmit hook
  participant T as Transcript
  participant D as Service
  participant N as Session N
  participant O as Owner
  Note over CC,O: at a turn's start
  CC->>HK: {prompt_id of the new turn, prompt: a task notification}
  CC->>T: the prompt's entry, origin task-notification
  HK->>T: the entry with prompt_id whose text is the prompt
  HK->>D: POST /turn {prompt, typed: false, note}
  D->>N: end tool-use cards created before at#59; turns += (at, null), unless at is below answeredAt
  N->>O: Claude: ✅ Background command "Build" completed (exit code 0)
  Note over CC,O: during the turn
  CC->>HK: {prompt_id of the running turn, prompt: a task notification}
  CC->>T: a queued_command attachment with the prompt and its origin
  HK->>T: the attachment after the entry with prompt_id
  HK->>D: POST /turn {prompt, typed: false, note, midTurn: true}
  D->>N: cards stay pending, and a turn record needs a matched pushed prompt
  N->>O: Claude: ❌ Background command "Lint" failed with exit code 1
  CC->>D: Stop hook: POST /turn {answer}
  N->>O: Claude: the answer, without a quote, ending with !- Done in DURATION!, important
```

Notes:

- The note is posted before the answer of its turn, in the order in which the hooks' requests arrive. The UserPromptSubmit hook of a turn starts before its Stop hook ([`Session.turn`](../src/hub.ts)).
- A mid-turn prompt ends no tool-use card. A prompt adds a turn record only when its hook started no earlier than the hook of the last answer handled (`answeredAt`), and a mid-turn prompt only when it also matched a pushed prompt, an owner's prompt from the group. So the answer quotes the turn's prompt, or an owner's prompt added to the turn ([`Session.turn`, `turnQuote`](../src/hub.ts)).
- A person's prompt typed during a turn runs its hook at once. Its record is written later, as a `queued_command` attachment when Claude Code adds it to the running turn, or as the entry of the next turn. `User` posts it as typed and mid-turn. For the entry of the next turn, the hook also sends that entry's time as `takenAt`, and the hub adds a turn record at that time, so a goal's reminder of the answer before it is not sent, also when that turn ends with Esc ([`promptRecord`, `recordKind`](../src/hook.ts), [`Session.turn`](../src/hub.ts)).

Source:
- [`promptKind`, `promptRecord` to `peerName`, `decoded`, `stringOf`](../src/hook.ts)
- [`firstLine`, `shortened`](../src/messages.ts)
- [`Session.turn`](../src/hub.ts)

---

## 32. The steps of a turn

```mermaid
sequenceDiagram
  participant CC as Claude Code
  participant HK as Tool hooks, async
  participant D as Service
  participant N as Session N
  participant C as Core _hub
  participant O as Owner
  CC->>HK: PreToolUse {tool_use_id, tool_name: Bash, tool_input: {command, description}, cwd}
  HK->>D: POST /turn {id, pid, at, effort, step: {id, text: "💻 Run the tests"}}
  D->>N: turn, the step's id not finished
  N->>N: steps += the step, with a timer of 10 s
  opt no end within 10 s
    N->>C: apiSendMessages #35;G [{text, priority: -1}], live
    C->>O: Claude: 💻 Run the tests, live, silent
  end
  CC->>HK: PostToolUse {tool_use_id, duration_ms: 2018}
  HK->>D: POST /turn {step: {id, text: "!- 💻 Run the tests 2.0 s!", end: true}}
  D->>N: turn, steps -= id, the timer cleared
  alt the line was sent live
    N->>C: apiUpdateChatItem #35;G item, the final text, live off
    C->>O: the line updated, without an edited mark
  else
    N->>C: apiSendMessages #35;G [{the final text, priority: -1}]
    C->>O: Claude: 💻 Run the tests 2.0 s, silent
  end
  CC->>D: Stop hook: POST /turn {answer}
  N->>N: endSteps(at), each step started before at and still without an end
  N->>C: apiUpdateChatItem #35;G item, or apiSendMessages without a line, the step's own text, live off
  N->>C: apiSendMessages #35;G the answer's parts, the last ending with "!- Done in DURATION!" with priority 1, the others with priority -1, unless a text of Claude streamed it (flow 37)
```

Notes:

- The tool hooks send a step for each tool use of the main conversation, with the text of [API 4.8](api.md#48-plugin-options-files-and-hook-output), and nothing for a tool use of a subagent or of this plugin, or without `tool_use_id` or `tool_name` ([`turn`, `stepOf`, `stepText`, `displayPath`](../src/hook.ts), [`duration`](../src/messages.ts)). The hook processes load only the hook's modules: the CLI imports the server, the service and the session server when it runs them ([`main`](../src/cli.ts)).
- The hooks run in parallel processes, so the end of a step can arrive before its start: in a recorded `claude -p` run, the two hooks of `false` started 58 ms apart. The hub posts an end without a known step as a silent message and keeps its ID among the finished IDs. For the start that arrives later, the hub finds the ID there, removes it and posts nothing ([`Session.step`](../src/hub.ts)).
- Claude Code runs no end hook for a tool use refused at approval. At an answer or a prompt that is not mid-turn, the hub updates each line still live whose hook started before that request's hook, with its own text and live off, and keeps its ID among the finished IDs; at the last detach and at the hub's stop, it updates every line still live. The hub then posts nothing for the step's later end. A prompt added to the running turn leaves the lines live ([`Session.turn`, `endSteps`, `Hub.stop`](../src/hub.ts), [`Service.onAttach`](../src/service.ts)).
- At those ends, a step without a line yet is posted with its own text, live off ([`Session.endStep`](../src/hub.ts)).
- The hub keeps the IDs of the last 100 finished steps, the oldest dropped first ([`maxFinished`, `Session.remember`](../src/hub.ts)).
- SimpleX allows edits of a message for 24 hours, and a step can wait longer, as for an approval. So 23 hours after the send of its start, by the wall clock, the hub updates a line still live with its own text and live off, without keeping its ID among the finished IDs; the step's later end is posted as a new silent line. For a line that fills the turn's opening message, that send is the opening message's. Timers run on the monotonic clock, which stops while the computer sleeps, so the hub checks the ages every minute while a step, an opening message or a text is live, and before each step. A computer that sleeps through the whole hour from 23 to 24 hours after a start leaves that line live ([`liveLineMs`, `stepCheckMs`, `Session.step`, `endStep`, `expireLive`, `watchLive`](../src/hub.ts)).
- A line sent after its step's start counts those 23 hours from the start.
- A start that a group preference refuses is replaced by `Claude's note was not posted: ` and the preference's text, once, and the hub posts nothing at its end. A start that fails for another reason is logged, and the hub posts nothing at its end. A failed update of a line is logged, and the hub posts nothing more for that step ([`Session.startLine`, `endStep`](../src/hub.ts)).
- A line posted at its step's end that a group preference refuses is replaced the same way, once.
- The hub keeps every started update of a line in one promise, so its stop waits for the updates that the end of the steps at the last detach started before the core closes ([`Session.finalizing`, `endSteps`, `endStep`](../src/hub.ts)).
- The steps and the finished IDs are kept in memory. When the service stops during a step, the hub's stop updates its line with its own text; after a crash, the line stays live. The step's end reaches the next service and is posted as a new silent line ([`Hub.stop`](../src/hub.ts)).
- The tool hooks send `effort` as the other turn hooks do; the hub takes it by the hook's start time, as in [flow 21](#21-a-terminal-prompt-and-the-answer).
- An app without silent messages alerts for each line when it is posted. An update of a live message sends no SMP notification.
- The hub sends a step's line after the text work queued before the step's request, so the line follows the texts whose batches arrived first. A step's line that is the turn's first post fills the turn's opening message ([flow 37](#37-the-texts-of-a-turn)).
- The hub sends a step's line at its end, or 10 s after its start without an end ([`stepPostMs`](../src/hub.ts)).
  The lines of steps that run at once follow the order of their ends.
- A batch of Claude's text whose hook started after a step's start, arriving before the step's end,
  first queues the step's live line.
  So the line precedes that text whatever the delay of the end hook ([`Session.showSteps`, `showStep`](../src/hub.ts)).

Source: [`turn`, `stepOf`, `stepText`, `displayPath`](../src/hook.ts), [`duration`](../src/messages.ts), [`Session.turn`, `endPermissions`, `endSteps`, `answer`, `step`, `startLine`, `endStep`, `expireLive`, `remember`](../src/hub.ts), [`Service.onAttach`](../src/service.ts).

---

## 33. A reaction in the session group

```mermaid
sequenceDiagram
  participant O as Member
  participant C as Core _hub
  participant N as Session N
  participant D as Service
  participant S as Session process
  participant CC as Claude Code
  O->>C: 👍 to a message in #35;G
  C->>N: chatItemReaction: Session.onReaction
  alt removed, from an observer, a relay or User, or to an item that is not a message
    N->>N: nothing
  else not one of the apps' eight emoji, replied before for this member and message, or to the reply below
    N->>N: nothing
  else not one of the apps' eight emoji
    N->>N: refusedReactions += (member, message)
    N->>N: delivery = delivery then the reply, after the earlier messages of the session
    N->>O: reply to the reacted message: This reaction is not supported.
  else one of the apps' eight emoji
    N->>N: replyTo = toReplyTo of the reacted item, with its file name for an empty text
    N->>N: delivery = delivery then prompt: after the earlier messages of the session
    opt no attachment, in the first 30 s after the hub opened
      N->>N: wait for an attachment until then
    end
    alt no attachment now
      N->>O: reply to the reacted message: Session N is not running.
    else attached
      N->>N: text = quote line of replyTo, a line break and 👍
      N->>N: pushed += (text, the reacted item), at most 20
      N->>D: onLine {prompt: {text, from, item, replyTo: {item, from?}}}, item the reacted message's ID
      D->>S: the line on /attach
      S->>CC: notifications/claude/channel {content, meta: {from, item, reply_to, reply_to_from?}}
    end
  end
  CC->>D: UserPromptSubmit hook: POST /turn {prompt}, the channel tag matched
  N->>O: Claude: the opening message, quoting the reacted message
  CC->>D: Stop hook: POST /turn {answer}
  N->>O: Claude: the answer in the opening message, ending with the end line
```

Notes:

- A reaction with one of the apps' eight emoji, of a member whose role sends, other than `User`, is a prompt. The core accepts the reactions of observers, and the hub ignores them. A reaction in the Main group reaches no session ([`Session.onReaction`, `prompt`, `Hub.onEvent`](../src/hub.ts), [`canSend`](../src/control.ts)).
- A reaction is never a command or an approval. A 👍 to a tool-use card leaves the card pending, and reaches Claude as a prompt.
- The apps send and show eight emoji: 👍 👎 😀 😂 😢 ❤ 🚀 ✅. Any other reaction, such as `❤️` with U+FE0F, a newer emoji, a text or another type, reaches no session, and Claude replies `This reaction is not supported.` to the reacted message. The reply is posted once for each member and reacted message while the service runs, also when the member removes the reaction and adds it again, and never for a reaction to this reply ([`reactionEmoji`, `unsupportedReaction`, `Session.refusedReactions`, `onReaction`, `refuseReaction`](../src/hub.ts)).
- The reacted message is quoted by the rule of a reply's quote, with the item's file name for an empty text, such as `> video: ride.mp4`, and Claude's answer without its end line. Its file is not received ([`Session.onReaction`, `deliver`, `withoutEndLine`](../src/hub.ts), [`toReplyTo`, `replyText`, `quoteLine`, `trimmed`](../src/messages.ts)).
- The opening message of the turn, which the answer fills, quotes the reacted message, Claude's own messages included, unless the reacted message is still the group's last item. An answer posted at Stop as a new message quotes it by the same rule ([`Session.openTurn`, `postAnswer`, `promptQuote`, `quoteOf`](../src/hub.ts)).
- Each of this plugin's channel tags in a turn's prompt matches one pushed prompt. So two equal reactions to one message are quoted in their own turns ([`Session.pushedIn`](../src/hub.ts)).
- Owners turn reactions off with the group's preference "Message reactions", and the core then emits no `chatItemReaction`.

Source: [`Session.onReaction`, `prompt`, `refuseReaction`, `deliver`, `openTurn`, `answer`, `Hub.onEvent`](../src/hub.ts), [`channelNotification`](../src/session.ts).

---

## 34. A tool approved for the rest of a session

```mermaid
sequenceDiagram
  participant CC as Claude Code
  participant S as Session process
  participant D as Service
  participant N as Session N
  participant O as Owner
  CC->>S: notifications/claude/channel/permission_request {request_id, tool_name: Bash, description, input_preview}
  S->>D: POST /permission
  D->>N: permission, Bash not approved
  N->>O: card: I want to use Bash, /'approve 5', /'approve 5 all' or /'reject 5'
  O->>N: /approve 5 all
  N->>N: toolApprovals: Bash by Alice, logged
  N->>D: onLine {tools: [{tool: Bash, approvedBy: Alice}]}
  D->>S: the line on /attach, kept as the list of that attachment
  N->>D: onLine {permission: {requestId, behavior: allow}}
  D->>S: the line on /attach
  S->>CC: notifications/claude/channel/permission allow
  N->>O: card edited: Approved by Alice.
  N->>O: reply: Approved Bash for the rest of this session by Alice. /'revoke Bash'
  CC->>S: PreToolUse hook of type mcp_tool: tools/call pre_tool_use {tool: Bash}
  S-->>CC: allow
  CC->>CC: the next Bash use runs without a prompt, unless Claude Code's own rules ask
```

A use that Claude Code asks for by its own rules:

```mermaid
sequenceDiagram
  participant CC as Claude Code
  participant S as Session process
  participant D as Service
  participant N as Session N
  participant O as Owner
  CC->>S: PreToolUse hook: tools/call pre_tool_use {tool: Bash}
  S-->>CC: allow
  CC->>CC: the command writes to .bashrc, a protected path: the permission flow
  CC->>S: notifications/claude/channel/permission_request {request_id, tool_name: Bash, ...}
  S->>D: POST /permission
  D->>N: permission, Bash approved
  N->>O: card with the line: Bash is approved for this session, and Claude Code still asks for this use. /'approve 6' or /'reject 6'
```

Notes:

- Claude Code re-checks a call that a PreToolUse hook allows. A deny rule refuses it, and an ask rule, a safety check such as a write to a protected path, plan mode or the auto mode classifier sends it through the permission flow, which relays the prompt as a card. With Claude Code before 2.1.299, a hook's `allow` also ran writes in plan mode.
- One tap approves its own card only. Other pending cards of the tool stay pending.
- An approval counts while its approver is an admin or owner of the group. After a membership event, the hub sends the approved tools before the rights post; after `/observer`, `Control` sends them after it reads the members again.
- `/revoke TOOL` removes an approval, and the session gets the new list. `/list` shows the approved tools after the chats.
- The approvals belong to the Claude Code process of the session. A session server answers from the list of its current attachment only. When it drops the attachment after a failed call and attaches again, the hub sends it the approved tools, which it keeps. The approvals are dropped when `/session` comes from another process and when the session closes. The service tells processes apart by their ID and their start time, read on Linux, macOS and Windows; a `/session` whose start time is unknown counts as another process. While two processes have the session attached, only the attachments of the process of the last `/session` get the approved tools; the others get `{tools: []}`. The approvals also end when the session's group is lost, found at an event or at a load, and the session server gets `{tools: []}`.
- The approvals are kept in memory, so a service restart drops them.
- The terminal shows nothing at the approval, and Claude Code's `/permissions` doesn't list it.
- While the plugin's MCP server is not connected, Claude Code reports `MCP server 'plugin:simplex:simplex' not connected` as a non-blocking PreToolUse hook error at each tool use, and the tool use goes on.

Source: [`Control.ownerCommand`, `approveTool`, `revokeTool`, `approvedTools`, `endToolApprovals`, `load`, `lose`, `requestLines`, `commandsLine`, `ownerRequest`](../src/control.ts), [`Session.permission`, `onLine`, `sendTools`, `endToolApprovals`, `Hub.onEvent`](../src/hub.ts), [`Service.onSession`, `onAttach`, `scheduleIdle`, `processStart`](../src/service.ts), [`startSession`, `ServiceLink.open`, `ServiceLink.approvedBy`, `hookOutput`](../src/session.ts), [`hooks/hooks.json`](../hooks/hooks.json).

---

## 35. A summary of the session's context

```mermaid
sequenceDiagram
  participant CC as Claude Code
  participant HK as PostCompact hook
  participant SS as SessionStart hook
  participant T as Transcript
  participant D as Service
  participant N as Session N
  participant O as Owner
  CC->>CC: the context is full, or idle, or /compact: Claude Code summarises the conversation
  CC->>SS: SessionStart {source: compact, model}
  SS->>D: POST /title without model
  CC->>HK: PostCompact {trigger, compact_summary}, agent_id for a subagent since 2.1.323
  HK->>D: POST /turn {compacted: true}, without agent_id: the session's goal is added to its next reminder
  CC->>T: compact_boundary {timestamp, compactMetadata}, at once, or with the next request's records during a turn
  HK->>T: the tail of 4 MiB, every second, up to 120 times
  HK->>D: POST /turn {note}
  N->>O: Claude: ⚙️ Context summarised automatically: 968K → 35K tokens
```

Notes:

- Claude Code runs the PostCompact hooks after each compaction of the session's conversation and of its subagents' conversations, with `trigger` `auto` or `manual`. Since Claude Code 2.1.323 a subagent's input has `agent_id`, and the hook sends nothing for it ([`eventFields`, `compactionNote`](../src/hook.ts)).
- The boundary is the last entry of type `system` and subtype `compact_boundary` without `isSidechain`, whose `timestamp` is no earlier than 60 s before the hook started and no later than 5 s after it. Claude Code creates it before it runs the PostCompact hooks. It writes the boundary of a compaction during a turn to the transcript with the records of the next request, a few seconds later, and the boundary of `/compact` and of an idle session at once. A subagent's boundary is written to the subagent's own transcript, so before 2.1.323 the hook reads for 2 minutes and sends nothing for a subagent's compaction. The upper bound keeps such a hook from taking the boundary of a compaction of the session's conversation that ends during its reads. A tail is decoded only when its bytes contain `"compact_boundary"` ([`recentBoundary`, `boundaryMarker`, `compactionAge`, `compactionSkew`](../src/hook.ts)).
- The note is `⚙️ Context summarised `, then `on request` for `trigger` `manual` and `automatically` otherwise, then `: PRE → POST tokens` from `preTokens` and `postTokens` of the boundary's `compactMetadata`, in the compact notation of `Intl.NumberFormat`. Claude posts it silent and without a quote, as the notes of [flow 31](#31-a-prompt-of-claude-code). Without a note the hook sends no request after `compacted` ([`compactionNote`, `tokenCount`](../src/hook.ts), [`Session.turn`](../src/hub.ts), [flow 44](#44-a-goal-in-the-session-group)).
- After a compaction Claude Code runs the SessionStart hooks with `source: compact` and the model of the compacted conversation, which is a subagent's model for a subagent's compaction. The SessionStart hook sends `/title` without the model then, so the group's description keeps the session's model ([`sessionStart`](../src/hook.ts)).

Source: [`sessionStart`, `turn`, `eventFields`, `compactionNote`, `recentBoundary`, `findInTranscript`, `readTail`](../src/hook.ts), the `PostCompact` entry of [`hooks`](../hooks/hooks.json).

---

## 36. The board of sessions

```mermaid
sequenceDiagram
  participant CC as Claude Code
  participant R as record, global config, transcript
  participant S as Session process
  participant K as SessionStart hook
  participant D as Service
  participant N as Session N
  participant G as Session group
  participant M as MainGroup
  participant C as Core _hub
  participant O as Owner
  S->>D: POST /session {id, pid, project, config, record, globalConfig, configDir}
  K->>D: POST /title {..., transcript}
  D->>N: project, record, globalConfig, configDir, transcript
  CC->>R: status busy; oauthAccount; goal_status, away_summary, ai-title
  D->>N: every 2 s: readRecord, the session attached
  N->>R: read status; the config when it changed; the transcript's new lines; the last API error of each transcript
  N->>G: account, goal or recap changed: short description and description
  D->>M: showBoard: each session's message, by number
  M->>C: no message of N, an owner in the group: apiSendMessages #35;M, priority -1
  M->>C: no summary: apiSendMessages #35;M "1 session 🟢", priority -1
  M->>C: apiSetGroupCustomData #35;M {simplexMcpMain: true, simplexMcpBoard}
  CC->>R: status waiting, a permission dialog
  CC->>S: permission_request
  S->>D: POST /permission
  D->>M: showBoard: 🟠 N · NAME: waiting for you, 1 approval
  M->>C: apiUpdateChatItem #35;M the message of N, priority 0 at a new emoji, as new at ⛔️, 🟠, ⏱️, 🔴 or ⚪
  M->>C: 1 s later: apiUpdateChatItem #35;M the summary, priority -1, as new
  C->>O: both moved to the end, unread; a notification for the message of N
  Note over D,M: another edit: as new only after a message that is not of the board
  M->>C: apiGetChat #35;M after the message, one more item than the board has
  M->>C: apiUpdateChatItem #35;M the message, in place at the end of the board
  Note over D,M: an edit refused, as 30 hours after the post or the last move
  M->>C: apiDeleteChatItems #35;M the old item, broadcast
  M->>C: apiSendMessages #35;M the message again, priority -1, and the items saved
  Note over D,M: Claude Code ends; 23 hours after the message's post or last move
  M->>C: apiDeleteChatItems #35;M the message of the stopped session, broadcast
```

Notes:

- The session process sends the absolute paths of Claude Code's record of its parent process, `CLAUDE_CONFIG_DIR` or `~/.claude`, then `sessions/PID.json`, and of Claude Code's global config, `CLAUDE_CONFIG_DIR` or `~`, then `.claude.json`. The SessionStart hook sends the transcript's path. The service keeps them in the session ([`startSession`](../src/session.ts), [`sessionStart`](../src/hook.ts), [`Service.onSession`, `applyTitle`](../src/service.ts)).
- The summary is edited as new in each render that posts or moves a session's message, 1 s after them,
  so it stays the last message of the board:
  the core gives moves within one second the same time and orders them by item ID;
  an invitation or a reply follows it until the next such render
  ([`MainGroup.showBoard`, `renderSummary`](../src/main-group.ts)).
- A session's message is moved by an edit as new at a new emoji `⛔️`, `🟠`, `⏱️`, `🔴` or `⚪`, and at any edit once a message
  that is not of the board follows it; otherwise it is edited in place, so the board at the end keeps its order.
  The hub reads what follows by `apiGetChat` after the message, as the core sends no event of the hub's own posts
  ([`MainGroup.renderEntry`, `mustMove`](../src/main-group.ts), [`followedByOthers`](../src/messages.ts)).
- Claude Code writes `status` in its record at each change of its state: `busy` while a query runs or delegated work is active, `waiting` while a dialog or another request waits for the person, `idle` otherwise, and `shell` in place of `idle` while a background Bash task runs, a monitor of a command included. The hub also reads `idle` as `shell` while a monitor of a WebSocket that Claude started runs ([flow 44](#44-a-goal-in-the-session-group)). Claude Code writes the file in place, so a read can find it half written; the hub then keeps the last status. The hub opens the record without blocking and reads only a regular file, and a render waits at most 1 s for a read; a slower read keeps the last status ([`Session.readRecord`, `recordStatus`](../src/hub.ts)).
- Every pending card counts, whatever the status: a subagent's tool-use card has no dialog in the terminal, so the status stays `busy` while it waits. A card answered in the terminal stays, and counts, until the turn ends ([`Session.state`](../src/hub.ts)).
- A usage limit follows the cards, until its reset
  ([`Session.readLimit`, `reachedLimit`, `sessionLimit`](../src/hub.ts)):
  Claude's, from the last assistant entry of the lead's transcript, precedes the status;
  else the earliest of the live agents' limits precedes every status except `waiting`.
- When the session process detaches, the session's permissions end and its message shows `⚪ N · NAME: stopped`. At the service's stop, the hub renders the board once more, with every session stopped, before it waits for the cancelled cards ([`Hub.stop`](../src/hub.ts)).
- The first messages wait for an owner, so they follow the greeting. The items and their times are kept in the Main group's custom data, so a new service edits the same messages. A reset of the owners creates a new Main group, which gets its own board once an owner joins ([`MainGroup.showBoard`, `saveBoard`, `replace`](../src/main-group.ts)).
- SimpleX allows its sender to edit a message and to delete it for everyone for 30 hours after its time,
  in a group without edits allowed
  (`memberEditTimeLimit`, `senderEditTimeLimit` in [`Messages.hs`](../../../src/Simplex/Chat/Messages.hs)),
  and an edit as new sets that time again; an edit in place does not.
  So a message of the board is edited as new 23 hours after its post or last move, by the wall clock,
  also without a change.
  A message whose edit is refused is deleted for everyone and posted again,
  and a stopped session's message is deleted 23 hours after its post or last move;
  a refused deletion is logged ([`MainGroup.renderEntry`, `mustMove`](../src/main-group.ts)).
- The core sends an edit as new with an SMP notification unless its priority is -1,
  and an edit in place only when it raises the priority to 1
  (`updateHasNotification` in [`Protocol.hs`](../../../src/Simplex/Chat/Protocol.hs)).
  So of the board's edits only that of a session's message at a new emoji notifies, and not one between 🟢 and 🤖;
  at the end of the board, only one at `⛔️`, `🟠`, `⏱️`, `🔴` or `⚪`.
  The board's posts carry `priority: -1`; an app without silent messages alerts for them.

Source: [`Hub.showSessions`, `Hub.sessionsText`, `Session.readRecord`, `Session.stateLine`](../src/hub.ts), [`MainGroup.showList`](../src/main-group.ts).

---

## 37. The texts of a turn

```mermaid
sequenceDiagram
  participant O as Owner
  participant C as Core _hub
  participant N as Session N
  participant D as Service
  participant HK as Turn hooks, async
  participant DH as Display hook, sync
  participant CC as Claude Code
  O->>C: a prompt in #35;G
  Note over O,CC: flow 20 delivers it to Claude Code
  CC->>HK: UserPromptSubmit
  HK->>D: POST /turn {id, pid, at: 0, prompt}
  D->>N: turn: the steps and texts started before 0 ended, the opening messages without an end bounded at 0
  N->>C: apiGetChat #35;G last 1
  N->>C: apiSendMessages #35;G [{text: "", priority: -1}], live, quoting the prompt unless it is the last item
  C->>O: the opening message, from Claude, with typing dots
  CC->>DH: MessageDisplay {message_id: m1, index: 0, final: false, delta: "I'll read the hook first.\n"}
  DH->>D: POST /turn {id, pid, at: 5, text: {message: m1, index: 0, final: false, delta}}
  D->>N: turn: addBatch queued
  D-->>DH: 200, without waiting for the posts
  DH-->>CC: {}, the terminal shows the line
  N->>C: apiUpdateChatItem #35;G the opening message, the line, live
  CC->>DH: MessageDisplay {message_id: m1, index: 1, final: false, delta: "Then the tests.\n"}
  N->>N: a timer for the update, 3 s after the last send
  CC->>HK: PreToolUse
  HK->>D: POST /turn {at: 6, step}
  N->>C: apiSendMessages #35;G [{text: "📖 Read src/hook.ts", priority: -1}], live, after the queued text work
  CC->>DH: MessageDisplay {message_id: m1, index: 2, final: true, delta: ""}
  N->>N: the timer cleared, m1 complete, a timer to end it 10 s later
  N->>C: apiUpdateChatItem #35;G the opening message, the whole text of m1, live
  CC->>DH: MessageDisplay {message_id: m2, index: 0, final: true, delta: the answer}
  N->>C: apiUpdateChatItem #35;G the opening message, the whole text of m1, live off
  N->>C: apiSendMessages #35;G [{text: the answer, priority: -1}], live
  N->>N: m2 complete, a timer to end it 10 s later
  CC->>HK: Stop {last_assistant_message}
  HK->>D: POST /turn {at: 11, answer}
  N->>N: claim: m2, the newest text started after 0 and before 11, starts the answer
  N->>C: apiUpdateChatItem #35;G m2's message, the answer and "!- Done in 11 s!", live off, priority 1
  C->>O: the answer ending with the end line in small print, without an edited mark
```

Notes:

- Claude Code runs the display hook for each batch of Claude's text in the main conversation: whole lines, at most every 100 ms, and a last batch with `final: true`, which may end within a line. In the terminal, Claude Code shows each batch only after the hook returns. The hook waits at most 1 s for the service, starts none and makes no retry, and Claude Code gives it 2 s. In `claude -p` and Agent SDK runs, the hook runs once per message with the whole text, and the service answers 409, because such runs have no session ([`display`](../src/display.ts), [`postToService`](../src/service-request.ts)).
- `Session.turn` queues a batch and returns, so the service answers before the posts. One queue holds the text work and the step starts, so the texts and the steps' lines are posted in the order their requests arrive ([`Session.text`, `queueLive`, `step`](../src/hub.ts)).
- A step's line joins that queue at the step's end, 10 s after its start, or at a later text's batch
  ([`Session.showStep`](../src/hub.ts)).
- The hub appends a text's batches in index order, and posts the text from its first part that is not blank, live and silent. The turn's first post fills the opening message ([flow 21](#21-a-terminal-prompt-and-the-answer)). The hub updates a live text at most once per 3 s. At its final batch, it updates the text at once with its whole text, still live. It finalizes the text, live off, 10 s later, before the next step or the first batch of the next text, or at Stop with the end line when the text is the answer's message. So the answer's message ends without an edited mark. A text whose first batch's hook started before the latest answer's hook is dropped, and so are the later batches of an ended text ([`textEndMs`, `Session.addBatch`, `completeText`, `endComplete`, `showText`, `step`](../src/hub.ts)).
- Each part of a text is measured as a part of an answer without a quote. When a text outgrows one message, the hub finalizes its message with the part that fits, and continues the rest in a new live message ([`Session.showText`, `textParts`](../src/hub.ts)).
- At Stop, the hub first claims the answer, and then ends the live texts whose first batch's hook started before the Stop hook. The claimed text is the newest one, live or among the last 20 ended that have a message or were refused, whose first batch's hook started after the turn's start and before the Stop hook, when its text, trimmed, starts the trimmed answer. The rest of the answer after the text's finished parts, with the end line, then completes that text's message. A text that ended before Stop gets the end line in an edit, with an edited mark. Without such a text, the hub posts the answer with the end line as in [flow 21](#21-a-terminal-prompt-and-the-answer) ([`Session.endTexts`, `claim`, `endText`, `endPart`, `answer`, `withLine`](../src/hub.ts)).
- At a prompt that starts a turn, the hub finalizes the live texts whose first batch's hook started before the prompt's hook with their text. At the last detach and at the hub's stop, it finalizes every live text. It also finalizes a live text 23 hours after the send of its message by the wall clock, as after an interruption with Esc and no prompt for a day; for a text in the opening message, that send is the opening message's ([`Session.turn`, `endLive`, `expireLive`](../src/hub.ts)).
- When the core refuses a text's post or update with `feature not allowed NAME`, Claude posts `Claude's text was not posted: NAME are off in the group of this session; its owners can turn them on in the group's preferences.` once for that text. When the refused post would fill the turn's opening message, this text fills it in place of a post. The text's message, when one was posted, keeps the text accepted last. The text ends at once, also when it outgrows a message, the hub drops its later batches, and an update scheduled before its end is skipped. At Stop, the claim finds such a text as for any other text, and then posts nothing more of the answer, so the group gets one refusal ([`Session.updateText`, `startLine`, `refuseText`, `claim`](../src/hub.ts)).
- The texts and the opening messages are kept in the service's memory. After a service restart during a text, its message stays live, its later batches show nothing, and the answer is posted at Stop.

Source: [`hooks.json`](../hooks/hooks.json), [`display`](../src/display.ts), [`postToService`](../src/service-request.ts), [`Session.turn`, `text`, `addBatch`, `completeText`, `endComplete`, `showText`, `updateText`, `endText`, `endTexts`, `claim`, `answer`](../src/hub.ts).

---

## 38. The status line command

```mermaid
sequenceDiagram
  participant S as Service
  participant F as ROOT/status-line.js
  participant CC as Claude Code
  participant SL as Status line command
  participant HM as Hooks module
  participant SS as Session server
  participant N as Session N
  participant C as Core _hub
  participant O as Owner
  CC->>HM: session.measure, changed has rateLimits
  HM->>SS: session_measure {week}, not awaited
  SS->>S: POST /turn {id, pid, at of the call, limits: {week}}, again after each connect
  S->>N: turn: limits kept when at is not older than that of the limits kept
  S->>F: at each start: import of its own dist/status-line.js, through status-line.js.tmp
  Note over CC: statusLine: node "${SIMPLEX_MCP_HOME:-$HOME/.simplex-mcp}/status-line.js"
  CC->>SL: the input on stdin, after a response, a change of the effort level or the reset of a window
  SL->>SL: available memory, and statfs of ROOT or its nearest existing parent
  SL->>CC: Opus 5.5 · effort high · 67% context · 5 h: 34% · week: 61% · RAM 12 GB free · disk 7.3 GB free
  SL->>S: POST /turn {id, pid, at, effort, limits, statusLine: true}, waiting at most 1 s, without the memory and disk
  S->>N: turn
  N->>N: statusLineReports = true, and limits kept when at is not older than that of the limits kept
  opt a known effort level changed
    N->>C: apiSendMessages #35;G [{text: "!- Effort changed to high!", priority: -1}]
    C->>O: the line, silent
  end
  Note over N: the next end line and the board's messages of the account have "week: 61% 2.3d"
```

Notes:

- Claude Code passes the plan's usage to two places:
  - the `session.measure` hook of a hooks module, when a window moves a whole point, appears or leaves;
  - the status line command of the person's settings, which a plugin can't set.

  The module sends only the weekly window, which the hub shows
  ([`hooks/usage.ts`](../hooks/usage.ts), [`ServiceLink.measure`](../src/session.ts)).
- Claude Code refuses `${CLAUDE_PLUGIN_ROOT}` in a command that belongs to no plugin.
  The shell expands `${SIMPLEX_MCP_HOME:-$HOME/.simplex-mcp}` to the data folder of the machine or container,
  and the service of each version writes `status-line.js` there at its start,
  so one setting serves every container and every version
  ([`writeStatusLine`](../src/files.ts), [`Service.start`, `productionDeps`](../src/service.ts)).
- The command loads only Node modules, `paths.ts` and `service-request.ts`. It prints its line first, sends nothing without an effort level and a window, starts no service and makes no retry ([`statusLine`, `runStatusLine`](../src/status-line.ts), [`postToService`](../src/service-request.ts)).
- The line ends with the machine's available memory and the free disk of the data folder's volume, each followed by ❗️ when low: memory below 5% of the total, which a container's limit caps, or disk below 5 GB. The command does not send them: the service reads its own for the end line ([flow 21](#21-a-terminal-prompt-and-the-answer)) ([`machineState`, `machineParts`](../src/status-line.ts)).
- The hub keeps the limits in memory ([`Session.turn`, `endLine`](../src/hub.ts), [`weekParts`](../src/status-line.ts)):
  - after a restart of the service, the session server sends the module's last report again, with its time,
    when it connects;
  - without the module, the usage shows again at the next report of the status line;
  - a week whose `resetsAt` has passed is left out of the end line and the board,
    as Claude Code leaves it out of the input;
  - without the module and the setting, the end line has no plan's usage;
  - without the setting, an effort change shows at the next tool step or the end of the next turn.
- The hooks send the level of the turn, which is `xhigh` after `ultrathink` and can be a skill's or the prompt's own level, while the command sends the session's level. After the first request of the command, the hub takes the effort level only from the command, so the level of one turn posts no line ([`Session.turn`](../src/hub.ts)).
- Claude Code runs `status-line.js` also when no service could start in the data folder, so that folder must be writable only by the user.

Source:
- [`statusLine`, `limitParts`, `weekParts`, `runStatusLine`](../src/status-line.ts)
- [`writeStatusLine`](../src/files.ts)
- [`Session.turn`, `endLine`, `boardSession`](../src/hub.ts)
- [`hooks/usage.ts`](../hooks/usage.ts)

---

## 39. An edit and a live message in the session group

```mermaid
sequenceDiagram
  participant O as Member
  participant C as Core _hub
  participant N as Session N
  participant D as Service
  participant S as Session process
  participant CC as Claude Code
  O->>C: a message typed in live mode, first fragment
  C->>N: newChatItems, itemLive: Session.onMessage
  N->>N: liveItems[item] = the message, nothing passed
  O->>C: more fragments
  C->>N: chatItemUpdated, itemLive: Session.onUpdate
  N->>N: liveItems[item] = the message with its current text, nothing passed
  alt the message sent
    O->>C: the message sent
    C->>N: chatItemUpdated, live off: Session.onUpdate
    N->>N: liveItems -= item, pass: a new message
  else no final version, and the member's next message
    O->>C: the next message
    C->>N: newChatItems: Session.onMessage
    N->>N: passLive: liveItems -= item, pass at its current text, then the next message
  end
  N->>D: onLine {prompt: {text, from, item}}
  D->>S: the line on /attach
  S->>CC: notifications/claude/channel {content, meta: {from, item}}
  N->>N: prompted[item] = text, the newest 100
  O->>C: edits the message, or its final version arrives late
  C->>N: chatItemUpdated: Session.onUpdate
  alt a / command, the item not in prompted, or the same text
    N->>N: nothing
  else another text
    N->>N: delivery = delivery then prompt: after the earlier messages of the session
    N->>D: onLine {prompt: {text, from, item, replyTo?, edited: true}}
    D->>S: the line on /attach
    S->>CC: notifications/claude/channel {content, meta: {from, item, edited: "true"}}
    N->>N: prompted[item] = new text
  end
  CC->>D: UserPromptSubmit hook: POST /turn {prompt}, the channel tag matched
  N->>O: Claude: the opening message, quoting the edited message
```

Notes:

- Claude gets an edit as a new prompt with the same item, `edited="true"` in the channel tag, and the new text, after the quote line of a reply. The earlier version is in Claude's context ([`Session.onUpdate`, `deliver`](../src/hub.ts), [`channelNotification`, `channelInstructions`](../src/session.ts)).
- Only the edit of a message passed to Claude since the service started, among the newest 100, is passed, so an edit of `User`'s message or of a command passes nothing. An edit to a `/` command passes nothing, and gets no reply ([`maxPrompted`, `Session.prompted`, `onUpdate`, `bounded`](../src/hub.ts)).
- An update with the same text, such as a file's status, passes nothing. The core marks no update of a live message as an edit, and the hub tells its final version by `liveItems` ([`Session.liveItems`, `onMessage`, `onUpdate`](../src/hub.ts)).
- A live message that never gets its final version, as when the sender's app closes while they type, reaches Claude at its last text before that member's next message, and not before another member's. Its final version, when it arrives later, reaches Claude as an edit. The hub uses no timer ([`Session.passLive`, `keepLive`, `pass`](../src/hub.ts)).
- A live message deleted before it is sent passes nothing, unless the member sends another message first.
- A long message arrives as its start with `itemPartial`, and its text grows in updates.
  The hub keeps it as a live message, and passes it once, at the update without `itemPartial`
  ([`isLive`](../src/messages.ts)).
  When its rest never comes, it reaches Claude at its received text before that member's next message.

Source: [`Session.onMessage`, `onUpdate`, `pass`, `keepLive`, `passLive`, `replyTo`, `prompt`, `deliver`, `bounded`, `Hub.onEvent`](../src/hub.ts), [`channelNotification`](../src/session.ts).

---

## 40. A subagent and a workflow in the session group

```mermaid
sequenceDiagram
  participant L as lead
  participant A as subagent
  participant K as hook turn
  participant F as session folder
  participant D as Service
  participant N as Session N
  participant G as session group
  participant M as Main group
  L->>K: PreToolUse Agent: no step line
  A->>K: SubagentStart agent_id, agent_type
  K->>F: read subagents/agent-ID.meta.json
  K->>D: POST /turn agent {id, agent: {role subagent, type, description, toolUse, transcript}, start}
  D->>N: turn
  N->>G: live !- 🤖 TYPE · DESCRIPTION!, priority -1
  loop each tool use of A
    A->>K: PreToolUse, PostToolUse with agent_id
    K->>D: POST /turn agent {id, agent, step}
  end
  loop every 2 s, attached
    N->>F: last 256 KiB of agent-ID.jsonl: tokens
    N->>G: edit at a stall, priority -1, as new after a message not of the agents
    N->>M: the session's board message: 🤖 N agents working
  end
  L->>K: Stop last_assistant_message, while A works
  K->>D: POST /turn {answer}
  N->>G: the answer, then the edit of A's message with its current text, as new, priority -1
  A->>K: SubagentStop last_assistant_message
  K->>D: POST /turn agent {id, agent, stop}
  N->>G: edit at once, liveMessage false, priority -1, as new after such a message: ✅ M:SS · N steps · X tokens, result
  L->>K: UserPromptSubmit task notification, or PostToolUse Agent
  K->>D: POST /turn task {toolUse, status, tokens, steps, ms}, with its note, and alert for a stop line
  alt alert: the summary has an API error of type rate_limit
    N->>G: edit with ❌; the note !- ⛔ WHAT stopped: REASON!, priority 1
  else
    N->>G: edit with the figures; the note not posted
  end
  L->>K: PostToolUse Workflow {runId, workflowName, transcriptDir}
  K->>D: POST /turn workflow
  N->>G: live !- ⚙️ NAME · since HH:MM UTC!
  loop every 2 s
    N->>F: journal.jsonl appended lines; tokens of its working agents
    N->>M: the session's board message: ⚙️ NAME PHASE d/t
  end
  L->>K: the workflow's task notification
  N->>G: edit final, liveMessage false
```

Notes:

- Workflow agents and Claude Code's internal agents get no message.
  Their hooks find no record beside the transcript, or a record with a `taskKind` other than a teammate's,
  and send nothing ([`agentEvent`, `agentRole`](../src/hook.ts)).
  Teammates and named agents are in flow 45.
- The state is in memory.
  After a service restart, the messages keep their last edit, and an agent's next event posts a new message
  ([`Session.onAgent`](../src/hub.ts)).
  The last detach and the hub's stop end the live ones with ⏹️ ([`Session.endLive`](../src/hub.ts)).
  The hub's stop awaits the edits of every message, up to 10 s ([`Hub.stop`](../src/hub.ts)).
- An edit leaves a message in place while only the messages of the session's agents and workflows follow it,
  ended ones included, so they keep their order at the end of the group.
  Once another message follows it, an edit moves it to the end, unread, except an idle teammate's
  ([`Session.showCard`](../src/hub.ts), [`followedByOthers`](../src/messages.ts)).
- After each answer, the message of each working or stalled agent and running workflow is edited as new, without a read,
  so it shows below the answer; an idle teammate's stays in place ([`Session.moveCards`](../src/hub.ts)).

Source:
- [`agentEvent`, `agentChange`, `leadTask`, `taskOf`](../src/hook.ts)
- [`Agents`, `cardText`, `agentsLine`, `applyJournal`](../src/agents.ts)
- [`lastUsage`, `AppendedLines`](../src/claude-code.ts)
- [`Session.onAgents`, `readAgents`, `showCard`](../src/hub.ts)
- [`Session.moveCards`](../src/hub.ts)

---

## 41. A tool prompt of the PermissionRequest hook

```mermaid
sequenceDiagram
  participant CC as Claude Code
  participant HK as PermissionRequest hook
  participant D as Service
  participant N as Session N
  participant O as Owner
  alt a subagent's prompt
    CC->>HK: tool_name, tool_input, agent_id, agent_type, before the dialog
  else a prompt of the main conversation
    CC->>D: the channel's POST /permission, when the channel relays it (flow 22)
    CC->>HK: tool_name, tool_input, beside the dialog
  end
  HK->>D: POST /ask {id, pid, at, tool, description, preview, agent?, terminalOnly?}, stream held
  D->>N: ask
  alt main conversation, a channel request of the tool from 5 s before the hook's start, waited for up to 3 s
    N->>D: no decision
    D->>HK: {}
    HK->>CC: nothing; the channel's card answers
  else
    N->>O: card in #35;G
    O->>N: /approve N, or /reject N
    N->>D: allow, or deny: NAME rejected this in the SimpleX group.
    D->>HK: {decision}
    HK->>CC: hookSpecificOutput {hookEventName: PermissionRequest, decision}
    N->>O: card edited: ... Approved by NAME. or Rejected by NAME.
  end
```

Notes:

- A subagent's card starts ``Subagent `TYPE` asks to use `TOOL`: `DESCRIPTION` ``, and the main conversation's ``I want to use `TOOL`: `DESCRIPTION` ``; the line ends with `:` for an input without `description`. The preview follows: the command, the file path, or a line `FIELD: VALUE` per field ([`inputPreview`](../src/hook.ts), [`requestLines`](../src/control.ts)).
- A prompt of `Artifact`, or of `WebFetch` for a claude.ai artifact, in the main conversation gets a card ``I want to use `Artifact`, and Claude Code takes its approval only in its terminal:``, the preview and `Approve it there, or /'reject N' here.` Another request for it gets `Action N is approved only in Claude Code's terminal.` In a subagent, the hook returns at once, and Claude Code shows its dialog ([`askRequest`](../src/hook.ts), [`commandsLine`, `Control.ownerCommand`](../src/control.ts)).
- A card of the main conversation ends as a channel's card does, at an answer, at a prompt that is not mid-turn and at the last detach; the hook then exits without a decision, and the terminal's answer applies. A subagent's card ends only at its decision, its expiry, the end of the hook's stream or a stop of the service ([`Session.endPermissions`, `ask`](../src/hub.ts)).
- The hook prints nothing for the plugin's own tools. AskUserQuestion and ExitPlanMode get the cards of [flow 42](#42-claudes-question-a-plan-and-an-mcp-servers-link).

Source: [`ask`, `promptOf`, `inputPreview`](../src/hook.ts), [`Service.onAsk`, `streamed`](../src/service.ts), [`Session.ask`, `relayed`, `endPermissions`](../src/hub.ts), [`requestLines`, `commandsLine`](../src/control.ts).

---

## 42. Claude's question, a plan and an MCP server's link

```mermaid
sequenceDiagram
  participant CC as Claude Code
  participant HK as PermissionRequest or Elicitation hook
  participant D as Service
  participant N as Session N
  participant O as Owner
  CC->>HK: AskUserQuestion, ExitPlanMode with the plan, or an Elicitation of mode url
  HK->>D: POST /ask {kind: question, plan or link}
  D->>N: ask
  opt a plan
    N->>O: the plan's text in parts, silent
  end
  N->>O: card in #35;G, a plan's card as a reply to the plan's first part
  alt /answer N K, or a reply of an approver to the card
    O->>N: the option's label, or the reply's text
    N->>D: allow with answers, or for a plan's reply deny: Keep planning. NAME wrote in the SimpleX group: TEXT
  else /approve N of a plan or a link
    N->>D: allow
  else /reject N
    N->>D: deny
  end
  D->>HK: {decision}
  HK->>CC: a question: allow with the input and answers; a plan: allow with the input, or deny; a link: accept or decline
  N->>O: card edited: Answered by NAME: LABEL., Answered by NAME in a reply., Approved by NAME. or Rejected by NAME.
```

Notes:

- Claude Code shows the question and the plan in its terminal while the hook runs, and the first answer applies. It runs the Elicitation hook before its dialog, so the terminal shows the link only after the card ends without a decision; an accept from the card skips the dialog, and the person opens the link from the card ([`promptOf`, `askOutput`](../src/hook.ts)).
- A form of an MCP server and the question or plan of a subagent get no card; the hook returns at once.
- These cards end as the cards of the main conversation do ([`Session.endPermissions`](../src/hub.ts)).

Source: [`ask`, `promptOf`, `userPrompt`, `questionOf`, `askOutput`](../src/hook.ts), [`Session.ask`, `promptAction`, `decisionOf`, `pass`, `repliedCard`](../src/hub.ts), [`Control.answer`, `reply`, `questionLines`, `answeredLine`, `commandsLine`](../src/control.ts).

---

## 43. A failed turn and a waiting Claude Code

```mermaid
sequenceDiagram
  participant CC as Claude Code
  participant HK as StopFailure or Notification hook
  participant D as Service
  participant N as Session N
  participant O as Owner
  CC->>HK: StopFailure {error, last_assistant_message}
  HK->>HK: rate_limit: the continue notice after the error entry, read 20 times 100 ms apart; without it, Claude Code's record 1 s later
  HK->>D: POST /turn {failure: {error, text, autoContinue, menu}}
  D->>N: turn
  N->>N: end the steps, cards and texts; the opening message gets ⏹️ Stopped
  opt the text is that of the last failure line
    N->>N: getChat of the group's last item, after the earlier failures
  end
  N->>O: ⛔ Claude Code stopped: TEXT, and what to do, unless the text is that of the last failure line and that line is the last item
  N->>N: log TIME session N stop ERROR: TEXT (posted or repeated)
  CC->>HK: Notification {notification_type, message}
  HK->>D: POST /turn {waiting: {kind, text}}
  D->>N: turn
  N->>O: 🔄 or ⛔ line of the automatic continue, or ⏸️ Claude Code waits in its terminal: MESSAGE, without a card in the 30 s before
  N->>N: log TIME session N waiting TYPE: TEXT (posted or skipped)
```

Source: [`eventFields`, `failureOf`, `continued`, `menuOpen`](../src/hook.ts), [`Session.turn`, `fail`, `waits`, `failureLine`](../src/hub.ts).

## 44. A goal in the session group

`/goal TEXT`, an answer and its reminder:

```mermaid
sequenceDiagram
  participant O as Owner
  participant N as Session N
  participant S as Session server
  participant CC as Claude Code
  participant HK as Stop hook
  participant R as Claude Code's record
  O->>N: /goal TEXT
  N->>N: delivery chain: parseGoal, goalCommand, setGoal
  N->>S: prompt line /goal TEXT, from the owner
  N->>N: goal active, TEXT, 0 turns, in the group's custom data
  N->>O: ✅ reaction, or !- ✅ Goal set! while reactions are refused
  S->>CC: notifications/claude/channel
  CC->>HK: Stop {last_assistant_message, prompt_id}
  HK->>HK: the transcript: model, usage, toolUses
  HK->>N: POST /turn {answer, usage, toolUses}
  N->>O: the answer, its last part with priority 1
  N->>N: afterAnswer: turns + 1, count, reminder due, the goal without it in the group's custom data
  N->>R: readStatus, every 2 s
  R-->>N: idle
  N->>O: !- ↻ goal reminder!, priority -1, quoting /goal TEXT
  N->>S: prompt line from Claude: > /goal TEXT, the reminder text, replyTo the goal's message
  S->>CC: notifications/claude/channel
```

Another turn between an answer and its reminder:

```mermaid
sequenceDiagram
  participant HK as Hooks
  participant N as Session N
  participant R as Claude Code's record
  HK->>N: Stop of turn 1: the answer, reminder due with the answer's hook start
  N->>N: a member's message delivered to the session: a pushed prompt, then turn 2 in Claude Code
  HK->>N: UserPromptSubmit of turn 2, its hook started later: a turn record
  Note over HK,N: a prompt typed during turn 1 and taken as turn 2: its hook started earlier, and the hub makes the turn record at its takenAt, the time of turn 2's entry
  N->>R: readStatus
  N->>N: followReminder: the reminder dropped at a later pushed prompt, turn record or answer, or at a report of turn 2
  HK->>N: Stop of turn 2: the answer, then its reminder due
  Note over N: after Esc, turn 2 has no Stop and no reminder
  Note over N: a due reminder is also kept while the state is busy or waiting, and while Claude Code's own goal is set
```

A report, the pause and the resumption:

```mermaid
sequenceDiagram
  participant O as Owner
  participant N as Session N
  participant S as Session server
  participant CC as Claude Code
  CC->>S: tools/call goal {status: blocked, reason}
  S->>N: POST /call goal
  N->>N: report: kept in the goal, or dropped for a goal set after the turn's start
  N-->>CC: {}
  CC->>N: Stop: the answer
  N->>O: the answer, then !- goal blocked: REASON!, priority 1, quoting the goal's message
  O->>N: a message, reply, reaction or edit
  N->>S: the prompt, as for any member
  N->>O: !- ▶️ Goal resumed!, priority -1, quoting the goal's message
  Note over N: the third answer in a row to reminders without a tool use
  N->>O: !- ⏸️ Goal paused: 3 turns without a tool use. Send a message here to continue.!, priority 1
```

A background command, a summary of the context and a new context:

```mermaid
sequenceDiagram
  participant N as Session N
  participant R as Claude Code's record
  participant HK as Hooks
  participant O as Owner
  N->>R: readStatus after an answer
  R-->>N: shell
  N->>N: reminder held until 30 minutes later, then 1 hour, then 2 hours after each check-in
  N->>O: at that time, while still shell: !- ↻ goal reminder!, and the check-in to Claude
  HK->>N: PostCompact: POST /turn {compacted}, before the search for the note
  HK->>N: SessionStart after /clear or /resume: POST /title {newContext}
  N->>N: resendGoal: the next reminder ends with The goal: and TEXT
  Note over N: an attachment, the last detach, a failed turn and a failed post drop the reminder
```

A monitor of a WebSocket:

```mermaid
sequenceDiagram
  participant CC as Claude Code
  participant HK as Hooks
  participant N as Session N
  participant R as Claude Code's record
  participant O as Owner
  CC->>HK: PostToolUse of Monitor {tool_input: {ws}, tool_response: {taskId}}
  HK->>N: POST /turn {at, step: (in background), monitor: {start: taskId}}
  N->>N: onMonitor: monitors + taskId, started at at
  CC->>HK: Stop {last_assistant_message, background_tasks}
  HK->>N: POST /turn {at, answer, monitor: {running: the IDs of type monitor}}
  N->>N: onMonitor: the monitors started no later than at and not in the list dropped, artifact watches never added
  N->>R: readStatus
  R-->>N: idle
  N->>N: idle read as shell while a monitor is kept: reminder held, check-ins as for a background command
  N->>O: the board: ⚙️ N · NAME: working in the background
  Note over CC: the socket's close, the timeout or TaskStop: a task notification without a status
  CC->>HK: Stop of a later turn, the monitor no more in background_tasks
  HK->>N: POST /turn {answer, monitor: {running}}
  N->>N: the monitor dropped: idle at once, and the reminder after that answer
  Note over CC: a turn ended with Esc has no Stop hook, and StopFailure no list: the monitor is dropped at the next Stop
  Note over N: a registration of another Claude Code process clears the monitors, by dropMonitors
```

Source: [`turn`, `postTurn`, `sessionStart`, `answerRecord`, `usageOf`, `monitorStart`, `runningMonitors`](../src/hook.ts), [`goalTool`, `AgentTools.report`](../src/tools.ts), [`parseGoal`](../src/control.ts), [`Session.goalCommand`, `setGoal`, `editGoal`, `dropGoal`, `report`, `afterAnswer`, `resumeGoal`, `followReminder`, `sendReminder`, `dropReminder`, `resendGoal`, `saveGoal`, `storedData`, `onMonitor`, `dropMonitors`, `readStatus`, `status`](../src/hub.ts), [`Service.applyTitle`, `onSession`](../src/service.ts).

---

## 45. Named agents in the session group

A teammate at work, its message and the end of its turn:

```mermaid
sequenceDiagram
  participant R as reviewer
  participant K as hook turn
  participant N as Session N
  participant G as session group
  R->>K: SubagentStart
  Note over K: the record: taskKind in_process_teammate, name reviewer
  K->>N: POST /turn agent {id, agent: teammate reviewer, start}
  N->>G: live !- 🤖 @reviewer · TASK!, priority -1
  R->>K: PreToolUse and PostToolUse with agent_id
  K->>N: POST /turn agent {id, agent, step}
  Note over N,G: no edit while it works, only at a change of state
  R->>K: PostToolUse SendMessage to team-lead, success
  K->>N: POST /turn agent {id, agent, message}, in full
  N->>N: the message held as MESSAGE until the turn ends
  alt the turn ends
    R->>K: SubagentStop last_assistant_message
    K->>N: POST /turn agent {id, agent, stop}, in full
    N->>G: *@reviewer:* RESULT, priority -1, or MESSAGE without RESULT
    N->>G: edit in place: !- idle since HH:MM UTC · N steps · X tokens!
  else the turn ends at an API error
    R->>K: StopFailure {agent_id, error, last_assistant_message}
    K->>N: POST /turn agent {id, agent, stop: TEXT, error}
    N->>G: *@reviewer:* MESSAGE, priority -1
    alt error rate_limit
      N->>G: edit in place: idle; !- ⛔ Teammate "reviewer" stopped: TEXT!, priority 1, once
    else another error
      N->>G: edit, as new after a message not of the agents: ❌ and the first line of TEXT
    end
  end
```

A member's message to an agent:

```mermaid
sequenceDiagram
  participant A as Alice
  participant N as Session N
  participant L as Claude
  participant K as hook turn
  participant R as reviewer
  A->>N: @reviewer explain xyz, or a reply to *@reviewer:* TEXT
  N->>L: prompt line, as every message
  Note over L: the channel instructions: a message for your agents, send it to them; ask about a misspelt name
  L->>K: PreToolUse SendMessage
  K->>N: POST /turn step → @reviewer: SUMMARY
  N->>A: !- → @reviewer: SUMMARY!, priority -1
  L->>R: SendMessage to reviewer
```

Notes:

- The cards of named agents and teammates stay in memory for the service's life.
  After a service restart, the first event of an agent posts a new card from its record
  ([`Session.onAgent`](../src/hub.ts)).
- A teammate goes idle at each stop and works again at a newer event; a shutdown ends it.
- The board names working named agents and teammates, and counts working subagents
  ([`Agents`, `agentsLine`](../src/agents.ts)).
- The lead's prompt with the teammate's failed idle notification follows its StopFailure, or comes first.
  Its note is posted only when the StopFailure did not alert or end the card
  ([`Session.stopAtError`, `failTeammate`](../src/hub.ts)).
- A teammate killed in its turn runs SubagentStop without `last_assistant_message` at its next streamed event,
  as one interrupted by Esc does, and goes idle.
  One killed while idle runs no hook, and its card stays idle.
- A teammate's approved shutdown aborts its loop; the SubagentStop that follows has no result.

Source:
- [`agentEvent`, `agentRole`, `agentChange`, `messageOf`, `stepText`, `recipientOf`](../src/hook.ts)
- [`Agents`, `agentText`, `agentsLine`](../src/agents.ts)
- [`Session.onAgent`, `postMarked`, `postBetween`](../src/hub.ts)
- [`channelInstructions`](../src/session.ts)

## 46. A sign-in from the session group

An owner signs Claude Code in to another account ([API 4.3](api.md#sign-in)):

```mermaid
sequenceDiagram
  participant O as Owner
  participant N as Session N
  participant P as SignIn
  participant L as claude auth login
  participant W as watcher
  participant G as session group
  O->>N: /login
  N->>N: an owner, the session attached, no code being checked
  N->>P: new SignIn(claudeCommand, configDir, project)
  P->>L: spawn auth login in project: BROWSER=true, CLAUDE_CONFIG_DIR or none
  P->>W: spawn node killOnClose PID, stdin a pipe from the service
  L-->>P: stdout: If the browser didn't open, visit: URL
  P-->>N: link {url, state}
  N->>G: 🔑 [Sign in](URL) and paste the code, quoting /login
  O->>G: CODE#STATE
  N->>G: apiDeleteMemberChatItem: marked deleted, its text kept
  N->>P: enter CODE#STATE
  P->>L: stdin: the line, then the end
  alt exit 0
    L-->>P: Login successful.
    N->>N: the email of the global config
    N->>G: the link's message, as new: ✅ Signed in as *EMAIL*.
  else exit 1
    L-->>P: stderr: Login failed: TEXT
    N->>G: the link's message, as new: ❌ TEXT
  end
  P->>W: kill at the close of the process
```

Notes:

- Claude Code writes the new credentials to its config folder, or to its macOS keychain item,
  named with a hash of the `CLAUDE_CONFIG_DIR` string when it is set,
  and every session of the folder takes them at its next request.
- The deadline, a newer `/login`, the service's stop and the end of the process end the sign-in once, in `Hub.endSignIn`;
  the first three kill the process.
- When the service exits without that, the pipe to the watcher closes, and the watcher kills the process.

Source:
- [`SignIn`, `signInCode`](../src/claude-code.ts)
- [`Session.pass`, `signInCommand`, `showLink`, `enterCode`, `setSignInDeadline`, `signInEndText`, `showSignInEnd`, `Hub.endSignIn`](../src/hub.ts)
- [`ServiceLink`, `startSession`](../src/session.ts), [`Service.onSession`](../src/service.ts)
