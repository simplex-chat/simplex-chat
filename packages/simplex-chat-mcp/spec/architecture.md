# SimpleX MCP server: architecture

> System structure, modules, state, process lifecycle, approval model and security boundaries of `@simplex-chat/mcp` 0.3.0. `serve` is described in sections 1-7, and the Claude Code plugin in section 8.
>
> Related specs: [README](README.md) | [Flows](flows.md) | [API](api.md)
> Related docs: [README](../README.md) | [Reference](../REFERENCE.md) | [PLAN](../../../plans/2026-10-19-mcp-server.md)

**Source:** [`cli.ts`](../src/cli.ts) | [`serve.ts`](../src/serve.ts) | [`http.ts`](../src/http.ts) | [`tools.ts`](../src/tools.ts) | [`actions.ts`](../src/actions.ts) | [`control.ts`](../src/control.ts) | [`messages.ts`](../src/messages.ts) | [`files.ts`](../src/files.ts) | [`register.ts`](../src/register.ts) | [`log.ts`](../src/log.ts) | [`core.ts`](../src/core.ts)
**Plugin source:** [`session.ts`](../src/session.ts) | [`client.ts`](../src/client.ts) | [`socket.ts`](../src/socket.ts) | [`protocol.ts`](../src/protocol.ts) | [`service.ts`](../src/service.ts) | [`hub.ts`](../src/hub.ts) | [`main-group.ts`](../src/main-group.ts) | [`user.ts`](../src/user.ts) | [`hook.ts`](../src/hook.ts) | [`display.ts`](../src/display.ts) | [`service-request.ts`](../src/service-request.ts) | [`status-line.ts`](../src/status-line.ts) | [`paths.ts`](../src/paths.ts) | [`owner.ts`](../src/owner.ts) | [`config.ts`](../src/config.ts) | [`qr.ts`](../src/qr.ts) | [`host.ts`](../src/host.ts) | [`opencode.ts`](../src/opencode.ts) | [`call-guard.ts`](../src/call-guard.ts)

---

## Table of contents

1. [System diagram](#1-system-diagram)
2. [Modules](#2-modules)
3. [State](#3-state)
4. [Process lifecycle](#4-process-lifecycle)
5. [Approval model](#5-approval-model)
6. [Security boundaries](#6-security-boundaries)
7. [Limits](#7-limits)
8. [Claude Code plugin](#8-claude-code-plugin)

---

## 1. System diagram

```mermaid
flowchart LR
  subgraph host["MCP host"]
    cc["Claude Code"]
  end
  subgraph proc["Node.js process: simplex-mcp serve NAME"]
    http["http.ts<br/>127.0.0.1:PORT/mcp<br/>Host and Origin guards<br/>bearer token<br/>path /mcp"]
    sdk["MCP SDK<br/>createMcpHandler<br/>McpServer per request"]
    tools["tools.ts<br/>AgentTools"]
    actions["actions.ts<br/>Actions"]
    control["control.ts<br/>Control"]
    messages["messages.ts<br/>ChatItemsWatch"]
    serve["serve.ts<br/>start, events, stop"]
    files["files.ts"]
    log["log.ts"]
    lib["simplex-chat<br/>ChatApi"]
    core["SimpleX core<br/>libsimplex core-7.1.3.0"]
  end
  cli["cli.ts"] --> serve
  cli --> register["register.ts"]
  register -->|"claude mcp add-json"| cc
  cc -->|"headersHelper:<br/>cat headers.json"| data
  cc -->|"POST /mcp<br/>Authorization: Bearer"| http
  http --> sdk --> tools
  tools --> actions
  actions <--> control
  tools --> messages
  serve --> control
  serve --> tools
  serve --> messages
  serve --> files
  files --> data[("DATA:<br/>token<br/>headers.json<br/>server.json<br/>lock")]
  tools --> folder[("DATA/files:<br/>group-N, contact-N<br/>sent")]
  tools --> lib
  control --> lib
  serve --> lib
  lib --> core
  core --> db[("DATA:<br/>simplex_chat.db<br/>simplex_agent.db<br/>tmp")]
  core <-->|"SMP<br/>private routing"| smp["SMP servers"]
  core <-->|"XFTP"| xftp["XFTP servers"]
  smp <--> owner["Owner's SimpleX app<br/>agent control chat"]
  smp <--> peers["Peers:<br/>contacts and bots<br/>groups and channels"]
  log --> term["Terminal:<br/>stdout<br/>stderr"]
```

Data flow of a tool call:

1. Claude Code runs the `headersHelper` command of its entry ([`registryEntry`](../src/register.ts)) and sends the `Authorization` header it prints ([Reference](../REFERENCE.md#add-the-agent-to-claude-code)).
2. The server checks Host, Origin, token, path and readiness, then passes the request to the SDK handler (the request listener of [`startHttp`](../src/http.ts)).
3. An `McpServer` is built from the factory for each request, and the arguments are validated against the input schema by the SDK (`factory` in [`startAgent`](../src/serve.ts), [`McpServer.validateToolInput`](../node_modules/@modelcontextprotocol/server/dist/mcp-BumlNux0.cjs)).
4. The handler result is returned by `AgentTools.call` as `structuredContent` and as JSON text ([`AgentTools.call`](../src/tools.ts)).
5. The server calls `ChatApi` methods of the core ([`getChat`, `receivingFiles`, `markRead`](../src/messages.ts)); actions are created in `Actions` and shown to the owner by `Control` ([`Actions.create`](../src/actions.ts)).
6. The core emits events. The handler of `serve.ts` passes them to the agent control chat and to `AgentTools.onEvent` (the event handler of [`startAgent`](../src/serve.ts)). `AgentTools.onEvent` then dispatches them to the tools and the item watch ([`AgentTools.onEvent`](../src/tools.ts)).

---

## 2. Modules

### [2.1 `cli.ts`](../src/cli.ts)

Entry point of the `simplex-mcp` binary.

| Symbol | Contents |
|---|---|
| <a id="cli-helptext"></a>`helpText` | `--help` output |
| <a id="cli-plugincommands"></a>`pluginCommands` | `session`, `service`, `hook session-start`, `hook turn`, `hook ask`, `link`, `reset-owners` |
| <a id="cli-command"></a>`Command` | `help`, `serve` with `ServeOptions`, `register` with `RegisterOptions`, the plugin commands |
| <a id="cli-parsecommand"></a>`parseCommand` | command, NAME and options to a `Command`, or the plugin command equal to the joined arguments |
| <a id="cli-serveoptions"></a>`serveOptions` | defaults and option switch of `serve` |
| <a id="cli-registeroptions"></a>`registerOptions` | defaults and option switch of `register` |
| <a id="cli-optionreader"></a>`OptionReader` | `value`: the next argument, required<br>`optionalValue`: the next argument, absent when missing or starting with `--` |
| <a id="cli-validagentname"></a>`validAgentName` | `^[a-z0-9](-?[a-z0-9])*-?$`, at most 32 characters |
| <a id="cli-usageerror"></a>`usageError` | `ExitError` with code 2 |
| <a id="cli-main"></a>`main` | `help`, `serve`, `register`, `session`, `service`, the hooks, `link` and `reset-owners`. `help` prints to stdout. The hooks read stdin and print their JSON output; `hook ask` prints nothing for a prompt without a decision. `link` and `reset-owners` print their text. `serve.ts`, `session.ts` and `service.ts` are imported only for their commands, so a hook process loads only the modules of the hooks: `require` of `dist/cli.js` took 244 ms in place of 680 ms, as the median of 7 runs on a host with a load average of 10 on 8 cores. |
| top-level catch of `main` | `ExitError`: message on stderr, its code; other errors: `logError`, code 1 |

### [2.2 `serve.ts`](../src/serve.ts)

Start sequence, event dispatch and stop sequence of one agent.

| Symbol | Contents |
|---|---|
| <a id="serve-ownerentry"></a>`OwnerEntry` | `{memberId, name}` of `--owners` |
| <a id="serve-serveoptions"></a>`ServeOptions` | name, data folder and its `dataGiven` flag, display name, mode, owners, expiry, reset and token flags, port, QR code size, stop wait |
| <a id="serve-runningserver"></a>`RunningServer` | token, `ChatApi`, user, `Actions`, `stop` |
| <a id="serve-serve"></a>`serve` | `startServer`, then SIGINT and SIGTERM handlers: the first signal stops, a second ends the stop wait |
| <a id="serve-startserver"></a>`startServer` | data folder, lock, token, headers file, `ChatApi.init`, `startAgent`; cleanup on error |
| <a id="serve-startagent"></a>`startAgent` | user, `prepareCore`, control group, wiring of `Actions`, `AgentTools`, `Control`, HTTP, event handler, `stop` |
| <a id="serve-registerhint"></a>`registerHint` | the `register` command line printed after the owner setup |
| <a id="serve-waitforcancelledcards"></a>`waitForCancelledCards` | the fixed wait at stop for cards edited or posted at the stop, used by the plugin's hub as well |
| <a id="serve-controlgroup"></a>`controlGroup` | found, created or reset agent control chat |
| <a id="serve-listen"></a>`listen` | `startHttp`; `EADDRINUSE` to `ExitError` code 1 |

These symbols of [`core.ts`](../src/core.ts) and [`version.ts`](../src/version.ts) are shared with the plugin:

| Symbol | Contents |
|---|---|
| <a id="core-preparecore"></a>[`prepareCore`](../src/core.ts) | network config, `DATA/tmp` as the core's temp folder, mode 0700, and `DATA/files/sent` deleted |
| <a id="core-updateduser"></a>[`updatedUser`](../src/core.ts) | display name and the given peer type of the profile: `agent` for `serve` and `Claude`, `human` for `User` |
| <a id="core-bufferevents"></a>[`bufferEvents`](../src/core.ts) | events received before the handler is installed are queued and replayed in order |
| <a id="version-version"></a>[`version`](../src/version.ts) | the package version |

### [2.3 `http.ts`](../src/http.ts)

| Symbol | Contents |
|---|---|
| <a id="http-httpoptions"></a>`HttpOptions` | port, token, `McpServerFactory`, readiness |
| <a id="http-starthttp"></a>`startHttp` | `http.Server` on `127.0.0.1:port`: guards, SDK handler, timeouts |
| <a id="http-authorized"></a>`authorized` | length check and `timingSafeEqual` against `Bearer <token>` |
| <a id="http-stophttp"></a>`stopHttp` | `server.close` and `closeAllConnections` |

### [2.4 `tools.ts`](../src/tools.ts)

Tool definitions, call handlers, connect plans, perform steps, files.

| Symbol | Contents |
|---|---|
| <a id="tools-inputs"></a>`ConnectInput`, `SendInput`, `ReceiveInput`, `SearchInput`, `LeaveInput`, `DownloadInput` | tool inputs |
| <a id="tools-plansummary"></a>`PlanSummary` | card kind, chat type, name, SimpleX name, peer type, description, welcome, commands, `takesMessage` |
| <a id="tools-chatfields"></a>`ChatFields` | chat fields of `connect` and `list` results |
| <a id="tools-agent"></a>`Agent` | `ChatApi`, user, `Actions`, `ChatItemsWatch`, control chat reference, standing approver lookup, refused file post, data folder. The plugin adds the data root, the owning session ID, the group of `reply`, the mode setter, the record of a pending connection and `report`, which takes a report of `goal` and returns `accepted` or `refused`. |
| <a id="tools-joinmethod"></a>`JoinMethod` | `prepared`, `prepareChannel`, `viaAddress`, `prepareContact`, `connect` |
| <a id="tools-schemas"></a>schemas, from `messageSchema` to `downloadOutput` | input and output JSON schemas |
| <a id="tools-instructions"></a>descriptions, from `connectDescription` to `leaveDescription`, and `instructions` | tool descriptions and server instructions. `instructions` names the host at whose restart actions are cancelled, `server` by default. |
| <a id="tools-replytool"></a>`replyTool` | the plugin's seventh tool, `reply` |
| <a id="tools-goaltool"></a>`goalTool`, `GoalReport` | the plugin's tool `goal`, registered by the session process after `reply`, without an action; its input, `status` `completed`, `blocked` or `failed`, and an optional `reason` of 1 to 1,000 characters |
| <a id="tools-agenttools-report"></a>`AgentTools.report`, `noGoal` | `goal` passes the report to `Agent.report`, the session's, and returns `{}` when it is accepted, or the tool error `No goal is set.` when it is refused; without `Agent.report`, as in `serve`, the tool error is `goal: this server has no session group.` |
| <a id="tools-definitions"></a>`definitions` | name, description, schemas and action flag of the seven tools |
| <a id="tools-registertools"></a>`registerTools` | `registerTool` for each definition and each extra one, with `_meta` on action tools in mode `host` |
| <a id="tools-download"></a>`Download` | one download: its promise, chat, item, file ID, size, path, the last fileSource seen, received bytes and their time, check timer |
| <a id="tools-agenttools"></a>`AgentTools` | constructor with the `Agent`, the mode or a function that returns it, and the session number of the plugin. The mode is read at each use of `mode`. |
| <a id="tools-agenttools-register"></a>`AgentTools.register` | `registerTools` with `AgentTools.call` |
| <a id="tools-agenttools-call"></a>`AgentTools.call` | handler result to `CallToolResult`; errors to `isError` |
| <a id="tools-agenttools-perform"></a>`AgentTools.perform` | perform step of an approved action, which is the mode setter for a `mode` action |
| <a id="tools-agenttools-givechat"></a>`giveChat`, `owns`, `claim` | the plugin's chat owners. A chat is the session's when it is not a group of the hub (`isHubGroup`), and no session ID is set or the chat's owner is that ID. `claim` sets the owner of a chat without one, and refuses a group of the hub with the tool error of [API 4.1](api.md#41-tools-in-the-plugin). It is called at a connection, and when `connect` names a known chat (`ownChat`), where a group of the hub is refused before the call. The hub calls it when a pending connection completes. |
| <a id="tools-agenttools-onevent"></a>`onEvent` | events to the file handlers, connect completions and the item watch, for `serve` and the plugin's sessions |
| <a id="tools-agenttools-reply"></a>`reply`, `sendReply` | `reply` sends a text, or a file with its caption, to the group of the plugin's session at once, without an action, under the file rules of `send`, quoting the message of `reply_to`, read by `quotedItem` as for `send`. Its message with the caption, the preview and the quote is checked by `fitsMessage`. The core's refusal `feature not allowed NAME` is answered with the text with the preference's name. `sendReply` posts the message. |
| <a id="tools-refusedfeature"></a>`refusedFeature`, `featureOff` | the preference NAME of a command error `feature not allowed NAME`, and the text `NAME are off in the group of this session; its owners can turn them on in the group's preferences.` The text is used for `reply`, the cards, `/forward` and the answers of a session group. |
| <a id="tools-agenttools-downloadfile"></a>`downloadFile`, `forwardFile`, `downloadTo` | one download per file ID, shared by `download` and `/forward`; a forwarded file moved to the download path for `download` |
| <a id="tools-agenttools-onnewitems"></a>`onNewItems`, `onFile`, `onFileComplete`, `onFileError`, `onFileCancelled`, `onFileDescription` | file events |
| <a id="tools-agenttools-oncontactconnected"></a>`onContactConnected`, `onUserJoinedGroup` | completion of connect actions by events |
| <a id="tools-agenttools-actionresult"></a>`actionResult` | wait for the decision, result fields, removal |
| <a id="tools-agenttools-attachment"></a>`attachment`, `isRefused`, `fileToSend`, `resizedCopy` | the file of a `send` |
| <a id="tools-agenttools-copyforsending"></a>`copyForSending`, `chatFiles`, `deleteChatFiles` | `/forward` copies; the files of a chat, forwarded ones included; its downloads cancelled, also those the core continues after a restart |
| <a id="tools-agenttools-leavechat"></a>`leaveChat` | perform step of `leave` and `/leave`; the chat's forwarded files deleted |
| <a id="tools-agenttools-download"></a>`download`, `fileServers`, `unknownServers` | the `download` call before its action |
| <a id="tools-agenttools-startdownload"></a>`startDownload`, `checkDownload`, `currentFile`, `settleFile`, `settleReceived`, `moveReceived` | a download's steps |
| <a id="tools-agenttools-agentchats"></a>`agentChats`, `knownChat` | the agent's chats; a checked chat reference |
| <a id="tools-agenttools-selfsender"></a>`selfSender`, `toMessages` | the agent's name and peer type in a chat, its incognito name in an incognito chat, or its profile name when the incognito name can't be read; the items of one chat as messages with that name, for the results of `connect`, `send` and `receive` |
| <a id="tools-classifyplan"></a>`classifyPlan` | `apiConnectPlan` response to a join plan or a known chat |
| <a id="tools-chatsubject"></a>`chatSubject`, `isConnected`, `isActive`, `memberCurrent`, `memberCurrentOrPending` | chat and member predicates shared with `control.ts` and `hub.ts` |
| <a id="tools-customdataof"></a>`customDataOf`, `setChatData`, `ownerOf`, `isHubGroup` | a chat's custom data; the plugin's owner key `simplexMcpOwner`; `mainKey` and `sessionKey`, `simplexMcpMain` of the Main group and `simplexMcpSession` of a session group, which mark the groups of the hub |
| <a id="tools-fitsmessage"></a>`tooLongText`, `fitsMessage`, `quoteContent` | the refusal text of `send` and `reply` for a message that is too long. `fitsMessage` checks that the message as the core sends it, with its quote, is within `maxMessageLength`, 15602 bytes. The check is used for `send`, `reply`, the post of `/forward`, and the parts and quotes of the plugin's posts. |
| <a id="tools-realfile"></a>`realFile` | real path, size, inode and change time of a file |
| <a id="tools-attachmentmedia"></a>`attachmentMedia`, `videoFrame`, `videoDuration` | previews and durations |
| <a id="tools-toolcall"></a>`toolCall` | `ServerContext` to `ToolCall`: abort signal and progress notifications |

### [2.5 `actions.ts`](../src/actions.ts)

| Symbol | Contents |
|---|---|
| <a id="actions-mode"></a>`Mode` | `requests`, `host` |
| <a id="actions-state"></a>`State` | `pending`, `performing`, `done`, `failed`, `rejected`, `expired` |
| <a id="actions-standing"></a>`Standing` | `messages`, `files` |
| <a id="actions-toolerror"></a>`ToolError` | errors the model can correct; text returned as is |
| <a id="actions-subject"></a>`Subject` | kind, name, SimpleX name, incognito flag of a card |
| <a id="actions-connref"></a>`ConnRef` | pending connection, contact or group of a connect action |
| <a id="actions-hosttexts"></a>`HostTexts` | refusal texts of a lost control chat, of a stop and of the limit of pending actions. `serve` uses `lostMessage`, `stoppingMessage` and `pendingMessage`, where the owner is named. The plugin uses the hub's texts. |
| <a id="actions-actionrecord"></a>`ActionRecord` | number, session number of the plugin, mode, key, times, change signal, standing flag, state, card, decider, open calls, interrupted flag, ended flag, error, card image |
| <a id="actions-connectaction"></a>`ConnectAction`, `SendAction`, `LeaveAction`, `DownloadAction` | per-tool fields; `Attachment`, the file of a send |
| <a id="actions-modeaction"></a>`ModeAction`, `PermissionAction` | the plugin's actions: a switch to mode `host`, and a tool use of Claude Code with the bytes left for its input preview |
| <a id="actions-questionaction"></a>`QuestionAction`, `PlanAction`, `LinkAction`, `Answer` | the plugin's actions of Claude's question, of a plan with the ID of its first message, and of an MCP server's link; the answer of a question or a plan, an option's label or a reply's text, recorded before the approval |
| <a id="actions-actionhooks"></a>`ActionHooks` | `refusal`, `saveCounter`, `postCard`, `perform`, `outcome` |
| <a id="actions-actions"></a>`Actions` | action map, one expiry timer per action, posting and outcome promises |
| <a id="actions-actions-create"></a>`create` | state by the action's mode, refusal checks, number, log line, counter write, card |
| <a id="actions-actions-ofsession"></a>`ofSession`, `remove`, `openCall`, `closeCall`, `end` | the actions of one session; removal; open call count; an expiry before the expiry time, marked ended |
| <a id="actions-actions-expiredue"></a>`expireDue` | expiry of every action past its expiry time |
| <a id="actions-actions-decided"></a>`decided` | wait with progress until a decided state, `until`, or the abort signal |
| <a id="actions-actions-stop"></a>`stop` | cancellation of pending and performing actions |
| <a id="actions-actions-scheduleexpiry"></a>`scheduleExpiry`, `expire`, `forgetExpired` | the expiry timer of one action, at most 60 s. `expire` expires the action, or sets a new timer when the timer, on the monotonic clock, fires before the expiry time on the wall clock. `forgetExpired` removes an action once it is decided, without open calls and past its expiry time. An action of `serve` that expires is kept longer, see [5.6](#56-expiry). |
| <a id="actions-summary"></a>`summary`, `performedText`, `progressText`, `sentence` | log and progress texts. `sentence` ends a log line with a period. For an action of a session, the line ends with one period, even after an error that ends with one. For an action of `serve`, every error is followed by a period, as in 0.2. |

Hooks are bound in [`startAgent`](../src/serve.ts), where `actions` is created: `refusal`, `saveCounter`, `postCard` and `outcome` to `Control`; `perform` to `AgentTools`.

### [2.6 `control.ts`](../src/control.ts)

| Symbol | Contents |
|---|---|
| `qrCodeText` | the function of [`qr.ts`](../src/qr.ts), exported from `control.ts` as in 0.2 |
| <a id="control-controlcommands"></a>`controlCommands` | the command menu |
| <a id="control-standings"></a>`standings` | custom data key and reply words of the approvals of messages and files |
| <a id="control-controldata"></a>`ControlData` | `{control: true, nextAction}` |
| <a id="control-chatapproval"></a>`ChatApproval` | `{approvedBy, approvedById, approvedAt}` |
| <a id="control-controloptions"></a>`ControlOptions`, `SessionOptions` | display name, `--owners`, register hint and QR code size. For a group of the plugin's session, its approver check, the session IDs by number, the check of `User` and `toolsChanged`, which sends the approved tools to the session, are added. |
| <a id="control-ownerrequest-type"></a>`OwnerRequest` | parsed owner command |
| <a id="control-control-load"></a>`Control.load` | lost check, group profile and menu through `updateProfile`, and member list. The menu is `sessionCommands` in a group of the plugin's session, and `controlCommands` otherwise. |
| <a id="control-control-rename"></a>`Control.rename`, `Control.describe`, `updateProfile` | the plugin's group name, and its short description. `updateProfile` makes one profile update at a time, and keeps the custom data in memory. A session group is updated from its current profile in the chat database. The agent control chat of `serve` is updated from the profile held in memory since the start, by `changeGroupProfile`. |
| <a id="control-control-start"></a>`Control.start` | owner setup per `--owners` |
| <a id="control-control-refusal"></a>`Control.refusal` | bytes left for the link texts of a connect card and for the input preview of a tool-use card, card size of a send, connect or download, approver presence |
| <a id="control-control-hasapprover"></a>`Control.hasApprover` | an approver is a member |
| <a id="control-control-standingapprover"></a>`Control.standingApprover` | approver name of a chat's standing approval of messages or files |
| <a id="control-control-savecounter"></a>`Control.saveCounter`, `Control.saveData` | queued writes of the counter and of other keys of the group's custom data |
| <a id="control-control-postcard"></a>`Control.postCard`, `Control.outcome` | card post and card edit; the kept-files message after a done leave |
| <a id="control-control-refusedfile"></a>`Control.refusedFile`, `Control.fileNotSent` | posts about files |
| <a id="control-control-onmessage"></a>`Control.onMessage` | owner commands, queued one at a time. In a group of the plugin's session, the session passes it the one-line `/` texts, and the texts of `User` are dropped. |
| <a id="control-control-onevent"></a>`Control.onEvent` | membership changes and loss of the control chat. `lose`, at a loss of the group and at `load` of a lost group, ends the tool approvals and calls `toolsChanged`. |
| <a id="control-control-ownercommand"></a>`Control.ownerCommand` | command dispatch and replies. A text outside the requests is answered with the command list, or with `Unknown command.` in a group of the plugin's session. A request other than `/reject N` for a `permission` action with `terminalOnly` is refused, and so is one other than `/answer N K` and `/reject N` for a question. `answer` records the label of option K of a question with one question of one choice, and `reply` records the text of a reply to a question or a plan; each then approves the action. |
| <a id="control-control-approvechat"></a>`approveChat`, `revoke`, `forward`, `leave`, `deleteFiles` | owner requests |
| <a id="control-control-approvedtools"></a>`approvedTools`, `endToolApprovals`, `approveTool`, `revokeTool` | the approvals of tools of a group of the plugin's session, in memory, by tool name, with the approver's name and member ID. `approvedTools` returns those whose approver is an approver now. `approveTool` records the tool of a pending `permission` action, logs, calls `toolsChanged`, approves the action and replies with `/'revoke TOOL'`. `revokeTool` deletes one, logs and calls `toolsChanged`. `endToolApprovals` drops all; it also runs when the session's group is lost. `chatsText` lists the approved tools after the chats, and `setObserver` calls `toolsChanged` after it reads the members again. |
| <a id="control-control-give"></a>`give`, `setObserver` | `/give CHAT N` and `/observer #G ID` in a group of the plugin's session. `setObserver` replies `NAME's role can't be changed.` for a member with status `pending_approval` or `pending_review`. For a member who is neither current nor pending, such as an invited member who has not joined, the reply is `No member ID in this group.` ([`memberCurrentOrPending`](../src/tools.ts)). Only a current member's role is set to `observer`, when the sender's role is admin or owner and not below the member's role. The members are then read again, and the observer's rights are the reply. |
| <a id="control-control-isapprover"></a>`isApprover` | the session's check in a group of the plugin's session; otherwise role `owner`, and the `--owners` list when given |
| <a id="control-roleorder"></a>`roleOrder`, `roleRank`, `canSend` | the roles of SimpleX from `relay` to `owner`, in the order of the core; a role above `observer` |
| <a id="control-sessionapproverroles"></a>`sessionApproverRoles`, `rightsText` | `admin` and `owner`, the approvers of a session group. `rightsText` is `NAME is a ROLE and RIGHTS.`, with the rights of the approvers, of the other roles that send, or of an observer. |
| <a id="control-control-postcardcontent"></a>`postCardContent`, `sessionRefusal`, `postRefusal`, `refusedCardSubject` | the post of a card. In a plugin session group, a card that the core refuses with `feature not allowed Files and media` is posted again as text, and its later edits are text. A card or an edit refused for another preference before the decision or at a stop is replaced by `Action N: ` and the text with the preference's name. An action that waits for approval then fails with that text. After the decision, the replacement is `Action N OUTCOME; its card was not posted: ` or `...; its card was not updated: ` with that text, where OUTCOME is `was performed`, `failed`, `was rejected`, `expired` or `ended`. The action is kept as it was. |
| <a id="control-control-cardcontent"></a>`cardContent`, `fittedImage` | image and video cards with the file's preview |
| <a id="control-findcontrolgroup"></a>`findControlGroup`, `createControlChat`, `resetControlChat` | control group lookup, creation, reset |
| <a id="control-creategroup"></a>`createGroup`, `updateGroupProfile`, `changeGroupProfile`, `deleteGroup` | a group with its profile and custom data, for `serve` and the plugin's groups. A session group or the Main group is updated from its current profile in the chat database. The agent control chat of `serve` is updated from the profile held in memory since the start, as in 0.2. Each update is made only when the change returns a profile. A group is deleted for all members. |
| <a id="control-isgroupmessage"></a>`isGroupMessage` | an item of one group's main scope |
| <a id="control-iscontrolevent"></a>`isControlEvent` | membership events of the control group |
| <a id="control-parsecommand"></a>`parseCommand` | one-line `/keyword params` |
| <a id="control-parsegoal"></a>`parseGoal`, `GoalCommand`, `maxGoal`, `clearWords` | `/goal` after optional spaces, then white space or the end of the text, and the rest, trimmed, as TEXT, on one line or more: `show` for an empty TEXT, `clear` for `clear`, `stop`, `off`, `reset`, `none` or `cancel` in any letter case, `tooLong` with the length for a TEXT over 4,000 characters, counted by `String.length` as Claude Code counts them, and `set` with TEXT otherwise; none for any other text. `GoalCommand` has no other producer. |
| <a id="control-cardtext"></a>`cardText`, `requestLines`, `commandsLine` | card text per tool, state and mode. A `permission` card offers `/'approve N all'`, or, for a tool approved at its creation, has the line that Claude Code still asks for this use. A `permission` card of a subagent's prompt names the subagent, and one with `terminalOnly` offers only `/'reject N'`. `questionLines`, `oneChoice` and `answeredLine` make the cards of questions: one tap per option for one question of one choice, and the last line of an answered question or plan. |
| <a id="control-largestcard"></a>`largestCard`, `encodedLength` | card size check |
| <a id="control-truncatedline"></a>`truncatedLine`, `fittedLines` | a line cut with `…`; the code lines that fit a byte budget, the last one cut |
| <a id="control-serversline"></a>`serversLine`, `sizeText` | servers line and sizes of download cards |
| <a id="control-codespan"></a>`codeSpan`, `safeName`, `mentionText` | quoting of peer text |
| <a id="control-ownerrequest"></a>`ownerRequest` | command words to an `OwnerRequest`, with `give CHAT N`, `observer #G ID`, `approve N all`, `revoke TOOL` and `answer N K` only for a group of the plugin's session |
| <a id="control-losescontrol"></a>`losesControl`, `isLost` | loss of the control chat or of a plugin group |
| <a id="control-joinedtext"></a>`joinedText` | `NAME joined (member N)`, shared with the Main group |
| <a id="control-entrytext"></a>`entryText`, `restartText` | `--owners` entries in restart lines |

### [2.7 `messages.ts`](../src/messages.ts)

| Symbol | Contents |
|---|---|
| <a id="messages-message"></a>`Message`, `MessageFile`, `FileOffer` | message item of tool results; its file; the file of a download |
| <a id="messages-toolcall"></a>`ToolCall` | abort signal and progress callback of one call |
| <a id="messages-collected"></a>`Collected` | collected items, change signal, IDs of the items over the first 100, time of the last change |
| <a id="messages-changes"></a>`Changes` | set of wake callbacks |
| <a id="messages-chatitemswatch"></a>`ChatItemsWatch` | listeners per chat reference; received message items gathered by `collect` |
| <a id="messages-chatref"></a>`chatRef`, `anyScopeChatRef`, `isChatRef` | `@N` and `#N` references: of the main conversation, or also of a group's member chat |
| <a id="messages-tomessage"></a>`toMessage`, `messageFile`, `receivedFileError`, `receivedPath` | chat item to `Message`; where a received file is: its download path or its forwarded path |
| <a id="messages-toreplyto"></a>`toReplyTo`, `replyText`, `quoteLine` | the quoted message of a reply: its ID, its sender by direction, its type other than text and its text, or its file name for an empty text; the text without bidi controls, cut to its first line, up to 200 characters with `…`; the quote line `> ` of the channel |
| <a id="messages-filepaths"></a>`filePaths`, `storedName`, `chatFolder` | `DATA/files/group-N`, `DATA/files/contact-N` or the same under `DATA/forwarded`, and the download path and the forwarded path of a received file in them. A stored file is named by its file ID and extension, and so are the files of the plugin's prompts. |
| <a id="messages-fileoffer"></a>`fileOffer`, `fileContent` | file fields of an item; message content of a file |
| <a id="messages-getchat"></a>`getChat`, `receivingFiles`, `markRead` | `/_get chat REF PAGINATION` by `sendChatCmd`, with ` search=TEXT` when a search is given, which the client's `apiGetChat` does not send, and `apiChatItemsRead`, by chat reference; the IDs of a chat's files in status `rcvAccepted`, `rcvTransfer` or `rcvWarning`, paged |
| <a id="messages-followedbyothers"></a>`followedByOthers` | whether an item outside a given block follows an item of a chat: `getChat` after the item, one more item than the block has; true when the read fails |
| <a id="messages-unreaditems"></a>`unreadItems` | unread items of a chat after its `initial` read, paged |
| <a id="messages-historyitems"></a>`historyItems` | message items of a chat before an item, or at its end, paged; new and live items, and items with `itemDeleted`, left out |
| <a id="messages-matchingitems"></a>`matchingItems` | the newest message items of a chat whose text contains a given text, before a given item or at the chat's end, up to a count; pages of 100, each `before` the oldest item read, until the count, the chat's start or 10 pages; items with `itemDeleted` left out |
| <a id="messages-reportprogress"></a>`reportProgress`, `nextChange`, `awaitResponses` | waits |
| <a id="messages-duration"></a>`duration` | a time rounded to whole milliseconds: `41 ms`, `2.0 s`, `42 s`, `4 min 12 s`, `1 h 5 min`, for the step lines and the end line of the plugin |
| <a id="messages-small"></a>`small` | `!- TEXT!`, small print, with each `!` of TEXT replaced with `ǃ`, for the plugin's lines in small print in the hub, the hooks and the messages of subagents and workflows |
| <a id="messages-validname"></a>`validName`, `viewName` | display name rules and `@name` form |

### [2.8 `files.ts`](../src/files.ts)

| Symbol | Contents |
|---|---|
| <a id="files-createdatafolder"></a>`createDataFolder` | `mkdir -p` mode 0700; `chmod 0700` except on Windows |
| <a id="files-acquirelock"></a>`acquireLock`, `releaseLock` | `DATA/lock`, or the file of the given name, with the PID. The holder is named in the error by the `user` argument, `server` or `service`. |
| <a id="files-servertoken"></a>`serverToken` | `DATA/token`, or the file of the given name. An existing file is read, and is made private when the user owns it. A new token is 32 random bytes in base64url, and its file is created as the lock is. |
| <a id="files-saveheldtitles"></a>`saveHeldTitles`, `takeHeldTitles` | `ROOT/titles.json`, written at a service stop, and read and removed at the next start. An unparsable file is skipped with a log line. |
| <a id="files-writestatusline"></a>`writeStatusLine` | `ROOT/status-line.js`, `import(URL).then(module => module.runStatusLine())` with the file URL of the given command, written private to `status-line.js.tmp` and renamed into place |
| <a id="files-createlock"></a>`createLock`, `createExclusive` | A private temporary file with the text is linked into place, so that the file appears once and complete. Where the file system refuses the link, the file is written exclusively. |
| <a id="files-takeover"></a>`takeOver` | The lock of a stopped process is claimed first, so that only one starter takes it over. The claim is a link of the lock to `lock.PID.claim`, or an exclusive write of `lock.PID.claim` where links fail. When that PID is still in the lock, the lock is removed and created again. The claim is then removed. |
| <a id="files-writeheadersfile"></a>`writeHeadersFile` | `DATA/headers.json` |
| <a id="files-writeserverfile"></a>`writeServerFile`, `readServerFile` | `DATA/server.json` |

### [2.9 `register.ts`](../src/register.ts)

| Symbol | Contents |
|---|---|
| <a id="register-register"></a>`register` | `claude mcp remove`, then `claude mcp add-json` |
| <a id="register-registryentry"></a>`registryEntry` | `{type, url, headersHelper, timeout}` |
| <a id="register-manualentrytext"></a>`manualEntryText` | entry text when `claude` is missing |
| <a id="register-projectroot"></a>`projectRoot` | project key of `--scope local` |
| <a id="register-runcommand"></a>`runCommand` | `spawnSync` with ENOENT detection; on Windows after ENOENT, once more through `cmd.exe` with `cmdArgument` quoting, and exit status 9009 as missing |

### [2.10 `log.ts`](../src/log.ts)

| Symbol | Contents |
|---|---|
| <a id="log-exiterror"></a>`ExitError` | message and exit code |
| <a id="log-shellword"></a>`shellWord`, `shellPath` | POSIX single quotes or Windows double quotes |
| <a id="log-oneline"></a>`oneLine` | runs of `\p{Cc}`, `\p{Cf}`, `\p{Zl}`, `\p{Zp}` to one space |
| <a id="log-log"></a>`log`, `logError`, `logErrorsTo`, `writeError` | stdout lines; stderr lines, or the writer given to `logErrorsTo`, as in opencode, whose terminal shows its interface |
| <a id="log-errortext"></a>`errorText`, `chatErrorText` | error text, folded to one line: the apps' wording for known error shapes, otherwise the type chain |
| <a id="log-apperrortext"></a>`appErrorText` | wording of the apps' alerts for chat, agent and store errors |
| <a id="log-fileerror"></a>`fileError` | the error of a received file: the apps' words for its status, or the size limit of its sender |
| <a id="log-serverhostname"></a>`serverHostname` | host of a server address |
| <a id="log-chaintext"></a>`chainText`, `errorChain` | `SimpleX error: <type chain>: <scalar fields>`, details at most 500 characters |
| <a id="log-fulldomainname"></a>`fullDomainName` | `SimplexDomain` to `name.simplex` or `name.testing` |

---

## 3. State

### 3.1 Memory

| Item | Holder | Written by | Read by |
|---|---|---|---|
| Actions | [`Actions.actions`](../src/actions.ts) map | `create`, `remove`, `forgetExpired` | tools, `Control` |
| Expiry timers | [`Actions.expiries`](../src/actions.ts), one per action | `scheduleExpiry`, `expire`, `remove` | |
| Open calls of an action | [`ActionRecord.open`](../src/actions.ts) | `openCall` and `closeCall` from [`actionResult`](../src/tools.ts) | `list`, `forgetExpired` |
| Collected replies | [`ConnectAction.messages`, `SendAction.responses`](../src/actions.ts) | `ChatItemsWatch.collect` | `connect`, `send` results |
| Item listeners | [`ChatItemsWatch.listeners`](../src/messages.ts) | `collect` | event dispatch |
| Downloads | [`AgentTools.downloads`](../src/tools.ts), one per file ID | `downloadTo` | file events, checks, `/delete CHAT files` |
| Forwards | [`AgentTools.forwarding`](../src/tools.ts), the copy for the post per file ID | `forwardFile` | `downloadFile`, before it moves a forwarded file |
| Rejected files | [`AgentTools.rejectedFiles`](../src/tools.ts) | [`downloadResult`](../src/tools.ts) | the file field; [`download`](../src/tools.ts), which then skips the files approval |
| Count of file descriptions | [`AgentTools.describedFiles`](../src/tools.ts), with the change signal `fileDescriptions` | `onFileDescription` | `fileServers` |
| Members of the control chat | [`Control.members`](../src/control.ts) | [`refreshMembers`](../src/control.ts) | approver checks |
| Mode, expiry, owners list, stop wait | `ServeOptions` of the run. The mode is kept in `Actions.mode` and in each action as well, [`ActionRecord.mode`](../src/actions.ts). | CLI | all modules |

### 3.2 Chat database custom data

| Item | Entity | Value | Written by | Read by |
|---|---|---|---|---|
| Control marker and counter | agent control chat | `{simplexMcp: {control: true, nextAction: N}}` | [`createControlChat`](../src/control.ts), [`saveCounter`](../src/control.ts) | [`findControlGroup`](../src/control.ts), [`controlDataOf`](../src/control.ts) |
| Standing approval of messages | contact or group of the agent | `{...other keys, simplexMcp: {approvedBy, approvedById, approvedAt}}` | [`approveChat`](../src/control.ts), [`revoke`](../src/control.ts) | [`standingApprover`](../src/control.ts) |
| Files approval | contact or group of the agent | `{...other keys, simplexMcpFiles: {approvedBy, approvedById, approvedAt}}` | [`approveChat`](../src/control.ts), [`revoke`](../src/control.ts) | [`standingApprover`](../src/control.ts) |

The profile, chats, items, members and file transfers are stored by the core in `DATA/simplex_chat.db`; connections and queues in `DATA/simplex_agent.db` (file prefix `DATA/simplex`, [`startServer`](../src/serve.ts)).

### 3.3 Files

| Path | Contents | Mode | Written | Read |
|---|---|---|---|---|
| `DATA/` | data folder | 0700, set at every start except on Windows | [`createDataFolder`](../src/files.ts) | |
| `DATA/token` | base64url of 32 random bytes | 0600, set again at every write except on Windows | first start, `--new-token` ([`serverToken`](../src/files.ts)) | every start |
| `DATA/headers.json` | `{"Authorization":"Bearer <token>"}` | 0600, set again at every write except on Windows | every start ([`writeHeadersFile`](../src/files.ts)) | Claude Code `headersHelper` |
| `DATA/server.json` | `{name, port, expireHours}` | 0600, set again at every write except on Windows | every start, after the HTTP listener is bound ([`startAgent`](../src/serve.ts)) | `register` |
| `DATA/lock` | PID and a newline | 0600 | start ([`createLock`, `createExclusive`, `takeOver`](../src/files.ts)) | next start |
| `DATA/tmp/` | the core's temp folder: files in transfer | 0700, set at every start | [`prepareCore`, `setTempFolder`](../src/core.ts) | the core |
| `DATA/files/group-N/`, `DATA/files/contact-N/` | downloaded files and files received without a download, named by file ID and extension | folder 0700 | the core at the download path ([`startDownload`](../src/tools.ts)); moves ([`moveFile`](../src/tools.ts)) | `download` results, `/forward`, `/leave`, `/delete CHAT files` |
| `DATA/forwarded/group-N/`, `DATA/forwarded/contact-N/` | files `/forward` downloaded, named as above, until a download moves them to `DATA/files/` | folder 0700 | the core at the forwarded path ([`forwardFile`, `startDownload`](../src/tools.ts)) | `/forward`; moved by `download` ([`downloadFile`](../src/tools.ts)); deleted by `leave`, `/leave` and `/delete CHAT files` ([`deleteChatFiles`, `leaveChat`](../src/tools.ts)) |
| `DATA/files/sent/` | resized copies of sent images, and copies of the files `/forward` posts, one folder per copy | folder 0700; a resized copy 0600 | [`resizedCopy`, `copyForSending`, `sentCopyPath`](../src/tools.ts) | the core; deleted at `sndFileCompleteXFTP`, `sndFileError` and at start ([`prepareCore`](../src/core.ts), [`AgentTools.onEvent`, `onSentFile`](../src/tools.ts)) |

The core library is downloaded once into `CACHE/core-7.1.3.0/sqlite`, and the Node.js add-on into `CACHE/nodejs-addon-cce06d8/`, each with a `Downloading ...` line on stderr. CACHE is `$XDG_CACHE_HOME/simplex-chat` or `~/.cache/simplex-chat`; on macOS `~/Library/Caches/simplex-chat`; on Windows `%LOCALAPPDATA%\simplex-chat` ([`cacheRoot`, `resolveLibsDir`, `resolveAddonPath`, `installLibs`, `installAddon`](../../simplex-chat-nodejs/src/libs.ts)).

---

## 4. Process lifecycle

### 4.1 Start

1. Data folder, lock, token and headers file are prepared ([`startServer`](../src/serve.ts)).
2. libsimplex for SQLite is loaded by `ChatApi.init`, and the databases are migrated with confirmation `yesUp` ([`startServer`](../src/serve.ts), [`ChatApi.init`](../../simplex-chat-nodejs/src/api.ts)).
3. Three log lines: version and NAME, data folder, mode ([`startServer`](../src/serve.ts)).
4. The active user is read, or created with display name `--display-name` or NAME, empty full name and peer type `agent` ([`startAgent`](../src/serve.ts)).
5. `prepareCore` reads the network config and sets it with `smpProxyMode` `always` and `smpProxyFallback` `allowProtected` ([`startAgent`](../src/serve.ts), [`prepareCore`](../src/core.ts)).
6. `prepareCore` sets `DATA/tmp` as the core's temp folder and deletes `DATA/files/sent` ([`prepareCore`](../src/core.ts)).
7. Events are buffered, and the chat is started ([`startAgent`](../src/serve.ts)).
8. A `--display-name` different from the profile, or a peer type other than `agent`, is applied with one `apiUpdateProfile` ([`startAgent`](../src/serve.ts), [`updatedUser`](../src/core.ts)).
9. The agent control chat is found by its marker, created with counter 1, or reset with `--reset-owners` ([`startAgent`, `controlGroup`](../src/serve.ts)).
10. `Actions`, `ChatItemsWatch`, `AgentTools` and `Control` are created; the counter is taken from the marker ([`startAgent`](../src/serve.ts)).
11. `Control.load` sets `Actions.lost` for a lost control chat. Otherwise it updates the group name and command menu when they differ in the control chat's profile read at the start, as in 0.2, and reads the members ([`Control.load`, `updateProfile`, `changeGroupProfile`](../src/control.ts)).
12. The HTTP server listens; with the port in use, the process exits with code 1 ([`startAgent`, `listen`](../src/serve.ts)). Until step 14 ends, requests to `/mcp` that pass the token check get 503 with `Retry-After: 1` ([`startHttp`](../src/http.ts), the `started` flag of [`startAgent`](../src/serve.ts)).
13. `server.json` is written ([`startAgent`](../src/serve.ts)).
14. The server runs the owner setup, `Control.start`; after an error, HTTP is closed and the error is rethrown ([`startAgent`](../src/serve.ts)).
15. `Listening on http://127.0.0.1:PORT/mcp` ([`startAgent`](../src/serve.ts)).
16. Buffered events are replayed, then live events are dispatched ([`startAgent`](../src/serve.ts), [`bufferEvents`](../src/core.ts)).

After an error inside `startAgent` (steps 4-16) the chat is closed; after any error once the lock is taken, the lock is released ([`startServer`](../src/serve.ts)).

### 4.2 Event dispatch

Each `onAny` receiver is awaited by the library before the next event is read ([`ChatApi.runEventsLoop`](../../simplex-chat-nodejs/src/api.ts)). The dispatcher, the event handler of [`startAgent`](../src/serve.ts), passes items of the control group to `Control` first. Every event then goes to [`AgentTools.onEvent`](../src/tools.ts), which runs the `AgentTools` and `ChatItemsWatch` handlers below. Finally, `Control` receives file errors and membership events:

| Event | Condition | Handler |
|---|---|---|
| `newChatItems` | item of the control group, main scope | [`Control.onMessage`](../src/control.ts) |
| `newChatItems` | every item | [`AgentTools.onNewItems`](../src/tools.ts), then [`ChatItemsWatch.deliver`](../src/messages.ts) |
| `chatItemUpdated` | | [`AgentTools.onFile`](../src/tools.ts), then [`ChatItemsWatch.update`](../src/messages.ts) |
| `chatItemsDeleted` | | [`ChatItemsWatch.remove`](../src/messages.ts) of each `deletedChatItem` |
| `contactConnected` | | [`AgentTools.onContactConnected`](../src/tools.ts) |
| `userJoinedGroup` | | [`AgentTools.onUserJoinedGroup`](../src/tools.ts) |
| `rcvFileComplete` | | [`AgentTools.onFileComplete`](../src/tools.ts) |
| `rcvFileSndCancelled` | | [`AgentTools.onFileCancelled`](../src/tools.ts) |
| `rcvFileError` | | [`AgentTools.onFileError`](../src/tools.ts) |
| `rcvFileDescrReady` | | [`AgentTools.onFileDescription`](../src/tools.ts) |
| `sndFileCompleteXFTP` | | [`AgentTools.onSentFile`](../src/tools.ts) |
| `sndFileError` | | [`AgentTools.onSentFile`](../src/tools.ts), then [`Control.fileNotSent`](../src/control.ts) |
| `joinedGroupMember`<br>`joinedGroupMemberConnecting`<br>`connectedToGroupMember`<br>`memberRole`<br>`leftMember`<br>`deletedMember`<br>`deletedMemberUser`<br>`groupDeleted` | event of the control group | [`Control.onEvent`](../src/control.ts), queued one at a time |
| any event | after `stop()` started | ignored |

Owner commands are queued in a second chain, independent of the membership chain ([`Control.onMessage`](../src/control.ts)).

### 4.3 Stop

On `SIGINT` or `SIGTERM` the server runs one stop; a later signal ends its wait for cancelled cards ([`serve`](../src/serve.ts)). `RunningServer.stop`, made by [`startAgent`](../src/serve.ts):

1. Events are ignored from now on.
2. `Actions.stop` starts: new actions are refused with `The server is stopping.`; the expiry timers are cleared; cards being posted are awaited; pending and performing actions are marked interrupted; the stop signal of the performs is aborted, which ends the wait of a `connect` for its connection; their cards are edited, or posted when they have no card; outcome edits already in progress are awaited ([`Actions.stop`](../src/actions.ts)).
3. In parallel with step 2, the HTTP server is closed with all connections, and open calls are aborted ([`stopHttp`](../src/http.ts)).
4. `Cancelled K action(s).` when K > 0 (`stop` in [`startAgent`](../src/serve.ts)).
5. When cards were edited or posted at the stop and the control chat is not lost, the server waits `--stop-wait` seconds, 10 by default, for them to be sent; a second signal ends the wait (`stop` in [`startAgent`](../src/serve.ts), [`waitForCancelledCards`](../src/serve.ts)).
6. `chat.close()`: the chat is stopped, then the store is closed ([`ChatApi.close`](../../simplex-chat-nodejs/src/api.ts)).
7. The lock is removed, `Stopped.` is logged, and the process exits with code 0, or 1 after an error (`stop` in [`startAgent`](../src/serve.ts), [`serve`](../src/serve.ts)).

Performs in progress are not awaited; when one ends, its card stays as edited at the stop and no line is logged, because the action is interrupted ([`Actions.runPerform`](../src/actions.ts)).

### 4.4 The lock

```
acquireLock(DATA, USER = server):                    files.ts
  create DATA/lock exclusively (flag wx), PID       createLock
  exists:
    PID = number in the file                        lockPid
    PID valid, other than ours, running:            isRunning, lockedError
      exit 1 "Another USER uses DATA (PID N). If no USER runs, remove DATA/lock."
    remove the file; create it exclusively again    takeOver
      exists again: exit 1 with the same message
releaseLock(DATA): remove DATA/lock
```

`isRunning`: `true` when `kill(pid, 0)` succeeds or fails with `EPERM` ([`isRunning`](../src/files.ts)).

---

## 5. Approval model

### 5.1 Modes

The mode is set by `--approve` for one run ([`serveOptions`](../src/cli.ts)).

| Mode | State of a new action | Card | `_meta` of `connect`, `send`, `download`, `leave` |
|---|---|---|---|
| `requests` | `pending`<br>`performing` for a send under a standing approval, and for a download under a files approval | card with commands<br>outcome as a new message after a standing send; none after a download without a card | none |
| `host` | `performing` | outcome as a new message after the perform; none for a download | `{"anthropic/requiresUserInteraction": true}` |

The mode in which an action is created is kept in `ActionRecord.mode`. The action's card and log line are written for that mode ([`Actions.create`](../src/actions.ts), [`Control.refusal`](../src/control.ts)).

Sources: [`Actions.create`](../src/actions.ts), [`registerTools`](../src/tools.ts), [`Control.outcome`, `hasOutcomeCard`](../src/control.ts). In both modes a new action is refused unless the control chat has an approver ([`Control.refusal`](../src/control.ts)).

### 5.2 Owners and approvers

| Term | Rule | Code |
|---|---|---|
| human | member other than the agent's membership, status `connected` or `complete` | [`Control.isHuman`](../src/control.ts), [`isActive`](../src/tools.ts) |
| human owner | human with role `owner` | [`Control.humanOwners`](../src/control.ts) |
| approver, `--owners` absent | member with role `owner` | [`Control.isApprover`](../src/control.ts) |
| approver, `--owners` without a list | none | [`Control.isApprover`](../src/control.ts) |
| approver, `--owners ID:NAME,...` | member with role `owner` whose `groupMemberId` and `displayName`, folded to one line by `oneLine`, match an entry | [`Control.isApprover`, `listsMember`](../src/control.ts) |

The command sender's member record from the chat item is checked ([`Control.onMessage`, `ownerCommand`](../src/control.ts)). The approver count for refusals and standing approvals is taken from `Control.members`, refreshed at load and at each membership event ([`Control.onEvent`, `refreshMembers`](../src/control.ts)).

Owner setup at start ([`Control.start`](../src/control.ts)):

| `--owners` | Start | First join by the link |
|---|---|---|
| absent | a human owner exists: register hint<br>otherwise: `No owners in the agent control chat.` when humans exist, then a link with role `member` | link deleted, role `owner`, greeting, log line, register hint |
| without a list | no humans: link with role `observer`<br>humans exist: their IDs and the restart command, in the log and the chat | link deleted, the joined member and the restart command announced |
| `ID:NAME,...` | each entry matched to a human, or exit 2<br>role `owner` set where missing<br>other humans removed<br>link deleted<br>`Owners: ...` and register hint | |

Sources: [`startOwners`](../src/control.ts), [`startObserver`](../src/control.ts), [`startListed`](../src/control.ts), [`ownerJoined`](../src/control.ts), [`observerJoined`](../src/control.ts).

Membership changes at run time ([`Control.onEvent`](../src/control.ts)):

| Change | `--owners` | Server reaction |
|---|---|---|
| `deletedMemberUser`, `groupDeleted`, or the agent's role below `owner` | any | `Actions.loseControl`: pending actions set to `failed`; later cards left unedited; log line |
| approvers drop to zero after a human owner existed | absent | `No owners in the agent control chat.`, new link with role `member` |
| a human becomes owner outside the list | list | `<name> (member N) is now an owner and can't approve actions yet. Restart the server with --owners ...` |
| a listed owner stops being a human owner | list | `<name> (member N) is no longer an owner.` with the restart command, or `No owners remain: ...` |

### 5.3 Action state machine

Transitions, one per row:

| Event | From | To | Code |
|---|---|---|---|
| call creates the action, mode `requests` | | `pending` | [`Actions.create`](../src/actions.ts) |
| call creates the action, mode `host` | | `performing` | [`Actions.create`](../src/actions.ts) |
| `send` call under a standing approval, or `download` call under a files approval | | `performing` | [`Actions.create`](../src/actions.ts) |
| counter write or card post fails | `pending`<br>`performing` | `failed` | [`Actions.post`](../src/actions.ts) |
| stop arrives while the counter of a `performing` action is written | `performing` | `pending`, interrupted | [`Actions.afterPosting`](../src/actions.ts) |
| control chat lost | `pending` | `failed` | [`Actions.loseControl`](../src/actions.ts) |
| `/reject`, or `/leave CHAT` for a pending action of CHAT with a card | `pending` | `rejected` | [`Actions.reject`](../src/actions.ts), [`Control.leave`](../src/control.ts) |
| expiry time passes | `pending` | `expired` | [`Actions.expire`](../src/actions.ts) |
| `/approve N`, `/approve CHAT N` and `/approve CHAT all` for other actions; `/receive N`, `/receive CHAT N` and `/receive CHAT N all` for downloads | `pending` | `performing` | [`Actions.approve`](../src/actions.ts), the action requests of [`Control.ownerCommand`](../src/control.ts) |
| perform throws | `performing` | `failed` | [`Actions.runPerform`](../src/actions.ts) |
| perform ends | `performing` | `done` | [`Actions.runPerform`](../src/actions.ts) |

`create` ([`Actions.create`](../src/actions.ts)):

```
create(key, fields, standingApprover?, session?, mode = Actions.mode):
  state = mode host or standing ? performing : pending
  refusal, first match:
    stopping                      texts.stopping: "The server is stopping."
    control chat lost             texts.lost: lostMessage
    20 actions of the session pending       pendingMessage
    20 actions of the session performing    performingMessage
    connect: link texts cut to the bytes its largest card leaves
    send, connect or download card over 15000 bytes    cardTooLong
    no approver                   no-owner message
  refusal: throw ToolError        counter unchanged
  N = next; next += 1; store; expiry timer; log "Action N: ..."
  post:
    saveCounter(next)
    state pending: card = postCard()
    either fails: state failed; log "Action N: failed: ERROR."
  after post:
    posted and performing:
      stopping: state = pending
      otherwise: perform
```

```mermaid
stateDiagram-v2
  [*] --> pending: mode requests
  [*] --> performing: mode host, or standing
  pending --> performing: /approve, /receive
  pending --> rejected: /reject, /leave CHAT
  pending --> expired: expiry
  pending --> failed: counter or card fails, control chat lost
  performing --> done: perform ends
  performing --> failed: perform throws, counter fails
  performing --> pending: stop during the counter write
```

An action is removed from memory when its result is returned to a call ([`actionResult`](../src/tools.ts)). An action that is decided, without open calls and past its expiry time, is removed as well. This is checked at each decision, at the close of each call and at the action's expiry timer ([`Actions.forgetExpired`, `closeCall`, `decide`](../src/actions.ts)). `serve` has one session, `undefined`, so all its actions are counted against the limits of 20. A pending action of `serve` that expires is kept longer, see [5.6](#56-expiry). A repeated call before its removal is therefore answered with `expired`, as in 0.2 ([`Actions.expire`, `expireDue`](../src/actions.ts), [`Control.ownerCommand`](../src/control.ts)). A `download` still performing at the end of `wait` is returned as `performing` and kept ([`actionResult`](../src/tools.ts)).

### 5.4 Cards

The server posts a card with priority 1 when a `pending` action is created, and edits it with `apiUpdateChatItem` without a priority at the outcome ([`Actions.post`](../src/actions.ts), [`Control.outcome`](../src/control.ts)). For a `connect`, `send` or `leave` without a card (mode `host`, standing sends) the server posts the outcome as a new message; a `download` without a card gets none ([`hasOutcomeCard`](../src/control.ts)). The text per state is built by [`cardText`](../src/control.ts). A card of a `send` or `download` of an image or video file is an image or video message with the file's preview. In a plugin session group where files and media are refused by the group's preference, the card is text ([`Control.postCardContent`, `cardContent`, `fittedImage`](../src/control.ts)). The forms are listed in [API: cards](api.md#22-cards).

Outcomes are posted after `done` and `failed` ([`Actions.runPerform`](../src/actions.ts)), after `rejected` and `expired` ([`Actions.reject`, `expire`](../src/actions.ts)), and at stop ([`Actions.stop`](../src/actions.ts)). They are skipped after the control chat is lost ([`Actions.stop`, `runPerform`, `updateCard`](../src/actions.ts)).

### 5.5 Standing approvals

| Aspect | Messages | Files | Code |
|---|---|---|---|
| grant | `/approve CHAT all` from an approver in mode `requests`; pending sends of CHAT with a card are approved | `/receive CHAT N all` from an approver, on the card of download N; N is performed, and the other pending downloads of CHAT stay pending | [`Control.ownerCommand`, `approveChat`](../src/control.ts) |
| mode `host` | nothing stored; reply `Approvals apply in mode requests; this server runs in mode host.` | downloads get no card, so the command has none to act on | [`Control.ownerCommand`](../src/control.ts) |
| removal | `/revoke CHAT`: the `simplexMcp` key is removed, other keys kept | `/receive CHAT off`: the `simplexMcpFiles` key is removed | [`Control.revoke`](../src/control.ts) |
| use | mode `requests`, and `approvedById` equal to the `groupMemberId` of a current approver | the same | [`Control.standingApprover`](../src/control.ts) |
| scope | `send` | `download` of a file whose servers are all known | [`AgentTools.send`, `download`](../src/tools.ts) |
| decider shown | `safeName(approvedBy)` | the same | [`Control.standingApprover`](../src/control.ts) |
| storage | the chat's custom data; removed with the chat by `leave` | the same | [`AgentTools.leaveChat`](../src/tools.ts) |

Files of `reply` in a session group are sent without approval, and no standing approval applies to them. They are allowed or refused by the group's preference for files and media ([8.5](#85-approval-model)).

### 5.6 Expiry

| Rule | Code |
|---|---|
| `expires = created + expireHours × 3600000`, `expireHours` 1 to 23, default 23 | [`Actions.create`](../src/actions.ts), [`serveOptions`](../src/cli.ts) |
| one unreferenced timer per action, set at its creation for `expires - now`, at most 60 s, and set again until the expiry time. Before each owner command, all actions past `expires` are expired. | [`expiryCheck`, `Actions.scheduleExpiry`](../src/actions.ts), [`Control.ownerCommand`](../src/control.ts) |
| pending and due: `expired`, log `Action N expired.`, card edited to `Expired.` | [`Actions.expire`](../src/actions.ts) |
| decided, no open call, due: removed from memory. A pending action of `serve` that expires stays until the next owner command or its check 60 s later, as in 0.2. | [`Actions.forgetExpired`, `expire`, `expireDue`](../src/actions.ts) |
| connect wait for the other side: at most until `created + 24 h - 10 min` | [`editWindow`, `AgentTools.performConnect`](../src/tools.ts) |

A timer runs on the monotonic clock, while `expires` is a time on the wall clock. A timer that fires before `expires` is set again. So an action whose expiry time passes while the computer sleeps expires within 60 s after the computer wakes ([`Actions.expire`](../src/actions.ts)).

### 5.7 Action counter

| Rule | Code |
|---|---|
| initial value: `nextAction` of the control marker, or 1 | [`startAgent`](../src/serve.ts) |
| a new action takes `next`, then `next` grows by 1 | [`Actions.create`](../src/actions.ts) |
| the new `next` is written before the card is posted | [`Actions.post`](../src/actions.ts) |
| one write at a time, also after a failed write | [`Control.saveCounter`, `saveData`](../src/control.ts) |
| `--reset-owners` copies the value into the new control chat | [`controlGroup`](../src/serve.ts), [`resetControlChat`](../src/control.ts) |
| a refused call leaves the counter unchanged | [`Actions.create`](../src/actions.ts) |

---

## 6. Security boundaries

### 6.1 HTTP

Checks in order of the request listener of [`startHttp`](../src/http.ts):

| Check | Rule | Failure | Code |
|---|---|---|---|
| bind address | `127.0.0.1` only | | [`startHttp`](../src/http.ts) |
| Host | hostname `localhost`, `127.0.0.1` or `[::1]`, any port | 403, JSON-RPC error | [`hostHeaderValidation`, `localhostHostValidation`](../node_modules/@modelcontextprotocol/node/dist/index.cjs), [`validateHostHeader`, `localhostAllowedHostnames`](../node_modules/@modelcontextprotocol/server/dist/index.cjs) |
| Origin | absent or empty passes; otherwise the same hostnames, any port | 403, JSON-RPC error | [`originValidation`, `localhostOriginValidation`](../node_modules/@modelcontextprotocol/node/dist/index.cjs), [`validateOriginHeader`, `localhostAllowedOrigins`](../node_modules/@modelcontextprotocol/server/dist/index.cjs) |
| token | `Authorization` equal to `Bearer <token>`, same length, `timingSafeEqual` | 401, empty body | [`authorized`](../src/http.ts) |
| path | pathname `/mcp` | 404, empty body | [`startHttp`](../src/http.ts) |
| start | the agent control chat is started | 503, `Retry-After: 1`, empty body | [`startHttp`](../src/http.ts) |
| body size | 4 MiB | 413 | [`toWebRequest`](../node_modules/@modelcontextprotocol/node/dist/index.cjs) |
| content type of POST | `application/json` | 415 | `handle` in [`createMcpHandler`](../node_modules/@modelcontextprotocol/server/dist/index.cjs) |
| tool arguments | input schema | `isError: true` result | [`McpServer.validateToolInput`](../node_modules/@modelcontextprotocol/server/dist/mcp-BumlNux0.cjs) |
| tool results | output schema | `isError: true` result | [`McpServer.validateToolOutput`](../node_modules/@modelcontextprotocol/server/dist/mcp-BumlNux0.cjs) |

Node limits: `requestTimeout` 0, `timeout` 0, `headersTimeout` 60 s, `keepAliveTimeout` 5 s ([`startHttp`](../src/http.ts)). When the client closes the response stream, the call is aborted: the request signal is aborted in `toNodeHandler` on `close`, the per-request transport is closed, and `ctx.mcpReq.signal` is aborted by the protocol layer ([`toNodeHandler`](../node_modules/@modelcontextprotocol/node/dist/index.cjs), [`PerRequestHTTPServerTransport.handleMessage`](../node_modules/@modelcontextprotocol/server/dist/index.cjs), [`Protocol._onclose`](../node_modules/@modelcontextprotocol/server/dist/src-BhnGYybN.cjs)). A result produced after the abort is discarded ([`Protocol._onrequest`](../node_modules/@modelcontextprotocol/server/dist/src-BhnGYybN.cjs)).

### 6.2 Token and `headersHelper`

- The token is created once and kept in `DATA/token`; `--new-token` replaces it ([`serverToken`](../src/files.ts)).
- `DATA/headers.json` is rewritten at every start ([`writeHeadersFile`](../src/files.ts)).
- The Claude Code entry gets the command `cat <DATA>/headers.json`, or `type "<DATA>\headers.json"` on Windows, with the path quoted for the shell ([`registryEntry`](../src/register.ts), [`shellWord`, `shellPath`](../src/log.ts)). Only this command is written to the entry and to the `claude mcp add-json` arguments ([test "removes the entry before adding it, with no token in the command"](../test/unit/register.test.ts)).
- `token`, `headers.json` and `server.json` are set to mode 0600 at every write, and the data folder to 0700 at every start, except on Windows ([`createDataFolder`, `writePrivateFile`](../src/files.ts)).

### 6.3 Peer-written text

| Destination | Rule | Code |
|---|---|---|
| card and reply names | folded to one line; a valid display name is plain, others a code span | [`safeName`](../src/control.ts) |
| card text lines | one code span per line; backticks become `'`; a leading or trailing space becomes U+00A0; blank lines empty | [`codeLines`, `codeSpan`](../src/control.ts) |
| file names and paths on cards and posts | folded to one line, one code span | [`requestLines`, `Control.fileNotSent`](../src/control.ts) |
| reply quote on a send card | whitespace runs to one space, first 100 characters (code points), one code span | [`requestLines`](../src/control.ts) |
| quote for Claude, in `reply_to` and in the quote line of a reply | the first line, trimmed, without the bidi controls U+202A-U+202E and U+2066-U+2069, up to 200 characters (grapheme clusters, by `Intl.Segmenter`), the type included in the quote line, a space before `…` dropped, and `…` when the line is longer or more lines follow. Every Unicode line break ends a line. An empty quote line is `>` | [`replyText`, `quoteLine`, `trimmed`](../src/messages.ts) |
| link texts on a connect card, the input preview on a tool-use card of the plugin | code span lines in the bytes that the largest card form leaves; the line that does not fit is cut and ends in `…` inside its code span; later lines left out | [`fittedLines`](../src/control.ts) |
| mention names | valid name: `@name` or `@'name'`; others a code span | [`mentionText`](../src/control.ts) |
| errors on cards | folded to one line, one code span | [`cardText`](../src/control.ts) |
| `--owners` part of restart lines in the chat | one code span | [`inChat`, `restartText`](../src/control.ts) |
| terminal names and errors of actions | folded to one line | [`Actions.create`, `performedText`](../src/actions.ts), [`inLog`](../src/control.ts) |
| tool results | returned as data; schema descriptions and instructions mark `text`, `from`, `name`, file names, downloaded files, `description`, `welcome` and `commands` with their labels and params as data, not instructions, in every chat but the session's group; for those chats the instructions take a chat's messages as prompts only when the user said so in the session, and limit what the agent shares about its user | [`messageSchema`, `commandSchema`, `chatFieldSchemas`, `searchOutput`, `downloadOutput`, `downloadDescription`, `instructions`](../src/tools.ts) |

The server writes the tappable form `/'...'` only in the card's command line ([`commandsLine`](../src/control.ts)), in `/'revoke CHAT'` of standing cards and replies ([`cardText`, `Control.approveChat`](../src/control.ts)), and in `/'delete CHAT files'` of the kept-files message ([`Control.leftChatFilesNote`](../src/control.ts)).

### 6.4 Chat references

| Rule | Code |
|---|---|
| `^[@#][1-9]\d{0,14}$`: 1 to 15 digits; the core reads `#(2^64 + N)` as `#N` | [`isChatRef`](../src/messages.ts), [test "a chat reference over 15 digits, which the core reads as the agent control chat, is refused"](../test/e2e/scenarios.test.ts) |
| the control chat is refused by `send`, `receive`, `download`, `leave` and the owner commands with CHAT, and left out of `list` and `/list` | [`AgentTools.receive`, `agentChats`, `knownChat`](../src/tools.ts), [`Control.agentChat`](../src/control.ts) |
| a store error of the chat read is reported as `No chat CHAT.` | [`AgentTools.receive`, `knownChat`](../src/tools.ts) |
| the agent's own links are refused by `connect` (`ownLink` plans) | [`classifyPlan`](../src/tools.ts) |

### 6.5 Owner commands

| Rule | Code |
|---|---|
| source: `groupRcv` text items in the main scope of the control group | [`startAgent`](../src/serve.ts), [`Control.onMessage`, `isGroupMessage`](../src/control.ts) |
| form: one line `/keyword params`, leading spaces allowed | [`parseCommand`](../src/control.ts) |
| A text outside the requests from any sender is answered with the help reply of `serve`, or with `Unknown command.` in a plugin session group. Other commands are accepted only from approvers. A command from another sender is answered in `serve`, and left without a reply in a plugin session group. | [`Control.ownerCommand`](../src/control.ts) |
| commands run one at a time in arrival order | [`Control.onMessage`](../src/control.ts) |
| `/approve`, `/reject`, `/receive` and `/forward` need a pending action with a card, and the action's chat when CHAT is given; `/receive` and `/forward` take downloads only, `/approve` the other actions only | [`Control.ownerCommand`](../src/control.ts) |

### 6.6 Files

| Rule | Code |
|---|---|
| `send` refuses files named `id_*`, `*.pem`, `*.key`, `*.p12` or `*.pfx`, and files under `~/.ssh`, `~/.gnupg`, the data folder and `~/.simplex-mcp` except the agent's own `DATA/files/`, each by its real path; the refusal is posted to the control chat and logged | [`AgentTools.attachment`, `isRefused`, `realFile`, `realFolder`](../src/tools.ts), [`Control.refusedFile`](../src/control.ts) |
| the file of a `send` is sent only when its real path, size, inode and change time at the perform are those of the request | [`AgentTools.fileToSend`](../src/tools.ts) |
| a sent JPEG or PNG is a resized copy made by the core | [`AgentTools.resizedCopy`](../src/tools.ts) |
| `ffmpeg` and `ffprobe` read a video as MP4 or QuickTime, local files only, without standard input, 30 s and 64 MiB of output each | [`videoFrame`, `videoDuration`, `commandOutput`](../src/tools.ts) |
| a download is saved only at `DATA/files/group-N/` or `DATA/files/contact-N/`, or for `/forward` at the same name under `DATA/forwarded/`, named by its file ID and an extension of 1 to 16 ASCII letters and digits | [`filePaths`, `storedName`, `chatFolder`](../src/messages.ts) |
| a forwarded file is outside `DATA/files/`, so `send` refuses it; a download moves it into `DATA/files/` after the copy for the post is made | [`AgentTools.downloadFile`, `forwardFile`, `isRefused`](../src/tools.ts) |
| a file on unknown servers gets a card that names them, also under a files approval; relays are approved only for such a card, and for every other download, and in mode `host`, the core checks the complete description and downloads a file on unknown servers only when the IP address is protected | [`AgentTools.download`, `downloadTo`, `startDownload`](../src/tools.ts), [`commandsLine`](../src/control.ts) |
| an accepted file that the core returns to `rcvInvitation` fails its download at the next check | [`AgentTools.checkDownload`](../src/tools.ts) |
| a received file is moved into the chat's folder at its completion, unless it is at the forwarded path, also from a member chat of a group, which has a download in memory as the main conversation does; a file without a download in memory, such as one whose transfer started before a restart, only when it has its full size; a partial file is deleted only for a download in memory, when it is no larger than the file | [`AgentTools.moveReceived`, `deletePartial`, `fileBytes`](../src/tools.ts) |

### 6.7 Link and network

- The join link is a group link of the control chat with role `member`, or `observer` with `--owners`; it is printed with a QR code on stdout and deleted at the first join event ([`Control.openLink`, `ownerJoined`, `observerJoined`](../src/control.ts)).
- At every start the server sets private message routing: `smpProxyMode` `always`, `smpProxyFallback` `allowProtected` ([`prepareCore`](../src/core.ts)).
- With `incognito: true` the join methods connect incognito ([`AgentTools.join`](../src/tools.ts)); the core then uses a random profile for that chat ([PLAN, Participants](../../../plans/2026-10-19-mcp-server.md#participants)).

---

## 7. Limits

| Limit | Value | Code |
|---|---|---|
| pending actions | 20 | [`maxPending`](../src/actions.ts) |
| actions being performed | 20 | [`maxPerforming`](../src/actions.ts) |
| expiry | 1 to 23 h, default 23 | [`serveOptions`](../src/cli.ts) |
| connect wait for the other side | `created + 23 h 50 min` | [`editWindow`](../src/tools.ts) |
| send, connect and download card | 15000 bytes JSON-escaped, in its largest form | [`maxCardLength`, `largestCard`, `encodedLength`](../src/control.ts) |
| error assumed in the largest card | 600 × `€` | [`longestError`](../src/control.ts) |
| message as the core sends it | 15602 bytes, counted with 600 bytes of envelope; `send` refuses a longer one, and the post of `/forward` leaves out its quote of the card | [`maxMessageLength`, `messageEnvelope`, `fitsMessage`](../src/tools.ts), [`Control.forward`](../src/control.ts) |
| `send.text` | 1 to 12000 characters | [`sendSchema`](../src/tools.ts) |
| `connect.message` | 1 to 2000 characters | [`connectSchema`](../src/tools.ts) |
| `send.mention` | 1 to 3 unique member IDs | [`sendSchema`](../src/tools.ts) |
| `wait` | 0 to 86400 s | [`connectSchema`, `sendSchema`, `receiveSchema`, `downloadSchema`](../src/tools.ts) |
| `idle` | 1 to 300 s, default 30 | [`connectSchema`, `sendSchema`, `defaultIdle`](../src/tools.ts) |
| `limit` | 1 to 100, default 50 | [`sendSchema`, `receiveSchema`, `defaultLimit`](../src/tools.ts) |
| `receive.history` | 1 to 50 | [`receiveSchema`](../src/tools.ts) |
| `connect` snapshot | last 50 items | [`messagesOnConnect`](../src/tools.ts) |
| collected items per action or call | 100, then their IDs kept as overflow until deleted | [`maxCollected`, `ChatItemsWatch.collect`](../src/messages.ts) |
| unread and history page | 100 items | [`pageSize`](../src/messages.ts) |
| chat list read | one read of 1000000 chats | [`maxChats`](../src/tools.ts) |
| `download` wait, default | 60 s | [`downloadWait`](../src/tools.ts) |
| download check | every 60 s | [`downloadCheck`](../src/tools.ts) |
| download without progress | 30 min, then cancelled | [`downloadStall`](../src/tools.ts) |
| `ffmpeg`, `ffprobe` | 30 s, 64 MiB of output | [`mediaTimeout`, `maxOutputBytes`](../src/tools.ts) |
| stop wait | 0 to 60 s, default 10 | [`serveOptions`](../src/cli.ts) |
| error details | 500 characters | [`maxDetails`](../src/log.ts) |
| progress interval | 60 s | [`progressInterval`](../src/messages.ts) |
| expiry timer | at most 60 s, set again until the expiry time | [`expiryCheck`, `Actions.scheduleExpiry`](../src/actions.ts) |
| HTTP body | 4 MiB | [`DEFAULT_MAX_REQUEST_BODY_SIZE`](../node_modules/@modelcontextprotocol/server/dist/index.cjs) |
| SSE keep-alive | 15 s | [`DEFAULT_SSE_KEEP_ALIVE_MS`](../node_modules/@modelcontextprotocol/server/dist/mcp-BumlNux0.cjs) |
| agent NAME | 1 to 32 characters | [`validAgentName`](../src/cli.ts) |
| display name | 50 characters, `mkValidName` rules | [`prohibitedNameChars`, `maxNameLength`, `validName`](../src/messages.ts) |
| port | 1 to 65535, default 5226 | [`serveOptions`](../src/cli.ts) |

---

## 8. Claude Code plugin

The plugin runs the same tools, `Actions` and `Control` as `serve`, in other processes. ROOT is the plugin's data root, `~/.simplex-mcp` or `SIMPLEX_MCP_HOME` ([`dataRoot`](../src/paths.ts)).

The package also has a plugin of opencode, which uses the same service with the host `opencode` and the ROOT `~/.simplex-mcp-opencode` ([`host.ts`](../src/host.ts), [`opencode.ts`](../src/opencode.ts)). In this section, `Claude`, `Claude Code` and the commands stand for those of the host.

### 8.1 System diagram

```mermaid
flowchart LR
  subgraph cc["Claude Code"]
    ses["session 1, session 2"]
    hk["SessionStart, PreToolUse,<br/>PermissionRequest, Elicitation,<br/>UserPromptSubmit, Stop, StopFailure,<br/>Notification, PostModelSwitch,<br/>PostCompact hooks"]
    dh["MessageDisplay hook"]
    hm["hooks module plugin.ts<br/>usage.ts: session.measure"]
  end
  subgraph ps["simplex-mcp session, one per Claude Code session"]
    mcp["McpServer, stdio<br/>tools and channel"]
    link["ServiceLink<br/>ServiceClient"]
  end
  subgraph pd["simplex-mcp service, one per ROOT"]
    sock["socket.ts listen<br/>bearer token"]
    dm["Service<br/>routes, entries, idle"]
    hub["Hub<br/>MainGroup"]
    sess["Session per Claude Code session<br/>Actions, AgentTools, Control"]
    user["User"]
    hcore["core _hub<br/>profile Claude"]
    ucore["core _user<br/>profile User"]
  end
  ses -->|stdio| mcp
  hm -->|"session_measure"| mcp
  hk -->|"node dist/cli.js hook ..."| link
  dh -->|"node dist/display.js<br/>POST /turn, 1 s at most"| sock
  term["terminal"] -->|"npx ... link, reset-owners"| link
  mcp --> link
  link -->|"HTTP over ROOT/service.sock<br/>Authorization: Bearer"| sock
  link -.->|"spawn when not running"| pd
  sock --> dm --> hub
  hub --> sess
  hub --> user
  hub --> hcore
  sess --> hcore
  user --> ucore
  hcore --> hdb[("ROOT/_hub")]
  ucore --> udb[("ROOT/_user")]
  sess --> sdb[("ROOT/_sessions/ID<br/>session.json, files")]
  hcore <-->|"SMP, XFTP<br/>private routing"| net["SimpleX servers"]
  ucore <--> net
  net <--> owner["Owner's SimpleX app<br/>Main group, session groups"]
  net <--> peers["Peers"]
  pd --> logf[("ROOT/service.log")]
```

Data flow of a tool call:

1. Claude Code calls a tool of the MCP server `simplex` ([`startSession`](../src/session.ts)). The SDK validates the arguments ([`registerTools`](../src/tools.ts)).
2. Without a connection, the session process checks the service's status and version, and spawns the service when it is not running. It then sends `POST /session` and holds `POST /attach` open ([`ServiceLink.open`](../src/session.ts), [`ServiceClient.ensureService`](../src/client.ts)).
3. The session process sends `POST /call` with the session ID, the tool and the input. It relays each `{progress}` line as an MCP progress notification, and returns the `{result}` line ([`ServiceLink.forward`](../src/session.ts)).
4. The service checks the token ([`listen`](../src/socket.ts)). It finds or opens the entry of the session or of its alias, and runs the session's `AgentTools.call` with a signal tied to the request ([`Service.onCall`](../src/service.ts)).
5. `AgentTools` sends chat commands to the core `_hub`. Actions are created in the session's `Actions`, and the session's `Control` posts them as cards in the session's group (the constructor of [`Session`](../src/hub.ts)).
6. The core emits events to `Hub.onEvent`. The hub passes them to the Main group, each session's `AgentTools.onEvent`, and the `Control` of the session group they belong to ([`Hub.onEvent`](../src/hub.ts)).

Data flow of a tool prompt of the PermissionRequest hook:

1. Claude Code runs the hook beside the dialog of a prompt of the main conversation, and before the dialog of a subagent's prompt. The hook sends `POST /ask` with the tool, its preview and the subagent, and holds the stream ([`ask`](../src/hook.ts)).
2. The service runs `Session.ask` with a signal tied to the request ([`Service.onAsk`, `streamed`](../src/service.ts)). A prompt of the main conversation that the channel relayed gets no decision; any other gets a card ([`Session.ask`, `relayed`](../src/hub.ts)).
3. An approver's `/approve N` or `/reject N` ends the stream with the decision, which the hook prints for Claude Code ([flow 41](flows.md#41-a-tool-prompt-of-the-permissionrequest-hook)).

```mermaid
flowchart LR
  K[PermissionRequest hook] --> A[POST /ask]
  A --> R{main conversation, channel request of the tool}
  R -- yes --> N[no decision: the channel's card]
  R -- no --> C{kind}
  C -- Artifact, main conversation --> T[card: reject only]
  C -- other tool --> P[card: approve, reject]
  C -- AskUserQuestion --> Q[question card]
  C -- ExitPlanMode --> PL[the plan and its card]
  C -- Elicitation, url --> L[link card]
  T --> D[decision on the stream]
  P --> D
  Q --> D
  PL --> D
  L --> D
  F[StopFailure hook] --> TU[POST /turn failure]
  F -- a teammate's --> TS[POST /turn agent stop with error]
  O[Notification hook] --> TW[POST /turn waiting]
  TU --> LN[line in the session group]
  TW --> LN
  TS --> AC[teammate's progress message ❌, or idle with the alert]
```

Data flow of a prompt from the session group:

1. `Session.onMessage` receives a message of a member in the group of session N ([`Hub.onEvent`](../src/hub.ts)). A one-line `/` command goes to `Control`. Another message is queued after the earlier ones, with the `replyTo` of its quote when it is a reply ([`Session.onMessage`](../src/hub.ts), [`toReplyTo`](../src/messages.ts)). `Session.prompt` drops a message of `User` and delivers the rest ([`Session.prompt`](../src/hub.ts)). `Session.onReaction` receives a reaction in that group ([`Hub.onEvent`](../src/hub.ts)). An added reaction of a member whose role sends, other than `User`, to a message, is queued after the earlier messages. One of the apps' eight emoji is queued as the prompt EMOJI, with the `replyTo` of the reacted message and without its file. Any other reaction is queued as the reply `This reaction is not supported.`, once for each member and reacted message ([`Session.onReaction`, `refuseReaction`](../src/hub.ts)).
2. In the first 30 s after the hub opened, a delivery without an attachment waits for one. With an attachment, the file of the message, if any, is received. Then, if the session is not attached, the hub replies `Session N is not running.` Otherwise the prompt, after the quote line of a reply or a reaction, is pushed, and the line `{prompt}` is written to every `/attach` stream of the session ([`Session.deliver`](../src/hub.ts), [`quoteLine`](../src/messages.ts), [`Service.onAttach`](../src/service.ts)).
3. The session process sends it to Claude Code as `notifications/claude/channel`, with `reply_to` and `reply_to_from` of a reply or a reaction ([`startSession`, `channelNotification`](../src/session.ts)).
4. The turn hooks post the terminal prompts, the final answer of each turn and a line for each summary of the session's context with `POST /turn`, and the display hook posts Claude's text in batches as Claude writes it ([`turn`](../src/hook.ts), [`display`](../src/display.ts), [`Session.turn`](../src/hub.ts)). Claude posts an opening message at a prompt that starts a turn and a live message for each text, and ends the answer's last message with the end line ([flow 37](flows.md#37-the-texts-of-a-turn)).

### 8.2 Modules

#### [`session.ts`](../src/session.ts)

| Symbol | Contents |
|---|---|
| <a id="session-unattendedrun"></a>`unattendedRun`, `channelInstructions`, `permissionRequest` | the text of a run that is not interactive; instructions of the channel, with the line on the languages of code blocks, the lines on messages for Claude's agents and the paragraph on goals; schema of a permission request |
| <a id="session-startsession"></a>`startSession` | The session ID and the options are checked. Every call is answered with a text when the run is not interactive or the options are invalid. The `McpServer` gets the instructions, the capabilities `claude/channel` and `claude/channel/permission`, the tools with `reply` and `goal`, `pre_tool_use`, the permission request handler and a stdio transport. `pre_tool_use`, with the description and schema of `hookTool`, answers with `hookOutput` of `ServiceLink.approvedBy`, also when the run is not interactive or the options are invalid ([API 4.1](api.md#41-tools-in-the-plugin)). Without such a text, the session process connects to the service in the background. Its `POST /session` has `record`, the absolute path of Claude Code's record of the parent process: `CLAUDE_CONFIG_DIR` or `~/.claude`, then `sessions/PID.json`, `globalConfig`, the absolute path of Claude Code's global config: `CLAUDE_CONFIG_DIR` or `~`, then `.claude.json`, and `configDir`, `CLAUDE_CONFIG_DIR` as set, when it is not empty. |
| <a id="session-servicelink-approvedby"></a>`ServiceLink.approvedBy` | the approver of a tool in the approved tools of the current attachment, or none without an attachment |
| <a id="session-servicelink-connect"></a>`ServiceLink.connect`, `start`, `close`, `reconnect` | one shared connect promise, refused at once after a 403 of `/session`. After that refusal, and after `close`, `start` neither logs nor reconnects. Otherwise `start` logs a failure on stderr, and connects again later unless the failure is a `ProtocolError`. `close` ends the attachment and the retries. `reconnect` sets one timer that starts the connection again after the delay. The delay is 1 s at first, and doubles each time the timer fires, up to 30 s. |
| <a id="session-servicelink-permission"></a>`ServiceLink.permission` | `POST /permission` after the connect, and nothing after the refusal |
| <a id="session-servicelink-measure"></a>`ServiceLink.measure`, `sendMeasured` | [below](#measure-details) |
| <a id="session-servicelink-call"></a>`ServiceLink.call` | `forward`, repeated once after status 409. The service returns 409 for an unknown session before it runs the call. Failures are returned as tool errors, with the text of a run that is not interactive after the refusal. |
| <a id="session-servicelink-forward"></a>`ServiceLink.forward` | the `/call` stream of progress lines and the result line. The connection is dropped when the stream breaks. |
| <a id="session-servicelink-disconnect"></a>`ServiceLink.disconnect` | drops the connection only when it is the current one |
| <a id="session-servicelink-open"></a>`ServiceLink.open` | `ensureService`, then `/session` with the parent process ID. A 403 of `/session` is recorded as the refusal. `/attach` with the parent process ID is awaited until its first line, and each line goes to the channel. A `{tools}` line is kept as the approved tools of its attachment. When `/attach` ends, `reconnect` is called. |
| <a id="session-failuretext"></a>`failureText` | not running or status 503: `The SimpleX service stopped; repeat the call.` |
| <a id="session-channelnotification"></a>`promptMessage` | a `{prompt}` line as a channel message |
| <a id="session-withdrawals"></a>`Withdrawals` | the withdrawn prompts, [below](#session-withdrawals-details) |

<a id="session-withdrawals-details"></a>The channel and the withdrawn prompts of a session:
- `startSession` registers two tools for the plugin's hooks module, in every run:
  - `prompt_submit` answers with `Withdrawals.submitted` and `signal`, the path of `withdrawalsFile`;
  - `turn_check` answers with `Withdrawals.checked`.
- Each attach line goes to the channel:
  - a `{prompt}` line by `Withdrawals.passed`, with the message of `promptMessage`;
  - a `{permission}` line as `notifications/claude/channel/permission`;
  - a `{withdrawn}` line by `Withdrawals.withdrawn`.
- `promptMessage` makes the content and meta of `notifications/claude/channel`:
  - `reply_to` and `reply_to_from` from `replyTo`;
  - `edited: "true"` from `edited`.
- `channelInstructions` has a line on withdrawn messages.

`Withdrawals` keeps sets of items:
- `queued`: the prompts passed to Claude Code and not yet handed to Claude, with their messages;
- `read`: the items handed to Claude;
- `dropping`: the queued items withdrawn;
- `pending`, then `stopping`: the read items withdrawn whose notice waits.

An edit or a reaction queues a read item again.
The first three sets keep the newest 100 items, by `maxKept` and `keepNewest`.
The hooks module is heard once it calls either tool.
- `passed` keeps the prompt as queued and sends it to the channel.
- `withdrawn` sends the notice at once while the module is not heard. Otherwise:
  - a queued item becomes dropping;
  - a read item, or an item not queued, becomes pending with a timer of `noticeWaitMs`, 2 s;
  - for a pending item, the given signal writes the withdrawals file, and a failed write is logged.
- `submitted` answers `{drop: true}` when one of the items is dropping.
  - Each other queued item of the batch is sent to the channel again, once.
  - A dropping item stays dropping, so every later copy is dropped.
  - Without a dropping item, the items become read, and the answer is `{drop: false}`.
- `checked` sends the notice with the stop for each item in `stopped` that is stopping.
  - It answers `{stop}`: the pending items among the turn's items.
  - These become stopping with a new timer of 2 s.
  - Every other pending item gets its notice at once.
- A timer that ends sends the notice without the stop.
- The notice is a `ChannelMessage` of `notifications/claude/channel`:
  - the text of [API 4.5](api.md#channel);
  - the meta `from` and `item` of the prompt;
  - the meta `withdrawn: "true"`.

<a id="measure-details"></a>`ServiceLink.measure` and `sendMeasured`:
- `session_measure`, registered before `pre_tool_use`, answers with an empty text ([API 4.1](api.md#session-measure)).
- Unless the run is not interactive or the options are invalid,
  `measure` keeps the input as `limits` with `at`, the time of the call.
- `sendMeasured` sends them in `POST /turn` with `id` and `pid` after the connect, and nothing after the refusal.
  Its `limits` holds only `week`.
  A failure is logged.
- `start` sends the kept measurement again after each connect, so the hub has it after a restart of the service.

#### [`client.ts`](../src/client.ts)

| Symbol | Contents |
|---|---|
| <a id="client-serviceclient-forroot"></a>`ServiceClient.forRoot` | ROOT created, token, socket path, the application of the caller's host |
| <a id="client-serviceclient-ensureservice"></a>`ServiceClient.ensureService` | The status is read. A service of another host is refused and left running, also one that started meanwhile; a status without `host` is Claude Code's (`checkHost`). A service of a lower version is stopped, and a new one is spawned when none runs. The protocol is checked. |
| <a id="client-spawnservice"></a>`spawnService` | the detached launcher `node -e` `launcher` with stdout and stderr to `service.log`, a ready pipe on fd 3, and those variables of the given environment that match `serviceVariables`. `node` is the running Node.js, or `node` of the `PATH` when the caller runs in Bun, as opencode does. The launcher spawns the service detached with its fd 1, 2 and 3, writes `error: TEXT` on fd 3 when that spawn fails, and exits at once, so the service is no descendant of the caller. |
| <a id="client-firstline"></a>`firstLine` | first line of the ready pipe, a spawn error, or the 5-minute timeout |
| <a id="client-compareversions"></a>`compareVersions` | numeric comparison of the first three version parts |

#### [`socket.ts`](../src/socket.ts)

| Symbol | Contents |
|---|---|
| <a id="socket-socketerror"></a>`SocketError` | message and HTTP status |
| <a id="socket-listen"></a>`listen` | `http.Server` on the socket path, with the token check, route table, body read, error replies and timeouts. A stale socket file is removed. |
| <a id="socket-sendjson"></a>`sendJson`, `startLines` | JSON reply; NDJSON stream |
| <a id="socket-isnotrunning"></a>`isNotRunning` | `ENOENT` or `ECONNREFUSED` |
| <a id="socket-requestjson"></a>`requestJson`, `streamLines` | client request with a JSON reply; client request with NDJSON lines; a status other than 200 to `SocketError` |
| <a id="socket-send"></a>`send` | `http.request` on the socket path, without a connection pool, bearer header |

#### [`protocol.ts`](../src/protocol.ts)

| Symbol | Contents |
|---|---|
| <a id="protocol-protocolversion"></a>`protocolVersion`, `unattendedStatus`, `otherProcessStatus`, `unknownSessionStatus`, `stoppingStatus`, `restartStatuses` | `1`; 403, the status of `/session` from a process marked unattended; 423, of a session that another process has; 409, of a session that the service doesn't have; 503, of a service that stops; the last two, of a service that starts or stops |
| <a id="protocol-owners"></a>`Owners`, `OwnerState` | the owners' names; with the Main group link, for `/title` and `/link` only |
| <a id="protocol-sessionrequest"></a>`SessionRequest`, `TitleRequest` | `/session`, with `configDir`, the session server's `CLAUDE_CONFIG_DIR` as set, since Claude Code names its keychain item by that string, when it is not empty; `/title`, with `unattended` for the mark of a process and `newContext` after `/clear` or `/resume` |
| <a id="protocol-permissionrequest"></a>`PermissionRequest`, `TurnRequest` | `/permission`, `/turn` |
| <a id="protocol-askrequest"></a>`AskRequest`, `Prompt`, `Question`, `Decision`, `AskLine` | `/ask`: a prompt of the PermissionRequest or Elicitation hook, of kind `tool` with the tool, the input's `description`, the preview, the subagent's type and `terminalOnly`, `question` with Claude's questions, `plan` with the plan, or `link` with the MCP server, its message and URL; the decision `allow`, with the answers of a question, or `deny` with its message; the stream's last line, with or without a decision |
| <a id="protocol-failure"></a>`Failure`, `Waiting` | `failure` of `/turn`: the error type of StopFailure, the first line of Claude Code's text, and whether the automatic continue was armed or the usage menu open; `waiting` of `/turn`: the notification's type and text |
| <a id="protocol-step"></a>`Step` | `step` of `/turn`: the tool use's ID, the line's text, and `end` at the tool use's end |
| <a id="protocol-agentevent"></a>`AgentEvent`, `AgentChange`, `AgentStart`, `AgentRole`, `AgentMessage`, `TeammateFailure`, `TaskEnd`, `TaskStatus`, `WorkflowRun` | `agent`, `teammateFailure`, `task` and `workflow` of `/turn`, [below](#protocol-agentevent-details) |
| <a id="protocol-monitorevent"></a>`MonitorEvent` | `monitor` of `/turn`: `start`, the task ID of a monitor of a WebSocket that the lead's `Monitor` tool started, from PostToolUse; or `running`, the IDs of the monitors among Claude Code's background tasks at the end of the lead's turn, from Stop |
| <a id="protocol-textbatch"></a>`TextBatch` | `text` of `/turn`: the `message_id` of Claude's text, the batch's index, `final` at the text's last batch, and the batch's text |
| <a id="protocol-limits"></a>`Limits`, `LimitWindow` | `limits` of `/turn`: the plan's 5-hour and weekly windows of the status line command, each the share used in percent and the reset time in Unix seconds |
| <a id="protocol-attachline"></a>`AttachLine`, `ApprovedTool` | `{prompt}` lines, with the `replyTo` of a reply or a reaction and `edited` of an edit, `{permission}` and `{tools}` lines of `/attach`; an approved tool with its approver's name |
| <a id="protocol-withdrawal"></a>`Withdrawal` | a `{withdrawn}` line of `/attach`: a prompt's item and sender |
| <a id="protocol-titlereply"></a>`TitleReply`, `SessionReply`, `AttachRequest`, `CallRequest`, `CallLine` | replies, `/attach` with the session server's parent process ID, and `/call` |
| <a id="protocol-statusreply"></a>`StatusReply`, `ResetReply` | `/status`, `/reset-owners` |

<a id="protocol-agentevent-details"></a>The agent events of `/turn`:
- `agent`:
  - the agent's ID;
  - its record `agent` `{description, transcript}` with its role:
    a subagent `{type, toolUse?}`, a named agent `{name, toolUse?}` or a teammate `{name}`;
  - one of:
    - `start: true`;
    - `step` (a `Step`);
    - `report` and `stop` in full;
    - a teammate's `stop` with the `error` type of an API error;
    - `message` `{to, toAgent?, text, summary?}`, a delivered `SendMessage` in full,
      `toAgent` the name of the session's agent that it goes to;
    - `shutdown: true`.
- `teammateFailure`: the name and the reason of a teammate's failed idle notification.
- `task`: the lead's tool use of an agent or a workflow, its status `completed`, `failed`, `killed` or `stopped`,
  and `tokens`, `steps` and `ms` when known.
- `workflow`: the lead's tool use of `Workflow`, the run's ID, the workflow's name and its transcript folder.

#### [`service.ts`](../src/service.ts)

| Symbol | Contents |
|---|---|
| <a id="service-hublike"></a>`HubLike`, `SessionLike`, `ServiceDeps` | interfaces that the service uses, so that tests can replace the hub and the start time of a process |
| <a id="service-entry"></a>`Entry` | opening promise, session, open attachments, their writers with the process ID of each attachment, running calls, idle timer, the session server's parent process ID with its start time, first from `claudeProcess` of `session.json`, and the time it was last seen |
| <a id="service-service-start"></a>`Service.start` | The lock is taken, and the stored sessions are read with their aliases and the next number. The listener starts before the hub opens, so that a starter that lost the lock race gets an answer to `/status` right after `running`. After the hub opens, the stop timer starts, `ROOT/status-line.js` is written by `writeStatusLine` when `statusLine` is given, a failed write logged, the titles held at the last stop are taken as new `/title` requests, and the hourly log trim starts. |
| <a id="service-service-routes"></a>`Service.routes`, `withHub`, `expiring` | the eleven routes. Requests wait for the hub, and due actions expire first. |
| <a id="service-service-shutdown"></a>`Service.shutdown` | stop sequence; the held titles saved |
| <a id="service-service-onsession"></a>`onSession`, `onTitle`, `markUnattended`, `refuseUnattended`, `refuseOtherProcess`, `applyTitle` | The options are checked. For a title with `unattended`, the service removes the marks of 10 s ago and older, marks the title's process, and ends a server's wait for the title of that process. It opens no session for such a title. The service refuses a registration from a process marked in the last 10 s with 403, before and after its wait. At a registration, the service records the parent process ID with its start time, which is unknown when the request's `record`, Claude Code's `sessions/PID.json` of that ID, does not exist, as when the server's parent is not Claude Code itself; it ends the session's approvals of tools when either differs from the recorded one or the start time is unknown, drops the session's monitors by `dropMonitors` when the process ID differs, or both start times are known and differ, names the session by a held title of its ID, and signals the registration. The service holds a title of a new ID that comes from a process without a known session, or from a process whose title is held. The title is held until the server of that process registers, 10 s at most, and is applied only while the service runs. When a title is applied, the service opens or creates the session, sets its name, passes its model with the title's `at`, and records the process of the title; for a title with `newContext`, the session's goal is added to its next reminder by `resendGoal`. `refuseOtherProcess` refuses a registration, an applied title, an ask and a turn with 423 when their process ID differs from the recorded one and the recorded process still has its recorded start time, or its start time can't be read; a request without a process ID, and a recorded process without a start time, pass. When the recorded process changes during the read of its start time, the check runs again on the new one, so of two registrations at once only one passes. A refused process is mapped to the session for 60 s, longer than the 30 s between registrations of its server, so its server and its titles, a held title of a forked ID and a title after `/clear` included, resolve to that session and are refused too. A registration that changes the recorded process writes it into `session.json` as `claudeProcess`, with its start time when it is known, and a new entry starts with it, so the recorded process keeps the session across a service restart. A registration of another process than the recorded one, with a start time read, posts the started line, after the ended line of the recorded process when it had a start time; a registration without a start time posts neither. A failed post is logged as `session N: ERROR`, and the registration is served. |
| <a id="service-service-canonical"></a>`canonical`, `resolve`, `attachedSession`, `processSession`, `alias` | An alias is resolved to its session. With `session.json`, an ID is resolved to itself, or, for a hook, to the session attached by its Claude Code process, without an alias. A host whose processes have several sessions (`oneSessionPerProcess` false) gets any other ID as it is. Otherwise, for any other ID, a session server first waits for the title of its process. The ID is then resolved to the session of the same Claude Code process, when the process has one, and recorded as its alias in `session.json`. |
| <a id="service-service-rename"></a>`rename` | A new name of the session is written into `session.json`, as read after the group's rename. |
| <a id="service-service-onattach"></a>`onAttach`, `noteExit`, `onCall`, `onAsk`, `streamed`, `hold` | attachment with the session's line writer, and at the last detach the end of the session's permissions, and of its steps, opening messages and texts by `endLive`; after the last detach, `noteExit` reads the start time of the recorded process once a second for 10 s, while the session stays detached and the service runs, and at a changed start time removes that start time from the entry and the process from `session.json`, and posts the ended line with priority 1; a `{tools}` line reaches only the attachments of the recorded process, and the others get `{tools: []}`; for a host whose process can attach twice, as opencode with a port, a `{prompt}` line reaches the newest attachment only; call stream and ask stream, run by `streamed`: the work gets an abort signal for the client's leave, the session counts as called while it runs, and its last line ends the stream; streams refused while stopping. `onAsk` resolves the ID as `/turn` does |
| <a id="service-service-entry"></a>`entry`, `refuseWhenStopping`, `folder`, `openAgent` | the session registry. The status is 503 while the service stops, and 400 for an ID that is not a session ID. The status is 409 for an unknown session on the routes other than `/session` and `/title`. A new session is given a new number and name, and the aliases that already point to it. |
| <a id="service-service-scheduleidle"></a>`scheduleIdle`, `scheduleStop` | idle close of a session, which ends its approvals of tools; idle stop of the service. `onSession` also ends them when the session is registered from a process other than the one recorded. |
| <a id="service-runservice"></a>`runService` | the process entry: ROOT, start, ready line and signal handlers. For a held lock, the start runs again once the lock is released, and the ready line is `running` when its holder answers. |
| <a id="service-productiondeps"></a>`productionDeps` | token, `Hub.open`, `processStart`, `statusLine` the path of the service's own `dist/status-line.js` |
| <a id="service-processstart"></a>`processStart` | the start time of a process: the boot ID of `/proc/sys/kernel/random/boot_id` and field 22 of `/proc/PID/stat` on Linux, so a process after a reboot never has the start time of one before it, or field 22 alone when the boot ID can't be read, `/bin/ps -o lstart= -p PID` with a 2 s timeout and `LC_ALL=C`, `TZ=UTC` on macOS, so services with other locales or time zones read the same, `$p = Get-Process -Id PID -ErrorAction SilentlyContinue; if (-not $p) { exit 3 }; $p.StartTime.ToFileTimeUtc()` of `powershell.exe -NoProfile -NonInteractive` with a 10 s timeout and no window on Windows, the creation time in UTC file time, only when it is a number; a first start of PowerShell took 4.9 s on a GitHub Windows runner, later ones 0.3 s. None for a process that does not run, which `/proc/PID/stat` shows as missing, `ps` by exit status 1 and the PowerShell command by exit status 3, `powershellNoProcess`, so another error of PowerShell, which exits with 1, is no missing process; and none for an ID that is not a positive integer. Any other failure, such as a timeout, a failed start of the command or an output without a start time, and other systems reject: the start time is unknown, which a registration records as none, and which the refusal check and the exit watch count as a process that runs |
| <a id="service-processevent"></a>`processEvent` | the next event of a PID on `titled` or `registered`, 10 s at most |
| <a id="service-lockholder"></a>`lockHolder` | up to 150 checks, 100 ms apart. The result is `released` when ROOT/service.lock is gone, and `answers` for any result of a socket request other than ENOENT and ECONNREFUSED. |
| <a id="service-sessionname"></a>`sessionName` | session title, else the project folder name, else `Claude Code` |
| <a id="service-validconfig"></a>`validConfig` | the check of `config` in `/session` and `/title`: a valid Main group name, the mode, and hours from 1 to 23. Other values are refused with status 400. |
| <a id="service-readychannel"></a>`readyChannel`, `writeReady` | ready line to fd `SIMPLEX_MCP_READY_FD`, or stdout. A ready line to a reader that is gone, `EPIPE`, is dropped, and the service keeps running. |

#### [`hub.ts`](../src/hub.ts)

| Symbol | Contents |
|---|---|
| <a id="hub-constants"></a>constants, from `profileName` to `unsupportedReaction`, and `textUpdateMs`, `textEndMs`, `maxRecentTexts`, `stoppedLine` | profile name `Claude`, first action number, 10 s stop wait, 60 s echo of a raw prompt, 20 pushed prompts, 100 kept texts of passed prompts and 100 kept items of live messages, 10 minutes for a prompt's file, 1 day for a pending connection, 30 s of held prompts after the hub opens, the channel tags of this plugin, the one reply to the `/` commands of a member who is not an admin or owner, the eight emoji of the apps' reactions, the reply to another reaction, 3 s between the updates of a live text, 10 s from a text's final batch to its finalization, 20 ended texts kept for the claim of an answer, and `⏹️ Stopped`, the text of an opening message that no post filled; `relayWait` and `relayAge`, the 3 s that a PermissionRequest hook's prompt of the main conversation waits for the channel's request of its tool, and the 5 s before the hook's start from which that request counts |
| <a id="hub-hubtexts"></a>`hubTexts` | refusal texts of a lost session group, of a stop and of the limit of pending actions, which names the approvers |
| <a id="hub-sessiongroupdata"></a>`SessionGroupData` | session number; pending connections of `connect` with their time; the approved mode; the goal |
| <a id="hub-signinrun"></a>`SignInRun` | The sign-in of the service, one at most, `Hub.signIn`: its session, the member ID of the owner who sent `/login`, the item of `/login`, its `SignIn`, `shown`, the post of its link, the timer of its deadline, and its stage: `starting` until the link is posted, `waiting` with the link's item and the URL's `state`, `checking` with the link's item after the code. `Hub.endSignIn` ends it, once, with the text of its end: at its deadline, its replacement, the service's stop and the end of its process. See [API 4.3](api.md#sign-in). |
| <a id="hub-goal"></a>`Goal`, `Reminder`, `sessionDataOf`, `goalOf`, `isReport`, `storedData` | The group's goal, one at most: its text, the item and sender's name of its `/goal` message, the time it was set and its turns, and its state. `active` has `resend`, `answersWithoutTools`, the answers in a row to reminders and check-ins without a tool use, 0 to 2, an optional `report` and the reminder; `blocked` and `paused` have `resend` and an optional `report`; `completed` and `failed` have `endedAt`, the time of the answer that ended the goal. The reminder exists only in an active goal: `due` after an answer and `held` until the time of a check-in, both with `answeredAt`, the hook start of the latest answer when the reminder was made; `sending` while its line is posted; `sent` with the line's item and `started`, set at the first read of Claude Code's record after the send; each has `checkIns`, the check-ins sent since the last plain reminder. `storedData` is the session's data without the reminder, the form written to the group's custom data, so the reminder is kept in memory only. `sessionDataOf` reads the session's data from the group's custom data, and `goalOf` parses its goal, so a restart of the service sends no reminder and starts no turn; a goal of another shape is dropped. |
| <a id="hub-session"></a>`Session` | one Claude Code session, built from its `session.json` and its group's data. `Actions` get the hub's texts and the mode of the group's data, or `requests` without one. `AgentTools` get the session's ID and folder and the group for `reply`. `Control` of the session group gets the session's approver checks. The stored model and effort are kept as well. |
| <a id="hub-session-busy"></a>`Session.busy` | an action other than a `mode` card in memory |
| <a id="hub-session-readrecord"></a>`Session.readRecord`, `readStatus`, `readLimit`, `reachedLimit`, `status`, `stateLine`, `state`, `attached`, `RecordStatus`, `SessionLimit`, `recordStatus`, `sessionLimit`, `keepSinceAcrossDialog`, `withinTime` | `readRecord`, while the session is attached and the hub does not stop, runs `readStatus`, `readClaudeCode`, `readAgents` and `readLimit`, and then `followReminder`; otherwise the status is cleared. `readLimit` sets `claudeLimit`, the limit of `lastApiError` of the lead's transcript. `reachedLimit`, at each use, is `sessionLimit` of `claudeLimit` and of the limits that `readAgents` keeps for the agents of `Agents.live` and their workflows' started agents: Claude's limit while its reset is later than now, else the agents' limits whose reset is later and that no later answer of Claude ended, by `answerRequestAt` and `accountLimits`, with the earliest reset and their count. `answerRequestAt` is set at each answer to the latest `steppedAt` or turn record no later than the answer's hook. `readStatus` reads `status` of Claude Code's record into `claudeStatus`, with its `statusUpdatedAt` when it is a number; for a missing path or file the status is cleared, and a file that does not parse keeps it. `status`, read by `state` and `followReminder`, is the status of `claudeStatus`, with `idle` as `shell` while `onMonitor` keeps a monitor. One read runs at a time, `Session.recordRead`, and a render waits for it at most 1 s, by `withinTime`. `recordStatus` opens the record with `O_NONBLOCK`, so a FIFO does not block, and reads only a regular file. `state` is the emoji and the text of the session's state, or none without a card and an attachment, and `stateLine` its line in the list of sessions. Every pending card counts, whatever the status, and a card cancelled by a stop never. `reachedLimit` follows the cards; Claude's limit precedes the status, and the agents' limit precedes every status except `waiting`. A blocked or paused goal of an attached session comes first, by `waitingGoal`, and the status `idle` counts as `busy` while `reminding` finds the goal's reminder due, being posted, or sent and not started, and Claude Code's own goal is not set. The status `busy` with `statusUpdatedAt` counts as `agents` while `answered` finds the latest answer's hook later than `statusUpdatedAt`, than every turn record and than the latest step's hook, `steppedAt`. `keepSinceAcrossDialog` keeps the earlier `statusUpdatedAt` at a change of the status from `busy` to `waiting` or back. |
| <a id="hub-session-onmonitor"></a>`Session.onMonitor`, `dropMonitors` | The monitors of WebSockets that the lead started, by task ID, each with the `at` of its `/turn`, kept in memory in `Session.monitors`. `monitor.start` of `/turn` adds one. `monitor.running` of the Stop hook that started last is kept with its `at` in `Session.listed`, and after each `monitor` each monitor that is not in that list and started no later than its `at` is dropped. So a monitor is kept by the list of a Stop hook that started before the monitor's start, also when that list arrives after the start, and a start that arrives after the list of a later Stop hook without it is dropped at once. A monitor is dropped at the lead's next Stop hook after its socket closed, its time ran out or `TaskStop` stopped it. Claude Code runs no Stop hook for a turn ended with Esc, and StopFailure has no list, so after such a turn the monitor is kept until the next Stop hook. An artifact's watch, which Claude Code lists as a monitor too, is never kept. `dropMonitors` clears the monitors and `Session.listed` when another Claude Code process registers the session, from `Service.onSession`, as a new process runs none; they are kept when the same process attaches again, and lost at a restart of the service. While a monitor is kept, `status` reads Claude Code's `idle` as `shell`, as Claude Code itself does while a background shell task runs, so the session shows `⚙️ working in the background` and `followReminder` holds the goal's reminder with its check-ins. |
| <a id="hub-session-readclaudecode"></a>`Session.readClaudeCode`, `ClaudeState`, `globalConfig`, `transcript` | the account by `AccountReader` from `globalConfig`, and the goal state, the recap and the title by `TranscriptReader` from `transcript`, each kept when its path is unknown. The values start from `session.json`. When one changes, they and the transcript path are stored in `session.json`, and the group's descriptions are set by `Session.describe`; a failure of that update is logged as `description of session N: ERROR`. |
| <a id="hub-session-boardsession"></a>`Session.boardSession`, `details`, `describe`, `stoppedState`, `workingStates`, `attentionEmoji` | `boardSession` is the session's number, whether it runs, its state emoji, `working` for a state of `workingStates`, `🟢` or `🤖`, `attention` for an emoji of `attentionEmoji`, `⛔️`, `🟠`, `⏱️`, `🔴` or `⚪`, and the text of its message on the board ([api.md](api.md#session-board)). `details` is the short description: the account, the model, `effort LEVEL` and a given goal part, the known ones joined by ` · `. `goalParts` gives the goal part of the board and of the short description, by the rules of [api.md](api.md#session-board): the group's goal, or Claude Code's `goal STATE` while the group has none or Claude Code's own goal is set. `describe` sets the short description to `details`, none when empty, and the description to the recap, or none, once for each change of either; after an update that changed the profile, the next one waits until `Hub.profileMs`, 1 minute, has passed, with the values at that time, or until the hub's stop. `boardSession` adds the line of `agentsLine` while subagents or workflows work. |
| <a id="hub-boardsession-usage"></a>`Session.boardSession`, `details` | the week after the account, not in `describe` |
| <a id="hub-session-readagents"></a>`Session.onAgents` and its parts | [below](#hub-session-readagents-details) |
| <a id="hub-session-requestmode"></a>`Session.requestMode`, `askMode` | `requests` applies at once. The hub then ends pending `mode` cards and clears `hostDeclined`. `host` is remembered and asked as a `mode` action while an approver is in the group and `hostDeclined` is unset. The request is forgotten after a rejected or expired card, and `hostDeclined` is set after a rejection. |
| <a id="hub-session-online"></a>`Session.onLine` | the writer of the session's attachments. The approved tools are sent to a new writer, the reminder of the goal is dropped, and the held prompts are woken at each change. |
| <a id="hub-session-onmessage"></a>`Session.onMessage`, `pass`, `repliedCard`, `replyTo` | A reply of an approver to a pending question or plan card, found by `repliedCard`, answers the card through `Control.reply` and is no prompt; a reply of another member is a prompt. A new message of a member first passes that member's pending live messages by `passLive`. A message typed in live mode is kept by `keepLive` and waits for its final version. Other messages go to `pass`. `pass` answers a `/` command or a `/goal` message from a member who is not an approver with the one refusal, found by `refusesCommand` and posted on the `delivery` chain. A `/goal` message of `User` is dropped, and an approver's goes to `goalCommand` on the `delivery` chain ([api.md](api.md#goals)). The remaining one-line `/` texts go to `Control`, and other messages go to `prompt` on the `delivery` chain, in arrival order. The `replyTo` of a reply is computed here from its quote, with the hub's profile name as Claude's name and Claude's own text without its end line by `withoutEndLine`, and passed with the message and its file. |
| <a id="hub-session-onupdate"></a>`Session.onUpdate`, `keepLive`, `passLive`, `bounded` | An update of a member's received message in the group. `keepLive` keeps a live version in `liveItems`, by item, with its current text. The first version after live of a pending item goes to `pass`, as a new message. `passLive` passes each pending live message of a member, other than the given item, at its current text, and drops it from `liveItems`. Any other update is handled on the `delivery` chain: an update of the goal's message goes first to `editGoal` ([api.md](api.md#goals)); then an update to a `/` command or a `/goal` message passes nothing, and any other goes to `prompt` as an edit, with the quote line of a reply and without the file, when the item is in `prompted` with another text. So the final version of a live message passed by `passLive` is an edit. An update of a message never passed and an update with the same text pass nothing. `bounded` keeps the newest 100 entries of `prompted` and `liveItems`. |
| <a id="hub-session-onreaction"></a>`Session.onReaction` | An added reaction of a member whose role sends, other than `User`, to a received or sent message, is handled on the `delivery` chain. One of the apps' eight emoji goes to `prompt` as the text EMOJI. Any other reaction goes to `refuseReaction`. The `replyTo` of an emoji is computed from the reacted item, with the item's file name for an empty text, the hub's profile name as Claude's name and Claude's own text without its end line by `withoutEndLine`. The item's file is not passed. |
| <a id="hub-session-claimpending"></a>`Session.claimPending` | When a connection of `connect` recorded in the last day completes, its record is removed and its chat is claimed. |
| <a id="hub-session-permission"></a>`Session.permission` | a `permission` action in mode `requests`, marked `toolApproved` when its tool is approved for the session. Its verdict is written to the attachments, and the action is removed when decided. Its creation wakes the prompts of the PermissionRequest hook that wait in `relayed`. |
| <a id="hub-session-ask"></a>`Session.ask`, `promptAction`, `relayed`, `decisionOf` | a prompt of the PermissionRequest or Elicitation hook, or of opencode. For a tool prompt of the main conversation, when the host relays permissions (`relaysPermissions`), `relayed` first looks for a channel request of the same tool, created from 5 s before the hook's start and not linked to another prompt, and waits for one up to 3 s. A found request is linked to the prompt, which then gets no decision: the channel's card answers it. Otherwise `promptAction` makes the action in mode `requests`: a `permission` action without `requestId`, with the hook's `agent` and `terminalOnly`, marked `toolApproved` as a channel's; a `question`; a `plan`, after Claude posts the plan's text in parts, silent, with the ID of its first message, or without it when the post fails, which is logged; or a `link`. A refused action, as without an approver, gives no decision. The time of the card is kept for the waiting lines. `decisionOf` makes the decision at `performing`: `allow`, with each question answered by the option or the reply, or for a plan with a reply `deny` with `Keep planning. NAME wrote in the SimpleX group: TEXT`; and at `rejected`: `deny` with `NAME declined to answer in the SimpleX group.` for a question, `NAME rejected the plan in the SimpleX group.` for a plan, and `NAME rejected this in the SimpleX group.` otherwise. Any other end gives no decision; the action is removed when decided. When the hook's stream closes, a pending action is ended. |
| <a id="hub-session-fail"></a>`Session.fail`, `postFailure`, `lastItemId`, `failureItem`, `waits`, `failureLine` | At a failure, the goal's reminder is dropped, the texts started before it are ended, and the turn's opening message gets `⏹️ Stopped`. `fail` then runs `postFailure` after the earlier failures, on the `failureItem` chain, which holds the item ID of the last failure line. `postFailure` posts the failure's line with priority 1 and keeps its ID, unless its text is that of the last failure line and no other item follows that line: `lastItemId`, the ID of the group's last item read by `getChat`, is that line's or none, after a failed read, which is logged as `group of session N`, or the line has no ID. The last text is cleared at an answer and at a prompt that gets an opening message. At a notification, Claude posts the line of its type with priority 1: the reset and no-continue lines, and the ⏸️ line for the waiting types when no card was created in the 30 s before the hook's start. Each failure and each notification is logged with the time, the session's number, the error or type, the text, and `posted`, `repeated` or `skipped`. A refused line is replaced by Claude's post with the preference's name. |
| <a id="hub-session-postnote"></a>`Session.postNote` | a line of the service, such as a Claude Code process that started or ended, posted in small print with a given priority, -1 when none is given; a refused line is replaced as a note is |
| <a id="hub-session-goal"></a>`Session.resendGoal`, `onDeleted`, `report`, `afterAnswer`, `resumeGoal`, `saveGoal`, `resumable`, `ended` | `resendGoal` sets `resend` of an active, blocked or paused goal, at `compacted` of `/turn` and at a `/title` with `newContext`. `onDeleted` queues on the `delivery` chain the end of the goal whose message was deleted, by `dropGoal`. `report` takes a report of the tool `goal`: it is refused without a goal and after its end; a report made in a turn whose start, the newest turn record not marked as added, is before the time the goal was set is accepted and dropped, as it was made for the goal that this one replaced; any other is kept as the goal's `report`, replacing an earlier one, and accepted. `afterAnswer` runs after the post of each answer, also a blank one and one whose post failed. For a goal that has not ended, `turns` grows by 1. A report blocks the goal, keeping `resend`, or ends it as `completed` or `failed` at the answer's time, and its line is posted; a blocked or paused goal without a report is otherwise unchanged. For an active goal, an answer with `toolUses` 0 to the reminder or check-in sent last adds 1 to `answersWithoutTools`, `toolUses` above 0 sets it to 0, and an answer without `toolUses` leaves it; at 3 the goal is paused with the pause line. Otherwise the reminder becomes `due` with the check-ins of the reminder before and the latest answer's hook start, unless subagents or workflows work, when the goal has no reminder. `resumeGoal` makes a blocked or paused goal active with `answersWithoutTools` 0, keeping `resend` and `report`, and posts `▶️ Goal resumed`. `saveGoal` sets the goal, or none, and writes it into the group's custom data with `saveData` only when `storedData` changes, so nothing is written for a change of the reminder alone; then it sets the descriptions with `describe`. `resumable` is true for a blocked or paused goal, and `ended` for a completed or failed one. |
| <a id="hub-session-goal-agents"></a>`Session.afterAnswer` | a working named agent or teammate holds the reminder too; an idle teammate holds none |
| <a id="hub-session-withdraw"></a>`Session.withdraw` | a withdrawn prompt, [below](#hub-session-withdraw-details) |
| <a id="hub-session-reminder"></a>`Session.followReminder`, `sendReminder`, `dropReminder` | `followReminder` runs after each read of Claude Code's record, so only while the session is attached. A `due` or `held` reminder is dropped when the turn under way has a report, when a later answer's hook started after its `answeredAt`, when a prompt was pushed after it, or when a turn record not marked as added has a time after it, also the record of a typed prompt that Claude Code took after the answered turn, as the next reminder is made at the answer of that turn, and none after a turn ended with Esc. A `due` reminder is kept while the state is `busy` or `waiting`, or while Claude Code's own goal is set; for `shell` it becomes `held` until the time of the next check-in, 30 minutes, 1 hour or 2 hours after the read, by `checkInWaits` and the check-ins sent; otherwise the reminder is sent. A `held` reminder is kept until its time, and also while the state is `waiting` or Claude Code's own goal is set; then it is dropped while the state is `busy`, sent as a check-in with one more check-in while it is `shell`, and sent as a plain reminder with 0 otherwise. So the reminder of the last answer of Claude Code's own goal is sent at the first read after the end of that goal. A `sent` reminder becomes `started` at the first read after the send, whatever the state, so the board shows Claude Code's own state from then, also after an Esc between two reads and in a session without the channel. `sendReminder` makes the reminder `sending`, and `↻ goal reminder` is posted in small print with priority -1, quoting the goal's message. When the post succeeds and the goal still has that reminder, which a detach drops, the prompt, made by `reminderPrompt`, is pushed and written as a prompt line from the hub's profile name, with the line's item and `replyTo` the goal's message and sender; the reminder is then `sent` and `resend` is cleared. A failed post drops the reminder, a refusal for a group preference is replaced as a note is, and another failure is logged as `goal of session N: ERROR`. `dropReminder` drops the reminder of an active goal at each change of the session's writer, `Session.onLine`, at an attachment and at the last detach, and at a failure of a turn. |
| <a id="hub-session-turn"></a>`Session.turn` | Before any await, the request's `monitor` goes to `onMonitor` with the request's `at`. At an answer or a prompt that is not mid-turn, the permissions created before its hook started are ended, and so are the steps. At a prompt that is not mid-turn, each opening message without an end gets the hook's start as its end. At an answer, the turn's start is the newest turn record not marked as added whose hook started no later than the answer's hook. At both, `endTexts` is queued with the hook's start, and with the answer and the turn's start for an answer. An answer's quote is chosen, and its hook's start is recorded as the latest answer's hook start. A turn record is added for a prompt whose hook started no earlier than the latest answer's hook, unless the prompt is mid-turn and matched no pushed prompt. The record of a mid-turn prompt is marked as added. For a prompt with `takenAt` no earlier than the latest answer's hook, a record is added at `takenAt` without an item, not marked as added, as Claude Code took the prompt as a turn of its own. The model of a request with an answer that equals the shown model without a final `[1m]` counts as the shown model. The model and the effort level of the request are taken only when its `at` is not older than the `at` of the value taken last, kept apart for each (`newer`). After the first request with `statusLine`, the effort level is taken only from requests with `statusLine`. A `/title` passes its model with the `at` of its SessionStart hook. A request without `at` counts as the current time. A switch line is made for a model of a request with `switched` that differs from the shown model, and for an effort level that differs from a known shown level. A changed description is recorded in `session.json`. The request's `limits` are kept when its `at` is not older than that of the limits kept. After these steps, Claude posts the switch lines in one silent send in small print, the request's `text` goes to `text`, its `step` to `step`, Claude posts the request's `note` without a quote, silent, unless `onAgents` ended a known agent or workflow by the request's `task`; a note with `alert`, a stop line, is posted also then, with priority 1, and `User` posts the terminal prompt unless its `typed` is false, or it is blank, made only of this plugin's channel tags, pushed or a command. A prompt without `typed` is posted as typed. The turn record of a prompt is kept whatever its `typed`. A prompt that is not mid-turn, that `User` posts or that matched a pushed prompt, and whose hook started no earlier than the latest answer's hook, gets the opening message from `openTurn`, kept before `User`'s post and sent after it. An answer goes to `answer`, with the result of the claim of `endTexts` and the request's `usage`, and then, also when its post fails, to `afterAnswer` with its quote and `toolUses`. A request with `compacted` sets `resend` of the goal by `resendGoal` before the posts, and a typed prompt resumes a blocked or paused goal after `User`'s post. The changed short description is set, even after a failed post. A prompt, a note, a step's line, a text or an answer that the core refuses for a group preference is replaced by Claude's post with the preference's name. |
| <a id="hub-session-turn-agents"></a>`Session.turn` | no `note`, also with `alert`, for a `peer` with a card (`Agents.named`) or a `teammateFailure` that `failTeammate` returns a card for |
| <a id="hub-session-endpermissions"></a>`Session.endPermissions` and the ends of live posts | [below](#hub-ends) |
| <a id="hub-session-endtoolapprovals"></a>`Session.endToolApprovals`, `sendTools` | the approvals of tools dropped when the session closes or another process registers it, a process with another ID, another start time or an unknown one; the approved tools of `Control` written to the attachments as a `{tools}` line when they differ from the list sent last, which a new writer resets to empty |
| <a id="hub-session-invite"></a>`Session.invite`, `announceRights` | invitation through the Main group. At a member's join or role change, other than `User`'s, the rights of the member's role are posted. The `/observer` command is added only for a role that can send, other than owner. |
| <a id="hub-session-prompt"></a>`Session.prompt` | a message of `User` dropped; the rest delivered. `User`'s reactions are dropped before, by `onReaction`. A delivered prompt resumes a blocked or paused goal with `resumeGoal`. |
| <a id="hub-session-refusereaction"></a>`Session.refuseReaction` | The reply `This reaction is not supported.`, quoting the reacted message, posted on the `delivery` chain once for each member and reacted message, recorded in `refusedReactions`. A reaction to a sent message with that text gets no reply. |
| <a id="hub-session-deliver"></a>`Session.deliver`, `receive`, `turnQuote`, `turnStart`, `answer`, `postAnswer`, `postRefusal`, `post`, `pushedIn` | `deliver` waits for the held prompts, and then receives the given file while the session is attached. It writes the prompt line with the file's path, and `edited` for an edit, and returns whether it wrote the line. It keeps the text of a passed message or edit in `prompted`, by item. For a reply or a reaction, it writes the given `replyTo` as the quote line before the text, in the pushed prompt and in the line's `text`, and its ID and sender as the line's `replyTo`. After a failure of the file, the line is written without the path, and a reply is posted. Without an attachment, the reply is `Session N is not running.`, with priority 1. `receive` receives the file into the session's folder within 10 minutes. `turnQuote` returns the newest turn record before an answer, or else the oldest pushed prompt not quoted yet that was pushed at or after the latest answer's hook start, which it marks quoted. `turnStart` returns the start of the newest turn record not marked as added at or before a time. `Session.turn` makes the end line of an answer with `endLine`, from the request's usage, or else the time from the turn's start to the answer's hook start, and the limits kept, and passes it to the claim of a non-blank answer and to `answer`. For a blank answer, `answer` fills the opening message of the answer's time with the end line, live off, with priority 1. Otherwise it posts the answer with `postAnswer` unless a text was claimed for it. Last, it closes the opening messages whose end, or whose start when they have no end, is at or before the answer's hook start. `postAnswer` posts the answer in parts with the end line by `withLine`, with priority -1, and priority 1 for the last. Its first part fills the opening message of the answer's time with `fill`, live off, with priority 1 when it is the only part. Without an opening message, or after a failed update that is not a refusal, the parts are posted with the quote that `promptQuote` gives for the answer. After a refusal for a group preference, nothing more of the answer is posted, and the refusal carries the end line and the quote that `promptQuote` gives when the refusal is posted. A received or sent message is quoted, so the opening message and the answer of a reaction's turn quote Claude's own reacted message. `postRefusal` replaces a post that the core refuses with `feature not allowed NAME` by the subject and the text with the preference's name, and a given end line on the next line, posted, with priority 1 when it has the end line, or as the update of a given item. The text is made by `featureOff` for an answer, and by `notAllowedForUser` for a prompt of `User`. `post` sends a post to the group, each part with its priority when one is given, as a live message when asked, and sends it again without its quote when the core refuses the quote. `pushedIn` returns the pushed prompts contained in a turn's prompt. Each of this plugin's channel tags in it matches one pushed prompt, the oldest with its item and text that no earlier tag matched. |
| <a id="hub-session-step"></a>`Session.step` and the lines of steps | [below](#hub-steps) |
| <a id="hub-session-openturn"></a>`Session.openTurn`, `promptQuote`, `boundOpenings`, `openingFor`, `takeOpening`, `closeOpenings` | `openTurn` keeps an opening message with the prompt hook's start and the wall-clock time, and sends it as an empty live line with priority -1 after the given post, `User`'s post of the prompt, has ended, quoting the prompt that `promptQuote` gives for an empty text. `promptQuote` gives the item ID of a prompt when its quote fits with the first character of a text and `lastItemId`, read at the send, is another item or none; a prompt that is still the group's last item gets no quote. `boundOpenings` gives each opening message without an end, started at or before a time, that time as its end. `openingFor` returns the last kept opening message whose start is at or before a time and whose end, when it has one, is after that time, and `takeOpening` removes and returns it. `closeOpenings` removes the opening messages that a given test selects, and finalizes each with `⏹️ Stopped`. |
| <a id="hub-session-text"></a>`Session.text`, `queueLive`, `addBatch`, `completeText`, `endComplete`, `showText`, `updateText`, `endPart`, `postPart`, `endText`, `refuseText`, `keepRecent`, `dropText`, `endTexts`, `claim`, `updateItem` | `text` queues `addBatch` with `queueLive`, with the latest answer's hook start at the request's arrival. `queueLive` runs its work after the earlier live posts, logs a failure as `live posts of session N`, and returns the work's result, or none after a failure. `addBatch` drops a batch of an ended text, and the first batch of a text whose hook started before the latest answer's hook, whose ID it keeps as ended. The first batch of a text first ends the complete texts with `endComplete`. It keeps the batch by its index, and appends the batches in index order to the text's part. After the final batch and all batches before it, `completeText` completes the text; otherwise `showText` shows it. `completeText` shows the text with `showText`, and ends it with `endText` when it has no message. Otherwise it clears the timer, updates the message with the whole part, live, marks the text complete and sets the timer to end it with `endText` 10 s later. `endComplete` ends every complete text with `endText`. `showText` cuts the part by `textParts`. When it has more than one part, `endPart` ends the parts before the last, and the last part starts a new message unless that end refused the text. A part that is not blank and has no message starts one with `startLine`, live, and the text keeps the wall-clock time of that message's send: the send of the opening message it fills, or now. When that gives no ID, the text is dropped. Otherwise, when the part differs from the text sent last, a timer updates the message with the part 3 s after its last send. `updateText` updates the text's message, live or not as asked. It skips a live update with the text sent last, and a live update of a text that ended. After a refusal for a group preference, `refuseText` ends the text, the refusal is posted, and its message is finalized with the text accepted last; another failure is logged. `endPart` clears the timer and finalizes the message with the first part, or posts it with `postPart`, not live, when the text has no message. It then posts the other parts with priority -1, and the last with priority 1 when asked, as for an answer with the end line. A refusal of the first send of a text or of a part also calls `refuseText`. `endText` drops the text and ends it with `endPart`, in parts by `textParts`, with a given end line by `withLine`. It then keeps the text among the last 20 ended texts with `keepRecent` when the text has a message and was not refused. `refuseText` drops the text, keeps it among the last 20 ended texts unless it was refused before, and marks it as refused. `dropText` clears the timer, removes the text and keeps its ID among the last 100 ended IDs. `endTexts` queues the claim of an answer, when one is given, and the end of every text whose hook started before a time. It returns whether the claim found the answer's text. `claim` takes the newest text, live or among the last 20 ended, whose first batch's hook started after the turn's start and before the answer's hook. When its finished parts and its part, trimmed, start the trimmed answer, the claim finds it. Then the rest of the answer after the finished parts, with the end line, ends a live text, or updates the message of an ended text that was not refused. `updateItem` updates an item of the session group with `apiUpdateChatItem`, live or not, with a given priority, -1 when none is given, and as new when asked. `endPart` passes priority 1 when the first part is the last one with the end line, and `postRefusal` when its update holds the end line. |
| <a id="hub-session-queue"></a>`Session.queue`, `refusesCommand` | the `delivery` chain; a one-line `/` text or a `/goal` message of a member other than `User` who is not an approver |
| <a id="hub-session-approves"></a>`Session.approves`, `isUser`, `setMode`, `declineHost`, `store`, `savePending` | approver check: not `User`, the role `admin` or `owner` in the session group; the member of the contact `Hub.userContactId`; the mode and its record in the group's custom data; `hostDeclined` and its record; fields written into `session.json`; a pending connection recorded, those older than a day dropped |
| `Hub.userContactId` | the hub's contact marked `simplexMcpUser`, read at the start |
| <a id="hub-hub-open"></a>`Hub.open` | core `_hub`, Main group found or created, `MainGroup` load and start, `User` unless it fails, the contact of `User`, the stored sessions, events, the timer of the list of sessions, every 2 s |
| <a id="hub-hub-configure"></a>`Hub.configure`, `resetOwners` | expiry of all sessions and the Main group name. The Main group is replaced at once, even while owners exist. |
| <a id="hub-hub-session"></a>`Hub.session` | the open session, renamed when its name changed, or a new `Session` with its stored or new group. The owners are invited to a new group. |
| <a id="hub-hub-sessionstext"></a>`Hub.sessionsText`, `join`, `inviteOwner` | `SessionGroups` of the Main group. `sessionsText` is the text of the list of sessions: the lines of the running sessions by number, then `⚪ Not running: ` with the other sessions newest first, or `No sessions.` The last line keeps the most names for which the text, with the count of the rest, fits one message with the given quote; a binary search finds them. |
| <a id="hub-hub-showsessions"></a>`Hub.showSessions`, `notRunningLine` | one render at a time: the records of the sessions read, and their `boardSession`, by number, passed to `MainGroup.showBoard`; a failure is logged as `board of sessions: ERROR`. `notRunningLine` is the last line with the first K names and the count of the rest. |
| <a id="hub-hub-stop"></a>`Hub.stop`, `lastEditsWaitMs` | the timer of the list cleared, the sign-in ended as stopped, its update awaited up to `Hub.lastEditsMs`, actions stopped, events awaited, the running render awaited, one more render with every session not running, cancelled cards awaited up to 10 s, steps, opening messages, texts and the messages of agents ended by `endLive` and the waiting descriptions set by `endDescribing`, with their updates awaited, cores closed. The wait for the two renders, and the wait for the updates of `endLive` and `endDescribing`, each end after `Hub.lastEditsMs`, 10 s (`lastEditsWaitMs`), by `withinTime` |
| <a id="hub-hub-storedgroup"></a>`storedGroup`, `createSessionGroup` | the group of `session.json` with a matching session number; a new group in the Flat layout with `User` added |
| <a id="hub-hub-onevent"></a>`Hub.onEvent` | event dispatch. A new item of a session group goes to its `onMessage`, a reaction to its `onReaction`, an updated item to its `onUpdate`, and each deleted item to its `onDeleted`. Pending connections are claimed at `contactConnected` and `userJoinedGroup`. A session group's membership events go to its `Control`, `sendTools`, `announceRights` and `askMode`, one at a time. |
| <a id="hub-notallowedforuser"></a>`notAllowedForUser` | `NAME are not allowed for User in the group of this session; its owners can allow them in the group's preferences.` It is posted for a prompt of `User` refused by a group preference, including one that is on only for roles above that of `User`. |
| <a id="hub-textparts"></a>`textParts` | the longest runs of whole characters that each fit in one message by `fitsMessage`, the first with the given quote. Each part is found by a binary search among the next `maxMessageLength` characters. |
| <a id="hub-quoteof"></a>`quoteOf`, `endLine`, `withoutEndLine`, `withLine`, `keepLast` | [below](#quoteof-details) |
| <a id="hub-isrefusedquote"></a>`isRefusedQuote` | `errorStore` `invalidQuote`, `chatItemNotFound` or `largeMsg` |

<a id="hub-ends"></a>The ends of pending cards and live posts:
- `Session.endPermissions` ends the pending cards of a turn created before a time:
  - permissions, other than the permissions of a subagent's prompt;
  - questions;
  - plans;
  - links.
- `endSteps` ends the steps started before a time, each removed by `endStep`, its ID kept as finished.
  Its line is updated, or posted without one, with its own text, live off.
  It returns the promise of all updates started so far.
- `endLive`:
  - ends every step;
  - closes every opening message;
  - queues the end of every text;
  - posts the held messages of the agents' turns that it closes ([below](#hub-session-readagents-details));
  - ends every live message of an agent or a workflow;
  - returns the promise of all updates started once that end has run,
    with those posts and the edits of every such message.
- `fileDone` ends the wait for a prompt's file.

<a id="hub-steps"></a>The lines of steps:
- `Session.step`:
  - for a finished ID, removes the ID and posts nothing;
  - otherwise, first ends the expired live posts with `expireLive`;
  - at a start, queues the end of the complete texts with `endComplete`, after the earlier live posts with `queueLive`;
  - at a start, keeps the step's time and text;
  - at a start, keeps the wall-clock time of the send of the opening message the line would fill, or of the start;
  - at a start, sets a timer that runs `showStep` 10 s later (`stepPostMs`), and `watchLive` starts the check
    of every minute when none runs;
  - at an end, ends its step with `endStep`;
  - at an end of no known step, posts the final line with priority -1 and keeps the ID as finished.
- `showStep` clears the step's timer and queues `startLine`, live, keeping the promise of the line's ID.
- `showSteps`, at each batch of Claude's text before the batch is queued,
  runs `showStep` for each step without a line that started before the batch's hook.
- `startLine` takes the opening message of the hook's start and fills it with the line through `fill`,
  live or not as asked.
  Without that opening message, or after a failed update that is not a refusal,
  `sendLine` sends the line with priority -1, live when asked, quoting a given item.
  The opening message is then dropped.
- `fill` updates an item, and tells whether it was filled, refused for a group preference, or failed otherwise.
  After another failure it logs the failure and finalizes the item with `⏹️ Stopped`,
  an update that fails without harm for a deleted item.
- `refused`, after a refused send or update, posts the refusal of the kind: a step's, a text's or an answer's.
  After another failure the error is logged, and the promise gives no ID.
  A refusal of the opening message's update fills the opening message with the refusal's text,
  and when that update fails too, the opening message is finalized with `⏹️ Stopped`.
  `refused` returns whether it posted a refusal, and `startLine` and `sendLine` then call the given callback.
- `endStep` clears the step's timer, removes the step and calls `watchLive`.
  It passes the step's line to `finalize`, or, without a line, queues `startLine` with the text, not live.
- `finalize` updates a posted line with a text, `liveMessage: false` and a given priority, -1 when none is given.
  It logs a failed update, and adds the update to the session's promise of updates.
- `expireLive` ends each step whose kept wall-clock time is 23 hours ago or earlier with its own text,
  without keeping its ID as finished.
  It closes the opening messages sent as long ago with `⏹️ Stopped`,
  and queues the end of each live text whose message was sent as long ago, with its own text.
- `watchLive` runs the check of every minute while a step, an opening message or a text is live, and stops it otherwise.
- `remember` keeps the last 100 finished IDs.

<a id="quoteof-details"></a>`quoteOf`, `endLine`, `withoutEndLine`, `withLine` and `keepLast`:
- `quoteOf`: the quote of a received or sent message, when it fits with the first character of a text.
- `endLine`: `Done in FIGURES`, or `Done` without figures, followed by `weekParts` of the weekly window
  and `machineParts` of the given machine state, `Hub.machine` at the turn, in small print by `small`.
- `withoutEndLine`: the content of a sent message, `groupSnd`, without a last line `!- Done…!` after a line break;
  other content unchanged.
- `withLine`: the parts with a given line appended to the last part after a line break.
  When that does not fit one message, the last part's last N + 1 characters, N the line's length,
  move into a new last part before the line.
- `keepLast`: a set of IDs that keeps its last 100.

<a id="hub-session-readagents-details"></a>The messages of a session's agents and workflows:
- `onAgents` runs before the first await of `Session.turn`, with the request's `at`:
  - a `workflow` posts a live message with priority -1;
  - an agent event goes to `onAgent`;
  - a `task` of a known agent or workflow edits its message at once with `liveMessage: false`,
    after a read of the workflow's journal, and the note of that request is not posted.
- `onAgent` calls `Agents.start`:
  - for every event of a named agent or a teammate, with `ends` for a stop or a shutdown;
  - for a subagent's start, and for an event of an ID without a card.

  It posts a new card live with priority -1.
  Then `changeAgent` applies the event, and the card that changed, or the card of `start`, is shown.
- `changeAgent`:
  - `step` and `report` change the agent's state;
  - what a named agent or a teammate says, its report, message and stop text, goes to `postMarked`,
    a stop text that `Agents.repeats` excepted;
  - its message with `toAgent`, to another agent of the session, with a card or without one, goes to `postBetween`;
  - its message to Claude, `to` of `claudeRecipients`, goes to `Agents.hold`;
  - a `stop` and a `shutdown` change its run.
- The turn of a named agent or a teammate ends:
  - by `Agents.endTurn` at a `stop`, with its text, and without text at a teammate's `stop` with `error`;
    the stop's text is posted when `Agents.endTurn` returns true and `Agents.repeats` is false;
  - by `Agents.closeTurn` at a `task` other than `completed` of an agent's card in `onAgents`,
    as a completed run has its own `stop`, and at a teammate's failure in `failTeammate`.
- `postReleased` posts the messages of `Agents.release`, and returns the promises of the posts:
  - in `onAgents`, after the event and the `task`;
  - at a teammate's `stop` with `error`, before `stopAtError`;
  - in `failTeammate` and in `endLive`.
- `stopAtError` takes a teammate's stop with an API error in place of its marked text:
  - `rate_limit` (`usageLimit`) makes it idle and, unless it is `alerted`,
    marks it `alerted` and posts `teammateStopLine` with priority 1;
  - another type ends its card `failed` with the error's first line by `Agents.fail`.
- `failTeammate` finds the teammate of a `teammateFailure` by its name:
  - a card ended `failed`, and an `alerted` card at a usage limit, take the request's note's place;
  - at a usage limit, read by `lastApiError` of its transcript, the card is marked `alerted` and the note is posted;
  - otherwise it ends its card `failed` with the reason and shows it.
    The card takes the note's place only when the transcript ends with an API error,
    so a failure without one keeps the note.
- `postMarked` posts `*@NAME:* TEXT` in parts of `textParts` with the mark, each with priority -1,
  when `Agents.newText` returns the agent's card.
  It returns the promise of the post.
- `postBetween` posts `@FROM → @TO: SUMMARY` small with priority -1.
- A post the core refuses is replaced by the refusal, as for Claude's texts and notes.
- `readAgents`, in `readRecord`:
  - the tokens and the usage limit of each live card, `Agent.limit`, from one `tailLines` of its transcript;
  - the journal, the tokens and the usage limits, `Workflow.limits`, of each working workflow;
  - ⏹️ for a message 23 hours old;
  - then `showCard` of every message.
- `readAgent` and `readWorkflow` read the transcript of an agent and the journal of a workflow.
- `postCard` posts a new card.
- `showCard` edits a message when its text changed: an ended one,
  and a live one only when its `cardState` differs from the one of its last edit, `Live.sentState`.
  Each edit has priority -1.
  It is sent as new, except an idle teammate's,
  when `followedByOthers` finds a message after it that is not of an agent or a workflow of the session.
  The edits of one message are chained in order, in `Live.edits`.
- `moveCards`, at the end of `answer`, edits each live message other than an idle teammate's with its current text,
  as new with priority -1, without `followedByOthers`, and keeps that text and its `cardState` as the last edit's.
  `answer` calls it unless the answer is blank and no opening message was completed.
- `endLive` ends every live message with ⏹️.
  Before that, it closes the agents' turns with `Agents.closeTurns` and posts the messages that this releases;
  its promise includes those posts.
- `endDescribing` sets a waiting description update at once at the hub's stop.

<a id="hub-session-withdraw-details"></a>The withdrawal of a prompt:
- `Hub.onEvent` passes each deletion of `chatItemsDeleted`, with the item's mark, to `Session.onDeleted`.
- `deletedBySender` returns the sender of a received item whose deletion is the sender's:
  - without a mark;
  - with the mark `deleted`;
  - with the mark `moderated` by the sender.
- For such a deletion, `onDeleted`:
  - keeps the item in `deleted`, which keeps the newest 100 items;
  - ends the wait for the item's file with an error, by `fileDone`;
  - queues `withdraw` on the `delivery` chain.
- `deliver` passes no prompt line and posts no reply for an item in `deleted`.
- `deliver` keeps in `newest` the item of each member's last message passed as a prompt; an edit keeps it.
- `withdraw` writes `{withdrawn: {item, from}}` to the attachment when the item is its sender's newest.
  Without an attachment it writes nothing.

#### [`main-group.ts`](../src/main-group.ts)

| Symbol | Contents |
|---|---|
| <a id="main-group-maincommands"></a>`mainCommands`, texts from `greeting` to `shortDescr` | command menu; greeting, reply to an unknown command, log line; the welcome message, the text of the join post and the short description |
| <a id="main-group-sessiongroups"></a>`SessionGroups` | what the Main group asks of the hub |
| <a id="main-group-maingroup-owners"></a>`MainGroup.owners` | human members with role `owner` while the group is not lost |
| <a id="main-group-maingroup-load"></a>`MainGroup.load`, `start` | lost check, name and menu from the group's current profile, and members. The short description and welcome message are kept. Without owners, `start` takes the existing link, or creates a new one. |
| <a id="main-group-maingroup-onmessage"></a>`MainGroup.onMessage`, `command` | `/sessions`, `/join N`; `Unknown command.` for another |
| <a id="main-group-maingroup-onevent"></a>`MainGroup.onEvent`, `handleEvent`, `ownerJoined` | The members are read again. The first human who joins becomes an owner. A new link is created when no owner remains. The statement of trust is posted at each human's join. New owners are invited to the open sessions. |
| <a id="main-group-maingroup-replace"></a>`MainGroup.replace` | The Main group is deleted for all its members, and a new one is created with a new link, without a list of sessions. The session groups are kept. |
| <a id="main-group-maingroup-showboard"></a>`MainGroup.showBoard`, `renderEntry`, `postEntry`, `deleteEntry`, `renderSummary`, `edited`, `mustMove`, `postItem`, `saveBoard`, `deleteItem`, `isRefusedEdit` | `showBoard`, after the group's earlier events, nothing while the group is lost. It deletes the old list of `simplexMcpList` for everyone, then goes through the sessions by number. `renderEntry`: a message of a stopped session deleted 23 hours after its post or last move; an edit when the text differs from the one in `MainGroup.shown`, or 23 hours after its post or last move, with priority 0 when the emoji there is another one and not both states are `working`, and -1 otherwise or with none there, after a start; the edit is sent as new when it has priority 0 and the state has `attention`, or when `mustMove` finds its post or last move 23 hours old or a message after it that is not of the board, the items of the board's data and those posted in the render; a move keeps its time as the item's; a message whose edit is refused with `invalidChatItemUpdate` or `chatItemNotFound` deleted, and posted again for a running session with the priority of that edit. `postEntry` posts a running session's message, with priority -1, while the group has an owner. The messages of sessions the hub does not pass are deleted. `renderSummary` edits the summary with priority -1 when its text differs from `MainGroup.shownSummary`, 23 hours after its post or last move, or when a message was posted or edited as new in the render, after `MainGroup.summaryMs`, 1 s, in the latter case, as new in the latter case or when `mustMove` finds it due, posts it when there is none while the group has an owner and a session message, and deletes and posts it again when its edit is refused. `saveBoard` saves the items in the group's custom data when they changed or the old list was deleted; when the save fails, the items posted in that render are deleted for everyone and the error is passed on. `deleteItem` deletes for everyone and logs a refusal. |
| <a id="main-group-maingroup-openlink"></a>`openLink`, `deleteLink` | group link with role `member` |
| <a id="main-group-findmaingroup"></a>`findMainGroup`, `createMainGroup` | the newest group with `simplexMcpMain`; a new one with the short description and welcome message of trust, history, direct messages for owners and the menu |

#### [`user.ts`](../src/user.ts)

| Symbol | Contents |
|---|---|
| <a id="user-user-open"></a>`User.open` | core `_user` with profile `User`, events, a connection to `Claude` when the hub has no contact marked `simplexMcpUser` |
| <a id="user-user-post"></a>`User.post` | messages to the group marked with the session number |
| <a id="user-user-connect"></a>`User.connect` | a one-time invitation of the hub, joined by `User`. The `contactConnected` of that invitation's connection is awaited for 60 s, and the hub's contact is then marked. |
| <a id="user-user-onevent"></a>`User.onEvent` | The contact is marked `simplexMcpClaude`. Invitations of that contact to a group named `N · ...` are joined and marked. |
| <a id="user-usercontact"></a>`userContact` | the hub's contact marked `simplexMcpUser` |

#### [`core.ts`](../src/core.ts)

| Symbol | Contents |
|---|---|
| <a id="core-opencore"></a>`openCore` | folder, `ChatApi.init` with prefix `FOLDER/simplex`, active user or a new one with the given peer type, `prepareCore`, event buffer, `startChat`, preset contact deleted for a new user, profile update with the display name and the peer type |
| <a id="core-deletepresetcontacts"></a>`deletePresetContacts` | the contact `Ask SimpleX Team`, deleted when it has no connection |

#### [`claude-code.ts`](../src/claude-code.ts)

| Symbol | Contents |
|---|---|
| <a id="claude-code-accountreader"></a>`AccountReader` | `read(path)` returns the account of Claude Code's global config at `path`: `oauthAccount.emailAddress` when it is a non-empty string, else none. `organizationType` is set with it from `oauthAccount.organizationType`. The file is opened with `O_NONBLOCK` and parsed only when its path or modification time differs from the last parse. A missing file, or a path that is not a regular file, gives none; a file that does not parse, as during a write, keeps the last account and is parsed again at the next read. |
| <a id="claude-code-transcriptreader"></a>`TranscriptReader`, `GoalState`, `TranscriptState`, `goalOf`, `recapOf` | `read(path)` returns the goal state, the recap and the title of a transcript. It reads the bytes from the end of the last complete line read to the end of the file; at a new path, for a file shorter than that offset, and for more than 4 MiB appended, it reads the last 4 MiB and drops the first partial line. A new path clears the state. Only complete lines that contain `"goal_status"`, `"away_summary"` or `"ai-title"` are parsed, without entries with `isSidechain: true`. `goalOf` makes the state of a `goal_status` attachment: `met` with `sentinel` none, as after `/goal clear`; `met` `met`; `failed` `failed`; otherwise `set`. `recapOf` takes the `content` of an `away_summary` entry without a final `(disable recaps in /config)`, trimmed, none when empty, cut to 1,000 characters with `…`. The title is the trimmed `aiTitle` of an `ai-title` entry. A failed read keeps the state. |
| <a id="claude-code-appendedlines"></a>`AppendedLines`, `readRange` | `read(path)` returns the complete lines appended since its last read, by the rule of `TranscriptReader`, and none for a failed read. |
| <a id="claude-code-lastusage"></a>`lastUsage`, `usageTailBytes` | the tokens of the last request in the lines of `tailLines`: input, cache creation, cache read and output tokens of the last `assistant` entry with `message.usage` and a model other than `<synthetic>`; none without one or for a failed read. |
| <a id="claude-code-taillines"></a>`tailLines` | the lines of the last 256 KiB of a transcript, read once for `lastUsage` and `lastApiError`; none for a failed read or another kind of file |
| <a id="claude-code-signin"></a>`SignIn`, `SignInLink`, `SignInEnd`, `signInCode`, `signInLink`, `loginEnd`, `loginFailed`, `killOnClose` | `SignIn` runs `claude auth login`: the command's first word, the rest and `auth login`, in the session's project folder, with the service's environment, `BROWSER=true`, so no browser opens, and `CLAUDE_CONFIG_DIR` set to the session's config folder, or unset without one. A watcher, `node` with `killOnClose`, holds a pipe from the service and kills the process with SIGKILL when the pipe closes: the kernel closes it at every exit of the service, SIGKILL and crashes included. Claude Code's own end of stdin ends its wait only on a terminal. The watcher is killed when the process closes. `link` is the first `https://` URL on its stdout with a `state` parameter, by `signInLink`, or none when the process ends first. `ended` is `signedIn` at exit 0; `missing` when the command is not found; otherwise, by `loginEnd`, `failed` with the text after `Login failed: ` on stderr, or the first line of stderr, or `exited` with the exit code or signal when stderr is empty. `enter` writes the code as one line and ends stdin; `stop` kills the process. `signInCode` returns the trimmed text when it is exactly `CODE#STATE` with the given state. |
| <a id="claude-code-lastapierror"></a>`lastApiError`, `ApiError`, `QuotaLimit`, `limitOf` | the `error` of the last `assistant` entry in the lines of `tailLines`, past entries of the model `<synthetic>` without `isApiErrorMessage`, when it has `isApiErrorMessage`, as `rate_limit` for a usage limit. Its `limit`, by `limitOf`, is set for `quotaLimits` of `status` `rejected` with a finite `resetsAt` and without `isUsingOverage` or `overageInUse`, Claude Code's own test of a usage limit, and an entry with a `timestamp`: `kind`, its `rateLimitType`, `resetsAt` in ms and `at`, the entry's time |

#### [`agents.ts`](../src/agents.ts)

| Symbol | Contents |
|---|---|
| <a id="agents-agents"></a>`Agents`, `Card`, `Agent`, `NamedAgent`, `Turn`, `Workflow`, `Live`, `End`, `Run`, `Idle`, `JournalEntry`, `isNamed`, `continues`, `newer`, `stalledFor`, `stallMs`, `stallCallMs`, `maxEnded` | the session's agents and workflows, in memory, [below](#agents-agents-details) |
| <a id="agents-applyjournal"></a>`applyJournal`, `journalPath`, `workflowAgentTranscript` | the `started`, `result` and `failed` lines of a workflow's `journal.jsonl`, the last per `key`, with the phase of its first line; phases in the order of their first agent. |
| <a id="agents-agenttext"></a>`cardText` and the parts of the texts | [below](#agents-texts) |
| <a id="agents-agentsline"></a>`agentsLine` | the line of the session's board message, [below](#agents-agentsline-details) |

<a id="agents-texts"></a>The texts of [api.md](api.md#agent-messages), in small print by `small`:
- `cardText` gives the text of a card, by `agentText` or `workflowText`, with `statusEmoji` at an end;
- `tokensText`, with one decimal rounded down under 100k:
  - `850 tokens`;
  - `38.2k tokens`;
  - `412k tokens`;
  - `1.2M tokens`;
- `clock`: `M:SS`, `H:MM:SS` from 1 hour, for ended messages;
- `utcTime`: `HH:MM UTC`, for live messages;
- `cardState`, a `CardState`: `stalled` for a working agent that `stalledFor` finds stalled,
  otherwise the state of the card's run.

<a id="agents-agents-details"></a>The session's agents and workflows, in memory:
- Named agents' and teammates' cards are kept for the service's life.
  Of the ended subagents and workflows, the last 100 are kept.
- A card's `run` is working or ended with its `End`; a teammate's is also idle, with the time of its last turn's end.
- `Live.edits` is the chain of the edits of a card's message, in order.
- The `End` of a teammate's shutdown `awaitsStop`, the end of its turn,
  until `start` takes the first turn end or shutdown no older than that `End`.
- `alerted` marks a teammate whose stop at a usage limit got its alert, until it works again.
- An agent's `limit` and a workflow's `limits`, by agent ID, are the usage limits of their last read.
- `start` returns the newest card of a named agent or a teammate that the event `continues`:
  - a card not ended and posted less than 23 hours before,
    working again when it is idle and the event, not a turn end or a shutdown (`ends`), is no older than its idle time;
  - an ended card at an event older than its end, or at the turn end it `awaitsStop`.

  It returns the working card of a subagent.
  Otherwise it adds a card, also for an ID whose card ended (a resumed agent gets a new message).
- `step` counts a tool use of a working card at its start, keeps it open until its end and then as the last step.
- `report` keeps a working card's hand-back as the result.
- `newText` keeps a named agent's or a teammate's text as its result, and returns its card when the text is not blank.
- `repeats` is true for a text equal, trimmed, to the agent's result.
- `Turn` is the turn of a named agent or a teammate, kept by agent ID for the service's life:
  - `held`, its messages to Claude with their hooks' start, in that order;
  - `endedAt`, the hook's start of the newest end of its turns;
  - `postAt`, the hook's start of its newest post: the end of a final text, or a released message.
- `hold` adds a message to `held`.
- `endTurn` makes its end `endedAt` when no end is newer, and `postAt` too when it has a final text.
  It returns true for a text that is not blank, by the test of `newText`, also at an end older than `endedAt`.
- `closeTurn` ends a turn without text when it started after `endedAt`, by the `startedAt` of the agent's newest card.
  `closeTurns` does so for every named agent and teammate.
- `release` removes from `held` the messages older than `endedAt`.
  It returns the newest of them when it is newer than `postAt`, and makes its start `postAt`.
- `fail`, no older than the card's start or idle time, ends a card that has not ended `failed`,
  with the reason as its result.
- `stop`, no older than the card's start or idle time, makes a teammate idle and ends another agent `completed`,
  with its answer as the result when none came.
- `shutdown` ends a teammate.
- `task` ends the newest agent or workflow of its tool use when no older than its start,
  keeping the time of an earlier end.
- `endAll` ends the live ones `stopped`.
- `newer` is true for a time at or after the card's start, idle time or end.
- `named` finds the newest named agent or teammate by its name in any letter case or by its ID.
- An agent is stalled when it works and its last event is over 2 minutes old with no open step,
  or over 10 minutes with one.

<a id="agents-agentsline-details"></a>The line of the session's board message, none while nothing works:
- `🤖`;
- the names of the working named agents and teammates;
- `N agents working`, counting the working subagents and working agents of workflows;
- `K stalled since HH:MM UTC`, the time of the last event of the working agent stalled longest;
- `⚙️ NAME PHASE d/t` for each working workflow's last phase.

So an idle teammate counts nowhere.

#### [`hook.ts`](../src/hook.ts), [`display.ts`](../src/display.ts), [`service-request.ts`](../src/service-request.ts), [`status-line.ts`](../src/status-line.ts), [`owner.ts`](../src/owner.ts), [`qr.ts`](../src/qr.ts)

| Symbol | Contents |
|---|---|
| <a id="hook-sessionstart"></a>[`sessionStart`](../src/hook.ts) | `{}` for a run that is not interactive. When the run is not interactive only because of `CLAUDE_CODE_SESSION_ATTENDED`, its process is marked first. In an interactive run, the hook checks Node.js, reads the options, calls `ensureService`, sends `POST /title` with the title, the folder, the model, `transcript_path` as `transcript` and its own start time `performance.timeOrigin`, and returns the link message. After a compaction, with `source: compact`, it sends no model, because Claude Code passes the model of the compacted conversation, a subagent's for a subagent's compaction. After `/clear` or `/resume`, with `source` `clear` or `resume`, it sends `newContext: true`, as Claude's context then holds another conversation than the one of the session's goal. |
| <a id="hook-markunattended"></a>[`markUnattended`](../src/hook.ts) | When `CLAUDE_PID` is set, the hook calls `ensureService` and sends `POST /title` with `unattended`. A failure is logged. |
| <a id="hook-turn"></a>[`turn`, `eventFields`, `postTurn`](../src/hook.ts) | The output is `{}`. `eventFields` makes the fields of the hook's event: the model of Stop's answer, the usage and tool uses of its turn and the monitors that run at its end, the kind of UserPromptSubmit's prompt, the `step` of a tool hook with the start of a monitor of a WebSocket, and the `note` of PostCompact. The PostCompact hook of the main conversation first sends `compacted: true`, before `eventFields` searches the transcript for the summary's boundary, so the next reminder has the goal's text. In a run that is not interactive, for a tool use of a subagent or of this plugin, or without `tool_use_id` or `tool_name`, and for PostCompact without a note, the hook sends nothing more. Otherwise `postTurn` calls `ensureService`, then sends `POST /turn` with the fields of [8.6](#86-channel-and-mirroring). The request is tried up to 15 times, 1 s apart, while the service returns status 409. |
| <a id="hook-ask"></a>[`ask`, `promptOf`, `userPrompt`, `questionOf`, `askOutput`, `inputPreview`, `maxPreview`, `artifactUrl`](../src/hook.ts) | The PermissionRequest and Elicitation hooks. `promptOf` makes the prompt from the input. An Elicitation of mode `url` with a URL is a `link`, and any other Elicitation gets nothing, so Claude Code shows its form. AskUserQuestion of the main conversation is a `question`, made by `userPrompt` and `questionOf` from questions with a text and options with labels, and nothing when one is malformed; ExitPlanMode of the main conversation is a `plan`, its text cut as a prompt is; both get nothing in a subagent. Another tool is a `tool` prompt: the tool, the input's `description` or an empty one, the preview of `inputPreview` cut to 15,000 characters, `agent`, the `agent_type` or else the `agent_id` of a subagent's prompt, and `terminalOnly` for the tool `Artifact` and for `WebFetch` of a URL that starts with `https://claude.ai/artifact/` or `https://claude.ai/code/artifact/`. `inputPreview` is the command of Bash and PowerShell, the `file_path` of Read, Write and Edit, the `notebook_path` of NotebookEdit, and otherwise one line `FIELD: VALUE` per top-level field other than `description`, a string as it is and another value as JSON. The hook sends nothing and prints nothing in a run that is not interactive, for this plugin's tools, and for a subagent's prompt with `terminalOnly`, whose dialog Claude Code shows once the hook returns. Otherwise it calls `ensureService` and sends `POST /ask` with the hook's start, holding the stream until its last line. `askOutput` prints the output of the line's decision: for a link, the Elicitation action `accept` or `decline`; for a question, `allow` with the input and its `answers`; for a plan, `allow` with the input as it came; otherwise the decision. It prints nothing for a line without one or on a failure, which it logs. |
| <a id="hook-failureof"></a>[`failureOf`, `continued`, `menuOpen`, `recordReadFactor`, `continueNotice`](../src/hook.ts) | `failureOf` makes the `failure` of StopFailure: the error type, `unknown` when absent, the first line of `last_assistant_message` cut by `shortened`, and for `rate_limit` whether the limit armed the automatic continue and whether the usage menu is open. `continued` finds, after the last API error entry of the main conversation in the tail, a `system` entry whose text contains `continuing automatically`, read as an answer is. Without it, `menuOpen` reads Claude Code's record of `CLAUDE_PID`, `CLAUDE_CONFIG_DIR/sessions/PID.json` or `~/.claude/sessions/PID.json`, 1 s after the hook started its read, and reports `waitingFor` `dialog open`; a missing or unreadable record reports no menu. The Notification hook sends `waiting` with the type and the first line of `message`, and nothing without a type. |
| <a id="hook-limitstop"></a>[`limitStop`, `teammateFailure`, `teammateStop`](../src/hook.ts), [`stopMark`, `usageLimit`, `teammateStopLine`](../src/messages.ts) | the stop lines, [below](#hook-limitstop-details) |
| <a id="hook-answermodel"></a>[`answerRecord`, `promptKind`, `findInTranscript`, `readTail`, `lastAnswer`, `promptRecord`, `isPrompt`, `recordText`, `recordKind`](../src/hook.ts) | `answerRecord` finds the model of Stop's answer and the figures of its turn. The model is the `message.model` of the last entry of type `assistant` without `isSidechain` in the tail of `transcript_path`, once that entry's text is the answer. No model and no usage are sent for `<synthetic>`, an answer without text, an empty path, an unreadable transcript, or an entry not written within the reads. The figures are sent when the hook has `prompt_id` and the turn's first entry is found, also for a blank answer; their usage only when the answer's entry, not `<synthetic>`, has `message.usage` and a `timestamp`. `promptKind` finds whether a person typed the prompt of UserPromptSubmit, its note and whether it is mid-turn. Its record, found by `promptRecord`, is the newest user entry or `queued_command` attachment whose text is the prompt, without subagent entries and tool results: the entry with the hook's `prompt_id` as `promptId`, or a record after the first user entry with that ID, a tool result included. Until such an entry is in the tail, `promptRecord` waits; at the last read, and at once without `prompt_id`, it takes any record with the prompt's text. It also waits while an `enqueue` entry with the prompt's text follows the record. The prompt is typed when the record's `origin.kind` is `human`, and mid-turn when the record is not the entry with `prompt_id`; for a record that is a user entry with another `promptId`, its `timestamp` is sent as `takenAt`, the start of the prompt's own turn. A `queued_command` attachment without origin and with the `commandMode` `task-notification` is a task notification. At the last read, a record with an `enqueue` entry after it is classified by its origin, and a typed one is mid-turn. Without a record, an `enqueue` entry with the prompt's text makes the prompt typed and mid-turn; otherwise an entry with `prompt_id` and the origin `human` makes it typed. `findInTranscript` reads the tail of the size its caller gives, plus twice the bytes of the answer or the prompt: the last 1 MiB, 100 ms apart, at most 20 times for an answer and 600 times for a prompt, and the last 4 MiB, 1 s apart, at most 120 times for a compaction. It gives its search the tail's bytes, tells it which read is the last, and treats a failed read, as of a missing file, as an empty tail. |
| <a id="hook-recordkind"></a>[`recordKind`](../src/hook.ts) | the sender of a prompt of origin `peer` as `peer`: `origin.from`, else `origin.name` |
| <a id="hook-noteof"></a>[`noteOf`, `taskNote`, `peerName`, `decoded`, `stringOf`](../src/hook.ts), [`firstLine`, `shortened`](../src/messages.ts) | the notes of prompts, [below](#hook-noteof-details) |
| <a id="hook-turnusage"></a>[`turnUsage`, `usageOf`, `TurnFigures`, `toolResultIds`, `startsTurn`, `timeOf`, `count`](../src/hook.ts) | `turnUsage` looks for the turn's first entry in the tail of the answer's read, an empty one for a blank answer, and then in the last 4, 16 and 64 MiB, and returns the figures of the first tail that has it. `usageOf` finds the first entry, a user entry of the main conversation with the turn's `promptId` that is not a tool result (`startsTurn`), parsing only the lines with that ID. After the first entry, without subagent entries, it counts the distinct `tool_use_id` of the `tool_result` parts of the user entries with the turn's `promptId` (`toolResultIds`), parsing only the lines with that ID and a tool result, so a later turn's results and a prompt added to the turn with its own `promptId` change nothing; over the assistant entries, parsing only their lines, it sums `output_tokens` over the distinct `message.id`, without `<synthetic>` entries. Its `TurnFigures` are `toolUses`, and, with the answer's usage and time, `usage`: `DURATION · OUTPUT output tokens · CONTEXT tokens in context`, DURATION from the first entry's `timestamp` to the answer's by `duration`, and CONTEXT the input, cache write and cache read tokens of the answer's usage, both counts by `tokenCount`, as `861`, `16K`, `673K` or `1.2M`. `timeOf` parses a `timestamp`; `count` is a number or 0. |
| <a id="hook-compactionnote"></a>[`compactionNote`, `recentBoundary`](../src/hook.ts) | `compactionNote` makes the line of PostCompact, `⚙️ Context summarised automatically` or `on request`, with the token counts of the boundary that `recentBoundary` finds: the last entry of type `system` and subtype `compact_boundary` without `isSidechain`, created from 60 s before the hook's start to 5 s after it. A tail is decoded only when its bytes contain `"compact_boundary"`. It makes no line for an input with `agent_id`, or without such a boundary within the reads, as [api.md](api.md#48-plugin-options-files-and-hook-output) states. |
| <a id="hook-agentstart"></a>[`agentEvent`, `agentRecord`, `agentRole`, `agentChange`, `messageOf`, `recipientOf`, `sessionAgents`, `leadTask`, `taskOf`, `figures`, `AgentRecord`, `handbackTool`, `agentRecordReads`, `taskStatuses`, `teammateKind`, `agentRecordFile`](../src/hook.ts) | the events of agents, [below](#hook-agentstart-details) |
| <a id="hook-monitors"></a>[`monitorStart`, `runningMonitors`](../src/hook.ts) | `monitorStart`, at the lead's PostToolUse of `Monitor` with `ws` in `tool_input` and a string `taskId` in `tool_response`: `monitor` `{start: taskId}`, sent with the step. A monitor of a command is a background shell task, which Claude Code's record shows as `shell` itself, so it is not sent. `runningMonitors`, at a Stop without `agent_id` whose `background_tasks` is an array: `monitor` `{running}`, the string `id` of each entry whose `type` is `monitor`, an empty list included; without the array, and at a teammate's Stop, `monitor` is left out. |
| <a id="hook-stepof"></a>[`stepOf`, `stepText`, `displayPath`](../src/hook.ts) | the steps of tool hooks, [below](#hook-stepof-details) |
| <a id="display-display"></a>[`display`](../src/display.ts) | The MessageDisplay hook. Without a string `session_id` and `message_id` and an integer `index`, it sends nothing. Otherwise it sends `POST /turn` with `id`, `pid`, its start time `at` and `text` `{message, index, final, delta}`, where `final` is true only for `true` and `delta` is empty when it is not a string. It waits for the reply at most 1 s, starts no service, makes no retry and logs nothing. The process prints `{}` after the request. |
| <a id="service-request-posttoservice"></a>[`postToService`, `claudePid`](../src/service-request.ts) | `postToService` sends one request with the token of `ROOT/service.token` to the socket of ROOT, and resolves when the reply ends, at a failure, without a token file, or when the wait ends without a reply. `claudePid` is `CLAUDE_PID` when it is a positive integer. `display.ts`, `service-request.ts`, `paths.ts` and `host.ts` import only Node modules and each other, so the display hook loads no `simplex-chat`. |
| <a id="status-line-statusline"></a>[`status-line.ts`](../src/status-line.ts) | [below](#status-line-details) |
| <a id="owner-linkcommand"></a>[`linkCommand`, `resetCommand`](../src/owner.ts) | `npx -y @simplex-chat/mcp@VERSION link` and `reset-owners`, VERSION of this package, with the host's command option. `linkCommandOf` makes that of a given host, for the plugin in opencode. |
| <a id="owner-linktext"></a>[`linkText`, `resetOwnersText`](../src/owner.ts) | the Main group's name with the owners, or with the link and a QR code on a terminal only |
| <a id="owner-showlink"></a>[`showLink`, `resetOwners`](../src/owner.ts) | `link` takes the link from `GET /link` while no owner is in the Main group. `reset-owners` replaces the Main group at once, and shows the new link on a terminal only. |
| <a id="qr-qrcodetext"></a>[`qrCodeText`](../src/qr.ts) | `small` and `large` with ANSI colors for terminals, `plain` for the hook message |

<a id="status-line-details"></a>[`status-line.ts`](../src/status-line.ts), the status line command:
- `ROOT/status-line.js` runs it.
- `statusLine` writes the line of the parts known, joined by ` · `:
  - `model.display_name`;
  - `effort LEVEL`;
  - `N% context`;
  - `limitParts` of `rate_limits.five_hour` and `seven_day`;
  - `machineParts` of `machineState` of the data root.
- `machineState` returns a `Machine` with:
  - `process.availableMemory()`;
  - the memory total, the smaller of `process.constrainedMemory()`, when it is positive, and `os.totalmem()`;
  - the free disk `bavail * bsize` of `statfsSync` of the data root, or of its nearest parent that it reads,
    none when no folder up to the root is read.

  It is synchronous, so the hub reads it in `Session.turn` before its first await,
  through `Hub.machine` with the hub's root.
- `machineParts` makes `RAM SIZE free` and `disk SIZE free`, none without a state, the disk part only when known.
  Each is followed by `❗️` (`warningMark`) when the memory is below 5% of the total (`lowMemoryShare`)
  or the disk below 5 GB (`lowDiskBytes`).
  SIZE is in TB, GB or MB, the largest unit not above the value,
  with one decimal below 10 and none from 10, rounded down; below 1 MB it is in MB.
- The command does not send the machine's state; the hub reads its own for the end line.
- Then, with a string `session_id` and an effort level or a window, it sends `POST /turn` by `postToService`,
  waiting at most 1 s, with:
  - `id` and `pid`;
  - its start time `at`;
  - `effort`;
  - `limits` `{fiveHour?, week?}`, each `{percent, resetsAt}`;
  - `statusLine: true`.
- `limitParts` makes `5 h: N%` and `week: N%`, N rounded down,
  each followed by `❗️` at 95% or more (`highUsagePercent`).
- `weekParts` makes the weekly window's part of the end line and the board, `week: N% D.Dd`, with no-break spaces:
  - N as in `limitParts`;
  - D.Dd the days passed since `resetsAt` minus 7 days (`weekSeconds`), rounded down to a tenth, and 0.0 before it;
  - none without the window or from its `resetsAt`.
- `runStatusLine` reads stdin and prints the line.
- `status-line.ts` imports only Node modules, `paths.ts` and `service-request.ts`.

<a id="hook-limitstop-details"></a>The stop lines:
- `limitStop`: the `<summary>` of a task notification of an agent or a workflow stopped at a usage limit:
  `WHAT failed: `, the last one before `API error: REASON (error type rate_limit`.
  `taskNote` makes the note `⛔ WHAT stopped: REASON` of it.
- `stopMark`, `⛔`, starts the stop lines and no other note.
  `recordKind` sends `alert: true` with a note that starts with it,
  so the hub posts the note with priority 1, also for a known agent or workflow.
- `teammateStop`: the teammate's NAME and REASON of a `<teammate-message>` tag
  whose message is an idle notification with `idleReason` `failed`, REASON the first line of its `failureReason`.
- `teammateFailure` gives the first of a prompt.
  `recordKind` reads it once for a prompt without origin that is not scheduled, and sends it as `teammateFailure`
  with the note that `teammateStopLine` makes of it:
  - `⛔ Teammate "NAME" stopped: REASON`;
  - `: ` left out with an empty REASON;
  - no line of its message, as the teammate's own hook sends the message in full.
- `usageLimit`, `rate_limit`, is the error type of a usage limit for the hook and the hub alike.

<a id="hook-noteof-details"></a>The notes of prompts:
- `noteOf` makes the note of a record from its origin, its `turnOrigin` and the prompt,
  as [api.md](api.md#48-plugin-options-files-and-hook-output) lists the lines.
- `taskNote` reads `<summary>`, `<event>` and `<status>` of the first `<task-notification>` block,
  and takes the first line of a prompt without one.
- A prompt without origin that is not scheduled gets no note from `noteOf`.
  `recordKind` gives it the stop line of a failed idle notification ([`hook-limitstop`](#hook-limitstop)),
  and no note of a teammate's message.
- `firstLine`, `peerName` and `teammateStopLine` replace control and format characters with spaces
  in each first line and in the sender's name, as `oneLine` does, so a note is one line.
- `shortened` cuts a note to 200 characters, counted in code points.
- `firstLine` and `shortened` are in `messages.ts`, as the cards of agents use them too.

<a id="hook-agentstart-details"></a>The events of agents:
- `agentEvent` runs at SubagentStart, SubagentStop, StopFailure and a tool hook with `agent_id`.
  It sends the event of `agentChange` with the agent's record of `agentRecord`.
  At StopFailure it sends only a teammate's.
  Another agent's StopFailure sends the session's `failure`, as the lead's does.
- `agentRecord` reads the record `TRANSCRIPT/subagents/agent-ID.meta.json`,
  TRANSCRIPT the hook's `transcript_path` without `.jsonl`:
  - every 100 ms up to 20 times at SubagentStart;
  - once at other events.

  It gives the record's first line of `description` and the agent's transcript beside the record.
- `agentRole`:
  - a record with `taskKind` `in_process_teammate` is a teammate, named by its `name`, else `agent_type`;
  - another `taskKind` sends nothing;
  - a non-blank `name` makes a named agent with `toolUseId`;
  - else a subagent with `agent_type`, else the record's `agentType`, and `toolUseId`.

  No record sends nothing, so workflow agents, whose records are in `subagents/workflows/RUN/`, send nothing.
- `agentChange`:
  - `start` at SubagentStart;
  - `stop` with the answer at SubagentStop;
  - `stop` with the error text, and `error` with its type, at StopFailure;
  - `report` with the message of `SubagentHandback` at its start;
  - for `SendMessage`, the event of `messageOf` at a PostToolUse with `success`, and nothing at its other hooks;
  - for another tool, the `step` with the text of `stepText`, without small print, and `end` after the tool use.

  The answer, the error text and the message are cut to 250000 characters by `cut`.
- `messageOf`:
  - `shutdown` for a `shutdown_response` with `approve` true, in `message` or in the input;
  - `message` with `to`, the whole string `message` and `summary`, for a non-blank one;
  - nothing otherwise.
- `sessionAgents`: the named agents and teammates of the records `TRANSCRIPT/subagents/agent-ID.meta.json`
  (`agentRecordFile`), each ID with its name by `agentRole`, read at each call.
  Unnamed subagents and unreadable records are left out.
- `recipientOf`: the name of the session's agent whose ID is `to`, or whose name is `to` in any letter case,
  other than the sender.
  `agentEvent` adds it to a message as `toAgent`.
- A request with `agent_id` has no `answer` and no `effort`.
- `leadTask` runs at the lead's tool hooks of `Agent` and `Workflow`, which send no step:
  - a completed `Agent` result sends `task` with `totalTokens`, `totalToolUseCount` and `totalDurationMs`;
  - a failed one `failed`, or `killed` when interrupted;
  - a `Workflow` result sends `workflow` with `runId`, `workflowName` and `transcriptDir`.
- `taskOf`, at UserPromptSubmit: `task` of a `<task-notification>` with `<tool-use-id>`, a known `<status>`
  and the counts of `<usage>`.

<a id="hook-stepof-details"></a>The steps of tool hooks:
- `stepOf` makes the `step` of a tool hook, as [api.md](api.md#48-plugin-options-files-and-hook-output) lists them:
  - `{id, text}` at PreToolUse;
  - at PostToolUse and PostToolUseFailure, `end: true`
    and the text with the outcome and `duration_ms` formatted by `duration`,
    or with `(in background)` for a launch in the background and for `Monitor`.
- It gives no step without `tool_use_id` or `tool_name`, with `agent_id` or for this plugin's tools,
  and the hook then sends nothing.
  A tool hook with `agent_id` goes to `agentEvent`, and the lead's `Agent` and `Workflow` to `leadTask`.
- `stepText` makes the text from the tool's name and input, cut by `shortened` in `stepOf`.
- `stepText` of the lead's `SendMessage`:
  - `→ @TO: SUMMARY` for a recipient that `recipientOf` finds among the session's agents, read only for a `SendMessage`;
    TO is its name as `viewName` shows it, SUMMARY its `summary`, else the first line of its string `message`;
  - otherwise `🔧 SendMessage`.
- `displayPath` gives a path relative to `cwd`, unless the relative path is absolute or starts with `..`.

#### [`config.ts`](../src/config.ts), [`files.ts`](../src/files.ts), [`paths.ts`](../src/paths.ts)

| Symbol | Contents |
|---|---|
| <a id="config-interactiveentrypoint"></a>[`interactiveEntrypoint`, `interactive`](../src/config.ts) | `false` for `CLAUDE_CODE_ENTRYPOINT` `sdk-cli`, `sdk-ts` or `sdk-py`. `interactive` is `false` for `CLAUDE_CODE_SESSION_ATTENDED` `0` as well. |
| <a id="config-config"></a>[`Config`, `defaultConfig`, `configVariables`](../src/config.ts) | the Main group name, the mode and the expiry hours; their defaults in Claude Code `Claude Control`, `requests` and 23; their variables |
| <a id="config-readconfig"></a>[`readConfig`](../src/config.ts) | `CLAUDE_PLUGIN_OPTION_*` to `Config`, defaults for blank values, with `AGENT Control` for the host of the environment, `ConfigError` texts with the host's place of the options |
| <a id="config-withmachine"></a>[`withMachine`](../src/config.ts) | ` - MACHINE` from `SIMPLEX_MCP_MACHINE` after the Main group name, checked by `validName`, with the `ConfigError` texts of the variable |
| <a id="files-dataroot"></a>[`dataRoot`, `commonRoot`](../src/paths.ts), [`hubFolder`, `sessionFolder`](../src/files.ts) | ROOT, the host's folder in that of `SIMPLEX_MCP_HOME`, which is kept when it is that folder already, or in the home folder; the folder of `SIMPLEX_MCP_HOME` of a ROOT, whose files are not sent; `ROOT/_hub`, `ROOT/_sessions/<lower-case ID>`. `files.ts` exports `dataRoot` of `paths.ts`. |
| <a id="files-sessionfile"></a>[`SessionFile`, `readSessionFile`, `writeSessionFile`, `storedSessions`](../src/files.ts) | `session.json` with number, name, project, creation time, group, aliases, model, effort, a rejected mode `host`, the account, the transcript path, the goal state, the recap and the title read from Claude Code's files, and the Claude Code process of the last registration with its start time. An unparsable file is skipped with a log line. Each write goes to `session.json.tmp`, which is renamed into place. |
| <a id="files-withdrawalsfile"></a>[`withdrawalsFile`](../src/files.ts) | `withdrawals` in the session folder |
| [`touchWithdrawalsFile`](../src/files.ts) | a private write of a new text: the monotonic clock in ns |
| <a id="files-socketpath"></a>[`socketPath`](../src/paths.ts) | `ROOT/service.sock`. A path over 103 bytes is replaced by `TMP/simplex-mcp-HASH.sock`, and Windows uses `\\.\pipe\simplex-mcp-HASH`. `files.ts` exports it. |
| <a id="paths-servicetokenfile"></a>[`serviceTokenFile`](../src/paths.ts) | `service.token`, the name of the token file in ROOT |
| <a id="files-logfile"></a>[`logFile`, `trimLog`, `openLog`](../src/files.ts) | `ROOT/service.log`, emptied when over 10 MB, mode 0600 |
| <a id="files-servicelock"></a>[`serviceLock`, `serviceToken`](../src/files.ts) | `service.lock` and `ROOT/service.token`, the plugin's lock and token. Both names are written with a dot, which `serve` refuses in agent names, so the folders of agents in `~/.simplex-mcp` are not touched. |

#### [`host.ts`](../src/host.ts)

| Symbol | Contents |
|---|---|
| <a id="host-host"></a>`Host`, `claudeCode`, `opencode`, `hosts` | the application whose sessions the service runs: the agent's name, which is the profile's name and the first word of the Main group's default name; the application's name in texts; the data folder in the home folder, and the one in the folder of `SIMPLEX_MCP_HOME`, empty for that folder itself; the option of the commands in texts; the place of the options; whether a channel relays permissions; whether a process has one session; whether it asks before each action in mode `host`, without which that mode is refused. `id` names it on the socket. |
| <a id="host-hostof"></a>`hostOf`, `host` | the host whose `id` is `SIMPLEX_MCP_HOST`, `claudeCode` without it, and an error for another value; the host of this process |
| <a id="host-hostoption"></a>[`hostOption`, `hostCommands`](../src/host-option.ts) | `--opencode` of `link` and `reset-owners`, the first import of `cli.ts`: the option is removed from the arguments and `SIMPLEX_MCP_HOST` set before the other modules read it |

#### [`opencode.ts`](../src/opencode.ts)

The plugin of opencode, run in opencode's process, in Bun. It is a client of the service, as the session server and the hooks of Claude Code are. The socket protocol has two fields for it, `host` of `/status` and `onceOnly` of `/ask`. `opencode/simplex.mjs` is its entry.

```mermaid
sequenceDiagram
  participant G as Session group
  participant D as Service
  participant P as Plugin
  participant O as opencode
  G->>D: message of a member
  D->>P: /attach line: prompt
  P->>O: POST /session/ID/prompt_async, the prompt in a channel tag
  O->>P: hook chat.message
  P->>D: /turn prompt
  O->>P: message.part.updated, message.part.delta
  P->>D: /turn text, step, agent
  O->>P: permission.asked or question.asked
  alt tool approved for the session
    P->>O: reply once
  else
    P->>D: /ask
    alt answered in the group
      D-->>P: decision
      P->>O: reply, or reject
    else answered in opencode
      O->>P: permission.replied, question.replied or question.rejected
      P->>D: /ask closed, the card ends
    else the tool call or the turn ended, as after an interrupt
      O->>P: message.part.updated completed or error, session.idle
      P->>D: /ask closed, the card ends
      P->>O: reject
    end
  end
  O->>P: session.idle
  P->>D: /turn answer, usage
```

| Symbol | Contents |
|---|---|
| <a id="opencode-host-api"></a>`Http`, `PluginInput`, `ToolContext`, `Hooks`, `OpencodeEvent`, `Status`, `Part`, `ToolState`, `ToolPart`, `SessionInfo`, `AgentInfo`, `MessageInfo`, `SessionError`, `PermissionAsked`, `QuestionAsked` | the parts of opencode's plugin interface, HTTP API and events that the plugin uses |
| <a id="opencode-plugin"></a>`opencodePlugin`, `Plugin`, `PluginDeps`, `PluginContext`, `toastMs` | no hooks in a command that nobody attends and for an invalid option, whose text is shown in a toast. Otherwise ROOT, errors in `ROOT/service.log`, the hooks, and `Plugin.run` after the plugin is loaded, since a request to opencode before that would wait for the plugin. In the terminal interface toasts are shown 2 s after the load, as earlier ones are lost. `Plugin` keeps the subagents' sessions until they are deleted. |
| <a id="opencode-attended"></a>`attended`, `inTerminal`, `commands`, `attendedCommands` | the terminal interface, by the script of its worker, and the commands `serve` and `web`, the first command among the arguments. The minimal interface `--mini` has none. |
| <a id="opencode-optionvariables"></a>`optionVariables`, `defined` | the plugin's options `main_group`, `approve` and `expire_hours` as `CLAUDE_PLUGIN_OPTION_*`, which replace those of the environment |
| <a id="opencode-sessionuuid"></a>`sessionUuid` | the service's session ID, a UUID from the SHA-256 of opencode's session ID |
| <a id="opencode-channeltag"></a>`channelTag`, `attribute`, [`escapedChannel`](../src/protocol.ts) | a prompt of the group as Claude Code shows it to its model: the tag `channel` with `from`, `item`, `file`, `reply_to`, `reply_to_from` and `edited`. `&`, `"`, `<` and `>` of the values are escaped and control characters folded to a space; `<channel` and `</channel` of the text get `&lt;`, also when the hub compares a prompt with the message it pushed. |
| <a id="opencode-api"></a>`Api`, `result` | requests to opencode by the client of the plugin, in the plugin's project, with an error thrown; the rules of a session, those of its agent and then its own; toasts |
| <a id="opencode-plugin-start"></a>`Plugin.run`, `start`, `openFirst`, `create`, `maxListed` | once the service runs, opens the newest root session of the project with `session.json` that no other process has (status 423), or else creates one, so that the first prompt can come from the group. In the terminal interface a session is created and shown only in a project without sessions, 2 s after the load and while none was opened, because opencode reports neither what its interface shows nor when it takes the request. Without owners, a toast names the command of the Main group link. A failure is logged, shown in a toast once, and the start repeated, 1 s later at first, doubled up to 30 s, except after a `ProtocolError`. |
| <a id="opencode-plugin-hooks"></a>`Plugin.hooks` | `event` and `chat.message` return at once, and their failures are logged. `tool.execute.before` passes a call to [`CallGuard.call`](#call-guard-call), which keeps its input until the call ends. `shell.env` passes a command to [`CallGuard.command`](#call-guard-command). The instructions are added to the system prompt of a session that the plugin opened, with those of the channel, and of its subagents, without them. The tools are those of the session server with the prefix `simplex_`, with their JSON schemas set at `tool.definition`. |
| <a id="opencode-plugin-open"></a>`Plugin.session`, `open`, `close`, `sessionOf` | the `Session` of an opencode session, connected when it is opened; the session of a subagent's session is its parent's |
| <a id="opencode-plugin-onevent"></a>`Plugin.observe`, `onEvent` | `observe` passes the agent of a message, requests, their answers and the ends of calls, turns and sessions to the [`CallGuard`](#call-guard-calls) at once, in the order of the events. `onEvent` passes events to the session they name; a root session is opened when it is created and closed when it is deleted. The asks of a session, a subagent's included, are withdrawn when it is idle or deleted. |
| <a id="opencode-plugin-onprompt"></a>`Plugin.onPrompt` | the texts of a prompt that are not synthetic. A session unknown to the plugin is read first, and opened unless it has a parent. |
| <a id="opencode-plugin-onpart"></a>`Plugin.onPart` | texts of the session, tool parts as steps, also of a subagent, the tool `task` as a subagent; none for the plugin's tools and `question`. At the end of a call its asks are withdrawn, unless a later call has its ID. |
| <a id="opencode-plugin-onpermission"></a>`Plugin.onPermission`, `PermissionCard`, `permissionCard`, `fieldName`, `visible`, `changedPaths`, `fits`, `changeLine`, `fieldsOf`, `onceOnlyPermissions`, `diffFields`, `maxRequestBytes`, `maxRequestLines`, `maxDiffBytes`, `maxDiffLines`, `maxCutLines`, `maxCutLength` | `once` for a tool approved for the session, without a card, except for `external_directory` and `doom_loop`, whose approval for the session would cover every folder and every call. Otherwise `/ask` with the permission as the tool, the agent of a subagent, the description of the call's input and a preview of the call, both with the fields of the input that the tool has, as `tool.definition` gave them, and for another tool with all: the folders of `external_directory`; the changes of a patch, each with its type, the destination of a moved file and whether a file is replaced, or the command, or the file; the other fields of the input, such as `workdir`, and the description unless the card shows it whole; the diff, or what the agent gave for the change when the diff is withheld. For `doom_loop` the repeated tool and its input. Without any of these, the patterns. The further lines of each of them start with two blanks, and a name of a field with other characters than those of an identifier, `.`, `$` and `-` is quoted. A backtick is shown as `ˋ`, a control, format or ignorable character and a blank other than a space by its code, and 40 blanks or more by their number. A request, without its diff, over 3,000 bytes as JSON or 60 lines is cut to 20 lines and 1,000 characters, with `…`, and is `terminalOnly`, as is the request of a call whose input the plugin doesn't have. A diff over 6,000 bytes or 150 lines, or of a file that the rules don't allow to read, also when they can't be read, is replaced with its number of lines. A request that opencode answered meanwhile gets no card. Before `allow`, also of a tool approved for the session, the paths of the call are checked again, and a failed check rejects the request with its text and posts a line (`Session.refuse`). `allow` is answered with `once`, so opencode keeps no rule, and `deny` with `reject` and the message. opencode gives the model that message, and the turn goes on, unless other permissions of the session were pending: it rejects them as well, which ends the turn. |
| <a id="opencode-plugin-onquestion"></a>`Plugin.onQuestion` | `/ask` with the questions. The answers are sent in the order of the questions; `deny` rejects the request, and so does an answer that is no option of a question that takes only its options. |
| <a id="opencode-plugin-call"></a>`Plugin.call` | a tool call: the input checked by the tool's schema, opencode's permission with the name of the tool, `ServiceLink.call` of the session, also for a subagent. A refused call is thrown, which opencode shows as the tool's error. |
| <a id="opencode-session"></a>`Session`, `SessionContext`, `SessionApi` | one session of opencode 1 or 2 with a group: its `ServiceLink` with opencode's process, the project and the record `ROOT/_records/ID.json`, which is created when missing, as the service reads the start time of a process only with its record. `SessionApi` reads what a prompt of the session needs and returns what sends it, and reads the accumulated cost, in the version of opencode. |
| <a id="opencode-session-post"></a>`Session.post` | `/turn` requests, one after another, with the time of the event, and with the fields of `read`, which is called when the earlier ones are sent |
| <a id="opencode-session-cost"></a>`Session.costText`, `Api.cost`, `costOf`, `amount`, `smallAmount` | ` · session cost AMOUNT` after the usage: the `cost` that opencode keeps for the session, with that of its subagents' sessions, which it keeps apart. An amount below $0.01 has two significant digits. Nothing for zero, as without prices in opencode's configuration, or for a failed request, which is logged. |
| <a id="opencode-session-reach"></a>`Session.reach`, `log`, `turnAttempts` | a request after the connect, repeated while the service does not answer or returns 409 or 503: a turn 5 times, a prompt of `/ask` until it is decided. The delay is 1 s at first, doubled up to 30 s. |
| <a id="opencode-session-ask"></a>`Ask`, `Session.ask`, `refuse`, `answered`, `withdraw` | the `/ask` stream, closed when opencode reports the request's answer. The decision is sent to opencode unless the stream was closed, once: a failed answer is logged. Without a decision, as without an approver or after the expiry, a line says that opencode waits. `withdraw` closes the streams of requests that are over and rejects them in opencode, which leaves them pending after an interrupt, so that a later approval performs nothing. |
| <a id="opencode-session-online"></a>`Session.onLine`, `send`, `Api.prompt` | prompts of the group, one after another, with the agent, the model and the variant that the session has, as opencode would otherwise take its default agent; the time of the prompt is taken once these are read. A refused prompt gets a line in the group, and one that starts no turn its failure. |
| <a id="opencode-session-prompt"></a>`Session.prompt` | a prompt posted with the model, a switch of it and the effort, `default` after another variant, mid-turn while a turn runs. It starts no turn by itself, as opencode can refuse it. |
| <a id="opencode-session-turn"></a>`Turn`, `RunningTurn`, `TurnEnd`, `Session.status`, `startTurn`, `interrupted`, `error`, `compacted`, `idle`, `writeRecord` | the turn, `idle` or `running`, changed only by opencode's events: `busy` starts it, at the time of its prompt, and `idle` ends it, once. Its end is an answer, an interrupt, or a failure; an overflow of the context is a failure unless opencode summarises the context. The end is posted: the answer, its last text, with the usage and the accumulated cost, and a line when it is blank; a line for an interrupt; the failure. A turn that nobody prompted and that has no text, as of a summary, posts no end. A failure outside of a turn is posted once for the prompt that caused it, and otherwise logged. Texts, steps and tokens count only while a turn runs, as opencode repeats the parts of a forked session. A line is posted for each reason for which opencode repeats a request. The record of the session's state follows the turn. |
| <a id="opencode-session-message"></a>`Session.message` | the model, and the tokens of each assistant message of the turn; the output tokens with the reasoning, which opencode counts apart. The message of a summary has neither, and its text is not posted. |
| <a id="opencode-session-text"></a>`Session.text`, `delta` | a text part as a live text, its deltas posted by whole lines, the rest at its end; a part whose start was not seen is posted whole at its end. Reasoning has no text part, so its deltas are dropped. |
| <a id="opencode-session-step"></a>`Session.step` | a tool part at its first `running` and at its end, with the outcome and the time, by the ID of the part, as the IDs of calls come from the model's provider and can repeat |
| <a id="opencode-session-task"></a>`Session.task`, `agentStarted`, `agentEnded` | a subagent from the time its session is known to the end of its call, with the first line of its result; once for each call |
| <a id="opencode-steptool"></a>`stepTool`, `claudeTools`, `isEnded` | the tools of opencode 1 and 2 by the names that `stepText` knows, with the file of `filePath` or `path`; whether a tool call ended |

#### [`call-guard.ts`](../src/call-guard.ts)

Checks of some tool calls in opencode, before opencode evaluates its permissions and before it spawns a command. They apply the rules that opencode has for the session: those of its agent, its own, and those that `always` added, which the plugin takes from the requests and their answers. They are no isolation: opencode's permissions aren't either, as its security policy states.

```mermaid
flowchart TD
  before["tool.execute.before"] --> path["path arguments, patch headers, instructions beside a read: a link is refused unless the rules allow its place"]
  before --> task["task: references to files and agents removed unless the rules allow them"]
  before --> bash["bash: the command kept by session and call"]
  bash --> env["shell.env"]
  asked["permission.asked for bash"] --> env
  env -->|"asked, or allowed by default, or plain with each step allowed"| run["the command runs"]
  env -->|otherwise| refused["refused"]
```

| Symbol | Contents |
|---|---|
| <a id="call-guard"></a>`CallGuard`, `Project`, `Sessions`, `Call` | the checks of one project, with its calls, the open requests, the agents of the running messages and the rules that `always` added. `Sessions` reads the rules of a session with an agent, the parent of a session and the names of the agents. |
| <a id="call-guard-call"></a>`CallGuard.call`, `recheck`, `recheckOpen`, `check` | the checks of a call at `tool.execute.before`, for the main session and its subagents, by the rules of the agent whose message makes it, or of the agent that opencode 2 names. A thrown error is the tool's result. A tool that [`Tools`](#call-guard-tools) refuses is refused. Each path field of the tool is checked, each text of a list one by one, except a web address in a field that takes one; a value of another type is left to opencode. A `task_id` of a session that is no subagent of the caller is removed, so that a new one starts. `recheck` repeats the checks of the paths of a call that is not over; `recheckOpen` also those of the session's calls from programs of Code Mode that are not over. |
| <a id="call-guard-link"></a>`CallGuard.checkLink`, `inProject`, `allows`, `reaches`, `action`, `checkPatch`, `isStricter`, `Folder`, `patchHeader`, `strictness`, `withRealFolder`, `contains`, `isFolder`, `isEntry`, `realPath`, `isUrl` | a path whose real path differs is refused with the name of the real one, unless the rules allow that: `external_directory` for a place out of the project, where a rule for a folder that is a link also counts for its real place, and the tool's own permission for the place. opencode evaluates the given path itself, so the stricter rule applies. A path with `..` is replaced with the path that it has as text, which opencode evaluates, except a path of another environment of opencode 2. A project that is reached through a link keeps its paths. The files of a patch likewise; of a file that it deletes, the folder. A file that a patch moves is refused when the rules for its destination are stricter than those for the file. A path that does not exist yet has the real path of its folder. A link without a target is refused. With version 1 on Windows, a command's folder that starts with `/` is left to its shell. |
| <a id="call-guard-instructions"></a>`CallGuard.checkInstructions`, `foldersUp`, `firstFile`, `isFile` | a `read` is refused when an instruction file that opencode loads for it, as [`Tools`](#call-guard-tools) names them, is in a place out of the project that the rules don't allow, or in one with a stricter rule for `read` than the file's own path. Version 1 loads, for a file in a subfolder, the first existing one of `AGENTS.md`, `CLAUDE.md` and `CONTEXT.md` of that folder and of each one between it and the project, so only links among them are checked. Version 2 loads the first of `AGENTS.md` and `CLAUDE.md` that is a file, after its links. |
| <a id="call-guard-references"></a>`CallGuard.withoutReferences`, `permitsReference`, `mayRead`, `taskStarted`, `taskEnded`, `fileReference` | a backtick before each `@NAME` in the prompt of a subagent that is a file which the rules don't allow, or an agent unless the rules allow every agent. A subagent that the person started with a command has the ID of its part as the call, and keeps its prompt. |
| <a id="call-guard-calls"></a>`CallGuard.begin`, `known`, `isDirect`, `isPending`, `mayShow`, `message`, `asked`, `replied`, `isApproved`, `ended`, `idle`, `forget`, `KnownCall`, `PermissionRequest` | the calls by session and ID: `open`, `asked` after a request for the shell, `approved` after someone approved the request for the whole command, or `over`; and whether a program of Code Mode made the call. `forget` removes the calls of a session that began before a time, and the requests of calls it no longer has, which opencode 2's plugin does at the end of each execution, with the time of that end. A call with the ID of one that is not over is refused. A rejected request, the end of the call, its command's start, the end of the turn and that of the session make it `over`. A request is pending until its answer or the end of the turn. `mayShow` tells whether the rules allow to read each of the files, by its own and its real path. `always` adds the patterns of its request to the rules, and the other requests of the session that they cover are answered by opencode itself: such an answer adds nothing and makes its call `open` again. |
| <a id="call-guard-command"></a>`CallGuard.command`, `wayToAsk`, `isAllowed`, `isAllowedStep`, `mayMatchOthers` | a command, checked at `shell.env`, which opencode triggers before it spawns it. It runs when opencode asked for that call, when the rules allow a command that no rule names, or when it is plain, the rules allow each form of its steps, and a folder that it changes to is below its own and in the project. A step with `*` or `?` is allowed only while no rule for `bash` asks for or denies particular commands. A command allowed by its steps gets an empty `CDPATH`. Otherwise it is refused, also when the rules can't be read and when its call is over, with the advice to pass it to a shell, or to write plain steps when the rules deny one. A command that the person types in opencode has no call and is left alone. |
| <a id="call-guard-plainsteps"></a>`plainSteps`, `Step`, `posixWord`, `windowsWord`, `keywords` | the steps of a plain command: simple commands whose words are literal or have `*` and `?`, joined by `&&`, `\|\|`, `;`, `\|` or a line end, whose output may go to `/dev/null` or `2>&1`; the first may be `cd` with one folder, and then no word has `..` as a part of its path. The forms of a step are its text, the text without quotes and repeated blanks, and on Windows that without backslashes. None for any other command, such as one with a variable, an escape, a substitution, a file redirection, a keyword or a builtin that evaluates its words. Words of Windows have double quotes only. |
| <a id="call-guard-rule"></a>`Rule`, `Rules`, `CallGuard.rules`, `evaluate`, `allowsByDefault`, `allowsEvery`, `fromDefault`, `matches` | a rule of opencode; the action of the last one for a permission and a pattern, `ask` without one; whether the last one for every pattern allows it, and whether no later one differs |
| <a id="call-guard-tools"></a>`Tools`, `PathField`, `opencode1Tools`, `opencode2Tools`, `isInternal`, `own`, `resolvePath`, `windowsPath` | what differs between the versions of opencode, by the tool's own name only: the path fields of each tool, with their permission, the extensions that the tool may give the file it writes, and whether the field also takes web addresses, which are not checked; the tools that are refused; the names of the shell and the patch tool; the lines of a patch as opencode reads its headers; the paths left to the shell; the texts that name a path of another environment; the paths that a given text names; the text by which rules name a path, and whether its rules ignore case; and the instructions that opencode loads for a read. Version 1: paths in the project's folder, headers as written, rules relative to the worktree, the instruction files that are links in the folders between the file and the project. Version 2: also the paths of `generate_image` and `generate_video`, the image's path with each of its formats, the folder of `opencode_session_move`; a path of another environment, `name:/…`, `name:~…` or `wrk_…:/…`, as opencode's `EnvironmentPath.parse` reads it, keeps its `..`; `cd` refused, as the checks resolve paths in the project's folder; headers without their blanks; `~` is the home folder, and `local:` followed by an absolute path names that path too; on Windows, `/c/`, `/c:/`, `/cygdrive/c/` and `/mnt/c/` are the drive `C:/`, and `~\` starts a path in the home folder, as in opencode's `windowsPath` and `resolvePath`; rules relative to the project's folder for a path in it or in the worktree, and absolute otherwise, ignoring case for paths on macOS; the instruction files, `AGENTS.md` before `CLAUDE.md`, in the folders from the real place of the file, or of the folder, up to the real project's folder or one that contains it, for a path in the project, without the file itself. |
| <a id="call-guard-whole"></a>`CallGuard.wholeCommand`, `commandCheck`, `approveWhole`, `evaluated`, `isConfigured`, `Evaluation`, `WholeCommand`, `CommandCheck` | version 2: a command with a step whose form, as written or without its quotes and repeated blanks, the rules for the shell deny is refused. Unless these rules allow every command, a command that is not plain steps, a step whose forms the rules treat differently, a step with `*` or `?` while a rule asks for or denies particular commands, and a change to a folder that is not below the command's own and in the project are asked for as the whole command. Only when someone answered that request, opencode's requests for that call are allowed; when the request was allowed without being asked, as by a saved "Allow always", opencode's requests for the parts that only the configured rules allow ask. The command is offered for "Allow always" only without `*`, `?` and `\`, which a saved rule would read as a pattern, and when the configured rules don't allow it. While that request waits, it asks also when opencode evaluates it again after an "Allow always" of another request, so that a saved prefix doesn't answer it. A `deny` stays a `deny`, also after the approval. While `CDPATH` is set, a change of folder is asked for as a whole, as `cd` may then leave the project. Before it is answered, a request of that call that only the configured rules allow asks; one that a saved "Allow always" allows stays allowed. The command that an automation stores is checked at its creation, from the request's metadata: refused, or asked for when it would be asked for as a whole. |

#### [`opencode2.ts`](../src/opencode2.ts)

The plugin of opencode 2. Its server part runs in opencode's server, which is a background service shared by all terminals and projects, a private server of a terminal (`--standalone`), or that of `opencode run`: one instance for each project, each of which receives the events of all projects. Its terminal part runs in each terminal. The sessions, their groups and their texts are those of [`opencode.ts`](#opencode-session).

```mermaid
sequenceDiagram
  participant G as Session group
  participant D as Service
  participant P as Server part
  participant O as opencode 2
  participant T as Terminal part
  T->>P: RPC attach
  P-->>T: the session it created, a notice
  G->>D: message of a member
  D->>P: /attach line: prompt
  P->>O: session.prompt, the prompt in a channel tag
  O->>P: hook prompt
  P->>D: /turn prompt
  O->>P: session.text.*, session.tool.*
  P->>D: /turn text, step, agent
  O->>P: hook evaluate
  P-->>O: allow for a tool approved for the session
  O->>P: permission.asked
  P->>D: /ask
  alt answered in the group
    D-->>P: decision
    P->>O: permission.reply
  else answered in opencode
    O->>P: permission.replied
    P->>D: /ask closed, the card ends
  end
  O->>P: session.execution.succeeded, failed or interrupted
  P->>D: /turn answer, usage
```

| Symbol | Contents |
|---|---|
| <a id="opencode2-host-api"></a>`Context`, `OpencodeEvent`, `SessionInfo`, `RequestMessage`, `ModelRef`, `Tokens`, `PermissionRule`, `PermissionAsked`, `Evaluation`, `ExecuteBefore`, `ToolInfo` | the parts of opencode 2's plugin interface and events that the plugin uses |
| <a id="opencode2-plugin"></a>`serverPlugin`, `Plugin`, `Plugin.load`, `PluginDeps`, `PluginContext`, `configOf` | ROOT, errors in `ROOT/service.log`, the hooks, the tools and the RPC of the terminal part, then the start, except in a private server. An invalid option is the notice of the terminal part; the hooks still check the calls, and the plugin adds no SimpleX tools and never starts. [`opencode/simplex.mjs`](../opencode/simplex.mjs) runs `setup` through opencode's adapter of promise plugins and wraps the tool `question`. |
| <a id="opencode2-attended"></a>`isPrivate`, `locationKey` | a private server, `serve --stdio`, of `opencode run` or of a terminal with `--standalone`: the plugin starts when a terminal part attaches, so `opencode run` in a private server has no group. The locations that a terminal part attached to are kept for the process, in `PluginDeps.attended`, so that the plugin starts at once when the server loads such a location anew, as the terminal part attaches only once. A private server ends with its terminal. `opencode run` in the background service runs there, and its session gets a group like any other. |
| <a id="opencode2-api"></a>`Api` | the rules of a session for the checks of calls, those of its agent, or of the default agent, the first one, when neither the call nor the session names one, `deny` for every action when the named agent is missing, and then its own; the prompts of the group, with the session's own agent and model; the parent of a session and the names of the agents |
| <a id="opencode2-cost"></a>`Api.cost`, `Api.children` | the `cost` of the session with those of its subagents' sessions, page by page |
| <a id="opencode2-plugin-start"></a>`Plugin.begin`, `run`, `start`, `openFirst`, `create`, `Phase` | the phase of the plugin: loaded, starting, or ready once the start succeeded. Once the service runs, opens the newest root session of the project with `session.json` that no other process has (status 423), or else creates one and gives it to the terminal part. In a location of a workspace, which opencode's API doesn't let a plugin create sessions in, it does neither. Without owners, a notice names the command of the Main group link; after a start, an earlier notice is dropped. A failure is logged, the first one is a notice, and the start repeated, 1 s later at first, doubled up to 30 s, except after a `ProtocolError`. |
| <a id="opencode2-terminal-rpc"></a>`TerminalState`, `rpcDefinition`, `Plugin.show`, `stateOf`, `ownerNotice` | the RPC `simplex` of [`opencode/rpc.json`](../opencode/rpc.json): `attach` starts the plugin in a private server and returns the session that the plugin created, to the first terminal only, and the latest notice, with that of the link read again from the service; the event `state` repeats them on each change. A field without a value is left out, as opencode checks the output by its schema. |
| <a id="opencode2-plugin-hooks"></a>`Plugin.register`, `onCall`, `dispose`, `isUnattended`, `isRunSession` | `execute.before` passes a call to [`CallGuard.call`](#call-guard-call) and asks for a command as a whole when [`wholeCommand`](#call-guard-whole) returns it; inside a program of Code Mode, such a command is refused. `evaluate` applies [`evaluated`](#call-guard-whole), and asks when it fails and the request would be allowed; then it allows a request that would ask, for a tool approved for the session, except for `external_directory` and `doom_loop`, when the request names a call that the model made itself, outside of a program of Code Mode, or a program of Code Mode, whose calls' requests name it, and the paths of that call pass [`recheckOpen`](#call-guard-call). A request of an automation of opencode stays: its creation, with the metadata `unattended`, a request of a call of the tools `automation_…`, the calls of its programs, the start of its subagent, which names no call, the calls in that subagent's session, `ses_aut_…`, which `isRunSession` tells, and in that session's subagents. The calls in a step of a session, and in its subagents, stay as well when the newest of the step's messages that is a person's prompt, an automation's prompt, with the metadata `automation`, or a message of OpenCode Console's watches, with the metadata `source: "console.watch"`, is not a person's prompt; `isUnattended` tells these sessions. `prompt` records the ID of each prompt without the metadata `automation` as a person's, and passes the text with the session's model, and `context` sets from the step's messages whether the session is unattended, then adds the instructions to the system prompt of a session that the plugin opened, with those of the channel, and of its subagents, without them. The SimpleX tools have the prefix `simplex_` and are called directly, outside of Code Mode. `dispose` closes the sessions and the events. |
| <a id="opencode2-plugin-open"></a>`Plugin.session`, `open`, `close`, `sessionOf`, `known` | the `Session` of an opencode session; the session of a subagent's session is its parent's. A prompt of a session unknown to the plugin reads it first, and opens it unless it has a parent. |
| <a id="opencode2-plugin-onprompt"></a>`Plugin.modelOf` | the model of a session, from its creation, a switch and each step |
| <a id="opencode2-plugin-onevent"></a>`Plugin.subscribe`, `observe`, `onEvent`, `ended`, `isOwn`, `Outcome`, `eventTypes` | the events of the types it handles, subscribed again 1 s after a failure of the stream. `observe` passes the requests, their answers and the ends of calls, turns and sessions to the [`CallGuard`](#call-guard-calls), in the order of the events, and makes it forget the calls of a session whose execution ended; for a deleted session, it also drops the recorded prompts and whether the session is unattended. `onEvent` passes the events of the sessions it knows, once the plugin started: a root session of the project is opened when it is created or moved into the project, and closed when it is deleted or moved out of it; `isOwn` compares the folder and the workspace of a location. `execution.started` starts a turn, `retry.scheduled` posts a line, and the end of an execution ends it with its outcome, withdraws the asks of the session's known calls and ends the subagent of a child session, with the first line of its last text or of its failure. |
| <a id="opencode2-text"></a>`Plugin.onText`, `textKey` | the texts of a root session, by message and ordinal; the last text of a child session, for its report |
| <a id="opencode2-step"></a>`Plugin.onTool`, `ToolCall`, `stepKey` | a tool call by message and ID: its name from `tool.input.started`, its input and its start from `tool.called`, as a step of the session or of its subagent, without the plugin's tools and `question`; a failure with the type `aborted` is an interrupt. At its end, the asks of the call are withdrawn, unless a later call has its ID. |
| <a id="opencode2-subagent"></a>`Plugin.onSubagent`, `Child` | the tool `subagent`, which returns when the child session starts, as a subagent from then to the end of that session's execution; a follow-up to a running subagent is part of its run. The last text of the child is kept until its run ends. |
| <a id="opencode2-permission"></a>`Plugin.onPermission`, `requestOf` | `/ask` with the action as the tool, the agent of a subagent, and the card of [`permissionCard`](#opencode-plugin-onpermission) with the call's input; a request of a call inside a program of Code Mode names the program's call, so the plugin doesn't have its input, and its card shows the resources and is answered in opencode only. The card shows the command of a shell, and the diff of the files, which is replaced with its number of lines when the rules don't allow to read a file of the diff or of the request, such as the source of a moved file. A request that opencode answered meanwhile gets no card. Before `allow`, the paths of the call are checked again. `allow` is answered with `once`, so opencode saves no rule, and `deny` with `reject` and the message, with which opencode lets the turn go on. A withdrawn card only ends in the group: opencode removes the requests of an interrupted call itself, and keeps those of a program of Code Mode that runs on in the background. A request of a call that the plugin doesn't know, such as one of a background job, belongs to no call, so the end of an execution doesn't withdraw it. |
| <a id="opencode2-question"></a>`Plugin.question`, `QuestionInput`, `QuestionAnswer`, `answered` | `/ask` with the questions of a call of `question`, which [`opencode/simplex.mjs`](../opencode/simplex.mjs) races against opencode's own form: the first answer counts, and the other side ends. The group's card is posted at once, also while opencode asks for the permission `question`. The answers in opencode's result, none for an unanswered question; `deny` fails the call with its message. A session without a group waits for opencode's form. |
| <a id="opencode2-tools"></a>`Plugin.call` | a call of a SimpleX tool: the input checked by the tool's schema, opencode's permission with the name of the tool, `ServiceLink.call` of the session, also for a subagent. A refused call is thrown. |

#### Plugin files

| File | Contents |
|---|---|
| [`opencode/simplex.mjs`](../opencode/simplex.mjs) | the entry of the plugin of opencode 1 and 2, `main` and `.` of `package.json`, which both versions load: its ID `simplex`; in opencode 2, where `effect` and `@opencode/plugin` are opencode's own modules, the wrapped tool `question` and `serverPlugin` through opencode's adapter of promise plugins; in opencode 1, without them, `opencodePlugin` |
| [`opencode/tui.mjs`](../opencode/tui.mjs), [`opencode/rpc.json`](../opencode/rpc.json) | the terminal part of the plugin of opencode 2, `./tui` of `package.json`, in plain JavaScript, as opencode's terminal loads only ES modules: it calls `attach` in its project, again 1 s later at first, doubled up to 30 s, until the server part answers, and follows `state`, again 1 s after its stream ends; a new notice is a toast, and the session that the plugin created is shown while the terminal shows no session. `rpc.json` is the RPC `simplex` of both parts. Its `tui` function does nothing; with it, opencode 1's terminal accepts the module as a plugin of its own. |
| [`.claude-plugin/plugin.json`](../.claude-plugin/plugin.json) | plugin `simplex`, version, description, `userConfig` |
| [`.mcp.json`](../.mcp.json) | server `simplex`: `node dist/cli.js session` in the plugin's folder, tool call timeout, options as environment variables |
| [`hooks/hooks.json`](../hooks/hooks.json) | SessionStart: `dist/cli.js hook session-start`; PreToolUse: `allow.js` for the plugin's tools, and for every tool `dist/cli.js hook turn` in the background and the `mcp_tool` hook that calls `pre_tool_use` of the server `plugin:simplex:simplex`; UserPromptSubmit, Stop, PostModelSwitch, PostToolUse, PostToolUseFailure, PostCompact: `dist/cli.js hook turn`, in the background; MessageDisplay: `dist/display.js`, with a 2 s timeout, which Claude Code waits for |
| [`package.json`](../package.json) | `bundleDependencies: true`. The production packages are bundled in the package's `node_modules`, without a lockfile, so Claude Code installs nothing in the plugin's folder. [`package-lock.json`](../package-lock.json), the tree of `npm ci`, is not packed. |
| [`plugin/allow.js`](../plugin/allow.js) | PreToolUse allow decision |
| [`/.claude-plugin/marketplace.json`](../../../.claude-plugin/marketplace.json) | marketplace `simplex-chat`, plugin source npm `@simplex-chat/mcp` |

### 8.3 State

Memory of the service:

| Item | Holder | Written by | Read by |
|---|---|---|---|
| Entries of open sessions | [`Service.entries`](../src/service.ts) | `entry`, idle close, stop | routes, `status` |
| Line writers of the attachments | [`Entry.writers`](../src/service.ts), each with the process ID of its `/attach` | `onAttach` | `Session.onLine` |
| Stored sessions, next number | [`Service.stored`, `nextNumber`](../src/service.ts) | `Service` constructor, `openAgent` | `openHub`, `openAgent` |
| Aliases of sessions | [`Service.aliases`](../src/service.ts), ID to session ID | `Service` constructor, `alias` | `canonical`, `resolve` |
| Titles by process | [`Service.titles`](../src/service.ts), PID to session ID, time and the name of a held title, and the `titled` signal | `onTitle`, `applyTitle` | `processSession`, the wait of `resolve`, `onSession` |
| Registrations by process | [`Service.registered`](../src/service.ts), the signal of a `/session` with that PID | `onSession` | the wait of a held title |
| Held titles | [`Service.held`](../src/service.ts), PID to its last held `/title` request | `onTitle`, the end of its wait | `onTitle`, `shutdown` |
| Processes of unattended runs | [`Service.unattended`](../src/service.ts), PID to the time of its mark | `onTitle` with `unattended` | `onSession` |
| Process of a session server | [`Entry.pid`, `Entry.started`, `Entry.seen`](../src/service.ts) | `onSession`, the end of the last attachment | `processSession`, `onSession`, the line writer of `onAttach` |
| Sessions | [`Hub.sessions`](../src/hub.ts), by number | `Hub.session` | events, Main group commands |
| End of the held prompts | [`Hub.promptsHeldUntil`](../src/hub.ts), 30 s after the stored sessions opened | `Hub.open` | `Session.deliver` |
| Prompts in delivery | [`Session.delivery`](../src/hub.ts), a promise chain in arrival order | `onMessage`, `onReaction` | `deliver` |
| Refused reactions | [`Session.refusedReactions`](../src/hub.ts), the member and item IDs of each reaction that got `This reaction is not supported.` | `refuseReaction` | `refuseReaction` |
| Live steps | [below](#live-steps) | `step` | `step`, `endSteps`, `expireLive` |
| Finished steps | [`maxFinished`, `Session.finished`](../src/hub.ts), the IDs of the last 100 steps whose line was completed at their end or by `endSteps`, or posted at their end | `step`, `endSteps` | `step` |
| Updates of lines | [`Session.finalizing`](../src/hub.ts), the promise of every update of a line started so far, of steps, texts and opening messages | `finalize` | `endSteps`, `endLive`, so `Hub.stop` waits for them |
| Edits of agents' messages | [`Live.edits`](../src/agents.ts), the chain of a card's edits | `showCard` | `endLive`, so `Hub.stop` waits for them |
| Opening messages | [`Opening`, `Session.openings`](../src/hub.ts): for each, the start of its prompt's hook, its end, the start of the next prompt's hook that starts a turn, the promise of its item's ID, and the wall-clock time of `openTurn` | `openTurn`, `boundOpenings`, `takeOpening`, `closeOpenings` | `openingFor`, `takeOpening`, `closeOpenings` |
| Live texts | [`LiveText`, `Session.texts`](../src/hub.ts), by `message_id`: the start of its first batch's hook, the batches by index, the next index to append, the index of the final batch, the text of its finished parts, its current part, the promise of the item's ID, the text sent last and the wall-clock time of that send, the wall-clock time of the send of its live message, the timer of the next update or of the end, the mark of a refusal, and the mark of a complete text | `addBatch`, `completeText`, `showText`, `updateText`, `endText`, `refuseText`, `dropText` | `addBatch`, `endTexts`, `claim`, `expireLive` |
| Ended texts | [`Session.endedTexts`, `recentTexts`](../src/hub.ts): the last 100 `message_id`s of texts that ended or were dropped; the last 20 texts that ended with a message or that a group preference refused | `dropText`, `addBatch`; `endText`, `refuseText` | `addBatch`; `claim` |
| Order of live posts | [`Session.liveOrder`](../src/hub.ts), the chain of live posts | `queueLive` | `queueLive` |
| Check of live posts | [`stepCheckMs`, `Session.expiry`](../src/hub.ts), an unreferenced timer that runs `expireLive` every minute while a step, an opening message or a text is live | `watchLive` | `watchLive` |
| Actions of a session | [`Session.actions`](../src/hub.ts), numbered from 1 per session group | tools, `permission`, `requestMode` | `Control`, `busy` |
| Pushed prompts | [`Session.pushed`](../src/hub.ts), at most 20, each kept until it is matched by a turn's prompt. An entry is marked `quoted` once it is quoted by an answer without a turn record. | `deliver`, `turnQuote` | `turn`, `turnQuote` |
| Files of prompts in transfer | [`Session.receiving`](../src/hub.ts) | `receive`, its 10-minute timer | `fileDone` |
| Model and effort | [`Session.description`](../src/hub.ts), also in `session.json` | constructor, `turn` | `turn` |
| Plan's usage | [`Session.limits`](../src/hub.ts), the `limits` of the status line command with the newest `at`, in memory only | `turn` | `answer`, by `endLine` |
| Effort from the status line | [`Session.statusLineReports`](../src/hub.ts), set by the first request with `statusLine`, in memory only | `turn` | `turn` |
| The goal and its reminder | [`Session.data`](../src/hub.ts), the group's data with its `goal` and, in an active goal, the reminder; the data without the reminder also in the group's custom data | `saveGoal`, from `goalCommand`, `setGoal`, `editGoal`, `dropGoal`, `report`, `afterAnswer`, `resumeGoal`, `resendGoal`, `followReminder`, `sendReminder`, `dropReminder` | the same, `state`, `goalParts` |
| Turn records | [`Session.turns`](../src/hub.ts), the start time of each prompt hook that started no earlier than the latest answer's hook, except a mid-turn prompt that matched no pushed prompt, with its pushed prompt, or `null` for a terminal prompt or a command. The record of a mid-turn prompt is marked as added. A record with `null` is also added at a prompt's `takenAt` no earlier than the latest answer's hook. | `turn`. At an answer, the records that started before its hook are removed. | `turnQuote`, `turnStart`, `answered` |
| The latest step | [`Session.steppedAt`](../src/hub.ts), the start of the newest hook of a step of the main conversation | `turn` | `answered` |
| A rejected mode `host` | [`Session.hostDeclined`](../src/hub.ts), also in `session.json` | constructor, `declineHost` | `askMode`, `requestMode` |
| Approvals of tools | [`Control.toolApprovals`](../src/control.ts), by tool name: the approver's name and member ID and the time | `/approve N all`, `/revoke TOOL`, `endToolApprovals` when the session closes, another process registers it or its group is lost | `approvedTools`: `Session.sendTools`, `Session.permission`, `/list` |
| Approved tools sent | [`Session.sentTools`](../src/hub.ts), the list last written to the attachments, empty for a new writer | `sendTools`, `onLine` | `sendTools` |
| The requested mode | [`Session.requested`](../src/hub.ts) | `requestMode`, a rejected or expired `mode` card | `askMode` |
| Members of the Main group, its link | [`MainGroup.members`, `linkText`](../src/main-group.ts) | `refreshMembers`, `openLink` | owner checks, the statement of trust at a join, `/status`, `/title`, `/link` |
| The board of sessions | [`MainGroup.board`](../src/main-group.ts), the items of the summary and the session messages with the times of their post or last move, also in the group's custom data; `MainGroup.oldList`, the item of the old list; `MainGroup.shown` and `shownSummary`, the texts last posted or edited | constructor, `saveBoard`, `replace`; `postEntry`, `renderEntry`, `deleteEntry`, `renderSummary` | `showBoard` |
| Claude Code's record of a session | [`Session.record`](../src/hub.ts), the path from the last `POST /session`; `Session.claudeStatus`, the last `status` read, with its `statusUpdatedAt`; `Session.recordRead`, the read in progress | `Service.onSession`; `readRecord` | `readRecord`; `stateLine` |
| Renders of the list | [`Hub.listTimer`](../src/hub.ts), every 2 s; `Hub.listing`, the running render | `Hub.open`; `showSessions` | `Hub.stop` |

<a id="live-steps"></a>Live steps, [`LiveStep`, `Session.steps`](../src/hub.ts), by `tool_use_id`:
- the start time of the step's hook;
- its text;
- the promise of its line's ID, once its live line is queued;
- the wall-clock time of the send of the opening message the line would fill, or of the step's start;
- the unreferenced timer of its live line.

A session process keeps one connection promise, one attachment, the refusal of the service, and the retry delay with its timer in memory (the fields of [`ServiceLink`](../src/session.ts)). It also keeps the approved tools of each attachment, and answers the PreToolUse hook from those of the current one (`ServiceLink.approvedTools`).

Chat database custom data is in the core `_hub` unless noted:

| Item | Entity | Value | Written by | Read by |
|---|---|---|---|---|
| Main group marker | Main group | `{simplexMcpMain: true}` | [`createMainGroup`](../src/main-group.ts) | [`findMainGroup`](../src/main-group.ts), [`isHubGroup`](../src/tools.ts) |
| Board of sessions | Main group | `{simplexMcpMain: true, simplexMcpBoard: {summary?: {item, at}, sessions: [{session, item, at}]}}`, merged with the other keys; `simplexMcpList` of an earlier version removed | [`MainGroup.saveBoard`](../src/main-group.ts) | [`MainGroup` constructor, `boardOf`, `listOf`](../src/main-group.ts) |
| Session group | group of session N | `{simplexMcpSession: {session: N, pending?: [{connId, at}], mode?, goal?}}`, where `mode` is the approved mode and `goal` the group's goal of [`Goal`](#hub-goal), without its reminder (`storedData`) | [`createSessionGroup`](../src/hub.ts), [`setMode`](../src/hub.ts), [`savePending`](../src/hub.ts), [`claimPending`](../src/hub.ts), [`saveGoal`](../src/hub.ts) | [`storedGroup`](../src/hub.ts), [`Session` constructor](../src/hub.ts), [`sessionDataOf`, `goalOf`](../src/hub.ts), [`claimPending`](../src/hub.ts), [`isHubGroup`](../src/tools.ts) |
| Action counter | group of session N | `{simplexMcp: {control: true, nextAction}}`, merged with the other keys | [`saveCounter`, `saveData`](../src/control.ts) | [`Session` constructor](../src/hub.ts) |
| Chat owner | contact or group of a peer | `{...other keys, simplexMcpOwner: {session: ID}}` | [`claim`](../src/tools.ts), [`giveChat`](../src/tools.ts) | [`owns`](../src/tools.ts) |
| Standing approvals | contact or group of a peer | as in [3.2](#32-chat-database-custom-data) | `Control` of the owning session's group | the same |
| User contact | the hub's contact of `User` | `{simplexMcpUser: true}` | [`User.connect`](../src/user.ts) | [`userContact`](../src/user.ts) |
| Claude contact | in `_user`: the contact of `Claude` | `{simplexMcpClaude: true}` | [`User.onEvent`](../src/user.ts) | [`User.onEvent`](../src/user.ts) |
| Session of a group | in `_user`: a session group | `{simplexMcpSession: N}` | [`User.onEvent`](../src/user.ts) | [`User.post`](../src/user.ts) |

Files:

| Path | Contents | Written | Read |
|---|---|---|---|
| `ROOT/` | data root, mode 0700 | every client and the service ([`ServiceClient.forRoot`](../src/client.ts), [`runService`](../src/service.ts)) | |
| `ROOT/service.token` | the bearer token, 0600 | the first client or service ([`serviceToken`, `serverToken`](../src/files.ts)) | every client, the service, the display hook ([`postToService`](../src/service-request.ts)) |
| `ROOT/service.lock` | PID of the service, linked from `ROOT/service.lock.PID.HEX.tmp`. A stopped service's lock is claimed through `ROOT/service.lock.PID.claim`, which is removed after the takeover. | [`Service.start`](../src/service.ts), with [`createLock`, `createExclusive`, `takeOver`](../src/files.ts) | the next service |
| `ROOT/status-line.js` | `import(URL).then(module => module.runStatusLine())`, URL the file URL of the service's own `dist/status-line.js`, 0600, replaced whole through `status-line.js.tmp` | [`Service.start`](../src/service.ts) with [`writeStatusLine`](../src/files.ts), given `statusLine` by [`productionDeps`](../src/service.ts) | the person's `statusLine` setting, run by Claude Code |
| `ROOT/titles.json` | the `/title` requests held at a stop, each with its `at`, 0600 | [`Service.shutdown`](../src/service.ts) | the next [`Service.start`](../src/service.ts), which removes it |
| `ROOT/service.sock` | the socket | [`listen`](../src/socket.ts) | clients |
| `ROOT/service.log` | the service's stdout and stderr, emptied over 10 MB at a spawn and every hour | [`spawnService`](../src/client.ts), [`trimLog`](../src/files.ts) | people |
| `ROOT/_hub/`, `ROOT/_user/` | databases and `tmp/` of the profiles `Claude` and `User` | [`openCore`](../src/core.ts) | the cores |
| `ROOT/_sessions/ID/session.json` | `{number, name, project, created, group?, aliases?, model?, effort?, hostDeclined?, claudeProcess?: {pid, started?}}`, 0600, replaced whole through `session.json.tmp` | [`Service.openAgent`, `onSession`, `rename`, `alias`](../src/service.ts), [`Hub.session`, `Session.declineHost`, `store`](../src/hub.ts) | `Service` constructor, `resolve`, `entry`, `Hub.session`, `alias`, `store` |
| `ROOT/_sessions/ID/files/` | downloads of the session's chats as in [3.3](#33-files). The files of the prompts from the group are in `group/`. `sent/` is deleted when the session opens. | the core ([`Session.receive`, `Hub.session`](../src/hub.ts)) | tools, Claude |
| `ROOT/_records/ID.json` | `{status}`, `waiting` while a permission or a question is open, else `busy` or `idle`, of a session of opencode, ID the service's session ID, 0600, replaced whole through `ID.json.tmp` at each change, only by the process that is attached | the [`Session`](../src/opencode.ts) of the plugin in opencode | `Session.readRecord` of the hub, as Claude Code's record |
| `CLAUDE_CONFIG_DIR/sessions/PID.json`, or `~/.claude/sessions/PID.json` | Claude Code's record of its process PID, with `status` `busy`, `waiting`, `idle` or `shell`, written in place at each change of its state | Claude Code | [`Session.readRecord`](../src/hub.ts), every 2 s while its session is attached |

### 8.4 Process lifecycle

#### Session start

1. The SessionStart hook checks Node.js 22, reads the options, starts the service when it is not running, and sends `POST /title` with the session ID, `CLAUDE_PID`, its start time `at`, title, project folder, model and options ([`sessionStart`](../src/hook.ts)). In a run that is not interactive, the hook returns `{}`. When the run is not interactive only because `CLAUDE_CODE_SESSION_ATTENDED` is `0`, the hook first sends `POST /title` with `unattended`. Then the service refuses `/session` from that `CLAUDE_PID` with 403 for 10 s ([flow 30](flows.md#30-a-run-that-is-not-interactive)).
2. `/title` resolves the ID to a session as in [API 4.6](api.md#46-socket-protocol). So `/clear`, `/resume` and `--continue` keep the session of the running Claude Code process. The service gives an alias only to an ID without `session.json`. For a new ID from a process without a known session, `/title` replies first, and then waits up to 10 s for the server of that process to register. `/title` then opens the session from `session.json`, or with a new number and the name from the title or the folder. `Hub.session` finds the group of `session.json` or creates one. It adds `User`, invites the Main group's owners and loads the group's `Control` ([`Service.onTitle`, `markUnattended`, `refuseUnattended`, `applyTitle`, `openAgent`](../src/service.ts), [`Hub.session`](../src/hub.ts)).
3. At a new title, the service renames the group and `session.json`. The model, when Claude Code passes it, is written to the group's short description with the hook's `at`, so a model of a hook that started later stays ([`Service.applyTitle`](../src/service.ts)). The SessionStart hook after a compaction sends no model ([flow 35](flows.md#35-a-summary-of-the-sessions-context)). The Stop hook of each turn sends the model of its answer from the transcript. So the model is shown in the short description from the first answer, even when the SessionStart hook has none ([`turn`, `answerRecord`](../src/hook.ts)).
4. The hook prints the link message while no owner is in the Main group, and `{}` otherwise.
5. The session process connects in the background. `/session` resolves its ID, and waits up to 10 s for the title of its process when the ID is new. It then registers the options and the parent process, and requests the mode ([`Service.onSession`](../src/service.ts)). `/attach` sets the session's line writer ([`Service.onAttach`](../src/service.ts)). When `/attach` ends or the connection fails, the session process connects again, except after a `ProtocolError` or a 403 of `/session` ([`ServiceLink.start`, `close`, `reconnect`](../src/session.ts)).

#### Service spawn and version check

```
ServiceClient.ensureService(VERSION):                 client.ts
  GET /status
    not running: none
    host other than the caller's: ProtocolError "The SimpleX service of ROOT belongs to HOST. Set another SIMPLEX_MCP_HOME for APP."
    version below VERSION: POST /stop; none
  none: spawn "node dist/cli.js service", wait for its ready line
    ready, running: GET /status
    error: TEXT: ExitError TEXT
    exit without a line: ExitError "The SimpleX service exited; see ROOT/service.log"
    5 minutes: ExitError "The SimpleX service did not start in 5 minutes."
  protocol other than 1: ProtocolError "Restart APP to update the SimpleX plugin.", APP Claude Code or opencode
```

#### Service start

1. `ROOT` is created, and the lock is taken. When another running process holds the lock, the service checks the lock for up to 15 s ([`runService`, `lockHolder`, `Service.start`](../src/service.ts)):
   - After the lock is released, the start runs again.
   - If the socket answers, the ready line is `running`.
   - Otherwise the ready line is `error: Another service uses ROOT (PID N). If no service runs, remove ROOT/service.lock.`, and the process exits with code 1.
2. The stored sessions are read with their aliases, and the next number is set (the constructor of [`Service`](../src/service.ts)).
3. The service listens on the socket before the hub opens, and requests wait for the hub ([`Service.start`, `withHub`](../src/service.ts)).
4. The service reads the options in `openHub` ([`Service.openHub`](../src/service.ts)). `Hub.open` then opens the core `_hub` with profile `Claude`, and finds the Main group by its marker or creates it. It runs `MainGroup.load` and `start`, with a link while no owner is in the Main group. The core `_user` opens, and connects to `Claude` at the first start. A `Session` opens for each stored session, prompts are held for 30 s, and events are dispatched ([`Hub.open`](../src/hub.ts)).
5. When the hub fails to open, the listener closes and the lock is released. The service answers the requests that waited with status 500 ([`Service.start`](../src/service.ts)).
6. The stop timer and the hourly log trim start. The titles held at the last stop are read from `ROOT/titles.json` and taken as new `/title` requests. The service logs `SimpleX MCP service VERSION, data folder ROOT` and writes the ready line `ready` ([`Service.start`, `runService`](../src/service.ts)).

#### Event dispatch

After a stop, `Hub.onEvent` ignores events ([`Hub.onEvent`](../src/hub.ts)). Otherwise it runs `expireDue` of every session first, and then dispatches the event:

| Event | Condition | Handler |
|---|---|---|
| `newChatItems` | item of the Main group | [`MainGroup.onMessage`](../src/main-group.ts) |
| `newChatItems` | item of a session group | [`Session.onMessage`](../src/hub.ts) |
| `chatItemReaction` | reaction in a session group | [`Session.onReaction`](../src/hub.ts) |
| `rcvFileComplete`, `rcvFileError` | | [`Session.fileDone`](../src/hub.ts) of every session |
| `contactConnected`, `userJoinedGroup` | a connection ID | [`Session.claimPending`](../src/hub.ts) of every session |
| any event | | [`AgentTools.onEvent`](../src/tools.ts) of every session |
| `sndFileError` | a chat of the session, or its group | [`Control.fileNotSent`](../src/control.ts) |
| membership events | of the Main group | [`MainGroup.onEvent`](../src/main-group.ts), queued in the Main group and not awaited by the event loop. It posts the statement of trust at a join ([flow 28](flows.md#28-a-member-joins-the-main-group-and-a-sessions-group-and-a-person-is-added-to-it)). |
| membership events | of a session group | [`Control.onEvent`](../src/control.ts), then [`Session.announceRights`](../src/hub.ts) and [`Session.askMode`](../src/hub.ts), queued |

#### Attach, idle close and idle stop

- The service cancels the session's idle timer at each attachment. When the last attachment ends, the service records the time, clears the line writer, ends the pending permissions, the steps, the opening messages and the texts, and starts the timer ([`Service.onAttach`](../src/service.ts)).
- After 10 minutes, the idle timer closes the entry when no call of the session runs and none of its actions is in memory. Otherwise the timer starts again ([`Service.scheduleIdle`](../src/service.ts)). The hub keeps the `Session` of a closed session, so Claude still answers `/list` and `/revoke` in its group ([`Hub.session`](../src/hub.ts)).
- When no entry remains, the stop timer stops the service after 10 minutes. The timer is cleared when a new entry opens ([`Service.scheduleStop`, `entry`](../src/service.ts)).

#### Stop

On `SIGINT`, `SIGTERM`, `POST /stop` or the stop timer ([`Service.shutdown`](../src/service.ts)):

1. Timers are cleared, the held titles are saved in `ROOT/titles.json`, the listener closes, and open streams are destroyed.
2. `Hub.stop` stops the actions of every session, and edits their cards to `Cancelled: the server stopped.` It awaits the queued group events, and Claude renders the board once more, with every session stopped. When cards were cancelled, they and that edit get 10 s to be sent. Then it ends the steps, the opening messages and the texts, and awaits their updates. Then the download checks stop, and the cores `_user` and `_hub` close ([`Hub.stop`](../src/hub.ts)).
3. The service logs `Cancelled K action(s).`, releases the lock and logs `Stopped.` The process exits after the `/stop` reply is sent, or after its client disconnects before the reply is written.

### 8.5 Approval model

| Rule | Code |
|---|---|
| Rights in a session group are set by the member's role there, however the member joined. An approver is an active member other than Claude and `User`, with the role `admin` or `owner`. Approvals and tool-use decisions are accepted only from approvers. | [`Session.approves`, `isUser`](../src/hub.ts), [`sessionApproverRoles`, `Control.approvers`, `isHuman`, `isApprover`](../src/control.ts) |
| Prompts are accepted from every member except `User`, and the group's `/` commands only from approvers. The other members get one reply to each one-line `/` text. Reactions with the apps' eight emoji are prompts of the members whose role sends, other than `User`, and never commands or approvals. | [`Session.onMessage`, `onReaction`, `prompt`, `refusesCommand`, `approves`](../src/hub.ts) |
| With `/join N`, a member of the Main group is invited as `admin`, and an owner of the Main group as `owner`. Owners invited at a session start or at an owner's join get the role `owner`. | [`Hub.join`, `session`, `inviteOwner`](../src/hub.ts) |
| With `/observer #G ID`, the sender sets the role `observer` of a current member. The sender's role must be admin or owner, and not below the member's role, as SimpleX requires. For a member with status `pending_approval` or `pending_review`, Claude replies `NAME's role can't be changed.` For a member who is neither current nor pending, such as an invited member who has not joined, the reply is `No member ID in this group.` An observer neither prompts nor approves. From the reply on, the standing approvals that the observer gave are not used while that member is not an admin or owner. | [`Control.setObserver`, `roleRank`, `Control.standingApprover`](../src/control.ts), [`memberCurrentOrPending`](../src/tools.ts) |
| A new action of a session is refused while its group has no approver | [`Control.refusal`](../src/control.ts) |
| `/login` is accepted only from owners of the session group, other than `User`, and its code only from the owner who sent it, in that group | [`Session.pass`, `signInCommand`](../src/hub.ts) |
| Changes of membership or role in the Main group, and its replacement by a reset of the owners, leave the session groups as they are | [`MainGroup.handleEvent`, `replace`](../src/main-group.ts) |
| Everyone in the Main group is trusted with all sessions. This is stated in the group's short description and welcome message, set when the group is created, and in Claude's post at each join. In a session group, Claude posts the member's rights at each join and each role change, with the `/observer` command only for a role that can send, other than owner. The observer's rights are stated in Claude's reply to `/observer`. | [`welcome`, `joinRights`, `shortDescr`, `createMainGroup`, `MainGroup.handleEvent`](../src/main-group.ts), [`Session.announceRights`](../src/hub.ts), [`Control.setObserver`, `rightsText`](../src/control.ts) |
| A file of `reply` is sent at once, in both modes. It can be refused by the group's preference for files and media, which owners set and the core enforces. A post of Claude or `User` in a session group, when refused by a group preference, is replaced by Claude's post with the preference's name, and is never dropped without one ([`refusedFeature`, `featureOff`](../src/tools.ts)). Claude updates a group's profile from its current profile in the chat database, and changes only its own fields, so the owners' preferences are kept. | [`AgentTools.reply`, `sendFile`](../src/tools.ts), the `replyChat` of the [`Session`](../src/hub.ts) constructor, [`Control.load`, `rename`, `describe`, `updateProfile`, `updateGroupProfile`, `changeGroupProfile`](../src/control.ts), [`MainGroup.load`](../src/main-group.ts) |
| The first human who joins the Main group while it has no owner becomes an owner, and the link is deleted | [`MainGroup.handleEvent`, `ownerJoined`](../src/main-group.ts) |
| A session runs in mode `host` after an approver approves its `mode` card. The card is posted once an approver is in the group. After a rejection, the card is posted again only after `requests`. `requests` applies at once, and the hub ends a pending `mode` card. The mode is kept in the session group's custom data. | [`Session.requestMode`, `askMode`, `declineHost`, `Hub.onEvent`](../src/hub.ts), [`AgentTools.perform`](../src/tools.ts) |
| At a reset of the owners from the computer that runs Claude Code, the service replaces the Main group at once, even while owners exist. No owner's approval is needed for `reset-owners` and `POST /reset-owners`. | [`Hub.resetOwners`](../src/hub.ts), [`resetOwners`](../src/owner.ts), [`MainGroup.replace`](../src/main-group.ts) |
| A chat without an owner, other than the Main group and the session groups, is given to the session that connects it. The owner is set at one of four points: the perform, the connection event of its action, the completion of a pending connection that the session recorded, or a `connect` to the chat as a known chat. The tools of other sessions don't show the chat. With `/give CHAT N`, an approver moves the chat to session N. | [`AgentTools.owns`, `claim`, `ownChat`, `performConnect`, `markConnected`](../src/tools.ts), [`Session.claimPending`, `Hub.onEvent`](../src/hub.ts), [`Control.give`](../src/control.ts) |

Tool-use state machine, one action of tool `permission` per request:

| Event | From | To | Code |
|---|---|---|---|
| `permission_request` | | `pending`, card posted | [`Session.permission`](../src/hub.ts) |
| `/approve N` | `pending` | `performing`, `allow` pushed, then `done` | [`Session.permission`](../src/hub.ts), [`AgentTools.perform`](../src/tools.ts) |
| `/approve N all` | `pending` | as `/approve N`, after the tool is approved for the session and the approved tools are pushed | [`Control.approveTool`](../src/control.ts) |
| `/reject N` | `pending` | `rejected`, `deny` pushed | [`Session.permission`](../src/hub.ts) |
| an answer, or a prompt that is not mid-turn, of a hook that started after the card's creation; end of the last attachment | `pending` | `expired`, card edited to `Ended.` | [`Session.turn`, `endPermissions`](../src/hub.ts), [`Service.onAttach`](../src/service.ts), [`Actions.end`](../src/actions.ts) |
| expiry | `pending` | `expired`, card edited to `Expired.` | [`Actions.expire`](../src/actions.ts) |
| `done`, `rejected` or `expired` | | removed from the session's actions | [`Session.permission`](../src/hub.ts) |

```mermaid
stateDiagram-v2
  [*] --> pending: permission_request
  pending --> performing: /approve N, allow pushed
  pending --> performing: /approve N all, tools pushed, then allow pushed
  performing --> done
  pending --> rejected: /reject N, deny pushed
  pending --> expired: later answer or prompt that is not mid-turn, last detach, card Ended.
  pending --> expired: expiry, card Expired.
  done --> [*]: removed
  rejected --> [*]: removed
  expired --> [*]: removed
```

Approval of a tool for the rest of a session, kept in `Control` by tool name. The session server answers the PreToolUse hook with `allow` for an approved tool, and Claude Code then runs the tool without a prompt, unless a deny or ask rule, a safety check such as a write to a protected path, plan mode or the auto mode classifier requires its permission flow. A prompt of that flow is relayed as a card, with the line that the tool is approved and Claude Code still asks.

| Event | From | To | Code |
|---|---|---|---|
| `/approve N all` of a pending `permission` card | | approved by the sender | [`Control.approveTool`](../src/control.ts) |
| the approver is no longer an admin or owner, after a membership event or `/observer` | approved | inactive: not among the approved tools | [`Control.approvedTools`](../src/control.ts), [`Hub.onEvent`](../src/hub.ts) |
| the approver is an admin or owner again | inactive | approved | the same |
| `/approve N all` by another approver | inactive | approved by that approver | [`Control.approveTool`](../src/control.ts) |
| `/revoke TOOL`; the session closes; `/session` from another process, by its ID or start time, or with an unknown start time | approved, inactive | removed | [`Control.revokeTool`, `endToolApprovals`](../src/control.ts), [`Service.onSession`, `scheduleIdle`, `processStart`](../src/service.ts) |
| the session's group is lost: deleted, Claude removed, or Claude no longer its owner, at an event or at a load | approved, inactive | removed, and `{tools: []}` sent | [`Control.onEvent`, `load`, `lose`](../src/control.ts) |
| the session's process attaches again, as after a failed call | approved, inactive | unchanged | [`Service.onAttach`](../src/service.ts) |
| an attachment of a process other than the one of the last `/session` | approved, inactive | `{tools: []}` sent to that attachment in place of each `{tools}` line | [`Service.onAttach`](../src/service.ts) |

```mermaid
stateDiagram-v2
  [*] --> approved: /approve N all
  approved --> inactive: its approver is no longer an admin or owner
  inactive --> approved: its approver is an admin or owner again
  inactive --> approved: /approve N all by another approver, who is recorded
  approved --> [*]: /revoke TOOL, the session closes, another process registers it, or the group is lost
  inactive --> [*]: /revoke TOOL, the session closes, another process registers it, or the group is lost
```

### 8.6 Channel and mirroring

| Direction | Message | Code |
|---|---|---|
| service to session | `{prompt: {text, from, item, file?, replyTo?: {item?, from?}}}`, `{permission: {requestId, behavior}}` on `/attach` | [`AttachLine`](../src/protocol.ts) |
| session to Claude Code | `notifications/claude/channel` `{content, meta: {from, item, file?, reply_to?, reply_to_from?}}`; `notifications/claude/channel/permission` `{request_id, behavior}` | [`channelNotification`](../src/session.ts) |
| Claude Code to session | `notifications/claude/channel/permission_request` `{request_id, tool_name, description, input_preview}` | the notification handler of [`startSession`](../src/session.ts) |
| session to service | `POST /permission` | [`ServiceLink.permission`](../src/session.ts) |
| session to service | `POST /turn` with `limits` of `session_measure` | [`ServiceLink.measure`](../src/session.ts) |
| hooks to service | `POST /turn` `{id, pid?, at?, prompt?, typed?, note?, midTurn?, takenAt?, answer?, model?, switched?, effort?, step?, text?, usage?, toolUses?, compacted?, monitor?}`. `toolUses` is the count of the tool uses of Stop's turn, and `compacted` is sent by PostCompact of the main conversation before its note. `monitor` is `{start}` of the lead's PostToolUse of `Monitor` with `ws`, or `{running}` of the lead's Stop, the monitors among Claude Code's background tasks. `step` is `{id, text, end?}`, the line of a tool use from PreToolUse, PostToolUse or PostToolUseFailure. `text` is `{message, index, final, delta}`, a batch of Claude's text from MessageDisplay, sent by `dist/display.js` ([`display`](../src/display.ts)). `pid` is `CLAUDE_PID`, and `at` is the hook's `performance.timeOrigin`. `prompt` and `answer`, the last answer, are cut to 250,000 characters. `typed` of UserPromptSubmit is true when a person typed the prompt. `note` is the line about one of Claude Code's own prompts, or of PostCompact about a summary of the session's context. `midTurn` is true for a prompt that Claude Code added to a running turn. `takenAt` is the time Claude Code took a prompt typed during a turn as a turn of its own. `model` is the new model of PostModelSwitch, with `switched: true`, or the model of Stop's answer in the transcript. `effort` is the effort level. `usage` is the usage text of Stop's turn in the transcript. The status line command sends `{id, pid?, at, effort?, limits?, statusLine: true}`, `limits` `{fiveHour?, week?}` of the plan, each `{percent, resetsAt}`. | [`turn`, `eventFields`, `answerRecord`, `promptKind`, `stepOf`, `monitorStart`, `runningMonitors`, `compactionNote`, `cut`](../src/hook.ts), [`statusLine`](../src/status-line.ts) |

```
on a message m in N:               one-line "/" text from a member who is neither an admin, an owner nor User:
                                   delivery = delivery then reply "Only admins and owners of this group can send / commands."
                                   one-line "/" text: a command, not a prompt
                                   else: delivery = delivery then prompt(m), in arrival order
on a reaction r in N:              removed, from an observer, a relay or User, or to an item that is not a message: nothing
                                   r not an emoji of 👍 👎 😀 😂 😢 ❤ 🚀 ✅:
                                         (member, item) in refusedReactions, or the item is a sent "This reaction is not supported.": nothing
                                         else: refusedReactions += (member, item)
                                               delivery = delivery then reply "This reaction is not supported.", quoting the reacted item
                                   else: delivery = delivery then prompt(m), m = r.emoji, r's member, the reacted item,
                                         replyTo of the reacted item, without a file
prompt(m):                         from User: nothing
                                   else: deliver(m)
deliver(m):                        no attachment: wait for one until 30 s after the hub opened
                                   attached: receive m's file, if given, within 10 minutes, or reply that it was not received
                                   no attachment now: reply "Session N is not running."
                                   else: text = quote line of m's replyTo, a line break and m.text, for a reply or a reaction; m.text otherwise
                                         pushed += (text, m.item, now), at most 20; push {prompt: {text, ..., replyTo: {item, from}}}
on /turn at time at, before any await:
  prompt p not midTurn, or answer a:   end pending permissions created before at
                                   endSteps(at): each live step with at below at leaves steps, enters finished,
                                   and its line is updated, or posted without one, with its text, live off
  prompt p not midTurn:            each opening without until, started at or before at: until = at
  answer a:                        started = the at of the newest turn record not added, at or before at
  prompt p not midTurn, or answer a:   queued after the live posts: claim(a, at, started) for an answer,
                                   then each live text with at below at: endText(text, its part)
  answer a, also empty:            earlier = turns with at below at; quoted = the item of the newest earlier,
                                   or the oldest pushed not quoted with at >= answeredAt, marked quoted, when earlier
                                   is empty; earlier leave turns
                                   answeredAt = max(answeredAt, at)
  prompt p:                        matched = for each of this plugin's channel tags of p, the oldest pushed entry with its item and text
                                   not matched by an earlier tag; and the entries equal to p and pushed in the last 60 s
                                   at not below answeredAt, and not midTurn or matched not empty:
                                   turns += (at, the oldest matched or null), marked added when midTurn
                                   takenAt not below answeredAt: turns += (takenAt, null)
                                   matched leave pushed
  answer a with model m:           m equal to the shown model without a final [1m]: m = the shown model
  statusLine:                      statusLineReports = true
  effort without statusLine:       skipped when statusLineReports
  model or effort:                 skipped when at is older than modelAt or effortAt, the at of the value taken last
                                   else: modelAt or effortAt = at; a changed value: description, session.json
  switch lines:                    "Model changed to " m, for switched and m not the shown model
                                   "Effort changed to " e, for a known shown level that is not e
  limits:                          kept when at is not older than that of the limits kept
then, first:                       the switch lines in small print, with priority -1, in one send
on /turn text {message, index, final, delta}:
                                   first, showStep of each step without a line whose at is below at
                                   queued after the live posts, with answeredAt as it was at the request's arrival:
                                   message ended: dropped
                                   message new and at below answeredAt: dropped, message ended
                                   message new: endComplete
                                   batches[index] = delta; final: last = index; part += the next batches in index order
                                   every batch up to last appended: completeText; else showText
completeText:                      showText; text ended: nothing more; no message: endText(text, part)
                                   else timer cleared; the message updated with part, live; text marked complete;
                                   timer: endText(text, part) 10 s later
endComplete:                       every complete text: endText(text, part)
showText:                          part cut by textParts: the parts before the last finalized, the last part in a new message
                                   unless the text was refused
                                   part not blank, no message: liveAt = sentAt of the opening it fills, or now;
                                   startLine(part, at), live; no ID: dropText
                                   else part not the text sent last, no timer: update, live, 3 s after the last send,
                                   skipped when the text ended before it
endText(text, value, line):        dropText; parts = withLine(parts(value), line)
                                   the message finalized with the first part,
                                   or, without a message, startLine(the first part, at), not live
                                   the other parts posted with priority -1 after a shown first part,
                                   the last with priority 1 when line is given
                                   the text has a message and is not refused: recent += text, at most 20
dropText:                          timer cleared; text leaves texts; ended += message, at most 100
a text's update refused for NAME:  refuseText; "Claude's text was not posted: " and the preference's text; the message finalized
                                   with the text sent last
a text's send refused for NAME:    refuseText, after the refusal of startLine
refuseText:                        dropText; recent += text unless refused before, at most 20; text marked refused
on /turn step {id, text, end}:     id finished: id leaves finished, nothing posted
                                   no end: endComplete, queued after the live posts; steps += the step by id:
                                     at and text
                                     sentAt of the opening it would fill, or now
                                     a timer: showStep 10 s later
                                   end, id in steps: id leaves steps; the line updated with text, live off;
                                   no line yet: startLine(text, at), not live, queued
                                   end, else: id enters finished; Claude posts text with priority -1
                                   finished keeps the last 100 IDs; a refused send: the refusal post, no line
showStep:                          timer cleared; startLine(text, at), live, queued; its promise kept as the line's
startLine(text, at, live):         opening = the last kept opening with start at or before at and at before until
                                   opening with an item: the item updated with text
                                   refused for NAME: the item updated with the refusal's text, live off;
                                   that update failed: the item finalized with "⏹️ Stopped", the failure logged
                                   another failure: the error logged, the item finalized with "⏹️ Stopped",
                                   and as without an opening
                                   no opening: Claude posts text with priority -1, live when asked
on /turn note:                     Claude posts note, without a quote, with priority -1; refused for NAME: Claude posts
                                   "Claude's note was not posted: " and the preference's text
on /turn prompt p:                 typed not false, nothing matched, p not blank, not only this plugin's channel tags,
                                   not a one-line "/" command:
                                   User posts parts(p) in the group marked N
                                   not midTurn, User posts or matched not empty, at not below answeredAt, before User's post:
                                   openings += (at, sentAt = now, an empty live line with priority -1, sent after User's post,
                                   quoting the oldest matched when it fits)
on /turn answer a, blank:          the opening of at finalized with the end line
on /turn answer a, not blank:      claim found a text: nothing more of a
                                   else: withLine(parts(a), end line), priority -1, the last priority 1,
                                   the first filling the opening of at, live off,
                                   or posted quoting quoted when the quote fits with the first character of a
                                   the opening's update refused for NAME: "Claude's answer was not posted: ", the
                                   preference's text and the end line fill the opening, or "⏹️ Stopped" when that update fails
                                   a post refused for NAME: that text and the end line posted with priority 1
                                   the opening's update failed otherwise: the opening finalized with "⏹️ Stopped",
                                   the parts posted as without an opening
end line:                          "Done in " usage, or "Done in " duration(at - started) without usage, or "Done"
                                   without both; then " · week: N% D.Dd" of the kept limits not reset; in small print
then, at an answer:                each opening with until, or its start without until, at or before at: finalized with "⏹️ Stopped"
claim(a, before, started):         newest text, live or recent, with started below at below before
                                   its finished parts and part, trimmed, start trimmed a:
                                   the text found; refused: nothing more
                                   else withLine(parts(the rest of a after the finished parts), end line) ends the live text,
                                   or updates the recent text's message, the last new part with priority 1
on the last detach, at Hub.stop:   endSteps(); every opening finalized with "⏹️ Stopped"; queued: every live text ended with its part
expireLive, every minute while a step, an opening or a text is live, and before each step:
                                   before = now - 23 hours, by the wall clock
                                   steps with sentAt at or before before: line finalized with its text,
                                   or posted with it without a line
                                   openings with sentAt at or before before: finalized with "⏹️ Stopped"
                                   queued: texts with liveAt at or before before: endText(text, its part)
then, also after a failed post, a changed value: short description "MODEL · effort LEVEL"
post with a quote:                 the core refuses it with invalidQuote, chatItemNotFound or largeMsg: the post again without the quote
```

```mermaid
sequenceDiagram
  participant S as Stop hook of turn N
  participant U as UserPromptSubmit hook of turn N+1
  participant D as service
  Note over S,U: S starts before U#59; at = performance.timeOrigin of each
  U->>D: /turn {at: 3, prompt}: turns += (3, prompt N+1)
  S->>D: /turn {at: 2, answer}: quotes the newest turn record before 2, prompt N
  Note over D: a later answer with at 4 quotes prompt N+1
```

A text of Claude, by its `message_id`:

```mermaid
stateDiagram-v2
  [*] --> waiting: first batch, its hook not before the latest answer's
  waiting --> live: a part that is not blank, posted or filling an opening message
  live --> live: later batches, an update at most every 3 s
  live --> live: the part outgrows a message, the part that fits finalized
  live --> complete: final batch, the whole part shown live
  complete --> ended: claim at Stop, finalized with the rest of the answer and the end line
  complete --> ended: 10 s later, the next step or the first batch of the next text, finalized with its part
  complete --> ended: a prompt that starts a turn, the last detach or the stop, finalized with its part
  live --> ended: claim at Stop, finalized with the rest of the answer and the end line
  live --> ended: a prompt that starts a turn, the last detach or the stop, finalized with its part
  live --> ended: 23 hours after its message's send by the wall clock, finalized with its part
  live --> refused: an update or a part's post refused for a preference, finalized with the text sent last
  waiting --> refused: its first post refused for a preference, the refusal filling an opening message
  waiting --> ended: final batch, or the end of the texts
  refused --> [*]: later batches dropped, found by the claim at Stop without a post
  ended --> [*]: later batches dropped
```

An opening message:

```mermaid
stateDiagram-v2
  [*] --> open: a prompt that starts a turn, kept before User's post, sent after it
  open --> bounded: the next prompt that starts a turn, its hook start as the end
  open --> filled: the first text, step or answer of a hook that started no earlier than the prompt's
  bounded --> filled: such a post of a hook that started before the end
  open --> filled: such a post refused for a preference, the refusal's text
  open --> filled: a blank answer, the end line
  open --> dropped: its update failed for another reason, ⏹️ Stopped, the post sent as a new message
  open --> stopped: an answer, the last detach or the stop, ⏹️ Stopped
  open --> stopped: 23 hours after its send by the wall clock, ⏹️ Stopped
  bounded --> stopped: an answer of a hook not before the end, the last detach or the stop, ⏹️ Stopped
  dropped --> [*]
  filled --> [*]
  stopped --> [*]
```

Sources: [`Session.onMessage`, `turn`, `endPermissions`, `prompt`, `deliver`, `receive`, `newer`, `turnQuote`, `answer`, `postRefusal`, `post`, `pushedIn`, `text`, `step`, `openTurn`, `endTexts`, `textParts`](../src/hub.ts).

### 8.7 Security boundaries

| Rule | Code |
|---|---|
| The socket is in ROOT, mode 0700. For a path over 103 bytes, the socket is `TMP/simplex-mcp-HASH.sock`, and on Windows it is a named pipe. The service accepts a request only with the token, compared with `timingSafeEqual`. | [`listen`](../src/socket.ts), [`socketPath`](../src/files.ts) |
| The Main group link is shown only in the hook's `systemMessage`, and on a terminal with `link`. In tool results, refusals and other output, the command is named instead. Of the socket's routes, only `/title`, `/link` and `/reset-owners` return a Main group link. `/reset-owners` returns the link of the new group. | [`sessionStart`](../src/hook.ts), [`linkCommand`, `resetCommand`, `linkText`](../src/owner.ts), [`noSessionApprover`](../src/control.ts), [`Service.routes`, `onSession`, `status`](../src/service.ts), [`Hub.resetOwners`](../src/hub.ts) |
| `reset-owners` shows the new link only on a terminal | [`resetOwnersText`, `resetOwners`](../src/owner.ts) |
| The plugin runs its own `dist/cli.js`. Node.js loads its modules, bundled in the package, from the plugin's folder, so they can't be replaced by the `node_modules` of a project. | [`mcpServers.simplex.args`](../.mcp.json), [`hooks`](../hooks/hooks.json), [`bundleDependencies`](../package.json) |
| The service gets only the environment variables of `serviceVariables` | [`serviceVariables`, `spawnService`](../src/client.ts) |
| The plugin in opencode sets `SIMPLEX_MCP_HOST` only in the environment of the service, so that a Claude Code started from opencode uses its own service. It names the command of the Main group link in a toast and gets no link. A member's text can't close the channel tag, and the tag's attributes are escaped. A permission is answered at once only for a tool approved for the session by an approver, as the service reports it to the attachment. A card ends with the tool call or the turn it belongs to, and its request is rejected in opencode. Mode `host` is refused. | [`opencodePlugin`, `channelTag`, `Plugin.onPermission`](../src/opencode.ts) |
| In opencode, a path argument that is a link is used only for a place that the rules allow, a command runs after a request or when the rules allow it, and a reference in the prompt of a subagent is kept only when the rules allow it. These checks cover the calls that they name and are no isolation. | [`CallGuard`](../src/call-guard.ts) |
| `send` and `reply` refuse the files of ROOT, and of the data folders of both hosts in the home folder, except `files/` of the session's own folder | [`AgentTools.isRefused`](../src/tools.ts), the `agent` of the [`Session`](../src/hub.ts) constructor |
| `User`'s messages and reactions are neither prompts nor commands. `Session.prompt` and `Control.onMessage` drop the messages, and `Session.onReaction` the reactions, of the member of the hub's contact marked `simplexMcpUser`, which is read at the hub's start. `User` joins only the groups to which it is invited by its `Claude` contact. | [`Session.prompt`, `onReaction`, `isUser`, `Hub.open`](../src/hub.ts), [`Control.onMessage`](../src/control.ts), [`User.onEvent`, `userContact`](../src/user.ts) |
| The hub's own groups, marked `simplexMcpMain` and `simplexMcpSession`, are left out of the tools of every session, even with an owner key, and `connect` sets no owner of them. The `User` contact has no owner key, so it is left out too | [`AgentTools.owns`, `agentChats`, `ownChat`, `claim`, `isHubGroup`](../src/tools.ts) |
| The approved mode is kept in the chat database, not in a file of ROOT | [`Session`](../src/hub.ts) constructor, [`Session.setMode`](../src/hub.ts), [`SessionFile`](../src/files.ts) |
| The plugin writes the code of a sign-in only to the stdin of `claude auth login`, never to a file, a log or a prompt, and moderates its message at once. Session groups keep full deletion off, so the message is marked deleted: its text stays in the chat databases of the service and of the members, and it is passed to Claude in the quote line of a member's reply to it, or of a reaction to it sent before the moderation arrives. The code is useless without the verifier that only that process holds, and Claude Code exchanges it at once, so it is spent. Claude Code writes the tokens; the plugin reads only the account's email | [`Session.pass`, `enterCode`](../src/hub.ts), [`SignIn`](../src/claude-code.ts) |
| These rules hold against Claude's tools, but not against a shell running as the same user. Such a shell can read ROOT, with the token and the chat databases, and send requests to the service. | |

### 8.8 Limits

| Limit | Value | Code |
|---|---|---|
| socket request body | 1 MiB | [`maxBody`](../src/socket.ts) |
| idle close of a session, idle stop of the service | 10 min each | [`idleClose`, `idleStop`](../src/service.ts) |
| service start wait | 5 min | [`serviceStartTimeout`](../src/client.ts) |
| `User` connection at the first start | 60 s | [`connectTimeout`](../src/user.ts) |
| echo of a raw prompt | 60 s | [`promptEcho`](../src/hub.ts) |
| pushed prompts of a session | 20 | [`maxPushed`](../src/hub.ts) |
| file of a prompt | 10 min | [`fileWait`](../src/hub.ts) |
| prompts held for an attachment after the hub opens | 30 s | [`attachWait`](../src/hub.ts) |
| record of a pending connection | 1 day | [`pendingDays`](../src/hub.ts) |
| wait of a session server for the title of its process, the time a detached session server's process is kept, and the mark of an unattended run's process, removed at a later mark | 10 s | [`processWait`, `Service.markUnattended`](../src/service.ts) |
| attempts of a turn the service refuses with status 409 | 15, 1 s apart | [`unknownSessionStatus`](../src/protocol.ts), [`turnAttempts`, `turnRetryMs`](../src/hook.ts) |
| reads of the transcript for the model of Stop's answer and the origin of a prompt | 20 for the answer and 600 for the prompt, 100 ms apart, each of the last 1 MiB and twice the bytes of the answer or the prompt | [`answerReads`, `promptReads`, `transcriptReadMs`, `transcriptTailBytes`, `findInTranscript`, `readTail`](../src/hook.ts) |
| reads of the transcript for the boundary of a compaction, and the boundary's time | 120, 1 s apart, each of the last 4 MiB; a boundary created from 60 s before the hook's start to 5 s after it | [`compactionReads`, `compactionReadFactor`, `compactionAge`, `compactionSkew`, `compactionTailBytes`](../src/hook.ts) |
| length of a note of Claude Code's own prompt | 200 characters, the last one `…` when cut | [`maxNote`, `shortened`](../src/messages.ts) |
| attachment retries of a session server | 1 s, doubled up to 30 s | [`firstRetry`, `lastRetry`](../src/session.ts) |
| part of an answer or a terminal prompt | one message by `fitsMessage`: 15602 bytes with the 600-byte envelope; 14962 bytes of text without a quote | [`textParts`](../src/hub.ts), [`maxMessageLength`, `messageEnvelope`, `fitsMessage`](../src/tools.ts) |
| cancelled cards wait at stop | 10 s | [`cardsWait`](../src/hub.ts) |
| wait for the last renders and edits at stop | 10 s each | [`lastEditsWaitMs`, `Hub.stop`](../src/hub.ts) |
| updates of a live text | one per 3 s, after its first post | [`textUpdateMs`, `showText`](../src/hub.ts) |
| edits of an agent's live message | one per change of state | [`showCard`](../src/hub.ts) |
| live line of a step | 10 s after its start without an end | [`stepPostMs`](../src/hub.ts) |
| complete text | finalized 10 s after its final batch, unless a step, the next text or Stop ends it first | [`textEndMs`, `completeText`](../src/hub.ts) |
| live text, opening message | finalized 23 hours after the send of its message by the wall clock, checked every minute while one is live | [`liveLineMs`](../src/messages.ts), [`expireLive`, `watchLive`](../src/hub.ts) |
| an agent's message | finalized 23 hours after its send, at each read of the agents | [`liveLineMs`](../src/messages.ts), [`readAgents`](../src/hub.ts) |
| resume of a named agent's or a teammate's card | within 23 hours after the send of its message | [`liveLineMs`](../src/messages.ts), [`Agents.start`](../src/agents.ts) |
| part of a live text | one message by `fitsMessage`, as a part of an answer without a quote | [`showText`, `textParts`](../src/hub.ts) |
| ended texts | the last 100 `message_id`s; the last 20 texts for the claim of an answer | [`maxFinished`, `maxRecentTexts`, `keepLast`](../src/hub.ts) |
| wait of the display hook for the service | 1 s, without retries; Claude Code's timeout of the hook is 2 s | [`requestWaitMs`](../src/display.ts), [`hooks.json`](../hooks/hooks.json) |
| `service.log` | emptied over 10 MB, at a spawn and every hour | [`maxLogBytes`, `trimLog`](../src/files.ts), [`logCheck`](../src/service.ts) |
| socket path | 103 bytes: `sun_path` of `sockaddr_un` holds 104 bytes on macOS and 108 on Linux, with the terminating NUL | [`maxSocketPath`](../src/paths.ts) |
| actions per session | 20 pending, 20 performing | [`maxPending`, `maxPerforming`, `Actions.create`](../src/actions.ts) |
| sign-ins | one per service; 10 min for the code, then 1 min for the result | [`signInCodeMs`, `signInCheckMs`, `Hub.signIn`](../src/hub.ts) |
