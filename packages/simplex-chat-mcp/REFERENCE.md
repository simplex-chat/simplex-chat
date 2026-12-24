# SimpleX MCP server: reference

[README](README.md) explains how to install and use the plugin.

`@simplex-chat/mcp` is a local server that gives an AI agent its own presence on the SimpleX network. The agent connects to people, bots, groups, channels and directories, as itself or incognito, sends messages and files, and receives all the responses, with the files people send it. Bots tell it which commands they understand, so every bot on the network becomes a service the agent can use. You supervise the agent from its control chat in SimpleX: it asks there before it connects, sends, downloads a file or leaves, and you approve or reject from your phone with one tap, or approve all its messages to a chat you trust, or all files from it. Six tools cover it: `connect`, `send`, `receive`, `download`, `list`, `leave`. Setup is one command to start the agent, a scan to join its control chat, and one command to add it to Claude Code.

The package is also a Claude Code plugin, which gives each Claude Code session its own SimpleX group. There you prompt the session, approve its actions and tool use, and read its answers, see [Claude Code plugin](#claude-code-plugin). It is a plugin of opencode as well, see [opencode plugin](#opencode-plugin).

What it isn't:
- **Not a directory or a search service.** The agent reaches chats through links, SimpleX names and the directories it connects to.
- **Not a push channel into an agent of `serve`.** An MCP server can't start a turn of the agent, so news reaches it only as results of calls it makes: waits inside `send` and `receive`, or polling. The plugin's channel passes your prompts to a running Claude Code session.
- **Not an always-on service.** The agent acts while its session runs; services that must always be up should be bots.
- **Not hosted.** It runs on your machine, one process per agent.
- **Not in v0.3:**
  - an address for the agent: nobody can contact it first;
  - your approval of incoming messages;
  - registration in other hosts.

Status: v0.3. [`TESTING.md`](TESTING.md) describes a local build and test. The design, the tools and the scenarios of `serve` are in its [design record](../../plans/2026-10-19-mcp-server.md), and the plugin's design is in its [plan](../../plans/2026-11-07-mcp-claude-code-channel.md).

- [Requirements](#requirements)
- [Quick start](#quick-start)
- [Owner approval](#owner-approval)
- [Add the agent to Claude Code](#add-the-agent-to-claude-code)
- [Approval modes](#approval-modes)
- [Expiry](#expiry)
- [What the owner sees](#what-the-owner-sees)
- [What the agent sees](#what-the-agent-sees)
- [Waiting for approval in Claude Code](#waiting-for-approval-in-claude-code)
- [Prompt the agent from the app](#prompt-the-agent-from-the-app)
- [Several agents](#several-agents)
- [Other MCP hosts](#other-mcp-hosts)
- [Recovery](#recovery)
- [Command reference](#command-reference)
- [Data folder](#data-folder)
- [Security](#security)
- [Claude Code plugin](#claude-code-plugin)
- [opencode plugin](#opencode-plugin)

## Requirements

- Node.js 22.
- One of the platforms of the `simplex-chat` package: Linux x86-64 or arm64, macOS x86-64 or arm64, Windows x86-64.
- On Linux x86-64: glibc 2.34 or later, and the system libraries `libcrypto.so.3`, `libgmp.so.10` and `libz.so.1`.
- The SimpleX Chat app on a phone or computer, for the owner.
- Claude Code; other MCP hosts with Streamable HTTP and custom headers can be configured by hand.

At its first start the server downloads the SimpleX core library, 29 to 50 MB depending on the platform, into `~/.cache/simplex-chat` (macOS: `~/Library/Caches/simplex-chat`, Windows: `%LOCALAPPDATA%\simplex-chat`). Unpacked on Linux, it takes about 240 MB.

## Quick start

1. Start the agent's server in a terminal and keep it running. NAME, here `my-agent`, names the agent's data folder and its entry in Claude Code; `--display-name` is the name people see in SimpleX, NAME by default:

   ```
   npx -y @simplex-chat/mcp serve my-agent --display-name "My Agent"
   ```

   The first start prints, after two lines about downloading the SimpleX core library and the Node.js add-on:

   ```
   SimpleX MCP server 0.3.0, agent "my-agent"
   Data folder: /home/alice/.simplex-mcp/my-agent
   Approval mode: requests
   Agent control chat "My Agent" created.
   Join the agent control chat in the SimpleX app. The link works once:
   <QR code>
   https://smp4.simplex.im/g#...
   If the QR code does not scan, restart with --qr-code large, or paste the link into the app.
   Whoever joins by this link becomes an owner of "My Agent" and approves its actions. To approve owners yourself, start with --owners.
   Listening on http://127.0.0.1:5226/mcp
   ```

   `-y` answers npm's prompt to install the package. The server asks no questions: every choice is an option. The QR code of such a link is 37 columns wide and 19 lines high; `--qr-code large` draws it twice as wide and twice as high. Ctrl-C stops the server, see [Expiry](#expiry).

2. In the SimpleX app, scan the QR code or open the link, and tap Join. The chat "My Agent" appears in the chat list, and the agent writes: `I'm your agent. I ask here before I connect, send, download a file or leave a chat.` The terminal prints:

   ```
   Alice joined (member 3) and is now an owner. The link is deleted.
   Add the agent to Claude Code:
     npx -y @simplex-chat/mcp register my-agent
   ```

3. In another terminal, add the agent to Claude Code:

   ```
   $ npx -y @simplex-chat/mcp register my-agent
   Added to Claude Code: scope user, server simplex-my-agent.
   ```

4. Add `"mcp__simplex-my-agent"` to `permissions.allow` in `~/.claude/settings.json`, so Claude Code does not prompt for each call; approval happens in the SimpleX app.

5. Start Claude Code and ask it, for example: `Connect to the SimpleX Directory at https://smp4.simplex.im/a#lXUjJW5vHYQzoLYgmi8GbxkGP41_kjefFvBrdwg-0Ok and search it for trail running shoes.` In the chat "My Agent", the agent writes:

   ```
   I want to connect to bot SimpleX Directory, as myself.
   `Find groups, channels, businesses and bots.`
   /approve 1 or /reject 1
   ```

   Tap `/approve 1`. The agent then asks to send its search, and you approve that too, or tap the card's `all` command to approve all its messages to the directory. Once the name `@directory.simplex` is registered, it works as the target too, and the card shows `(@directory.simplex)`.

Without `--owners`:

- whoever joins by the link becomes an owner of the agent control chat;
- every owner approves actions, including owners added later in the app;
- the link is deleted when the first person joins.

## Owner approval

With `--owners`, only the owners listed in it approve actions. An owner added later in the app approves actions only after the server is restarted with that owner in the list.

1. Start the server with `--owners` and no list:

   ```
   npx -y @simplex-chat/mcp serve my-agent --owners
   ```

   The output is the same as in the quick start, with the line `The link adds an observer. Its ID and name are printed when it joins.` in place of `Whoever joins by this link ...`.

2. Join the agent control chat in the SimpleX app with the link. The link is deleted. The terminal prints, and the agent posts in the chat:

   ```
   Alice joined (member 3). Restart the server with --owners 3:Alice
   ```

   Until the restart, the agent's `connect`, `send`, `download` and `leave` fail.

3. Stop the server with Ctrl-C and start it with the list:

   ```
   $ npx -y @simplex-chat/mcp serve my-agent --owners 3:Alice
   Owners: 3:Alice.
   Add the agent to Claude Code:
     npx -y @simplex-chat/mcp register my-agent
   ```

4. To add an owner, add the person to the agent control chat in the app and make them an owner there. The terminal prints, and the agent posts in the chat:

   ```
   Bob (member 7) is now an owner and can't approve actions yet. Restart the server with --owners 3:Alice,7:Bob
   ```

   When an owner leaves or is removed, the agent lists the human owners who remain:

   ```
   Alice (member 3) is no longer an owner. Restart the server with --owners 7:Bob
   ```

   When none remains: `No owners remain: restart the server with --reset-owners --owners`.

In the chat, the `--owners ...` part of these lines is shown as code, so a member's name in it cannot form a tappable command.

At every start with a list, the server removes the connected members of the agent control chat other than the listed owners.

## Add the agent to Claude Code

```
npx -y @simplex-chat/mcp register my-agent                  # all Claude Code projects
npx -y @simplex-chat/mcp register my-agent --scope local    # the current project only
```

`register NAME` reads the agent's port from its data folder, runs `claude mcp remove --scope SCOPE simplex-NAME` (SCOPE: `user`, or the `--scope` value), ignoring a missing entry, and then, for `register my-agent`:

```
claude mcp add-json --scope user simplex-my-agent '{"type":"http","url":"http://127.0.0.1:5226/mcp","headersHelper":"cat /home/alice/.simplex-mcp/my-agent/headers.json","timeout":169800000}'
```

- NAME: 1 to 32 lowercase letters, digits and single hyphens, starting with a letter or digit.
- The entry has no token. At every connection Claude Code runs the `headersHelper` command and sends the header it prints from `headers.json` in the data folder; on Windows the command is `type "<folder>\headers.json"`. With `--scope local`, Claude Code runs it only in a folder whose trust dialog was accepted.
- The agent's tools in Claude Code are `mcp__simplex-my-agent__connect` and the rest.
- `timeout` is the expiry plus 24 hours and 10 minutes, in milliseconds: the longest wait for a decision plus the longest wait for responses. After a change of `--expire` or `--port`, register the agent again; an agent on another port needs the same `--port` at every start.
- The server must be running when Claude Code starts a session. If a session started before the server, run `/mcp reconnect all` in it (Claude Code 2.1.284 or later; earlier, reconnect `simplex-my-agent` in `/mcp`).

Errors:

```
situation                  message
never started              Agent "my-agent" was never started. Start it with: npx -y @simplex-chat/mcp serve my-agent
claude not on PATH         Add this entry under "mcpServers" in ~/.claude.json: {"simplex-my-agent": {...}}
                           (--scope local: under "projects" > "<project folder>" > "mcpServers")
```

The token is created at the agent's first start and saved in its data folder; every start writes it to `headers.json`. `serve my-agent --new-token` replaces it, and Claude Code sends the new token from its next connection, without a new `register`.

## Approval modes

`--approve MODE` sets what the owner approves. It is set only by this option.

| Mode | The agent's actions: connect, send, download, leave | Messages to the agent |
|---|---|---|
| `requests` (default) | Performed after `/approve N`, or `/receive N` for a download; a send to a chat approved for all messages at once, with a copy posted in the agent control chat; a download from a chat approved for all files at once, with no post, when the file is on the agent's XFTP servers. | Passed to the agent. |
| `host` | Performed at once; a copy is posted in the agent control chat, except for downloads. A download of a file on other servers fails. | Passed to the agent. |

Claude Code's own permission check applies to every tool call too. In mode `requests`, add the agent's server, for example `"mcp__simplex-my-agent"`, to `permissions.allow` in `~/.claude/settings.json`; otherwise Claude Code prompts for each call, or in auto mode its classifier decides it.

In `host` mode, approval is left to the MCP host. The server marks `connect`, `send`, `download` and `leave` with `_meta["anthropic/requiresUserInteraction"]: true`, so Claude Code shows its permission prompt on every call, in `acceptEdits`, `auto` and `bypassPermissions` modes as well, and allow rules do not skip it. In `dontAsk` mode and in `claude -p` runs Claude Code denies these calls.

## Expiry

A pending action expires after `--expire HOURS`, 23 by default and at most: SimpleX allows edits of a message for 24 hours, and the outcome of a pending action is an edit of its card. Cards don't show the time; `/pending` does. The last line of its card is edited to `Expired.`, and the agent's call returns `{"action": N, "status": "expired"}`. For the same reason, a `connect` waits for the other side at most until 23 hours 50 minutes after the action was created.

A result that no call has returned is dropped after the action's expiry time; a repeated call after that creates a new action. At most 20 actions are pending at once; a further `connect`, `send`, `download` or `leave` fails until the owner decides.

Actions last only while the server runs. When the server stops, the last line of each pending card is edited to `Cancelled: the server stopped.`, and the server waits up to 10 seconds, `--stop-wait`, for these edits to be sent: it prints `Stopping: sending 2 cancelled cards, up to 10 s. Ctrl-C to stop now.`, and a second Ctrl-C ends the wait. After a restart, `/approve` of an earlier number replies `Action N is not pending.`, and the agent's repeated call posts a new card. Action numbers continue across restarts.

## What the owner sees

<img src="images/approval.png" alt="The agent asks in its control chat before it sends a message; one tap approves it" width="320">

All of it is in the agent control chat, posted by the agent's profile. The chat has the agent's display name; to see it under another name in your chat list, set an alias for the chat in the app. Names that are valid display names are shown plain. All other text written by the agent or by peers, other names included, is shown as code, line by line; names and errors take one line. Commands and SimpleX links inside it cannot be tapped: a valid display name cannot contain `/`, and the app parses each line of a message separately.

```
My Agent: I want to connect to bot SimpleX Directory (@directory.simplex), as myself.
          `Find groups, channels, businesses and bots.`
          /approve 1 or /reject 1

My Agent: I want to send a message to business Ridgeline, where I am incognito:
          `Is the Talus Trail waterproof?`
          /approve #9 4, /approve #9 all or /reject #9 4

My Agent: I want to leave business Ridgeline (#9).
          /approve #9 12 or /reject #9 12

My Agent: I want to download a file from Alice in group Builders (#3):
          `report.pdf`, 2.4 MB
          Servers: `xftp.example.com`, unknown: downloading shows it this computer's IP address.
          /receive #3 7, /forward #3 7 or /reject #3 7
```

The download card of an image or a video shows the sender's preview. Its servers line says `Servers: known.` when the file is on the agent's XFTP servers; otherwise it names the other servers, which see this computer's IP address during the download, and the card leaves out `/receive #3 7 all`. The agent waits until the sender finishes the upload before it asks, because the file's servers are known only then. A file without a file description is not downloaded: no card appears, and the agent's call ends with an error. A send with a file names the file's type, full path and size after the text, and shows an image's or video's preview:

```
My Agent: I want to send a message to group Builders:
          `The trail map.`
          attaching image `/home/alice/trail.jpg`, 3.1 MB
          /approve #3 8, /approve #3 all or /reject #3 8
```

When the agent asks to send a private key or a file of the server's data folder, the server refuses it and posts ``Refused to send `/home/alice/.ssh/id_ed25519` to group Builders (#3): private keys and the server's own files are not sent.`` When the upload of a sent file fails, the agent posts, for example, ``The file `trail.jpg` was not sent to group Builders (#3): `File server error: Server address is incompatible with network settings.`.``; both lines are logged too.

After the decision the card is edited, and its commands removed:

```
My Agent: I sent a message to business Ridgeline, where I am incognito:
          `Is the Talus Trail waterproof?`
          Approved by Alice.
```

Commands:

| Command | Effect |
|---|---|
| `/approve N`, `/approve #9 N` | Performs a connect, send or leave action N; the cards of sends and leaves name the chat. |
| `/reject N`, `/reject #9 N` | Rejects action N. |
| `/approve #9 all` | Approves all the agent's messages to chat #9: the pending ones and later ones. |
| `/revoke #9` | Ends that approval: each message to #9 needs approval again. |
| `/receive #3 7` | The agent receives the file of download 7: the server downloads it, and the agent's call returns its path. |
| `/receive #3 7 all` | The same, and the agent receives its later downloads from chat #3 of files on its XFTP servers without asking. Other pending downloads of #3 stay pending. |
| `/receive #3 off` | Ends that: each download from #3 needs approval again. |
| `/forward #3 7` | Downloads the file of action 7 and sends it to you in the agent control chat, as a reply to the card when the file's preview and the card fit in one message. The card stays pending, and the agent gets nothing: its messages show the file as offered, without a path. The server keeps the file outside the chat's folder until `/receive #3 7`, which then uses it. |
| `/leave #9`, `/leave @4` | Makes the agent leave group #9, or delete contact @4, at once, in both approval modes, and rejects the agent's pending actions for that chat. The reply, for example `Left business Ridgeline (#9), requested by Alice.`, is logged too. |
| `/delete #9 files` | Cancels the running downloads from chat #9, which then fail, also those the core continues after a restart, and deletes the chat's files in the data folder, forwarded ones included, for a current or a left chat: `Deleted 3 files from #9, 2.1 MB.` or `No files from #9.` |
| `/pending` | Lists pending actions. |
| `/list` | Lists the agent's 100 most recent chats, one line each, and which of them are approved for all messages or all files: `, approved for this chat by NAME` and `, files approved by NAME`; a last line counts the older chats. |

After `/leave #9`, or after the agent's `leave` of #9 is performed in either mode, when the chat's folder has files, the agent posts ``Files from business Ridgeline (#9) are kept in `/home/alice/.simplex-mcp/my-agent/files/group-9`: 3 files, 2.1 MB. /delete #9 files``. The files forwarded from #9 are deleted when the agent leaves it.

`/pending`, `/list` and `/leave` are in the chat's command menu, and the cards carry the others. Tapping `/leave` in the menu puts `/leave <chat ID>` into the entry field: replace `<chat ID>` with the chat's ID from `/list`, such as `#9`, and send it. Each command includes its number, because the app sends a tapped command as a new message, without a quote. Every card form and reply is listed in the [design record](../../plans/2026-10-19-mcp-server.md), section "What the owner sees: the agent control chat".

### Approval of all messages to a chat

After `/approve #9 all`, the agent's messages to #9 are sent at once, and each one is posted in the agent control chat after it is sent:

```
My Agent: I sent a message to business Ridgeline, where I am incognito:
          `Thanks, I'll order.`
          Approved for this chat by Alice. /revoke #9
```

- It covers messages only: connecting and leaving are approved one by one.
- It lasts until `/revoke`, until the chat is deleted, or until the approving owner is no longer an approver. It survives restarts: it is kept in the agent's database, as custom data of that chat.
- With it, the agent can send anything it can read, without asking, to everyone in that chat.
- It applies in mode `requests` only: in mode `host`, `list` and `/list` show no approvals.

### Receiving all files from a chat

After `/receive #3 7 all`, the agent's later downloads from #3 are performed at once, and nothing is posted in the agent control chat.

- It covers files on the agent's XFTP servers. A download of a file on other servers gets a card, as without it.
- Cards already pending in #3, other than card 7, stay pending. A file you rejected, or whose card expired, gets a card again.
- It covers downloads only, and the approval of messages covers no downloads: each is given and ended by its own command.
- It lasts as the approval of messages does, until `/receive #3 off`, and is kept next to it in the chat's custom data.
- `/list` shows it as `, files approved by Alice`.

## What the agent sees

Seven tools:

| Tool | What it does |
|---|---|
| `connect` | Joins a contact, bot, business, group or channel by a link or a SimpleX name, as the agent's profile or incognito. Returns the chat, its profile, welcome message, the commands a bot advertises, and the messages so far. |
| `send` | Sends a message, with a file of this computer when asked, and returns every message received in that chat after it, until none arrives for `idle` seconds (30 by default). A directory bot's search results arrive this way. |
| `receive` | Returns the chat's unread messages and those that arrive while it waits, waiting for one when asked. With `history`, it also returns up to 50 messages before the new ones, the agent's own included. |
| `search` | Returns the newest messages of a chat whose text contains a given text, with their item IDs, senders, times and first lines; `reply_to` of `send` takes an item, and `before` continues with older messages. It needs no approval and marks nothing read. |
| `download` | Downloads the file of a received message to the data folder and returns its full path. |
| `list` | Lists the agent's chats with unread counts and `approved: true` for chats approved for all messages, and its actions without a result. |
| `leave` | Deletes a contact, or leaves a group, business chat or channel, and deletes the chat; the contact or the members are notified. |

A `send` to a chat that `list` shows with `connected: false` is refused before any card. A `send` is refused with `text: too long for its approval card; shorten it.` when its card, in its longest outcome form, would exceed 15000 bytes in the SimpleX message, which holds at most 15602; a text of many lines or multi-byte characters reaches it below 12000 characters.

A received message with a file has a `file` field: its name, size, type (image, video, voice or file) and status. Status `offered` means `download` can fetch it; `received` comes with the path of the file that `download` downloaded; a file `/forward` sent to you stays `offered`; `rejected` means you rejected its download, or it expired; `failed` comes with the error, also for a file above the size its sender may send, and for a received file that is not in the chat's folder, for example after `/delete #3 files`. A downloaded file is named by its file ID and the extension of its name, when the extension has only letters and digits: the name the sender gave stays in the `name` field. `download` first waits, up to `wait` seconds, for the sender to finish the upload; when it has not finished by then, the call returns an error that asks to call again later. A `download` that runs past its `wait` after the approval returns status `performing`, and the same call again picks it up. A download fails when the sender cancels the file, when the message or its chat is deleted, or when no part of the file arrives for 30 minutes; the server then cancels it.

A received reply has `reply_to`: `item`, the quoted message's ID when the chat has it; `from`, its sender; `type`, its type when it is not a text, such as `image`; and `text`, the first line of its text, up to 200 characters, with `…` when it continues. A quoted image or file without a caption has its file name as `text`. The agent replies to the quoted message with `send` and that `item` as `reply_to`. A reply to a deleted or moderated message is refused.

A short voice message can arrive with its file already received. The server moves such a file into the chat's folder under the same naming when it is received in full, and its message shows it as `offered`; `download` returns its path there after the approval. A partial file of a download, or of a short voice message that arrives while the server runs, is deleted when its transfer fails or is cancelled.

`send` with `file`, an absolute path, sends that file with `text` as its caption:
- `.jpg`, `.jpeg` and `.png` as an image, resized by the SimpleX core to the size the apps send, with a preview the core makes;
- `.gif` and `.webp` as an image, unchanged, with a gray preview;
- `.mp4` and `.mov` as a video, unchanged, with the first frame as its preview and its duration when `ffmpeg` and `ffprobe` are installed, otherwise a gray preview;
- other files as a file, unchanged; `as: "file"` sends an image or video this way too.

An empty file is refused, and so is `as` without `file`. A message holds at most 15602 bytes with its text, the file's name and preview, the message `reply_to` quotes and the mentioned names. The quote is the quoted text when the message is an image or video; otherwise it is the quoted content, an image's preview included. A `send` over it is refused with `text: too long for a message with this image; shorten it.`, or without a file `text: too long for the message with its quote; shorten it.` An image's preview takes up to 14000 bytes, so its text has about 1 KB.

The server checks the file by its real path, after symbolic links, and refuses files under `~/.ssh` and `~/.gnupg`, files named `id_*`, `*.pem`, `*.key`, `*.p12` and `*.pfx`, and the files under its data folder and under `~/.simplex-mcp`, except those under `files/` of its own data folder; each folder is taken by its real path too. The card shows the real path. A file whose real path, size, inode or change time differs at the send from the request is not sent: the action fails.

Incognito: the core creates a random profile for that one chat, so peers of different chats can't link them. The tools' inputs, results and errors are in the [design record](../../plans/2026-10-19-mcp-server.md), section "What the agent sees: tools", and the call sequences of the scenarios in section "Sequence diagrams".

## Waiting for approval in Claude Code

An MCP server cannot start a turn of the agent: what the agent reads from the server are the results of its own tool calls. A call that waits for the owner, or for responses, stays open, and Claude Code turns it into a background task:

- A tool call in the main conversation that runs past two minutes moves to a background task. Claude continues working, and the result arrives as a task notification. When it arrives while the session is idle, Claude responds to it without a prompt (checked with Claude Code 2.1.300).
- To move calls to the background sooner, set `CLAUDE_CODE_MCP_AUTO_BACKGROUND_MS`, for example to `10000`, in the `env` block of `~/.claude/settings.json`. This applies to every MCP server.
- Calls from subagents, and calls in `claude -p` runs unless `CLAUDE_AUTO_BACKGROUND_TASKS=1`, stay in the foreground: the subagent or the run waits.
- A background task ends with the session. The action stays in the server while it runs; `list` shows it, and the same call again picks it up.

## Prompt the agent from the app

<img src="images/prompts.png" alt="Prompting the agent from the SimpleX app" width="320">

Give Claude Code your SimpleX address:

```
Connect to me as yourself at <your SimpleX address>, with the message:
"I'm your agent, connected as you asked in Claude Code. I'll act on your prompts here, except security-sensitive ones."
Then take my prompts from that chat and answer there: wait for my messages with receive (wait 3600),
answer each one in that chat, and call receive again after every answer, until I say stop.
```

Approve the connection in "My Agent", and accept the request in the app if it asks. On the card of the agent's first answer, tap `all`: its later answers to you need no approval.

In a new Claude Code session, give the same prompt again. The agent can recall the conversation: `receive` with `history` returns up to 50 earlier messages of that chat, its own answers included.

## Several agents

Each agent is its own process, with its own data folder, port, agent control chat and Claude Code server:

```
npx -y @simplex-chat/mcp serve my-agent-2 --port 5227
npx -y @simplex-chat/mcp register my-agent-2
```

## Other MCP hosts

Add an entry with the URL `http://127.0.0.1:5226/mcp` and the header `Authorization: Bearer <token>`, as in `headers.json` of the data folder; after `--new-token`, update the entry. A host that ends a tool call early returns a timeout to the agent; the agent repeats the call with the same arguments, which picks up the same action. Hosts with a fixed tool-call limit, between 60 and 300 seconds in several hosts, need `wait` below it.

## Recovery

| Situation | What to do |
|---|---|
| The server was not running when Claude Code started | Start the server, then run `/mcp reconnect all` in Claude Code (2.1.284 or later). |
| The server restarted while Claude Code was running | Claude Code reconnects up to five times within about 30 seconds. After that, in an interactive session, run `/mcp reconnect all`; `claude -p` runs and Agent SDK sessions keep retrying for about half an hour. Open calls fail, and pending actions are cancelled; the agent's repeated call creates a new request. |
| The Claude Code session ended or was compacted | Ask the agent to recall the chat: `receive` with `history` returns up to 50 messages before the new ones, the agent's own included. |
| A second server was started on the same data folder | It exits with `Another server uses <folder> (PID N). If no server runs, remove <folder>/lock.` |
| Every owner left the agent control chat or was removed | `connect`, `send`, `download` and `leave` fail. Without `--owners`, the server logs `No owners in the agent control chat.` and prints a new link; join with it. With an `--owners` list, the agent posts and the server logs `No owners remain: restart the server with --reset-owners --owners`. |
| The agent was removed from the agent control chat, the chat was deleted, or the agent lost its owner role | `connect`, `send`, `download` and `leave` fail, and the server logs `The agent lost its control chat. Restart the server with --reset-owners.` |
| The QR code does not scan | Start with `--qr-code large`, or paste the link into the app. |
| The wrong person joined by the link | Start with `--reset-owners`. |
| The token leaked | Start with `--new-token`; Claude Code reads the new token at its next connection. |

`--reset-owners` deletes the agent control chat for all its members, creates a new one and prints a new link. Member IDs change in the new chat, so `--reset-owners` takes `--owners` without a list.

## Command reference

`npx -y @simplex-chat/mcp --help` prints:

```
Usage:
  simplex-mcp serve NAME [options]     run agent NAME
  simplex-mcp register NAME [options]  add agent NAME to Claude Code
  simplex-mcp session                  MCP server of one Claude Code session (run by the plugin)
  simplex-mcp service                  the shared SimpleX service of the plugin (started on demand)
  simplex-mcp hook session-start       Claude Code SessionStart hook (run by the plugin)
  simplex-mcp hook turn                Claude Code hooks of prompts, answers, model changes, tool uses and compactions (run by the plugin)
  simplex-mcp hook ask                 Claude Code PermissionRequest and Elicitation hooks (run by the plugin)
  simplex-mcp link                     show the Main group link, or its owners
  simplex-mcp reset-owners             replace the Main group and its owners

Claude Code plugin:
  /plugin marketplace add https://raw.githubusercontent.com/simplex-chat/simplex-chat/master/.claude-plugin/marketplace.json
  /plugin install simplex@simplex-chat
  SIMPLEX_MCP_HOME       the plugin's data folder (default: ~/.simplex-mcp)

serve options:
  --data DIR             data folder (default: ~/.simplex-mcp/NAME)
  --display-name TEXT    the agent's name in SimpleX (default at the first start: NAME)
  --approve MODE         what the owner approves in the agent control chat:
                           requests  the agent's connections, messages, downloads
                                     and leaving chats (default)
                           host      nothing; the MCP host asks
  --owners [ID:NAME,...] only these owners approve; without a list, the link
                         adds an observer and its ID is printed at the join.
                         Without --owners, whoever joins becomes an owner and
                         every owner approves.
  --expire HOURS         pending actions expire after HOURS, 1 to 23 (default: 23)
  --stop-wait SECONDS    at stop, wait SECONDS for cancelled cards to be sent,
                         0 to 60 (default: 10)
  --reset-owners         replace the owners: a new agent control chat and link
  --new-token            replace the access token
  --port N               HTTP port on 127.0.0.1 (default: 5226)
  --qr-code SIZE         QR code of the link: small (default) or large

register options:
  --scope SCOPE          user (default) or local
  --data DIR             data folder (default: ~/.simplex-mcp/NAME)

--reset-owners takes --owners without a list.
```

## Data folder

```
~/.simplex-mcp/my-agent/
  simplex_chat.db    SimpleX chat database: the agent's profile and chats
  simplex_agent.db   SimpleX agent database: connections and keys
  token              access token, readable only by the user
  headers.json       the token as the Authorization header for Claude Code, readable only by the user
  server.json        name, port and expiry of the server, read by register
  lock               PID of the running server
  tmp/               the SimpleX core's work folder for files in transfer
  files/group-3/     files downloaded from chat #3, and files received there without a download, each named by its file ID
                     and the extension of its name, such as 12.pdf; files/contact-4/ for contact @4
  files/sent/        resized copies of the images the agent sends, and copies of the files /forward sends you under their names;
                     each is deleted when its upload completes or fails, and all at start
  forwarded/group-3/ files /forward downloaded from chat #3, until /receive moves them into files/group-3/; deleted when the agent
                     leaves the chat, and by /delete #3 files
```

The folder is readable only by the user: every start sets its mode to 0700, except on Windows.

The server keeps its action counter in the chat database, as custom data of the agent control chat, the approvals of all messages to a chat and of all files from it as custom data of that chat, and its actions in memory.

The server keeps no log file: it writes its log to the terminal where `serve` runs, events to stdout and errors to stderr.

One server runs per data folder: a second one exits, because two processes on one database break each other's connections (a SimpleX server delivers a queue's messages only to the last process that subscribed to it).

## Security

- In mode `requests`, the agent asks in the agent control chat before it connects, sends a message or a file, downloads a file or leaves, and the owner approves or rejects. On a download card, `/receive` gives the agent the file, and `/forward` sends it to the agent control chat, not to the agent.
- Messages in your prompt chat can become prompts for your Claude Code session: use a chat where only you write, see [Prompt the agent from the app](#prompt-the-agent-from-the-app).
- The server listens only on 127.0.0.1. Every request needs the token. Requests from web pages on other hosts, and requests with another `Host`, are refused (the SDK's localhost Origin and Host checks).
- Any process with the token can act as the agent. The token is stored only in the data folder, in `token` and `headers.json`; Claude Code's config and the `claude mcp add-json` command line contain the command that prints `headers.json`, not the token.
- Names written by peers are folded to one line, with control and format characters replaced by spaces, in the terminal and in the agent control chat; there, a name that is not a valid display name is shown as code.
- Without `--owners`, whoever opens the link first becomes an owner. The link works once.
- With `--owners`, only the listed owners approve.
- After `/approve #N all`, the agent sends to that chat without asking, files included; `/revoke #N` ends it.
- The server refuses to send private keys, its own files and the files under `~/.simplex-mcp`, where agents keep their data, except the files under `files/` of its own data folder; other files the agent can read are sent after approval.
- After `/receive #N 7 all`, the agent's later downloads from that chat, of files on its XFTP servers, run without asking; `/receive #N off` ends it. A file on other servers is downloaded only by `/receive` or `/forward` of the card that names them; any other download of it fails, unless the IP address is protected.
- Peers of a chat connected as the agent see its profile; peers of an incognito chat see a random profile made for that chat only.
- The agent has no address, so nobody can contact it first.
- The agent uses private message routing: the SMP server that holds a contact's queue does not see the agent's IP address.

## Claude Code plugin

The plugin gives every Claude Code session its own SimpleX group. In that group you send the session prompts, approve its actions and tool use, and read its answers. One service runs all sessions that share a data folder. Peers see one SimpleX profile, `Claude`. Sessions have the tools of `serve` (`connect`, `send`, `receive`, `download`, `list` and `leave`), and `reply`, which sends files to the session's group.

### Install

The plugin needs Claude Code 2.1.214 or later and Node.js 22 or later. In Claude Code:

```
/plugin marketplace add https://raw.githubusercontent.com/simplex-chat/simplex-chat/master/.claude-plugin/marketplace.json
/plugin install simplex@simplex-chat
```

Prompts from SimpleX and approvals of tool use in the group need the plugin's channel. Start Claude Code with it:

| When | Command |
|---|---|
| Until Anthropic lists the channel | `claude --dangerously-load-development-channels plugin:simplex@simplex-chat` |
| After the listing | `claude --channels plugin:simplex@simplex-chat` |
| Team and Enterprise plans | An admin adds `simplex@simplex-chat` to `allowedChannelPlugins`. |

The development flag works only in interactive sessions. Without a channel, the plugin still works, and tool prompts get cards from its PermissionRequest hook, but prompts from SimpleX don't reach the session. Channels need Anthropic authentication through claude.ai or a Console API key.

The plugin adds:

| Part | What it does |
|---|---|
| MCP server `simplex` | Runs `simplex-mcp session` for each session. It provides the tools, such as `mcp__plugin_simplex_simplex__connect`, and the channel. Its tool `pre_tool_use` answers the PreToolUse hook of every tool, and Claude never needs to call it. |
| SessionStart hook | Checks the Node.js version and starts the service. It opens the session and its group, and shows the Main group link while the Main group has no owner. |
| PreToolUse hook of the plugin's tools | Lets the plugin's tools run without a Claude Code prompt, because you approve them in the SimpleX app. |
| UserPromptSubmit, Stop, PostModelSwitch and PostCompact hooks | Post your terminal prompts, Claude's answers, the usage of each turn and a line for each summary of the session's context in the session's group, keep the model and effort in its description, and post their switches. They run in the background. |
| Hooks module `hooks/plugin.ts` | [Withdraws prompts](#prompts-and-answers), sends [usage](#model-effort-and-usage) |
| PreToolUse, PostToolUse and PostToolUseFailure hooks of every tool | Post the steps' lines, in the background. |
| PreToolUse hook of every tool, of type `mcp_tool` | Calls the tool `pre_tool_use` of the session's MCP server, which allows a tool approved for the rest of the session, see [Tool use](#tool-use). It waits up to 5 seconds. |
| PermissionRequest and Elicitation hooks | Post the tool prompts that the channel doesn't relay, Claude's questions, plans and MCP servers' links as cards, and answer them with the decision in the group, see [Tool use](#tool-use). They wait for the decision up to 24 hours. |
| StopFailure and Notification hooks | Post a line when a turn fails or Claude Code waits in its terminal, see [When Claude Code waits](#when-claude-code-waits). They run in the background. |

The server and hooks run `node ${CLAUDE_PLUGIN_ROOT}/dist/cli.js`. The PreToolUse hook of the plugin's tools runs `node ${CLAUDE_PLUGIN_ROOT}/plugin/allow.js` instead. The package, a 4 MB download, bundles its dependencies and has no lockfile, so Claude Code installs nothing after unpacking it. Node.js loads the modules from the plugin's folder, so a project's `node_modules` can't replace them. The first session start downloads the SimpleX core library. Claude Code waits up to 600 seconds for the SessionStart hook.

### Shared settings

Settings shared by several machines or containers can load the plugin from a folder, without `/plugin` commands. This setup was checked with Claude Code 2.1.322.

1. On each machine or container, unpack the package into `plugin/` of a folder at the same path, here `/opt/simplex-plugins`. VERSION is the plugin's version, such as 0.3.0:

   ```
   mkdir -p /opt/simplex-plugins/.claude-plugin /opt/simplex-plugins/plugin
   npm pack @simplex-chat/mcp@VERSION
   tar -xzf simplex-chat-mcp-VERSION.tgz -C /opt/simplex-plugins/plugin --strip-components 1
   ```

   The dependencies are bundled, so nothing needs installing.

2. Write `/opt/simplex-plugins/.claude-plugin/marketplace.json`:

   ```json
   {
     "name": "simplex-local",
     "owner": {"name": "Alice"},
     "plugins": [{"name": "simplex", "source": "./plugin"}]
   }
   ```

3. Add to the shared settings:

   ```json
   {
     "extraKnownMarketplaces": {
       "simplex-local": {"source": {"source": "directory", "path": "/opt/simplex-plugins"}}
     },
     "enabledPlugins": {"simplex@simplex-local": true}
   }
   ```

   `path` is the folder's absolute path. Claude Code reads `extraKnownMarketplaces` from user settings (`~/.claude/settings.json`), from a file passed with `--settings`, and from managed settings. It loads the plugin when it starts.

4. Start Claude Code with the channel each time:

   ```
   claude --dangerously-load-development-channels plugin:simplex@simplex-local
   ```

   Settings can't replace this flag. An organization's managed settings, `channelsEnabled` and `allowedChannelPlugins`, only allow the channels that a session names with `--channels`. `--channels plugin:simplex@simplex-local` works only when `simplex@simplex-local` is in `allowedChannelPlugins`.

Each machine and each container needs its own data folder, on storage that no other one uses. Use `~/.simplex-mcp` in its own home folder, or set `SIMPLEX_MCP_HOME` in its own environment, not in the `env` of the shared settings. The service matches sessions and checks its lock by process IDs, and process IDs are only meaningful within one machine or container. Each data folder has its own Main group, whose link shows at the first session start there. To tell these groups apart in the app, set `SIMPLEX_MCP_MACHINE` in the environment of each machine or container: `SIMPLEX_MCP_MACHINE=laptop` names its Main group `Claude Control - laptop`.

### The Main group

At the first session start, Claude Code shows:

```
SimpleX MCP: scan this QR code with the SimpleX app and tap Join to supervise your agents in "Claude Control":
<QR code>
https://smp4.simplex.im/g#...
```

The first start downloads the SimpleX core library and creates the group, so the link can take a minute. If Claude Code ends before then, the service keeps starting, and the next session start shows the link.

Only you see this link: it never enters Claude's context or tool results. Scan the QR code, or paste the link into the SimpleX app, 7.1.0 or later, and tap Join. The group "Claude Control" appears, and Claude writes: `I'm Claude. Each Claude Code session has its own group, and you get its invitation here. /sessions lists the sessions; /join N joins the group of session N.`

- The first person who joins by the link becomes an owner, and the link is deleted. Until someone joins, the link stays the same across service restarts.
- Everyone in the Main group is trusted with all sessions, whatever their role there. They can join any session's group with `/join N`, without approval, as admins. There they can prompt the session and approve its actions.
- The group's welcome message says so: `Everyone in this group can join the groups of your Claude Code sessions, prompt Claude and approve what it does. Invite only people you trust with that.` When someone joins, Claude posts `NAME joined. They can join the group of any Claude Code session here, prompt Claude and approve its actions.`
- Claude sets the short description and the welcome message when it creates the group. Later it changes only the group's name and commands, so the texts and preferences that owners set stay.
- Owners can add people with a group link of their own or by inviting their contacts.
- Observers can't send messages in the Main group, so they can't use `/join N`.
- Owners of the Main group are invited to every session's group as owners. They get each invitation in the Main group.
- `/sessions` replies with one line per running session, as the first line of its message on the board below, and a last line `⚪ Not running: 5 · bio, 4 · notes, 2 · openclaw, 1 · first` that names every other session, newest first, cut to one message with the count of the rest. `/join N` sends you an invitation to the group of session N, as an admin, or as an owner if you own the Main group.
- Leaving the Main group, being removed from it, or getting another role there changes nothing in the session groups.
- When no owner remains, the service creates a new link. In a terminal, `npx -y @simplex-chat/mcp@VERSION link` prints it with a QR code. While the group has owners, the command names them instead.

After the first owner joins, Claude posts the board of sessions in the Main group, after its greeting: one message per running session, and a summary.

```
🟢 3 · simplex-chat: working
WebRTC device link architecture survey
I mapped how to move desktop–mobile linking onto WebRTC through the Haskell core. Next I need your answers to the four decisions on the page.
alice@example.com · week: 35% 2.3d · claude-opus-4-7 · effort high · goal set
```
```
🟠 4 · mcp-board: waiting for you, 2 approvals
bob@example.com · week: 61% 4.0d · claude-sonnet-4-5 · effort medium
```
```
⚪ 2 · webrtc: stopped
carol@example.com · claude-opus-4-7 · effort xhigh · goal failed
```
```
3 sessions 🟠 🟢 ⚪
```

- A session's message shows:
  - its state;
  - Claude Code's title of the conversation in bold, when it differs from the session's name;
  - Claude Code's latest recap;
  - while agents or workflows work, a line in small print such as
    `🤖 reviewer · tester · 2 agents working · 1 stalled since 10:15 UTC · ⚙️ review-changes Verify 3/8`,
    with the names of the working named agents and teammates, see [Named agents](#named-agents),
    and the time of the last step of the agent stalled longest;
  - in small print, as its last line:
    - the Claude account;
    - the account's weekly usage, as in the [last line of an answer](#model-effort-and-usage),
      from the newest report of the account's sessions;
    - the model;
    - the effort level;
    - the state of the group's goal, or whether the goal of Claude Code's own `/goal` is set, met or failed.

  The account is the email of the login in Claude Code's global config,
  `CLAUDE_CONFIG_DIR/.claude.json` or `~/.claude.json`.
  The goal, the recap and the title come from the session's transcript.
- The summary has the state of each session on the board, by number. Claude edits it after the sessions' messages and moves it to the end with them, so it stays the last message of the board; an invitation or a reply posted later follows it until the next change.
- A session is running while its Claude Code runs, or while cards wait for a decision in its group. Green is the state to keep:
  - `🟢 N · NAME: working`: Claude Code works on a turn, or the reminder of a goal follows an answer.
  - `🟠 N · NAME: goal blocked` or `goal paused`, with `, K approvals` while cards wait: the session's goal waits for your message, see [Goals](#goals).
  - `🟠 N · NAME: waiting for you, K approvals`: K cards wait in the session's group, for a decision in the chat, whatever Claude Code's state. A tool-use card answered in the terminal stays until the turn ends.
  - `⏱️ N · NAME: weekly limit until 2026-12-11 01:00 UTC`: Claude reached a usage limit,
    which resets at that time, whatever Claude Code's state.
    `weekly limit of 2 agents until …`: 2 of the session's agents reached usage limits, the earliest reset shown,
    unless Claude Code waits for you in its own window.
    The limit is named as in Claude Code: session, weekly, Opus, Sonnet, Fable or usage credit limit.
    The state ends at the reset, at Claude's next answer, or when those agents answer or end.
    Claude's answer to a request sent after an agent reached its session, weekly or usage credit limit
    also ends that limit: the account is no longer limited.
  - `⛔️ N · NAME: waiting for you in Claude Code`: Claude Code waits for an answer in its own window, such as a dialog, which the chat can't give.
  - `⚙️ N · NAME: working in the background`: Claude Code waits for the next prompt while a background command, or a monitor that Claude started with its Monitor tool, runs. The end of the command or the monitor starts a turn without a prompt.
  - `🤖 N · NAME: agents working`: Claude Code's turn has ended, and its agents still work. A turn that a teammate's message starts shows 🟢 from its first step in the session's group. The session shows 🟢 while its agents work, until Claude's next answer, after a turn ended by Esc or by an error, after a restart of the SimpleX service, and when an agent starts working while Claude Code is idle.
  - `🔴 N · NAME: idle`: Claude Code waits for the next prompt, and nothing runs.
  - `▶️ N · NAME: running`: Claude Code's state can't be read.
  - `⚪ N · NAME: stopped`: Claude Code of this session ended.
    Claude deletes the message 23 hours after its post or last move.
- The states are Claude Code's own: the plugin reads them from Claude Code's record of its process, `sessions/PID.json` in `CLAUDE_CONFIG_DIR` or `~/.claude`. Claude Code records a monitor of a WebSocket as `idle`, so the plugin shows working in the background itself while such a monitor that Claude started runs: from the end of Claude's Monitor tool until Claude's first answer after the monitor's end, as Claude Code lists the running monitors at each answer. A turn stopped with Esc or by an error has no answer, so after such a turn the state stays until Claude's next answer. A monitor started before a restart of the SimpleX service is not counted.
- Claude edits a message within 2 seconds of a change.
  A change into ⛔️, 🟠, ⏱️, 🔴 or ⚪, when Claude waits for you or for a reset, or the session stopped,
  moves the message to the end of the group, unread, and notifies.
  Once a message that is not of the board follows it, any edit moves it too,
  and 23 hours after its post or last move, Claude moves it also without a change.
  Otherwise the edit leaves it in place, so the board keeps its order.
  A moved message notifies at a change of its state, except between 🟢 and 🤖, which both mean working;
  the other edits are silent.
  SimpleX lets Claude edit a message within 30 hours after it was posted or last moved;
  when an edit is refused, Claude deletes the message for everyone and posts it again.
- When the service stops, Claude edits every message once more, with every session stopped.
- The group of each session shows the same details as its short description, and the latest recap as its description, which stays empty until Claude Code writes a recap.

To replace the owners, run `npx -y @simplex-chat/mcp@VERSION reset-owners` in a terminal. It replaces the Main group at once, without the owners' approval:

- The old Main group is deleted for all its members, and a new one is created. The session groups don't change: members who joined them from the old Main group keep their roles.
- In a terminal, the command prints the new link with a QR code. Run without a terminal, for example by Claude's tools, it shows no link and asks you to run `link` in a terminal.

VERSION is the plugin's version, as in `npx -y @simplex-chat/mcp@0.3.0 link`. The plugin's messages print these commands with the right version. The same command with a newer version would replace the plugin's service.

### Sessions and their groups

- Each session has a number, starting at 1, which is kept across service restarts. Its group is named `N · NAME`. NAME is the session's name from `claude -n NAME` or `/rename`, otherwise the project folder's name, otherwise `Claude Code`. A new name shows from the next session start.
- The group is created at the session start, and the Main group's owners are invited to it as owners. An owner who joins the Main group later is invited to the groups of the open sessions.
- The group's members are Claude, the Main group's owners, members who joined with `/join`, people whom members added directly, and `User`. People added directly get the role that the adding member set. `User` is a second profile of the service that posts your terminal prompts.
- Claude's profile has the peer type `agent`, so the app shows Claude with the agent placeholder. `User`'s profile has the peer type `human`, which the service sets at each start. In a session group that you joined while `User` had the peer type `agent`, as in 0.3.0, the new peer type reaches your app with `User`'s next post there, and the app shows `updated profile` from `User` once.
- Rights follow the member's role in the group, however they joined:

  | Role | Rights |
  |---|---|
  | owner, admin | prompts, the group's `/` commands, approvals of actions and tool use |
  | moderator, member, author | prompts; each of their `/` commands gets `Only admins and owners of this group can send / commands.` |
  | observer | none: the app can't send their messages |

  `User`'s messages are never prompts, commands or approvals.
- When someone joins or their role changes, Claude posts their rights. For an admin the post is `Bob is an admin and can send prompts to Claude and the group's commands, and approve tool use. You can change role to observer to stop it: /'observer #G ID'`, with the group's and the member's IDs. For a moderator, member or author it is `NAME is a ROLE and can send prompts to Claude; the group's commands and approvals need the role admin or owner.`, followed by the same command. The posts for an owner and for an observer have no command: `NAME is an owner and can send prompts to Claude and the group's commands, and approve tool use.` and `NAME is an observer and can't send messages.` Claude posts nothing for `User`.
- `/observer #G ID` makes that member an observer, and Claude replies `NAME is an observer and can't send messages.` Admins and owners can use it on a member whose role isn't above their own. Standing approvals that the observer gave, of all messages to a chat or all files from it, stop counting while they aren't an admin or owner, and count again if they become one. For a member who was invited and hasn't joined yet, Claude replies `No member ID in this group.` That member joins with the role of the invitation, which can be changed after the join.
- The group's description is Claude Code's latest recap of the session, empty until the first. Its short description shows the account, the model, the effort and the goal state, see [Model, effort and usage](#model-effort-and-usage).
- The group is created in the Flat layout, which SimpleX apps from v7.1.0 show. Each member can choose another layout for it in Group info › `Chat theme` › `Chat layout`, for their own app. The Main group is shown in each member's own layout.
- The group has the commands of the agent control chat of `serve` (see [What the owner sees](#what-the-owner-sees)), without a session prefix, such as `/approve 7`, `/receive @3 9` and `/leave #2`. It also has `/give CHAT N`, `/observer #G ID`, and `/approve N all` and `/revoke TOOL` for tools, see [Tool use](#tool-use), `/goal`, see [Goals](#goals), and `/login`, see [Sign-in](#sign-in). Its command menu adds `/goal`, "Set a goal for Claude", and `/login`, "Sign in to Claude", to the menu of the agent control chat.
- A chat belongs to the session that connected it, even when the other side accepts after `connect` returned. The tools of other sessions don't show it. Their `connect` to its address returns `The chat of LINK belongs to another session; an admin or owner of that session's group can give it to this session with /give.` For example, `/give @3 2` in the group of the session that owns chat @3 gives it to session 2.
- The Main group and the session groups belong to no session. The tools of every session don't show them: `send`, `receive`, `download` and `leave` return `No chat CHAT. list shows the agent's chats.`, and `connect` to one of them returns `The chat of LINK is the Main group or a session's group, not one of the agent's chats.`
- `/list` and `/revoke` also work in the group of a closed session. A `/revoke` sent while the service is stopped applies when the service starts again.
- `claude --resume` and `claude --continue` reopen a session with its group and chats. `/clear` keeps the session's group, because the service links the new session IDs of a Claude Code process to that process's session. A fork made with `claude --resume ID --fork-session` continues in the group of the resumed session. After `/resume` of another session inside a running one, prompts and answers go to the running session's group. A later `claude --resume` of that other session reopens its own group and chats.
- Claude posts `▶️ Claude Code started (process PID).` in small print when a Claude Code process starts to use the session's group, the first one and each later one, and `⏹️ Claude Code ended (process PID).` when that process ends, within about 10 seconds when its SimpleX server stops with it. When the server stopped earlier, as when it was disabled in `/mcp`, the ended line comes when the next process starts to use the group. A reconnection of the same process, a restart of the service and a process whose start time can't be read post neither.
- A session closes 10 minutes after its Claude Code session ends, once the expiry times of its actions have passed. The service stops 10 minutes after the last session closes. The next session start or tool call starts it again.
- A non-interactive run, `claude -p` or the Agent SDK, gets no session and no group. Its hooks post nothing, and its SimpleX tools return `This Claude Code run is not interactive, so it has no SimpleX group; the SimpleX tools work in interactive sessions.`
  - The plugin recognizes such a run by `CLAUDE_CODE_ENTRYPOINT`. Claude Code sets it to `sdk-cli` for `claude -p` and to `sdk-ts` or `sdk-py` for the Agent SDK. It also uses `CLAUDE_CODE_SESSION_ATTENDED`, which Claude Code sets to `0` for the hooks of a run nobody attends.
  - A `claude -p` run started from a session of the VS Code extension or the desktop app keeps that session's entrypoint, and its MCP server gets that session's attended value. For such a run, the SessionStart hook marks its Claude Code process, and the service refuses that process's session server when it registers within 10 seconds. Its tools then return the same text.

### Prompts and answers

With the channel, a message from a member of a session's group, other than `User`, is a prompt to the running session, like one typed in the terminal.

- A file attached to the message is saved without approval to `_sessions/<session ID>/files/group/` in the data folder, and Claude gets its path. When the file fails or doesn't arrive within 10 minutes, Claude replies `The file of this message was not received: ERROR`, and the session gets the text.
- When you reply to a message, Claude gets your text after a line `> ` with the quoted message: its type when it is not a text (link, image, video, voice, file, report or chat), such as `> image: IMG_2041.jpg` or `> video`, and the first line of its text, up to 200 characters, with `…` when it continues. The quote of Claude's answer leaves out its line with the turn's usage. Claude also gets the quoted message's ID and sender.
- When you react to a message, Claude gets your emoji as a reply to that message: after its quote line, with its ID and sender, as for a reply. Claude gets the eight emoji of the apps: 👍 👎 😀 😂 😢 ❤ 🚀 ✅. To any other reaction, Claude replies `This reaction is not supported.` once for each member and message, and the session gets nothing. A video or a voice message without text is quoted with its file name, such as `> video: ride.mp4`. Claude answers as for any prompt, with the reacted message in place of the prompt. A reaction is never a command or an approval: a 👍 on a card leaves the card pending. Reactions of observers, a removed reaction and reactions in the Main group reach no session. Owners turn reactions off with the group's preference "Message reactions".
- When you edit a prompt, Claude gets the new text as a new prompt with the same ID, marked edited, and takes it in place of the earlier text. Only an edit of one of the newest 100 prompts since the service started reaches Claude, and only when its text changed. An edit into a `/` command or a `/goal` message reaches neither the commands nor Claude, except an edit of the goal's own message, see [Goals](#goals).
- When you delete for everyone your newest prompt since the service started, Claude stops using it.
  The group shows it marked deleted, or removed when the preference "Delete for everyone" is on.
  - Not read yet, as while Claude works on an earlier prompt: Claude Code drops it, so Claude never reads it.
    Nothing is posted for it.
  - Claude works on it: Claude Code stops the turn at once, as Esc does.
    Background agents and commands keep running.
    Then Claude says what it stopped.
  - Answered: Claude says in short that it will not use it.

  These change nothing for Claude:
  - deleting an older prompt;
  - deleting it for yourself;
  - a moderation by another member;
  - a deletion while the session's Claude Code doesn't run.

  A prompt you delete before it reaches the session is not passed.

  The plugin's hooks module `hooks/plugin.ts` drops and stops the prompts. It runs:
  - in Claude Code 2.1.286 or later, while its rollout of hooks modules is on, as it is by default;
  - in 2.1.275 to 2.1.285, only with `CLAUDE_CODE_ENABLE_FUNCTION_HOOKS=1`
    or Claude Code's early access to hooks modules.

  Where managed settings allow only the organization's hooks modules (`allowManagedModsOnly`), they must:
  - enable the plugin from a local marketplace they declare;
  - or list it in `prependPlugins` or `appendPlugins`.

  Without the hooks module, Claude is only told.
  Where an app passes prompts to Claude Code as stream-json,
  the note of a deletion can be lost when Claude Code joins it with a prompt you deleted.
- A message you type in live mode reaches Claude once, when you send it, not at its first words. When your app closes before you send it, Claude gets its last text before your next message.
- Prompts reach the session in the order they were sent. A later prompt waits for the file of an earlier one.
- Every message from a member who can send is a prompt, including one that starts with `!`. Only one-line messages that start with `/`, `/goal` messages of any length and the code of a sign-in are not prompts, see below, [Goals](#goals) and [Sign-in](#sign-in). Claude Code runs no command from a prompt. Claude gets the text, and runs shell commands only as tool use, such as Bash, under Claude Code's permissions, see [Tool use](#tool-use).
- A one-line message that starts with `/` is a command of the group, such as `/approve 5` or `/list`. From an admin or owner, an unknown command gets `Unknown command.` From a moderator, member or author, any such message gets `Only admins and owners of this group can send / commands.`, and it reaches neither the commands nor Claude.
- While the service runs and the session's Claude Code doesn't, Claude replies `Session N is not running.` It also replies so when Claude Code ends while a prompt's file arrives. For 30 seconds after the service starts, a prompt waits for its session to attach again, so a prompt sent while the service was stopped still arrives.
- When a prompt that a person typed, or a prompt from the group, starts a turn, Claude posts an empty live message at once: the apps show it under the LIVE header, with typing dots. It replies to the prompt when the prompt came from the group and other messages came after it; a prompt that is still the group's last message gets no reply, since the turn's messages follow it. The turn's first post fills it: the first line of Claude's text, a step, or the answer. If someone deletes the empty message, that post comes as a new message. A prompt that Claude Code adds to the running turn, a `/` command and Claude Code's own prompts get no such message.
- Claude's text appears live as Claude writes it, also its remarks between steps, which the terminal shows. Each text of Claude, from its first line, is a live message that grows by whole lines, updated at most every 3 seconds. When Claude ends a text, its live message shows the whole text, and it is completed without an edited mark: with the answer's line at the end of the turn, or without it at Claude's next step or text, or 10 seconds later. A text longer than one message continues in a new live message.
- Claude is asked, in the plugin's instructions, to write the language after the opening backticks of each code block, as ```` ```sh ```` or ```` ```haskell ````, and ```` ```text ```` for output and other text that is not code.
- Claude's final answer of a turn is its last text. When Claude Code streams no text, as in versions without the MessageDisplay hook, Claude posts the answer at the end of the turn, in the turn's empty live message when no other post filled it. When the turn's prompt came from the group, the answer replies to it, even when the next prompt arrives while Claude answers; an answer posted as a new message, and the note that replaces it when a group preference refuses it, reply to it only when other messages came after it, as the empty live message does. Claude Code can add a prompt that arrives during a turn to that turn. Then an answer posted as a new message replies to the last message from the group added to the turn.
- The last message of a non-blank answer ends with a line in small print with the turn's usage, such as `Done in 2 min 51 s · 16K output tokens · 673K tokens in context`, see [Model, effort and usage](#model-effort-and-usage). A refused answer gets the line at the end of the text that names the preference. The line adds no message, so the chat list keeps showing the answer. After a blank answer, the line fills the turn's empty live message, and that edit alerts as an answer does. A turn that ends without an answer, as after an interruption or an error, gets no line: its live texts are completed as they are, and its empty live message gets `⏹️ Stopped` at the end of a later turn, or when the session ends. A text or an empty live message still live 23 hours after it was sent is completed the same way, because SimpleX allows edits of a message for 24 hours.
- Claude's replies to a prompt, its answer included, are posted without the quote when the prompt was deleted or the quote makes the message too large. An answer is also posted without the quote when the quote leaves no room for its first character.
- While the plugin is enabled, Claude Code shows Claude's text in the terminal by whole lines, after the plugin's MessageDisplay hook passes each batch of lines to the service, about 0.1 s later.
- `User` posts only the prompts a person typed, also one typed while Claude works. `User` skips commands such as `/compact`, empty prompts such as one with images only, and prompts made only of the plugin's `<channel source="plugin:simplex:simplex" ...>` tags. `User`'s posts are never commands of the group, even a part that starts with `/`.
- Claude posts one line in small print for each of Claude Code's own prompts, without a quote, so it reads apart from the prompts of people. A `!` in it is shown as `ǃ`, because `!` would end the small print. The line starts with an emoji for the prompt's kind:
  - a notification of a background task, a subagent, a workflow or a monitor: its summary, such as `✅ Background command "Build" completed (exit code 0)`, and the first line of its event, when it has one, such as `📡 Monitor event: "Builds": serverpg exit 0`. The emoji is ✅ for a task that completed, ❌ for one that failed and ⏹️ for one that was stopped or killed. A notification without a status gets 📡 when it has an event, as a monitor event or the end of an artifact watch, and 🔔 otherwise. A notification in plain text, such as `3 background agents were stopped by the user: ...`, gets 🔔 and its first line;
  - a message of another Claude session: `✉️ Message from NAME: ` and its first line;
  - the report of a subagent: `📋 Report from subagent NAME: ` and its first line;
  - a scheduled prompt: `⏰ Scheduled prompt: ` and its first line;
  - an automatic prompt, such as the one after a usage limit resets: `🔄 Automatic prompt: ` and its first line;
  - another kind: `⚙️ Claude Code: ` and its first line.

  A line over 200 characters is cut there and ends with `…`.
  Prompts typed in the terminal and channel prompts get no line.
  Neither do the messages and reports of named agents and teammates, which are posted in full,
  see [Named agents](#named-agents).
  When one of Claude Code's own prompts starts a turn, Claude's answer to it is posted without a quote.
- When Claude Code summarises the session's conversation, Claude posts one line without a quote, once the summary has replaced the conversation. A summary made by Claude Code at the context limit or in an idle session gets `⚙️ Context summarised automatically: 968K → 35K tokens`, and one after `/compact` or "Summarize from here" gets `⚙️ Context summarised on request: 399K → 25K tokens`. The numbers are the size of the context before and after the summary. The summary of a subagent's conversation posts nothing. Claude Code writes a summary made during a turn to the transcript with its next request, so the line can follow such a summary by a few seconds. It writes the summary of `/compact` and of an idle session at once.
- Claude posts one line for each step of its work, a tool use of the main conversation, when the step ends:
  - Bash: `💻 ` and the command's description, or its first line without one, such as `💻 Run the tests`;
  - Read, Edit, NotebookEdit and Write: `📖 Read PATH`, `✏️ Edit PATH` for a file or a notebook, and `✏️ Write PATH`, with PATH relative to the session's folder when it is inside it;
  - Grep and Glob: `🔍 Grep PATTERN in PATH` and `🔍 Glob PATTERN in PATH`, with PATH as for Read, and without ` in PATH` when the search has no path;
  - WebFetch and WebSearch: `🌐 Fetch URL` and `🔍 Search QUERY`;
  - SendMessage to an agent: `→ @reviewer: ` and the message's summary, or its first line;
  - another tool: `🔧 TOOL`, and `: ` with the first of its description, query, URL, file path, path, pattern and command that is not blank. A tool whose name has `search`, such as ToolSearch or an MCP tool `search_threads`, gets `🔍` in place of `🔧`.

  The whole line is in small print, with the step's duration,
  after ❌ for a failure or ⏹️ for an interruption, such as `!- 💻 Run the tests 2.0 s!`.
  A step still running 10 seconds after its start is posted then, as a live message,
  and Claude completes it when the step ends.
  A `!` in the text of a step is shown as `ǃ`, which looks the same, because `!` would end the small print.
  Claude Code reports the end of the Monitor tool, and of a command or an agent run in the background,
  when it is started.
  Its line ends with `(in background)`, such as `!- 💻 Run the tests (in background)!`,
  and its completion is posted later as the line of its notification.
  The completed line has no edited mark.
  A line still live 23 hours after its start is completed without an outcome,
  because SimpleX allows edits of a message for 24 hours; the step's later end is posted as a new line.
  The text of a step is cut at 200 characters.
  Tool uses of this plugin get no line, and the starts of subagents and workflows get their own messages, below.
  A step refused at approval has no end; its line is posted or completed without an outcome:
  - when the turn ends;
  - when a prompt starts the next turn;
  - when the session ends.
- Each subagent and each workflow has one live message, silent, edited when its state changes:

  ```
  🤖 Explore · find the suspend callers
  since 10:12 UTC
  ```
  Each line is in small print, with `!` shown as `ǃ`, as in the lines of steps.
  The message is edited when its state changes and after each answer of Claude, and shows the counts of that edit.
  While the agent works, the message shows the time of its start and its last step at that edit,
  and its steps and tokens unless they are 0,
  such as `14 steps · 38.2k tokens · since 10:12 UTC · last: 📖 Read SuspendChat.swift`.
  A subagent with no step for 2 minutes, or 10 minutes while a step runs,
  shows `⚠️ no step since 10:13 UTC · last: 💻 cabal build` in place of its start time.
  When it ends, the message is completed with its time, steps and tokens and the first line of its result,
  such as `🤖 Explore · find the suspend callers · ✅ 2:40 · 22 steps · 61.5k tokens`,
  with ❌ for a failure and ⏹️ for a stop.
  A workflow shows its start, `⚙️ review-changes · since 10:12 UTC`, while the board shows its last phase.
  It ends with its phases, done agents of all started:
  `⚙️ review-changes · ✅ 6:30 · Review 4/4 · Verify 8/8 · 412k tokens`.
  The notification of a finished subagent or workflow gets no line, because its message shows the end.
  Tokens are those of the agent's latest request, as the terminal shows them, read from its transcript every 2 seconds.
  The agents of a workflow and Claude Code's internal agents get no message of their own.
  Named agents and teammates are shown by name, see [Named agents](#named-agents).
  While only the messages of agents and workflows follow a message, its edits leave it in place,
  so they keep their order at the end of the chat.
  Once another message follows it, an edit moves it to the end of the chat, unread and silent.
  After each answer of Claude, the messages of working and stalled agents and of running workflows move below it,
  unread and silent, with their current counts; an idle teammate's message stays in place.
  Live messages still live when the session ends are completed with ⏹️.
- Claude marks the turn's empty live message, its texts and answers, the lines of steps, and the lines of Claude Code's own prompts, of summaries of the context and of model and effort switches as silent. The answer's last message, with its line, is important, so a turn alerts once, at its end. When the line completes a live message or the turn's empty live message, the edit marks it important; SimpleX apps alert for such an edit once they support it. Whatever leaves Claude stopped until a person acts is important too: cards that wait for a decision, the lines of a stop or a wait of Claude Code, the end of its process when no new one follows, and `Session N is not running.` A card's edit at its decision makes it normal. A SimpleX app that supports silent messages shows them without an alert; other apps alert for them as for any message.
- A text too long for one message is posted as several messages, each as long as a message can be, measured as for `send`. The first part of an answer carries the quote. A part without a quote holds up to 14,962 Latin, 7,481 Cyrillic or 4,987 CJK characters. A prompt or an answer over 250,000 characters is cut there and ends with `…`.
- The `reply` tool sends a message or a file to the group at once, without approval, with its text as the caption of a file, under the file rules of `send`. It returns the message as `item`. A caption too long for a message with the file's preview is refused with `text: too long for a message with this TYPE; shorten it.`
- The `search` tool finds the messages of a chat whose text contains a given text, ignoring the case of Latin letters, also those from before Claude's context was summarised, and returns the newest ones, 20 unless Claude asks for up to 100, with their item, sender, time and first line. It looks through the newest 1000 matches, events and deleted messages included. When the message is not among them, as behind Claude's own lines of steps that match, Claude searches again with `before`, the item of the oldest message returned, and gets older matches. Without a chat, it searches the session's group. With `reply_to`, the message of `reply` replies to one of them, so you can tap its quote to go to it. Ask Claude where an earlier message is, as "where did you post the build log?", and Claude replies "here" to that message. `search` reads only the chats Claude can read with `receive`, needs no approval and marks nothing read.

### Goals

With a goal, Claude works towards a stated end turn after turn, without a prompt for each step. Admins and owners of a session's group set it with `/goal`, on one line or more:

```
alice: /goal Finish step 4 of plans/roadmap.md, then step 5.
```

- Claude reacts with ✅, gets the message as a prompt and starts. While the group's preference "Message reactions" is off, Claude replies `✅ Goal set` in small print instead.
- After each answer, Claude posts `↻ goal reminder` in small print, silent, as a reply to the goal's message, and Claude Code gets the reminder as a prompt that quotes the goal. The first reminder after a summary of the context, `/clear` or `/resume` also has the goal's whole text.
- Claude reports with the plugin's tool `goal`: `completed`, `blocked` when it can't continue until someone answers, or `failed`, with an optional reason. After the answer of that turn, Claude posts `goal completed`, `goal blocked` or `goal failed`, with `: ` and the reason, in small print with an alert, as a reply to the goal's message, and sends no reminder.
- A completed or failed goal ends: later answers get no reminder. A blocked goal gets reminders again after your next message, reply, reaction or edit in the group, or a prompt typed in the terminal; Claude posts `▶️ Goal resumed`.
- After three answers in a row to reminders without a tool use, Claude pauses the goal with `⏸️ Goal paused: 3 turns without a tool use. Send a message here to continue.`, with an alert. A turn with a tool use starts the count again, and a message resumes the goal.
- No reminder is sent:
  - while agents or workflows work, an idle teammate aside;
  - after a turn that ends in an error;
  - after a turn without an answer, as after Esc.

  While Claude Code's own goal is set, the reminder is kept, and Claude sends it after the end of that goal.
  While a background command, or a monitor that Claude started with its Monitor tool, runs,
  the board shows `⚙️ working in the background`, and the reminder waits.
  It is sent as a check-in, which asks Claude to check the command.
  The check-ins come after 30 minutes, then after 1 hour, then every 2 hours.
  When the command or the monitor ends, Claude Code starts a turn with its result, and the reminder follows that answer.
- `/goal` alone replies with the goal's state as a reply to the goal's message, such as `goal active · 2 h 4 min · 9 turns`, or `No goal set`. `/goal clear` clears the goal, with ✅, or `✅ Goal cleared` while reactions are off; `stop`, `off`, `reset`, `none` and `cancel` work as `clear`.
- A new `/goal TEXT` replaces the goal. An edit of the goal's message into another `/goal TEXT` changes the goal, with `✅ Goal set` as a reply to it; an edit into other text, or its deletion, clears the goal with `✅ Goal cleared`.
- `/goal TEXT` is refused with `A goal is limited to 4000 characters (got N).`, with `Session N is not running.` while Claude Code doesn't run, and every `/goal` with `Claude Code's own goal is set; clear it in its terminal with /goal clear.` while the goal of Claude Code's own `/goal` is set in the terminal.
- The goal is kept in the group across restarts of the service and of Claude Code; after a restart, no turn starts by itself. On the board, a blocked or paused goal shows `🟠 N · NAME: goal blocked` or `goal paused`, and otherwise the session's details show `goal active`, `goal completed` or `goal failed`.

### Sign-in

Owners of a session's group sign Claude Code in to another account with `/login`, as after a usage limit:

```
alice:  /login
Claude: 🔑 Sign in, then paste the code here.
        All sessions of `~/.claude` switch, 2 and 5 too.
alice:  (the code that claude.ai shows after the sign-in)
Claude: ✅ Signed in as alice@example.com.
```

- The plugin runs Claude Code's `claude auth login` for the session's config folder, `CLAUDE_CONFIG_DIR` or `~/.claude`. `claude` must be on the PATH of the SimpleX service.
- Every Claude Code session of that folder uses the new account from its next request; the reply names the running sessions of the folder.
- Open the link on your phone and sign in; no browser opens on the computer.
- Only the owner who sent `/login` can paste the code, in that group. Claude moderates the code's message at once. It is marked deleted, but its text stays in the chat databases and is passed to Claude in the quote of a reply to it. The code is useless without the sign-in's own process, which uses it at once.
- The link's message turns into the result and moves to the end: signed in, Claude Code's refusal of the code, `⏹️ Sign-in timed out.` after 10 minutes without a code, or `⏹️ Replaced by a newer /login.`
- One sign-in runs at a time. While a code is checked, `/login` gets `Another sign-in is finishing.` Admins get `Only owners can use /login.`
- A session showing Claude Code's usage menu still waits until Esc closes it in its terminal.

### Named agents

Claude can start an agent with a name, such as a background agent `reviewer`, or the teammates of an agent team.
Each has a live message, as a subagent has, with its name:

```
🤖 @reviewer · Review the diff
14 steps · 38.2k tokens · since 10:12 UTC · last: 📖 Read src/hub.ts
```

What the agent says is posted in full, as `@reviewer: The diff is fine…` with the name in bold, silent:
- its messages to all teammates;
- its report;
- the result of each of its turns, or its last message to Claude without a result.

A result that repeats the agent's last message is not posted again.
A message to another named agent is one line in small print: `@reviewer → @tester: check the edge cases`.

How an agent's message shows its state:
- A teammate waits between its turns.
  Its message shows `idle since 10:15 UTC · 14 steps · 38.2k tokens`, edited in place.
  It works again at its next message.
- A named background agent ends with ✅ and its result.
- A teammate that stops at an API error other than a usage limit ends with ❌ and the error.
- At a usage limit, a teammate waits, and Claude posts the alert of [When Claude Code waits](#when-claude-code-waits).
- A teammate stopped in the terminal shows idle, as one interrupted with Esc does.
  Claude Code gives the plugin no other sign of it.
- A message that resumes a finished agent posts a new message for it, as for a subagent.
- After a restart of the service, or 23 hours after its message, the agent's next event posts a new message.

The board names the working agents: `🤖 reviewer · tester · 2 agents working`.
The other subagents and the agents of workflows are counted.
An idle teammate is left out.

To write to agents, start your message with their names, such as `@reviewer what about Android?`,
or reply to one of their messages.
Your message reaches Claude, as any message does.
Claude sends it on to the agents, shown as the step `→ @reviewer: …`.
When a name looks misspelt, Claude asks.

### Group preferences

Owners set the group's preferences in the app, and SimpleX enforces them. Claude never overwrites them: it changes only the group's name, short description, description and commands, starting from the profile in the chat database.

- While "Files and media" is off, `reply` returns `Files and media are off in the group of this session; its owners can turn them on in the group's preferences.` The cards of sends and downloads of images and videos are posted as text, without the preview, and the sends and downloads still work. `/forward` gets `Action N: Files and media are off in the group of this session; its owners can turn them on in the group's preferences.`
- When another preference refuses one of Claude's posts, Claude posts a text that names it instead:
  - For an answer with a SimpleX link: `Claude's answer was not posted: SimpleX links are off in the group of this session; its owners can turn them on in the group's preferences.`
  - For the line of one of Claude Code's own prompts or of a step: `Claude's note was not posted: ...`
  - For a text of Claude: `Claude's text was not posted: ...`, once for the text. Its live message keeps the text posted last. When the text is the answer, the answer is not posted again.
  - When the refused post would fill the turn's empty live message, the text that names the preference fills it.
  - For a terminal prompt: `User's prompt was not posted: SimpleX links are not allowed for User in the group of this session; its owners can allow them in the group's preferences.` This also happens while the preference allows SimpleX links only for roles above `User`'s role, which is member unless the owners change it.
  - For a card that waits for approval, or for `/forward` of a voice message: `Action N: ...`. The action then fails.
  - `reply` returns the same text without the prefix `Claude's answer was not posted: `.
- After an action is decided, the text names the outcome and the card, and the action stays as it was:
  - The card of an action performed in mode `host` or under a standing approval is posted after the action. When that post is refused, Claude posts `Action N was performed; its card was not posted: ...` or `Action N failed; its card was not posted: ...`.
  - When the edit of a card with its outcome is refused, Claude posts `Action N was performed; its card was not updated: ...`, with `failed`, `was rejected`, `expired` or `ended` in place of `was performed`.
  - A card posted or edited when the service stops gets `Action N: ...`.

### Tool use

With the channel, Claude Code's permission prompts, such as the one before a Bash command, are also posted in the session's group:

```
Claude: I want to use `Bash`: `List files`
        `ls -la`
        /approve 5, /approve 5 all or /reject 5
```

`/approve 5` allows the tool use, and `/reject 5` denies it. The dialog in the terminal stays open, and the first answer, in the terminal or in the group, applies. A card that is still pending gets `Ended.` when its turn ends, when a prompt starts the next turn, or when the session ends. A prompt that Claude Code adds to the running turn leaves the card pending. The preview of the tool's input is shortened to fit the card.

The plugin's PermissionRequest hook posts the prompts that the channel doesn't relay, with the same commands:

- A prompt of a subagent or a teammate: ``Subagent `reviewer` asks to use `Bash`: `Run the unit tests` ``. Claude Code shows its dialog in the terminal only after the card ends without a decision. The card stays pending until its decision or its expiry.
- A prompt of the main conversation that the channel doesn't relay, as without the channel: the card follows 3 seconds after the dialog.
- A prompt of the `Artifact` tool, or of WebFetch for a claude.ai artifact, which Claude Code shows only in its terminal:

  ```
  Claude: I want to use `Artifact`, and Claude Code takes its approval only in its terminal:
          `action: read`
          `url: https://claude.ai/artifact/…`
          Approve it there, or /reject 13 here.
  ```

  `/reject 13` denies it, and the dialog closes. Claude Code takes the approval of reading a public artifact from outside your organization only from the terminal. In a subagent, such a prompt gets no card.

Claude's questions, plans and the links that MCP servers ask you to open get cards too:

```
Claude: ❓ Which library should we use for dates?
        1. date-fns: Small modular functions /answer 14 1
        2. Luxon: Immutable time zones /answer 14 2
        Reply to this message to answer in your own words, or /reject 14.
```

- A question: `/answer 14 1` answers it with the option. Several questions, or a question of several choices, list the options without commands. Reply to the card to answer every question with your text. `/reject 14` declines to answer. The terminal shows the question too, and the first answer applies.
- A plan: Claude posts the plan, then `📋 Claude Code asks to approve this plan.` as a reply to it. `/approve 15` starts the work, a reply to the card keeps Claude planning with your text, and `/reject 15` rejects the plan.
- A link: ``🔗 MCP server `tracker` asks you to open: URL``. Open it from the card, then `/approve 16`, or `/reject 16` to decline. Claude Code shows the link in the terminal only after the card ends without a decision.

A reply of a member who is not an admin or owner is a prompt, as is a reply to a card that is no longer pending. A form of an MCP server and the questions and plans of subagents get no card.

### When Claude Code waits

Claude posts a line when Claude Code stops or waits for something the group can't answer:

```
Claude: ⛔ Claude Code stopped: You've hit your weekly limit · resets Nov 18, 3am (UTC)
        Send a message after the reset, or after more usage or /login.
        Press Esc in its terminal to close the usage menu first.
```

| When | Line |
|---|---|
| A turn ends at a usage limit | `⛔ Claude Code stopped: TEXT` with `Send a message after the reset, or after more usage or /login.` "more usage" links to `claude.ai/settings/usage`, or to `claude.ai/admin-settings/usage` for Team and Enterprise accounts. When Claude Code continues by itself at a reset within 24 hours, the line says so. When Claude Code opens its usage menu, the line asks for Esc in the terminal: the menu holds the group's messages until then. |
| A turn ends at a refused login | `⛔ Claude Code stopped: TEXT` with `Send /login, then a message here.`, see [Sign-in](#sign-in). |
| A turn ends at another API error | `⛔ Claude Code stopped: TEXT` with `Send a message here to try again.` |
| A subagent or a workflow stops at a usage limit | `⛔ Agent "Plan the switch" stopped: You've hit your weekly limit · resets Nov 28, 1am (UTC)`, in small print, alerting as the session's own stop line does, also when the agent's own message shows its end with ❌. |
| A teammate of an agent team stops at a usage limit, or fails without an API error | `⛔ Teammate "wasm-sandbox" stopped: You've hit your weekly limit · resets Nov 28, 1am (UTC)`, in small print, alerting as the session's own stop line does, with Claude Code's reason. |
| The limit has reset, and Claude Code waits for a key | `🔄 The usage limit has reset. Send a message here to continue.` |
| The automatic continue is turned off | `⛔ Claude Code will not continue by itself after the usage limit. Send a message here when the limit has reset.` |
| A dialog without a card waits in the terminal, such as a prompt for you only, a form of an MCP server, a sandboxed command's network access or `Session paused` | `⏸️ Claude Code waits in its terminal: MESSAGE`, with Claude Code's notification text. It comes about 6 seconds after the dialog, and not when a card was posted in the 30 seconds before. |

A teammate that stops at another API error shows the error in its own message, see [Named agents](#named-agents).
The message of a teammate that fails without an API error ends with ❌, beside the line above.

The same stop line is posted once until an answer or your next prompt, and again when other messages came after it, such as a scheduled prompt's line. The service log, `service.log`, has a line for each stop and each wait of Claude Code, with the time and whether its line was posted. Dialogs at the start, such as the workspace trust, and menus opened in the terminal, such as `/model`, post nothing.

To keep tool prompts from waiting in the terminal at all, set `permissions.denyInsteadOfPrompting` to `true` in your user settings, `~/.claude/settings.json`; a repository's settings can't set it. Claude Code 2.1.319 or later then denies a tool use that would wait for a prompt, unless a card in the group allows it first: the plugin's hook holds the prompt for its card. The cost: Claude Code leaves out Claude's questions and plan mode, denies prompts that only you can answer, and denies a tool use whose card ends without a decision.

`/approve 5 all` allows the tool use and approves its tool for the rest of the session. Claude replies `` Approved `Bash` for the rest of this session by Alice. /revoke Bash ``.

- Later uses of the tool run without a card and without the dialog in the terminal. Each use in the main conversation still has its line in the group.
- Claude Code still asks where its own rules require it: for a matching ask rule, a write to a protected path such as `.git`, `.claude` or `.bashrc`, in plan mode, and when the classifier of auto mode asks. Such a use gets a card with the line `` `Bash` is approved for this session, and Claude Code still asks for this use. ``, and no `all` command. With Claude Code before 2.1.299, an approved tool also runs writes in plan mode.
- The approval covers the uses of subagents too. Other pending cards of the tool stay pending.
- It counts while the member who gave it is an admin or owner of the group, and counts again if they become one again.
- `/list` shows it after the chats, as `` `Bash`  approved for this session by Alice ``. `/revoke Bash` ends it with `` Uses of `Bash` need approval again. ``
- It holds for the Claude Code process of the session, also after that process attaches to the service again. It is dropped when another Claude Code process opens the session, when the session closes, and when the service restarts. The service tells processes apart by their ID and their start time, read on Linux, macOS and Windows. When the start time can't be read, the approval also ends when the same process opens the session again, as after a failed call. Then two Claude Code processes can have the session open, and only the one that opened it last gets the approvals. It also ends when the session's group is lost: when the group is deleted, or Claude is removed from it or is no longer its owner. The terminal shows nothing at the approval, and Claude Code's `/permissions` doesn't list it, because the plugin keeps it.
- `/approve N all` of another kind of action gets `Action N is not a tool use.`
- While the plugin's MCP server is not connected, as when it is disabled in `/mcp`, left out by `--strict-mcp-config` or failed to start, Claude Code reports the PreToolUse hook error `MCP server 'plugin:simplex:simplex' not connected` at each tool use, and the tool use goes on as without the plugin.

### Model, effort and usage

The short description of a session's group shows `ACCOUNT · MODEL · effort LEVEL · goal STATE`, the parts known so far. ACCOUNT is the email of the Claude login in Claude Code's global config, re-read when the file changes, so a `/login` shows within seconds. STATE is that of the group's goal, `set`, `completed` or `failed` (see [Goals](#goals)); while the group has none, or while Claude Code's own goal is set, it is `set`, `met` or `failed` from the goal entries of the transcript, and it is left out without a goal or after `/goal clear`. The description is the latest recap that Claude Code wrote in the transcript; both are updated together, so a description an owner wrote is replaced at the next change. Each update shows `updated group profile` in the group, so after an update the next one waits for a minute and then shows the values of that time. The model is updated at the session start when Claude Code passes it, at each model change, and at the end of each turn from the model of the answer in the session's transcript. So the model shows from the first answer, also in a resumed session. An answer's model that is the shown model without `[1m]` keeps the shown model, because the transcript names the 1M context variant without that suffix. The effort level is updated at each tool step, at the end of each turn, and with the [status line](#status-line). Without the status line, a turn that runs at its own level, as after `ultrathink` in the prompt, shows that level until a later turn reports another. Once the status line reports in a session, the effort level comes only from the status line, which reports the session's level. Changes made in the terminal, or from the Claude app by Remote Control, show the same way.
When the SimpleX service stops, it sets the values that wait for the minute at once.

When the model switches, Claude posts `Model changed to MODEL` in small print. When a known effort level changes, Claude posts `Effort changed to LEVEL`. The first model and the first effort level of a session get no line. Both lines are silent.

The last line of each answer shows the turn's usage, from the session's transcript, and the machine's free memory and disk, in small print:

```
Done in 2 min 51 s · 16K output tokens · 673K tokens in context · week: 35% 2.3d · RAM 12 GB free · disk 7.3 GB free
```

- The time runs from the turn's first entry in the transcript to the answer.
- The output tokens are those of the turn's responses, thinking included, without subagents.
- The tokens in context are the input, cache writes and cache reads of the turn's last response.
- `week` is the plan's weekly usage and the days passed of its week.
  At `35% 2.3d`, you use it a little faster than the week passes.
  It is left out after the week resets, until a new report.
- The plugin's hooks module sends it each time it moves a whole point, and again after a restart of the SimpleX service.
  It sends it through the tool `session_measure` of the plugin's MCP server, which Claude never needs to call.
  The [status line](#status-line) sends it too.
- The hooks module runs:
  - in Claude Code 2.1.286 or later;
  - in 2.1.275 to 2.1.285, only with `CLAUDE_CODE_ENABLE_FUNCTION_HOOKS=1`
    or Claude Code's early access to hooks modules.

  Where it doesn't run, the status line still sends the usage:
  - in earlier versions;
  - when managed settings allow only the organization's hooks modules (`allowManagedModsOnly`);
  - when Claude Code holds back the hooks modules you installed.
- The summary of the [board](#the-main-group) shows it for each account.
- Token counts are shortened as in the line of a summary of the context: `861`, `1.6K`, `16K`, `673K`, `1.2M`.
- `RAM` is the memory available to processes on the machine of the SimpleX service, within the limit of its container. `disk` is the free space of the volume with the plugin's data folder, `~/.simplex-mcp` or `SIMPLEX_MCP_HOME`. The service reads them when the answer ends, without the status line.
- Sizes are in decimal units, rounded down: `850 MB`, `7.3 GB`, `12 GB`, `1.2 TB`.
  A part ends with ❗️ when less than 5% of the memory or less than 5 GB of disk is free, such as `disk 3.4 GB free❗️`.
  The usage gets ❗️ at 95% or more of the weekly limit, such as `week: 96%❗️ 6.1d`.
- When the transcript has no usage of the turn, as for a turn over 64 MB or a Claude Code version without prompt IDs, the line shows the time from the turn's prompt to its end, such as `Done in 2 min 14 s`, or only `Done` when the start of the turn is not known.

#### Status line

Claude Code passes the plan's usage to the plugin's hooks module and to the status line command of your settings.
A plugin can't set that command.
To see the usage in the terminal, and to send it where the hooks module doesn't run,
set the plugin's status line command in `~/.claude/settings.json`:

```json
{
  "statusLine": {
    "type": "command",
    "command": "node \"${SIMPLEX_MCP_HOME:-$HOME/.simplex-mcp}/status-line.js\""
  }
}
```

- The shell expands the command to the plugin's data folder of each machine or container, so one setting serves all of them when they share `~/.claude`.
- The service writes `status-line.js` there at each start, pointing to its own version, so the setting stays the same across updates.
- Claude Code shows the status line in the terminal, such as `Opus 5.5 · effort xhigh · 67% context · 5 h: 34% · week: 61% · RAM 12 GB free · disk 7.3 GB free`: the model, the effort level, the share of the context window in use and the plan's usage, each when Claude Code passes it, and the machine's memory and disk.
- The memory and the disk are those of the answer's last line, read by the command on the machine of Claude Code.
- The command also sends the effort level and the plan's usage to the service, so an effort change shows at once. It waits at most 1 second for the service, and starts none.
- The setting replaces a status line command of your own. On Windows, it needs Git Bash as the shell of commands.
- Claude Code runs `status-line.js` of the data folder also when no service could start there, so the data folder, `~/.simplex-mcp` or `SIMPLEX_MCP_HOME`, must be writable only by you.

### Options

Set in `/plugin` > Installed > simplex > Configure options:

| Option | Default | Values | Effect |
|---|---|---|---|
| `main_group` | `Claude Control` | a valid SimpleX display name | The name of the Main group. With `SIMPLEX_MCP_MACHINE` set in the environment, ` - ` and its value follow, up to 50 characters in all. |
| `approve` | `requests` | `requests`, `host` | The approval mode of the sessions. |
| `expire_hours` | `23` | 1 to 23 | How long an action waits for a decision, see [Expiry](#expiry). |

A changed option applies from the next session start, and so does a changed `SIMPLEX_MCP_MACHINE`. The service renames the Main group to the new name. An invalid value is shown at the session start, and every tool call of that session returns the same text, for example `Plugin option expire_hours: hours from 1 to 23 expected, got 48. Change it in /plugin > Installed > simplex > Configure options.` or `SIMPLEX_MCP_MACHINE: a valid SimpleX name, such as mylaptop expected, got my.laptop. Change it in the environment of this machine.` A value of `approve` other than `requests` and `host` can come only from a hand edit of the settings. It is shown only at the session start, and the session's tools run in mode `requests`.

In mode `host`, a session asks in its group to run in that mode: `I want to run in mode host: Claude Code asks you before each of my actions, and they are performed without approval here.`, with `/approve N or /reject N`. It asks at its start, or when the group gets its first admin or owner other than Claude, by a join or a role change. The session runs in mode `host` after an admin or owner approves, and keeps the mode across restarts, in the custom data of its group in the chat database. After a rejection, it asks again only after a session start with `requests`. A change back to `requests` applies at the next session start without a card, and a pending card then gets `Ended.`

### Plugin data folder

`~/.simplex-mcp`, or the folder in `SIMPLEX_MCP_HOME`:

| Path | Content |
|---|---|
| `service.token` | The access token of the service's socket, readable only by the user. |
| `service.lock` | The PID of the running service. |
| `service.sock` | The service's Unix socket. On Windows it is the named pipe `\\.\pipe\simplex-mcp-<hash>`. For a path over 103 bytes, it is `simplex-mcp-<hash>.sock` in the system temporary folder. |
| `service.log` | The service's log, emptied when it is over 10 MB, at a service start and every hour. |
| `titles.json` | The titles of new sessions whose session server had not registered when the service stopped. The next start reads and removes it. |
| `status-line.js` | The status line command of the running service's version, written at each service start, see [Status line](#status-line). |
| `_hub/` | The databases of the profile `Claude`: the Main group, the session groups and the chats with peers. |
| `_user/` | The databases of the profile `User`. |
| `_sessions/<session ID>/` | `session.json` with the session's number, name, project folder, group, a rejected mode `host`, model, effort level, other session IDs and the Claude Code process that opened it last. `files/` holds the files of its chats and of its group. |

The folders, and the files the service writes, are readable only by the user, except on Windows. One service runs per data folder. These names contain a dot or start with `_`, which agent names of `serve` can't, so the folders of agents in `~/.simplex-mcp` never collide with them.

### Plugin recovery

| Situation | What happens, what to do |
|---|---|
| The session start shows an error | The error follows `SimpleX MCP:`, with details in `service.log`. The session starts without the service, and the next tool call tries again. |
| Node.js is older than 22 | The session start shows `SimpleX MCP needs Node.js 22 or later; found <version>.` |
| Claude Code ends before the session start shows the link | The service runs apart from Claude Code and keeps starting. The next session start shows the link. |
| The service stopped during a call | The call returns `The SimpleX service stopped; repeat the call.`, and the next call starts the service again. The actions of the stopped service are lost, and a repeated call creates a new action. |
| The service stopped between calls, or its start failed | The session starts it again and attaches after 1 second. While that fails, it retries at intervals that double up to 30 seconds. |
| Another Claude Code process has the session open, as after a second `claude --continue`, `claude --resume` or `--fork-session` of it, also after a service restart | The SimpleX tools return `Claude Code process PID already uses the SimpleX group of this conversation. Exit that process, or exit this one and start a new conversation.`, and the session start shows it after `SimpleX MCP:`, except for a fork whose session server starts after its session start. Nothing of this process is posted in the session's group, and neither a fork nor `/clear` in this process gets a group of its own. Within 30 seconds after the other process ends, this one gets the group's prompts; a fork that takes the conversation over this way shows the conversation's previous title and recap until its next compaction or `/clear`. When the start time of the other process could not be read when it opened the session, or its SimpleX server was not started by Claude Code itself, as through a launcher of `node` that starts node as its child, both processes share the group; a read that fails later counts the other process as running. |
| A session starts while the service stops | The new service waits up to 15 seconds for the stopping one to release its lock, and then starts. |
| `service.lock` names a running process that is not the service | After 15 seconds, the session start shows `SimpleX MCP: Another service uses FOLDER (PID N). If no service runs, remove FOLDER/service.lock.` |
| A newer plugin version starts | It stops the older service and starts its own. When the two versions can't talk to each other, tool calls return `Restart Claude Code to update the SimpleX plugin.` |
| Sessions of plugin 0.3.0 run after an upgrade | Their session servers connect to the new service with the old default name, `SimpleX MCP`, and the service renames the Main group to it. The group keeps the name of the last session that started or connected, and its members see `group profile updated` at each change. Once those sessions end, the next session start sets `Claude Control`. |
| A session's group has no admin or owner but Claude | Its actions are refused with `The group of this session has no admin or owner to approve actions. Members of the Main group join it by /join N there; without members, run npx -y @simplex-chat/mcp@VERSION link in a terminal.` |
| A session's group was deleted, or Claude lost its owner role there | The session's actions fail with `The group of this session is lost. Start a new Claude Code session.` |
| The Main group was deleted, or Claude lost its owner role there | The service logs `The Main group is lost. Run npx -y @simplex-chat/mcp@VERSION reset-owners in a terminal.` |
| The wrong person joined by the link | Run `npx -y @simplex-chat/mcp@VERSION reset-owners` in a terminal. |
| The QR code does not scan | Run `npx -y @simplex-chat/mcp@VERSION link` in a terminal, or paste the link into the app. |

### Plugin security

- The service listens only on its local socket, in a folder only the user can read, and every request needs the token. On Windows the named pipe has no folder permissions, so the token is the only check.
- The service gets only the environment variables it uses: the paths of the home, temporary and cache folders, the locale, the proxy and certificate settings, `NODE_OPTIONS`, the `SIMPLEX_` variables and the plugin options.
- Everyone in the Main group is trusted with all sessions. In a session's group, rights follow the member's role, see [Sessions and their groups](#sessions-and-their-groups).
- Claude Code runs no command from a message of a session's group, even one that starts with `!`. Claude gets the text, and its tool use follows Claude Code's permissions.
- Only you get the Main group link. The session start shows it, and `link` prints it in a terminal.
- A session runs in mode `host` only after an admin or owner approves it in the session's group.
- A tool approved in the session's group runs without the terminal's dialog, and Claude Code's own rules still apply to it. Only an admin or owner approves it, for the rest of the session.
- Claude's files reach the group only while its preference "Files and media" allows them. Owners set it, and SimpleX enforces it. A post that a preference refuses is replaced by Claude's text that names the preference.
- Any program running as you on this computer can replace the Main group and its owners at once, without their approval, with `reset-owners` or a request to the service.
- The plugin refuses to send private keys and the files of its data folder, except the files under `files/` of the session's own folder.
- Peers of a chat see the profile `Claude`, or a random profile in a chat connected incognito.
- These protections hold against Claude's tools, but not against a shell running as the same user. Such a shell can read the data folder, with the token and the chat databases, and send requests to the service.

## opencode plugin

The plugin gives every opencode session its own SimpleX group, as the [Claude Code plugin](#claude-code-plugin) does for Claude Code. [The Main group](#the-main-group), [the sessions' groups](#sessions-and-their-groups), the rights of their members, the cards and the texts of a turn are the same. Peers and groups see the profile `opencode`. It was checked with opencode 1.19.5 and 1.19.6.

### Install in opencode

Add the plugin to `opencode.json`, with options when you want them, and the tools that you want to approve:

```json
{
  "plugin": [["@simplex-chat/mcp", {"main_group": "opencode Control", "expire_hours": 23}]],
  "permission": {"bash": "ask", "edit": "ask", "webfetch": "ask", "read": {"*": "allow", "*.env": "ask", "*.env.*": "ask", "*.env.example": "allow"}},
  "agent": {"plan": {"permission": {"edit": "deny"}}, "explore": {"permission": {"edit": "deny"}}}
}
```

opencode asks only for the tools that its `permission` names. Without it, it asks only for folders outside of the project, for `.env` files that the agent opens with `read` and for a call that the model repeats, and whoever can prompt in the group can have commands run and files changed without an approval. `permission` replaces the rules of opencode's agents: the rules of `read` apply to each of them, and the last line keeps `plan` and `explore` from editing. The SimpleX tools ask when a rule for them, such as `simplex_send`, or for every tool says so; approvals of their actions are asked for in any case.

opencode's [security policy](https://github.com/anomalyco/opencode/blob/v1.19.5/SECURITY.md) says of its permissions: "The permission system exists as a UX feature to help users stay aware of what actions the agent is taking - it prompts for confirmation before executing commands, writing files, etc. However, it is not designed to provide security isolation." and: "If you need true isolation, run OpenCode inside a Docker container or VM." An approval in the group is an answer to these prompts. Run opencode in a container or a virtual machine when people who may not approve can prompt it, or when it works on files you don't trust.

The options are those of [Claude Code's plugin](#options), except that `approve` can't be `host`: opencode has no prompt of its own that it shows before every action, so the actions are approved in the group. Instead of the package name, the entry can be the absolute path of an unpacked package. `node` of version 22 or later must be on the `PATH` of opencode, because the service runs in Node.js and opencode in its own runtime.

While the Main group has no owner, opencode shows the command that prints its link. Run it in another terminal:

```
npx -y @simplex-chat/mcp@VERSION link --opencode
```

`reset-owners` takes `--opencode` too.

### Sessions of opencode

| When | What happens |
|---|---|
| opencode starts in a project with sessions that have groups | The group of the newest of them is connected, of those that no other opencode process has. Prompts sent there run in that session. `opencode --continue` shows it in the terminal. |
| `opencode serve` or `opencode web` starts in a project without such a session | The plugin creates a session with a group, so that the first prompt can come from the group. |
| The terminal interface starts in a project without any session | The same after 2 seconds, unless you opened a session first. The terminal shows the new session. |
| The terminal interface starts in a project with sessions, none of which has a free group | Nothing until you type a prompt: the terminal may show one of those sessions. |
| A session is created, or gets a prompt | It gets a group, or its group is connected. |
| A subagent works | Its steps and its permission requests are shown in the group of the session that started it. |

Groups are opened by the terminal interface, `opencode serve` and `opencode web`. `opencode serve` and `opencode web` load plugins at the first request for a project, so open the project once in a client. `opencode run`, the minimal interface `opencode --mini` and the other commands open no group.

### Permissions and questions

- A permission that opencode's configuration asks for is a card in the group: `/approve N`, `/approve N all` for the rest of the session, or `/reject N`. The configuration applies first, so a tool with `allow` runs without a card, and one with `deny` doesn't run.
- The card names opencode's permission, such as `bash`, `edit` or `external_directory`, and shows the command with its folder, each changed file with its destination and the diff, the folders, or the fields that the tool has, for an MCP tool all of its input. The further lines of a command, a path or a value start with two blanks, a backtick is shown as `ˋ`, and a control or invisible character by its code.
- A request over 3,000 bytes or 60 lines can only be rejected in the group; approve it in opencode. A diff over 6,000 bytes or 150 lines is replaced with its number of lines.
- `external_directory` and `doom_loop`, a call that the model repeats, are approved each time, without `all`.
- opencode shows its own dialog at the same time. The first answer applies. When you answer in opencode, the card ends.
- A card also ends when its turn is interrupted or its tool call ends. It can't be approved after that.
- `/approve N all` is kept by the service, not in opencode, and ends with opencode's process, with the service, or with `/revoke`.
- A request that gets no card, or whose card expired, is announced by a line. Answer it in opencode.
- After a rejection, opencode passes the text to the model, which goes on without the tool. When other permissions of that session are pending, opencode rejects them too and ends the turn.
- A question of the agent is a card. Tap one of its options, or reply to it in your own words.

Where the plugin opens groups, it checks these calls of the agent by opencode's rules, in the main session and in subagents:

- A command runs after a request, when the rules allow any command that no other rule names, or when it consists of plain steps and the rules allow each of them, those of "Allow always" included. Any other is refused, and the agent is told to pass it to a shell, such as `bash -c '...'`, or, when the rules deny that, to write plain steps. A plain step has words without variables, escapes and redirections, other than to `/dev/null`; with `*` or `?` only while no rule for `bash` asks for or denies particular commands; the first may be `cd` to a folder below the one of the call. A step is evaluated as written and without its quotes and repeated blanks. The commands that you type in opencode are not checked.
- With rules that allow commands by default, such as `{"*": "allow", "rm *": "ask"}`, opencode alone evaluates the commands.
- "Allow always" for a shell, such as `bash *`, allows any command that is passed to it, for everyone who prompts, until opencode ends.
- A path argument of a tool that leads through a link is refused with the name of its real place, unless the rules allow that place. A link without a target is refused. The paths are checked again before an approval of the group is sent to opencode, and a line says when it is not sent.
- A file is not moved by a patch to a place with stricter rules.
- A file in a subfolder is not read when the instructions that opencode would add from there are a link to a place out of the project that the rules don't allow, or to one with stricter rules.
- A card shows the diff of a file only when the rules allow to read it, and otherwise the text that the agent gave for the change.
- A reference with `@` in the prompt that the agent writes for a subagent is kept only when the rules allow the file, or every agent.
- A subagent is continued only by the session that started it.

The checks were made for opencode 1.19.5 and tested with 1.19.6. They cover these calls, and they don't isolate the agent.

### What differs from Claude Code

- In place of the limits of a plan, the end line shows the accumulated cost of the session, such as `session cost $7.06`, with that of its subagents. opencode computes it in US dollars from the tokens and the prices of its model configuration (`cost`), and keeps it across restarts. Requests for a session's title are not in it, an undo lowers it, and a fork starts with the cost of its original. Without prices, no cost is shown.
- The title, the goal and the recap of a session, and the account are not shown.
- A line is posted when a turn is interrupted in opencode, when it ends without an answer, and when opencode repeats a request, as at a rate limit.
- A session stays connected while opencode runs.
- Prompts of the group run with the agent, the model and the variant that the session has.
- The tools have the prefix `simplex_`, such as `simplex_send`.

### opencode 2

The same entry, `"plugin": ["@simplex-chat/mcp"]` or `"plugins": ["@simplex-chat/mcp"]`, loads the plugin in opencode 2, which reads the `permission` of opencode 1 as its `permissions`. It was checked with opencode 2.4.3. The groups, cards, texts and checks of opencode 1 apply, with these differences:

| When | What happens |
|---|---|
| opencode's background service loads a project, for a terminal, the web or desktop app, `opencode run`, an automation or the move of a session | The plugin of that project connects the group of the newest session that has one and that no other process has, or else creates a session with a group. |
| The first terminal opens the project and shows no session | It shows the session that the plugin created, when the plugin created one. |
| The plugin has a notice, such as the command of the Main group link | Each terminal of the project shows it. |
| The last terminal of the background service is closed | The groups stay connected, and prompts of the groups run, until opencode unloads the project, 60 minutes after its last activity by default (`experimental.location_idle_timeout`). |
| `opencode --standalone` starts | Its private server opens groups once its terminal is there, and again when it loads the project anew while that terminal runs. |
| `opencode run` runs a prompt while the background service runs | Its session gets a group, as it runs in the service. |
| `opencode run --standalone` runs a prompt, or `opencode run` without the service | Its session gets no group. |
| An editor runs a session through `opencode acp` | Its session gets no group, as it runs in a private server without a terminal. |

- "Allow always", given in opencode, is kept by opencode for the project, also after a restart, and is shown and removed there. `/approve N all` in the group is kept by the service, as with opencode 1. It applies to the calls that the model makes in the session and its subagents, after their paths, and those of the open calls of programs of Code Mode, are checked again. It doesn't apply to an automation of opencode: its creation and the other requests of the tools `automation_…`, the calls of its programs, the start of its subagent and the calls of that subagent and of its subagents. Nor does it cover a session, with its subagents, from the step after an automation's prompt or after a message of OpenCode Console's watches (opencode's flag `console_watches`) to the step after a person's prompt. Each prompt that doesn't come from an automation counts as a person's, such as one of the group or of opencode's terminal, once the plugin has seen it; after a restart of opencode, such a session waits for a new one.
- A question is answered in the group or in opencode's form; the first answer applies, and the other one ends. When the rules ask for the permission `question`, the group shows the request for it and the question at once; an answer to the question ends that request, and its card ends with the call.
- A command is checked by its steps, each as written and without its quotes and repeated blanks. One that the rules for `shell` deny in either form is refused. Unless these rules allow every command, as `{"shell": "allow"}` does, these commands are asked for as a whole:
  - one that is not plain steps, such as one with `>`, `$(…)` or `eval`;
  - one with a step whose forms the rules treat differently;
  - one with a step with `*` or `?`, while a rule asks for or denies particular commands;
  - one that changes to a folder out of the project, and while `CDPATH` is set, one that changes to any folder.

  Once someone approves it, opencode's own requests for its parts are allowed. An "Allow always" given to another request doesn't answer it. A rejection in opencode without a message ends the turn, and one with a message ends the call, as with opencode's own requests. "Allow always" saves the command when it has no `*`, `?` or `\`, which opencode would read as a pattern, and the rules don't allow it already. When a saved "Allow always" allows the whole command without a question, opencode's request for its parts is asked for, unless opencode allows all of them and a saved "Allow always" allows at least one. Inside a program of Code Mode, such a command is refused.
- The command that an automation of opencode stores is checked the same way when the automation is created, and asked for as a whole when it is not plain.
- The paths of `generate_image` and `generate_video`, the images and videos they read and the path they write to, are checked when the tool is called. They write their files later, in the background; the further videos of one call, `clip-1.mp4`, `clip-2.mp4` and so on, are written beside the path without a check. A request of such a background job stays open after the turn. The folder that `opencode_session_move` moves a session to is checked as well, also when the model calls the tool by its Code Mode name, `opencode.session.move`. With opencode's flag `machines`, a path of another machine is left as written, and the tool `cd` is refused, as the checks resolve paths in the project's folder; set the folder of a command with its `workdir`.
- A path that starts with `~` is in the home folder. The instructions that opencode adds after a read, `AGENTS.md` or `CLAUDE.md`, are checked in the folders from the real place of the file up to the project. On macOS, the rules for paths ignore case, as opencode's do. On Windows, a path such as `/c/x`, `/c:/x`, `/cygdrive/c/x` or `/mnt/c/x` is `C:/x`, and `~\` starts a path in the home folder, as in opencode.
- opencode 2 doesn't add the files of `@` references in the prompt of a subagent, so the plugin leaves them as they are. A subagent is continued only by the session that started it, which opencode checks itself.
- A subagent runs in the background: it is shown from the start of its session to the end of its work.
- The cost in the end line includes the requests for the session's title, as opencode 2 counts them.
- The SimpleX tools are called directly, not from a program of Code Mode.
- The checks cover the calls of tools. With opencode's flag `full_codemode`, a program of Code Mode also reads and writes files itself, without such calls.
- The checks apply in every session, also in one without a group, such as one of `opencode run --standalone`, `opencode acp` or an automation, and while an invalid option of the plugin keeps it from opening groups. `opencode run` rejects their requests, also that for a command as a whole, unless it runs with `--auto`, which approves each of them.

### Data folder of opencode

The data folder is `~/.simplex-mcp-opencode`, or `_opencode/` in the folder of `SIMPLEX_MCP_HOME`, so that Claude Code and opencode never share one. It has the files of [Claude Code's plugin](#plugin-data-folder), and `_records/` with the state of each session. Each machine and each container needs its own data folder, as with [Claude Code](#shared-settings).
