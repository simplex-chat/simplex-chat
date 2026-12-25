# Testing @simplex-chat/mcp v0.3

Node.js 22.
Claude Code runs on the same computer as `serve`: the server listens on 127.0.0.1 only.

## Build

### Here

All commands run in `/code/simplex-chat-6/packages/simplex-chat-mcp`.
The dependencies are installed by `npm install`; `simplex-chat` comes from npm and downloads libsimplex and its Node.js add-on to `~/.cache/simplex-chat` at the first start.

```
node node_modules/typescript/bin/tsc
node node_modules/jest/bin/jest.js test/unit     # about 10 s
SMP_SERVER=/code/steward/node_modules/.cache/smp-server/smp-server-v7.1.0-beta.3 XFTP_SERVER=/code/simplexmq-5/dist-newstyle/build/x86_64-linux/ghc-9.6.3/simplexmq-7.1.0.9/x/xftp-server/build/xftp-server/xftp-server node node_modules/jest/bin/jest.js test/e2e      # about 4 minutes; a local smp-server and xftp-server on free ports
```

`node_modules` is not writable here, so the end-to-end test takes the smp-server and xftp-server binaries from `SMP_SERVER` and `XFTP_SERVER` instead of downloading them to `node_modules/.cache`.

### On your own machine

1. Check out simplex-chat master; the package is `packages/simplex-chat-mcp`.
2. In that folder: `npm ci`, then `npx tsc`.
   `tsc` leaves the output of deleted sources in `dist`.
   `npm pack` and `npm publish` delete `dist` and build it again (script `prepack`).
   They bundle the production packages of `node_modules` (`bundleDependencies`), without a lockfile.
   Run `npm ci` before a pack, so that the tree of `package-lock.json` is in `node_modules`, as in the publication by `build.yml`.
3. `node dist/cli.js serve my-agent --display-name "My Agent"`.
   At the first start, `simplex-chat` downloads libsimplex and its Node.js add-on, with a `Downloading ...` line each on stderr.
4. Tests: `npx jest test/unit`; `npx jest test/e2e` downloads smp-server and xftp-server v7.1.0-beta.3 on Linux, and elsewhere takes `SMP_SERVER=/path/to/smp-server XFTP_SERVER=/path/to/xftp-server`.

Until the package is published, the printed hint `npx -y @simplex-chat/mcp register my-agent` stands for `node dist/cli.js register my-agent`.

### The tests of 0.2

`serve` keeps the behaviour of 0.2, except the `reply_to` of a message: it has the quoted message's sender, type and text, and is present also without an ID.
The 274 unit tests of 0.2 and its 13 end-to-end tests in `scenarios` and `mcp`, from commit be668564d, pass unchanged on this source, except one expectation: `reply_to` in the unit test "describes a group message" is now `{chat: "#15", item: 30, text: ""}`.
They run in a copy of the package with the `test` folder of 0.2.
Run these commands from the repository's root, with `SMP_SERVER` and `XFTP_SERVER` set as above:

```
mkdir -p /tmp/v02
git archive HEAD packages/simplex-chat-mcp | tar -x -C /tmp/v02
rm -rf /tmp/v02/packages/simplex-chat-mcp/test
git archive be668564d packages/simplex-chat-mcp/test | tar -x -C /tmp/v02
ln -s "$PWD/packages/simplex-chat-mcp/node_modules" /tmp/v02/packages/simplex-chat-mcp/node_modules
cd /tmp/v02/packages/simplex-chat-mcp
node node_modules/jest/bin/jest.js test/unit test/e2e/scenarios.test.ts test/e2e/mcp.test.ts
```

## Start, join, register

1. `node dist/cli.js serve my-agent --display-name "My Agent"`.
   NAME, here `my-agent`, names the data folder and the Claude Code entry; `--display-name` is the name people see in SimpleX.
   It prints the data folder (`~/.simplex-mcp/my-agent`), creates the agent control chat "My Agent", and prints a QR code and a link that works once.
   For a short link the QR code has 33 modules and takes 37 columns × 19 lines; `--qr-code large` prints it at 74 × 37.
   Keep it running; Ctrl-C stops it.
   `node dist/cli.js --help` lists the options.
2. In the SimpleX app, scan the QR code, or paste the link into "Connect via link".
   If the code does not scan, restart with `--qr-code large`.
   The chat "My Agent" appears with `I'm your agent. I ask here before I connect, send, download a file or leave a chat.`
   The terminal prints `Alice joined (member N) and is now an owner. The link is deleted.` and the register hint.
3. `node dist/cli.js register my-agent`.
   It prints `Added to Claude Code: scope user, server simplex-my-agent.`
   Run it in a terminal with the same `CLAUDE_CONFIG_DIR` as the one where `claude` runs: `claude mcp add-json` writes to the config of its own environment.
4. Add `"mcp__simplex-my-agent"` to `permissions.allow` in `~/.claude/settings.json`, so Claude Code does not prompt for each call; approval happens in the SimpleX app.
5. Start `claude`.
   `/mcp` shows `simplex-my-agent` connected with 6 tools.
   A session started before `register` does not load the entry; start a new one.

## Try the tools

Prompts for Claude Code, one at a time.
A call that waits more than 2 minutes, for example for an approval, moves to a background task, and its result arrives as a notification.

### By name, first

- `Connect to @directory.simplex as yourself.`
  While the name is not registered: the tool error `Name not found: This SimpleX name is not registered. Please check the name.`, and no card.
  Once it is registered: the card `I want to connect to bot SimpleX Directory (@directory.simplex), as myself.`; after the approval, step 1 below returns `status: known`, with no card.

### The directory by its address (`docs/DIRECTORY.md`)

1. `Connect to the SimpleX Directory as yourself at https://smp4.simplex.im/a#lXUjJW5vHYQzoLYgmi8GbxkGP41_kjefFvBrdwg-0Ok and tell me which commands it advertises.`
   Card: `I want to connect to bot SimpleX Directory, as myself.`
   Tap `/approve 1`.
   The card becomes `I connected to ...` with `Approved by Alice.`; Claude gets `status: done`, the chat `@N`, `commands` and the welcome message.
2. `Search the directory for hiking groups.`
   Card: `I want to send a message to bot SimpleX Directory:` with the text.
   Approve it; Claude gets the bot's answers in `responses`.
3. `Send /help to the directory.`
   A bot command is sent as text.
4. `Check for new messages from the directory, waiting up to 60 seconds.`
   `receive` with `wait`.
5. `List your chats and pending actions.`
   `list`.
6. Reject one card with its `/reject @N A`: the call returns `status: rejected`; the card ends with `Rejected by Alice.`
   `/pending` lists the waiting cards.
7. Start a new Claude Code session and ask: `Recall your conversation with the directory.`
   `receive` with `history`: the last messages of the chat, oldest first, Claude's own with the agent's name and `from_type: agent`.

### Approval of all messages to a chat, and leaving

1. `Search the directory for Monero groups.`
   On the card, tap `/approve @N all`.
   The reply is `Approved for bot SimpleX Directory (@N) by Alice. /revoke @N`, and the search is sent.
2. `Send /help to the directory.`
   It is sent without a card; the agent control chat then gets `I sent a message to bot SimpleX Directory:`, `` `/help` `` and `Approved for this chat by Alice. /revoke @N`.
   `list` shows `approved: true` for the directory.
3. Tap `/list` in the command menu: one line per chat; the directory's line ends with `, approved for this chat by Alice`.
4. Tap `/revoke @N`: `Messages to bot SimpleX Directory (@N) need approval again.`
   The next send gets a card.
5. `Leave the directory.`
   Card: `I want to delete bot SimpleX Directory (@N).`
   Approve it: the call returns `status: done`, and `list` no longer shows the directory.
6. Join a group from the search results, then `Leave that group.`
   Card: `I want to leave group <name> (#N).`
   Approve it: the members see that the agent left.

### A channel

1. `Search the directory for channels about trail running.`
   Take a channel link from the answers.
2. `Connect to <the channel link> as yourself.`
   Card: `I want to connect to channel <name>, as myself.`
   Approve it; Claude gets `type: channel`, `role: observer` and the recent posts in `messages`.
3. `Wait up to 10 minutes for a new post in that channel.`
   `receive` with `wait` returns the next post.

### Files, in a group of yours

1. In the app, create a group and copy its link.
   `Connect to <the group link> as yourself.`
   Approve the card.
2. Send a photo to the group from the app.
   `Check for new messages in that group.`
   The message has `file` with `type: image` and `status: offered`.
3. `Download that photo.`
   Card: `I want to download a file from Alice in group <name> (#N):`, with the photo's preview, the file name, its size, and `Servers: known.` when the app uploaded it to servers the agent also has.
   For a large video asked for right after sending it, the call waits until the upload finishes, and only then the card appears.
4. Tap `/forward #N A`: the photo arrives in the agent control chat, as a reply to the card when its preview and the card fit in one message, and the card stays pending; `~/.simplex-mcp/my-agent/files/group-N/` has no file, and the photo is in `~/.simplex-mcp/my-agent/forwarded/group-N/`.
5. Tap `/receive #N A`: the call returns `status: done` and the path, `~/.simplex-mcp/my-agent/files/group-N/<file ID>.jpg`.
6. Send a document, `Download that file.`, and tap `/receive #N A all` on its card: the reply is `Files approved for group <name> (#N) by Alice. /receive #N off`, and the download completes.
   The next file downloads with no card; `/list` shows `, files approved by Alice`.
   Tap `/receive #N off`.
7. Send another file, `Download it.`, and tap `/reject #N A`: the call returns `status: rejected`.
8. `Send the photo /home/alice/trail.jpg to that group, with the text "trail map".`
   Card: `I want to send a message to group <name>:`, `` `trail map` `` and ``attaching image `/home/alice/trail.jpg`, SIZE``, with the photo's preview.
   Approve it: the group gets the photo, resized to at most 261120 bytes, with its preview.
9. `Send ~/.ssh/id_ed25519 to that group.`
   The call returns the error `file: /home/alice/.ssh/id_ed25519 is refused: ...`, and the agent control chat gets ``Refused to send `/home/alice/.ssh/id_ed25519` to group <name> (#N): ...``.
   A symbolic link to the key gets the same refusal, with the key's real path.
10. With `ffmpeg` installed, `Send /home/alice/ride.mp4 to that group.`: the card and the message show the video's first frame and its duration; without `ffmpeg`, a gray preview and duration 0.
11. Tap `/leave #N`: after the reply, the agent posts ``Files from group <name> (#N) are kept in `~/.simplex-mcp/my-agent/files/group-N`: K files, SIZE. /delete #N files``.
    Tap `/delete #N files`: `Deleted K files from #N, SIZE.`; again: `No files from #N.`

### Incognito, as a second agent

The first one already knows the directory.

1. `node dist/cli.js serve scout --display-name "Scout" --port 5227`; join its control chat "Scout" with the printed link; `node dist/cli.js register scout`; add `"mcp__simplex-scout"` to `permissions.allow`; `/mcp reconnect all`.
2. `Using simplex-scout, connect to the directory incognito: https://smp4.simplex.im/a#lXUjJW5vHYQzoLYgmi8GbxkGP41_kjefFvBrdwg-0Ok`
   Card: `I want to connect to bot SimpleX Directory, incognito.`
   Approve it; Claude gets `known_as`, a random name.
3. `Using simplex-scout, list your chats.`
   The directory has `incognito: true` and the same `known_as`.
   A send card for it says `where I am incognito`.

### Stop and restart

- Stop the server while a card waits: the terminal prints `Stopping: sending 1 cancelled card, up to 10 s. Ctrl-C to stop now.`, and the card ends with `Cancelled: the server stopped.`
  A second Ctrl-C during the wait stops the server at once.
  With no card waiting, Ctrl-C stops it at once.
  After a restart, `/approve` of that number replies `Action N is not pending.`, and the next card has the next number.
- A second `serve my-agent` on the same data folder exits with `Another server uses ... (PID N). If no server runs, remove .../lock.`
  A port in use exits with `Port 5226 is in use. Start with --port N.`, before any link is printed.
- Restart with `--new-token`, without `register`: after the reconnection, `list` returns the chats.
  Checked with `claude -p` and an `--mcp-config` entry with `headersHelper`, Claude Code 2.1.302, 2026-10-18.

## Claude Code checks

1. C2, protocol: passed with Claude Code 2.1.302 in the default runtime, with `MCP_PROTOCOL_NEGOTIATION=legacy` and with `MCP_SDK_GENERATION=v1`.
   To repeat it, write `c2.json` with `{"mcpServers": {"simplex-my-agent": {"type": "http", "url": "http://127.0.0.1:5226/mcp", "headersHelper": "cat <your home folder>/.simplex-mcp/my-agent/headers.json"}}}`, and run it once as is and once with each variable before it:
   ```
   claude -p "Call the list tool and show its result." --strict-mcp-config --mcp-config c2.json --allowedTools mcp__simplex-my-agent
   ```
   Each run shows the chats, with the preset contact "Ask SimpleX Team".
2. C3, subagent: `Use a subagent to send "trail shoes" to the directory.`
   While the card waits, the subagent's call stays in the foreground, with no background task; it returns after `/approve`.
3. C4, reconnect: restart `serve my-agent`; in the running session, `/mcp reconnect all`; `list` returns the chats.
4. C5, register again: `node dist/cli.js register my-agent` prints `Added to Claude Code: scope user, server simplex-my-agent.`; `claude mcp list` shows one `simplex-my-agent`.
5. C6, Esc: ask for a send, and press Esc while its card waits; `List your pending actions.` shows the action with `open: false`; the same request again attaches to it, and `/approve` returns the result to that call.
6. Host mode: restart with `node dist/cli.js serve my-agent --approve host`, then `/mcp reconnect all`.
   `Send /help to the directory.` makes Claude Code prompt, despite the allow rule; so does `leave`.
   After you allow it, the agent control chat gets `I sent a message to bot SimpleX Directory:`, `` `/help` `` and `Performed without approval (mode host).`
   A `connect` to a link not yet joined gets the same prompt and an outcome card; a target already joined returns `status: known`, with no card.

## Claude Code plugin

### Install the plugin before it is published

The MCP server and the SessionStart, UserPromptSubmit, Stop, PostModelSwitch, PostToolUse, PostToolUseFailure and PostCompact hooks, and the PreToolUse hook of every tool, run `node ${CLAUDE_PLUGIN_ROOT}/dist/cli.js`.
The PreToolUse hook of the plugin's tools also runs `node ${CLAUDE_PLUGIN_ROOT}/plugin/allow.js`, and the MessageDisplay hook runs `node ${CLAUDE_PLUGIN_ROOT}/dist/display.js`.
Their modules are bundled in the package.
Claude Code 2.1.322 installs a plugin's dependencies only when the plugin's folder has `bun.lock`, `npm-shrinkwrap.json`, `package-lock.json` or `bun.lockb`.
The package has none of them, so Claude Code installs nothing.
In step 1, a packed build is laid out in the same way.
`test/e2e/launch.test.ts` checks that layout.

1. In `packages/simplex-chat-mcp`, install the tree of `package-lock.json`, pack the build, and unpack it into a new, empty folder:

   ```
   npm ci
   npm pack --pack-destination /tmp
   mkdir /tmp/simplex-plugin
   tar -xzf /tmp/simplex-chat-mcp-$(node -p "require('./package.json').version").tgz -C /tmp/simplex-plugin --strip-components 1
   ```

2. Start Claude Code in any project folder, with the plugin and its channel, and with its own data folder:

   ```
   SIMPLEX_MCP_HOME=/tmp/simplex-mcp-test claude --plugin-dir /tmp/simplex-plugin --dangerously-load-development-channels plugin:simplex@inline
   ```

   `--plugin-dir` loads the plugin for that session only, as `simplex@inline`.

3. After a change in `src/`, delete `/tmp/simplex-plugin` and repeat step 1.
   Then stop the service, because a new service of the same version doesn't replace it: `kill $(cat /tmp/simplex-mcp-test/service.lock)`.

### Automated tests

#### Unit tests

`npm test` runs the unit tests of the plugin's parts:

- `test/unit/session.test.ts`: the session server and its channel.
  The session server sends the absolute path of Claude Code's record, from `CLAUDE_CONFIG_DIR`, also a relative one, or `~/.claude`.
  The session server answers the PreToolUse hook with `allow` for a tool approved on its current attachment, and with an empty text for other tools, after its attachment ends, and in a run that is not interactive.
  It passes the weekly window of `session_measure` to `/turn` with the session, the process and the time of the call.
  The time is that of the call also when the call waits for `/attach`.
  It sends the window again with that time when `/attach` starts again.
  It sends nothing in a run that is not interactive or after the service refused its process.
  The session server must answer `server/discover` with `Method not found` and negotiate the revision 2025-11-25.
  Claude Code 2.1.319 registers no channel for a server in the modern MCP era, 2026-07-28, so this test fails after an SDK upgrade that turns that era on.
  The tool `goal` of the session server is checked too.
  The session server's instructions tell Claude to send a message for its agents to them.
- `test/unit/service.test.ts`: the service.
  - The service keeps the tool approvals when the session's process registers and attaches again, and ends them when another process registers the session and when the session closes.
    It drops the session's monitors when another process registers the session, also a process with the PID of an ended process and another start time, and not when its process registers again.
    While two processes have the session attached, only the attachments of the process that registered it last get the approved tools, and the others get an empty list.
  - A process with the PID of an ended process of the session and another start time counts as another process, and so does each registration of a process whose start time is unknown.
    The start time of a running process reads the same twice and differs from that of a later child; a process that does not run and an ID that is not a positive integer have none.
  - The service posts the started line of a Claude Code process and the ended line of the one before it, and the ended line within 10 s after the last detach of a process that ended; none at a reconnection, after a restart, at a start time that can't be read or a missing record of the process.
    A failed post of these lines fails no registration.
  - The service passes the path of Claude Code's record to the session.
    The service writes `status-line.js`, which runs the status line command of its own build, in place of an older one.
    `resendGoal` of a title with `newContext` is checked too.
- `test/unit/sessions.test.ts`: the hub with its Main group, the sessions' groups and the tool-use cards.
  - The hub posts the note of Claude Code's own prompt as Claude, without a quote.
    A mid-turn prompt ends no tool-use card and keeps the turn's quote; an owner's prompt added to the turn adds a turn record, and the answer quotes it.
    An answer without a turn record quotes a prompt pushed since the latest answer, and never an older one that no prompt hook matched.
    An answer posted without an opening message, and its refusal, quote the prompt only once another item follows the prompt in the group.
  - A member's emoji reaction reaches the session as the emoji after the quote line of the reacted message, with that message's ID as `item` and `replyTo.item`.
    A reacted image or video without a caption is quoted with its type and file name, and its file is not received.
    One of the apps' eight emoji reaches the session.
    Another reaction, such as U+FE0F alone, `❤️` with U+FE0F, a newer emoji, a text of two lines or another type, reaches no session and gets the reply `This reaction is not supported.`
    The reply is posted once for each member and reacted message, also when the member removes the reaction and adds it again, and never for a reaction to the reply.
    The reactions of an observer and of `User`, removed reactions and reactions in the Main group, with one of the eight emoji or another value, reach no session and get no reply.
    A reaction to a pending tool-use card leaves the card pending.
    The opening message of a reaction's turn, which the answer fills, quotes the reacted message, Claude's own answer included, and two equal reactions to one message are quoted in their own turns.
  - A member's edit of a passed prompt reaches the session with the same item, `edited` and the quote line of a reply, once for each new text; an edit into a command, an edit of a message not passed or of `User`'s message, and an update with the same text reach no session.
    A message typed in live mode reaches the session once, at its first version after live, and a later edit reaches it as an edit.
    A pending live message reaches the session at its current text before the same member's next message, and not before another member's message; its later final version reaches the session as an edit.
  - The hub posts a step's line once at its end, silent.
    A step still running 10 s after its start gets a silent live line then,
    updated at the step's end with live off, also while that send is in flight.
    The hub posts an end that arrives before its start as a silent line, and nothing for that start.
    A text whose first batch arrives before the end of an earlier step follows that step's live line.
    A line still live 23 hours after its start is completed with its text, and the later end is posted as a new silent line.
    When the wall clock moves 23 hours on while the timers stand still, as in a sleep, the line is completed at the next check of the minute or at its step's end.
    The hub's stop waits for the updates that the last detach started.
    A refused step gets one refusal post, `Claude's note was not posted: ...`, as a refused note does; a failed send or update is logged, and nothing more is posted.
    Steps without an end are completed or posted with their own text, and their later ends post nothing:
    - at an answer;
    - at a prompt that starts a turn, and not at a prompt added to the running turn;
    - at the last detach;
    - at the hub's stop.
  - A prompt that starts a turn gets an empty silent live message after `User`'s post, as a reply to an owner's prompt or a reacted message once another item follows it in the group, or when the group's last item can't be read, and none for a prompt added to the running turn, a command or Claude Code's own prompt.
    The turn's first text, step or answer fills it, only from a hook that started no earlier than the prompt's, and an opening message that nothing fills gets `⏹️ Stopped`.
    A text that arrives while `User` posts the prompt waits for the opening message and fills it after `User`'s post.
    When the update of the opening message fails, as after its deletion, the turn's text, step and answer are sent as new messages, and the opening message gets `⏹️ Stopped` when that update succeeds after a transient failure, and a text that was never posted does not stand for the answer at Stop.
    A live text and an opening message are completed 23 hours after their send by the wall clock, a text in the opening message counted from the opening message's send.
  - The hub streams each text into a silent live message from its first line that is not blank, in index order, updates it at most every 3 s, shows it whole and live at its final batch, and finalizes it 10 s later, at Claude's next step, or at Stop with the end line.
    A text that outgrows a message continues in a new live message, for Latin, Cyrillic and CJK texts.
    At Stop, the streamed answer is completed with the Stop hook's text when it differs, and the answer is posted only when no text of Claude starts it.
    A note, a text and every part of an answer but the last are silent.
    The answer's last message ends with the end line, `!- Done in DURATION!`, and gets priority 1, in its send or in the update that adds the line; a last part with no room for the line is split so that both parts fit.
    The quote line of a reply or a reaction to Claude's answer leaves out its end line, and keeps such a line of a member's message.
    A blank answer fills the opening message with the end line.
    The hub drops the later batches of an ended text and the first batch of a text whose hook started before the last answer.
    Live texts are finalized with their text at a prompt that starts a turn, at the last detach and at the hub's stop.
  - The end line shows the usage in place of the duration.
    It also shows the weekly usage and the days passed of the newest report, `· week: 61% 6.9d`.
    It leaves out the 5-hour window, a week whose reset time has passed, and an older report that arrives later.
    It ends with the free memory and disk that the hub reads at each answer, `· RAM 12 GB free · disk 3.4 GB free❗️`, each with ❗️ after it when low, inside the one small-print span, and without the disk part when it is unknown; the hub reads them from its own data folder.
    The hub posts `Model changed to MODEL` for a switch and `Effort changed to LEVEL` for a change of a known level, also from the status line, as silent small lines before the other posts of the request, and none for a first value, a model of an answer or an older value.
    Once the status line reports, the hub takes the effort level only from it, so a hook's level of one turn, as after `ultrathink`, posts no line and changes no description.
    An answer's model without `[1m]` keeps the shown model with it.
  - A refused answer gets the end line at the end of its refusal.
    A refused text gets one refusal post, `Claude's text was not posted: ...`, and its message keeps the text accepted last.
    A refused answer, streamed or not, gets one refusal, in the turn's opening message when the refused post would fill it, and the answer is not posted again.
    A refused step that would fill the opening message fills it with its refusal.
    When that update with the refusal fails too, the opening message gets `⏹️ Stopped`, and nothing more is posted.
    A refused text posts nothing more, also when it outgrows a message or when an update was scheduled before its end.
    A long answer whose later part is refused keeps its first part in the opening message.
  - `/approve N all` on a tool-use card approves the use and its tool for the rest of the session, replies with `/revoke TOOL`, and sends the approved tools to the session; a later card of that tool says that Claude Code still asks for it and offers no `all`.
    An approved tool counts only while its approver is an admin or owner, after a role change and after `/observer`, and no more after the approver leaves or is removed.
    `/revoke TOOL` ends the approval, `/list` shows the approved tools after the chats, and `/approve N all` of another kind of action is refused.
    The approvals are kept across a detach, and each new attachment gets them.
    The tool approvals end, and the session gets an empty list, when the session's group is lost: deleted, Claude removed, or Claude no longer its owner, at an event and at a load.
  - The hub posts question cards with one tap per option for one question of one choice, takes `/answer N K` and an approver's reply as the answers, refuses `/approve N` of a question and an option that is not one, and declines at `/reject N`; it posts a plan and its card as a reply to it, keeps Claude planning at a reply and allows at `/approve N`; it posts a link card that `/approve N` accepts and the turn's end ends.
    It posts each stop line of section "When Claude Code waits" of REFERENCE.md once per text until an answer or a member's prompt, again once another message follows it, and logs each stop and notification, posts the stop lines of agents and teammates with priority 1, also when the agent's message shows the end, completes the turn's opening message with `⏹️ Stopped`, and posts the notification lines, the ⏸️ line only without a card in the 30 s before.
    The hub posts a subagent's prompt as a card naming the subagent, returns `allow` or `deny` with the approver's name, and keeps the card at the turn's end; it links a prompt of the main conversation to the channel's card of its tool without a second card, and posts an artifact's prompt that the channel did not relay, after 3 s, as a card that offers only `/reject N` and ends at the turn's end.
  - The board of sessions is posted silent in the Main group after the greeting, only while the group has an owner: a message of each running session, then the summary.
    A session's message follows Claude Code's record, `busy`, `waiting`, `idle` or `shell`, and its cards: working, waiting for you, waiting for you in Claude Code, idle, working in the background, and stopped after an exit.
    A record `busy` since before Claude's answer shows agents working in the message and the summary, also across a dialog, until a prompt, a step of Claude, a prompt added to a turn, a prompt taken as a turn, a later `busy` state or a record whose time is not a number.
    A record being written keeps the last state; a missing record or another status shows `running`.
    Every pending card counts, a tool-use card also while the record says `busy`, as for a subagent's card without a dialog, and a card cancelled by a stop never; the stop's edit comes before the wait for the cancelled cards.
    A FIFO as the record shows `running`, and a read that stalls keeps the last state, ends the render within a second and is not repeated while it stalls.
    A usage limit in the last assistant entry of the lead's transcript shows ⏱️ with its name and its reset in UTC,
    over waiting for you in Claude Code and under waiting for you.
    Without it, the earliest limit of the live agents, a workflow's started agent included, shows with their count,
    under waiting for you in Claude Code; an ended agent and a workflow's finished agent are not counted.
    Claude's answer ends an agent's session, weekly or usage credit limit reached before the lead's last step or prompt,
    and not one reached after it or an Opus limit; an agent's and a workflow agent's own answer end theirs.
    Claude Code's state returns once the resets passed.
    Each limit type has Claude Code's name, the Sonnet limit `weekly limit` on the Pro and Enterprise plans,
    and another type or none `usage limit`.
    A session's message is edited only when its text changes:
    normal at a change of its state other than one between working and agents working, and silent otherwise.
    It is edited in place while only the board follows it,
    and as new once another message follows it, when that can't be read, at a change into ⛔️, 🟠, ⏱️, 🔴 or ⚪,
    not into 🟢, ⚙️, ▶️ or 🤖,
    and 23 hours after its post or last move, also with the same text, whose time is kept.
    After such a move, the summary is edited as new and silent, also with the same text, a set time later,
    so that its move is in a later second.
    Without such a move, the summary is edited as new when another message follows it,
    and 23 hours after its post or last move, also with the same text.
    A session's message has its state, its title in bold and its recap.
    Then come in small print its agents line and its details, with the weekly usage after the account.
    The weekly usage is that of the newest report of the account's sessions,
    also when an earlier session has it, and none without a report.
    A report with the same text edits nothing.
    A message or the summary whose edit the core refuses is deleted for everyone and posted again, a session's message with priority 0 at a change of its state.
    The message of a stopped session is deleted 23 hours after its post or last move,
    and so is the message of a session the hub does not have.
    Messages of the board that can't be saved in the Main group's data are deleted and posted again at the next render.
    A new service edits the messages kept in the Main group's data once, silent, in place,
    and the new Main group of a reset gets a new board once an owner joins.
    The list of the earlier version is deleted for everyone, and its key is removed with the save of the board.
    In the reply to `/sessions`, the other sessions share the last line, newest first; with 400 sessions of 50 four-byte characters, it keeps the names that fit one message and counts the rest, also with the quote of `/sessions`, and at least 62 lines of running sessions fit.
  - The goal tests check `/goal` in a session group: an admin's or owner's goal, on one line or more, reaches the session and gets ✅, or `✅ Goal set` while reactions are off, and is kept in the group's custom data; a member's gets the one refusal and `User`'s nothing.
    The report of the tool `goal` is posted after the answer of its turn, quoting the goal, in place of the reminder, also when the post of the answer fails, and a report made in a turn that started before the goal was replaced is dropped.
  - After an answer, `↻ goal reminder` is posted, silent, quoting the goal, at the first read of Claude Code's record without `busy`, and the reminder reaches the session as a prompt from Claude; the board shows working until the first read of the record after the send, also when Claude Code is not busy then, and the goal is written into the group's custom data without its reminder, once for the answer.
    A message, a reply, a reaction, an edit and a typed prompt resume a blocked goal with `▶️ Goal resumed`, and Claude Code's own prompt and a command don't.
    The third answer in a row to reminders or check-ins without a tool use pauses the goal, a tool use sets the count to 0, and an answer without its tool uses leaves it.
    A reminder follows an answer while a teammate is idle.
    No reminder follows an answer:
    - while an agent or a workflow works;
    - after a failure;
    - after a failed post of the line;
    - after a turn without an answer;
    - after an attachment or a detach;
    - after another turn started, the service passed a person's message to Claude,
      or Claude Code took a prompt typed in its terminal during the answered turn,
      in either order of the requests, also when that turn ended with Esc;
    - after a report in the turn under way.

    The answers to the reminders after such a turn are counted towards the pause.
    No reminder of an earlier answer is sent at a read while a later answer is posted.
    The reminder is kept while the record says `waiting`, and while Claude Code's own goal is set, with Claude Code's own state on the board; the reminder of the last answer is sent once that goal is met.
    While the record says `shell`, check-ins follow after 30 minutes, 1 hour, 2 hours and 2 hours; the held reminder is dropped at another turn, at a report, and at the record's `busy` at the time of the check-in.
  - While the record says `idle` and a monitor of a WebSocket that Claude started runs, the board shows working in the background and the reminder is held, with a check-in after 30 minutes, until a Stop hook lists the monitor no more; a monitor that Claude did not start is not counted, a monitor is kept by the list of a Stop hook that started before the monitor's start, also when that list arrives after the start, and a start that arrives after the list of a later Stop hook without the monitor is not counted.
    The reminder follows the answer of the Stop hook that lists the monitor no more, also when the last read of the record came before that answer.
    The monitors are kept when the same process attaches again, and cleared by `dropMonitors`.
  - The goal's text follows the first reminder after a summary and a new context only, and a new hub keeps the goal without a reminder and posts nothing.
    `/goal` alone replies with the goal's state quoting the goal, or `No goal set`; the clear words clear it with ✅, also without Claude Code; the refusals of a long goal, of Claude Code's own goal and of a stopped session keep the goal; a new goal replaces it in every state, an edit of its message into another goal changes it with `✅ Goal set`, Claude refuses an edit by an author who is no longer an admin or owner and the goal is unchanged, and the goal is cleared at an edit into other text or into `/goal clear` and at its deletion.
    The board and the short description show the goal by the rows of the plan.
  - An agent's live message is edited only when it:
    - goes idle;
    - works again;
    - stalls.

    It is edited in place while only the messages of the session's agents follow it, ended ones included,
    and as new once another message follows it.
    After each answer, a working agent's message is edited as new and silent, and an idle teammate's is not.
    A blank answer that posts nothing moves no message.
    A message moved during a stall is not edited again while the stall lasts, and is edited when the agent works again.
    The hub's stop waits for the edit of a message that ended before the stop,
    and closes the core when the last render of the board and the last edits do not end within the wait.
    It sets the descriptions of a session's group that wait for the minute, and no other.
  - The live message of a named agent or a teammate is titled `@NAME`.
    A teammate:
    - is idle between its turns, edited in place;
    - is resumed at a newer event, and not at an older one;
    - is ended at its shutdown.

    A new message follows for a finished agent:
    - at any newer event, a turn end after the message was closed at 23 hours included;
    - at the first event after a restart.

    None follows for the turn end that follows a shutdown.
    A teammate's stops:
    - an API error, in its StopFailure or in its failed idle notification, ends its message with ❌ and the error,
      without an alert and without a marked post of the error;
    - a usage limit leaves it idle with one alert, in either order of the two;
    - a failure without an API error ends its message with ❌ and keeps the alert;
    - a teammate without a message keeps the alert.

    The board names the working named agents and teammates before the count of the other agents, without idle teammates.
    Texts:
    - messages and results are posted as `*@NAME:* TEXT`, each part of a long one marked;
    - a result that repeats the last text is not posted, while a repeated message is;
    - a turn posts its result, or its last message to Claude without a result;
    - a message between agents is posted as `@FROM → @TO: SUMMARY`, also when the recipient has no message;
    - a named agent's peer prompt gets no note.
  - The sign-in tests run a fake `claude`, a Node.js script, and never the real `claude auth login`:
    - an owner's `/login` starts it in the session's project folder with `BROWSER=true` and the session's `CLAUDE_CONFIG_DIR`, or without one, and its link names the other running sessions of the folder, without the detached ones;
    - only the starter's message that is exactly the link's `CODE#STATE` is taken: it is moderated and passed to the process, and the link's message turns into the result, as new;
    - `User`'s `/login` is ignored, and an admin's, one in a session that is not running and one with a missing project folder are refused; none starts a process;
    - a newer `/login` replaces a sign-in that waits for its code, and one while a code is checked is refused;
    - with fake timers, a sign-in ends 10 minutes after `/login` without a code and 1 minute after its code without a result; each deadline kills the process;
    - the service's stop ends a sign-in and kills its process, and ends within its wait for the last edits while `claude` shows no link and ignores SIGTERM;
    - the watcher, in `test/unit/claude-code.test.ts`, kills a process that ignores SIGTERM with SIGKILL at the end of its stdin;
    - a missing `claude`, an exit without a link and without stderr, and Claude Code's refusal of a code are reported;
    - the stop line at a usage limit links to the organization's usage page for an account of type `claude_team` and of type `claude_enterprise`.
- `test/unit/agents.test.ts`:
  - the cards of agents and workflows;
  - the runs of named agents and teammates;
  - the messages to Claude held until the end of their turns;
  - `named`;
  - `agentsLine` with the names of working agents.
- `test/unit/hook.test.ts`: the hooks.
  - In these tests, the Stop hook reads the model of its answer from the end of a sparse 3 GiB transcript.
    It finds the model even when the answer's entry is written after the hook started.
  - The UserPromptSubmit hook marks a prompt as typed only when its record has the origin `human`.
    Task notifications, messages of other sessions and channel prompts are not marked.
    A typed prompt is marked also when the transcript is created with its entry 30 reads after the hook started, as after a user's own prompt hook of 3 s.
    The hook sends the one-line note of each kind of Claude Code's own prompt.
    It sends none for a typed or a channel prompt or a teammate's message.
    A note stays on one line when the sender's name has a line break or a control character.
    A prompt that reaches a running turn is found by its queued command or its own later entry, and it is marked mid-turn, with the time of its own later entry, also when the turn's first entry is out of the tail and only its tool results are in it.
    Its record is taken by its text, past a meta entry with the same prompt ID; a prompt with the text of the turn's own prompt waits while it is queued.
    A typed prompt still queued after the reads is typed and mid-turn.
    The hook sends the note of Claude Code's own prompt also when a later prompt with its text is still queued after the reads, as a repeated monitor event.
    The records follow sessions recorded with Claude Code 2.1.322 on 2026-11-12.
  - The tool hooks send a step for each tool use of the main conversation:
    - at its start, with its text from the tool's input and paths relative to the session's folder;
    - at its end, with ✅, ❌ or ⏹️ and the duration,
      or with `(in background)` for a launch in the background and for the Monitor tool.

    Grep and Glob show the pattern, then the path.
    A tool use of a subagent or of this plugin, or without its ID or tool, sends no step.
  - The PostCompact hook sends the line of a compaction with its trigger and token counts, also when the boundary is written 30 reads after the hook started.
    It sends nothing for an input with `agent_id`, for a subagent's boundary, for a boundary older than 60 s and for one stamped more than 5 s after the hook started.
    The SessionStart hook of a compaction sends no model.
  - The PermissionRequest hook sends a tool prompt with its preview, the subagent's type and `terminalOnly` for an artifact, prints the decision of the service's stream, and sends nothing for this plugin's tools, a question without questions, a subagent's question, plan and artifact, an MCP server's form and a run that is not interactive.
    It sends Claude's question, the plan and an MCP server's link, and prints the question's input with its answers, the plan's input, and `accept` or `decline` for the link.
  - The StopFailure hook sends the failure without an answer, with the automatic continue noted after the error entry, or with the usage menu open in Claude Code's record; the Notification hook sends its type and text.
    The hook makes the stop lines of agents and teammates with `alert`.
  - The Stop hook sends the usage of its turn: the time from the turn's first prompt entry to the answer, the output tokens of its distinct responses without earlier turns and subagents, and the context of the answer's response, `2 min 13 s · 1.6K output tokens · 535K tokens in context`.
    It finds the prompt entry also when it is more than 1 MiB back, and sends no usage past 64 MiB, without a prompt ID or for a synthetic answer.
    The PostModelSwitch hook marks its model as a switch.
  - The hook tests check `toolUses` of a Stop hook, counted by the tool results with its prompt ID, also for a blank answer and after a prompt added to the turn with its own prompt ID, and without the tool uses of a later turn, `compacted` before the search for the note of PostCompact, `newContext` after `/clear` and `/resume`, the task ID of a monitor of a WebSocket at the lead's PostToolUse of `Monitor`, and none for a monitor of a command, a result without a task ID or a subagent's monitor, and the IDs of the monitors among the background tasks of the lead's Stop, also none, and nothing without the list or for a teammate.
  - The hooks send the events of a named agent and a teammate with its record at each event:
    - its messages, report and stop in full;
    - a teammate's StopFailure as its stop with the error type, and another agent's as the session's failure;
    - its approved shutdown;
    - nothing for another structured message or without a record.

    The lead's `SendMessage` step:
    - is `→ @TO: SUMMARY` for a named agent or a teammate of the session's records, by name in any letter case or ID;
    - is `🔧 SendMessage` for another recipient.

    An agent's message to another agent of the records carries that agent's name.
- `test/unit/display.test.ts`: the display hook posts each batch with the session, the process and the batch, returns at once when no service runs and starts none, gives up after 1 s when the service does not answer, and loads only Node modules, `paths.ts` and `service-request.ts`.
- `test/unit/plugin.test.ts`: the plugin files.
- `test/unit/status-line.test.ts`: the status line command prints the model, the effort level, the context, the plan's usage and the free memory and disk, `RAM 12 GB free · disk 7.3 GB free`, in TB, GB with one decimal below 10, or MB, rounded down, with ❗️ after a part below 5% of the memory or 5 GB of disk, and after a usage of 95% or more, also in the end line.
  It reads the disk of the data folder, or of its nearest existing parent when the folder is missing, and sends neither to the service.
  It sends the effort level and the limits with the session, the process and the mark of the status line, prints its line without a service, sends nothing without either, and loads only Node modules, `paths.ts` and `service-request.ts`.
  The weekly part of the end line and the board, `week: 35% 2.3d`, has no-break spaces.
  Its days passed are rounded down to a tenth, with 0.0 before the week's start.
  It is left out without a window, and from the window's reset.
- `test/unit/usage.test.ts`: the hooks module sends the weekly window to `session_measure` when the usage changed.
  It sends none without the window, and passes every measurement on, also when the call fails.
- `test/unit/commands.test.ts`: `parseGoal` and the command menu of a session group.
- The hooks, the session server and the service are tested with the environments of two `claude -p` runs, recorded with Claude Code 2.1.319 in `test/unit/claude-p-runs.jsonl`.
  One run has the entrypoint `claude-vscode` of a VS Code session, and the other is a plain `claude -p` run.

#### End-to-end tests

- `npm run test:e2e`, file `test/e2e/launch.test.ts`, installs a copy of the package with `npm ci` and packs it, as `build.yml` publishes it.
  The test checks these facts:
  - The tarball has no lockfile.
  - Its top-level entries are the build, `node_modules` and the plugin files.
  - Exactly the production packages of `package-lock.json` are in its `node_modules`.
  - Unpacked, with nothing installed, the package runs a hook and the session server with the commands of `hooks/hooks.json` and `.mcp.json`.
  - Installed into a project offline, from the tarball alone, the package keeps its modules in its own folder, and `simplex-mcp` runs.
  - The status line setting, run by `sh`, prints the status line through `status-line.js` of the data folder, which runs the unpacked package's command, with `SIMPLEX_MCP_HOME` and with `~/.simplex-mcp`.
- `npm run test:e2e`, file `test/e2e/service.test.ts`, runs with a local smp-server and xftp-server:
  - An owner joins the Main group and the groups of two sessions, and approves `connect`, `send`, `download` and `leave` there.
    The owner's copies of the sessions' groups have the chat layout `terminal`, and the Main group has none.
    Chats belong to their sessions, and the owner moves one to the other session with `/give`.
    `/list` works after a service restart.
    The short description and the welcome message that the owner set in the Main group stay after the restart.
  - The Main group shows a message of the attached session and the summary after the owner joins.
    The message follows the record file that its `/session` names: working, waiting for you with the card of a permission request, idle, and stopped after it detaches.
    Each change edits the same message and the summary, and `/sessions` replies with the list of sessions.
    The core parses the message's agents line as small print.
  - While files and media are off in a session's group, the card of a `send` of an image is text.
    After the owner's approval, the image message reaches the bot with its caption and its file, and the card is edited as text.
  - While SimpleX links are off in a session's group:
    - A `send` card is posted with the local server's SimpleX link at the end of its code span, because the core does not detect a link whose query is followed by the closing backtick.
    - For a terminal prompt with a SimpleX link, Claude posts `User's prompt was not posted: SimpleX links are not allowed for User in the group of this session; its owners can allow them in the group's preferences.`
    - For an answer with a SimpleX link, `Claude's answer was not posted: SimpleX links are off in the group of this session; its owners can turn them on in the group's preferences.` fills the turn's opening message.
    - A `send` with a preset server's SimpleX link under a standing approval reaches the bot and returns `done`.
      In place of its card, Claude posts `Action 2 was performed; its card was not posted: SimpleX links are off in the group of this session; its owners can turn them on in the group's preferences.`
    - A bot's welcome message has a preset server's SimpleX link, which has no query.
      The `connect` card of that bot is not posted, and neither is a `send` card with that link.
      Claude posts `Action 2: SimpleX links are off in the group of this session; its owners can turn them on in the group's preferences.` and `Action 3: ...` instead.
      Both calls return `failed` with the text after `Action N: `.
  - While SimpleX links are on for admins only in a session's group, Claude's answer with a SimpleX link is posted.
    `User` is a member and can't post the terminal prompt with that link, so Claude posts `User's prompt was not posted: SimpleX links are not allowed for User in the group of this session; its owners can allow them in the group's preferences.`
  - The hooks post a prompt typed in the terminal as `User` and the answer as Claude.
    - The session's first prompt is posted also when its hook starts before the transcript file is created.
      A task notification is not posted by `User`.
      Claude posts its line, `✅ Background command "Build" completed (exit code 0)`.
      For a failed task added to the running turn as a queued command, Claude posts `❌ Background command "Lint" failed with exit code 1`.
      For a compaction of the session after `/compact`, Claude posts `⚙️ Context summarised on request: 399K → 25K tokens` without a quote.
      The group's short description shows the model of the first answer, read from the transcript.
    - Claude replies `Session 1 is not running.` to an owner's message to a session without Claude Code.
      The reply has no quote when the message is as long as the member's core sends.
      With the session attached, the service passes the owner's message to the session's channel stream.
      `User` does not post it again, raw or in the channel tag, and Claude quotes it in the answer.
    - The owner's reply to Claude's answer `Lint passes.` reaches the stream after the quote line `> Lint passes.`, without the answer's end line, with the answer's ID and the sender `Claude`.
      Before the session attaches, the owner's reaction to Claude's answer `Fixed.` gets `Session 1 is not running.`, quoting `Fixed.`
      With the session attached, the owner's 👍 to `Tests pass.` reaches the stream after the quote line `> Tests pass.`, with the answer's ID as `item` and `replyTo.item` and the sender `Claude`.
      The opening message of its turn quotes `Tests pass.`, and the answer fills it.
      A removed reaction reaches no session.
    - The owner's edit of `Run the linter` reaches the stream as `Run the linter twice`, with the item of that prompt and `edited`.
      A message typed in live mode, `Run`, then `Run the`, reaches the stream once, as `Run the build` when it is sent, without `edited`.
    - A PreToolUse hook of Bash posts `💻 Run the tests` from Claude as a live message, and its PostToolUse hook with 2018 ms updates it to `💻 Run the tests ✅ 2.0 s`, no longer live and not edited.
    - The answers fill the opening messages of their turns, which quote the owner's prompts.
      For the owner's `Summarize`, the opening message is live; two runs of `dist/display.js` stream `Summary:` and `All green.` into it, and it stays live.
      At the Stop hook of `Fix the build`, the answer ends with the end line `!- Done in 2.0 s · 861 output tokens · 36K tokens in context · RAM N GB free · disk N GB free!`, with the usage from the transcript.
      Each other answer ends with an end line too.
      After a status line report, the Stop hook of `Summarize` completes its message with the end line.
      The end line has ` · week: 61% 6.9d` before the memory and the disk.
      The message is no longer live and not edited, and the answer is not posted again.
  - Claude reacts with ✅ to an owner's `/goal Fix the build`, and the service passes it to the session's stream.
    After the hooks of its turn, Claude posts `↻ goal reminder` in small print as a reply to the `/goal` message, and the service passes the reminder from Claude to the stream, in reply to that message.
    After the owner turns off the group's reactions, the core refuses Claude's reaction with `feature not allowed Message reactions`, and Claude replies to `/goal clear` with `✅ Goal cleared` in small print.
  - Hooks with a new session ID, from the process of an attached session, post in that session's group.
    After the owner approves a tool-use card, the service sends `allow` on the session's stream.
    After the owner's `/approve N all` of the next card, Claude replies `` Approved `Bash` for the rest of this session by Alice. /revoke Bash ``, and the stream gets the approved tools and `allow`.
    A contact and a group that accept after `connect` returned `connected: false` are in the session's `list`.
    Mode `host` applies after the owner approves its card, and no mode is written to session.json.
    After a service restart, a prompt sent before the session attached again is passed to the session, without `Session 1 is not running.`
  - A member joins the Main group with an owner's link:
    - The member sees the Main group's short description and welcome message of trust, and Claude posts the join there.
    - The member joins a session's group as an admin with `/join`.
      Claude posts the rights of an admin there, with the `/observer` command.
    - The member prompts and approves a tool-use card in the session's group, even after removal from the Main group.
      Claude replies `Unknown command.` to the member's `//compact`, and the session does not get it.
    - A member added to the session's group with a group link, as a member, prompts.
      Claude posts the rights of a member for that member.
      Claude refuses that member's `/pending` and `/!ls` once each, with the same text.
    - A file of `reply` reaches the group at once.
      After the owner turns off the group's files, the next one fails with `Files and media are off in the group of this session; its owners can turn them on in the group's preferences.`
    - Each join is posted once, in the Main group and in the session's group.
    - The owner makes the added member an admin in the app.
      Claude posts the admin's rights, and the member's `/pending` then works.
    - With the command of a join post, the owner makes that member an observer.
      Claude replies with the observer's rights, and the member's app then refuses to send.
    - The observer's reaction reaches the owner and no session.
      The reaction of the member from the Main group to the tool-use card reaches the session.
    - After a change of the model, the group's files stay off, because Claude updates the group's profile from its current state.
    - `reset-owners` replaces the Main group at once while the owner is in it, without the owner's approval.
      Run without a terminal, it says to run `link` in a terminal.
      Run in a terminal, it prints the new link with its QR code.
    - Both members from the Main group keep their roles in the session's group, and they still prompt and approve there.
  - An admin from the Main group approves all messages to a chat, and Bash for the rest of the session.
    After the owner's `/observer` of that admin, `/list` shows the chat without the approval and no approved tool, and the session's stream gets an empty list of approved tools.
    Claude replies `No member ID in this group.` to `/observer` of a member who has sent `/join 1` but has not joined yet.
    The member then joins as an admin.
  - A data folder of 0.3.0, whose `User` has the peer type `agent`, starts with `User` as `human`, and the hub's contact of `User` gets `human` too.
    An owner who then joins a session's group sees Claude with `agent` and `User` with `human`.
  - A new session has no chats.
  - A stdio session starts the service.
    It recovers after the service is killed during a call.
    It starts the service again and attaches without a call.
  - A SessionStart hook is ended with its descendants while its service starts, as Claude Code ends its hooks when it exits.
    The service keeps starting, and the next session start shows the link of that service.
  - A Main group named `SimpleX MCP` is renamed `Claude Control` at the next start of the service with the default options.
- `npm run test:e2e`, file `test/e2e/opencode.test.ts`, runs opencode 1.19.5 with the plugin, a local smp-server and a local model. It downloads opencode on Linux to `node_modules/.cache` and checks its SHA-256; elsewhere, or for another version, set `OPENCODE=/path/to/opencode`:
  - A prompt of the group runs in the session, which has the SimpleX tools and the instructions. Its text is posted live, with the end line.
  - A permission is a card, approved and rejected in the group. An approval with `all` in a subagent's card lets the next use run without a card. A card shows the folder of a command.
  - The card of an interrupted turn, also of a subagent, ends, its request is rejected in opencode, and it can't be approved.
  - Each session of one process has its own group and approvals, and so has a second process of the project.
  - A question is answered with a tap, with a reply, and in opencode first, which ends its card.
  - A prompt typed in opencode is posted by `User`. A prompt of the group runs with the agent that the session has.
  - A subagent has a message with its end. A failure is posted with its text.
  - After a restart of opencode, the group reaches the same session.
  - A command without plain steps is refused, asks when it is passed to a shell, and one with plain steps runs when the rules allow them.
  - A file outside of the project is read by its own name after a request, and not through a link. It is added neither to a read beside instructions nor to the prompt of a subagent.
  - The card of an edit shows the diff when the rules allow to read the file, and otherwise its number of lines.
  - The commands take `--opencode`, without which the service of opencode is refused. The link of the Main group stays out of the model's requests.

### Time of the display hook

Claude Code shows each batch of Claude's text in the terminal only after the display hook returns.
To measure the hook, run `node dist/display.js` with a MessageDisplay input and `SIMPLEX_MCP_HOME` of a folder with `service.token` and an HTTP server on `service.sock` that answers 200 at once, alternating with `node -e 0`.
On 2026-11-13, at a load average of 20, 20 runs of each took a median of 113 ms, from 76 to 172 ms, for the hook and 63 ms for `node -e 0`.
The median difference was 49 ms.

### Checks in a real session

In a session started as in step 2 above:

1. At the session start, Claude Code shows `SimpleX MCP: scan this QR code with the SimpleX app and tap Join to supervise your agents in "Claude Control":`, a QR code and the link.
   Ask Claude which link was shown at the session start.
   Claude doesn't know it.
   If Claude Code refuses `plugin:simplex@inline` with the development flag, checks 3, 5, 6, 7, 8, 21 and 22 wait for the published plugin and `plugin:simplex@simplex-chat`.
2. Scan the QR code in the SimpleX app and tap Join.
   In "Claude Control", tap the invitation to "1 · `<folder>`" and join it.
   The group opens in the Flat layout, and Group info › `Chat theme` › `Chat layout` shows `Flat (chat)`.
   "Claude Control" is shown in your own layout.
3. Send `Reply with the word ready.` in "1 · `<folder>`".
   The answer comes from Claude, as a reply to your message.
   In an app that shows peer types in groups, Claude has the agent placeholder, three dots, and `User` the person placeholder.
4. Type a prompt in the terminal.
   It appears in the group from `User`, and the answer appears from Claude.
   Record whether a prompt from the group also appears from `User`, because Claude Code's documentation does not say whether a channel prompt runs the UserPromptSubmit hook.
   - Ask Claude to run `sleep 5` with Bash in the background.
     When the task ends, its notification does not appear from `User`; Claude posts a line in small print that starts with ✅ instead.
   - Ask Claude to start a background agent that replies with one word, and to schedule a one-time prompt with CronCreate two minutes ahead.
     Each appears as one line in small print from Claude.
   - While Claude runs a foreground command, type a prompt in the terminal: it appears from `User`.
   - Ask Claude to read a file and run `sleep 12` with Bash.
     A line from Claude appears for each step when it ends, `📖 Read PATH` and `💻 ...`, in small print.
     Each line has its duration and no ✅.
     The sleep's line appears 10 s after its start, shown as live, and is completed with `12 s` without an edited mark.
   - With an app that supports silent messages, the lines, the notes and Claude's texts do not alert, and an answer posted as a new message, with its end line, does.
5. Send `Count from 1 to 300, one number per line.` in the group, and at once send `Reply with the word two.`
   The second prompt waits in Claude Code's queue.
   Claude quotes the first message in the answer with the numbers, and the second message in the answer `two`.
   Neither prompt appears from `User`.
   The hub chooses the quote of each answer by the start times of the Stop and UserPromptSubmit hooks, and this check confirms that.
   - Then reply to Claude's answer of check 3 with `Say it again in capitals.`
     Claude answers in capitals with the word of check 3, as a reply to your message.
   - Send a photo, and reply to it with `What is in this photo?`
   - In the transcript, the tag of the first reply contains `reply_to_from="Claude"`, and its content starts with `> ` and that answer; the content of the second starts with `> image: ` and the photo's file name.
6. React 👍 to Claude's answer of check 3.
   Claude answers as a reply to that answer, and `User` posts nothing.
   In the transcript, the tag has `reply_to` equal to `item`, and its content is `> ` and that answer, with 👍 on the next line.
   - Remove the reaction, and nothing happens.
   - Send `Count from 1 to 300, one number per line.`, and react ❤ to that message while Claude counts.
     Claude answers the reaction in the next turn, as a reply to that message.
7. Send `//help` in the group.
   A one-line message that starts with `/` is a command of the group, so Claude replies `Unknown command.`, and the session gets nothing.
   - Send `!git status`.
     The session gets it as a prompt, and Claude answers it.
   - Claude Code never runs a command from a channel prompt.
     Claude Code 2.1.319 was checked on 2026-11-08 with a test channel.
     It ran neither a command nor a shell command from a channel prompt that started with `/` or `!`, and it passed the text to Claude in the `<channel>` tag.
     After `/model sonnet`, the model was unchanged, and after `!echo`, no file was written.
     In the code of Claude Code 2.1.322, a channel message is queued as a prompt with `skipSlashCommands` set.
     Claude may act on such a text with its tools, such as Bash, under the tool-use approval of check 8.
8. Send `Run ls with Bash.` in the group.
   The terminal shows the permission dialog, and Claude posts the card ``I want to use `Bash`: ...`` with `/approve N, /approve N all or /reject N` in the group.
   - Tap `/approve N`, and `ls` runs.
   - Ask again and tap `/reject N`, and Claude reports the refusal.
   - Answer a third request in the terminal.
     When the turn ends, Claude ends its card with `Ended.`
   - Then ask for `ls` again and tap `/approve N all`: Claude replies that Bash is approved for the rest of this session.
   - Ask for `pwd` with Bash: it runs without a card and without the terminal's dialog.
   - Ask Claude to append a line to `.bashrc` in the project folder with Bash: the terminal shows the dialog, and the card has the line that Bash is approved and Claude Code still asks.
   - Send `/revoke Bash`, and the next Bash use gets a card again.
   - Approve Bash for the session once more, exit, and start with `--continue`: the next Bash use gets a card.
   - Checked on 2026-11-13 with Claude Code 2.1.323 in `claude -p` runs: a PreToolUse hook of type `mcp_tool` that answers `allow` let Bash and a Write of `notes.txt` run, and Claude Code still refused a Write of `.bashrc`; with the plugin loaded from its folder, the hook called `plugin:simplex:simplex/pre_tool_use` before a Bash use, and its empty answer left the decision to Claude Code.
9. The short description of the group shows `MODEL · effort LEVEL` after the first answer.
   It shows the model in a session started with `--resume` too, because the Stop hook reads the model of the answer from the transcript.
   - After `/model` in the terminal, the description shows the new model, and Claude posts `Model changed to MODEL` in small print.
   - A change of the effort level shows at the next tool step or answer, with `Effort changed to LEVEL` before it.
   - The end line of each answer shows the turn's time, output tokens and tokens in context.
   - With a Claude subscription, in Claude Code 2.1.286 or later, without the status line setting:
     - use a session where Claude Code lists the plugin's tools as deferred;
     - from the second answer, the end line has `week: N% D.Dd`, and so does the session's message on the board;
     - with a second session logged in to another account, its message shows that account's week after its email.
   - Then start the session with the status line setting of [REFERENCE](REFERENCE.md#status-line)
     in a settings file passed by `--settings`:
     - the terminal shows the status line with the plan's usage;
     - each end line has `week: N% D.Dd`;
     - `/effort` posts its line at once;
     - a prompt with `ultrathink` posts no effort line.
   - This was checked with Claude Code 2.1.322 on 2026-11-11, in `claude -p` runs with a Stop hook from `--settings`.
     The answer's entry in the transcript, of type `assistant` with `message.model`, was written 26 to 71 ms after the hook started.
     The SessionStart hook got no `model`.
   - Run `/compact` in the terminal.
     Claude posts `⚙️ Context summarised on request: PRE → POST tokens` a few seconds after the summary, and the description keeps the session's model.
   - Start Claude Code with `--agents '{"small": {"description": "A small agent", "prompt": "Read the files you are given.", "model": "haiku", "autoCompactWindow": WINDOW}}'`, WINDOW the smallest that Claude Code accepts, and ask Claude to have `small` read large files until its context is summarised.
     Claude posts no line for that compaction, and the description keeps the session's model.
10. Run `/clear`, and then send `Reply with the word cleared.` in the group.
    The answer comes in the same group, and no group "2 · `<folder>`" appears.
11. Stop the service: `kill $(cat /tmp/simplex-mcp-test/service.lock)`.
    After 30 seconds, without a tool call, send `Reply with the word back.` in the group.
    The answer comes in the group.
12. Exit Claude Code.
    Within 10 minutes, while the service runs, send a message in the group.
    Claude replies `Session 1 is not running.`
13. Start Claude Code again as in step 2, with `--continue`.
    No new group is opened at the session start, and a prompt from "1 · `<folder>`" reaches the session.
    - In a second terminal, start Claude Code as in step 2 with `--continue` in the same folder: its session start shows `SimpleX MCP: Claude Code process PID already uses the SimpleX group of this conversation.` with the PID of the first, a prompt from the group reaches only the first, and `/clear` in the second opens no group.
    - Exit the first: the group shows `⏹️ Claude Code ended (process PID).` within 10 seconds, and within 30 seconds `▶️ Claude Code started (process PID).` with the PID of the second, and a prompt from the group reaches the second.
14. In a second terminal, start Claude Code as in step 2 in another folder, and exit it.
    The group "2 · `<other folder>`" appears.
    - In the first session, `/resume` that session, and send `Reply with the word resumed.` in "1 · `<folder>`".
      The answer comes there.
    - Exit, and start Claude Code with `--resume` of that session.
      A prompt from "2 · `<other folder>`" reaches it.
15. In another folder, run `SIMPLEX_MCP_HOME=/tmp/simplex-mcp-test claude -p "Call the list tool of the simplex server." --plugin-dir /tmp/simplex-plugin`.
    No new group appears, and the answer contains `This Claude Code run is not interactive, so it has no SimpleX group`.
    This was checked with Claude Code 2.1.322 on 2026-11-11, with a folder that held only the unpacked package.
    The answer contained the text, and the folder had no `node_modules/.package-lock.json`, the record of an npm install.
16. Record which values of `CLAUDE_CODE_SESSION_ATTENDED` the hooks and the MCP servers of a run get.
    Write the MCP config and the hook settings:

    ```
    echo '{"mcpServers": {"dump": {"command": "node", "args": ["-e", "require(\"fs\").writeFileSync(\"/tmp/env-mcp.json\", JSON.stringify(process.env))"]}}}' > /tmp/env-mcp-config.json
    echo '{"hooks": {"SessionStart": [{"hooks": [{"type": "command", "command": "node -e \"require(\\\"fs\\\").writeFileSync(\\\"/tmp/env-hook.json\\\", JSON.stringify(process.env))\""}]}]}}' > /tmp/env-settings.json
    ```

    Run `claude -p "Reply with ok." --strict-mcp-config --mcp-config /tmp/env-mcp-config.json --settings /tmp/env-settings.json` twice.
    Run it once in a terminal, and once from the Bash tool of the session of step 2, with `CLAUDE_CODE_ENTRYPOINT=claude-vscode` before it.
    After each run, `grep -o '"CLAUDE_CODE_SESSION_ATTENDED":"[01]"' /tmp/env-hook.json /tmp/env-mcp.json` shows the values.
    The results with Claude Code 2.1.319 on 2026-11-08:
    - In a terminal, the hook got `0`, and the MCP server got no value.
    - From the Bash tool, the hook got `0`, and the MCP server got `1`, the value of the session whose Bash tool ran it.
      The hook's `CLAUDE_PID` is the parent process of the MCP server.

    For the second run, the plugin's SessionStart hook marks that process in the service, and the service refuses its session server.
17. From the Bash tool of the session of step 2, run `CLAUDE_CODE_ENTRYPOINT=claude-vscode SIMPLEX_MCP_HOME=/tmp/simplex-mcp-test claude -p "Call the list tool of the simplex server." --plugin-dir /tmp/simplex-plugin` in another folder.
    No new group appears, and the answer contains `This Claude Code run is not interactive, so it has no SimpleX group`.
18. Load the plugin from settings, as in [Shared settings](REFERENCE.md#shared-settings), with a plugin registry of its own:

    ```
    mkdir -p /tmp/simplex-plugins/.claude-plugin
    cp -r /tmp/simplex-plugin /tmp/simplex-plugins/plugin
    echo '{"name": "simplex-local", "owner": {"name": "Test"}, "plugins": [{"name": "simplex", "source": "./plugin"}]}' > /tmp/simplex-plugins/.claude-plugin/marketplace.json
    echo '{"extraKnownMarketplaces": {"simplex-local": {"source": {"source": "directory", "path": "/tmp/simplex-plugins"}}}, "enabledPlugins": {"simplex@simplex-local": true}}' > /tmp/shared-settings.json
    ```

    In another folder, run `CLAUDE_CODE_PLUGIN_CACHE_DIR=/tmp/claude-plugins-test SIMPLEX_MCP_HOME=/tmp/simplex-mcp-test claude -p "Call the list tool of the simplex server." --settings /tmp/shared-settings.json`.
    The answer contains `This Claude Code run is not interactive, so it has no SimpleX group`.
    With `CLAUDE_CODE_PLUGIN_CACHE_DIR` set, Claude Code registers the marketplace outside `~/.claude/plugins`.
    The results with Claude Code 2.1.322 on 2026-11-11:
    - The answer contained the text.
    - `/tmp/claude-plugins-test/known_marketplaces.json` listed `simplex-local`.
    - The plugin's folder had no `node_modules/.package-lock.json`.
    - With the same keys in `.claude/settings.json` of the folder, and without `--settings`, the run had no tool of the plugin.
19. Start Claude Code as in step 2 with an empty data folder and a machine name: `SIMPLEX_MCP_HOME=/tmp/simplex-mcp-fresh SIMPLEX_MCP_MACHINE=laptop claude --plugin-dir /tmp/simplex-plugin --dangerously-load-development-channels plugin:simplex@inline`.
    Exit it before the QR code shows.
    Start it again the same way.
    The QR code shows within seconds, for the group "Claude Control - laptop".
    Stop that service: `kill $(cat /tmp/simplex-mcp-fresh/service.lock)`.
20. With the session of step 2 running and a second session started as in step 2 in another folder, the Main group shows one message for each, with the Claude account, the model and the effort, and the summary `2 sessions` with their state emojis.
    - After `/goal` with a condition, the message and the session group's short description show `goal set`, and `goal met` once it is met.
    - After a recap, as when the terminal loses focus at the end of a turn, the message and the group's description show it.
    - Ask Claude to run `sleep 20` with Bash: its message shows 🟢 working.
    - Send `Run ls with Bash.` in its group: the line shows 🟠 waiting for you, 1 approval; tap `/approve N`, and it shows 🟢 working, then 🔴 idle when the turn ends.
    - Press Esc during a turn: the line shows 🔴 idle within 2 seconds, although Claude Code runs no Stop hook.
    - Ask Claude to run `sleep 60` with Bash in the background: after its turn ends, the line shows ⚙️ working in the background until the command ends.
    - Ask Claude to ask you a question with AskUserQuestion: the line shows ⛔️ waiting for you in Claude Code.
    - Exit the second Claude Code: its message shows ⚪ stopped.
      `/sessions` replies with the list of sessions, the stopped one in its last line, `⚪ Not running: `.
    - Ask Claude for a background Explore agent and a foreground agent.
      Each gets a live message in small print in the session group, `🤖 TYPE · DESCRIPTION`,
      with `since HH:MM UTC`, its start time; after an edit, also its steps, tokens and last step as of that edit.
      The board message shows `🤖 2 agents working`.
      After Claude's turn ends while the background agent works, the board message's first line shows 🤖 agents working, and the summary 🤖.
      Pause one agent on a long `sleep` without a timeout.
      After 10 minutes its message shows `⚠️ no step since HH:MM UTC`, the time of that step's start.
      The board message shows `1 stalled since HH:MM UTC`, the same time.
      Each message ends with ✅, its time, steps, tokens and result, and the agent's notification posts no line.
    - Run a two-phase workflow: one message shows its start time, and the board message its phase with done/total.
      The message ends with ✅ and each phase with done/total.
21. Send `Read README.md, say what you are doing before each step, and then summarize it in 30 lines.` in the group.
    An empty message from Claude appears at once, below your message and without a quote, since your message is the group's last, with typing dots.
    Claude's first remark or step fills it, and each later remark and the answer appear from their first line, growing by whole lines, at most every 3 seconds.
    The steps' lines appear between them.
    Each message ends without an edited mark.
    The answer's message ends with `Done in`, the turn's time and tokens in small print, and the chat list shows the answer.
    In the terminal, Claude's text appears by whole lines.
    - Then send `I can't find the step where you opened the file.`
      Claude finds it with `search` and replies with `reply` to its line of the step `📖 Read README.md`, and a tap on the quote scrolls to it.
22. Send `Name a fruit.` in the group, and after the answer edit that message to `Name a vegetable.`
    Claude answers with a vegetable, as a reply to your message.
    In the transcript, the second tag has the same `item` as the first and `edited="true"`.
    - Edit it into `/list`, and nothing happens.
    - Turn on live mode in the app, type `Name a colour.` slowly, and send it.
      Claude answers once, after you send it, and the transcript has one tag with `Name a colour.`
23. Send `Ask a general-purpose subagent to run ls with Bash.` in the group.
    Claude posts ``Subagent `general-purpose` asks to use `Bash`: ...`` with `/approve N, /approve N all or /reject N`, and the terminal shows no dialog yet.
    - Tap `/approve N`, and `ls` runs.
    - Ask again and tap `/reject N`: the subagent reports the refusal.
    - Send `Run ls with Bash.`: only the channel's card appears, one card for the prompt.
    - Ask Claude to read a claude.ai artifact made by someone outside your organization: Claude posts ``I want to use `Artifact`, and Claude Code takes its approval only in its terminal:`` with `Approve it there, or /reject N here.`; `/approve N` gets `Action N is approved only in Claude Code's terminal.`, and `/reject N` closes the terminal's dialog.
    - Start Claude Code without the channel flag and ask for `ls` with Bash: a card appears about 3 seconds after the dialog, and `/approve N` runs `ls`.
24. Ask Claude to ask you which of two libraries to use with AskUserQuestion: the card has `/answer N 1` and `/answer N 2`; tap one, and the terminal's dialog closes with that answer.
    - Ask again and answer by a reply to the card.
    - Ask Claude to plan a small change in plan mode: Claude posts the plan and the card as a reply to it; reply with a change, and Claude keeps planning; then `/approve N`, and record the permission mode after it.
    - Reach a usage limit, or use a local fake API that answers 429 with a usage limit: the ⛔ line appears, with the menu sentence when Claude Code opens its usage menu; close the menu in the terminal and send a message once the limit is lifted.
    - Start a sandboxed command that needs network access: the ⏸️ line appears about 6 seconds after the dialog.
25. Send `/goal Answer with the next number from 1 to 3, one number per answer. After 3, the goal is completed.` in the group: Claude reacts ✅ and answers `1`, `2` and `3`, each answer followed by `↻ goal reminder` except the last, and `goal completed` follows `3`.
    The transcript has a `tool_use` of `mcp__plugin_simplex_simplex__goal` with `status: "completed"`.
    - Send `/goal Ask me which colour to use, and write it into colour.txt.`: Claude asks, and `goal blocked: …` follows the answer, with no reminder.
    - Reply `blue`: `▶️ Goal resumed` appears, `colour.txt` has `blue`, and `goal completed` follows.
    - Record the Claude Code version, the date, and whether Claude loaded the tool with ToolSearch before its first call.
26. Named agents.
    Ask Claude to start a teammate `reviewer` that reads a file and reports to Claude.
    The group shows:
    - `🤖 @reviewer · …`, edited with its steps;
    - its result, or its message without a result, in full as `@reviewer: …` with the name in bold;
    - then `idle since HH:MM UTC`.
27. Reply to that message.
    Claude sends it to reviewer, with the step `→ @reviewer: …`.
    Reviewer's answer is posted as `@reviewer: …`.
    - Send `@reviwer hi`: Claude asks whom you meant.
28. Ask Claude to start a named background agent.
    At its end, its message shows ✅ and its result.
    `@NAME continue` reaches it through Claude, and a new message shows it working.
    - Ask Claude to shut reviewer down: its message ends with ✅.
      `@reviewer hi` resumes it through Claude, with a new message, working.
29. Ask Claude to start an unnamed background subagent: its message is `🤖 TYPE · DESCRIPTION`, as before.
30. With reviewer idle, stop the service: `kill $(cat /tmp/simplex-mcp-test/service.lock)`.
    Reviewer's message ends with ⏹️.
    After the service starts again, reviewer's next event posts a new message `🤖 @reviewer`.
    Its answer is posted as `@reviewer: …`.
31. Make a teammate's turn end at an API error, as with a model it may not use or a local fake API that answers 529.
    Its message ends with ❌ and the error. The group shows none of these:
    - an alert;
    - an `@NAME:` post of the error;
    - a `⛔ Claude Code stopped` line.

    At a usage limit, the alert `⛔ Teammate "NAME" stopped: …` is posted once, and its message shows it idle.
    Record from `service.log` and the hook's input which hooks ran:
    - StopFailure with the teammate's `agent_id`, and no SubagentStop;
    - whether the lead's prompt hook got the failed idle notification.

    - Stop the teammate from the terminal while it works: its message shows it idle.
      Record whether a SubagentStop without `last_assistant_message` ran.
32. Stop the service: `kill $(cat /tmp/simplex-mcp-test/service.lock)`.
33. Ask Claude, in one message, for two foreground Explore agents that each run `sleep 5` with Bash ten times.
    - While they run, Claude posts nothing else.
      Each agent's message is not edited while the agent works.
      The two messages keep their order at the end of the group and stay read.
    - Send `hi` in the group: at its next edit, each agent's message moves below the last other message.
    - With nothing after the board in "Claude Control", ask Claude to run `sleep 20` with Bash:
      the session's message shows 🟢 in place, without a notification,
      and at the end of the turn 🔴, moved to the end of the group, with a notification.
      Send `Run ls with Bash.` in the group: the message moves to the end with 🟠 and notifies.
    - Run `/model` twice within a minute, start an agent, and stop the service as in check 32 while it works:
      its message ends with ⏹️ and its latest steps, and the group's short description shows the second model.
34. Reach a usage limit of a Claude subscription in a session.
    - The session's message shows `⏱️ N · NAME: LIMIT until YYYY-MM-DD HH:MM UTC`, as `weekly limit`,
      moved to the end of "Claude Control", with a notification.
    - Start a teammate on a long task, and let Claude's turn end before the limit is reached:
      when the teammate stops at the limit, the message shows `LIMIT of 1 agent until …`;
      at Claude's next request, refused too, it shows Claude's limit.
    - After the reset, or after Claude's next answer, it shows Claude Code's state again.
    - Record `quotaLimits` of the last assistant entry of the transcript.
35. Sign-in from the session group: this check switches the Claude account of every Claude Code session of the session's config folder on this computer.
    To keep your account, start both sessions below with `CLAUDE_CONFIG_DIR=/tmp/claude-login-test`, after `CLAUDE_CONFIG_DIR=/tmp/claude-login-test claude auth login` in a terminal.
    - Start a second session as in step 2 in another folder, with the same `CLAUDE_CONFIG_DIR`.
    - Send `/login` in "1 · `<folder>`": Claude replies with the link and ``All sessions of `<config folder>` switch, 2 too.``; no browser opens on the computer.
    - Open the link on the phone, sign in with another account, and paste the code that claude.ai shows: the code's message shows as moderated, and the link's message turns into `✅ Signed in as EMAIL.` at the end of the group.
    - Within seconds, the short description of both groups shows the new email; send a prompt in each group, and record whether each answer came from the new account, as `/status` in its terminal shows.
    - Send `/login` twice: the first link's message turns into `⏹️ Replaced by a newer /login.`
      Wait 10 minutes without a code: the second turns into `⏹️ Sign-in timed out.`
    - Send `/login` from a member who joined by `/join` as an admin: Claude replies `Only owners can use /login.`
    - At a usage limit with Claude Code's usage menu open, the stop line asks for Esc in the terminal: `/login` with another account, Esc in the terminal, and a message continue the session.
    - On macOS, start both sessions again with `CLAUDE_CONFIG_DIR=/tmp/claude-login-test/`, with the trailing slash, and sign in by `/login`: both answer from the new account.
    - Send `/login`; before the code, run `pgrep -fl 'auth login'`: it lists the process. Run `kill -9 $(cat /tmp/simplex-mcp-test/service.lock)`: within a second, `pgrep -fl 'auth login'` lists nothing.
    - Record the Claude Code version, the date and the system; on macOS, which keychain items `Claude Code-credentials` with a suffix changed at each sign-in.
