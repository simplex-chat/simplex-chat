# Edit flag of commands in messages

## Problem

In a chat with a bot, a tap on a command in a message sends the command at once.
A mis-tap sends a command that the person did not mean to send,
and a bot has no way to offer a command that the person checks or completes before sending.

## Change

A quoted command followed directly by flags, `/'cmd args'edit`, is one command with these flags.
A tap on a command with the flag `edit` puts `/cmd args` in the message box;
a tap on other commands sends them, as before.

### Syntax

```
command = "/" word | "/'" text "'" [flags]
flags   = flag *("," flag)
flag    = 1*("a".."z")
```

- `edit` is the only known flag.
- Other flags are parsed and ignored, so that a message with flags added later keeps its command.
- Flags follow only a quoted command: an unquoted command ends at white space.
- A comma not followed by a flag, and any other character after the flags, is text after the command.
- A message of one line that starts with `/` is one command of the whole line, as before,
  except a line that starts with `/'`: it is parsed as any text, so the text after a quoted command is not part of it.

| Text | Command | `edit` | Text after the command |
|---|---|---|---|
| `send /'filter 1'edit` | `filter 1` | true | |
| `send /'filter 1'edit, then` | `filter 1` | true | `, then` |
| `send /'filter 1'edit,later.` | `filter 1` | true | `.` |
| `send /'filter 1'later` | `filter 1` | false | |
| `send /'filter 1'Edit` | `filter 1` | false | `Edit` |
| `send /filter edit` | `filter` | false | ` edit` |
| `/'filter 1'edit` | `filter 1` | true | |
| `/'filter 1'edit now` | `filter 1` | true | ` now` |
| `/'filter 1'` | `filter 1` | false | |
| `/'filter 1' and more` | `filter 1` | false | ` and more` |
| `/'filter 1` | none: text | | |
| `/filter 1` | `filter 1` | false | |

### Core

- `Format` (Markdown.hs): `Command {commandStr :: Text, edit :: BoolDef}`.
- `commandTextP` parses the flags after the command;
  `prefixedStringP` takes the text of the command from the parsed input, so that the text includes the flags.
- `parsedMarkdown`: the rule of one command of the whole line does not apply to a line that starts with `/'`.
- JSON: `edit` is encoded always and decoded as false when absent, as `singleStar` of `Bold`.
- Generated files: bot API types (bots/api/TYPES.md, TypeScript and Python types).
- bots/README.md: the flag in the section on commands in messages.

### Apps

- Android, desktop and iOS decode `edit`.
- A command with `edit`, in a chat where commands are tapped, is drawn as `/cmd args`, in the style of a command,
  followed by the pencil icon of edited messages, a quarter of the font size apart.
- A tap on it replaces the draft with `/cmd args`, the cursor at its end.
- Android and desktop: the tap also focuses the message box, and Android opens the keyboard, as a reply does.
  iOS: the tap does not focus the box, as a reply does not (NativeTextEditor.swift:74-84).
- While a live message, a voice recording or a send is in progress, the tap does nothing
  (`commandReplacesDraft` of `ComposeState`).
- In the full-screen view of a message, a tap that replaces the draft also closes the view.
- iOS: a tap on a finished voice draft deletes its file, as cancelling a recording does.
- Android and desktop: the chat view passes the focus requester of the message box to the items;
  on Android the requester focuses the field and shows the keyboard, as a reply does.
- Android and desktop: `MarkdownText` takes the action of the tap;
  the chat view passes it to the items in `ItemContext` and to the full-screen view.
- iOS: the chat view passes the action to the items as an environment value; the full-screen view inherits it.
- Android and desktop: the icon is inline content of the text, joined to the command by a word joiner;
  the display text that selection uses includes both, in chats where commands are tapped.
- iOS: the icon is an SF Symbol image in the text, joined to the command by a word joiner;
  in the string that locates taps, the image is a character of the image's width.

```mermaid
flowchart LR
  T["tap on a command"] --> E{"edit"}
  E -- false --> S["the command is sent"]
  E -- true --> L{"live message, voice recording or send in progress"}
  L -- yes --> N["nothing changes"]
  L -- no --> M["the draft is replaced by the command"]
  M --> B["the message box is focused"]
  M --> F{"full-screen view"}
  F -- yes --> C["the view is closed"]
```

## Older apps

An older app parses the text with its own core.

| Text | Chat where commands are tapped | Other chats |
|---|---|---|
| `send /'filter 1'edit` | `send /filter 1edit`: `/filter 1` drawn as a command, `edit` as text; a tap sends `/filter 1` | the text as written |
| `/'filter 1'edit`, the whole message | `/'filter 1'edit` drawn as a command; a tap sends `/'filter 1'edit` | the text as written |

## Decisions

ep, 2026-12-25:
- the drawing: the command followed by the pencil icon, as rendered;
- flags: as built, separated by commas; unknown flags parsed and not drawn;
- a line that starts with `/'`: parsed as any text, so text after the command is not sent with it;
- a tap while a live message or a voice recording is in progress: nothing; otherwise the draft is replaced;
- after the tap: the message box focused and the keyboard opened, as for a reply;
  iOS: as a reply, without focus; focus on iOS is a later, separate change;
- quotes of replies: as built;
- the docs: no statement on older apps.

ep, 2026-12-27:
- a tap while a send is in progress: nothing, on all platforms,
  as while a live message or a voice recording is in progress.

## Tests

- `/SimpleX chat markdown/`: the texts of the table, and their markdown text equal to the parsed text.
- `/JSON Tests/`: `edit` encoded, and decoded as false when absent, in the tagged and Swift forms.
- `/commands with the edit flag from a bot/`: a bot sends `Change /'filter 2'edit or keep /'filter 1'`;
  the event of the received message is recorded in tests/fixtures/api/commands/edit-flag.json.
- Desktop, on the recorded event, in the chat view:
  - the message is drawn as `Change /filter 2`, the pencil, ` or keep /filter 1`;
  - the text that selection maps to the message is the drawn text;
  - a tap on `/filter 2` puts `/filter 2` in the message box, focuses it and sends nothing;
  - while a live message, a voice recording or a send is in progress, the tap changes nothing;
  - in the full-screen view, the tap passes `/filter 2` to the message box and closes the view.
- iOS, on the recorded event: the drawn text, the action of each command, and the text that each tap uses;
  the width of the line that locates taps equals the drawn width;
  `commandReplacesDraft` is false only while a live message, a voice recording or a send is in progress.
- Snapshots of the message in a chat with a bot: desktop on the recorded event, iOS on the same markdown.
