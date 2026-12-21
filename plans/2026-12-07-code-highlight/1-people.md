# Code highlighting and diffs of Claude's edits

Part 1 of the plan, for people.

- Decisions: [2-decisions.md](2-decisions.md).
- Open questions: [questions.md](questions.md).

A rule with a question in its source is a proposal until that question is answered: it states the recommended option.

Paths:
- Kotlin: `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`;
- iOS: `apps/ios/`;
- core: `src/Simplex/Chat/`;
- plugin: `packages/simplex-chat-mcp/`.

Lines are of master 676efa9bc, except where a section names another commit.

## 1. Problem

In a Claude Code session group, code in Claude's answers is drawn in one colour.
An edit is shown by its file and duration only, `✏️ Edit src/hub.ts 29 ms`.
The change itself is seen only in the terminal.
The owner asked for syntax highlighting and git diffs (D1, D7), as one feature (D3).

![Highlighting: today and after](images/1-01-today-after.svg)

![Diffs: today and after](images/1-08-diffs-today-after.svg)

Highlighting today:

| What | Today |
|---|---|
| A fenced block | Parsed by the core, with its language |
| The language in the apps | Decoded with the block, unused by the views |
| The code card | Monospace, scrolled sideways, with a copy button |
| Card colours | One for each theme |
| Inline code, `like this` | Monospace at the text size, in the text colour, without a background |
| The same card elsewhere | Drawn by the same view |
| Session groups | Created in the terminal layout; Claude's answers are posted as Claude wrote them |
| Libraries | The highlighter is new code in the core (D16); the apps add no library |

- A fenced block: the core parses ```` ``` ```` and `~~~` fences.
  The language is the first word after the opening fence. Code lines are not parsed for other markdown.
  - The block: core `Markdown.hs:88, 98, 251`.
  - The fences and the language: core `Markdown.hs:674-683, 830-837`.
- The language in the apps: Kotlin `model/ChatModel.kt:5651`; iOS `Shared/Views/Chat/ChatItem/MsgContentView.swift:962`.
- The code card on Android and desktop:
  - monospace at 0.875 of the text size, unwrapped, scrolled sideways;
  - padding 12 × 8;
  - corners 12 × the roundness setting;
  - a copy button on hover or tap;
  - the card in the quote colour of a sent or received message.
  - Kotlin `views/chat/item/MarkdownBlocks.kt:71, 134-137, 233-272`, `views/chat/item/FramedItemView.kt:546-547`.
- The code card on iOS: SF Mono at 0.875 of the text size; the same card; in the terminal layout as wide as the code.
  - iOS `Shared/Views/Chat/ChatItem/MsgContentView.swift:962-966, 1123-1125, 1135-1170`.
  - iOS `Shared/Views/Chat/ChatItem/FramedItemView.swift:452-453`.
- Card colours of received messages; user themes and wallpapers have their own:
  - light `#ececee`;
  - dark `#373739`;
  - SimpleX `#36394a`;
  - black `#29292b`.
  - Kotlin `ui/theme/Theme.kt:683-758`, `views/helpers/ChatWallpaper.kt:44-239`.
- Inline code: core `Markdown.hs:407-415`; Kotlin `model/ChatModel.kt:5550`;
  iOS `Shared/Views/Chat/ChatItem/MsgContentView.swift:659-661`.
- The same card elsewhere: message versions in item info, the profile description, the welcome message.
  - Kotlin `views/chat/ChatItemInfoView.kt:67-68`, `views/chat/item/TextItemView.kt:75-96`.
  - Kotlin `views/chat/group/WelcomeMessageView.kt:158`.
  - iOS `Shared/Views/Chat/ChatItemInfoView.swift:334`, `Shared/Views/Chat/ChatItem/MsgContentView.swift:472`.
  - iOS `Shared/Views/Chat/Group/GroupWelcomeView.swift:63`.
- Session groups: plugin `src/hub.ts:2107, 1479-1487, 2282-2284`.
- Libraries: the Kotlin app's Markdown renderer draws Markdown files, and the iOS app's Ink parses operator conditions.
  - `apps/multiplatform/common/build.gradle.kts:79-81`.
  - `apps/ios/SimpleX.xcodeproj/project.pbxproj:1617-1623`.

Diffs today:

| What | Today |
|---|---|
| The line of a step | Posted live, in small print and silent, when a tool use of the main conversation starts |
| Edit, Write, NotebookEdit | `✏️ Edit PATH`, `✏️ Write PATH` |
| A subagent's edits | Named in its one progress message |
| A subagent's edits in Claude Code's terminal | One line per tool use, without the diff |
| What the hook gets at the end of a step | The tool's result, as `tool_response` |
| The size of a message | About 15,000 bytes |

- The line of a step: completed with its duration, ❌ or ⏹️ when the tool use ends.
  - Lines of 32095e85f: plugin `src/hook.ts:641-648`, `src/hub.ts:1159-1178, 1435-1448`, `REFERENCE.md:687-694`.
- Edit, Write, NotebookEdit: the path is relative to the session's folder; plugin `src/hook.ts:769-774`.
- A subagent's edits: named in its one progress message, `now: ✏️ Edit PATH`, and counted in its steps at its end.
  - Lines of 32095e85f: plugin `src/hook.ts:355, 667-671`, `src/agents.ts:173-185`.
- A subagent's edits in Claude Code's terminal: one line per tool use, while it works and after its end,
  also with ctrl+o; the main conversation's edits are drawn with their diffs (D13); Claude Code 2.1.311.
- What the hook gets at the end of a step:
  - The PostToolUse hook gets the tool's result as `tool_response`.
    The plugin reads the results of Agent and Workflow from it today.
  - Claude Code 2.1.311 declares `structuredPatch` in the results of Edit and Write: the hunks of the change.
  - In the transcripts, a hunk contains the 3 unchanged lines around a change that git shows.
  - For a new file, the hunks are empty and `content` contains the file.
  - Plugin `src/hook.ts:720-729`, `hooks/hooks.json:9-10`.
- The size of a message: plugin `src/tools.ts:193, 2007-2010`.

The plugin's steps changed on master after 32095e85f; this section is checked again before the diffs are built.

Real use, from the Claude Code transcripts of the owner's agent machine:
- Code blocks, five sessions: 684 fenced blocks in Claude's answers, 477 of them (70%) without a tag.
  About 33,000 inline code spans. The tags by count: [1-05](images/1-05-languages.svg).
- Tags when asked (D5): 12 prompts through `claude -p` (Claude Code 2.1.311, Opus), 4 of them with tool use.
  - Without an instruction, 21 of 31 blocks were tagged; the 10 others were output and plain text.
  - With one added sentence, 31 of 31:
    - `sh`: 15;
    - `text`: 7;
    - `yaml`: 3;
    - `haskell`: 2;
    - `python`, `cabal`, `diff` and `json`: 1 each.
- Edits, 2026-10-12 to 2026-12-07:

![Real use of edits](images/1-09-diffs-real-use.svg)

## 2. User stories

- U1: the owner, reading Claude's answers in a session group, on desktop, Android or iOS, in a light or dark theme.
  - Outcome: sees the structure of code at a glance, its classes in their own colours (R1).
- U2: the owner, when Claude shows a change as a `diff` block.
  - Outcome: sees added and removed lines in their own colours.
- U3: anyone who sends or receives tagged code in any chat.
  - Outcome: sees it in the same colours, in both layouts, in sent and received messages.
- U4: the owner, following a session in its group while Claude works, on desktop or phone.
  - Outcome: sees each change Claude makes to a file, as git diff shows it, under the step that made it.
- U5: the owner, away from the app while Claude works.
  - Outcome: gets no alert for diffs; one alert per turn, at its end, as today.

## 3. Product surface

A code block tagged with a highlighted language, in a message, in the classic and terminal layouts:
- Today: one colour.
- After: its tokens in colours (R1; colours: D2; languages: D16).

A code block tagged with another language, such as `python`:
- Today: one colour.
- After: strings and comments in colour (R5, D17).

A code block tagged `text`:
- Today: one colour.
- After: as today (R5, D17).

A code block of Claude's:
- Today: tagged, as the plugin asks since simplex-chat#8534: the language for code and commands, `text` for output (R7).
- After: as today.

A code block without a tag:
- Today: one colour.
- After: strings and comments in colour (R5, D15).

Inline code:
- Today: monospace, one colour.
- After: strings and comments in colour (R5, D15).

Message versions in item info, the profile description, the welcome message:
- Today: the same card as in messages.
- After: the same as in messages (R3).

The card, its look and its copy button:
- Today: as in section 1.
- After: unchanged (R2).

The message of an Edit or a Write of Claude's own steps:
- Today: the line `✏️ Edit PATH 29 ms`.
- After: the line, then the diff of the change in a `diff` block, in the same message (R8, R9).

A diff longer than a message is today:
- Today: –.
- After: whole, in the step's message, sent as one long message (R11).
  Longer than a long message: cut, with the last line `… N more lines` (R11).

A new file:
- Today: the line `✏️ Write PATH 3 ms`.
- After: the line, then all the file's lines as added (R11).

A failed, refused or interrupted edit:
- Today: the line with ❌ or ⏹️, or without an end.
- After: as today (R10).

A subagent's edits:
- Today: named in its progress message, `now: ✏️ Edit PATH`.
- After: as today, without diffs (R8).

NotebookEdit, and a command that changes files:
- Today: its line.
- After: as today (R8).

Plain text, today and after:
- the chat list;
- quotes;
- the compose box;
- notifications.

On iOS, in GitHub's colours (D2):

![iOS](images/1-07-ios.svg)

Claude's tags, and a block without a tag (D5, D15):

![Untagged blocks](images/1-02-untagged.svg)

Claude's own edit with its diff, and a subagent's edits named in its progress message (D13):

![Whose edits](images/1-10-diffs-whose.svg)

A long diff (D10), and a new file (D11):

![A long diff](images/1-11-diffs-long.svg)

![A new file](images/1-12-diffs-new-file.svg)

GitHub's colours (D2) in light and dark themes:
[1-03](images/1-03-colours-light.svg), [1-04](images/1-04-colours-dark.svg).

## 4. Flows

Highlighting:

```mermaid
flowchart LR
  T["Message text"] --> F{"A fenced block?"}
  F -->|"no"| P["Drawn as today"]
  F -->|"yes"| L{"Its tag names a highlighted language? (D16)"}
  L -->|"text"| C["Card in one colour, as today (D17)"]
  L -->|"another language or no tag"| G["Card with strings and comments in colours (D15, D17)"]
  L -->|"yes"| H["Card with its tokens in colours of the light or dark theme (D2)"]
```

A live answer is parsed again on each update, as today.
An open block is code to the end of the text received (`plans/2026-10-13-block-markdown.md:178`).
So colours are added as the text is received.

Diffs:

```mermaid
flowchart LR
  S["Edit or Write starts"] --> L["Live line: ✏️ Edit PATH"]
  L --> E{"How it ends"}
  E -->|"done"| D["The line with its duration, then the whole diff, in one message"]
  E -->|"failed or interrupted"| X["The line with ❌ or ⏹️, no diff"]
  E -->|"refused: no end"| R["The line, completed at the turn's end, no diff"]
```

## 5. Principles and rules

Each rule names the stories it serves and its source.

- R1 (U1, U2, U3; D1; classes and colours: D2; languages: D16).
  A fenced block whose tag names a highlighted language is drawn with its tokens in colours:
  - comments;
  - keywords;
  - types;
  - strings;
  - numbers;
  - in a `diff` block, its added, removed and header lines.
- R2 (U1, U3; D1). Only the colour of the code changes. Copy copies the text without colours.
  The card's look is unchanged:
  - colour;
  - corners;
  - padding;
  - font and size;
  - sideways scroll;
  - copy button.
- R3 (U3; D1; the card is drawn there by the same view, section 1). The code card is highlighted wherever it is drawn:
  - messages in both layouts, sent and received;
  - message versions in item info;
  - the profile description;
  - the welcome message.
- R4 (U1, U3; D2). The colours depend on whether the theme is light or dark.
  So they are the same on every card colour of that kind, the user's own theme colours included.
- R5 (U1, U3; D15, D17; languages: D16). Only strings and comments are coloured in these places:
  - a block without a tag;
  - a block tagged with a language not highlighted by R1, other than `text`;
  - inline code.

  The rules are those that most languages share:
  - a string is `"…"` within a line, or `'…'` within a line that neither starts nor ends inside a word;
  - a comment runs to the line end from `#` followed by a space or from `//`, at a line start or after a space;
  - a comment runs to the line end from `#!` or from `--` followed by a space, at a line start;
  - a comment is also `/* … */` that starts at a line start or after a space.

  A block tagged `text` is drawn as today, since Claude tags output with it (R7).
- R6 (U1, U3; D1). The same rules on iOS, Android and desktop.
- R7 (U1; D5). The plugin asks Claude to write a language tag on every code block:
  the language for code and commands, `text` for output and other text.
- R8 (U4; D7, D9, D13). When an Edit or a Write of Claude's own steps ends, its line is completed with its duration.
  The diff of its change is added below it, in the same message.
  A subagent's edits, NotebookEdit and commands that change files are shown as today, without diffs.
- R9 (U4; D7, D9). The diff is in git's form, in a `diff` block:
  - each hunk starts with `@@ -OLD,N +NEW,M @@`;
  - removed lines start with `-`, added lines with `+`;
  - the 3 unchanged lines around them start with a space;
  - the step's line contains the file's path, so git's header lines of the file are left out.
- R10 (U4; D7). Only changes that were made are shown: a failed, refused or interrupted edit is shown without a diff.
- R11 (U4; D10, D11, D14). A diff is posted whole.
  - One longer than a message is today is sent as one long message, of at most about 120 KB.
  - A diff longer than a long message is cut at a line end within the limit, and its last line is `… N more lines`.
  - A new file is shown as all its lines added, under `@@ -0,0 +1,N @@`.
- R12 (U5; D8). A diff is silent, as every post of a tool use.
- R13 (U2, U4; D3, D7). The diffs change only the plugin.
  Their colours come from R1, and the folding of long messages from the Read more plan.

## 6. System design

Highlighting (D16):

```mermaid
flowchart LR
  P["Core: markdown parser<br/>fence and language, as today<br/>new: the token class of each code segment"]
  K["Android and desktop<br/>colour of each class by the theme"]
  I["iOS<br/>colour of each class by the theme"]
  M["Message text"] --> P
  P -->|"formatted text and blocks, in the item's JSON"| K
  P -->|"formatted text and blocks, in the item's JSON"| I
```

The message protocol is unchanged: the tokens are found from the text where the text is parsed today.

Diffs: the plugin's hook makes the step's final text, and the service posts it as today.
It is sent as a long message when the text is longer than a message is today.

```mermaid
flowchart LR
  CC["Claude Code: PostToolUse of Edit or Write<br/>with tool_response.structuredPatch"]
  H["Plugin hook: the step's final text =<br/>the line, its duration, the diff block"]
  S["Plugin service: the step's live message updated<br/>live off, silent; a long message when needed"]
  A["Apps: the line and a code card, in colours (R1)"]
  CC --> H
  H -->|"POST /turn {step: {id, text, end}}"| S
  S --> A
```

Order of work:
- the tags (R7): merged in simplex-chat#8534;
- highlighting: rules written here, in the core (D16), built as part 3 states;
- the diffs: wait for long messages and for the plugin to send them (D12).
  Long messages: simplex-chat#8555, branch `ep/long-messages-2x`, `plans/2026-12-13-long-messages/`.

```mermaid
flowchart LR
  T["The plugin asks Claude for tags (R7): merged, #8534"]
  G["GHC 9.14 merged"] --> B["D16: rules written here, in the core"]
  B --> HL["Highlighting: core and apps"]
  LM["Long messages merged"] --> PS["The plugin sends long messages"]
  PS --> DF["Diffs: the plugin's hook"]
```

## 7. Core types

The classes of tokens, sent from the core to the apps, beside `BlockToken` in core `Markdown.hs` (D16):

```haskell
data CodeToken
  = Comment
  | Keyword
  | TypeName
  | StringLiteral
  | NumberLiteral
  | AddedLine
  | RemovedLine
  | HunkHeader
```

Only `Comment` and `StringLiteral` are used in the places of R5 (D15, D17).
A code segment of the formatted text carries the classes of its parts (part 3, section 1).

The type that crosses the plugin's hook and service is unchanged; the final `text` of a step contains the diff
(plugin `src/protocol.ts:193-197`):

```typescript
interface Step {
  id: string
  text: string
  end?: boolean
}
```
