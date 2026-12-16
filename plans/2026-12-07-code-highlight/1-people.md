# Code highlighting and diffs of Claude's edits

Part 1 of the plan, for people. Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

A rule with a question in its source is a proposal until that question is answered: it states the recommended option.

Paths: Kotlin `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`, iOS `apps/ios/`, core `src/Simplex/Chat/`, plugin `packages/simplex-chat-mcp/`.

## 1. Problem

In a Claude Code session group, code in Claude's answers is drawn in one colour, and an edit is shown by its file and duration only, `✏️ Edit src/hub.ts 29 ms`; the change itself is seen only in the terminal. The owner asked for syntax highlighting and git diffs (D1, D7), as one feature (D3).

![Highlighting: today and after](images/1-01-today-after.svg)

![Diffs: today and after](images/1-08-diffs-today-after.svg)

Highlighting today:

| What | Today | Code |
|---|---|---|
| A fenced block | The core parses ```` ``` ```` and `~~~` fences. The language is the first word after the opening fence. Code lines are not parsed for other markdown. | [Markdown.hs:88](../../src/Simplex/Chat/Markdown.hs#L88), [:98](../../src/Simplex/Chat/Markdown.hs#L98), [:251](../../src/Simplex/Chat/Markdown.hs#L251), [:674-683](../../src/Simplex/Chat/Markdown.hs#L674-L683), [:830-837](../../src/Simplex/Chat/Markdown.hs#L830-L837) |
| The language in the apps | Decoded with the block, unused by the views | Kotlin [model/ChatModel.kt:5651](../../apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/model/ChatModel.kt#L5651); iOS [MsgContentView.swift:962](../../apps/ios/Shared/Views/Chat/ChatItem/MsgContentView.swift#L962) |
| The code card, Android and desktop | Monospace at 0.875 of the text size, unwrapped, scrolled sideways; padding 12 × 8; corners 12 × the roundness setting; a copy button on hover or tap; the card in the quote colour of a sent or received message | [views/chat/item/MarkdownBlocks.kt:71](../../apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/MarkdownBlocks.kt#L71), [:134-137](../../apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/MarkdownBlocks.kt#L134-L137), [:233-272](../../apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/MarkdownBlocks.kt#L233-L272), [views/chat/item/FramedItemView.kt:546-547](../../apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/FramedItemView.kt#L546-L547) |
| The code card, iOS | SF Mono at 0.875 of the text size; the same card; in the terminal layout as wide as the code | [MsgContentView.swift:962-966](../../apps/ios/Shared/Views/Chat/ChatItem/MsgContentView.swift#L962-L966), [:1123-1125](../../apps/ios/Shared/Views/Chat/ChatItem/MsgContentView.swift#L1123-L1125), [:1135-1170](../../apps/ios/Shared/Views/Chat/ChatItem/MsgContentView.swift#L1135-L1170), [FramedItemView.swift:452-453](../../apps/ios/Shared/Views/Chat/ChatItem/FramedItemView.swift#L452-L453) |
| Card colours of received messages | Light `#ececee`, dark `#373739`, SimpleX `#36394a`, black `#29292b`; user themes and wallpapers have their own | [ui/theme/Theme.kt:683-758](../../apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/ui/theme/Theme.kt#L683-L758), [views/helpers/ChatWallpaper.kt:44-239](../../apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/views/helpers/ChatWallpaper.kt#L44-L239) |
| Inline code, `like this` | Monospace at the text size, in the text colour, without a background | [Markdown.hs:407-415](../../src/Simplex/Chat/Markdown.hs#L407-L415); Kotlin [model/ChatModel.kt:5550](../../apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/model/ChatModel.kt#L5550); iOS [MsgContentView.swift:659-661](../../apps/ios/Shared/Views/Chat/ChatItem/MsgContentView.swift#L659-L661) |
| The same card elsewhere | Message versions in item info, the profile description, the welcome message | Kotlin [views/chat/ChatItemInfoView.kt:67-68](../../apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/views/chat/ChatItemInfoView.kt#L67-L68), [views/chat/item/TextItemView.kt:75-96](../../apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/views/chat/item/TextItemView.kt#L75-L96), [views/chat/group/WelcomeMessageView.kt:158](../../apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/views/chat/group/WelcomeMessageView.kt#L158); iOS [ChatItemInfoView.swift:334](../../apps/ios/Shared/Views/Chat/ChatItemInfoView.swift#L334), [MsgContentView.swift:472](../../apps/ios/Shared/Views/Chat/ChatItem/MsgContentView.swift#L472), [GroupWelcomeView.swift:63](../../apps/ios/Shared/Views/Chat/Group/GroupWelcomeView.swift#L63) |
| Session groups | Created in the terminal layout; Claude's answers are posted as Claude wrote them | [hub.ts:2107](../../packages/simplex-chat-mcp/src/hub.ts#L2107), [:1479-1487](../../packages/simplex-chat-mcp/src/hub.ts#L1479-L1487), [:2282-2284](../../packages/simplex-chat-mcp/src/hub.ts#L2282-L2284) |
| Libraries | The Kotlin app's Markdown renderer draws Markdown files, and the iOS app's Ink parses operator conditions. A highlighter is new code or a new dependency in every option of Q6. | [common/build.gradle.kts:79-81](../../apps/multiplatform/common/build.gradle.kts#L79-L81), [SimpleX.xcodeproj/project.pbxproj:1617-1623](../../apps/ios/SimpleX.xcodeproj/project.pbxproj#L1617-L1623) |

Diffs today:

| What | Today | Code |
|---|---|---|
| The line of a step | Posted live, in small print and silent, when a tool use of the main conversation starts; completed with its duration, ❌ or ⏹️ when it ends | [src/hook.ts:641-648](../../packages/simplex-chat-mcp/src/hook.ts#L641-L648), [src/hub.ts:1159-1178](../../packages/simplex-chat-mcp/src/hub.ts#L1159-L1178), [:1435-1448](../../packages/simplex-chat-mcp/src/hub.ts#L1435-L1448), [REFERENCE.md:687-694](../../packages/simplex-chat-mcp/REFERENCE.md#L687-L694) |
| Edit, Write, NotebookEdit | `✏️ Edit PATH`, `✏️ Write PATH`, the path relative to the session's folder | [src/hook.ts:769-774](../../packages/simplex-chat-mcp/src/hook.ts#L769-L774) |
| A subagent's edits | Named in its one progress message, `now: ✏️ Edit PATH`, and counted in its steps at its end | [src/hook.ts:355](../../packages/simplex-chat-mcp/src/hook.ts#L355), [:667-671](../../packages/simplex-chat-mcp/src/hook.ts#L667-L671), [src/agents.ts:173-185](../../packages/simplex-chat-mcp/src/agents.ts#L173-L185) |
| A subagent's edits in Claude Code's terminal | One line per tool use, without the diff, while it works and after its end, also with ctrl+o; the main conversation's edits are drawn with their diffs (D13) | Claude Code 2.1.311, its terminal UI |
| What the hook gets at the end of a step | The PostToolUse hook gets the tool's result as `tool_response`; the plugin reads the results of Agent and Workflow from it today. Claude Code 2.1.311 declares `structuredPatch` in the results of Edit and Write: the hunks of the change. In the transcripts, a hunk contains the 3 unchanged lines around a change that git shows. For a new file, the hunks are empty and `content` contains the file. | [src/hook.ts:720-729](../../packages/simplex-chat-mcp/src/hook.ts#L720-L729), [hooks/hooks.json:9-10](../../packages/simplex-chat-mcp/hooks/hooks.json#L9-L10) |
| The size of a message | About 15,000 bytes | [src/tools.ts:193](../../packages/simplex-chat-mcp/src/tools.ts#L193), [:2007-2010](../../packages/simplex-chat-mcp/src/tools.ts#L2007-L2010) |

Real use, from the Claude Code transcripts of the owner's agent machine:
- Code blocks, five sessions: 684 fenced blocks in Claude's answers, 477 of them (70%) without a tag, and about 33,000 inline code spans. The tags by count: [1-05](images/1-05-languages.svg).
- Tags when asked (D5): 12 prompts through `claude -p` (Claude Code 2.1.311, Opus), 4 of them with tool use. Without an instruction, 21 of 31 blocks were tagged; the 10 others were output and plain text. With one added sentence, 31 of 31: `sh` 15, `text` 7, `yaml` 3, `haskell` 2, `python`, `cabal`, `diff` and `json` 1 each.
- Edits, 2026-10-12 to 2026-12-07:

![Real use of edits](images/1-09-diffs-real-use.svg)

## 2. User stories

| | Who, when | Outcome |
|---|---|---|
| U1 | The owner, reading Claude's answers in a session group, on desktop, Android or iOS, in a light or dark theme | Sees the structure of code at a glance: comments, keywords, types, strings and numbers in their own colours |
| U2 | The owner, when Claude shows a change as a `diff` block | Sees added and removed lines in their own colours |
| U3 | Anyone who sends or receives tagged code in any chat | Sees it in the same colours, in both layouts, in sent and received messages |
| U4 | The owner, following a session in its group while Claude works, on desktop or phone | Sees each change Claude makes to a file, as git diff shows it, under the step that made it |
| U5 | The owner, away from the app while Claude works | Gets no alert for diffs; one alert per turn, at its end, as today |

## 3. Product surface

| Where | Today | After |
|---|---|---|
| A code block with a language tag, in a message, in the classic and terminal layouts | One colour | Its tokens in colours (R1; colours: D2; languages: Q6) |
| A code block of Claude's | Mostly untagged | Tagged: the language for code and commands, `text` for output (R7) |
| A code block without a tag | One colour | Strings and comments in colour (R5, D15) |
| Inline code | Monospace, one colour | Strings and comments in colour (R5, D15) |
| Message versions in item info, the profile description, the welcome message | The same card as in messages | The same as in messages (R3) |
| The card: its colour, corners, padding, font, size, sideways scroll and copy button | As in section 1 | Unchanged (R2) |
| The message of an Edit or a Write of Claude's own steps | The line `✏️ Edit PATH 29 ms` | The line, then the diff of the change in a `diff` block, in the same message (R8, R9) |
| A diff longer than a message is today | — | Whole, in the step's message, sent as one long message; longer than a long message, cut, with the last line `… N more lines` (R11) |
| A new file | The line `✏️ Write PATH 3 ms` | The line, then all the file's lines as added (R11) |
| A failed, refused or interrupted edit | The line with ❌ or ⏹️, or without an end | As today (R10) |
| A subagent's edits | Named in its progress message, `now: ✏️ Edit PATH` | As today, without diffs (R8) |
| NotebookEdit, and a command that changes files | Its line | As today (R8) |
| The chat list, quotes, the compose box, notifications | Plain text | Unchanged |

On iOS, in GitHub's colours (D2):

![iOS](images/1-07-ios.svg)

Claude's tags, and a block without a tag (D5, D15):

![Untagged blocks](images/1-02-untagged.svg)

Claude's own edit with its diff, and a subagent's edits named in its progress message (D13):

![Whose edits](images/1-10-diffs-whose.svg)

A long diff (D10), and a new file (D11):

![A long diff](images/1-11-diffs-long.svg)

![A new file](images/1-12-diffs-new-file.svg)

The colour options of D2 are drawn in [1-03](images/1-03-colours-light.svg) and [1-04](images/1-04-colours-dark.svg).

## 4. Flows

Highlighting:

```mermaid
flowchart LR
  T["Message text"] --> F{"A fenced block?"}
  F -->|"no"| P["Drawn as today"]
  F -->|"yes"| L{"Its tag names a highlighted language? (Q6)"}
  L -->|"another language"| C["Card in one colour, as today"]
  L -->|"no tag"| G["Card with strings and comments in colours (D15)"]
  L -->|"yes"| H["Card with its tokens in colours of the light or dark theme (D2)"]
```

A live answer is parsed again on each update, as today; an open block is code to the end of the text received ([plans/2026-10-13-block-markdown.md:178](../2026-10-13-block-markdown.md#L178)). So colours are added as the text is received.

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

| Rule | Stories | Source |
|---|---|---|
| R1. A fenced block whose tag names a highlighted language is drawn with its tokens in colours: comments, keywords, types, strings and numbers; in a `diff` block, its added, removed and header lines. | U1, U2, U3 | D1; classes and colours: D2; languages: Q6 |
| R2. Only the colour of the code changes. The card's colour, corners, padding, font, size, sideways scroll and copy button are unchanged; Copy copies the text without colours. | U1, U3 | D1 |
| R3. The code card is highlighted wherever it is drawn: messages in both layouts, sent and received, message versions in item info, the profile description and the welcome message. | U3 | D1; the card is drawn there by the same view (section 1) |
| R4. The colours depend on whether the theme is light or dark, so they are the same on every card colour of that kind, the user's own theme colours included. | U1, U3 | D2 |
| R5. In a block without a tag and in inline code, only strings and comments are coloured, by rules that most languages share: a string is `"…"` within a line, or `'…'` within a line that neither starts nor ends inside a word; a comment runs to the line end from `#` followed by a space or from `//`, at a line start or after a space, and from `#!` or from `--` followed by a space, at a line start; a comment is also `/* … */` that starts at a line start or after a space. A block in a language that is not highlighted is drawn as today. | U1, U3 | D15; languages: Q6 |
| R6. The same rules on iOS, Android and desktop. | U1, U3 | D1 |
| R7. The plugin asks Claude to write a language tag on every code block: the language for code and commands, `text` for output and other text. | U1 | D5 |
| R8. When an Edit or a Write of Claude's own steps ends, its line is completed with its duration, and the diff of its change is added below it, in the same message. A subagent's edits, NotebookEdit and commands that change files are shown as today, without diffs. | U4 | D7, D9, D13 |
| R9. The diff is in git's form, in a `diff` block: each hunk starts with `@@ -OLD,N +NEW,M @@`; removed lines start with `-`, added lines with `+`, and the 3 unchanged lines around them with a space. The step's line contains the file's path, so git's header lines of the file are left out. | U4 | D7, D9 |
| R10. Only changes that were made are shown: a failed, refused or interrupted edit is shown without a diff. | U4 | D7 |
| R11. A diff is posted whole: one longer than a message is today is sent as one long message, of at most about 120 KB. A diff longer than a long message is cut at a line end within the limit, and its last line is `… N more lines`. A new file is shown as all its lines added, under `@@ -0,0 +1,N @@`. | U4 | D10, D11, D14 |
| R12. A diff is silent, as every post of a tool use. | U5 | D8 |
| R13. The diffs change only the plugin: their colours come from R1, and the folding of long messages from the Read more plan. | U2, U4 | D3, D7 |

## 6. System design

Highlighting (Q6, A recommended):

```mermaid
flowchart LR
  M["Message text"] --> P["Core: markdown parser<br/>fence and language, as today<br/>new: the token class of each code segment"]
  P -->|"formatted text and blocks, in the item's JSON"| K["Android and desktop<br/>colour of each class by the theme"]
  P -->|"formatted text and blocks, in the item's JSON"| I["iOS<br/>colour of each class by the theme"]
```

The message protocol is unchanged: the tokens are found from the text where the text is parsed today. The four options of Q6, with sizes: [1-06](images/1-06-build-options.svg).

Diffs: the plugin's hook makes the step's final text, and the service posts it as today, as a long message when the text is longer than a message is today.

```mermaid
flowchart LR
  CC["Claude Code: PostToolUse of Edit or Write, with tool_response.structuredPatch"] --> H["Plugin hook: the step's final text = the line, its duration, the diff block"]
  H -->|"POST /turn {step: {id, text, end}}"| S["Plugin service: the step's live message updated, live off, silent; a long message when needed"]
  S --> A["Apps: the line and a code card, in colours (R1)"]
```

Order of work: the tags (R7) are a sentence in the plugin and wait for nothing.
Highlighting waits for the answer to Q6; the move to GHC 9.14, which D6 waited for, is merged.
The diffs wait for long messages (branch `ep/message-parts`, `plans/2026-12-05-message-parts/`)
and for the plugin to send them (D12).

```mermaid
flowchart LR
  T["The plugin asks Claude for tags (R7)"]
  G["GHC 9.14 merged"] --> Q6["Q6: how it is built"]
  Q6 --> HL["Highlighting: core and apps"]
  LM["Long messages merged"] --> PS["The plugin sends long messages"]
  PS --> DF["Diffs: the plugin's hook"]
```

## 7. Core types

The classes of tokens, sent from the core to the apps, beside `BlockToken` in `src/Simplex/Chat/Markdown.hs` (Q6 A, recommended):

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

A block without a tag and inline code use only `Comment` and `StringLiteral` (D15). How a code segment of the formatted text is marked with its class is decided in part 3.

The type that crosses the plugin's hook and service is unchanged; the final `text` of a step contains the diff ([src/protocol.ts:193-197](../../packages/simplex-chat-mcp/src/protocol.ts#L193-L197)):

```typescript
interface Step {
  id: string
  text: string
  end?: boolean
}
```
