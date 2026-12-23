# Code highlighting and diffs of Claude's edits

Part 1 of the plan, for people.
The decisions are in [2-decisions.md](2-decisions.md), the specification in [3-spec.md](3-spec.md).

## 1. Problem

In a Claude Code session group, code in Claude's answers is drawn in one colour.
An edit is shown by its file and duration only, such as `✏️ Edit src/hub.ts 29 ms`.
Its change is seen only in the terminal.
The owner asked for syntax highlighting and git diffs, as one feature (D1, D3, D7).

![Highlighting: today and after](images/1-01-today-after.svg)

![Diffs: today and after](images/1-08-diffs-today-after.svg)

## 2. User stories

- U1: the owner reads Claude's answers in a session group, in any app and theme: sees the structure of code at a glance.
- U2: the owner reads a change that Claude shows as a `diff` block: sees added and removed lines in their own colours.
- U3: anyone sends or receives code in any chat: sees it in the same colours, in both layouts, sent and received.
- U4: the owner follows a session while Claude works: sees each change to a file, as git diff shows it, under its step.
- U5: the owner is away from the app while Claude works: gets no alert for diffs, one per turn at its end, as today.

## 3. Product surface

| What | Today | After |
|---|---|---|
| A code block tagged with a highlighted language, such as `sh` | One colour | Its tokens in colours (R1) |
| A code block tagged with another language, such as `python` | One colour | Strings and comments in colour (R5) |
| A code block tagged `text` | One colour | As today (R5) |
| A code block without a tag | One colour | Strings and comments in colour (R5) |
| Inline code, `like this` | Monospace, one colour | Strings and comments in colour (R5) |
| The code card and its copy button | Today's look | Unchanged (R2) |
| An Edit or a Write of Claude's own steps | Its line, `✏️ Edit PATH 29 ms` | The line, then the diff (R8, R9) |
| A diff longer than a message | – | One long message (R11) |
| A diff longer than a long message | – | Several messages, in order (R11) |
| A new file | Its line, `✏️ Write PATH 3 ms` | The line, then all its lines as added (R11) |
| An edit that made no change | Its line with ❌ or ⏹️, or without an end | As today, without a diff (R10) |
| A subagent's edits | Named on its card as its last step | As today, without diffs (R8) |
| Other changes of files, such as NotebookEdit | Their lines | As today (R8) |

![iOS, in GitHub's colours (D2)](images/1-07-ios.svg)

![Claude's tags, and a block without a tag (D5, D15)](images/1-02-untagged.svg)

![Claude's own edit with its diff, and a subagent's card without diffs (D13)](images/1-10-diffs-whose.svg)

![A subagent's card, as the plugin shows it today (D19)](images/1-13-subagent-card.svg)

![A long diff, in several messages (D18)](images/1-11-diffs-long.svg)

![A new file, all its lines added (D11)](images/1-12-diffs-new-file.svg)

GitHub's colours (D2): [light themes](images/1-03-colours-light.svg), [dark themes](images/1-04-colours-dark.svg).

## 4. Flows

A live answer is parsed again on each update, as today, so colours are added as the text is received.

The diff of an edit:

```mermaid
flowchart LR
  S["Edit or Write"] --> E{"Its end"}
  E -->|"done"| D["Its line with its duration, then the diff"]
  D --> N{"Longer than a long message?"}
  N -->|"no"| M["One message"]
  N -->|"yes"| P["Several messages, in order"]
  E -->|"failed or interrupted"| X["The line with ❌ or ⏹️, no diff"]
  E -->|"refused: no end"| R["The line, completed at the turn's end, no diff"]
```

## 5. Principles and rules

- R1 (U1, U2, U3; D1, D2, D16). A block whose tag names a highlighted language is drawn with its tokens
  in the colours of their classes (section 7).
- R2 (U1, U3; D1). Only the colour of the code changes: the card's look and its copy button are unchanged.
  Copy copies the text without colours.
- R3 (U3; D1). The code card is highlighted wherever a message view draws it:
  - messages in both layouts, sent and received;
  - message versions in item info;
  - the profile description;
  - the welcome message.

  Other texts stay plain, such as the chat list and notifications.
- R4 (U1, U3; D2). The colours depend only on whether the theme is light or dark, the user's own themes included.
- R5 (U1, U3; D15, D17). Only strings and comments are coloured, by rules that most languages share, in:
  - a block without a tag;
  - a block tagged with a language not highlighted by R1, other than `text`;
  - inline code.

  A block tagged `text` is drawn as today, since Claude tags output with it (R7).
- R6 (U1, U3; D1). The same rules on iOS, Android and desktop.
- R7 (U1; D5). The plugin asks Claude to tag every code block: the language for code, `text` for output and other text.
- R8 (U4; D7, D9, D13). When an Edit or a Write of Claude's own steps ends, its diff is added below its line.
  A subagent's edits stay named on its card, without diffs. Other changes of files keep their line only.
- R9 (U4; D7, D9). The diff is in git's form, in a `diff` block, with the 3 unchanged lines around each change.
  Git's header lines of the file are left out, as the step's line names the file.
- R10 (U4; D7). Only changes that were made are shown: an edit that made no change gets no diff.
- R11 (U4; D10, D11, D18). A diff is posted whole:
  - longer than a message, as one long message of up to 16,000 characters;
  - longer than a long message, in several messages in order, each with whole lines in its own `diff` block;
  - for a new file, as all its lines added, under `@@ -0,0 +1,N @@`.
- R12 (U5; D8). A diff is silent, as every post of a tool use.
- R13 (U2, U4; D3, D7). The diffs change only the plugin. Their colours come from R1.

## 6. System design

```mermaid
flowchart LR
  CC["Claude Code: an Edit or a Write ends"] --> H["Plugin hook: the step's line and its diff"]
  H --> S["Plugin service: one message, or several (R11)"]
  S --> M["Message text"]
  U["People's messages"] --> M
  M --> P["Core: the class of each part of code (D16)"]
  P -->|"the item's JSON"| A["Apps: the colour of each class, by the theme (R4)"]
```

The message protocol is unchanged: the core finds the classes where it parses the text today.

## 7. Core types

The classes of tokens, sent from the core to the apps (D16):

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
A code segment of the formatted text contains the classes of its parts (part 3, section 1).
The step that the plugin's hook sends to its service is unchanged; its final text contains the diff.
