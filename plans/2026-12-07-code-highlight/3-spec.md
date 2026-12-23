# Code highlighting and diffs of Claude's edits: specification

Part 3, for the agents who implement the work.
- Highlighting (R1 to R6; D2, D15, D16, D17): sections 1 to 8, except section 6.6.
- R7: merged in simplex-chat#8534 (section 6.4).
- The diffs (R8 to R13; D18, D19): section 6.6, coded after long messages are merged (D12).

Paths:
- core: `src/Simplex/Chat/`;
- Kotlin: `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`;
- iOS: `apps/ios/`;
- plugin: `packages/simplex-chat-mcp/`.

Lines are of master 676efa9bc, except where a section names master d7fcafd7a.

## 1. Types

### 1.1. Core, `Markdown.hs`

```haskell
data Format
  = ...
  | Snippet {codeSpans :: Maybe (NonEmpty CodeSpan)}
  | ...
  | Escape
  | CodeLine {spans :: NonEmpty CodeSpan}
  | Markup {token :: BlockToken}
  | Unknown {json :: J.Value}

data CodeToken
  = Comment
  | Keyword
  | TypeName
  | StringLiteral
  | NumberLiteral
  | AddedLine
  | RemovedLine
  | HunkHeader
  deriving (Eq, Show)

data CodeSpan = CodeSpan {from :: Int, to :: Int, token :: CodeToken}
  deriving (Eq, Show)

$(JQ.deriveJSON (enumJSON fstToLower) ''CodeToken)

$(JQ.deriveJSON defaultJSON ''CodeSpan)
```

- `CodeToken` and `CodeSpan` are beside `BlockToken`; the highlighting functions are in `Markdown.hs` too.
- `CodeSpan`: a part of its segment's text, from `from` to `to`, in UTF-16 code units, as Kotlin and Swift count them.
  `SegmentRange`, with the same field names, counts segments.
- `CodeLine`: a line of a code block that has tokens. A line without tokens keeps no format, as today.
- `Snippet`: inline code; `codeSpans` only when it has a string or a comment.
- The JSON of `Format` stays derived as today (`Markdown.hs:1074-1077`).
- JSON of `CodeToken`:
  - `comment`;
  - `keyword`;
  - `typeName`;
  - `stringLiteral`;
  - `numberLiteral`;
  - `addedLine`;
  - `removedLine`;
  - `hunkHeader`.

### 1.2. Kotlin, `model/ChatModel.kt`

```kotlin
@Serializable @SerialName("snippet") class Snippet(val codeSpans: List<CodeSpan>? = null): Format()
@Serializable @SerialName("codeLine") class CodeLine(val spans: List<CodeSpan>): Format()

@Serializable
class CodeSpan(val from: Int, val to: Int, val token: CodeToken)

@Serializable
enum class CodeToken {
  @SerialName("comment") Comment,
  @SerialName("keyword") Keyword,
  @SerialName("typeName") TypeName,
  @SerialName("stringLiteral") StringLiteral,
  @SerialName("numberLiteral") NumberLiteral,
  @SerialName("addedLine") AddedLine,
  @SerialName("removedLine") RemovedLine,
  @SerialName("hunkHeader") HunkHeader
}
```

### 1.3. iOS, `SimpleXChat/ChatTypes.swift`

```swift
case snippet(codeSpans: [CodeSpan]? = nil)
case codeLine(spans: [CodeSpan])

public struct CodeSpan: Decodable, Hashable {
    public var from: Int
    public var to: Int
    public var token: CodeToken
}

public enum CodeToken: String, Decodable, Hashable {
    case comment
    case keyword
    case typeName
    case stringLiteral
    case numberLiteral
    case addedLine
    case removedLine
    case hunkHeader
}
```

### 1.4. Colours (D2, R4)

| Class | Light themes | Dark themes |
|---|---|---|
| `Comment` | `#6e7781` | `#8b949e` |
| `Keyword` | `#cf222e` | `#ff7b72` |
| `TypeName` | `#8250df` | `#d2a8ff` |
| `StringLiteral` | `#0a3069` | `#a5d6ff` |
| `NumberLiteral` | `#0550ae` | `#79c0ff` |
| `AddedLine` | `#1a7f37` | `#3fb950` |
| `RemovedLine` | `#d1242f` | `#f85149` |
| `HunkHeader` | `#6e7781` | `#8b949e` |

The colours of D2's mockups, [1-03](images/1-03-colours-light.svg) and [1-04](images/1-04-colours-dark.svg);
the header lines of R1 take the colour of the mockups' `@@` line.
A theme is light or dark by its base:
- Kotlin: `MaterialTheme.colors.isLight`;
- iOS: the interface style that `Shared/Theme/ThemeManager.swift:136-145` sets for the theme.

## 2. State machines

The prototypes, `.github/measure/CodeTokens.hs` and `CodeGeneric.hs` on `ep/code-highlight-sizes`,
fix the behaviour of sections 2.2 to 2.4, with the changes that these sections state.
They do not fix the structure of the code.

### 2.1. The language of a code block

The tag of a block is the first word after its fence (`Markdown.hs:830-837`).
One `case` on the lowercased tag selects the function of its language:

| Tag | Function |
|---|---|
| `bash` | `shellCode` |
| `console` | `shellCode` |
| `diff` | `diffCode` |
| `haskell` | `haskellCode` |
| `hs` | `haskellCode` |
| `javascript` | `typeScriptCode` |
| `js` | `typeScriptCode` |
| `json` | `jsonCode` |
| `jsx` | `typeScriptCode` |
| `kotlin` | `kotlinCode` |
| `kt` | `kotlinCode` |
| `patch` | `diffCode` |
| `sh` | `shellCode` |
| `shell` | `shellCode` |
| `swift` | `swiftCode` |
| `ts` | `typeScriptCode` |
| `tsx` | `typeScriptCode` |
| `typescript` | `typeScriptCode` |
| `yaml` | `yamlCode` |
| `yml` | `yamlCode` |
| `zsh` | `shellCode` |

```
no tag     -> stringsAndComments (2.4)
text       -> no spans: the block is drawn as today (R5)
other tag  -> stringsAndComments (2.4)
```

Each of these functions takes the code of a block and returns its spans, in UTF-16 code units of that text.

### 2.2. The code of a language

`shellCode`, `haskellCode`, `jsonCode`, `typeScriptCode`, `swiftCode`, `kotlinCode` and `yamlCode`.
Each is a plain function that reads the text once. At each position it dispatches with one `case` on the character
there to small steps that the languages share:
- a line comment, to the line feed;
- a quoted string, with the character after `\` skipped, to the closing quote on the line or to the line feed;
- a block comment between an opening and a closing; with nesting, a separate step;
- a `"""` string, across lines;
- a number;
- a word, then its token: a keyword by the language's keyword `Set`, a type by its first letter.

The steps take the characters they read, such as the quote or the comment markers, and no flags.
The keyword sets are data. The result, by the first rule that matches at a position:
1. A line comment marker of the language; in shell and YAML only after a space, a tab, `;` or a line feed.
   Token `Comment`, to the line feed.
2. The opening of the block comment of the language.
   Token `Comment`, to its closing; openings inside count where the language nests them; to the text end when unclosed.
3. `"""`, where the language has them.
   Token `StringLiteral`, to the next `"""`, across lines; to the text end when unclosed.
4. A quote of the language; in Haskell and YAML, `'` only when the character before is not a name character.
   Token `StringLiteral`, to the same quote on the line, with the character after `\` skipped;
   to the line feed when unclosed.
5. A digit, when the character before is not a name character.
   Token `NumberLiteral`, over the following hex digits, `.`, `_`, `x` and `X`.
6. A letter or `_`: a word of name characters (letters, digits, `_`; in Haskell also `'`).
   Token `Keyword` when the word is a keyword of the language;
   `TypeName` when it starts with an upper-case letter and the language has types; no token otherwise.
7. Another character: no token.

The character before the start is a line feed; after a token, it is the token's last character.
An unclosed string ends at the line feed, an unclosed comment or `"""` at the text end, so each text is read once.

| Language | Line comment | Block comment | Quotes | `"""` | Types |
|---|---|---|---|---|---|
| shell | `#` | – | `"` `'` | – | – |
| Haskell | `--` | `{-` `-}`, nested | `"` `'` | – | yes |
| JSON | – | – | `"` | – | – |
| TypeScript | `//` | `/*` `*/` | `"` `'` `` ` `` | – | yes |
| Swift | `//` | `/*` `*/`, nested | `"` | yes | yes |
| Kotlin | `//` | `/*` `*/`, nested | `"` `'` | yes | yes |
| YAML | `#` | – | `"` `'` | – | – |

Keywords:

```
shell:      if then else elif fi for while until do done case esac in function return local export readonly
            set unset shift exit break continue select time
Haskell:    module import qualified as hiding where let in do case of if then else data type newtype class
            instance deriving forall infixl infixr infix foreign pattern mdo rec proc
JSON:       true false null
TypeScript: abstract as async await break case catch class const continue debugger declare default delete do
            else enum export extends false finally for from function get if implements import in instanceof
            interface keyof let namespace new null of private protected public readonly return set static
            super switch this throw true try type typeof undefined var void while yield
Swift:      actor any as associatedtype async await break case catch class continue default defer deinit do
            else enum extension fallthrough false fileprivate final for func guard if import in init inout
            internal is let mutating nil nonisolated open operator override private protocol public repeat
            rethrows return self Self some static struct subscript super switch throw throws true try
            typealias var weak where while
Kotlin:     abstract annotation as break by catch class companion const constructor continue data do else
            enum false final finally for fun if import in inline interface internal is lateinit null object
            open operator out override package private protected public reified return sealed super suspend
            this throw true try typealias val var vararg when where while
YAML:       true false null
```

The changes to the prototype:
- YAML's keywords are `true false null`, so that keys such as `on:` are not coloured;
- `#` starts a comment in YAML only at a word start, as in shell;
- `'` opens a string in YAML only after a character that is not a name character, as in Haskell,
  so that `it's fine` is not coloured.

### 2.3. Diff lines

`diffCode`, line by line; the token covers the line without its line feed:

```
starts with "@@", "diff " or "index "              -> HunkHeader
starts with "--- " and the next line with "+++ "  -> HunkHeader, both lines
starts with "+"                                   -> AddedLine
starts with "-"                                   -> RemovedLine
otherwise                                         -> no token
```

### 2.4. Strings and comments

`stringsAndComments` (R5), line by line; a block comment continues on the next lines.
At each position, the first rule that matches:
1. `#` followed by a space, a tab, `!` or the line end, at the line start (only spaces and tabs before it);
   or `#` followed by a space, a tab or the line end, after a space or a tab. Token `Comment`, to the line end.
2. `//` at the line start or after a space or a tab. Token `Comment`, to the line end.
3. `--` followed by a space, a tab or the line end, at the line start. Token `Comment`, to the line end.
4. `/*` at the line start or after a space or a tab.
   Token `Comment`, to the next `*/`, across lines; to the text end when unclosed.
5. `"` with a closing `"` on the line, the character after `\` skipped. Token `StringLiteral`, the quotes included.
6. `'` not after a letter or a digit, with a closing `'` on the line that no letter or digit follows.
   Token `StringLiteral`, the quotes included.
7. Another character: no token.

Each line is read in time linear in its length: when a quote of one kind has no closing on its line,
no later quote of that kind on that line opens a string. The tokens are those of rules 5 and 6.

### 2.5. Where the spans are made

In `Markdown.hs`, where the segments are made:
- `fenceP` (`:674-683`): it joins the code of its lines, after `dropColumns`, with line feeds,
  and takes the spans of the block's tag (2.1). It cuts them at each line feed and emits each line as `CodeLine`
  with its spans, or without a format when it has none. The segments are as today, so the range of `CodeBlock`
  (`blockOf`, `:251`) is unchanged.
- `codeSpanP` (`:407-415`): `Snippet` with the spans of `stringsAndComments` of its text.
- `insertBreaks` (`:793-800`): where it splits a `Snippet` at a line feed, its spans are cut there.
  - The spans of the second part move back by the UTF-16 length of the first part plus 1, for the line feed.
  - A span across the line feed, a `/* … */` of rule 4 of section 2.4, is cut into both parts.
  - A part left without spans gets `codeSpans = Nothing`.
- `breakAsText` (`:213`): in a text of more than 2000 markup tokens or without blocks, a `CodeLine` becomes
  a segment without a format, as `Markup` does.

`parseMarkdown` and `markdownP` reach `codeSpanP`, so the terminal's parse (`View.hs:2525`) also computes the spans
of inline code; with `StrictData` (`simplex-chat.cabal:375-376`), they are computed when the segment is built.
`fenceP` is reached only from `documentP`, which only `parsedMarkdown` runs (`:211`).
A message without code runs nothing new.

## 3. Flows

```mermaid
sequenceDiagram
  participant P as Core: parsedMarkdown
  participant F as Core: fenceP, codeSpanP
  participant A as App: message view
  P->>F: the text, parsed as today (Markdown.hs:195-213)
  F->>F: a code block: the spans of its tag (2.1 to 2.4), cut per line (2.5)
  F->>F: inline code: strings and comments (2.4)
  F-->>P: segments with CodeLine and Snippet spans
  P-->>A: formattedText and markdownBlocks, in the item's JSON
  A->>A: each segment: the style of its format, then the colour of each span (1.4)
```

The core parses an item's text when it loads or updates the item; nothing is stored.
So existing messages are coloured as they are shown, and a live message on each update.

## 4. Protocol and API

The message protocol is unchanged.

The chat API, from the core to the apps and bots, gets two formats:

```json
{"type": "codeLine", "spans": [{"from": 0, "to": 2, "token": "keyword"}]}
{"type": "snippet", "codeSpans": [{"from": 5, "to": 9, "token": "stringLiteral"}]}
```

The iOS core writes them in the single-field form of its other formats (`swift` flag, `flake.nix:517-518`).
A snippet without strings or comments is `{"type": "snippet"}`, as today.

Between versions:
- the apps and the core of one release are built together;
- a desktop app with an older version, controlling a newer mobile app, gets the items through its own core
  (`Remote/Protocol.hs:186`). That core decodes `codeLine` as `unknown` (`Markdown.hs:1076-1077`): the line is drawn
  in one colour. It decodes a `snippet` with `codeSpans` as its `Snippet`, without the spans;
- the website draws `codeLine` as text (`website/src/js/simplex-lib.jsc:292-293`) and a snippet as today.

The bot API docs (`bots/src/API/Docs/Types.hs`):
- `CodeSpan`, a record, and `CodeToken`, an enum, in their alphabetical places, each with `deriving instance Generic`;
- the description of `Format`: the format `codeLine` is a line of a code block with the classes of its parts;
  `snippet` `codeSpans`: the classes of the parts of inline code;
  positions in UTF-16 code units, where Python's string indices count code points.

The generated files come from CI's patch only (`docs/CONTRIBUTING.md:99`):
- `bots/api/TYPES.md`;
- `packages/simplex-chat-client/types/typescript/src/types.ts`;
- `packages/simplex-chat-python/src/simplex_chat/types/_types.py`.

## 6. Changes by module

### 6.1. Core

`Markdown.hs`:
- section 1.1;
- the functions of sections 2.1 to 2.4, and the producers of section 2.5;
- `markdownText` (`:998-1039`): `Snippet _` as today, `CodeLine _ -> t`;
- `codeSpanP` and the specs build `Snippet` with its field.

`Styled.hs:44`: `styleFormat (Just f@Snippet {}) s = '`' `wrap` styled f s`.
`CodeLine` falls into the other formats there (`:46`, `:79`): the terminal draws it without colour.

`Help.hs:315`: `markdown (Snippet Nothing) …`.

### 6.2. Kotlin

`model/ChatModel.kt`:
- section 1.2;
- `Format.style` (`:5546-5567`): `is CodeLine -> SpanStyle()`.

`ui/theme/Theme.kt`: the colours of section 1.4.
```kotlin
fun codeTokenColor(token: CodeToken, light: Boolean): Color
```

`views/chat/item/TextItemView.kt`:
```kotlin
fun AnnotatedString.Builder.appendCode(text: String, spans: List<CodeSpan>?, light: Boolean)
```
- It appends the text; each span in `codeTokenColor` of its token; positions out of the text are clamped.
- `MarkdownText` (`:180`) colours code where it draws the text of a message view: when `blockLayout` is on,
  or for a block's range (`range`, from `MarkdownBlocks`). These are the places of R3:
  - `views/chat/item/FramedItemView.kt:546`;
  - `views/chat/item/TextItemView.kt:91`;
  - `views/chat/ChatItemInfoView.kt:67`;
  - `views/chat/group/WelcomeMessageView.kt:158`.

  The chat list, quotes and the compose box draw without `blockLayout` and without colours, as today.
- `MarkdownText` reads `MaterialTheme.colors.isLight` once, before the text is built.
- The segment loop (`:343-475`); `spans` are the format's spans where code is coloured, `null` elsewhere:
  - `is Format.Snippet -> withStyle(ft.format.style) { appendCode(ft.text, spans, light) }`;
  - `is Format.CodeLine -> appendCode(ft.text, spans, light)`.
- `segmentDisplayText` (`:117-140`), `codeText` (`views/chat/item/MarkdownBlocks.kt:224-231`) and
  `hideSecrets` (`platform/NtfManager.kt:134-144`) take the text of a `CodeLine` as of any other format.

Unchanged: the card (R2), in the quote colour of a sent or received message of the theme (R4):
- `views/chat/item/MarkdownBlocks.kt:71, 134-137, 233-272`;
- `views/chat/item/FramedItemView.kt:546-547`;
- `ui/theme/Theme.kt:683-758`.

The snapshot scene of section 7, in desktopTest, where it reads the fixture, draws a chat with Claude's answer
(a tagged block, a block without a tag, a diff, inline code) and a message with inline code only.

### 6.3. iOS

`SimpleXChat/ChatTypes.swift`: section 1.3.

`Shared/Views/Chat/ChatItem/MsgContentView.swift`, `messageText` (`:552-821`):
- a parameter `blockLayout: Bool = false`: the text is drawn in a message view;
  code is coloured when `blockLayout` is on or `range` is given, as in Kotlin;
- `case let .snippet(codeSpans)`: the monospaced font as today, and the spans where code is coloured;
- `case let .codeLine(spans)`: the spans where code is coloured;
- the text of the segment is appended with the `.foregroundColor` of each span, as `NSRange(from, to - from)`,
  clamped to the text's UTF-16 length;
- the colour of a span, resolved by `userInterfaceStyle`; dark themes take the dark column of section 1.4:
  ```swift
  private func codeTokenColor(_ token: CodeToken) -> UIColor
  ```

The calls that draw a message view's block pass `range` already:
`MsgContentView.blockTextView` (`:131-163`) and `MarkdownView`'s blocks (`:857-861`).
Two calls pass `blockLayout: true`, for text without blocks:
- `MsgContentView.msgContentView` (`:173-202`), with the view's own `blockLayout`;
- `MarkdownView` without blocks (`:867`): item info, the profile description and the welcome message.

The chat list (`Shared/Views/ChatList/ChatPreviewView.swift:307`), quotes and the compose box
(`Shared/Views/Chat/ComposeMessage/ContextItemView.swift:74`) keep the default, without colours, as today.

`codeText` (`:1053-1062`) and `hideSecrets` (`SimpleXChat/Notifications.swift:200-210`) take the text of a `.codeLine`
as of any other format.

Unchanged: the card (R2), in the quote colour of a sent or received message (R4):
- `Shared/Views/Chat/ChatItem/MsgContentView.swift:962-966, 1123-1125, 1135-1170`;
- `Shared/Views/Chat/ChatItem/FramedItemView.swift:452-453`.

`.snippet` without spans becomes `.snippet()` where the code constructs it:
- `SimpleX Snapshots/SnapshotTests.swift:473`;
- `SimpleX Snapshots/SnapshotTests.swift:493`;
- `SimpleX Snapshots/SnapshotTests.swift:1885`.

`SimpleX Snapshots/SnapshotTests.swift`, beside the code previews (`:2012`, `:2030`), previews rendered in light
and dark:
- a chat with Claude's answer (a tagged block, a block without a tag, a diff, inline code)
  and a message with inline code only, which `msgContentView` draws;
- a `MarkdownView` with inline code only.

The core parses their texts when they render, with `parseSimpleXMarkdownText`, so that `markdownBlocks` is set,
as the chain address previews parse theirs (`SimpleX Snapshots/SnapshotTests.swift:2330-2335`).

`SimpleX.xcodeproj/project.pbxproj`: `CodeHighlightTests.swift` in SimpleX Unit Tests:
its PBXBuildFile, PBXFileReference, the target's group and Sources phase (`docs/contributing/TESTS.md:245`).

### 6.4. R7, merged in simplex-chat#8534

- plugin `src/session.ts:53`: the third line of the paragraph on the posts of a turn and of `reply`,
  in `channelInstructions`.
- plugin `REFERENCE.md:738`, "Prompts and answers".
- plugin `spec/api.md:1536`, the list of the channel instructions.
- plugin `spec/architecture.md:825`, the row of `channelInstructions`.

### 6.5. CI guide

`scripts/ci/README.md:55`, "App test fixtures": `/code highlighting recorded for the apps/` to tests/fixtures/api/code.

### 6.6. Plugin: the diffs (R8 to R13)

The plugin on master d7fcafd7a, checked for D19:
- A step of the main conversation: the hook sends it at the start and at the end of a tool use
  (`src/hook.ts:359-366`, `:631-638`).
  The service posts its line, silent, at its end, or live 10 s after its start and completed at its end
  (`src/hub.ts:53`, `:1509-1536`, `:1794-1809`).
- The line of an edit: `✏️ Edit PATH` for Edit and NotebookEdit, `✏️ Write PATH` for Write (`src/hook.ts:769-774`).
  PATH is relative to the session's folder when inside it (`:799-803`).
  The line is in small print and cut at 200 characters (`:633-637`; `src/messages.ts:20, 465-478`).
- Its end: the duration, after ❌ for a failure or ⏹️ for an interruption (`src/hook.ts:636-637`).
  A refused step has no end; its line is completed without an outcome at the turn's end (`REFERENCE.md:780-783`).
- A subagent's steps have no line of their own; they are recorded on its card (`src/hook.ts:701-709`; `src/agents.ts:136-144`).
  The card is edited when its state changes and after each answer of Claude (`src/hub.ts:737-771`, `:1494`).
  While the subagent works, the card names its newest open step, or else its last ended step,
  as `last: ✏️ Edit PATH`; a stalled card names its last ended step after `⚠️ no step since HH:MM UTC`.
  At its end, the card shows its time, steps and tokens and the first line of its result (`src/agents.ts:318-334`).
  [1-13](images/1-13-subagent-card.svg) draws these states.
- The hook gets the tool's result as `tool_response` at PostToolUse.
  It reads the result for Agent, Workflow, SendMessage and Monitor (`src/hook.ts:701-729`, `:749-752`).
- Claude Code 2.1.311 returns `structuredPatch` in the results of Edit and Write:
  the hunks of the change, with 3 unchanged lines around each change.
  For a created file, `type` is `create`, `structuredPatch` is empty and `content` contains the file.
- A message holds at most 15,602 bytes, its envelope included (`src/tools.ts:193-194`, `:2007-2010`).
  A longer answer is posted in several messages (`src/hub.ts:1498-1506`, `:2282-2299`).

The change, made after the plugin sends long messages (D12):
- `stepOf` (`src/hook.ts:631-638`): at the PostToolUse of an Edit or a Write, the step's text is its line, as today,
  then a line feed and the diff in a `diff` block (R8, R9).
  - The hunks come from `structuredPatch`, each under `@@ -OLD,N +NEW,M @@`.
  - A created file gives `@@ -0,0 +1,N @@` and the lines of `content`, each after `+` (R11).
  - The line stays in small print; the `diff` block follows it.
- These stay as today, without a diff (R8, R10):
  - the end of a PostToolUseFailure;
  - a step without an end;
  - a subagent's steps.
- `endStep` (`src/hub.ts:1794-1809`): a final text that fits a long message completes the step's message, as today.
  A longer text is split at line ends of the diff into parts that each fit a long message (R11):
  - the diff lines of each part are in its own `diff` block;
  - the first part completes the step's message, and the others are posted after it, in order;
  - a diff line longer than a part is split within it.
- Each part is silent, as the lines of steps are (R12).

## 7. Tests

`tests/MarkdownTests.hs`, a spec "code highlighting" beside `codeBlocks`, each case with `<===>` or `<<==>>`,
which also check that `markdownText` gives the text back (R2):
- "tokens of each language" (R1): a block of each language of section 2.2, with each class it has.
- "lines of a diff" (R1, 2.3):
  - `@@` lines, added and removed lines;
  - a `diff -u` header (`---` then `+++`);
  - a removed line `-x` alone.
- "tags of the languages" (R1, 2.1): `sh` and `SH`; `ts` and `js`; `kt`.
- "blocks in other languages have strings and comments" (R5, 2.1):
  `python`, with a string, a comment and a keyword, has only the spans of section 2.4.
- "a text block is drawn as today" (R5, 2.1): `text`, with a string and a comment, has no spans.
- "strings and comments without a tag" (R5, 2.4):
  - each rule of section 2.4;
  - a block comment across lines;
  - `'s` inside a word, not a string;
  - output lines (`Finished in 0.2341 seconds`) without spans.
- "strings and comments of inline code" (R5): a snippet with a string, one with a comment, one with neither.
- "inline code across a line break" (2.5):
  - a string on each side of the break, for the shift of the second part's spans;
  - `/*` on the first line and `*/` on the second, for the cut of a span into both parts.
- "spans in UTF-16 code units" (2.5): an emoji before a string in a line and in inline code.
- "a token across lines" (2.5): a block comment and a `"""` string cut into the spans of each line.
- The expectations of `codeBlocks`, `liveMessages` and other specs that parse code with `parsedMarkdown` change
  where their code now has tokens; `Snippet` in the specs becomes `Snippet Nothing`.

`linearTimeParsing` (`tests/MarkdownTests.hs:1325-1344`):
- "code is parsed in linear time" (2.2, 2.4): a line of 100,000 characters of `"` followed by `\"` pairs,
  and one of ` 'a` repeated, each in inline code, in a block without a tag and in a TypeScript block.
  Each parse runs under `System.Timeout.timeout` of 5 seconds and completes: linear, a line takes about 10⁵ steps;
  quadratic, more than 10⁹.
- "a text with more than 2000 markup tokens has no blocks": with a fence, the code lines have no `CodeLine`.

`parseTime` (`tests/MarkdownTests.hs:1346`): texts with a Haskell block, a block without a tag and inline code.

`tests/ChatTests/Direct.hs`, beside "phone link" (`:97`):
- "code highlighting recorded for the apps" (R1, R4, R5, R6): `apiFixture "code/highlight"`.
  Its `frMarkdown`: a block of each language of section 2.2, a diff, a block without a tag, a `text` block,
  a message with inline code, a line with an emoji before a string.
  The fixture, `tests/fixtures/api/code/highlight.json`, comes from CI's patch.

`tests/APIDocs.hs`: "API types", "TypeScript" and "Python" generate the files of section 4.

Kotlin, `apps/multiplatform/common/src/desktopTest/kotlin/chat/simplex/app/CodeHighlightTest.kt`, on the fixture
(as `ChainAddressesTest.kt:128-147` renders `MarkdownText` with recorded markdown):
- "colours of each class in light themes" and "in dark themes" (R1, R2, R4): the texts of the spans with each colour
  of section 1.4, in a light and in a dark `MaterialTheme`; the drawn text equals the segments' text.
- "a text block and plain output have no colours" (R5).
- "inline code keeps its font with the colours" (R5): the snippet's spans are monospaced.
- "a span at an emoji" (2.5): the coloured text is the string after the emoji.
- "no colours in the chat list" (product surface): `MarkdownText` without `blockLayout` and `range` has none.

iOS, `SimpleX Unit Tests/CodeHighlightTests.swift`, on the fixture
(as `ChainAddressesTests.swift:234` reads recorded markdown):
- the cases of the Kotlin tests (R1, R2, R4, R5, R6), on the attributed string of `messageText`,
  with each `.foregroundColor` resolved for `UITraitCollection(userInterfaceStyle: .light)` and `.dark`;
- "no colours in the chat list": `messageText` with `preview: true` and without `blockLayout` has none.

Snapshots, rendered in light and dark:
- desktop: a scene in `CodeHighlightTest.kt`, as `ChainAddressMessages` (`ChainAddressesTest.kt:366-376`),
  drawn with `PreviewChatItemView` from `recordedMarkdown` of `code/highlight`; listed in `codeScenes`
  beside `chainAddressScenes` (`SnapshotTest.kt:217-223`), and `codeScenes` in the scenes that it renders (`:289`);
- iOS: the previews of section 6.3.

Their references come from `scripts/ci/snapshots-remote.py desktop record` and `ios record`.
They show D2's colours in the pull request, and they draw the two iOS calls that pass `blockLayout: true`.

The pull request states:
- the times that `parseTime` prints for its code texts, on master and on the branch;
- the size of the fixture's parses, with the spans and without them.

The plugin, for the diffs (section 6.6; lines of master d7fcafd7a):
- `test/unit/hook.test.ts`, beside "send a step at the end of each tool use…" (`:791`):
  - an Edit's PostToolUse with `structuredPatch` gives its line and the diff block (R8, R9);
  - a Write of a new file gives `@@ -0,0 +1,N @@` and all its lines as added (R11);
  - an Edit's PostToolUseFailure and a subagent's Edit give no diff (R8, R10).
- `test/unit/sessions.test.ts`, beside "posts the line of a step once at its end…" (`:1444`):
  a final text longer than a long message is posted in several silent messages, in order (R11, R12).
  Each part has whole lines in its own `diff` block, and the first completes the step's message.

| Rule | Tests |
|---|---|
| R1 | core "tokens of each language", "lines of a diff", "tags of the languages"; Kotlin and iOS colours |
| R2 | the core cases, by `<===>` and `<<==>>`; Kotlin and iOS, the drawn text |
| R3 | Kotlin's four calls pass `blockLayout` today; the iOS previews draw the two iOS calls |
| R4 | Kotlin and iOS colours in light and dark themes; the snapshots |
| R5 | core "blocks in other languages…", "a text block…", "strings and comments…"; Kotlin and iOS "…have no colours" |
| R6 | the same fixture in the Kotlin and the iOS tests |
| R7 | plugin `test/unit/session.test.ts:301`, merged in simplex-chat#8534 |
| R8 | plugin hook: the diff of an Edit; none for a subagent's Edit |
| R9 | plugin hook: the hunks in git's form |
| R10 | plugin hook: none for an Edit's PostToolUseFailure |
| R11 | plugin hook: a new file; plugin service: several messages |
| R12 | plugin service: the parts are silent |
| R13 | the pull request of the diffs changes only `packages/simplex-chat-mcp/` |

## 8. Order of work

1. R7: merged, simplex-chat#8534.
2. One pull request, `core, ios, android, desktop: code in messages in colours`, its steps in this order:
   1. core: sections 1.1, 2, 6.1; the core tests and the fixture test; the API docs entries;
   2. the fixture and the generated API files from CI's patch, and the CI guide (6.5);
   3. Kotlin: sections 1.2, 1.4, 6.2, its tests and its snapshot scene;
   4. iOS: sections 1.3, 1.4, 6.3, its tests and its previews;
   5. the references of the snapshots, from `snapshots-remote.py … record`.

   The reduced build runs the `ci-tests` patterns `/code highlighting/`, `/SimpleX chat markdown/`,
   `/API types/`, `/TypeScript/` and `/Python/`; the kotlin and ios scopes run for the fixture.
3. The diffs: section 6.6 and its tests, after the plugin sends long messages (D12).
