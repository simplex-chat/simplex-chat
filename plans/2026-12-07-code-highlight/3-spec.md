# Code highlighting and diffs of Claude's edits: specification

Part 3, for the agents who implement the work.
- Highlighting (R1 to R6; D2, D15, D16): sections 1 to 8.
- R7: merged in simplex-chat#8534 (section 6.4).
- The diffs (R8 to R13): written when long messages are merged (D12), after Q9 and Q10.

Paths:
- core: `src/Simplex/Chat/`;
- Kotlin: `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`;
- iOS: `apps/ios/`;
- plugin: `packages/simplex-chat-mcp/`.

Lines are of master 676efa9bc.

## 1. Types

### 1.1. The tokenizer, core `Markdown/Code.hs` (new)

```haskell
module Simplex.Chat.Markdown.Code
  ( CodeToken (..),
    CodeLanguage (..),
    codeLanguage,
    codeTokens,
    stringsAndComments,
  )
where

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

data CodeLanguage = CLShell | CLHaskell | CLJSON | CLTypeScript | CLDiff | CLSwift | CLKotlin | CLYAML
  deriving (Eq, Show)

codeLanguage :: Text -> Maybe CodeLanguage

codeTokens :: CodeLanguage -> Text -> [(Int, Int, CodeToken)]

stringsAndComments :: Text -> [(Int, Int, CodeToken)]

$(JQ.deriveJSON (enumJSON fstToLower) ''CodeToken)
```

- `codeLanguage`: the language of a fence tag (section 2.1).
- `codeTokens` (sections 2.2, 2.3) and `stringsAndComments` (section 2.4):
  the tokens of a text, each its start and end in characters, in order, without overlaps.
- The module imports neither `Markdown.hs` nor other core modules.
- JSON of `CodeToken`:
  - `comment`;
  - `keyword`;
  - `typeName`;
  - `stringLiteral`;
  - `numberLiteral`;
  - `addedLine`;
  - `removedLine`;
  - `hunkHeader`.

### 1.2. Formatted text, core `Markdown.hs`

```haskell
data Format
  = ...
  | Snippet {codeSpans :: Maybe (NonEmpty CodeSpan)}
  | ...
  | Escape
  | CodeLine {spans :: NonEmpty CodeSpan}
  | Markup {token :: BlockToken}
  | Unknown {json :: J.Value}

data CodeSpan = CodeSpan {from :: Int, to :: Int, token :: CodeToken}
  deriving (Eq, Show)

$(JQ.deriveJSON defaultJSON ''CodeSpan)
```

- `CodeSpan`: a part of its segment's text, from `from` to `to`, in UTF-16 code units, as Kotlin and Swift count them.
- `CodeLine`: a line of a code block that has tokens. A line without tokens keeps no format, as today.
- `Snippet`: inline code; `codeSpans` only when it has a string or a comment.
- The JSON of `Format` stays derived as today (`Markdown.hs:1074-1077`).

### 1.3. Kotlin, `model/ChatModel.kt`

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

### 1.4. iOS, `SimpleXChat/ChatTypes.swift`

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

### 1.5. Colours (D2, R4)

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

The colours of the mockups of D2: [1-03](images/1-03-colours-light.svg), [1-04](images/1-04-colours-dark.svg).
A theme is light or dark by its base:
- Kotlin: `MaterialTheme.colors.isLight`;
- iOS: the interface style that `Shared/Theme/ThemeManager.swift:136-145` sets for the theme.

## 2. State machines

### 2.1. The language of a code block

The tag of a block is the first word after its fence (core `Markdown.hs:830-837`), compared without case:

| Tag | Language |
|---|---|
| `bash` | shell |
| `console` | shell |
| `diff` | diff |
| `haskell` | Haskell |
| `hs` | Haskell |
| `javascript` | TypeScript |
| `js` | TypeScript |
| `json` | JSON |
| `jsx` | TypeScript |
| `kotlin` | Kotlin |
| `kt` | Kotlin |
| `patch` | diff |
| `sh` | shell |
| `shell` | shell |
| `swift` | Swift |
| `ts` | TypeScript |
| `tsx` | TypeScript |
| `typescript` | TypeScript |
| `yaml` | YAML |
| `yml` | YAML |
| `zsh` | shell |

```
tag in the table  -> codeTokens of its language (2.2, 2.3)
no tag            -> stringsAndComments (2.4)
any other tag     -> no tokens: the block is drawn as today (R5); `text` is such a tag
```

### 2.2. The scanner of a language

`codeTokens` of every language but diff. The state is the position and the character before it,
a line feed at the start. At each position, the first rule that matches:
1. A line comment marker of the language; in shell and YAML only after a space, a tab, `;` or a line feed.
   Token `Comment`, to the line feed.
2. The opening of the block comment of the language.
   Token `Comment`, to its closing; openings inside count where the language nests them; to the text end when unclosed.
3. `"""`, where the language has them.
   Token `StringLiteral`, to the next `"""`, across lines; to the text end when unclosed.
4. A quote of the language; in Haskell, `'` only when the character before is not a name character.
   Token `StringLiteral`, to the same quote on the line, with the character after `\` skipped;
   to the line feed when unclosed.
5. A digit, when the character before is not a name character.
   Token `NumberLiteral`, over the following hex digits, `.`, `_`, `x` and `X`.
6. A letter or `_`: a word of name characters (letters, digits, `_`; in Haskell also `'`).
   Token `Keyword` when the word is a keyword of the language;
   `TypeName` when it starts with an upper-case letter and the language has types; no token otherwise.
7. Another character: no token.

After a token, the character before the position is the token's last character.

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

The prototype that these rules describe: `.github/measure/CodeTokens.hs` on `ep/code-highlight-sizes`.
It differs in two places, which this section decides:
- YAML's keywords are `true false null`, so that keys such as `on:` are not coloured;
- `#` starts a comment in YAML only at a word start, as in shell.

### 2.3. Diff lines

`codeTokens CLDiff`, line by line; the token covers the line without its line feed:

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

The prototype: `.github/measure/CodeGeneric.hs` on `ep/code-highlight-sizes`.

### 2.5. From tokens to the spans of segments

In core `Markdown.hs`, after the segments and blocks are parsed:
- a code block: its text is its line segments, joined by a line feed for each `HardBreak` segment in its range;
  `Indent` segments, the indentation of the fence, are left out;
- each line segment gets the parts of the tokens within it, from its own start, as `CodeLine` spans;
  a token across lines is cut at each line feed;
- an inline code segment, `Snippet`, gets the tokens of `stringsAndComments` of its text, as `codeSpans`;
- the positions in characters become UTF-16 code units: a character above U+FFFF counts 2.

## 3. Flows

```mermaid
sequenceDiagram
  participant P as Core: parsedMarkdown
  participant H as Core: highlighted
  participant A as App: message view
  P->>P: segments and blocks, as today (Markdown.hs:195-213)
  P->>H: segments, blocks
  H->>H: each code block: language (2.1), tokens (2.2 to 2.4), spans of its lines (2.5)
  H->>H: each inline code segment: strings and comments (2.4, 2.5)
  H-->>P: segments with CodeLine and Snippet spans
  P-->>A: formattedText and markdownBlocks, in the item's JSON
  A->>A: each segment: the style of its format, then the colour of each span (1.5)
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
- a desktop app with an older version, controlling a newer mobile app, gets the items through its own core.
  That core decodes `codeLine` as `unknown` (core `Markdown.hs:1076-1077`): the line is drawn in one colour.
  The older apps skip `codeSpans` (Kotlin `ignoreUnknownKeys`, `model/SimpleXAPI.kt:6737-6742`);
- the website draws `codeLine` as text (`website/src/js/simplex-lib.jsc:292-293`) and a snippet as today.

The bot API docs (`bots/src/API/Docs/Types.hs`):
- `CodeSpan`, a record, and `CodeToken`, an enum, in their alphabetical places, each with `deriving instance Generic`;
- the description of `Format`: the format `codeLine` is a line of a code block with the classes of its parts;
  `snippet` `codeSpans`: the classes of the parts of inline code; positions in UTF-16 code units.

The generated files come from CI's patch only (`docs/CONTRIBUTING.md:99`):
- `bots/api/TYPES.md`;
- `packages/simplex-chat-client/types/typescript/src/types.ts`;
- `packages/simplex-chat-python/src/simplex_chat/types/_types.py`.

## 6. Changes by module

### 6.1. Core

`simplex-chat.cabal`: `Simplex.Chat.Markdown.Code` in the library's modules.

`Markdown/Code.hs` (new): section 1.1 and the rules of sections 2.1 to 2.4.
- A record of the rules of a language: its line comments, its block comment and whether it nests,
  its quotes, `"""`, primes in names, its keywords as a `Set Text`, its types.
- One scanner for the languages of section 2.2, one for diff (2.3), one for strings and comments (2.4).

`Markdown.hs`:
- `Format`: `Snippet` with `codeSpans`, and `CodeLine` (1.2); `CodeSpan` and its JSON.
- `codeSpanP` (`:407-415`): `markdown (Snippet Nothing)`.
- `parsedMarkdown` (`:195-213`): `highlighted` on the segments that it returns, with the blocks or without them:
  ```haskell
  highlighted :: Maybe (NonEmpty MarkdownBlock) -> MarkdownList -> MarkdownList
  ```
  It applies section 2.5: for each `CodeBlock`, its language (2.1) and its range of segments;
  for each `Snippet` segment, strings and comments.
- `markdownText` (`:998-1039`): `Snippet _` as today, `CodeLine _ -> t`.
- `parseMarkdown` and `markdownP` are unchanged: highlighting is only in `parsedMarkdown`.

`Styled.hs:44`: `styleFormat (Just f@Snippet {}) s = '`' `wrap` styled f s`.
`CodeLine` falls into the other formats there (`:46`, `:79`): the terminal draws it without colour.

`Help.hs:315`: `markdown (Snippet Nothing) …`.

### 6.2. Kotlin

`model/ChatModel.kt`:
- section 1.3;
- `Format.style` (`:5546-5567`): `is CodeLine -> SpanStyle()`.

`ui/theme/Theme.kt`: the colours of section 1.5.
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

### 6.3. iOS

`SimpleXChat/ChatTypes.swift`: section 1.4.

`Shared/Views/Chat/ChatItem/MsgContentView.swift`, `messageText` (`:552-821`), a parameter `blockLayout: Bool = false`:
- `case let .snippet(codeSpans)`: the monospaced font as today, and the spans when `blockLayout`;
- `case let .codeLine(spans)`: the spans when `blockLayout`;
- the text of the segment is appended with the `.foregroundColor` of each span, as `NSRange(from, to - from)`,
  clamped to the text's UTF-16 length;
- the colour of a span, resolved by `userInterfaceStyle`; dark themes take the dark column of section 1.5:
  ```swift
  private func codeTokenColor(_ token: CodeToken) -> UIColor
  ```

`blockLayout: true` where `messageText` draws a message view, the places of R3:
- `MsgContentView.blockTextView` (`:131-163`);
- `MsgContentView.msgContentView` (`:173-202`), with the view's own `blockLayout`;
- `MarkdownView` (`:835-870`), both of its calls: item info, the profile description and the welcome message.

The chat list (`Shared/Views/ChatList/ChatPreviewView.swift:307`), quotes and the compose box
(`Shared/Views/Chat/ComposeMessage/ContextItemView.swift:74`) keep the default, without colours, as today.

`codeText` (`:1053-1062`) and `hideSecrets` (`SimpleXChat/Notifications.swift:200-210`) take the text of a `.codeLine`
as of any other format.

`.snippet` without spans becomes `.snippet()` where the code constructs it:
- `SimpleX Snapshots/SnapshotTests.swift:473`;
- `SimpleX Snapshots/SnapshotTests.swift:493`;
- `SimpleX Snapshots/SnapshotTests.swift:1885`.

### 6.4. R7, merged in simplex-chat#8534

- plugin `src/session.ts:53`: the third line of the paragraph on the posts of a turn and of `reply`,
  in `channelInstructions`.
- plugin `REFERENCE.md:738`, "Prompts and answers".
- plugin `spec/api.md:1536`, the list of the channel instructions.
- plugin `spec/architecture.md:825`, the row of `channelInstructions`.

### 6.5. CI guide

`scripts/ci/README.md:55`, "App test fixtures": `/code highlighting recorded for the apps/` to tests/fixtures/api/code.

## 7. Tests

`tests/MarkdownTests.hs`, a spec "code highlighting" beside `codeBlocks`:
- "tokens of each language" (R1): a block of each language of section 2.2, with each class it has.
- "lines of a diff" (R1, 2.3):
  - `@@` lines, added and removed lines;
  - a `diff -u` header (`---` then `+++`);
  - a removed line `-x` alone.
- "tags of the languages" (R1, 2.1): `sh` and `SH`; `ts` and `js` as TypeScript; `kt`.
- "blocks in other languages are drawn as today" (R5): `text`, `python`, with strings and comments, have no spans.
- "strings and comments without a tag" (R5, 2.4):
  - each rule of section 2.4;
  - a block comment across lines;
  - `'s` inside a word, not a string;
  - output lines (`Finished in 0.2341 seconds`) without spans.
- "strings and comments of inline code" (R5): a snippet with a string, one with a comment, one with neither.
- "spans in UTF-16 code units" (2.5): an emoji before a string in a line and in inline code.
- "a token across lines" (2.5): a block comment and a `"""` string split into the spans of each line.
- "the text is unchanged" (R2): `T.concat (map markdownText ft)` is the message text for each case above.
- The expectations of `codeBlocks`, `liveMessages` and other specs that parse code with `parsedMarkdown` change
  where their code now has tokens; `Snippet` in the specs becomes `Snippet Nothing`.

`tests/ChatTests/Direct.hs`, beside "phone link" (`:97`):
- "code highlighting recorded for the apps" (R1, R4, R5, R6): `apiFixture "code/highlight"`.
  Its `frMarkdown`: a block of each language of section 2.2, a diff, a block without a tag, a `text` block,
  a message with inline code, a line with an emoji before a string.
  The fixture, `tests/fixtures/api/code/highlight.json`, comes from CI's patch.

`tests/APIDocs.hs`: "API types", "TypeScript" and "Python" generate the files of section 4.

Kotlin, `apps/multiplatform/common/src/desktopTest/kotlin/chat/simplex/app/CodeHighlightTest.kt`, on the fixture
(as `ChainAddressesTest.kt:128-147` renders `MarkdownText` with recorded markdown):
- "colours of each class in light themes" and "in dark themes" (R1, R4):
  the texts of the spans with each colour of section 1.5, in a light and in a dark `MaterialTheme`.
- "a block in another language and plain output have no colours" (R5).
- "inline code keeps its font with the colours" (R5): the snippet's spans are monospaced.
- "the text is unchanged" (R2): the drawn text equals the segments' text.
- "a span at an emoji" (2.5): the coloured text is the string after the emoji.
- "no colours in the chat list" (product surface): `MarkdownText` without `blockLayout` and `range` has none.

iOS, `SimpleX Unit Tests/CodeHighlightTests.swift`, on the recorded fixture
(as `ChainAddressesTests.swift:234` reads recorded markdown):
- the cases of the Kotlin tests (R1, R2, R4, R5, R6), on the attributed string of `messageText`,
  with each `.foregroundColor` resolved for `UITraitCollection(userInterfaceStyle: .light)` and `.dark`;
- "no colours in the chat list": `messageText` with `preview: true` and without `blockLayout` has none.

R3 has no test of its own: messages, item info, the profile description and the welcome message draw
the code card with the same `MarkdownText` (Kotlin) and `messageText` (iOS), which these tests cover.

| Rule | Tests |
|---|---|
| R1 | core "tokens of each language", "lines of a diff", "tags of the languages"; Kotlin and iOS colours |
| R2 | core "the text is unchanged"; Kotlin and iOS "the text is unchanged" |
| R3 | the shared views, above |
| R4 | Kotlin and iOS colours in light and dark themes |
| R5 | core "blocks in other languages…", "strings and comments…"; Kotlin and iOS "…have no colours" |
| R6 | the same fixture in the Kotlin and the iOS tests |
| R7 | plugin `test/unit/session.test.ts:301`, merged in simplex-chat#8534 |

## 8. Order of work

1. R7: merged, simplex-chat#8534.
2. One pull request, `core, ios, android, desktop: code in messages in colours`, its steps in this order:
   1. core: sections 1.1, 1.2, 2, 6.1; the core tests and the fixture test; the API docs entries;
   2. the fixture and the generated API files from CI's patch, and the CI guide (6.5);
   3. Kotlin: sections 1.3, 1.5, 6.2, and its tests;
   4. iOS: sections 1.4, 1.5, 6.3, and its tests.

   The reduced build runs the `ci-tests` patterns `/code highlighting/`, `/SimpleX chat markdown/`,
   `/API types/`, `/TypeScript/` and `/Python/`; the kotlin and ios scopes run for the fixture.
3. The diffs, after long messages, Q9 and Q10.
