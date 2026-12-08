# Read more for long messages: specification

Part 3 of the plan, for the agents who implement it and for code reviewers. People: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

Paths: Kotlin `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`, iOS `apps/ios/`. The core and its API are unchanged.

## 1. Types

Kotlin, `views/chat/item/TextItemView.kt`:

```kotlin
class FoldLimits(val maxLines: Int, val shownLines: Int, val lineChars: Int)

const val MSG_FOLD_MAX_LINES = 24
const val MSG_FOLD_SHOWN_LINES = 16
const val TERMINAL_FOLD_MAX_LINES = 500
const val TERMINAL_FOLD_SHOWN_LINES = 400
const val PHONE_LINE_CHARS = 32
const val DESKTOP_LINE_CHARS = 80
const val MSG_PREVIEW_CHARS = 1000

fun foldLimits(terminal: Boolean): FoldLimits

// null: the text is within limits.maxLines and is drawn whole
fun foldedText(fts: List<FormattedText>, blocks: List<MarkdownBlock>?, limits: FoldLimits, readMore: String): ParsedFormattedText?

// the first maxChars characters, without a mark
fun textPrefix(fts: List<FormattedText>, blocks: List<MarkdownBlock>?, maxChars: Int): ParsedFormattedText

fun showFullMessage(chat: Chat, ci: ChatItem)
```

`ParsedFormattedText` (`views/helpers/TextEditor.kt:134-137`) is the existing pair of formatted text and blocks; both functions return it with `formattedText` set.

Kotlin, changed signatures:

```kotlin
// model/ChatModel.kt, Format.Modal companion
const val Message = "message"

// views/chat/TextSelection.kt
data class ItemContext(
  val selectionIndex: Int = -1,
  val extended: Boolean = false,
  val extend: () -> Unit = {}
)

// views/chat/item/TextItemView.kt: two parameters, with defaults
fun MarkdownText(..., onReadMore: (() -> Unit)? = null, metaExpand: Boolean = false)
private fun openMarkdownModal(modal: Format.Modal, onReadMore: (() -> Unit)?)

// views/chat/item/FramedItemView.kt: one parameter, with a default
fun CIMarkdownText(..., fold: ParsedFormattedText? = null)

// views/chat/item/CIMetaView.kt: one parameter each, with defaults
fun CIMetaView(..., expand: (() -> Unit)? = null)
private fun CIMetaText(..., expand: (() -> Unit)?)
fun reserveSpaceForMeta(..., expand: Boolean = false): String
fun metaReserveCopy(..., expand: Boolean = false): AnnotatedString   // both overloads

// views/helpers/ModalView.kt
enum class ModalViewId { ..., FULL_MESSAGE }
```

iOS, `SimpleXChat/ChatTypes.swift`:

```swift
public struct FoldLimits {
    public var maxLines: Int
    public var shownLines: Int
    public var lineChars: Int
    public init(maxLines: Int, shownLines: Int, lineChars: Int)
}

public let MSG_FOLD_MAX_LINES = 24
public let MSG_FOLD_SHOWN_LINES = 16
public let TERMINAL_FOLD_MAX_LINES = 500
public let TERMINAL_FOLD_SHOWN_LINES = 400
public let PHONE_LINE_CHARS = 32
public let MSG_PREVIEW_CHARS = 1000

public func foldedText(_ fts: [FormattedText], _ blocks: [MarkdownBlock]?, _ limits: FoldLimits, readMore: String) -> ParsedMarkdown?
public func textPrefix(_ fts: [FormattedText], _ blocks: [MarkdownBlock]?, _ maxChars: Int) -> ParsedMarkdown

// Format
public static let modalMessage = "message"
```

`ParsedMarkdown` (`SimpleXChat/API.swift:181-184`) is the existing pair; its memberwise initializer is reachable in SimpleXChat.

iOS, changed and new declarations:

```swift
// Shared/Views/Chat/ChatItemView.swift, EnvironmentValues
var extended: Bool               // default false
var extendMessage: () -> Void    // default {}

// Shared/Views/Chat/ChatItem/MsgContentView.swift, MsgContentView
var openModal: ((Format) -> Void)? = nil
var expandIcon = false

// Shared/Views/Chat/ChatItem/MsgContentView.swift
struct FullMessageView: View { @ObservedObject var chat: Chat; let chatItem: ChatItem }
func showFullMessage(_ chat: Chat, _ chatItem: ChatItem)

// Shared/Views/Chat/ChatItem/FramedItemView.swift, FramedItemView
private func framedMsgContentView(_ fold: ParsedMarkdown?) -> some View
private func ciMsgContentView(_ ci: ChatItem, fold: ParsedMarkdown?, txtPrefix: NSAttributedString? = nil, stripLink: String? = nil) -> some View

// Shared/Views/Chat/ChatItem/CIMetaView.swift
struct CIMetaView { ...; var expand: (() -> Void)? = nil }
func ciMetaText(..., expandIcon: Bool = false) -> Text

// Shared/Views/Chat/ChatView.swift
@State var extendedItems: Set<Int64>                       // ChatView
@Binding var extendedItems: Set<Int64>                     // ChatItemWithMenu
```

## 2. State machines

The fold state of a long item, per open chat view:

| State | Event | Next state |
|---|---|---|
| Folded | tap on "Read more" | Extended |
| Extended | the chat is closed, or another chat is opened | the state is discarded; Folded on the next opening |
| Folded or Extended | tap on the expand icon | unchanged; the full-screen view is shown |
| Folded or Extended | the item is updated (live message, edit) | unchanged; the fold is computed from the new text |

```
extendedItems: Set<ItemId>      -- empty when the chat view is created and when chatId changes
folded(item)   = fold(item) != null && item.id ∉ extendedItems
expandIcon(item) = fold(item) != null
```

Kotlin: `extendedItems` is `rememberSaveable` beside `revealedItems` (`views/chat/ChatView.kt:1828`) and cleared in the same `LaunchedEffect(chatInfo.id)` (`:2610-2611`). iOS: `@State` beside `revealedItems` (`Shared/Views/Chat/ChatView.swift:50`), cleared in `onAppear` and `onChange(of: chatModel.chatId)` (`:340`, `:372`).

## 3. Flows

```mermaid
sequenceDiagram
  participant U as Reader
  participant CV as Chat view: extendedItems
  participant IV as Item view: FramedItemView
  participant FS as Full-screen view
  CV->>IV: extended = id in extendedItems, extend
  Note over IV: fold = foldedText(...): null for a short message
  IV->>U: the first 16 or 400 lines, "…" when inside a line, Read more, the icon before the time
  U->>IV: tap on Read more
  IV->>CV: extend(): extendedItems += id
  CV->>IV: extended = true
  IV->>U: the whole text, the icon before the time
  U->>IV: tap on the icon
  IV->>FS: showFullMessage(chat, item)
  FS->>U: title, the whole text, Copy
```

On iOS, a change of `extendedItems` reloads the visible cells: `scrollView.updateItems(mergedItems.boxedValue.items, true)`, as a change of the layout does (`Shared/Views/Chat/ChatView.swift:1009-1011`).

## 4. Protocol and API

Unchanged.

## 5. Database

Unchanged.

## 6. Changes by module

### 6.1. Folding a formatted text, both apps

The same function in Kotlin and Swift. Characters are UTF-16 units in both apps.

```
countedText(ft) = case ft.format of
  markup(token) -> token.drawnText      -- "\n" for line breaks, " " for a soft break, "" for marks
  escape        -> ""
  _             -> ft.text

lineCost(n) = max(1, ceil(n / lineChars))

foldedText(fts, blocks, limits, readMore):
  lines = split(concat(countedText(ft) for ft in fts), "\n")
  if sum(lineCost(len l) for l in lines) <= limits.maxLines: return null
  (p, mark) = foldPosition(lines, limits)              -- a position in the counted text
  (kept, keptBlocks) = cut(fts, blocks, segmentAt(fts, p), mark)
  append Read more: see below
  return (kept, keptBlocks)

foldPosition(lines, limits):
  used = 0
  for each line l starting at position s:
    c = lineCost(len l)
    if used + c == shownLines: return (s + len l, false)          -- after a whole line: no mark
    if used + c > shownLines:
      q = s + (shownLines - used) * lineChars
      q = the position after the last space in (q - lineChars, q], else q
      q = q - 1 when q is between the two units of a surrogate pair
      return (q, true)                                            -- inside a line: "…"
    used += c

segmentAt(fts, p) = (segment i, offset o) of position p in the counted text, with
  o = 0 when segment i is a markup segment, and when its format is not one of
  none, bold, italic, strikeThrough, snippet, secret, small, colored    -- links, mentions, commands are kept whole or cut before

cut(fts, blocks, (i, o), mark):
  kept = fts[0 ..< i] + (o > 0 ? [FormattedText(prefix(fts[i].text, o), fts[i].format)] : [])
  n = count(kept)
  if mark: kept += [FormattedText("…", none)]
  keptBlocks = blocks?.compactMap(cutBlock(_, n, mark))

cutRange(r, n, mark):
  r.from >= n                          -> null
  mark && r.from <= n - 1 && r.to >= n -> SegmentRange(r.from, n + 1)     -- includes "…"
  otherwise                            -> SegmentRange(r.from, min(r.to, n))

cutBlock(b, n, mark):
  paragraph, heading, quote, codeBlock -> the block with cutRange(content), or null
  rule(m)                              -> m.from < n ? b : null
  list(items)                          -> entries with cutRange(content), children cut alike; null when none is left
  table(header, rows)                  -> header cells and row cells by cutRange, empty rows dropped; null when the header is empty

Read more:
  blocks != null: kept += [FormattedText("\n", markup(lineBreak)), FormattedText(readMore, modal("message", ""))]
                  keptBlocks += [paragraph(SegmentRange(count(kept) - 1, count(kept)))]
  blocks == null: kept += [FormattedText("\n", none), FormattedText(readMore, modal("message", ""))]

textPrefix(fts, blocks, maxChars):
  total = len(concat(countedText(ft) for ft in fts))
  if total <= maxChars: return (fts, blocks)
  return cut(fts, blocks, segmentAt(fts, maxChars), false)
```

A text without formatting, `formattedText == null`, is passed as `FormattedText.plain(text)`.

Kotlin: in `views/chat/item/TextItemView.kt`, beside `segmentDisplayText` (`:117-140`). `foldLimits(terminal)` returns 500/400 or 24/16 lines, and 80 characters with `appPlatform.isDesktop`, 32 otherwise. iOS: in `SimpleXChat/ChatTypes.swift`, beside `blockTextRanges` (`:6075-6077`); the app passes `FoldLimits(maxLines:, shownLines:, lineChars: PHONE_LINE_CHARS)`. Tablets use the phone width until Q7 is answered.

### 6.2. The fold in the item view

Kotlin, `views/chat/item/FramedItemView.kt`:
- `FramedItemView`: `val readMore = stringResource(MR.strings.whats_new_read_more)`; `val fold = remember(ci.formattedText, ci.markdownBlocks, ci.content.text, terminal, readMore) { foldedText(ci.formattedText ?: FormattedText.plain(text), ci.markdownBlocks, foldLimits(terminal), readMore) }`, where `text` is the text that `CIMarkdownText` draws (`:503`).
- Each call of `CIMarkdownText` in `FramedItemView` (`:242, 408, 419, 425, 431, 440, 456, 465, 467`) passes `fold = fold`.
- `CIMarkdownText`: `val ctx = LocalItemContext.current`; the drawn text is `fold` when `fold != null && !ctx.extended`, else `ci.formattedText` and `ci.markdownBlocks` as now; `MarkdownText(..., onReadMore = ctx.extend, metaExpand = fold != null)`.
- The meta of `ItemWithMeta` (`:273`): `CIMetaView(..., expand = if (fold != null) { { showFullMessage(chat, ci) } } else null)`.

Kotlin, `views/chat/item/TextItemView.kt`:
- `MarkdownText`: `onReadMore` and `metaExpand` are passed to each `MarkdownText` of the block layout (`:235-249`); `metaExpand` is passed to every `metaReserveCopy` (`:221`, `:228`).
- The `MODAL` tap (`:541-545`) calls `openMarkdownModal(modal, onReadMore)`; its `when` (`:70-72`) adds `Format.Modal.Message -> onReadMore?.invoke()`.
- The long press (`:502-511`) also calls `onLinkLongClick("")` on a `MODAL` annotation, so that a long press on "Read more" opens the message menu.

Kotlin, `views/chat/TextSelection.kt` and `views/chat/ChatView.kt`:
- `ItemContext` (`TextSelection.kt:49-51`) has `extended` and `extend`.
- `ChatView.kt:1828`: `val extendedItems = rememberSaveable(stateSaver = serializableSaver()) { mutableStateOf(setOf<Long>()) }`; cleared beside `revealedItems` in `NotifyChatListOnFinishingComposition` (`:2611`), which takes it as a parameter.
- `ChatView.kt:2489`: `ItemContext(selectionIndex = index, extended = item.id in extendedItems.value, extend = remember(item.id) { { extendedItems.value += item.id } })`.

iOS:
- `Shared/Views/Chat/ChatItemView.swift`: environment keys `Extended` (false) and `ExtendMessage` ({}), as `Revealed` (`:17-19, 30-33`).
- `Shared/Views/Chat/ChatView.swift`: `@State var extendedItems: Set<Int64> = Set()` beside `revealedItems` (`:50`); set to `Set()` at `:340` and `:372`; passed as `extendedItems: $extendedItems` to `ChatItemWithMenu` (`:964`); `.onChange(of: extendedItems) { _ in scrollView.updateItems(mergedItems.boxedValue.items, true) }` beside `:1009-1011`. In `chatItemWithMenu` (`:2319`): `.environment(\.extended, extendedItems.contains(ci.id)).environment(\.extendMessage, { extendedItems.insert(ci.id) })`.
- `Shared/Views/Chat/ChatItem/FramedItemView.swift`: `@Environment(\.extended)`, `@Environment(\.extendMessage)`; `fold` computed in `ciMsgContentView` (`:422-458`) from `ft` and `ci.markdownBlocks`, with `FoldLimits(maxLines: terminal ? TERMINAL_FOLD_MAX_LINES : MSG_FOLD_MAX_LINES, shownLines: terminal ? TERMINAL_FOLD_SHOWN_LINES : MSG_FOLD_SHOWN_LINES, lineChars: PHONE_LINE_CHARS)` and `NSLocalizedString("Read more", comment: "profile description teaser")`; `MsgContentView` gets the folded `formattedText` and `markdownBlocks` when `fold != nil && !extended`, `openModal: { if case .modal(Format.modalMessage, _) = $0 { extendMessage() } }` and `expandIcon: fold != nil`. The meta `CIMetaView` (`:45-50`) gets `expand: fold != nil ? { showFullMessage(chat, chatItem) } : nil`. `fold` is computed once in `body`, as `let fold`, and passed to the meta and, through `msgContentView: { framedMsgContentView(fold) }` (`:129`), to `ciMsgContentView(_:fold:)`.
- `Shared/Views/Chat/ChatItem/MsgContentView.swift`: `msgTextView` (`:204-211`) passes `openModal` to `msgTextResultView`, which handles `.modal` taps (`:242-255, 342-343`); `reserveSpaceForMeta` (`:225-231`) passes `expandIcon` to both `ciMetaText` calls.

### 6.3. The expand icon

Placed immediately before the time, after the status icon or its transparent placeholder (Kotlin `views/chat/item/CIMetaView.kt:115-129`; iOS `Shared/Views/Chat/ChatItem/CIMetaView.swift:153-166`), in the link colour.

Kotlin, `views/chat/item/CIMetaView.kt`:
- `CIMetaText`, before the time (`:142`): `if (expand != null) { Spacer(Modifier.width(4.dp)); Icon(painterResource(MR.images.ic_open_in_full), stringResource(MR.strings.full_screen_view), Modifier.size(14.dp).clickable(onClick = expand), tint = MaterialTheme.colors.primary) }`.
- `reserveSpaceForMeta`, before the time (`:228`): `if (expand) { appendSpace(); spaces(iconSpace); space = whiteSpace }`.
- New resource `moko-resources/images/ic_open_in_full.svg`: Material Symbols `open_in_full`, 22 by 22, viewBox `0 -960 960 960`, as the other icons; new string `full_screen_view`, "Full screen", in `moko-resources/base/strings.xml`.

iOS, `Shared/Views/Chat/ChatItem/CIMetaView.swift`:
- `ciMetaText`, before the time (`:181`): `if expandIcon { appendSpace(); r = r + colored(Text(Image(systemName: "arrow.up.left.and.arrow.down.right")), colorMode.resolve(primaryColor)); space = separator }`.
- `CIMetaView`: `ciMetaText(..., expandIcon: expand != nil)`; when `expand != nil`, an overlay aligned to the trailing edge holds, in an `HStack(spacing: 0)`, a clear copy of the icon with `.contentShape(Rectangle()).onTapGesture(perform: expand)` and a clear copy of the separator and the time, so that only the icon is tapped. Its accessibility label is "Full screen".
- A tap on the icon opens only the full-screen view: the status alert of `FramedItemView` (`:147-155`) is not shown for it.

### 6.4. The full-screen view

Kotlin, `views/chat/item/TextItemView.kt`, beside `showFullProfileDescription` (`:75-96`):

```
showFullMessage(chat, ci):
  if desktop and ModalManager.center.isTopModalOpen(FULL_MESSAGE): close it
  ModalManager.center.showModalCloseable(id = FULL_MESSAGE, endButtons = { copy icon: clipboard.setText(ci.content.text); showToast(copied) }) {
    ColumnWithScrollBar {
      AppBarTitle(saved_message_title | sent_message | received_message)     -- as ChatItemInfoView.kt:258
      MarkdownText(ci.text, ci.formattedText ?: plain, ci.markdownBlocks, mentions, userMemberId, messageSigned,
                   toggleSecrets = true, uriHandler = LocalUriHandler.current, linkMode = chatModel.simplexLinkMode.value,
                   blockLayout = true, cardColor = sent ? sentQuote : receivedQuote, body1 in 22 sp lines,
                   padding horizontal DEFAULT_PADDING)
    }
  }
```

On Android `ModalManager.center` is full screen; on desktop it is shown over the chat and closed when another chat is opened (`App.kt:391-424`).

iOS, `Shared/Views/Chat/ChatItem/MsgContentView.swift`, beside `FullProfileDescriptionView` (`:457-482`):

```
FullMessageView(chat, chatItem):
  NavigationView {
    ScrollView { MarkdownView(text, formattedText, markdownBlocks, mentions, userMemberId, background, cardColor, showSecrets).padding() }
      .modifier(ThemedBackground())
      .navigationTitle("Received message" | "Sent message" | "Saved message").navigationBarTitleDisplayMode(.inline)
      .toolbar { trailing: Button { UIPasteboard.general.string = chatItem.content.text } label: { Image(systemName: "doc.on.doc") } }
  }.navigationViewStyle(.stack)

showFullMessage(chat, chatItem): showAppSheet { FullMessageView(chat: chat, chatItem: chatItem) }
```

In both apps, the item is shown as it was when the view was opened.

### 6.5. Previews, quotes, the compose context and notifications

| Place | Kotlin | iOS |
|---|---|---|
| Chat list | `views/chatlist/ChatPreviewView.kt:262-283`: `text.take(MSG_PREVIEW_CHARS)` and `textPrefix` of `formattedText` and `markdownBlocks` | `Shared/Views/ChatList/ChatPreviewView.swift:305-320`: the same |
| Quote | `views/chat/item/FramedItemView.kt:71-74` | `Shared/Views/Chat/ChatItem/FramedItemView.swift:381` |
| Compose context | `views/chat/ContextItemView.kt:58-59` | `Shared/Views/Chat/ComposeMessage/ContextItemView.swift:74` |
| Notification | `platform/NtfManager.kt:134-155`: the result `.take(MSG_PREVIEW_CHARS)` | `SimpleXChat/Notifications.swift:200-223`: `String(res.prefix(MSG_PREVIEW_CHARS))` |

## 7. Tests

| Rule | Test |
|---|---|
| R1, R2, D5 | Kotlin `common/src/desktopTest/.../ReadMoreTest.kt` and iOS `SimpleX Unit Tests/ReadMoreTests.swift`, the same vectors of `foldedText`: 24 lines, none; 25 lines, 16 lines and Read more, no "…"; one line of 907 characters, 16 × 32 characters to the last space and "…"; a heading and a list of 30 entries, entries 1 to 15 and Read more; a code block of 30 lines, its fence line and 15 lines; a table of 30 rows, the header, its delimiter row and 14 rows; a cut inside a link, before the link and "…"; terminal limits, 400 of 600 lines; desktop limits, 80 characters a line |
| R1, D5, on the core's output | an app fixture `tests/fixtures/api/read-more.json`, recorded by a core test with `apiFixture` and `frMarkdown` of the texts of the vectors above; replayed by the same Kotlin and iOS tests through `chatParseMarkdown` and `parseSimpleXMarkdownText`, as in the NameAlerts tests |
| R5 | `textPrefix` in the same tests: 999, 1,000 and 1,001 characters; a cut inside a code block keeps the block |
| R1, R2, R3, R6 | previews, rendered by the desktop and iOS snapshot tests: a folded message, a cut inside a line, the terminal layout, an extended message, the full-screen view; each added to `previewScenes` (Kotlin with `chatItemFontScales`) |
| R3, R6 | Kotlin `ReadMoreTest`, with `runComposeUiTest`: a tap on "Read more" calls `extend`; a tap on the icon opens `FULL_MESSAGE` in `ModalManager.center`; iOS: the ios-sim device test plan, a case of a long message in a group: Read more, the icon, the chat opened again |

## 8. Order of work

One pull request, `ui: Read more for long messages`, in three commits, each passing the reduced build with the kotlin and ios scopes:

1. The fold and prefix functions in both apps, their unit tests, the core test that records `read-more.json`, and the replay tests.
2. The fold in the item view, Read more, `extendedItems`, the 1,000-character previews, the previews and snapshots.
3. The expand icon, the full-screen view, their previews, snapshots and the Compose UI test.
