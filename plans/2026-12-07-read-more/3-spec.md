# Read more for long messages: specification

Part 3 of the plan, for the agents who implement it and for code reviewers. People: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md). Open questions: [questions.md](questions.md).

Paths: Kotlin `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`, iOS `apps/ios/`. The core and its API are unchanged.

## 1. Types

Kotlin, `views/chat/item/TextItemView.kt`:

```kotlin
class FoldLimits(val maxLines: Int, val shownLines: Int, val lineChars: Int)

// the part of a message's formatted text that is drawn
class ShownText(val formattedText: List<FormattedText>, val markdownBlocks: List<MarkdownBlock>?)

const val MSG_PREVIEW_CHARS = 1000

fun foldLimits(layout: ChatLayoutMode): FoldLimits

// the first limits.shownLines lines, with "…" when the cut falls inside a line; null: the text is within limits.maxLines
// drawnText: the text that the item view draws for a segment
fun foldedText(text: ShownText, limits: FoldLimits, drawnText: (FormattedText) -> String): ShownText?

// the folded text with "Read more" on a line of its own
fun withReadMore(fold: ShownText, readMore: String): ShownText

// the first maxChars characters, without a mark
fun textPrefix(text: ShownText, maxChars: Int): ShownText

// the item as the full-screen view draws it
sealed class FullMessage {
  class Text(val item: ChatItem): FullMessage()
  class MarkedDeleted(val item: ChatItem): FullMessage()
  object Closed: FullMessage()
}
fun fullMessage(items: List<ChatItem>, opened: ChatItem): FullMessage

fun showFullMessage(chatsCtx: ChatModel.ChatsContext, chat: Chat, ci: ChatItem)
```

Kotlin, `views/chat/item/FramedItemView.kt`:

```kotlin
// the text that the item view draws: the live text of a live message
fun itemText(ci: ChatItem): String

// the formatted text that the item view draws, the plain text as one segment, without the link of a chat card
fun itemShownText(ci: ChatItem): ShownText
```

`ChatLayoutMode` (`model/ChatModel.kt:2363-2383`) is the type of `LocalChatLayout` (`views/chat/item/TerminalItemView.kt:60`).

Kotlin, changed signatures:

```kotlin
// model/ChatModel.kt, Format.Modal companion
const val Message = "message"

// views/chat/TextSelection.kt
data class ItemContext(
  val selectionIndex: Int = -1,
  val readMore: (() -> Unit)? = null      // null: the message is drawn whole
)
fun getSelectedCopiedText(items: List<MergedItem>, revealedItems: Set<Long>, extendedItems: Set<Long>, layout: ChatLayoutMode, linkMode: SimplexLinkMode): String
fun BoxScope.SelectionHandler(manager: SelectionManager, listState: State<LazyListState>, mergedItems: State<MergedItems>, revealedItems: State<Set<Long>>, extendedItems: State<Set<Long>>, linkMode: SimplexLinkMode): Modifier

// views/chat/item/TextItemView.kt: two parameters, with defaults
fun MarkdownText(..., onReadMore: (() -> Unit)? = null, expandIcon: Boolean = false)

// views/chat/item/FramedItemView.kt: one parameter, without a default
fun CIMarkdownText(..., fold: ShownText?)

// views/chat/item/CIMetaView.kt
fun CIMetaView(..., onExpand: (() -> Unit)? = null)
private fun CIMetaText(..., onExpand: (() -> Unit)?)
private fun reserveSpaceForMeta(..., expandIcon: Boolean)
fun metaReserveCopy(..., expandIcon: Boolean = false): AnnotatedString   // both overloads

// views/chat/ChatView.kt
internal fun LazyListState.keepTopOfRow(items: MergedItems, id: Long)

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

public struct ShownText {
    public var formattedText: [FormattedText]
    public var markdownBlocks: [MarkdownBlock]?
    public init(formattedText: [FormattedText], markdownBlocks: [MarkdownBlock]?)
}

public let MSG_PREVIEW_CHARS = 1000

public func foldLimits(_ layout: ChatLayout) -> FoldLimits
public func foldedText(_ text: ShownText, _ limits: FoldLimits, _ drawnText: (FormattedText) -> String) -> ShownText?
public func withReadMore(_ fold: ShownText, _ readMore: String) -> ShownText
public func textPrefix(_ text: ShownText, _ maxChars: Int) -> ShownText

// Format
public static let modalMessage = "message"
```

`ChatLayout` (`SimpleXChat/ChatTypes.swift:270-286`) is the type of the environment value `chatLayout` (`Shared/Views/Chat/ChatItem/TerminalItemView.swift:4-13`).

iOS, changed and new declarations:

```swift
// Shared/Views/Chat/ChatItemView.swift, EnvironmentValues
var readMore: (() -> Void)?      // default nil: the message is drawn whole

// Shared/Views/Chat/ChatItem/MsgContentView.swift, MsgContentView
var openModal: ((Format) -> Void)? = nil
var expandIcon = false

// Shared/Views/Chat/ChatItem/MsgContentView.swift
// the text that messageText draws for a segment
func segmentDisplayText(_ ft: FormattedText, mentions: [String: CIMention]?, messageSigned: Bool?) -> String
enum FullMessage { case text(ChatItem), markedDeleted(ChatItem), closed }
func fullMessage(_ items: [ChatItem], _ opened: ChatItem) -> FullMessage
struct FullMessageView: View { @ObservedObject var chat: Chat; @ObservedObject var im: ItemsModel; let chatItem: ChatItem; let close: () -> Void }

// Shared/Views/Chat/ChatItem/FramedItemView.swift
func itemText(_ ci: ChatItem) -> String
func itemShownText(_ ci: ChatItem) -> ShownText
private func framedMsgContentView(_ fold: ShownText?) -> some View                       // FramedItemView
private func ciMsgContentView(_ ci: ChatItem, fold: ShownText?, txtPrefix: NSAttributedString? = nil, stripLink: String? = nil) -> some View
private func ciFileView(_ ci: ChatItem, _ text: String, fold: ShownText?) -> some View

// Shared/Views/Chat/ChatItem/CIMetaView.swift
struct CIMetaView { ...; var expandIcon = false }
func ciMetaText(..., expandIcon: Bool = false) -> Text
struct ExpandIconBounds: PreferenceKey {
    static var defaultValue: Anchor<CGRect>? = nil
    static func reduce(value: inout Anchor<CGRect>?, nextValue: () -> Anchor<CGRect>?)
}

// Shared/Views/Chat/ChatView.swift
@State var extendedItems: Set<Int64>                       // ChatView
let readMore: (() -> Void)?                                // ChatItemWithMenu
func updateItemsKeepingTop(of id: Int64, _ scrollView: EndlessScrollView<MergedItem>, _ items: [MergedItem])
```

## 2. State machines

The fold state of a long item, per open chat:

| State | Event | Next state |
|---|---|---|
| Folded | tap on "Read more" | Extended; the top of the item stays where it was |
| Extended | the chat is closed, or another chat is opened | the state is discarded; Folded on the next opening |
| Folded or Extended | tap on the expand icon | unchanged; the full-screen view is shown |
| Folded or Extended | the item is updated (live message, edit) | unchanged; the fold is computed from the new text |

```
extendedItems: Set<ItemId>      -- empty when the chat is opened, and when another chat is opened
fold(item)     = foldedText(itemShownText(item), foldLimits(layout), segmentDisplayText)
readMore(item) = fold(item) != null && item.id ∉ extendedItems ? action : null
expandIcon(item) = fold(item) != null
```

Kotlin: `ChatView.kt:1828`, beside `revealedItems`: `val extendedItems = rememberSaveable(chatInfo.id, stateSaver = serializableSaver()) { mutableStateOf(setOf<Long>()) }`: a rotation restores it, another chat resets it, and a closed chat discards it. iOS: `@State` beside `revealedItems` (`Shared/Views/Chat/ChatView.swift:50`), set to `Set()` in `onChange(of: chatModel.chatId)` (`:368-372`); a closed chat discards the view, since it exists only while `chatModel.chatId` is set (`Shared/Views/ChatList/ChatListView.swift:647-657`).

## 3. Flows

```mermaid
sequenceDiagram
  participant U as Reader
  participant CV as Chat view: extendedItems, list
  participant IV as Item view: FramedItemView
  participant FS as Full-screen view
  CV->>IV: readMore (null when extended)
  Note over IV: fold = foldedText(itemShownText(item), foldLimits(layout), segmentDisplayText): null for a short message
  IV->>U: the first 16 or 400 lines, "…" when inside a line, Read more, the icon before the time
  U->>IV: tap on Read more
  IV->>CV: readMore()
  Note over CV: the list keeps the top of the row; extendedItems += id
  CV->>IV: readMore = null
  IV->>U: the whole text below the part already on the screen, the icon before the time
  U->>IV: tap on the icon
  IV->>FS: the chat's items, the item
  Note over FS: on each draw, fullMessage(the chat's items, the item): Text, MarkedDeleted or Closed
  FS->>U: title, the whole text, Copy
```

## 4. Protocol and API

Unchanged.

## 5. Database

Unchanged.

## 6. Changes by module

### 6.1. Folding a formatted text, both apps

The same functions in Kotlin and Swift. Characters are UTF-16 units in both apps.

```
-- foldedText counts the drawn text: drawnText(ft), the text that the item view draws for a segment:
--   markup tokens as drawn ("\n" for line breaks, " " for a soft break, "" for marks), escapes as "",
--   a link as its label or, for a SimpleX link in the description mode, its description and server
-- textPrefix counts the source text:
sourceText(ft) = case ft.format of
  markup(token) -> token.drawnText
  escape        -> ""
  _             -> ft.text

-- the lines of the drawn text, read segment by segment, each with its start position
-- a line is unwrapped when it starts inside a code block's content, or inside a table,
-- from its header's first cell to its last row's last cell: such lines are drawn without wrapping
lineCost(l) = l is unwrapped ? 1 : max(1, ceil(len(l) / lineChars))

foldedText(text, limits, drawnText):
  used = 0; cut = null
  for each line l of text:                      -- reading stops at the return below
    c = lineCost(l)
    if cut == null && used + c >= shownLines: cut = cutIn(l, used, c)
    used += c
    if used > maxLines: return keep(text, cut)
  return null

cutIn(l, used, c):
  used + c == shownLines -> (l.start + len l, false)             -- after a whole line: no mark
  otherwise ->                                                    -- inside a wrapped line: "…"
    q = l.start + (shownLines - used) * lineChars
    q = the position of the last space in (q - lineChars, q], else q     -- the space is dropped
    q = q - 1 when q is between the two units of a surrogate pair
    (q, true)

segmentAt(fts, p) = (i, o): segment i is the first segment with start ≤ p < end, o = p - start;
  o = 0 when segment i is a markup segment, and when its format is not one of
  none, bold, italic, strikeThrough, snippet, secret, small, colored    -- links, mentions, commands are kept whole or cut before
  -- for these formats the drawn text is the source text, so o is an offset in both

keep(text, (p, mark)):
  (i, o) = segmentAt(text.formattedText, p)
  if mark && the kept part of p's line has no text outside markup:          -- the line starts with a link at the cut
    if p's line is the first line:                                          -- the link is kept whole
      mark = the line goes on after segment i; (i, o) = (i + 1, 0)
    else:                                                                   -- the cut moves to the end of the line before
      (p, mark) = (p's line start - 1, false); (i, o) = segmentAt(text.formattedText, p)
  kept = fts[0 ..< i] + (o > 0 ? [FormattedText(prefix(fts[i].text, o), fts[i].format)] : [])
  n = count(kept)
  if mark: kept += [FormattedText("…", none)]
  return ShownText(kept, text.markdownBlocks?.compactMap(cutBlock(_, n, mark)), blocks after the first block with from ≥ n are not read)

cutRange(r, n, mark):
  r.from >= n                          -> null
  mark && r.from <= n - 1 && r.to >= n -> SegmentRange(r.from, n + 1)     -- includes "…"
  otherwise                            -> SegmentRange(r.from, min(r.to, n))

cutBlock(b, n, mark):
  paragraph, heading, quote, codeBlock -> the block with cutRange(content), or null
  rule(m)                              -> m.from < n ? b : null
  list(items)                          -> entries with cutRange(content), children cut alike; null when none is left
  table(header, rows)                  -> header cells and row cells by cutRange, empty rows dropped; null when the header is empty

withReadMore(fold, readMore):
  blocks != null: fts + [FormattedText("\n", markup(lineBreak)), FormattedText(readMore, modal("message", ""))],
                  blocks + [paragraph(SegmentRange(count - 1, count))]
  blocks == null: fts + [FormattedText("\n", none), FormattedText(readMore, modal("message", ""))]

textPrefix(text, maxChars):
  the source text is read until maxChars characters
  within maxChars: text
  otherwise: keep(text, (maxChars, false)), with positions in the source text
```

`foldedText` reads at most `limits.maxLines + 1` lines: of a wrapped line at most `(limits.maxLines + 1) × lineChars` characters, of an unwrapped line all of it, to find its end. `textPrefix` reads at most `maxChars + 1` characters. The iOS item view computes the fold in `body`.

`drawnText`: Kotlin `{ segmentDisplayText(it, ci.mentions, linkMode, ci.messageSigned) }` (`views/chat/item/TextItemView.kt:117-140`), with `linkMode` as `FramedItemView` has it (`:40`); iOS `{ segmentDisplayText($0, mentions: ci.mentions, messageSigned: ci.messageSigned) }`, new beside `messageText` (`Shared/Views/Chat/ChatItem/MsgContentView.swift:552`): the strings that `messageText` appends for each format, with the SimpleX link mode it reads (`privacySimplexLinkModeDefault`, `:710`).

Kotlin, in `views/chat/item/TextItemView.kt`, beside `segmentDisplayText` (`:117-140`):

```kotlin
fun foldLimits(layout: ChatLayoutMode): FoldLimits {
  val lineChars = if (appPlatform.isDesktop) 80 else 32
  return when (layout) {
    ChatLayoutMode.Terminal -> FoldLimits(maxLines = 500, shownLines = 400, lineChars = lineChars)
    ChatLayoutMode.Classic, is ChatLayoutMode.Unknown -> FoldLimits(maxLines = 24, shownLines = 16, lineChars = lineChars)
  }
}
```

iOS, in `SimpleXChat/ChatTypes.swift`, beside `blockTextRanges` (`:6075-6077`):

```swift
public func foldLimits(_ layout: ChatLayout) -> FoldLimits {
    switch layout {
    case .terminal: FoldLimits(maxLines: 500, shownLines: 400, lineChars: 32)
    case .classic, .unknown: FoldLimits(maxLines: 24, shownLines: 16, lineChars: 32)
    }
}
```

An unknown layout is drawn as the classic one in both apps (`layout == Terminal` checks, e.g. `views/chat/item/FramedItemView.kt:57`), so it folds as the classic one. Phones and tablets run the same apps and use 32.

### 6.2. The fold in the item view

Kotlin, `views/chat/item/FramedItemView.kt`:
- `itemText(ci)` is the expression at `:503`, which `CIMarkdownText` uses in its place. `itemShownText(ci)` is `ShownText(fts, ci.markdownBlocks)` with `fts = ci.formattedText ?: FormattedText.plain(itemText(ci))`, and for an `MCChat` item `stripFormattedTextLink(fts, link) ?: emptyList()` (`views/chat/item/TextItemView.kt:844-856`, which returns null for an empty result).
- `FramedItemView`: `val readMore = stringResource(MR.strings.whats_new_read_more)`; `val fold = remember(ci.formattedText, ci.markdownBlocks, itemText(ci), ci.mentions, linkMode, layout, readMore) { foldedText(itemShownText(ci), foldLimits(layout)) { segmentDisplayText(it, ci.mentions, linkMode, ci.messageSigned) }?.let { withReadMore(it, readMore) } }`, where `layout` is `LocalChatLayout.current` (`:55`).
- Each of the nine calls of `CIMarkdownText` (`:242, 408, 419, 425, 431, 440, 456, 465, 467`) passes `fold = fold`; their `onLinkLongClick` is unchanged. The five caption calls (`:242, 408, 419, 425, 456`) keep its default `{}`, so a long press on "Read more" in a caption does what a long press on a link in a caption does now: nothing.
- `CIMarkdownText`: `val ctx = LocalItemContext.current`; the drawn item is `ci.copy(formattedText = fold.formattedText, markdownBlocks = fold.markdownBlocks)` when `fold != null && ctx.readMore != null`, else `ci`; `bases` (`:504`) are computed from the drawn item; `MarkdownText(..., onReadMore = ctx.readMore, expandIcon = fold != null)`.
- The meta of `ItemWithMeta` (`:273`): `CIMetaView(..., onExpand = if (fold != null) { { showFullMessage(chatsCtx, chat, ci) } } else null)`.

Kotlin, `views/chat/item/TextItemView.kt`:
- `MarkdownText`: `onReadMore` and `expandIcon` are passed to each `MarkdownText` of the block layout (`:235-249`); `expandIcon` is passed to every `metaReserveCopy` (`:221`, `:228`).
- The `MODAL` tap (`:541-545`): `if (modal.modalName == Format.Modal.Message) onReadMore?.invoke() else openMarkdownModal(modal)`.
- The long press (`:502-511`) also calls `onLinkLongClick("")` on a `MODAL` annotation: in a text, report, link or unknown message it opens the message menu (`views/chat/item/ChatItemView.kt:129`).

Kotlin, `views/chat/ChatView.kt`:
- `:1828`: `extendedItems`, as in section 2; `NotifyChatListOnFinishingComposition` is unchanged.
- `:2489`: `ItemContext(selectionIndex = index, readMore = if (item.id in extendedItems.value) null else readMore)`, with `val readMore = remember(item.id) { { listState.value.keepTopOfRow(mergedItems.value, item.id); extendedItems.value += item.id } }`.
- `keepTopOfRow(items, id)`, beside `keepTopRowInPlace` (`:2611-2622`), as it keeps a row's top edge: `i = items.indexInParentItems[id]`; the visible row of `i`; when `i < items.items.lastIndex`, `requestScrollToItem(i + 1, -(row.offset + row.size))`. At the next measure, the row above keeps its place, and the extended row grows downward. The oldest loaded row grows upward.

iOS:
- `Shared/Views/Chat/ChatItemView.swift`: the environment key `ReadMore` (nil), as `Revealed` (`:17-19, 30-33`).
- `Shared/Views/Chat/ChatView.swift`: `@State var extendedItems: Set<Int64> = Set()` beside `revealedItems` (`:50`); `ChatItemWithMenu` (`:949-970`) gets `readMore: extendedItems.contains(ci.id) ? nil : { readMore(ci.id) }`, and `chatItemWithMenu` (`:2287`) adds `.environment(\.readMore, readMore)` beside `.environment(\.revealed, revealed)` (`:2314`).
- `ChatView.readMore(id)`: `extendedItems.insert(id)`; `updateItemsKeepingTop(of: id, scrollView, mergedItems.boxedValue.items)`.
- `updateItemsKeepingTop`, a file-scope function beside `updateItemsKeepingPosition` (`:3495-3510`): `y0` = the top of the item's visible cell (`scrollView.listState.visibleItems`, by `item.newest().item.id`); `scrollView.updateItems(items, true)`; when the cell was visible, `scrollView.scroll(by: y1 - y0, animated: false)`, where `y1` is its new top. `updateCell` changes only a cell's height (`Shared/Views/Chat/EndlessScrollView.swift:77-80`); `adaptItems` then moves the newest cell up when it is the first visible one (`:369-371`), keeps the origin of another first visible cell (`:377-424`), and stacks the cells above the first visible one upward from it (`:425-435`). The scroll by `y1 - y0` restores the top in each of the three cases, and is 0 when the top did not move.
- `Shared/Views/Chat/ChatItem/FramedItemView.swift`: `itemText(ci)` is the expression at `:423`, which `ciMsgContentView` uses in its place; `itemShownText(ci)` as in Kotlin, with `stripFormattedTextLink(fts, link) ?? []` for `.chat` (`MsgContentView.swift:1219-1229`). `@Environment(\.readMore)`; in `body`, `let fold = foldedText(itemShownText(chatItem), foldLimits(chatLayout)) { segmentDisplayText($0, mentions: chatItem.mentions, messageSigned: chatItem.messageSigned) }.map { withReadMore($0, NSLocalizedString("Read more", comment: "profile description teaser")) }`, passed to the meta, to the tap target of the icon (6.3) and, through `msgContentView: { framedMsgContentView(fold) }` (`:129`), to `ciMsgContentView` and `ciFileView` (`:460-467`). `MsgContentView` draws the fold when `fold != nil && readMore != nil`, with `openModal: { if case .modal(Format.modalMessage, _) = $0 { readMore?() } }` and `expandIcon: fold != nil`. The meta `CIMetaView` (`:45-50`) gets `expandIcon: fold != nil`.
- `Shared/Views/Chat/ChatItem/MsgContentView.swift`: `msgTextView` (`:204-211`) passes `openModal` to `msgTextResultView`, which handles `.modal` taps (`:243-255, 342-343`); `reserveSpaceForMeta` (`:225-231`) passes `expandIcon` to both `ciMetaText` calls.
- A tap on "Read more" in a failed message also shows its status alert, as a tap on a link in it does now: both are simultaneous gestures (`MsgContentView.swift:272`, `FramedItemView.swift:147-155`).

### 6.3. The expand icon

Placed immediately before the time, after the status icon or its transparent placeholder, in the link colour (Kotlin `views/chat/item/CIMetaView.kt:116-129`; iOS `Shared/Views/Chat/ChatItem/CIMetaView.swift:153-166`). In the terminal layout, LIVE of a live message stays left of the time (#8483), so it comes before the icon: LIVE, the icon, the time.

Kotlin, `views/chat/item/CIMetaView.kt`:
- `CIMetaText`, after LIVE (`:142-145`), before the time (`:146`):
  ```kotlin
  if (onExpand != null) {
    Spacer(Modifier.width(4.dp))
    Box(Modifier.size(14.dp), contentAlignment = Alignment.Center) {
      Icon(painterResource(MR.images.ic_open_in_full), null, Modifier.size(14.dp), tint = MaterialTheme.colors.primary)
      val label = stringResource(MR.strings.full_screen_view)
      Box(Modifier.requiredSize(48.dp).clickable(role = Role.Button, onClick = onExpand).semantics { contentDescription = label })
    }
  }
  ```
  The icon is drawn and laid out at 14 dp; `requiredSize(48.dp)` measures the touch area at 48 dp, centred on the icon, while the box reports 14 dp to the row. Without a clip between them, Compose hit-tests a child beyond its parent's bounds (`NodeCoordinator.hitTest`: a coordinator within its layer bounds and without pointer input tests its children; Compose UI 1.8.2).
- The private `reserveSpaceForMeta`, after LIVE (`:230-234`), before the time (`:235`): `if (expandIcon) { appendSpace(); spaces(iconSpace); space = whiteSpace }`. The public `reserveSpaceForMeta` (`:152-165`) is used only by files (`views/chat/item/CIFileView.kt:229`), which are not folded, and passes `false`.
- The touch area wins over the text's pointer input: the meta is placed after the text, in the classic layout as the later child of the bubble's `Box` (`views/chat/item/FramedItemView.kt:279-482`), in the terminal layout after the content (`views/chat/item/TerminalItemView.kt:305-309`), and Compose tests siblings from the last placed and stops at the first one hit (`InnerNodeCoordinator.hitTestChild`, `zSortedChildren.reversedAny`). Inside the bubble's `combinedClickable` (`views/chat/item/ChatItemView.kt:333-340`), the inner `clickable` takes the tap. So a tap within 48 dp of the icon opens only the full-screen view. The area is cut by the bubble's clip in the classic layout (`ChatItemView.kt:331`).
- New resource `moko-resources/images/ic_open_in_full.svg`: Material Symbols `open_in_full`, 22 by 22, viewBox `0 -960 960 960`, as the other icons; new string `full_screen_view`, "Full screen", in `moko-resources/base/strings.xml`.

iOS, `Shared/Views/Chat/ChatItem/CIMetaView.swift`:
- `ciMetaText`, after LIVE (`:181-185`), before the time (`:186`): `if expandIcon { appendSpace(); r = r + colored(Text(Image(systemName: "arrow.up.left.and.arrow.down.right")), colorMode.resolve(primaryColor)); space = separator }`.
- `CIMetaView`: `ciMetaText(..., expandIcon: expandIcon)`; when `expandIcon`, an overlay aligned to the trailing edge holds, in an `HStack(spacing: 0)`, a clear copy of the icon with `.anchorPreference(key: ExpandIconBounds.self, value: .bounds) { $0 }` and, when the time is shown, a clear copy of the separator and the time. `ExpandIconBounds.reduce` keeps the first anchor.

iOS, the tap on the icon, `Shared/Views/Chat/ChatItem/FramedItemView.swift`:
- The status alert of the item is a simultaneous tap gesture on the whole item view (`:147-155`), and a simultaneous gesture fires together with the gestures of the views inside it (Apple, `View.simultaneousGesture(_:including:)`). The tap target of the icon is placed outside that view.
- The `if`/`else` of the status alert (`:147-158`) is wrapped in a `Group`, followed by `.overlayPreferenceValue(ExpandIconBounds.self) { a in if let a, fold != nil { GeometryReader { g in target } } }`. The target is `Color.clear.contentShape(Rectangle())` on the icon's bounds `g[a]` grown to 44 by 44 pt around its centre and cut to the item's bounds, with `.accessibilityLabel("Full screen")` and a tap that shows the full-screen view: `weak var sheet: UIViewController?; sheet = showAppSheet { FullMessageView(chat: chat, im: im, chatItem: chatItem, close: { sheet?.dismiss(animated: true) }).environmentObject(theme).environment(\.chatLayout, chatLayout) }`. The reference is weak, as in `showClosableAppSheet` (`Shared/Views/Helpers/AppSheet.swift:53-63`): the sheet holds `close`, so a strong one would keep every closed sheet.
- A tap on the icon opens only the full-screen view; a tap elsewhere on a failed message shows its status alert, as now.

### 6.4. The full-screen view

The view shows what the chat shows for the item, as it is now. On each draw, `fullMessage(the chat's items, the item as opened)` decides, in both apps:

```
fullMessage(items, opened):
  item = the item of items with opened's id, else -> Closed
  item.meta.itemDeleted != null && (opened.meta.itemDeleted == null || item.isDeletedContent) -> MarkedDeleted(item)
  otherwise -> Text(item)
```

- `Text`: the text as in the chat: `itemText` and `itemShownText`, mentions, the user's member id, chain-address links with `messageSigned`, commands that send as in the chat, the chat's layout and theme; Copy is shown.
- `MarkedDeleted`: the chat's `MarkedDeletedItemView`, revealed, as the chat draws it when the item is not revealed or its content is deleted (Kotlin `views/chat/item/ChatItemView.kt:316`, iOS `Shared/Views/Chat/ChatItemView.swift:78`); the view opens only from an item drawn with its text, so an item marked deleted at opening was revealed. Copy is not shown, as the chat offers no Copy for it (Kotlin `ChatItemView.kt:563-575`).
- `Closed`: the view closes, at the first draw too.

Kotlin, `views/chat/item/TextItemView.kt`, beside `showFullProfileDescription` (`:75-96`):

```
showFullMessage(chatsCtx, chat, ci):
  current = { fullMessage(chatsCtx.chatItems.value, ci) }
  layout = chat.chatInfo.activeChatLayout(chatModel.currentUser.value)                -- as ChatView.kt:268
  if desktop and ModalManager.center.isTopModalOpen(FULL_MESSAGE): close it
  ModalManager.center.showModalCloseable(id = FULL_MESSAGE, endButtons = {
    (current() as? FullMessage.Text)?.let { MarkdownFileCopyButton(it.item.content.text, it.item.content.text.encodeToByteArray().size, maxSize = null) }
  }) { close ->
    when (val m = current()) {
      Closed -> LaunchedEffect(Unit) { close() }
      else -> CompositionLocalProvider(LocalChatLayout provides layout, LocalBubbleLayout provides (layout != Terminal)) {   -- as ChatView.kt:272-273
        SimpleXThemeOverride(the chat's theme, as ChatView.kt:278-282) {
          ColumnWithScrollBar {
            AppBarTitle(saved_message_title | sent_message | received_message)          -- as ChatItemInfoView.kt:258
            MarkedDeleted -> MarkedDeletedItemView(chatsCtx, m.item, chat.chatInfo, chat.chatInfo.timedMessagesTTL, revealed = remember { mutableStateOf(true) }, showViaProxy = false, showTimestamp = true)
            Text -> MarkdownText(itemText(m.item), itemShownText(m.item).formattedText, itemShownText(m.item).markdownBlocks,
                                 mentions = m.item.mentions, userMemberId, messageSigned = m.item.messageSigned,
                                 toggleSecrets = true, sendCommandMsg as CIMarkdownText (FramedItemView.kt:517), uriHandler = LocalUriHandler.current,
                                 linkMode = chatModel.simplexLinkMode.value, blockLayout = true, cardColor = sent ? sentQuote : receivedQuote,
                                 body1 in 22 sp lines, padding horizontal DEFAULT_PADDING)
          }
        }
      }
    }
  }
```

The copy button is the Markdown file viewer's (`views/chat/item/MarkdownFileView.kt:170-194`): `fileSize` is the text's UTF-8 size, and `maxSize` is null, as on desktop (`:165`). A message, limited to about 120 KB (part 1, section 1), stays below the button's large-copy alert at 131,072 bytes (`:65`), so it is copied at once, with the toast "Copied" (`:174-177`). `MarkedDeletedItemView` takes `revealed` as a state (`views/chat/item/MarkedDeletedItemView.kt:21`). `chatsCtx.chatItems` (`model/ChatModel.kt:448`) holds a `SnapshotStateList`; an update replaces the item at its index (`:777-804`), so the view is drawn again. On Android `ModalManager.center` is full screen; on desktop it is shown over the chat and closed when another chat is opened (`App.kt:391-424`).

iOS, `Shared/Views/Chat/ChatItem/MsgContentView.swift`, beside `FullProfileDescriptionView` (`:457-482`):

```
FullMessageView(chat, im, chatItem, close):
  switch fullMessage(im.reversedChatItems, chatItem) {
  case .closed: Color.clear.onAppear { close() }
  case .text(item), .markedDeleted(item):
    NavigationView {
      ScrollView {
        .markedDeleted: MarkedDeletedItemView(chat: chat, im: im, chatItem: item).environment(\.revealed, true)
        .text: MsgContentView(chat: chat, text: itemText(item), formattedText: itemShownText(item).formattedText, markdownBlocks: itemShownText(item).markdownBlocks,
                              textStyle: .body, mentions: item.mentions, userMemberId: chat.chatInfo.groupInfo?.membership.memberId,
                              messageSigned: item.messageSigned, blockLayout: true, cardColor: sent ? sentQuote : receivedQuote)
                 .environment(\.containerBackground, UIColor(theme.colors.background)).padding()
      }
        .modifier(ThemedBackground())
        .navigationTitle("Received message" | "Sent message" | "Saved message").navigationBarTitleDisplayMode(.inline)
        .toolbar { .text only, trailing: Button { UIPasteboard.general.string = item.content.text } label: { Image(systemName: "doc.on.doc") } }
    }.navigationViewStyle(.stack)
  }
```

`Color.clear.onAppear` runs when the item is gone at the first draw and when it goes later, as the branch appears either way. `containerBackground` is the colour that `messageText` paints hidden secrets with (`MsgContentView.swift:581, 665-666`); its default is clear (`Shared/Views/Chat/ChatItemView.swift:21-23`), which `withAlphaComponent(1)` turns to black, and the view draws on the theme's background (`ThemedBackground`), as `FullProfileDescriptionView` does (`:474`). `MsgContentView` draws commands that send (`:142`) and chain-address links with `messageSigned` (`:42`), as `ciMsgContentView` does (`FramedItemView.swift:426-444`). `im` is the `ItemsModel` of the item view (`FramedItemView.swift:22`); it publishes each change of `reversedChatItems` (`Shared/Model/ChatModel.swift:74-107`), and an update replaces the item at its index (`:904-907`). The chat's theme and layout reach the sheet through `.environmentObject(theme)` and `.environment(\.chatLayout, chatLayout)`, applied inside `showAppSheet`, whose own `AppTheme.shared` is outside them (`Shared/Views/Helpers/AppSheet.swift:35-40`).

### 6.5. Previews, quotes, the compose context and notifications

| Place | Kotlin | iOS |
|---|---|---|
| Chat list | `views/chatlist/ChatPreviewView.kt:262-283`: `text.take(MSG_PREVIEW_CHARS)` and `textPrefix` of `formattedText` and `markdownBlocks` | `Shared/Views/ChatList/ChatPreviewView.swift:305-320`: the same |
| Quote | `views/chat/item/FramedItemView.kt:71-74` | `Shared/Views/Chat/ChatItem/FramedItemView.swift:381` |
| Compose context | `views/chat/ContextItemView.kt:58-59` | `Shared/Views/Chat/ComposeMessage/ContextItemView.swift:74` |
| Notification | `platform/NtfManager.kt:48`: `hideSecrets(cItem, cInfo.isChannel).take(MSG_PREVIEW_CHARS)` | `SimpleXChat/Notifications.swift:77`: `String(hideSecrets(cItem, isChannel: cInfo.isChannel).prefix(MSG_PREVIEW_CHARS))` |

### 6.6. Drag selection on desktop

A drag selection copies a folded item as it is drawn, up to "…":
- `getSelectedCopiedText` (`views/chat/TextSelection.kt:215-228`): for an item not in `extendedItems`, `val fold = foldedText(itemShownText(ci), foldLimits(layout)) { segmentDisplayText(it, ci.mentions, linkMode, ci.messageSigned) }`; `selectedItemCopiedText` is called with `ci.copy(formattedText = fold.formattedText, markdownBlocks = fold.markdownBlocks)` when `fold != null`. Offsets on "Read more" lie past its display parts and are not copied.
- `SelectionHandler` (`:315-321`) takes `extendedItems` and reads `LocalChatLayout.current`; `ChatView.kt:2423` passes `extendedItems`.
- The bases of the drawn texts come from the drawn item (6.2), so the offsets of the shown part match the copy.

### 6.7. Other places

- Item info is unchanged: it draws every version whole.
- Search results are loaded into the chat's items and drawn in the same list (`views/chat/ChatView.kt:2438`, `Shared/Views/Chat/ChatView.swift:1205-1211`), so they are folded as other messages; a match below the fold is shown after "Read more".
- The full-screen view of an image, a video, a file or a link preview with a caption shows the caption's text only.
- A new message is followed as today, by D4 and D6 of `plans/2026-12-06-ui-jump-live-bell/2-decisions.md`: the chat is at the bottom while the newest message is the lowest one visible, also when it is taller than the screen (Kotlin `views/chat/ChatView.kt:2577, 2586`, iOS `Shared/Views/Chat/ChatView.swift:3497, 3503-3505`). So a reader inside an extended newest message is moved to the new message.

## 7. Tests

The fixtures:
- `tests/fixtures/api/read-more.json`: a core test records `frMarkdown` of the texts of the vectors below, with `apiFixture`, as the NameAlerts tests do.
- `tests/fixtures/api/updates/group-read-more.json`: a core test, "read more recorded for the apps" in `tests/ChatTests/Groups.hs`, records with `eventsFixture`, as "live message recorded for the apps" does (`:1791-1818`): a received message of 30 lines, a received message of 600 lines, a chat card whose text has 20 lines, and a live message updated from 10 to 30 lines.

| Rule | Kotlin (`common/src/desktopTest`) | iOS (`SimpleX Unit Tests`, `SimpleX Snapshots`) |
|---|---|---|
| R1, R2, D5 | `ReadMoreTest`, `foldedText` on the parses of `read-more.json`, with `segmentDisplayText` in the description mode: 24 lines, null; 25 lines, 16 and no "…"; one line of 907 characters, cut at the last space before 16 × 32 with "…" after the word; a heading and a list of 30 entries, entries 1 to 15; a code block of 30 lines of 100 characters, its fence line and 15 lines; a table of 30 rows, the header, its delimiter row and 14 rows; two full SimpleX links on lines of their own and 22 lines of text, null; a cut inside a link within a line, before the link and "…"; a line after the first that starts with a link at the cut, the cut after the line before it and no "…"; a first line that starts with a link at the cut, the link kept whole; `foldLimits(Terminal)`, 400 of 600 lines; on desktop, 80 characters a line | `ReadMoreTests`, the same vectors with 32 characters a line; `segmentDisplayText` of each segment of those parses equals the string of `messageText` for that segment alone |
| R1 on the core's items | `ReadMoreTest` with `runComposeUiTest`, `FramedItemView` with `ItemContext(readMore = {})` on the recorded items: line 16 is drawn and line 17 is not; "Read more" is drawn; the chat card is drawn whole | `ReadMoreTests`: `itemShownText` and `foldedText` of the recorded items: folded at line 16; the chat card not folded; snapshots of the folded message, the cut inside a line and the terminal layout |
| R3 | a tap on "Read more" calls `readMore`; `ChatPositionTest`: after `keepTopOfRow` and the growth of the row, its top is where it was, for the newest row and for a row above it; `ChatLayout` composed as `GroupChatLayoutPreview` does (`views/chat/ChatView.kt:4013-4022`) with the recorded items: Read more, another chat in the `chat` state and back, and the message is folded | `ChatPositionTests`, the set of extended ids read by the cells' content, as `ChatView` reads `extendedItems`: after the id is added and `updateItemsKeepingTop`, the cell's top is where it was, for the newest cell when it is the first visible one, for a first visible cell with an older index, and for a cell above the first visible one; a snapshot of the extended message |
| R4 | the recorded live message is drawn whole at 10 lines and folded after its update to 30 | `ReadMoreTests`: the fold of the live message after its update |
| R5 | `runComposeUiTest`: the chat list row, a quote and the compose context of the 600-line message draw no text past its 1,000th character; `NtfManager` with a recording `displayNotification` gets 1,000 characters for it | `ReadMoreTests`: the body of `createMessageReceivedNtf` for it has 1,000 characters |
| R6 | `fullMessage` on the recorded items: the live message after its update, `Text` of the update; marked deleted after opening, `MarkedDeleted`; marked deleted at opening, `Text`; removed, `Closed`. With `runComposeUiTest`: a tap 20 dp from the icon's centre, over the text's last line, opens `FULL_MESSAGE`; an update of the live message in `chatsCtx.chatItems` changes the open view's text; its removal closes the view; `getSelectedCopiedText` of a folded item inside a selection ends at "…" | `ReadMoreTests`: `fullMessage`, the same four cases; a snapshot of `FullMessageView` with a hidden secret |

One iOS case has no automated test: a tap on the icon of a failed message opens only the full-screen view. The routing of a touch between SwiftUI gestures needs a touch, which the unit-test target that CI runs cannot deliver (`scripts/ci/README.md:101`); the plan routes it by the place of the target (6.3), which holds no state to test. It is a case of the device test plan of the pull request, run by the Claude job of the ios-sim workflow when the owner asks for it (`scripts/ci/ios-sim/README.md:3`).

## 8. Order of work

One pull request, `ui: Read more for long messages`, in three commits, each passing the reduced build with the haskell, kotlin and ios scopes. Its description has a `ci-tests` block with the two recording tests (`docs/CONTRIBUTING.md:93`).

1. The core tests that record `read-more.json` and `group-read-more.json`; `ShownText`, the fold and prefix functions with `foldLimits` in both apps, and their tests.
2. The fold in the item view, Read more with the top of the row kept, `extendedItems`, the drag-selection copy, the 1,000-character previews, their tests and snapshots.
3. The expand icon and its tap target, the full-screen view, their tests and snapshots.
