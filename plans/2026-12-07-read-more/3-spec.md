# Read more for long messages: specification

Part 3 of the plan, for the agents who implement it and for code reviewers.
- People: [1-people.md](1-people.md).
- Decisions: [2-decisions.md](2-decisions.md).
- Open questions: [questions.md](questions.md).

Paths:
- Kotlin `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`;
- iOS `apps/ios/`.

Lines are of master e574221e1, merged into this branch.
The core and its API are unchanged (D13). Core tests record the app fixtures (section 7).

## 1. Types

Kotlin, `views/chat/item/TextItemView.kt`:

```kotlin
class FoldLimits(val maxLines: Int, val shownLines: Int, val lineChars: Int)

// the part of a message's formatted text that is drawn
class ShownText(val formattedText: List<FormattedText>, val markdownBlocks: List<MarkdownBlock>?)

// over 24 lines to 16, a silent message over 8 to 4
// 32 characters a line on phones, 80 on desktop
fun foldLimits(meta: CIMeta): FoldLimits

// the first limits.shownLines lines, with "…" when the cut falls inside a line
// null: the text is within limits.maxLines
// drawnText: the text that the view draws for a segment
fun foldedText(text: ShownText, limits: FoldLimits, drawnText: (FormattedText) -> String): ShownText?

// the folded text with "Read more" on a line of its own
fun withReadMore(fold: ShownText, readMore: String): ShownText

// the text ends with "Read more"
fun endsWithReadMore(fts: List<FormattedText>): Boolean
// the text range of the last shown line before "Read more", which draws the typing dots of a live message
// null: not folded, or a card before "Read more"
fun readMoreTypingIndex(fts: List<FormattedText>, blocks: List<MarkdownBlock>): Int?

// the item as the full-screen view draws it
sealed class FullMessage {
  class Text(val item: ChatItem): FullMessage()
  class MarkedDeleted(val item: ChatItem): FullMessage()
  object Closed: FullMessage()
}
fun fullMessage(items: List<ChatItem>, opened: ChatItem): FullMessage

fun showFullMessage(chatsCtx: ChatModel.ChatsContext, chat: Chat, ci: ChatItem)

// the reason of a report, as the chat draws it before the text; null for other items
fun itemPrefix(ci: ChatItem): AnnotatedString?
```

Kotlin, `views/chat/item/FramedItemView.kt`:

```kotlin
// the text that the item view draws: the live text of a live message
fun itemText(ci: ChatItem): String

// the formatted text that the item view draws:
// the plain text as one segment, without the link of a chat card
fun itemShownText(ci: ChatItem): ShownText

// the fold of the item in the chat:
// foldedText of itemShownText with foldLimits(ci.meta) and the drawn text of its segments
fun itemFold(ci: ChatItem, linkMode: SimplexLinkMode): ShownText?
```

Kotlin, changed signatures:

```kotlin
// model/ChatModel.kt, Format.Modal companion
const val Message = "message"

// views/chat/TextSelection.kt
data class ItemContext(
  val selectionIndex: Int = -1,
  val readMore: (() -> Unit)? = null      // null: the message is drawn whole
)
// SelectionManager
fun getSelectedCopiedText(
  items: List<MergedItem>, revealedItems: Set<Long>, extendedItems: Set<Long>, linkMode: SimplexLinkMode
): String
// SelectionManager
fun snapSelection(items: List<MergedItem>, extendedItems: Set<Long>, linkMode: SimplexLinkMode)
// the item as drawn, folded without "Read more"
private fun selectionItem(ci: ChatItem, extendedItems: Set<Long>, linkMode: SimplexLinkMode): ChatItem
fun BoxScope.SelectionHandler(
  manager: SelectionManager,
  listState: State<LazyListState>,
  mergedItems: State<MergedItems>,
  revealedItems: State<Set<Long>>,
  extendedItems: State<Set<Long>>,
  linkMode: SimplexLinkMode
): Modifier

// views/chat/item/TextItemView.kt
// messageSigned null: a chain address as its text, as MarkdownText draws it
fun segmentDisplayText(
  ft: FormattedText, mentions: Map<String, CIMention>?, linkMode: SimplexLinkMode, messageSigned: Boolean? = true
): String
// liveMeta: the meta whose live state draws the typing dots in this text
fun MarkdownText(
  ..., liveMeta: CIMeta? = meta, ..., onReadMore: (() -> Unit)? = null
)

// views/chat/item/FramedItemView.kt
// one parameter, without a default: the fold of the item, null for a message drawn whole
fun CIMarkdownText(..., fold: ShownText?)

// views/chat/item/ChatItemView.kt, local to ChatItemView
// "Full screen" in the message menu, when the fold rule applies to the item
@Composable fun FullScreenItemAction()

// views/chat/ChatView.kt
// keeps the top edge of the visible row of the item:
// - for a row with a row above it, by a scroll request, and returns null;
// - for the oldest loaded row, returns its top edge, which placeTopOfRow restores;
// - null when the row is not visible
internal fun LazyListState.keepTopOfRow(id: Long): Int?
// waits until the top edge of the row moves from top, then requests the scroll that places it at top
internal suspend fun LazyListState.placeTopOfRow(id: Long, top: Int)

// views/chat/ChatItemInfoView.kt, local to ChatItemInfoView
fun TextBubble(..., onReadMore: (() -> Unit)? = null)

// views/helpers/ModalView.kt
enum class ModalViewId { ..., FULL_MESSAGE }
```

`views/chat/item/CIMetaView.kt` is unchanged (D22).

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

public func foldLimits(_ meta: CIMeta) -> FoldLimits
public func foldedText(_ text: ShownText, _ limits: FoldLimits, _ drawnText: (FormattedText) -> String) -> ShownText?
public func withReadMore(_ fold: ShownText, _ readMore: String) -> ShownText
public func endsWithReadMore(_ fts: [FormattedText]?) -> Bool
public func readMoreTypingIndex(_ fts: [FormattedText], _ blocks: [MarkdownBlock]) -> Int?

// Format
public static let modalMessage = "message"
```

iOS, changed and new declarations:

```swift
// Shared/Views/Chat/ChatItemView.swift, EnvironmentValues
// the fold of the item and the action of "Read more"; default nil: the message is drawn whole
var readMore: (fold: ShownText, extend: () -> Void)?

// Shared/Views/Chat/ChatItem/MsgContentView.swift
var openModal: ((Format) -> Void)? = nil      // MsgContentView and MarkdownView
// where the typing dots of a live message go in the text that messageText draws:
// before the line of "Read more", else at its end
func typingDotsAt(_ s: NSAttributedString, _ fts: [FormattedText]?) -> Int
// MsgContentView: the texts that msgContentView and blockTextView draw, with the typing dots
func msgText() -> MsgTextResult
func blockText(
    _ fts: [FormattedText], _ blocks: [MarkdownBlock], _ index: Int, _ range: Range<Int>,
    _ font: UIFont, _ secretStart: Int, _ last: Bool
) -> MsgTextResult
// the text that messageText draws for a segment
func segmentDisplayText(_ ft: FormattedText, mentions: [String: CIMention]?, messageSigned: Bool?) -> String
enum FullMessage { case text(ChatItem), markedDeleted(ChatItem), closed }
func fullMessage(_ items: [ChatItem], _ opened: ChatItem) -> FullMessage
struct FullMessageView: View {
    @ObservedObject var chat: Chat
    @ObservedObject var im: ItemsModel
    let chatItem: ChatItem
    let close: () -> Void
}

// Shared/Views/Chat/ChatItem/FramedItemView.swift
func itemText(_ ci: ChatItem) -> String
func itemShownText(_ ci: ChatItem) -> ShownText
func itemFold(_ ci: ChatItem) -> ShownText?
@Environment(\.readMore) private var readMore                // FramedItemView

// Shared/Views/Chat/ChatView.swift
@State var extendedItems: Set<Int64>                       // ChatView
let readMore: (() -> Void)?                                // ChatItemWithMenu
// ChatItemWithMenu: folded, the item's fold is not null
private func menu(_ ci: ChatItem, _ range: ClosedRange<Int>?, live: Bool, folded: Bool) -> some View
@State private var showFullMessageSheet: Bool              // ChatItemWithMenu: the full-screen view is shown
var fullScreenButton: Button<some View>                    // ChatItemWithMenu: "Full screen" in the message menu
func updateItemsKeepingTop(of id: Int64, _ scrollView: EndlessScrollView<MergedItem>, _ items: [MergedItem])

// Shared/Views/Chat/ChatItemInfoView.swift
@State var extendedVersions: Set<Int64>                    // ChatItemInfoView; internal, as the snapshot test sets it
var openModal: ((Format) -> Void)?                         // TextBubble
```

## 2. State machines

The fold state of a long item, per open chat:

| State | Event | Next state |
|---|---|---|
| Folded | tap on "Read more" | Extended; the top of the item stays where it was |
| Extended | the chat is closed, or another chat is opened | discarded; Folded on the next opening |
| Folded or Extended | "Full screen" in the message menu | unchanged; the full-screen view is shown |
| Folded or Extended | the item is updated | unchanged; the fold is computed from the new item |

An update is a live message's update, an edit or a change of priority.

```
extendedItems: Set<ItemId>      -- empty when the chat is opened, and when another chat is opened
fold(item)     = itemFold(item) = foldedText(itemShownText(item), foldLimits(item.meta), segmentDisplayText)
readMore(item) = item.id ∉ extendedItems ? action : null
                 -- the fold is drawn when fold(item) != null and readMore(item) != null
fullScreen(item) = fold(item) != null      -- "Full screen" in the message menu
```

Kotlin, `views/chat/ChatView.kt:1828`, beside `revealedItems`:
- `val extendedItems = rememberSaveable(chatInfo.id, stateSaver = serializableSaver())`
  `{ mutableStateOf(setOf<Long>()) }`.
- A rotation restores it, another chat resets it, and a closed chat discards it.
- The Android activity handles only `uiMode` (`apps/multiplatform/android/src/main/AndroidManifest.xml:62`).
  So a rotation recreates the composition.
- `revealedItems` is cleared on each composition (`:2632-2633`), so `extendedItems` is keyed instead.

iOS:
- `@State` beside `revealedItems` (`Shared/Views/Chat/ChatView.swift:50`).
- It is set to `Set()` in `onChange(of: chatModel.chatId)` (`:368-372`).
- A closed chat discards the view, since it exists only while `chatModel.chatId` is set.
  See `Shared/Views/ChatList/ChatListView.swift:647-657`.

The fold state of a version in item info, while item info is open:

```
extendedVersions: Set<VersionId>   -- empty when item info is opened
fold(version) = foldedText(ShownText(version.formattedText ?: plain(version text), version.markdownBlocks),
                           foldLimits(item.meta), segmentDisplayText with messageSigned null)
drawn(version) = fold(version) != null && version.id ∉ extendedVersions
                 ? withReadMore(fold(version))
                 : version
```

## 3. Flows

```mermaid
sequenceDiagram
  participant U as Reader
  participant CV as Chat view: extendedItems, list
  participant IV as Item view: CIMarkdownText
  participant MN as Message menu
  participant FS as Full-screen view
  Note over CV,IV: fold = itemFold(item): null for a short message; limits by the item's priority
  Note over CV,IV: Kotlin computes it in the item view; iOS in the row, for the item view and the menu
  CV->>IV: readMore (null when extended); iOS: with the fold
  IV->>U: the first 16 or 4 lines, "…" when inside a line
  IV->>U: Read more with the time
  U->>IV: tap on Read more
  IV->>CV: readMore()
  Note over CV: the list keeps the top of the row; extendedItems += id
  CV->>IV: readMore = null
  IV->>U: the whole text below the part already on the screen, the time at its end
  U->>MN: long press, or right click on desktop
  Note over MN: "Full screen" when itemFold(item) != null, folded or extended
  U->>MN: Full screen
  MN->>FS: the chat's items, the item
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
-- foldedText counts the drawn text: drawnText(ft), the text that the view draws for a segment:
--   markup tokens as drawn:
--     "\n" for line breaks
--     " " for a soft break
--     "" for marks
--   escapes as ""
--   a link as its label; a SimpleX link in the description mode as its description and server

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

segmentAt(fts, p) = (i, o): segment i is the first segment with start ≤ p < end, o = p - start
  o = 0 when segment i is a markup segment, and when its format is none of these:
    none, bold, italic, strikeThrough, snippet, secret, small, colored
  -- links, mentions, commands are kept whole or cut before
  -- for these formats the drawn text is the source text, so o is an offset in both

keep(text, (p, mark)):
  (i, o) = segmentAt(text.formattedText, p)
  if mark && the kept part of p's line has no text outside markup:  -- the line starts with a link at the cut
    if p's line is the first line:                                  -- the link is kept whole
      mark = the line goes on after segment i; (i, o) = (i + 1, 0)
    else:                                                           -- the cut moves to the end of the line before
      (p, mark) = (p's line start - 1, false); (i, o) = segmentAt(text.formattedText, p)
  kept = fts[0 ..< i] + (o > 0 ? [FormattedText(prefix(fts[i].text, o), fts[i].format)] : [])
  n = count(kept)
  if mark: kept += [FormattedText("…", none)]
  return ShownText(kept, text.markdownBlocks?.compactMap(cutBlock(_, n, mark)))
  -- blocks after the first block with from ≥ n are not read

cutRange(r, n, mark):
  r.from >= n                          -> null
  mark && r.from <= n - 1 && r.to >= n -> SegmentRange(r.from, n + 1)     -- includes "…"
  otherwise                            -> SegmentRange(r.from, min(r.to, n))

cutBlock(b, n, mark):
  paragraph, heading, quote, codeBlock -> the block with cutRange(content), or null
  rule(m)                              -> m.from < n ? b : null
  list(items)                          -> entries with cutRange(content), children cut alike
                                          null when none is left
  table(header, rows)                  -> header cells and row cells by cutRange, empty rows dropped
                                          null when the header is empty

withReadMore(fold, readMore):
  blocks != null:
    fts + [FormattedText("\n", markup(lineBreak)), FormattedText(readMore, modal("message", ""))]
    blocks + [paragraph(SegmentRange(count - 1, count))]
  blocks == null:
    fts + [FormattedText("\n", none), FormattedText(readMore, modal("message", ""))]
```

`foldedText` reads whole lines until their count passes `limits.maxLines`.
A message is within about 15,000 characters (`src/Simplex/Chat/Protocol.hs:999-1000`).

Kotlin, in `views/chat/item/TextItemView.kt`, beside `segmentDisplayText` (`:117-140`):

```kotlin
fun foldLimits(meta: CIMeta): FoldLimits {
  val lineChars = if (appPlatform.isDesktop) 80 else 32
  return if (meta.silent) FoldLimits(maxLines = 8, shownLines = 4, lineChars = lineChars)
  else FoldLimits(maxLines = 24, shownLines = 16, lineChars = lineChars)
}
```

iOS, in `SimpleXChat/ChatTypes.swift`, beside `blockTextRanges` (`:6075-6077`):

```swift
public func foldLimits(_ meta: CIMeta) -> FoldLimits {
    meta.silent
    ? FoldLimits(maxLines: 8, shownLines: 4, lineChars: 32)
    : FoldLimits(maxLines: 24, shownLines: 16, lineChars: 32)
}
```

The priority of an item:
- `CIMeta.silent` is `(priority ?: 0) < 0`:
  - Kotlin `model/ChatModel.kt:4219, 4225`;
  - iOS `SimpleXChat/ChatTypes.swift:4560, 4565`.
- The core sends `priority` in each item's meta:
  - `-1` for silent;
  - `1` for high;
  - omitted for normal.
  - See `src/Simplex/Chat/Messages.hs:538, 1514-1516` and `src/Simplex/Chat/Protocol.hs:664-692`.
- A received item has the priority of its sender's message, and an update with another priority changes it.
  See `src/Simplex/Chat/Library/Subscriber.hs:2153-2167, 2448-2464`.
  So the fold is computed from the item's current priority.
- The limits do not depend on the layout (D12), so the fold has no layout parameter.
- Phones and tablets run the same apps and use 32.

`segmentDisplayText` is the drawn text.
- Kotlin (`:117-140`): its `messageSigned` becomes `Boolean? = true`.
  - A chain address link is `ft.text` when it is null, as `MarkdownText` draws it without `messageSigned` (`:432-434`).
  - So item info, which draws versions without it (`views/chat/ChatItemInfoView.kt:58-69`), counts what it draws.
- iOS: `segmentDisplayText` is new, beside `messageText` (`Shared/Views/Chat/ChatItem/MsgContentView.swift:552`).
  - It returns the strings that `messageText` appends for each format.
  - It reads the SimpleX link mode as `messageText` does (`privacySimplexLinkModeDefault`, `:710`).
  - A chain address is `ft.text` when `messageSigned` is nil (`:749-750`).
  - A command is `ft.text`, as in Kotlin.

### 6.2. The fold in the item view

The fold is computed once, in the item view, from which the text box and the meta read it.
- The text box draws the fold and "Read more".
- The meta is unchanged (D22).

Kotlin, `views/chat/item/FramedItemView.kt`:
- `itemText(ci)` is the expression at `:521`, which `CIMarkdownText` uses in its place.
- `itemShownText(ci)` is `ShownText(fts, ci.markdownBlocks)`,
  with `fts = ci.formattedText ?: FormattedText.plain(itemText(ci))`.
  - For an `MCChat` item, `fts` is `stripFormattedTextLink(fts, link) ?: emptyList()`.
  - `stripFormattedTextLink` (`views/chat/item/TextItemView.kt:853-865`) returns null for an empty result.
- `itemFold(ci, linkMode)` is `foldedText(itemShownText(ci), foldLimits(ci.meta)) { … }`,
  with `segmentDisplayText(it, ci.mentions, linkMode, ci.messageSigned)` in the braces.
- `FramedItemView`, after `layout` (`:56`): `val fold = remember(ci, linkMode) { itemFold(ci, linkMode) }`.
  - Each of the nine calls of `CIMarkdownText` passes `fold = fold`.
    They are at `:243, 426, 437, 443, 449, 458, 474, 483, 485`.
  - The call at `:243` is in the local `ciFileView` (`:239-245`), declared after `fold`.
  - The five caption calls (`:243, 426, 437, 443, 474`) use the default `onLinkLongClick = {}`.
    So a long press on "Read more" in a caption does what a long press on a link in a caption does now: nothing.
- `CIMarkdownText(..., fold)` (`:506-550`):
  - `val ctx = LocalItemContext.current`;
  - `val readMoreText = stringResource(MR.strings.whats_new_read_more)`;
  - the drawn item is `ci.copy(formattedText = f.formattedText, markdownBlocks = f.markdownBlocks)`
    with `f = withReadMore(fold, readMoreText)` when `fold != null && ctx.readMore != null`, else `ci`;
  - `bases` (`:522`) are computed from the drawn item;
  - `MarkdownText(..., onReadMore = ctx.readMore)`, with the drawn item's text and blocks.

Kotlin, `views/chat/item/TextItemView.kt`:
- `MarkdownText` passes `onReadMore` to each `MarkdownText` of the block layout (`:235-242`).
- The `MODAL` tap (`:541-545`):
  `if (modal.modalName == Format.Modal.Message) onReadMore?.invoke() else openMarkdownModal(modal)`.
- The typing dots of a folded live message end the last shown line, before the line of "Read more" (D19).
  - `liveMeta` replaces `meta` in the typing animation (`:278-299`) and where the dots are appended (`:311`, `:480`).
  - In the inline layout, the dots are appended before the line break that precedes "Read more", else at the end.
    `endsWithReadMore` tells it; the line break is the segment before the last.
  - In the block layout, `readMoreTypingIndex` names the text range before the paragraph of "Read more".
    - Its `MarkdownText` gets `liveMeta = meta`.
    - The paragraph of "Read more" gets `meta` for the reserve, without `liveMeta`.
  - When a code block, table or rule precedes "Read more", the index is null.
    The dots stay after "Read more", on the line below the card, where an unfolded message draws them.
- The long press (`:502-511`) also calls `onLinkLongClick("")` on a `MODAL` annotation.
  - The tap on it is consumed (`:556-562`).
  - In a text, report, link or unknown message, it opens the message menu (`views/chat/item/ChatItemView.kt:129`).

Kotlin, `views/chat/ChatView.kt`:
- `:1828`: `extendedItems`, as in section 2. `NotifyChatListOnFinishingComposition` is unchanged.
- `:2489`: `ItemContext(selectionIndex = index, readMore = if (item.id in extendedItems.value) null else readMore)`.
  `scope` is a `rememberCoroutineScope()` of the list, and `readMore` is:

  ```kotlin
  val readMore = remember(item.id) {
    {
      val top = listState.value.keepTopOfRow(item.id)
      extendedItems.value += item.id
      if (top != null) scope.launch { listState.value.placeTopOfRow(item.id, top) }
    }
  }
  ```
- `keepTopOfRow(id)`, beside `keepTopRowInPlace` (`:2611-2622`), as it keeps a row's top edge:
  - `row` is the visible row whose key's first value is `id` (`keyForItem`, `:3743`), else null;
  - `top = row.offset + row.size`;
  - when `row.index < layoutInfo.totalItemsCount - 1`, it calls `requestScrollToItem(row.index + 1, -top)`
    and returns null: at the next measure, the row above stays in place and the extended row grows downward;
  - otherwise it returns `top`.
- `placeTopOfRow(id, top)`:
  - it follows the row's top edge in `layoutInfo` by `snapshotFlow`, until it is not `top` or the row is not visible;
  - then it calls `requestScrollToItem(row.index, -(top - row.size))`, which places its top edge where it was;
  - so the oldest loaded row also grows downward (D14).
- In a chat shorter than the window, the top is not kept (D18).
  - The extended message and the message above it move up by the same distance.
  - `readMoreInChatShorterThanWindow` observes it (run 49147426546).
  - In a chat longer than the window the top stays (`readMoreKeepsTopAndAnotherChatFoldsAgain`).

iOS:
- `Shared/Views/Chat/ChatItemView.swift`: the environment key `ReadMore` (nil), as `Revealed` (`:17-19, 30-33`).
- `Shared/Views/Chat/ChatView.swift`:
  - `@State var extendedItems: Set<Int64> = Set()` beside `revealedItems` (`:50`);
  - `ChatItemWithMenu` (`:949-970`, declared at `:1736`) is passed
    `readMore: extendedItems.contains(ci.id) ? nil : { readMore(ci.id) }`;
  - `chatItemWithMenu` (`:2287`) computes the fold once per row: `let fold = itemFold(ci)`;
  - it passes `menu(ci, range, live: live, folded: fold != nil)` to `.contextMenu` (`:2317`);
  - beside `.environment(\.revealed, revealed)` (`:2314`) it adds `.environment(\.readMore, ...)`:
    the fold with `readMore` when both are not null, else null.
- `ChatView.readMore(id)`:
  - `extendedItems.insert(id)`;
  - `updateItemsKeepingTop(of: id, scrollView, mergedItems.boxedValue.items)`.
- `updateItemsKeepingTop`, a file-scope function beside `updateItemsKeepingPosition` (`:3495-3510`):
  - `y0` is the top of the item's visible cell, found in `scrollView.listState.visibleItems` by `item.newest().item.id`;
  - `scrollView.updateItems(items, true)`;
  - when the cell was visible, `scrollView.scroll(by: y1 - y0, animated: false)`, where `y1` is its new top.
- Why the scroll restores the top:
  - `updateCell` changes only a cell's height (`Shared/Views/Chat/EndlessScrollView.swift:77-80`);
  - `adaptItems` then moves the newest cell up when it is the first visible one (`:369-371`);
  - it leaves the origin of another first visible cell unchanged (`:377-424`);
  - it stacks the cells above the first visible one upward from it (`:425-435`);
  - the scroll by `y1 - y0` restores the top in each of the three cases, and is 0 when the top did not move.
- `Shared/Views/Chat/ChatItem/FramedItemView.swift`:
  - `itemText(ci)` is the expression at `:436`, which `ciMsgContentView` uses in its place;
  - `itemShownText(ci)` as in Kotlin, with `stripFormattedTextLink(fts, link) ?? []` for `.chat`
    (`MsgContentView.swift:1219-1229`);
  - `itemFold(ci)` as in Kotlin, with `segmentDisplayText($0, mentions: ci.mentions, messageSigned: ci.messageSigned)`;
  - `FramedItemView` reads `@Environment(\.readMore)` and computes no fold.
- `ciMsgContentView` (`:435-471`), when `readMore` is not null:
  - `MsgContentView` draws `withReadMore(readMore.fold, readMoreText)`,
    with `NSLocalizedString("Read more", comment: "profile description teaser")`;
  - with `openModal: { if case .modal(Format.modalMessage, _) = $0 { readMore?.extend() } }`.
- Items drawn outside a chat row, such as previews, get no `readMore`, so they are drawn whole.
- `Shared/Views/Chat/ChatItem/MsgContentView.swift`:
  `msgTextView` (`:204-211`) passes `openModal` to `msgTextResultView`, which handles `.modal` taps
  (`:243-255, 342-343`).
- The typing dots (D19), `MsgContentView.swift`:
  - the text of `msgContentView` (`:173-202`, the dots at `:194`) moves to `msgText()`;
    it inserts them at `typingDotsAt(s, formattedText)`:
    before the line break that precedes "Read more", else at the end;
  - the text of `blockTextView` (`:131-163`, the dots at `:154`) moves to `blockText(...)`;
    it appends them to the text range `readMoreTypingIndex(fts, blocks)` when it is not nil, else to the last block;
  - both views draw what these return, with the meta's reserve.
- A tap on "Read more" in a failed message also shows its status alert, as a tap on a link in it does now.
  Both are simultaneous gestures (`MsgContentView.swift:272`, `FramedItemView.swift:160-168`).

### 6.3. "Full screen" in the message menu

The message menu has "Full screen" when the fold rule applies to the item: `itemFold` is not null (D21).
- So the item is there on a folded message and on one extended in place.
- The menu opens as now: a long press on phones, a right click on desktop.
- The item opens the full-screen view (6.4).
- The meta has no icon, and its reserve is unchanged (D22).
- Kotlin computes the fold for the menu only while the menu is shown, as `DropdownMenu` composes its items then.
- iOS builds the menu with each row's body, so the row computes the fold once for its view and its menu (6.2).

Kotlin, `views/chat/item/ChatItemView.kt`:
- A local `FullScreenItemAction()` in `ChatItemView`, beside `DeleteItemMenu` (`:384`):

  ```kotlin
  if (itemFold(cItem, linkMode) != null) {
    ItemAction(stringResource(MR.strings.full_screen_view), painterResource(MR.images.ic_article), onClick = {
      showFullMessage(chatsCtx, chat, cItem)
      showMenu.value = false
    })
  }
  ```
- `MsgContentItemDropdownMenu` (`:395`) calls it:
  - in the menu of a message, after Copy (`:452`);
  - in the menu of a report, after "Archive report" (`:402`).
- The menu opens with `combinedClickable(onLongClick)` and `onRightClick` of the bubble (`:334, 341`).
- `ic_article` is an existing icon, which the Markdown file view also uses (`views/chat/item/MarkdownFileView.kt:157`).
- The new string `full_screen_view`, "Full screen", is in `moko-resources/base/strings.xml`.

iOS, `Shared/Views/Chat/ChatView.swift`, in `ChatItemWithMenu`:
- `menu(ci, range, live:, folded:)` (`:2466`) shows `fullScreenButton` when `folded`:
  - in the menu of a message, after Copy (`:2485`);
  - in the menu of a report, after "Archive report" (`:2469`).
- `fullScreenButton`, beside `forwardButton` (`:2577`):
  `Label(NSLocalizedString("Full screen", comment: "chat item action"), systemImage: "doc.text")`.
  It sets `showFullMessageSheet = true`.
- `@State private var showFullMessageSheet = false`, beside `showChatItemInfoSheet` (`:1765`).
- `chatItemWithMenu` presents the view after the item info sheet (`:2404`):

  ```swift
  .appSheet(isPresented: $showFullMessageSheet) {
      FullMessageView(chat: chat, im: im, chatItem: ci, close: { showFullMessageSheet = false })
  }
  ```
  - The sheet takes the chat's theme and layout from the environment of the row, as the item info sheet does.
    The row sets the layout (`ChatView.swift:976`).
    `testSheetTakesTheChatLayoutOfItsView` checks that a sheet takes it.
  - The menu is the item's `contextMenu` (`:2317`).

### 6.4. The full-screen view

The view shows what the chat shows for the item, as it is now.
On each draw, `fullMessage(the chat's items, the item as opened)` decides, in both apps:

```
fullMessage(items, opened):
  item = the item of items with opened's id, else -> Closed
  item.meta.itemDeleted != null && (opened.meta.itemDeleted == null || item.isDeletedContent) -> MarkedDeleted(item)
  otherwise -> Text(item)
```

- `Text`: the text as in the chat, and Copy is shown. The text has:
  - `itemText` and `itemShownText`;
  - the reason of a report before it, as the chat draws it;
  - mentions, and the user's member id;
  - chain-address links with `messageSigned`;
  - commands that send as in the chat;
  - the chat's layout and theme.
- `MarkedDeleted`: the chat's `MarkedDeletedItemView`, revealed.
  - The chat draws it when the item is not revealed or its content is deleted:
    Kotlin `views/chat/item/ChatItemView.kt:316`, iOS `Shared/Views/Chat/ChatItemView.swift:78`.
  - The view opens only from an item drawn with its text, so an item marked deleted at opening was revealed.
  - Copy is not shown, as the chat offers no Copy for it (Kotlin `ChatItemView.kt:563-575`).
- `Closed`: the view closes, at the first draw too.

Kotlin, `views/chat/item/TextItemView.kt`, beside `showFullProfileDescription` (`:75-96`):

```
showFullMessage(chatsCtx, chat, ci):
  current = { fullMessage(chatsCtx.chatItems.value, ci) }
  layout = chat.chatInfo.activeChatLayout(chatModel.currentUser.value)                -- as ChatView.kt:268
  if desktop and ModalManager.center.isTopModalOpen(FULL_MESSAGE): close it
  ModalManager.center.showModalCloseable(id = FULL_MESSAGE, endButtons = {
    (current() as? FullMessage.Text)?.let {
      MarkdownFileCopyButton(it.item.content.text, it.item.content.text.encodeToByteArray().size, maxSize = null)
    }
  }) { close ->
    when (val m = current()) {
      Closed -> LaunchedEffect(Unit) { close() }
      else ->
        -- as ChatView.kt:272-273
        CompositionLocalProvider(LocalChatLayout provides layout, LocalBubbleLayout provides (layout != Terminal)) {
          SimpleXThemeOverride(the chat's theme, as ChatView.kt:278-282) {
            ColumnWithScrollBar {
              AppBarTitle(saved_message_title | sent_message | received_message)      -- as ChatItemInfoView.kt:258
              MarkedDeleted -> MarkedDeletedItemView(
                                 chatsCtx, m.item, chat.chatInfo, chat.chatInfo.timedMessagesTTL,
                                 revealed = remember { mutableStateOf(true) },
                                 showViaProxy = false, showTimestamp = true
                               )
              Text -> MarkdownText(
                        itemText(m.item), itemShownText(m.item).formattedText, itemShownText(m.item).markdownBlocks,
                        mentions = m.item.mentions, userMemberId, messageSigned = m.item.messageSigned,
                        toggleSecrets = true, sendCommandMsg as CIMarkdownText (FramedItemView.kt:535),
                        uriHandler = LocalUriHandler.current, linkMode = chatModel.simplexLinkMode.value,
                        prefix = itemPrefix(m.item), blockLayout = true, cardColor = sent ? sentQuote : receivedQuote,
                        body1 in 22 sp lines, padding horizontal DEFAULT_PADDING
                      )
            }
          }
        }
    }
  }
```

Notes on the Kotlin view:
- `itemPrefix(ci)`, after `itemPrefixText` (`views/chat/item/TextItemView.kt:173-176`):
  the reason of a report in red italics, else null.
  The report branch of the chat draws it too, in place of its own copy (`views/chat/item/FramedItemView.kt:477-484`).
- The copy button is the Markdown file viewer's (`views/chat/item/MarkdownFileView.kt:171-195`):
  - `fileSize` is the text's UTF-8 size;
  - `maxSize` is null, as on desktop (`:166`).
- A message stays below the button's large-copy alert, so it is copied at once, with the toast "Copied" (`:175-178`):
  - a message is within 15,602 bytes of encoded JSON (`src/Simplex/Chat/Protocol.hs:999-1000`);
  - the alert is at 131,072 bytes (`:66`).
- `MarkedDeletedItemView` takes `revealed` as a state (`views/chat/item/MarkedDeletedItemView.kt:21`).
- `chatsCtx.chatItems` (`model/ChatModel.kt:448`) contains a `SnapshotStateList`.
  An update replaces the item at its index (`:794-804`), so the view is drawn again.
- On Android `ModalManager.center` is full screen.
  On desktop it is shown over the chat and closed when another chat is opened (`App.kt:395-428`).

iOS, `Shared/Views/Chat/ChatItem/MsgContentView.swift`, beside `FullProfileDescriptionView` (`:457-482`):

```
FullMessageView(chat, im, chatItem, close):
  switch fullMessage(im.reversedChatItems, chatItem) {
  case .closed: Color.clear.onAppear { close() }
  case .text(item), .markedDeleted(item):
    NavigationView {
      ScrollView {
        .markedDeleted: MarkedDeletedItemView(chat: chat, im: im, chatItem: item).environment(\.revealed, true)
        .text: MsgContentView(
                 chat: chat, text: itemText(item),
                 formattedText: itemShownText(item).formattedText, markdownBlocks: itemShownText(item).markdownBlocks,
                 textStyle: .body, mentions: item.mentions, userMemberId: chat.chatInfo.groupInfo?.membership.memberId,
                 messageSigned: item.messageSigned, prefix: the reason of a report as attrString, else nil,
                 blockLayout: true, cardColor: sent ? sentQuote : receivedQuote
               )
                 .environment(\.containerBackground, UIColor(theme.colors.background)).padding()
      }
        .modifier(ThemedBackground())
        .navigationTitle("Received message" | "Sent message" | "Saved message")
        .navigationBarTitleDisplayMode(.inline)
        .toolbar {
          .text only, trailing:
            Button { UIPasteboard.general.string = item.content.text } label: { Image(systemName: "doc.on.doc") }
        }
    }.navigationViewStyle(.stack)
  }
```

Notes on the iOS view:
- `Color.clear.onAppear` runs when the item is gone at the first draw and when it goes later.
  The branch appears either way.
- `containerBackground` is the colour that `messageText` paints hidden secrets with.
  See `MsgContentView.swift:581, 665-666`.
  - Its default is clear (`Shared/Views/Chat/ChatItemView.swift:21-23`), which `withAlphaComponent(1)` turns to black.
  - The view draws on the theme's background (`ThemedBackground`), as `FullProfileDescriptionView` does (`:480`).
- `MsgContentView` draws as `ciMsgContentView` does (`FramedItemView.swift:435-457`):
  - commands that send (`:142`);
  - chain-address links with `messageSigned` (`:42`);
  - the reason of a report, `reason.attrString`, as the chat's `.report` case (`FramedItemView.swift:237-238`).
- `im` is the `ItemsModel` of `ChatItemWithMenu` (`Shared/Views/Chat/ChatView.swift:1737`).
  - It publishes each change of `reversedChatItems` (`Shared/Model/ChatModel.swift:74-107`).
  - An update replaces the item at its index (`:904-907`).
- The sheet takes the chat's theme and layout from the row's environment (6.3).

### 6.5. Item info

Each version is folded with the limits of its item (`foldLimits(ci.meta)`), counted as item info draws it:
- with the item's mentions;
- with the description mode of SimpleX links;
- with chain addresses as text (`messageSigned` null).

Kotlin `TextBubble` and iOS `MarkdownView` draw them so:
- Kotlin `views/chat/ChatItemInfoView.kt:58-69`;
- iOS `Shared/Views/Chat/ChatItem/MsgContentView.swift:835-871`.

Kotlin, `views/chat/ChatItemInfoView.kt`:
- `ChatItemInfoView` (`:49`): `val extendedVersions = remember { mutableStateOf(setOf<Long>()) }`.
- `ItemVersionView` (`:78-128`):

  ```kotlin
  val fold = remember(ciVersion) {
    val shown = ShownText(ciVersion.formattedText ?: FormattedText.plain(text), ciVersion.markdownBlocks)
    foldedText(shown, foldLimits(ci.meta)) {
      segmentDisplayText(it, ci.mentions, SimplexLinkMode.DESCRIPTION, messageSigned = null)
    }
  }
  ```
  When `fold != null && ciVersion.chatItemVersionId !in extendedVersions.value`, `TextBubble` is passed:
  - the formatted text and blocks of `withReadMore(fold, readMore)`;
  - `onReadMore = { extendedVersions.value += ciVersion.chatItemVersionId }`.
- `TextBubble` (`:55-76`): `onReadMore` is passed to `MarkdownText`.
- Share and Copy of a version (`:114-126`) are unchanged: they use the version's whole text.

iOS, `Shared/Views/Chat/ChatItemInfoView.swift`:
- `@State var extendedVersions: Set<Int64> = []` in `ChatItemInfoView` (`:14-24`).
  The versions are in a `LazyVStack` (`:259-263`), whose rows lose their own state when they are scrolled away.
- `itemVersionView` (`:277-306`): the fold as in Kotlin,
  with `segmentDisplayText($0, mentions: ci.mentions, messageSigned: nil)`.
  When folded and not extended, `textBubble` draws `withReadMore(fold, …)` with this `openModal`:
  `{ if case .modal(Format.modalMessage, _) = $0 { extendedVersions.insert(itemVersion.chatItemVersionId) } }`.
- `textBubble` and `TextBubble` (`:308-339`) pass `openModal` to `MarkdownView`.
  It passes it to both `msgTextResultView` calls (`MsgContentView.swift:862, 868`).
- Share and Copy of a version (`:286-297`) are unchanged.

### 6.6. Drag selection on desktop

A drag selection copies a folded item as it is drawn, up to "…":
- `selectionItem(ci, extendedItems, linkMode)`, the fold without "Read more":
  - `ci` when `ci.id in extendedItems`;
  - else `itemFold(ci, linkMode)?.let { ci.copy(...) } ?: ci`,
    with `formattedText = it.formattedText, markdownBlocks = it.markdownBlocks` in the copy.
- The selection reads the item as drawn, so that offsets snap to the segments as drawn:
  - `getSelectedCopiedText` (`views/chat/TextSelection.kt:215-228`) calls `selectedItemCopiedText` (`:265-292`)
    with `selectionItem(ci, ...)`;
  - `snapSelection` (`:122-138`) calls `snapOffset` (`:295-306`) with it.
  - Offsets on "Read more" lie past the display parts of the fold and are not copied.
- `SelectionHandler` (`:315-321`) takes `extendedItems` and passes it at `:340, 349, 413`.
  `views/chat/ChatView.kt:2423` passes `extendedItems`.
- The bases of the drawn texts come from the drawn item (6.2), so the offsets of the shown part match the copy.

### 6.7. Other places

- These places are unchanged (D15):
  - the chat list;
  - quotes;
  - the compose context;
  - notifications.
- Search results are loaded into the chat's items and drawn in the same list:
  Kotlin `views/chat/ChatView.kt:2438`, iOS `Shared/Views/Chat/ChatView.swift:1205-1211`.
  So they are folded as other messages; a match below the fold is shown after "Read more" (D14).
- The full-screen view of a captioned image, video, file or link preview shows the caption's text only (D14).
- A new message is followed as today, by D4 and D6 of `plans/2026-12-06-ui-jump-live-bell/2-decisions.md`.
  - The chat is at the bottom while the newest message is the lowest one visible.
    This holds also when the message is taller than the screen.
  - See Kotlin `views/chat/ChatView.kt:2577, 2586` and iOS `Shared/Views/Chat/ChatView.swift:3497, 3503-3505`.
  - So a reader inside an extended newest message is moved to the new message.
- The Claude Code plugin sends silent:
  - agents' messages (`packages/simplex-chat-mcp/src/hub.ts:678`);
  - the plan of a prompt (`:932`);
  - Claude's texts during a turn, streamed as live messages (`:1639, 1743`);
  - each part of a split answer except the last (`:1463, 1676-1679`).
- The answer of a turn ends with high priority: its last part, posted or streamed (`:1463, 1676, 1730-1739`).
  So a streamed answer folds at the silent numbers until the turn ends, then at the others (D10).

## 7. Tests

The fixtures, recorded by core tests in `tests/ChatTests/Groups.hs`:
- `tests/fixtures/api/read-more.json`: `apiFixture` with `frMarkdown` of the texts of the vectors below,
  as the NameAlerts tests record markdown.
- `tests/fixtures/api/updates/group-read-more.json`:
  - a test "read more recorded for the apps" records with `eventsFixture`,
    as "live message recorded for the apps" does (`:1791-1818`);
  - priorities are sent as `testGroupPriorityRecordings` sends them (`:7230-7286`);
  - the received messages:
    - 30 lines;
    - 30 lines with high priority;
    - 12 lines, silent;
    - 8 lines, silent;
  - a live message started with 10 lines, updated to 30 and ended.
- A chat card is tested on the recorded parse of its text, in an item that the app test builds.
  The text is 23 lines and a SimpleX link.
  The core tests send chat cards only to contacts, with a signed address (`tests/ChatTests/Profiles.hs:4429-4459`).
- `tests/fixtures/api/read-more-info.json`: in the same test, `apiFixture` of `/_get item info #1 <id>`
  of a received message of 30 lines edited to another text of 30 lines.

Kotlin tests are in `common/src/desktopTest`; iOS tests are in `SimpleX Unit Tests` and `SimpleX Snapshots`.

R1, D5:
- Kotlin, `ReadMoreTest`: `foldedText` on the parses of `read-more.json`.
  `segmentDisplayText` is in the description mode.
  - 24 lines: null;
  - 25 lines: 16, and no "…";
  - one line of 931 characters: cut at the last space before 16 × 32, with "…" after the word;
  - a heading and a list of 30 entries: entries 1 to 15;
  - a code block of 30 lines of 100 characters: its fence line and 15 lines;
  - a table of 30 rows: the header, its delimiter row and 14 rows;
  - two full SimpleX links on lines of their own and 18 lines of text: null;
    each link counts as its description, not its 440 characters;
  - a cut inside a link within a line: before the link, and "…";
  - a line after the first that starts with a link at the cut: the cut after the line before it, and no "…";
  - a first line that starts with a link at the cut: the link kept whole;
  - on desktop, 80 characters a line.
- iOS, `ReadMoreTests`:
  - the same vectors with 32 characters a line;
  - `segmentDisplayText` of each segment of those parses equals the string of `messageText` for that segment alone.

R1, R2, R7 on the core's items:
- Kotlin, `ReadMoreTest`:
  - `foldLimits` of the recorded items:
    - 24 and 16 for the normal and the high-priority message;
    - 8 and 4 for the silent ones.
- Kotlin, `runComposeUiTest`: `FramedItemView` with `ItemContext(readMore = {})` on the recorded items, in both layouts:
  - the 30-line messages draw line 16 and not line 17;
  - the 12-line silent one draws line 4 and not line 5;
  - the 8-line silent one is drawn whole;
  - "Read more" is drawn only on the folded ones;
  - no ink in the link colour right of the time of a folded message (D22);
  - the chat card is drawn whole.
- iOS, `ReadMoreTests`:
  - `itemFold` of the recorded items: folded at line 16, and at line 4 for the 12-line silent one;
  - null for the 8-line silent one and the chat card.
- iOS snapshots:
  - the folded message in both layouts, with nothing right of the time;
  - the cut inside a line in a sent message;
  - the silent one.

R3:
- Kotlin:
  - a tap on "Read more" calls `readMore`;
  - `ChatPositionTest`: after `keepTopOfRow` and the growth of the row, its top is where it was:
    - for the newest row;
    - for a row above it;
    - after `placeTopOfRow`, for the oldest loaded row;
  - `ChatLayout` composed as `GroupChatLayoutPreview` does (`views/chat/ChatView.kt:4013-4075`) with the recorded items:
    - Read more;
    - another chat in the `chat` state, and back;
    - the message is folded.
- iOS, `ChatPositionTests`: the set of extended ids is read by the cells' content, as `ChatView` reads `extendedItems`.
  After the id is added and `updateItemsKeepingTop`, the cell's top is where it was:
  - for the newest cell when it is the first visible one;
  - for a first visible cell with an older index;
  - for a cell above the first visible one.
- iOS: a snapshot of the extended message.

R4:
- Kotlin:
  - the recorded live message is drawn whole at 10 lines and folded after its update to 30;
  - folded, its typing dots end line 16, before "Read more" (D19);
  - with the recorded list parse, they end entry 15;
  - with the recorded code block parse, they follow "Read more".
- iOS, `ReadMoreTests`:
  - the fold of the live message after its update;
  - `MsgContentView.msgText()` of the folded live message has the dots after line 16 (D19);
  - `blockText` has them after entry 15 of the folded list;
  - `blockText` has them after "Read more" of the folded code block.

R6:
- Kotlin, `fullMessage` on the recorded items:
  - the live message after its update: `Text` of the update;
  - marked deleted after opening: `MarkedDeleted`;
  - marked deleted at opening: `Text`;
  - removed: `Closed`.
- Kotlin, `ChatLayout` with a short message and the recorded 12-line silent one, in `runComposeUiTest`:
  - a right click on the short message opens its menu with Copy and without "Full screen";
  - a right click on the folded message opens its menu with "Full screen";
  - after "Read more", its menu still has "Full screen";
  - "Full screen" opens `FULL_MESSAGE`;
  - a right click on a folded report opens its menu with "Full screen" and "Delete report";
  - there "Full screen" opens the view with the reason before the text, "Spam: report 1".
- Kotlin, `runComposeUiTest`, a link at the end of the text, in both layouts:
  a tap on the centre of the link's last character does the same as in the message without a fold.
- Kotlin, `runComposeUiTest`, the view:
  - an update of the live message in `chatsCtx.chatItems` changes the open view's text;
  - its removal closes the view;
  - `getSelectedCopiedText` of a folded item inside a selection ends at "…".
- iOS, `ReadMoreTests`:
  - `fullMessage`, the same four cases;
  - a sheet takes the chat layout of the view that presents it.
- iOS snapshots of `FullMessageView`:
  - a message with a hidden secret;
  - a report, with its reason before the text.

R8:
- Kotlin, `ChatItemInfoView` with `read-more-info.json` in `runComposeUiTest`:
  - each version draws line 16 and not line 17, with "Read more";
  - after a tap on "Read more" of one version, it is drawn whole and the other stays folded;
  - Copy of a folded version copies its whole text.
- iOS, `ReadMoreTests`: the fold of each recorded version.
- iOS: a snapshot of item info with a folded and an extended version.

iOS taps and menus have no unit test.
- The routing of a touch between SwiftUI gestures needs a touch, which the unit-test target that CI runs cannot deliver
  (`scripts/ci/README.md:101`).
- `ReadMoreTests` checks that "Read more" is drawn as a tappable modal link named `message`.
- The menu shows "Full screen" by the fold of the row.
  `ReadMoreTests` checks that fold, `itemFold`, on the recorded items.
- The taps are cases of the device test plan of the branch (`scripts/ci/ios-sim/device-test-plan.md`).
  The Claude job of the ios-sim workflow runs it when the owner asks for it (`scripts/ci/ios-sim/README.md:3`):
  - RM1: the fold, with nothing right of the time;
  - RM2: a tap on "Read more", with the top kept;
  - RM3 and RM4: "Full screen" in the menu of the extended message, and the full-screen view;
  - RM5: the fold after the chat is opened again;
  - RM6: the menu of a short message, without "Full screen".

## 8. Order of work

One pull request, `ui: Read more for long messages`, in three commits.
- Each commit passes the reduced build with the haskell, kotlin and ios scopes.
- Its description has a `ci-tests` block with the recording test (`docs/CONTRIBUTING.md:93`).

1. The core test and the fold functions, with their tests:
   - the core test that records `read-more.json`, `group-read-more.json` and `read-more-info.json`;
   - in both apps:
     - `ShownText` and `FoldLimits`;
     - `foldLimits`;
     - `foldedText`;
     - `withReadMore`;
   - the iOS `segmentDisplayText`.
2. The fold in the app, with its tests and snapshots:
   - the fold in the item view and in item info;
   - Read more with the top of the row kept, and `extendedItems`;
   - the drag-selection copy.
3. The full-screen view, with its tests and snapshots:
   - "Full screen" in the message menu;
   - the full-screen view.
