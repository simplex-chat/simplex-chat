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
class FoldLimits(val maxLines: Int, val shownLines: Int)

// over 24 lines to 16, a silent message over 8 to 4
fun foldLimits(meta: CIMeta): FoldLimits

// line breaks + characters / 16 > limits.maxLines; only such a text is drawn in ReadMoreFold (6.1)
fun foldCandidate(text: String, limits: FoldLimits): Boolean

// content laid out whole; taller than limits.maxLines lines of lineHeight, with readMore:
// the height of its first limits.shownLines lines, the last one faded, and readMoreLine below them
// readMore null: content drawn whole
// longText: set to whether content is taller than the limit, extended or not
@Composable
fun ReadMoreFold(
  limits: FoldLimits,
  lineHeight: TextUnit,
  readMore: (() -> Unit)?,
  longText: MutableState<Boolean>?,
  readMoreLine: @Composable () -> Unit,
  content: @Composable () -> Unit
)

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
```

Kotlin, changed signatures:

```kotlin
// model/ChatModel.kt, Format.Modal companion
const val Message = "message"

// views/chat/TextSelection.kt
data class ItemContext(
  val selectionIndex: Int = -1,
  val readMore: (() -> Unit)? = null,                 // null: the message is drawn whole
  val longText: MutableState<Boolean>? = null         // set for a fold candidate: its text is taller than the limit
)

// views/chat/item/TextItemView.kt
// onReadMore: the tap on a "message" modal link
fun MarkdownText(..., onReadMore: (() -> Unit)? = null)

// views/chat/item/TerminalItemView.kt: internal instead of private, for the alignment lines of a folded text
internal val LastLineLeft = VerticalAlignmentLine(::min)
internal val LastLineRight = VerticalAlignmentLine(::max)
internal val CardBottom = HorizontalAlignmentLine(::max)

// views/chat/item/ChatItemView.kt, local to ChatItemView
// "Full screen" in the message menu, when the text of the row is taller than its fold limit
@Composable fun FullScreenItemAction()

// views/chat/ChatView.kt
// keeps the top edge of the visible row of the item:
// - for a row with a row above it, by a scroll request, and returns null;
// - for the oldest loaded row, returns its top edge, which placeTopOfRow restores;
// - null when the row is not visible
internal fun LazyListState.keepTopOfRow(id: Long): Int?
// waits until the top edge of the row moves from top, then requests the scroll that places it at top
internal suspend fun LazyListState.placeTopOfRow(id: Long, top: Int)

// views/helpers/ModalView.kt
enum class ModalViewId { ..., FULL_MESSAGE }
```

`views/chat/item/CIMetaView.kt` is unchanged (D22).

iOS, `SimpleXChat/ChatTypes.swift`:

```swift
// Format
public static let modalMessage = "message"
```

iOS, changed and new declarations:

```swift
// Shared/Views/Chat/ChatItemView.swift, ChatItemView, passed to FramedItemView; FramedItemView, the same with defaults
var isFoldCandidate: Bool        // init default false: drawn as master
var readMore: (() -> Void)?      // init default nil: the message is drawn whole

// Shared/Views/Chat/ChatItemsMerger.swift, MergedItems
let foldCandidates: Set<Int64>   // the items for which foldCandidate is true, computed in create

// Shared/Views/Chat/ChatItem/MsgContentView.swift
var openModal: ((Format) -> Void)? = nil      // MsgContentView and MarkdownView
struct FoldLimits {
    var maxLines: Int
    var shownLines: Int
}
func foldLimits(_ meta: CIMeta) -> FoldLimits
// as Kotlin foldCandidate, over UTF-16 units
func foldCandidate(_ text: String, _ limits: FoldLimits) -> Bool
// whether a text is taller than its fold limit, for the message menu
struct LongText: PreferenceKey { static var defaultValue: Bool }
// as Kotlin ReadMoreFold from iOS 16; on iOS 15 folded by foldsByEstimate; folds false: content drawn whole
// background: the colour that the last shown line fades to
struct ReadMoreFold<Content: View, ReadMoreLine: View>: View {
    var limits: FoldLimits
    var lineHeight: CGFloat
    var background: Color
    var folds: Bool
    var plainText: String          // iOS 15: the text of the estimate
    var maxTextWidth: CGFloat      // iOS 15: the widest the text can be drawn
    @ViewBuilder var content: () -> Content
    @ViewBuilder var readMoreLine: () -> ReadMoreLine
}
// iOS 15: the text in the body font at maxTextWidth is over maxLines + 4 lines of lineHeight + leading
func foldsByEstimate(_ text: String, width: CGFloat, _ limits: FoldLimits) -> Bool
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
// FramedItemView: master's modifiers of ciMsgContentView and its media width, around the text or its fold
@ViewBuilder private func textFrame<V: View>(
    _ ci: ChatItem, _ rtl: Bool, _ background: Color, @ViewBuilder content: () -> V
) -> some View

// Shared/Views/Chat/ChatView.swift
@State var extendedItems: Set<Int64>                       // ChatView
let isFoldCandidate: Bool                                  // ChatItemWithMenu: the row's item in foldCandidates
let readMore: (() -> Void)?                                // ChatItemWithMenu: nil but for an unextended candidate
// ChatItemWithMenu: "Full screen" in the message menu
func fullScreenButton(_ show: @escaping () -> Void) -> Button<some View>
func updateItemsKeepingTop(of id: Int64, _ scrollView: EndlessScrollView<MergedItem>, _ items: [MergedItem])
// the row of a fold candidate: whether its text is long, by the preference LongText, and the full-screen sheet
struct ReadMoreRow<Content: View>: View {
    var chat: Chat
    var im: ItemsModel
    var chatItem: ChatItem
    @ViewBuilder var content: (_ fullScreen: (() -> Void)?) -> Content   // fullScreen: nil while the text is short
    @State private var long: Bool
    @State private var showFullMessage: Bool
}

// Shared/Views/Chat/ChatItemInfoView.swift
@State var extendedVersions: Set<Int64>                    // ChatItemInfoView; internal, as the snapshot test sets it
var openModal: ((Format) -> Void)?                         // TextBubble
// ChatItemInfoView: master's modifiers and Share and Copy menu of a version bubble, around the bubble or its fold
private func versionFrame<V: View>(
    _ itemVersion: ChatItemVersion, _ backgroundColor: Color, @ViewBuilder content: () -> V
) -> some View
```

## 2. State machines

The fold state of a long item, per open chat:

| State | Event | Next state |
|---|---|---|
| Folded | tap on "Read more" | Extended; the top of the item stays where it was |
| Extended | the chat is closed, or another chat is opened | discarded; Folded on the next opening |
| Folded or Extended | "Full screen" in the message menu | unchanged; the full-screen view is shown |
| Folded or Extended | the item is updated | unchanged; the fold follows the height of the new text |

An update is a live message's update, an edit or a change of priority.

```
extendedItems: Set<ItemId>      -- empty when the chat is opened, and when another chat is opened
line             = the line height of the item's text style
candidate(item)  = foldCandidate(itemText(item), foldLimits(item.meta))        -- 6.1
long(item)       = candidate(item)
                   && the height of its text laid out whole > (foldLimits(item.meta).maxLines + 0.5) * line
readMore(item)   = candidate(item) && item.id ∉ extendedItems ? action : null
folded(item)     = long(item) && readMore(item) != null
                   -- the first foldLimits(item.meta).shownLines * line of the text, the last line faded,
                   -- then "Read more" with the time
fullScreen(item) = long(item)      -- "Full screen" in the message menu
```

The half line keeps a text of exactly 24 lines whole when its blocks round their heights up.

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
folded(version) = foldCandidate(version's text, foldLimits(item.meta))
                  && long(version) by foldLimits(item.meta) && version.id ∉ extendedVersions
```

## 3. Flows

```mermaid
sequenceDiagram
  participant U as Reader
  participant CV as Chat view: extendedItems, list
  participant IV as Item view: ReadMoreFold
  participant MN as Message menu
  participant FS as Full-screen view
  Note over CV: only for a fold candidate, foldCandidate of the row's item
  CV->>IV: readMore (null when extended), the row's longText
  Note over IV: the layout measures the whole text: long when over 24.5 lines, 8.5 silent
  IV->>CV: longText = long
  IV->>U: the first 16 or 4 lines, the last one faded
  IV->>U: Read more with the time, and the typing dots of a live message
  U->>IV: tap on Read more
  IV->>CV: readMore()
  Note over CV: the list keeps the top of the row; extendedItems += id
  CV->>IV: readMore = null
  IV->>U: the whole text below the part already on the screen, the time at its end
  U->>MN: long press, or right click on desktop
  Note over MN: "Full screen" when longText, folded or extended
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

### 6.1. The fold layout, both apps

The text is laid out whole, as on master. One layout pass measures it and decides (D23):

```
fold(text, readMoreLine):
  line  = the line height of the item's text style
  long  = the height of text > (maxLines + 0.5) * line
  shown = shownLines * line
  not long, or readMore null -> text as it is
  otherwise:
    text, clipped to shown; the band [shown - line, shown] fades to nothing
    readMoreLine at shown
    the height: shown + the height of readMoreLine
    the last baseline: the last baseline of readMoreLine
```

Only a fold candidate is drawn in `ReadMoreFold` (D25). Another text is drawn as on master:

```
foldCandidate(text, limits):
  lineBreaks = the LF characters of text
  characters = the other UTF-16 units of text
  true when lineBreaks + characters / 16 > maxLines      // as 16 * lineBreaks + characters > 16 * maxLines

  one pass over the UTF-16 units: weight += 16 for LF, else 1;
  true once weight > 16 * maxLines, so at most 16 * maxLines + 1 units are read
```

- `text` is `itemText` of the item, without the reason of a report, or the text of a version in item info.
- Callers: once per item, by the Kotlin row and by iOS `MergedItems.create` (6.2);
  and each version in item info (6.5).
- A non-candidate drawn over `maxLines` lines is drawn whole, without "Read more" and "Full screen" (D25).
- The boundaries: 384 and 385 characters, 24 and 25 line breaks; silent 128 and 129, 8 and 9.

- `line`:
  - Kotlin: the `lineHeight` of the style of `CIMarkdownText`, `body1` with `chatTextStyle`; 22 sp in item info;
  - iOS: `lineHeight + leading` of the body font, the distance of two lines of a text,
    as `emptyLinesHeight` counts it (`MsgContentView.swift:1269-1273`);
    in the terminal layout `terminalLineHeight` of it (`Shared/Views/Chat/ChatItem/TerminalItemView.swift:73-75`).
- The Read more line is a message text of one segment, `FormattedText("Read more", modal("message", ""))`.
  - It has the item's meta, so it ends with the reserve of the time,
    and a live message's typing dots follow "Read more" (D23).
  - Its tap calls `readMore`.
- `foldLimits(meta)`: over 24 lines to 16; silent over 8 to 4.
  Kotlin in `views/chat/item/TextItemView.kt`, iOS in `Shared/Views/Chat/ChatItem/MsgContentView.swift`.

Kotlin, `views/chat/item/TextItemView.kt`, beside `segmentDisplayText` (`:117-140`):
- `ReadMoreFold` is a `Layout` of two children:
  - the text, in a `Box` with the modifier node `FoldedTextNode`;
  - the Read more line, composed only when `readMore` is not null, and placed only when the text is folded;
    unplaced, it is out of accessibility, as Compose 1.8.2 skips unplaced nodes on Android
    (`SemanticsUtils.android.kt:180-188`) and on desktop (`AccessibilityController.kt:229, 256-259`).
- `FoldedTextNode` measures the text without a height limit:
  - it sets `longText`;
  - folded, it reports the height `shown` and the alignment line `FoldBottom` at `shown`;
  - it reports a height within the parent's limit, and then clips the text to it, as master's `Text` clips;
  - folded, it draws the shown part in an offscreen layer and fades its last line with `BlendMode.DstIn`;
    the layer and the band end at the reported height,
    as the draw scope of a layout node has the size of the content below it (Compose `NodeKind.includeSelfInTraversal`);
  - its intrinsic sizes are the text's.
- Its maximum intrinsic width includes the Read more line when the text is long:
  the bubble takes its width from it (`views/chat/item/FramedItemView.kt:301`),
  so "Read more" and the time fit on one line under a text of short lines.
- The layout reads `FoldBottom`. Folded:
  - it places the text in a layer that clips to `shown`, so the hidden part is neither drawn nor tapped;
  - it places the Read more line below it;
  - it declares alignment lines of its own, so those of the hidden part do not place the time:
    - `LastBaseline` is the Read more line's;
    - `LastLineLeft = width` and `LastLineRight = 0` form an empty extent, and `CardBottom = 0`;
    - a layout's own alignment lines replace those of its children (Compose `LayoutNodeAlignmentLines.recalculate`).
- So `TerminalMetaLayout` places the time on the last baseline, as after text
  (`views/chat/item/TerminalItemView.kt:286-300`).
  Without them, the time follows the hidden last baseline, and goes below a hidden code block.
- `LastLineLeft`, `LastLineRight` and `CardBottom` (`:232-235`) become internal for it.

iOS, `Shared/Views/Chat/ChatItem/MsgContentView.swift`, after `FullMessageView`:
- `ReadMoreFold` draws the text with a background `GeometryReader`, which sets the preference `LongText`.
- With `folds`, from iOS 16, `FoldLayout` (`Layout`) has three subviews:
  - the text, with `clipShape` and `contentShape` of `FoldShape`, which cut at `shown` when the text is long;
    the clip extends a line around a whole text, so ink beyond its frame stays;
  - a gradient from clear to `background`, over the last shown line;
  - the Read more line, hidden from accessibility while `LongText` is false,
    as `FoldLayout` gives it a zero size then (`accessibilityHidden`, by `onPreferenceChange`).
- `FoldLayout`:
  - `sizeThatFits` measures the text at the proposed width; long: `shown` and the Read more line;
  - `placeSubviews` places the gradient and the Read more line, or proposes `.zero` to them,
    as `TerminalMetaLayout` does for an absent meta (`TerminalItemView.swift:310-316`);
  - `explicitAlignment`: whole, the guides of the text; folded, its first baseline and the last baseline
    of the Read more line, and no other guide, so the hidden part's `MessageLastLine` is not read.
- The fold is decided in `sizeThatFits`, before anything is drawn, so no frame shows the whole text first.
- iOS 15 has no `Layout`, so the fold is decided by an estimate before layout (D24):
  - `foldsByEstimate`: `boundingRect` of `plainText` as one string in the body font, at `maxTextWidth`,
    is over `maxLines + 4` lines of `lineHeight + leading` of the body font, the line distance of `boundingRect`;
  - `maxTextWidth`: the bubble's `maxWidth − 24`; in the terminal layout the screen's width − 24,
    as its `maxWidth` is the media width, at most 500;
  - folded: a `VStack` of the text in `fixedSize`, `frame(maxHeight: shown)`, `clipped`, `contentShape(Rectangle())`,
    with the gradient over its last line, then the Read more line;
  - else the text is drawn whole; "Full screen" is in the menu of a text over `maxLines` drawn lines.
- The fade is painted in `background`: the bubble's colour, or in the terminal layout the wallpaper's
  background colour, which hidden secrets are painted with too (`containerBackground`).
  An alpha mask would need an offscreen layer on every message.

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
- The limits do not depend on the layout (D12); the line height does.

### 6.2. The fold in the item view

The text box of the item view draws the fold. The meta is unchanged (D22).

Kotlin, `views/chat/item/FramedItemView.kt`:
- `itemText(ci)` is the expression at `:521`, which `CIMarkdownText` uses in its place.
- `CIMarkdownText` (`:506-550`) makes master's `MarkdownText` call once, in a composable lambda `message`:
  inside its padding box, `ReadMoreFold(..., content = message)` when `longText` of `LocalItemContext` is set,
  which the row sets only for a fold candidate; else `message()`:
  - `foldLimits(ci.meta)`, and the `lineHeight` of its style, which it names `style`;
  - `readMore` and `longText` of `LocalItemContext`;
  - the Read more line: `MarkdownText` of `MR.strings.whats_new_read_more` as one `Format.Modal(Message)` segment,
    with the item's meta, `style`, `onLinkLongClick` and `onReadMore = readMore`.
- The nine calls of `CIMarkdownText` are unchanged, so captions fold too.
  - The five caption calls (`:243, 426, 437, 443, 474`) use the default `onLinkLongClick = {}`.
  - So a long press on "Read more" in a caption does what a long press on a link in a caption does now: nothing.

Kotlin, `views/chat/item/TextItemView.kt`:
- The `MODAL` tap (`:541-545`):
  `if (modal.modalName == Format.Modal.Message) onReadMore?.invoke() else openMarkdownModal(modal)`.
- The long press (`:502-511`) also calls `onLinkLongClick("")` on a `MODAL` annotation.
  - The tap on it is consumed (`:556-562`).
  - In a text, report, link or unknown message, it opens the message menu (`views/chat/item/ChatItemView.kt:129`).

Kotlin, `views/chat/ChatView.kt`:
- `:1828`: `extendedItems`, as in section 2. `NotifyChatListOnFinishingComposition` is unchanged.
- `:2489`: `remember(itemText(item), item.meta.silent) { foldCandidate(...) }`;
  for a fold candidate `ItemContext(selectionIndex = index, readMore = ..., longText = longText)`,
  else master's `ItemContext(selectionIndex = index)`, and no `readMore` or `longText` is remembered:
  - `readMore` is null when `item.id in extendedItems.value`;
  - `longText` is `remember(item.id) { mutableStateOf(false) }`, which the fold sets and the menu reads;
  - `scope` is a `rememberCoroutineScope()` of the list, and `readMore` is:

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
- `Shared/Views/Chat/ChatItemView.swift`: `ChatItemView` takes `isFoldCandidate` (false) and `readMore` (nil)
  and passes them to `FramedItemView`; no environment value is added.
- `Shared/Views/Chat/ChatView.swift`:
  - `@State var extendedItems: Set<Int64> = Set()` beside `revealedItems` (`:50`);
  - `MergedItems.create` (`Shared/Views/Chat/ChatItemsMerger.swift:27`) adds each candidate item to `foldCandidates`,
    when the items change;
  - `ChatItemWithMenu` (`:949-970`, declared at `:1736`) is passed,
    with `candidate = mergedItems.boxedValue.foldCandidates.contains(ci.id)`,
    `isFoldCandidate: candidate`
    and `readMore: candidate && !extendedItems.contains(ci.id) ? { readMore(ci.id) } : nil`;
  - `chatItemWithMenu` (`:2287`) passes both to `ChatItemView` and draws the item of a non-candidate as master;
    it puts the item of a candidate, with its `contextMenu`, in `ReadMoreRow`, which adds
    `.onPreferenceChange(LongText.self) { long = $0 }` and the full-screen sheet.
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
  - `FramedItemView` has the parameters `isFoldCandidate` and `readMore`, and no new environment read.
- `ciMsgContentView` (`:435-471`) makes its `MsgContentView` in a closure, `message`,
  and puts it in the generic `textFrame`, master's modifiers and media width, so no wrapper view is added:
  - not a candidate: `textFrame(ci, rtl, background, content: message)`, as master;
  - a candidate: `textFrame(ci, rtl, background) { ReadMoreFold(..., content: message, readMoreLine: {...}) }`:
  - `foldLimits(ci.meta)`, the line height of 6.1, and `folds: readMore != nil`;
  - `background`, the colour it passes as `containerBackground` (`:458`);
  - the Read more line: `MsgContentView` of `NSLocalizedString("Read more", comment: "profile description teaser")`
    as one `.modal(Format.modalMessage)` segment, with the item's meta and `openModal: { _ in readMore?() }`.
- Items drawn outside a chat row, such as previews, get no `readMore`, so they are drawn whole.
- `Shared/Views/Chat/ChatItem/MsgContentView.swift`:
  `msgTextView` (`:204-211`) passes `openModal` to `msgTextResultView`, which handles `.modal` taps
  (`:243-255, 342-343`).
- A tap on "Read more" in a failed message also shows its status alert, as a tap on a link in it does now.
  Both are simultaneous gestures (`MsgContentView.swift:272`, `FramedItemView.swift:160-168`).

### 6.3. "Full screen" in the message menu

The message menu has "Full screen" when the text of the row is taller than its fold limit, `long` of section 2 (D21).
- So the item is there on a folded message and on one extended in place: the fold measures both.
- The menu reads the state that the fold sets: Kotlin `ItemContext.longText`, iOS `ReadMoreRow.long`.
  A non-candidate has neither, and its menu is master's.
- The menu opens as now: a long press on phones, a right click on desktop.
- The item opens the full-screen view (6.4).
- The meta has no icon, and its reserve is unchanged (D22).

Kotlin, `views/chat/item/ChatItemView.kt`:
- A local `FullScreenItemAction()` in `ChatItemView`, beside `DeleteItemMenu` (`:384`):

  ```kotlin
  if (LocalItemContext.current.longText?.value == true) {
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
- `menu(ci, range, live:, fullScreen:)` (`:2466`) shows `fullScreenButton(fullScreen)` when `fullScreen` is set:
  - in the menu of a message, after Copy (`:2485`);
  - in the menu of a report, after "Archive report" (`:2469`).
- `fullScreenButton(show)`, beside `forwardButton` (`:2577`):
  `Label(NSLocalizedString("Full screen", comment: "chat item action"), systemImage: "doc.text")`.
  It calls `show`.
- `ReadMoreRow`, beside `updateItemsKeepingTop`, passes `fullScreen` to the menu while `long`;
  it sets `showFullMessage = true` and presents the view:

  ```swift
  .appSheet(isPresented: $showFullMessage) {
      FullMessageView(chat: chat, im: im, chatItem: chatItem, close: { showFullMessage = false })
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
  - `itemText`, and the item's formatted text without the link of a chat card (`stripLink`);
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
                        itemText(m.item), m.item.formattedText, m.item.markdownBlocks,
                        mentions = m.item.mentions, userMemberId, messageSigned = m.item.messageSigned,
                        toggleSecrets = true, sendCommandMsg as CIMarkdownText (FramedItemView.kt:535),
                        uriHandler = LocalUriHandler.current, linkMode = chatModel.simplexLinkMode.value,
                        prefix = itemPrefix(m.item), stripLink = the link of a chat card, else null,
                        blockLayout = true, cardColor = sent ? sentQuote : receivedQuote,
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
                 formattedText: item.formattedText, markdownBlocks: item.markdownBlocks,
                 textStyle: .body, mentions: item.mentions, userMemberId: chat.chatInfo.groupInfo?.membership.memberId,
                 messageSigned: item.messageSigned, prefix: the reason of a report as attrString, else nil,
                 stripLink: the link of a chat card, else nil,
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

Each version is folded with the limits of its item (`foldLimits(ci.meta)`), by its height as item info draws it.

Kotlin, `views/chat/ChatItemInfoView.kt`:
- `ChatItemInfoView` (`:49`): `val extendedVersions = remember { mutableStateOf(setOf<Long>()) }`.
- `ItemVersionView` (`:78-128`) makes master's `TextBubble` call once, in a composable lambda `bubble`:
  `ReadMoreFold(..., content = bubble)` when `remember(text, ci.meta.silent) { foldCandidate(text, limits) }`,
  else `bubble()`:
  - the line height 22 sp, of the default style of `MarkdownText` (`views/chat/item/TextItemView.kt:194`);
  - `readMore`, made in the candidate branch only, is null when the version is in `extendedVersions`,
    else it adds the version;
  - `longText` is null: item info has no "Full screen";
  - the Read more line: `MarkdownText` of one `Format.Modal(Message)` segment;
    its long press opens the version's menu.
- Share and Copy of a version (`:114-126`) are unchanged: they use the version's whole text.

iOS, `Shared/Views/Chat/ChatItemInfoView.swift`:
- `@State var extendedVersions: Set<Int64> = []` in `ChatItemInfoView` (`:14-24`).
  The versions are in a `LazyVStack` (`:259-263`), whose rows lose their own state when they are scrolled away.
- `itemVersionView` (`:277-306`) makes its `textBubble` in a closure, `bubble`, and passes a closure
  to the generic `versionFrame`, master's modifiers and menu: `versionFrame(…, content: bubble)` as master,
  or for `foldCandidate(its text, limits)` `versionFrame(…) { ReadMoreFold(..., content: bubble, readMoreLine: ...) }`:
  - `lineHeight + leading` of the body font, `background` the bubble's colour,
    `folds` when the version is not in `extendedVersions`;
  - the Read more line: `textBubble` of one `.modal(Format.modalMessage)` segment,
    with `openModal: { _ in extendedVersions.insert(itemVersion.chatItemVersionId) }`.
- `textBubble` and `TextBubble` (`:308-339`) pass `openModal` to `MarkdownView`.
  It passes it to both `msgTextResultView` calls (`MsgContentView.swift:862, 868`).
- Share and Copy of a version (`:286-297`) are unchanged, in `versionFrame`.

### 6.6. Drag selection on desktop

The selection is unchanged (D23). The text of a folded item is laid out whole,
so a drag selection over it copies its hidden part too, as `getSelectedCopiedText` copies any item
(`views/chat/TextSelection.kt:215-228`). "Read more" is a text of its own, outside the selection.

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
- `tests/fixtures/api/read-more.json`: `apiFixture` with `frMarkdown` of a code block of 30 lines,
  as the NameAlerts tests record markdown; the desktop test of the time after a hidden code block reads it.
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
- `tests/fixtures/api/read-more-info.json`: in the same test, `apiFixture` of `/_get item info #1 <id>`
  of a received message of 30 lines edited to another text of 30 lines.

Kotlin tests are in `common/src/desktopTest`; iOS tests are in `SimpleX Unit Tests` and `SimpleX Snapshots`.

R1, R2, R7, D23 on the core's items:
- Kotlin, `ReadMoreTest`:
  - `foldLimits` of the recorded items:
    - 24 and 16 for the normal and the high-priority message;
    - 8 and 4 for the silent ones;
  - `foldCandidate` at the boundaries of 6.1;
  - `ChatLayout` with a short message and a folded one has one Read more line, placed or not.
- Kotlin, `runComposeUiTest`: `FramedItemView` with `ItemContext(readMore = {}, longText)`, in both layouts:
  - of the recorded items, the 30-line messages show 16 lines, the 12-line silent one 4,
    and the 8-line silent one is drawn whole;
  - "Read more" is drawn only on the folded ones; the tests count and tap placed nodes,
    as an unfolded message has its Read more line composed and not placed;
  - the time is on the line of "Read more", also when a code block is hidden,
    and "Read more" is one line under a text of short lines;
  - the hidden lines draw no ink beside "Read more", and the last shown line has less ink than the line above it;
  - a tap on a hidden link opens nothing;
  - no ink in the link colour right of the time of a folded message (D22).
- iOS, `ReadMoreTests`:
  - `foldLimits` of the recorded items;
  - `foldCandidate` at the boundaries of 6.1;
  - `MergedItems.create` of a short and a 30-line message has only the long one in `foldCandidates`;
  - `ReadMoreFold` of 24 lines keeps their height, of 30 lines has the height of 16 lines and "Read more",
    in `UIHostingController.sizeThatFits`, so before any frame is drawn;
  - the preference `LongText` is true for 30 lines, folded or not, and false for 10;
  - `foldsByEstimate` at 300 points (D24): 26 lines are drawn whole, 30 lines fold,
    a paragraph of 3,000 characters folds, and at 3,000 points it is drawn whole.
- iOS snapshots:
  - the folded messages in both layouts: 30 lines, a sent line wrapped over more than 24 lines, and the silent one;
  - nothing right of the time.

R3:
- Kotlin:
  - a tap on "Read more" calls `readMore`;
  - `ChatPositionTest`: after `keepTopOfRow` and the growth of the row, its top is where it was:
    - for the newest row;
    - for a row above it;
    - after `placeTopOfRow`, for the oldest loaded row;
  - `ChatLayout` composed as `GroupChatLayoutPreview` does (`views/chat/ChatView.kt:4013-4075`) with the recorded items:
    - Read more: 30 lines shown, the top kept;
    - another chat in the `chat` state, and back;
    - the message is folded.
- iOS, `ChatPositionTests`: the cells draw the first `shownLines` lines of an item until its id is extended,
  as `ChatView` reads `extendedItems`.
  After the id is added and `updateItemsKeepingTop`, the cell's top is where it was:
  - for the newest cell when it is the first visible one;
  - for a first visible cell with an older index;
  - for a cell above the first visible one.
- iOS: a snapshot of the extended message.

R4:
- Kotlin:
  - the recorded live message is drawn whole at 10 lines and folded after its update to 30;
  - folded, its typing dots follow "Read more" (D23).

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
- Kotlin, `runComposeUiTest`, the view:
  - an update of the live message in `chatsCtx.chatItems` changes the open view's text;
  - its removal closes the view.
- iOS, `ReadMoreTests`:
  - `fullMessage`, the same four cases;
  - a sheet takes the chat layout of the view that presents it.
- iOS snapshots of `FullMessageView`:
  - a message with a hidden secret;
  - a report, with its reason before the text.

R8:
- Kotlin, `ChatItemInfoView` with `read-more-info.json` in `runComposeUiTest`:
  - each version shows 16 lines, with "Read more";
  - after a tap on "Read more" of one version, it is drawn whole and the other stays folded;
  - a long press on "Read more" opens the menu, and Copy of a folded version copies its whole text.
- iOS: a snapshot of item info with a folded and an extended version.

iOS taps and menus have no unit test.
- The routing of a touch between SwiftUI gestures needs a touch, which the unit-test target that CI runs cannot deliver
  (`scripts/ci/README.md:101`).
- `ReadMoreTests` checks that "Read more" is drawn as a tappable modal link named `message`.
- The menu shows "Full screen" by `ReadMoreRow.long`, which `ReadMoreTests` checks through the preference `LongText`.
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

1. The core test that records `read-more.json`, `group-read-more.json` and `read-more-info.json`.
2. The fold in the app, with its tests and snapshots:
   - `FoldLimits`, `foldLimits` and `ReadMoreFold` in both apps;
   - the fold in the item view and in item info;
   - Read more with the top of the row kept, and `extendedItems`.
3. The full-screen view, with its tests and snapshots:
   - "Full screen" in the message menu;
   - the full-screen view.
