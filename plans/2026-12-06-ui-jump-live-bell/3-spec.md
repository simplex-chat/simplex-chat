# The chat stays in place, LIVE beside the time, the bell for unread: specification

Part 3 of the plan. People: [1-people.md](1-people.md). Decisions: [2-decisions.md](2-decisions.md).

Paths: `I` is `apps/ios/`, `K` is `apps/multiplatform/common/src/commonMain/kotlin/chat/simplex/common/`. Line numbers are of master at `c82a25413`.

## 1. Types

iOS, new and changed signatures:

```swift
// I/SimpleXChat/ChatTypes.swift, enum CIStatus; highPriority is new
public func statusIcon(_ metaColor: Color, _ paleMetaColor: Color, _ primaryColor: Color = .accentColor, highPriority: Bool) -> (Image, Color)?
    // .rcvNew:  bell.fill when highPriority, circlebadge.fill otherwise, in primaryColor
    // .rcvRead: bell.fill in metaColor when highPriority, nil otherwise

// I/Shared/Views/Chat/ChatItem/TerminalItemView.swift; EnvironmentValues.terminalLayout: Bool replaced
var chatLayout: ChatLayout                                // EnvironmentValues; ChatLayoutKey.defaultValue = .classic

// I/Shared/Views/Chat/ChatItem/CIMetaView.swift; layout is new, after showTimesamp; LIVE is shown when layout == .terminal && meta.isLive
func ciMetaText(_ meta: CIMeta, ..., showTimesamp: Bool, layout: ChatLayout = .classic, ...) -> Text

// I/SimpleXChat/ChatTypes.swift, struct ChatItem; properties of master made functions of the layout
public func hasHeaderAboveQuote(layout: ChatLayout) -> Bool  // report, deleted, or live when layout != .terminal
public func hasQuoteOrHeader(layout: ChatLayout) -> Bool
public func textAtItemTop(layout: ChatLayout) -> Bool
public func isOneLine(layout: ChatLayout) -> Bool

// I/Shared/Views/Chat/EndlessScrollView.swift, class EndlessScrollView; new
func anchorOnTopVisibleItem(_ items: [ScrollItem])

// I/Shared/Views/Chat/ChatView.swift, file scope; new; called by ChatView and ChatPositionTests
func updateItemsKeepingPosition(_ scrollView: EndlessScrollView<MergedItem>, _ items: [MergedItem], itemAdded: Bool)
```

Kotlin, new and changed signatures:

```kotlin
// K/model/ChatModel.kt, class CIStatus; highPriority is new, passed by CIMeta.statusIcon
fun statusIcon(primaryColor: Color, metaColor: Color = ..., paleMetaColor: Color = ..., highPriority: Boolean): Pair<ImageResource, Color>?
    // RcvNew:  ic_notifications_filled when highPriority, ic_circle_filled otherwise, in primaryColor
    // RcvRead: ic_notifications_filled in metaColor when highPriority, null otherwise

// K/views/chat/item/TerminalItemView.kt; LocalTerminalLayout (Boolean) replaced
val LocalChatLayout = staticCompositionLocalOf<ChatLayoutMode> { ChatLayoutMode.Classic }

// K/views/chat/item/CIMetaView.kt; layout is new, after showTimestamp; LIVE is shown when layout == ChatLayoutMode.Terminal && meta.isLive
private fun CIMetaText(..., showTimestamp: Boolean, layout: ChatLayoutMode, ...)
fun reserveSpaceForMeta(..., showTimestamp: Boolean, layout: ChatLayoutMode = ChatLayoutMode.Classic, signedFileVerified: Boolean? = null): String
fun metaReserveCopy(..., showTimestamp: Boolean, layout: ChatLayoutMode = ChatLayoutMode.Classic, density: Density, ...): AnnotatedString

// K/views/chat/item/ChatItemView.kt; the property of master made a function of the layout
fun ChatItem.hasQuoteOrHeader(layout: ChatLayoutMode): Boolean  // quote, forwarded, deleted, report, or live when layout != Terminal

// K/views/chat/item/TerminalItemView.kt; properties of master made functions of the layout
fun ChatItem.isOneLine(layout: ChatLayoutMode): Boolean
private fun ChatItem.textAtItemTop(layout: ChatLayoutMode): Boolean

// K/views/chat/ChatView.kt; internal for ChatPositionTest
@Composable internal fun KeepChatPosition(listState: State<LazyListState>, mergedItems: State<MergedItems>, topPaddingToContentPx: State<Int>, selectionManager: SelectionManager?)
internal fun keyForItem(item: ChatItem): ChatViewItemKey                          // was private

// K/views/chat/ChatView.kt; new
private fun LazyListState.keepTopRowInPlace(topPaddingToContentPx: Int, previous: MergedItems, current: MergedItems)
private fun addedNewest(previous: MergedItems, current: MergedItems): ChatItem?
```

`SmallScrollOnNewMessage` (K/views/chat/ChatView.kt:2564-2600) is replaced by `KeepChatPosition`.

## 2. State machines

The position of the chat at a change of its items (D1, D4, D5). The state before the change is read from the last layout: on iOS before `updateItems`; on Kotlin in the `SideEffect` of the composition in which the new `MergedItems` are read, before the measure in which they are applied.

```
scrolling        a scroll in progress
                   iOS     listState.isScrolling || listState.isAnimatedScrolling
                   Kotlin  listState.isScrollInProgress
at bottom        D4, D6: before the change, the newest row is the lowest row on the screen; after one new row, this is
                 "the newest or the second newest message is the lowest one visible"
                   iOS     listState.firstVisibleItemIndex == 0; the scroll view is 100 pt taller than the list at the
                           bottom, under the compose bar (ChatView.swift:1018), and the rows within its bounds are laid
                           out (EndlessScrollView.swift:705-710)
                   Kotlin  listState.firstVisibleItemIndex == 0
selecting        desktop: selectionManager.selectionState == SelectionState.Selecting, the drag of a selection (D4, D9);
                 after the drag, Selected (TextSelection.kt:115-119) is not selecting
selection record desktop: the item id of the newest row before the first change applied at bottom while selecting;
                 cleared when the selection stops (D8)
newest added     a new or moved item is the newest row, after any count of new rows
                   iOS     itemAdded, set for new and moved items and for the live dummy
                           (ChatModel.swift:880-882, :1046-1048)
                   Kotlin  the newest item differs from the previous newest item, and the previous newest item is
                           still in the list (not a deletion); when the previous MergedItems has a split at row 0,
                           only one new row whose item is sent (a page loaded below a split, ChatPagination.After or
                           Last, as lastItemsLoaded, ChatView.kt:2559-2562, and a received row are not added)
sent             the newest row is another row than before, and its item is sent (chatDir.sent); the newest row is
                 unchanged when a received item is inserted under the live dummy (iOS ChatModel.swift:880,
                 Kotlin ChatModel.kt:666-671)
```

```
change of the items (new, updated, moved as new, removed, loaded):
  scrolling                              -> the items are applied as on master
  at bottom and not selecting            -> the items are applied as on master: the lower edge of the lowest row is
                                            kept
  at bottom and selecting                -> the selection record is set, unless it is set; keep the top in place
  otherwise                              -> keep the top in place
then, when newest added:
  at bottom and (sent or not selecting)  -> scroll to the newest row (D4), with the scrolls of master: iOS
                                            scrollToBottomAnimated(), Android animateScrollToItem(0), desktop
                                            scrollToItem(0)
  not at bottom and sent                 -> as on master (D5): iOS scroll(by: 34); Kotlin 39 dp, animateScrollBy on
                                            Android, scrollBy on desktop
  otherwise                              -> no scroll

the selection stops (desktop: selectionState changes from Selecting to Selected or Idle), with a selection record:
  the recorded row or a newer row is the lowest visible row  -> scrollToItem(0), as at bottom (D4)
    (listState.firstVisibleItemIndex <= mergedItems.value.indexInParentItems[recorded item id])
  otherwise (the list was scrolled up during the selection)  -> no scroll
then the selection record is cleared
```

D4 applied with D6 to D9: at bottom is master's rule only, also for a newest row taller than the list (D6); at the bottom, the chat is scrolled to the newest row whenever newest added holds, any count of new rows and rows moved as new included (D7); when the selection stops, the chat is scrolled to the newest row only with a selection record whose row or a newer row is the lowest visible row (D8); selecting is the drag only, and after it the chat moves with the text still selected (D9). On master, the Android and desktop apps scroll to one new row, scroll 39 dp after two and do not scroll after more or after a moved row (ChatView.kt:2572-2588); the iOS app scrolls 34 pt after three or more new rows in one update when the second newest of them is not laid out within the 100 pt under the list (ChatView.swift:994-997, EndlessScrollView.swift:429-454).

```
keep the top in place:
  T  = the top-most row whose lower edge is below the top of the list
         iOS     the last of listState.visibleItems with view.frame.maxY > contentOffset.y + insetTop
         Kotlin  the last of layoutInfo.visibleItemsInfo with info.offset < viewportEndOffset - topPaddingToContentPx
                 (as ChatView.kt:3174-3179)
  y0 = the upper edge of T: iOS view.frame.minY; Kotlin info.offset + info.size
  C  = the first row from T downward that is in place: it is in the new rows, and the row that was newer than it
       (old index - 1) is absent from the new rows or still newer than it; a row moved as new is not in place
  without C -> nothing
  y  = the upper edge of C: y0 when C is T; when T is moved as new or deleted, y0 limited to the top of the bounds
         iOS     max(y0, contentOffset.y); a first laid-out row wholly above the bounds is replaced by an older row
                 (EndlessScrollView.swift:358-387, :705-710)
         Kotlin  min(y0, layoutInfo.viewportEndOffset)
  C is T, and T shrinks so that its lower edge is above the bounds:
         iOS     in adaptItems, without a scroll since the last layout, the lower edge of T is placed at
                 contentOffset.y, and the rows newer than T are laid out down from it, so the next row takes the
                 top of the bounds
         Kotlin  T keeps y0, and the rows below it move up by its shrink
  iOS     origin.y of C's view is set to y, and listState.firstVisibleItemId, firstVisibleItemIndex (its new index)
          and firstVisibleItemOffset to C; in updateItems, the rows older than C are laid out up from its upper edge
          and the rows newer than C down from its lower edge (EndlessScrollView.swift:341-455)
  Kotlin  requestScrollToItem(new index of C + 1, -y): the lower edge of the row older than C is placed at y, and
          so the upper edge of C, as a row is placed by its older neighbour at ChatView.kt:1885 and :3244; when C is
          the oldest row, requestScrollToItem(new index of C, -info(C).offset), with its lower edge kept
```

When a message on the screen is deleted or moved down, its upper edge, limited to the top of the bounds, is given to the next row in place, and the gap is closed by the rows below it (D1). When the top message shrinks above the bounds, the next row takes the top of the bounds on iOS, and the rows below it move up by the whole shrink on Android and desktop.

## 3. Flows

```mermaid
sequenceDiagram
  participant C as Core
  participant M as ChatModel
  participant S as SelectionManager (desktop)
  participant V as ChatView
  participant L as EndlessScrollView or LazyColumn
  C->>M: newChatItems, chatItemUpdated (live text, moved as new)
  M->>V: items changed
  V->>L: read scrolling, at bottom (last layout)
  V->>S: read selecting
  alt scrolling, or at bottom and not selecting
    V->>L: updateItems / measure, as on master
  else
    V->>V: at bottom and selecting: set the selection record
    V->>L: anchor on the top row in place
    V->>L: updateItems / measure: rows above and below it laid out from it
  end
  opt newest added
    V->>L: at bottom (sent or not selecting): scroll to the newest row
    V->>L: not at bottom and sent: scroll by 34 pt or 39 dp
  end
  S-->>V: selectionState leaves Selecting
  opt a selection record, and the recorded row or a newer row is the lowest visible
    V->>L: scrollToItem(0)
  end
  V->>V: clear the selection record
```

## 4. Changes by module

### iOS

| File | Function | Change |
|---|---|---|
| `I/Shared/Views/Chat/EndlessScrollView.swift` | `anchorOnTopVisibleItem(_:)` | new, section 2, "keep the top in place", with the upper edge of C limited to `contentOffset.y` when C is not T; the old rows and indices are `listState.items` and `VisibleItem.index`, the new index is the position of the id in `items` |
| | `adaptItems` (:303-484) | in the fill below the first laid-out row (:429-455), a retained cell whose hash or width changed is updated with `updateCell` before it is placed, as in the loop above (:347-349); a retained first row whose lower edge is at or above `contentOffsetY` after its update, with `offsetsDiff == 0` and neither `isScrolling` nor `isAnimatedScrolling`, is placed with its lower edge at `contentOffsetY` and kept as the first row, in place of the older row that replaces it (:361-387), so that the rows newer than it are laid out down from the top of the bounds (section 2) |
| `I/Shared/Views/Chat/ChatView.swift` | `updateItemsKeepingPosition(_:_:itemAdded:)` | new, file scope, section 2: `atBottom = listState.firstVisibleItemIndex == 0` and `sent = items.first?.id != listState.items.first?.id && items.first?.newest().item.chatDir.sent == true`, both before `updateItems`; `anchorOnTopVisibleItem(items)` unless `atBottom` or a scroll is in progress; `updateItems(items)`; when `itemAdded`: `scrollToBottomAnimated()` when `atBottom`, `scroll(by: 34)` when `sent` and not `atBottom`. The reading of `firstVisibleItemIndex < 2` after the update (:994) and the `scroll(by: 34)` of every added item (:997) are replaced by these |
| | `chatItemsList`, `.onChange(of: im.reversedChatItems)` (:989-1000) | after `MergedItems.create`, `updateItemsKeepingPosition(scrollView, mergedItems.boxedValue.items, itemAdded: im.itemAdded)`; `im.itemAdded` is reset when it is set, as today. `.onChange(of: revealedItems)` (:1001-1004) is unchanged: a grouped row revealed or collapsed keeps the lowest row on the screen, and the rows above it move, as on master; on Android and desktop it is a change of the `MergedItems`, and the top row is kept when not at bottom (D1) |
| `I/SimpleXChat/ChatTypes.swift` | `CIStatus.statusIcon` (:4706-4723) | parameter `highPriority`; `.rcvNew` (:4719) and `.rcvRead` (:4720) as section 1 |
| | `ChatItem.hasHeaderAboveQuote`, `hasQuoteOrHeader`, `textAtItemTop`, `isOneLine` (:4296-4319) | functions of the layout, section 1: `meta.isLive` is a header only when `layout != .terminal`. The flat-row callers pass `.terminal`: TerminalItemView.swift:132, :139-140, :151, :159, and the row hash, ChatItemsMerger.swift:296 (`nextItem?.isOneLine(layout: .terminal)`); FramedItemView.swift:404 passes `chatLayout` |
| `I/Shared/Views/Chat/ChatItem/FramedItemView.swift` | `body` (:75-77) | the LIVE line only when `chatLayout != .terminal` |
| `I/Shared/Views/Chat/ChatItem/CIMetaView.swift` | `CIMetaView.body` (:30-70) | `layout: chatLayout` in both `ciMetaText` calls |
| | `ciMetaText` (:106-186) | the bell before the icons (:135-137) removed; `highPriority: meta.highPriority` passed to `statusIcon` in the status slot (:155); with `layout == .terminal && meta.isLive`, `Text("LIVE")` in the colour of the time (`resolved`) before the time, with the separator between them; without the time, `Text("LIVE")` alone; the font of both is `.caption` (:185) |
| `I/Shared/Views/Chat/ChatItem/MsgContentView.swift` | `reserveSpaceForMeta` (:225-231) | flat branch (:228): `layout: chatLayout` |
| `I/Shared/Views/Chat/ChatItem/CIFileView.swift` | `metaReserve` (:34) | `layout: chatLayout` |
| `I/Shared/Views/**` | the 21 readers and 8 writers of `terminalLayout` | `chatLayout`; each view compares `chatLayout == .terminal` where it uses it; `ChatView.terminal` is `ChatView.chatLayout`; master functions with their own `terminal: Bool` (`BlocksLayout`) are passed the comparison |
| `I/SimpleX Snapshots/SnapshotTests.swift` | `SnapshotFixtures.msg` (:1644), `priority(terminal:)` (:1745-1750) | an optional status for `msg`; the items of `priority`: a received unread important item, a received read important item, a received unread item, a sent important item, and a received unread important item followed by an item of the same sender in the same minute |
| | `SnapshotFixtures.live()`, `TerminalLive_Previews` | new, flat rows: a live item with the time, a live item followed by an item of the same sender in the same minute, the ended item; registered with `allSizes: true` |
| `I/SimpleX.xcodeproj/project.pbxproj` | target SimpleX Unit Tests | `ChatPositionTests.swift`: a PBXBuildFile, a PBXFileReference, the target's group and its Sources phase |

`MetaColorMode.statusSpacer` (CIMetaView.swift:93-103) is unchanged: the gray bell of a read important item is drawn in the status slot, so the spacer is drawn only for the items that have it today, and the width of the meta of an important item is the same before and after it is read.

### Kotlin

| File | Function | Change |
|---|---|---|
| `K/views/chat/ChatView.kt` | `SmallScrollOnNewMessage` (:2564-2600) | replaced by `KeepChatPosition`: `mergedItems.value` is read in composition, the previous `MergedItems` and the selection record are kept in a remembered holder that is not a state, `selectionManager.selectionState` is read in composition, so that its change composes `KeepChatPosition` again; section 2, the stop of a selection included, is applied in a `SideEffect`, and the scroll is launched once in a `rememberCoroutineScope`, with the catch of `IllegalArgumentException` of :2596-2597 |
| | `addedNewest` | new, section 2, "newest added": the newest item, or null |
| | `LazyListState.keepTopRowInPlace` | new, section 2, "keep the top in place", with the upper edge of C limited to `layoutInfo.viewportEndOffset` when C is not T: rows are matched by the item id of `ChatViewItemKey` (:3715) in `current.indexInParentItems`; the old newer row is `previous.items[row.index - 1]` |
| | `ChatItemsList` (:1929) | `KeepChatPosition(listState, mergedItems, topPaddingToContentPx, LocalSelectionManager.current)` in place of `SmallScrollOnNewMessage(listState, reversedChatItems)` |
| | `keyForItem` (:3720) | internal |
| `K/model/ChatModel.kt` | `CIStatus.statusIcon` (:4356-4380), `CIMeta.statusIcon` (:4213-4218) | parameter `highPriority`; `RcvNew` (:4377) and `RcvRead` (:4378) as section 1; `highPriority` passed by `CIMeta.statusIcon` |
| `K/views/chat/item/CIMetaView.kt` | `CIMetaView` (:31-79) | `layout = LocalChatLayout.current` passed to `CIMetaText` |
| | `CIMetaText` (:81-146) | the bell before the icons (:98-100) removed; `afterBell` (:116-117) removed, with the 4dp spacer before the status drawn as before #8314; the bell is the status icon of `meta.statusIcon` (:118), drawn by `StatusIconText` as the circle; with `terminal && meta.isLive`, a 4dp spacer and `stringResource(MR.strings.live)` in the colour, size and `timeStyle` of the time (:142-145), before the time; without the time, the LIVE text alone |
| | `reserveSpaceForMeta` (:148-232) | `bellSpace` and the bell (:190-192) removed; with `terminal && meta.isLive`, `appendSpace()`, `text(LIVE)` and `space = whiteSpace` before the time |
| | `metaReserveCopy` (:234-282) | `layout = LocalChatLayout.current` passed by the composable; `bellStyle` (:271) and `bellSpace` (:278) removed |
| `K/views/chat/item/CIFileView.kt` | `metaReserve` (:226-230) | `layout` passed |
| `K/views/chat/item/FramedItemView.kt` | `Header` (:320-322) | the LIVE line only when `!terminal` |
| `K/views/chat/item/TerminalItemView.kt` | `terminalRowGap` (:138-139), `terminalTextTop` (:141-145), `terminalCardTop` (:147-148) | `isOneLine(ChatLayoutMode.Terminal)` and `hasQuoteOrHeader(ChatLayoutMode.Terminal)` |
| | `isOneLine`, `textAtItemTop` (:163-167) | section 1: `layout` passed to `hasQuoteOrHeader` |
| `K/views/**` | the 69 readers and providers of `LocalTerminalLayout` | `LocalChatLayout`; each view compares `layout == ChatLayoutMode.Terminal` where it uses it; `ChatView` provides `chatInfo.activeChatLayout(user)`; the theme screens provide `profileChatLayout(...)` (`profileLayoutIsTerminal` removed); `editColor` and `PreviewInEitherLayout` take the layout; master functions with their own `terminal: Boolean` (`getItemSeparation`, `rowItemSeparation`) are passed the comparison |
| | `terminalQuoteTop` (:150-151) | `item.meta.isLive` removed |
| `K/views/chat/item/ChatItemView.kt` | `hasQuoteOrHeader` (:836-837) | section 1; the choice of `FramedItemView` (:580) is unchanged: `!hasQuoteOrHeader(layout) && !meta.isLive` |
| | `PreviewChatItemView` (:1513-1560) | parameter `showTimestamp`, default true |
| | `PreviewChatItemViewHighPriority` (:1600-1614) | the items of the iOS `priority` fixture |
| | `PreviewChatItemViewLive` | new: the items of the iOS `live` fixture in the classic and the terminal layout, as `PreviewChatItemViewHighPriority`; registered in `previewScenes` of SnapshotTest.kt with `chatItemFontScales` |

The bell on Kotlin is drawn at the size of the circle (12dp), in place of the 15dp of #8314.

### Core tests and docs

| File | Change |
|---|---|
| `tests/ChatTests/Groups.hs` | new `testGroupLiveRecording`, `it "live message recorded for the apps"`: the events of bob, with `markRead = False`, are recorded in `eventsFixture "updates/group-live"` while alice, the owner, sends `/_send #1 live=on json [...]` "Seawater", updates it twice with `live=on` and longer text, sends "Found 3 warnings", and ends the live message with `"priority": 1`; then the response of bob to `/_send #1 text Ship it` is recorded by `apiFixture "updates/group-live-sent" bob` |
| `tests/fixtures/api/updates/group-live.json`, `group-live-sent.json` | written by the test in CI; committed from the run's patch (`generated-files-<job>`) |
| `scripts/ci/README.md` (:55) | `/live message recorded for the apps/` added to the patterns of tests/fixtures/api/updates |
| `I/spec/client/chat-view.md` | "Scroll Behavior" (:79-82): section 2; `terminalItemStartsWithCard` (:395) and the quote (:426): without the live line; the status line (:508): the bell in the status slot, blue while unread, gray once read |
| `apps/multiplatform/spec/client/chat-view.md` | the message list (:116-124): section 2; the headers (:186): the live line in bubbles only; `CIMarkdownText` (:189) and `isOneLine` (:196) without the live header; the time and status (:210): LIVE before the time in flat rows, the bell as the status of a received important item; `terminalQuoteTop` (:441) and `hasQuoteOrHeader` (:445) |

## 5. Tests

| Rule | Test | Platform |
|---|---|---|
| R1 | `ChatPositionTest` (new, desktopTest): an `ImageComposeScene` (as `renderScene`, LayoutRecorder.kt) with a reversed `LazyColumn` 200 px high of `MergedItems` from `ChatModel.chatsContext`, keyed by `keyForItem`, with a top content padding, rows of `Text(item.text)` at a fixed width, and `KeepChatPosition`; the events of `updates/group-live`, `updates/group-as-new` and `priority/high` passed to `ChatController.processReceivedMsg` between renders, and rows removed with `removeChatItem` (ChatModel.kt:802). Scrolled up, the y of the top row on the screen (`Modifier.record`) is unchanged after each event: a new row below; the lowest row, partly below the screen, growing; a row below moved as new; the lowest visible row moved as new; a row on the screen growing (only the rows below it move); the top row growing (its upper edge kept); one live row taller than the list growing; a row within the top content padding growing. The lowest row and the row taller than the list are not the newest: a newer row lies wholly below the bounds. The top row moved as new, and the top row removed: its upper edge is given to the next row. The top row, its upper edge above the bounds by more than the height of the next row, moved as new: the upper edge of the next row is at the top of the bounds. The same tall top row, with 30 newer rows, updated to one line with `updateChatItem` (ChatModel.kt:790): its upper edge is kept, and the rows below it are moved up by its shrink. An update while `animateScrollToItem` to a quoted row runs: the scroll ends with that row at the top of the list | Kotlin |
| R1 | `ChatPositionTests` (new, SimpleX Unit Tests): an `EndlessScrollView<MergedItem>` of 390×300 pt in a window, with `insetTop` and `insetBottom` of 100 as in the app, cells of `Text(item.text)`, an `ItemsModel` fed by `processReceivedMsg` with the same recordings and by `removeChatItem` (ChatModel.swift:913), and `updateItemsKeepingPosition`, called as in ChatView: the same cases, by the y of the top row minus `contentOffset.y`, the newer row more than `insetBottom` under the list, the row within `insetTop` in place of the top content padding, and the tall top row taller than `insetTop` and the next row together; the tall top row updated to one line with `updateChatItem` (ChatModel.swift:895), its new lower edge above the bounds: the upper edge of the next row is at the top of the bounds; an update while `scrollToItemAnimated` to a quoted row runs | iOS |
| R2 | the same tests at the bottom: after a new row, a moved row, three new rows in one frame (iOS: in one 0.2 s period) and each live update, the lower edge of the newest row is at the lower edge of the list once the scroll ends; iOS: a live update before the animated scroll to the bottom ends (`setContentOffset` animated, EndlessScrollView.swift:590); Kotlin: the list is not scrolled after a page of items is loaded below a split (`ChatPagination.After`); desktop, with a `SelectionManager` whose `mergedItemsState` is set, as required by `startSelection` (TextSelection.kt:90-91): `startSelection`, a live update and a new row: the top row is in its place, as R1; then `endSelection`: the list is scrolled to the newest row, and after one more live update only, the lower edge of the newest row is at the lower edge of the list; the same with `clearSelection` in place of `endSelection`; after `endSelection`, a new row is followed; `startSelection`, a live update, the list scrolled up with `scrollBy`, as by the auto-scroll (TextSelection.kt:209), a new row and `endSelection`: the top row is in its place; `startSelection` and `endSelection` without a change, the newest row partly below the list: the list is not scrolled | both |
| R10 | the same tests: the item of `updates/group-live-sent` added with `addChatItem`, as a sent item is added in the compose view: scrolled up, the list is scrolled by 34 pt (iOS) or 39 dp (Kotlin); at the bottom, also while text is being selected (`startSelection`), to the newest row; Kotlin: at the bottom with a split at row 0, to the newest row; iOS: the list is not scrolled after a received item is inserted under the live dummy while scrolled up | both |
| R4, R8 | `PreviewChatItemViewLive` (Kotlin) and `TerminalLive_Previews` (iOS) recorded with `scripts/ci/snapshots-remote.py desktop record` and `ios record`. Live items in bubbles: the classic rows of `PreviewChatItemViewLive`, and on iOS `ChatItemView_Previews` (ChatItemView.swift:316-319, SnapshotTests.swift:704), whose references stay unchanged. `TerminalMetaCopyTest`: the copy of a live meta ends with LIVE, a no-break space and the time; without the time, it ends with LIVE. `TerminalItemViewTest`: `terminalTextTop`, `terminalCardTop`, `terminalQuoteTop` and `isOneLine` of a live item equal those of the same item not live; the assertions of the live line change: `headingBelowHeaderTakesHeadingGap` (:246-257) without the live item, `cardStartingTextBelowHeaderTakesParagraphGap` (:297) and `cardBelowQuoteOrHeaderTakesParagraphGap` (:322) with 0 for the live item. iOS `testTerminalSpacing` (SnapshotTests.swift:175-191): `terminalTextTopGap`, `terminalCardTopGap`, `terminalItemStartsWithCard` and `isOneLine` of a live item equal those of the same item not live | both |
| R5 | `MessagePriorityTest` (Kotlin) and `MessagePriorityTests` (iOS) on `priority/high`: the status icon of "done" is the bell in the primary colour, and of "hello" the circle; after `markChatItemsRead` (ChatModel.kt:965, ChatModel.swift:1108), the bell of "done" is in the meta colour, and "hello" has no status icon; a sent important meta (`CIMeta.getSample`, priority 1, `SndSent`) has the check mark. `PreviewChatItemViewHighPriority`, `ClassicPriority_Previews` and `TerminalPriority_Previews` recorded again. `TerminalMetaCopyTest.iconSpacesKeepWidthAcrossFontScales` (:79-97) with `sentEdited` again, as before #8314 (its `sentEditedHighPriority`, :40, was added for the bell space) | both |
| R6 | `statusWithoutTimeOnlyForPartialDeliveryAndErrors` (TerminalItemViewTest.kt:332-353) and `testTerminalStatusWithoutTime` (SnapshotTests.swift:194-208) unchanged; the last item of the `priority` previews in flat rows: no mark | both |

The R1, R2 and R10 tests are committed first against the code of master: on Kotlin with `SmallScrollOnNewMessage` and `keyForItem` internal, on iOS with the body of master's `onChange` (ChatView.swift:989-1000) moved unchanged into `updateItemsKeepingPosition`, which is called by ChatView. On that commit, these cases fail:

- iOS, rows 1, 4 and 5 of the table in part 1: a new row, also a received row under the live dummy; a row on the screen growing; the top row growing; a row below moved as new; the lowest visible row moved as new; the top row moved as new, the tall one included, and removed. The lowest row and the row taller than the list grow downward on master (EndlessScrollView.swift:347-353) and pass.
- Kotlin, rows 1, 4, the lowest row included, and 5: a new row; each growing row except the one within the top content padding; the lowest visible row moved as new; the top row moved as new, the tall one included, and removed. A row below moved as new passes: the count of rows is unchanged (ChatView.kt:2572-2574), and the lowest visible row is kept by its key (:2438). With D4 applied, the R2 cases of a moved row and of three new rows fail (ChatView.kt:2572-2574, :2580).
- Desktop: the R2 cases with a change while text is being selected, after which the list is scrolled on master.

Row 3, the newest row growing at the bottom, is checked by the R2 live updates, which pass on master. In the commit of the position rule, the Kotlin tests are switched to `KeepChatPosition` and the body of `updateItemsKeepingPosition` is changed.

## 6. Order of work

One pull request, `ui: keep chat position on new messages, LIVE beside time, unread bell`: `ciMetaText` and `CIMetaText` with their reserve copies are changed for both LIVE and the bell, the LIVE line in flat rows is one of the height changes after which the chat moves, and one review, one recording of the snapshots and one run of each app workflow are enough for all three.

```mermaid
flowchart LR
  P["1 plan<br>(the lead commits)"] --> T["2 recording test, fixtures from CI,<br>position tests failing on master's code"]
  T --> S["3 position rule:<br>iOS and Kotlin"]
  S --> M["4 LIVE beside the time, the bell<br>in the status slot, tests, previews"]
  M --> R["5 snapshots recorded by CI,<br>specs, CI guide"]
  R --> W["6 ios-sim, desktop-linux,<br>android-emu with the app uploaded"]
```

1. The plan folder, committed by the lead; part 1 approved by the owner.
2. `testGroupLiveRecording` and its fixtures from the CI patch; on iOS, `updateItemsKeepingPosition` with the body of master's `onChange`; `ChatPositionTest` and `ChatPositionTests`, failing as section 5 states.
3. The position rule on both platforms; the tests of step 2 pass. `ci-tests`: `/live message recorded for the apps/`.
4. LIVE left of the time or alone without it, and the bell in the status slot, with their unit tests and previews.
5. The snapshot references recorded by `scripts/ci/snapshots-remote.py ios record` and `desktop record`; the specs and the CI guide.
6. One run each of ios-sim, desktop-linux and android-emu on the head commit, with the app uploaded for the owner.
