# Updates of messages not loaded

## Problem

While messages arrive in an open chat, the list does not follow them,
and older sent messages appear at the bottom out of order.

Run 48255437013 (android-perf, master with KeepChatPosition markers, a burst of 100 received messages):

| Device | Rows drawn after arrival | Lag p50 | Lag max |
|---|---|---|---|
| normal | 14–33 of 100 | 39–108 ms | 7–31 s |
| slowed | 12–13 of 100 | 56–65 s | 75–112 s |

A row is drawn after arrival when a `burstmeasure drawn <id>` marker follows its `burstmeasure arrived <id>` marker
(ep/keep-position-markers); the lag is the time between them.

Older messages deleted by other members and older files in transfer are appended at the bottom in the same way.

## Cause

- The members send delivery receipts for the user's older messages during the burst.
- The core reports them as `chatItemsStatusesUpdated`;
  its items are sent items only (`SMDSnd`, Subscriber.hs:710, 1215, 4218, 4225, 4233).
- Kotlin: the event calls `upsertChatItem` (SimpleXAPI.kt:3171-3183).
  An item that is not loaded is appended as the newest row (`addToChatItems`, ChatModel.kt:716-720).
- KeepChatPosition takes an appended sent item for the user's new message.
  Away from the bottom it scrolls by 39 dp, which cancels the scroll that follows received messages.
- Per burst: 63–74 such scrolls on the normal device, 79–94 on the slowed device.
- iOS: the same path, SimpleXAPI.swift:2796-2802.
  `_upsertChatItem` inserts the item at the bottom (ChatModel.swift:875-885).
  With the chat open and the item not loaded, the chat list preview is also set to that item (ChatModel.swift:801).
- `upsertChatItem` also handles the `chatItemsDeleted` event and the file events, with the same append.

## Fix

`upsertChatItem` adds an item that is not loaded only when the item belongs at the end:
- the item is new to the open chat: it is after the chat's preview item, or the chat has no preview; main scope only;
- or the newest page is loaded and the item is after the newest loaded item;
  the newest page is loaded when the newest loaded item has no split after it (`chatState.splits`).

An item new to the chat is added at the end also while an older page is open, as `addChatItem` adds a new message.

"After" is the order of the chat's pages (Store/Messages.hs:1608-1623):

| Chat | Order |
|---|---|
| group | `item_ts`, then `chat_item_id` |
| direct, notes | `created_at`, then `chat_item_id` |

The live message placeholder is not compared.

```mermaid
flowchart LR
  U["upsertChatItem"] --> L{"item loaded"}
  L -->|yes| R["item replaced, an older status kept as before"]
  L -->|no| C{"new to the chat"}
  C -->|yes| A["item added at the end"]
  C -->|no| E{"newest page loaded and item after the newest loaded item"}
  E -->|yes| A
  E -->|no| S{"sent item after the oldest loaded item"}
  S -->|yes| K["its status kept for the send response"]
  S -->|no| N["nothing added"]
  K --> N
  R2["addChatItem, send response"] --> K2{"status kept for the item"}
  K2 -->|yes| A2["item added with the kept status, unless older (shouldKeepOldSndCIStatus)"]
  K2 -->|no| A3["item added as before"]
```

Kotlin:

```kotlin
// ChatItem
fun isAfter(other: ChatItem, chatType: ChatType): Boolean {
  val (ts, otherTs) = if (chatType == ChatType.Group) meta.itemTs to other.meta.itemTs else meta.createdAt to other.meta.createdAt
  return ts > otherTs || ts == otherTs && id > other.id
}

// ChatModel.ChatsContext.upsertChatItem, before the chat list update
val newToChat = cInfo.groupChatScope() == null && getChat(cInfo.id)?.chatItems?.lastOrNull().let { it == null || cItem.isAfter(it, cInfo.chatType) }
// ChatModel.ChatsContext.upsertChatItem, the current scope
if (chatItemBelongsToScope(cInfo, cItem) && !replaceLoadedChatItem(cItem)) {
  if (newToChat || newestPageAfter(cInfo, cItem)) {
    addLastChatItem(cItem)
    itemAdded = true
  } else if (cItem.chatDir.sent && chatItems.value.firstOrNull()?.let { cItem.isAfter(it, cInfo.chatType) } == true) {
    keepSndStatus(cItem)
  }
}

// ChatModel.ChatsContext
private fun newestPageAfter(cInfo: ChatInfo, cItem: ChatItem): Boolean {
  val newest = chatItems.value.lastOrNull { !it.isLiveDummy } ?: return true
  return newest.id !in chatState.splits.value && cItem.isAfter(newest, cInfo.chatType)
}

// ActiveChatState (ChatsContext.chatState): the newest status of at most 32 sent items not added, the oldest dropped;
// emptied by `clear()`, when another chat is opened
val sndStatusesNotAdded = LinkedHashMap<Long, CIStatus>()

// ChatModel.ChatsContext.addChatItem, first: `item` in place of `cItem` for the preview (line 618) and the list (646)
val kept = chatState.sndStatusesNotAdded.remove(cItem.id)
val item = if (kept != null && shouldKeepOldSndCIStatus(kept, cItem.meta.itemStatus)) cItem.copy(meta = cItem.meta.copy(itemStatus = kept)) else cItem
```

- The chat list update of `upsertChatItem` is unchanged.
- An item added by `upsertChatItem` goes before the live message placeholder (`addLastChatItem`, ChatModel.kt:670-676),
  as `addChatItem` adds it (646): `removeLiveDummy` removes only a last placeholder (ChatModel.kt:1266-1268).
  Master appends after the placeholder (`addToChatItems`, 718).

iOS:

```swift
// ChatItem, SimpleXChat/ChatTypes.swift
public func isAfter(_ other: ChatItem, _ chatType: ChatType) -> Bool {
    chatType == .group
        ? (meta.itemTs, id) > (other.meta.itemTs, other.id)
        : (meta.createdAt, id) > (other.meta.createdAt, other.id)
}

// ChatModel.upsertChatItem, first line
let newToChat = chatId == cInfo.id && cInfo.groupChatScope() == nil
    && (getChat(cInfo.id)?.chatItems.last).map { cItem.isAfter($0, cInfo.chatType) } ?? true
// the preview (line 801)
if pItem.id == cItem.id || newToChat {
// the current scope (line 816)
if let ciIM = getCIItemsModel(cInfo, cItem) {
    if newToChat || getChatItemIndex(ciIM, cItem) != nil || ciIM.newestPageAfter(cInfo, cItem) {
        itemAdded = _upsertChatItem(ciIM, cInfo, cItem)
    } else if cItem.chatDir.sent, let oldest = ciIM.reversedChatItems.last, cItem.isAfter(oldest, cInfo.chatType) {
        ciIM.keepSndStatus(cItem)
    }
}
// the result (line 819): unchanged, `itemAdded`: true when the item is added, or the chat is not listed

// ItemsModel
func newestPageAfter(_ cInfo: ChatInfo, _ cItem: ChatItem) -> Bool {
    guard let newest = reversedChatItems.first(where: { !$0.isLiveDummy }) else { return true }
    return !chatState.splits.contains(newest.id) && cItem.isAfter(newest, cInfo.chatType)
}
// ActiveChatState (ItemsModel.chatState): the newest status of at most 32 sent items not added, the oldest dropped;
// emptied by `clear()`, when another chat is opened
var sndStatusesNotAdded: [(itemId: Int64, status: CIStatus)] = []

// ChatModel.addChatItem, first (before line 731): the kept status, unless older (shouldKeepOldSndCIStatus),
// so that the preview (735) and the list (751) show the same status
```

- The preview of an open chat changes to an item new to the chat;
  an older item not loaded no longer becomes it.
- The result of `upsertChatItem` is true when the item is added, or the chat is not listed, as on master,
  where every item not loaded is added. `chatItemSimpleUpdate` notifies on it (SimpleXAPI.swift:3287-3290):
  - an item new to the open chat is added and notified, whatever page is open;
  - an item that is not added is not notified: on master it was appended and notified once,
    and its later file events (`rcvFileProgressXFTP` for each RFPROG, Subscriber.hs:408-413) replaced it.
- A closed chat is as on master: its preview changes only to the same item, and only a chat not listed notifies.

`applyChatItemUpdate` is unchanged, and `addChatItem` changes only by the kept status:
a new item and an item updated as new are added as before.

A status update processed before the send response of its item:
- when the item belongs at the end, it is added with that status, as on master,
  and the response keeps that status: Kotlin `addChatItem` finds the item present (ChatModel.kt:645);
  iOS `_replaceChatItem` keeps a sent or received status over `sndNew`
  (`shouldKeepOldSndCIStatus`, ChatTypes.swift:4763-4772);
- when it does not, as after a newer message arrived in between or in a group scope with an older page open,
  its status is kept, and the response adds the item with it.

The kept statuses are of sent items after the oldest loaded item only:
the receipts of messages older than the loaded page, the cause of this problem, are not kept.

## Callers of upsertChatItem

| Caller | Item | Result |
|---|---|---|
| Kotlin SimpleXAPI.kt:3177, 3180<br>iOS SimpleXAPI.swift:2801<br>`chatItemsStatusesUpdated` | a sent item | added only at the end: an older one is no longer appended |
| Kotlin SimpleXAPI.kt:3228, 3238<br>iOS SimpleXAPI.swift:2842<br>`chatItemsDeleted` event | the item deleted by another member | added only at the end: an older one is no longer appended as deleted |
| Kotlin SimpleXAPI.kt:3831, 3834<br>iOS SimpleXAPI.swift:3287<br>`chatItemSimpleUpdate`: file events, `receiveFiles`, `cancelFile` | the file's item | added only at the end: an older file's progress is no longer appended |
| iOS SimpleXAPI.swift:3014-3015<br>`rcvFileAccepted` event | an item received by the notification service, whose file it marked to receive; the app's core accepts the file and reports it on resume (Commands.hs:371-376, 624-632) | when new to the open chat: notified, previewed and added at the end, whatever page is open; an older one is neither added nor notified; a closed chat as on master |
| Kotlin SimpleXAPI.kt:3871, 3888<br>iOS SimpleXAPI.swift:3347<br>`groupChatItemsDeleted` | taken from the loaded items | replaced; unchanged |
| Kotlin ChatView.kt:592, 604, 3484, 3501, 3538<br>iOS ChatView.swift:3002, 3204, 3242<br>deletion by the user | an item the user selected | replaced; unchanged |
| Kotlin ComposeView.kt:872<br>iOS ComposeView.swift:1689<br>edit, live message | the item being edited | replaced; unchanged |

## Tests

Recordings, by `recordUpdateEvent`, a new recorder of `chatItemsStatusesUpdated`, `chatItemsDeleted`
and `rcvFileAccepted`, as `recordSndFileEvent`:
- tests/ChatTests/Groups.hs, `/updates recorded for the apps/`:
  - alice and bob in a group; alice's events recorded by `recordItemEvent` and `recordUpdateEvent`;
  - bob sends "hi";
  - alice sends "hello" by `apiFixture`,
    which writes the send response to tests/fixtures/api/updates/group-statuses-sent.json;
  - bob sends "later";
  - the receipt of "hello" is awaited (`snd_rcvd ok complete`);
  - bob deletes "hi" for everyone, and alice's item is marked deleted;
  - the events are written to tests/fixtures/api/updates/group-statuses.json.
- tests/ChatTests/Files.hs, `/auto-accepted file recorded for the apps/`:
  bob accepts a small file automatically, as in `testAutoAcceptFile`;
  bob's `rcvFileAccepted` event is written to tests/fixtures/api/files/auto-accepted.json.
- scripts/ci/README.md: both patterns in the list of recordings.

Recordings have `createdAt` 1970-01-01T00:00:00Z and `itemTs` within that second (`stableJSON`, Utils.hs:1098-1099),
so items of one recording are ordered by id; the newer items and previews a test adds have later timestamps.

Kotlin desktopTest; "fails on master" and "guard", a test that passes on master:
- ChatPositionTest, `olderSentRowStatusKeepsTheScreen`, fails on master:
  newer rows loaded and scrolled up; the status event of "hello" is replayed;
  the loaded items and the top row's position are unchanged.
  On master "hello" is appended and the list scrolls by 39.
- ChatItemUpdateTest:
  - `statusOfOlderItemInsertsNothing`, fails on master: newer items loaded, and a newer preview;
    the items and the preview are unchanged;
  - `statusInAGapInsertsNothing`, fails on master: "hi" loaded with a split after it, and a newer preview;
  - `statusBeforeSendResponseShowsTheStatus`, guard: "hi" loaded and the preview;
    the status event of "hello", then the recorded send response;
    "hello" is shown once, last, with the received status;
  - `statusBeforeSendResponseWithAnOlderPageShowsTheStatus`, guard: as above, with a split after "hi";
  - `statusBeforeSendResponseAfterANewerMessageShowsTheStatus`, guard: "hi" loaded and the preview;
    "later" received, then the status event of "hello", then the recorded send response;
    "hello" is shown with the received status; it fails without the kept statuses;
  - `statusInANewerPageWithASplitInsertsNothing`, fails on master: two loaded ranges, each with a split after it:
    an older item (1970, a lower id), then "hi"; the splits in the loader's order, oldest first: [older item, "hi"]
    (ChatItemsLoader.kt:142-145, 258-269); a newer preview;
    the status of "hello", after "hi" in the bottom gap; nothing is added;
  - `statusAddedBeforeTheLivePlaceholder`, fails on master: "hi" loaded and the preview, then the live placeholder;
    the status event of "hello"; the items are "hi", "hello", the placeholder;
    on master "hello" is after the placeholder;
  - `statusReplacesLoadedItemAndPreview`, guard: "hello" loaded and the chat's last item;
    its status is replaced in both;
  - `deletionOfOlderItemInsertsNothing`, fails on master: the `chatItemsDeleted` event of "hi",
    newer items loaded and a newer preview;
  - `fileEventOfOlderItemInsertsNothing`, fails on master: files/upload-complete.json,
    newer items loaded and a newer preview.

iOS, ChatItemUpdateTests: the same cases without the screen position and the placeholder
(iOS inserts before it on master), and the `rcvFileAccepted` event replayed:
- `testAcceptedFileInAClosedChatIsNotNotified`, guard: the chat closed, an older preview;
  nothing is notified, and the preview is unchanged;
- `testAcceptedFileWithAnOlderPageOpenNotifies`, guard: an older page open with a split after it, an older preview;
  it is notified, previewed and added last;
- `testAcceptedFileOfAnOlderItemIsNotAdded`, fails on master: newer items loaded, and a newer preview;
  it is neither added, previewed nor notified; on master it is appended and notified.

## Measurement

android-perf, both devices, two passes each, with the KeepChatPosition markers of ep/keep-position-markers:
- master with the markers against the fix with the markers;
- reported per pass: scrolls by 39 dp, follows to the bottom, rows drawn after arrival, lag p50 and max.
