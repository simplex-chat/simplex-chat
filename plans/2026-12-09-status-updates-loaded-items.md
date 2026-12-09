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

`upsertChatItem` places an item that is not loaded by the newest loaded item before it,
in the order of the chat's pages:

| Place of the item | Result |
|---|---|
| no loaded item before it: older than the loaded items | not added |
| after a loaded item with no split after it: inside a loaded range, or after the newest loaded item of the newest page | inserted at its place |
| after a loaded item with a split after it: in a gap | not added; its page brings it when loaded |
| after the newest loaded item while a split follows that item (an older page open), and new to the open chat: after the chat's preview item, main scope only | added at the end, as `addChatItem` adds a new message |
| an empty list | added, as on master |

A split marks a loaded item after which newer items are not loaded (`chatState.splits`, ChatItemsLoader.kt:65, 145).

The live message placeholder is not compared, and an item is inserted before it,
so that it stays the last item, which `removeLiveDummy` removes (Kotlin ChatModel.kt:1266-1268);
iOS inserts before it already (ChatModel.swift:880).

"After" is the order of the chat's pages (Store/Messages.hs:1608-1623):

| Chat | Order |
|---|---|
| group | `item_ts`, then `chat_item_id` |
| direct, notes | `created_at`, then `chat_item_id` |

```mermaid
flowchart LR
  U["upsertChatItem"] --> L{"item loaded"}
  L -->|yes| R["item replaced, an older status kept as before"]
  L -->|no| B{"newest loaded item before it"}
  B -->|none| N["not added"]
  B -->|"no split after it"| I["inserted at its place, before the live placeholder"]
  B -->|"split after it"| C{"it is the newest loaded item, and the item is new to the open chat"}
  C -->|yes| E["added at the end, before the live placeholder"]
  C -->|no| G["not added: in a gap"]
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
  val i = placeOfItemNotLoaded(cInfo, cItem, newToChat)
  if (i != null) {
    addToChatItems(i, cItem)
    itemAdded = true
  }
}

// ChatModel.ChatsContext
private fun placeOfItemNotLoaded(cInfo: ChatInfo, cItem: ChatItem, newToChat: Boolean): Int? {
  val items = chatItems.value
  val before = items.indexOfLast { !it.isLiveDummy && cItem.isAfter(it, cInfo.chatType) }
  return when {
    before < 0 -> if (items.all { it.isLiveDummy }) 0 else null
    items[before].id !in chatState.splits.value -> before + 1
    newToChat && items.drop(before + 1).all { it.isLiveDummy } -> before + 1
    else -> null
  }
}
```

- The chat list update is unchanged.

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
// the current scope (line 816): an item not loaded is placed by the rule; the result is as on master
if let ciIM = getCIItemsModel(cInfo, cItem) {
    if getChatItemIndex(ciIM, cItem) != nil {
        _ = _upsertChatItem(ciIM, cInfo, cItem)
    } else {
        itemAdded = true
        if let i = ciIM.placeOfItemNotLoaded(cInfo, cItem, newToChat) {
            _ = _upsertChatItem(ciIM, cInfo, cItem, at: i)
        }
    }
}

// ChatModel._upsertChatItem: `at: Int? = nil`, the insertion index; nil inserts as before, at `hasLiveDummy ? 1 : 0`

// ItemsModel; reversedChatItems are newest first
func placeOfItemNotLoaded(_ cInfo: ChatInfo, _ cItem: ChatItem, _ newToChat: Bool) -> Int? {
    guard let before = reversedChatItems.firstIndex(where: { !$0.isLiveDummy && cItem.isAfter($0, cInfo.chatType) }) else {
        return reversedChatItems.allSatisfy(\.isLiveDummy) ? reversedChatItems.count : nil
    }
    let noSplit = !chatState.splits.contains(reversedChatItems[before].id)
    let newestLoaded = reversedChatItems[..<before].allSatisfy(\.isLiveDummy)
    return noSplit || (newToChat && newestLoaded) ? before : nil
}
```

- The preview of an open chat changes to an item new to the chat;
  an older item not loaded no longer becomes it.
- The result of `upsertChatItem` is as on master:
  true for an item not loaded in the open chat or scope, inserted or not, and for a chat not listed.
  `chatItemSimpleUpdate` notifies on it (SimpleXAPI.swift:3287-3290),
  so the `rcvFileAccepted` item of an open chat is notified whatever page is open, and a closed chat is not.

`addChatItem` and `applyChatItemUpdate` are unchanged: a new item and an item updated as new are added as before.

A status update processed before the send response of its item is inserted at its place,
also behind a newer message, and with an older page open when it is new to the chat.
The response then finds it present and keeps its status:
Kotlin `addChatItem` skips an item present (ChatModel.kt:645);
iOS `_replaceChatItem` keeps a sent or received status over `sndNew`
(`shouldKeepOldSndCIStatus`, ChatTypes.swift:4763-4772).
In a group scope with an older page open, the item is in the gap after the loaded page and is not added:
the response adds it with its own status, shown until the item's next status update.

## Callers of upsertChatItem

| Caller | Item | Result |
|---|---|---|
| Kotlin SimpleXAPI.kt:3177, 3180<br>iOS SimpleXAPI.swift:2801<br>`chatItemsStatusesUpdated` | a sent item | placed by the rule: an older one is no longer appended |
| Kotlin SimpleXAPI.kt:3228, 3238<br>iOS SimpleXAPI.swift:2842<br>`chatItemsDeleted` event | the item deleted by another member | placed by the rule: an older one is no longer appended as deleted |
| Kotlin SimpleXAPI.kt:3831, 3834<br>iOS SimpleXAPI.swift:3287<br>`chatItemSimpleUpdate`: file events, `receiveFiles`, `cancelFile` | the file's item | placed by the rule: an older file's progress is no longer appended |
| iOS SimpleXAPI.swift:3014-3015<br>`rcvFileAccepted` event | an item received by the notification service, whose file it marked to receive; the app's core accepts the file and reports it on resume (Commands.hs:371-376, 624-632) | in the open chat: notified as on master, whatever page is open; previewed when new to the chat; placed by the rule; a closed chat as on master |
| Kotlin SimpleXAPI.kt:3871, 3888<br>iOS SimpleXAPI.swift:3347<br>`groupChatItemsDeleted` | taken from the loaded items | replaced; unchanged |
| Kotlin ChatView.kt:592, 604, 3484, 3501, 3538<br>iOS ChatView.swift:3002, 3204, 3242<br>deletion by the user | an item the user selected | replaced; unchanged || Kotlin ComposeView.kt:872<br>iOS ComposeView.swift:1689<br>edit, live message | the item being edited | replaced; unchanged |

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
  - `statusBeforeSendResponseAfterANewerMessageShowsTheStatus`, fails on master: "hi" loaded and the preview;
    "later" received, then the status event of "hello", then the recorded send response;
    the items are "hi", "hello", "later", and "hello" has the received status;
    on master "hello" is appended after "later";
  - `statusIsInsertedBeforeTheLivePlaceholder`, fails on master: "hi" loaded, then the live placeholder;
    the status event of "hello"; the items are "hi", "hello", the placeholder;
    on master "hello" is after the placeholder;
  - `statusInAnInteriorGapInsertsNothing`, fails on master: two loaded ranges, with a split after the older one,
    and the status of an item between them;
  - `statusReplacesLoadedItemAndPreview`, guard: "hello" loaded and the chat's last item;
    its status is replaced in both;
  - `deletionOfOlderItemInsertsNothing`, fails on master: the `chatItemsDeleted` event of "hi",
    newer items loaded and a newer preview;
  - `fileEventOfOlderItemInsertsNothing`, fails on master: files/upload-complete.json,
    newer items loaded and a newer preview.

iOS, ChatItemUpdateTests and FileUploadTests: the same ten cases without the screen position,
and the `rcvFileAccepted` event replayed:
- `testAcceptedFileInAClosedChatIsNotNotified`, guard: the chat closed, an older preview;
  nothing is notified, and the preview is unchanged;
- `testAcceptedFileWithAnOlderPageOpenNotifies`, guard: an older page open with a split after it, an older preview;
  it is notified, previewed and added last;
- `testAcceptedFileOfAnOlderItemIsNotAdded`, fails on master: newer items loaded, and a newer preview;
  it is notified, as on master, and neither added nor previewed; on master it is appended.

## Measurement

android-perf, both devices, two passes each, with the KeepChatPosition markers of ep/keep-position-markers:
- master with the markers against the fix with the markers;
- reported per pass: scrolls by 39 dp, follows to the bottom, rows drawn after arrival, lag p50 and max.
