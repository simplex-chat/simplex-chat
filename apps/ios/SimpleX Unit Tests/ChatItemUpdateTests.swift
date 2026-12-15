import XCTest
import UserNotifications
@testable import SimpleX
@testable import SimpleXChat

final class ChatItemUpdateTests: XCTestCase {
    private let ntfManager = NtfManager.shared
    private let sendCmd = sendSimpleXCmdStr
    private var notified: [String] = []
    private var sent: [String] = []

    @MainActor
    override func setUp() async throws {
        NtfManager.shared = RecordingNtfManager { [unowned self] in self.notified.append($0) }
        ChatModel.shared.currentUser = User.sampleData
        ChatModel.shared.users = [UserInfo(user: User.sampleData, unreadCount: 0)]
    }

    @MainActor
    override func tearDown() async throws {
        for chat in ChatModel.shared.chats { ChatModel.shared.removeChat(chat.id) }
        ChatModel.shared.im.reversedChatItems = []
        ChatModel.shared.im.chatState.clear()
        ChatModel.shared.chatId = nil
        ChatModel.shared.currentUser = nil
        ChatModel.shared.users = []
        NtfManager.shared = ntfManager
        UNUserNotificationCenter.current().delegate = ntfManager
        sendSimpleXCmdStr = sendCmd
    }

    @MainActor
    func testEditReplacesLoadedItem() async throws {
        let events = try recordedEvents("updates/direct-edit")
        try listChat(events[0])
        try openChat(events[0])
        await processReceivedMsg(events[0])
        XCTAssertEqual(loadedTexts(), ["hello"])
        await processReceivedMsg(events[1])
        XCTAssertEqual(loadedTexts(), ["hello there"])
        XCTAssertEqual(previewText(), "hello there")
        try await assertCounts(1, 0, 1)
    }

    @MainActor
    func testUpdateOfItemNotLoadedInsertsNothing() async throws {
        let events = try recordedEvents("updates/direct-edit")
        try listChat(events[0])
        await processReceivedMsg(events[0])
        try openChat(events[0])
        await processReceivedMsg(events[1])
        XCTAssertEqual(loadedTexts(), [])
        XCTAssertEqual(previewText(), "hello there")
        await processReceivedMsg(events[2])
        XCTAssertEqual(loadedTexts(), ["how are you"])
        await processReceivedMsg(events[3])
        XCTAssertEqual(loadedTexts(), ["how are you"])
        XCTAssertEqual(previewText(), "how are you")
        try await assertCounts(2, 0, 2)
    }

    @MainActor
    func testCountersFollowPreviousAndNewItem() async throws {
        let events = try recordedEvents("updates/group-mention")
        try listChat(events[0])
        await processReceivedMsg(events[0])
        try await assertCounts(1, 0, 1)
        await processReceivedMsg(events[1])
        try await assertCounts(1, 1, 1)
        await processReceivedMsg(events[2])
        try await assertCounts(1, 0, 1)
    }

    @MainActor
    func testMentionEditsInAnotherProfileChangeItsUnreadCount() async throws {
        let events = try recordedEvents("updates/group-mention")
        ChatModel.shared.currentUser = otherUser()
        await processReceivedMsg(events[0])
        await processReceivedMsg(events[1])
        XCTAssertEqual(ChatModel.shared.users.first?.unreadCount, 1)
        await processReceivedMsg(events[2])
        XCTAssertEqual(ChatModel.shared.users.first?.unreadCount, 0)
        XCTAssertEqual(notified, [])
    }

    @MainActor
    func testUpdateOfChatNotListedAddsItAndNotifies() async throws {
        let events = try recordedEvents("updates/direct-edit")
        await processReceivedMsg(events[1])
        XCTAssertEqual(previewText(), "hello there")
        XCTAssertEqual(notified, ["hello there"])
    }

    @MainActor
    func testRecreatedItemIsCountedAndNotified() async throws {
        let events = try recordedEvents("updates/direct-recreated")
        try listChat(events[0])
        await processReceivedMsg(events[0])
        XCTAssertEqual(previewText(), "hello again")
        XCTAssertEqual(notified, ["hello again"])
        try await assertCounts(1, 0, 1)
    }

    @MainActor
    func testEditInAnotherProfileDoesNotNotify() async throws {
        let events = try recordedEvents("updates/direct-edit")
        ChatModel.shared.currentUser = otherUser()
        await processReceivedMsg(events[0])
        await processReceivedMsg(events[1])
        XCTAssertEqual(notified, ["hello"])
        XCTAssertEqual(ChatModel.shared.users.first?.unreadCount, 1)
    }

    @MainActor
    func testMissedCallDoesNotNotify() async throws {
        let events = try recordedEvents("updates/missed-call")
        try listChat(events[0])
        await processReceivedMsg(events[0])
        await processReceivedMsg(events[1])
        guard case let .rcvCall(status, _)? = ChatModel.shared.chats.first?.chatItems.last?.content else { return XCTFail("no call item") }
        XCTAssertEqual(status, .missed)
        XCTAssertEqual(notified, [])
        try await assertCounts(1, 0, 1)
    }

    @MainActor
    func testMissedCallInAnotherProfileDoesNotNotify() async throws {
        let events = try recordedEvents("updates/missed-call")
        ChatModel.shared.currentUser = otherUser()
        await processReceivedMsg(events[0])
        await processReceivedMsg(events[1])
        XCTAssertEqual(notified, [])
        XCTAssertEqual(ChatModel.shared.users.first?.unreadCount, 1)
    }

    @MainActor
    func testUpdateResponseHasUpdatedItem() async throws {
        let commands = try XCTUnwrap((try fixtureJSON("updates/update-response") as? [String: [String: Any]])?["commands"])
        let response = try XCTUnwrap(commands.values.first)
        sendSimpleXCmdStr = { [unowned self] cmd, _, _ in
            self.sent.append(cmd)
            return try? JSONSerialization.data(withJSONObject: singleFieldJSON(response))
        }
        let item = try await apiUpdateChatItem(type: .direct, id: 2, scope: nil, itemId: 8, updatedMessage: UpdatedMessage(msgContent: .text("hello there"), mentions: [:]))
        XCTAssertEqual(sent.count, 1)
        XCTAssertTrue(sent.first?.hasPrefix("/_update item @2 8 ") ?? false, "\(sent)")
        XCTAssertEqual(item.id, 8)
        XCTAssertEqual(item.text, "hello there")
    }

    @MainActor
    func testItemUpdatedAsNewIsLast() async throws {
        let events = try recordedEvents("updates/group-as-new")
        try listChat(events[0])
        try openChat(events[0])
        await processReceivedMsg(events[0])
        await processReceivedMsg(events[1])
        XCTAssertEqual(loadedTexts(), ["status", "hi"])
        await processReceivedMsg(events[2])
        XCTAssertEqual(loadedTexts(), ["hi", "status 2"])
        XCTAssertEqual(previewText(), "status 2")
    }

    @MainActor
    func testItemNotLoadedIsInsertedLast() async throws {
        let events = try recordedEvents("updates/group-as-new")
        try listChat(events[0])
        await processReceivedMsg(events[0])
        try openChat(events[0])
        await processReceivedMsg(events[1])
        XCTAssertEqual(loadedTexts(), ["hi"])
        await processReceivedMsg(events[2])
        XCTAssertEqual(loadedTexts(), ["hi", "status 2"])
    }

    @MainActor
    func testUpdateAsNewAlertsAsNewMessage() async throws {
        try await assertReadItemUpdatedAsNew("updates/group-as-new", userUnread: 2)
        XCTAssertEqual(notified, ["status", "hi", "status 2"])
    }

    @MainActor
    func testSilentUpdateAsNewAlertsNobody() async throws {
        try await assertReadItemUpdatedAsNew("updates/group-as-new-silent", userUnread: 1)
        XCTAssertEqual(notified, ["status", "hi"])
    }

    @MainActor
    func testUpdateAsNewInAnotherProfileAlertsAndCounts() async throws {
        let events = try recordedEvents("updates/group-as-new")
        ChatModel.shared.currentUser = otherUser()
        for event in events { await processReceivedMsg(event) }
        XCTAssertEqual(ChatModel.shared.users.first?.unreadCount, 3)
        XCTAssertEqual(notified, ["status", "hi", "status 2"])
    }

    func testExtensionShowsUpdateAsNewNotEdit() throws {
        XCTAssertEqual(try updates("updates/group-as-new").map(\.showNotification), [true])
        XCTAssertEqual(try updates("updates/group-as-new-silent").map(\.showNotification), [false])
        XCTAssertEqual(try updates("updates/direct-edit").map(\.showNotification), [false, false])
    }

    func testExtensionBadgeFollowsUnreadChangeOfRaise() throws {
        XCTAssertEqual(try updates("priority/raise").map(\.userUnreadChange), [0, 1])
    }

    @MainActor
    func testStatusOfOlderItemInsertsNothing() async throws {
        let events = try recordedEvents("updates/group-statuses")
        try openWithNewer(events)
        await processReceivedMsg(try statusOf(events, "hello"))
        XCTAssertEqual(loadedTexts(), ["newer"])
        XCTAssertEqual(previewText(), "newer")
    }

    @MainActor
    func testStatusInAGapInsertsNothing() async throws {
        let events = try recordedEvents("updates/group-statuses")
        let hi = try open(events)
        load([hi])
        ChatModel.shared.im.chatState.splits = [hi.id]
        showPreview(newer("newer"))
        await processReceivedMsg(try statusOf(events, "hello"))
        XCTAssertEqual(loadedTexts(), ["hi"])
    }

    @MainActor
    func testStatusInANewerPageWithASplitInsertsNothing() async throws {
        let events = try recordedEvents("updates/group-statuses")
        let hi = try open(events)
        let older = ChatItem.getSample(1, .groupRcv(groupMember: GroupMember.sampleData), Date(timeIntervalSince1970: 0), "older", .rcvRead)
        load([older, hi])
        ChatModel.shared.im.chatState.splits = [older.id, hi.id]
        showPreview(newer("newer"))
        await processReceivedMsg(try statusOf(events, "hello"))
        XCTAssertEqual(loadedTexts(), ["older", "hi"])
    }

    @MainActor
    func testStatusBeforeSendResponseShowsTheStatus() async throws {
        let events = try recordedEvents("updates/group-statuses")
        let hi = try open(events)
        load([hi])
        showPreview(hi)
        await processReceivedMsg(try statusOf(events, "hello"))
        try addSentHello()
        XCTAssertEqual(loadedTexts(), ["hi", "hello"])
        try assertReceived("hello")
    }

    @MainActor
    func testStatusBeforeSendResponseWithAnOlderPageShowsTheStatus() async throws {
        let events = try recordedEvents("updates/group-statuses")
        let hi = try open(events)
        load([hi])
        ChatModel.shared.im.chatState.splits = [hi.id]
        showPreview(hi)
        await processReceivedMsg(try statusOf(events, "hello"))
        try addSentHello()
        XCTAssertEqual(loadedTexts(), ["hi", "hello"])
        try assertReceived("hello")
    }

    @MainActor
    func testStatusBeforeSendResponseAfterANewerMessageShowsTheStatus() async throws {
        let events = try recordedEvents("updates/group-statuses")
        let hi = try open(events)
        load([hi])
        showPreview(hi)
        await processReceivedMsg(try newItemEvent(events, "later"))
        XCTAssertEqual(loadedTexts(), ["hi", "later"])
        try await assertCounts(1, 0, 1)
        await processReceivedMsg(try statusOf(events, "hello"))
        try addSentHello()
        XCTAssertEqual(loadedTexts(), ["hi", "later", "hello"])
        try assertReceived("hello")
    }

    @MainActor
    func testStatusReplacesLoadedItemAndPreview() async throws {
        let events = try recordedEvents("updates/group-statuses")
        _ = try open(events)
        let hello = try sentHello().1
        load([hello])
        showPreview(hello)
        await processReceivedMsg(try statusOf(events, "hello"))
        try assertReceived("hello")
        guard case .sndRcvd = ChatModel.shared.chats.first?.chatItems.last?.meta.itemStatus else { return XCTFail("preview status") }
    }

    @MainActor
    func testDeletionOfOlderItemInsertsNothing() async throws {
        let events = try recordedEvents("updates/group-statuses")
        try openWithNewer(events)
        let deletion = try XCTUnwrap(events.first { if case .chatItemsDeleted = $0 { true } else { false } })
        await processReceivedMsg(deletion)
        XCTAssertEqual(loadedTexts(), ["newer"])
        XCTAssertEqual(previewText(), "newer")
    }

    @MainActor
    func testFileEventOfOlderItemInsertsNothing() async throws {
        let complete = try XCTUnwrap(try recordedEvents("files/upload-complete").first)
        guard case let .sndFileCompleteXFTP(_, aChatItem, _) = complete else { return XCTFail("not a file event") }
        ChatModel.shared.addChat(Chat(chatInfo: aChatItem.chatInfo, chatItems: []))
        ChatModel.shared.chatId = aChatItem.chatInfo.id
        let newer = ChatItem.getSample(100_000, .directRcv, .now, "newer", .rcvRead)
        load([newer])
        showPreview(newer)
        await processReceivedMsg(complete)
        XCTAssertEqual(loadedTexts(), ["newer"])
    }

    @MainActor
    func testAcceptedFileInAClosedChatIsNotNotified() async throws {
        let (accepted, cInfo) = try acceptedFile()
        ChatModel.shared.addChat(Chat(chatInfo: cInfo, chatItems: [ChatItem.getSample(1, .directRcv, Date(timeIntervalSince1970: 0), "older", .rcvRead)]))
        await processReceivedMsg(accepted)
        XCTAssertEqual(notified, [])
        XCTAssertEqual(previewText(), "older")
    }

    @MainActor
    func testAcceptedFileWithAnOlderPageOpenNotifies() async throws {
        let (accepted, cInfo) = try acceptedFile()
        let older = ChatItem.getSample(1, .directRcv, Date(timeIntervalSince1970: 0), "older", .rcvRead)
        ChatModel.shared.addChat(Chat(chatInfo: cInfo, chatItems: [older]))
        ChatModel.shared.chatId = cInfo.id
        load([older])
        ChatModel.shared.im.chatState.splits = [older.id]
        await processReceivedMsg(accepted)
        guard case let .rcvFileAccepted(_, aChatItem) = accepted else { return XCTFail("not an accepted file") }
        XCTAssertEqual(notified.count, 1)
        XCTAssertEqual(ChatModel.shared.chats.first?.chatItems.last?.id, aChatItem.chatItem.id)
        XCTAssertEqual(ChatModel.shared.im.reversedChatItems.first?.id, aChatItem.chatItem.id)
    }

    @MainActor
    func testAcceptedFileOfAnOlderItemIsNotAdded() async throws {
        let (accepted, cInfo) = try acceptedFile()
        let newer = ChatItem.getSample(100_000, .directRcv, .now, "newer", .rcvRead)
        ChatModel.shared.addChat(Chat(chatInfo: cInfo, chatItems: [newer]))
        ChatModel.shared.chatId = cInfo.id
        load([newer])
        await processReceivedMsg(accepted)
        XCTAssertEqual(notified, [])
        XCTAssertEqual(loadedTexts(), ["newer"])
        XCTAssertEqual(previewText(), "newer")
    }

    @MainActor
    private func open(_ events: [ChatEvent]) throws -> ChatItem {
        let hi = try newItemEvent(events, "hi")
        try listChat(hi)
        try openChat(hi)
        return try XCTUnwrap(newItem(hi))
    }

    @MainActor
    private func openWithNewer(_ events: [ChatEvent]) throws {
        _ = try open(events)
        let item = newer("newer")
        load([item])
        showPreview(item)
    }

    private func newer(_ text: String) -> ChatItem {
        ChatItem.getSample(100_000, .groupRcv(groupMember: GroupMember.sampleData), .now, text, .rcvRead)
    }

    @MainActor
    private func load(_ items: [ChatItem]) {
        ChatModel.shared.im.reversedChatItems = items.reversed()
    }

    @MainActor
    private func showPreview(_ item: ChatItem) {
        ChatModel.shared.chats.first?.chatItems = [item]
    }

    @MainActor
    private func assertReceived(_ text: String, file: StaticString = #filePath, line: UInt = #line) throws {
        let item = try XCTUnwrap(ChatModel.shared.im.reversedChatItems.first { $0.text == text }, file: file, line: line)
        guard case .sndRcvd = item.meta.itemStatus else { return XCTFail("status \(item.meta.itemStatus)", file: file, line: line) }
    }

    private func newItemEvent(_ events: [ChatEvent], _ text: String) throws -> ChatEvent {
        try XCTUnwrap(events.first { newItem($0)?.text == text }, "no new item \(text)")
    }

    private func statusOf(_ events: [ChatEvent], _ text: String) throws -> ChatEvent {
        try XCTUnwrap(events.last { event in
            if case let .chatItemsStatusesUpdated(_, items) = event { items.contains { $0.chatItem.text == text } } else { false }
        }, "no status of \(text)")
    }

    private func sentHello() throws -> (ChatInfo, ChatItem) {
        let commands = try XCTUnwrap((try fixtureJSON("updates/group-statuses-sent") as? [String: [String: Any]])?["commands"])
        let response = try XCTUnwrap(commands["/_send #1 text hello"])
        let decoded: APIResult<ChatResponse1> = decodeAPIResult(try JSONSerialization.data(withJSONObject: singleFieldJSON(response)))
        let items: [AChatItem]? = if case let .result(.newChatItems(_, items)) = decoded { items } else { nil }
        let item = try XCTUnwrap(items?.first, "not new items: \(decoded.responseType)")
        return (item.chatInfo, item.chatItem)
    }

    @MainActor
    private func addSentHello() throws {
        let (cInfo, item) = try sentHello()
        ChatModel.shared.addChatItem(cInfo, item)
    }

    private func acceptedFile() throws -> (ChatEvent, ChatInfo) {
        let accepted = try XCTUnwrap(try recordedEvents("files/auto-accepted").first { if case .rcvFileAccepted = $0 { true } else { false } })
        guard case let .rcvFileAccepted(_, aChatItem) = accepted else { throw XCTSkip("no accepted file") }
        return (accepted, aChatItem.chatInfo)
    }

    @MainActor
    private func assertReadItemUpdatedAsNew(_ fixture: String, userUnread: Int) async throws {
        let events = try recordedEvents(fixture)
        let cInfo = try chatInfo(events[0])
        let statusId = try XCTUnwrap(newItem(events[0])).id
        try listChat(events[0])
        try openChat(events[0])
        await processReceivedMsg(events[0])
        await processReceivedMsg(events[1])
        try await assertCounts(2, 0, 2)
        ChatModel.shared.markChatItemsRead(ChatModel.shared.im, cInfo, [statusId], 0, 0, 0)
        try await assertCounts(1, 0, 1)
        await processReceivedMsg(events[2])
        try await assertCounts(2, 0, userUnread)
    }

    private func newItem(_ event: ChatEvent) -> ChatItem? {
        if case let .newChatItems(_, items) = event { items.first?.chatItem } else { nil }
    }

    private func updates(_ fixture: String) throws -> [AChatItemUpdate] {
        try recordedEvents(fixture).compactMap { event -> AChatItemUpdate? in
            if case let .chatItemUpdated(_, update) = event { return update }
            return nil
        }
    }

    @MainActor
    private func openChat(_ event: ChatEvent) throws {
        ChatModel.shared.chatId = try chatInfo(event).id
    }

    @MainActor
    private func loadedTexts() -> [String] {
        ChatModel.shared.im.reversedChatItems.reversed().map(\.text)
    }

    @MainActor
    private func previewText() -> String? {
        ChatModel.shared.chats.first?.chatItems.last?.text
    }

    @MainActor
    private func assertCounts(_ unread: Int, _ mentions: Int, _ userUnread: Int, file: StaticString = #filePath, line: UInt = #line) async throws {
        func counts() -> [Int] {
            let stats = ChatModel.shared.chats.first?.chatStats
            return [stats?.unreadCount ?? -1, stats?.unreadMentions ?? -1, ChatModel.shared.users.first?.unreadCount ?? -1]
        }
        try? await waitFor { counts() == [unread, mentions, userUnread] }
        XCTAssertEqual(counts(), [unread, mentions, userUnread], file: file, line: line)
    }
}

func recordedEvents(_ fixture: String) throws -> [ChatEvent] {
    try XCTUnwrap(try fixtureJSON(fixture) as? [Any]).map { json in
        let decoded: APIResult<ChatEvent> = decodeAPIResult(try JSONSerialization.data(withJSONObject: singleFieldJSON(json)))
        let event: ChatEvent? = if case let .result(r) = decoded { r } else { nil }
        return try XCTUnwrap(event, "event not decoded: \(decoded.responseType)")
    }
}

func otherUser() -> User {
    var user = User.sampleData
    user.userId = 2
    return user
}

func chatInfo(_ event: ChatEvent) throws -> ChatInfo {
    let chatItems: [AChatItem]? = if case let .newChatItems(_, items) = event { items } else { nil }
    return try XCTUnwrap(chatItems?.first?.chatInfo, "not a new item: \(event.responseType)")
}

@MainActor
func listChat(_ event: ChatEvent) throws {
    ChatModel.shared.addChat(Chat(chatInfo: try chatInfo(event), chatItems: []))
}

final class RecordingNtfManager: NtfManager {
    private let record: (String) -> Void

    init(record: @escaping (String) -> Void) {
        self.record = record
        super.init()
    }

    override func addNotification(_ content: UNMutableNotificationContent) {
        record(content.body)
    }
}
