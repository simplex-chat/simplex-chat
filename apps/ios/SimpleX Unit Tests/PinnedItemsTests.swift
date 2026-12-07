import XCTest
import UserNotifications
@testable import SimpleX
@testable import SimpleXChat

final class PinnedItemsTests: XCTestCase {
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
        ChatModel.shared.im.pinnedItems = []
        ChatModel.shared.secondaryIM = nil
        ChatModel.shared.chatId = nil
        ChatModel.shared.currentUser = nil
        ChatModel.shared.users = []
        NtfManager.shared = ntfManager
        UNUserNotificationCenter.current().delegate = ntfManager
        sendSimpleXCmdStr = sendCmd
    }

    @MainActor
    func testPinAndUnpinUpdateLoadedItemAndPinnedList() async throws {
        let pinned = try recordedEvents("pins/group-pinned")
        let unpinned = try recordedEvents("pins/group-unpinned")
        let aci = try pinnedItem(pinned[0])
        ChatModel.shared.addChat(Chat(chatInfo: aci.chatInfo, chatItems: []))
        ChatModel.shared.chatId = aci.chatInfo.id
        loadUnpinned(aci)
        await processReceivedMsg(pinned[0])
        XCTAssertNotNil(loadedItem(aci.chatItem.id)?.meta.pinnedAt)
        XCTAssertEqual(ChatModel.shared.im.pinnedItems.map(\.text), ["agenda"])
        await processReceivedMsg(pinned[1])
        XCTAssertEqual(loadedTexts(), ["agenda", "pinned a message"])
        XCTAssertEqual(ChatModel.shared.im.reversedChatItems.first?.content.pinEvent?.pinnedItemId, aci.chatItem.id)
        await processReceivedMsg(unpinned[0])
        XCTAssertNil(loadedItem(aci.chatItem.id)?.meta.pinnedAt)
        XCTAssertEqual(ChatModel.shared.im.pinnedItems.map(\.id), [])
        await processReceivedMsg(unpinned[1])
        XCTAssertEqual(loadedTexts(), ["agenda", "pinned a message", "unpinned a message"])
        XCTAssertEqual(notified, [])
    }

    @MainActor
    func testDirectPinKeepsReactions() async throws {
        let pinned = try recordedEvents("pins/direct-pinned")
        let aci = try pinnedItem(pinned[0])
        ChatModel.shared.addChat(Chat(chatInfo: aci.chatInfo, chatItems: []))
        ChatModel.shared.chatId = aci.chatInfo.id
        loadUnpinned(aci)
        await processReceivedMsg(pinned[0])
        XCTAssertNotNil(loadedItem(aci.chatItem.id)?.meta.pinnedAt)
        XCTAssertEqual(loadedItem(aci.chatItem.id)?.reactions.map(\.reaction), [.emoji(emoji: .thumbsup)])
        await processReceivedMsg(pinned[1])
        XCTAssertEqual(loadedTexts(), ["hello", "pinned a message"])
    }

    @MainActor
    func testEditOfPinnedItemUpdatesPinnedList() async throws {
        let pinned = try recordedEvents("pins/group-pinned")
        let edited = try recordedEvents("pins/group-pinned-edited")
        let aci = try pinnedItem(pinned[0])
        ChatModel.shared.addChat(Chat(chatInfo: aci.chatInfo, chatItems: []))
        ChatModel.shared.chatId = aci.chatInfo.id
        loadUnpinned(aci)
        await processReceivedMsg(pinned[0])
        await processReceivedMsg(edited[0])
        XCTAssertEqual(ChatModel.shared.im.pinnedItems.map(\.text), ["agenda 2"])
    }

    @MainActor
    func testDeletedPinnedItemLeavesPinnedList() async throws {
        let pinned = try recordedEvents("pins/group-pinned")
        let deleted = try recordedEvents("pins/group-deleted")
        let aci = try pinnedItem(pinned[0])
        ChatModel.shared.addChat(Chat(chatInfo: aci.chatInfo, chatItems: []))
        ChatModel.shared.chatId = aci.chatInfo.id
        loadUnpinned(aci)
        await processReceivedMsg(pinned[0])
        XCTAssertEqual(ChatModel.shared.im.pinnedItems.map(\.text), ["agenda"])
        await processReceivedMsg(deleted[0])
        XCTAssertEqual(ChatModel.shared.im.pinnedItems.map(\.id), [])
    }

    @MainActor
    func testRemovedMemberItemsLeavePinnedList() async throws {
        let pinned = try recordedEvents("pins/group-pinned")
        let aci = try pinnedItem(pinned[0])
        guard case let .group(groupInfo, _) = aci.chatInfo, case let .groupRcv(member) = aci.chatItem.chatDir else {
            return XCTFail("not a received group item")
        }
        ChatModel.shared.addChat(Chat(chatInfo: aci.chatInfo, chatItems: []))
        ChatModel.shared.chatId = aci.chatInfo.id
        loadUnpinned(aci)
        await processReceivedMsg(pinned[0])
        ChatModel.shared.removeMemberItems(member, byMember: groupInfo.membership, groupInfo)
        XCTAssertEqual(ChatModel.shared.im.pinnedItems.map(\.id), [])
        XCTAssertNil(loadedItem(aci.chatItem.id)?.meta.pinnedAt)
    }

    @MainActor
    func testMessageArrivingAfterItsPinIsListed() async throws {
        let received = try recordedEvents("pins/group-pending")
        try listChat(received[0])
        ChatModel.shared.chatId = try chatInfo(received[0]).id
        await processReceivedMsg(received[0])
        XCTAssertEqual(ChatModel.shared.im.pinnedItems.map(\.text), ["agenda"])
        await processReceivedMsg(received[1])
        XCTAssertEqual(loadedTexts(), ["agenda", "pinned a message"])
    }

    @MainActor
    func testSupportChatPinUpdatesItsItemsModel() async throws {
        let pinned = try recordedEvents("pins/support-pinned")
        let aci = try pinnedItem(pinned[0])
        guard case let .group(_, scopeInfo?) = aci.chatInfo else {
            return XCTFail("not a support chat item")
        }
        let supportIM = ItemsModel(secondaryIMFilter: .groupChatScopeContext(groupScopeInfo: scopeInfo))
        ChatModel.shared.secondaryIM = supportIM
        ChatModel.shared.chatId = aci.chatInfo.id
        var item = aci.chatItem
        item.meta.pinnedAt = nil
        supportIM.reversedChatItems = [item]
        await processReceivedMsg(pinned[0])
        XCTAssertEqual(supportIM.pinnedItems.map(\.text), ["help"])
        XCTAssertEqual(ChatModel.shared.im.pinnedItems.map(\.id), [])
    }

    @MainActor
    func testPinOfAnotherChatChangesNothing() async throws {
        let pinned = try recordedEvents("pins/group-pinned")
        let aci = try pinnedItem(pinned[0])
        loadUnpinned(aci)
        ChatModel.shared.chatId = "#999"
        await processReceivedMsg(pinned[0])
        XCTAssertNil(loadedItem(aci.chatItem.id)?.meta.pinnedAt)
        XCTAssertEqual(ChatModel.shared.im.pinnedItems.map(\.id), [])
    }

    @MainActor
    func testPinnedListIsOrderedByPinTimeThenItemId() {
        let t = Date(timeIntervalSince1970: 1_000_000)
        func item(_ id: Int64, _ pinnedAt: Date?) -> ChatItem {
            var ci = ChatItem.getSample(id, .directSnd, t, "hello")
            ci.meta.pinnedAt = pinnedAt
            return ci
        }
        let im = ChatModel.shared.im
        im.setPinnedItem(item(1, t))
        im.setPinnedItem(item(3, t + 1))
        im.setPinnedItem(item(2, t))
        im.setPinnedItem(item(4, t))
        XCTAssertEqual(im.pinnedItems.map(\.id), [3, 4, 2, 1])
        im.setPinnedItem(item(1, t + 2))
        XCTAssertEqual(im.pinnedItems.map(\.id), [1, 3, 4, 2])
        im.setPinnedItem(item(4, nil))
        im.setPinnedItem(item(5, nil))
        XCTAssertEqual(im.pinnedItems.map(\.id), [1, 3, 2])
    }

    @MainActor
    func testCommandsSendItemIdsAndDecodeResponses() async throws {
        let commands = try XCTUnwrap((try fixtureJSON("pins/commands") as? [String: [String: Any]])?["commands"])
        sendSimpleXCmdStr = { [unowned self] cmd, _, _ in
            self.sent.append(cmd)
            guard let response = commands[cmd] else { return nil }
            return try? JSONSerialization.data(withJSONObject: singleFieldJSON(response))
        }
        let pinnedItems = try await apiPinChatItems(type: .group, id: 1, scope: nil, itemIds: [22], pin: true)
        XCTAssertEqual(sent.last, "/_pin #1 22 on")
        XCTAssertEqual(pinnedItems.map(\.chatItem.text), ["agenda"])
        XCTAssertNotNil(pinnedItems.first?.chatItem.meta.pinnedAt)
        let listed = try await apiGetPinnedChatItems(type: .group, id: 1, scope: nil)
        XCTAssertEqual(sent.last, "/_get pinned #1")
        XCTAssertEqual(listed.map(\.id), [22])
    }

    private func pinnedItem(_ event: ChatEvent) throws -> AChatItem {
        let items: [AChatItem]? = if case let .chatItemsPinned(_, items) = event { items } else { nil }
        return try XCTUnwrap(items?.first, "not a pin event: \(event.responseType)")
    }

    @MainActor
    private func loadUnpinned(_ aci: AChatItem) {
        var item = aci.chatItem
        item.meta.pinnedAt = nil
        ChatModel.shared.im.reversedChatItems = [item]
    }

    @MainActor
    private func loadedItem(_ itemId: Int64) -> ChatItem? {
        ChatModel.shared.im.reversedChatItems.first { $0.id == itemId }
    }

    @MainActor
    private func loadedTexts() -> [String] {
        ChatModel.shared.im.reversedChatItems.reversed().map(\.text)
    }
}
