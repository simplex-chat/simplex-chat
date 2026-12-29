import XCTest
import SwiftUI
import UIKit
import UserNotifications
@testable import SimpleX
@testable import SimpleXChat

final class ChatPositionTests: XCTestCase {
    private let ntfManager = NtfManager.shared
    private var window: UIWindow?
    private var scrollView: TrackedScrollView!
    private var lastFillerId: Int64 = 10_000
    private var extended: Set<Int64>? = nil

    @MainActor
    override func setUp() async throws {
        NtfManager.shared = RecordingNtfManager { _ in }
        ChatModel.shared.currentUser = User.sampleData
        ChatModel.shared.users = [UserInfo(user: User.sampleData, unreadCount: 0)]
    }

    @MainActor
    override func tearDown() async throws {
        window?.isHidden = true
        window?.rootViewController = nil
        window = nil
        for chat in ChatModel.shared.chats { ChatModel.shared.removeChat(chat.id) }
        ChatModel.shared.im.reversedChatItems = []
        ChatModel.shared.im.itemAdded = false
        ChatModel.shared.im.chatState.clear()
        ChatModel.shared.chatId = nil
        ChatModel.shared.currentUser = nil
        ChatModel.shared.users = []
        NtfManager.shared = ntfManager
        UNUserNotificationCenter.current().delegate = ntfManager
    }

    @MainActor
    func testFloatingDateAfterQuickReturnAndNormalScroll() async throws {
        let im = ChatModel.shared.im
        let model = FloatingButtonModel(im: im)
        let state = EndlessScrollView<MergedItem>.ListState()
        let old = Date(timeIntervalSince1970: 1700000000)
        im.reversedChatItems = (1...6).reversed().map { id in
            ChatItem.getSample(Int64(id), .groupRcv(groupMember: GroupMember.sampleData), old, "history", .rcvRead)
        }
        state.items = MergedItems.create(im, []).items
        guard state.items.count >= 4 else { return XCTFail("Expected four rows") }
        @MainActor func show(_ index: Int) {
            state.firstVisibleItemIndex = index
            state.visibleItems = [index, index + 1].map {
                .init(index: $0, item: state.items[$0], view: UIView(), offset: 0)
            }
            model.updateOnListChange(state)
        }
        show(2)
        try await Task.sleep(nanoseconds: 80_000_000)
        show(0)
        try await Task.sleep(nanoseconds: 500_000_000)
        show(0)
        try await Task.sleep(nanoseconds: 100_000_000)
        XCTAssertEqual(model.date, Calendar.current.startOfDay(for: old))
        XCTAssertFalse(model.isDateVisible, "Date appeared on a subsequent layout at the latest message")
        try await Task.sleep(nanoseconds: 1_200_000_000)
        show(2)
        try await Task.sleep(nanoseconds: 500_000_000)
        show(2)
        try await Task.sleep(nanoseconds: 100_000_000)
        XCTAssertFalse(model.isNearBottom)
        XCTAssertTrue(model.isDateVisible, "Date should appear when scrolling in history")
        try await Task.sleep(nanoseconds: 1_200_000_000)
        XCTAssertFalse(model.isDateVisible, "Date should hide once scrolling stops")
    }

    @MainActor
    func testReturningToBottomCancelsPendingFloatingButtonChange() async throws {
        let model = FloatingButtonModel(im: ChatModel.shared.im)
        let state = EndlessScrollView<MergedItem>.ListState()
        state.firstVisibleItemIndex = 2
        model.updateOnListChange(state)
        state.firstVisibleItemIndex = 0
        model.updateOnListChange(state)
        try await Task.sleep(nanoseconds: 500_000_000)
        XCTAssertTrue(model.isNearBottom)
        XCTAssertFalse(model.isDateVisible)
    }

    @MainActor
    func testNewRowBelowKeepsTheScreen() async throws {
        let events = try recordedEvents("priority/high")
        try await openChat(events[0])
        try await scrollUp()
        let top = try topRow(), y0 = try y(top)
        try await receive(events[0])
        XCTAssertEqual(try y(top), y0, accuracy: 0.5)
    }

    @MainActor
    func testRowReceivedUnderLiveDummyKeepsTheScreen() async throws {
        let events = try recordedEvents("priority/high")
        try await openChat(events[0])
        try await scrollUp()
        _ = ChatModel.shared.addLiveDummy(try chatInfo(events[0]))
        try await update()
        let top = try topRow(), y0 = try y(top)
        try await receive(events[0])
        XCTAssertEqual(try y(top), y0, accuracy: 0.5)
    }

    @MainActor
    func testLowestRowGrowingKeepsTheScreen() async throws {
        let events = try recordedEvents("updates/group-live")
        try await openChat(events[0])
        try await receive(events[0], events[1])
        try await addNewerFillers()
        let live = try newItemId(events[0])
        try await place(live, at: listBottom - 20)
        XCTAssertGreaterThan(try height(live), scrollView.insetBottom + 20)
        let top = try topRow(), y0 = try y(top)
        try await receive(events[2])
        XCTAssertEqual(try y(top), y0, accuracy: 0.5)
    }

    @MainActor
    func testRowOnTheScreenGrowingMovesOnlyTheRowsBelowIt() async throws {
        let events = try recordedEvents("updates/group-live")
        try await openChat(events[0])
        try await receive(events[0])
        try await addNewerFillers()
        let live = try newItemId(events[0])
        try await place(live, at: scrollView.insetTop + 40)
        let top = try topRow(), y0 = try y(top)
        XCTAssertNotEqual(top, live)
        try await receive(events[1])
        XCTAssertEqual(try y(top), y0, accuracy: 0.5)
        XCTAssertEqual(try y(live), scrollView.insetTop + 40, accuracy: 0.5)
    }

    @MainActor
    func testTopRowGrowingKeepsItsUpperEdge() async throws {
        let events = try recordedEvents("updates/group-live")
        try await openChat(events[0])
        try await receive(events[0])
        try await addNewerFillers(20)
        let live = try newItemId(events[0])
        try await place(live, at: scrollView.insetTop - 10)
        XCTAssertEqual(try topRow(), live)
        try await receive(events[1])
        XCTAssertEqual(try y(live), scrollView.insetTop - 10, accuracy: 0.5)
    }

    @MainActor
    func testRowTallerThanTheListGrowingKeepsItsUpperEdge() async throws {
        let events = try recordedEvents("updates/group-live")
        try await openChat(events[0])
        try await receive(events[0], events[1], events[2])
        try await addNewerFillers()
        let live = try newItemId(events[0])
        try await place(live, at: scrollView.insetTop - 50)
        XCTAssertGreaterThan(try y(live) + height(live), scrollView.bounds.height)
        try await receive(events[4])
        XCTAssertEqual(try y(live), scrollView.insetTop - 50, accuracy: 0.5)
    }

    @MainActor
    func testRowWithinTheTopInsetGrowingKeepsTheScreen() async throws {
        let events = try recordedEvents("updates/group-live")
        try await openChat(events[0])
        try await receive(events[0])
        try await addNewerFillers(20)
        let live = try newItemId(events[0])
        try await place(live, at: 0)
        XCTAssertNotEqual(try topRow(), live)
        let top = try topRow(), y0 = try y(top)
        try await receive(events[1])
        XCTAssertEqual(try y(top), y0, accuracy: 0.5)
    }

    @MainActor
    func testRowBelowMovedAsNewKeepsTheScreen() async throws {
        let events = try recordedEvents("updates/group-as-new")
        try await openChat(events[0])
        try await receive(events[0], events[1])
        try await addNewerFillers()
        let status = try newItemId(events[0])
        try await place(try rowId(at: try index(of: status) + 7), at: scrollView.insetTop)
        XCTAssertGreaterThan(try y(status), listBottom)
        let top = try topRow(), y0 = try y(top)
        try await receive(events[2])
        XCTAssertEqual(try y(top), y0, accuracy: 0.5)
    }

    @MainActor
    func testLowestVisibleRowMovedAsNewKeepsTheScreen() async throws {
        let events = try recordedEvents("updates/group-as-new")
        try await openChat(events[0])
        try await receive(events[0], events[1])
        try await addNewerFillers()
        let status = try newItemId(events[0])
        try await place(status, at: listBottom - 10)
        let top = try topRow(), y0 = try y(top)
        try await receive(events[2])
        XCTAssertEqual(try y(top), y0, accuracy: 0.5)
    }

    @MainActor
    func testTopRowMovedAsNewGivesItsUpperEdgeToTheNextRow() async throws {
        let events = try recordedEvents("updates/group-as-new")
        try await openChat(events[0])
        try await receive(events[0], events[1])
        try await addNewerFillers()
        let status = try newItemId(events[0])
        let hi = try newItemId(events[1])
        try await place(status, at: scrollView.insetTop - 10)
        XCTAssertEqual(try topRow(), status)
        try await receive(events[2])
        XCTAssertEqual(try y(hi), scrollView.insetTop - 10, accuracy: 0.5)
    }

    @MainActor
    func testTopRowRemovedGivesItsUpperEdgeToTheNextRow() async throws {
        let events = try recordedEvents("updates/group-as-new")
        try await openChat(events[0])
        try await receive(events[0], events[1])
        try await addNewerFillers()
        let status = try XCTUnwrap(newItem(events[0]))
        let hi = try newItemId(events[1])
        try await place(status.id, at: scrollView.insetTop - 10)
        XCTAssertEqual(try topRow(), status.id)
        ChatModel.shared.removeChatItem(try chatInfo(events[0]), status)
        try await update()
        XCTAssertEqual(try y(hi), scrollView.insetTop - 10, accuracy: 0.5)
    }

    @MainActor
    func testTallTopRowRemovedGivesTheTopOfTheBoundsToTheNextRow() async throws {
        let events = try recordedEvents("updates/group-live")
        try await openChat(events[0])
        try await receive(events[0], events[1], events[2])
        try await addNewerFillers()
        let live = try XCTUnwrap(newItem(events[0]))
        let next = try rowId(at: try index(of: live.id) - 1)
        try await place(live.id, at: scrollView.insetTop)
        try await place(live.id, at: scrollView.bounds.height / 2 - height(live.id))
        XCTAssertEqual(try topRow(), live.id)
        XCTAssertGreaterThan(try -y(live.id), try height(next))
        ChatModel.shared.removeChatItem(try chatInfo(events[0]), live)
        try await update()
        XCTAssertEqual(try y(next), 0, accuracy: 0.5)
    }

    @MainActor
    func testTallTopRowShrinkingAboveTheBoundsGivesTheTopOfTheBoundsToTheNextRow() async throws {
        let events = try recordedEvents("updates/group-live")
        try await openChat(events[0])
        try await receive(events[0], events[1], events[2])
        try await addNewerFillers()
        let live = try XCTUnwrap(newItem(events[0]))
        let next = try rowId(at: try index(of: live.id) - 1)
        try await place(live.id, at: scrollView.insetTop)
        try await place(live.id, at: scrollView.bounds.height / 2 - height(live.id))
        XCTAssertEqual(try topRow(), live.id)
        XCTAssertGreaterThan(try -y(live.id), try height(next))
        ChatModel.shared.updateChatItem(try chatInfo(events[0]), live)
        try await update()
        XCTAssertEqual(try y(next), 0, accuracy: 0.5)
    }

    @MainActor
    func testUpdateDuringAnimatedScrollToQuotedRowEndsWithTheRowAtTheTop() async throws {
        let events = try recordedEvents("updates/group-live")
        try await openChat(events[0])
        try await receive(events[0])
        try await addNewerFillers()
        try await scrollUp()
        let quoted = try rowId(at: scrollView.listState.items.count - 6)
        let quotedIndex = try index(of: quoted)
        let view: EndlessScrollView<MergedItem> = scrollView
        let scroll = Task { await view.scrollToItemAnimated(quotedIndex) }
        await Task.yield()
        try await receive(events[1])
        await scroll.value
        try await settle()
        XCTAssertEqual(try y(quoted), scrollView.insetTop, accuracy: 0.5)
    }

    @MainActor
    func testNewRowsAtTheBottomAreFollowed() async throws {
        let events = try recordedEvents("priority/high")
        try await openChat(events[0])
        for event in events {
            try await receive(event)
            XCTAssertEqual(try bottom(newItemId(event)), listBottom, accuracy: 0.5)
        }
    }

    @MainActor
    func testRowMovedAsNewAtTheBottomIsFollowed() async throws {
        let events = try recordedEvents("updates/group-as-new")
        try await openChat(events[0])
        try await receive(events[0], events[1])
        try await receive(events[2])
        XCTAssertEqual(try bottom(newItemId(events[0])), listBottom, accuracy: 0.5)
    }

    @MainActor
    func testThreeNewRowsAtOnceAreFollowed() async throws {
        let events = try recordedEvents("updates/group-live")
        try await openChat(events[0])
        let (cInfo, sent) = try sentItem()
        await processReceivedMsg(events[0])
        await processReceivedMsg(events[3])
        ChatModel.shared.addChatItem(cInfo, sent)
        try await update()
        XCTAssertEqual(try bottom(sent.id), listBottom, accuracy: 0.5)
    }

    @MainActor
    func testLiveUpdatesAtTheBottomAreFollowed() async throws {
        let events = try recordedEvents("updates/group-live")
        try await openChat(events[0])
        try await receive(events[0])
        let live = try newItemId(events[0])
        for event in events[1...2] {
            try await receive(event)
            XCTAssertEqual(try bottom(live), listBottom, accuracy: 0.5)
        }
        try await receive(events[3], events[4])
        XCTAssertEqual(try bottom(newItemId(events[3])), listBottom, accuracy: 0.5)
    }

    @MainActor
    func testLiveUpdateBeforeTheScrollToTheBottomEndsIsFollowed() async throws {
        let events = try recordedEvents("updates/group-live")
        try await openChat(events[0])
        await processReceivedMsg(events[0])
        applyItems()
        try await Task.sleep(nanoseconds: 100_000_000)
        await processReceivedMsg(events[1])
        applyItems()
        try await settle()
        XCTAssertEqual(try bottom(newItemId(events[0])), listBottom, accuracy: 0.5)
    }

    @MainActor
    func testSentRowWhileScrolledUpScrollsBy34() async throws {
        let events = try recordedEvents("updates/group-live")
        try await openChat(events[0])
        try await scrollUp()
        let top = try topRow(), y0 = try y(top)
        let (cInfo, sent) = try sentItem()
        ChatModel.shared.addChatItem(cInfo, sent)
        try await update()
        XCTAssertEqual(try y(top), y0 - 34, accuracy: 0.5)
    }

    @MainActor
    func testSentRowAtTheBottomIsFollowed() async throws {
        let events = try recordedEvents("updates/group-live")
        try await openChat(events[0])
        let (cInfo, sent) = try sentItem()
        ChatModel.shared.addChatItem(cInfo, sent)
        try await update()
        XCTAssertEqual(try bottom(sent.id), listBottom, accuracy: 0.5)
    }

    @MainActor
    func testNewestRowReadMoreKeepsItsTop() async throws {
        let events = try recordedEvents("updates/group-read-more")
        extended = []
        try await openChat(events[0])
        try await receive(events[0])
        let long = try newItemId(events[0])
        try await place(long, at: scrollView.insetTop + 20)
        XCTAssertEqual(scrollView.listState.firstVisibleItemIndex, 0)
        try await readMore(long)
        XCTAssertEqual(try y(long), scrollView.insetTop + 20, accuracy: 0.5)
    }

    @MainActor
    func testLowestVisibleRowReadMoreKeepsItsTop() async throws {
        let events = try recordedEvents("updates/group-read-more")
        extended = []
        try await openChat(events[0])
        try await receive(events[0])
        try await addNewerFillers()
        let long = try newItemId(events[0])
        try await place(long, at: scrollView.insetTop + 20)
        XCTAssertEqual(scrollView.listState.firstVisibleItemId as? Int64, long)
        let height0 = try height(long)
        try await readMore(long)
        XCTAssertEqual(try y(long), scrollView.insetTop + 20, accuracy: 0.5)
        XCTAssertGreaterThan(try height(long), height0)
    }

    @MainActor
    func testRowAboveTheLowestReadMoreKeepsItsTop() async throws {
        let events = try recordedEvents("updates/group-read-more")
        extended = []
        try await openChat(events[0])
        try await receive(events[2])
        try await addNewerFillers()
        let silent = try newItemId(events[2])
        try await place(silent, at: scrollView.insetTop + 20)
        XCTAssertNotEqual(scrollView.listState.firstVisibleItemId as? Int64, silent)
        try await readMore(silent)
        XCTAssertEqual(try y(silent), scrollView.insetTop + 20, accuracy: 0.5)
    }

    @MainActor
    func testOldestRowReadMoreKeepsItsTop() async throws {
        let events = try recordedEvents("updates/group-read-more")
        extended = []
        try await openChat(events[0])
        let long = try XCTUnwrap(newItem(events[0]))
        ChatModel.shared.im.reversedChatItems = fillers(3) + [long]
        try await update()
        scrollView.scrollToItem(try index(of: long.id))
        try await settle()
        XCTAssertEqual(try index(of: long.id), scrollView.listState.items.count - 1)
        let top = try y(long.id)
        try await readMore(long.id)
        XCTAssertEqual(try y(long.id), top, accuracy: 0.5)
    }

    @MainActor
    private func openChat(_ event: ChatEvent) async throws {
        try listChat(event)
        ChatModel.shared.chatId = try chatInfo(event).id
        ChatModel.shared.im.reversedChatItems = fillers(30)
        let windowScene = try XCTUnwrap(UIApplication.shared.connectedScenes.compactMap { $0 as? UIWindowScene }.first)
        let scrollView = TrackedScrollView(frame: .zero)
        let host = UIHostingController(rootView: ScrollRepresentable(scrollView: scrollView) { [unowned self] (_: Int, item: MergedItem) in
            Text(self.rowText(item.newest().item))
        })
        if #available(iOS 16.4, *) {
            host.safeAreaRegions = []
        }
        let window = UIWindow(windowScene: windowScene)
        window.rootViewController = host
        window.frame = CGRect(x: 0, y: 0, width: 390, height: 300)
        window.isHidden = false
        self.window = window
        self.scrollView = scrollView
        try await settle()
        try await update()
    }

    private func rowText(_ ci: ChatItem) -> String {
        guard let extended, !extended.contains(ci.id) else { return ci.text }
        return ci.text.components(separatedBy: "\n").prefix(foldLimits(ci.meta).shownLines).joined(separator: "\n")
    }

    @MainActor
    private func readMore(_ id: Int64) async throws {
        extended?.insert(id)
        updateItemsKeepingTop(of: id, scrollView, MergedItems.create(ChatModel.shared.im, []).items)
        try await settle()
    }

    private func fillers(_ count: Int) -> [ChatItem] {
        (0..<count).map { _ in
            lastFillerId += 1
            return ChatItem.getSample(lastFillerId, .groupRcv(groupMember: GroupMember.sampleData), .now, "filler \(lastFillerId)", .rcvRead)
        }
    }

    @MainActor
    private func addNewerFillers(_ count: Int = 10) async throws {
        ChatModel.shared.im.reversedChatItems.insert(contentsOf: fillers(count), at: 0)
        try await update()
    }

    @MainActor
    private func receive(_ events: ChatEvent...) async throws {
        for event in events {
            await processReceivedMsg(event)
        }
        try await update()
    }

    @MainActor
    private func update() async throws {
        applyItems()
        try await settle()
    }

    @MainActor
    private func applyItems() {
        let im = ChatModel.shared.im
        updateItemsKeepingPosition(scrollView, MergedItems.create(im, []).items, itemAdded: im.itemAdded)
        if im.itemAdded {
            im.itemAdded = false
        }
    }

    @MainActor
    private func settle() async throws {
        try await Task.sleep(nanoseconds: 700_000_000)
        try await waitFor { !self.scrollView.animatingOffset && !self.scrollView.listState.isAnimatedScrolling }
    }

    @MainActor
    private func scrollUp() async throws {
        try await place(try rowId(at: 20), at: scrollView.insetTop)
        XCTAssertGreaterThan(scrollView.listState.firstVisibleItemIndex, 0)
    }

    @MainActor
    private func place(_ id: Int64, at top: CGFloat) async throws {
        scrollView.scrollToItem(try index(of: id))
        scrollView.contentOffset.y += try y(id) - top
        scrollView.setNeedsLayout()
        scrollView.layoutIfNeeded()
        try await settle()
        XCTAssertEqual(try y(id), top, accuracy: 0.5)
    }

    @MainActor
    private var listBottom: CGFloat {
        scrollView.bounds.height - scrollView.insetBottom
    }

    @MainActor
    private func index(of id: Int64) throws -> Int {
        try XCTUnwrap(scrollView.listState.items.firstIndex { $0.id == id }, "row \(id) is not in the list")
    }

    @MainActor
    private func rowId(at index: Int) throws -> Int64 {
        let items = scrollView.listState.items
        XCTAssertTrue(items.indices.contains(index), "row index \(index) of \(items.count)")
        return items[index].id
    }

    @MainActor
    private func row(_ id: Int64) throws -> UIView {
        try XCTUnwrap(scrollView.listState.visibleItems.first { $0.item.id == id }, "row \(id) is not laid out").view
    }

    @MainActor
    private func y(_ id: Int64) throws -> CGFloat {
        try row(id).frame.minY - scrollView.contentOffset.y
    }

    @MainActor
    private func bottom(_ id: Int64) throws -> CGFloat {
        try row(id).frame.maxY - scrollView.contentOffset.y
    }

    @MainActor
    private func height(_ id: Int64) throws -> CGFloat {
        try row(id).frame.height
    }

    @MainActor
    private func topRow() throws -> Int64 {
        let listTop = scrollView.contentOffset.y + scrollView.insetTop
        return try XCTUnwrap(scrollView.listState.visibleItems.last { $0.view.frame.maxY > listTop }, "no row on the screen").item.id
    }

    private func newItem(_ event: ChatEvent) -> ChatItem? {
        if case let .newChatItems(_, items) = event { items.first?.chatItem } else { nil }
    }

    private func newItemId(_ event: ChatEvent) throws -> Int64 {
        try XCTUnwrap(newItem(event), "not a new item: \(event.responseType)").id
    }

    private func sentItem() throws -> (ChatInfo, ChatItem) {
        let commands = try XCTUnwrap((try fixtureJSON("updates/group-live-sent") as? [String: [String: Any]])?["commands"])
        let response = try XCTUnwrap(commands["/_send #1 text Ship it"])
        let decoded: APIResult<ChatResponse1> = decodeAPIResult(try JSONSerialization.data(withJSONObject: singleFieldJSON(response)))
        let items: [AChatItem]? = if case let .result(.newChatItems(_, items)) = decoded { items } else { nil }
        let item = try XCTUnwrap(items?.first, "not new items: \(decoded.responseType)")
        return (item.chatInfo, item.chatItem)
    }
}

private final class TrackedScrollView: EndlessScrollView<MergedItem> {
    private(set) var animatingOffset = false

    override func setContentOffset(_ contentOffset: CGPoint, animated: Bool) {
        animatingOffset = animated && contentOffset != self.contentOffset
        super.setContentOffset(contentOffset, animated: animated)
    }

    @objc func scrollViewDidEndScrollingAnimation(_ scrollView: UIScrollView) {
        animatingOffset = false
    }
}
