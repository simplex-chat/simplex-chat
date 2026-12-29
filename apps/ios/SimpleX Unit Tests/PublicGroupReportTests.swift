import XCTest
@testable import SimpleX
@testable import SimpleXChat

final class PublicGroupReportTests: RecordedAPITestCase {
    @MainActor
    override func tearDown() async throws {
        PublicGroupReportModel.shared.reset()
        ChannelRelaysModel.shared.reset()
        try await super.tearDown()
    }

    @MainActor
    func testReportStatusesFollowTheRelay() async throws {
        try recorded("public-group-reports/report")
        let loaded = await apiGetPublicGroupReport(1)
        XCTAssertNil(try XCTUnwrap(loaded).1)
        let sent = await apiReportPublicGroup(1, reason: .spam, text: "test report")
        let (groupInfo, report) = try XCTUnwrap(sent)
        XCTAssertNotNil(groupInfo.publicGroupReportedAt)
        XCTAssertEqual(report.reason, .spam)
        XCTAssertEqual(report.text, "test report")
        XCTAssertEqual(report.relays.map(\.memberDeliveryStatus), [.new])
        PublicGroupReportModel.shared.set(groupId: groupInfo.groupId, report: report)
        for event in try recordedEvents("public-group-reports/report-updated") {
            await processReceivedMsg(event)
        }
        XCTAssertEqual(PublicGroupReportModel.shared.report?.relays.map(\.memberDeliveryStatus), [.rcvd(msgRcptStatus: .ok)])
        try recorded("public-group-reports/received")
        let reloaded = await apiGetPublicGroupReport(1)
        let received = try XCTUnwrap(reloaded?.1)
        XCTAssertEqual(received.relays.map(\.memberDeliveryStatus), [.rcvd(msgRcptStatus: .ok)])
        XCTAssertFalse(received.reportAgain)
    }

    @MainActor
    func testRelayNoticesUpdateTheRelayForOwners() async throws {
        let events = try recordedEvents("public-group-reports/relay-notices")
        let notices: [ChatItem] = events.compactMap {
            if case let .newChatItems(_, chatItems) = $0 { chatItems.first?.chatItem } else { nil }
        }
        XCTAssertEqual(notices.map(\.content.text), ["Delivery suspended", "Delivery resumed", "Notice: Test *notice*", "Relay notice"])
        XCTAssertTrue(notices.allSatisfy(\.isRelayNotice))
        XCTAssertTrue(notices.allSatisfy { !$0.isReport && $0.content.msgContent == nil && $0.meta.itemDeleted == nil && !$0.isDeletedContent && $0.mergeCategory == nil })
        XCTAssertNotNil(notices[2].formattedText)
        let updates = events.filter {
            if case .groupRelayUpdated = $0 { true } else { false }
        }
        XCTAssertEqual(updates.count, 2)
        guard case let .groupRelayUpdated(_, groupInfo, _, groupRelay) = updates[0] else {
            XCTFail("no groupRelayUpdated event")
            return
        }
        var relay = groupRelay
        relay.deliverySuspended = false
        ChannelRelaysModel.shared.set(groupId: groupInfo.groupId, groupRelays: [relay])
        await processReceivedMsg(updates[0])
        XCTAssertEqual(ChannelRelaysModel.shared.groupRelays.map(\.deliverySuspended), [true])
        await processReceivedMsg(updates[1])
        XCTAssertEqual(ChannelRelaysModel.shared.groupRelays.map(\.deliverySuspended), [false])
    }
}
