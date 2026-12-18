import XCTest
import UIKit
@testable import SimpleX
@testable import SimpleXChat

private let termEnds = Date(timeIntervalSince1970: 1893456000)
private let expiresAt = Date(timeIntervalSince1970: 4070952000)
private let recordedTerms = NameTermsText(community: false, link: "TERMS_LINK", termsHash: "TERMS_HASH", text: "SimpleX general terms v1")

final class NamesTests: RecordedAPITestCase {
    @MainActor
    override func tearDown() async throws {
        NamesModel.shared.set(userId: 0, orders: [], wordsShown: false)
        NamesModel.shared.userId = nil
        try await super.tearDown()
    }

    @MainActor
    func testPrepaidCodeCheck() async throws {
        try recorded("names/code-prepaid")
        let checked = try await apiCheckNameCode(1, "NAME_CODE")
        XCTAssertEqual(checked, .prepaid(check: NameCodeCheck(codeShown: "SN8-CODE…SHOWN", minLength: 8, years: 2, state: .unused)))
    }

    @MainActor
    func testMoveCheck() async throws {
        try recorded("names/move-check")
        let checked = try await apiCheckNameCode(1, "NAME_KEY")
        XCTAssertEqual(checked, .owner(check: NameMoveCheck(codeShown: "SN-NAME…KEY", simplexDomain: "alicebakery.simplex", termEnds: termEnds, opens: .address, registrationId: "site-registration", terms: recordedTerms)))
        XCTAssertEqual(namesEditUrl("site-registration"), "https://simplex.domains/#/edit/site-registration")
    }

    @MainActor
    func testMoveCheckChannel() async throws {
        try recorded("names/move-check-channel")
        guard case let .owner(check) = try await apiCheckNameCode(1, "NAME_KEY") else { return XCTFail("not a name key") }
        guard case .channel = check.opens else { return XCTFail("opens \(check.opens)") }
    }

    @MainActor
    func testSearchAvailable() async throws {
        try recorded("names/search-available")
        let search = try await searchName(1, "alicebakery.simplex", .address)
        XCTAssertEqual(search, NameSearch(simplexDomain: "alicebakery.simplex", availability: .available(price: 10000, years: 2)))
    }

    @MainActor
    func testSearchOpensChat() async throws {
        try recorded("names/search-registered-own")
        let search = try await searchName(1, "alicebakery.simplex", .address)
        XCTAssertEqual(search, NameSearch(simplexDomain: "alicebakery.simplex", availability: .opensChat))
    }

    @MainActor
    func testSearchOpensChannel() async throws {
        try recorded("names/plan-own-not-shown")
        let channel = try await searchName(1, "team.simplex", .channel(groupId: 1))
        XCTAssertEqual(channel, NameSearch(simplexDomain: "team.simplex", availability: .opensChat))
        let other = try await searchName(1, "team.simplex", .channel(groupId: 2))
        XCTAssertEqual(other, NameSearch(simplexDomain: "team.simplex", availability: .registered))
        let address = try await searchName(1, "team.simplex", .address)
        XCTAssertEqual(address, NameSearch(simplexDomain: "team.simplex", availability: .opensChat))
    }

    @MainActor
    func testDraftOrder() async throws {
        try recorded("names/order-draft")
        let order = try await apiCreateNameOrder(1, "alicebakery.simplex", .address, "NAME_CODE")
        XCTAssertEqual(order.stage, .draft)
        XCTAssertEqual(order.kind, .code(codeShown: "SN8-CODE…SHOWN", minLength: 8, years: 2))
        XCTAssertEqual(order.terms, recordedTerms)
        XCTAssertEqual(order.termEnds, termEnds)
    }

    @MainActor
    func testStaleTermsRefused() async throws {
        try recorded("names/order-draft")
        do {
            _ = try await apiRegisterNameWithCode(1, 1, "0x" + String(repeating: "0", count: 64))
            XCTFail("registered with stale terms")
        } catch let error {
            XCTAssertEqual(nameErrorText(error), "The conditions changed. Search the name again.")
        }
    }

    @MainActor
    func testWalletOfOrder() async throws {
        try recorded("names/order-draft")
        let wallet = try await apiGetWallet(1)
        XCTAssertEqual(wallet, WalletInfo(accountIndexes: [1], nextAccountIndex: 2, wordsShown: false))
    }

    @MainActor
    func testOrderingOrder() async throws {
        try recorded("names/order-ordering")
        await loadNameOrders(User.sampleData)
        let order = try XCTUnwrap(NamesModel.shared.orders.first)
        XCTAssertEqual(order.stage, .placed(registrationId: "REGISTRATION_ID", registration: .ordering))
        XCTAssertTrue(order.active)
        XCTAssertEqual(NamesModel.shared.current, order)
        XCTAssertNil(NamesModel.shared.ended)
    }

    @MainActor
    func testRegisteredOrder() async throws {
        try recorded("names/order-registered")
        await loadNameOrders(User.sampleData)
        let order = try XCTUnwrap(NamesModel.shared.orders.first)
        XCTAssertEqual(order.registration, .registered(expiresAt: expiresAt, shownOn: .this))
        XCTAssertFalse(order.active)
        XCTAssertEqual(NamesModel.shared.ended, order)
    }

    @MainActor
    func testBrowserOrder() async throws {
        try recorded("names/order-browser")
        let draft = try await apiCreateNameOrder(1, "alicebakery.simplex", .address, nil)
        XCTAssertEqual(draft.kind, .paid(price: 10000, years: 2))
        let r = try await apiPayNameInBrowser(1, 1, "TERMS_HASH")
        XCTAssertEqual(r.nameOrder.stage, .browser(linkExpiresAt: expiresAt))
        XCTAssertTrue(r.nameOrder.active)
        XCTAssertEqual(namesPageUrl(r.browserOrder), "https://simplex.domains/#/pay?app=true&order=browserOrder")
    }

    @MainActor
    func testOtherOwner() async throws {
        try recorded("names/order-other-owner")
        await loadNameOrders(User.sampleData)
        let order = try XCTUnwrap(NamesModel.shared.orders.first)
        XCTAssertEqual(order.stage, .refused(reference: "REGISTRATION_ID", refusal: "owned_by_other"))
        XCTAssertFalse(order.active)
        XCTAssertEqual(nameRefusalText("owned_by_other"), "The name is registered, and the name lookup gives it another owner.")
    }

    @MainActor
    func testSignAgain() async throws {
        try recorded("names/order-sign-again")
        await loadNameOrders(User.sampleData)
        let newTerms = NameTermsText(community: false, link: "NEW_TERMS_LINK", termsHash: "NEW_TERMS_HASH", text: "SimpleX general terms v2")
        XCTAssertEqual(NamesModel.shared.orders.first?.registration, .signAgain(terms: newTerms))
        XCTAssertEqual(NamesModel.shared.orders.first?.active, true)
    }

    @MainActor
    func testChannelOrder() async throws {
        try recorded("names/channel-order-draft")
        let order = try await apiCreateNameOrder(1, "alicebakery.simplex", .channel(groupId: 1), "NAME_CODE")
        XCTAssertEqual(order.opens, .channel(groupId: 1))
        XCTAssertEqual(order.stage, .draft)
        try recorded("names/channel-order-registered")
        await loadNameOrders(User.sampleData)
        XCTAssertEqual(NamesModel.shared.orders.first?.registration, .registered(expiresAt: expiresAt, shownOn: .this))
        XCTAssertEqual(NamesModel.shared.orders.first?.shownElsewhere, false)
    }

    @MainActor
    func testRemovedNameShownElsewhere() async throws {
        try recorded("names/order-removed")
        await loadNameOrders(User.sampleData)
        XCTAssertEqual(NamesModel.shared.orders.first?.shownElsewhere, true)
    }

    @MainActor
    func testMoveName() async throws {
        try recorded("names/move-released")
        let order = try await apiMoveName(1, "NAME_KEY", "TERMS_HASH")
        XCTAssertEqual(order.simplexDomain, "alicebakery.simplex")
        XCTAssertEqual(order.kind, .moved(codeShown: "SN-NAME…KEY"))
        XCTAssertEqual(order.stage, .moving(progress: .released))
        XCTAssertTrue(order.active)
    }

    @MainActor
    func testMovingOrders() async throws {
        try recorded("names/move-moving")
        await loadNameOrders(User.sampleData)
        XCTAssertEqual(NamesModel.shared.orders.first?.stage, .moving(progress: .moving))
        try recorded("names/move-moved")
        await loadNameOrders(User.sampleData)
        XCTAssertEqual(NamesModel.shared.orders.first?.stage, .moving(progress: .moved))
        try recorded("names/move-registered")
        await loadNameOrders(User.sampleData)
        let moved = try XCTUnwrap(NamesModel.shared.orders.first)
        XCTAssertEqual(moved.stage, .placed(registrationId: "site-registration", registration: .registered(expiresAt: expiresAt, shownOn: .this)))
        XCTAssertFalse(moved.active)
    }

    @MainActor
    func testOrderTakenEvent() async throws {
        try recorded("names/order-ordering")
        await loadNameOrders(User.sampleData)
        let events = try XCTUnwrap(try fixtureJSON("names/order-taken-code") as? [Any])
        for event in events {
            let r: APIResult<ChatEvent> = decodeAPIResult(try JSONSerialization.data(withJSONObject: singleFieldJSON(event)))
            if case let .result(evt) = r { await processReceivedMsg(evt) }
        }
        let order = try XCTUnwrap(NamesModel.shared.orders.first)
        XCTAssertEqual(order.registration, .taken)
        XCTAssertFalse(order.active)
        XCTAssertNil(NamesModel.shared.current)
    }

    func testUnknownCodeState() throws {
        let check = try jsonDecoder.decode(NameCodeCheck.self, from: Data(#"{"codeShown": "SN8-CODE…SHOWN", "minLength": 8, "years": 2, "state": "frozen"}"#.utf8))
        XCTAssertEqual(check.state, .unknown("frozen"))
    }

    func testWordsCopiedPrivately() {
        copyWordsPrivately(["abandon", "ability", "able"])
        XCTAssertEqual(UIPasteboard.general.string, "abandon ability able")
        UIPasteboard.general.items = []
    }
}
