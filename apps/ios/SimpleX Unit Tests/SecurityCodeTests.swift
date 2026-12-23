import XCTest
@testable import SimpleX
@testable import SimpleXChat

final class SecurityCodeTests: RecordedAPITestCase {
    private let e2eVersion4 = e2eVersion4GroupDefault.get()

    @MainActor
    override func tearDown() async throws {
        e2eVersion4GroupDefault.set(e2eVersion4)
        try await super.tearDown()
    }

    @MainActor
    func testContactCodeUpgrade() async throws {
        try recorded("codes/contact-upgrade")
        let (_, _, codeUpgrade) = try await apiGetContactCode(2)
        XCTAssertTrue(codeUpgrade)
    }

    @MainActor
    func testContactCodeVersion4() async throws {
        try recorded("codes/contact-version4")
        let (_, _, codeUpgrade) = try await apiGetContactCode(2)
        XCTAssertFalse(codeUpgrade)
    }

    @MainActor
    func testMemberCodeUpgrade() async throws {
        try recorded("codes/member-upgrade")
        let (_, _, codeUpgrade) = try await apiGetGroupMemberCode(1, 2)
        XCTAssertTrue(codeUpgrade)
    }

    @MainActor
    func testUpgradeRenegotiates() async throws {
        try recorded("codes/contact-upgrade")
        let (contact, _, _) = try await apiGetContactCode(2)
        _ = await syncContactConnection(contact, force: true)
        try await assertRequested(["/_sync @2 force=on"])
    }

    @MainActor
    func testE2EVersion4Answered() async throws {
        try recorded("codes/e2e-version4")
        e2eVersion4GroupDefault.set(false)
        setE2EVersion4(true)
        XCTAssertEqual(requests(), [])
        XCTAssertNil(presented())
        XCTAssertTrue(e2eVersion4GroupDefault.get())
    }

    @MainActor
    func testE2EVersion4Unanswered() async throws {
        try recorded("codes/e2e-version4", unanswered: ["/_e2e_v4 on"])
        e2eVersion4GroupDefault.set(false)
        setE2EVersion4(true)
        try await assertRequested(["/_e2e_v4 on"])
        try await waitFor { self.presented() != nil }
        XCTAssertNotNil(presented())
        XCTAssertFalse(e2eVersion4GroupDefault.get())
    }
}
