import XCTest
import UserNotifications
@testable import SimpleXChat

final class ExtensionMigrationTests: XCTestCase {
    private let migrateInitKey = chatMigrateInitKey

    override func tearDown() {
        chatMigrateInitKey = migrateInitKey
        resetChatCtrl()
    }

    func testExtensionRefusesUpgrade() throws {
        let status = try refusedStart("migrations/upgrade")
        guard case .errorMigration(_, .upgrade) = status else { return XCTFail("upgrade refused expected: \(status)") }
        let ntf = NotificationService().createDBStatusNtf(status)
        XCTAssertEqual([ntf.title, ntf.body], ["Database upgrade required", "Open the app to upgrade the database."])
    }

    func testExtensionRefusesDowngrade() throws {
        let status = try refusedStart("migrations/downgrade")
        guard case .errorMigration(_, .downgrade) = status else { return XCTFail("downgrade refused expected: \(status)") }
        let ntf = NotificationService().createDBStatusNtf(status)
        XCTAssertEqual([ntf.title, ntf.body], ["Database downgrade required", "Open the app to downgrade the database."])
    }

    func testExtensionRefusesIncompatibleDatabase() throws {
        let status = try refusedStart("migrations/incompatible")
        guard case .errorMigration(_, .migrationError) = status else { return XCTFail("incompatible database expected: \(status)") }
        let ntf = NotificationService().createDBStatusNtf(status)
        XCTAssertEqual([ntf.title, ntf.body], ["Encrypted message: database migration error", ""])
    }

    func testExtensionStartsChatWithoutReadingPictureSizes() {
        let send = sendSimpleXCmdStr
        defer { sendSimpleXCmdStr = send }
        var sent: [String] = []
        sendSimpleXCmdStr = { cmd, _, _ in
            sent.append(cmd)
            return nil
        }
        XCTAssertThrowsError(try apiStartChat())
        XCTAssertEqual(sent, ["/_start main=off snd_files=off"])
    }

    private func refusedStart(_ fixture: String) throws -> DBMigrationResult {
        let refusal = try JSONSerialization.data(withJSONObject: singleFieldJSON(try fixtureJSON(fixture)))
        var requests: [(confirm: MigrationConfirmation, backgroundMode: Bool)] = []
        chatMigrateInitKey = { _, _, confirm, backgroundMode in
            requests.append((confirm, backgroundMode))
            return refusal
        }
        resetChatCtrl()
        let status = try XCTUnwrap(doStartChat())
        XCTAssertEqual(requests.map { $0.confirm }, [.error])
        XCTAssertEqual(requests.map { $0.backgroundMode }, [true])
        return status
    }
}
