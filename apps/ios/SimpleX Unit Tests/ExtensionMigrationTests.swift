import XCTest
@testable import SimpleXChat

final class ExtensionMigrationTests: XCTestCase {
    private let migrateInitKey = chatMigrateInitKey

    override func tearDown() {
        chatMigrateInitKey = migrateInitKey
        resetChatCtrl()
    }

    func testExtensionRefusesMigrations() throws {
        let refused = try JSONSerialization.data(withJSONObject: singleFieldJSON(try fixtureJSON("migrations/upgrade")))
        var requests: [(confirm: MigrationConfirmation, backgroundMode: Bool)] = []
        chatMigrateInitKey = { _, _, confirm, backgroundMode in
            requests.append((confirm, backgroundMode))
            return refused
        }
        resetChatCtrl()
        let status = doStartChat()
        XCTAssertEqual(requests.map { $0.confirm }, [.error])
        XCTAssertEqual(requests.map { $0.backgroundMode }, [true])
        guard case .errorMigration(_, .upgrade)? = status else { return XCTFail("refused migration expected: \(String(describing: status))") }
    }
}
