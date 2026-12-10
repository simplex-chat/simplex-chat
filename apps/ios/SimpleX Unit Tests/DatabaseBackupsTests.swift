import XCTest
import SwiftUI
@testable import SimpleX
@testable import SimpleXChat

final class DatabaseBackupsTests: RecordedAPITestCase {
    private let recvMsg = recvSimpleXMsgData
    private let backups = ["_chat.db.bak", "_agent.db.bak"].map { getAppDatabasePath().path + $0 }
    private var users: [UserInfo] = []
    private var chatRunning: Bool?
    private var chatLastStart = Date.distantPast
    private var appState = AppState.active

    @MainActor
    override func setUp() async throws {
        try await super.setUp()
        ChatModel.shared.currentUser = nil
        users = ChatModel.shared.users
        chatRunning = ChatModel.shared.chatRunning
        chatLastStart = chatLastStartGroupDefault.get()
        appState = AppChatState.shared.value
        for path in backups {
            XCTAssertTrue(FileManager.default.createFile(atPath: path, contents: Data("backup".utf8)))
        }
        recvSimpleXMsgData = { _, _ in nil }
    }

    @MainActor
    override func tearDown() async throws {
        let receiveLoop = ChatReceiver.shared.receiveLoop
        ChatReceiver.shared.stop()
        await receiveLoop?.value
        recvSimpleXMsgData = recvMsg
        ChatModel.shared.users = users
        ChatModel.shared.chatRunning = chatRunning
        chatLastStartGroupDefault.set(chatLastStart)
        AppChatState.shared.set(appState)
        for path in backups {
            try? FileManager.default.removeItem(atPath: path)
        }
        try await super.tearDown()
    }

    @MainActor
    func testStartDeletesBackups() async throws {
        try recorded("database/start", recordedKey: netCfgPlaceholder)
        try SimpleX.startChat()
        XCTAssertEqual(backupsExist(), [false, false])
        try await waitFor { !BadgeStore.shared.checkingPurchases }
    }

    @MainActor
    func testFailedStartKeepsBackups() async throws {
        try recorded("database/start", recordedKey: netCfgPlaceholder, unanswered: ["/users"])
        XCTAssertThrowsError(try SimpleX.startChat())
        try await assertRequested(["/users"])
        XCTAssertEqual(backupsExist(), [true, true])
    }

    @MainActor
    func testStartFromDatabaseViewDeletesBackups() throws {
        try recorded("database/start")
        XCTAssertEqual(startFromDatabaseView(), true)
        XCTAssertEqual(backupsExist(), [false, false])
    }

    @MainActor
    func testFailedStartFromDatabaseViewKeepsBackups() async throws {
        try recorded("database/start", unanswered: ["/_start main=on snd_files=on"])
        XCTAssertEqual(startFromDatabaseView(), false)
        try await assertRequested(["/_start main=on snd_files=on"])
        XCTAssertEqual(backupsExist(), [true, true])
    }

    @MainActor
    private func startFromDatabaseView() -> Bool? {
        var runChat: Bool?
        DatabaseView.startChat(Binding(get: { runChat ?? false }, set: { runChat = $0 }), .constant(false))
        return runChat
    }

    private func backupsExist() -> [Bool] {
        backups.map { FileManager.default.fileExists(atPath: $0) }
    }
}

private func netCfgPlaceholder(_ cmd: String) -> String {
    cmd.hasPrefix("/_network ") ? "/_network NET_CFG" : cmd
}
