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
    private var commands: [String: Any] = [:]
    private var unanswered: [String] = []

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
        commands = try XCTUnwrap((try fixtureJSON("database/start") as? [String: [String: Any]])?["commands"])
        sendSimpleXCmdStr = { [unowned self] cmd, _, _ in
            let key = cmd.hasPrefix("/_network ") ? "/_network NET_CFG" : cmd
            guard let response = self.commands[key] else { self.unanswered.append(key); return nil }
            return try? JSONSerialization.data(withJSONObject: singleFieldJSON(response))
        }
        recvSimpleXMsgData = { _, _ in nil }
    }

    @MainActor
    override func tearDown() async throws {
        ChatReceiver.shared.stop()
        try await Task.sleep(nanoseconds: 100_000_000)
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
        try SimpleX.startChat()
        XCTAssertEqual(unanswered, [])
        XCTAssertEqual(backupsExist(), [false, false])
        try await waitFor { !BadgeStore.shared.checkingPurchases }
    }

    @MainActor
    func testFailedStartKeepsBackups() {
        commands["/users"] = nil
        XCTAssertThrowsError(try SimpleX.startChat())
        XCTAssertEqual(unanswered, ["/users"])
        XCTAssertEqual(backupsExist(), [true, true])
    }

    @MainActor
    func testStartFromDatabaseViewDeletesBackups() {
        XCTAssertEqual(startFromDatabaseView(), true)
        XCTAssertEqual(unanswered, [])
        XCTAssertEqual(backupsExist(), [false, false])
    }

    @MainActor
    func testFailedStartFromDatabaseViewKeepsBackups() {
        commands["/_start main=on snd_files=on"] = nil
        XCTAssertEqual(startFromDatabaseView(), false)
        XCTAssertEqual(unanswered, ["/_start main=on snd_files=on"])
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
