import XCTest
@testable import SimpleX
@testable import SimpleXChat

final class MemberRolesTests: XCTestCase {
    private let sendCmd = sendSimpleXCmdStr
    private let lock = NSLock()
    private var unrecorded: [String] = []

    @MainActor
    override func setUp() async throws {
        ChatModel.shared.currentUser = User.sampleData
        let commands = try XCTUnwrap((try fixtureJSON("members/unknown-roles") as? [String: [String: Any]])?["commands"])
        sendSimpleXCmdStr = { [unowned self] cmd, _, _ in
            guard let response = commands[cmd] else { self.unrecordedRequest(cmd); return nil }
            return try? JSONSerialization.data(withJSONObject: singleFieldJSON(response))
        }
    }

    @MainActor
    override func tearDown() async throws {
        for chat in ChatModel.shared.chats { ChatModel.shared.removeChat(chat.id) }
        ChatModel.shared.currentUser = nil
        sendSimpleXCmdStr = sendCmd
        XCTAssertEqual(locked { unrecorded }, [], "requests without recorded responses")
    }

    @MainActor
    func testGroupOfUnknownRoleIsListed() throws {
        ChatModel.shared.updateChats(try apiGetChats())
        guard case let .group(groupInfo, _)? = ChatModel.shared.getGroupChat(1)?.chatInfo else { return XCTFail("group not listed") }
        XCTAssertEqual(groupInfo.membership.memberRole.rawValue, "vip")
        XCTAssertEqual(groupInfo.membership.memberRole.text(isChannel: false), "vip")
    }

    @MainActor
    func testRoleChangesToUnknownRolesAreShown() async throws {
        let (chat, _) = try await apiGetChat(chatId: "#1", scope: nil, pagination: .last(count: 2))
        XCTAssertEqual(chat.chatItems.map(\.content.text), ["changed role of cath to vip", "changed your role to vip"])
    }

    @MainActor
    func testMembersOfUnknownRoleAreListed() async throws {
        let listed = await apiListMembers(1)
        let members = try XCTUnwrap(listed)
        XCTAssertEqual(members.map(\.displayName), ["alice", "cath"])
        XCTAssertEqual(members.map(\.memberRole.rawValue), ["owner", "vip"])
        XCTAssertEqual(members.map { $0.memberRole.text(isChannel: false) }, ["owner", "vip"])
        XCTAssertEqual(members.map(\.memberRole).sorted().map(\.rawValue), ["vip", "owner"])
    }

    func testMemberRoleDecoding() throws {
        let roles = ["relay", "observer", "author", "member", "moderator", "admin", "owner", "vip"]
        let decoded = try JSONDecoder().decode([GroupMemberRole].self, from: Data("[\"\(roles.joined(separator: "\",\""))\"]".utf8))
        XCTAssertEqual(decoded.map(\.rawValue), roles)
        XCTAssertEqual(decoded.last?.text(isChannel: false), "vip")
        XCTAssertEqual(decoded.sorted().map(\.rawValue), ["vip"] + roles.dropLast())
        let encoded = try JSONEncoder().encode(decoded)
        XCTAssertEqual(try JSONDecoder().decode([GroupMemberRole].self, from: encoded), decoded)
    }

    func testMemberRolesInCommands() {
        XCTAssertEqual(ChatCommand.apiAddMember(groupId: 1, contactId: 2, memberRole: .observer).cmdString, "/_add #1 2 observer")
        XCTAssertEqual(ChatCommand.apiCreateGroupLink(groupId: 1, memberRole: .unknown("vip")).cmdString, "/_create link #1 vip")
        XCTAssertEqual(ChatCommand.apiGroupLinkMemberRole(groupId: 1, memberRole: .member).cmdString, "/_set link role #1 member")
    }

    private func unrecordedRequest(_ request: String) {
        locked { unrecorded.append(request) }
    }

    private func locked<T>(_ f: () -> T) -> T {
        lock.lock()
        defer { lock.unlock() }
        return f()
    }
}
