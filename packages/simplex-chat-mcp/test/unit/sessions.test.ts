import {execFileSync} from "child_process"
import {appendFileSync, existsSync, mkdirSync, mkdtempSync, readFileSync, realpathSync, rmSync, utimesSync, writeFileSync} from "fs"
import {tmpdir} from "os"
import {join} from "path"
import {CallToolResult} from "@modelcontextprotocol/server"
import {CEvt, ChatEvent, T} from "@simplex-chat/types"
import {api, core} from "simplex-chat"
import {Action} from "../../src/actions"
import {sessionCommands} from "../../src/control"
import {SessionFile, createDataFolder, readSessionFile, sessionFolder, writeSessionFile} from "../../src/files"
import {Hub, Session} from "../../src/hub"
import {createMainGroup} from "../../src/main-group"
import {Collected} from "../../src/messages"
import {AgentChange, AttachLine} from "../../src/protocol"
import * as tools from "../../src/tools"
import {User} from "../../src/user"
import {version} from "../../src/version"
import {FakeChat, contact, direct, event, fileItem, group, groupChat, item, member, signal, until, user} from "./fixtures"

const unknownCommand = "Unknown command."

const id1 = "11111111-1111-4111-8111-111111111111"
const id2 = "22222222-2222-4222-8222-222222222222"
const self = member(1, "Claude", T.GroupMemberRole.Owner, T.GroupMemberStatus.Creator)
const alice = member(3, "Alice", T.GroupMemberRole.Owner)
const bob = member(7, "Bob", T.GroupMemberRole.Member)
const invitedAlice = member(1003, "Alice", T.GroupMemberRole.Owner)
const noApprover = `The group of this session has no admin or owner to approve actions. Members of the Main group join it by /join N there; without members, run npx -y @simplex-chat/mcp@${version} link in a terminal.`
const commandsApproversOnly = "Only admins and owners of this group can send / commands."
const modeCard = "I want to run in mode host: Claude Code asks you before each of my actions, and they are performed without approval here."
const approverRights = "can send prompts to Claude and the group's commands, and approve tool use."
const senderRights = "can send prompts to Claude; the group's commands and approvals need the role admin or owner."
const aliceJoined = `Alice is an owner and ${approverRights}`
const joinRights = "They can join the group of any Claude Code session here, prompt Claude and approve its actions."

type HubConstructor = new (chat: unknown, user: T.User, root: string, expireHours: number, mainGroup: T.GroupInfo, mainName: string) => Hub

let root: string

beforeEach(() => {
  root = mkdtempSync(join(tmpdir(), "simplex-mcp-hub-"))
  jest.spyOn(process.stdout, "write").mockImplementation(() => true)
})

afterEach(() => {
  jest.restoreAllMocks()
  jest.useRealTimers()
  rmSync(root, {recursive: true, force: true})
})

async function hubWith(chat: FakeChat, mainMembers: T.GroupMember[] = [self, alice, bob], mainData: object = {simplexMcpMain: true}): Promise<Hub> {
  const main = group(10, "SimpleX MCP", self, {customData: mainData})
  chat.chats.set("#10", {chatInfo: groupChat(main), items: []})
  chat.members.set(10, mainMembers)
  const hub = new (Hub as unknown as HubConstructor)(chat.api(), user, root, 23, main, "SimpleX MCP")
  hub.machine = () => undefined
  hub.profileMs = 0
  hub.main.summaryMs = 0
  await hub.main.load()
  await hub.main.start()
  return hub
}

function stored(number: number, name: string): SessionFile {
  return {number, name, project: "/p/app", created: "2026-11-08T00:00:00.000Z"}
}

function openSession(hub: Hub, id: string, file: SessionFile): Promise<Session> {
  const folder = sessionFolder(root, id)
  createDataFolder(folder)
  writeSessionFile(folder, file)
  return hub.session(id, file)
}

async function withOwner(chat: FakeChat, session: Session): Promise<void> {
  chat.members.set(session.control.groupId, [self, invitedAlice])
  await session.control.load()
}

function ownedContact(contactId: number, name: string, owner: string, extra: object = {}): T.ChatInfo {
  return direct({...contact(contactId, name, {peerType: "bot"}), customData: {simplexMcpOwner: {session: owner}, ...extra}} as T.Contact)
}

function textOf(result: CallToolResult | undefined): string {
  return (result!.content[0] as {text: string}).text
}

function sentTo(chat: FakeChat, groupId: number): string[] {
  return chat.sent.filter(({chat: [, id]}) => id === groupId).map(({messages: [{msgContent}]}) => msgContent.text)
}

function mainMessage(text: string, sender: T.GroupMember): T.AChatItem {
  return event(groupChat(group(10, "SimpleX MCP", self)), item(900, text, {type: "groupRcv", groupMember: sender}))
}

async function listed(session: Session): Promise<string[]> {
  const {chats} = (await session.call("list", {}, signal().call))!.structuredContent as {chats: {chat: string}[]}
  return chats.map(({chat}) => chat)
}

describe("session groups", () => {
  it("are created at the session start, named by number and title, and the Main group's owners are invited through the Main group, without a record of the invitation", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "auth"))
    expect(session.displayName).toBe("1 · auth")
    expect(chat.newGroups).toEqual([
      {
        userId: 1,
        groupProfile: {
          displayName: "1 · auth",
          fullName: "",
          groupPreferences: {history: {enable: "on"}, directMessages: {enable: "off"}, commands: sessionCommands},
          chatLayout: "terminal",
        },
      },
    ])
    expect(chat.invitations).toEqual([{groupId: 20, viaGroupId: 10, groupMemberId: 3, memberRole: T.GroupMemberRole.Owner}])
    expect(chat.customData.filter(({chat: ref}) => ref === "#20").map(({customData}) => customData)).toEqual([{simplexMcpSession: {session: 1}}])
    expect(readSessionFile(sessionFolder(root, id1))).toMatchObject({number: 1, group: 20})
    expect(await hub.session(id1, {...stored(1, "auth"), group: 20})).toBe(session)
  })

  it("keep the fields the service wrote in the session file while the group was created", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const folder = sessionFolder(root, id1)
    createDataFolder(folder)
    writeSessionFile(folder, {...stored(1, "auth"), aliases: [id2]})
    await hub.session(id1, stored(1, "auth"))
    expect(readSessionFile(folder)).toEqual({...stored(1, "auth"), aliases: [id2], group: 20})
  })

  it("count approvals from admins and owners of the group and prompts from every member but User, whatever way they joined and whatever their role in the Main group", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "auth"))
    expect(await hub.join(bob, 1)).toBe(`Sent you an invitation to "1 · auth".`)
    const invitedBob = member(1007, "Bob", T.GroupMemberRole.Admin)
    const mallory = member(9, "Mallory", T.GroupMemberRole.Admin)
    const mia = member(12, "Mia", T.GroupMemberRole.Member)
    const max = member(13, "Max", T.GroupMemberRole.Moderator)
    const oscar = member(11, "Oscar", T.GroupMemberRole.Observer)
    hub.userContactId = 6
    const sessionUser = {...member(1006, "User"), memberContactId: 6}
    chat.members.set(20, [self, invitedAlice, invitedBob, mallory, mia, max, oscar, sessionUser])
    await session.control.load()
    const pending = {keyword: "pending", params: ""}
    for (const sender of [invitedAlice, invitedBob, mallory]) expect(await session.control.ownerCommand(sender, pending)).toBe("No pending actions.")
    for (const sender of [mia, max, oscar, sessionUser]) expect(await session.control.ownerCommand(sender, pending)).toBeUndefined()
    chat.members.set(10, [self, {...alice, memberRole: T.GroupMemberRole.Member}, {...bob, memberStatus: T.GroupMemberStatus.Left}])
    await hub.main.onEvent({type: "memberRole", groupInfo: group(10, "SimpleX MCP", self), byMember: bob, member: alice, fromRole: T.GroupMemberRole.Owner, toRole: T.GroupMemberRole.Member} as unknown as ChatEvent)
    expect(await session.control.ownerCommand(invitedAlice, pending)).toBe("No pending actions.")
    expect(await session.control.ownerCommand(invitedBob, pending)).toBe("No pending actions.")
    const lines: AttachLine[] = []
    session.onLine = line => lines.push(line)
    const sessionGroup = groupChat(group(20, "1 · auth"))
    session.onMessage(event(sessionGroup, item(41, "Run the tests", {type: "groupRcv", groupMember: sessionUser})))
    session.onMessage(event(sessionGroup, item(42, "Write the docs", {type: "groupRcv", groupMember: mallory})))
    session.onMessage(event(sessionGroup, item(43, "Fix the build", {type: "groupRcv", groupMember: invitedBob})))
    session.onMessage(event(sessionGroup, item(44, "Tag the release", {type: "groupRcv", groupMember: mia})))
    session.onMessage(event(sessionGroup, item(45, "Deploy", {type: "groupRcv", groupMember: max})))
    await until(() => lines.length === 4)
    expect(lines.map(line => line.prompt?.from)).toEqual(["Mallory", "Bob", "Mia", "Max"])
    chat.chats.set("@4", {chatInfo: ownedContact(4, "SimpleX Directory", id1), items: []})
    chat.members.set(20, [self, mia, max, oscar, sessionUser])
    await session.control.load()
    expect(textOf(await session.call("send", {chat: "@4", text: "hi"}, signal().call))).toBe(noApprover)
    chat.members.set(20, [self, mallory])
    await session.control.load()
    const {controller, call} = signal()
    const sending = session.call("send", {chat: "@4", text: "hi"}, call)
    await until(() => session.actions.pending().some(({tool}) => tool === "send"))
    controller.abort()
    expect(await sending).toBeUndefined()
  })

  it("switch a session to mode host only after an owner approves its card in the session's group", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "auth"))
    await withOwner(chat, session)
    session.requestMode("host")
    session.requestMode("host")
    await until(() => sentTo(chat, 20).length === 1)
    expect(sentTo(chat, 20)).toEqual([`${modeCard}\n/'approve 1' or /'reject 1'`])
    expect(session.actions.mode).toBe("requests")
    expect(session.busy()).toBe(false)
    expect(await session.control.ownerCommand(invitedAlice, {keyword: "approve", params: "1"})).toBeUndefined()
    await until(() => chat.updates.length === 1)
    expect(session.actions.mode).toBe("host")
    const savedMode = () => (chat.customData.filter(({chat: ref}) => ref === "#20").at(-1)!.customData as {simplexMcpSession: {mode?: string}}).simplexMcpSession.mode
    await until(() => savedMode() === "host")
    expect(readSessionFile(sessionFolder(root, id1))).not.toHaveProperty("mode")
    expect(chat.updates[0].text).toBe("I run in mode host: Claude Code asks you before each of my actions, and they are performed without approval here.\nApproved by Alice.")
    session.requestMode("requests")
    expect(session.actions.mode).toBe("requests")
    await until(() => savedMode() === "requests")
  })

  it("take the approved mode from the session group's data and not from the session's file", async () => {
    const chat = new FakeChat()
    const session = await openSession(await hubWith(chat), id1, {...stored(1, "auth"), mode: "host"} as SessionFile)
    expect(session.actions.mode).toBe("requests")
    const {groupInfo} = chat.chats.get("#20")!.chatInfo as T.ChatInfo.Group
    groupInfo.customData = {...groupInfo.customData, simplexMcpSession: {session: 1, mode: "host"}}
    const reopened = await (await hubWith(chat)).session(id1, readSessionFile(sessionFolder(root, id1))!)
    expect(reopened.actions.mode).toBe("host")
  })

  it("ask for mode host once an owner joins the group of a session that requested it before", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "auth"))
    session.requestMode("host")
    expect(session.actions.all()).toEqual([])
    chat.members.set(20, [self, invitedAlice])
    await hub["onEvent"]({type: "joinedGroupMember", groupInfo: group(20, "1 · auth"), member: invitedAlice} as unknown as ChatEvent)
    await until(() => sentTo(chat, 20).length === 2)
    expect(sentTo(chat, 20)).toEqual([aliceJoined, `${modeCard}\n/'approve 1' or /'reject 1'`])
    expect(await session.control.ownerCommand(invitedAlice, {keyword: "reject", params: "1"})).toBeUndefined()
    await hub["onEvent"]({type: "connectedToGroupMember", groupInfo: group(20, "1 · auth"), member: invitedAlice} as unknown as ChatEvent)
    await hub["controlEvents"]
    expect(sentTo(chat, 20)).toEqual([aliceJoined, `${modeCard}\n/'approve 1' or /'reject 1'`, aliceJoined])
    expect(session.actions.mode).toBe("requests")
  })

  it("ask for mode host once a member becomes the first admin of the group of a session that requested it before", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "auth"))
    const mia = member(12, "Mia", T.GroupMemberRole.Member)
    chat.members.set(20, [self, mia])
    await session.control.load()
    session.requestMode("host")
    expect(session.actions.all()).toEqual([])
    const admin = {...mia, memberRole: T.GroupMemberRole.Admin}
    chat.members.set(20, [self, admin])
    await hub["onEvent"]({type: "memberRole", groupInfo: group(20, "1 · auth"), byMember: invitedAlice, member: admin, fromRole: T.GroupMemberRole.Member, toRole: T.GroupMemberRole.Admin} as unknown as ChatEvent)
    await until(() => sentTo(chat, 20).length === 2)
    expect(sentTo(chat, 20)).toEqual([`Mia is an admin and ${approverRights} You can change role to observer to stop it: /'observer #20 12'`, `${modeCard}\n/'approve 1' or /'reject 1'`])
  })

  it("post the rights of each member who joins by the member's role, whatever way they joined, with the command that makes a sending member an observer, and nothing for User", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    await openSession(hub, id1, stored(1, "auth"))
    hub.userContactId = 6
    const sessionUser = {...member(1006, "User"), memberContactId: 6}
    const mallory = member(9, "Mallory", T.GroupMemberRole.Admin)
    const mia = member(12, "Mia", T.GroupMemberRole.Member)
    const max = member(13, "Max", T.GroupMemberRole.Moderator)
    const oscar = member(11, "Oscar", T.GroupMemberRole.Observer)
    chat.members.set(20, [self, sessionUser, invitedAlice, mallory, mia, max, oscar])
    const joined = (type: string, joiner: T.GroupMember): Promise<void> => hub["onEvent"]({type, groupInfo: group(20, "1 · auth"), member: joiner} as unknown as ChatEvent)
    await joined("joinedGroupMember", sessionUser)
    await joined("joinedGroupMember", invitedAlice)
    await joined("connectedToGroupMember", {...mallory, memberStatus: T.GroupMemberStatus.Intro_inv})
    await joined("joinedGroupMember", mia)
    await joined("connectedToGroupMember", max)
    await joined("joinedGroupMember", oscar)
    await hub["controlEvents"]
    expect(sentTo(chat, 20)).toEqual([
      aliceJoined,
      `Mallory is an admin and ${approverRights} You can change role to observer to stop it: /'observer #20 9'`,
      `Mia is a member and ${senderRights} You can change role to observer to stop it: /'observer #20 12'`,
      `Max is a moderator and ${senderRights} You can change role to observer to stop it: /'observer #20 13'`,
      "Oscar is an observer and can't send messages.",
    ])
  })

  it("post the rights of a member at each change of the member's role in the group, and nothing for User", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "auth"))
    hub.userContactId = 6
    const sessionUser = {...member(1006, "User"), memberContactId: 6}
    const mia = member(12, "Mia", T.GroupMemberRole.Admin)
    const dan = member(14, "Dan", T.GroupMemberRole.Observer)
    chat.members.set(20, [self, sessionUser, invitedAlice, mia, dan])
    await session.control.load()
    const changed = (changedMember: T.GroupMember, fromRole: T.GroupMemberRole): Promise<void> => hub["onEvent"]({type: "memberRole", groupInfo: group(20, "1 · auth"), byMember: invitedAlice, member: changedMember, fromRole, toRole: changedMember.memberRole} as unknown as ChatEvent)
    await changed(mia, T.GroupMemberRole.Member)
    await changed(dan, T.GroupMemberRole.Admin)
    await changed({...sessionUser, memberRole: T.GroupMemberRole.Observer}, T.GroupMemberRole.Member)
    await hub["controlEvents"]
    expect(sentTo(chat, 20)).toEqual([`Mia is an admin and ${approverRights} You can change role to observer to stop it: /'observer #20 12'`, "Dan is an observer and can't send messages."])
    expect(await session.control.ownerCommand(mia, {keyword: "pending", params: ""})).toBe("No pending actions.")
    expect(await session.control.ownerCommand(dan, {keyword: "pending", params: ""})).toBeUndefined()
  })

  it("keep both the new name and the new model in the group's profile when a rename and a model change of the session overlap", async () => {
    const chat = new FakeChat()
    const session = await openSession(await hubWith(chat), id1, stored(1, "auth"))
    await Promise.all([session.turn({id: id1, model: "claude-opus-5"}), session.rename("deploy")])
    const {groupInfo} = chat.chats.get("#20")!.chatInfo as T.ChatInfo.Group
    expect(groupInfo.groupProfile).toMatchObject({displayName: "1 · deploy", shortDescr: "claude-opus-5"})
  })

  it("keep the profile an owner changed, its preference for files and media and its layout included, but the description, which is the recap, at the next update of the model and at a rename, from the group's current profile", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "auth"))
    const {groupInfo} = chat.chats.get("#20")!.chatInfo as T.ChatInfo.Group
    const files = {enable: T.GroupFeatureEnabled.Off}
    const chatLayout = T.ChatLayout.Classic
    groupInfo.groupProfile = {...groupInfo.groupProfile, fullName: "Release work", description: "Old description", groupPreferences: {...groupInfo.groupProfile.groupPreferences, files}, chatLayout}
    await session.turn({id: id1, model: "claude-opus-5"})
    await session.rename("deploy")
    expect(chat.profiles.filter(({groupId}) => groupId === 20).map(({groupProfile}) => groupProfile)).toEqual([
      expect.objectContaining({shortDescr: "claude-opus-5", fullName: "Release work", description: undefined, groupPreferences: expect.objectContaining({files}), chatLayout}),
      expect.objectContaining({displayName: "1 · deploy", shortDescr: "claude-opus-5", fullName: "Release work", description: undefined, groupPreferences: expect.objectContaining({files}), chatLayout}),
    ])
  })

  it("make a member an observer by /observer #G ID, from a member whose role lets them change that member's role in SimpleX, and reply with the observer's rights; a member who left or has not joined yet is no member", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "auth"))
    const dan = member(12, "Dan", T.GroupMemberRole.Admin)
    const eve = member(13, "Eve", T.GroupMemberRole.Owner)
    const mallory = member(9, "Mallory", T.GroupMemberRole.Member)
    chat.members.set(20, [self, invitedAlice, dan, eve, mallory, member(14, "Fay", T.GroupMemberRole.Member, T.GroupMemberStatus.Left), member(15, "Gus", T.GroupMemberRole.Admin, T.GroupMemberStatus.Invited)])
    await session.control.load()
    const observer = (sender: T.GroupMember, params: string) => session.control.ownerCommand(sender, {keyword: "observer", params})
    expect(await observer(mallory, "#20 12")).toBeUndefined()
    expect(await observer(dan, "#20 13")).toBe("Your role does not let you change the role of Eve.")
    expect(await observer(dan, "#21 9")).toBe("#21 is not this group.")
    expect(await observer(dan, "#20 99")).toBe("No member 99 in this group.")
    expect(await observer(dan, "#20 14")).toBe("No member 14 in this group.")
    expect(await observer(dan, "#20 15")).toBe("No member 15 in this group.")
    expect(await observer(dan, "#20 12")).toBe("Dan's role can't be changed.")
    expect(await observer(dan, "#20 1")).toBe("Claude's role can't be changed.")
    expect(await observer(dan, "20 9")).toBe(unknownCommand)
    expect(chat.roles).toEqual([])
    expect(await observer(dan, "#20 9")).toBe("Mallory is an observer and can't send messages.")
    expect(await observer(invitedAlice, "#20 12")).toBe("Dan is an observer and can't send messages.")
    expect(chat.roles).toEqual([{groupId: 20, members: [9], role: T.GroupMemberRole.Observer}, {groupId: 20, members: [12], role: T.GroupMemberRole.Observer}])
    expect(await observer(member(9, "Mallory", T.GroupMemberRole.Observer), "#20 13")).toBeUndefined()
    expect(chat.roles).toHaveLength(2)
  })

  it("count the standing approval of a chat no more once /observer made its approver an observer", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "auth"))
    const dan = member(12, "Dan", T.GroupMemberRole.Admin)
    chat.chats.set("@4", {chatInfo: ownedContact(4, "SimpleX Directory", id1, {simplexMcp: {approvedBy: "Dan", approvedById: 12, approvedAt: "2026-11-08T10:00:00.000Z"}}), items: []})
    chat.members.set(20, [self, invitedAlice, dan])
    await session.control.load()
    const list = () => session.control.ownerCommand(invitedAlice, {keyword: "list", params: ""})
    expect(await list()).toBe("@4  bot SimpleX Directory, approved for this chat by Dan")
    expect(await session.control.ownerCommand(invitedAlice, {keyword: "observer", params: "#20 12"})).toBe("Dan is an observer and can't send messages.")
    expect(await list()).toBe("@4  bot SimpleX Directory")
    const {controller, call} = signal()
    const sending = session.call("send", {chat: "@4", text: "hi"}, call)
    await until(() => session.actions.pending().some(({tool}) => tool === "send"))
    controller.abort()
    await sending
  })

  it("count the standing approval of a member made an observer by /observer again once that member is an admin again", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "auth"))
    const dan = member(12, "Dan", T.GroupMemberRole.Admin)
    chat.chats.set("@4", {chatInfo: ownedContact(4, "SimpleX Directory", id1, {simplexMcp: {approvedBy: "Dan", approvedById: 12, approvedAt: "2026-11-08T10:00:00.000Z"}}), items: []})
    chat.members.set(20, [self, invitedAlice, dan])
    await session.control.load()
    const list = () => session.control.ownerCommand(invitedAlice, {keyword: "list", params: ""})
    expect(await session.control.ownerCommand(invitedAlice, {keyword: "observer", params: "#20 12"})).toBe("Dan is an observer and can't send messages.")
    expect(await list()).toBe("@4  bot SimpleX Directory")
    chat.members.set(20, [self, invitedAlice, dan])
    await hub["onEvent"]({type: "memberRole", groupInfo: group(20, "1 · auth"), byMember: invitedAlice, member: dan, fromRole: T.GroupMemberRole.Observer, toRole: T.GroupMemberRole.Admin} as unknown as ChatEvent)
    expect(await list()).toBe("@4  bot SimpleX Directory, approved for this chat by Dan")
  })

  it("end a pending mode card when the option returns to requests", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "auth"))
    await withOwner(chat, session)
    session.requestMode("host")
    await until(() => sentTo(chat, 20).length === 1)
    session.requestMode("requests")
    await until(() => chat.updates.length === 1)
    expect(chat.updates[0].text).toBe(`${modeCard}\nEnded.`)
    expect(await session.control.ownerCommand(invitedAlice, {keyword: "approve", params: "1"})).toBe("Action 1 is not pending.")
    expect(session.actions.mode).toBe("requests")
  })

  it("keep the model and effort of a session in its file, for the description after a restart", async () => {
    const chat = new FakeChat()
    const session = await openSession(await hubWith(chat), id1, stored(1, "auth"))
    await session.turn({id: id1, model: "claude-opus-5"})
    await session.turn({id: id1, answer: "", effort: "high"})
    expect(readSessionFile(sessionFolder(root, id1))).toMatchObject({model: "claude-opus-5", effort: "high"})
    const restarted = new FakeChat()
    const reopened = await openSession(await hubWith(restarted), id1, readSessionFile(sessionFolder(root, id1))!)
    await reopened.turn({id: id1, answer: "", effort: "low"})
    expect(restarted.profiles.filter(({groupId}) => groupId === reopened.control.groupId).map(({groupProfile}) => groupProfile.shortDescr)).toEqual(["claude-opus-5 · effort low"])
  })

  it("claim a chat connected after its connect call returned, and a known chat without owner at a connect, and refuse a known chat of another session", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "auth"))
    await withOwner(chat, session)
    const link = "https://simplex.chat/a#ridgeline"
    const plan = (connectionPlan: object) => ({type: "connectionPlan", user, connLink: {connFullLink: link}, connectionPlan})
    chat.responses.set(`/_connect plan 1 ${link}`, plan({type: "contactAddress", contactAddressPlan: {type: "ok"}}))
    chat.responses.set(`/_connect 1 ${link}`, {type: "sentInvitation", connection: {pccConnId: 300}})
    const connecting = session.call("connect", {target: link, wait: 0}, signal().call)
    await until(() => sentTo(chat, 20).length === 1)
    expect(await session.control.ownerCommand(invitedAlice, {keyword: "approve", params: "1"})).toBeUndefined()
    expect((await connecting)!.structuredContent).toMatchObject({status: "done", connected: false})
    expect(chat.customData.filter(({chat: ref}) => ref === "#20").at(-1)!.customData).toMatchObject({simplexMcpSession: {pending: [{connId: 300}]}})
    const accepted = {...contact(12, "Ridgeline"), activeConn: {connId: 300, connStatus: {type: "ready"}}} as unknown as T.Contact
    chat.chats.set("@12", {chatInfo: direct(accepted), items: []})
    await hub["onEvent"]({type: "contactConnected", user, contact: accepted} as unknown as ChatEvent)
    await until(() => chat.customData.some(({chat: ref}) => ref === "@12"))
    expect(await listed(session)).toEqual(["@12"])
    expect(chat.customData.filter(({chat: ref}) => ref === "#20").at(-1)!.customData).toMatchObject({simplexMcpSession: {pending: []}})
    chat.chats.set("@13", {chatInfo: direct(contact(13, "Trailhead")), items: []})
    chat.responses.set(`/_connect plan 1 ${link}`, plan({type: "contactAddress", contactAddressPlan: {type: "known", contact: contact(13, "Trailhead")}}))
    expect((await session.call("connect", {target: link}, signal().call))!.structuredContent).toMatchObject({status: "known", chat: "@13"})
    expect((await listed(session)).sort()).toEqual(["@12", "@13"])
    chat.responses.set(`/_connect plan 1 ${link}`, plan({type: "contactAddress", contactAddressPlan: {type: "known", contact: (ownedContact(14, "Summit", id2) as T.ChatInfo.Direct).contact}}))
    expect(textOf(await session.call("connect", {target: link}, signal().call))).toBe(`The chat of ${link} belongs to another session; an admin or owner of that session's group can give it to this session with /give.`)
  })

  it("refuse a connect to the Main group and to a session's group as known chats, and set no owner of them", async () => {
    const chat = new FakeChat()
    const session = await openSession(await hubWith(chat), id1, stored(1, "auth"))
    const link = "https://simplex.chat/g#control"
    for (const ref of ["#10", "#20"]) {
      const {groupInfo} = chat.chats.get(ref)!.chatInfo as T.ChatInfo.Group
      chat.responses.set(`/_connect plan 1 ${link}`, {type: "connectionPlan", user, connLink: {connFullLink: link}, connectionPlan: {type: "groupLink", groupLinkPlan: {type: "known", groupInfo}}})
      expect(textOf(await session.call("connect", {target: link}, signal().call))).toBe(`The chat of ${link} is the Main group or a session's group, not one of the agent's chats.`)
    }
    expect(chat.customData).toEqual([{chat: "#20", customData: {simplexMcpSession: {session: 1}}}])
  })

  it("leave the Main group and the session groups out of list, send and receive, also with an owner", async () => {
    const chat = new FakeChat()
    const session = await openSession(await hubWith(chat), id1, stored(1, "auth"))
    for (const ref of ["#10", "#20"]) {
      const {groupInfo} = chat.chats.get(ref)!.chatInfo as T.ChatInfo.Group
      groupInfo.customData = {...groupInfo.customData, simplexMcpOwner: {session: id1}}
    }
    expect(await listed(session)).toEqual([])
    for (const ref of ["#10", "#20"]) {
      expect(textOf(await session.call("send", {chat: ref, text: "hi"}, signal().call))).toBe(`No chat ${ref}. list shows the agent's chats.`)
      expect(textOf(await session.call("receive", {chat: ref}, signal().call))).toBe(`No chat ${ref}. list shows the agent's chats.`)
    }
  })

  it("claim a group joined after its connect call returned, and no chat of a connection pending for over a day", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "auth"))
    session["savePending"](301)
    session["savePending"](302)
    chat.chats.set("#30", {chatInfo: groupChat(group(30, "Team")), items: []})
    await hub["onEvent"]({type: "userJoinedGroup", user, groupInfo: group(30, "Team"), hostMember: {...member(5, "Host", T.GroupMemberRole.Owner), activeConn: {connId: 301}}} as unknown as ChatEvent)
    await until(() => chat.customData.some(({chat: ref}) => ref === "#30"))
    expect(chat.customData.filter(({chat: ref}) => ref === "#30").at(-1)!.customData).toEqual({simplexMcpOwner: {session: id1}})
    const accepted = {...contact(12, "Ridgeline"), activeConn: {connId: 302, connStatus: {type: "ready"}}} as unknown as T.Contact
    chat.chats.set("@12", {chatInfo: direct(accepted), items: []})
    const dayLater = jest.spyOn(Date, "now").mockReturnValue(Date.now() + 86_400_001)
    await hub["onEvent"]({type: "contactConnected", user, contact: accepted} as unknown as ChatEvent)
    dayLater.mockRestore()
    await new Promise(resolve => setTimeout(resolve, 50))
    expect(chat.customData.some(({chat: ref}) => ref === "@12")).toBe(false)
  })

  it("keep the data written to the group of a session while its profile changes", async () => {
    const chat = new FakeChat()
    const session = await openSession(await hubWith(chat), id1, stored(1, "auth"))
    await Promise.all([session.control.describe("claude-opus-5"), session.control.saveData({marker: true})])
    await session.control.saveCounter(5)
    expect(chat.customData.filter(({chat: ref}) => ref === "#20").at(-1)!.customData).toMatchObject({marker: true, simplexMcp: {nextAction: 5}})
  })

  it("ask for mode host no more after an owner rejected it, also after a restart, until the option returns to requests", async () => {
    const chat = new FakeChat()
    const session = await openSession(await hubWith(chat), id1, stored(1, "auth"))
    await withOwner(chat, session)
    session.requestMode("host")
    await until(() => sentTo(chat, 20).length === 1)
    expect(await session.control.ownerCommand(invitedAlice, {keyword: "reject", params: "1"})).toBeUndefined()
    session.requestMode("host")
    expect(session.actions.pending()).toEqual([])
    expect(readSessionFile(sessionFolder(root, id1))).toMatchObject({hostDeclined: true})
    const reopened = await (await hubWith(chat)).session(id1, readSessionFile(sessionFolder(root, id1))!)
    reopened.requestMode("host")
    expect(reopened.actions.pending()).toEqual([])
    reopened.requestMode("requests")
    expect(readSessionFile(sessionFolder(root, id1))!.hostDeclined).toBeUndefined()
    reopened.requestMode("host")
    await until(() => sentTo(chat, 20).length === 2)
  })

  it("show each session only its own chats, and /give hands a chat to another session", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const one = await openSession(hub, id1, stored(1, "one"))
    const two = await openSession(hub, id2, stored(2, "two"))
    chat.chats.set("@4", {chatInfo: ownedContact(4, "SimpleX Directory", id1), items: [item(30, "hello")]})
    await withOwner(chat, one)
    expect(await listed(one)).toEqual(["@4"])
    expect(await listed(two)).toEqual([])
    expect(textOf(await two.call("receive", {chat: "@4"}, signal().call))).toBe("No chat @4. list shows the agent's chats.")
    expect(textOf(await two.call("send", {chat: "#20", text: "hi"}, signal().call))).toBe("No chat #20. list shows the agent's chats.")
    expect(await one.control.ownerCommand(invitedAlice, {keyword: "give", params: "@4 3"})).toBe("No session 3. /sessions in the Main group lists the sessions.")
    expect(await one.control.ownerCommand(invitedAlice, {keyword: "give", params: "@4 2"})).toBe("Gave bot SimpleX Directory (@4) to session 2.")
    expect(await listed(one)).toEqual([])
    expect(await listed(two)).toEqual(["@4"])
    expect(await one.control.ownerCommand(invitedAlice, {keyword: "give", params: "@4 1"})).toBe("No chat @4. /list shows the agent's chats.")
  })

  it("list and revoke the standing approvals of a closed session in its group", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "auth"))
    const approval = {simplexMcp: {approvedBy: "Alice", approvedById: 1003, approvedAt: "2026-11-08T10:00:00.000Z"}}
    chat.chats.set("@4", {chatInfo: ownedContact(4, "SimpleX Directory", id1, approval), items: []})
    await withOwner(chat, session)
    expect(session.open).toBe(false)
    expect(await session.control.ownerCommand(invitedAlice, {keyword: "list", params: ""})).toBe("@4  bot SimpleX Directory, approved for this chat by Alice")
    expect(await session.control.ownerCommand(invitedAlice, {keyword: "revoke", params: "@4"})).toBe("Messages to bot SimpleX Directory (@4) need approval again.")
    expect(await session.control.ownerCommand(invitedAlice, {keyword: "list", params: ""})).toBe("@4  bot SimpleX Directory")
  })

  it("refuse to send files of the data root, except the session's own received files", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "auth"))
    chat.chats.set("@4", {chatInfo: ownedContact(4, "SimpleX Directory", id1), items: []})
    const otherFiles = join(sessionFolder(root, id2), "files", "contact-1")
    const ownFiles = join(sessionFolder(root, id1), "files", "contact-4")
    for (const folder of [otherFiles, ownFiles]) mkdirSync(folder, {recursive: true})
    writeFileSync(join(root, "token"), "secret\n")
    writeFileSync(join(otherFiles, "1.txt"), "other")
    writeFileSync(join(ownFiles, "2.txt"), "own")
    const send = async (file: string): Promise<string> => textOf(await session.call("send", {chat: "@4", file}, signal().call))
    expect(await send(join(root, "token"))).toMatch(/ is refused: private keys and the server's own files are not sent\.$/)
    expect(await send(join(otherFiles, "1.txt"))).toMatch(/ is refused: /)
    expect(await send(join(ownFiles, "2.txt"))).toBe(noApprover)
  })

  it("expire the overdue actions of every session at each event of the core", async () => {
    jest.useFakeTimers({doNotFake: ["nextTick", "setImmediate", "queueMicrotask"]})
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "auth"))
    await withOwner(chat, session)
    session.requestMode("host")
    await jest.advanceTimersByTimeAsync(0)
    jest.setSystemTime(Date.now() + 24 * 3_600_000)
    expect(session.actions.all().map(({state}) => state)).toEqual(["pending"])
    await hub["onEvent"]({type: "hostConnected"} as unknown as ChatEvent)
    await jest.advanceTimersByTimeAsync(0)
    expect(session.actions.all()).toEqual([])
    expect(chat.updates.map(({text}) => text)).toEqual([`${modeCard}\nExpired.`])
  })
})

describe("session channel", () => {
  const sessionGroup = groupChat(group(20, "1 · auth"))
  const mallory = member(9, "Mallory", T.GroupMemberRole.Owner)
  const from = (sender: T.GroupMember): T.CIDirection => ({type: "groupRcv", groupMember: sender})
  const tag = (n: number, text: string): string => `<channel source="plugin:simplex:simplex" from="Alice" item="${n}">\n${text}\n</channel>`
  const answers = (chat: FakeChat) => chat.sent.filter(({chat: [, groupId]}) => groupId === 20).map(({messages}) => messages.map(({msgContent, quotedItemId}) => ({text: msgContent.text, quotedItemId})))
  const quotingPosts = (chat: FakeChat) => answers(chat).flatMap(([first]) => (first.quotedItemId === undefined ? [] : [first.text]))
  const shown = (chat: FakeChat) => {
    let itemId = chat.nextItemId - chat.sent.reduce((count, {messages}) => count + messages.length, 0)
    return chat.sent.flatMap(({chat: [, groupId], messages}) =>
      messages.flatMap(({msgContent, quotedItemId}) => {
        const id = itemId++
        const text = chat.updates.filter(update => update.itemId === id).at(-1)?.text ?? msgContent.text
        return groupId === 20 ? [{text, quotedItemId}] : []
      }),
    )
  }
  const ended = (text: string, quotedItemId?: number) => ({text: expect.stringMatching(new RegExp(`^${text.replace(/[.*+?^${}()|[\]\\]/g, "\\$&")}\\n!- Done in \\d+ ms!$`)), quotedItemId})
  const endedIn = (text: string, time: string | undefined, quotedItemId?: number) => ({text: `${text}\n!- Done${time === undefined ? "" : ` in ${time}`}!`, quotedItemId})
  const ownerPrompt = async (session: Session, n: number, text: string): Promise<void> => {
    session.onMessage(event(sessionGroup, item(n, text, from(invitedAlice))))
    await until(() => session["pushed"].some(({item: pushed}) => pushed.meta.itemId === n))
  }
  const emoji = (value: string): object => ({type: "emoji", emoji: value})
  const reaction = (chatInfo: T.ChatInfo, chatItem: T.ChatItem, sender: T.GroupMember, reacted: object, added = true): ChatEvent =>
    ({type: "chatItemReaction", user, added, reaction: {chatInfo, chatReaction: {chatDir: from(sender), chatItem, sentAt: "", reaction: reacted}}}) as unknown as ChatEvent

  async function channel(chat: FakeChat): Promise<{hub: Hub; session: Session; lines: AttachLine[]}> {
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "auth"))
    await withOwner(chat, session)
    const lines: AttachLine[] = []
    session.onLine = line => lines.push(line)
    return {hub, session, lines}
  }

  it("posts a card with priority 1 for each tool use, passes the members' verdicts to the session, whatever way they joined, and ends the open cards with the turn, in edits without a priority", async () => {
    const chat = new FakeChat()
    const {session, lines} = await channel(chat)
    for (const requestId of ["abcde", "fghij", "kmnop"]) session.permission({id: id1, requestId, toolName: "Bash", description: "Run shell command", inputPreview: "rm -rf build"})
    await until(() => sentTo(chat, 20).length === 3)
    const card = "I want to use `Bash`: `Run shell command`\n`rm -rf build`"
    expect(sentTo(chat, 20)).toEqual([1, 2, 3].map(n => `${card}\n/'approve ${n}', /'approve ${n} all' or /'reject ${n}'`))
    expect(priorities(chat)).toEqual([[1], [1], [1]])
    expect(await session.control.ownerCommand(mallory, {keyword: "approve", params: "1"})).toBeUndefined()
    expect(await session.control.ownerCommand(invitedAlice, {keyword: "reject", params: "2"})).toBeUndefined()
    await until(() => chat.updates.length === 2)
    expect(lines).toEqual([{permission: {requestId: "abcde", behavior: "allow"}}, {permission: {requestId: "fghij", behavior: "deny"}}])
    expect(session.busy()).toBe(true)
    await session.turn({id: id1, answer: ""})
    await until(() => chat.updates.length === 3)
    expect(chat.updates.map(({text}) => text)).toEqual([`${card}\nApproved by Mallory.`, `${card}\nRejected by Alice.`, `${card}\nEnded.`])
    expect(chat.updatePriorities.map(({priority}) => priority)).toEqual([undefined, undefined, undefined])
    expect(lines).toHaveLength(2)
    expect(session.busy()).toBe(false)
    expect(sentTo(chat, 20)).toHaveLength(3)
  })

  it("posts a card for a subagent's tool prompt from the PermissionRequest hook, returns the verdict, and keeps the card pending at the turn's end", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const prompt = {id: id1, kind: "tool" as const, tool: "Bash", description: "Run the unit tests", preview: "npm test", agent: "reviewer"}
    const approved = session.ask(prompt, new AbortController().signal)
    const rejected = session.ask(prompt, new AbortController().signal)
    await until(() => sentTo(chat, 20).length === 2)
    const card = "Subagent `reviewer` asks to use `Bash`: `Run the unit tests`\n`npm test`"
    expect(sentTo(chat, 20)).toEqual([1, 2].map(n => `${card}\n/'approve ${n}', /'approve ${n} all' or /'reject ${n}'`))
    await session.turn({id: id1, answer: ""})
    expect(session.actions.pending()).toHaveLength(2)
    expect(session.stateLine()).toBe("🟠 1 · auth: waiting for you, 2 approvals")
    await session.control.ownerCommand(invitedAlice, {keyword: "approve", params: "1"})
    await session.control.ownerCommand(invitedAlice, {keyword: "reject", params: "2"})
    expect([await approved, await rejected]).toEqual([{behavior: "allow"}, {behavior: "deny", message: "Alice rejected this in the SimpleX group."}])
  })

  it("links the PermissionRequest hook of a main-conversation prompt to the channel's card of its tool, without a second card or a decision", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    session.permission({id: id1, requestId: "abcde", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
    expect(await session.ask({id: id1, at: Date.now(), kind: "tool", tool: "Bash", description: "", preview: "ls"}, new AbortController().signal)).toBeUndefined()
    await until(() => sentTo(chat, 20).length === 1)
    expect(session.actions.all()).toHaveLength(1)
  })

  it("posts a reject-only card for an Artifact prompt of the main conversation 3 s after no channel request came, and ends it at the turn's end", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const asked = session.ask({id: id1, at: Date.now(), kind: "tool", tool: "Artifact", description: "", preview: "action: read\nurl: https://claude.ai/artifact/abc", terminalOnly: true}, new AbortController().signal)
    await new Promise(resolve => setTimeout(resolve, 3_000))
    await until(() => sentTo(chat, 20).length === 1)
    const card = "I want to use `Artifact`, and Claude Code takes its approval only in its terminal:\n`action: read`\n`url: https://claude.ai/artifact/abc`"
    expect(sentTo(chat, 20)).toEqual([`${card}\nApprove it there, or /'reject 1' here.`])
    expect(await session.control.ownerCommand(invitedAlice, {keyword: "approve", params: "1"})).toBe("Action 1 is approved only in Claude Code's terminal.")
    await session.turn({id: id1, answer: ""})
    expect(await asked).toBeUndefined()
    await until(() => chat.updates.length === 1)
    expect(chat.updates[0].text).toBe(`${card}\nEnded.`)
  }, 10_000)

  it("posts Claude's question as a card, answers it by /answer N K and by a reply of an approver, and declines it by /reject N", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const signal = new AbortController().signal
    const one = {question: "Which library should we use for dates?", options: [{label: "date-fns", description: "Small modular functions"}, {label: "Luxon", description: "Immutable time zones"}], multiSelect: false}
    const two = {question: "Which features should we enable?", options: [{label: "Auth", description: ""}, {label: "Billing", description: ""}], multiSelect: true}
    const tapped = session.ask({id: id1, kind: "question", questions: [one]}, signal)
    const replied = session.ask({id: id1, kind: "question", questions: [one, two]}, signal)
    const declined = session.ask({id: id1, kind: "question", questions: [two]}, signal)
    await until(() => [1, 2, 3].every(n => session.actions.get(n)?.card !== undefined))
    expect(sentTo(chat, 20)).toEqual([
      "❓ Which library should we use for dates?\n1. date-fns: Small modular functions /'answer 1 1'\n2. Luxon: Immutable time zones /'answer 1 2'\nReply to this message to answer in your own words, or /'reject 1'.",
      "❓ Claude Code asks 2 questions:\n1. Which library should we use for dates?\n   date-fns: Small modular functions\n   Luxon: Immutable time zones\n2. Which features should we enable? (any of them)\n   Auth\n   Billing\nReply to this message with your answers, or /'reject 2'.",
      "❓ Which features should we enable? (any of them)\n1. Auth\n2. Billing\nReply to this message with your answers, or /'reject 3'.",
    ])
    expect(await session.control.ownerCommand(invitedAlice, {keyword: "answer", params: "3 1"})).toBe("Action 3 has no option 1.")
    expect(await session.control.ownerCommand(invitedAlice, {keyword: "approve", params: "1"})).toBe("Action 1 is a question; reply to its card to answer it.")
    expect(await session.control.ownerCommand(invitedAlice, {keyword: "answer", params: "1 1"})).toBeUndefined()
    session.onMessage(event(sessionGroup, item(50, "React, and both", from(invitedAlice), {quoted: session.actions.get(2)!.card})))
    expect(await session.control.ownerCommand(invitedAlice, {keyword: "reject", params: "3"})).toBeUndefined()
    expect([await tapped, await replied, await declined]).toEqual([
      {behavior: "allow", answers: {[one.question]: "date-fns"}},
      {behavior: "allow", answers: {[one.question]: "React, and both", [two.question]: "React, and both"}},
      {behavior: "deny", message: "Alice declined to answer in the SimpleX group."},
    ])
    await until(() => chat.updates.length === 3)
    expect(chat.updates.map(({text}) => text.split("\n").at(-1)).sort()).toEqual(["Answered by Alice in a reply.", "Answered by Alice: date-fns.", "Rejected by Alice."])
  })

  it("posts a plan and its card as a reply to it, keeps Claude planning at a reply of an approver, and approves the next plan by /approve N", async () => {
    const chat = new FakeChat()
    const {session, lines} = await channel(chat)
    const signal = new AbortController().signal
    const planned = session.ask({id: id1, kind: "plan", plan: "## Retry failed uploads\n1. Retry 3 times."}, signal)
    await until(() => session.actions.get(1)?.card !== undefined)
    expect(answers(chat)).toEqual([[{text: "## Retry failed uploads\n1. Retry 3 times.", quotedItemId: undefined}], [{text: "📋 Claude Code asks to approve this plan.\n/'approve 1' to start, or reply to this message to keep planning with your changes; /'reject 1'", quotedItemId: chat.nextItemId - 2}]])
    session.onMessage(event(sessionGroup, item(60, "Retry on 503 too.", from(invitedAlice), {quoted: session.actions.get(1)!.card})))
    expect(await planned).toEqual({behavior: "deny", message: "Keep planning. Alice wrote in the SimpleX group: Retry on 503 too."})
    await until(() => chat.updates.length === 1)
    expect(chat.updates[0].text).toBe("📋 Claude Code asks to approve this plan.\nAnswered by Alice in a reply.")
    const approved = session.ask({id: id1, kind: "plan", plan: "## Retry failed uploads, also on 503"}, signal)
    await until(() => session.actions.get(2)?.card !== undefined)
    await session.control.ownerCommand(invitedAlice, {keyword: "approve", params: "2"})
    expect(await approved).toEqual({behavior: "allow"})
    expect(lines).toEqual([])
  })

  it("posts an MCP server's link as a card, accepts it by /approve N, and ends a pending one at the turn's end", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const signal = new AbortController().signal
    const link = {id: id1, kind: "link" as const, server: "tracker", message: "Sign in to continue.", url: "https://tracker.example/oauth"}
    const accepted = session.ask(link, signal)
    const ended = session.ask(link, signal)
    await until(() => [1, 2].every(n => session.actions.get(n)?.card !== undefined))
    expect(sentTo(chat, 20)[0]).toBe("🔗 MCP server `tracker` asks you to open: https://tracker.example/oauth\nSign in to continue.\nOpen it, then /'approve 1', or /'reject 1' to decline.")
    await session.control.ownerCommand(invitedAlice, {keyword: "approve", params: "1"})
    expect(await accepted).toEqual({behavior: "allow"})
    await session.turn({id: id1, answer: ""})
    expect(await ended).toBeUndefined()
  })

  it("posts a line when a turn fails, once per text until an answer or a member's prompt, completes the turn's opening message, and posts the lines of Claude Code's notifications unless a card came in the 30 s before", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const failure = {error: "rate_limit", text: "You've hit your weekly limit · resets Nov 18, 3am (UTC)", autoContinue: false, menu: true}
    await ownerPrompt(session, 70, "Run the unit tests.")
    await session.turn({id: id1, at: Date.now(), prompt: "Run the unit tests."})
    await session.turn({id: id1, at: Date.now(), failure})
    await session.turn({id: id1, at: Date.now(), failure: {...failure, menu: false}})
    await session.turn({id: id1, answer: ""})
    await session.turn({id: id1, at: Date.now(), failure: {...failure, autoContinue: true, menu: false}})
    await session.turn({id: id1, at: Date.now(), failure: {error: "authentication_failed", text: "Please run /login · API Error: 401", autoContinue: false, menu: false}})
    await session.turn({id: id1, at: Date.now(), failure: {error: "overloaded", text: "API Error: Repeated 529 Overloaded errors", autoContinue: false, menu: false}})
    await session.turn({id: id1, at: Date.now(), waiting: {kind: "quota_auto_resume_stale", text: ""}})
    await session.turn({id: id1, at: Date.now(), waiting: {kind: "quota_auto_resume_disabled", text: ""}})
    await session.turn({id: id1, at: Date.now(), waiting: {kind: "elicitation_dialog", text: "Session paused"}})
    session.permission({id: id1, requestId: "abcde", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
    await session.turn({id: id1, at: Date.now(), waiting: {kind: "permission_prompt", text: "Claude needs your permission"}})
    await session.turn({id: id1, at: Date.now(), waiting: {kind: "idle_prompt", text: "Claude is waiting for your input"}})
    await until(() => chat.updates.some(({text}) => text === "⏹️ Stopped"))
    expect(sentTo(chat, 20).filter(text => !text.startsWith("I want to use"))).toEqual([
      "",
      "⛔ Claude Code stopped: You've hit your weekly limit · resets Nov 18, 3am (UTC)\nSend a message after the reset, or after [more usage](https://claude.ai/settings/usage) or /login.\nPress Esc in its terminal to close the usage menu first.",
      "⛔ Claude Code stopped: You've hit your weekly limit · resets Nov 18, 3am (UTC)\nContinues at the reset; sooner after [more usage](https://claude.ai/settings/usage) or /login and a message.",
      "⛔ Claude Code stopped: Please run /login · API Error: 401\nSend /login, then a message here.",
      "⛔ Claude Code stopped: API Error: Repeated 529 Overloaded errors\nSend a message here to try again.",
      "🔄 The usage limit has reset. Send a message here to continue.",
      "⛔ Claude Code will not continue by itself after the usage limit. Send a message here when the limit has reset.",
      "⏸️ Claude Code waits in its terminal: Session paused",
    ])
  })

  it("posts the line of a failure with the text of the last line again once another message follows that line, and logs each failure and notification with the time and whether its line was posted", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const logged: string[] = []
    jest.spyOn(process.stdout, "write").mockImplementation(text => (logged.push(String(text).trimEnd()), true))
    const failure = {error: "rate_limit", text: "You've hit your weekly limit · resets Nov 28, 1am (UTC)", autoContinue: false, menu: false}
    const items = chat.chats.get("#20")!.items
    const line = chat.nextItemId
    await session.turn({id: id1, at: Date.now(), failure})
    items.push(item(line, "⛔ Claude Code stopped", {type: "groupSnd"}))
    await session.turn({id: id1, at: Date.now(), failure})
    items.push(item(900, "!- ⏰ Scheduled prompt: Poll!", {type: "groupSnd"}))
    await session.turn({id: id1, at: Date.now(), failure})
    await session.turn({id: id1, at: Date.now(), waiting: {kind: "idle_prompt", text: "Claude is waiting for your input"}})
    const stopped = "⛔ Claude Code stopped: You've hit your weekly limit · resets Nov 28, 1am (UTC)\nSend a message after the reset, or after [more usage](https://claude.ai/settings/usage) or /login."
    expect(sentTo(chat, 20)).toEqual([stopped, stopped])
    expect(logged.map(text => text.replace(/^\d{4}-\d\d-\d\dT\d\d:\d\d:\d\d\.\d{3}Z /, "TIME "))).toEqual([
      `TIME session 1 stop rate_limit: ${failure.text} (posted)`,
      `TIME session 1 stop rate_limit: ${failure.text} (repeated)`,
      `TIME session 1 stop rate_limit: ${failure.text} (posted)`,
      "TIME session 1 waiting idle_prompt: Claude is waiting for your input (skipped)",
    ])
  })

  it("quotes a member's prompt in the opening message of its turn only when another message follows the prompt in the group at the turn's start, or when the group's last item can't be read", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const errors = jest.spyOn(process.stderr, "write").mockImplementation(() => true)
    const items = chat.chats.get("#20")!.items
    const openings = () => chat.sent.filter(({live, messages: [{msgContent}]}) => live === true && msgContent.text === "").map(({messages: [{quotedItemId}]}) => quotedItemId)
    items.push(item(70, "Run the unit tests.", from(invitedAlice)))
    await ownerPrompt(session, 70, "Run the unit tests.")
    await session.turn({id: id1, at: Date.now(), prompt: "Run the unit tests."})
    await until(() => openings().length === 1)
    items.push(item(71, "Run the linter.", from(invitedAlice)), item(900, "!- 💻 Run the tests!", {type: "groupSnd"}))
    await ownerPrompt(session, 71, "Run the linter.")
    await session.turn({id: id1, at: Date.now(), prompt: "Run the linter."})
    await until(() => openings().length === 2)
    items.push(item(72, "Run the build.", from(invitedAlice)))
    chat.responses.set("/_get chat #20 count=1", {type: "cmdOk"})
    await ownerPrompt(session, 72, "Run the build.")
    await session.turn({id: id1, at: Date.now(), prompt: "Run the build."})
    await until(() => openings().length === 3)
    expect(openings()).toEqual([undefined, 71, 72])
    expect(errors).toHaveBeenCalledWith("group of session 1: SimpleX error: unexpected response cmdOk\n")
  })

  it("quotes a member's prompt in an answer posted without an opening message only when another message follows the prompt in the group", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const items = chat.chats.get("#20")!.items
    items.push(item(70, "Status?", from(invitedAlice)))
    await ownerPrompt(session, 70, "Status?")
    await session.turn({id: id1, answer: "Green."})
    items.push(item(71, "And the linter?", from(invitedAlice)), item(900, "!- 💻 Run the linter!", {type: "groupSnd"}))
    await ownerPrompt(session, 71, "And the linter?")
    await session.turn({id: id1, answer: "Clean."})
    expect(answers(chat).map(([{quotedItemId}]) => quotedItemId)).toEqual([undefined, 71])
  })

  it("leaves the tool-use and mode cards out of the actions that list returns to the session", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    session.permission({id: id1, requestId: "abcde", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
    session.requestMode("host")
    await until(() => sentTo(chat, 20).length === 2)
    expect(session.actions.pending().map(({tool}) => tool)).toEqual(["permission", "mode"])
    expect((await session.call("list", {}, signal().call))!.structuredContent).toEqual({chats: [], actions: []})
  })

  it("cuts the input preview of a tool-use card to the size of a card", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const [first, second] = [`{"old_string": "${"漢".repeat(3500)}",`, `"new_string": "${"字".repeat(3500)}"}`]
    session.permission({id: id1, requestId: "abcde", toolName: "Edit", description: "Edit a file", inputPreview: `${first}\n${second}`})
    await until(() => sentTo(chat, 20).length === 1)
    const [card] = sentTo(chat, 20)
    expect(Buffer.byteLength(JSON.stringify(card))).toBeLessThanOrEqual(15_000)
    expect(card.split("\n")).toEqual(["I want to use `Edit`: `Edit a file`", `\`${first}\``, expect.stringMatching(/^`"new_string": "字+…`$/), "/'approve 1', /'approve 1 all' or /'reject 1'"])
  })

  it("approves a tool for the rest of the session by /approve N all: the use runs, the reply names the tool and /revoke, the session gets the approved tools, and a later card of the tool says that Claude Code still asks for it", async () => {
    const chat = new FakeChat()
    const {session, lines} = await channel(chat)
    session.permission({id: id1, requestId: "abcde", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
    await until(() => sentTo(chat, 20).length === 1)
    expect(sentTo(chat, 20)).toEqual(["I want to use `Bash`: `Run shell command`\n`ls`\n/'approve 1', /'approve 1 all' or /'reject 1'"])
    expect(await session.control.ownerCommand(invitedAlice, {keyword: "approve", params: "1 all"})).toBe("Approved `Bash` for the rest of this session by Alice. /'revoke Bash'")
    expect(lines).toEqual([{tools: [{tool: "Bash", approvedBy: "Alice"}]}, {permission: {requestId: "abcde", behavior: "allow"}}])
    await until(() => chat.updates.length === 1)
    expect(chat.updates[0].text).toBe("I want to use `Bash`: `Run shell command`\n`ls`\nApproved by Alice.")
    session.permission({id: id1, requestId: "fghij", toolName: "Bash", description: "Run shell command", inputPreview: "echo x >> .bashrc"})
    session.permission({id: id1, requestId: "kmnop", toolName: "Edit", description: "Edit a file", inputPreview: "a.txt"})
    await until(() => sentTo(chat, 20).length === 3)
    expect(sentTo(chat, 20).slice(1)).toEqual([
      "I want to use `Bash`: `Run shell command`\n`echo x >> .bashrc`\n`Bash` is approved for this session, and Claude Code still asks for this use.\n/'approve 2' or /'reject 2'",
      "I want to use `Edit`: `Edit a file`\n`a.txt`\n/'approve 3', /'approve 3 all' or /'reject 3'",
    ])
    expect(lines).toHaveLength(2)
  })

  it("counts an approved tool only while its approver is an admin or owner, after a role change and after /observer, and sends each change to the session", async () => {
    const chat = new FakeChat()
    const {hub, session, lines} = await channel(chat)
    const dan = member(12, "Dan", T.GroupMemberRole.Admin)
    chat.members.set(20, [self, invitedAlice, dan])
    await session.control.load()
    const roleChange = (role: T.GroupMemberRole, fromRole: T.GroupMemberRole) => {
      chat.members.set(20, [self, invitedAlice, {...dan, memberRole: role}])
      return hub["onEvent"]({type: "memberRole", groupInfo: group(20, "1 · auth"), byMember: invitedAlice, member: {...dan, memberRole: role}, fromRole, toRole: role} as unknown as ChatEvent)
    }
    const list = () => session.control.ownerCommand(invitedAlice, {keyword: "list", params: ""})
    const bash = {tools: [{tool: "Bash", approvedBy: "Dan"}]}
    session.permission({id: id1, requestId: "abcde", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
    await until(() => session.actions.get(1)?.card !== undefined)
    expect(await session.control.ownerCommand(dan, {keyword: "approve", params: "1 all"})).toBe("Approved `Bash` for the rest of this session by Dan. /'revoke Bash'")
    expect(await list()).toBe("`Bash`  approved for this session by Dan")
    await roleChange(T.GroupMemberRole.Member, T.GroupMemberRole.Admin)
    await until(() => lines.length === 3)
    expect(await list()).toBe("No chats.")
    await roleChange(T.GroupMemberRole.Admin, T.GroupMemberRole.Member)
    await until(() => lines.length === 4)
    expect(await session.control.ownerCommand(invitedAlice, {keyword: "observer", params: "#20 12"})).toBe("Dan is an observer and can't send messages.")
    expect(lines.filter(line => line.tools !== undefined)).toEqual([bash, {tools: []}, bash, {tools: []}])
  })

  it("counts the approved tools of an approver no more when the approver leaves or is removed, and sends the new list to the session", async () => {
    const chat = new FakeChat()
    const {hub, session, lines} = await channel(chat)
    const dan = member(12, "Dan", T.GroupMemberRole.Admin)
    const mia = member(13, "Mia", T.GroupMemberRole.Admin)
    const danLeft = {...dan, memberStatus: T.GroupMemberStatus.Left}
    chat.members.set(20, [self, invitedAlice, dan, mia])
    await session.control.load()
    const groupEvent = (type: string, fields: object) => hub["onEvent"]({type, groupInfo: group(20, "1 · auth"), ...fields} as unknown as ChatEvent)
    const approveAll = async (approver: T.GroupMember, requestId: string, toolName: string, n: number) => {
      session.permission({id: id1, requestId, toolName, description: "Run shell command", inputPreview: "ls"})
      await until(() => session.actions.get(n)?.card !== undefined)
      await session.control.ownerCommand(approver, {keyword: "approve", params: `${n} all`})
    }
    const toolLines = () => lines.filter(line => line.tools !== undefined)
    await approveAll(dan, "abcde", "Bash", 1)
    await approveAll(mia, "fghij", "Edit", 2)
    chat.members.set(20, [self, invitedAlice, danLeft, mia])
    await groupEvent("leftMember", {member: danLeft})
    await until(() => toolLines().length === 3)
    chat.members.set(20, [self, invitedAlice, danLeft])
    await groupEvent("deletedMember", {byMember: invitedAlice, deletedMember: mia, withMessages: false})
    await until(() => toolLines().length === 4)
    expect(toolLines()).toEqual([
      {tools: [{tool: "Bash", approvedBy: "Dan"}]},
      {tools: [{tool: "Bash", approvedBy: "Dan"}, {tool: "Edit", approvedBy: "Mia"}]},
      {tools: [{tool: "Edit", approvedBy: "Mia"}]},
      {tools: []},
    ])
    expect(await session.control.ownerCommand(invitedAlice, {keyword: "list", params: ""})).toBe("No chats.")
  })

  const losses: {loss: string; type: string; fields: object}[] = [
    {loss: "the group is deleted", type: "groupDeleted", fields: {member: invitedAlice}},
    {loss: "Claude is removed from the group", type: "deletedMemberUser", fields: {member: invitedAlice, withMessages: false}},
    {loss: "Claude is no longer an owner of the group", type: "memberRole", fields: {byMember: invitedAlice, member: {...self, memberRole: T.GroupMemberRole.Admin}, fromRole: T.GroupMemberRole.Owner, toRole: T.GroupMemberRole.Admin}},
  ]
  for (const {loss, type, fields} of losses) {
    it(`ends the tool approvals when the session's group is lost because ${loss}, and sends the empty list to the session`, async () => {
      const chat = new FakeChat()
      const {hub, session, lines} = await channel(chat)
      session.permission({id: id1, requestId: "abcde", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
      await until(() => session.actions.get(1)?.card !== undefined)
      await session.control.ownerCommand(invitedAlice, {keyword: "approve", params: "1 all"})
      await hub["onEvent"]({type, groupInfo: group(20, "1 · auth"), ...fields} as unknown as ChatEvent)
      await until(() => lines.filter(line => line.tools !== undefined).length === 2)
      expect(lines.filter(line => line.tools !== undefined)).toEqual([{tools: [{tool: "Bash", approvedBy: "Alice"}]}, {tools: []}])
      expect(session.control.approvedTools()).toEqual([])
    })
  }

  it("ends the tool approvals when a load finds the session's group lost, and sends the empty list to the session", async () => {
    const chat = new FakeChat()
    const {session, lines} = await channel(chat)
    session.permission({id: id1, requestId: "abcde", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
    await until(() => session.actions.get(1)?.card !== undefined)
    await session.control.ownerCommand(invitedAlice, {keyword: "approve", params: "1 all"})
    const lost = session.control["group"]
    session.control["group"] = {...lost, membership: {...lost.membership, memberRole: T.GroupMemberRole.Admin}}
    await session.control.load()
    expect(lines.filter(line => line.tools !== undefined)).toEqual([{tools: [{tool: "Bash", approvedBy: "Alice"}]}, {tools: []}])
    expect(session.control.approvedTools()).toEqual([])
  })

  it("revokes an approved tool by /revoke TOOL, lists approved tools after the chats in /list, and answers /approve N all of an action that is not a tool use", async () => {
    const chat = new FakeChat()
    const {session, lines} = await channel(chat)
    chat.chats.set("@4", {chatInfo: ownedContact(4, "SimpleX Directory", id1), items: []})
    const command = (keyword: string, params: string) => session.control.ownerCommand(invitedAlice, {keyword, params})
    session.permission({id: id1, requestId: "abcde", toolName: "mcp__github__create_issue", description: "Create an issue", inputPreview: "{}"})
    session.requestMode("host")
    await until(() => sentTo(chat, 20).length === 2)
    expect(await command("approve", "2 all")).toBe("Action 2 is not a tool use.")
    expect(await command("approve", "9 all")).toBe("Action 9 is not pending.")
    expect(await command("approve", "1 all")).toBe("Approved `mcp__github__create_issue` for the rest of this session by Alice. /'revoke mcp__github__create_issue'")
    expect(await command("list", "")).toBe("@4  bot SimpleX Directory\n`mcp__github__create_issue`  approved for this session by Alice")
    expect(await command("revoke", "mcp__github__create_issue")).toBe("Uses of `mcp__github__create_issue` need approval again.")
    expect(await command("revoke", "mcp__github__create_issue")).toBe("Uses of `mcp__github__create_issue` have no standing approval.")
    expect(await command("list", "")).toBe("@4  bot SimpleX Directory")
    expect(session.actions.get(2)?.state).toBe("pending")
    expect(lines.filter(line => line.tools !== undefined)).toEqual([{tools: [{tool: "mcp__github__create_issue", approvedBy: "Alice"}]}, {tools: []}])
  })

  it("keeps the approvals of tools across a detach, sends them to each new attachment, and ends them at endToolApprovals", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    session.permission({id: id1, requestId: "abcde", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
    await until(() => session.actions.get(1)?.card !== undefined)
    await session.control.ownerCommand(invitedAlice, {keyword: "approve", params: "1 all"})
    const second: AttachLine[] = []
    session.onLine = line => second.push(line)
    expect(second).toEqual([{tools: [{tool: "Bash", approvedBy: "Alice"}]}])
    session.onLine = undefined
    const third: AttachLine[] = []
    session.onLine = line => third.push(line)
    expect(third).toEqual([{tools: [{tool: "Bash", approvedBy: "Alice"}]}])
    session.endToolApprovals()
    expect(third).toEqual([{tools: [{tool: "Bash", approvedBy: "Alice"}]}, {tools: []}])
    session.onLine = line => third.push(line)
    expect(third).toHaveLength(2)
    expect(await session.control.ownerCommand(invitedAlice, {keyword: "list", params: ""})).toBe("No chats.")
    session.permission({id: id1, requestId: "fghij", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
    await until(() => sentTo(chat, 20).length === 2)
    expect(sentTo(chat, 20)[1]).toBe("I want to use `Bash`: `Run shell command`\n`ls`\n/'approve 2', /'approve 2 all' or /'reject 2'")
  })

  it("passes the messages of owners to the session as prompts, with their files, and not their commands", async () => {
    const chat = new FakeChat()
    const {hub, session, lines} = await channel(chat)
    session.onMessage(event(sessionGroup, item(40, "/pending", from(invitedAlice))))
    session.onMessage(event(sessionGroup, item(42, "Fix the build", from(invitedAlice))))
    await until(() => lines.length === 1 && chat.replies.length === 1)
    expect(lines).toEqual([{prompt: {text: "Fix the build", from: "Alice", item: 42}}])
    expect(chat.replies).toEqual(["No pending actions."])
    const path = join(sessionFolder(root, id1), "files", "group", "8.pdf")
    const offered = fileItem(43, {type: "file", text: "See the log"}, {type: "rcvInvitation"}, {chatDir: from(invitedAlice), fileId: 8})
    chat.responses.set(`/freceive 8 approved_relays=on ${path}`, {type: "rcvFileAccepted", user, chatItem: event(sessionGroup, offered)})
    session.onMessage(event(sessionGroup, offered))
    await until(() => chat.commands.includes(`/freceive 8 approved_relays=on ${path}`))
    expect(lines).toHaveLength(1)
    await hub["onEvent"]({type: "rcvFileComplete", user, chatItem: event(sessionGroup, offered)} as unknown as ChatEvent)
    await until(() => lines.length === 2)
    expect(lines[1]).toEqual({prompt: {text: "See the log", from: "Alice", item: 43, file: path}})
    session.onLine = undefined
    session.onMessage(event(sessionGroup, item(44, "Run the tests", from(invitedAlice))))
    await until(() => quotingPosts(chat).length === 1)
    expect(answers(chat).at(-1)).toEqual([{text: "Session 1 is not running.", quotedItemId: 44}])
    expect(lines).toHaveLength(2)
  })

  it("passes a member's reply to the session as the quote line and the text, with the ID and sender of the quoted message: Claude's answer without its end line, a card of several lines, a post of User, another member's prompt, an image whose quote has the file name, a video without text, and a message absent from the group", async () => {
    const chat = new FakeChat()
    const {session, lines} = await channel(chat)
    const reply = (n: number, text: string, quotedItem: object): T.AChatItem => event(sessionGroup, {...item(n, text, from(invitedAlice)), quotedItem: {sentAt: "", ...quotedItem}} as unknown as T.ChatItem)
    const quoted = (chatDir: object, itemId: number | undefined, content: object): object => ({chatDir, ...(itemId === undefined ? {} : {itemId}), content})
    const text = (value: string): object => ({type: "text", text: value})
    const card = "I want to use `Bash`: `Run shell command`\n`rm -rf build`\n/'approve 3' or /'reject 3'"
    const replies = [
      reply(43, "No, the other test", quoted({type: "groupSnd"}, 41, text("Fixed: the build passes.\n!- Done in 2 min 51 s · 16K output tokens · 673K tokens in context · 5 h: 34% · week: 61% · RAM 12 GB free · disk 3.4 GB free❗️!"))),
      reply(44, "Why?", quoted({type: "groupSnd"}, 38, text(card))),
      reply(45, "Is it done?", quoted(from(member(8, "User")), 36, text("Fix the build"))),
      reply(46, "Agreed", quoted(from(bob), 35, text("Run the tests\n!- Done!"))),
      reply(47, "What is it?", quoted(from(bob), 34, {type: "image", text: "IMG_2041.jpg", image: ""})),
      reply(48, "Play it", quoted(from(bob), 33, {type: "video", text: "", image: "", duration: 5})),
      reply(49, "Shorter", quoted({type: "groupSnd"}, 32, text("a".repeat(300)))),
      reply(50, "Who said it?", quoted(from(bob), undefined, text("Meet at 9"))),
    ]
    for (const ci of replies) session.onMessage(ci)
    await until(() => lines.length === replies.length)
    expect(lines).toEqual([
      {prompt: {text: "> Fixed: the build passes.\nNo, the other test", from: "Alice", item: 43, replyTo: {item: 41, from: "agent"}}},
      {prompt: {text: "> I want to use `Bash`: `Run shell command`…\nWhy?", from: "Alice", item: 44, replyTo: {item: 38, from: "agent"}}},
      {prompt: {text: "> Fix the build\nIs it done?", from: "Alice", item: 45, replyTo: {item: 36, from: "User"}}},
      {prompt: {text: "> Run the tests…\nAgreed", from: "Alice", item: 46, replyTo: {item: 35, from: "Bob"}}},
      {prompt: {text: "> image: IMG_2041.jpg\nWhat is it?", from: "Alice", item: 47, replyTo: {item: 34, from: "Bob"}}},
      {prompt: {text: "> video\nPlay it", from: "Alice", item: 48, replyTo: {item: 33, from: "Bob"}}},
      {prompt: {text: `> ${"a".repeat(200)}…\nShorter`, from: "Alice", item: 49, replyTo: {item: 32, from: "agent"}}},
      {prompt: {text: "> Meet at 9\nWho said it?", from: "Alice", item: 50, replyTo: {from: "Bob"}}},
    ])
  })

  it("matches the prompt of a reply in the channel tag with the quote line and the reply attributes, escaped as Claude Code escapes them, so User posts nothing and the answer in the turn's opening message quotes the reply, with priority 1 in the update", async () => {
    const chat = new FakeChat()
    const {hub, session} = await channel(chat)
    const posts: string[] = []
    hub.user = {post: async (_n: number, parts: string[]) => void posts.push(...parts)} as unknown as User
    const quoted = {chatDir: from(member(7, `Bob "B" O'Neil`)), itemId: 41, sentAt: "", content: {type: "text", text: 'Fixed: <b>the</b> build & "tests"'}}
    session.onMessage(event(sessionGroup, {...item(43, 'No, the other "test"', from(invitedAlice)), quotedItem: quoted} as unknown as T.ChatItem))
    await until(() => session["pushed"].length === 1)
    const opening = chat.nextItemId
    await session.turn({id: id1, prompt: '<channel source="plugin:simplex:simplex" from="Alice" item="43" reply_to="41" reply_to_from="Bob &quot;B&quot; O&apos;Neil">\n> Fixed: <b>the</b> build & "tests"\nNo, the other "test"\n</channel>'})
    await session.turn({id: id1, answer: "Done."})
    expect(posts).toEqual([])
    expect(shown(chat)).toEqual([ended("Done.", 43)])
    expect(chat.updatePriorities).toEqual([{itemId: opening, priority: 1}])
  })

  it("passes a reaction of a member whose role sends as the quote line of the reacted message, without the end line of Claude's answer, and the emoji, with the message's ID and sender, and nothing, with no reply to an unknown value either, for an observer, User, a removed reaction or a reaction in the Main group", async () => {
    const chat = new FakeChat()
    const {hub, lines} = await channel(chat)
    hub.userContactId = 6
    const sessionUser = {...member(1006, "User"), memberContactId: 6}
    const observer = member(11, "Oscar", T.GroupMemberRole.Observer)
    const answer = item(57, "Tests pass: 212 of 212.\n!- Done in 2.0 s!", {type: "groupSnd"})
    const prompt = item(46, "Run the tests", from(bob))
    for (const reacted of [
      reaction(sessionGroup, answer, observer, emoji("👍")),
      reaction(sessionGroup, answer, observer, emoji("🦄")),
      reaction(sessionGroup, answer, sessionUser, emoji("👍")),
      reaction(sessionGroup, answer, sessionUser, emoji("🦄")),
      reaction(sessionGroup, answer, bob, emoji("👍"), false),
      reaction(sessionGroup, answer, bob, emoji("🦄"), false),
      reaction(groupChat(hub.main["group"]), answer, bob, emoji("👍")),
      reaction(groupChat(hub.main["group"]), answer, bob, emoji("🦄")),
      reaction(sessionGroup, answer, bob, emoji("👍")),
      reaction(sessionGroup, prompt, invitedAlice, emoji("👎")),
    ]) await hub["onEvent"](reacted)
    await until(() => lines.length === 2)
    expect(lines).toEqual([
      {prompt: {text: "> Tests pass: 212 of 212.\n👍", from: "Bob", item: 57, replyTo: {item: 57, from: "agent"}}},
      {prompt: {text: "> Run the tests\n👎", from: "Alice", item: 46, replyTo: {item: 46, from: "Bob"}}},
    ])
    expect(answers(chat)).toEqual([])
  })

  it("passes a reaction with an emoji of the apps, and replies to another reaction that it is not supported, without passing it", async () => {
    const chat = new FakeChat()
    const {hub, lines} = await channel(chat)
    const answer = (n: number) => item(n, "Tests pass.", {type: "groupSnd"})
    const unknown = [emoji("️"), emoji("❤️"), emoji("🦄"), emoji("Line one\nLine two"), {type: "custom", value: "👍"}, {type: "unknown", tag: "custom", json: {type: "custom", value: "👍"}}]
    await hub["onEvent"](reaction(sessionGroup, answer(57), bob, emoji("✅")))
    for (const [i, reacted] of unknown.entries()) await hub["onEvent"](reaction(sessionGroup, answer(60 + i), bob, reacted))
    await hub["onEvent"](reaction(sessionGroup, answer(57), bob, emoji("❤")))
    await until(() => lines.length === 2 && answers(chat).length === unknown.length)
    expect(lines.map(({prompt}) => prompt?.text)).toEqual(["> Tests pass.\n✅", "> Tests pass.\n❤"])
    expect(answers(chat)).toEqual(unknown.map((_, i) => [{text: "This reaction is not supported.", quotedItemId: 60 + i}]))
  })

  it("replies that a reaction is not supported once per member and reacted message, also after the reaction is removed and added again, and not to a reaction to that reply", async () => {
    const chat = new FakeChat()
    const {hub, lines} = await channel(chat)
    const answer = item(57, "Tests pass.", {type: "groupSnd"})
    const lint = item(58, "Lint passes.", {type: "groupSnd"})
    const refusal = item(70, "This reaction is not supported.", {type: "groupSnd"})
    for (const reacted of [
      reaction(sessionGroup, answer, bob, emoji("️")),
      reaction(sessionGroup, answer, bob, emoji("️"), false),
      reaction(sessionGroup, answer, bob, emoji("️")),
      reaction(sessionGroup, answer, bob, emoji("️"), false),
      reaction(sessionGroup, answer, bob, emoji("🦄")),
      reaction(sessionGroup, answer, invitedAlice, emoji("🦄")),
      reaction(sessionGroup, lint, bob, emoji("🦄")),
      reaction(sessionGroup, refusal, bob, emoji("🦄")),
      reaction(sessionGroup, refusal, invitedAlice, emoji("️")),
      reaction(sessionGroup, answer, bob, emoji("✅")),
    ]) await hub["onEvent"](reacted)
    await until(() => lines.length === 1)
    expect(lines.map(({prompt}) => prompt?.text)).toEqual(["> Tests pass.\n✅"])
    expect(answers(chat)).toEqual([57, 57, 58].map(quotedItemId => [{text: "This reaction is not supported.", quotedItemId}]))
  })

  const received = (...items: T.ChatItem[]): ChatEvent => ({type: "newChatItems", user, chatItems: items.map(ci => event(sessionGroup, ci))}) as unknown as ChatEvent
  const updated = (ci: T.ChatItem, edited = true): ChatEvent => ({type: "chatItemUpdated", user, chatItemUpdate: {...event(sessionGroup, {...ci, meta: {...ci.meta, itemEdited: edited}}), prevChatItem: ci}}) as unknown as ChatEvent
  const textUpdated = (chatItemId: number, text: string, sender: T.GroupMember, partial?: boolean): ChatEvent =>
    ({type: "chatItemTextUpdated", user, chatItemText: {chatInfo: sessionGroup, chatItemId, chatDir: from(sender), text, mentions: {}, userMention: false, mentionAdded: false, notify: false, ...(partial === undefined ? {} : {itemPartial: partial})}}) as unknown as ChatEvent

  it("passes an edit of a passed prompt with the same item and edited, with the quote line of a reply, once per new text, and nothing for an edit to a command, of a message not passed, of User's message or an update with the same text", async () => {
    const chat = new FakeChat()
    const {hub, session, lines} = await channel(chat)
    hub.userContactId = 6
    const sessionUser = {...member(1006, "User"), memberContactId: 6}
    const reply = (text: string): T.ChatItem => ({...item(44, text, from(invitedAlice)), quotedItem: {chatDir: from(bob), itemId: 35, sentAt: "", content: {type: "text", text: "Meet at 9"}}}) as unknown as T.ChatItem
    await hub["onEvent"](received(item(43, "Run the tests", from(invitedAlice)), reply("Who?"), item(47, "Fix the build", from(sessionUser))))
    await until(() => lines.length === 2)
    for (const update of [
      updated(item(43, "Run the unit tests", from(invitedAlice))),
      updated(item(43, "Run the unit tests", from(invitedAlice))),
      updated(reply("Who said it?")),
      updated(item(45, "Never passed", from(invitedAlice))),
      updated(item(43, "/'approve 1'", from(invitedAlice))),
      updated(item(47, "Fix the tests", from(sessionUser))),
      updated(item(43, "Run the unit tests", from(invitedAlice)), false),
    ]) await hub["onEvent"](update)
    await until(() => lines.length === 4)
    await session["delivery"]
    expect(lines).toEqual([
      {prompt: {text: "Run the tests", from: "Alice", item: 43}},
      {prompt: {text: "> Meet at 9\nWho?", from: "Alice", item: 44, replyTo: {item: 35, from: "Bob"}}},
      {prompt: {text: "Run the unit tests", from: "Alice", item: 43, edited: true}},
      {prompt: {text: "> Meet at 9\nWho said it?", from: "Alice", item: 44, replyTo: {item: 35, from: "Bob"}, edited: true}},
    ])
    expect(answers(chat)).toEqual([])
  })

  it("withdraws a member's newest prompt when its sender deletes it for everyone, also fully or by moderating it, and nothing for an older prompt, another member's moderation, User's message or a deletion while Claude Code is not attached, and posts nothing in the group", async () => {
    const chat = new FakeChat()
    const {hub, session, lines} = await channel(chat)
    hub.userContactId = 6
    const sessionUser = {...member(1006, "User"), memberContactId: 6}
    const deleted = (ci: T.ChatItem, mark?: T.CIDeleted): ChatEvent =>
      ({type: "chatItemsDeleted", user, chatItemDeletions: [{deletedChatItem: event(sessionGroup, ci), ...(mark === undefined ? {} : {toChatItem: event(sessionGroup, {...ci, meta: {...ci.meta, itemDeleted: mark}})})}], byUser: false, timed: false}) as unknown as ChatEvent
    const bySender: T.CIDeleted = {type: "deleted", chatType: T.ChatType.Group}
    const prompts = [item(43, "Run the tests", from(invitedAlice)), item(44, "Fix the build", from(invitedAlice)), item(45, "Lint it", from(bob)), item(47, "Fix the tests", from(sessionUser))]
    await hub["onEvent"](received(...prompts))
    await until(() => lines.length === 3)
    for (const deletion of [
      deleted(prompts[0], bySender),
      deleted(prompts[2], {type: "moderated", byGroupMember: invitedAlice}),
      deleted(prompts[3], bySender),
      deleted(prompts[1], bySender),
      deleted(prompts[2]),
    ]) await hub["onEvent"](deletion)
    await session["delivery"]
    expect(lines.slice(3)).toEqual([{withdrawn: {item: 44, from: "Alice"}}, {withdrawn: {item: 45, from: "Bob"}}])
    await hub["onEvent"](received(item(48, "Run it again", from(bob))))
    await until(() => lines.length === 6)
    await hub["onEvent"](deleted(item(48, "Run it again", from(bob)), {type: "moderated", byGroupMember: bob}))
    await session["delivery"]
    expect(lines.at(-1)).toEqual({withdrawn: {item: 48, from: "Bob"}})
    await hub["onEvent"](received(item(49, "Once more", from(bob))))
    await until(() => lines.length === 8)
    session.onLine = undefined
    await hub["onEvent"](deleted(item(49, "Once more", from(bob)), bySender))
    await session["delivery"]
    session.onLine = line => lines.push(line)
    expect(lines.filter(line => line.withdrawn !== undefined)).toHaveLength(3)
    expect(answers(chat)).toEqual([])
  })

  it("passes a message typed in live mode once, at its final version, and an edit after it as edited", async () => {
    const chat = new FakeChat()
    const {hub, lines} = await channel(chat)
    await hub["onEvent"](received(item(50, "Ru", from(invitedAlice), {live: true})))
    await hub["onEvent"](updated(item(50, "Run th", from(invitedAlice), {live: true}), false))
    await hub["onEvent"](updated(item(50, "Run the tests", from(invitedAlice), {live: false}), false))
    await until(() => lines.length === 1)
    await hub["onEvent"](updated(item(50, "Run all tests", from(invitedAlice), {live: false})))
    await until(() => lines.length === 2)
    expect(lines).toEqual([
      {prompt: {text: "Run the tests", from: "Alice", item: 50}},
      {prompt: {text: "Run all tests", from: "Alice", item: 50, edited: true}},
    ])
  })

  it("passes a long message once, with its whole text", async () => {
    const chat = new FakeChat()
    const {hub, lines} = await channel(chat)
    await hub["onEvent"](received(item(55, "Run the", from(invitedAlice), {partial: true})))
    await hub["onEvent"](textUpdated(55, "Run the unit", invitedAlice, true))
    await hub["onEvent"](textUpdated(55, "Run the unit tests", invitedAlice))
    await until(() => lines.length === 1)
    expect(lines).toEqual([{prompt: {text: "Run the unit tests", from: "Alice", item: 55}}])
  })

  it("passes an edit of a long message as an edit, with its whole text", async () => {
    const chat = new FakeChat()
    const {hub, lines} = await channel(chat)
    await hub["onEvent"](received(item(58, "Run the", from(invitedAlice), {partial: true})))
    await hub["onEvent"](textUpdated(58, "Run the tests", invitedAlice))
    await until(() => lines.length === 1)
    await hub["onEvent"](updated(item(58, "Run all", from(invitedAlice), {partial: true})))
    await hub["onEvent"](textUpdated(58, "Run all tests", invitedAlice))
    await until(() => lines.length === 2)
    expect(lines).toEqual([
      {prompt: {text: "Run the tests", from: "Alice", item: 58}},
      {prompt: {text: "Run all tests", from: "Alice", item: 58, edited: true}},
    ])
  })

  it("passes the start of a member's long message whose rest never comes before that member's next message", async () => {
    const chat = new FakeChat()
    const {hub, lines} = await channel(chat)
    await hub["onEvent"](received(item(56, "Run the", from(invitedAlice), {partial: true})))
    await hub["onEvent"](received(item(57, "Status?", from(invitedAlice))))
    await until(() => lines.length === 2)
    expect(lines).toEqual([
      {prompt: {text: "Run the", from: "Alice", item: 56}},
      {prompt: {text: "Status?", from: "Alice", item: 57}},
    ])
  })

  it("passes the current text of a member's pending live message before that member's next message, not before another member's, and its later final version as an edit", async () => {
    const chat = new FakeChat()
    const {hub, lines} = await channel(chat)
    await hub["onEvent"](received(item(60, "Ru", from(invitedAlice), {live: true})))
    await hub["onEvent"](updated(item(60, "Run th", from(invitedAlice), {live: true}), false))
    await hub["onEvent"](received(item(61, "Status?", from(invitedAlice))))
    await hub["onEvent"](received(item(62, "Hel", from(invitedAlice), {live: true})))
    await hub["onEvent"](received(item(63, "Hi", from(bob))))
    await until(() => lines.length === 3)
    await hub["onEvent"](updated(item(62, "Hello", from(invitedAlice), {live: false}), false))
    await hub["onEvent"](updated(item(60, "Run the tests", from(invitedAlice), {live: false}), false))
    await until(() => lines.length === 5)
    expect(lines).toEqual([
      {prompt: {text: "Run th", from: "Alice", item: 60}},
      {prompt: {text: "Status?", from: "Alice", item: 61}},
      {prompt: {text: "Hi", from: "Bob", item: 63}},
      {prompt: {text: "Hello", from: "Alice", item: 62}},
      {prompt: {text: "Run the tests", from: "Alice", item: 60, edited: true}},
    ])
  })

  it("quotes in the prompt of a reaction to a reply the reacted message, not the message that the reply quotes", async () => {
    const chat = new FakeChat()
    const {hub, lines} = await channel(chat)
    const reply = {...item(60, "Agreed", from(bob)), quotedItem: {chatDir: {type: "groupSnd"}, itemId: 41, sentAt: "", content: {type: "text", text: "Fixed."}}} as unknown as T.ChatItem
    await hub["onEvent"](reaction(sessionGroup, reply, invitedAlice, emoji("👍")))
    await until(() => lines.length === 1)
    expect(lines).toEqual([{prompt: {text: "> Agreed\n👍", from: "Alice", item: 60, replyTo: {item: 60, from: "Bob"}}}])
  })

  it("quotes a reacted image or video without a caption by its type and file name, and receives no file of the reacted message", async () => {
    const chat = new FakeChat()
    const {hub, lines} = await channel(chat)
    const media = (n: number, msgContent: object, fileName: string): T.ChatItem => {
      const offered = fileItem(n, msgContent, {type: "rcvInvitation"}, {chatDir: from(bob), fileId: n})
      return {...offered, file: {...offered.file!, fileName}}
    }
    await hub["onEvent"](reaction(sessionGroup, media(61, {type: "image", text: "", image: ""}, "IMG_2041.jpg"), invitedAlice, emoji("❤")))
    await hub["onEvent"](reaction(sessionGroup, media(62, {type: "video", text: "", image: "", duration: 5}, "ride.mp4"), invitedAlice, emoji("🚀")))
    await until(() => lines.length === 2)
    expect(lines).toEqual([
      {prompt: {text: "> image: IMG_2041.jpg\n❤", from: "Alice", item: 61, replyTo: {item: 61, from: "Bob"}}},
      {prompt: {text: "> video: ride.mp4\n🚀", from: "Alice", item: 62, replyTo: {item: 62, from: "Bob"}}},
    ])
    expect(chat.commands.filter(command => command.startsWith("/freceive"))).toEqual([])
  })

  it("quotes the reacted message in the opening message of a reaction's turn, which the answer fills, Claude's own answer included, unless the reacted message is still the group's last item", async () => {
    const chat = new FakeChat()
    const {hub, session} = await channel(chat)
    await hub["onEvent"](reaction(sessionGroup, item(57, "Tests pass.", {type: "groupSnd"}), bob, emoji("👍")))
    await until(() => session["pushed"].length === 1)
    await session.turn({id: id1, prompt: '<channel source="plugin:simplex:simplex" from="Bob" item="57" reply_to="57" reply_to_from="agent">\n> Tests pass.\n👍\n</channel>', typed: false})
    await session.turn({id: id1, answer: "Thanks."})
    const linted = item(58, "Lint passes.", {type: "groupSnd"})
    chat.chats.get("#20")!.items.push(linted)
    await hub["onEvent"](reaction(sessionGroup, linted, bob, emoji("👍")))
    await until(() => session["pushed"].length === 1)
    await session.turn({id: id1, prompt: '<channel source="plugin:simplex:simplex" from="Bob" item="58" reply_to="58" reply_to_from="agent">\n> Lint passes.\n👍\n</channel>', typed: false})
    await session.turn({id: id1, answer: "Thanks again."})
    expect(shown(chat)).toEqual([ended("Thanks.", 57), ended("Thanks again.", undefined)])
  })

  it("replies with priority 1 that the session is not running to a reaction, quoting the reacted message", async () => {
    const chat = new FakeChat()
    const {hub, session, lines} = await channel(chat)
    session.onLine = undefined
    await hub["onEvent"](reaction(sessionGroup, item(57, "Tests pass.", {type: "groupSnd"}), bob, emoji("👍")))
    await until(() => answers(chat).length === 1)
    expect(answers(chat)).toEqual([[{text: "Session 1 is not running.", quotedItemId: 57}]])
    expect(priorities(chat)).toEqual([[1]])
    expect(lines).toEqual([])
  })

  it("leaves a pending tool-use card pending when an approver reacts to it, and passes the reaction as a prompt", async () => {
    const chat = new FakeChat()
    const {hub, session, lines} = await channel(chat)
    session.permission({id: id1, requestId: "abcde", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
    await until(() => session.actions.pending()[0]?.card !== undefined)
    const [{card}] = session.actions.pending()
    await hub["onEvent"](reaction(sessionGroup, item(card!, sentTo(chat, 20)[0], {type: "groupSnd"}), invitedAlice, emoji("👍")))
    await until(() => lines.length === 1)
    expect(lines).toEqual([{prompt: {text: "> I want to use `Bash`: `Run shell command`…\n👍", from: "Alice", item: card, replyTo: {item: card, from: "agent"}}}])
    expect(session.actions.pending().map(({tool, state}) => [tool, state])).toEqual([["permission", "pending"]])
    expect(chat.updates).toEqual([])
  })

  it("matches each channel tag of a turn's prompt to one pushed prompt, so two equal reactions to one message are quoted in their own turns", async () => {
    const chat = new FakeChat()
    const {hub, session} = await channel(chat)
    const answer = item(57, "Tests pass.", {type: "groupSnd"})
    await hub["onEvent"](reaction(sessionGroup, answer, bob, emoji("👍")))
    await hub["onEvent"](reaction(sessionGroup, answer, invitedAlice, emoji("👍")))
    await until(() => session["pushed"].length === 2)
    const reacted = (name: string): string => `<channel source="plugin:simplex:simplex" from="${name}" item="57" reply_to="57" reply_to_from="agent">\n> Tests pass.\n👍\n</channel>`
    await session.turn({id: id1, at: 1, prompt: reacted("Bob"), typed: false})
    await session.turn({id: id1, at: 2, answer: "Thanks, Bob."})
    await session.turn({id: id1, at: 3, prompt: reacted("Alice"), typed: false})
    await session.turn({id: id1, at: 4, answer: "Thanks, Alice."})
    expect(shown(chat)).toEqual([endedIn("Thanks, Bob.", "1 ms", 57), endedIn("Thanks, Alice.", "1 ms", 57)])
  })

  it("shows the model and effort in the group description, posts terminal prompts as User except pushed ones, raw or in this channel's tag, and prompts made only of this channel's tags, and answers as Claude in the opening message of the turn, quoting the owner's prompt", async () => {
    const chat = new FakeChat()
    const {hub, session} = await channel(chat)
    const posts: string[][] = []
    hub.user = {post: async (n: number, parts: string[]) => void posts.push([String(n), ...parts])} as unknown as User
    const described = () => chat.profiles.filter(({groupId}) => groupId === 20).map(({groupProfile}) => groupProfile.shortDescr)
    await session.turn({id: id1, model: "claude-opus-5"})
    await session.turn({id: id1, answer: "", effort: "high"})
    await session.turn({id: id1, answer: "", effort: "high"})
    await session.turn({id: id1, model: "claude-sonnet-5"})
    expect(described()).toEqual(["claude-opus-5", "claude-opus-5 · effort high", "claude-sonnet-5 · effort high"])
    session.onMessage(event(sessionGroup, item(42, "Fix the build", from(invitedAlice))))
    await until(() => session["pushed"].length === 1)
    await session.turn({id: id1, prompt: tag(42, "Fix the build")})
    await session.turn({id: id1, answer: "Fixed."})
    session.onMessage(event(sessionGroup, item(43, "Run the tests", from(invitedAlice))))
    await until(() => session["pushed"].length === 1)
    await session.turn({id: id1, prompt: "Run the tests"})
    await session.turn({id: id1, answer: "Tests pass."})
    await session.turn({id: id1, prompt: tag(41, "Fix the build")})
    await session.turn({id: id1, prompt: '<channel source="plugin:other:other" from="Alice" item="42">\nFix the build\n</channel>'})
    await session.turn({id: id1, prompt: "/compact"})
    await session.turn({id: id1, prompt: "Run the tests"})
    await session.turn({id: id1, answer: `${"é".repeat(7481)}ok`})
    expect(posts.map(([, text]) => text)).toEqual(['<channel source="plugin:other:other" from="Alice" item="42">\nFix the build\n</channel>', "Run the tests"])
    await session["finalizing"]
    expect(shown(chat)).toEqual([
      ended("Fixed.", 42),
      ended("Tests pass.", 43),
      {text: "⏹️ Stopped", quotedItemId: undefined},
      {text: "é".repeat(7481), quotedItemId: undefined},
      ended("ok"),
    ])
  })

  it("keeps the model and the effort of the request whose hook started last, also when an older request arrives later", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const described = () => chat.profiles.filter(({groupId}) => groupId === 20).map(({groupProfile}) => groupProfile.shortDescr)
    await session.turn({id: id1, at: 2, model: "claude-sonnet-5"})
    await session.turn({id: id1, at: 1, answer: "Done.", model: "claude-opus-5"})
    expect(described()).toEqual(["claude-sonnet-5"])
    await session.turn({id: id1, at: 4, answer: "Done.", model: "claude-opus-5"})
    expect(described()).toEqual(["claude-sonnet-5", "claude-opus-5"])
    await session.turn({id: id1, at: 3, model: "claude-haiku-5"})
    expect(described()).toEqual(["claude-sonnet-5", "claude-opus-5"])
    await session.turn({id: id1, at: 6, prompt: "Think harder", effort: "high"})
    await session.turn({id: id1, at: 5, answer: "Done.", effort: "low"})
    expect(described().at(-1)).toBe("claude-opus-5 · effort high")
    await session.turn({id: id1, at: 8, answer: "Done.", effort: "max"})
    await session.turn({id: id1, at: 7, model: "claude-opus-5", effort: "low"})
    expect(described()).toEqual(["claude-sonnet-5", "claude-opus-5", "claude-opus-5 · effort high", "claude-opus-5 · effort max"])
    await session.turn({id: id1, model: "claude-sonnet-5"})
    expect(described().at(-1)).toBe("claude-sonnet-5 · effort max")
  })

  it("keeps the model of a hook that started while a title was held, when the title's model comes later with the older time of its hook", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const described = () => chat.profiles.filter(({groupId}) => groupId === 20).map(({groupProfile}) => groupProfile.shortDescr)
    await session.turn({id: id1, at: 7, answer: "Done.", model: "claude-sonnet-5"})
    await session.turn({id: id1, at: 5, model: "claude-opus-5"})
    expect(described()).toEqual(["claude-sonnet-5"])
  })

  it("posts as User only the prompts a person typed, keeps a turn record for every prompt, and quotes an owner's prompt in its answer", async () => {
    const chat = new FakeChat()
    const {hub, session} = await channel(chat)
    const posts: string[] = []
    hub.user = {post: async (_n: number, parts: string[]) => void posts.push(parts.join(""))} as unknown as User
    await ownerPrompt(session, 42, "Fix the build")
    await session.turn({id: id1, at: 1, prompt: tag(42, "Fix the build"), typed: false})
    await session.turn({id: id1, at: 2, answer: "Fixed."})
    await session.turn({id: id1, at: 3, prompt: "<task-notification>\n<task-id>b1</task-id>\n</task-notification>", typed: false})
    await session.turn({id: id1, at: 4, answer: "Noted."})
    await session.turn({id: id1, at: 5, prompt: "Run the tests", typed: true})
    await session.turn({id: id1, at: 6, answer: "Tests pass."})
    await session.turn({id: id1, at: 7, prompt: "Run the linter"})
    expect(posts).toEqual(["Run the tests", "Run the linter"])
    expect(shown(chat)).toEqual([
      endedIn("Fixed.", "1 ms", 42),
      endedIn("Noted.", "1 ms"),
      endedIn("Tests pass.", "1 ms"),
      {text: "", quotedItemId: undefined},
    ])
    expect(session["turns"]).toEqual([{at: 7, item: null}])
  })

  it("posts the note of Claude Code's own prompt as Claude without a quote, and the answer of the turn it starts without a quote", async () => {
    const chat = new FakeChat()
    const {hub, session} = await channel(chat)
    const posts: string[] = []
    hub.user = {post: async (_n: number, parts: string[]) => void posts.push(parts.join(""))} as unknown as User
    const note = '✅ Background command "Build" completed (exit code 0)'
    await ownerPrompt(session, 42, "Fix the build")
    await session.turn({id: id1, at: 1, prompt: tag(42, "Fix the build"), typed: false})
    await session.turn({id: id1, at: 2, answer: "Fixed."})
    await session.turn({id: id1, at: 3, prompt: "<task-notification>\n<task-id>b1</task-id>\n</task-notification>", typed: false, note})
    await session.turn({id: id1, at: 4, answer: "The build passed."})
    expect(posts).toEqual([])
    expect(shown(chat)).toEqual([endedIn("Fixed.", "1 ms", 42), {text: note, quotedItemId: undefined}, endedIn("The build passed.", "1 ms")])
  })

  it("keeps the turn's opening message and its open tool-use cards for a prompt that reaches the running turn, and adds a turn record for an owner's prompt among them", async () => {
    const chat = new FakeChat()
    const {hub, session} = await channel(chat)
    const posts: string[] = []
    hub.user = {post: async (_n: number, parts: string[]) => void posts.push(parts.join(""))} as unknown as User
    const note = '✅ Background command "Tests" completed (exit code 0)'
    await ownerPrompt(session, 42, "Fix the build")
    await session.turn({id: id1, at: 1, prompt: tag(42, "Fix the build"), typed: false})
    session.permission({id: id1, requestId: "abcde", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
    await until(() => sentTo(chat, 20).length === 2)
    const later = Date.now() + 1_000
    await session.turn({id: id1, at: later, prompt: "<task-notification>\n<task-id>b2</task-id>\n</task-notification>", typed: false, note, midTurn: true})
    await session.turn({id: id1, at: later + 1, prompt: "Also run the linter", typed: true, midTurn: true})
    expect(session.actions.pending().map(({tool}) => tool)).toEqual(["permission"])
    expect(chat.updates).toEqual([])
    await session.turn({id: id1, at: later + 2, answer: "Fixed, and the linter passes."})
    expect(posts).toEqual(["Also run the linter"])
    await until(() => chat.updates.length === 2)
    expect(shown(chat)).toEqual([{text: expect.stringMatching(/^Fixed, and the linter passes\.\n!- Done in /), quotedItemId: 42}, {text: "I want to use `Bash`: `Run shell command`\n`ls`\nEnded.", quotedItemId: undefined}, {text: note, quotedItemId: undefined}])
    await ownerPrompt(session, 43, "Deploy")
    await session.turn({id: id1, at: later + 3, prompt: tag(43, "Deploy"), typed: false})
    await ownerPrompt(session, 44, "and tag it")
    await session.turn({id: id1, at: later + 4, prompt: tag(44, "and tag it"), typed: false, midTurn: true})
    expect(session["turns"].map(({item}) => item?.meta.itemId)).toEqual([43, 44])
    await session.turn({id: id1, at: later + 5, answer: "Deployed and tagged."})
    expect(shown(chat).slice(3)).toEqual([endedIn("Deployed and tagged.", "2 ms", 43)])
  })

  const priorities = (chat: FakeChat) => chat.sent.filter(({chat: [, groupId]}) => groupId === 20).map(({messages}) => messages.map(message => (message as {priority?: number}).priority))

  it("posts the line of a step once at its end, silent, or as a silent live line 10 s after its start and updated at its end, and posts the end that arrives before its start, and nothing for that start", async () => {
    jest.useFakeTimers({doNotFake: ["nextTick", "setImmediate", "queueMicrotask"]})
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const posted = () => chat.sent.filter(({chat: [, groupId]}) => groupId === 20)
    const line = chat.nextItemId
    await session.turn({id: id1, at: 1, step: {id: "toolu_1", text: "💻 Run the tests"}})
    await jest.advanceTimersByTimeAsync(9_999)
    expect(posted()).toEqual([])
    await session.turn({id: id1, at: 2, step: {id: "toolu_1", text: "💻 Run the tests ✅ 2.0 s", end: true}})
    expect(posted()).toEqual([{chat: [T.ChatType.Group, 20], messages: [{msgContent: {type: "text", text: "💻 Run the tests ✅ 2.0 s"}, mentions: {}, priority: -1}]}])
    await session.turn({id: id1, at: 3, step: {id: "toolu_2", text: "🔍 Grep TODO"}})
    await jest.advanceTimersByTimeAsync(10_000)
    expect(posted().slice(1)).toEqual([{chat: [T.ChatType.Group, 20], messages: [{msgContent: {type: "text", text: "🔍 Grep TODO"}, mentions: {}, priority: -1}], live: true}])
    await session.turn({id: id1, at: 4, step: {id: "toolu_2", text: "🔍 Grep TODO ✅ 12 s", end: true}})
    expect(chat.updates).toEqual([{chatId: 20, itemId: line + 1, text: "🔍 Grep TODO ✅ 12 s"}])
    await session.turn({id: id1, at: 6, step: {id: "toolu_3", text: "📖 Read src/hook.ts ✅ 41 ms", end: true}})
    await session.turn({id: id1, at: 5, step: {id: "toolu_3", text: "📖 Read src/hook.ts"}})
    await jest.advanceTimersByTimeAsync(10_000)
    expect(posted().slice(2)).toEqual([{chat: [T.ChatType.Group, 20], messages: [{msgContent: {type: "text", text: "📖 Read src/hook.ts ✅ 41 ms"}, mentions: {}, priority: -1}]}])
    expect(chat.updates).toHaveLength(1)
  })

  it("posts the live line of a step without one before the first batch of a text whose hook started after the step's, and updates it at the step's end", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const line = chat.nextItemId
    await session.turn({id: id1, at: 1, step: {id: "toolu_1", text: "📖 Read a.ts"}})
    await session.turn({id: id1, at: 3, text: {message: "m1", index: 0, final: true, delta: "Found it."}})
    await session.turn({id: id1, at: 2, step: {id: "toolu_1", text: "📖 Read a.ts ✅ 41 ms", end: true}})
    await session["liveOrder"]
    expect(chat.sent.filter(({chat: [, groupId]}) => groupId === 20).map(({messages: [{msgContent}], live}) => [msgContent.text, live])).toEqual([["📖 Read a.ts", true], ["Found it.", true]])
    expect(chat.updates).toEqual([{chatId: 20, itemId: line, text: "📖 Read a.ts ✅ 41 ms"}])
  })

  it("ends the lines of steps without an end with their text at an answer, at a prompt that starts a turn, at the last detach and at the hub's stop, the live ones updated and the others posted, not at a prompt added to the running turn, and posts nothing for their later ends", async () => {
    jest.useFakeTimers({doNotFake: ["nextTick", "setImmediate", "queueMicrotask"]})
    const chat = new FakeChat()
    const {hub, session} = await channel(chat)
    const lines = chat.nextItemId
    const start = async (at: number, id: string, text: string): Promise<void> => {
      await session.turn({id: id1, at, step: {id, text}})
      await jest.advanceTimersByTimeAsync(10_000)
    }
    await start(1, "toolu_1", "💻 Run the tests")
    await session.turn({id: id1, at: 5, answer: ""})
    await session["finalizing"]
    await session.turn({id: id1, at: 6, step: {id: "toolu_1", text: "💻 Run the tests ✅ 2.0 s", end: true}})
    await start(7, "toolu_2", "📖 Read src/hook.ts")
    await session.turn({id: id1, at: 8, prompt: "<task-notification>\n<task-id>b1</task-id>\n</task-notification>", typed: false, midTurn: true})
    await start(9, "toolu_3", "✏️ Edit src/hub.ts")
    await session.turn({id: id1, at: 9, prompt: "Then lint it.", typed: false})
    await session["finalizing"]
    await start(10, "toolu_4", "🤖 Agent: Review")
    await session.endLive()
    await session.turn({id: id1, at: 11, step: {id: "toolu_5", text: "✏️ Write rfcs/steps.md"}})
    await hub.stop()
    expect(chat.updates).toEqual([
      {chatId: 20, itemId: lines, text: "💻 Run the tests"},
      {chatId: 20, itemId: lines + 1, text: "📖 Read src/hook.ts"},
      {chatId: 20, itemId: lines + 2, text: "✏️ Edit src/hub.ts"},
      {chatId: 20, itemId: lines + 3, text: "🤖 Agent: Review"},
    ])
    expect(chat.sent.filter(({chat: [, groupId]}) => groupId === 20).map(({messages: [{msgContent}], live}) => [msgContent.text, live])).toEqual([
      ["💻 Run the tests", true],
      ["📖 Read src/hook.ts", true],
      ["✏️ Edit src/hub.ts", true],
      ["🤖 Agent: Review", true],
      ["✏️ Write rfcs/steps.md", undefined],
    ])
  })

  it("posts the note of Claude Code's prompt and every part of an answer but the last as silent, and the last part with the end line in small print as important", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    await session.turn({id: id1, at: 1, prompt: "<task-notification>\n<task-id>b1</task-id>\n</task-notification>", typed: false, note: '✅ Background command "Build" completed (exit code 0)'})
    await session.turn({id: id1, at: 2, answer: "a".repeat(20_000)})
    await session.turn({id: id1, at: 3, answer: "Done."})
    expect(priorities(chat)).toEqual([[-1], [-1, 1], [1]])
    expect(answers(chat).flat().slice(2).map(({text}) => text)).toEqual([`${"a".repeat(5038)}\n!- Done in 1 ms!`, "Done.\n!- Done!"])
  })

  it("posts the end line with the turn's usage and the weekly usage and the days passed of the week of the newest report, without the 5-hour window and leaving out a week whose reset time has passed, in small print as the last line of the answer, as important", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const usage = "2 min 13 s · 1.6K output tokens · 535K tokens in context"
    const later = Date.now() / 1_000 + 3_600
    await session.turn({id: id1, at: 1, answer: "Fixed.", usage})
    await session.turn({id: id1, at: 3, effort: "high", limits: {fiveHour: {percent: 34.7, resetsAt: later}, week: {percent: 61, resetsAt: later}}})
    await session.turn({id: id1, at: 2, limits: {week: {percent: 99, resetsAt: later}}})
    await session.turn({id: id1, at: 4, answer: "Tests pass.", usage})
    await session.turn({id: id1, at: 5, limits: {fiveHour: {percent: 80, resetsAt: later}, week: {percent: 62, resetsAt: Date.now() / 1_000 - 1}}})
    await session.turn({id: id1, at: 6, answer: "Lint passes."})
    expect(sentTo(chat, 20)).toEqual([`Fixed.\n!- Done in ${usage}!`, `Tests pass.\n!- Done in ${usage} · week:\xa061%\xa06.9d!`, "Lint passes.\n!- Done!"])
    expect(priorities(chat)).toEqual([[1], [1], [1]])
  })

  it("ends the end line with the machine's free memory and the free disk of the data folder at the answer's time, each with ❗️ when low inside one small-print span, and reads the data folder of the hub", async () => {
    const chat = new FakeChat()
    const {hub, session} = await channel(chat)
    const machines = [
      {memoryFree: 12_400_000_000, memoryTotal: 32_000_000_000, diskFree: 7_380_000_000},
      {memoryFree: 1_500_000_000, memoryTotal: 32_000_000_000, diskFree: 3_400_000_000},
      {memoryFree: 9_900_000_000, memoryTotal: 16_000_000_000},
    ]
    hub.machine = () => machines.shift()
    const later = Date.now() / 1_000 + 3_600
    await session.turn({id: id1, at: 1, limits: {fiveHour: {percent: 34.7, resetsAt: later}, week: {percent: 61, resetsAt: later}}})
    await session.turn({id: id1, at: 2, answer: "Fixed.", usage: "2 min 51 s · 16K output tokens · 673K tokens in context"})
    await session.turn({id: id1, at: 3, answer: "Tests pass."})
    await session.turn({id: id1, at: 4, answer: "Lint passes."})
    await session.turn({id: id1, at: 5, answer: "Deployed."})
    expect(sentTo(chat, 20)).toEqual([
      "Fixed.\n!- Done in 2 min 51 s · 16K output tokens · 673K tokens in context · week:\xa061%\xa06.9d · RAM 12 GB free · disk 7.3 GB free!",
      "Tests pass.\n!- Done · week:\xa061%\xa06.9d · RAM 1.5 GB free❗️ · disk 3.4 GB free❗️!",
      "Lint passes.\n!- Done · week:\xa061%\xa06.9d · RAM 9.9 GB free!",
      "Deployed.\n!- Done · week:\xa061%\xa06.9d!",
    ])
    const warned = sentTo(chat, 20)[1].split("\n")[1]
    expect(warned).toMatch(/^!- [^!\n]+!$/)
    expect([...warned.matchAll(/❗️/g)]).toHaveLength(2)
    const real = new (Hub as unknown as HubConstructor)(chat.api(), user, root, 23, group(10, "SimpleX MCP", self), "SimpleX MCP").machine()
    expect(real?.diskFree).toBeGreaterThan(0)
    expect(real?.memoryFree).toBeGreaterThan(0)
  })

  it("posts a line when the model switches and when a known effort level changes, before the other posts of the request, and none for a first value, a model of an answer or a value older than the one taken last", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    await session.turn({id: id1, at: 1, model: "claude-opus-5[1m]"})
    await session.turn({id: id1, at: 2, answer: "Done.", effort: "high"})
    await session.turn({id: id1, at: 3, model: "claude-sonnet-5", switched: true})
    await session.turn({id: id1, at: 4, answer: "Done.", model: "claude-haiku-5"})
    await session.turn({id: id1, at: 6, effort: "max"})
    await session.turn({id: id1, at: 3.5, model: "claude-opus-5", switched: true, effort: "low"})
    await session.turn({id: id1, at: 7, answer: "Done.", effort: "low"})
    expect(sentTo(chat, 20)).toEqual(["Done.\n!- Done!", "!- Model changed to claude-sonnet-5!", "Done.\n!- Done!", "!- Effort changed to max!", "!- Effort changed to low!", "Done.\n!- Done!"])
    expect(priorities(chat)).toEqual([[1], [-1], [1], [-1], [-1], [1]])
    expect(chat.profiles.filter(({groupId}) => groupId === 20).at(-1)!.groupProfile.shortDescr).toBe("claude-haiku-5 · effort low")
  })

  it("posts a note of the service in small print with priority -1", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    await session.postNote("▶️ Claude Code started (process 300).")
    expect(sentTo(chat, 20)).toEqual(["!- ▶️ Claude Code started (process 300).!"])
    expect(priorities(chat)).toEqual([[-1]])
  })

  it("takes the effort level only from the status line once it reports, so the level of one turn in a hook, as after ultrathink, posts no line, and a change in the status line posts one", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    await session.turn({id: id1, at: 1, answer: "Done.", effort: "medium"})
    await session.turn({id: id1, at: 2, effort: "medium", statusLine: true})
    await session.turn({id: id1, at: 3, step: {id: "t1", text: "💻 Run the tests"}, effort: "xhigh"})
    await session.turn({id: id1, at: 4, effort: "medium", statusLine: true})
    await session.turn({id: id1, at: 5, answer: "Fixed.", effort: "xhigh"})
    await session.turn({id: id1, at: 6, effort: "high", statusLine: true})
    await session["finalizing"]
    expect(sentTo(chat, 20)).toEqual(["Done.\n!- Done!", "💻 Run the tests", "Fixed.\n!- Done!", "!- Effort changed to high!"])
    expect(chat.profiles.filter(({groupId}) => groupId === 20).map(({groupProfile}) => groupProfile.shortDescr)).toEqual(["effort medium", "effort high"])
  })

  it("keeps the shown model with [1m] and its description when an answer's model is that model without [1m]", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const described = () => chat.profiles.filter(({groupId}) => groupId === 20).map(({groupProfile}) => groupProfile.shortDescr)
    await session.turn({id: id1, at: 1, model: "claude-opus-5[1m]"})
    await session.turn({id: id1, at: 2, answer: "Done.", model: "claude-opus-5"})
    expect(described()).toEqual(["claude-opus-5[1m]"])
    expect(readSessionFile(sessionFolder(root, id1))?.model).toBe("claude-opus-5[1m]")
    await session.turn({id: id1, at: 3, answer: "Done.", model: "claude-sonnet-5"})
    expect(described()).toEqual(["claude-opus-5[1m]", "claude-sonnet-5"])
  })

  it("updates the live line of a step at its end and at the end of the steps also while the send of its start is in flight, and sends the starts in their order", async () => {
    jest.useFakeTimers({doNotFake: ["nextTick", "setImmediate", "queueMicrotask"]})
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const send = chat.apiSendMessages.bind(chat)
    const held: (() => void)[] = []
    chat.apiSendMessages = (target, messages, live) => (live === true ? new Promise(resolve => held.push(() => resolve(send(target, messages, live)))) : send(target, messages, live))
    const lines = chat.nextItemId
    await session.turn({id: id1, at: 1, step: {id: "toolu_1", text: "💻 Run the tests"}})
    await session.turn({id: id1, at: 3, step: {id: "toolu_2", text: "📖 Read src/hook.ts"}})
    await jest.advanceTimersByTimeAsync(10_000)
    const ended = session.turn({id: id1, at: 2, step: {id: "toolu_1", text: "💻 Run the tests ✅ 2.0 s", end: true}})
    const stepsEnded = session.endSteps()
    expect(held).toHaveLength(1)
    held[0]()
    await jest.advanceTimersByTimeAsync(0)
    expect(held).toHaveLength(2)
    held[1]()
    await Promise.all([ended, stepsEnded])
    expect(sentTo(chat, 20)).toEqual(["💻 Run the tests", "📖 Read src/hook.ts"])
    expect(chat.updates).toEqual([
      {chatId: 20, itemId: lines, text: "💻 Run the tests ✅ 2.0 s"},
      {chatId: 20, itemId: lines + 1, text: "📖 Read src/hook.ts"},
    ])
  })

  it("logs a failed update of a step's live line and a failed send of its start, and posts nothing more for them", async () => {
    jest.useFakeTimers({doNotFake: ["nextTick", "setImmediate", "queueMicrotask"]})
    const errors: string[] = []
    jest.spyOn(process.stderr, "write").mockImplementation(text => (errors.push(String(text).trimEnd()), true))
    const chat = new FakeChat()
    const {session} = await channel(chat)
    chat.apiUpdateChatItem = async () => Promise.reject(new Error("invalid chat item update"))
    await session.turn({id: id1, at: 1, step: {id: "toolu_1", text: "💻 Run the tests"}})
    await jest.advanceTimersByTimeAsync(10_000)
    await session.turn({id: id1, at: 2, step: {id: "toolu_1", text: "💻 Run the tests ✅ 2.0 s", end: true}})
    const send = chat.apiSendMessages.bind(chat)
    chat.apiSendMessages = async (target, messages, live) => (live === true ? Promise.reject(new Error("network")) : send(target, messages, live))
    await session.turn({id: id1, at: 3, step: {id: "toolu_2", text: "📖 Read src/hook.ts"}})
    await jest.advanceTimersByTimeAsync(10_000)
    await session.turn({id: id1, at: 4, step: {id: "toolu_2", text: "📖 Read src/hook.ts ✅ 41 ms", end: true}})
    expect(sentTo(chat, 20)).toEqual(["💻 Run the tests"])
    expect(errors).toEqual(["steps of session 1: invalid chat item update", "steps of session 1: network"])
  })

  it("ends the live line of a step 23 hours after its start, before the core refuses its update, and posts its later end as a new silent line", async () => {
    jest.useFakeTimers({doNotFake: ["nextTick", "setImmediate", "queueMicrotask"]})
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const line = chat.nextItemId
    await session.turn({id: id1, at: 1, step: {id: "toolu_1", text: "💻 Run the tests"}})
    await jest.advanceTimersByTimeAsync(23 * 3_600_000 - 1)
    expect(chat.updates).toEqual([])
    await jest.advanceTimersByTimeAsync(1)
    expect(chat.updates).toEqual([{chatId: 20, itemId: line, text: "💻 Run the tests"}])
    await session.turn({id: id1, at: 2, step: {id: "toolu_1", text: "💻 Run the tests ✅ 25 h 0 min", end: true}})
    expect(sentTo(chat, 20)).toEqual(["💻 Run the tests", "💻 Run the tests ✅ 25 h 0 min"])
    expect(priorities(chat)).toEqual([[-1], [-1]])
    expect(chat.updates).toHaveLength(1)
  })

  it("ends a live line 23 hours after its start by the wall clock, which runs on while the machine sleeps, at the next check of the minute or at the end of its step, and posts that end as a new silent line", async () => {
    jest.useFakeTimers({doNotFake: ["nextTick", "setImmediate", "queueMicrotask"]})
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const line = chat.nextItemId
    await session.turn({id: id1, at: 1, step: {id: "toolu_1", text: "💻 Run the tests"}})
    jest.setSystemTime(Date.now() + 23 * 3_600_000)
    expect(chat.updates).toEqual([])
    await jest.advanceTimersByTimeAsync(60_000)
    expect(chat.updates).toEqual([{chatId: 20, itemId: line, text: "💻 Run the tests"}])
    await session.turn({id: id1, at: 2, step: {id: "toolu_2", text: "📖 Read src/hook.ts"}})
    await jest.advanceTimersByTimeAsync(10_000)
    jest.setSystemTime(Date.now() + 23 * 3_600_000)
    await session.turn({id: id1, at: 3, step: {id: "toolu_2", text: "📖 Read src/hook.ts ✅ 23 h 0 min", end: true}})
    expect(chat.updates).toEqual([
      {chatId: 20, itemId: line, text: "💻 Run the tests"},
      {chatId: 20, itemId: line + 1, text: "📖 Read src/hook.ts"},
    ])
    expect(sentTo(chat, 20)).toEqual(["💻 Run the tests", "📖 Read src/hook.ts", "📖 Read src/hook.ts ✅ 23 h 0 min"])
    expect(priorities(chat)).toEqual([[-1], [-1], [-1]])
  })

  it("closes the core at the hub's stop only after the updates of the lines that the end of the steps at the last detach started", async () => {
    jest.useFakeTimers({doNotFake: ["nextTick", "setImmediate", "queueMicrotask"]})
    const chat = new FakeChat()
    const {hub, session} = await channel(chat)
    const events: string[] = []
    await session.turn({id: id1, at: 1, step: {id: "toolu_1", text: "💻 Run the tests"}})
    await jest.advanceTimersByTimeAsync(10_000)
    const update = chat.apiUpdateChatItem.bind(chat)
    const held: (() => void)[] = []
    chat.apiUpdateChatItem = (...args) => new Promise(resolve => held.push(() => resolve(update(...args).then(item => (events.push("updated"), item)))))
    chat.close = async () => void events.push("closed")
    void session.endLive()
    const stopped = hub.stop()
    await jest.advanceTimersByTimeAsync(0)
    expect(held).toHaveLength(1)
    expect(events).toEqual([])
    held[0]()
    await stopped
    expect(events).toEqual(["updated", "closed"])
  })

  it("opens an empty silent live message at a prompt that starts a turn, replying to the owner's prompt and after User's post of a typed prompt, and none for a prompt added to the running turn, a command or Claude Code's own prompt", async () => {
    const chat = new FakeChat()
    const {hub, session} = await channel(chat)
    const posted: string[] = []
    hub.user = {post: async (_n: number, parts: string[]) => void posted.push(`User: ${parts.join("")}`)} as unknown as User
    const send = chat.apiSendMessages.bind(chat)
    chat.apiSendMessages = async (ref, messages, live) => (posted.push(`Claude${live === true ? " live" : ""}: ${messages[0].msgContent.text}`), send(ref, messages, live))
    const note = '✅ Background command "Build" completed (exit code 0)'
    await ownerPrompt(session, 42, "Fix the build")
    await session.turn({id: id1, at: 1, prompt: tag(42, "Fix the build"), typed: false})
    await until(() => posted.length === 1)
    await session.turn({id: id1, at: 2, prompt: "Also lint it", typed: true, midTurn: true})
    await session.turn({id: id1, at: 3, prompt: "/compact", typed: true})
    await session.turn({id: id1, at: 4, prompt: "<task-notification>\n<task-id>b1</task-id>\n</task-notification>", typed: false, note})
    await session.turn({id: id1, at: 5, prompt: "Run the tests", typed: true})
    expect(posted).toEqual(["Claude live: ", "User: Also lint it", `Claude: ${note}`, "User: Run the tests", "Claude live: "])
    expect(shown(chat)).toEqual([{text: "", quotedItemId: 42}, {text: note, quotedItemId: undefined}, {text: "", quotedItemId: undefined}])
    expect(priorities(chat)).toEqual([[-1], [-1], [-1]])
  })

  it("fills the opening message with the turn's first step or text, only from a hook that started after the prompt's hook", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const opening = chat.nextItemId
    await session.turn({id: id1, at: 1, prompt: "Fix the build", typed: true})
    await session.turn({id: id1, at: 2, step: {id: "toolu_1", text: "💻 Run the tests"}})
    await session.turn({id: id1, at: 3, step: {id: "toolu_1", text: "💻 Run the tests ✅ 2.0 s", end: true}})
    await session.turn({id: id1, at: 4, answer: "Fixed."})
    await session.turn({id: id1, at: 6, prompt: "Then lint it", typed: true})
    await session.turn({id: id1, at: 5, step: {id: "toolu_2", text: "🔍 Grep TODO"}})
    await session.turn({id: id1, at: 7, text: {message: "m1", index: 0, final: true, delta: "Linted."}})
    await session["liveOrder"]
    expect(shown(chat)).toEqual([{text: "💻 Run the tests ✅ 2.0 s", quotedItemId: undefined}, endedIn("Fixed.", "3 ms"), {text: "Linted.", quotedItemId: undefined}, {text: "🔍 Grep TODO", quotedItemId: undefined}])
    expect(chat.updates).toEqual([
      {chatId: 20, itemId: opening, text: "💻 Run the tests ✅ 2.0 s"},
      {chatId: 20, itemId: opening + 2, text: "Linted.", live: true},
    ])
  })

  it("sends the turn's text, step and answer as new messages when the update of the opening message fails, as after its deletion", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const update = chat.apiUpdateChatItem.bind(chat)
    const lost = new Set<number>()
    chat.apiUpdateChatItem = async (type, chatId, itemId, msgContent, live) => {
      if (lost.has(itemId)) throw new Error("chat item not found")
      return update(type, chatId, itemId, msgContent, live)
    }
    lost.add(chat.nextItemId)
    await session.turn({id: id1, at: 1, prompt: "Fix the build", typed: true})
    await session.turn({id: id1, at: 2, text: {message: "m1", index: 0, final: true, delta: "Fixing it."}})
    await session.turn({id: id1, at: 3, step: {id: "toolu_1", text: "💻 Run the tests"}})
    await session.turn({id: id1, at: 4, answer: "Fixing it."})
    lost.add(chat.nextItemId)
    await session.turn({id: id1, at: 5, prompt: "Then lint it", typed: true})
    await session.turn({id: id1, at: 6, answer: "Linted."})
    await session["finalizing"]
    expect(shown(chat)).toEqual([
      {text: "", quotedItemId: undefined},
      endedIn("Fixing it.", "3 ms"),
      {text: "💻 Run the tests", quotedItemId: undefined},
      {text: "", quotedItemId: undefined},
      endedIn("Linted.", "1 ms"),
    ])
  })

  it("finalizes the opening message with ⏹️ Stopped after its update fails once, and sends the text as a new message", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const update = chat.apiUpdateChatItem.bind(chat)
    const opening = chat.nextItemId
    let failed = false
    chat.apiUpdateChatItem = async (type, chatId, itemId, msgContent, live) => {
      if (!failed && itemId === opening) {
        failed = true
        throw new Error("network")
      }
      return update(type, chatId, itemId, msgContent, live)
    }
    await session.turn({id: id1, at: 1, prompt: "Fix the build", typed: true})
    await session.turn({id: id1, at: 2, text: {message: "m1", index: 0, final: true, delta: "Fixed."}})
    await session["liveOrder"]
    await session["finalizing"]
    expect(chat.updates).toEqual([{chatId: 20, itemId: opening, text: "⏹️ Stopped"}])
    expect(shown(chat)).toEqual([{text: "⏹️ Stopped", quotedItemId: undefined}, {text: "Fixed.", quotedItemId: undefined}])
  })

  it("posts the answer at Stop when the text that starts it was never posted", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const send = chat.apiSendMessages.bind(chat)
    let failed = false
    chat.apiSendMessages = async (target, messages, live) => {
      if (!failed && messages[0].msgContent.text === "Fixed.") {
        failed = true
        throw new Error("network")
      }
      return send(target, messages, live)
    }
    await session.turn({id: id1, at: 1, text: {message: "m1", index: 0, final: true, delta: "Fixed."}})
    await session.turn({id: id1, at: 2, answer: "Fixed."})
    expect(sentTo(chat, 20)).toEqual(["Fixed.\n!- Done!"])
  })

  it("keeps the opening message for the batches that arrive while User posts the prompt, and sends it after User's post", async () => {
    const chat = new FakeChat()
    const {hub, session} = await channel(chat)
    const posted: string[] = []
    const held: (() => void)[] = []
    hub.user = {post: (_n: number, parts: string[]) => new Promise<void>(resolve => held.push(() => (posted.push(`User: ${parts.join("")}`), resolve())))} as unknown as User
    const send = chat.apiSendMessages.bind(chat)
    chat.apiSendMessages = async (ref, messages, live) => (posted.push(`Claude${live === true ? " live" : ""}: ${messages[0].msgContent.text}`), send(ref, messages, live))
    const opening = chat.nextItemId
    const prompted = session.turn({id: id1, at: 1, prompt: "Fix the build", typed: true})
    await session.turn({id: id1, at: 2, text: {message: "m1", index: 0, final: true, delta: "Fixed."}})
    await new Promise(resolve => setImmediate(resolve))
    expect(held).toHaveLength(1)
    held[0]()
    await prompted
    await session["liveOrder"]
    expect(posted).toEqual(["User: Fix the build", "Claude live: "])
    expect(chat.updates).toEqual([{chatId: 20, itemId: opening, text: "Fixed.", live: true}])
  })

  it("ends a live text with its text and an empty opening message with ⏹️ Stopped 23 hours after their send by the wall clock, a text in an opening message counted from the opening's send", async () => {
    jest.useFakeTimers({doNotFake: ["nextTick", "setImmediate", "queueMicrotask"]})
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const line = chat.nextItemId
    await session.turn({id: id1, at: 1, text: {message: "m1", index: 0, final: false, delta: "Working on it.\n"}})
    await session["liveOrder"]
    await jest.advanceTimersByTimeAsync(23 * 3_600_000 - 60_000)
    expect(chat.updates).toEqual([])
    await jest.advanceTimersByTimeAsync(60_000)
    await session["liveOrder"]
    expect(chat.updates).toEqual([{chatId: 20, itemId: line, text: "Working on it.\n"}])
    const opening = chat.nextItemId
    await session.turn({id: id1, at: 2, prompt: "Fix the build", typed: true})
    await jest.advanceTimersByTimeAsync(3_600_000)
    await session.turn({id: id1, at: 3, text: {message: "m2", index: 0, final: false, delta: "Fixing it.\n"}})
    await session["liveOrder"]
    await jest.advanceTimersByTimeAsync(22 * 3_600_000)
    await session["liveOrder"]
    const second = chat.nextItemId
    await session.turn({id: id1, at: 4, prompt: "Run the tests", typed: true})
    jest.setSystemTime(Date.now() + 23 * 3_600_000)
    await jest.advanceTimersByTimeAsync(60_000)
    await session["finalizing"]
    expect(chat.updates).toEqual([
      {chatId: 20, itemId: line, text: "Working on it.\n"},
      {chatId: 20, itemId: opening, text: "Fixing it.\n", live: true},
      {chatId: 20, itemId: opening, text: "Fixing it.\n"},
      {chatId: 20, itemId: second, text: "⏹️ Stopped"},
    ])
  })

  it("streams each text of Claude into a silent live message from its first line that is not blank, in index order, updated at most every 3 s, shown whole at its final batch and finalized 10 s later", async () => {
    jest.useFakeTimers({doNotFake: ["nextTick", "setImmediate", "queueMicrotask"]})
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const line = chat.nextItemId
    const batch = async (index: number, delta: string, final = false): Promise<void> => {
      await session.turn({id: id1, at: 1, text: {message: "m1", index, final, delta}})
      await session["liveOrder"]
    }
    await batch(0, "\n")
    expect(sentTo(chat, 20)).toEqual([])
    await batch(2, "Third line.\n")
    expect(sentTo(chat, 20)).toEqual([])
    await batch(1, "Second line.\n")
    expect(chat.sent.filter(({chat: [, groupId]}) => groupId === 20)).toEqual([{chat: [T.ChatType.Group, 20], messages: [{msgContent: {type: "text", text: "\nSecond line.\nThird line.\n"}, mentions: {}, priority: -1}], live: true}])
    await batch(3, "Fourth line.\n")
    await jest.advanceTimersByTimeAsync(2_999)
    expect(chat.updates).toEqual([])
    await jest.advanceTimersByTimeAsync(1)
    await batch(4, "Fifth line.\n")
    await jest.advanceTimersByTimeAsync(1_000)
    const fourLines = "\nSecond line.\nThird line.\nFourth line.\n"
    expect(chat.updates).toEqual([{chatId: 20, itemId: line, text: fourLines, live: true}])
    await batch(5, "Done.", true)
    expect(chat.updates).toEqual([
      {chatId: 20, itemId: line, text: fourLines, live: true},
      {chatId: 20, itemId: line, text: `${fourLines}Fifth line.\nDone.`, live: true},
    ])
    await jest.advanceTimersByTimeAsync(9_999)
    expect(chat.updates).toHaveLength(2)
    await jest.advanceTimersByTimeAsync(1)
    await session["liveOrder"]
    expect(chat.updates.at(-1)).toEqual({chatId: 20, itemId: line, text: `${fourLines}Fifth line.\nDone.`})
    expect(sentTo(chat, 20)).toHaveLength(1)
  })

  it("keeps a text live after its final batch and finalizes it at the next step without the end line, or at the Stop hook with the end line and priority 1, its other edits with priority -1", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const opening = chat.nextItemId
    await session.turn({id: id1, at: 1, prompt: "Check the logs", typed: true})
    await session.turn({id: id1, at: 2, text: {message: "m1", index: 0, final: true, delta: "Let me check."}})
    await session.turn({id: id1, at: 3, step: {id: "toolu_1", text: "📖 Read build.log"}})
    await session.turn({id: id1, at: 4, text: {message: "m2", index: 0, final: true, delta: "All good."}})
    await session["liveOrder"]
    await session.turn({id: id1, at: 5, answer: "All good."})
    await session["finalizing"]
    await session["liveOrder"]
    expect(chat.updates).toEqual([
      {chatId: 20, itemId: opening, text: "Let me check.", live: true},
      {chatId: 20, itemId: opening, text: "Let me check."},
      {chatId: 20, itemId: opening + 1, text: "📖 Read build.log"},
      {chatId: 20, itemId: opening + 2, text: "All good.\n!- Done in 4 ms!"},
    ])
    expect(chat.updatePriorities).toEqual([
      {itemId: opening, priority: -1},
      {itemId: opening, priority: -1},
      {itemId: opening + 1, priority: -1},
      {itemId: opening + 2, priority: 1},
    ])
    expect(chat.sent.filter(({chat: [, groupId]}) => groupId === 20).map(({messages, live}) => [messages[0].msgContent.text, live])).toEqual([["", true], ["📖 Read build.log", true], ["All good.", true]])
  })

  it("returns from a batch of Claude's text before the hub posts it", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const send = chat.apiSendMessages.bind(chat)
    const held: (() => void)[] = []
    chat.apiSendMessages = (target, messages, live) => new Promise(resolve => held.push(() => resolve(send(target, messages, live))))
    await session.turn({id: id1, at: 1, text: {message: "m1", index: 0, final: false, delta: "Working.\n"}})
    await until(() => held.length === 1)
    expect(sentTo(chat, 20)).toEqual([])
    held[0]()
    await session["liveOrder"]
    expect(sentTo(chat, 20)).toEqual(["Working.\n"])
  })

  it("continues a text that outgrows a message in a new live message after the part that fits, for Latin, Cyrillic and CJK texts", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    for (const [message, text] of [["m1", "a".repeat(20000)], ["m2", "Ж".repeat(8000)], ["m3", "字".repeat(6000)]]) {
      await session.turn({id: id1, at: 1, text: {message, index: 0, final: false, delta: `${text}\n`}})
      await session.turn({id: id1, at: 1, text: {message, index: 1, final: true, delta: ""}})
    }
    await session["liveOrder"]
    expect(shown(chat).map(({text}) => [...text].length)).toEqual([14962, 5039, 7481, 520, 4987, 1014])
    expect(chat.sent.filter(({chat: [, groupId]}) => groupId === 20).map(({live}) => live)).toEqual([undefined, true, undefined, true, undefined, true])
    expect(chat.updates.map(({live}) => live)).toEqual([undefined, undefined, undefined])
  })

  it("finalizes the streamed answer with the Stop hook's text when it differs, posts the answer only when no text of Claude starts it, and appends the end line in small print to the answer's last message", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const text = (at: number, message: string, index: number, delta: string, final = false) => session.turn({id: id1, at, text: {message, index, final, delta}})
    await session.turn({id: id1, at: 1, prompt: "Fix the build", typed: true})
    await text(2, "m1", 0, "Fixed.", true)
    await session.turn({id: id1, at: 3, answer: "Fixed."})
    await session.turn({id: id1, at: 4, prompt: "Run the tests", typed: true})
    await text(5, "m2", 0, "Tests:\n")
    await text(5, "m2", 2, "all pass.", true)
    await session.turn({id: id1, at: 7, answer: "Tests:\n12 run\nall pass."})
    await session.turn({id: id1, at: 8, prompt: "Check the logs", typed: true})
    await text(9, "m3", 0, "Let me check.", true)
    await session.turn({id: id1, at: 10, step: {id: "toolu_1", text: "📖 Read build.log"}})
    await session.turn({id: id1, at: 11, answer: "All good."})
    await session["finalizing"]
    expect(shown(chat)).toEqual([
      endedIn("Fixed.", "2 ms"),
      endedIn("Tests:\n12 run\nall pass.", "3 ms"),
      {text: "Let me check.", quotedItemId: undefined},
      {text: "📖 Read build.log", quotedItemId: undefined},
      endedIn("All good.", "3 ms"),
    ])
    expect(priorities(chat)).toEqual([[-1], [-1], [-1], [-1], [1]])
  })

  it("drops the later batches of an ended text and the first batch of a text whose hook started before the last answer", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    await session.turn({id: id1, at: 1, text: {message: "m1", index: 0, final: true, delta: "Done."}})
    await session.turn({id: id1, at: 3, answer: "Done."})
    await session.turn({id: id1, at: 1, text: {message: "m1", index: 1, final: false, delta: "Late.\n"}})
    await session.turn({id: id1, at: 2, text: {message: "m2", index: 0, final: true, delta: "Late too."}})
    await session["liveOrder"]
    expect(sentTo(chat, 20)).toEqual(["Done."])
    expect(chat.updates.map(({text}) => text)).toEqual(["Done.\n!- Done!"])
  })

  it("ends the live texts with their text at a Stop, at a prompt that starts a turn and at the last detach, and an empty opening message with ⏹️ Stopped at the Stop of a later turn and at the hub's stop", async () => {
    const chat = new FakeChat()
    const {hub, session} = await channel(chat)
    await session.turn({id: id1, at: 1, prompt: "Fix the build", typed: true})
    await session.turn({id: id1, at: 2, prompt: "Fix it now", typed: true})
    await session.turn({id: id1, at: 3, text: {message: "m1", index: 0, final: false, delta: "Working on it.\n"}})
    await session.turn({id: id1, at: 4, answer: "Done."})
    await session.turn({id: id1, at: 5, prompt: "Run the tests", typed: true})
    await session.turn({id: id1, at: 6, text: {message: "m2", index: 0, final: false, delta: "Half a line\n"}})
    await session.turn({id: id1, at: 7, prompt: "Lint it", typed: true})
    await session.turn({id: id1, at: 8, text: {message: "m3", index: 0, final: false, delta: "Linting\n"}})
    await session["liveOrder"]
    await session.endLive()
    await session.turn({id: id1, at: 9, prompt: "Format it", typed: true})
    await hub.stop()
    expect(shown(chat)).toEqual([
      {text: "⏹️ Stopped", quotedItemId: undefined},
      {text: "Working on it.\n", quotedItemId: undefined},
      endedIn("Done.", "2 ms"),
      {text: "Half a line\n", quotedItemId: undefined},
      {text: "Linting\n", quotedItemId: undefined},
      {text: "⏹️ Stopped", quotedItemId: undefined},
    ])
    expect(chat.updates.filter(({live}) => live !== true).map(({text}) => text)).toEqual(["Working on it.\n", "⏹️ Stopped", "Half a line\n", "Linting\n", "⏹️ Stopped"])
  })

  it("splits an answer and a terminal prompt where a message reaches the size the core accepts, with the quote in the first part of an answer, for Latin, Cyrillic and CJK texts", async () => {
    const chat = new FakeChat()
    const {hub, session} = await channel(chat)
    const posts: string[][] = []
    hub.user = {post: async (_n: number, parts: string[]) => void posts.push(parts)} as unknown as User
    await ownerPrompt(session, 42, "Fix the build")
    await session.turn({id: id1, at: 1, prompt: tag(42, "Fix the build")})
    await session.turn({id: id1, at: 2, answer: "a".repeat(20000)})
    await session.turn({id: id1, at: 3, answer: "字".repeat(6000)})
    await session.turn({id: id1, at: 4, prompt: "Ж".repeat(8000)})
    const sizes = shown(chat).map(({text, quotedItemId}) => [[...text].length, quotedItemId])
    expect(sizes).toEqual([[14928, 42], [5089, undefined], [4987, undefined], [1022, undefined], [0, undefined]])
    expect(shown(chat).map(({text}) => text.split("\n").at(-1))).toEqual(["a".repeat(14928), "!- Done in 1 ms!", "字".repeat(4987), "!- Done!", ""])
    expect(posts.map(parts => parts.map(part => part.length))).toEqual([[7481, 519]])
  })

  it("measures each part of a long answer within one message size from the start of the part", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const measure = jest.spyOn(tools, "fitsMessage")
    await session.turn({id: id1, answer: "a".repeat(100_000)})
    expect(Math.max(...measure.mock.calls.map(([content]) => content.text.length))).toBeLessThanOrEqual(15_602)
    expect(answers(chat)[0].map(({text}) => text.length)).toEqual([14_962, 14_962, 14_962, 14_962, 14_962, 14_962, 10_237])
  })

  it("answers without the quote when the quote leaves no room for the first character of the answer", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    await ownerPrompt(session, 42, "a".repeat(14941))
    await session.turn({id: id1, at: 2, answer: "Done."})
    await ownerPrompt(session, 43, "a".repeat(14940))
    await session.turn({id: id1, at: 4, answer: "Done."})
    expect(answers(chat)).toEqual([[endedIn("Done.", undefined)], [{text: "D", quotedItemId: 43}, endedIn("one.", undefined)]])
  })

  it("quotes in each answer the prompt of its turn when an owner sends prompts during a turn, and the oldest prompt without a prompt hook", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    await ownerPrompt(session, 42, "Fix the build")
    await session.turn({id: id1, at: 1, prompt: tag(42, "Fix the build")})
    await ownerPrompt(session, 43, "Then run the tests")
    await session.turn({id: id1, at: 2, answer: "Fixed."})
    await session.turn({id: id1, at: 3, prompt: tag(43, "Then run the tests")})
    await session.turn({id: id1, at: 4, answer: "Tests pass."})
    await ownerPrompt(session, 44, "Deploy")
    await ownerPrompt(session, 45, "and tag it")
    await session.turn({id: id1, at: 5, prompt: `${tag(44, "Deploy")}\n${tag(45, "and tag it")}`})
    await session.turn({id: id1, at: 6, answer: "Deployed and tagged."})
    await ownerPrompt(session, 46, "Status?")
    await session.turn({id: id1, at: 7, answer: "Green."})
    expect(shown(chat)).toEqual([endedIn("Fixed.", "1 ms", 42), endedIn("Tests pass.", "1 ms", 43), endedIn("Deployed and tagged.", "1 ms", 44), endedIn("Green.", undefined, 46)])
  })

  it("quotes in an answer without a turn record only a prompt pushed since the latest answer, not an older one that no prompt hook matched", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    await ownerPrompt(session, 41, "Fix the build")
    await ownerPrompt(session, 42, "Is the server up?")
    await new Promise(resolve => setTimeout(resolve, 5))
    const answered = Date.now()
    await session.turn({id: id1, at: answered - 1, prompt: tag(41, "Fix the build")})
    await session.turn({id: id1, at: answered, answer: "Fixed."})
    await ownerPrompt(session, 43, "Status?")
    await session.turn({id: id1, at: Date.now() + 1, answer: "Green."})
    expect(shown(chat)).toEqual([endedIn("Fixed.", "1 ms", 41), endedIn("Green.", undefined, 43)])
  })

  it("quotes in each answer the prompt of its turn by the start of the hooks, when the Stop hook of a turn arrives after or during the prompt hook of the next turn", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    await ownerPrompt(session, 42, "Fix the build")
    await session.turn({id: id1, at: 1, prompt: tag(42, "Fix the build")})
    await ownerPrompt(session, 43, "Then run the tests")
    await session.turn({id: id1, at: 3, prompt: tag(43, "Then run the tests")})
    await session.turn({id: id1, at: 2, answer: "Fixed."})
    await session.turn({id: id1, at: 4, answer: "Tests pass."})
    await ownerPrompt(session, 44, "Deploy")
    await session.turn({id: id1, at: 5, prompt: tag(44, "Deploy")})
    await ownerPrompt(session, 45, "Tag it")
    await Promise.all([session.turn({id: id1, at: 6, answer: "Deployed.", effort: "high"}), session.turn({id: id1, at: 7, prompt: tag(45, "Tag it")})])
    await session.turn({id: id1, at: 8, answer: "Tagged."})
    expect(shown(chat)).toEqual([
      endedIn("Fixed.", "1 ms", 42),
      endedIn("Tests pass.", "1 ms", 43),
      endedIn("Deployed.", "1 ms", 44),
      endedIn("Tagged.", "1 ms", 45),
    ])
  })

  it("ends the turn of a prompt with an empty answer by finalizing its opening message with the end line and priority 1, so that a later answer without a prompt hook quotes its own prompt", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    await ownerPrompt(session, 42, "Fix the build")
    await session.turn({id: id1, at: 1, prompt: tag(42, "Fix the build")})
    await session.turn({id: id1, at: 2, answer: ""})
    await ownerPrompt(session, 43, "Status?")
    await session.turn({id: id1, at: 3, answer: "Green."})
    expect(shown(chat)).toEqual([{text: "!- Done in 1 ms!", quotedItemId: 42}, endedIn("Green.", undefined, 43)])
    expect(priorities(chat)).toEqual([[-1], [1]])
    expect(chat.updatePriorities.map(({priority}) => priority)).toEqual([1])
  })

  it("does not post an owner's prompt again as User when the Stop request of its turn is handled before its prompt request", async () => {
    const chat = new FakeChat()
    const {hub, session} = await channel(chat)
    const posts: string[] = []
    hub.user = {post: async (_n: number, parts: string[]) => void posts.push(...parts)} as unknown as User
    await ownerPrompt(session, 42, "Fix the build")
    await session.turn({id: id1, at: 2, answer: "Fixed."})
    await session.turn({id: id1, at: 1, prompt: tag(42, "Fix the build")})
    await ownerPrompt(session, 43, "Then run the tests")
    await session.turn({id: id1, at: 3, prompt: tag(43, "Then run the tests")})
    await session.turn({id: id1, at: 4, answer: "Tests pass."})
    expect(shown(chat)).toEqual([endedIn("Fixed.", undefined, 42), endedIn("Tests pass.", "1 ms", 43)])
    expect(posts).toEqual([])
  })

  it("quotes the prompt of each turn when two turns in a row have their Stop request handled before their prompt request", async () => {
    const chat = new FakeChat()
    const {hub, session} = await channel(chat)
    const posts: string[] = []
    hub.user = {post: async (_n: number, parts: string[]) => void posts.push(...parts)} as unknown as User
    await ownerPrompt(session, 42, "Fix the build")
    await session.turn({id: id1, at: 2, answer: "Fixed."})
    await session.turn({id: id1, at: 1, prompt: tag(42, "Fix the build")})
    await ownerPrompt(session, 43, "Then run the tests")
    await session.turn({id: id1, at: 4, answer: "Tests pass."})
    await session.turn({id: id1, at: 3, prompt: tag(43, "Then run the tests")})
    await session.turn({id: id1, at: 6, answer: "Renamed."})
    await session.turn({id: id1, at: 5, prompt: "Rename it"})
    expect(shown(chat)).toEqual([endedIn("Fixed.", undefined, 42), endedIn("Tests pass.", undefined, 43), endedIn("Renamed.", undefined)])
    expect(posts).toEqual(["Rename it"])
  })

  it("posts no prompt made only of this channel's tags as User, as after a service restart lost the pushed prompt, and posts one with other text", async () => {
    const chat = new FakeChat()
    const {hub, session} = await channel(chat)
    const posts: string[] = []
    hub.user = {post: async (_n: number, parts: string[]) => void posts.push(...parts)} as unknown as User
    await session.turn({id: id1, at: 1, prompt: `${tag(42, "Fix the build")}\n${tag(43, "and test it")}\n`})
    await session.turn({id: id1, at: 2, prompt: `Also see:\n${tag(44, "the log")}`})
    expect(posts).toEqual([`Also see:\n${tag(44, "the log")}`])
  })

  it("updates the description of a new effort level also when its answer is not posted", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    chat.apiSendMessages = async () => {
      throw new Error("send failed")
    }
    await expect(session.turn({id: id1, at: 1, answer: "Fixed.", effort: "high"})).rejects.toThrow("send failed")
    expect(chat.profiles.at(-1)!.groupProfile.shortDescr).toBe("effort high")
  })

  it("replies that the file of a prompt was not received without the quote when the core refuses to quote the prompt", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const send = chat.apiSendMessages.bind(chat)
    chat.apiSendMessages = async (ref, messages) => {
      if (messages.some(({quotedItemId}) => quotedItemId !== undefined)) throw new core.ChatAPIError("Chat command error", {type: "errorStore", storeError: {type: "chatItemNotFound"}} as unknown as T.ChatError)
      return send(ref, messages)
    }
    chat.apiSendTextReply = async () => {
      throw new core.ChatAPIError("Chat command error", {type: "errorStore", storeError: {type: "chatItemNotFound"}} as unknown as T.ChatError)
    }
    session.onMessage(event(sessionGroup, fileItem(43, {type: "file", text: "See the log"}, {type: "rcvInvitation"}, {chatDir: from(invitedAlice), fileId: 8})))
    await until(() => answers(chat).length === 1)
    expect(answers(chat)).toEqual([[{text: "The file of this message was not received: SimpleX error: unexpected response cmdOk", quotedItemId: undefined}]])
  })

  it("posts the opening message of a turn, the answer and the replies without the quote when the core refuses to quote the prompt, as after the owner deleted it", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const refused = (type: string) => new core.ChatAPIError("Chat command error", {type: "errorStore", storeError: {type}} as unknown as T.ChatError)
    const send = chat.apiSendMessages.bind(chat)
    chat.apiSendMessages = async (ref, messages, live) => {
      if (messages.some(({quotedItemId}) => quotedItemId !== undefined)) throw refused(messages[0].msgContent.text === "Fixed." ? "invalidQuote" : "chatItemNotFound")
      return send(ref, messages, live)
    }
    chat.apiSendTextReply = async () => {
      throw refused("chatItemNotFound")
    }
    await ownerPrompt(session, 42, "Fix the build")
    await session.turn({id: id1, at: 1, prompt: tag(42, "Fix the build")})
    await session.turn({id: id1, at: 2, answer: "Fixed."})
    await ownerPrompt(session, 43, "Run the tests")
    await session.turn({id: id1, at: 4, answer: "Tests pass."})
    session.onLine = undefined
    session.onMessage(event(sessionGroup, item(44, "Lint it", from(invitedAlice))))
    await until(() => shown(chat).length === 3)
    expect(shown(chat)).toEqual([endedIn("Fixed.", "1 ms"), endedIn("Tests pass.", undefined), {text: "Session 1 is not running.", quotedItemId: undefined}])
    expect(chat.sent.find(({chat: [, groupId]}) => groupId === 20)?.live).toBe(true)
  })

  it("posts the replies to a member's message without the quote when the core refuses them as too large with it", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const send = chat.apiSendMessages.bind(chat)
    chat.apiSendMessages = async (ref, messages) => {
      if (messages.some(({quotedItemId}) => quotedItemId !== undefined)) throw new core.ChatAPIError("Chat command error", {type: "errorStore", storeError: {type: "largeMsg"}} as unknown as T.ChatError)
      return send(ref, messages)
    }
    session.onLine = undefined
    session.onMessage(event(sessionGroup, item(43, "a".repeat(15_400), from(invitedAlice))))
    session.onMessage(event(sessionGroup, item(44, "/pending", from(member(13, "Mia", T.GroupMemberRole.Member)))))
    await until(() => answers(chat).length === 2)
    expect(answers(chat)).toEqual([[{text: "Session 1 is not running.", quotedItemId: undefined}], [{text: commandsApproversOnly, quotedItemId: undefined}]])
  })

  it("posts an answer with a new effort level in the opening message of its turn, before the prompt of the next turn, and then the description", async () => {
    const chat = new FakeChat()
    const {hub, session} = await channel(chat)
    const posted: string[] = []
    hub.user = {post: async (_n: number, parts: string[]) => void posted.push(`User: ${parts.join("")}`)} as unknown as User
    const send = chat.apiSendMessages.bind(chat)
    chat.apiSendMessages = async (ref, messages, live) => {
      posted.push(`Claude: ${messages[0].msgContent.text}`)
      return send(ref, messages, live)
    }
    await session.turn({id: id1, at: 1, prompt: "Fix the build"})
    await Promise.all([session.turn({id: id1, at: 2, answer: "Fixed.", effort: "high"}), session.turn({id: id1, at: 3, prompt: "Run the tests"})])
    expect(posted.slice(0, 3)).toEqual(["User: Fix the build", "Claude: ", "User: Run the tests"])
    expect(shown(chat)).toEqual(expect.arrayContaining([endedIn("Fixed.", "1 ms"), {text: "", quotedItemId: undefined}]))
    expect(shown(chat)[0]).toEqual(endedIn("Fixed.", "1 ms"))
    expect(chat.profiles.at(-1)!.groupProfile.shortDescr).toBe("effort high")
  })

  it("posts no empty terminal prompt as User, as Claude Code sends for a prompt with images only", async () => {
    const chat = new FakeChat()
    const {hub, session} = await channel(chat)
    const posts: string[] = []
    hub.user = {post: async (_n: number, parts: string[]) => void posts.push(...parts)} as unknown as User
    await session.turn({id: id1, at: 1, prompt: ""})
    await session.turn({id: id1, at: 2, prompt: " \n"})
    expect(posts).toEqual([])
  })

  it("delivers an owner's prompts in their order after a prompt with a file, and replies that the session is not running when it detaches during the transfer", async () => {
    const chat = new FakeChat()
    const {hub, session, lines} = await channel(chat)
    const offer = (n: number, fileId: number): T.ChatItem => {
      const offered = fileItem(n, {type: "file", text: "See the log"}, {type: "rcvInvitation"}, {chatDir: from(invitedAlice), fileId})
      chat.responses.set(`/freceive ${fileId} approved_relays=on ${join(sessionFolder(root, id1), "files", "group", `${fileId}.pdf`)}`, {type: "rcvFileAccepted", user, chatItem: event(sessionGroup, offered)})
      session.onMessage(event(sessionGroup, offered))
      return offered
    }
    const first = offer(43, 8)
    session.onMessage(event(sessionGroup, item(44, "and fix it", from(invitedAlice))))
    await until(() => chat.commands.some(command => command.startsWith("/freceive 8 ")))
    expect(lines).toEqual([])
    await hub["onEvent"]({type: "rcvFileComplete", user, chatItem: event(sessionGroup, first)} as unknown as ChatEvent)
    await until(() => lines.length === 2)
    expect(lines).toEqual([{prompt: {text: "See the log", from: "Alice", item: 43, file: join(sessionFolder(root, id1), "files", "group", "8.pdf")}}, {prompt: {text: "and fix it", from: "Alice", item: 44}}])
    const second = offer(45, 9)
    await until(() => chat.commands.some(command => command.startsWith("/freceive 9 ")))
    session.onLine = undefined
    await hub["onEvent"]({type: "rcvFileComplete", user, chatItem: event(sessionGroup, second)} as unknown as ChatEvent)
    await until(() => quotingPosts(chat).length === 1)
    expect(answers(chat)).toEqual([[{text: "Session 1 is not running.", quotedItemId: 45}]])
    expect(lines).toHaveLength(2)
  })

  it("ends at each prompt and answer only the tool-use cards created before its hook started", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const permission = (requestId: string) => session.permission({id: id1, requestId, toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
    permission("abcde")
    await new Promise(resolve => setTimeout(resolve, 2))
    const at = Date.now()
    permission("fghij")
    await until(() => sentTo(chat, 20).length === 2)
    await session.turn({id: id1, at, answer: ""})
    await until(() => chat.updates.length === 1)
    expect(session.actions.pending().map(({n}) => n)).toEqual([2])
    await new Promise(resolve => setTimeout(resolve, 2))
    await session.turn({id: id1, at: Date.now(), prompt: "Next"})
    await until(() => chat.updates.length === 2)
    expect(session.actions.pending()).toEqual([])
    expect(chat.updates.map(({text}) => text.split("\n").at(-1))).toEqual(["Ended.", "Ended."])
  })

  it("passes the text of an owner's prompt whose file was not received, and says so in the group", async () => {
    const chat = new FakeChat()
    const {session, lines} = await channel(chat)
    session.onMessage(event(sessionGroup, fileItem(43, {type: "file", text: "See the log"}, {type: "rcvInvitation"}, {chatDir: from(invitedAlice), fileId: 8})))
    await until(() => lines.length === 1)
    expect(lines).toEqual([{prompt: {text: "See the log", from: "Alice", item: 43}}])
    expect(answers(chat)).toEqual([[{text: "The file of this message was not received: SimpleX error: unexpected response cmdOk", quotedItemId: 43}]])
  })

  it("passes and posts nothing for a prompt that its sender deleted while its file was received", async () => {
    const chat = new FakeChat()
    const {session, lines} = await channel(chat)
    const offered = event(sessionGroup, fileItem(43, {type: "file", text: "See the log"}, {type: "rcvInvitation"}, {chatDir: from(invitedAlice), fileId: 8}))
    session.onMessage(offered)
    session.onDeleted({deletedChatItem: offered})
    session.onMessage(event(sessionGroup, item(44, "Fix the build", from(invitedAlice))))
    await until(() => lines.length === 1)
    await session["delivery"]
    expect(lines).toEqual([{prompt: {text: "Fix the build", from: "Alice", item: 44}}])
    expect(answers(chat)).toEqual([])
  })

  it("ends the wait for the file of a prompt that its sender deleted during the download, and delivers the next prompt at once", async () => {
    jest.useFakeTimers({doNotFake: ["nextTick", "setImmediate", "queueMicrotask"]})
    const chat = new FakeChat()
    const {session, lines} = await channel(chat)
    const offered = fileItem(43, {type: "file", text: "See the log"}, {type: "rcvInvitation"}, {chatDir: from(invitedAlice), fileId: 8})
    const path = join(sessionFolder(root, id1), "files", "group", "8.pdf")
    chat.responses.set(`/freceive 8 approved_relays=on ${path}`, {type: "rcvFileAccepted", user, chatItem: event(sessionGroup, offered)})
    session.onMessage(event(sessionGroup, offered))
    await jest.advanceTimersByTimeAsync(1_000)
    session.onDeleted({deletedChatItem: event(sessionGroup, offered)})
    session.onMessage(event(sessionGroup, item(44, "Fix the build", from(invitedAlice))))
    await jest.advanceTimersByTimeAsync(0)
    expect(lines).toEqual([{prompt: {text: "Fix the build", from: "Alice", item: 44}}])
    expect(answers(chat)).toEqual([])
  })

  it("passes an owner's prompt without its file when the file does not arrive in 10 minutes", async () => {
    jest.useFakeTimers({doNotFake: ["nextTick", "setImmediate", "queueMicrotask"]})
    const chat = new FakeChat()
    const {session, lines} = await channel(chat)
    const offered = fileItem(43, {type: "file", text: "See the log"}, {type: "rcvInvitation"}, {chatDir: from(invitedAlice), fileId: 8})
    const path = join(sessionFolder(root, id1), "files", "group", "8.pdf")
    chat.responses.set(`/freceive 8 approved_relays=on ${path}`, {type: "rcvFileAccepted", user, chatItem: event(sessionGroup, offered)})
    session.onMessage(event(sessionGroup, offered))
    await jest.advanceTimersByTimeAsync(10 * 60_000 - 1)
    expect(lines).toEqual([])
    await jest.advanceTimersByTimeAsync(1)
    expect(lines).toEqual([{prompt: {text: "See the log", from: "Alice", item: 43}}])
    expect(answers(chat)).toEqual([[{text: "The file of this message was not received: not received in 10 minutes", quotedItemId: 43}]])
  })

  it("holds an owner's prompt after the service start until the session attaches, and replies that it is not running after 30 s without an attachment", async () => {
    jest.useFakeTimers({doNotFake: ["nextTick", "setImmediate", "queueMicrotask"]})
    const chat = new FakeChat()
    const {hub, session, lines} = await channel(chat)
    session.onLine = undefined
    hub.promptsHeldUntil = Date.now() + 30_000
    session.onMessage(event(sessionGroup, item(42, "Fix the build", from(invitedAlice))))
    await jest.advanceTimersByTimeAsync(10_000)
    expect(quotingPosts(chat)).toEqual([])
    session.onLine = line => lines.push(line)
    await jest.advanceTimersByTimeAsync(0)
    expect(lines).toEqual([{prompt: {text: "Fix the build", from: "Alice", item: 42}}])
    session.onLine = undefined
    session.onMessage(event(sessionGroup, item(43, "Run the tests", from(invitedAlice))))
    await jest.advanceTimersByTimeAsync(19_999)
    expect(quotingPosts(chat)).toEqual([])
    await jest.advanceTimersByTimeAsync(1)
    expect(quotingPosts(chat)).toEqual(["Session 1 is not running."])
    session.onMessage(event(sessionGroup, item(44, "Status?", from(invitedAlice))))
    await jest.advanceTimersByTimeAsync(0)
    expect(quotingPosts(chat)).toEqual(["Session 1 is not running.", "Session 1 is not running."])
    expect(lines).toHaveLength(1)
  })

  it("answers every one-line / message of admins and owners as a command of the group, //help and /!ls included, refuses every / command of members and moderators with one reply, and passes all other messages as prompts, ! messages and multi-line messages included", async () => {
    const chat = new FakeChat()
    const {session, lines} = await channel(chat)
    const dan = member(12, "Dan", T.GroupMemberRole.Admin)
    const mia = member(13, "Mia", T.GroupMemberRole.Member)
    const max = member(14, "Max", T.GroupMemberRole.Moderator)
    chat.members.set(20, [self, invitedAlice, dan, mia, max])
    await session.control.load()
    session.onMessage(event(sessionGroup, item(40, "/model sonnet", from(invitedAlice))))
    session.onMessage(event(sessionGroup, item(41, "//help", from(dan))))
    session.onMessage(event(sessionGroup, item(42, "/!ls", from(dan))))
    session.onMessage(event(sessionGroup, item(43, "/!git status", from(mia))))
    session.onMessage(event(sessionGroup, item(44, "//compact", from(max))))
    session.onMessage(event(sessionGroup, item(45, "!git status", from(invitedAlice))))
    session.onMessage(event(sessionGroup, item(46, "/approve x", from(dan))))
    session.onMessage(event(sessionGroup, item(47, "/pending", from(mia))))
    session.onMessage(event(sessionGroup, item(48, "/approve 1", from(max))))
    session.onMessage(event(sessionGroup, item(49, "/model sonnet", from(mia))))
    session.onMessage(event(sessionGroup, item(50, "/tmp/build.log fails\nfix it", from(mia))))
    session.onMessage(event(sessionGroup, item(51, "!git status", from(mia))))
    session.onMessage(event(sessionGroup, item(52, "//compact\nthen go on", from(mia))))
    session.onMessage(event(sessionGroup, item(53, "//compact\nthen go on", from(dan))))
    session.onMessage(event(sessionGroup, item(54, "/!ls\nthen go on", from(dan))))
    await session["delivery"]
    await session.control["ownerCommands"]
    expect(lines).toEqual([
      {prompt: {text: "!git status", from: "Alice", item: 45}},
      {prompt: {text: "/tmp/build.log fails\nfix it", from: "Mia", item: 50}},
      {prompt: {text: "!git status", from: "Mia", item: 51}},
      {prompt: {text: "//compact\nthen go on", from: "Mia", item: 52}},
      {prompt: {text: "//compact\nthen go on", from: "Dan", item: 53}},
      {prompt: {text: "/!ls\nthen go on", from: "Dan", item: 54}},
    ])
    expect(chat.replies).toEqual([unknownCommand, unknownCommand, unknownCommand, unknownCommand])
    expect(answers(chat)).toEqual([43, 44, 47, 48, 49].map(quotedItemId => [{text: commandsApproversOnly, quotedItemId}]))
  })

  it("answers nothing and performs nothing for a / command of a member that reaches the commands past the one refusal", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const mia = member(13, "Mia", T.GroupMemberRole.Member)
    chat.members.set(20, [self, invitedAlice, mia])
    await session.control.load()
    session.permission({id: id1, requestId: "abcde", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
    await until(() => session.actions.get(1)?.card !== undefined)
    expect(await session.control.ownerCommand(mia, {keyword: "approve", params: "1"})).toBeUndefined()
    expect(session.actions.get(1)?.state).toBe("pending")
  })

  it("answers nothing to a part of a terminal prompt that User posts as one line starting with /, and answers the next command", async () => {
    const chat = new FakeChat()
    const {hub, session, lines} = await channel(chat)
    hub.userContactId = 6
    session.onMessage(event(sessionGroup, item(43, "/9j/4AAQSkZJRgABAQ", from({...member(1006, "User"), memberContactId: 6}))))
    session.onMessage(event(sessionGroup, item(44, "/pending", from(invitedAlice))))
    await until(() => chat.replies.includes("No pending actions."))
    expect(chat.replies).toEqual(["No pending actions."])
    expect(lines).toEqual([])
  })

  it("sends files to the session group with reply at once, without a card, as a reply to a message of the group, under the refused-path rules", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    chat.members.set(20, [self, invitedAlice, mallory])
    await session.control.load()
    chat.chats.get("#20")!.items.push(item(41, "Send the build log", from(invitedAlice)))
    const received = join(sessionFolder(root, id1), "files", "group", "8.txt")
    mkdirSync(join(sessionFolder(root, id1), "files", "group"), {recursive: true})
    writeFileSync(received, "log")
    writeFileSync(join(root, "token"), "secret\n")
    expect((await session.call("reply", {file: received, text: "The log", reply_to: 41}, signal().call))!.structuredContent).toEqual({item: 500})
    expect(chat.sent).toEqual([{chat: [T.ChatType.Group, 20], messages: [{fileSource: {filePath: received}, msgContent: {type: "file", text: "The log"}, mentions: {}, quotedItemId: 41}]}])
    expect(session.actions.all()).toEqual([])
    expect(textOf(await session.call("reply", {file: join(root, "token")}, signal().call))).toMatch(/ is refused: private keys and the server's own files are not sent\.$/)
  })

  it("answers with the group preference that refuses a file of reply or its caption, and returns the core's other errors", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const received = join(sessionFolder(root, id1), "files", "group", "8.txt")
    mkdirSync(join(sessionFolder(root, id1), "files", "group"), {recursive: true})
    writeFileSync(received, "log")
    const refusal = (message: string) => async () => {
      throw new core.ChatAPIError("Chat command error", {type: "error", errorType: {type: "commandError", message}} as unknown as T.ChatError)
    }
    chat.apiSendMessages = refusal("feature not allowed Files and media")
    const result = await session.call("reply", {file: received}, signal().call)
    expect(result!.isError).toBe(true)
    expect(textOf(result)).toBe("Files and media are off in the group of this session; its owners can turn them on in the group's preferences.")
    expect(session.actions.all()).toEqual([])
    chat.apiSendMessages = refusal("feature not allowed SimpleX links")
    expect(textOf(await session.call("reply", {file: received, text: "https://simplex.chat/contact#/?v=2-7&smp=smp%3A%2F%2Fx"}, signal().call))).toBe("SimpleX links are off in the group of this session; its owners can turn them on in the group's preferences.")
    chat.apiSendMessages = refusal("not a member")
    expect(textOf(await session.call("reply", {file: received}, signal().call))).toMatch(/not a member/)
  })

  it("sends an image by reply at once with its caption and preview, as send does", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const map = join(sessionFolder(root, id1), "files", "group", "map.gif")
    mkdirSync(join(sessionFolder(root, id1), "files", "group"), {recursive: true})
    writeFileSync(map, "GIF89a")
    const preview = expect.stringMatching(/^data:image\/png;base64,/)
    expect((await session.call("reply", {file: map, text: "The trail map"}, signal().call))!.structuredContent).toEqual({item: 500})
    expect(chat.sent).toEqual([{chat: [T.ChatType.Group, 20], messages: [{fileSource: {filePath: map}, msgContent: {type: "image", text: "The trail map", image: preview}, mentions: {}}]}])
  })

  it("finds the newest messages that contain a text, past events and deleted messages, in the session group without chat and in a chat of the session, and refuses a chat of another session, the session group and the Main group", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const event = {...item(43, "Alice shared the build log", from(invitedAlice)), content: {type: "rcvGroupEvent", rcvGroupEvent: {type: "memberConnected"}}} as unknown as T.ChatItem
    const deleted = item(44, "The build log is gone", from(invitedAlice))
    chat.chats.get("#20")!.items.push(item(41, "The build log is in build/out.txt\nSee line 3.", from(invitedAlice)), item(42, "Where is the Build Log?", {type: "groupSnd"}), event, {...deleted, meta: {...deleted.meta, itemDeleted: {type: "deleted"}}} as unknown as T.ChatItem)
    chat.chats.set("@4", {chatInfo: ownedContact(4, "Bob", id1), items: [item(51, "Bob's build log")]})
    chat.chats.set("@5", {chatInfo: ownedContact(5, "Eve", id2), items: [item(52, "Eve's build log")]})
    const results = [
      await session.call("search", {text: "build log"}, signal().call),
      await session.call("search", {text: "build log", limit: 1}, signal().call),
      await session.call("search", {chat: "@4", text: "BUILD"}, signal().call),
      await session.call("search", {chat: "@5", text: "build"}, signal().call),
      await session.call("search", {chat: "#20", text: "build"}, signal().call),
      await session.call("search", {chat: "#10", text: "build"}, signal().call),
    ]
    const time = "2026-10-17T10:00:00Z"
    expect(results.map(result => result!.structuredContent ?? textOf(result))).toEqual([
      {messages: [{item: 41, from: "Alice", time, text: "The build log is in build/out.txt…"}, {item: 42, from: "agent", time, text: "Where is the Build Log?"}]},
      {messages: [{item: 42, from: "agent", time, text: "Where is the Build Log?"}]},
      {chat: "@4", messages: [{item: 51, from: "Bob", time, text: "Bob's build log"}]},
      "No chat @5. list shows the agent's chats.",
      "No chat #20. list shows the agent's chats.",
      "No chat #10. list shows the agent's chats.",
    ])
  })

  it("finds a message that contains a text past 120 newer matching events, and reads at most 10 pages of matches", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const items = chat.chats.get("#20")!.items
    const joined = (itemId: number) => ({...item(itemId, "Bob joined for the build log", from(bob)), content: {type: "rcvGroupEvent", rcvGroupEvent: {type: "memberConnected"}}}) as unknown as T.ChatItem
    items.push(item(41, "The build log is in build/out.txt", from(invitedAlice)), ...Array.from({length: 120}, (_, i) => joined(42 + i)))
    const found = await session.call("search", {text: "build log"}, signal().call)
    items.push(...Array.from({length: 1000}, (_, i) => joined(162 + i)))
    const beyond = await session.call("search", {text: "build log"}, signal().call)
    expect([found, beyond].map(result => result!.structuredContent)).toEqual([{messages: [{item: 41, from: "Alice", time: "2026-10-17T10:00:00Z", text: "The build log is in build/out.txt"}]}, {messages: []}])
  })

  it("continues a search with the matches older than before, past more matching step lines than limit, and refuses an item that the chat does not have", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    chat.chats.get("#20")!.items.push(item(41, "The build log is in build/out.txt", from(invitedAlice)), ...Array.from({length: 30}, (_, i) => item(42 + i, `!- 📖 Read build log ${i}!`, {type: "groupSnd"})))
    const items = (result: CallToolResult | undefined) => (result!.structuredContent as {messages: {item: number}[]}).messages.map(({item}) => item)
    const first = items(await session.call("search", {text: "build log"}, signal().call))
    const next = items(await session.call("search", {text: "build log", before: first[0]}, signal().call))
    const missing = textOf(await session.call("search", {text: "build log", before: 999}, signal().call))
    expect([first, next, missing]).toEqual([Array.from({length: 20}, (_, i) => 52 + i), Array.from({length: 11}, (_, i) => 41 + i), "before: #20 has no item 999."])
  })

  it("sends a text by reply, alone or as a reply to a message of the group, and refuses an item that the group does not have, an event and a deleted message", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const joined = {...item(42, "Bob joined", from(bob)), content: {type: "rcvGroupEvent", rcvGroupEvent: {type: "memberConnected"}}} as unknown as T.ChatItem
    const deleted = item(43, "The old build log", from(invitedAlice))
    chat.chats.get("#20")!.items.push(item(41, "The build log is in build/out.txt", from(invitedAlice)), joined, {...deleted, meta: {...deleted.meta, itemDeleted: {type: "deleted"}}} as unknown as T.ChatItem)
    const replies = [
      await session.call("reply", {text: "Here."}, signal().call),
      await session.call("reply", {text: "Here it is.", reply_to: 41}, signal().call),
      await session.call("reply", {text: "Here.", reply_to: 99}, signal().call),
      await session.call("reply", {text: "Here.", reply_to: 42}, signal().call),
      await session.call("reply", {text: "Here.", reply_to: 43}, signal().call),
    ]
    expect([replies.map(result => result!.structuredContent ?? textOf(result)), chat.sent.filter(({chat: [, groupId]}) => groupId === 20).map(({messages}) => messages)]).toEqual([
      [{item: 500}, {item: 501}, "reply_to: #20 has no item 99.", "reply_to: item 42 in #20 is not a message.", "reply_to: item 43 in #20 is deleted."],
      [[{msgContent: {type: "text", text: "Here."}, mentions: {}}], [{msgContent: {type: "text", text: "Here it is."}, mentions: {}, quotedItemId: 41}]],
    ])
  })

  it("refuses a reply whose caption is too long for a message with its file's preview, as send does, before its post", async () => {
    jest.spyOn(core, "resizeImage").mockResolvedValue(`data:image/jpg;base64,${"A".repeat(13_978)}`)
    const chat = new FakeChat()
    const {session} = await channel(chat)
    const photo = join(sessionFolder(root, id1), "files", "group", "photo.jpg")
    mkdirSync(join(sessionFolder(root, id1), "files", "group"), {recursive: true})
    writeFileSync(photo, "photo")
    expect(textOf(await session.call("reply", {file: photo, text: "x".repeat(1100)}, signal().call))).toBe("text: too long for a message with this image; shorten it.")
    expect(chat.sent).toEqual([])
  })

  it("has no command for files of reply: a bare /revoke is unknown in a session group", async () => {
    const chat = new FakeChat()
    const {session} = await channel(chat)
    session.permission({id: id1, requestId: "abcde", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
    await until(() => session.actions.get(1)?.card !== undefined)
    expect(await session.control.ownerCommand(invitedAlice, {keyword: "revoke", params: ""})).toBe(unknownCommand)
    expect(session.actions.get(1)?.state).toBe("pending")
  })

  describe("while files and media are off in the session group", () => {
    const groupPosts = (chat: FakeChat) => chat.sent.filter(({chat: [kind, id]}) => kind === T.ChatType.Group && id === 20).map(({messages: [{msgContent}]}) => msgContent)
    const peerPosts = (chat: FakeChat) => chat.sent.filter(({chat: [kind, id]}) => kind === T.ChatType.Direct && id === 4).map(({messages: [{msgContent}]}) => msgContent.type)

    function filesOff(chat: FakeChat): T.MsgContent[] {
      const send = chat.apiSendMessages.bind(chat)
      chat.apiSendMessages = async (target, messages) => {
        const media = messages.some(({fileSource, msgContent}) => fileSource !== undefined || ["image", "video", "file"].includes(msgContent.type))
        if (target[0] === T.ChatType.Group && target[1] === 20 && media) throw new core.ChatAPIError("Chat command error", {type: "error", errorType: {type: "commandError", message: "feature not allowed Files and media"}} as unknown as T.ChatError)
        return send(target, messages)
      }
      const edits: T.MsgContent[] = []
      const update = chat.apiUpdateChatItem.bind(chat)
      chat.apiUpdateChatItem = async (type, chatId, itemId, msgContent) => (edits.push(msgContent), update(type, chatId, itemId, msgContent))
      return edits
    }

    async function sendSetup(name: string): Promise<{chat: FakeChat; session: Session; edits: T.MsgContent[]; file: string}> {
      const chat = new FakeChat()
      const {session} = await channel(chat)
      chat.chats.set("@4", {chatInfo: ownedContact(4, "SimpleX Directory", id1), items: []})
      const edits = filesOff(chat)
      mkdirSync(join(sessionFolder(root, id1), "files", "group"), {recursive: true})
      const file = join(sessionFolder(root, id1), "files", "group", name)
      writeFileSync(file, "GIF89a")
      return {chat, session, edits, file}
    }

    it.each([["map.gif", "image"], ["trail.mp4", "video"]])("posts the card of a send of %s as text, sends the file after the approval, and edits the card as text", async (name, type) => {
      const {chat, session, edits, file} = await sendSetup(name)
      const sending = session.call("send", {chat: "@4", text: "The trail map", file, wait: 0}, signal().call)
      await until(() => session.actions.get(1)?.card !== undefined)
      expect(groupPosts(chat)).toEqual([{type: "text", text: expect.stringMatching(/^I want to send a message to bot SimpleX Directory:\n/)}])
      expect(await session.control.ownerCommand(invitedAlice, {keyword: "approve", params: "@4 1"})).toBeUndefined()
      expect((await sending)!.structuredContent).toMatchObject({status: "done", chat: "@4"})
      expect(peerPosts(chat)).toEqual([type])
      await until(() => edits.length === 1)
      expect(edits).toEqual([{type: "text", text: expect.stringMatching(/\nApproved by Alice\.$/)}])
    })

    it.each([["map.gif", "image"], ["trail.mp4", "video"]])("posts the outcome card of a send of %s in mode host as text", async (name, type) => {
      const {chat, session, file} = await sendSetup(name)
      session.actions.mode = "host"
      expect((await session.call("send", {chat: "@4", text: "The trail map", file, wait: 0}, signal().call))!.structuredContent).toMatchObject({status: "done", chat: "@4"})
      expect(peerPosts(chat)).toEqual([type])
      await until(() => groupPosts(chat).length === 1)
      expect(groupPosts(chat)).toEqual([{type: "text", text: expect.stringMatching(/^I sent a message to bot SimpleX Directory:\n/)}])
    })

    const download = (session: Session, name: string, type: "image" | "video" | "file") =>
      session.actions.create("d", {tool: "download", input: {chat: "@4", item: 30}, subject: {kind: "bot", name: "SimpleX Directory", incognito: false}, chat: "@4", item: 30, from: "SimpleX Directory", file: {fileId: 7, name, size: 2400, type, preview: "data:image/jpg;base64,/9j/small"}}, undefined, 1, "requests")

    it.each([["map.jpg", "image"], ["trail.mp4", "video"]] as const)("posts the card of a download of %s as text and edits it as text", async (name, type) => {
      const chat = new FakeChat()
      const {session} = await channel(chat)
      const edits = filesOff(chat)
      const action = download(session, name, type)
      await until(() => action.card !== undefined)
      expect(groupPosts(chat)).toEqual([{type: "text", text: expect.stringMatching(/^I want to download a file /)}])
      session.actions.reject(action, "Alice")
      await until(() => edits.length === 1)
      expect(edits).toEqual([{type: "text", text: expect.stringMatching(/\nRejected by Alice\.$/)}])
    })

    it("answers a /forward whose file the core refuses that files and media are off, and deletes the copy", async () => {
      const chat = new FakeChat()
      const {session} = await channel(chat)
      filesOff(chat)
      const action = download(session, "report.pdf", "file")
      await until(() => action.card !== undefined)
      const copy = join(sessionFolder(root, id1), "files", "sent", "copy", "report.pdf")
      mkdirSync(join(sessionFolder(root, id1), "files", "sent", "copy"), {recursive: true})
      writeFileSync(copy, "report")
      session.tools.forwardFile = async () => copy
      expect(await session.control.ownerCommand(invitedAlice, {keyword: "forward", params: "@4 1"})).toBeUndefined()
      await until(() => groupPosts(chat).length === 2)
      expect(groupPosts(chat)[1]).toEqual({type: "text", text: "Action 1: Files and media are off in the group of this session; its owners can turn them on in the group's preferences."})
      expect(existsSync(copy)).toBe(false)
      expect(action.state).toBe("pending")
    })
  })

  describe("while a preference of the session group refuses a post", () => {
    const groupPosts = (chat: FakeChat) => chat.sent.filter(({chat: [kind, id]}) => kind === T.ChatType.Group && id === 20).map(({messages: [{msgContent}], messages}) => ({text: messages.map(({msgContent: {text}}) => text).join("\n"), type: msgContent.type}))
    const link = "https://simplex.chat/contact#/?v=2-7&smp=smp%3A%2F%2Fx"
    const refusal = (feature: string) => new core.ChatAPIError("Chat command error", {type: "error", errorType: {type: "commandError", message: `feature not allowed ${feature}`}} as unknown as T.ChatError)
    const off = (feature: string) => `${feature} are off in the group of this session; its owners can turn them on in the group's preferences.`

    function refuseInGroup(chat: FakeChat): void {
      const send = chat.apiSendMessages.bind(chat)
      const update = chat.apiUpdateChatItem.bind(chat)
      chat.apiSendMessages = async (target, messages, live) => {
        if (target[0] === T.ChatType.Group && target[1] === 20 && messages.some(({msgContent}) => msgContent.text.includes(link))) throw refusal("SimpleX links")
        if (target[0] === T.ChatType.Group && target[1] === 20 && messages.some(({msgContent}) => msgContent.type === "voice")) throw refusal("Voice messages")
        return send(target, messages, live)
      }
      chat.apiUpdateChatItem = async (type, chatId, itemId, msgContent, ...rest) => {
        if (chatId === 20 && msgContent.text.includes(link)) throw refusal("SimpleX links")
        return update(type, chatId, itemId, msgContent, ...rest)
      }
    }

    function failDirectSends(chat: FakeChat): void {
      const send = chat.apiSendMessages.bind(chat)
      chat.apiSendMessages = async (target, messages, live) => {
        if (target[0] === T.ChatType.Direct) throw new Error("contact not ready")
        return send(target, messages, live)
      }
    }

    it("posts that Claude's answer was not posted, naming the preference, with the end line of the turn", async () => {
      const chat = new FakeChat()
      const {session} = await channel(chat)
      refuseInGroup(chat)
      await session.turn({id: id1, answer: `The bot's address is ${link}`})
      expect(groupPosts(chat)).toEqual([{type: "text", text: `Claude's answer was not posted: ${off("SimpleX links")}\n!- Done!`}])
      expect(priorities(chat)).toEqual([[1]])
    })

    it("quotes a member's prompt in the refusal of an answer posted without an opening message only when another message follows the prompt in the group", async () => {
      const chat = new FakeChat()
      const {session} = await channel(chat)
      refuseInGroup(chat)
      const items = chat.chats.get("#20")!.items
      items.push(item(70, "Where is the bot?", from(invitedAlice)))
      await ownerPrompt(session, 70, "Where is the bot?")
      await session.turn({id: id1, answer: `The bot's address is ${link}`})
      items.push(item(71, "And the group?", from(invitedAlice)), item(900, "!- 🔍 Search the group!", {type: "groupSnd"}))
      await ownerPrompt(session, 71, "And the group?")
      await session.turn({id: id1, answer: `The group's address is ${link}`})
      expect(answers(chat).map(([{text, quotedItemId}]) => [text.split(":")[0], quotedItemId])).toEqual([["Claude's answer was not posted", undefined], ["Claude's answer was not posted", 71]])
    })

    it("posts one refusal for an answer that the preference refuses, streamed or not, in the turn's opening message when the refused post would fill it, and does not post the answer again", async () => {
      jest.useFakeTimers({doNotFake: ["nextTick", "setImmediate", "queueMicrotask"]})
      const chat = new FakeChat()
      const {session} = await channel(chat)
      refuseInGroup(chat)
      const text = async (at: number, message: string, index: number, delta: string, final = false): Promise<void> => {
        await session.turn({id: id1, at, text: {message, index, final, delta}})
        await session["liveOrder"]
      }
      await session.turn({id: id1, at: 1, prompt: "Find the bot", typed: true})
      await text(2, "m1", 0, `The bot's address is ${link}\n`)
      await text(2, "m1", 1, "", true)
      await session.turn({id: id1, at: 3, answer: `The bot's address is ${link}`})
      await session.turn({id: id1, at: 4, prompt: "And the group?", typed: true})
      await text(5, "m2", 0, "Here is the group.\n")
      await text(5, "m2", 1, `Its address is ${link}\n`)
      await jest.advanceTimersByTimeAsync(3_000)
      await session["liveOrder"]
      await text(5, "m2", 2, "", true)
      await session.turn({id: id1, at: 7, answer: `Here is the group.\nIts address is ${link}`})
      await session.turn({id: id1, at: 8, prompt: "Post it", typed: true})
      await session.turn({id: id1, at: 9, answer: `See ${link}`})
      await session["finalizing"]
      expect(shown(chat)).toEqual([
        {text: `Claude's text was not posted: ${off("SimpleX links")}`, quotedItemId: undefined},
        {text: "Here is the group.\n", quotedItemId: undefined},
        {text: `Claude's text was not posted: ${off("SimpleX links")}`, quotedItemId: undefined},
        endedIn(`Claude's answer was not posted: ${off("SimpleX links")}`, "1 ms"),
      ])
      expect(chat.updates.flatMap(({text}, i) => (text.includes("was not posted") ? [[text.split(":")[0], chat.updatePriorities[i].priority]] : []))).toEqual([
        ["Claude's text was not posted", 0],
        ["Claude's answer was not posted", 1],
      ])
    })

    it("finalizes the turn's opening message with ⏹️ Stopped when its update with the refusal fails too, and posts nothing more", async () => {
      const chat = new FakeChat()
      const {session} = await channel(chat)
      refuseInGroup(chat)
      const update = chat.apiUpdateChatItem.bind(chat)
      chat.apiUpdateChatItem = async (type, chatId, itemId, msgContent, live) => {
        if (msgContent.text.startsWith("Claude's answer was not posted")) throw new Error("network")
        return update(type, chatId, itemId, msgContent, live)
      }
      const opening = chat.nextItemId
      await session.turn({id: id1, at: 1, prompt: "Find the bot", typed: true})
      await session.turn({id: id1, at: 2, answer: `See ${link}`})
      await session["finalizing"]
      expect(chat.updates).toEqual([{chatId: 20, itemId: opening, text: "⏹️ Stopped"}])
      expect(groupPosts(chat).map(({text}) => text)).toEqual([""])
    })

    it("fills the turn's opening message with the refusal of the step that would fill it, and posts nothing at the step's end", async () => {
      jest.useFakeTimers({doNotFake: ["nextTick", "setImmediate", "queueMicrotask"]})
      const chat = new FakeChat()
      const {session} = await channel(chat)
      refuseInGroup(chat)
      await session.turn({id: id1, at: 1, prompt: "Fetch the page", typed: true})
      await session.turn({id: id1, at: 2, step: {id: "toolu_1", text: `🌐 Fetch ${link}`}})
      await jest.advanceTimersByTimeAsync(10_000)
      await session.turn({id: id1, at: 3, step: {id: "toolu_1", text: `🌐 Fetch ${link} ✅ 41 ms`, end: true}})
      await session["finalizing"]
      expect(shown(chat)).toEqual([{text: `Claude's note was not posted: ${off("SimpleX links")}`, quotedItemId: undefined}])
    })

    it("posts one refusal for a text whose final update is refused while its scheduled update waits behind it, and no update after it", async () => {
      jest.useFakeTimers({doNotFake: ["nextTick", "setImmediate", "queueMicrotask"]})
      const chat = new FakeChat()
      const {session} = await channel(chat)
      refuseInGroup(chat)
      const send = chat.apiSendMessages.bind(chat)
      const held: (() => void)[] = []
      chat.apiSendMessages = (target, messages, live) => (messages[0].msgContent.text.startsWith("💻") ? new Promise(resolve => held.push(() => resolve(send(target, messages, live)))) : send(target, messages, live))
      const line = chat.nextItemId
      const text = (index: number, delta: string, final = false) => session.turn({id: id1, at: 1, text: {message: "m1", index, final, delta}})
      await text(0, "Checking the bot.\n")
      await session["liveOrder"]
      await text(1, `Its address is ${link}\n`)
      await session["liveOrder"]
      await session.turn({id: id1, at: 2, step: {id: "toolu_1", text: "💻 Run the tests"}})
      const step = session.turn({id: id1, at: 3, step: {id: "toolu_1", text: "💻 Run the tests ✅ 41 ms", end: true}})
      await text(2, "", true)
      await jest.advanceTimersByTimeAsync(3_000)
      expect(held).toHaveLength(1)
      held[0]()
      await step
      await session["liveOrder"]
      expect(groupPosts(chat).map(({text}) => text)).toEqual(["Checking the bot.\n", "💻 Run the tests ✅ 41 ms", `Claude's text was not posted: ${off("SimpleX links")}`])
      expect(chat.updates).toEqual([{chatId: 20, itemId: line, text: "Checking the bot.\n"}])
    })

    it("posts one refusal for a text whose first part is refused when the text outgrows a message, and nothing more of that text", async () => {
      const chat = new FakeChat()
      const {session} = await channel(chat)
      refuseInGroup(chat)
      await session.turn({id: id1, at: 1, text: {message: "m1", index: 0, final: false, delta: `${link} ${"a".repeat(15000)}\n`}})
      await session.turn({id: id1, at: 1, text: {message: "m1", index: 1, final: true, delta: "Done."}})
      await session["liveOrder"]
      expect(groupPosts(chat).map(({text}) => text)).toEqual([`Claude's text was not posted: ${off("SimpleX links")}`])
      expect(chat.updates).toEqual([])
    })

    it("keeps the first part of a long answer in the opening message when the preference refuses a later part", async () => {
      const chat = new FakeChat()
      const {session} = await channel(chat)
      refuseInGroup(chat)
      const opening = chat.nextItemId
      const first = "a".repeat(14962)
      await session.turn({id: id1, at: 1, prompt: "Find the bot"})
      await session.turn({id: id1, at: 2, answer: `${first}See ${link}`})
      await session["finalizing"]
      expect(chat.updates).toEqual([{chatId: 20, itemId: opening, text: first}])
      expect(groupPosts(chat)).toEqual([
        {type: "text", text: ""},
        {type: "text", text: `Claude's answer was not posted: ${off("SimpleX links")}\n!- Done in 1 ms!`},
      ])
    })

    it("posts that Claude's text was not posted, naming the preference, once for a text, and finalizes its message with the text accepted last", async () => {
      const chat = new FakeChat()
      const {session} = await channel(chat)
      refuseInGroup(chat)
      const line = chat.nextItemId
      await session.turn({id: id1, at: 1, text: {message: "m1", index: 0, final: false, delta: "Checking the bot.\n"}})
      await session.turn({id: id1, at: 2, text: {message: "m1", index: 1, final: false, delta: `Its address is ${link}\n`}})
      await session.turn({id: id1, at: 3, text: {message: "m1", index: 2, final: true, delta: "Done."}})
      await session.turn({id: id1, at: 4, text: {message: "m2", index: 0, final: true, delta: `See ${link}`}})
      await session["liveOrder"]
      expect(groupPosts(chat)).toEqual([
        {type: "text", text: "Checking the bot.\n"},
        {type: "text", text: `Claude's text was not posted: ${off("SimpleX links")}`},
        {type: "text", text: `Claude's text was not posted: ${off("SimpleX links")}`},
      ])
      expect(chat.updates).toEqual([{chatId: 20, itemId: line, text: "Checking the bot.\n"}])
    })

    it("posts that Claude's note was not posted, naming the preference, once for a note and once for a step, and nothing at the step's end", async () => {
      jest.useFakeTimers({doNotFake: ["nextTick", "setImmediate", "queueMicrotask"]})
      const chat = new FakeChat()
      const {session} = await channel(chat)
      refuseInGroup(chat)
      await session.turn({id: id1, prompt: "Another Claude session sent a message: ...", typed: false, note: `✉️ Message from reviewer: Join ${link}`})
      await session.turn({id: id1, at: 1, step: {id: "toolu_1", text: `🌐 Fetch ${link}`}})
      await jest.advanceTimersByTimeAsync(10_000)
      await session.turn({id: id1, at: 2, step: {id: "toolu_1", text: `🌐 Fetch ${link} ✅ 41 ms`, end: true}})
      expect(groupPosts(chat)).toEqual([1, 2].map(() => ({type: "text", text: `Claude's note was not posted: ${off("SimpleX links")}`})))
      expect(chat.updates).toEqual([])
    })

    it("posts that User's prompt was not posted, naming the preference, and posts the answer", async () => {
      const chat = new FakeChat()
      const {hub, session} = await channel(chat)
      hub.user = {post: async () => Promise.reject(refusal("SimpleX links"))} as unknown as User
      await session.turn({id: id1, at: 1, prompt: `Open ${link}`})
      await session.turn({id: id1, at: 2, answer: "Opened."})
      expect(shown(chat)).toEqual([{text: "User's prompt was not posted: SimpleX links are not allowed for User in the group of this session; its owners can allow them in the group's preferences.", quotedItemId: undefined}, endedIn("Opened.", "1 ms")])
    })

    it("posts that a card was not posted, naming the preference, and fails its action with that text", async () => {
      const chat = new FakeChat()
      const {session} = await channel(chat)
      refuseInGroup(chat)
      const action = session.actions.create("s", {tool: "send", input: {chat: "@4", text: `Join ${link}`}, subject: {kind: "bot", name: "SimpleX Directory", incognito: false}, chat: "@4", mentions: [], responses: new Collected()}, undefined, 1, "requests")
      await until(() => action.state === "failed")
      expect(action.error).toBe(off("SimpleX links"))
      expect(groupPosts(chat)).toEqual([{type: "text", text: `Action 1: ${off("SimpleX links")}`}])
    })

    it("posts that an action performed in mode host was performed and its card was not posted, naming the preference, and the action stays done", async () => {
      const chat = new FakeChat()
      const {session} = await channel(chat)
      chat.chats.set("@4", {chatInfo: ownedContact(4, "SimpleX Directory", id1), items: []})
      refuseInGroup(chat)
      session.actions.mode = "host"
      const result = (await session.call("send", {chat: "@4", text: `Join ${link}`, wait: 0}, signal().call))!.structuredContent
      await until(() => groupPosts(chat).length === 1)
      expect(groupPosts(chat)).toEqual([{type: "text", text: `Action 1 was performed; its card was not posted: ${off("SimpleX links")}`}])
      expect(result).toMatchObject({status: "done", chat: "@4"})
    })

    it("posts that an action performed in mode host failed and its card was not posted, naming the preference, and the action stays failed", async () => {
      const chat = new FakeChat()
      const {session} = await channel(chat)
      chat.chats.set("@4", {chatInfo: ownedContact(4, "SimpleX Directory", id1), items: []})
      refuseInGroup(chat)
      failDirectSends(chat)
      session.actions.mode = "host"
      const result = (await session.call("send", {chat: "@4", text: `Join ${link}`, wait: 0}, signal().call))!.structuredContent
      await until(() => groupPosts(chat).length === 1)
      expect(groupPosts(chat)).toEqual([{type: "text", text: `Action 1 failed; its card was not posted: ${off("SimpleX links")}`}])
      expect(result).toMatchObject({status: "failed", error: "contact not ready"})
    })

    const approve = (session: Session, action: Action): void => session.actions.approve(action, "Alice")
    const reject = (session: Session, action: Action): void => session.actions.reject(action, "Alice")
    const end = (session: Session, action: Action): void => session.actions.end(action)
    const expire = (session: Session, action: Action): void => {
      jest.spyOn(Date, "now").mockReturnValue(action.expires)
      session.actions.expireDue()
    }

    it.each([
      ["was performed", approve, false],
      ["failed", approve, true],
      ["was rejected", reject, false],
      ["expired", expire, false],
      ["ended", end, false],
    ] as const)("posts that an action %s and its card was not updated, naming the preference", async (outcome, decide, sendFails) => {
      const chat = new FakeChat()
      const {session} = await channel(chat)
      if (sendFails) failDirectSends(chat)
      const action = session.actions.create("s", {tool: "send", input: {chat: "@4", text: "hi"}, subject: {kind: "bot", name: "SimpleX Directory", incognito: false}, chat: "@4", mentions: [], responses: new Collected()}, undefined, 1, "requests")
      await until(() => action.card !== undefined)
      chat.apiUpdateChatItem = async () => Promise.reject(refusal("SimpleX links"))
      decide(session, action)
      await until(() => groupPosts(chat).length === 2)
      expect(groupPosts(chat)[1]).toEqual({type: "text", text: `Action 1 ${outcome}; its card was not updated: ${off("SimpleX links")}`})
    })

    it("answers a /forward of a voice message whose post the core refuses with the preference, not that the file was not received", async () => {
      const chat = new FakeChat()
      const {session} = await channel(chat)
      refuseInGroup(chat)
      const action = session.actions.create("d", {tool: "download", input: {chat: "@4", item: 30}, subject: {kind: "bot", name: "SimpleX Directory", incognito: false}, chat: "@4", item: 30, from: "SimpleX Directory", file: {fileId: 7, name: "memo.m4a", size: 2400, type: "voice", duration: 5}}, undefined, 1, "requests")
      await until(() => action.card !== undefined)
      const copy = join(sessionFolder(root, id1), "files", "sent", "voice", "memo.m4a")
      mkdirSync(join(sessionFolder(root, id1), "files", "sent", "voice"), {recursive: true})
      writeFileSync(copy, "voice")
      session.tools.forwardFile = async () => copy
      expect(await session.control.ownerCommand(invitedAlice, {keyword: "forward", params: "@4 1"})).toBeUndefined()
      await until(() => groupPosts(chat).length === 2)
      expect(groupPosts(chat)[1]).toEqual({type: "text", text: `Action 1: ${off("Voice messages")}`})
    })
  })
})

describe("goals", () => {
  const sessionGroup = groupChat(group(20, "1 · auth"))
  const from = (sender: T.GroupMember): T.CIDirection => ({type: "groupRcv", groupMember: sender})
  const message = (n: number, text: string, sender: T.GroupMember = invitedAlice, extra: object = {}): ChatEvent => ({type: "newChatItems", user, chatItems: [event(sessionGroup, {...item(n, text, from(sender)), ...extra} as T.ChatItem)]}) as unknown as ChatEvent
  const edited = (n: number, text: string, sender: T.GroupMember = invitedAlice): ChatEvent => {
    const ci = item(n, text, from(sender))
    return {type: "chatItemUpdated", user, chatItemUpdate: {...event(sessionGroup, {...ci, meta: {...ci.meta, itemEdited: true}}), prevChatItem: ci}} as unknown as ChatEvent
  }
  const deleted = (n: number): ChatEvent => ({type: "chatItemsDeleted", user, chatItemDeletions: [{deletedChatItem: event(sessionGroup, item(n, "", from(invitedAlice)))}], byUser: false, timed: false}) as unknown as ChatEvent
  const posts = (chat: FakeChat) => chat.sent.filter(({chat: [, id]}) => id === 20).map(({messages: [{msgContent, quotedItemId, priority}]}) => ({text: msgContent.text, quotedItemId, priority}))
  const reminderText = "Continue working on the goal in the quoted message. If it is done, if you cannot continue until a member answers, or if it cannot be done, call the `goal` tool."
  const checkInText = "A background command is still running. Check its output now. If it is stuck, fix it or stop it. Then continue working on the goal in the quoted message, or call the `goal` tool."
  const ownGoal = "Claude Code's own goal is set; clear it in its terminal with /goal clear."

  async function goalSession(chat: FakeChat, status = "idle") {
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "auth"))
    await withOwner(chat, session)
    const lines: AttachLine[] = []
    session.onLine = line => lines.push(line)
    session.record = join(root, "claude.json")
    writeFileSync(session.record, JSON.stringify({status}))
    const setStatus = (value: string): void => writeFileSync(session.record!, JSON.stringify({status: value}))
    const send = async (...events: ChatEvent[]): Promise<void> => {
      for (const sent of events) await hub["onEvent"](sent)
      await session["delivery"]
    }
    const remind = async (): Promise<void> => {
      const known = lines.length
      await hub.showSessions()
      await until(() => lines.length === known + 1)
    }
    const goal = () => session["data"].goal
    return {hub, session, lines, setStatus, send, remind, goal}
  }

  it("sets a goal at /goal TEXT of an admin or owner, on one line or more, passes the message to Claude, confirms it with ✅ and keeps it in the group's custom data; refuses a member's /goal with the one refusal and ignores User's", async () => {
    const chat = new FakeChat()
    const {hub, session, lines, send} = await goalSession(chat)
    hub.userContactId = 6
    await send(message(40, "/goal Fix the build\nthen run the tests"), message(41, "/goal Fix the build", bob), message(42, "/goal clear", {...member(1006, "User"), memberContactId: 6}))
    expect(lines).toEqual([{prompt: {text: "/goal Fix the build\nthen run the tests", from: "Alice", item: 40}}])
    expect(chat.reactions).toEqual([{chatId: 20, itemId: 40, add: true, reaction: {type: "emoji", emoji: "✅"}}])
    expect(posts(chat)).toEqual([{text: commandsApproversOnly, quotedItemId: 41, priority: undefined}])
    await session.control["writes"]
    const {customData} = (chat.chats.get("#20")!.chatInfo as T.ChatInfo.Group).groupInfo
    expect(customData).toMatchObject({simplexMcpSession: {session: 1, goal: {text: "Fix the build\nthen run the tests", item: 40, from: "Alice", at: expect.any(Number), turns: 0, state: "active", resend: false, answersWithoutTools: 0}}})
  })

  it("posts the line of the goal tool's report after the answer of its turn, in place of the reminder, quoting the goal's message, also for a blocked goal", async () => {
    const chat = new FakeChat()
    const {hub, session, lines, send} = await goalSession(chat)
    await send(message(40, "/goal Fix the build"))
    expect(textOf(await session.call("goal", {status: "blocked", reason: "tests need\nthe API key!"}, signal().call))).toBe("{}")
    await session.turn({id: id1, answer: "I need the API key.", toolUses: 2})
    await hub.showSessions()
    expect(posts(chat).map(({text, priority}) => [text, priority])).toEqual([
      ["I need the API key.\n!- Done!", 1],
      ["!- goal blocked: tests need the API keyǃ!", 1],
    ])
    expect(posts(chat)[1].quotedItemId).toBe(40)
    await session.turn({id: id1, answer: "Still waiting.", toolUses: 0})
    await session.call("goal", {status: "completed"}, signal().call)
    await session.turn({id: id1, answer: "Done anyway.", toolUses: 1})
    await hub.showSessions()
    expect(posts(chat).at(-1)).toEqual({text: "!- goal completed!", quotedItemId: 40, priority: 1})
    expect(lines).toHaveLength(1)
  })

  it("applies the goal tool's report and counts the turn also when the post of the answer fails", async () => {
    const chat = new FakeChat()
    const {session, send, goal} = await goalSession(chat)
    await send(message(40, "/goal Fix the build"))
    await session.call("goal", {status: "completed"}, signal().call)
    const sendMessages = chat.apiSendMessages.bind(chat)
    chat.apiSendMessages = async (target, messages, live) => (messages[0].msgContent.text.startsWith("Done.") ? Promise.reject(new Error("network")) : sendMessages(target, messages, live))
    await expect(session.turn({id: id1, answer: "Done.", toolUses: 1})).rejects.toThrow("network")
    expect(goal()).toMatchObject({state: "completed", turns: 1})
    expect(posts(chat).at(-1)).toEqual({text: "!- goal completed!", quotedItemId: 40, priority: 1})
  })

  it("posts ↻ goal reminder small and silent, quoting the goal's message, at the first read of Claude Code's state without busy after an answer, passes the reminder as a prompt from Claude in reply to the goal's message, shows working until Claude Code is busy, and writes the goal without its reminder into the group's custom data once for the answer", async () => {
    const chat = new FakeChat()
    const {hub, session, lines, setStatus, send, remind} = await goalSession(chat, "busy")
    const stored = () => chat.customData.filter(({chat: ref}) => ref === "#20").map(({customData}) => customData)
    await send(message(40, "/goal Fix the build"))
    await session.control["writes"]
    const written = stored().length
    await session.turn({id: id1, answer: "Step 1 done.", toolUses: 3})
    await hub.showSessions()
    expect(lines).toHaveLength(1)
    setStatus("idle")
    await remind()
    expect(posts(chat).at(-1)).toEqual({text: "!- ↻ goal reminder!", quotedItemId: 40, priority: -1})
    expect(lines[1]).toEqual({prompt: {text: `> /goal Fix the build\n${reminderText}`, from: "agent", item: expect.any(Number), replyTo: {item: 40, from: "Alice"}}})
    expect(session.stateLine()).toBe("🟢 1 · auth: working")
    setStatus("busy")
    await hub.showSessions()
    setStatus("idle")
    await hub.showSessions()
    expect(session.stateLine()).toBe("🔴 1 · auth: idle")
    await session.control["writes"]
    expect(stored().slice(written)).toEqual([{simplexMcpSession: {session: 1, goal: {text: "Fix the build", item: 40, from: "Alice", at: expect.any(Number), turns: 1, state: "active", resend: false, answersWithoutTools: 0}}}])
  })

  it("shows Claude Code's own state from the first read after the reminder's send, also when Claude Code is not busy then", async () => {
    const chat = new FakeChat()
    const {hub, session, send, remind} = await goalSession(chat)
    await send(message(40, "/goal Fix the build"))
    await session.turn({id: id1, answer: "Step 1 done.", toolUses: 1})
    await remind()
    expect(session.stateLine()).toBe("🟢 1 · auth: working")
    await hub.showSessions()
    expect(session.stateLine()).toBe("🔴 1 · auth: idle")
  })

  it("resumes a blocked or paused goal with ▶️ Goal resumed at a person's message, reply, reaction, edit or typed terminal prompt, and not at Claude Code's own prompt or a command", async () => {
    const chat = new FakeChat()
    const {session, send, goal} = await goalSession(chat)
    await send(message(40, "/goal Fix the build"))
    const block = async (): Promise<void> => {
      await session.call("goal", {status: "blocked"}, signal().call)
      await session.turn({id: id1, answer: "Blocked."})
    }
    const resumed = () => posts(chat).filter(({text}) => text === "!- ▶️ Goal resumed!")
    const reacted = {type: "chatItemReaction", user, added: true, reaction: {chatInfo: sessionGroup, chatReaction: {chatDir: from(invitedAlice), chatItem: item(57, "Blocked.", {type: "groupSnd"}), sentAt: "", reaction: {type: "emoji", emoji: "👍"}}}} as unknown as ChatEvent
    const quoted = {quotedItem: {chatDir: {type: "groupSnd"}, itemId: 57, sentAt: "", content: {type: "text", text: "Blocked."}}}
    await block()
    await session.turn({id: id1, prompt: "<task-notification>\n<summary>Build done</summary>\n</task-notification>", typed: false})
    await send(message(44, "/pending"))
    await session.control["ownerCommands"]
    expect(resumed()).toEqual([])
    const prompts = [() => send(message(41, "Here is the key")), () => send(message(42, "Use this one", invitedAlice, quoted)), () => send(reacted), () => send(edited(41, "Here is the new key")), () => session.turn({id: id1, prompt: "Go on", typed: true})]
    for (const [i, prompt] of prompts.entries()) {
      expect(goal()?.state).toBe("blocked")
      await prompt()
      expect(goal()).toMatchObject({state: "active", answersWithoutTools: 0})
      expect(resumed()).toHaveLength(i + 1)
      await block()
    }
    expect(resumed()[0]).toEqual({text: "!- ▶️ Goal resumed!", quotedItemId: 40, priority: -1})
  })

  it("pauses the goal at the third answer in a row to reminders without a tool use, with the pause line; a turn with a tool use sets the count to 0, an answer without its tool uses leaves it, and a message resumes the goal", async () => {
    const chat = new FakeChat()
    const {session, send, remind, goal} = await goalSession(chat)
    await send(message(40, "/goal Fix the build"))
    const counts: unknown[] = []
    for (const toolUses of [0, 0, 2, undefined, 0, 0, 0]) {
      await session.turn({id: id1, answer: "Working.", toolUses})
      const current = goal()!
      counts.push(current.state === "active" ? current.answersWithoutTools : current.state)
      if (current.state === "active") await remind()
    }
    expect(counts).toEqual([0, 1, 0, 0, 1, 2, "paused"])
    expect(posts(chat).at(-1)).toEqual({text: "!- ⏸️ Goal paused: 3 turns without a tool use. Send a message here to continue.!", quotedItemId: 40, priority: 1})
    await send(message(45, "Continue"))
    expect(goal()).toMatchObject({state: "active", answersWithoutTools: 0})
  })

  it("sends no reminder after an answer while a subagent or a workflow works, and one after the next answer once they ended", async () => {
    const chat = new FakeChat()
    const {hub, session, lines, send, remind} = await goalSession(chat)
    await send(message(40, "/goal Fix the build"))
    await session.turn({id: id1, agent: {id: "a1", agent: {role: "subagent", type: "Explore", description: "Find the tests", toolUse: "toolu_1", transcript: join(root, "a1.jsonl")}, start: true}})
    await session.turn({id: id1, workflow: {toolUse: "toolu_2", run: "r1", name: "review", folder: root}})
    await session.turn({id: id1, answer: "Started both.", toolUses: 2})
    await session.turn({id: id1, task: {toolUse: "toolu_1", status: "completed"}})
    await session.turn({id: id1, answer: "The subagent ended.", toolUses: 0})
    await hub.showSessions()
    expect(lines).toHaveLength(1)
    await session.turn({id: id1, task: {toolUse: "toolu_2", status: "completed"}})
    await session.turn({id: id1, answer: "The workflow ended.", toolUses: 0})
    await remind()
    expect(lines[1].prompt?.text).toBe(`> /goal Fix the build\n${reminderText}`)
  })

  it("sends no reminder after an answer while a teammate works, and one after the next answer once it is idle", async () => {
    const chat = new FakeChat()
    const {hub, session, lines, send, remind} = await goalSession(chat)
    await send(message(40, "/goal Fix the build"))
    const reviewer = {role: "teammate" as const, name: "reviewer", description: "Review the diff", transcript: join(root, "t1.jsonl")}
    await session.turn({id: id1, agent: {id: "t1", agent: reviewer, start: true}})
    await session.turn({id: id1, answer: "Started reviewer.", toolUses: 1})
    await hub.showSessions()
    expect(lines).toHaveLength(1)
    await session.turn({id: id1, agent: {id: "t1", agent: reviewer, stop: "Two issues."}})
    await session.turn({id: id1, answer: "reviewer is idle.", toolUses: 0})
    await remind()
    expect(lines[1].prompt?.text).toBe(`> /goal Fix the build\n${reminderText}`)
  })

  it("holds the reminder while Claude Code works in the background, sends check-ins after 30 minutes, 1 hour, then every 2 hours, counts the answers to them, and sends the reminder after the answer of the job's end", async () => {
    const chat = new FakeChat()
    const {hub, session, lines, setStatus, send, remind, goal} = await goalSession(chat, "shell")
    let now = Date.now()
    jest.spyOn(Date, "now").mockImplementation(() => now)
    await send(message(40, "/goal Fix the build"))
    await session.turn({id: id1, answer: "Started the build in the background.", toolUses: 1})
    const held = (): number => {
      const current = goal()
      const reminder = current?.state === "active" ? current.reminder : undefined
      return reminder?.state === "held" ? reminder.until - now : NaN
    }
    const waits: number[] = []
    const counts: unknown[] = []
    for (const toolUses of [0, 1, 1]) {
      await hub.showSessions()
      expect(session.stateLine()).toBe("⚙️ 1 · auth: working in the background")
      waits.push(held())
      now += held() - 1
      await hub.showSessions()
      expect(lines).toHaveLength(waits.length)
      now += 1
      await remind()
      expect(lines.at(-1)!.prompt?.text).toBe(`> /goal Fix the build\n${checkInText}`)
      await session.turn({id: id1, answer: "The build still runs.", toolUses})
      const current = goal()
      counts.push(current?.state === "active" ? current.answersWithoutTools : current?.state)
    }
    await hub.showSessions()
    waits.push(held())
    expect(waits).toEqual([30, 60, 120, 120].map(minutes => minutes * 60_000))
    expect(counts).toEqual([1, 0, 0])
    setStatus("idle")
    await session.turn({id: id1, answer: "The build passed.", toolUses: 1})
    await remind()
    expect(lines.at(-1)!.prompt?.text).toBe(`> /goal Fix the build\n${reminderText}`)
  })

  it("drops a held reminder when another turn starts, when Claude Code is busy at the time of the check-in, and when Claude reports, and sends no check-in", async () => {
    const chat = new FakeChat()
    const {hub, session, lines, setStatus, send, goal} = await goalSession(chat, "shell")
    let now = Date.now()
    jest.spyOn(Date, "now").mockImplementation(() => now)
    await send(message(40, "/goal Fix the build"))
    const reminder = (): string | undefined => {
      const current = goal()
      return current?.state === "active" ? current.reminder?.state : current?.state
    }
    const drops = [
      async () => {
        now += 1
        await session.turn({id: id1, prompt: "<task-notification>\n<summary>Build done</summary>\n</task-notification>", typed: false, at: now})
        await hub.showSessions()
      },
      async () => setStatus("busy"),
      async () => {
        await session.call("goal", {status: "blocked"}, signal().call)
        await hub.showSessions()
      },
    ]
    for (const drop of drops) {
      setStatus("shell")
      now += 1
      await session.turn({id: id1, answer: "The build runs in the background.", toolUses: 1, at: now})
      await hub.showSessions()
      expect(reminder()).toBe("held")
      await drop()
      now += 30 * 60_000
      await hub.showSessions()
      expect(reminder()).toBeUndefined()
    }
    expect(lines).toHaveLength(1)
  })

  it("holds the reminder while a monitor of a WebSocket that Claude started runs and Claude Code is idle, showing working in the background, and sends it after the answer of a turn whose end lists the monitor no more, counting no monitor that Claude did not start", async () => {
    const chat = new FakeChat()
    const {hub, session, lines, send, remind, goal} = await goalSession(chat)
    await send(message(40, "/goal Fix the build"))
    await session.turn({id: id1, monitor: {start: "s1"}})
    await session.turn({id: id1, answer: "Watching the build events.", toolUses: 1, monitor: {running: ["s1", "s2"]}})
    await hub.showSessions()
    expect(session.stateLine()).toBe("⚙️ 1 · auth: working in the background")
    expect(goal()).toMatchObject({state: "active", reminder: {state: "held"}})
    expect(lines).toHaveLength(1)
    await session.turn({id: id1, answer: "The build passed.", toolUses: 1, monitor: {running: ["s2"]}})
    await remind()
    expect(lines.at(-1)!.prompt?.text).toBe(`> /goal Fix the build\n${reminderText}`)
    expect(session.stateLine()).toBe("🟢 1 · auth: working")
  })

  it("keeps a monitor whose start came after the start of the Stop hook of an earlier turn, when that hook's list arrives later", async () => {
    const chat = new FakeChat()
    const {hub, session} = await goalSession(chat)
    await session.turn({id: id1, at: 2, monitor: {start: "s2"}})
    await session.turn({id: id1, at: 1, monitor: {running: []}})
    await hub.showSessions()
    expect(session.stateLine()).toBe("⚙️ 1 · auth: working in the background")
  })

  it("counts no monitor whose start arrives after the list of a later Stop hook without it", async () => {
    const chat = new FakeChat()
    const {hub, session} = await goalSession(chat)
    await session.turn({id: id1, at: 2, monitor: {running: []}})
    await session.turn({id: id1, at: 1, monitor: {start: "s1"}})
    await hub.showSessions()
    expect(session.stateLine()).toBe("🔴 1 · auth: idle")
  })

  it("sends a check-in after 30 minutes while only a monitor of a WebSocket that Claude started holds the reminder", async () => {
    const chat = new FakeChat()
    const {hub, session, lines, send, remind} = await goalSession(chat)
    let now = Date.now()
    jest.spyOn(Date, "now").mockImplementation(() => now)
    await send(message(40, "/goal Fix the build"))
    await session.turn({id: id1, monitor: {start: "s1"}})
    await session.turn({id: id1, answer: "Watching the build events.", toolUses: 1, monitor: {running: ["s1"]}})
    await hub.showSessions()
    now += 30 * 60_000
    await remind()
    expect(lines.at(-1)!.prompt?.text).toBe(`> /goal Fix the build\n${checkInText}`)
  })

  it("sends the reminder after the answer of a turn whose Stop hook lists the monitor no more, also from a read of Claude Code's record made before that answer", async () => {
    const chat = new FakeChat()
    const {hub, session, send, goal} = await goalSession(chat)
    await send(message(40, "/goal Fix the build"))
    await session.turn({id: id1, monitor: {start: "s1"}})
    await hub.showSessions()
    await session.turn({id: id1, answer: "The build passed.", toolUses: 1, monitor: {running: []}})
    session["followReminder"]()
    expect(goal()).toMatchObject({state: "active", reminder: {state: "sending"}})
  })

  it("keeps the monitors when the Claude Code process attaches again, and clears them at dropMonitors, which the service calls for another process", async () => {
    const chat = new FakeChat()
    const {hub, session, lines} = await goalSession(chat)
    await session.turn({id: id1, monitor: {start: "s1"}})
    session.onLine = undefined
    session.onLine = line => lines.push(line)
    await hub.showSessions()
    const reattached = session.stateLine()
    session.dropMonitors()
    expect([reattached, session.stateLine()]).toEqual(["⚙️ 1 · auth: working in the background", "🔴 1 · auth: idle"])
  })

  it("adds The goal: and the goal's text to the first reminder after a summary of the context and after a new context, and keeps the goal across a restart of the service without a reminder or a post", async () => {
    const chat = new FakeChat()
    const {session, lines, send, remind} = await goalSession(chat)
    await send(message(40, "/goal Fix the build"))
    const reminded: string[] = []
    for (const resend of [() => session.turn({id: id1, compacted: true}), async () => undefined, async () => session.resendGoal()]) {
      await resend()
      await session.turn({id: id1, answer: "Next step.", toolUses: 1})
      await remind()
      reminded.push(lines.at(-1)!.prompt!.text)
    }
    expect(reminded).toEqual([`> /goal Fix the build\n${reminderText}\nThe goal:\nFix the build`, `> /goal Fix the build\n${reminderText}`, `> /goal Fix the build\n${reminderText}\nThe goal:\nFix the build`])
    await session.turn({id: id1, answer: "Next step.", toolUses: 1})
    await session.control["writes"]
    const sent = chat.sent.length
    const restarted = await hubWith(chat)
    const again = await openSession(restarted, id1, {...stored(1, "auth"), group: 20})
    const relines: AttachLine[] = []
    again.onLine = line => relines.push(line)
    again.record = session.record
    await restarted.showSessions()
    expect(again["data"].goal).toMatchObject({text: "Fix the build", item: 40, state: "active", turns: 4})
    expect(again["data"].goal).not.toHaveProperty("reminder")
    expect(relines).toEqual([])
    expect(chat.sent.slice(sent).filter(({chat: [, id]}) => id === 20)).toEqual([])
  })

  it("drops a due or held reminder when Claude Code detaches or attaches, so that no turn starts in a new Claude Code process", async () => {
    const chat = new FakeChat()
    const {hub, session, lines, setStatus, send} = await goalSession(chat)
    let now = Date.now()
    jest.spyOn(Date, "now").mockImplementation(() => now)
    await send(message(40, "/goal Fix the build"))
    await session.turn({id: id1, answer: "Step 1 done.", toolUses: 1})
    session.onLine = undefined
    session.onLine = line => lines.push(line)
    await hub.showSessions()
    setStatus("shell")
    await session.turn({id: id1, answer: "Step 2 started.", toolUses: 1})
    await hub.showSessions()
    session.onLine = line => lines.push(line)
    now += 30 * 60_000
    await hub.showSessions()
    expect(lines).toHaveLength(1)
    expect(posts(chat).filter(({text}) => text === "!- ↻ goal reminder!")).toEqual([])
  })

  it("replies to /goal alone with the goal's state, quoting the goal's message, and with No goal set, quoting /goal, without a goal", async () => {
    const chat = new FakeChat()
    const {session, send} = await goalSession(chat)
    const start = Date.now()
    let now = start
    jest.spyOn(Date, "now").mockImplementation(() => now)
    await send(message(40, "/goal Fix the build"))
    for (let i = 0; i < 9; i++) await session.turn({id: id1, answer: "Next step.", toolUses: 1})
    now = start + (2 * 60 + 4) * 60_000
    await send(message(41, "/goal"))
    expect(posts(chat).at(-1)).toEqual({text: "!- goal active · 2 h 4 min · 9 turns!", quotedItemId: 40, priority: undefined})
    await send(message(42, "/goal clear"), message(43, "/goal"))
    expect(posts(chat).at(-1)).toEqual({text: "!- No goal set!", quotedItemId: 43, priority: undefined})
  })

  it("clears the goal at /goal clear and at stop, off, reset, none and cancel with ✅, also while Claude Code is not running, and replies No goal set without a goal", async () => {
    const chat = new FakeChat()
    const {session, lines, send, goal} = await goalSession(chat)
    const writer = session.onLine
    for (const [i, word] of ["clear", "Stop", "off", "reset", "none", "cancel"].entries()) {
      session.onLine = writer
      await send(message(40 + 2 * i, "/goal Fix the build"))
      session.onLine = undefined
      await send(message(41 + 2 * i, `/goal ${word}`))
      expect(goal()).toBeUndefined()
    }
    expect(chat.reactions.map(({itemId}) => itemId)).toEqual([40, 41, 42, 43, 44, 45, 46, 47, 48, 49, 50, 51])
    expect(lines).toHaveLength(6)
    await send(message(52, "/goal clear"))
    expect(posts(chat).at(-1)).toEqual({text: "!- No goal set!", quotedItemId: 52, priority: undefined})
  })

  it("confirms /goal TEXT and /goal clear with the small replies ✅ Goal set and ✅ Goal cleared while the group's reactions are off", async () => {
    const chat = new FakeChat()
    const {send} = await goalSession(chat)
    chat.reactionsOff = true
    await send(message(40, "/goal Fix the build"), message(41, "/goal clear"))
    expect(posts(chat)).toEqual([
      {text: "!- ✅ Goal set!", quotedItemId: 40, priority: undefined},
      {text: "!- ✅ Goal cleared!", quotedItemId: 41, priority: undefined},
    ])
    expect(chat.reactions).toEqual([])
  })

  it("refuses /goal TEXT over 4000 characters, every /goal while Claude Code's own goal is set, and /goal TEXT while Claude Code is not running, and keeps the goal", async () => {
    const chat = new FakeChat()
    const {hub, session, send, goal} = await goalSession(chat)
    await send(message(40, "/goal Fix the build"), message(41, `/goal ${"a".repeat(4001)}`))
    session.transcript = join(root, "t.jsonl")
    writeFileSync(session.transcript, `${JSON.stringify({type: "attachment", attachment: {type: "goal_status", met: false}})}\n`)
    await hub.showSessions()
    await send(message(42, "/goal Run the tests"), message(43, "/goal"), message(44, "/goal clear"))
    session.transcript = join(root, "t2.jsonl")
    await hub.showSessions()
    session.onLine = undefined
    await send(message(45, "/goal Run the tests"))
    expect(posts(chat)).toEqual([
      {text: "A goal is limited to 4000 characters (got 4001).", quotedItemId: 41, priority: undefined},
      ...[42, 43, 44].map(quotedItemId => ({text: ownGoal, quotedItemId, priority: undefined})),
      {text: "Session 1 is not running.", quotedItemId: 45, priority: 1},
    ])
    expect(goal()).toMatchObject({text: "Fix the build", item: 40, state: "active"})
  })

  it("replaces the goal at a new /goal TEXT in every state and at an edit of the goal's message into another /goal TEXT, which Claude gets as an edit; an edit to the same text, an edit of another message into /goal TEXT and an edit by an author who is no longer an admin or owner, refused, change nothing, and an edit into another text or into /goal clear, or the deletion of the goal's message, clears the goal", async () => {
    const chat = new FakeChat()
    const {session, lines, send, goal} = await goalSession(chat)
    await send(message(40, "/goal Fix the build"))
    await session.call("goal", {status: "blocked"}, signal().call)
    await session.turn({id: id1, answer: "Blocked."})
    await send(message(41, "/goal Fix the tests"))
    expect(goal()).toMatchObject({text: "Fix the tests", item: 41, state: "active"})
    await session.call("goal", {status: "completed"}, signal().call)
    await session.turn({id: id1, answer: "Done."})
    expect(goal()?.state).toBe("completed")
    await send(message(42, "/goal Run the tests"))
    expect(goal()).toMatchObject({text: "Run the tests", item: 42, state: "active", turns: 0})
    const sent = posts(chat).length
    await send(edited(42, "/goal Run all tests"), edited(42, "/goal Run all tests"), edited(41, "/goal Lint"))
    expect(goal()).toMatchObject({text: "Run all tests", item: 42, state: "active"})
    expect(lines.at(-1)).toEqual({prompt: {text: "/goal Run all tests", from: "Alice", item: 42, edited: true}})
    expect(posts(chat).slice(sent)).toEqual([{text: "!- ✅ Goal set!", quotedItemId: 42, priority: undefined}])
    await send(edited(42, "/goal Lint", {...invitedAlice, memberRole: T.GroupMemberRole.Member}))
    expect(goal()).toMatchObject({text: "Run all tests", item: 42, state: "active"})
    expect(posts(chat).at(-1)).toEqual({text: commandsApproversOnly, quotedItemId: 42, priority: undefined})
    await send(edited(42, "Never mind"))
    expect(goal()).toBeUndefined()
    expect(lines.at(-1)).toEqual({prompt: {text: "Never mind", from: "Alice", item: 42, edited: true}})
    expect(posts(chat).at(-1)).toEqual({text: "!- ✅ Goal cleared!", quotedItemId: 42, priority: undefined})
    await send(message(43, "/goal Ship it"), edited(43, "/goal clear"))
    expect(goal()).toBeUndefined()
    expect(posts(chat).at(-1)).toEqual({text: "!- ✅ Goal cleared!", quotedItemId: 43, priority: undefined})
    await send(message(44, "/goal Ship it"), deleted(44))
    expect(goal()).toBeUndefined()
    expect(posts(chat).at(-1)).toEqual({text: "!- ✅ Goal cleared!", quotedItemId: undefined, priority: undefined})
    expect(lines).toHaveLength(8)
    expect(lines.at(-1)).toEqual({withdrawn: {item: 44, from: "Alice"}})
  })

  it("ends the goal at completed and at failed: no reminder after later answers, and the goal tool refused with No goal is set.", async () => {
    const chat = new FakeChat()
    const {hub, session, lines, send} = await goalSession(chat)
    for (const [n, status] of [[40, "completed"], [41, "failed"]] as const) {
      await send(message(n, "/goal Fix the build"))
      await session.call("goal", {status, reason: "the build passes"}, signal().call)
      await session.turn({id: id1, answer: "Done.", toolUses: 1})
      await session.turn({id: id1, answer: "What changed: one file.", toolUses: 0})
      await hub.showSessions()
      expect(posts(chat).filter(({text}) => text.startsWith("!- goal")).at(-1)).toEqual({text: `!- goal ${status}: the build passes!`, quotedItemId: n, priority: 1})
      const refused = await session.call("goal", {status: "completed"}, signal().call)
      expect([textOf(refused), refused?.isError]).toEqual(["No goal is set.", true])
    }
    expect(lines).toHaveLength(2)
  })

  it("sends no reminder after a failed turn, after a failed post of its line, and after a turn without an answer, and then shows Claude Code's own state", async () => {
    const chat = new FakeChat()
    const {hub, session, lines, send} = await goalSession(chat)
    await send(message(40, "/goal Fix the build"))
    await session.turn({id: id1, answer: "Step 1 done.", toolUses: 1})
    await session.turn({id: id1, failure: {error: "rate_limit", text: "You've hit your limit", autoContinue: false, menu: false}})
    await hub.showSessions()
    expect(session.stateLine()).toBe("🔴 1 · auth: idle")
    await session.turn({id: id1, prompt: "Go on", typed: false})
    await hub.showSessions()
    const send20 = chat.apiSendMessages.bind(chat)
    chat.apiSendMessages = async (target, messages, live) => (messages[0].msgContent.text.includes("goal reminder") ? Promise.reject(new Error("network")) : send20(target, messages, live))
    await session.turn({id: id1, answer: "Step 2 done.", toolUses: 1})
    await hub.showSessions()
    await until(() => session["data"].goal?.state === "active" && session["data"].goal.reminder === undefined)
    await hub.showSessions()
    expect(session.stateLine()).toBe("🔴 1 · auth: idle")
    expect(lines).toHaveLength(1)
  })

  it("keeps the reminder of an answer while Claude Code waits for a person in its terminal, and sends none once Claude reported in the turn under way", async () => {
    const chat = new FakeChat()
    const {hub, session, lines, setStatus, send, goal} = await goalSession(chat, "waiting")
    await send(message(40, "/goal Fix the build"))
    await session.turn({id: id1, answer: "Step 1 done.", toolUses: 1})
    await hub.showSessions()
    expect(lines).toHaveLength(1)
    await session.call("goal", {status: "completed"}, signal().call)
    setStatus("idle")
    await hub.showSessions()
    await session.turn({id: id1, answer: "All done.", toolUses: 1})
    expect(goal()?.state).toBe("completed")
    expect(posts(chat).filter(({text}) => text.includes("goal"))).toEqual([{text: "!- goal completed!", quotedItemId: 40, priority: 1}])
    expect(lines).toHaveLength(1)
  })

  it("sends no reminder for an answer after which another turn started, also when that turn ends with Esc, and counts the answers to the reminders after it towards the pause", async () => {
    const chat = new FakeChat()
    const {hub, session, lines, send, remind, goal} = await goalSession(chat)
    await send(message(40, "/goal Fix the build"))
    const at = Date.now()
    await session.turn({id: id1, answer: "Started the build.", toolUses: 1, at})
    await session.turn({id: id1, prompt: "<task-notification>\n<summary>Build done</summary>\n</task-notification>", typed: false, at: at + 1})
    await hub.showSessions()
    expect(lines).toHaveLength(1)
    await session.turn({id: id1, answer: "The build passed.", toolUses: 0, at: at + 2})
    const counts: unknown[] = []
    for (const start of [at + 3, at + 5, at + 7]) {
      await remind()
      const {item, text} = lines.at(-1)!.prompt!
      await session.turn({id: id1, prompt: `<channel source="plugin:simplex:simplex" from="Claude" item="${item}">\n${text}\n</channel>`, typed: false, at: start})
      await hub.showSessions()
      await session.turn({id: id1, answer: "Waiting.", toolUses: 0, at: start + 1})
      const current = goal()!
      counts.push(current.state === "active" ? current.answersWithoutTools : current.state)
    }
    expect(counts).toEqual([1, 2, "paused"])
  })

  it("sends no reminder for an answer after which the hub passed a person's message to Claude, also when its turn ends with Esc before the request of its prompt hook", async () => {
    const chat = new FakeChat()
    const {hub, lines, send, session} = await goalSession(chat)
    let now = Date.now()
    jest.spyOn(Date, "now").mockImplementation(() => now)
    await send(message(40, "/goal Fix the build"))
    now += 1
    await session.turn({id: id1, answer: "Step 1 done.", toolUses: 1})
    now += 1
    await send(message(41, "Stop and wait"))
    await hub.showSessions()
    expect(lines.map(({prompt}) => prompt?.item)).toEqual([40, 41])
  })

  it("sends no reminder for an answer after which Claude Code took a prompt typed in its terminal during the answered turn, also when that turn ends with Esc, before or after the answer's request", async () => {
    const chat = new FakeChat()
    const {hub, session, lines, setStatus, send} = await goalSession(chat, "busy")
    await send(message(40, "/goal Fix the build"))
    const at = Date.now()
    await session.turn({id: id1, prompt: "Also lint it.", typed: true, midTurn: true, at: at - 5_000, takenAt: at + 100})
    await session.turn({id: id1, answer: "Step 1 done.", toolUses: 1, at})
    setStatus("idle")
    await hub.showSessions()
    setStatus("busy")
    await session.turn({id: id1, prompt: "Go on.", typed: true, at: at + 1_000})
    await session.turn({id: id1, answer: "Step 2 done.", toolUses: 1, at: at + 2_000})
    await session.turn({id: id1, prompt: "Then format it.", typed: true, midTurn: true, at: at + 1_500, takenAt: at + 2_100})
    setStatus("idle")
    await hub.showSessions()
    expect(lines).toHaveLength(1)
  })

  it("sends no reminder of an earlier answer while a later answer is posted, and one reminder after the later answer", async () => {
    const chat = new FakeChat()
    const {hub, session, lines, setStatus, send, remind} = await goalSession(chat, "busy")
    await send(message(40, "/goal Fix the build"))
    const at = Date.now()
    await session.turn({id: id1, answer: "Step 1 done.", toolUses: 1, at})
    let post = (): void => undefined
    const posting = new Promise<void>(resolve => (post = resolve))
    const sendMessages = chat.apiSendMessages.bind(chat)
    chat.apiSendMessages = async (target, messages, live) => {
      if (messages[0].msgContent.text.startsWith("Step 2 done.")) await posting
      return sendMessages(target, messages, live)
    }
    const answered = session.turn({id: id1, answer: "Step 2 done.", toolUses: 1, at: at + 1})
    setStatus("idle")
    await hub.showSessions()
    post()
    await answered
    await remind()
    expect(lines).toHaveLength(2)
    expect(posts(chat).filter(({text}) => text === "!- ↻ goal reminder!")).toHaveLength(1)
  })

  it("sends no reminder while Claude Code's own goal is set, showing Claude Code's own state, and the reminder of the last answer once that goal is met", async () => {
    const chat = new FakeChat()
    const {hub, session, lines, send, remind} = await goalSession(chat)
    await send(message(40, "/goal Fix the build"))
    session.transcript = join(root, "t.jsonl")
    const goalStatus = (met: boolean) => appendFileSync(session.transcript!, `${JSON.stringify({type: "attachment", attachment: {type: "goal_status", met}})}\n`)
    goalStatus(false)
    await hub.showSessions()
    await session.turn({id: id1, answer: "Step 1 done.", toolUses: 1})
    await hub.showSessions()
    expect(lines).toHaveLength(1)
    expect(session.stateLine()).toBe("🔴 1 · auth: idle")
    goalStatus(true)
    await remind()
    expect(lines[1].prompt?.text).toBe(`> /goal Fix the build\n${reminderText}`)
  })

  it("applies no report made in a turn that started before the goal was replaced", async () => {
    const chat = new FakeChat()
    const {session, send, goal} = await goalSession(chat)
    await send(message(40, "/goal Fix the build"))
    await session.turn({id: id1, prompt: "Fix it", typed: false, at: Date.now() - 1_000})
    await send(message(41, "/goal Fix the tests"))
    expect(textOf(await session.call("goal", {status: "completed"}, signal().call))).toBe("{}")
    await session.turn({id: id1, answer: "The build is fixed.", toolUses: 1})
    expect(goal()).toMatchObject({item: 41, state: "active"})
    expect(posts(chat).filter(({text}) => text.startsWith("!- goal"))).toEqual([])
    await session.turn({id: id1, prompt: "Fix the tests", typed: false})
    await session.call("goal", {status: "completed"}, signal().call)
    await session.turn({id: id1, answer: "The tests are fixed.", toolUses: 1})
    expect(goal()?.state).toBe("completed")
  })

  it("shows the goal on the board and in the short description: 🟠 while blocked or paused and attached, the goal in the details otherwise, and Claude Code's goal while it is set", async () => {
    const chat = new FakeChat()
    const {hub, session, send} = await goalSession(chat)
    const board = (): string[] => session.boardSession([session]).text.split("\n")
    const described = (): string | undefined => chat.profiles.filter(({groupId}) => groupId === 20).at(-1)?.groupProfile.shortDescr
    await send(message(40, "/goal Fix the build"))
    await hub.showSessions()
    await until(() => described() === "goal set")
    expect(board()).toEqual(["🔴 1 · auth: idle", "!- goal active!"])
    await session.call("goal", {status: "blocked"}, signal().call)
    await session.turn({id: id1, answer: "Blocked."})
    await hub.showSessions()
    expect([board(), described()]).toEqual([["🟠 1 · auth: goal blocked"], "goal set"])
    session.permission({id: id1, requestId: "abcde", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
    expect(board()).toEqual(["🟠 1 · auth: goal blocked, 1 approval"])
    session.endPermissions()
    session.onLine = undefined
    expect(board()).toEqual(["⚪ 1 · auth: stopped", "!- goal blocked!"])
    session.onLine = () => undefined
    await send(message(41, "Go on"))
    await session.call("goal", {status: "completed"}, signal().call)
    await session.turn({id: id1, answer: "Done."})
    await hub.showSessions()
    await until(() => described() === "goal completed")
    expect(board()).toEqual(["🔴 1 · auth: idle", "!- goal completed!"])
    session.transcript = join(root, "t.jsonl")
    writeFileSync(session.transcript, `${JSON.stringify({type: "attachment", attachment: {type: "goal_status", met: false}})}\n`)
    await hub.showSessions()
    expect([board(), described()]).toEqual([["🔴 1 · auth: idle", "!- goal set!"], "goal set"])
  })
})

describe("Main group", () => {
  it("makes the first person who joins its owner, and invites the owner to the open sessions", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat, [self])
    expect(hub.owner()).toEqual({owners: [], link: "https://simplex.chat/g#link"})
    const open = await openSession(hub, id1, stored(1, "open"))
    await openSession(hub, id2, stored(2, "closed"))
    open.open = true
    const carol = member(5, "Carol", T.GroupMemberRole.Member)
    chat.members.set(10, [self, carol])
    await hub.main.onEvent({type: "joinedGroupMember", groupInfo: group(10, "SimpleX MCP", self), member: carol} as unknown as ChatEvent)
    expect(chat.roles).toEqual([{groupId: 10, members: [5], role: T.GroupMemberRole.Owner}])
    expect(chat.invitations).toEqual([{groupId: 20, viaGroupId: 10, groupMemberId: 5, memberRole: T.GroupMemberRole.Owner}])
    expect(sentTo(chat, 10)).toEqual(["I'm Claude. Each Claude Code session has its own group, and you get its invitation here. /sessions lists the sessions; /join N joins the group of session N.", `Carol joined. ${joinRights}`])
    expect(hub.owner()).toEqual({owners: ["Carol"]})
  })

  it("sets its short description and welcome message at its creation only, keeps an owner's edits of them at a load and a rename, and posts at each join what members can do", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const texts = {shortDescr: "Everyone in this group can join the groups of your Claude Code sessions, prompt Claude and approve what it does.", description: "Everyone in this group can join the groups of your Claude Code sessions, prompt Claude and approve what it does. Invite only people you trust with that."}
    await createMainGroup(chat.api(), 1, "SimpleX MCP")
    expect(chat.newGroups.at(-1)!.groupProfile).toMatchObject(texts)
    expect(chat.newGroups.at(-1)!.groupProfile.chatLayout).toBeUndefined()
    const {groupInfo} = chat.chats.get("#10")!.chatInfo as T.ChatInfo.Group
    const edited = {shortDescr: "Sessions of the team", description: "Ask Alice before you approve."}
    groupInfo.groupProfile = {...groupInfo.groupProfile, ...edited}
    expect(chat.profiles).toHaveLength(1)
    await hub.main.load()
    expect(chat.profiles).toHaveLength(1)
    await hub.main.rename("Team")
    expect(chat.profiles.at(-1)).toEqual({groupId: 10, groupProfile: expect.objectContaining({displayName: "Team", ...edited})})
    const dave = member(8, "Dave", T.GroupMemberRole.Member)
    chat.members.set(10, [self, alice, bob, dave])
    await hub.main.onEvent({type: "connectedToGroupMember", groupInfo: group(10, "SimpleX MCP", self), member: {...dave, memberStatus: T.GroupMemberStatus.Intro_inv}} as unknown as ChatEvent)
    await hub.main.onEvent({type: "joinedGroupMember", groupInfo: group(10, "SimpleX MCP", self), member: bob} as unknown as ChatEvent)
    expect(sentTo(chat, 10)).toEqual([`Dave joined. ${joinRights}`, `Bob joined. ${joinRights}`])
  })

  it("keeps the profile its owners changed, its preference for files and media included, at a rename, from the group's current profile", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const {groupInfo} = chat.chats.get("#10")!.chatInfo as T.ChatInfo.Group
    const files = {enable: T.GroupFeatureEnabled.Off}
    groupInfo.groupProfile = {...groupInfo.groupProfile, image: "data:image/png;base64,AA", groupPreferences: {...groupInfo.groupProfile.groupPreferences, files}}
    await hub.configure({mainGroup: "Team", approve: "requests", expireHours: 23})
    expect(chat.profiles.at(-1)).toEqual({groupId: 10, groupProfile: expect.objectContaining({displayName: "Team", image: "data:image/png;base64,AA", groupPreferences: expect.objectContaining({files})})})
  })

  it("keeps its link across a restart while it has no owner", async () => {
    const chat = new FakeChat()
    await hubWith(chat, [self])
    const restarted = await hubWith(chat, [self])
    expect(chat.links).toEqual([{groupId: 10, role: T.GroupMemberRole.Member}])
    expect(restarted.owner()).toEqual({owners: [], link: "https://simplex.chat/g#link"})
  })

  it("lets the events of the sessions pass while it invites a new owner to them", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat, [self])
    const session = await openSession(hub, id1, stored(1, "auth"))
    session.open = true
    chat.apiAddMemberViaGroup = () => new Promise(() => undefined)
    const carol = member(5, "Carol", T.GroupMemberRole.Member)
    chat.members.set(10, [self, carol])
    const handled = hub["onEvent"]({type: "joinedGroupMember", groupInfo: group(10, "SimpleX MCP", self), member: carol} as unknown as ChatEvent).then(() => "handled")
    expect(await Promise.race([handled, new Promise(resolve => setTimeout(() => resolve("blocked"), 100))])).toBe("handled")
    await until(() => chat.roles.length === 1)
  })

  it("lists the sessions and invites a member to the group of a session as admin by /join", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const one = await openSession(hub, id1, stored(1, "one"))
    await openSession(hub, id2, stored(2, "two"))
    one.open = true
    one.onLine = () => undefined
    hub.main.onMessage(mainMessage("/sessions", bob))
    hub.main.onMessage(mainMessage("/join 2", bob))
    hub.main.onMessage(mainMessage("/join 5", bob))
    hub.main.onMessage(mainMessage("/help", bob))
    await until(() => chat.replies.length === 4)
    expect(chat.replies).toEqual([
      "▶️ 1 · one: running\n⚪ Not running: 2 · two",
      `Sent you an invitation to "2 · two".`,
      "No session 5. /sessions lists the sessions.",
      "Unknown command.",
    ])
    expect(chat.invitations.at(-1)).toEqual({groupId: 21, viaGroupId: 10, groupMemberId: 7, memberRole: T.GroupMemberRole.Admin})
    hub.main.onMessage(mainMessage("/join 2", alice))
    await until(() => chat.replies.length === 5)
    expect(chat.invitations.at(-1)).toEqual({groupId: 21, viaGroupId: 10, groupMemberId: 3, memberRole: T.GroupMemberRole.Owner})
  })

  it("posts a silent message of each running session and then the summary, once an owner joined, and edits them as Claude Code's records and the cards change: working, waiting for you, waiting for you in Claude Code, idle, working in the background, and stopped after an exit", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat, [self])
    const one = await openSession(hub, id1, stored(1, "one"))
    await openSession(hub, id2, stored(2, "two"))
    one.record = join(root, "claude-1.json")
    writeFileSync(one.record, JSON.stringify({pid: 100, status: "busy"}))
    one.onLine = () => undefined
    await hub.showSessions()
    expect(sentTo(chat, 10)).toEqual([])
    const carol = member(5, "Carol", T.GroupMemberRole.Member)
    chat.members.set(10, [self, carol])
    await hub.main.onEvent({type: "joinedGroupMember", groupInfo: group(10, "SimpleX MCP", self), member: carol} as unknown as ChatEvent)
    await hub.showSessions()
    expect(sentTo(chat, 10).slice(-2)).toEqual(["🟢 1 · one: working", "1 session 🟢"])
    expect(chat.sent.at(-1)!.messages[0]).toMatchObject({priority: -1})
    const [message, summary] = [chat.nextItemId - 2, chat.nextItemId - 1]
    expect(chat.customData.at(-1)).toEqual({chat: "#10", customData: {simplexMcpMain: true, simplexMcpBoard: {summary: {item: summary, at: expect.any(Number)}, sessions: [{session: 1, item: message, at: expect.any(Number)}]}}})
    await withOwner(chat, one)
    const shows = async (status: string): Promise<string[]> => {
      writeFileSync(one.record!, JSON.stringify({pid: 100, status}))
      const edits = chat.updates.length
      await hub.showSessions()
      return chat.updates.slice(edits).filter(({chatId}) => chatId === 10).map(({itemId, text}) => `${itemId === message ? "message" : itemId === summary ? "summary" : itemId}: ${text}`)
    }
    expect(await shows("busy")).toEqual([])
    expect(await shows("waiting")).toEqual(["message: ⛔️ 1 · one: waiting for you in Claude Code", "summary: 1 session ⛔️"])
    one.permission({id: id1, requestId: "abcde", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
    expect(await shows("waiting")).toEqual(["message: 🟠 1 · one: waiting for you, 1 approval", "summary: 1 session 🟠"])
    expect(await shows("busy")).toEqual([])
    one.endPermissions()
    expect(await shows("busy")).toEqual(["message: 🟢 1 · one: working", "summary: 1 session 🟢"])
    expect(await shows("idle")).toEqual(["message: 🔴 1 · one: idle", "summary: 1 session 🔴"])
    expect(await shows("shell")).toEqual(["message: ⚙️ 1 · one: working in the background", "summary: 1 session ⚙️"])
    one.onLine = undefined
    expect(await shows("idle")).toEqual(["message: ⚪ 1 · one: stopped", "summary: 1 session ⚪"])
    expect(sentTo(chat, 10).filter(text => text.includes("1 · one"))).toHaveLength(1)
  })

  it("shows agents working in a session's message and the summary while Claude Code's record is busy since before Claude's latest answer and no turn started after it, and working at a turn start, a later busy state or a record without its time", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat, [self, alice])
    const one = await openSession(hub, id1, stored(1, "one"))
    one.record = join(root, "claude-1.json")
    one.onLine = () => undefined
    const now = Date.now()
    const show = async (status: string, statusUpdatedAt?: number): Promise<void> => {
      writeFileSync(one.record!, JSON.stringify({status, statusUpdatedAt}))
      await hub.showSessions()
    }
    await show("busy", now - 6_000)
    await one.turn({id: id1, at: now - 5_000, answer: "Two agents review the diff."})
    await show("busy", now - 6_000)
    await one.turn({id: id1, at: now - 4_000, prompt: "Merge their reviews.", typed: false})
    await show("busy", now - 6_000)
    await one.turn({id: id1, at: now - 3_000, answer: "Merged."})
    await show("busy", now - 6_000)
    await show("busy")
    await show("idle", now - 2_000)
    await show("busy", now - 1_000)
    expect([...sentTo(chat, 10), ...chat.updates.filter(({chatId}) => chatId === 10).map(({text}) => text)]).toEqual([
      "🟢 1 · one: working",
      "1 session 🟢",
      "🤖 1 · one: agents working",
      "1 session 🤖",
      "🟢 1 · one: working",
      "1 session 🟢",
      "🤖 1 · one: agents working",
      "1 session 🤖",
      "🟢 1 · one: working",
      "1 session 🟢",
      "🔴 1 · one: idle",
      "1 session 🔴",
      "🟢 1 · one: working",
      "1 session 🟢",
    ])
  })

  it("shows working after Claude's answer at a step of Claude, a prompt added to a turn and a prompt taken as a turn, keeps agents working across a dialog, and shows working for a record whose time is not a number", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat, [self, alice])
    const one = await openSession(hub, id1, stored(1, "one"))
    one.record = join(root, "claude-1.json")
    one.onLine = () => undefined
    const now = Date.now()
    const states: (string | undefined)[] = []
    const show = async (status: string, statusUpdatedAt: unknown = now - 60_000): Promise<void> => {
      writeFileSync(one.record!, JSON.stringify({status, statusUpdatedAt}))
      await hub.showSessions()
      states.push(one.stateLine())
    }
    const added = "Also check the docs."
    await one.turn({id: id1, at: now - 50_000, answer: "Two teammates review the diff."})
    await show("busy")
    await one.turn({id: id1, at: now - 45_000, step: {id: "t1", text: "💻 Merge the reviews"}})
    await show("busy")
    await one.turn({id: id1, at: now - 40_000, answer: "Merged."})
    await show("busy")
    one.onMessage(event(groupChat(group(20, "1 · one", self)), item(5, added, {type: "groupRcv", groupMember: invitedAlice})))
    await one["delivery"]
    await one.turn({id: id1, at: now - 35_000, prompt: added, typed: false, midTurn: true})
    await show("busy")
    await one.turn({id: id1, at: now - 30_000, answer: "Checked."})
    await show("busy")
    await one.turn({id: id1, at: now - 31_000, prompt: "Run the tests.", typed: false, midTurn: true, takenAt: now - 25_000})
    await show("busy")
    await one.turn({id: id1, at: now - 20_000, answer: "Tests pass."})
    await show("busy")
    await show("waiting", now - 15_000)
    await show("busy", now - 10_000)
    await show("busy", String(now - 60_000))
    expect(states).toEqual([
      "🤖 1 · one: agents working",
      "🟢 1 · one: working",
      "🤖 1 · one: agents working",
      "🟢 1 · one: working",
      "🤖 1 · one: agents working",
      "🟢 1 · one: working",
      "🤖 1 · one: agents working",
      "⛔️ 1 · one: waiting for you in Claude Code",
      "🤖 1 · one: agents working",
      "🟢 1 · one: working",
    ])
  })

  it("edits a session's message silently at a change between working and agents working, either way, and normally at another change of its state", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat, [self, alice])
    const one = await openSession(hub, id1, stored(1, "one"))
    one.record = join(root, "claude-1.json")
    one.onLine = () => undefined
    const now = Date.now()
    const message = chat.nextItemId
    const show = async (status: string): Promise<void> => {
      writeFileSync(one.record!, JSON.stringify({status, statusUpdatedAt: now - 6_000}))
      await hub.showSessions()
    }
    await show("busy")
    await one.turn({id: id1, at: now - 5_000, answer: "Two agents review the diff."})
    await show("busy")
    await one.turn({id: id1, at: now - 4_000, prompt: "Merge their reviews.", typed: false})
    await show("busy")
    await show("idle")
    expect(chat.updatePriorities.filter(({itemId}) => itemId === message)).toEqual([
      {itemId: message, priority: -1},
      {itemId: message, priority: -1},
      {itemId: message, priority: 0, asNew: true},
    ])
  })

  it("edits a session's message at the end of the board as new at a change into ⛔️, 🟠, ⏱️, 🔴 or ⚪, and in place at a change into 🟢, ⚙️, ▶️ or 🤖", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat, [self, alice])
    const one = await openSession(hub, id1, stored(1, "one"))
    await withOwner(chat, one)
    one.record = join(root, "claude-1.json")
    one.onLine = () => undefined
    const now = Date.now()
    const show = async (status: string, statusUpdatedAt?: number): Promise<string> => {
      writeFileSync(one.record!, JSON.stringify({status, statusUpdatedAt}))
      await hub.showSessions()
      return [...one.stateLine()!][0]
    }
    const message = chat.nextItemId
    const states = [await show("busy"), await show("waiting")]
    one.permission({id: id1, requestId: "abcde", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
    states.push(await show("waiting"))
    one.endPermissions()
    states.push(await show("idle"), await show("busy"), await show("shell"), await show("compacting"))
    await one.turn({id: id1, at: now - 5_000, answer: "Two agents review the diff."})
    states.push(await show("busy", now - 6_000))
    one.transcript = join(root, "t.jsonl")
    writeFileSync(one.transcript, `${JSON.stringify({type: "assistant", timestamp: new Date(now).toISOString(), isApiErrorMessage: true, error: "rate_limit", quotaLimits: {status: "rejected", resetsAt: now / 1_000 + 3_600}})}\n`)
    states.push(await show("busy"))
    one.onLine = undefined
    await hub.showSessions()
    const edits = chat.updatePriorities.filter(({itemId}) => itemId === message).map(({asNew}) => asNew === true)
    expect([states, edits]).toEqual([["🟢", "⛔", "🟠", "🔴", "🟢", "⚙", "▶", "🤖", "⏱"], [true, true, true, false, false, false, false, true, true]])
  })

  it("shows ⏱️ with Claude's usage limit and its reset in UTC over ⛔️ and under 🟠, else with the earliest limit of the live agents and their count under ⛔️, until the reset, the agent's end or answer or, for an account's limit, Claude's next answer to a later request", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat, [self, alice])
    const one = await openSession(hub, id1, stored(1, "one"))
    await withOwner(chat, one)
    one.record = join(root, "claude-1.json")
    one.onLine = () => undefined
    let now = Date.UTC(2026, 11, 10, 12)
    jest.spyOn(Date, "now").mockImplementation(() => now)
    const folder = join(root, "r1")
    const agent = (id: string) => join(id.startsWith("w") ? folder : root, `agent-${id}.jsonl`)
    const limited = (path: string, rateLimitType: string, resetsAt: number) => writeFileSync(path, `${JSON.stringify({type: "assistant", timestamp: new Date(now).toISOString(), isApiErrorMessage: true, error: "rate_limit", quotaLimits: {status: "rejected", resetsAt: resetsAt / 1_000, rateLimitType}})}\n`)
    const answered = (path: string) => appendFileSync(path, `${JSON.stringify({type: "assistant", timestamp: new Date(now).toISOString(), message: {model: "claude-opus-5"}})}\n`)
    const states: (string | undefined)[] = []
    const show = async (status: string): Promise<void> => {
      writeFileSync(one.record!, JSON.stringify({status}))
      await hub.showSessions()
      states.push(one.stateLine())
    }
    mkdirSync(folder)
    one.transcript = join(root, "t.jsonl")
    limited(one.transcript, "seven_day", Date.UTC(2026, 11, 10, 14))
    limited(agent("a1"), "seven_day_opus", Date.UTC(2026, 11, 11, 1))
    limited(agent("a2"), "seven_day", Date.UTC(2026, 11, 10, 16))
    limited(agent("a3"), "seven_day", Date.UTC(2026, 11, 11, 0))
    limited(agent("a4"), "overage", Date.UTC(2026, 11, 10, 20))
    limited(agent("w1"), "five_hour", Date.UTC(2026, 11, 10, 18))
    limited(agent("w2"), "seven_day", Date.UTC(2026, 11, 10, 16))
    limited(agent("w3"), "seven_day_opus", Date.UTC(2026, 11, 11, 0, 30))
    const journal = [{type: "started", key: "k1", agentId: "w1"}, {type: "result", key: "k2", agentId: "w2"}, {type: "started", key: "k3", agentId: "w3"}]
    writeFileSync(join(folder, "journal.jsonl"), journal.map(entry => `${JSON.stringify(entry)}\n`).join(""))
    const explore = (id: string) => ({role: "subagent" as const, type: "Explore", description: `find ${id}`, transcript: agent(id)})
    for (const id of ["a1", "a2", "a3", "a4", "a5", "a6"]) await one.turn({id: id1, agent: {id, agent: explore(id), start: true}})
    await one.turn({id: id1, workflow: {toolUse: "toolu_2", run: "r1", name: "review", folder}})
    await show("waiting")
    one.permission({id: id1, requestId: "abcde", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
    await show("waiting")
    one.endPermissions()
    await one.turn({id: id1, agent: {id: "a2", agent: explore("a2"), stop: "Stopped at the limit."}})
    now = Date.UTC(2026, 11, 10, 15)
    await show("waiting")
    await show("busy")
    await one.turn({id: id1, at: now, step: {id: "s1", text: "💻 Wait for the agents"}})
    now = Date.UTC(2026, 11, 10, 15, 0, 30)
    limited(agent("a5"), "five_hour", Date.UTC(2026, 11, 10, 21))
    now = Date.UTC(2026, 11, 10, 15, 1)
    await one.turn({id: id1, at: now, answer: "The agents wait for their limits."})
    await show("busy")
    now = Date.UTC(2026, 11, 10, 15, 2)
    await one.turn({id: id1, at: now, prompt: "Check the agents.", typed: false})
    now = Date.UTC(2026, 11, 10, 15, 2, 30)
    limited(agent("a6"), "five_hour", Date.UTC(2026, 11, 10, 22))
    now = Date.UTC(2026, 11, 10, 15, 3, 30)
    await one.turn({id: id1, at: now, prompt: "Check them again.", typed: false})
    await one.turn({id: id1, at: Date.UTC(2026, 11, 10, 15, 3), answer: "They still wait."})
    await show("busy")
    answered(agent("a6"))
    answered(agent("w3"))
    await show("busy")
    now = Date.UTC(2026, 11, 11, 2)
    await show("busy")
    expect(states).toEqual([
      "⏱️ 1 · one: weekly limit until 2026-12-10 14:00 UTC",
      "🟠 1 · one: waiting for you, 1 approval",
      "⛔️ 1 · one: waiting for you in Claude Code",
      "⏱️ 1 · one: session limit of 5 agents until 2026-12-10 18:00 UTC",
      "⏱️ 1 · one: session limit of 3 agents until 2026-12-10 21:00 UTC",
      "⏱️ 1 · one: session limit of 3 agents until 2026-12-10 22:00 UTC",
      "⏱️ 1 · one: Opus limit of 1 agent until 2026-12-11 01:00 UTC",
      "🟢 1 · one: working",
    ])
  })

  it("names each usage limit as Claude Code does, the Sonnet limit as weekly on the Pro and Enterprise plans of the account in Claude Code's global config", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat, [self, alice])
    const one = await openSession(hub, id1, stored(1, "one"))
    one.onLine = () => undefined
    jest.spyOn(Date, "now").mockReturnValue(Date.UTC(2026, 11, 10, 12))
    const config = join(root, ".claude.json")
    one.globalConfig = config
    one.transcript = join(root, "t.jsonl")
    const plan = (organizationType: string, mtime: number) => {
      writeFileSync(config, JSON.stringify({oauthAccount: {emailAddress: "alice@example.com", organizationType}}))
      utimesSync(config, new Date(mtime), new Date(mtime))
    }
    const lines: (string | undefined)[] = []
    const show = async (rateLimitType?: string): Promise<void> => {
      writeFileSync(one.transcript!, `${JSON.stringify({type: "assistant", timestamp: new Date(Date.now()).toISOString(), isApiErrorMessage: true, error: "rate_limit", quotaLimits: {status: "rejected", resetsAt: Date.UTC(2026, 11, 11, 1) / 1_000, rateLimitType}})}\n`)
      await hub.showSessions()
      lines.push(one.stateLine())
    }
    plan("claude_max", 1_000_000)
    for (const kind of ["five_hour", "seven_day", "seven_day_opus", "seven_day_sonnet", "seven_day_overage_included", "overage", "seven_day_other", undefined]) await show(kind)
    plan("claude_pro", 2_000_000)
    await show("seven_day_sonnet")
    plan("claude_enterprise", 3_000_000)
    await show("seven_day_sonnet")
    const names = ["session limit", "weekly limit", "Opus limit", "Sonnet limit", "Fable limit", "usage credit limit", "usage limit", "usage limit", "weekly limit", "weekly limit"]
    expect(lines).toEqual(names.map(name => `⏱️ 1 · one: ${name} until 2026-12-11 01:00 UTC`))
  })

  it("shows a session's message as its state, its title in bold, its recap, then in small print its agents and its account, model, effort and goal state, and the details and the recap in its group's descriptions", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const one = await openSession(hub, id1, {...stored(1, "one"), model: "claude-opus-5", effort: "high"})
    one.globalConfig = join(root, ".claude.json")
    writeFileSync(one.globalConfig, JSON.stringify({oauthAccount: {emailAddress: "alice@example.com"}}))
    one.transcript = join(root, "t.jsonl")
    const entries = [{type: "ai-title", aiTitle: "Session board"}, {type: "attachment", attachment: {type: "goal_status", met: false, sentinel: true}}, {type: "system", subtype: "away_summary", content: "Built the board. (disable recaps in /config)"}]
    writeFileSync(one.transcript, entries.map(entry => `${JSON.stringify(entry)}\n`).join(""))
    one.onLine = () => undefined
    await one.turn({id: id1, agent: {id: "a1", agent: {role: "subagent", type: "Explore", description: "find callers", transcript: join(root, "agent-a1.jsonl")}, start: true}})
    await hub.showSessions()
    expect(sentTo(chat, 10).slice(-2)).toEqual(["▶️ 1 · one: running\n**Session board**\nBuilt the board.\n!- 🤖 1 agent working!\n!- alice@example.com · claude-opus-5 · effort high · goal set!", "1 session ▶️"])
    expect(chat.profiles.filter(({groupId}) => groupId === 20).at(-1)!.groupProfile).toMatchObject({shortDescr: "alice@example.com · claude-opus-5 · effort high · goal set", description: "Built the board."})
    expect(readSessionFile(sessionFolder(root, id1))).toMatchObject({account: "alice@example.com", goal: "set", recap: "Built the board.", title: "Session board", transcript: one.transcript})
  })

  it("shows the weekly usage in each session's message after the account, from the newest report of the account's sessions, none without a report, and edits a message only when its text changes", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const one = await openSession(hub, id1, {...stored(1, "one"), account: "alice@example.com"})
    const two = await openSession(hub, id2, {...stored(2, "two"), account: "alice@example.com"})
    const three = await openSession(hub, "33333333-3333-4333-8333-333333333333", {...stored(3, "three"), account: "bob@example.com"})
    one.onLine = two.onLine = three.onLine = () => undefined
    const later = Date.now() / 1_000 + 3_600
    const week = (percent: number) => ({week: {percent, resetsAt: later}})
    await two.turn({id: id2, at: 1, limits: week(61)})
    await one.turn({id: id1, at: 2, limits: week(62.4)})
    await hub.showSessions()
    const alice = "!- alice@example.com · week:\xa062%\xa06.9d!"
    expect(sentTo(chat, 10).slice(-4)).toEqual([`▶️ 1 · one: running\n${alice}`, `▶️ 2 · two: running\n${alice}`, "▶️ 3 · three: running\n!- bob@example.com!", "3 sessions ▶️ ▶️ ▶️"])
    await two.turn({id: id2, at: 3, limits: week(62.9)})
    await hub.showSessions()
    expect(chat.updates).toEqual([])
    await three.turn({id: three.id, at: 4, limits: week(12)})
    await hub.showSessions()
    expect(chat.updates.map(({text}) => text)).toEqual(["▶️ 3 · three: running\n!- bob@example.com · week:\xa012%\xa06.9d!"])
  })

  it("deletes the message of a stopped session 23 hours after its post or last move, and the message of a session the hub does not have", async () => {
    const chat = new FakeChat()
    const old = Date.now() - 23 * 3_600_000
    const hub = await hubWith(chat, [self, alice], {simplexMcpMain: true, simplexMcpBoard: {summary: {item: 300, at: old}, sessions: [{session: 1, item: 301, at: old}, {session: 9, item: 302, at: Date.now()}]}})
    await openSession(hub, id1, stored(1, "one"))
    await hub.showSessions()
    expect(chat.deletedItems.map(({itemIds}) => itemIds)).toEqual([[301], [302]])
    expect(chat.updates).toEqual([{chatId: 10, itemId: 300, text: "No sessions."}])
  })

  it("counts every pending card, a tool-use card also while Claude Code's record says busy, as for a subagent's card without a dialog, and no card cancelled by a stop, whose board is edited before the wait for the cancelled cards", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const one = await openSession(hub, id1, stored(1, "one"))
    const two = await openSession(hub, id2, stored(2, "two"))
    await withOwner(chat, one)
    await withOwner(chat, two)
    one.onLine = () => undefined
    one.permission({id: id1, requestId: "abcde", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
    two.requestMode("host")
    expect(hub.sessionsText()).toBe("🟠 1 · one: waiting for you, 1 approval\n🟠 2 · two: waiting for you, 1 approval")
    one.record = join(root, "claude-1.json")
    writeFileSync(one.record, JSON.stringify({status: "busy"}))
    await hub.showSessions()
    expect(hub.sessionsText()).toBe("🟠 1 · one: waiting for you, 1 approval\n🟠 2 · two: waiting for you, 1 approval")
    writeFileSync(one.record, JSON.stringify({status: "compacting"}))
    await hub.showSessions()
    expect(hub.sessionsText()).toBe("🟠 1 · one: waiting for you, 1 approval\n🟠 2 · two: waiting for you, 1 approval")
    one.permission({id: id1, requestId: "fghij", toolName: "Write", description: "Write a file", inputPreview: "a.txt"})
    writeFileSync(one.record, JSON.stringify({status: "waiting"}))
    await hub.showSessions()
    expect(hub.sessionsText()).toBe("🟠 1 · one: waiting for you, 2 approvals\n🟠 2 · two: waiting for you, 1 approval")
    let stopped = false
    const stopping = hub.stop().then(() => (stopped = true))
    await until(() => chat.updates.filter(({chatId}) => chatId === 10).at(-1)?.text === "2 sessions ⚪ ⚪")
    expect(stopped).toBe(false)
    await stopping
    expect(hub.sessionsText()).toBe("⚪ Not running: 2 · two, 1 · one")
  })

  it("keeps a session's last state while its record is written, and shows running without a record, without its file or with another status", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const one = await openSession(hub, id1, stored(1, "one"))
    one.onLine = () => undefined
    await hub.showSessions()
    expect(hub.sessionsText()).toBe("▶️ 1 · one: running")
    one.record = join(root, "claude-1.json")
    await hub.showSessions()
    expect(hub.sessionsText()).toBe("▶️ 1 · one: running")
    writeFileSync(one.record, JSON.stringify({status: "busy"}))
    await hub.showSessions()
    expect(hub.sessionsText()).toBe("🟢 1 · one: working")
    writeFileSync(one.record, '{"pid": 100, "sta')
    await hub.showSessions()
    expect(hub.sessionsText()).toBe("🟢 1 · one: working")
    writeFileSync(one.record, JSON.stringify({status: "compacting"}))
    await hub.showSessions()
    expect(hub.sessionsText()).toBe("▶️ 1 · one: running")
    writeFileSync(one.record, JSON.stringify({status: "idle"}))
    await hub.showSessions()
    rmSync(one.record)
    await hub.showSessions()
    expect(hub.sessionsText()).toBe("▶️ 1 · one: running")
  })

  it("reads a record without blocking: a FIFO shows running, and a read that stalls keeps the last state, ends the render within a second, and is not repeated while it stalls", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const one = await openSession(hub, id1, stored(1, "one"))
    one.onLine = () => undefined
    one.record = join(root, "claude-fifo")
    execFileSync("mkfifo", [one.record])
    await hub.showSessions()
    expect(hub.sessionsText()).toBe("▶️ 1 · one: running")
    one.record = join(root, "claude-1.json")
    writeFileSync(one.record, JSON.stringify({status: "busy"}))
    await hub.showSessions()
    const opened = jest.spyOn(require("fs/promises"), "open").mockImplementation(() => new Promise(() => undefined))
    const started = Date.now()
    await hub.showSessions()
    await hub.showSessions()
    expect(Date.now() - started).toBeLessThan(3_000)
    expect(opened).toHaveBeenCalledTimes(1)
    expect(hub.sessionsText()).toBe("🟢 1 · one: working")
  })

  it("deletes the messages of the board it could not save and posts them again at the next render", async () => {
    const chat = new FakeChat()
    jest.spyOn(process.stderr, "write").mockImplementation(() => true)
    const hub = await hubWith(chat)
    const one = await openSession(hub, id1, stored(1, "one"))
    one.onLine = () => undefined
    const save = chat.apiSetGroupCustomData
    chat.apiSetGroupCustomData = async () => {
      throw new Error("database busy")
    }
    const first = chat.nextItemId
    await hub.showSessions()
    chat.apiSetGroupCustomData = save
    await hub.showSessions()
    expect([chat.deletedItems.flatMap(({itemIds}) => itemIds), sentTo(chat, 10)]).toEqual([[first, first + 1], ["▶️ 1 · one: running", "1 session ▶️", "▶️ 1 · one: running", "1 session ▶️"]])
  })

  it("fits the list in one message: the ⚪ line keeps the newest names that fit and counts the older ones, only the count when no name fits, and every line of a running session", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const name = "𝐀".repeat(46)
    const sessions: Session[] = []
    for (let n = 1; n <= 400; n++) sessions.push(await openSession(hub, `${String(n).padStart(8, "0")}-0000-4000-8000-000000000000`, stored(n, name)))
    const encoded = (text: string): number => Buffer.byteLength(JSON.stringify(text))
    const text = hub.sessionsText()
    expect(text).toMatch(/^⚪ Not running: 400 · 𝐀+, 399 · 𝐀+, [^\n]*, \d+ older sessions$/u)
    const shown = text.split(", ").length - 1
    expect(Number(/(\d+) older sessions$/.exec(text)![1])).toBe(400 - shown)
    expect(tools.fitsMessage({type: "text", text}, undefined, undefined)).toBe(true)
    expect(tools.fitsMessage({type: "text", text: `${text}, 1 · ${name}`}, undefined, undefined)).toBe(false)
    const quote: T.MsgContent = {type: "text", text: "/sessions"}
    const replied = hub.sessionsText(quote)
    expect(tools.fitsMessage({type: "text", text: replied}, undefined, {content: quote})).toBe(true)
    expect(encoded(replied)).toBeLessThanOrEqual(encoded(text))
    let running = 0
    while (!/^⚪ Not running: \d+ older sessions$/u.test(hub.sessionsText().split("\n").at(-1)!)) sessions[running++].onLine = () => undefined
    const crowded = hub.sessionsText()
    expect(running).toBeGreaterThanOrEqual(62)
    expect(crowded.split("\n")).toEqual([...sessions.slice(0, running).map(({displayName}) => `▶️ ${displayName}: running`), `⚪ Not running: ${400 - running} older sessions`])
    expect(tools.fitsMessage({type: "text", text: crowded}, undefined, undefined)).toBe(true)
  })

  it("deletes the list of the earlier version for everyone and removes its key with the save of the board", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat, [self, alice], {simplexMcpMain: true, simplexMcpList: {item: 300, at: Date.now()}})
    await hub.showSessions()
    expect([chat.deletedItems.map(({itemIds}) => itemIds), chat.customData.at(-1)]).toEqual([[[300]], {chat: "#10", customData: {simplexMcpMain: true, simplexMcpBoard: {sessions: []}}}])
  })

  it("edits once after a restart the messages of the board in the Main group's data, silent, in place", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat, [self, alice], {simplexMcpMain: true, simplexMcpBoard: {summary: {item: 300, at: Date.now()}, sessions: [{session: 1, item: 301, at: Date.now()}]}})
    const one = await openSession(hub, id1, stored(1, "one"))
    one.onLine = () => undefined
    await hub.showSessions()
    await hub.showSessions()
    expect(chat.updates).toEqual([{chatId: 10, itemId: 301, text: "▶️ 1 · one: running"}, {chatId: 10, itemId: 300, text: "1 session ▶️"}])
    expect(chat.updatePriorities).toEqual([{itemId: 301, priority: -1}, {itemId: 300, priority: -1}])
  })

  it("edits a message of the board as new 23 hours after its post or last move, also while only the board follows it, and keeps the time of that move", async () => {
    const chat = new FakeChat()
    const old = Date.now() - 23 * 3_600_000
    const hub = await hubWith(chat, [self, alice], {simplexMcpMain: true, simplexMcpBoard: {summary: {item: 300, at: old}, sessions: [{session: 1, item: 301, at: old}]}})
    const one = await openSession(hub, id1, stored(1, "one"))
    one.onLine = () => undefined
    await hub.showSessions()
    const {simplexMcpBoard} = chat.customData.at(-1)!.customData as {simplexMcpBoard: {summary: {at: number}; sessions: {at: number}[]}}
    const moves = [simplexMcpBoard.sessions[0].at, simplexMcpBoard.summary.at].map(at => at > old)
    expect([chat.updatePriorities, moves]).toEqual([[{itemId: 301, priority: -1, asNew: true}, {itemId: 300, priority: -1, asNew: true}], [true, true]])
  })

  it("edits an unchanged message of the board and the summary as new 23 hours after their post or last move", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat, [self, alice], {simplexMcpMain: true, simplexMcpBoard: {summary: {item: 300, at: Date.now()}, sessions: [{session: 1, item: 301, at: Date.now()}]}})
    const one = await openSession(hub, id1, stored(1, "one"))
    one.onLine = () => undefined
    await hub.showSessions()
    const edits = chat.updatePriorities.length
    const old = Date.now() - 23 * 3_600_000
    hub.main["board"].sessions[0].at = old
    await hub.showSessions()
    hub.main["board"].summary!.at = old
    await hub.showSessions()
    expect(chat.updatePriorities.slice(edits)).toEqual([{itemId: 301, priority: -1, asNew: true}, {itemId: 300, priority: -1, asNew: true}, {itemId: 300, priority: -1, asNew: true}])
  })

  it("edits the summary as new when no session's message moved and another message follows it", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat, [self, alice], {simplexMcpMain: true, simplexMcpBoard: {summary: {item: 300, at: Date.now()}, sessions: [{session: 9, item: 302, at: Date.now()}]}})
    chat.addItem("#10", item(303, "/sessions", {type: "groupRcv", groupMember: alice}))
    await hub.showSessions()
    expect(chat.updatePriorities).toEqual([{itemId: 300, priority: -1, asNew: true}])
  })

  it("edits a session's message as new when what follows it can't be read", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat, [self, alice], {simplexMcpMain: true, simplexMcpBoard: {summary: {item: 300, at: Date.now()}, sessions: [{session: 1, item: 301, at: Date.now()}]}})
    const one = await openSession(hub, id1, stored(1, "one"))
    one.onLine = () => undefined
    chat.responses.set("/_get chat #10 after=301 count=3", {type: "chatCmdError"})
    await hub.showSessions()
    expect(chat.updatePriorities).toEqual([{itemId: 301, priority: -1, asNew: true}, {itemId: 300, priority: -1, asNew: true}])
  })

  it("edits a session's message in place while only the board follows it, and as new once another message follows it, and then the summary as new and silent, also with the same text", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat, [self, alice])
    const one = await openSession(hub, id1, stored(1, "one"))
    one.onLine = () => undefined
    const message = chat.nextItemId
    await hub.showSessions()
    chat.addItem("#10", item(message + 1, "1 session ▶️", {type: "groupSnd"}))
    one["claude"] = {...one["claude"], recap: "Fixing the build."}
    await hub.showSessions()
    chat.addItem("#10", item(chat.nextItemId++, "/sessions", {type: "groupRcv", groupMember: alice}))
    one["claude"] = {...one["claude"], recap: "Fixed the build."}
    await hub.showSessions()
    expect(chat.updatePriorities).toEqual([
      {itemId: message, priority: -1},
      {itemId: message, priority: -1, asNew: true},
      {itemId: message + 1, priority: -1, asNew: true},
    ])
  })

  it("moves the summary a set time after the sessions' messages that moved, so that its move is in a later second", async () => {
    jest.useFakeTimers({doNotFake: ["nextTick", "setImmediate", "queueMicrotask"]})
    const chat = new FakeChat()
    const hub = await hubWith(chat, [self, alice])
    hub.main.summaryMs = 200
    const one = await openSession(hub, id1, stored(1, "one"))
    const render = async (): Promise<void> => {
      const rendered = hub.showSessions()
      await jest.advanceTimersByTimeAsync(0)
      await jest.advanceTimersByTimeAsync(200)
      await rendered
    }
    one.onLine = () => undefined
    await render()
    const times: number[] = []
    const update = chat.apiUpdateChatItem.bind(chat)
    chat.apiUpdateChatItem = async (...args) => (times.push(Date.now()), update(...args))
    one.onLine = undefined
    await render()
    expect(times).toHaveLength(2)
    expect(times[1] - times[0]).toBeGreaterThanOrEqual(200)
  })

  it("edits a session's message once when its agent stalls, and not again while the stall lasts", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat, [self, alice])
    const one = await openSession(hub, id1, stored(1, "one"))
    one.onLine = () => undefined
    const now = jest.spyOn(Date, "now").mockReturnValue(1_000)
    const agent = {role: "subagent" as const, type: "Explore", description: "find callers", transcript: "/t/agent-a1.jsonl"}
    await one.turn({id: id1, at: 1_000, agent: {id: "a1", agent, start: true}})
    await hub.showSessions()
    const board = () => chat.updates.filter(({chatId}) => chatId === 10)
    const before = board().length
    for (let at = 121_000; at <= 421_000; at += 2_000) {
      now.mockReturnValue(at)
      await hub.showSessions()
    }
    expect(board().slice(before).map(({text}) => text.split("\n").at(-1))).toEqual(["!- 🤖 1 agent working · 1 stalled since 00:00 UTC!"])
  })

  it("posts a session's message again with priority 0 when the core refuses its edit at a change of its state", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat, [self, alice])
    const one = await openSession(hub, id1, stored(1, "one"))
    one.record = join(root, "claude-1.json")
    writeFileSync(one.record, JSON.stringify({pid: 100, status: "busy"}))
    one.onLine = () => undefined
    await hub.showSessions()
    chat.apiUpdateChatItem = async () => {
      throw new core.ChatAPIError("Chat command error", {type: "error", errorType: {type: "invalidChatItemUpdate"}} as unknown as T.ChatError)
    }
    writeFileSync(one.record, JSON.stringify({pid: 100, status: "idle"}))
    await hub.showSessions()
    expect(chat.sent.filter(({chat: [, groupId]}) => groupId === 10).slice(-2).map(({messages: [{msgContent, priority}]}) => [msgContent.text, priority])).toEqual([
      ["🔴 1 · one: idle", 0],
      ["1 session 🔴", -1],
    ])
  })

  it("posts a message and the summary again and deletes the old ones for everyone when the core refuses their edits", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat, [self, alice], {simplexMcpMain: true, simplexMcpBoard: {summary: {item: 300, at: Date.now()}, sessions: [{session: 1, item: 301, at: Date.now()}]}})
    const one = await openSession(hub, id1, stored(1, "one"))
    one.onLine = () => undefined
    chat.apiUpdateChatItem = async () => {
      throw new core.ChatAPIError("Chat command error", {type: "error", errorType: {type: "invalidChatItemUpdate"}} as unknown as T.ChatError)
    }
    await hub.showSessions()
    expect([chat.deletedItems.map(({itemIds}) => itemIds), sentTo(chat, 10)]).toEqual([[[301], [300]], ["▶️ 1 · one: running", "1 session ▶️"]])
  })

  it("posts no board while the Main group has no owner, and a new one in the new Main group after a reset of the owners once an owner joins", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const one = await openSession(hub, id1, stored(1, "one"))
    one.onLine = () => undefined
    await hub.showSessions()
    expect(sentTo(chat, 10)).toEqual(["▶️ 1 · one: running", "1 session ▶️"])
    await hub.resetOwners()
    chat.members.set(21, [self])
    await hub.showSessions()
    expect(sentTo(chat, 21)).toEqual([])
    const carol = member(5, "Carol", T.GroupMemberRole.Member)
    chat.members.set(21, [self, carol])
    await hub.main.onEvent({type: "joinedGroupMember", groupInfo: group(21, "SimpleX MCP", self), member: carol} as unknown as ChatEvent)
    await hub.showSessions()
    expect(sentTo(chat, 21).slice(-2)).toEqual(["▶️ 1 · one: running", "1 session ▶️"])
  })

  it("posts a silent live message of a subagent at its start, ends it with its result at its stop and with the figures of its task in silent edits, and drops the note of that task", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    const agent = {role: "subagent" as const, type: "Explore", description: "find callers", toolUse: "toolu_1", transcript: join(root, "agent-a1.jsonl")}
    await session.turn({id: id1, agent: {id: "a1", agent, start: true}})
    expect(chat.sent.at(-1)).toMatchObject({chat: [T.ChatType.Group, 20], live: true, messages: [{msgContent: {text: expect.stringMatching(/^!- 🤖 Explore · find callers!\n!- since \d\d:\d\d UTC!$/)}, priority: -1}]})
    await session.turn({id: id1, agent: {id: "a1", agent, stop: "Found 6 callers.\nThey are in hub.ts."}})
    await session.turn({id: id1, prompt: "<task-notification>…</task-notification>", typed: false, note: "!- ✅ Agent finished!", task: {toolUse: "toolu_1", status: "completed", tokens: 61_500, steps: 22, ms: 160_000}})
    await until(() => chat.updates.length === 2)
    expect([chat.updates, sentTo(chat, 20).filter(text => text.includes("finished"))]).toEqual([[{chatId: 20, itemId: chat.nextItemId - 1, text: "!- 🤖 Explore · find callers · ✅ 0:00 · 0 steps!\n!- Found 6 callers.!"}, {chatId: 20, itemId: chat.nextItemId - 1, text: "!- 🤖 Explore · find callers · ✅ 2:40 · 22 steps · 61.5k tokens!\n!- Found 6 callers.!"}], []])
    expect(chat.updatePriorities).toEqual([{itemId: chat.nextItemId - 1, priority: -1}, {itemId: chat.nextItemId - 1, priority: -1}])
  })

  it("edits an agent's live message in place while only the messages of the session's agents follow it, finished ones included, and as new once another message follows it", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    const explore = (id: string) => ({role: "subagent" as const, type: "Explore", description: `find ${id}`, toolUse: `toolu_${id}`, transcript: join(root, `agent-${id}.jsonl`)})
    const first = chat.nextItemId
    await session.turn({id: id1, agent: {id: "a1", agent: explore("a1"), start: true}})
    await session.turn({id: id1, agent: {id: "a2", agent: explore("a2"), start: true}})
    chat.addItem("#20", item(first + 1, "the message of a2", {type: "groupSnd"}))
    await session.turn({id: id1, agent: {id: "a2", agent: explore("a2"), stop: "Done."}})
    await session.turn({id: id1, agent: {id: "a1", agent: explore("a1"), stop: "Found 6 callers."}})
    await until(() => chat.updatePriorities.length === 2)
    chat.addItem("#20", item(chat.nextItemId++, "Thanks.", {type: "groupRcv", groupMember: invitedAlice}))
    await session.turn({id: id1, task: {toolUse: "toolu_a1", status: "completed", tokens: 61_500, steps: 22, ms: 160_000}})
    await until(() => chat.updatePriorities.length === 3)
    expect(chat.updatePriorities.map(({itemId, asNew}) => [itemId - first, asNew === true])).toEqual([[1, false], [0, false], [0, true]])
  })

  it("closes the core at the hub's stop only after the edit of an agent's live message that ended before the stop", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    const agent = {role: "subagent" as const, type: "Explore", description: "find callers", transcript: join(root, "agent-a1.jsonl")}
    await session.turn({id: id1, agent: {id: "a1", agent, start: true}})
    const events: string[] = []
    const update = chat.apiUpdateChatItem.bind(chat)
    const held: (() => void)[] = []
    chat.apiUpdateChatItem = (...args) => new Promise(resolve => held.push(() => resolve(update(...args).then(item => (events.push("updated"), item)))))
    chat.close = async () => void events.push("closed")
    await session.turn({id: id1, agent: {id: "a1", agent, stop: "Found 6 callers."}})
    const stopped = hub.stop()
    await until(() => held.length === 1)
    await new Promise(resolve => setTimeout(resolve, 100))
    held[0]()
    await stopped
    expect(events).toEqual(["updated", "closed"])
  })

  it("closes the core at the hub's stop when the last render of the board and the last edits do not end within the wait", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    hub.lastEditsMs = 100
    const session = await openSession(hub, id1, stored(1, "one"))
    session.onLine = () => undefined
    await hub.showSessions()
    await session.turn({id: id1, agent: {id: "a1", agent: {role: "subagent", type: "Explore", description: "find callers", transcript: join(root, "agent-a1.jsonl")}, start: true}})
    chat.apiUpdateChatItem = () => new Promise(() => undefined)
    const closed: boolean[] = []
    chat.close = async () => void closed.push(true)
    await hub.stop()
    expect(closed).toEqual([true])
  })

  it("shows the working subagents in the session's board message, and ends their live messages with ⏹️ at the last detach", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    session.onLine = () => undefined
    await session.turn({id: id1, agent: {id: "a1", agent: {role: "subagent", type: "Explore", description: "find callers", transcript: join(root, "agent-a1.jsonl")}, start: true}})
    await hub.showSessions()
    expect(sentTo(chat, 10).at(-2)).toBe("▶️ 1 · one: running\n!- 🤖 1 agent working!")
    await session.endLive()
    expect(chat.updates.at(-1)).toMatchObject({chatId: 20, text: "!- 🤖 Explore · find callers · ⏹️ 0:00 · 0 steps!"})
  })

  it("posts a stop line with priority 1, as the session's own stop line, also for a subagent whose message shows its end", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    await session.turn({id: id1, agent: {id: "a1", agent: {role: "subagent", type: "Plan", description: "Plan the asMember switch", toolUse: "toolu_1", transcript: join(root, "agent-a1.jsonl")}, start: true}})
    const agent = "!- ⛔ Agent \"Plan the asMember switch\" stopped: You've hit your weekly limit · resets Nov 28, 1am (UTC)!"
    const teammate = "!- ⛔ Teammate \"wasm-sandbox\" stopped: You've hit your weekly limit · resets Nov 28, 1am (UTC)!"
    await session.turn({id: id1, prompt: "<task-notification>…</task-notification>", typed: false, note: agent, alert: true, task: {toolUse: "toolu_1", status: "failed"}})
    await session.turn({id: id1, prompt: "Another Claude session sent a message: …", typed: false, note: teammate, alert: true})
    expect(chat.sent.slice(-2).map(({messages}) => messages)).toEqual([agent, teammate].map(text => [{msgContent: {type: "text", text}, mentions: {}, priority: 1}]))
  })

  it("updates the descriptions of a session's group at most once a minute, with the latest values", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    hub.profileMs = 200
    const session = await openSession(hub, id1, stored(1, "one"))
    await session.turn({id: id1, model: "claude-opus-5"})
    await session.turn({id: id1, model: "claude-sonnet-5", switched: true})
    await session.turn({id: id1, model: "claude-haiku-5", switched: true})
    const described = () => chat.profiles.filter(({groupId}) => groupId === 20).map(({groupProfile}) => groupProfile.shortDescr)
    expect(described()).toEqual(["claude-opus-5"])
    await until(() => described().length === 2)
    expect(described()).toEqual(["claude-opus-5", "claude-haiku-5"])
  })

  it("sets at the hub's stop the descriptions of a session's group that wait for the minute to pass, and none of another group", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    hub.profileMs = 60_000
    const session = await openSession(hub, id1, stored(1, "one"))
    await openSession(hub, id2, {...stored(2, "two"), model: "claude-opus-5"})
    await session.turn({id: id1, model: "claude-opus-5"})
    await session.turn({id: id1, model: "claude-haiku-5", switched: true})
    await hub.stop()
    const described = (groupId: number) => chat.profiles.filter(profile => profile.groupId === groupId).map(({groupProfile}) => groupProfile.shortDescr)
    expect([described(20), described(21)]).toEqual([["claude-opus-5", "claude-haiku-5"], []])
  })

  it("replaces the Main group at once also while owners exist, without a post there, and answers /approve reset and /reject reset as unknown commands", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "auth"))
    expect(hub.owner().owners).toEqual(["Alice"])
    expect(await hub.resetOwners()).toEqual({link: "https://simplex.chat/g#link"})
    expect(chat.newGroups.at(-1)!.groupProfile.chatLayout).toBeUndefined()
    expect(sentTo(chat, 10)).toEqual([])
    expect(chat.deleted).toEqual([{chatType: T.ChatType.Group, chatId: 10, mode: {type: "full", notify: true}}])
    expect(hub.main.groupId).toBe(21)
    expect(hub.owner()).toEqual({owners: [], link: "https://simplex.chat/g#link"})
    expect(session.control.groupId).toBe(20)
    hub.main.onMessage(mainMessage("/approve reset", alice))
    hub.main.onMessage(mainMessage("/reject reset", alice))
    await until(() => chat.replies.length === 2)
    expect(chat.replies).toEqual(["Unknown command.", "Unknown command."])
  })

  it("leaves the session groups and the members who joined them from the Main group as they are at a reset of the owners: both still prompt and approve", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "auth"))
    await hub.join(bob, 1)
    const invitedBob = member(1007, "Bob", T.GroupMemberRole.Admin)
    chat.members.set(session.control.groupId, [self, invitedAlice, invitedBob])
    await session.control.load()
    await hub.resetOwners()
    expect(hub.main.groupId).toBe(21)
    expect(chat.removed).toEqual([])
    expect(chat.roles).toEqual([])
    const lines: AttachLine[] = []
    session.onLine = line => lines.push(line)
    const sessionGroup = groupChat(group(20, "1 · auth"))
    session.onMessage(event(sessionGroup, item(42, "Fix the build", {type: "groupRcv", groupMember: invitedAlice})))
    session.onMessage(event(sessionGroup, item(43, "Run the tests", {type: "groupRcv", groupMember: invitedBob})))
    await until(() => lines.length === 2)
    expect(lines).toEqual([{prompt: {text: "Fix the build", from: "Alice", item: 42}}, {prompt: {text: "Run the tests", from: "Bob", item: 43}}])
    for (const sender of [invitedAlice, invitedBob]) expect(await session.control.ownerCommand(sender, {keyword: "pending", params: ""})).toBe("No pending actions.")
  })

  it("leaves the groups of the sessions unchanged when a member leaves it, is removed from it or gets a lower role in it, also at the service's start", async () => {
    const chat = new FakeChat()
    const carol = member(5, "Carol", T.GroupMemberRole.Owner)
    const hub = await hubWith(chat, [self, alice, bob, carol])
    const one = await openSession(hub, id1, stored(1, "one"))
    one.open = true
    await hub.join(bob, 1)
    const invited = (main: T.GroupMember): T.GroupMember => member(1000 + main.groupMemberId, main.memberProfile.displayName, main.memberRole)
    chat.members.set(20, [self, invited(alice), invited(bob), invited(carol)])
    const mainEvent = (type: string, fields: object): Promise<void> => hub.main.onEvent({type, groupInfo: group(10, "SimpleX MCP", self), ...fields} as unknown as ChatEvent)
    chat.members.set(10, [self, alice, {...bob, memberStatus: T.GroupMemberStatus.Left}, carol])
    await mainEvent("leftMember", {member: bob})
    chat.members.set(10, [self, {...alice, memberStatus: T.GroupMemberStatus.Removed}, {...carol, memberRole: T.GroupMemberRole.Member}])
    await mainEvent("deletedMember", {byMember: carol, deletedMember: alice})
    await mainEvent("memberRole", {byMember: alice, member: carol, fromRole: T.GroupMemberRole.Owner, toRole: T.GroupMemberRole.Member})
    await (await hubWith(chat, [self])).session(id1, readSessionFile(sessionFolder(root, id1))!)
    expect(chat.removed).toEqual([])
    expect(chat.roles).toEqual([])
    expect(chat.invitations.filter(({groupId}) => groupId === 20)).toHaveLength(3)
  })
})

describe("named agents", () => {
  const reviewer = {role: "teammate" as const, name: "reviewer", description: "Review the diff", transcript: "/t/agent-t1.jsonl"}
  const mapper = {role: "named" as const, name: "a2a-plan", description: "Plan the protocol", toolUse: "toolu_9", transcript: "/t/agent-n1.jsonl"}
  const tester = {role: "teammate" as const, name: "tester", description: "Run the tests", transcript: "/t/agent-t2.jsonl"}

  it("posts the progress message of an agent at the first event of an ID without a card, as after a restart of the service: a teammate's stop, titled @NAME, and a subagent's step", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    await session.turn({id: id1, at: 1_000, agent: {id: "t1", agent: reviewer, stop: "Two issues."}})
    await session.turn({id: id1, at: 1_000, agent: {id: "a1", agent: {role: "subagent", type: "Explore", description: "find callers", transcript: "/t/agent-a1.jsonl"}, step: {id: "s1", text: "📖 Read hub.ts"}}})
    expect(chat.sent.filter(({live}) => live)).toMatchObject(["!- 🤖 @reviewer · Review the diff!\n!- since 00:00 UTC!", "!- 🤖 Explore · find callers!\n!- since 00:00 UTC!"].map(text => ({chat: [T.ChatType.Group, 20], live: true, messages: [{msgContent: {text}, priority: -1}]})))
  })

  it("posts a new progress message for a finished named agent resumed by a newer event, as for a subagent, and for a teammate's turn end after its message was closed at 23 hours, and none for a turn end after a shutdown", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    const now = jest.spyOn(Date, "now").mockReturnValue(1_000)
    await session.turn({id: id1, at: 1_000, agent: {id: "n1", agent: mapper, start: true}})
    await session.turn({id: id1, at: 2_000, agent: {id: "n1", agent: mapper, stop: "Planned."}})
    await session.turn({id: id1, at: 3_000, agent: {id: "n1", agent: mapper, step: {id: "s1", text: "📖 Read plan.md"}}})
    await session.turn({id: id1, at: 1_000, agent: {id: "t1", agent: reviewer, start: true}})
    await session.turn({id: id1, at: 4_000, agent: {id: "t1", agent: reviewer, shutdown: true}})
    await session.turn({id: id1, at: 5_000, agent: {id: "t1", agent: reviewer, stop: "Bye."}})
    await session.turn({id: id1, at: 1_000, agent: {id: "t2", agent: tester, start: true}})
    now.mockReturnValue(1_000 + 23 * 3_600_000)
    await session["readAgents"]()
    await session.turn({id: id1, at: 2_000 + 23 * 3_600_000, agent: {id: "t2", agent: tester, stop: "Tests pass."}})
    expect(chat.sent.filter(({live}) => live).map(({messages: [{msgContent}]}) => msgContent.text.split("\n")[0])).toEqual(["!- 🤖 @a2a-plan · Plan the protocol!", "!- 🤖 @a2a-plan · Plan the protocol!", "!- 🤖 @reviewer · Review the diff!", "!- 🤖 @tester · Run the tests!", "!- 🤖 @tester · Run the tests!"])
  })

  it("shows a teammate's API error in its own progress message with ❌ and posts no alert, and keeps the alert for a usage limit, read from the teammate's transcript, and for a teammate without a progress message", async () => {
    const folder = mkdtempSync(join(tmpdir(), "simplex-mcp-teammates-"))
    try {
      const chat = new FakeChat()
      const hub = await hubWith(chat)
      const session = await openSession(hub, id1, stored(1, "one"))
      const transcript = (agent: string, error: string) => {
        const path = join(folder, `agent-${agent}.jsonl`)
        writeFileSync(path, `${JSON.stringify({type: "assistant", isApiErrorMessage: true, error, message: {model: "<synthetic>", content: [{type: "text", text: "API Error"}]}})}\n`)
        return path
      }
      await session.turn({id: id1, at: 1_000, agent: {id: "t1", agent: {...reviewer, transcript: transcript("t1", "overloaded")}, start: true}})
      await session.turn({id: id1, at: 1_000, agent: {id: "t2", agent: {...tester, transcript: transcript("t2", "rate_limit")}, start: true}})
      for (const [name, reason] of [["reviewer", "Overloaded"], ["tester", "You've hit your weekly limit"], ["ghost", "Overloaded"]]) {
        await session.turn({id: id1, at: 2_000, prompt: `teammate ${name}`, typed: false, midTurn: true, note: `!- ⛔ Teammate "${name}" stopped: ${reason}!`, alert: true, teammateFailure: {name, reason}})
      }
      await until(() => chat.updates.some(({text}) => text.includes("❌")))
      expect(chat.sent.flatMap(({messages}) => messages.filter(({msgContent}) => msgContent.text.includes("⛔")).map(({msgContent, priority}) => [msgContent.text, priority]))).toEqual([['!- ⛔ Teammate "tester" stopped: You\'ve hit your weekly limit!', 1], ['!- ⛔ Teammate "ghost" stopped: Overloaded!', 1]])
      expect(chat.updates.find(({text}) => text.includes("❌"))?.text).toBe("!- 🤖 @reviewer · Review the diff · ❌ 0:01 · 0 steps!\n!- Overloaded!")
    } finally {
      rmSync(folder, {recursive: true, force: true})
    }
  })

  it("ends a teammate's progress message with ❌ and posts the alert for a failed idle notification without an API error in its transcript", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    await session.turn({id: id1, at: 1_000, agent: {id: "t2", agent: tester, start: true}})
    await session.turn({id: id1, at: 2_000, prompt: "teammate tester", typed: false, midTurn: true, note: '!- ⛔ Teammate "tester" stopped: Agent loop failed!', alert: true, teammateFailure: {name: "tester", reason: "Agent loop failed"}})
    await until(() => chat.updates.some(({text}) => text.includes("❌")))
    expect(chat.sent.flatMap(({messages}) => messages.filter(({msgContent}) => msgContent.text.includes("⛔")).map(({msgContent, priority}) => [msgContent.text, priority]))).toEqual([['!- ⛔ Teammate "tester" stopped: Agent loop failed!', 1]])
  })

  it("ends a teammate's progress message with ❌ at its StopFailure, keeps it idle with one alert at a usage limit, and posts neither its error as its message nor a second note for its failed idle notification, before or after it", async () => {
    const folder = mkdtempSync(join(tmpdir(), "simplex-mcp-teammates-"))
    try {
      const chat = new FakeChat()
      const hub = await hubWith(chat)
      const session = await openSession(hub, id1, stored(1, "one"))
      const transcript = (agent: string, error: string) => {
        const path = join(folder, `agent-${agent}.jsonl`)
        writeFileSync(path, `${JSON.stringify({type: "assistant", isApiErrorMessage: true, error, message: {model: "<synthetic>", content: [{type: "text", text: "API Error"}]}})}\n`)
        return path
      }
      const agents = {
        t1: {...reviewer, transcript: transcript("t1", "overloaded")},
        t2: {...tester, transcript: transcript("t2", "rate_limit")},
        t3: {role: "teammate" as const, name: "checker", description: "Check the docs", transcript: transcript("t3", "rate_limit")},
      }
      const overloaded = "API Error: 529 Overloaded"
      const limit = "You've hit your weekly limit"
      const failed = (name: string, reason: string, at: number) => session.turn({id: id1, at, prompt: `teammate ${name}`, typed: false, midTurn: true, note: `!- ⛔ Teammate "${name}" stopped: ${reason}!`, alert: true, teammateFailure: {name, reason}})
      for (const [id, agent] of Object.entries(agents)) await session.turn({id: id1, at: 1_000, agent: {id, agent, start: true}})
      await session.turn({id: id1, at: 2_000, agent: {id: "t1", agent: agents.t1, stop: overloaded, error: "overloaded"}})
      await session.turn({id: id1, at: 2_000, agent: {id: "t2", agent: agents.t2, stop: limit, error: "rate_limit"}})
      await failed("reviewer", overloaded, 3_000)
      await failed("tester", limit, 3_000)
      await failed("checker", limit, 3_000)
      await session.turn({id: id1, at: 3_500, agent: {id: "t3", agent: agents.t3, stop: limit, error: "rate_limit"}})
      const posts = () => chat.sent.flatMap(({messages}) => messages.map(({msgContent, priority}) => [msgContent.text, priority]))
      await until(() => posts().filter(([text]) => String(text).includes("⛔")).length >= 2 && chat.updates.some(({text}) => text.includes("❌")))
      expect(posts().filter(([text]) => String(text).includes("⛔") || String(text).startsWith("*@")).sort()).toEqual([[`!- ⛔ Teammate "checker" stopped: ${limit}!`, 1], [`!- ⛔ Teammate "tester" stopped: ${limit}!`, 1]])
      expect(chat.updates.find(({text}) => text.includes("❌"))?.text).toBe(`!- 🤖 @reviewer · Review the diff · ❌ 0:01 · 0 steps!\n!- ${overloaded}!`)
      expect([session["agents"].named("tester")?.run, session["agents"].named("checker")?.run]).toEqual([{state: "idle", since: 2_000}, {state: "idle", since: 3_500}])
    } finally {
      rmSync(folder, {recursive: true, force: true})
    }
  })

  it("edits an idle teammate's progress message in place, and a working one as new, after another message", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    const now = jest.spyOn(Date, "now").mockReturnValue(1_000)
    await session.turn({id: id1, at: 1_000, agent: {id: "t1", agent: reviewer, start: true}})
    chat.addItem("#20", item(chat.nextItemId++, "Thanks.", {type: "groupRcv", groupMember: invitedAlice}))
    now.mockReturnValue(7_000)
    await session.turn({id: id1, at: 7_000, agent: {id: "t1", agent: reviewer, stop: "Two issues."}})
    now.mockReturnValue(37_000)
    await session.turn({id: id1, at: 37_000, agent: {id: "t1", agent: reviewer, step: {id: "s1", text: "📖 Read hub.ts"}}})
    await until(() => chat.updatePriorities.length === 2)
    expect(chat.updates.map(({text}) => text.split("\n")[1])).toEqual(["!- idle since 00:00 UTC · 0 steps!", "!- 1 step · since 00:00 UTC · last: 📖 Read hub.ts!"])
    expect(chat.updatePriorities.map(({asNew}) => asNew === true)).toEqual([false, true])
  })

  it("moves a working agent's progress message below each answer as new and silent, leaves an idle teammate's in place, and moves none after a blank answer that posts nothing", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    jest.spyOn(Date, "now").mockReturnValue(1_000)
    const working = chat.nextItemId
    await session.turn({id: id1, at: 1_000, agent: {id: "t1", agent: reviewer, start: true}})
    await session.turn({id: id1, at: 1_000, agent: {id: "t2", agent: tester, start: true}})
    await session.turn({id: id1, at: 2_000, agent: {id: "t2", agent: tester, stop: "Tests pass."}})
    await Promise.all(session["agents"].all().map(({edits}) => edits))
    await session.turn({id: id1, at: 2_500, answer: ""})
    await session.turn({id: id1, at: 3_000, answer: "The tests pass."})
    await Promise.all(session["agents"].all().map(({edits}) => edits))
    expect(chat.updatePriorities).toEqual([{itemId: working + 1, priority: -1}, {itemId: working, priority: -1, asNew: true}])
  })

  it("leaves a progress message moved during a stall unedited while the stall lasts, also when its tokens change", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    const now = jest.spyOn(Date, "now").mockReturnValue(1_000)
    await session.turn({id: id1, at: 1_000, agent: {id: "t1", agent: reviewer, start: true}})
    await session.turn({id: id1, at: 1_000, agent: {id: "t1", agent: reviewer, step: {id: "s1", text: "📖 Read hub.ts"}}})
    now.mockReturnValue(601_001)
    await session.turn({id: id1, at: 601_001, answer: "Waiting for reviewer."})
    session["agents"].named("reviewer")!.tokens = 5_000
    await session["readAgents"]()
    await Promise.all(session["agents"].all().map(({edits}) => edits))
    expect(chat.updates.map(({text}) => text.split("\n")[1])).toEqual(["!- 1 step · ⚠️ no step since 00:00 UTC!"])
  })

  it("edits a progress message moved during a stall when the agent works again, also with the text of its last edit before the stall", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    const now = jest.spyOn(Date, "now").mockReturnValue(1_000)
    await session.turn({id: id1, at: 1_000, agent: {id: "t1", agent: reviewer, start: true}})
    now.mockReturnValue(2_000)
    await session.turn({id: id1, at: 2_000, agent: {id: "t1", agent: reviewer, stop: "Two issues."}})
    now.mockReturnValue(3_000)
    await session.turn({id: id1, at: 3_000, agent: {id: "t1", agent: reviewer, step: {id: "s1", text: "📖 Read hub.ts"}}})
    now.mockReturnValue(603_001)
    await session.turn({id: id1, at: 603_001, answer: "Waiting for reviewer."})
    await session.turn({id: id1, at: 603_001, agent: {id: "t1", agent: reviewer, step: {id: "s1", text: "📖 Read hub.ts", end: true}}})
    await Promise.all(session["agents"].all().map(({edits}) => edits))
    const working = "!- 1 step · since 00:00 UTC · last: 📖 Read hub.ts!"
    expect(chat.updates.map(({text}) => text.split("\n")[1])).toEqual(["!- idle since 00:00 UTC · 0 steps!", working, "!- 1 step · ⚠️ no step since 00:00 UTC!", working])
  })

  it("edits an agent's progress message only when its state changes: when it goes idle, works again or stalls", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    const now = jest.spyOn(Date, "now").mockReturnValue(1_000)
    await session.turn({id: id1, at: 1_000, agent: {id: "t1", agent: reviewer, start: true}})
    for (const [at, change] of [[60_000, {step: {id: "s1", text: "📖 Read s1.ts"}}], [61_000, {step: {id: "s2", text: "📖 Read s2.ts"}}], [62_000, {stop: "Two issues."}], [63_000, {step: {id: "s3", text: "📖 Read s3.ts"}}], [64_000, {step: {id: "s3", text: "📖 Read s3.ts", end: true}}]] as const) {
      now.mockReturnValue(at)
      await session.turn({id: id1, at, agent: {id: "t1", agent: reviewer, ...change}})
    }
    for (const at of [124_500, 184_001, 304_001]) {
      now.mockReturnValue(at)
      await session["readAgents"]()
    }
    await Promise.all(session["agents"].all().map(({edits}) => edits))
    expect(chat.updates.map(({text}) => text.split("\n")[1])).toEqual([
      "!- idle since 00:01 UTC · 2 steps!",
      "!- 3 steps · since 00:01 UTC · last: 📖 Read s3.ts!",
      "!- 3 steps · ⚠️ no step since 00:01 UTC · last: 📖 Read s3.ts!",
    ])
  })

  it("posts an agent's message to * and its report in full as *@NAME:* TEXT, silent, every part of a long text marked, the result of its turn unless it repeats its last text, and nothing for an unnamed subagent's report and stop", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    const subagent = {role: "subagent" as const, type: "Explore", description: "find callers", transcript: "/t/agent-a1.jsonl"}
    const long = "y".repeat(20_000)
    await session.turn({id: id1, agent: {id: "t1", agent: reviewer, start: true}})
    await session.turn({id: id1, agent: {id: "t1", agent: reviewer, message: {to: "*", text: "Two issues in hub.ts.\nThe second has no test.", summary: "Two issues"}}})
    await session.turn({id: id1, agent: {id: "t1", agent: reviewer, message: {to: "*", text: "Stop editing hub.ts."}}})
    await session.turn({id: id1, agent: {id: "t1", agent: reviewer, stop: "Stop editing hub.ts.\n"}})
    await session.turn({id: id1, agent: {id: "n1", agent: mapper, report: long}})
    await session.turn({id: id1, agent: {id: "a1", agent: subagent, start: true}})
    await session.turn({id: id1, agent: {id: "a1", agent: subagent, report: "Found 6 callers."}})
    await session.turn({id: id1, agent: {id: "a1", agent: subagent, stop: "Done."}})
    const marked = chat.sent.filter(({messages: [{msgContent}]}) => msgContent.text.startsWith("*@"))
    expect(marked.slice(0, 2)).toEqual(["*@reviewer:* Two issues in hub.ts.\nThe second has no test.", "*@reviewer:* Stop editing hub.ts."].map(text => ({chat: [T.ChatType.Group, 20], messages: [{msgContent: {type: "text", text}, mentions: {}, priority: -1}]})))
    const parts = marked[2].messages.map(({msgContent}) => msgContent.text)
    expect([marked.length, parts.length, parts.every(part => part.startsWith("*@a2a-plan:* ") && tools.fitsMessage({type: "text", text: part}, undefined, undefined)), parts.map(part => part.slice("*@a2a-plan:* ".length)).join("")]).toEqual([3, 2, true, long])
  })

  it("posts an agent's message equal to its last posted text again", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    await session.turn({id: id1, agent: {id: "t1", agent: reviewer, start: true}})
    for (let i = 0; i < 2; i++) await session.turn({id: id1, agent: {id: "t1", agent: reviewer, message: {to: "*", text: "Yes."}}})
    expect(chat.sent.filter(({messages: [{msgContent}]}) => msgContent.text === "*@reviewer:* Yes.").length).toBe(2)
  })

  it("posts a named agent's last message to Claude, to team-lead or main, silent, at the end of its turn without a final text, at once when it comes after that end, and only the final text of a turn with one", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    const said = (at: number, change: AgentChange) => session.turn({id: id1, at, agent: {id: "t1", agent: reviewer, ...change}})
    await said(2_000, {message: {to: "team-lead", text: "Draft."}})
    await said(3_000, {message: {to: "main", text: "Two issues."}})
    await said(4_000, {stop: ""})
    await said(3_500, {message: {to: "team-lead", text: "Also the docs."}})
    await said(5_000, {message: {to: "team-lead", text: "Fixed both."}})
    await said(6_000, {stop: "Fixed both issues."})
    await said(5_500, {message: {to: "team-lead", text: "Late."}})
    expect(chat.sent.flatMap(({messages}) => messages.filter(({msgContent}) => msgContent.text.startsWith("*@")).map(({msgContent, priority}) => [msgContent.text, priority]))).toEqual([["*@reviewer:* Two issues.", -1], ["*@reviewer:* Also the docs.", -1], ["*@reviewer:* Fixed both issues.", -1]])
  })

  it("posts a named agent's held message when its turn ends at a StopFailure, a task end, a failed idle notification or the stop after a shutdown, and none at the shutdown", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    const checker = {role: "teammate" as const, name: "checker", description: "Check the docs", transcript: "/t/agent-t3.jsonl"}
    for (const [id, agent] of Object.entries({t1: reviewer, t2: tester, n1: mapper, t3: checker})) await session.turn({id: id1, at: 2_000, agent: {id, agent, message: {to: "team-lead", text: `Report of ${agent.name}.`}}})
    await session.turn({id: id1, at: 3_000, agent: {id: "t2", agent: tester, shutdown: true}})
    await session.turn({id: id1, at: 3_000, prompt: "teammate checker", typed: false, midTurn: true, note: '!- ⛔ Teammate "checker" stopped: Agent loop failed!', alert: true, teammateFailure: {name: "checker", reason: "Agent loop failed"}})
    await session.turn({id: id1, at: 3_000, task: {toolUse: "toolu_9", status: "failed"}})
    await session.turn({id: id1, at: 3_000, agent: {id: "t1", agent: reviewer, stop: "API Error: 529 Overloaded", error: "overloaded"}})
    await session.turn({id: id1, at: 3_500, agent: {id: "t2", agent: tester, stop: ""}})
    expect(sentTo(chat, 20).filter(text => text.startsWith("*@"))).toEqual(["*@checker:* Report of checker.", "*@a2a-plan:* Report of a2a-plan.", "*@reviewer:* Report of reviewer.", "*@tester:* Report of tester."])
  })

  it("posts a teammate's held message before the alert of its stop at a usage limit", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    await session.turn({id: id1, at: 2_000, agent: {id: "t1", agent: reviewer, message: {to: "team-lead", text: "Two issues."}}})
    await session.turn({id: id1, at: 3_000, agent: {id: "t1", agent: reviewer, stop: "You've hit your weekly limit", error: "rate_limit"}})
    expect(sentTo(chat, 20).slice(-2)).toEqual(["*@reviewer:* Two issues.", '!- ⛔ Teammate "reviewer" stopped: You\'ve hit your weekly limit!'])
  })

  it("posts only the final text of a named agent whose completed task's end arrives before its own stop", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    await session.turn({id: id1, at: 2_000, agent: {id: "n1", agent: mapper, message: {to: "main", text: "Six callers."}}})
    await session.turn({id: id1, at: 4_000, task: {toolUse: "toolu_9", status: "completed"}})
    await session.turn({id: id1, at: 3_000, agent: {id: "n1", agent: mapper, stop: "Mapped the callers."}})
    expect(sentTo(chat, 20).filter(text => text.startsWith("*@"))).toEqual(["*@a2a-plan:* Mapped the callers."])
  })

  it("keeps the final text as the post of an ended turn at a task's end and at the last detach, so a later message of that turn is not posted", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    await session.turn({id: id1, at: 3_000, agent: {id: "n1", agent: mapper, stop: "Mapped the callers."}})
    await session.turn({id: id1, at: 3_000, agent: {id: "t1", agent: reviewer, stop: "Two issues."}})
    await session.turn({id: id1, at: 4_000, task: {toolUse: "toolu_9", status: "completed"}})
    await session.endLive()
    for (const [id, agent] of Object.entries({n1: mapper, t1: reviewer})) await session.turn({id: id1, at: 2_000, agent: {id, agent, message: {to: "team-lead", text: `Late report of ${agent.name}.`}}})
    expect(sentTo(chat, 20).filter(text => text.startsWith("*@"))).toEqual(["*@a2a-plan:* Mapped the callers.", "*@reviewer:* Two issues."])
  })

  it("posts a named agent's held message at the hub's stop, and closes the core after that post", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    await session.turn({id: id1, at: 2_000, agent: {id: "t1", agent: reviewer, message: {to: "team-lead", text: "Two issues."}}})
    const events: string[] = []
    const send = chat.apiSendMessages.bind(chat)
    const held: (() => void)[] = []
    chat.apiSendMessages = (target, messages, live) => (messages[0].msgContent.text.startsWith("*@") ? new Promise(resolve => held.push(() => resolve(send(target, messages, live).then(items => (events.push("sent"), items))))) : send(target, messages, live))
    chat.close = async () => void events.push("closed")
    const stopped = hub.stop()
    await until(() => held.length === 1)
    await new Promise(resolve => setTimeout(resolve, 100))
    held[0]()
    await stopped
    expect(events).toEqual(["sent", "closed"])
  })

  it("posts an agent's message to another agent of the session as @FROM → @TO: SUMMARY, small and silent, also when that agent has no card, and its message to a recipient that is no agent in full", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    await session.turn({id: id1, agent: {id: "t1", agent: reviewer, message: {to: "tester", toAgent: "tester", text: "Run the iOS snapshot tests.\nThen report.", summary: "Run the snapshot tests"}}})
    await session.turn({id: id1, agent: {id: "t1", agent: reviewer, message: {to: "t2", toAgent: "tester", text: "Then the Android ones."}}})
    await session.turn({id: id1, agent: {id: "t1", agent: reviewer, message: {to: "ghost", text: "Are you there?"}}})
    expect(sentTo(chat, 20).slice(-3)).toEqual(["!- @reviewer → @tester: Run the snapshot tests!", "!- @reviewer → @tester: Then the Android ones.!", "*@reviewer:* Are you there?"])
    expect(chat.sent.at(-2)?.messages[0].priority).toBe(-1)
  })

  it("posts no note of a peer prompt from a named agent or a teammate with a card, whose text is posted in full, and keeps it for an unnamed subagent and another session", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    await session.turn({id: id1, agent: {id: "n1", agent: mapper, start: true}})
    await session.turn({id: id1, agent: {id: "a1", agent: {role: "subagent", type: "Explore", description: "find callers", transcript: "/t/agent-a1.jsonl"}, start: true}})
    for (const peer of ["a2a-plan", "n1", "a1", "uds:/tmp/cc.sock"]) await session.turn({id: id1, prompt: "Another Claude session sent a message: …", typed: false, note: `!- 📋 Report from subagent ${peer}!`, peer})
    expect(sentTo(chat, 20).filter(text => text.startsWith("!- 📋"))).toEqual(["!- 📋 Report from subagent a1!", "!- 📋 Report from subagent uds:/tmp/cc.sock!"])
  })

  it("names the working named agents and teammates in the session's board message", async () => {
    const chat = new FakeChat()
    const hub = await hubWith(chat)
    const session = await openSession(hub, id1, stored(1, "one"))
    session.onLine = () => undefined
    await session.turn({id: id1, agent: {id: "t1", agent: reviewer, start: true}})
    await session.turn({id: id1, agent: {id: "n1", agent: mapper, start: true}})
    await hub.showSessions()
    expect(sentTo(chat, 10).at(-2)).toBe("▶️ 1 · one: running\n!- 🤖 reviewer · a2a-plan!")
  })
})

describe("User", () => {
  it("is the contact of the connection Claude created for it, not of another connection completed meanwhile", async () => {
    let deliver: ((event: CEvt.ContactConnected) => void) | undefined
    const hub = {
      sendChatCmd: async () => ({type: "invitation", user, connLinkInvitation: {connFullLink: "https://simplex.chat/i#user"}, connection: {pccConnId: 77}}),
      wait: (_event: string, matches: (event: CEvt.ContactConnected) => boolean) => new Promise(resolve => (deliver = event => matches(event) && resolve(event))),
      apiSetContactCustomData: jest.fn(async () => undefined),
    }
    const profile = {apiConnectPlan: async () => [{}, {connFullLink: "https://simplex.chat/i#user"}], apiConnect: async () => undefined}
    const connecting = new (User as unknown as new (chat: unknown, user: T.User) => User)(profile, {...user, userId: 2})["connect"](hub as unknown as api.ChatApi, user)
    await until(() => deliver !== undefined)
    deliver!({type: "contactConnected", user, contact: contact(5, "Bob")})
    deliver!({type: "contactConnected", user, contact: {...contact(6, "User"), activeConn: {connId: 77, connStatus: {type: "ready"}}} as unknown as T.Contact})
    await connecting
    expect(hub.apiSetContactCustomData.mock.calls).toEqual([[6, {simplexMcpUser: true}]])
  })
})

describe("sign-in from the session group", () => {
  const sessionGroup = groupChat(group(20, "1 · auth"))
  const dave = member(1004, "Dave", T.GroupMemberRole.Admin)
  const from = (sender: T.GroupMember): T.CIDirection => ({type: "groupRcv", groupMember: sender})
  const state = "Q2t5aGVsbG8tc3RhdGU"
  const url = `https://claude.ai/oauth/authorize?code=true&client_id=a&state=${state}`
  const fakeClaude = [
    `const fs = require("fs"), path = require("path"), [dir, ...args] = process.argv.slice(1)`,
    `setTimeout(() => process.exit(9), 30_000)`,
    `fs.writeFileSync(path.join(dir, "run.json"), JSON.stringify({args, pid: process.pid, cwd: process.cwd(), browser: process.env.BROWSER, configDir: process.env.CLAUDE_CONFIG_DIR ?? null}))`,
    `process.stdout.write("Opening browser to sign in…\\nIf the browser didn't open, visit: ${url}\\nPaste code here if prompted > ")`,
    `require("readline").createInterface({input: process.stdin}).once("line", line => {`,
    `  if (line === "good#${state}") fs.writeFileSync(path.join(dir, ".claude.json"), JSON.stringify({oauthAccount: {emailAddress: "bob@example.com"}})), process.stdout.write("Login successful.\\n"), process.exit(0)`,
    `  if (line === "bad#${state}") process.stderr.write("Login failed: That code wasn't accepted.\\n"), process.exit(1)`,
    `})`,
  ].join("\n")
  const linkText = (folder: string, others = ""): string => `🔑 [Sign in](${url}), then paste the code here.\nAll sessions of \`${folder}\` switch${others}.`
  const run = (): {args: string[]; pid: number; cwd: string; browser?: string; configDir: string | null} => JSON.parse(readFileSync(join(root, "run.json"), "utf8"))
  const alive = (pid: number): boolean => {
    try {
      process.kill(pid, 0)
      return true
    } catch {
      return false
    }
  }

  async function signInSession(chat: FakeChat, configDir?: string, project = root): Promise<{hub: Hub; session: Session; prompts: string[]}> {
    const hub = await hubWith(chat)
    hub.claudeCommand = [process.execPath, "-e", fakeClaude, root]
    const session = await openSession(hub, id1, {...stored(1, "auth"), project})
    chat.members.set(session.control.groupId, [self, invitedAlice, dave])
    await session.control.load()
    const prompts: string[] = []
    session.onLine = ({prompt}) => prompt !== undefined && prompts.push(prompt.text)
    session.configDir = configDir
    session.globalConfig = join(root, ".claude.json")
    return {hub, session, prompts}
  }

  function send(session: Session, n: number, text: string, sender = invitedAlice): void {
    session.onMessage(event(sessionGroup, item(n, text, from(sender))))
  }

  async function signIn(chat: FakeChat, session: Session, n: number): Promise<number> {
    const posts = sentTo(chat, 20).length
    send(session, n, "/login")
    await until(() => sentTo(chat, 20).length > posts, 2_000)
    return chat.nextItemId - 1
  }

  it("runs claude auth login in the session's project folder with its config folder and BROWSER=true, and posts its link, quoting /login, with the other running sessions of that folder", async () => {
    const chat = new FakeChat()
    const {hub, session} = await signInSession(chat, "/h/.claude-work")
    const two = await openSession(hub, id2, stored(2, "two"))
    two.onLine = () => undefined
    two.configDir = "/h/.claude-work"
    const three = await openSession(hub, "33333333-3333-4333-8333-333333333333", stored(3, "three"))
    three.onLine = () => undefined
    const four = await openSession(hub, "44444444-4444-4444-8444-444444444444", stored(4, "four"))
    four.configDir = "/h/.claude-work"
    await signIn(chat, session, 70)
    expect(chat.sent.at(-1)!.messages.map(({msgContent, quotedItemId}) => ({text: msgContent.text, quotedItemId}))).toEqual([{text: linkText("/h/.claude-work", ", 2 too"), quotedItemId: 70}])
    expect(run()).toMatchObject({args: ["auth", "login"], cwd: realpathSync(root), browser: "true", configDir: "/h/.claude-work"})
    hub.signIn!.process.stop()
  })

  it("runs claude auth login without CLAUDE_CONFIG_DIR for a session without a config folder, named ~/.claude", async () => {
    const chat = new FakeChat()
    const {hub, session} = await signInSession(chat)
    const inherited = process.env.CLAUDE_CONFIG_DIR
    process.env.CLAUDE_CONFIG_DIR = join(root, "inherited")
    try {
      await signIn(chat, session, 70)
    } finally {
      if (inherited === undefined) delete process.env.CLAUDE_CONFIG_DIR
      else process.env.CLAUDE_CONFIG_DIR = inherited
    }
    expect(sentTo(chat, 20)).toEqual([linkText("~/.claude")])
    expect(run().configDir).toBeNull()
    hub.signIn!.process.stop()
  })

  it("takes only the starter's message that is the link's code: deletes it for everyone, passes it to Claude Code, and turns the link into the result, as new", async () => {
    const chat = new FakeChat()
    const {session, prompts} = await signInSession(chat)
    const link = await signIn(chat, session, 70)
    send(session, 71, `good#${state}`, dave)
    send(session, 72, "good#another")
    send(session, 73, `good#${state}`)
    await until(() => chat.updates.length === 1 && prompts.length === 2, 2_000)
    expect(chat.moderated).toEqual([{groupId: 20, itemIds: [73]}])
    expect(prompts).toEqual([`good#${state}`, "good#another"])
    expect(chat.updates).toEqual([{chatId: 20, itemId: link, text: "✅ Signed in as *bob@example.com*."}])
    expect(chat.updatePriorities).toEqual([{itemId: link, priority: 0, asNew: true}])
  })

  it("ignores /login of User, refuses that of an admin and in a session that is not running, and starts nothing", async () => {
    const chat = new FakeChat()
    const {hub, session} = await signInSession(chat)
    hub.userContactId = 6
    send(session, 70, "/login", {...member(1006, "User", T.GroupMemberRole.Owner), memberContactId: 6})
    expect(hub.signIn).toBeUndefined()
    send(session, 71, "/login", dave)
    session.onLine = undefined
    send(session, 72, "/login")
    await until(() => sentTo(chat, 20).length === 2)
    expect(sentTo(chat, 20)).toEqual(["Only owners can use /login.", "Session 1 is not running."])
    expect(hub.signIn).toBeUndefined()
    expect(existsSync(join(root, "run.json"))).toBe(false)
  })

  it("replies to /login when the session's project folder is missing, and starts nothing", async () => {
    const chat = new FakeChat()
    const moved = join(root, "moved")
    const {hub, session} = await signInSession(chat, undefined, moved)
    send(session, 70, "/login")
    expect(hub.signIn).toBeUndefined()
    await until(() => sentTo(chat, 20).length === 1)
    expect(sentTo(chat, 20)).toEqual([`❌ The project folder \`${moved}\` is missing.`])
  })

  it("replaces a sign-in that waits for its code, ending its process, and refuses /login while a code is checked", async () => {
    const chat = new FakeChat()
    const {hub, session} = await signInSession(chat)
    const first = await signIn(chat, session, 70)
    const {pid} = run()
    await signIn(chat, session, 71)
    await until(() => chat.updates.length === 1 && !alive(pid), 2_000)
    expect(chat.updates).toEqual([{chatId: 20, itemId: first, text: "⏹️ Replaced by a newer /login."}])
    expect(chat.updatePriorities).toEqual([{itemId: first, priority: -1}])
    send(session, 72, `wait#${state}`)
    send(session, 73, "/login")
    await until(() => sentTo(chat, 20).length === 3)
    expect(sentTo(chat, 20)[2]).toBe("Another sign-in is finishing.")
    hub.signIn!.process.stop()
  })

  it("ends a sign-in 10 minutes after /login without a code, and 1 minute after its code without a result, killing the process", async () => {
    jest.useFakeTimers({doNotFake: ["nextTick", "setImmediate", "queueMicrotask"]})
    const chat = new FakeChat()
    const {hub, session} = await signInSession(chat)
    const timedOut = (itemId: number): {chatId: number; itemId: number; text: string} => ({chatId: 20, itemId, text: "⏹️ Sign-in timed out."})
    send(session, 70, "/login")
    await hub.signIn!.shown
    const first = chat.nextItemId - 1
    const waited = run().pid
    await jest.advanceTimersByTimeAsync(10 * 60_000 - 1)
    expect(chat.updates).toEqual([])
    await jest.advanceTimersByTimeAsync(1)
    expect(chat.updates).toEqual([timedOut(first)])
    send(session, 71, "/login")
    await hub.signIn!.shown
    const second = chat.nextItemId - 1
    const checked = run().pid
    send(session, 72, `wait#${state}`)
    await jest.advanceTimersByTimeAsync(60_000 - 1)
    expect(chat.updates).toEqual([timedOut(first)])
    await jest.advanceTimersByTimeAsync(1)
    expect(chat.updates).toEqual([timedOut(first), timedOut(second)])
    jest.useRealTimers()
    await until(() => !alive(waited) && !alive(checked), 2_000)
  })

  it("replies to /login when claude is missing or exits without a link, and turns the link into Claude Code's refusal of a code", async () => {
    const chat = new FakeChat()
    const {hub, session} = await signInSession(chat)
    hub.claudeCommand = [join(root, "claude")]
    send(session, 70, "/login")
    await until(() => sentTo(chat, 20).length === 1, 2_000)
    hub.claudeCommand = [process.execPath, "-e", "process.exit(3)"]
    send(session, 71, "/login")
    await until(() => sentTo(chat, 20).length === 2, 2_000)
    const replies = chat.sent.filter(({chat: [, id]}) => id === 20)
    expect(replies.map(({messages: [{msgContent, quotedItemId}]}) => ({text: msgContent.text, quotedItemId}))).toEqual([
      {text: "❌ claude is not on the service's PATH.", quotedItemId: 70},
      {text: "❌ claude auth login ended with 3.", quotedItemId: 71},
    ])
    hub.claudeCommand = [process.execPath, "-e", fakeClaude, root]
    const link = await signIn(chat, session, 72)
    send(session, 73, `bad#${state}`)
    await until(() => chat.updates.length === 1, 2_000)
    expect(chat.updates).toEqual([{chatId: 20, itemId: link, text: "❌ That code wasn't accepted."}])
  })

  it("ends a sign-in at the service's stop", async () => {
    const chat = new FakeChat()
    const {hub, session} = await signInSession(chat)
    const link = await signIn(chat, session, 70)
    const {pid} = run()
    await hub.stop()
    expect(chat.updates.filter(({itemId}) => itemId === link)).toEqual([{chatId: 20, itemId: link, text: "⏹️ Service stopped."}])
    await until(() => !alive(pid), 2_000)
  })

  it("ends the service's stop within its wait for the last edits while claude shows no link and ignores SIGTERM", async () => {
    const chat = new FakeChat()
    const {hub, session} = await signInSession(chat)
    const pidFile = join(root, "pid")
    hub.claudeCommand = [process.execPath, "-e", `require("fs").writeFileSync(process.argv[1], String(process.pid)); process.on("SIGTERM", () => undefined); setInterval(() => undefined, 1_000)`, pidFile]
    hub.lastEditsMs = 100
    send(session, 70, "/login")
    await until(() => existsSync(pidFile), 2_000)
    await hub.stop()
    process.kill(Number(readFileSync(pidFile, "utf8")), "SIGKILL")
  })

  it.each(["claude_team", "claude_enterprise"])("links the stop line at a usage limit to the organization's usage page for an account of type %s", async organizationType => {
    const chat = new FakeChat()
    const {hub, session} = await signInSession(chat)
    writeFileSync(session.globalConfig!, JSON.stringify({oauthAccount: {emailAddress: "alice@example.com", organizationType}}))
    await hub.showSessions()
    await session.turn({id: id1, at: Date.now(), failure: {error: "rate_limit", text: "You've hit your weekly limit · resets Nov 18, 3am (UTC)", autoContinue: false, menu: false}})
    expect(sentTo(chat, 20)).toEqual(["⛔ Claude Code stopped: You've hit your weekly limit · resets Nov 18, 3am (UTC)\nSend a message after the reset, or after [more usage](https://claude.ai/admin-settings/usage) or /login."])
  })
})
