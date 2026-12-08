import {once} from "events"
import {appendFileSync, existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync} from "fs"
import {tmpdir} from "os"
import {dirname, join} from "path"
import {T} from "@simplex-chat/types"
import {api} from "simplex-chat"
import {ServiceClient} from "../../src/client"
import {defaultConfig} from "../../src/config"
import {hubFolder, readSessionFile, sessionFolder} from "../../src/files"
import {Hub} from "../../src/hub"
import {ask, sessionStart, turn} from "../../src/hook"
import {findMainGroup} from "../../src/main-group"
import {resetOwners} from "../../src/owner"
import {AttachLine, OwnerState, SessionReply, StatusReply, TitleReply} from "../../src/protocol"
import {qrCodeText} from "../../src/qr"
import {Service, productionDeps} from "../../src/service"
import {statusLine} from "../../src/status-line"
import {userContact} from "../../src/user"
import {version} from "../../src/version"
import {descendants} from "../unit/fixtures"
import {Bot, ItemCheck, callTool, captureLog, cardNumber, isActive, joinByLink, lines, person, prepareRoot, received, startBot, textStarts, until, updated} from "./helpers"
import {SmpServer, startSmpServer, startXftpServer} from "./smpServer"
import {killService, runDisplay, servicePid, spawnSession, spawnSessionStart} from "./stdio"

const one = "11111111-1111-4111-8111-111111111111"
const two = "22222222-2222-4222-8222-222222222222"
const three = "33333333-3333-4333-8333-333333333333"
const four = "44444444-4444-4444-8444-444444444444"
const five = "55555555-5555-4555-8555-555555555555"
const serviceStopped = "The SimpleX service stopped; repeat the call."

let smpServer: SmpServer
let xftpServer: SmpServer
let dir: string
let closing: (() => Promise<void>)[]

beforeAll(async () => {
  smpServer = await startSmpServer()
  xftpServer = await startXftpServer()
  dir = mkdtempSync(join(tmpdir(), "simplex-mcp-service-"))
  captureLog()
}, 120_000)

afterAll(async () => {
  jest.restoreAllMocks()
  await smpServer?.stop()
  await xftpServer?.stop()
  rmSync(dir, {recursive: true, force: true})
})

beforeEach(() => {
  closing = []
})

afterEach(async () => {
  for (const close of closing.reverse()) await close().catch(error => process.stderr.write(`cleanup: ${error}\n`))
})

type Person = {chat: api.ChatApi; user: T.User}

async function personIn(scenario: string, name: string): Promise<Person> {
  const p = await person(smpServer.address, join(dir, scenario, name), name, xftpServer.address)
  closing.push(() => p.chat.close())
  return p
}

async function botIn(scenario: string, name: string): Promise<Bot> {
  const b = await startBot(smpServer.address, join(dir, scenario, name), name, {welcomeMessage: "Welcome!"})
  closing.push(() => b.chat.close())
  return b
}

async function startService(root: string): Promise<Service> {
  const service = await Service.start({...productionDeps(root), onStopped: () => undefined}, () => defaultConfig)
  closing.push(() => service.stop())
  return service
}

async function openSession(client: ServiceClient, id: string, name: string, record?: string): Promise<SessionReply> {
  await client.request<TitleReply>("POST", "/title", {id, name, config: defaultConfig})
  return client.request<SessionReply>("POST", "/session", {id, project: "/p", config: defaultConfig, record})
}

const sessionsReply = (groupId: number, text: string): ItemCheck => inGroup(groupId, ({chatItem}) => chatItem.quotedItem !== undefined && chatItem.meta.itemText === text)

const inGroup = (groupId: number, check: ItemCheck): ItemCheck => ci => ci.chatInfo.type === "group" && ci.chatInfo.groupInfo.groupId === groupId && check(ci)

async function joinSessionGroups(owner: Person, names: string[]): Promise<Map<string, number>> {
  const groups = new Map<string, number>()
  await new Promise<void>(resolve => {
    owner.chat.on("receivedGroupInvitationViaGroup", ({groupInfo}) => {
      groups.set(groupInfo.groupProfile.displayName, groupInfo.groupId)
      if (names.every(name => groups.has(name))) resolve()
    })
  })
  for (const groupId of groups.values()) {
    const joined = owner.chat.wait("userJoinedGroup", ({groupInfo}) => groupInfo.groupId === groupId, 60_000)
    await owner.chat.apiJoinGroup(groupId)
    await joined
  }
  return groups
}

const linksOff = "SimpleX links are off in the group of this session; its owners can turn them on in the group's preferences."
const linksNotForUser = "SimpleX links are not allowed for User in the group of this session; its owners can allow them in the group's preferences."
const presetLink = "https://smp4.simplex.im/g#lrdvu2d8A1GumSmoKb2krQmtKhWXq-tyGpHuM7aMwsw"

interface LinkSession {
  alice: Person
  client: ServiceClient
  hub: Hub
  groupOne: number
  claudeGroup: number
}

async function linkSession(scenario: string): Promise<LinkSession> {
  const root = join(dir, scenario, "root")
  await prepareRoot(smpServer.address, root, xftpServer.address)
  const alice = await personIn(scenario, "Alice")
  const service = await startService(root)
  const client = ServiceClient.forRoot(root)
  await openSession(client, one, "one")
  const owner = await client.request<OwnerState>("GET", "/link")
  const invitations = joinSessionGroups(alice, ["1 · one"])
  await joinByLink(alice, owner.link!)
  const groupOne = (await invitations).get("1 · one")!
  await until(async () => (await alice.chat.apiListMembers(groupOne)).some(member => member.memberProfile.displayName === "User" && isActive(member)))
  const hub = service["hub"] as unknown as Hub
  return {alice, client, hub, groupOne, claudeGroup: hub["sessions"].get(1)!.control.groupId}
}

async function connectBot({alice, client, groupOne}: LinkSession, bot: Bot): Promise<string> {
  const card = received(alice.chat, inGroup(groupOne, textStarts("I want to connect to bot ")))
  const connecting = callTool(client, one, "connect", {target: bot.link, idle: 2})
  await alice.chat.apiSendTextMessage([T.ChatType.Group, groupOne], `/approve ${cardNumber(await card)}`)
  return (await connecting).result.chat as string
}

async function setLinks({alice, hub, groupOne, claudeGroup}: LinkSession, preference: T.RoleGroupPreference): Promise<void> {
  const info = (await alice.chat.apiListGroups(alice.user.userId)).find(({groupId}) => groupId === groupOne)!
  await alice.chat.apiUpdateGroupProfile(groupOne, {...info.groupProfile, groupPreferences: {...info.groupProfile.groupPreferences, simplexLinks: preference}})
  await until(async () => {
    const links = (await hub.chat.apiListGroups(hub.profile.userId)).find(({groupId}) => groupId === claudeGroup)?.groupProfile.groupPreferences?.simplexLinks
    return links?.enable === preference.enable && links?.role === preference.role
  })
}

test("an owner joins the Main group and each session's group, whose profile sets the Flat layout, and approves its connect, send, download and leave there; chats belong to their sessions; the owner's short description and welcome message of the Main group stay after a service restart", async () => {
  const root = join(dir, "sessions", "root")
  await prepareRoot(smpServer.address, root, xftpServer.address)
  const alice = await personIn("sessions", "Alice")
  const directory = await botIn("sessions", "Directory")
  const shop = await botIn("sessions", "Shop")
  let service = await startService(root)
  const client = ServiceClient.forRoot(root)

  expect(await openSession(client, one, "one")).toMatchObject({number: 1, displayName: "1 · one", owner: {owners: []}})
  expect(await openSession(client, two, "two")).toMatchObject({number: 2, displayName: "2 · two"})
  expect((await client.request<StatusReply>("GET", "/status")).owner).toEqual({owners: []})
  const owner = await client.request<OwnerState>("GET", "/link")
  const greeting = received(alice.chat, textStarts("I'm Claude. Each Claude Code session has its own group"))
  const invitations = joinSessionGroups(alice, ["1 · one", "2 · two"])
  const mainGroupId = await joinByLink(alice, owner.link!)
  await greeting
  const groups = await invitations
  const [groupOne, groupTwo] = [groups.get("1 · one")!, groups.get("2 · two")!]
  const layouts = new Map((await alice.chat.apiListGroups(alice.user.userId)).map(({groupId, groupProfile}) => [groupId, groupProfile.chatLayout]))
  expect([layouts.get(groupOne), layouts.get(groupTwo), layouts.has(mainGroupId), layouts.get(mainGroupId)]).toEqual([T.ChatLayout.Terminal, T.ChatLayout.Terminal, true, undefined])
  expect((await client.request<StatusReply>("GET", "/status")).owner).toEqual({owners: ["Alice"]})
  const ownerSends = (groupId: number, text: string) => alice.chat.apiSendTextMessage([T.ChatType.Group, groupId], text)
  const card = (groupId: number, text: string): Promise<T.AChatItem> => received(alice.chat, inGroup(groupId, textStarts(text)))
  const approved = async (groupId: number, cardText: string, start: () => Promise<{result: any}>, command = "approve"): Promise<{result: any}> => {
    const shown = card(groupId, cardText)
    const call = start()
    const ci = await shown
    const chat = /\/'\w+ ([@#]\d+) \d+'/.exec(ci.chatItem.meta.itemText)?.[1]
    await ownerSends(groupId, `/${command} ${chat === undefined ? "" : `${chat} `}${cardNumber(ci)}`)
    return call
  }

  const connected = await approved(groupOne, "I want to connect to bot Directory, as myself.", () => callTool(client, one, "connect", {target: directory.link, idle: 2}))
  expect(connected.result).toMatchObject({action: 1, status: "done", connected: true, type: "contact", name: "Directory"})
  const directoryChat = connected.result.chat as string
  expect(await callTool(client, two, "connect", {target: directory.link})).toMatchObject({isError: true, text: `The chat of ${directory.link} belongs to another session; an admin or owner of that session's group can give it to this session with /give.`})
  const shopped = await approved(groupTwo, "I want to connect to bot Shop, as myself.", () => callTool(client, two, "connect", {target: shop.link, idle: 2}))
  expect(shopped.result).toMatchObject({action: 1, status: "done", connected: true, name: "Shop"})
  const shopChat = shopped.result.chat as string
  const chatsOf = async (id: string): Promise<string[]> => (await callTool(client, id, "list", {})).result.chats.map(({chat}: {chat: string}) => chat)
  expect(await chatsOf(one)).toEqual([directoryChat])
  expect(await chatsOf(two)).toEqual([shopChat])

  const shownSend = card(groupOne, "I want to send a message to bot Directory:")
  const pending = callTool(client, one, "send", {chat: directoryChat, text: "trail shoes", idle: 2})
  const sendCard = await shownSend
  const notPending = received(alice.chat, inGroup(groupTwo, textStarts(`Action ${cardNumber(sendCard)} is not pending.`)))
  await ownerSends(groupTwo, `/approve ${directoryChat} ${cardNumber(sendCard)}`)
  await notPending
  await ownerSends(groupOne, `/approve ${directoryChat} ${cardNumber(sendCard)}`)
  expect((await pending).result.responses.map(({text}: {text: string}) => text)).toEqual(["result 1: trail shoes", "result 2: trail shoes"])

  const trail = await alice.chat.apiNewGroup(alice.user.userId, {displayName: "Trail", fullName: ""})
  const trailLink = await alice.chat.apiCreateGroupLink(trail.groupId, T.GroupMemberRole.Member)
  const joinedTrail = await approved(groupOne, "I want to connect to group Trail, as myself.", () => callTool(client, one, "connect", {target: trailLink, idle: 2}))
  const trailChat = joinedTrail.result.chat as string
  const notes = join(dir, "sessions", "notes.txt")
  writeFileSync(notes, "trail notes")
  await alice.chat.apiSendMessages([T.ChatType.Group, trail.groupId], [{fileSource: {filePath: notes}, msgContent: {type: "file", text: ""}, mentions: {}}])
  const [offered] = (await callTool(client, one, "receive", {chat: trailChat, wait: 30})).result.messages
  expect(offered.file).toMatchObject({name: "notes.txt", status: "offered"})
  const downloaded = await approved(groupOne, "I want to download a file from Alice in group Trail", () => callTool(client, one, "download", {chat: trailChat, item: offered.item, wait: 60}), "receive")
  expect(dirname(downloaded.result.path)).toBe(join(sessionFolder(root, one), "files", `group-${trailChat.slice(1)}`))
  expect(readFileSync(downloaded.result.path, "utf8")).toBe("trail notes")
  const left = await approved(groupOne, "I want to leave group Trail", () => callTool(client, one, "leave", {chat: trailChat}))
  expect(left.result).toMatchObject({status: "done", chat: trailChat})

  const gave = received(alice.chat, inGroup(groupOne, textStarts("Gave bot Directory")))
  await ownerSends(groupOne, `/give ${directoryChat} 2`)
  expect(lines(await gave)).toEqual([`Gave bot Directory (${directoryChat}) to session 2.`])
  expect(await chatsOf(one)).toEqual([])
  expect((await chatsOf(two)).sort()).toEqual([directoryChat, shopChat].sort())

  const mainProfile = async () => (await alice.chat.apiListGroups(alice.user.userId)).find(({groupId}) => groupId === mainGroupId)!.groupProfile
  const edited = {shortDescr: "Sessions of the team", description: "Ask Alice before you approve."}
  await alice.chat.apiUpdateGroupProfile(mainGroupId, {...(await mainProfile()), ...edited})
  const sessionsListed = received(alice.chat, sessionsReply(mainGroupId, "⚪ Not running: 2 · two, 1 · one"))
  await ownerSends(mainGroupId, "/sessions")
  await sessionsListed
  await service.stop()
  service = await startService(root)
  const listedOne = received(alice.chat, inGroup(groupOne, textStarts("No chats.")))
  await ownerSends(groupOne, "/list")
  await listedOne
  expect(await openSession(client, two, "two")).toMatchObject({number: 2, displayName: "2 · two", owner: {owners: ["Alice"]}})
  expect((await chatsOf(two)).sort()).toEqual([directoryChat, shopChat].sort())
  const sessionsListedAgain = received(alice.chat, sessionsReply(mainGroupId, "⚪ Not running: 2 · two, 1 · one"))
  await ownerSends(mainGroupId, "/sessions")
  await sessionsListedAgain
  expect(await mainProfile()).toMatchObject(edited)
}, 600_000)

test("the Main group shows a message of each running session with its state from Claude Code's record and the cards, and a summary, edited as new, and /sessions replies with the list of sessions", async () => {
  const root = join(dir, "list", "root")
  await prepareRoot(smpServer.address, root)
  const alice = await personIn("list", "Alice")
  await startService(root)
  const client = ServiceClient.forRoot(root)
  const record = join(dir, "list", "claude.json")
  writeFileSync(record, JSON.stringify({status: "busy"}))
  await openSession(client, one, "one", record)
  await openSession(client, two, "two")
  const attached: AttachLine[] = []
  const controller = new AbortController()
  closing.push(async () => controller.abort())
  client.stream("/attach", {id: one}, line => attached.push(line as AttachLine), controller.signal).catch(() => undefined)
  await until(() => attached.length === 1)
  const owner = await client.request<OwnerState>("GET", "/link")
  const invitations = joinSessionGroups(alice, ["1 · one", "2 · two"])
  const working = received(alice.chat, ({chatItem}) => chatItem.meta.itemText === "🟢 1 · one: working")
  const summarized = received(alice.chat, ({chatItem}) => chatItem.meta.itemText === "1 session 🟢")
  const mainGroupId = await joinByLink(alice, owner.link!)
  const message = await working
  const summary = await summarized
  expect(message.chatInfo).toMatchObject({type: "group", groupInfo: {groupId: mainGroupId}})
  await invitations
  const edited = (item: T.AChatItem, text: string): Promise<T.AChatItem> => updated(alice.chat, inGroup(mainGroupId, ({chatItem}) => chatItem.meta.itemId === item.chatItem.meta.itemId && chatItem.meta.itemText === text))
  const waiting = Promise.all([edited(message, "🟠 1 · one: waiting for you, 1 approval"), edited(summary, "1 session 🟠")])
  writeFileSync(record, JSON.stringify({status: "waiting", waitingFor: "permission prompt"}))
  await client.request("POST", "/permission", {id: one, requestId: "abcde", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
  await waiting
  const idle = edited(message, "🔴 1 · one: idle")
  writeFileSync(record, JSON.stringify({status: "idle"}))
  await client.request("POST", "/turn", {id: one, answer: ""})
  await idle
  const agentPosted = received(alice.chat, ({chatItem}) => chatItem.meta.itemText === "!- 🤖 Explore · find callers!\n!- 0 steps · 0:00!")
  const agentLine = edited(message, "🔴 1 · one: idle\n🤖 1 agent working")
  const agent = {role: "subagent", type: "Explore", description: "find callers", transcript: join(dir, "list", "agent-a1.jsonl")}
  await client.request("POST", "/turn", {id: one, agent: {id: "a1", agent, start: true}})
  const agentItem = await agentPosted
  expect(agentItem.chatItem.formattedText).toEqual([{format: {type: "small"}, text: "🤖 Explore · find callers"}, {text: "\n"}, {format: {type: "small"}, text: "0 steps · 0:00"}])
  await agentLine
  const agentEnded = updated(alice.chat, ({chatItem}) => chatItem.meta.itemId === agentItem.chatItem.meta.itemId && chatItem.meta.itemText.startsWith("!- 🤖 Explore · find callers · ✅ ") && chatItem.meta.itemText.endsWith("!\n!- Found 6 callers.!"))
  await client.request("POST", "/turn", {id: one, agent: {id: "a1", agent, stop: "Found 6 callers."}})
  await agentEnded
  const ended = Promise.all([edited(message, "⚪ 1 · one: stopped"), edited(summary, "1 session ⚪")])
  controller.abort()
  await ended
  const replied = received(alice.chat, sessionsReply(mainGroupId, "⚪ Not running: 2 · two, 1 · one"))
  await alice.chat.apiSendTextMessage([T.ChatType.Group, mainGroupId], "/sessions")
  await replied
}, 300_000)

test("while files and media are off in a session's group, the card of a send of an image is posted as text, the image is sent after the approval, and the card is edited as text", async () => {
  const root = join(dir, "media", "root")
  await prepareRoot(smpServer.address, root, xftpServer.address)
  const alice = await personIn("media", "Alice")
  const directory = await botIn("media", "Directory")
  const service = await startService(root)
  const client = ServiceClient.forRoot(root)
  await openSession(client, one, "one")
  const owner = await client.request<OwnerState>("GET", "/link")
  const invitations = joinSessionGroups(alice, ["1 · one"])
  await joinByLink(alice, owner.link!)
  const groupOne = (await invitations).get("1 · one")!
  const ownerSends = (text: string) => alice.chat.apiSendTextMessage([T.ChatType.Group, groupOne], text)
  const connectCard = received(alice.chat, inGroup(groupOne, textStarts("I want to connect to bot Directory, as myself.")))
  const connecting = callTool(client, one, "connect", {target: directory.link, idle: 2})
  await ownerSends(`/approve ${cardNumber(await connectCard)}`)
  const directoryChat = (await connecting).result.chat as string
  const hub = service["hub"] as unknown as Hub
  const claudeGroup = hub["sessions"].get(1)!.control.groupId
  const groupOneInfo = (await alice.chat.apiListGroups(alice.user.userId)).find(({groupId}) => groupId === groupOne)!
  await alice.chat.apiUpdateGroupProfile(groupOne, {...groupOneInfo.groupProfile, groupPreferences: {...groupOneInfo.groupProfile.groupPreferences, files: {enable: T.GroupFeatureEnabled.Off}}})
  await until(async () => (await hub.chat.apiListGroups(hub.profile.userId)).find(({groupId}) => groupId === claudeGroup)?.groupProfile.groupPreferences?.files?.enable === T.GroupFeatureEnabled.Off)
  const map = join(dir, "media", "map.gif")
  writeFileSync(map, "GIF89a")
  const sendCard = received(alice.chat, inGroup(groupOne, textStarts("I want to send a message to bot Directory:")))
  const sending = callTool(client, one, "send", {chat: directoryChat, text: "The trail map", file: map, idle: 2})
  const card = await sendCard
  expect(card.chatItem.content).toMatchObject({type: "rcvMsgContent", msgContent: {type: "text"}})
  const edited = updated(alice.chat, inGroup(groupOne, ({chatItem}) => chatItem.meta.itemId === card.chatItem.meta.itemId))
  const delivered = received(directory.chat, ({chatItem: {content}}) => content.type === "rcvMsgContent" && content.msgContent.text === "The trail map")
  await ownerSends(`/approve ${directoryChat} ${cardNumber(card)}`)
  expect((await sending).result).toMatchObject({status: "done", chat: directoryChat, responses: [expect.objectContaining({text: "result 1: The trail map"}), expect.objectContaining({text: "result 2: The trail map"})]})
  const image = (await delivered).chatItem
  expect(image.content).toMatchObject({type: "rcvMsgContent", msgContent: {type: "image", text: "The trail map"}})
  expect(image.file).toMatchObject({fileName: "map.gif", fileSize: 6})
  expect((await edited).chatItem.content).toMatchObject({type: "rcvMsgContent", msgContent: {type: "text", text: expect.stringMatching(/\nApproved by Alice\.$/)}})
}, 600_000)

test("while SimpleX links are off in a session's group, a send card with the local server's SimpleX link, which has a query, at the end of its code span is posted, and Claude posts that a terminal prompt and an answer with a SimpleX link were not posted, naming the preference, the answer's refusal in the turn's opening message", async () => {
  const root = join(dir, "links", "root")
  await prepareRoot(smpServer.address, root, xftpServer.address)
  const alice = await personIn("links", "Alice")
  const directory = await botIn("links", "Directory")
  const service = await startService(root)
  const client = ServiceClient.forRoot(root)
  await openSession(client, one, "one")
  const owner = await client.request<OwnerState>("GET", "/link")
  const invitations = joinSessionGroups(alice, ["1 · one"])
  await joinByLink(alice, owner.link!)
  const groupOne = (await invitations).get("1 · one")!
  const ownerSends = (text: string) => alice.chat.apiSendTextMessage([T.ChatType.Group, groupOne], text)
  const connectCard = received(alice.chat, inGroup(groupOne, textStarts("I want to connect to bot Directory, as myself.")))
  const connecting = callTool(client, one, "connect", {target: directory.link, idle: 2})
  await ownerSends(`/approve ${cardNumber(await connectCard)}`)
  const directoryChat = (await connecting).result.chat as string
  const hub = service["hub"] as unknown as Hub
  const claudeGroup = hub["sessions"].get(1)!.control.groupId
  const groupOneInfo = (await alice.chat.apiListGroups(alice.user.userId)).find(({groupId}) => groupId === groupOne)!
  await alice.chat.apiUpdateGroupProfile(groupOne, {...groupOneInfo.groupProfile, groupPreferences: {...groupOneInfo.groupProfile.groupPreferences, simplexLinks: {enable: T.GroupFeatureEnabled.Off}}})
  await until(async () => (await hub.chat.apiListGroups(hub.profile.userId)).find(({groupId}) => groupId === claudeGroup)?.groupProfile.groupPreferences?.simplexLinks?.enable === T.GroupFeatureEnabled.Off)

  const sendCard = received(alice.chat, inGroup(groupOne, textStarts("I want to send a message to bot Directory:")))
  const sending = callTool(client, one, "send", {chat: directoryChat, text: `Our group: ${directory.link}`, idle: 2})
  await ownerSends(`/reject ${directoryChat} ${cardNumber(await sendCard)}`)
  expect((await sending).result).toMatchObject({status: "rejected"})

  const notice = received(alice.chat, inGroup(groupOne, ({chatItem}) => chatItem.meta.itemText === `User's prompt was not posted: ${linksNotForUser}`))
  const opening = updated(alice.chat, inGroup(groupOne, ({chatItem}) => chatItem.meta.itemText.startsWith(`Claude's answer was not posted: ${linksOff}\n!- Done`)))
  await client.request("POST", "/turn", {id: one, prompt: `Open ${directory.link}`, answer: `The bot's address is ${directory.link}`})
  await Promise.all([notice, opening])
}, 600_000)

test("while SimpleX links are off in a session's group, a send with a preset server's SimpleX link under a standing approval is sent and stays done, and Claude posts that it was performed and its card was not posted", async () => {
  const session = await linkSession("standing")
  const {alice, client, groupOne} = session
  const plain = await botIn("standing", "Plain")
  const plainChat = await connectBot(session, plain)
  const approvedAll = received(alice.chat, inGroup(groupOne, textStarts("Approved for bot Plain")))
  await alice.chat.apiSendTextMessage([T.ChatType.Group, groupOne], `/approve ${plainChat} all`)
  await approvedAll
  await setLinks(session, {enable: T.GroupFeatureEnabled.Off})
  const notice = received(alice.chat, inGroup(groupOne, ({chatItem}) => chatItem.meta.itemText === `Action 2 was performed; its card was not posted: ${linksOff}`))
  const delivered = received(plain.chat, ({chatItem}) => chatItem.meta.itemText === `Our group: ${presetLink}`)
  const sent = await callTool(client, one, "send", {chat: plainChat, text: `Our group: ${presetLink}`, idle: 2})
  expect(sent.result).toMatchObject({action: 2, status: "done", chat: plainChat})
  await notice
  await delivered
}, 600_000)

test("while SimpleX links are on for admins only in a session's group, Claude's answer with a SimpleX link is posted, and for the terminal prompt with it Claude posts that SimpleX links are not allowed for User", async () => {
  const session = await linkSession("admins")
  const {alice, client, groupOne} = session
  const camp = await alice.chat.apiNewGroup(alice.user.userId, {displayName: "Camp", fullName: ""})
  const link = await alice.chat.apiCreateGroupLink(camp.groupId, T.GroupMemberRole.Member)
  await setLinks(session, {enable: T.GroupFeatureEnabled.On, role: T.GroupMemberRole.Admin})
  const fromClaude = (check: (text: string) => boolean): Promise<T.AChatItem> => received(alice.chat, inGroup(groupOne, ({chatItem}) => chatItem.chatDir.type === "groupRcv" && chatItem.chatDir.groupMember.memberProfile.displayName === "Claude" && check(chatItem.meta.itemText)))
  const answer = updated(alice.chat, inGroup(groupOne, ({chatItem}) => chatItem.meta.itemText.startsWith(`The group's address is ${link}\n!- Done`)))
  const notice = fromClaude(text => text.startsWith("User's prompt was not posted: "))
  await client.request("POST", "/turn", {id: one, prompt: `Open ${link}`, answer: `The group's address is ${link}`})
  await answer
  expect((await notice).chatItem.meta.itemText).toBe(`User's prompt was not posted: ${linksNotForUser}`)
}, 600_000)

test("while SimpleX links are off in a session's group, the connect card of a bot whose welcome has a preset server's SimpleX link and a send card with such a link are not posted: Claude posts Action N: and the preference, and both actions fail with it", async () => {
  const session = await linkSession("preset")
  const {alice, client, groupOne} = session
  const guide = await startBot(smpServer.address, join(dir, "preset", "Guide"), "Guide", {welcomeMessage: `Join ${presetLink} today`})
  closing.push(() => guide.chat.close())
  const plainChat = await connectBot(session, await botIn("preset", "Plain"))
  await setLinks(session, {enable: T.GroupFeatureEnabled.Off})
  const notice = (n: number): Promise<T.AChatItem> => received(alice.chat, inGroup(groupOne, ({chatItem}) => chatItem.meta.itemText === `Action ${n}: ${linksOff}`))

  const connectNotice = notice(2)
  expect((await callTool(client, one, "connect", {target: guide.link, idle: 2})).result).toMatchObject({action: 2, status: "failed", error: linksOff})
  await connectNotice
  const sendNotice = notice(3)
  expect((await callTool(client, one, "send", {chat: plainChat, text: `Our group: ${presetLink}`, idle: 2})).result).toMatchObject({action: 3, status: "failed", error: linksOff})
  await sendNotice
}, 600_000)

test("the hooks post a prompt typed in the terminal as User, also the session's first one whose hook starts before the transcript file is created, a task notification at a turn's start or within a running turn as Claude's one-line note, a compaction of the session as Claude's line, and the answer as Claude in the session's group, in the opening message of its turn, whose description shows the model of the first answer from the transcript; a prompt to a session without Claude Code gets Session 1 is not running., without the quote for a prompt as long as a message can be; an owner's prompt reaches an attached session, in the channel tag or raw it is not posted again, and the opening message of its turn quotes it; an owner's reply to the answer reaches the session after the quote line, with the answer's ID and sender; an owner's reaction to an answer gets Session 1 is not running., quoting the answer, before the session attaches, and reaches the attached session as its emoji after the answer's quote line, with the answer's ID as item and reply_to, the opening message of its turn quotes the reacted answer, and a removed reaction reaches no session; Claude posts the line of a tool use live at its start and finalizes it at its end, not edited; the display hook streams Claude's text into the opening message, live until the Stop hook finalizes it with a line in small print, not edited; the last message of each answer ends with that line, with the turn's usage from the transcript and the plan's usage of the status line command", async () => {
  const root = join(dir, "mirror", "root")
  await prepareRoot(smpServer.address, root)
  const alice = await personIn("mirror", "Alice")
  await startService(root)
  const client = ServiceClient.forRoot(root)
  await openSession(client, five, "five")
  const owner = await client.request<OwnerState>("GET", "/link")
  const invitations = joinSessionGroups(alice, ["1 · five"])
  await joinByLink(alice, owner.link!)
  const groupId = (await invitations).get("1 · five")!
  await until(async () => (await alice.chat.apiListMembers(groupId)).some(member => member.memberProfile.displayName === "User" && isActive(member)))
  const message = (text: string, sender: string, quoted?: number): ItemCheck =>
    inGroup(groupId, ({chatItem}) => chatItem.meta.itemText === text && chatItem.chatDir.type === "groupRcv" && chatItem.chatDir.groupMember.memberProfile.displayName === sender && chatItem.quotedItem?.itemId === quoted)
  const withEnd = (text: string, quoted?: number): ItemCheck =>
    inGroup(groupId, ({chatItem}) => chatItem.meta.itemText.startsWith(`${text}\n!- Done`) && chatItem.chatDir.type === "groupRcv" && chatItem.chatDir.groupMember.memberProfile.displayName === "Claude" && chatItem.quotedItem?.itemId === quoted)
  const machine = " · RAM [\\d.]+ [TGM]B free(❗️)? · disk [\\d.]+ [TGM]B free(❗️)?!$"
  const matches = (pattern: string): ItemCheck => inGroup(groupId, ({chatItem}) => new RegExp(pattern).test(chatItem.meta.itemText) && chatItem.chatDir.type === "groupRcv" && chatItem.chatDir.groupMember.memberProfile.displayName === "Claude")
  let hookStart = 0
  const hook = (input: object) => turn(JSON.stringify({session_id: five, ...input}), {}, client, undefined, ++hookStart)

  const transcript = join(dir, "mirror", "transcript.jsonl")
  const userEntry = (promptId: string, content: string, kind: string, extra: object = {}) => `${JSON.stringify({type: "user", promptId, origin: {kind}, ...extra, message: {role: "user", content}})}\n`
  const typed = received(alice.chat, message("Fix the build", "User"))
  const submitted = hook({hook_event_name: "UserPromptSubmit", transcript_path: transcript, prompt_id: "p1", prompt: "Fix the build"})
  await new Promise(resolve => setTimeout(resolve, 1_000))
  writeFileSync(transcript, userEntry("p1", "Fix the build", "human", {timestamp: "2026-11-13T10:00:00.000Z"}))
  expect(await submitted).toEqual({})
  await typed
  const fixed = updated(alice.chat, matches(`^Fixed\\.\\n!- Done in 2\\.0 s · 861 output tokens · 36K tokens in context${machine}`))
  const usage = {input_tokens: 3, cache_creation_input_tokens: 600, cache_read_input_tokens: 35_000, output_tokens: 861}
  appendFileSync(transcript, `${JSON.stringify({type: "assistant", timestamp: "2026-11-13T10:00:02.000Z", message: {id: "msg_1", model: "claude-opus-5", content: [{type: "text", text: "Fixed."}], usage}})}\n`)
  const described = alice.chat.wait("groupUpdated", ({toGroup}) => toGroup.groupId === groupId && toGroup.groupProfile.shortDescr === "claude-opus-5", 120_000)
  await hook({hook_event_name: "Stop", transcript_path: transcript, prompt_id: "p1", last_assistant_message: "Fixed."})
  await fixed
  expect((await described)?.toGroup.groupProfile.shortDescr).toBe("claude-opus-5")
  const notRunning = received(alice.chat, inGroup(groupId, textStarts("Session 1 is not running.")))
  const [early] = await alice.chat.apiSendTextMessage([T.ChatType.Group, groupId], "Are you there?")
  expect((await notRunning).chatItem.quotedItem?.itemId).toBe(early.chatItem.meta.itemId)
  const notRunningLong = received(alice.chat, inGroup(groupId, ({chatItem}) => chatItem.meta.itemText === "Session 1 is not running." && chatItem.quotedItem === undefined))
  let longest: T.AChatItem | undefined
  for (let length = 15_600; longest === undefined; length -= 10) {
    longest = await alice.chat.apiSendTextMessage([T.ChatType.Group, groupId], "a".repeat(length)).then(([sent]) => sent, () => undefined)
  }
  await notRunningLong
  const answered = await fixed
  const reactionNotRunning = received(alice.chat, inGroup(groupId, ({chatItem}) => chatItem.meta.itemText === "Session 1 is not running." && chatItem.quotedItem?.itemId === answered.chatItem.meta.itemId))
  await alice.chat.apiChatItemReaction(T.ChatType.Group, groupId, answered.chatItem.meta.itemId, true, {type: "emoji", emoji: "👍"})
  await reactionNotRunning

  const attached: unknown[] = []
  const controller = new AbortController()
  closing.push(async () => controller.abort())
  client.stream("/attach", {id: five}, line => attached.push(line), controller.signal).catch(() => undefined)
  await until(() => attached.length === 1)
  const [sent] = await alice.chat.apiSendTextMessage([T.ChatType.Group, groupId], "Run the tests")
  await until(() => attached.length === 2)
  const {item} = (attached[1] as {prompt: {item: number}}).prompt
  expect(attached[1]).toEqual({prompt: {text: "Run the tests", from: "Alice", item}})
  const passed = updated(alice.chat, withEnd("Tests pass."))
  await hook({hook_event_name: "UserPromptSubmit", prompt: `<channel source="plugin:simplex:simplex" from="Alice" item="${item}">\nRun the tests\n</channel>`})
  await hook({hook_event_name: "Stop", last_assistant_message: "Tests pass."})
  await passed
  const notification = '<task-notification>\n<task-id>b1</task-id>\n<status>completed</status>\n<summary>Background command "Build" completed (exit code 0)</summary>\n</task-notification>'
  const noted = received(alice.chat, message('!- ✅ Background command "Build" completed (exit code 0)!', "Claude"))
  appendFileSync(transcript, userEntry("p2", notification, "task-notification"))
  await hook({hook_event_name: "UserPromptSubmit", transcript_path: transcript, prompt_id: "p2", prompt: notification})
  await noted
  const midTurn = '<task-notification>\n<task-id>b2</task-id>\n<status>failed</status>\n<summary>Background command "Lint" failed with exit code 1</summary>\n</task-notification>'
  const midTurnNoted = received(alice.chat, message('!- ❌ Background command "Lint" failed with exit code 1!', "Claude"))
  appendFileSync(transcript, `${JSON.stringify({type: "attachment", attachment: {type: "queued_command", prompt: midTurn, origin: {kind: "task-notification"}, commandMode: "task-notification"}})}\n`)
  await hook({hook_event_name: "UserPromptSubmit", transcript_path: transcript, prompt_id: "p2", prompt: midTurn})
  await midTurnNoted
  const compacted = received(alice.chat, message("⚙️ Context summarised on request: 399K → 25K tokens", "Claude"))
  appendFileSync(transcript, `${JSON.stringify({type: "system", subtype: "compact_boundary", content: "Conversation compacted", timestamp: new Date().toISOString(), compactMetadata: {trigger: "manual", preTokens: 398_983, postTokens: 25_399}})}\n`)
  await turn(JSON.stringify({session_id: five, hook_event_name: "PostCompact", transcript_path: transcript, trigger: "manual", compact_summary: "Summary."}), {}, client, undefined, Date.now())
  await compacted
  const [lint] = await alice.chat.apiSendTextMessage([T.ChatType.Group, groupId], "Run the linter")
  await until(() => attached.length === 3)
  const linted = updated(alice.chat, withEnd("Lint passes."))
  await hook({hook_event_name: "UserPromptSubmit", prompt: "Run the linter"})
  await hook({hook_event_name: "Stop", last_assistant_message: "Lint passes."})
  await alice.chat.apiSendTextReply(await linted, "Why so fast?")
  await until(() => attached.length === 4)
  expect(attached[3]).toEqual({prompt: {text: "> Lint passes.\nWhy so fast?", from: "Alice", item: expect.any(Number), replyTo: {item: expect.any(Number), from: "Claude"}}})
  const testsPass = await passed
  const react = (emoji: string, add = true) => alice.chat.apiChatItemReaction(T.ChatType.Group, groupId, testsPass.chatItem.meta.itemId, add, {type: "emoji", emoji})
  await react("👍")
  await until(() => attached.length === 5)
  const reacted = (attached[4] as {prompt: {item: number}}).prompt.item
  expect(attached[4]).toEqual({prompt: {text: "> Tests pass.\n👍", from: "Alice", item: reacted, replyTo: {item: reacted, from: "Claude"}}})
  const thanked = updated(alice.chat, withEnd("Thanks.", testsPass.chatItem.meta.itemId))
  await hook({hook_event_name: "UserPromptSubmit", prompt: `<channel source="plugin:simplex:simplex" from="Alice" item="${reacted}" reply_to="${reacted}" reply_to_from="Claude">\n> Tests pass.\n👍\n</channel>`})
  await hook({hook_event_name: "Stop", last_assistant_message: "Thanks."})
  await thanked
  await react("👍", false)
  await react("🚀")
  await until(() => attached.length === 6)
  expect((attached[5] as {prompt: {text: string}}).prompt.text).toBe("> Tests pass.\n🚀")
  const lintItem = (attached[2] as {prompt: {item: number}}).prompt.item
  await alice.chat.apiUpdateChatItem(T.ChatType.Group, groupId, lint.chatItem.meta.itemId, {type: "text", text: "Run the linter twice"})
  await until(() => attached.length === 7)
  expect(attached[6]).toEqual({prompt: {text: "Run the linter twice", from: "Alice", item: lintItem, edited: true}})
  const [live] = await alice.chat.apiSendMessages([T.ChatType.Group, groupId], [{msgContent: {type: "text", text: "Run"}, mentions: {}}], true)
  await alice.chat.apiUpdateChatItem(T.ChatType.Group, groupId, live.chatItem.meta.itemId, {type: "text", text: "Run the"}, true)
  await alice.chat.apiUpdateChatItem(T.ChatType.Group, groupId, live.chatItem.meta.itemId, {type: "text", text: "Run the build"}, false)
  await until(() => attached.length === 8)
  expect(attached[7]).toEqual({prompt: {text: "Run the build", from: "Alice", item: expect.any(Number)}})
  const bash ={tool_name: "Bash", tool_input: {command: "npm test", description: "Run the tests"}, tool_use_id: "toolu_1"}
  const started = received(alice.chat, message("!- 💻 Run the tests!", "Claude"))
  await hook({hook_event_name: "PreToolUse", cwd: "/p", ...bash})
  expect((await started).chatItem.meta.itemLive).toBe(true)
  const ended = updated(alice.chat, inGroup(groupId, ({chatItem}) => chatItem.meta.itemText === "!- 💻 Run the tests 2.0 s!"))
  await hook({hook_event_name: "PostToolUse", cwd: "/p", ...bash, tool_response: {stdout: "ok"}, duration_ms: 2018})
  const {meta: finalized} = (await ended).chatItem
  expect([finalized.itemLive, finalized.itemEdited]).toEqual([false, false])

  await alice.chat.apiSendTextMessage([T.ChatType.Group, groupId], "Summarize")
  await until(() => attached.length === 9)
  const opened = received(alice.chat, message("", "Claude"))
  await hook({hook_event_name: "UserPromptSubmit", prompt: "Summarize"})
  expect((await opened).chatItem.meta.itemLive).toBe(true)
  const display = (index: number, final: boolean, delta: string) => runDisplay({SIMPLEX_MCP_HOME: root}, {session_id: five, hook_event_name: "MessageDisplay", turn_id: "t1", message_id: "m1", index, final, delta})
  const streamed = updated(alice.chat, inGroup(groupId, ({chatItem}) => chatItem.meta.itemText === "Summary:\n"))
  expect(await display(0, false, "Summary:\n")).toBe("{}\n")
  expect((await streamed).chatItem.meta.itemLive).toBe(true)
  const summarized = updated(alice.chat, inGroup(groupId, ({chatItem}) => chatItem.meta.itemText === "Summary:\nAll green."))
  expect(await display(1, true, "All green.")).toBe("{}\n")
  expect((await summarized).chatItem.meta.itemLive).toBe(true)
  const resetsAt = Date.now() / 1_000 + 3_600
  await statusLine(JSON.stringify({session_id: five, model: {display_name: "Opus 5"}, rate_limits: {five_hour: {used_percentage: 34.7, resets_at: resetsAt}, seven_day: {used_percentage: 61, resets_at: resetsAt}}}), () => undefined, {SIMPLEX_MCP_HOME: root})
  const endLine = updated(alice.chat, matches(`^Summary:\\nAll green\\.\\n!- Done in .* · 5 h: 34% · week: 61%${machine}`))
  await turn(JSON.stringify({session_id: five, hook_event_name: "Stop", last_assistant_message: "Summary:\nAll green."}), {}, client, undefined, Date.now())
  const {meta: summary} = (await endLine).chatItem
  expect([summary.itemLive, summary.itemEdited]).toEqual([false, false])
  const {chatItems} = await alice.chat.apiGetChat(T.ChatType.Group, groupId, 50)
  expect(chatItems.filter(({meta}) => meta.itemText.startsWith("Summary:\nAll green."))).toHaveLength(1)
  const fromUser = chatItems.filter(({chatDir, content}) => chatDir.type === "groupRcv" && chatDir.groupMember.memberProfile.displayName === "User" && content.type === "rcvMsgContent")
  expect(fromUser.map(({meta}) => meta.itemText)).toEqual(["Fix the build"])

  const found = await callTool(client, five, "search", {text: "run the TESTS"})
  expect(found.result.messages.map(({from, text}: {from: string; text: string}) => [from, text])).toEqual([["Alice", "Run the tests"], ["Claude", "!- 💻 Run the tests 2.0 s!"]])
  const here = received(alice.chat, message("Here.", "Claude", sent.chatItem.meta.itemId))
  expect((await callTool(client, five, "reply", {text: "Here.", reply_to: found.result.messages[0].item})).result).toEqual({item: expect.any(Number)})
  await here
}, 600_000)

test("an owner's /goal gets Claude's ✅ reaction and reaches the attached session, the answer of its turn is followed by ↻ goal reminder quoting the /goal message and by the reminder to the session in reply to it, and /goal clear while reactions are off gets ✅ Goal cleared", async () => {
  const root = join(dir, "goal", "root")
  await prepareRoot(smpServer.address, root)
  const alice = await personIn("goal", "Alice")
  const service = await startService(root)
  const client = ServiceClient.forRoot(root)
  await openSession(client, one, "one")
  const attached: AttachLine[] = []
  const controller = new AbortController()
  closing.push(async () => controller.abort())
  client.stream("/attach", {id: one}, line => attached.push(line as AttachLine), controller.signal).catch(() => undefined)
  await until(() => attached.length === 1)
  const owner = await client.request<OwnerState>("GET", "/link")
  const invitations = joinSessionGroups(alice, ["1 · one"])
  await joinByLink(alice, owner.link!)
  const groupId = (await invitations).get("1 · one")!
  const confirmed = alice.chat.wait("chatItemReaction", ({added, reaction: {chatReaction}}) => added && chatReaction.reaction.type === "emoji" && chatReaction.reaction.emoji === "✅", 60_000)
  const [goal] = await alice.chat.apiSendTextMessage([T.ChatType.Group, groupId], "/goal Fix the build")
  expect((await confirmed)?.reaction.chatReaction.chatItem.meta.itemId).toBe(goal.chatItem.meta.itemId)
  await until(() => attached.some(({prompt}) => prompt?.text === "/goal Fix the build"))
  const {item} = attached.find(({prompt}) => prompt?.text === "/goal Fix the build")!.prompt!
  let hookStart = Date.now()
  const hook = (input: object) => turn(JSON.stringify({session_id: one, ...input}), {}, client, undefined, ++hookStart)
  const reminded = received(alice.chat, inGroup(groupId, ({chatItem}) => chatItem.meta.itemText === "!- ↻ goal reminder!" && chatItem.quotedItem?.itemId === goal.chatItem.meta.itemId))
  await hook({hook_event_name: "UserPromptSubmit", prompt: `<channel source="plugin:simplex:simplex" from="Alice" item="${item}">\n/goal Fix the build\n</channel>`})
  await hook({hook_event_name: "Stop", last_assistant_message: "Step 1 done."})
  await reminded
  await until(() => attached.some(({prompt}) => prompt?.from === "Claude"))
  expect(attached.find(({prompt}) => prompt?.from === "Claude")).toEqual({prompt: {text: "> /goal Fix the build\nContinue working on the goal in the quoted message. If it is done, if you cannot continue until a member answers, or if it cannot be done, call the `goal` tool.", from: "Claude", item: expect.any(Number), replyTo: {item, from: "Alice"}}})
  const hub = service["hub"] as unknown as Hub
  const claudeGroup = hub["sessions"].get(1)!.control.groupId
  const info = (await alice.chat.apiListGroups(alice.user.userId)).find(group => group.groupId === groupId)!
  await alice.chat.apiUpdateGroupProfile(groupId, {...info.groupProfile, groupPreferences: {...info.groupProfile.groupPreferences, reactions: {enable: T.GroupFeatureEnabled.Off}}})
  await until(async () => (await hub.chat.apiListGroups(hub.profile.userId)).find(group => group.groupId === claudeGroup)?.groupProfile.groupPreferences?.reactions?.enable === T.GroupFeatureEnabled.Off)
  const cleared = received(alice.chat, inGroup(groupId, ({chatItem}) => chatItem.meta.itemText === "!- ✅ Goal cleared!"))
  const [clear] = await alice.chat.apiSendTextMessage([T.ChatType.Group, groupId], "/goal clear")
  expect((await cleared).chatItem.quotedItem?.itemId).toBe(clear.chatItem.meta.itemId)
}, 600_000)

test("an owner's message that starts with @NAME of a teammate reaches the attached session with the teammate's name in to, and the plugin replies forwarded to @NAME, quoting it; a misspelt name reaches the session without to", async () => {
  const root = join(dir, "agents", "root")
  await prepareRoot(smpServer.address, root)
  const alice = await personIn("agents", "Alice")
  await startService(root)
  const client = ServiceClient.forRoot(root)
  await openSession(client, one, "one")
  const attached: AttachLine[] = []
  const controller = new AbortController()
  closing.push(async () => controller.abort())
  client.stream("/attach", {id: one}, line => attached.push(line as AttachLine), controller.signal).catch(() => undefined)
  await until(() => attached.length === 1)
  const owner = await client.request<OwnerState>("GET", "/link")
  const invitations = joinSessionGroups(alice, ["1 · one"])
  await joinByLink(alice, owner.link!)
  const groupId = (await invitations).get("1 · one")!
  await client.request("POST", "/turn", {id: one, agent: {id: "t1", agent: {role: "teammate", name: "reviewer", description: "Review the diff", transcript: join(root, "agent-t1.jsonl")}, start: true}})
  const forwarded = received(alice.chat, inGroup(groupId, ({chatItem}) => chatItem.meta.itemText === "!- forwarded to @reviewer!"))
  const [addressed] = await alice.chat.apiSendTextMessage([T.ChatType.Group, groupId], "@reviewer explain xyz")
  expect((await forwarded).chatItem.quotedItem?.itemId).toBe(addressed.chatItem.meta.itemId)
  const prompted = (text: string) => attached.find(({prompt}) => prompt?.text === text)?.prompt
  await until(() => prompted("@reviewer explain xyz") !== undefined)
  expect(prompted("@reviewer explain xyz")?.to).toEqual(["reviewer"])
  await alice.chat.apiSendTextMessage([T.ChatType.Group, groupId], "@reviwer what about Android?")
  await until(() => prompted("@reviwer what about Android?") !== undefined)
  expect(prompted("@reviwer what about Android?")).toEqual({text: "@reviwer what about Android?", from: "Alice", item: expect.any(Number)})
}, 600_000)

test("a session keeps its group for hooks with a new ID from its process, relays tool use to its owners, who approve Bash for the rest of the session, owns a contact and a group that accept after connect returned, asks for mode host, and gets a prompt sent before it attached again after a service start", async () => {
  const root = join(dir, "channel", "root")
  await prepareRoot(smpServer.address, root)
  const alice = await personIn("channel", "Alice")
  const bob = await personIn("channel", "Bob")
  const service = await startService(root)
  const client = ServiceClient.forRoot(root)
  const pid = 4242
  const env = {CLAUDE_PID: String(pid), SIMPLEX_MCP_HOME: root}
  await client.request<TitleReply>("POST", "/title", {id: one, pid, name: "one", config: defaultConfig})
  await client.request<SessionReply>("POST", "/session", {id: one, pid, project: "/p", config: defaultConfig})
  const attached: AttachLine[] = []
  const controller = new AbortController()
  closing.push(async () => controller.abort())
  client.stream("/attach", {id: one, pid}, line => attached.push(line as AttachLine), controller.signal).catch(() => undefined)
  await until(() => attached.length === 1)
  const owner = await client.request<OwnerState>("GET", "/link")
  const invitations = joinSessionGroups(alice, ["1 · one"])
  await joinByLink(alice, owner.link!)
  const groupId = (await invitations).get("1 · one")!
  const card = (text: string): Promise<T.AChatItem> => received(alice.chat, inGroup(groupId, textStarts(text)))
  const ownerSends = (text: string) => alice.chat.apiSendTextMessage([T.ChatType.Group, groupId], text)

  expect(await sessionStart(JSON.stringify({session_id: two, cwd: "/p", source: "clear"}), env, {client, nodeVersion: process.versions.node})).toEqual({})
  const cleared = received(alice.chat, inGroup(groupId, ({chatItem}) => chatItem.meta.itemText.startsWith("Cleared.\n!- Done") && chatItem.chatDir.type === "groupRcv" && chatItem.chatDir.groupMember.memberProfile.displayName === "Claude"))
  await turn(JSON.stringify({session_id: two, hook_event_name: "Stop", last_assistant_message: "Cleared."}), env, client)
  await cleared
  expect((await client.request<StatusReply>("GET", "/status")).sessions).toEqual([{number: 1, name: "1 · one", attached: 1}])

  const toolUse = card("I want to use `Bash`: `Run shell command`")
  await client.request("POST", "/permission", {id: one, requestId: "abcde", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
  await ownerSends(`/approve ${cardNumber(await toolUse)}`)
  await until(() => attached.some(({permission}) => permission !== undefined))
  expect(attached.filter(({permission}) => permission !== undefined)).toEqual([{permission: {requestId: "abcde", behavior: "allow"}}])
  const toolUseAll = card("I want to use `Bash`: `Run shell command`")
  const approvedAll = card("Approved `Bash` for the rest of this session by Alice. /'revoke Bash'")
  await client.request("POST", "/permission", {id: one, requestId: "fghij", toolName: "Bash", description: "Run shell command", inputPreview: "pwd"})
  await ownerSends(`/approve ${cardNumber(await toolUseAll)} all`)
  await approvedAll
  await until(() => attached.some(({permission}) => permission?.requestId === "fghij"))
  expect(attached.filter(({tools}) => tools !== undefined)).toEqual([{tools: [{tool: "Bash", approvedBy: "Alice"}]}])

  const relayed = card("I want to use `Edit`: `Edit a file`")
  await client.request("POST", "/permission", {id: one, requestId: "kmnop", toolName: "Edit", description: "Edit a file", inputPreview: "a.txt"})
  expect(await ask(JSON.stringify({session_id: one, tool_name: "Edit", tool_input: {file_path: "a.txt"}}), env, client)).toBeUndefined()
  await ownerSends(`/approve ${cardNumber(await relayed)}`)
  await until(() => attached.some(({permission}) => permission?.requestId === "kmnop"))
  const subagentCard = card("Subagent `reviewer` asks to use `Write`: `Write the notes`")
  const asked = ask(JSON.stringify({session_id: one, tool_name: "Write", tool_input: {file_path: "notes.md", content: "x", description: "Write the notes"}, agent_id: "a1", agent_type: "reviewer"}), env, client)
  await ownerSends(`/approve ${cardNumber(await subagentCard)}`)
  expect(await asked).toEqual({hookSpecificOutput: {hookEventName: "PermissionRequest", decision: {behavior: "allow"}}})

  const address = await bob.chat.apiCreateUserAddress(bob.user.userId)
  const requested = bob.chat.wait("receivedContactRequest", 60_000)
  const connectCard = card("I want to connect to")
  const connecting = callTool(client, one, "connect", {target: address.connShortLink ?? address.connFullLink, wait: 0})
  await ownerSends(`/approve ${cardNumber(await connectCard)}`)
  expect((await connecting).result).toMatchObject({status: "done", connected: false})
  await bob.chat.apiAcceptContactRequest((await requested)!.contactRequest.contactRequestId)
  await until(async () => (await callTool(client, one, "list", {})).result.chats.some(({name, connected}: {name: string; connected: boolean}) => name === "Bob" && connected))
  const team = await bob.chat.apiNewGroup(bob.user.userId, {displayName: "Team", fullName: ""})
  const teamLink = await bob.chat.apiCreateGroupLink(team.groupId, T.GroupMemberRole.Member)
  const groupCard = card("I want to connect to group Team")
  const joining = callTool(client, one, "connect", {target: teamLink, wait: 0})
  await ownerSends(`/approve ${cardNumber(await groupCard)}`)
  expect((await joining).result).toMatchObject({status: "done", connected: false})
  await until(async () => (await callTool(client, one, "list", {})).result.chats.some(({name, connected}: {name: string; connected: boolean}) => name === "Team" && connected))

  const modeCard = card("I want to run in mode host")
  await client.request("POST", "/session", {id: one, pid, project: "/p", config: {...defaultConfig, approve: "host"}})
  const hostMode = updated(alice.chat, inGroup(groupId, textStarts("I run in mode host")))
  await ownerSends(`/approve ${cardNumber(await modeCard)}`)
  await hostMode
  expect(readSessionFile(sessionFolder(root, one))).not.toHaveProperty("mode")

  controller.abort()
  await service.stop()
  await startService(root)
  await ownerSends("Still there?")
  await new Promise(resolve => setTimeout(resolve, 5_000))
  const reattached: AttachLine[] = []
  const reattach = new AbortController()
  closing.push(async () => reattach.abort())
  client.stream("/attach", {id: one}, line => reattached.push(line as AttachLine), reattach.signal).catch(() => undefined)
  await until(() => reattached.some(({prompt}) => prompt?.text === "Still there?"))
  const {chatItems} = await alice.chat.apiGetChat(T.ChatType.Group, groupId, 20)
  expect(chatItems.map(({meta}) => meta.itemText)).not.toContain("Session 1 is not running.")
}, 600_000)

test("a member of the Main group joins a session's group by /join as admin, prompts and approves there, also after removal from the Main group, and gets Unknown command. for //compact, which reaches no session; a member added to the group by link as member prompts, and the plugin refuses its / commands, /pending and /!ls, with one reply; Claude posts each member's rights at the join and at a role change, after which the member approves; files of reply reach the group at once, the group's preference for files makes the core refuse them, and a change of the model keeps that preference; a reset of the owners while Alice is an owner replaces the Main group at once and shows the new link only in a terminal, and both members keep their roles in the session's group, where they still prompt and approve; a reaction of Bob reaches the session, and a reaction of Carol as an observer does not", async () => {
  const root = join(dir, "trust", "root")
  await prepareRoot(smpServer.address, root, xftpServer.address)
  const alice = await personIn("trust", "Alice")
  const bob = await personIn("trust", "Bob")
  const carol = await personIn("trust", "Carol")
  await startService(root)
  const client = ServiceClient.forRoot(root)
  await openSession(client, one, "one")
  const attached: AttachLine[] = []
  const controller = new AbortController()
  closing.push(async () => controller.abort())
  client.stream("/attach", {id: one}, line => attached.push(line as AttachLine), controller.signal).catch(() => undefined)
  await until(() => attached.length === 1)
  const owner = await client.request<OwnerState>("GET", "/link")
  const aliceInvited = joinSessionGroups(alice, ["1 · one"])
  const mainGroupId = await joinByLink(alice, owner.link!)
  const groupOne = (await aliceInvited).get("1 · one")!
  await until(async () => (await alice.chat.apiListMembers(groupOne)).some(member => member.memberProfile.displayName === "User" && isActive(member)))
  const bobInMain = received(alice.chat, inGroup(mainGroupId, ({chatItem}) => chatItem.meta.itemText === "Bob joined. They can join the group of any Claude Code session here, prompt Claude and approve its actions."))
  const bobConnected = bob.chat.wait("connectedToGroupMember", ({member}) => member.memberProfile.displayName === "Claude", 60_000)
  const bobMain = await joinByLink(bob, await alice.chat.apiCreateGroupLink(mainGroupId, T.GroupMemberRole.Member))
  expect(await bobConnected).toBeDefined()
  await bobInMain
  const bobMainInfo = (await bob.chat.apiListGroups(bob.user.userId)).find(({groupId}) => groupId === bobMain)!
  expect(bobMainInfo.groupProfile).toMatchObject({shortDescr: "Everyone in this group can join the groups of your Claude Code sessions, prompt Claude and approve what it does.", description: "Everyone in this group can join the groups of your Claude Code sessions, prompt Claude and approve what it does. Invite only people you trust with that."})
  const bobInvited = joinSessionGroups(bob, ["1 · one"])
  const adminRights = "can send prompts to Claude and the group's commands, and approve tool use."
  const bobInOne = received(alice.chat, inGroup(groupOne, textStarts(`Bob is an admin and ${adminRights} You can change role to observer to stop it: /'observer #`)))
  await bob.chat.apiSendTextMessage([T.ChatType.Group, bobMain], "/join 1")
  const bobGroupOne = (await bobInvited).get("1 · one")!
  await bobInOne
  expect((await alice.chat.apiListMembers(groupOne)).find(({memberProfile}) => memberProfile.displayName === "Bob")?.memberRole).toBe(T.GroupMemberRole.Admin)
  const bobSends = (text: string) => bob.chat.apiSendTextMessage([T.ChatType.Group, bobGroupOne], text)
  const bobSees = (text: string): Promise<T.AChatItem> => received(bob.chat, inGroup(bobGroupOne, textStarts(text)))
  const aliceSends = (text: string) => alice.chat.apiSendTextMessage([T.ChatType.Group, groupOne], text)
  const aliceSees = (text: string): Promise<T.AChatItem> => received(alice.chat, inGroup(groupOne, textStarts(text)))
  await bobSends("Fix the build")
  await until(() => attached.some(({prompt}) => prompt?.text === "Fix the build" && prompt.from === "Bob"))
  const toolUse = bobSees("I want to use `Bash`")
  await client.request("POST", "/permission", {id: one, requestId: "abcde", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
  await bobSends(`/approve ${cardNumber(await toolUse)}`)
  await until(() => attached.some(({permission}) => permission?.behavior === "allow"))
  const unknown = received(bob.chat, inGroup(bobGroupOne, ({chatItem}) => chatItem.meta.itemText === "Unknown command." && chatItem.quotedItem?.content.text === "//compact"))
  await bobSends("//compact")
  await unknown

  const carolInOne = received(alice.chat, inGroup(groupOne, textStarts("Carol is a member and can send prompts to Claude; the group's commands and approvals need the role admin or owner. You can change role to observer to stop it: /'observer #")))
  const carolGroupOne = await joinByLink(carol, await alice.chat.apiCreateGroupLink(groupOne, T.GroupMemberRole.Member))
  const [, makeCarolObserver] = /\/'(observer #\d+ \d+)'$/.exec((await carolInOne).chatItem.meta.itemText)!
  await carol.chat.apiSendTextMessage([T.ChatType.Group, carolGroupOne], "Write the docs")
  for (const command of ["/pending", "/!ls"]) {
    const refused = received(carol.chat, inGroup(carolGroupOne, ({chatItem}) => chatItem.meta.itemText === "Only admins and owners of this group can send / commands." && chatItem.quotedItem?.content.text === command))
    await carol.chat.apiSendTextMessage([T.ChatType.Group, carolGroupOne], command)
    await refused
  }
  await until(() => attached.some(({prompt}) => prompt?.text === "Write the docs" && prompt.from === "Carol"))
  expect(attached.some(({prompt}) => prompt?.from === "Carol" && prompt.text !== "Write the docs")).toBe(false)
  const notes = join(dir, "trust", "notes.txt")
  writeFileSync(notes, "trail notes")
  const delivered = received(carol.chat, inGroup(carolGroupOne, ({chatItem}) => chatItem.file?.fileName === "notes.txt"))
  expect((await callTool(client, one, "reply", {file: notes, text: "Trail notes"})).result).toEqual({item: expect.any(Number)})
  await delivered
  const groupOneInfo = (await alice.chat.apiListGroups(alice.user.userId)).find(({groupId}) => groupId === groupOne)!
  await alice.chat.apiUpdateGroupProfile(groupOne, {...groupOneInfo.groupProfile, groupPreferences: {...groupOneInfo.groupProfile.groupPreferences, files: {enable: T.GroupFeatureEnabled.Off}}})
  let refused: {isError?: boolean; text: string} | undefined
  await until(async () => (refused = await callTool(client, one, "reply", {file: notes})).isError === true)
  expect(refused!.text).toBe("Files and media are off in the group of this session; its owners can turn them on in the group's preferences.")

  const bobInAlice = (await alice.chat.apiListMembers(mainGroupId)).find(({memberProfile}) => memberProfile.displayName === "Bob")!
  const bobRemoved = bob.chat.wait("deletedMemberUser", ({groupInfo}) => groupInfo.groupId === bobMain, 60_000)
  await alice.chat.apiRemoveMembers(mainGroupId, [bobInAlice.groupMemberId])
  expect(await bobRemoved).toBeDefined()
  const sessionsListed = received(alice.chat, sessionsReply(mainGroupId, "▶️ 1 · one: running"))
  await alice.chat.apiSendTextMessage([T.ChatType.Group, mainGroupId], "/sessions")
  await sessionsListed
  await bobSends("Run the tests")
  await until(() => attached.some(({prompt}) => prompt?.text === "Run the tests" && prompt.from === "Bob"))
  expect(attached.flatMap(({prompt}) => (prompt?.from === "Bob" ? [prompt.text] : []))).toEqual(["Fix the build", "Run the tests"])
  const posted = async (groupId: number, start: string) => (await alice.chat.apiGetChat(T.ChatType.Group, groupId, 200)).chatItems.filter(({meta}) => meta.itemText.startsWith(start)).length
  expect(await Promise.all([posted(mainGroupId, "Alice joined. "), posted(mainGroupId, "Bob joined. ")])).toEqual([1, 1])
  expect(await Promise.all(["Alice is an owner and ", "Bob is an admin and ", "Carol is a member and "].map(start => posted(groupOne, start)))).toEqual([1, 1, 1])
  const carolAdmin = aliceSees(`Carol is an admin and ${adminRights} You can change role to observer to stop it: /'${makeCarolObserver}'`)
  const carolInAlice = (await alice.chat.apiListMembers(groupOne)).find(({memberProfile}) => memberProfile.displayName === "Carol")!
  await alice.chat.apiSetMembersRole(groupOne, [carolInAlice.groupMemberId], T.GroupMemberRole.Admin)
  await carolAdmin
  const carolApproves = received(carol.chat, inGroup(carolGroupOne, textStarts("No pending actions.")))
  await carol.chat.apiSendTextMessage([T.ChatType.Group, carolGroupOne], "/pending")
  await carolApproves
  const carolObserver = aliceSees("Carol is an observer and can't send messages.")
  await aliceSends(`/${makeCarolObserver}`)
  await carolObserver
  await until(async () => (await carol.chat.apiListGroups(carol.user.userId)).find(({groupId}) => groupId === carolGroupOne)?.membership.memberRole === T.GroupMemberRole.Observer)
  await expect(carol.chat.apiSendTextMessage([T.ChatType.Group, carolGroupOne], "Delete the docs")).rejects.toThrow()
  const carolReacted = alice.chat.wait("chatItemReaction", ({added, reaction: {chatReaction}}) => added && chatReaction.chatDir.type === "groupRcv" && chatReaction.chatDir.groupMember.memberProfile.displayName === "Carol", 60_000)
  await carol.chat.apiChatItemReaction(T.ChatType.Group, carolGroupOne, (await delivered).chatItem.meta.itemId, true, {type: "emoji", emoji: "👎"})
  expect(await carolReacted).toBeDefined()
  await bob.chat.apiChatItemReaction(T.ChatType.Group, bobGroupOne, (await toolUse).chatItem.meta.itemId, true, {type: "emoji", emoji: "👍"})
  await until(() => attached.some(({prompt}) => prompt?.from === "Bob" && prompt.text.endsWith("\n👍")))
  expect((await alice.chat.apiListMembers(groupOne)).find(({memberProfile}) => memberProfile.displayName === "Bob")).toMatchObject({memberStatus: expect.stringMatching(/^(connected|complete)$/)})
  const described = alice.chat.wait("groupUpdated", ({toGroup}) => toGroup.groupId === groupOne && toGroup.groupProfile.shortDescr === "claude-opus-5", 120_000)
  await turn(JSON.stringify({session_id: one, hook_event_name: "PostModelSwitch", to_model: "claude-opus-5"}), {}, client)
  expect((await described)?.toGroup.groupProfile.groupPreferences?.files?.enable).toBe(T.GroupFeatureEnabled.Off)

  const mainDeleted = alice.chat.wait("groupDeleted", ({groupInfo}) => groupInfo.groupId === mainGroupId, 60_000)
  expect(await resetOwners({SIMPLEX_MCP_HOME: root}, false)).toBe(`"Claude Control" was replaced. Run npx -y @simplex-chat/mcp@${version} link in a terminal to see the link to the new one.`)
  expect(await mainDeleted).toBeDefined()
  const replaced = await client.request<OwnerState>("GET", "/link")
  expect(replaced).toEqual({owners: [], link: expect.any(String)})
  const inTerminal = await resetOwners({SIMPLEX_MCP_HOME: root}, true)
  const {link} = await client.request<OwnerState>("GET", "/link")
  expect(link).not.toBe(replaced.link)
  expect(inTerminal).toBe(`"Claude Control" was replaced. Join the new one in the SimpleX app. The link works once:\n${qrCodeText(link!, "small")}\n${link}`)
  await alice.chat.apiSendTextMessage([T.ChatType.Group, groupOne], "Deploy")
  await bobSends("Tag the release")
  await until(() => attached.some(({prompt}) => prompt?.text === "Deploy" && prompt.from === "Alice") && attached.some(({prompt}) => prompt?.text === "Tag the release" && prompt.from === "Bob"))
  expect(attached.some(({prompt}) => prompt?.from === "Carol" && prompt.text.endsWith("\n👎"))).toBe(false)
  for (const [p, groupId] of [[alice, groupOne], [bob, bobGroupOne]] as const) {
    const pending = received(p.chat, inGroup(groupId, textStarts("No pending actions.")))
    await p.chat.apiSendTextMessage([T.ChatType.Group, groupId], "/pending")
    await pending
  }
  expect((await alice.chat.apiListMembers(groupOne)).filter(({memberProfile}) => memberProfile.displayName === "Bob").map(({memberStatus, memberRole}) => [memberStatus, memberRole])).toEqual([[expect.stringMatching(/^(connected|complete)$/), T.GroupMemberRole.Admin]])
  expect((await alice.chat.apiListGroups(alice.user.userId)).find(({groupId}) => groupId === groupOne)?.membership.memberRole).toBe(T.GroupMemberRole.Owner)
}, 600_000)

test("/observer ends the standing approvals of the member it makes an observer, of a chat and of a tool, and answers that a member who has not joined yet is no member", async () => {
  const root = join(dir, "observer", "root")
  await prepareRoot(smpServer.address, root)
  const alice = await personIn("observer", "Alice")
  const bob = await personIn("observer", "Bob")
  const dave = await personIn("observer", "Dave")
  const directory = await botIn("observer", "Directory")
  const service = await startService(root)
  const client = ServiceClient.forRoot(root)
  await openSession(client, one, "one")
  const attached: AttachLine[] = []
  const controller = new AbortController()
  closing.push(async () => controller.abort())
  client.stream("/attach", {id: one}, line => attached.push(line as AttachLine), controller.signal).catch(() => undefined)
  await until(() => attached.length === 1)
  const owner = await client.request<OwnerState>("GET", "/link")
  const aliceInvited = joinSessionGroups(alice, ["1 · one"])
  const mainGroupId = await joinByLink(alice, owner.link!)
  const groupOne = (await aliceInvited).get("1 · one")!
  const aliceSees = (text: string): Promise<T.AChatItem> => received(alice.chat, inGroup(groupOne, textStarts(text)))
  const aliceSends = (text: string) => alice.chat.apiSendTextMessage([T.ChatType.Group, groupOne], text)
  const mainLink = await alice.chat.apiCreateGroupLink(mainGroupId, T.GroupMemberRole.Member)

  const bobConnected = bob.chat.wait("connectedToGroupMember", ({member}) => member.memberProfile.displayName === "Claude", 60_000)
  const bobMain = await joinByLink(bob, mainLink)
  await bobConnected
  const bobInvited = joinSessionGroups(bob, ["1 · one"])
  const bobRights = aliceSees("Bob is an admin and ")
  await bob.chat.apiSendTextMessage([T.ChatType.Group, bobMain], "/join 1")
  const bobGroupOne = (await bobInvited).get("1 · one")!
  const [, makeBobObserver] = /\/'(observer #\d+ \d+)'$/.exec((await bobRights).chatItem.meta.itemText)!

  const connectCard = aliceSees("I want to connect to bot Directory")
  const connecting = callTool(client, one, "connect", {target: directory.link, idle: 2})
  await aliceSends(`/approve ${cardNumber(await connectCard)}`)
  const chat = (await connecting).result.chat as string
  const approved = received(bob.chat, inGroup(bobGroupOne, textStarts("Approved for bot Directory")))
  await bob.chat.apiSendTextMessage([T.ChatType.Group, bobGroupOne], `/approve ${chat} all`)
  await approved
  const listed = async (): Promise<string> => {
    const shown = aliceSees(`${chat}  `)
    await aliceSends("/list")
    return (await shown).chatItem.meta.itemText
  }
  const toolUse = received(bob.chat, inGroup(bobGroupOne, textStarts("I want to use `Bash`")))
  await client.request("POST", "/permission", {id: one, requestId: "abcde", toolName: "Bash", description: "Run shell command", inputPreview: "ls"})
  const bashApproved = received(bob.chat, inGroup(bobGroupOne, textStarts("Approved `Bash` for the rest of this session by Bob.")))
  await bob.chat.apiSendTextMessage([T.ChatType.Group, bobGroupOne], `/approve ${cardNumber(await toolUse)} all`)
  await bashApproved
  expect(await listed()).toBe(`${chat}  bot Directory, approved for this chat by Bob\n\`Bash\`  approved for this session by Bob`)

  const bobObserver = aliceSees("Bob is an observer and can't send messages.")
  await aliceSends(`/${makeBobObserver}`)
  await bobObserver
  expect(await listed()).toBe(`${chat}  bot Directory`)
  expect(attached.filter(({tools}) => tools !== undefined)).toEqual([{tools: [{tool: "Bash", approvedBy: "Bob"}]}, {tools: []}])

  const daveConnected = dave.chat.wait("connectedToGroupMember", ({member}) => member.memberProfile.displayName === "Claude", 60_000)
  const daveMain = await joinByLink(dave, mainLink)
  await daveConnected
  const daveInvited = dave.chat.wait("receivedGroupInvitationViaGroup", ({groupInfo}) => groupInfo.groupProfile.displayName === "1 · one", 60_000)
  await dave.chat.apiSendTextMessage([T.ChatType.Group, daveMain], "/join 1")
  const daveGroupOne = (await daveInvited)!.groupInfo.groupId
  const claudeGroup = Number(/^observer #(\d+) /.exec(makeBobObserver)![1])
  const hub = service["hub"] as unknown as Hub
  const daveInClaude = (await hub.chat.apiListMembers(claudeGroup)).find(({memberProfile}) => memberProfile.displayName === "Dave")!
  expect(daveInClaude.memberStatus).toBe(T.GroupMemberStatus.Invited)
  const notMember = aliceSees(`No member ${daveInClaude.groupMemberId} in this group.`)
  await aliceSends(`/observer #${claudeGroup} ${daveInClaude.groupMemberId}`)
  await notMember
  const daveRights = aliceSees("Dave is an admin and ")
  const daveJoined = dave.chat.wait("userJoinedGroup", ({groupInfo}) => groupInfo.groupId === daveGroupOne, 60_000)
  await dave.chat.apiJoinGroup(daveGroupOne)
  await daveJoined
  await daveRights
}, 600_000)

test("a data folder of 0.3.0 starts with User as a person, and an owner sees Claude as an agent and User as a person", async () => {
  const {alice, hub, groupOne} = await linkSession("peers")
  expect(hub.user!["user"].profile.peerType).toBe(T.ChatPeerType.Human)
  await until(async () => (await userContact(hub.chat, hub.profile.userId))?.profile.peerType === T.ChatPeerType.Human)
  const members = await alice.chat.apiListMembers(groupOne)
  expect(members.find(({memberProfile}) => memberProfile.displayName === "Claude")?.memberProfile.peerType).toBe(T.ChatPeerType.Agent)
  expect(members.find(({memberProfile}) => memberProfile.displayName === "User")?.memberProfile.peerType).toBe(T.ChatPeerType.Human)
}, 600_000)

test("a new session has no chats", async () => {
  const root = join(dir, "fresh", "root")
  await prepareRoot(smpServer.address, root)
  await startService(root)
  const client = ServiceClient.forRoot(root)

  expect(await openSession(client, four, "four")).toMatchObject({number: 1, displayName: "1 · four"})
  const listed = await callTool(client, four, "list", {})
  expect(listed.result.chats).toEqual([])
}, 600_000)

test("stdio session spawns the service and recovers after the service is killed", async () => {
  const root = join(dir, "stdio", "root")
  await prepareRoot(smpServer.address, root)
  const directory = await botIn("stdio", "Directory")
  const hub = await api.ChatApi.init({type: "sqlite", filePrefix: join(hubFolder(root), "simplex")})
  const user = (await hub.apiGetActiveUser())!
  await hub.startChat()
  const contactConnected = hub.wait("contactConnected", 60_000)
  const [, connLink] = await hub.apiConnectPlan(user.userId, directory.link)
  await hub.apiConnect(user.userId, false, connLink)
  const {contact} = (await contactConnected)!
  await hub.apiSetContactCustomData(contact.contactId, {simplexMcpOwner: {session: three}})
  await hub.close()
  closing.push(() => killService(root))
  const session = spawnSession({...process.env, CLAUDE_CODE_SESSION_ID: three, SIMPLEX_MCP_HOME: root, CLAUDE_PROJECT_DIR: "/p/three"})
  closing.push(() => session.stop())

  expect(await session.client.initialize()).toMatchObject({serverInfo: {name: "simplex-mcp"}})
  const {result} = await session.client.request("tools/list")
  expect(result.tools.map(({name}: {name: string}) => name)).toEqual(["connect", "send", "receive", "search", "download", "list", "leave", "reply", "goal", "pre_tool_use"])
  const listed = await session.call("list", {})
  expect(listed.isError).toBeUndefined()
  expect(listed.structuredContent.actions).toEqual([])
  const status = await ServiceClient.forRoot(root).request<StatusReply>("GET", "/status")
  expect(status.sessions).toEqual([{number: 1, name: "1 · three", attached: 1}])
  expect(listed.structuredContent.chats).toEqual([expect.objectContaining({chat: `@${contact.contactId}`, name: "Directory"})])

  await session.call("receive", {chat: `@${contact.contactId}`})
  const firstService = servicePid(root)
  const progressToken = "receive"
  const receiving = session.call("receive", {chat: `@${contact.contactId}`, wait: 60}, {progressToken})
  await until(() => session.client.notifications.some(({method, params}) => method === "notifications/progress" && params.progressToken === progressToken))
  await killService(root)
  expect(await receiving).toMatchObject({isError: true, content: [{type: "text", text: serviceStopped}]})

  const relisted = await session.call("list", {})
  expect(relisted.isError).toBeUndefined()
  expect(relisted.structuredContent.chats).toEqual(listed.structuredContent.chats.map((chat: object) => ({...chat, unread: 0})))
  const secondService = servicePid(root)
  expect(secondService).not.toBe(firstService)

  await killService(root)
  await until(async () => (await ServiceClient.forRoot(root).request<StatusReply>("GET", "/status").catch(() => undefined))?.sessions[0]?.attached === 1)
  expect(servicePid(root)).not.toBe(secondService)
}, 600_000)

test("a session start that Claude Code ends with its descendants, as at its exit, leaves the service starting, and the next session start shows the link of that service", async () => {
  const root = join(dir, "ended", "root")
  await prepareRoot(smpServer.address, root)
  closing.push(() => killService(root))
  const hook = spawnSessionStart({...process.env, CLAUDE_CODE_ENTRYPOINT: "cli", CLAUDE_CODE_SESSION_ATTENDED: "", SIMPLEX_MCP_HOME: root}, {session_id: five, cwd: "/p/five"})
  await until(() => existsSync(join(root, "service.lock")))
  const service = servicePid(root)
  const ended = once(hook, "exit")
  for (const pid of [hook.pid!, ...descendants(hook.pid!)]) process.kill(pid, "SIGTERM")
  await ended

  const client = ServiceClient.forRoot(root)
  const output = await sessionStart(JSON.stringify({session_id: four, cwd: "/p/four"}), {SIMPLEX_MCP_HOME: root}, {client, nodeVersion: process.versions.node})
  expect(servicePid(root)).toBe(service)
  const {link} = await client.request<OwnerState>("GET", "/link")
  expect(output).toEqual({systemMessage: `SimpleX MCP: scan this QR code with the SimpleX app and tap Join to supervise your agents in "Claude Control":\n${qrCodeText(link!, "plain")}\n${link}`})
}, 600_000)

test("the service renames a Main group named SimpleX MCP to Claude Control", async () => {
  const root = join(dir, "renamed", "root")
  await prepareRoot(smpServer.address, root)
  const before = await Service.start({...productionDeps(root), onStopped: () => undefined}, () => ({...defaultConfig, mainGroup: "SimpleX MCP"}))
  await before.stop()
  await (await startService(root)).stop()

  const hub = await api.ChatApi.init({type: "sqlite", filePrefix: join(hubFolder(root), "simplex")})
  closing.push(() => hub.close())
  const user = (await hub.apiGetActiveUser())!
  await hub.startChat()
  expect((await findMainGroup(hub, user.userId))?.groupProfile.displayName).toBe("Claude Control")
}, 600_000)
