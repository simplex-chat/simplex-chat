import {ChildProcess, execFileSync, spawn} from "child_process"
import {createHash} from "crypto"
import {once} from "events"
import {existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, symlinkSync, writeFileSync} from "fs"
import {IncomingMessage, Server, createServer} from "http"
import {AddressInfo} from "net"
import {homedir, tmpdir} from "os"
import {dirname, join} from "path"
import {createInterface} from "readline"
import {T} from "@simplex-chat/types"
import {api} from "simplex-chat"
import {ServiceClient} from "../../src/client"
import {opencode as opencodeHost} from "../../src/host"
import {OwnerState} from "../../src/protocol"
import {ItemCheck, cardNumber, joinByLink, person, prepareRoot, received, until, updated} from "./helpers"
import {SmpServer, freePort, startSmpServer} from "./smpServer"
import {killService} from "./stdio"

const opencodeRelease = "v1.19.5"
const releases: {[platform: string]: {asset: string; sha256: string} | undefined} = {
  "linux x64": {asset: "opencode-linux-x64-baseline.tar.gz", sha256: "17c200fd4b2289954cc01552559f9b6d03ec157b2ddfb5eb54144f491656333d"},
  "linux arm64": {asset: "opencode-linux-arm64.tar.gz", sha256: "fae5be262d693b7c5e562856cc473e59e741772936db0c0600ac0d5ed5bd088b"},
}

interface ModelRequest {
  tools?: {function: {name: string; parameters: object}}[]
  messages: {role: string; content: unknown}[]
}

let smpServer: SmpServer
let dir: string
let root: string
let model: Server
let opencode: ChildProcess
let url: string
let alice: {chat: api.ChatApi; user: T.User}
let group: number
const requests: ModelRequest[] = []

const textOf = (content: unknown): string => (typeof content === "string" ? content : (content as {text?: string}[]).map(({text = ""}) => text).join("\n"))
const lastText = ({messages}: ModelRequest, role: string): string => textOf(messages.filter(message => message.role === role).at(-1)?.content ?? "")
const firstPart = (content: unknown): string => (typeof content === "string" ? content : ((content as {text?: string}[])[0]?.text ?? ""))
const promptOf = ({messages}: ModelRequest): string => {
  const text = firstPart(messages.filter(({role}) => role === "user").at(-1)?.content ?? "")
  return /^<channel [^>]*>\n([\s\S]*)\n<\/channel>/.exec(text)?.[1] ?? text
}
const toolCall = (name: string, args: object): object[] => [{tool_calls: [{index: 0, id: `call_${requests.length}`, type: "function", function: {name, arguments: JSON.stringify(args)}}]}]
const question = {questions: [{question: "Which one?", header: "Choice", options: [{label: "A", description: "the first"}, {label: "B", description: "the second"}]}]}

function deltas(request: ModelRequest): object[] {
  if (request.tools === undefined || request.tools.length === 0) return [{content: "A title"}]
  const last = request.messages.at(-1)!
  if (last.role !== "tool") {
    switch (promptOf(request)) {
      case "child":
        return toolCall("bash", {command: "echo child", description: "Print child"})
      case "folder":
        return toolCall("bash", {command: "pwd", description: "Show folder", workdir: "sub"})
      case "run":
        return [{content: "I run it.\n"}, ...toolCall("bash", {command: "echo hello", description: "Print hello"})]
      case "ask":
        return toolCall("question", question)
      case "delegate":
        return toolCall("task", {description: "Look around", prompt: "child", subagent_type: "general"})
      case "chats":
        return toolCall("simplex_list", {})
      case "variable":
        return toolCall("bash", {command: "export A=1", description: "Set a variable"})
      case "wrapped":
        return toolCall("bash", {command: "bash -c 'export A=1; echo $A'", description: "Set a variable"})
      case "steps":
        return toolCall("bash", {command: "cd . && git --version | head -1", description: "Show version"})
      case "link":
        return toolCall("read", {filePath: "link.txt"})
      case "write":
        return toolCall("write", {filePath: "notes.md", content: "new text\n"})
      case "write private":
        return toolCall("write", {filePath: "private.env", content: "new text\n"})
      case "place":
        return toolCall("read", {filePath: join(dir, "outside/notes.txt")})
      case "beside":
        return toolCall("read", {filePath: "linked/a.txt"})
      case "reference":
        return toolCall("task", {description: "Look around", prompt: `Look at @${join(dir, "outside/unread.txt")}`, subagent_type: "general"})
    }
  }
  return last.role === "tool" ? [{content: `Result: ${textOf(last.content).trim().split("\n")[0]}`}] : [{content: "First line\nsec"}, {content: "ond line\n"}, {content: "the answer."}]
}

async function startModel(): Promise<string> {
  model = createServer(async (req, res) => {
    const request = JSON.parse(await body(req)) as ModelRequest
    requests.push(request)
    if (promptOf(request) === "fail") {
      res.writeHead(400).end(JSON.stringify({error: {message: "refused by the model"}}))
      return
    }
    const chunks = deltas(request)
    const finish = chunks.some(delta => "tool_calls" in delta) ? "tool_calls" : "stop"
    const line = (fields: object): string => `data: ${JSON.stringify({id: "x", object: "chat.completion.chunk", created: 1, model: "test", ...fields})}\n\n`
    res.writeHead(200, {"content-type": "text/event-stream"})
    for (const delta of chunks) res.write(line({choices: [{index: 0, delta: {role: "assistant", ...delta}, finish_reason: null}]}))
    res.write(line({choices: [{index: 0, delta: {}, finish_reason: finish}], usage: {prompt_tokens: 1000, completion_tokens: 20, total_tokens: 1020}}))
    res.end("data: [DONE]\n\n")
  })
  await new Promise<void>(resolve => model.listen(0, "127.0.0.1", resolve))
  return `http://127.0.0.1:${(model.address() as AddressInfo).port}/v1`
}

async function body(req: IncomingMessage): Promise<string> {
  let text = ""
  for await (const chunk of req) text += chunk
  return text
}

async function executable(): Promise<string> {
  if (process.env.OPENCODE) return process.env.OPENCODE
  const release = releases[`${process.platform} ${process.arch}`]
  if (release === undefined) throw new Error("set OPENCODE to the path of opencode")
  const path = join(__dirname, "../../node_modules/.cache/opencode", opencodeRelease, "opencode")
  if (existsSync(path)) return path
  const response = await fetch(`https://github.com/anomalyco/opencode/releases/download/${opencodeRelease}/${release.asset}`)
  if (!response.ok) throw new Error(`opencode: ${response.status}`)
  const archive = Buffer.from(await response.arrayBuffer())
  if (createHash("sha256").update(archive).digest("hex") !== release.sha256) throw new Error("opencode: another checksum")
  mkdirSync(dirname(path), {recursive: true})
  writeFileSync(join(dirname(path), release.asset), archive)
  execFileSync("tar", ["-xzf", join(dirname(path), release.asset), "-C", dirname(path)])
  return path
}

async function request<R>(method: string, path: string, value?: object): Promise<R> {
  const response = await fetch(`${url}${path}`, {method, headers: {"content-type": "application/json", "x-opencode-directory": join(dir, "work")}, ...(value === undefined ? {} : {body: JSON.stringify(value)})})
  if (!response.ok) throw new Error(`${path}: ${response.status}`)
  const text = await response.text()
  return (text === "" ? undefined : JSON.parse(text)) as R
}

async function rootSession(): Promise<string> {
  return (await request<{id: string; parentID?: string}[]>("GET", "/session")).find(({parentID}) => parentID === undefined)!.id
}

async function startOpencode(): Promise<void> {
  ;({child: opencode, url} = await spawnOpencode())
}

async function spawnOpencode(): Promise<{child: ChildProcess; url: string}> {
  const port = await freePort()
  const at = `http://127.0.0.1:${port}`
  const inherited = Object.fromEntries(Object.entries(process.env).filter(([name]) => !/^(SIMPLEX|CLAUDE|OPENCODE)/.test(name)))
  const env = {...inherited, HOME: join(dir, "home"), XDG_CONFIG_HOME: join(dir, "config"), XDG_DATA_HOME: join(dir, "data"), XDG_STATE_HOME: join(dir, "state"), XDG_CACHE_HOME: process.env.XDG_CACHE_HOME ?? join(homedir(), ".cache"), OPENCODE_DISABLE_AUTOUPDATE: "1", OPENCODE_DISABLE_MODELS_FETCH: "1"}
  const child = spawn(await executable(), ["serve", "--port", String(port)], {env, cwd: join(dir, "work"), stdio: ["ignore", "pipe", "ignore"]})
  const lines = createInterface({input: child.stdout!})
  await new Promise<void>((resolve, reject) => {
    lines.on("line", line => line.startsWith("opencode server listening") && resolve())
    lines.once("close", () => reject(new Error("opencode did not start")))
  })
  await fetch(`${at}/session`, {headers: {"x-opencode-directory": join(dir, "work")}})
  return {child, url: at}
}

async function joinNext(name: string, open: () => Promise<unknown>): Promise<number> {
  const invited = alice.chat.wait("receivedGroupInvitationViaGroup", ({groupInfo}) => groupInfo.groupProfile.displayName === name, 60_000)
  await open()
  const {groupId} = (await invited)!.groupInfo
  const joined = alice.chat.wait("userJoinedGroup", ({groupInfo}) => groupInfo.groupId === groupId, 60_000)
  await alice.chat.apiJoinGroup(groupId)
  await joined
  return groupId
}

async function modelResponses(): Promise<number> {
  const sessions = await request<{id: string}[]>("GET", "/session")
  const messages = await Promise.all(sessions.map(({id}) => request<{info: {role: string; cost?: number}}[]>("GET", `/session/${id}/message`)))
  return messages.flat().filter(({info}) => info.role === "assistant" && info.cost === 1).length
}

const inGroup = (check: (text: string, sender: string) => boolean): ItemCheck => ({chatInfo, chatItem}) => chatInfo.type === "group" && chatInfo.groupInfo.groupId === group && chatItem.chatDir.type === "groupRcv" && check(chatItem.meta.itemText, chatItem.chatDir.groupMember.memberProfile.displayName)
const fromAgent = (pattern: RegExp): ItemCheck => inGroup((text, sender) => sender === "opencode" && pattern.test(text))
const say = (text: string): Promise<unknown> => alice.chat.apiSendTextMessage([T.ChatType.Group, group], text)

beforeAll(async () => {
  smpServer = await startSmpServer()
  dir = mkdtempSync(join(tmpdir(), "simplex-mcp-opencode-"))
  root = join(dir, "home", ".simplex-mcp-opencode")
  for (const folder of ["work/linked", "outside", "home", "config/opencode"]) mkdirSync(join(dir, folder), {recursive: true})
  writeFileSync(join(dir, "outside/notes.txt"), "outside text")
  writeFileSync(join(dir, "outside/unread.txt"), "unread text")
  writeFileSync(join(dir, "work/linked/a.txt"), "inside")
  symlinkSync(join(dir, "outside/notes.txt"), join(dir, "work/link.txt"))
  symlinkSync(join(dir, "outside/unread.txt"), join(dir, "work/linked/AGENTS.md"))
  await prepareRoot(smpServer.address, root, undefined, opencodeHost)
  const baseURL = await startModel()
  const config = {
    model: "test/test",
    permission: {"*": "allow", bash: {"*": "ask", "git *": "allow", "head *": "allow"}, external_directory: "ask", edit: "ask", read: {"*": "allow", "*.env": "ask"}},
    plugin: [join(__dirname, "../..")],
    provider: {test: {npm: "@ai-sdk/openai-compatible", name: "Test", options: {baseURL}, models: {test: {name: "Test", tool_call: true, cost: {input: 1_000, output: 0}, limit: {context: 100_000, output: 1_000}}}}},
  }
  writeFileSync(join(dir, "config/opencode/opencode.json"), JSON.stringify(config))
  await startOpencode()
  await until(() => existsSync(join(root, "service.sock")), 120_000)
  const client = ServiceClient.forRoot(root)
  alice = await person(smpServer.address, join(dir, "alice"), "Alice")
  const invited = alice.chat.wait("receivedGroupInvitationViaGroup", 60_000)
  let owner: OwnerState = {owners: []}
  await until(async () => (owner = await client.request<OwnerState>("GET", "/link")).link !== undefined)
  const main = await joinByLink(alice, owner.link!)
  expect((await alice.chat.apiListGroups(alice.user.userId)).find(({groupId}) => groupId === main)?.groupProfile.displayName).toBe("opencode Control")
  const invitation = await invited
  expect(invitation?.groupInfo.groupProfile.displayName).toBe("1 · work")
  group = invitation!.groupInfo.groupId
  const joined = alice.chat.wait("userJoinedGroup", ({groupInfo}) => groupInfo.groupId === group, 60_000)
  await alice.chat.apiJoinGroup(group)
  await joined
  await until(async () => (await alice.chat.apiListMembers(group)).some(({memberProfile, memberStatus}) => memberProfile.displayName === "User" && (memberStatus === T.GroupMemberStatus.Connected || memberStatus === T.GroupMemberStatus.Complete)))
}, 240_000)

afterAll(async () => {
  await alice?.chat.close()
  if (opencode !== undefined && opencode.exitCode === null) {
    const exited = once(opencode, "exit")
    opencode.kill()
    await exited
  }
  if (root !== undefined) await killService(root)
  model?.close()
  model?.closeAllConnections()
  await smpServer?.stop()
  if (dir !== undefined) rmSync(dir, {recursive: true, force: true})
}, 60_000)

test("a prompt of the group runs in the session, with its text live and the end line", async () => {
  const opened = received(alice.chat, fromAgent(/^$/))
  const answered = updated(alice.chat, fromAgent(/^First line\nsecond line\nthe answer\.\n!- Done in [^!]* · 20 output tokens · 1K tokens in context/))
  await say("hello")
  await opened
  await answered
  const prompt = requests.find(({tools = []}) => tools.length > 0)!
  expect(lastText(prompt, "user")).toMatch(/^<channel source="plugin:simplex:simplex" from="Alice" item="\d+">\nhello\n<\/channel>$/)
  expect(prompt.messages.filter(({role}) => role === "system").map(({content}) => textOf(content)).join("\n")).toContain("These tools let you talk on SimpleX, as the agent opencode, with people, businesses, bots, groups and channels.")
  expect(prompt.tools!.map(({function: {name}}) => name).filter(name => name.startsWith("simplex_")).sort()).toEqual(["connect", "download", "leave", "list", "receive", "reply", "search", "send"].map(name => `simplex_${name}`))
  expect(prompt.tools!.find(({function: {name}}) => name === "simplex_send")!.function.parameters).toMatchObject({required: ["chat"]})
}, 120_000)

test("a permission is a card, approved in the group, with a line for the step", async () => {
  const card = received(alice.chat, fromAgent(/^I want to use `bash`:\n`echo hello`\n/))
  await say("run")
  const step = updated(alice.chat, fromAgent(/^!- 💻 Print hello [\d.]+ m?s!$/))
  const answered = updated(alice.chat, fromAgent(/^Result: hello\n!- Done/))
  await say(`/approve ${cardNumber(await card)}`)
  await step
  await answered
}, 120_000)

test("a card shows the folder of a command, without the wait for a permission relay of Claude Code", async () => {
  mkdirSync(join(dir, "work/sub"))
  const step = updated(alice.chat, fromAgent(/^!- 💻 Show folder!$/))
  const card = received(alice.chat, fromAgent(/^I want to use `bash`:\n`pwd`\n`workdir: sub`\n/))
  const times = Promise.all([step, card].map(item => item.then(() => Date.now())))
  await say("folder")
  const [stepAt, cardAt] = await times
  expect(cardAt - stepAt).toBeLessThan(2_500)
  const answered = updated(alice.chat, fromAgent(/^Result: \S*\/work\/sub\n!- Done/))
  await say(`/approve ${cardNumber(await card)}`)
  await answered
}, 120_000)

test("a command without plain steps is refused, asks when it is passed to a shell, and one with plain steps runs when the rules allow them", async () => {
  const refused = updated(alice.chat, fromAgent(/^Result: This command needs an approval\. [\s\S]*!- Done/))
  await say("variable")
  await refused
  const card = received(alice.chat, fromAgent(/^I want to use `bash`:\n`bash -c 'export A=1; echo \$A'`\n/))
  await say("wrapped")
  const answered = updated(alice.chat, fromAgent(/^Result: 1\n!- Done/))
  await say(`/approve ${cardNumber(await card)}`)
  await answered
  const allowed = updated(alice.chat, fromAgent(/^Result: git version [\s\S]*!- Done/))
  await say("steps")
  await allowed
}, 120_000)

test("a file outside of the project is read through its own name after a request, and not through a link", async () => {
  const refused = updated(alice.chat, fromAgent(/^Result: \S+\/work\/link\.txt is a link to \S+\/outside\/notes\.txt\. Use that path\.[\s\S]*!- Done/))
  await say("link")
  await refused
  expect(JSON.stringify(requests)).not.toContain("outside text")
  const card = received(alice.chat, fromAgent(/^I want to use `external_directory`:\n`\S+\/outside\/\*`\n`\S+\/outside\/notes\.txt`\n/))
  await say("place")
  const answered = updated(alice.chat, fromAgent(/^Result: <path>\S+\/outside\/notes\.txt<\/path>[\s\S]*!- Done/))
  await say(`/approve ${cardNumber(await card)}`)
  await answered
  expect(JSON.stringify(requests)).toContain("outside text")
}, 120_000)

test.each([
  ["beside", /^Result: \S+\/work\/linked\/AGENTS\.md, the instructions beside this file, is a link to \S+\/outside\/unread\.txt\. [\s\S]*!- Done/],
  ["reference", /^Result: <task [\s\S]*!- Done/],
])("a file outside of the project is not added to what the model gets (%s)", async (prompt, text) => {
  const answered = updated(alice.chat, fromAgent(text))
  await say(prompt)
  await answered
  expect(JSON.stringify(requests)).not.toContain("unread text")
}, 120_000)

test.each([
  ["write", "notes.md", /\n`-old text`\n/],
  ["write private", "private.env", /\n`content: new text`\n[\s\S]*`A diff of \d+ lines is not shown\.`\n/],
])("the card of an edit shows the diff when the rules allow to read the file (%s)", async (prompt, file, diff) => {
  writeFileSync(join(dir, "work", file), "old text\n")
  const card = received(alice.chat, fromAgent(new RegExp(`^I want to use \`edit\`:\\n\`\\S+/work/${file.replace(".", "\\.")}\`\\n`)))
  await say(prompt)
  const {itemText} = (await card).chatItem.meta
  expect(itemText).toMatch(diff)
  expect(itemText.includes("old text")).toBe(prompt === "write")
  const answered = updated(alice.chat, fromAgent(/^Result: Wrote file successfully\.[\s\S]*!- Done/))
  await say(`/approve ${cardNumber(await card)}`)
  await answered
  expect(readFileSync(join(dir, "work", file), "utf8")).toBe("new text\n")
}, 120_000)

test.each([
  ["run", /^I want to use `bash`/],
  ["delegate", /^Subagent `general` asks to use `bash`/],
])("the card of an interrupted turn (%s) ends, its request is rejected in opencode, and it can't be approved", async (prompt, text) => {
  const id = await rootSession()
  const card = received(alice.chat, fromAgent(text))
  await say(prompt)
  const n = cardNumber(await card)
  expect(await request<unknown[]>("GET", "/permission")).toHaveLength(1)
  const ended = updated(alice.chat, fromAgent(new RegExp(`${text.source}[\\s\\S]*\\nEnded\\.$`)))
  await request("POST", `/session/${id}/abort`)
  await ended
  await until(async () => (await request<unknown[]>("GET", "/permission")).length === 0)
  const refused = received(alice.chat, fromAgent(new RegExp(`^Action ${n} is not pending\\.$`)))
  await say(`/approve ${n}`)
  await refused
}, 120_000)

test("a rejected permission is passed to the model and the turn goes on", async () => {
  const card = received(alice.chat, fromAgent(/^I want to use `bash`/))
  await say("run")
  const answered = updated(alice.chat, fromAgent(/Result: .*Alice rejected this in the SimpleX group\.[\s\S]*!- Done/))
  await say(`/reject ${cardNumber(await card)}`)
  await answered
}, 120_000)

test("a question is a card, answered with one tap", async () => {
  const card = received(alice.chat, fromAgent(/^❓ Which one\?\n1\. A: the first \/'answer (\d+) 1'\n2\. B: the second \/'answer \1 2'/))
  await say("ask")
  const answered = updated(alice.chat, fromAgent(/^Result: .*"Which one\?"="B"/))
  const n = /\/'answer (\d+) 2'/.exec((await card).chatItem.meta.itemText)![1]
  await say(`/answer ${n} 2`)
  await answered
}, 120_000)

test("a question is answered with a reply in the person's words", async () => {
  const card = received(alice.chat, fromAgent(/^❓ Which one\?/))
  await say("ask")
  const answered = updated(alice.chat, fromAgent(/^Result: .*"Which one\?"="neither of them"/))
  await alice.chat.apiSendTextMessage([T.ChatType.Group, group], "neither of them", (await card).chatItem.meta.itemId)
  await answered
}, 120_000)

test("a question answered in opencode first ends its card", async () => {
  const card = received(alice.chat, fromAgent(/^❓ Which one\?/))
  await say("ask")
  await card
  const ended = updated(alice.chat, fromAgent(/^❓ Which one\?[\s\S]*\nEnded\.$/))
  const [{id}] = await request<{id: string}[]>("GET", "/question")
  const answered = updated(alice.chat, fromAgent(/^Result: .*"Which one\?"="A"/))
  await request("POST", `/question/${id}/reply`, {answers: [["A"]]})
  await ended
  await answered
}, 120_000)

test("a prompt typed in opencode is posted by User", async () => {
  const id = await rootSession()
  const posted = received(alice.chat, inGroup((text, sender) => sender === "User" && text === "typed here"))
  const answered = updated(alice.chat, fromAgent(/^First line\nsecond line\nthe answer\.\n!- Done/))
  await request("POST", `/session/${id}/prompt_async`, {parts: [{type: "text", text: "typed here"}]})
  await posted
  await answered
}, 120_000)

test("a prompt of the group runs with the agent that the session has", async () => {
  const id = await rootSession()
  for (const agent of ["plan", "build"]) {
    const answered = updated(alice.chat, fromAgent(/^First line\nsecond line\nthe answer\.\n!- Done/))
    await request("POST", `/session/${id}/prompt_async`, {agent, parts: [{type: "text", text: "typed here"}]})
    await answered
    const again = updated(alice.chat, fromAgent(/^First line\nsecond line\nthe answer\.\n!- Done/))
    await say("hello")
    await again
    const messages = await request<{info: {role: string; agent: string}; parts: {text?: string}[]}[]>("GET", `/session/${id}/message`)
    const prompt = messages.filter(({info}) => info.role === "user").at(-1)!
    expect(prompt.info.agent).toBe(agent)
    expect(prompt.parts[0].text).toContain("\nhello\n</channel>")
  }
}, 120_000)

test("the agent's SimpleX tools run in the session", async () => {
  const answered = updated(alice.chat, fromAgent(/^Result: \{"chats":\[\],"actions":\[\]\}/))
  await say("chats")
  await answered
}, 120_000)

test("a subagent has a message, and its permission is asked in the group; an approved tool is asked once", async () => {
  const started = received(alice.chat, fromAgent(/^!- 🤖 general · Look around!/))
  const card = received(alice.chat, fromAgent(/^Subagent `general` asks to use `bash`:\n`echo child`\n/))
  await say("delegate")
  await started
  const ended = updated(alice.chat, fromAgent(/^!- 🤖 general · Look around · ✅/))
  const answered = updated(alice.chat, fromAgent(/^Result: [\s\S]*!- Done/))
  const responses = await modelResponses()
  await say(`/approve ${cardNumber(await card)} all`)
  await ended
  const [, cost] = /session cost \$(\d+)\.00/.exec((await answered).chatItem.meta.itemText)!
  expect(Number(cost)).toBe(await modelResponses())
  expect(Number(cost)).toBeGreaterThan(responses)
  const again = updated(alice.chat, fromAgent(/^Result: hello\n!- Done/))
  await say("run")
  await again
}, 120_000)

test("a failure is posted with its text", async () => {
  const failed = received(alice.chat, fromAgent(/^⛔ opencode stopped: .*refused by the model\nSend a message here to try again\.$/))
  await say("fail")
  await failed
}, 120_000)

test("after a restart of opencode, the group reaches the same session", async () => {
  const exited = once(opencode, "exit")
  opencode.kill()
  await exited
  const started = received(alice.chat, fromAgent(/^!- ▶️ opencode started \(process \d+\)\.!$/))
  await startOpencode()
  await started
  const sessions = await request<{id: string; parentID?: string}[]>("GET", "/session")
  expect(sessions.filter(({parentID}) => parentID === undefined)).toHaveLength(1)
  const answered = updated(alice.chat, fromAgent(/^First line\nsecond line\nthe answer\.\n!- Done/))
  await say("hello again")
  await answered
}, 180_000)

test("each session of one process has its own group and its own approvals, and so has a second process of the project", async () => {
  const first = group
  const all = received(alice.chat, fromAgent(/^I want to use `bash`:\n`echo hello`/))
  await say("run")
  const approved = received(alice.chat, fromAgent(/^Approved `bash` for the rest of this session/))
  await say(`/approve ${cardNumber(await all)} all`)
  await approved
  group = await joinNext("2 · work", () => request("POST", "/session", {}))
  const card = received(alice.chat, fromAgent(/^I want to use `bash`:\n`echo hello`/))
  await say("run")
  const answered = updated(alice.chat, fromAgent(/^Result: hello\n!- Done/))
  await say(`/approve ${cardNumber(await card)}`)
  await answered
  let second: ChildProcess | undefined
  try {
    group = await joinNext("3 · work", async () => (second = (await spawnOpencode()).child))
    const other = updated(alice.chat, fromAgent(/^First line\nsecond line\nthe answer\.\n!- Done/))
    await say("hello")
    await other
  } finally {
    second?.kill()
    group = first
  }
  const again = updated(alice.chat, fromAgent(/^First line\nsecond line\nthe answer\.\n!- Done/))
  await say("hello")
  await again
}, 240_000)

test("the commands take --opencode, without which the service of opencode is refused", () => {
  const link = (home: string | undefined, ...options: string[]): string => execFileSync(process.execPath, [join(__dirname, "../../dist/cli.js"), "link", ...options], {env: {PATH: process.env.PATH, HOME: join(dir, "home"), ...(home === undefined ? {} : {SIMPLEX_MCP_HOME: home})}, stdio: "pipe"}).toString()
  for (const home of [undefined, root]) expect(link(home, "--opencode")).toMatch(/^Owners of "opencode Control": Alice\. To replace them, run npx -y @simplex-chat\/mcp@\S+ reset-owners --opencode in a terminal\.\n$/)
  expect(() => link(root)).toThrow(`The SimpleX service of ${root} belongs to opencode. Set another SIMPLEX_MCP_HOME for Claude Code.`)
})

test("the link of the Main group and the service's errors stay out of the model's requests", () => {
  const sent = JSON.stringify(requests)
  expect(sent).not.toContain("/g#")
  expect(readFileSync(join(root, "service.log"), "utf8")).not.toContain("Unknown session")
})
