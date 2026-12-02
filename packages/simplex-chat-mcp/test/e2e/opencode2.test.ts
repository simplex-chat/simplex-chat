import {ChildProcess, execFileSync, spawn} from "child_process"
import {createHash} from "crypto"
import {once} from "events"
import {existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, symlinkSync, writeFileSync} from "fs"
import {IncomingMessage, Server, createServer} from "http"
import {AddressInfo} from "net"
import {tmpdir} from "os"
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

const opencodeRelease = "2.4.3"
const packages: {[platform: string]: {name: string; sha256: string} | undefined} = {
  "linux x64": {name: "cli-linux-x64", sha256: "e1fbde9c041bab547842149d09273f387aa4062fda51f9c16af7dc339abb01be"},
  "linux arm64": {name: "cli-linux-arm64", sha256: "b6310e052c3403902f637f4a56890afe4e7d570fe131f153b198006d711741a3"},
}
const password = "e2e"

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
  return (/^<channel [^>]*>\n([\s\S]*)\n<\/channel>/.exec(text)?.[1] ?? text).split("\n").at(-1)!
}
const toolCall = (name: string, args: object): object[] => [{tool_calls: [{index: 0, id: `call_${requests.length}`, type: "function", function: {name, arguments: JSON.stringify(args)}}]}]
const question = {questions: [{question: "Which one?", header: "Choice", options: [{label: "A", description: "the first"}, {label: "B", description: "the second"}]}]}

function deltas(request: ModelRequest): object[] {
  if (request.tools === undefined || request.tools.length === 0) return [{content: "A title"}]
  const last = request.messages.at(-1)!
  if (last.role !== "tool") {
    switch (promptOf(request)) {
      case "child":
        return toolCall("shell", {command: "echo child"})
      case "folder":
        return toolCall("shell", {command: "pwd", workdir: "sub"})
      case "run":
        return [{content: "I run it.\n"}, ...toolCall("shell", {command: "echo hello"})]
      case "ask":
        return toolCall("question", question)
      case "delegate":
        return toolCall("subagent", {description: "Look around", prompt: "child", agent: "general"})
      case "chats":
        return toolCall("simplex_list", {})
      case "redirect":
        return toolCall("shell", {command: "git --version > version.txt"})
      case "quoted":
        return toolCall("shell", {command: 'git "push" origin main'})
      case "cat":
        return toolCall("shell", {command: "cat README.md"})
      case "hidden":
        return toolCall("shell", {command: 'cat README.md "$(touch hidden.txt)"'})
      case "listing":
        return toolCall("shell", {command: "ls > listing.txt"})
      case "steps":
        return toolCall("shell", {command: "git --version | head -1"})
      case "link":
        return toolCall("read", {path: "link.txt"})
      case "write":
        return toolCall("write", {path: "notes.md", content: "new text\n"})
      case "place":
        return toolCall("read", {path: join(dir, "outside/notes.txt")})
      case "beside":
        return toolCall("read", {path: "linked/a.txt"})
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
  if (process.env.OPENCODE2) return process.env.OPENCODE2
  const release = packages[`${process.platform} ${process.arch}`]
  if (release === undefined) throw new Error("set OPENCODE2 to the path of opencode 2")
  const path = join(__dirname, "../../node_modules/.cache/opencode", `v${opencodeRelease}`, "package/bin/opencode")
  if (existsSync(path)) return path
  const response = await fetch(`https://registry.npmjs.org/@opencode/${release.name}/-/${release.name}-${opencodeRelease}.tgz`)
  if (!response.ok) throw new Error(`opencode: ${response.status}`)
  const archive = Buffer.from(await response.arrayBuffer())
  if (createHash("sha256").update(archive).digest("hex") !== release.sha256) throw new Error("opencode: another checksum")
  const folder = dirname(dirname(dirname(path)))
  mkdirSync(folder, {recursive: true})
  writeFileSync(join(folder, `${release.name}.tgz`), archive)
  execFileSync("tar", ["-xzf", join(folder, `${release.name}.tgz`), "-C", folder])
  return path
}

async function request<R>(method: string, path: string, value?: object): Promise<R> {
  const response = await fetch(`${url}${path}`, {method, headers: {"content-type": "application/json", authorization: `Basic ${Buffer.from(`opencode:${password}`).toString("base64")}`, "x-opencode-directory": join(dir, "work")}, ...(value === undefined ? {} : {body: JSON.stringify(value)})})
  if (!response.ok) throw new Error(`${path}: ${response.status} ${await response.text()}`)
  const text = await response.text()
  return (text === "" ? undefined : JSON.parse(text)) as R
}

async function rootSession(): Promise<string> {
  return (await request<{data: {id: string}[]}>("GET", `/api/session?parentID=null&directory=${encodeURIComponent(join(dir, "work"))}`)).data[0].id
}

async function startOpencode(): Promise<void> {
  ;({child: opencode, url} = await spawnOpencode())
}

async function spawnOpencode(): Promise<{child: ChildProcess; url: string}> {
  const port = await freePort()
  const inherited = Object.fromEntries(Object.entries(process.env).filter(([name]) => !/^(SIMPLEX|CLAUDE|OPENCODE)/.test(name)))
  const env = {...inherited, HOME: join(dir, "home"), XDG_CONFIG_HOME: join(dir, "config"), XDG_DATA_HOME: join(dir, "data"), XDG_STATE_HOME: join(dir, "state"), XDG_CACHE_HOME: join(dir, "cache"), OPENCODE_DISABLE_MODELS_FETCH: "1", OPENCODE_SERVER_PASSWORD: password}
  const child = spawn(await executable(), ["serve", "--port", String(port)], {env, cwd: join(dir, "work"), stdio: ["ignore", "pipe", "ignore"]})
  const lines = createInterface({input: child.stdout!})
  const at = await new Promise<string>((resolve, reject) => {
    lines.on("line", line => line.startsWith("server listening on ") && resolve(line.slice("server listening on ".length).trim()))
    lines.once("close", () => reject(new Error("opencode did not start")))
  })
  await fetch(`${at}/api/plugin`, {headers: {authorization: `Basic ${Buffer.from(`opencode:${password}`).toString("base64")}`, "x-opencode-directory": join(dir, "work")}})
  return {child, url: at.replace(/\/$/, "")}
}

const inGroup = (check: (text: string, sender: string) => boolean): ItemCheck => ({chatInfo, chatItem}) => chatInfo.type === "group" && chatInfo.groupInfo.groupId === group && chatItem.chatDir.type === "groupRcv" && check(chatItem.meta.itemText, chatItem.chatDir.groupMember.memberProfile.displayName)
const fromAgent = (pattern: RegExp): ItemCheck => inGroup((text, sender) => sender === "opencode" && pattern.test(text))
const say = (text: string): Promise<unknown> => alice.chat.apiSendTextMessage([T.ChatType.Group, group], text)

beforeAll(async () => {
  smpServer = await startSmpServer()
  dir = mkdtempSync(join(tmpdir(), "simplex-mcp-opencode2-"))
  root = join(dir, "home", ".simplex-mcp-opencode")
  for (const folder of ["work/linked", "outside", "home", "config/opencode"]) mkdirSync(join(dir, folder), {recursive: true})
  writeFileSync(join(dir, "outside/notes.txt"), "outside text")
  writeFileSync(join(dir, "outside/unread.txt"), "unread text")
  writeFileSync(join(dir, "work/linked/a.txt"), "inside")
  symlinkSync(join(dir, "outside/notes.txt"), join(dir, "work/link.txt"))
  symlinkSync(join(dir, "outside/unread.txt"), join(dir, "work/linked/AGENTS.md"))
  execFileSync("git", ["init", "-q", join(dir, "work")])
  await prepareRoot(smpServer.address, root, undefined, opencodeHost)
  const baseURL = await startModel()
  const config = {
    model: "test/test",
    update: "disable",
    share: "disabled",
    plugins: [join(__dirname, "../..")],
    permissions: [
      {action: "external_directory", resource: "*", effect: "ask"},
      {action: "shell", resource: "*", effect: "ask"},
      {action: "shell", resource: "git *", effect: "allow"},
      {action: "shell", resource: "head *", effect: "allow"},
      {action: "shell", resource: "git push *", effect: "deny"},
      {action: "edit", resource: "*", effect: "ask"},
    ],
    providers: {test: {package: "aisdk:@ai-sdk/openai-compatible", name: "Test", settings: {baseURL, apiKey: "x"}, models: {test: {name: "Test", capabilities: {tools: true, input: ["text"], output: ["text"]}, limit: {context: 100_000, output: 1_000}, cost: {input: 1_000, output: 0}}}}},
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
}, 120_000)

test("the first terminal of the project gets the session that the plugin created, and no notice while the Main group has an owner", async () => {
  const attach = async (): Promise<object> => (await request<{output: object}>("POST", "/api/rpc/simplex/attach", {input: {}})).output
  expect(await attach()).toEqual({session: await rootSession()})
  expect(await attach()).toEqual({})
}, 60_000)

test("a permission is a card, approved in the group, with a line for the step", async () => {
  const card = received(alice.chat, fromAgent(/^I want to use `shell`:\n`echo hello`\n/))
  await say("run")
  const step = updated(alice.chat, fromAgent(/^!- 💻 echo hello [\d.]+ m?s!$/))
  const answered = updated(alice.chat, fromAgent(/^Result: hello\n!- Done/))
  await say(`/approve ${cardNumber(await card)}`)
  await step
  await answered
}, 120_000)

test("a card shows the folder of a command", async () => {
  mkdirSync(join(dir, "work/sub"))
  const card = received(alice.chat, fromAgent(/^I want to use `shell`:\n`pwd`\n`workdir: sub`\n/))
  await say("folder")
  const answered = updated(alice.chat, fromAgent(/^Result: \S*\/work\/sub\n!- Done/))
  await say(`/approve ${cardNumber(await card)}`)
  await answered
}, 120_000)

test("a command that is not plain steps is asked for as a whole, and one with plain steps runs when the rules allow them", async () => {
  const card = received(alice.chat, fromAgent(/^I want to use `shell`:\n`git --version > version\.txt`\n/))
  await say("redirect")
  const answered = updated(alice.chat, fromAgent(/^Result: [\s\S]*!- Done/))
  await say(`/approve ${cardNumber(await card)}`)
  await answered
  expect(readFileSync(join(dir, "work/version.txt"), "utf8")).toMatch(/^git version/)
  const allowed = updated(alice.chat, fromAgent(/^Result: git version [\s\S]*!- Done/))
  await say("steps")
  await allowed
  const refused = updated(alice.chat, fromAgent(/^Result: .*The rules deny this command\.[\s\S]*!- Done/))
  await say("quoted")
  await refused
}, 120_000)

test("a step of a command that a saved approval of its first program doesn't cover is asked for", async () => {
  const id = await rootSession()
  writeFileSync(join(dir, "work/README.md"), "readme\n")
  const card = received(alice.chat, fromAgent(/^I want to use `shell`:\n`cat README.md`\n/))
  await say("cat")
  await card
  let pending: {id: string}[] = []
  await until(async () => (pending = (await request<{data: {id: string}[]}>("GET", `/api/session/${id}/permission`)).data).length > 0)
  const done = updated(alice.chat, fromAgent(/^Result: readme[\s\S]*!- Done/))
  await request("POST", `/api/session/${id}/permission/${pending[0].id}/reply`, {decision: "always"})
  await done
  const hidden = received(alice.chat, fromAgent(/^I want to use `shell`:\n`cat README\.md "\$\(touch hidden\.txt\)"`\n/))
  await say("hidden")
  const answered = updated(alice.chat, fromAgent(/Result: .*Alice rejected this in the SimpleX group\.[\s\S]*!- Done/))
  await say(`/reject ${cardNumber(await hidden)}`)
  await answered
  expect(existsSync(join(dir, "work/hidden.txt"))).toBe(false)
}, 120_000)

test("a command asked for as a whole and allowed always in opencode runs again without a question", async () => {
  const id = await rootSession()
  const card = received(alice.chat, fromAgent(/^I want to use `shell`:\n`ls > listing\.txt`\n/))
  await say("listing")
  await card
  let pending: {id: string}[] = []
  await until(async () => (pending = (await request<{data: {id: string}[]}>("GET", `/api/session/${id}/permission`)).data).length > 0)
  const done = updated(alice.chat, fromAgent(/^Result: [\s\S]*!- Done/))
  await request("POST", `/api/session/${id}/permission/${pending[0].id}/reply`, {decision: "always"})
  await done
  rmSync(join(dir, "work/listing.txt"))
  await say("listing")
  await until(() => existsSync(join(dir, "work/listing.txt")))
  expect((await request<{data: unknown[]}>("GET", `/api/session/${id}/permission`)).data).toEqual([])
}, 120_000)

test("a file outside of the project is read through its own name after a request, and not through a link", async () => {
  const refused = updated(alice.chat, fromAgent(/^Result: \S+\/work\/link\.txt is a link to \S+\/outside\/notes\.txt\. Use that path\.[\s\S]*!- Done/))
  await say("link")
  await refused
  expect(JSON.stringify(requests)).not.toContain("outside text")
  const card = received(alice.chat, fromAgent(/^I want to use `external_directory`:\n`\S+\/outside\/\*`\n/))
  await say("place")
  const answered = updated(alice.chat, fromAgent(/!- Done/))
  await say(`/approve ${cardNumber(await card)}`)
  await answered
  expect(JSON.stringify(requests)).toContain("outside text")
}, 120_000)

test("instructions beside a file that are a link out of the project are not added to what the model gets", async () => {
  const answered = updated(alice.chat, fromAgent(/^Result: \S+\/work\/linked\/AGENTS\.md, the instructions beside this file, is a link to \S+\/outside\/unread\.txt\. [\s\S]*!- Done/))
  await say("beside")
  await answered
  expect(JSON.stringify(requests)).not.toContain("unread text")
}, 120_000)

test("the card of an edit shows the diff", async () => {
  writeFileSync(join(dir, "work/notes.md"), "old text\n")
  const card = received(alice.chat, fromAgent(/^I want to use `edit`:\n/))
  await say("write")
  expect((await card).chatItem.meta.itemText).toMatch(/\n`-old text`\n/)
  const answered = updated(alice.chat, fromAgent(/!- Done/))
  await say(`/approve ${cardNumber(await card)}`)
  await answered
  expect(readFileSync(join(dir, "work/notes.md"), "utf8")).toBe("new text\n")
}, 120_000)

test("the card of an interrupted turn ends, and it can't be approved", async () => {
  const id = await rootSession()
  const card = received(alice.chat, fromAgent(/^I want to use `shell`/))
  await say("run")
  const n = cardNumber(await card)
  const ended = updated(alice.chat, fromAgent(/^I want to use `shell`[\s\S]*\nEnded\.$/))
  await request("POST", `/api/session/${id}/interrupt`)
  await ended
  const refused = received(alice.chat, fromAgent(new RegExp(`^Action ${n} is not pending\\.$`)))
  await say(`/approve ${n}`)
  await refused
}, 120_000)

test("a rejected permission is passed to the model and the turn goes on", async () => {
  const card = received(alice.chat, fromAgent(/^I want to use `shell`/))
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
  const id = await rootSession()
  const card = received(alice.chat, fromAgent(/^❓ Which one\?/))
  await say("ask")
  await card
  const ended = updated(alice.chat, fromAgent(/^❓ Which one\?[\s\S]*\nEnded\.$/))
  let forms: {id: string}[] = []
  await until(async () => (forms = (await request<{data: {id: string}[]}>("GET", `/api/session/${id}/form`)).data).length > 0)
  const answered = updated(alice.chat, fromAgent(/^Result: .*"Which one\?"="A"/))
  await request("POST", `/api/session/${id}/form/${forms[0].id}/reply`, {answer: {q0: "A"}})
  await ended
  await answered
}, 120_000)

test("a prompt typed in opencode is posted by User", async () => {
  const id = await rootSession()
  const posted = received(alice.chat, inGroup((text, sender) => sender === "User" && text === "typed here"))
  const answered = updated(alice.chat, fromAgent(/^First line\nsecond line\nthe answer\.\n!- Done/))
  await request("POST", `/api/session/${id}/prompt`, {text: "typed here"})
  await posted
  await answered
}, 120_000)

test("the agent's SimpleX tools run in the session", async () => {
  const answered = updated(alice.chat, fromAgent(/^Result: \{"chats":\[\],"actions":\[\]\}/))
  await say("chats")
  await answered
}, 120_000)

test("a subagent has a message, and its permission is asked in the group; an approved tool is asked once", async () => {
  const started = received(alice.chat, fromAgent(/^!- 🤖 general · Look around!/))
  const card = received(alice.chat, fromAgent(/^Subagent `general` asks to use `shell`:\n`echo child`\n/))
  await say("delegate")
  await started
  const ended = updated(alice.chat, fromAgent(/^!- 🤖 general · Look around · ✅/))
  await say(`/approve ${cardNumber(await card)} all`)
  await ended
  const again = updated(alice.chat, fromAgent(/^Result: hello\n!- Done/))
  await say("run")
  await again
}, 120_000)

test("a turn that a watch of OpenCode Console wakes asks for a tool approved for the session, until a person prompts again", async () => {
  const id = await rootSession()
  const card = received(alice.chat, fromAgent(/^I want to use `shell`:\n`echo hello`\n/))
  await request("POST", `/api/session/${id}/synthetic`, {text: "run", metadata: {source: "console.watch", events: ["evt_e2e"]}})
  await say(`/approve ${cardNumber(await card)}`)
  await request("POST", `/api/experimental/session/${id}/wait`)
  const again = updated(alice.chat, fromAgent(/^Result: hello\n!- Done/))
  await say("run")
  await again
}, 120_000)

test("a failure is posted with its text", async () => {
  const failed = received(alice.chat, fromAgent(/^⛔ opencode stopped: .*\nSend a message here to try again\.$/))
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
  const answered = updated(alice.chat, fromAgent(/^First line\nsecond line\nthe answer\.\n!- Done/))
  await say("hello again")
  await answered
}, 180_000)

test("each root session has its own group", async () => {
  const first = group
  const invited = alice.chat.wait("receivedGroupInvitationViaGroup", ({groupInfo}) => groupInfo.groupProfile.displayName === "2 · work", 60_000)
  await request("POST", "/api/session", {location: {directory: join(dir, "work")}})
  group = (await invited)!.groupInfo.groupId
  try {
    const joined = alice.chat.wait("userJoinedGroup", ({groupInfo}) => groupInfo.groupId === group, 60_000)
    await alice.chat.apiJoinGroup(group)
    await joined
    const answered = updated(alice.chat, fromAgent(/^First line\nsecond line\nthe answer\.\n!- Done/))
    await say("hello")
    await answered
  } finally {
    group = first
  }
}, 180_000)

test("the link of the Main group and the service's errors stay out of the model's requests", () => {
  expect(JSON.stringify(requests)).not.toContain("/g#")
  expect(readFileSync(join(root, "service.log"), "utf8")).not.toContain("Unknown session")
})
