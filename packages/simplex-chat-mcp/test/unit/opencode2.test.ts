import {mkdirSync, mkdtempSync, realpathSync, rmSync, symlinkSync, writeFileSync} from "fs"
import {Server, ServerResponse} from "http"
import {tmpdir} from "os"
import {dirname, join} from "path"
import {SpawnService} from "../../src/client"
import {serviceToken, sessionFolder, socketPath} from "../../src/files"
import {logErrorsTo} from "../../src/log"
import {sessionUuid} from "../../src/opencode"
import {Context, OpencodeEvent, QuestionAnswer, TerminalState, serverPlugin} from "../../src/opencode2"
import {Decision, protocolVersion} from "../../src/protocol"
import {listen, sendJson, startLines} from "../../src/socket"
import {version} from "../../src/version"
import {closeServer, until} from "./fixtures"

type Fields = {[field: string]: any}

const directory = "/p/app"
const serve = ["bun", "/$bunfs/root/opencode", "serve", "--service"]
const uuid = sessionUuid("ses_1")
let root: string
let server: Server | undefined
let turns: any[]
let asks: {body: any; res: ServerResponse; closed: boolean}[]
let sessions: any[]
let calls: any[]
let attached: ServerResponse[]
let owners: string[]
let listed: Fields[]
let infos: {[id: string]: Fields}
let children: {[parent: string]: Fields[]}
let agentRules: Fields[]
let created: Fields[]
let prompts: Fields[]
let replies: Fields[]
let asserted: Fields[]
let refusal: Error | undefined
let asking: boolean
let states: TerminalState[]
let hooks: {[name: string]: (input: any) => unknown}
let tools: Fields[]
let attach: () => Promise<TerminalState>
let queued: OpencodeEvent[]
let wake: () => void
let plugin: ReturnType<typeof serverPlugin>
let cleanup: (() => void) | undefined

async function startService(): Promise<void> {
  server = await listen(socketPath(root), serviceToken(root), {
    "GET /status": async (_b, res) => sendJson(res, 200, {version, protocol: protocolVersion, host: "opencode", mainGroup: "opencode Control", owner: {owners}, sessions: []}),
    "POST /session": async (body, res) => {
      sessions.push(body)
      return sendJson(res, 200, {number: 1, displayName: "1 · app", version, protocol: protocolVersion, owner: {owners}})
    },
    "POST /attach": async (_b, res) => {
      attached.push(res)
      startLines(res)({version, protocol: protocolVersion})
    },
    "POST /turn": async (body, res) => {
      turns.push(body)
      sendJson(res, 200, {})
    },
    "POST /ask": async (body, res) => {
      const asked = {body, res, closed: false}
      res.once("close", () => (asked.closed = true))
      startLines(res)({})
      asks.push(asked)
    },
    "POST /call": async (body, res) => {
      calls.push(body)
      startLines(res)
      res.end(`${JSON.stringify({result: {content: [{type: "text", text: "done"}]}})}\n`)
    },
  })
}

async function* events(signal: AbortSignal): AsyncIterable<OpencodeEvent> {
  while (!signal.aborted) {
    while (queued.length > 0) yield queued.shift()!
    await new Promise<void>(resolve => {
      wake = resolve
      signal.addEventListener("abort", () => resolve(), {once: true})
    })
  }
}

const hook = async (name: string, callback: (input: any) => unknown): Promise<void> => void (hooks[name] = callback)

const context = (options: Fields = {}): Context => ({
  location: {directory, project: {directory}},
  options,
  event: {subscribe: ({signal}) => events(signal)},
  session: {
    list: async ({parentID}) => ({data: (parentID === null ? listed : (children[parentID] ?? [])) as any, cursor: {}}),
    create: async input => {
      created.push(input)
      return {id: "ses_new", cost: 0}
    },
    get: async ({sessionID}) => ({id: sessionID, cost: 0, ...infos[sessionID]}) as any,
    prompt: async input => void prompts.push(input),
    hook: hook as Context["session"]["hook"],
  },
  agent: {list: async () => ({data: [{id: "build", permissions: agentRules as any}]})},
  permission: {
    reply: async input => void replies.push(input),
    assert: async input => {
      asserted.push(input)
      if (refusal !== undefined) throw refusal
      if (!asking) return
      emit("permission.asked", {id: `per_${asserted.length}`, sessionID: input.sessionID, action: input.action, resources: input.resources, source: input.source})
      await settled()
    },
    hook,
  },
  tool: {transform: async callback => callback({add: tool => void tools.push(tool)}), hook},
  rpc: {
    register: async (_definition, handlers) => {
      attach = handlers.attach
      return {events: {emit: async (_name, state) => void states.push(state)}}
    },
  },
})

async function start(options: Fields = {}, argv = serve, attended = new Set<string>()): Promise<void> {
  const spawnService = (): SpawnService => async () => startService()
  plugin = serverPlugin({SIMPLEX_MCP_HOME: root}, {spawnService, argv, retryMs: 5, attended})
  cleanup = await plugin.setup(context(options))
}

async function open(): Promise<void> {
  listed = [{id: "ses_1"}]
  known("ses_1")
  await start()
  await until(() => attached.length === 1)
}

function known(id: string): void {
  mkdirSync(sessionFolder(root, sessionUuid(id)), {recursive: true})
  writeFileSync(join(sessionFolder(root, sessionUuid(id)), "session.json"), JSON.stringify({number: 1, name: "1 · app", project: directory, created: 1}))
}

const emit = (type: string, data: Fields, created = Date.now()): void => {
  queued.push({type, data, created} as OpencodeEvent)
  wake()
}
const settled = (): Promise<void> => until(() => queued.length === 0).then(() => new Promise(resolve => setTimeout(resolve, 20)))
const decide = (n: number, decision: Decision): unknown => asks[n].res.end(`${JSON.stringify({decision})}\n`)
const withoutAt = (): object[] => turns.map(({at, ...turn}) => turn)
const typed = (text: string, sessionID = "ses_1", messageID = "msg_typed"): Promise<unknown> => Promise.resolve(hooks.prompt({sessionID, messageID, prompt: {text}}))
const step = (messages: Fields[], sessionID = "ses_1"): unknown => hooks.context({sessionID, system: [], messages})
const line = (value: object): boolean => attached.at(-1)!.write(`${JSON.stringify(value)}\n`)
const call = (tool: string, input: Fields, fields: Fields = {}): Promise<unknown> => Promise.resolve(hooks["execute.before"]({tool, input, codemode: false, sessionID: "ses_1", agent: "build", messageID: "msg_1", id: "call_1", info: {input: {fields: Object.fromEntries(Object.keys(input).map(name => [name, {}]))}}, ...fields}))
const evaluate = async (fields: Fields): Promise<string> => {
  const evaluation = {sessionID: "ses_1", action: "shell", resources: ["git status"], effect: "ask", source: {id: "call_1"}, ...fields}
  await hooks.evaluate(evaluation)
  return evaluation.effect
}

beforeEach(() => {
  root = join(mkdtempSync(join(tmpdir(), "simplex-mcp-oc2-")), "_opencode")
  mkdirSync(root)
  server = undefined
  turns = []
  asks = []
  sessions = []
  calls = []
  attached = []
  owners = ["Alice"]
  listed = []
  infos = {}
  children = {}
  agentRules = [{action: "*", resource: "*", effect: "allow"}]
  created = []
  prompts = []
  replies = []
  asserted = []
  refusal = undefined
  asking = true
  states = []
  hooks = {}
  tools = []
  queued = []
  wake = () => undefined
  cleanup = undefined
})

afterEach(async () => {
  cleanup?.()
  if (server !== undefined) {
    for (const {res} of asks) res.destroy()
    for (const res of attached) res.destroy()
    await closeServer(server)
  }
  logErrorsTo(text => process.stderr.write(text))
  rmSync(dirname(root), {recursive: true, force: true})
})

describe("start of the plugin of opencode 2", () => {
  it("opens the newest known session of the project, with the service of opencode", async () => {
    listed = [{id: "ses_unknown"}, {id: "ses_1"}, {id: "ses_2"}]
    for (const id of ["ses_1", "ses_2"]) known(id)
    await start()
    await until(() => attached.length === 1)
    expect(sessions.map(({id}) => id)).toEqual([uuid])
    expect(sessions[0]).toMatchObject({pid: process.pid, project: directory, config: {mainGroup: "opencode Control", approve: "requests", expireHours: 23}})
    expect(created).toEqual([])
  })

  it("creates a session without a known one and gives it to the terminal part", async () => {
    await start()
    await until(() => attached.length === 1)
    expect(created).toEqual([{location: {directory}}])
    expect(sessions[0].id).toBe(sessionUuid("ses_new"))
    expect(await attach()).toEqual({session: "ses_new"})
    expect(states.at(-1)).toEqual({session: "ses_new"})
  })

  it("starts in a private server only when a terminal part attaches", async () => {
    await start({}, ["bun", "/$bunfs/root/opencode", "serve", "--stdio", "--port", "0"])
    await new Promise(resolve => setTimeout(resolve, 50))
    expect(created).toEqual([])
    await attach()
    await until(() => attached.length === 1)
    expect(created).toHaveLength(1)
  })

  it("gives the created session to the first terminal only, and drops the notice of the link once the Main group has an owner", async () => {
    owners = []
    await start()
    await until(() => states.some(({notice}) => notice !== undefined))
    expect(await attach()).toMatchObject({session: "ses_new", notice: expect.stringContaining("link --opencode")})
    owners = ["Alice"]
    expect(await attach()).toEqual({})
  })

  it("opens a session moved into its project and closes one moved out of it", async () => {
    await open()
    let closed = false
    attached[0].once("close", () => (closed = true))
    emit("session.moved", {sessionID: "ses_1", location: {directory: "/p/other"}})
    await until(() => closed)
    emit("session.moved", {sessionID: "ses_2", location: {directory}})
    await until(() => attached.length === 2)
    expect(sessions.at(-1).id).toBe(sessionUuid("ses_2"))
  })

  it("names the command of the link in a notice while the Main group has no owner", async () => {
    owners = []
    await open()
    await until(() => states.some(({notice}) => notice !== undefined))
    expect((await attach()).notice).toBe(`To supervise your agents in "opencode Control", run in a terminal: npx -y @simplex-chat/mcp@${version} link --opencode`)
  })

  it("gives an invalid option as the notice, opens nothing and still checks the calls", async () => {
    await start({expire_hours: 48})
    expect(await attach()).toEqual({notice: "Plugin option expire_hours: hours from 1 to 23 expected, got 48. Change it in the plugin's options in opencode.json."})
    expect(server).toBeUndefined()
    expect(tools).toEqual([])
    agentRules = [{action: "*", resource: "*", effect: "allow"}, {action: "shell", resource: "*", effect: "ask"}, {action: "shell", resource: "git *", effect: "allow"}]
    refusal = new Error("Rejected.")
    await expect(call("shell", {command: "git status > out.txt"})).rejects.toThrow("Rejected.")
    expect(server).toBeUndefined()
  })

  it("starts again when a private server loads its location anew after a terminal part attached", async () => {
    const attended = new Set<string>()
    await start({}, ["bun", "/$bunfs/root/opencode", "serve", "--stdio", "--port", "0"], attended)
    await attach()
    await until(() => attached.length === 1)
    cleanup?.()
    await start({}, ["bun", "/$bunfs/root/opencode", "serve", "--stdio", "--port", "0"], attended)
    await until(() => attached.length === 2)
  })

  it("opens a root session of its project when it is created, and none of another project, of a workspace or for a subagent", async () => {
    await open()
    emit("session.created", {sessionID: "ses_2", location: {directory}})
    emit("session.created", {sessionID: "ses_other", location: {directory: "/p/other"}})
    emit("session.created", {sessionID: "ses_workspace", location: {directory, workspaceID: "wrk_1"}})
    emit("session.created", {sessionID: "ses_child", parentID: "ses_1", agent: "general", location: {directory}})
    await until(() => attached.length === 2)
    await settled()
    expect(sessions.map(({id}) => id)).toEqual(["ses_1", "ses_2"].map(sessionUuid))
  })
})

describe("prompts, texts and turns", () => {
  it("runs the group's prompts in the session, and posts those of the terminal with the session's model", async () => {
    await open()
    line({prompt: {text: "hi", from: "Alice", item: 7}})
    await until(() => prompts.length === 1)
    expect(prompts[0]).toEqual({sessionID: "ses_1", text: '<channel source="plugin:simplex:simplex" from="Alice" item="7">\nhi\n</channel>'})
    emit("session.model.selected", {sessionID: "ses_1", model: {id: "kimi", variant: "high"}})
    await settled()
    await typed("typed here")
    await until(() => turns.length === 1)
    expect(withoutAt()).toEqual([{id: uuid, prompt: "typed here", typed: true, midTurn: false, model: "kimi", effort: "high"}])
  })

  it("posts the text by whole lines, then the answer with the usage and the cost of the session and its subagents", async () => {
    await open()
    infos = {ses_1: {cost: 1.5}}
    children = {ses_1: [{id: "ses_child"}]}
    infos.ses_child = {cost: 0.25}
    await typed("hello")
    emit("session.execution.started", {sessionID: "ses_1"})
    emit("session.step.started", {sessionID: "ses_1", assistantMessageID: "msg_1", model: {id: "kimi"}})
    emit("session.text.started", {sessionID: "ses_1", assistantMessageID: "msg_1", ordinal: 0})
    emit("session.text.delta", {sessionID: "ses_1", assistantMessageID: "msg_1", ordinal: 0, delta: "First line\nsec"})
    emit("session.text.delta", {sessionID: "ses_1", assistantMessageID: "msg_1", ordinal: 0, delta: "ond"})
    emit("session.text.ended", {sessionID: "ses_1", assistantMessageID: "msg_1", ordinal: 0, text: "First line\nsecond"})
    emit("session.step.ended", {sessionID: "ses_1", assistantMessageID: "msg_1", tokens: {input: 100, output: 20, reasoning: 5, cache: {read: 900, write: 0}}})
    emit("session.execution.succeeded", {sessionID: "ses_1"})
    await until(() => turns.length === 4)
    const [, first, last, end] = withoutAt() as Fields[]
    expect(first.text).toEqual({message: "msg_1 0", index: 0, final: false, delta: "First line\n"})
    expect(last.text).toEqual({message: "msg_1 0", index: 1, final: true, delta: "second"})
    expect(end).toMatchObject({answer: "First line\nsecond", model: "kimi"})
    expect(end.usage).toMatch(/ · 25 output tokens · 1K tokens in context · session cost \$1\.75$/)
  })

  it("posts a failure with its text, and a line for an interrupt", async () => {
    await open()
    await typed("hello")
    emit("session.execution.started", {sessionID: "ses_1"})
    emit("session.execution.failed", {sessionID: "ses_1", error: {type: "provider.rate-limit", message: "slow down\nmore"}})
    await until(() => turns.length === 2)
    await typed("again")
    emit("session.execution.started", {sessionID: "ses_1"})
    emit("session.execution.interrupted", {sessionID: "ses_1", reason: "user"})
    await until(() => turns.length === 4)
    expect(withoutAt()[1]).toEqual({id: uuid, failure: {error: "provider.rate-limit", text: "slow down", autoContinue: false, menu: false}})
    expect(withoutAt()[3]).toEqual({id: uuid, note: "⏹️ Interrupted in opencode"})
  })

  it("posts a line when opencode repeats a request", async () => {
    await open()
    await typed("hello")
    emit("session.execution.started", {sessionID: "ses_1"})
    emit("session.retry.scheduled", {sessionID: "ses_1", error: {type: "provider.rate-limit", message: "busy"}})
    await until(() => turns.length === 2)
    expect(withoutAt()[1]).toEqual({id: uuid, note: "⏳ opencode tries again: busy"})
  })

  it("posts a step at its start and end, by message and call, and none for the plugin's tools and questions", async () => {
    await open()
    await typed("run")
    emit("session.execution.started", {sessionID: "ses_1"})
    for (const [id, name] of [["call_1", "shell"], ["call_2", "simplex_list"], ["call_3", "question"]]) {
      emit("session.tool.input.started", {sessionID: "ses_1", assistantMessageID: "msg_1", id, name}, 1_000)
      emit("session.tool.called", {sessionID: "ses_1", assistantMessageID: "msg_1", id, input: {command: "echo hi"}}, 1_100)
      emit("session.tool.success", {sessionID: "ses_1", assistantMessageID: "msg_1", id}, 1_500)
    }
    await until(() => turns.length === 3)
    await settled()
    expect(withoutAt().slice(1)).toEqual([
      {id: uuid, step: {id: "msg_1 call_1", text: "!- 💻 echo hi!"}},
      {id: uuid, step: {id: "msg_1 call_1", text: "!- 💻 echo hi 400 ms!", end: true}},
    ])
  })

  it("shows a subagent from the start of its session to the end of its execution, with its steps and the first line of its last text", async () => {
    await open()
    await typed("delegate")
    emit("session.execution.started", {sessionID: "ses_1"})
    emit("session.tool.input.started", {sessionID: "ses_1", assistantMessageID: "msg_1", id: "call_1", name: "subagent"}, 1_000)
    emit("session.tool.called", {sessionID: "ses_1", assistantMessageID: "msg_1", id: "call_1", input: {agent: "general", description: "Look around", prompt: "go"}}, 1_000)
    emit("session.created", {sessionID: "ses_child", parentID: "ses_1", agent: "general", location: {directory}})
    emit("session.tool.success", {sessionID: "ses_1", assistantMessageID: "msg_1", id: "call_1", metadata: {sessionID: "ses_child", status: "running"}}, 1_100)
    emit("session.tool.input.started", {sessionID: "ses_child", assistantMessageID: "msg_c", id: "call_c", name: "read"}, 1_200)
    emit("session.tool.called", {sessionID: "ses_child", assistantMessageID: "msg_c", id: "call_c", input: {path: "/p/app/a.ts"}}, 1_200)
    emit("session.tool.success", {sessionID: "ses_child", assistantMessageID: "msg_c", id: "call_c"}, 1_300)
    emit("session.text.ended", {sessionID: "ses_child", assistantMessageID: "msg_c", ordinal: 0, text: "Found it.\nDetails"})
    emit("session.execution.succeeded", {sessionID: "ses_child"}, 3_000)
    await until(() => turns.length === 5)
    const agent = {role: "subagent", type: "general", description: "Look around", toolUse: "msg_1 call_1", transcript: ""}
    expect(withoutAt().slice(1)).toEqual([
      {id: uuid, agent: {id: "ses_child", agent, start: true}},
      {id: uuid, agent: {id: "ses_child", agent, step: {id: "msg_c call_c", text: "📖 Read a.ts"}}},
      {id: uuid, agent: {id: "ses_child", agent, step: {id: "msg_c call_c", text: "📖 Read a.ts 100 ms", end: true}}},
      {id: uuid, agent: {id: "ses_child", agent, stop: "Found it."}, task: {toolUse: "msg_1 call_1", status: "completed", ms: 2_000}},
    ])
  })

  it("shows a follow-up to a running subagent as part of its run", async () => {
    await open()
    await typed("delegate")
    emit("session.execution.started", {sessionID: "ses_1"})
    emit("session.created", {sessionID: "ses_child", parentID: "ses_1", agent: "general", location: {directory}})
    for (const id of ["call_1", "call_2"]) {
      emit("session.tool.input.started", {sessionID: "ses_1", assistantMessageID: "msg_1", id, name: "subagent"}, 1_000)
      emit("session.tool.called", {sessionID: "ses_1", assistantMessageID: "msg_1", id, input: {agent: "general", description: "Look around", prompt: "go"}}, 1_000)
      emit("session.tool.success", {sessionID: "ses_1", assistantMessageID: "msg_1", id, metadata: {sessionID: "ses_child", status: "running"}}, 1_100)
    }
    emit("session.execution.succeeded", {sessionID: "ses_child"}, 3_000)
    await until(() => turns.length === 3)
    await settled()
    expect(withoutAt().slice(1).map(turn => Object.keys((turn as Fields).agent))).toEqual([["id", "agent", "start"], ["id", "agent", "stop"]])
  })
})

describe("permissions", () => {
  const asked = (fields: Fields = {}): void => emit("permission.asked", {id: "per_1", sessionID: "ses_1", action: "shell", resources: ["ls -la"], source: {messageID: "msg_1", id: "call_1"}, ...fields})

  it("asks in the group with the call's command and folder, and answers with the decision", async () => {
    await open()
    await call("shell", {command: "ls -la", workdir: "sub"})
    asked()
    await until(() => asks.length === 1)
    expect(asks[0].body).toMatchObject({id: uuid, kind: "tool", tool: "shell", description: "", preview: "ls -la\nworkdir: sub"})
    decide(0, {behavior: "allow"})
    await until(() => replies.length === 1)
    expect(replies[0]).toEqual({sessionID: "ses_1", requestID: "per_1", decision: "once"})
  })

  it("passes a rejection with its message, and ends the card when opencode is answered first", async () => {
    await open()
    await call("shell", {command: "ls -la"})
    asked()
    await until(() => asks.length === 1)
    decide(0, {behavior: "deny", message: "Alice rejected this in the SimpleX group."})
    await until(() => replies.length === 1)
    expect(replies[0]).toEqual({sessionID: "ses_1", requestID: "per_1", decision: "reject", message: "Alice rejected this in the SimpleX group."})
    asked({id: "per_2"})
    await until(() => asks.length === 2)
    emit("permission.replied", {sessionID: "ses_1", requestID: "per_2", reply: "once"})
    await until(() => asks[1].closed)
    expect(replies).toHaveLength(1)
  })

  it("ends the cards of a call that ended and of a turn that ended, and leaves their requests to opencode", async () => {
    await open()
    await call("shell", {command: "ls -la"})
    asked()
    await until(() => asks.length === 1)
    emit("session.tool.input.started", {sessionID: "ses_1", assistantMessageID: "msg_1", id: "call_1", name: "shell"})
    emit("session.tool.failed", {sessionID: "ses_1", assistantMessageID: "msg_1", id: "call_1", error: {message: "stopped"}})
    await until(() => asks[0].closed)
    await call("shell", {command: "ls -la"}, {id: "call_2"})
    asked({id: "per_2", source: {messageID: "msg_1", id: "call_2"}})
    await until(() => asks.length === 2)
    asked({id: "per_3", action: "edit", resources: ["a.png"], source: {messageID: "msg_0", id: "call_0"}})
    await until(() => asks.length === 3)
    emit("session.execution.interrupted", {sessionID: "ses_1", reason: "user"})
    await until(() => asks[1].closed)
    expect(replies).toEqual([])
    expect(asks[2].closed).toBe(false)
  })

  it("shows the diff of a change when the rules allow to read the file, and its size otherwise", async () => {
    await open()
    await call("edit", {path: "a.ts", oldString: "x", newString: "y"})
    asked({action: "edit", resources: ["a.ts"], metadata: {files: [{file: "a.ts", patch: "-x\n+y", status: "modified"}]}})
    await until(() => asks.length === 1)
    expect(asks[0].body.preview).toBe("path: a.ts\n-x\n+y")
    agentRules = [{action: "*", resource: "*", effect: "allow"}, {action: "read", resource: "*.ts", effect: "deny"}]
    await call("edit", {path: "a.ts", oldString: "x", newString: "y"}, {id: "call_2"})
    asked({id: "per_2", action: "edit", resources: ["a.ts"], metadata: {files: [{file: "a.ts", patch: "-x\n+y", status: "modified"}]}, source: {messageID: "msg_1", id: "call_2"}})
    await until(() => asks.length === 2)
    expect(asks[1].body.preview).toBe("path: a.ts\noldString: x\nnewString: y\nA diff of 2 lines is not shown.")
    agentRules = [{action: "*", resource: "*", effect: "allow"}, {action: "read", resource: ".env", effect: "deny"}]
    await call("patch", {patchText: "*** Begin Patch\n*** Update File: .env\n*** Move to: env.txt\n@@\n-x\n+y\n*** End Patch"}, {id: "call_3"})
    asked({id: "per_3", action: "edit", resources: [".env", "env.txt"], metadata: {files: [{file: "env.txt", patch: "-x\n+y", status: "modified"}]}, source: {messageID: "msg_1", id: "call_3"}})
    await until(() => asks.length === 3)
    expect(asks[2].body.preview).toContain("A diff of 2 lines is not shown.")
  })

  it("allows a tool approved for the session, except another folder, and asks for one that the rules ask for", async () => {
    await open()
    line({tools: [{tool: "shell", approvedBy: "Alice"}, {tool: "external_directory", approvedBy: "Alice"}]})
    await new Promise(resolve => setTimeout(resolve, 20))
    await call("shell", {command: "git status"})
    expect(await evaluate({})).toBe("allow")
    expect(await evaluate({action: "external_directory"})).toBe("ask")
    expect(await evaluate({action: "edit"})).toBe("ask")
    expect(await evaluate({action: "edit", effect: "allow"})).toBe("allow")
    expect(await evaluate({agent: "build", metadata: {automation: "nightly", unattended: true, command: "git status"}})).toBe("ask")
  })

  it("applies the approval for the session only to the calls of the model, outside of the runs of automations", async () => {
    await open()
    line({tools: [{tool: "shell", approvedBy: "Alice"}, {tool: "subagent", approvedBy: "Alice"}]})
    await new Promise(resolve => setTimeout(resolve, 20))
    expect(await evaluate({action: "subagent", resources: ["general"], source: undefined})).toBe("ask")
    expect(await evaluate({source: {id: "call_unknown"}})).toBe("ask")
    await call("shell", {command: "git status"}, {id: "call_2", codemode: true})
    expect(await evaluate({source: {id: "call_2"}})).toBe("ask")
    emit("session.created", {sessionID: "ses_aut_a_1", parentID: "ses_1", agent: "general", location: {directory}})
    await settled()
    await call("shell", {command: "git status"}, {id: "call_3", sessionID: "ses_aut_a_1"})
    expect(await evaluate({sessionID: "ses_aut_a_1", source: {id: "call_3"}})).toBe("ask")
    emit("session.created", {sessionID: "ses_child", parentID: "ses_1", agent: "general", location: {directory}})
    await settled()
    await call("shell", {command: "git status"}, {id: "call_4", sessionID: "ses_child"})
    expect(await evaluate({sessionID: "ses_child", source: {id: "call_4"}})).toBe("allow")
    emit("session.created", {sessionID: "ses_grandchild", parentID: "ses_aut_a_1", agent: "general", location: {directory}})
    await settled()
    await call("shell", {command: "git status"}, {id: "call_5", sessionID: "ses_grandchild"})
    expect(await evaluate({sessionID: "ses_grandchild", source: {id: "call_5"}})).toBe("ask")
    await call("automation_create", {name: "nightly"}, {id: "call_6"})
    expect(await evaluate({action: "subagent", resources: ["general"], source: {id: "call_6"}})).toBe("ask")
    await call("automation.create", {name: "nightly"}, {id: "call_8"})
    expect(await evaluate({action: "subagent", resources: ["general"], source: {id: "call_8"}})).toBe("ask")
    const automated = {id: "msg_aut", metadata: {automation: {id: "aut_a"}}}
    await Promise.resolve(hooks.prompt({sessionID: "ses_1", messageID: automated.id, prompt: {text: "check"}, metadata: automated.metadata}))
    step([automated])
    await call("shell", {command: "git status"}, {id: "call_7"})
    expect(await evaluate({source: {id: "call_7"}})).toBe("ask")
    expect(await evaluate({sessionID: "ses_child", source: {id: "call_4"}})).toBe("ask")
    await typed("go on")
    expect(await evaluate({source: {id: "call_7"}})).toBe("ask")
    step([automated, {id: "msg_typed"}])
    expect(await evaluate({source: {id: "call_7"}})).toBe("allow")
    emit("session.execution.succeeded", {sessionID: "ses_1"})
    await settled()
  })

  it("applies the approval for the session to none of the steps after a wake by a watch of OpenCode Console, until a step after a person's prompt", async () => {
    await open()
    line({tools: [{tool: "shell", approvedBy: "Alice"}]})
    await new Promise(resolve => setTimeout(resolve, 20))
    await typed("watch the pull request", "ses_1", "msg_p1")
    const woken = {id: "msg_watch_1", metadata: {source: "console.watch", events: ["evt_1"]}}
    step([{id: "msg_p1"}, woken, {id: "msg_job", metadata: {source: "shell"}}])
    await call("shell", {command: "git status"})
    expect(await evaluate({})).toBe("ask")
    emit("session.created", {sessionID: "ses_child", parentID: "ses_1", agent: "general", location: {directory}})
    await settled()
    await call("shell", {command: "git status"}, {id: "call_2", sessionID: "ses_child"})
    expect(await evaluate({sessionID: "ses_child", source: {id: "call_2"}})).toBe("ask")
    await typed("merge it", "ses_1", "msg_p2")
    expect(await evaluate({})).toBe("ask")
    step([{id: "msg_p1"}, woken, {id: "msg_p2"}])
    expect(await evaluate({})).toBe("allow")
    expect(await evaluate({sessionID: "ses_child", source: {id: "call_2"}})).toBe("allow")
    step([{id: "msg_p1"}, woken, {id: "msg_p2"}, {id: "msg_watch_2", metadata: {source: "console.watch"}}])
    expect(await evaluate({})).toBe("ask")
    emit("session.execution.succeeded", {sessionID: "ses_1"})
    await settled()
  })

  it("checks the open calls of programs of Code Mode again before the approval for the session allows a request", async () => {
    await open()
    line({tools: [{tool: "read", approvedBy: "Alice"}]})
    await new Promise(resolve => setTimeout(resolve, 20))
    const outside = realpathSync(mkdtempSync(join(tmpdir(), "simplex-mcp-oc2-out-")))
    for (const folder of ["open", "closed"]) mkdirSync(join(outside, folder))
    writeFileSync(join(outside, "open/notes.txt"), "x")
    writeFileSync(join(outside, "closed/notes.txt"), "x")
    agentRules = [{action: "*", resource: "*", effect: "allow"}, {action: "external_directory", resource: "*", effect: "ask"}, {action: "external_directory", resource: `${join(outside, "open")}/*`, effect: "allow"}]
    const path = join(outside, "open/notes.txt")
    await call("execute", {code: "await tools.read({path})"}, {id: "call_x"})
    await call("read", {path}, {id: "call_x_0", codemode: true})
    expect(await evaluate({action: "read", resources: [path], source: {id: "call_x"}})).toBe("allow")
    rmSync(path)
    symlinkSync(join(outside, "closed/notes.txt"), path)
    expect(await evaluate({action: "read", resources: [path], source: {id: "call_x"}})).toBe("ask")
    rmSync(outside, {recursive: true})
  })

  it("checks the paths of a call again before the approval for the session allows its request", async () => {
    await open()
    line({tools: [{tool: "read", approvedBy: "Alice"}]})
    await new Promise(resolve => setTimeout(resolve, 20))
    const outside = realpathSync(mkdtempSync(join(tmpdir(), "simplex-mcp-oc2-out-")))
    for (const folder of ["open", "closed"]) mkdirSync(join(outside, folder))
    writeFileSync(join(outside, "open/notes.txt"), "x")
    writeFileSync(join(outside, "closed/notes.txt"), "x")
    agentRules = [{action: "*", resource: "*", effect: "allow"}, {action: "external_directory", resource: "*", effect: "ask"}, {action: "external_directory", resource: `${join(outside, "open")}/*`, effect: "allow"}]
    const path = join(outside, "open/notes.txt")
    await call("read", {path}, {id: "call_5"})
    expect(await evaluate({action: "read", resources: [path], source: {id: "call_5"}})).toBe("allow")
    rmSync(path)
    symlinkSync(join(outside, "closed/notes.txt"), path)
    expect(await evaluate({action: "read", resources: [path], source: {id: "call_5"}})).toBe("ask")
    rmSync(outside, {recursive: true})
  })

  it("asks for a command that is not plain steps as a whole when the rules ask for particular commands, and then allows its parts", async () => {
    await open()
    await call("shell", {command: "git status > out.txt"})
    expect(asserted).toEqual([])
    agentRules = [{action: "*", resource: "*", effect: "allow"}, {action: "shell", resource: "*", effect: "ask"}, {action: "shell", resource: "git *", effect: "allow"}]
    await call("shell", {command: "git status | head -1"}, {id: "call_2"})
    expect(asserted).toEqual([])
    expect(await evaluate({effect: "allow", source: {id: "call_2"}})).toBe("allow")
    await call("shell", {command: "git status > out.txt"}, {id: "call_3"})
    expect(asserted).toEqual([{sessionID: "ses_1", agent: "build", action: "shell", resources: ["git status > out.txt"], source: {type: "tool", messageID: "msg_1", id: "call_3"}}])
    expect(await evaluate({effect: "ask", source: {id: "call_3"}})).toBe("allow")
    asking = false
    await call("shell", {command: "make > out.txt"}, {id: "call_6"})
    expect(asserted.at(-1)).toEqual({sessionID: "ses_1", agent: "build", action: "shell", resources: ["make > out.txt"], save: ["make > out.txt"], source: {type: "tool", messageID: "msg_1", id: "call_6"}})
    expect(await evaluate({effect: "ask", resources: ["make > out.txt"], source: {id: "call_6"}})).toBe("ask")
    refusal = new Error("Alice rejected this in the SimpleX group.")
    await expect(call("shell", {command: "x=$(git status)"}, {id: "call_4"})).rejects.toThrow("Alice rejected")
    await expect(call("shell", {command: "git status > b"}, {id: "call_5", codemode: true})).rejects.toThrow("Run it as a call of its own.")
  })

  it("turns an allowed request of a command that is not plain steps into a question, before its approval", async () => {
    await open()
    agentRules = [{action: "*", resource: "*", effect: "allow"}, {action: "shell", resource: "*", effect: "ask"}, {action: "shell", resource: "git *", effect: "allow"}]
    refusal = new Error("pending")
    await call("shell", {command: "git status > out.txt"}).catch(() => undefined)
    expect(await evaluate({effect: "allow"})).toBe("ask")
  })

  it("refuses a path through a link to a place that the rules don't allow", async () => {
    await open()
    agentRules = [{action: "*", resource: "*", effect: "allow"}, {action: "external_directory", resource: "*", effect: "ask"}]
    await expect(call("read", {path: "/proc/self/cwd/x"})).rejects.toThrow(`/proc/self/cwd/x is a link to ${process.cwd()}/x. Use that path.`)
  })
})

describe("questions", () => {
  const question = {questions: [{question: "Which one?", options: [{label: "A", description: "first"}, {label: "B", description: "second"}]}]}

  it("asks in the group and returns the answer as opencode's result", async () => {
    await open()
    const answer = plugin.question(question, {sessionID: "ses_1", id: "call_1"}, new AbortController().signal)
    await until(() => asks.length === 1)
    expect(asks[0].body).toMatchObject({kind: "question", questions: [{question: "Which one?", options: [{label: "A", description: "first"}, {label: "B", description: "second"}], multiSelect: false}]})
    decide(0, {behavior: "allow", answers: {"Which one?": "B"}})
    expect(await answer).toEqual({result: {output: {answers: [["B"]]}, content: 'User has answered your questions: "Which one?"="B". You can now continue with the user\'s answers in mind.', metadata: {answers: [["B"]]}}} satisfies QuestionAnswer)
  })

  it("fails the call when the group declines, and ends the card when opencode is answered first", async () => {
    await open()
    const declined = plugin.question(question, {sessionID: "ses_1", id: "call_1"}, new AbortController().signal)
    await until(() => asks.length === 1)
    decide(0, {behavior: "deny", message: "Alice declined to answer in the SimpleX group."})
    expect(await declined).toEqual({failure: "Alice declined to answer in the SimpleX group."})
    const controller = new AbortController()
    void plugin.question(question, {sessionID: "ses_1", id: "call_2"}, controller.signal)
    await until(() => asks.length === 2)
    controller.abort()
    await until(() => asks[1].closed)
  })

  it("leaves a question of a session without a group to opencode", async () => {
    await open()
    let done = false
    void plugin.question(question, {sessionID: "ses_other", id: "call_1"}, new AbortController().signal).then(() => (done = true))
    await new Promise(resolve => setTimeout(resolve, 50))
    expect([done, asks]).toEqual([false, []])
  })
})

describe("tools", () => {
  it("has the SimpleX tools outside of Code Mode, and the instructions in a session with a group and in its subagents", async () => {
    await open()
    expect(tools.map(({name}) => name).sort()).toEqual(["connect", "download", "leave", "list", "receive", "reply", "search", "send"].map(name => `simplex_${name}`))
    expect(tools.every(({options}) => options.codemode === false)).toBe(true)
    emit("session.created", {sessionID: "ses_child", parentID: "ses_1", agent: "general", location: {directory}})
    await settled()
    const system = (sessionID: string): string[] => {
      const parts: {text: string}[] = []
      hooks.context({sessionID, system: parts, messages: []})
      return parts.map(({text}) => text)
    }
    expect(system("ses_1")[0]).toContain("Members of the SimpleX group of this session talk to you")
    expect(system("ses_child")[0]).toContain("These tools let you talk on SimpleX")
    expect(system("ses_child")[0]).not.toContain("Members of the SimpleX group")
    expect(system("ses_other")).toEqual([])
  })

  it("asks opencode for the permission of a tool, then calls the service in the session of the caller", async () => {
    await open()
    const list = tools.find(({name}) => name === "simplex_list")!
    expect(await list.execute({}, {sessionID: "ses_1", agent: "build", messageID: "msg_1", id: "call_1", signal: new AbortController().signal})).toEqual({content: "done"})
    expect(asserted).toEqual([{sessionID: "ses_1", agent: "build", action: "simplex_list", resources: ["*"], save: ["*"], source: {type: "tool", messageID: "msg_1", id: "call_1"}}])
    expect(calls).toEqual([{id: uuid, tool: "list", input: {}}])
    await expect(list.execute({}, {sessionID: "ses_other", agent: "build", messageID: "msg_1", id: "call_2", signal: new AbortController().signal})).rejects.toThrow("This session has no SimpleX group.")
  })
})
