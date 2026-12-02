import {createHash} from "crypto"
import {appendFileSync, existsSync, mkdirSync, renameSync, writeFileSync} from "fs"
import {join} from "path"
import {JsonSchemaType, fromJsonSchema} from "@modelcontextprotocol/server"
import {CallGuard, Rule, Sessions, own} from "./call-guard"
import {ProtocolError, ServiceClient, SpawnService, serviceCommand, spawnService} from "./client"
import {Config, ConfigError, configVariables, readConfig} from "./config"
import {createDataFolder, dataRoot, logFile, readSessionFile, sessionFolder} from "./files"
import {cut, stepText, stringOf, usageText} from "./hook"
import {opencode} from "./host"
import {errorText, logError, logErrorsTo, oneLine} from "./log"
import {duration, firstLine, shortened, small} from "./messages"
import {linkCommandOf} from "./owner"
import {AgentStart, AskLine, AttachLine, Decision, Failure, Prompt, TurnRequest, escapedChannel, otherProcessStatus, restartStatuses} from "./protocol"
import {ServiceLink, channelInstructions, lastRetry} from "./session"
import {SocketError} from "./socket"
import {ToolDefinition, definitions, instructions, replyTool} from "./tools"
import {version} from "./version"

type Fields = {[field: string]: unknown}

// spec: spec/architecture.md#opencode-host-api
export interface Http {
  get(request: {url: string}): Promise<{data?: unknown; error?: unknown}>
  post(request: {url: string; body: unknown; headers: {[name: string]: string}}): Promise<{data?: unknown; error?: unknown}>
}

// spec: spec/architecture.md#opencode-host-api
export interface PluginInput {
  client: {_client: Http}
  directory: string
  worktree: string
}

// spec: spec/architecture.md#opencode-host-api
export interface ToolContext {
  sessionID: string
  abort: AbortSignal
  ask(request: {permission: string; patterns: string[]; always: string[]; metadata: Fields}): Promise<void>
}

// spec: spec/architecture.md#opencode-host-api
export interface Hooks {
  event?: (input: {event: OpencodeEvent}) => Promise<void>
  "chat.message"?: (input: {sessionID: string}, output: {message: {model?: {modelID: string; variant?: string}}; parts: Part[]}) => Promise<void>
  "tool.execute.before"?: (input: {tool: string; sessionID: string; callID: string}, output: {args?: Fields}) => Promise<void>
  "shell.env"?: (input: {sessionID?: string; callID?: string; cwd: string}, output: {env: {[name: string]: string}}) => Promise<void>
  "experimental.chat.system.transform"?: (input: {sessionID?: string}, output: {system: string[]}) => Promise<void>
  "tool.definition"?: (input: {toolID: string}, output: {jsonSchema?: unknown; parameters?: unknown}) => Promise<void>
  tool?: {[name: string]: {description: string; args: Fields; execute: (args: unknown, context: ToolContext) => Promise<string>}}
  dispose?: () => Promise<void>
}

// spec: spec/architecture.md#opencode-host-api
export type OpencodeEvent =
  | {type: "session.created" | "session.deleted"; properties: {info: SessionInfo}}
  | {type: "session.status"; properties: {sessionID: string; status: Status}}
  | {type: "session.idle" | "session.compacted"; properties: {sessionID: string}}
  | {type: "session.error"; properties: {sessionID?: string; error?: SessionError}}
  | {type: "message.updated"; properties: {info: MessageInfo}}
  | {type: "message.part.delta"; properties: {sessionID: string; partID: string; field: string; delta: string}}
  | {type: "message.part.updated"; properties: {part: Part}}
  | {type: "permission.asked"; properties: PermissionAsked}
  | {type: "question.asked"; properties: QuestionAsked}
  | {type: "permission.replied"; properties: {sessionID: string; requestID: string; reply: string}}
  | {type: "question.replied" | "question.rejected"; properties: {sessionID: string; requestID: string}}

// spec: spec/architecture.md#opencode-host-api
export type Status = {type: "idle"} | {type: "busy"} | {type: "retry"; message: string}

// spec: spec/architecture.md#opencode-host-api
export interface Part {
  id: string
  type: string
  messageID: string
  sessionID: string
  text?: string
  synthetic?: boolean
  time?: {start: number; end?: number}
  tool?: string
  callID?: string
  state?: ToolState
}

// spec: spec/architecture.md#opencode-host-api
export interface ToolState {
  status: string
  input?: Fields
  output?: string
  error?: string
  metadata?: Fields
  time?: {start: number; end?: number}
}

// spec: spec/architecture.md#opencode-host-api
export interface ToolPart {
  id: string
  tool: string
  state: ToolState
}

// spec: spec/architecture.md#opencode-host-api
interface SessionInfo {
  id: string
  parentID?: string
  directory: string
  agent?: string
  model?: {id: string; providerID: string; variant?: string}
  cost?: number
  permission?: Rule[]
  time: {updated: number}
}

// spec: spec/architecture.md#opencode-host-api
interface AgentInfo {
  name: string
  permission: Rule[]
}

// spec: spec/architecture.md#opencode-host-api
export interface MessageInfo {
  id: string
  sessionID: string
  role: string
  agent?: string
  summary?: unknown
  modelID?: string
  tokens?: {input: number; output: number; reasoning: number; cache: {read: number; write: number}}
}

// spec: spec/architecture.md#opencode-host-api
export interface SessionError {
  name: string
  data?: {message?: string}
}

// spec: spec/architecture.md#opencode-host-api
interface PermissionAsked {
  id: string
  sessionID: string
  permission: string
  patterns: string[]
  always: string[]
  metadata: Fields
  tool?: {callID: string}
}

// spec: spec/architecture.md#opencode-host-api
interface QuestionAsked {
  id: string
  sessionID: string
  questions: {question: string; options: {label: string; description?: string}[]; multiple?: boolean; custom?: boolean}[]
  tool?: {callID: string}
}

// spec: spec/architecture.md#opencode-plugin-onpermission
interface PermissionCard {
  description: string
  preview: string
  terminalOnly?: true
}

// spec: spec/architecture.md#opencode-session-ask
export interface Ask {
  sessionID: string
  callID?: string
  prompt: Prompt
  answer: (decision: Decision) => Promise<unknown>
  withdraw: () => Promise<unknown>
}

// spec: spec/architecture.md#opencode-session-turn
type Turn = {state: "idle"; promptedAt?: number} | RunningTurn

// spec: spec/architecture.md#opencode-session-turn
interface RunningTurn {
  state: "running"
  since: number
  prompted: boolean
  end: TurnEnd
  answer: {message: string; text: string}
  summaries: Set<string>
  tokens: Map<string, {output: number; context: number}>
  retryNote?: string
}

// spec: spec/architecture.md#opencode-session-turn
type TurnEnd = {type: "answer"} | {type: "interrupted"} | {type: "overflow" | "failure"; failure: Failure}

// spec: spec/architecture.md#opencode-plugin
export interface PluginDeps {
  spawnService: (env: NodeJS.ProcessEnv) => SpawnService
  argv: string[]
  retryMs: number
  terminalMs: number
}

// spec: spec/architecture.md#opencode-plugin
interface PluginContext extends SessionContext {
  api: Api
  calls: CallGuard
}

// spec: spec/architecture.md#opencode-session
export interface SessionContext {
  api: SessionApi
  client: ServiceClient
  root: string
  directory: string
  config: Config
  spawn: SpawnService
  retryMs: number
}

// spec: spec/architecture.md#opencode-session
export interface SessionApi {
  prompt(sessionID: string): Promise<(text: string) => Promise<unknown>>
  cost(sessionID: string): Promise<number>
}

const defaultDeps: PluginDeps = {spawnService: env => root => spawnService(root, serviceCommand(), env), argv: process.argv, retryMs: 1_000, terminalMs: 2_000}

export const toolPrefix = "simplex_"
// spec: spec/architecture.md#opencode-attended
const commands = ["acp", "mcp", "attach", "run", "generate", "debug", "console", "providers", "auth", "agent", "upgrade", "uninstall", "serve", "web", "models", "stats", "export", "import", "github", "pr", "session", "plugin", "db"]
// spec: spec/architecture.md#opencode-attended
const attendedCommands = ["serve", "web"]
// spec: spec/architecture.md#opencode-plugin-onpermission
export const onceOnlyPermissions = ["external_directory", "doom_loop"]
// spec: spec/architecture.md#opencode-plugin-onpermission
const diffFields = ["content", "oldString", "newString", "patchText"]
// spec: spec/architecture.md#opencode-plugin-onpermission
const maxRequestBytes = 3_000
// spec: spec/architecture.md#opencode-plugin-onpermission
const maxRequestLines = 60
// spec: spec/architecture.md#opencode-plugin-onpermission
const maxDiffBytes = 6_000
// spec: spec/architecture.md#opencode-plugin-onpermission
const maxDiffLines = 150
// spec: spec/architecture.md#opencode-plugin-onpermission
const maxCutLines = 20
// spec: spec/architecture.md#opencode-plugin-onpermission
const maxCutLength = 1_000
// spec: spec/architecture.md#opencode-steptool
const claudeTools: {[tool: string]: string} = {bash: "Bash", shell: "Bash", read: "Read", edit: "Edit", write: "Write", grep: "Grep", glob: "Glob", webfetch: "WebFetch", websearch: "WebSearch"}
// spec: spec/architecture.md#opencode-plugin
const toastMs = 30_000
// spec: spec/architecture.md#opencode-plugin-start
const maxListed = 10_000
// spec: spec/architecture.md#opencode-session-cost
const amount = new Intl.NumberFormat("en-US", {style: "currency", currency: "USD"})
// spec: spec/architecture.md#opencode-session-cost
const smallAmount = new Intl.NumberFormat("en-US", {style: "currency", currency: "USD", maximumSignificantDigits: 2})
// spec: spec/architecture.md#opencode-session-reach
const turnAttempts = 5

// spec: spec/architecture.md#opencode-plugin
export async function opencodePlugin({client, directory, worktree}: PluginInput, options: Fields = {}, env: NodeJS.ProcessEnv = process.env, deps: Partial<PluginDeps> = {}): Promise<Hooks> {
  const {spawnService, argv, retryMs, terminalMs} = {...defaultDeps, ...deps}
  if (!attended(argv)) return {}
  const serviceEnv = {...defined(env, name => !Object.values<string>(configVariables).includes(name)), SIMPLEX_MCP_HOST: opencode.id, ...optionVariables(options)}
  const root = dataRoot(serviceEnv)
  createDataFolder(root)
  logErrorsTo(line => appendFileSync(logFile(root), line, {mode: 0o600}))
  const api = new Api(client._client)
  const shown = wait(inTerminal(argv) ? terminalMs : 0)
  let config: Config
  try {
    config = readConfig(serviceEnv)
  } catch (error) {
    if (!(error instanceof ConfigError)) throw error
    void shown.then(() => api.toast(error.message))
    return {}
  }
  const calls = new CallGuard({directory, worktree}, api)
  const plugin = new Plugin({api, calls, client: ServiceClient.forRoot(root, opencode), root, directory, config, spawn: spawnService(serviceEnv), retryMs}, shown, inTerminal(argv))
  setTimeout(() => plugin.run().catch(error => logError("opencode start", error)))
  return plugin.hooks()
}

// spec: spec/architecture.md#opencode-attended
function attended(argv: string[]): boolean {
  const command = argv.slice(2).find(argument => commands.includes(argument))
  return inTerminal(argv) || (command !== undefined && attendedCommands.includes(command))
}

// spec: spec/architecture.md#opencode-attended
function inTerminal([, script = ""]: string[]): boolean {
  return /[\\/]tui[\\/]worker\.js$/.test(script)
}

// spec: spec/architecture.md#opencode-optionvariables
export function optionVariables({main_group, approve, expire_hours}: Fields): NodeJS.ProcessEnv {
  const text = (value: unknown): string | undefined => (value === undefined ? undefined : String(value))
  return defined({[configVariables.mainGroup]: text(main_group), [configVariables.approve]: text(approve), [configVariables.expireHours]: text(expire_hours)})
}

// spec: spec/architecture.md#opencode-optionvariables
export function defined(variables: NodeJS.ProcessEnv, included: (name: string) => boolean = () => true): NodeJS.ProcessEnv {
  return Object.fromEntries(Object.entries(variables).filter(([name, value]) => value !== undefined && included(name)))
}

export function wait(ms: number): Promise<void> {
  return new Promise(resolve => setTimeout(resolve, ms).unref())
}

// spec: spec/architecture.md#opencode-sessionuuid
export function sessionUuid(id: string): string {
  const hex = createHash("sha256").update(id).digest("hex")
  return `${hex.slice(0, 8)}-${hex.slice(8, 12)}-8${hex.slice(13, 16)}-8${hex.slice(17, 20)}-${hex.slice(20, 32)}`
}

// spec: spec/architecture.md#opencode-channeltag
export function channelTag({text, from, item, file, replyTo, edited}: NonNullable<AttachLine["prompt"]>): string {
  const attributes: [string, string | number | undefined][] = [["from", from], ["item", item], ["file", file], ["reply_to", replyTo?.item], ["reply_to_from", replyTo?.from], ["edited", edited === true ? "true" : undefined]]
  const shown = attributes.map(([name, value]) => (value === undefined ? "" : ` ${name}="${attribute(String(value))}"`)).join("")
  return `<channel source="plugin:simplex:simplex"${shown}>\n${escapedChannel(text)}\n</channel>`
}

// spec: spec/architecture.md#opencode-channeltag
function attribute(value: string): string {
  return oneLine(value).replaceAll("&", "&amp;").replaceAll('"', "&quot;").replaceAll("<", "&lt;").replaceAll(">", "&gt;")
}

// spec: spec/architecture.md#opencode-api
class Api implements Sessions, SessionApi {
  constructor(private readonly http: Http) {}

  async get<T>(url: string): Promise<T> {
    return result(await this.http.get({url}), url)
  }

  async post<T>(url: string, body: unknown = {}): Promise<T> {
    return result(await this.http.post({url, body, headers: {"Content-Type": "application/json"}}), url)
  }

  async rules(sessionID: string, running: string | undefined): Promise<Rule[]> {
    const {agent, permission = []} = await this.get<SessionInfo>(`/session/${sessionID}`)
    const agents = await this.get<AgentInfo[]>("/agent")
    return [...(agents.find(({name}) => name === (running ?? agent))?.permission ?? []), ...permission]
  }

  async parent(sessionID: string): Promise<string | undefined> {
    const {data} = await this.http.get({url: `/session/${encodeURIComponent(sessionID)}`})
    return (data as SessionInfo | undefined)?.parentID
  }

  async agents(): Promise<string[]> {
    return (await this.get<AgentInfo[]>("/agent")).map(({name}) => name)
  }

  // spec: spec/architecture.md#opencode-session-online
  async prompt(sessionID: string): Promise<(text: string) => Promise<unknown>> {
    const {agent, model} = await this.get<SessionInfo>(`/session/${sessionID}`)
    const chosen = model === undefined ? {} : {model: {providerID: model.providerID, modelID: model.id}, variant: model.variant === "default" ? undefined : model.variant}
    return text => this.post(`/session/${sessionID}/prompt_async`, {agent, ...chosen, parts: [{type: "text", text}]})
  }

  // spec: spec/architecture.md#opencode-session-cost
  async cost(sessionID: string): Promise<number> {
    return this.costOf(await this.get<SessionInfo>(`/session/${sessionID}`))
  }

  // spec: spec/architecture.md#opencode-session-cost
  private async costOf({id, cost = 0}: SessionInfo): Promise<number> {
    const children = await this.get<SessionInfo[]>(`/session/${id}/children`)
    const costs = await Promise.all(children.map(child => this.costOf(child)))
    return costs.reduce((sum, childCost) => sum + childCost, cost)
  }

  toast(message: string): void {
    this.post("/tui/show-toast", {title: "SimpleX", message, variant: "info", duration: toastMs}).catch(error => logError("toast", error))
  }
}

// spec: spec/architecture.md#opencode-api
function result<T>({data, error}: {data?: unknown; error?: unknown}, url: string): T {
  if (error !== undefined) throw new Error(`opencode ${url}: ${typeof error === "string" ? error : JSON.stringify(error)}`)
  return data as T
}

// spec: spec/architecture.md#opencode-plugin
class Plugin {
  private disposed = false
  private readonly sessions = new Map<string, Session>()
  private readonly children = new Map<string, {parent: string; agent: string}>()
  private readonly toolFields = new Map<string, string[]>()

  constructor(
    private readonly context: PluginContext,
    private readonly shown: Promise<void>,
    private readonly terminal: boolean,
  ) {}

  // spec: spec/architecture.md#opencode-plugin-start
  async run(): Promise<void> {
    const {api, retryMs} = this.context
    for (let delay = retryMs; !this.disposed; delay = Math.min(delay * 2, lastRetry)) {
      try {
        return await this.start()
      } catch (error) {
        if (this.disposed) return
        logError("opencode start", error)
        if (delay === retryMs) void this.shown.then(() => api.toast(errorText(error)))
        if (error instanceof ProtocolError) return
        await wait(delay)
      }
    }
  }

  // spec: spec/architecture.md#opencode-plugin-start
  private async start(): Promise<void> {
    const {api, client, root, directory, spawn} = this.context
    const {owner, mainGroup} = await client.ensureService(version, spawn)
    const listed = await api.get<SessionInfo[]>(`/session?roots=true&limit=${maxListed}`)
    const sessions = listed.filter(session => session.directory === directory).sort((a, b) => b.time.updated - a.time.updated)
    const known = sessions.filter(({id}) => readSessionFile(sessionFolder(root, sessionUuid(id))) !== undefined)
    if (!(await this.openFirst(known))) await this.create(sessions.length === 0)
    await this.shown
    if (owner.owners.length === 0 && !this.disposed) api.toast(`To supervise your agents in "${mainGroup}", run in a terminal: ${linkCommandOf(opencode)}`)
  }

  // spec: spec/architecture.md#opencode-plugin-start
  private async openFirst(known: SessionInfo[]): Promise<boolean> {
    for (const {id} of known) {
      if (this.disposed) return true
      const session = this.session(id)
      try {
        await session.link.connect()
        return true
      } catch (error) {
        if (!(error instanceof SocketError && error.status === otherProcessStatus)) throw error
        this.close(id)
      }
    }
    return false
  }

  // spec: spec/architecture.md#opencode-plugin-start
  private async create(first: boolean): Promise<void> {
    const {api} = this.context
    if (this.terminal) {
      if (!first) return
      await this.shown
    }
    if (this.disposed || this.sessions.size > 0) return
    const {id} = await api.post<SessionInfo>("/session")
    if (this.disposed) return
    this.open(id)
    if (this.terminal) await api.post("/tui/select-session", {sessionID: id})
  }

  // spec: spec/architecture.md#opencode-plugin-hooks
  hooks(): Hooks {
    const {calls} = this.context
    const tools = [...definitions, replyTool]
    const schemas = new Map(tools.map(({name, inputSchema}) => [`${toolPrefix}${name}`, inputSchema]))
    return {
      event: async ({event}) => {
        this.observe(event)
        this.guard(event.type, () => this.onEvent(event))
      },
      "chat.message": async ({sessionID}, {message, parts}) => this.guard("prompt", () => this.onPrompt(sessionID, message.model, parts)),
      "tool.execute.before": (call, {args}) => calls.call(call, fieldsOf(args)),
      "shell.env": (call, {env}) => calls.command(call, env),
      "experimental.chat.system.transform": async ({sessionID}, {system}) => {
        if (sessionID === undefined || this.sessionOf(sessionID) === undefined) return
        const base = instructions(opencode.agent, "SimpleX service")
        system.push(this.sessions.has(sessionID) ? `${base}\n\n${channelInstructions}` : base)
      },
      "tool.definition": async ({toolID}, output) => {
        const schema = schemas.get(toolID)
        if (schema !== undefined) output.jsonSchema = schema
        const names = fieldsOf(fieldsOf(output.jsonSchema).properties ?? fieldsOf(output.parameters).fields)
        if (Object.keys(names).length > 0) this.toolFields.set(toolID, Object.keys(names))
      },
      tool: Object.fromEntries(tools.map(tool => [`${toolPrefix}${tool.name}`, {description: tool.description, args: {...(tool.inputSchema.properties as Fields)}, execute: (args, context) => this.call(tool, args, context)}])),
      dispose: async () => {
        this.disposed = true
        for (const session of this.sessions.values()) session.close()
      },
    }
  }

  private guard(context: string, work: () => void | Promise<void>): void {
    Promise.resolve()
      .then(() => (this.disposed ? undefined : work()))
      .catch(error => logError(`opencode ${context}`, error))
  }

  // spec: spec/architecture.md#opencode-plugin-open
  private session(id: string): Session {
    const session = this.sessions.get(id) ?? new Session(this.context, id)
    this.sessions.set(id, session)
    return session
  }

  // spec: spec/architecture.md#opencode-plugin-open
  private open(id: string): Session {
    const session = this.session(id)
    session.link.start()
    return session
  }

  // spec: spec/architecture.md#opencode-plugin-open
  private close(id: string): void {
    this.sessions.get(id)?.close()
    this.sessions.delete(id)
  }

  // spec: spec/architecture.md#opencode-plugin-open
  private sessionOf(id: string): Session | undefined {
    const child = this.children.get(id)
    return child === undefined ? this.sessions.get(id) : this.sessionOf(child.parent)
  }

  // spec: spec/architecture.md#opencode-plugin-onevent
  private observe(event: OpencodeEvent): void {
    const {calls} = this.context
    switch (event.type) {
      case "message.updated": {
        const {sessionID, role, agent} = event.properties.info
        return role === "assistant" && agent !== undefined ? calls.message(sessionID, agent) : undefined
      }
      case "message.part.updated": {
        const {id, sessionID, tool, callID, state} = event.properties.part
        if (tool === "task" && state !== undefined) {
          if (isEnded(state)) calls.taskEnded(id)
          else calls.taskStarted(id)
        }
        return callID !== undefined && state !== undefined && isEnded(state) ? calls.ended(sessionID, callID, state.time?.end ?? 0) : undefined
      }
      case "permission.asked":
        return calls.asked(event.properties)
      case "permission.replied":
        return calls.replied(event.properties)
      case "session.idle":
        return calls.idle(event.properties.sessionID)
      case "session.deleted":
        return calls.idle(event.properties.info.id)
    }
  }

  // spec: spec/architecture.md#opencode-plugin-onevent
  private onEvent(event: OpencodeEvent): void | Promise<void> {
    switch (event.type) {
      case "session.created": {
        const {id, parentID, agent} = event.properties.info
        if (parentID === undefined) this.open(id)
        else this.children.set(id, {parent: parentID, agent: agent ?? "subagent"})
        return
      }
      case "session.deleted": {
        const {id} = event.properties.info
        this.sessionOf(id)?.withdraw(({sessionID}) => sessionID === id)
        this.children.delete(id)
        return this.close(id)
      }
      case "session.status":
        return this.sessions.get(event.properties.sessionID)?.status(event.properties.status)
      case "session.idle": {
        const {sessionID} = event.properties
        this.sessionOf(sessionID)?.withdraw(ask => ask.sessionID === sessionID)
        return this.sessions.get(sessionID)?.idle()
      }
      case "session.error": {
        const {sessionID, error} = event.properties
        return sessionID === undefined || error === undefined ? undefined : this.sessions.get(sessionID)?.error(error)
      }
      case "session.compacted":
        return this.sessions.get(event.properties.sessionID)?.compacted()
      case "message.updated":
        return this.sessions.get(event.properties.info.sessionID)?.message(event.properties.info)
      case "message.part.delta":
        return this.sessions.get(event.properties.sessionID)?.delta(event.properties)
      case "message.part.updated":
        return this.onPart(event.properties.part)
      case "permission.asked":
        return this.onPermission(event.properties)
      case "question.asked":
        return this.onQuestion(event.properties)
      case "permission.replied":
      case "question.replied":
      case "question.rejected":
        return this.sessionOf(event.properties.sessionID)?.answered(event.properties.requestID)
    }
  }

  // spec: spec/architecture.md#opencode-plugin-onprompt
  private async onPrompt(id: string, model: {modelID: string; variant?: string} | undefined, parts: Part[]): Promise<void> {
    if (!this.sessions.has(id) && !this.children.has(id)) {
      const {parentID, agent} = await this.context.api.get<SessionInfo>(`/session/${id}`)
      if (this.disposed) return
      if (parentID !== undefined) this.children.set(id, {parent: parentID, agent: agent ?? "subagent"})
      else this.open(id)
    }
    const text = parts.flatMap(part => (part.type === "text" && part.synthetic !== true && part.text !== undefined ? [part.text] : [])).join("\n")
    this.sessions.get(id)?.prompt(text, model)
  }

  // spec: spec/architecture.md#opencode-plugin-onpart
  private onPart(part: Part): void {
    const {id, sessionID, callID, tool, state} = part
    const session = this.sessionOf(sessionID)
    if (session === undefined) return
    const child = this.children.has(sessionID) ? sessionID : undefined
    if (part.type === "text" && child === undefined) return session.text(part)
    if (part.type !== "tool" || tool === undefined || state === undefined) return
    if (callID !== undefined && isEnded(state) && this.context.calls.known(sessionID, callID) === undefined) session.withdraw(ask => ask.sessionID === sessionID && ask.callID === callID)
    if (tool === "task") return session.task({id, tool, state})
    if (tool === "question" || tool.startsWith(toolPrefix)) return
    session.step({id, tool, state}, child)
  }

  // spec: spec/architecture.md#opencode-plugin-onpermission
  private async onPermission(request: PermissionAsked): Promise<void> {
    const {id, sessionID, permission, patterns, metadata, tool} = request
    const session = this.sessionOf(sessionID)
    if (session === undefined) return
    const {api, calls} = this.context
    const reply = (body: Fields): Promise<unknown> => api.post(`/permission/${id}/reply`, body)
    const allow = async (): Promise<unknown> => {
      const failed = await calls.recheck(sessionID, tool?.callID ?? "").then(() => undefined, errorText)
      if (failed === undefined) return reply({reply: "once"})
      session.refuse(failed)
      return reply({reply: "reject", message: failed})
    }
    const onceOnly = onceOnlyPermissions.includes(permission)
    if (!onceOnly && session.link.approvedBy(permission) !== undefined) {
      allow().catch(error => logError("opencode permission", error))
      return
    }
    const call = tool === undefined ? {tool: "", input: {}} : calls.known(sessionID, tool.callID)
    const names = this.toolFields.get(call?.tool ?? "")
    const input = call === undefined || names === undefined ? call?.input : Object.fromEntries(Object.entries(call.input).filter(([name]) => names.includes(name)))
    const showsDiff = stringOf(metadata.diff) === undefined || (await calls.mayShow(request, changedPaths(metadata)).catch(() => false))
    if (!calls.isPending(id)) return
    const card = {...permissionCard(permission, patterns, metadata, input ?? {}, showsDiff), ...(input === undefined ? {terminalOnly: true as const} : {})}
    const agent = this.children.get(sessionID)?.agent
    session.ask(id, {
      sessionID,
      callID: tool?.callID,
      prompt: {kind: "tool", tool: permission, ...card, ...(agent === undefined ? {} : {agent}), ...(onceOnly ? {onceOnly} : {})},
      answer: decision => (decision.behavior === "allow" ? allow() : reply({reply: "reject", message: decision.message})),
      withdraw: () => reply({reply: "reject"}),
    })
  }

  // spec: spec/architecture.md#opencode-plugin-onquestion
  private onQuestion({id, sessionID, questions, tool}: QuestionAsked): void {
    const {api} = this.context
    const reject = (): Promise<unknown> => api.post(`/question/${id}/reject`)
    const answer = (answers: string[]): Promise<unknown> => {
      const isTaken = questions.every(({custom, options}, i) => custom !== false || options.some(({label}) => label === answers[i]))
      return isTaken ? api.post(`/question/${id}/reply`, {answers: answers.map(text => [text])}) : reject()
    }
    this.sessionOf(sessionID)?.ask(id, {
      sessionID,
      callID: tool?.callID,
      prompt: {kind: "question", questions: questions.map(({question, options, multiple}) => ({question, options: options.map(({label, description}) => ({label, description: description ?? ""})), multiSelect: multiple === true}))},
      answer: decision => (decision.behavior === "allow" ? answer(questions.map(({question}) => decision.answers?.[question] ?? "")) : reject()),
      withdraw: reject,
    })
  }

  // spec: spec/architecture.md#opencode-plugin-call
  private async call({name, inputSchema}: ToolDefinition, args: unknown, {sessionID, abort, ask}: ToolContext): Promise<string> {
    const session = this.sessionOf(sessionID)
    if (session === undefined) throw new Error("This session has no SimpleX group.")
    const checked = await fromJsonSchema(inputSchema as JsonSchemaType)["~standard"].validate(args)
    if (checked.issues !== undefined) throw new Error(checked.issues.map(({message}) => message).join("\n"))
    await ask({permission: `${toolPrefix}${name}`, patterns: ["*"], always: ["*"], metadata: {}})
    const called = await session.link.call(name, args, {signal: abort, progress: () => undefined})
    const text = called?.content.map(part => (part.type === "text" ? part.text : "")).join("\n") ?? "Cancelled."
    if (called === undefined || called.isError === true) throw new Error(text)
    return text
  }
}

// spec: spec/architecture.md#opencode-session
export class Session {
  readonly link: ServiceLink
  private readonly uuid: string
  private readonly record: string
  private queue: Promise<unknown> = Promise.resolve()
  private prompts: Promise<unknown> = Promise.resolve()
  private turn: Turn = {state: "idle"}
  private attached = false
  private model?: string
  private effort?: string
  private readonly texts = new Map<string, {index: number; rest: string}>()
  private readonly steps = new Map<string, "pending" | "running">()
  private readonly tasks = new Set<string>()
  private readonly agents = new Map<string, AgentStart>()
  private readonly asks = new Map<string, {ask: Ask; controller: AbortController}>()

  constructor(
    private readonly context: SessionContext,
    private readonly id: string,
  ) {
    const {client, root, directory, config, spawn} = context
    this.uuid = sessionUuid(id)
    const folder = join(root, "_records")
    mkdirSync(folder, {recursive: true, mode: 0o700})
    this.record = join(folder, `${this.uuid}.json`)
    if (!existsSync(this.record)) writeFileSync(this.record, JSON.stringify({status: "idle"}), {mode: 0o600})
    this.link = new ServiceLink(client, {id: this.uuid, pid: process.pid, project: directory, config, record: this.record}, {spawnService: spawn, version}, line => this.onLine(line as AttachLine))
  }

  close(): void {
    for (const {controller} of this.asks.values()) controller.abort()
    this.asks.clear()
    this.attached = false
    this.link.close()
  }

  // spec: spec/architecture.md#opencode-session-post
  private post(turn: Omit<TurnRequest, "id">, read: () => Promise<Partial<TurnRequest>> = async () => ({})): void {
    const known = {id: this.uuid, at: Date.now(), ...turn}
    const send = async (): Promise<void> => {
      const request = {...known, ...(await read())}
      await this.reach(() => this.context.client.request("POST", "/turn", request), turnAttempts)
    }
    this.queue = this.queue.then(send).catch(error => this.log(error))
  }

  // spec: spec/architecture.md#opencode-session-reach
  private async reach<T>(work: () => Promise<T>, attempts = Infinity, signal?: AbortSignal): Promise<T | undefined> {
    let delay = this.context.retryMs
    for (let attempt = 1; ; attempt++) {
      try {
        await this.link.connect()
        return await work()
      } catch (error) {
        if (signal?.aborted === true) return undefined
        const retried = !(error instanceof ProtocolError) && (!(error instanceof SocketError) || restartStatuses.includes(error.status))
        if (!retried || attempt >= attempts) throw error
        this.log(error)
        await wait(delay)
        delay = Math.min(delay * 2, lastRetry)
      }
    }
  }

  // spec: spec/architecture.md#opencode-session-reach
  private log(error: unknown): void {
    logError(`opencode session ${this.id}`, error)
  }

  // spec: spec/architecture.md#opencode-session-ask
  ask(requestId: string, ask: Ask): void {
    const controller = new AbortController()
    this.asks.set(requestId, {ask, controller})
    this.writeRecord()
    const request = {id: this.uuid, at: Date.now(), ...ask.prompt}
    const asked = async (): Promise<Decision | undefined> => {
      let decision: Decision | undefined
      await this.context.client.stream("/ask", request, line => (decision = (line as AskLine).decision), controller.signal)
      return decision
    }
    this.queue
      .then(() => this.reach(asked, Infinity, controller.signal))
      .then(decision => {
        if (!this.asks.has(requestId)) return undefined
        if (decision === undefined) return this.post({note: `⏸️ opencode waits for an answer in its terminal: ${ask.prompt.kind === "tool" ? ask.prompt.tool : "a question"}`, alert: true})
        this.asks.delete(requestId)
        this.writeRecord()
        return ask.answer(decision)
      })
      .catch(error => this.log(error))
  }

  // spec: spec/architecture.md#opencode-session-ask
  refuse(reason: string): void {
    this.post({note: `⛔ The approval was not sent to opencode: ${shortened(firstLine(reason))}`, alert: true})
  }

  // spec: spec/architecture.md#opencode-session-ask
  answered(requestId: string): void {
    this.asks.get(requestId)?.controller.abort()
    if (this.asks.delete(requestId)) this.writeRecord()
  }

  // spec: spec/architecture.md#opencode-session-ask
  withdraw(isOver: (ask: Ask) => boolean): void {
    for (const [requestId, {ask}] of this.asks) {
      if (!isOver(ask)) continue
      this.answered(requestId)
      ask.withdraw().catch(error => (/NotFound/.test(errorText(error)) ? undefined : this.log(error)))
    }
  }

  // spec: spec/architecture.md#opencode-session-online
  private onLine({prompt}: AttachLine): void {
    if (!this.attached) {
      this.attached = true
      this.writeRecord()
    }
    if (prompt === undefined) return
    this.prompts = this.prompts.then(() => this.send(channelTag(prompt))).catch(error => {
      this.log(error)
      this.post({note: `⛔ opencode did not take the prompt: ${shortened(firstLine(errorText(error)))}`, alert: true})
    })
  }

  // spec: spec/architecture.md#opencode-session-online
  private async send(text: string): Promise<void> {
    const prompt = await this.context.api.prompt(this.id)
    if (this.turn.state === "idle") this.turn = {state: "idle", promptedAt: Date.now()}
    await prompt(text)
  }

  // spec: spec/architecture.md#opencode-session-prompt
  prompt(text: string, model: {modelID: string; variant?: string} | undefined): void {
    const switched = model !== undefined && this.model !== undefined && model.modelID !== this.model
    this.model = model?.modelID ?? this.model
    this.effort = model?.variant ?? (this.effort === undefined ? undefined : "default")
    const midTurn = this.turn.state === "running"
    if (this.turn.state === "idle") this.turn = {state: "idle", promptedAt: Date.now()}
    if (text !== "") this.post({prompt: cut(text), typed: true, midTurn, model: model?.modelID, switched: switched || undefined, effort: this.effort})
  }

  // spec: spec/architecture.md#opencode-session-turn
  status(status: Status): void {
    if (status.type === "idle") return
    const turn = this.turn.state === "running" ? this.turn : this.startTurn(this.turn.promptedAt)
    if (status.type === "busy" || status.message === turn.retryNote) return
    turn.retryNote = status.message
    this.post({note: `⏳ opencode tries again: ${shortened(firstLine(status.message))}`})
  }

  // spec: spec/architecture.md#opencode-session-turn
  private startTurn(promptedAt: number | undefined): RunningTurn {
    const turn: RunningTurn = {state: "running", since: promptedAt ?? Date.now(), prompted: promptedAt !== undefined, end: {type: "answer"}, answer: {message: "", text: ""}, summaries: new Set(), tokens: new Map()}
    this.turn = turn
    this.writeRecord()
    return turn
  }

  // spec: spec/architecture.md#opencode-session-turn
  interrupted(): void {
    if (this.turn.state === "running") this.turn.end = {type: "interrupted"}
  }

  // spec: spec/architecture.md#opencode-session-turn
  error({name, data}: SessionError): void {
    if (name === "MessageAbortedError") return this.interrupted()
    const failure: Failure = {error: name, text: shortened(firstLine(data?.message ?? "")), autoContinue: false, menu: false}
    if (this.turn.state === "running") {
      if (this.turn.end.type !== "failure") this.turn.end = {type: name === "ContextOverflowError" ? "overflow" : "failure", failure}
    } else if (this.turn.promptedAt === undefined) this.log(new Error(`${name}: ${failure.text}`))
    else {
      this.turn = {state: "idle"}
      this.post({failure})
    }
  }

  // spec: spec/architecture.md#opencode-session-turn
  compacted(): void {
    if (this.turn.state === "running" && this.turn.end.type === "overflow") this.turn.end = {type: "answer"}
    this.post({note: "⚙️ Context summarised"})
  }

  // spec: spec/architecture.md#opencode-session-turn
  idle(): void {
    const {turn} = this
    if (turn.state === "idle") return
    const {answer} = turn
    const counts = [...turn.tokens.values()]
    this.turn = {state: "idle"}
    this.writeRecord()
    switch (turn.end.type) {
      case "interrupted":
        return this.post({note: "⏹️ Interrupted in opencode"})
      case "overflow":
      case "failure":
        return this.post({failure: turn.end.failure})
      case "answer": {
        if (!turn.prompted && answer.text === "") return
        const at = Date.now()
        const written = counts.reduce((sum, {output}) => sum + output, 0)
        const usage = usageText(at - turn.since, written, counts.at(-1)?.context ?? 0)
        if (answer.text === "") this.post({note: "⏹️ opencode ended the turn without an answer", alert: true})
        this.post({at, answer: cut(answer.text), model: this.model}, async () => ({usage: `${usage}${await this.costText()}`}))
      }
    }
  }

  // spec: spec/architecture.md#opencode-session-cost
  private async costText(): Promise<string> {
    try {
      const cost = await this.context.api.cost(this.id)
      return cost === 0 ? "" : ` · session cost ${(cost < 0.01 ? smallAmount : amount).format(cost)}`
    } catch (error) {
      this.log(error)
      return ""
    }
  }

  // spec: spec/architecture.md#opencode-session-message
  message({id, role, summary, modelID, tokens}: MessageInfo): void {
    const {turn} = this
    if (role !== "assistant" || turn.state === "idle") return
    if (summary === true) {
      turn.summaries.add(id)
      return
    }
    if (turn.answer.message !== id) turn.answer = {message: id, text: ""}
    this.model = modelID ?? this.model
    if (tokens !== undefined) turn.tokens.set(id, {output: tokens.output + tokens.reasoning, context: tokens.input + tokens.cache.read + tokens.cache.write})
  }

  // spec: spec/architecture.md#opencode-session-text
  text({id, messageID, text = "", time, synthetic}: Part): void {
    const {turn} = this
    if (turn.state === "idle" || time === undefined || synthetic === true || turn.summaries.has(messageID)) return
    const known = this.texts.get(id) ?? {index: 0, rest: ""}
    this.texts.set(id, known)
    if (time.end === undefined) return
    this.texts.delete(id)
    this.post({text: {message: id, index: known.index, final: true, delta: known.index === 0 ? text : known.rest}})
    turn.answer = {message: messageID, text}
  }

  // spec: spec/architecture.md#opencode-session-text
  delta({partID, field, delta}: {partID: string; field: string; delta: string}): void {
    const known = this.texts.get(partID)
    if (known === undefined || field !== "text") return
    known.rest += delta
    const end = known.rest.lastIndexOf("\n") + 1
    if (end === 0) return
    this.post({text: {message: partID, index: known.index++, final: false, delta: known.rest.slice(0, end)}})
    known.rest = known.rest.slice(end)
  }

  // spec: spec/architecture.md#opencode-session-step
  step({id, tool, state}: ToolPart, child: string | undefined): void {
    const {status, input = {}, error, time} = state
    const known = this.steps.get(id)
    if (known === undefined && (isEnded(state) || (child === undefined && this.turn.state === "idle"))) return
    const text = shortened(stepText(...stepTool(tool, input), this.context.directory))
    const agent = child === undefined ? undefined : this.agents.get(child)
    const post = (step: {id: string; text: string; end?: true}): void => {
      if (child === undefined) this.post({step: {...step, text: small(step.text)}})
      else if (agent !== undefined) this.post({agent: {id: child, agent, step}})
    }
    if (!isEnded(state)) {
      if (status === "running" && known !== "running") post({id, text})
      this.steps.set(id, status === "running" || known === "running" ? "running" : "pending")
      return
    }
    this.steps.delete(id)
    const outcome = status === "completed" ? "" : error?.includes("aborted") ? " ⏹️" : " ❌"
    post({id, text: `${text}${outcome}${time?.end === undefined ? "" : ` ${duration(time.end - time.start)}`}`, end: true})
  }

  // spec: spec/architecture.md#opencode-session-task
  task({id: toolUse, state}: ToolPart): void {
    const {status, input = {}, output, error, metadata, time} = state
    const child = stringOf(metadata?.sessionId)
    if (child !== undefined && status === "running") this.agentStarted(toolUse, child, stringOf(input.subagent_type) ?? "agent", stringOf(input.description) ?? "")
    else if (isEnded(state)) this.agentEnded(toolUse, child, status === "completed", /<task_result>\n?([\s\S]*?)<\/task_result>/.exec(output ?? "")?.[1] ?? error ?? "", time?.end === undefined ? undefined : time.end - time.start)
  }

  // spec: spec/architecture.md#opencode-session-task
  agentStarted(toolUse: string, child: string, type: string, description: string): void {
    if (this.tasks.has(toolUse)) return
    this.tasks.add(toolUse)
    const agent: AgentStart = {role: "subagent", type, description: shortened(firstLine(description)), toolUse, transcript: ""}
    this.agents.set(child, agent)
    this.post({agent: {id: child, agent, start: true}})
  }

  // spec: spec/architecture.md#opencode-session-task
  agentEnded(toolUse: string, child: string | undefined, completed: boolean, report: string, ms: number | undefined): void {
    if (!this.tasks.delete(toolUse)) return
    const agent = child === undefined ? undefined : this.agents.get(child)
    if (child !== undefined) this.agents.delete(child)
    this.post({...(child === undefined || agent === undefined ? {} : {agent: {id: child, agent, stop: shortened(firstLine(report))}}), task: {toolUse, status: completed ? "completed" : "failed", ms}})
  }

  // spec: spec/architecture.md#opencode-session-turn
  private writeRecord(): void {
    if (!this.attached) return
    const status = this.asks.size > 0 ? "waiting" : this.turn.state === "running" ? "busy" : "idle"
    writeFileSync(`${this.record}.tmp`, JSON.stringify({status}), {mode: 0o600})
    renameSync(`${this.record}.tmp`, this.record)
  }
}

// spec: spec/architecture.md#opencode-steptool
function stepTool(tool: string, input: Fields): [string, Fields] {
  return [own(claudeTools, tool) ?? tool, {...input, file_path: input.filePath ?? input.file_path ?? input.path}]
}

// spec: spec/architecture.md#opencode-steptool
function isEnded({status}: ToolState): boolean {
  return status === "completed" || status === "error"
}

// spec: spec/architecture.md#opencode-plugin-onpermission
export function permissionCard(permission: string, patterns: string[], metadata: Fields, input: Fields, showsDiff = true): PermissionCard {
  const {command, filepath, files} = metadata
  const description = visible(shortened(firstLine(stringOf(input.description) ?? "")))
  const diff = visible(stringOf(metadata.diff) ?? "")
  const changes = Array.isArray(files) ? files.map(changeLine) : []
  const subject = changes.length > 0 ? changes : [command, filepath].flatMap(value => stringOf(value) ?? []).slice(0, 1)
  const shown = [...(typeof command === "string" ? ["command"] : []), ...(subject.length > 0 ? ["filePath"] : []), ...((diff !== "" && showsDiff) || permission === "external_directory" ? diffFields : []), ...(description !== "" && description === input.description ? ["description"] : [])]
  const given = permission === "doom_loop" ? fieldsOf(metadata.input) : input
  const fields = Object.entries(given).flatMap(([field, value]) => (permission !== "doom_loop" && shown.includes(field) ? [] : [`${fieldName(field)}: ${stringOf(value) ?? JSON.stringify(value)}`]))
  const repeated = permission === "doom_loop" ? [`${stringOf(metadata.tool) ?? "tool"}, called again with the same input:`] : []
  const entries = [...(permission === "external_directory" ? patterns : []), ...subject, ...repeated, ...fields].filter(entry => entry !== "")
  const request = visible((entries.length > 0 ? entries : patterns).map(entry => entry.replaceAll("\n", "\n  ")).join("\n"))
  if (!fits(`${permission}\n${request}`, maxRequestBytes, maxRequestLines)) return {description: "", preview: `${request.split("\n").slice(0, maxCutLines).join("\n").slice(0, maxCutLength)}\n…`, terminalOnly: true}
  if (diff === "") return {description, preview: request}
  return {description, preview: `${request}\n${showsDiff && fits(diff, maxDiffBytes, maxDiffLines) ? diff : `A diff of ${diff.split("\n").length} lines is not shown.`}`}
}

// spec: spec/architecture.md#opencode-plugin-onpermission
function fieldName(field: string): string {
  return /^[\w.$-]+$/.test(field) ? field : JSON.stringify(field)
}

// spec: spec/architecture.md#opencode-plugin-onpermission
function visible(text: string): string {
  return text
    .replaceAll("`", "ˋ")
    .replace(/[^\n\t\P{C}]|[\p{Zl}\p{Zp}\p{Default_Ignorable_Code_Point}⠀]|(?! )\p{Zs}/gu, char => `\\u{${char.codePointAt(0)!.toString(16)}}`)
    .replace(/[ \t]{40,}/g, blanks => ` \\u{20}×${blanks.length} `)
}

// spec: spec/architecture.md#opencode-plugin-onpermission
function changedPaths({filepath, files}: Fields): string[] {
  return Array.isArray(files) ? files.map(fieldsOf).flatMap(({filePath, movePath}) => [filePath, movePath].flatMap(path => stringOf(path) ?? [])) : [stringOf(filepath) ?? ""]
}

// spec: spec/architecture.md#opencode-plugin-onpermission
function fits(text: string, bytes: number, lines: number): boolean {
  return Buffer.byteLength(JSON.stringify(text)) <= bytes && text.split("\n").length <= lines
}

// spec: spec/architecture.md#opencode-plugin-onpermission
function changeLine(change: unknown): string {
  const {type, filePath, movePath} = fieldsOf(change)
  const isReplaced = (path: unknown): boolean => typeof path === "string" && existsSync(path)
  const kind = type === "add" && isReplaced(filePath) ? "replace" : (stringOf(type) ?? "change")
  return `${kind} ${stringOf(filePath) ?? ""}${typeof movePath === "string" ? ` → ${movePath}${isReplaced(movePath) ? ", replaced" : ""}` : ""}`
}

// spec: spec/architecture.md#opencode-plugin-onpermission
export function fieldsOf(value: unknown): Fields {
  return typeof value === "object" && value !== null ? (value as Fields) : {}
}
