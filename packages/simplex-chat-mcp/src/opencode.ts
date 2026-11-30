import {createHash} from "crypto"
import {appendFileSync, mkdirSync, renameSync, writeFileSync} from "fs"
import {join} from "path"
import {JsonSchemaType, fromJsonSchema} from "@modelcontextprotocol/server"
import {ProtocolError, ServiceClient, SpawnService, serviceCommand, spawnService} from "./client"
import {Config, ConfigError, configVariables, readConfig} from "./config"
import {createDataFolder, dataRoot, logFile, readSessionFile, sessionFolder} from "./files"
import {cut, firstLine, inputPreview, maxPreview, shortened, small, stepText, usageText} from "./hook"
import {opencode} from "./host"
import {errorText, logError, logErrorsTo, oneLine} from "./log"
import {duration} from "./messages"
import {AskLine, AttachLine, Decision, Prompt, StatusReply, TurnRequest} from "./protocol"
import {ServiceLink, channelInstructions} from "./session"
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
}

// spec: spec/architecture.md#opencode-host-api
export interface ToolContext {
  sessionID: string
  abort: AbortSignal
  ask(request: {permission: string; patterns: string[]; always: string[]; metadata: Fields}): Promise<void>
}

// spec: spec/architecture.md#opencode-host-api
export interface Hooks {
  event?: (input: {event: {type: string; properties: any}}) => Promise<void>
  "chat.message"?: (input: {sessionID: string; variant?: string}, output: {message: {model?: {modelID: string}}; parts: Part[]}) => Promise<void>
  "tool.execute.before"?: (input: {sessionID: string; callID: string}, output: {args?: Fields}) => Promise<void>
  "experimental.chat.system.transform"?: (input: {sessionID?: string}, output: {system: string[]}) => Promise<void>
  "tool.definition"?: (input: {toolID: string}, output: {jsonSchema?: unknown}) => Promise<void>
  tool?: {[name: string]: {description: string; args: Fields; execute: (args: unknown, context: ToolContext) => Promise<string>}}
  dispose?: () => Promise<void>
}

// spec: spec/architecture.md#opencode-host-api
interface Part {
  id: string
  type: string
  messageID: string
  sessionID: string
  text?: string
  synthetic?: boolean
  time?: {start: number; end?: number}
  tool?: string
  state?: {status: string; input?: Fields; output?: string; error?: string; metadata?: Fields; time?: {start: number; end?: number}}
}

// spec: spec/architecture.md#opencode-host-api
interface SessionInfo {
  id: string
  parentID?: string
  directory: string
  agent?: string
  model?: {id: string; providerID: string; variant?: string}
  cost?: number
  time: {updated: number}
}

// spec: spec/architecture.md#opencode-host-api
interface AssistantMessage {
  id: string
  role: string
  modelID?: string
  tokens?: {input: number; output: number; reasoning: number; cache: {read: number; write: number}}
}

// spec: spec/architecture.md#opencode-host-api
interface PermissionAsked {
  id: string
  sessionID: string
  permission: string
  patterns: string[]
  metadata: Fields
  tool?: {callID: string}
}

// spec: spec/architecture.md#opencode-host-api
interface QuestionAsked {
  id: string
  sessionID: string
  questions: {question: string; options: {label: string; description: string}[]; multiple?: boolean}[]
}

// spec: spec/architecture.md#opencode-plugin
export interface PluginDeps {
  spawnService: (env: NodeJS.ProcessEnv) => SpawnService
  argv: string[]
  retryMs: number
  selectMs: number
}

const defaultDeps: PluginDeps = {spawnService: env => root => spawnService(root, serviceCommand(), env), argv: process.argv, retryMs: 1_000, selectMs: 2_000}

const toolPrefix = "simplex_"
// spec: spec/architecture.md#opencode-attended
const attendedCommands = ["serve", "web"]
// spec: spec/architecture.md#opencode-steptool
const hiddenTools = ["task", "question"]
// spec: spec/architecture.md#opencode-steptool
const claudeTools: {[tool: string]: string} = {bash: "Bash", read: "Read", edit: "Edit", write: "Write", grep: "Grep", glob: "Glob", webfetch: "WebFetch", websearch: "WebSearch"}
// spec: spec/architecture.md#opencode-plugin
const toastMs = 30_000
// spec: spec/architecture.md#opencode-plugin
const maxKnown = 200
// spec: spec/architecture.md#opencode-session-cost
const amount = new Intl.NumberFormat("en-US", {style: "currency", currency: "USD"})
// spec: spec/architecture.md#opencode-session-cost
const smallAmount = new Intl.NumberFormat("en-US", {style: "currency", currency: "USD", maximumSignificantDigits: 2})
// spec: spec/architecture.md#opencode-session-reach
const turnAttempts = 5
// spec: spec/architecture.md#opencode-session-reach
const lastRetry = 30_000
// spec: spec/architecture.md#opencode-session-reach
const retriedStatuses = [409, 503]

// spec: spec/architecture.md#opencode-plugin
export async function opencodePlugin({client, directory}: PluginInput, options: Fields = {}, env: NodeJS.ProcessEnv = process.env, deps: Partial<PluginDeps> = {}): Promise<Hooks> {
  const {spawnService, argv, retryMs, selectMs} = {...defaultDeps, ...deps}
  if (!attended(argv)) return {}
  const serviceEnv = {...defined(env, name => !Object.values<string>(configVariables).includes(name)), SIMPLEX_MCP_HOST: "opencode", ...optionVariables(options)}
  const root = dataRoot(serviceEnv)
  createDataFolder(root)
  logErrorsTo(line => appendFileSync(logFile(root), line, {mode: 0o600}))
  const api = new Api(client._client)
  let config: Config
  try {
    config = readConfig(serviceEnv)
  } catch (error) {
    if (!(error instanceof ConfigError)) throw error
    setTimeout(() => api.toast(error.message))
    return {}
  }
  const plugin = new Plugin(api, ServiceClient.forRoot(root, opencode), root, directory, config, spawnService(serviceEnv), retryMs, selectMs, inTerminal(argv))
  setTimeout(() =>
    plugin.start().catch(error => {
      if (plugin.disposed) return
      logError("opencode start", error)
      api.toast(errorText(error))
    }),
  )
  return plugin.hooks()
}

// spec: spec/architecture.md#opencode-attended
function attended(argv: string[]): boolean {
  return inTerminal(argv) || attendedCommands.includes(argv[2])
}

// spec: spec/architecture.md#opencode-attended
function inTerminal([, script = ""]: string[]): boolean {
  return /[\\/]tui[\\/]worker\.js$/.test(script)
}

// spec: spec/architecture.md#opencode-optionvariables
function optionVariables({main_group, approve, expire_hours}: Fields): NodeJS.ProcessEnv {
  const text = (value: unknown): string | undefined => (value === undefined ? undefined : String(value))
  return defined({[configVariables.mainGroup]: text(main_group), [configVariables.approve]: text(approve), [configVariables.expireHours]: text(expire_hours)})
}

// spec: spec/architecture.md#opencode-optionvariables
function defined(variables: NodeJS.ProcessEnv, included: (name: string) => boolean = () => true): NodeJS.ProcessEnv {
  return Object.fromEntries(Object.entries(variables).filter(([name, value]) => value !== undefined && included(name)))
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
  return `<channel source="plugin:simplex:simplex"${shown}>\n${text.replace(/<(\/?channel)/gi, "&lt;$1")}\n</channel>`
}

// spec: spec/architecture.md#opencode-channeltag
function attribute(value: string): string {
  return oneLine(value).replaceAll("&", "&amp;").replaceAll('"', "&quot;").replaceAll("<", "&lt;").replaceAll(">", "&gt;")
}

// spec: spec/architecture.md#opencode-api
class Api {
  constructor(private readonly http: Http) {}

  async get<T>(url: string): Promise<T> {
    return result(await this.http.get({url}), url)
  }

  async post<T>(url: string, body: unknown = {}): Promise<T> {
    return result(await this.http.post({url, body, headers: {"Content-Type": "application/json"}}), url)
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
  disposed = false
  private readonly sessions = new Map<string, Session>()
  private readonly children = new Map<string, {parent: string; agent: string}>()
  private readonly inputs = new Map<string, {description: string; preview: string}>()

  constructor(
    private readonly api: Api,
    private readonly client: ServiceClient,
    private readonly root: string,
    private readonly directory: string,
    private readonly config: Config,
    private readonly spawn: SpawnService,
    private readonly retryMs: number,
    private readonly selectMs: number,
    private readonly terminal: boolean,
  ) {}

  // spec: spec/architecture.md#opencode-plugin-start
  async start(): Promise<void> {
    const sessions = await this.api.get<SessionInfo[]>("/session")
    const known = sessions.filter(({id, parentID, directory}) => parentID === undefined && directory === this.directory && readSessionFile(sessionFolder(this.root, sessionUuid(id))) !== undefined)
    const newest = known.reduce<SessionInfo | undefined>((found, session) => (found === undefined || session.time.updated > found.time.updated ? session : found), undefined)
    const {id} = newest ?? (await this.api.post<SessionInfo>("/session"))
    const session = this.open(id)
    if (newest === undefined && this.terminal) setTimeout(() => this.select(id, session), this.selectMs).unref()
    await session.link.connect()
    const {owner, mainGroup} = await this.client.request<StatusReply>("GET", "/status")
    if (owner.owners.length === 0) this.api.toast(`To supervise your agents in "${mainGroup}", run in a terminal: ${opencode.commandPrefix}npx -y @simplex-chat/mcp@${version} link`)
  }

  // spec: spec/architecture.md#opencode-plugin-start
  private select(sessionID: string, session: Session): void {
    if (this.disposed || this.sessions.size > 1 || session.prompted) return
    this.api.post("/tui/select-session", {sessionID}).catch(error => logError("opencode start", error))
  }

  // spec: spec/architecture.md#opencode-plugin-hooks
  hooks(): Hooks {
    const tools = [...definitions, replyTool]
    const schemas = new Map(tools.map(({name, inputSchema}) => [`${toolPrefix}${name}`, inputSchema]))
    return {
      event: async ({event}) => this.guard(event.type, () => this.onEvent(event)),
      "chat.message": async ({sessionID, variant}, {message, parts}) => this.guard("prompt", () => this.onPrompt(sessionID, variant, message.model?.modelID, parts)),
      "tool.execute.before": async ({sessionID, callID}, {args = {}}) => keepLast(this.inputs, `${sessionID} ${callID}`, {description: stringOf(args.description) ?? "", preview: cut(inputPreview("", args), maxPreview)}),
      "experimental.chat.system.transform": async ({sessionID}, {system}) => {
        if (sessionID !== undefined && this.sessions.has(sessionID)) system.push(`${instructions(opencode.agent, "SimpleX service")}\n${channelInstructions}`)
      },
      "tool.definition": async ({toolID}, output) => {
        const schema = schemas.get(toolID)
        if (schema !== undefined) output.jsonSchema = schema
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
      .then(work)
      .catch(error => logError(`opencode ${context}`, error))
  }

  // spec: spec/architecture.md#opencode-plugin-open
  private open(id: string): Session {
    const opened = this.sessions.get(id)
    if (opened !== undefined) return opened
    const session = new Session(this.api, this.client, this.root, id, this.directory, this.config, this.spawn, this.retryMs)
    this.sessions.set(id, session)
    session.link.start()
    return session
  }

  // spec: spec/architecture.md#opencode-plugin-open
  private sessionOf(id: string): Session | undefined {
    const child = this.children.get(id)
    return child === undefined ? this.sessions.get(id) : this.sessionOf(child.parent)
  }

  // spec: spec/architecture.md#opencode-plugin-onevent
  private onEvent({type, properties}: {type: string; properties: any}): void {
    switch (type) {
      case "session.created": {
        const {id, parentID, agent} = properties.info as SessionInfo
        if (parentID === undefined) this.open(id)
        else keepLast(this.children, id, {parent: parentID, agent: agent ?? "subagent"})
        return
      }
      case "session.deleted": {
        const {id} = properties.info as SessionInfo
        this.sessions.get(id)?.close()
        this.sessions.delete(id)
        return
      }
      case "session.status":
        return this.sessions.get(properties.sessionID)?.status(properties.status.type)
      case "session.idle":
        return this.sessions.get(properties.sessionID)?.idle()
      case "session.error":
        return this.sessions.get(properties.sessionID)?.error(properties.error)
      case "session.compacted":
        return this.sessions.get(properties.sessionID)?.post({note: "⚙️ Context summarised"})
      case "message.updated":
        return this.sessions.get(properties.info.sessionID)?.message(properties.info)
      case "message.part.delta":
        return this.sessions.get(properties.sessionID)?.delta(properties)
      case "message.part.updated":
        return this.onPart(properties.part)
      case "permission.asked":
        return this.onPermission(properties)
      case "question.asked":
        return this.onQuestion(properties)
      case "permission.replied":
      case "question.replied":
      case "question.rejected":
        return this.sessionOf(properties.sessionID)?.answered(properties.requestID)
    }
  }

  // spec: spec/architecture.md#opencode-plugin-onprompt
  private async onPrompt(id: string, variant: string | undefined, model: string | undefined, parts: Part[]): Promise<void> {
    if (!this.sessions.has(id) && !this.children.has(id)) {
      const {parentID, agent} = await this.api.get<SessionInfo>(`/session/${id}`)
      if (parentID !== undefined) keepLast(this.children, id, {parent: parentID, agent: agent ?? "subagent"})
    }
    if (this.children.has(id)) return
    const text = parts.flatMap(part => (part.type === "text" && part.synthetic !== true && part.text !== undefined ? [part.text] : [])).join("\n")
    this.open(id).prompt(text, model, variant)
  }

  // spec: spec/architecture.md#opencode-plugin-onpart
  private onPart(part: Part): void {
    const session = this.sessionOf(part.sessionID)
    if (session === undefined) return
    const child = this.children.has(part.sessionID) ? part.sessionID : undefined
    if (part.type === "text" && child === undefined) return session.text(part)
    if (part.type !== "tool" || part.state === undefined || part.tool === undefined || part.tool.startsWith(toolPrefix)) return
    if (part.tool === "task") return session.task(part)
    if (hiddenTools.includes(part.tool)) return
    if (child === undefined) session.step(part, this.directory)
    else session.childStep(child, part, this.directory)
  }

  // spec: spec/architecture.md#opencode-plugin-onpermission
  private onPermission({id, sessionID, permission, patterns, metadata, tool}: PermissionAsked): void {
    const session = this.sessionOf(sessionID)
    if (session === undefined) return
    const reply = (decision: Decision): Promise<unknown> => this.api.post(`/permission/${id}/reply`, decision.behavior === "allow" ? {reply: "once"} : {reply: "reject", message: decision.message})
    if (session.link.approvedBy(permission) !== undefined) {
      reply({behavior: "allow"}).catch(error => logError("permission", error))
      return
    }
    const {description, preview: input} = this.inputs.get(`${sessionID} ${tool?.callID}`) ?? {description: "", preview: patterns.join("\n")}
    const preview = permissionPreview(permission, patterns, metadata) ?? input
    const agent = this.children.get(sessionID)?.agent
    session.ask(id, {kind: "tool", tool: permission, description, preview: cut(preview, maxPreview), ...(agent === undefined ? {} : {agent})}, reply)
  }

  // spec: spec/architecture.md#opencode-plugin-onquestion
  private onQuestion({id, sessionID, questions}: QuestionAsked): void {
    const prompt: Prompt = {kind: "question", questions: questions.map(({question, options, multiple}) => ({question, options: options.map(({label, description}) => ({label, description: description ?? ""})), multiSelect: multiple === true}))}
    this.sessionOf(sessionID)?.ask(id, prompt, decision =>
      decision.behavior === "allow"
        ? this.api.post(`/question/${id}/reply`, {answers: questions.map(({question}) => [decision.answers?.[question] ?? ""])})
        : this.api.post(`/question/${id}/reject`),
    )
  }

  // spec: spec/architecture.md#opencode-plugin-call
  private async call({name, inputSchema, action}: ToolDefinition, args: unknown, {sessionID, abort, ask}: ToolContext): Promise<string> {
    const session = this.sessionOf(sessionID)
    if (session === undefined) throw new Error("This session has no SimpleX group.")
    const checked = await fromJsonSchema(inputSchema as JsonSchemaType)["~standard"].validate(args)
    if (checked.issues !== undefined) throw new Error(checked.issues.map(({message}) => message).join("\n"))
    if (action && this.config.approve === "host") await ask({permission: `${toolPrefix}${name}`, patterns: ["*"], always: ["*"], metadata: args as Fields})
    const called = await session.link.call(name, args, {signal: abort, progress: () => undefined})
    const text = called?.content.map(part => (part.type === "text" ? part.text : "")).join("\n") ?? "Cancelled."
    if (called === undefined || called.isError === true) throw new Error(text)
    return text
  }
}

// spec: spec/architecture.md#opencode-session
class Session {
  readonly link: ServiceLink
  private readonly uuid: string
  private readonly record: string
  private queue: Promise<unknown> = Promise.resolve()
  private prompts: Promise<unknown> = Promise.resolve()
  prompted = false
  private busy = false
  private failed = false
  private turnAt?: number
  private model?: string
  private answer = {message: "", text: ""}
  private readonly tokens = new Map<string, {output: number; context: number}>()
  private readonly texts = new Map<string, {index: number; rest: string}>()
  private readonly steps = new Set<string>()
  private readonly tasks = new Set<string>()
  private readonly asks = new Map<string, AbortController>()

  constructor(
    private readonly api: Api,
    private readonly client: ServiceClient,
    root: string,
    private readonly id: string,
    directory: string,
    config: Config,
    spawn: SpawnService,
    private readonly retryMs: number,
  ) {
    this.uuid = sessionUuid(id)
    const folder = join(root, "_opencode")
    mkdirSync(folder, {recursive: true, mode: 0o700})
    this.record = join(folder, `${this.uuid}.json`)
    this.writeRecord("idle")
    this.link = new ServiceLink(client, {id: this.uuid, pid: process.pid, project: directory, config, record: this.record}, {spawnService: spawn, version}, line => this.onLine(line as AttachLine))
  }

  close(): void {
    for (const controller of this.asks.values()) controller.abort()
    this.asks.clear()
    this.link.close()
  }

  // spec: spec/architecture.md#opencode-session-post
  post(turn: Omit<TurnRequest, "id">, read: () => Promise<Partial<TurnRequest>> = async () => ({})): void {
    const known = {id: this.uuid, at: Date.now(), ...turn}
    const send = async (): Promise<void> => {
      const request = {...known, ...(await read())}
      await this.reach(() => this.client.request("POST", "/turn", request), turnAttempts)
    }
    this.queue = this.queue.then(send).catch(error => this.log(error))
  }

  // spec: spec/architecture.md#opencode-session-reach
  private async reach<T>(work: () => Promise<T>, attempts = Infinity, signal?: AbortSignal): Promise<T | undefined> {
    let delay = this.retryMs
    for (let attempt = 1; ; attempt++) {
      try {
        await this.link.connect()
        return await work()
      } catch (error) {
        if (signal?.aborted === true) return undefined
        const retried = !(error instanceof ProtocolError) && (!(error instanceof SocketError) || retriedStatuses.includes(error.status))
        if (!retried || attempt >= attempts) throw error
        this.log(error)
        await new Promise(resolve => setTimeout(resolve, delay).unref())
        delay = Math.min(delay * 2, lastRetry)
      }
    }
  }

  // spec: spec/architecture.md#opencode-session-reach
  private log(error: unknown): void {
    logError(`opencode session ${this.id}`, error)
  }

  // spec: spec/architecture.md#opencode-session-ask
  ask(requestId: string, prompt: Prompt, reply: (decision: Decision) => Promise<unknown>): void {
    const controller = new AbortController()
    this.asks.set(requestId, controller)
    const request = {id: this.uuid, at: Date.now(), ...prompt}
    const asked = async (): Promise<Decision | undefined> => {
      let decision: Decision | undefined
      await this.client.stream("/ask", request, line => (decision = (line as AskLine).decision), controller.signal)
      return decision
    }
    this.queue
      .then(() => this.reach(asked, Infinity, controller.signal))
      .then(decision => (decision === undefined || controller.signal.aborted ? undefined : reply(decision)))
      .catch(error => this.log(error))
      .finally(() => this.asks.delete(requestId))
  }

  // spec: spec/architecture.md#opencode-session-ask
  answered(requestId: string): void {
    this.asks.get(requestId)?.abort()
    this.asks.delete(requestId)
  }

  // spec: spec/architecture.md#opencode-session-online
  private onLine({prompt}: AttachLine): void {
    if (prompt === undefined) return
    this.prompts = this.prompts.then(() => this.send(channelTag(prompt))).catch(error => {
      this.log(error)
      this.post({note: `⛔ opencode did not take the prompt: ${shortened(firstLine(errorText(error)))}`, alert: true})
    })
  }

  // spec: spec/architecture.md#opencode-session-online
  private async send(text: string): Promise<void> {
    const {agent, model} = await this.api.get<SessionInfo>(`/session/${this.id}`)
    const chosen = model === undefined ? {} : {model: {providerID: model.providerID, modelID: model.id}, variant: model.variant === "default" ? undefined : model.variant}
    await this.api.post(`/session/${this.id}/prompt_async`, {agent, ...chosen, parts: [{type: "text", text}]})
  }

  // spec: spec/architecture.md#opencode-session-prompt
  prompt(text: string, model: string | undefined, effort: string | undefined): void {
    const switched = model !== undefined && this.model !== undefined && model !== this.model
    this.model = model ?? this.model
    this.prompted = true
    if (!this.busy) {
      this.turnAt = Date.now()
      this.failed = false
    }
    if (text !== "") this.post({prompt: cut(text), typed: true, midTurn: this.busy, model, switched: switched || undefined, effort})
    this.status("busy")
  }

  // spec: spec/architecture.md#opencode-session-status
  status(status: string): void {
    this.busy = status !== "idle"
    this.writeRecord(this.busy ? "busy" : "idle")
  }

  // spec: spec/architecture.md#opencode-session-message
  message({id, role, modelID, tokens}: AssistantMessage): void {
    if (role !== "assistant") return
    if (this.answer.message !== id) this.answer = {message: id, text: ""}
    this.model = modelID ?? this.model
    if (tokens !== undefined) this.tokens.set(id, {output: tokens.output + tokens.reasoning, context: tokens.input + tokens.cache.read + tokens.cache.write})
  }

  // spec: spec/architecture.md#opencode-session-text
  text({id, messageID, text = "", time, synthetic}: Part): void {
    if (time === undefined || synthetic === true) return
    const known = this.texts.get(id) ?? {index: 0, rest: ""}
    this.texts.set(id, known)
    if (time.end === undefined) return
    this.texts.delete(id)
    this.post({text: {message: id, index: known.index, final: true, delta: known.index === 0 ? text : known.rest}})
    if (messageID === this.answer.message) this.answer.text = text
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
  step(part: Part, directory: string): void {
    const step = this.stepOf(part, directory)
    if (step !== undefined) this.post({step: {...step, text: small(step.text)}})
  }

  // spec: spec/architecture.md#opencode-session-step
  childStep(child: string, part: Part, directory: string): void {
    const step = this.stepOf(part, directory)
    if (step !== undefined) this.post({agent: {id: child, step}})
  }

  // spec: spec/architecture.md#opencode-session-step
  private stepOf({id, tool, state}: Part, directory: string): {id: string; text: string; end?: true} | undefined {
    const {status, input = {}, error, time} = state!
    const text = shortened(stepText(...stepTool(tool!, input), directory))
    if (status === "running" && !this.steps.has(id)) {
      this.steps.add(id)
      return {id, text}
    }
    if (status !== "completed" && status !== "error") return undefined
    this.steps.delete(id)
    const outcome = status === "completed" ? "" : error?.includes("aborted") ? " ⏹️" : " ❌"
    return {id, text: `${text}${outcome}${time?.end === undefined ? "" : ` ${duration(time.end - time.start)}`}`, end: true}
  }

  // spec: spec/architecture.md#opencode-session-task
  task({id: toolUse, state}: Part): void {
    const {status, input = {}, output, error, metadata, time} = state!
    const child = stringOf(metadata?.sessionId)
    if (child !== undefined && status === "running" && !this.tasks.has(toolUse)) {
      this.tasks.add(toolUse)
      this.post({agent: {id: child, start: {type: stringOf(input.subagent_type) ?? "agent", description: shortened(firstLine(stringOf(input.description) ?? "")), toolUse, transcript: ""}}})
    } else if ((status === "completed" || status === "error") && this.tasks.delete(toolUse)) {
      const report = /<task_result>\n?([\s\S]*?)<\/task_result>/.exec(output ?? "")?.[1] ?? error ?? ""
      const ms = time?.end === undefined ? undefined : time.end - time.start
      this.post({...(child === undefined ? {} : {agent: {id: child, stop: shortened(firstLine(report))}}), task: {toolUse, status: status === "completed" ? "completed" : "failed", ms}})
    }
  }

  // spec: spec/architecture.md#opencode-session-idle
  error(error: {name: string; data?: {message?: string}} | undefined): void {
    this.failed = true
    if (error === undefined || error.name === "MessageAbortedError") return
    this.post({failure: {error: error.name, text: shortened(firstLine(error.data?.message ?? "")), autoContinue: false, menu: false}})
  }

  // spec: spec/architecture.md#opencode-session-idle
  idle(): void {
    const {turnAt, failed, answer} = this
    this.status("idle")
    this.turnAt = undefined
    this.failed = false
    const counts = [...this.tokens.values()]
    this.tokens.clear()
    this.answer = {message: "", text: ""}
    if (turnAt === undefined || failed) return
    const at = Date.now()
    const written = counts.reduce((sum, {output}) => sum + output, 0)
    const usage = usageText(at - turnAt, written, counts.at(-1)?.context ?? 0)
    this.post({at, answer: cut(answer.text), model: this.model}, async () => ({usage: `${usage}${await this.costText()}`}))
  }

  // spec: spec/architecture.md#opencode-session-cost
  private async costText(): Promise<string> {
    try {
      const cost = await this.costOf(await this.api.get<SessionInfo>(`/session/${this.id}`))
      return cost === 0 ? "" : ` · session cost ${(cost < 0.01 ? smallAmount : amount).format(cost)}`
    } catch (error) {
      this.log(error)
      return ""
    }
  }

  // spec: spec/architecture.md#opencode-session-cost
  private async costOf({id, cost = 0}: SessionInfo): Promise<number> {
    const children = await this.api.get<SessionInfo[]>(`/session/${id}/children`)
    const costs = await Promise.all(children.map(child => this.costOf(child)))
    return costs.reduce((sum, childCost) => sum + childCost, cost)
  }

  // spec: spec/architecture.md#opencode-session-status
  private writeRecord(status: string): void {
    writeFileSync(`${this.record}.tmp`, JSON.stringify({status}), {mode: 0o600})
    renameSync(`${this.record}.tmp`, this.record)
  }
}

// spec: spec/architecture.md#opencode-steptool
function stepTool(tool: string, input: Fields): [string, Fields] {
  return [claudeTools[tool] ?? tool, {...input, file_path: input.filePath ?? input.file_path}]
}

// spec: spec/architecture.md#opencode-plugin-onpermission
function permissionPreview(permission: string, patterns: string[], {command, filepath}: Fields): string | undefined {
  const subject = stringOf(command) ?? stringOf(filepath)
  return permission === "external_directory" ? [...patterns, ...(subject === undefined ? [] : [subject])].join("\n") : subject
}

function stringOf(value: unknown): string | undefined {
  return typeof value === "string" ? value : undefined
}

function keepLast<V>(known: Map<string, V>, key: string, value: V): void {
  known.delete(key)
  known.set(key, value)
  for (const oldest of known.keys()) {
    if (known.size <= maxKnown) return
    known.delete(oldest)
  }
}
