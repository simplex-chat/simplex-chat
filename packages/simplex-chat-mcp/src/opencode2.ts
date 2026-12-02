import {appendFileSync, readFileSync} from "fs"
import {join, resolve} from "path"
import {JsonSchemaType, fromJsonSchema} from "@modelcontextprotocol/server"
import {CallGuard, Evaluation, PermissionRequest, Rule, Sessions, opencode2Tools} from "./call-guard"
import {ProtocolError, ServiceClient, SpawnService, serviceCommand, spawnService} from "./client"
import {Config, ConfigError, configVariables, readConfig} from "./config"
import {createDataFolder, dataRoot, logFile, readSessionFile, sessionFolder} from "./files"
import {stringOf} from "./hook"
import {opencode} from "./host"
import {errorText, logError, logErrorsTo} from "./log"
import {Session, SessionApi, SessionContext, defined, fieldsOf, onceOnlyPermissions, optionVariables, permissionCard, sessionUuid, toolPrefix, wait} from "./opencode"
import {linkCommandOf} from "./owner"
import {Decision, StatusReply, otherProcessStatus} from "./protocol"
import {channelInstructions, lastRetry} from "./session"
import {SocketError} from "./socket"
import {ToolDefinition, definitions, instructions, replyTool} from "./tools"
import {version} from "./version"

type Fields = {[field: string]: unknown}

// spec: spec/architecture.md#opencode2-host-api
export interface Context {
  location: Location & {project: {directory: string}}
  options: Fields
  event: {subscribe(options: {signal: AbortSignal; types: OpencodeEvent["type"][]}): AsyncIterable<OpencodeEvent>}
  session: {
    list(input: {directory?: string; parentID: string | null; order?: "desc"; cursor?: string}): Promise<{data: SessionInfo[]; cursor: {next?: string | null}}>
    create(input: {location: {directory: string}}): Promise<SessionInfo>
    get(input: {sessionID: string}): Promise<SessionInfo>
    prompt(input: {sessionID: string; text: string}): Promise<unknown>
    hook(name: "prompt", callback: (input: {sessionID: string; messageID: string; prompt: {text: string}; metadata?: Fields}) => Promise<void>): Promise<unknown>
    hook(name: "context", callback: (input: {sessionID: string; system: {type: "text"; text: string}[]; messages: RequestMessage[]}) => void): Promise<unknown>
  }
  agent: {list(): Promise<{data: {id: string; permissions: PermissionRule[]}[]}>}
  permission: {
    reply(input: {sessionID: string; requestID: string; decision: "once" | "reject"; message?: string}): Promise<void>
    assert(input: {sessionID: string; agent: string; action: string; resources: string[]; save?: string[]; source: {type: "tool"; messageID: string; id: string}}): Promise<void>
    hook(name: "evaluate", callback: (input: Evaluation) => Promise<void>): Promise<unknown>
  }
  tool: {
    transform(callback: (editor: {add(tool: ToolInfo): void}) => void): Promise<unknown>
    hook(name: "execute.before", callback: (input: ExecuteBefore) => Promise<void>): Promise<unknown>
  }
  rpc: {register(definition: object, handlers: {attach: () => Promise<TerminalState>}): Promise<{events: {emit(name: "state", data: TerminalState): Promise<void>}}>}
}

// spec: spec/architecture.md#opencode2-host-api
export type OpencodeEvent = {created: number} & (
  | {type: "session.created"; data: {sessionID: string; parentID?: string; agent?: string; model?: ModelRef; location: Location}}
  | {type: "session.deleted" | "session.execution.started" | "session.execution.succeeded" | "session.compaction.ended"; data: {sessionID: string}}
  | {type: "session.moved"; data: {sessionID: string; location: Location}}
  | {type: "session.execution.failed" | "session.retry.scheduled"; data: {sessionID: string; error: {type: string; message: string}}}
  | {type: "session.execution.interrupted"; data: {sessionID: string}}
  | {type: "session.model.selected"; data: {sessionID: string; model: ModelRef}}
  | {type: "session.step.started"; data: {sessionID: string; assistantMessageID: string; model: ModelRef}}
  | {type: "session.step.ended"; data: {sessionID: string; assistantMessageID: string; tokens: Tokens}}
  | {type: "session.text.started"; data: {sessionID: string; assistantMessageID: string; ordinal: number}}
  | {type: "session.text.delta"; data: {sessionID: string; assistantMessageID: string; ordinal: number; delta: string}}
  | {type: "session.text.ended"; data: {sessionID: string; assistantMessageID: string; ordinal: number; text: string}}
  | {type: "session.tool.input.started"; data: {sessionID: string; assistantMessageID: string; id: string; name: string}}
  | {type: "session.tool.called"; data: {sessionID: string; assistantMessageID: string; id: string; input: Fields}}
  | {type: "session.tool.success"; data: {sessionID: string; assistantMessageID: string; id: string; metadata?: Fields}}
  | {type: "session.tool.failed"; data: {sessionID: string; assistantMessageID: string; id: string; error: {type: string; message: string}}}
  | {type: "permission.asked"; data: PermissionAsked}
  | {type: "permission.replied"; data: {sessionID: string; requestID: string; reply: string}}
)

// spec: spec/architecture.md#opencode2-host-api
interface Location {
  directory: string
  workspaceID?: string
}

// spec: spec/architecture.md#opencode2-host-api
interface SessionInfo {
  id: string
  parentID?: string
  agent?: string
  model?: ModelRef
  cost: number
  permissions?: PermissionRule[]
}

// spec: spec/architecture.md#opencode2-host-api
interface RequestMessage {
  id?: string
  metadata?: Fields
}

// spec: spec/architecture.md#opencode2-host-api
interface ModelRef {
  id: string
  variant?: string
}

// spec: spec/architecture.md#opencode2-host-api
interface Tokens {
  input: number
  output: number
  reasoning: number
  cache: {read: number; write: number}
}

// spec: spec/architecture.md#opencode2-host-api
interface PermissionRule {
  action: string
  resource: string
  effect: Rule["action"]
}

// spec: spec/architecture.md#opencode2-host-api
interface PermissionAsked {
  id: string
  sessionID: string
  action: string
  resources: string[]
  metadata?: Fields
  source?: {messageID: string; id: string}
}

// spec: spec/architecture.md#opencode2-host-api
interface ExecuteBefore {
  tool: string
  info?: {input?: {fields?: unknown; properties?: unknown}}
  codemode: boolean
  sessionID: string
  agent: string
  messageID: string
  id: string
  input: unknown
}

// spec: spec/architecture.md#opencode2-host-api
interface ToolInfo {
  name: string
  description: string
  input: unknown
  options: {codemode: false}
  execute(input: unknown, context: {sessionID: string; agent: string; messageID: string; id: string; signal: AbortSignal}): Promise<{content: string}>
}

// spec: spec/architecture.md#opencode2-question
interface QuestionInput {
  questions: {question: string; options: {label: string; description: string}[]; multiple?: boolean}[]
}

// spec: spec/architecture.md#opencode2-question
export type QuestionAnswer = {result: {output: {answers: string[][]}; content: string; metadata: {answers: string[][]}}} | {failure: string}

// spec: spec/architecture.md#opencode2-terminal-rpc
export interface TerminalState {
  session?: string
  notice?: string
}

// spec: spec/architecture.md#opencode2-terminal-rpc
const rpcDefinition: object = JSON.parse(readFileSync(join(__dirname, "../opencode/rpc.json"), "utf8"))

// spec: spec/architecture.md#opencode2-plugin
export interface PluginDeps {
  spawnService: (env: NodeJS.ProcessEnv) => SpawnService
  argv: string[]
  retryMs: number
  attended: Set<string>
}

// spec: spec/architecture.md#opencode2-plugin
interface PluginContext extends Omit<SessionContext, "config"> {
  calls: CallGuard
  config: Config | ConfigError
}

// spec: spec/architecture.md#opencode2-subagent
interface Child {
  parent: string
  agent: string
  report: string
  task?: {toolUse: string; start: number}
}

// spec: spec/architecture.md#opencode2-plugin-start
type Phase = "loaded" | "starting" | "ready"

// spec: spec/architecture.md#opencode2-plugin-onevent
type Outcome = {type: "succeeded"} | {type: "interrupted"} | {type: "failed"; error: {type: string; message: string}}

// spec: spec/architecture.md#opencode2-step
interface ToolCall {
  tool: string
  start: number
  input?: Fields
}

const defaultDeps: PluginDeps = {spawnService: env => root => spawnService(root, serviceCommand(), env), argv: process.argv, retryMs: 1_000, attended: new Set()}
// spec: spec/architecture.md#opencode2-plugin-onevent
const eventTypes: OpencodeEvent["type"][] = [
  "session.created",
  "session.deleted",
  "session.moved",
  "session.model.selected",
  "session.execution.started",
  "session.execution.succeeded",
  "session.execution.failed",
  "session.execution.interrupted",
  "session.retry.scheduled",
  "session.compaction.ended",
  "session.step.started",
  "session.step.ended",
  "session.text.started",
  "session.text.delta",
  "session.text.ended",
  "session.tool.input.started",
  "session.tool.called",
  "session.tool.success",
  "session.tool.failed",
  "permission.asked",
  "permission.replied",
]

// spec: spec/architecture.md#opencode2-plugin
export function serverPlugin(env: NodeJS.ProcessEnv = process.env, deps: Partial<PluginDeps> = {}): {setup(ctx: Context): Promise<() => void>; question(input: QuestionInput, context: {sessionID: string; id: string}, signal: AbortSignal): Promise<QuestionAnswer>} {
  let plugin: Plugin | undefined
  return {
    setup: async ctx => {
      plugin = await Plugin.load(ctx, env, {...defaultDeps, ...deps})
      return () => plugin?.dispose()
    },
    question: (input, context, signal) => plugin?.question(input, context, signal) ?? new Promise(() => undefined),
  }
}

// spec: spec/architecture.md#opencode2-attended
function isPrivate(argv: string[]): boolean {
  return argv.includes("--stdio")
}

// spec: spec/architecture.md#opencode2-attended
function locationKey({directory, workspaceID}: Location): string {
  return JSON.stringify([directory, workspaceID ?? null])
}

// spec: spec/architecture.md#opencode2-plugin
function configOf(env: NodeJS.ProcessEnv): Config | ConfigError {
  try {
    return readConfig(env)
  } catch (error) {
    if (error instanceof ConfigError) return error
    throw error
  }
}

// spec: spec/architecture.md#opencode2-plugin-hooks
function isRunSession(sessionID: string): boolean {
  return sessionID.startsWith("ses_aut_")
}

// spec: spec/architecture.md#opencode2-api
class Api implements Sessions, SessionApi {
  constructor(private readonly ctx: Context) {}

  async rules(sessionID: string, agent: string | undefined): Promise<Rule[]> {
    const [{data: agents}, session] = await Promise.all([this.ctx.agent.list(), this.ctx.session.get({sessionID})])
    const named = agent ?? session.agent
    const own = (named === undefined ? agents[0] : agents.find(({id}) => id === named))?.permissions ?? [{action: "*", resource: "*", effect: "deny"}]
    return [...own, ...(session.permissions ?? [])].map(({action, resource, effect}) => ({permission: action, pattern: resource, action: effect}))
  }

  async parent(sessionID: string): Promise<string | undefined> {
    return (await this.ctx.session.get({sessionID})).parentID
  }

  async agents(): Promise<string[]> {
    return (await this.ctx.agent.list()).data.map(({id}) => id)
  }

  async prompt(sessionID: string): Promise<(text: string) => Promise<unknown>> {
    return text => this.ctx.session.prompt({sessionID, text})
  }

  // spec: spec/architecture.md#opencode2-cost
  async cost(sessionID: string): Promise<number> {
    const {cost} = await this.ctx.session.get({sessionID})
    const costs = await Promise.all((await this.children(sessionID)).map(({id}) => this.cost(id)))
    return costs.reduce((sum, childCost) => sum + childCost, cost)
  }

  // spec: spec/architecture.md#opencode2-cost
  private async children(parentID: string): Promise<SessionInfo[]> {
    const all: SessionInfo[] = []
    for (let cursor: string | undefined, more = true; more; ) {
      const {data, cursor: next} = await this.ctx.session.list({parentID, ...(cursor === undefined ? {} : {cursor})})
      all.push(...data)
      cursor = next.next ?? undefined
      more = cursor !== undefined && data.length > 0
    }
    return all
  }
}

// spec: spec/architecture.md#opencode2-plugin
class Plugin {
  private disposed = false
  private phase: Phase = "loaded"
  private attached = false
  private state: TerminalState = {}
  private emit: (state: TerminalState) => Promise<void> = async () => undefined
  private readonly sessions = new Map<string, Session>()
  private readonly children = new Map<string, Child>()
  private readonly models = new Map<string, ModelRef>()
  private readonly unattended = new Set<string>()
  private readonly prompted = new Map<string, Set<string>>()
  private readonly toolCalls = new Map<string, ToolCall>()
  private readonly toolFields = new Map<string, string[]>()
  private readonly events = new AbortController()

  private constructor(
    private readonly ctx: Context,
    private readonly context: PluginContext,
    private readonly attended: Set<string> | undefined,
  ) {}

  // spec: spec/architecture.md#opencode2-plugin
  static async load(ctx: Context, env: NodeJS.ProcessEnv, {spawnService, argv, retryMs, attended}: PluginDeps): Promise<Plugin> {
    const serviceEnv = {...defined(env, name => !Object.values<string>(configVariables).includes(name)), SIMPLEX_MCP_HOST: opencode.id, ...optionVariables(ctx.options)}
    const root = dataRoot(serviceEnv)
    createDataFolder(root)
    logErrorsTo(line => appendFileSync(logFile(root), line, {mode: 0o600}))
    const {directory, project} = ctx.location
    const api = new Api(ctx)
    const calls = new CallGuard({directory, worktree: project.directory}, api, opencode2Tools)
    const plugin = new Plugin(ctx, {api, calls, client: ServiceClient.forRoot(root, opencode), root, directory, config: configOf(serviceEnv), spawn: spawnService(serviceEnv), retryMs}, isPrivate(argv) ? attended : undefined)
    await plugin.register()
    if (!isPrivate(argv) || attended.has(locationKey(ctx.location))) plugin.begin()
    return plugin
  }

  // spec: spec/architecture.md#opencode2-plugin-hooks
  private async register(): Promise<void> {
    const {ctx} = this
    const {calls} = this.context
    const {events} = await ctx.rpc.register(rpcDefinition, {
      attach: async () => {
        const {config} = this.context
        if (config instanceof ConfigError) return {notice: config.message}
        this.attended?.add(locationKey(ctx.location))
        this.begin()
        this.attached = true
        const status = this.phase === "ready" ? await this.context.client.request<StatusReply>("GET", "/status").catch(error => logError("opencode status", error)) : undefined
        const notice = status === undefined ? this.state.notice : ownerNotice(status)
        const state = stateOf({...this.state, notice})
        this.state = stateOf({notice})
        return state
      },
    })
    this.emit = state => events.emit("state", state)
    await ctx.tool.hook("execute.before", call => this.onCall(call))
    await ctx.permission.hook("evaluate", async evaluation => {
      evaluation.effect = await calls.evaluated(evaluation).catch(error => {
        logError("opencode evaluate", error)
        return evaluation.effect === "allow" ? "ask" : evaluation.effect
      })
      const {sessionID, action, metadata, source} = evaluation
      if (evaluation.effect !== "ask" || source === undefined || !calls.isDirect(sessionID, source.id) || metadata?.unattended === true) return
      if (this.isUnattended(sessionID) || calls.known(sessionID, source.id)?.tool.startsWith("automation_")) return
      if (onceOnlyPermissions.includes(action) || this.sessionOf(sessionID)?.link.approvedBy(action) === undefined) return
      if (await calls.recheckOpen(sessionID, source.id).then(() => true, () => false)) evaluation.effect = "allow"
    })
    await ctx.session.hook("prompt", ({sessionID, messageID, prompt, metadata}) => {
      if (metadata?.automation === undefined) this.prompted.set(sessionID, (this.prompted.get(sessionID) ?? new Set()).add(messageID))
      return this.known(sessionID).then(
        session => session?.prompt(prompt.text, this.modelOf(sessionID)),
        error => logError("opencode prompt", error),
      )
    })
    await ctx.session.hook("context", ({sessionID, system, messages}) => {
      const people = this.prompted.get(sessionID)
      const byPerson = ({id}: RequestMessage): boolean => id !== undefined && people?.has(id) === true
      const last = [...messages].reverse().find(message => byPerson(message) || message.metadata?.automation !== undefined || message.metadata?.source === "console.watch")
      if (last === undefined || byPerson(last)) this.unattended.delete(sessionID)
      else this.unattended.add(sessionID)
      if (this.sessionOf(sessionID) === undefined) return
      const base = instructions(opencode.agent, "SimpleX service")
      system.push({type: "text", text: this.sessions.has(sessionID) ? `${base}\n\n${channelInstructions}` : base})
    })
    if (!(this.context.config instanceof ConfigError))
      await ctx.tool.transform(editor => {
        for (const tool of [...definitions, replyTool]) editor.add({name: `${toolPrefix}${tool.name}`, description: tool.description, input: tool.inputSchema, options: {codemode: false}, execute: (input, context) => this.call(tool, input, context)})
      })
    void this.subscribe()
  }

  // spec: spec/architecture.md#opencode2-plugin-start
  private begin(): void {
    if (this.phase !== "loaded" || this.disposed || this.context.config instanceof ConfigError) return
    this.phase = "starting"
    this.run().catch(error => logError("opencode start", error))
  }

  // spec: spec/architecture.md#opencode2-plugin-start
  private async run(): Promise<void> {
    const {retryMs} = this.context
    for (let delay = retryMs; !this.disposed; delay = Math.min(delay * 2, lastRetry)) {
      try {
        return await this.start()
      } catch (error) {
        if (this.disposed) return
        logError("opencode start", error)
        if (delay === retryMs) await this.show({notice: errorText(error)})
        if (error instanceof ProtocolError) return
        await wait(delay)
      }
    }
  }

  // spec: spec/architecture.md#opencode2-plugin-start
  private async start(): Promise<void> {
    const {client, root, spawn} = this.context
    const status = await client.ensureService(version, spawn)
    if (this.ctx.location.workspaceID === undefined && !(await this.openFirst(root))) await this.create()
    this.phase = "ready"
    if (!this.disposed) await this.show({notice: ownerNotice(status)})
  }

  // spec: spec/architecture.md#opencode2-plugin-start
  private async openFirst(root: string): Promise<boolean> {
    const {directory} = this.context
    for (let cursor: string | undefined, more = true; more; ) {
      const {data, cursor: next} = await this.ctx.session.list({directory, parentID: null, order: "desc", ...(cursor === undefined ? {} : {cursor})})
      for (const {id} of data) {
        if (this.disposed) return true
        if (readSessionFile(sessionFolder(root, sessionUuid(id))) === undefined) continue
        const session = this.session(id)
        try {
          await session.link.connect()
          return true
        } catch (error) {
          if (!(error instanceof SocketError && error.status === otherProcessStatus)) throw error
          this.close(id)
        }
      }
      cursor = next.next ?? undefined
      more = cursor !== undefined && data.length > 0
    }
    return false
  }

  // spec: spec/architecture.md#opencode2-plugin-start
  private async create(): Promise<void> {
    if (this.disposed || this.sessions.size > 0) return
    const {id} = await this.ctx.session.create({location: {directory: this.context.directory}})
    if (this.disposed) return
    this.open(id)
    await this.show({session: id})
  }

  // spec: spec/architecture.md#opencode2-terminal-rpc
  private async show(change: TerminalState): Promise<void> {
    const state = stateOf({...this.state, ...change})
    this.state = this.attached ? stateOf({notice: state.notice}) : state
    await this.emit(state).catch(error => logError("opencode terminal", error))
  }

  // spec: spec/architecture.md#opencode2-plugin-hooks
  dispose(): void {
    this.disposed = true
    this.events.abort()
    for (const session of this.sessions.values()) session.close()
  }

  // spec: spec/architecture.md#opencode2-plugin-onevent
  private async subscribe(): Promise<void> {
    while (!this.disposed) {
      try {
        for await (const event of this.ctx.event.subscribe({signal: this.events.signal, types: eventTypes})) {
          this.observe(event)
          await Promise.resolve(this.onEvent(event)).catch(error => logError(`opencode ${event.type}`, error))
        }
      } catch (error) {
        if (!this.disposed) logError("opencode events", error)
      }
      await wait(this.context.retryMs)
    }
  }

  // spec: spec/architecture.md#opencode2-plugin-open
  private session(id: string): Session {
    const {config} = this.context
    if (config instanceof ConfigError) throw config
    const session = this.sessions.get(id) ?? new Session({...this.context, config}, id)
    this.sessions.set(id, session)
    return session
  }

  // spec: spec/architecture.md#opencode2-plugin-open
  private open(id: string): Session {
    const session = this.session(id)
    session.link.start()
    return session
  }

  // spec: spec/architecture.md#opencode2-plugin-open
  private close(id: string): void {
    this.sessions.get(id)?.close()
    this.sessions.delete(id)
    this.models.delete(id)
  }

  // spec: spec/architecture.md#opencode2-plugin-open
  private sessionOf(id: string): Session | undefined {
    const child = this.children.get(id)
    return child === undefined ? this.sessions.get(id) : this.sessionOf(child.parent)
  }

  // spec: spec/architecture.md#opencode2-plugin-onevent
  private isOwn({directory, workspaceID}: Location): boolean {
    return directory === this.ctx.location.directory && workspaceID === this.ctx.location.workspaceID
  }

  // spec: spec/architecture.md#opencode2-plugin-hooks
  private isUnattended(id: string): boolean {
    const child = this.children.get(id)
    return isRunSession(id) || this.unattended.has(id) || (child !== undefined && this.isUnattended(child.parent))
  }

  // spec: spec/architecture.md#opencode2-plugin-open
  private async known(id: string): Promise<Session | undefined> {
    if (this.sessions.has(id) || this.children.has(id) || this.phase === "loaded") return this.sessions.get(id)
    const {parentID, agent, model} = await this.ctx.session.get({sessionID: id})
    if (this.disposed) return undefined
    if (model !== undefined) this.models.set(id, model)
    if (parentID !== undefined) this.children.set(id, {parent: parentID, agent: agent ?? "subagent", report: ""})
    else this.open(id)
    return this.sessions.get(id)
  }

  // spec: spec/architecture.md#opencode2-plugin-onprompt
  private modelOf(id: string): {modelID: string; variant?: string} | undefined {
    const model = this.models.get(id)
    return model === undefined ? undefined : {modelID: model.id, variant: model.variant}
  }

  // spec: spec/architecture.md#opencode2-plugin-onevent
  private observe(event: OpencodeEvent): void {
    const {calls} = this.context
    switch (event.type) {
      case "session.tool.success":
      case "session.tool.failed":
        return calls.ended(event.data.sessionID, event.data.id, event.created)
      case "permission.asked":
        return calls.asked(requestOf(event.data))
      case "permission.replied":
        return calls.replied(event.data)
      case "session.deleted":
        this.unattended.delete(event.data.sessionID)
        this.prompted.delete(event.data.sessionID)
        return calls.forget(event.data.sessionID, event.created)
      case "session.execution.succeeded":
      case "session.execution.failed":
      case "session.execution.interrupted":
        return calls.forget(event.data.sessionID, event.created)
    }
  }

  // spec: spec/architecture.md#opencode2-plugin-onevent
  private onEvent(event: OpencodeEvent): void | Promise<void> {
    if (this.phase === "loaded") return
    switch (event.type) {
      case "session.created": {
        const {sessionID, parentID, agent, model, location} = event.data
        if (parentID !== undefined && this.sessionOf(parentID) !== undefined) this.children.set(sessionID, {parent: parentID, agent: agent ?? "subagent", report: ""})
        if (parentID !== undefined || !this.isOwn(location)) return
        if (model !== undefined) this.models.set(sessionID, model)
        this.open(sessionID)
        return
      }
      case "session.deleted": {
        const {sessionID} = event.data
        this.sessionOf(sessionID)?.withdraw(ask => ask.sessionID === sessionID)
        this.children.delete(sessionID)
        return this.close(sessionID)
      }
      case "session.moved": {
        const {sessionID, location} = event.data
        if (!this.isOwn(location)) {
          this.sessions.get(sessionID)?.withdraw(() => true)
          return this.close(sessionID)
        }
        if (!this.children.has(sessionID)) this.open(sessionID)
        return
      }
      case "session.model.selected":
        if (this.sessions.has(event.data.sessionID)) this.models.set(event.data.sessionID, event.data.model)
        return
      case "session.execution.started":
        return this.sessions.get(event.data.sessionID)?.status({type: "busy"})
      case "session.retry.scheduled":
        return this.sessions.get(event.data.sessionID)?.status({type: "retry", message: event.data.error.message})
      case "session.execution.succeeded":
        return this.ended(event.data.sessionID, event.created, {type: "succeeded"})
      case "session.execution.failed":
        return this.ended(event.data.sessionID, event.created, {type: "failed", error: event.data.error})
      case "session.execution.interrupted":
        return this.ended(event.data.sessionID, event.created, {type: "interrupted"})
      case "session.compaction.ended":
        return this.sessions.get(event.data.sessionID)?.compacted()
      case "session.step.started": {
        const {sessionID, assistantMessageID, model} = event.data
        const session = this.sessions.get(sessionID)
        if (session === undefined) return
        this.models.set(sessionID, model)
        return session.message({id: assistantMessageID, sessionID, role: "assistant", modelID: model.id})
      }
      case "session.step.ended": {
        const {sessionID, assistantMessageID, tokens} = event.data
        return this.sessions.get(sessionID)?.message({id: assistantMessageID, sessionID, role: "assistant", tokens})
      }
      case "session.text.started":
      case "session.text.ended":
        return this.onText(event)
      case "session.text.delta": {
        const {sessionID, assistantMessageID, ordinal, delta} = event.data
        return this.sessions.get(sessionID)?.delta({partID: textKey(assistantMessageID, ordinal), field: "text", delta})
      }
      case "session.tool.input.started":
      case "session.tool.called":
      case "session.tool.success":
      case "session.tool.failed":
        return this.onTool(event)
      case "permission.asked":
        return this.onPermission(event.data)
      case "permission.replied":
        return this.sessionOf(event.data.sessionID)?.answered(event.data.requestID)
    }
  }

  // spec: spec/architecture.md#opencode2-plugin-onevent
  private ended(sessionID: string, at: number, outcome: Outcome): void {
    this.sessionOf(sessionID)?.withdraw(ask => ask.sessionID === sessionID && ask.callID !== undefined)
    const child = this.children.get(sessionID)
    if (child?.task !== undefined) {
      this.sessionOf(child.parent)?.agentEnded(child.task.toolUse, sessionID, outcome.type === "succeeded", outcome.type === "failed" ? outcome.error.message : child.report, at - child.task.start)
      Object.assign(child, {task: undefined, report: ""})
    }
    const session = this.sessions.get(sessionID)
    if (session === undefined) return
    if (outcome.type === "interrupted") session.interrupted()
    if (outcome.type === "failed") session.error({name: outcome.error.type, data: {message: outcome.error.message}})
    session.idle()
  }

  // spec: spec/architecture.md#opencode2-text
  private onText(event: Extract<OpencodeEvent, {type: "session.text.started" | "session.text.ended"}>): void {
    const {sessionID, assistantMessageID, ordinal} = event.data
    const text = event.type === "session.text.ended" ? event.data.text : ""
    const child = this.children.get(sessionID)
    if (child !== undefined && text !== "") child.report = text
    const time = event.type === "session.text.ended" ? {start: event.created, end: event.created} : {start: event.created}
    this.sessions.get(sessionID)?.text({id: textKey(assistantMessageID, ordinal), messageID: assistantMessageID, sessionID, type: "text", text, time})
  }

  // spec: spec/architecture.md#opencode2-step
  private onTool(event: Extract<OpencodeEvent, {type: `session.tool.${string}`}>): void {
    const {sessionID, assistantMessageID, id} = event.data
    const session = this.sessionOf(sessionID)
    if (session === undefined) return
    const key = stepKey(assistantMessageID, id)
    if (event.type === "session.tool.input.started") this.toolCalls.set(key, {tool: event.data.name, start: event.created})
    const call = this.toolCalls.get(key)
    if (call === undefined) return
    if (event.type === "session.tool.called") Object.assign(call, {input: event.data.input, start: event.created})
    const ended = event.type === "session.tool.success" || event.type === "session.tool.failed"
    if (ended) {
      this.toolCalls.delete(key)
      if (this.context.calls.known(sessionID, id) === undefined) session.withdraw(ask => ask.sessionID === sessionID && ask.callID === id)
    }
    const {tool, start, input = {}} = call
    if (tool === "subagent") return this.onSubagent(event, key, call)
    if (tool === "question" || tool.startsWith(toolPrefix)) return
    const status = event.type === "session.tool.success" ? "completed" : event.type === "session.tool.failed" ? "error" : event.type === "session.tool.called" ? "running" : "pending"
    const error = event.type === "session.tool.failed" ? `${event.data.error.type}: ${event.data.error.message}` : undefined
    session.step({id: key, tool, state: {status, input, error, time: ended ? {start, end: event.created} : {start}}}, this.children.has(sessionID) ? sessionID : undefined)
  }

  // spec: spec/architecture.md#opencode2-subagent
  private onSubagent(event: OpencodeEvent, toolUse: string, {start, input = {}}: ToolCall): void {
    if (event.type !== "session.tool.success") return
    const child = stringOf(event.data.metadata?.sessionID)
    const known = child === undefined ? undefined : this.children.get(child)
    if (child === undefined || known === undefined || known.task !== undefined) return
    known.task = {toolUse, start}
    this.sessionOf(known.parent)?.agentStarted(toolUse, child, stringOf(input.agent) ?? known.agent, stringOf(input.description) ?? "")
  }

  // spec: spec/architecture.md#opencode2-plugin-hooks
  private async onCall({tool, info, codemode, sessionID, agent, messageID, id, input}: ExecuteBefore): Promise<void> {
    const {calls} = this.context
    const args = fieldsOf(input)
    const names = Object.keys(fieldsOf(info?.input?.fields ?? info?.input?.properties))
    const registered = tool.replaceAll(".", "_")
    if (names.length > 0) this.toolFields.set(registered, names)
    await calls.call({tool: registered, sessionID, callID: id, agent, nested: codemode}, args)
    const whole = await calls.wholeCommand(sessionID, id)
    if (whole === undefined) return
    if (codemode) throw new Error("This command needs an approval. Run it as a call of its own.")
    await this.ctx.permission.assert({sessionID, agent, action: registered, resources: [whole.command], ...(whole.savable ? {save: [whole.command]} : {}), source: {type: "tool", messageID, id}})
    calls.approveWhole(sessionID, id)
  }

  // spec: spec/architecture.md#opencode2-permission
  private async onPermission(request: PermissionAsked): Promise<void> {
    const {id, sessionID, action, resources, metadata = {}, source} = request
    const session = this.sessionOf(sessionID)
    if (session === undefined) return
    const {calls, directory} = this.context
    const reply = (decision: "once" | "reject", message?: string): Promise<unknown> => this.ctx.permission.reply({sessionID, requestID: id, decision, ...(message === undefined ? {} : {message})})
    const allow = async (): Promise<unknown> => {
      const failed = await calls.recheck(sessionID, source?.id ?? "").then(() => undefined, errorText)
      if (failed === undefined) return reply("once")
      session.refuse(failed)
      return reply("reject", failed)
    }
    const known = source === undefined ? undefined : calls.known(sessionID, source.id)
    const call = known?.tool === "execute" ? undefined : known
    const names = this.toolFields.get(call?.tool ?? "")
    const input = call === undefined || names === undefined ? call?.input : Object.fromEntries(Object.entries(call.input).filter(([name]) => names.includes(name)))
    const files = Array.isArray(metadata.files) ? metadata.files.map(fieldsOf) : []
    const diff = stringOf(metadata.diff) ?? files.flatMap(({patch}) => stringOf(patch) ?? []).join("\n")
    const changed = [...files.flatMap(({file}) => stringOf(file) ?? []), ...(diff === "" ? [] : resources)].map(file => resolve(directory, file))
    const showsDiff = diff === "" || (await calls.mayShow(requestOf(request), changed).catch(() => false))
    if (!calls.isPending(id)) return
    const command = action === opencode2Tools.shell ? stringOf(input?.command) : undefined
    const card = {...permissionCard(action, resources, {...(command === undefined ? {} : {command}), ...(diff === "" ? {} : {diff})}, input ?? {}, showsDiff), ...(input === undefined ? {terminalOnly: true as const} : {})}
    const agent = this.children.get(sessionID)?.agent
    const onceOnly = onceOnlyPermissions.includes(action)
    session.ask(id, {
      sessionID,
      callID: known === undefined ? undefined : source?.id,
      prompt: {kind: "tool", tool: action, ...card, ...(agent === undefined ? {} : {agent}), ...(onceOnly ? {onceOnly} : {})},
      answer: decision => (decision.behavior === "allow" ? allow() : reply("reject", decision.message)),
      withdraw: async () => undefined,
    })
  }

  // spec: spec/architecture.md#opencode2-question
  question({questions}: QuestionInput, {sessionID, id}: {sessionID: string; id: string}, signal: AbortSignal): Promise<QuestionAnswer> {
    const session = this.sessionOf(sessionID)
    if (session === undefined || signal.aborted) return new Promise(() => undefined)
    return new Promise(done => {
      signal.addEventListener("abort", () => session.answered(id), {once: true})
      session.ask(id, {
        sessionID,
        callID: id,
        prompt: {kind: "question", questions: questions.map(({question, options, multiple}) => ({question, options: options.map(({label, description}) => ({label, description})), multiSelect: multiple === true}))},
        answer: async (decision: Decision) => done(decision.behavior === "allow" ? answered(questions, decision.answers ?? {}) : {failure: decision.message}),
        withdraw: async () => undefined,
      })
    })
  }

  // spec: spec/architecture.md#opencode2-tools
  private async call({name, inputSchema}: ToolDefinition, args: unknown, {sessionID, agent, messageID, id, signal}: Parameters<ToolInfo["execute"]>[1]): Promise<{content: string}> {
    const session = this.sessionOf(sessionID)
    if (session === undefined) throw new Error("This session has no SimpleX group.")
    const checked = await fromJsonSchema(inputSchema as JsonSchemaType)["~standard"].validate(args)
    if (checked.issues !== undefined) throw new Error(checked.issues.map(({message}) => message).join("\n"))
    await this.ctx.permission.assert({sessionID, agent, action: `${toolPrefix}${name}`, resources: ["*"], save: ["*"], source: {type: "tool", messageID, id}})
    const called = await session.link.call(name, args, {signal, progress: () => undefined})
    const text = called?.content.map(part => (part.type === "text" ? part.text : "")).join("\n") ?? "Cancelled."
    if (called === undefined || called.isError === true) throw new Error(text)
    return {content: text}
  }
}

// spec: spec/architecture.md#opencode2-question
function answered(questions: QuestionInput["questions"], given: {[question: string]: string}): QuestionAnswer {
  const answers = questions.map(({question}) => (given[question] ? [given[question]] : []))
  const content = `User has answered your questions: ${questions.map(({question}, i) => `"${question}"="${answers[i].join(", ") || "Unanswered"}"`).join(", ")}. You can now continue with the user's answers in mind.`
  return {result: {output: {answers}, content, metadata: {answers}}}
}

// spec: spec/architecture.md#opencode2-permission
function requestOf({id, sessionID, action, resources, source}: PermissionAsked): PermissionRequest {
  return {id, sessionID, permission: action, patterns: resources, always: [], ...(source === undefined ? {} : {tool: {callID: source.id}})}
}

// spec: spec/architecture.md#opencode2-terminal-rpc
function stateOf({session, notice}: TerminalState): TerminalState {
  return {...(session === undefined ? {} : {session}), ...(notice === undefined ? {} : {notice})}
}

// spec: spec/architecture.md#opencode2-terminal-rpc
function ownerNotice({owner, mainGroup}: StatusReply): string | undefined {
  return owner.owners.length === 0 ? `To supervise your agents in "${mainGroup}", run in a terminal: ${linkCommandOf(opencode)}` : undefined
}

// spec: spec/architecture.md#opencode2-text
function textKey(messageID: string, ordinal: number): string {
  return `${messageID} ${ordinal}`
}

// spec: spec/architecture.md#opencode2-step
function stepKey(messageID: string, id: string): string {
  return `${messageID} ${id}`
}
