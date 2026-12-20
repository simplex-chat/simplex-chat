import {ExecFileOptions, execFile} from "child_process"
import {EventEmitter} from "events"
import {existsSync, writeSync} from "fs"
import {readFile} from "fs/promises"
import {Server, ServerResponse} from "http"
import {basename, join} from "path"
import {promisify} from "util"
import {CallToolResult} from "@modelcontextprotocol/server"
import {Action, Mode} from "./actions"
import {Config, readConfig} from "./config"
import {LockedError, SessionFile, acquireLock, createDataFolder, dataRoot, logFile, readSessionFile, releaseLock, saveHeldTitles, serviceLock, serviceToken, sessionFolder, socketPath, storedSessions, takeHeldTitles, trimLog, writeSessionFile, writeStatusLine} from "./files"
import {host} from "./host"
import {Hub, StoredSession, hubTexts} from "./hub"
import {ExitError, errorText, log, logError} from "./log"
import {ToolCall, validName} from "./messages"
import {AskRequest, AttachLine, AttachRequest, CallRequest, Decision, OwnerState, PermissionRequest, ResetReply, SessionReply, SessionRequest, StatusReply, TitleReply, TitleRequest, TurnRequest, otherProcessStatus, protocolVersion, stoppingStatus, unattendedStatus, unknownSessionStatus} from "./protocol"
import {Handler, SocketError, isNotRunning, listen, requestJson, sendJson, startLines} from "./socket"
import {ToolName} from "./tools"
import {version} from "./version"

const idleClose = 10 * 60_000
const idleStop = 10 * 60_000
const processWait = 10_000
const refusalWait = 60_000
const exitCheckWait = 1_000
const psWait = 2_000
const powershellWait = 10_000
const powershellNoProcess = 3
const logCheck = 3_600_000
const lockChecks = 150
const lockCheckWait = 100
const firstFreeFd = 3
const unnamedSession = host.app
const run = promisify(execFile)

// spec: spec/architecture.md#service-hublike
export interface HubLike {
  readonly mainGroup: string
  owner(): OwnerState
  configure(config: Config): Promise<void>
  resetOwners(): Promise<ResetReply>
  session(id: string, stored: SessionFile): Promise<SessionLike>
  expireDue(): void
  stop(): Promise<Action[]>
}

// spec: spec/architecture.md#service-hublike
export interface SessionLike {
  readonly number: number
  readonly displayName: string
  open: boolean
  project: string
  record?: string
  globalConfig?: string
  configDir?: string
  transcript?: string
  onLine?: (line: AttachLine) => void
  busy(): boolean
  rename(name: string): Promise<void>
  requestMode(mode: Mode): void
  call(tool: ToolName, input: unknown, call: ToolCall): Promise<CallToolResult | undefined>
  permission(request: PermissionRequest): void
  ask(request: AskRequest, signal: AbortSignal): Promise<Decision | undefined>
  turn(request: TurnRequest): Promise<void>
  postNote(text: string, priority?: number): Promise<void>
  endPermissions(): void
  endLive(): Promise<void>
  endToolApprovals(): void
  dropMonitors(): void
  resendGoal(): void
}

// spec: spec/architecture.md#service-hublike
export interface ServiceDeps {
  root: string
  token: string
  version: string
  openHub(config: Config, stored: StoredSession[]): Promise<HubLike>
  onStopped(code: number): void
  processStart(pid: number): Promise<string | undefined>
  statusLine?: string
}

// spec: spec/architecture.md#service-entry
interface Entry {
  opening: Promise<SessionLike>
  agent?: SessionLike
  attached: number
  calls: number
  writers: Map<(line: AttachLine) => void, number | undefined>
  idle?: NodeJS.Timeout
  pid?: number
  started?: string
  seen?: number
}

export class Service {
  private readonly entries = new Map<string, Entry>()
  private readonly streams = new Set<ServerResponse>()
  private readonly stored: StoredSession[]
  private readonly aliases = new Map<string, string>()
  private readonly titles = new Map<number, {id: string; at: number; name?: string}>()
  private readonly refusals = new Map<number, {id: string; at: number}>()
  private readonly titled = new EventEmitter()
  private readonly registered = new EventEmitter()
  private readonly held = new Map<number, TitleRequest>()
  private readonly unattended = new Map<number, number>()
  private nextNumber: number
  private stopTimer?: NodeJS.Timeout
  private logTimer?: NodeJS.Timeout
  private stopping?: Promise<void>
  private hub!: HubLike
  private hubReady!: Promise<HubLike>
  private server!: Server

  private constructor(private readonly deps: ServiceDeps) {
    this.stored = storedSessions(deps.root)
    this.nextNumber = Math.max(0, ...this.stored.map(({session}) => session.number)) + 1
    for (const {id, session} of this.stored) for (const alias of session.aliases ?? []) this.aliases.set(alias, id)
  }

  // spec: spec/architecture.md#service-service-start
  static async start(deps: ServiceDeps, config: () => Config): Promise<Service> {
    acquireLock(deps.root, "service", serviceLock)
    try {
      const service = new Service(deps)
      service.server = await listen(socketPath(deps.root), deps.token, service.routes())
      service.hubReady = service.openHub(config)
      try {
        await service.hubReady
      } catch (error) {
        await service.closeListener()
        throw error
      }
      service.scheduleStop()
      if (deps.statusLine !== undefined) {
        try {
          writeStatusLine(deps.root, deps.statusLine)
        } catch (error) {
          logError("status line", error)
        }
      }
      for (const request of takeHeldTitles(deps.root)) service.onTitle(request as TitleRequest).catch(error => logError("title", error))
      service.logTimer = setInterval(() => {
        try {
          trimLog(deps.root)
        } catch (error) {
          logError(logFile(deps.root), error)
        }
      }, logCheck).unref()
      return service
    } catch (error) {
      releaseLock(deps.root, serviceLock)
      throw error
    }
  }

  stop(reply?: ServerResponse): Promise<void> {
    this.stopping ??= this.shutdown(reply)
    return this.stopping
  }

  private async openHub(config: () => Config): Promise<HubLike> {
    this.hub = await this.deps.openHub(config(), this.stored)
    return this.hub
  }

  private closeListener(): Promise<void> {
    const closed = new Promise<void>(resolve => this.server.close(() => resolve()))
    this.server.closeIdleConnections()
    return closed
  }

  // spec: spec/api.md#socket-protocol
  private routes(): {[route: string]: Handler} {
    return {
      "POST /session": this.expiring(async (body, res) => sendJson(res, 200, await this.onSession(body as SessionRequest))),
      "POST /title": this.expiring(async (body, res) => sendJson(res, 200, await this.onTitle(body as TitleRequest))),
      "POST /attach": this.expiring((body, res) => this.onAttach(body as AttachRequest, res)),
      "POST /call": this.expiring((body, res) => this.onCall(body as CallRequest, res)),
      "POST /ask": this.expiring((body, res) => this.onAsk(body as AskRequest, res)),
      "POST /permission": this.expiring(async (body, res) => {
        const request = body as PermissionRequest
        ;(await this.entry(this.canonical(request.id)).opening).permission(request)
        sendJson(res, 200, {})
      }),
      "POST /turn": this.expiring(async (body, res) => {
        const request = body as TurnRequest
        const id = await this.resolve(request.id, request.pid)
        await this.refuseOtherProcess(id, request.pid)
        await (await this.entry(id).opening).turn(request)
        sendJson(res, 200, {})
      }),
      "GET /status": this.expiring(async (_body, res) => sendJson(res, 200, this.status())),
      "GET /link": this.withHub(async (_body, res) => sendJson(res, 200, this.hub.owner())),
      "POST /reset-owners": this.withHub(async (_body, res) => sendJson(res, 200, await this.hub.resetOwners())),
      "POST /stop": this.withHub(async (_body, res) => {
        await this.stop(res)
        sendJson(res, 200, {})
      }),
    }
  }

  // spec: spec/architecture.md#service-service-routes
  private withHub(handler: Handler): Handler {
    return async (body, res, req) => {
      await this.hubReady
      return handler(body, res, req)
    }
  }

  // spec: spec/architecture.md#service-service-routes
  private expiring(handler: Handler): Handler {
    return this.withHub((body, res, req) => {
      this.hub.expireDue()
      return handler(body, res, req)
    })
  }

  // spec: spec/architecture.md#service-service-shutdown
  private async shutdown(reply: ServerResponse | undefined): Promise<void> {
    clearTimeout(this.stopTimer)
    clearInterval(this.logTimer)
    if (this.held.size > 0) saveHeldTitles(this.deps.root, [...this.held.values()])
    for (const entry of this.entries.values()) clearTimeout(entry.idle)
    const closed = new Promise<void>(resolve => this.server.close(() => resolve()))
    for (const res of this.streams) res.destroy()
    this.server.closeIdleConnections()
    const {length: cancelled} = await this.hub.stop().catch(error => {
      logError("stop", error)
      return []
    })
    if (cancelled > 0) log(`Cancelled ${cancelled} action${cancelled === 1 ? "" : "s"}.`)
    this.entries.clear()
    releaseLock(this.deps.root, serviceLock)
    log("Stopped.")
    const stopped = (): void => {
      this.server.closeAllConnections()
      closed.then(() => this.deps.onStopped(0))
    }
    if (reply === undefined || reply.destroyed) stopped()
    else reply.once("close", stopped)
  }

  // spec: spec/api.md#socket-protocol
  private async onSession(request: SessionRequest): Promise<SessionReply> {
    validConfig(request.config)
    this.refuseUnattended(request.pid)
    const recorded = request.record === undefined || existsSync(request.record)
    const started = request.pid === undefined || !recorded ? undefined : await this.deps.processStart(request.pid).catch(() => undefined)
    const id = await this.resolve(request.id, request.pid, true)
    this.refuseUnattended(request.pid)
    const title = request.pid === undefined ? undefined : this.titles.get(request.pid)
    const entry = this.entry(id, {...request, id, name: request.name ?? (title?.id === id ? title.name : undefined)})
    await this.refuseOtherProcess(id, request.pid)
    const previous = {pid: entry.pid, started: entry.started}
    entry.pid = request.pid
    entry.started = started
    entry.seen = Date.now()
    if (request.pid !== undefined) this.registered.emit(String(request.pid))
    const agent = await entry.opening
    agent.project = request.project
    agent.record = request.record
    agent.globalConfig = request.globalConfig
    agent.configDir = request.configDir
    const changed = previous.pid !== request.pid || previous.started !== started
    if (previous.pid !== undefined && (changed || started === undefined)) agent.endToolApprovals()
    const folder = this.folder(id)
    if (changed) writeSessionFile(folder, {...readSessionFile(folder)!, claudeProcess: request.pid === undefined ? undefined : {pid: request.pid, started}})
    const another = previous.pid !== request.pid || (previous.started !== undefined && started !== undefined && previous.started !== started)
    if (another) {
      agent.dropMonitors()
      if (started !== undefined) {
        if (previous.pid !== undefined && previous.started !== undefined) await agent.postNote(`⏹️ ${host.app} ended (process ${previous.pid}).`).catch(error => logError(`session ${agent.number}`, error))
        await agent.postNote(`▶️ ${host.app} started (process ${request.pid}).`).catch(error => logError(`session ${agent.number}`, error))
      }
    }
    if (entry.attached === 0) this.scheduleIdle(id, entry)
    await this.hub.configure(request.config)
    agent.requestMode(request.config.approve)
    return {number: agent.number, displayName: agent.displayName, version: this.deps.version, protocol: protocolVersion, owner: {owners: this.hub.owner().owners}}
  }

  // spec: spec/api.md#socket-protocol
  private async onTitle(request: TitleRequest): Promise<TitleReply> {
    validConfig(request.config)
    const {id, pid} = request
    if (request.unattended === true) this.markUnattended(pid)
    else if (pid !== undefined && !this.aliases.has(id) && readSessionFile(this.folder(id)) === undefined && (this.held.has(pid) || this.processSession(pid) === undefined)) {
      this.held.set(pid, request)
      this.titles.set(pid, {id, at: Date.now(), name: request.name?.trim() || undefined})
      this.titled.emit(String(pid))
      processEvent(this.registered, pid)
        .then(() => {
          if (this.held.get(pid) === request) this.held.delete(pid)
          return this.stopping === undefined ? this.applyTitle(request) : undefined
        })
        .catch(error => logError("title", error))
      await this.hub.configure(request.config)
    } else await this.applyTitle(request)
    return {mainGroup: this.hub.mainGroup, owner: this.hub.owner(), version: this.deps.version, protocol: protocolVersion}
  }

  // spec: spec/api.md#socket-protocol
  private markUnattended(pid: number | undefined): void {
    if (pid === undefined) return
    const recent = Date.now() - processWait
    for (const [marked, at] of this.unattended) if (at <= recent) this.unattended.delete(marked)
    this.unattended.set(pid, Date.now())
    this.titled.emit(String(pid))
  }

  // spec: spec/api.md#socket-protocol
  private refuseUnattended(pid: number | undefined): void {
    const marked = pid === undefined ? undefined : this.unattended.get(pid)
    if (marked !== undefined && marked > Date.now() - processWait) throw new SocketError("The SessionStart hook of this process marked its run unattended.", unattendedStatus)
  }

  // spec: spec/architecture.md#service-service-onsession
  private async refuseOtherProcess(id: string, requester: number | undefined): Promise<void> {
    const entry = this.entry(id)
    const {pid, started} = entry
    if (requester === undefined || pid === undefined || pid === requester || started === undefined) return
    const running = await this.deps.processStart(pid).then(start => start === started, () => true)
    if (entry.pid !== pid || entry.started !== started) return this.refuseOtherProcess(id, requester)
    if (!running) return
    this.refusals.set(requester, {id, at: Date.now()})
    throw new SocketError(`${host.app} process ${pid} already uses the SimpleX group of this conversation. Exit that process, or exit this one and start a new conversation.`, otherProcessStatus)
  }

  // spec: spec/api.md#socket-protocol
  private async applyTitle({id: given, pid, at, name, project, model, transcript, config, newContext}: TitleRequest): Promise<void> {
    const id = await this.resolve(given, pid)
    const title = name?.trim() || undefined
    const entry = this.entry(id, {id, project, name: title, config})
    if (pid !== undefined) {
      this.titles.set(pid, {id, at: Date.now()})
      this.titled.emit(String(pid))
    }
    await this.refuseOtherProcess(id, pid)
    const agent = await entry.opening
    if (transcript !== undefined) agent.transcript = transcript
    if (newContext === true) agent.resendGoal()
    await this.hub.configure(config)
    if (title !== undefined) await this.rename(this.folder(id), agent, title)
    if (model !== undefined) await agent.turn({id, at, model})
  }

  // spec: spec/architecture.md#service-service-canonical
  private canonical(id: string): string {
    return this.aliases.get(id) ?? id
  }

  // spec: spec/architecture.md#service-service-canonical
  private async resolve(id: string, pid: number | undefined, fromServer = false): Promise<string> {
    const alias = this.aliases.get(id)
    if (alias !== undefined) return alias
    if (pid === undefined || !host.oneSessionPerProcess) return id
    if (readSessionFile(this.folder(id)) !== undefined) return (fromServer ? undefined : this.attachedSession(pid)) ?? id
    if (fromServer && this.processSession(pid) === undefined) await processEvent(this.titled, pid)
    const target = this.processSession(pid) ?? id
    if (target !== id) this.alias(id, target)
    return target
  }

  // spec: spec/architecture.md#service-service-canonical
  private attachedSession(pid: number): string | undefined {
    return [...this.entries].find(([, entry]) => entry.pid === pid && entry.attached > 0)?.[0]
  }

  // spec: spec/architecture.md#service-service-canonical
  private processSession(pid: number): string | undefined {
    const recent = Date.now() - processWait
    const detached = [...this.entries].find(([, entry]) => entry.pid === pid && (entry.seen ?? 0) > recent)?.[0]
    const title = this.titles.get(pid)
    const refusal = this.refusals.get(pid)
    return this.attachedSession(pid) ?? detached ?? (title !== undefined && title.at > recent ? title.id : undefined) ?? (refusal !== undefined && refusal.at > Date.now() - refusalWait ? refusal.id : undefined)
  }

  // spec: spec/architecture.md#service-service-canonical
  private alias(id: string, target: string): void {
    this.aliases.set(id, target)
    const folder = this.folder(target)
    const stored = readSessionFile(folder)
    if (stored !== undefined && !stored.aliases?.includes(id)) writeSessionFile(folder, {...stored, aliases: [...(stored.aliases ?? []), id]})
  }

  // spec: spec/architecture.md#service-service-rename
  private async rename(folder: string, agent: SessionLike, name: string): Promise<void> {
    const stored = readSessionFile(folder)!
    if (name === stored.name) return
    await agent.rename(name)
    writeSessionFile(folder, {...readSessionFile(folder)!, name})
  }

  // spec: spec/api.md#socket-protocol
  private async onAttach(request: AttachRequest, res: ServerResponse): Promise<void> {
    const id = this.canonical(request.id)
    const entry = this.entry(id)
    const agent = await entry.opening
    if (!this.hold(res)) return
    entry.attached++
    clearTimeout(entry.idle)
    const write = startLines(res)
    write({version: this.deps.version, protocol: protocolVersion})
    entry.writers.set(write, request.pid)
    agent.onLine = line => {
      const newest = [...entry.writers.keys()].at(-1)
      entry.writers.forEach((pid, writer) => {
        if (line.prompt === undefined || host.oneSessionPerProcess || writer === newest) writer(line.tools === undefined || pid === entry.pid ? line : {tools: []})
      })
    }
    res.once("close", () => {
      entry.attached--
      entry.writers.delete(write)
      if (entry.attached > 0) return
      entry.seen = Date.now()
      agent.onLine = undefined
      agent.endPermissions()
      agent.endLive()
      this.scheduleIdle(id, entry)
      this.noteExit(id, entry, agent).catch(error => logError(`session ${agent.number}`, error))
    })
  }

  // spec: spec/architecture.md#service-service-onattach
  private async noteExit(id: string, entry: Entry, agent: SessionLike): Promise<void> {
    const {pid, started} = entry
    if (pid === undefined || started === undefined) return
    const watched = (): boolean => this.stopping === undefined && entry.attached === 0 && entry.pid === pid && entry.started === started
    const until = Date.now() + processWait
    while (watched() && Date.now() < until) {
      const running = await this.deps.processStart(pid).then(start => start === started, () => true)
      if (!running && watched()) {
        entry.started = undefined
        const folder = this.folder(id)
        writeSessionFile(folder, {...readSessionFile(folder)!, claudeProcess: undefined})
        return agent.postNote(`⏹️ ${host.app} ended (process ${pid}).`, 1)
      }
      await new Promise(resolve => setTimeout(resolve, exitCheckWait).unref())
    }
  }

  // spec: spec/api.md#socket-protocol
  private async onCall({id, tool, input}: CallRequest, res: ServerResponse): Promise<void> {
    await this.streamed(this.canonical(id), res, async (agent, signal, write) => ({result: (await agent.call(tool, input, {signal, progress: progress => write({progress})})) ?? null}))
  }

  // spec: spec/api.md#socket-protocol
  private async onAsk(request: AskRequest, res: ServerResponse): Promise<void> {
    const id = await this.resolve(request.id, request.pid)
    await this.refuseOtherProcess(id, request.pid)
    await this.streamed(id, res, async (agent, signal) => {
      const decision = await agent.ask(request, signal)
      return decision === undefined ? {} : {decision}
    })
  }

  // spec: spec/architecture.md#service-service-onattach
  private async streamed(id: string, res: ServerResponse, work: (agent: SessionLike, signal: AbortSignal, write: (line: unknown) => void) => Promise<unknown>): Promise<void> {
    const entry = this.entry(id)
    const agent = await entry.opening
    if (!this.hold(res)) return
    const controller = new AbortController()
    res.once("close", () => {
      if (!res.writableFinished) controller.abort()
    })
    const write = startLines(res)
    entry.calls++
    try {
      const last = await work(agent, controller.signal, write)
      if (!controller.signal.aborted) res.end(`${JSON.stringify(last)}\n`)
    } finally {
      entry.calls--
      if (entry.attached === 0 && entry.calls === 0) this.scheduleIdle(id, entry)
    }
  }

  // spec: spec/architecture.md#service-service-onattach
  private hold(res: ServerResponse): boolean {
    if (this.stopping !== undefined || res.destroyed) {
      res.destroy()
      return false
    }
    this.streams.add(res)
    res.once("close", () => this.streams.delete(res))
    return true
  }

  // spec: spec/architecture.md#service-service-entry
  private entry(id: string, request?: SessionRequest): Entry {
    this.refuseWhenStopping()
    const folder = this.folder(id)
    const existing = this.entries.get(id)
    if (existing !== undefined) return existing
    clearTimeout(this.stopTimer)
    const entry: Entry = {attached: 0, calls: 0, writers: new Map(), opening: this.openAgent(id, folder, request), ...readSessionFile(folder)?.claudeProcess}
    this.entries.set(id, entry)
    this.scheduleIdle(id, entry)
    entry.opening.then(
      agent => {
        entry.agent = agent
        agent.open = true
      },
      () => {
        clearTimeout(entry.idle)
        this.entries.delete(id)
        if (this.entries.size === 0) this.scheduleStop()
      },
    )
    return entry
  }

  // spec: spec/architecture.md#service-service-entry
  private refuseWhenStopping(): void {
    if (this.stopping !== undefined) throw new SocketError(hubTexts.stopping, stoppingStatus)
  }

  // spec: spec/architecture.md#service-service-entry
  private folder(id: string): string {
    try {
      return sessionFolder(this.deps.root, id)
    } catch (error) {
      throw error instanceof ExitError ? new SocketError(error.message, 400) : error
    }
  }

  // spec: spec/architecture.md#service-service-entry
  private async openAgent(id: string, folder: string, request: SessionRequest | undefined): Promise<SessionLike> {
    let stored = readSessionFile(folder)
    if (stored === undefined) {
      if (request === undefined) throw new SocketError(`Unknown session; restart the ${host.app} session.`, unknownSessionStatus)
      createDataFolder(folder)
      const aliases = [...this.aliases].flatMap(([alias, target]) => (target === id ? [alias] : []))
      stored = {number: this.nextNumber++, name: sessionName(request.name, request.project), project: request.project, created: new Date().toISOString(), ...(aliases.length === 0 ? {} : {aliases})}
      writeSessionFile(folder, stored)
    }
    return this.hub.session(id, stored)
  }

  // spec: spec/architecture.md#service-service-scheduleidle
  private scheduleIdle(id: string, entry: Entry): void {
    clearTimeout(entry.idle)
    if (this.stopping !== undefined) return
    entry.idle = setTimeout(() => {
      const {agent} = entry
      if (agent === undefined || entry.calls > 0 || agent.busy()) return this.scheduleIdle(id, entry)
      this.entries.delete(id)
      agent.open = false
      agent.endToolApprovals()
      if (this.entries.size === 0) this.scheduleStop()
    }, idleClose)
  }

  // spec: spec/architecture.md#service-service-scheduleidle
  private scheduleStop(): void {
    clearTimeout(this.stopTimer)
    if (this.stopping !== undefined) return
    this.stopTimer = setTimeout(() => {
      this.stop().catch(error => logError("stop", error))
    }, idleStop)
  }

  // spec: spec/api.md#socket-protocol
  private status(): StatusReply {
    const sessions = [...this.entries.values()].flatMap(({agent, attached}) => (agent === undefined ? [] : [{number: agent.number, name: agent.displayName, attached}]))
    return {version: this.deps.version, protocol: protocolVersion, host: host.id, mainGroup: this.hub.mainGroup, owner: {owners: this.hub.owner().owners}, sessions}
  }
}

// spec: spec/architecture.md#service-runservice
export async function runService(env: NodeJS.ProcessEnv = process.env, checks = lockChecks): Promise<void> {
  const ready = readyChannel(env)
  const root = dataRoot(env)
  let service: Service
  try {
    createDataFolder(root)
    service = await Service.start(productionDeps(root), () => readConfig(env))
  } catch (error) {
    const holder = error instanceof LockedError ? await lockHolder(root, checks) : undefined
    if (holder === "released") return runService(env, checks)
    if (holder === "answers") return ready("running")
    ready(`error: ${errorText(error)}`)
    process.exit(1)
  }
  log(`SimpleX MCP service ${version}, data folder ${root}`)
  ready("ready")
  const stop = (): void => {
    service.stop().catch(error => {
      logError("stop", error)
      process.exit(1)
    })
  }
  process.on("SIGINT", stop)
  process.on("SIGTERM", stop)
}

// spec: spec/architecture.md#service-productiondeps
export function productionDeps(root: string): ServiceDeps {
  return {
    root,
    token: serviceToken(root),
    version,
    openHub: (config, stored) => Hub.open(root, config, stored),
    onStopped: code => process.exit(code),
    processStart,
    statusLine: join(__dirname, "status-line.js"),
  }
}

// spec: spec/architecture.md#service-processstart
export async function processStart(pid: number, command: (file: string, args: string[], options: ExecFileOptions) => Promise<{stdout: string}> = run): Promise<string | undefined> {
  if (!Number.isSafeInteger(pid) || pid <= 0) return undefined
  let start: string | undefined
  try {
    if (process.platform === "linux") {
      const ticks = (await readFile(`/proc/${pid}/stat`, "utf8")).split(") ").at(-1)?.split(" ")[19]
      const boot = await readFile("/proc/sys/kernel/random/boot_id", "utf8").then(text => `${text.trim()} `, () => "")
      start = ticks === undefined ? undefined : `${boot}${ticks}`
    } else if (process.platform === "darwin") start = (await command("/bin/ps", ["-o", "lstart=", "-p", String(pid)], {timeout: psWait, env: {...process.env, LC_ALL: "C", TZ: "UTC"}})).stdout.trim() || undefined
    else if (process.platform === "win32") start = /^\d+$/.exec((await command("powershell.exe", ["-NoProfile", "-NonInteractive", "-Command", `$p = Get-Process -Id ${pid} -ErrorAction SilentlyContinue; if (-not $p) { exit ${powershellNoProcess} }; $p.StartTime.ToFileTimeUtc()`], {timeout: powershellWait, windowsHide: true})).stdout.trim())?.[0]
  } catch (error) {
    if ((error as {code?: unknown}).code === (process.platform === "linux" ? "ENOENT" : process.platform === "win32" ? powershellNoProcess : 1)) return undefined
    throw error
  }
  if (start === undefined) throw new Error(`The start time of process ${pid} can't be read.`)
  return start
}

// spec: spec/architecture.md#service-processevent
function processEvent(events: EventEmitter, pid: number): Promise<void> {
  return new Promise(resolve => {
    const done = (): void => {
      clearTimeout(timer)
      events.off(String(pid), done)
      resolve()
    }
    const timer = setTimeout(done, processWait).unref()
    events.on(String(pid), done)
  })
}

// spec: spec/architecture.md#service-lockholder
async function lockHolder(root: string, checks: number): Promise<"answers" | "released" | undefined> {
  for (let check = 0; check < checks; check++) {
    if (!existsSync(join(root, serviceLock))) return "released"
    if (await requestJson(socketPath(root), serviceToken(root), "GET", "/").then(() => true, error => !isNotRunning(error))) return "answers"
    await new Promise(resolve => setTimeout(resolve, lockCheckWait))
  }
  return undefined
}

// spec: spec/architecture.md#service-validconfig
function validConfig(config: Config | undefined): void {
  const {mainGroup, approve, expireHours} = config ?? {}
  const valid = typeof mainGroup === "string" && validName(mainGroup) === mainGroup && (approve === "requests" || approve === "host") && Number.isInteger(expireHours) && expireHours! >= 1 && expireHours! <= 23
  if (!valid) throw new SocketError("Invalid config.", 400)
}

// spec: spec/architecture.md#service-sessionname
export function sessionName(title: string | undefined, project: string): string {
  const named = title?.trim()
  if (named) return named
  return basename(project) || unnamedSession
}

// spec: spec/architecture.md#service-readychannel
function readyChannel(env: NodeJS.ProcessEnv): (line: string) => void {
  const fd = Number(env.SIMPLEX_MCP_READY_FD)
  return line => {
    if (Number.isInteger(fd) && fd >= firstFreeFd) writeReady(fd, `${line}\n`)
    else process.stdout.write(`${line}\n`)
  }
}

// spec: spec/architecture.md#service-readychannel
function writeReady(fd: number, text: string): void {
  try {
    writeSync(fd, text)
  } catch (error) {
    if ((error as NodeJS.ErrnoException).code !== "EPIPE") throw error
  }
}
