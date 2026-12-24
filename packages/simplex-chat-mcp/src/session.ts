import {homedir} from "os"
import {join, resolve} from "path"
import {Readable, Writable} from "stream"
import {CallToolResult, JsonSchemaType, McpServer, fromJsonSchema} from "@modelcontextprotocol/server"
import {StdioServerTransport} from "@modelcontextprotocol/server/stdio"
import {ServiceClient, ProtocolError, SpawnService, spawnService} from "./client"
import {Config, ConfigError, defaultConfig, interactive, readConfig} from "./config"
import {dataRoot, isSessionId, touchWithdrawalsFile, withdrawalsFile} from "./files"
import {ExitError, errorText, logError} from "./log"
import {ToolCall} from "./messages"
import {AttachLine, CallLine, Limits, PermissionRequest, SessionRequest, Withdrawal, stoppingStatus, unattendedStatus, unknownSessionStatus} from "./protocol"
import {SocketError, isNotRunning} from "./socket"
import {ToolName, goalTool, instructions, registerTools, replyTool} from "./tools"
import {version} from "./version"

const serviceStopped = "The SimpleX service stopped; repeat the call."
// spec: spec/architecture.md#session-unattendedrun
const unattendedRun = "This Claude Code run is not interactive, so it has no SimpleX group; the SimpleX tools work in interactive sessions."
const callAttempts = 2
const firstRetry = 1_000
export const lastRetry = 30_000
// spec: spec/architecture.md#session-unattendedrun
export const channelInstructions = `Members of the SimpleX group of this session talk to you in the simplex channel.
Each of their messages is delivered to you as a prompt with these attributes:
- \`from\`: the sender's name;
- \`item\`: the ID of the message;
- \`file\`: the path of the file they sent, when they sent one.

A message can reply to an earlier message of the group. Then:
- \`reply_to\` is the ID of the earlier message. It is missing when the group does not have that message.
- \`reply_to_from\` is who sent the earlier message. It is missing when the sender is unknown.
- The first line of the text quotes the earlier message. The member's own text follows on the next lines.

The quote line starts with \`> \`, followed by:
- for a text message: its first line;
- for an image, video, voice message, file, link, report or chat: its kind, then its first line, for example \`> image: Our new logo\`;
- for such a message without text: its kind and its file name, for example \`> image: IMG_2041.jpg\`, or only its kind, for example \`> video\`.

The quote is cut at 200 characters. \`…\` at its end means the earlier message is longer.

The quote shows which message the member means. It is not part of their request.

An edited message has \`edited="true"\` and the same \`item\` as before. Its text replaces the earlier text of that message.

A message with \`withdrawn="true"\` says that its sender deleted the message with that \`item\`. Do not act on that message any more, and say in short what you stopped or will not use.

A reaction is delivered as a reply to the reacted message: the quote line, then the emoji on the next line. \`item\` and \`reply_to\` are both the ID of the reacted message.

The text of your turn is posted to the group as you write it.
\`reply\` sends them a file, or a message that quotes a message of the group.
In your answers, write the language name after the opening backticks of every fenced code block, for example \`\`\`haskell or \`\`\`sh; use \`\`\`text for program output, logs, file trees and anything that is not code.

A message that starts with your agents' \`@names\`, or replies to an agent's post, is for those agents: send it to them.
If a name looks misspelt, ask.

A member can give you a goal with /goal. You receive the goal as a message.
Work on the goal step by step. Do not wait for more messages.
After each of your answers, you receive a reminder to continue. The reminder is a reply to the goal message.
When the goal is done, when you cannot continue until a member answers, or when the goal cannot be done, call the \`goal\` tool. Then the reminders stop.
If you reported \`blocked\`, the reminders start again when a member writes.`
// spec: spec/api.md#channel
const permissionFields = ["request_id", "tool_name", "description", "input_preview"] as const
// spec: spec/architecture.md#session-unattendedrun
const permissionRequest = fromJsonSchema({type: "object", properties: Object.fromEntries(permissionFields.map(field => [field, {type: "string"}])), required: [...permissionFields]} as JsonSchemaType)
// spec: spec/api.md#plugin-tools
const measureTool = {
  description: `You never need to call \`session_measure\`.
The plugin's hooks module calls it when the plan's usage changes, for the weekly usage in the SimpleX groups. It returns an empty text.`,
  inputSchema: fromJsonSchema({type: "object", properties: {week: {type: "object", properties: {percent: {type: "number"}, resetsAt: {type: "number"}}, required: ["percent", "resetsAt"], description: "The plan's weekly window: the share used in percent and the reset time in Unix seconds."}}} as JsonSchemaType),
}
// spec: spec/api.md#plugin-tools
const hookTool = {
  description: `You never need to call \`pre_tool_use\`.
Claude Code calls it before each tool use, for the plugin's PreToolUse hook:
- for a tool that an admin or owner of the SimpleX group of this session approved for the rest of the session, it returns the hook output that allows the use, and Claude Code asks no permission unless its own rules require it;
- for any other tool, it returns an empty text.`,
  inputSchema: fromJsonSchema({type: "object", properties: {tool: {type: "string", description: "Name of the tool, from the hook's input."}}, required: ["tool"]} as JsonSchemaType),
}
// spec: spec/api.md#plugin-tools
const items = {type: "array", items: {type: "integer"}}
// spec: spec/api.md#plugin-tools
const promptTool = {
  description: `You never need to call \`prompt_submit\`.
The plugin's hooks module calls it before Claude Code passes you a prompt of the simplex channel:
- for a message that its sender withdrew, it returns {"drop":true}, and Claude Code drops the prompt;
- otherwise it returns {"drop":false};
- \`signal\` is the file that changes when a member withdraws a message you read.`,
  inputSchema: fromJsonSchema({type: "object", properties: {items: {...items, description: "The items of the prompt's channel tags."}}, required: ["items"]} as JsonSchemaType),
}
// spec: spec/api.md#plugin-tools
const turnTool = {
  description: `You never need to call \`turn_check\`.
The plugin's hooks module calls it when a member withdraws a message while your turn runs:
- it returns {"stop":[...]}, the messages of the turn that their senders withdrew, and the module then stops the turn;
- with \`stopped\`, it tells you in the simplex channel that those messages were withdrawn.`,
  inputSchema: fromJsonSchema({type: "object", properties: {items: {...items, description: "The items of the turn's channel tags."}, stopped: {...items, description: "The items whose turn the module stopped."}}, required: ["items"]} as JsonSchemaType),
}
// spec: spec/architecture.md#session-withdrawals
const noticeWaitMs = 2_000
// spec: spec/architecture.md#session-withdrawals
const maxKept = 100
// spec: spec/api.md#channel
const withdrawnText = "Withdrawn by its sender."
// spec: spec/api.md#channel
const stoppedText = "Your turn that worked on it was stopped."

// spec: spec/architecture.md#session-withdrawals
export interface ChannelMessage {
  content: string
  meta: {[key: string]: string}
}

interface Notice {
  from: string
  timer: NodeJS.Timeout
}

class ServiceStoppedError extends Error {
  constructor() {
    super(serviceStopped)
  }
}

export interface SessionIo {
  stdin: Readable
  stdout: Writable
  spawnService: SpawnService
  version: string
}

const defaultIo: SessionIo = {stdin: process.stdin, stdout: process.stdout, spawnService: root => spawnService(root), version}

// spec: spec/architecture.md#session-startsession
export async function startSession(env: NodeJS.ProcessEnv = process.env, io: SessionIo = defaultIo): Promise<void> {
  const id = env.CLAUDE_CODE_SESSION_ID
  if (!id) throw new ExitError("simplex-mcp session runs from the Claude Code plugin.", 2)
  if (!isSessionId(id)) throw new ExitError(`Not a Claude Code session ID: ${id}`, 2)
  let config: Config = defaultConfig
  let configError = interactive(env) ? undefined : unattendedRun
  try {
    config = readConfig(env)
  } catch (error) {
    if (!(error instanceof ConfigError)) throw error
    configError ??= error.message
  }
  const server = new McpServer({name: "simplex-mcp", version: io.version}, {instructions: `${instructions("Claude", "SimpleX service")}\n\n${channelInstructions}`, capabilities: {experimental: {"claude/channel": {}, "claude/channel/permission": {}}}})
  const notify = (notification: {method: string; params: {[key: string]: unknown}}): void => void server.server.notification(notification).catch(error => logError("SimpleX channel", error))
  const signal = withdrawalsFile(dataRoot(env), id)
  const withdrawals = new Withdrawals(
    message => notify({method: "notifications/claude/channel", params: {...message}}),
    () => {
      try {
        touchWithdrawalsFile(signal)
      } catch (error) {
        logError(signal, error)
      }
    },
  )
  const link = new ServiceLink(ServiceClient.forRoot(dataRoot(env)), {id, pid: process.ppid, project: env.CLAUDE_PROJECT_DIR || process.cwd(), config, record: resolve(env.CLAUDE_CONFIG_DIR || join(homedir(), ".claude"), "sessions", `${process.ppid}.json`), globalConfig: resolve(env.CLAUDE_CONFIG_DIR || homedir(), ".claude.json"), configDir: env.CLAUDE_CONFIG_DIR || undefined}, io, line => {
    const {prompt, permission, withdrawn} = line as AttachLine
    if (prompt !== undefined) withdrawals.passed(prompt.item, promptMessage(prompt))
    if (permission !== undefined) notify({method: "notifications/claude/channel/permission", params: {request_id: permission.requestId, behavior: permission.behavior}})
    if (withdrawn !== undefined) withdrawals.withdrawn(withdrawn)
  })
  registerTools(server, config.approve, async (name, input, call) => (configError === undefined ? link.call(name, input, call) : toolError(configError)), [replyTool, goalTool])
  server.registerTool("session_measure", measureTool, async input => {
    if (configError === undefined) link.measure(input as Limits).catch(error => logError("usage relay", error))
    return {content: [{type: "text", text: ""}]}
  })
  server.registerTool("pre_tool_use", hookTool, async input => ({content: [{type: "text", text: hookOutput(link.approvedBy((input as {tool: string}).tool))}]}))
  server.registerTool("prompt_submit", promptTool, async input => textResult({...withdrawals.submitted((input as {items: number[]}).items), signal}))
  server.registerTool("turn_check", turnTool, async input => {
    const {items, stopped = []} = input as {items: number[]; stopped?: number[]}
    return textResult(withdrawals.checked(items, stopped))
  })
  server.server.setNotificationHandler("notifications/claude/channel/permission_request", {params: permissionRequest}, params => {
    if (configError !== undefined) return
    const {request_id, tool_name, description, input_preview} = params as {[field in (typeof permissionFields)[number]]: string}
    link.permission({id, requestId: request_id, toolName: tool_name, description, inputPreview: input_preview}).catch(error => logError("permission relay", error))
  })
  const transport = new StdioServerTransport(io.stdin, io.stdout)
  transport.onclose = () => link.close()
  await server.connect(transport)
  if (configError === undefined) link.start()
}

export class ServiceLink {
  private connecting?: Promise<void>
  private attach?: AbortController
  private closed = false
  private refused = false
  private retry = firstRetry
  private retryTimer?: NodeJS.Timeout
  private measured?: {limits: Limits; at: number}
  private readonly approvedTools = new WeakMap<AbortController, Map<string, string>>()

  constructor(private readonly client: ServiceClient, private readonly request: SessionRequest, private readonly io: Pick<SessionIo, "spawnService" | "version">, private readonly onLine: (line: unknown) => void) {}

  // spec: spec/architecture.md#session-servicelink-approvedby
  approvedBy(tool: string): string | undefined {
    return this.attach === undefined ? undefined : this.approvedTools.get(this.attach)?.get(tool)
  }

  // spec: spec/architecture.md#session-servicelink-connect
  connect(): Promise<void> {
    if (this.refused) return Promise.reject(new Error(unattendedRun))
    this.connecting ??= this.open().catch(error => {
      this.connecting = undefined
      throw error
    })
    return this.connecting
  }

  // spec: spec/architecture.md#session-servicelink-connect
  start(): void {
    this.connect().then(
      () => {
        this.retry = firstRetry
        this.sendMeasured().catch(error => logError("usage relay", error))
      },
      error => {
        if (this.closed || this.refused) return
        logError("SimpleX service", error)
        if (!(error instanceof ProtocolError)) this.reconnect()
      },
    )
  }

  // spec: spec/architecture.md#session-servicelink-connect
  close(): void {
    this.closed = true
    clearTimeout(this.retryTimer)
    this.attach?.abort()
  }

  // spec: spec/architecture.md#session-servicelink-connect
  private reconnect(): void {
    if (this.closed) return
    clearTimeout(this.retryTimer)
    this.retryTimer = setTimeout(() => {
      this.retry = Math.min(this.retry * 2, lastRetry)
      this.start()
    }, this.retry).unref()
  }

  // spec: spec/architecture.md#session-servicelink-permission
  async permission(request: PermissionRequest): Promise<void> {
    if (this.refused) return
    await this.connect()
    await this.client.request("POST", "/permission", request)
  }

  // spec: spec/architecture.md#session-servicelink-measure
  async measure(limits: Limits): Promise<void> {
    this.measured = {limits, at: Date.now()}
    if (this.refused) return
    await this.connect()
    await this.sendMeasured()
  }

  // spec: spec/architecture.md#session-servicelink-measure
  private async sendMeasured(): Promise<void> {
    if (this.measured === undefined) return
    const {limits, at} = this.measured
    await this.client.request("POST", "/turn", {id: this.request.id, pid: this.request.pid, at, limits})
  }

  // spec: spec/architecture.md#session-servicelink-call
  async call(name: ToolName, input: unknown, call: ToolCall): Promise<CallToolResult | undefined> {
    for (let attempt = 1; ; attempt++) {
      try {
        return await this.forward(name, input, call)
      } catch (error) {
        if (call.signal.aborted) return undefined
        if (attempt < callAttempts && error instanceof SocketError && error.status === unknownSessionStatus) continue
        return toolError(this.refused ? unattendedRun : failureText(error))
      }
    }
  }

  // spec: spec/architecture.md#session-servicelink-forward
  private async forward(name: ToolName, input: unknown, call: ToolCall): Promise<CallToolResult | undefined> {
    const connection = this.connect()
    await connection
    let result: CallToolResult | null | undefined
    try {
      await this.client.stream("/call", {id: this.request.id, tool: name, input}, line => {
        const parsed = line as CallLine
        if ("progress" in parsed) call.progress(parsed.progress)
        else result = parsed.result
      }, call.signal)
    } catch (error) {
      if (!call.signal.aborted) this.disconnect(connection)
      throw error instanceof SocketError ? error : new ServiceStoppedError()
    }
    if (result === undefined) {
      this.disconnect(connection)
      throw new ServiceStoppedError()
    }
    return result ?? undefined
  }

  // spec: spec/architecture.md#session-servicelink-disconnect
  private disconnect(connection: Promise<void>): void {
    if (this.connecting !== connection) return
    this.connecting = undefined
    this.attach?.abort()
    this.attach = undefined
  }

  // spec: spec/architecture.md#session-servicelink-open
  private async open(): Promise<void> {
    await this.client.ensureService(this.io.version, this.io.spawnService)
    await this.client.request("POST", "/session", this.request).catch(error => {
      if (error instanceof SocketError && error.status === unattendedStatus) this.refused = true
      throw error
    })
    if (this.closed) return
    const controller = new AbortController()
    this.attach?.abort()
    this.attach = controller
    await new Promise<void>((resolve, reject) => {
      this.client
        .stream("/attach", {id: this.request.id, pid: this.request.pid}, line => {
          resolve()
          const {tools} = line as AttachLine
          if (tools !== undefined) this.approvedTools.set(controller, new Map(tools.map(({tool, approvedBy}) => [tool, approvedBy])))
          this.onLine(line)
        }, controller.signal)
        .then(() => reject(new ServiceStoppedError()), reject)
        .finally(() => {
          if (this.attach === controller) {
            this.attach = undefined
            this.connecting = undefined
          }
          this.reconnect()
        })
    })
  }
}

// spec: spec/architecture.md#session-failuretext
function failureText(error: unknown): string {
  if (isNotRunning(error) || (error instanceof SocketError && error.status === stoppingStatus)) return serviceStopped
  return errorText(error)
}

// spec: spec/api.md#plugin-results
function toolError(text: string): CallToolResult {
  return {content: [{type: "text", text}], isError: true}
}

// spec: spec/api.md#plugin-tools
function hookOutput(approvedBy: string | undefined): string {
  return approvedBy === undefined ? "" : JSON.stringify({hookSpecificOutput: {hookEventName: "PreToolUse", permissionDecision: "allow", permissionDecisionReason: `Approved for this session by ${approvedBy} in the session's SimpleX group.`}})
}

// spec: spec/architecture.md#session-channelnotification
function promptMessage(prompt: NonNullable<AttachLine["prompt"]>): ChannelMessage {
  return {content: prompt.text, meta: {from: prompt.from, item: String(prompt.item), ...(prompt.file === undefined ? {} : {file: prompt.file}), ...(prompt.replyTo?.item === undefined ? {} : {reply_to: String(prompt.replyTo.item)}), ...(prompt.replyTo?.from === undefined ? {} : {reply_to_from: prompt.replyTo.from}), ...(prompt.edited === true ? {edited: "true"} : {})}}
}

// spec: spec/api.md#channel
function notice(item: number, from: string, stopped: boolean): ChannelMessage {
  return {content: stopped ? `${withdrawnText} ${stoppedText}` : withdrawnText, meta: {from, item: String(item), withdrawn: "true"}}
}

// spec: spec/api.md#plugin-tools
function textResult(value: object): CallToolResult {
  return {content: [{type: "text", text: JSON.stringify(value)}]}
}

// spec: spec/architecture.md#session-withdrawals
export class Withdrawals {
  private heard = false
  private readonly queued = new Map<number, ChannelMessage>()
  private readonly read = new Set<number>()
  private readonly dropping = new Set<number>()
  private readonly pending = new Map<number, Notice>()
  private readonly stopping = new Map<number, Notice>()

  constructor(private readonly notify: (message: ChannelMessage) => void, private readonly signal: () => void, private readonly waitMs = noticeWaitMs) {}

  // spec: spec/architecture.md#session-withdrawals
  passed(item: number, message: ChannelMessage): void {
    this.queued.delete(item)
    this.queued.set(item, message)
    keepNewest(this.queued)
    this.notify(message)
  }

  // spec: spec/architecture.md#session-withdrawals
  withdrawn({item, from}: Withdrawal): void {
    if (!this.heard) return this.send(item, from, false)
    const queued = this.queued.has(item)
    if (queued) keepNewest(this.dropping.add(item))
    if (queued && !this.read.has(item)) return
    this.wait(this.pending, item, from)
    this.signal()
  }

  // spec: spec/architecture.md#session-withdrawals
  submitted(items: number[]): {drop: boolean} {
    this.heard = true
    const batch = [...new Set(items)]
    if (!batch.some(item => this.dropping.has(item))) {
      for (const item of batch) {
        this.queued.delete(item)
        this.read.delete(item)
        this.read.add(item)
      }
      keepNewest(this.read)
      return {drop: false}
    }
    for (const item of batch) {
      const message = this.queued.get(item)
      if (this.dropping.has(item)) this.queued.delete(item)
      else if (message !== undefined) this.notify(message)
    }
    return {drop: true}
  }

  // spec: spec/architecture.md#session-withdrawals
  checked(items: number[], stopped: number[]): {stop: number[]} {
    this.heard = true
    for (const item of stopped) this.end(this.stopping, item, true)
    const stop: number[] = []
    for (const [item, {from, timer}] of this.pending) {
      if (!items.includes(item)) {
        this.end(this.pending, item, false)
        continue
      }
      clearTimeout(timer)
      this.pending.delete(item)
      this.wait(this.stopping, item, from)
      stop.push(item)
    }
    return {stop}
  }

  private wait(notices: Map<number, Notice>, item: number, from: string): void {
    clearTimeout(notices.get(item)?.timer)
    notices.set(item, {from, timer: setTimeout(() => this.end(notices, item, false), this.waitMs).unref()})
  }

  private end(notices: Map<number, Notice>, item: number, stopped: boolean): void {
    const waiting = notices.get(item)
    if (waiting === undefined) return
    clearTimeout(waiting.timer)
    notices.delete(item)
    this.send(item, waiting.from, stopped)
  }

  private send(item: number, from: string, stopped: boolean): void {
    this.queued.delete(item)
    this.notify(notice(item, from, stopped))
  }
}

// spec: spec/architecture.md#session-withdrawals
function keepNewest(kept: Map<number, unknown> | Set<number>): void {
  for (const key of kept.keys()) {
    if (kept.size <= maxKept) return
    kept.delete(key)
  }
}
