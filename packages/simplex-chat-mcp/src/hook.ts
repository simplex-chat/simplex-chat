import {open, readFile, readdir} from "fs/promises"
import {homedir} from "os"
import {isAbsolute, join, relative} from "path"
import {lastApiError} from "./claude-code"
import {ServiceClient} from "./client"
import {interactive, interactiveEntrypoint, readConfig} from "./config"
import {dataRoot} from "./files"
import {errorText, logError, oneLine} from "./log"
import {duration, firstLine, shortened, small, stopMark, teammateStopLine, usageLimit, viewName} from "./messages"
import {AgentChange, AgentRole, AgentStart, AskLine, Decision, Failure, MonitorEvent, Prompt, Question, Step, TaskEnd, TaskStatus, TeammateFailure, TitleReply, TurnRequest} from "./protocol"
import {qrCodeText} from "./qr"
import {claudePid} from "./service-request"
import {SocketError, isNotRunning} from "./socket"
import {version} from "./version"

const minNodeMajor = 22
const serviceStopped = "The SimpleX service stopped; it starts again with the next tool call."
const unknownSession = 409
const turnAttempts = 15
const turnRetryMs = 1_000
// spec: spec/api.md#plugin-commands
const maxText = 250_000
// spec: spec/api.md#plugin-options
const answerReads = 20
// spec: spec/api.md#plugin-options
const promptReads = 600
// spec: spec/api.md#plugin-options
const compactionReads = 120
// spec: spec/api.md#plugin-options
const compactionReadFactor = 10
// spec: spec/api.md#plugin-options
const compactionAge = 60_000
// spec: spec/api.md#plugin-options
const compactionSkew = 5_000
// spec: spec/api.md#plugin-options
const transcriptReadMs = 100
const transcriptTailBytes = 1_048_576
const usageTailBytes = [4, 16, 64].map(mebibytes => mebibytes * 1_048_576)
// spec: spec/api.md#plugin-options
const compactionTailBytes = 4 * transcriptTailBytes
// spec: spec/api.md#plugin-options
const boundaryMarker = '"compact_boundary"'
// spec: spec/architecture.md#hook-answermodel
const deliveredCopy = "The SimpleX plugin sent this message to the agents in its to attribute. Do not pass it on."
// spec: spec/api.md#plugin-options
const tokenCount = new Intl.NumberFormat("en", {notation: "compact"})
const syntheticModel = "<synthetic>"
const statusEmoji = new Map([["completed", "✅"], ["failed", "❌"], ["stopped", "⏹️"], ["killed", "⏹️"]])
const teammatePrompt = /^Another Claude session sent a message[^:\n]*:\n<teammate-message /
const teammateMessage = /<teammate-message teammate_id="([^"]*)"([^>]*)>\n([\s\S]*?)\n<\/teammate-message>/g
const pluginTools = "mcp__plugin_simplex_simplex__"
const stepFields = ["description", "query", "url", "file_path", "path", "pattern", "command"]
// spec: spec/architecture.md#hook-stepof
const pluginToolUse = "toolu_plugin_"
// spec: spec/architecture.md#hook-stepof
const forwardedLine = "A member of the SimpleX group of this session wrote to you:"
// spec: spec/architecture.md#hook-ask
const maxPreview = 15_000
// spec: spec/architecture.md#hook-ask
const artifactUrl = /^https:\/\/claude\.ai\/(?:code\/)?artifact\//
// spec: spec/architecture.md#hook-failureof
const recordReadFactor = 10
// spec: spec/architecture.md#hook-failureof
const continueNotice = "continuing automatically"
// spec: spec/architecture.md#hook-agentstart
const handbackTool = "SubagentHandback"
// spec: spec/architecture.md#hook-agentstart
const agentRecordReads = 20
// spec: spec/architecture.md#hook-agentstart
const taskStatuses: TaskStatus[] = ["completed", "failed", "killed", "stopped"]
// spec: spec/architecture.md#hook-agentstart
const teammateKind = "in_process_teammate"
// spec: spec/architecture.md#hook-agentstart
const agentRecordFile = /^agent-(.+)\.meta\.json$/
// spec: spec/architecture.md#hook-limitstop
const limitStop = /^(.+) failed: .*?API error: (.+?) \(error type rate_limit\b/

// spec: spec/architecture.md#hook-agentstart
interface AgentRecord {
  agentType?: unknown
  description?: unknown
  toolUseId?: unknown
  taskKind?: unknown
  name?: unknown
}

// spec: spec/api.md#plugin-options
interface SessionStartInput {
  session_id: string
  session_title?: string
  transcript_path?: string
  cwd: string
  model?: string
  source?: string
}

// spec: spec/api.md#plugin-options
interface TurnInput {
  session_id: string
  hook_event_name?: string
  transcript_path?: string
  prompt_id?: string
  prompt?: string
  last_assistant_message?: string
  to_model?: string
  effort?: {level?: string}
  cwd?: string
  agent_id?: string
  agent_type?: string
  tool_response?: {[field: string]: unknown}
  tool_name?: string
  tool_input?: {[field: string]: unknown}
  tool_use_id?: string
  duration_ms?: number
  is_interrupt?: boolean
  error?: string
  notification_type?: string
  message?: string
  background_tasks?: unknown
}

// spec: spec/api.md#plugin-options
interface AskInput {
  session_id: string
  hook_event_name?: string
  tool_name?: string
  tool_input?: {[field: string]: unknown}
  agent_id?: string
  agent_type?: string
  mcp_server_name?: string
  message?: string
  mode?: string
  url?: string
}

// spec: spec/api.md#plugin-options
interface Origin {
  kind?: unknown
  name?: unknown
  from?: unknown
  body?: unknown
  handback?: unknown
  handbackReportText?: unknown
}

// spec: spec/api.md#plugin-options
interface TranscriptEntry {
  type?: unknown
  subtype?: unknown
  timestamp?: unknown
  compactMetadata?: {trigger?: unknown; preTokens?: unknown; postTokens?: unknown}
  isSidechain?: unknown
  isApiErrorMessage?: unknown
  promptId?: unknown
  origin?: Origin | null
  turnOrigin?: unknown
  operation?: unknown
  content?: unknown
  attachment?: {type?: unknown; prompt?: unknown; origin?: Origin | null; commandMode?: unknown}
  message?: {id?: unknown; model?: unknown; content?: unknown; usage?: Usage}
}

// spec: spec/api.md#plugin-options
interface Usage {
  input_tokens?: unknown
  cache_creation_input_tokens?: unknown
  cache_read_input_tokens?: unknown
  output_tokens?: unknown
}

interface Answer {
  text: string
  model?: string
  entry: TranscriptEntry
}

interface AnswerUsage {
  at: number
  usage: Usage
}

// spec: spec/architecture.md#hook-turnusage
interface TurnFigures {
  toolUses: number
  usage?: string
}

interface PromptKind {
  typed: boolean
  alert?: boolean
  note?: string
  peer?: string
  teammateFailure?: TeammateFailure
  midTurn?: boolean
  takenAt?: number
}

export interface HookOutput {
  systemMessage?: string
}

// spec: spec/api.md#plugin-options
export interface AskOutput {
  hookSpecificOutput: {hookEventName: "PermissionRequest"; decision: {behavior: "allow"; updatedInput?: object} | {behavior: "deny"; message: string}} | {hookEventName: "Elicitation"; action: "accept" | "decline"}
}

export interface HookDeps {
  client: Pick<ServiceClient, "ensureService" | "request" | "stream">
  nodeVersion: string
}

// spec: spec/architecture.md#hook-sessionstart
export async function sessionStart(stdin: string, env: NodeJS.ProcessEnv = process.env, deps?: HookDeps, at = performance.timeOrigin): Promise<HookOutput> {
  if (!interactive(env)) {
    if (interactiveEntrypoint(env)) await markUnattended(stdin, env, deps?.client)
    return {}
  }
  const nodeVersion = deps?.nodeVersion ?? process.versions.node
  if (Number(nodeVersion.split(".")[0]) < minNodeMajor) return {systemMessage: `SimpleX MCP needs Node.js ${minNodeMajor} or later; found ${nodeVersion}.`}
  try {
    const input = JSON.parse(stdin) as SessionStartInput
    const config = readConfig(env)
    const client = deps?.client ?? ServiceClient.forRoot(dataRoot(env))
    await client.ensureService(version)
    const {mainGroup, owner} = await client.request<TitleReply>("POST", "/title", {id: input.session_id, pid: claudePid(env), at, name: input.session_title, project: input.cwd, model: input.source === "compact" ? undefined : input.model, transcript: input.transcript_path, config, newContext: input.source === "clear" || input.source === "resume" || undefined})
    const {link, owners} = owner
    if (owners.length > 0 || link === undefined) return {}
    return {systemMessage: `SimpleX MCP: scan this QR code with the SimpleX app and tap Join to supervise your agents in "${mainGroup}":\n${qrCodeText(link, "plain")}\n${link}`}
  } catch (error) {
    return {systemMessage: `SimpleX MCP: ${isNotRunning(error) ? serviceStopped : errorText(error)}`}
  }
}

// spec: spec/architecture.md#hook-markunattended
async function markUnattended(stdin: string, env: NodeJS.ProcessEnv, client: HookDeps["client"] = ServiceClient.forRoot(dataRoot(env))): Promise<void> {
  const pid = claudePid(env)
  if (pid === undefined) return
  try {
    const input = JSON.parse(stdin) as SessionStartInput
    await client.ensureService(version)
    await client.request("POST", "/title", {id: input.session_id, pid, project: input.cwd, config: readConfig(env), unattended: true})
  } catch (error) {
    logError("SimpleX MCP session start", error)
  }
}

// spec: spec/architecture.md#hook-turn
export async function turn(stdin: string, env: NodeJS.ProcessEnv = process.env, client: HookDeps["client"] = ServiceClient.forRoot(dataRoot(env)), retryMs = turnRetryMs, at = performance.timeOrigin, readMs = transcriptReadMs): Promise<HookOutput> {
  if (!interactive(env)) return {}
  try {
    const input = JSON.parse(stdin) as TurnInput
    const lead = input.agent_id === undefined
    const request = {id: input.session_id, pid: claudePid(env), at, prompt: cut(input.prompt), answer: lead ? cut(input.last_assistant_message) : undefined, model: input.to_model, switched: input.to_model === undefined ? undefined : true, effort: lead ? input.effort?.level : undefined}
    if (input.hook_event_name === "PostCompact" && lead) await postTurn(client, {...request, compacted: true}, retryMs)
    const event = await eventFields(input, at, readMs, env)
    if (event !== undefined) await postTurn(client, {...request, ...event}, retryMs)
  } catch (error) {
    logError("SimpleX MCP turn", error)
  }
  return {}
}

// spec: spec/architecture.md#hook-turn
async function postTurn(client: HookDeps["client"], request: TurnRequest, retryMs: number): Promise<void> {
  await client.ensureService(version)
  for (let attempt = 1; ; attempt++) {
    try {
      await client.request("POST", "/turn", request)
      return
    } catch (error) {
      if (!(error instanceof SocketError && error.status === unknownSession) || attempt === turnAttempts) throw error
      await new Promise(resolve => setTimeout(resolve, retryMs))
    }
  }
}

// spec: spec/architecture.md#hook-ask
export async function ask(stdin: string, env: NodeJS.ProcessEnv = process.env, client: HookDeps["client"] = ServiceClient.forRoot(dataRoot(env)), at = performance.timeOrigin): Promise<AskOutput | undefined> {
  if (!interactive(env)) return undefined
  try {
    const input = JSON.parse(stdin) as AskInput
    const prompt = promptOf(input)
    if (prompt === undefined) return undefined
    await client.ensureService(version)
    let decision: Decision | undefined
    await client.stream("/ask", {id: input.session_id, pid: claudePid(env), at, ...prompt}, line => (decision = (line as AskLine).decision))
    return decision === undefined ? undefined : askOutput(input, prompt, decision)
  } catch (error) {
    logError("SimpleX MCP ask", error)
    return undefined
  }
}

// spec: spec/architecture.md#hook-ask
function promptOf(input: AskInput): Prompt | undefined {
  if (input.hook_event_name === "Elicitation") return input.mode === "url" && input.url !== undefined ? {kind: "link", server: input.mcp_server_name ?? "", message: input.message ?? "", url: input.url} : undefined
  const {tool_name: tool, tool_input: fields = {}, agent_id: agentId, agent_type: agentType} = input
  if (tool === undefined || tool.startsWith(pluginTools)) return undefined
  const agent = agentId === undefined ? undefined : (agentType ?? agentId)
  if (tool === "AskUserQuestion" || tool === "ExitPlanMode") return agent === undefined ? userPrompt(tool, fields) : undefined
  const terminalOnly = tool === "Artifact" || (tool === "WebFetch" && artifactUrl.test(stringOf(fields.url) ?? ""))
  if (terminalOnly && agent !== undefined) return undefined
  return {kind: "tool", tool, description: stringOf(fields.description) ?? "", preview: cut(inputPreview(tool, fields), maxPreview), ...(agent === undefined ? {} : {agent}), ...(terminalOnly ? {terminalOnly} : {})}
}

// spec: spec/architecture.md#hook-ask
function userPrompt(tool: "AskUserQuestion" | "ExitPlanMode", fields: {[field: string]: unknown}): Prompt | undefined {
  if (tool === "ExitPlanMode") return {kind: "plan", plan: cut(stringOf(fields.plan) ?? "")}
  const given: unknown[] = Array.isArray(fields.questions) ? fields.questions : []
  const questions = given.flatMap(value => questionOf(value) ?? [])
  return questions.length > 0 && questions.length === given.length ? {kind: "question", questions} : undefined
}

// spec: spec/architecture.md#hook-ask
function questionOf(value: unknown): Question | undefined {
  const {question, options: given, multiSelect} = (value ?? {}) as {question?: unknown; options?: unknown; multiSelect?: unknown}
  const options = (Array.isArray(given) ? given : []).flatMap((option: {label?: unknown; description?: unknown} | null) => (typeof option?.label === "string" ? [{label: option.label, description: stringOf(option.description) ?? ""}] : []))
  return typeof question === "string" && options.length > 0 ? {question, options, multiSelect: multiSelect === true} : undefined
}

// spec: spec/architecture.md#hook-ask
function askOutput({tool_input: fields = {}}: AskInput, {kind}: Prompt, decision: Decision): AskOutput {
  if (kind === "link") return {hookSpecificOutput: {hookEventName: "Elicitation", action: decision.behavior === "allow" ? "accept" : "decline"}}
  if (decision.behavior === "deny" || kind === "tool") return {hookSpecificOutput: {hookEventName: "PermissionRequest", decision: decision.behavior === "deny" ? decision : {behavior: "allow"}}}
  return {hookSpecificOutput: {hookEventName: "PermissionRequest", decision: {behavior: "allow", updatedInput: kind === "question" ? {...fields, answers: decision.answers ?? {}} : fields}}}
}

// spec: spec/architecture.md#hook-ask
function inputPreview(tool: string, fields: {[field: string]: unknown}): string {
  switch (tool) {
    case "Bash":
    case "PowerShell":
      return stringOf(fields.command) ?? ""
    case "Read":
    case "Write":
    case "Edit":
      return stringOf(fields.file_path) ?? ""
    case "NotebookEdit":
      return stringOf(fields.notebook_path) ?? ""
    default:
      return Object.entries(fields)
        .filter(([field]) => field !== "description")
        .map(([field, value]) => `${field}: ${stringOf(value) ?? JSON.stringify(value)}`)
        .join("\n")
  }
}

// spec: spec/architecture.md#hook-turn
async function eventFields(input: TurnInput, at: number, readMs: number, env: NodeJS.ProcessEnv): Promise<Partial<TurnRequest> | undefined> {
  switch (input.hook_event_name) {
    case "Stop": {
      const {model, figures} = await answerRecord(input, readMs)
      return {model: input.to_model ?? model, usage: figures?.usage, toolUses: figures?.toolUses, monitor: input.agent_id === undefined ? runningMonitors(input.background_tasks) : undefined}
    }
    case "StopFailure":
      return {answer: undefined, failure: await failureOf(input, readMs, env)}
    case "Notification":
      return input.notification_type === undefined ? undefined : {waiting: {kind: input.notification_type, text: shortened(firstLine(input.message ?? ""))}}
    case "UserPromptSubmit": {
      const kind = await promptKind(input, readMs)
      const task = taskOf(input.prompt)
      return task === undefined ? kind : {...kind, task}
    }
    case "PreToolUse":
    case "PostToolUse":
    case "PostToolUseFailure": {
      if (input.agent_id !== undefined) return agentEvent(input, readMs)
      if (input.tool_name === "Agent" || input.tool_name === "Workflow") return leadTask(input)
      const sends = input.tool_name === "SendMessage" && !forwarded(input.tool_name, input.tool_use_id ?? "", input.tool_input ?? {})
      const step = stepOf(input, sends ? await recipientOf(input.tool_input?.to, input.transcript_path) : undefined)
      return step === undefined ? undefined : {step, monitor: monitorStart(input)}
    }
    case "SubagentStart":
    case "SubagentStop":
      return agentEvent(input, readMs)
    case "PostCompact": {
      const note = await compactionNote(input, at, readMs)
      return note === undefined ? undefined : {note}
    }
    default:
      return {}
  }
}

// spec: spec/architecture.md#hook-failureof
async function failureOf({error = "unknown", last_assistant_message: message = "", transcript_path: path}: TurnInput, readMs: number, env: NodeJS.ProcessEnv): Promise<Failure> {
  const limit = error === usageLimit
  const autoContinue = limit && path !== undefined && (await findInTranscript(path, "", answerReads, readMs, tail => (continued(tail.toString()) ? true : undefined))) === true
  const menu = limit && !autoContinue && (await menuOpen(env, recordReadFactor * readMs))
  return {error, text: shortened(firstLine(message)), autoContinue, menu}
}

// spec: spec/architecture.md#hook-failureof
function continued(tail: string): boolean {
  const entries = tail.split("\n").flatMap(line => transcriptEntry(line) ?? [])
  const failed = entries.map(entry => entry.type === "assistant" && entry.isApiErrorMessage === true && entry.isSidechain !== true).lastIndexOf(true)
  return failed !== -1 && entries.slice(failed + 1).some(entry => entry.type === "system" && typeof entry.content === "string" && entry.content.includes(continueNotice))
}

// spec: spec/architecture.md#hook-failureof
async function menuOpen(env: NodeJS.ProcessEnv, ms: number): Promise<boolean> {
  const pid = claudePid(env)
  if (pid === undefined) return false
  await new Promise(resolve => setTimeout(resolve, ms))
  try {
    const record = JSON.parse(await readFile(join(env.CLAUDE_CONFIG_DIR || join(homedir(), ".claude"), "sessions", `${pid}.json`), "utf8")) as {waitingFor?: unknown}
    return record.waitingFor === "dialog open"
  } catch {
    return false
  }
}

// spec: spec/architecture.md#hook-answermodel
async function answerRecord({transcript_path: path, prompt_id: id, last_assistant_message: message}: TurnInput, readMs: number): Promise<{model?: string; figures?: TurnFigures}> {
  const answer = message?.trim()
  if (!path) return {}
  const last = answer
    ? await findInTranscript(path, answer, answerReads, readMs, tail => {
        const text = tail.toString()
        const entry = lastAnswer(text)
        return entry?.text === answer ? {...entry, tail: text} : undefined
      })
    : undefined
  const usage = last?.model === undefined ? undefined : last.entry.message?.usage
  const answeredAt = timeOf(last?.entry)
  const measured = usage === undefined || Number.isNaN(answeredAt) ? undefined : {at: answeredAt, usage}
  return {model: last?.model, figures: id === undefined ? undefined : await turnUsage(path, id, measured, last?.tail ?? "")}
}

// spec: spec/architecture.md#hook-turnusage
async function turnUsage(path: string, promptId: string, answer: AnswerUsage | undefined, tail: string): Promise<TurnFigures | undefined> {
  let figures = usageOf(tail, promptId, answer)
  for (const bytes of usageTailBytes) {
    if (figures !== undefined) return figures
    figures = usageOf((await readTail(path, bytes).catch(() => Buffer.alloc(0))).toString(), promptId, answer)
  }
  return figures
}

// spec: spec/architecture.md#hook-turnusage
function usageOf(tail: string, promptId: string, answer: AnswerUsage | undefined): TurnFigures | undefined {
  const lines = tail.split("\n")
  const first = lines.findIndex(line => line.includes(promptId) && startsTurn(transcriptEntry(line), promptId))
  if (first === -1) return undefined
  const output = new Map<unknown, number>()
  const toolUses = new Set<unknown>()
  for (const line of lines.slice(first + 1)) {
    const result = line.includes('"tool_result"') && line.includes(promptId)
    const entry = result || line.includes('"type":"assistant"') ? transcriptEntry(line) : undefined
    if (entry?.type === "assistant" && entry.isSidechain !== true && entry.message?.model !== syntheticModel) output.set(entry.message?.id, count(entry.message?.usage?.output_tokens))
    if (entry?.type === "user" && entry.isSidechain !== true && entry.promptId === promptId) for (const toolUse of toolResultIds(entry.message?.content)) toolUses.add(toolUse)
  }
  const ms = answer === undefined ? NaN : answer.at - timeOf(transcriptEntry(lines[first]))
  if (answer === undefined || Number.isNaN(ms)) return {toolUses: toolUses.size}
  const written = [...output.values()].reduce((sum, tokens) => sum + tokens, 0)
  const {usage} = answer
  const context = count(usage.input_tokens) + count(usage.cache_creation_input_tokens) + count(usage.cache_read_input_tokens)
  return {toolUses: toolUses.size, usage: `${duration(ms)} · ${tokenCount.format(written)} output tokens · ${tokenCount.format(context)} tokens in context`}
}

// spec: spec/architecture.md#hook-turnusage
function startsTurn(entry: TranscriptEntry | undefined, promptId: string): boolean {
  return entry !== undefined && isPrompt(entry) && entry.promptId === promptId
}

// spec: spec/architecture.md#hook-turnusage
function timeOf(entry: TranscriptEntry | undefined): number {
  return typeof entry?.timestamp === "string" ? Date.parse(entry.timestamp) : NaN
}

// spec: spec/architecture.md#hook-turnusage
function count(value: unknown): number {
  return typeof value === "number" ? value : 0
}

// spec: spec/architecture.md#hook-answermodel
async function promptKind({transcript_path: path, prompt_id: id, prompt}: TurnInput, readMs: number): Promise<PromptKind> {
  const text = prompt?.trim()
  if (!path || !text) return {typed: false}
  return (await findInTranscript(path, text, promptReads, readMs, (tail, last) => promptRecord(tail.toString(), id, text, last))) ?? {typed: false}
}

// spec: spec/architecture.md#hook-compactionnote
async function compactionNote({transcript_path: path, agent_id: agent}: TurnInput, at: number, readMs: number): Promise<string | undefined> {
  if (!path || agent !== undefined) return undefined
  const boundary = await findInTranscript(path, "", compactionReads, compactionReadFactor * readMs, tail => (tail.includes(boundaryMarker) ? recentBoundary(tail.toString(), at) : undefined), compactionTailBytes)
  if (boundary === undefined) return undefined
  const {trigger, preTokens, postTokens} = boundary.compactMetadata ?? {}
  const counts = typeof preTokens === "number" && typeof postTokens === "number" ? `: ${tokenCount.format(preTokens)} → ${tokenCount.format(postTokens)} tokens` : ""
  return `⚙️ Context summarised ${trigger === "manual" ? "on request" : "automatically"}${counts}`
}

// spec: spec/architecture.md#hook-compactionnote
function recentBoundary(tail: string, at: number): TranscriptEntry | undefined {
  const boundaries = tail.split("\n").flatMap(line => (line.includes(boundaryMarker) ? (transcriptEntry(line) ?? []) : []))
  const created = (entry: TranscriptEntry): number => Date.parse(String(entry.timestamp))
  return boundaries.filter(entry => entry.type === "system" && entry.subtype === "compact_boundary" && entry.isSidechain !== true && created(entry) >= at - compactionAge && created(entry) <= at + compactionSkew).at(-1)
}

// spec: spec/architecture.md#hook-answermodel
async function findInTranscript<T>(path: string, text: string, reads: number, readMs: number, find: (tail: Buffer, last: boolean) => T | undefined, tailBytes = transcriptTailBytes): Promise<T | undefined> {
  const bytes = tailBytes + 2 * Buffer.byteLength(text)
  for (let read = 1; ; read++) {
    const tail = await readTail(path, bytes).catch(() => Buffer.alloc(0))
    const found = find(tail, read === reads)
    if (found !== undefined || read === reads) return found
    await new Promise(resolve => setTimeout(resolve, readMs))
  }
}

// spec: spec/architecture.md#hook-answermodel
async function readTail(path: string, bytes: number): Promise<Buffer> {
  const file = await open(path, "r")
  try {
    const {size} = await file.stat()
    const length = Math.min(size, bytes)
    const buffer = Buffer.alloc(length)
    const {bytesRead} = await file.read(buffer, 0, length, size - length)
    return buffer.subarray(0, bytesRead)
  } finally {
    await file.close()
  }
}

// spec: spec/architecture.md#hook-answermodel
function lastAnswer(tail: string): Answer | undefined {
  const lines = tail.split("\n")
  for (let i = lines.length - 1; i >= 0; i--) {
    const entry = transcriptEntry(lines[i])
    if (entry?.type !== "assistant" || entry.isSidechain === true) continue
    const {model, content} = entry.message ?? {}
    return {text: textOf(content), model: typeof model === "string" && model !== syntheticModel ? model : undefined, entry}
  }
  return undefined
}

// spec: spec/architecture.md#hook-answermodel
function promptRecord(tail: string, id: string | undefined, text: string, last: boolean): PromptKind | undefined {
  const entries = tail.split("\n").flatMap(line => transcriptEntry(line) ?? [])
  const first = id === undefined ? -1 : entries.findIndex(entry => entry.type === "user" && entry.isSidechain !== true && entry.promptId === id)
  if (first === -1 && id !== undefined && !last) return undefined
  const after = entries.slice(Math.max(first, 0))
  const records = after.flatMap((entry, i) => (recordText(entry) === text ? [i] : []))
  const queuedAfter = (start: number): boolean => after.slice(start).some(entry => entry.type === "queue-operation" && entry.operation === "enqueue" && textOf(entry.content) === text)
  const record = records.at(-1)
  if (record !== undefined && !queuedAfter(record + 1)) return recordKind(after[record], id, text)
  if (!last) return undefined
  if (record !== undefined) {
    const kind = recordKind(after[record], id, text)
    return kind.typed ? {...kind, midTurn: true} : kind
  }
  if (queuedAfter(0)) return {typed: true, midTurn: true}
  return first === -1 ? undefined : {typed: after.some(entry => isPrompt(entry) && entry.promptId === id && entry.origin?.kind === "human")}
}

// spec: spec/architecture.md#hook-answermodel
function isPrompt(entry: TranscriptEntry): boolean {
  const content = entry.message?.content
  const toolResult = Array.isArray(content) && content.some((part: {type?: unknown} | null) => part?.type === "tool_result")
  return entry.type === "user" && entry.isSidechain !== true && !toolResult && !textOf(content).startsWith(deliveredCopy)
}

// spec: spec/architecture.md#hook-answermodel
function recordText(entry: TranscriptEntry): string | undefined {
  if (isPrompt(entry)) return textOf(entry.message?.content)
  if (entry.type === "attachment" && entry.isSidechain !== true && entry.attachment?.type === "queued_command") return textOf(entry.attachment.prompt)
  return undefined
}

// spec: spec/architecture.md#hook-answermodel
function recordKind(record: TranscriptEntry, id: string | undefined, text: string): PromptKind {
  const origin = record.type === "attachment" ? (record.attachment?.origin ?? (record.attachment?.commandMode === "task-notification" ? {kind: "task-notification"} : undefined)) : record.origin
  const failure = origin?.kind === undefined && record.turnOrigin !== "scheduled" ? teammateFailure(text) : undefined
  const note = noteOf(origin, record.turnOrigin, text) ?? (failure === undefined ? undefined : teammateStopLine(failure.name, failure.reason))
  const peer = origin?.kind === "peer" ? (stringOf(origin.from) ?? stringOf(origin.name)) : undefined
  const midTurn = record.type !== "user" || (id !== undefined && record.promptId !== id)
  const takenAt = record.type === "user" && midTurn ? timeOf(record) : NaN
  return {typed: origin?.kind === "human", ...(note === undefined ? {} : {note: small(shortened(note))}), ...(note?.startsWith(stopMark) ? {alert: true} : {}), ...(peer === undefined ? {} : {peer}), ...(failure === undefined ? {} : {teammateFailure: failure}), ...(midTurn ? {midTurn} : {}), ...(Number.isNaN(takenAt) ? {} : {takenAt})}
}

// spec: spec/architecture.md#hook-noteof
function noteOf(origin: Origin | null | undefined, turnOrigin: unknown, text: string): string | undefined {
  switch (origin?.kind) {
    case "human":
    case "channel":
      return undefined
    case "task-notification":
      return taskNote(text)
    case "peer":
      return origin.handback === true
        ? `📋 Report from subagent ${peerName(origin)}: ${firstLine(stringOf(origin.handbackReportText) ?? stringOf(origin.body) ?? text)}`
        : `✉️ Message from ${peerName(origin)}: ${firstLine(stringOf(origin.body) ?? text)}`
    case "auto-continuation":
      return `🔄 Automatic prompt: ${firstLine(text)}`
    case undefined:
      return turnOrigin === "scheduled" ? `⏰ Scheduled prompt: ${firstLine(text)}` : undefined
    default:
      return typeof origin?.kind === "string" ? `⚙️ Claude Code: ${firstLine(text)}` : undefined
  }
}

// spec: spec/architecture.md#hook-noteof
function taskNote(text: string): string {
  const block = /<task-notification>([\s\S]*?)<\/task-notification>/.exec(text)?.[1]
  if (block === undefined) return `🔔 ${firstLine(text)}`
  const field = (name: string): string => firstLine(decoded(new RegExp(`<${name}>([\\s\\S]*?)</${name}>`).exec(block)?.[1] ?? ""))
  const summary = field("summary") || "Task notification"
  const limit = limitStop.exec(summary)
  if (limit !== null) return `${stopMark} ${limit[1]} stopped: ${limit[2]}`
  const event = field("event")
  const emoji = statusEmoji.get(field("status")) ?? (event === "" ? "🔔" : "📡")
  return `${emoji} ${summary}${event === "" ? "" : `: ${event}`}`
}

// spec: spec/architecture.md#hook-limitstop
function teammateFailure(text: string): TeammateFailure | undefined {
  if (!teammatePrompt.test(text)) return undefined
  return [...text.matchAll(teammateMessage)].map(teammateStop).find(failure => failure !== undefined)
}

// spec: spec/architecture.md#hook-limitstop
function teammateStop([, sender, , body]: RegExpMatchArray): TeammateFailure | undefined {
  try {
    const {type, idleReason, failureReason} = (JSON.parse(body) ?? {}) as {type?: unknown; idleReason?: unknown; failureReason?: unknown}
    return type === "idle_notification" && idleReason === "failed" ? {name: decoded(sender), reason: firstLine(stringOf(failureReason) ?? "")} : undefined
  } catch {
    return undefined
  }
}

// spec: spec/architecture.md#hook-noteof
function peerName(origin: Origin): string {
  return oneLine(stringOf(origin.name) ?? stringOf(origin.from) ?? "another session")
}

// spec: spec/architecture.md#hook-stepof
function stepOf({tool_use_id: id, tool_name: tool, agent_id: agent, hook_event_name: event, tool_input: fields = {}, cwd, is_interrupt: interrupted, duration_ms: ms}: TurnInput, recipient?: string): Step | undefined {
  if (id === undefined || tool === undefined || agent !== undefined || tool.startsWith(pluginTools) || forwarded(tool, id, fields)) return undefined
  const text = shortened(stepText(tool, fields, cwd, recipient))
  if (event === "PreToolUse") return {id, text: small(text)}
  if (event === "PostToolUse" && (fields.run_in_background === true || tool === "Monitor")) return {id, text: small(`${text} (in background)`), end: true}
  const outcome = event === "PostToolUse" ? "" : interrupted === true ? " ⏹️" : " ❌"
  return {id, text: small(`${text}${outcome}${ms === undefined ? "" : ` ${duration(ms)}`}`), end: true}
}

// spec: spec/architecture.md#hook-stepof
function forwarded(tool: string, id: string, {message}: {[field: string]: unknown}): boolean {
  return tool === "SendMessage" && id.startsWith(pluginToolUse) && stringOf(message)?.startsWith(forwardedLine) === true
}

// spec: spec/architecture.md#hook-agentstart
async function agentEvent(input: TurnInput, readMs: number): Promise<Partial<TurnRequest> | undefined> {
  const change = agentChange(input)
  if (input.agent_id === undefined || change === undefined) return undefined
  const agent = await agentRecord(input, input.hook_event_name === "SubagentStart" ? agentRecordReads : 1, readMs)
  return agent === undefined ? undefined : {agent: {id: input.agent_id, agent, ...(await withDetails(change, agent, input))}}
}

// spec: spec/architecture.md#hook-agentstart
async function withDetails(change: AgentChange, agent: AgentStart, {transcript_path: path, agent_id: sender}: TurnInput): Promise<AgentChange> {
  if ("message" in change) {
    const toAgent = await recipientOf(change.message.to, path, sender)
    return toAgent === undefined ? change : {message: {...change.message, toAgent}}
  }
  if ("stop" in change && agent.role === "teammate") {
    const error = await lastApiError(agent.transcript)
    return error === undefined ? change : {...change, error}
  }
  return change
}

// spec: spec/architecture.md#hook-agentstart
async function recipientOf(to: unknown, path: string | undefined, sender?: string): Promise<string | undefined> {
  if (typeof to !== "string") return undefined
  const ref = to.toLowerCase()
  return (await sessionAgents(path)).find(({id, name}) => id !== sender && (id === to || name.toLowerCase() === ref))?.name
}

// spec: spec/architecture.md#hook-agentstart
async function sessionAgents(path: string | undefined): Promise<{id: string; name: string}[]> {
  if (!path) return []
  const folder = join(path.replace(/\.jsonl$/, ""), "subagents")
  const files = await readdir(folder).catch((): string[] => [])
  const agents = await Promise.all(
    files.map(async file => {
      const id = agentRecordFile.exec(file)?.[1]
      const record = id === undefined ? null : await readFile(join(folder, file), "utf8").then(text => JSON.parse(text) as AgentRecord | null).catch(() => null)
      const role = record === null ? undefined : agentRole(record, stringOf(record.agentType))
      return id === undefined || role === undefined || role.role === "subagent" ? [] : [{id, name: role.name}]
    }),
  )
  return agents.flat()
}

// spec: spec/architecture.md#hook-agentstart
async function agentRecord({agent_id: id, agent_type: type, transcript_path: path}: TurnInput, reads: number, readMs: number): Promise<AgentStart | undefined> {
  if (id === undefined || !path) return undefined
  const folder = join(path.replace(/\.jsonl$/, ""), "subagents")
  for (let read = 1; read <= reads; read++) {
    const record = await readFile(join(folder, `agent-${id}.meta.json`), "utf8").then(text => (JSON.parse(text) as AgentRecord | null) ?? undefined).catch(() => undefined)
    if (record !== undefined) {
      const role = agentRole(record, type)
      const description = typeof record.description === "string" ? shortened(firstLine(record.description)) : ""
      return role === undefined ? undefined : {description, transcript: join(folder, `agent-${id}.jsonl`), ...role}
    }
    if (read < reads) await new Promise(resolve => setTimeout(resolve, readMs))
  }
  return undefined
}

// spec: spec/architecture.md#hook-agentstart
function agentRole({agentType, toolUseId, taskKind, name}: AgentRecord, type: string | undefined): AgentRole | undefined {
  const named = typeof name === "string" ? name.trim() : ""
  const toolUse = typeof toolUseId === "string" ? {toolUse: toolUseId} : {}
  const teammate = named || type
  if (taskKind === teammateKind) return teammate ? {role: "teammate", name: teammate} : undefined
  if (taskKind !== undefined) return undefined
  return named !== "" ? {role: "named", name: named, ...toolUse} : {role: "subagent", type: type ?? (typeof agentType === "string" ? agentType : "agent"), ...toolUse}
}

// spec: spec/architecture.md#hook-agentstart
function agentChange({hook_event_name: event, tool_use_id: toolUse, tool_name: tool, tool_input: fields = {}, tool_response: response = {}, cwd, last_assistant_message: answer}: TurnInput): AgentChange | undefined {
  if (event === "SubagentStart") return {start: true}
  if (event === "SubagentStop") return {stop: cut(answer ?? "")}
  if (toolUse === undefined || tool === undefined) return undefined
  if (tool === handbackTool) return event === "PreToolUse" ? {report: cut(stringOf(fields.message) ?? "")} : undefined
  if (tool === "SendMessage") return event === "PostToolUse" && response.success === true ? messageOf(fields) : undefined
  return {step: {id: toolUse, text: shortened(stepText(tool, fields, cwd)), ...(event === "PreToolUse" ? {} : {end: true})}}
}

// spec: spec/architecture.md#hook-agentstart
function messageOf({to, message, summary, ...input}: {[field: string]: unknown}): AgentChange | undefined {
  const request = typeof message === "object" && message !== null ? (message as {[field: string]: unknown}) : input
  if (request.type === "shutdown_response") return request.approve === true ? {shutdown: true} : undefined
  const text = stringOf(message) ?? ""
  return typeof to === "string" && text.trim() !== "" ? {message: {to, text: cut(text), ...(typeof summary === "string" ? {summary} : {})}} : undefined
}

// spec: spec/architecture.md#hook-agentstart
function leadTask({hook_event_name: event, tool_name: tool, tool_use_id: toolUse, tool_response: response = {}, is_interrupt: interrupted}: TurnInput): Partial<TurnRequest> | undefined {
  if (toolUse === undefined || event === "PreToolUse") return undefined
  if (tool === "Workflow") {
    const {runId: run, workflowName: name, transcriptDir: folder} = response
    return event === "PostToolUse" && typeof run === "string" && typeof name === "string" && typeof folder === "string" ? {workflow: {toolUse, run, name, folder}} : undefined
  }
  if (event === "PostToolUseFailure") return {task: {toolUse, status: interrupted === true ? "killed" : "failed"}}
  const {status, totalTokens: tokens, totalToolUseCount: steps, totalDurationMs: ms} = response
  return status === "completed" ? {task: {toolUse, status, ...figures(tokens, steps, ms)}} : undefined
}

// spec: spec/architecture.md#hook-agentstart
function taskOf(prompt: string | undefined): TaskEnd | undefined {
  const block = prompt === undefined ? undefined : /<task-notification>([\s\S]*?)<\/task-notification>/.exec(prompt)?.[1]
  if (block === undefined) return undefined
  const field = (name: string): string | undefined => new RegExp(`<${name}>([^<]*)</${name}>`).exec(block)?.[1]?.trim()
  const toolUse = field("tool-use-id")
  const status = taskStatuses.find(known => known === field("status"))
  if (toolUse === undefined || status === undefined) return undefined
  return {toolUse, status, ...figures(Number(field("subagent_tokens")), Number(field("tool_uses")), Number(field("duration_ms")))}
}

// spec: spec/architecture.md#hook-agentstart
function figures(tokens: unknown, steps: unknown, ms: unknown): Pick<TaskEnd, "tokens" | "steps" | "ms"> {
  const of = (value: unknown): number | undefined => (typeof value === "number" && Number.isFinite(value) ? value : undefined)
  return {tokens: of(tokens), steps: of(steps), ms: of(ms)}
}

// spec: spec/architecture.md#hook-monitors
function monitorStart({hook_event_name: event, tool_name: tool, tool_input: fields = {}, tool_response: response = {}}: TurnInput): MonitorEvent | undefined {
  const {taskId} = response
  return event === "PostToolUse" && tool === "Monitor" && fields.ws !== undefined && typeof taskId === "string" ? {start: taskId} : undefined
}

// spec: spec/architecture.md#hook-monitors
function runningMonitors(tasks: unknown): MonitorEvent | undefined {
  if (!Array.isArray(tasks)) return undefined
  return {running: tasks.flatMap((task: {id?: unknown; type?: unknown} | null) => (task?.type === "monitor" && typeof task.id === "string" ? [task.id] : []))}
}

// spec: spec/architecture.md#hook-stepof
function stepText(tool: string, fields: {[field: string]: unknown}, cwd: string | undefined, recipient?: string): string {
  const field = (name: string): string => firstLine(stringOf(fields[name]) ?? "")
  const path = (name: string): string => displayPath(field(name), cwd)
  switch (tool) {
    case "Bash":
      return `💻 ${field("description") || field("command")}`
    case "Read":
      return `📖 Read ${path("file_path")}`
    case "Edit":
      return `✏️ Edit ${path("file_path")}`
    case "Write":
      return `✏️ Write ${path("file_path")}`
    case "NotebookEdit":
      return `✏️ Edit ${path("notebook_path")}`
    case "Grep":
    case "Glob": {
      const where = path("path")
      return `🔍 ${tool} ${field("pattern")}${where === "" ? "" : ` in ${where}`}`
    }
    case "WebFetch":
      return `🌐 Fetch ${field("url")}`
    case "WebSearch":
      return `🔍 Search ${field("query")}`
    case "Agent":
      return `🤖 Agent: ${field("description")}`
    case "SendMessage": {
      const summary = field("summary") || field("message")
      return recipient !== undefined && summary !== "" ? `→ @${viewName(recipient)}: ${summary}` : "🔧 SendMessage"
    }
    default: {
      const value = stepFields.map(field).find(text => text !== "")
      const icon = /search/i.test(tool.split("__").at(-1) ?? "") ? "🔍" : "🔧"
      return `${icon} ${oneLine(tool)}${value === undefined ? "" : `: ${value}`}`
    }
  }
}

// spec: spec/architecture.md#hook-stepof
function displayPath(path: string, cwd: string | undefined): string {
  if (cwd === undefined || path === "") return path
  const inside = relative(cwd, path)
  return isAbsolute(inside) || inside.startsWith("..") ? path : inside
}

// spec: spec/architecture.md#hook-noteof
function decoded(text: string): string {
  return text.replace(/&lt;/g, "<").replace(/&gt;/g, ">").replace(/&quot;/g, '"').replace(/&apos;/g, "'").replace(/&amp;/g, "&")
}

// spec: spec/architecture.md#hook-noteof
function stringOf(value: unknown): string | undefined {
  return typeof value === "string" ? value : undefined
}

// spec: spec/api.md#plugin-options
function transcriptEntry(line: string): TranscriptEntry | undefined {
  if (!line.startsWith("{")) return undefined
  try {
    return JSON.parse(line)
  } catch {
    return undefined
  }
}

// spec: spec/api.md#plugin-options
function textOf(content: unknown): string {
  if (typeof content === "string") return content.trim()
  if (!Array.isArray(content)) return ""
  return content.flatMap((part: {type?: unknown; text?: unknown} | null) => (part?.type === "text" && typeof part.text === "string" ? [part.text] : [])).join("\n").trim()
}

// spec: spec/architecture.md#hook-turnusage
function toolResultIds(content: unknown): unknown[] {
  return Array.isArray(content) ? content.flatMap((part: {type?: unknown; tool_use_id?: unknown} | null) => (part?.type === "tool_result" ? [part.tool_use_id] : [])) : []
}

// spec: spec/api.md#plugin-commands
function cut(text: string, max?: number): string
function cut(text: string | undefined, max?: number): string | undefined
function cut(text: string | undefined, max = maxText): string | undefined {
  return text === undefined || text.length <= max ? text : `${text.slice(0, max).replace(/[\ud800-\udbff]$/, "")}…`
}
