import {join} from "path"
import {AppendedLines, QuotaLimit} from "./claude-code"
import {firstLine, liveLineMs, shortened, small, utcMinutes, viewName} from "./messages"
import type {AgentStart, Step, TaskEnd, TaskStatus, WorkflowRun} from "./protocol"

// spec: spec/architecture.md#agents-agents
const stallMs = 120_000
// spec: spec/architecture.md#agents-agents
const stallCallMs = 600_000
// spec: spec/architecture.md#agents-agents
const maxEnded = 100
// spec: spec/architecture.md#agents-agenttext
const statusEmoji: {[status in TaskStatus]: string} = {completed: "✅", failed: "❌", killed: "⏹️", stopped: "⏹️"}

// spec: spec/architecture.md#agents-agents
export interface Live {
  item?: Promise<number | undefined>
  edits: Promise<void>
  sent: string
  sentState: CardState
  sentAt: number
  postedAt: number
}

// spec: spec/architecture.md#agents-agents
export interface End {
  status: TaskStatus
  at: number
  tokens?: number
  steps?: number
  ms?: number
  awaitsStop?: true
}

// spec: spec/architecture.md#agents-agents
type Run = {state: "working"} | {state: "ended"; end: End}

// spec: spec/architecture.md#agents-agents
type Idle = {state: "idle"; since: number}

// spec: spec/architecture.md#agents-agents
export type Agent = Live & AgentStart & {
  kind: "agent"
  id: string
  startedAt: number
  lastEventAt: number
  steps: number
  open: Map<string, string>
  last?: string
  tokens?: number
  limit?: QuotaLimit
  result?: string
  alerted?: true
} & ({role: "subagent" | "named"; run: Run} | {role: "teammate"; run: Run | Idle})

// spec: spec/architecture.md#agents-agents
export type NamedAgent = Agent & {role: "named" | "teammate"}

// spec: spec/architecture.md#agents-agents
interface Turn {
  held: {text: string; at: number}[]
  endedAt: number
  postAt: number
}

// spec: spec/architecture.md#agents-agents
export interface JournalEntry {
  state: "started" | "result" | "failed"
  agentId: string
  phase: string
}

// spec: spec/architecture.md#agents-agents
export interface Workflow extends Live {
  kind: "workflow"
  toolUse: string
  name: string
  folder: string
  startedAt: number
  journal: Map<string, JournalEntry>
  phases: string[]
  tokens: Map<string, number>
  limits: Map<string, QuotaLimit>
  counted: Set<string>
  lines: AppendedLines
  run: Run
}

// spec: spec/architecture.md#agents-agents
export type Card = Agent | Workflow

// spec: spec/architecture.md#agents-agents
export class Agents {
  private cards: Card[] = []
  private readonly turns = new Map<string, Turn>()

  all(): Card[] {
    return this.cards
  }

  live(): Card[] {
    return this.cards.filter(({run}) => run.state !== "ended")
  }

  working(): Card[] {
    return this.cards.filter(({run}) => run.state === "working")
  }

  has(id: string): boolean {
    return this.newest(id) !== undefined
  }

  start(id: string, start: AgentStart, at: number, ends = false): Agent {
    const known = this.newest(id)
    if (known !== undefined && isNamed(known) && continues(known, at, ends)) {
      if (known.run.state === "idle" && !ends && newer(known, at)) {
        known.run = {state: "working"}
        known.startedAt = at
        known.lastEventAt = at
        delete known.alerted
      }
      if (known.run.state === "ended" && newer(known, at)) delete known.run.end.awaitsStop
      return known
    }
    if (known?.role === "subagent" && known.run.state === "working") return known
    const agent: Agent = {kind: "agent", id, ...start, startedAt: at, lastEventAt: at, steps: 0, open: new Map(), edits: Promise.resolve(), sent: "", sentState: "working", sentAt: -Infinity, postedAt: at, run: {state: "working"}}
    this.add(agent)
    return agent
  }

  workflow({toolUse, name, folder}: WorkflowRun, now: number): Workflow {
    const workflow: Workflow = {kind: "workflow", toolUse, name, folder, startedAt: now, journal: new Map(), phases: [], tokens: new Map(), limits: new Map(), counted: new Set(), lines: new AppendedLines(), edits: Promise.resolve(), sent: "", sentState: "working", sentAt: -Infinity, postedAt: now, run: {state: "working"}}
    this.add(workflow)
    return workflow
  }

  step(id: string, {id: toolUse, text, end}: Step, at: number): void {
    const agent = this.agent(id)
    if (agent === undefined) return
    agent.lastEventAt = at
    if (end !== true) {
      agent.steps++
      agent.open.set(toolUse, text)
    } else if (agent.open.delete(toolUse)) agent.last = text
  }

  report(id: string, text: string): void {
    const agent = this.agent(id)
    if (agent !== undefined && text !== "") agent.result = text
  }

  newText(id: string, text: string): NamedAgent | undefined {
    const agent = this.newest(id)
    if (agent === undefined || !isNamed(agent) || blank(text)) return undefined
    agent.result = text
    return agent
  }

  repeats(id: string, text: string): boolean {
    return this.newest(id)?.result?.trim() === text.trim()
  }

  hold(id: string, text: string, at: number): void {
    const turn = this.turn(id)
    if (turn !== undefined) turn.held = [...turn.held, {text, at}].sort((a, b) => a.at - b.at)
  }

  endTurn(id: string, text: string, at: number): boolean {
    const turn = this.turn(id)
    const final = !blank(text)
    if (turn !== undefined && at >= turn.endedAt) {
      turn.endedAt = at
      if (final) turn.postAt = at
    }
    return final
  }

  closeTurn(id: string, at: number): void {
    const agent = this.newest(id)
    if (agent !== undefined && (this.turns.get(id)?.endedAt ?? -Infinity) < agent.startedAt) this.endTurn(id, "", at)
  }

  closeTurns(at: number): void {
    for (const card of this.cards) if (isNamed(card)) this.closeTurn(card.id, at)
  }

  release(): {id: string; text: string}[] {
    return [...this.turns].flatMap(([id, turn]) => {
      const {held, endedAt, postAt} = turn
      turn.held = held.filter(message => message.at >= endedAt)
      const newest = held.filter(message => message.at < endedAt).at(-1)
      if (newest === undefined || newest.at <= postAt) return []
      turn.postAt = newest.at
      return [{id, text: newest.text}]
    })
  }

  shutdown(id: string, at: number): Agent | undefined {
    const agent = this.newest(id)
    if (agent?.role !== "teammate" || agent.run.state === "ended") return undefined
    agent.run = {state: "ended", end: {status: "completed", at, awaitsStop: true}}
    return agent
  }

  fail(id: string, reason: string, at: number): Agent | undefined {
    const agent = this.newest(id)
    if (agent === undefined || agent.run.state === "ended" || !newer(agent, at)) return undefined
    agent.result = reason
    agent.run = {state: "ended", end: {status: "failed", at}}
    return agent
  }

  stop(id: string, text: string, at: number): Agent | undefined {
    const agent = this.newest(id)
    if (agent === undefined || agent.run.state === "ended" || !newer(agent, at)) return undefined
    if (text !== "") agent.result ??= text
    if (agent.role === "teammate") {
      agent.run = {state: "idle", since: at}
      agent.open.clear()
    } else agent.run = {state: "ended", end: {status: "completed", at}}
    return agent
  }

  task({toolUse, status, tokens, steps, ms}: TaskEnd, at: number): Card | undefined {
    const card = [...this.cards].reverse().find(known => "toolUse" in known && known.toolUse === toolUse)
    if (card === undefined || (card.run.state !== "ended" && !newer(card, at))) return undefined
    card.run = {state: "ended", end: {status, at: card.run.state === "ended" ? card.run.end.at : at, tokens, steps, ms}}
    return card
  }

  endAll(now: number): Card[] {
    const ended = this.live()
    for (const card of ended) card.run = {state: "ended", end: {status: "stopped", at: now}}
    return ended
  }

  named(ref: string): NamedAgent | undefined {
    const name = ref.toLowerCase()
    return [...this.cards].reverse().find((card): card is NamedAgent => isNamed(card) && (card.name.toLowerCase() === name || card.id === ref))
  }

  private newest(id: string): Agent | undefined {
    return [...this.cards].reverse().find((card): card is Agent => card.kind === "agent" && card.id === id)
  }

  private agent(id: string): Agent | undefined {
    return [...this.cards].reverse().find((card): card is Agent => card.kind === "agent" && card.id === id && card.run.state === "working")
  }

  private turn(id: string): Turn | undefined {
    const agent = this.newest(id)
    if (agent === undefined || !isNamed(agent)) return undefined
    const turn = this.turns.get(id) ?? {held: [], endedAt: -Infinity, postAt: -Infinity}
    this.turns.set(id, turn)
    return turn
  }

  private add(card: Card): void {
    this.cards.push(card)
    const ended = this.cards.filter(known => known.run.state === "ended" && !isNamed(known))
    if (ended.length > maxEnded) this.cards = this.cards.filter(known => known !== ended[0])
  }
}

// spec: spec/architecture.md#agents-agents
function isNamed(card: Card): card is NamedAgent {
  return card.kind === "agent" && card.role !== "subagent"
}

// spec: spec/architecture.md#agents-agents
function continues(card: NamedAgent, at: number, ends: boolean): boolean {
  const {run} = card
  return run.state === "ended" ? !newer(card, at) || (ends && run.end.awaitsStop === true) : at - card.postedAt < liveLineMs
}

// spec: spec/architecture.md#agents-agents
function newer(card: Card, at: number): boolean {
  const {run} = card
  return at >= (run.state === "working" ? card.startedAt : run.state === "idle" ? run.since : run.end.at)
}

// spec: spec/architecture.md#agents-applyjournal
export function applyJournal(workflow: Workflow, lines: string[]): void {
  for (const line of lines) {
    if (!line.startsWith('{"type":"started"') && !line.startsWith('{"type":"result"') && !line.startsWith('{"type":"failed"')) continue
    const {type, key, agentId, phase} = (parsed(line) ?? {}) as {type?: unknown; key?: unknown; agentId?: unknown; phase?: unknown}
    if (typeof key !== "string" || typeof agentId !== "string" || (type !== "started" && type !== "result" && type !== "failed")) continue
    const known = workflow.journal.get(key)
    const named = known?.phase ?? (typeof phase === "string" ? phase : "")
    if (!workflow.phases.includes(named)) workflow.phases.push(named)
    workflow.journal.set(key, {state: type, agentId, phase: named})
  }
}

// spec: spec/architecture.md#agents-applyjournal
export function journalPath(workflow: Workflow): string {
  return join(workflow.folder, "journal.jsonl")
}

// spec: spec/architecture.md#agents-applyjournal
export function workflowAgentTranscript(workflow: Workflow, agentId: string): string {
  return join(workflow.folder, `agent-${agentId}.jsonl`)
}

// spec: spec/architecture.md#agents-agenttext
export function cardText(card: Card, now: number): string {
  return card.kind === "agent" ? agentText(card, now) : workflowText(card, now)
}

// spec: spec/architecture.md#agents-agenttext
type CardState = "working" | "stalled" | "idle" | "ended"

// spec: spec/architecture.md#agents-agenttext
export function cardState(card: Card, now: number): CardState {
  return card.kind === "agent" && card.run.state === "working" && stalledFor(card, now) !== undefined ? "stalled" : card.run.state
}

// spec: spec/architecture.md#agents-agenttext
function agentText(agent: Agent, now: number): string {
  const title = `🤖 ${[agent.role === "subagent" ? agent.type : `@${viewName(agent.name)}`, agent.description].filter(part => part !== "").join(" · ")}`
  const {run} = agent
  if (run.state === "ended") {
    const {end} = run
    const figures = [`${statusEmoji[end.status]} ${clock(end.ms ?? end.at - agent.startedAt)}`, stepsText(end.steps ?? agent.steps), tokensText(end.tokens ?? agent.tokens)]
    const result = shortened(firstLine(agent.result ?? ""))
    return [[title, ...figures].filter(part => part !== undefined).join(" · "), ...(result === "" ? [] : [result])].map(small).join("\n")
  }
  if (run.state === "idle") return `${small(title)}\n${small([`idle since ${utcTime(run.since)}`, stepsText(agent.steps), tokensText(agent.tokens)].filter(part => part !== undefined).join(" · "))}`
  const stalled = stalledFor(agent, now)
  const open = [...agent.open.values()].at(-1)
  const activity = stalled !== undefined ? [`⚠️ no step since ${utcTime(agent.lastEventAt)}`, last(agent)] : [minutesText(now - agent.startedAt), open !== undefined ? `now: ${open}` : last(agent)]
  const line = [stepsText(agent.steps), tokensText(agent.tokens), ...activity].filter(part => part !== undefined).join(" · ")
  return `${small(title)}\n${small(line)}`
}

// spec: spec/architecture.md#agents-agenttext
function workflowText(workflow: Workflow, now: number): string {
  const entries = [...workflow.journal.values()]
  const ended = workflow.run.state === "ended"
  const phases = workflow.phases.map((phase, i) => {
    const started = entries.filter(entry => entry.phase === phase)
    const done = started.filter(({state}) => state !== "started").length
    const complete = !ended && done === started.length && i < workflow.phases.length - 1
    return `${phase === "" ? "" : `${phase} `}${done}/${started.length}${complete ? " ✅" : ""}`
  })
  const tokens = tokensText(workflow.tokens.size === 0 ? undefined : [...workflow.tokens.values()].reduce((sum, count) => sum + count, 0))
  const {run} = workflow
  if (run.state === "ended") return small([`⚙️ ${workflow.name}`, `${statusEmoji[run.end.status]} ${clock(run.end.at - workflow.startedAt)}`, ...phases, tokens].filter(part => part !== undefined).join(" · "))
  const working = entries.filter(({state}) => state === "started").length
  return small([`⚙️ ${workflow.name}`, ...phases, working === 0 ? undefined : `${working} working`, tokens, minutesText(now - workflow.startedAt)].filter(part => part !== undefined).join(" · "))
}

// spec: spec/architecture.md#agents-agentsline
export function agentsLine(cards: Card[], now: number): string | undefined {
  const working = cards.filter(({run}) => run.state === "working")
  if (working.length === 0) return undefined
  const agents = working.filter((card): card is Agent => card.kind === "agent")
  const workflows = working.filter((card): card is Workflow => card.kind === "workflow")
  const names = agents.flatMap(agent => (agent.role === "subagent" ? [] : [viewName(agent.name)]))
  const counted = agents.length - names.length + workflows.reduce((sum, {journal}) => sum + [...journal.values()].filter(({state}) => state === "started").length, 0)
  const stalled = agents.filter(agent => stalledFor(agent, now) !== undefined)
  const workingParts = [...names, ...(counted === 0 ? [] : [`${counted} agent${counted === 1 ? "" : "s"} working`])]
  const stalledText = stalled.length === 0 ? undefined : `${stalled.length} stalled`
  const phases = workflows.map(workflow => {
    const phase = workflow.phases.at(-1)
    const started = [...workflow.journal.values()].filter(entry => entry.phase === phase)
    const done = started.filter(({state}) => state !== "started").length
    return `⚙️ ${workflow.name}${phase === undefined ? "" : ` ${phase === "" ? "" : `${phase} `}${done}/${started.length}`}`
  })
  const line = [workingParts.length === 0 ? undefined : `🤖 ${workingParts.join(" · ")}`, stalledText === undefined ? undefined : `${stalledText} since ${utcTime(Math.min(...stalled.map(({lastEventAt}) => lastEventAt)))}`, ...phases].filter(part => part !== undefined).join(" · ")
  return line === "" ? undefined : line
}

// spec: spec/architecture.md#agents-agents
function stalledFor(agent: Agent, now: number): number | undefined {
  const quiet = now - agent.lastEventAt
  return quiet > (agent.open.size === 0 ? stallMs : stallCallMs) ? quiet : undefined
}

function last(agent: Agent): string | undefined {
  return agent.last === undefined ? undefined : `last: ${agent.last}`
}

function stepsText(steps: number): string {
  return `${steps} step${steps === 1 ? "" : "s"}`
}

// spec: spec/architecture.md#agents-agenttext
export function tokensText(tokens: number | undefined): string | undefined {
  if (tokens === undefined) return undefined
  const [scale, unit] = tokens >= 1e6 ? [1e6, "M"] : tokens >= 1e3 ? [1e3, "k"] : [1, ""]
  const value = tokens / scale
  return `${scale === 1 ? tokens : value >= 100 ? Math.floor(value) : (Math.floor(value * 10) / 10).toFixed(1)}${unit} tokens`
}

// spec: spec/architecture.md#agents-agenttext
export function clock(ms: number): string {
  const seconds = Math.max(0, Math.floor(ms / 1_000))
  const [hours, minutes, rest] = [Math.floor(seconds / 3_600), Math.floor((seconds % 3_600) / 60), seconds % 60]
  const pad = (value: number): string => String(value).padStart(2, "0")
  return hours > 0 ? `${hours}:${pad(minutes)}:${pad(rest)}` : `${minutes}:${pad(rest)}`
}

// spec: spec/architecture.md#agents-agenttext
function minutesText(ms: number): string {
  const minutes = Math.max(0, Math.floor(ms / 60_000))
  return minutes < 60 ? `${minutes} min` : `${Math.floor(minutes / 60)} h ${minutes % 60} min`
}

// spec: spec/architecture.md#agents-agenttext
function utcTime(time: number): string {
  return utcMinutes(time).slice(11)
}

function blank(text: string): boolean {
  return text.trim() === ""
}

function parsed(line: string): unknown {
  try {
    return JSON.parse(line)
  } catch {
    return undefined
  }
}
