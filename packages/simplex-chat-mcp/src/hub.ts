import {constants, existsSync, mkdirSync, rmSync} from "fs"
import {open} from "fs/promises"
import {dirname, join} from "path"
import {CEvt, ChatEvent, T} from "@simplex-chat/types"
import {api} from "simplex-chat"
import {Action, Actions, HostTexts, Mode, NewAction, PlanAction, QuestionAction, ToolError, isDecided, maxPending} from "./actions"
import {Agent, Agents, Card, Workflow, agentsLine, applyJournal, cardState, cardText, journalPath, workflowAgentTranscript} from "./agents"
import {AccountReader, QuotaLimit, SignIn, SignInEnd, SignInLink, TranscriptReader, TranscriptState, lastApiError, lastUsage, signInCode, tailLines} from "./claude-code"
import {Config} from "./config"
import {Control, GoalCommand, canSend, codeSpan, controlDataOf, createGroup, isControlEvent, isGroupMessage, maxGoal, parseCommand, parseGoal, rightsText, safeName, sessionApproverRoles, sessionCommands} from "./control"
import {openCore} from "./core"
import {SessionFile, hubFolder, readSessionFile, sessionFolder, writeSessionFile} from "./files"
import {chatErrorOf, errorText, log, logError, oneLine} from "./log"
import {BoardSession, MainGroup, SessionGroups, createMainGroup, findMainGroup} from "./main-group"
import {Changes, ChatItemText, ChatItemsWatch, ReplyTo, ToolCall, duration, firstLine, followedByOthers, getChat, isLive, itemTextOf, liveLineMs, nextChange, quoteLine, shortened, small, storedName, teammateStopLine, toReplyTo, usageLimit, utcMinutes, validName, viewName, withItemText} from "./messages"
import {AgentEvent, AgentMessage, AskRequest, AttachLine, Decision, Failure, Limits, MonitorEvent, OwnerState, PermissionRequest, Prompt, ResetReply, Step, TaskEnd, TeammateFailure, TextBatch, TurnRequest, Waiting, WorkflowRun} from "./protocol"
import {waitForCancelledCards} from "./serve"
import {Machine, machineParts, machineState, weekParts} from "./status-line"
import {AgentTools, GoalReport, ToolName, featureOff, fitsMessage, maxMessageLength, ownerOf, refusedFeature, sessionKey} from "./tools"
import {User, userContact} from "./user"

// spec: spec/architecture.md#hub-constants
const profileName = "Claude"
// spec: spec/architecture.md#hub-constants
const firstAction = 1
// spec: spec/architecture.md#hub-constants
const cardsWait = 10
// spec: spec/architecture.md#hub-constants
const promptEcho = 60_000
// spec: spec/architecture.md#hub-constants
const maxPushed = 20
// spec: spec/architecture.md#hub-constants
const maxPrompted = 100
// spec: spec/architecture.md#hub-constants
const fileWait = 10 * 60_000
// spec: spec/architecture.md#hub-constants
const pendingDays = 1
// spec: spec/architecture.md#hub-constants
const attachWait = 30_000
// spec: spec/architecture.md#hub-constants
const channelPrompt = /<channel source="plugin:simplex:simplex"[^\n]* item="(\d+)"[^\n]*>\n([\s\S]*?)\n<\/channel>/g
// spec: spec/api.md#session-groups
const commandsApproversOnly = "Only admins and owners of this group can send / commands."
// spec: spec/architecture.md#hub-constants
const reactionEmoji = ["👍", "👎", "😀", "😂", "😢", "❤", "🚀", "✅"]
// spec: spec/architecture.md#hub-constants
const unsupportedReaction = "This reaction is not supported."
const noteRefused = "Claude's note was not posted"
const maxFinished = 100
// spec: spec/api.md#session-groups
const stepCheckMs = 60_000
// spec: spec/api.md#session-groups
const stepPostMs = 10_000
// spec: spec/architecture.md#hub-constants
const textUpdateMs = 3_000
// spec: spec/architecture.md#hub-constants
const textEndMs = 10_000
// spec: spec/architecture.md#hub-constants
const maxRecentTexts = 20
// spec: spec/architecture.md#hub-constants
const stoppedLine = "⏹️ Stopped"
// spec: spec/architecture.md#hub-constants
const relayWait = 3_000
// spec: spec/architecture.md#hub-constants
const relayAge = 5_000
// spec: spec/api.md#waiting-lines
const cardQuietMs = 30_000
// spec: spec/api.md#waiting-lines
const waitingKinds = ["permission_prompt", "worker_permission_prompt", "elicitation_dialog", "elicitation_url_dialog", "agent_needs_input"]
// spec: spec/api.md#waiting-lines
const limitResetLine = "🔄 The usage limit has reset. Send a message here to continue."
// spec: spec/api.md#waiting-lines
const noContinueLine = "⛔ Claude Code will not continue by itself after the usage limit. Send a message here when the limit has reset."
// spec: spec/api.md#list-of-sessions
const listCheckMs = 2_000
// spec: spec/api.md#list-of-sessions
const recordReadMs = 1_000
// spec: spec/api.md#list-of-sessions
const claudeStates = new Map<string, [string, string]>([
  ["waiting", ["⛔️", "waiting for you in Claude Code"]],
  ["busy", ["🟢", "working"]],
  ["agents", ["🤖", "agents working"]],
  ["idle", ["🔴", "idle"]],
  ["shell", ["⚙️", "working in the background"]],
])
// spec: spec/api.md#session-board
const workingStates = [claudeStates.get("busy"), claudeStates.get("agents")]
// spec: spec/api.md#session-board
const attentionEmoji = ["⛔️", "🟠", "⏱️", "🔴", "⚪"]
// spec: spec/api.md#list-of-sessions
const limitNames = new Map<string, string>([
  ["five_hour", "session limit"],
  ["seven_day", "weekly limit"],
  ["seven_day_opus", "Opus limit"],
  ["seven_day_sonnet", "Sonnet limit"],
  ["seven_day_overage_included", "Fable limit"],
  ["overage", "usage credit limit"],
])
// spec: spec/api.md#list-of-sessions
const accountLimits = ["five_hour", "seven_day", "overage"]
// spec: spec/api.md#list-of-sessions
const unknownState: [string, string] = ["▶️", "running"]
// spec: spec/api.md#session-board
const stoppedState: [string, string] = ["⚪", "stopped"]
// spec: spec/api.md#session-group-profile
const profileEveryMs = 60_000
// spec: spec/api.md#named-agents
const claudeRecipients = ["team-lead", "main"]
// spec: spec/architecture.md#hub-hub-stop
const lastEditsWaitMs = 10_000
// spec: spec/api.md#goals
const goalReminderLine = "↻ goal reminder"
// spec: spec/api.md#goals
const goalReminder = "Continue working on the goal in the quoted message. If it is done, if you cannot continue until a member answers, or if it cannot be done, call the `goal` tool."
// spec: spec/api.md#goals
const goalCheckIn = "A background command is still running. Check its output now. If it is stuck, fix it or stop it. Then continue working on the goal in the quoted message, or call the `goal` tool."
// spec: spec/api.md#goals
const maxAnswersWithoutTools = 3
// spec: spec/api.md#goals
const goalPausedLine = `⏸️ Goal paused: ${maxAnswersWithoutTools} turns without a tool use. Send a message here to continue.`
// spec: spec/api.md#goals
const goalResumedLine = "▶️ Goal resumed"
// spec: spec/api.md#goals
const goalSetLine = "✅ Goal set"
// spec: spec/api.md#goals
const goalClearedLine = "✅ Goal cleared"
// spec: spec/api.md#goals
const noGoalLine = "No goal set"
// spec: spec/api.md#goals
const ownGoalRefusal = "Claude Code's own goal is set; clear it in its terminal with /goal clear."
// spec: spec/api.md#goals
const confirmEmoji = "✅"
// spec: spec/api.md#goals
const checkInWaits = [30 * 60_000, 60 * 60_000, 2 * 60 * 60_000]
// spec: spec/api.md#sign-in
const signInCodeMs = 10 * 60_000
// spec: spec/api.md#sign-in
const signInCheckMs = 60_000
// spec: spec/api.md#sign-in
const defaultConfigDir = "~/.claude"
// spec: spec/api.md#waiting-lines
const usagePages = {personal: "https://claude.ai/settings/usage", organization: "https://claude.ai/admin-settings/usage"}
// spec: spec/api.md#sign-in
const signInTexts = {
  link: (url: string, configDir: string, others: number[]) =>
    `🔑 [Sign in](${url}), then paste the code here.\nAll sessions of ${codeSpan(configDir)} switch${others.length === 0 ? "" : `, ${numbersText(others)} too`}.`,
  signedIn: (email: string | undefined) => (email === undefined ? "✅ Signed in." : `✅ Signed in as *${email}*.`),
  failed: (error: string) => `❌ ${error}`,
  exited: (exit: string) => `❌ claude auth login ended with ${exit}.`,
  missing: "❌ claude is not on the service's PATH.",
  missingProject: (project: string) => `❌ The project folder ${codeSpan(project)} is missing.`,
  timedOut: "⏹️ Sign-in timed out.",
  replaced: "⏹️ Replaced by a newer /login.",
  stopped: "⏹️ Service stopped.",
  ownersOnly: "Only owners can use /login.",
  finishing: "Another sign-in is finishing.",
}
// spec: spec/api.md#waiting-lines
const limitTexts = {
  lifted: (usage: string) => `Send a message after the reset, or after [more usage](${usage}) or /login.`,
  menu: "Press Esc in its terminal to close the usage menu first.",
  autoContinue: (usage: string) => `Continues at the reset; sooner after [more usage](${usage}) or /login and a message.`,
  signIn: "Send /login, then a message here.",
}

// spec: spec/architecture.md#hub-hubtexts
export const hubTexts: HostTexts = {lost: "The group of this session is lost. Start a new Claude Code session.", stopping: "The SimpleX service is stopping.", pending: `${maxPending} actions are pending; wait for the approvers' decisions.`}

export interface StoredSession {
  id: string
  session: SessionFile
}

// spec: spec/architecture.md#hub-sessiongroupdata
interface SessionGroupData {
  session: number
  pending?: {connId: number; at: number}[]
  mode?: Mode
  goal?: Goal
}

// spec: spec/architecture.md#hub-goal
type Goal = {text: string; item: number; from: string; at: number; turns: number} & (
  | {state: "active"; resend: boolean; answersWithoutTools: number; report?: GoalReport; reminder?: Reminder}
  | {state: "blocked" | "paused"; resend: boolean; report?: GoalReport}
  | {state: "completed" | "failed"; endedAt: number}
)

// spec: spec/architecture.md#hub-goal
type Reminder =
  | {state: "due"; checkIns: number; answeredAt: number}
  | {state: "held"; checkIns: number; answeredAt: number; until: number}
  | {state: "sending"; checkIns: number}
  | {state: "sent"; checkIns: number; item: number; started: boolean}

// spec: spec/architecture.md#hub-session-readclaudecode
interface ClaudeState extends TranscriptState {
  account?: string
}

// spec: spec/architecture.md#hub-session-readrecord
interface RecordStatus {
  status: string
  since?: number
}

// spec: spec/architecture.md#hub-session-readrecord
type SessionLimit = QuotaLimit & ({of: "claude"} | {of: "agents"; count: number})

// spec: spec/architecture.md#hub-signinrun
interface SignInRun {
  session: Session
  starter: number
  command: number
  process: SignIn
  shown: Promise<void>
  timer?: NodeJS.Timeout
  stage: {kind: "starting"} | {kind: "waiting"; link: number; state: string} | {kind: "checking"; link: number}
}

interface Part {
  text: string
  priority?: number
}

interface LiveStep {
  at: number
  text: string
  item?: Promise<number | undefined>
  sentAt: number
  timer: NodeJS.Timeout
}

interface LiveText {
  id: string
  at: number
  batches: string[]
  next: number
  last?: number
  done: string
  part: string
  item?: Promise<number | undefined>
  sent: string
  sentAt: number
  liveAt?: number
  timer?: NodeJS.Timeout
  refused?: true
  complete?: true
}

interface Opening {
  at: number
  until?: number
  item: Promise<number | undefined>
  sentAt: number
}

interface LineKind {
  refused: string
  log: string
}

type PromptKind = "message" | "edit" | "reaction"

const stepLines: LineKind = {refused: noteRefused, log: "steps"}
const textLines: LineKind = {refused: "Claude's text was not posted", log: "texts"}
const answerLines: LineKind = {refused: "Claude's answer was not posted", log: "answers"}

// spec: spec/architecture.md#hub-session
export class Session {
  open = false
  record?: string
  globalConfig?: string
  configDir?: string
  transcript?: string
  readonly actions: Actions
  readonly tools: AgentTools
  readonly control: Control
  readonly number: number
  private name: string
  project: string
  private readonly pushed: {text: string; item: T.ChatItem; at: number; quoted?: boolean}[] = []
  private readonly prompted = new Map<number, string>()
  private readonly newest = new Map<number, number>()
  private readonly deleted = new Set<number>()
  private readonly liveItems = new Map<number, T.AChatItem>()
  private readonly receiving = new Map<number, {resolve: () => void; reject: (error: Error) => void}>()
  private description: {model?: string; effort?: string}
  private readonly describedAt = {model: -Infinity, effort: -Infinity}
  private limits: Limits & {at: number} = {at: -Infinity}
  private statusLineReports = false
  private turns: {at: number; item: T.ChatItem | null; added?: true}[] = []
  private answeredAt = -Infinity
  private answerRequestAt = -Infinity
  private steppedAt = -Infinity
  private requested?: Mode
  private hostDeclined: boolean
  private writer?: (line: AttachLine) => void
  private sentTools = "[]"
  private readonly attaching = new Changes()
  private delivery: Promise<unknown> = Promise.resolve()
  private readonly refusedReactions = new Set<string>()
  private readonly steps = new Map<string, LiveStep>()
  private readonly finished = new Set<string>()
  private finalizing: Promise<void> = Promise.resolve()
  private expiry?: NodeJS.Timeout
  private openings: Opening[] = []
  private readonly texts = new Map<string, LiveText>()
  private readonly endedTexts = new Set<string>()
  private readonly recentTexts: LiveText[] = []
  private liveOrder: Promise<void> = Promise.resolve()
  private claudeStatus?: RecordStatus
  private recordRead?: Promise<void>
  private readonly relays = new Changes()
  private readonly linked = new WeakSet<Action>()
  private cardAt = -Infinity
  private failedText?: string
  private failureItem: Promise<number | undefined> = Promise.resolve(undefined)
  private claude: ClaudeState
  private readonly accountReader: AccountReader
  private readonly transcriptReader: TranscriptReader
  private readonly agents = new Agents()
  private readonly monitors = new Map<string, number>()
  private listed: {at: number; running: string[]} = {at: -Infinity, running: []}
  private profileShown?: string
  private profileAt = -Infinity
  private profileTimer?: NodeJS.Timeout
  private claudeLimit?: QuotaLimit

  constructor(
    private readonly hub: Hub,
    readonly id: string,
    stored: SessionFile,
    group: T.GroupInfo,
    private data: SessionGroupData,
  ) {
    const {chat, profile: user, root} = hub
    const {number, name, project, model, effort, hostDeclined = false, account, transcript, goal, recap, title} = stored
    this.number = number
    this.name = name
    this.project = project
    this.description = {model, effort}
    this.transcript = transcript
    this.claude = {account, goal, recap, title}
    this.accountReader = new AccountReader(account)
    this.transcriptReader = new TranscriptReader(transcript, {goal, recap, title})
    this.hostDeclined = hostDeclined
    this.actions = new Actions(data.mode ?? "requests", hub.expireHours, controlDataOf(group.customData)?.nextAction ?? firstAction, {
      refusal: action => this.control.refusal(action),
      saveCounter: next => this.control.saveCounter(next),
      postCard: action => this.control.postCard(action),
      outcome: action => this.control.outcome(action),
      perform: (action, signal) => this.tools.perform(action, signal),
    }, hubTexts)
    const agent = {
      chat,
      user,
      actions: this.actions,
      watch: new ChatItemsWatch(),
      controlChat: () => undefined,
      standingApprover: (chatInfo: T.ChatInfo, standing: "messages" | "files") => this.control.standingApprover(chatInfo, standing),
      refusedFile: (path: string, chatInfo: T.ChatInfo, ref: string) => this.control.refusedFile(path, chatInfo, ref),
      data: sessionFolder(root, id),
      dataRoot: root,
      owner: id,
      replyChat: `#${group.groupId}`,
      setMode: (next: Mode) => this.setMode(next),
      pending: (connId: number) => this.savePending(connId),
      report: (report: GoalReport) => this.report(report),
    }
    this.tools = new AgentTools(agent, () => this.actions.mode, number)
    const session = {
      approves: (member: T.GroupMember) => this.approves(member),
      ownerOf: (n: number) => hub.sessionId(n),
      isUser: (member: T.GroupMember) => this.isUser(member),
      toolsChanged: () => this.sendTools(),
    }
    this.control = new Control(chat, group, {displayName: group.groupProfile.displayName, session, registerHint: "", qrCode: "small"}, this.actions, this.tools)
  }

  get displayName(): string {
    return groupName(this.number, this.name)
  }

  // spec: spec/architecture.md#hub-session-online
  get onLine(): ((line: AttachLine) => void) | undefined {
    return this.writer
  }

  set onLine(writer: ((line: AttachLine) => void) | undefined) {
    this.writer = writer
    this.sentTools = "[]"
    this.sendTools()
    this.dropReminder()
    this.attaching.notify()
  }

  // spec: spec/architecture.md#hub-session-busy
  busy(): boolean {
    return this.actions.all().some(({tool}) => tool !== "mode")
  }

  // spec: spec/architecture.md#hub-session-readrecord
  async readRecord(): Promise<void> {
    if (!this.attached) {
      this.claudeStatus = undefined
      return
    }
    this.recordRead ??= Promise.all([this.readStatus(), this.readClaudeCode(), this.readAgents(), this.readLimit()])
      .then(() => this.followReminder())
      .finally(() => (this.recordRead = undefined))
    await withinTime(this.recordRead, recordReadMs)
  }

  // spec: spec/architecture.md#hub-session-readrecord
  private async readStatus(): Promise<void> {
    if (this.record === undefined) {
      this.claudeStatus = undefined
      return
    }
    await recordStatus(this.record).then(
      status => {
        this.claudeStatus = keepSinceAcrossDialog(this.claudeStatus, status)
      },
      error => {
        if ((error as NodeJS.ErrnoException).code === "ENOENT") this.claudeStatus = undefined
      },
    )
  }

  // spec: spec/architecture.md#hub-session-readrecord
  private async readLimit(): Promise<void> {
    this.claudeLimit = this.transcript === undefined ? undefined : lastApiError(await tailLines(this.transcript))?.limit
  }

  // spec: spec/architecture.md#hub-session-readrecord
  private get reachedLimit(): SessionLimit | undefined {
    const agents = this.agents.live().flatMap(card =>
      card.kind === "agent" ? [card.limit] : [...card.journal.values()].filter(({state}) => state === "started").map(({agentId}) => card.limits.get(agentId)),
    )
    return sessionLimit(this.claudeLimit, agents, Date.now(), this.answerRequestAt)
  }

  // spec: spec/architecture.md#hub-session-readrecord
  private get status(): string | undefined {
    return this.claudeStatus?.status === "idle" && this.monitors.size > 0 ? "shell" : this.claudeStatus?.status
  }

  // spec: spec/architecture.md#hub-session-onmonitor
  private onMonitor(monitor: MonitorEvent, at: number): void {
    if ("start" in monitor) this.monitors.set(monitor.start, at)
    else if (at > this.listed.at) this.listed = {at, running: monitor.running}
    const {at: listedAt, running} = this.listed
    for (const [id, startedAt] of this.monitors) if (startedAt <= listedAt && !running.includes(id)) this.monitors.delete(id)
  }

  // spec: spec/architecture.md#hub-session-onmonitor
  dropMonitors(): void {
    this.monitors.clear()
    this.listed = {at: -Infinity, running: []}
  }

  // spec: spec/architecture.md#hub-session-readclaudecode
  private async readClaudeCode(): Promise<void> {
    const account = this.globalConfig === undefined ? this.claude.account : await this.accountReader.read(this.globalConfig)
    const {goal, recap, title} = this.transcript === undefined ? this.claude : await this.transcriptReader.read(this.transcript)
    const {claude} = this
    if (account === claude.account && goal === claude.goal && recap === claude.recap && title === claude.title) return
    const read = {account, goal, recap, title}
    this.claude = read
    this.store({...read, transcript: this.transcript})
    await this.describe().catch(error => logError(`description of session ${this.number}`, error))
  }

  // spec: spec/architecture.md#hub-session-readrecord
  stateLine(): string | undefined {
    const state = this.state()
    return state === undefined ? undefined : `${state[0]} ${this.displayName}: ${state[1]}`
  }

  // spec: spec/api.md#session-board
  boardSession(sessions: Session[]): BoardSession {
    const state = this.state()
    const [emoji, text] = state ?? stoppedState
    const {account, title, recap} = this.claude
    const titled = title === undefined || title === this.name ? undefined : title.includes("*") ? title : `**${title}**`
    const {week} = sessions.reduce((newest, session) => (account !== undefined && session.claude.account === account && session.limits.at > newest.at ? session.limits : newest), this.limits)
    const smallLines = [agentsLine(this.agents.all(), Date.now()), this.details(this.goalParts().board, weekParts(week, Date.now() / 1_000)) || undefined]
    const lines = [`${emoji} ${this.displayName}: ${text}`, titled, recap, ...smallLines.filter(line => line !== undefined).map(small)]
    return {session: this.number, running: state !== undefined, emoji, working: workingStates.includes(state), attention: attentionEmoji.includes(emoji), text: lines.filter(line => line !== undefined).join("\n")}
  }

  // spec: spec/architecture.md#hub-session-readrecord
  private state(): [string, string] | undefined {
    const recorded = this.status
    const status = recorded === "idle" && this.reminding() ? "busy" : recorded === "busy" && this.answered() ? "agents" : recorded
    const state = claudeStates.get(status ?? "")
    const cards = this.actions.pending().filter(({interrupted}) => !interrupted).length
    const approvals = `${cards} approval${cards === 1 ? "" : "s"}`
    const waiting = this.waitingGoal()
    if (waiting !== undefined) return ["🟠", `goal ${waiting.state}${cards > 0 ? `, ${approvals}` : ""}`]
    if (cards > 0) return ["🟠", `waiting for you, ${approvals}`]
    if (!this.attached) return undefined
    const limit = this.reachedLimit
    const limited = limit !== undefined && (limit.of === "claude" || status !== "waiting")
    if (limited) return ["⏱️", limitText(limit, this.accountReader.organizationType)]
    return state ?? unknownState
  }

  // spec: spec/api.md#session-board
  private waitingGoal(): (Goal & {state: "blocked" | "paused"}) | undefined {
    const {goal} = this.data
    return resumable(goal) && this.attached ? goal : undefined
  }

  // spec: spec/api.md#session-board
  private reminding(): boolean {
    const {goal} = this.data
    const reminder = goal?.state === "active" && this.claude.goal !== "set" ? goal.reminder : undefined
    return reminder?.state === "due" || reminder?.state === "sending" || (reminder?.state === "sent" && !reminder.started)
  }

  // spec: spec/api.md#session-board
  private answered(): boolean {
    return this.answeredAt > Math.max(this.claudeStatus?.since ?? Infinity, this.steppedAt, ...this.turns.map(({at}) => at))
  }

  // spec: spec/api.md#session-group-profile
  private goalParts(): {board?: string; profile?: string} {
    const {goal} = this.data
    if (goal === undefined || this.claude.goal === "set") {
      const own = this.claude.goal === undefined ? undefined : `goal ${this.claude.goal}`
      return {board: own, profile: own}
    }
    switch (goal.state) {
      case "active":
        return {board: "goal active", profile: "goal set"}
      case "blocked":
      case "paused":
        return {board: this.waitingGoal() === undefined ? `goal ${goal.state}` : undefined, profile: "goal set"}
      case "completed":
      case "failed":
        return {board: `goal ${goal.state}`, profile: `goal ${goal.state}`}
    }
  }

  // spec: spec/api.md#session-group-profile
  private details(goal: string | undefined, week: string[]): string {
    const {model, effort} = this.description
    const {account} = this.claude
    return [account, ...week, model, effort === undefined ? undefined : `effort ${effort}`, goal].filter(part => part !== undefined).join(" · ")
  }

  // spec: spec/api.md#session-group-profile
  private describe(): Promise<void> {
    const shortDescr = this.details(this.goalParts().profile, [])
    const {recap} = this.claude
    const shown = JSON.stringify([shortDescr, recap])
    if (shown === this.profileShown) return Promise.resolve()
    const wait = this.profileAt + this.hub.profileMs - Date.now()
    if (wait > 0 && !this.hub.stopped) {
      this.profileTimer ??= setTimeout(() => {
        this.profileTimer = undefined
        this.describe().catch(error => logError(`description of session ${this.number}`, error))
      }, wait).unref()
      return Promise.resolve()
    }
    this.profileShown = shown
    const at = Date.now()
    return this.control.describe(shortDescr || undefined, recap).then(
      changed => {
        if (changed) this.profileAt = at
      },
      error => {
        this.profileShown = undefined
        throw error
      },
    )
  }

  // spec: spec/architecture.md#hub-session-readagents
  endDescribing(): Promise<void> {
    if (this.profileTimer === undefined) return Promise.resolve()
    clearTimeout(this.profileTimer)
    this.profileTimer = undefined
    return this.describe()
  }

  // spec: spec/architecture.md#hub-session-readagents
  private onAgents(event: AgentEvent | undefined, task: TaskEnd | undefined, workflow: WorkflowRun | undefined, at: number): boolean {
    const now = Date.now()
    if (workflow !== undefined) this.postCard(this.agents.workflow(workflow, now))
    if (event !== undefined) this.onAgent(event, at, now)
    const ended = task === undefined ? undefined : this.agents.task(task, at)
    if (ended?.kind === "workflow") void this.readWorkflow(ended).then(() => this.showCard(ended, Date.now()))
    else if (ended !== undefined) {
      if (task?.status !== "completed") this.agents.closeTurn(ended.id, at)
      this.showCard(ended, now)
    }
    this.postReleased()
    return ended !== undefined
  }

  // spec: spec/architecture.md#hub-session-readagents
  private onAgent(event: AgentEvent, at: number, now: number): void {
    const {id, agent} = event
    const ends = "stop" in event || "shutdown" in event
    const card = agent.role !== "subagent" || "start" in event || !this.agents.has(id) ? this.agents.start(id, agent, at, ends) : undefined
    if (card !== undefined && card.item === undefined) this.postCard(card)
    const shown = this.changeAgent(event, at) ?? card
    if (shown !== undefined) this.showCard(shown, now)
  }

  // spec: spec/architecture.md#hub-session-readagents
  private changeAgent(event: AgentEvent, at: number): Agent | undefined {
    const {id, agent} = event
    if ("start" in event) return undefined
    if ("step" in event) {
      this.agents.step(id, event.step, at)
      return undefined
    }
    if ("report" in event) {
      this.postMarked(id, event.report)
      this.agents.report(id, event.report)
      return undefined
    }
    if ("message" in event) {
      const {to, toAgent} = event.message
      if (agent.role !== "subagent" && toAgent !== undefined) this.postBetween(agent.name, toAgent, event.message)
      else if (claudeRecipients.includes(to)) this.agents.hold(id, event.message.text, at)
      else this.postMarked(id, event.message.text)
      return undefined
    }
    if ("shutdown" in event) return this.agents.shutdown(id, at)
    if (event.error !== undefined && agent.role === "teammate") {
      this.agents.endTurn(id, "", at)
      this.postReleased()
      return this.stopAtError(id, agent.name, shortened(firstLine(event.stop)), event.error, at)
    }
    const final = this.agents.endTurn(id, event.stop, at)
    if (final && !this.agents.repeats(id, event.stop)) this.postMarked(id, event.stop)
    return this.agents.stop(id, event.stop, at)
  }

  // spec: spec/architecture.md#hub-session-readagents
  private postReleased(): Promise<void>[] {
    return this.agents.release().map(({id, text}) => this.postMarked(id, text))
  }

  // spec: spec/architecture.md#hub-session-readagents
  private stopAtError(id: string, name: string, reason: string, error: string, at: number): Agent | undefined {
    if (error !== usageLimit) return this.agents.fail(id, reason, at)
    const stopped = this.agents.stop(id, "", at)
    if (stopped === undefined || stopped.alerted === true) return stopped
    stopped.alerted = true
    this.post([{text: small(teammateStopLine(name, reason)), priority: 1}]).catch(error => this.postRefusal(error, noteRefused, featureOff)).catch(error => logError(`agents of session ${this.number}`, error))
    return stopped
  }

  // spec: spec/architecture.md#hub-session-readagents
  private async failTeammate({name, reason}: TeammateFailure, at: number): Promise<Agent | undefined> {
    const teammate = this.agents.named(name)
    if (teammate?.role !== "teammate") return undefined
    this.agents.closeTurn(teammate.id, at)
    this.postReleased()
    if (teammate.run.state === "ended" && teammate.run.end.status === "failed") return teammate
    const error = lastApiError(await tailLines(teammate.transcript))?.error
    if (error === usageLimit) {
      if (teammate.alerted === true) return teammate
      teammate.alerted = true
      return undefined
    }
    const failed = this.agents.fail(teammate.id, reason, at)
    if (failed !== undefined) this.showCard(failed, Date.now())
    return error === undefined ? undefined : failed
  }

  // spec: spec/architecture.md#hub-session-readagents
  private async postMarked(id: string, text: string): Promise<void> {
    const said = this.agents.newText(id, text)
    if (said === undefined) return
    const mark = `*@${viewName(said.name)}:* `
    await this.post(textParts(text, undefined, mark).map(part => ({text: `${mark}${part}`, priority: -1}))).catch(error => this.postRefusal(error, textLines.refused, featureOff)).catch(error => logError(`agents of session ${this.number}`, error))
  }

  // spec: spec/architecture.md#hub-session-readagents
  private postBetween(from: string, to: string, {text, summary}: AgentMessage): void {
    const line = small(`@${viewName(from)} → @${viewName(to)}: ${shortened(firstLine(summary || text))}`)
    this.post([{text: line, priority: -1}]).catch(error => this.postRefusal(error, noteRefused, featureOff)).catch(error => logError(`agents of session ${this.number}`, error))
  }

  // spec: spec/architecture.md#hub-session-readagents
  private async readAgents(): Promise<void> {
    await Promise.all(this.agents.live().map(card => (card.kind === "agent" ? this.readAgent(card) : this.readWorkflow(card))))
    const now = Date.now()
    for (const card of this.agents.live()) if (now - card.postedAt >= liveLineMs) card.run = {state: "ended", end: {status: "stopped", at: now}}
    for (const card of this.agents.all()) this.showCard(card, now)
  }

  // spec: spec/architecture.md#hub-session-readagents
  private async readAgent(agent: Agent): Promise<void> {
    const lines = await tailLines(agent.transcript)
    const tokens = lastUsage(lines)
    if (tokens !== undefined) agent.tokens = tokens
    agent.limit = lastApiError(lines)?.limit
  }

  // spec: spec/architecture.md#hub-session-readagents
  private async readWorkflow(workflow: Workflow): Promise<void> {
    applyJournal(workflow, await workflow.lines.read(journalPath(workflow)))
    const reads = [...workflow.journal.values()].filter(({state, agentId}) => state === "started" || !workflow.counted.has(agentId))
    await Promise.all(reads.map(async ({state, agentId}) => {
      const lines = await tailLines(workflowAgentTranscript(workflow, agentId))
      const tokens = lastUsage(lines)
      if (tokens !== undefined) workflow.tokens.set(agentId, tokens)
      const limit = lastApiError(lines)?.limit
      if (limit === undefined) workflow.limits.delete(agentId)
      else workflow.limits.set(agentId, limit)
      if (state !== "started") workflow.counted.add(agentId)
    }))
  }

  // spec: spec/architecture.md#hub-session-readagents
  private postCard(card: Card): void {
    const text = cardText(card, card.postedAt)
    card.sent = text
    card.item = this.post([{text, priority: -1}], undefined, true).then(
      ([sent]) => sent?.chatItem.meta.itemId,
      error => {
        logError(`agents of session ${this.number}`, error)
        return undefined
      },
    )
  }

  // spec: spec/architecture.md#hub-session-readagents
  private showCard(card: Card, now: number): void {
    const text = cardText(card, now)
    const state = cardState(card, now)
    const live = state !== "ended"
    if (card.item === undefined || text === card.sent || (live && state === card.sentState)) return
    card.sent = text
    card.sentState = state
    card.edits = card.edits
      .then(async () => {
        const itemId = await card.item
        if (itemId === undefined) return
        const items = await Promise.all(this.agents.all().map(({item}) => item))
        const asNew = state !== "idle" && (await followedByOthers(this.hub.chat, `#${this.control.groupId}`, itemId, items.flatMap(id => id ?? [])))
        await this.updateItem(itemId, text, live, -1, asNew)
      })
      .catch(error => logError(`agents of session ${this.number}`, error))
  }

  // spec: spec/architecture.md#hub-session-readagents
  private moveCards(): void {
    const now = Date.now()
    for (const card of this.agents.live()) {
      const state = cardState(card, now)
      if (state === "idle") continue
      const text = cardText(card, now)
      card.sent = text
      card.sentState = state
      card.edits = card.edits
        .then(async () => {
          const itemId = await card.item
          if (itemId !== undefined) await this.updateItem(itemId, text, true, -1, true)
        })
        .catch(error => logError(`agents of session ${this.number}`, error))
    }
  }

  // spec: spec/architecture.md#hub-session-readrecord
  private get attached(): boolean {
    return this.onLine !== undefined && !this.hub.stopped
  }

  call(tool: ToolName, input: unknown, call: ToolCall): ReturnType<AgentTools["call"]> {
    return this.tools.call(tool, input, call)
  }

  async rename(name: string): Promise<void> {
    this.name = name
    await this.control.rename(this.displayName)
  }

  // spec: spec/architecture.md#hub-session-requestmode
  requestMode(mode: Mode): void {
    this.requested = mode
    if (mode === "host") return this.askMode()
    for (const action of this.actions.pending()) if (action.tool === "mode") this.actions.end(action)
    if (this.hostDeclined) this.declineHost(false)
    if (this.actions.mode !== mode) this.setMode(mode)
  }

  // spec: spec/architecture.md#hub-session-requestmode
  askMode(): void {
    if (this.requested !== "host" || this.hostDeclined || this.actions.mode === "host" || !this.control.hasApprover() || this.actions.pending().some(({tool}) => tool === "mode")) return
    try {
      const action = this.actions.create("mode", {tool: "mode", input: {mode: "host"}}, undefined, this.number)
      action.changes.subscribe(() => {
        if (action.state === "rejected") this.declineHost(true)
        if (action.state === "rejected" || action.state === "expired") this.requested = undefined
      })
    } catch (error) {
      logError(`mode host of session ${this.number}`, error)
    }
  }

  // spec: spec/architecture.md#hub-session-onmessage
  onMessage(ci: T.AChatItem): void {
    const {chatDir, content, meta} = ci.chatItem
    if (chatDir.type !== "groupRcv" || content.type !== "rcvMsgContent") return
    this.passLive(chatDir.groupMember, meta.itemId)
    if (isLive(ci.chatItem)) return this.keepLive(ci)
    this.pass(ci, chatDir.groupMember, content.msgContent.text)
  }

  // spec: spec/architecture.md#hub-session-onupdate
  onUpdate(ci: T.AChatItem): void {
    const {chatDir, content, meta} = ci.chatItem
    if (chatDir.type !== "groupRcv" || content.type !== "rcvMsgContent") return
    const {text} = content.msgContent
    if (isLive(ci.chatItem)) return this.keepLive(ci)
    if (this.liveItems.delete(meta.itemId)) return this.release(ci, chatDir.groupMember, text)
    this.edit(ci, chatDir.groupMember, text)
  }

  // spec: spec/architecture.md#hub-session-ontextupdate
  onTextUpdate(itemText: ChatItemText): void {
    const live = this.liveItems.get(itemText.chatItemId)
    if (live === undefined) return
    const ci = withItemText(live, itemText)
    const {chatDir} = ci.chatItem
    if (isLive(ci.chatItem)) return this.keepLive(ci)
    this.liveItems.delete(itemText.chatItemId)
    if (chatDir.type === "groupRcv") this.release(ci, chatDir.groupMember, itemText.text)
  }

  // spec: spec/architecture.md#hub-session-onupdate
  private release(ci: T.AChatItem, member: T.GroupMember, text: string): void {
    const {itemId} = ci.chatItem.meta
    if (this.prompted.has(itemId) || itemId === this.data.goal?.item) this.edit(ci, member, text)
    else this.pass(ci, member, text)
  }

  // spec: spec/architecture.md#hub-session-onupdate
  private edit(ci: T.AChatItem, member: T.GroupMember, text: string): void {
    const {itemId} = ci.chatItem.meta
    this.queue(async () => {
      if (itemId === this.data.goal?.item) await this.editGoal(ci, member, text)
      if (parseCommand(text) !== undefined || parseGoal(text) !== undefined) return
      const earlier = this.prompted.get(itemId)
      if (earlier !== undefined && earlier !== text) await this.prompt(ci, text, member, undefined, this.replyTo(ci), "edit")
    })
  }

  // spec: spec/architecture.md#hub-session-onmessage
  private pass(ci: T.AChatItem, member: T.GroupMember, text: string): void {
    const run = this.hub.signIn
    if (run?.session === this && run.stage.kind === "waiting" && run.starter === member.groupMemberId) {
      const code = signInCode(text, run.stage.state)
      if (code !== undefined) return this.enterCode(ci, run, run.stage.link, code)
    }
    if (this.refusesCommand(text, member)) return this.queue(() => this.post([{text: commandsApproversOnly}], ci.chatItem.meta.itemId))
    const goal = parseGoal(text)
    if (goal !== undefined && this.isUser(member)) return
    if (goal !== undefined) return this.queue(() => this.goalCommand(ci, member, text, goal))
    const command = parseCommand(text)
    if (command?.keyword === "login" && command.params === "" && !this.isUser(member)) {
      return void this.signInCommand(ci, member).catch(error => logError(`sign-in of session ${this.number}`, error))
    }
    if (command !== undefined) return this.control.onMessage(ci)
    const card = this.repliedCard(ci.chatItem.quotedItem?.itemId)
    if (card !== undefined && this.approves(member)) return this.control.reply(member, card, text)
    this.queue(() => this.prompt(ci, text, member, ci.chatItem.file, this.replyTo(ci)))
  }

  // spec: spec/architecture.md#hub-session-onmessage
  private repliedCard(itemId: number | undefined): QuestionAction | PlanAction | undefined {
    if (itemId === undefined) return undefined
    return this.actions.pending().find((action): action is QuestionAction | PlanAction => (action.tool === "question" || action.tool === "plan") && action.card === itemId)
  }

  // spec: spec/architecture.md#hub-session-onupdate
  private keepLive(ci: T.AChatItem): void {
    this.liveItems.delete(ci.chatItem.meta.itemId)
    bounded(this.liveItems.set(ci.chatItem.meta.itemId, ci))
  }

  // spec: spec/architecture.md#hub-session-onupdate
  private passLive({groupMemberId}: T.GroupMember, itemId: number): void {
    for (const [id, live] of this.liveItems) {
      const {chatDir, content} = live.chatItem
      if (id === itemId || chatDir.type !== "groupRcv" || chatDir.groupMember.groupMemberId !== groupMemberId || content.type !== "rcvMsgContent") continue
      this.liveItems.delete(id)
      this.release(live, chatDir.groupMember, content.msgContent.text)
    }
  }

  // spec: spec/architecture.md#hub-session-onmessage
  private replyTo({chatInfo, chatItem: {quotedItem}}: T.AChatItem): ReplyTo | undefined {
    return quotedItem === undefined ? undefined : toReplyTo(chatInfo, {...quotedItem, content: withoutEndLine(quotedItem.content, quotedItem.chatDir)}, {name: this.hub.profile.profile.displayName})
  }

  // spec: spec/architecture.md#hub-session-onreaction
  onReaction({added, reaction: {chatInfo, chatReaction}}: CEvt.ChatItemReaction): void {
    const {chatDir, chatItem, reaction} = chatReaction
    const {content} = chatItem
    if (!added || chatDir.type !== "groupRcv" || !canSend(chatDir.groupMember.memberRole) || this.isUser(chatDir.groupMember) || (content.type !== "rcvMsgContent" && content.type !== "sndMsgContent")) return
    if (reaction.type !== "emoji" || !reactionEmoji.includes(reaction.emoji)) return this.refuseReaction(chatDir.groupMember, chatItem)
    const replyTo = toReplyTo(chatInfo, {itemId: chatItem.meta.itemId, chatDir: chatItem.chatDir, content: withoutEndLine(content.msgContent, chatItem.chatDir), fileName: chatItem.file?.fileName}, {name: this.hub.profile.profile.displayName})
    this.queue(() => this.prompt({chatInfo, chatItem}, reaction.emoji, chatDir.groupMember, undefined, replyTo, "reaction"))
  }

  // spec: spec/architecture.md#hub-session-claimpending
  claimPending(connId: number, chat: string): void {
    const recent = Date.now() - pendingDays * 86_400_000
    if (!this.data.pending?.some(entry => entry.connId === connId && entry.at > recent)) return
    this.saveData({...this.data, pending: this.data.pending.filter(entry => entry.connId !== connId)}).catch(error => logError(`session ${this.number}`, error))
    this.tools.claim(chat).catch(error => logError(`owner of ${chat}`, error))
  }

  // spec: spec/architecture.md#hub-session-permission
  permission({requestId, toolName, description, inputPreview}: PermissionRequest): void {
    const toolApproved = this.control.approvedTools().some(({tool}) => tool === toolName)
    const action = this.actions.create(`permission ${requestId}`, {tool: "permission", input: {requestId, toolName, description, inputPreview}, toolApproved}, undefined, this.number, "requests")
    this.cardAt = Date.now()
    this.relays.notify()
    const unsubscribe = action.changes.subscribe(() => {
      const behavior = action.state === "performing" ? "allow" : action.state === "rejected" ? "deny" : undefined
      if (behavior !== undefined) this.onLine?.({permission: {requestId, behavior}})
      if (!isDecided(action.state)) return
      unsubscribe()
      this.actions.remove(action)
    })
  }

  // spec: spec/architecture.md#hub-session-ask
  async ask(request: AskRequest, signal: AbortSignal): Promise<Decision | undefined> {
    if (request.kind === "tool" && request.agent === undefined && (await this.relayed(request.tool, request.at ?? Date.now(), signal))) return undefined
    if (signal.aborted) return undefined
    const fields = await this.promptAction(request)
    let action: Action
    try {
      action = this.actions.create(`ask ${request.kind}`, fields, undefined, this.number, "requests")
    } catch (error) {
      if (error instanceof ToolError) return undefined
      throw error
    }
    this.cardAt = Date.now()
    return new Promise(resolve => {
      const end = (): void => {
        if (action.state === "pending") this.actions.end(action)
      }
      const unsubscribe = action.changes.subscribe(() => {
        if (action.state === "performing" || action.state === "rejected") resolve(decisionOf(action))
        if (!isDecided(action.state)) return
        unsubscribe()
        signal.removeEventListener("abort", end)
        this.actions.remove(action)
        resolve(undefined)
      })
      signal.addEventListener("abort", end, {once: true})
    })
  }

  // spec: spec/architecture.md#hub-session-ask
  private async promptAction(prompt: Prompt): Promise<NewAction> {
    switch (prompt.kind) {
      case "tool": {
        const {tool, description, preview, agent, terminalOnly} = prompt
        return {tool: "permission", input: {toolName: tool, description, inputPreview: preview, agent, terminalOnly}, toolApproved: this.control.approvedTools().some(approved => approved.tool === tool)}
      }
      case "question":
        return {tool: "question", input: {questions: prompt.questions}}
      case "plan": {
        const [first] = prompt.plan.trim() === "" ? [] : await this.post(textParts(prompt.plan).map(text => ({text, priority: -1}))).catch(error => (logError(`plan of session ${this.number}`, error), []))
        return {tool: "plan", input: {plan: prompt.plan}, quote: first?.chatItem.meta.itemId}
      }
      case "link": {
        const {server, message, url} = prompt
        return {tool: "link", input: {server, message, url}}
      }
    }
  }

  // spec: spec/architecture.md#hub-session-ask
  private async relayed(tool: string, at: number, signal: AbortSignal): Promise<boolean> {
    const until = Date.now() + relayWait
    for (;;) {
      const relay = this.actions.all().find(action => action.tool === "permission" && action.input.requestId !== undefined && action.input.toolName === tool && action.created >= at - relayAge && !this.linked.has(action))
      if (relay !== undefined) {
        this.linked.add(relay)
        return true
      }
      const left = until - Date.now()
      if (left <= 0 || !(await nextChange(this.relays, signal, left))) return false
    }
  }

  // spec: spec/architecture.md#hub-session-turn
  async turn({at, prompt, typed, note, alert, peer, teammateFailure, midTurn, takenAt, answer, model, switched, effort, step, text, usage, toolUses, compacted, limits, statusLine, agent, task, workflow, monitor, failure, waiting}: TurnRequest): Promise<void> {
    const owned = this.onAgents(agent, task, workflow, at ?? Date.now())
    if (monitor !== undefined) this.onMonitor(monitor, at ?? Date.now())
    if (compacted === true) this.resendGoal()
    const startsTurn = prompt !== undefined && midTurn !== true
    if (answer !== undefined) this.failedText = undefined
    if (startsTurn || answer !== undefined || failure !== undefined) {
      this.endPermissions(at)
      this.endSteps(at)
    }
    if (startsTurn) this.boundOpenings(at ?? Date.now())
    const started = answer === undefined ? undefined : this.turnStart(at ?? Infinity)
    const end = answer === undefined ? undefined : endLine(usage ?? (started === undefined ? undefined : duration((at ?? Date.now()) - started)), this.limits, this.hub.machine())
    const streamed = startsTurn || answer !== undefined ? this.endTexts(at ?? Infinity, answer, started, answer?.trim() === "" ? undefined : end) : undefined
    if (answer !== undefined) this.answerRequestAt = Math.max(this.answerRequestAt, ...[this.steppedAt, ...this.turns.map(turn => turn.at)].filter(time => time <= (at ?? Date.now())))
    const quoted = answer === undefined ? undefined : this.turnQuote(at ?? Infinity)
    if (answer !== undefined) this.answeredAt = Math.max(this.answeredAt, at ?? Date.now())
    if (step !== undefined) this.steppedAt = Math.max(this.steppedAt, at ?? Date.now())
    const matched = prompt === undefined ? [] : this.pushedIn(prompt)
    if (prompt !== undefined && (midTurn !== true || matched.length > 0) && (at ?? Date.now()) >= this.answeredAt) this.turns.push({at: at ?? Date.now(), item: matched[0]?.item ?? null, ...(startsTurn ? {} : {added: true as const})})
    if (takenAt !== undefined && takenAt >= this.answeredAt) this.turns.push({at: takenAt, item: null})
    this.pushed.splice(0, this.pushed.length, ...this.pushed.filter(entry => !matched.includes(entry)))
    const previous = this.description
    const newModel = this.newer("model", answer !== undefined && previous.model?.replace(/\[1m\]$/i, "") === model ? previous.model : model, at ?? Date.now())
    if (statusLine === true) this.statusLineReports = true
    const newEffort = this.newer("effort", statusLine === true || !this.statusLineReports ? effort : undefined, at ?? Date.now())
    const switches = [
      switched === true && newModel !== undefined && newModel !== previous.model ? `Model changed to ${newModel}` : undefined,
      newEffort !== undefined && previous.effort !== undefined && newEffort !== previous.effort ? `Effort changed to ${newEffort}` : undefined,
    ].flatMap(line => (line === undefined ? [] : [{text: small(line), priority: -1}]))
    const described = (newModel !== undefined && newModel !== previous.model) || (newEffort !== undefined && newEffort !== previous.effort)
    if (described) {
      this.description = {model: newModel ?? previous.model, effort: newEffort ?? previous.effort}
      this.store(this.description)
    }
    if (limits !== undefined && (at ?? Date.now()) >= this.limits.at) this.limits = {...limits, at: at ?? Date.now()}
    try {
      if (switches.length > 0) await this.post(switches).catch(error => this.postRefusal(error, noteRefused, featureOff))
      if (text !== undefined) this.text(text, at ?? Date.now())
      if (step !== undefined) await this.step(step, at ?? Date.now())
      const shown = teammateFailure === undefined ? undefined : await this.failTeammate(teammateFailure, at ?? Date.now())
      if (note !== undefined && shown === undefined && (!owned || alert === true) && (peer === undefined || this.agents.named(peer) === undefined)) await this.post([{text: note, priority: alert === true ? 1 : -1}]).catch(error => this.postRefusal(error, noteRefused, featureOff))
      const typedPrompt = prompt !== undefined && typed !== false && prompt.replace(channelPrompt, "").trim() !== "" && matched.length === 0 && parseCommand(prompt) === undefined
      const userPost = typedPrompt ? this.hub.user?.post(this.number, textParts(prompt)).catch(error => this.postRefusal(error, "User's prompt was not posted", notAllowedForUser)) : undefined
      if (startsTurn && (typedPrompt || matched.length > 0) && (at ?? Date.now()) >= this.answeredAt) {
        this.failedText = undefined
        this.openTurn(at ?? Date.now(), matched[0]?.item, userPost)
      }
      await userPost
      if (typedPrompt && resumable(this.data.goal)) await this.resumeGoal(this.data.goal)
      if (answer !== undefined && end !== undefined) await this.answer(answer, quoted, at ?? Date.now(), (await streamed) === true, end).finally(() => this.afterAnswer(quoted, toolUses, at ?? Date.now()))
      if (failure !== undefined) await this.fail(failure, at ?? Date.now())
      if (waiting !== undefined) await this.waits(waiting, at ?? Date.now())
    } finally {
      if (described) await this.describe()
    }
  }

  // spec: spec/architecture.md#hub-session-fail
  private async fail(failure: Failure, at: number): Promise<void> {
    this.dropReminder()
    await this.endTexts(at)
    this.closeOpenings(({at: start, until}) => (until ?? start) <= at)
    const posted = this.failureItem.then(item => this.postFailure(failure, item))
    this.failureItem = posted.catch(() => undefined)
    await posted
  }

  // spec: spec/architecture.md#hub-session-fail
  private async postFailure(failure: Failure, item: number | undefined): Promise<number | undefined> {
    const repeated = failure.text === this.failedText && (item === undefined || [item, undefined].includes(await this.lastItemId()))
    log(`${new Date().toISOString()} session ${this.number} stop ${failure.error}: ${failure.text} (${repeated ? "repeated" : "posted"})`)
    if (repeated) return item
    this.failedText = failure.text
    return this.post([{text: failureLine(failure, usagePage(this.accountReader.organizationType)), priority: 1}]).then(
      ([sent]) => sent?.chatItem.meta.itemId,
      error => this.postRefusal(error, noteRefused, featureOff).then(() => undefined),
    )
  }

  // spec: spec/architecture.md#hub-session-fail
  private lastItemId(): Promise<number | undefined> {
    return getChat(this.hub.chat, `#${this.control.groupId}`, {type: "last", count: 1}).then(
      ({chatItems}) => chatItems.at(-1)?.meta.itemId,
      error => (logError(`group of session ${this.number}`, error), undefined),
    )
  }

  // spec: spec/architecture.md#hub-session-fail
  private async waits({kind, text}: Waiting, at: number): Promise<void> {
    const line = kind === "quota_auto_resume_stale" ? limitResetLine : kind === "quota_auto_resume_disabled" ? noContinueLine : waitingKinds.includes(kind) && this.cardAt < at - cardQuietMs ? `⏸️ Claude Code waits in its terminal: ${text}` : undefined
    log(`${new Date().toISOString()} session ${this.number} waiting ${kind}: ${text} (${line === undefined ? "skipped" : "posted"})`)
    if (line !== undefined) await this.post([{text: line, priority: 1}]).catch(error => this.postRefusal(error, noteRefused, featureOff))
  }

  // spec: spec/architecture.md#hub-session-postnote
  async postNote(text: string, priority = -1): Promise<void> {
    await this.post([{text: small(text), priority}]).catch(error => this.postRefusal(error, noteRefused, featureOff))
  }

  // spec: spec/architecture.md#hub-session-goal
  resendGoal(): void {
    const {goal} = this.data
    if (goal === undefined || ended(goal) || goal.resend) return
    this.saveGoal({...goal, resend: true})
  }

  // spec: spec/architecture.md#hub-session-goal
  onDeleted(deletion: T.ChatItemDeletion): void {
    const {meta: {itemId}, file} = deletion.deletedChatItem.chatItem
    const sender = deletedBySender(deletion)
    if (sender !== undefined) {
      bounded(this.deleted.add(itemId))
      if (file !== undefined) this.fileDone(file.fileId, "deleted")
    }
    this.queue(async () => {
      if (sender !== undefined) this.withdraw(sender, itemId)
      if (itemId === this.data.goal?.item) await this.dropGoal()
    })
  }

  // spec: spec/architecture.md#hub-session-withdraw
  private withdraw({groupMemberId, memberProfile}: T.GroupMember, item: number): void {
    if (this.newest.get(groupMemberId) === item) this.onLine?.({withdrawn: {item, from: memberProfile.displayName}})
  }

  // spec: spec/architecture.md#hub-session-goal
  private report(report: GoalReport): "accepted" | "refused" {
    const {goal} = this.data
    if (goal === undefined || ended(goal)) return "refused"
    const ofThisGoal = (this.turnStart(Infinity) ?? goal.at) >= goal.at
    if (ofThisGoal) this.saveGoal({...goal, report})
    return "accepted"
  }

  // spec: spec/api.md#goals
  private async goalCommand(ci: T.AChatItem, member: T.GroupMember, text: string, command: GoalCommand, kind: "message" | "edit" = "message"): Promise<void> {
    const {itemId} = ci.chatItem.meta
    const {goal} = this.data
    if (command.kind === "tooLong") await this.post([{text: `A goal is limited to ${maxGoal} characters (got ${command.length}).`}], itemId)
    else if (this.claude.goal === "set") await this.post([{text: ownGoalRefusal}], itemId)
    else if (command.kind === "set") await this.setGoal(ci, member, text, command.text, kind)
    else if (goal === undefined) await this.post([{text: small(noGoalLine)}], itemId)
    else if (command.kind === "show") await this.post([{text: small(goalStatus(goal, Date.now()))}], goal.item)
    else {
      this.saveGoal(undefined)
      await this.confirmGoal(ci, goalClearedLine)
    }
  }

  // spec: spec/api.md#goals
  private async setGoal(ci: T.AChatItem, member: T.GroupMember, text: string, goal: string, kind: "message" | "edit"): Promise<void> {
    const {chatItem} = ci
    if (!(await this.deliver(ci, text, member, kind === "message" ? chatItem.file : undefined, this.replyTo(ci), kind))) return
    this.saveGoal({text: goal, item: chatItem.meta.itemId, from: member.memberProfile.displayName, at: Date.now(), turns: 0, state: "active", resend: false, answersWithoutTools: 0})
    if (kind === "edit") await this.post([{text: small(goalSetLine)}], chatItem.meta.itemId)
    else await this.confirmGoal(ci, goalSetLine)
  }

  // spec: spec/api.md#goals
  private async editGoal(ci: T.AChatItem, member: T.GroupMember, text: string): Promise<void> {
    const {itemId} = ci.chatItem.meta
    const command = parseGoal(text)
    if (command === undefined) await this.dropGoal(itemId)
    else if (!this.approves(member)) await this.post([{text: commandsApproversOnly}], itemId)
    else if (command.kind === "show" || command.kind === "clear") await this.dropGoal(itemId)
    else if (command.kind === "tooLong" || command.text !== this.data.goal?.text) await this.goalCommand(ci, member, text, command, "edit")
  }

  // spec: spec/api.md#goals
  private async dropGoal(itemId?: number): Promise<void> {
    this.saveGoal(undefined)
    await this.post([{text: small(goalClearedLine)}], itemId)
  }

  // spec: spec/api.md#goals
  private async confirmGoal(ci: T.AChatItem, line: string): Promise<void> {
    const {itemId} = ci.chatItem.meta
    try {
      await this.hub.chat.apiChatItemReaction(T.ChatType.Group, this.control.groupId, itemId, true, {type: "emoji", emoji: confirmEmoji})
    } catch (error) {
      if (refusedFeature(error) === undefined) throw error
      await this.post([{text: small(line)}], itemId)
    }
  }

  // spec: spec/architecture.md#hub-session-goal
  private async afterAnswer(quoted: T.ChatItem | undefined, toolUses: number | undefined, at: number): Promise<void> {
    const {goal} = this.data
    if (goal === undefined || ended(goal)) return
    const fields = {text: goal.text, item: goal.item, from: goal.from, at: goal.at, turns: goal.turns + 1}
    const {report} = goal
    if (report !== undefined) {
      this.saveGoal(report.status === "blocked" ? {...fields, state: "blocked", resend: goal.resend} : {...fields, state: report.status, endedAt: at})
      return this.goalLine(goal, reportLine(report), 1)
    }
    if (goal.state !== "active") return this.saveGoal({...goal, turns: fields.turns})
    const {reminder} = goal
    const reminded = reminder?.state === "sent" && reminder.item === quoted?.meta.itemId
    const answersWithoutTools = toolUses === undefined ? goal.answersWithoutTools : toolUses > 0 ? 0 : reminded ? goal.answersWithoutTools + 1 : goal.answersWithoutTools
    if (answersWithoutTools === maxAnswersWithoutTools) {
      this.saveGoal({...fields, state: "paused", resend: goal.resend})
      return this.goalLine(goal, goalPausedLine, 1)
    }
    const held = this.agents.working().length > 0
    this.saveGoal({...goal, turns: fields.turns, answersWithoutTools, reminder: held ? undefined : {state: "due", checkIns: reminder?.checkIns ?? 0, answeredAt: this.answeredAt}})
  }

  // spec: spec/architecture.md#hub-session-goal
  private async resumeGoal(goal: Goal & {state: "blocked" | "paused"}): Promise<void> {
    this.saveGoal({...goal, state: "active", answersWithoutTools: 0})
    await this.goalLine(goal, goalResumedLine, -1)
  }

  // spec: spec/architecture.md#hub-session-reminder
  private followReminder(): void {
    const {goal} = this.data
    if (goal?.state !== "active" || goal.reminder === undefined) return
    const {reminder, report} = goal
    const status = this.status
    const replaced = (answeredAt: number): boolean => report !== undefined || this.answeredAt > answeredAt || this.pushed.some(({at}) => at > answeredAt) || this.turns.some(({at, added}) => added !== true && at > answeredAt)
    switch (reminder.state) {
      case "due":
        if (replaced(reminder.answeredAt)) return this.saveGoal({...goal, reminder: undefined})
        if (status === "busy" || status === "waiting" || this.claude.goal === "set") return
        if (status === "shell") return this.saveGoal({...goal, reminder: {...reminder, state: "held", until: Date.now() + checkInWaits[Math.min(reminder.checkIns, checkInWaits.length - 1)]}})
        return this.sendReminder(goal, goalReminder, 0)
      case "held":
        if (replaced(reminder.answeredAt)) return this.saveGoal({...goal, reminder: undefined})
        if (Date.now() < reminder.until || status === "waiting" || this.claude.goal === "set") return
        if (status === "busy") return this.saveGoal({...goal, reminder: undefined})
        return status === "shell" ? this.sendReminder(goal, goalCheckIn, reminder.checkIns + 1) : this.sendReminder(goal, goalReminder, 0)
      case "sending":
        return
      case "sent":
        if (!reminder.started) this.saveGoal({...goal, reminder: {...reminder, started: true}})
        return
    }
  }

  // spec: spec/architecture.md#hub-session-reminder
  private sendReminder(goal: Goal & {state: "active"}, prompt: string, checkIns: number): void {
    const sending: Reminder = {state: "sending", checkIns}
    this.saveGoal({...goal, reminder: sending})
    const current = (): (Goal & {state: "active"}) | undefined => {
      const latest = this.data.goal
      return latest?.state === "active" && latest.reminder === sending ? latest : undefined
    }
    this.post([{text: small(goalReminderLine), priority: -1}], goal.item).then(
      ([sent]) => {
        const reminded = current()
        if (reminded === undefined) return
        const text = reminderPrompt(reminded, prompt)
        const item = sent.chatItem.meta.itemId
        if (this.pushed.push({text, item: sent.chatItem, at: Date.now()}) > maxPushed) this.pushed.shift()
        this.onLine?.({prompt: {text, from: this.hub.profile.profile.displayName, item, replyTo: {item: reminded.item, from: reminded.from}}})
        this.saveGoal({...reminded, resend: false, reminder: {state: "sent", checkIns, item, started: false}})
      },
      error => {
        const reminded = current()
        if (reminded !== undefined) this.saveGoal({...reminded, reminder: undefined})
        return this.postRefusal(error, noteRefused, featureOff)
      },
    ).catch(error => logError(`goal of session ${this.number}`, error))
  }

  // spec: spec/architecture.md#hub-session-reminder
  private dropReminder(): void {
    const {goal} = this.data
    if (goal?.state === "active" && goal.reminder !== undefined) this.saveGoal({...goal, reminder: undefined})
  }

  // spec: spec/architecture.md#hub-session-goal
  private saveGoal(goal: Goal | undefined): void {
    const {goal: _, ...data} = this.data
    const next = goal === undefined ? data : {...data, goal}
    if (JSON.stringify(storedData(next)) === JSON.stringify(storedData(this.data))) this.data = next
    else this.saveData(next).catch(error => logError(`session ${this.number}`, error))
    this.describe().catch(error => logError(`description of session ${this.number}`, error))
  }

  // spec: spec/api.md#goals
  private async goalLine(goal: Goal, text: string, priority: number): Promise<void> {
    await this.post([{text: small(text), priority}], goal.item).catch(error => this.postRefusal(error, noteRefused, featureOff))
  }

  // spec: spec/api.md#sign-in
  private async signInCommand(ci: T.AChatItem, member: T.GroupMember): Promise<void> {
    const command = ci.chatItem.meta.itemId
    const running = this.hub.signIn
    if (member.memberRole !== T.GroupMemberRole.Owner) return void (await this.post([{text: signInTexts.ownersOnly}], command))
    if (!this.attached) return void (await this.post([{text: sessionNotRunning(this.number), priority: 1}], command))
    if (running?.stage.kind === "checking") return void (await this.post([{text: signInTexts.finishing}], command))
    if (!existsSync(this.project)) return void (await this.post([{text: signInTexts.missingProject(this.project)}], command))
    if (running !== undefined) {
      this.hub.endSignIn(running, signInTexts.replaced, false).catch(error => logError(`sign-in of session ${this.number}`, error))
    }
    const signIn = new SignIn(this.hub.claudeCommand, this.configDir, this.project)
    const run: SignInRun = {
      session: this,
      starter: member.groupMemberId,
      command,
      process: signIn,
      shown: signIn.link.then(link => link && this.showLink(run, link)),
      stage: {kind: "starting"},
    }
    this.hub.signIn = run
    this.setSignInDeadline(run, signInCodeMs)
    const text = await this.signInEndText(await signIn.ended)
    await this.hub.endSignIn(run, text, true)
  }

  // spec: spec/api.md#sign-in
  private async showLink(run: SignInRun, {url, state}: SignInLink): Promise<void> {
    if (this.hub.signIn !== run) return
    const text = signInTexts.link(url, this.configDir ?? defaultConfigDir, this.hub.sharing(this))
    const [sent] = await this.post([{text}], run.command).catch(error => (logError(`sign-in of session ${this.number}`, error), []))
    if (sent !== undefined && run.stage.kind === "starting") run.stage = {kind: "waiting", link: sent.chatItem.meta.itemId, state}
  }

  // spec: spec/api.md#sign-in
  private enterCode(ci: T.AChatItem, run: SignInRun, link: number, code: string): void {
    run.process.enter(code)
    run.stage = {kind: "checking", link}
    this.setSignInDeadline(run, signInCheckMs)
    this.hub.chat
      .apiDeleteMemberChatItem(this.control.groupId, [ci.chatItem.meta.itemId])
      .catch(error => logError(`sign-in of session ${this.number}`, error))
  }

  // spec: spec/api.md#sign-in
  private setSignInDeadline(run: SignInRun, ms: number): void {
    clearTimeout(run.timer)
    run.timer = setTimeout(() => {
      this.hub.endSignIn(run, signInTexts.timedOut, true).catch(error => logError(`sign-in of session ${this.number}`, error))
    }, ms).unref()
  }

  // spec: spec/api.md#sign-in
  private async signInEndText(end: SignInEnd): Promise<string> {
    switch (end.outcome) {
      case "signedIn":
        return signInTexts.signedIn(this.globalConfig === undefined ? undefined : await this.accountReader.read(this.globalConfig))
      case "failed":
        return signInTexts.failed(shortened(end.error))
      case "exited":
        return signInTexts.exited(end.exit)
      case "missing":
        return signInTexts.missing
    }
  }

  // spec: spec/api.md#sign-in
  async showSignInEnd(run: SignInRun, text: string, asNew: boolean): Promise<void> {
    await run.shown
    const {stage} = run
    if (stage.kind !== "starting") {
      const updated = await this.updateItem(stage.link, text, false, asNew ? 0 : -1, asNew).then(
        () => true,
        error => (logError(`sign-in of session ${this.number}`, error), false),
      )
      if (updated) return
    }
    await this.post([{text}], run.command)
  }

  // spec: spec/architecture.md#hub-session-endpermissions
  endPermissions(before = Infinity): void {
    for (const action of this.actions.pending()) {
      const ofTurn = (action.tool === "permission" && action.input.agent === undefined) || action.tool === "question" || action.tool === "plan" || action.tool === "link"
      if (ofTurn && action.created < before) this.actions.end(action)
    }
  }

  // spec: spec/architecture.md#hub-session-endpermissions
  endSteps(before = Infinity): Promise<void> {
    for (const [id, step] of this.steps) {
      if (step.at < before) {
        this.remember(id)
        this.endStep(id, step, step.text)
      }
    }
    return this.finalizing
  }

  // spec: spec/architecture.md#hub-session-endtoolapprovals
  endToolApprovals(): void {
    this.control.endToolApprovals()
    this.sendTools()
  }

  // spec: spec/architecture.md#hub-session-endtoolapprovals
  sendTools(): void {
    const tools = this.control.approvedTools()
    const sent = JSON.stringify(tools)
    if (sent === this.sentTools) return
    this.sentTools = sent
    this.onLine?.({tools})
  }

  // spec: spec/architecture.md#hub-session-endpermissions
  endLive(): Promise<void> {
    this.endSteps()
    this.closeOpenings(() => true)
    const now = Date.now()
    this.agents.closeTurns(now)
    const posts = this.postReleased()
    for (const card of this.agents.endAll(now)) this.showCard(card, now)
    return Promise.all([this.endTexts(Infinity), ...posts, ...this.agents.all().map(({edits}) => edits)]).then(() => this.finalizing)
  }

  // spec: spec/architecture.md#hub-session-endpermissions
  fileDone(fileId: number, error?: string): void {
    const waiting = this.receiving.get(fileId)
    this.receiving.delete(fileId)
    if (error === undefined) waiting?.resolve()
    else waiting?.reject(new Error(error))
  }

  // spec: spec/architecture.md#hub-session-invite
  async invite(member: T.GroupMember, role: T.GroupMemberRole): Promise<void> {
    await this.hub.chat.apiAddMemberViaGroup(this.control.groupId, this.hub.main.groupId, member.groupMemberId, role)
  }

  // spec: spec/architecture.md#hub-session-invite
  async announceRights(event: ChatEvent): Promise<void> {
    if (this.actions.lost || (event.type !== "joinedGroupMember" && event.type !== "connectedToGroupMember" && event.type !== "memberRole")) return
    const {member} = event
    if (this.isUser(member)) return
    const name = safeName(member.memberProfile.displayName)
    const observer = canSend(member.memberRole) && member.memberRole !== T.GroupMemberRole.Owner ? ` You can change role to observer to stop it: /'observer #${this.control.groupId} ${member.groupMemberId}'` : ""
    await this.post([{text: `${rightsText(name, member.memberRole)}${observer}`}])
  }

  // spec: spec/architecture.md#hub-session-prompt
  private async prompt(ci: T.AChatItem, text: string, member: T.GroupMember, ciFile: T.CIFile | undefined, replyTo?: ReplyTo, kind: PromptKind = "message"): Promise<void> {
    if (this.isUser(member)) return
    if ((await this.deliver(ci, text, member, ciFile, replyTo, kind)) && resumable(this.data.goal)) await this.resumeGoal(this.data.goal)
  }

  // spec: spec/architecture.md#hub-session-refusereaction
  private refuseReaction({groupMemberId}: T.GroupMember, {meta: {itemId}, content}: T.ChatItem): void {
    const refused = `${groupMemberId} ${itemId}`
    if (this.refusedReactions.has(refused) || (content.type === "sndMsgContent" && content.msgContent.text === unsupportedReaction)) return
    this.refusedReactions.add(refused)
    this.queue(() => this.post([{text: unsupportedReaction}], itemId))
  }

  // spec: spec/architecture.md#hub-session-deliver
  private async deliver(ci: T.AChatItem, text: string, member: T.GroupMember, ciFile: T.CIFile | undefined, replyTo: ReplyTo | undefined, kind: PromptKind): Promise<boolean> {
    const left = this.hub.promptsHeldUntil - Date.now()
    if (this.onLine === undefined && left > 0) await nextChange(this.attaching, new AbortController().signal, left)
    const {chatItem} = ci
    const file = this.onLine === undefined || ciFile === undefined ? undefined : await this.receive(ciFile).catch(async error => {
      if (!this.deleted.has(chatItem.meta.itemId)) await this.post([{text: `The file of this message was not received: ${oneLine(errorText(error))}`}], chatItem.meta.itemId)
      return undefined
    })
    if (this.deleted.has(chatItem.meta.itemId)) return false
    if (this.onLine === undefined) {
      await this.post([{text: sessionNotRunning(this.number), priority: 1}], chatItem.meta.itemId)
      return false
    }
    const promptText = replyTo === undefined ? text : `${quoteLine(replyTo)}\n${text}`
    if (this.pushed.push({text: promptText, item: chatItem, at: Date.now()}) > maxPushed) this.pushed.shift()
    this.onLine({prompt: {text: promptText, from: member.memberProfile.displayName, item: chatItem.meta.itemId, ...(file === undefined ? {} : {file}), ...(replyTo === undefined ? {} : {replyTo: {item: replyTo.item, from: replyTo.from}}), ...(kind === "edit" ? {edited: true} : {})}})
    if (kind === "reaction") return true
    if (kind === "message") this.newest.set(member.groupMemberId, chatItem.meta.itemId)
    this.prompted.delete(chatItem.meta.itemId)
    bounded(this.prompted.set(chatItem.meta.itemId, text))
    return true
  }

  // spec: spec/architecture.md#hub-session-deliver
  private async receive({fileId, fileName}: T.CIFile): Promise<string> {
    const path = join(sessionFolder(this.hub.root, this.id), "files", "group", storedName(fileId, fileName))
    mkdirSync(dirname(path), {recursive: true, mode: 0o700})
    const received = new Promise<void>((resolve, reject) => this.receiving.set(fileId, {resolve, reject}))
    const timer = setTimeout(() => this.fileDone(fileId, "not received in 10 minutes"), fileWait).unref()
    await this.hub.chat.apiReceiveFile(fileId, path, true).catch(error => this.fileDone(fileId, errorText(error)))
    await received.finally(() => clearTimeout(timer))
    return path
  }

  // spec: spec/api.md#session-group-profile
  private newer(field: "model" | "effort", value: string | undefined, at: number): string | undefined {
    if (value === undefined || at < this.describedAt[field]) return undefined
    this.describedAt[field] = at
    return value
  }

  // spec: spec/architecture.md#hub-session-deliver
  private turnQuote(at: number): T.ChatItem | undefined {
    const earlier = this.turns.filter(turn => turn.at < at)
    if (earlier.length === 0) {
      const oldest = this.pushed.find(entry => !entry.quoted && entry.at >= this.answeredAt)
      if (oldest !== undefined) oldest.quoted = true
      return oldest?.item
    }
    this.turns = this.turns.filter(turn => turn.at >= at)
    return earlier.reduce((newest, turn) => (turn.at > newest.at ? turn : newest)).item ?? undefined
  }

  // spec: spec/architecture.md#hub-session-deliver
  private turnStart(at: number): number | undefined {
    const starts = this.turns.filter(turn => turn.added !== true && turn.at <= at).map(turn => turn.at)
    return starts.length === 0 ? undefined : Math.max(...starts)
  }

  // spec: spec/architecture.md#hub-session-deliver
  private async answer(text: string, quoted: T.ChatItem | undefined, at: number, streamed: boolean, end: string): Promise<void> {
    const blank = text.trim() === ""
    const opening = blank ? this.takeOpening(at) : undefined
    if (opening !== undefined) await this.finalize(opening.item, end, textLines, 1)
    else if (!blank && !streamed) await this.postAnswer(text, quoted, at, end)
    this.closeOpenings(({at: start, until}) => (until ?? start) <= at)
    if (!blank || opening !== undefined) this.moveCards()
  }

  // spec: spec/architecture.md#hub-session-deliver
  private async postAnswer(text: string, quoted: T.ChatItem | undefined, at: number, end: string): Promise<void> {
    const quote = quoteOf(quoted, text)
    const parts = withLine(textParts(text, quote), end, quote).map((part, i, all) => ({text: part, priority: i === all.length - 1 ? 1 : -1}))
    const opened = await this.takeOpening(at)?.item
    const filled = opened === undefined ? undefined : await this.fill(opened, parts[0].text, false, answerLines, undefined, end, parts.length === 1 ? 1 : undefined)
    if (filled === "refused") return
    const posted = filled === "filled" ? (parts.length > 1 ? this.post(parts.slice(1)) : undefined) : this.post(parts, await this.promptQuote(quoted, text))
    await posted?.catch(async error => this.postRefusal(error, answerLines.refused, featureOff, await this.promptQuote(quoted, text), undefined, end))
  }

  // spec: spec/architecture.md#hub-session-step
  private async step({id, text, end}: Step, at: number): Promise<void> {
    if (this.finished.delete(id)) return
    this.expireLive()
    const started = this.steps.get(id)
    if (end !== true) {
      const sentAt = this.openingFor(at)?.sentAt ?? Date.now()
      const step: LiveStep = {at, text, sentAt, timer: setTimeout(() => this.showStep(step), stepPostMs).unref()}
      this.steps.set(id, step)
      this.watchLive()
      await this.queueLive(() => this.endComplete())
    } else if (started === undefined) {
      this.remember(id)
      await this.post([{text, priority: -1}]).catch(error => this.postRefusal(error, noteRefused, featureOff))
    } else {
      await this.endStep(id, started, text)
    }
  }

  // spec: spec/architecture.md#hub-session-step
  private showSteps(before: number): void {
    for (const step of this.steps.values()) if (step.item === undefined && step.at < before) this.showStep(step)
  }

  // spec: spec/architecture.md#hub-session-step
  private showStep(step: LiveStep): void {
    clearTimeout(step.timer)
    step.item = this.queueLive(() => this.startLine(step.text, step.at, stepLines))
  }

  // spec: spec/architecture.md#hub-session-step
  private async startLine(text: string, at: number, kind: LineKind, live = true, onRefused?: () => void, priority = -1): Promise<number | undefined> {
    const opened = await this.takeOpening(at)?.item
    const filled = opened === undefined ? undefined : await this.fill(opened, text, live, kind, onRefused, undefined, priority)
    if (filled === "filled") return opened
    if (filled === "refused") return undefined
    return this.sendLine(text, kind, live, undefined, onRefused, priority)
  }

  // spec: spec/architecture.md#hub-session-step
  private async fill(itemId: number, text: string, live: boolean, kind: LineKind, onRefused?: () => void, line?: string, priority?: number): Promise<"filled" | "refused" | "failed"> {
    try {
      await this.updateItem(itemId, text, live, priority)
      return "filled"
    } catch (error) {
      if (refusedFeature(error) === undefined) {
        logError(`${kind.log} of session ${this.number}`, error)
        void this.finalize(Promise.resolve(itemId), stoppedLine, kind)
        return "failed"
      }
      if (await this.refused(error, kind, itemId, line)) onRefused?.()
      return "refused"
    }
  }

  // spec: spec/architecture.md#hub-session-step
  private async sendLine(text: string, kind: LineKind, live: boolean, quotedItemId?: number, onRefused?: () => void, priority = -1): Promise<number | undefined> {
    try {
      const [sent] = await this.post([{text, priority}], quotedItemId, live)
      return sent?.chatItem.meta.itemId
    } catch (error) {
      if (await this.refused(error, kind)) onRefused?.()
      return undefined
    }
  }

  // spec: spec/architecture.md#hub-session-step
  private refused(error: unknown, kind: LineKind, itemId?: number, line?: string): Promise<boolean> {
    return this.postRefusal(error, kind.refused, featureOff, undefined, itemId, line).then(
      () => true,
      failure => {
        logError(`${kind.log} of session ${this.number}`, failure)
        if (itemId !== undefined) void this.finalize(Promise.resolve(itemId), stoppedLine, kind)
        return false
      },
    )
  }

  // spec: spec/architecture.md#hub-session-openturn
  private openTurn(at: number, quoted: T.ChatItem | undefined, after?: Promise<unknown>): void {
    const send = async () => this.sendLine("", textLines, true, await this.promptQuote(quoted, ""))
    const item = after === undefined ? send() : after.then(send, send)
    this.openings.push({at, item, sentAt: Date.now()})
    this.watchLive()
  }

  // spec: spec/architecture.md#hub-session-openturn
  private async promptQuote(quoted: T.ChatItem | undefined, text: string): Promise<number | undefined> {
    if (quoted === undefined || quoteOf(quoted, text) === undefined) return undefined
    return (await this.lastItemId()) === quoted.meta.itemId ? undefined : quoted.meta.itemId
  }

  // spec: spec/architecture.md#hub-session-openturn
  private boundOpenings(at: number): void {
    for (const opening of this.openings) if (opening.until === undefined && opening.at <= at) opening.until = at
  }

  // spec: spec/architecture.md#hub-session-openturn
  private openingFor(at: number): Opening | undefined {
    return this.openings.filter(({at: start, until}) => start <= at && (until === undefined || at < until)).at(-1)
  }

  // spec: spec/architecture.md#hub-session-openturn
  private takeOpening(at: number): Opening | undefined {
    const opening = this.openingFor(at)
    if (opening !== undefined) this.openings.splice(this.openings.indexOf(opening), 1)
    return opening
  }

  // spec: spec/architecture.md#hub-session-openturn
  private closeOpenings(closes: (opening: Opening) => boolean): void {
    const closed = this.openings.filter(closes)
    this.openings = this.openings.filter(opening => !closed.includes(opening))
    for (const {item} of closed) void this.finalize(item, stoppedLine, textLines)
  }

  // spec: spec/architecture.md#hub-session-text
  private text(batch: TextBatch, at: number): void {
    const answeredAt = this.answeredAt
    this.showSteps(at)
    void this.queueLive(() => this.addBatch(batch, at, answeredAt))
  }

  // spec: spec/architecture.md#hub-session-text
  private queueLive<R>(work: () => Promise<R>): Promise<R | undefined> {
    const done = this.liveOrder.then(work)
    this.liveOrder = done.then(
      () => undefined,
      error => logError(`live posts of session ${this.number}`, error),
    )
    return done.catch(() => undefined)
  }

  // spec: spec/architecture.md#hub-session-text
  private async addBatch({message, index, final, delta}: TextBatch, at: number, answeredAt: number): Promise<void> {
    if (this.endedTexts.has(message)) return
    const known = this.texts.get(message)
    if (known === undefined && at < answeredAt) return keepLast(this.endedTexts, message)
    if (known === undefined) await this.endComplete()
    const text = known ?? {id: message, at, batches: [], next: 0, done: "", part: "", sent: "", sentAt: 0}
    this.texts.set(message, text)
    text.batches[index] = delta
    if (final) text.last = index
    while (text.batches[text.next] !== undefined) text.part += text.batches[text.next++]
    if (text.last !== undefined && text.next > text.last) await this.completeText(text)
    else await this.showText(text)
  }

  // spec: spec/architecture.md#hub-session-text
  private async completeText(text: LiveText): Promise<void> {
    await this.showText(text)
    if (this.texts.get(text.id) !== text) return
    if (text.item === undefined) return this.endText(text, text.part)
    clearTimeout(text.timer)
    await this.updateText(text, text.part, true)
    if (this.texts.get(text.id) !== text) return
    text.complete = true
    text.timer = setTimeout(() => void this.queueLive(async () => (this.texts.get(text.id) === text ? this.endText(text, text.part) : undefined)), textEndMs).unref()
  }

  // spec: spec/architecture.md#hub-session-text
  private async endComplete(): Promise<void> {
    for (const text of [...this.texts.values()]) if (text.complete === true) await this.endText(text, text.part)
  }

  // spec: spec/architecture.md#hub-session-text
  private async showText(text: LiveText): Promise<void> {
    const parts = textParts(text.part)
    if (parts.length > 1) {
      text.part = parts.pop()!
      await this.endPart(text, parts)
      text.done += parts.join("")
      text.item = undefined
      if (!this.texts.has(text.id)) return
    }
    if (text.item === undefined && text.part.trim() !== "") {
      text.liveAt = this.openingFor(text.at)?.sentAt ?? Date.now()
      text.item = this.startLine(text.part, text.at, textLines, true, () => this.refuseText(text))
      this.watchLive()
      text.sent = text.part
      text.sentAt = Date.now()
      if ((await text.item) === undefined) this.dropText(text)
    } else if (text.item !== undefined && text.timer === undefined && text.part !== text.sent) {
      text.timer = setTimeout(() => void this.queueLive(() => this.updateText(text, text.part, true)), Math.max(0, text.sentAt + textUpdateMs - Date.now())).unref()
    }
  }

  // spec: spec/architecture.md#hub-session-text
  private async updateText(text: LiveText, value: string, live: boolean, priority?: number): Promise<boolean> {
    text.timer = undefined
    if (live && this.texts.get(text.id) !== text) return false
    const itemId = await text.item
    if (itemId === undefined) return false
    if (live && value === text.sent) return true
    try {
      await this.updateItem(itemId, value, live, priority)
      text.sent = value
      text.sentAt = Date.now()
      return true
    } catch (error) {
      if (refusedFeature(error) === undefined) {
        logError(`texts of session ${this.number}`, error)
        return false
      }
      this.refuseText(text)
      await this.refused(error, textLines)
      await this.updateItem(itemId, text.sent, false).catch(failure => logError(`texts of session ${this.number}`, failure))
      return false
    }
  }

  // spec: spec/architecture.md#hub-session-text
  private async endPart(text: LiveText, [first, ...rest]: string[], alert = false): Promise<void> {
    clearTimeout(text.timer)
    const priority = alert && rest.length === 0 ? 1 : -1
    const shown = text.item === undefined ? await this.postPart(text, first, priority) : await this.updateText(text, first, false, priority)
    if (shown && rest.length > 0) {
      await this.post(rest.map((part, i) => ({text: part, priority: alert && i === rest.length - 1 ? 1 : -1}))).catch(async error => {
        if (await this.refused(error, textLines)) this.refuseText(text)
      })
    }
  }

  // spec: spec/architecture.md#hub-session-text
  private async postPart(text: LiveText, value: string, priority: number): Promise<boolean> {
    if (value.trim() === "") return false
    text.item = this.startLine(value, text.at, textLines, false, () => this.refuseText(text), priority)
    return (await text.item) !== undefined
  }

  // spec: spec/architecture.md#hub-session-text
  private async endText(text: LiveText, value: string, line?: string): Promise<void> {
    this.dropText(text)
    text.part = value
    await this.endPart(text, withLine(textParts(value), line), line !== undefined)
    if (text.refused !== true && (await text.item) !== undefined) this.keepRecent(text)
  }

  // spec: spec/architecture.md#hub-session-text
  private refuseText(text: LiveText): void {
    this.dropText(text)
    if (text.refused !== true) this.keepRecent(text)
    text.refused = true
  }

  // spec: spec/architecture.md#hub-session-text
  private keepRecent(text: LiveText): void {
    if (this.recentTexts.push(text) > maxRecentTexts) this.recentTexts.shift()
  }

  // spec: spec/architecture.md#hub-session-text
  private dropText(text: LiveText): void {
    clearTimeout(text.timer)
    text.timer = undefined
    this.texts.delete(text.id)
    keepLast(this.endedTexts, text.id)
  }

  // spec: spec/architecture.md#hub-session-text
  private endTexts(before: number, answer?: string, started = -Infinity, line?: string): Promise<boolean> {
    return this.queueLive(async () => {
      const streamed = answer !== undefined && (await this.claim(answer, before, started, line))
      for (const text of [...this.texts.values()]) if (text.at < before) await this.endText(text, text.part)
      return streamed
    }).then(streamed => streamed === true)
  }

  // spec: spec/architecture.md#hub-session-text
  private async claim(answer: string, before: number, started: number, line?: string): Promise<boolean> {
    const texts = [...this.texts.values(), ...this.recentTexts].filter(({at}) => at < before && at > started)
    const newest = texts.reduce<LiveText | undefined>((found, text) => (found === undefined || text.at > found.at ? text : found), undefined)
    const full = newest === undefined ? "" : (newest.done + newest.part).trim()
    if (newest === undefined || full === "" || !answer.trim().startsWith(full)) return false
    if (newest.refused) return true
    const rest = answer.trim().slice(newest.done.trimStart().length)
    if (this.texts.has(newest.id)) await this.endText(newest, rest, line)
    else if (line !== undefined || rest !== newest.part.trim()) await this.endPart(newest, withLine(textParts(rest), line), line !== undefined)
    return true
  }

  // spec: spec/architecture.md#hub-session-text
  private updateItem(itemId: number, text: string, live: boolean, priority = -1, asNew = false): Promise<T.ChatItem> {
    return this.hub.chat.apiUpdateChatItem(T.ChatType.Group, this.control.groupId, itemId, {type: "text", text}, live, priority, asNew)
  }

  // spec: spec/architecture.md#hub-session-step
  private async endStep(id: string, {at, item, timer}: LiveStep, text: string): Promise<void> {
    clearTimeout(timer)
    this.steps.delete(id)
    this.watchLive()
    if (item === undefined) await this.queueLive(() => this.startLine(text, at, stepLines, false))
    else await this.finalize(item, text, stepLines)
  }

  // spec: spec/architecture.md#hub-session-step
  private finalize(item: Promise<number | undefined>, text: string, {log}: LineKind, priority?: number): Promise<void> {
    const updated = item
      .then(itemId => (itemId === undefined ? undefined : this.updateItem(itemId, text, false, priority)))
      .then(() => undefined, error => logError(`${log} of session ${this.number}`, error))
    this.finalizing = Promise.all([this.finalizing, updated]).then(() => undefined)
    return updated
  }

  // spec: spec/architecture.md#hub-session-step
  private expireLive(): void {
    const before = Date.now() - liveLineMs
    for (const [id, step] of this.steps) {
      if (step.sentAt <= before) this.endStep(id, step, step.text)
    }
    this.closeOpenings(({sentAt}) => sentAt <= before)
    void this.queueLive(async () => {
      for (const text of [...this.texts.values()]) if (text.liveAt !== undefined && text.liveAt <= before) await this.endText(text, text.part)
      this.watchLive()
    })
  }

  // spec: spec/architecture.md#hub-session-step
  private watchLive(): void {
    if (this.steps.size > 0 || this.texts.size > 0 || this.openings.length > 0) {
      this.expiry ??= setInterval(() => this.expireLive(), stepCheckMs).unref()
    } else {
      clearInterval(this.expiry)
      this.expiry = undefined
    }
  }

  // spec: spec/architecture.md#hub-session-step
  private remember(id: string): void {
    keepLast(this.finished, id)
  }

  // spec: spec/architecture.md#hub-session-deliver
  private async postRefusal(error: unknown, subject: string, refusal: (feature: string) => string, quotedItemId?: number, itemId?: number, line?: string): Promise<void> {
    const feature = refusedFeature(error)
    if (feature === undefined) throw error
    const text = `${subject}: ${refusal(feature)}${line === undefined ? "" : `\n${line}`}`
    await (itemId === undefined ? this.post([{text, ...(line === undefined ? {} : {priority: 1})}], quotedItemId) : this.updateItem(itemId, text, false, line === undefined ? 0 : 1))
  }

  // spec: spec/architecture.md#hub-session-deliver
  private post(parts: Part[], quotedItemId?: number, live = false): Promise<T.AChatItem[]> {
    const send = (quote?: number) => this.hub.chat.apiSendMessages([T.ChatType.Group, this.control.groupId], parts.map((part, i) => message(part, i === 0 ? quote : undefined)), live)
    return send(quotedItemId).catch(error => {
      if (quotedItemId === undefined || !isRefusedQuote(error)) throw error
      return send()
    })
  }

  // spec: spec/architecture.md#hub-session-deliver
  private pushedIn(prompt: string): {text: string; item: T.ChatItem; at: number}[] {
    const recent = Date.now() - promptEcho
    const tags = [...prompt.matchAll(channelPrompt)].map(([, item, content]) => ({item: Number(item), content: content.trim()}))
    const tagged: number[] = []
    for (const {item, content} of tags) {
      const i = this.pushed.findIndex((entry, j) => !tagged.includes(j) && item === entry.item.meta.itemId && content === entry.text.trim())
      if (i >= 0) tagged.push(i)
    }
    return this.pushed.filter((entry, i) => (entry.text === prompt && entry.at > recent) || tagged.includes(i))
  }

  // spec: spec/architecture.md#hub-session-queue
  private queue(work: () => Promise<unknown>): void {
    this.delivery = this.delivery.then(work).catch(error => logError(`prompt of session ${this.number}`, error))
  }

  // spec: spec/architecture.md#hub-session-queue
  private refusesCommand(text: string, member: T.GroupMember): boolean {
    return (parseCommand(text) !== undefined || parseGoal(text) !== undefined) && !this.approves(member) && !this.isUser(member)
  }

  // spec: spec/architecture.md#hub-session-approves
  private approves(member: T.GroupMember): boolean {
    return sessionApproverRoles.includes(member.memberRole) && !this.isUser(member)
  }

  // spec: spec/architecture.md#hub-session-approves
  private isUser(member: T.GroupMember): boolean {
    return member.memberContactId !== undefined && member.memberContactId === this.hub.userContactId
  }

  // spec: spec/architecture.md#hub-session-approves
  private setMode(mode: Mode): void {
    this.actions.mode = mode
    this.saveData({...this.data, mode}).catch(error => logError(`session ${this.number}`, error))
  }

  // spec: spec/architecture.md#hub-session-approves
  private declineHost(declined: boolean): void {
    this.hostDeclined = declined
    this.store({hostDeclined: declined || undefined})
  }

  // spec: spec/architecture.md#hub-session-approves
  private store(fields: Partial<SessionFile>): void {
    const folder = sessionFolder(this.hub.root, this.id)
    const stored = readSessionFile(folder)
    if (stored !== undefined) writeSessionFile(folder, {...stored, ...fields})
  }

  // spec: spec/architecture.md#hub-session-approves
  private savePending(connId: number): void {
    const recent = Date.now() - pendingDays * 86_400_000
    const pending = [...(this.data.pending ?? []).filter(({at}) => at > recent), {connId, at: Date.now()}]
    this.saveData({...this.data, pending}).catch(error => logError(`session ${this.number}`, error))
  }

  private saveData(data: SessionGroupData): Promise<void> {
    this.data = data
    return this.control.saveData({[sessionKey]: storedData(data)})
  }
}

export class Hub implements SessionGroups {
  readonly main: MainGroup
  user?: User
  userContactId?: number
  promptsHeldUntil = 0
  machine = (): Machine | undefined => machineState(this.root)
  profileMs = profileEveryMs
  lastEditsMs = lastEditsWaitMs
  claudeCommand = ["claude"]
  signIn?: SignInRun
  private readonly sessions = new Map<number, Session>()
  stopped = false
  private controlEvents: Promise<void> = Promise.resolve()
  private listTimer?: NodeJS.Timeout
  private listing?: Promise<void>

  private constructor(
    readonly chat: api.ChatApi,
    readonly profile: T.User,
    readonly root: string,
    public expireHours: number,
    mainGroup: T.GroupInfo,
    mainName: string,
  ) {
    this.main = new MainGroup(chat, mainGroup, profile.userId, mainName, this)
  }

  // spec: spec/architecture.md#hub-hub-open
  static async open(root: string, config: Config, stored: StoredSession[]): Promise<Hub> {
    const core = await openCore(hubFolder(root), profileName, T.ChatPeerType.Agent)
    try {
      const {chat, user} = core
      const group = (await findMainGroup(chat, user.userId)) ?? (await createMainGroup(chat, user.userId, config.mainGroup))
      const hub = new Hub(chat, user, root, config.expireHours, group, config.mainGroup)
      await hub.main.load()
      await hub.main.start()
      hub.user = await User.open(root, chat, user).catch(error => (logError("User", error), undefined))
      hub.userContactId = (await userContact(chat, user.userId))?.contactId
      for (const {id, session} of stored) await hub.session(id, session)
      hub.promptsHeldUntil = Date.now() + attachWait
      await core.events(event => hub.onEvent(event))
      hub.listTimer = setInterval(() => hub.showSessions(), listCheckMs).unref()
      return hub
    } catch (error) {
      await core.chat.close().catch(() => undefined)
      throw error
    }
  }

  get mainGroup(): string {
    return this.main.displayName
  }

  // spec: spec/api.md#socket-protocol
  owner(): OwnerState {
    const {link} = this.main
    return {owners: this.main.owners().map(({memberProfile}) => memberProfile.displayName), ...(link === undefined ? {} : {link})}
  }

  // spec: spec/architecture.md#hub-hub-configure
  async configure(config: Config): Promise<void> {
    this.expireHours = config.expireHours
    for (const {actions} of this.sessions.values()) actions.expireHours = config.expireHours
    if (config.mainGroup !== this.main.displayName) await this.main.rename(config.mainGroup)
  }

  // spec: spec/api.md#socket-protocol
  async resetOwners(): Promise<ResetReply> {
    return {link: await this.main.replace()}
  }

  // spec: spec/architecture.md#hub-hub-session
  async session(id: string, stored: SessionFile): Promise<Session> {
    const opened = this.sessions.get(stored.number)
    if (opened !== undefined) {
      if (opened.displayName !== groupName(stored.number, stored.name)) await opened.rename(stored.name)
      return opened
    }
    const folder = sessionFolder(this.root, id)
    rmSync(join(folder, "files", "sent"), {recursive: true, force: true})
    const known = await this.storedGroup(stored)
    const group = known ?? (await this.createSessionGroup(stored))
    if (known === undefined) writeSessionFile(folder, {...(readSessionFile(folder) ?? stored), group: group.groupId})
    const session = new Session(this, id, stored, group, sessionDataOf(group.customData) ?? {session: stored.number})
    this.sessions.set(stored.number, session)
    await session.control.load()
    if (known === undefined) {
      for (const owner of this.main.owners()) await session.invite(owner, T.GroupMemberRole.Owner).catch(error => logError(`invitation to session ${stored.number}`, error))
    }
    return session
  }

  sessionId(number: number): string | undefined {
    return this.sessions.get(number)?.id
  }

  // spec: spec/api.md#list-of-sessions
  sessionsText(quote?: T.MsgContent): string {
    const sessions = [...this.sessions.values()].sort((a, b) => a.number - b.number)
    if (sessions.length === 0) return "No sessions."
    const lines = sessions.map(session => session.stateLine())
    const running = lines.filter(line => line !== undefined)
    const names = sessions.filter((_, i) => lines[i] === undefined).map(({displayName}) => displayName).reverse()
    const text = (shown: number): string => [...running, ...(names.length === 0 ? [] : [notRunningLine(names, shown)])].join("\n")
    const fits = (shown: number): boolean => fitsMessage({type: "text", text: text(shown)}, undefined, quote === undefined ? undefined : {content: quote})
    if (fits(names.length)) return text(names.length)
    let low = 0
    let high = names.length - 1
    while (low < high) {
      const middle = Math.ceil((low + high) / 2)
      if (fits(middle)) low = middle
      else high = middle - 1
    }
    return text(low)
  }

  // spec: spec/architecture.md#hub-hub-showsessions
  showSessions(): Promise<void> {
    this.listing ??= Promise.all([...this.sessions.values()].map(session => session.readRecord()))
      .then(() => {
        const sessions = [...this.sessions.values()].sort((a, b) => a.number - b.number)
        return this.main.showBoard(sessions.map(session => session.boardSession(sessions)))
      })
      .catch(error => logError("board of sessions", error))
      .finally(() => (this.listing = undefined))
    return this.listing
  }

  // spec: spec/api.md#main-group
  async join(member: T.GroupMember, number: number): Promise<string> {
    const session = this.sessions.get(number)
    if (session === undefined) return `No session ${number}. /sessions lists the sessions.`
    try {
      await session.invite(member, member.memberRole === T.GroupMemberRole.Owner ? T.GroupMemberRole.Owner : T.GroupMemberRole.Admin)
    } catch (error) {
      const chatError = chatErrorOf(error)
      if (chatError?.type === "error" && chatError.errorType.type === "groupDuplicateMember") return `You are a member of "${session.displayName}".`
      throw error
    }
    return `Sent you an invitation to "${session.displayName}".`
  }

  // spec: spec/architecture.md#hub-hub-sessionstext
  async inviteOwner(member: T.GroupMember): Promise<void> {
    for (const session of this.sessions.values()) {
      if (session.open) await session.invite(member, T.GroupMemberRole.Owner).catch(error => logError(`invitation to session ${session.number}`, error))
    }
  }

  expireDue(): void {
    for (const {actions} of this.sessions.values()) actions.expireDue()
  }

  // spec: spec/api.md#sign-in
  sharing(session: Session): number[] {
    return [...this.sessions.values()]
      .filter(other => other !== session && other.onLine !== undefined && other.configDir === session.configDir)
      .map(({number}) => number)
      .sort((a, b) => a - b)
  }

  // spec: spec/api.md#sign-in
  endSignIn(run: SignInRun, text: string, asNew: boolean): Promise<void> {
    if (this.signIn !== run) return Promise.resolve()
    this.signIn = undefined
    clearTimeout(run.timer)
    run.process.stop()
    return run.session.showSignInEnd(run, text, asNew)
  }

  // spec: spec/architecture.md#hub-hub-stop
  async stop(): Promise<Action[]> {
    this.stopped = true
    clearInterval(this.listTimer)
    const {signIn} = this
    if (signIn !== undefined) {
      const ended = this.endSignIn(signIn, signInTexts.stopped, true).catch(error => logError("sign-in", error))
      await withinTime(ended, this.lastEditsMs)
    }
    const sessions = [...this.sessions.values()]
    const stopped = await Promise.all(sessions.map(async ({actions}) => ({lost: actions.lost, cancelled: await actions.stop()})))
    await this.controlEvents
    await withinTime(Promise.resolve(this.listing).then(() => this.showSessions()), this.lastEditsMs)
    await waitForCancelledCards(stopped.flatMap(({lost, cancelled}) => (lost ? [] : cancelled)), cardsWait, new AbortController().signal)
    await withinTime(Promise.all(sessions.flatMap(session => [session.endLive(), session.endDescribing().catch(error => logError(`description of session ${session.number}`, error))])), this.lastEditsMs)
    for (const {tools} of sessions) tools.close()
    await this.user?.close()
    await this.chat.close()
    return stopped.flatMap(({cancelled}) => cancelled)
  }

  // spec: spec/architecture.md#hub-hub-storedgroup
  private async storedGroup({group, number}: SessionFile): Promise<T.GroupInfo | undefined> {
    if (group === undefined) return undefined
    const chat = await getChat(this.chat, `#${group}`, 0).catch(() => undefined)
    const groupInfo = chat?.chatInfo.type === "group" ? chat.chatInfo.groupInfo : undefined
    return sessionDataOf(groupInfo?.customData)?.session === number ? groupInfo : undefined
  }

  // spec: spec/api.md#session-group-profile
  private async createSessionGroup({number, name}: SessionFile): Promise<T.GroupInfo> {
    const displayName = groupName(number, name)
    const group = await createGroup(this.chat, this.profile.userId, {
      displayName,
      fullName: "",
      groupPreferences: {history: {enable: T.GroupFeatureEnabled.On}, directMessages: {enable: T.GroupFeatureEnabled.Off}, commands: sessionCommands},
      chatLayout: T.ChatLayout.Terminal,
    }, {[sessionKey]: {session: number}})
    const user = await userContact(this.chat, this.profile.userId)
    if (user !== undefined) await this.chat.apiAddMember(group.groupId, user.contactId, T.GroupMemberRole.Member).catch(error => logError(`User in session ${number}`, error))
    log(`Group "${displayName}" of session ${number} created.`)
    return group
  }

  // spec: spec/architecture.md#hub-hub-onevent
  private async onEvent(event: ChatEvent): Promise<void> {
    if (this.stopped) return
    this.expireDue()
    const sessions = [...this.sessions.values()]
    if (event.type === "newChatItems") {
      for (const ci of event.chatItems) {
        if (isGroupMessage(ci, this.main.groupId)) this.main.onMessage(ci)
        else sessions.find(({control}) => isGroupMessage(ci, control.groupId))?.onMessage(ci)
      }
    }
    if (event.type === "chatItemReaction") sessions.find(({control}) => isGroupMessage(event.reaction, control.groupId))?.onReaction(event)
    if (event.type === "chatItemUpdated") sessions.find(({control}) => isGroupMessage(event.chatItemUpdate, control.groupId))?.onUpdate(event.chatItemUpdate)
    const itemText = itemTextOf(event)
    if (itemText !== undefined) sessions.find(({control}) => isGroupMessage(itemText, control.groupId))?.onTextUpdate(itemText)
    if (event.type === "chatItemsDeleted") {
      for (const deletion of event.chatItemDeletions) sessions.find(({control}) => isGroupMessage(deletion.deletedChatItem, control.groupId))?.onDeleted(deletion)
    }
    const {file} = event.type === "rcvFileComplete" ? event.chatItem.chatItem : {}
    if (file !== undefined) sessions.forEach(session => session.fileDone(file.fileId))
    if (event.type === "rcvFileError") sessions.forEach(session => session.fileDone(event.rcvFileTransfer.fileId, errorText(event.agentError)))
    const connected = event.type === "contactConnected" ? {connId: event.contact.activeConn?.connId, chat: `@${event.contact.contactId}`} : event.type === "userJoinedGroup" ? {connId: event.hostMember.activeConn?.connId, chat: `#${event.groupInfo.groupId}`} : undefined
    if (connected?.connId !== undefined) sessions.forEach(session => session.claimPending(connected.connId!, connected.chat))
    for (const {tools} of sessions) tools.onEvent(event)
    if (event.type === "sndFileError") {
      const {chatItem_} = event
      const sending = chatItem_ === undefined ? undefined : sessions.find(({id, control}) => ownerOf(chatItem_.chatInfo) === id || isGroupMessage(chatItem_, control.groupId))
      sending?.control.fileNotSent(event)
    }
    if (isControlEvent(event, this.main.groupId)) {
      this.main.onEvent(event).catch(error => logError(`${event.type} in the Main group`, error))
      return
    }
    const session = sessions.find(({control}) => isControlEvent(event, control.groupId))
    if (session !== undefined) {
      this.controlEvents = this.controlEvents.then(() => session.control.onEvent(event)).then(() => session.sendTools()).then(() => session.announceRights(event)).then(() => session.askMode()).catch(error => logError(`${event.type} in the group of session ${session.number}`, error))
    }
  }
}

// spec: spec/api.md#waiting-lines
function failureLine({error, text, autoContinue, menu}: Failure, usage: string): string {
  const lifted = limitTexts.lifted(usage)
  const next = error === usageLimit
    ? autoContinue ? limitTexts.autoContinue(usage) : menu ? `${lifted}\n${limitTexts.menu}` : lifted
    : error === "authentication_failed" ? limitTexts.signIn : "Send a message here to try again."
  return `⛔ Claude Code stopped: ${text === "" ? error : text}\n${next}`
}

// spec: spec/api.md#waiting-lines
function usagePage(organizationType: string | undefined): string {
  return organizationType === "claude_team" || organizationType === "claude_enterprise" ? usagePages.organization : usagePages.personal
}

// spec: spec/api.md#session-groups
function sessionNotRunning(number: number): string {
  return `Session ${number} is not running.`
}

// spec: spec/api.md#sign-in
function numbersText(numbers: number[]): string {
  return numbers.length === 1 ? String(numbers[0]) : `${numbers.slice(0, -1).join(", ")} and ${numbers.at(-1)}`
}

// spec: spec/architecture.md#hub-session-ask
function decisionOf(action: Action): Decision {
  const by = action.decidedBy
  if (action.state === "rejected") {
    const refusal = action.tool === "question" ? `${by} declined to answer in the SimpleX group.` : action.tool === "plan" ? `${by} rejected the plan in the SimpleX group.` : `${by} rejected this in the SimpleX group.`
    return {behavior: "deny", message: refusal}
  }
  if (action.tool === "plan" && action.answer !== undefined && "reply" in action.answer) return {behavior: "deny", message: `Keep planning. ${by} wrote in the SimpleX group: ${action.answer.reply}`}
  if (action.tool !== "question" || action.answer === undefined) return {behavior: "allow"}
  const {answer} = action
  return {behavior: "allow", answers: Object.fromEntries(action.input.questions.map(({question}) => [question, "option" in answer ? answer.option : answer.reply]))}
}

// spec: spec/architecture.md#hub-notallowedforuser
function notAllowedForUser(feature: string): string {
  return `${feature} are not allowed for User in the group of this session; its owners can allow them in the group's preferences.`
}

// spec: spec/architecture.md#hub-session-onupdate
function bounded(known: Map<number, unknown> | Set<number>): void {
  for (const key of known.keys()) {
    if (known.size <= maxPrompted) return
    known.delete(key)
  }
}

function groupName(number: number, name: string): string {
  return validName(`${number} · ${name}`)
}

// spec: spec/architecture.md#hub-session-readrecord
async function recordStatus(path: string): Promise<RecordStatus | undefined> {
  const file = await open(path, constants.O_RDONLY | constants.O_NONBLOCK)
  try {
    if (!(await file.stat()).isFile()) return undefined
    const {status, statusUpdatedAt} = JSON.parse(await file.readFile("utf8")) as {status?: unknown; statusUpdatedAt?: unknown}
    return typeof status === "string" ? {status, ...(typeof statusUpdatedAt === "number" ? {since: statusUpdatedAt} : {})} : undefined
  } finally {
    await file.close()
  }
}

// spec: spec/architecture.md#hub-session-readrecord
function keepSinceAcrossDialog(previous: RecordStatus | undefined, read: RecordStatus | undefined): RecordStatus | undefined {
  if (previous === undefined || read === undefined) return read
  const dialog = (previous.status === "busy" && read.status === "waiting") || (previous.status === "waiting" && read.status === "busy")
  return dialog ? {...read, since: previous.since} : read
}

// spec: spec/architecture.md#hub-session-readrecord
async function withinTime(work: Promise<unknown>, ms: number): Promise<void> {
  let timer: NodeJS.Timeout | undefined
  await Promise.race([work, new Promise<void>(resolve => (timer = setTimeout(resolve, ms)))])
  clearTimeout(timer)
}

// spec: spec/architecture.md#hub-session-readrecord
function sessionLimit(claude: QuotaLimit | undefined, agents: (QuotaLimit | undefined)[], now: number, answerRequestAt: number): SessionLimit | undefined {
  if (claude !== undefined && claude.resetsAt > now) return {...claude, of: "claude"}
  const answered = (limit: QuotaLimit): boolean => limit.kind !== undefined && accountLimits.includes(limit.kind) && limit.at < answerRequestAt
  const limited = agents.filter((limit): limit is QuotaLimit => limit !== undefined && limit.resetsAt > now && !answered(limit))
  if (limited.length === 0) return undefined
  const earliest = limited.reduce((first, limit) => (limit.resetsAt < first.resetsAt ? limit : first))
  return {...earliest, of: "agents", count: limited.length}
}

// spec: spec/api.md#list-of-sessions
function limitText(limit: SessionLimit, organizationType: string | undefined): string {
  const of = limit.of === "agents" ? ` of ${limit.count} agent${limit.count === 1 ? "" : "s"}` : ""
  return `${limitName(limit.kind, organizationType)}${of} until ${utcMinutes(limit.resetsAt)}`
}

// spec: spec/api.md#list-of-sessions
function limitName(kind: string | undefined, organizationType: string | undefined): string {
  if (kind === "seven_day_sonnet" && (organizationType === "claude_pro" || organizationType === "claude_enterprise")) return "weekly limit"
  return (kind === undefined ? undefined : limitNames.get(kind)) ?? "usage limit"
}

// spec: spec/api.md#list-of-sessions
function notRunningLine(names: string[], shown: number): string {
  const rest = names.length - shown
  const older = rest === 0 ? [] : [`${rest} older session${rest === 1 ? "" : "s"}`]
  return `⚪ Not running: ${[...names.slice(0, shown), ...older].join(", ")}`
}

// spec: spec/architecture.md#hub-textparts
function textParts(text: string, quote?: Parameters<typeof fitsMessage>[2], mark = ""): string[] {
  const chars = [...text]
  const parts: string[] = []
  let start = 0
  do {
    const fits = (end: number): boolean => fitsMessage({type: "text", text: mark + chars.slice(start, end).join("")}, undefined, parts.length === 0 ? quote : undefined)
    let low = start + 1
    let high = Math.min(chars.length, start + maxMessageLength)
    while (low < high) {
      const middle = Math.ceil((low + high) / 2)
      if (fits(middle)) low = middle
      else high = middle - 1
    }
    parts.push(chars.slice(start, low).join(""))
    start = low
  } while (start < chars.length)
  return parts
}

function message({text, priority}: Part, quotedItemId?: number): T.ComposedMessage {
  return {msgContent: {type: "text", text}, quotedItemId, mentions: {}, priority}
}

// spec: spec/architecture.md#hub-quoteof
function quoteOf(quoted: T.ChatItem | undefined, text: string): Parameters<typeof fitsMessage>[2] {
  const quote = quoted?.content.type === "rcvMsgContent" || quoted?.content.type === "sndMsgContent" ? {content: quoted.content.msgContent, fileName: quoted.file?.fileName} : undefined
  return quote !== undefined && fitsMessage({type: "text", text: [...text].slice(0, 1).join("")}, undefined, quote) ? quote : undefined
}

// spec: spec/architecture.md#hub-quoteof
function endLine(figures: string | undefined, {week}: Limits, machine: Machine | undefined): string {
  return small([`Done${figures === undefined ? "" : ` in ${figures}`}`, ...weekParts(week, Date.now() / 1_000), ...machineParts(machine)].join(" · "))
}

// spec: spec/architecture.md#hub-quoteof
function withoutEndLine(content: T.MsgContent, chatDir: T.CIDirection | undefined): T.MsgContent {
  return chatDir?.type === "groupSnd" ? {...content, text: content.text.replace(/\n!- Done(?: [^\n!]*)?!$/, "")} : content
}

// spec: spec/architecture.md#hub-quoteof
function withLine(parts: string[], line: string | undefined, quote?: Parameters<typeof fitsMessage>[2]): string[] {
  if (line === undefined) return parts
  const last = parts.at(-1)?.trimEnd() ?? ""
  const joined = last === "" ? line : `${last}\n${line}`
  if (textParts(joined, parts.length <= 1 ? quote : undefined).length === 1) return [...parts.slice(0, -1), joined]
  const chars = [...last]
  const keep = chars.length - [...line].length - 1
  return [...parts.slice(0, -1), chars.slice(0, keep).join(""), `${chars.slice(keep).join("")}\n${line}`]
}

// spec: spec/architecture.md#hub-quoteof
function keepLast(ids: Set<string>, id: string): void {
  ids.add(id)
  const [oldest] = ids
  if (ids.size > maxFinished) ids.delete(oldest)
}

// spec: spec/architecture.md#hub-isrefusedquote
function isRefusedQuote(error: unknown): boolean {
  const chatError = chatErrorOf(error)
  return chatError?.type === "errorStore" && (chatError.storeError.type === "invalidQuote" || chatError.storeError.type === "chatItemNotFound" || chatError.storeError.type === "largeMsg")
}

// spec: spec/architecture.md#hub-goal
function sessionDataOf(customData: object | undefined): SessionGroupData | undefined {
  const data = (customData as {[sessionKey]?: Omit<SessionGroupData, "goal"> & {goal?: unknown}} | undefined)?.[sessionKey]
  if (data === undefined) return undefined
  const {goal, ...rest} = data
  const parsed = goalOf(goal)
  return parsed === undefined ? rest : {...rest, goal: parsed}
}

// spec: spec/architecture.md#hub-goal
function storedData({goal, ...data}: SessionGroupData): SessionGroupData {
  if (goal?.state !== "active") return goal === undefined ? data : {...data, goal}
  const {reminder: _, ...stored} = goal
  return {...data, goal: stored}
}

// spec: spec/architecture.md#hub-goal
function goalOf(value: unknown): Goal | undefined {
  const {text, item, from, at, turns, state, resend, answersWithoutTools, report, endedAt} = (value ?? {}) as {[field: string]: unknown}
  if (typeof text !== "string" || typeof item !== "number" || typeof from !== "string" || typeof at !== "number" || typeof turns !== "number") return undefined
  const fields = {text, item, from, at, turns, ...(isReport(report) ? {report} : {})}
  if (state === "active" && typeof resend === "boolean" && typeof answersWithoutTools === "number" && answersWithoutTools >= 0 && answersWithoutTools < maxAnswersWithoutTools) return {...fields, state, resend, answersWithoutTools}
  if ((state === "blocked" || state === "paused") && typeof resend === "boolean") return {...fields, state, resend}
  if ((state === "completed" || state === "failed") && typeof endedAt === "number") return {text, item, from, at, turns, state, endedAt}
  return undefined
}

// spec: spec/architecture.md#hub-goal
function isReport(value: unknown): value is GoalReport {
  const {status, reason} = (value ?? {}) as {status?: unknown; reason?: unknown}
  return (status === "completed" || status === "blocked" || status === "failed") && (reason === undefined || typeof reason === "string")
}

// spec: spec/architecture.md#hub-session-withdraw
function deletedBySender({deletedChatItem: {chatItem}, toChatItem}: T.ChatItemDeletion): T.GroupMember | undefined {
  const {chatDir} = chatItem
  if (chatDir.type !== "groupRcv") return undefined
  const mark = toChatItem?.chatItem.meta.itemDeleted
  const bySender = mark === undefined || mark.type === "deleted" || (mark.type === "moderated" && mark.byGroupMember.groupMemberId === chatDir.groupMember.groupMemberId)
  return bySender ? chatDir.groupMember : undefined
}

// spec: spec/architecture.md#hub-session-goal
function resumable(goal: Goal | undefined): goal is Goal & {state: "blocked" | "paused"} {
  return goal?.state === "blocked" || goal?.state === "paused"
}

// spec: spec/architecture.md#hub-session-goal
function ended(goal: Goal): goal is Goal & {state: "completed" | "failed"} {
  return goal.state === "completed" || goal.state === "failed"
}

// spec: spec/api.md#goals
function goalStatus(goal: Goal, now: number): string {
  const end = ended(goal) ? goal.endedAt : now
  return `goal ${goal.state} · ${duration(end - goal.at)} · ${goal.turns} turn${goal.turns === 1 ? "" : "s"}`
}

// spec: spec/api.md#goals
function reportLine({status, reason = ""}: GoalReport): string {
  const why = oneLine(reason).trim()
  return why === "" ? `goal ${status}` : `goal ${status}: ${why}`
}

// spec: spec/api.md#goals
function reminderPrompt(goal: Goal & {state: "active"}, prompt: string): string {
  return [quoteLine({text: `/goal ${goal.text}`}), prompt, ...(goal.resend ? ["The goal:", goal.text] : [])].join("\n")
}
