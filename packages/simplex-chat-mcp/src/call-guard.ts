import {existsSync, lstatSync, realpathSync, statSync} from "fs"
import {homedir} from "os"
import {basename, dirname, extname, join, parse, relative, resolve, sep} from "path"

type Fields = {[field: string]: unknown}

// spec: spec/architecture.md#call-guard-rule
export interface Rule {
  permission: string
  pattern: string
  action: "allow" | "ask" | "deny"
}

// spec: spec/architecture.md#call-guard-rule
type Rules = () => Promise<Rule[]>

// spec: spec/architecture.md#call-guard
export interface Project {
  directory: string
  worktree: string
}

// spec: spec/architecture.md#call-guard
export interface Sessions {
  rules(sessionID: string, agent: string | undefined): Promise<Rule[]>
  parent(sessionID: string): Promise<string | undefined>
  agents(): Promise<string[]>
}

// spec: spec/architecture.md#call-guard
export interface Call {
  tool: string
  sessionID: string
  callID: string
  agent?: string
  nested?: boolean
}

// spec: spec/architecture.md#call-guard-tools
export interface Tools {
  fields: {[tool: string]: PathField[]}
  refused: {[tool: string]: string}
  shell: string
  patch: string
  patchLines(patch: string): string[]
  leftToShell(tool: string, given: string): boolean
  namesEnvironment(given: string): boolean
  paths(project: Project, given: string): string[]
  resource(project: Project, path: string): string
  ignoresCase(permission: string): boolean
  instructions(project: Project, path: string): string[]
}

// spec: spec/architecture.md#call-guard-tools
interface PathField {
  field: string
  permission?: string
  extensions?: string[]
  urls?: true
}

// spec: spec/architecture.md#call-guard-calls
type KnownCall = LiveCall | {state: "over"}

// spec: spec/architecture.md#call-guard-calls
type LiveCall = {state: "open" | "asked" | "approved"; tool: string; input: Fields; agent: string | undefined; nested: boolean; at: number}

// spec: spec/architecture.md#call-guard-whole
export interface Evaluation {
  sessionID: string
  agent?: string
  action: string
  resources: readonly string[]
  metadata?: Fields
  source?: {id: string}
  effect: Rule["action"]
}

// spec: spec/architecture.md#call-guard-whole
export interface WholeCommand {
  command: string
  savable: boolean
}

// spec: spec/architecture.md#call-guard-whole
type CommandCheck = "rules" | "whole" | "denied"

// spec: spec/architecture.md#call-guard-calls
export interface PermissionRequest {
  id: string
  sessionID: string
  permission: string
  patterns: string[]
  always: string[]
  tool?: {callID: string}
}

// spec: spec/architecture.md#call-guard-link
interface Folder {
  shown: string
  real: string
}

// spec: spec/architecture.md#call-guard-plainsteps
export interface Step {
  forms: string[]
  folder?: string
}

// spec: spec/architecture.md#call-guard-tools
export const opencode1Tools: Tools = {
  fields: {bash: [{field: "workdir"}], read: [{field: "filePath", permission: "read"}], edit: [{field: "filePath", permission: "edit"}], write: [{field: "filePath", permission: "edit"}], lsp: [{field: "filePath"}], glob: [{field: "path"}], grep: [{field: "path"}]},
  refused: {},
  shell: "bash",
  patch: "apply_patch",
  patchLines: patch => patch.split("\n"),
  leftToShell: (tool, given) => process.platform === "win32" && tool === "bash" && given.startsWith("/"),
  namesEnvironment: () => false,
  paths: ({directory}, given) => [resolve(directory, given)],
  resource: ({worktree}, path) => relative(worktree, path),
  ignoresCase: () => false,
  instructions: ({directory}, path) => {
    const folders = isFolder(path) ? [] : foldersUp(dirname(path), folder => !folder.startsWith(directory) || folder === directory)
    return folders.flatMap(folder => firstFile(folder, ["AGENTS.md", "CLAUDE.md", "CONTEXT.md"], existsSync) ?? []).filter(file => realPath(file) !== file)
  },
}
// spec: spec/architecture.md#call-guard-tools
export const opencode2Tools: Tools = {
  fields: {
    shell: [{field: "workdir"}],
    read: [{field: "path", permission: "read"}],
    edit: [{field: "path", permission: "edit"}],
    write: [{field: "path", permission: "edit"}],
    glob: [{field: "path"}],
    grep: [{field: "path"}],
    generate_image: [{field: "path", permission: "edit", extensions: [".png", ".jpg", ".webp", ".gif"]}, {field: "images", permission: "read", urls: true}],
    generate_video: [{field: "path", permission: "edit"}, {field: "start", permission: "read", urls: true}, {field: "end", permission: "read", urls: true}, {field: "references", permission: "read", urls: true}],
    opencode_session_move: [{field: "directory"}],
  },
  refused: {cd: "This session's folder stays the project's. Set the folder of a command with its workdir."},
  shell: "shell",
  patch: "patch",
  patchLines: patch => patch.split("\n").map(line => line.trim()),
  leftToShell: () => false,
  namesEnvironment: given => /^(?:wrk_[^:/\\]+|[a-z][a-z0-9-]{1,62}):(?:[/~\\]|[A-Za-z]:[\\/])/.test(given),
  paths: ({directory}, given) => {
    const local = /^local:(?=\/|~)/.test(given) ? [given.slice("local:".length)] : []
    return [given, ...local].map(text => resolvePath(directory, windowsPath(text)))
  },
  resource: (project, path) => (isInternal(project, path) ? (relative(project.directory, path) || ".").replaceAll(sep, "/") : path.replaceAll(sep, "/")),
  ignoresCase: permission => process.platform === "darwin" && ["external_directory", "read", "edit"].includes(permission),
  instructions: (project, path) => {
    const real = realPath(path)
    const root = realPath(project.directory) ?? project.directory
    const folders = real === undefined || !isInternal(project, path) ? [] : foldersUp(isFolder(real) ? real : dirname(real), folder => contains(folder, root))
    return folders.flatMap(folder => firstFile(folder, ["AGENTS.md", "CLAUDE.md"], isFile) ?? []).filter(file => file !== real)
  },
}
// spec: spec/architecture.md#call-guard-link
const patchHeader = /^\*\*\* (Add File|Delete File|Update File|Move to):([\s\S]*)$/
// spec: spec/architecture.md#call-guard-link
const strictness = ["allow", "ask", "deny"]
// spec: spec/architecture.md#call-guard-references
const fileReference = /(?<![\w`])@(\.?[^\s`,.]*(?:\.[^\s`,.]+)*)/g
// spec: spec/architecture.md#call-guard-plainsteps
const keywords = /^(?:if|then|elif|else|fi|for|foreach|while|until|repeat|do|done|end|case|switch|esac|in|select|function|time|coproc|declare|typeset|integer|float|export|readonly|local|let|unset|unsetenv|eval|exec|source|\.|builtin|command|set|setenv|alias|trap|printf|test|read|mapfile|readarray|wait|getopts|enable|hash|compgen|complete|chdir|pushd|popd|push-location|set-location|sl)$/i
// spec: spec/architecture.md#call-guard-plainsteps
const posixWord = /(?!=)(?:[\w./:=,@%+^~*?-]|'[^'!‘-‟]*'|"[^"$`\\!‘-‟]*")+/.source
// spec: spec/architecture.md#call-guard-plainsteps
const windowsWord = /(?!=)(?:[\w./:=,@+~*?-]|\\(?!")|"(?:(?!["$`%\\])[\x20-\x7e])*")+/.source

// spec: spec/architecture.md#call-guard
export class CallGuard {
  private readonly calls = new Map<string, KnownCall>()
  private readonly requests = new Map<string, PermissionRequest>()
  private readonly answeredByRules = new Set<string>()
  private readonly ownTasks = new Set<string>()
  private readonly agents = new Map<string, string>()
  private readonly approved: Rule[] = []
  private readonly folders: Folder[]

  constructor(
    private readonly project: Project,
    private readonly sessions: Sessions,
    private readonly tools: Tools = opencode1Tools,
  ) {
    const {directory, worktree} = project
    this.folders = [directory, ...(worktree === "/" ? [] : [worktree])].map(shown => ({shown, real: realPath(shown) ?? shown}))
  }

  // spec: spec/architecture.md#call-guard-call
  async call({tool, sessionID, callID, agent = this.agents.get(sessionID), nested = false}: Call, args: Fields): Promise<void> {
    const refusal = own(this.tools.refused, tool)
    if (refusal !== undefined) throw new Error(refusal)
    this.begin(callKey(sessionID, callID), {state: "open", tool, input: args, agent, nested, at: Date.now()})
    const rules = this.rules(sessionID, agent)
    for (const {field, urls} of own(this.tools.fields, tool) ?? []) {
      const lexical = (given: unknown): unknown => (typeof given === "string" && given.split(/[\\/]/).includes("..") && !(urls === true && isUrl(given)) && !this.tools.leftToShell(tool, given) && !this.tools.namesEnvironment(given) ? this.tools.paths(this.project, given)[0] : given)
      const given = args[field]
      if (Array.isArray(given)) args[field] = given.map(lexical)
      else if (typeof given === "string") args[field] = lexical(given)
    }
    await this.check(rules, tool, args)
    if (this.ownTasks.has(callID)) return
    if (tool === "task" && typeof args.prompt === "string") args.prompt = await this.withoutReferences(rules, args.prompt)
    if (tool === "task" && typeof args.task_id === "string" && (await this.sessions.parent(args.task_id)) !== sessionID) delete args.task_id
  }

  // spec: spec/architecture.md#call-guard-call
  async recheck(sessionID: string, callID: string): Promise<void> {
    const call = this.calls.get(callKey(sessionID, callID))
    if (call !== undefined && call.state !== "over") await this.check(this.rules(sessionID, call.agent), call.tool, call.input)
  }

  // spec: spec/architecture.md#call-guard-call
  async recheckOpen(sessionID: string, callID: string): Promise<void> {
    await this.recheck(sessionID, callID)
    const nested = [...this.calls].filter(([key, call]) => key.startsWith(callKey(sessionID, "")) && call.state !== "over" && call.nested)
    for (const [key] of nested) await this.recheck(sessionID, key.slice(callKey(sessionID, "").length))
  }

  // spec: spec/architecture.md#call-guard-call
  private async check(rules: Rules, tool: string, args: Fields): Promise<void> {
    for (const {field, permission, extensions = [], urls} of own(this.tools.fields, tool) ?? []) {
      const values = [args[field]].flat().filter((value): value is string => typeof value === "string" && !(urls === true && isUrl(value)) && !this.tools.leftToShell(tool, value))
      for (const path of values.flatMap(value => this.tools.paths(this.project, value))) {
        const stem = path.slice(0, path.length - extname(path).length)
        for (const written of [path, ...extensions.map(extension => stem + extension)]) await this.checkLink(rules, written, permission)
        if (tool === "read") await this.checkInstructions(rules, path)
      }
    }
    if (tool === this.tools.patch && typeof args.patchText === "string") await this.checkPatch(rules, args.patchText)
  }

  // spec: spec/architecture.md#call-guard-rule
  private rules(sessionID: string, agent: string | undefined): Rules {
    let given: Promise<Rule[]> | undefined
    return async () => [...(await (given ??= this.sessions.rules(sessionID, agent))), ...this.approved]
  }

  // spec: spec/architecture.md#call-guard-link
  private async checkLink(rules: Rules, path: string, permission?: string): Promise<void> {
    const real = realPath(path)
    if (real === undefined) throw new Error(`${path} is a link without a target.`)
    const shown = this.inProject(real) ?? real
    if (shown === path || real === path || this.allows(await rules(), real, permission)) return
    throw new Error(`${path} is a link to ${shown}. Use that path.`)
  }

  // spec: spec/architecture.md#call-guard-link
  private inProject(real: string): string | undefined {
    const folder = this.folders.find(folder => contains(folder.real, real))
    return folder === undefined ? undefined : join(folder.shown, relative(folder.real, real))
  }

  // spec: spec/architecture.md#call-guard-link
  private allows(rules: Rule[], real: string, permission?: string): boolean {
    return this.reaches(rules, real) && (permission === undefined || this.action(rules, permission, this.inProject(real) ?? real) === "allow")
  }

  // spec: spec/architecture.md#call-guard-link
  private reaches(rules: Rule[], real: string): boolean {
    return this.inProject(real) !== undefined || evaluate(rules.flatMap(withRealFolder), "external_directory", join(isFolder(real) ? real : dirname(real), "*"), this.tools.ignoresCase("external_directory")) === "allow"
  }

  // spec: spec/architecture.md#call-guard-link
  private action(rules: Rule[], permission: string, path: string): Rule["action"] {
    return evaluate(rules, permission, this.tools.resource(this.project, path), this.tools.ignoresCase(permission))
  }

  // spec: spec/architecture.md#call-guard-link
  private isStricter(rules: Rule[], permission: string, path: string, than: string): boolean {
    return strictness.indexOf(this.action(rules, permission, path)) > strictness.indexOf(this.action(rules, permission, than))
  }

  // spec: spec/architecture.md#call-guard-link
  private async checkPatch(rules: Rules, patch: string): Promise<void> {
    let updated = ""
    for (const line of this.tools.patchLines(patch)) {
      const [, kind, name = ""] = patchHeader.exec(line) ?? []
      if (kind === undefined) continue
      for (const path of this.tools.paths(this.project, name.trim())) {
        await this.checkLink(rules, kind === "Delete File" ? dirname(path) : path, "edit")
        if (kind === "Update File") updated = path
        if (kind === "Move to" && this.isStricter(await rules(), "edit", path, updated)) throw new Error(`${path} needs an approval of its own. Add that file and delete the other one.`)
      }
    }
  }

  // spec: spec/architecture.md#call-guard-instructions
  private async checkInstructions(rules: Rules, path: string): Promise<void> {
    for (const file of this.tools.instructions(this.project, path)) {
      const real = realPath(file)
      if (real === undefined) continue
      const given = await rules()
      const shown = this.inProject(real) ?? real
      if (this.reaches(given, real) && !this.isStricter(given, "read", shown, file)) continue
      throw new Error(`${file}, the instructions beside this file, ${real === file ? "is out of the project" : `is a link to ${shown}`}. Read this file with a command.`)
    }
  }

  // spec: spec/architecture.md#call-guard-references
  private async withoutReferences(rules: Rules, prompt: string): Promise<string> {
    const refused = new Set<string>()
    for (const name of new Set([...prompt.matchAll(fileReference)].map(([, name]) => name))) if (name !== "" && !(await this.permitsReference(rules, name))) refused.add(name)
    return prompt.replace(fileReference, (reference, name: string) => (refused.has(name) ? `\`${reference.replace(/(?<![\w`])(?<!^)@/g, "`@")}` : reference))
  }

  // spec: spec/architecture.md#call-guard-references
  private async permitsReference(rules: Rules, name: string): Promise<boolean> {
    const path = name.startsWith("~/") ? join(homedir(), name.slice(2)) : resolve(this.project.worktree, name)
    if (!existsSync(path)) return allowsEvery(await rules(), "task") || !(await this.sessions.agents()).includes(name)
    if (!this.mayRead(await rules(), path)) return false
    return isFolder(path) || this.checkInstructions(rules, path).then(() => true, () => false)
  }

  // spec: spec/architecture.md#call-guard-references
  private mayRead(rules: Rule[], path: string): boolean {
    const real = realPath(path)
    return real !== undefined && this.action(rules, "read", path) === "allow" && this.allows(rules, real, "read")
  }

  // spec: spec/architecture.md#call-guard-calls
  async mayShow({sessionID, tool}: PermissionRequest, paths: string[]): Promise<boolean> {
    const call = this.calls.get(callKey(sessionID, tool?.callID ?? ""))
    const rules = await this.rules(sessionID, call === undefined || call.state === "over" ? this.agents.get(sessionID) : call.agent)()
    return paths.every(path => this.mayRead(rules, resolve(this.project.worktree, path)))
  }

  // spec: spec/architecture.md#call-guard-calls
  private begin(key: string, call: KnownCall): void {
    if ((this.calls.get(key)?.state ?? "over") !== "over") throw new Error("Another call has the ID of this one. Repeat it when that one has ended.")
    this.calls.set(key, call)
  }

  // spec: spec/architecture.md#call-guard-calls
  known(sessionID: string, callID: string): {tool: string; input: Fields} | undefined {
    const call = this.calls.get(callKey(sessionID, callID))
    return call === undefined || call.state === "over" ? undefined : call
  }

  // spec: spec/architecture.md#call-guard-calls
  isDirect(sessionID: string, callID: string): boolean {
    const call = this.calls.get(callKey(sessionID, callID))
    return call !== undefined && call.state !== "over" && !call.nested
  }

  // spec: spec/architecture.md#call-guard-references
  taskStarted(partID: string): void {
    this.ownTasks.add(partID)
  }

  // spec: spec/architecture.md#call-guard-references
  taskEnded(partID: string): void {
    this.ownTasks.delete(partID)
  }

  // spec: spec/architecture.md#call-guard-calls
  isPending(requestID: string): boolean {
    return this.requests.has(requestID)
  }

  // spec: spec/architecture.md#call-guard-calls
  message(sessionID: string, agent: string): void {
    this.agents.set(sessionID, agent)
  }

  // spec: spec/architecture.md#call-guard-calls
  asked({id, sessionID, permission, patterns, always, tool}: PermissionRequest): void {
    this.requests.set(id, {id, sessionID, permission, patterns, always, tool})
    const key = callKey(sessionID, tool?.callID ?? "")
    const call = this.calls.get(key)
    if (permission === this.tools.shell && call !== undefined && call.state !== "over") this.calls.set(key, {...call, state: "asked"})
  }

  // spec: spec/architecture.md#call-guard-calls
  replied({requestID, reply}: {requestID: string; reply: string}): void {
    const request = this.requests.get(requestID)
    this.requests.delete(requestID)
    if (request === undefined) return
    const {sessionID, permission, always, tool} = request
    const key = callKey(sessionID, tool?.callID ?? "")
    const call = this.calls.get(key)
    if (reply === "reject" && call !== undefined) this.end(key)
    if (reply !== "always") return
    if (this.answeredByRules.delete(requestID)) {
      if (call?.state === "asked") this.calls.set(key, {...call, state: "open"})
      return
    }
    this.approved.push(...always.map((pattern): Rule => ({permission, pattern, action: "allow"})))
    for (const [id, other] of this.requests) if (other.sessionID === sessionID && this.isApproved(other)) this.answeredByRules.add(id)
  }

  // spec: spec/architecture.md#call-guard-calls
  private isApproved({permission, patterns}: PermissionRequest): boolean {
    return patterns.every(pattern => evaluate(this.approved, permission, pattern) === "allow")
  }

  // spec: spec/architecture.md#call-guard-calls
  ended(sessionID: string, callID: string, at: number): void {
    const key = callKey(sessionID, callID)
    const call = this.calls.get(key)
    if (call !== undefined && call.state !== "over" && at >= call.at) this.end(key)
  }

  // spec: spec/architecture.md#call-guard-calls
  idle(sessionID: string): void {
    for (const key of this.calls.keys()) if (key.startsWith(callKey(sessionID, ""))) this.end(key)
    for (const [id, request] of this.requests) if (request.sessionID === sessionID) this.requests.delete(id)
  }

  private end(key: string): void {
    this.calls.set(key, {state: "over"})
  }

  // spec: spec/architecture.md#call-guard-command
  async command({sessionID, callID, cwd}: {sessionID?: string; callID?: string; cwd: string}, env: {[name: string]: string}): Promise<void> {
    if (sessionID === undefined || callID === undefined) return
    const key = callKey(sessionID, callID)
    const call = this.calls.get(key)
    if (call === undefined) return
    this.end(key)
    if (call.state === "asked") return
    const rules = call.state === "open" ? await this.sessions.rules(sessionID, call.agent) : []
    if (allowsByDefault(rules, "bash")) return
    if (call.state === "open" && this.isAllowed(rules, String(call.input.command), cwd)) {
      env.CDPATH = ""
      return
    }
    throw new Error(`This command needs an approval. ${this.wayToAsk(rules)}`)
  }

  // spec: spec/architecture.md#call-guard-command
  private wayToAsk(rules: Rule[]): string {
    if (evaluate(rules, "bash", "bash -c x") === "deny") return "Write it as plain steps."
    return "Pass it to a shell, such as bash -c '...'."
  }

  // spec: spec/architecture.md#call-guard-command
  private isAllowed(given: Rule[], command: string, cwd: string): boolean {
    return plainSteps(command)?.every(step => this.isAllowedStep(given, step, cwd)) ?? false
  }

  // spec: spec/architecture.md#call-guard-command
  private isAllowedStep(given: Rule[], {forms, folder}: Step, cwd: string): boolean {
    if (folder === undefined) {
      const rules = [...given, ...this.approved]
      return !mayMatchOthers(rules, "bash", forms[0]) && forms.every(form => evaluate(rules, "bash", form) === "allow")
    }
    const path = resolve(cwd, folder)
    return contains(cwd, path) && this.inProject(realPath(path) ?? "") !== undefined
  }

  // spec: spec/architecture.md#call-guard-whole
  async wholeCommand(sessionID: string, callID: string): Promise<WholeCommand | undefined> {
    const call = this.calls.get(callKey(sessionID, callID))
    return call?.state === "open" ? this.wholeOf(sessionID, call) : undefined
  }

  // spec: spec/architecture.md#call-guard-whole
  private async wholeOf(sessionID: string, call: LiveCall): Promise<WholeCommand | undefined> {
    if (call.tool !== this.tools.shell || typeof call.input.command !== "string") return undefined
    const {command, workdir} = call.input
    const rules = await this.sessions.rules(sessionID, call.agent)
    const check = this.commandCheck(rules, command, this.tools.paths(this.project, typeof workdir === "string" ? workdir : ".")[0])
    if (check === "denied") throw new Error("The rules deny this command.")
    return check === "whole" ? {command, savable: !/[*?\\]/.test(command) && evaluate(rules, this.tools.shell, command) !== "allow"} : undefined
  }

  // spec: spec/architecture.md#call-guard-whole
  private commandCheck(rules: Rule[], command: string, cwd: string): CommandCheck {
    const steps = plainSteps(command)
    if (steps?.some(({forms}) => forms.some(form => evaluate(rules, this.tools.shell, form) === "deny"))) return "denied"
    if (allowsEvery(rules, this.tools.shell)) return "rules"
    const isPlain = steps?.every(step => (step.folder !== undefined ? !process.env.CDPATH && this.isAllowedStep(rules, step, cwd) : new Set(step.forms.map(form => evaluate(rules, this.tools.shell, form))).size === 1 && !mayMatchOthers(rules, this.tools.shell, step.forms[0])))
    return isPlain === true ? "rules" : "whole"
  }

  // spec: spec/architecture.md#call-guard-whole
  approveWhole(sessionID: string, callID: string): void {
    const key = callKey(sessionID, callID)
    const call = this.calls.get(key)
    if (call?.state === "asked") this.calls.set(key, {...call, state: "approved"})
  }

  // spec: spec/architecture.md#call-guard-whole
  async evaluated({sessionID, agent, action, resources, metadata, source, effect}: Evaluation): Promise<Rule["action"]> {
    if (action !== this.tools.shell) return effect
    if (metadata?.unattended === true && typeof metadata.command === "string") {
      const rules = await this.sessions.rules(sessionID, agent)
      const check = this.commandCheck(rules, metadata.command, this.project.directory)
      return check === "denied" ? "deny" : check === "whole" && effect === "allow" ? "ask" : effect
    }
    if (source === undefined) return effect
    const call = this.calls.get(callKey(sessionID, source.id))
    if (call === undefined || call.state === "over" || effect === "deny") return effect
    if (call.state === "approved") return "allow"
    if (call.state === "asked") return resources.length === 1 && resources[0] === call.input.command && (await this.wholeOf(sessionID, call)) !== undefined ? "ask" : effect
    if (effect !== "allow" || (await this.wholeOf(sessionID, call)) === undefined) return effect
    return this.isConfigured(await this.sessions.rules(sessionID, call.agent), resources) ? "ask" : effect
  }

  // spec: spec/architecture.md#call-guard-whole
  private isConfigured(rules: Rule[], resources: readonly string[]): boolean {
    return resources.every(resource => evaluate(rules, this.tools.shell, resource) === "allow")
  }

  // spec: spec/architecture.md#call-guard-calls
  forget(sessionID: string, at: number): void {
    for (const [key, call] of this.calls) if (key.startsWith(callKey(sessionID, "")) && (call.state === "over" || call.at <= at)) this.calls.delete(key)
    for (const [id, request] of this.requests) if (request.sessionID === sessionID && !this.calls.has(callKey(sessionID, request.tool?.callID ?? ""))) this.requests.delete(id)
  }
}

function callKey(sessionID: string, callID: string): string {
  return `${sessionID} ${callID}`
}

// spec: spec/architecture.md#call-guard-plainsteps
export function plainSteps(command: string, platform: string = process.platform): Step[] | undefined {
  const isWindows = platform === "win32"
  const step = new RegExp(String.raw`(([\w./][\w./+-]*)((?:[ \t]+${isWindows ? windowsWord : posixWord})*)(?:[ \t]+2>&1|[ \t]+2?>[ \t]*/dev/null)*)[ \t]*(&&|\|\||[;|\n]|$)[ \t\n]*`, "y")
  const steps: Step[] = []
  let last = "&&"
  step.lastIndex = /^[ \t\n]*/.exec(command)![0].length
  while (step.lastIndex < command.length) {
    const [, text, name, words, end] = step.exec(command) ?? []
    if (text === undefined || keywords.test(name)) return undefined
    const unquoted = text.replace(/'([^']*)'|"([^"]*)"|[ \t]+/g, (_part, single?: string, double?: string) => single ?? double ?? " ")
    const forms = [text, unquoted, ...(isWindows ? [unquoted.replaceAll("\\", "")] : [])]
    const [, folder] = /^[ \t]+((?!\S*\.\.)[\w./@][\w./@+-]*)$/.exec(words) ?? []
    if (!/^cd$/i.test(name)) steps.push({forms})
    else if (steps.length === 0 && folder !== undefined && text === name + words) steps.push({forms, folder})
    else return undefined
    last = end
  }
  const leavesFolder = steps[0]?.folder !== undefined && steps.some(({forms}) => /(?<![\w.])\.\.(?![\w.])/.test(forms[1]))
  return leavesFolder || ["&&", "||", "|"].includes(last) ? undefined : steps
}

// spec: spec/architecture.md#call-guard-rule
export function evaluate(rules: Rule[], permission: string, pattern: string, ignoreCase = false): Rule["action"] {
  return rules.filter(rule => matches(permission, rule.permission) && matches(pattern, rule.pattern, ignoreCase)).at(-1)?.action ?? "ask"
}

// spec: spec/architecture.md#call-guard-rule
function allowsByDefault(rules: Rule[], permission: string): boolean {
  return fromDefault(rules, permission)[0]?.action === "allow"
}

// spec: spec/architecture.md#call-guard-command
function mayMatchOthers(rules: Rule[], shell: string, step: string): boolean {
  return /[*?]/.test(step) && rules.some(({permission, pattern, action}) => matches(shell, permission) && !/^\*+$/.test(pattern) && action !== "allow")
}

// spec: spec/architecture.md#call-guard-rule
function allowsEvery(rules: Rule[], permission: string): boolean {
  return allowsByDefault(rules, permission) && fromDefault(rules, permission).every(({action}) => action === "allow")
}

// spec: spec/architecture.md#call-guard-rule
function fromDefault(rules: Rule[], permission: string): Rule[] {
  const relevant = rules.filter(rule => matches(permission, rule.permission))
  const index = relevant.map(({pattern}) => /^\*+$/.test(pattern)).lastIndexOf(true)
  return index < 0 ? [] : relevant.slice(index)
}

// spec: spec/architecture.md#call-guard-rule
function matches(text: string, pattern: string, ignoreCase = false): boolean {
  const escaped = pattern.replaceAll("\\", "/").replace(/[.+^${}()|[\]]/g, "\\$&").replaceAll("*", ".*").replaceAll("?", ".")
  return new RegExp(`^${escaped.replace(/ \.\*$/, "( .*)?")}$`, process.platform === "win32" || ignoreCase ? "si" : "s").test(text.replaceAll("\\", "/"))
}

// spec: spec/architecture.md#call-guard-link
function isUrl(text: string): boolean {
  return /^https?:\/\//i.test(text)
}

// spec: spec/architecture.md#call-guard-tools
function resolvePath(directory: string, given: string): string {
  const isHome = given.startsWith("~/") || (process.platform === "win32" && given.startsWith("~\\"))
  return resolve(directory, given === "~" ? homedir() : isHome ? join(homedir(), given.slice(2)) : given)
}

// spec: spec/architecture.md#call-guard-tools
function windowsPath(given: string): string {
  if (process.platform !== "win32") return given
  const drive = (_match: string, letter: string): string => `${letter.toUpperCase()}:/`
  return given
    .replace(/^\/([a-zA-Z]):(?:[\\/]|$)/, drive)
    .replace(/^\/([a-zA-Z])(?:\/|$)/, drive)
    .replace(/^\/cygdrive\/([a-zA-Z])(?:\/|$)/, drive)
    .replace(/^\/mnt\/([a-zA-Z])(?:\/|$)/, drive)
}

// spec: spec/architecture.md#call-guard-tools
export function own<T>(table: {[key: string]: T}, key: string): T | undefined {
  return Object.hasOwn(table, key) ? table[key] : undefined
}

// spec: spec/architecture.md#call-guard-link
function withRealFolder(rule: Rule): Rule[] {
  const [, folder] = /^([^*?]+)[\\/]\*+$/.exec(rule.pattern) ?? []
  const real = folder === undefined || rule.permission !== "external_directory" ? undefined : realPath(folder)
  return real === undefined || real === folder ? [rule] : [rule, {...rule, pattern: join(real, "*")}]
}

// spec: spec/architecture.md#call-guard-link
function contains(folder: string, path: string): boolean {
  return path === folder || path.startsWith(folder.endsWith(sep) ? folder : folder + sep)
}

// spec: spec/architecture.md#call-guard-link
function isFolder(path: string): boolean {
  return statSync(path, {throwIfNoEntry: false})?.isDirectory() === true
}

// spec: spec/architecture.md#call-guard-link
function isEntry(path: string): boolean {
  try {
    return lstatSync(path, {throwIfNoEntry: false}) !== undefined
  } catch {
    return false
  }
}

// spec: spec/architecture.md#call-guard-tools
function isInternal({directory, worktree}: Project, path: string): boolean {
  return contains(directory, path) || (worktree !== parse(worktree).root && contains(worktree, path))
}

// spec: spec/architecture.md#call-guard-instructions
function foldersUp(start: string, isEnd: (folder: string) => boolean): string[] {
  const folders: string[] = []
  for (let folder = start; !isEnd(folder) && !folders.includes(folder); folder = dirname(folder)) folders.push(folder)
  return folders
}

// spec: spec/architecture.md#call-guard-instructions
function firstFile(folder: string, names: string[], isFound: (path: string) => boolean): string | undefined {
  return names.map(name => join(folder, name)).find(isFound)
}

// spec: spec/architecture.md#call-guard-instructions
function isFile(path: string): boolean {
  try {
    return statSync(path, {throwIfNoEntry: false})?.isFile() === true
  } catch {
    return false
  }
}

// spec: spec/architecture.md#call-guard-link
function realPath(path: string): string | undefined {
  try {
    return realpathSync(path)
  } catch {
    if (dirname(path) === path || isEntry(path)) return undefined
    const folder = realPath(dirname(path))
    return folder === undefined ? undefined : join(folder, basename(path))
  }
}
