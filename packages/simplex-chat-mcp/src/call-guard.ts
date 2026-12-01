import {existsSync, lstatSync, realpathSync, statSync} from "fs"
import {homedir} from "os"
import {basename, dirname, join, relative, resolve, sep} from "path"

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
}

// spec: spec/architecture.md#call-guard-calls
type KnownCall = {state: "open" | "asked"; tool: string; input: Fields; agent: string | undefined; at: number} | {state: "over"}

// spec: spec/architecture.md#call-guard-calls
export interface Request {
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

// spec: spec/architecture.md#call-guard-link
const pathArguments: {[tool: string]: {field: string; permission?: string}} = {bash: {field: "workdir"}, read: {field: "filePath", permission: "read"}, edit: {field: "filePath", permission: "edit"}, write: {field: "filePath", permission: "edit"}, lsp: {field: "filePath"}, glob: {field: "path"}, grep: {field: "path"}}
// spec: spec/architecture.md#call-guard-link
const patchHeader = /^\*\*\* (Add File|Delete File|Update File|Move to):([\s\S]*)$/
// spec: spec/architecture.md#call-guard-link
const strictness = ["allow", "ask", "deny"]
// spec: spec/architecture.md#call-guard-instructions
const instructionFiles = ["AGENTS.md", "CLAUDE.md", "CONTEXT.md"]
// spec: spec/architecture.md#call-guard-references
const fileReference = /(?<![\w`])@(\.?[^\s`,.]*(?:\.[^\s`,.]+)*)/g
// spec: spec/architecture.md#call-guard-command
const shells = /^(?:\S*[\\/])?(?:ba|da|z|k|fi|c|tc|a)?sh(?:\.exe)?(?: |$)|^(?:\S*[\\/])?(?:pwsh|powershell|cmd)(?:\.exe)?(?: |$)/i
// spec: spec/architecture.md#call-guard-plainsteps
const keywords = /^(?:if|then|elif|else|fi|for|foreach|while|until|repeat|do|done|end|case|switch|esac|in|select|function|time|coproc|declare|typeset|integer|float|export|readonly|local|let|unset|unsetenv|eval|exec|source|\.|builtin|command|set|setenv|alias|trap|printf|test|read|mapfile|readarray|wait|getopts|enable|hash|compgen|complete|chdir|pushd|popd|push-location|set-location|sl)$/i
// spec: spec/architecture.md#call-guard-plainsteps
const posixWord = /(?!=)(?:[\w./:=,@%+^~*?-]|'[^'!‘-‟]*'|"[^"$`\\!‘-‟]*")+/.source
// spec: spec/architecture.md#call-guard-plainsteps
const windowsWord = /(?!=)(?:[\w./:=,@+~*?-]|\\(?!")|"(?:(?!["$`%\\])[\x20-\x7e])*")+/.source

// spec: spec/architecture.md#call-guard
export class CallGuard {
  private readonly calls = new Map<string, KnownCall>()
  private readonly requests = new Map<string, Request>()
  private readonly agents = new Map<string, string>()
  private readonly approved: Rule[] = []
  private readonly folders: Folder[]

  constructor(
    private readonly project: Project,
    private readonly sessions: Sessions,
  ) {
    const {directory, worktree} = project
    this.folders = [directory, ...(worktree === "/" ? [] : [worktree])].map(shown => ({shown, real: realPath(shown) ?? shown}))
  }

  // spec: spec/architecture.md#call-guard-call
  async call({tool, sessionID, callID}: Call, args: Fields): Promise<void> {
    const agent = this.agents.get(sessionID)
    this.begin(callKey(sessionID, callID), {state: "open", tool, input: args, agent, at: Date.now()})
    const rules = this.rules(sessionID, agent)
    const {field = ""} = pathArguments[tool] ?? {}
    const given = args[field]
    if (typeof given === "string" && given.split(/[\\/]/).includes("..") && !isPosixPathOnWindows(given)) args[field] = resolve(this.project.directory, given)
    await this.check(rules, tool, args)
    if (tool === "task" && typeof args.prompt === "string") args.prompt = await this.withoutReferences(rules, args.prompt)
    if (tool === "task" && typeof args.task_id === "string" && (await this.sessions.parent(args.task_id)) !== sessionID) delete args.task_id
  }

  // spec: spec/architecture.md#call-guard-call
  async recheck(sessionID: string, callID: string): Promise<void> {
    const call = this.calls.get(callKey(sessionID, callID))
    if (call !== undefined && call.state !== "over") await this.check(this.rules(sessionID, call.agent), call.tool, call.input)
  }

  // spec: spec/architecture.md#call-guard-call
  private async check(rules: Rules, tool: string, args: Fields): Promise<void> {
    const {field = "", permission} = pathArguments[tool] ?? {}
    const given = args[field]
    if (typeof given === "string" && !isPosixPathOnWindows(given)) {
      const path = resolve(this.project.directory, given)
      await this.checkLink(rules, path, permission)
      if (tool === "read" && !isFolder(path)) await this.checkInstructions(rules, path)
    }
    if (tool === "apply_patch" && typeof args.patchText === "string") await this.checkPatch(rules, args.patchText)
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
    return this.inProject(real) !== undefined || evaluate(rules.flatMap(withRealFolder), "external_directory", join(isFolder(real) ? real : dirname(real), "*")) === "allow"
  }

  // spec: spec/architecture.md#call-guard-link
  private action(rules: Rule[], permission: string, path: string): Rule["action"] {
    return evaluate(rules, permission, relative(this.project.worktree, path))
  }

  // spec: spec/architecture.md#call-guard-link
  private isStricter(rules: Rule[], permission: string, path: string, than: string): boolean {
    return strictness.indexOf(this.action(rules, permission, path)) > strictness.indexOf(this.action(rules, permission, than))
  }

  // spec: spec/architecture.md#call-guard-link
  private async checkPatch(rules: Rules, patch: string): Promise<void> {
    let updated = ""
    for (const line of patch.split("\n")) {
      const [, kind, name = ""] = patchHeader.exec(line) ?? []
      const path = resolve(this.project.directory, name.trim())
      if (kind === undefined) continue
      await this.checkLink(rules, kind === "Delete File" ? dirname(path) : path, "edit")
      if (kind === "Update File") updated = path
      if (kind === "Move to" && this.isStricter(await rules(), "edit", path, updated)) throw new Error(`${path} needs an approval of its own. Add that file and delete the other one.`)
    }
  }

  // spec: spec/architecture.md#call-guard-instructions
  private async checkInstructions(rules: Rules, path: string): Promise<void> {
    const {directory} = this.project
    for (let folder = dirname(path); folder.startsWith(directory) && folder !== directory; folder = dirname(folder)) {
      const file = instructionFiles.map(name => join(folder, name)).find(existsSync)
      const real = file === undefined || file === path ? file : realPath(file)
      if (file === undefined || real === undefined || real === file) continue
      const given = await rules()
      const shown = this.inProject(real) ?? real
      if (!this.reaches(given, real) || this.isStricter(given, "read", shown, file)) throw new Error(`${file}, the instructions beside this file, is a link to ${shown}. Read this file with a command.`)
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
  async mayShow({sessionID, tool}: Request, paths: string[]): Promise<boolean> {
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
  input(sessionID: string, callID: string): Fields | undefined {
    const call = this.calls.get(callKey(sessionID, callID))
    return call === undefined || call.state === "over" ? undefined : call.input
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
  asked(request: Request): void {
    const {id, sessionID, permission, patterns, always, tool} = request
    this.requests.set(id, {id, sessionID, permission, patterns, always, tool})
    if (permission === "bash") this.mark(request, "asked")
  }

  // spec: spec/architecture.md#call-guard-calls
  replied({requestID, reply}: {requestID: string; reply: string}): void {
    const request = this.requests.get(requestID)
    this.requests.delete(requestID)
    if (request === undefined) return
    const {sessionID, permission, patterns, always, tool} = request
    if (reply === "reject" && tool !== undefined) this.end(callKey(sessionID, tool.callID))
    if (reply !== "always") return
    const isCovered = patterns.every(pattern => evaluate(this.approved, permission, pattern) === "allow")
    if (isCovered) this.mark(request, "open")
    else this.approved.push(...always.map((pattern): Rule => ({permission, pattern, action: "allow"})))
  }

  // spec: spec/architecture.md#call-guard-calls
  private mark({sessionID, tool}: Request, state: "open" | "asked"): void {
    const key = callKey(sessionID, tool?.callID ?? "")
    const call = this.calls.get(key)
    if (call !== undefined && call.state !== "over") this.calls.set(key, {...call, state})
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
  async command({sessionID, callID, cwd}: {sessionID?: string; callID?: string; cwd: string}): Promise<void> {
    if (sessionID === undefined || callID === undefined) return
    const key = callKey(sessionID, callID)
    const call = this.calls.get(key)
    if (call === undefined) return
    this.end(key)
    if (call.state === "asked") return
    const command = call.state === "open" ? String(call.input.command) : ""
    const given = call.state === "open" ? await this.sessions.rules(sessionID, call.agent) : []
    if (call.state === "open" && this.isAllowed(given, command, cwd)) return
    const isShell = plainSteps(command)?.some(({forms: [text]}) => shells.test(text)) ?? false
    throw new Error(isShell ? "This command needs an approval, for which opencode asks no more since a shell was always allowed in it. Ask the person to restart opencode, or write it as plain steps." : "This command needs an approval. Pass it to a shell, such as bash -c '...'.")
  }

  // spec: spec/architecture.md#call-guard-command
  private isAllowed(given: Rule[], command: string, cwd: string): boolean {
    if (allowsByDefault(given, "bash")) return true
    const steps = plainSteps(command)
    return steps !== undefined && steps.every(step => this.isAllowedStep(given, step, cwd))
  }

  // spec: spec/architecture.md#call-guard-command
  private isAllowedStep(given: Rule[], {forms, folder}: Step, cwd: string): boolean {
    if (folder === undefined) {
      const rules = forms.some(form => shells.test(form)) ? given : [...given, ...this.approved]
      return forms.every(form => evaluate(rules, "bash", form) === "allow")
    }
    const path = resolve(cwd, folder)
    return contains(cwd, path) && this.inProject(realPath(path) ?? "") !== undefined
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
export function evaluate(rules: Rule[], permission: string, pattern: string): Rule["action"] {
  return rules.filter(rule => matches(permission, rule.permission) && matches(pattern, rule.pattern)).at(-1)?.action ?? "ask"
}

// spec: spec/architecture.md#call-guard-rule
function allowsByDefault(rules: Rule[], permission: string): boolean {
  return fromDefault(rules, permission)[0]?.action === "allow"
}

// spec: spec/architecture.md#call-guard-rule
function allowsEvery(rules: Rule[], permission: string): boolean {
  return allowsByDefault(rules, permission) && fromDefault(rules, permission).every(({action}) => action === "allow")
}

// spec: spec/architecture.md#call-guard-rule
function fromDefault(rules: Rule[], permission: string): Rule[] {
  const own = rules.filter(rule => matches(permission, rule.permission))
  const index = own.map(({pattern}) => /^\*+$/.test(pattern)).lastIndexOf(true)
  return index < 0 ? [] : own.slice(index)
}

// spec: spec/architecture.md#call-guard-rule
function matches(text: string, pattern: string): boolean {
  const escaped = pattern.replaceAll("\\", "/").replace(/[.+^${}()|[\]]/g, "\\$&").replaceAll("*", ".*").replaceAll("?", ".")
  return new RegExp(`^${escaped.replace(/ \.\*$/, "( .*)?")}$`, process.platform === "win32" ? "si" : "s").test(text.replaceAll("\\", "/"))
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
function isPosixPathOnWindows(path: string): boolean {
  return process.platform === "win32" && path.startsWith("/")
}

// spec: spec/architecture.md#call-guard-link
function realPath(path: string): string | undefined {
  try {
    return realpathSync(path)
  } catch {
    if (dirname(path) === path || lstatSync(path, {throwIfNoEntry: false}) !== undefined) return undefined
    const folder = realPath(dirname(path))
    return folder === undefined ? undefined : join(folder, basename(path))
  }
}
