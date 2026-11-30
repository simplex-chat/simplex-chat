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

// spec: spec/architecture.md#call-guard
export interface Project {
  directory: string
  worktree: string
}

// spec: spec/architecture.md#call-guard
export interface Sessions {
  rules(sessionID: string): Promise<Rule[]>
  parent(sessionID: string): Promise<string | undefined>
  agents(): Promise<string[]>
}

// spec: spec/architecture.md#call-guard
export interface Call {
  tool: string
  sessionID: string
  callID: string
}

// spec: spec/architecture.md#call-guard-command
export interface Request {
  id: string
  sessionID: string
  permission: string
  patterns: string[]
  always: string[]
  tool?: {callID: string}
}

// spec: spec/architecture.md#call-guard-command
interface Command {
  text: string
  at: number
  asked: boolean
}

// spec: spec/architecture.md#call-guard-link
interface Folder {
  shown: string
  real: string
}

// spec: spec/architecture.md#call-guard-link
const pathArguments: {[tool: string]: {field: string; permission?: string}} = {bash: {field: "workdir"}, read: {field: "filePath", permission: "read"}, edit: {field: "filePath", permission: "edit"}, write: {field: "filePath", permission: "edit"}, lsp: {field: "filePath"}, glob: {field: "path"}, grep: {field: "path"}}
// spec: spec/architecture.md#call-guard-link
const patchHeader = /^\*\*\* (Add File|Delete File|Update File|Move to):([\s\S]*)$/
// spec: spec/architecture.md#call-guard-instructions
const instructionFiles = ["AGENTS.md", "CLAUDE.md", "CONTEXT.md"]
// spec: spec/architecture.md#call-guard-references
const fileReference = /(?<![\w`])@(\.?[^\s`,.]*(?:\.[^\s`,.]+)*)/g
// spec: spec/architecture.md#call-guard-plainsteps
const keywords = /^(?:if|then|elif|else|fi|for|foreach|while|until|repeat|do|done|end|case|switch|esac|in|select|function|time|coproc|declare|typeset|integer|float|export|readonly|local|let|unset|unsetenv|eval|exec|source|\.|builtin|command|set|setenv|alias|trap)$/i
// spec: spec/architecture.md#call-guard-plainsteps
const folderChange = /^(?:cd|chdir|pushd|popd|push-location|set-location)$/i
// spec: spec/architecture.md#call-guard-plainsteps
const posixWord = /(?!=)(?:[\w./:=,@%+^~*?-]|'[^'!]*'|"[^"$`\\!]*")+/.source
// spec: spec/architecture.md#call-guard-plainsteps
const windowsWord = /(?!=)(?:[\w./:=,@+~*?-]|\\(?!")|"(?:(?!["$`%\\])[\x20-\x7e])*")+/.source

// spec: spec/architecture.md#call-guard
export class CallGuard {
  private readonly commands = new Map<string, Command>()
  private readonly requests = new Map<string, Request>()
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
    const {field, permission} = pathArguments[tool] ?? {field: ""}
    const given = args[field]
    if (typeof given === "string") {
      const path = resolve(this.project.directory, given)
      if (given.split(/[\\/]/).includes("..")) args[field] = path
      await this.checkLink(sessionID, path, permission)
      if (tool === "read") await this.checkInstructions(sessionID, path)
    }
    if (tool === "bash" && typeof args.command === "string") this.start(callKey(sessionID, callID), args.command)
    if (tool === "apply_patch" && typeof args.patchText === "string") await this.checkPatch(sessionID, args.patchText)
    if (tool === "task" && typeof args.prompt === "string") args.prompt = await this.withoutReferences(sessionID, args.prompt)
    if (tool === "task" && typeof args.task_id === "string" && (await this.sessions.parent(args.task_id)) !== sessionID) delete args.task_id
  }

  // spec: spec/architecture.md#call-guard-rule
  private async rules(sessionID: string): Promise<Rule[]> {
    return [...(await this.sessions.rules(sessionID)), ...this.approved]
  }

  // spec: spec/architecture.md#call-guard-link
  private async checkLink(sessionID: string, path: string, permission?: string): Promise<void> {
    const real = realPath(path)
    if (real === undefined) throw new Error(`${path} is a link without a target.`)
    if (this.inProject(real) === path || real === path || (await this.allows(sessionID, real, permission))) return
    throw new Error(`${path} is a link to ${real}. Use that path.`)
  }

  // spec: spec/architecture.md#call-guard-link
  private inProject(real: string): string | undefined {
    const folder = this.folders.find(folder => contains(folder.real, real))
    return folder === undefined ? undefined : join(folder.shown, relative(folder.real, real))
  }

  // spec: spec/architecture.md#call-guard-link
  private async allows(sessionID: string, real: string, permission?: string): Promise<boolean> {
    const rules = await this.rules(sessionID)
    const shown = this.inProject(real)
    const place = statSync(real, {throwIfNoEntry: false})?.isDirectory() === true ? real : dirname(real)
    const isReached = shown !== undefined || evaluate(rules.flatMap(withRealFolder), "external_directory", join(place, "*")) === "allow"
    return isReached && (permission === undefined || evaluate(rules, permission, relative(this.project.worktree, shown ?? real)) === "allow")
  }

  // spec: spec/architecture.md#call-guard-link
  private async checkPatch(sessionID: string, patch: string): Promise<void> {
    for (const line of patch.split("\n")) {
      const [, kind, name = ""] = patchHeader.exec(line) ?? []
      const path = resolve(this.project.directory, name.trim())
      if (kind === "Delete File") await this.checkLink(sessionID, dirname(path), "edit")
      else if (kind !== undefined) await this.checkLink(sessionID, path, "edit")
    }
  }

  // spec: spec/architecture.md#call-guard-instructions
  private async checkInstructions(sessionID: string, path: string): Promise<void> {
    const {directory} = this.project
    for (let folder = dirname(path); folder.startsWith(directory) && folder !== directory; folder = dirname(folder)) {
      for (const file of instructionFiles.map(name => join(folder, name))) if (existsSync(file)) await this.checkLink(sessionID, file, "read")
    }
  }

  // spec: spec/architecture.md#call-guard-references
  private async withoutReferences(sessionID: string, prompt: string): Promise<string> {
    const names = new Set([...prompt.matchAll(fileReference)].map(([, name]) => name))
    const refused = new Set<string>()
    for (const name of names) if (name !== "" && !(await this.permitsReference(sessionID, name))) refused.add(name)
    const next = prompt.replace(fileReference, (reference, name: string) => (refused.has(name) ? `\`${reference}` : reference))
    return next === prompt ? prompt : this.withoutReferences(sessionID, next)
  }

  // spec: spec/architecture.md#call-guard-references
  private async permitsReference(sessionID: string, name: string): Promise<boolean> {
    const {worktree} = this.project
    const path = name.startsWith("~/") ? join(homedir(), name.slice(2)) : resolve(worktree, name)
    const rules = await this.rules(sessionID)
    if (!existsSync(path)) return evaluate(rules, "task", name) === "allow" || !(await this.sessions.agents()).includes(name)
    const real = realPath(path)
    if (real === undefined || evaluate(rules, "read", relative(worktree, path)) !== "allow" || !(await this.allows(sessionID, real, "read"))) return false
    return this.checkInstructions(sessionID, path).then(() => true, () => false)
  }

  // spec: spec/architecture.md#call-guard-command
  private start(key: string, text: string): void {
    if (this.commands.has(key)) throw new Error("Another command has the ID of this call. Run it again when that one has ended.")
    this.commands.set(key, {text, at: Date.now(), asked: false})
  }

  // spec: spec/architecture.md#call-guard-command
  asked(request: Request): void {
    this.requests.set(request.id, request)
    const command = this.commands.get(requestKey(request))
    if (command !== undefined && request.permission === "bash") command.asked = true
  }

  // spec: spec/architecture.md#call-guard-command
  replied({requestID, reply}: {requestID: string; reply: string}): void {
    const request = this.requests.get(requestID)
    this.requests.delete(requestID)
    if (request === undefined) return
    const {permission, patterns, always} = request
    if (reply === "reject") this.commands.delete(requestKey(request))
    const covered = patterns.every(pattern => evaluate(this.approved, permission, pattern) === "allow")
    if (reply === "always" && !covered) this.approved.push(...always.map((pattern): Rule => ({permission, pattern, action: "allow"})))
  }

  // spec: spec/architecture.md#call-guard-command
  ended(sessionID: string, callID: string, at: number): void {
    const key = callKey(sessionID, callID)
    const command = this.commands.get(key)
    if (command !== undefined && at >= command.at) this.commands.delete(key)
  }

  // spec: spec/architecture.md#call-guard-command
  idle(sessionID: string): void {
    for (const key of this.commands.keys()) if (key.startsWith(callKey(sessionID, ""))) this.commands.delete(key)
  }

  // spec: spec/architecture.md#call-guard-command
  async command({sessionID, callID}: {sessionID?: string; callID?: string}): Promise<void> {
    if (sessionID === undefined || callID === undefined) return
    const key = callKey(sessionID, callID)
    const command = this.commands.get(key)
    this.commands.delete(key)
    if (command === undefined || command.asked) return
    const rules = await this.rules(sessionID)
    if (allowsByDefault(rules, "bash") || plainSteps(command.text)?.every(step => evaluate(rules, "bash", step) === "allow") === true) return
    throw new Error("This command needs an approval. Pass it to a shell, such as bash -c '...'.")
  }
}

// spec: spec/architecture.md#call-guard-command
export function callKey(sessionID: string, callID: string): string {
  return `${sessionID} ${callID}`
}

function requestKey({sessionID, tool}: Request): string {
  return callKey(sessionID, tool?.callID ?? "")
}

// spec: spec/architecture.md#call-guard-plainsteps
export function plainSteps(command: string, platform: string = process.platform): string[] | undefined {
  const word = platform === "win32" ? windowsWord : posixWord
  const step = new RegExp(String.raw`(([a-z_./][\w./+-]*)((?:[ \t]+${word})*)(?:[ \t]+2>&1|[ \t]+2?>[ \t]*/dev/null)*)[ \t]*(&&|\|\||[;|\n]|$)[ \t\n]*`, "iy")
  const steps: string[] = []
  let last = "&&"
  step.lastIndex = /^[ \t\n]*/.exec(command)![0].length
  while (step.lastIndex < command.length) {
    const [, whole, name, words, end] = step.exec(command) ?? []
    if (whole === undefined || keywords.test(name)) return undefined
    if (!folderChange.test(name)) steps.push(whole)
    else if (whole !== name + words) return undefined
    last = end
  }
  return ["&&", "||", "|"].includes(last) ? undefined : steps
}

// spec: spec/architecture.md#call-guard-rule
export function evaluate(rules: Rule[], permission: string, pattern: string): Rule["action"] {
  return rules.filter(rule => matches(permission, rule.permission) && matches(pattern, rule.pattern)).at(-1)?.action ?? "ask"
}

// spec: spec/architecture.md#call-guard-rule
function allowsByDefault(rules: Rule[], permission: string): boolean {
  return rules.filter(rule => matches(permission, rule.permission) && /^\*+$/.test(rule.pattern)).at(-1)?.action === "allow"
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
function realPath(path: string): string | undefined {
  try {
    return realpathSync(path)
  } catch {
    if (dirname(path) === path || lstatSync(path, {throwIfNoEntry: false}) !== undefined) return undefined
    const folder = realPath(dirname(path))
    return folder === undefined ? undefined : join(folder, basename(path))
  }
}
