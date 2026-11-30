import {existsSync, lstatSync, realpathSync} from "fs"
import {homedir} from "os"
import {basename, dirname, join, relative, resolve, sep} from "path"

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
export interface Call {
  tool: string
  sessionID: string
  callID: string
}

// spec: spec/architecture.md#call-guard-command
interface Command {
  text: string
  asked: boolean
}

// spec: spec/architecture.md#call-guard-location
interface Folder {
  shown: string
  real: string
}

// spec: spec/architecture.md#call-guard-location
const pathArguments: {[tool: string]: string} = {bash: "workdir", read: "filePath", edit: "filePath", write: "filePath", lsp: "filePath", glob: "path", grep: "path"}
// spec: spec/architecture.md#call-guard-location
const patchHeader = /^(\*\*\* (?:Add File|Delete File|Update File|Move to):)([\s\S]*)$/
// spec: spec/architecture.md#call-guard-instructions
const instructionFiles = ["AGENTS.md", "CLAUDE.md", "CONTEXT.md"]
// spec: spec/architecture.md#call-guard-references
const fileReference = /(?<![\w`])@(\.?[^\s`,.]*(?:\.[^\s`,.]+)*)/g
// spec: spec/architecture.md#call-guard-isplain
const nameEnd = String.raw`(?![\w./+-])`
// spec: spec/architecture.md#call-guard-isplain
const keyword = `(?:if|then|elif|else|fi|for|while|until|do|done|case|esac|in|select|function|time|coproc|declare|typeset|export|readonly|local|let|unset|unsetenv)${nameEnd}`
// spec: spec/architecture.md#call-guard-isplain
const folderChange = `(?:cd|chdir|pushd|popd|push-location|set-location)${nameEnd}`
// spec: spec/architecture.md#call-guard-isplain
const plainPosix = plainCommands(/(?!=)(?:[\w.\/:=,@%+^~*?-]|\\\S|\$[a-z_]\w*|'[^']*'|"(?:[^"$`\\]|\\[^\n]|\$[a-z_]\w*)*")+/.source)
// spec: spec/architecture.md#call-guard-isplain
const plainWindows = plainCommands(/(?!=)(?:[\w.\/:=,@+~*?\\-]|"(?:(?!["$`%])[\x20-\x7e])*")+/.source)

// spec: spec/architecture.md#call-guard
export class CallGuard {
  private readonly commands = new Map<string, Command>()
  private readonly requests = new Map<string, string>()
  private readonly folders: Folder[]

  constructor(
    private readonly project: Project,
    private readonly rulesOf: (sessionID: string) => Promise<Rule[]>,
  ) {
    const {directory, worktree} = project
    this.folders = [directory, ...(worktree === "/" ? [] : [worktree])].map(shown => ({shown, real: realPath(shown) ?? shown}))
  }

  // spec: spec/architecture.md#call-guard-call
  call({tool, sessionID, callID}: Call, args: {[field: string]: unknown}): void {
    const field = pathArguments[tool]
    if (typeof args[field] === "string") args[field] = this.location(args[field])
    if (tool === "bash") this.start(commandKey(sessionID, callID), String(args.command))
    if (tool === "read") this.checkInstructions(String(args[field]))
    if (tool === "task") args.prompt = this.withoutReferences(String(args.prompt))
    if (tool === "apply_patch") args.patchText = String(args.patchText).split("\n").map(line => this.located(line)).join("\n")
  }

  // spec: spec/architecture.md#call-guard-location
  private location(path: string): string {
    const real = realPath(resolve(this.project.directory, path))
    if (real === undefined) throw new Error(`${path} is a link without a target.`)
    const folder = this.folders.find(folder => contains(folder.real, real))
    return folder === undefined ? real : join(folder.shown, relative(folder.real, real))
  }

  // spec: spec/architecture.md#call-guard-location
  private located(line: string): string {
    const [, header, path = ""] = patchHeader.exec(line) ?? []
    return header === undefined || path.trim() === "" ? line : `${header} ${this.location(path.trim())}`
  }

  // spec: spec/architecture.md#call-guard-instructions
  private checkInstructions(path: string): void {
    const {directory} = this.project
    for (let folder = dirname(path); folder.startsWith(directory) && folder !== directory; folder = dirname(folder)) {
      const file = instructionFiles.map(name => join(folder, name)).find(file => existsSync(file) && !this.folders.some(({shown}) => contains(shown, this.location(file))))
      if (file !== undefined) throw new Error(`opencode would add ${file} without asking, a link out of the project to ${this.location(file)}. Read this with a command instead.`)
    }
  }

  // spec: spec/architecture.md#call-guard-references
  private withoutReferences(prompt: string): string {
    const next = prompt.replace(fileReference, (reference, name: string) => (name !== "" && existsSync(this.referenced(name)) ? `\`${reference}` : reference))
    return next === prompt ? prompt : this.withoutReferences(next)
  }

  // spec: spec/architecture.md#call-guard-references
  private referenced(name: string): string {
    return name.startsWith("~/") ? join(homedir(), name.slice(2)) : resolve(this.project.worktree, name)
  }

  // spec: spec/architecture.md#call-guard-command
  private start(key: string, text: string): void {
    if (this.commands.has(key)) throw new Error("Another command has the ID of this call. Run it again when that one has ended.")
    this.commands.set(key, {text, asked: false})
  }

  // spec: spec/architecture.md#call-guard-command
  asked({id, sessionID, permission, tool}: {id: string; sessionID: string; permission: string; tool?: {callID: string}}): void {
    if (tool === undefined) return
    const key = commandKey(sessionID, tool.callID)
    const command = this.commands.get(key)
    if (command === undefined) return
    this.requests.set(id, key)
    if (permission === "bash") command.asked = true
  }

  // spec: spec/architecture.md#call-guard-command
  replied({requestID, reply}: {requestID: string; reply: string}): void {
    const key = this.requests.get(requestID)
    this.requests.delete(requestID)
    if (key !== undefined && reply === "reject") this.commands.delete(key)
  }

  // spec: spec/architecture.md#call-guard-command
  idle(sessionID: string): void {
    for (const key of this.commands.keys()) if (key.startsWith(commandKey(sessionID, ""))) this.commands.delete(key)
  }

  // spec: spec/architecture.md#call-guard-command
  async command({sessionID, callID}: {sessionID?: string; callID?: string}): Promise<void> {
    if (sessionID === undefined || callID === undefined) return
    const key = commandKey(sessionID, callID)
    const command = this.commands.get(key)
    this.commands.delete(key)
    if (command === undefined || command.asked || isPlain(command.text)) return
    if (!allowsAll(await this.rulesOf(sessionID), "bash")) throw new Error("opencode asked for no permission for this command. Pass it to a shell, such as bash -c '...', so that it asks.")
  }
}

function commandKey(sessionID: string, callID: string): string {
  return `${sessionID} ${callID}`
}

// spec: spec/architecture.md#call-guard-isplain
export function isPlain(command: string, platform: string = process.platform): boolean {
  return (platform === "win32" ? plainWindows : plainPosix).test(command)
}

// spec: spec/architecture.md#call-guard-isplain
function plainCommands(word: string): RegExp {
  const redirect = String.raw`[ \t]+\d?(?:>>?|<)(?:&\d|[ \t]*${word})`
  const step = String.raw`(?!${keyword})(?:${folderChange}(?:[ \t]+${word})*|(?!${folderChange})[a-z_./][\w./+-]*(?:[ \t]+${word}|${redirect})*)`
  return new RegExp(String.raw`^[ \t\n]*${step}(?:[ \t]*(?:&&|\|\||[;|\n])[ \t\n]*${step})*[ \t\n;]*$`, "i")
}

// spec: spec/architecture.md#call-guard-rule
function allowsAll(rules: Rule[], permission: string): boolean {
  return rules.filter(rule => matches(permission, rule.permission) && /^\*+$/.test(rule.pattern)).at(-1)?.action === "allow"
}

// spec: spec/architecture.md#call-guard-rule
function matches(name: string, pattern: string): boolean {
  return new RegExp(`^${pattern.replace(/[.+^${}()|[\]\\]/g, "\\$&").replaceAll("*", ".*").replaceAll("?", ".")}$`, "s").test(name)
}

// spec: spec/architecture.md#call-guard-location
function contains(folder: string, path: string): boolean {
  return path === folder || path.startsWith(folder.endsWith(sep) ? folder : folder + sep)
}

// spec: spec/architecture.md#call-guard-location
function realPath(path: string): string | undefined {
  try {
    return realpathSync(path)
  } catch {
    if (dirname(path) === path || lstatSync(path, {throwIfNoEntry: false}) !== undefined) return undefined
    const folder = realPath(dirname(path))
    return folder === undefined ? undefined : join(folder, basename(path))
  }
}
