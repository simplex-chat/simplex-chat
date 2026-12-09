import {constants} from "fs"
import {FileHandle, open} from "fs/promises"

// spec: spec/architecture.md#claude-code-transcriptreader
const tailBytes = 4 * 1_048_576
// spec: spec/architecture.md#claude-code-transcriptreader
const markers = ['"goal_status"', '"away_summary"', '"ai-title"']
// spec: spec/architecture.md#claude-code-transcriptreader
const recapSuffix = /\s*\(disable recaps in \/config\)\s*$/
// spec: spec/architecture.md#claude-code-transcriptreader
const maxRecap = 1_000
// spec: spec/architecture.md#claude-code-lastusage
const usageTailBytes = 256 * 1_024
const syntheticModel = "<synthetic>"

// spec: spec/architecture.md#claude-code-transcriptreader
export type GoalState = "set" | "met" | "failed"

// spec: spec/architecture.md#claude-code-transcriptreader
export interface TranscriptState {
  goal?: GoalState
  recap?: string
  title?: string
}

// spec: spec/architecture.md#claude-code-lastapierror
export interface QuotaLimit {
  kind?: string
  resetsAt: number
  at: number
}

// spec: spec/architecture.md#claude-code-lastapierror
export interface ApiError {
  error: string
  limit?: QuotaLimit
}

interface Entry {
  type?: unknown
  subtype?: unknown
  isSidechain?: unknown
  content?: unknown
  aiTitle?: unknown
  attachment?: {type?: unknown; met?: unknown; failed?: unknown; sentinel?: unknown}
}

// spec: spec/architecture.md#claude-code-accountreader
export class AccountReader {
  private readAt?: {path: string; mtime: number}
  organizationType?: string

  constructor(public account?: string) {}

  async read(path: string): Promise<string | undefined> {
    try {
      const file = await open(path, constants.O_RDONLY | constants.O_NONBLOCK)
      try {
        const stat = await file.stat()
        if (!stat.isFile()) return (this.account = this.organizationType = undefined)
        if (this.readAt?.path === path && this.readAt.mtime === stat.mtimeMs) return this.account
        const {oauthAccount} = JSON.parse(await file.readFile("utf8")) as {oauthAccount?: {emailAddress?: unknown; organizationType?: unknown}}
        this.account = typeof oauthAccount?.emailAddress === "string" && oauthAccount.emailAddress !== "" ? oauthAccount.emailAddress : undefined
        this.organizationType = typeof oauthAccount?.organizationType === "string" ? oauthAccount.organizationType : undefined
        this.readAt = {path, mtime: stat.mtimeMs}
      } finally {
        await file.close()
      }
    } catch (error) {
      if ((error as NodeJS.ErrnoException).code === "ENOENT") this.account = this.organizationType = undefined
    }
    return this.account
  }
}

// spec: spec/architecture.md#claude-code-transcriptreader
export class TranscriptReader {
  private readonly lines: AppendedLines

  constructor(
    path?: string,
    public state: TranscriptState = {},
  ) {
    this.lines = new AppendedLines(path)
  }

  async read(path: string): Promise<TranscriptState> {
    if (path !== this.lines.path) this.state = {}
    for (const line of await this.lines.read(path)) this.apply(line)
    return this.state
  }

  private apply(line: string): void {
    if (!markers.some(marker => line.includes(marker))) return
    const entry = entryOf(line)
    if (entry === undefined || entry.isSidechain === true) return
    if (entry.type === "attachment" && entry.attachment?.type === "goal_status") this.state = {...this.state, goal: goalOf(entry.attachment)}
    else if (entry.type === "system" && entry.subtype === "away_summary" && typeof entry.content === "string") this.state = {...this.state, recap: recapOf(entry.content)}
    else if (entry.type === "ai-title" && typeof entry.aiTitle === "string") this.state = {...this.state, title: entry.aiTitle.trim() || undefined}
  }
}

// spec: spec/architecture.md#claude-code-appendedlines
export class AppendedLines {
  private offset?: number

  constructor(public path?: string) {}

  async read(path: string): Promise<string[]> {
    if (path !== this.path) {
      this.path = path
      this.offset = undefined
    }
    return this.readAppended(path).catch(() => [])
  }

  private async readAppended(path: string): Promise<string[]> {
    const file = await open(path, constants.O_RDONLY | constants.O_NONBLOCK)
    try {
      const stat = await file.stat()
      return stat.isFile() ? await this.readFrom(file, stat.size) : []
    } finally {
      await file.close()
    }
  }

  private async readFrom(file: FileHandle, size: number): Promise<string[]> {
    const {offset} = this
    const start = offset === undefined || size < offset || size - offset > tailBytes ? Math.max(0, size - tailBytes) : offset
    const aligned = start === 0 || start === offset
    const bytes = await readRange(file, start, size)
    const first = aligned ? 0 : bytes.indexOf(0x0a) + 1
    if (first === 0 && !aligned) return []
    const end = bytes.lastIndexOf(0x0a) + 1
    this.offset = start + end
    return end === 0 ? [] : bytes.subarray(first, end - 1).toString("utf8").split("\n")
  }
}

// spec: spec/architecture.md#claude-code-lastusage
export function lastUsage(lines: string[]): number | undefined {
  for (let i = lines.length - 1; i >= 0; i--) {
    if (!lines[i].includes('"assistant"') || !lines[i].includes('"usage"')) continue
    const {type, message} = (entryOf(lines[i]) ?? {}) as {type?: unknown; message?: {model?: unknown; usage?: {[field: string]: unknown}}}
    const usage = message?.usage
    if (type !== "assistant" || usage === undefined || message?.model === syntheticModel) continue
    return ["input_tokens", "cache_creation_input_tokens", "cache_read_input_tokens", "output_tokens"].reduce((sum, field) => sum + (typeof usage[field] === "number" ? (usage[field] as number) : 0), 0)
  }
  return undefined
}

// spec: spec/architecture.md#claude-code-lastapierror
export function lastApiError(lines: string[]): ApiError | undefined {
  for (let i = lines.length - 1; i >= 0; i--) {
    if (!lines[i].includes('"assistant"')) continue
    const {type, isApiErrorMessage, error, message, quotaLimits, timestamp} = (entryOf(lines[i]) ?? {}) as {type?: unknown; isApiErrorMessage?: unknown; error?: unknown; message?: {model?: unknown}; quotaLimits?: unknown; timestamp?: unknown}
    if (type !== "assistant" || (isApiErrorMessage !== true && message?.model === syntheticModel)) continue
    return isApiErrorMessage === true && typeof error === "string" ? {error, limit: limitOf(quotaLimits, timestamp)} : undefined
  }
  return undefined
}

// spec: spec/architecture.md#claude-code-lastapierror
function limitOf(quotaLimits: unknown, timestamp: unknown): QuotaLimit | undefined {
  const {status, resetsAt, rateLimitType, isUsingOverage, overageInUse} = (quotaLimits ?? {}) as {status?: unknown; resetsAt?: unknown; rateLimitType?: unknown; isUsingOverage?: unknown; overageInUse?: unknown}
  const at = typeof timestamp === "string" ? Date.parse(timestamp) : NaN
  const rejected = status === "rejected" && isUsingOverage !== true && overageInUse !== true
  if (!rejected || typeof resetsAt !== "number" || !Number.isFinite(resetsAt) || Number.isNaN(at)) return undefined
  return {kind: typeof rateLimitType === "string" ? rateLimitType : undefined, resetsAt: resetsAt * 1_000, at}
}

// spec: spec/architecture.md#claude-code-taillines
export async function tailLines(path: string): Promise<string[]> {
  try {
    const file = await open(path, constants.O_RDONLY | constants.O_NONBLOCK)
    try {
      const stat = await file.stat()
      return stat.isFile() ? (await readRange(file, Math.max(0, stat.size - usageTailBytes), stat.size)).toString("utf8").split("\n") : []
    } finally {
      await file.close()
    }
  } catch {
    return []
  }
}

async function readRange(file: FileHandle, start: number, end: number): Promise<Buffer> {
  const buffer = Buffer.alloc(end - start)
  const {bytesRead} = await file.read(buffer, 0, buffer.length, start)
  return buffer.subarray(0, bytesRead)
}

// spec: spec/architecture.md#claude-code-transcriptreader
function goalOf({met, failed, sentinel}: NonNullable<Entry["attachment"]>): GoalState | undefined {
  if (met === true) return sentinel === true ? undefined : "met"
  return failed === true ? "failed" : "set"
}

// spec: spec/architecture.md#claude-code-transcriptreader
function recapOf(content: string): string | undefined {
  const chars = [...content.replace(recapSuffix, "").trim()]
  if (chars.length === 0) return undefined
  return chars.length <= maxRecap ? chars.join("") : `${chars.slice(0, maxRecap - 1).join("")}…`
}

function entryOf(line: string): Entry | undefined {
  try {
    const entry = JSON.parse(line) as Entry | null
    return typeof entry === "object" && entry !== null ? entry : undefined
  } catch {
    return undefined
  }
}
