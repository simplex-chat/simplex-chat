export interface Engine {
  mcp: {call: (server: string, tool: string, args: {[key: string]: unknown}) => Promise<unknown>}
}

export interface Measure {
  rateLimits: {kind: string; percentUsed: number; resetsAt?: string}[]
  changed: string[]
}

export type On = (event: "session.measure", hook: ($: Engine, e: Measure, next: (e: Measure) => Promise<unknown>) => unknown) => unknown

const server = "plugin:simplex:simplex"

export function register(on: On): void {
  on("session.measure", ($, e, next) => {
    if (e.changed.includes("rateLimits")) $.mcp.call(server, "session_measure", {week: weekOf(e.rateLimits)}).catch(() => undefined)
    return next(e)
  })
}

function weekOf(windows: Measure["rateLimits"]): {percent: number; resetsAt: number} | undefined {
  const week = windows.find(({kind}) => kind === "seven_day")
  const resetsAt = Date.parse(week?.resetsAt ?? "") / 1_000
  return week === undefined || isNaN(resetsAt) ? undefined : {percent: week.percentUsed, resetsAt}
}
