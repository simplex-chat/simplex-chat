export interface Engine {
  mcp: {call: (server: string, tool: string, args: {[key: string]: unknown}) => Promise<{content: {type: string; text?: string}[]; isError: boolean}>}
  turn: {abort: (input: {turnId: string}) => Promise<void>}
  clock: {every: (ms: number, fn: () => void) => {cancel: () => void}}
  fs: {read: (path: string) => Promise<string>}
}

export interface Events {
  "prompt.submit": {text: string; turnId?: string; origin: {kind: string; server?: string}}
  "turn.start": {turnId: string; agentId?: string}
  "turn.complete": {turnId: string; agentId?: string}
}

export type Next<K extends keyof Events> = (e: Events[K]) => Promise<unknown>

export type Hook<K extends keyof Events> = ($: Engine, e: Events[K], next: Next<K>) => unknown

export type On = <K extends keyof Events>(event: K, hook: Hook<K>) => {catch: (handler: Hook<K>) => void}

interface Withdrawals {
  starting: number[]
  turn?: {id: string; items: number[]; poll: {cancel: () => void}}
  signal?: string
  seen?: string
  checking: boolean
}

const server = "plugin:simplex:simplex"
const pollMs = 1_000
const dropReason = "Withdrawn by its sender in the SimpleX group."
const channelTag = /<channel source="plugin:simplex:simplex"[^\n]* item="(\d+)"[^\n]*>/g

export function register(on: On): void {
  const state: Withdrawals = {starting: [], checking: false}
  on("prompt.submit", ($, e, next) => submitted($, e, next, state)).catch((_$, e, next) => next(e))
  on("turn.start", ($, e, next) => started($, e, next, state))
  on("turn.complete", (_$, e, next) => completed(e, next, state))
}

export function channelItems(text: string): number[] {
  return [...text.matchAll(channelTag)].flatMap(([tag, item]) => (tag.includes(' withdrawn="true"') ? [] : [Number(item)]))
}

async function submitted($: Engine, e: Events["prompt.submit"], next: Next<"prompt.submit">, state: Withdrawals): Promise<unknown> {
  if (e.origin.kind !== "channel" || e.origin.server !== server) return next(e)
  const items = channelItems(e.text)
  if (items.length === 0) return next(e)
  const {drop, signal} = await call<{drop: boolean; signal: string}>($, "prompt_submit", {items})
  state.signal = signal
  if (drop) return {drop: dropReason}
  const {turn} = state
  if (turn !== undefined && e.turnId === turn.id) turn.items.push(...items)
  else state.starting.push(...items)
  return next(e)
}

function started($: Engine, e: Events["turn.start"], next: Next<"turn.start">, state: Withdrawals): Promise<unknown> {
  if (e.agentId === undefined) {
    state.turn?.poll.cancel()
    state.turn = {id: e.turnId, items: state.starting, poll: $.clock.every(pollMs, () => void check($, state).catch(() => undefined))}
    state.starting = []
  }
  return next(e)
}

function completed(e: Events["turn.complete"], next: Next<"turn.complete">, state: Withdrawals): Promise<unknown> {
  if (e.turnId === state.turn?.id) {
    state.turn.poll.cancel()
    state.turn = undefined
  }
  return next(e)
}

async function check($: Engine, state: Withdrawals): Promise<void> {
  const {turn, signal} = state
  if (turn === undefined || signal === undefined || turn.items.length === 0 || state.checking) return
  state.checking = true
  try {
    const seen = await $.fs.read(signal).catch(() => undefined)
    if (seen === state.seen) return
    state.seen = seen
    const {stop} = await call<{stop: number[]}>($, "turn_check", {items: turn.items})
    if (stop.length === 0) return
    await $.turn.abort({turnId: turn.id})
    await call($, "turn_check", {items: [], stopped: stop})
  } finally {
    state.checking = false
  }
}

async function call<T>($: Engine, tool: string, args: {[key: string]: unknown}): Promise<T> {
  const {content, isError} = await $.mcp.call(server, tool, args)
  const text = content.find(block => block.type === "text")?.text
  if (isError || text === undefined) throw new Error(`${tool}: ${text ?? "no text"}`)
  return JSON.parse(text) as T
}
