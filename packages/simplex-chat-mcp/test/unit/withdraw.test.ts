import {Engine, Events, Next, On, channelItems, register} from "../../hooks/withdraw"

type Hook<K extends keyof Events> = ($: Engine, e: Events[K], next: Next<K>) => Promise<unknown>

const tag = (item: number, server = "plugin:simplex:simplex", meta = ""): string => `<channel source="${server}" from="Alice" item="${item}"${meta}>\nFix the build\n</channel>`
const channel = {kind: "channel", server: "plugin:simplex:simplex"}
const signal = "/data/_sessions/1/withdrawals"

function engine(answers: {[tool: string]: object[]}) {
  const calls: [string, object][] = []
  const aborted: string[] = []
  const timers: {fn: () => void; cancelled: boolean}[] = []
  const file: {mtimeMs?: number} = {}
  const $: Engine = {
    mcp: {
      call: async (server, tool, args) => {
        calls.push([`${server} ${tool}`, args])
        return {content: [{type: "text", text: JSON.stringify(answers[tool].shift())}], isError: false}
      },
    },
    turn: {abort: async ({turnId}) => void aborted.push(turnId)},
    clock: {
      every: (_ms, fn) => {
        const timer = {fn, cancelled: false}
        timers.push(timer)
        return {cancel: () => void (timer.cancelled = true)}
      },
    },
    fs: {stat: async path => (path === signal && file.mtimeMs !== undefined ? {mtimeMs: file.mtimeMs} : Promise.reject(new Error(`ENOENT: ${path}`)))},
  }
  return {$, calls, aborted, timers, file}
}

function hooks(): <K extends keyof Events>(event: K) => Hook<K> {
  const registered = new Map<string, unknown>()
  const on: On = (event, hook) => registered.set(event, hook)
  register(on)
  return event => registered.get(event) as Hook<typeof event>
}

const settled = (): Promise<void> => new Promise(resolve => setImmediate(resolve))

describe("hooks module", () => {
  it("drops a prompt of the SimpleX channel that prompt_submit drops, and passes the others, and the prompts of other origins without a call", async () => {
    const {$, calls} = engine({prompt_submit: [{drop: true, signal}, {drop: false, signal}]})
    const hook = hooks()("prompt.submit")
    const next = jest.fn(async (e: Events["prompt.submit"]) => ({text: e.text}))
    expect(await hook($, {text: `${tag(41)}\n${tag(42)}`, origin: channel}, next)).toEqual({drop: "Withdrawn by its sender in the SimpleX group."})
    expect(next).not.toHaveBeenCalled()
    expect(await hook($, {text: tag(43), origin: channel}, next)).toEqual({text: tag(43)})
    for (const origin of [{kind: "channel", server: "plugin:other:other"}, {kind: "composer"}]) expect(await hook($, {text: tag(44), origin}, next)).toEqual({text: tag(44)})
    expect(calls).toEqual([
      ["plugin:simplex:simplex prompt_submit", {items: [41, 42]}],
      ["plugin:simplex:simplex prompt_submit", {items: [43]}],
    ])
  })

  it("checks the running turn with the items of all its prompts each second the withdrawals file changed, stops it and reports the stop when turn_check returns a withdrawn item, ignores the turns of agents, and stops checking at the turn's end", async () => {
    const {$, calls, aborted, timers, file} = engine({prompt_submit: [{drop: false, signal}, {drop: false, signal}, {drop: false, signal}], turn_check: [{stop: []}, {stop: [42]}, {stop: []}]})
    const on = hooks()
    const next = async (e: object) => e
    const tick = async (mtimeMs?: number) => {
      file.mtimeMs = mtimeMs ?? file.mtimeMs
      timers[0].fn()
      for (let i = 0; i < 3; i++) await settled()
    }
    await on("prompt.submit")($, {text: tag(40), origin: channel}, next)
    await on("prompt.submit")($, {text: tag(41), origin: channel}, next)
    await on("turn.start")($, {turnId: "t1"}, next)
    await on("turn.start")($, {turnId: "t2", agentId: "a1"}, next)
    await on("prompt.submit")($, {text: tag(42), turnId: "t1", origin: channel}, next)
    expect(timers).toHaveLength(1)
    await tick()
    expect(calls).toHaveLength(3)
    await tick(1)
    await tick()
    expect(aborted).toEqual([])
    await tick(2)
    expect(aborted).toEqual(["t1"])
    expect(calls.slice(3)).toEqual([
      ["plugin:simplex:simplex turn_check", {items: [40, 41, 42]}],
      ["plugin:simplex:simplex turn_check", {items: [40, 41, 42]}],
      ["plugin:simplex:simplex turn_check", {items: [], stopped: [42]}],
    ])
    await on("turn.complete")($, {turnId: "t2", agentId: "a1"}, next)
    expect(timers[0].cancelled).toBe(false)
    await on("turn.complete")($, {turnId: "t1"}, next)
    expect(timers[0].cancelled).toBe(true)
  })

  it("reads the items of this plugin's channel tags only, without its notices", () => {
    expect(channelItems(`${tag(41)}\n${tag(9, "plugin:other:other")}\n${tag(7, undefined, ' withdrawn="true"')}\n${tag(43)}`)).toEqual([41, 43])
  })
})
