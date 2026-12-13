import {Engine, Events, Next, On, channelItems, register} from "../../hooks/withdraw"

type Hook<K extends keyof Events> = ($: Engine, e: Events[K], next: Next<K>) => Promise<unknown>

const tag = (item: number, server = "plugin:simplex:simplex"): string => `<channel source="${server}" from="Alice" item="${item}">\nFix the build\n</channel>`
const channel = {kind: "channel", server: "plugin:simplex:simplex"}

function engine(answers: {[tool: string]: object[]}) {
  const calls: [string, object][] = []
  const aborted: string[] = []
  const timers: {fn: () => void; cancelled: boolean}[] = []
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
  }
  return {$, calls, aborted, timers}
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
    const {$, calls} = engine({prompt_submit: [{drop: true}, {drop: false}]})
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

  it("checks the running turn every second with the items of its prompts, stops it and reports the stop when turn_check returns a withdrawn item, ignores the turns of agents, and stops checking at the turn's end", async () => {
    const {$, calls, aborted, timers} = engine({prompt_submit: [{drop: false}, {drop: false}], turn_check: [{stop: []}, {stop: [42]}, {stop: []}]})
    const on = hooks()
    const next = async (e: object) => e
    await on("prompt.submit")($, {text: tag(41), origin: channel}, next)
    await on("turn.start")($, {turnId: "t1"}, next)
    await on("turn.start")($, {turnId: "t2", agentId: "a1"}, next)
    await on("prompt.submit")($, {text: tag(42), turnId: "t1", origin: channel}, next)
    expect(timers).toHaveLength(1)
    timers[0].fn()
    await settled()
    expect(aborted).toEqual([])
    timers[0].fn()
    await settled()
    await settled()
    expect(aborted).toEqual(["t1"])
    expect(calls.slice(2)).toEqual([
      ["plugin:simplex:simplex turn_check", {items: [41, 42]}],
      ["plugin:simplex:simplex turn_check", {items: [41, 42]}],
      ["plugin:simplex:simplex turn_check", {items: [], stopped: [42]}],
    ])
    await on("turn.complete")($, {turnId: "t2", agentId: "a1"}, next)
    expect(timers[0].cancelled).toBe(false)
    await on("turn.complete")($, {turnId: "t1"}, next)
    expect(timers[0].cancelled).toBe(true)
  })

  it("reads the items of this plugin's channel tags only", () => {
    expect(channelItems(`${tag(41)}\n${tag(9, "plugin:other:other")}\n${tag(43)}`)).toEqual([41, 43])
  })
})
