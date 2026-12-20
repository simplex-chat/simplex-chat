import {Engine, Measure, On, register} from "../../hooks/usage"

type Hook = ($: Engine, e: Measure, next: (e: Measure) => Promise<unknown>) => Promise<unknown>

describe("hooks module", () => {
  it("sends the weekly window to session_measure when the plan's usage changed, with none without it, and passes every measurement on, also when the call fails", async () => {
    let hook!: Hook
    const on: On = (_event, registered) => (hook = registered as Hook)
    register(on)
    const calls: [string, object][] = []
    const $: Engine = {mcp: {call: async (server, tool, args) => (calls.push([`${server} ${tool}`, args]), Promise.reject(new Error("Not connected")))}}
    const next = jest.fn(async (e: Measure) => ({changed: e.changed}))
    const fiveHour = {kind: "five_hour", percentUsed: 12, resetsAt: "2026-12-13T15:00:00.000Z"}
    const week = {kind: "seven_day", percentUsed: 35.4, resetsAt: "2026-12-18T10:00:00.000Z"}
    expect(await hook($, {rateLimits: [fiveHour, week], changed: ["context", "rateLimits"]}, next)).toEqual({changed: ["context", "rateLimits"]})
    await hook($, {rateLimits: [fiveHour, week], changed: ["context"]}, next)
    await hook($, {rateLimits: [fiveHour], changed: ["rateLimits"]}, next)
    expect(calls).toEqual([
      ["plugin:simplex:simplex session_measure", {week: {percent: 35.4, resetsAt: 1_797_588_000}}],
      ["plugin:simplex:simplex session_measure", {}],
    ])
    expect(next).toHaveBeenCalledTimes(3)
  })
})
