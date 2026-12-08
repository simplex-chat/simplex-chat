import {Agents, agentsLine, applyJournal, cardText, clock, tokensText} from "../../src/agents"

const start = {
  role: "subagent" as const,
  type: "Explore",
  description: "find the suspend callers",
  toolUse: "toolu_1",
  transcript: "/t/agent-a1.jsonl",
}
const teammate = (name: string) => ({
  role: "teammate" as const,
  name,
  description: "Review the diff",
  transcript: `/t/agent-${name}.jsonl`,
})
const named = (name: string) => ({
  role: "named" as const,
  name,
  description: "Map the callers",
  toolUse: "toolu_9",
  transcript: `/t/agent-${name}.jsonl`,
})
const journal = (lines: object[]): string[] => lines.map(line => JSON.stringify(line))
const at1352 = Date.UTC(2026, 11, 7, 13, 52)

describe("agents", () => {
  it("shows a working agent's steps, tokens, time in 5 s steps and its open step", () => {
    const agents = new Agents()
    const agent = agents.start("a1", start, 0)
    agents.step("a1", {id: "s1", text: "📖 Read SuspendChat.swift"}, 1_000)
    agent.tokens = 38_200
    expect(cardText(agent, 67_000)).toBe("!- 🤖 Explore · find the suspend callers!\n!- 1 step · 38.2k tokens · 1:05 · now: 📖 Read SuspendChat.swift!")
  })

  it("shows an agent stalled 2 minutes after its last step ended, and 10 minutes while a step runs", () => {
    const agents = new Agents()
    const agent = agents.start("a1", start, 0)
    agents.step("a1", {id: "s1", text: "💻 cabal build"}, 0)
    const running = cardText(agent, 590_000)
    agents.step("a1", {id: "s1", text: "💻 cabal build", end: true}, 600_000)
    expect([running, cardText(agent, 730_000)]).toEqual(["!- 🤖 Explore · find the suspend callers!\n!- 1 step · 9:50 · now: 💻 cabal build!", "!- 🤖 Explore · find the suspend callers!\n!- 1 step · 12:10 · ⚠️ no step for 2:10 · last: 💻 cabal build!"])
  })

  it("shows an ended agent with its status, time, steps and tokens of its task, and its report with ǃ for each !", () => {
    const agents = new Agents()
    const agent = agents.start("a1", start, 0)
    agents.report("a1", "Found 6 callers!")
    agents.stop("a1", "Done.", 160_000)
    agents.task({toolUse: "toolu_1", status: "completed", tokens: 61_500, steps: 22, ms: 160_000}, 161_000)
    expect(cardText(agent, 200_000)).toBe("!- 🤖 Explore · find the suspend callers · ✅ 2:40 · 22 steps · 61.5k tokens!\n!- Found 6 callersǃ!")
  })

  it("shows a workflow's phases in order of their first agent, done ones marked, its working agents, tokens and time", () => {
    const agents = new Agents()
    const workflow = agents.workflow({toolUse: "toolu_2", run: "wf_1", name: "review-changes", folder: "/t/wf_1"}, 0)
    applyJournal(workflow, journal([{type: "launched"}, {type: "started", key: "k1", agentId: "b1", phase: "Review"}, {type: "result", key: "k1", agentId: "b1"}, {type: "started", key: "k2", agentId: "b2", phase: "Verify"}, {type: "started", key: "k3", agentId: "b3", phase: "Verify"}]))
    workflow.tokens.set("b1", 400_000).set("b2", 12_000)
    expect(cardText(workflow, 390_000)).toBe("!- ⚙️ review-changes · Review 1/1 ✅ · Verify 0/2 · 2 working · 412k tokens · 6:30!")
  })

  it("counts working agents, the agents of workflows and stalled agents, with the longest stall and each workflow's phase", () => {
    const agents = new Agents()
    agents.start("a1", start, 0)
    agents.start("a2", start, 125_000)
    const workflow = agents.workflow({toolUse: "toolu_2", run: "wf_1", name: "review", folder: "/t/wf_1"}, 0)
    applyJournal(workflow, journal([{type: "started", key: "k1", agentId: "b1", phase: "Verify"}]))
    expect(agentsLine(agents.all(), 130_000)).toBe("🤖 3 agents working · 1 stalled 2:10 · ⚙️ review Verify 0/1")
  })

  it(
    "shows a named agent and a teammate with @NAME, " +
      "an idle teammate with the time it went idle in UTC, " +
      "its steps and tokens, " +
      "without a clock or a stall, " +
      "and an ended one with ✅ and the first line of its last text",
    () => {
      const agents = new Agents()
      const reviewer = agents.start("t1", teammate("reviewer"), at1352 - 60_000)
      agents.step("t1", {id: "s1", text: "📖 Read hub.ts"}, at1352 - 30_000)
      reviewer.tokens = 74_200
      const mapper = agents.start("n1", named("code mapper"), 0)
      expect([cardText(reviewer, at1352), cardText(mapper, 5_000)]).toEqual([
        "!- 🤖 @reviewer · Review the diff!\n!- 1 step · 74.2k tokens · 1:00 · now: 📖 Read hub.ts!",
        "!- 🤖 @'code mapper' · Map the callers!\n!- 0 steps · 0:05!",
      ])
      agents.stop("t1", "Two issues in hub.ts:\nthe card edit drops its priority.", at1352)
      agents.stop("n1", "\nMapped 6 callers.\nDetails follow.", 160_000)
      expect([cardText(reviewer, at1352 + 900_000), cardText(mapper, 200_000)]).toEqual([
        "!- 🤖 @reviewer · Review the diff!\n!- idle since 13:52 UTC · 1 step · 74.2k tokens!",
        "!- 🤖 @'code mapper' · Map the callers · ✅ 2:40 · 0 steps!\n!- Mapped 6 callers.!",
      ])
    },
  )

  it(
    "resumes an idle teammate at a newer event on the same card, " +
      "keeps it at an older one and at a stop, " +
      "refreshes its idle time at a newer stop, " +
      "ignores an older stop, " +
      "and starts a new card for one posted 23 hours earlier",
    () => {
      const agents = new Agents()
      const reviewer = agents.start("t1", teammate("reviewer"), 1_000)
      agents.stop("t1", "Done.", 5_000)
      expect([agents.start("t1", teammate("reviewer"), 4_000), reviewer.run]).toEqual([
        reviewer,
        {state: "idle", since: 5_000},
      ])
      agents.step("t1", {id: "s1", text: "💻 npm test"}, 4_500)
      agents.stop("t1", "Done again.", 4_800)
      expect([reviewer.run, reviewer.steps]).toEqual([{state: "idle", since: 5_000}, 0])
      expect([agents.start("t1", teammate("reviewer"), 6_000, true), reviewer.run]).toEqual([
        reviewer,
        {state: "idle", since: 5_000},
      ])
      agents.stop("t1", "Done again.", 6_000)
      expect(reviewer.run).toEqual({state: "idle", since: 6_000})
      expect(agents.start("t1", teammate("reviewer"), 7_000)).toBe(reviewer)
      expect([reviewer.run, reviewer.startedAt]).toEqual([{state: "working"}, 7_000])
      const later = agents.start("t1", teammate("reviewer"), 1_000 + 23 * 3_600_000, true)
      expect([later === reviewer, later.run, later.postedAt]).toEqual([
        false,
        {state: "working"},
        1_000 + 23 * 3_600_000,
      ])
    },
  )

  it(
    "starts a new card for a named agent or a teammate whose card ended, " +
      "at any newer event, " +
      "as for a subagent, " +
      "and keeps the ended card at an older event and at the one turn end that follows a teammate's shutdown",
    () => {
      const agents = new Agents()
      const mapper = agents.start("n1", named("mapper"), 1_000)
      agents.stop("n1", "Mapped.", 2_000)
      expect(agents.start("n1", named("mapper"), 1_500)).toBe(mapper)
      const resumed = agents.start("n1", named("mapper"), 2_500, true)
      expect([resumed === mapper, resumed.run, resumed.postedAt, mapper.run.state]).toEqual([
        false,
        {state: "working"},
        2_500,
        "ended",
      ])
      const reviewer = agents.start("t1", teammate("reviewer"), 1_000)
      agents.shutdown("t1", 2_000)
      expect(agents.start("t1", teammate("reviewer"), 2_100, true)).toBe(reviewer)
      agents.stop("t1", "Bye.", 2_100)
      const answered = agents.start("t1", teammate("reviewer"), 9_000, true)
      expect([answered === reviewer, answered.run, reviewer.run]).toEqual([
        false,
        {state: "working"},
        {state: "ended", end: {status: "completed", at: 2_000}},
      ])
      const tester = agents.start("t2", teammate("tester"), 1_000)
      agents.endAll(3_000)
      expect(agents.start("t2", teammate("tester"), 4_000, true) === tester).toBe(false)
    },
  )

  it(
    "keeps a named agent's or a teammate's text to post as its result, " +
      "none for a blank text or a subagent's, " +
      "tells a text that repeats it, " +
      "and ends a teammate at its shutdown, " +
      "also before a later stop, " +
      "with its last text",
    () => {
      const agents = new Agents()
      const reviewer = agents.start("t1", teammate("reviewer"), 0)
      agents.start("a1", start, 0)
      expect([
        agents.newText("t1", "Two issues."),
        agents.newText("t1", " \n"),
        agents.newText("a1", "Found it."),
        agents.newText("t2", "Hi"),
      ]).toEqual([reviewer, undefined, undefined, undefined])
      expect([agents.repeats("t1", " Two issues.\n"), agents.repeats("t1", "Three issues.")]).toEqual([true, false])
      expect(agents.newText("t1", "Fixed both.")).toBe(reviewer)
      expect(agents.shutdown("t1", 2_000)).toBe(reviewer)
      agents.stop("t1", "Bye.", 3_000)
      expect(cardText(reviewer, 4_000)).toBe("!- 🤖 @reviewer · Review the diff · ✅ 0:02 · 0 steps!\n!- Fixed both.!")
      expect([agents.shutdown("t1", 5_000), agents.shutdown("a1", 5_000)]).toEqual([undefined, undefined])
    },
  )

  it(
    "names the working named agents and teammates, " +
      "then counts the working subagents and the agents of workflows, " +
      "and names or counts no idle teammate, " +
      "also not as stalled",
    () => {
      const agents = new Agents()
      agents.start("t1", teammate("topics-plan"), 0)
      agents.start("n1", named("a2a-plan"), 125_000)
      agents.start("t2", teammate("idle-one"), 0)
      agents.stop("t2", "Done.", 1_000)
      agents.start("a1", start, 125_000)
      agents.start("a2", start, 125_000)
      expect(agentsLine(agents.all(), 130_000)).toBe("🤖 topics-plan · a2a-plan · 2 agents working · 1 stalled 2:10")
      for (const id of ["n1", "a1", "a2"]) agents.stop(id, "Done.", 140_000)
      expect([agentsLine(agents.all(), 150_000), agents.working().length]).toEqual([
        "🤖 topics-plan · 1 stalled 2:30",
        1,
      ])
    },
  )

  it(
    "finds a named agent or a teammate by its name in any letter case and by its ID, " +
      "the newest of a name, " +
      "also after it ended, " +
      "and no subagent",
    () => {
      const agents = new Agents()
      agents.start("t1", teammate("reviewer"), 0)
      agents.stop("t1", "Done.", 1_000)
      agents.start("n1", named("Mapper"), 0)
      agents.stop("n1", "Mapped.", 1_000)
      const newer = agents.start("t2", teammate("reviewer"), 2_000)
      agents.start("a1", start, 0)
      expect([
        agents.named("REVIEWER"),
        agents.named("mapper")?.id,
        agents.named("n1")?.name,
        agents.named("a1"),
        agents.named("Explore"),
      ]).toEqual([newer, "n1", "Mapper", undefined, undefined])
    },
  )

  it("writes tokens with one decimal under 100k and times as M:SS or H:MM:SS", () => {
    expect([tokensText(850), tokensText(38_249), tokensText(412_000), tokensText(1_250_000), clock(65_000), clock(3_605_000)]).toEqual(["850 tokens", "38.2k tokens", "412k tokens", "1.2M tokens", "1:05", "1:00:05"])
  })
})
