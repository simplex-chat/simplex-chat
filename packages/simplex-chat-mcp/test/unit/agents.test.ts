import {Agents, agentsLine, applyJournal, cardText, clock, tokensText} from "../../src/agents"

const start = {role: "subagent" as const, type: "Explore", description: "find the suspend callers", toolUse: "toolu_1", transcript: "/t/agent-a1.jsonl"}
const teammate = (name: string) => ({role: "teammate" as const, name, description: "Review the diff", transcript: `/t/agent-${name}.jsonl`})
const named = (name: string) => ({role: "named" as const, name, description: "Map the callers", toolUse: "toolu_9", transcript: `/t/agent-${name}.jsonl`})
const journal = (lines: object[]): string[] => lines.map(line => JSON.stringify(line))
const at1352 = Date.UTC(2026, 11, 7, 13, 52)

describe("agents", () => {
  it("shows a working agent's steps and tokens unless 0, start time in UTC and its last step, the same at a later time", () => {
    const agents = new Agents()
    const agent = agents.start("a1", start, at1352)
    agent.tokens = 0
    const posted = cardText(agent, at1352)
    agent.tokens = 5_000
    const answering = cardText(agent, at1352)
    agents.step("a1", {id: "s1", text: "📖 Read SuspendChat.swift"}, at1352 + 1_000)
    agent.tokens = 38_200
    expect([posted, answering, ...[67_000, 299_000].map(ms => cardText(agent, at1352 + ms))]).toEqual([
      "!- 🤖 Explore · find the suspend callers!\n!- since 13:52 UTC!",
      "!- 🤖 Explore · find the suspend callers!\n!- 5.0k tokens · since 13:52 UTC!",
      "!- 🤖 Explore · find the suspend callers!\n!- 1 step · 38.2k tokens · since 13:52 UTC · last: 📖 Read SuspendChat.swift!",
      "!- 🤖 Explore · find the suspend callers!\n!- 1 step · 38.2k tokens · since 13:52 UTC · last: 📖 Read SuspendChat.swift!",
    ])
  })

  it("shows an agent stalled 2 minutes after its last step ended, and 10 minutes while a step runs, with the time of its last step in place of its time", () => {
    const agents = new Agents()
    const agent = agents.start("a1", start, 0)
    agents.step("a1", {id: "s1", text: "💻 cabal build"}, 0)
    const running = cardText(agent, 590_000)
    agents.step("a1", {id: "s1", text: "💻 cabal build", end: true}, 600_000)
    expect([running, cardText(agent, 730_000)]).toEqual(["!- 🤖 Explore · find the suspend callers!\n!- 1 step · since 00:00 UTC · last: 💻 cabal build!", "!- 🤖 Explore · find the suspend callers!\n!- 1 step · ⚠️ no step since 00:10 UTC · last: 💻 cabal build!"])
  })

  it("shows an ended agent with its status, time, steps and tokens of its task, and its report with ǃ for each !", () => {
    const agents = new Agents()
    const agent = agents.start("a1", start, 0)
    agents.report("a1", "Found 6 callers!")
    agents.stop("a1", "Done.", 160_000)
    agents.task({toolUse: "toolu_1", status: "completed", tokens: 61_500, steps: 22, ms: 160_000}, 161_000)
    expect(cardText(agent, 200_000)).toBe("!- 🤖 Explore · find the suspend callers · ✅ 2:40 · 22 steps · 61.5k tokens!\n!- Found 6 callersǃ!")
  })

  it("shows a working workflow's start time in UTC, and an ended one's time, phases in order of their first agent and tokens", () => {
    const agents = new Agents()
    const workflow = agents.workflow({toolUse: "toolu_2", run: "wf_1", name: "review-changes", folder: "/t/wf_1"}, 0)
    applyJournal(workflow, journal([{type: "launched"}, {type: "started", key: "k1", agentId: "b1", phase: "Review"}, {type: "result", key: "k1", agentId: "b1"}, {type: "started", key: "k2", agentId: "b2", phase: "Verify"}, {type: "started", key: "k3", agentId: "b3", phase: "Verify"}]))
    workflow.tokens.set("b1", 400_000).set("b2", 12_000)
    const working = cardText(workflow, 390_000)
    agents.task({toolUse: "toolu_2", status: "completed"}, 390_000)
    expect([working, cardText(workflow, 390_000)]).toEqual(["!- ⚙️ review-changes · since 00:00 UTC!", "!- ⚙️ review-changes · ✅ 6:30 · Review 1/1 · Verify 0/2 · 412k tokens!"])
  })

  it("counts working agents, the agents of workflows and stalled agents, with the start of the longest stall, unchanged while it lasts, and each workflow's phase", () => {
    const agents = new Agents()
    agents.start("a1", start, 0)
    agents.start("a2", start, 125_000)
    const workflow = agents.workflow({toolUse: "toolu_2", run: "wf_1", name: "review", folder: "/t/wf_1"}, 0)
    applyJournal(workflow, journal([{type: "started", key: "k1", agentId: "b1", phase: "Verify"}]))
    expect([130_000, 240_000].map(now => agentsLine(agents.all(), now))).toEqual(["🤖 3 agents working · 1 stalled since 00:00 UTC · ⚙️ review Verify 0/1", "🤖 3 agents working · 1 stalled since 00:00 UTC · ⚙️ review Verify 0/1"])
  })

  it("shows a named agent and a teammate with @NAME, an idle teammate with the time it went idle in UTC, its steps and tokens, without a clock or a stall, and an ended one with ✅ and the first line of its last text", () => {
    const agents = new Agents()
    const reviewer = agents.start("t1", teammate("reviewer"), at1352 - 60_000)
    agents.step("t1", {id: "s1", text: "📖 Read hub.ts"}, at1352 - 30_000)
    reviewer.tokens = 74_200
    const mapper = agents.start("n1", named("code mapper"), 0)
    expect([cardText(reviewer, at1352), cardText(mapper, 5_000)]).toEqual(["!- 🤖 @reviewer · Review the diff!\n!- 1 step · 74.2k tokens · since 13:51 UTC · last: 📖 Read hub.ts!", "!- 🤖 @'code mapper' · Map the callers!\n!- since 00:00 UTC!"])
    agents.stop("t1", "Two issues in hub.ts:\nthe card edit drops its priority.", at1352)
    agents.stop("n1", "\nMapped 6 callers.\nDetails follow.", 160_000)
    expect([cardText(reviewer, at1352 + 900_000), cardText(mapper, 200_000)]).toEqual(["!- 🤖 @reviewer · Review the diff!\n!- idle since 13:52 UTC · 1 step · 74.2k tokens!", "!- 🤖 @'code mapper' · Map the callers · ✅ 2:40 · 0 steps!\n!- Mapped 6 callers.!"])
  })

  it("resumes an idle teammate at a newer event on the same card, keeps it at an older one and at a stop, refreshes its idle time at a newer stop, ignores an older stop, and starts a new card for one posted 23 hours earlier", () => {
    const agents = new Agents()
    const reviewer = agents.start("t1", teammate("reviewer"), 1_000)
    agents.stop("t1", "Done.", 5_000)
    expect([agents.start("t1", teammate("reviewer"), 4_000), reviewer.run]).toEqual([reviewer, {state: "idle", since: 5_000}])
    agents.step("t1", {id: "s1", text: "💻 npm test"}, 4_500)
    agents.stop("t1", "Done again.", 4_800)
    expect([reviewer.run, reviewer.steps]).toEqual([{state: "idle", since: 5_000}, 0])
    expect([agents.start("t1", teammate("reviewer"), 6_000, true), reviewer.run]).toEqual([reviewer, {state: "idle", since: 5_000}])
    agents.stop("t1", "Done again.", 6_000)
    expect(reviewer.run).toEqual({state: "idle", since: 6_000})
    expect(agents.start("t1", teammate("reviewer"), 7_000)).toBe(reviewer)
    expect([reviewer.run, reviewer.startedAt]).toEqual([{state: "working"}, 7_000])
    const later = agents.start("t1", teammate("reviewer"), 1_000 + 23 * 3_600_000, true)
    expect([later === reviewer, later.run, later.postedAt]).toEqual([false, {state: "working"}, 1_000 + 23 * 3_600_000])
  })

  it("starts a new card for a named agent or a teammate whose card ended, at any newer event, as for a subagent, and keeps the ended card at an older event and at the one turn end that follows a teammate's shutdown", () => {
    const agents = new Agents()
    const mapper = agents.start("n1", named("mapper"), 1_000)
    agents.stop("n1", "Mapped.", 2_000)
    expect(agents.start("n1", named("mapper"), 1_500)).toBe(mapper)
    const resumed = agents.start("n1", named("mapper"), 2_500, true)
    expect([resumed === mapper, resumed.run, resumed.postedAt, mapper.run.state]).toEqual([false, {state: "working"}, 2_500, "ended"])
    const reviewer = agents.start("t1", teammate("reviewer"), 1_000)
    agents.shutdown("t1", 2_000)
    expect(agents.start("t1", teammate("reviewer"), 2_100, true)).toBe(reviewer)
    agents.stop("t1", "Bye.", 2_100)
    const answered = agents.start("t1", teammate("reviewer"), 9_000, true)
    expect([answered === reviewer, answered.run, reviewer.run]).toEqual([false, {state: "working"}, {state: "ended", end: {status: "completed", at: 2_000}}])
    const tester = agents.start("t2", teammate("tester"), 1_000)
    agents.endAll(3_000)
    expect(agents.start("t2", teammate("tester"), 4_000, true) === tester).toBe(false)
  })

  it("keeps a named agent's or a teammate's text to post as its result, none for a blank text or a subagent's, tells a text that repeats it, and ends a teammate at its shutdown, also before a later stop, with its last text", () => {
    const agents = new Agents()
    const reviewer = agents.start("t1", teammate("reviewer"), 0)
    agents.start("a1", start, 0)
    expect([agents.newText("t1", "Two issues."), agents.newText("t1", " \n"), agents.newText("a1", "Found it."), agents.newText("t2", "Hi")]).toEqual([reviewer, undefined, undefined, undefined])
    expect([agents.repeats("t1", " Two issues.\n"), agents.repeats("t1", "Three issues.")]).toEqual([true, false])
    expect(agents.newText("t1", "Fixed both.")).toBe(reviewer)
    expect(agents.shutdown("t1", 2_000)).toBe(reviewer)
    agents.stop("t1", "Bye.", 3_000)
    expect(cardText(reviewer, 4_000)).toBe("!- 🤖 @reviewer · Review the diff · ✅ 0:02 · 0 steps!\n!- Fixed both.!")
    expect([agents.shutdown("t1", 5_000), agents.shutdown("a1", 5_000)]).toEqual([undefined, undefined])
  })

  it("holds a named agent's messages to Claude until their turn ends, releases the newest at an end without a final text, drops them at an end with one, which is the turn's post, and holds nothing of a subagent", () => {
    const agents = new Agents()
    agents.start("t1", teammate("reviewer"), 0)
    agents.start("a1", start, 0)
    agents.hold("t1", "Draft.", 2_000)
    agents.hold("t1", "Two issues.", 3_000)
    agents.hold("t1", "Older.", 2_500)
    agents.hold("a1", "Found it.", 2_000)
    const held = agents.release()
    const blank = agents.endTurn("t1", "", 4_000)
    agents.endTurn("a1", "", 4_000)
    const ended = agents.release()
    agents.hold("t1", "Fixed both.", 5_000)
    const final = agents.endTurn("t1", " Fixed both issues.\n", 6_000)
    expect([held, blank, ended, final, agents.release()]).toEqual([[], false, [{id: "t1", text: "Two issues."}], true, []])
  })

  it("releases a message that arrives after the end of its turn when it is newer than the turn's post, keeps the next turn's message that arrives before the end, and keeps the newest end", () => {
    const agents = new Agents()
    agents.start("t1", teammate("reviewer"), 0)
    agents.endTurn("t1", "", 3_000)
    agents.hold("t1", "Report.", 2_000)
    const late = agents.release()
    agents.hold("t1", "Older report.", 1_500)
    const older = agents.release()
    agents.hold("t1", "Newer report.", 2_500)
    const newer = agents.release()
    agents.endTurn("t1", "Done.", 5_000)
    agents.hold("t1", "Second report.", 4_000)
    const answered = agents.release()
    agents.hold("t1", "Draft.", 5_500)
    agents.hold("t1", "Next.", 8_000)
    agents.endTurn("t1", "", 7_000)
    const next = agents.release()
    agents.endTurn("t1", "Done again.", 6_000)
    agents.hold("t1", "Third report.", 6_500)
    const newest = agents.release()
    expect([late, older, newer, answered, next, newest].map(posts => posts.map(({text}) => text))).toEqual([["Report."], [], ["Newer report."], [], ["Draft."], ["Third report."]])
  })

  it("closes only an open turn at an end without the agent's own stop: one that started after the agent's newest end", () => {
    const agents = new Agents()
    agents.start("n1", named("mapper"), 1_000)
    agents.endTurn("n1", "Mapped.", 3_000)
    agents.closeTurn("n1", 4_000)
    agents.hold("n1", "Late.", 2_000)
    const stopped = agents.release()
    agents.start("n2", named("tester"), 1_000)
    agents.hold("n2", "Tests pass.", 2_000)
    agents.closeTurn("n2", 4_000)
    const failed = agents.release()
    agents.start("t1", teammate("reviewer"), 1_000)
    agents.endTurn("t1", "", 3_000)
    agents.stop("t1", "", 3_000)
    agents.start("t1", teammate("reviewer"), 5_000)
    agents.closeTurns(6_000)
    agents.hold("t1", "Late report.", 5_500)
    expect([stopped, failed, agents.release()]).toEqual([[], [{id: "n2", text: "Tests pass."}], [{id: "t1", text: "Late report."}]])
  })

  it("releases a message once, keeps no message older than the newest end, and releases nothing of an earlier turn at a later end without text", () => {
    const agents = new Agents()
    agents.start("t1", teammate("reviewer"), 1_000)
    agents.hold("t1", "Turn one.", 2_000)
    agents.endTurn("t1", "", 3_000)
    const one = agents.release()
    agents.endTurn("t1", "", 6_000)
    expect([one, agents.release(), agents["turns"].get("t1")?.held]).toEqual([[{id: "t1", text: "Turn one."}], [], []])
  })

  it("releases a message of the next turn that arrives before the end at the next end", () => {
    const agents = new Agents()
    agents.start("t1", teammate("reviewer"), 1_000)
    agents.hold("t1", "Next.", 8_000)
    agents.endTurn("t1", "", 7_000)
    const first = agents.release()
    agents.endTurn("t1", "", 9_000)
    expect([first, agents.release()]).toEqual([[], [{id: "t1", text: "Next."}]])
  })

  it("keeps the agent's newest post across an end without text, so a message of an earlier turn that arrives after that end is dropped", () => {
    const agents = new Agents()
    agents.start("t1", teammate("reviewer"), 1_000)
    agents.endTurn("t1", "Two issues.", 3_000)
    agents.endTurn("t1", "", 6_000)
    agents.hold("t1", "Report.", 2_000)
    const earlier = agents.release()
    agents.hold("t1", "Second turn's report.", 4_000)
    expect([earlier, agents.release()]).toEqual([[], [{id: "t1", text: "Second turn's report."}]])
  })

  it("names the working named agents and teammates, then counts the working subagents and the agents of workflows, and names or counts no idle teammate, also not as stalled", () => {
    const agents = new Agents()
    agents.start("t1", teammate("topics-plan"), 0)
    agents.start("n1", named("a2a-plan"), 125_000)
    agents.start("t2", teammate("idle-one"), 0)
    agents.stop("t2", "Done.", 1_000)
    agents.start("a1", start, 125_000)
    agents.start("a2", start, 125_000)
    expect(agentsLine(agents.all(), 130_000)).toBe("🤖 topics-plan · a2a-plan · 2 agents working · 1 stalled since 00:00 UTC")
    for (const id of ["n1", "a1", "a2"]) agents.stop(id, "Done.", 140_000)
    expect([agentsLine(agents.all(), 150_000), agents.working().length]).toEqual(["🤖 topics-plan · 1 stalled since 00:00 UTC", 1])
  })

  it("finds a named agent or a teammate by its name in any letter case and by its ID, the newest of a name, also after it ended, and no subagent", () => {
    const agents = new Agents()
    agents.start("t1", teammate("reviewer"), 0)
    agents.stop("t1", "Done.", 1_000)
    agents.start("n1", named("Mapper"), 0)
    agents.stop("n1", "Mapped.", 1_000)
    const newer = agents.start("t2", teammate("reviewer"), 2_000)
    agents.start("a1", start, 0)
    expect([agents.named("REVIEWER"), agents.named("mapper")?.id, agents.named("n1")?.name, agents.named("a1"), agents.named("Explore")]).toEqual([newer, "n1", "Mapper", undefined, undefined])
  })

  it("writes tokens with one decimal under 100k and times as M:SS or H:MM:SS", () => {
    expect([tokensText(850), tokensText(38_249), tokensText(412_000), tokensText(1_250_000), clock(65_000), clock(3_605_000)]).toEqual(["850 tokens", "38.2k tokens", "412k tokens", "1.2M tokens", "1:05", "1:00:05"])
  })
})
