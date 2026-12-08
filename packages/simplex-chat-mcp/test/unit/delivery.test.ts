import {register} from "../../hooks/delivery"

type Hook = Parameters<Parameters<typeof register>[0]>[1]
type Engine = Parameters<Hook>[0]
type Submitted = Parameters<Hook>[1]

const tag = (to: string) => `<channel source="plugin:simplex:simplex" from="alice" item="36921" reply_to="36918" to="${to}">\n> Two issues in hub.ts\nIs the second one covered?\n</channel>`
const agentText = (to: string) => `A member of the SimpleX group of this session wrote to you:\n${tag(to)}`
const copy = (to: string) => `The SimpleX plugin sent this message to the agents in its to attribute. Do not pass it on.\n${tag(to)}`

function hooked(answers: {[name: string]: unknown} = {}, append: unknown = {message: {}, uuid: "u1"}, verdicts: {[name: string]: unknown} = {}) {
  let hook: Hook | undefined
  register((event, registered) => {
    expect(event).toBe("prompt.submit")
    hook = registered
  })
  const checked: unknown[] = []
  const sent: {to: string; text: string}[] = []
  const appended: unknown[] = []
  const passed: Submitted[] = []
  const $ = {
    tool: {
      check: async (args: {input: {to: string}}) => {
        checked.push(args)
        const verdict = verdicts[args.input.to] ?? {decision: "allow"}
        if (verdict instanceof Error) throw verdict
        return verdict
      },
    },
    session: {
      send: async (args: {to: string; text: string}) => {
        sent.push(args)
        const answer = answers[args.to] ?? {isDelivered: true}
        if (answer instanceof Error) throw answer
        return answer
      },
      append: async (args: unknown) => {
        appended.push(args)
        if (append instanceof Error) throw append
        return append
      },
    },
  } as unknown as Engine
  const submit = (e: Submitted) =>
    hook!($, e, async next => {
      passed.push(next)
      return {text: next.text}
    })
  return {checked, sent, appended, passed, submit}
}

describe("delivery hooks module", () => {
  it("sends the agent's text to each agent of to in order, appends Claude's copy, and drops the prompt with forwarded to @A, @B", async () => {
    const {sent, appended, passed, submit} = hooked()
    const result = await submit({text: tag("reviewer, tester"), origin: {kind: "channel"}})
    expect(sent).toEqual([{to: "reviewer", text: agentText("reviewer, tester")}, {to: "tester", text: agentText("reviewer, tester")}])
    expect(appended).toEqual([{message: {type: "user", content: [{type: "text", text: copy("reviewer, tester")}]}}])
    expect([result, passed]).toEqual([{drop: "forwarded to @reviewer, @tester"}, []])
  })

  it("passes on a prompt of another origin, of another channel and without to, unchanged", async () => {
    const {sent, passed, submit} = hooked()
    const prompts = [
      {text: tag("reviewer"), origin: {kind: "composer"}},
      {text: tag("reviewer").replace("plugin:simplex:simplex", "plugin:other:other"), origin: {kind: "channel"}},
      {text: '<channel source="plugin:simplex:simplex" from="alice" item="1">\nhi\n</channel>', origin: {kind: "channel"}},
    ]
    for (const prompt of prompts) await submit(prompt)
    expect([sent, passed]).toEqual([[], prompts])
  })

  it("passes on the prompt with a context line naming the agents that a refused or rejected send did not reach and those it reached, and appends no copy", async () => {
    const {sent, appended, passed, submit} = hooked({tester: {isDelivered: false, reason: "No agent named tester"}, coder: new Error("not running")})
    await submit({text: tag("reviewer, tester, coder"), origin: {kind: "channel"}, context: ["earlier"]})
    expect([sent.map(({to}) => to), appended]).toEqual([["reviewer", "tester", "coder"], []])
    expect(passed).toEqual([{text: tag("reviewer, tester, coder"), origin: {kind: "channel"}, context: ["earlier", "The plugin could not send this message to tester (No agent named tester), coder (not running). Send it to them. It was sent to reviewer."]}])
  })

  it("checks each send before it and sends nothing to an agent whose send Claude Code would ask about or deny, or when the check rejects, and passes on the prompt with the context line", async () => {
    const {checked, sent, passed, submit} = hooked({}, undefined, {tester: {decision: "ask", reason: "Message to another agent requires classifier review."}, coder: {decision: "deny"}, writer: new Error("no tool.check")})
    await submit({text: tag("reviewer, tester, coder, writer"), origin: {kind: "channel"}})
    expect(checked).toEqual(["reviewer", "tester", "coder", "writer"].map(to => ({tool: "SendMessage", input: {to, message: agentText("reviewer, tester, coder, writer")}})))
    expect(sent.map(({to}) => to)).toEqual(["reviewer"])
    expect(passed.map(({context}) => context)).toEqual([["The plugin could not send this message to tester (Message to another agent requires classifier review.), coder (deny), writer (no tool.check). Send it to them. It was sent to reviewer."]])
  })

  it("passes on the prompt with a context line in a Claude Code without $.tool.check, and in one with $.session.send but without $.session.append, so the message is sent once", async () => {
    let hook: Hook | undefined
    register((_, registered) => {
      hook = registered
    })
    const contexts: unknown[] = []
    const submit = ($: unknown) => hook!($ as Engine, {text: tag("reviewer"), origin: {kind: "channel"}}, async next => contexts.push(next.context))
    const sent: string[] = []
    await submit({session: {}})
    await submit({tool: {check: async () => ({decision: "allow"})}, session: {send: async ({to}: {to: string}) => (sent.push(to), {isDelivered: true})}})
    expect(sent).toEqual(["reviewer"])
    expect(contexts).toEqual([[expect.stringMatching(/^The plugin could not send this message to reviewer \(.+\)\. Send it to them\.$/)], ["The plugin sent this message to reviewer. Do not pass it on."]])
  })

  it("passes on the prompt with a context line that the agents got the message when Claude Code denies or rejects the copy", async () => {
    for (const append of [{deny: "a policy plugin refused it"}, new Error("no loop")]) {
      const {passed, submit} = hooked({}, append)
      await submit({text: tag("reviewer"), origin: {kind: "channel"}})
      expect(passed.map(({context}) => context)).toEqual([["The plugin sent this message to reviewer. Do not pass it on."]])
    }
  })
})
