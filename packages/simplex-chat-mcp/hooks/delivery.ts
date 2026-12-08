// spec: spec/architecture.md#hooks-delivery
const channelTag = /^<channel source="plugin:simplex:simplex"[^>\n]* to="([^"]+)"[^>\n]*>\n/
// spec: spec/architecture.md#hooks-delivery
const agentLine = "A member of the SimpleX group of this session wrote to you:"
// spec: spec/architecture.md#hooks-delivery
const copyLine = "The SimpleX plugin sent this message to the agents in its to attribute. Do not pass it on."

// spec: spec/architecture.md#hooks-delivery
interface Submitted {
  text: string
  origin: {kind: string}
  context?: readonly string[]
}

// spec: spec/architecture.md#hooks-delivery
type Sent = {isDelivered: true} | {isDelivered: false; reason: string}

// spec: spec/architecture.md#hooks-delivery
interface Engine {
  session: {
    send(args: {to: string; text: string}): Promise<Sent>
    append(args: {message: {type: "user"; content: {type: "text"; text: string}[]}}): Promise<{deny?: string}>
  }
  tool: {
    check(args: {tool: "SendMessage"; input: {to: string; message: string}}): Promise<{decision: "allow" | "ask" | "deny"; reason?: string}>
  }
}

// spec: spec/architecture.md#hooks-delivery
type On = (event: "prompt.submit", hook: ($: Engine, e: Submitted, next: (e: Submitted) => Promise<unknown>) => Promise<unknown>) => unknown

// spec: spec/architecture.md#hooks-delivery
export function register(on: On): void {
  on("prompt.submit", async ($, e, next) => {
    const to = e.origin.kind === "channel" ? channelTag.exec(e.text)?.[1].split(", ") : undefined
    if (to === undefined) return next(e)
    const text = `${agentLine}\n${e.text}`
    const refused: {name: string; reason: string}[] = []
    for (const name of to) {
      const sent = await Promise.resolve()
        .then(() => $.tool.check({tool: "SendMessage", input: {to: name, message: text}}))
        .then(({decision, reason}): Sent | Promise<Sent> => (decision === "allow" ? $.session.send({to: name, text}) : {isDelivered: false, reason: reason ?? decision}))
        .catch((error: unknown): Sent => ({isDelivered: false, reason: reasonOf(error)}))
      if (!sent.isDelivered) refused.push({name, reason: sent.reason})
    }
    const delivered = to.filter(name => !refused.some(failed => failed.name === name))
    if (refused.length > 0) return next({...e, context: [...(e.context ?? []), `The plugin could not send this message to ${refused.map(({name, reason}) => `${name} (${reason})`).join(", ")}. Send it to them.${delivered.length === 0 ? "" : ` It was sent to ${delivered.join(", ")}.`}`]})
    const copy = await Promise.resolve()
      .then(() => $.session.append({message: {type: "user", content: [{type: "text", text: `${copyLine}\n${e.text}`}]}}))
      .catch((error: unknown) => ({deny: reasonOf(error)}))
    if (copy.deny !== undefined) return next({...e, context: [...(e.context ?? []), `The plugin sent this message to ${to.join(", ")}. Do not pass it on.`]})
    return {drop: `forwarded to ${to.map(name => `@${name}`).join(", ")}`}
  })
}

// spec: spec/architecture.md#hooks-delivery
function reasonOf(error: unknown): string {
  return error instanceof Error ? error.message : String(error)
}
