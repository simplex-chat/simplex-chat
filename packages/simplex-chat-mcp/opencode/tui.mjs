import definition from "./rpc.json" with {type: "json"}

const toastMs = 30_000
const firstRetryMs = 1_000
const lastRetryMs = 30_000

const pause = ms => new Promise(resolve => setTimeout(resolve, ms))

export default {
  id: "simplex",
  tui: async () => undefined,
  setup: async context => {
    const location = context.location ?? context.data.location.default()
    const rpc = context.client.rpc(definition)
    const controller = new AbortController()
    const shown = {}
    const show = ({session, notice}) => {
      if (notice !== undefined && notice !== shown.notice) context.ui.toast.show({title: "SimpleX", message: notice, variant: "info", duration: toastMs})
      if (session !== undefined && session !== shown.session && context.ui.router.current().type === "home") context.ui.router.navigate({type: "session", sessionID: session})
      Object.assign(shown, {session, notice})
    }
    const watch = async () => {
      while (!controller.signal.aborted) {
        try {
          for await (const event of rpc.events.subscribe("state", {signal: controller.signal})) if (event.location?.directory === location.directory) show(event.data)
        } catch {}
        await pause(firstRetryMs)
      }
    }
    const attach = async () => {
      for (let delay = firstRetryMs; !controller.signal.aborted; delay = Math.min(delay * 2, lastRetryMs)) {
        try {
          return show(await rpc.attach({}, {location, signal: controller.signal}))
        } catch {
          await pause(delay)
        }
      }
    }
    watch()
    attach()
    return () => controller.abort()
  },
}
