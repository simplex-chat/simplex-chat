import definition from "./rpc.json" with {type: "json"}

const toastMs = 30_000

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
    const watched = (async () => {
      for await (const event of rpc.events.subscribe("state", {signal: controller.signal})) if (event.location?.directory === location.directory) show(event.data)
    })()
    watched.catch(() => undefined)
    show(await rpc.attach({}, {location}))
    return () => controller.abort()
  },
}
