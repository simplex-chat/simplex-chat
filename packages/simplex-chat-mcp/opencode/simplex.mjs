import opencode from "../dist/opencode.js"
import opencode2 from "../dist/opencode2.js"

const host = await Promise.all([import("effect"), import("@opencode/plugin/promise/adapter"), import("@opencode/plugin/promise/tool")]).then(
  ([{Effect}, {fromPromise}, {Error: ToolError}]) => ({Effect, fromPromise, ToolError}),
  () => undefined,
)

const groupAnswer = ({Effect, ToolError}, plugin, input, context) =>
  Effect.promise(signal => plugin.question(input, context, signal)).pipe(Effect.flatMap(answer => ("failure" in answer ? Effect.fail(new ToolError({message: answer.failure})) : Effect.succeed(answer.result))))

const opencode2Plugin = ({Effect, fromPromise, ToolError}) => ({
  id: "simplex",
  effect: context =>
    Effect.gen(function* () {
      const plugin = opencode2.serverPlugin()
      yield* context.tool.transform(editor =>
        editor.update("question", tool => {
          const execute = tool.execute
          tool.execute = (input, call) => Effect.raceFirst(execute(input, call), groupAnswer({Effect, ToolError}, plugin, input, call))
        }),
      )
      yield* fromPromise({id: "simplex", setup: plugin.setup}).effect(context)
    }),
})

export default host === undefined ? {id: "simplex", server: opencode.opencodePlugin} : opencode2Plugin(host)
