import {readFileSync} from "fs"
import {setTimeout as sleep} from "timers/promises"
import {parseArgs} from "util"
import {bot} from "simplex-chat"
import {parseConfig} from "./config.js"
import {log, logError, openChannel, poll} from "./channel.js"
import {fetchReleases} from "./releases.js"

async function main(): Promise<void> {
  const {values: {config: path = "config.toml"}} = parseArgs({options: {config: {type: "string"}}})
  const config = parseConfig(readFileSync(path, "utf-8"))
  const [chat, user] = await bot.run({
    profile: {displayName: config.botName, fullName: ""},
    dbOpts: {type: "sqlite", filePrefix: config.dbPrefix},
    options: {createAddress: false},
  })
  const stop = () => chat.close().finally(() => process.exit(0))
  process.once("SIGINT", stop)
  process.once("SIGTERM", stop)
  const channel = await openChannel(chat, user.userId, config.channel)
  let relayActive = await channel.hasActiveRelay()
  if (!relayActive) log("Waiting for a relay of the channel to become active")
  while (!relayActive) {
    await sleep(10_000)
    relayActive = await channel.hasActiveRelay()
  }
  log(`Channel link: ${channel.groupInfo.groupProfile.publicGroup?.groupLink}`)
  const intervalMs = config.pollMinutes * 60_000
  for (;;) await sleep(await poll(channel, () => fetchReleases(config.repository, fetch), intervalMs))
}

main().catch(e => {
  logError("Fatal error", e)
  process.exit(1)
})
