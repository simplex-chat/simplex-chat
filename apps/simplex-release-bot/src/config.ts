import {parse} from "smol-toml"

export type Downloads = "all" | "android"

export interface ChannelConfig {
  name: string
  shortDescription: string
  welcome: string
  comments: boolean
  downloads: Downloads
}

export interface Config {
  botName: string
  dbPrefix: string
  repository: string
  pollMinutes: number
  channel: ChannelConfig
}

export function parseConfig(toml: string): Config {
  const config = parse(toml)
  const text = (key: string) => setting(config, key, (v): v is string => typeof v === "string" && v !== "", "a non-empty string")
  return {
    botName: text("bot.name"),
    dbPrefix: text("bot.db_prefix"),
    repository: text("bot.repository"),
    pollMinutes: setting(config, "bot.poll_minutes", (v): v is number => Number.isInteger(v) && (v as number) > 0, "a positive integer"),
    channel: {
      name: text("channel.name"),
      shortDescription: text("channel.short_description"),
      welcome: text("channel.welcome"),
      comments: setting(config, "channel.comments", (v): v is boolean => typeof v === "boolean", "true or false"),
      downloads: setting(config, "channel.downloads", (v): v is Downloads => v === "all" || v === "android", `"all" or "android"`),
    },
  }
}

function setting<T>(config: Record<string, unknown>, key: string, valid: (v: unknown) => v is T, expected: string): T {
  const [section, name] = key.split(".")
  const value = (config[section] as Record<string, unknown> | undefined)?.[name]
  if (!valid(value)) throw new Error(`${key} in the config must be ${expected}`)
  return value
}
