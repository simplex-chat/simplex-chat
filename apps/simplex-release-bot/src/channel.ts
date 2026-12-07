import {isDeepStrictEqual} from "util"
import {api} from "simplex-chat"
import {CC, T} from "@simplex-chat/types"
import {ChannelConfig, Downloads} from "./config.js"
import {RateLimited, Release, newReleases, releasePost} from "./releases.js"

export type ChatApi = Pick<api.ChatApi, "sendChatCmd" | "apiListGroups" | "apiGetUserServers" | "apiSetGroupCustomData" | "apiUpdateGroupProfile">

const MAX_RELAYS = 3

export class Channel {
  constructor(
    private readonly chat: ChatApi,
    readonly groupInfo: T.GroupInfo,
    private readonly downloads: Downloads,
    public lastReleaseId: number | undefined,
  ) {}

  async hasActiveRelay(): Promise<boolean> {
    const r = await this.chat.sendChatCmd(CC.APIGetGroupRelays.cmdString({groupId: this.groupInfo.groupId}))
    if (r.type !== "groupRelays") throw new api.ChatCommandError("error reading the channel relays", r)
    return r.groupRelays.some(({relayStatus}) => relayStatus === T.RelayStatus.Active)
  }

  async announce(release: Release): Promise<void> {
    const {groupId} = this.groupInfo
    if (!(await this.hasActiveRelay())) throw new Error(`no active relay in the channel to post ${release.tag}`)
    const messages: T.ComposedMessage[] = [{msgContent: {type: "text", text: releasePost(release, this.downloads)}, mentions: {}}]
    const r = await this.chat.sendChatCmd(`/_send #${groupId}(as_group=on) json ${JSON.stringify(messages)}`)
    if (r.type !== "newChatItems") throw new api.ChatCommandError(`error posting ${release.tag}`, r)
    await this.chat.apiSetGroupCustomData(groupId, {releaseBot: {lastReleaseId: release.id}})
    this.lastReleaseId = release.id
  }
}

export async function openChannel(chat: ChatApi, userId: number, config: ChannelConfig): Promise<Channel> {
  const owned = (await chat.apiListGroups(userId)).filter(g => g.useRelays && g.membership.memberRole === T.GroupMemberRole.Owner)
  if (owned.length > 1) throw new Error(`the bot owns ${owned.length} channels: ${owned.map(g => g.groupId).join(", ")}`)
  const [groupInfo] = owned
  return groupInfo
    ? new Channel(chat, await updateProfile(chat, groupInfo, config), config.downloads, lastReleaseId(groupInfo))
    : new Channel(chat, await createChannel(chat, userId, config), config.downloads, undefined)
}

async function createChannel(chat: ChatApi, userId: number, config: ChannelConfig): Promise<T.GroupInfo> {
  const relayIds = (await chat.apiGetUserServers(userId))
    .filter(({operator}) => operator?.enabled ?? true)
    .flatMap(({chatRelays}) => chatRelays)
    .filter(({enabled, deleted}) => enabled && !deleted)
    .map(({chatRelayId}) => chatRelayId)
    .slice(0, MAX_RELAYS)
  if (relayIds.length === 0) throw new Error("no enabled chat relays to create the channel")
  const r = await chat.sendChatCmd(CC.APINewPublicGroup.cmdString({userId, incognito: false, relayIds, groupProfile: channelProfile(config)}))
  if (r.type !== "publicGroupCreated") throw new api.ChatCommandError("error creating the channel", r)
  return r.groupInfo
}

async function updateProfile(chat: ChatApi, groupInfo: T.GroupInfo, config: ChannelConfig): Promise<T.GroupInfo> {
  const profile = channelProfile(config, groupInfo.groupProfile)
  return isDeepStrictEqual(profile, groupInfo.groupProfile) ? groupInfo : chat.apiUpdateGroupProfile(groupInfo.groupId, profile)
}

function channelProfile({name, shortDescription, welcome, comments}: ChannelConfig, profile?: T.GroupProfile): T.GroupProfile {
  const preferences = profile?.groupPreferences
  return {
    fullName: "",
    ...profile,
    displayName: name,
    shortDescr: shortDescription,
    description: welcome,
    groupPreferences: {
      ...preferences,
      history: {...preferences?.history, enable: T.GroupFeatureEnabled.On},
      support: {...preferences?.support, enable: T.GroupFeatureEnabled.Off},
      comments: {...preferences?.comments, enable: comments ? T.GroupFeatureEnabled.On : T.GroupFeatureEnabled.Off},
    },
  }
}

function lastReleaseId({customData}: T.GroupInfo): number | undefined {
  const id = (customData as {releaseBot?: {lastReleaseId?: unknown}} | undefined)?.releaseBot?.lastReleaseId
  return typeof id === "number" ? id : undefined
}

export async function poll(channel: Channel, releases: () => Promise<Release[]>, intervalMs: number): Promise<number> {
  try {
    for (const release of newReleases(await releases(), channel.lastReleaseId)) {
      await channel.announce(release)
      log(`Posted ${release.tag}: ${release.url}`)
    }
    return intervalMs
  } catch (e) {
    if (!(e instanceof RateLimited)) {
      logError("Release check failed", e)
      return intervalMs
    }
    log(e.message)
    return Math.max(intervalMs, e.waitMs)
  }
}

export function log(message: string): void {
  console.log(`[${new Date().toISOString()}] ${message}`)
}

export function logError(message: string, error: unknown): void {
  console.error(`[${new Date().toISOString()}] ERROR: ${message}`, error)
}
