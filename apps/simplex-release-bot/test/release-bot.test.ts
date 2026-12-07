import {readFileSync} from "fs"
import {describe, expect, test, vi} from "vitest"
import {ChatResponse, T} from "@simplex-chat/types"
import {ChannelConfig, parseConfig} from "../src/config.js"
import {Channel, ChatApi, openChannel, poll} from "../src/channel.js"
import {Fetch, RateLimited, Release, fetchReleases, newReleases, parseReleases, releasePost} from "../src/releases.js"

vi.spyOn(console, "log").mockImplementation(() => {})
vi.spyOn(console, "error").mockImplementation(() => {})

interface Recorded {
  url: string
  status: number
  headers: Record<string, string>
  body: unknown
}

function recorded(name: string): Recorded {
  return JSON.parse(readFileSync(new URL(`fixtures/${name}`, import.meta.url), "utf-8"))
}

function replay({status, headers, body}: Recorded): Response {
  return new Response(JSON.stringify(body), {status, headers})
}

const [v717, v716] = parseReleases(recorded("simplex-chat-releases.json").body)

const notes = [
  "Internal build of https://github.com/simplex-chat/simplex-chat/commit/32095e85f1943bef02a0aa70db5f4a59d0401dc1",
  "",
  "Android 7.2 (402), desktop 7.2 (179), iOS 7.2 (376)",
  "",
  "Changes since 7.2-178:",
  "- mcp: /goal in session groups, worked on until Claude reports the result (https://github.com/simplex-chat/simplex-chat/pull/8479)",
  "- store: wallet screening of paid names (https://github.com/simplex-chat/simplex-chat/pull/8476)",
  "All changes: https://github.com/simplex-chat/simplex-chat/compare/c98fb47cbcd0c2236b914c57f6ba6e0c8fc4fb6b...32095e85f1943bef02a0aa70db5f4a59d0401dc1",
].join("\n")

const internal: Release = {...v716, notes}

const example = readFileSync(new URL("../config.toml.example", import.meta.url), "utf-8")

const channelConfig: ChannelConfig = parseConfig(example).channel

describe("config", () => {
  test("the example config has every setting", () => {
    expect(parseConfig(example)).toEqual({
      botName: "SimpleX Release Bot",
      dbPrefix: "/data/simplex",
      repository: "simplex-chat/simplex-chat-test",
      pollMinutes: 5,
      channel: {
        name: "SimpleX Test Builds",
        shortDescription: "New SimpleX Chat builds for testers, with what changed",
        welcome: expect.stringMatching(/^New SimpleX Chat builds for testing are posted here .*\n\niOS builds are available to the team in TestFlight\.$/s),
        comments: false,
        downloads: "all",
      },
    })
  })

  test("a missing or invalid setting is named", () => {
    expect(() => parseConfig(example.replace(/^poll_minutes = 5\n/m, ""))).toThrow("bot.poll_minutes in the config must be a positive integer")
    expect(() => parseConfig(example.replace(`downloads = "all"`, `downloads = "apks"`))).toThrow(`channel.downloads in the config must be "all" or "android"`)
    expect(() => parseConfig(example.replace("comments = false", `comments = "no"`))).toThrow("channel.comments in the config must be true or false")
  })
})

describe("GitHub releases", () => {
  test("releases are requested without a token and parsed from the recorded response", async () => {
    const requests: [string, RequestInit][] = []
    const fetch: Fetch = async (url, init) => {
      requests.push([url, init])
      return replay(recorded("simplex-chat-releases.json"))
    }
    expect(await fetchReleases("simplex-chat/simplex-chat", fetch)).toEqual([v717, v716])
    expect(requests.map(([url]) => url)).toEqual(["https://api.github.com/repos/simplex-chat/simplex-chat/releases?per_page=10"])
    expect(requests[0][1].headers).toEqual({"accept": "application/vnd.github+json", "user-agent": "simplex-release-bot", "x-github-api-version": "2022-11-28"})
    expect(v717).toMatchObject({id: 472304306, tag: "v7.1.7", url: "https://github.com/simplex-chat/simplex-chat/releases/tag/v7.1.7"})
    expect(v717.assets).toContainEqual({name: "simplex.apk", url: "https://github.com/simplex-chat/simplex-chat/releases/download/v7.1.7/simplex.apk"})
  })

  test("simplex-chat-test without releases gives none", async () => {
    const response = recorded("simplex-chat-test-releases.json")
    const urls: string[] = []
    const fetch: Fetch = async url => {
      urls.push(url)
      return replay(response)
    }
    expect(await fetchReleases("simplex-chat/simplex-chat-test", fetch)).toEqual([])
    expect(urls).toEqual([response.url])
  })

  test("a rate limit gives the wait until its reset, by the server's clock", async () => {
    const limited = new Response("{}", {
      status: 403,
      headers: {"date": "Mon, 07 Dec 2026 14:54:37 GMT", "x-ratelimit-remaining": "0", "x-ratelimit-reset": String(Date.parse("2026-12-07T15:20:00Z") / 1000)},
    })
    const retry = new Response("{}", {status: 429, headers: {"retry-after": "60"}})
    for (const [response, waitMs] of [[limited, 1_523_000], [retry, 60_000]] as const) {
      const error = await fetchReleases("simplex-chat/simplex-chat-test", async () => response).catch(e => e)
      expect(error).toBeInstanceOf(RateLimited)
      expect(error.waitMs).toBe(waitMs)
    }
  })

  test("another failed request is an error", async () => {
    await expect(fetchReleases("simplex-chat/simplex-chat-test", async () => new Response("{}", {status: 403}))).rejects.toThrow("GitHub API: HTTP 403 for the releases of simplex-chat/simplex-chat-test")
    await expect(fetchReleases("simplex-chat/simplex-chat-test", async () => new Response(`{"message": "x"}`))).rejects.toThrow("GitHub API: the releases are not a list")
  })

  test("the first start posts the newest release, and later starts the newer ones, oldest first", () => {
    expect(newReleases([v717, v716], undefined)).toEqual([v717])
    expect(newReleases([v717, v716], v716.id - 1)).toEqual([v716, v717])
    expect(newReleases([v717, v716], v716.id)).toEqual([v717])
    expect(newReleases([v717, v716], v717.id)).toEqual([])
    expect(newReleases([], undefined)).toEqual([])
  })

  test("a post has the tag, the release page, the notes and the downloads of each platform", () => {
    const download = (name: string) => `https://github.com/simplex-chat/simplex-chat/releases/download/v7.1.6/${name}`
    expect(releasePost(internal, "all")).toBe([
      "*v7.1.6*",
      "https://github.com/simplex-chat/simplex-chat/releases/tag/v7.1.6",
      "",
      notes,
      "",
      `Android: [64-bit](${download("simplex.apk")}), [32-bit](${download("simplex-armv7a.apk")})`,
      `Windows: [x86_64](${download("simplex-desktop-windows-x86_64.msi")})`,
      `macOS: [Apple silicon](${download("simplex-desktop-macos-aarch64.dmg")}), [Intel](${download("simplex-desktop-macos-x86_64.dmg")})`,
      `Linux AppImage: [x86_64](${download("simplex-desktop-x86_64.AppImage")}), [aarch64](${download("simplex-desktop-aarch64.AppImage")})`,
      `Ubuntu 22.04: [x86_64](${download("simplex-desktop-ubuntu-22_04-x86_64.deb")}), [aarch64](${download("simplex-desktop-ubuntu-22_04-aarch64.deb")})`,
      `Ubuntu 24.04: [x86_64](${download("simplex-desktop-ubuntu-24_04-x86_64.deb")}), [aarch64](${download("simplex-desktop-ubuntu-24_04-aarch64.deb")})`,
    ].join("\n"))
  })

  test("a post lists only the packages of the release", () => {
    expect(releasePost(v717, "all")).toContain("\nmacOS: [Apple silicon](https://github.com/simplex-chat/simplex-chat/releases/download/v7.1.7/simplex-desktop-macos-aarch64.dmg)\n")
    const apks = {...internal, assets: internal.assets.filter(({name}) => name.endsWith(".apk"))}
    expect(releasePost(apks, "all").split("\n").slice(-1)[0]).toMatch(/^Android: /)
    expect(releasePost({...internal, notes: "", assets: []}, "all")).toBe("*v7.1.6*\nhttps://github.com/simplex-chat/simplex-chat/releases/tag/v7.1.6")
  })

  test("a post with Android downloads lists the APKs only", () => {
    const post = releasePost(internal, "android")
    expect(post.endsWith(`${notes}\n\nAndroid: [64-bit](https://github.com/simplex-chat/simplex-chat/releases/download/v7.1.6/simplex.apk), [32-bit](https://github.com/simplex-chat/simplex-chat/releases/download/v7.1.6/simplex-armv7a.apk)`)).toBe(true)
  })
})

const USER_ID = 1

function group(groupId: number, {useRelays = true, role = T.GroupMemberRole.Owner, customData = undefined as object | undefined, groupProfile = undefined as T.GroupProfile | undefined} = {}): T.GroupInfo {
  return {
    groupId,
    useRelays,
    membership: {memberRole: role},
    customData,
    groupProfile: groupProfile ?? {displayName: "news", fullName: "", publicGroup: {groupType: T.GroupType.Channel, groupLink: `https://smp5.simplex.im/g#${groupId}`, publicGroupId: `id${groupId}`}},
  } as T.GroupInfo
}

function relay(chatRelayId: number, enabled = true, deleted = false): T.UserChatRelay {
  return {chatRelayId, enabled, deleted} as T.UserChatRelay
}

class MockChat implements ChatApi {
  commands: string[] = []
  customData: [number, object | undefined][] = []
  profiles: [number, T.GroupProfile][] = []
  relays: T.RelayStatus[] = [T.RelayStatus.Active]
  sendFails = false

  constructor(public groups: T.GroupInfo[] = [], public servers: T.UserOperatorServers[] = []) {}

  async sendChatCmd(cmd: string): Promise<ChatResponse> {
    this.commands.push(cmd)
    if (cmd.startsWith("/_public group ")) {
      const groupProfile = JSON.parse(cmd.slice(cmd.indexOf("{")))
      return {type: "publicGroupCreated", groupInfo: group(10, {groupProfile})} as ChatResponse
    }
    if (cmd.startsWith("/_get relays #")) {
      return {type: "groupRelays", groupRelays: this.relays.map(relayStatus => ({relayStatus}))} as unknown as ChatResponse
    }
    if (cmd.startsWith("/_send ")) {
      if (this.sendFails) throw new Error("send failed")
      return {type: "newChatItems", chatItems: []} as unknown as ChatResponse
    }
    throw new Error(`unexpected command ${cmd}`)
  }

  async apiListGroups(userId: number): Promise<T.GroupInfo[]> {
    expect(userId).toBe(USER_ID)
    return this.groups
  }

  async apiGetUserServers(userId: number): Promise<T.UserOperatorServers[]> {
    expect(userId).toBe(USER_ID)
    return this.servers
  }

  async apiSetGroupCustomData(groupId: number, customData?: object): Promise<void> {
    this.customData.push([groupId, customData])
  }

  async apiUpdateGroupProfile(groupId: number, groupProfile: T.GroupProfile): Promise<T.GroupInfo> {
    this.profiles.push([groupId, groupProfile])
    return group(groupId, {groupProfile})
  }

  posts(): {groupId: number, text: string}[] {
    return this.commands.filter(cmd => cmd.startsWith("/_send ")).map(cmd => {
      const [, groupId, json] = cmd.match(/^\/_send #(\d+)\(as_group=on\) json (.*)$/s)!
      const [message, ...more] = JSON.parse(json)
      expect(more).toEqual([])
      expect(message).toEqual({msgContent: {type: "text", text: message.msgContent.text}, mentions: {}})
      return {groupId: Number(groupId), text: message.msgContent.text}
    })
  }
}

const operator = (enabled: boolean) => ({operatorId: 1, tradeName: "SimpleX Chat", enabled}) as T.ServerOperator

const channelProfile: T.GroupProfile = {
  fullName: "",
  displayName: "SimpleX Test Builds",
  shortDescr: "New SimpleX Chat builds for testers, with what changed",
  description: channelConfig.welcome,
  groupPreferences: {
    history: {enable: T.GroupFeatureEnabled.On},
    support: {enable: T.GroupFeatureEnabled.Off},
    comments: {enable: T.GroupFeatureEnabled.Off},
  },
}

describe("channel", () => {
  test("the first start creates the channel on up to 3 enabled relays of enabled operators", async () => {
    const chat = new MockChat([group(2, {useRelays: false}), group(3, {role: T.GroupMemberRole.Observer})], [
      {operator: operator(false), smpServers: [], xftpServers: [], chatRelays: [relay(1)]},
      {operator: operator(true), smpServers: [], xftpServers: [], chatRelays: [relay(2, false), relay(3), relay(4, true, true), relay(5)]},
      {smpServers: [], xftpServers: [], chatRelays: [relay(6), relay(7), relay(8)]},
    ])
    const channel = await openChannel(chat, USER_ID, channelConfig)
    expect(chat.commands).toEqual([`/_public group 1 3,5,6 ${JSON.stringify(channelProfile)}`])
    expect(channel.groupInfo.groupId).toBe(10)
    expect(channel.lastReleaseId).toBeUndefined()
    expect(chat.profiles).toEqual([])
  })

  test("the channel is not created without enabled relays", async () => {
    const chat = new MockChat([], [{operator: operator(true), smpServers: [], xftpServers: [], chatRelays: [relay(1, false)]}])
    await expect(openChannel(chat, USER_ID, channelConfig)).rejects.toThrow("no enabled chat relays to create the channel")
    expect(chat.commands).toEqual([])
  })

  test("a restart opens the owned channel with its last posted release and keeps its profile", async () => {
    const groupProfile = {...channelProfile, publicGroup: {groupType: T.GroupType.Channel, groupLink: "https://smp5.simplex.im/g#7", publicGroupId: "id7"}}
    const chat = new MockChat([group(2, {useRelays: false}), group(7, {customData: {releaseBot: {lastReleaseId: v716.id}}, groupProfile})])
    const channel = await openChannel(chat, USER_ID, channelConfig)
    expect(channel.groupInfo.groupId).toBe(7)
    expect(channel.lastReleaseId).toBe(v716.id)
    expect(chat.commands).toEqual([])
    expect(chat.profiles).toEqual([])
  })

  test("a restart applies the changed config to the channel profile", async () => {
    const publicGroup = {groupType: T.GroupType.Channel, groupLink: "https://smp5.simplex.im/g#7", publicGroupId: "id7"}
    const groupProfile = {...channelProfile, publicGroup, groupPreferences: {...channelProfile.groupPreferences, reactions: {enable: T.GroupFeatureEnabled.On}}}
    const chat = new MockChat([group(7, {groupProfile})])
    await openChannel(chat, USER_ID, {...channelConfig, name: "SimpleX Beta Builds", comments: true})
    expect(chat.profiles).toEqual([[7, {
      ...groupProfile,
      displayName: "SimpleX Beta Builds",
      groupPreferences: {...groupProfile.groupPreferences, comments: {enable: T.GroupFeatureEnabled.On}},
    }]])
  })

  test("two owned channels stop the bot", async () => {
    await expect(openChannel(new MockChat([group(7), group(8)]), USER_ID, channelConfig)).rejects.toThrow("the bot owns 2 channels: 7, 8")
  })

  test("a release is posted as the channel, then recorded in the channel's custom data", async () => {
    const chat = new MockChat()
    const channel = new Channel(chat, group(7), "all", undefined)
    await channel.announce(internal)
    expect(chat.commands[0]).toBe("/_get relays #7")
    expect(chat.posts()).toEqual([{groupId: 7, text: releasePost(internal, "all")}])
    expect(chat.customData).toEqual([[7, {releaseBot: {lastReleaseId: v716.id}}]])
    expect(channel.lastReleaseId).toBe(v716.id)
  })
})

describe("poll", () => {
  const INTERVAL = 300_000

  test("new releases are posted oldest first and nothing is posted again after a restart", async () => {
    const chat = new MockChat()
    const channel = new Channel(chat, group(7), "all", v716.id - 1)
    expect(await poll(channel, async () => [v717, v716], INTERVAL)).toBe(INTERVAL)
    expect(chat.posts().map(({text}) => text.split("\n")[0])).toEqual(["*v7.1.6*", "*v7.1.7*"])
    expect(chat.customData).toEqual([[7, {releaseBot: {lastReleaseId: v716.id}}], [7, {releaseBot: {lastReleaseId: v717.id}}]])
    const restarted = new MockChat([group(7, {customData: chat.customData[1][1], groupProfile: {...channelProfile, publicGroup: group(7).groupProfile.publicGroup}})])
    expect(await poll(await openChannel(restarted, USER_ID, channelConfig), async () => [v717, v716], INTERVAL)).toBe(INTERVAL)
    expect(restarted.commands).toEqual([])
  })

  test("a failed post is retried at the next poll", async () => {
    const chat = new MockChat()
    const channel = new Channel(chat, group(7), "all", v716.id - 1)
    chat.sendFails = true
    expect(await poll(channel, async () => [v717, v716], INTERVAL)).toBe(INTERVAL)
    expect(chat.customData).toEqual([])
    expect(channel.lastReleaseId).toBe(v716.id - 1)
    chat.sendFails = false
    await poll(channel, async () => [v717, v716], INTERVAL)
    expect(chat.posts().map(({text}) => text.split("\n")[0])).toEqual(["*v7.1.6*", "*v7.1.6*", "*v7.1.7*"])
    expect(channel.lastReleaseId).toBe(v717.id)
  })

  test("releases wait while no relay of the channel is active, and are posted once one is", async () => {
    const chat = new MockChat()
    chat.relays = [T.RelayStatus.Accepted, T.RelayStatus.Inactive]
    const channel = new Channel(chat, group(7), "all", v716.id - 1)
    expect(await poll(channel, async () => [v717, v716], INTERVAL)).toBe(INTERVAL)
    expect(chat.commands).toEqual(["/_get relays #7"])
    expect(chat.customData).toEqual([])
    expect(channel.lastReleaseId).toBe(v716.id - 1)
    chat.relays = [T.RelayStatus.Inactive, T.RelayStatus.Active]
    expect(await poll(channel, async () => [v717, v716], INTERVAL)).toBe(INTERVAL)
    expect(chat.posts().map(({text}) => text.split("\n")[0])).toEqual(["*v7.1.6*", "*v7.1.7*"])
    expect(channel.lastReleaseId).toBe(v717.id)
  })

  test("a rate limit delays the next poll until its reset, and a failed request until the next interval", async () => {
    const chat = new MockChat()
    const channel = new Channel(chat, group(7), "all", undefined)
    expect(await poll(channel, async () => { throw new RateLimited(1_523_000) }, INTERVAL)).toBe(1_523_000)
    expect(await poll(channel, async () => { throw new RateLimited(1_000) }, INTERVAL)).toBe(INTERVAL)
    expect(await poll(channel, async () => { throw new Error("network") }, INTERVAL)).toBe(INTERVAL)
    expect(chat.commands).toEqual([])
  })
})
