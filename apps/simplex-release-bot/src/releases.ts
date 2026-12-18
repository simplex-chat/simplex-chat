import {Downloads} from "./config.js"

export interface Asset {
  name: string
  url: string
}

export interface Release {
  id: number
  tag: string
  url: string
  notes: string
  assets: Asset[]
}

export type Fetch = (url: string, init: RequestInit) => Promise<Response>

export class RateLimited extends Error {
  constructor(readonly waitMs: number) {
    super(`GitHub API rate limit: the next request in ${Math.ceil(waitMs / 1000)} s`)
  }
}

export async function fetchReleases(repository: string, fetch: Fetch): Promise<Release[]> {
  const response = await fetch(`https://api.github.com/repos/${repository}/releases?per_page=10`, {
    headers: {"accept": "application/vnd.github+json", "user-agent": "simplex-release-bot", "x-github-api-version": "2022-11-28"},
    signal: AbortSignal.timeout(60_000),
  })
  const waitMs = rateLimitWait(response)
  if (waitMs !== undefined) throw new RateLimited(waitMs)
  if (!response.ok) throw new Error(`GitHub API: HTTP ${response.status} for the releases of ${repository}`)
  return parseReleases(await response.json())
}

function rateLimitWait({status, headers}: Response): number | undefined {
  if (status !== 403 && status !== 429) return undefined
  const retryAfter = headers.get("retry-after")
  if (retryAfter !== null) return Number(retryAfter) * 1000
  const reset = headers.get("x-ratelimit-reset")
  if (headers.get("x-ratelimit-remaining") !== "0" || reset === null) return undefined
  return Number(reset) * 1000 - Date.parse(headers.get("date") ?? new Date().toUTCString())
}

export function parseReleases(json: unknown): Release[] {
  if (!Array.isArray(json)) throw new Error("GitHub API: the releases are not a list")
  return json.map(parseRelease)
}

function parseRelease(release: unknown): Release {
  if (!isRecord(release) || typeof release.id !== "number" || typeof release.tag_name !== "string" || typeof release.html_url !== "string" || !Array.isArray(release.assets)) {
    throw new Error("GitHub API: a release without id, tag_name, html_url or assets")
  }
  return {
    id: release.id,
    tag: release.tag_name,
    url: release.html_url,
    notes: typeof release.body === "string" ? release.body : "",
    assets: release.assets.map(parseAsset),
  }
}

function parseAsset(asset: unknown): Asset {
  if (!isRecord(asset) || typeof asset.name !== "string" || typeof asset.browser_download_url !== "string") {
    throw new Error("GitHub API: a release asset without name or browser_download_url")
  }
  return {name: asset.name, url: asset.browser_download_url}
}

function isRecord(value: unknown): value is Record<string, unknown> {
  return typeof value === "object" && value !== null
}

export function newReleases(releases: Release[], lastReleaseId: number | undefined): Release[] {
  const sorted = [...releases].sort((a, b) => a.id - b.id)
  return lastReleaseId === undefined ? sorted.slice(-1) : sorted.filter(({id}) => id > lastReleaseId)
}

export function releasePost({tag, url, notes, assets}: Release, downloads: Downloads): string {
  return [`*${tag}*\n${url}`, notes, downloadLinks(assets, downloads)].filter(part => part !== "").join("\n\n")
}

function downloadLinks(assets: Asset[], downloads: Downloads): string {
  const link = (name: string, text: string) => assets.filter(asset => asset.name === name).map(({url}) => `[${text}](${url})`)
  const arches = (prefix: string, suffix: string) => [...link(`${prefix}x86_64${suffix}`, "x86_64"), ...link(`${prefix}aarch64${suffix}`, "aarch64")]
  const android: [string, string[]] = ["Android", [...link("simplex.apk", "64-bit"), ...link("simplex-armv7a.apk", "32-bit")]]
  const ubuntu = [...new Set(assets.flatMap(({name}) => name.match(/^simplex-desktop-ubuntu-(\d+_\d+)-/)?.[1] ?? []))].sort()
  const platforms: [string, string[]][] = downloads === "android" ? [android] : [
    android,
    ["Windows", link("simplex-desktop-windows-x86_64.msi", "x86_64")],
    ["macOS", [...link("simplex-desktop-macos-aarch64.dmg", "Apple silicon"), ...link("simplex-desktop-macos-x86_64.dmg", "Intel")]],
    ["Linux AppImage", arches("simplex-desktop-", ".AppImage")],
    ...ubuntu.map((version): [string, string[]] => [`Ubuntu ${version.replace("_", ".")}`, arches(`simplex-desktop-ubuntu-${version}-`, ".deb")]),
  ]
  return platforms
    .filter(([, links]) => links.length > 0)
    .map(([platform, links]) => `${platform}: ${links.join(", ")}`)
    .join("\n")
}
