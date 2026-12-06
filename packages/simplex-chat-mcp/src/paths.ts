import {createHash} from "crypto"
import {homedir, tmpdir} from "os"
import {basename, dirname, join, resolve} from "path"
import {hostOf, hosts} from "./host"

const maxSocketPath = 103

// spec: spec/architecture.md#paths-servicetokenfile
export const serviceTokenFile = "service.token"

// spec: spec/architecture.md#files-dataroot
export function dataRoot(env: NodeJS.ProcessEnv = process.env, home: string = homedir()): string {
  const given = env.SIMPLEX_MCP_HOME
  const {dataFolder, sharedFolder} = hostOf(env)
  if (!given) return join(home, dataFolder)
  const folder = resolve(given)
  return sharedFolder === "" || [sharedFolder, dataFolder].includes(basename(folder)) ? folder : join(folder, sharedFolder)
}

// spec: spec/architecture.md#files-dataroot
export function commonRoot(root: string): string {
  return hosts.some(({sharedFolder}) => sharedFolder === basename(root)) ? dirname(root) : root
}

// spec: spec/architecture.md#files-socketpath
export function socketPath(root: string, platform: NodeJS.Platform = process.platform): string {
  const hash = createHash("sha256").update(root).digest("hex").slice(0, 16)
  if (platform === "win32") return `\\\\.\\pipe\\simplex-mcp-${hash}`
  const path = join(root, "service.sock")
  return Buffer.byteLength(path) <= maxSocketPath ? path : join(tmpdir(), `simplex-mcp-${hash}.sock`)
}
