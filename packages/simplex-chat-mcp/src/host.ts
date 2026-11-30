// spec: spec/architecture.md#host-host
export interface Host {
  id: "claude-code" | "opencode"
  agent: string
  app: string
  dataFolder: string
  commandOption: string
  optionsPath: string
  relaysPermissions: boolean
  oneSessionPerProcess: boolean
  asksBeforeActions: boolean
}

// spec: spec/architecture.md#host-host
export const claudeCode: Host = {
  id: "claude-code",
  agent: "Claude",
  app: "Claude Code",
  dataFolder: ".simplex-mcp",
  commandOption: "",
  optionsPath: "/plugin > Installed > simplex > Configure options",
  relaysPermissions: true,
  oneSessionPerProcess: true,
  asksBeforeActions: true,
}

// spec: spec/architecture.md#host-host
export const opencode: Host = {
  id: "opencode",
  agent: "opencode",
  app: "opencode",
  dataFolder: ".simplex-mcp-opencode",
  commandOption: " --opencode",
  optionsPath: "the plugin's options in opencode.json",
  relaysPermissions: false,
  oneSessionPerProcess: false,
  asksBeforeActions: false,
}

// spec: spec/architecture.md#host-host
export const hosts = [claudeCode, opencode]

// spec: spec/architecture.md#host-hostof
export function hostOf(env: NodeJS.ProcessEnv): Host {
  return hosts.find(({id}) => id === env.SIMPLEX_MCP_HOST) ?? claudeCode
}

// spec: spec/architecture.md#host-hostof
export const host = hostOf(process.env)
