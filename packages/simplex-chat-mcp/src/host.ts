// spec: spec/architecture.md#host-host
export interface Host {
  agent: string
  app: string
  dataFolder: string
  commandPrefix: string
  optionsPath: string
  relaysPermissions: boolean
  oneSessionPerProcess: boolean
}

// spec: spec/architecture.md#host-host
export const claudeCode: Host = {
  agent: "Claude",
  app: "Claude Code",
  dataFolder: ".simplex-mcp",
  commandPrefix: "",
  optionsPath: "/plugin > Installed > simplex > Configure options",
  relaysPermissions: true,
  oneSessionPerProcess: true,
}

// spec: spec/architecture.md#host-host
export const opencode: Host = {
  agent: "opencode",
  app: "opencode",
  dataFolder: ".simplex-mcp-opencode",
  commandPrefix: "SIMPLEX_MCP_HOST=opencode ",
  optionsPath: "the plugin's options in opencode.json",
  relaysPermissions: false,
  oneSessionPerProcess: false,
}

// spec: spec/architecture.md#host-host
export const hosts = [claudeCode, opencode]

// spec: spec/architecture.md#host-hostof
export function hostOf(env: NodeJS.ProcessEnv): Host {
  return env.SIMPLEX_MCP_HOST === "opencode" ? opencode : claudeCode
}

// spec: spec/architecture.md#host-hostof
export const host = hostOf(process.env)
