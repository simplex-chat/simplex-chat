import {configVariables, readConfig} from "../../src/config"
import {dataRoot} from "../../src/files"
import {claudeCode, hostOf, opencode} from "../../src/host"
import {linkCommand, resetCommand} from "../../src/owner"

describe("host", () => {
  it("is opencode only when SIMPLEX_MCP_HOST names it, and Claude Code otherwise", () => {
    expect(hostOf({})).toBe(claudeCode)
    expect(hostOf({SIMPLEX_MCP_HOST: ""})).toBe(claudeCode)
    expect(hostOf({SIMPLEX_MCP_HOST: "codex"})).toBe(claudeCode)
    expect(hostOf({SIMPLEX_MCP_HOST: "opencode"})).toBe(opencode)
  })

  it("gives each host its own data folder, unless SIMPLEX_MCP_HOME names one", () => {
    expect(dataRoot({}, "/home/me")).toBe("/home/me/.simplex-mcp")
    expect(dataRoot({SIMPLEX_MCP_HOST: "opencode"}, "/home/me")).toBe("/home/me/.simplex-mcp-opencode")
    expect(dataRoot({SIMPLEX_MCP_HOST: "opencode", SIMPLEX_MCP_HOME: "/data"}, "/home/me")).toBe("/data")
  })

  it("names the Main group after the agent, and the place of the options in the error of an invalid one", () => {
    expect(readConfig({}).mainGroup).toBe("Claude Control")
    expect(readConfig({SIMPLEX_MCP_HOST: "opencode"}).mainGroup).toBe("opencode Control")
    expect(readConfig({SIMPLEX_MCP_HOST: "opencode", SIMPLEX_MCP_MACHINE: "laptop"}).mainGroup).toBe("opencode Control - laptop")
    expect(() => readConfig({[configVariables.expireHours]: "48"})).toThrow("Change it in /plugin > Installed > simplex > Configure options.")
    expect(() => readConfig({SIMPLEX_MCP_HOST: "opencode", [configVariables.expireHours]: "48"})).toThrow("Change it in the plugin's options in opencode.json.")
  })

  it("has the commands of Claude Code without a prefix in a service of Claude Code", () => {
    expect(linkCommand).toMatch(/^npx -y @simplex-chat\/mcp@\S+ link$/)
    expect(resetCommand).toMatch(/^npx -y @simplex-chat\/mcp@\S+ reset-owners$/)
  })
})
