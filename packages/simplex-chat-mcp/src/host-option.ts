// spec: spec/architecture.md#host-hostoption
export const hostOption = "--opencode"

// spec: spec/architecture.md#host-hostoption
const hostCommands = ["link", "reset-owners"]

if (require.main !== undefined && /[\\/]cli\.js$/.test(require.main.filename) && hostCommands.includes(process.argv[2]) && process.argv[3] === hostOption) {
  process.argv.splice(3, 1)
  process.env.SIMPLEX_MCP_HOST = "opencode"
}
