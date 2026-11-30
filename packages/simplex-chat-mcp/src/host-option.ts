// spec: spec/architecture.md#host-hostoption
export const hostOption = "--opencode"

// spec: spec/architecture.md#host-hostoption
const given = process.argv.indexOf(hostOption, 2)

if (require.main !== undefined && /[\\/]cli\.js$/.test(require.main.filename) && given > 0) {
  process.argv.splice(given, 1)
  process.env.SIMPLEX_MCP_HOST = "opencode"
}
