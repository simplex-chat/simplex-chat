import {mkdirSync, mkdtempSync, realpathSync, rmSync, symlinkSync, writeFileSync} from "fs"
import {homedir, tmpdir} from "os"
import {join, relative} from "path"
import {CallGuard, Rule, isPlain} from "../../src/call-guard"

type Fields = {[field: string]: unknown}

const rule = (permission: string, pattern: string, action: Rule["action"]): Rule => ({permission, pattern, action})
const asks = [rule("*", "*", "allow"), rule("bash", "*", "ask")]
let dir: string
let project: string
let rules: Rule[]
let guard: CallGuard

beforeEach(() => {
  dir = realpathSync(mkdtempSync(join(tmpdir(), "simplex-mcp-guard-")))
  project = join(dir, "app")
  for (const folder of ["app/src", "app/packages/a", "other/inner"]) mkdirSync(join(dir, folder), {recursive: true})
  for (const file of ["app/src/a.ts", "app/packages/a/b.ts", "other/notes.txt", "other/inner/c.txt"]) writeFileSync(join(dir, file), "x")
  rules = asks
  guard = guardOf(project)
})

afterEach(() => rmSync(dir, {recursive: true, force: true}))

const guardOf = (directory: string, worktree = directory): CallGuard => new CallGuard({directory, worktree}, async () => rules)

function call(tool: string, args: Fields): Fields {
  guard.call({tool, sessionID: "ses_1", callID: "call_1"}, args)
  return args
}

const spawned = (callID = "call_1"): Promise<void> => guard.command({sessionID: "ses_1", callID})
const ask = (permission = "bash", id = "per_1"): void => guard.asked({id, sessionID: "ses_1", permission, tool: {callID: "call_1"}})
async function runs(command: string): Promise<boolean> {
  call("bash", {command})
  return spawned().then(() => true, () => false)
}

describe("plain commands", () => {
  it.each(["ls", "ls -la", "cd packages && git status", "git diff | head -20", "npm test 2>&1 | tail -n 5", "git log > log.txt", "echo 'it is $(x)'", 'grep "a b" src/*.ts', "make; make install", "echo $HOME", "a\nb\n", "grep a\\|b file", "./run.sh --flag=1", "cat < in.txt", "ls 2>/dev/null"])("%j is plain", command => {
    expect(isPlain(command, "linux")).toBe(true)
  })

  it.each(["", "A=1", "A=1 ls", "export A=1", "ls $(pwd)", "ls `pwd`", "echo ${A}", 'echo "$(pwd)"', "if true; then ls; fi", "for a in b; do ls; done", "[[ -f a ]]", "((1))", "cd . > a", "CD . > a", "> a", "2> a", "ls>a", "ls &", "ls &&", "cat << END\nEND", "cat <(ls)", "{ ls; }", "(ls)", "! ls", "ls # a", "echo 'a", "ls\\\n> a", "ls\\ > a", "ls\u00a0-a", "let a", "time ls", "ls =~", "ls $1"])("%j is not plain", command => {
    expect(isPlain(command, "linux")).toBe(false)
  })

  it("has no quotes of a POSIX shell and no escapes on Windows", () => {
    for (const command of ["dir C:\\a", 'git commit -m "a b"', "cd a && git status"]) expect(isPlain(command, "win32")).toBe(true)
    for (const command of ["echo 'a'", 'echo "\\"; b"', 'echo "%A%"', "echo $A", "Set-Location a > b", 'echo "“"']) expect(isPlain(command, "win32")).toBe(false)
  })

  it("is decided in a time linear in the length of the command", () => {
    const started = Date.now()
    for (const command of ["a 2>b ".repeat(5_000) + "`", `a ${"'b' ".repeat(20_000)}(`, `a${" b".repeat(50_000)}(`, `${"a;".repeat(50_000)}(`, `a ${"\n".repeat(20_000)}(`]) expect(isPlain(command, "linux")).toBe(false)
    expect(Date.now() - started).toBeLessThan(2_000)
  })
})

describe("commands", () => {
  it("runs a command for which opencode asked", async () => {
    call("bash", {command: "export A=1"})
    ask()
    await expect(spawned()).resolves.toBeUndefined()
  })

  it("refuses a command that is not plain, when opencode asked nothing, or only for a folder", async () => {
    call("bash", {command: "export A=1"})
    await expect(spawned()).rejects.toThrow("opencode asked for no permission for this command. Pass it to a shell, such as bash -c '...', so that it asks.")
    call("bash", {command: "export A=1"})
    ask("external_directory")
    await expect(spawned()).rejects.toThrow("asked for no permission")
  })

  it("runs a plain command, whose every step opencode has checked by its rules", async () => {
    expect(await runs("cd packages && git status")).toBe(true)
  })

  it("leaves a project alone whose rules allow every command", async () => {
    const allowed = async (...given: Rule[]): Promise<boolean> => {
      rules = given
      return runs("export A=1")
    }
    expect(await allowed(rule("*", "*", "allow"))).toBe(true)
    expect(await allowed(...asks, rule("ba?h", "*", "allow"))).toBe(true)
    expect(await allowed(rule("*", "*", "allow"), rule("bash", "rm *", "ask"))).toBe(true)
    expect(await allowed(...asks, rule("bash", "git *", "allow"))).toBe(false)
    expect(await allowed(...asks, rule("edit", "*", "allow"))).toBe(false)
    expect(await allowed(rule("*", "*", "allow"), rule("*", "*", "deny"))).toBe(false)
    expect(await allowed()).toBe(false)
  })

  it("refuses a command when the rules can't be read", async () => {
    guard = new CallGuard({directory: project, worktree: project}, () => Promise.reject(new Error("gone")))
    call("bash", {command: "export A=1"})
    await expect(spawned()).rejects.toThrow("gone")
  })

  it("leaves the commands of the person alone, which are no tool calls", async () => {
    await expect(spawned("call_of_the_person")).resolves.toBeUndefined()
    await expect(guard.command({})).resolves.toBeUndefined()
  })

  it("refuses a second command with the ID of one that has not started, so that they share no approval", async () => {
    call("bash", {command: "ls"})
    expect(() => call("bash", {command: "export A=1"})).toThrow("Another command has the ID of this call.")
    ask()
    await spawned()
    expect(() => call("bash", {command: "ls"})).not.toThrow()
  })

  it("takes the ID again after a rejection and after the end of the turn, and not after an approval of a folder", () => {
    const again = expect(() => call("bash", {command: "ls"}))
    again.not.toThrow()
    ask("external_directory", "per_1")
    guard.replied({requestID: "per_1", reply: "once"})
    again.toThrow("Another command")
    ask("bash", "per_2")
    guard.replied({requestID: "per_2", reply: "reject"})
    again.not.toThrow()
    guard.idle("ses_10")
    again.toThrow("Another command")
    guard.idle("ses_1")
    again.not.toThrow()
  })

  it("counts an approval only for its own session", async () => {
    call("bash", {command: "export A=1"})
    guard.asked({id: "per_1", sessionID: "ses_2", permission: "bash", tool: {callID: "call_1"}})
    guard.asked({id: "per_2", sessionID: "ses_1", permission: "bash"})
    await expect(spawned()).rejects.toThrow("asked for no permission")
  })
})

describe("paths", () => {
  const link = (target: string, path: string): void => symlinkSync(join(dir, target), join(project, path))
  const other = (path: string): string => join(dir, "other", path)

  it.each(["read", "edit", "write", "lsp"])("gives %s the place to which a link leads, so that opencode asks for it and shows it", tool => {
    link("other/notes.txt", "notes")
    link("other", "folder")
    expect(call(tool, {filePath: "notes"})).toEqual({filePath: other("notes.txt")})
    expect(call(tool, {filePath: join(project, "folder/inner/c.txt")})).toEqual({filePath: other("inner/c.txt")})
    expect(call(tool, {filePath: "folder/new/file.txt"})).toEqual({filePath: other("new/file.txt")})
  })

  it("gives the searches and the command's folder their place too", () => {
    link("other", "folder")
    expect(call("grep", {pattern: "x", path: "folder"})).toEqual({pattern: "x", path: dir + "/other"})
    expect(call("glob", {pattern: "*", path: "folder/inner"})).toEqual({pattern: "*", path: other("inner")})
    expect(call("glob", {pattern: "*"})).toEqual({pattern: "*"})
    expect(call("bash", {command: "ls", workdir: "folder"})).toEqual({command: "ls", workdir: dir + "/other"})
  })

  it("takes a path with .. as text, as opencode checks it, and opens what it checked", () => {
    link("other/inner", "inner")
    expect(call("read", {filePath: join(project, "inner") + "/../notes.txt"})).toEqual({filePath: join(project, "notes.txt")})
  })

  it("gives a patch the places of its files, and keeps its other lines", () => {
    link("other", "folder")
    const patch = (...paths: string[]): string => ["*** Begin Patch", `*** Add File: ${paths[0]}`, "+*** Add File: folder/x", "+x", `*** Update File: ${paths[1]}`, `*** Move to: ${paths[2]}`, "@@", "-a", "+b", `*** Delete File: ${paths[3]}`, "*** End Patch"].join("\n")
    expect(call("apply_patch", {patchText: patch("folder/new.txt", "src/a.ts", "folder/a.ts", "folder/notes.txt")})).toEqual({patchText: patch(other("new.txt"), join(project, "src/a.ts"), other("a.ts"), other("notes.txt"))})
  })

  it("refuses a link without a target, so that nothing is written through it", () => {
    link("other/none.txt", "dangling")
    expect(() => call("write", {filePath: "dangling"})).toThrow("dangling is a link without a target.")
    expect(() => call("write", {filePath: "dangling/file"})).toThrow("is a link without a target.")
  })

  it("keeps the project's own paths, also behind links within it and in a project that is reached through a link", () => {
    link("app/src", "source")
    expect(call("read", {filePath: "source/a.ts"})).toEqual({filePath: join(project, "src/a.ts")})
    expect(call("read", {filePath: "src/a.ts"})).toEqual({filePath: join(project, "src/a.ts")})
    expect(call("write", {filePath: "src/new/file.ts"})).toEqual({filePath: join(project, "src/new/file.ts")})
    expect(call("read", {filePath: "."})).toEqual({filePath: project})
    symlinkSync(project, join(dir, "linked"))
    guard = guardOf(join(dir, "linked"))
    expect(call("read", {filePath: "src/a.ts"})).toEqual({filePath: join(dir, "linked/src/a.ts")})
    guard = guardOf(join(dir, "linked/packages/a"), join(dir, "linked"))
    expect(call("read", {filePath: "../../src/a.ts"})).toEqual({filePath: join(dir, "linked/src/a.ts")})
  })

  it("does not take the root folder as the worktree", () => {
    link("other", "folder")
    guard = guardOf(project, "/")
    expect(call("read", {filePath: "folder/notes.txt"})).toEqual({filePath: other("notes.txt")})
    expect(call("read", {filePath: "src/a.ts"})).toEqual({filePath: join(project, "src/a.ts")})
  })

  it("refuses to read beside instructions that link out of the project, as opencode adds them without asking", () => {
    link("other/notes.txt", "packages/CLAUDE.md")
    link("app/src/a.ts", "src/AGENTS.md")
    expect(() => call("read", {filePath: "packages/a/b.ts"})).toThrow(`opencode would add ${join(project, "packages/CLAUDE.md")} without asking, a link out of the project to ${other("notes.txt")}. Read this with a command instead.`)
    expect(() => call("read", {filePath: "packages/a"})).toThrow("packages/CLAUDE.md")
    expect(() => call("read", {filePath: "src/a.ts"})).not.toThrow()
    link("other/notes.txt", "AGENTS.md")
    expect(() => call("read", {filePath: "src/a.ts"})).not.toThrow()
  })

  it("keeps opencode from adding files to the prompt of a subagent, which it would read without asking", () => {
    const home = relative(homedir(), join(dir, "other/notes.txt"))
    const prompt = (text: string): unknown => call("task", {prompt: text}).prompt
    for (const name of ["src/a.ts", "src", "../other/notes.txt", other("notes.txt"), `~/${home}`, `~//${home}`]) expect(prompt(`Look at @${name}`)).toBe(`Look at \`@${name}`)
    expect(prompt("@src/a.ts and @src")).toBe("`@src/a.ts and `@src")
    for (const text of ["Ask @general about a@b.example and @scope/package", "@dataclass", "Read `@src`", "@"]) expect(prompt(text)).toBe(text)
  })

  it("keeps it from the references that follow from the first change", () => {
    mkdirSync(join(project, "é@src"))
    expect(call("task", {prompt: "@é@src"}).prompt).toBe("`@é`@src")
  })

  it("leaves other tools alone", () => {
    expect(call("webfetch", {url: "https://example.com"})).toEqual({url: "https://example.com"})
    expect(call("simplex_send", {file: "/a", path: "src"})).toEqual({file: "/a", path: "src"})
  })
})
