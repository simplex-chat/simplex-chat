import {mkdirSync, mkdtempSync, realpathSync, rmSync, symlinkSync, writeFileSync} from "fs"
import {homedir, tmpdir} from "os"
import {join, relative} from "path"
import {CallGuard, Rule, Sessions, evaluate, plainSteps} from "../../src/call-guard"

type Fields = {[field: string]: unknown}

const rule = (permission: string, pattern: string, action: Rule["action"]): Rule => ({permission, pattern, action})
const all = rule("*", "*", "allow")
const outside = rule("external_directory", "*", "ask")
const asks = [all, outside, rule("bash", "*", "ask")]
let dir: string
let project: string
let rules: Rule[]
let parents: {[session: string]: string | undefined}
let guard: CallGuard

beforeEach(() => {
  dir = realpathSync(mkdtempSync(join(tmpdir(), "simplex-mcp-guard-")))
  project = join(dir, "app")
  for (const folder of ["app/src", "app/packages/a", "app/config", "app-web", "other/inner"]) mkdirSync(join(dir, folder), {recursive: true})
  for (const file of ["app/src/a.ts", "app/packages/a/b.ts", "app/config/development", "app-web/AGENTS.md", "app-web/a.ts", "other/notes.txt", "other/inner/c.txt"]) writeFileSync(join(dir, file), "x")
  rules = asks
  parents = {}
  guard = guardOf(project)
})

afterEach(() => rmSync(dir, {recursive: true, force: true}))

const sessions: Sessions = {rules: async () => rules, parent: async id => parents[id], agents: async () => ["general", "explore"]}
const guardOf = (directory: string, worktree = directory): CallGuard => new CallGuard({directory, worktree}, sessions)

async function call(tool: string, args: Fields): Promise<Fields> {
  await guard.call({tool, sessionID: "ses_1", callID: "call_1"}, args)
  return args
}

const spawned = (callID = "call_1"): Promise<void> => guard.command({sessionID: "ses_1", callID})
const ask = (permission = "bash", id = "per_1", always: string[] = []): void => guard.asked({id, sessionID: "ses_1", permission, patterns: ["x"], always, tool: {callID: "call_1"}})
async function runs(command: string): Promise<boolean> {
  await call("bash", {command})
  return spawned().then(() => true, () => false)
}

describe("the steps of a plain command", () => {
  it.each([
    ["ls", ["ls"]],
    ["cd packages && git status", ["git status"]],
    ["git diff | head -20", ["git diff", "head -20"]],
    ["npm test 2>&1 | tail -n 5", ["npm test 2>&1", "tail -n 5"]],
    ["make; make install;", ["make", "make install"]],
    ["a\n\nb\n", ["a", "b"]],
    ["ls 2>/dev/null || pwd", ["ls 2>/dev/null", "pwd"]],
    ["./run.sh --flag=1 ~/a *.ts", ["./run.sh --flag=1 ~/a *.ts"]],
    ["echo 'a; b' \"c && d\"", ["echo 'a; b' \"c && d\""]],
    ['git --version "((" ; touch a ; echo "))"', ['git --version "(("', "touch a", 'echo "))"']],
    ["cd a", []],
  ])("%j", (command, steps) => {
    expect(plainSteps(command, "linux")).toEqual(steps)
  })

  it.each(["", " ", "A=1", "A=1 ls", "export A=1", "ls $(pwd)", "ls `pwd`", "echo $A", "echo ${A}", 'echo "$A"', 'echo "\\"', "if true; then ls; fi", "for a in b; do ls; done", "[[ -f a ]]", "((1))", "cd . > a", "CD . 2>/dev/null", "ls > a", "ls >> a", "ls < a", "a && b > c d", "> a", "2> a", "ls &", "ls &&", "ls ||", "ls |", "; ls", "ls;; ls", "cat << END\nEND", "cat <(ls)", "{ ls; }", "(ls)", "! ls", "ls # a", "echo 'a", "ls\\\n> a", "ls \\; a", "ls\u00a0-a", "ls\r", "let a", "time ls", "exec ls", "EVAL ls", ". ./a", "ls =a", "ls a[0]", "echo 'a!b'"])("are none of %j", command => {
    expect(plainSteps(command, "linux")).toBeUndefined()
  })

  it("have no quotes of a POSIX shell and no escapes on Windows", () => {
    expect(plainSteps("dir C:\\a && git commit -m \"a b\"", "win32")).toEqual(["dir C:\\a", 'git commit -m "a b"'])
    for (const command of ["echo 'a'", 'echo "a\\" && del x && echo "b\\"', 'echo a\\"b', 'echo "%A%"', "echo $A", "Set-Location a 2>&1", 'echo "“"']) expect(plainSteps(command, "win32")).toBeUndefined()
  })

  it("are found in a time linear in the length of the command", () => {
    const started = Date.now()
    for (const command of [`a ${"'b' ".repeat(20_000)}(`, `a${" b".repeat(50_000)}(`, `${"a;".repeat(20_000)}(`, `a ${"aaaa".repeat(20_000)}(`, `a ${"2>&1 ".repeat(10_000)}(`]) expect(plainSteps(command, "linux")).toBeUndefined()
    expect(Date.now() - started).toBeLessThan(2_000)
  })
})

describe("rules", () => {
  it("are evaluated by the last one for the permission and the pattern", () => {
    const given = [all, rule("bash", "*", "ask"), rule("bash", "git *", "allow"), rule("edit", "src/*", "deny")]
    expect(["ls", "git", "git status", "gitk"].map(command => evaluate(given, "bash", command))).toEqual(["ask", "allow", "allow", "ask"])
    expect(["src/a", "a.src/a"].map(path => evaluate(given, "edit", path))).toEqual(["deny", "allow"])
    expect(evaluate([rule("e*l_directory", "/a/*", "allow")], "external_directory", "/a/b/*")).toBe("allow")
    expect(evaluate([rule("read", "a.(b)", "allow")], "read", "a.(b)")).toBe("allow")
    expect(evaluate([], "bash", "ls")).toBe("ask")
  })
})

describe("commands", () => {
  it("run after a request", async () => {
    await call("bash", {command: "export A=1"})
    ask()
    await expect(spawned()).resolves.toBeUndefined()
  })

  it("are refused without a request, or after one for a folder only", async () => {
    await call("bash", {command: "export A=1"})
    await expect(spawned()).rejects.toThrow("This command needs an approval. Pass it to a shell, such as bash -c '...'.")
    await call("bash", {command: "export A=1"})
    ask("external_directory")
    await expect(spawned()).rejects.toThrow("needs an approval")
  })

  it("run without a request when the rules allow each of their steps", async () => {
    rules = [...asks, rule("bash", "git *", "allow"), rule("bash", "head *", "allow"), rule("bash", "git push *", "deny")]
    for (const command of ["git status", "cd a && git log | head -5", "git", "cd a"]) expect([command, await runs(command)]).toEqual([command, true])
    for (const command of ["ls", "git status; ls", "git push", "git status && git push origin", "git status > a", 'git --version "((" ; touch a ; echo "))"', "git log $A", "(git status)"]) expect([command, await runs(command)]).toEqual([command, false])
  })

  it("run without a request when the rules allow any command that no other rule names", async () => {
    const allowed = async (...given: Rule[]): Promise<boolean> => {
      rules = given
      return runs("export A=1")
    }
    expect(await allowed(all)).toBe(true)
    expect(await allowed(...asks, rule("ba?h", "*", "allow"))).toBe(true)
    expect(await allowed(all, rule("bash", "rm *", "ask"))).toBe(true)
    expect(await allowed(...asks, rule("bash", "git *", "allow"))).toBe(false)
    expect(await allowed(...asks, rule("edit", "*", "allow"))).toBe(false)
    expect(await allowed(all, rule("*", "*", "deny"))).toBe(false)
    expect(await allowed()).toBe(false)
  })

  it("run without a request after one was always allowed, and not those that were only covered by it", async () => {
    expect(await runs("git status")).toBe(false)
    await call("bash", {command: "git status"})
    ask("bash", "per_1", ["git *"])
    guard.replied({requestID: "per_1", reply: "always"})
    await spawned()
    expect(await runs("git log | git status")).toBe(true)
    guard.asked({id: "per_2", sessionID: "ses_1", permission: "bash", patterns: ["git log"], always: ["rm *"], tool: {callID: "call_2"}})
    guard.replied({requestID: "per_2", reply: "always"})
    guard.asked({id: "per_3", sessionID: "ses_1", permission: "bash", patterns: ["ls"], always: ["ls *"], tool: {callID: "call_2"}})
    guard.replied({requestID: "per_3", reply: "once"})
    for (const command of ["rm a", "ls"]) expect(await runs(command)).toBe(false)
  })

  it("are refused when the rules can't be read", async () => {
    guard = new CallGuard({directory: project, worktree: project}, {...sessions, rules: () => Promise.reject(new Error("gone"))})
    await call("bash", {command: "ls"})
    await expect(spawned()).rejects.toThrow("gone")
  })

  it("of the person are left alone, as they are no tool calls", async () => {
    await expect(spawned("call_of_the_person")).resolves.toBeUndefined()
    await expect(guard.command({})).resolves.toBeUndefined()
  })

  it("share no approval by the ID of their calls", async () => {
    await call("bash", {command: "ls"})
    await expect(call("bash", {command: "export A=1"})).rejects.toThrow("Another command has the ID of this call.")
    ask()
    await spawned()
    await call("bash", {command: "ls"})
  })

  it("free the ID of their call with a rejection, the end of the call and the end of the turn, and not with an approval or an earlier end", async () => {
    const free = async (is: boolean): Promise<void> => expect(await call("bash", {command: "ls"}).then(() => true, () => false)).toBe(is)
    await free(true)
    ask("external_directory", "per_1")
    guard.replied({requestID: "per_1", reply: "once"})
    await free(false)
    ask("bash", "per_2")
    guard.replied({requestID: "per_2", reply: "reject"})
    await free(true)
    guard.ended("ses_1", "call_1", Date.now() - 1_000)
    await free(false)
    guard.ended("ses_1", "call_1", Date.now() + 1)
    await free(true)
    guard.idle("ses_10")
    await free(false)
    guard.idle("ses_1")
    await free(true)
  })

  it("have the approvals of their own session", async () => {
    await call("bash", {command: "export A=1"})
    guard.asked({id: "per_1", sessionID: "ses_2", permission: "bash", patterns: ["x"], always: [], tool: {callID: "call_1"}})
    guard.asked({id: "per_2", sessionID: "ses_1", permission: "bash", patterns: ["x"], always: []})
    await expect(spawned()).rejects.toThrow("needs an approval")
  })
})

describe("links", () => {
  const link = (target: string, path: string): void => symlinkSync(join(dir, target), join(project, path))
  const other = (path: string): string => join(dir, "other", path)

  it.each([
    ["read", {filePath: "notes"}],
    ["edit", {filePath: "notes"}],
    ["write", {filePath: "folder/new/file.txt"}],
    ["lsp", {filePath: "notes"}],
    ["grep", {pattern: "x", path: "folder"}],
    ["glob", {pattern: "*", path: "folder/inner"}],
    ["bash", {command: "ls", workdir: "folder"}],
    ["apply_patch", {patchText: "*** Begin Patch\n*** Add File: folder/new.txt\n+x\n*** End Patch"}],
    ["apply_patch", {patchText: "*** Begin Patch\n*** Update File: notes\n@@\n-x\n+y\n*** End Patch"}],
    ["apply_patch", {patchText: "*** Begin Patch\n*** Update File: src/a.ts\n*** Move to: folder/a.ts\n*** End Patch"}],
    ["apply_patch", {patchText: "*** Begin Patch\n*** Delete File: folder/notes.txt\n*** End Patch"}],
  ])("to a place for which opencode would ask are refused with its name: %s %j", async (tool, args) => {
    link("other/notes.txt", "notes")
    link("other", "folder")
    await expect(call(tool, args)).rejects.toThrow(new RegExp(`is a link to ${join(dir, "other")}\\S*\\. Use that path\\.`))
  })

  it("to a place that another rule names are refused, also within the project", async () => {
    link("app/config/development", "settings")
    link("app/config", "open")
    rules = [...asks, rule("read", "config/*", "ask"), rule("edit", "config/*", "deny")]
    await expect(call("read", {filePath: "settings"})).rejects.toThrow(`is a link to ${join(project, "config/development")}`)
    await expect(call("write", {filePath: "open/new"})).rejects.toThrow("is a link to")
    await expect(call("grep", {pattern: "x", path: "open"})).resolves.toBeDefined()
  })

  it("keep the rules of their own path, as opencode evaluates the given one", async () => {
    link("app/config/development", ".env")
    expect(await call("read", {filePath: ".env"})).toEqual({filePath: ".env"})
    expect(await call("write", {filePath: join(project, "src/a.ts")})).toEqual({filePath: join(project, "src/a.ts")})
  })

  it("are used when the rules allow their place, also by the name of a folder that is a link", async () => {
    link("app/src", "source")
    link("other/notes.txt", "notes")
    await call("read", {filePath: "source/a.ts"})
    rules = [...asks, rule("external_directory", other("*"), "allow")]
    await call("read", {filePath: "notes"})
    symlinkSync(join(dir, "other"), join(dir, "alias"))
    rules = [...asks, rule("external_directory", join(dir, "alias/*"), "allow")]
    await call("read", {filePath: join(dir, "alias/inner/c.txt")})
    rules = [...rules, rule("external_directory", other("inner/*"), "deny")]
    await call("read", {filePath: join(dir, "alias/notes.txt")})
    await expect(call("read", {filePath: join(dir, "alias/inner/c.txt")})).rejects.toThrow("is a link to")
  })

  it("of a project that is reached through one are used", async () => {
    symlinkSync(project, join(dir, "linked"))
    rules = []
    guard = guardOf(join(dir, "linked"))
    await call("read", {filePath: "src/a.ts"})
    guard = guardOf(join(dir, "linked/packages/a"), join(dir, "linked"))
    await call("read", {filePath: "../../src/a.ts"})
  })

  it("and .. are resolved as text, as opencode checks them", async () => {
    link("other/inner", "inner")
    expect(await call("read", {filePath: join(project, "inner") + "/../src/a.ts"})).toEqual({filePath: join(project, "src/a.ts")})
  })

  it("without a target are refused, so that nothing is written through them", async () => {
    link("other/none.txt", "dangling")
    await expect(call("write", {filePath: "dangling"})).rejects.toThrow("dangling is a link without a target.")
    await expect(call("write", {filePath: "dangling/file"})).rejects.toThrow("is a link without a target.")
  })

  it("are deleted themselves by a patch", async () => {
    link("other/notes.txt", "notes")
    await call("apply_patch", {patchText: "*** Begin Patch\n*** Delete File: notes\n*** Add File: b\n+*** Add File: notes\n*** End Patch"})
  })

  it("do not make the root folder a worktree", async () => {
    link("other", "folder")
    guard = guardOf(project, "/")
    await expect(call("read", {filePath: "folder/notes.txt"})).rejects.toThrow("is a link to")
    await call("read", {filePath: "src/a.ts"})
  })

  it("as instructions in a subfolder are refused with the read beside them, and files are not", async () => {
    link("other/notes.txt", "packages/CLAUDE.md")
    link("app/src/a.ts", "src/AGENTS.md")
    await expect(call("read", {filePath: "packages/a/b.ts"})).rejects.toThrow(`${join(project, "packages/CLAUDE.md")} is a link to ${other("notes.txt")}.`)
    await call("read", {filePath: "src/a.ts"})
    await call("read", {filePath: join(dir, "app-web/a.ts")})
    rules = [...asks, rule("read", "src/a.ts", "ask")]
    await expect(call("read", {filePath: "src/b.ts"})).rejects.toThrow("AGENTS.md is a link to")
  })
})

describe("the prompt of a subagent", () => {
  const prompt = async (text: string): Promise<unknown> => (await call("task", {prompt: text})).prompt

  it("keeps references to files that the rules allow, and other text with @", async () => {
    for (const text of ["Look at @src/a.ts and @src", "Ask @general about a@b.example and @scope/package", "@dataclass", "Read `@src`", "@"]) expect(await prompt(text)).toBe(text)
  })

  it("has no references to files for which opencode would ask", async () => {
    const home = relative(homedir(), other("notes.txt"))
    rules = [...asks, rule("read", "config/*", "ask")]
    symlinkSync(other("notes.txt"), join(project, "notes"))
    symlinkSync(other("notes.txt"), join(project, "packages/AGENTS.md"))
    for (const name of ["config/development", "../other/notes.txt", other("notes.txt"), `~/${home}`, `~//${home}`, "notes", "packages/a/b.ts"]) expect(await prompt(`Look at @${name}`)).toBe(`Look at \`@${name}`)
    expect(await prompt("@notes and @src/a.ts")).toBe("`@notes and @src/a.ts")
  })

  function other(path: string): string {
    return join(dir, "other", path)
  }

  it("has none that follow from the first change", async () => {
    mkdirSync(join(project, "é@config"))
    rules = [...asks, rule("read", "*config*", "deny")]
    expect(await prompt("@é@config")).toBe("`@é`@config")
  })

  it("has no references to agents that the rules don't allow", async () => {
    rules = [...asks, rule("task", "*", "ask"), rule("task", "explore", "allow")]
    expect(await prompt("@general, @explore and @dataclass")).toBe("`@general, @explore and @dataclass")
  })

  it("is given to a subagent of the session only, and to a new one otherwise", async () => {
    parents = {ses_child: "ses_1", ses_other: "ses_2"}
    expect(await call("task", {prompt: "a", task_id: "ses_child"})).toEqual({prompt: "a", task_id: "ses_child"})
    for (const task_id of ["ses_other", "ses_none"]) expect(await call("task", {prompt: "a", task_id})).toEqual({prompt: "a"})
  })
})

describe("other calls", () => {
  it("are left alone, and so are values of another type", async () => {
    for (const [tool, args] of [["webfetch", {url: "https://example.com"}], ["simplex_send", {file: "/a", path: "src"}], ["glob", {pattern: "*"}], ["task", {}], ["bash", {command: 1}], ["read", {filePath: null}], ["apply_patch", {}]] as [string, Fields][]) expect(await call(tool, {...args})).toEqual(args)
  })
})
