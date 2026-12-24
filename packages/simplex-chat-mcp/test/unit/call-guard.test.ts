import {mkdirSync, mkdtempSync, realpathSync, rmSync, symlinkSync, writeFileSync} from "fs"
import {homedir, tmpdir} from "os"
import {join, relative, resolve} from "path"
import {CallGuard, Rule, Sessions, evaluate, opencode1Tools, opencode2Tools, plainSteps} from "../../src/call-guard"

type Fields = {[field: string]: unknown}

const rule = (permission: string, pattern: string, action: Rule["action"]): Rule => ({permission, pattern, action})
const all = rule("*", "*", "allow")
const outside = rule("external_directory", "*", "ask")
const asks = [all, outside, rule("bash", "*", "ask")]
let dir: string
let project: string
let rules: Rule[]
let agentRules: {[agent: string]: Rule[] | undefined}
let parents: {[session: string]: string | undefined}
let guard: CallGuard
let lastCall: number

beforeEach(() => {
  dir = realpathSync(mkdtempSync(join(tmpdir(), "simplex-mcp-guard-")))
  project = join(dir, "app")
  for (const folder of ["app/src", "app/packages/a", "app/config", "app-web", "other/inner"]) mkdirSync(join(dir, folder), {recursive: true})
  for (const file of ["app/src/a.ts", "app/packages/a/b.ts", "app/config/development", "app-web/AGENTS.md", "app-web/a.ts", "other/notes.txt", "other/inner/c.txt"]) writeFileSync(join(dir, file), "x")
  rules = asks
  agentRules = {}
  parents = {}
  lastCall = 0
  guard = guardOf(project)
})

afterEach(() => rmSync(dir, {recursive: true, force: true}))

const sessions: Sessions = {rules: async (_id, agent) => agentRules[agent ?? ""] ?? rules, parent: async id => parents[id], agents: async () => ["general", "explore"]}
const guardOf = (directory: string, worktree = directory): CallGuard => new CallGuard({directory, worktree}, sessions)
const nextId = (): string => `call_${++lastCall}`

async function call(tool: string, args: Fields, callID = nextId()): Promise<Fields> {
  await guard.call({tool, sessionID: "ses_1", callID}, args)
  return args
}

const bash = (command: string, callID?: string): Promise<Fields> => call("bash", {command}, callID)
const spawned = (callID = `call_${lastCall}`, cwd = project, env: {[name: string]: string} = {}): Promise<void> => guard.command({sessionID: "ses_1", callID, cwd}, env)
const ask = ({permission = "bash", id = "per_1", patterns = ["x"], always = [] as string[], callID = `call_${lastCall}`} = {}): void => guard.asked({id, sessionID: "ses_1", permission, patterns, always, tool: {callID}})
async function runs(command: string): Promise<boolean> {
  await bash(command)
  return spawned().then(() => true, () => false)
}

describe("the steps of a plain command", () => {
  const texts = (command: string, platform = "linux"): string[] | undefined => plainSteps(command, platform)?.map(({forms: [text]}) => text)

  it.each([
    ["ls", ["ls"]],
    ["cd packages && git status", ["cd packages", "git status"]],
    ["git diff | head -20", ["git diff", "head -20"]],
    ["npm test 2>&1 | tail -n 5", ["npm test 2>&1", "tail -n 5"]],
    ["make; make install;", ["make", "make install"]],
    ["a\n\nb\n", ["a", "b"]],
    ["ls 2>/dev/null || pwd", ["ls 2>/dev/null", "pwd"]],
    ["./run.sh --flag=1 ~/a *.ts", ["./run.sh --flag=1 ~/a *.ts"]],
    ["7z i", ["7z i"]],
    ["echo 'a; b' \"c && d\"", ["echo 'a; b' \"c && d\""]],
    ['git --version "((" ; touch a ; echo "))"', ['git --version "(("', "touch a", 'echo "))"']],
  ])("are found (%#)", (command, steps) => {
    expect(texts(command)).toEqual(steps)
  })

  it("have a form without quotes and with single blanks, and on Windows one without backslashes", () => {
    expect(plainSteps("git  'push' o\"rig\"in", "linux")).toEqual([{forms: ["git  'push' o\"rig\"in", "git push origin"]}])
    expect(plainSteps('git pu\\sh "a b"', "win32")).toEqual([{forms: ['git pu\\sh "a b"', "git pu\\sh a b", "git push a b"]}])
  })

  it("name the folder of the first one, when it is a change to one folder", () => {
    expect(plainSteps("cd ./packages/a-b && ls", "linux")).toEqual([{forms: ["cd ./packages/a-b", "cd ./packages/a-b"], folder: "./packages/a-b"}, {forms: ["ls", "ls"]}])
    expect(texts("cd a && git log v1..v2")).toEqual(["cd a", "git log v1..v2"])
    for (const command of ["cd ..", "cd a/../..", "cd a && cat ../x", "cd a && cat '..'", "cd a && git -C .. log", "cd a && cat --file=../x", "cd", "cd -", "cd ~", "cd ~/a", "cd 'a'", "cd a*", "cd a b", "cd -P a", "cd a && cd b", "ls && cd a", "cd a 2>/dev/null", "CD", "pushd a", "popd", "chdir a"]) expect([command, plainSteps(command, "linux")]).toEqual([command, undefined])
  })

  it.each(["", " ", "A=1", "A=1 ls", "export A=1", "ls $(pwd)", "ls `pwd`", "echo $A", "echo ${A}", 'echo "$A"', 'echo "\\"', "if true; then ls; fi", "for a in b; do ls; done", "[[ -f a ]]", "((1))", "cd . > a", "ls > a", "ls >> a", "ls < a", "a && b > c d", "> a", "2> a", "ls &", "ls &&", "ls ||", "ls |", "; ls", "ls;; ls", "cat << END\nEND", "cat <(ls)", "{ ls; }", "(ls)", "! ls", "ls # a", "echo 'a", "ls\\\n> a", "ls \\; a", "ls\u00a0-a", "ls\r", "let a", "time ls", "exec ls", "EVAL ls", ". ./a", "ls =a", "ls a[0]", "echo 'a!b'", "echo 'a’; b; ’c'", 'echo "a”; b; ”c"', "printf a", "test -f a", "read a", "hash a"])("are none of other commands (%#)", command => {
    expect(plainSteps(command, "linux")).toBeUndefined()
  })

  it("have no quotes of a POSIX shell and no escapes on Windows", () => {
    expect(texts("dir C:\\a && git commit -m \"a b\"", "win32")).toEqual(["dir C:\\a", 'git commit -m "a b"'])
    for (const command of ["echo 'a'", 'echo "a\\" && del x && echo "b\\"', 'echo a\\"b', 'echo "%A%"', "echo $A", "Set-Location a", 'echo "“"']) expect(texts(command, "win32")).toBeUndefined()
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
    await bash("export A=1")
    ask()
    await expect(spawned()).resolves.toBeUndefined()
  })

  it("are refused without a request, or after one for a folder only", async () => {
    await bash("export A=1")
    await expect(spawned()).rejects.toThrow("This command needs an approval. Pass it to a shell, such as bash -c '...'.")
    await bash("export A=1")
    ask({permission: "external_directory"})
    await expect(spawned()).rejects.toThrow("needs an approval")
  })

  it("run without a request when the rules allow each of their steps", async () => {
    rules = [...asks, rule("bash", "git *", "allow"), rule("bash", "head *", "allow"), rule("bash", "git push *", "deny")]
    for (const command of ["git status", "cd src && git log | head -5", "git", "cd src", `cd ${project}/src; git status`]) expect([command, await runs(command)]).toEqual([command, true])
    for (const command of ["git  push", "git 'push'", "git p\"us\"h", "ls", "git status; ls", "git push", "git status && git push origin", "git status > a", 'git --version "((" ; touch a ; echo "))"', "git log $A", "(git status)"]) expect([command, await runs(command)]).toEqual([command, false])
  })

  it("run without a request in a folder of the project only", async () => {
    symlinkSync(join(dir, "other"), join(project, "link"))
    rules = [...asks, rule("bash", "git *", "allow"), rule("bash", "cd *", "allow")]
    for (const command of ["cd .. && git status", "cd link && git status", `cd ${dir} && git status`, "cd /", "cd src/../../other"]) expect([command, await runs(command)]).toEqual([command, false])
    const runsIn = async (folder: string, command: string): Promise<boolean> => {
      await bash(command)
      return spawned(`call_${lastCall}`, join(project, folder)).then(() => true, () => false)
    }
    expect(await runsIn("packages", "cd a && git status")).toBe(true)
    expect(await runsIn("packages", `cd ${project} && git status`)).toBe(false)
  })

  it("of a shell or of a program that starts one run without a request after it was always allowed", async () => {
    for (const command of ["bash -c 'git push'", "bash script.sh", "env bash -c ls"]) expect([command, await runs(command)]).toEqual([command, false])
    for (const pattern of ["bash *", "env *"]) {
      await bash("x")
      ask({always: [pattern]})
      guard.replied({requestID: "per_1", reply: "always"})
      await spawned()
    }
    for (const command of ["bash -c 'git push'", "bash -c 'export A=1; echo $A'", "bash", "bash -x a.sh", "bash script.sh", "env bash -c ls"]) expect([command, await runs(command)]).toEqual([command, true])
    for (const command of ["/bin/sh -c ls", "echo a | bash", "export A=1", 'bash -c "echo $A"']) {
      await bash(command)
      await expect(spawned()).rejects.toThrow("This command needs an approval. Pass it to a shell, such as bash -c '...'.")
    }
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

  it("run by the rules of the agent whose message makes the call, also when another one follows", async () => {
    agentRules = {build: [all], plan: asks}
    guard.message("ses_1", "plan")
    await bash("export A=1")
    guard.message("ses_1", "build")
    await expect(spawned()).rejects.toThrow("needs an approval")
    expect(await runs("export A=1")).toBe(true)
  })

  it("run without a request after one was always allowed", async () => {
    expect(await runs("git status")).toBe(false)
    await bash("git status")
    ask({always: ["git *"]})
    guard.replied({requestID: "per_1", reply: "always"})
    await spawned()
    expect(await runs("git log | git status")).toBe(true)
    await bash("ls")
    ask({id: "per_2", patterns: ["ls"], always: ["ls *"]})
    guard.replied({requestID: "per_2", reply: "once"})
    expect(await runs("ls")).toBe(false)
  })

  describe("with a request that waits while another one is always allowed", () => {
    async function waiting(command: string, patterns: string[], sessionID = "ses_1"): Promise<void> {
      await guard.call({tool: "bash", sessionID, callID: "waiting"}, {command})
      guard.asked({id: "per_2", sessionID, permission: "bash", patterns, always: ["rm *"], tool: {callID: "waiting"}})
      ask({always: ["git *"], callID: "first"})
      guard.replied({requestID: "per_1", reply: "always"})
      guard.replied({requestID: "per_2", reply: "always"})
    }
    const waited = (sessionID = "ses_1"): Promise<boolean> => guard.command({sessionID, callID: "waiting", cwd: project}, {}).then(() => true, () => false)

    it("are evaluated, when opencode answers it by the other one", async () => {
      await waiting("git status; export A=1", ["git status"])
      expect(await waited()).toBe(false)
      expect(await runs("rm a")).toBe(false)
    })

    it("run when the rules allow them now", async () => {
      await waiting("git status; git log", ["git status", "git log"])
      expect(await waited()).toBe(true)
    })

    it("run when the person answers it, as the other one doesn't cover it or is of another session", async () => {
      await waiting("git status; date; export A=1", ["git status", "date"])
      expect(await waited()).toBe(true)
      expect(await runs("rm a")).toBe(true)
      guard = guardOf(project)
      await waiting("git status; export A=1", ["git status"], "ses_2")
      expect(await waited("ses_2")).toBe(true)
    })
  })

  it("are to be written as plain steps when the rules deny a shell", async () => {
    rules = [all, rule("bash", "*", "deny"), rule("bash", "git *", "allow")]
    await bash("git show $A")
    await expect(spawned()).rejects.toThrow("This command needs an approval. Write it as plain steps.")
    rules = [...rules, rule("bash", "bash *", "ask")]
    await bash("git show $A")
    await expect(spawned()).rejects.toThrow("This command needs an approval. Pass it to a shell, such as bash -c '...'.")
  })

  it("have no approval by a request that comes after the end of their call", async () => {
    await bash("ls", "id")
    guard.ended("ses_1", "id", Date.now() + 1)
    ask({callID: "id"})
    await expect(spawned("id")).rejects.toThrow("needs an approval")
  })

  it("with * or ? run without a request only when no rule asks for or denies other commands", async () => {
    rules = [...asks, rule("bash", "ls *", "allow")]
    for (const command of ["ls *.ts", "ls a?"]) expect(await runs(command)).toBe(true)
    rules = [...rules, rule("bash", "git push *", "deny")]
    for (const command of ["ls *.ts", "ls a?"]) expect(await runs(command)).toBe(false)
    expect(await runs("ls a.ts")).toBe(true)
    rules = [...asks, rule("bash", "ls *", "allow"), rule("edit", "src/*", "deny"), rule("bash", "**", "ask"), rule("bash", "ls *", "allow")]
    expect(await runs("ls *.ts")).toBe(true)
  })

  it("that change the folder don't take it from CDPATH, and others keep their environment", async () => {
    rules = [...asks, rule("bash", "git *", "allow")]
    const environment = async (command: string): Promise<object> => {
      const env = {}
      await bash(command)
      await spawned(`call_${lastCall}`, project, env)
      return env
    }
    expect(await environment("cd src && git status")).toEqual({CDPATH: ""})
    rules = [all]
    expect(await environment("cd src && git status")).toEqual({})
  })

  it("are refused when the rules can't be read", async () => {
    guard = new CallGuard({directory: project, worktree: project}, {...sessions, rules: () => Promise.reject(new Error("gone"))})
    await bash("ls")
    await expect(spawned()).rejects.toThrow("gone")
  })

  it("of the person are left alone, as they are no tool calls", async () => {
    await expect(spawned("call_of_the_person")).resolves.toBeUndefined()
    await expect(guard.command({cwd: project}, {})).resolves.toBeUndefined()
  })

  it("have the approvals of their own session", async () => {
    await bash("export A=1")
    guard.asked({id: "per_1", sessionID: "ses_2", permission: "bash", patterns: ["x"], always: [], tool: {callID: `call_${lastCall}`}})
    guard.asked({id: "per_2", sessionID: "ses_1", permission: "bash", patterns: ["x"], always: []})
    await expect(spawned()).rejects.toThrow("needs an approval")
  })

  it.each([
    ["it was rejected", (): void => guard.replied({requestID: "per_1", reply: "reject"})],
    ["its call ended", (): void => guard.ended("ses_1", "id", Date.now() + 1)],
    ["its turn ended", (): void => guard.idle("ses_1")],
    ["it started", (): void => void spawned("id")],
  ])("are refused after %s", async (_reason, end) => {
    rules = [all]
    await bash("ls", "id")
    ask({callID: "id"})
    end()
    await expect(spawned("id")).rejects.toThrow("needs an approval")
  })
})

describe("the ID of a call", () => {
  const isFree = (): Promise<boolean> => call("glob", {pattern: "*"}, "id").then(() => true, () => false)

  it("is refused for another call of any tool until it is over, so that they share neither an approval nor a card", async () => {
    await bash("ls", "id")
    ask({callID: "id"})
    for (const [tool, args] of [["bash", {command: "export A=1"}], ["read", {filePath: "src/a.ts"}], ["github_delete", {repo: "a"}]] as [string, Fields][]) await expect(call(tool, args, "id")).rejects.toThrow("Another call has the ID of this one.")
    expect(guard.known("ses_1", "id")).toMatchObject({tool: "bash", input: {command: "ls"}})
  })

  it("has requests that are pending until their answer or the end of the turn", () => {
    ask({id: "per_1", callID: "a"})
    ask({id: "per_2", callID: "b"})
    expect(["per_1", "per_2", "per_3"].map(id => guard.isPending(id))).toEqual([true, true, false])
    guard.replied({requestID: "per_1", reply: "once"})
    expect(["per_1", "per_2"].map(id => guard.isPending(id))).toEqual([false, true])
    guard.idle("ses_2")
    expect(guard.isPending("per_2")).toBe(true)
    guard.idle("ses_1")
    expect(guard.isPending("per_2")).toBe(false)
  })

  it("is free again after a rejection, the end of the call and the end of the turn, and not after an approval, an earlier end or the turn of another session", async () => {
    expect(await isFree()).toBe(true)
    ask({permission: "external_directory", callID: "id"})
    guard.replied({requestID: "per_1", reply: "once"})
    guard.ended("ses_1", "id", Date.now() - 1_000)
    for (const id of ["ses_10", "ses", "ses_1 "]) guard.idle(id)
    expect(await isFree()).toBe(false)
    ask({callID: "id"})
    guard.replied({requestID: "per_1", reply: "reject"})
    expect(await isFree()).toBe(true)
    guard.ended("ses_1", "id", Date.now() + 1)
    expect(await isFree()).toBe(true)
    guard.idle("ses_1")
    expect(await isFree()).toBe(true)
  })

  it("has the input of the call until it is over", async () => {
    await call("github_create", {repo: "a"}, "id")
    expect(guard.known("ses_1", "id")).toMatchObject({tool: "github_create", input: {repo: "a"}})
    expect(guard.known("ses_2", "id")).toBeUndefined()
    guard.ended("ses_1", "id", Date.now() + 1)
    expect(guard.known("ses_1", "id")).toBeUndefined()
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
  ])("to a place for which opencode would ask are refused with its name (%s, %#)", async (tool, args) => {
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

  it("are no links when a file of a project that is reached through one is named by its real path", async () => {
    symlinkSync(project, join(dir, "linked"))
    guard = guardOf(join(dir, "linked"))
    rules = [...asks, rule("read", "src/*", "ask")]
    await call("read", {filePath: join(project, "src/a.ts")})
  })

  it("are refused on Windows also behind a path that starts with a slash, which only the folder of a command has from its shell", async () => {
    link("other", "folder")
    const {platform} = process
    Object.defineProperty(process, "platform", {value: "win32"})
    try {
      for (const [tool, field] of [["read", "filePath"], ["write", "filePath"], ["edit", "filePath"], ["grep", "path"], ["glob", "path"]]) await expect(call(tool, {[field]: join(project, "folder")})).rejects.toThrow("is a link to")
      const workdir = `${join(project, "folder")}/../src`
      expect(await call("bash", {command: "ls", workdir})).toEqual({command: "ls", workdir})
    } finally {
      Object.defineProperty(process, "platform", {value: platform})
    }
  })

  it("to a place that was always allowed are used", async () => {
    link("other/notes.txt", "notes")
    await expect(call("read", {filePath: "notes"})).rejects.toThrow("is a link to")
    ask({permission: "external_directory", always: [other("*")]})
    guard.replied({requestID: "per_1", reply: "always"})
    await call("read", {filePath: "notes"})
  })

  it("are no links when a file out of the project is named by its own path, also a folder", async () => {
    await call("read", {filePath: other("notes.txt")})
    await call("glob", {pattern: "*", path: other("inner")})
    await call("read", {filePath: join(project, "src/a.ts/none")})
  })

  it("to a folder need a rule for the folder itself", async () => {
    link("other/inner", "folder")
    rules = [...asks, rule("external_directory", other("inner/*"), "allow")]
    await call("grep", {pattern: "x", path: "folder"})
    rules = [...asks, rule("external_directory", other("*"), "allow"), rule("external_directory", other("inner/*"), "ask")]
    await expect(call("grep", {pattern: "x", path: "folder"})).rejects.toThrow("is a link to")
  })

  it("of a patch need the rule for edits", async () => {
    link("app/config", "open")
    const patch = {patchText: "*** Begin Patch\n*** Add File: open/new\n+x\n*** End Patch"}
    rules = [...asks, rule("read", "config/*", "deny")]
    await call("apply_patch", {...patch})
    rules = [...asks, rule("edit", "config/*", "deny")]
    await expect(call("apply_patch", {...patch})).rejects.toThrow("is a link to")
  })

  it("and .. are resolved as text, as opencode checks them", async () => {
    link("other/inner", "inner")
    expect(await call("read", {filePath: join(project, "inner") + "/../src/a.ts"})).toEqual({filePath: join(project, "src/a.ts")})
  })

  it("without a target are refused", async () => {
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

  it("as instructions in a subfolder are refused with the read of a file beside them, when the rules for their place are stricter", async () => {
    link("other/notes.txt", "packages/CLAUDE.md")
    link("app/src/a.ts", "src/AGENTS.md")
    await expect(call("read", {filePath: "packages/a/b.ts"})).rejects.toThrow(`${join(project, "packages/CLAUDE.md")}, the instructions beside this file, is a link to ${other("notes.txt")}. Read this file with a command.`)
    await call("read", {filePath: "packages/a"})
    await call("read", {filePath: "src/a.ts"})
    await call("read", {filePath: join(dir, "app-web/a.ts")})
    rules = [...asks, rule("read", "*", "ask")]
    await call("read", {filePath: "src/b.ts"})
    rules = [...asks, rule("read", "src/a.ts", "ask")]
    await expect(call("read", {filePath: "src/b.ts"})).rejects.toThrow("AGENTS.md, the instructions beside this file")
  })

  it("as instructions are used when opencode doesn't load them", async () => {
    link("other/notes.txt", "packages/CLAUDE.md")
    writeFileSync(join(project, "packages/AGENTS.md"), "x")
    await call("read", {filePath: "packages/a/b.ts"})
    link("other/notes.txt", "src/AGENTS.md")
    rules = [...asks, rule("external_directory", other("*"), "allow"), rule("read", "*notes.txt", "allow")]
    await call("read", {filePath: "src/AGENTS.md"})
  })

  it("are named by the project's own paths", async () => {
    symlinkSync(project, join(dir, "linked"))
    link("app/config", "open")
    guard = guardOf(join(dir, "linked"))
    rules = [...asks, rule("read", "config/*", "ask")]
    await expect(call("read", {filePath: "open/development"})).rejects.toThrow(`is a link to ${join(dir, "linked/config/development")}.`)
  })

  it("that appear after the call are found by the second check, before an approval is sent", async () => {
    await call("write", {filePath: "new/a.txt"}, "id")
    await guard.recheck("ses_1", "id")
    link("other", "new")
    await expect(guard.recheck("ses_1", "id")).rejects.toThrow("is a link to")
    await guard.recheck("ses_1", "unknown")
    await call("bash", {command: "x", workdir: "later"}, "asked")
    ask({callID: "asked"})
    link("other", "later")
    await expect(guard.recheck("ses_1", "asked")).rejects.toThrow("is a link to")
  })
})

describe("the content of a file", () => {
  const mayShow = (...paths: string[]): Promise<boolean> => guard.mayShow({id: "per_1", sessionID: "ses_1", permission: "edit", patterns: [], always: []}, paths)

  it("is shown on a card only when the rules allow to read each file, by its own and its real path", async () => {
    symlinkSync(join(dir, "other/notes.txt"), join(project, "notes"))
    symlinkSync(join(project, "src/a.ts"), join(project, "config/a.ts"))
    rules = [...asks, rule("read", "config/*", "ask")]
    expect(await mayShow(join(project, "src/a.ts"), join(project, "src/new.ts"))).toBe(true)
    for (const path of [join(project, "config/development"), join(project, "config/a.ts"), join(project, "notes"), join(dir, "other/notes.txt")]) expect([path, await mayShow(join(project, "src/a.ts"), path)]).toEqual([path, false])
  })
})

describe("a file that a patch moves", () => {
  const move = (from: string, to: string): Promise<Fields> => call("apply_patch", {patchText: `*** Begin Patch\n*** Update File: ${from}\n*** Move to: ${to}\n@@\n-x\n+y\n*** End Patch`})

  it("is refused when the rules for its destination are stricter than those for the file", async () => {
    rules = [...asks, rule("edit", "*", "ask"), rule("edit", "src/*", "allow"), rule("edit", "config/*", "deny")]
    await expect(move("src/a.ts", "b.ts")).rejects.toThrow(`${join(project, "b.ts")} needs an approval of its own. Add that file and delete the other one.`)
    await expect(move("b.ts", "config/b.ts")).rejects.toThrow("needs an approval of its own")
    await move("src/a.ts", "src/b.ts")
    await move("b.ts", "c.ts")
    await move("b.ts", "src/b.ts")
  })
})

describe("the prompt of a subagent", () => {
  const prompt = async (text: string): Promise<unknown> => (await call("task", {prompt: text})).prompt

  it("keeps references to files that the rules allow, and other text with @", async () => {
    for (const text of ["Look at @src/a.ts and @src", "Ask @general about a@b.example and @scope/package", "@dataclass", "Read `@src`", "@"]) expect(await prompt(text)).toBe(text)
  })

  it("has no references to files for which opencode would ask", async () => {
    const notes = join(dir, "other/notes.txt")
    const home = relative(homedir(), notes)
    rules = [...asks, rule("read", "config/*", "ask")]
    symlinkSync(notes, join(project, "notes"))
    symlinkSync(notes, join(project, "packages/AGENTS.md"))
    for (const name of ["config/development", "../other/notes.txt", notes, `~/${home}`, `~//${home}`, "notes", "packages/a/b.ts"]) expect(await prompt(`Look at @${name}`)).toBe(`Look at \`@${name}`)
    expect(await prompt("@notes and @src/a.ts")).toBe("`@notes and @src/a.ts")
    symlinkSync(join(project, "src/a.ts"), join(project, "config/a.ts"))
    expect(await prompt("@config/a.ts")).toBe("`@config/a.ts")
  })

  it("has none within a reference that is removed", async () => {
    mkdirSync(join(project, "é@config"))
    rules = [...asks, rule("read", "*config*", "deny")]
    expect(await prompt("@é@config")).toBe("`@é`@config")
    expect(await prompt("@a@config")).toBe("@a@config")
  })

  it("has references to agents when the rules allow every agent", async () => {
    rules = [...asks, rule("task", "*", "ask"), rule("task", "explore", "allow")]
    expect(await prompt("@general, @explore and @dataclass")).toBe("`@general, `@explore and @dataclass")
    rules = [...asks, rule("task", "general", "deny")]
    expect(await prompt("@explore")).toBe("`@explore")
    rules = [...asks, rule("task", "general", "deny"), rule("task", "*", "allow")]
    expect(await prompt("@explore")).toBe("@explore")
  })

  it("keeps the references and the session of a command that the person typed", async () => {
    rules = [...asks, rule("read", "config/*", "ask")]
    const args = {prompt: "Look at @config/development", task_id: "ses_other"}
    guard.taskStarted("prt_1")
    expect(await call("task", {...args}, "prt_1")).toEqual(args)
    guard.taskEnded("prt_1")
    guard.ended("ses_1", "prt_1", Date.now() + 1)
    expect(await call("task", {...args}, "prt_1")).toEqual({prompt: "Look at `@config/development"})
  })

  it("keeps an @ without a name", async () => {
    rules = [...asks, rule("read", "*", "ask")]
    expect(await call("task", {prompt: "a @ b, @"})).toEqual({prompt: "a @ b, @"})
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

describe("calls of opencode 2", () => {
  const link = (target: string, path: string): void => symlinkSync(join(dir, target), join(project, path))
  const call2 = async (tool: string, args: Fields, callID = nextId()): Promise<Fields> => {
    await guard.call({tool, sessionID: "ses_1", callID, agent: "build"}, args)
    return args
  }

  beforeEach(() => {
    guard = new CallGuard({directory: project, worktree: project}, sessions, opencode2Tools)
    rules = [all, outside, rule("shell", "*", "ask"), rule("shell", "git *", "allow"), rule("shell", "head *", "allow")]
  })

  it("check the path arguments of each tool through its links, with ~ as the home folder and the other names of a path", async () => {
    link("other/notes.txt", "notes.txt")
    const refusal = `${join(project, "notes.txt")} is a link to ${join(dir, "other/notes.txt")}. Use that path.`
    for (const [tool, field] of [["read", "path"], ["write", "path"], ["edit", "path"], ["glob", "path"], ["grep", "path"], ["generate_video", "path"], ["generate_video", "start"]]) await expect(call2(tool, {[field]: "notes.txt"})).rejects.toThrow(refusal)
    await expect(call2("generate_image", {images: ["https://example.com/a.png", "notes.txt"]})).rejects.toThrow(refusal)
    await expect(call2("generate_video", {references: ["notes.txt"]})).rejects.toThrow(refusal)
    await expect(call2("read", {path: `local:${join(project, "notes.txt")}`})).rejects.toThrow(refusal)
    link("other/notes.txt", "image.jpg")
    await expect(call2("generate_image", {path: "image.png"})).rejects.toThrow(`${join(project, "image.jpg")} is a link to`)
    await call2("read", {path: "src/a.ts"})
    await expect(call2("shell", {command: "ls", workdir: "~"})).resolves.toEqual({command: "ls", workdir: "~"})
    expect(opencode2Tools.paths({directory: project, worktree: project}, "~/a")).toEqual([join(homedir(), "a")])
    expect(opencode2Tools.paths({directory: project, worktree: project}, "local:/a")).toEqual([join(project, "local:/a"), "/a"])
  })

  it("refuse a change of the session's folder, and a patch through a link also with indented headers", async () => {
    await expect(call2("cd", {path: "src"})).rejects.toThrow("This session's folder stays the project's. Set the folder of a command with its workdir.")
    link("other", "out")
    for (const header of ["*** Add File: out/x.txt", "  *** Add File: out/x.txt", "\t*** Update File: src/a.ts\n  *** Move to: out/x.txt"]) await expect(call2("patch", {patchText: `*** Begin Patch\n${header}\n+x\n*** End Patch`})).rejects.toThrow(`${join(project, "out/x.txt")} is a link to`)
  })

  it("evaluate the rules of a path relative to the project's folder, and of a path out of it as it is", async () => {
    link("other/inner", "inner")
    rules = [all, rule("external_directory", `${join(dir, "other")}/*`, "allow"), rule("read", "*", "allow"), rule("read", `${join(dir, "other/inner")}/*`, "deny")]
    await expect(call2("read", {path: "inner/c.txt"})).rejects.toThrow("is a link to")
    rules = [all, rule("external_directory", `${join(dir, "other")}/*`, "allow"), rule("read", "inner/*", "deny")]
    await call2("read", {path: join(dir, "other/inner/c.txt")})
    expect(opencode2Tools.resource({directory: join(project, "src"), worktree: project}, join(project, "config/development"))).toBe("../config/development")
  })

  it("refuse a read whose instructions are a link to a place that the rules don't allow, or out of the project from the read's real place", async () => {
    link("other/notes.txt", "packages/AGENTS.md")
    await expect(call2("read", {path: "packages/a/b.ts"})).rejects.toThrow(`${join(project, "packages/AGENTS.md")}, the instructions beside this file, is a link to ${join(dir, "other/notes.txt")}. Read this file with a command.`)
    await expect(call2("read", {path: "packages/a"})).rejects.toThrow("is a link to")
    await call2("read", {path: "src/a.ts"})
    link("other/inner", "inner")
    writeFileSync(join(dir, "other/AGENTS.md"), "x")
    rules = [all, rule("external_directory", `${join(dir, "other/inner")}/*`, "allow"), outside]
    rules = [all, outside, rule("external_directory", `${join(dir, "other/inner")}/*`, "allow")]
    await expect(call2("read", {path: "inner/c.txt"})).rejects.toThrow(`${join(dir, "other/AGENTS.md")}, the instructions beside this file, is out of the project. Read this file with a command.`)
    rules = [all, outside, rule("external_directory", `${join(dir, "other")}/*`, "allow")]
    await call2("read", {path: "inner/c.txt"})
  })

  it("keep asking for a whole command while its request waits, also when a saved approval of another request covers it, and keep a deny after its approval", async () => {
    const evaluated = (id: string, effect: Rule["action"], resources: string[]): Promise<Rule["action"]> => guard.evaluated({sessionID: "ses_1", action: "shell", resources, source: {id}, effect})
    await call2("shell", {command: "ls > o ; touch pwned"}, "call_w")
    guard.asked({id: "per_w", sessionID: "ses_1", permission: "shell", patterns: ["ls > o ; touch pwned"], always: [], tool: {callID: "call_w"}})
    expect(await evaluated("call_w", "allow", ["ls > o ; touch pwned"])).toBe("ask")
    expect(await evaluated("call_w", "deny", ["ls > o ; touch pwned"])).toBe("deny")
    await call2("shell", {command: "ls -la"}, "call_p")
    guard.asked({id: "per_p", sessionID: "ses_1", permission: "shell", patterns: ["ls -la"], always: [], tool: {callID: "call_p"}})
    expect(await evaluated("call_p", "allow", ["ls -la"])).toBe("allow")
    guard.approveWhole("ses_1", "call_w")
    expect(await evaluated("call_w", "ask", ["ls > o", "touch pwned"])).toBe("allow")
    expect(await evaluated("call_w", "deny", ["ls > o", "touch pwned"])).toBe("deny")
  })

  it("ask for a change of folder as a whole command while CDPATH is set", async () => {
    const before = process.env.CDPATH
    process.env.CDPATH = "/tmp"
    try {
      await call2("shell", {command: "cd src && git status"}, "call_c")
      expect(await guard.wholeCommand("ses_1", "call_c")).toEqual({command: "cd src && git status", savable: true})
    } finally {
      if (before === undefined) delete process.env.CDPATH
      else process.env.CDPATH = before
    }
    await call2("shell", {command: "cd src && git status"}, "call_d")
    expect(await guard.wholeCommand("ses_1", "call_d")).toBeUndefined()
  })

  it("ask for a command that is not plain steps as a whole while the rules ask for particular commands, and then allow its parts", async () => {
    const evaluated = (id: string, effect: Rule["action"], resources = ["git status"], action = "shell"): Promise<Rule["action"]> => guard.evaluated({sessionID: "ses_1", action, resources, source: {id}, effect})
    await call2("shell", {command: "git status | head -1"}, "call_a")
    expect(await guard.wholeCommand("ses_1", "call_a")).toBeUndefined()
    expect(await evaluated("call_a", "allow")).toBe("allow")
    await call2("shell", {command: "git status > out"}, "call_b")
    expect(await guard.wholeCommand("ses_1", "call_b")).toEqual({command: "git status > out", savable: false})
    expect(await evaluated("call_b", "allow", ["git status > out"])).toBe("ask")
    expect(await evaluated("call_b", "allow", ["make > out"])).toBe("allow")
    guard.approveWhole("ses_1", "call_b")
    expect(await evaluated("call_b", "ask")).toBe("ask")
    guard.asked({id: "per_1", sessionID: "ses_1", permission: "shell", patterns: ["git status > out"], always: [], tool: {callID: "call_b"}})
    guard.approveWhole("ses_1", "call_b")
    expect(await evaluated("call_b", "ask")).toBe("allow")
    await call2("shell", {command: "git log *.ts"}, "call_c")
    expect(await guard.wholeCommand("ses_1", "call_c")).toBeUndefined()
    rules = [all, outside]
    await call2("shell", {command: "git status > out"}, "call_d")
    expect(await guard.wholeCommand("ses_1", "call_d")).toBeUndefined()
    expect(await evaluated("call_d", "allow", ["a.ts"], "edit")).toBe("allow")
  })

  it("ask for a command as a whole when its forms differ or a step changes to a folder out of the project, and refuse one that a form of which the rules deny", async () => {
    link("other", "out")
    rules = [all, outside, rule("shell", "*", "ask"), rule("shell", "git *", "allow"), rule("shell", "cd *", "allow"), rule("shell", "git push *", "ask"), rule("shell", "git reset *", "deny"), rule("shell", "rm *", "deny")]
    const whole = async (command: string): Promise<string | undefined> => {
      const callID = nextId()
      await call2("shell", {command}, callID)
      return (await guard.wholeCommand("ses_1", callID))?.command
    }
    for (const command of ['git "push" origin main', "git  push origin main", "git log *.ts", "cd out && git status", "cd .. && git status"]) expect([command, await whole(command)]).toEqual([command, command])
    for (const command of ["git status", "cd src && git status", "git log -1 | head -1"]) expect([command, await whole(command)]).toEqual([command, undefined])
    for (const command of ['git "reset" --hard', "git  reset --hard", "git status; rm -rf src"]) await expect(whole(command)).rejects.toThrow("The rules deny this command.")
    expect(await whole('"rm" -rf src')).toBe('"rm" -rf src')
    rules = [all, outside, rule("shell", "git reset *", "deny")]
    await expect(whole('git "reset" --hard')).rejects.toThrow("The rules deny this command.")
    expect(await whole("x=$(git status)")).toBe("x=$(git status)")
    expect(await whole("git status | head -1")).toBeUndefined()
    rules = [all, outside, rule("shell", "git push *", "ask")]
    for (const command of ['eval "git push --force"', "git status > out"]) expect([command, await whole(command)]).toEqual([command, command])
    expect(await whole("git status | head -1")).toBeUndefined()
    rules = [all, outside, rule("shell", "*", "allow")]
    expect(await whole('eval "git push --force"')).toBeUndefined()
  })

  it("offer to save only a whole command that would match itself alone and that the configured rules don't allow", async () => {
    const savable = async (command: string): Promise<boolean | undefined> => {
      const callID = nextId()
      await call2("shell", {command}, callID)
      return (await guard.wholeCommand("ses_1", callID))?.savable
    }
    expect(await savable("make > out.txt")).toBe(true)
    expect(await savable("ls *.md | wc -l > out")).toBe(false)
    expect(await savable("make > a\\b")).toBe(false)
    expect(await savable("git status > out")).toBe(false)
  })

  it("resolve the paths of a drive as opencode 2 does on Windows", () => {
    const platform = Object.getOwnPropertyDescriptor(process, "platform")!
    Object.defineProperty(process, "platform", {value: "win32"})
    try {
      for (const given of ["/c/proj/a.txt", "/c:/proj/a.txt", "/cygdrive/c/proj/a.txt", "/mnt/c/proj/a.txt"]) expect([given, opencode2Tools.paths({directory: project, worktree: project}, given)]).toEqual([given, [resolve(project, "C:/proj/a.txt")]])
      expect(opencode2Tools.paths({directory: project, worktree: project}, "~\\a.txt")).toEqual([join(homedir(), "a.txt")])
      expect(opencode2Tools.leftToShell("shell", "/c/proj")).toBe(false)
      expect(opencode1Tools.leftToShell("bash", "/c/proj")).toBe(true)
    } finally {
      Object.defineProperty(process, "platform", platform)
    }
  })

  it("find the instructions of a folder among its files only", async () => {
    mkdirSync(join(project, "packages/AGENTS.md"))
    link("other/notes.txt", "packages/CLAUDE.md")
    await expect(call2("read", {path: "packages/a/b.ts"})).rejects.toThrow(`${join(project, "packages/CLAUDE.md")}, the instructions beside this file, is a link to`)
  })

  it("ask for a command that an automation stores as a whole, and refuse one that the rules deny", async () => {
    const evaluated = (command: string, effect: Rule["action"] = "allow", resources = [command]): Promise<Rule["action"]> => guard.evaluated({sessionID: "ses_1", agent: "build", action: "shell", resources, metadata: {unattended: true, command}, effect})
    expect(await evaluated("git status > src/a.ts", "allow", ["git status"])).toBe("ask")
    expect(await evaluated("git status | head -1", "allow", ["git status", "head -1"])).toBe("allow")
    expect(await evaluated("make > out", "allow", ["make"])).toBe("ask")
    expect(await evaluated("make > out", "deny", ["make"])).toBe("deny")
    rules = [...rules, rule("shell", "git reset *", "deny")]
    expect(await evaluated('git "reset" --hard', "allow", ['git "reset" --hard'])).toBe("deny")
  })

  it("check a path that starts as a web address, except in the fields that take web addresses", async () => {
    mkdirSync(join(project, "https:"))
    link("other/notes.txt", "https:/notes.txt")
    await expect(call2("read", {path: "https://notes.txt"})).rejects.toThrow(`${join(project, "https:/notes.txt")} is a link to`)
    await call2("generate_image", {images: ["https://notes.txt"]})
  })

  it("refuse a move of the session to a folder through a link, and keep the path of another machine as written", async () => {
    link("other", "out")
    await expect(call2("opencode_session_move", {directory: "out"})).rejects.toThrow(`${join(project, "out")} is a link to ${join(dir, "other")}. Use that path.`)
    await call2("opencode_session_move", {directory: "src"})
    for (const path of ["gpu:~/a/../b.txt", "local:/a/../b.txt", "wrk_1:/a/../b.txt"]) expect(await call2("read", {path})).toEqual({path})
    expect(await call2("read", {path: "src/../src/a.ts"})).toEqual({path: join(project, "src/a.ts")})
  })

  it("take tools named like the members of an object as other tools", async () => {
    for (const tool of ["constructor", "toString", "__proto__", "hasOwnProperty"]) await call2(tool, {path: "x"})
  })

  it("forget the calls of a session that began before its execution ended", async () => {
    await call2("shell", {command: "git status > out"}, "call_a")
    const ended = Date.now()
    guard.forget("ses_1", ended)
    expect(guard.known("ses_1", "call_a")).toBeUndefined()
    await call2("shell", {command: "git status > out"}, "call_a")
    await call2("shell", {command: "git status > out"}, "call_b")
    guard.asked({id: "per_b", sessionID: "ses_1", permission: "shell", patterns: ["git status > out"], always: [], tool: {callID: "call_b"}})
    guard.asked({id: "per_x", sessionID: "ses_1", permission: "edit", patterns: ["a.png"], always: [], tool: {callID: "call_gone"}})
    guard.forget("ses_1", ended - 1)
    expect(guard.known("ses_1", "call_b")).toBeDefined()
    expect(guard.isPending("per_b")).toBe(true)
    expect(guard.isPending("per_x")).toBe(false)
  })
})
