# Weekly usage pace: specification

Part 3, for the agents who implement and review. Part 2 holds the decisions.

## 1. Types

```ts
// status-line.ts
function weekParts(week: {percent: number; resetsAt: number} | undefined, now: number): string[]

// main-group.ts
interface BoardSession {
  session: number
  running: boolean
  emoji: string
  working: boolean
  attention: boolean
  text: string
  account?: string
  limits: Limits & {at: number}
}
function usageLines(sessions: BoardSession[]): string[]

// session.ts, ServiceLink
measure(limits: Limits): Promise<void>

// hooks/plugin.ts, the hooks module of the plugin
export function register(on: UsageOn): void

// hooks/usage.ts, registered by plugin.ts
export function register(on: On): void
```

## 2. Text

```
weekParts:   none without the window, or from its resetsAt
             "week:" NBSP floor(percent) "%" ["❗️" at 95 or more] NBSP days "d"
             days = max(0, now - (resetsAt - 7 days)) in days, rounded down to one decimal
end line:    "Done in FIGURES" · weekParts(week of the session's newest report) · machine parts
summary:     "N sessions EMOJI…"
             per account of the board's sessions, from the report with the newest at:
               [small(account), when the board's sessions have two or more known accounts]
               small(weekParts)
```

## 3. Flows

```mermaid
sequenceDiagram
  participant CC as Claude Code
  participant M as hooks/usage.ts
  participant S as Session server
  participant H as Service, Session N
  participant B as Board
  CC->>M: session.measure, changed has rateLimits
  M->>S: $.mcp.call session_measure {week}, not awaited
  M->>CC: next(e)
  S-->>M: empty text
  S->>H: POST /turn {id, pid, at, limits: {week}}
  H->>H: limits kept when at is not older
  Note over CC,H: the status line command sends limits as before
  H->>H: Stop: end line with weekParts
  B->>B: every 2 s: summary text, edited only when it differs
```

## 4. Protocol and API

- Tool `session_measure`:
  - input `{week?: {percent, resetsAt}}`;
  - result an empty text;
  - described as for the hooks module only, like `pre_tool_use`.
- `/turn` is unchanged. Its `limits` comes from two senders:
  - `{week}` from the session server;
  - `{fiveHour?, week?}` from the status line command.
- `hooks/hooks.json`: `"modules": ["./plugin.ts"]`.
  Claude Code loads one hooks module of a plugin, so `plugin.ts` registers each module of the plugin.
- Claude Code versions:
  - from 2.1.286, the module loads;
  - from 2.1.275 to 2.1.285, only with `CLAUDE_CODE_ENABLE_FUNCTION_HOOKS=1`
    or the early-access flag `tengu_plugin_hooks_modules`;
  - with them, from 2.1.242 to 2.1.274, the whole module is refused, as `session.measure` is not an event there;
  - before 2.1.242, `modules` is ignored.
- The session server keeps the last measurement with the time of the call, and sends it again after each connect.

## 5. Changes by module

- `hooks/plugin.ts`: the module that `modules` names.
- `hooks/usage.ts`: the module of the weekly usage.
- `hooks/hooks.json`: `modules`.
- `session.ts`:
  - `measureTool` and its registration;
  - `ServiceLink.measure` and `sendMeasured`.
- `status-line.ts`: `weekParts`, `weekSeconds`.
- `hub.ts`:
  - `endLine` with `weekParts`;
  - `boardSession` with the account and the limits.
- `main-group.ts`:
  - `BoardSession.account` and `limits`;
  - `usageLines` in `summaryText`.
- REFERENCE.md, spec and TESTING.md: the rules.

## 6. Tests

- D1, status-line.test.ts: `weekParts`:
  - the text and ❗️;
  - the days rounded down, and 0.0 before the start;
  - none from the reset.
- D2:
  - sessions.test.ts: the end line has the weekly part of the newest report;
    it has no 5-hour part, and none after the reset;
  - service.test.ts: the end line end to end.
- D3, sessions.test.ts:
  - one account, no name;
  - the newest report of an account, held by the earlier session;
  - two accounts, one without a report, with names;
  - two accounts with reports;
  - a report with the same text edits nothing.
- The transport:
  - usage.test.ts: the module calls `session_measure` only when `rateLimits` changed,
    and passes every measurement on;
  - session.test.ts: `session_measure` posts `/turn` with the time of the call,
    again after `/attach` starts again,
    and nothing in a run that is not interactive or after the refusal;
  - plugin.test.ts: hooks.json names `plugin.ts`, which registers the hook of `session.measure`.

Checks with Claude Code builds:
- `claude plugin test` in a scratch plugin passed with 2.1.275, with the early-access flag on, 2.1.311 and 2.1.346:
  - the engine passed `session.measure` to the module;
  - the module's `mcp.call` was `{server: "plugin:simplex:simplex", tool: "session_measure", args: {week}}`;
  - after a failed call, the measurement's result was unchanged.
- Without the flag or `CLAUDE_CODE_ENABLE_FUNCTION_HOOKS=1`, 2.1.275 has no `test` command.
- 2.1.274, with the flag on, refused the module: `"session.measure" is not an event`.
- `claude plugin validate` of 2.1.214 and 2.1.241 reported no error for `modules`.
  Their hooks.json schema is an object without `.strict()` (2.1.214, offset 239854447).
- The default of `tengu_plugin_hooks_modules` is off in 2.1.275 and 2.1.285, and on in 2.1.286:
  `CLAUDE_CODE_ENABLE_FUNCTION_HOOKS ?? flag`, offsets 195116763, 201363027 and 202470080 of those builds.

Byte offsets in `/usr/local/bin/claude`, 2.1.311:
- after a turn, `session.measure` is queued after `turn.complete`: 256569037;
- the engine raises a measurement after a turn when a unit changed,
  and at a change of the limits only when `rateLimits` changed: 274180605, 274181381;
- `rateLimits` counts as changed at a whole point of a window, at a window that appears or leaves,
  and at a change of the limit status: 274179844;
- `modules` is limited to one path; with two hooks files that each name one, the engine loads neither:
  239332053, 252937614;
- `$.mcp.call` calls `$.tool.call`, the tool pipeline with the settings hooks: 252375403, 252368066.

## 7. Order of work

One pull request with:
- the hooks module;
- the session server;
- the hub;
- the tests and the docs.
