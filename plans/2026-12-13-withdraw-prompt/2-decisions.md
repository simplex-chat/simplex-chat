# Withdraw a prompt: decisions

The user's decisions.

## The feature

### D1. A deleted prompt is withdrawn from Claude
- Decision: a member who deletes their latest prompt in a session's group withdraws it.
  Claude knows that it was withdrawn.
- Date and place: 2026-12-13, in conversation, as the roadmap item of the plugin.
- Shapes: U1 to U3 and R1

### D2 (Q2). Only the newest prompt
- Decision: only a member's newest prompt is withdrawn by its deletion; a deleted older prompt stays with Claude.
- Date and place: 2026-12-13, on the plan's decision page.
- Shapes: R1

### D3 (Q5). Not while Claude Code is off
- Decision: a deletion while the session's Claude Code does not run is not passed to Claude.
- Date and place: 2026-12-13, on the plan's decision page.
- Shapes: R6

### D5 (Q7). Dropped at the handover, stopped at once
- Decision: the plugin holds no prompt.
  - Claude Code drops a withdrawn prompt that Claude has not read at the step or turn that would pass it to Claude.
  - While Claude works on it, Claude Code stops the turn at once, as Esc does, and Claude is then told.
    Background agents keep running.
  - After the answer, Claude is told at once.
  - The plugin does this with a hooks module inside Claude Code.
    Without hooks modules, Claude is only told.
- Also answers Q1 and Q3.
- Date and place: 2026-12-13, on the plan's decision page.
- Shapes: R2 to R4 and R7

## The group

### D4 (Q4 and Q8). A reply only when Claude had the prompt
- Decision: a prompt withdrawn before it reached Claude gets no post in the group.
  The app's own deletion shows it, marked deleted or removed as the group's "Delete for everyone" preference sets.
  Claude replies only when it had the prompt: its turn was stopped, or had ended.
- Date and place: 2026-12-13, in conversation.
- Shapes: R5
