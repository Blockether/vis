# Project instructions

Project instructions tell Vis how to work. Edits take effect on the next turn without a restart.

| File | Purpose |
|---|---|
| `AGENTS.md` or `CLAUDE.md` | Project rules |
| `AGENTS.local.md` or `CLAUDE.local.md` | Personal project rules outside Git |
| `.vis/SYSTEM.md`, `.vis/APPEND_SYSTEM.md` | Replace or extend the system prompt |
| `.vis/prompts/*.md` | Prompts you run with `/name` |

## Project rules: AGENTS.md

Put test commands, code style, files to leave alone, and output formats in `AGENTS.md`. Vis loads it each turn.

| Order | File |
|---|---|
| 1 | `~/.vis/AGENTS.md` for all projects |
| 2 | `AGENTS.md` in parent directories, such as a monorepo root |
| 3 | `AGENTS.md` at the project root |

Nearer files win. In each directory, `CLAUDE.md` is the fallback. Put personal rules in `AGENTS.local.md` beside `AGENTS.md`. Add it to `.git/info/exclude`. Vis reads it last in that directory and falls back to `CLAUDE.local.md`.

## System prompt files

Keep these files in the project's `.vis/` or `~/.vis/`. You can also use [configuration](configuration.md#system-prompt).

| File | Effect |
|---|---|
| `SYSTEM.md` | Replaces the built-in prompt and tool descriptions. The project file wins. |
| `APPEND_SYSTEM.md` | Adds to the prompt and keeps the tool descriptions. Vis reads both files, home first. |

To see each part of the prompt with its owner and its cost, open the [prompt audit](prompt-audit.md).

## Progress notes and writing style

Keep the built-in progress and reply rules out of `AGENTS.md`. `SYSTEM.md` replaces them too.

Vis writes one or two sentences before substantial work, before each edit, and when a finding, decision, or blocker changes the next step. It names each edit and skips routine reads and searches. The final reply starts with the answer.

### The language of a reply

Vis follows your latest request for notes and replies. You can ask for another language. For short or mixed requests, Vis looks at your past requests. A foreign technical term alone leaves the language unchanged.

Only your requests set the language. Prompts, project rules, quotes, code, logs, tool output, files, and other sessions' messages leave it unchanged.

### The writing style

Vis uses short sentences, one action per step, named actors, and consistent terms in every language. To change it, ask in a message or set a project rule in `AGENTS.md`.

### Where each interface shows the notes and the answer

| Interface | Progress notes | Final answer |
|---|---|---|
| Terminal | Above each step's code | After the last step |
| Desktop and Companion apps | Above each step's code | After the last step |
| Phone and desktop alerts | No alert | In the alert |
| [Python SDK](sessions-api.md#follow-progress) | In the event stream after `send()` | In the turn record from `run()` or `turn.wait()` |
| [HTTP API](sessions-api.md#follow-progress) | In the event stream after the turn request | In the turn record |

Your [notification settings](distributions.md#notifications-on-the-desktop) control the alerts.

## Prompt templates: /name

Save a Markdown file in `.vis/prompts/` and run it by file name.

```markdown
---
description: Review the current branch against main
---

Review the current branch against main. Focus on: $ARGUMENTS

End with a verdict: approve or request changes.
```

`/review error handling` replaces `$ARGUMENTS` with `error handling` and sends the prompt. Without `$ARGUMENTS`, Vis adds your text at the end.

Project templates override `~/.vis/prompts/`. [Extension commands](extension-api.md#slash-commands) override both.

## Explicit goals: /goal

`/goal` makes Vis work until it verifies the result. It replaces the session's goal. Goals use your current permissions and follow newer messages. Ordinary messages leave goal creation to `/goal`.

```text
/goal Implement the parser fix and run its regression tests
/goal --budget 30 -- Implement the parser fix and run its regression tests
/goal Implement the parser fix and run its regression tests --budget 30
/goal pause
/goal resume
/goal clear
```

| Control | What it shows |
|---|---|
| Goal in Companion's header | The present objective and the status icons of the last three goals. A phone omits the objective. Click it for up to 50 latest goals, newest first, each with its active time. The line points up to the newest goal. `Now` marks a goal that has not ended. Open a goal for its state, the last words of the model, its changes and the time until the next one. Click a change, or `Open message` in an open goal, to go to the message. |

[Control goals from your code](project-instructions-api.md#set-a-goal).

### Pause, resume, and clear a goal

`/goal pause` and `/goal clear` work at once and add no message to the conversation. A running turn stops before its next model call. `/goal resume` continues with the same objective and usage.

Complete, cleared, and budget-limited goals stay stopped. Council notifications and background work leave goals stopped.

### Set the next goal

A new `/goal` takes the place of the present one. The old goal stays in the list of goals. If it was still open, its state becomes `cleared`.

To set an objective that is one of the command words, put `--` before it: `/goal -- resume`.

### Iteration budget

`--budget N` caps model replies, one count per reply even with several tools. Token use is separate. Pause and resume keep the count. By default the goal has no iteration cap of its own.

Put the budget before or after the objective. A leading `--` makes all remaining text the objective, even `--budget`.

### How a goal ends

Vis needs evidence to complete a goal, such as a passing test. If it gets blocked, it says what stopped it. A progress reply keeps work in the same turn.

### Goal states

| State | Meaning |
|---|---|
| `active` | Vis works on the goal. |
| `paused` | You paused the goal, or its turn failed or stopped. A new message resumes it. |
| `blocked` | Vis names what blocks the work. A new message resumes it if budget remains. |
| `budget_limited` | The goal used its iteration budget. Set a new goal to continue. |
| `complete` | Vis verified the work and gives the evidence in its reply. |
| `cleared` | You dropped the goal with `/goal clear` or set the next one. |

Only active time counts toward elapsed time. To control goals from your code, see
[how to set or read a goal](project-instructions-api.md#set-a-goal).

## Skills: /skill:name

Use `/skill:<name> [task]` to [load instructions for a task](skills.md#use-a-skill-explicitly).

## Bash shortcuts: ! and !&

Enable **Bash commands** in settings. Start a message with `!` to run Bash without the model.

```text
!git status        # run and wait for the output
!&npm run dev      # start in the background and return immediately
```

Use `!&` for servers, watchers, or long tests. Vis saves output in the transcript for later turns.
