# Project instructions

Project instructions tell Vis how to work in your codebase. Put rules in `AGENTS.md` or save a
repeated request as a slash command. Vis reads instructions from your project and home directory.
When you edit an instruction or prompt template file, Vis uses the change on the next turn without a
restart.

| File | Purpose |
|---|---|
| `AGENTS.md` or `CLAUDE.md` | Project rules |
| `AGENTS.local.md` or `CLAUDE.local.md` | Personal project rules outside Git |
| `.vis/SYSTEM.md`, `.vis/APPEND_SYSTEM.md` | Replace or extend the system prompt |
| `.vis/prompts/*.md` | Reusable prompts you run with `/name` |

## When to use

- **Vis keeps missing a project convention.** Write it in [`AGENTS.md`](#project-rules-agents-md).
- **You type the same request again and again.** Save it as a
  [prompt template](#prompt-templates-name).
- **A task must continue until the result is verified.** Set a [goal](#explicit-goals-goal) with
  an iteration budget.
- **A project needs different or extra system instructions.** Add
  [system prompt files](#system-prompt-files) under `.vis/`.
- **You want to change how Vis reports progress or writes its replies.** Read
  [Progress notes and writing style](#progress-notes-and-writing-style).
- **Vis answers in a different language than you write in.** Read how Vis chooses
  [the language of a reply](#the-language-of-a-reply).
- **You want to run a Bash command without the model.** Start the message with
  [`!`](#bash-shortcuts-and).
- **Your own program must run templates, skills, or goals.** Use the
  [Project instructions API](project-instructions-api.md).

For a procedure that Vis reads only when a task needs it, write a [skill](skills.md).

## Project rules: AGENTS.md

Put test commands, code conventions, files to leave alone, and required output formats in
`AGENTS.md` at the project root. Vis includes the file in every turn.

Vis reads the files in this order:

1. `~/.vis/AGENTS.md` for your rules across projects.
2. `AGENTS.md` in each parent directory. For example, Vis reads the monorepo's rules before a
   subproject's.
3. `AGENTS.md` in the project root.

The nearer file wins. In each directory, Vis looks for `CLAUDE.md` only if `AGENTS.md` is missing.

For personal rules, put `AGENTS.local.md` beside `AGENTS.md` and list the local file in
`.git/info/exclude`. Vis reads the local file last in that directory, so its rules win there. Vis
looks for `CLAUDE.local.md` only if `AGENTS.local.md` is missing.

## System prompt files

Put system prompt files in the project's `.vis/` or in `~/.vis/`:

| File | Effect |
|---|---|
| `SYSTEM.md` | Replaces the built-in system prompt |
| `APPEND_SYSTEM.md` | Adds text after the system prompt |

The project `SYSTEM.md` takes precedence over your own. Vis reads both append files, yours first.

`SYSTEM.md` replaces the built-in tool descriptions too. To keep them, add instructions with
`APPEND_SYSTEM.md` or `AGENTS.md` instead.

## Progress notes and writing style

The built-in prompt sets the rules for progress and replies in all projects. Do not copy the rules
into `AGENTS.md`. A `SYSTEM.md` file replaces them along with the rest of the prompt.

Before substantial work, Vis says what it will do first. Before an edit, Vis names the change. If a
finding, decision, or blocker changes the next step, Vis writes another note. Each note has one or
two sentences. Routine reads and searches do not get a note.

The final reply starts with the answer, so you can read it without the notes.

### The language of a reply

Vis uses the language of your latest request for progress notes and replies unless you ask for
another language. If your request is short or mixes languages, Vis uses the language of your earlier
requests. A technical term in another language does not make the request mixed.

Only your requests set the language. The system prompt, project rules, quotes, code, logs, tool
output, files, and messages from other sessions do not change it.

### The writing style

In every language, Vis uses short sentences, puts one action in each step, names the actor, and uses
one term for each thing. To change the style for one task, ask in your message. To change it for a
project, set a rule in `AGENTS.md`.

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

Save a Markdown file in `.vis/prompts/` to run a prompt with the file name as its slash command:

```markdown
---
description: Review the current branch against main
---

Review the current branch against main. Focus on: $ARGUMENTS

End with a verdict: approve or request changes.
```

`/review error handling` sends the file as a message with `error handling` in place of `$ARGUMENTS`.
If the template omits `$ARGUMENTS`, Vis adds your text at the end.

A project template wins over a template with the same name in `~/.vis/prompts/`. A slash command
from an extension wins over a template with the same name.

## Explicit goals: /goal

Set a goal when Vis needs to keep working toward a result instead of stopping after a reply. `/goal`
replaces any goal in the session. Ordinary messages do not create goals. A goal does not grant extra
permissions, and your newer messages take precedence.

```text
/goal Implement the parser fix and run its regression tests
/goal --budget 30 -- Implement the parser fix and run its regression tests
/goal Implement the parser fix and run its regression tests --budget 30
/goal --pause
/goal --resume
/goal --cancel
/goal --clear
```

In Companion's header and in the TUI, open **Goal: <status> - <time>** to see the status, iterations
used, iteration limit, and elapsed time. The button does not show the objective and disappears when
Vis completes the goal.

The TUI also has a **Limits** button for provider quotas and reset times. It does not need a toggle.

### Pause, resume, and cancel a goal

Pause, resume, and cancel wait in the normal message queue. To interrupt work at once, use **Stop**.

A resumed goal keeps its objective and usage. To resume without adding instructions, send
`/goal --resume`.

Completed, cancelled, cleared, and budget-limited goals stay stopped. Command-only turns and Council
notifications do not resume goals. Vis does not restart stopped goals in the background. Vis keeps
only the goals and replies in the conversation, not a separate history.

### Forget a goal

`/goal --clear` stops work on the goal. The model no longer sees the goal, and you cannot undo the
command.

### Iteration budget

`--budget N` limits model responses, not tokens. Each response counts once, even if it runs several
tools. Pausing and resuming keep the count. Without `--budget`, the goal has no limit of its own.

Put the budget before or after the objective. After a leading `--`, Vis reads the rest as the
objective, even a later `--budget`.

### How a goal ends

Vis completes a goal only with evidence, such as a passing test. If Vis cannot proceed, it marks the
goal blocked. A progress reply does not end the goal. Vis keeps working in the same turn.

### Goal states

| State | Meaning |
|---|---|
| `active` | Vis works on the goal. |
| `paused` | You paused the goal, or its turn failed or stopped. A new message resumes it. |
| `blocked` | Vis names what blocks the work. A new message resumes it if budget remains. |
| `budget_limited` | The goal used its iteration budget. Set a new goal to continue. |
| `complete` | Vis verified the work and gives the evidence in its reply. |
| `cancelled` | You cancelled the goal. |
| `cleared` | You forgot the goal with `--clear`. The apps do not show it. |

Only active time counts toward elapsed time. To control goals from your code, see
[how to set or read a goal](project-instructions-api.md#set-a-goal).

## Skills: /skill:name

Use `/skill:<name> [task]` to
[choose the instructions for a task](skills.md#use-a-skill-explicitly).

## Bash shortcuts: ! and !&

Turn on **Bash commands** in settings. Start a message with `!` to run Bash without sending the
message to the model:

```text
!git status        # run and wait for the output
!&npm run dev      # start in the background and return immediately
```

Use `!&` for servers, watchers, or long test runs. Vis saves the output in the transcript so later
turns can refer to it.

## See also

- To give Vis instructions for a specific task, read [Skills](skills.md).
- To run templates, skills, or goals from your code, read
  [Project instructions API](project-instructions-api.md).
- To set the same system prompt options in configuration, read
  [System prompt](configuration.md#system-prompt).
- To add a slash command in an extension, read
  [Slash commands in Extension API](extension-api.md#slash-commands).
