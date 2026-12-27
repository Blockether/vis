# Agents, prompts and tools

## Rules
- Keep the full prompt. In one benchmark round with `gpt-6.2-sol` it passed 11 of 11 tasks and a prompt of a quarter of
  its size passed 9, at the same cost. With the short one the model wrote files through the shell and lost steps to
  syntax errors.
- The rules of a runtime are in its package (`prompts` and `guides` of `vis-runtime.json`). Other arguments of a tool are
  only in its `doc`.
- Measure a prompt change on real models before it goes to `main`: `tests/local/shell-habits/`, then one benchmark round
  against the old prompt.
- Never change the texts or limits of folds and working memory without asking the user.
- One set of communication rules for every session: leader, subagent, API, CLI and automation
  (`contract/engine/prompts/common.txt`). Never make prose depend on whether a session is interactive.
- The prose beside tool calls is the note of a subagent. There is no separate note call.
- Team rows show prose, notes and results. Never show the questions of a subagent.
- Subagents have no step limits, file rules or permission requests. They cannot start subagents.
- Prompts put the language tools of a project before the shell. Name only tools that exist.
- When unsure how an agent should behave, compare with Pi.
