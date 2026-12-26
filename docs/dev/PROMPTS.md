# Agents, prompts and tools

## Rules
- The system prompt is short on purpose: each session pays for it in each step. It names the fast tools and how to find
  the rest (`apropos`, `doc`). A test limits its size.
- Help on a tool goes on its `doc` page: the `guides` of the runtime package, or the summary of the tool. Then check
  that `apropos` finds it by the words that a user would say.
- Measure a prompt change on real models before and after: `tests/local/shell-habits/`.
- Never change the texts or limits of folds and working memory without asking the user.
- One set of communication rules for every session: leader, subagent, API, CLI and automation
  (`contract/engine/prompts/common.txt`). Never make prose depend on whether a session is interactive.
- The prose beside tool calls is the note of a subagent. There is no separate note call.
- Team rows show prose, notes and results. Never show the questions of a subagent.
- Subagents have no step limits, file rules or permission requests. They cannot start subagents.
- Prompts put the language tools of a project before the shell. Name only tools that exist.
- When unsure how an agent should behave, compare with Pi.
