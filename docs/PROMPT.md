# Prompt parts

The table follows provider message order. Recorded bytes count UTF-8 content, including only wrappers or separators inside `content`. The recording normalizes paths, IDs and context. Before normalization, `chars` records 2,133, 2,524 and 615 characters.

| Order | Part | When present | Recorded bytes | Status |
| --- | --- | --- | ---: | --- |
| 1a | Agent name | Default base | 12 | Shared text. |
| 1b | Common rules | Default base, the same for every session and subagent | 1,246 | Shared text. |
| 1c | Runtime rules | Default base and a runtime with rules | 848 | Runtime package. The shared prompt shape includes this text when the package supplies it. |
| 1 instead of a–c | Custom system prompt | `SYSTEM.md` in the session root, global `SYSTEM.md`, or replacing config, in that order | — | Native reads these inputs. |
| 1d | Turn rules (voice) | A voice turn | — | The native voice rules, before config and files. The goal rules are not in the system prompt. They follow the words of a `/goal` request, so a session without a goal never sends them. |
| 1e | Config system_prompt | Non-replacing configured text | — | Native reads configured text. |
| 1f, 1g | APPEND_SYSTEM.md | Non-blank global file, then the file in the session root | — | Native reads these files. |
| 2a | Global, Ancestor, or Main guidance file | Global and ancestor files, then files in the session root; one part per file. The section text starts with "Project rules from the session root." | — | Native reads ordered files. |
| 2b | Linked filesystem guidance index | Added roots with guidance | — | Native lists file names in effective filesystem roots. It does not read their contents. |
| 2c | Extension project guidance index | Active extension project roots with guidance | — | Native lists approved loose extension projects after the session admits their workers. It does not read their guidance contents. Reviewed packages do not store the original project path. |
| 3a | Built-in tools and rules | Active built-in extension returns text; common then role-specific | 2,141 | Native adds the available shell, Council and role guides from the runtime presentation or the host. A disabled feature does not add its guide. Guest session history tools are not available. |
| 3b | Extension: name (optional audience) | Each active extension with non-blank text, common then role-specific | — | Native reads approved package declarations and runtime callbacks. Inspection reads the last evaluated text or the active declarations without calling the worker. |
| 3c | `Sandbox and <runtime display name> runtime` | Selected runtime supplies capabilities | 332 | Runtime package. `prompts.capabilities` is a template; the gateway fills it with session facts (`shell`, `shell_setting`, `shell_on`, `windows`), so each runtime keeps its own text. A worker with `prompt_sections` can still replace it in inspection only. |
| 4 | Session and environment context | Rendered standing context | 591 | Native records confirmed access, environment and Council scope. The native project digest does not infer a package-owned language. |

Sending and inspecting share section text from files, settings, packages and session facts. Requests can add turn text. Effective MCP servers add an extension guide. Inspection skips callbacks and completed-turn voice mode. Newer worker capabilities can appear in inspection while the sent system prefix stays fixed. The worker protocol fixture opts into `prompt_sections`, which staged workers omit.

A jailed session recorded 1,388 Foundation bytes and 444 normalized standing bytes.

Conversation messages are labeled `User requests`. The estimate groups parts in order by label and optional path, with separate framing and tool declaration counts. The provider measures actual usage.

See the [session context implementation plan](SESSION-CONTEXT.md) for snapshots, updates and folds.
