# Prompt parts

The prompt is short on purpose: each session pays for it in each step. It names the fast tools and how to find the rest. Help on a tool is on its `doc` page, see [Pages of `doc`](#pages-of-doc). A test in `host/runtime/session_prompt.rs` limits the size of the first message.

The table follows provider message order.

| Order | Part | When present | Status |
| --- | --- | --- | --- |
| 1a | Agent name | Default base | Shared text. |
| 1b | Runtime rules | Default base and a runtime with rules | Runtime package. `prompts.core` is a template with the same facts as `prompts.capabilities`, so it names only the project tools and the shell that the session has. |
| 1c | Common rules | Default base, the same for every session and subagent | Shared text: `contract/engine/prompts/common.txt`. |
| 1 instead of a–c | Custom system prompt | `SYSTEM.md` in the session root, global `SYSTEM.md`, or replacing config, in that order | Native reads these inputs. |
| 1d | Turn rules (voice) | A voice turn | The native voice rules, before config and files. The goal rules are not in the system prompt. They follow the words of a `/goal` request, so a session without a goal never sends them. |
| 1e | Config system_prompt | Non-replacing configured text | Native reads configured text. |
| 1f, 1g | APPEND_SYSTEM.md | Non-blank global file, then the file in the session root | Native reads these files. |
| 2a | Global, Ancestor, or Main guidance file | Global and ancestor files, then files in the session root; one part per file. The section text starts with "Project rules from the session root." | Native reads ordered files. |
| 2b | Linked filesystem guidance index | Added roots with guidance | Native lists file names in effective filesystem roots. It does not read their contents. |
| 2c | Extension project guidance index | Active extension project roots with guidance | Native lists approved loose extension projects after the session admits their workers. It does not read their guidance contents. Reviewed packages do not store the original project path. |
| 3a | Built-in tools and rules | A subagent | Native adds the guide of a subagent (`council_child`): its role is a rule, not help on a tool. |
| 3b | Extension: name (optional audience) | Each active extension with non-blank text, common then role-specific | Native reads approved package declarations and runtime callbacks. Inspection reads the last evaluated text or the active declarations without calling the worker. |
| 3c | `Sandbox and <runtime display name> runtime` | Selected runtime supplies capabilities | Runtime package. `prompts.capabilities` is a template; the gateway fills it with session facts (`shell`, `shell_setting`, `shell_on`, `session_root`, `languages`, `windows`), so each runtime keeps its own text. A worker with `prompt_sections` can still replace it in inspection only. |
| 4 | Session and environment context | Rendered standing context | Native records confirmed access, environment and Council scope. The native project digest does not infer a package-owned language. |

Sending and inspecting share section text from files, settings, packages and session facts. Requests can add turn text. Inspection skips callbacks and completed-turn voice mode. Newer worker capabilities can appear in inspection while the sent system prefix stays fixed. The worker protocol fixture opts into `prompt_sections`, which staged workers omit.

Conversation messages are labeled `User requests`. The estimate groups parts in order by label and optional path, with separate framing and tool declaration counts. The provider measures actual usage.

## Pages of `doc`

The gateway gives these pages to the session before each turn. `apropos` searches their text.

| Page | When present | Text |
| --- | --- | --- |
| `bash` or `powershell` | The shell is on | The tool, then `guides.shell` of the runtime. |
| `council` | The session can start subagents or is in a Space | `guides.council_lead`, `guides.council_messages`, then the list of the calls. The page of each `council.` call names this page. |
| `rs`, `js`, `py`, `clj` | The language is in the project | `vis_lang::GUIDE` in the syntax of the runtime, then the list of the calls. |
| `mcp` | The session has an MCP server | `guides.mcp`. |
| `read_session` | Always | The tool, then `guides.history`. |

Skills and manual pages are in the same search. The prompt does not list them.

See the [session context implementation plan](SESSION-CONTEXT.md) for snapshots, updates and folds.
