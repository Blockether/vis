# Prompt parts

The order is the order of the provider messages and their parts. The byte
column is the UTF-8 length of the `content` string in the populated prompt
recording (`tests/golden/read-populated-turns.json`). It does not contain
message wrappers or separators unless they are part of the content. The
recording normalizes paths, IDs and context text. Its `chars` field counts
characters before that normalization. The three message lengths are 2,133,
2,524 and 615 characters.

| Order | Part | When present | Recorded bytes | Status |
| --- | --- | --- | ---: | --- |
| 1a | Agent name | Default base | 12 | Same shared text in both hosts. |
| 1b | Common rules | Default base; interactive runs add progress rules | 1,246 | Same shared text in both hosts. |
| 1c | Runtime rules | Default base and a runtime with rules | 848 | Runtime package. The shared prompt shape includes this text when the package supplies it. |
| 1 instead of a–c | Custom system prompt | Workspace `SYSTEM.md`, global `SYSTEM.md`, or replacing config, in that order | — | Native reads these inputs; a static browser has no native files. |
| 1d | Turn rules (goal, voice) | A non-blank caller addition | — | Shared assembly puts goal rules and available native voice rules in this part before config and files. |
| 1e | Config system_prompt | Non-replacing configured text | — | Native reads configured text; browser does not read native configuration. |
| 1f, 1g | APPEND_SYSTEM.md | Non-blank global file, then workspace file | — | Native reads these files; a static browser has no native files. |
| 2a | Workspace or Main guidance file | Global and ancestor files, then workspace files; one part per file | — | Native reads ordered files. The browser has no native files. |
| 2b | Linked filesystem guidance index | Added roots with guidance | — | Native lists file names in effective filesystem roots. It does not read their contents. |
| 2c | Extension project guidance index | Active extension project roots with guidance | — | Native lists approved loose extension projects after the session admits their workers. It does not read their guidance contents. Reviewed packages do not store the original project path. |
| 3a | Built-in tools and rules | Active built-in extension returns text; common then role-specific | 2,141 | Native adds the available shell, Council and role guides from the runtime presentation or the host. A disabled feature does not add its guide. Guest session history tools are not available. |
| 3b | Extension: name (optional audience) | Each active extension with non-blank text, common then role-specific | — | Native reads approved package declarations and runtime callbacks. Inspection reads the last evaluated text or the active declarations without calling the worker. |
| 3c | `Sandbox and <runtime display name> runtime` | Selected runtime supplies capabilities | 332 | Runtime package. Inspection uses validated `prompt_sections` capabilities from a live or retained worker, or the descriptor text before binding. The worker does not replace the descriptor core. The worker lists each bound attachment shim; native replay matches the 332 bytes. |
| 4 | Session and environment context | Rendered standing context | 591 | Different rendering and host facts. Native records confirmed access, environment and Council scope. The native project digest does not infer a package-owned language. Browser reports its own facts. |

Host additions come from actual files, settings, packages and session
facts. A runtime package does not become a gateway constant. The browser
uses the same system prompt assembly as native. Both use the same section
text to send a request and inspect its prompt. The request can also contain
per-turn additions. The MCP guide is an extension part when the session has an effective MCP server. Native inspection does not run an extension callback
or recover the voice mode of a completed turn. Inspection can show a newer
worker capability body than the last model request. The turn does not
rewrite a system prefix already sent. The staged workers do not advertise `prompt_sections`; a separate worker protocol
fixture checks this path with an opted-in package.

In native replay, the first three parts match the recorded bytes: 12, 1,246
and 848. The sandbox part matches its 332 bytes. The Foundation part has
1,388 bytes and the normalized standing part 444 bytes from the real jailed
session. See [the field table](DIVERGENCE.md#native-prompt-replay-with-the-bound-attachment-shim).

The prompt also labels `User requests` on conversation messages. The
request estimate attributes parts in order, groups by label and optional path,
and reports framing and tool declarations separately. This estimate does not
replace the tokens measured by the provider.
