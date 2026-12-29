# Changelog

All notable changes to Vis are in this file. `cargo run --bin vis-changelog -- release <version>`
writes each section from the `Changelog:` and `Breaking:` commit trailers.

## [Unreleased]

**Breaking, API:** `GET /v1/sessions/:sid/activity/:aid` and `GET /v1/sessions/:sid/activity/:aid/export` are gone. In the SDK these
were `get_session_activity` and `get_session_activity_export`. Read `GET /v1/sessions/:sid/turns/:tid/steps`, in the SDK
`client.routes.get_session_turn_steps`. Each block has its `activity` there. <!-- 6dd4dae85 -->

## [v1.10.0] - 2026-12-18

### Highlights

- Extensions: the prompt is fixed text in `vis-extension.json`; per-session text comes from a `context` callback.
- Time values follow one rule: typed timeouts are seconds, stored durations end `_ms`, instants end `_at`.
- Companion: new settings layout, model picker, image editor and interactive previews in chat.
- Sessions without extensions can run on bundled MicroPython when CPython is missing.

### Breaking changes

- API: Read idle_ms, uptime_ms and timeout_ms instead of idle_s, uptime_s and timeout_secs; loose extensions send timeout_ms and wait_ms. <!-- 42a1c54e9 -->
- API: Read started_at, finished_at, published_at, resets_at, fetched_at, expires_at, step_ms and elapsed_ms instead of the old *_at_ms, since_ms and *_secs keys; hook started_at/ended_at and prompt audit times are now epoch milliseconds. <!-- 78a28aee9 -->
- Agents: Read busy_started_at instead of busy_since; read elapsed_ms for the current agent or team time. <!-- f5a2d2c17 -->
- Council: Pass task.wait(timeout=<seconds>) instead of timeout_ms, council.ask*(reply_timeout=...) instead of reply_timeout_s, and seconds to shell wait, result and wait_first. <!-- 5f36c5376 -->
- Council: With reply_required=True, name the sessions in ping=[...]; ping="all" is refused. <!-- d61fc935c -->
- Council: Use the short ids (a2, w1, p19) or a bare session UUID; old long task handles are refused. <!-- 4419984f4 -->
- Engine: If you pinned a large title model, remove the pin or select a supported small model to keep model-generated titles. <!-- 801189a55 -->
- Extensions: Replace extension requests and approve with declared permissions and run /reload. <!-- 040df104e -->
- Extensions: Move prompt text into vis-extension.json and return text from a context callback instead of a prompt callback. <!-- 468de16a9 -->
- History: read_session no longer takes view, iteration, block, offset, limit, log or text_offset; walk the index instead. <!-- 1ff506a4c -->
- History: Session.inspect and GET /v1/sessions/:sid/inspect are gone; call Session.history() or GET /v1/sessions/:sid/history and read texts with .read(). <!-- 9587900b4 -->
- History: read_session() and Session.history() have no session usage; sum turns[i].usage instead. <!-- 8a9244f4a -->
- Python: If you configured a different interpreter, select CPython 3.12 or newer. <!-- 8d59c37d6 -->
- Python: Code that base64-decoded the result of read_attachment in py3 uses the bytes directly. <!-- 9d0babb7c -->
- Runtime: When upgrading to SDK 0.10.0, use the provider fleet returned by router edits and read remote shell logs through the client instead of a local path. <!-- d92087a65 -->
- Runtime: For Vis subprocesses, use env=None or update a copy of os.environ instead of passing a partial or empty environment. <!-- 3969469db -->
- SDK: Pass a std::time::Duration as timeout to vis_lang::wait_for_changes, CallContext::input_poll and CallContext::bus_poll. <!-- b5187bb33 -->
- SDK: Use duration= for notify.*, and flush= and timeout= for View.open and vis.ui.app, all in seconds, instead of duration_ms, flush_ms and timeout_ms. <!-- 2daab53d5 -->
- Settings: Remove toggles.introspection from your config. Disabling session reads is no longer supported. <!-- 856ad7eaa -->
- Terminal: Use Home instead of Ctrl+A to move to the start of the line. <!-- 3d741d120 -->

### Added

- Audio: Companion records smaller Astra audio attachments when AAC is available, and local transcription reads MP3 and AAC in M4A. <!-- 42143b51e -->
- Brand: Vis now has a yellow-striped V, light and dark logos, and matching app and browser icons. <!-- c0111a493 -->
- Chat: After a reply, press Tab or tap a suggestion to edit it before sending. <!-- 253257c99 -->
- Cli: Use vis infer for text, image, and audio decisions, and download the D3 Edge image projector with --projector. <!-- 3107fa3fa -->
- Clients: Model menus can pin a model on one account of a provider, and the session shows which account it runs on. <!-- 129567689 -->
- Companion: Files, Review, Processes and Live now have icons beside their names. <!-- 1c55e54cf -->
- Companion: Source and Preview now share a rounded border and match the height of Finder. <!-- 2a7329345 -->
- Companion: The Processes tab now shows live output with a process switcher, copy and expand controls. <!-- 765636685 -->
- Companion: Tap a marked session ID in a message to open that session in Companion. <!-- c03b22554 -->
- Companion: Session links in chat show the session title and follow renames. <!-- 8f6f705d9 -->
- Companion: Paste a marked session ID to see its title and Vis icon before sending. <!-- 2d7a642e5 -->
- Companion: Pasted web links show available page titles, and words no longer touch image chips in chat. <!-- 7cd1a682f -->
- Companion: Open Model routing directly in machine settings without expanding Providers. <!-- eb5a35354 -->
- Companion: Machine settings now group Agents and Subagents under Routing without preset counts or descriptions. <!-- 834eea3b5 -->
- Companion: Routing now explains how to choose models for chat and delegated tasks. <!-- 05b9db381 -->
- Companion: Find Routing under LLM Providers, with compact dividers for settings subsections. <!-- 6e2ab3baa -->
- Companion: A filled pill highlights the selected routing mode for agents and subagents. <!-- f2bd9e42d -->
- Companion: Models now separates provider accounts, routing and behavior into three tabs. <!-- 48b78022e -->
- Companion: Switch between Agents and Subagents directly in Routing without expanding rows. <!-- 523758d1f -->
- Companion: The session sidebar has shorter tabs, tighter file rows and icons for open and closed folders. <!-- fbaa0de3c -->
- Companion: Record and preview audio, camera or screen clips in Companion and send them to a compatible model. <!-- 808cfb76f -->
- Companion: Use the eye beside a Markdown file name to switch between source and preview on phones and desktops. <!-- 3e6783440 -->
- Companion: Use the eye beside an HTML file to preview its styles and run embedded scripts in isolation. <!-- 6a483f32f -->
- Companion: The machine switch stays at the bottom of the sessions panel. <!-- 3bdca9b69 -->
- Companion: Use arrows to scroll through file tabs or pick an open file from the tab count menu. <!-- e4158c39b -->
- Companion: Open settings for the selected machine from the bottom of the sessions list. <!-- 13c620a4e -->
- Companion: Check provider usage and reset times in the new desktop status bar. <!-- 4036765bb -->
- Companion: Open an edited file in Review from the arrow beside its path in Activity. <!-- 8c4726a7d -->
- Companion: Use the arrows on a crowded file bar to reveal the next hidden tab without switching files. <!-- b628dbaa1 -->
- Companion: Open files in Finder or an editor from the tab bar and see more code when the path row is empty. <!-- 70420f5a8 -->
- Companion: Search and preferences sit beside the new project button when the session list is visible. <!-- 4375f5700 -->
- Companion: The message list shows numbered two-line prompts and previews a message when the pointer rests on it. <!-- 376287315 -->
- Companion: A small clock marks the time until each usage limit resets. <!-- 101ae9e20 -->
- Companion: The session list toggle stays next to the VIS logo with or without a session open. <!-- 69457a761 -->
- Companion: The outline labels turns T1, T2 and so on, with a dot for running replies and no label for completed ones. <!-- eb507aac7 -->
- Companion: The top bar no longer shows the VIS name and eye logo. <!-- 7096f2c83 -->
- Companion: Use the arrows beside the sidebar toggle to go back and forward through sessions you visited. <!-- 0b5629313 -->
- Companion: Suggestions above the message field now use italics and show the Tab shortcut on desktop. <!-- 3f9960fcf -->
- Companion: A yellow line and a label above the suggestion leave more room for its text. <!-- 2073fdbe2 -->
- Companion: Slash commands like /goal appear as chips in the editor and chat history. <!-- 168667045 -->
- Companion: Browse project, installed and extension skills in separate tabs in Settings. <!-- 4b1257c54 -->
- Companion: Open Resources on the desktop usage bar to compare shell CPU and memory across sessions and filter terminals. <!-- 97b70efe4 -->
- Companion: Switch between speech, generation, decision models and idle timeouts in the Engines tab bar. <!-- 0b2299cd6 -->
- Companion: Settings now opens over the whole window instead of a framed box. <!-- 772848337 -->
- Companion: A new session now asks "What's next in <project>?" instead of a generic prompt. <!-- 55bf7a30f -->
- Companion: Settings shows a search icon in place of its title bar; click it to search. <!-- 3a73b144b -->
- Companion: The Settings search icon sits at the left of its band. <!-- 79d5a6975 -->
- Companion: Settings now lists its sections on the left and shows one at a time. <!-- c478e2ec4 -->
- Companion: Settings lists the machine and its sections under one Machines heading. <!-- 260a37073 -->
- Companion: Settings pages show each group as a titled card of rows. <!-- 1437d14dd -->
- Companion: The keep-awake menu has a ? button that explains On, Agent and Off. <!-- 98a723713 -->
- Companion: The Companion lists provider accounts and can add, sign in, sign out and read limits for each one. <!-- 92721c93e -->
- Companion: The Companion session header shows which account the session runs on. <!-- ccce847db -->
- Companion: The Companion asks whether a sign-in with a known team workspace is the same account or a new one. <!-- 5f4c9112c -->
- Companion: The model picker opens above the model button, with providers, models, reasoning and speed in one panel. <!-- dd79d5d43 -->
- Companion: Attached source files open as code with syntax colours and line comments, for about 90 languages. <!-- e6dec6447 -->
- Companion: The composer shows only the model; reasoning, thinking summary and speed are set in the model picker. <!-- d2ce9a9c5 -->
- Companion: The composer shows the model with its logo and reasoning level next to the send button. <!-- 53413ee94 -->
- Companion: In the composer, send sits next to the text, the microphone next to +, and the model on the right. <!-- fa511c65f -->
- Companion: The next-message suggestion no longer shows a Tab badge; Tab still accepts it. <!-- d8c390448 -->
- Companion: Starting hands-free voice no longer shows a "Finishing microphone setup" notice above the composer. <!-- e050fd613 -->
- Companion: The model chip shows the reasoning level in brackets and italic, for example (balanced). <!-- d30bea990 -->
- Companion: The send button is filled in the accent colour, and the composer buttons are evenly spaced. <!-- 3dca53fb8 -->
- Companion: Denying the microphone, camera or screen prompt no longer shows "Recording permission denied." over the composer. <!-- f17627a2b -->
- Companion: The turn outline rail and its previews no longer show next to the transcript. <!-- 6e0ba8255 -->
- Companion: The session list is flatter: folder icons, quiet captions, no row rules. <!-- 2dc4c3b12 -->
- Companion: In a session, ← opens the leader and → opens the working subagent. <!-- 9cb04614e -->
- Companion: The session list starts with a Projects header; add a project or fold them all from there. <!-- 17fb58b16 -->
- Companion: Start a session from the top of the list or the plus on a project, no menu needed. <!-- 4b3ca7538 -->
- Companion: Companion builds reject missing license evidence and include the font license. <!-- 876424df4 -->
- Companion: Starred sessions are pinned above projects, project lists scroll without pages, and New session sits at the bottom on phones. <!-- 0626c163f -->
- Companion: Pinned sessions can be folded, and the fold arrow sits right of the name, shown on hover on desktop. <!-- 68dbfb2f7 -->
- Companion: Project headers drop their session counts and show a dot when something is new. <!-- 918384a2c -->
- Companion: Cards, buttons, fields and menus have slightly rounded corners. <!-- 3c2f820fc -->
- Companion: Copy and fork now sit as icons under each message, not in its header. <!-- ae07c579f -->
- Companion: On a phone the answer footer shows the model and time; tap the icon for all stats. <!-- f2917684a -->
- Companion: One search: the sidebar search lists the open session's matches first, and Cmd+F opens it. <!-- d2b7ac68c -->
- Companion: The session menu opens from a down arrow next to the session title, or from the title itself. <!-- 97767d0ed -->
- Companion: Image editing opens a full editor with pen, text, rectangle, eraser, stroke width and more colours. <!-- e0abcade7 -->
- Companion: The session title menu now offers Pin, Rename, Fork, Archive and Delete, and sessions are pinned instead of starred. <!-- 4ebc050e0 -->
- Companion: The desktop sidebar now starts with Vis and its menu, as in Codex; with the sidebar hidden, a pencil starts a new session. <!-- ff1053d0e -->
- Companion: Step digests show a short title and an icon for commands, edits or attachments alongside the counts. <!-- 8488c5c23 -->
- Companion: Compare named designs and use interactive previews in the chat. <!-- 8c85a8d0d -->
- Context: Fold receipts show estimated savings or growth and diagnostics retain the next input measurement. <!-- 00884e02d -->
- Council: task.wait takes timeout in seconds and mode="all"; council.ask takes reply_timeout. <!-- 5f36c5376 -->
- Council: council.changed() also wakes on a ping to the session and lists it in pings. <!-- cb42cc5ec -->
- Council: Council can name the sessions that changed a file and ping only them. <!-- d93ebb99c -->
- Council: Council tasks, workers and processes now show short ids like a2, w1 and p19. <!-- 4419984f4 -->
- Extensions: External agents that use vis-agent mcp serve, such as Claude Code, can subscribe to vis://council/changes to learn of Council pings. <!-- 4a664689c -->
- Extensions: Extensions whose tool parameters name a time unit, such as timeout_ms, now get a warning; use timeout in seconds. <!-- f81aab6f8 -->
- Extensions: MCP tools are bound as native calls, such as linear.get_issue(id). <!-- 8f11b38b9 -->
- Extensions: MCP prompts are callable as server.prompts.name(...), and MCP resources show in list_attachments() and read with read_attachment(). <!-- f2f276573 -->
- Extensions: Extension prompts come from the manifest; per-session text comes from the context callback. <!-- 468de16a9 -->
- Files: Files shows Git status in the folder tree and search results. <!-- d921dd0ab -->
- Gateway: Language tools can follow file changes across commits and restores, and queued builds no longer wait indefinitely. <!-- 0191f6c09 -->
- Gateway: MCP clients can subscribe to workspace changes, and Rust REPLs can warm up in the background without blocking the caller. <!-- 3fbcb34bd -->
- Gateway: Choose when Vis prevents idle sleep and see whether the gateway holds a sleep lock. <!-- 0c5587342 -->
- Gateway: Gateway start accepts --identity auto, local, remote or disabled. <!-- dddfedb2a -->
- History: read_session shows an index; `await x.read()` reads any text whole. <!-- 1ff506a4c -->
- History: read_session shows each block's shells with exit codes and each iteration's routing failures. <!-- 59451cc1c -->
- History: Extensions read history with Session.history(), the same index the agent gets from read_session. <!-- 9587900b4 -->
- Jail: Windows sessions support process groups, priority and resource limits for subprocesses, and pass inherited handles through the sandbox. <!-- c49afa43f -->
- Llm: Saved provider sign-ins move to ~/.vis/auth/ on update. <!-- 30fb2e6a6 -->
- Manual: Docs and Extension Center share light and dark themes, custom disclosure arrows and a text-only extension list. <!-- dcc1ce857 -->
- Manual: Extension rows show stars and downloads at the top right, and the header uses new catalog and theme icons. <!-- 4d75ca3b4 -->
- Manual: Tags sit beside extension names, with stats and dates in a separate column on wide screens. <!-- 6b479fbce -->
- Manual: Extension rows show the update date beside the version, with stats alone at the top right. <!-- 8ae8512be -->
- Models: The gateway can add provider accounts and sign in, sign out and read status and limits per account. <!-- eb6394806 -->
- Models: A session and its new subagents stay on the provider account they ran on. <!-- b8fe7c0ae -->
- Models: A model picked with an account runs on that account first. <!-- b2e473c84 -->
- Models: A model out of quota no longer blocks the account's other models, project providers out of quota are skipped when routes are chosen, and a provider is retried with one request when its limit resets. <!-- 015df6612 -->
- Models: When a new sign-in has the same team workspace as another account, Vis asks whether it is the same account instead of guessing. <!-- 2f3fb3b64 -->
- Oauth: The Vis sign-in page now shows a distinct symbol for each result in light and dark mode. <!-- 8a243961a -->
- Oauth: The sign-in page animates the result and lets you return to Vis on mobile or close the tab on desktop. <!-- 72f94fdb9 -->
- Oauth: The sign-in page now stacks three tiles and draws the result on top. <!-- 79d3b800f -->
- Oauth: The sign-in animation traces a curve from a local peak to a higher one. <!-- 356cb0886 -->
- Picker: The model picker lists the strongest model first, shows what each model reads, and stays in place after a refresh. <!-- fb4430512 -->
- Python: Vis checks that the system Python is CPython before starting a Python worker. <!-- 8d59c37d6 -->
- Python: In Python, read_attachment returns bytes, and a print of it or of an MCP answer shows short text, not base64 or a whole mapping. <!-- 9d0babb7c -->
- Python runtime: Agents use show, grep and edit for files instead of cat, sed and rg in the shell. <!-- 75ad426e3 -->
- Resources: The resources panel shows how much memory Vis uses next to other programs and free memory. <!-- d67758ac7 -->
- Resources: The resources panel shows CPU and swap use next to memory. <!-- 65dff2f6a -->
- Runtime: On supported macOS and Linux machines, new sessions without extensions can use bundled MicroPython when system CPython is unavailable. <!-- 842c88235 -->
- Runtime: New sessions without extensions use bundled MicroPython automatically when system CPython is unavailable, including on Windows x64. <!-- a74a930ae -->
- Runtime: The portable runtime supports Windows arm64 sessions, dependency-free tools on Unix and more checkpoint data. <!-- efdf731d4 -->
- Runtime: Vis now builds its Python runtime and SDK from the same checkout and reuses unchanged runtime packages. <!-- 59282114a -->
- Runtime: Both Unix Python engines now use the same SDK and contract files, including when a cached runtime is packaged. <!-- c19756030 -->
- Runtime: Use detach=True on macOS and Linux without a jail to start a command without a Vis task or logs. <!-- e9c5b540e -->
- Runtime: Python sessions preserve shared containers across restarts, and portable sessions can parse Python source and run commands through the gateway. <!-- 00c713a6e -->
- Runtime: Both Python engines preserve binary process input and output through the gateway, and portable Python handles more syntax. <!-- 61aae68f9 -->
- Runtime: Both Python engines support empty or replacement process environments and check signal zero without killing the task. <!-- ddf928c67 -->
- Runtime: Both Python engines can request a new POSIX session without detaching the child from gateway supervision. <!-- c141749df -->
- Runtime: Python subprocess calls accept preexec_fn made from os.setsid, os.setpgrp, os.umask, os.nice, resource.setrlimit and signal resets; the jail applies them before exec. <!-- a716f03fe -->
- Runtime: Python sessions can pass open file descriptors to jailed subprocesses with pass_fds on both engines. <!-- 9c3ca8190 -->
- SDK: Rust extensions can score text, images or WAV audio and check local model availability. <!-- 8a07522b7 -->
- SDK: The Python SDK can add provider accounts and sign in, sign out and read limits per account. <!-- 83b004e24 -->
- Sessions: A session can be pinned to one account of a provider. <!-- 93516386e -->
- Settings: Agents and subagents can always read saved sessions on this gateway. <!-- 856ad7eaa -->
- Speech: Vis shows the projector installation command when D3 image weights are missing. <!-- e66c86512 -->
- Speech: D3 Edge can use images after installing its optional projector. <!-- 5c193d9d9 -->
- Speech: Extensions can generate text from prompts, images or audio with local GGUF models listed in Engines. <!-- d2bf02c9c -->
- Speech: See available local engines and devices and run MLX text models on Apple Silicon with the optional helper. <!-- 5412c2d62 -->
- Terminal: The terminal client lists provider accounts, adds one with a label and signs in or out of each. <!-- 32460d13e -->
- Terminal: The terminal client asks whether a sign-in with a known team workspace is the same account or a new one. <!-- 6f8bdc7e1 -->
- Voice: Choose speech engines of your signed-in providers, such as OpenAI or ChatGPT dictation, beside the local ones. <!-- a7886e138 -->
- Voice: Hands-free voice can use your provider's speech engines, such as ChatGPT dictation, and falls back to local speech. <!-- c97a92b8a -->
- Windows: On Windows, jailed commands reach allowed domains through the proxy, and pip and pytest work in the jail. <!-- 524c3c849 -->

### Changed

- History: read_session no longer shows a session usage total; each turn keeps its own. <!-- 8a9244f4a -->

### Fixed

- API: Shell snapshots now report idle_ms and timeout_ms in milliseconds. <!-- 42a1c54e9 -->
- API: Wire times now use *_at keys in epoch milliseconds and durations use *_ms keys. <!-- 78a28aee9 -->
- API: The shell API accepts the documented environment, session and launch options. <!-- 87ec3bc0a -->
- API: A block no longer fails after 4096 tool calls. <!-- 3185ec446 -->
- Agents: Agent and team times in Council, read_session and the SDK no longer read 0 while agents work. <!-- f5a2d2c17 -->
- Attach: Attached files such as .py, .rs or .ts now get their real media type instead of application/octet-stream. <!-- 0220c5f39 -->
- Audio: Models that accept the imported audio format receive the file directly, including when you send a queued message now. <!-- 6a30b52e5 -->
- Ci: The Python SDK now includes response types for gateway resources. <!-- c6fc20d61 -->
- Companion: MCP server rows have even spacing and no longer show tool counts. <!-- 8acf76a78 -->
- Companion: Queuing a message scrolls to the latest reply and follows it as it grows. <!-- ed68b860b -->
- Companion: Files lists hidden and empty folders on demand and shows Markdown in a readable layout with a Source and Preview switch. <!-- c2f59be8c -->
- Companion: Machine settings no longer show Automations or an empty Extensions section. <!-- 47a98d92d -->
- Companion: Widening the side panel now leaves more room for chat. <!-- b569a3666 -->
- Companion: Click anywhere on a source line or drag across lines to comment in Files. <!-- 484fb2ca0 -->
- Companion: Review actions show a hand across the whole button and only highlight when available. <!-- be307a16c -->
- Companion: Markdown and diff view controls now have square corners and a visible divider between options. <!-- 72ba6a7eb -->
- Companion: Verbosity, Codex speed and automation controls now react while the gateway saves the change. <!-- a43e63c82 -->
- Companion: Markdown previews now fill the Files pane with a small margin on each side. <!-- 456138c4c -->
- Companion: Settings switches and choices respond immediately and revert if the gateway refuses the change. <!-- 47e254b31 -->
- Companion: Buttons now show a hand across their entire clickable area, including over icons, and a blocked cursor when disabled. <!-- 5faa20049 -->
- Companion: The Processes tab appears only when there are processes to show. <!-- 5173d19d3 -->
- Companion: Expand either model setting under Providers to edit session or subagent models. <!-- cf05e45b6 -->
- Companion: Opening Settings no longer pushes Theme down when thinking modes load. <!-- 8bc73ad87 -->
- Companion: The saved thinking modes switch stays active while Settings refreshes. <!-- b9a876701 -->
- Companion: Each process has a left chevron to toggle output and a status dot next to its running time. <!-- a6fc7cabc -->
- Companion: Expanded logs fill the window. Process output no longer shows a fake cursor or a process counter. <!-- 634552ae2 -->
- Companion: Companion draws sequence diagrams without a language label and accepts Mermaid labels in any case. <!-- 1206ad0a2 -->
- Companion: Paste a session ID and start typing after the link without adding a space yourself. <!-- d9b66ee5a -->
- Companion: Scrolling up loads older turns without a count divider, even if the browser misses the history marker. <!-- 5fd1ab454 -->
- Companion: Links are clickable before sending, and pasted text no longer sticks to an image. <!-- 2858040f1 -->
- Companion: Mermaid diagrams no longer need a separate download when you open a chat. <!-- 057df4406 -->
- Companion: Selecting chat text no longer highlights the turn status or timer. <!-- 17a18b7b8 -->
- Companion: Routing now highlights the entire active tab, like Files and Review. <!-- 5ef76700d -->
- Companion: Routing tabs take up less vertical space. <!-- 6e1c39e48 -->
- Companion: Switching sessions restores both sidebars, the selected tab, open files and expanded folders. <!-- 24c246817 -->
- Companion: Files restores the list and scroll position immediately while checking for changes in the background. <!-- 06514e15c -->
- Companion: The transcript keeps your place as a reply finishes and a next-prompt suggestion arrives. <!-- c780341cd -->
- Companion: The Files sidebar no longer triggers a React Compiler error in development. <!-- 347878990 -->
- Companion: Accounts with only unlimited quotas no longer show an expandable limits row. <!-- 1bddd9518 -->
- Companion: The phone sidebar stays open after a tap and the transcript scrolls without a visible scrollbar. <!-- 6c180bef0 -->
- Companion: The provider menu now uses plug and brain icons for Reconnect and Thinking level. <!-- fc8755cdd -->
- Companion: The file search bar now uses smaller icons. <!-- 15c2387f7 -->
- Companion: Sidebar tabs now sit closer together with text aligned to the icons. <!-- 74ab53f79 -->
- Companion: The sidebar gives tabs more room and shows background tasks under Tasks with a pulse icon. <!-- 66be2a075 -->
- Companion: Switch between Markdown source and preview on mobile and see a balanced file header. <!-- 550d8d817 -->
- Companion: Source and Preview sit on the right and take less space on phones. <!-- 661b053f0 -->
- Companion: Draw with a bottom toolbar and undo or redo strokes with keyboard shortcuts. <!-- affa1e33b -->
- Companion: The image toolbar has even margins and closing a session stream no longer logs a false warning. <!-- 012ec40d0 -->
- Companion: Copy, share and download now have the same spacing as the drawing controls. <!-- 6e533e59d -->
- Companion: The preview icon and file name sit closer to the left edge on mobile. <!-- c60c961c7 -->
- Companion: Loading older messages no longer shows a network error when the session renews its connection. <!-- af80ab7e3 -->
- Companion: Closing a file preview no longer leaves the file tree stuck loading. <!-- cad1d1bb5 -->
- Companion: The file list reloads automatically if its cached result disappears. <!-- d2aa8f130 -->
- Companion: HTML previews fill the file pane when Chrome shrinks sandboxed pages on high-density screens. <!-- 8a7152512 -->
- Companion: New sessions show thinking, verbosity and speed with the model without waiting for another settings request. <!-- 648a083f7 -->
- Companion: The file list stays open by default when you open files in tabs. <!-- 0724e6eab -->
- Companion: Scroll file tabs with the mouse wheel and keep the selected tab in view when switching files or resizing the panel. <!-- e6834e8e7 -->
- Companion: Open the file list with a single down arrow next to the close button. <!-- 8e02714f0 -->
- Companion: The usage bar shows provider logos and remaining limits, updated every three minutes. <!-- a18d3628a -->
- Companion: The usage panel shows each provider and its remaining allowance on one line without tabs. <!-- ff7008630 -->
- Companion: The message outline fades when idle and no longer narrows the conversation. <!-- 2f41840a5 -->
- Companion: Markdown and HTML tabs keep their file icons, with preview and compact app controls beside the tabs. <!-- 8d53eb35c -->
- Companion: Reply footers on phones show the model without its provider prefix. <!-- b28ab9641 -->
- Companion: Usage shows reset times in a separate column on the right. <!-- 687ebb90e -->
- Companion: Search and settings icons now match the visual size of the plus button. <!-- 7cea83142 -->
- Companion: Usage pairs each percentage with its bar and each reset time with its clock, leaving more room for account names. <!-- 3d1b6d3cb -->
- Companion: Search and settings stay in the sidebar and disappear when you hide it. <!-- b50039f46 -->
- Companion: Answer previews now stay justified when the browser wraps the text. <!-- e34439dd8 -->
- Companion: The session list on phones starts below the safe area without an empty header. <!-- c5fc95fcd -->
- Companion: The model, token count, cost and timing under replies are easier to read on phones. <!-- 60ac4b7b4 -->
- Companion: Response stats take less space on phones while keeping the desktop size. <!-- 08ead9a65 -->
- Companion: Italic prompts now use the same justification as answers in message previews. <!-- 0403827d8 -->
- Companion: Switching sessions no longer shows errors from a previous session’s settings. <!-- 28a23ee7f -->
- Companion: Messages keep even spacing on phones and desktops, and short code names stay together. <!-- f7f5f587e -->
- Companion: Pasting an image at the end of a message shows the last line and keeps scrolling inside the message box. <!-- abe0557c1 -->
- Companion: The cursor stays next to a pasted image when it wraps in Safari. <!-- 5336a92cf -->
- Companion: You can close a composer notice, and retrying a setting successfully clears its error. <!-- e44240609 -->
- Companion: The cursor has an editable space beside a pasted image or text block, even at a line break. <!-- 512f298fd -->
- Companion: Companion hides recording controls on insecure pages and shows smaller notices above the message box. <!-- a300db5f0 -->
- Companion: Paste chips now show just the label and number in both the editor and transcript. <!-- ca4fa0a2e -->
- Companion: The team panel and its timeline stay open when you scroll away and back in a long session. <!-- 1124c8af8 -->
- Companion: The right sidebar slides in from the right and shifts the chat underneath it on phones. <!-- dd005a86f -->
- Companion: Long suggestions now fit on one line above the message field without covering Send. <!-- 8b756451e -->
- Companion: You can switch conversations and return to suggestions received in the background. <!-- 01aadf859 -->
- Companion: Swiping back on a phone now opens the screen revealed by the gesture. <!-- e27f22cf7 -->
- Companion: Unreadable shared files no longer show an alert over the message field. <!-- 86e2d17f1 -->
- Companion: A swipe from the edge no longer switches recent sessions on a shifted pane. <!-- d4f07e74c -->
- Companion: Suggestions use the same text alignment as messages and leave more space on the right. <!-- 1caccfa0d -->
- Companion: The session header takes less space and has a clearer divider on phones and desktops. <!-- 34bb2220a -->
- Companion: Choose Record video or Record screen from the + menu instead of the message bar. <!-- d1d83d56d -->
- Companion: On phones, the time, turn number and actions now sit at the right edge of the message header. <!-- 4bff8206c -->
- Companion: The session header shows connection status only while reconnecting. <!-- d12ce1673 -->
- Companion: Editing an image or pasted text keeps the cursor where you were typing. <!-- 8c6813dad -->
- Companion: The sidebar toggle and history arrows now sit beside the chat title, even when no session is open. <!-- 7ce42ee87 -->
- Companion: Changing the model or response options keeps your place in the draft. <!-- 8d0b1d4c3 -->
- Companion: Council replies show a reply arrow and a turn preview with the question and answer. <!-- 421a16ab9 -->
- Companion: Files picked with @ appear as compact chips without adding instructions to your message. <!-- de4e18894 -->
- Companion: Sidebar tabs keep room for scrolling while content loads or changes. <!-- 22a700f14 -->
- Companion: The /goal chip uses a smaller, simpler target icon. <!-- 949a7035d -->
- Companion: The goal chip reads GOAL while copying it preserves /goal. <!-- 9f88b5404 -->
- Companion: All command chips now show uppercase names without the leading slash. <!-- fcd32f840 -->
- Companion: Use the session arrows on phones instead of swiping the title, and return to a parent without losing forward history. <!-- 28d7ddede -->
- Companion: The recorder no longer opens over the system permission prompt. <!-- 881ccd571 -->
- Companion: Command suggestions now match the uppercase chips and no longer include /help. <!-- 2bd97ec2b -->
- Companion: Session arrows fade when there is nowhere to go. <!-- 36d0e44d6 -->
- Companion: Tasks shows the list and reads output only when you open a task. <!-- fad4ed098 -->
- Companion: New chats show Untitled and update their heading as you type or send a message. <!-- d20b12cb2 -->
- Companion: Reopening a running chat shows image chips without waiting for the attachment download. <!-- b10316858 -->
- Companion: Long running turns no longer restart the same history download on every step. <!-- 19749cb99 -->
- Companion: Commands, files, images and pastes now line up without visible borders or taller message rows. <!-- 5c27baf56 -->
- Companion: The command picker shows commands as typed, without a heading. <!-- ded4579ed -->
- Companion: Images and pastes now line up with the start of message text. <!-- a2c32d30b -->
- Companion: Queuing a message near the end keeps the latest reply visible. <!-- 331a28002 -->
- Companion: Session links now show a readable square V in both light and dark themes. <!-- da0d60464 -->
- Companion: The video recorder is wider and the stop icon sits beside its label. <!-- a6a39e176 -->
- Companion: Hover over the target beside the session title to see goal status and elapsed time. <!-- 412f6603a -->
- Companion: Opening older steps fills the screen first and mounts the rest in batches. <!-- a0968eb60 -->
- Companion: Session headers and lists now hide image markers, paste markers and leading slash commands. <!-- aa0871bfd -->
- Companion: Opening a long live turn keeps the latest line in place while earlier steps load. <!-- b2a2699eb -->
- Companion: Returning to Generation while it loads no longer starts a competing catalog request. <!-- 07eeaae0b -->
- Companion: Session links and supported iOS and Android launchers now show a white Vis tile with a dark V in dark mode. <!-- 910bfb4c0 -->
- Companion: Use the coffee cup on the bottom bar to control sleep and check the gateway’s current state. <!-- fcf4902e7 -->
- Companion: The sleep menu is easier to read and only appears when the gateway reports sleep support. <!-- 1c26cd2ec -->
- Companion: The coffee cup no longer has a solid background when the menu is open. <!-- 7f9e5da3c -->
- Companion: The sleep menu, options and selection mark now have square corners. <!-- a39675d52 -->
- Companion: The sleep menu now uses the same border and shadow as Resources. <!-- 3d0c8f6a9 -->
- Companion: Desktop session headers keep the history arrows without a separate parent chevron. <!-- 2574bbedb -->
- Companion: Companion keeps the last Alibaba reading when an update fails and separates quota updates by session. <!-- fa68bc2d8 -->
- Companion: On phones, use the history arrows to revisit sessions and the panel icon to open the list without swiping. <!-- 8957c8fdc -->
- Companion: Companion keeps usage visible when the gateway omits the provider list. <!-- c676ad15b -->
- Companion: Council replies show the linked session title in italics without an arrow. <!-- 53401203f -->
- Companion: The keep-awake menu now matches the look of the resources panel. <!-- b67045ef8 -->
- Companion: The keep-awake menu no longer shows empty bands around its options. <!-- 32ff6826f -->
- Companion: The keep-awake menu highlights the chosen mode in yellow. <!-- 6b432fae1 -->
- Companion: A paste opened from the queue now spans the queue, not a narrow strip. <!-- b55a2f178 -->
- Companion: The coffee icon in the footer now matches the other icons. <!-- 683fb9459 -->
- Companion: The resources panel shows readable program names and session titles. <!-- 1f1abfa7b -->
- Companion: The keep-awake help text is justified and its ? button is plain. <!-- d4f59644b -->
- Companion: The resources panel has one view and no longer shows NaN MB. <!-- 627c50c3e -->
- Companion: The resource panel is now titled Memory and CPU utilization. <!-- 73f703883 -->
- Companion: The resource panel groups all sessions under the gateway and shows totals at the bottom. <!-- 53c7f2ae8 -->
- Companion: The resource panel lists Gateway and Sessions under Vis; Sessions totals all session work. <!-- cace0e3a8 -->
- Companion: The resources panel separates memory, CPU and swap and aligns their labels. <!-- 0d9369ecd -->
- Companion: The keep-awake menu no longer flickers when it opens. <!-- e7136e29b -->
- Companion: Keep awake and memory popovers no longer select text on drag. <!-- 78a7d545d -->
- Companion: The side panel no longer squeezes the chat in a narrow window; it opens over it. <!-- b634ea00b -->
- Companion: Opening the side panel no longer squeezes the chat; the panel opens over it. <!-- 891248a53 -->
- Companion: Memory and CPU panel shows CPU in one unit: share of all cores. <!-- de83f2f47 -->
- Companion: Memory and CPU panel has bold column headers and no repeated footer. <!-- 14547ddb8 -->
- Companion: The Vis logo on a new session follows the app theme, and the Council tag in the turn list is smaller. <!-- ca3dfa4a0 -->
- Companion: A new session names its project at once, marked in yellow. <!-- 68f6c7c1a -->
- Companion: Returning to a session shows the newest turn whole instead of filling it in while you scroll. <!-- 156193864 -->
- Companion: The message outline list no longer shows empty strips above and below its rows. <!-- 2c1b88aec -->
- Companion: The model picker shows speed, verbosity and thinking summary as buttons for each value. <!-- d67a1239f -->
- Companion: Up arrow in the composer brings back the images of an earlier message, not only its text. <!-- 9d1dba77f -->
- Companion: Selecting text with chips in the message box now looks like one even selection. <!-- 8422098bb -->
- Companion: The model picker shows reasoning effort in its bottom bar, next to thinking summary. <!-- 1bd4240e4 -->
- Companion: Selected chips in the message box are as tall as the selected text around them. <!-- 8da316e46 -->
- Companion: Chips in the message box line up with the selected text around them. <!-- 8e0f18560 -->
- Companion: Selecting chips in the message box gives one even band, and links no longer have an underline. <!-- 4bd124af4 -->
- Companion: On iPhone, selecting text with chips shows one even band. <!-- 631a8ccff -->
- Companion: On iPhone, a selected chip at the start of a line is highlighted. <!-- 108e5f156 -->
- Companion: On iPhone, selected text and chips share one even amber band. <!-- a3b600313 -->
- Companion: Companion web logs no longer rewrite earlier records on each write. <!-- 8b5015361 -->
- Companion: A test run with failures now shows as failed in the closed steps and Activity header. <!-- 2355d8d5f -->
- Companion: The composer's text, + button, model name and send button now line up on both edges. <!-- b70287250 -->
- Companion: The message box has even spacing on all four sides. <!-- 584fd31b8 -->
- Companion: Test runs in Activity show as one Tests (JS, RUST) group of plain rows instead of a large card. <!-- 2a12724d3 -->
- Companion: The message box puts the model, microphone and a round send button in one row under the text. <!-- a3bae06f2 -->
- Companion: Activity groups language checks, formats and REPL runs by language, like tests. <!-- 7beed3d0b -->
- Companion: The stop button no longer flickers when the pointer moves over the message box buttons. <!-- 5a6f2e6e6 -->
- Companion: The keep-awake cup stays put when you switch sessions, and the composer buttons no longer flicker on hover. <!-- 4ca0173e5 -->
- Companion: The message box is shorter, the send button is square, and a grey stop mark fills its place while nothing runs. <!-- 4fa640d05 -->
- Companion: The message box shows the model as a readable name, such as Claude Opus 5.5, with the reasoning level beside it in lighter text. <!-- 48d8a821f -->
- Companion: The microphone button sits on the left of the message box, beside the attach button. <!-- 5bd42c662 -->
- Companion: The model in the message box sits in a bordered pill, with a thin line between the model and the reasoning level. <!-- 8c2f6f44d -->
- Companion: Tab no longer outlines a whole turn in the transcript. <!-- 1fa050a5c -->
- Companion: The buttons in the message box sit in framed boxes that match the model pill. <!-- 9baaddd14 -->
- Companion: Tab no longer outlines a running turn in the transcript. <!-- 3e0392abf -->
- Companion: The message box buttons have lighter frames, and a thin line separates the text from the buttons. <!-- 55c6432ad -->
- Companion: Hands-free voice has its own button next to the microphone, and the stop button is dimmer while nothing runs. <!-- f1fe99ee1 -->
- Companion: On a phone the message box uses the full width and the model button shows only its logo. <!-- 2c773f335 -->
- Companion: The message box spans the full width of the session on desktop too. <!-- 28f83f668 -->
- Companion: The message box fills the bottom of the session with a single top border. <!-- ef879cb07 -->
- Companion: The message box shares the colour of the area around it. <!-- 66a66801e -->
- Companion: On a phone, choosing a model no longer opens the keyboard, and the reasoning row fits the screen. <!-- bb54a4aca -->
- Companion: Reply stats on phones stay on one line and end with an ellipsis instead of wrapping. <!-- 9931ca183 -->
- Companion: The queue no longer shows double borders or a gap, and the newest line stays visible when the queue or draft grows. <!-- 704e8e255 -->
- Companion: While the microphone starts, the message box says so and the microphone turns yellow. <!-- d8e88e9d1 -->
- Companion: The queue and the message box now read as one panel, without a dark band or a yellow focus line. <!-- 2fd6f33c6 -->
- Companion: The message box is a framed card that stands out from the conversation, with the queue inside it. <!-- 7d541946d -->
- Companion: The message box buttons sit flat inside its frame. <!-- 452c731ea -->
- Companion: Thinking in replies is easier to read: upright text, normal ink, tighter spacing. <!-- 5e822a5ea -->
- Companion: Dictation text stops jumping while you speak, with fewer requests. <!-- c36a600c3 -->
- Companion: The queue now has the same background and edges as the message box under it. <!-- d04aca2dc -->
- Companion: Steps in replies look lighter: one soft background, quiet labels and plainer shell output. <!-- b7e692c67 -->
- Companion: Dictation no longer loses words when you switch sessions mid-sentence. <!-- ce3d00eeb -->
- Companion: The subagent path in the session header is no longer a link; use ← to open the leader. <!-- ed7e429c8 -->
- Companion: Thinking text in replies is dimmer, so the answer stands out. <!-- 56e5e6c76 -->
- Companion: On a phone the message box has larger text, lines up with the conversation and sits closer to it. <!-- 296cbb1ef -->
- Companion: The message box is one calm card; the stop button shows only while Vis works. <!-- dbd3f8adc -->
- Companion: The microphone always dictates; record audio for a model from the + menu. <!-- 70056fd36 -->
- Companion: The + menu above the message box shows all its entries again. <!-- d5cef7e98 -->
- Companion: Menus and dialogs no longer have the yellow offset shadow. <!-- 275498f17 -->
- Companion: Menus and dialogs have light frames, and the + menu says Choose file. <!-- cbac0dc5e -->
- Companion: Thinking is italic again, and results inside a step no longer sit on a darker box. <!-- 4838ac02e -->
- Companion: The + menu matches the message box, and the line under the session header is lighter. <!-- 8c9f34fb3 -->
- Companion: Steps in the chat no longer sit on a grey box; a thin line on the left groups them. <!-- 4da4be5d3 -->
- Companion: The "messages" jump button above the message box is light, like the box. <!-- ed08d92ad -->
- Companion: Pasting a picture or a long text over selected chips now replaces them. <!-- 52aa84b54 -->
- Companion: Copy and fork icons now sit above a reply's usage line. <!-- fa66d0f13 -->
- Companion: The model picker, settings and dropdowns now have rounded corners and a clearer dropdown arrow. <!-- f7cb49c49 -->
- Companion: Copy and fork under an answer show once, as small icons by the stats. <!-- f123a71b6 -->
- Companion: Copy and fork under an answer sit on the left above the usage line, so it no longer gets cut. <!-- 3854c6e6d -->
- Companion: Copy and fork sit on the usage line under an answer, so the footer stays one line. <!-- c7aecd864 -->
- Companion: The usage line under an answer sits a little further from the text. <!-- 4f0274705 -->
- Companion: The message box has softer rounded corners and round buttons. <!-- 5d37b1164 -->
- Companion: A step's note no longer jumps from under its RAW EXECUTION row to above it. <!-- 1d3abb21f -->
- Companion: On phones the message box is tighter and its text and the session title are smaller; notices have rounded corners. <!-- e61d70179 -->
- Companion: Message footers line up, and on a phone the answer footer shows model, cost and time. <!-- 0e5cd85ff -->
- Companion: On a phone the answer footer shows cost and time again, and inline chips have rounded corners. <!-- b6bcb3cbc -->
- Companion: The usage details on a phone open as a small panel at footer text size. <!-- 59e2b2ca9 -->
- Companion: Queued messages now show in their own rounded card above the message box. <!-- d4ab377bd -->
- Companion: On a phone, usage details show only the stats the footer line leaves out. <!-- 5ffd82521 -->
- Companion: Copy and fork under an answer are larger, easier to hit and show a hover fill; the footer text is larger and usage details open by their icon. <!-- 84794416c -->
- Companion: The queue and the file list now attach to the top of the message box. <!-- 00ddd5862 -->
- Companion: The reply suggestion above the message box is smaller and has no yellow bar. <!-- 67e51e59a -->
- Companion: The app now uses square corners everywhere. <!-- 16bbfc047 -->
- Companion: A blocked microphone now says when the system, not the site, blocks the browser. <!-- 85a37fd57 -->
- Companion: The +, microphone and live voice icons in the message box sit closer, spaced evenly. <!-- ef7431b74 -->
- Companion: A drag that starts on a chip in a message now selects the text. <!-- e839875e3 -->
- Companion: Dictation in Safari with AirPods no longer fails with "Microphone permission denied". <!-- a523a49d5 -->
- Companion: In the message box, a drag that starts on a chip now selects the text. <!-- 1edb33895 -->
- Companion: An opened test run shows its counts once, in the head line. <!-- fad9b0987 -->
- Companion: On phones the message box has a top line and shows the model name next to its logo. <!-- bd363c682 -->
- Companion: Selecting a message with a chip now paints one even band across the chip. <!-- 0f1a33f72 -->
- Companion: A thin line now separates the conversation from the message box on every screen. <!-- bdebaf479 -->
- Companion: The copy button of your message sits in its header row, not in a row of its own. <!-- 12a043029 -->
- Companion: The copy and fork icons under a message sit evenly spaced without boxes. <!-- a4803b529 -->
- Companion: The copy button of your message stands right after `You`. <!-- b0307218e -->
- Companion: Queued message icons sit evenly spaced without boxes, and the queue header no longer shows a count. <!-- c61e0c5b4 -->
- Companion: Message headers and icons match the size of the footer under an answer. <!-- cdf521540 -->
- Companion: The usage details on a phone open as a roomier panel. <!-- 00dbba4cc -->
- Companion: On a phone the usage details open as wide as the footer line. <!-- 959676d89 -->
- Companion: On a phone, messages now use the same text size as the title and composer, and lists line up with the text. <!-- 9d8517f7c -->
- Companion: On a phone the usage details open across the whole message width. <!-- bb9479c84 -->
- Companion: On a phone the usage details show as one line. <!-- 1ffdc70f0 -->
- Companion: On a phone the usage details open as a short one-line panel by their icon. <!-- cddd90ec3 -->
- Companion: Each turn stands apart: the answer footer sits closer to its answer, with more room above your next message. <!-- 1ee6155d1 -->
- Companion: The search opens from the top of the session list, and its dialog starts with the field. <!-- a0b504c5d -->
- Companion: Icon buttons no longer have boxes or hover fills, the message box has no yellow focus frame, and queued messages look like the file list. <!-- cd12affbf -->
- Companion: The search opens inside the session sidebar instead of a popup. <!-- 1277fa5ce -->
- Companion: The help button in the keep-awake menu is now an outlined icon. <!-- 9e79832e4 -->
- Companion: Step digests in the transcript sit as close to the text on a phone as on a desktop. <!-- 289fa673a -->
- Companion: The queued messages and file list titles drop their dark band. <!-- 2974aa7a4 -->
- Companion: Icons in the session header and the bottom bar change colour on hover instead of showing a box, and sit evenly spaced. <!-- 31f450595 -->
- Companion: Team cards in the transcript show each agent's title first, and sit evenly between the steps and the answer. <!-- bd1bc3179 -->
- Companion: The session header buttons sit closer together, and on phones the title no longer touches the arrows. <!-- c37f6b38b -->
- Companion: Session search shows a simple list: title, project and the matching line. <!-- 9065608dd -->
- Companion: The search close button no longer touches the search field. <!-- f5dd7f059 -->
- Companion: The model name, stop and send buttons in the composer no longer sit cramped together. <!-- b3ab8ca50 -->
- Companion: The model search sits above the providers; list titles are lighter. <!-- 177b3f0c3 -->
- Companion: The team block in the transcript has no frame, and its status dots line up with the text. <!-- f85d5594e -->
- Companion: The search field no longer glows yellow, and its close button keeps a margin. <!-- 1257cafe1 -->
- Companion: The queue, file and command lists use one smaller font size. <!-- 3f22f4fc8 -->
- Companion: The time of a team stands at the right of its line, like the time of a step row. <!-- 5cac3bd05 -->
- Companion: Copy and fork icons under messages are slightly smaller. <!-- abe8ef141 -->
- Companion: On desktop the search has no close button; Escape closes it. <!-- 7a470baef -->
- Companion: The file and command lists show denser rows with a mouse. <!-- 95235ef31 -->
- Companion: An ended team shows no status dots, and Timeline shows once the team is open. <!-- 1d575a9d6 -->
- Companion: The @ file list no longer shows an Attach a file title. <!-- d904d8f92 -->
- Companion: The @ file and / command lists look calmer, with rounded rows. <!-- 53077a270 -->
- Companion: The queue and the model picker look calmer, without amber fills. <!-- 02b6bf73c -->
- Companion: On a phone, transcript text, headers and step digests are smaller. <!-- 3f92296cb -->
- Companion: Companion opens again and keeps typed text when switching drawing tools. <!-- 10d05a38d -->
- Companion: The pairing screen shows online machines, a way back to sessions and one field for a link or address. <!-- df5a3e83a -->
- Companion: Pairing controls use icons and the address and token fields no longer glow when selected. <!-- c2d26ec49 -->
- Companion: Vis opens sessions for a reachable machine and shows Settings for pairing or recovery. <!-- 0b4e8737a -->
- Companion: The transcript has smaller gaps around headers, notes and steps. <!-- d6228a6f0 -->
- Companion: Step digests separate the clock from activity counts and use short action titles across models. <!-- cfd04a626 -->
- Companion: The "N messages" button on phones is smaller, with smaller text. <!-- 410e7351b -->
- Companion: The prompt suggestion now shows as grey text inside the empty message box; press Tab, or tap the pill on touch, to accept it. <!-- 500dea303 -->
- Companion: Pictures open with the drawing tools already on screen, and the stroke width slider is visible on every theme. <!-- 464af34a0 -->
- Companion: The "N messages" button on desktop is slightly smaller. <!-- da43fb693 -->
- Companion: Step digests count shell commands separately, group repeated reports of one job and name common Git actions. <!-- d82b813bc -->
- Context: Repeating a fold with the same gist leaves the budget and fold count unchanged. <!-- afe951407 -->
- Context: Retry a temporary context cut once and never send a projection that lost a fold race. <!-- 646a8c30f -->
- Context: Keep reusing provider prompt prefixes when the saved folds have not changed. <!-- 6a5e1116b -->
- Context: Child sessions keep relevant parent context without inheriting parent pressure warnings. <!-- 0c11b2619 -->
- Context: Fold reminders now point at old turns, so one fold frees most of the context. <!-- c934e70f9 -->
- Council: Pass child handles from council.run directly to council.publish instead of looking up session IDs. <!-- 4ed839b36 -->
- Council: Send now wakes a leader waiting on Council tasks without stopping the children. <!-- 4ac3ac11f -->
- Council: Council pings no longer get lost when the recipient's turn ends or its queue is paused, and a resumed turn does not show a ping twice. <!-- cee140045 -->
- Council: Council requests no longer end silently: an unanswered request blocks the final answer once, and its author is told when it is interrupted. <!-- 4fc03950f -->
- Council: Council messages hide known secrets, and ping="all" no longer wakes other teams' subagents. <!-- d61fc935c -->
- Engine: Session titles use the reply to clarify vague requests and never fall back to a large model. <!-- 801189a55 -->
- Engine: The shell line in the prompt shows idle time in seconds again. <!-- dee9f873c -->
- Engine: A turn that runs during an update continues after it instead of stopping. <!-- f5e422d03 -->
- Export: ATIF exports use the session snapshot limit, and snapshots keep Council messages as labeled text. <!-- 3b135b8a2 -->
- Extensions: Discovered extensions use declared permissions on reload, and installing an extension no longer asks for confirmation. <!-- 040df104e -->
- Extensions: Browser extensions can keep signed-in profiles and open visible windows in the jail. <!-- 390c3ee0f -->
- Extensions: A native extension whose host program changed now says which program, and `vis-agent extension update` reviews it again. <!-- 72b98f3ed -->
- Extensions: Reloading extensions during a turn no longer breaks their hooks and tools; the turn uses the new ones from its next block. <!-- 02f67a534 -->
- Extensions: A reload lets the running block finish on the old extensions, gives the next block the new ones, and no longer slows other sessions. <!-- c6d241762 -->
- Extensions: An automation in a single extension file now loads without extra Python packages, and a stuck slash command stops after 90 seconds. <!-- 48d802b30 -->
- Extensions: An extension that grants a missing user folder now loads. <!-- d440b524f -->
- Extensions: An extension grant for a folder this host lacks no longer breaks its commands. <!-- d9b0740c1 -->
- Extensions: Native extensions such as vis-lang-python load on Windows again. <!-- 9214601a2 -->
- Extensions: A saved MCP server connects at once and no longer shows as unhealthy. <!-- 23c1c9874 -->
- Fold: Tool results no longer outlive their discarded calls in provider requests. <!-- 4527dfe2d -->
- Fold: Context warnings use fresh readings and suggest ranges that keep saved gists and fold receipts. <!-- 92562ff7f -->
- Gateway: The gateway rejects conflicting or repeated credentials and keeps ticket requests from refreshing client leases. <!-- 7eef50097 -->
- Gateway: Opening a session no longer waits for file watchers to start. <!-- f7725d6f7 -->
- Gateway: Resetting an extension stops stale session reads and preserves unsent notifications. <!-- c66446a24 -->
- Gateway: The gateway discards stale native callback results and prevents revoked calls from changing views. <!-- d2b9f12aa -->
- Gateway: Vis now tells you when to free disk space before retrying a failed operation. <!-- 867bd61c6 -->
- Gateway: Extension results such as test runs stay in Activity after the block finishes. <!-- a4b5567eb -->
- Gateway: Client headers can no longer change who is credited for a prompt audit decision. <!-- 886e83ae8 -->
- Gateway: Vis stops orphaned test gateways, releases idle extensions sooner and recovers stopped workers on the next call. <!-- f8a09a110 -->
- Gateway: Extension hooks keep working in turns that resume after a gateway restart. <!-- ce270e46f -->
- Gateway: A session keeps its fallback account after a gateway restart in the middle of a turn. <!-- d1c6981d7 -->
- Gateway: A running turn now shows its tokens and cost so far, not zeros. <!-- 9560f4b0d -->
- Gateway: Copying a session id gives vis_session_id#<uuid> again; a bare UUID still works as input. <!-- ccb4d895a -->
- Gateway: Sessions can write scratch files to /tmp, and read_session shortens large pages instead of failing. <!-- 042e58f8b -->
- Gateway: Fold diagnostics stay available after the next model request. <!-- db62b1662 -->
- Gateway: A reply stays visible as progress when Vis must wait for a subagent or a Council response. <!-- fe8a01a43 -->
- Gateway: A very large screenshot no longer fails the turn; the model gets a smaller copy. <!-- 2c6f839ad -->
- Guest: Restarting extensions no longer keeps old host services alive or slows down reply routing. <!-- 0f7d0a453 -->
- History: read_session pages long results; nothing is cut off. <!-- 7454a5612 -->
- Install: vis-agent update dev now builds the web app from the new commit instead of keeping the old one. <!-- f0efcff55 -->
- Jail: Programs in the jail can write to ~/.cache even when XDG_CACHE_HOME points elsewhere. <!-- 9a6e15b65 -->
- Jail: Extension tools run in the jail on Ubuntu 24.04 and other hosts without user namespaces. <!-- 64cd954d7 -->
- Llm: Provider sign-ins are kept when an older Vis refreshed them, and stay hidden from sandboxed tools. <!-- da572f16e -->
- Llm: Alibaba console sign-ins move to the per-account auth folder; each plan signs in to the console on its own. <!-- 7c51cbf51 -->
- Llm: Reading the quota of one Alibaba plan no longer signs the other plan out of Alibaba Cloud. <!-- fd33308b8 -->
- Llm: A model switch away from an unavailable provider now shows its reason in the routing trace. <!-- 673ba5ebc -->
- Manual: The manual and Extension Center now request the CUT icon instead of reusing a cached older favicon. <!-- 363854a09 -->
- Models: Sessions and subagents skip providers that are out of quota and return to them after reset. <!-- f80ffbfcc -->
- Models: A session that fell back to another model stays on it while it works, until you pick a model. <!-- d8105153a -->
- Models: A subagent that fell back to another model stays on it for follow-up turns. <!-- 48366cc89 -->
- Models: Switching a session back to Auto starts its next turn at the top of your model order. <!-- 05ede3db9 -->
- Models: A subagent you pin to a model now runs on that model, and a new subagent shows the model it really starts on. <!-- 5ff474090 -->
- Models: A session that moved to a second provider account stays there after the first account's quota resets. <!-- 6c67e7467 -->
- Models: Signing in to a second account in a shared Codex or Anthropic workspace asks again whether it is the same account. <!-- 03aa4d74b -->
- Models: The model picker lists Codex and Claude subscription models newest and strongest first. <!-- eb5b6b067 -->
- Oauth: The sign-in page follows the system appearance with Vis colors and buttons. <!-- 01fc06c89 -->
- Oauth: The sign-in page shows the new Vis logo and a plain Return to Vis button. <!-- 65fc2acdb -->
- Oauth: The close icon no longer spins when you hover over Close tab. <!-- 5aae6795a -->
- Processes: Processes names background REPLs and explains where their results appear. <!-- 1691846fc -->
- Python: Idle Python sessions release consumed messages and restore buffers sooner. <!-- 277899eec -->
- Python: Python sessions start again after updating a gateway that had already reviewed the previous Python package. <!-- 2590c4ee4 -->
- Python: Python workers start after a gateway update changes the bundled SDK. <!-- 5752807a9 -->
- Python runtime: Agents prefer show, grep, edit and Python over shell pipes for file work. <!-- 5ef181135 -->
- Python runtime: gather() over many tool calls no longer fails after 16 calls. <!-- 7dbd380c5 -->
- Python runtime: Models read and edit files with show and edit, and use Path.read_text or write_text only for new files, whole-file data or generated changes. <!-- 4361069e2 -->
- Resources: The Memory and CPU panel lists runtimes and extensions under their session. <!-- b157b7236 -->
- Review: Review opens session changes again and no longer shows an empty diff when loading fails. <!-- b00cd60ea -->
- Review: Review skips volatile workspace files and reclaims unused snapshots without deleting saved history. <!-- 0d6dcf516 -->
- Review: Review cleanup no longer skips idle stores because a child inherited an open descriptor. <!-- 356e1ca88 -->
- Review: Review cleanup can run again after a damaged journal is removed, even if a child inherited the lock. <!-- 1915a8e38 -->
- Runtime: Python blocks that finish work with asyncio.to_thread no longer end the turn with a worker error. <!-- 3bd6a3e37 -->
- Runtime: Vis upgrades the bundled Python runtime, detects newly installed CPython without restarting and refreshes cached packages when bytecode inputs change. <!-- d92087a65 -->
- Runtime: Portable sessions preserve dictionary order, reject malformed JSON, and restore more saved values. Explicit runtime settings prevent automatic fallback. <!-- 48cda2d09 -->
- Runtime: Portable extensions now return named SDK records with the same type and attributes as system Python. <!-- c6e4b1ad5 -->
- Runtime: Send now wakes shell and app waits without stopping running commands or closing the app. <!-- 34de3a760 -->
- Runtime: The SDK checks runtime availability on the gateway, reuses the result for up to one second and reads current session snapshots. <!-- 5e18bc6c5 -->
- Runtime: Portable Python sessions handle more patterns, unpacking, JSON and saved state like CPython, including cached properties on frozen records. <!-- 467439699 -->
- Runtime: Portable Python respects masked record displays, preserves record data in JSON and captures direct session output. <!-- c885b927a -->
- Runtime: Portable Python handles more async blocks and metadata, and session checkpoints flag unsupported shared state. <!-- 3969469db -->
- Runtime: Portable Python follows Python 3.12 for empty deletion targets and exception formatting. <!-- 16fd938e5 -->
- Runtime: Portable Python normalizes Unicode names and reads source with a UTF-8 BOM or a Latin-1 encoding declaration. <!-- 143591cf1 -->
- Runtime: Windows Arm builds of the bundled MicroPython package no longer fail with an invalid handle. <!-- 72d660182 -->
- Runtime: After an update, sessions and extensions use the runtime packages of that update, even when their version number did not change. <!-- 6a8809aa3 -->
- Runtime: The file panel opens files under /tmp on macOS again. <!-- 9af1e915e -->
- Runtime: With more than 16 running shells, the model sees the newest 16 again. <!-- a02b90e93 -->
- Runtime: Extension commands that fail to start now say why. <!-- 992f5ed62 -->
- Runtime: A standalone gateway now starts Python sessions with its matching runtime even when an older copy is installed. <!-- bd2dbd0cb -->
- Runtime: A test run that fails to start shows its runner in the head line, not as a failed test. <!-- b80c19304 -->
- Runtime: Language tools run in parallel in one block no longer lose each other's results. <!-- a08a5bce4 -->
- Runtime: Companion shows the PY label for checks tagged py. <!-- f8e495caf -->
- SDK: SDK notices, views and apps take their durations in seconds. <!-- 2daab53d5 -->
- SDK: The Python SDK types now include voice providers and preserve numeric history search counts. <!-- 0cabdd585 -->
- Speech: Supertonic text previews and preset voice samples now play on the gateway. <!-- 005c80686 -->
- Tasks: Background tasks show the tool name and live Bash output, and retry stalled log reads. <!-- 5281097e6 -->
- Tasks: Background tasks hide extension processes unless you press Ctrl+X B I. <!-- 4a28397dc -->
- Terminal: In the terminal, Ctrl+A then Backspace clears the message, pastes and attachments. <!-- 3d741d120 -->
- Terminal: Reply footers now show just the model name before usage stats. <!-- c1f734b55 -->
- Terminal: The header and session lists now hide image and paste markers and leading slash commands. <!-- b9321fe98 -->
- Transcript: Reasoning now always sits in the folded step summary, which reads "reasoning", instead of showing loose first. <!-- 3a493f084 -->
- Transcript: Step rows no longer say "reasoning"; they show only what the steps did. <!-- 62935ef43 -->
- Usage: Vis retries incomplete Alibaba quota reads and shows the age of the last good reading. <!-- f973e5943 -->
- Vis lang: Jailed language tools on Windows no longer fail with "Access is denied". <!-- cad7eaecc -->
- Voice: Livevoice shows the finished reply without flashing raw JSON. <!-- 82e2f2a08 -->
- Voice: Livevoice keeps spoken replies short and asks before acting on a heard decision. <!-- d988d56d9 -->
- Voice: Live Voice now sends follow-ups to the next iteration even during text turns and no longer asks you to repeat clear decisions. <!-- 3cfd1e5cb -->
- Voice: Voice follows the running task, preserves speech across mute, and keeps recordings and transcripts through drafts, uploads and queue edits. <!-- 6702b260a -->
- Voice: Long local transcripts keep more speech across pauses without changing segment timestamps on retry. <!-- f56fb9c68 -->
- Voice: Local transcription recovers speech skipped after speaker changes in long recordings. <!-- 4ec5b1a2a -->
- Voice: Local transcripts keep repeated words and can recover words cut between speech segments. <!-- f578be252 -->
- Voice: Speech falls back to the local engine when a provider fails, for example on an exhausted quota. <!-- 3ec5f6a7c -->
- Voice: Dictation keeps the words you say just before you stop it. <!-- ede0ea9bd -->

### Performance

- Build: The dev track builds the gateway faster. <!-- 5ac95559a -->
- Companion: Sessions leave the list immediately when archived and return if the request fails. <!-- 21f60f36f -->
- Companion: Session moves, renames and confirmed bulk archives appear immediately and roll back on failure. <!-- e588e321d -->
- Companion: Sessions open with the two newest turns and load older turns as you scroll. <!-- 689d3fa10 -->
- Companion: The session sidebar loads files in the background and reuses recent folder listings without keeping whole trees in memory. <!-- df27fe49c -->
- Extensions: New sessions no longer start an idle process for each extension. <!-- cba3b6a77 -->
- Gateway: Tool calls copy less data when passing arguments and returning results. <!-- 438cd375a -->
- Gateway: Media previews avoid encoding the same file twice. <!-- 5060b5e83 -->
- Guest: The gateway keeps fewer threads open for idle extensions and sessions. <!-- 45a78d8ec -->
- Guest: Extension workers use less host memory after large replies. <!-- d70dc7e31 -->
- Guest: Large code blocks reach the runtime without an extra thread or a second hash pass. <!-- 47b6abbb0 -->
- History: read_session lists turns fast; pass turn=N to see blocks. <!-- af633ccb1 -->
- Install: Staging and release builds reuse unchanged runtime packages instead of fetching and building them again. <!-- a48404b22 -->
- Python: Python tools send arguments without encoding them twice and free idle write buffers. <!-- 5e913899f -->
- Resources: The Resources panel shows memory by group and stays responsive when many shells run at once. <!-- 250193b88 -->
- Review: Vis uses less CPU when it records Review checkpoints. <!-- 0322f7927 -->
- Review: The gateway uses less CPU while agents run blocks. <!-- a81030614 -->
- Runtime: Portable Python sessions use less memory for small dictionaries and release completed task contexts. Bundles include third-party notices. <!-- c74f91f37 -->
- Runtime: Session tools use less memory for large arguments, source code and displayed results. <!-- 9ceffe601 -->
- Runtime: Portable Python sessions start faster, collect temporary data earlier and support native threads on Windows. <!-- b060a3c8d -->
- Runtime: Vis uses less CPU while a session waits on a shell command. <!-- f1452e178 -->
- Runtime: The gateway uses less CPU while shell tasks run. <!-- 42e4831f3 -->
- Runtime: Portable Python parses source 2 to 3 times faster in ast.parse. <!-- f32708a80 -->
- Runtime: Portable Python parses source up to 1.4 times faster. <!-- 83f812187 -->
- Runtime: The bundled interpreter parses Python source about 1.2 times faster. <!-- 47be93355 -->
- Runtime: The portable Python engine parses source about twice as fast. <!-- 48533bef6 -->
- Runtime: Portable Python parses source into an AST several times faster. <!-- 57c359b0e -->
- SDK: Both Python engines include computed fields and custom text in extension records, and repeated records encode faster. <!-- 35548ed45 -->

### Runtimes

- micropython: [4345150d1](https://github.com/Blockether/micropython/commit/4345150d162d19462d46f1bb0e3c2dee6e088040) (new)
- vis-runtime-babashka: [45fe9dc10 -> 1ce0f1094](https://github.com/Blockether/vis-runtime-babashka/compare/45fe9dc1013a344a3e406e806aff71fc37e79733...1ce0f1094ec5f1009ab7796b8ac7046c4da1ebe1)

## [v1.9.0] - 2026-12-16

### Highlights

- Language tools can see changed files across sessions without sharing REPL bindings. Rust builds queue when sessions share a checkout and access rights.
- Browse project folders in Companion and manage background tasks in the Processes tab.
- Review the license before loading a local Liquid D1 model.

### Breaking changes

- Settings: Saved Council and Subagents switches no longer disable these features. Remove the obsolete toggles from your configuration. <!-- 473bd6b70 -->
- Speech: Install the llama.cpp 1.1.1 shared libraries, download d1-omni-600M or d1-3B and replace old model names and training calls. <!-- aded77d34 -->
- Speech: Download d3-edge, send text or JSON in state without images or files, and use VIS_D3_LIB_DIR for a custom libllama directory. <!-- 24ff7d30e -->

### Added

- Audit: The prompt audit is in the session menu of every session on a developer build, and gone from release builds and the slash commands. <!-- 959bb8a62 -->
- Companion: Companion no longer shows Agent name in settings. <!-- b96c1991a -->
- Companion: Open Processes in the right sidebar to view logs and stop background tasks. <!-- f9fa2f178 -->
- Companion: Switch between Markdown source and preview in Files. Line numbers align with wrapped text. <!-- 52738e94c -->
- Companion: Group skills by installation and show MCP servers and extensions separately. <!-- 3515521e2 -->
- Companion: Browse folders, refresh the file list and search by path in the Files sidebar. <!-- 2609799e7 -->
- Engines: Download and test D3 Edge in Companion, set idle timeouts for each model and find sounds under Notifications. <!-- 024ab1561 -->
- Gateway: Language tools can read changed paths and queue builds across sessions with matching access. <!-- 38d9fb647 -->
- Models: Provider settings show one line per connected account and call the ChatGPT plan OpenAI (Subscription). <!-- f79585f7f -->
- Review: Switch between Files, Review and Live in the right sidebar, or use Ctrl+D or ⌘D to review session changes. <!-- 86c7a3748 -->
- Settings: Council and subagents are always available, Subagent models is under Providers, and Agent name no longer appears in settings. <!-- 473bd6b70 -->
- Speech: Ask local Liquid D1 models to classify text and images, or send a WAV recording to Omni. <!-- aded77d34 -->
- Speech: Local decisions use Apache-2.0 D3 Edge without a media projector. <!-- 24ff7d30e -->
- Speech: Choose Liquid D1 alongside D3 Edge and review the licence before downloading each model. <!-- c3c41ce57 -->

### Fixed

- Companion: Prompt audit scrolls to show the start of a section when you expand it. <!-- 4f4a76fee -->
- Companion: Review restores the compact toolbar, split diffs and inline comments. <!-- 1a5a18fc8 -->
- Companion: Dictation starts on press, updates more often and keeps visible words while finishing without a progress banner. <!-- e10d2991c -->
- Companion: The active sidebar tab is filled and Review actions sit beside the tabs. <!-- edd2d799e -->
- Companion: Dictation keeps recording past 15 minutes while transcription keeps up and waits for the last words on stop. <!-- 0bcb01892 -->
- Companion: Companion retries interrupted transcription without waiting for the app to reopen and protects pending audio from replacement. <!-- 3225d69f3 -->
- Companion: Companion aligns the fork icon on phones and shows generation speed in tokens per second. <!-- 965485a32 -->
- Companion: Companion uses ↺ for cached tokens in saved replies too. <!-- 247bf4346 -->
- Companion: Companion shows the final cost as soon as a reply finishes, without waiting for another turn. <!-- 7f38bb7a0 -->
- Companion: Use Copy message beside You to copy the text of all collapsed pastes in place. <!-- 201b0901a -->
- Companion: Decision models expand like speech models, with clearer dividers and clickable licence names. <!-- 21a12f3b6 -->
- Companion: Copy your message or the Vis reply from the right end of its header. <!-- 066995ec5 -->
- Companion: Wide message headers now show Copy message next to the copy icon. <!-- c5bbaf025 -->
- Companion: Paste previews no longer show an extra blank row for a final newline. <!-- 05b9a9d1c -->
- Companion: New sessions no longer briefly show the wrong provider before their model loads. <!-- effa4ef2b -->
- Companion: Provider rows now match the height of decision models in Engines. <!-- 06b7ca88d -->
- Companion: Refreshing Files no longer replaces the tree with a loading message. <!-- 77df2f097 -->
- Companion: Files highlights active controls, separates the preview without repeating its name, and colors Cargo.lock as TOML. <!-- fdda5aee9 -->
- Companion: The cursor stays one space past a pasted image in the message box. <!-- 90f4dfce2 -->
- Gateway: Python sessions resume when a new tool takes the name of a saved helper or variable. <!-- f0c4a51b7 -->
- Gateway: Installed extensions can run slash commands and open views without calling a model. <!-- 331596ab5 -->
- Install: Product releases now send Companion to TestFlight and Google Play testers. <!-- 26f221690 -->
- Models: The Alibaba API key sign-in no longer asks for an AccessKey pair; use Connect cloud to see the plan quota. <!-- 71b5dd830 -->
- Queue: Send now passes images to the model and keeps queued messages in the transcript. <!-- 66a7cb397 -->
- Terminal: Clicking the live progress row no longer selects or copies the trace, and search skips the animated status. <!-- 4e4c97d1b -->
- Voice: Companion and the terminal show the full draft and correct recent words as you dictate. <!-- 46f741819 -->
- Voice: Dictation skips stale updates and avoids repeating words when a recording is split at a pause. <!-- 1e8de36df -->

### Performance

- Check: Local bin/check skips Rust builds unless you request workspace or full checks. <!-- f05403151 -->
- Speech: Asking multiple questions about one text, image or recording is faster, and speech processing copies less audio. <!-- a7bf3b9cd -->

### Runtimes

- vis-python-runtime: [990084239 -> 53cbea8df](https://github.com/Blockether/vis-python-runtime/compare/9900842399f6597008e80811e404845215516613...53cbea8df1820c17cbff99da5f20705ca18870e3)

## [v1.8.0] - 2026-12-16

### Highlights

- Open session apps in Companion before they have a live view.
- Print language tool results as short summaries and still read each field by name.
- Use `format` in the latest Rust, JavaScript, Python and Clojure extensions. It writes named files by default. Pass `dry=True` to preview changes or `source` to format text in memory.
- Dictation remembers technical names and retries short recordings when the first transcript is empty.

### Breaking changes

- Context: Read roots from filesystem.roots, grants from session.access.filesystem and extension session IDs from context.session.id. <!-- d9e230652 -->
- Context: Read filesystem and access by root ID at the top level of ctx. Use shell handles for logs and update both session runtimes together. <!-- 384cf2da3 -->
- Context: Update both runtimes with the gateway. Use configured root IDs, not language aliases, and use system_tmp for the system temporary root. <!-- 728370d95 -->
- Install: Use a Linux distribution with glibc 2.39 or newer, such as Ubuntu 24.04. <!-- 1acd43ca5 -->
- Language: Replace format_code with format and lint_code with check. Use dry=True for a preview instead of is_written=False. <!-- 8b54ae193 -->
- Relay: Relay operators must trigger deployment manually from the Relay workflow on main. <!-- 6ddfb7a84 -->
- Runtime: Replace vis_context with ctx in Python and vis/context with vis/ctx in Babashka. <!-- c801be153 -->

### Added

- Companion: On iOS and Android, swipe left on the session title for older sessions or right for newer ones. <!-- aca80aa6f -->
- Context: Sessions share one context contract and show compact JSON updates in the prompt. <!-- d9e230652 -->
- Context: The model sees short session and shell updates instead of JSON, and running shells are restated when a fold hides an update. <!-- 983721c8f -->
- Context: Context updates restore hidden facts after folds and shell logs are available by task ID without exposing host paths. <!-- 384cf2da3 -->
- Context: Models learn how to fold from the start, and Vis can summarize completed tool work automatically when a request exceeds the context limit. <!-- bb956cc62 -->
- Context: Context metrics now distinguish estimates from measurements after folds, count images and include emergency summary costs in session totals. <!-- f644894f8 -->
- Context: Vis compacts settled tool work before overflow and protects new input and concurrent folds. <!-- 8c931ad6f -->
- Extensions: Extension Center tracks releases of the Rust extension. <!-- 5e78b8876 -->
- Lang: Language results can print as summaries while retaining structured fields. <!-- caeeef361 -->
- Language: Language tools use format to write files and check to report issues. <!-- 8b54ae193 -->
- Live views: Open installed session apps from Companion before they have a live view. <!-- 6049e2065 -->
- Relay: Run the Companion push relay on your own server or on Cloudflare with the same delivery grants. <!-- 6ddfb7a84 -->
- Runtime: Read session context through ctx in Python and vis/ctx in Babashka. <!-- c801be153 -->
- Runtime: Print language results directly and read their fields by name. <!-- 15a0ad3a0 -->
- Voice: Voice remembers technical spellings locally and retries short speech when the first transcript is empty. <!-- 8d4934288 -->
- Voice: Polish dictation can recover short Cyrillic slips and recognize a known Parakeet name in a technical sentence. <!-- c1bab3c1a -->
- Voice: Dictation learns recurring technical names from synthesized speech while the gateway runs. <!-- 6876b63bb -->

### Fixed

- Asr: Live voice in Companion detects speech independently of the device language and keeps words repeated across recording windows. <!-- a4a9740ff -->
- Companion: Companion now shows a player for MP4, M4V and MOV files attached without a specific media type. <!-- df17acf65 -->
- Companion: TestFlight now shows user-facing changes instead of commit titles and version numbers. <!-- 9890d1004 -->
- Companion: Keep spaces typed before a leading paste or image chip on the same line. <!-- eb5ce5327 -->
- Companion: Moving, selecting, pasting and deleting next to chips no longer adds stray line breaks or moves the cursor to the end. <!-- 1d81235ab -->
- Companion: Arrow keys move between rows of chips, and deleting selected images removes them from the outgoing message. <!-- e2d1b62b0 -->
- Companion: Dictation now corrects its live preview using longer stretches of speech before adding words to your draft. <!-- a46c9902a -->
- Companion: Rotating an iPhone no longer leaves the header offscreen and a blank space below the composer. <!-- e17df0784 -->
- Companion: If a queued message cannot open for editing, the reason appears beside it. <!-- e7c1a15fe -->
- Companion: On narrow screens the message rail stays faintly visible and brightens when you scroll or tap it. <!-- 1ad672168 -->
- Companion: Changing a dropdown value no longer shifts the text beside it in Settings. <!-- bb5801012 -->
- Companion: The model chip now shows the model a session without a pinned model really uses, also after a model runs out of quota. <!-- 141bb0224 -->
- Context: Context retries keep your uploads without restoring images from trimmed tool results, and unreadable folds stop the request. <!-- 56f3cf730 -->
- Context: After a fold, session metrics show the provider’s prepared input count or calibrated estimate instead of a separate byte estimate. <!-- 458ac765e -->
- Files: SDK file calls now resolve ~ and ~/ inside the project boundary. <!-- 338e371b4 -->
- Gateway: A subagent stops before calling the model if it cannot read the context inherited from its parent. <!-- a2c7af7f1 -->
- Gateway: Babashka fs/expand-home uses the session HOME instead of the system user directory. <!-- a8f477732 -->
- Gateway: On Windows, expanding ~ in a session now uses the session home instead of the host profile. <!-- 9d571b009 -->
- Guest: Babashka sessions on Windows now find their startup script when the package path has a Windows device prefix. <!-- c3baadbe9 -->
- Guest: Closing a session on macOS no longer reports a permission error when the last process is exiting. <!-- 9b72ae5be -->
- History: Vis keeps your request and saved tool results after a failed turn and stops if it cannot read the conversation. <!-- 250c75c50 -->
- Lang: Language results keep their original keys and add a text summary. <!-- 7fcc630fd -->
- Models: Vis can describe images separately without switching your selected text model. <!-- 9e1b68534 -->
- Relay: Restore push requests to Apple and Firebase on Cloudflare. <!-- 22942c81e -->
- Restart: A damaged checkpoint or saved replay no longer stops the gateway from starting, and no longer leaves its turn running. <!-- e9ef45db8 -->
- Restart: A damaged replay no longer blocks other turns or lets an old gateway discard a checkpoint another gateway took over. <!-- 1259ddab6 -->
- Runtime: Python and Babashka file calls expand a leading ~ without granting access to extra directories. <!-- bb5fd9fb8 -->
- Terminal: TUI dictation keeps every word of a long recording instead of stitching short chunks. <!-- df22127be -->
- Vis tui: Deleting or stepping the cursor across an image or paste marker in the prompt no longer splits it in half. <!-- d19daffce -->
- Vis tui: Select and delete words between chips without losing attachments. Ctrl+Delete removes the next word. <!-- 9b14f4feb -->
- Vis tui: The cursor no longer covers the last character of a chip at the right margin. <!-- bad25b58f -->

### Performance

- Context: The model sees only the shell facts missing after a fold, and failed requests no longer consume completion notices. <!-- fa2eceb66 -->
- Context: Sessions show new shell tasks immediately and avoid rescanning history for text-only requests. <!-- 728370d95 -->
- Context: The gateway rebuilds idle session views from indexed facts instead of saving a full context snapshot to SQLite. <!-- 1237cf6f0 -->
- Context: The gateway can keep up to 1000 recent sessions in each context cache. <!-- 5b607f2fe -->
- Context: The gateway saves fold changes instead of repeated snapshots and reuses the visibility index for unchanged sessions. <!-- 034a8c5ec -->
- Install: Linux releases now build directly on Ubuntu 24.04. <!-- 1acd43ca5 -->
- Relay: The push relay shortens long previews faster without cutting notification data. <!-- c12445056 -->

### Runtimes

- vis-python-runtime: [c88bc7a16 -> 990084239](https://github.com/Blockether/vis-python-runtime/compare/c88bc7a16787229ec27196d09112df969f573262...9900842399f6597008e80811e404845215516613)
- vis-runtime-babashka: [887f59651 -> 45fe9dc10](https://github.com/Blockether/vis-runtime-babashka/compare/887f59651f73ea975d4888b31964658bb4366db7...45fe9dc1013a344a3e406e806aff71fc37e79733)

## [v1.7.1] - 2026-12-14

### Highlights

- Edit a queued message without losing your draft or your place in the queue.
- Pick a model preset or set your own order for sessions and subagents.
- Crop or mark up a picture in the chat and send a copy.

### Breaking changes

- Language: Inspect gather slots for exceptions and read count and also for repeated findings. <!-- d34698a6e -->
- Routing: Replace subagent model arrays and primary or fallback router writes with model priority settings. <!-- d720ad2fc -->
- Runtime: Pass verbose=true for numbered previews. Edits require directory access for atomic replacement. <!-- c1283533a -->

### Added

- Companion: Open or close Review from the session header when it is available. <!-- 083af70ad -->
- Companion: Session search no longer repeats project and group names under each title. <!-- 3a5db4165 -->
- Companion: Draw on or crop a picture from the conversation and attach a copy to your next message. <!-- dd446556b -->
- Companion: Dictated phrases now appear in the draft while the microphone is still on. <!-- 275338641 -->
- Companion: Live Speech plays a soft tone when it accepts your words and another before it speaks. <!-- 6deff70e8 -->
- Companion: Council replies link directly to the sender and show its current session status. <!-- 2d80e6247 -->
- Language: Successful tests omit runner logs, repeated findings list every location, and Python gather keeps successful results when a sibling fails. <!-- d34698a6e -->
- Language: Python and Babashka print short language tool reports without changing the underlying results. Activity shows checks and formatting summaries. <!-- 14ff3f2ac -->
- Prompt: Interactive agents now get guidance on drawing Mermaid diagrams and attaching files, charts and reports. <!-- c7f0dd12e -->
- Routing: Choose a preset or rank models for sessions and subagents in Settings. <!-- d720ad2fc -->
- Runtime: Tool results print short summaries, and edit reports changed lines by default. <!-- c1283533a -->
- Runtime: Edit shows line counts and hunk ranges, with a contextual diff in verbose mode and Activity. <!-- fd377e58f -->
- Terminal: Voice dictation shows the text while you speak instead of after the recording stops. <!-- 2933accc5 -->
- Voice: Supertonic now reads live replies in the detected language of each sentence instead of always using English. <!-- c6ba9e06c -->

### Fixed

- Audit: Only the session that opened a prompt audit suggests the command and shows its decisions. <!-- 5ea982a3a -->
- Companion: Diagrams no longer redraw with every line of a streamed answer. <!-- c8c3aa0e5 -->
- Companion: Council previews show the request even when sender details are missing. <!-- 3fabb856d -->
- Companion: Use the left and right arrows to move past attachments in the message box. <!-- 4e77a73cc -->
- Companion: Dictation keeps the final microphone buffer, transcribes quiet passages and shows recording on the microphone without a second banner. <!-- ee2eb9432 -->
- Companion: Attachment links open the named preview, and a single file tab has one close button. <!-- 85a0d6fb9 -->
- Companion: Two line breaks after an image now insert exactly two lines at the cursor. <!-- 6d3b03848 -->
- Companion: Arrow keys now stop before images and pastes at the start of a new line. <!-- 57b4b78ec -->
- Companion: A period typed after an image or paste appears directly after the chip. <!-- 26eed6ad1 -->
- Companion: After running /prompt-audit, reopen it from that session’s menu. <!-- d4836d893 -->
- Companion: File and review comments now share a bordered panel for writing and reading. <!-- fc8bd3b07 -->
- Companion: Audio attachments show their waveform and duration before playback when available. <!-- 271a0aa12 -->
- Companion: Click a paste in the queue to read it without editing the message. <!-- e142a1d01 -->
- Companion: Queuing a message keeps the same space below the live status when you are near the end of the chat. <!-- 1736f18ad -->
- Companion: Recommended shows only the three presets. <!-- e59e74792 -->
- Companion: Session text no longer rewraps when the second turn starts. <!-- 43bfb07f4 -->
- Context: Vis waits for Codex to confirm context overflow and retries with less tool history when possible. <!-- 4e8ef32a5 -->
- Edit: Edit returns a Git-style summary or a full verbose diff, and Activity groups short previews by file and skips unchanged edits. <!-- a6180d40b -->
- Engine: Vis now retries oversized requests without older tool exchanges while keeping saved history intact. <!-- 046d96c8e -->
- Engine: Session titles now use the earlier draft title when a short follow-up completes after cancellation. <!-- a7636bf98 -->
- Extensions: Run tests and lint together without one call stopping the other. <!-- aed7e6676 -->
- Extensions: MCP sign-in accepts tokens with colons and shows a clear result page with recovery steps. <!-- 1e6be3706 -->
- Gateway: Shell commands now find tools from your Bash or PowerShell profile and use your home folder when HOME is missing. <!-- 1a8ea1bb7 -->
- Gateway: Shell commands and extensions find your tool and configuration folders, and reviewed commands use PowerShell syntax on Windows. <!-- 71dc1491f -->
- Gateway: HTML session export now works with the bundled web app. <!-- 5b7887c5d -->
- Gateway: Python can read large attachments and inspect helper source even after a session restore. <!-- 0bfd8a474 -->
- Gateway: Live Council replies now show the sending session title when available. <!-- 93f68f91e -->
- Gateway: A slow extension load no longer blocks other sessions from loading extensions or providers. <!-- 32e6d4ba8 -->
- Images: Image chips show just their number, open full screen on click in Companion, and take one arrow press to cross in the terminal. <!-- 96e089b7b -->
- Install: Vis releases include the web client served by the local gateway. <!-- e6ca95df6 -->
- Models: Anthropic subscriptions now offer only Opus, Sonnet and Haiku 5.5 and Fable 5.2. <!-- e45f668c6 -->
- Oauth: MCP and provider sign-ins now use the same light and dark result page. <!-- 94c0229aa -->
- Queue: Open pasted images in the Companion queue and start editing queued messages at the end in both clients. <!-- 4807f79bb -->
- Queue: A paused queue takes no space when empty and shows a resume icon in its header otherwise. <!-- f9d4ac9b5 -->
- Team: The team timeline keeps the leader’s latest note visible, including on phones. <!-- 3c3c4acfc -->
- Terminal: Dictation splits at the actual pause and safely keeps manual edits when cancelled. <!-- 7087c9815 -->
- Tokens: Vis no longer counts encrypted reasoning data as prompt text when estimating context usage. <!-- d3b39892b -->
- Tokens: Vis now estimates only new context when continuing a turn with the same history and images. <!-- 423e8fd23 -->
- Voice: Live voice now works with ZONOS3-Mini without a separate Supertonic download. <!-- 9ffffeae1 -->
- Voice: Companion plays WAV recordings in the chat, including earlier files saved as generic downloads. <!-- a3e159c38 -->

### Runtimes

- vis-python-runtime: [a1047bc09 -> c88bc7a16](https://github.com/Blockether/vis-python-runtime/compare/a1047bc094fc52bd8fdddb45198ddf89fb0bbf76...c88bc7a16787229ec27196d09112df969f573262)
- vis-runtime-babashka: [0c18f430a -> 887f59651](https://github.com/Blockether/vis-runtime-babashka/compare/0c18f430a11adc5086faefcaa5372320ff79980e...887f59651f73ea975d4888b31964658bb4366db7)

## [v1.7.0] - 2026-12-14

Not published. Its changes ship in v1.7.1.

## [v1.6.1] - 2026-12-13

### Fixed

- Speech: Restore Windows builds with Supertonic speech. <!-- 477ad9ba6 -->

## [v1.6.0] - 2026-12-13

### Breaking changes

- Runtime: Run standalone scripts with your own interpreter and remove the cli field from runtime descriptors. <!-- 75b91a56d -->
- Speech: Engines piper-local, pocket-tts-local and vibevoice-local are gone; use supertonic-local. Live voice start takes voice_id instead of pocket_voice_id. `vis-agent speech models download` takes --supertonic instead of --piper, --pocket-tts and --vibevoice; `speech say` takes --supertonic. <!-- 2059470ce -->
- Speech: The engine qwen3-tts-local is now zonos3-local; download it with `vis speech models download --zonos` and add cloned voices again. <!-- 967513843 -->
- Speech: Rebuild Rust speech extensions with the updated SDK and gateway for speech intervals. <!-- ab28eec30 -->
- Speech: Download the new packs and accept OpenRAIL-M before installing Supertonic. <!-- e7f96513e -->
- Speech: Remove VIS_ZONOS_DECODER and download ZONOS3 again if you used Q4. <!-- 2f626471a -->
- Voice: Live voice media clients send the microphone without pauses on stream 0 and no longer send utterance.start, utterance.end or the barge_in interrupt; read utterance.started from the gateway. <!-- f05aee77f -->

### Added

- Companion: /prompt-audit opens the prompt audit: parts, tokens, verdicts and a chat with the auditor that sends the changes on. <!-- c7b20fef6 -->
- Find: Transcript find can match case and search with a regular expression. <!-- 7342d3be6 -->
- Gateway: Vis checks tool results for prompt injection and restricts secret access when it cannot trust a result. <!-- 296adbc21 -->
- Gateway: Vis checks replayed tool output, reuses earlier results and can install a verified local injection classifier. <!-- 6003f941e -->
- Models: GPT-6.3 Astra gets a Persistent thinking level that lets it work up to 24 hours on one turn. <!-- 73d9de10e -->
- Runtime: Python and Babashka restore supported imports and helpers after a restart and show working examples of their tools. <!-- 08722d553 -->
- Runtime: Python sessions start with inspect, asyncio, json, os, re, shlex and Path ready to use. <!-- ab6cf4385 -->
- Runtime: The runtime command now only manages packages, and updates no longer prompt for terminal access. <!-- 75b91a56d -->
- SDK: Extensions can speak and transcribe through the host, in the language of the text. <!-- bfa424bdc -->
- Sessions: The prompt audit is a gateway feature: every system prompt part with its owner and tokens, decisions with a baseline, an auditor session to talk to, and a turn that sends the change requests to the agent. <!-- 726078182 -->
- Speech: Live voice understands what you say better, also in Polish and other non-English languages. <!-- 1b5b9b891 -->
- Speech: The inference engine runs a small BERT text classifier, the base for prompt-injection checks. <!-- de6c6a10b -->
- Speech: The inference engine scores text with the multilingual e5 and MiniLM classifiers. <!-- 7ae515227 -->
- Speech: Local speech now uses Supertonic 3, which also speaks Polish and 30 other languages. <!-- 2059470ce -->
- Speech: Spoken replies read numbers and dates in the right language when the request names it. <!-- af5dae5d9 -->
- Speech: Cloned and built-in voices now use ZONOS3-Mini: 43 languages including Polish, faster on a CPU, 1.2 GB instead of 5.4 GB. <!-- 967513843 -->
- Speech: The gateway can use a pinned local ModernBERT injection classifier up to 320 MiB. <!-- 001c78e66 -->
- Speech: A new installer verifies and converts Horizon Small for local prompt injection checks without overwriting an existing model. <!-- eaefef63e -->
- Speech: Transcription skips long pauses and reports where people spoke in the recording. <!-- ab28eec30 -->
- Speech: Supertonic 3 voice models shrink to a third of their size with the same speech. <!-- a09d1b3ca -->
- Speech: Supertonic now takes 137 MB and ZONOS3 offers 27 voices and two decoder sizes. <!-- e7f96513e -->
- Speech: A model under its own terms, such as Supertonic under OpenRAIL-M, now shows those terms and asks before it downloads. <!-- dbe418f85 -->
- Transcript: A Council message now shows as a chip on the reply that names its sender; the chip opens the message and the sender's session. <!-- 0c923dd17 -->
- Transcript: In the terminal, hovering over a chip opens it; the back arrow in the app appears only after opening a session from a Council reply. <!-- 009f8ec7d -->
- Voice: Hands-free voice detects speech with a neural voice detector on the gateway, so noise and echo start fewer false requests. <!-- f05aee77f -->

### Changed

- Models: GPT-6.3 Astra no longer offers the Persistent thinking level. <!-- 7ea0a44eb -->
- Speech: Voice downloads now use only the Q8 packs. <!-- 2f626471a -->

### Fixed

- Chat: Thinking shows on its own until the first code block; then it moves under Raw execution. <!-- c3e1a8c83 -->
- Check: Local logs and build caches no longer trigger a full workspace check. <!-- 57427c8fe -->
- Companion: Pictures and long pastes in the message box are now chips you click to open or edit, with a remove button, instead of a strip above the box. <!-- 289019ce7 -->
- Companion: Messages from other sessions, such as a subagent's task, show their text without a click in the Companion. <!-- fdf56c8df -->
- Companion: Sending a message with a picture no longer makes the conversation jump. <!-- 793ef6acc -->
- Companion: A session row no longer flashes "Untitled session" after you send its first message. <!-- 131ceb2ed -->
- Companion: the prompt audit window stays inside its pane, its actions are reachable above the composer, and the ledger note field is usable. <!-- f40ae2f7c -->
- Companion: Queuing a message with a picture or a paste no longer makes the conversation jump. <!-- ff2d6e07f -->
- Companion: Swipe actions on session rows sit centered on phones. <!-- 07a2da2f0 -->
- Companion: The message box now scrolls to new lines when it holds a picture or paste chip. <!-- 58f6a07b7 -->
- Companion: Session row swipe actions show every label whole on phones. <!-- e28d27359 -->
- Companion: Pictures in sent messages show as chips at once and no longer change width. <!-- 870e66c55 -->
- Companion: Picture and paste chips in the message box sit in the text, without gaps or overlap, on desktop and phone. <!-- 3ed0b7088 -->
- Companion: The picture and paste chips in the message box have an icon and a remove mark of the same size, evenly spaced. <!-- d13863b70 -->
- Companion: New group uses a list icon instead of a folder. <!-- 3188fa79f -->
- Context: Fold prompts wait for new work, clear stale hints and accept whole-turn keys shown in context. <!-- 3740f5466 -->
- Context: Vis warns when context exceeds the budget without asking to fold unavailable work. <!-- 4c60407b8 -->
- Find: Transcript regex find uses VS Code syntax, and an unfinished pattern just shows no matches. <!-- 1e3362b3c -->
- Gateway: task.wait errors now say which argument is wrong and the timeout limit. <!-- d2d1af832 -->
- Gateway: Vis keeps more tool guides readable while restricting secret access on ambiguous results. <!-- 2ecae0f6b -->
- Gateway: Vis blocks fewer configuration examples and detects more attempts to pressure an agent into sharing private data. <!-- 4ff9e2f27 -->
- Gateway: Agents get clearer tool argument errors and Python sessions start with base64 available. <!-- 56d5b1f99 -->
- Gateway: Vis discovers project extensions with Homebrew Python on macOS. <!-- 37519515e -->
- Models: Vis refreshes rejected OAuth tokens once when reading Claude, Codex and Antigravity limits. <!-- ad3530acf -->
- Models: Sessions show the available fallback model while the default provider is on cooldown. <!-- 4cd86b441 -->
- Models: New sessions skip providers with rejected credentials when another provider is available. <!-- dd004391e -->
- Models: Vis shows when a subscription check finds that you need to sign in again. <!-- 4f640e948 -->
- Prompt: The model sees built-in tools such as show and edit before its first call, with guidance to keep their names free. <!-- 8e33a92d8 -->
- Runtime: Read shell logs by byte offset, inspect long turns in pages and read session logs and system temp files where policy allows. <!-- dc57e7f8a -->
- Runtime: Defining a Python helper with the same name as a bound tool no longer resets the session on the next block. <!-- fd6d9fcfc -->
- Runtime: Agents see how to read history, wait for children and recover from a runtime reset. <!-- bad432064 -->
- Secrets: A block that contains a secret marker the session does not know now runs and keeps that text. <!-- c06a85a56 -->
- Sessions: Two sessions in one project each get their own prompt auditor, and no session id is written into the project ledger. <!-- a3215b8e2 -->
- Sessions: Prompt audit decisions show the right date, and the web app no longer logs a failed service worker on every load. <!-- 2ad28d356 -->
- Sessions: Running sessions no longer inflate the NEW count in the session list. <!-- ed10b7328 -->
- Terminal: The image and paste markers in the terminal message box now have the colours they get once sent. <!-- ad7d0c515 -->

### Runtimes

- vis-python-runtime: [e8575c023 -> a1047bc09](https://github.com/Blockether/vis-python-runtime/compare/e8575c023ca88b85a994f257781f9a899732e44e...a1047bc094fc52bd8fdddb45198ddf89fb0bbf76)
- vis-runtime-babashka: [3f81c6d5b -> 0c18f430a](https://github.com/Blockether/vis-runtime-babashka/compare/3f81c6d5b269f554ffec864100acb2be24a4f65c...0c18f430a11adc5086faefcaa5372320ff79980e)

## [v1.5.0] - 2026-12-12

### Highlights

- Reload a chat without interrupting other chats in the same project.
- Press Cmd+F or Ctrl+F to search your messages and replies. Jump straight to a match.
- Long shell commands and Python subprocesses return a live task after ten seconds. You can wait for it or keep working.

If you are upgrading from 1.3, also review the [1.4 changes](https://github.com/Blockether/vis/blob/v1.5.0/CHANGELOG.md#v140---2026-12-11) to extension permissions and Council.

### Breaking changes

- Run `vis-agent speech models download --gigaam` for live voice and recordings. GigaAM replaces the Parakeet and VibeVoice ASR engines and their flags.
- Set `jail.enabled` to `true` to keep secrets hidden from the model. Only jailed sessions mask secrets.
- Start clients with `vis-agent tui`, `vis-agent desktop` or `vis-agent web`. The `gateway` commands are `start`, `status`, `stop` and `pair`.
- Set the model order in Settings > Subagent models. `Council.spawn` and `Council.run` no longer accept `provider`, `model` or `allowed_models`. Vis removes `Council.route`.
- Call tools directly or through their domain. Use `bash` or `powershell`. Pass `timeout=None` to Python's `subprocess.run` to wait for exit.
- In Rust extensions replace `CallContext::shell_*` calls with `cx.bash(cmd)` or `cx.powershell(cmd)` and the returned `ShellTask`.
- For release size and Windows checks run `bin/check --full`.

### Agents and sessions

- Agents keep their own runtime instructions when a session loads tools or delegates work. Long subagent titles fit automatically without shortening the task.
- Switch between chats without losing Python helpers after every switch. Vis keeps up to eight idle workers for 30 minutes by default. After a restart, repeat imports and function definitions.
- Python calls accept pathlib paths and explain invalid arguments, missing awaits and direct gateway access restrictions.
- Saved chats use the selected runtime after an update. Resumed turns keep tool access on startup and during extension reloads.
- Stop ends a turn that hung after a failed save. Routine checkpoint notices stay out of chat. Vis still reports lost work.
- Vis picks subagent models in priority order. GPT-6.3 Astra is a default for both OpenAI Codex and the OpenAI API.
- The gateway keeps masked secrets for at most three days. Secret storage banners stay out of chats.
- Rust extensions can keep a REPL between calls and register operation hooks. The official extension list no longer includes the shared language library.

### Companion and terminal

- Messages from other sessions show their text without a click. Image chips in the composer match those in sent messages.
- Reasoning stays under collapsed execution steps. Search matches your messages and answers, including when a long history is still loading.
- See session status beside each title and pasted images where you placed them. Mobile group headings stay together while scrolling.
- Archived chats show how to unarchive them before sending a message. TEAM notes support bold, italics and code.

### Performance

- Long chats keep fewer off-screen turns in memory and scroll with less work.
- Vis starts extensions faster and reads fewer settings before a turn. Local checks run fewer compiler probes.

### Runtimes

- vis-python-runtime: [b51f90b26 -> e8575c023](https://github.com/Blockether/vis-python-runtime/compare/b51f90b26faf42b90e7ef5b287200bfd6269b540...e8575c023ca88b85a994f257781f9a899732e44e)
- vis-runtime-babashka: [2687b51e8 -> 3f81c6d5b](https://github.com/Blockether/vis-runtime-babashka/compare/2687b51e8729f0938cda58d64e7b0f7027938c72...3f81c6d5b269f554ffec864100acb2be24a4f65c)

## [v1.4.0] - 2026-12-11

### Breaking changes

- Extensions: Manifests ask for access in one `permissions` object (`files`, `env`, `executables`). The old `grants`, `env`, `executables` and `unjailed` keys are refused. Update extensions and reinstall them to review the new access. <!-- e3905f6d3 -->
- Council: Replace `council.run([{"task": ..., "child": id}])` with `council.publish(task, ping=[id])`. <!-- a1dec7a8e -->

### Added

- Extensions: Host programs of extensions run inside the Vis jail by default, with a private home and only the files, environment, network and display their manifest declares. Programs they leave running stop with the session and the gateway. <!-- e3905f6d3 a8aa80502 baa50d75d 89a79dd1d -->
- Council: A leader continues a finished or failed child, with its context, by pinging it with `council.publish`. The ping returns a Task handle that a block can await, like `council.run`. <!-- a1dec7a8e 7a71119e2 -->
- Install: Windows on Arm gets native Vis, vis-agent and Companion builds. <!-- 1cfa89eba -->

### Fixed

- Extensions: Native extensions such as vis-spel install from their Extension Center ID, also over an install from another source, and their tools work in `vis-agent mcp serve`. <!-- 7955fb131 0daaa337f 3c39893b8 -->
- Extensions: Extensions install and load when `VIS_HOME` or `VIS_EXTENSIONS_DIR` is under a symbolic link, such as `/tmp` on macOS. <!-- a13699159 -->
- Windows: Python no longer fails as unavailable when its first start, or the first session after install, is slow. <!-- 36ec3764f 3ac48faf1 -->
- Companion: Fast scrolls and jumps no longer briefly show empty transcript chunks. <!-- 358767fde -->
- CLI: `vis-agent --help` is shorter and lists every command, also install, update and tui. <!-- 7d0f4f8f6 23ac8c53d -->

### Performance

- Council: Awaiting a subagent Task returns as soon as the child ends. <!-- 66873224d -->
- Companion: Long sessions use less memory, and transcript text that shows again renders faster. <!-- 916471376 48558984a eaf415947 7cf2ac9e8 -->

### Runtimes

- vis-python-runtime: [c5cc29f77 -> b51f90b26](https://github.com/Blockether/vis-python-runtime/compare/c5cc29f77aa40b45003cee868a6731738978dd42...b51f90b26faf42b90e7ef5b287200bfd6269b540)
- vis-runtime-babashka: [826c1adf0 -> 2687b51e8](https://github.com/Blockether/vis-runtime-babashka/compare/826c1adf04ea9e1c5456fa005651693d74c92017...2687b51e8729f0938cda58d64e7b0f7027938c72)

## [v1.3.0] - 2026-12-11

### Breaking changes

- API: Protocol 25 adds batch reads and removes the 25 operations they replace. Clients read settings with `GET /v1/settings?ids=&global_ids=` and session sections with `include=` on `GET` and `POST /v1/sessions`. <!-- 952c362a6 -->
- Extensions: `vis-agent extension install`, `list` and `remove` drop `--native`. Install detects native packages itself. <!-- db751ca89 -->
- Extensions: Reinstall extensions that use unjailed host programs to review their new receipts. <!-- 5f901e177 -->
- Runtime: Session and extension workers talk to the gateway over stdin/stdout pipes. The old session worker protocol is gone, so pinned runtimes must be new enough. <!-- d714a96d4 90fa29af6 -->
- Runtime: The default session runtime drops its CLI alias and its shared mode. <!-- a42cf786b -->

### Added

- Companion: A pasted block shows as a chip in the input line. Both clients show sent pastes and pictures as chips. <!-- 1a7879f70 f807b3e85 -->
- Council: A leader can cancel a child by its ID. <!-- 2abf7a9cf -->
- Extensions: Vis installs and launches native extension packages. The Rust extension SDK lives in `crates/sdk`. A package can declare host programs that run outside the jail; install shows each one for review. <!-- 076c16982 f03a6a6d1 db751ca89 -->
- Gateway: Each log line has a UTC time and its session ID. <!-- db9504688 -->
- Install: Release notes list each runtime update with a link to its changes. <!-- fa9c0af26 -->
- Jail: On Linux the jail works without user namespaces, using Landlock and seccomp. It needs no sudo. <!-- 700275730 ee1398de0 -->
- Live views: Views keep client state and expressions, and lists and tables can be sorted and reordered in the terminal and Companion. <!-- cd13673e9 d8d76db95 d398da625 b39e03492 -->
- Live views: Live tables sort numbers the same way in the terminal and the Companion. <!-- a579e32dc -->
- Models: Vis learns bytes per token for each provider and model from usage, so it catches input overflows before the request. <!-- 2582813e2 c53014cea -->
- Models: OpenAI Codex replies stream over a WebSocket, and fall back to HTTP in the same turn when the socket fails. <!-- 1577c294a -->
- Runtime: `vis-agent runtime install|list|remove|update` manages local runtime packages. The second bundled runtime runs sessions on Windows x64. <!-- 4fab1e1d2 701374498 -->
- Tools: Shell results give stdout and stderr apart. Piped stdin stays open for live writes. <!-- c36adb7ba 7e46f5cd0 -->

### Fixed

- Companion: The Windows app installs and starts the engine. <!-- 25d81504b 537a4620f 544fc6141 -->
- Council: Children settle when dispatch fails. <!-- efeab5436 -->
- Council: A failed subagent can be continued with council.run, and session history names the error that ended a turn. <!-- e1546bff8 -->
- Extensions: A stopped shared extension worker is replaced. <!-- ca63f09d5 -->
- Extensions: Unjailed extension programs use a private home and receive only the environment approved at install. <!-- 5f901e177 -->
- Gateway: Turns of an old gateway that exits late settle. The gateway takes the login shell environment at start and honors the Bash commands setting. <!-- b204c6043 2a3e4fc2c 51be34426 -->
- Gateway: Opening an older store no longer scans every saved turn. <!-- 126dbb536 -->
- Models: A dropped provider connection is retried even after a slow attempt, and the error says how many attempts were made. <!-- 4e11afd9d -->
- Runtime: Checkpoints are bounded, a failed capture keeps live state, and cancelled sessions unwind cleanly. <!-- a87975b52 0b9e42e6d 69f9527c0 6fa93092d -->
- Speech: The ASR model stays loaded under routine macOS memory pressure. <!-- ac5430753 -->
- Terminal: The client drops frames drawn at a stale terminal size. <!-- d62426e23 -->

### Performance

- Companion: Streaming does less work per delta, and long transcripts keep less state and observe only nearby turns. With 2000 turns, script time while streaming drops from 3.6 s to 0.2 s. <!-- 931b0ca0b 479c23b09 6fd58f75f 76644a3ad -->
- Companion: The app loads less JavaScript before it shows sessions. <!-- 0f80ecca3 -->
- Gateway: Transcript search answers broad queries up to 50x faster. <!-- ecfa23265 -->
- Live views: A view patch is checked in linear time. <!-- c4c9d3ea5 -->
- Live views: Large live views react faster to tabs, filters and sorting. <!-- f4d8aa467 -->
- Terminal: The terminal client opens, pages, searches and resizes long sessions faster and uses about half the memory. <!-- de0325aa9 -->

### Runtimes

- vis-python-runtime: [f6eb29ce5 -> c5cc29f77](https://github.com/Blockether/vis-python-runtime/compare/f6eb29ce5d466db36247fa9ac2880ad6c488e4b6...c5cc29f77aa40b45003cee868a6731738978dd42)
- vis-runtime-babashka: [bba010cca -> 826c1adf0](https://github.com/Blockether/vis-runtime-babashka/compare/bba010cca85f65743ed5a21b01b2b088809e3954...826c1adf04ea9e1c5456fa005651693d74c92017)

## [v1.2.1] - 2026-12-10

- The gateway accepts earlier shell schema names from pinned runtimes.
- Release tests check installed tracks with `vis-agent update --list`.

## [v1.2.0] - 2026-12-10

- Companion can select sessions within a group or set.
- Sessions list long-running shells and deliver updates when a shell settles.
- Grep accepts regular expressions by default. Use `is_literal` for exact text.
- Alibaba Cloud sign-in can read the remaining plan quota.
- The gateway reclaims idle turn and event state. Subagents receive their own session snapshots.

## [v1.1.0] - 2026-12-08

- Vis ships as one edition with local inference.
- The terminal shows team progress, notes, and work time in the leader’s conversation. You can reopen a child session from a failed turn and read saved thinking alongside code.
- Long Council waits can continue past 4096 runtime frames. Waiting for shell tasks pauses the evaluation deadline.
- The bundled extension runtime (0.5.80) can run compatible installed extensions in one process per session. Jailed extensions keep separate processes.
- Large tool results use a shorter transcript entry. The full output is available in the execution log, subject to size and retention limits.

### API changes

- Session and project responses expose `root`. Use `PATCH /v1/sessions/:sid` to change it and `GET /v1/sessions/:sid/vc` for version control information.
- Model catalog rows expose `is_reasoning_supported`, `is_tools_supported`, and `is_vision_supported`. Update clients that read the older keys.

## 1.0.1

1.0.0 was tagged but never published: its release build failed.

### Highlights

- This is the first Rust release of Vis. One Cargo workspace holds the gateway, the terminal
  client, and their tools. <!-- a02366861 5621d4f0b -->
- Choose `vis-micro` for an edition without local inference. The full `vis` edition includes
  local decision models, speech recognition, and speech synthesis. <!-- a02366861 14bc16dad af1e99b6e -->
- Gateway and terminal client archives cover Apple silicon Macs, Linux, and Windows.
  Windows on Arm has a native `vis-micro` bundle. <!-- a02366861 b764446ed d18165ba4 -->
- Release bundles include the manual. Use `apropos` to find guides and skills, and `doc` to
  read them. <!-- bf649dbc7 -->

### Gateway

- Protocol 24 uses one attach stream for snapshots and ordered live updates. The terminal
  client and Companion use the same protocol. <!-- d09ec628a -->
- The gateway groups turn steps so both clients use the same groups for compact views.
  <!-- d2f53f5fa 74cf9c198 d279c32a0 -->
- Session creation and opening use the store. A background Git check updates the branch and
  change counts. <!-- 275e5f5ba 8752df6ac -->
- `grep` and the `@` file picker use a shared file index for each root and set of search
  settings. The picker ranks files by how recently and how often you use them. <!-- da40dd642 3901c0ba5 -->
- By default, a turn stops when the same tool call fails three times with the same error.
  Set limits for repeated failures, iterations, and tokens in `turn_limits`. <!-- fbc3d069c -->
- Use `view=logs` to read a session's Bash and routing logs. The gateway removes the session
  logs when you delete the session. <!-- 9ece35469 9b4cc3d14 -->
- Set extra filesystem roots in `filesystem.roots`. The gateway reads the old key and gives
  a notice to rename it. <!-- 9cd293801 -->
- Use `vis-agent completion` or `vis completion` for Bash, Zsh, Fish, or PowerShell.
  <!-- cbe90b340 -->

### Terminal client

- The Rust client connects to the gateway over HTTP and receives updates through server-sent
  events. It restores saved session state when you attach again. <!-- 92bb433cc e913ccc29 a26f573a7 -->
- Use the queue tray to send, edit, or remove queued messages. Select **Continue queue** to
  resume a paused queue. <!-- 158780986 622f40d21 -->
- Open provider and MCP server commands in **Settings**. The MCP editor keeps the saved
  environment values and headers that you leave in place. <!-- 81ba51646 f7196269e -->
- Read live views and Mermaid diagrams in the terminal. Open pictures from the transcript
  in the session gallery. <!-- 161e1a458 563562bbf 93bdcbf6f 10c7aa1da -->
- The client attaches PNG images when iTerm2 pastes them as Base64 or as temporary file
  paths. <!-- a5fb438a3 a95c04e31 -->
- The footer shows the Git state of the session. <!-- 3706bf133 -->
- The client starts in a native Windows console. <!-- 21d13c396 -->

### Companion

- The gateway serves the Companion web app at `/`. <!-- f6c6bdc15 -->
- The session header shows the Git branch and change counts. <!-- 706382f03 -->
- Edit one MCP environment value or header and keep the other saved values. The form masks
  saved values. <!-- 29fc0edcd -->
- The project menu has commands to create a group and show archived groups.
  Companion shows **Groups** when the project has groups or the archive is open. <!-- 62f5dd7e4 -->

### Extensions

- The gateway runs hooks from installed packages before and after `py3` blocks. A before hook
  can stop the block. The gateway can return the result before an asynchronous after hook ends.
  <!-- e1feed0a1 -->
- A package keeps its approval after a runtime version change if its files, grants, and
  programs stay the same. Sync replaces old package layouts. <!-- ad6632979 3d396b4ce -->
- Install an extension from a GitHub subfolder by its catalog ID. You can specify
  `--version` or `--revision`. <!-- 574c4f3b9 -->
- Call grouped tools by their declared names, such as `py.format_code`. <!-- 88e0213b8 e0b69d0ad -->
- Use `/skill:<name>` for a project or package skill. Use **Settings** to turn skills on or
  off for the current scope. <!-- d8e201fae -->

### Runtimes and jail

- Vis ships the default session runtime on Windows x64 and Arm64. The native session host
  runs on both architectures. <!-- 2aebf7f79 04dfaba5a -->
- A saved session can use a newer installed runtime package after review if the package
  keeps the same state format. <!-- 091f817d4 -->
- `bash()` waits for the command to exit and gives the result. Set `background=True` to get
  a running handle. <!-- f1b8b152c -->
- Set `jail.enabled` to `true` to turn on the jail for workers and Bash. On macOS and Linux,
  jailed Bash applies the configured network, keychain, and inbound port rules. <!-- 6e70d281b fedfd7970 -->
- The gateway and `vis-agent doctor` report when the host blocks the Linux namespaces
  required by the jail. <!-- 7495354cf -->

### Removed

- Browser edition of the gateway. <!-- f6c6bdc15 -->
- Recorded golden HTTP replay suite and SDK recording comparator. <!-- 16432086f -->
- Example projects under `examples/`. <!-- b726dda1e -->
- Divergence list and compatibility reports, tools, and checks for the old gateway.
  <!-- 6b59ef9dc 133db4e37 -->
- Intel macOS builds and installer support. <!-- d18165ba4 -->

### Performance

- On macOS, a jailed start takes about 10 ms with `vis-jail` 0.2.2. A warm jailed Bash call
  takes 30 to 60 ms, down from 115 to 190 ms. <!-- e84b1e8e0 -->
- With compiled modules in the runtime package, the worker handshake drops from 330 ms to
  about 130 ms. <!-- f1b8b152c -->
- Vis starts the session worker while the model replies. In a check with a 2 s model reply,
  the first tool call drops from 791 ms to 8 ms. <!-- ec2260756 -->
- `vis-micro` reuses the verified package digest. In a local benchmark, median session
  creation time drops from 210 ms to 1.5 ms. <!-- 53e2ef4bc -->
- With 10,000 sessions, the median time to list 50 sessions drops from 87.9 s to 0.24 s in a
  local `vis-micro` benchmark. <!-- 0954a2ccd -->
- On the test Mac with two jobs, five Rust suites take 16.8 s in total, down from 41.5 s.
  The tests reuse compiled schema validators. <!-- 6bbd6a5f9 -->
