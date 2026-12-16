# Changelog

All notable changes to Vis are in this file. `cargo run -p xtask -- changelog release <version>`
writes each section from the `Changelog:` and `Breaking:` commit trailers.

## [Unreleased]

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
