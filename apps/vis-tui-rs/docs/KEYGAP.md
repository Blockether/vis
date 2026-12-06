# Input parity audit

This audit compares the Clojure source in `apps/vis-tui/src/com/blockether/vis/tui/`
with the Rust binary, not only its component renderers. Paths in the Rust
column start at `crates/vis-tui/src/` unless stated otherwise. The reference
revision is `ad498d85c`. A named route is not a proof of end-to-end parity.
`DIFFERENT` marks an extra Rust behavior.
`PARTIAL` means that a route exists but differs or lacks a known case.
`MISSING` means that the binary does not implement the reference action.
Use the tests for positive evidence and the open work at the end for cutover.

## Keyboard replay checks

From `apps/vis-tui-rs`, build with `CARGO_BUILD_JOBS=4 nice -n 10 cargo build -p vis-tui -p tuidiff`.
Run `bash e2e/check-keys.sh` to compare navigation, palette and local search
commands in both themes. Run `bash e2e/check-keys.sh sidebar` to see the
remaining sidebar difference. The dark `sidebar-hidden` frame matches. The
open frame lacks the reference `Load failed · r retry` row. Both replay logs
show that this session world has no matching project response.

## Shared chords

`keymap.clj` reads `schema/keymap.json`; `input.clj:1038,1063,1141` resolves
its chords. In Rust, `composer/keymap.rs` resolves the same contract.
The table checks that a resolved action reaches a handler. The band openers
are separate from the actions within the bands.

Run `bash e2e/check-keys-shared-files.sh` to compare six frames per theme:
empty session metrics, the file picker, an explicit path, the staged file,
the attachment inspector, and removal. The gateway world comes from a test
gateway. The script does not open a system file viewer. The `keys-shared-chords`
scenario compares five more frames per theme: the empty team inspector and
four states of the disclosure labels.

| Band | Clojure contract | Rust route |
|---|---|---|
| `C-x s` (session) | `keymap.json:14` | `composer/keymap.rs` prefix band |
| `C-x g` (group) | `keymap.json:20` | `composer/keymap.rs` prefix band |
| `C-x m` (model) | `keymap.json:26` | `composer/keymap.rs` prefix band |
| `C-x b` (view) | `keymap.json:32` | `composer/keymap.rs` prefix band |
| `C-x a` (attachments) | `keymap.json:38` | `composer/keymap.rs` prefix band |
| `C-x v` (voice) | `keymap.json:44` | `composer/keymap.rs` prefix band |
| `C-x q` (queue) | `keymap.json:50` | `composer/keymap.rs` prefix band |
| `C-x t` (agents) | `keymap.json:56` | `composer/keymap.rs` prefix band |
| `C-x e` (extensions) | `keymap.json:62` | DONE: `keys-extensions` checks the extension band, a request, and the notice in both themes (68dcbd932) |

| Key | Action | Clojure contract | Rust route |
|---|---|---|---|
| `C-x h` | `toggle-help` | `keymap.json:74` | `shell/runtime.rs::open_help` |
| `C-x s n` | `new-session` | `keymap.json:80` | DONE: `keys-shared-new` verifies a saved group-scoped tab from the gateway in both themes |
| `C-x s s` | `show-sessions` | `keymap.json:87` | `shell/surfaces.rs::open_browser` |
| `C-x s r` | `rename-session` | `keymap.json:94` | `shell/runtime.rs::command` → `session_action` |
| `C-x s d` | `delete-session` | `keymap.json:101` | `shell/runtime.rs::command` → `session_action` |
| `C-x s a` | `archive-session` | `keymap.json:109` | `shell/runtime.rs::command` → `session_action` |
| `C-x s f` | `fork-session` | `keymap.json:116` | DONE: `keys-shared-fork/saved-fork` opens the saved fork with the gateway response in both themes |
| `C-x s t` | `fork-at-turn` | `keymap.json:124` | DONE: `keys-shared-transfer/fork-turn-picker` and `fork-turn-saved` compare selection and the opened copy in both themes |
| `C-x s m` | `session-group` | `keymap.json:132` | DONE: `keys-shared-move` compares the group list, filter and saved remove and move effects in both themes |
| `C-x s u` | `session-metrics` | `keymap.json:140` | DONE: `keys-shared-files/metrics` and `keys-shared-metrics/measured-usage` match loading-free empty and measured usage in both themes |
| `C-x s e` | `export-session` | `keymap.json:147` | DONE: `keys-shared-transfer/export-format` and `export-saved` compare the picker and saved result in both themes; the runner compares snapshot bytes |
| `C-x s i` | `import-session` | `keymap.json:155` | DONE: `keys-shared-import` exports and imports a saved ATIF through both chords, opens the imported tab in its project, and checks the file bytes in both themes |
| `C-x g n` | `group-new` | `keymap.json:162` | DONE: `keys-shared-groups/group-created` checks the saved action in both themes |
| `C-x g r` | `group-rename` | `keymap.json:170` | DONE: `keys-shared-groups/rename-group` checks the saved action in both themes |
| `C-x g c` | `group-recolour` | `keymap.json:178` | DONE: `keys-shared-groups/recolour-group` checks the saved action in both themes |
| `C-x g s` | `group-settings` | `keymap.json:186` | `shell/runtime.rs::command` → scoped settings |
| `C-x g a` | `group-archive` | `keymap.json:194` | DONE: `keys-shared-groups/archive-group` and `restore-group` checks the saved action in both themes |
| `C-x g d` | `group-delete` | `keymap.json:202` | DONE: `keys-shared-groups/group-deleted` checks the saved action in both themes |
| `C-x m m` | `cycle-model` | `keymap.json:210` | DONE: `keys-shared-model` checks the default and the next configured provider model in both themes |
| `C-x m c` | `pick-model` | `keymap.json:217` | `network.rs::Feature::Models` |
| `C-x m r` | `pick-reasoning` | `keymap.json:224` | DIFFERENT by intent: `apps/vis-tui/src/com/blockether/vis/tui/state.clj:8010`; `keys-shared-model-settings` checks that the Rust chip reflects the saved simplified level in both themes; the detailed picker still needs a replay |
| `C-x m f` | `cycle-codex-speed` | `keymap.json:231` | DONE: `keys-shared-codex` matches normal, fast and ultrafast in both themes, with two recorded session changes from a configured Codex route. |
| `C-x m l` | `cycle-verbosity` | `keymap.json:240` | DIFFERENT by intent: `apps/vis-tui/src/com/blockether/vis/tui/state.clj:8010`; `keys-shared-verbosity` checks low and the saved medium chip in both themes; the reference keeps showing low |
| `C-x m t` | `toggle-thinking-summary` | `keymap.json:247` | DIFFERENT by intent: `apps/vis-tui/src/com/blockether/vis/tui/state.clj:8010`; `keys-shared-model-settings` checks the Rust chip changes from summarized to omitted after a saved toggle in both themes |
| `C-x m p` | `providers` | `keymap.json:254` | `shell/runtime.rs::command` → settings |
| `C-x b f` | `search-open` | `keymap.json:261` | DONE: `keys-slash/chord-find` |
| `C-x b j` | `recenter` | `keymap.json:268` | `TranscriptMsg::Latest` |
| `C-x b z` | `toggle-detail-labels` | `keymap.json:275` | PARTIAL: `keys-shared-chords` and `keys-shared-queue-labels` match labels, cancel and selection. `keys-shared-activity` reads both pages before it shows operation 35 and matches the clipped row and labels in both themes. Live artifact badges still need a check. |
| `C-x b Z` | `toggle-zen-mode` | `keymap.json:283` | `shell/runtime.rs::command` |
| `C-x b p` | `live-panel` | `keymap.json:291` | DONE: `keys-shared-live-panel` matches the selected side app before hide and after restore, and the footer while hidden, in both themes; integration `live-canvas` covers live view patches |
| `C-x b o` | `session-apps` | `keymap.json:299` | DONE: `keys-session-apps` checks this chord, app choices and placements in both themes |
| `C-x b w` | `switch-project` | `keymap.json:307` | `shell/runtime.rs::command` → `navigator_input` |
| `C-x b a` | `toggle-agent-dock` | `keymap.json:314` | `agent_team::update` |
| `C-x b l` | `toggle-agent-timeline` | `keymap.json:321` | `agent_team::update` |
| `C-x b b` | `background-tasks` | `keymap.json:328` | `shell/surfaces.rs::open_background` |
| `C-x b s` | `background-stop-all` | `keymap.json:336` | `shell/surfaces.rs::open_background` |
| `C-x a a` | `pick-file` | `keymap.json:344` | DONE: `keys-shared-files/picker`, `typed-file` and `staged-file` match in both themes |
| `C-x a i` | `focus-attachments` | `keymap.json:351` | DONE: `keys-shared-files` checks staged items, `keys-shared-saved-image` checks saved pictures, and `keys-shared-produced-file` compares the produced row and return in both themes. Both clients give the host opener the same saved PNG and produced file bytes. |
| `C-x a v` | `view-images` | `keymap.json:358` | PARTIAL: `keys-shared-images/text-terminal-gallery` matches the text-terminal notice over a completed picture in both themes; native gallery open, zoom and close still need checks |
| `C-x a o` | `open-newest-image` | `keymap.json:367` | DONE: `keys-shared-images/after-open-newest` compares both themes and checks the local path given to the host opener. `keys-shared-saved-image` matches the saved preview in both themes and checks the PNG bytes at both openers. |
| `C-x a p` | `play-recording` | `keymap.json:376` | `voice::recording_input` |
| `C-x v v` | `toggle-voice-recording` | `keymap.json:385` | `main.rs` → `App::voice_action` |
| `C-x v c` | `toggle-voice-conversation` | `keymap.json:392` | `main.rs` → `App::voice_action` |
| `C-x q s` | `queue-send-all-now` | `keymap.json:400` | DONE: `keys-shared-queue` matches the queued and next-iteration screens in both themes; recorded send-now marks the queued turn |
| `C-x q e` | `queue-edit` | `keymap.json:408` | DONE: `keys-queue/queue-focus`, `queue-mark` and `queue-blur` compare focus and return in both themes (ae933e4ed and 590aaeecf) |
| `C-x t t` | `agent-team` | `keymap.json:416` | DONE: `keys-shared-team` compares the populated list, refresh, filter, child and return in both themes |
| `C-x t b` | `agent-parent` | `keymap.json:425` | `agent_team/model.rs::breadcrumb` |

## Palette and slash commands

Local slash aliases use the palette IDs below except `export-session` and
`import-session` (`screen.clj:1614–1632`). Agent entries are added separately
for the palette (`screen.clj:1598–1612`). The Rust palette uses a separate
list in `shell/palette.rs`; adding a row there does not add a dispatcher.

| Palette ID | Reference | Rust route | Local slash route |
|---|---|---|---|
| `show-sessions` | `dialogs.clj:9711` | `shell/surfaces.rs::open_browser` | PARTIAL: `/show-sessions` routes locally; no matching PTY proof |
| `new-session` | `dialogs.clj:9712` | PARTIAL: `network.rs::Feature::CreateSession`; verify startup options and project scope | PARTIAL: `/new-session` routes locally; no matching PTY proof |
| `rename-session` | `dialogs.clj:9713` | PARTIAL: `keys-palette-session/palette-rename` matches the prompt; test a saved rename. | PARTIAL: `slash-rename` matches the prompt; test a saved rename. |
| `fork-session` | `dialogs.clj:9719` | PARTIAL: `keys-palette-saved-fork` checks the saved fork and new tab; the notice is not checked. | PARTIAL: local route; test the new tab. |
| `fork-at-turn` | `dialogs.clj:9724` | PARTIAL: `keys-palette-fork-transfer/palette-fork-at-turn` matches the picker; test a saved fork. | PARTIAL: `slash-fork-at-turn` matches the picker; test a saved fork. |
| `session-metrics` | `dialogs.clj:9729` | MISSING: no matching shell action | MISSING: `/session-metrics` local route |
| `export-session` | `dialogs.clj:9733` | PARTIAL: `keys-palette-fork-transfer/palette-export` matches the picker; test the saved file. | Not a local alias |
| `import-session` | `dialogs.clj:9738` | PARTIAL: `keys-palette-fork-transfer/palette-import` matches the prompt; test a saved import and its project or group. | Not a local alias |
| `archive-session` | `dialogs.clj:9742` | `shell/runtime.rs::command` → `session_action` | PARTIAL: `/archive-session` routes locally; no matching PTY proof |
| `delete-session` | `dialogs.clj:9746` | PARTIAL: `keys-palette-session/palette-delete` matches the confirmation; test a saved deletion. | PARTIAL: `slash-delete` matches the confirmation; test a saved deletion. |
| `close-tab` | `dialogs.clj:9750` | `Message::ClosedSession` | PARTIAL: `/close-tab` routes locally; no matching PTY proof |
| `group-new` | `dialogs.clj:9754` | DONE: `keys-palette-groups` opens both prompts and creates the group. | Routes through the same action. |
| `group-rename` | `dialogs.clj:9758` | Uses the same prompt and write as the alias. | DONE: `keys-palette-groups/rename-group` and the saved rename. |
| `group-recolour` | `dialogs.clj:9762` | Uses the same prompt and write as the alias. | DONE: `keys-palette-groups/recolour-group` and the saved colour. |
| `group-archive` | `dialogs.clj:9766` | Uses the same write as the alias. | DONE: `keys-palette-groups` records archive and restore writes. |
| `group-delete` | `dialogs.clj:9770` | Uses the same confirmation and write as the alias. | DONE: `keys-palette-groups` confirms the delete and shows the notice. |
| `search-open` | `dialogs.clj:9774` | DONE: `keys-palette-conversation/palette-search` | DONE: `keys-slash/slash-find` and `slash-find-cleared` |
| `pick-file` | `dialogs.clj:9778` | MISSING: no matching shell action | MISSING: `/pick-file` local route |
| `toggle-voice-recording` | `dialogs.clj:9782` | `main.rs` → `App::voice_action` | PARTIAL: `/toggle-voice-recording` routes locally; no matching PTY proof |
| `toggle-thinking-summary` | `dialogs.clj:9788` | MISSING: no matching shell action | MISSING: `/toggle-thinking-summary` local route |
| `toggle-all-details` | `dialogs.clj:9793` | DONE: `keys-palette-conversation/palette-fold` | DONE: `keys-palette-conversation/slash-fold` |
| `toggle-detail-labels` | `dialogs.clj:9797` | MISSING: no matching shell action | MISSING: `/toggle-detail-labels` local route |
| `settings` | `dialogs.clj:9801` | `shell/palette.rs` maps to `open-settings` | DONE: `keys-palette-aliases/slash-settings` |
| `session-settings` | `dialogs.clj:9802` | `shell/runtime.rs::command` → scoped settings | PARTIAL: `/session-settings` routes locally; no matching PTY proof |
| `group-settings` | `dialogs.clj:9806` | `shell/runtime.rs::command` → scoped settings | PARTIAL: `/group-settings` routes locally; no matching PTY proof |
| `project-settings` | `dialogs.clj:9810` | `shell/runtime.rs::command` → scoped settings | PARTIAL: `/project-settings` routes locally; no matching PTY proof |
| `providers` | `dialogs.clj:9814` | `shell/runtime.rs::command` → settings | PARTIAL: `/providers` routes locally; no matching PTY proof |
| `mcp` | `dialogs.clj:9818` | `shell/runtime.rs::command` → settings with MCP focus | PARTIAL: `/mcp` routes locally; no matching PTY proof |
| `automations` | `dialogs.clj:9819` | MISSING: no matching shell action | MISSING: `/automations` local route |
| `toggle-help` | `dialogs.clj:9823` | `shell/runtime.rs::open_help` | DONE: `keys-palette-aliases/slash-help` |
| `agent-team` | `screen.clj:1603` | PARTIAL: opens the timeline rather than the team inspector | Not a local alias |
| `agent-parent` | `screen.clj:1609` | `agent_team/model.rs::breadcrumb` | Not a local alias |

| Slash source or rule | Reference | Rust route |
|---|---|---|
| Session extension and built-in commands from the gateway (names vary by session). | `client.clj:653`; `screen.clj:1453–1596` | PARTIAL: Rust reads the session catalog and completes gateway names; catalog reload and local fallback are not proved. |
| Top-level and nested local manifest commands; omit unavailable, hidden and non-leaf entries. | `screen.clj:1386–1446` | MISSING: TUI-local manifest fallback and local metadata merge. Do not copy extension names into the binary. |
| `/workspace`, `/workspace list`; do not intercept `/workspace new`. | `screen.clj:1638–1657` | MISSING: exact-path navigator intent. |
| Missing argument prompt, for example `/goal` and `/session-title`; pass explicit arguments to the engine. | `screen.clj:1659–1671` | MISSING: local missing-argument prompt. |
| Extension run key dispatch | `screen.clj:543–585` | PARTIAL: `keys-extensions` runs the gateway binding and keeps the draft. The prefix hints are absent and the result notice differs in both themes. |
| Slash filter, PgUp/PgDn, Enter complete and run, Tab completes. | `screen.clj:11579–11610`; `command_suggest.clj:79–89` | `composer/suggest.rs` filters the wire catalog. `composer.rs` handles page movement and completion. `state/session.rs::is_command` handles nested paths. |

## Sidebar

Reference dispatcher: `screen.clj:9310`, `projects.clj:1798`.
Rust sidebar key resolution is in `navigator/reducer.rs::key`. A reducer
intent requires a live consumer. The table gives the component route where
one exists; it does not assert that every mutation runs. `keys-sidebar-rows`
replays a test gateway with one project and two saved sessions. Its saved
rows have fixed times, so relative dates cannot change the comparison.

| Key | Action | Reference | Rust route |
|---|---|---|---|
| `Enter` | `open` | `keymap.clj:495` | `navigator/reducer.rs::activate` |
| `n` | `new-session` | `keymap.clj:496` | PARTIAL: sends group at creation or assigns the project after creation; project and group PTY cases still open |
| `y` | `copy-session-id` | `keymap.clj:497` | PARTIAL: copies the marked `vis_session_id#…` value; clipboard capture still open |
| `G` | `new-group` | `keymap.clj:498` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `a` | `add-project` | `keymap.clj:499` | `navigator/reducer.rs::open_folder` |
| `p` | `use-project` | `keymap.clj:500` | PARTIAL: opens a retained tab, the first saved session, or a new session in that project; test each branch |
| `F` | `change-folder` | `keymap.clj:501` | `navigator/reducer.rs::open_folder` |
| `s` | `settings` | `keymap.clj:502` | PARTIAL: opens settings for the selected scope and target; scoped PTY replay still open |
| `Space` | `select` | `keymap.clj:503` | DONE: `keys-sidebar-rows/selected-project` and `selected-session` in both themes |
| `m` | `move` | `keymap.clj:504` | PARTIAL: handles create-group-and-move; group list, selected rows and partial failure need PTY cases |
| `u` | `ungroup` | `keymap.clj:505` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `d` | `details` | `keymap.clj:506` | PARTIAL: opens metrics for the selected session without activation; compare the metric rows |
| `e` | `export` | `keymap.clj:507` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `i` | `import` | `keymap.clj:508` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `f` | `star` | `keymap.clj:509` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `R` | `rename` | `keymap.clj:510` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `c` | `recolour` | `keymap.clj:511` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `A` | `archive` | `keymap.clj:512` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `v` | `show-archived` | `keymap.clj:513` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `V` | `show-archived-groups` | `keymap.clj:514` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `D` | `delete` | `keymap.clj:515` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `N` | `rename-group` | `keymap.clj:516` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `S` | `group-settings` | `keymap.clj:517` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `H` | `archive-group` | `keymap.clj:518` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `X` | `delete-group` | `keymap.clj:519` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `+` | `add-here` | `keymap.clj:520` | `navigator/reducer.rs::add_here` |
| `/` | `search` | `keymap.clj:521` | `navigator/reducer.rs::initialize_search` |
| `r` | `refresh` | `keymap.clj:521` | DONE: `keys-sidebar-focus/retried` in both themes |
| `C-h / ?` | `help` | `keymap.clj:522` | `navigator/reducer.rs::help` |
| `Esc · Tab` | `back` | `keymap.clj:523` | DONE: `keys-sidebar-focus/escape-to-composer` and `tab-to-composer` in both themes |
| `C-o` | `areas` | `keymap.clj:524` | PARTIAL: `keys-sidebar-focus/tab-to-composer` covers composer to rail; live panel cycle still open |
| `C-x b w` | `hide` | `keymap.clj:525` | DONE: `keys-sidebar-focus/load-failed` and `hidden` in both themes |
| `↑ ↓ · C-p C-n` | `rows` | `keymap.clj:526` | DONE: `keys-sidebar-rows/focused-project` and `first-row` in both themes |
| `← →` | `fold` | `keymap.clj:527` | DONE: `keys-sidebar-rows/folded-project` and `unfolded-project` in both themes |
| `PgUp PgDn · Home End` | `jump` | `keymap.clj:528` | DONE: `keys-sidebar-rows/page-up`, `page-down`, `first-row` and `last-row` in both themes |

## Other keyboard input

The active surface owns input before the composer. The structural keys below
resolve outside the shared verb registry.

| Keys or input | Reference | Rust route |
|---|---|---|
| `C-x p`, `C-x C-p`, `M-x` | `input.clj:586,1063` | DONE: `keys-navigation/prefix-palette`, `control-palette`, and `meta-palette` |
| `C-x Tab` / reverse Tab | `input.clj:1063` | DONE: `keys-other/reverse-tab-details` and `tab-details` compare fold and scroll. |
| `C-x s Backspace/Delete` | `input.clj:1038` | DONE: `keys-other/confirm-backspace` and `confirm-navigation`. |
| `C-x q 1`–`9`, `C-x t 1`–`9` | `input.clj:1038` | DONE: `keys-queue-direct/queue-number` compares queue slot 2 and its Unsend affordance. `team-dock/team-child` compares team slot 1. Both routes use the same path for each numbered slot. |
| Extension chords, subgroups, case, collisions and reserved keys | `keymap.clj:1–489`; `input.clj:1038`; `screen.clj:10854–11504` | DONE: `keys-extensions` compares a real extension handler and the prefix subgroups. `keys-extension-rules` compares the collision and reserved-key notice, the accepted bindings, and the receipts for exact upper case, first lower-case binding, and lower-case fallback in both themes. |
| `C-c`: clear draft, or exit if empty | `input.clj:1141` | DONE: `keys-other/clear-draft` compares draft clearing. `abort_and_ctrl_c_stop_a_turn_without_clearing_a_dirty_prompt` checks the exit signal for an empty draft, which has no screen effect. |
| `C-g` / Esc: cancel active mode; otherwise clear draft or interrupt | `input.clj:78,1141`; `screen.clj:11686–11708` | `terminal.rs::normalize_abort` → current owner; `composer.rs` for draft/turn |
| `C-o`: cycle visible areas | `screen.clj:11702–11709` | `shell.rs::update` |
| `C-l`, `M->`, `C-End`; `M-<`; PgUp/PgDn, `M-v`/`C-v` | `input.clj:1141` | `composer.rs` → `shell/runtime.rs::command` for transcript recenter, endpoints and viewport-relative paging |
| `C-a/e/b/f/p/n/k/u/w/d/t`, `M-b/f` and Option-arrows | `input.clj:1141`; Lanterna `TextEditKeymap` | `composer/editor.rs`, `terminal/input.rs`; physical Option sequences still need a terminal test |
| Enter; Shift/Alt+Enter; Backspace/Delete; arrows; Home/End; history Up/Down | `input.clj:1141` | `composer.rs` and `composer/editor.rs` |
| Alt+Shift+Up/Down: session navigator | `input.clj:1141` | DONE: `keys-navigation/alternate-navigator-up` and `alternate-navigator-down` |
| Tab/reverse Tab: suggestions or contextual focus | `screen.clj:10854–11504`; `human_input.clj:556` | DONE: `keys-slash-focus` compares Tab completion without execution and a separate Enter to run. `keys-slash-multiple` compares moving down and back with reverse Tab. `keys-ask` and `keys-session-apps` compare contextual focus. |
| Attachment focus: arrows, Tab/reverse Tab, Enter, Delete/Backspace, Esc | `screen.clj:11175,11353,11628–11637`; `dialogs.clj:9778` | DONE: No keyboard command enters the staged rail. The focus action is not in the palette. `keys-shared-files/inspector` checks that `C-x a i` opens the artifact inspector when a file is staged. |
| Find: Enter / `C-n`, `C-p`, `M-c`, Backspace, text, paste, Esc | `screen.clj:11545–11570` | DONE: `keys-other/find-query`, `find-keys`, and `find-closed` compare typing, navigation, case, and abort; `find_owns_emacs_keys_and_clears_on_abort` checks paste. |
| F3: live controls; F4: transcript map | `screen.clj:11720–11743` | DONE: `keys-viewer-controls` compares the mounted F3 picker, selecting the log control with Down, and closing the picker and viewer with Escape. `keys-transcript-map` compares F4 in the transcript, pan, card focus, and two consecutive Escape keys. Both checks use both themes. |
| Queue focus: arrows, Shift+arrows or `K/J`, Enter, Backspace/Delete, Esc, Space, `s/l/u` | `input.clj:1141`; `screen.clj:10854–11504` | PARTIAL: `keys-queue` compares focus, mark and blur. `keys-queue-direct/queue-reorder` compares moving an accepted row with `K`. Delivery-mode changes, edit, remove and undo still need a deterministic request replay. |
| Ask: Esc, Enter, C-Enter/M-Enter/C-s, Tab/reverse Tab, arrows, Home/End, page keys, Backspace/Delete | `human_input.clj:556` | DONE: `keys-ask` compares validation, editing and moving focus, Enter in a multiline field, submission with M-Enter, and cancellation in both themes. C-Enter and M-Enter use the same submit route. |
| Viewer and board: arrows, Tab, Enter, Esc; log search: Enter/Esc and page keys; stop note owns text | `screen.clj:1187,1302,3285,11714–11738` | PARTIAL: `error-live-view` checks opening a Task viewer, log search with Enter, and Escape. `keys-viewer-board` checks Shift+Right moving the selected issue, and compares the viewer before and after the accepted move in both themes. The stop note needs a decision: Escape and C-g close the reference Task viewer before the stop action, and C-c exits on an empty draft. Choose whether to keep that behavior or add a reachable stop command before testing the note. |
| App map: h/j/k/l, arrows, +/=/-, 0/Home, r/End, Tab/reverse Tab, Enter, F4/Esc | `app_surface.clj:1022` | DONE: `keys-session-apps` compares map pan, zoom, card focus, reset, close with F4 or Esc, and the card comment editor opened with Enter. It does not submit a comment or select a card. |
| App log: arrows, Home/End, f, Enter, Esc | `app_log.clj:146` | DONE: `keys-session-apps` compares the log, row navigation, detail expansion, filter, and close. |
| App/menu commands and node options: app chords, arrows, Home/End, Tab/reverse Tab, Enter, Esc | `app_surface.clj:1293` | DONE: `keys-session-apps` compares the app key picker, node menus, and the Open app log action. `keys-app-actions` checks the session-scoped shortcut and nested menu action. Each receipt depends on its recorded gateway POST. |
| Background: arrows, x, Enter, Esc, `C-x b b/s` | `background_popover.clj:125` | DONE: `team-dock` checks the stop-all confirmation. `keys-background-input` compares opening the popover, arrow selection, `x`, and Escape in both themes. Only the selected task receives a cancel request. `keys-viewer-controls` checks Enter from the popover. |
| Confirm: y/n, arrows, Tab, Enter, Esc | `dialogs.clj:3234` | `keys-other/confirm-backspace` and `confirm-navigation` compare the confirm dialog and cancel; `dialogs/generic.rs` owns the keys. |
| Settings: F1, arrows, page keys, Home/End, Enter, Backspace and text | `dialogs.clj:6553` | `settings/dialog.rs`, `shell/runtime.rs::overlay_input` and settings field dialogs |
| Navigator and picker: arrows, page keys, Enter, Esc, Backspace; scope and direct row keys | `dialogs.clj:2249,8771`; `screen.clj:12338` | PARTIAL: `keys-navigator-input` compares archive scope, the empty-session toggle, query edits, page keys, and the selected-row delete prompt in both themes. Project and group scope dialogs and the other direct row commands still need replays. |
| Transient band: declared item key, arrows/Enter when provided, Esc/C-g | `input.clj:1063`; `dialogs.clj:3234` | `dialogs/transient.rs`; shell prefix dispatch is separate in `composer/keymap.rs` |

## Mouse and clipboard

| Input or target | Reference | Rust route |
|---|---|---|
| Move / hover / leave | `screen.clj:10820–10831` | DONE for chat links: `keys-mouse-link.tuid` matches rest, hover, leave and click in both themes. The no-browser opener records the same URL once per click. |
| Wheel: transcript, overlays, live pane, dock; preserve axis and modifiers; momentum | `screen.clj:10623–10631,11744–11760` | DONE: `keys-mouse-transcript.tuid` matches ignored horizontal input and vertical Control/Shift input. `keys-mouse-modal.tuid` covers browser and help. `check-mouse-dock.sh` and `check-mouse-wheel-viewer.sh` cover overflow in the agent table and live viewer. `check-mouse-wheel-burst.sh` matches cancellation and the reversal from one up step to three Control-down steps in one write. Both themes match. |
| Scrollbar track press, thumb drag with grip offset | `screen.clj:10591–10603,10741–10750` | DONE: `term-scrollbar.tuid` matches the bottom frame, a track jump to the top, and a thumb drag back to the bottom. |
| Transcript click, double-click, drag, edge auto-scroll and release | `screen.clj:1975–2013,10212–10285,10493–10533,10765–10792`; `selection.clj:168–209` | PARTIAL: `term-mouse-selection.tuid` and `term-wrapped-selection.tuid` match four frames and copied bytes. `keys-mouse-transcript.tuid` matches plain bubble copy and edge auto-scroll in both themes. `keys-mouse-trace-copy.tuid` adds an expanded execution, result, Activity and answer. Run rail and other trace shapes still need proof. |
| Link, image, file, table and artifact | `screen.clj:10009,10288,10337–10501` | DONE: `check-mouse-link.sh` matches link hover and the exact URL sent to the opener. `check-mouse-table.sh` matches preview, unpaired release, sort and close. A paired click does not open the table in the reference. `check-keys-shared-produced-file.sh mouse` and `check-keys-shared-images.sh saved-mouse` match both themes and open the exact file and PNG bytes once. |
| Tabs, copy ID, fork, help/tasks/search, limits/model/reasoning/thinking, latest | `screen.clj:10315–10421,10751–10792,10832–10851` | PARTIAL: `keys-mouse-transcript.tuid` matches click and release-only copy of the marked session ID in both themes. `keys-mouse-search.tuid` matches the next, previous and close buttons in both themes. `keys-mouse-latest.tuid` matches the return to the last answer in both themes. Tabs, fork, help/tasks and footer picker targets still need proof. |
| Tab-strip drag reorder | `screen.clj:10536–10852` | N/A: `chat-mouse-key!` handles scrollbar and selection drag, not tab-strip reorder. Project and session picker reorder uses keys (`screen.clj:12424–12450`). |
| Attachment remove/inspect, queue send/send-all/edit, toast close/next/link, agent toggle/timeline/open | `screen.clj:10009,10356–10366` | DONE: `check-attachment-paste.sh` proves removal and opens only the second staged row’s bytes. `check-mouse-queue.sh` matches edit, send one and send all in both themes. `check-mouse-dock.sh` matches expansion, the timeline switch and opening an agent session. `check-mouse-toasts.sh` matches paging, dismissal and the exact URL sent to the opener. |
| Activity disclosure, copy, page/search and preview controls | `screen.clj:10009,10288` | PARTIAL: `e2e/check-mouse-controls.sh` matches a clicked operation fold and the full 1,013-byte clipboard payload from the Activity header in both themes. Retained-history paging, search and preview controls still need proof. |
| Live pane, apps, Ask, pan/zoom and controls | `screen.clj:3052,10536,11711–11718`; `human_input.clj:556` | DONE: `keys-mouse-live.tuid` matches the live panel group fold and reopen. `check-mouse-map.sh` matches the app map, Control-wheel zoom, Shift-wheel pan and held drag. `check-mouse-ask.sh` confirms that pointer presses on Submit and Cancel do not send an answer, and that Enter submits. Both themes match. |
| Sidebar focus, fold, select, scroll and row actions | `screen.clj:9310,10288` | PARTIAL: The navigator reducer has pointer handlers. Not all live row actions are proved against the reference. |
| Modal click, wheel, range, scroll, drag or close | `dialogs.clj:2215–2234,7156–7208,9371–9406` | DONE: `e2e/check-mouse-controls.sh` matches browser and help wheel input and pointer close. `e2e/check-mouse-browser-track.sh` matches track jump and thumb drag. `e2e/check-mouse-settings.sh` matches thumb drag, section selection and close. Both themes match. The generic picker has no pointer range selection. |
| Background task rows and stop-all | `background_popover.clj:125–175`; `state.clj:4221–4236` | DONE for the pointer controls: `e2e/check-mouse-background.sh` matches ten frames for row selection, confirmation and outside dismissal. A release over the covered session ID does not copy it. `e2e/check-mouse-background-stop.sh` matches two more frames and records one cancel POST for the selected task and one for the remaining task. |
| Bracketed paste, fragmented payload, multiline, and paste in fields | `screen.clj:11784–11820`; `dialogs.clj:567,9455`; `app_surface.clj:2867–2876` | PARTIAL: Five frames match in `term-paste-resize.tuid`, `term-fragmented-paste.tuid`, and `term-dialog-paste.tuid`. Split payload bytes and the session filter work. `keys-mouse-search.tuid` proves that bracketed paste updates the draft while Find owns typed keys. App input fields and the project rail add field still need proof. |
| Bracketed paste markers split across PTY writes | Lanterna `InputDecoder.java:215–216`; `screen.clj:11784–11789` | DIFFERENT by intent: `e2e/check-split-paste.sh` proves the reference inserts `200~Fragment201~` after its CSI timeout. The Rust decoder retains the partial CSI and inserts only `Fragment`. |
| Large text paste: collapsed placeholder, expansion, sequence and preview | `input.clj:671–728,747–782,808–828`; `screen.clj:3377` | DONE: `term-paste-sequence.tuid` and `keys-mouse-large-paste.tuid` match two numbered placeholders. `e2e/check-large-paste.sh` compares the expanded agent text and fenced display text for every POST attempt, including a literal marker, dollar sign, and backslash. `e2e/check-paste-preview.sh` matches four saved transcript frames and the copied body in each theme. |
| Empty bracketed paste: image on native clipboard; paths to staged files | `screen.clj:11784–11808`; `input.clj:425–513`; `attachment_intake.clj:18–92` | DONE for terminal admission: `e2e/check-attachment-paste.sh` matches helper order, a quoted relative PNG, an external `file://` MP4 with dimensions, and a quoted `../` PDF. A staged clipboard PNG has a random `vis-clip-<number>.png` name in both clients. Pointer opens carry the exact PNG and MP4 bytes. Person decides: this host has no Wayland, X11, or Windows clipboard session. |
| Native copy, then OSC 52 (plain, tmux dual write, screen chunks) | `input.clj:313–404` | DONE for the emitted bytes: `e2e/check-clipboard.sh` matches helper order, payload, and the exact OSC data in four PTY cases. Person decides: it does not exercise a live desktop clipboard or multiplexer configuration. |

## Terminal input, capability and resize

| Feature | Reference | Rust route |
|---|---|---|
| Raw input, private screen, cursor, resize and repaint | `screen.clj:11804`; `tty.clj:41` frame output | DONE: `terminal_restores_modes_after_quit_and_signals` checks raw PTY output and cleanup. `term-paste-resize.tuid` checks the visible small and restored frames. |
| Resize reflow, stable scroll position, fresh hit map; image replacement | `screen.clj:11673–11682,11804` | PARTIAL: `term-paste-resize.tuid` matches a draft across both sizes. Stable transcript scroll and hit targets during resize are not proved. Raw probes cover image replacement only in the renderer. |
| CSI modified keys, Kitty keyboard, Win32 mode; plain VT fallback | `screen.clj:9601–9625` | PARTIAL: `term-modified-keys.tuid` matches a Kitty printable key and CSI Ctrl-Left. Rust tests check Win32 mode bytes and AltGr decoding. Person decides: no native Win32 console on this host. |
| Terminal focus reports | `screen.clj:9606–9625` | DIFFERENT on injected reports: neither client enables focus mode. In `term-focus-reports.tuid`, the reference inserts literal I and O and Rust discards both reports. |
| Truecolor and wide glyph policy | `screen.clj:9617–9624`; Lanterna `TerminalCapabilities` | PARTIAL: Rust paints RGB and uses the reference width tables; no equivalent runtime truecolor / wide-glyph probe or OSC 66 branch. |
| Cell size and terminal size probe | `screen.clj:9717` | PARTIAL: Rust requests dimensions and measures cell size in tests. Production measurement and its effect on a graphics placement still need a reference PTY case. |
| Kitty, iTerm2, iTerm2 3.6+ Kitty preference; no Sixel selected in reference | `terminal_image.clj:25–76,401–416,499–529`; `screen.clj:2475–2672,2704–2751,2845` | PARTIAL: `e2e/check-graphics.sh` matches all native bytes for the same PNG and capability settings (5/5, including no bytes for Sixel or tmux). It uses the two graphics emitters. The Rust shell still does not place or delete graphics. |
| System colors, OSC 11/111, OSC 12/112 and mode 2031 | `screen.clj:9648–9715`; `state.clj:956–979` | DONE: `term-system-theme.tuid` matches both theme-report frames. Both clients query OSC 11, enable mode 2031, and retain emulator background and cursor defaults after the OSC-polled start. |
| DEC 2026 buffered frame updates | `tty.clj:41`; `screen.clj:11804` | DONE for text repaint: `term-system-theme.tuid` checks the draft is inside one DEC 2026 pair in each client. Image operations are not wired into the Rust shell. |
| HTML terminal option | `screen.clj:9598–9599` | PERSON DECIDES: Rust has no HTML terminal. The release owner must decide if this review surface stays. |

## CLI flags and environment

| Flags | Reference | Rust route |
|---|---|---|
| `--gateway`, `--gateway-token` | `main.clj:121–126`; `client.clj:145–154` | DONE: `default_port_scheme_and_prefix_follow_reference` and `explicit_remote_never_reads_local_token` check the target and token policy. Both terminal and CLI PTY cases use explicit gateway flags. |
| `--help`, `-h`, `help`; `--version`, `-V`, `version` | `main.clj:128–132,147–149` | DONE: `help_aliases_emit_the_reference_bytes_to_stdout` and `version_aliases_work_without_a_tty` check every alias. |
| `--check-audio` | `main.clj:80–91,134–135` | PARTIAL: Rust uses native devices. JVM provider counts are not a Rust diagnostic. Person decides: physical input and output checks need the cutover host and its audio devices. |
| `--debug`, `--verbose`, `-v` | `screen.clj:12756–12821,12885–12907,12923–12927` | PARTIAL: Rust opens `diagnostic::Log`. The log split and startup aliases need an end-to-end check. |
| `--session-id ID` | `screen.clj:9821–9822,12756–12821`; `chat.clj:1929–1948` | DONE: Full UUID and `cli-saved-prefix.tuid` match the opened session. `cli-missing-prefix.tuid` checks exit 2 and the same missing-session diagnostic. |
| `--continue`, `-c` | `screen.clj:7519–7553,9823–9828,12756–12821` | DIFFERENT by intent: line 9827 reads `:id` from a row with string keys. `cli-continue-saved.tuid` proves Rust opens the saved turn; the reference attempts a fresh create. `cli-continue.tuid` matches provider setup with no saved rows. |
| `--resume`, `-r` | `screen.clj:9829–9830,12756–12821` | DONE: `cli-resume.tuid` matches the fresh session with the picker open and the frame after Escape. |
| `--runtime` | `main.clj:34`; `screen.clj:12865–12870` | DONE: `cli-new-options` and `cli-new-env` match the replayed session request and the provider-setup frame. A flag overrides `VIS_RUNTIME`. |
| `--no-global`, `--no-project`, `--vanilla`, `--extensions` | `screen.clj:12829–12859` | DONE: `cli-new-options` checks `--vanilla`, an explicit extension list, and flag precedence in the replayed request. The unit test covers the separate source flags. The shared schema still needs the launch keys. |
| `--tools` | `screen.clj:12861–12883`; `chat.clj:1863–1877` | DONE for launch requests: `cli-new-options` checks the fresh-session body. The saved-session cases match the PATCH for the accepted and rejected replies and match the reopened session frame or exit 2 diagnostic. Replay does not check persistence in the real store. |
| Contract follow-up | `session_create_request` lacks `sources`, `extensions`, and `tools`. | Lead owns the schema change. |

| Environment | Reference | Rust route |
|---|---|---|
| `VIS_GATEWAY_URL`, `VIS_GATEWAY_TOKEN`, `VIS_TUI_LOCAL_GATEWAY` | `client.clj:32,34,145–154` | PARTIAL: `vis-tui-wire/src/target.rs` has environment target selection. The PTY clients use flags; environment-only and managed gateway paths are not proved. |
| `VIS_RUNTIME`, `VIS_SOURCES`, `VIS_EXTENSIONS`, `VIS_TOOLS` | `screen.clj:12855–12866` | DONE: `cli-new-env` matches the fresh-session body from the four variables, including an empty extension list. `cli-new-options` checks the flag values override them. |
| `VIS_HOME` | `paths.clj:84` | DONE: `vis_home_expands_only_a_complete_tilde_and_resolves_relative_paths` checks absolute and relative paths, the fallback, and home expansion. Both PTY scenarios set `VIS_HOME`. |
| `XDG_CONFIG_HOME` | `paths.clj:105–134`; `artifact_inspector.clj:934` | PARTIAL: Rust has a user-dirs parser. The download action has no PTY check with a custom XDG directory. |
| `VIS_FORCE_FULL_FRAME` | `screen.clj:6208` | DONE: The shell clears within DEC 2026 brackets when the variable is present. `terminal_restores_modes_after_quit_and_signals` checks the emitted clear on an ordinary theme repaint. |
| `VIS_LIVE_BODY_THROTTLE_MS` | `render.clj:196` | PARTIAL: The shell applies the configured quiet period and still updates the spinner. `live_body_throttle_keeps_the_spinner_fresh_and_expires` checks row-cache behavior; no streaming PTY proof yet. |
| `WT_SESSION` | `screen.clj:9604` | DONE: `terminal_restores_modes_after_quit_and_signals` uses `WT_SESSION` and checks Win32 report mode instead of Kitty report mode. |
| `TMUX`, `TERM`, `STY` | `input.clj:332–352`; `state.clj:969` | PARTIAL: `e2e/check-clipboard.sh` matches all OSC data for tmux and screen settings. The tmux-specific auto-theme branch is not separately proved. |
| `COLORFGBG`, `SSH_CONNECTION`, `SSH_TTY`, `SSH_CLIENT` | `system_theme.clj:100–101` | PARTIAL: `vis-tui-theme/src/system.rs` has the environment fallback. It is not proved through a replay with no OSC or DSR reply. |
| `WSL_DISTRO_NAME`, `WSL_INTEROP` | `external_opener.clj:178–182` | PERSON DECIDES: No WSL host is available. The WSL desktop opener has no parity proof. |
| `PATH` | `voice_recorder.clj:55`; `voice_output.clj:122` | PARTIAL: Clipboard helper lookup is proved with a controlled PATH. Voice capture and playback still need a native check. |
| Image/width variables through Lanterna | `screen.clj:9624,9717`; `terminal_image.clj:25–76` | PARTIAL: The graphics probes match protocol choices for five capability sets. The shell still lacks native placement and the Lanterna width policy probe. |

### Reproduce terminal and CLI proof

Run from `apps/vis-tui-rs`:

```sh
CARGO_BUILD_JOBS=4 nice -n 10 cargo build -p tuidiff -p vis-tui
CARGO_BUILD_JOBS=4 nice -n 10 cargo build -p vis-tui --examples
e2e/check-term-cli.sh
e2e/check-attachment-paste.sh
e2e/check-clipboard.sh
e2e/check-graphics.sh
```

The scripts print the directory with the PTY results. The graphics check compares
raw PTY bytes, not pixels. It uses the reference screen emitters and the Rust
graphics component, not the Rust chat screen. The default CLI check tests the
known `--continue` difference. Run `e2e/check-term-cli.sh term-focus-reports` to
reproduce the difference with unsolicited reports; that comparison must fail.

## Open work and proof

- Port shell action dispatch before declaring input parity. A component grid
  does not prove that the binary invokes its reducer. The remaining session,
  group, settings, app, view and extension actions do not require a change
  in the parity goal; they are unfinished implementation work.
- The release owner must decide which native terminals and multiplexers are
  in the cutover matrix, and whether HTML review is still supported. Do not
  treat an unsupported physical terminal as a passing PTY check.
- Run `CARGO_BUILD_JOBS=4 nice -n 10 cargo test --workspace` and
  `CARGO_BUILD_JOBS=4 nice -n 10 cargo clippy --workspace -- -D warnings`
  in `apps/vis-tui-rs`. The Rust tests cover modified-key decoding, abort
  routing, find navigation, drag selection, clipboard fallback, file drop,
  image admission, and command completion. No new reference PTY world is
  included in this change.
