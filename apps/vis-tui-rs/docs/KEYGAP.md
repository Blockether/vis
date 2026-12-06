# Input parity audit

This audit compares the Clojure source in `apps/vis-tui/src/com/blockether/vis/tui/`
with the Rust binary, not only its component renderers. Paths in the Rust
column start at `crates/vis-tui/src/` unless stated otherwise. The reference
revision is `ad498d85c`. A named route is not a proof of end-to-end parity.
`DIFFERENT` marks an extra Rust behavior.
`PARTIAL` means that a route exists but differs or lacks a known case.
`MISSING` means that the binary does not implement the reference action.
Use the tests for positive evidence and the open work at the end for cutover.

## Shared chords

`keymap.clj` reads `schema/keymap.json`; `input.clj:1038,1063,1141` resolves
its chords. In Rust, `composer/keymap.rs` resolves the same contract.
The table checks that a resolved action reaches a handler. The band openers
are separate from the actions within the bands.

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
| `C-x e` (extensions) | `keymap.json:62` | PARTIAL: prefix parser exists; session bindings are not loaded by the shell |

| Key | Action | Clojure contract | Rust route |
|---|---|---|---|
| `C-x h` | `toggle-help` | `keymap.json:74` | `shell/runtime.rs::open_help` |
| `C-x s n` | `new-session` | `keymap.json:80` | PARTIAL: `network.rs::Feature::CreateSession`; verify startup options and project scope |
| `C-x s s` | `show-sessions` | `keymap.json:87` | `shell/surfaces.rs::open_browser` |
| `C-x s r` | `rename-session` | `keymap.json:94` | `shell/runtime.rs::command` → `session_action` |
| `C-x s d` | `delete-session` | `keymap.json:101` | `shell/runtime.rs::command` → `session_action` |
| `C-x s a` | `archive-session` | `keymap.json:109` | `shell/runtime.rs::command` → `session_action` |
| `C-x s f` | `fork-session` | `keymap.json:116` | MISSING: no matching shell action |
| `C-x s t` | `fork-at-turn` | `keymap.json:124` | MISSING: no matching shell action |
| `C-x s m` | `session-group` | `keymap.json:132` | MISSING: no matching shell action |
| `C-x s u` | `session-metrics` | `keymap.json:140` | MISSING: no matching shell action |
| `C-x s e` | `export-session` | `keymap.json:147` | MISSING: no matching shell action |
| `C-x s i` | `import-session` | `keymap.json:155` | MISSING: no matching shell action |
| `C-x g n` | `group-new` | `keymap.json:162` | MISSING: no matching shell action |
| `C-x g r` | `group-rename` | `keymap.json:170` | MISSING: no matching shell action |
| `C-x g c` | `group-recolour` | `keymap.json:178` | MISSING: no matching shell action |
| `C-x g s` | `group-settings` | `keymap.json:186` | `shell/runtime.rs::command` → scoped settings |
| `C-x g a` | `group-archive` | `keymap.json:194` | MISSING: no matching shell action |
| `C-x g d` | `group-delete` | `keymap.json:202` | MISSING: no matching shell action |
| `C-x m m` | `cycle-model` | `keymap.json:210` | MISSING: no matching shell action |
| `C-x m c` | `pick-model` | `keymap.json:217` | `network.rs::Feature::Models` |
| `C-x m r` | `pick-reasoning` | `keymap.json:224` | MISSING: no matching shell action |
| `C-x m f` | `cycle-codex-speed` | `keymap.json:231` | MISSING: no matching shell action |
| `C-x m l` | `cycle-verbosity` | `keymap.json:240` | MISSING: no matching shell action |
| `C-x m t` | `toggle-thinking-summary` | `keymap.json:247` | MISSING: no matching shell action |
| `C-x m p` | `providers` | `keymap.json:254` | `shell/runtime.rs::command` → settings |
| `C-x b f` | `search-open` | `keymap.json:261` | `shell/runtime.rs::find_input` |
| `C-x b j` | `recenter` | `keymap.json:268` | `TranscriptMsg::Latest` |
| `C-x b z` | `toggle-detail-labels` | `keymap.json:275` | MISSING: no matching shell action |
| `C-x b Z` | `toggle-zen-mode` | `keymap.json:283` | `shell/runtime.rs::command` |
| `C-x b p` | `live-panel` | `keymap.json:291` | PARTIAL: `shell/runtime.rs::command` toggles panel; no full keyboard routing |
| `C-x b o` | `session-apps` | `keymap.json:299` | MISSING: no matching shell action |
| `C-x b w` | `switch-project` | `keymap.json:307` | `shell/runtime.rs::command` → `navigator_input` |
| `C-x b a` | `toggle-agent-dock` | `keymap.json:314` | `agent_team::update` |
| `C-x b l` | `toggle-agent-timeline` | `keymap.json:321` | `agent_team::update` |
| `C-x b b` | `background-tasks` | `keymap.json:328` | `shell/surfaces.rs::open_background` |
| `C-x b s` | `background-stop-all` | `keymap.json:336` | `shell/surfaces.rs::open_background` |
| `C-x a a` | `pick-file` | `keymap.json:344` | MISSING: no matching shell action |
| `C-x a i` | `focus-attachments` | `keymap.json:351` | `composer.rs::prefix_key` focuses the staged attachment list |
| `C-x a v` | `view-images` | `keymap.json:358` | PARTIAL: opens the inspector, not the image viewer |
| `C-x a o` | `open-newest-image` | `keymap.json:367` | PARTIAL: opens the inspector, not the newest image |
| `C-x a p` | `play-recording` | `keymap.json:376` | `voice::recording_input` |
| `C-x v v` | `toggle-voice-recording` | `keymap.json:385` | `main.rs` → `App::voice_action` |
| `C-x v c` | `toggle-voice-conversation` | `keymap.json:392` | `main.rs` → `App::voice_action` |
| `C-x q s` | `queue-send-all-now` | `keymap.json:400` | MISSING: `QueueMsg::SendNow` exists but `C-x q s` does not dispatch it |
| `C-x q e` | `queue-edit` | `keymap.json:408` | MISSING: `C-x q e` does not enter queue focus; numbered chords route separately |
| `C-x t t` | `agent-team` | `keymap.json:416` | PARTIAL: opens the timeline rather than the team inspector |
| `C-x t b` | `agent-parent` | `keymap.json:425` | `agent_team/model.rs::breadcrumb` |

## Palette and slash commands

Local slash aliases use the palette IDs below except `export-session` and
`import-session` (`screen.clj:1614–1632`). Agent entries are added separately
for the palette (`screen.clj:1598–1612`). The Rust palette uses a separate
list in `shell/palette.rs`; adding a row there does not add a dispatcher.

| Palette ID | Reference | Rust route | Local slash route |
|---|---|---|---|
| `show-sessions` | `dialogs.clj:9711` | `shell/surfaces.rs::open_browser` | MISSING: `/show-sessions` local route |
| `new-session` | `dialogs.clj:9712` | PARTIAL: `network.rs::Feature::CreateSession`; verify startup options and project scope | MISSING: `/new-session` local route |
| `rename-session` | `dialogs.clj:9713` | `shell/runtime.rs::command` → `session_action` | MISSING: `/rename-session` local route |
| `fork-session` | `dialogs.clj:9719` | MISSING: no matching shell action | MISSING: `/fork-session` local route |
| `fork-at-turn` | `dialogs.clj:9724` | MISSING: no matching shell action | MISSING: `/fork-at-turn` local route |
| `session-metrics` | `dialogs.clj:9729` | MISSING: no matching shell action | MISSING: `/session-metrics` local route |
| `export-session` | `dialogs.clj:9733` | MISSING: no matching shell action | Not a local alias |
| `import-session` | `dialogs.clj:9738` | MISSING: no matching shell action | Not a local alias |
| `archive-session` | `dialogs.clj:9742` | `shell/runtime.rs::command` → `session_action` | MISSING: `/archive-session` local route |
| `delete-session` | `dialogs.clj:9746` | `shell/runtime.rs::command` → `session_action` | MISSING: `/delete-session` local route |
| `close-tab` | `dialogs.clj:9750` | `Message::ClosedSession` | MISSING: `/close-tab` local route |
| `group-new` | `dialogs.clj:9754` | MISSING: no matching shell action | MISSING: `/group-new` local route |
| `group-rename` | `dialogs.clj:9758` | MISSING: no matching shell action | MISSING: `/group-rename` local route |
| `group-recolour` | `dialogs.clj:9762` | MISSING: no matching shell action | MISSING: `/group-recolour` local route |
| `group-archive` | `dialogs.clj:9766` | MISSING: no matching shell action | MISSING: `/group-archive` local route |
| `group-delete` | `dialogs.clj:9770` | MISSING: no matching shell action | MISSING: `/group-delete` local route |
| `search-open` | `dialogs.clj:9774` | `shell/runtime.rs::find_input` | MISSING: `/search-open` local route |
| `pick-file` | `dialogs.clj:9778` | MISSING: no matching shell action | MISSING: `/pick-file` local route |
| `toggle-voice-recording` | `dialogs.clj:9782` | `main.rs` → `App::voice_action` | MISSING: `/toggle-voice-recording` local route |
| `toggle-thinking-summary` | `dialogs.clj:9788` | MISSING: no matching shell action | MISSING: `/toggle-thinking-summary` local route |
| `toggle-all-details` | `dialogs.clj:9793` | MISSING: no matching shell action | MISSING: `/toggle-all-details` local route |
| `toggle-detail-labels` | `dialogs.clj:9797` | MISSING: no matching shell action | MISSING: `/toggle-detail-labels` local route |
| `settings` | `dialogs.clj:9801` | `shell/palette.rs` maps to `open-settings` | MISSING: `/settings` local route |
| `session-settings` | `dialogs.clj:9802` | `shell/runtime.rs::command` → scoped settings | MISSING: `/session-settings` local route |
| `group-settings` | `dialogs.clj:9806` | `shell/runtime.rs::command` → scoped settings | MISSING: `/group-settings` local route |
| `project-settings` | `dialogs.clj:9810` | `shell/runtime.rs::command` → scoped settings | MISSING: `/project-settings` local route |
| `providers` | `dialogs.clj:9814` | `shell/runtime.rs::command` → settings | MISSING: `/providers` local route |
| `mcp` | `dialogs.clj:9818` | `shell/runtime.rs::command` → settings with MCP focus | MISSING: `/mcp` local route |
| `automations` | `dialogs.clj:9819` | MISSING: no matching shell action | MISSING: `/automations` local route |
| `toggle-help` | `dialogs.clj:9823` | `shell/runtime.rs::open_help` | MISSING: `/toggle-help` local route |
| `agent-team` | `screen.clj:1603` | PARTIAL: opens the timeline rather than the team inspector | Not a local alias |
| `agent-parent` | `screen.clj:1609` | `agent_team/model.rs::breadcrumb` | Not a local alias |

| Slash source or rule | Reference | Rust route |
|---|---|---|
| Session extension and built-in commands from the gateway (names vary by session). | `client.clj:653`; `screen.clj:1453–1596` | PARTIAL: Rust reads the session catalog and completes gateway names; catalog reload and local fallback are not proved. |
| Top-level and nested local manifest commands; omit unavailable, hidden and non-leaf entries. | `screen.clj:1386–1446` | MISSING: TUI-local manifest fallback and local metadata merge. Do not copy extension names into the binary. |
| `/workspace`, `/workspace list`; do not intercept `/workspace new`. | `screen.clj:1638–1657` | MISSING: exact-path navigator intent. |
| Missing argument prompt, for example `/goal` and `/session-title`; pass explicit arguments to the engine. | `screen.clj:1659–1671` | MISSING: local missing-argument prompt. |
| Slash filter, PgUp/PgDn, Enter complete and run, Tab completes. | `screen.clj:11579–11610`; `command_suggest.clj:79–89` | `composer/suggest.rs` filters the wire catalog. `composer.rs` handles page movement and completion. `state/session.rs::is_command` handles nested paths. |

## Sidebar

Reference dispatcher: `screen.clj:9310`, `projects.clj:1798`.
Rust sidebar key resolution is in `navigator/reducer.rs::key`. A reducer
intent requires a live consumer. The table gives the component route where
one exists; it does not assert that every mutation runs.

| Key | Action | Reference | Rust route |
|---|---|---|---|
| `Enter` | `open` | `keymap.clj:495` | `navigator/reducer.rs::activate` |
| `n` | `new-session` | `keymap.clj:496` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `y` | `copy-session-id` | `keymap.clj:497` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `G` | `new-group` | `keymap.clj:498` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `a` | `add-project` | `keymap.clj:499` | `navigator/reducer.rs::open_folder` |
| `p` | `use-project` | `keymap.clj:500` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `F` | `change-folder` | `keymap.clj:501` | `navigator/reducer.rs::open_folder` |
| `s` | `settings` | `keymap.clj:502` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `Space` | `select` | `keymap.clj:503` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `m` | `move` | `keymap.clj:504` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `u` | `ungroup` | `keymap.clj:505` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
| `d` | `details` | `keymap.clj:506` | PARTIAL: `navigator/reducer.rs::key` → `act_char` / row menu; run the applicable row and gateway cases |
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
| `r` | `refresh` | `keymap.clj:521` | `navigator/reducer.rs::refresh_with_windows` |
| `C-h / ?` | `help` | `keymap.clj:522` | `navigator/reducer.rs::help` |
| `Esc · Tab` | `back` | `keymap.clj:523` | `navigator/reducer.rs::key` blurs the rail |
| `C-o` | `areas` | `keymap.clj:524` | `shell.rs::update` cycles visible regions |
| `C-x b w` | `hide` | `keymap.clj:525` | `shell/runtime.rs::command` → `navigator_input` |
| `↑ ↓ · C-p C-n` | `rows` | `keymap.clj:526` | `navigator/reducer.rs::move_cursor` |
| `← →` | `fold` | `keymap.clj:527` | `navigator/reducer.rs::fold` |
| `PgUp PgDn · Home End` | `jump` | `keymap.clj:528` | `navigator/reducer.rs::key` |

## Other keyboard input

The active surface owns input before the composer. The structural keys below
resolve outside the shared verb registry.

| Keys or input | Reference | Rust route |
|---|---|---|
| `C-x p`, `C-x C-p`, `M-x` | `input.clj:586,1063` | `composer/keymap.rs` → `shell/runtime.rs::open_palette` |
| `C-x Tab` / reverse Tab | `input.clj:1063` | `shell/runtime.rs::command` → `TranscriptMsg::SetAll` |
| `C-x s Backspace/Delete` | `input.clj:1038` | `composer/keymap.rs` → `session_action` |
| `C-x q 1`–`9`, `C-x t 1`–`9` | `input.clj:1038` | PARTIAL: `shell/compose.rs` edits queue row; verify marking and ordering. `shell/surfaces.rs::open_agent` opens team row. |
| Extension chords, subgroups, case, collisions and reserved keys | `keymap.clj:1–489`; `input.clj:1038`; `screen.clj:10854–11504` | MISSING: `composer/keymap.rs` can represent bindings, but shell neither fetches them nor handles `Action::Run` or `Action::Command`. |
| `C-c`: clear draft, or exit if empty | `input.clj:1141` | `composer.rs::input` → quit or edit |
| `C-g` / Esc: cancel active mode; otherwise clear draft or interrupt | `input.clj:78,1141`; `screen.clj:11686–11708` | `terminal.rs::normalize_abort` → current owner; `composer.rs` for draft/turn |
| `C-o`: cycle visible areas | `screen.clj:11702–11709` | `shell.rs::update` |
| `C-l`, `M->`, `C-End`; `M-<`; PgUp/PgDn, `M-v`/`C-v` | `input.clj:1141` | `composer.rs` → `shell/runtime.rs::command` for transcript recenter, endpoints and viewport-relative paging |
| `C-a/e/b/f/p/n/k/u/w/d/t`, `M-b/f` and Option-arrows | `input.clj:1141`; Lanterna `TextEditKeymap` | `composer/editor.rs`, `terminal/input.rs`; physical Option sequences still need a terminal test |
| Enter; Shift/Alt+Enter; Backspace/Delete; arrows; Home/End; history Up/Down | `input.clj:1141` | `composer.rs` and `composer/editor.rs` |
| Alt+Shift+Up/Down: session navigator | `input.clj:1141` | `composer.rs::key_event` → `show-sessions` → `shell/surfaces.rs::open_browser` |
| Tab/reverse Tab: suggestions or contextual focus | `screen.clj:10854–11504`; `human_input.clj:556` | PARTIAL: `composer.rs` owns slash completion; contextual focus depends on the active surface. |
| Attachment focus: arrows, Tab/reverse Tab, Enter, Delete/Backspace, Esc | `screen.clj:11628–11637` | PARTIAL: `composer.rs` has focus navigation and deletion; the shell drops `InspectAttachment` from Enter. |
| Find: Enter / `C-n`, `C-p`, `M-c`, Backspace, text, paste, Esc | `screen.clj:11545–11570` | `shell/runtime.rs::find_input`; `find_owns_emacs_keys_and_clears_on_abort` |
| F3: live controls; F4: transcript map | `screen.clj:11720–11743` | MISSING: global routes. `apps/update.rs` can toggle its own app map; that is not the transcript map. |
| Queue focus: arrows, Shift+arrows or `K/J`, Enter, Backspace/Delete, Esc, Space, `s/l/u` | `input.clj:1141`; `screen.clj:10854–11504` | PARTIAL: `composer/queue.rs` and state queue reducers do not prove shell focus and mutation parity. |
| Ask: Esc, Enter, C-Enter/M-Enter/C-s, Tab/reverse Tab, arrows, Home/End, page keys, Backspace/Delete | `human_input.clj:556` | PARTIAL: `live_views/form.rs` has input logic; whole-form priority and submit/cancel need PTY coverage. |
| Viewer and board: arrows, Tab, Enter, Esc; log search: Enter/Esc and page keys; stop note owns text | `screen.clj:1187,1302,3285,11714–11738` | PARTIAL: live components and mouse routes in `shell/surfaces.rs`; no full keyboard dispatch. |
| App map: h/j/k/l, arrows, +/=/-, 0/Home, r/End, Tab/reverse Tab, Enter, F4/Esc | `app_surface.clj:1022` | PARTIAL: `apps/update.rs` has map key routes; production app focus is not proved. |
| App log: arrows, Home/End, f, Enter, Esc | `app_log.clj:146` | PARTIAL: `apps/log.rs::key`; production app focus is not proved. |
| App/menu commands and node options: app chords, arrows, Home/End, Tab/reverse Tab, Enter, Esc | `app_surface.clj:1293` | PARTIAL: `apps/update.rs`; production dispatch is not proved. |
| Background: arrows, x, Enter, Esc, `C-x b b/s` | `background_popover.clj:125` | `shell/surfaces.rs::background_event` → background reducer |
| Confirm: y/n, arrows, Tab, Enter, Esc | `dialogs.clj:3234` | `dialogs/generic.rs` and `shell/runtime.rs::overlay_input` |
| Settings: F1, arrows, page keys, Home/End, Enter, Backspace and text | `dialogs.clj:6553` | `settings/dialog.rs`, `shell/runtime.rs::overlay_input` and settings field dialogs |
| Navigator and picker: arrows, page keys, Enter, Esc, Backspace; scope and direct row keys | `dialogs.clj:2249,8771` | PARTIAL: `navigator/browser.rs`, `dialogs/picker.rs`, and `shell/runtime.rs::overlay_input`; compare direct row keys and scopes in the binary. |
| Transient band: declared item key, arrows/Enter when provided, Esc/C-g | `input.clj:1063`; `dialogs.clj:3234` | `dialogs/transient.rs`; shell prefix dispatch is separate in `composer/keymap.rs` |

## Mouse and clipboard

| Input or target | Reference | Rust route |
|---|---|---|
| Move / hover / leave | `screen.clj:9857,10536` | PARTIAL: `shell.rs` and `dialogs` hit maps; not every hover state has a live route. |
| Wheel: transcript, overlays, live pane, dock; preserve axis and modifiers; momentum | `screen.clj:9857,10536,11744–11760` | PARTIAL: `shell/runtime.rs::transcript_mouse`, `shell/surfaces.rs`, and dialog input. No reference momentum or axis-aware coalescer. |
| Scrollbar track press, thumb drag with grip offset | `screen.clj:10536` | PARTIAL: The shell preserves the grip on the reference one-cell thumb. `transcript_mouse_copies_a_drag_but_not_one_cell` checks the drag math. A PTY track and thumb case is still necessary. |
| Transcript click, double-click, drag, edge auto-scroll and release | `screen.clj:10009,10288,10536` | PARTIAL: The shell keeps drag ownership, counts clicks within 500 ms, and uses the reference edge speed. `transcript_mouse_copies_a_drag_but_not_one_cell` checks the effects. Double-click selects one painted row, not the full wrapped line. |
| Link, image, file, table and artifact | `screen.clj:10009,10288` | PARTIAL: `TranscriptMsg::Activate` → `OpenTarget` for links/paths; not all media and table targets are wired. |
| Tabs, copy ID, fork, help/tasks/search, limits/model/reasoning/thinking, latest | `screen.clj:10009,10288` | PARTIAL: `shell/runtime.rs::click`; some hit actions (for example reasoning and thinking) emit unhandled verbs. |
| Attachment remove/inspect, queue send/send-all/edit, toast close/next/link, agent toggle/timeline/open | `screen.clj:10009,10288` | PARTIAL: `shell/runtime.rs::click` and `shell/surfaces.rs`; queue click routes and exact attachment targeting need work. |
| Activity disclosure, copy, page/search and preview controls | `screen.clj:10009,10288` | PARTIAL: `TranscriptMsg::Activate` handles some targets; no complete live hit inventory. |
| Live pane, apps, Ask, pan/zoom and controls | `screen.clj:10536,11711–11718`; `human_input.clj:556` | PARTIAL: `shell/surfaces.rs::live_click` and app components; no complete production route. |
| Sidebar focus, fold, select, scroll and row actions | `screen.clj:9310,10288` | `navigator/reducer.rs::hit` → navigator effects |
| Modal click, wheel, range, scroll, drag or close | `dialogs.clj:567,2249,6553,8771` | PARTIAL: `shell/runtime.rs::overlay_input` and `dialogs` pointer reducer; no complete range/drag coverage. |
| Background task rows and stop-all | `background_popover.clj:125`; `screen.clj:9857` | PARTIAL: `shell/surfaces.rs::background_event`; outside input and release-only fallback not proved. |
| Bracketed paste, fragmented bytes, multiline, and paste in fields | `screen.clj:11762–11803`; `dialogs.clj:567`; `input.clj:1000` | PARTIAL: `term-paste-resize.tuid` matches a composer paste; `paste_is_not_a_source_of_theme_reports_or_keys` checks input isolation. Multiline and dialog field PTY cases are still necessary. |
| Large text paste: collapsed placeholder, expansion, sequence and preview | `input.clj:671,747,808,828`; `screen.clj:3377` | `composer/paste.rs` and `shell/compose.rs` preserve the numbered text ledger in the draft; `state/session.rs` expands on submit. |
| Empty bracketed paste: image on native clipboard; paths to staged files | `screen.clj:11762–11803`; `terminal_image.clj:572,598`; `input.clj:300` | PARTIAL: `shell/compose.rs::PasteIntake` stages PNG and checks dropped files against gateway capabilities. Clipboard images, video, OS helper order and root resolution need native tests. |
| Native copy, then OSC 52 (plain, tmux dual write, screen chunks) | `input.clj:313–404` | PARTIAL: Native copy tries reference helpers in order, then uses OSC 52 with a limit warning. `osc52_tmux_uses_both_paths_and_screen_chunks` checks the framing. Native desktop helper behavior is not proved. |

## Terminal input, capability and resize

| Feature | Reference | Rust route |
|---|---|---|
| Raw input, private screen, cursor, resize and repaint | `screen.clj:11804`; `tty.clj:41` frame output | DONE: `terminal_restores_modes_after_quit_and_signals` checks raw PTY output and cleanup. `term-paste-resize.tuid` checks the visible small and restored frames. |
| Resize reflow, stable scroll position, fresh hit map; image replacement | `screen.clj:11804`; `screen.clj:11673–11682` | PARTIAL: `term-paste-resize.tuid` checks a draft across both sizes. Stable transcript scroll, hit targets, and graphics replacement are not proved. |
| CSI modified keys, Kitty keyboard, Win32 mode; plain VT fallback | `screen.clj:9601–9625` | PARTIAL: `terminal_restores_modes_after_quit_and_signals` checks hardware-leaf mode bytes for Kitty and Windows Terminal. `decodes_shifted_csi_u_and_win32_altgr_as_the_reference` checks the decoding. Modified-key behavior on a native Win32 console is not proved. |
| Terminal focus reports | `screen.clj:9606–9625` does not request them | DONE: The shell sends no focus mode request, and the Unix parser discards CSI focus reports. `terminal_restores_modes_after_quit_and_signals` checks the raw mode output. |
| Truecolor and wide glyph policy | `screen.clj:9617–9624`; Lanterna `TerminalCapabilities` | PARTIAL: Rust paints RGB and uses the reference width tables; no equivalent runtime truecolor / wide-glyph probe or OSC 66 branch. |
| Cell size and terminal size probe | `screen.clj:9717` | DONE: The shell requests text and pixel dimensions on start and resize. `terminal_restores_modes_after_quit_and_signals` checks probe bytes; `cell_reports_prefer_direct_measurements_and_pair_fallback_in_any_order` checks the size math. |
| Kitty, iTerm2, iTerm2 3.6+ Kitty preference; no Sixel selected in reference | `terminal_image.clj:25–76` | PARTIAL: `media/terminal_image.rs` selects protocols and produces escapes in isolation. Shell graphics display and cleanup are not wired. |
| System colors, OSC 11/111, OSC 12/112 and mode 2031 | `screen.clj:9682`; `state.clj:961` | `terminal.rs` and `terminal/input.rs` handle OSC and mode reports; `vis-tui-theme` supplies OS fallback. |
| DEC 2026 buffered frame updates | `tty.clj:41`; `screen.clj:11804` | PARTIAL: `terminal_restores_modes_after_quit_and_signals` checks frame brackets. Native image operations are not part of frame output. |
| HTML terminal option | `screen.clj:9598–9599` | MISSING: Native Rust has no HTML terminal. Release owner must decide if this review surface stays. |

## CLI flags and environment

| Flags | Reference | Rust route |
|---|---|---|
| `--gateway`, `--gateway-token` | `main.clj:121–126`; `client.clj:145–154` | DONE: `default_port_scheme_and_prefix_follow_reference` and `explicit_remote_never_reads_local_token` check the target and token policy. Both terminal and CLI PTY cases use explicit gateway flags. |
| `--help`, `-h`, `help`; `--version`, `-V`, `version` | `main.clj:128–132,147–149` | DONE: `help_aliases_emit_the_reference_bytes_to_stdout` and `version_aliases_work_without_a_tty` check every alias. |
| `--check-audio` | `main.clj:80–91,134–135` | PARTIAL: `voice::check` uses native Rust devices; JVM provider counts are not a Rust diagnostic. |
| `--debug`, `--verbose`, `-v` | `screen.clj:12756–12821,12923–12927` | `main.rs` opens `diagnostic::Log` |
| `--session-id ID` | `screen.clj:9821–9822,12756–12821` | PARTIAL: `term-paste-resize.tuid` opens a full UUID. The Rust client also resolves prefixes and prints the missing-session panel. Prefix and error PTY cases are still necessary. |
| `--continue`, `-c` | `screen.clj:9823–9828,12756–12821` | PARTIAL: `cli-continue.tuid` matches provider setup when no sessions exist. `continue_skips_untitled_shells_and_keeps_real_turns` checks selection. A replay with saved rows and a successful fresh create is still necessary. |
| `--resume`, `-r` | `screen.clj:9829–9830,12756–12821` | PARTIAL: The shell opens the picker after a fresh session binds. The empty replay has no providers and cannot prove a successful start with the picker open. |
| `--runtime` | `main.clj:34`; `screen.clj:12865–12870` | DONE: `flags_precede_env_and_saved_tools_require_the_flag` checks flags and environment. `session_create_body_matches_reference_launch_keys` checks the runtime key in a new-session request. |
| `--no-global`, `--no-project`, `--vanilla`, `--extensions` | `screen.clj:12829–12859` | DONE: `flags_precede_env_and_saved_tools_require_the_flag` and `session_create_body_matches_reference_launch_keys` check the filters and request keys. The raw adapter uses keys that the gateway accepts but the shared contract does not yet list. |
| `--tools` | `screen.clj:12861–12883`; `chat.clj:1863–1877` | PARTIAL: `flags_precede_env_and_saved_tools_require_the_flag` and `session_create_body_matches_reference_launch_keys` check the split. The saved-session PATCH is wired once, but its effect on a saved session is not proved. |
| Contract follow-up | `session_create_request` lacks `sources`, `extensions`, and `tools`. | Lead owns the schema change. |

| Environment | Reference | Rust route |
|---|---|---|
| `VIS_GATEWAY_URL`, `VIS_GATEWAY_TOKEN`, `VIS_TUI_LOCAL_GATEWAY` | `client.clj:32,34,145–154` | `vis-tui-wire/src/target.rs` |
| `VIS_RUNTIME`, `VIS_SOURCES`, `VIS_EXTENSIONS`, `VIS_TOOLS` | `screen.clj:12855–12866` | DONE: `flags_precede_env_and_saved_tools_require_the_flag` checks precedence. `session_create_body_matches_reference_launch_keys` checks the wire names and empty-list semantics for new sessions. |
| `VIS_HOME` | `paths.clj:84` | DONE: `vis_home_expands_only_a_complete_tilde_and_resolves_relative_paths` checks absolute and relative paths, the fallback, and home expansion. Both PTY scenarios set `VIS_HOME`. |
| `XDG_CONFIG_HOME` | `paths.clj:118` | PARTIAL: platform downloads resolution needs a matching custom XDG config test. |
| `VIS_FORCE_FULL_FRAME` | `screen.clj:6208` | DONE: The shell clears within DEC 2026 brackets when the variable is present. `terminal_restores_modes_after_quit_and_signals` checks the emitted clear on an ordinary theme repaint. |
| `VIS_LIVE_BODY_THROTTLE_MS` | `render.clj:196` | PARTIAL: The shell applies the configured quiet period and still updates the spinner. `live_body_throttle_keeps_the_spinner_fresh_and_expires` checks row-cache behavior; no streaming PTY proof yet. |
| `WT_SESSION` | `screen.clj:9604` | DONE: `terminal_restores_modes_after_quit_and_signals` uses `WT_SESSION` and checks Win32 report mode instead of Kitty report mode. |
| `TMUX`, `TERM`, `STY` | `input.clj:332–338`; `state.clj:969` | `composer/clipboard.rs` and `terminal.rs` |
| `COLORFGBG`, `SSH_CONNECTION`, `SSH_TTY`, `SSH_CLIENT` | `system_theme.clj:100–101` | `vis-tui-theme/src/system.rs` |
| `WSL_DISTRO_NAME`, `WSL_INTEROP` | `external_opener.clj:178–182` | PARTIAL: no WSL desktop opener parity proof. |
| `PATH` | `voice_recorder.clj:55`; `voice_output.clj:122` | `voice/recorder.rs` and voice native output |
| Image/width variables through Lanterna | `screen.clj:9624`; `terminal_image.clj:25–76` | PARTIAL: The shell now queries and uses cell dimensions. `terminal_restores_modes_after_quit_and_signals` checks the probe bytes. Terminal image protocol and width decisions are not proved in production. |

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
