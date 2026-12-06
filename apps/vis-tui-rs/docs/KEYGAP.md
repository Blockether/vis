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
| `C-x e` (extensions) | `keymap.json:62` | PARTIAL: the shell loads session bindings; test the extension band with a recorded session |

| Key | Action | Clojure contract | Rust route |
|---|---|---|---|
| `C-x h` | `toggle-help` | `keymap.json:74` | `shell/runtime.rs::open_help` |
| `C-x s n` | `new-session` | `keymap.json:80` | PARTIAL: carries launch options and the active project or group; requires a creation replay |
| `C-x s s` | `show-sessions` | `keymap.json:87` | `shell/surfaces.rs::open_browser` |
| `C-x s r` | `rename-session` | `keymap.json:94` | `shell/runtime.rs::command` → `session_action` |
| `C-x s d` | `delete-session` | `keymap.json:101` | `shell/runtime.rs::command` → `session_action` |
| `C-x s a` | `archive-session` | `keymap.json:109` | `shell/runtime.rs::command` → `session_action` |
| `C-x s f` | `fork-session` | `keymap.json:116` | MISSING: no matching shell action |
| `C-x s t` | `fork-at-turn` | `keymap.json:124` | MISSING: no matching shell action |
| `C-x s m` | `session-group` | `keymap.json:132` | PARTIAL: fetches groups for the current project and opens a single-session move picker; commit proof is open |
| `C-x s u` | `session-metrics` | `keymap.json:140` | PARTIAL: uses the sidebar metrics route and queries the current session; compare metric rows |
| `C-x s e` | `export-session` | `keymap.json:147` | MISSING: no matching shell action |
| `C-x s i` | `import-session` | `keymap.json:155` | MISSING: no matching shell action |
| `C-x g n` | `group-new` | `keymap.json:162` | MISSING: no matching shell action |
| `C-x g r` | `group-rename` | `keymap.json:170` | MISSING: no matching shell action |
| `C-x g c` | `group-recolour` | `keymap.json:178` | MISSING: no matching shell action |
| `C-x g s` | `group-settings` | `keymap.json:186` | `shell/runtime.rs::command` → scoped settings |
| `C-x g a` | `group-archive` | `keymap.json:194` | MISSING: no matching shell action |
| `C-x g d` | `group-delete` | `keymap.json:202` | MISSING: no matching shell action |
| `C-x m m` | `cycle-model` | `keymap.json:210` | PARTIAL: reads the session route and cycles its configured models; requires a provider replay |
| `C-x m c` | `pick-model` | `keymap.json:217` | `network.rs::Feature::Models` |
| `C-x m r` | `pick-reasoning` | `keymap.json:224` | PARTIAL: cycles simplified levels or opens the detailed choices; requires a provider replay |
| `C-x m f` | `cycle-codex-speed` | `keymap.json:231` | PARTIAL: writes speed at session scope for Codex; requires a provider replay |
| `C-x m l` | `cycle-verbosity` | `keymap.json:240` | PARTIAL: writes verbosity at session scope only when the model supports it; requires a provider replay |
| `C-x m t` | `toggle-thinking-summary` | `keymap.json:247` | PARTIAL: writes the session setting only when the model supports it; requires a provider replay |
| `C-x m p` | `providers` | `keymap.json:254` | `shell/runtime.rs::command` → settings |
| `C-x b f` | `search-open` | `keymap.json:261` | DONE: `keys-slash/chord-find` |
| `C-x b j` | `recenter` | `keymap.json:268` | `TranscriptMsg::Latest` |
| `C-x b z` | `toggle-detail-labels` | `keymap.json:275` | PARTIAL: `keys-shared-chords/disclosure-labels`, `label-cancel` and `label-selected` in both themes; live cards and notice frames still open |
| `C-x b Z` | `toggle-zen-mode` | `keymap.json:283` | `shell/runtime.rs::command` |
| `C-x b p` | `live-panel` | `keymap.json:291` | PARTIAL: guard and toggle implemented; keygap4 owns panel input and app routing |
| `C-x b o` | `session-apps` | `keymap.json:299` | PARTIAL: keygap4 routes `session-apps`; compare the picker and its placements after integration |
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
| `C-x t t` | `agent-team` | `keymap.json:416` | PARTIAL: `keys-shared-chords/team-inspector` in both themes; child selection and refresh need a populated team |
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
| `export-session` | `dialogs.clj:9733` | DONE: `keys-palette-saved-transfer` checks the ATIF file bytes and the notice. `keys-palette-fork-transfer` checks the format picker. | Not a local alias |
| `import-session` | `dialogs.clj:9738` | PARTIAL: `keys-palette-fork-transfer/palette-import` matches the prompt. Live import needs a fixture with an installed session runtime. | Not a local alias |
| `archive-session` | `dialogs.clj:9742` | `shell/runtime.rs::command` → `session_action` | PARTIAL: `/archive-session` routes locally; no matching PTY proof |
| `delete-session` | `dialogs.clj:9746` | PARTIAL: `keys-palette-session/palette-delete` matches the confirmation; test a saved deletion. | PARTIAL: `slash-delete` matches the confirmation; test a saved deletion. |
| `close-tab` | `dialogs.clj:9750` | DIFFERENT by intent: reference defect `screen.clj:11041–11229` (no `run-command!` case). Rust closes the tab. | `keys-palette-close-tab` checks that the original saved tab is active after closing the fork. |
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

Run `e2e/check-sidebar.sh groups star` to replay the saved writes. The group
scenario uses separate recordings from the same fixture because the clients
make different conditional reads between writes. It compares all terminal cells.

Run `e2e/check-sidebar.sh inspection` to check metrics and scoped settings.
The settings dialogs keep the rail visible. The metrics dialog opens without
activating the session. `e2e/check-sidebar.sh project` uses the scoped model
footer from `41b5ced6b` and the replay gates from `5cce185e5`. The recordings
use the same IDs for the two newly created sessions.
`e2e/check-sidebar.sh lifecycle` checks session rename, archive, show,
restore, and delete. The recordings include the saved session updates.
`e2e/check-sidebar.sh panel` uses the live-canvas world from `cdbc91e91`
and the shared side-panel code from `tuirs/keygap5` (`7db455854`).
`e2e/check-sidebar.sh export` uses the shared transfer worker and capture
scripts from `01e2ed3ff` and `73577cbd5`. Both clients get the same saved
ATIF bytes from the gateway.
`e2e/check-sidebar.sh import` uses the replay gates from `5cce185e5`.
The recordings keep the import response and the saved project page. Both
clients use the same session ID and file bytes. The reference also asks
for a shorter page after the import. The three saved rows fit both pages.
`e2e/check-sidebar-live.sh` starts a new gateway for each client. Run it
with `cascade` or `move-failure` and `dark` or `light`. The fixture keeps
the saved row dates the same. The move failure check closes one selected
session after the picker opens and checks the warning and the saved move.

| Key | Action | Reference | Rust route |
|---|---|---|---|
| `Enter` | `open` | `keymap.clj:495` | `navigator/reducer.rs::activate` |
| `n` | `new-session` | `keymap.clj:496` | DONE: `keys-sidebar-project/new-in-group` and `keys-sidebar-new-project/new-in-project` compare creation in the selected group and project in both themes |
| `y` | `copy-session-id` | `keymap.clj:497` | DONE: `copy_on_the_focused_saved_row_uses_the_marked_session_id`; copies the marked ID without a visible notice |
| `G` | `new-group` | `keymap.clj:498` | DONE: `keys-sidebar-actions/new-group` and `group-colour`; a saved group appears after refresh in both themes |
| `a` | `add-project` | `keymap.clj:499` | `navigator/reducer.rs::open_folder` |
| `p` | `use-project` | `keymap.clj:500` | DONE: `keys-sidebar-project` opens the retained view, the first saved session in another project, and a new session in an empty project in both themes |
| `F` | `change-folder` | `keymap.clj:501` | `navigator/reducer.rs::open_folder` |
| `s` | `settings` | `keymap.clj:502` | DONE: `keys-sidebar-inspection` compares project, group, and session settings in both themes |
| `Space` | `select` | `keymap.clj:503` | DONE: `keys-sidebar-rows/selected-project` and `selected-session` in both themes |
| `m` | `move` | `keymap.clj:504` | DONE: `keys-sidebar-groups` checks an existing target; `keys-sidebar-cascade` creates a target; `keys-sidebar-move-failure` checks a partial failure in both themes |
| `u` | `ungroup` | `keymap.clj:505` | DONE: `keys-sidebar-groups/ungrouped` moves the row back to Sessions and keeps it focused in both themes |
| `d` | `details` | `keymap.clj:506` | DONE: `keys-sidebar-inspection/metrics` and `metrics-end` compare the list and scroll result in both themes |
| `e` | `export` | `keymap.clj:507` | DONE: `keys-sidebar-export` compares the picker, notice, and ATIF file bytes in both themes |
| `i` | `import` | `keymap.clj:508` | DONE: `keys-sidebar-import` uses the row project, compares the file field and saved row, and opens the imported session in both themes |
| `f` | `star` | `keymap.clj:509` | DONE: `keys-sidebar-star/starred` checks the saved row moves to the start of Sessions and gets a star in both themes |
| `R` | `rename` | `keymap.clj:510` | DONE: `keys-sidebar-lifecycle`; rename-session and renamed-session compare in both themes |
| `c` | `recolour` | `keymap.clj:511` | DONE: `keys-sidebar-groups/archived-recoloured` checks the new group colour in both themes |
| `A` | `archive` | `keymap.clj:512` | DONE: `keys-sidebar-lifecycle`; archived-hidden and restored-session compare in both themes |
| `v` | `show-archived` | `keymap.clj:513` | DONE: `keys-sidebar-lifecycle`; archived-visible and archived-hidden compare in both themes |
| `V` | `show-archived-groups` | `keymap.clj:514` | DONE: `keys-sidebar-groups/archived-recoloured` includes the archived group and its session; `keys-sidebar-actions/archived-groups` checks the empty view |
| `D` | `delete` | `keymap.clj:515` | DONE: `keys-sidebar-lifecycle`; delete-session and deleted-session compare in both themes |
| `N` | `rename-group` | `keymap.clj:516` | DONE: `keys-sidebar-groups/rename-group` opens the group rename from its session; `archived-recoloured` shows the saved name in both themes |
| `S` | `group-settings` | `keymap.clj:517` | DONE: `keys-sidebar-inspection/session-group-settings` opens the group settings from its session in both themes |
| `H` | `archive-group` | `keymap.clj:518` | DONE: `keys-sidebar-groups/archived-recoloured` archives the group from its session; the scenario restores it before deletion in both themes |
| `X` | `delete-group` | `keymap.clj:519` | DONE: `keys-sidebar-groups` keeps the sessions and `keys-sidebar-cascade` deletes the group with its sessions in both themes |
| `+` | `add-here` | `keymap.clj:520` | `navigator/reducer.rs::add_here` |
| `/` | `search` | `keymap.clj:521` | `navigator/reducer.rs::initialize_search` |
| `r` | `refresh` | `keymap.clj:521` | DONE: `keys-sidebar-focus/retried` in both themes |
| `C-h / ?` | `help` | `keymap.clj:522` | DONE: `keys-sidebar-help` checks the full menu on a project and a session, list movement, close, and a command in both themes. |
| `Esc · Tab` | `back` | `keymap.clj:523` | DONE: `keys-sidebar-focus/escape-to-composer` and `tab-to-composer` in both themes |
| `C-o` | `areas` | `keymap.clj:524` | DONE: `keys-sidebar-panel` checks panel → sidebar → chat → panel in both themes |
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
| `C-x Tab` / reverse Tab | `input.clj:1063` | `shell/runtime.rs::command` → `TranscriptMsg::SetAll` |
| `C-x s Backspace/Delete` | `input.clj:1038` | `composer/keymap.rs` → `session_action` |
| `C-x q 1`–`9`, `C-x t 1`–`9` | `input.clj:1038` | PARTIAL: `shell/compose.rs` edits queue row; verify marking and ordering. `shell/surfaces.rs::open_agent` opens team row. |
| Extension chords, subgroups, case, collisions and reserved keys | `keymap.clj:1–489`; `input.clj:1038`; `screen.clj:10854–11504` | PARTIAL: loads and runs the session bindings; `bare_keybinding_command_sends_no_draft_attachments_or_pastes` checks the request. Need a PTY replay with extension bindings. |
| `C-c`: clear draft, or exit if empty | `input.clj:1141` | `composer.rs::input` → quit or edit |
| `C-g` / Esc: cancel active mode; otherwise clear draft or interrupt | `input.clj:78,1141`; `screen.clj:11686–11708` | `terminal.rs::normalize_abort` → current owner; `composer.rs` for draft/turn |
| `C-o`: cycle visible areas | `screen.clj:11702–11709` | `shell.rs::update` |
| `C-l`, `M->`, `C-End`; `M-<`; PgUp/PgDn, `M-v`/`C-v` | `input.clj:1141` | `composer.rs` → `shell/runtime.rs::command` for transcript recenter, endpoints and viewport-relative paging |
| `C-a/e/b/f/p/n/k/u/w/d/t`, `M-b/f` and Option-arrows | `input.clj:1141`; Lanterna `TextEditKeymap` | `composer/editor.rs`, `terminal/input.rs`; physical Option sequences still need a terminal test |
| Enter; Shift/Alt+Enter; Backspace/Delete; arrows; Home/End; history Up/Down | `input.clj:1141` | `composer.rs` and `composer/editor.rs` |
| Alt+Shift+Up/Down: session navigator | `input.clj:1141` | DONE: `keys-navigation/alternate-navigator-up` and `alternate-navigator-down` |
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
| Scrollbar track press, thumb drag with grip offset | `screen.clj:10536` | PARTIAL: `shell/runtime.rs::transcript_mouse` maps pointer position; no grip offset. |
| Transcript click, double-click, drag, edge auto-scroll and release | `screen.clj:10009,10288,10536` | PARTIAL: `shell.rs` retains drag ownership and `transcript_mouse` copies a drag; no click-count or edge auto-scroll parity. |
| Link, image, file, table and artifact | `screen.clj:10009,10288` | PARTIAL: `TranscriptMsg::Activate` → `OpenTarget` for links/paths; not all media and table targets are wired. |
| Tabs, copy ID, fork, help/tasks/search, limits/model/reasoning/thinking, latest | `screen.clj:10009,10288` | PARTIAL: `shell/runtime.rs::click`; some hit actions (for example reasoning and thinking) emit unhandled verbs. |
| Attachment remove/inspect, queue send/send-all/edit, toast close/next/link, agent toggle/timeline/open | `screen.clj:10009,10288` | PARTIAL: `shell/runtime.rs::click` and `shell/surfaces.rs`; queue click routes and exact attachment targeting need work. |
| Activity disclosure, copy, page/search and preview controls | `screen.clj:10009,10288` | PARTIAL: `TranscriptMsg::Activate` handles some targets; no complete live hit inventory. |
| Live pane, apps, Ask, pan/zoom and controls | `screen.clj:10536,11711–11718`; `human_input.clj:556` | PARTIAL: `shell/surfaces.rs::live_click` and app components; no complete production route. |
| Sidebar focus, fold, select, scroll and row actions | `screen.clj:9310,10288` | `navigator/reducer.rs::hit` → navigator effects |
| Modal click, wheel, range, scroll, drag or close | `dialogs.clj:567,2249,6553,8771` | PARTIAL: `shell/runtime.rs::overlay_input` and `dialogs` pointer reducer; no complete range/drag coverage. |
| Background task rows and stop-all | `background_popover.clj:125`; `screen.clj:9857` | PARTIAL: `shell/surfaces.rs::background_event`; outside input and release-only fallback not proved. |
| Bracketed paste, fragmented bytes, multiline, and paste in fields | `screen.clj:11762–11803`; `dialogs.clj:567`; `input.clj:1000` | `terminal/input.rs` collects paste into one event. The active dialog, find box or composer takes it. |
| Large text paste: collapsed placeholder, expansion, sequence and preview | `input.clj:671,747,808,828`; `screen.clj:3377` | `composer/paste.rs` and `shell/compose.rs` preserve the numbered text ledger in the draft; `state/session.rs` expands on submit. |
| Empty bracketed paste: image on native clipboard; paths to staged files | `screen.clj:11762–11803`; `terminal_image.clj:572,598`; `input.clj:300` | PARTIAL: `shell/compose.rs::PasteIntake` stages PNG and checks dropped files against gateway capabilities. Clipboard images, video, OS helper order and root resolution need native tests. |
| Native copy, then OSC 52 (plain, tmux dual write, screen chunks) | `input.clj:313–404` | PARTIAL: `composer/clipboard.rs` uses a persistent arboard handle then the matching OSC 52 framing. The reference uses shell helpers and logs an oversized OSC 52 payload. |

## Terminal input, capability and resize

| Feature | Reference | Rust route |
|---|---|---|
| Raw input, private screen, cursor, resize and repaint | `screen.clj:11804`; `tty.clj:41` frame output | `terminal.rs::Surface` and `terminal/input.rs`; `shell.rs` invalidates layout on resize. PTY test checks terminal restoration. |
| Resize reflow, stable scroll position, fresh hit map; image replacement | `screen.clj:11804`; `screen.clj:11673–11682` | PARTIAL: viewport and dialog remeasure on paint; real graphics placement and reflow anchors need PTY cases. |
| CSI modified keys, Kitty keyboard, Win32 mode; plain VT fallback | `screen.clj:9601–9625` | `terminal.rs` configures modes. `terminal/input.rs` translates CSI, Kitty and Win32, including AltGr and shifted keys; fixture inputs are byte strings, not real terminal sessions. |
| Terminal focus reports | `screen.clj:9606–9625` does not request them | DIFFERENT: `terminal.rs` enables terminal focus reports; shell focus is separate. |
| Truecolor and wide glyph policy | `screen.clj:9617–9624`; Lanterna `TerminalCapabilities` | PARTIAL: Rust paints RGB and uses the reference width tables; no equivalent runtime truecolor / wide-glyph probe or OSC 66 branch. |
| Cell size and terminal size probe | `screen.clj:9717` | PARTIAL: `media/terminal_image.rs` can decode cell-size replies; no equivalent production graphics probe proved. |
| Kitty, iTerm2, iTerm2 3.6+ Kitty preference; no Sixel selected in reference | `terminal_image.clj:25–76` | PARTIAL: `media/terminal_image.rs` produces Kitty/iTerm2 escape sequences and supports explicit Sixel in isolation. Shell graphics lifecycle and terminal routing need proof. |
| System colors, OSC 11/111, OSC 12/112 and mode 2031 | `screen.clj:9682`; `state.clj:961` | `terminal.rs` and `terminal/input.rs` handle OSC and mode reports; `vis-tui-theme` supplies OS fallback. |
| DEC 2026 buffered frame updates | `tty.clj:41`; `screen.clj:11804` | PARTIAL: `terminal.rs` supports synchronized frames; media updates have separate producers. |
| HTML terminal option | `screen.clj:9598–9599` | MISSING: native binary has no HTML terminal adapter. Decide if the review surface is still required. |

## CLI flags and environment

| Flags | Reference | Rust route |
|---|---|---|
| `--gateway`, `--gateway-token` | `main.clj:121–126`; `client.clj:145–154` | `cli.rs`, `main.rs::launch_managed` and `vis-tui-wire/src/target.rs` |
| `--help`, `-h`, `help`; `--version`, `-V`, `version` | `main.clj:128–132,147–149` | `cli.rs`; `main.rs` emits help and release version |
| `--check-audio` | `main.clj:80–91,134–135` | PARTIAL: `voice::check` uses native Rust devices; JVM provider counts are not a Rust diagnostic. |
| `--debug`, `--verbose`, `-v` | `screen.clj:12756–12821,12923–12927` | `main.rs` opens `diagnostic::Log` |
| `--session-id ID` | `screen.clj:9821–9822,12756–12821` | `main.rs` → `network.rs::serve` |
| `--continue`, `-c` | `screen.clj:9823–9828,12756–12821` | PARTIAL: `network.rs::serve` selects latest nonempty TUI session, but no matching fresh-session fallback when other rows exist. |
| `--resume`, `-r` | `screen.clj:9829–9830,12756–12821` | MISSING: parsed but does not open the saved-session picker after binding a fresh session. |
| `--runtime` | `main.clj:34`; `screen.clj:12865–12870` | PARTIAL: `cli.rs` validates runtime ID, but `Launch` is not used by session creation. |
| `--no-global`, `--no-project`, `--vanilla`, `--extensions` | `screen.clj:12829–12859` | PARTIAL: `cli.rs` builds the filters. The Rust client does not send them; the gateway supports them but `gateway.json:15507` does not declare them. Add them to the shared contract before changing generated wire types. |
| `--tools` | `screen.clj:12861–12883`; `chat.clj:1863–1877` | PARTIAL: `cli.rs` separates create filters from the one-shot saved-session patch; neither is applied. |

| Environment | Reference | Rust route |
|---|---|---|
| `VIS_GATEWAY_URL`, `VIS_GATEWAY_TOKEN`, `VIS_TUI_LOCAL_GATEWAY` | `client.clj:32,34,145–154` | `vis-tui-wire/src/target.rs` |
| `VIS_RUNTIME`, `VIS_SOURCES`, `VIS_EXTENSIONS`, `VIS_TOOLS` | `screen.clj:12855–12866` | PARTIAL: parse in `cli.rs`; same launch gap as flags. |
| `VIS_HOME` | `paths.clj:84` | `vis-tui-wire/src/target.rs::vis_home` |
| `XDG_CONFIG_HOME` | `paths.clj:118` | PARTIAL: platform downloads resolution needs a matching custom XDG config test. |
| `VIS_FORCE_FULL_FRAME` | `screen.clj:6208` | MISSING: diagnostic override. |
| `VIS_LIVE_BODY_THROTTLE_MS` | `render.clj:196` | MISSING: live body cache throttle override. |
| `WT_SESSION` | `screen.clj:9604` | `terminal.rs` chooses Win32 reporting |
| `TMUX`, `TERM`, `STY` | `input.clj:332–338`; `state.clj:969` | `composer/clipboard.rs` and `terminal.rs` |
| `COLORFGBG`, `SSH_CONNECTION`, `SSH_TTY`, `SSH_CLIENT` | `system_theme.clj:100–101` | `vis-tui-theme/src/system.rs` |
| `WSL_DISTRO_NAME`, `WSL_INTEROP` | `external_opener.clj:178–182` | PARTIAL: no WSL desktop opener parity proof. |
| `PATH` | `voice_recorder.clj:55`; `voice_output.clj:122` | `voice/recorder.rs` and voice native output |
| Image/width variables through Lanterna | `screen.clj:9624`; `terminal_image.clj:25–76` | PARTIAL: `media/terminal_image.rs` reads terminal identity variables; no production image probe proof. |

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
