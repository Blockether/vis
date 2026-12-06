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
| `C-x b z` | `toggle-detail-labels` | `keymap.json:275` | DIFFERENT by intent: `screen.clj:5788–5835` registers the live fold after retained queue controls on a partial paint. `interactions.clj:65–78` assigns labels in registration order, so A and S can switch. Rust keeps full paint order. `keys-shared-queue-labels` uses full paint for both clients and compares both themes. `keys-shared-chords` checks cancel and selection. `keys-shared-activity` reads both pages through operation 35. `keys-shared-live-badges` matches the digest and recorded receipt before and after labels in both themes. |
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
| `C-x a v` | `view-images` | `keymap.json:358` | DONE: `keys-shared-images/text-terminal-gallery` matches the text-terminal notice. `keys-shared-native-gallery` matches open, zoom, fit and close in both themes. Kitty places the same PNG bytes at the same coordinates. |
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
| `show-sessions` | `dialogs.clj:9711` | DONE: `keys-palette-lifecycle/switch-session` checks the picker and session switch. | DIFFERENT: the reference counts its command text as a dirty draft; Rust clears the local alias. |
| `new-session` | `dialogs.clj:9712` | DONE: `keys-palette-new-session-typed` checks the Starting tab, Enter while the session starts, and the answer after it binds. | DONE: `keys-palette-new-session` checks the seed in the Starting tab, the answer, and the draft kept through the bind. |
| `rename-session` | `dialogs.clj:9713` | DONE: `keys-palette-rename` checks the saved title after the write. | DONE: `keys-palette-session/slash-rename` checks the same prompt and uses the same write. |
| `fork-session` | `dialogs.clj:9719` | DONE: `keys-palette-saved-fork` checks the new tab. | DONE: `keys-palette-lifecycle/forked-tab` checks the saved fork. |
| `fork-at-turn` | `dialogs.clj:9724` | DONE: `keys-palette-fork-turn-saved` checks the picker and saved fork. | DONE: `keys-palette-fork-transfer/slash-fork-at-turn` checks the same picker and uses the same write. |
| `session-metrics` | `dialogs.clj:9729` | DONE: `keys-palette-metrics` checks saved token use and cost in both themes. | DONE: the same scenario checks `/session-metrics`. |
| `export-session` | `dialogs.clj:9733` | DONE: `keys-palette-saved-transfer` checks the ATIF file bytes and the notice. `keys-palette-fork-transfer` checks the format picker. | Not a local alias |
| `import-session` | `dialogs.clj:9738` | DONE: `keys-palette-import` imports the ATIF, shows the notice, and opens the saved tab in the current project. | Not a local alias |
| `archive-session` | `dialogs.clj:9742` | Uses the same write as the alias. | DONE: `keys-palette-lifecycle` checks archive and restore with their notices. |
| `delete-session` | `dialogs.clj:9746` | DONE: `keys-palette-session/palette-delete` checks the confirmation. | DONE: `keys-palette-lifecycle/deleted-session` checks deletion and return to the first tab. `keys-palette-delete-last/empty-project-tab` checks the empty tab after the last open tab in a project is deleted. |
| `close-tab` | `dialogs.clj:9750` | DIFFERENT by intent: reference defect `screen.clj:11041–11229` (no `run-command!` case). Rust closes the tab. | `keys-palette-close-tab` checks that the original saved tab is active after closing the fork. |
| `group-new` | `dialogs.clj:9754` | DONE: `keys-palette-groups` opens both prompts and creates the group. | Routes through the same action. |
| `group-rename` | `dialogs.clj:9758` | Uses the same prompt and write as the alias. | DONE: `keys-palette-groups/rename-group` and the saved rename. |
| `group-recolour` | `dialogs.clj:9762` | Uses the same prompt and write as the alias. | DONE: `keys-palette-groups/recolour-group` and the saved colour. |
| `group-archive` | `dialogs.clj:9766` | Uses the same write as the alias. | DONE: `keys-palette-groups` records archive and restore writes. |
| `group-delete` | `dialogs.clj:9770` | Uses the same confirmation and write as the alias. | DONE: `keys-palette-groups` confirms the delete and shows the notice. |
| `search-open` | `dialogs.clj:9774` | DONE: `keys-palette-conversation/palette-search` | DONE: `keys-slash/slash-find` and `slash-find-cleared` |
| `pick-file` | `dialogs.clj:9778` | DONE: `keys-palette-tools/palette-attach` | DONE: `keys-palette-tools/slash-attach` |
| `toggle-voice-recording` | `dialogs.clj:9782` | `main.rs` → `App::voice_action` | DONE: `keys-palette-tools/palette-voice-choice` shows the command. OPEN: To compare capture from either route, use an isolated audio input or grant use of a microphone. |
| `toggle-thinking-summary` | `dialogs.clj:9788` | DIFFERENT by intent: Clojure keeps the old footer after `POST thinking_summary`. `settings? false` omits this row from the catalog that it reads again. `thinking_summary_toggle_uses_the_scoped_value_not_the_settings_catalog` proves that Rust uses the scoped value. | Same local action. The slash is offered only on a model that supports it. |
| `toggle-all-details` | `dialogs.clj:9793` | DONE: `keys-palette-conversation/palette-fold` | DONE: `keys-palette-conversation/slash-fold` |
| `toggle-detail-labels` | `dialogs.clj:9797` | DONE: `keys-palette-fold-labels/palette-labels` and `palette-fold-selected` | DONE: `keys-palette-fold-labels/slash-labels` and `slash-labels-cancelled` |
| `settings` | `dialogs.clj:9801` | `shell/palette.rs` maps to `open-settings` | DONE: `keys-palette-aliases/slash-settings` |
| `session-settings` | `dialogs.clj:9802` | DONE: `keys-palette-settings/palette-session-settings` | DONE: `keys-palette-settings/slash-session-settings` |
| `group-settings` | `dialogs.clj:9806` | DONE: `keys-palette-group-settings/palette-group-settings` and `keys-palette-settings/palette-group-no-group` | DONE: `keys-palette-group-settings/slash-group-settings` and `keys-palette-settings/slash-group-settings-no-group`. |
| `project-settings` | `dialogs.clj:9810` | DONE: `keys-palette-settings/palette-project` | DONE: `keys-palette-settings/slash-project-settings` |
| `providers` | `dialogs.clj:9814` | DONE: `keys-palette-settings/palette-providers` | DONE: `keys-palette-settings/slash-providers` |
| `mcp` | `dialogs.clj:9818` | DONE: `keys-palette-settings/palette-mcp` | DONE: `keys-palette-settings/slash-mcp` |
| `automations` | `dialogs.clj:9819` | DONE: `keys-palette-tools/palette-automations` | DONE: `keys-palette-tools/slash-automations` |
| `toggle-help` | `dialogs.clj:9823` | `shell/runtime.rs::open_help` | DONE: `keys-palette-aliases/slash-help` |
| `agent-team` | `screen.clj:1603` | DONE: `keys-palette-team/palette-team` and `palette-team-refreshed` | Not a local alias. |
| `agent-parent` | `screen.clj:1609` | `agent_team/model.rs::breadcrumb` | Not a local alias |

| Slash source or rule | Reference | Rust route |
|---|---|---|
| Session extension and built-in commands from the gateway (names vary by session). | `client.clj:653`; `screen.clj:1453–1596` | DONE: The gateway owns the catalog. `reload_discards_old_catalog_and_ignores_out_of_order_replies` tests a reload, a nested name, and a late reply. |
| Top-level and nested local manifest commands; omit unavailable, hidden and non-leaf entries. | `screen.clj:1386–1446` | N/A: `client.clj` reads `slash-cache*`, but does not write to it. There are no local manifest rows to merge. |
| `/workspace`, `/workspace list`; do not intercept `/workspace new`. | `screen.clj:1638–1657` | N/A: The empty local manifest exposes no navigator intent. Both clients sent the same workspace inputs to the gateway. |
| Missing argument prompt, for example `/goal` and `/session-title`; pass explicit arguments to the engine. | `screen.clj:1659–1671` | N/A: The empty local manifest exposes no argument prompt. With the slash token complete, the editor forwards the text with its arguments. `commands_without_local_intent_keep_the_text_for_gateway_submission` checks the draft and submit route. |
| Extension run key dispatch | `screen.clj:543–585` | DONE: `keys-extensions` runs the gateway binding and keeps the draft. The prefix hints and result notice match in both themes (`68dcbd932`). |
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
`e2e/check-sidebar.sh export import` uses the shared transfer worker and
replay gates from `5cce185e5`. Both tests use the same recordings. The
recordings keep the import response and the saved project page. Both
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
| Queue focus: arrows, Shift+arrows or `K/J`, Enter, Backspace/Delete, Esc, Space, `s/l/u` | `input.clj:1141`; `screen.clj:10854–11504` | DONE: `keys-queue` compares focus, mark and blur. `keys-queue-mutations` compares both delivery modes, moving with `K`, removing, undoing the removal, and editing a queued row with Enter. The removed row moves back to the draft. The gateway applies each recorded update after its matching request. Both themes match. |
| Ask: Esc, Enter, C-Enter/M-Enter/C-s, Tab/reverse Tab, arrows, Home/End, page keys, Backspace/Delete | `human_input.clj:556` | DONE: `keys-ask` compares validation, editing and moving focus, Enter in a multiline field, submission with M-Enter, and cancellation in both themes. C-Enter and M-Enter use the same submit route. |
| Viewer and board: arrows, Tab, Enter, Esc; log search: Enter/Esc and page keys; stop note owns text | `screen.clj:1293,10928,11714–11760`; `input.clj:78,1152–1179` | DONE: `error-live-view` checks opening a Task viewer and log search. `keys-viewer-board` checks Shift+Right moving the selected issue, and compares Escape and C-g closing the viewer in both themes. C-c exits with status 0 when the draft is empty. Stop note: N/A. Escape and C-g reach viewer close before the stop action, and C-c becomes quit with an empty draft. The note has no reachable keyboard path in the reference. |
| App map: h/j/k/l, arrows, +/=/-, 0/Home, r/End, Tab/reverse Tab, Enter, F4/Esc | `app_surface.clj:1022` | DONE: `keys-session-apps` compares map pan, zoom, card focus, reset, close with F4 or Esc, and the card comment editor opened with Enter. It does not submit a comment or select a card. |
| App log: arrows, Home/End, f, Enter, Esc | `app_log.clj:146` | DONE: `keys-session-apps` compares the log, row navigation, detail expansion, filter, and close. |
| App/menu commands and node options: app chords, arrows, Home/End, Tab/reverse Tab, Enter, Esc | `app_surface.clj:1293` | DONE: `keys-session-apps` compares the app key picker, node menus, and the Open app log action. `keys-app-actions` checks the session-scoped shortcut and nested menu action. Each receipt depends on its recorded gateway POST. |
| Background: arrows, x, Enter, Esc, `C-x b b/s` | `background_popover.clj:125` | DONE: `team-dock` checks the stop-all confirmation. `keys-background-input` compares opening the popover, arrow selection, `x`, and Escape in both themes. Only the selected task receives a cancel request. `keys-viewer-controls` checks Enter from the popover. |
| Confirm: y/n, arrows, Tab, Enter, Esc | `dialogs.clj:3234` | `keys-other/confirm-backspace` and `confirm-navigation` compare the confirm dialog and cancel; `dialogs/generic.rs` owns the keys. |
| Settings: F1, arrows, page keys, Home/End, Enter, Backspace and text | `dialogs.clj:6553` | `settings/dialog.rs`, `shell/runtime.rs::overlay_input` and settings field dialogs |
| Navigator and picker: arrows, page keys, Enter, Esc, Backspace; scope and direct row keys | `dialogs.clj:2249,8771`; `screen.clj:12338` | DONE: Both themes match `keys-navigator-input` (archive scope, empty rows, query edits, pages and delete prompt), `keys-navigator-scopes` (project and group filters and C-x export), `keys-navigator-row-actions` (move pickers and C-s star), `keys-navigator-move-rows` (move to a group, cancel the project picker, and move to another project), and `keys-navigator-fork-new` (fork with C-f and start a session in the active group with C-n). The replay requires the matching group in the create request. |
| contract follow-up (lead owns): `session_create_request` lacks `group_id` | `gateway/server/sessions.clj:157`; `gateway.json` | The gateway accepts this field. The Rust client sends it from the create adapter until the schema includes it. |
| Transient band: declared item key, arrows/Enter when provided, Esc/C-g | `input.clj:1063`; `dialogs.clj:3234` | `dialogs/transient.rs`; shell prefix dispatch is separate in `composer/keymap.rs` |

## Mouse and clipboard

| Input or target | Reference | Rust route |
|---|---|---|
| Move / hover / leave | `screen.clj:10820–10831` | DONE for chat links: `keys-mouse-link.tuid` matches rest, hover, leave and click in both themes. The no-browser opener records the same URL once per click. |
| Wheel: transcript, overlays, live pane, dock; preserve axis and modifiers; momentum | `screen.clj:10623–10631,11744–11760` | DONE: `keys-mouse-transcript.tuid` matches ignored horizontal input and vertical Control/Shift input. `keys-mouse-modal.tuid` covers browser and help. `check-mouse-dock.sh` and `check-mouse-wheel-viewer.sh` cover overflow in the agent table and live viewer. `check-mouse-wheel-burst.sh` matches cancellation and the reversal from one up step to three Control-down steps in one write. Both themes match. |
| Scrollbar track press, thumb drag with grip offset | `screen.clj:10591–10603,10741–10750` | DONE: `term-scrollbar.tuid` matches the bottom frame, a track jump to the top, and a thumb drag back to the bottom. |
| Transcript click, double-click, drag, edge auto-scroll and release | `screen.clj:1975–2013,10212–10285,10493–10533,10765–10792`; `selection.clj:168–209` | DONE: `term-mouse-selection.tuid` and `term-wrapped-selection.tuid` match four frames and copied bytes. `keys-mouse-transcript.tuid` matches plain bubble copy and edge auto-scroll in both themes. `keys-mouse-trace-copy.tuid` checks a full trace copy, then a double-click on its answer line. Drag during the second press keeps the line selected, and release copies only that line, byte for byte in both themes. |
| Link, image, file, table and artifact | `screen.clj:10009,10288,10337–10501` | DONE: `check-mouse-link.sh` matches link hover and the exact URL sent to the opener. `check-mouse-table.sh` matches preview, unpaired release, sort and close. A paired click does not open the table in the reference. `check-keys-shared-produced-file.sh mouse` and `check-keys-shared-images.sh saved-mouse` match both themes and open the exact file and PNG bytes once. |
| Tabs, copy ID, fork, help/tasks/search, limits/model/reasoning/thinking, latest | `screen.clj:10315–10421,10751–10792,10832–10851` | DONE for the available controls: `keys-mouse-transcript.tuid` matches click and release-only copy of the marked session ID in both themes. `keys-mouse-search.tuid` matches the next, previous and close buttons in both themes. `keys-mouse-latest.tuid` matches the return to the last answer in both themes. The header has no tab strip, Tasks chip, or Find chip. `e2e/check-mouse-chrome.sh` matches the child breadcrumb, fork at the clicked turn, wide Help chip, and inert Limits label in both themes (14 frames). The Background control is checked below. `e2e/check-mouse-model-footer.sh` matches four full frames for opening the picker and choosing the next model. In each theme both clicks send the same reasoning and thinking writes. DIFFERENT by intent: `state.clj:8010–8036,8046–8060`. The reference keeps the old labels after the writes; the same check shows that Rust uses the saved values. |
| Tab-strip drag reorder | `screen.clj:10536–10852` | N/A: `chat-mouse-key!` handles scrollbar and selection drag, not tab-strip reorder. Project and session picker reorder uses keys (`screen.clj:12424–12450`). |
| Attachment remove/inspect, queue send/send-all/edit, toast close/next/link, agent toggle/timeline/open | `screen.clj:10009,10288` | PARTIAL: `shell/runtime.rs::click` and `shell/surfaces.rs`; `e2e/check-attachment-paste.sh` proves removal and that a click on the second staged row opens only that row's exact bytes. `e2e/check-mouse-dock.sh` matches pointer expansion, timeline switch and opening an agent session in both themes. Queue and toast pointer actions still need proof. |
| Activity disclosure, copy, page/search and preview controls | `screen.clj:10105–10108,10249–10257,10448–10456`; `render.clj:8478–8527` | DONE: `e2e/check-mouse-controls.sh` matches a clicked operation fold and the full 1,013-byte clipboard payload from the Activity header in both themes. `e2e/check-mouse-activity-retry.sh` checks a failed automatic page read and a click that loads all 35 records. The gateway supplies the next page only for the revision on the retry row. The check confirms that the search footer is absent during retry and after the complete, unfiltered result. N/A for the preview switcher: `screen.clj:10256–10257,10455–10456` dispatch a hit kind that the reference does not register. |
| Live pane, apps, Ask, pan/zoom and controls | `screen.clj:10536,11711–11718`; `human_input.clj:556` | PARTIAL: `keys-mouse-live.tuid` matches the live panel group fold and reopen in both themes. App, Ask, pan and zoom controls still need production replay proof. |
| Sidebar focus, fold, select, scroll and row actions | `screen.clj:9310,10288` | DONE: With the sidebar row renderer, `e2e/check-mouse-sidebar.sh` matches ten frames for project fold, chat focus, wheel focus, the saved-row context menu, and selection through that menu. The sidebar keyboard cases cover more row actions. |
| Modal click, wheel, range, scroll, drag or close | `dialogs.clj:2215–2234,7156–7208,9371–9406` | PARTIAL: `e2e/check-mouse-controls.sh` matches browser and help wheel input and pointer close. `e2e/check-mouse-browser-track.sh` matches a track jump, thumb drag, and release in both themes. The generic picker has no pointer range selection. Settings pointer actions still need PTY proof. |
| Background task rows and stop-all | `background_popover.clj:125–175`; `state.clj:4221–4236` | DONE for the pointer controls: `e2e/check-mouse-background.sh` matches ten frames for row selection, confirmation and outside dismissal. A release over the covered session ID does not copy it. `e2e/check-mouse-background-stop.sh` matches two more frames and records one cancel POST for the selected task and one for the remaining task. |
| Bracketed paste, fragmented payload, multiline, and paste in fields | `screen.clj:11784–11820`; `dialogs.clj:567,9455`; `app_surface.clj:2867–2876` | DONE for the plaintext paste paths: Five frames match in `term-paste-resize.tuid`, `term-fragmented-paste.tuid`, and `term-dialog-paste.tuid`. Split payload bytes and the session filter work. `keys-mouse-search.tuid` proves that bracketed paste updates the draft while Find owns typed keys. `e2e/check-mouse-sidebar.sh` matches four frames and shows that a focused rail without a text field does not forward the paste to chat. `e2e/check-mouse-field-paste.sh` uses actual gateway directory reads to check paste in the project add field, and a live form to check paste in an input field. The project fixture retains only the test directories. `e2e/check-mouse-app-field-paste.sh` matches four frames per theme: the labeled app field, its editor, the pasted text, and the saved value. Each client sends one accepted `change` POST with the exact field and value. The fleet app test checks the same edit, one write, and a read of the accepted revision. Other app field types are not checked here. |
| Bracketed paste markers split across PTY writes | Lanterna `InputDecoder.java:215–216`; `screen.clj:11784–11789` | DIFFERENT by intent: `e2e/check-split-paste.sh` proves the reference inserts `200~Fragment201~` after its CSI timeout. The Rust decoder retains the partial CSI and inserts only `Fragment`. |
| Large text paste: collapsed placeholder, expansion, sequence and preview | `input.clj:671–728,747–782,808–828`; `screen.clj:3377` | DONE: `term-paste-sequence.tuid` and `keys-mouse-large-paste.tuid` match two numbered placeholders. `e2e/check-large-paste.sh` compares the expanded agent text and fenced display text for every POST attempt, including a literal marker, dollar sign, and backslash. `e2e/check-paste-preview.sh` matches four saved transcript frames and the copied body in each theme. |
| Empty bracketed paste: image on native clipboard; paths to staged files | `screen.clj:11784–11808`; `input.clj:425–513`; `attachment_intake.clj:18–92` | DONE for terminal admission: `e2e/check-attachment-paste.sh` matches helper order, a quoted relative PNG, an external `file://` MP4 with dimensions, and a quoted `../` PDF. A staged clipboard PNG has a random `vis-clip-<number>.png` name in both clients. Pointer opens carry the exact PNG and MP4 bytes. Person decides: this host has no Wayland, X11, or Windows clipboard session. |
| Native copy, then OSC 52 (plain, tmux dual write, screen chunks) | `input.clj:313–404` | DONE for the emitted bytes: `e2e/check-clipboard.sh` matches helper order, payload, and the exact OSC data in four PTY cases. Person decides: it does not exercise a live desktop clipboard or multiplexer configuration. |

## Terminal input, capability and resize

| Feature | Reference | Rust route |
|---|---|---|
| Raw input, private screen, cursor, resize and repaint | `screen.clj:11804`; `tty.clj:41` frame output | DONE: `terminal_restores_modes_after_quit_and_signals` checks raw PTY output and cleanup. `term-paste-resize.tuid` checks the visible small and restored frames. |
| Resize reflow, stable scroll position, fresh hit map; image replacement | `screen.clj:11673–11682,11804` | DONE: `term-paste-resize.tuid` preserves the draft. `keys-terminal-resize.tuid` matches four frames: the open turn stays visible through reflow, and a drag uses the new scrollbar position. `keys-terminal-graphics.tuid` checks image replacement. |
| CSI modified keys, Kitty keyboard, Win32 mode; plain VT fallback | `screen.clj:9601–9625` | PERSON DECIDES: `term-modified-keys.tuid` matches a Kitty printable key and CSI Ctrl-Left. Rust tests check Win32 mode bytes and AltGr decoding. A native Windows console is required to certify Win32 input. |
| Terminal focus reports | `screen.clj:9606–9625` | DIFFERENT by intent: reference defect (literal I/O typed into the composer). Neither client enables focus mode. Rust discards the unsolicited reports in `term-focus-reports.tuid`. |
| Truecolor and wide glyph policy | `screen.clj:9617–9624`; Lanterna `TerminalCapabilities` | DONE: `e2e/check-width-modes.sh` matches four grids with CJK, a combining mark, a variation selector and a zero-width joiner. With `COLORTERM` empty, both shells send truecolor foreground and background. The test also checks the DEC 2027 and OSC 66 commands. |
| Cell size and terminal size probe | `screen.clj:9717` | DONE: `e2e/check-native-graphics.sh` checks the startup window queries. With 12×15 pixel cells instead of 8×16, both clients change the PNGs from 48×28 and 48×27 to 48×18 and 48×17. |
| Kitty, iTerm2, iTerm2 3.6+ Kitty preference; no Sixel selected in reference | `terminal_image.clj:25–76,401–416,499–529`; `screen.clj:2475–2672,2704–2751,2845` | DONE for transcript thumbnails: `e2e/check-native-graphics.sh` matches 24 PTY grids, the complete graphics commands and their cursor addresses across six cases in both themes. The cases include Kitty, iTerm2, iTerm2 3.6+, tmux, Sixel TERM and non-default cell size. Neither shell selects Sixel. The modal viewer and other media surfaces still use separate paths. |
| System colors, OSC 11/111, OSC 12/112 and mode 2031 | `screen.clj:9648–9715`; `state.clj:956–979` | DONE: `term-system-theme.tuid` matches both theme-report frames. Both clients query OSC 11, enable mode 2031, and retain emulator background and cursor defaults after the OSC-polled start. |
| DEC 2026 buffered frame updates | `tty.clj:41`; `screen.clj:11804` | DONE: `term-system-theme.tuid` checks that the draft is inside one DEC 2026 pair in each client. Both clients emit the native transcript graphics after the cell refresh. |
| HTML terminal option | `screen.clj:9598–9599` | PERSON DECIDES: Rust has no HTML terminal. The release owner must decide if this review surface stays. |

## CLI flags and environment

| Flags | Reference | Rust route |
|---|---|---|
| `--gateway`, `--gateway-token` | `main.clj:121–126`; `client.clj:145–154` | DONE: `default_port_scheme_and_prefix_follow_reference` and `explicit_remote_never_reads_local_token` check the target and token policy. Both terminal and CLI PTY cases use explicit gateway flags. |
| `--help`, `-h`, `help`; `--version`, `-V`, `version` | `main.clj:128–132,147–149` | DONE: `help_aliases_emit_the_reference_bytes_to_stdout` and `version_aliases_work_without_a_tty` check every alias. |
| `--check-audio` | `main.clj:80–91,134–135` | PERSON DECIDES: Rust uses native devices and does not report JVM provider counts. Certify the replacement diagnostic on a cutover host with physical input and output devices. |
| `--debug`, `--verbose`, `-v` | `screen.clj:12756–12821,12885–12907,12923–12927` | DONE: `e2e/check-cli-environment.sh` matches four startup grids with no flag, `--debug`, `--verbose` and `-v`. Both clients write a local TUI log under `VIS_HOME`. Rust logs frame updates only when a debug flag is present. |
| `--session-id ID` | `screen.clj:9821–9822,12756–12821`; `chat.clj:1929–1948` | DONE: Full UUID and `cli-saved-prefix.tuid` match the opened session. `cli-missing-prefix.tuid` checks exit 2 and the same missing-session diagnostic. |
| `--continue`, `-c` | `screen.clj:7519–7553,9845–9850,12756–12821` | DIFFERENT by intent: line 9849 reads `:id` from a row with string keys. `cli-continue-saved.tuid` proves Rust opens the saved turn; the reference attempts a fresh create. `cli-continue.tuid` matches provider setup with no saved rows. |
| `--resume`, `-r` | `screen.clj:9829–9830,12756–12821` | DONE: `cli-resume.tuid` matches the fresh session with the picker open and the frame after Escape. |
| `--runtime` | `main.clj:34`; `screen.clj:12865–12870` | DONE: `cli-new-options` and `cli-new-env` match the replayed session request and the provider-setup frame. A flag overrides `VIS_RUNTIME`. |
| `--no-global`, `--no-project`, `--vanilla`, `--extensions` | `screen.clj:12829–12859` | DONE: `cli-new-options` checks `--vanilla`, an explicit extension list, and flag precedence in the replayed request. The unit test covers the separate source flags. The shared schema still needs the launch keys. |
| `--tools` | `screen.clj:12861–12883`; `chat.clj:1863–1877` | DONE for launch requests: `cli-new-options` checks the fresh-session body. The saved-session cases match the PATCH for the accepted and rejected replies and match the reopened session frame or exit 2 diagnostic. Replay does not check persistence in the real store. |
| Contract follow-up | `session_create_request` lacks `sources`, `extensions`, and `tools`. | Lead owns the schema change. |

| Environment | Reference | Rust route |
|---|---|---|
| `VIS_GATEWAY_URL`, `VIS_GATEWAY_TOKEN`, `VIS_TUI_LOCAL_GATEWAY` | `client.clj:32,34,145–154,1369–1413` | DONE: `e2e/check-managed-gateway.sh` starts a real gateway from a clean environment and matches the provider setup grid. The production launcher sets the URL, token and matching local marker. The daemon requires a token, rejects an unauthenticated request and has an active launcher lease. |
| `VIS_RUNTIME`, `VIS_SOURCES`, `VIS_EXTENSIONS`, `VIS_TOOLS` | `screen.clj:12855–12866` | DONE: `cli-new-env` matches the fresh-session body from the four variables, including an empty extension list. `cli-new-options` checks the flag values override them. |
| `VIS_HOME` | `paths.clj:84` | DONE: `vis_home_expands_only_a_complete_tilde_and_resolves_relative_paths` checks absolute and relative paths, the fallback, and home expansion. Both PTY scenarios set `VIS_HOME`. |
| `XDG_CONFIG_HOME` | `paths.clj:105–134`; `artifact_inspector.clj:934` | DONE: `e2e/check-inspector-download.sh` matches the inspector and checks the downloaded ZIP bytes and the reveal command in the XDG folder. |
| `VIS_FORCE_FULL_FRAME` | `screen.clj:6208` | DONE: The shell clears within DEC 2026 brackets when the variable is present. `terminal_restores_modes_after_quit_and_signals` checks the emitted clear on an ordinary theme repaint. |
| `VIS_LIVE_BODY_THROTTLE_MS` | `render.clj:196` | DONE: `e2e/check-live-body-throttle.sh` compares six stream grids with the shared clock. A 2,000 ms throttle holds the prose while the spinner changes, then shows the tool block when the interval ends. A 0 ms control shows the tool block at the earlier time. |
| `WT_SESSION` | `screen.clj:9604` | DONE: `terminal_restores_modes_after_quit_and_signals` uses `WT_SESSION` and checks Win32 report mode instead of Kitty report mode. |
| `TMUX`, `TERM`, `STY` | `input.clj:332–352`; `state.clj:969` | DONE: `e2e/check-clipboard.sh` compares the clipboard data for tmux and screen. The CLI environment case checks tmux auto-theme without a terminal color reply. The native graphics check confirms that tmux and `TERM=xterm-sixel` do not enable inline graphics. |
| `COLORFGBG`, `SSH_CONNECTION`, `SSH_TTY`, `SSH_CLIENT` | `system_theme.clj:100–101` | DONE: `e2e/check-cli-environment.sh` checks the SSH light default and the dark `COLORFGBG` override with no terminal color reply. `ssh_uses_only_terminal_hint` checks the other SSH markers. |
| `WSL_DISTRO_NAME`, `WSL_INTEROP` | `external_opener.clj:178–182` | PERSON DECIDES: No WSL host is available. The WSL desktop opener has no parity proof. |
| `PATH` | `voice_recorder.clj:55`; `voice_output.clj:122` | PERSON DECIDES: Clipboard helper lookup is proved with a controlled PATH. Certify voice capture and playback on the cutover host with its recorder, player and audio devices. |
| Image/width variables through Lanterna | `screen.clj:9624,9717`; `terminal_image.clj:25–76` | DONE: `e2e/check-native-graphics.sh` matches image placement for six capability sets. `e2e/check-width-modes.sh` checks `OPENTUI_FORCE_WCWIDTH`, `OPENTUI_FORCE_UNICODE`, `OPENTUI_FORCE_NOZWJ` and `OPENTUI_FORCE_EXPLICIT_WIDTH`, including force order and both explicit width probes. The emulator does not draw OSC 66. The test compares the selected OSC 66 glyph payloads on both PTYs instead. |

### Reproduce terminal and CLI proof

Run from `apps/vis-tui-rs`:

```sh
CARGO_BUILD_JOBS=4 nice -n 10 cargo build -p tuidiff -p vis-tui
CARGO_BUILD_JOBS=4 nice -n 10 cargo build -p vis-tui --examples
e2e/check-term-cli.sh
e2e/check-term-cli.sh keys-terminal-resize keys-terminal-wide
e2e/check-cli-environment.sh
e2e/check-width-modes.sh
e2e/check-native-graphics.sh
e2e/check-live-body-throttle.sh
e2e/check-inspector-download.sh
e2e/check-attachment-paste.sh
e2e/check-clipboard.sh
e2e/check-graphics.sh
```

For the real gateway check, first run `clojure -X:deps prep` and
`clojure -T:build jail-prebuild` from the repository root with GraalVM CE.
Then run `e2e/check-managed-gateway.sh` from `apps/vis-tui-rs`.

The scripts print the directory with the PTY results. The native graphics check
compares the full chat cell grids and raw graphics commands from both shells.
The component check compares the two graphics emitters separately. Neither
check compares pixels drawn by a real terminal. The default CLI check tests the
known `--continue` difference. `e2e/check-term-cli.sh term-focus-reports`
reproduces the difference with unsolicited reports; that comparison must fail.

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
