# Wave 1: program slices

These slices own files under `crates/vis-tui/src`. `x/**` means files under `x/` only, not a second owner for `x.rs`. The shell owns `main.rs` and `lib.rs` and adds module declarations when each slice is ready. Wave 0 crate owners keep their own files. Do not create a second theme, key map, width table or wire catalog.

The line count is the size of the assigned Clojure source files, not a Rust size estimate. Several Clojure files mix responsibilities. In particular, `screen.clj`, `dialogs.clj` and `state.clj` contain feature code: the listed owner keeps the host and shared API; each feature owner ports the matching code into its own files. Do not add these shared files to each estimate. The tests column gives the reference test namespaces (replace underscores with hyphens and append `-test`). Where a reference test covers several slices, pick only the assertions for the assigned surface.

| Slice | Rust files | Reference source files | Clojure lines | Reference tests | Depends on |
|---|---|---|---:|---|---|---|
| state | `state.rs`, `state/**` | `state.clj`, `cancellation.clj`, `iteration.clj` | 9,315 | `state`, `composer_draft`, `input_history`, `transcript_lifecycle`, `team_event`, `provider_limits_event` | W0 wire, grid |
| shell | `shell.rs`, `shell/**` | `main.clj`, `screen.clj`, `frame.clj`, `primitives.clj`, `interactions.clj`, `header.clj`, `header_model.clj`, `footer.clj`, `model_footer.clj`, `system_theme.clj`, `tty.clj`, `paths.clj`, `util.clj` | 16,721 | `frame`, `screen`, `header`, `footer`, `model_footer`, `goal_usage_footer`, `interactions`, `paths`, `system_theme`, `tty`, `html_backend`, `shared_logs` | state, W0 theme, text, tuidiff |
| transcript | `transcript.rs`, `transcript/**` | `render.clj`, `virtual.clj`, `chat.clj`, `progress.clj`, `form.clj`, `content.clj`, `error.clj`, `provider_error.clj`, `rich_components.clj`, `scroll.clj`, `selection.clj` | 18,186 | `render`, `virtual`, `chat`, `shell_gallery`, `cancelled_gallery`, `block_fixtures`, `code_block`, `rich_activity`, `parity`, `scroll`, `selection`, `form_order`, `message_links`, `council_transcript` | state, W0 text, syntax, mermaid, grid |
| composer | `composer.rs`, `composer/**` | `input.clj`, `keymap.clj`, `command_suggest.clj`, `file_picker.clj`, `file_suggest.clj`, `queue_tray.clj`, `composer_attachment_rail.clj`, `composer_attachments.clj`, `attachment_intake.clj` | 3,279 | `input`, `keymap`, `command_suggest`, `file_suggest`, `composer_attachment_rail`, `composer_attachments`, `composer_image_references`, `attachment_intake`, `queue_tray` | state, W0 text and wire; dialogs for transient host |
| modal | `modal.rs`, `modal/**` | `dialogs.clj`, `transient.clj`, `transient/validation.clj`, `components.clj` | 12,865 | `dialogs`, `dialog_background`, `docs_screenshots`, `transient`, `transient/validation`, `components` | state, W0 grid, theme and text |
| views | `views.rs`, `views/**` | `live_view.clj`, `human_input.clj`, `view_model.clj`, `view_materializer.clj`, `canvas_map.clj`, `scene_motion.clj`, `scene_raster.clj`, `time_axis.clj` | 9,916 | `live_view`, `live_panel`, `live_card`, `live_primitives`, `active_live`, `human_input`, `view_materializer`, `canvas_map`, `scene_motion`, `scene_raster` | state, modal, transcript shared rows, W0 wire and text |
| apps | `apps.rs`, `apps/**` | `app_surface.clj`, `app_surfaces.clj`, `app_model.clj`, `app_log.clj` | 4,726 | `app_model`, `app_surface`, `app_surfaces`, `app_media`, `review_decisions` | state, views, modal, media |
| team | `team.rs`, `team/**` | `agent_team.clj`, `notifications.clj`, `toasts.clj`, `background_popover.clj` | 3,598 | `agent_team`, `agent_name`, `agent_notifications`, `notifications`, `toasts`, `background_popover` | state, modal, views time-axis API |
| navigator | `navigator.rs`, `navigator/**` | `projects.clj`, `workspace.clj`, `session_export.clj` | 2,111 | `projects`, `session_navigator`, `sidebar_help`, `sidebar_selection_contrast`, `session_deletion`, `session_export`, `fork`, `session_metrics` | state, modal, W0 wire |
| settings | `settings.rs`, `settings/**` | `config.clj`, `provider.clj`, `mcp.clj`, `mcp_model.clj`, `presets.clj`, `oauth.clj`, `toggles.clj`, `automations.clj` | 2,940 | `config`, `provider`, `oauth`, `provider_reset`, `mcp`, `presets`, `models_setting`, `session_model_dialog`, `settings`, `toggles`, `automations`, `startup_no_provider`, `extensions_reload_event` | state, modal, W0 theme and wire |
| media | `media.rs`, `media/**` | `terminal_image.clj`, `picture.clj`, `gif.clj`, `video.clj`, `attachments.clj`, `artifact_inspector.clj`, `media.clj`, `external_opener.clj` | 3,734 | `terminal_image`, `video`, `attachments`, `artifact_inspector`, `external_opener` | state, modal, W0 terminal and wire |
| voice | `voice.rs`, `voice/**` | `voice_input.clj`, `voice_output.clj`, `voice_recorder.clj`, `recordings.clj` | 822 | `voice_input`, `voice_recorder`, `recordings` | state, modal, W0 wire |

## Boundaries

- **state:** Own `AppState`, `SessionState`, normalized actions, effect commands and the sole reducer. Move `chat/gateway-event->chunk` into an ingress adapter. Define selectors and test replay and repair before callers bind them.
- **shell:** Own the terminal event loop, process entry, frame buffer, focus routes, hit testing, header and footer. Register the view modules; their owners do not edit the shell.
- **transcript:** Own Activity and transcript rows, find, selection, scroll and copy text. Keep read-before/reveal and tail pinning. Export grids at the view boundary.
- **composer:** Own prompt edits, history controls, slash and file suggestions, staged chips and the queue tray. Emit actions; do not mutate a second turn queue.
- **modal:** Own modal restoration and capture, transient layout and focus, generic pickers, text and table dialogs, confirmation and command palette. Do not own the views passed to the host.
- **views:** Own the live panel, inline and recorded views, Ask controls, log search, canvas and scenes. Give apps and team the view layout API without a shell dependency.
- **apps:** Own app layout, opener, diff and review editor, map, log and action receipts. Keep gap repair in state ingress; consume local media commands.
- **team:** Own team dock, timeline and drill-down, background task band and notification cards. Keep task and agent state in the reducer.
- **navigator:** Own sidebar folding, paging, selectors and row menus; navigator and project/session/group dialog content; session export and import.
- **settings:** Own local preferences, settings panels, router and model picks, provider and MCP auth UX and automations. Use the modal host and wire API.
- **media:** Own capability-adapted images, thumbnails, downloads, viewer and video; host file, clipboard image, and opener effects. Never let a media decode block paint.
- **voice:** Own voice capture, recorder and speaker backends, recording picker and job UI.

## Merge order and gates

1. Merge the shared state and ingress adapter, then the modal and shell hosts. The shell can paint an empty frame until feature modules are ready. Keep a single owner for terminal I/O and a single owner for HTTP and event replay.
2. Start the transcript, composer, team, navigator, settings, media and voice work in parallel against those APIs. The views slice can use an interface for rich rows until the transcript merges. Merge apps after views and media. Avoid dependency cycles: state defines data and actions but never calls a painter; effects call feature services outside the reducer. Shell composes features but is not their library dependency.
3. For each slice run reference capture and compare with Rust at the same size, theme, clock and state. First cover a narrow and a wide terminal; add view-specific boundary sizes. Replay equivalent user actions in `tuidiff` and compare the last stable grid, plus each transition that the reference tests specify. Add no mock grid in place of a reference capture.
4. Test disconnect, replay, resize, paste and shutdown with multiple features open. Keep the existing executable available until the lead approves cutover. A fast paint is not proof of parity.
