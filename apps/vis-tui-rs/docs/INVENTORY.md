# Reference TUI inventory

Paths in the source table are relative to `apps/vis-tui/src/com/blockether/vis/tui/`. Test file names are relative to `apps/vis-tui/test/com/blockether/vis/tui/`. A **pure** row has no host or gateway I/O in the normal path; it can still write to a cell buffer or keep a local cache. An **effectful** row also reads a clock, calls an effect, or accesses host or gateway state. The target column names a logical Rust module. The slice owner can combine modules behind one interface.

## Source files

| Source | Lines | Purpose | I/O | Rust target | Main dependencies |
|---|---:|---|---|---|---|
| `agent_team.clj` | 2479 | Mirror the agent team and show its table, dock and timeline | Effectful | `vis-tui::team::agent_team` | contract/document, client, dialogs, interactions, keymap, presentation, …, Lanterna |
| `ansi.clj` | 123 | Parse SGR and paint its colored text | Pure | `vis-tui-text::ansi` | primitives, theme, Lanterna |
| `app_log.clj` | 297 | Filter and inspect debug log entries in a dialog | Pure | `vis-tui::apps::app_log` | dialogs, primitives, theme, Lanterna |
| `app_model.clj` | 1101 | Project app records, review threads and diff rows | Pure | `vis-tui::apps::app_model` | contract/app, primitives |
| `app_surface.clj` | 3045 | Lay out and run an app, including its diff, editor, log and map | Effectful | `vis-tui::apps::app_surface` | contract/app, app-log, app-model, app-surfaces, canvas-map, client, …, Lanterna |
| `app_surfaces.clj` | 283 | Select app placements, picker rows and reveal targets | Pure | `vis-tui::apps::app_surfaces` | contract/app, app-model |
| `artifact_inspector.clj` | 1036 | Read, download and inspect durable session artifacts | Effectful | `vis-tui::media::artifact_inspector` | app-model, attachments, client, dialogs, paths, primitives, …, Lanterna |
| `attachment_intake.clj` | 176 | Turn file drops, clipboard images and picker choices into intake items | Effectful | `vis-tui::composer::attachment_intake` | composer-attachments, attachments, file-picker, format, paths |
| `attachments.clj` | 652 | Identify file types, validate local files and label attachments | Effectful | `vis-tui::media::attachments` | charred.api, contract/document, format, paths |
| `automations.clj` | 317 | List, run, pause and remove automations and manage their secrets | Effectful | `vis-tui::settings::automations` | contract/wire, client, dialogs, input |
| `background_popover.clj` | 300 | Show background tasks and accept stop actions | Effectful | `vis-tui::team::background_popover` | dialogs, footer, frame, keymap, primitives, state, theme, Lanterna |
| `cancellation.clj` | 246 | Cancel workers and notify their listeners | Effectful | `vis-tui::state::cancellation` | — |
| `canvas_map.clj` | 1160 | Lay out canvas cards and route local camera and pointer actions | Pure | `vis-tui::views::canvas_map` | contract/document, primitives, Lanterna |
| `chat.clj` | 2065 | Project transcript rows, translate gateway events and run session requests | Effectful | `vis-tui::transcript::chat` | contract/activity, contract/gateway, contract/wire, client, content, composer-attachment-rail, … |
| `client.clj` | 3598 | Configure and authenticate HTTP, manage leases and read SSE | Effectful | `vis-tui-wire` | HTTP client, contract/activity, contract/gateway, contract/wire, cancellation, config, … |
| `columns.clj` | 245 | Measure and arrange cell columns | Pure | `vis-tui-text::columns` | — |
| `command_suggest.clj` | 180 | Filter slash commands and build completion hints | Pure | `vis-tui::composer::command_suggest` | — |
| `components.clj` | 1279 | Paint shared buttons, search bars, tooltips, help and context panels | Effectful | `vis-tui::modal::components` | contract/wire, client, interactions, dialogs, keymap, primitives, …, Lanterna |
| `composer_attachment_rail.clj` | 152 | Paint staged files, recordings and transcription status | Pure | `vis-tui::composer::composer_attachment_rail` | components, interactions, primitives, theme, format, Lanterna |
| `composer_attachments.clj` | 258 | Admit files and build wire attachments | Effectful | `vis-tui::composer::composer_attachments` | terminal-image, attachments, format, input, taoensso.telemere, filesystem |
| `config.clj` | 84 | Read, migrate and save local preferences | Effectful | `vis-tui::settings::config` | charred.api, paths, filesystem |
| `content.clj` | 139 | Build canonical content blocks and project their text | Pure | `vis-tui::transcript::content` | contract/content |
| `dialogs.clj` | 10260 | Host modal and transient views, pickers, settings and the navigator | Effectful | `vis-tui::modal::dialogs` | frame, input, keymap, ansi, primitives, render, …, Lanterna |
| `error.clj` | 35 | Format error values for display | Pure | `vis-tui::transcript::error` | contract/wire |
| `external_opener.clj` | 428 | Open files and URLs or reveal files in the host file manager | Effectful | `vis-tui::media::external_opener` | contract/wire, workspace, filesystem, host processes |
| `file_picker.clj` | 21 | Read and warm the gateway file index | Effectful | `vis-tui::composer::file_picker` | client |
| `file_suggest.clj` | 149 | Complete file mentions in the composer | Effectful | `vis-tui::composer::file_suggest` | input, file-picker |
| `footer.clj` | 1111 | Paint model, usage, limits, actions and echo status | Effectful | `vis-tui::shell::footer` | contract/gateway, client, app-surfaces, components, keymap, live-view, … |
| `form.clj` | 191 | Normalize iteration result cards and their wire display | Pure | `vis-tui::transcript::form` | util |
| `format.clj` | 343 | Format values, costs, durations and model names | Pure | `vis-tui-text::format` | util |
| `frame.clj` | 294 | Provide the screen layout, view graphics and resize operations | Effectful | `vis-tui::shell::frame` | Lanterna |
| `gif.clj` | 36 | Decode GIF frames through imaging | Pure | `vis-tui::media::gif` | com.blockether.imaging |
| `header.clj` | 338 | Paint the title, tabs, status and header actions | Pure | `vis-tui::shell::header` | agent-team, components, interactions, keymap, primitives, theme, header-model, Lanterna |
| `header_model.clj` | 165 | Calculate header slots, titles and project tabs | Pure | `vis-tui::shell::header_model` | util |
| `human_input.clj` | 1831 | Lay out Ask forms, their controls, focus and response values | Pure | `vis-tui::views::human_input` | columns, components, dialogs, input, markdown-layout, presentation, …, Lanterna |
| `input.clj` | 1287 | Read terminal keys and paste, edit input and access clipboards | Effectful | `vis-tui::composer::input` | contract/gateway, keymap, tty, format, workspace, taoensso.telemere, Lanterna, filesystem, host processes |
| `interactions.clj` | 78 | Label hit regions and store terminal pointer targets | Pure | `vis-tui::shell::interactions` | Lanterna |
| `iteration.clj` | 170 | Normalize iteration entries and project their status | Pure | `vis-tui::state::iteration` | — |
| `keymap.clj` | 720 | Load the shared key map and merge extension bindings | Pure | `vis-tui::composer::keymap` | contract/document, app-surfaces, header-model, Lanterna |
| `live_view.clj` | 4370 | Apply live pane state and paint controls, logs, canvases and scenes | Effectful | `vis-tui::views::live_view` | charred.api, app-model, view-model, client, components, interactions, …, Lanterna |
| `main.clj` | 152 | Parse CLI flags and start the terminal client | Effectful | `vis-tui::shell::main` | client, screen, voice-recorder, Java Sound |
| `markdown_layout.clj` | 2352 | Lay out Markdown, source highlighting and diagram fences | Pure | `vis-tui-text::markdown` | mermaid, markers, primitives, presentation, Lanterna |
| `markers.clj` | 234 | Encode and remove zero-width paint marks | Pure | `vis-tui-text::markers` | primitives, Lanterna |
| `mcp.clj` | 445 | Show and edit MCP servers and run browser sign-in | Effectful | `vis-tui::settings::mcp` | client, dialogs, mcp-model, oauth, Lanterna |
| `mcp_model.clj` | 136 | Project status and commands from a server row | Pure | `vis-tui::settings::mcp_model` | — |
| `media.clj` | 56 | Write temporary media and open or play it | Effectful | `vis-tui::media` | client, external-opener, voice-output, filesystem |
| `mermaid/canvas.clj` | 452 | Measure and paint base diagram cells | Pure | `vis-tui-mermaid::canvas` | primitives |
| `mermaid/charts.clj` | 1288 | Lay out terminal plots and charts | Pure | `vis-tui-mermaid::charts` | mermaid.canvas |
| `mermaid/gitgraph.clj` | 294 | Lay out commit lanes and revision labels | Pure | `vis-tui-mermaid::gitgraph` | mermaid.canvas |
| `mermaid/graph.clj` | 1457 | Parse and route graph links and place nodes | Pure | `vis-tui-mermaid::graph` | mermaid.canvas, primitives |
| `mermaid/graphs.clj` | 1082 | Parse and compose box-and-link diagram types | Pure | `vis-tui-mermaid::graphs` | mermaid.canvas, mermaid.graph |
| `mermaid/railroad.clj` | 469 | Parse grammar rules and paint railroad tracks | Pure | `vis-tui-mermaid::railroad` | mermaid.canvas |
| `mermaid/sequence.clj` | 609 | Lay out messages and lifelines for sequence diagrams | Pure | `vis-tui-mermaid::sequence` | mermaid.canvas |
| `mermaid/trees.clj` | 472 | Paint outline, mind map and tree diagrams | Pure | `vis-tui-mermaid::trees` | mermaid.canvas |
| `mermaid.clj` | 173 | Dispatch diagram fences and apply the title and theme | Pure | `vis-tui-mermaid` | mermaid.canvas, mermaid.charts, mermaid.gitgraph, mermaid.graphs, mermaid.railroad, mermaid.sequence, mermaid.trees |
| `model_footer.clj` | 94 | Project the current model identity for the footer | Effectful | `vis-tui::shell::model_footer` | client, keymap, state |
| `notifications.clj` | 419 | Manage timed and persistent notification lanes and listeners | Effectful | `vis-tui::team::notifications` | taoensso.telemere, util |
| `oauth.clj` | 206 | Receive the browser callback and complete sign-in | Effectful | `vis-tui::settings::oauth` | contract/oauth-page, external-opener, JDK HTTP server |
| `paths.clj` | 185 | Resolve runtime paths and open a process log | Effectful | `vis-tui::shell::paths` | filesystem |
| `picture.clj` | 261 | Size, decode and display pictures in terminal cells | Effectful | `vis-tui::media::picture` | com.blockether.imaging, contract/view, Lanterna |
| `presentation.clj` | 1711 | Parse Markdown and project canonical content | Pure | `vis-tui-text::presentation` | contract/wire, util, CommonMark |
| `presets.clj` | 134 | Build settings preset values and slot selectors | Effectful | `vis-tui::settings::presets` | contract/wire, client, paths |
| `primitives.clj` | 860 | Write and measure cells and cache drawing operations | Pure | `vis-tui::shell::primitives` | Lanterna |
| `progress.clj` | 602 | Build live turn progress from ordered chunks | Pure | `vis-tui::transcript::progress` | form, content, iteration, util |
| `projects.clj` | 2004 | Paint and navigate the project sidebar and its row menus | Pure | `vis-tui::navigator::projects` | components, dialogs, header-model, input, interactions, keymap, …, Lanterna |
| `provider.clj` | 1148 | Pick models and configure, authenticate and remove providers | Effectful | `vis-tui::settings::provider` | client, dialogs, oauth, primitives, state, Lanterna |
| `provider_error.clj` | 27 | Project gateway provider errors for display | Pure | `vis-tui::transcript::provider_error` | — |
| `queue_tray.clj` | 336 | Lay out queued turns and their controls | Pure | `vis-tui::composer::queue_tray` | contract/gateway, interactions, keymap, primitives, render, theme, Lanterna |
| `recordings.clj` | 104 | Read and cache a session's audio attachments | Effectful | `vis-tui::voice::recordings` | client, terminal-image |
| `render.clj` | 11528 | Lay out and paint transcript, Activity and tool results | Effectful | `vis-tui::transcript::render` | contract/activity, contract/app, contract/gateway, contract/wire, ansi, app-surfaces, …, Lanterna |
| `rich_components.clj` | 511 | Lay out shared rich Activity and Live View rows | Pure | `vis-tui::transcript::rich_components` | ansi, client, markdown-layout, primitives, theme |
| `scene_motion.clj` | 131 | Interpolate scene poses and time steps | Pure | `vis-tui::views::scene_motion` | contract/view |
| `scene_raster.clj` | 382 | Project a scene mesh onto terminal cells | Pure | `vis-tui::views::scene_raster` | contract/view |
| `screen.clj` | 12954 | Coordinate the terminal lifecycle, input, frame and gateway effects | Effectful | `vis-tui::shell::screen` | contract/config, contract/gateway, client, artifact-inspector, attachments, attachment-intake, …, Lanterna, filesystem |
| `scroll.clj` | 384 | Track scroll intent, easing and tail position | Pure | `vis-tui::transcript::scroll` | — |
| `selection.clj` | 430 | Calculate mouse selection and copy ranges | Pure | `vis-tui::transcript::selection` | markers |
| `session_export.clj` | 80 | Name, read and write session export files | Effectful | `vis-tui::navigator::session_export` | paths, filesystem |
| `shared_theme.clj` | 1328 | Define theme data, aliases, palette and settings roles | Pure | `vis-tui-theme::palette` | util |
| `state.clj` | 8899 | Reduce application actions and perform their side effects | Effectful | `vis-tui::state` | client, app-model, contract/gateway, contract/document, contract/wire, contract/view, …, Lanterna |
| `system_theme.clj` | 101 | Detect the system color scheme outside terminal reports | Effectful | `vis-tui::shell::system_theme` | external-opener, host processes |
| `table.clj` | 441 | Size and paint table rows and read CSV text | Pure | `vis-tui-text::table` | primitives, theme |
| `terminal_image.clj` | 852 | Probe graphics support and display, crop and cache images | Effectful | `vis-tui::media::terminal_image` | paths, com.blockether.imaging, attachments, format, primitives, Lanterna, filesystem |
| `theme.clj` | 558 | Apply an effective theme to terminal color roles | Pure | `vis-tui-theme` | contract/gateway, shared-theme, Lanterna |
| `time_axis.clj` | 20 | Select labels on a time axis | Pure | `vis-tui::views::time_axis` | — |
| `toasts.clj` | 400 | Lay out and paint notification cards and link targets | Pure | `vis-tui::team::toasts` | interactions, presentation, primitives, theme |
| `toggles.clj` | 470 | Register, validate and mirror dynamic setting values | Pure | `vis-tui::settings::toggles` | contract/toggle |
| `transient/validation.clj` | 191 | Validate transient specs, items and host data | Pure | `vis-tui::modal::validation` | — |
| `transient.clj` | 1135 | Lay out and handle keyed transient bands | Pure | `vis-tui::modal::transient` | primitives, theme, transient.validation |
| `tty.clj` | 162 | Buffer writes to the real terminal and send other output to logs | Effectful | `vis-tui::shell::tty` | util, filesystem |
| `util.clj` | 227 | Provide clocks, strings, hashing and other leaf helpers | Effectful | `vis-tui::shell::util` | — |
| `video.clj` | 413 | Probe and decode video and schedule inline frames | Effectful | `vis-tui::media::video` | com.blockether.imaging, terminal-image, Lanterna |
| `view_materializer.clj` | 1951 | Apply live view patches to the local view model | Pure | `vis-tui::views::view_materializer` | contract/app, contract/document, contract/view, contract/wire |
| `view_model.clj` | 71 | Project view requests and results from the wire | Pure | `vis-tui::views::view_model` | contract/view, contract/wire |
| `virtual.clj` | 2274 | Measure visible transcript rows, cache heights and retain anchors | Effectful | `vis-tui::transcript::virtual` | form, render, agent-team, markdown-layout, presentation |
| `voice_input.clj` | 244 | Capture a mic recording and request transcription | Effectful | `vis-tui::voice::voice_input` | client, voice-output, voice-recorder, taoensso.telemere |
| `voice_output.clj` | 215 | Play local audio and request gateway synthesis | Effectful | `vis-tui::voice::voice_output` | client, taoensso.telemere, Java Sound, host processes |
| `voice_recorder.clj` | 259 | Record WAV through Java Sound or a host command | Effectful | `vis-tui::voice::voice_recorder` | Java Sound, host processes |
| `workspace.clj` | 27 | Resolve the active workspace and working directories | Effectful | `vis-tui::navigator::workspace` | — |

## Screens, panes and overlays

The last column names reference test suites, not a claim that each feature has a pixel golden. Some suites check state or intercept the dialog call. Capture with `capture.clj` and `terminals.clj` when a suite does not paint the entire surface.

| Surface | Reference functions | Tests (`*_test.clj`) |
|---|---|---|
| Frame and transcript | `screen.clj:render-frame-content!,render-frame!,render-scroll-frame!,render-live-bubble-frame!`; `frame.clj:layout` | `frame`, `screen`, `shell_gallery`, `docs_screenshots` |
| Header title and project tabs; active, hover, close and copy ID | `header.clj:draw-header!,draw-header-band!,header-actions-component`; `header_model.clj:project-tabs` | `header`, `screen`, `projects` |
| Header action chips, team badge, recorder or channel status | `header.clj:header-action-chips,latest-channel-status`; `agent_team.clj:header-segments` | `header`, `agent_team`, `voice_input` |
| Footer/echo: model, tokens, cost, provider limits/reset, goal, Git and action hints | `footer.clj:draw-footer!,draw-echo-area!,build-segments,build-limits-segments,goal-time`; `model_footer.clj:segments` | `footer`, `goal_usage_footer`, `model_footer`, `provider_reset` |
| Transcript user, assistant, live, stopped, failed or completed turn; Activity records, cards and progress | `render.clj:progress->lines-data,format-answer-with-thinking-data*,paint-activity-row!,paint-code-row!`; `virtual.clj:card-rows` | `render`, `rich_activity`, `cancelled_gallery`, `shell_gallery`, `transcript_lifecycle`, `block_fixtures` |
| Transcript search, text selection and jump-to-bottom | `screen.clj:paint-search-bar!,paint-search-hits!,paint-selection!,paint-jump-bottom!`; `components.clj:find-bar!` | `screen`, `scroll`, `selection`, `components` |
| Help and context/tasks overlays | `components.clj:help-overlay!,context-overlay!`; `screen.clj:paint-side-areas!` | `components`, `screen`, `sidebar_help` |
| Zen center column and left/right images | `screen.clj:zen-column,zen-margin-boxes,paint-zen-art!,toggle-zen-mode!` | `screen`, `settings` |
| Loading state and subagent wait pane | `screen.clj:paint-content-loading!,paint-agent-wait!`; `agent_team.clj:wait-line` | `screen`, `agent_team`, `active_live` |
| Composer, slash and @ menus, staged file/voice rail and proxy focus | `screen.clj:paint-composer!,draw-bottom-chrome!,paint-attachment-rail!`; `composer_attachment_rail.clj:draw!`; `command_suggest.clj:suggestions`; `file_suggest.clj:suggestions` | `input`, `command_suggest`, `file_suggest`, `composer_attachment_rail`, `composer_attachments` |
| Queued turn tray and pause/undo controls | `queue_tray.clj:lines,draw-line!`; `screen.clj:queue-focus-view` | `queue_tray`, `state`, `screen` |
| Team dock, timelines, team details and child card | `agent_team.clj:draw-dock!,dock-lines,card,component,show!` | `agent_team`, `agent_name`, `council_transcript`, `team_event` |
| Background task popover and stop buttons | `background_popover.clj:show!,measure`; `screen.clj:show-background-tasks!` | `background_popover`, `footer` |
| Toast cards, pager, links and global/session lanes | `toasts.clj:layout,cards`; `screen.clj:paint-toasts!,paint-global-toast!`; `notifications.clj:lane` | `toasts`, `notifications`, `agent_notifications`, `screen` |
| Project sidebar, inline add/directory and search fields, paging footer | `projects.clj:paint!,paint-add-field!,paint-search-field!,paint-footer!`; `screen.clj:show-project-search-page!` | `projects`, `sidebar_help`, `sidebar_selection_contrast`, `screen` |
| Sidebar row/help menus and session detail/metrics | `screen.clj:sidebar-row-menu!,sidebar-menu!,show-session-details!`; `projects.clj:row-menu-items` | `projects`, `sidebar_help`, `session_metrics` |
| Session navigator and its preview, scope tabs and export/import menus | `dialogs.clj:navigator-dialog!,draw-navigator-preview!,draw-navigator-scope-controls!`; `screen.clj:show-session-picker!` | `session_navigator`, `dialogs`, `session_export`, `fork`, `session_deletion` |
| Live view inline entry, panel, tab, fold, recorded view and log search | `live_view.clj:paint-inline-entry!,paint-panel!,paint-panel-tabs!,log-search-plan,recorded-pane`; `screen.clj:live-panel-key!,live-log-search-key!` | `live_card`, `live_panel`, `live_view`, `active_live` |
| Live dialog overlay, interrupt note and command menu | `screen.clj:live-dialog-overlay,live-dialog-key!,choose-live-menu!,live-stop-key!`; `live_view.clj:stop-prompt` | `live_view`, `live_panel`, `screen` |
| Ask form and inline control menus | `human_input.clj:paint!,form-rows,band-rows,open-menu` | `human_input`, `screen` |
| App picker, inline attachment, app panel and standalone app | `screen.clj:app-picker!,paint-app-pane!`; `app_surfaces.clj:picker-items,chat-band,panel-content`; `app_surface.clj:show-app!,component` | `app_surfaces`, `app_surface`, `live_panel` |
| App diff, review threads/editor, log, command and node menus, dialog overlay | `app_surface.clj:paint-surface!,paint-editor!,paint-key-menu!,paint-node-menu!,paint-dialog-overlay!`; `app_log.clj:rows` | `app_surface`, `app_model`, `review_decisions` |
| Canvas/map explorer, outline, minimap and scene | `app_surface.clj:show-transcript-map!`; `canvas_map.clj:positioned`; `live_view.clj:paint-scene!`; `scene_raster.clj:raster` | `canvas_map`, `app_surface`, `live_view`, `scene_motion`, `scene_raster` |
| Attachment inspector, image viewer/comparison and downloads | `artifact_inspector.clj:show!,inspector-modal-component`; `screen.clj:show-app-pictures!,paint-inspector-images!,paint-modal-images!`; `picture.clj:panes` | `artifact_inspector`, `terminal_image`, `app_media`, `attachments` |
| Settings rows, details and theme picker | `dialogs.clj:settings-dialog!,settings-details-dialog!,theme-picker!,load-settings-inventory!` | `settings`, `dialogs`, `agent_name`, `models_setting`, `dialog_background` |
| Session model, providers, reasoning, auth and provider setup transients | `dialogs.clj:model-picker!`; `provider.clj:choose-model-transient!,show-provider-status!,provider-transient!,authenticate-provider!,add-provider-transient!,reset-provider-limits!` | `provider`, `provider_reset`, `session_model_dialog`, `startup_no_provider` |
| MCP inventory, edit, test and sign-in; automations and run history | `mcp.clj:save-server!,run-action!,authorize!`; `automations.clj:show!` | `mcp`, `automations` |
| Standalone HTML terminal preview and media layers | `screen.clj:run-chat! (HTML backend)`; `build/vis_tui/review.clj` | `html_backend`, `build review` |
| Audio diagnostics, microphone status, recordings and playback | `main.clj:check-audio!`; `voice_input.clj:start-recording!`; `voice_output.clj:play-file!`; `recordings.clj:session-recordings` | `voice_input`, `voice_recorder`, `recordings` |

### Public dialog entry points

All names in the first column are in `dialogs.clj`. `—` means no direct test reference; use a feature-level trace or a new golden. The other public functions in this namespace are layout, paint, input, or inventory helpers, not separate dialogs.

| Function | Surface | Direct reference tests |
|---|---|---|
| `session-metrics-dialog!` | Usage table and period selectors | `projects_test.clj`, `session_metrics_test.clj` |
| `table-view-dialog!` | Table with scroll and paging | `dialog_background_test.clj` |
| `list-dialog!` | List picker; often a feature-specific entry point | `active_live_test.clj`, `automations_test.clj`, `dialog_background_test.clj`, `dialogs_test.clj`, `session_model_dialog_test.clj` |
| `select-dialog!` | Single choice list | `agent_team_test.clj`, `automations_test.clj`, `dialogs_test.clj`, `mcp_test.clj`, `projects_test.clj`, `screen_test.clj` |
| `multi-select-dialog!` | Multiple choice list | `dialog_background_test.clj`, `dialogs_test.clj` |
| `text-view-dialog!` | Read-only text modal | `dialog_background_test.clj`, `mcp_test.clj`, `provider_test.clj`, `screen_test.clj` |
| `log-view-dialog!` | Log reader with retention, tail and search | `dialog_background_test.clj`, `dialogs_test.clj` |
| `text-input-dialog!` | Single or multiline text and secret entry | `active_live_test.clj`, `dialog_background_test.clj`, `mcp_test.clj`, `projects_test.clj`, `provider_test.clj`, `screen_test.clj` |
| `confirm-dialog!` | Confirmation buttons and default focus | `automations_test.clj`, `dialog_background_test.clj`, `dialogs_test.clj`, `mcp_test.clj`, `projects_test.clj`, `provider_test.clj` |
| `embed-transient!` | Host an inline band in an open dialog | `dialogs_test.clj` |
| `mini-read!` | Read a value inline in a band | `settings_test.clj` |
| `region-option-reader` | Dynamic options inside a band region | — |
| `band-questions` | Collect a sequence of values in one band | `dialogs_test.clj`, `mcp_test.clj`, `provider_reset_test.clj`, `provider_test.clj` |
| `transient-dialog!` | Generic keyed transient in a modal | `dialog_background_test.clj`, `dialogs_test.clj`, `provider_test.clj` |
| `settings-dialog!` | Settings inventory and scoped editors | `agent_name_test.clj`, `dialog_background_test.clj`, `dialogs_test.clj`, `provider_test.clj`, `screen_test.clj`, `settings_test.clj` |
| `session-picker-dialog!` | Simple session picker | `dialog_background_test.clj`, `dialogs_test.clj` |
| `navigator-dialog!` | Full session browser with preview | `dialog_background_test.clj`, `dialogs_test.clj`, `live_panel_test.clj`, `screen_test.clj`, `session_navigator_test.clj` |
| `session-band!` | Session choice in a band | `dialogs_test.clj` |
| `prefix-band!` | Command groups while a prefix chord is held | `live_panel_test.clj`, `transient_test.clj` |
| `searchable-select!` | Search field with choice list | `projects_test.clj` |
| `command-palette!` | Search and run a command | — |
| `model-picker!` | Session model and router choice | `session_model_dialog_test.clj` |
| `text-viewer-dialog!` | Scrollable text viewer | `dialog_background_test.clj`, `dialogs_test.clj`, `provider_test.clj` |
| `markdown-viewer-dialog!` | Styled Markdown viewer | `automations_test.clj`, `dialog_background_test.clj`, `dialogs_test.clj` |
| `live-input-value!` | Read a value for a live control | `dialogs_test.clj` |

## Keys

`keymap.clj` reads `schema/keymap.json`; this table is a map of that revision, not a second catalog for Rust. `input/resolve-prefix-key` and `resolve-group-key` resolve chords; `screen/chat-keystroke!` handles the action, invokes its feature, or dispatches the same-named state event. Use `keymap_test.clj`, `input_test.clj` and `screen_test.clj` to check the registry and context precedence. In dialogs the picker or band owns the key until it exits.

| Prefix group | Key | Handler |
|---|---|---|
| Session | `C-x s` | `keymap/prefix-group-for`, `dialogs/prefix-band!` |
| Group | `C-x g` | `keymap/prefix-group-for`, `dialogs/prefix-band!` |
| Model | `C-x m` | `keymap/prefix-group-for`, `dialogs/prefix-band!` |
| View | `C-x b` | `keymap/prefix-group-for`, `dialogs/prefix-band!` |
| Attachments | `C-x a` | `keymap/prefix-group-for`, `dialogs/prefix-band!` |
| Voice | `C-x v` | `keymap/prefix-group-for`, `dialogs/prefix-band!` |
| Queue | `C-x q` | `keymap/prefix-group-for`, `dialogs/prefix-band!` |
| Agents | `C-x t` | `keymap/prefix-group-for`, `dialogs/prefix-band!` |
| Extensions | `C-x e` | `keymap/prefix-group-for`, `dialogs/prefix-band!` |

| Chord | Verb | Shown when |
|---|---|---|
| `C-x h` | `toggle-help` | always |
| `C-x s n` | `new-session` | always |
| `C-x s s` | `show-sessions` | always |
| `C-x s r` | `rename-session` | always |
| `C-x s d` | `delete-session` | always |
| `C-x s a` | `archive-session` | always |
| `C-x s f` | `fork-session` | has-turns |
| `C-x s t` | `fork-at-turn` | has-turns |
| `C-x s m` | `session-group` | always |
| `C-x s u` | `session-metrics` | always |
| `C-x s e` | `export-session` | has-turns |
| `C-x s i` | `import-session` | always |
| `C-x g n` | `group-new` | always |
| `C-x g r` | `group-rename` | has-group |
| `C-x g c` | `group-recolour` | has-group |
| `C-x g s` | `group-settings` | has-group |
| `C-x g a` | `group-archive` | has-group |
| `C-x g d` | `group-delete` | has-group |
| `C-x m m` | `cycle-model` | always |
| `C-x m c` | `pick-model` | always |
| `C-x m r` | `pick-reasoning` | always |
| `C-x m f` | `cycle-codex-speed` | codex |
| `C-x m l` | `cycle-verbosity` | always |
| `C-x m t` | `toggle-thinking-summary` | always |
| `C-x m p` | `providers` | always |
| `C-x b f` | `search-open` | always |
| `C-x b j` | `recenter` | always |
| `C-x b z` | `toggle-detail-labels` | always |
| `C-x b Z` | `toggle-zen-mode` | always |
| `C-x b p` | `live-panel` | has-panel |
| `C-x b o` | `session-apps` | has-apps |
| `C-x b w` | `switch-project` | always |
| `C-x b a` | `toggle-agent-dock` | always |
| `C-x b l` | `toggle-agent-timeline` | always |
| `C-x b b` | `background-tasks` | has-background |
| `C-x b s` | `background-stop-all` | has-background |
| `C-x a a` | `pick-file` | always |
| `C-x a i` | `focus-attachments` | always |
| `C-x a v` | `view-images` | image-viewer |
| `C-x a o` | `open-newest-image` | has-images |
| `C-x a p` | `play-recording` | has-recordings |
| `C-x v v` | `toggle-voice-recording` | always |
| `C-x v c` | `toggle-voice-conversation` | always |
| `C-x q s` | `queue-send-all-now` | always |
| `C-x q e` | `queue-edit` | always |
| `C-x t t` | `agent-team` | has-agents |
| `C-x t b` | `agent-parent` | child-session |

| Structural or local keys | Owner and action |
|---|---|
| `C-x p`, `C-x C-p`, `M-x` | `input/palette-trigger?` or `resolve-prefix-key`; `dialogs/command-palette!` |
| `C-x TAB` / reverse TAB | `input/resolve-prefix-key`: toggle all transcript details |
| `C-x` then Session then Backspace/Delete | `input/resolve-group-key`: delete session alias; confirm in shell |
| Queue group then `1`–`9`; Agents group then `1`–`9` | `input/resolve-group-key`: mark queued row for next iteration or open numbered child |
| Extension keys | `keymap/merge-keybindings`, `keymap/subgroup-for`, `input/resolve-group-key`, `screen/chat-keystroke!`: bind fetched session keys, keep exact-case precedence, refuse collisions and reserved `g`/digits; run command or binding route |
| `C-c` | `input/handle-key`: exit on empty draft, otherwise clear draft |
| `C-g` or Esc | `input/normalize-abort-key`, `screen/chat-input-step!`, `dialogs/normalize-modal-key`: leave current scope, clear draft, or cancel a running turn when the prompt is empty |
| `C-o` | `screen/chat-input-step!`: move focus through visible sidebar, chat and side pane |
| `C-l`, `M->`, `C-End`; `M-<`; PageUp/Down, `M-v`/`C-v` | `input/handle-key`: jump to latest (recenter), go to top, or page transcript respectively |
| `C-a/e/b/f/p/n/k/u/w/d/t` | Lanterna `TextEditKeymap`, called by `input/handle-key` and input widgets: move, kill, delete, transpose. Up/down can be routed to history by the composer. |
| `M-b/f` and terminal Option-arrow word sequences | `input/handle-key`: move by word |
| Enter, Shift/Alt+Enter | `input/handle-key`: submit or add newline |
| Backspace, arrows, Home/End, Up/Down, Alt+Shift+Up/Down | `input/handle-key`: edit or move, navigate history, or open session navigator |
| TAB / reverse TAB | `screen/chat-keystroke!`: suggestions and contextual focus; ignored by base editor; `human-input/key->event` moves stops |
| F3 / F4 | `screen/chat-input-step!`: live view controls and transcript map |
| Queue focus Up/Down, Shift+Up/Down or `K/J`, Enter, Backspace/Delete, Esc, Space, `s/l/u` | `input/queue-focus-event`: select, reorder, edit, remove, blur, mark, send next/send later, undo |
| Ask form, log search, live panel, board and interrupt note | `human-input/key->event`, `screen/live-log-search-key!`, `live-panel-key!`, `live-board-move-key!`, `live-stop-key!`: focus traversal, search, fold, move and stop according to active view |
| App dialog, map, editor and menus | `app-surface/handle-key`, `map-key`, `dialog-key`, `menu-key`, `node-menu-key`: use focus or app-provided shortcuts, edit, save and submit |
| Keyed bands and modal controls | `transient/run!`, `dialogs/run-modal!` and the component key function: use each item's declared key; close on Esc/C-g; keep editable-field and confirmation focus rules first |

### Keys owned by the active surface

Dynamic controls can supply their own accelerators. Use the same parsed value to print and dispatch such a key; do not generate a binding from its painted label. This table names fixed keys outside the shared registry. The exact guards (typing, modifier state, selected row, and visible region) stay with the handler.

| Surface | Handler | Fixed keys and routes |
|---|---|---|
| Ask form | `human-input/key->event`, `form-event` | Esc cancels if allowed. Enter acts on the focused control or inserts in multiline text. C-Enter, M-Enter or C-s submits. Tab, reverse Tab and Up/Down move focus; Left/Right, Home/End and page keys adjust the active control; Backspace/Delete edit. |
| Context, live viewer and board | `screen/live-panel-key!`, `live-board-move-key!`, `live-log-search-key!`, `live-stop-key!` | Up/Down select a view; Left/Right fold or unfold it. Enter opens controls. Tab moves between owners. Esc closes. Left/Right move between board lanes in board mode. Log search reads Enter/Esc and page keys; armed stop owns note input before the composer. |
| Map | `app-surface/map-key` | Arrows or `h/j/k/l` pan; `+`/`=` and `-` zoom; `0`/Home fit; `r`/End reset; Tab and reverse Tab cycle cards; Enter opens card; F4/Esc close. |
| App log | `app-log/handle-key` | Up/Down and Home/End select; `f` changes filter; Enter expands a row; Esc closes. |
| App menu and dialog | `app-surface/menu-key`, `dialog-key`, `node-menu-key` | Menu chords dispatch app commands when their scope permits. Arrows, Home/End and Enter navigate node options. Tab/reverse Tab move between controls; Esc backs out. |
| Background popover | `background-popover/on-key` | Up/Down move; `x` stops the selected task. Enter opens its view or output. `C-x b s` opens stop-all confirmation, with Enter to confirm and Esc to dismiss. Esc or `C-x b b` closes the popover. |
| Confirmation | `dialogs/confirm-dialog!` | `y`/`n` select a result; Left/Right or Tab changes button focus; Enter accepts, Esc cancels. |
| Settings | `dialogs/settings-dialog!` | F1 opens row details; Up/Down, PageUp/Down and Home/End move in the list. Enter opens/changes a row. Arrow keys, Backspace and typed characters also feed the current field, not the list, when it owns focus. |
| Navigator and pickers | `dialogs/navigator-dialog!`, `select-modal-component`, `session-picker-dialog!` | Arrows and page keys select pages/items; Enter opens and Esc closes. Backspace edits search. Navigator owns its scope, direct command and row menu keys; picker direct keys are declared by item. See `navigator-dialog!` and `navigator-search-scope-controls-test`. |

### Sidebar keys

`keymap/sidebar-commands` owns the labels. `projects/key-action` and `projects/char-action` resolve them; `screen/project-sidebar-key!` runs them. Inline search and folder fields take editing keys first.

| Key | Action |
|---|---|
| `Enter` | Open the row (`:open`) |
| `n` | Start a session here (`:new-session`) |
| `y` | Copy the session id (`:copy-session-id`) |
| `G` | Create a group (`:new-group`) |
| `a` | Add a project (`:add-project`) |
| `p` | Use the project (`:use-project`) |
| `F` | Change the project folder (`:change-folder`) |
| `s` | Open settings for the row (`:settings`) |
| `Space` | Select or clear a session or project (`:select`) |
| `m` | Move sessions to a group (`:move`) |
| `u` | Take sessions out of a group (`:ungroup`) |
| `d` | Show session details (`:details`) |
| `e` | Export the session to a file (`:export`) |
| `i` | Import a session from a snapshot (`:import`) |
| `f` | Star or unstar a session (`:star`) |
| `R` | Rename the row (`:rename`) |
| `c` | Change the group colour (`:recolour`) |
| `A` | Archive or restore the row (`:archive`) |
| `v` | Show or hide archived sessions (`:show-archived`) |
| `V` | Show or hide archived groups (`:show-archived-groups`) |
| `D` | Delete the row (`:delete`) |
| `N` | Rename the session's group (`:rename-group`) |
| `S` | Open the session's group settings (`:group-settings`) |
| `H` | Archive or restore the session's group (`:archive-group`) |
| `X` | Delete the session's group (`:delete-group`) |
| `+` | Add a group, session or project here (`:add-here`) |
| `/` | Search sessions (`:search`) |
| `r` | Reload projects (`:refresh`) |
| `C-h / ?` | Open this menu (`:help`) |
| `Esc · Tab` | Return to the chat (`:back`) |
| `C-o` | Move to the next area (`:areas`) |
| `C-x b w` | Hide the sidebar (`:hide`) |
| `↑ ↓ · C-p C-n` | Move between rows (`:rows`) |
| `← →` | Fold or unfold the row (`:fold`) |
| `PgUp PgDn · Home End` | Jump a page or to an end (`:jump`) |

## Mouse and pointer routing

`screen/read-chat-input!` and `dialogs/read-modal-input!` get events from Lanterna's shared coalescer. `screen/chat-input-step!` translates from full-screen coordinates to chat coordinates when the sidebar is open. It picks the active modal/form/pane before the base dispatcher. `interactions/create-hit-map` ties a hit to the painted frame; test hits on the same grid that supplies the geometry. Wheel batches keep their axis and modifiers. Never reinterpret horizontal wheel as vertical, or re-order a following key behind a wheel burst.

| Gesture or hit | Handler and effect | Reference suites |
|---|---|---|
| Move / hover / leave | `screen/chat-mouse-key!`, `chat-mouse-overlay!`, `projects/key-action`, `dialogs/update-modal-close-hover!`: update only the hit region whose hover changed; repaint its row | `screen`, `dialogs`, `projects`, `interactions` |
| Wheel over transcript, task/context overlay, live pane or agent dock | `screen/chat-mouse-key!`, `chat-mouse-overlay!`, `smooth-wheel!`; each region uses its own scroll state and inertia; stop at that region's end | `screen`, `scroll`, `live_panel`, `agent_team` |
| Scrollbar track press and thumb drag | `screen/chat-mouse-key!` with Lanterna `ScrollBar`: jump on track; drag with preserved grip, map proportion to scroll offset | `screen`, `scroll` |
| Transcript press, double-click, drag, edge auto-scroll, release | `screen/chat-mouse-press!`, `chat-mouse-key!`, `chat-mouse-release!`, `selection/selected-ranges`: arm a row, choose a line on double-click, extend across off-screen rows, copy selected virtual document on release | `screen`, `selection`, `message_links` |
| Click on link, image, file, table or artifact | `screen/open-click-target!`, `chat-mouse-press!`, `chat-mouse-release!`: route to external opener, media or table/modal; do not activate at the end of a selection drag | `screen`, `external_opener`, `terminal_image`, `artifact_inspector` |
| Press or release-only event on an action | `screen/chat-mouse-press!` / `chat-mouse-release!`: tab switch, copy ID, fork at turn, help/tasks/search, limits/model/reasoning/thinking, latest, attachment remove/inspect, queue send/send-all/edit, toast close/next/link, agent toggle/timeline/open | `screen`, `header`, `footer`, `queue_tray`, `toasts`, `agent_team` |
| Activity rows and their attached controls | Same handlers: expand details, copy a disclosure, page/search Activity, or switch preview; do not let the parent copy region mask the control | `rich_activity`, `screen`, `shell_gallery` |
| Live panel, app and input controls | `screen/chat-mouse-key!`, `app-pane-map-mouse!`, `app-pane-click!`, `human-input-key!`, `app-surface/handle-key`: focus pane, expand/minimize/restore/reopen/close, select tab/row, search or page logs, edit, open menu, activate button/media, pan/zoom canvas, answer Ask | `live_panel`, `live_view`, `app_surface`, `canvas_map`, `human_input` |
| Sidebar click, fold, select, scroll, and row action | `projects/click-focus`, `key-action`, `screen/project-sidebar-key!`: focus or move cursor, browse folders, choose a row, fold/unfold, page and open row menu | `projects`, `sidebar_help`, `screen` |
| Modal click, wheel, range, scroll, drag or close | `dialogs/read-modal-input!`, `select-pointer`, `navigator-dialog!`, `settings-dialog!`, `modal-close-click?`, `transient/run!`; preserve press/release pairing and swallow underlying hits | `dialogs`, `dialog_background`, `session_navigator`, `transient`, `settings` |
| Background task rows and stop-all chip | `background-popover/on-key`, `show!`: stop selected task or all; outside input exits the band | `background_popover`, `footer` |

## Settings, preferences and local files

`VIS_HOME` (or JVM `vis.home` in the reference) replaces `~/.vis`. The terminal owns only its JSON preferences and local caches. It must not write the gateway database, host config, or credentials directly.

| Setting or state | Owner and persistence | Read/write sites |
|---|---|---|
| `theme_name` (`auto`), `show_code` (`true`), `summarize_steps` (`true`), `zen_mode` (`false`), `zen_left_image` and `zen_right_image` (unset) | `~/.vis/tui/config.json` | `state/default-settings`, `load-persisted-settings`, `persist-settings!`; `dialogs/settings-dialog!`; `screen/toggle-zen-mode!` |
| Old language-specific code-visibility key, `toggles` (old) | Same file; rename the old key if the current one is absent; discard the legacy toggle map on write | `config/migrate-preferences`, `update!`; preserve unknown preferences and atomically replace the file |
| Pending provider limit reset IDs | Same file under `provider_reset_attempts[base URL][provider][account]`; save before request, reuse on uncertain result, remove only on a known reply | `client/reset-attempt-path`, `pending-provider-reset?`, `reset-provider-limits!` |
| Title, favorite, archived state, group/color, project/root, agent name and saved model choice | Gateway session/project/group records; gateway store under `~/.vis/vis.mdb`; machine/group/project/session settings are distinct scopes | `projects` / `dialogs/navigator-dialog!`, `client/set-session-*`, `client/update-project!`, `client/update-session-group!`, the state action `:sync-session-model` |
| `reasoning_level` (`quick`, `balanced`, `deep`), `verbosity` (`low`, `medium`, `high`), `codex_fast_mode`, `thinking_summary` | Gateway settings for the session, with defaults from provider/model or broader scope; no local machine copy. Hide unsupported controls. | `toggles`, `state/refresh-session-settings!`, `change-session-setting!`, `footer/build-segments` |
| `vision_fallback_describe`, `audio_transcribe_attachments`, `speech_preload_model`, `provider_fallback`, `refusal_fallback`, `subagents` | Gateway setting rows; reference defaults `true`, `true`, `false`, `true`, `true`, `true` | `toggles/register-toggle!`, `dialogs/registry-toggle-rows`, `apply-registry-toggle` |
| Gateway inventory: general, provider, voice, app and extension settings; choice, secret, bool, text, number, structured, presets, models, preview, inherit | Read `GET /v1/settings?channel=tui` for the target scope. Do not copy the catalog. Machine writes go to gateway `~/.vis/state.yml`; handmade global `~/.vis/{config,vis}.{yml,yaml}` and project `.vis/config.{yml,yaml}` are inputs to the merge. Other scopes use gateway-owned settings records. | `dialogs/load-settings-inventory!`, `catalog-toggle-rows`, `activate-unlocked-row!`, `save-setting-value!`, `presets/preview!`, `client/change-setting!` |
| Provider auth/config, model visibility and routing defaults, MCP auth/config, automation secrets | Gateway owns credentials and scoped config; TUI shows sanitized fields or a one-time result; never copy them to `tui/config.json` | `provider`, `mcp`, `oauth`, `automations`, `client/router` and related routes in `WIRE.md` |
| Active tab, focused area, draft and draft history, pending UI state, fold/expand, preview mode, selection, find, task/toast and app-local state | In-memory UI state. Submitted messages, attachment manifests and queue rows are durable at the gateway; do not persist a second copy of them. | `state/init!`, `tab-snapshot`, `composer-draft`, `dispatch`; `live-view`, `app-surface`, `projects`, `notifications` |
| Launch and debug options | Process flags/env, not app prefs: gateway URL/token, resume/continue/session id, `--runtime`/`VIS_RUNTIME`, `--vanilla`, `--no-global`, `--no-project`, `VIS_SOURCES`, `--extensions`/`VIS_EXTENSIONS`, `--tools`/`VIS_TOOLS`, `--debug`, `--check-audio`, help/version | `main/parse-args`, `screen/launch-session-options`, `client/configure!` |
| Diagnostic paint overrides, system scheme and clipboard backend | `VIS_FORCE_FULL_FRAME`, `VIS_LIVE_BODY_THROTTLE_MS`; `COLORFGBG`, terminal replies and OS; `TERM`, `TMUX`, `STY`, platform helpers | `screen/paint-frame!`, `render/live-throttled-cached*`, `system-theme/detect`, `input/osc52-copy!` |
| Local outputs and credentials | Read `~/.vis/gateway.token` only for default loopback. `~/.vis/logs/<role>-<UTC time>-pid<pid>.log`; image/artifact cache under `~/.vis/cache/tui-attachments`. Download and export paths use the configured host downloads directory. Temporary previews, WAV and media use the OS temporary directory, not session settings. | `paths`, `tty`, `terminal-image/attachment-cache-dir`, `recordings/cache-file`, `artifact-inspector`, `session-export/write!` |

## Terminal I/O

The dependency pin in `apps/vis-tui/deps.edn` is `com.blockether/lanterna` `3.1.5-vis.65`. The fork tags and log below identify the changes; that file itself has no inline patch catalog at this revision. A terminal that does not advertise an optional protocol must keep working. Restore modes and colors on error or exit. For graphics, a virtual buffer proves cell parity but not placement/delete sequences; add a PTY assertion for those.

| Feature | Reference and fork provenance | Rust plan |
|---|---|---|
| Raw terminal, private/alternate screen, resize and cursor visibility | `screen/run-chat!`; `TerminalScreen.startScreen/stopScreen`, `ANSITerminal.enterPrivateMode/exitPrivateMode`. Fork `5efac6ba` uses native FFM TTY control; `frame/set-cursor!` manages visibility/position, not shape. | crossterm raw mode, alternate screen, resize events, cursor show/hide/position. Restore all in terminal lifecycle. |
| Mouse click/release/drag/move, wheel, SGR reporting | `screen/configure-terminal-input!` uses `CLICK_RELEASE_DRAG_MOVE`; `65258905`, `775d0668`, `db7fac53`, `b2f4ed3b` on shared parser/coalescer, pointer batches, wheel axis/modifiers. | crossterm mouse capture; preserve axes, modifiers, gesture boundaries and release-only fallback; local hit map and scrollbar. |
| Bracketed paste and modified-key input | `screen/chat-input-step!`, `dialogs/drain-modal-paste!` handle paste markers; `configure-terminal-input!` asks for modifyOtherKeys and Kitty keyboard / Win32 mode. Fork `65258905` joins input protocols; `b8083e1a` decodes Shift+Enter and `f55965cc` handles bare carriage return. | crossterm bracketed paste and keyboard enhancement, test CR, fragmented paste, alternate reports and fallbacks against the reference. |
| Focus reporting, cursor shapes and title | No focus-in/out, shape, or set-title call in TUI source. App focus and cursor shape are different: the TUI moves focus and shows/hides/recolors the cursor. Lanterna exposes a title API (OSC 2); native title/shape are not paint requirements here. | Keep app focus routing. Do not enable terminal focus reports or add title/shape writes until a parity case needs them. |
| Link opening and OSC 8 | `markdown-layout` and `render` emit cell styles and click targets. `screen/open-click-target!` opens links through `external-opener`; no TUI OSC 8 writer. | Keep styled cells and hit regions; use raw OSC 8 only if a reference capture requires it. |
| Background/color detection, OSC 11/111, OSC 12/112 | `state/sync-terminal-background!`, `input/set-default-bg!`, `reset-default-bg!`, `set-cursor-color!`, `reset-cursor-color!`; `screen/follow-system-color-scheme!`. Fork `8cdde72e` reads OSC 11 and DECRQM/mode 2031 reports and `1580d252` keeps split replies out of typed text. Use terminal first, then OS/env; preserve `auto` and tmux reset behavior. | Raw OSC set/reset and query; route split terminal replies separately from user input. Test explicit, auto and absent replies. |
| OSC 52 clipboard fallback | `input/osc52-sequence` emits Base64 and BEL; tmux raw plus DCS passthrough (escaped ESC); GNU screen DCS and bounded chunks. This is TUI code, not a fork patch. | Keep the local clipboard attempt, then implement the same OSC 52 fallbacks on controlling tty. |
| Synchronized output | `tty/frame-buffered-tty-out` buffers a complete frame and wraps it in DEC 2026 start/end. It keeps non-frame writes separate. Fork `67610438` batches delta refresh; fast row/fill operations include `090ebb7b`, `60ee8e91`. | crossterm synchronized updates or raw DEC 2026 around one buffered ratatui flush, including image updates. |
| Probe size, explicit width and wide cells | `screen/probe-terminal-cell-size!` sends CSI 16/14/18 t and drains replies; fallback cell ratio when absent. Fork `59ac91d3` ports capability/width probes, `4aff5e03` measures in place, `c4af0d1e` owns inline markers; `TerminalScreen` can use OSC 66 width or correct cursor position. Diffs must clear a wide glyph's trailing cell. | Share `vis-tui-text` reference width, not independent `unicode-width` calls. Inject probed dimensions and width capability; use raw OSC 66 and cursor correction only when the probe and policy require it. |
| Kitty and iTerm2 images; Sixel not selected | `terminal-image/detect-capabilities`, `screen/paint-terminal-images!`, `emit-kitty-images!`, `emit-iterm2-images!`, `video/play!`. Fork `d31695fe`, `c52e0ce1`, `f25d2174`, `b14d7109`, `11808c57` add protocols, crop, upload-only, pixels and isolated placement; `4ef068f8` selects Kitty for iTerm2 3.6+. Older iTerm2 uses OSC 1337; plain terminals use non-graphical fallback. | Start with `ratatui-image` where its protocol matches. Keep raw Kitty ids, explicit placement/crop/delete and OSC 1337 when needed. Do not switch a reference fallback to Sixel by default. |
| BEL and notifications | `state` effect `:bell` writes `0x07`; in-app `notifications`/`toasts` implement notices and link handling; no system-notification OSC writer in the TUI. | Raw BEL and normal ratatui toast layer, no desktop push duplicate. |
| HTML review surface | `screen/run-chat!` can choose HTML rendering; fork `d2ce2d6a`, `07caf655`, `3ea61775`, `c8454300` add media layers, streamed frame and portable preview support. Review build script owns the preview transport. | Separate optional review adapter; use the same production frame/cell buffer and media geometry. |

## Non-terminal effects

| Effect | Reference and test | Rust boundary |
|---|---|---|
| Clipboard text and image, paste and local drop | `input/clipboard-copy!`, `clipboard-paste`, image paste helpers, `attachment-intake`; macOS `pbcopy`/`pbpaste`, Wayland, X11, WSL copy via `clip.exe`, OSC 52 fallback. `input_test.clj`, `attachment_intake_test.clj`. | `arboard` or existing host helpers behind one clipboard interface. Test no-helper path and bracketed paste/drop in PTY. |
| External opener and reveal | `external-opener/launch!` and `screen/open-click-target!` use an argv with OS fallbacks (macOS, Linux, WSL); validate URL scheme and workspace path, make error a notice. `external_opener_test.clj`. | Use host-open adapter with no shell interpolation. Run outside input and paint. |
| Audio capture, speech and playback | `voice-recorder/start-java-sound!` uses `javax.sound.sampled` mono WAV. `start-external!` can use platform tools such as `pw-record`, `parecord`, or FFmpeg. `voice-input` publishes recording/ASR state; `voice-output` serializes playback and can convert unsupported files with FFmpeg. `voice_input_test.clj`, `voice_recorder_test.clj`, `recordings_test.clj`. | Native audio adapter or equivalent subprocess backends. Keep ASR and synthesis gateway-owned. Check cancel, device error and temp file cleanup. |
| Video, GIF and thumbnails | `video/decode-frames`, `->gif`, `play!`, `gif/decode`, `picture/decode*`, `artifact-inspector/download-thumbnail`; reference uses `com.blockether/imaging` native codecs. `video_test.clj`, `app_media_test.clj`, `artifact_inspector_test.clj`. | Reuse imaging or equivalent bounded decoder off the paint path. Keep poster and timed frame emission separate. |
| File watching | No native filesystem watch in TUI sources. `screen/run-chat!` watches `state/app-db` for session changes; extension reload arrives via SSE; `file-picker/prewarm-index!` uses the gateway's file index. | State notification and gateway event; do not add a host file watcher as a substitute for remote indexing. |
| Browser sign-in | `oauth/login!` and `listen!` open a browser, receive loopback callback, or poll device flow through provider/MCP. The gateway completes auth and owns the credentials. `oauth_test.clj`, `provider_test.clj`, `mcp_test.clj`. | Loopback or device flow as the gateway declares, with an opener and timeout. Redact codes, URLs with auth data and secret values. |
| Telemere, stdio and worker logs | `screen/redirect-stdio-to-log!`, `paths/log-file`, `tty/log-output-stream`; reserve tty streams for frame bytes and keep diagnostic data separate. `tty_test.clj`, `paths_test.clj`, `shared_logs_test.clj`. | `tracing` to a role/pid/time log; no log lines in tty. Keep timings and muted or redacted errors useful. |
| Native build details | `apps/vis-tui/build/vis_tui/build.clj` runs `native-image` with native imaging jar; build needs prepared Java presentation classes. `main/configure-native-audio!` handles absent Java properties in that image; macOS TUI entitlements ship outside the program. | Delete JVM/Graal dependencies from the Rust binary, not host permissions. Test real terminal, media and microphone on installed artifacts. |

## Deterministic paint inputs for `tuidiff`

Inject these inputs at the owning boundary. Do not mask volatile cell regions; pin the actual value and compare those cells too.

| Input | Paint or producer functions | Fixture rule |
|---|---|---|
| Wall clock, zone, relative date | `footer/format-relative-reset`, `format-absolute-reset`, `limit-reset-text`, `goal-time`; `header/latest-channel-status`; `projects/paint-inputs`, `session-time-label`; `dialogs/date->millis`, `automations/time-label`, `agent-team/row-time` | Fix epoch and zone (UTC) for both builds. Pin all server timestamps and clock offset. |
| Spinner and provider wait/elapsed | `render/spinner-frame`, `provider-wait-segment`, `block-busy-segment`, `progress->lines-data`; `chat/gateway-event->chunk` stamps local receipt time; `screen/paint-content-loading!`, `draw-bottom-chrome!`, `render-live-bubble-frame!` | Advance a monotonic test clock in named steps. Pin the progress event and wait deadline; compare the first and one later tick. |
| Team and background task clocks | `agent-team/clock-ms`, `team-time`, `header-segments`, `dock-context`, `draw-dock!`; `background-popover/show!`, `elapsed`; `state/background-task-dock` | Pin local/remote clock mapping and task start/end; capture a steady frame and an active tick. |
| Toast expiry, channel status and audio timer | `screen/toast-cards`, `paint-global-toast!`; `notifications/notify!`, `tick!`; `voice-input/elapsed-label`, `start-recording!`; `header/status-expired?` | Supply one consistent clock to lanes, status and audio. Trigger expiry with a clock step rather than a real sleep. |
| Scene, canvas, image and scroll motion | `live-view/scene-now`, `scene-moving?`, `canvas-step`, `layout-plan`, `ticking?`; `app-surface/canvas-moving?`, `surface-paint-key`; `video/play!`; `screen/smooth-wheel!`, `release-wheel-momentum!`, `render-loop!` | Set scene patch times, frame index, test wheel times and camera pose. Capture exact mid-motion samples and a settled state. |
| Resize, cell pixel size, effective color scheme and text width | `screen/screen-size`, `probe-terminal-cell-size!`, `follow-system-color-scheme!`; `frame/checked-size`; `terminal-image/parse-cell-size-report`; Lanterna width probe | Set rows/cols and scripted CSI/OSC replies. Fix cell pixel size, effective scheme, imaging protocol and width mode. Record a resize in the input trace. |
| IDs and asynchronous arrival | `content/block-id`, `state/mint-client-id`, `chat/user-message`, `client/create-session!`, `app-model/idempotency-key`, `notifications/notify!`; async history, settings and file suggestions | Generate stable IDs and client keys. Order gateway responses, modal completion and paint wakeups. Wait for a named state, not an arbitrary number of milliseconds. |
| Input time and caches | `selection/double-click?`; `screen/chat-mouse-press!`, `swallow-post-dialog-escape?`; `virtual/pre-warm-recent!`, `render/live-throttled-cached*`, `state/make-progress-render-updater` | Pin gesture inter-arrival times. Run the same trace cold and warm; assert no stale rows after modal exit or skipped paint. |
