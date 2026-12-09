//! Compose shell chrome with application surfaces.

use crate::{
    agent_team::{self, dock, model as team_model},
    composer::{self, keymap::Keymap, queue},
    dialogs, live_views, media, navigator, settings,
    shell::viewport,
    shell::{
        self, Features, FrameMeta, Model, ShellState,
        footer::{Footer, Usage},
        header::{ChannelStatus, Header},
        hit::{Action, HitMap},
        layout::Slot,
        runtime::Runtime,
    },
    state::{App, SessionState, Turn},
    transcript::{self, TranscriptMsg},
    voice::Level,
};
use ratatui::{
    Frame,
    buffer::Buffer,
    layout::{Position, Rect},
    style::Modifier,
};
use vis_tui_theme::{Palette, mix_color};

/// Keep gateway text in a screen cell. It must not issue terminal commands.
pub fn label(text: &str) -> String {
    text.chars()
        .map(|ch| if ch.is_control() { ' ' } else { ch })
        .collect()
}

struct PromptView<'a> {
    runtime: &'a mut Runtime,
    app: &'a App,
    now_ms: u64,
    pointer: Option<Position>,
    panel_focused: bool,
    shown: bool,
    queued: Vec<queue::Row>,
    queue_focus: Option<queue::Focus>,
    queue_pause: Option<queue::Pause>,
    starting_queue: Vec<queue::Row>,
}

fn queue_status(session: &SessionState, now: u64) -> (Option<queue::Focus>, Option<queue::Pause>) {
    let focus = session.queue.focus.map(|index| queue::Focus {
        index,
        marked: session.queue.selected_keys().clone(),
        undo: session.queue.undo_open(now),
    });
    let pause = session.queue.paused.as_ref().map(|row| queue::Pause {
        held: row["held"].as_u64(),
        reason: row["reason"].as_str().map(str::to_owned),
    });
    (focus, pause)
}

impl PromptView<'_> {
    fn queue_tray(&self) -> queue::Tray<'_> {
        let session = self.app.active_session();
        queue::Tray {
            rows: &self.queued,
            session_id: session.map_or("", |s| s.id.as_str()),
            running: session.is_some_and(|s| s.is_loading()),
            under_team: self.shows(Slot::Dock),
            focus: self.queue_focus.as_ref(),
            pause: self.queue_pause.as_ref(),
        }
    }

    fn starting_tray(&self) -> queue::Tray<'_> {
        queue::Tray {
            rows: &self.starting_queue,
            running: true,
            ..queue::Tray::default()
        }
    }
}

impl Features for PromptView<'_> {
    fn keymap(&self) -> &Keymap {
        self.runtime.prompt.editor.keymap()
    }
    fn size(&self, slot: Slot, area: Rect) -> u16 {
        match slot {
            Slot::Sidebar => {
                navigator::geometry(area, &self.runtime.navigator).map_or(0, |g| g.rail.width)
            }
            Slot::Panel => live_views::panel_geometry(area.width).width,
            Slot::Composer => composer::height(
                area.width,
                (area.height / 3).max(1),
                &self.runtime.prompt.editor,
            ),
            Slot::Dock => {
                if !self.starting_queue.is_empty() {
                    return queue::height(self.starting_tray()) as u16;
                }
                let Some(session) = self.app.active_session() else {
                    return 0;
                };
                let Some(state) = self.runtime.team.docks.get(&session.id) else {
                    return 0;
                };
                let chords = self.runtime.chords();
                let input = self.runtime.team_input(
                    &session.id,
                    session
                        .active_turn
                        .as_ref()
                        .and_then(|a| a.turn.id.as_deref()),
                    &chords,
                    self.now_ms,
                );
                dock::height(area.width, state, &input.dock).min(area.height.into()) as u16
            }
            Slot::Queue => queue::height(self.queue_tray()).min(area.height.into()) as u16,
            Slot::Attachments => {
                composer::attachment_height(self.runtime.prompt.editor.attachments.len()) as u16
            }
            _ => 0,
        }
    }
    fn shows(&self, slot: Slot) -> bool {
        match slot {
            Slot::Overlay => {
                self.runtime.dialogs.is_active() || self.runtime.global_app.view.is_some()
            }
            Slot::Sidebar => self.runtime.navigator.open,
            Slot::Panel => self.runtime.live_panel,
            Slot::Dock => {
                !self.starting_queue.is_empty()
                    || self
                        .app
                        .active_session()
                        .is_some_and(|s| self.runtime.team.docks.contains_key(&s.id))
            }
            Slot::Composer => self.shown,
            Slot::Queue => {
                self.shown
                    && self
                        .app
                        .active_session()
                        .is_some_and(|s| !s.queue.rows.is_empty() || s.queue.paused.is_some())
            }
            Slot::Attachments => self.shown && !self.runtime.prompt.editor.attachments.is_empty(),
            _ => false,
        }
    }
    fn overlay_preserves_panes(&self) -> bool {
        self.runtime
            .dialogs
            .top()
            .is_some_and(|modal| modal.id == navigator::modal::SIDEBAR_MENU_ID)
    }

    fn keeps_foreground_under_overlay(&self) -> bool {
        self.runtime.dialogs.top().is_some_and(|modal| {
            modal.id == "live-controls"
                || (modal.id == navigator::modal::BROWSER_ID
                    && self
                        .runtime
                        .team
                        .notifications
                        .pager(
                            crate::agent_team::notifications::Lane::Global,
                            self.now_ms as i64,
                        )
                        .is_some())
        })
    }

    fn sidebar_overlay(&self) -> bool {
        let dialogs = &self.runtime.dialogs;
        dialogs.layers().any(|modal| modal.keep_sidebar)
            || dialogs
                .top()
                .is_some_and(|modal| modal.host.region.is_some())
    }
    fn foreground(
        &mut self,
        layout: &shell::layout::Layout,
        buf: &mut Buffer,
        hits: &mut HitMap,
        palette: &dyn Palette,
    ) -> Option<Position> {
        let prompt = layout.area(Slot::Composer);
        if self.shown && !prompt.is_empty() {
            let y = layout.area(Slot::HeaderGap).bottom();
            let suggestions = self.runtime.prompt.editor.suggestions();
            composer::render_suggestions(
                Rect::new(prompt.x, y, prompt.width, prompt.y.saturating_sub(y)),
                buf,
                &suggestions,
                palette,
            );
        }
        let cursor = self
            .runtime
            .paint_layers(self.app, layout, buf, hits, palette, self.now_ms);
        let band = self.runtime.paint_prefix(self.app, layout, buf, palette);
        if !band.is_empty() {
            let dock = layout.area(Slot::Dock);
            if !dock.is_empty() {
                self.paint(
                    Slot::Dock,
                    Rect {
                        y: band.y.saturating_sub(dock.height),
                        ..dock
                    },
                    buf,
                    hits,
                    palette,
                );
            }
        }
        self.runtime.paint_fold_labels(buf, hits, palette);
        cursor
    }
    fn paint(
        &mut self,
        slot: Slot,
        area: Rect,
        buf: &mut Buffer,
        hits: &mut HitMap,
        palette: &dyn Palette,
    ) -> Option<Position> {
        match slot {
            Slot::Sidebar => {
                navigator::render(area, buf, &self.runtime.navigator, palette);
                navigator::cursor(area, &self.runtime.navigator).map(|(x, y)| Position::new(x, y))
            }
            Slot::Panel => {
                let session = self.app.active_session()?;
                if self.runtime.has_session_app_panel(&session.id) {
                    return self
                        .runtime
                        .paint_session_app(area, buf, palette, self.now_ms);
                }
                let state = self.runtime.live.get_mut(&session.id)?;
                state.panel.focused = self.panel_focused;
                let painted = live_views::paint::panel(
                    area,
                    buf,
                    &state.panes,
                    &state.panel,
                    palette,
                    self.now_ms as i64,
                );
                shell::layers::apply_live_paint(state, hits, painted);
                None
            }
            Slot::Transcript => {
                let session = self.app.active_session()?;
                let state = self.runtime.transcript.get_mut(&session.id)?;
                let content = viewport::content(area);
                state.set_native_images(self.runtime.native_images);
                transcript::update(
                    state,
                    TranscriptMsg::Resize {
                        columns: content.width.into(),
                        rows: content.height.into(),
                        answer_band: palette.color("answer-bg") != palette.color("terminal-bg"),
                    },
                );
                transcript::render_body(content, buf, state, palette);
                if let Some(bar) = viewport::Bar::new(area, state) {
                    bar.paint(buf, palette);
                }
                let regions = transcript::body_hits(content, state);
                let hovered = self
                    .pointer
                    .and_then(|point| regions.iter().rev().find(|hit| hit.bounds.contains(point)));
                if let Some(hit) = hovered.filter(|hit| {
                    matches!(
                        hit.target,
                        transcript::Target::Link { .. } | transcript::Target::Path(_)
                    )
                }) && let Some(fg) = palette.color("link-chrome-hover-fg")
                {
                    for point in hit.bounds.positions() {
                        if let Some(cell) = buf.cell_mut(point) {
                            cell.fg = fg;
                            cell.modifier.insert(Modifier::UNDERLINED);
                        }
                    }
                }
                for hit in regions {
                    shell::register_transcript_hit(hits, &session.id, hit);
                }
                if let Some(count) = state.remaining_message_count() {
                    let keymap = self.runtime.prompt.editor.keymap();
                    viewport::jump(
                        area,
                        buf,
                        count,
                        &mut shell::paint::Chrome {
                            hits,
                            pointer: self.pointer,
                            palette,
                            keymap,
                        },
                    );
                }
                transcript::find_cursor(content, state)
            }
            Slot::Dock => {
                if !self.starting_queue.is_empty() {
                    queue::render(
                        area,
                        buf,
                        self.starting_tray(),
                        palette,
                        self.keymap(),
                        palette.color("queue-button-bg").unwrap_or_default(),
                    );
                    return None;
                }
                let session = self.app.active_session()?;
                let chords = self.runtime.chords();
                let mut input = self.runtime.team_input(
                    &session.id,
                    session
                        .active_turn
                        .as_ref()
                        .and_then(|a| a.turn.id.as_deref()),
                    &chords,
                    self.now_ms,
                );
                input.dock.max_lines = Some(area.height.into());
                for hit in agent_team::render(area, buf, &self.runtime.team, &input, palette) {
                    hits.register(hit.bounds, Action::Dock(hit.action));
                }
                None
            }
            Slot::Overlay => {
                let runtime = &mut self.runtime;
                let metrics = runtime.dialogs.metrics;
                let app_editor = runtime
                    .dialogs
                    .top()
                    .is_some_and(|m| m.id == shell::app_field::ID);
                if runtime.global_app.view.is_some() && (!runtime.dialogs.is_active() || app_editor)
                {
                    use crate::apps::{self, AppsMsg};
                    apps::update(&mut runtime.global_app, AppsMsg::Resize { area, metrics });
                    apps::render(area, buf, &runtime.global_app, palette);
                    if !app_editor {
                        return apps::cursor(area, &runtime.global_app);
                    }
                }
                if runtime
                    .dialogs
                    .top()
                    .is_some_and(|m| m.id == shell::session_apps::ID)
                {
                    return runtime.paint_session_app(area, buf, palette, self.now_ms);
                }
                if app_editor {
                    if runtime
                        .dialogs
                        .layers()
                        .any(|m| m.id == shell::session_apps::ID)
                    {
                        runtime.paint_session_app(area, buf, palette, self.now_ms);
                    }
                    runtime.painted = dialogs::render_top(area, buf, &runtime.dialogs, palette)
                        .unwrap_or_default();
                    return runtime.painted.cursor;
                }
                let help_on_top = runtime.dialogs.top().is_some_and(|m| m.id == "help");
                let painted = if help_on_top {
                    let sections = shell::help::sections(runtime.prompt.editor.keymap());
                    let hovered = self
                        .pointer
                        .is_some_and(|p| runtime.painted.close.contains(p));
                    // The help host changes the paper without resetting the
                    // graphics ink left by the jump control painted before it.
                    let jump_visible = self
                        .app
                        .active_session()
                        .and_then(|session| runtime.transcript.get(&session.id))
                        .and_then(|state| state.remaining_message_count())
                        .is_some();
                    let ink = if jump_visible { "button-fg" } else { "text-fg" };
                    let (layout, scroll) = dialogs::components::render_help(
                        area,
                        buf,
                        &sections,
                        runtime.help_scroll,
                        dialogs::components::HelpChrome {
                            hovered,
                            metrics,
                            paper_ink: palette.color(ink).unwrap_or_default(),
                        },
                        palette,
                    );
                    runtime.help_max = scroll.maximum;
                    Some(dialogs::Painted::with(layout, None))
                } else {
                    dialogs::render_with(
                        area,
                        buf,
                        &runtime.dialogs,
                        palette,
                        |modal, layout, buf, palette| match modal.id.as_str() {
                            navigator::modal::METRICS_ID => {
                                runtime.metrics.as_ref().and_then(|(_, state)| {
                                    let columns =
                                        navigator::metrics::text_width(modal.area(area).width);
                                    navigator::modal::paint_metrics(
                                        layout, buf, state, columns, palette,
                                    )
                                })
                            }
                            navigator::modal::BROWSER_ID => {
                                let cursor = navigator::modal::paint_browser(
                                    layout,
                                    buf,
                                    &runtime.browser,
                                    palette,
                                );
                                dialogs::render_hint_bar(
                                    layout,
                                    buf,
                                    palette,
                                    &runtime.browser.hints(),
                                );
                                cursor
                            }
                            settings::dialog::SETTINGS_ID => {
                                settings::dialog::paint(layout, buf, &runtime.settings, palette)
                            }
                            media::gallery::ID => {
                                if let Some(gallery) = &mut runtime.gallery {
                                    gallery.area = layout.content;
                                    media::artifact_inspector::render_viewer(
                                        layout.content,
                                        buf,
                                        &gallery.images,
                                        &gallery.viewer,
                                        palette,
                                    );
                                    let hints = if gallery.viewer.zoom > 1.0 {
                                        [
                                            ("Arrows/drag", "move"),
                                            ("+/-", "zoom"),
                                            ("0", "fit"),
                                            ("Esc", "close"),
                                        ]
                                    } else {
                                        [
                                            ("←/→", "picture"),
                                            ("+/-", "zoom"),
                                            ("Enter", "open"),
                                            ("Esc", "close"),
                                        ]
                                    };
                                    dialogs::render_hint_bar(layout, buf, palette, &hints);
                                }
                                None
                            }
                            "media" => {
                                if let media::Surface::Inspector(inspector) = &runtime.media.surface
                                {
                                    let mut hints =
                                        vec![("↑/↓", "move"), ("Enter", "read"), ("o", "external")];
                                    if inspector.rows.iter().any(|row| {
                                        row.source == media::artifact_inspector::Source::Staged
                                    }) {
                                        hints.push(("Del", "remove"));
                                    }
                                    hints.push(("Esc", "close"));
                                    dialogs::render_hint_bar(layout, buf, palette, &hints);
                                }
                                media::render(layout.content, buf, &runtime.media, palette);
                                None
                            }
                            _ => None,
                        },
                    )
                };
                runtime.painted = painted.unwrap_or_default();
                runtime.painted.cursor
            }

            Slot::Queue => {
                let session_id = self.queue_tray().session_id;
                let paper = palette.color("terminal-bg").unwrap_or_default();
                let ink = palette.color("text-fg").unwrap_or_default();
                let raised = mix_color(mix_color(paper, ink, 0.1), ink, 0.1);
                for hit in
                    queue::render(area, buf, self.queue_tray(), palette, self.keymap(), raised)
                {
                    shell::register_queue(hits, hit.bounds, session_id, hit.action);
                }
                None
            }
            Slot::Composer => {
                composer::render(area, buf, &self.runtime.prompt.editor, palette);
                composer::cursor_position(area, &self.runtime.prompt.editor)
            }
            Slot::Attachments => {
                for hit in
                    composer::render_attachments(area, buf, &self.runtime.prompt.editor, palette)
                {
                    let action = match hit.action {
                        composer::AttachmentAction::Inspect => Action::InspectAttachment(hit.id),
                        composer::AttachmentAction::Remove => Action::RemoveAttachment(hit.id),
                    };
                    hits.register(hit.bounds, action);
                }
                None
            }
            _ => None,
        }
    }
}

/// The view adapters supply data and paint. The shell owns placement and input.
fn session_usage(turns: &[Turn]) -> Usage {
    turns.iter().fold(Usage::default(), |mut usage, turn| {
        let row = &turn.wire;
        let n = |persisted: &str, live: &str| {
            row[persisted]
                .as_i64()
                .or_else(|| row["tokens"][live].as_i64())
                .unwrap_or_default()
        };
        usage.input = usage.input.saturating_add(n("input_tokens", "input"));
        usage.output = usage.output.saturating_add(n("output_tokens", "output"));
        usage.cached = usage
            .cached
            .saturating_add(n("input_cache_read_tokens", "cached"));
        usage.cost += row["cost"]["total_cost"]
            .as_f64()
            .or_else(|| row["cost"].as_f64())
            .unwrap_or_default();
        usage
    })
}

pub fn draw(
    frame: &mut Frame<'_>,
    app: &App,
    host: &ShellState,
    runtime: &mut Runtime,
    now_ms: u64,
) -> FrameMeta {
    let theme = app.theme();
    runtime.navigator.focused = host.focus == shell::Focus::Sidebar;
    runtime.dialogs.metrics = dialogs::Metrics::from(theme);
    dialogs::update(
        &mut runtime.dialogs,
        dialogs::DialogsMsg::Resize(frame.area()),
    );
    runtime.resize_surfaces(frame.area());
    let breadcrumb = app
        .active_session()
        .and_then(|s| team_model::breadcrumb(&s.id, &runtime.agents));
    let session = app.active_session();
    let local = app.local_tab();
    let chat = session.is_some() || local.is_some();
    let starting = local.is_some_and(|tab| tab.starting());
    let starting_queue = local
        .into_iter()
        .flat_map(|tab| tab.pending_drafts())
        .map(|draft| queue::Row {
            text: draft.text.clone(),
            ..queue::Row::default()
        })
        .collect();
    let preview = session.and_then(|s| runtime.model_preview(&s.id));
    let confirmed = session.and_then(|s| s.model.as_ref());
    let previewing = preview.is_some_and(|(provider, model)| {
        confirmed.is_none_or(|row| row["provider"].as_str() != provider || row["model"] != model)
    });
    let model_row = confirmed.filter(|_| !previewing);
    let model_text = |field: &str| {
        model_row
            .and_then(|model| model[field].as_str())
            .map(str::to_owned)
    };
    let model_settings = session
        .filter(|_| !previewing)
        .and_then(|s| runtime.model_settings.get(&s.id));
    let model_setting = |key| model_settings.and_then(|settings| settings.get(key));
    let setting_text = |key| {
        model_setting(key)
            .and_then(|v| v.as_str())
            .map(str::to_owned)
    };
    let (provider, model_name) = match preview {
        Some((provider, model)) => (provider.map(str::to_owned), Some(model.to_owned())),
        None => (model_text("provider"), model_text("model")),
    };
    let live_limits = session
        .zip(provider.as_deref())
        .and_then(|(session, provider)| session.provider_limits.get(provider));
    let routed_limits = model_row.and_then(|row| row.get("limits"));
    let cached = || runtime.last_limits.report(provider.as_deref());
    let limits = match live_limits {
        Some(report) if report["status"] == "error" => cached().or_else(|| Some(report.clone())),
        Some(report) => Some(report.clone()),
        None => routed_limits
            .filter(|r| {
                r["dynamic"]["limits"]
                    .as_array()
                    .is_some_and(|v| !v.is_empty())
            })
            .cloned()
            .or_else(cached),
    };
    let supports = |control: &str, fallback| {
        model_row
            .and_then(|row| row["controls"][control].as_bool())
            .unwrap_or(fallback)
    };
    let model = Model {
        header: Header {
            title: app
                .opened
                .as_ref()
                .and_then(|s| s.title.as_deref())
                .map(label)
                .or_else(|| {
                    (local.is_some() || runtime.attempted_startup)
                        .then(|| "Untitled session".into())
                }),
            session_id: app.opened.as_ref().map(|s| s.id.clone()),
            breadcrumb: breadcrumb.as_ref().map(|b| shell::header::Breadcrumb {
                text: b.text.clone(),
                parent_id: b.parent_id.clone(),
            }),
            channel_status: app
                .voice
                .notification()
                .or_else(|| app.voice.status())
                .map(|status| ChannelStatus {
                    text: status.text.clone(),
                    level: match status.level {
                        Level::Info => "info",
                        Level::Warn => "warn",
                        Level::Error => "error",
                        Level::Success => "success",
                    }
                    .into(),
                    ..ChannelStatus::default()
                })
                .into_iter()
                .collect(),
        },
        footer: Footer {
            configure_provider: (provider.is_none()
                && (session.is_some_and(|s| s.no_provider)
                    || matches!(
                        runtime.startup,
                        settings::startup::Phase::Providers | settings::startup::Phase::Waiting
                    )))
            .then(|| {
                runtime
                    .prompt
                    .editor
                    .keymap()
                    .chord("providers")
                    .unwrap_or_default()
            }),
            provider,
            model: model_name,
            reasoning: supports("reasoning", !previewing).then(|| {
                setting_text("reasoning_effort")
                    .or_else(|| setting_text("reasoning_level"))
                    .or_else(|| model_text("reasoning_level"))
                    .unwrap_or_else(|| "balanced".into())
            }),
            verbosity: setting_text("verbosity")
                .or_else(|| model_text("verbosity"))
                .filter(|_| supports("verbosity", true))
                .or_else(|| supports("verbosity", false).then(|| "low".into())),
            thinking_summary: model_setting("thinking_summary")
                .and_then(|v| v.as_bool())
                .or_else(|| model_row.and_then(|row| row["thinking_summary"].as_bool()))
                .filter(|_| supports("thinking_summary", true))
                .or_else(|| supports("thinking_summary", false).then_some(true)),
            speed: setting_text("codex_fast_mode").or_else(|| model_text("speed")),
            limits,
            git: session
                .filter(|s| s.vc["kind"] == "git" && s.vc["computed_at"].is_u64())
                .and_then(|s| serde_json::from_value(s.vc.clone()).ok())
                .map(|git| crate::shell::footer::Git {
                    is_repo: true,
                    ..git
                }),
            git_pending: session
                .is_some_and(|s| s.vc["kind"] != "none" && !s.vc["computed_at"].is_u64()),
            background_tasks: runtime.background.rows.len(),
            apps_marker: (!session
                .is_some_and(|s| runtime.live_panel && runtime.has_session_app_panel(&s.id)))
            .then(|| {
                app.fleet_apps
                    .marker(session.map_or(0, |s| runtime.session_app_count(&s.id)))
            })
            .flatten(),
            usage: session.map_or_else(Usage::default, |session| session_usage(&session.turns)),
            ..Footer::default()
        },
        empty: app.opened.as_ref().is_some_and(|s| s.turn_count == 0)
            && session.is_none_or(|s| s.latest_turn().is_none()),
        subagent: breadcrumb.is_some(),
        // The reference opens a building tab at once. Until the session opens, show
        // that tab, not a session list.
        building: starting
            || (!chat
                && !host.session_picker
                && (runtime.attempted_startup || !app.startup_failed())),
        loading: session.is_some_and(|session| session.is_loading()),
        cancelling: session.is_some_and(|session| session.cancelling()),
        zen: runtime.zen,
        now_ms,
        ..Model::default()
    };
    let (queue_focus, queue_pause) = session.map_or((None, None), |s| queue_status(s, now_ms));
    let mut geometry = shell::render(
        frame.area(),
        frame.buffer_mut(),
        host,
        &model,
        &mut PromptView {
            runtime,
            app,
            now_ms,
            pointer: host.pointer,
            panel_focused: host.focus == shell::Focus::Panel,
            shown: chat && !host.session_picker,
            queue_focus,
            queue_pause,
            queued: session
                .into_iter()
                .flat_map(|s| &s.queue.rows)
                .map(|row| queue::Row {
                    text: row.draft.text.clone(),
                    preview: row.preview.clone(),
                    turn_id: row.turn_id.clone(),
                    client_id: row.client_id.clone(),
                    unsent: row.awaiting_ack,
                    deliver: queue::Delivery::from_wire(row.delivery.wire()),
                    attachments: row.attachment_names(),
                })
                .collect(),
            starting_queue,
        },
        theme,
    );
    geometry.dialog = runtime.dialogs.is_active().then_some(runtime.painted);
    let body = geometry.layout.area(Slot::Transcript);
    if (host.session_picker || (!chat && app.startup_failed()))
        && !runtime.dialogs.is_active()
        && runtime.global_app.view.is_none()
    {
        navigator::draw(frame, body, app);
    }
    if runtime.prompt.editor.prefix_group().is_some() {
        geometry.cursor = None;
    }
    if let Some(cursor) = geometry.cursor {
        frame.set_cursor_position(cursor);
    }
    geometry
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn footer_sums_live_and_saved_usage_without_double_counting() {
        use crate::state::TurnStatus;
        use serde_json::json;
        let usage = session_usage(&[
            Turn::from_wire(
                &json!({"tokens":{"input":2,"output":3,"cached":1},"cost":{"total_cost":0.125}}),
                TurnStatus::Completed,
            ),
            Turn::from_wire(
                &json!({"input_tokens":10,"output_tokens":20,"tokens":{"input":10,"output":20},"cost":0.25}),
                TurnStatus::Completed,
            ),
        ]);
        assert_eq!((usage.input, usage.output, usage.cached), (12, 23, 1));
        assert_eq!(usage.cost, 0.375);
    }

    #[test]
    fn model_picker_previews_the_latest_choice_and_rolls_back_to_the_last_save() {
        use crate::{
            network::{Feature, FeatureReply},
            state::{Message, SessionMsg},
        };
        use crossterm::event::{Event, KeyCode, KeyEvent, KeyModifiers};
        use ratatui::{Terminal, backend::TestBackend};
        use serde_json::json;

        let sid = "session-a";
        let route = |model: &str| json!({"provider":"test-provider", "model":model});
        let mut app = App::new(None);
        app.reduce(Message::Opened(
            serde_json::from_value(
                json!({"id":sid, "status":"idle", "agent_name":"", "turn_count":0, "live":false}),
            )
            .unwrap(),
        ));
        app.reduce(Message::Session {
            id: sid.into(),
            action: SessionMsg::Model(route("old-model")),
        });
        let mut runtime = Runtime::default();
        let host = ShellState::default();
        let mut terminal = Terminal::new(TestBackend::new(100, 24)).unwrap();
        let mut footer = |app: &App, runtime: &mut Runtime| {
            let mut area = Rect::default();
            terminal
                .draw(|frame| {
                    area = draw(frame, app, &host, runtime, 0)
                        .layout
                        .area(Slot::Footer);
                })
                .unwrap();
            let buffer = terminal.backend().buffer();
            (area.left()..area.right())
                .map(|x| buffer[(x, area.top())].symbol())
                .collect::<String>()
        };
        let select = |runtime: &mut Runtime, app: &App, key: Option<KeyCode>| {
            let fleet = json!({"providers":[{"id":"test-provider", "models":["new-model"]}]});
            let answer = json!({"model":route("old-model"), "default":route("default-model")});
            let entries = settings::provider::session_model_entries(&fleet, &answer);
            runtime.feature_reply(app, FeatureReply::Models(sid.into(), entries), 0);
            if let Some(code) = key {
                runtime.overlay_input(Event::Key(KeyEvent::new(code, KeyModifiers::NONE)), 0);
            }
            runtime.overlay_input(
                Event::Key(KeyEvent::new(KeyCode::Enter, KeyModifiers::NONE)),
                0,
            )
        };

        assert!(footer(&app, &mut runtime).contains("old-model"));
        let change = select(&mut runtime, &app, Some(KeyCode::Down));
        assert!(
            matches!(change.requests.as_slice(), [Feature::SelectModel(id, Some(pick))] if id == sid && pick.model == "new-model")
        );
        assert!(change.messages.is_empty());
        assert!(footer(&app, &mut runtime).contains("new-model"));

        let change = select(&mut runtime, &app, None);
        assert!(change.requests.is_empty());
        assert!(footer(&app, &mut runtime).contains("default-model"));
        let saved = runtime.feature_reply(
            &app,
            FeatureReply::ModelSelected(sid.into(), Ok(route("new-model"))),
            0,
        );
        assert!(matches!(saved.requests.as_slice(), [Feature::SelectModel(id, None)] if id == sid));
        for message in saved.messages {
            app.reduce(message);
        }
        assert!(footer(&app, &mut runtime).contains("default-model"));

        let failed = runtime.feature_reply(
            &app,
            FeatureReply::ModelSelected(sid.into(), Err("offline".into())),
            0,
        );
        assert!(failed.repaint);
        assert!(footer(&app, &mut runtime).contains("new-model"));
    }

    #[test]
    fn startup_shows_the_building_tab_until_the_session_opens() {
        use crate::state::Message;
        use ratatui::{Terminal, backend::TestBackend};
        use vis_tui_wire::model::Session;
        let rows = |app: &App| {
            let mut terminal = Terminal::new(TestBackend::new(60, 12)).unwrap();
            terminal
                .draw(|frame| {
                    draw(
                        frame,
                        app,
                        &ShellState::default(),
                        &mut Runtime::default(),
                        0,
                    );
                })
                .unwrap();
            let buffer = terminal.backend().buffer().clone();
            (0..12)
                .map(|y| (0..60).map(|x| buffer[(x, y)].symbol()).collect())
                .collect::<Vec<String>>()
        };
        let mut app = App::new(None);
        // The session list can come before the session that the launch opens.
        let first = rows(&app);
        app.reduce(Message::Sessions(vec![Session {
            id: "listed".into(),
            channel: Some("tui".into()),
            title: Some("Listed session".into()),
            agent_name: String::new(),
            turn_count: 0,
            status: "idle".into(),
            live: false,
            modified_at: None,
            created_at: None,
            favorite_rank: None,
            runtime_id: None,
        }]));
        for rows in [first, rows(&app)] {
            assert!(rows.iter().all(|row| !row.contains("Connecting")));
            assert!(rows.iter().all(|row| !row.contains("Listed session")));
            assert!(
                rows.iter()
                    .any(|row| row.starts_with("  Starting session… type now"))
            );
        }
    }
}

#[cfg(test)]
mod voice_tests {
    use super::*;
    use crate::{state::Message, voice};
    use crossterm::event::{Event, KeyCode, KeyEvent, KeyModifiers};
    use ratatui::{Terminal, backend::TestBackend};
    use serde_json::json;
    use vis_tui_wire::model::Session;

    #[test]
    fn voice_picker_owns_the_screen_until_its_cancel_key() {
        let mut app = App::new(None);
        app.reduce(Message::Opened(Session {
            id: "dialog-test".into(),
            channel: Some("tui".into()),
            title: Some("Voice Session".into()),
            agent_name: String::new(),
            turn_count: 0,
            status: "idle".into(),
            live: false,
            modified_at: None,
            created_at: None,
            favorite_rank: None,
            runtime_id: None,
        }));
        let mut runtime = Runtime::default();
        runtime.sync(&app, 0);
        for (symbol, mods) in [('x', KeyModifiers::CONTROL), ('a', KeyModifiers::NONE)] {
            let key = Event::Key(KeyEvent::new(KeyCode::Char(symbol), mods));
            assert!(runtime.prompt.input(key, 0).action.is_none());
        }
        let key = Event::Key(KeyEvent::new(KeyCode::Char('p'), KeyModifiers::NONE));
        assert_eq!(
            runtime.prompt.input(key, 0).action,
            Some(crate::composer::keymap::Action::Verb(
                "play-recording".into()
            ))
        );
        let rows = [
            json!({"id":"m1", "source":"user", "media_type":"audio/wav", "filename":"memo.wav"}),
            json!({"id":"m2", "source":"user", "media_type":"audio/wav", "filename":"answer.wav"}),
        ];
        app.reduce(Message::Voice(voice::VoiceMsg::PlayRecordings {
            session_id: "dialog-test".into(),
            oldest_first: voice::recordings::recording_descriptors(Some("turn"), &rows).collect(),
            binding: "C-x a p".into(),
        }));
        let host = ShellState::default();
        let mut terminal = Terminal::new(TestBackend::new(92, 20)).unwrap();
        dialogs::update(
            &mut runtime.dialogs,
            dialogs::DialogsMsg::Resize(Rect::new(0, 0, 92, 20)),
        );
        assert!(voice::sync_recording_modal(
            &mut runtime.dialogs,
            app.voice.picker()
        ));
        let mut paint = None;
        terminal
            .draw(|frame| {
                paint = draw(frame, &app, &host, &mut runtime, 0).dialog;
            })
            .unwrap();
        assert!(paint.is_some());
        let buffer = terminal.backend().buffer();
        assert!((0..20).any(|y| {
            let row: String = (0..92).map(|x| buffer[(x, y)].symbol()).collect();
            row.contains("Recordings")
        }));
        let key = Event::Key(KeyEvent::new(KeyCode::Esc, KeyModifiers::NONE));
        let messages =
            voice::recording_input(&mut runtime.dialogs, paint, &key, String::new).unwrap();
        assert_eq!(messages.len(), 1);
        for message in messages {
            app.reduce(Message::Voice(message));
        }
        assert!(!runtime.dialogs.is_active());
        assert!(app.voice.picker().is_none());
    }
}

/// Place native graphics over transcript cells, below a separate modal surface.
pub fn native_images<'a>(
    app: &'a App,
    host: &ShellState,
    runtime: &Runtime,
) -> (&'a str, Vec<media::native::InlineImage>) {
    if runtime.dialogs.is_active() || host.session_picker {
        return ("", Vec::new());
    }
    let Some(session) = app.active_session() else {
        return ("", Vec::new());
    };
    let Some(state) = runtime.transcript.get(&session.id) else {
        return ("", Vec::new());
    };
    let area = viewport::content(host.frame.layout.area(Slot::Transcript));
    (&session.id, transcript::inline_images(area, state))
}
