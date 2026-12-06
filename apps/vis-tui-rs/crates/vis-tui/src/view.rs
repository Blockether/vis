//! Compose shell chrome with application surfaces.

use crate::{
    agent_team::{self, dock, model as team_model},
    composer::{self, keymap::Keymap},
    dialogs, media, navigator,
    shell::{
        self, Features, FrameMeta, Model, ShellState,
        footer::Footer,
        header::Header,
        hit::{Action, HitMap},
        layout::Slot,
        runtime::Runtime,
    },
    state::App,
    transcript::{self, TranscriptMsg},
};
use ratatui::{
    Frame,
    buffer::Buffer,
    layout::{Position, Rect},
};
use vis_tui_theme::Palette;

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
    shown: bool,
}

impl Features for PromptView<'_> {
    fn keymap(&self) -> &Keymap {
        self.runtime.prompt.editor.keymap()
    }
    fn size(&self, slot: Slot, area: Rect) -> u16 {
        match slot {
            Slot::Composer => composer::height(
                area.width,
                (area.height / 3).max(1),
                &self.runtime.prompt.editor,
            ),
            Slot::Dock => {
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
                dock::height(area.width, state, &input.dock) as u16
            }
            Slot::Attachments => {
                composer::attachment_height(self.runtime.prompt.editor.attachments.len()) as u16
            }
            _ => 0,
        }
    }
    fn shows(&self, slot: Slot) -> bool {
        match slot {
            Slot::Overlay => self.runtime.dialogs.is_active(),
            Slot::Dock => self
                .app
                .active_session()
                .is_some_and(|s| self.runtime.team.docks.contains_key(&s.id)),
            Slot::Composer => self.shown,
            Slot::Attachments => self.shown && !self.runtime.prompt.editor.attachments.is_empty(),
            _ => false,
        }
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
            Slot::Transcript => {
                let session = self.app.active_session()?;
                let state = self.runtime.transcript.get_mut(&session.id)?;
                transcript::update(
                    state,
                    TranscriptMsg::Resize {
                        columns: area.width.into(),
                        rows: area.height.into(),
                        answer_band: !self.runtime.hide_answer_band,
                    },
                );
                transcript::render(area, buf, state, palette);
                for hit in transcript::hits(area, state) {
                    hits.register(hit.bounds, Action::Transcript(hit.target));
                }
                transcript::find_cursor(area, state)
            }
            Slot::Dock => {
                let session = self.app.active_session()?;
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
                for hit in agent_team::render(area, buf, &self.runtime.team, &input, palette) {
                    hits.register(hit.bounds, Action::Dock(hit.action));
                }
                None
            }
            Slot::Overlay => {
                let runtime = &mut self.runtime;
                let metrics = runtime.dialogs.metrics;
                let help_on_top = runtime.dialogs.top().is_some_and(|m| m.id == "help");
                let painted = if help_on_top {
                    let sections = shell::help::sections(runtime.prompt.editor.keymap());
                    let hovered = self
                        .pointer
                        .is_some_and(|p| runtime.painted.close.contains(p));
                    let (layout, scroll) = dialogs::components::render_help(
                        area,
                        buf,
                        &sections,
                        runtime.help_scroll,
                        hovered,
                        metrics,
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
                        |modal, layout, buf, palette| {
                            if modal.id == "media" {
                                media::render(layout.content, buf, &runtime.media, palette);
                            }
                            None
                        },
                    )
                };
                runtime.painted = painted.unwrap_or_default();
                runtime.painted.cursor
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
pub fn draw(
    frame: &mut Frame<'_>,
    app: &App,
    host: &ShellState,
    runtime: &mut Runtime,
    now_ms: u64,
) -> FrameMeta {
    let theme = app.theme();
    runtime.dialogs.metrics = dialogs::Metrics::from(theme);
    dialogs::update(
        &mut runtime.dialogs,
        dialogs::DialogsMsg::Resize(frame.area()),
    );
    let breadcrumb = app
        .active_session()
        .and_then(|s| team_model::breadcrumb(&s.id, &runtime.agents));
    let model = Model {
        header: Header {
            title: app
                .opened
                .as_ref()
                .and_then(|s| s.title.as_deref())
                .map(label),
            session_id: app.opened.as_ref().map(|s| s.id.clone()),
            breadcrumb: breadcrumb.as_ref().map(|b| shell::header::Breadcrumb {
                text: b.text.clone(),
                parent_id: b.parent_id.clone(),
            }),
            ..Header::default()
        },
        footer: Footer {
            reasoning: Some("balanced".into()),
            background_tasks: runtime.background.rows.len(),
            ..Footer::default()
        },
        empty: app.opened.as_ref().is_some_and(|s| s.turn_count == 0),
        subagent: breadcrumb.is_some(),
        zen: runtime.zen,
        now_ms,
        ..Model::default()
    };
    let geometry = shell::render(
        frame.area(),
        frame.buffer_mut(),
        host,
        &model,
        &mut PromptView {
            runtime,
            app,
            now_ms,
            pointer: host.pointer,
            shown: app.opened.is_some() && !host.session_picker,
        },
        theme,
    );
    let body = geometry.layout.area(Slot::Transcript);
    if (host.session_picker || app.opened.is_none()) && !runtime.dialogs.is_active() {
        navigator::draw(frame, body, app);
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
    fn first_frame_has_connection_status_before_network() {
        use ratatui::{Terminal, backend::TestBackend};
        let mut terminal = Terminal::new(TestBackend::new(60, 12)).unwrap();
        terminal
            .draw(|frame| {
                draw(
                    frame,
                    &App::new(None),
                    &ShellState::default(),
                    &mut Runtime::default(),
                    0,
                );
            })
            .unwrap();
        let buffer = terminal.backend().buffer();
        let row: String = (0..60).map(|x| buffer[(x, 4)].symbol()).collect();
        assert!(row.starts_with("Connecting to the gateway"));
    }
}
