//! Compose shell chrome with application surfaces.

use crate::{
    composer::{self, ComposerState, keymap::Keymap},
    navigator,
    shell::{
        self, Features, FrameMeta, Model, ShellState,
        footer::Footer,
        header::Header,
        hit::{Action, HitMap},
        layout::Slot,
    },
    state::App,
    transcript,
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
    editor: &'a ComposerState,
    shown: bool,
}

impl Features for PromptView<'_> {
    fn keymap(&self) -> &Keymap {
        self.editor.keymap()
    }
    fn size(&self, slot: Slot, area: Rect) -> u16 {
        match slot {
            Slot::Composer => composer::height(area.width, (area.height / 3).max(1), self.editor),
            Slot::Attachments => composer::attachment_height(self.editor.attachments.len()) as u16,
            _ => 0,
        }
    }
    fn shows(&self, slot: Slot) -> bool {
        self.shown
            && match slot {
                Slot::Composer => true,
                Slot::Attachments => !self.editor.attachments.is_empty(),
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
            Slot::Composer => {
                composer::render(area, buf, self.editor, palette);
                composer::cursor_position(area, self.editor)
            }
            Slot::Attachments => {
                for hit in composer::render_attachments(area, buf, self.editor, palette) {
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
    editor: &ComposerState,
    now_ms: u64,
) -> FrameMeta {
    let theme = app.theme();
    let model = Model {
        header: Header {
            title: app
                .opened
                .as_ref()
                .and_then(|s| s.title.as_deref())
                .map(label),
            session_id: app.opened.as_ref().map(|s| s.id.clone()),
            ..Header::default()
        },
        footer: Footer {
            reasoning: Some("balanced".into()),
            ..Footer::default()
        },
        empty: app.opened.as_ref().is_some_and(|s| s.turn_count == 0),
        now_ms,
        ..Model::default()
    };
    let geometry = shell::render(
        frame.area(),
        frame.buffer_mut(),
        host,
        &model,
        &mut PromptView {
            editor,
            shown: app.opened.is_some() && !host.session_picker,
        },
        theme,
    );
    let body = geometry.layout.area(Slot::Transcript);
    // Existing navigator and transcript adapters remain until the wave 1 views land.
    if !host.session_picker
        && let Some(session) = &app.opened
    {
        if !model.empty {
            transcript::draw(frame, body, app, session);
        }
    } else {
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
                    &ComposerState::default(),
                    0,
                );
            })
            .unwrap();
        let buffer = terminal.backend().buffer();
        let row: String = (0..60).map(|x| buffer[(x, 4)].symbol()).collect();
        assert!(row.starts_with("Connecting to the gateway"));
    }
}
