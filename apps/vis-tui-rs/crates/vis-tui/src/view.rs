//! Compose shell chrome with application surfaces.

use crate::{
    navigator,
    shell::{self, FrameMeta, Model, ShellState, footer::Footer, header::Header, layout::Slot},
    state::App,
    transcript,
};
use ratatui::Frame;

/// Keep gateway text in a screen cell. It must not issue terminal commands.
pub fn label(text: &str) -> String {
    text.chars()
        .map(|ch| if ch.is_control() { ' ' } else { ch })
        .collect()
}

/// The view adapters supply data and paint. The shell owns placement and input.
pub fn draw(frame: &mut Frame<'_>, app: &App, host: &ShellState, now_ms: u64) -> FrameMeta {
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
        &mut (),
        theme,
    );
    let body = geometry.layout.area(Slot::Transcript);
    // Existing navigator and transcript adapters remain until the wave 1 views land.
    if let Some(session) = &app.opened {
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
                draw(frame, &App::new(None), &ShellState::default(), 0);
            })
            .unwrap();
        let buffer = terminal.backend().buffer();
        let row: String = (0..60).map(|x| buffer[(x, 4)].symbol()).collect();
        assert!(row.starts_with("Connecting to the gateway"));
    }
}
