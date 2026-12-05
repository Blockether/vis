//! Compose the visible screen from its view modules.

use crate::{navigator, state::App, transcript};
use ratatui::{
    Frame,
    layout::{Constraint, Layout},
    style::Style,
    widgets::{Block, Paragraph},
};

/// Keep gateway text in a screen cell. It must not issue terminal commands.
pub fn label(text: &str) -> String {
    text.chars()
        .map(|ch| if ch.is_control() { ' ' } else { ch })
        .collect()
}

pub fn draw(frame: &mut Frame<'_>, app: &App) {
    let theme = app.theme();
    let area = frame.area();
    let header = Style::default().fg(theme.color("header-fg"));
    frame.render_widget(
        Block::default().style(Style::default().bg(theme.color("terminal-bg"))),
        area,
    );
    let [top, body, bottom] = Layout::vertical([
        Constraint::Length(1),
        Constraint::Min(0),
        Constraint::Length(1),
    ])
    .areas(area);
    frame.render_widget(Paragraph::new(" Vis · Sessions").style(header), top);
    if let Some(session) = &app.opened {
        transcript::draw(frame, body, app, session);
    } else {
        navigator::draw(frame, body, app);
    }
    let footer = if !app.status.is_empty() && !app.sessions.is_empty() {
        &app.status
    } else if app.opened.is_some() {
        " Esc Back · q Quit"
    } else {
        " ↑↓ Select · Enter Open · r Refresh · q Quit"
    };
    frame.render_widget(
        Paragraph::new(label(footer)).style(Style::default().fg(theme.color("footer-fg"))),
        bottom,
    );
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn first_frame_has_connection_status_before_network() {
        use ratatui::{Terminal, backend::TestBackend};
        let mut terminal = Terminal::new(TestBackend::new(60, 12)).unwrap();
        terminal.draw(|frame| draw(frame, &App::new(None))).unwrap();
        let buffer = terminal.backend().buffer();
        // Replace this smoke assertion with vis_tui_grid::assert_grid once the
        // reference start screen and the grid crate land.
        let row: String = (0..60).map(|x| buffer[(x, 1)].symbol()).collect();
        assert!(row.starts_with("Connecting to the gateway"));
    }
}
