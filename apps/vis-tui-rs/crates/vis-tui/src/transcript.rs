//! Temporary session view. Transcript rows are added in the transcript slice.

use crate::{state::App, view::label};
use ratatui::{Frame, layout::Rect, style::Style, widgets::Paragraph};
use vis_tui_wire::model::Session;

pub fn draw(frame: &mut Frame<'_>, area: Rect, app: &App, session: &Session) {
    frame.render_widget(
        Paragraph::new(format!(
            "{}\n{} turns",
            label(session.title.as_deref().unwrap_or(&session.id)),
            session.turn_count
        ))
        .style(Style::default().fg(app.theme().color("text-fg"))),
        area,
    );
}
