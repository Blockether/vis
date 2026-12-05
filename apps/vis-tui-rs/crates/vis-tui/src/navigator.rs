//! Draw the first session picker.

use crate::{state::App, view::label};
use ratatui::{
    Frame,
    layout::Rect,
    style::{Modifier, Style},
    widgets::{List, ListItem, ListState, Paragraph},
};

pub fn draw(frame: &mut Frame<'_>, area: Rect, app: &App) {
    let theme = app.theme();
    let style = Style::default()
        .fg(theme.color("text-fg"))
        .bg(theme.color("terminal-bg"));
    if app.sessions.is_empty() {
        frame.render_widget(
            Paragraph::new(if app.status.is_empty() {
                "No saved sessions".to_owned()
            } else {
                label(&app.status)
            })
            .style(style),
            area,
        );
        return;
    }
    let list = List::new(app.sessions.iter().map(|row| {
        ListItem::new(label(
            row.title
                .as_deref()
                .filter(|title| !title.is_empty())
                .unwrap_or(&row.id),
        ))
    }))
    .style(style)
    .highlight_symbol("› ")
    .highlight_style(
        Style::new()
            .fg(theme.color("header-active-tab-fg"))
            .bg(theme.color("header-active-tab-bg"))
            .add_modifier(Modifier::BOLD),
    );
    frame.render_stateful_widget(
        list,
        area,
        &mut ListState::default().with_selected(Some(app.selected)),
    );
}
