//! Project rail, session navigator and their pure effects.

pub mod browser;
pub mod fork;
pub mod menu;
pub mod metrics;
pub mod modal;
mod model;
mod paint;
mod preview;
mod reducer;
mod rows;
pub mod session;
pub mod transfer;
pub mod workspace;

#[cfg(test)]
mod tests;

pub use model::{
    Field, Folder, FolderEntry, Geometry, LocalTab, NavigatorState, ProjectPage, RailSearch,
    Status, geometry, project_label, session_status, session_time_label, with_gateway_counts,
};
pub use paint::{cursor, render};
pub use reducer::{Hit, NavigatorMsg, Reply, hit, update};
pub use rows::{
    Counts, PageKind, Row, RowKind, Section, anchor_row, entries, focused_entry, visible_entries,
};

use serde_json::Value;
use vis_tui_wire::navigator::{Mutation, Query};

#[derive(Clone, Debug, PartialEq)]
pub enum Effect {
    Query {
        query: Query,
        reply: Reply,
    },
    Mutate(Mutation),
    MoveSessions {
        project: String,
        sessions: Vec<String>,
        group: Option<String>,
    },
    OpenSession(String),
    SessionDeleted(String),
    UseProject {
        id: String,
        root: String,
    },
    NewSession {
        project: String,
        root: String,
        group: Option<String>,
    },
    Copy(String),
    Warn(&'static str),
    Dialog(menu::Dialog),
    UnanchoredDialog(menu::Dialog),
    BrowserDialog(menu::Dialog),
    Help {
        open: bool,
    },
    SidebarMenu {
        anchor: u16,
    },
    Settings(menu::Target),
    Metrics {
        session: String,
        data: Result<Value, String>,
    },
    ForkPoints {
        session: String,
        data: Result<Value, String>,
    },
    ReorderSession {
        id: String,
        delta: isize,
    },
    ChooseSearchProject(Vec<Value>),
    ChooseSearchGroups {
        groups: Vec<Value>,
        selected: std::collections::BTreeSet<String>,
    },
    SetBrowserFavorite {
        id: String,
        favorite: bool,
    },
    ChooseSessionGroup(menu::Target),
    ChooseSessionProject(menu::Target),
}

use crate::{state::App, view::label};
use ratatui::{
    Frame,
    layout::Rect,
    style::{Modifier, Style},
    widgets::{List, ListItem, ListState, Paragraph},
};

pub(crate) fn draw(frame: &mut Frame<'_>, area: Rect, app: &App) {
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
