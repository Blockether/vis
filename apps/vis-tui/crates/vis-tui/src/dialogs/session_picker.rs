//! The fixed-width session table dialog.

use super::chrome::Paint;
use super::{
    DialogResult, HostOptions, Item, Key, Layout, Metrics, Painted, measure_dialog,
    render_dialog_host, visible_window_start,
};
use ratatui::{
    buffer::Buffer,
    layout::{Position, Rect},
    style::Modifier,
};
use serde_json::{Value, json};
use time::{OffsetDateTime, UtcOffset, macros::format_description};
use vis_tui_text::table::{Align, Border, border, boxed_row};
use vis_tui_theme::Palette;

const HEADERS: [&str; 8] = [
    "",
    "ID",
    "Title",
    "Turns",
    "Created at",
    "Time",
    "Modified at",
    "Time",
];
const ALIGNS: [Align; 8] = [
    Align::Left,
    Align::Left,
    Align::Left,
    Align::Right,
    Align::Left,
    Align::Left,
    Align::Left,
    Align::Left,
];

#[derive(Clone, Debug, PartialEq)]
pub struct SessionPicker {
    sessions: Vec<Value>,
    active: Option<String>,
    selected: usize,
    scroll: usize,
}

fn text<'a>(value: &'a Value, key: &str) -> &'a str {
    value[key].as_str().unwrap_or_default()
}

fn session_title(session: &Value) -> String {
    let title = crate::shell::header::placeholder(Some(text(session, "title")));
    let normalized = title.trim().to_ascii_lowercase();
    let title = if matches!(normalized.as_str(), "" | "untitled" | "untitled session") {
        "Untitled session"
    } else {
        title.as_str()
    };
    let forks = session["fork_count"].as_i64().unwrap_or_default();
    if forks > 0 {
        format!("{title} [forks:{forks}]")
    } else {
        title.into()
    }
}

fn widths(table: u16) -> [usize; 8] {
    let available = usize::from(table).saturating_sub(25).max(8);
    if available >= 70 {
        return [1, 8, (available - 45).max(10), 5, 10, 5, 11, 5];
    }
    let id = (available / 8).clamp(1, 8);
    let turns = (available / 8).clamp(1, 5);
    let created = (available / 7).clamp(1, 10);
    let modified = (available / 7).clamp(1, 11);
    let time = (available / 12).clamp(1, 5);
    let title = available
        .saturating_sub(1 + id + turns + created + modified + 2 * time)
        .max(1);
    [1, id, title, turns, created, time, modified, time]
}

fn date(value: &Value) -> (String, String) {
    let instant = value
        .as_i64()
        .and_then(|ms| OffsetDateTime::from_unix_timestamp_nanos(i128::from(ms) * 1_000_000).ok());
    let Some(instant) = instant else {
        return ("-".into(), "-".into());
    };
    let instant = instant.to_offset(UtcOffset::local_offset_at(instant).unwrap_or(UtcOffset::UTC));
    (
        instant
            .format(format_description!("[year]-[month]-[day]"))
            .unwrap_or_default(),
        instant
            .format(format_description!("[hour]:[minute]"))
            .unwrap_or_default(),
    )
}

impl SessionPicker {
    pub fn new(mut sessions: Vec<Value>, active: Option<String>) -> Self {
        let stamp = |v: &Value| {
            v["modified_at"]
                .as_i64()
                .or_else(|| v["created_at"].as_i64())
                .unwrap_or_default()
        };
        sessions.sort_by(|a, b| {
            stamp(b)
                .cmp(&stamp(a))
                .then_with(|| text(a, "id").cmp(text(b, "id")))
        });
        Self {
            sessions,
            active,
            selected: 0,
            scroll: 0,
        }
    }

    fn host(area: Rect, mut host: HostOptions) -> HostOptions {
        host.content_width = Some(usize::from(area.width.saturating_sub(4)));
        host.content_height = Some(usize::from(area.height.saturating_sub(4)));
        host
    }

    fn body(layout: Layout) -> usize {
        usize::from(layout.content.height.saturating_sub(4).max(1))
    }

    pub(super) fn key(
        &mut self,
        area: Rect,
        host: HostOptions,
        metrics: Metrics,
        key: Key,
    ) -> Option<DialogResult> {
        let page = Self::body(measure_dialog(area, Self::host(area, host), metrics));
        let step = match key {
            Key::Up => -1,
            Key::Down => 1,
            Key::PageUp => -(page as isize),
            Key::PageDown => page as isize,
            Key::Pointer(super::Pointer {
                kind: super::PointerKind::Wheel(step),
                ..
            }) => step,
            Key::Enter => {
                return self.sessions.get(self.selected).map(|row| {
                    DialogResult::Item(Item {
                        id: json!({"action":"switch","id":row["id"]}),
                        ..Item::from_label(session_title(row))
                    })
                });
            }
            Key::Char {
                ch: 'n' | 'N',
                ctrl: false,
                alt: false,
            } => {
                return Some(DialogResult::Item(Item {
                    id: json!({"action":"new"}),
                    ..Item::from_label("New session")
                }));
            }
            Key::Char {
                ch: 'f' | 'F',
                ctrl: false,
                alt: false,
            } => {
                return Some(DialogResult::Item(Item {
                    id: json!({"action":"fork"}),
                    ..Item::from_label("Fork session")
                }));
            }
            _ => return None,
        };
        self.selected = self
            .selected
            .saturating_add_signed(step)
            .min(self.sessions.len().saturating_sub(1));
        self.scroll = visible_window_start(self.selected, self.scroll, page, self.sessions.len());
        None
    }

    pub(super) fn render(
        &self,
        area: Rect,
        buffer: &mut Buffer,
        title: &str,
        host: HostOptions,
        metrics: Metrics,
        palette: &dyn Palette,
    ) -> Painted {
        let layout = render_dialog_host(
            area,
            buffer,
            title,
            Self::host(area, host),
            metrics,
            palette,
        );
        let content = layout.content;
        let table = content.width.saturating_sub(4).max(1);
        let widths = widths(table);
        let body = Self::body(layout);
        let scroll = visible_window_start(self.selected, self.scroll, body, self.sessions.len());
        let mut p = Paint::new(buffer, area, palette);
        let edge = p.ink("dialog-border", "dialog-bg");
        let normal = p.ink("dialog-fg", "dialog-bg");
        let header = p
            .ink("dialog-hint-key", "dialog-bg")
            .add_modifier(Modifier::BOLD);
        p.fill(Rect::new(content.x, content.y, content.width, 1), " ", edge);
        p.put(
            content.x,
            content.y,
            &border(&widths, Border::Top, true),
            edge,
        );
        let y = content.y + 1;
        p.fill(Rect::new(content.x, y, content.width, 1), " ", header);
        p.put(content.x, y, &boxed_row(&widths, &HEADERS, &ALIGNS), header);
        p.put(content.x, y, "│", edge);
        p.put(content.x + table - 1, y, "│", edge);
        let y = y + 1;
        p.fill(Rect::new(content.x, y, content.width, 1), " ", edge);
        p.put(content.x, y, &border(&widths, Border::Middle, true), edge);
        for i in 0..body {
            let y = content.y + 3 + i as u16;
            if let Some(session) = self.sessions.get(scroll + i) {
                let selected = scroll + i == self.selected;
                let style = if selected {
                    normal.add_modifier(Modifier::BOLD | Modifier::REVERSED)
                } else {
                    normal
                };
                p.fill(Rect::new(content.x, y, content.width, 1), " ", style);
                let id = text(session, "id");
                let short_id: String = id.chars().take(8).collect();
                let turns = session["turn_count"]
                    .as_i64()
                    .unwrap_or_default()
                    .to_string();
                let created = date(&session["created_at"]);
                let modified = date(&session["modified_at"]);
                let values = [
                    if Some(id) == self.active.as_deref() {
                        "●"
                    } else {
                        ""
                    },
                    &short_id,
                    &session_title(session),
                    &turns,
                    &created.0,
                    &created.1,
                    &modified.0,
                    &modified.1,
                ];
                p.put(content.x, y, &boxed_row(&widths, &values, &ALIGNS), style);
                p.put(content.x, y, "│", edge);
                p.put(content.x + table - 1, y, "│", edge);
            } else {
                p.fill(Rect::new(content.x, y, content.width, 1), " ", normal);
            }
        }
        let y = content.y + 3 + body as u16;
        p.fill(Rect::new(content.x, y, content.width, 1), " ", edge);
        p.put(content.x, y, &border(&widths, Border::Bottom, true), edge);
        p.hint_bar(
            layout.left(),
            layout.hint_row,
            layout.inner(),
            &[
                ("↑/↓", "move"),
                ("Enter", "select"),
                ("N", "new"),
                ("F", "fork"),
                ("Esc", "cancel"),
            ],
        );
        Painted::with(layout, Some(Position::ORIGIN))
    }
}
