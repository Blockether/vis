use std::borrow::Cow;

use ratatui::style::{Color, Modifier, Style};
use serde_json::Value;
use vis_tui_text::{
    DIALOG, ansi,
    markdown::{Highlighter, Line, Options, justify_runs, layout},
};
use vis_tui_width::{ellipsize, truncate_columns};

use super::{
    browser::message_stamp,
    model::{millis, non_blank, text},
    paint::{Paint, plain},
};

#[derive(Clone, Debug)]
pub(super) struct Message {
    label: &'static str,
    user: bool,
    thinking: bool,
    at: Option<i64>,
    text: String,
    raw: bool,
}

pub(super) fn matches(value: &Value) -> Vec<Message> {
    let rows: Vec<_> = value["hits"]
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(|hit| {
            let snippet = non_blank(text(hit, "snippet"))?;
            let user = text(hit, "side") == "request";
            let council = user && text(hit, "request_kind") == "council";
            let note = council
                .then(|| non_blank(text(&hit["council"], "note")))
                .flatten();
            Some(Message {
                label: if council {
                    "Council"
                } else if user {
                    "You"
                } else {
                    "Vis"
                },
                user,
                thinking: text(hit, "side") == "thinking",
                at: millis(&hit["at"]),
                text: note.unwrap_or(snippet).into(),
                raw: note.is_some(),
            })
        })
        .collect();
    if !rows.is_empty() {
        return rows;
    }
    [
        ("request_snippet", true, "You"),
        ("reply_snippet", false, "Vis"),
    ]
    .into_iter()
    .filter_map(|(k, user, label)| {
        Some(Message {
            label,
            user,
            thinking: false,
            at: None,
            text: non_blank(text(value, k))?.into(),
            raw: false,
        })
    })
    .collect()
}

pub(super) fn recents(value: &Value) -> Vec<Message> {
    let mut messages = Vec::new();
    for turn in value["turns"]
        .as_array()
        .into_iter()
        .flatten()
        .rev()
        .take(6)
    {
        let council = text(turn, "request_kind") == "council";
        let text_request = text(turn, "request");
        let note = council
            .then(|| non_blank(text(&turn["council"], "note")))
            .flatten();
        if let Some(request) = note.or_else(|| non_blank(text_request)) {
            let short: String = request.chars().take(999).collect();
            let request = if short.len() < request.len() {
                format!("{}…", short.trim_end())
            } else {
                short
            };
            messages.push(Message {
                label: if council { "Council" } else { "You" },
                user: true,
                thinking: false,
                at: millis(&turn["created_at"]),
                text: request,
                raw: council,
            });
        }
        if let Some(answer) = non_blank(text(turn, "answer")) {
            messages.push(Message {
                label: "Vis",
                user: false,
                thinking: false,
                at: None,
                text: answer.into(),
                raw: false,
            });
        }
    }
    messages
}

struct Syntax;
impl Highlighter for Syntax {
    fn highlight<'a>(&self, source: &'a str, language: &str) -> Cow<'a, str> {
        vis_tui_syntax::highlight(source, language)
    }
}

fn lines(message: &Message, cols: usize) -> Vec<Line> {
    if message.raw {
        return Vec::new();
    }
    let mut out: Vec<Line> = Vec::new();
    let mut blank = true;
    let options = Options {
        highlighter: &Syntax,
        ..Options::default()
    };
    for mut line in layout(&message.text, cols.max(1), options) {
        let empty = line.runs.iter().all(|r| r.text.trim().is_empty());
        if empty && blank {
            continue;
        }
        if line.wrap && !empty {
            justify_runs(&mut line.runs, cols, true);
        }
        out.push(line);
        blank = empty;
    }
    if blank {
        out.pop();
    }
    out
}

fn put_run(
    p: &mut Paint<'_>,
    mut x: usize,
    y: usize,
    end: usize,
    text: &str,
    query: &str,
    styles: (Style, Style),
) -> usize {
    let needle = query.trim().to_ascii_lowercase();
    let (style, mark) = styles;
    if needle.is_empty() {
        return p.put(x, y, &truncate_columns(text, end.saturating_sub(x)), style);
    }
    let lower = text.to_ascii_lowercase();
    let mut from = 0;
    for (i, _) in lower.match_indices(&needle) {
        x = p.put(
            x,
            y,
            &truncate_columns(&text[from..i], end.saturating_sub(x)),
            style,
        );
        x = p.put(
            x,
            y,
            &truncate_columns(&text[i..i + needle.len()], end.saturating_sub(x)),
            mark,
        );
        from = i + needle.len();
    }
    p.put(
        x,
        y,
        &truncate_columns(&text[from..], end.saturating_sub(x)),
        style,
    )
}

pub(super) struct Plan<'a> {
    pub x: usize,
    pub y: usize,
    pub cols: usize,
    pub end: usize,
    pub messages: &'a [Message],
    pub query: &'a str,
    pub zone: i32,
    pub bg: Color,
}

pub(super) fn paint(p: &mut Paint<'_>, plan: Plan<'_>) {
    let Plan {
        x,
        mut y,
        cols,
        end,
        messages,
        query,
        zone,
        bg,
    } = plan;
    let hint = p.color("dialog-hint");
    let fg = p.color("dialog-fg");
    let mark = plain(bg, p.color("dialog-hint-key")).add_modifier(Modifier::BOLD);
    for (i, m) in messages.iter().enumerate() {
        let lines = lines(m, cols);
        let after = messages.len() - i - 1;
        let body = if m.raw { 1 } else { lines.len() };
        let room = end.saturating_sub(y + usize::from(after > 0));
        if room < body + 1 && (i > 0 || room == 0) {
            if y < end {
                p.put(
                    x,
                    y,
                    &ellipsize(&more(messages.len() - i), cols),
                    plain(hint, bg),
                );
            }
            break;
        }
        let label_color = p.color(if m.user { "user-role-fg" } else { "ai-role-fg" });
        let next = p.put(
            x,
            y,
            &ellipsize(m.label, cols),
            plain(label_color, bg).add_modifier(Modifier::BOLD),
        );
        if next + 2 < x + cols {
            let details = [
                m.thinking.then_some("thinking".into()),
                m.at.map(|at| message_stamp(Some(at), zone)),
            ]
            .into_iter()
            .flatten()
            .collect::<Vec<_>>()
            .join("  ·  ");
            p.put(
                next + 2,
                y,
                &ellipsize(&details, x + cols - next - 2),
                plain(hint, bg),
            );
        }
        y += 1;
        if m.raw && room > 1 {
            put_run(
                p,
                x,
                y,
                x + cols,
                &ellipsize(&m.text, cols),
                query,
                (plain(fg, bg), mark),
            );
            y += 1;
        }
        for line in lines.into_iter().take(room.saturating_sub(1)) {
            let mut cursor = x;
            for run in line.runs {
                let mut style = plain(
                    if run.style.link || run.style.code {
                        p.color("dialog-hint-key")
                    } else if run.style.dim || run.style.quote {
                        hint
                    } else {
                        fg
                    },
                    bg,
                );
                if run.style.bold {
                    style = style.add_modifier(Modifier::BOLD);
                }
                if run.style.italic {
                    style = style.add_modifier(Modifier::ITALIC);
                }
                let visible = ansi::strip_sgr(&run.text);
                let needle = query.trim().to_ascii_lowercase();
                if visible.len() != run.text.len()
                    && (needle.is_empty() || !visible.to_ascii_lowercase().contains(&needle))
                {
                    let base = vis_tui_text::Style::new("dialog-hint-key", "dialog-bg");
                    for part in ansi::styled_runs(&run.text, base, base) {
                        let text = truncate_columns(&part.text, (x + cols).saturating_sub(cursor));
                        cursor = p.put(cursor, y, &text, style.fg(p.color(part.style.fg)));
                    }
                } else {
                    cursor = put_run(p, cursor, y, x + cols, &visible, query, (style, mark));
                }
                let text = ansi::strip_sgr(&run.text);
                if text == run.text
                    || (!query.is_empty()
                        && text
                            .to_ascii_lowercase()
                            .contains(&query.to_ascii_lowercase()))
                {
                    cursor = put_run(p, cursor, y, x + cols, &text, query, (style, mark));
                } else {
                    let base = if run.style.code {
                        vis_tui_text::Style::new("dialog-hint-key", "dialog-bg")
                    } else {
                        DIALOG
                    };
                    for token in ansi::styled_runs(&run.text, base, base) {
                        let ink = p.color(token.style.fg);
                        cursor = p.put(
                            cursor,
                            y,
                            &truncate_columns(&token.text, (x + cols).saturating_sub(cursor)),
                            style.fg(ink),
                        );
                    }
                }
            }
            y += 1;
        }
        if room <= body && after > 0 {
            p.put(x, y, &ellipsize(&more(after), cols), plain(hint, bg));
            break;
        }
        y += 1;
        if y >= end {
            break;
        }
    }
}

fn more(n: usize) -> String {
    format!("+{n} more message{}", if n == 1 { "" } else { "s" })
}
