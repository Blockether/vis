use std::borrow::{Cow, Cow::Borrowed};

use ratatui::style::Color;

use serde_json::Value;
use vis_tui_text::{
    Style, ansi, ellipsize,
    markdown::{self, Block, Options},
};

use super::{
    Target,
    model::list,
    paint::{CODE, Row, bold},
};

struct Syntax;
impl markdown::Highlighter for Syntax {
    fn highlight<'a>(&self, source: &'a str, language: &str) -> Cow<'a, str> {
        vis_tui_syntax::highlight(source, language)
    }
}

struct Mermaid;
impl markdown::Diagram for Mermaid {
    fn draw(&self, source: &str, width: usize) -> Result<Vec<String>, String> {
        let diagram = vis_tui_mermaid::draw(source, width, |role| {
            let code = match role {
                "code-syntax-comment-fg" => 90,
                "code-error-fg" => 91,
                "code-syntax-string-fg" => 31,
                "warning-fg" => 33,
                "code-success-fg" => 32,
                "code-syntax-keyword-fg" => 36,
                "code-syntax-number-fg" => 34,
                "code-syntax-special-fg" => 35,
                "text-fg" => 37,
                _ => 0,
            };
            Some(Color::Indexed(code))
        })?;
        Ok(diagram
            .into_iter()
            .map(|line| {
                let mut out = String::new();
                for span in line.spans {
                    if let Some(Color::Indexed(code)) = span.style.fg {
                        out.push_str(&format!("\x1b[{code}m"));
                    }
                    out.push_str(&span.content);
                }
                out.push_str("\x1b[0m");
                out
            })
            .collect())
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum LayoutKind {
    Answer,
    TracedAnswer,
    Error,
    User,
    Council,
    Activity,
    Thinking,
}

pub(super) fn rows(text: &str, cols: usize, inset: usize, kind: LayoutKind) -> Vec<Row> {
    rows_with_images(text, cols, inset, kind, false)
}

pub(super) fn rows_with_images(
    text: &str,
    cols: usize,
    inset: usize,
    kind: LayoutKind,
    native: bool,
) -> Vec<Row> {
    let room = cols
        .saturating_sub(match kind {
            LayoutKind::Activity => inset + 5,
            LayoutKind::TracedAnswer => 7,
            _ => 4,
        })
        .max(1);
    if matches!(
        kind,
        LayoutKind::Answer | LayoutKind::TracedAnswer | LayoutKind::User
    ) {
        return super::images::layout(text, cols, inset, room, native, |part| {
            plain_rows(part, cols, inset, kind, room)
        });
    }
    plain_rows(text, cols, inset, kind, room)
}

fn plain_rows(text: &str, cols: usize, inset: usize, kind: LayoutKind, room: usize) -> Vec<Row> {
    let user = matches!(kind, LayoutKind::User | LayoutKind::Council);
    let opts = Options {
        highlighter: &Syntax,
        diagram: Some(&Mermaid),
        code_spacing: kind != LayoutKind::Activity,
        full_justify: user,
        ..Options::default()
    };
    let source = if kind == LayoutKind::Council {
        Cow::Owned(text.lines().collect::<Vec<_>>().join("\n\n"))
    } else if kind == LayoutKind::User {
        linkify(text)
    } else {
        Borrowed(text)
    };
    let mut lines = markdown::layout(&source, room, opts);
    if user {
        while lines.last().is_some_and(|line| line.block == Block::Margin) {
            lines.pop();
        }
        if lines
            .first()
            .is_some_and(|line| line.block == Block::Margin)
        {
            lines.remove(0);
        }
    }
    lines
        .into_iter()
        .map(|line| {
            let mut paint = markdown::paint_answer(&line);
            let target = match kind {
                LayoutKind::Answer | LayoutKind::TracedAnswer => None,
                LayoutKind::Error => Some(Style::new("footer-error-fg", "warning-bg")),
                LayoutKind::User | LayoutKind::Council => {
                    Some(Style::new("answer-fg", "user-bubble-bg"))
                }
                LayoutKind::Activity => Some(CODE),
                LayoutKind::Thinking => Some(Style {
                    italic: true,
                    ..Style::new("dialog-hint", "iteration-header-bg")
                }),
            };
            let (x, line_fill) = if kind == LayoutKind::Activity && line.block == Block::Code {
                (inset.saturating_sub(2), true)
            } else {
                (inset, false)
            };
            let style_map = |mut style: Style| {
                if let Some(target) = target {
                    if style.bg == "answer-bg" {
                        style.bg = target.bg;
                    }
                    if style.fg == "answer-fg" {
                        style.fg = target.fg;
                    }
                    style.italic |= target.italic;
                }
                style
            };
            let base = style_map(paint.base);
            let mut row = Row::band(cols, base);
            if line.block != Block::Margin && line.block != Block::TableBorder {
                row.selection = (x as u16, cols.saturating_sub(4) as u16);
            }
            if line_fill || !paint.overlays.is_empty() {
                // Nested code starts within the prose surface; text and copy use only the foreground runs.
                if let Some((at, style)) = paint.overlays.pop() {
                    row.fill = Some((x + at, cols.saturating_sub(x + at), style_map(style)));
                }
            }
            let links = line.links();
            let limit = if user && links.iter().any(|span| span.width > room) {
                room
            } else {
                cols.saturating_sub(x)
            };
            for (start, run) in paint.runs {
                let txt = vis_tui_text::truncate_columns(&run.text, limit.saturating_sub(start));
                row.push(x + start, txt, style_map(run.style));
            }
            for span in links {
                row.hit(
                    x + span.col,
                    span.width.min(limit.saturating_sub(span.col)),
                    Target::Link {
                        url: span.url.to_string(),
                        user: kind == LayoutKind::User,
                    },
                );
            }
            row
        })
        .collect()
}

/// Keep bare link text intact while giving the Markdown parser a destination.
fn linkify(text: &str) -> Cow<'_, str> {
    if !text.contains("://") {
        return Borrowed(text);
    }
    let mut out = String::new();
    let mut fence = None;
    for line in text.split_inclusive('\n') {
        let trimmed = line.trim_start_matches(' ');
        let marker = trimmed.chars().next();
        let n = trimmed.chars().take_while(|c| Some(*c) == marker).count();
        if let Some((ch, size)) = fence {
            out.push_str(line);
            if marker == Some(ch) && n >= size {
                fence = None;
            }
            continue;
        }
        if n >= 3
            && let Some(ch @ ('`' | '~')) = marker
        {
            fence = Some((ch, n));
            out.push_str(line);
            continue;
        }
        if line.starts_with("    ") || line.starts_with('\t') {
            out.push_str(line);
            continue;
        }
        let (mut at, mut code) = (0, 0);
        while at < line.len() {
            let rest = &line[at..];
            let c = rest.chars().next().expect("nonempty text");
            if c == '`' {
                let size = rest.bytes().take_while(|b| *b == b'`').count();
                if code == size {
                    code = 0;
                } else if code == 0 {
                    code = size;
                }
                out.push_str(&rest[..size]);
                at += size;
                continue;
            }
            let after = ["https://", "http://", "file:///"]
                .into_iter()
                .find(|p| rest.starts_with(p));
            let prev = line[..at].chars().next_back();
            let in_explicit = prev == Some('(') && line[..at].ends_with("](");
            if code == 0
                && !in_explicit
                && !prev.is_some_and(|p| p.is_alphanumeric() || matches!(p, '_' | '<'))
                && let Some(prefix) = after
            {
                let end = rest
                    .find(|x: char| {
                        x.is_whitespace() || matches!(x, '"' | '\'' | '<' | '>' | '`' | '[' | ']')
                    })
                    .unwrap_or(rest.len());
                let mut url = rest[..end].trim_end_matches(['.', '!', '?', ':', ';', ',']);
                while url.ends_with(')') && url.matches(')').count() > url.matches('(').count() {
                    url = url[..url.len() - 1].trim_end_matches(['.', '!', '?', ':', ';', ',']);
                }
                if url.len() > prefix.len() {
                    out.push('<');
                    out.push_str(url);
                    out.push('>');
                    at += url.len();
                    continue;
                }
            }
            out.push(c);
            at += c.len_utf8();
        }
    }
    Cow::Owned(out)
}

pub(super) fn fence(raw: &str, language: &str) -> String {
    let max_run = raw
        .as_bytes()
        .split(|b| *b != b'`')
        .map(<[u8]>::len)
        .max()
        .unwrap_or_default();
    let mark = "`".repeat(3.max(max_run.saturating_add(1)));
    format!("{mark}{language}\n{raw}\n{mark}")
}

pub(super) fn table(block: &Value) -> String {
    let cols = list(block, "columns");
    if cols.is_empty() {
        return String::new();
    }
    let row = |cells: &[Value]| {
        format!(
            "| {} |",
            cells
                .iter()
                .map(|c| {
                    let raw = c.as_str().map_or_else(|| c.to_string(), str::to_owned);
                    raw.replace('|', "\\|").replace('\n', " ")
                })
                .collect::<Vec<_>>()
                .join(" | ")
        )
    };
    let mut result = vec![
        row(cols),
        format!("|{}|", vec!["---"; cols.len()].join("|")),
    ];
    for r in list(block, "rows") {
        if let Some(cells) = r.as_array() {
            result.push(row(cells));
        }
    }
    result.join("\n")
}

pub(super) fn code_rows(code: &str, lang: &str, room: usize) -> Vec<String> {
    let code = if code.contains("\x1b[") {
        Borrowed(code)
    } else {
        vis_tui_syntax::highlight(code, lang)
    };
    code.lines()
        .flat_map(|line| {
            ansi::fold(line, room.max(1))
                .into_iter()
                .map(Cow::into_owned)
        })
        .collect()
}

pub(super) fn code_line(cols: usize, text: &str, start: usize) -> Row {
    let mut row = Row::band(cols, CODE);
    row.selection = (start as u16, cols.saturating_sub(4) as u16);
    let mut at = start;
    for run in ansi::styled_runs(text, CODE, CODE) {
        at = row.push(at, run.text, run.style);
    }
    row
}

pub(super) fn labelled(row: &mut Row, col: usize, label: &str, style: Style, max: usize) -> usize {
    let label = ellipsize(label, max);
    row.push(col, label, bold(style))
}
