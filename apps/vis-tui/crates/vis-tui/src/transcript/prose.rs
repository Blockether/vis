use std::{
    borrow::{Cow, Cow::Borrowed},
    sync::Arc,
};

use ratatui::style::Color;

use serde_json::Value;
use vis_tui_text::{
    Style, ansi, ellipsize,
    markdown::{self, Block, Options},
    table::{CsvOptions, csv_grid_lines, csv_stretch_widths, csv_widths, parse_csv},
    truncate_columns, width,
};

use super::{
    Target,
    model::list,
    paint::{BUTTON, CODE, Row, bold, ink},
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
            LayoutKind::Thinking => 7,
            _ => 4,
        })
        .max(1);
    if matches!(kind, LayoutKind::Answer | LayoutKind::TracedAnswer)
        || (kind == LayoutKind::User && native)
    {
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
        opaque_fences: &["vis-image", "vis-table"],
        code_spacing: kind != LayoutKind::Activity,
        hard_soft_breaks: kind == LayoutKind::Thinking,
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
    let mut output = Vec::new();
    let mut lines = lines.into_iter().peekable();
    while let Some(line) = lines.next() {
        if let Some(fence) = line.opaque_fence {
            if fence.language == "vis-table" {
                let margin = || Row::band(cols, vis_tui_text::ANSWER);
                if opts.code_spacing && output.is_empty() {
                    output.push(margin());
                }
                output.extend(table_card(
                    &fence.body,
                    cols,
                    inset,
                    room,
                    opts.code_spacing,
                ));
                if opts.code_spacing && lines.peek().is_none() {
                    output.push(margin());
                }
                continue;
            }
            let mut images = vec![fence.body];
            // A Markdown margin separates adjacent blocks, including consecutive images.
            let mut margin = None;
            while let Some(next) = lines.peek() {
                if next
                    .opaque_fence
                    .as_ref()
                    .is_some_and(|fence| fence.language == "vis-image")
                {
                    images.push(lines.next().unwrap().opaque_fence.unwrap().body);
                    margin = None;
                } else if margin.is_none() && next.block == Block::Margin {
                    margin = lines.next();
                } else {
                    break;
                }
            }
            output.extend(image_card(&images, cols, inset, user));
            if margin.is_some() {
                output.push(Row::band(cols, Style::new("answer-fg", "answer-bg")));
            }
        } else {
            let mut paint = markdown::paint_answer(&line);
            let target = match kind {
                LayoutKind::Answer
                | LayoutKind::TracedAnswer
                | LayoutKind::User
                | LayoutKind::Council => None,
                LayoutKind::Error => Some(Style::new("footer-error-fg", "warning-bg")),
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
            output.push(row);
        }
    }
    output
}

fn table_card(body: &str, cols: usize, inset: usize, room: usize, spacing: bool) -> Vec<Row> {
    const PREVIEW_ROWS: usize = 10;
    const RULE: Style = ink(CODE, "code-border-fg");
    let mut parts = body.splitn(6, '\n');
    let summary = parts.next().unwrap_or_default().trim();
    let name = parts.next().unwrap_or_default().trim();
    let csv = parts.nth(3).unwrap_or_default();
    let grid = parse_csv(csv);
    let target = (!grid.is_empty()).then(|| Target::Table {
        title: Arc::from(crate::view::label(if name.is_empty() {
            summary
        } else {
            name
        })),
        csv: Arc::from(csv),
    });
    let band = |style| {
        let mut row = Row::band(cols, style);
        if let Some(target) = &target {
            row.hit(inset, room, target.clone());
        }
        row.selection = (inset as u16, cols.saturating_sub(4) as u16);
        row
    };
    let x = inset + 2;
    let mut rows = Vec::new();
    if spacing {
        rows.push(band(CODE));
    }
    let mut title = band(RULE);
    title.push(
        x,
        truncate_columns(&crate::view::label(summary), room),
        bold(CODE),
    );
    rows.push(title);

    let shown = &grid[..grid.len().min(PREVIEW_ROWS + 1)];
    let grid_width = room.saturating_sub(4).max(12);
    let widths = csv_stretch_widths(&csv_widths(shown, grid_width), grid_width);
    let lines = csv_grid_lines(
        shown,
        grid_width,
        CsvOptions {
            widths: Some(&widths),
            ..CsvOptions::default()
        },
    );
    let limit = cols.saturating_sub(x);
    for (i, line) in lines.into_iter().enumerate() {
        let mut row = band(RULE);
        let line = truncate_columns(&line, limit);
        if let Some(inner) = line.strip_prefix('│') {
            let (ink, rule) = if i == 1 {
                (
                    bold(Style::new("table-head-ink", "table-head-band")),
                    Style::new("table-head-rule", "table-head-band"),
                )
            } else if (i - 3) % 2 == 1 {
                (
                    Style::new(CODE.fg, "table-zebra-band"),
                    Style::new(RULE.fg, "table-zebra-band"),
                )
            } else {
                (CODE, RULE)
            };
            let mut at = row.push(x, "│", RULE);
            let mut cells = inner.split('│').peekable();
            while let Some(cell) = cells.next() {
                at = row.push(at, cell, ink);
                if cells.peek().is_some() {
                    at = row.push(
                        at,
                        "│",
                        if cells.peek() == Some(&"") {
                            RULE
                        } else {
                            rule
                        },
                    );
                }
            }
        } else {
            row.push(x, line, RULE);
        }
        rows.push(row);
    }
    let hidden = grid.len() - shown.len();
    if hidden > 0 {
        let mut hint = band(RULE);
        let plural = if hidden == 1 { "" } else { "s" };
        let text =
            format!("… {hidden} more row{plural} — click the table to page, sort and select");
        hint.push(x, truncate_columns(&text, room), RULE);
        rows.push(hint);
    }
    if spacing {
        rows.push(band(CODE));
    }
    rows
}

struct Image<'a> {
    name: String,
    label: String,
    path: Option<&'a str>,
}

fn image_parts(body: &str) -> Image<'_> {
    let mut lines = body.lines().map(str::trim);
    let caption = lines.next().unwrap_or_default();
    let path = lines
        .next()
        .filter(|path| !path.is_empty() && !path.chars().any(char::is_control));
    let mime = lines.next().unwrap_or_default();
    let dimensions = lines.next().filter(|size| {
        size.split_once('x')
            .is_some_and(|(w, h)| w.parse::<u32>().is_ok() && h.parse::<u32>().is_ok())
    });
    let bytes = lines.next().filter(|size| !size.is_empty());
    let name = caption
        .strip_prefix("[Image")
        .and_then(|label| label.split_once(": "))
        .and_then(|(_, label)| label.strip_suffix(']'))
        .filter(|name| !name.is_empty())
        .or_else(|| path.and_then(|path| path.rsplit('/').next()))
        .unwrap_or("Image");
    let format = name
        .rsplit_once('.')
        .map(|(_, ext)| ext)
        .or_else(|| mime.strip_prefix("image/"))
        .filter(|ext| !ext.is_empty())
        .map_or_else(|| "File".into(), str::to_ascii_uppercase);
    let label = [
        Some(format.as_str()),
        dimensions,
        bytes,
        path.is_none().then_some("Unavailable"),
    ]
    .into_iter()
    .flatten()
    .collect::<Vec<_>>()
    .join(" · ");
    Image {
        name: crate::view::label(name),
        label: crate::view::label(&label),
        path,
    }
}

fn image_card(bodies: &[String], cols: usize, inset: usize, user: bool) -> Vec<Row> {
    let card = if user {
        cols
    } else {
        cols.saturating_sub(inset)
    };
    if card < 4 {
        return Vec::new();
    }
    let frame = ink(CODE, "turn-separator-fg");
    let band = || {
        let mut row = Row::new();
        row.fill = Some((inset, card, frame));
        if user {
            // Measure the authored row, not the full-width card frame.
            row.source_width = std::num::NonZeroU16::new(1);
        }
        row
    };
    let rule = |left, right, style| {
        let mut row = band();
        row.push(inset, left, frame);
        row.push(inset + 1, "─".repeat(card - 2), style);
        row.push(inset + card - 1, right, frame);
        row
    };
    let images: Vec<_> = bodies.iter().map(|body| image_parts(body)).collect();
    let name_col = images
        .iter()
        .map(|image| width(&image.name) + 3)
        .max()
        .unwrap_or_default()
        .min(28);
    let mut rows = vec![rule("┌", "┐", frame)];
    for (i, image) in images.iter().enumerate() {
        if i > 0 {
            rows.push(rule("├", "┤", ink(CODE, "answer-sep-fg")));
        }
        let mut row = band();
        if user {
            // The authored row includes a card marker and two spaces.
            // Its padding also includes one cell outside the Rust content lane.
            let measured = (4 + width(&image.name) + width(&image.label)).min(cols);
            row.source_width = u16::try_from(measured)
                .ok()
                .and_then(std::num::NonZeroU16::new);
            row.fill = Some((inset, card, ink(CODE, "footer-fg-muted")));
        }
        row.push(inset, "│", frame);
        row.push(inset + card - 1, "│", frame);
        let button = " Open ";
        let button_col = card.saturating_sub(width(button) + 2);
        let show_button = image.path.is_some() && button_col > 3;
        let room = if show_button {
            button_col - 3
        } else {
            card - 4
        };
        let name_col = name_col.min(room.saturating_sub(width(&image.label)).max(4));
        let name = ellipsize(&image.name, room.min(name_col.saturating_sub(3)));
        let label = ellipsize(&image.label, room.saturating_sub(name_col));
        row.push(inset + 2, name, bold(ink(CODE, "text-fg")));
        row.push(inset + 2 + name_col, label, ink(CODE, "footer-fg-muted"));
        if let Some(path) = image.path.filter(|_| show_button) {
            row.push(inset + button_col, button, BUTTON);
            row.hit(inset, card, Target::Path(path.to_owned()));
        }
        rows.push(row);
    }
    rows.push(rule("└", "┘", frame));
    rows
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
