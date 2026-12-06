//! Lay out the image cards carried by transcript Markdown.

use std::{ops::Range, sync::Arc};

use pulldown_cmark::{CodeBlockKind, Event, Parser, Tag};
use vis_tui_text::{Style, ellipsize, width};

use super::Target;
use super::paint::{BUTTON, CODE, Row, bold, ink};
use crate::media::{native::ImageSource, terminal_image::Pixels};

#[derive(Clone, Debug)]
pub(super) struct ImageRow {
    pub image: Arc<ImageSource>,
    pub col: usize,
    pub index: u16,
}

#[derive(Debug)]
struct Image<'a> {
    name: &'a str,
    label: String,
    path: &'a str,
    mime: &'a str,
    size: Option<Pixels>,
    offset: usize,
}

fn parse(body: &str, offset: usize) -> Option<Image<'_>> {
    let mut lines = body.lines().skip(1);
    let caption = lines.next()?.strip_prefix("[Image");
    let path = lines.next()?.trim();
    let mime = lines.next()?.trim();
    let dims = lines.next()?.trim();
    let size = dims.split_once('x').and_then(|(w, h)| {
        let (width, height) = (w.parse().ok()?, h.parse().ok()?);
        (width > 0 && height > 0).then_some(Pixels { width, height })
    });
    let name = caption
        .and_then(|s| {
            s.strip_suffix(']')?
                .split_once(": ")
                .map(|(_, title)| title)
        })
        .map(|s| {
            let s = s.split_once(',').map_or(s, |(s, _)| s);
            s.strip_suffix(dims).map_or(s, str::trim_end)
        })
        .filter(|s| !s.is_empty())
        .or_else(|| path.rsplit(['/', '\\']).next().filter(|s| !s.is_empty()))
        .unwrap_or("Image");
    let ext = name
        .rsplit_once('.')
        .map(|(_, ext)| ext)
        .filter(|s| s.len() <= 8 && !s.is_empty() && s.bytes().all(|b| b.is_ascii_alphanumeric()));
    let mut label = ext
        .or_else(|| mime.strip_prefix("image/"))
        .unwrap_or("File")
        .to_ascii_uppercase();
    for value in [
        size.map(|_| dims),
        lines.next().map(str::trim),
        path.is_empty().then_some("Unavailable"),
    ]
    .into_iter()
    .flatten()
    .filter(|s| !s.is_empty())
    {
        label.push_str(" · ");
        label.push_str(value);
    }
    Some(Image {
        name,
        label,
        path,
        mime,
        size,
        offset,
    })
}

fn blocks(text: &str) -> Vec<(Range<usize>, Image<'_>)> {
    let mut found = Vec::new();
    let mut depth = 0usize;
    for (event, range) in Parser::new(text).into_offset_iter() {
        match event {
            Event::Start(Tag::CodeBlock(CodeBlockKind::Fenced(lang)))
                if depth == 0 && lang.as_ref() == "vis-image" =>
            {
                let block = &text[range.clone()];
                if block.starts_with("````")
                    && block.trim_end().ends_with("\n````")
                    && let Some(image) = parse(block, range.start)
                {
                    found.push((range, image));
                }
                depth += 1;
            }
            Event::Start(_) => depth += 1,
            Event::End(_) => depth = depth.saturating_sub(1),
            _ => {}
        }
    }
    found
}

pub(super) fn layout(
    text: &str,
    cols: usize,
    inset: usize,
    room: usize,
    native: bool,
    prose: impl Fn(&str) -> Vec<Row>,
) -> Vec<Row> {
    if !text.contains("````vis-image") {
        return prose(text);
    }
    let found = blocks(text);
    if found.is_empty() || room < 18 {
        return prose(text);
    }
    let mut rows = Vec::new();
    let mut cursor = 0;
    let mut found = found.into_iter().peekable();
    while let Some((range, image)) = found.next() {
        let preceding = &text[cursor..range.start];
        if !preceding.trim().is_empty() {
            rows.extend(prose(preceding.trim_end()));
        }
        // Lanterna's join-pieces does not add a gap after a blank layout row.
        if rows.last().is_some_and(|row| !gap(row)) {
            rows.push(Row::new());
        }
        cursor = range.end;
        let mut group = vec![image];
        while found
            .peek()
            .is_some_and(|(next, _)| text[cursor..next.start].trim().is_empty())
        {
            let (next, image) = found.next().expect("peeked image");
            group.push(image);
            cursor = next.end;
        }
        card(
            &mut rows,
            &group,
            inset,
            if native && inset == 2 {
                cols
            } else {
                cols.saturating_sub(inset * 2)
            },
            room,
            native,
        );
    }
    let tail = &text[cursor..];
    if !tail.trim().is_empty() {
        let after = prose(tail.trim_start_matches(['\r', '\n']));
        if after.first().is_some_and(|row| !gap(row)) {
            rows.push(Row::new());
        }
        rows.extend(after);
    }
    rows
}

fn gap(row: &Row) -> bool {
    row.hits.is_empty()
        && row.image.is_none()
        && row.runs.iter().all(|(_, run)| run.text.trim().is_empty())
}

const BORDER: Style = ink(CODE, "turn-separator-fg");
const RULE: Style = ink(CODE, "answer-sep-fg");
const MUTED: Style = ink(CODE, "footer-fg-muted");
const LABEL: Style = ink(CODE, "text-fg");
const OPEN: &str = " Open externally ";
const OPEN_FILE: &str = " Open ";

fn frame(x: usize, w: usize, part: (char, char), separator: bool) -> Row {
    let mut row = Row::new();
    row.fill = Some((x, w, BORDER));
    row.push(x, part.0.to_string(), BORDER);
    row.push(x + w - 1, part.1.to_string(), BORDER);
    if part.0 != '│' {
        row.push(
            x + 1,
            "─".repeat(w - 2),
            if separator { RULE } else { BORDER },
        );
    }
    row
}

fn card(out: &mut Vec<Row>, images: &[Image<'_>], x: usize, w: usize, room: usize, native: bool) {
    // The user rail is painted after every row and supplies the next row's fill ink.
    let user = native && x == 2;
    let start = out.len();
    let thumb = (room.saturating_sub(4) / 3).clamp(8, 24);
    let height = ((9 * thumb + 16) / 32).max(4);
    let joint = x + thumb + 3;
    let mut top = frame(x, w, ('┌', '┐'), false);
    if native {
        top.push(joint, "┬", BORDER);
    } else if images.len() > 1 {
        top.push(x + 2, format!(" {} files ", images.len()), bold(LABEL));
    }
    out.push(top);
    let name_width = (images
        .iter()
        .map(|i| width(i.name))
        .max()
        .unwrap_or_default()
        + 3)
    .min(28);
    for (i, image) in images.iter().enumerate() {
        if i > 0 {
            let mut line = frame(x, w, ('├', '┤'), true);
            if native {
                line.push(joint, "┼", RULE);
            }
            out.push(line);
        }
        if native {
            let source = image.size.filter(|_| !image.path.is_empty()).map(|size| {
                Arc::new(ImageSource {
                    path: image.path.to_owned(),
                    mime: image.mime.to_owned(),
                    size,
                    offset: image.offset,
                    cols: thumb as u16,
                    rows: height as u16,
                })
            });
            let at = joint + 2;
            let room = (x + w - 2).saturating_sub(at);
            for index in 0..if image.size.is_some() { height } else { 4 } {
                let mut row = frame(x, w, ('│', '│'), false);
                // The fill uses the last foreground color of the preceding row.
                let fill = match index {
                    0 if i == 0 => BORDER,
                    1 => LABEL,
                    2 => MUTED,
                    4 if !image.path.is_empty() && room >= width(OPEN) => ink(CODE, "button-fg"),
                    _ => RULE,
                };
                row.fill = Some((x, w, fill));
                row.push(joint, "│", RULE);
                if let Some(image) = &source {
                    row.image = Some(ImageRow {
                        image: Arc::clone(image),
                        col: x + 2,
                        index: index as u16,
                    });
                } else if index == 0 {
                    row.push(x + 2, ellipsize("No preview", thumb), MUTED);
                }
                match index {
                    0 => {
                        row.push(at, ellipsize(image.name, room), bold(LABEL));
                    }
                    1 => {
                        row.push(at, ellipsize(&image.label, room), MUTED);
                    }
                    3 if !image.path.is_empty() && room >= width(OPEN) => {
                        row.push(at, OPEN, BUTTON);
                        row.hit(at, width(OPEN), Target::Path(image.path.to_owned()));
                    }
                    _ => {}
                }
                out.push(row);
            }
        } else {
            let mut row = frame(x, w, ('│', '│'), false);
            let at = x + 2;
            let button = (!image.path.is_empty() && w > width(OPEN_FILE) + 10).then_some(OPEN_FILE);
            let button_at = x + w - 2 - button.map_or(0, width);
            let room = button_at.saturating_sub(at + usize::from(button.is_some()));
            let name_col = name_width.min(room.saturating_sub(width(&image.label)).max(4));
            row.push(
                at,
                ellipsize(image.name, room.min(name_col.saturating_sub(3))),
                bold(LABEL),
            );
            row.push(
                at + name_col,
                ellipsize(&image.label, room.saturating_sub(name_col)),
                MUTED,
            );
            if let Some(label) = button {
                row.push(button_at, label, BUTTON);
                row.hit(x, w, Target::Path(image.path.to_owned()));
            }
            out.push(row);
        }
    }
    if native {
        let mut rule = frame(x, w, ('├', '┤'), true);
        rule.push(joint, "┴", RULE);
        out.push(rule);
        let mut hint = frame(x, w, ('│', '│'), false);
        hint.fill = Some((x, w, RULE));
        hint.push(
            x + 2,
            ellipsize(
                "Click a thumbnail or press C-x a v to view pictures. C-x a o opens the newest.",
                w - 4,
            ),
            MUTED,
        );
        out.push(hint);
    }
    out.push(frame(x, w, ('└', '┘'), false));
    if user {
        for row in &mut out[start..] {
            if let Some((_, _, style)) = &mut row.fill {
                *style = ink(*style, "user-role-fg");
            }
            // Measure the source line for the bubble pad, not the wide card frame.
            let measured = row
                .runs
                .iter()
                .filter(|(_, run)| matches!(run.style.fg, "text-fg" | "footer-fg-muted"))
                .map(|(_, run)| width(&run.text))
                .max()
                .unwrap_or_default();
            row.source_width = u16::try_from(measured + 2)
                .ok()
                .and_then(std::num::NonZeroU16::new);
        }
    }
}
