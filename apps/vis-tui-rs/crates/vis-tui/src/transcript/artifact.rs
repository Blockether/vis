//! Durable file attachment cards from iteration descriptors.
use serde_json::Value;
use vis_tui_text::{Style, ellipsize, width};

use super::{
    Bubble, Disclosure, Target,
    model::{list, text},
    paint::{BUTTON, CODE, Row, bold, ink},
};
use crate::media::{artifact_inspector, attachments::format_bytes};

fn file_kind(value: &Value, name: &str) -> String {
    let mime = text(value, "media_type").trim().to_ascii_lowercase();
    match mime.as_str() {
        "text/html" => "HTML".into(),
        "application/pdf" => "PDF".into(),
        "text/plain" => "Text".into(),
        "text/markdown" => "Markdown".into(),
        "text/csv" => "CSV".into(),
        "application/json" => "JSON".into(),
        _ => name
            .rsplit_once('.')
            .map(|(_, ext)| ext)
            .filter(|ext| {
                (1..=8).contains(&ext.len()) && ext.bytes().all(|b| b.is_ascii_alphanumeric())
            })
            .or_else(|| mime.strip_prefix("image/").filter(|sub| !sub.is_empty()))
            .map_or_else(|| "File".into(), str::to_ascii_uppercase),
    }
}

fn spaced_bytes(size: u64) -> String {
    let label = format_bytes(size);
    let unit = label.find(char::is_alphabetic).unwrap_or(label.len());
    format!("{} {}", &label[..unit], &label[unit..])
}

fn card_label(file: &artifact_inspector::Row) -> String {
    let mut label = file_kind(&file.value, &file.filename);
    if let Some(size) = file.value["size"].as_u64() {
        label.push_str(&format!(" · {}", spaced_bytes(size)));
    }
    if file.reference() {
        label.push_str(&format!(" · on gateway {}", text(&file.value, "path")));
    }
    crate::view::label(&label)
}

fn file_card_row(
    file: &artifact_inspector::Row,
    session: &str,
    name_col: usize,
    cols: usize,
) -> Row {
    let frame = ink(CODE, "turn-separator-fg");
    let mut row = Row::band(cols, frame);
    row.push(0, "│", frame);
    row.push(cols - 1, "│", frame);
    let button = " Open ";
    let button_col = cols.saturating_sub(width(button) + 2);
    let can_open = file.attachment(session).is_some() && button_col > 3;
    let room = if can_open { button_col - 3 } else { cols - 4 };
    let label = card_label(file);
    let name_col = name_col.min(room.saturating_sub(width(&label)).max(4));
    row.push(
        2,
        ellipsize(
            &crate::view::label(&file.filename),
            room.min(name_col.saturating_sub(3)),
        ),
        bold(ink(CODE, "text-fg")),
    );
    row.push(
        2 + name_col,
        ellipsize(&label, room.saturating_sub(name_col)),
        ink(CODE, "footer-fg-muted"),
    );
    if can_open {
        let target = Target::Artifact(file.value.clone());
        row.hit(0, cols, target.clone());
        row.push(button_col, button, BUTTON);
        row.hit(button_col, width(button), target);
    }
    row
}

pub(super) fn recordings(step: &Value) -> impl Iterator<Item = &Value> {
    list(step, "attachments").iter().filter(|value| {
        text(value, "media_type")
            .split(';')
            .next()
            .is_some_and(|mime| {
                mime.trim()
                    .eq_ignore_ascii_case("application/vnd.vis.live+ndjson")
            })
    })
}

pub(super) fn recorded_rows(rows: &mut Vec<Row>, step: &Value, cols: usize) {
    for value in recordings(step) {
        let title = text(value, "filename").trim_end_matches(".live.ndjson");
        let title = title.split_whitespace().collect::<Vec<_>>().join(" ");
        let style = Style::new("code-result-fg", "result-bg");
        let button = " Recorded ";
        let button_col = cols.saturating_sub(width(button) + 2);
        let mut row = Row::band(cols, bold(style));
        row.push(
            0,
            ellipsize(&format!("LIVE {title}"), button_col.saturating_sub(1)),
            bold(style),
        );
        if button_col > 0 {
            row.push(button_col, button, BUTTON);
            row.hit(
                button_col,
                width(button),
                Target::LiveArtifact {
                    value: value.clone(),
                    receipt: true,
                },
            );
        }
        rows.push(Row::new());
        rows.push(row);
    }
}

fn standalone_file(value: &Value) -> bool {
    let mime = text(value, "media_type");
    value["storage"] == "reference"
        || (!matches!(text(value, "kind"), "image" | "table")
            && !mime.starts_with("image/")
            && !mime.starts_with("video/")
            && !mime.starts_with("application/vnd.vis."))
}

pub(super) fn files(
    rows: &mut Vec<Row>,
    bubble: &Bubble,
    step: &Value,
    index: usize,
    cols: usize,
    folds: &Disclosure,
) {
    if cols < 4 {
        return;
    }
    let files: Vec<_> = list(step, "attachments")
        .iter()
        .filter(|v| standalone_file(v))
        .map(artifact_inspector::Row::produced)
        .collect();
    if files.is_empty() {
        return;
    }
    let session = bubble.session.as_deref().unwrap_or_default();
    let frame = ink(CODE, "turn-separator-fg");
    let rule = |left, right, style| {
        let mut row = Row::band(cols, frame);
        row.push(0, left, frame);
        row.push(1, "─".repeat(cols - 2), style);
        row.push(cols - 1, right, frame);
        row
    };
    rows.push(Row::new());
    let mut top = rule("┌", "┐", frame);
    let group = files.len() > 1;
    let fold = format!("{}:{}:attachments", bubble.id, index + 1);
    let open = !group || session.is_empty() || folds.open(&fold, false);
    if group {
        let mark = if session.is_empty() {
            ""
        } else if open {
            "▾ "
        } else {
            "▸ "
        };
        let size = files.iter().try_fold(0_u64, |sum, file| {
            sum.checked_add(file.value["size"].as_u64()?)
        });
        let total = size.map_or_else(String::new, |n| format!(" · {}", spaced_bytes(n)));
        top.push(
            2,
            ellipsize(&format!(" {mark}{} files{total} ", files.len()), cols - 4),
            bold(ink(CODE, "text-fg")),
        );
        if !session.is_empty() {
            top.hit(0, cols, Target::Toggle(fold));
        }
    }
    rows.push(top);
    if open {
        let name_col = files
            .iter()
            .map(|file| width(&file.filename) + 3)
            .max()
            .unwrap_or(0)
            .min(28);
        for (i, file) in files.iter().enumerate() {
            if i > 0 {
                rows.push(rule("├", "┤", ink(CODE, "answer-sep-fg")));
            }
            rows.push(file_card_row(file, session, name_col, cols));
        }
    }
    rows.push(rule("└", "┘", frame));
}
