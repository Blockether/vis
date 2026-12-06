//! Compact live rows for collection nodes.
use super::{
    Pane,
    layout::{self, Control, DEFAULT_FG, HINT, KEY, Row, Segment},
    model::{count, flag, items, text},
    paint::{B, I, NO},
};
use layout::{flat, glyph, ink, markdown_inline, markdown_lines, plain, tone};
use serde_json::Value;
use vis_tui_width::{ellipsize, pad_left, width};

fn packet(id: &str, runs: Vec<Segment>) -> Row {
    Row {
        segments: runs,
        ..plain(id, "", DEFAULT_FG, NO)
    }
}
fn more(id: &str, behind: usize, what: &str) -> Row {
    Row {
        control: Some(Control::Expand(id.into())),
        ..plain(
            id,
            format!(
                "+ {behind} more {what}{}",
                if behind == 1 { "" } else { "s" }
            ),
            KEY,
            B,
        )
    }
}
fn empty(id: &str, name: &str) -> Vec<Row> {
    vec![plain(id, format!("no {name} yet"), HINT, I)]
}
fn runs_width(runs: &[Segment]) -> usize {
    runs.iter().map(|r| width(&r.text)).sum()
}
fn list(pane: &Pane, node: &Value, id: &str, cols: usize) -> Vec<Row> {
    let data = items(&node["items"]);
    if data.is_empty() {
        return empty(id, "items");
    }
    let shown = if pane.expanded.contains(id) {
        data.len()
    } else {
        data.len().min(layout::NODE_WINDOW)
    };
    let mut rows = vec![];
    for (i, item) in data.iter().take(shown).enumerate() {
        let key = text(&item["id"]);
        let flags = if pane.fresh_items.get(id).is_some_and(|s| s.contains(key)) {
            B
        } else {
            NO
        };
        let role = tone(&item["tone"], DEFAULT_FG);
        let mark = if flag(&node["is_ordered"]) {
            format!(
                "{}. ",
                pad_left(&(1 + i).to_string(), data.len().to_string().len())
            )
        } else {
            format!("{} ", glyph(&item["tone"], "•"))
        };
        let label = flat(&item["text"]);
        let detail = flat(&item["detail"]);
        let mut runs = markdown_inline(&label, role, flags);
        if !detail.is_empty() {
            runs.push(ink(" — ", HINT, NO));
            runs.extend(markdown_inline(&detail, HINT, NO));
        }
        let room = cols.saturating_sub(width(&mark)).max(1);
        let lines = if runs_width(&runs) <= room {
            vec![runs]
        } else {
            let mut lines = markdown_lines(&label, room, role, flags);
            lines.extend(markdown_lines(&detail, room, HINT, NO));
            lines
        };
        let lead = if item["tone"].is_null() { HINT } else { role };
        for (i, mut runs) in lines.into_iter().enumerate() {
            runs.insert(
                0,
                ink(
                    if i == 0 {
                        mark.clone()
                    } else {
                        " ".repeat(width(&mark))
                    },
                    lead,
                    flags,
                ),
            );
            rows.push(packet(id, runs).with_item(key));
        }
    }
    if shown < data.len() {
        rows.push(more(id, data.len() - shown, "item"));
    }
    rows
}
fn chart(node: &Value, id: &str, cols: usize) -> Vec<Row> {
    let series = items(&node["series"]);
    let cats = items(&node["categories"]);
    let n = series
        .iter()
        .map(|s| items(&s["values"]).len())
        .max()
        .unwrap_or(0);
    if n == 0 {
        return empty(id, "values");
    }
    let max = series
        .iter()
        .flat_map(|v| items(&v["values"]))
        .filter_map(Value::as_f64)
        .map(f64::abs)
        .fold(0., f64::max)
        .max(1.0);
    let mut rows = vec![];
    for (i, cat) in (0..n).map(|i| (i, cats.get(i).map_or_else(|| (i + 1).to_string(), flat))) {
        for (j, s) in series.iter().enumerate() {
            if let Some(v) = items(&s["values"]).get(i).and_then(Value::as_f64) {
                let lead = format!("{} ", if j == 0 { cat.as_str() } else { "" });
                let tail = format!(" {v}");
                let span = cols.saturating_sub(width(&lead) + width(&tail));
                rows.push(packet(
                    id,
                    vec![
                        ink(lead, HINT, NO),
                        ink(
                            "━".repeat((span as f64 * v.abs() / max).round() as usize),
                            tone(&s["tone"], KEY),
                            NO,
                        ),
                        ink(tail, DEFAULT_FG, NO),
                    ],
                ));
            }
        }
    }
    rows
}
fn board(node: &Value, id: &str, cols: usize) -> Vec<Row> {
    let data = items(&node["issues"]);
    let mut rows = vec![];
    for col in items(&node["columns"]) {
        let mut issues: Vec<_> = data.iter().filter(|n| n["column"] == col["id"]).collect();
        issues.sort_by(|a, b| count(&a["rank"]).cmp(&count(&b["rank"])));
        let total = issues.len();
        let limit = col["limit"].as_u64();
        rows.push(packet(
            id,
            vec![
                ink(flat(&col["title"]), tone(&col["tone"], KEY), B),
                ink(
                    format!(
                        "  {total}{}",
                        limit.map_or(String::new(), |n| format!("/{n}"))
                    ),
                    if limit.is_some_and(|n| total as u64 > n) {
                        "footer-warning-fg"
                    } else {
                        HINT
                    },
                    NO,
                ),
            ],
        ));
        for issue in issues {
            let key = text(&issue["id"]);
            let open = items(&node["selected_ids"])
                .first()
                .is_some_and(|s| s == key);
            let prefix = format!(
                "{}· {}",
                if open { "▾ " } else { "  " },
                issue["key"]
                    .as_str()
                    .map_or_else(String::new, |s| format!("{s} "))
            );
            let title =
                ellipsize(&flat(&issue["title"]), cols.saturating_sub(width(&prefix))).into_owned();
            let mut row = packet(
                id,
                vec![
                    ink(prefix, KEY, NO),
                    ink(title, DEFAULT_FG, if open { B } else { NO }),
                ],
            )
            .with_item(key);
            if flag(&node["is_selectable"]) {
                row.control = Some(Control::Select {
                    node: id.into(),
                    item: key.into(),
                });
            }
            rows.push(row);
            if open {
                rows.extend(
                    markdown_lines(text(&issue["text"]), cols.saturating_sub(2), HINT, NO)
                        .into_iter()
                        .map(|runs| Row {
                            indent: 2,
                            ..packet(id, runs)
                        }),
                );
            }
        }
    }
    rows
}
fn thread(node: &Value, id: &str, cols: usize) -> Vec<Row> {
    let mut rows = vec![plain(
        id,
        node["label"].as_str().unwrap_or("Discussion"),
        KEY,
        B,
    )];
    for m in items(&node["messages"]) {
        rows.extend(
            markdown_lines(text(&m["text"]), cols, DEFAULT_FG, NO)
                .into_iter()
                .map(|r| packet(id, r).with_item(text(&m["id"]))),
        );
    }
    rows
}

pub fn layout(pane: &Pane, node: &Value, id: &str, cols: usize) -> Vec<Row> {
    match text(&node["type"]) {
        "list" => list(pane, node, id, cols),
        "chart" => chart(node, id, cols),
        "board" => board(node, id, cols),
        "thread" => thread(node, id, cols),
        "canvas" => super::canvas_map::rows(node, id, cols),
        _ => vec![],
    }
}
