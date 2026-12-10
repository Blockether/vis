//! Pure row layout for the live band and the side panel.
use super::super::transcript::rich;
use super::{
    Pane,
    model::{count, flag, items, ordered_rows, text},
    schema, time_axis,
};
use ratatui::style::Modifier;
use serde_json::Value;
use std::collections::{BTreeMap, HashSet};
use vis_tui_text::{columns, expand_tabs, fold_columns, markdown, pad_left, pad_right, width};

pub const NODE_WINDOW: usize = 12;
pub const DEFAULT_FG: &str = "dialog-fg";
pub const HINT: &str = "dialog-hint";
pub const KEY: &str = "dialog-hint-key";
pub const ACCENT: &str = "header-active-tab-accent";
const B: Modifier = Modifier::BOLD;
const I: Modifier = Modifier::ITALIC;

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Segment {
    pub text: String,
    pub fg: &'static str,
    pub bg: Option<&'static str>,
    pub modifiers: Modifier,
}

pub fn ink(text: impl Into<String>, fg: &'static str, modifiers: Modifier) -> Segment {
    Segment {
        text: text.into(),
        fg,
        modifiers,
        bg: None,
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Anchor {
    pub node_id: String,
    pub item_id: Option<String>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Control {
    Expand(String),
    ExpandGroup {
        node: String,
        group: String,
    },
    SearchLog(String),
    Select {
        node: String,
        item: String,
    },
    Activate(String),
    SortTable(String),
    MoveList(String),
    MoveItem {
        node: String,
        item: String,
        before: Option<String>,
        base_seq: u64,
    },
    Radio {
        node: String,
        option: usize,
    },
    Tab {
        node: String,
        child: String,
    },
    Edit(String),
    Menu(String),
    OpenLink {
        target: String,
        kind: String,
    },
    OpenMedia {
        node: String,
        before: bool,
        play: bool,
    },
    Restore,
}

#[derive(Clone, Debug, Default)]
pub enum Body {
    #[default]
    Plain,
    Sections {
        top: bool,
    },
    SectionChild(Box<Row>),
    Columns {
        slots: Vec<columns::Slot>,
        rows: Vec<Option<Row>>,
    },
    Scene(Vec<u32>),
    Picture(Vec<super::pictures::Part>),
    Rich(rich::ComponentRow),
    Spinner {
        label_width: usize,
    },
}

#[derive(Clone, Debug)]
pub struct Row {
    pub anchor: Option<Anchor>,
    pub segments: Vec<Segment>,
    pub paper_ink: &'static str,
    pub indent: usize,
    pub body: Body,
    pub control: Option<Control>,
    pub log_search: bool,
    pub is_log: bool,
    pub log_tone: Option<&'static str>,
}

impl Default for Row {
    fn default() -> Self {
        Self {
            anchor: None,
            segments: vec![],
            paper_ink: DEFAULT_FG,
            indent: 0,
            body: Body::Plain,
            control: None,
            log_search: false,
            is_log: false,
            log_tone: None,
        }
    }
}

impl Row {
    pub fn text(&self) -> String {
        if let Body::Rich(row) = &self.body {
            row.text()
        } else {
            self.segments.iter().map(|s| s.text.as_str()).collect()
        }
    }
    pub(crate) fn visit(&self, visit: &mut impl FnMut(&Row)) {
        visit(self);
        match &self.body {
            Body::SectionChild(row) => row.visit(visit),
            Body::Columns { rows, .. } => {
                for row in rows.iter().flatten() {
                    row.visit(visit);
                }
            }
            _ => {}
        }
    }

    pub fn with_item(mut self, item: impl Into<String>) -> Self {
        if let Some(anchor) = &mut self.anchor {
            anchor.item_id = Some(item.into());
        }
        self
    }

    fn natural_width(&self, max: usize) -> usize {
        self.indent
            + match &self.body {
                Body::Columns { .. } | Body::Rich(_) | Body::Picture(_) => max,
                Body::Spinner { label_width } => *label_width,
                Body::Scene(pixels) => pixels.len() / 2,
                Body::Sections { .. } => {
                    self.segments.iter().map(|r| width(&r.text)).sum::<usize>() + 5
                }
                Body::SectionChild(row) => 5 + row.natural_width(max.saturating_sub(5)),
                Body::Plain => {
                    self.segments.iter().map(|r| width(&r.text)).sum::<usize>()
                        + if self.log_search { 15 } else { 0 }
                }
            }
    }
}

#[derive(Clone, Debug, Default)]
pub struct Plan {
    pub rows: Vec<Row>,
    pub widths: BTreeMap<String, Vec<usize>>,
}

pub fn flat(value: &Value) -> String {
    if let Some(s) = value.as_str() {
        s.lines()
            .map(str::trim)
            .collect::<Vec<_>>()
            .join(" ")
            .trim()
            .to_owned()
    } else if value.is_null() {
        String::new()
    } else {
        value.to_string()
    }
}

pub fn tone(role: &Value, fallback: &'static str) -> &'static str {
    match text(role) {
        "ok" => "status-ok",
        "warn" => "footer-warning-fg",
        "error" => "footer-error-fg",
        "running" => ACCENT,
        "idle" => HINT,
        _ => fallback,
    }
}

pub fn glyph(tone: &Value, fallback: &'static str) -> &'static str {
    match text(tone) {
        "ok" => "✓",
        "error" => "✗",
        "warn" => "!",
        "running" => "▸",
        "idle" => "·",
        _ => fallback,
    }
}

pub fn elapsed(ms: i64) -> String {
    let secs = ms.max(0) / 1000;
    if secs < 60 {
        format!("{secs}s")
    } else if secs < 3600 {
        format!("{}m {}s", secs / 60, secs % 60)
    } else {
        format!("{}h {}m", secs / 3600, secs / 60 % 60)
    }
}

fn row(id: &str, segments: Vec<Segment>) -> Row {
    Row {
        anchor: (!id.is_empty()).then(|| Anchor {
            node_id: id.to_owned(),
            item_id: None,
        }),
        segments,
        ..Row::default()
    }
}

pub fn plain(id: &str, text: impl Into<String>, role: &'static str, flags: Modifier) -> Row {
    Row {
        paper_ink: role,
        ..row(id, vec![ink(text, role, flags)])
    }
}

fn segments(runs: Vec<markdown::Inline>, role: &'static str, flags: Modifier) -> Vec<Segment> {
    runs.into_iter()
        .map(|r| {
            ink(
                r.text,
                if r.style.code || r.style.link {
                    ACCENT
                } else {
                    role
                },
                flags
                    | if r.style.bold { B } else { Modifier::empty() }
                    | if r.style.italic { I } else { Modifier::empty() },
            )
        })
        .collect()
}

pub fn markdown_inline(text: &str, role: &'static str, flags: Modifier) -> Vec<Segment> {
    if !text.contains(['*', '_', '`', '[']) {
        return vec![ink(text, role, flags)];
    }
    segments(
        markdown::layout(
            text,
            4096,
            markdown::Options {
                code_spacing: false,
                ..Default::default()
            },
        )
        .into_iter()
        .flat_map(|l| l.runs)
        .collect(),
        role,
        flags,
    )
}

pub fn markdown_lines(
    text: &str,
    cols: usize,
    role: &'static str,
    flags: Modifier,
) -> Vec<Vec<Segment>> {
    markdown::layout(
        text,
        cols.max(1),
        markdown::Options {
            full_justify: true,
            code_spacing: false,
            ..Default::default()
        },
    )
    .into_iter()
    .filter(|l| l.runs.iter().any(|r| !r.text.trim().is_empty()))
    .map(|l| segments(l.runs, role, flags))
    .collect()
}

fn words(id: &str, text: &str, cols: usize, role: &'static str, flags: Modifier) -> Vec<Row> {
    markdown_lines(text, cols, role, flags)
        .into_iter()
        .map(|runs| row(id, runs))
        .collect()
}

pub(super) fn more(id: &str, behind: usize, noun: &str) -> Row {
    Row {
        control: Some(Control::Expand(id.into())),
        ..plain(
            id,
            format!(
                "+ {behind} more {noun}{}",
                if behind == 1 { "" } else { "s" }
            ),
            KEY,
            B,
        )
    }
}
fn empty(id: &str, said: &str) -> Row {
    plain(id, said, HINT, I)
}

fn window<T>(items: &[T], expanded: bool) -> (&[T], usize) {
    let n = if expanded {
        items.len()
    } else {
        items.len().min(NODE_WINDOW)
    };
    (&items[..n], items.len() - n)
}

fn fresh(pane: &Pane, node: &str, item: &str) -> Modifier {
    if pane.fresh_items.get(node).is_some_and(|s| s.contains(item)) {
        B
    } else {
        Modifier::empty()
    }
}

pub fn fraction(node: &Value) -> Option<f64> {
    node["value"]
        .as_f64()
        .or_else(|| {
            let total = node["total"].as_f64()?;
            (total > 0.0).then(|| node["done"].as_f64().unwrap_or(0.0) / total)
        })
        .map(|f| f.clamp(0.0, 1.0))
}

pub fn progress_text(node: &Value) -> (String, &'static str) {
    let counted = node["done"]
        .as_i64()
        .map(|done| {
            format!(
                "  ·  {done}{} done",
                node["total"]
                    .as_i64()
                    .map(|t| format!("/{t}"))
                    .unwrap_or_default()
            )
        })
        .unwrap_or_default();
    if let Some(value) = fraction(node) {
        let filled = (14.0 * value).round() as usize;
        (
            format!(
                "{}{}  {}%{counted}",
                "■".repeat(filled),
                "⬝".repeat(14 - filled),
                (100.0 * value).round()
            ),
            DEFAULT_FG,
        )
    } else {
        (format!("working{counted}"), HINT)
    }
}

pub fn log_wrap(line: &str, cols: usize) -> Vec<String> {
    let cols = cols.max(1);
    let line = expand_tabs(line);
    let mut tokens = Vec::new();
    let mut next = 0;
    let mut last = None;
    for (i, c) in line.char_indices() {
        let space = c.is_ascii_whitespace();
        if last.is_some_and(|b| b != space) {
            tokens.push(&line[next..i]);
            next = i;
        }
        last = Some(space);
    }
    if next < line.len() {
        tokens.push(&line[next..]);
    }
    let mut out = vec![];
    let mut row = String::new();
    let mut used = 0;
    for token in tokens {
        let tw = width(token);
        let room = cols.saturating_sub(used);
        if tw <= room {
            row.push_str(token);
            used += tw;
        } else if token.trim().is_empty() {
            row.push_str(vis_tui_width::truncate(token, room));
            out.push(std::mem::take(&mut row));
            used = 0;
        } else if used > 0 && tw <= cols {
            out.push(std::mem::take(&mut row));
            row.push_str(token);
            used = tw;
        } else {
            if used > 0 {
                out.push(std::mem::take(&mut row));
            }
            let mut parts = fold_columns(token, cols);
            row = parts.pop().unwrap_or_default().into_owned();
            used = width(&row);
            out.extend(parts.into_iter().map(std::borrow::Cow::into_owned));
        }
    }
    if !row.is_empty() || out.is_empty() {
        out.push(row);
    }
    out
}

fn log_rows(pane: &Pane, node: &Value, id: &str, cols: usize) -> Vec<Row> {
    let lines = items(&node["lines"]);
    let line_tones = items(&node["line_tones"]);
    if lines.is_empty() {
        return vec![empty(id, "no output yet")];
    }
    let behind = super::model::log_total(node).saturating_sub(lines.len());
    let mut out = vec![];
    if behind > 0 {
        out.push(
            empty(
                id,
                if pane.unread.contains(id) {
                    format!("… {behind} earlier lines are in the record — reading them failed")
                } else {
                    format!("… reading {behind} earlier lines from the record")
                }
                .as_str(),
            )
            .with_item("history"),
        );
    }
    for (i, line) in lines.iter().enumerate() {
        let role = line_tones.get(i).map(|t| tone(t, DEFAULT_FG));
        for (part, wrapped) in log_wrap(text(line), cols).into_iter().enumerate() {
            let anchor = format!("line:{}:{part}", behind + i);
            let mut r = plain(id, wrapped, DEFAULT_FG, Modifier::empty());
            r.is_log = true;
            r.log_tone = role;
            out.push(r.with_item(anchor));
        }
    }
    out
}

fn chrome(n: usize) -> usize {
    1 + 3 * n.max(1)
}
fn align_widths(measured: &[usize], content: &[usize], cols: usize, split: bool) -> Vec<usize> {
    let n = measured.len();
    if n == 0 {
        return vec![];
    }
    let room = cols.saturating_sub(chrome(n)).max(n);
    let mut ws: Vec<_> = measured.iter().map(|&w| w.max(1)).collect();
    let mut sum = ws.iter().sum::<usize>();
    while sum > room {
        if let Some((_, w)) = ws.iter_mut().enumerate().max_by_key(|(_, w)| **w) {
            *w -= 1;
        }
        sum -= 1;
    }
    let slack = room - sum;
    if split && content.iter().copied().max().unwrap_or(0) <= 24 {
        for (i, w) in ws.iter_mut().enumerate() {
            *w += slack / n + usize::from(i < slack % n);
        }
    } else if let Some((i, _)) = content.iter().enumerate().max_by_key(|(_, w)| *w) {
        ws[i] += slack;
    }
    ws
}

fn rule(id: &str, ws: &[usize], edge: usize, above: bool, below: bool) -> Row {
    let (a, b) = [("┌", "┐"), ("├", "┤"), ("└", "┘")][edge];
    let join = match (above, below) {
        (true, true) => "┼",
        (true, false) => "┴",
        (false, true) => "┬",
        _ => "─",
    };
    let line = ws
        .iter()
        .map(|w| "─".repeat(w + 2))
        .collect::<Vec<_>>()
        .join(join);
    plain(id, format!("{a}{line}{b}"), HINT, Modifier::empty())
}

pub(super) fn cut(runs: Vec<Segment>, cols: usize) -> Vec<Segment> {
    let mut used = 0;
    let mut out = Vec::new();
    for mut segment in runs {
        if used >= cols {
            break;
        }
        let shown = vis_tui_text::ellipsize(&segment.text, cols - used);
        used += width(&shown);
        segment.text = shown.into_owned();
        if !segment.text.is_empty() {
            out.push(segment);
        }
    }
    out
}

fn cells(id: &str, ws: &[usize], cells: Vec<Vec<Segment>>, right: &[bool]) -> Row {
    let mut segments = vec![ink("│ ", HINT, Modifier::empty())];
    for (i, (w, cell)) in ws.iter().zip(cells).enumerate() {
        let cell = cut(cell, *w);
        let pad = ink(
            " ".repeat(w.saturating_sub(cell.iter().map(|s| width(&s.text)).sum())),
            DEFAULT_FG,
            Modifier::empty(),
        );
        if right.get(i).copied().unwrap_or(false) {
            segments.push(pad.clone());
        }
        segments.extend(cell);
        if !right.get(i).copied().unwrap_or(false) {
            segments.push(pad);
        }
        segments.push(ink(
            if i + 1 == ws.len() { " │" } else { " │ " },
            HINT,
            Modifier::empty(),
        ));
    }
    row(id, segments)
}

fn spanning(id: &str, ws: &[usize], text: &str, role: &'static str, flags: Modifier) -> Row {
    let w = ws.iter().sum::<usize>() + 3 * ws.len().saturating_sub(1);
    row(
        id,
        vec![
            ink("│ ", HINT, Modifier::empty()),
            ink(pad_right(&vis_tui_text::ellipsize(text, w), w), role, flags),
            ink(" │", HINT, Modifier::empty()),
        ],
    )
}

#[derive(Clone, Copy)]
enum TableItem<'a> {
    Record(&'a Value, bool),
    Group {
        id: &'a str,
        label: &'a str,
        tone: &'a Value,
        size: usize,
        open: bool,
    },
}

fn grouped<'a>(pane: &Pane, node: &'a Value, id: &str) -> Vec<TableItem<'a>> {
    let records = ordered_rows(node, pane.table_sort(node));
    let groups = items(&node["groups"]);
    if records.iter().all(|row| row["parent"].is_null()) {
        return records
            .into_iter()
            .map(|r| TableItem::Record(r, false))
            .collect();
    }
    let mut order = vec![];
    let mut seen = HashSet::new();
    let mut specs: Vec<_> = groups.iter().collect();
    specs.sort_by_key(|v| v["order"].as_i64().unwrap_or(i64::MAX));
    for g in specs {
        let parent = text(&g["id"]);
        if records.iter().any(|r| r["parent"] == parent) && seen.insert(parent) {
            order.push(parent);
        }
    }
    for r in &records {
        if let Some(parent) = r["parent"].as_str()
            && seen.insert(parent)
        {
            order.push(parent);
        }
    }
    let mut out = Vec::new();
    for parent in order {
        let spec = groups
            .iter()
            .find(|g| g["id"] == parent)
            .unwrap_or(&Value::Null);
        let mut open = flag(&spec["is_open"]);
        if pane.groups.contains(&(id.to_owned(), parent.to_owned())) {
            open = !open;
        }
        let legs: Vec<_> = records
            .iter()
            .copied()
            .filter(|r| r["parent"] == parent)
            .collect();
        out.push(TableItem::Group {
            id: parent,
            label: spec["label"].as_str().unwrap_or(parent),
            tone: &spec["tone"],
            size: legs.len(),
            open,
        });
        if open {
            out.extend(legs.into_iter().map(|r| TableItem::Record(r, true)));
        }
    }
    out.extend(
        records
            .into_iter()
            .filter(|r| r["parent"].is_null())
            .map(|r| TableItem::Record(r, false)),
    );
    out
}

pub(crate) fn reorder_ids(pane: &Pane, node: &Value, id: &str) -> Vec<String> {
    if pane.settlement.is_some()
        || node.get("is_reorderable").and_then(Value::as_bool) != Some(true)
    {
        return Vec::new();
    }
    match node.get("type").and_then(Value::as_str) {
        Some("each") => pane.each_ids(id).to_vec(),
        Some("table") => grouped(pane, node, id)
            .into_iter()
            .filter_map(|row| {
                let TableItem::Record(row, _) = row else {
                    return None;
                };
                Some(row.get("id")?.as_str()?.into())
            })
            .collect(),
        _ => Vec::new(),
    }
}

fn move_control(pane: &Pane, node: &Value, id: &str) -> Option<Row> {
    if reorder_ids(pane, node, id).len() < 2 {
        return None;
    }
    let label = node
        .get("label")
        .and_then(Value::as_str)
        .filter(|s| !s.is_empty());
    let title = label.map_or_else(
        || "Move items".into(),
        |label| format!("Move items · {label}"),
    );
    let mut row = plain(id, title, KEY, Modifier::empty());
    row.control = Some(Control::MoveList(id.into()));
    Some(row)
}

fn table_sort_control(pane: &Pane, node: &Value, id: &str) -> Option<Row> {
    let next = pane.next_table_sort(node)?;
    let cols = items(node.get("columns")?);
    let label = cols.get(next.column(cols)?)?.get("label")?.as_str()?;
    let direction = if next.descending { "↓" } else { "↑" };
    let mut row = plain(
        id,
        format!("Sort by {label} {direction}"),
        KEY,
        Modifier::empty(),
    );
    row.control = Some(Control::SortTable(id.into()));
    Some(row)
}

fn table(
    pane: &Pane,
    node: &Value,
    id: &str,
    cols: usize,
    widths: &mut BTreeMap<String, Vec<usize>>,
) -> Vec<Row> {
    let columns = items(&node["columns"]);
    let records = grouped(pane, node, id);
    let (shown, behind) = window(&records, pane.expanded.contains(id));
    let selectable = flag(&node["is_selectable"]);
    let selected: HashSet<_> = items(&node["selected_ids"]).iter().map(text).collect();
    let content: Vec<_> = columns
        .iter()
        .enumerate()
        .map(|(i, c)| {
            shown
                .iter()
                .filter_map(|row| match row {
                    TableItem::Record(record, _) => Some(width(&flat(&record["cells"][i]))),
                    _ => None,
                })
                .fold(width(text(&c["label"])), usize::max)
        })
        .collect();
    let mut desired = content.clone();
    if let Some(first) = desired.first_mut() {
        if selectable {
            *first += 2;
        }
        if shown
            .iter()
            .any(|r| matches!(r, TableItem::Record(_, true)))
        {
            *first += 2;
        }
    }
    if let Some(previous) = pane.widths.get(id) {
        for (w, p) in desired.iter_mut().zip(previous) {
            *w = (*w).max(*p);
        }
    }
    let ws = align_widths(&desired, &content, cols, true);
    widths.insert(id.to_owned(), desired);
    let right: Vec<_> = columns.iter().map(|col| col["align"] == "right").collect();
    let header = cells(
        id,
        &ws,
        columns
            .iter()
            .map(|col| markdown_inline(text(&col["label"]), HINT, B))
            .collect(),
        &right,
    );
    let mut body = vec![(header, true)];
    if shown.is_empty() {
        body.push((spanning(id, &ws, "no rows yet", HINT, I), false));
    }
    for item in shown {
        match *item {
            TableItem::Group {
                id: group,
                label,
                tone: color,
                size,
                open,
            } => {
                let mark = if open { "▾ " } else { "▸ " };
                let tail = format!(" · {size} row{}", if size == 1 { "" } else { "s" });
                let cap = (ws.iter().sum::<usize>() + 3 * ws.len().saturating_sub(1))
                    .saturating_sub(width(mark) + width(&tail))
                    .max(1);
                let mut r = spanning(
                    id,
                    &ws,
                    &format!("{mark}{}{tail}", vis_tui_text::ellipsize(label, cap)),
                    tone(color, KEY),
                    B,
                )
                .with_item(group);
                r.control = Some(Control::ExpandGroup {
                    node: id.into(),
                    group: group.into(),
                });
                body.push((r, false));
            }
            TableItem::Record(record, leg) => {
                let item = text(&record["id"]);
                let marked = selected.contains(item);
                let role = if marked {
                    ACCENT
                } else {
                    tone(&record["tone"], DEFAULT_FG)
                };
                let style = if marked { B } else { fresh(pane, id, item) };
                let mut values: Vec<_> = (0..ws.len())
                    .map(|i| markdown_inline(&flat(&record["cells"][i]), role, style))
                    .collect();
                if let Some(first) = values.first_mut() {
                    if selectable {
                        first.insert(0, ink(if marked { "● " } else { "○ " }, role, style));
                    }
                    if leg {
                        first.insert(0, ink("  ", role, style));
                    }
                }
                let mut r = cells(id, &ws, values, &right).with_item(item);
                if selectable && pane.settlement.is_none() {
                    r.control = Some(Control::Select {
                        node: id.into(),
                        item: item.into(),
                    });
                }
                body.push((r, true));
            }
        }
    }
    let mut out: Vec<_> = table_sort_control(pane, node, id).into_iter().collect();
    out.extend(move_control(pane, node, id));
    let mut above = false;
    for (i, (r, below)) in body.into_iter().enumerate() {
        out.push(rule(id, &ws, usize::from(i > 0), above, below));
        out.push(r);
        above = below;
    }
    out.push(rule(id, &ws, 2, above, false));
    if behind > 0 {
        out.push(more(id, behind, "row"));
    }
    out
}

fn links(pane: &Pane, node: &Value, id: &str, cols: usize) -> Vec<Row> {
    let (shown, behind) = window(items(&node["links"]), pane.expanded.contains(id));
    if shown.is_empty() {
        return vec![empty(id, "no links")];
    }
    let role = "link-chrome-fg";
    let make = |link: &Value, runs| Row {
        control: Some(Control::OpenLink {
            target: text(&link["target"]).to_owned(),
            kind: text(&link["target_kind"]).to_owned(),
        }),
        ..row(id, runs).with_item(text(&link["id"]))
    };
    let mut out = if shown.len() == 1 {
        let link = &shown[0];
        let mut runs = vec![ink("→ ", role, Modifier::empty())];
        runs.extend(markdown_inline(
            &flat(&link["label"]),
            role,
            Modifier::empty(),
        ));
        vec![make(link, runs)]
    } else {
        let desired = 2 + shown
            .iter()
            .map(|l| width(&flat(&l["label"])))
            .max()
            .unwrap_or(0);
        let n = (cols.saturating_sub(1) / (desired + 3)).clamp(1, shown.len());
        let ws0 = vec![(cols.saturating_sub(chrome(n)) / n).max(1); n];
        let ws = align_widths(&ws0, &ws0, cols, false);
        let mut result = vec![rule(id, &ws, 0, false, true)];
        for batch in shown.chunks(n) {
            let lines: Vec<_> = batch
                .iter()
                .zip(&ws)
                .map(|(l, w)| {
                    markdown_lines(
                        text(&l["label"]),
                        w.saturating_sub(2).max(1),
                        role,
                        Modifier::empty(),
                    )
                })
                .collect();
            for i in 0..lines.iter().map(Vec::len).max().unwrap_or(0) {
                let values = (0..n)
                    .map(|j| {
                        lines
                            .get(j)
                            .and_then(|v| v.get(i))
                            .map(|runs| {
                                let mut row = vec![ink(
                                    if i == 0 { "→ " } else { "  " },
                                    role,
                                    Modifier::empty(),
                                )];
                                row.extend(runs.clone());
                                row
                            })
                            .unwrap_or_default()
                    })
                    .collect();
                result.push(cells(id, &ws, values, &[]));
            }
        }
        result.push(rule(id, &ws, 2, true, false));
        result
    };
    if behind > 0 {
        out.push(more(id, behind, "link"));
    }
    out
}

fn timeline(pane: &Pane, node: &Value, id: &str, cols: usize, now: i64) -> Vec<Row> {
    let lanes = items(&node["lanes"]);
    if lanes.is_empty() {
        return vec![empty(id, "no lanes yet")];
    }
    let (shown, behind) = window(lanes, pane.expanded.contains(id));
    let now = if pane.settlement.is_some() {
        lanes
            .iter()
            .map(|l| {
                l["end"]
                    .as_i64()
                    .or_else(|| l["start"].as_i64())
                    .unwrap_or(0)
            })
            .max()
            .unwrap_or(0)
    } else {
        now
    };
    let start = |l: &Value| l["start"].as_i64().unwrap_or(0);
    let end = |l: &Value| l["end"].as_i64().unwrap_or(now);
    let from = lanes.iter().map(start).min().unwrap_or(0);
    let to = lanes
        .iter()
        .map(end)
        .max()
        .unwrap_or(from)
        .max(from.saturating_add(1));
    let span = to.saturating_sub(from);
    let took: Vec<_> = shown
        .iter()
        .map(|l| elapsed(end(l).min(to).max(start(l)).saturating_sub(start(l))))
        .collect();
    let dur_w = took.iter().map(|s| width(s)).max().unwrap_or(0);
    let said = |l: &Value| {
        let a = flat(&l["label"]);
        let b = flat(&l["detail"]);
        if b.is_empty() {
            a
        } else {
            format!("{a} — {b}")
        }
    };
    let avail = cols.saturating_sub(dur_w + 7);
    let label_w = shown
        .iter()
        .map(|l| width(&said(l)))
        .max()
        .unwrap_or(1)
        .max(1)
        .min(avail.saturating_sub(8.min(avail / 2)).max(1));
    let bar_w = avail.saturating_sub(label_w).max(1);
    let at = |ms: i64| ((bar_w as f64) * (ms as f64) / (span as f64)).round() as usize;
    let mut out = vec![];
    for (l, duration) in shown.iter().zip(took) {
        let a = at(start(l).saturating_sub(from)).min(bar_w - 1);
        let b = at(end(l).min(to).max(start(l)).saturating_sub(from))
            .max(a + 1)
            .min(bar_w);
        let tint = tone(&l["tone"], DEFAULT_FG);
        let item = text(&l["id"]);
        let line = cut(
            vec![
                ink(
                    format!(
                        "{}  ",
                        pad_right(&vis_tui_text::ellipsize(&said(l), label_w), label_w)
                    ),
                    DEFAULT_FG,
                    fresh(pane, id, item),
                ),
                ink("·".repeat(a), HINT, Modifier::empty()),
                ink("█".repeat(b - a), tint, Modifier::empty()),
                ink("·".repeat(bar_w - b), HINT, Modifier::empty()),
                ink(
                    format!("  {}  ", pad_left(&duration, dur_w)),
                    HINT,
                    Modifier::empty(),
                ),
                ink(glyph(&l["tone"], "·"), tint, Modifier::empty()),
            ],
            cols,
        );
        out.push(row(id, line).with_item(item));
    }
    let mut ticks = vec!['─'; bar_w];
    let mut labels = vec![' '; bar_w];
    let mut free = 0;
    for mark in time_axis::axis_marks(span) {
        let x = at(mark).min(bar_w - 1);
        ticks[x] = '┬';
        let label = format!("{}:{:02}", mark / 60000, mark / 1000 % 60);
        if x >= free && x + label.len() <= bar_w {
            for (j, c) in label.chars().enumerate() {
                labels[x + j] = c;
            }
            free = x + label.len() + 1;
        }
    }
    for said in [ticks, labels].map(|v| v.into_iter().collect::<String>()) {
        if !said.trim().is_empty() {
            out.push(row(
                id,
                cut(
                    vec![
                        ink(" ".repeat(label_w + 2), DEFAULT_FG, Modifier::empty()),
                        ink(said.trim_end(), HINT, Modifier::empty()),
                    ],
                    cols,
                ),
            ));
        }
    }
    if behind > 0 {
        out.push(more(id, behind, "lane"));
    }
    out
}

fn leaves(
    pane: &Pane,
    node: &Value,
    id: &str,
    cols: usize,
    now: i64,
    widths: &mut BTreeMap<String, Vec<usize>>,
) -> Vec<Row> {
    if rich::shared(node) {
        let mut windowed;
        let mut behind = 0;
        let entry = if node["type"] == "steps" {
            let steps = items(&node["steps"]);
            if steps.is_empty() {
                return vec![empty(id, "steps")];
            }
            let (shown, hidden) = window(steps, pane.expanded.contains(id));
            behind = hidden;
            if behind > 0 {
                windowed = node.clone();
                windowed["steps"] = Value::Array(shown.to_vec());
                &windowed
            } else {
                node
            }
        } else {
            node
        };
        let empty_fresh = Default::default();
        let fresh = pane.fresh_items.get(id).unwrap_or(&empty_fresh);
        let mut rows: Vec<_> = rich::layout(entry, cols, fresh)
            .into_iter()
            .flatten()
            .map(|component| {
                let mut row = row(id, vec![]);
                if let Some(anchor) = &mut row.anchor {
                    anchor.item_id.clone_from(&component.item_id);
                }
                row.body = Body::Rich(component);
                row
            })
            .collect();
        if behind > 0 {
            rows.push(more(id, behind, "step"));
        } else if rows.is_empty() && node["type"] == "badge" {
            return vec![empty(id, "badges")];
        }
        return rows;
    }
    let role = tone(&node["tone"], DEFAULT_FG);
    match text(&node["type"]) {
        "status" => {
            let mut rows = words(
                id,
                text(&node["text"]),
                cols.saturating_sub(2).max(4),
                role,
                B,
            );
            for (i, r) in rows.iter_mut().enumerate() {
                r.segments.insert(
                    0,
                    ink(
                        if i == 0 {
                            format!("{} ", glyph(&node["tone"], "·"))
                        } else {
                            "  ".to_owned()
                        },
                        role,
                        B,
                    ),
                );
            }
            rows.extend(
                words(
                    id,
                    text(&node["detail"]),
                    cols.saturating_sub(2).max(4),
                    HINT,
                    I,
                )
                .into_iter()
                .map(|mut r| {
                    r.segments.insert(0, ink("  ", HINT, I));
                    r
                }),
            );
            rows
        }
        "progress" => {
            let (said, ink) = progress_text(node);
            vec![plain(id, said, ink, Modifier::empty())]
        }
        "paragraph" => words(id, text(&node["text"]), cols, DEFAULT_FG, Modifier::empty()),
        "heading" => words(
            id,
            &format!(
                "{} {}",
                "#".repeat(count(&node["level"]).clamp(1, 6)),
                text(&node["text"])
            ),
            cols,
            DEFAULT_FG,
            B,
        ),
        "divider" => vec![plain(
            id,
            if flag(&node["is_upright"]) {
                "│".into()
            } else {
                "─".repeat(cols)
            },
            HINT,
            Modifier::empty(),
        )],
        "log" => log_rows(pane, node, id, cols),
        "table" => table(pane, node, id, cols, widths),
        "link" => links(pane, node, id, cols),
        "timeline" => timeline(pane, node, id, cols, now),
        "code" | "diff" => text(
            &node[if node["type"] == "code" {
                "text"
            } else {
                "patch"
            }],
        )
        .split('\n')
        .flat_map(|l| {
            fold_columns(&expand_tabs(l), cols)
                .into_iter()
                .map(std::borrow::Cow::into_owned)
                .collect::<Vec<_>>()
        })
        .map(|l| plain(id, l, DEFAULT_FG, Modifier::empty()))
        .collect(),
        "spinner" => {
            let frames = schema::definition("spinner_variant");
            let variant = node["variant"]
                .as_str()
                .or_else(|| {
                    schema::component("spinner")["properties"]["variant"]["default"].as_str()
                })
                .unwrap_or_default();
            let values = items(&frames["oneOf"])
                .iter()
                .find(|f| f["const"] == variant)
                .map_or(&[][..], |f| items(&f["x-vis-frames"]));
            let mark =
                if flag(&node["is_active"]) && pane.settlement.is_none() && !values.is_empty() {
                    text(&values[(now.max(0) as usize / 100) % values.len()])
                } else {
                    "·"
                };
            let label = text(&node["text"]);
            vec![Row {
                body: Body::Spinner {
                    label_width: width(label),
                },
                ..plain(
                    id,
                    format!("{} {label}", pad_right(mark, 5)),
                    DEFAULT_FG,
                    Modifier::empty(),
                )
            }]
        }
        "button" | "menu" => {
            let is_menu = node["type"] == "menu";
            let disabled = flag(&node["is_disabled"]) || pane.settlement.is_some();
            let role = if disabled {
                HINT
            } else if node["variant"] == "destructive" {
                "footer-error-fg"
            } else {
                KEY
            };
            let mut row = plain(
                id,
                format!(
                    "[ {}{}{} ]",
                    if flag(&node["is_selected"]) {
                        "• "
                    } else {
                        ""
                    },
                    if is_menu {
                        node["icon"].as_str().map_or_else(
                            || flat(&node["label"]),
                            |s| super::form::control_icon(s).to_owned(),
                        )
                    } else {
                        flat(&node["label"])
                    },
                    if is_menu { " ▾" } else { "" }
                ),
                role,
                if disabled { Modifier::empty() } else { B },
            );
            if !disabled && node["variant"] == "primary" {
                row.paper_ink = DEFAULT_FG;
                row.segments[0].fg = "dialog-bg";
                row.segments[0].bg = Some(KEY);
            }
            if !disabled {
                row.control = Some(if is_menu {
                    Control::Menu(id.into())
                } else {
                    Control::Activate(id.into())
                });
            }
            vec![row]
        }
        "avatar" => avatar(node, id),
        "skeleton" => skeleton(node, id, cols),
        "card" => card(pane, node, id, cols),
        "list" | "chart" | "thread" => super::primitives::layout(pane, node, id, cols),
        "scene" => {
            if let Some(motion) = pane
                .scene_motion
                .get(id)
                .filter(|m| m.is_moving(now as f64))
            {
                super::scene_raster::rows(id, &motion.drawn(node, now as f64), cols)
            } else {
                super::scene_raster::rows(id, node, cols)
            }
        }
        "image" => super::pictures::rows(node, id, cols),
        "media" => crate::media::media_rows(node, cols as u16)
            .into_iter()
            .map(|r| {
                let a = r.action;
                let mut row = plain(
                    id,
                    r.text,
                    if a.is_some() { KEY } else { DEFAULT_FG },
                    Modifier::empty(),
                );
                if let Some(a) = a {
                    row = row.with_item(if a.before { "before" } else { "after" });
                    row.control = Some(Control::OpenMedia {
                        node: id.into(),
                        before: a.before,
                        play: a.play,
                    });
                }
                row
            })
            .collect(),
        kind if schema::is_input(kind) => super::form::field_for_live(pane, node, cols),
        _ => vec![],
    }
}

fn avatar(node: &Value, id: &str) -> Vec<Row> {
    let name = text(&node["text"]);
    let initials: String = name
        .split_whitespace()
        .take(2)
        .filter_map(|word| word.chars().next())
        .flat_map(char::to_uppercase)
        .collect();
    let badge = match text(&node["size"]) {
        "small" => format!("({initials})"),
        "large" => format!("[  {initials}  ]"),
        _ => format!("[ {initials} ]"),
    };
    vec![row(
        id,
        vec![
            ink(badge, tone(&node["tone"], KEY), B),
            ink(format!(" {name}"), DEFAULT_FG, Modifier::empty()),
        ],
    )]
}

fn skeleton(node: &Value, id: &str, cols: usize) -> Vec<Row> {
    let default = schema::number("skeleton", "lines").unwrap_or(3.0) as usize;
    let lines = if node["lines"].is_number() {
        count(&node["lines"]).clamp(1, 12)
    } else {
        default
    };
    (0..lines)
        .map(|i| {
            let width = if node["variant"] == "block" {
                cols
            } else {
                cols.min(48) * (4 - i % 3) / 5
            };
            plain(id, "░".repeat(width.max(1)), HINT, Modifier::DIM)
        })
        .collect()
}

fn local_container(
    pane: &Pane,
    node: &Value,
    cols: usize,
    now: i64,
    widths: &mut BTreeMap<String, Vec<usize>>,
) -> Vec<Row> {
    let id = text(&node["id"]);
    let mut rows = Vec::new();
    if let Some(tabs) = pane.tabs(id) {
        rows.extend(tabs.choices.iter().map(|tab| {
            let open = tab.id == tabs.open;
            Row {
                control: (!open).then(|| Control::Tab {
                    node: id.into(),
                    child: tab.id.clone(),
                }),
                ..plain(
                    id,
                    format!("{} {}", if open { "●" } else { "○" }, tab.label),
                    if open { DEFAULT_FG } else { KEY },
                    if open { B } else { Modifier::empty() },
                )
            }
        }));
    }
    let children = items(&node["children"]);
    if node["type"] == "each"
        && pane
            .logic
            .as_ref()
            .is_some_and(|logic| logic.each_is_empty(id))
    {
        rows.extend(words(id, text(&node["empty"]), cols, HINT, I));
    }
    rows.extend(move_control(pane, node, id));
    for child in children {
        rows.extend(part(pane, child, cols, now, widths).rows);
    }
    rows
}

fn card(pane: &Pane, node: &Value, id: &str, cols: usize) -> Vec<Row> {
    let selectable = flag(&node["is_selectable"]) && pane.settlement.is_none();
    let body_w = cols.saturating_sub(2).max(4);
    let mut head = Vec::new();
    if !node["tone"].is_null() {
        head.push(ink(
            format!("{} ", glyph(&node["tone"], "·")),
            tone(&node["tone"], DEFAULT_FG),
            Modifier::empty(),
        ));
    }
    head.push(ink(flat(&node["title"]), DEFAULT_FG, B));
    let meta = flat(&node["meta"]);
    if !meta.is_empty() {
        let used = head.iter().map(|s| width(&s.text)).sum::<usize>();
        let gap = body_w.saturating_sub(used + width(&meta));
        head.push(ink(
            " ".repeat(if gap > 0 { gap } else { 2 }),
            DEFAULT_FG,
            Modifier::empty(),
        ));
        head.push(ink(meta, HINT, Modifier::empty()));
    }
    let frame = |r: Vec<Segment>| {
        let mut segments = vec![ink(
            "│ ",
            if selectable { KEY } else { HINT },
            Modifier::empty(),
        )];
        segments.extend(r);
        row(id, segments)
    };
    let mut first = frame(head);
    if selectable {
        first.control = Some(Control::Activate(id.into()));
    }
    let mut rows = vec![first];
    rows.extend(
        markdown_lines(text(&node["text"]), body_w, DEFAULT_FG, Modifier::empty())
            .into_iter()
            .map(frame),
    );
    rows
}

fn enum_align(node: &Value) -> columns::Align {
    match text(&node["align"]) {
        "start" => columns::Align::Start,
        "center" => columns::Align::Center,
        "end" => columns::Align::End,
        _ => columns::Align::Stretch,
    }
}
fn part(
    pane: &Pane,
    node: &Value,
    cols: usize,
    now: i64,
    widths: &mut BTreeMap<String, Vec<usize>>,
) -> columns::Part<Row> {
    use columns::{Align, Gap, Justify, Layout, MinWidth};
    let id = text(&node["id"]);
    let kind = text(&node["type"]);
    let disclosure = matches!(kind, "log" | "collapsible");
    let section = matches!(kind, "section" | "dialog");
    let indent = if disclosure { 2 } else { 0 };
    let body_cols = if kind == "dialog" && node["side"] != "bottom" {
        (cols * 2 / 3).max(cols.min(24))
    } else {
        cols
    };
    let body_w = body_cols
        .saturating_sub(if section { 5 } else { indent })
        .max(1);
    let open = !disclosure || pane.disclosure(node);
    let mut body = if !open {
        vec![]
    } else if matches!(kind, "tabs" | "each") {
        local_container(pane, node, body_w, now, widths)
    } else if matches!(kind, "grid" | "flex" | "section" | "collapsible" | "dialog") {
        let align = enum_align(node);
        let justify = match text(&node["justify"]) {
            "end" => Justify::End,
            "center" => Justify::Center,
            "between" => Justify::Between,
            _ => Justify::Start,
        };
        let mode = match kind {
            "grid" => Layout::Grid {
                columns: node["columns"].as_u64().map(|n| n as usize),
                min: match text(&node["min_width"]) {
                    "xs" => MinWidth::Xs,
                    "sm" => MinWidth::Sm,
                    "lg" => MinWidth::Lg,
                    _ => MinWidth::Md,
                },
            },
            "flex" if node["direction"] == "row" => Layout::FlexRow {
                wraps: flag(&node["is_wrapping"]),
                align,
                justify,
            },
            "flex" => Layout::FlexColumn { align },
            _ => Layout::FlexColumn {
                align: Align::Stretch,
            },
        };
        let gap = match text(&node["gap"]) {
            "none" => Gap::None,
            "xs" => Gap::Xs,
            "sm" => Gap::Sm,
            "lg" => Gap::Lg,
            _ => Gap::Md,
        };
        let children: Vec<_> = items(&node["children"])
            .iter()
            .map(|n| {
                let mut n = n.clone();
                if matches!(mode, Layout::FlexRow { .. }) && n["type"] == "divider" {
                    n["is_upright"] = true.into();
                }
                columns::Child {
                    grows: flag(&n["is_growing"]),
                    keeps_width: matches!(text(&n["type"]), "button" | "menu" | "toggle" | "badge"),
                    node: n,
                }
            })
            .collect();
        let mut seen = BTreeMap::new();
        let layout = columns::layout(
            mode,
            Some(body_w),
            gap,
            &children,
            |n, w| part(pane, n, w, now, &mut seen),
            |w, p| columns::natural_width(Some(w), p.rows.iter().map(|r| r.natural_width(w))),
        );
        widths.extend(seen);
        layout
            .rows
            .into_iter()
            .map(|r| match r {
                columns::Row::Single(r) => r,
                columns::Row::Blank => Row::default(),
                columns::Row::Overflow => plain(id, "…", HINT, Modifier::empty()),
                columns::Row::Columns { slots, cells } => Row {
                    anchor: cells.iter().flatten().find_map(|r| r.anchor.clone()),
                    body: Body::Columns { slots, rows: cells },
                    ..Row::default()
                },
            })
            .collect()
    } else {
        leaves(pane, node, id, body_w, now, widths)
    };
    if (section || kind == "collapsible") && open {
        let mut description = words(id, text(&node["description"]), body_w, HINT, I);
        description.append(&mut body);
        body = description;
    }
    let mut title = flat(&node["label"]);
    if let Some(icon) = node["icon"].as_str() {
        title = format!("{} {title}", super::form::control_icon(icon));
    }
    let mut stretch = None;
    if section {
        let top = Row {
            body: Body::Sections { top: true },
            ..row(id, vec![ink(title, KEY, B)])
        };
        let bottom = Row {
            body: Body::Sections { top: false },
            ..row(id, vec![])
        };
        let surround = |r: Row| Row {
            anchor: r.anchor.clone(),
            body: Body::SectionChild(Box::new(r)),
            ..Row::default()
        };
        body = std::iter::once(top)
            .chain(body.into_iter().map(surround))
            .chain(std::iter::once(bottom))
            .collect();
        stretch = Some(surround(Row::default()));
    } else {
        for r in &mut body {
            r.indent += indent;
        }
        if disclosure {
            if title.is_empty() {
                title = "Output".into();
            }
            let count = if kind == "log" {
                format!(" · {} lines", super::model::log_total(node))
            } else {
                String::new()
            };
            title = format!("{} {title}{count}", if open { "▾" } else { "▸" });
            body.insert(
                0,
                Row {
                    control: Some(Control::Expand(id.into())),
                    log_search: open && kind == "log",
                    ..plain(id, title, KEY, B)
                },
            );
        } else if !title.is_empty()
            && !matches!(kind, "button" | "menu" | "thread")
            && !schema::is_input(kind)
        {
            body.insert(
                0,
                plain(
                    id,
                    title,
                    if pane.fresh_nodes.contains(id) {
                        DEFAULT_FG
                    } else {
                        HINT
                    },
                    B,
                ),
            );
        }
    }
    if body_cols < cols {
        let x = match text(&node["side"]) {
            "left" => 0,
            "right" => cols - body_cols,
            _ => (cols - body_cols) / 2,
        };
        body = body
            .into_iter()
            .map(|row| Row {
                anchor: row.anchor.clone(),
                body: Body::Columns {
                    slots: vec![columns::Slot {
                        x,
                        width: body_cols,
                    }],
                    rows: vec![Some(row)],
                },
                ..Row::default()
            })
            .collect();
        stretch = None;
    }
    columns::Part {
        rows: body,
        stretch,
    }
}

pub fn plan(pane: &Pane, cols: usize, now: i64) -> Plan {
    let cols = cols.clamp(1, usize::from(u16::MAX));
    let mut widths = BTreeMap::new();
    let description = words("", text(&pane.view["description"]), cols, HINT, I);
    let mut rows = description;
    let mut started = !rows.is_empty();
    let nodes = items(&pane.view["nodes"]);
    let bottom = |node: &Value| node["type"] == "dialog" && node["side"] == "bottom";
    for node in nodes
        .iter()
        .filter(|n| !bottom(n))
        .chain(nodes.iter().filter(|n| bottom(n)))
    {
        if started {
            rows.push(Row::default());
        }
        started = true;
        rows.extend(part(pane, node, cols, now, &mut widths).rows);
    }
    Plan { rows, widths }
}
