//! Card hierarchy and viewport math shared by live views and apps.
use super::{
    Pane,
    layout::{self, Control, DEFAULT_FG, HINT, Row, Segment, flat, ink},
    model::{flag, items, text},
    paint::{B, I, NO},
    schema,
};
use serde_json::Value;
use std::collections::{BTreeMap, BTreeSet};
use vis_tui_width::{width, word_wrap};

/// Card reading order and indentation, without links through cyclic parents.
pub fn card_order(node: &Value) -> Vec<(&Value, usize)> {
    let cards = items(&node["cards"]);
    let frames: BTreeSet<_> = cards
        .iter()
        .filter(|c| c["kind"] == "frame")
        .map(|c| text(&c["id"]))
        .collect();
    let mut parents: BTreeMap<_, _> = cards
        .iter()
        .filter_map(|c| {
            let p = text(&c["parent"]);
            frames.contains(p).then_some((text(&c["id"]), p))
        })
        .collect();
    let cycles: Vec<_> = parents
        .keys()
        .filter(|&&id| {
            let mut seen = BTreeSet::new();
            let mut p = id;
            while let Some(&next) = parents.get(p) {
                if next == id {
                    return true;
                }
                if !seen.insert(next) {
                    break;
                }
                p = next;
            }
            false
        })
        .copied()
        .collect();
    for id in cycles {
        parents.remove(id);
    }
    let bound = schema::definition("canvas_card")["properties"]["parent"]["x-vis-max-depth"]
        .as_u64()
        .expect("canvas parent depth") as usize;
    let mut groups: BTreeMap<Option<&str>, Vec<&Value>> = BTreeMap::new();
    for card in cards {
        let p = parents.get(text(&card["id"])).copied();
        let mut n = p;
        let mut depth = 0;
        while let Some(id) = n {
            depth += 1;
            n = parents.get(id).copied();
        }
        groups
            .entry(p.filter(|_| depth <= bound))
            .or_default()
            .push(card);
    }
    fn walk<'a>(
        parent: Option<&'a str>,
        depth: usize,
        groups: &mut BTreeMap<Option<&'a str>, Vec<&'a Value>>,
        out: &mut Vec<(&'a Value, usize)>,
    ) {
        if let Some(cards) = groups.remove(&parent) {
            for c in cards {
                out.push((c, depth));
                walk(c["id"].as_str(), depth + 1, groups, out);
            }
        }
    }
    let mut out = vec![];
    walk(None, 0, &mut groups, &mut out);
    out
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Camera {
    pub x: i32,
    pub y: i32,
}
impl Camera {
    pub fn clamp(self, canvas: (i32, i32), viewport: (i32, i32)) -> Self {
        Self {
            x: self.x.clamp(0, canvas.0.saturating_sub(viewport.0).max(0)),
            y: self.y.clamp(0, canvas.1.saturating_sub(viewport.1).max(0)),
        }
    }
}

const STEP_MS: i64 = 100;

fn motion(value: &Value, edge: bool) -> Option<&str> {
    if edge && !flag(&value["is_active"]) {
        return None;
    }
    let modes = schema::definition(if edge {
        "canvas_edge_animation"
    } else {
        "canvas_animation"
    });
    let mode = text(&value["animation"]);
    if items(&modes["enum"]).iter().any(|v| v == mode) {
        Some(mode)
    } else if edge {
        modes["default"].as_str()
    } else {
        None
    }
}

pub(super) fn has_motion(node: &Value) -> bool {
    items(&node["cards"]).iter().any(|card| {
        motion(card, false).is_some()
            || items(&card["edges"])
                .iter()
                .any(|edge| motion(edge, true).is_some())
    })
}

fn marker(mode: &str, now: i64) -> &'static str {
    let s = ((now / STEP_MS).rem_euclid(10)) as usize;
    match mode {
        "dot" => ["·", "•", "○", "•", "·"][s % 5],
        "flow" => ["·", "▸", "▹", "▸", "·"][s % 5],
        "dash" => ["·", "–", "–", "·", "·"][s % 5],
        "glow" => {
            if (3..7).contains(&s) {
                "◆"
            } else {
                "◇"
            }
        }
        "bounce" => {
            if (4..7).contains(&s) {
                "˙"
            } else {
                "·"
            }
        }
        "shake" => {
            if (4..7).contains(&s) {
                "◦"
            } else {
                "·"
            }
        }
        _ => {
            if (2..7).contains(&s) {
                "•"
            } else {
                "·"
            }
        }
    }
}

fn edge_glyph(edge: &Value) -> &'static str {
    let defaults = &schema::definition("canvas_edge")["properties"];
    let marked = |key| {
        edge[key]
            .as_str()
            .or_else(|| defaults[key]["default"].as_str())
            != Some("none")
    };
    match (marked("start_mark"), marked("end_mark")) {
        (true, true) => "↔",
        (true, false) => "→",
        (false, true) => "←",
        _ => "—",
    }
}

fn details(card: &Value) -> Vec<String> {
    let mut out = vec![];
    if card["kind"] == "shape"
        && let Some(shape) = card["shape"].as_str()
    {
        out.push(shape.into());
    }
    if let Some(value) = card["progress"].as_f64() {
        out.push(format!("{}%", (100. * value).round() as i64));
    }
    if let Some(p) = card.get("picture") {
        out.push(format!("Picture: {}", flat(&p["alt"])));
    }
    if let Some(m) = card.get("media") {
        out.push(format!("{}: {}", text(&m["kind"]), flat(&m["alt"])));
        if let Some(url) = m["url"].as_str() {
            out.push(url.into());
        }
    }
    if let Some(caption) = card.get("caption") {
        out.push(flat(caption));
    }
    out
}

struct CardRows<'a> {
    id: &'a str,
    card: &'a Value,
    cols: usize,
    indent: usize,
    rows: Vec<Row>,
}
impl CardRows<'_> {
    fn push(&mut self, segments: Vec<Segment>) {
        let mut row = layout::plain(self.id, "", DEFAULT_FG, NO).with_item(text(&self.card["id"]));
        row.segments = layout::cut(segments, self.cols);
        self.rows.push(row);
    }
    fn body_cols(&self) -> usize {
        self.cols.saturating_sub(self.indent + 2).max(1)
    }
    fn body(&mut self, runs: Vec<Segment>) {
        let pad = ink(" ".repeat(self.indent + 2), DEFAULT_FG, NO);
        self.push(std::iter::once(pad).chain(runs).collect());
    }
    fn hint(&mut self, detail: &str) {
        for line in word_wrap(detail, self.body_cols()) {
            self.body(vec![ink(line, HINT, NO)]);
        }
    }
    fn markdown(&mut self, text: &str) {
        if !text.trim().is_empty() {
            for runs in
                layout::markdown_lines(text, self.body_cols().saturating_sub(4), DEFAULT_FG, NO)
            {
                self.body(runs);
            }
        }
    }
    fn head(&mut self, is_bold: bool, now: i64) {
        let card = self.card;
        let role = layout::tone(&card["tone"], DEFAULT_FG);
        let glyph_role = layout::tone(&card["tone"], HINT);
        let flags = if is_bold { B } else { NO };
        let pad = ink(" ".repeat(self.indent), DEFAULT_FG, NO);
        let prefix = if let Some(mode) = motion(card, false) {
            vec![
                pad,
                ink(marker(mode, now), glyph_role, flags),
                ink(" ", DEFAULT_FG, NO),
            ]
        } else {
            vec![
                pad,
                ink(
                    format!("{} ", layout::glyph(&card["tone"], "•")),
                    glyph_role,
                    flags,
                ),
            ]
        };
        let title = format!(
            "{} · {}",
            flat(&card["title"]),
            card["kind"].as_str().unwrap_or("card")
        );
        let mut tail = vec![];
        if let Some(meta) = card.get("meta") {
            tail.push(format!(" — {}", flat(meta)));
        }
        if !items(&card["badges"]).is_empty() {
            tail.push(format!(
                " [{}]",
                items(&card["badges"])
                    .iter()
                    .map(flat)
                    .collect::<Vec<_>>()
                    .join("] [")
            ));
        }
        if self.indent + 2 + width(&title) + tail.iter().map(|s| width(s)).sum::<usize>()
            <= self.cols
        {
            self.push(
                prefix
                    .into_iter()
                    .chain([ink(title, role, flags)])
                    .chain(tail.into_iter().map(|s| ink(s, HINT, NO)))
                    .collect(),
            );
        } else {
            let lines = word_wrap(&title, self.body_cols());
            for (i, line) in lines.into_iter().enumerate() {
                let run = ink(line, role, flags);
                if i == 0 {
                    self.push(prefix.iter().cloned().chain([run]).collect());
                } else {
                    self.body(vec![run]);
                }
            }
            for text in tail {
                self.hint(&text);
            }
        }
    }
    fn edge(&mut self, edge: &Value, title: &str, now: i64) {
        let mode = motion(edge, true);
        let mut label = format!("{} {title}", edge_glyph(edge));
        if let Some(hint) = edge.get("label") {
            label.push_str(&format!(" ({})", flat(hint)));
        }
        for (i, line) in word_wrap(
            &label,
            self.body_cols()
                .saturating_sub(usize::from(mode.is_some()))
                .max(1),
        )
        .into_iter()
        .enumerate()
        {
            let text = if let Some(mode) = mode.filter(|_| i == 0) {
                format!("{}{line}", marker(mode, now))
            } else {
                line
            };
            self.body(vec![ink(text, HINT, NO)]);
        }
    }
    fn thread(&mut self, thread: &Value) {
        self.hint(if flag(&thread["is_resolved"]) {
            "Resolved thread"
        } else {
            "Open thread"
        });
        for msg in items(&thread["messages"]) {
            let author = msg["author"]["name"]
                .as_str()
                .unwrap_or_else(|| text(&msg["author"]["kind"]));
            self.hint(&format!("{author}:"));
            self.markdown(text(&msg["body"]));
        }
        if let Some(draft) = thread["draft"].as_str() {
            self.hint(&format!("Draft: {}", flat(&Value::String(draft.into()))));
        }
    }
}

pub fn rows(node: &Value, id: &str, cols: usize) -> Vec<Row> {
    layout_rows(&Pane::default(), node, id, cols, 0)
}

pub(super) fn layout_rows(pane: &Pane, node: &Value, id: &str, cols: usize, now: i64) -> Vec<Row> {
    let ordered = card_order(node);
    if ordered.is_empty() {
        return vec![layout::plain(id, "no cards yet", HINT, I)];
    }
    let n = if pane.expanded.contains(id) {
        ordered.len()
    } else {
        ordered.len().min(layout::NODE_WINDOW)
    };
    let titles: BTreeMap<_, _> = items(&node["cards"])
        .iter()
        .map(|card| (text(&card["id"]), flat(&card["title"])))
        .collect();
    let mut out = Vec::new();
    for &(card, depth) in &ordered[..n] {
        let key = text(&card["id"]);
        let selected = items(&node["selected_ids"]).iter().any(|s| s == key);
        let fresh = pane.fresh_items.get(id).is_some_and(|s| s.contains(key));
        let mut rows = CardRows {
            id,
            card,
            cols,
            indent: (2 * depth).min(cols / 3),
            rows: Vec::new(),
        };
        rows.head(selected || fresh, now);
        if flag(&node["is_selectable"])
            && pane.settlement.is_none()
            && let Some(row) = rows.rows.first_mut()
        {
            row.control = Some(Control::Select {
                node: id.into(),
                item: key.into(),
            });
        }
        rows.markdown(text(&card["text"]));
        for detail in details(card) {
            rows.hint(&detail);
        }
        for edge in items(&card["edges"]) {
            if edge["line"] != "none"
                && let Some(title) = titles.get(text(&edge["from"]))
            {
                rows.edge(edge, title, now);
            }
        }
        for thread in items(&node["threads"])
            .iter()
            .filter(|t| t["item_id"] == key)
        {
            rows.thread(thread);
        }
        out.extend(rows.rows);
    }
    if n < ordered.len() {
        out.push(layout::more(id, ordered.len() - n, "card"));
    }
    out
}
