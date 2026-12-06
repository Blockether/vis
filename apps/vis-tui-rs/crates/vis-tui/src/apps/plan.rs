//! Geometry and focus stops shared by the app reducer and painter.

use ratatui::{layout::Rect, style::Modifier};
use serde_json::{Value, json};
use std::collections::BTreeSet;
use vis_tui_text::columns::{MIN_CELL_WIDTH, Slot};
use vis_tui_width::{width, word_wrap};

use super::{
    AppsState, Placement, Status,
    diff::{self, Kind, Row},
    model::{flag, items, nodes, text},
};
use crate::{
    dialogs::{HostOptions, Layout, Region, measure_dialog},
    live_views::{
        Pane,
        layout::{self, Body, Control},
    },
};

#[derive(Clone, Debug)]
pub(super) enum Entry {
    Review(Box<Row>),
    Live(Box<layout::Row>),
}
impl From<Row> for Entry {
    fn from(row: Row) -> Self {
        Self::Review(Box::new(row))
    }
}
impl From<layout::Row> for Entry {
    fn from(row: layout::Row) -> Self {
        Self::Live(Box::new(row))
    }
}
impl Entry {
    pub fn review(&self) -> Option<&Row> {
        match self {
            Self::Review(r) => Some(r),
            Self::Live(_) => None,
        }
    }
    pub fn cells(&self, inner: usize) -> Vec<Cell<'_>> {
        fn collect<'a>(row: &'a layout::Row, left: usize, inner: usize, out: &mut Vec<Cell<'a>>) {
            match &row.body {
                Body::Columns { slots, rows } => {
                    for (slot, row) in slots.iter().zip(rows) {
                        if let Some(row) = row {
                            collect(
                                row,
                                left + slot.x,
                                slot.width.min(inner.saturating_sub(slot.x)),
                                out,
                            );
                        }
                    }
                }
                Body::SectionChild(child) => collect(child, left + 3, inner.saturating_sub(5), out),
                _ => {
                    if let Some(control) = &row.control {
                        out.push(Cell {
                            row,
                            control,
                            left,
                            inner,
                        });
                    }
                }
            }
        }
        let mut out = Vec::new();
        if let Self::Live(row) = self {
            collect(row, 0, inner, &mut out);
        }
        out
    }

    pub fn controls(&self) -> Vec<&Control> {
        self.cells(usize::MAX)
            .into_iter()
            .map(|cell| cell.control)
            .collect()
    }
}

pub(super) struct Cell<'a> {
    pub row: &'a layout::Row,
    pub control: &'a Control,
    pub left: usize,
    pub inner: usize,
}

#[derive(Clone, Debug)]
pub struct Geometry {
    pub layout: Layout,
    pub list_height: usize,
    pub field_height: usize,
    pub status: bool,
    pub editor_title: bool,
    pub form_id: Option<String>,
    pub(super) host: HostOptions,
    pub(super) rows: Vec<Entry>,
    pub(super) stops: Vec<(usize, usize)>,
    pub(super) shortcut: Vec<Value>,
    pub(super) auto_keys: bool,
}
impl Geometry {
    pub fn row_count(&self) -> usize {
        self.rows.len()
    }
    pub fn selection_stops(&self) -> &[(usize, usize)] {
        &self.stops
    }
    pub fn review_row(&self, index: usize) -> Option<&Row> {
        self.rows.get(index)?.review()
    }
    pub fn text_width(&self) -> usize {
        usize::from(self.layout.inner().saturating_sub(3).max(1))
    }
}

pub(super) fn host(area: Rect, state: &AppsState, log: bool) -> HostOptions {
    let rows = usize::from(area.height);
    let height = rows
        .saturating_sub(if log || rows < 36 { 8 } else { 12 })
        .max(8);
    HostOptions {
        content_width: Some(state.metrics.default_width(area.width)),
        content_height: Some(height),
        region: (!log || state.placement == Placement::Chat).then_some(Region { anchor_row: None }),
        ..HostOptions::default()
    }
}
fn pane(area: Rect) -> Layout {
    Layout {
        bounds: area,
        footprint: area,
        content: Rect::new(
            area.x.saturating_add(1),
            area.y.saturating_add(3),
            area.width.saturating_sub(2),
            area.height.saturating_sub(6).max(1),
        ),
        hint_row: area.bottom().saturating_sub(2),
        close: Rect::ZERO,
    }
}

pub(super) fn shortcuts(state: &AppsState, view: &Value) -> (Vec<Value>, bool) {
    if Status::from_wire(view).read_only() {
        return (Vec::new(), false);
    }
    let declared = items(view, "shortcuts");
    let headers: BTreeSet<_> = items(view, "header")
        .iter()
        .filter_map(Value::as_str)
        .collect();
    fn buttons<'a>(rows: &'a [Value], out: &mut Vec<&'a Value>) {
        for row in rows {
            match text(row, "type") {
                "menu" | "dialog" => {}
                "button" => out.push(row),
                _ => buttons(items(row, "children"), out),
            }
        }
    }
    fn hidden<'a>(
        rows: &'a [Value],
        state: &AppsState,
        ancestor: bool,
        out: &mut BTreeSet<&'a str>,
    ) {
        for row in rows {
            let id = text(row, "id");
            if ancestor || text(row, "type") == "dialog" {
                out.insert(id);
            }
            let shut = match text(row, "type") {
                "dialog" => true,
                "collapsible" => !state
                    .disclosures
                    .get(id)
                    .copied()
                    .unwrap_or_else(|| flag(row, "default_expanded")),
                _ => false,
            };
            hidden(items(row, "children"), state, ancestor || shut, out);
        }
    }
    let mut automatic = Vec::new();
    if declared.is_empty() {
        let mut order = Vec::new();
        let mut taken: BTreeSet<_> = "uwftiacvsrl".chars().collect();
        for node in items(view, "nodes")
            .iter()
            .filter(|n| !headers.contains(text(n, "id")))
        {
            buttons(std::slice::from_ref(node), &mut order);
        }
        for button in order {
            let mut letters = text(button, "label")
                .chars()
                .filter(char::is_ascii_alphanumeric);
            let Some(first) = letters.next() else {
                continue;
            };
            let candidates = [first.to_ascii_lowercase(), first.to_ascii_uppercase()]
                .into_iter()
                .chain(letters.map(|c| c.to_ascii_lowercase()));
            if let Some(k) = candidates.into_iter().find(|c| taken.insert(*c))
                && !flag(button, "is_disabled")
            {
                automatic.push(json!({"key": k.to_string(), "node_id": button["id"]}));
            }
        }
    }
    let mut excluded = BTreeSet::new();
    hidden(items(view, "nodes"), state, false, &mut excluded);
    let auto = !automatic.is_empty();
    let keys = if auto { automatic.as_slice() } else { declared };
    (
        keys.iter()
            .filter(|k| !excluded.contains(text(k, "node_id")))
            .cloned()
            .collect(),
        auto,
    )
}

fn scrub(node: &Value, covered: &BTreeSet<&str>, flipped: &BTreeSet<String>) -> Option<Value> {
    match text(node, "type") {
        "dialog" => None,
        "button" if covered.contains(text(node, "id")) => None,
        kind => {
            let mut node = node.clone();
            if kind == "image" && flipped.contains(text(&node, "id")) {
                node["is_flipped"] = json!(true);
            }
            if kind != "menu" && node["children"].is_array() {
                node["children"] = Value::Array(
                    items(&node, "children")
                        .iter()
                        .filter_map(|n| scrub(n, covered, flipped))
                        .collect(),
                );
            }
            Some(node)
        }
    }
}

fn live_rows(state: &AppsState, node: &Value, cols: usize) -> Vec<Entry> {
    let mut pane = Pane::opened(json!({"nodes": [node]}));
    pane.disclosures.clone_from(&state.disclosures);
    if text(node, "type") == "canvas" {
        pane.expanded.insert(text(node, "id").into());
        // In an app, a card that does not select starts a comment instead.
        if !state
            .view
            .as_ref()
            .is_some_and(|view| flag(view, "is_transient"))
        {
            pane.view["nodes"][0]["is_selectable"] = true.into();
        }
    }
    layout::plan(&pane, cols, state.now_ms as i64)
        .rows
        .into_iter()
        .map(Into::into)
        .collect()
}

fn node_rows(state: &AppsState, node: &Value, cols: usize) -> Vec<Entry> {
    let id = text(node, "id");
    match text(node, "type") {
        "diff" => {
            let mut out = if items(node, "children").is_empty() {
                Vec::new()
            } else {
                live_rows(state, &band(items(node, "children").to_vec()), cols)
            };
            for row in diff::layout_diff(node, cols, &state.diff) {
                if row.kind == Kind::Preview {
                    if let Some(preview) = row
                        .preview
                        .as_ref()
                        .and_then(|n| scrub(n, &BTreeSet::new(), &state.flipped))
                    {
                        out.extend(live_rows(state, &preview, cols));
                    }
                } else {
                    out.push(row.into());
                }
            }
            out
        }
        "thread" => {
            let mut thread = diff::thread_rows(id, node, cols);
            thread[0].kind = Kind::Discussion;
            thread[0].text = node["label"].as_str().unwrap_or("Discussion").into();
            thread.into_iter().map(Into::into).collect()
        }
        _ => live_rows(state, node, cols),
    }
}

fn band(children: Vec<Value>) -> Value {
    json!({"type": "flex", "direction": "row", "is_wrapping": true, "gap": "sm", "children": children})
}

fn is_text_field(node: &Value) -> bool {
    matches!(text(node, "type"), "plaintext" | "multiline" | "password")
}

fn text_field_row(node: &Value, compact: bool) -> layout::Row {
    let id = text(node, "id");
    let value = node
        .get("value")
        .or_else(|| node.get("default"))
        .and_then(Value::as_str)
        .unwrap_or_default();
    let placeholder = node["placeholder"]
        .as_str()
        .unwrap_or_else(|| if compact { text(node, "label") } else { "" });
    let mask;
    let value = if flag(node, "is_secret") && flag(node, "is_set") {
        "••••••"
    } else if (flag(node, "is_secret") || node["type"] == "password") && !value.is_empty() {
        mask = "•".repeat(value.chars().count());
        &mask
    } else {
        value
    };
    let mut row = if value.is_empty() {
        layout::plain(id, placeholder, layout::HINT, Modifier::empty())
    } else {
        layout::plain(id, value, "box-fg", Modifier::BOLD)
    };
    for seg in &mut row.segments {
        seg.bg = Some("input-field-bg");
    }
    row.paper_ink = layout::DEFAULT_FG;
    if compact {
        row.control = Some(Control::Edit(id.to_owned()));
    }
    row
}

fn form_fields(state: &AppsState, nodes: &[Value], cols: usize) -> Vec<Entry> {
    let mut rows = Vec::new();
    for node in nodes
        .iter()
        .filter_map(|n| scrub(n, &BTreeSet::new(), &state.flipped))
    {
        let mut batch = Vec::new();
        if is_text_field(&node) {
            let id = text(&node, "id");
            let mut label =
                layout::plain(id, text(&node, "label"), layout::DEFAULT_FG, Modifier::BOLD);
            label.control = Some(Control::Edit(id.into()));
            batch.extend([label.into(), layout::Row::default().into()]);
            let description = text(&node, "description");
            if !description.is_empty() {
                batch.extend(
                    word_wrap(description, cols)
                        .into_iter()
                        .map(|line| layout::plain(id, line, layout::HINT, Modifier::ITALIC).into()),
                );
                batch.push(layout::Row::default().into());
            }
            batch.extend([
                text_field_row(&node, false).into(),
                layout::Row::default().into(),
            ]);
        } else {
            batch.extend(node_rows(state, &node, cols));
        }
        if !batch.is_empty() {
            if !rows.is_empty() {
                rows.extend((0..3).map(|_| layout::Row::default().into()));
            }
            rows.extend(batch);
        }
    }
    rows
}

fn header(state: &AppsState, mut nodes: Vec<Value>, cols: usize) -> Vec<Entry> {
    for node in &mut nodes {
        if node["type"] == "button"
            && let Some(icon) = node["icon"].as_str()
        {
            node["label"] = json!(crate::live_views::form::control_icon(icon));
        }
    }
    if !nodes.iter().any(is_text_field) {
        return live_rows(state, &band(nodes), cols);
    }
    // Compact fields reserve a column for the edit box even when the value is short.
    let mut batches = Vec::new();
    let mut rows = Vec::new();
    let (mut slots, mut cells, mut x) = (Vec::new(), Vec::new(), 0);
    for node in &nodes {
        let mut batch = if is_text_field(node) {
            vec![text_field_row(node, true).into()]
        } else {
            node_rows(state, node, cols)
        };
        let size = batch
            .first()
            .and_then(|row| match row {
                Entry::Live(r) => Some(width(&r.text())),
                _ => None,
            })
            .unwrap_or(0);
        if batch.len() != 1 || !matches!(batch[0], Entry::Live(_)) {
            batches.push(batch);
            continue;
        }
        let w = (if is_text_field(node) {
            (size + 3).max(MIN_CELL_WIDTH) + 3
        } else {
            size + 3
        })
        .min(cols + 3);
        if x > 0 && x + w > cols + 3 {
            rows.push(columns_row(
                std::mem::take(&mut slots),
                std::mem::take(&mut cells),
            ));
            x = 0;
        }
        slots.push(Slot { x, width: w });
        if let Entry::Live(r) = batch.pop().unwrap() {
            cells.push(Some(*r));
        }
        x += w + 2;
    }
    if !slots.is_empty() {
        rows.push(columns_row(slots, cells));
    }
    rows.extend(batches.into_iter().flatten());
    rows
}

fn columns_row(slots: Vec<Slot>, rows: Vec<Option<layout::Row>>) -> Entry {
    layout::Row {
        body: Body::Columns { slots, rows },
        ..layout::Row::default()
    }
    .into()
}

pub fn geometry(area: Rect, state: &AppsState) -> Geometry {
    let options = host(area, state, false);
    let mut layout = if matches!(state.placement, Placement::Sidebar | Placement::Inline) {
        pane(area)
    } else {
        measure_dialog(area, options, state.metrics)
    };
    let (mut rows, mut form_id) = (Vec::new(), None);
    let (mut shortcut, mut auto_keys) = (Vec::new(), false);
    if let Some(view) = &state.view {
        let keys = shortcuts(state, view);
        shortcut = keys.0;
        auto_keys = keys.1;
        let covered: BTreeSet<_> = shortcut
            .iter()
            .map(|k| text(k, "node_id"))
            .filter(|id| !id.is_empty())
            .collect();
        let empty = BTreeSet::new();
        let mut cols = usize::from(layout.inner().saturating_sub(3).max(1));
        if let Some(form) = nodes(view).find(|node| {
            text(node, "type") == "dialog"
                && flag(node, "is_open")
                && !state.dismissed.contains(text(node, "id"))
        }) {
            let b = layout.bounds;
            let inset = if b.width > 20 { 2 } else { 0 };
            let w = b.width.saturating_sub(2 * inset);
            cols = usize::from(w.saturating_sub(5).max(1));
            if !text(form, "description").trim().is_empty() {
                rows.extend(node_rows(
                    state,
                    &json!({"type": "paragraph", "text": form["description"]}),
                    cols,
                ));
            }
            let form_rows = form_fields(state, items(form, "children"), cols);
            if !rows.is_empty() && !form_rows.is_empty() {
                rows.push(Row::new(Kind::Gap, "").into());
            }
            rows.extend(form_rows);
            let height = u16::try_from(rows.len() + 8)
                .unwrap_or(u16::MAX)
                .min(b.height);
            layout = pane(Rect::new(
                b.x + inset,
                b.y + (b.height - height) / 2,
                w,
                height,
            ));
            form_id = Some(text(form, "id").into());
        } else {
            let roots = items(view, "nodes");
            let headers = items(view, "header");
            let header_nodes: Vec<_> = headers
                .iter()
                .filter_map(|id| roots.iter().find(|n| &n["id"] == id))
                .filter_map(|n| scrub(n, &empty, &state.flipped))
                .collect();
            if !header_nodes.is_empty() {
                rows.extend(header(state, header_nodes, cols));
            }
            for node in roots
                .iter()
                .filter(|n| !headers.contains(&n["id"]))
                .filter_map(|n| scrub(n, &covered, &state.flipped))
            {
                let batch = node_rows(state, &node, cols);
                if !batch.is_empty() {
                    if !rows.is_empty() {
                        rows.push(Row::new(Kind::Gap, "").into());
                    }
                    rows.extend(batch);
                }
            }
            rows.extend(
                diff::layout_receipts(view, state.receipts_open)
                    .into_iter()
                    .map(Into::into),
            );
        }
    }
    let mut stops = Vec::new();
    let mut fields = BTreeSet::new();
    for (i, row) in rows.iter().enumerate() {
        if row.review().is_some_and(|r| r.selectable) {
            stops.push((i, 0));
        }
        for (c, control) in row.controls().iter().enumerate() {
            if let Control::Edit(id) = control
                && !fields.insert(id.clone())
            {
                continue;
            }
            stops.push((i, c));
        }
    }
    let h = usize::from(layout.content.height);
    let has_editor = state.editor.is_some() && form_id.is_none();
    let status = h > 1 && (!has_editor || h > 2 || state.notice.is_some());
    let editor_title = has_editor && h > 3;
    let field_height = if has_editor {
        h.saturating_sub(
            usize::from(editor_title)
                + usize::from(status)
                + usize::from(h > if status { 2 } else { 1 }),
        )
        .min(5)
    } else {
        0
    };
    Geometry {
        layout,
        list_height: h
            .saturating_sub(usize::from(status) + usize::from(editor_title) + field_height),
        field_height,
        status,
        editor_title,
        form_id,
        host: options,
        rows,
        stops,
        shortcut,
        auto_keys,
    }
}
