//! Pure cell painting and hit bounds for a live view.
use super::{
    Pane, PanelState,
    layout::{self, ACCENT, Body, Control, DEFAULT_FG, HINT, KEY, Row, Segment},
    model::{flag, items, text},
};
use ratatui::{
    buffer::Buffer,
    layout::{Position, Rect},
    style::{Color, Modifier},
};
use vis_tui_theme::{Palette, contrast_ratio};
use vis_tui_width::{ellipsize, expand_tabs, graphemes, width};

pub(crate) const B: Modifier = Modifier::BOLD;
pub(crate) const I: Modifier = Modifier::ITALIC;
pub(crate) const NO: Modifier = Modifier::empty();
const EDGE: &str = "border-fg";
const BG: &str = "dialog-bg";
const BAR_MARGIN: usize = 5;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Hit {
    pub area: Rect,
    pub id: String,
    pub action: Action,
}
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Action {
    Row(Control),
    Minimize,
    Restore,
    OpenViewer,
    Close,
    Fold,
    Tab(String),
}
#[derive(Clone, Debug, Default)]
pub struct PaintResult {
    pub rows: Option<(u16, u16)>,
    pub cursor: Option<Position>,
    pub hits: Vec<Hit>,
    pub view_id: Option<String>,
    pub plan: Option<layout::Plan>,
    pub offset: usize,
    pub visible: usize,
}

pub struct Surface<'a> {
    pub buffer: &'a mut Buffer,
    pub clip: Rect,
    pub palette: &'a dyn Palette,
    pub paper: &'static str,
}
impl Surface<'_> {
    pub fn color(&self, role: &str) -> Color {
        self.palette
            .color(if role == BG { self.paper } else { role })
            .unwrap_or(Color::Reset)
    }
    pub fn cell(&mut self, x: usize, y: usize, s: &str, fg: Color, bg: Color, flags: Modifier) {
        let (Ok(x), Ok(y)) = (u16::try_from(x), u16::try_from(y)) else {
            return;
        };
        if x < self.clip.x || x >= self.clip.right() || y < self.clip.y || y >= self.clip.bottom() {
            return;
        }
        if let Some(cell) = self.buffer.cell_mut((x, y)) {
            cell.set_symbol(s);
            cell.fg = fg;
            cell.bg = bg;
            cell.modifier = flags;
        }
    }
    pub fn fill_rgb(&mut self, x: usize, y: usize, w: usize, fg: Color, bg: Color) {
        for c in x..(x + w).min(self.clip.right().into()) {
            self.cell(c, y, " ", fg, bg, NO);
        }
    }
    pub fn fill(&mut self, x: usize, y: usize, w: usize, fg: &str) {
        self.fill_rgb(x, y, w, self.color(fg), self.color(BG));
    }
    pub fn write_rgb(&mut self, x: usize, y: usize, s: &str, style: (Color, Color, Modifier)) {
        let mut col = x;
        for (symbol, w) in graphemes(s) {
            if w == 0 {
                continue;
            }
            if col + w > usize::from(self.clip.right()) {
                break;
            }
            let (fg, bg, flags) = style;
            if symbol.starts_with(char::is_control) {
                self.cell(col, y, " ", fg, bg, flags);
            } else {
                self.cell(col, y, symbol, fg, bg, flags);
            }
            for i in 1..w {
                self.cell(col + i, y, " ", fg, bg, flags);
            }
            col += w;
        }
    }
    pub fn write(&mut self, x: usize, y: usize, s: &str, style: (&str, &str, Modifier)) {
        self.write_rgb(x, y, s, (self.color(style.0), self.color(style.1), style.2));
    }
    fn segments(&mut self, x: usize, y: usize, cols: usize, parts: &[Segment]) {
        let mut used = 0;
        for part in parts {
            if used >= cols {
                break;
            }
            let expanded = expand_tabs(&part.text);
            let shown = ellipsize(&expanded, cols - used);
            self.write(
                x + used,
                y,
                &shown,
                (part.fg, part.bg.unwrap_or(BG), part.modifiers),
            );
            used += width(&shown);
        }
    }
}

fn rect(x: usize, y: usize, w: usize) -> Rect {
    Rect::new(x as u16, y as u16, w as u16, 1)
}
fn push_hit(hits: &mut Vec<Hit>, x: usize, y: usize, w: usize, id: &str, action: Action) {
    if w != 0 {
        hits.push(Hit {
            area: rect(x, y, w),
            id: id.into(),
            action,
        });
    }
}

pub(crate) fn draw_hints(
    s: &mut Surface<'_>,
    left: usize,
    y: usize,
    inner: usize,
    hints: &[(&str, &str)],
) {
    s.fill(left + 1, y, inner, HINT);
    let max = inner.saturating_sub(2);
    let mut used = 0;
    let mut n = 0;
    for (i, (k, a)) in hints.iter().enumerate() {
        let w = width(k) + 1 + width(a) + if i == 0 { 0 } else { 5 };
        if used + w > max {
            break;
        }
        used += w;
        n += 1;
    }
    let mut col = left + 2 + (max - used) / 2;
    for (i, (key, action)) in hints[..n].iter().enumerate() {
        if i > 0 {
            s.write(col, y, "  ·  ", (HINT, BG, NO));
            col += 5;
        }
        s.write(col, y, key, (KEY, BG, B));
        col += width(key);
        s.write(col, y, &format!(" {action}"), (HINT, BG, I));
        col += 1 + width(action);
    }
}

pub(crate) struct Region {
    pub left: usize,
    pub inner: usize,
    pub limit: usize,
    pub foot: usize,
    pub cols: usize,
    pub x: usize,
}
impl Region {
    pub fn new(area: Rect, prompt_rows: u16) -> Option<Self> {
        if area.width < 10 || area.height < prompt_rows.saturating_add(5) {
            return None;
        }
        let x = usize::from(area.x);
        let top = usize::from(area.y);
        Some(Self {
            left: x + 2,
            inner: usize::from(area.width) - 6,
            limit: top,
            foot: (top + 3)
                .max(usize::from(area.bottom()).saturating_sub(usize::from(prompt_rows) + 3)),
            cols: usize::from(area.width),
            x,
        })
    }
    pub fn geometry(&self, n: usize) -> (usize, usize, usize) {
        let hint = self.foot - 1;
        let body_top = (self.limit + 1).max(hint.saturating_sub(n));
        (
            body_top - 1,
            body_top,
            n.min(hint.saturating_sub(body_top).max(1)),
        )
    }
    pub fn clear(&self, s: &mut Surface<'_>, sep: usize) {
        for y in sep..=self.foot {
            s.fill(self.x, y, self.cols, DEFAULT_FG);
        }
    }
    pub fn rule(&self, s: &mut Surface<'_>, row: usize, title: Option<&str>) {
        s.write(self.left + 1, row, &"─".repeat(self.inner), (EDGE, BG, NO));
        if let Some(title) = title.filter(|t| !t.trim().is_empty()) {
            s.write(
                self.left + 3,
                row,
                &format!(" {} ", ellipsize(title, self.inner.saturating_sub(6))),
                (DEFAULT_FG, BG, B),
            );
        }
    }
    pub fn border(&self, s: &mut Surface<'_>, sep: usize) {
        let right = self.left + self.inner + 1;
        for y in sep..=self.foot {
            let (l, r) = if y == sep {
                ("┌", "┐")
            } else if y == self.foot {
                ("└", "┘")
            } else {
                ("│", "│")
            };
            s.write(self.left, y, l, (EDGE, BG, NO));
            s.write(right, y, r, (EDGE, BG, NO));
        }
    }
}

pub(crate) fn scrollbar(
    s: &mut Surface<'_>,
    x: usize,
    y: usize,
    track: usize,
    total: usize,
    offset: usize,
) {
    if track == 0 || total <= track {
        return;
    }
    let max = total - track;
    let thumb = (track - 1) * offset.min(max) / max;
    for i in 0..track {
        if i == thumb {
            s.write(x, y + i, "█", (KEY, BG, NO));
        } else {
            s.write(x, y + i, "│", (EDGE, BG, NO));
        }
    }
}

fn rgb(c: u32) -> Color {
    Color::Rgb((c >> 16) as u8, (c >> 8) as u8, c as u8)
}

pub fn paint_row(
    s: &mut Surface<'_>,
    left: usize,
    y: usize,
    inner: usize,
    id: &str,
    row: &Row,
    hits: &mut Vec<Hit>,
) {
    if inner == 0 {
        return;
    }
    if row.indent > 0 {
        s.fill(left + 1, y, inner, DEFAULT_FG);
        let mut shifted = row.clone();
        let shift = row.indent.min(inner);
        shifted.indent = 0;
        paint_row(s, left + shift, y, inner - shift, id, &shifted, hits);
        return;
    }
    s.fill(left + 1, y, inner, row.paper_ink);
    let cols = inner.saturating_sub(3);
    let mut search_hit = None;
    match &row.body {
        Body::Sections { top } => {
            if cols < 2 {
                return;
            }
            let title = row.text();
            let label = if *top && !title.is_empty() {
                format!(" {} ", ellipsize(&title, cols.saturating_sub(5)))
            } else {
                String::new()
            };
            let rule = "─".repeat(cols.saturating_sub(2 + width(&label)));
            let (a, b) = if *top { ("┌", "┐") } else { ("└", "┘") };
            s.fill(left + 1, y, inner, HINT);
            s.write(left + 2, y, &format!("{a}{label}{rule}{b}"), (HINT, BG, NO));
        }
        Body::SectionChild(child) => {
            if inner >= 8 {
                paint_row(s, left + 3, y, inner - 5, id, child, hits);
                s.write(left + 2, y, "│", (HINT, BG, NO));
                s.write(left + inner - 2, y, "│", (HINT, BG, NO));
            }
        }
        Body::Columns { slots, rows } => {
            for (slot, r) in slots.iter().zip(rows) {
                if let Some(r) = r {
                    paint_row(
                        s,
                        left + slot.x,
                        y,
                        slot.width.min(inner.saturating_sub(slot.x)),
                        id,
                        r,
                        hits,
                    );
                }
            }
        }
        Body::Scene(pixels) => {
            let w = pixels.len() / 2;
            for j in 0..w.min(cols) {
                s.cell(left + 2 + j, y, "▀", rgb(pixels[j]), rgb(pixels[w + j]), NO);
            }
        }
        Body::Picture(parts) => {
            use super::pictures::Part;
            for part in parts {
                match part {
                    Part::Text { col, text, role } => s.write(
                        left + 2 + col,
                        y,
                        &ellipsize(text, cols.saturating_sub(*col)),
                        (role, BG, NO),
                    ),
                    Part::Pixels { col, colors } => {
                        for (i, &(fg, bg)) in
                            colors.iter().take(cols.saturating_sub(*col)).enumerate()
                        {
                            s.cell(left + 2 + *col + i, y, "▀", fg, bg, NO);
                        }
                    }
                }
            }
        }
        Body::Rich(row) => {
            let area = rect(left + 2, y, cols).intersection(s.clip);
            row.render(area, s.buffer, s.palette);
        }
        Body::Plain | Body::Spinner { .. } => {
            if row.is_log {
                let fg = s.color(row.log_tone.unwrap_or(DEFAULT_FG));
                let bg = s.color(BG);
                let fg = if contrast_ratio(fg, bg) >= 4.5 {
                    fg
                } else {
                    s.color(DEFAULT_FG)
                };
                s.fill_rgb(left + 1, y, inner, fg, bg);
                s.write_rgb(
                    left + 2,
                    y,
                    &ellipsize(&expand_tabs(&row.text()), cols),
                    (fg, bg, NO),
                );
            } else if row.log_search && inner >= 19 {
                // The row receives the inset body width, not the whole band.
                let x = left + inner - 11;
                s.segments(left + 2, y, x.saturating_sub(left + 3), &row.segments);
                s.write(x, y, " Search ", ("button-fg", "button-bg", NO));
                if let Some(anchor) = &row.anchor {
                    search_hit = Some((x, &anchor.node_id));
                }
            } else {
                s.segments(left + 2, y, cols, &row.segments);
            }
        }
    }
    if let Some(action) = &row.control {
        let w = match action {
            Control::Activate(_) | Control::Menu(_) => width(&row.text()).min(cols),
            _ => cols,
        };
        push_hit(hits, left + 2, y, w, id, Action::Row(action.clone()));
    }
    if let Some((x, node)) = search_hit {
        // The Search button takes priority over the log row's disclosure.
        push_hit(
            hits,
            x,
            y,
            8,
            id,
            Action::Row(Control::SearchLog(node.clone())),
        );
    }
}

fn title(pane: &Pane, now: i64) -> String {
    let outcome = pane
        .settlement
        .as_ref()
        .map(|end| {
            let mut chars = end.reason.chars();
            if let Some(first) = chars.next() {
                format!("{}{}", first.to_uppercase(), chars.as_str())
            } else {
                "Recorded".into()
            }
        })
        .unwrap_or_default();
    let end = pane.settlement.as_ref().map_or(now, |s| s.ended_at);
    let elapsed =
        layout::elapsed(end.saturating_sub(pane.view["created_at"].as_i64().unwrap_or(end)));
    let parts = [
        "LIVE".to_owned(),
        outcome,
        layout::flat(&pane.view["title"]),
        layout::flat(&pane.view["source"]),
        elapsed,
    ];
    parts
        .into_iter()
        .filter(|s| !s.is_empty())
        .collect::<Vec<_>>()
        .join(" · ")
}

pub fn summary(pane: &Pane) -> (String, &serde_json::Value) {
    let nodes = items(&pane.view["nodes"]);
    if let Some(status) = nodes.iter().find(|n| n["type"] == "status") {
        let said = layout::flat(&status["text"]);
        if !said.is_empty() {
            return (said, &status["tone"]);
        }
    }
    if let Some(progress) = nodes.iter().find(|n| n["type"] == "progress")
        && let Some(f) = progress["value"].as_f64()
    {
        return (format!("{}%", (f * 100.).round()), &progress["tone"]);
    }
    (layout::flat(&pane.view["title"]), &serde_json::Value::Null)
}

fn hint(pane: &Pane, others: usize) -> Vec<(String, String)> {
    let pair = |a: &str, b: &str| (a.to_owned(), b.to_owned());
    if pane.log_search.is_some() {
        return vec![
            pair("Enter", "search / refresh"),
            pair("↑/↓", "scroll"),
            pair("PgUp/PgDn", "matches"),
            pair("Esc", "back"),
        ];
    }
    if let Some(note) = &pane.stop {
        return if note.trim().is_empty() {
            vec![
                pair("Esc / Enter", "interrupt"),
                pair("Backspace", "keep watching"),
            ]
        } else {
            vec![
                pair("Esc / Enter", "interrupt with the note"),
                pair("Backspace", "erase"),
            ]
        };
    }
    let interrupt = format!("interrupt {}", layout::flat(&pane.view["title"]));
    if pane.minimized {
        return vec![
            pair("click ↑", "restore live view"),
            pair("Esc", &interrupt),
        ];
    }
    let mut hints = vec![pair("F3", "controls")];
    if pane.viewer {
        hints.push(pair("Esc", "close view"));
        return hints;
    }
    if pane.settlement.is_none() {
        hints.push(pair("click ▾", "minimize"));
        if items(&pane.view["nodes"])
            .iter()
            .any(|n| n["type"] == "table" && flag(&n["is_selectable"]))
        {
            hints.push(pair("click", "select a row"));
        }
        hints.push(pair("Esc", &interrupt));
    } else {
        hints.push(pair("click", "close the record"));
    }
    if others > 0 {
        hints.push(pair(&(others + 1).to_string(), "views open"));
    }
    hints
}

fn search_plan(pane: &Pane, cols: usize) -> layout::Plan {
    let Some(search) = &pane.log_search else {
        return layout::Plan::default();
    };
    let mut out = vec![];
    let message = if search.requested.is_some() {
        Some("Searching…")
    } else if search.page.is_none() && !search.error {
        Some("Enter to search · Case-insensitive · entire retained log")
    } else {
        None
    };
    if let Some(message) = message {
        out.push(layout::plain("", message, HINT, I));
    } else if search.error {
        out.push(layout::plain(
            "",
            "Could not read log. Enter to retry.",
            HINT,
            I,
        ));
    }
    if message.is_none()
        && let Some(page) = &search.page
    {
        let lines = items(&page["lines"]);
        if lines.is_empty() {
            out.push(layout::plain("", "No matching lines", HINT, I));
        }
        for (at, line) in items(&page["line_numbers"]).iter().zip(lines) {
            for wrapped in layout::log_wrap(&format!("{at}: {}", text(line)), cols) {
                out.push(layout::plain(&search.node_id, wrapped, DEFAULT_FG, NO));
            }
        }
    }
    layout::Plan {
        rows: out,
        ..layout::Plan::default()
    }
}

pub fn band(
    area: Rect,
    buffer: &mut Buffer,
    panes: &[Pane],
    palette: &dyn Palette,
    prompt_rows: u16,
    now: i64,
) -> PaintResult {
    let Some(region) = Region::new(area, prompt_rows) else {
        return PaintResult::default();
    };
    let panes: Vec<_> = panes
        .iter()
        .filter(|p| !p.dormant() && (p.viewer || p.placement() != "panel"))
        .collect();
    let Some((&front, others)) = panes.split_last() else {
        return PaintResult::default();
    };
    let mut s = Surface {
        buffer,
        clip: area,
        palette,
        paper: "terminal-bg",
    };
    let mut result = PaintResult {
        view_id: Some(front.id().to_owned()),
        ..PaintResult::default()
    };
    let left = region.left;
    let inner = region.inner;
    let body_w = inner.saturating_sub(2 + BAR_MARGIN);
    let available = region.foot.saturating_sub(1 + region.limit);
    let n = if front.minimized {
        2
    } else {
        available.min(1 + 4 * available / 5).max(4)
    };
    let (sep, base, visible) = region.geometry(n);
    result.rows = Some((sep as u16, region.foot as u16));
    let hint_at = region.foot - 1;
    let hint_rule = hint_at - 1;
    let visible = visible.saturating_sub(1).max(1);
    let collapsed: Vec<_> = if front.minimized {
        vec![]
    } else {
        others
            .iter()
            .map(|p| {
                let (summary, tone) = summary(p);
                layout::plain(
                    "",
                    format!(
                        "{} {}",
                        layout::glyph(tone, "▸"),
                        [layout::flat(&p.view["title"]), summary]
                            .into_iter()
                            .filter(|s| !s.is_empty())
                            .collect::<Vec<_>>()
                            .join(" · ")
                    ),
                    layout::tone(tone, HINT),
                    NO,
                )
            })
            .collect()
    };
    let search = front.log_search.as_ref();
    let stop = usize::from(front.stop.is_some()) * 2;
    let heading = if !front.minimized
        && visible.saturating_sub(collapsed.len() + stop) >= if search.is_some() { 6 } else { 4 }
    {
        if layout::flat(&front.view["description"]).is_empty() {
            3
        } else {
            2
        }
    } else {
        0
    };
    let top = base + heading;
    let visible = visible.saturating_sub(heading);
    let search_h = if search.is_some() {
        2.min(visible.saturating_sub(1))
    } else {
        0
    };
    let body_top = top + search_h;
    let visible = visible
        .saturating_sub(search_h + collapsed.len() + stop)
        .max(1);
    let visible = if front.minimized {
        visible
    } else {
        visible.saturating_sub(1).max(1)
    };
    let text_w = inner.saturating_sub(6 + BAR_MARGIN).max(8);
    let plan = if front.minimized {
        let (summary, tone) = summary(front);
        let count = if panes.len() > 1 {
            format!(" · {} views open", panes.len())
        } else {
            String::new()
        };
        layout::Plan {
            rows: vec![Row {
                control: Some(Control::Restore),
                ..layout::plain(
                    "",
                    format!("{} {summary} · minimized{count}", layout::glyph(tone, "▸")),
                    KEY,
                    B,
                )
            }],
            ..layout::Plan::default()
        }
    } else if search.is_some() {
        search_plan(front, text_w)
    } else {
        layout::plan(front, text_w, now)
    };
    let start = if front.minimized {
        0
    } else {
        front.offset_for(&plan, visible)
    };
    let stop_at = (start + visible).min(plan.rows.len());
    let shown = &plan.rows[start..stop_at];
    let heading_search = (heading > 0 && search.is_none() && body_w >= 24)
        .then(|| {
            plan.rows.iter().find(|r| {
                r.log_search && !shown.iter().any(|q| q.log_search && q.anchor == r.anchor)
            })
        })
        .flatten();
    region.clear(&mut s, sep);
    let title_row = if heading > 0 { base + 1 } else { sep };
    let title_w = body_w
        + if heading_search.is_some() {
            0
        } else {
            BAR_MARGIN
        };
    let title = ellipsize(
        &title(front, now),
        title_w
            .saturating_sub(6 + if heading_search.is_some() { 9 } else { 0 })
            .max(1),
    )
    .into_owned();
    region.rule(&mut s, sep, (heading == 0).then_some(&title));
    if heading > 0 {
        s.fill(left + 1, title_row, title_w, DEFAULT_FG);
        s.write(left + 2, title_row, &title, (DEFAULT_FG, BG, B));
    }
    let (fold, action) = if front.viewer || front.settlement.is_some() {
        (" ✕ ", Action::Close)
    } else if front.minimized {
        (" ↑ ", Action::Restore)
    } else {
        (" ▾ ", Action::Minimize)
    };
    let fold_at = (left + inner).saturating_sub(width(fold)).max(left + 1);
    s.write(
        fold_at,
        title_row,
        fold,
        if action == Action::Close {
            ("button-fg", "button-bg", NO)
        } else {
            (KEY, BG, B)
        },
    );
    push_hit(
        &mut result.hits,
        fold_at,
        title_row,
        width(fold),
        front.id(),
        action,
    );
    let bar_x = (left + inner).saturating_sub(BAR_MARGIN + 1);
    if let Some(row) = heading_search
        && let Some(anchor) = &row.anchor
    {
        let x = bar_x.saturating_sub(12);
        if x > left + 1 {
            s.write(x, title_row, " Search ", ("button-fg", "button-bg", NO));
            push_hit(
                &mut result.hits,
                x,
                title_row,
                8,
                front.id(),
                Action::Row(Control::SearchLog(anchor.node_id.clone())),
            );
        }
    }
    if let Some(search) = search.filter(|_| search_h == 2) {
        let node = super::model::node_at(&front.view, &search.node_id);
        let label = node.and_then(|n| n["label"].as_str()).unwrap_or("Output");
        let counts = search
            .page
            .as_ref()
            .map(|p| format!(" · {} matches / {} lines", p["matched"], p["total"]))
            .unwrap_or_default();
        s.write(
            left + 2,
            top,
            &ellipsize(&format!("Search {label}{counts}"), body_w.saturating_sub(3)),
            (DEFAULT_FG, BG, B),
        );
        let query = if search.query.is_empty() {
            "Literal text (empty shows all)"
        } else {
            &search.query
        };
        s.fill(left + 2, top + 1, body_w.saturating_sub(3), DEFAULT_FG);
        s.write(left + 2, top + 1, "> ", (HINT, BG, NO));
        let query_width = body_w.saturating_sub(6);
        let is_empty = search.query.is_empty();
        let shown = if is_empty {
            ellipsize(query, query_width)
        } else {
            let mut used = 0;
            let mut from = query.len();
            let graphemes: Vec<_> = graphemes(query).collect();
            for (part, cells) in graphemes.into_iter().rev() {
                if used + cells >= query_width {
                    break;
                }
                used += cells;
                from -= part.len();
            }
            query[from..].into()
        };
        s.write(
            left + 4,
            top + 1,
            &shown,
            (if is_empty { HINT } else { DEFAULT_FG }, BG, NO),
        );
        result.cursor = Some(Position::new(
            (left + 4 + if is_empty { 0 } else { width(&shown) }) as u16,
            (top + 1) as u16,
        ));
    }
    region.rule(&mut s, region.foot, None);
    if hint_rule > sep {
        region.rule(&mut s, hint_rule, None);
    }
    for (i, r) in collapsed.iter().chain(shown).enumerate() {
        paint_row(
            &mut s,
            left,
            body_top + i,
            body_w,
            front.id(),
            r,
            &mut result.hits,
        );
    }
    if let Some(note) = &front.stop {
        let note_y = hint_rule.saturating_sub(1);
        if note_y > sep + 1 {
            region.rule(&mut s, note_y - 1, None);
        }
        let label = format!("interrupt {} — why? ", layout::flat(&front.view["title"]));
        s.segments(
            left + 2,
            note_y,
            body_w.saturating_sub(3),
            &[
                layout::ink(label, HINT, NO),
                layout::ink(note, DEFAULT_FG, B),
                layout::ink("│", KEY, NO),
            ],
        );
    }
    let pairs = hint(
        front,
        others.iter().filter(|p| p.settlement.is_none()).count(),
    );
    let refs: Vec<_> = pairs
        .iter()
        .map(|(k, a)| (k.as_str(), a.as_str()))
        .collect();
    draw_hints(&mut s, left, hint_at, inner, &refs);
    let body_top = body_top + collapsed.len();
    if let Some(from) = plan.rows.iter().position(|r| r.log_search) {
        let to = from
            + plan.rows[from..]
                .iter()
                .take_while(|r| {
                    r.anchor
                        .as_ref()
                        .zip(plan.rows[from].anchor.as_ref())
                        .is_some_and(|(a, b)| a.node_id == b.node_id)
                })
                .count();
        let first = from.max(start);
        let last = to.min(start + visible);
        if first < last {
            scrollbar(
                &mut s,
                bar_x,
                body_top + first - start,
                last - first,
                to - from,
                first - from,
            );
        }
    } else if plan.rows.len() > visible {
        scrollbar(&mut s, bar_x, body_top, visible, plan.rows.len(), start);
    }
    region.border(&mut s, sep);
    result.offset = start;
    result.visible = visible;
    result.plan = Some(plan);
    result
}

/// The compact receipt paints on the transcript code paper; only its chip opens the viewer.
pub fn inline(area: Rect, buffer: &mut Buffer, pane: &Pane, palette: &dyn Palette) -> Option<Hit> {
    if area.is_empty() {
        return None;
    }
    let mut s = Surface {
        buffer,
        clip: area,
        palette,
        paper: "code-block-bg",
    };
    let label = ellipsize(
        if pane.settlement.is_some() {
            " Recorded "
        } else {
            " LIVE "
        },
        usize::from(area.width.saturating_sub(1)),
    );
    let sw = width(&label);
    let x = usize::from(area.x);
    let y = usize::from(area.y);
    let w = usize::from(area.width);
    let col = x + w.saturating_sub(sw + 1);
    let said = format!("LIVE {}", layout::flat(&pane.view["title"]));
    s.write(
        x,
        y,
        &ellipsize(&said, w.saturating_sub(sw + 2)),
        (DEFAULT_FG, BG, B),
    );
    s.write(col, y, &label, ("button-fg", "button-bg", NO));
    Some(Hit {
        area: rect(col, y, sw),
        id: pane.id().into(),
        action: Action::OpenViewer,
    })
}

pub fn panel(
    area: Rect,
    buffer: &mut Buffer,
    panes: &[Pane],
    state: &PanelState,
    palette: &dyn Palette,
    now: i64,
) -> PaintResult {
    let mut out = PaintResult::default();
    if area.is_empty() {
        return out;
    }
    let mut tabs = vec![];
    let owner = |p: &Pane| layout::flat(&p.view["extension"]);
    let panes: Vec<_> = panes
        .iter()
        .filter(|p| p.placement() == "panel" && p.settlement.is_none())
        .collect();
    for p in &panes {
        let key = owner(p);
        if !tabs.contains(&key) {
            tabs.push(key);
        }
    }
    let tab = state
        .tab
        .as_ref()
        .filter(|t| tabs.contains(t))
        .or_else(|| tabs.first());
    let shown: Vec<_> = panes
        .into_iter()
        .filter(|p| tabs.len() < 2 || tab.is_some_and(|t| owner(p) == *t))
        .collect();
    let selected = state
        .selected
        .as_deref()
        .filter(|id| shown.iter().any(|p| p.id() == *id))
        .or_else(|| shown.first().map(|p| p.id()));
    out.view_id = selected.map(str::to_owned);
    let mut s = Surface {
        buffer,
        clip: area,
        palette,
        paper: "terminal-bg",
    };
    let left = usize::from(area.x);
    let top = usize::from(area.y);
    let w = usize::from(area.width);
    let bottom = usize::from(area.bottom());
    let body_top = top + if tabs.len() >= 2 { 2 } else { 0 };
    let visible = bottom.saturating_sub(body_top);
    for y in top..bottom {
        s.fill(left, y, w, DEFAULT_FG);
        s.write(
            left,
            y,
            "│",
            (if state.focused { ACCENT } else { EDGE }, BG, NO),
        );
    }
    if tabs.len() >= 2 {
        let mut col = left + 2;
        for name in &tabs {
            let said = format!(
                " {} ",
                if name.is_empty() {
                    "Views"
                } else {
                    name.as_str()
                }
            );
            let label = ellipsize(&said, (left + w).saturating_sub(col + 1));
            let active = Some(name) == tab;
            s.write(
                col,
                top,
                &label,
                if active {
                    ("header-active-tab-fg", "header-active-tab-bg", B)
                } else {
                    (HINT, BG, NO)
                },
            );
            let n = width(&label);
            push_hit(&mut out.hits, col, top, n, "", Action::Tab(name.clone()));
            col += n + 1;
        }
    }
    enum Entry<'a> {
        Blank,
        Title(&'a Pane, bool),
        Body(&'a Pane, Box<Row>),
    }
    let mut entries = vec![];
    let mut selected_index = 0;
    for (i, pane) in shown.into_iter().enumerate() {
        if i > 0 {
            entries.push(Entry::Blank);
        }
        let open = !state.folded.contains(pane.id());
        if Some(pane.id()) == selected {
            selected_index = entries.len();
        }
        entries.push(Entry::Title(pane, open));
        if open {
            entries.extend(
                layout::plan(pane, w.saturating_sub(6).max(8), now)
                    .rows
                    .into_iter()
                    .map(|r| Entry::Body(pane, Box::new(r))),
            );
        }
    }
    let start = if selected_index < visible {
        0
    } else {
        selected_index
            .saturating_sub(visible / 3)
            .min(entries.len().saturating_sub(visible))
    };
    for (i, entry) in entries.into_iter().skip(start).take(visible).enumerate() {
        let y = body_top + i;
        match entry {
            Entry::Blank => {}
            Entry::Body(p, r) => paint_row(
                &mut s,
                left + 2,
                y,
                w.saturating_sub(3),
                p.id(),
                &r,
                &mut out.hits,
            ),
            Entry::Title(p, open) => {
                let (meta, tone) = summary(p);
                let title = layout::flat(&p.view["title"]);
                let chosen = Some(p.id()) == selected;
                let active = chosen && state.focused;
                let bg = if active { "header-active-tab-bg" } else { BG };
                let fg = if active {
                    "header-active-tab-fg"
                } else {
                    DEFAULT_FG
                };
                s.fill_rgb(
                    left + 1,
                    y,
                    w.saturating_sub(1),
                    s.color(DEFAULT_FG),
                    s.color(bg),
                );
                s.write(
                    left + 2,
                    y,
                    if open { "▾" } else { "▸" },
                    (
                        if active {
                            fg
                        } else if chosen {
                            ACCENT
                        } else {
                            KEY
                        },
                        bg,
                        NO,
                    ),
                );
                let meta_w = if meta != title {
                    width(&meta).min(w / 2)
                } else {
                    0
                };
                let title_w = w
                    .saturating_sub(5 + meta_w + if meta_w > 0 { 2 } else { 0 })
                    .max(1);
                s.write(left + 4, y, &ellipsize(&title, title_w), (fg, bg, B));
                if meta_w > 0 {
                    s.write(
                        left + w - meta_w - 1,
                        y,
                        &ellipsize(&meta, meta_w),
                        (if active { fg } else { layout::tone(tone, HINT) }, bg, NO),
                    );
                }
                push_hit(
                    &mut out.hits,
                    left + 1,
                    y,
                    w.saturating_sub(1),
                    p.id(),
                    Action::Fold,
                );
            }
        }
    }
    out
}
