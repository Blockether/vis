use crate::{
    Drawing,
    canvas::{
        Canvas, DOWN, LEFT, RIGHT, Row, Stroke, Tone, UP, label_lines, re, row, seg_clip, width,
    },
    graph::{Edge, Flow, Graph, Node},
};

struct BoxLine {
    text: String,
    tone: Tone,
    center: bool,
}

type BoxLines = Vec<Option<BoxLine>>;

fn box_lines(node: &Node, limit: usize) -> BoxLines {
    let mut lines: BoxLines = label_lines(&node.label, limit)
        .into_iter()
        .map(|text| {
            Some(BoxLine {
                text,
                tone: node.text_tone,
                center: true,
            })
        })
        .collect();
    for section in node.sections.iter().filter(|s| !s.is_empty()) {
        lines.push(None);
        for (text, tone) in section {
            lines.extend(label_lines(text, limit).into_iter().map(|text| {
                Some(BoxLine {
                    text,
                    tone: *tone,
                    center: false,
                })
            }));
        }
    }
    lines
}

fn box_width(lines: &BoxLines) -> usize {
    lines
        .iter()
        .flatten()
        .map(|l| width(&l.text))
        .max()
        .unwrap_or(1)
        .max(1)
        + 4
}

struct Item {
    rank: usize,
    width: usize,
    height: usize,
    row: usize,
    col: usize,
    dummy: Option<Stroke>,
    lines: BoxLines,
}

impl Item {
    fn minor(&self, vertical: bool) -> usize {
        if vertical { self.width } else { self.height }
    }
    fn major(&self, vertical: bool) -> usize {
        if vertical { self.height } else { self.width }
    }
    fn center_col(&self) -> isize {
        (self.col + (self.width - 1) / 2) as isize
    }
    fn center_row(&self) -> isize {
        (self.row + (self.height - 1) / 2) as isize
    }
}

fn visit(id: usize, adjacency: &[Vec<(usize, usize)>], state: &mut [u8], lanes: &mut [bool]) {
    state[id] = 1;
    for &(edge, to) in &adjacency[id] {
        match state[to] {
            1 => lanes[edge] = true,
            2 => (),
            _ => visit(to, adjacency, state, lanes),
        }
    }
    state[id] = 2;
}

fn cycle_edges(g: &Graph) -> Vec<bool> {
    let mut adjacency = vec![vec![]; g.nodes.len()];
    let mut lanes = vec![false; g.edges.len()];
    for (i, e) in g.edges.iter().enumerate() {
        if e.from == e.to {
            lanes[i] = true;
        } else {
            adjacency[e.from].push((i, e.to));
        }
    }
    let mut state = vec![0; g.nodes.len()];
    for id in 0..g.nodes.len() {
        if state[id] == 0 {
            visit(id, &adjacency, &mut state, &mut lanes);
        }
    }
    lanes
}

fn ranks(g: &Graph, edges: &[&Edge]) -> Vec<usize> {
    let mut ranks = vec![0; g.nodes.len()];
    for _ in 0..=g.nodes.len() {
        let mut dirty = false;
        for e in edges {
            if ranks[e.from] >= ranks[e.to] {
                ranks[e.to] = ranks[e.from] + 1;
                dirty = true;
            }
        }
        if !dirty {
            break;
        }
    }
    ranks
}

fn median2(values: impl IntoIterator<Item = isize>) -> Option<isize> {
    let mut values: Vec<_> = values.into_iter().collect();
    if values.is_empty() {
        return None;
    }
    values.sort_unstable();
    Some(values[values.len() / 2] + values[(values.len() - 1) / 2])
}

fn neighbors(n: usize, segments: &[Edge], down: bool) -> Vec<Vec<usize>> {
    let mut edges = vec![vec![]; n];
    for e in segments {
        if down {
            edges[e.to].push(e.from);
        } else {
            edges[e.from].push(e.to);
        }
    }
    edges
}

fn sweeps(n: usize, down: bool) -> Box<dyn Iterator<Item = (usize, usize)>> {
    if down {
        Box::new((1..n).map(|i| (i, i - 1)))
    } else {
        Box::new((0..n.saturating_sub(1)).rev().map(|i| (i, i + 1)))
    }
}

fn order_ranks(ranks: &mut [Vec<usize>], segments: &[Edge], item_count: usize) {
    let neighbors = [
        neighbors(item_count, segments, true),
        neighbors(item_count, segments, false),
    ];
    let mut lookup = vec![None; item_count];
    for pass in 0..4 {
        let down = pass % 2 == 0;
        for (at, reference) in sweeps(ranks.len(), down) {
            for (i, &key) in ranks[reference].iter().enumerate() {
                lookup[key] = Some(i as isize);
            }
            let mut keys: Vec<_> = ranks[at]
                .iter()
                .enumerate()
                .map(|(i, &key)| {
                    let m = median2(
                        neighbors[pass % 2][key]
                            .iter()
                            .filter_map(|&near| lookup[near]),
                    )
                    .unwrap_or(2 * i as isize);
                    (key, m)
                })
                .collect();
            keys.sort_by_key(|(_, m)| *m);
            ranks[at] = keys.into_iter().map(|(key, _)| key).collect();
            for &key in &ranks[reference] {
                lookup[key] = None;
            }
        }
    }
}

fn pack(keys: &[usize], sizes: &[isize], wants: &[isize], gap: isize) -> Vec<isize> {
    let mut out: Vec<isize> = Vec::new();
    for (i, &want) in wants.iter().enumerate() {
        out.push(if i == 0 {
            want
        } else {
            want.max(out[i - 1] + sizes[keys[i - 1]] + gap)
        });
    }
    for i in (0..keys.len().saturating_sub(1)).rev() {
        let limit = out[i + 1] - gap - sizes[keys[i]];
        out[i] = wants[i].max(out[i].min(limit));
    }
    out
}

fn place(
    ranks: &[Vec<usize>],
    segments: &[Edge],
    boxes: &[isize],
    sizes: &[isize],
    gap: isize,
) -> Vec<usize> {
    let neighbors = [
        neighbors(sizes.len(), segments, true),
        neighbors(sizes.len(), segments, false),
    ];
    let mut positions = vec![0; sizes.len()];
    for keys in ranks {
        let mut at = 0;
        for &key in keys {
            positions[key] = at;
            at += sizes[key] + gap;
        }
    }
    let port = |key: usize| (boxes[key] - 1) / 2;
    for pass in 0..4 {
        for (at, _) in sweeps(ranks.len(), pass % 2 == 0) {
            let keys = &ranks[at];
            let wants: Vec<_> = keys
                .iter()
                .map(|&key| {
                    median2(
                        neighbors[pass % 2][key]
                            .iter()
                            .map(|&near| positions[near] + port(near)),
                    )
                    .map_or(positions[key], |value| {
                        (value + 1).div_euclid(2) - port(key)
                    })
                })
                .collect();
            for (&key, at) in keys.iter().zip(pack(keys, sizes, &wants, gap)) {
                positions[key] = at;
            }
        }
    }
    let lowest = positions.iter().copied().min().unwrap_or_default();
    positions
        .into_iter()
        .map(|at| (at - lowest) as usize)
        .collect()
}

struct Layout<'a> {
    flow: Flow,
    items: Vec<Item>,
    segments: Vec<Edge>,
    lane_edges: Vec<&'a Edge>,
    rows: usize,
    cols: usize,
    lane_base: usize,
}

fn layer(g: &Graph, flow: Flow, limit: usize) -> Layout<'_> {
    let lane = cycle_edges(g);
    let (lane_edges, flow_edges): (Vec<_>, Vec<_>) =
        g.edges.iter().enumerate().partition(|(i, _)| lane[*i]);
    let lane_edges: Vec<_> = lane_edges.into_iter().map(|(_, e)| e).collect();
    let flow_edges: Vec<_> = flow_edges.into_iter().map(|(_, e)| e).collect();
    let mut items: Vec<_> = g
        .nodes
        .iter()
        .zip(ranks(g, &flow_edges))
        .map(|(node, rank)| {
            let lines = box_lines(node, limit);
            Item {
                rank,
                width: box_width(&lines),
                height: lines.len() + 2,
                row: 0,
                col: 0,
                dummy: None,
                lines,
            }
        })
        .collect();
    let mut segments = Vec::new();
    for e in flow_edges {
        let from_rank = items[e.from].rank;
        let to_rank = items[e.to].rank;
        let mut from = e.from;
        for rank in from_rank + 1..=to_rank {
            let to = if rank == to_rank {
                e.to
            } else {
                let i = items.len();
                items.push(Item {
                    rank,
                    width: 1,
                    height: 1,
                    row: 0,
                    col: 0,
                    dummy: Some(e.style),
                    lines: Vec::new(),
                });
                i
            };
            segments.push(Edge {
                from,
                to,
                label: if from == e.from {
                    e.label.clone()
                } else {
                    String::new()
                },
                style: e.style,
                head: if to == e.to { e.head } else { None },
                tail: if from == e.from { e.tail } else { None },
            });
            from = to;
        }
    }
    let count = items.iter().map(|i| i.rank).max().unwrap_or_default() + 1;
    let mut rank_items = vec![vec![]; count];
    for (i, item) in items.iter().enumerate() {
        rank_items[item.rank].push(i);
    }
    order_ranks(&mut rank_items, &segments, items.len());
    let vertical = flow.vertical();
    let boxes: Vec<_> = items.iter().map(|i| i.minor(vertical) as isize).collect();
    let mut sizes = boxes.clone();
    let mut band_labels = vec![0; count + 1];
    for e in &segments {
        if !e.label.is_empty() {
            let w = width(&e.label);
            band_labels[items[e.from].rank + 1] = band_labels[items[e.from].rank + 1].max(w);
            if vertical {
                sizes[e.from] = sizes[e.from].max(boxes[e.from] + w as isize + 2);
            }
        }
    }
    let positions = place(
        &rank_items,
        &segments,
        &boxes,
        &sizes,
        if vertical { 3 } else { 1 },
    );
    let rank_major: Vec<_> = rank_items
        .iter()
        .map(|keys| {
            keys.iter()
                .map(|&k| items[k].major(vertical))
                .max()
                .unwrap_or(1)
        })
        .collect();
    let bands: Vec<_> = band_labels
        .into_iter()
        .enumerate()
        .map(|(rank, label)| {
            if rank == 0 || rank == count {
                if lane_edges.is_empty() { 0 } else { 2 }
            } else if vertical {
                if label > 0 { 4 } else { 3 }
            } else if label > 0 {
                label + 6
            } else {
                5
            }
        })
        .collect();
    let mut start = bands[0];
    let starts: Vec<_> = (0..count)
        .map(|rank| {
            let at = start;
            start += rank_major[rank] + bands[rank + 1];
            at
        })
        .collect();
    let major = start;
    let minor = boxes
        .iter()
        .zip(&positions)
        .map(|(&b, &at)| b as usize + at)
        .max()
        .unwrap_or(1);
    let extra = if lane_edges.is_empty() {
        0
    } else {
        2 * lane_edges.len() + 1
    };
    for (i, item) in items.iter_mut().enumerate() {
        let span = rank_major[item.rank];
        let own = item.major(vertical);
        let mut at = starts[item.rank]
            + if item.dummy.is_some() {
                0
            } else {
                (span - own) / 2
            };
        let own = if item.dummy.is_some() { span } else { own };
        if !flow.forwards() {
            at = major - at - own;
        }
        if vertical {
            item.row = at;
            item.col = positions[i];
            item.height = own;
        } else {
            item.row = positions[i];
            item.col = at;
            item.width = own;
        }
    }
    Layout {
        flow,
        items,
        segments,
        lane_edges,
        rows: if vertical { major } else { minor + extra },
        cols: if vertical { minor + extra } else { major },
        lane_base: minor,
    }
}

#[derive(Clone, Copy)]
struct Port {
    source: isize,
    target: isize,
    from_minor: isize,
    to_minor: isize,
}

impl Layout<'_> {
    fn ports(&self, e: &Edge) -> Port {
        let a = &self.items[e.from];
        let b = &self.items[e.to];
        let forward = self.flow.forwards();
        let (source, target, from_minor, to_minor) = if self.flow.vertical() {
            (
                if forward {
                    (a.row + a.height) as isize
                } else {
                    a.row as isize - 1
                },
                if forward {
                    b.row as isize - 1
                } else {
                    (b.row + b.height) as isize
                },
                a.center_col(),
                b.center_col(),
            )
        } else {
            (
                if forward {
                    (a.col + a.width) as isize
                } else {
                    a.col as isize - 1
                },
                if forward {
                    b.col as isize - 1
                } else {
                    (b.col + b.width) as isize
                },
                a.center_row(),
                b.center_row(),
            )
        };
        Port {
            source,
            target,
            from_minor,
            to_minor,
        }
    }
}

struct Painter {
    canvas: Canvas,
    vertical: bool,
}

impl Painter {
    fn cell(&self, major: isize, minor: isize) -> (usize, usize) {
        if self.vertical {
            (major as usize, minor as usize)
        } else {
            (minor as usize, major as usize)
        }
    }

    fn glyph(&mut self, major: isize, minor: isize, marker: &str) {
        let (r, c) = self.cell(major, minor);
        self.canvas.put(r, c, marker, Tone::None);
    }

    fn wire(&mut self, major: isize, minor: isize, bits: u8, style: Stroke) {
        let (r, c) = self.cell(major, minor);
        self.canvas.line(r, c, bits, style, Tone::None);
    }

    fn line(&mut self, fixed: isize, from: isize, to: isize, along_major: bool, style: Stroke) {
        let (before, after) = if along_major == self.vertical {
            (UP, DOWN)
        } else {
            (LEFT, RIGHT)
        };
        let (a, b) = (from.min(to), from.max(to));
        for i in a..=b {
            let bits = if i > a || a == b { before } else { 0 } | if i < b { after } else { 0 };
            if along_major {
                self.wire(i, fixed, bits, style);
            } else {
                self.wire(fixed, i, bits, style);
            }
        }
    }

    fn label_free(&self, r: isize, c: isize, len: isize) -> bool {
        let free = |c| self.canvas.free(r as usize, c as usize);
        (c..c + len).all(free)
            && [c - 1, c + len]
                .into_iter()
                .all(|c| !self.canvas.has_cell(r as usize, c as usize) || free(c))
    }

    fn segment(&mut self, layout: &Layout<'_>, e: &Edge) {
        let Port {
            source,
            target,
            from_minor,
            to_minor,
        } = layout.ports(e);
        let forward = layout.flow.forwards();
        let step = if forward { 1 } else { -1 };
        let label = !e.label.is_empty();
        let channel = if self.vertical || !label {
            target - step
        } else {
            source + step
        };
        self.line(from_minor, source, channel, true, e.style);
        if from_minor != to_minor {
            self.line(channel, from_minor, to_minor, false, e.style);
        }
        self.line(to_minor, channel, target, true, e.style);
        if !self.vertical && label {
            let text = format!(" {} ", e.label);
            let w = width(&text) as isize;
            let low = channel.min(target) + 1;
            let high = channel.max(target) - 1;
            let wanted = if forward {
                channel + 2
            } else {
                channel - 2 - w
            };
            self.glyph(low.max(wanted.min(high - w + 1)), to_minor, &text);
        }
        if let Some(head) = e.head {
            self.glyph(target, to_minor, head.glyph(layout.flow));
        }
        if let Some(tail) = e.tail {
            self.glyph(source, from_minor, tail.glyph(layout.flow.reversed()));
        }
        if self.vertical && label {
            let w = width(&e.label) as isize;
            let left = from_minor - 2 - w;
            let right = from_minor + 2;
            let sides = if to_minor < from_minor {
                [left, right]
            } else {
                [right, left]
            };
            for r in [source, source + step] {
                for c in sides {
                    if self.label_free(r, c, w) {
                        self.glyph(r, c, &e.label);
                        return;
                    }
                }
            }
        }
    }

    fn lane(&mut self, layout: &Layout<'_>, e: &Edge, lane: isize) {
        let Port {
            source,
            target,
            from_minor,
            to_minor,
        } = layout.ports(e);
        let forward = layout.flow.forwards();
        let join = target - if forward { 1 } else { -1 };
        self.line(source, from_minor, lane, false, e.style);
        let incoming = match (self.vertical, forward) {
            (true, true) => UP,
            (true, false) => DOWN,
            (false, true) => LEFT,
            (false, false) => RIGHT,
        };
        self.wire(source, from_minor, incoming, e.style);
        self.line(lane, source, join, true, e.style);
        self.line(join, lane, to_minor, false, e.style);
        self.line(to_minor, join, target, true, e.style);
        if let Some(head) = e.head {
            self.glyph(target, to_minor, head.glyph(layout.flow));
        }
        if !e.label.is_empty() {
            let text = format!(" {} ", e.label);
            if self.vertical {
                self.glyph(source, from_minor + 2, &text);
            } else {
                self.glyph(source.min(target) + 2, lane, &text);
            }
        }
    }
}

fn draw_box(canvas: &mut Canvas, node: &Node, item: &Item) {
    let (r, c, w, h) = (item.row, item.col, item.width, item.height);
    let [tl, tr, bl, br] = node.shape.corners();
    for (rr, a, b) in [(r, tl, tr), (r + h - 1, bl, br)] {
        canvas.put(rr, c, a, node.tone);
        canvas.put(rr, c + 1, &"─".repeat(w - 2), node.tone);
        canvas.put(rr, c + w - 1, b, node.tone);
    }
    for (i, line) in item.lines.iter().enumerate() {
        let rr = r + i + 1;
        if let Some(line) = line {
            canvas.put(rr, c + 1, &" ".repeat(w - 2), Tone::None);
            canvas.put(rr, c, "│", node.tone);
            canvas.put(rr, c + w - 1, "│", node.tone);
            let pad = if line.center {
                (w - 2).saturating_sub(width(&line.text)) / 2
            } else {
                1
            };
            canvas.put(rr, c + 1 + pad, &line.text, line.tone);
        } else {
            canvas.put(rr, c, "├", node.tone);
            canvas.put(rr, c + 1, &"─".repeat(w - 2), node.tone);
            canvas.put(rr, c + w - 1, "┤", node.tone);
        }
    }
}

fn draw(g: &Graph, layout: &Layout<'_>) -> Vec<Row> {
    let mut painter = Painter {
        canvas: Canvas::new(layout.rows, layout.cols),
        vertical: layout.flow.vertical(),
    };
    for (id, item) in layout.items.iter().enumerate() {
        if let Some(stroke) = item.dummy {
            let (major, minor) = if painter.vertical {
                (item.row, item.col)
            } else {
                (item.col, item.row)
            };
            painter.line(
                minor as isize,
                major as isize,
                (major + item.major(painter.vertical) - 1) as isize,
                true,
                stroke,
            );
        } else {
            draw_box(&mut painter.canvas, &g.nodes[id], item);
        }
    }
    for (i, edge) in layout.lane_edges.iter().enumerate() {
        painter.lane(layout, edge, (layout.lane_base + 1 + 2 * i) as isize);
    }
    for edge in &layout.segments {
        painter.segment(layout, edge);
    }
    painter.canvas.rows()
}

fn flatten(s: &str) -> String {
    re!(r"\s*\n\s*").replace_all(s, " ").into_owned()
}

fn stacked(g: &Graph, cols: usize) -> Vec<Row> {
    let mut out = Vec::new();
    for (i, node) in g.nodes.iter().enumerate() {
        let lines = box_lines(node, cols - 4);
        let inner = box_width(&lines) - 2;
        let tone = if node.tone == Tone::None {
            Tone::Chrome
        } else {
            node.tone
        };
        let bar = "─".repeat(inner);
        let [tl, tr, bl, br] = node.shape.corners();
        out.push(vec![
            (tl.into(), tone),
            (bar.clone(), tone),
            (tr.into(), tone),
        ]);
        for line in lines {
            if let Some(line) = line {
                let room = inner.saturating_sub(width(&line.text));
                let pad = if line.center { room / 2 } else { 1 };
                out.push(vec![
                    ("│".into(), tone),
                    (" ".repeat(pad), Tone::None),
                    (line.text, line.tone),
                    (" ".repeat(room.saturating_sub(pad)), Tone::None),
                    ("│".into(), tone),
                ]);
            } else {
                out.push(vec![
                    ("├".into(), tone),
                    (bar.clone(), tone),
                    ("┤".into(), tone),
                ]);
            }
        }
        out.push(vec![(bl.into(), tone), (bar, tone), (br.into(), tone)]);
        for e in g.edges.iter().filter(|e| e.from == i) {
            let target = &g.nodes[e.to];
            let line = format!(
                "{}{}{} ",
                if e.tail.is_some() { "←" } else { "" },
                if e.style == Stroke::Dotted {
                    "··"
                } else {
                    "──"
                },
                if e.head.is_some() { "▶" } else { "─" }
            );
            let label = if e.label.is_empty() {
                String::new()
            } else {
                format!("  {}", flatten(&e.label))
            };
            out.push(row(seg_clip(
                vec![
                    ("  ".into(), Tone::None),
                    (line, target.tone),
                    (flatten(&target.label), target.text_tone),
                    (label, Tone::Chrome),
                ],
                cols,
            )));
        }
    }
    out
}

pub(crate) fn fit(g: &Graph, cols: usize) -> Drawing {
    if g.nodes.is_empty() {
        return Err("no nodes".into());
    }
    if g.nodes.len() > 64 {
        return Err(format!("too many nodes: {} > 64", g.nodes.len()));
    }
    if g.edges.len() > 256 {
        return Err(format!("too many links: {} > 256", g.edges.len()));
    }
    let fallback = if g.flow.vertical() {
        Flow::Right
    } else {
        Flow::Down
    };
    let mut narrowest = usize::MAX;
    for flow in [g.flow, fallback] {
        for limit in [28, 20, 14, 10] {
            let layout = layer(g, flow, limit);
            if layout.cols <= cols {
                let rows = draw(g, &layout);
                if !rows.is_empty() && rows.iter().all(|r| crate::canvas::row_width(r) <= cols) {
                    return Ok((rows, None));
                }
            }
            narrowest = narrowest.min(layout.cols);
        }
    }
    if cols >= 12 {
        Ok((stacked(g, cols), None))
    } else {
        Err(format!("too wide: {narrowest} > {cols} cols"))
    }
}
