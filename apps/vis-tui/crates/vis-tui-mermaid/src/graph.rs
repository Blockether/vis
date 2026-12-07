use std::collections::{HashMap, HashSet};

use crate::{
    Drawing, Source,
    canvas::{Stroke, Tone, clean_label, re},
    graph_layout,
};

#[derive(Clone, Copy, Default, PartialEq, Eq)]
pub(crate) enum Flow {
    #[default]
    Down,
    Up,
    Right,
    Left,
}

impl Flow {
    pub(crate) fn vertical(self) -> bool {
        matches!(self, Self::Up | Self::Down)
    }

    pub(crate) fn forwards(self) -> bool {
        matches!(self, Self::Down | Self::Right)
    }

    pub(crate) fn reversed(self) -> Self {
        match self {
            Self::Down => Self::Up,
            Self::Up => Self::Down,
            Self::Right => Self::Left,
            Self::Left => Self::Right,
        }
    }
}

pub(crate) fn flow_in(args: &str, lines: &[&str]) -> Flow {
    let direction = re!(r"(?i)\b(TD|TB|BT|LR|RL)\b")
        .find(args)
        .map(|p| p.as_str())
        .or_else(|| {
            lines.iter().find_map(|line| {
                re!(r"(?i)^direction\s+(TD|TB|BT|LR|RL)\b")
                    .captures(line.trim())
                    .and_then(|p| p.get(1))
                    .map(|m| m.as_str())
            })
        });
    match direction.map(str::to_ascii_uppercase).as_deref() {
        Some("BT") => Flow::Up,
        Some("LR") => Flow::Right,
        Some("RL") => Flow::Left,
        _ => Flow::Down,
    }
}

#[derive(Clone, Copy, Default, PartialEq, Eq)]
pub(crate) enum Shape {
    #[default]
    Rect,
    Round,
    Stadium,
    Diamond,
}

impl Shape {
    pub(crate) fn corners(self) -> [&'static str; 4] {
        match self {
            Self::Round | Self::Stadium => ["╭", "╮", "╰", "╯"],
            Self::Diamond => ["/", "\\", "\\", "/"],
            Self::Rect => ["┌", "┐", "└", "┘"],
        }
    }
}

fn named_shape(name: &str) -> Shape {
    match name {
        "diamond" | "diam" | "decision" | "question" | "hex" | "hexagon" | "prepare" => {
            Shape::Diamond
        }
        "stadium" | "pill" | "terminal" | "input" | "output" => Shape::Stadium,
        "circle" | "circ" | "sm-circ" | "small-circle" | "start" | "dbl-circ" | "double-circle"
        | "fr-circ" | "stop" | "f-circ" | "junction" | "filled-circle" | "cross-circ"
        | "summary" | "rounded" | "event" | "cyl" | "cylinder" | "database" | "db" | "h-cyl"
        | "das" | "lin-cyl" | "disk" | "flag" | "odd" | "refdoc" | "action" => Shape::Round,
        _ => Shape::Rect,
    }
}

pub(crate) struct Node {
    pub(crate) id: String,
    pub(crate) label: String,
    pub(crate) shape: Shape,
    pub(crate) tone: Tone,
    pub(crate) text_tone: Tone,
    pub(crate) sections: Vec<Vec<(String, Tone)>>,
    pub(crate) class: Option<String>,
}

#[derive(Clone, Copy, Default)]
pub(crate) enum Marker {
    #[default]
    Arrow,
    Circle,
    Cross,
    Triangle,
    Diamond,
    HollowDiamond,
}

impl Marker {
    pub(crate) fn glyph(self, flow: Flow) -> &'static str {
        match self {
            Self::Arrow => match flow {
                Flow::Down => "▼",
                Flow::Up => "▲",
                Flow::Right => "▶",
                Flow::Left => "◀",
            },
            Self::Circle => "○",
            Self::Cross => "✕",
            Self::Triangle => match flow {
                Flow::Down => "▽",
                Flow::Up => "△",
                Flow::Right => "▷",
                Flow::Left => "◁",
            },
            Self::Diamond => "◆",
            Self::HollowDiamond => "◇",
        }
    }
}

#[derive(Clone)]
pub(crate) struct Edge {
    pub(crate) from: usize,
    pub(crate) to: usize,
    pub(crate) label: String,
    pub(crate) style: Stroke,
    pub(crate) head: Option<Marker>,
    pub(crate) tail: Option<Marker>,
}

#[derive(Default)]
pub(crate) struct Graph {
    pub(crate) flow: Flow,
    pub(crate) nodes: Vec<Node>,
    pub(crate) edges: Vec<Edge>,
    ids: HashMap<String, usize>,
    styles: HashMap<String, String>,
    pub(crate) class_styles: HashMap<String, String>,
    node_classes: HashMap<String, String>,
}

impl Graph {
    pub(crate) fn node(&mut self, id: &str) -> usize {
        *self.ids.entry(id.into()).or_insert_with(|| {
            let index = self.nodes.len();
            self.nodes.push(Node {
                id: id.into(),
                label: id.into(),
                shape: Shape::Rect,
                tone: Tone::None,
                text_tone: Tone::None,
                sections: Vec::new(),
                class: None,
            });
            index
        })
    }

    pub(crate) fn ensure(&mut self, id: &str, shape: Shape) -> usize {
        if let Some(&i) = self.ids.get(id) {
            return i;
        }
        let i = self.node(id);
        self.nodes[i].shape = shape;
        i
    }

    pub(crate) fn style(&mut self, statement: &str, generic: bool) -> bool {
        let parts = if generic {
            re!(r#"(?i)^(style|classdef|class|cssclass)\s+("[^"]*"|\S+)\s*(.*)$"#)
        } else {
            re!(r"(?i)^(style|classdef|class)\s+(\S+)\s*(.*)$")
        }
        .captures(statement);
        let Some(p) = parts else {
            return false;
        };
        let list = if generic {
            p[2].replace('"', "")
        } else {
            p[2].into()
        };
        let val = &p[3];
        match p[1].to_ascii_lowercase().as_str() {
            "style" => {
                self.styles.insert(list, val.into());
            }
            "classdef" => {
                for name in list.split(',') {
                    self.class_styles.insert(name.trim().into(), val.into());
                }
            }
            _ => {
                if generic && (val.is_empty() || val.contains(['{', '[', '~', '(', ':'])) {
                    return false;
                }
                for node in list.split(',') {
                    self.node_classes
                        .insert(node.trim().into(), val.trim().into());
                }
            }
        }
        true
    }

    pub(crate) fn apply_styles(&mut self) {
        for node in &mut self.nodes {
            let styles = [
                Some("default"),
                node.class.as_deref(),
                self.node_classes.get(&node.id).map(String::as_str),
            ]
            .into_iter()
            .flatten()
            .filter_map(|name| self.class_styles.get(name))
            .chain(self.styles.get(&node.id));
            for style in styles {
                let (border, text) = style_tones(style);
                if let Some(tone) = border {
                    node.tone = tone;
                }
                if let Some(tone) = text {
                    node.text_tone = tone;
                }
            }
        }
    }

    pub(crate) fn drop_groups(&mut self, groups: &HashSet<String>) {
        let mut indices = vec![None; self.nodes.len()];
        let mut n = 0;
        self.nodes.retain(|node| {
            if groups.contains(&node.id) {
                return false;
            }
            indices[self.ids[&node.id]] = Some(n);
            n += 1;
            true
        });
        self.ids = self
            .nodes
            .iter()
            .enumerate()
            .map(|(i, node)| (node.id.clone(), i))
            .collect();
        self.edges.retain_mut(|edge| {
            if let (Some(a), Some(b)) = (indices[edge.from], indices[edge.to]) {
                edge.from = a;
                edge.to = b;
                true
            } else {
                false
            }
        });
    }

    pub(crate) fn add_note(&mut self, target: Option<&str>, text: &str) {
        let id = self.node(&format!("\0note-{}", self.nodes.len()));
        let note = &mut self.nodes[id];
        note.label = clean_label(text);
        note.shape = Shape::Round;
        note.tone = Tone::Yellow;
        note.text_tone = Tone::Yellow;
        if let Some(target) = target {
            let from = self.node(target);
            self.edges.push(Edge {
                from,
                to: id,
                label: String::new(),
                style: Stroke::Dotted,
                head: None,
                tail: None,
            });
        }
    }
}

pub(crate) fn style_tones(style: &str) -> (Option<Tone>, Option<Tone>) {
    let props: HashMap<_, _> = style
        .split([',', ';'])
        .filter_map(|s| s.split_once(':'))
        .map(|(k, v)| (k.trim().to_ascii_lowercase(), v.trim()))
        .collect();
    let tone = |key| props.get(key).and_then(|s| colour_tone(s));
    (tone("stroke").or_else(|| tone("fill")), tone("color"))
}

pub(crate) fn colour_tone(raw: &str) -> Option<Tone> {
    let color = raw
        .trim()
        .to_ascii_lowercase()
        .replace([';', '\'', '"'], "");
    use Tone::*;
    if let Some(hex) = color.strip_prefix('#')
        && hex.bytes().all(|b| b.is_ascii_hexdigit())
    {
        let parse = |s| u8::from_str_radix(s, 16).ok().map(f64::from);
        let rgb = match hex.len() {
            3 | 4 => [
                parse(&hex[..1])? * 17.0,
                parse(&hex[1..2])? * 17.0,
                parse(&hex[2..3])? * 17.0,
            ],
            6 | 8 => [parse(&hex[..2])?, parse(&hex[2..4])?, parse(&hex[4..6])?],
            _ => return Option::None,
        };
        return rgb_tone(rgb);
    }
    if color.starts_with("rgb") {
        let mut nums = re!(r"[0-9.]+")
            .find_iter(&color)
            .filter_map(|m| m.as_str().parse::<f64>().ok());
        return rgb_tone([nums.next()?, nums.next()?, nums.next()?]);
    }
    Some(match color.as_str() {
        "red" | "darkred" | "crimson" | "maroon" | "firebrick" => Red,
        "tomato" | "orange" | "darkorange" | "coral" | "brown" | "chocolate" => Orange,
        "gold" | "yellow" | "khaki" | "olive" => Yellow,
        "green" | "lime" | "darkgreen" | "lightgreen" | "seagreen" | "forestgreen"
        | "limegreen" => Green,
        "teal" | "cyan" | "aqua" | "turquoise" | "darkcyan" => Cyan,
        "blue" | "navy" | "royalblue" | "steelblue" | "lightblue" | "skyblue" | "dodgerblue"
        | "darkblue" => Blue,
        "purple" | "violet" | "magenta" | "fuchsia" | "pink" | "hotpink" | "orchid" | "indigo"
        | "plum" | "lavender" => Purple,
        _ => return Option::None,
    })
}

fn rgb_tone(rgb: [f64; 3]) -> Option<Tone> {
    let [r, g, b] = rgb.map(|v| v / 255.0);
    let hi = r.max(g).max(b);
    let lo = r.min(g).min(b);
    let light = (hi + lo) / 2.0;
    let delta = hi - lo;
    let sat = if delta == 0.0 {
        0.0
    } else {
        delta / (1.0 - (2.0 * light - 1.0).abs())
    };
    if !(delta > 0.08 && sat > 0.2 && light > 0.12 && light < 0.95) {
        return None;
    }
    let hue = 60.0
        * if hi == r {
            ((g - b) / delta).rem_euclid(6.0)
        } else if hi == g {
            (b - r) / delta + 2.0
        } else {
            (r - g) / delta + 4.0
        };
    Some(if !(15.0..345.0).contains(&hue) {
        Tone::Red
    } else if hue < 42.0 {
        Tone::Orange
    } else if hue < 70.0 {
        Tone::Yellow
    } else if hue < 160.0 {
        Tone::Green
    } else if hue < 200.0 {
        Tone::Cyan
    } else if hue < 255.0 {
        Tone::Blue
    } else {
        Tone::Purple
    })
}

pub(crate) fn statements(lines: impl IntoIterator<Item = impl AsRef<str>>) -> Vec<String> {
    let mut list = Vec::new();
    let mut lines = lines.into_iter();
    while let Some(line) = lines.next() {
        let mut joined = line.as_ref().to_owned();
        if joined.bytes().filter(|b| *b == b'"').count() % 2 == 1 {
            for more in lines.by_ref() {
                joined.push('\n');
                joined.push_str(more.as_ref());
                if more.as_ref().bytes().filter(|b| *b == b'"').count() % 2 == 1 {
                    break;
                }
            }
        }
        let text = joined.split_once("%%").map_or(joined.as_str(), |(t, _)| t);
        let mut depth: usize = 0;
        let mut quoted = false;
        let mut start = 0;
        for (i, ch) in text.char_indices() {
            if ch == '"' {
                quoted = !quoted;
            }
            if quoted {
                continue;
            }
            match ch {
                '[' | '(' | '{' => depth += 1,
                ']' | ')' | '}' => depth = depth.saturating_sub(1),
                ';' if depth == 0 => {
                    let s = text[start..i].trim();
                    if !s.is_empty() {
                        list.push(s.into());
                    }
                    start = i + 1;
                }
                _ => {}
            }
        }
        let tail = text[start..].trim();
        if !tail.is_empty() {
            list.push(tail.into());
        }
    }
    list
}

pub(crate) fn normalize_links(text: &str) -> String {
    let text = re!(r"\s[A-Za-z0-9_]+@([-=.~<ox])").replace_all(text, " $1");
    let text = re!(r"-\.\s+(\S.*?)\s+\.-([->ox]?)").replace_all(&text, "-.-$2|$1|");
    re!(r"(?:-{2,}|={2,})\s+(\S.*?)\s+(-{2,}|={2,})([->ox]?)([^-=>]|$)")
        .replace_all(&text, "$2$3|$1|$4")
        .into_owned()
}

fn id_match(text: &str) -> Option<&str> {
    re!(r"^[\pL\pN_](?:[\pL\pN_.-]*[\pL\pN_])?")
        .find(text)
        .map(|m| m.as_str())
}

fn read_label<'a>(tail: &'a str, open: &str, close: &str) -> Option<(&'a str, &'a str)> {
    let after = tail.strip_prefix(open)?;
    if let Some(body) = after.trim_start().strip_prefix('"') {
        let (label, rest) = body.split_once('"')?;
        Some((label, rest.trim_start().strip_prefix(close)?))
    } else {
        after.split_once(close)
    }
}

fn read_node<'a>(text: &'a str, graph: &mut Graph) -> Option<(usize, &'a str)> {
    let id = id_match(text)?;
    let mut tail = &text[id.len()..];
    let n = graph.node(id);
    let node = &mut graph.nodes[n];
    if let Some(body) = tail.strip_prefix("@{") {
        let (raw, rest) = body.split_once('}')?;
        for p in re!(r#"([A-Za-z]+)\s*:\s*("[^"]*"|[^,]+)"#).captures_iter(raw) {
            let value = clean_label(&p[2]);
            match p[1].to_ascii_lowercase().as_str() {
                "shape" => node.shape = named_shape(&value),
                "label" if !value.is_empty() => node.label = value,
                _ => {}
            }
        }
        tail = rest;
    } else {
        let forms = [
            ("(((", ")))", Shape::Round),
            ("([", "])", Shape::Stadium),
            ("[[", "]]", Shape::Rect),
            ("[(", ")]", Shape::Round),
            ("((", "))", Shape::Round),
            ("{{", "}}", Shape::Diamond),
            ("[/", "/]", Shape::Rect),
            ("[\\", "\\]", Shape::Rect),
            ("[/", "\\]", Shape::Rect),
            ("[\\", "/]", Shape::Rect),
            ("[", "]", Shape::Rect),
            ("(", ")", Shape::Round),
            ("{", "}", Shape::Diamond),
            (">", "]", Shape::Round),
        ];
        if let Some((label, shape, next)) = forms.iter().find_map(|(a, b, shape)| {
            read_label(tail, a, b).map(|(label, next)| (label, shape, next))
        }) {
            let label = clean_label(label);
            if !label.is_empty() {
                node.label = label;
            }
            node.shape = *shape;
            tail = next;
        } else if forms.iter().any(|(a, _, _)| tail.starts_with(a)) {
            return None;
        }
    }
    if let Some(parts) = re!(r"^:::([A-Za-z0-9_-]+)").captures(tail) {
        node.class = Some(parts[1].into());
        tail = &tail[parts[0].len()..];
    }
    Some((n, tail))
}

fn node_list<'a>(mut text: &'a str, graph: &mut Graph) -> Option<(Vec<usize>, &'a str)> {
    let mut out = Vec::new();
    loop {
        let (node, tail) = read_node(text.trim_start(), graph)?;
        out.push(node);
        let tail = tail.trim_start();
        if let Some(rest) = tail.strip_prefix('&') {
            text = rest;
        } else {
            return Some((out, tail));
        }
    }
}

fn edge_marker(ch: char) -> Marker {
    match ch {
        'o' => Marker::Circle,
        'x' => Marker::Cross,
        _ => Marker::Arrow,
    }
}

pub(crate) fn parse(statement: &str, graph: &mut Graph) -> Option<()> {
    let (mut prev, mut text) = node_list(statement, graph)?;
    while !text.is_empty() {
        let p = re!(r"^(~{3,}|[-.=<>xo]{2,})(?:\|([^|]*)\|)?").captures(text)?;
        let token = &p[1];
        if !token.contains(['-', '.', '=', '~']) {
            return None;
        }
        let style = if token.contains('.') {
            Stroke::Dotted
        } else if token.contains('=') {
            Stroke::Thick
        } else {
            Stroke::Solid
        };
        let head = token
            .chars()
            .last()
            .filter(|c| ['>', 'o', 'x'].contains(c))
            .map(edge_marker);
        let tail = token
            .chars()
            .next()
            .filter(|c| ['<', 'o', 'x'].contains(c))
            .map(edge_marker);
        let label = clean_label(p.get(2).map_or("", |m| m.as_str()));
        let (nodes, rest) = node_list(&text[p[0].len()..], graph)?;
        if !token.starts_with('~') {
            for &from in &prev {
                for &to in &nodes {
                    graph.edges.push(Edge {
                        from,
                        to,
                        label: label.clone(),
                        style,
                        head,
                        tail,
                    });
                }
            }
        }
        prev = nodes;
        text = rest;
    }
    Some(())
}

fn skip_blocks(lines: &[&str]) -> Vec<String> {
    let mut out = Vec::new();
    let mut lines = lines.iter();
    while let Some(line) = lines.next() {
        let t = line.trim();
        if re!(r"(?i)^accdescr\s*\{").is_match(t) {
            if !line.contains('}') {
                lines.by_ref().find(|line| line.contains('}'));
            }
        } else if let Some(p) = re!(r"^json\s+([^@\s]+)@\{").captures(t) {
            out.push(format!("{}[{}]", &p[1], &p[1]));
            lines
                .by_ref()
                .find(|line| line.trim_start().starts_with('}'));
        } else {
            out.push((*line).into());
        }
    }
    out
}

fn prepare_flow(line: &str, kind: &str) -> String {
    let t = line.trim();
    if let Some(p) = re!(r"(?i)^(?:systemboundary|boundary)\b\s*(.*)$").captures(t) {
        let s = re!(r"@\{[^}]*\}").replace_all(&p[1], "");
        return format!("subgraph {}", re!(r":::\S+").replace_all(&s, ""));
    }
    if let Some(p) = re!(r#"^actor\s+([^\s(\[@:<]+)(?:\("?([^"\)]*)"?\))?"#).captures(t) {
        let id = &p[1];
        return format!("{id}([{}])", p.get(2).map_or(id, |m| m.as_str()));
    }
    if let Some(flow) = t.strip_prefix("flow ") {
        return format!("subgraph {flow}");
    }
    if t.starts_with("note for ") {
        return t.into();
    }
    let t = t.strip_prefix("connector ").unwrap_or(t);
    let s = re!(r"\s[A-Za-z0-9_]+@([\-=.~<ox])")
        .replace_all(t, " $1")
        .replace("--|>", "-->");
    let s = re!(r#"^"([^"]+)"(\s|$)"#).replace_all(&s, |p: &regex::Captures<'_>| {
        let slug = re!(r"[^\pL\pN_]+").replace_all(&p[1], "_");
        format!("{slug}(\"{}\"){}", &p[1], &p[2])
    });
    let s = re!(r#"\s"([^"]+)"$"#).replace_all(&s, |p: &regex::Captures<'_>| {
        let slug = re!(r"[^\pL\pN_]+").replace_all(&p[1], "_");
        format!(" {slug}(\"{}\")", &p[1])
    });
    let s = re!(r"\s*<<[^>]*>>").replace_all(&s, "");
    let s = if kind == "agentflow-beta"
        || kind == "swimlane-beta"
        || kind == "graph"
        || kind == "usecase-beta"
    {
        re!(r"@\{[^}]*\}").replace_all(&s, "")
    } else {
        s
    };
    re!(r"^(\S+)\s*(\.\.>|-->|--)\s*:\s*(\S+)\s+(\S+)$")
        .replace_all(&s, "$1 $2|<<$3>>| $4")
        .into_owned()
}

pub(crate) fn flowchart(source: &Source<'_>, cols: usize) -> Drawing {
    let mut lines = skip_blocks(&source.lines);
    if source.kind != "flowchart" {
        for line in &mut lines {
            *line = prepare_flow(line, &source.kind);
        }
    }
    let refs: Vec<_> = lines.iter().map(String::as_str).collect();
    let mut g = Graph {
        flow: flow_in(source.args, &refs),
        ..Graph::default()
    };
    let mut groups = HashSet::new();
    let mut notes = Vec::new();
    let mut flow_lines = Vec::new();
    for &line in &refs {
        if re!(r"^\s*note\s+for\s+").is_match(line) {
            if let Some(p) = re!(r"^\s*note\s+for\s+(\S+)\s+(.*)$").captures(line) {
                notes.push((p.get(1).unwrap().as_str(), p.get(2).unwrap().as_str()));
            }
        } else {
            flow_lines.push(line);
        }
    }
    for statement in statements(flow_lines) {
        if let Some(p) = re!(r"(?i)^subgraph\b(.*)$").captures(&statement) {
            let rest = p[1].trim();
            if !rest.starts_with('"')
                && let Some(id) = id_match(rest)
            {
                groups.insert(id.to_owned());
            }
        } else if re!(r"(?i)^(?:linkstyle|click|acctitle|accdescr|direction|title)\b|^end$")
            .is_match(&statement)
            || re!(r"^[A-Za-z0-9_]+@\{\s*(?:animate|animation|curve)\b").is_match(&statement)
            || g.style(&statement, false)
        {
            continue;
        } else if parse(&normalize_links(&statement), &mut g).is_none() {
            let cut = if statement.encode_utf16().count() > 40 {
                format!("{}…", statement.chars().take(39).collect::<String>())
            } else {
                statement
            };
            return Err(format!("cannot read: {cut}"));
        }
    }
    if !groups.is_empty() {
        g.drop_groups(&groups);
    }
    if g.nodes.is_empty() {
        return Err("empty flowchart".into());
    }
    g.apply_styles();
    for (target, text) in notes {
        g.add_note(Some(target), text);
    }
    if source.kind == "usecase-beta" {
        for node in &mut g.nodes {
            if node.shape == Shape::Stadium && node.tone == Tone::None {
                node.tone = Tone::Blue;
            } else if node.shape == Shape::Rect && node.label == node.id {
                node.shape = Shape::Round;
            }
        }
    }
    graph_layout::fit(&g, cols)
}
