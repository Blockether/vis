use std::collections::HashMap;

use crate::{
    Drawing, Source,
    canvas::{Row, Tone, clip, label_lines, re, row, seg_clip, width},
    graph::{self, Graph},
};

#[derive(Default)]
struct Group {
    cols: Option<usize>,
    children: Vec<Block>,
}

struct Block {
    id: String,
    span: usize,
    class: Option<String>,
    kind: Kind,
}

enum Kind {
    Node,
    Space,
    Arrow { label: String, glyph: &'static str },
    Group(Group),
}

fn tokens(line: &str) -> Vec<&str> {
    let (mut depth, mut quoted, mut start) = (0_usize, false, 0);
    let mut out = Vec::new();
    for (i, ch) in line.char_indices() {
        if ch == '"' {
            quoted = !quoted;
        }
        if quoted {
            continue;
        }
        match ch {
            '[' | '(' | '{' | '<' => depth += 1,
            ']' | ')' | '}' | '>' => depth = depth.saturating_sub(1),
            c if c.is_whitespace() && depth == 0 => {
                if start != i {
                    out.push(&line[start..i]);
                }
                start = i + c.len_utf8();
            }
            _ => (),
        }
    }
    if start < line.len() {
        out.push(&line[start..]);
    }
    out
}

fn parse_item(token: &str) -> Block {
    if let Some(p) = re!(r"^space(?::(\d+))?$").captures(token) {
        return Block {
            id: String::new(),
            span: p.get(1).and_then(|m| m.as_str().parse().ok()).unwrap_or(1),
            class: None,
            kind: Kind::Space,
        };
    }
    if token.contains("<[") {
        let p = re!(r#"^([^<]+)<\["?([^\]"]*)"?\]>\((\w+)\)"#).captures(token);
        let (id, label, glyph) = p.map_or_else(
            || (String::new(), String::new(), "──▶"),
            |p| {
                let glyph = match &p[3] {
                    "left" => "←──",
                    "up" => "↑",
                    "down" => "↓",
                    "x" => "←─▶",
                    "y" => "↑↓",
                    _ => "──▶",
                };
                (p[1].into(), p[2].trim().into(), glyph)
            },
        );
        return Block {
            id,
            span: 1,
            class: None,
            kind: Kind::Arrow { label, glyph },
        };
    }
    let p = re!(r"^(.*?):::([\w-]+)(.*)$").captures(token);
    let head = p.as_ref().map_or(token, |p| p.get(1).unwrap().as_str());
    let class = p.map(|p| p[2].into());
    let p = re!(r"^([^\[\(\{:>]+)(?::(\d+))?").captures(head);
    let (id, span) = p.map_or_else(
        || (String::new(), 1),
        |p| {
            (
                p[1].into(),
                p.get(2).and_then(|m| m.as_str().parse().ok()).unwrap_or(1),
            )
        },
    );
    // The reference uses the block ID, not the label of its flowchart shape.
    Block {
        id,
        span,
        class,
        kind: Kind::Node,
    }
}

fn block_tones(g: &mut Graph, root: &Group) -> HashMap<String, (Tone, Tone)> {
    fn register(g: &mut Graph, node: &Group, classes: &mut Vec<(String, String)>) {
        for block in &node.children {
            if !block.id.is_empty() {
                g.node(&block.id);
                if let Some(class) = &block.class {
                    classes.push((block.id.clone(), class.clone()));
                }
            }
            if let Kind::Group(group) = &block.kind {
                register(g, group, classes);
            }
        }
    }
    let mut classes = Vec::new();
    register(g, root, &mut classes);
    g.apply_styles();
    for (id, class) in classes {
        let (border, text) = g
            .class_styles
            .get(&class)
            .map_or((None, None), |s| graph::style_tones(s));
        let i = g.node(&id);
        if let Some(tone) = border {
            g.nodes[i].tone = tone;
        }
        if let Some(tone) = text {
            g.nodes[i].text_tone = tone;
        }
    }
    g.nodes
        .iter()
        .map(|n| {
            (
                n.id.clone(),
                (
                    if n.tone == Tone::None {
                        Tone::Chrome
                    } else {
                        n.tone
                    },
                    n.text_tone,
                ),
            )
        })
        .collect()
}

fn cell(block: &Block, cols: usize, tones: &HashMap<String, (Tone, Tone)>) -> Vec<Row> {
    let (tone, text_tone) = tones
        .get(&block.id)
        .copied()
        .unwrap_or((Tone::Chrome, Tone::None));
    let center = |s: String, tone, inner: usize| {
        let room = inner.saturating_sub(width(&s));
        let pad = room / 2;
        vec![
            (" ".repeat(pad), Tone::None),
            (s, tone),
            (" ".repeat(room - pad), Tone::None),
        ]
    };
    match &block.kind {
        Kind::Space => vec![vec![(" ".repeat(cols), Tone::None)]],
        Kind::Arrow { label, glyph } => {
            let mut rows = Vec::new();
            if !label.is_empty() {
                rows.push(center(clip(label, cols), Tone::Chrome, cols));
            }
            rows.push(center((*glyph).into(), Tone::Chrome, cols));
            rows
        }
        Kind::Node | Kind::Group(_) => {
            let inner = cols.saturating_sub(2);
            let bar = "─".repeat(inner);
            let mut rows = vec![vec![
                ("┌".into(), tone),
                (bar.clone(), tone),
                ("┐".into(), tone),
            ]];
            let body = if let Kind::Group(group) = &block.kind {
                group_rows(group, inner, tones)
            } else {
                label_lines(&block.id, cols.saturating_sub(4).max(1))
                    .into_iter()
                    .map(|line| center(line, text_tone, inner))
                    .collect()
            };
            for mut line in body {
                line.insert(0, ("│".into(), tone));
                line.push(("│".into(), tone));
                rows.push(line);
            }
            rows.push(vec![("└".into(), tone), (bar, tone), ("┘".into(), tone)]);
            rows
        }
    }
}

fn group_rows(group: &Group, w: usize, tones: &HashMap<String, (Tone, Tone)>) -> Vec<Row> {
    let columns = group
        .cols
        .unwrap_or_else(|| {
            group
                .children
                .iter()
                .map(|b| b.span)
                .fold(0, usize::saturating_add)
        })
        .max(1);
    let col_w = (w.saturating_sub(columns - 1) / columns).max(3);
    let mut groups = Vec::new();
    let mut ranks = Vec::new();
    let mut used = 0;
    for child in &group.children {
        let span = child.span.min(columns);
        if !ranks.is_empty() && span > columns - used {
            groups.push(std::mem::take(&mut ranks));
            used = 0;
        }
        used += span;
        let cell_w = span
            .saturating_mul(col_w + 1)
            .saturating_sub(1)
            .min(w.saturating_mul(8).max(128));
        ranks.push((cell(child, cell_w, tones), cell_w));
    }
    if !ranks.is_empty() {
        groups.push(ranks);
    }
    let mut out = Vec::new();
    for group in groups {
        let height = group.iter().map(|(r, _)| r.len()).max().unwrap_or(1);
        for i in 0..height {
            let mut line = Vec::new();
            for (j, (rows, cols)) in group.iter().enumerate() {
                if j != 0 {
                    line.push((" ".into(), Tone::None));
                }
                if let Some(r) = rows.get(i) {
                    line.extend(r.iter().cloned());
                } else {
                    line.push((" ".repeat(*cols), Tone::None));
                }
            }
            let len: usize = line.iter().map(|(s, _)| width(s)).sum();
            if len < w {
                line.push((" ".repeat(w - len), Tone::None));
            }
            out.push(line);
        }
    }
    out
}

pub(crate) fn draw(source: &Source<'_>, cols: usize) -> Drawing {
    let mut stack = vec![Block {
        id: String::new(),
        span: 1,
        class: None,
        kind: Kind::Group(Group::default()),
    }];
    let mut styles = Graph::default();
    let mut links = Vec::new();
    for line in graph::statements(&source.lines) {
        if let Some(p) = re!(r"(?i)^columns\s+(\d+|auto)$").captures(&line) {
            if let Kind::Group(group) = &mut stack.last_mut().unwrap().kind {
                group.cols = p[1].parse().ok();
            }
        } else if let Some(p) = re!(r"^block(?::|\s|$)").find(&line) {
            let _ = p;
            let p = re!(r"^block(?::([\w-]+))?(?::(\d+))?")
                .captures(&line)
                .unwrap();
            let id = p.get(1).map_or("", |m| m.as_str());
            let span = p.get(2).and_then(|m| m.as_str().parse().ok()).unwrap_or(1);
            stack.push(Block {
                id: id.into(),
                span,
                class: None,
                kind: Kind::Group(Group::default()),
            });
        } else if line.eq_ignore_ascii_case("end") {
            if stack.len() > 1 {
                let child = stack.pop().unwrap();
                if let Kind::Group(group) = &mut stack.last_mut().unwrap().kind {
                    group.children.push(child);
                }
            }
        } else if re!(r"(?i)^(?:style|classdef|class)\s").is_match(&line) {
            styles.style(&line, true);
        } else if re!(r"--|==|-\.|~~~").is_match(&line) {
            let mut graph = Graph::default();
            if graph::parse(&graph::normalize_links(&line), &mut graph).is_some() {
                for e in graph.edges {
                    links.push((
                        graph.nodes[e.from].id.clone(),
                        graph.nodes[e.to].id.clone(),
                        e.label,
                    ));
                }
            }
        } else if let Kind::Group(group) = &mut stack.last_mut().unwrap().kind {
            group
                .children
                .extend(tokens(&line).into_iter().map(parse_item));
        }
    }
    let first = stack.swap_remove(0);
    let Kind::Group(group) = first.kind else {
        unreachable!()
    };
    let tones = block_tones(&mut styles, &group);
    let mut rows = group_rows(&group, cols, &tones);
    if !links.is_empty() {
        rows.push(Vec::new());
    }
    for (from, to, label) in links {
        let label = if label.is_empty() {
            String::new()
        } else {
            format!("  {label}")
        };
        rows.push(seg_clip(
            vec![
                (from, Tone::Text),
                (" ──▶ ".into(), Tone::Chrome),
                (to, Tone::Text),
                (label, Tone::None),
            ],
            cols,
        ));
    }
    Ok((rows.into_iter().map(row).collect(), None))
}
