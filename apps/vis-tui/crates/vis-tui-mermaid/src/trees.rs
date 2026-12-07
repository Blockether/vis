use crate::{
    Drawing, Source,
    canvas::{
        Row, Tone, clean_label, clip, label_lines, pad_right, re, row, series, width, wrap_words,
    },
};

#[derive(Default)]
struct Node {
    text: String,
    children: Vec<Node>,
    tone: Tone,
    value: Option<f64>,
}

fn outline(lines: impl IntoIterator<Item = impl AsRef<str>>) -> Vec<Node> {
    let mut ancestors: Vec<(usize, Node)> = Vec::new();
    let mut roots = Vec::new();
    for line in lines {
        let line = line.as_ref();
        let text = line.trim();
        if text.is_empty() {
            continue;
        }
        let indent = line
            .bytes()
            .take_while(|b| matches!(b, b' ' | b'\t'))
            .map(|b| if b == b' ' { 1 } else { 4 })
            .sum();
        while ancestors.last().is_some_and(|(level, _)| *level >= indent) {
            close_branch(&mut ancestors, &mut roots);
        }
        ancestors.push((
            indent,
            Node {
                text: text.into(),
                ..Node::default()
            },
        ));
    }
    while !ancestors.is_empty() {
        close_branch(&mut ancestors, &mut roots);
    }
    roots
}

fn close_branch(ancestors: &mut Vec<(usize, Node)>, roots: &mut Vec<Node>) {
    let (_, node) = ancestors.pop().unwrap();
    ancestors
        .last_mut()
        .map_or(roots, |(_, parent)| &mut parent.children)
        .push(node);
}

fn diagram_lines<'a>(s: &'a Source<'a>) -> impl Iterator<Item = &'a str> {
    s.lines
        .iter()
        .copied()
        .filter(|line| !re!(r"^\s*(?:title|accTitle|accDescr)\b").is_match(line))
}

fn branches(
    out: &mut Vec<Row>,
    nodes: &[Node],
    prefix: &str,
    cols: usize,
    label: &impl Fn(&Node, Tone) -> Row,
    tone_of: &impl Fn(&Node, usize, usize) -> Tone,
    depth: usize,
) {
    for (i, node) in nodes.iter().enumerate() {
        let last = i + 1 == nodes.len();
        let joint = if last { "└─ " } else { "├─ " };
        let rest = format!("{prefix}{}", if last { "   " } else { "│  " });
        let room = cols.saturating_sub(width(prefix) + 3).max(4);
        let tone = tone_of(node, i, depth);
        let segments = label(node, tone);
        let text: String = segments.iter().map(|(s, _)| s.as_str()).collect();
        let mut lines = if width(&text) > room {
            let base = segments.first().map_or(Tone::None, |s| s.1);
            wrap_words(&text, room)
                .into_iter()
                .map(|l| vec![(l, base)])
                .collect()
        } else {
            vec![segments]
        }
        .into_iter();
        let mut head = vec![
            (prefix.into(), Tone::Chrome),
            (joint.into(), if depth == 0 { tone } else { Tone::Chrome }),
        ];
        head.extend(lines.next().unwrap());
        out.push(row(head));
        for l in lines {
            let mut segments = vec![(rest.clone(), Tone::Chrome)];
            segments.extend(l);
            out.push(row(segments));
        }
        branches(out, &node.children, &rest, cols, label, tone_of, depth + 1);
    }
}

fn parse_mindmap_label(text: &str) -> String {
    let text = text.split_once(":::").map_or(text, |(t, _)| t);
    let s = text.trim();
    let shape_at = s.find(['(', '[', '{', ')']).unwrap_or(0);
    let mut shaped = s;
    if shape_at > 0 && !s[..shape_at].contains(char::is_whitespace) {
        shaped = &s[shape_at..];
    }
    for (left, right) in [
        ("((", "))"),
        ("))", "(("),
        (")", "("),
        ("{{", "}}"),
        ("[", "]"),
        ("(", ")"),
    ] {
        if let Some(label) = shaped
            .strip_prefix(left)
            .and_then(|s| s.strip_suffix(right))
        {
            return clean_label(label);
        }
    }
    clean_label(text)
}

fn label_mindmap(node: &mut Node, tone: Tone) {
    node.text = parse_mindmap_label(&node.text);
    node.tone = tone;
    for (i, child) in node.children.iter_mut().enumerate() {
        label_mindmap(child, if tone == Tone::Text { series(i) } else { tone });
    }
}

pub(crate) fn mindmap(source: &Source<'_>, cols: usize) -> Drawing {
    let mut joined = Vec::new();
    let mut lines = source.lines.iter();
    while let Some(&line) = lines.next() {
        let mut text = line.to_owned();
        if line.bytes().filter(|&b| b == b'`').count() % 2 == 1 {
            for next in lines.by_ref() {
                text.push(' ');
                text.push_str(next.trim());
                if next.bytes().filter(|&b| b == b'`').count() % 2 == 1 {
                    break;
                }
            }
        }
        if !text.trim_start().starts_with("::icon(") {
            joined.push(text);
        }
    }
    let mut roots = outline(joined);
    if roots.is_empty() {
        return Err("empty mindmap".into());
    }
    let mut out = Vec::new();
    for root in &mut roots {
        label_mindmap(root, Tone::Text);
        out.extend(
            wrap_words(&root.text, cols)
                .into_iter()
                .map(|s| row(vec![(s, Tone::Text)])),
        );
        branches(
            &mut out,
            &root.children,
            "",
            cols,
            &|node, tone| vec![(node.text.clone(), tone)],
            &|node, i, depth| if depth == 0 { series(i) } else { node.tone },
            0,
        );
    }
    Ok((out, None))
}

pub(crate) fn tree_view(source: &Source<'_>, cols: usize) -> Drawing {
    let nodes = outline(diagram_lines(source));
    if nodes.is_empty() {
        return Err("empty tree".into());
    }
    let mut out = Vec::new();
    branches(
        &mut out,
        &nodes,
        "",
        cols,
        &|node, _| {
            let parts = re!(r"^(.*?)(?:\s+##\s*(.*))?$")
                .captures(&node.text)
                .unwrap();
            let name = clean_label(&parts[1]);
            let tone = if name.ends_with('/') || !node.children.is_empty() {
                Tone::Blue
            } else {
                Tone::Text
            };
            let mut segments = vec![(name, tone)];
            if let Some(note) = parts.get(2).filter(|m| !m.is_empty()) {
                segments.push((format!("  {}", note.as_str()), Tone::Chrome));
            }
            segments
        },
        &|_, _, _| Tone::Chrome,
        1,
    );
    Ok((out, None))
}

fn label_treemap(node: &mut Node, tone: Tone) -> f64 {
    let (name, value) = re!(r#"^"([^"]*)"\s*(?::\s*([-0-9.eE]+))?.*"#)
        .captures(&node.text)
        .map_or_else(
            || (clean_label(&node.text), None),
            |parts| {
                (
                    parts[1].to_owned(),
                    parts.get(2).and_then(|m| m.as_str().parse::<f64>().ok()),
                )
            },
        );
    node.text = name;
    node.tone = tone;
    let sub: f64 = node
        .children
        .iter_mut()
        .map(|child| label_treemap(child, tone))
        .sum();
    let value = value.unwrap_or(sub);
    node.value = Some(value);
    value
}

pub(crate) fn treemap(source: &Source<'_>, cols: usize) -> Drawing {
    let mut roots = outline(
        diagram_lines(source).filter(|line| !re!(r"^\s*(?:classDef|class)\b").is_match(line)),
    );
    if roots.is_empty() {
        return Err("empty treemap".into());
    }
    let sum: f64 = roots
        .iter_mut()
        .enumerate()
        .map(|(i, node)| label_treemap(node, series(i)))
        .sum();
    let bar = (cols / 4).clamp(4, 20);
    let mut out = Vec::new();
    branches(
        &mut out,
        &roots,
        "",
        cols,
        &|node, _| {
            let value = node.value.unwrap_or(0.0);
            let share = if sum > 0.0 { value / sum } else { 0.0 };
            let cells = ((bar as f64 * share + 0.5).floor() as usize).clamp(1, cols.max(1));
            let name = re!(r"\s*:::.*").replace(&node.text, "");
            let shown = if value.fract() == 0.0 {
                format!("{}", value as i64)
            } else {
                format!("{}", (value * 100.0 + 0.5).floor() / 100.0)
            };
            vec![
                (format!("{name} "), Tone::Text),
                ("█".repeat(cells), node.tone),
                (format!(" {shown}"), Tone::Chrome),
            ]
        },
        &|node, _, _| node.tone,
        0,
    );
    Ok((out, None))
}

pub(crate) fn ishikawa(source: &Source<'_>, cols: usize) -> Drawing {
    let mut roots = outline(source.lines.iter().copied()).into_iter();
    let mut root = roots.next().unwrap_or(Node {
        text: "Effect".into(),
        ..Node::default()
    });
    root.children.extend(roots);
    let head = format!(" {} ", clean_label(&root.text));
    let spine = cols.saturating_sub(width(&head) + 1).max(2);
    let mut out = vec![vec![
        ("─".repeat(spine), Tone::Chrome),
        ("▶".into(), Tone::Chrome),
        (head, Tone::Red),
    ]];
    branches(
        &mut out,
        &root.children,
        "",
        cols,
        &|node, tone| vec![(clean_label(&node.text), tone)],
        &|_, i, depth| if depth == 0 { series(i) } else { Tone::Text },
        0,
    );
    Ok((out, None))
}

enum Timeline {
    Section(String),
    Period(String, Vec<String>),
}

pub(crate) fn timeline(source: &Source<'_>, cols: usize) -> Drawing {
    let mut entries = Vec::new();
    for line in diagram_lines(source)
        .map(str::trim)
        .filter(|s| !s.is_empty())
    {
        if let Some(section) = re!(r"^section\s(.*)$").captures(line) {
            entries.push(Timeline::Section(clean_label(&section[1])));
        } else if let Some(events) = line.strip_prefix(':') {
            match entries.last_mut() {
                Some(Timeline::Period(_, e)) => e.extend(
                    re!(r"\s:\s?|^:")
                        .split(events)
                        .filter(|s| !s.trim().is_empty())
                        .map(clean_label),
                ),
                None => return Err("cannot read: IndexOutOfBoundsException".into()),
                _ => {}
            }
        } else {
            let mut parts = re!(r"\s*:\s*").split(line);
            let period = clean_label(parts.next().unwrap_or_default());
            let events = parts
                .filter(|s| !s.trim().is_empty())
                .map(clean_label)
                .collect();
            entries.push(Timeline::Period(period, events));
        }
    }
    let period_w = entries
        .iter()
        .filter_map(|entry| match entry {
            Timeline::Period(period, _) => Some(width(period)),
            _ => None,
        })
        .max()
        .ok_or("empty timeline")?
        .max(1)
        .min(cols / 3);
    let event_w = cols.saturating_sub(period_w + 4).max(6);
    let mut section = None;
    let mut out = Vec::new();
    for entry in entries {
        match entry {
            Timeline::Section(label) => {
                let i = section.map_or(0, |i| i + 1);
                section = Some(i);
                out.push(row(vec![(clip(&label, cols), series(i))]));
            }
            Timeline::Period(period, events) => {
                let tone = series(section.unwrap_or(0));
                let period = label_lines(&period, period_w);
                let events: Vec<_> = events
                    .iter()
                    .flat_map(|e| {
                        wrap_words(e, event_w - 2)
                            .into_iter()
                            .enumerate()
                            .map(|(i, l)| format!("{}{l}", if i == 0 { "• " } else { "  " }))
                    })
                    .collect();
                for r in 0..period.len().max(events.len()) {
                    out.push(row(vec![
                        (
                            pad_right(period.get(r).map_or("", String::as_str), period_w),
                            tone,
                        ),
                        if r == 0 {
                            (" ● ".into(), tone)
                        } else {
                            (" │ ".into(), Tone::Chrome)
                        },
                        (events.get(r).cloned().unwrap_or_default(), Tone::Text),
                    ]));
                }
                out.push(row(vec![
                    (" ".repeat(period_w), Tone::None),
                    (" │".into(), Tone::Chrome),
                ]));
            }
        }
    }
    out.pop();
    let title = source.lines.iter().find_map(|line| {
        re!(r"^\s*title\s+(.*)$")
            .captures(line)
            .map(|p| p[1].into())
    });
    Ok((out, title))
}

fn item(text: &str) -> (String, Vec<(String, String)>) {
    let parts = re!(r"^(.*?)(?:@\{(.*)\})?\s*$").captures(text).unwrap();
    let body = &parts[1];
    let label = re!(r"^[^\[(]*[\[(](.*)[\])]\s*$")
        .captures(body)
        .map_or_else(|| clean_label(body), |p| clean_label(&p[1]));
    let mut props = Vec::new();
    for p in re!(r#"(\w+)\s*:\s*('[^']*'|"[^"]*"|[^,}]+)"#)
        .captures_iter(parts.get(2).map_or("", |m| m.as_str()))
    {
        let key = p[1].to_ascii_lowercase();
        let val = re!(r#"^['"]|['"]$"#)
            .replace_all(&p[2], "")
            .trim()
            .to_owned();
        props.retain(|(k, _)| k != &key);
        props.push((key, val));
    }
    (label, props)
}

fn card_rows(node: &Node, w: usize) -> Vec<Row> {
    let (label, props) = item(&node.text);
    let value = |key| {
        props
            .iter()
            .find(|(k, _)| k == key)
            .map_or("", |(_, v)| v.as_str())
    };
    let meta = [value("ticket"), value("assigned"), value("priority")]
        .into_iter()
        .filter(|s| !s.trim().is_empty())
        .collect::<Vec<_>>()
        .join(" · ");
    let tone = match value("priority").to_ascii_lowercase().as_str() {
        "very high" => Tone::Red,
        "high" => Tone::Orange,
        "low" => Tone::Blue,
        "very low" => Tone::Green,
        _ => Tone::Chrome,
    };
    let bar = "─".repeat(w.saturating_sub(2));
    let inner = w.saturating_sub(4);
    let mut out = vec![vec![
        ("╭".into(), tone),
        (bar.clone(), tone),
        ("╮".into(), tone),
    ]];
    let mut lines: Vec<_> = label_lines(&label, inner)
        .into_iter()
        .map(|s| (s, Tone::Text))
        .collect();
    if !meta.is_empty() {
        lines.extend(
            label_lines(&meta, inner)
                .into_iter()
                .map(|s| (s, Tone::Chrome)),
        );
    }
    for (line, text_tone) in lines {
        out.push(vec![
            ("│ ".into(), tone),
            (pad_right(&line, inner), text_tone),
            (" │".into(), tone),
        ]);
    }
    out.push(vec![("╰".into(), tone), (bar, tone), ("╯".into(), tone)]);
    out
}

pub(crate) fn kanban(source: &Source<'_>, cols: usize) -> Drawing {
    let nodes = outline(diagram_lines(source));
    if nodes.is_empty() {
        return Err("empty board".into());
    }
    let w = cols.saturating_sub(nodes.len() - 1) / nodes.len();
    let out = if w >= 16 {
        let columns: Vec<Vec<Row>> = nodes
            .iter()
            .enumerate()
            .map(|(i, node)| {
                let tone = series(i);
                let label = item(&node.text).0;
                let mut rows = vec![
                    vec![(pad_right(&clip(&label, w), w), tone)],
                    vec![("─".repeat(w), tone)],
                ];
                rows.extend(node.children.iter().flat_map(|child| card_rows(child, w)));
                rows
            })
            .collect();
        (0..columns.iter().map(Vec::len).max().unwrap_or_default())
            .map(|r| {
                let mut segments = Vec::new();
                for (i, col) in columns.iter().enumerate() {
                    if i != 0 {
                        segments.push((" ".into(), Tone::None));
                    }
                    if let Some(l) = col.get(r) {
                        segments.extend(l.iter().cloned());
                    } else {
                        segments.push((" ".repeat(w), Tone::None));
                    }
                }
                row(segments)
            })
            .collect()
    } else {
        let card_w = 4 + nodes
            .iter()
            .flat_map(|node| &node.children)
            .map(|child| {
                let (label, props) = item(&child.text);
                let meta = ["ticket", "assigned", "priority"]
                    .iter()
                    .filter_map(|key| {
                        props
                            .iter()
                            .find(|(k, _)| k == key)
                            .map(|(_, v)| v.as_str())
                    })
                    .collect::<Vec<_>>()
                    .join(" · ");
                width(&label).max(width(&meta))
            })
            .max()
            .unwrap_or(8)
            .max(8);
        let mut out = Vec::new();
        for (i, node) in nodes.iter().enumerate() {
            out.push(row(vec![(clip(&item(&node.text).0, cols), series(i))]));
            out.extend(
                node.children
                    .iter()
                    .flat_map(|child| card_rows(child, card_w.min(48).min(cols)))
                    .map(row),
            );
        }
        out
    };
    Ok((out, None))
}
