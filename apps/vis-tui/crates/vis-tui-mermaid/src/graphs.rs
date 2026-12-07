use crate::{
    Drawing, Source,
    canvas::{Stroke, Tone, clean_label, re},
    graph::{Edge, Flow, Graph, Marker, Shape, flow_in, statements},
    graph_layout,
};

fn finish(mut g: Graph, flow: Flow, cols: usize) -> Drawing {
    g.flow = flow;
    g.apply_styles();
    graph_layout::fit(&g, cols)
}

fn class_suffix(text: &str) -> (&str, Option<&str>) {
    re!(r"^(.*?):::([\w-]+)(.*)$")
        .captures(text)
        .map_or((text, None), |p| {
            (p.get(1).unwrap().as_str(), p.get(2).map(|m| m.as_str()))
        })
}

fn unquote(text: &str) -> &str {
    text.trim_matches('"').trim()
}

fn arrow(g: &mut Graph, from: usize, to: usize, label: String) {
    g.edges.push(Edge {
        from,
        to,
        label,
        style: Stroke::Solid,
        head: Some(Marker::Arrow),
        tail: None,
    });
}

fn class_marker(m: regex::Match<'_>) -> Marker {
    match m.as_str() {
        "<|" | "|>" => Marker::Triangle,
        "*" => Marker::Diamond,
        "o" => Marker::HollowDiamond,
        "()" => Marker::Circle,
        _ => Marker::Arrow,
    }
}

fn generic(s: &str) -> String {
    re!(r"~([^~]*)~").replace_all(s, "<$1>").into_owned()
}

fn add_class(g: &mut Graph, raw: &str) -> usize {
    let (text, class) = class_suffix(raw.trim());
    let p = re!(r#"^([^\[]+?)\s*(?:\["?([^\]"]*)"?\])?$"#).captures(text);
    let name = p.as_ref().map_or("", |p| p[1].trim());
    let id = re!(r"~[^~]*~").replace_all(name, "");
    let existed = g.nodes.len();
    let i = g.ensure(&id, Shape::Rect);
    let node = &mut g.nodes[i];
    if i == existed {
        node.label = generic(name);
    }
    if let Some(alias) = p.as_ref().and_then(|p| p.get(2)) {
        node.label = alias.as_str().into();
    }
    if let Some(class) = class {
        node.class = Some(class.into());
    }
    i
}

fn add_member(g: &mut Graph, id: usize, raw: &str) {
    let member = generic(raw.trim());
    let node = &mut g.nodes[id];
    if let Some(p) = re!(r"^<<(.+)>>$").captures(&member) {
        node.label = format!("<<{}>>\n{}", &p[1], node.label);
    } else {
        if node.sections.is_empty() {
            node.sections.resize(2, Vec::new());
        }
        let method = member.contains('(');
        node.sections[usize::from(method)]
            .push((member, if method { Tone::Green } else { Tone::None }));
    }
}

pub(crate) fn class(source: &Source<'_>, cols: usize) -> Drawing {
    let mut g = Graph::default();
    let mut open = None;
    let rel = re!(
        r#"^([\w$]+(?:~[^~]+~)?)\s*(?:"([^"]*)"\s*)?(<\||\*|o|<|\(\))?(--|\.\.)(\|>|\*|o|>|\(\))?\s*(?:"([^"]*)"\s*)?([\w$]+(?:~[^~]+~)?)\s*(?::\s*(.*))?$"#
    );
    for line in statements(&source.lines) {
        if let Some(i) = open {
            if line.starts_with('}') {
                open = None;
            } else {
                add_member(&mut g, i, &line);
            }
        } else if let Some(p) = re!(r"^class\s+(.*)$").captures(&line) {
            let body = &p[1];
            let head = re!(r"\{\s*\}?$").replace(body, "");
            let i = add_class(&mut g, head.trim());
            if body.ends_with('{') {
                let raw_id = class_suffix(head.trim())
                    .0
                    .split([' ', '\t', '['])
                    .next()
                    .unwrap_or_default();
                let id = re!(r"~[^~]*~").replace_all(raw_id, "");
                open = Some(if id == g.nodes[i].id { i } else { g.node(&id) });
            }
        } else if re!(r"^namespace\b|^\}$|^direction\b|^(?:click|link|callback)\b").is_match(&line)
        {
            continue;
        } else if let Some(p) = re!(r"^<<(.+)>>\s+(\S+)$").captures(&line) {
            let i = g.ensure(&p[2], Shape::Rect);
            add_member(&mut g, i, &format!("<<{}>>", &p[1]));
        } else if re!(r"^note\b").is_match(&line) {
            let p = re!(r"^note\s+for\s+(\S+)\s+(.*)$")
                .captures(&line)
                .or_else(|| re!(r"^note\s+()(.*)$").captures(&line));
            let target = p
                .as_ref()
                .and_then(|p| p.get(1))
                .filter(|m| !m.is_empty())
                .map(|m| m.as_str());
            g.add_note(target, p.as_ref().map_or("", |p| &p[2]));
        } else if let Some(p) = rel.captures(&line) {
            let from = add_class(&mut g, &p[1]);
            let to = add_class(&mut g, &p[7]);
            let label = p.get(8).map(|m| clean_label(m.as_str()));
            let parts = [
                p.get(2).map(|m| m.as_str()),
                label.as_deref(),
                p.get(6).map(|m| m.as_str()),
            ];
            let label = parts
                .into_iter()
                .flatten()
                .filter(|s| !s.trim().is_empty())
                .collect::<Vec<_>>()
                .join(" ");
            g.edges.push(Edge {
                from,
                to,
                label,
                style: if &p[4] == ".." {
                    Stroke::Dotted
                } else {
                    Stroke::Solid
                },
                head: p.get(5).map(class_marker),
                tail: p.get(3).map(class_marker),
            });
        } else if let Some(p) = re!(r"^([\w$]+(?:~[^~]+~)?)\s*:\s*(.+)$").captures(&line) {
            let i = add_class(&mut g, &p[1]);
            add_member(&mut g, i, &p[2]);
        } else {
            g.style(&line, true);
        }
    }
    finish(g, flow_in(source.args, &[]), cols)
}

fn state_ref(g: &mut Graph, raw: &str, scope: Option<&str>, start: bool) -> usize {
    let (raw, class) = class_suffix(raw.trim());
    if raw == "[*]" {
        if start && let Some(scope) = scope {
            return g.node(scope);
        }
        let label = if start { "●" } else { "◉" };
        let tone = if start { Tone::Green } else { Tone::Red };
        let prefix = if start { "start" } else { "end" };
        let id = format!("\0{prefix}:{}", scope.unwrap_or_default());
        let i = g.ensure(&id, Shape::Round);
        g.nodes[i].label = label.into();
        g.nodes[i].text_tone = tone;
        i
    } else {
        let i = g.ensure(raw, Shape::Round);
        if let Some(class) = class {
            g.nodes[i].class = Some(class.into());
        }
        i
    }
}

pub(crate) fn state(source: &Source<'_>, cols: usize) -> Drawing {
    let mut g = Graph::default();
    let mut scopes: Vec<String> = Vec::new();
    let mut note: Option<(String, Vec<String>)> = None;
    for line in statements(&source.lines) {
        if let Some((target, lines)) = &mut note {
            if re!(r"(?i)^end\s+note$").is_match(&line) {
                g.add_note(Some(target), &lines.join("\n"));
                note = None;
            } else {
                lines.push(line);
            }
        } else if line == "}" {
            scopes.pop();
        } else if re!(r"^--$|^direction\b|^(?:hide|scale|click)\b").is_match(&line) {
            continue;
        } else if let Some(p) =
            re!(r"^note\s+(?:left|right|top|bottom)\s+of\s+([^\s:]+)\s*(?::\s*(.*))?$")
                .captures(&line)
        {
            if let Some(text) = p.get(2) {
                g.add_note(Some(&p[1]), text.as_str());
            } else {
                note = Some((p[1].into(), Vec::new()));
            }
        } else if let Some(p) = re!(r"^state\s+(.*)$").captures(&line) {
            let body = p[1].trim();
            let opens = body.ends_with('{');
            let body = body.strip_suffix('{').unwrap_or(body).trim();
            let described = re!(r#"^"([^"]*)"\s+as\s+(\S+)$"#).captures(body);
            let special = re!(r"^(\S+)\s*<<(\w+)>>$").captures(body);
            let attr = re!(r"^([^\s:]+)\s*:\s*(.*)$").captures(body);
            let id = described
                .as_ref()
                .and_then(|p| p.get(2))
                .or_else(|| special.as_ref().and_then(|p| p.get(1)))
                .or_else(|| attr.as_ref().and_then(|p| p.get(1)))
                .map_or_else(
                    || body.split_ascii_whitespace().next().unwrap_or_default(),
                    |m| m.as_str(),
                );
            let (id, class) = class_suffix(id);
            let i = g.ensure(id, Shape::Round);
            let node = &mut g.nodes[i];
            if let Some(p) = described {
                node.label = p[1].into();
            }
            if let Some(p) = attr {
                node.sections = vec![vec![(p[2].into(), Tone::None)]];
            }
            if let Some(class) = class {
                node.class = Some(class.into());
            }
            if let Some(p) = special {
                match &p[2] {
                    "choice" => {
                        node.shape = Shape::Diamond;
                        node.label = " ".into();
                    }
                    "fork" | "join" => {
                        node.shape = Shape::Rect;
                        node.label = p[2].into();
                        node.tone = Tone::Chrome;
                    }
                    _ => (),
                }
            }
            if opens {
                scopes.push(id.into());
            }
        } else if let Some(p) = re!(r"^(\S+)\s*-->\s*([^\s:]+)\s*(?::\s*(.*))?$").captures(&line) {
            let scope = scopes.last().map(String::as_str);
            let from = state_ref(&mut g, &p[1], scope, true);
            let to = state_ref(&mut g, &p[2], scope, false);
            arrow(
                &mut g,
                from,
                to,
                p.get(3)
                    .map_or_else(String::new, |m| clean_label(m.as_str())),
            );
        } else if let Some(p) = re!(r"^([^\s:]+)\s*:\s*(.*)$")
            .captures(&line)
            .or_else(|| re!(r"^([\w-]+)()$").captures(&line))
        {
            let i = g.ensure(&p[1], Shape::Round);
            if !p[2].is_empty() {
                let sections = &mut g.nodes[i].sections;
                if sections.is_empty() {
                    sections.push(Vec::new());
                }
                sections[0].push((p[2].into(), Tone::None));
            }
        } else {
            g.style(&line, true);
        }
    }
    finish(g, flow_in(source.args, &[]), cols)
}

fn entity(g: &mut Graph, raw: &str) -> usize {
    let (raw, class) = class_suffix(raw.trim());
    let p = re!(r#"^"?([^\["]+)"?(?:\["?([^\]"]*)"?\])?$"#).captures(raw);
    let id = p.as_ref().map_or("", |p| p[1].trim());
    let i = g.ensure(id, Shape::Rect);
    if let Some(alias) = p.as_ref().and_then(|p| p.get(2)) {
        g.nodes[i].label = alias.as_str().into();
    }
    if let Some(class) = class {
        g.nodes[i].class = Some(class.into());
    }
    i
}

fn er_card(raw: &str) -> &str {
    match raw.trim().to_ascii_lowercase().as_str() {
        "|o" | "o|" | "one or zero" | "zero or one" => "0..1",
        "||" | "only one" | "1" | "one" => "1",
        "}o" | "o{" | "zero or more" | "zero or many" | "many(0)" | "many" | "0+" => "0..*",
        "}|" | "|{" | "one or more" | "one or many" | "many(1)" | "1+" => "1..*",
        _ => "",
    }
}

pub(crate) fn er(source: &Source<'_>, cols: usize) -> Drawing {
    let mut g = Graph::default();
    let mut open: Option<usize> = None;
    let rel = re!(
        r#"^("[^"]+"|[\pL\pN_-]+(?:\[[^\]]*\])?)\s*([|}][|o]|o\|)(--|\.\.)([|o][|{])\s*("[^"]+"|[\pL\pN_-]+(?:\[[^\]]*\])?)\s*:\s*(.*)$"#
    );
    let words = re!(
        r#"^("[^"]+"|[\pL\pN_-]+(?:\[[^\]]*\])?)\s+(.+?)\s+(to|optionally to)\s+(.+?)\s+("[^"]+"|[\pL\pN_-]+(?:\[[^\]]*\])?)\s*:\s*(.*)$"#
    );
    for line in statements(&source.lines) {
        if let Some(i) = open {
            if line.starts_with('}') {
                open = None;
            } else {
                let parts = re!(
                    r#"^(\S+)\s+(\S+)\s*((?:PK|FK|UK)(?:\s*,\s*(?:PK|FK|UK))*)?\s*(?:"(.*)")?$"#
                )
                .captures(&line);
                let (text, tone) = parts.map_or((line.clone(), Tone::None), |p| {
                    let mut text = format!("{} {}", &p[1], &p[2]);
                    let mut tone = Tone::None;
                    if let Some(keys) = p.get(3) {
                        text.push(' ');
                        text.push_str(keys.as_str());
                        tone = Tone::Yellow;
                    }
                    (text, tone)
                });
                if g.nodes[i].sections.is_empty() {
                    g.nodes[i].sections.push(Vec::new());
                }
                g.nodes[i].sections[0].push((text, tone));
            }
        } else if let Some(head) = line.strip_suffix('{') {
            open = Some(entity(&mut g, head.trim()));
        } else if re!(r"^direction\b").is_match(&line) {
            continue;
        } else if let Some(p) = rel.captures(&line).or_else(|| words.captures(&line)) {
            let from = entity(&mut g, &p[1]);
            let to = entity(&mut g, &p[5]);
            let style = if matches!(&p[3], ".." | "optionally to") {
                Stroke::Dotted
            } else {
                Stroke::Solid
            };
            let label = format!(
                "{} {} {}",
                er_card(&p[2]),
                clean_label(&p[6]),
                er_card(&p[4])
            );
            g.edges.push(Edge {
                from,
                to,
                label,
                style,
                head: None,
                tail: None,
            });
        } else if re!(r#"^(?:"[^"]+"|[\pL\pN_-]+(?:\[[^\]]*\])?)(?::::[\w-]+)?$"#).is_match(&line) {
            entity(&mut g, &line);
        } else {
            g.style(&line, true);
        }
    }
    finish(g, flow_in(source.args, &[]), cols)
}

pub(crate) fn requirement(source: &Source<'_>, cols: usize) -> Drawing {
    let mut g = Graph::default();
    let mut open: Option<usize> = None;
    for line in statements(&source.lines) {
        if let Some(i) = open {
            if line.starts_with('}') {
                open = None;
            } else if let Some(p) = re!(r"^(\w+)\s*:\s*(.*)$").captures(&line) {
                let label = format!("{}{}", p[1][..1].to_uppercase(), p[1][1..].to_lowercase());
                if g.nodes[i].sections.is_empty() {
                    g.nodes[i].sections.push(Vec::new());
                }
                g.nodes[i].sections[0].push((format!("{label}: {}", unquote(&p[2])), Tone::None));
            }
        } else if let Some(p) = re!(r#"^(\w+)\s+("[^"]+"|\S+)\s*\{$"#).captures(&line) {
            let kind = &p[1];
            let (name, class) = class_suffix(unquote(&p[2]));
            let label = match kind.to_ascii_lowercase().as_str() {
                "requirement" => "requirement",
                "functionalrequirement" => "functional requirement",
                "interfacerequirement" => "interface requirement",
                "performancerequirement" => "performance requirement",
                "physicalrequirement" => "physical requirement",
                "designconstraint" => "design constraint",
                "element" => "element",
                _ => kind,
            };
            let i = g.node(name);
            let node = &mut g.nodes[i];
            node.label = format!("<<{label}>>\n{name}");
            node.shape = if label == "element" {
                Shape::Round
            } else {
                Shape::Rect
            };
            node.text_tone = if label == "element" {
                Tone::Cyan
            } else {
                Tone::Purple
            };
            if let Some(class) = class {
                node.class = Some(class.into());
            }
            open = Some(i);
        } else {
            let rel = re!(r#"^("[^"]+"|\S+)\s+-\s*(\w+)\s*->\s+("[^"]+"|\S+)$"#)
                .captures(&line)
                .map(|p| (p, false))
                .or_else(|| {
                    re!(r#"^("[^"]+"|\S+)\s+<-\s*(\w+)\s*-\s+("[^"]+"|\S+)$"#)
                        .captures(&line)
                        .map(|p| (p, true))
                });
            if let Some((p, reversed)) = rel {
                let from = g.node(unquote(&p[if reversed { 3 } else { 1 }]));
                let to = g.node(unquote(&p[if reversed { 1 } else { 3 }]));
                g.edges.push(Edge {
                    from,
                    to,
                    label: format!("<<{}>>", &p[2]),
                    style: Stroke::Dotted,
                    head: Some(Marker::Arrow),
                    tail: None,
                });
            } else {
                g.style(&line, true);
            }
        }
    }
    finish(g, flow_in(source.args, &[]), cols)
}

fn call_args(body: &str) -> Vec<&str> {
    let mut quoted = false;
    let mut start = 0;
    let mut args = Vec::new();
    for (i, ch) in body.char_indices() {
        if ch == '"' {
            quoted = !quoted;
        } else if ch == ',' && !quoted {
            args.push(&body[start..i]);
            start = i + 1;
        }
    }
    args.push(&body[start..]);
    args.into_iter()
        .map(str::trim)
        .filter(|s| !s.starts_with('$'))
        .map(unquote)
        .collect()
}

pub(crate) fn c4(source: &Source<'_>, cols: usize) -> Drawing {
    let mut g = Graph::default();
    let mut title = None;
    for line in statements(&source.lines) {
        if let Some(p) = re!(r"^(\w+)\s*\((.*)\)\s*\{?$").captures(&line) {
            let keyword = p[1].to_ascii_lowercase();
            let base = keyword.strip_suffix("_ext").unwrap_or(&keyword);
            let args = call_args(&p[2]);
            let arg = |i| args.get(i).copied().unwrap_or("");
            let id = arg(0);
            let label = args.get(1).copied().unwrap_or(id);
            let a = arg(2);
            let b = arg(3);
            let db = if base.ends_with("db") {
                Shape::Round
            } else {
                Shape::Rect
            };
            let element = match base {
                "person" => Some(("person", "", a, Shape::Stadium, Tone::Blue)),
                "system" | "systemdb" | "systemqueue" => Some(("system", "", a, db, Tone::Cyan)),
                "container" | "containerdb" | "containerqueue" => {
                    Some(("container", a, b, db, Tone::Green))
                }
                "component" | "componentdb" | "componentqueue" => {
                    Some(("component", a, b, db, Tone::Purple))
                }
                _ => None,
            };
            if let Some((kind, tech, desc, shape, tone)) = element {
                let i = g.node(id);
                let node = &mut g.nodes[i];
                let ext = base != keyword;
                node.label = format!("<<{kind}>>\n{label}");
                node.shape = shape;
                node.tone = if ext { Tone::Chrome } else { tone };
                node.text_tone = if ext { Tone::None } else { tone };
                let mut section = Vec::new();
                if !tech.is_empty() {
                    section.push((format!("[{tech}]"), Tone::Chrome));
                }
                if !desc.is_empty() {
                    section.push((desc.into(), Tone::None));
                }
                node.sections = vec![section];
            } else if re!(r"^(?:bi)?rel(?:_\w+)?$").is_match(&keyword) {
                let (a_id, b_id) = if keyword.contains("back") {
                    (arg(1), id)
                } else {
                    (id, arg(1))
                };
                let from = g.node(a_id);
                let to = g.node(b_id);
                let tech = args.get(3).map(|s| format!("[{s}]"));
                let label = [Some(a), tech.as_deref()]
                    .into_iter()
                    .flatten()
                    .filter(|s| !s.trim().is_empty())
                    .collect::<Vec<_>>()
                    .join(" ");
                arrow(&mut g, from, to, label);
                if keyword.starts_with("bi") {
                    g.edges.last_mut().unwrap().tail = Some(Marker::Arrow);
                }
            } else if keyword == "relindex" {
                let from = g.node(arg(1));
                let to = g.node(arg(2));
                arrow(&mut g, from, to, format!("{id}. {b}"));
            }
        } else if title.is_none() {
            title = re!(r"^title\s+(.*)$").captures(&line).map(|p| p[1].into());
        }
    }
    finish(g, Flow::Down, cols).map(|(rows, _)| (rows, title))
}

pub(crate) fn architecture(source: &Source<'_>, cols: usize) -> Drawing {
    let mut g = Graph::default();
    let (mut h, mut v) = (0, 0);
    for line in statements(&source.lines) {
        if let Some(p) = re!(r"^(service|junction)\s+([\w-]+)(?:\(([^)]*)\))?(?:\[([^\]]*)\])?").captures(&line) {
            let i = g.node(&p[2]);
            let node = &mut g.nodes[i];
            if &p[1] == "junction" {
                node.label = "•".into(); node.shape = Shape::Round; node.text_tone = Tone::None;
            } else {
                node.label = clean_label(p.get(4).map_or(&p[2], |m| m.as_str()));
                node.shape = match p.get(3).map(|m| m.as_str()) {
                    Some("database" | "disk" | "internet" | "cloud") => Shape::Round,
                    _ => Shape::Rect,
                };
                node.text_tone = Tone::Cyan;
            }
        } else if let Some(p) = re!(r"^([\w-]+)(?:\{group\})?\s*:\s*([LRTB])\s*(<)?-(?:-)?(>)?\s*([LRTB])\s*:\s*([\w-]+)(?:\{group\})?$").captures(&line) {
            let a = g.node(&p[1]);
            let b = g.node(&p[6]);
            let side = &p[2];
            let left = p.get(3).map(|_| Marker::Arrow);
            let right = p.get(4).map(|_| Marker::Arrow);
            let (from, to, head, tail) = if matches!(side, "L" | "T") { (b, a, left, right) } else { (a, b, right, left) };
            g.edges.push(Edge { from, to, label: String::new(), style: Stroke::Solid, head, tail });
            if matches!(side, "L" | "R") { h += 1; } else { v += 1; }
        }
    }
    finish(g, if h > v { Flow::Right } else { Flow::Down }, cols)
}
