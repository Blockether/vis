use std::{collections::HashMap, f64::consts::TAU};

use crate::{
    Drawing, Source,
    canvas::{
        Canvas, Row, Tone, clean_label, clip, pad_right, re, row, seg_clip, series, width,
        wrap_words,
    },
};

fn body<'a>(source: &'a Source<'a>) -> Vec<&'a str> {
    source
        .lines
        .iter()
        .map(|line| line.split_once("%%").map_or(*line, |(text, _)| text).trim())
        .filter(|s| !s.is_empty() && !re!(r"^(?:accTitle|accDescr)\b").is_match(s))
        .collect()
}

fn title(lines: &[&str]) -> Option<String> {
    lines.iter().find_map(|s| {
        re!(r"^title\s+(.*)$")
            .captures(s)
            .map(|p| clean_label(&p[1]))
    })
}

fn number(s: &str) -> Option<f64> {
    re!(r"-?[0-9]+(?:\.[0-9]+)?(?:[eE]-?[0-9]+)?")
        .find(s)?
        .as_str()
        .parse::<f64>()
        .ok()
        .filter(|n| n.is_finite())
}

fn fixed(value: f64, precision: usize) -> String {
    let scale = 10_f64.powi(precision as i32);
    let rounded = (value.abs() * scale).round().copysign(value) / scale;
    format!("{rounded:.precision$}")
}

fn number_text(value: f64) -> String {
    if value.fract() == 0.0 {
        (value as i64).to_string()
    } else {
        fixed(value, if value.abs() < 1.0 { 3 } else { 2 })
    }
}

fn bars(value: f64, top: f64, cells: usize) -> String {
    let fill = if top > 0.0 {
        ((value.max(0.0) / top) * cells as f64).round() as usize
    } else {
        0
    };
    "█".repeat(fill.min(cells.saturating_mul(100)))
}

fn widest<'a>(texts: impl IntoIterator<Item = &'a str>) -> usize {
    texts.into_iter().map(width).max().unwrap_or(1).max(1)
}

fn disc_slice(ends: &[(usize, f64)], w: usize, h: usize, x: usize, y: usize) -> Option<usize> {
    let nx = (x as f64 + 0.5) / (w as f64 / 2.0) - 1.0;
    let ny = (y as f64 + 0.5) / (h as f64 / 2.0) - 1.0;
    if ends.is_empty() || nx * nx + ny * ny > 1.0 {
        return None;
    }
    let angle = nx.atan2(-ny);
    let turn = (if angle < 0.0 { angle + TAU } else { angle }) / TAU;
    ends.iter()
        .find(|(_, end)| turn < *end)
        .or_else(|| ends.last())
        .map(|(i, _)| *i)
}

pub(crate) fn pie(source: &Source<'_>, cols: usize, aspect: f64) -> Drawing {
    let body = body(source);
    let show_data = source.args.contains("showData") || body.contains(&"showData");
    let slices: Vec<_> = body
        .iter()
        .filter_map(|line| {
            let match_ = re!(r#"^"([^"]*)"\s*:\s*(\S+)$"#).captures(line)?;
            Some((clean_label(&match_[1]), number(&match_[2]).unwrap_or(0.0)))
        })
        .collect();
    if slices.is_empty() {
        return Err("empty pie chart".into());
    }
    let sum: f64 = slices.iter().map(|(_, v)| v.max(0.0)).sum();
    let notes: Vec<_> = slices
        .iter()
        .map(|(_, value)| {
            let mut note = format!("{}%", fixed(100.0 * (value.max(0.0) / sum.max(1e-9)), 1));
            if show_data {
                note.push_str(&format!(" ({})", number_text(*value)));
            }
            note
        })
        .collect();
    let note_w = widest(notes.iter().map(String::as_str));
    let label_w = widest(slices.iter().map(|(s, _)| s.as_str())).min(cols / 3);
    let legend_w = 3 + note_w + label_w;
    let side = cols.saturating_sub(legend_w + 2) >= 8;
    let d = if side { cols - legend_w - 2 } else { cols }.min(20) & !1;
    let label_w = if side {
        label_w
    } else {
        label_w.min(cols.saturating_sub(3 + note_w)).max(1)
    };
    let mut legend: Vec<Row> = slices
        .iter()
        .enumerate()
        .map(|(i, (label, _))| {
            vec![
                ("■ ".into(), series(i)),
                (pad_right(&clip(label, label_w), label_w), Tone::Text),
                (" ".into(), Tone::None),
                (notes[i].clone(), Tone::Chrome),
            ]
        })
        .collect();
    let mut ends = Vec::new();
    if sum > 0.0 {
        let mut total = 0.0;
        for (i, (_, value)) in slices.iter().enumerate() {
            if *value > 0.0 {
                total += value / sum;
                ends.push((i, total));
            }
        }
    }
    let mut disc: Vec<Row> = Vec::new();
    if !ends.is_empty() {
        let h = ((2.0 * d as f64 / aspect.max(1.0)).round() as usize).max(2);
        for r in 0..h.div_ceil(2) {
            let y = 2 * r;
            let mut l: Row = Vec::new();
            for x in 0..d {
                let a = disc_slice(&ends, d, h, x, y);
                let b = (y + 1 < h)
                    .then(|| disc_slice(&ends, d, h, x, y + 1))
                    .flatten();
                let (glyph, tone) = match (a, b) {
                    (Some(i), Some(_)) => ('█', series(i)),
                    (Some(i), None) => ('▀', series(i)),
                    (None, Some(i)) => ('▄', series(i)),
                    _ => (' ', Tone::None),
                };
                if let Some((text, last)) = l.last_mut()
                    && *last == tone
                {
                    text.push(glyph);
                } else {
                    l.push((glyph.into(), tone));
                }
            }
            disc.push(l);
        }
    }
    let rows = if disc.is_empty() {
        legend
    } else if side {
        let height = disc.len().max(legend.len());
        let top = (height - legend.len()) / 2;
        disc.resize(height, vec![(" ".repeat(d), Tone::None)]);
        for (i, l) in disc.iter_mut().enumerate() {
            l.push(("  ".into(), Tone::None));
            if let Some(rest) = i.checked_sub(top).and_then(|i| legend.get_mut(i)) {
                l.append(rest);
            }
        }
        disc
    } else {
        disc.push(Vec::new());
        disc.append(&mut legend);
        disc
    };
    Ok((
        rows.into_iter().map(|r| row(seg_clip(r, cols))).collect(),
        title(&body),
    ))
}

fn bracket_list(text: &str) -> Vec<String> {
    re!(r"\[(.*)\]")
        .captures(text)
        .map_or_else(Vec::new, |p| p[1].split(',').map(clean_label).collect())
}

pub(crate) fn xy_chart(source: &Source<'_>, cols: usize) -> Drawing {
    let body = body(source);
    let mut categories = body
        .iter()
        .find(|s| s.starts_with("x-axis"))
        .map_or_else(Vec::new, |s| bracket_list(s));
    let items: Vec<_> = body
        .iter()
        .filter_map(|line| {
            let p = re!(r#"^(bar|line)\s*(?:"([^"]*)")?\s*(\[.*\])$"#).captures(line)?;
            let kind = p.get(1)?.as_str();
            let name = p.get(2).map(|m| m.as_str());
            let values = bracket_list(&p[3])
                .iter()
                .map(|s| number(s).unwrap_or(0.0))
                .collect::<Vec<_>>();
            Some((kind, name, values))
        })
        .collect();
    if items.is_empty() {
        return Err("empty xy chart".into());
    }
    let n = items
        .iter()
        .map(|(_, _, v)| v.len())
        .max()
        .unwrap()
        .max(categories.len());
    categories.extend((categories.len()..n).map(|i| (i + 1).to_string()));
    let values = || items.iter().flat_map(|(_, _, v)| v.iter().copied());
    let top = values().fold(0.0, f64::max);
    let label_w = widest(categories.iter().map(String::as_str)).min(cols / 3);
    let value_w = values()
        .map(|v| width(&number_text(v)))
        .max()
        .unwrap_or(1)
        .max(1);
    let cells = cols.saturating_sub(label_w + value_w + 3).max(4);
    let mut out = Vec::new();
    if items.len() > 1 {
        let mut legend = Vec::new();
        for (i, (kind, name, _)) in items.iter().enumerate() {
            legend.push(((if *kind == "bar" { "█ " } else { "● " }).into(), series(i)));
            let name = name.map_or_else(|| format!("{kind} {}", i + 1), str::to_owned);
            legend.push((format!("{name}  "), Tone::Chrome));
        }
        out.push(row(legend));
    }
    for (i, label) in categories.iter().enumerate() {
        for (j, (kind, _, values)) in items.iter().enumerate() {
            let value = values.get(i).copied().unwrap_or(0.0);
            let l = if j == 0 {
                pad_right(&clip(label, label_w), label_w)
            } else {
                " ".repeat(label_w)
            };
            let mut line = vec![(l, Tone::Text), (" ".into(), Tone::None)];
            if *kind == "bar" {
                line.push((bars(value, top, cells), series(j)));
            } else {
                let pos = (((cells - 1) as f64 * (value / top.max(1e-9)) + 0.5).floor() as usize)
                    .min(cells);
                line.push(("·".repeat(pos), Tone::Chrome));
                line.push(("●".into(), series(j)));
            }
            line.push((format!(" {}", number_text(value)), Tone::Chrome));
            out.push(row(line));
        }
    }
    Ok((out, title(&body)))
}

pub(crate) fn radar(source: &Source<'_>, cols: usize) -> Drawing {
    let body = body(source);
    let axes: Vec<_> = body
        .iter()
        .filter_map(|s| s.strip_prefix("axis"))
        .flat_map(|s| s.split(','))
        .filter_map(|axis| {
            let p = re!(r#"^\s*([\w-]+)(?:\["?([^\]"]*)"?\])?"#).captures(axis)?;
            let id = p.get(1)?.as_str();
            let label = p.get(2).map_or(id, |m| m.as_str());
            Some((id, label))
        })
        .collect();
    let curves: Vec<_> = body
        .iter()
        .filter_map(|s| {
            let p = re!(r#"^curve\s+([\w-]+)(?:\["?([^\]"]*)"?\])?\s*\{(.*)\}"#).captures(s)?;
            let label = p.get(2).or_else(|| p.get(1))?.as_str();
            let text = p.get(3)?.as_str();
            let values: HashMap<_, _> = if text.contains(':') {
                re!(r"([\w-]+)\s*:\s*(-?[0-9.]+)")
                    .captures_iter(text)
                    .filter_map(|p| Some((p.get(1)?.as_str(), p[2].parse::<f64>().ok()?)))
                    .collect()
            } else {
                axes.iter()
                    .map(|(id, _)| *id)
                    .zip(text.split(',').map(|s| number(s).unwrap_or(0.0)))
                    .collect()
            };
            Some((label, values))
        })
        .collect();
    if axes.is_empty() || curves.is_empty() {
        return Err("empty radar chart".into());
    }
    let top = body
        .iter()
        .find_map(|s| re!(r"^max\s+(\S+)").captures(s).and_then(|p| number(&p[1])))
        .unwrap_or_else(|| {
            curves
                .iter()
                .flat_map(|(_, v)| v.values().copied())
                .fold(1.0, f64::max)
        });
    let label_w = widest(axes.iter().map(|(_, s)| *s)).min(cols / 3);
    let cells = cols.saturating_sub(label_w + 8).max(4);
    let legend = curves
        .iter()
        .enumerate()
        .flat_map(|(i, (label, _))| {
            [
                ("█ ".into(), series(i)),
                (format!("{label}  "), Tone::Chrome),
            ]
        })
        .collect();
    let mut out = vec![row(seg_clip(legend, cols))];
    for (id, label) in axes {
        for (i, (_, values)) in curves.iter().enumerate() {
            let value = values.get(id).copied().unwrap_or(0.0);
            out.push(row(vec![
                (
                    if i == 0 {
                        pad_right(&clip(label, label_w), label_w)
                    } else {
                        " ".repeat(label_w)
                    },
                    Tone::Text,
                ),
                (" ".into(), Tone::None),
                (bars(value, top, cells), series(i)),
                (format!(" {}", number_text(value)), Tone::Chrome),
            ]));
        }
    }
    Ok((out, title(&body)))
}

pub(crate) fn sankey(source: &Source<'_>, cols: usize) -> Drawing {
    let body = body(source);
    let mut sources: Vec<(&str, Vec<(&str, f64)>)> = Vec::new();
    let mut top: f64 = 0.0;
    let mut target_w = 1;
    for line in body {
        let mut fields = re!(r#""(?:[^"]|"")*"|[^,]+"#).find_iter(line).map(|m| {
            let t = m.as_str().trim();
            let t = t.strip_prefix('"').unwrap_or(t);
            t.strip_suffix('"').unwrap_or(t)
        });
        if let (Some(a), Some(b), Some(value)) =
            (fields.next(), fields.next(), fields.next().and_then(number))
        {
            let i = sources
                .iter()
                .position(|(s, _)| *s == a)
                .unwrap_or_else(|| {
                    sources.push((a, Vec::new()));
                    sources.len() - 1
                });
            sources[i].1.push((b, value));
            target_w = target_w.max(width(b));
            top = top.max(value);
        }
    }
    if sources.is_empty() {
        return Err("empty sankey diagram".into());
    }
    let target_w = target_w.min(cols / 3);
    let cells = cols.saturating_sub(target_w + 16).max(4);
    let mut out = Vec::new();
    for (i, (source, items)) in sources.into_iter().enumerate() {
        let tone = series(i);
        let total = number_text(items.iter().map(|(_, v)| *v).sum());
        out.push(row(vec![(
            clip(&format!("{source} ({total})"), cols),
            tone,
        )]));
        for (j, (target, value)) in items.iter().enumerate() {
            out.push(row(vec![
                (
                    (if j + 1 == items.len() {
                        " └▶ "
                    } else {
                        " ├▶ "
                    })
                    .into(),
                    Tone::Chrome,
                ),
                (pad_right(&clip(target, target_w), target_w), Tone::Text),
                (" ".into(), Tone::None),
                (bars(*value, top, cells), tone),
                (format!(" {}", number_text(*value)), Tone::Chrome),
            ]));
        }
    }
    Ok((out, None))
}

pub(crate) fn journey(source: &Source<'_>, cols: usize) -> Drawing {
    let body = body(source);
    let task_re = re!(r"^(.+?)\s*:\s*([0-9]+)\s*(?::\s*(.*))?$");
    let label_w = body
        .iter()
        .filter(|s| !re!(r"^(?:title|section)\b").is_match(s))
        .filter_map(|s| task_re.captures(s).map(|p| width(&clean_label(&p[1]))))
        .max()
        .ok_or("empty journey")?
        .max(1)
        .min(cols / 2);
    let mut out = Vec::new();
    let mut section = 0;
    for line in &body {
        if re!(r"^title\b").is_match(line) {
            continue;
        }
        if let Some(p) = re!(r"^section\s+(.*)$").captures(line) {
            out.push(row(vec![(
                clip(&clean_label(&p[1]), cols),
                series(section),
            )]));
            section += 1;
        } else if let Some(p) = task_re.captures(line) {
            let score = p[2]
                .parse::<usize>()
                .map_err(|_| "cannot read: invalid score")?
                .min(5);
            let actor = p.get(3).map_or("", |m| m.as_str().trim());
            let tone = [
                Tone::Chrome,
                Tone::Red,
                Tone::Orange,
                Tone::Yellow,
                Tone::Green,
                Tone::Green,
            ][score];
            out.push(row(seg_clip(
                vec![
                    ("  ".into(), Tone::None),
                    (
                        pad_right(&clip(&clean_label(&p[1]), label_w), label_w),
                        Tone::Text,
                    ),
                    (" ".into(), Tone::None),
                    ("■".repeat(score), tone),
                    ("⬝".repeat(5 - score), Tone::Chrome),
                    (format!(" {score}  {actor}"), Tone::Chrome),
                ],
                cols,
            )));
        }
    }
    Ok((out, title(&body)))
}

struct VennEntry<'a> {
    set: bool,
    ids: Vec<&'a str>,
    label: Option<&'a str>,
    texts: Vec<&'a str>,
}

pub(crate) fn venn(source: &Source<'_>, cols: usize) -> Drawing {
    let body = body(source);
    let mut entries: Vec<VennEntry<'_>> = Vec::new();
    for line in &body {
        if let Some(p) = re!(r#"^(set|union)\s+([^\[\s]+)(?:\s*\["?([^\]"]*)"?\])?"#).captures(line)
        {
            entries.push(VennEntry {
                set: &p[1] == "set",
                ids: p.get(2).unwrap().as_str().split(',').collect(),
                label: p.get(3).map(|m| m.as_str()),
                texts: Vec::new(),
            });
        } else if let Some(e) = entries.last_mut()
            && let Some(p) = re!(r#"^text\s+([^\[\s]+)(?:\s*\["?([^\]"]*)"?\])?"#).captures(line)
        {
            e.texts
                .push(p.get(2).or_else(|| p.get(1)).unwrap().as_str());
        }
    }
    if entries.is_empty() {
        return Err("empty Venn diagram".into());
    }
    let sets: HashMap<_, _> = entries
        .iter()
        .filter(|e| e.set)
        .enumerate()
        .map(|(i, e)| (e.ids[0], (e.label.unwrap_or(e.ids[0]), series(i))))
        .collect();
    let mut out = Vec::new();
    for e in entries {
        let lookup = |id| sets.get(id).copied().unwrap_or((id, Tone::None));
        let head = if e.set {
            let (name, tone) = lookup(e.ids[0]);
            vec![("● ".into(), tone), (name.into(), Tone::Text)]
        } else {
            let mut l: Row = e.ids.iter().map(|id| ("●".into(), lookup(id).1)).collect();
            l.push((
                format!(
                    " {}",
                    e.ids
                        .iter()
                        .map(|id| lookup(id).0)
                        .collect::<Vec<_>>()
                        .join(" & ")
                ),
                Tone::Text,
            ));
            if let Some(label) = e.label {
                l.push((format!("  {label}"), Tone::Yellow));
            }
            l
        };
        out.push(row(seg_clip(head, cols)));
        out.extend(e.texts.into_iter().map(|t| {
            row(seg_clip(
                vec![("    · ".into(), Tone::Chrome), (t.into(), Tone::Text)],
                cols,
            ))
        }));
    }
    Ok((out, title(&body)))
}

const DOMAINS: [(&str, Tone); 5] = [
    ("complex", Tone::Purple),
    ("complicated", Tone::Blue),
    ("chaotic", Tone::Red),
    ("clear", Tone::Green),
    ("confusion", Tone::Yellow),
];

fn domain_box(name: &str, tone: Tone, items: &[String], cols: usize) -> Vec<Row> {
    let inner = cols.saturating_sub(4);
    let bar = "─".repeat(cols.saturating_sub(2));
    let title = format!("{}{}", name[..1].to_uppercase(), &name[1..]);
    let mut out = vec![
        vec![("┌".into(), tone), (bar.clone(), tone), ("┐".into(), tone)],
        vec![
            ("│ ".into(), tone),
            (pad_right(&clip(&title, inner), inner), tone),
            (" │".into(), tone),
        ],
    ];
    for item in items {
        for line in wrap_words(&format!("• {item}"), inner) {
            out.push(vec![
                ("│ ".into(), tone),
                (pad_right(&line, inner), Tone::Text),
                (" │".into(), tone),
            ]);
        }
    }
    out.push(vec![("└".into(), tone), (bar, tone), ("┘".into(), tone)]);
    out
}

pub(crate) fn cynefin(source: &Source<'_>, cols: usize) -> Drawing {
    let body = body(source);
    let mut items: [Vec<String>; 5] = std::array::from_fn(|_| Vec::new());
    let mut at = None;
    for line in &body {
        let word = line.split_ascii_whitespace().next().unwrap_or_default();
        if let Some(i) = DOMAINS
            .iter()
            .position(|(name, _)| word.eq_ignore_ascii_case(name))
        {
            at = Some(i);
        } else if let Some(i) = at
            && line.starts_with('"')
        {
            items[i].push(clean_label(line));
        }
    }
    let block = |i: usize, w| domain_box(DOMAINS[i].0, DOMAINS[i].1, &items[i], w);
    let half = (cols - 1) / 2;
    let mut out: Vec<Row> = Vec::new();
    if half >= 16 {
        for i in [0, 2] {
            let mut a = block(i, half);
            let mut b = block(i + 1, half);
            let height = a.len().max(b.len());
            let blank = vec![(" ".repeat(half), Tone::None)];
            a.resize(height, blank.clone());
            b.resize(height, blank);
            out.extend(a.into_iter().zip(b).map(|(mut a, b)| {
                a.push((" ".into(), Tone::None));
                a.extend(b);
                row(a)
            }));
        }
    } else {
        for i in 0..4 {
            out.extend(block(i, cols));
        }
    }
    if !items[4].is_empty() {
        out.extend(block(4, cols));
    }
    Ok((out, title(&body)))
}

pub(crate) fn event_modeling(source: &Source<'_>, cols: usize) -> Drawing {
    let body = body(source);
    let mut data: HashMap<&str, Vec<&str>> = HashMap::new();
    let mut open = None;
    for &line in &body {
        if let Some(name) = open {
            if line == "}" {
                open = None;
            } else {
                data.entry(name).or_default().push(line);
            }
        } else if re!(r"^data\s+(\S+)\s*\{").is_match(line) {
            open = re!(r"^data\s+(\S+)")
                .captures(line)
                .and_then(|p| p.get(1))
                .map(|m| m.as_str());
        }
    }
    let frames: Vec<_> = body
        .iter()
        .filter_map(|line| {
            re!(r"^(tf|timeframe|rf|resetframe)\s+(\S+)\s+(\S+)\s+(.+?)(?:\s*\[\[(.*)\]\])?\s*$")
                .captures(line)
        })
        .map(|p| {
            let kind = p[3].to_ascii_lowercase();
            let (kind, tone) = match kind.as_str() {
                "ui" => ("UI".into(), Tone::Text),
                "cmd" | "command" => ("Command".into(), Tone::Blue),
                "evt" | "event" => ("Event".into(), Tone::Orange),
                "rmo" | "readmodel" => ("Read model".into(), Tone::Green),
                "pcr" | "processor" | "automation" => ("Processor".into(), Tone::Purple),
                _ => (kind, Tone::Text),
            };
            (
                p.get(2).unwrap().as_str(),
                kind,
                tone,
                p.get(4).unwrap().as_str(),
                p.get(5).map(|m| m.as_str()),
                p[1].starts_with('r'),
            )
        })
        .collect();
    if frames.is_empty() {
        return Err("empty event model".into());
    }
    let kind_w = widest(frames.iter().map(|(_, label, ..)| label.as_str()));
    let mut out = Vec::new();
    for (n, kind, tone, name, data_ref, reset) in frames {
        out.push(row(seg_clip(
            vec![
                (format!("{n} "), Tone::Chrome),
                ("┃".into(), tone),
                (format!(" {}  ", pad_right(&kind, kind_w)), tone),
                (name.into(), Tone::Text),
                ((if reset { "  ⟳" } else { "" }).into(), Tone::Chrome),
            ],
            cols,
        )));
        if let Some(lines) = data_ref.and_then(|key| data.get(key)) {
            for &line in lines {
                out.push(row(seg_clip(
                    vec![
                        (
                            " ".repeat(n.encode_utf16().count() + 3 + kind_w),
                            Tone::None,
                        ),
                        ("  ".into(), Tone::None),
                        (line.into(), Tone::Chrome),
                    ],
                    cols,
                )));
            }
        }
    }
    Ok((out, None))
}

pub(crate) fn packet(source: &Source<'_>, cols: usize) -> Drawing {
    let lines = body(source);
    let mut fields: Vec<(usize, usize, &str)> = Vec::new();
    for line in &lines {
        if let Some(p) = re!(r#"^(\d+)(?:-(\d+))?\s*:\s*"?([^"]*)"?$"#).captures(line) {
            let start: usize = p[1].parse().map_err(|_| "cannot read: integer overflow")?;
            let end = p
                .get(2)
                .map_or(Ok(start), |p| p.as_str().parse())
                .map_err(|_| "cannot read: integer overflow")?;
            fields.push((start, end, p.get(3).unwrap().as_str()));
        } else if let Some(p) = re!(r#"^\+(\d+)\s*:\s*"?([^"]*)"?$"#).captures(line) {
            let start = fields.last().map_or(0, |f| f.1.saturating_add(1));
            let count: usize = p[1].parse().map_err(|_| "cannot read: integer overflow")?;
            fields.push((
                start,
                start.saturating_add(count).saturating_sub(1),
                p.get(2).unwrap().as_str(),
            ));
        }
    }
    if fields.is_empty() {
        return Err("empty packet".into());
    }
    let bit = ((cols - 1) / 32).max(1);
    let per = if cols > 32 { 32 } else { (cols - 1).max(8) };
    let mut groups = std::collections::BTreeMap::<_, Vec<_>>::new();
    for (i, (start, end, label)) in fields.into_iter().enumerate() {
        if end / per > start / per + 8192 {
            return Err("cannot read: packet range too large".into());
        }
        for r in start / per..=end / per {
            groups.entry(r).or_default().push((
                start.max(r * per),
                end.min(r.saturating_mul(per).saturating_add(per - 1)),
                i,
                label,
            ));
        }
    }
    let mut rows = Vec::new();
    for (_, mut group) in groups {
        group.sort_by_key(|g| g.0);
        let mut top = Vec::new();
        let mut middle = Vec::new();
        let mut bottom = Vec::new();
        for (i, (start, end, at, label)) in group.into_iter().enumerate() {
            let w = bit
                .saturating_mul(end.saturating_add(1).saturating_sub(start))
                .saturating_sub(1);
            let horizontal = "─".repeat(w);
            top.push((
                format!("{}{horizontal}", if i == 0 { '┌' } else { '┬' }),
                Tone::Chrome,
            ));
            bottom.push((
                format!("{}{horizontal}", if i == 0 { '└' } else { '┴' }),
                Tone::Chrome,
            ));
            let text = clip(label, w);
            let text = format!("{}{text}", " ".repeat(w.saturating_sub(width(&text)) / 2));
            middle.extend([
                ("│".into(), Tone::Chrome),
                (pad_right(&text, w), series(at)),
            ]);
        }
        top.push(("┐".into(), Tone::Chrome));
        middle.push(("│".into(), Tone::Chrome));
        bottom.push(("┘".into(), Tone::Chrome));
        rows.extend([row(top), row(middle), row(bottom)]);
    }
    Ok((rows, title(&lines)))
}

struct Point {
    x: f64,
    y: f64,
    label: String,
    tone: Tone,
    mark: &'static str,
}

fn plot(
    points: &[Point],
    links: &[(String, String)],
    axis: &[String],
    quadrants: Option<[String; 4]>,
    cols: usize,
    height: usize,
) -> Vec<Row> {
    let mut canvas = Canvas::new(height + 2, cols);
    let last = cols.saturating_sub(5);
    let at = |p: &Point| {
        (
            height - 1 - ((height - 1) as f64 * p.y.clamp(0.0, 1.0)).round() as usize,
            2 + (last as f64 * p.x.clamp(0.0, 1.0)).round() as usize,
        )
    };
    let by_label: HashMap<_, _> = points.iter().map(|p| (p.label.as_str(), p)).collect();
    for r in 0..height {
        canvas.put(r, 0, "│", Tone::Chrome);
    }
    canvas.put(
        height,
        0,
        &format!("└{}", "─".repeat(cols - 1)),
        Tone::Chrome,
    );
    if let Some([q1, q2, q3, q4]) = quadrants {
        let mid = 1 + cols.saturating_sub(2) / 2;
        for r in 0..height {
            canvas.put(r, mid, "·", Tone::Chrome);
        }
        canvas.put(
            height / 2,
            1,
            &"·".repeat(cols.saturating_sub(2)),
            Tone::Chrome,
        );
        for (text, r, c, tone) in [
            (q2, 0, 2, Tone::Blue),
            (q1, 0, mid + 2, Tone::Green),
            (q3, height - 1, 2, Tone::Orange),
            (q4, height - 1, mid + 2, Tone::Purple),
        ] {
            canvas.put(r, c, &clip(&text, (mid - 1).saturating_sub(3)), tone);
        }
    }
    for (from, to) in links {
        let (Some(a), Some(b)) = (by_label.get(from.as_str()), by_label.get(to.as_str())) else {
            continue;
        };
        let (r1, c1) = at(a);
        let (r2, c2) = at(b);
        let steps = r1.abs_diff(r2).max(c1.abs_diff(c2));
        for i in 1..steps {
            let f = i as f64 / steps as f64;
            let r = (r1 as f64 + f * (r2 as f64 - r1 as f64)).round() as usize;
            let c = (c1 as f64 + f * (c2 as f64 - c1 as f64)).round() as usize;
            if canvas.free(r, c) {
                canvas.put(r, c, "·", Tone::Chrome);
            }
        }
    }
    for p in points {
        let (r, c) = at(p);
        let full = format!(" {}", p.label);
        let mut text = clip(&full, cols.saturating_sub(c + 1));
        let lead = if width(&text) < width(&full) && c > cols / 2 {
            text = format!("{} ", p.label);
            c.saturating_sub(width(&text)).max(1)
        } else {
            c + 1
        };
        canvas.put(r, c, p.mark, p.tone);
        canvas.put(r, lead, &text, Tone::Text);
    }
    for (i, label) in axis.iter().enumerate() {
        let c = if axis.len() == 1 {
            2
        } else {
            (2.0 + ((last as f64 - width(label) as f64) * i as f64 / (axis.len() - 1) as f64 + 0.5)
                .floor()) as usize
        };
        canvas.put(height + 1, c, label, Tone::Chrome);
    }
    canvas.rows()
}

fn pair(s: &str) -> Option<(f64, f64)> {
    let p = re!(r"\[\s*(-?[\d.]+)\s*,\s*(-?[\d.]+)\s*\]").captures(s)?;
    Some((p[1].parse().ok()?, p[2].parse().ok()?))
}

pub(crate) fn quadrant(source: &Source<'_>, cols: usize) -> Drawing {
    let lines = body(source);
    let mut styles = HashMap::new();
    let mut labels = [String::new(), String::new(), String::new(), String::new()];
    let mut axes = [Vec::new(), Vec::new()];
    let mut headings = false;
    for line in &lines {
        if re!(r"^(?:x-axis|y-axis|quadrant-\d)").is_match(line) {
            headings = true;
        }
        if let Some(p) = re!(r"^classDef\s+(\S+)\s+(.*)$").captures(line) {
            styles.insert(p.get(1).unwrap().as_str(), p.get(2).unwrap().as_str());
        }
        if let Some(p) = re!(r"^quadrant-([1-4])\s+(.*)$").captures(line) {
            labels[p[1].parse::<usize>().unwrap() - 1] = clean_label(&p[2]);
        }
        if let Some(p) = re!(r"^([xy])-axis\s+(.+?)(?:\s*-->\s*(.+))?$").captures(line) {
            axes[usize::from(&p[1] == "y")] = (2..=3)
                .filter_map(|i| p.get(i).map(|p| clean_label(p.as_str())))
                .collect();
        }
    }
    let color = re!(r"color:\s*(#?\w+)");
    let points: Vec<_> = lines
        .iter()
        .filter_map(|line| {
            let p = re!(r"^(.+?)(?::::(\S+))?\s*:\s*(\[.*\].*)$").captures(line)?;
            let (x, y) = pair(&p[3])?;
            let spec = color.captures(&p[3]).or_else(|| {
                p.get(2)
                    .and_then(|s| styles.get(s.as_str()))
                    .and_then(|s| color.captures(s))
            });
            let tone = spec
                .and_then(|m| crate::graph::colour_tone(&m[1]))
                .unwrap_or(Tone::Cyan);
            Some(Point {
                x,
                y,
                label: clean_label(&p[1]),
                tone,
                mark: "●",
            })
        })
        .collect();
    if points.is_empty() && !headings {
        return Err("empty quadrant chart".into());
    }
    let mut rows = Vec::new();
    if let Some(y) = axes[1].get(1) {
        rows.push(vec![(format!("↑ {y}"), Tone::Chrome)]);
    }
    rows.extend(plot(
        &points,
        &[],
        &axes[0],
        Some(labels),
        cols,
        (cols / 3).clamp(10, 20),
    ));
    if let Some(y) = axes[1].first() {
        rows.push(vec![(format!("▼ {y}"), Tone::Chrome)]);
    }
    Ok((rows, title(&lines)))
}

pub(crate) fn wardley(source: &Source<'_>, cols: usize) -> Drawing {
    let lines = body(source);
    if lines.is_empty() {
        return Err("empty Wardley map".into());
    }
    let name = |s: &str| clean_label(re!(r"\s*\[.*$|\s*\(.*\)$").replace_all(s, "").trim());
    let mut points: Vec<_> = lines
        .iter()
        .filter_map(|line| {
            let p = re!(r"^(component|anchor)\s+(.+?)\s*(\[.*\].*)$").captures(line)?;
            let (y, x) = pair(&p[3])?;
            Some(Point {
                x,
                y,
                label: name(&p[2]),
                tone: if &p[1] == "anchor" {
                    Tone::Yellow
                } else {
                    Tone::Cyan
                },
                mark: "●",
            })
        })
        .collect();
    let mut links: Vec<_> = lines
        .iter()
        .filter_map(|line| {
            let p = re!(r"^(.+?)\s*-+>\s*(.+?)(?:\s*;.*)?$").captures(line)?;
            (!re!(r"^(?:evolution|evolve)\b").is_match(line)).then(|| (name(&p[1]), name(&p[2])))
        })
        .collect();
    let count = points.len();
    for line in &lines {
        let Some(p) = re!(r"^evolve\s+(.+?)\s+([\d.]+)$").captures(line) else {
            continue;
        };
        let Some(from) = points[..count]
            .iter()
            .find(|from| from.label == name(&p[1]))
        else {
            continue;
        };
        let Ok(x) = p[2].parse() else {
            continue;
        };
        let label = format!("{}'", from.label);
        links.push((from.label.clone(), label.clone()));
        points.push(Point {
            x,
            y: from.y,
            label,
            tone: Tone::Green,
            mark: "○",
        });
    }
    let stages = lines
        .iter()
        .find_map(|line| re!(r"^evolution\s+(.*)$").captures(line))
        .map_or_else(
            || {
                ["Genesis", "Custom", "Product", "Commodity"]
                    .map(str::to_owned)
                    .to_vec()
            },
            |p| {
                p[1].split("->")
                    .map(|s| re!(r"@[\d.]+").replace_all(s, "").trim().to_owned())
                    .collect()
            },
        );
    let axis: Vec<_> = stages
        .iter()
        .map(|s| clip(s, (cols / (2 * stages.len())).max(4)))
        .collect();
    let mut rows = vec![vec![("↑ visible".into(), Tone::Chrome)]];
    rows.extend(plot(
        &points,
        &links,
        &axis,
        None,
        cols,
        (2 * count).clamp(10, 22),
    ));
    rows.push(vec![("▼ invisible   evolution ▶".into(), Tone::Chrome)]);
    Ok((rows, title(&lines)))
}

const DAY: f64 = 86_400_000.0;

fn instant(text: &str, format: &str) -> Option<f64> {
    use time::{Date, Month, PrimitiveDateTime, Time};

    fn parse(mut text: &str, mut format: &str) -> Option<f64> {
        let (mut y, mut m, mut d, mut h, mut min, mut sec, mut millis) =
            (None, None, None, None, 0, 0, 0);
        while let Some(c) = format.chars().next() {
            if !matches!(c, 'Y' | 'y' | 'M' | 'D' | 'd' | 'H' | 'm' | 's' | 'S') {
                text = text.strip_prefix(c)?;
                format = &format[c.len_utf8()..];
                continue;
            }
            let n = format.bytes().take_while(|b| *b == c as u8).count();
            format = &format[n..];
            let max = if n == 1 {
                if matches!(c, 'Y' | 'y') { 4 } else { 2 }
            } else {
                n
            };
            let p = text
                .bytes()
                .take(max)
                .take_while(u8::is_ascii_digit)
                .count();
            if p < n {
                return None;
            }
            let k: u32 = text[..p].parse().ok()?;
            text = &text[p..];
            match c {
                'Y' | 'y' => y = Some(if n == 2 { k as i32 + 2000 } else { k as i32 }),
                'M' => m = Some(k as u8),
                'D' | 'd' => d = Some(k as u8),
                'H' => h = Some(k as u8),
                'm' => min = k as u8,
                's' => sec = k as u8,
                'S' => millis = k * 1000 / 10u32.checked_pow(n as u32)?,
                _ => unreachable!(),
            }
            if matches!(c, 'D' | 'd') && format.starts_with('o') {
                format = &format[1..];
            }
        }
        if !text.is_empty() {
            return None;
        }
        let t = Time::from_hms(h.unwrap_or(0), min, sec).ok()?;
        let offset = if let Some(y) = y {
            let m = Month::try_from(m?).ok()?;
            let day = d?;
            // A day after the end of the month resolves to the last day of the month.
            if day > 31 {
                return None;
            }
            let date = Date::from_calendar_date(y, m, day.min(m.length(y))).ok()?;
            PrimitiveDateTime::new(date, t)
                .assume_utc()
                .unix_timestamp() as f64
        } else if h.is_some() {
            f64::from(h.unwrap_or(0)) * 3600.0 + f64::from(min) * 60.0 + f64::from(sec)
        } else {
            return None;
        };
        Some(offset * 1000.0 + f64::from(millis))
    }

    if matches!(format, "x" | "X") {
        text.parse::<f64>()
            .ok()
            .filter(|n| n.is_finite())
            .map(|n| if format == "X" { n * 1000.0 } else { n })
            .or_else(|| parse(text, "YYYY-MM-DD"))
    } else {
        parse(text, format).or_else(|| parse(text, "YYYY-MM-DD"))
    }
}

fn duration_ms(text: &str) -> Option<f64> {
    let p = re!(r"^(\d+(?:\.\d+)?)\s*(ms|s|m|h|d|w|M|y)$").captures(text)?;
    let scale = match &p[2] {
        "ms" => 1.0,
        "s" => 1000.0,
        "m" => 60_000.0,
        "h" => 3_600_000.0,
        "d" => DAY,
        "w" => DAY * 7.0,
        "M" => DAY * 30.0,
        "y" => DAY * 365.0,
        _ => return None,
    };
    Some(p[1].parse::<f64>().ok()? * scale)
}

fn day_text(ms: f64) -> String {
    time::OffsetDateTime::from_unix_timestamp((ms / 1000.0) as i64)
        .map_or_else(|_| String::new(), |d| d.date().to_string())
}

struct Task<'a> {
    label: String,
    section: Option<usize>,
    tags: Vec<&'a str>,
    start: f64,
    end: f64,
}

pub(crate) fn gantt(source: &Source<'_>, cols: usize) -> Drawing {
    let lines = body(source);
    let format = lines
        .iter()
        .find_map(|s| {
            re!(r"^dateFormat\s+(.*)$")
                .captures(s)
                .and_then(|p| p.get(1))
                .map(|p| p.as_str())
        })
        .unwrap_or("YYYY-MM-DD");
    let mut tasks: Vec<Task<'_>> = Vec::new();
    let mut sections: Vec<Option<String>> = Vec::new();
    let mut section: Option<String> = None;
    let mut ids = HashMap::<&str, (f64, f64)>::new();
    for line in &lines {
        if let Some(p) = re!(r"^section\s(.*)$").captures(line) {
            section = Some(clean_label(&p[1]));
            continue;
        }
        if re!(r"^(?:title|dateFormat|axisFormat|excludes|includes|tickInterval|todayMarker|weekday|weekend|inclusiveEndDates|topAxis|displayMode|click)\b").is_match(line) { continue; }
        let Some(p) = re!(r"^([^:]+?)\s*:\s*(.*)$").captures(line) else {
            continue;
        };
        let spec = p.get(2).unwrap().as_str();
        let (tags, mut timing): (Vec<_>, Vec<_>) = spec
            .split(',')
            .map(str::trim)
            .partition(|p| matches!(*p, "done" | "active" | "crit" | "milestone" | "vert"));
        let is_timing = |p: &str| {
            re!(r"^(?:after|until)\s").is_match(p)
                || duration_ms(p).is_some()
                || instant(p, format).is_some()
        };
        let id = (timing.len() > 1 && !is_timing(timing[0])).then(|| timing.remove(0));
        let (start, end) = if timing.len() == 1 {
            ("", timing[0])
        } else {
            (
                timing.first().copied().unwrap_or(""),
                timing.get(1).copied().unwrap_or(""),
            )
        };
        let after = |spec| {
            re!(r"^after\s+(.*)$").captures(spec).and_then(|p| {
                p[1].split_ascii_whitespace()
                    .filter_map(|id| ids.get(id).map(|p| p.1))
                    .reduce(f64::max)
            })
        };
        let until = |spec| {
            re!(r"^until\s+(.*)$").captures(spec).and_then(|p| {
                p[1].split_ascii_whitespace()
                    .filter_map(|id| ids.get(id).map(|p| p.0))
                    .reduce(f64::min)
            })
        };
        let start = after(start)
            .or_else(|| instant(start, format))
            .or_else(|| tasks.last().map(|t| t.end))
            .unwrap_or(0.0);
        let end = duration_ms(end)
            .map(|ms| ms + start)
            .or_else(|| until(end))
            .or_else(|| instant(end, format))
            .or_else(|| after(end))
            .unwrap_or(start + DAY)
            .max(start);
        if let Some(id) = id {
            ids.insert(id, (start, end));
        }
        let at = if let Some(i) = sections.iter().position(|s| s == &section) {
            i
        } else {
            sections.push(section.clone());
            sections.len() - 1
        };
        tasks.push(Task {
            label: clean_label(&p[1]),
            section: Some(at),
            tags,
            start,
            end,
        });
    }
    if tasks.is_empty() {
        return Err("empty gantt chart".into());
    }
    let lo = tasks.iter().map(|t| t.start).reduce(f64::min).unwrap();
    let hi = tasks.iter().map(|t| t.end).reduce(f64::max).unwrap();
    let span = (hi - lo).max(1.0);
    let label_w = widest(tasks.iter().map(|t| t.label.as_str())).min(cols / 3);
    let cells = cols.saturating_sub(label_w + 3).max(8);
    let at = |t: f64| ((cells - 1) as f64 * ((t - lo) / span)).floor() as usize;
    let mut rows = Vec::new();
    if lo > 3e11 {
        let lo = day_text(lo);
        let hi = crate::canvas::pad_left(&day_text(hi), (cells - 1).saturating_sub(width(&lo)));
        rows.push(vec![
            (" ".repeat(label_w + 1), Tone::None),
            (format!("│{lo}{hi}"), Tone::Chrome),
        ]);
    }
    let mut previous = None;
    for task in tasks {
        let i = task.section.unwrap();
        if previous != Some(i)
            && let Some(s) = &sections[i]
        {
            rows.push(vec![(clip(s, cols), series(i))]);
        }
        previous = Some(i);
        let a = at(task.start);
        let b = at(task.end).max(a + 1);
        let tone = if task.tags.contains(&"crit") {
            Tone::Red
        } else if task.tags.contains(&"active") {
            Tone::Blue
        } else if task.tags.contains(&"done") {
            Tone::Chrome
        } else {
            series(i)
        };
        let bar = if task.tags.contains(&"milestone") {
            ("◆".into(), Tone::Yellow)
        } else {
            (
                if task.tags.contains(&"done") {
                    "▄"
                } else {
                    "█"
                }
                .repeat(b - a),
                tone,
            )
        };
        rows.push(row(vec![
            (pad_right(&clip(&task.label, label_w), label_w), Tone::Text),
            (" ".into(), Tone::None),
            ("│".into(), Tone::Chrome),
            (" ".repeat(a), Tone::None),
            bar,
        ]));
    }
    Ok((rows, title(&lines)))
}
