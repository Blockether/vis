use crate::{
    Drawing, Source,
    canvas::{
        Canvas, Row, Tone, clean_label, clip, pad_right, re, row, seg_clip, width, wrap_words,
    },
};

#[derive(Default)]
struct Sequence {
    participants: Vec<Participant>,
    events: Vec<Event>,
    autonumber: bool,
}

struct Participant {
    id: String,
    label: String,
    kind: String,
}

enum Event {
    Message {
        from: String,
        to: String,
        text: String,
        dotted: bool,
        both: bool,
        end: End,
    },
    Note {
        over: Vec<String>,
        side: String,
        text: String,
    },
    Block {
        word: String,
        text: String,
        opens: bool,
    },
    End,
}

#[derive(Clone, Copy)]
enum End {
    Arrow,
    Open,
    Cross,
    Async,
}

impl End {
    fn glyph(self, right: bool) -> &'static str {
        match (self, right) {
            (Self::Arrow, true) => "▶",
            (Self::Arrow | Self::Async, false) => "←",
            (Self::Open, true) => ">",
            (Self::Open, false) => "<",
            (Self::Cross, _) => "✕",
            (Self::Async, true) => "→",
        }
    }
}

impl Sequence {
    fn add(&mut self, id: &str, label: Option<String>, kind: Option<&str>) {
        let id = id.trim();
        if let Some(p) = self.participants.iter_mut().find(|p| p.id == id) {
            if let Some(label) = label {
                p.label = label;
                if let Some(kind) = kind {
                    p.kind = kind.into();
                }
            }
        } else {
            self.participants.push(Participant {
                id: id.into(),
                label: label.unwrap_or_else(|| id.into()),
                kind: kind.unwrap_or("participant").into(),
            });
        }
    }

    fn message(&mut self, from: &str, to: &str, text: String, end: End, dotted: bool, both: bool) {
        self.events.push(Event::Message {
            from: from.trim().into(),
            to: to.trim().into(),
            text,
            end,
            dotted,
            both,
        });
    }

    fn block(&mut self, word: &str, text: String, opens: bool) {
        self.events.push(Event::Block {
            word: word.into(),
            text,
            opens,
        });
    }
}

fn parse(source: &Source<'_>) -> Sequence {
    let mut state = Sequence::default();
    let mut stack = Vec::new();
    for raw in &source.lines {
        let line = raw.split_once("%%").map_or(*raw, |(t, _)| t).trim();
        if line.is_empty() {
            continue;
        }
        let split = line.find(char::is_whitespace).unwrap_or(line.len());
        let word = line[..split].to_ascii_lowercase();
        let rest = line[split..].trim();
        if let Some(p) = re!(r"^(?:create\s+)?(participant|actor)\s+(.*)$").captures(line) {
            let body = &p[2];
            let meta = re!(r"^(\S+?)@\{(.*)\}.*$").captures(body);
            let alias = re!(r"^(\S+)\s+as\s+(.*)$").captures(body);
            let id = meta
                .as_ref()
                .and_then(|p| p.get(1))
                .or_else(|| alias.as_ref().and_then(|p| p.get(1)))
                .map_or(body, |m| m.as_str());
            let label = alias
                .as_ref()
                .and_then(|p| p.get(2))
                .map(|m| clean_label(m.as_str()));
            let kind = if &p[1] == "actor" {
                "actor"
            } else {
                meta.as_ref()
                    .and_then(|p| re!(r#""?type"?\s*:\s*"?(\w+)"#).captures(&p[2]))
                    .and_then(|p| p.get(1))
                    .map_or("participant", |m| m.as_str())
            };
            state.add(id, label, Some(kind));
            continue;
        }
        match word.as_str() {
            "autonumber" => state.autonumber = true,
            "activate" | "deactivate" | "destroy" | "link" | "links" | "properties" | "details" | "title" | "acctitle" | "accdescr" => (),
            "note" => {
                if let Some(p) = re!(r"(?i)^note\s+(left of|right of|over)\s+([^:]+?)\s*:\s*(.*)$").captures(line) {
                    let over: Vec<_> = p[2].split(',').map(|s| s.trim().to_owned()).collect();
                    for who in &over { state.add(who, None, None); }
                    state.events.push(Event::Note { over, side: p[1].to_ascii_lowercase(), text: clean_label(&p[3]) });
                }
            }
            "box" => stack.push(false),
            "loop" | "alt" | "opt" | "par" | "critical" | "break" | "rect" => {
                stack.push(true);
                if word == "rect" { state.block("", String::new(), true); }
                else { state.block(&word, clean_label(rest), true); }
            }
            "else" | "and" | "option" => state.block(&word, clean_label(rest), false),
            "end" => { if stack.pop() != Some(false) { state.events.push(Event::End); } }
            _ => {
                if let Some(p) = re!(r"^(.+?)\s*(<<-->>|<<->>|-->>|->>|-->|->|--x|-x|--\)|-\))\s*([+-]?)\s*(.+?)\s*:\s*(.*)$").captures(line) {
                    let arrow = &p[2];
                    let from = &p[1];
                    let to = p[4].strip_prefix(['+', '-']).unwrap_or(&p[4]);
                    let end = if arrow.ends_with('x') { End::Cross } else if arrow.ends_with(')') { End::Async } else if arrow.ends_with("->>") { End::Arrow } else { End::Open };
                    state.add(from, None, None);
                    state.add(to, None, None);
                    state.message(from, to, clean_label(&p[5]), end, arrow.starts_with("--"), arrow.starts_with("<<"));
                }
            }
        }
    }
    state
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Closer {
    Block,
    Call,
    Other,
}

fn parse_zen(source: &Source<'_>) -> Result<Sequence, String> {
    let mut state = Sequence::default();
    let mut closers = Vec::new();
    let mut stack: Vec<&str> = Vec::new();
    for raw in &source.lines {
        let line = raw.split_once("//").map_or(*raw, |(t, _)| t).trim();
        let caller = stack.last().copied().unwrap_or("●");
        let opens = line.ends_with('{');
        let closes = line.starts_with('}');
        let body = line.strip_suffix('{').unwrap_or(line).trim();
        let body = body.strip_prefix('}').unwrap_or(body).trim();
        if closes {
            let closer = *closers
                .last()
                .ok_or("cannot read: Can't pop empty vector")?;
            match closer {
                Closer::Block if !opens => state.events.push(Event::End),
                Closer::Call => {
                    stack.pop();
                }
                _ => (),
            }
            if !opens || closer != Closer::Block {
                closers.pop();
            }
        }
        if body.is_empty() || re!(r"^(?:title|zenuml)\b").is_match(body) {
            continue;
        }
        if let Some(p) = re!(r"^@(\w+)\s+(\S+)").captures(body) {
            let kind = &p[1];
            if !kind.eq_ignore_ascii_case("return") && !kind.eq_ignore_ascii_case("reply") {
                state.add(&p[2], None, Some(&kind.to_ascii_lowercase()));
            }
        } else if matches!(body, "@return" | "@reply") { continue; }
        else if let Some(p) = re!(r"^(else if|if|while|forEach|foreach|for|loop|try|catch|finally|par|opt|critical|section|group)\b\s*(?:\((.*)\))?").captures(body) {
            let word = &p[1];
            let otherwise = closes && matches!(word, "else if" | "catch" | "finally");
            let tag = if otherwise { word } else { match word { "while" | "for" | "forEach" | "foreach" => "loop", "if" => "alt", _ => word } };
            state.block(tag, p.get(2).map_or_else(String::new, |m| m.as_str().into()), !otherwise);
            if opens && !otherwise { closers.push(Closer::Block); }
        } else if body == "else" { state.block("else", String::new(), false); }
        else if re!(r"^return\b").is_match(body) {
            if let Some(&callee) = stack.last() {
                let back = stack.len().checked_sub(2).and_then(|i| stack.get(i)).copied().unwrap_or("●");
                state.message(callee, back, body[6..].trim().into(), End::Open, true, false);
            }
        } else if let Some(p) = re!(r"^([\w.]+)\s*->\s*([\w.]+)\s*:\s*(.*)$").captures(body) {
            state.add(&p[1], None, None); state.add(&p[2], None, None);
            state.message(&p[1], &p[2], p[3].into(), End::Async, false, false);
            if opens { closers.push(Closer::Other); }
        } else if re!(r"([A-Za-z_][\w]*)\.([\w]+)\s*\(").is_match(body) {
            let assign = re!(r"^(?:[\w<>]+\s+)?(\w+)\s*=\s*").captures(body).and_then(|p| p.get(1)).map_or_else(String::new, |m| format!("{} = ", m.as_str()));
            let p = re!(r"([A-Za-z_][\w]*)\.([\w]+)\s*\((.*?)\)").captures(body);
            let callee = p.as_ref().and_then(|p| p.get(1)).map_or("", |m| m.as_str());
            let method = p.as_ref().map_or("", |p| &p[2]);
            let args = p.as_ref().map_or("", |p| &p[3]);
            if caller == "●" { state.add("●", Some("●".into()), Some("starter")); }
            state.add(callee, None, None);
            state.message(caller, callee, format!("{assign}{method}({args})"), End::Arrow, false, false);
            if opens { stack.push(callee); closers.push(Closer::Call); }
        } else if let Some(p) = re!(r#"^([\w"]+)(?:\s+as\s+(.*))?$"#).captures(body) {
            state.add(&p[1].replace('"', ""), p.get(2).map(|m| clean_label(m.as_str())), None);
        } else if let Some(p) = re!(r"^new\s+(\w+)").captures(body) {
            state.add("●", Some("●".into()), Some("starter"));
            state.add(&p[1], None, None);
            state.message(caller, &p[1], "<<create>>".into(), End::Arrow, false, false);
            if opens { closers.push(Closer::Other); }
        } else if opens { closers.push(Closer::Other); }
    }
    Ok(state)
}

struct Layout {
    xs: Vec<usize>,
    widths: Vec<usize>,
    cols: usize,
}

fn layout(seq: &Sequence, limit: usize, index: &impl Fn(&str) -> usize) -> Layout {
    let n = seq.participants.len();
    let widths: Vec<_> = seq
        .participants
        .iter()
        .map(|p| 4 + width(&p.label).min(limit))
        .collect();
    let mut gaps: Vec<_> = widths
        .windows(2)
        .map(|w| (1 + w[0] / 2 + w[1] / 2).max(4))
        .collect();
    let mut left = 0;
    let mut right = 0;
    for event in &seq.events {
        match event {
            Event::Message { from, to, text, .. } => {
                let (a, b) = (index(from), index(to));
                let (lo, hi) = (a.min(b), a.max(b));
                let need = 4 + width(text).min(limit);
                if lo == hi {
                    if hi + 1 < n {
                        gaps[hi] = gaps[hi].max(4 + need);
                    }
                } else {
                    let have: usize = gaps[lo..hi].iter().sum();
                    gaps[hi - 1] += need.saturating_sub(have);
                }
            }
            Event::Note { over, side, text } => {
                let i = index(&over[0]);
                let len = width(text).min(limit);
                if side == "right of" {
                    if i + 1 < n {
                        gaps[i] = gaps[i].max(6 + len);
                    } else {
                        right = right.max(4 + len);
                    }
                } else if side == "left of" {
                    if i > 0 {
                        gaps[i - 1] = gaps[i - 1].max(6 + len);
                    } else {
                        left = left.max(6 + len);
                    }
                }
            }
            _ => (),
        }
    }
    let mut at = (widths[0] / 2).max(left);
    let mut xs = vec![at];
    for gap in gaps {
        at += gap;
        xs.push(at);
    }
    let cols = at + 3 + widths[n - 1] / 2 + right;
    Layout { xs, widths, cols }
}

fn participant(p: &Participant, canvas: &mut Canvas, w: usize, x: usize) {
    let tone = match p.kind.as_str() {
        "actor" => Tone::Blue,
        "starter" => Tone::Chrome,
        "database" => Tone::Green,
        "boundary" => Tone::Purple,
        "control" | "queue" => Tone::Orange,
        "entity" => Tone::Yellow,
        _ => Tone::Cyan,
    };
    let [tl, tr, bl, br] = if p.kind == "actor" {
        ['╭', '╮', '╰', '╯']
    } else {
        ['┌', '┐', '└', '┘']
    };
    let label = clip(&p.label, w - 4);
    let inner = w - 2;
    let mid = (w - 1) / 2;
    let left = x - mid;
    let bar = "─".repeat(inner);
    canvas.put(0, left, &format!("{tl}{bar}{tr}"), tone);
    let label_w = width(&label);
    let line = pad_right(
        &format!("{}{label}", " ".repeat((inner - label_w) / 2)),
        inner,
    );
    canvas.put(1, left, &format!("│{line}│"), tone);
    let bar: String = (1..=inner)
        .map(|i| if i == mid { '┬' } else { '─' })
        .collect();
    canvas.put(2, left, &format!("{bl}{bar}{br}"), tone);
    canvas.put(1, left + (w - label_w) / 2, &label, Tone::Text);
}

fn paint(
    seq: &Sequence,
    cols: usize,
    limit: usize,
    index: &impl Fn(&str) -> usize,
) -> Option<Vec<Row>> {
    let Layout {
        xs,
        widths,
        cols: w,
    } = layout(seq, limit, index);
    if w > cols {
        return None;
    }
    let row_count = 4 + seq
        .events
        .iter()
        .map(|e| match e {
            Event::Message { text, from, to, .. } => {
                wrap_words(text, limit).len() + if from == to { 2 } else { 1 }
            }
            Event::Note { text, .. } => 2 + wrap_words(text, limit).len(),
            _ => 1,
        })
        .sum::<usize>();
    let mut canvas = Canvas::new(row_count, w);
    for ((p, &x), &bw) in seq.participants.iter().zip(&xs).zip(&widths) {
        participant(p, &mut canvas, bw, x);
    }
    for r in 3..row_count {
        for &x in &xs {
            canvas.put(r, x, "│", Tone::Chrome);
        }
    }
    let x = |id| xs[index(id)];
    let (mut r, mut number, mut depth) = (3, 1, 0_usize);
    for e in &seq.events {
        match e {
            Event::Message {
                from,
                to,
                text,
                dotted,
                both,
                end,
            } => {
                let (a, b) = (x(from), x(to));
                let text = if seq.autonumber {
                    format!("{number}. {text}")
                } else {
                    text.clone()
                };
                let lines = wrap_words(&text, limit);
                let glyph = if *dotted { "·" } else { "─" };
                let tone = if *dotted { Tone::Chrome } else { Tone::Text };
                if a == b {
                    for (i, l) in lines.iter().enumerate() {
                        canvas.put(r + i, a + 2, l, Tone::Text);
                    }
                    r += lines.len();
                    canvas.put(r, a, &format!("├{glyph}{glyph}┐"), Tone::Chrome);
                    canvas.put(
                        r + 1,
                        a,
                        &format!("│{}{glyph}┘", end.glyph(false)),
                        Tone::Chrome,
                    );
                    r += 2;
                } else {
                    let (lo, hi) = (a.min(b), a.max(b));
                    for (i, l) in lines.iter().enumerate() {
                        let c =
                            (lo + 1) as isize + ((hi - lo - 1) as isize - width(l) as isize) / 2;
                        canvas.put(r + i, c as usize, l, tone);
                    }
                    r += lines.len();
                    canvas.put(r, lo + 1, &glyph.repeat(hi - lo - 1), Tone::Chrome);
                    canvas.put(
                        r,
                        if a < b { b - 1 } else { b + 1 },
                        end.glyph(a < b),
                        Tone::Text,
                    );
                    if *both {
                        canvas.put(
                            r,
                            if a < b { a + 1 } else { a - 1 },
                            end.glyph(a > b),
                            Tone::Text,
                        );
                    }
                    r += 1;
                }
                number += 1;
            }
            Event::Note { over, side, text } => {
                let lines = wrap_words(text, limit);
                let w = 4 + lines.iter().map(|l| width(l)).max().unwrap_or(1).max(1);
                let (a, b) = (x(&over[0]), x(over.last().unwrap()));
                let left = match side.as_str() {
                    "right of" => a as isize + 2,
                    "left of" => a as isize - 1 - w as isize,
                    _ => ((a + b) / 2) as isize - (w / 2) as isize,
                } as usize;
                let bar = "─".repeat(w - 2);
                canvas.put(r, left, &format!("┌{bar}┐"), Tone::Yellow);
                for (i, l) in lines.iter().enumerate() {
                    canvas.put(
                        r + 1 + i,
                        left,
                        &format!("│ {} │", pad_right(l, w - 4)),
                        Tone::Yellow,
                    );
                }
                canvas.put(r + 1 + lines.len(), left, &format!("└{bar}┘"), Tone::Yellow);
                r += 2 + lines.len();
            }
            Event::Block { word, text, opens } => {
                let label = format!("{word} {text}");
                let label = label.trim();
                for c in depth..w.saturating_sub(depth) {
                    if canvas.free(r, c) {
                        canvas.put(r, c, "·", Tone::Purple);
                    }
                }
                if !label.is_empty() {
                    let text = clip(&format!(" {label} "), w.saturating_sub(depth + 2));
                    canvas.put(r, depth + 1, &text, Tone::Purple);
                }
                r += 1;
                depth += usize::from(*opens);
            }
            Event::End => {
                depth = depth.saturating_sub(1);
                for c in depth..w.saturating_sub(depth) {
                    if canvas.free(r, c) {
                        canvas.put(r, c, "·", Tone::Purple);
                    }
                }
                r += 1;
            }
        }
    }
    Some(canvas.rows())
}

fn list(seq: &Sequence, cols: usize) -> Vec<Row> {
    let label = |id: &str| {
        seq.participants
            .iter()
            .find(|p| p.id == id)
            .map_or_else(|| id.to_owned(), |p| p.label.clone())
    };
    seq.events
        .iter()
        .map(|e| {
            row(match e {
                Event::Message {
                    from,
                    to,
                    text,
                    dotted,
                    ..
                } => seg_clip(
                    vec![
                        (label(from), Tone::Cyan),
                        (
                            (if *dotted { " ··▶ " } else { " ──▶ " }).into(),
                            Tone::Chrome,
                        ),
                        (label(to), Tone::Cyan),
                        (format!(": {text}"), Tone::Text),
                    ],
                    cols,
                ),
                Event::Note { over, text, .. } => seg_clip(
                    vec![
                        ("  note ".into(), Tone::Chrome),
                        (over.join(", "), Tone::Chrome),
                        (format!(": {text}"), Tone::Yellow),
                    ],
                    cols,
                ),
                Event::Block { word, text, .. } => {
                    seg_clip(vec![(format!("{word} {text}"), Tone::Purple)], cols)
                }
                Event::End => vec![("end".into(), Tone::Purple)],
            })
        })
        .collect()
}

pub(crate) fn draw(source: &Source<'_>, cols: usize) -> Drawing {
    let zen = source.kind == "zenuml";
    let seq = if zen {
        parse_zen(source)?
    } else {
        parse(source)
    };
    if seq.participants.is_empty() {
        return Err("no participants".into());
    }
    let index = |id: &str| {
        seq.participants
            .iter()
            .position(|p| p.id == id)
            .unwrap_or(0)
    };
    let rows = [32, 24, 16, 12, 8]
        .into_iter()
        .find_map(|limit| paint(&seq, cols, limit, &index))
        .unwrap_or_else(|| list(&seq, cols));
    let pattern = if zen {
        re!(r"^\s*title\s+(.*)$")
    } else {
        re!(r"^\s*title\s*:?\s+(.*)$")
    };
    let title = source
        .lines
        .iter()
        .find_map(|line| pattern.captures(line).map(|p| clean_label(&p[1])));
    Ok((rows, title))
}
