// Cache a regular expression at its call site.
macro_rules! re {
    ($pattern:literal) => {{
        static REGEX: std::sync::LazyLock<regex::Regex> =
            std::sync::LazyLock::new(|| regex::Regex::new($pattern).expect("valid pattern"));
        &*REGEX
    }};
}
pub(crate) use re;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum Tone {
    #[default]
    None,
    Chrome,
    Red,
    Orange,
    Yellow,
    Green,
    Cyan,
    Blue,
    Purple,
    Text,
}

impl Tone {
    pub(crate) fn role(self) -> &'static str {
        match self {
            Self::None => "code-block-fg",
            Self::Chrome => "code-syntax-comment-fg",
            Self::Red => "code-error-fg",
            Self::Orange => "code-syntax-string-fg",
            Self::Yellow => "warning-fg",
            Self::Green => "code-success-fg",
            Self::Cyan => "code-syntax-keyword-fg",
            Self::Blue => "code-syntax-number-fg",
            Self::Purple => "code-syntax-special-fg",
            Self::Text => "text-fg",
        }
    }
}

pub(crate) const fn series(i: usize) -> Tone {
    use Tone::*;
    [Cyan, Orange, Green, Purple, Blue, Yellow, Red][i % 7]
}

pub(crate) use vis_tui_width::width;

// The source canvas clips and lays out label runs by UTF-16 code unit. Do not
// split a scalar into unpaired surrogates, which Rust strings cannot contain.
fn cut(s: &str, limit: usize) -> (&str, &str) {
    let mut used = 0;
    for (i, ch) in s.char_indices() {
        used += if ch.len_utf16() == 2 {
            2
        } else {
            let mut buf = [0; 4];
            width(ch.encode_utf8(&mut buf))
        };
        if used > limit {
            return s.split_at(i);
        }
    }
    (s, "")
}

pub(crate) fn clip(s: &str, limit: usize) -> String {
    if width(s) <= limit {
        return s.into();
    }
    if limit == 0 {
        return String::new();
    }
    format!("{}…", cut(s, limit - 1).0)
}

pub(crate) fn pad_right(s: &str, cols: usize) -> String {
    format!("{s}{}", " ".repeat(cols.saturating_sub(width(s))))
}

pub(crate) fn pad_left(s: &str, cols: usize) -> String {
    format!("{}{s}", " ".repeat(cols.saturating_sub(width(s))))
}

pub(crate) fn wrap_words(text: &str, limit: usize) -> Vec<String> {
    let limit = limit.max(1);
    let mut out = Vec::new();
    let mut line = String::new();
    for mut word in text.split_ascii_whitespace() {
        if !line.is_empty() && width(&line) + 1 + width(word) > limit {
            out.push(std::mem::take(&mut line));
        }
        while width(word) > limit {
            let (mut head, mut tail) = cut(word, limit);
            if head.is_empty() {
                (head, tail) = word.split_at(word.chars().next().unwrap().len_utf8());
            }
            out.push(head.into());
            word = tail;
        }
        if !word.is_empty() {
            if !line.is_empty() {
                line.push(' ');
            }
            line.push_str(word);
        }
    }
    if !line.is_empty() || out.is_empty() {
        out.push(line);
    }
    out
}

pub(crate) fn label_lines(s: &str, limit: usize) -> Vec<String> {
    if s.trim().is_empty() {
        vec![String::new()]
    } else {
        s.lines().flat_map(|line| wrap_words(line, limit)).collect()
    }
}

pub(crate) fn clean_label(raw: &str) -> String {
    let trim = raw.trim();
    let trim = re!(r#"^"(.*)"$"#)
        .captures(trim)
        .and_then(|p| p.get(1))
        .map_or(trim, |p| p.as_str());
    let trim = re!(r"^`(.*)`$")
        .captures(trim)
        .and_then(|p| p.get(1))
        .map_or(trim, |p| p.as_str());
    let mut out = trim.to_owned();
    for (pattern, replacement) in [
        (re!(r"(?i)<br\s*/?>"), "\n"),
        (re!(r"(?i)&quot;|#quot;"), "\""),
        (re!(r"(?i)&amp;|#amp;"), "&"),
        (re!(r"(?i)&lt;|#lt;"), "<"),
        (re!(r"(?i)&gt;|#gt;"), ">"),
        (re!(r"(?i)&nbsp;"), " "),
        (re!(r"<[^>]*>"), ""),
        (re!(r"\*\*([^*]+)\*\*"), "$1"),
        (re!(r"(^|[^\w*])\*([^*\s][^*]*?)\*([^\w*]|$)"), "$1$2$3"),
        (re!(r"\\n"), "\n"),
    ] {
        if let std::borrow::Cow::Owned(changed) = pattern.replace_all(&out, replacement) {
            out = changed;
        }
    }
    out.trim().into()
}

pub(crate) type Row = Vec<(String, Tone)>;

pub(crate) fn row(mut segments: Row) -> Row {
    segments.retain(|(text, _)| !text.is_empty());
    while let Some((text, tone)) = segments.last_mut() {
        if *tone != Tone::None {
            break;
        }
        text.truncate(text.trim_end().len());
        if !text.is_empty() {
            break;
        }
        segments.pop();
    }
    segments
}

pub(crate) fn row_width(row: &Row) -> usize {
    width(&row.iter().map(|(s, _)| s.as_str()).collect::<String>())
}

pub(crate) fn seg_clip(segments: Row, limit: usize) -> Row {
    if segments.iter().map(|(s, _)| width(s)).sum::<usize>() <= limit {
        return segments;
    }
    let mut out = Vec::new();
    let mut used = 0;
    for (text, tone) in segments {
        let len = width(&text);
        if used + len < limit {
            out.push((text, tone));
            used += len;
        } else {
            out.push((clip(&format!("{text}…"), limit - used), tone));
            break;
        }
    }
    out
}

pub(crate) const UP: u8 = 1;
pub(crate) const DOWN: u8 = 2;
pub(crate) const LEFT: u8 = 4;
pub(crate) const RIGHT: u8 = 8;

#[derive(Clone, Copy, Default, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum Stroke {
    #[default]
    Solid,
    Dotted,
    Thick,
}

#[derive(Clone, Copy)]
struct Cell {
    glyph: u16,
    bits: u8,
    stroke: Stroke,
    tone: Tone,
}

pub(crate) struct Canvas {
    cols: usize,
    cells: Vec<Cell>,
}

impl Canvas {
    pub(crate) fn new(rows: usize, cols: usize) -> Self {
        let cell = Cell {
            glyph: b' ' as u16,
            bits: 0,
            stroke: Stroke::Solid,
            tone: Tone::None,
        };
        Self {
            cols,
            cells: vec![cell; rows * cols],
        }
    }

    fn cell_mut(&mut self, r: usize, c: usize) -> Option<&mut Cell> {
        if c < self.cols {
            let i = r.checked_mul(self.cols)?.checked_add(c)?;
            self.cells.get_mut(i)
        } else {
            None
        }
    }

    pub(crate) fn put(&mut self, r: usize, c: usize, text: &str, tone: Tone) {
        for (i, code_unit) in text.encode_utf16().enumerate() {
            if let Some(cell) = self.cell_mut(r, c.wrapping_add(i)) {
                cell.glyph = code_unit;
                if tone != Tone::None {
                    cell.tone = tone;
                }
            }
        }
    }

    pub(crate) fn line(&mut self, r: usize, c: usize, bits: u8, stroke: Stroke, tone: Tone) {
        if let Some(cell) = self.cell_mut(r, c) {
            cell.bits |= bits;
            cell.stroke = cell.stroke.max(stroke);
            if tone != Tone::None {
                cell.tone = tone;
            }
        }
    }

    pub(crate) fn has_cell(&self, r: usize, c: usize) -> bool {
        c < self.cols && r < self.cells.len() / self.cols.max(1)
    }

    pub(crate) fn free(&self, r: usize, c: usize) -> bool {
        self.has_cell(r, c) && {
            let cell = self.cells[r * self.cols + c];
            cell.glyph == u16::from(b' ') && cell.bits == 0
        }
    }

    pub(crate) fn rows(&self) -> Vec<Row> {
        let mut rows = Vec::new();
        if self.cols == 0 {
            return rows;
        }
        for cells in self.cells.chunks(self.cols) {
            let mut segments = Vec::new();
            let mut run = Vec::new();
            let mut last = Tone::None;
            for cell in cells {
                let line = cell.glyph == u16::from(b' ') && cell.bits != 0;
                let ch = if line {
                    let bits = cell.bits as usize;
                    if cell.stroke == Stroke::Dotted && [1, 2, 3, 4, 8, 12].contains(&bits) {
                        '·' as u16
                    } else if cell.stroke == Stroke::Thick && bits <= 3 {
                        '┃' as u16
                    } else {
                        [
                            ' ', '│', '│', '│', '─', '┘', '┐', '┤', '─', '└', '┌', '├', '─', '┴',
                            '┬', '┼',
                        ][bits] as u16
                    }
                } else {
                    cell.glyph
                };
                let tone = if ch == b' ' as u16 {
                    Tone::None
                } else if cell.tone != Tone::None {
                    cell.tone
                } else if line
                    || char::from_u32(u32::from(ch))
                        .is_some_and(|c| "─│┃┌┐└┘├┤┬┴┼╭╮╯╰/\\·▶▼←↑".contains(c))
                {
                    Tone::Chrome
                } else {
                    Tone::None
                };
                if tone != last && !run.is_empty() {
                    segments.push((String::from_utf16_lossy(&run), last));
                    run.clear();
                }
                run.push(ch);
                last = tone;
            }
            segments.push((String::from_utf16_lossy(&run), last));
            rows.push(row(segments));
        }
        let first = rows
            .iter()
            .position(|row| !row.is_empty())
            .unwrap_or(rows.len());
        let end = rows
            .iter()
            .rposition(|row| !row.is_empty())
            .map_or(first, |last| last + 1);
        rows.drain(first..end).collect()
    }
}
