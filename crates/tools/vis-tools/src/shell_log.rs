//! A shell log cursor is a byte offset; the display is terminal text.

#[derive(Debug)]
pub(crate) struct Chunk {
    pub text: String,
    pub offset: usize,
    pub next: usize,
    pub eof: bool,
}

fn continuation(byte: u8) -> bool {
    byte & 0b1100_0000 == 0b1000_0000
}

fn tail_offset(data: &[u8], end: usize, limit: usize, lines: usize) -> usize {
    let base = end.saturating_sub(limit);
    let mut end = end;
    if end > base && data.get(end - 1) == Some(&b'\n') {
        end -= 1;
    }
    let mut seen = 0;
    for i in (base..end).rev() {
        if data.get(i) == Some(&b'\n') {
            seen += 1;
            if seen == lines {
                return i + 1;
            }
        }
    }
    base
}

fn count(n: i64) -> usize {
    usize::try_from(n.unsigned_abs()).unwrap_or(usize::MAX)
}

#[derive(Clone, Copy)]
pub(crate) struct Reader {
    offset: usize,
    mode: Mode,
}

impl Default for Reader {
    fn default() -> Self {
        Self {
            offset: 0,
            mode: Mode::Plain,
        }
    }
}

#[cfg(test)]
pub(crate) fn chunk(raw: &[u8], offset: Option<i64>, lines: i64, limit: Option<usize>) -> Chunk {
    Reader::default().chunk(raw, offset, lines, limit)
}

impl Reader {
    pub(crate) fn chunk(
        &mut self,
        raw: &[u8],
        offset: Option<i64>,
        lines: i64,
        limit: Option<usize>,
    ) -> Chunk {
        let len = raw.len();
        let limit = limit.unwrap_or(16384).clamp(1, 262144);
        let anchor = offset
            .filter(|i| *i >= 0)
            .map_or(len, |n| count(n).min(len));
        let mut start = match (offset, lines) {
            (_, n) if n < 0 => tail_offset(raw, anchor, limit, count(n)),
            (Some(n), _) if n < 0 => tail_offset(raw, len, limit, count(n)),
            (None, n) if n > 0 => tail_offset(raw, len, limit, count(n)),
            (None, _) => len.saturating_sub(limit),
            _ => anchor,
        };
        let edge = if lines < 0 { anchor } else { len };
        let mut end = start.saturating_add(limit).min(edge);
        while start < end && raw.get(start).is_some_and(|&b| continuation(b)) {
            start += 1;
        }
        while end > start && end < len && raw.get(end).is_some_and(|&b| continuation(b)) {
            end -= 1;
        }
        if lines != 0 {
            let mut seen = 0;
            for (i, &b) in raw.get(start..end).unwrap_or_default().iter().enumerate() {
                if b == b'\n' {
                    seen += 1;
                    if seen == count(lines) {
                        end = start + i + 1;
                        break;
                    }
                }
            }
        }
        Chunk {
            text: self.window(raw, start, end),
            offset: start,
            next: end,
            eof: end >= len,
        }
    }

    fn window(&mut self, raw: &[u8], start: usize, end: usize) -> String {
        if self.offset > start {
            *self = Self::default();
        }
        for c in String::from_utf8_lossy(raw.get(self.offset..start).unwrap_or_default()).chars() {
            self.mode.step(c);
        }
        self.offset = end;
        terminal_window(&mut self.mode, raw.get(start..end).unwrap_or_default())
    }
}

#[derive(Clone, Copy)]
enum Mode {
    Plain,
    Escape,
    EscapeIntermediate,
    Csi,
    CsiIntermediate,
    Osc,
    OscEscape,
}

impl Mode {
    fn step(&mut self, c: char) -> bool {
        use Mode::*;
        let plain = || match c {
            '\u{1b}' => (Escape, false),
            '\u{9b}' => (Csi, false),
            _ => (Plain, true),
        };
        let (mode, emit) = match (*self, c) {
            (Osc | OscEscape, '\u{7}') | (OscEscape, '\\') => (Plain, false),
            (Osc | OscEscape, '\u{1b}') => (OscEscape, false),
            (Osc | OscEscape, _) => (Osc, false),
            (Escape, '[') => (Csi, false),
            (Escape, ']') => (Osc, false),
            (Escape | EscapeIntermediate, ' '..='/') => (EscapeIntermediate, false),
            (Escape | EscapeIntermediate, '0'..='~') => (Plain, false),
            (Csi, '0'..='?') => (Csi, false),
            (Csi | CsiIntermediate, ' '..='/') => (CsiIntermediate, false),
            (Csi | CsiIntermediate, '@'..='~') => (Plain, false),
            _ => plain(),
        };
        *self = mode;
        emit
    }
}

fn terminal_window(mode: &mut Mode, raw: &[u8]) -> String {
    let mut out = String::new();
    let mut frame = String::new();
    let mut redraw = false;
    for c in String::from_utf8_lossy(raw).chars() {
        if !mode.step(c) {
            continue;
        }
        match c {
            '\r' => redraw = true,
            '\n' => {
                out.push_str(&frame);
                out.push('\n');
                frame.clear();
                redraw = false;
            }
            '\u{0}'..='\u{8}' | '\u{b}'..='\u{c}' | '\u{e}'..='\u{1f}' | '\u{7f}'..='\u{9f}' => {}
            c => {
                if redraw {
                    frame.clear();
                    redraw = false;
                }
                frame.push(c);
            }
        }
    }
    out.push_str(&frame);
    out
}

pub(crate) fn bounded(raw: &[u8]) -> (String, usize) {
    let text = terminal_window(&mut Mode::Plain, raw);
    let units = text.encode_utf16().count();
    if units <= 400000 {
        return (text, 0);
    }
    let head = text
        .char_indices()
        .scan(0, |n, (i, c)| {
            *n += c.len_utf16();
            Some((*n, i))
        })
        .find(|(n, _)| *n > 100000)
        .map_or(text.len(), |(_, i)| i);
    let tail = text
        .char_indices()
        .rev()
        .scan(0, |n, (i, c)| {
            *n += c.len_utf16();
            Some((*n, i))
        })
        .take_while(|(n, _)| *n <= 300000)
        .last()
        .map_or(text.len(), |(_, i)| i);
    let omitted = text
        .get(head..tail)
        .unwrap_or_default()
        .encode_utf16()
        .count();
    (
        format!(
            "{}\n\n…[{omitted} chars omitted]…\n\n{}",
            text.get(..head).unwrap_or_default(),
            text.get(tail..).unwrap_or_default()
        ),
        omitted,
    )
}
