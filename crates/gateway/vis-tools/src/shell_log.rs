//! A shell log cursor is a byte offset; the display is terminal text.

use crate::StreamLog;
use std::io;

/// The most bytes that a final result decodes. It reads a longer log only at both ends.
pub(crate) const FINAL_BYTES: usize = 1024 * 1024;
const FINAL_HEAD: usize = FINAL_BYTES / 4;
/// A window starts to follow the terminal state this far before its first byte.
const LOOK_BACK: usize = 64 * 1024;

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
    let log = raw.to_vec().into();
    Reader::default().chunk(&log, offset, lines, limit).unwrap()
}

impl Reader {
    pub(crate) fn chunk(
        &mut self,
        log: &StreamLog,
        offset: Option<i64>,
        lines: i64,
        limit: Option<usize>,
    ) -> io::Result<Chunk> {
        let limit = limit.unwrap_or(16384).clamp(1, 262144);
        let anchor = offset
            .filter(|i| *i >= 0)
            .map_or(log.len(), |n| count(n).min(log.len()));
        // The window starts at the anchor, or in the `limit` bytes before it.
        let base = match (offset, lines) {
            (Some(0..), 0..) => anchor,
            _ => anchor.saturating_sub(limit),
        };
        let raw = &log.read(base, limit.saturating_mul(2).saturating_add(1))?;
        let len = log.len().saturating_sub(base);
        let anchor = anchor.saturating_sub(base);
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
        let shown = raw.get(start..end).unwrap_or_default();
        Ok(Chunk {
            text: self.window(log, base.saturating_add(start), shown)?,
            offset: base.saturating_add(start),
            next: base.saturating_add(end),
            eof: end >= len,
        })
    }

    fn window(&mut self, log: &StreamLog, start: usize, shown: &[u8]) -> io::Result<String> {
        let near = start.saturating_sub(LOOK_BACK);
        if self.offset > start || self.offset < near {
            self.mode = Mode::Plain;
            self.offset = near;
        }
        let before = log.read(self.offset, start.saturating_sub(self.offset))?;
        for c in String::from_utf8_lossy(&before).chars() {
            self.mode.step(c);
        }
        self.offset = start.saturating_add(shown.len());
        Ok(terminal_window(&mut self.mode, shown))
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

/// The text of a whole log within the size of a result, and how much of it is left out.
pub(crate) fn bounded(log: &StreamLog) -> io::Result<(String, usize)> {
    let terminal = |raw: &[u8]| terminal_window(&mut Mode::Plain, raw);
    let skipped = log.len().saturating_sub(FINAL_BYTES);
    let text = if skipped == 0 {
        terminal(&log.read(0, FINAL_BYTES)?)
    } else {
        let head = terminal(&log.read(0, FINAL_HEAD)?);
        let tail = terminal(&log.read(FINAL_HEAD.saturating_add(skipped), FINAL_BYTES)?);
        format!("{head}\n… stdout clipped …\n{tail}")
    };
    let (inline, omitted) = vis_gateway_core::tool_output::inline(&text);
    Ok((inline.into_owned(), omitted.saturating_add(skipped)))
}
