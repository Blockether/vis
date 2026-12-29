//! The text of a shell stream. An offset is a byte of the stream; the text is terminal text.

use crate::StreamLog;
use std::io;
use vis_contract::shell::{ShellRange, ShellText};
use vis_gateway_core::tool_output::{self, MAX_INLINE_BYTES};

/// The most bytes that a final result decodes. It reads a longer log only at both ends.
pub(crate) const FINAL_BYTES: usize = 1024 * 1024;
const FINAL_HEAD: usize = FINAL_BYTES / 4;
/// A window starts to follow the terminal state this far before its first byte.
const LOOK_BACK: usize = 64 * 1024;
/// A long log is read in parts of this size.
const READ_BYTES: usize = 64 * 1024;

/// The bytes of one part, when the reader names no limit, and the most of them.
const PART_BYTES: usize = 16 * 1024;
const PART_MAX: usize = 256 * 1024;
/// The bytes of the longest character.
const CHAR_BYTES: usize = 4;

fn continuation(byte: u8) -> bool {
    byte & 0b1100_0000 == 0b1000_0000
}

/// The part of the text that `range` names.
pub(crate) fn part(log: &StreamLog, range: &ShellRange) -> io::Result<ShellText> {
    let small = |count| usize::try_from(count).unwrap_or(usize::MAX);
    let limit = range
        .limit
        .map_or(PART_BYTES, small)
        .clamp(CHAR_BYTES, PART_MAX);
    read(log, small(range.offset.unwrap_or_default()), limit)
}

/// The end of the text, for a person who looks at a task.
pub(crate) fn tail(log: &StreamLog) -> io::Result<String> {
    let offset = log.len().saturating_sub(PART_BYTES);
    read(log, offset, PART_BYTES).map(|part| part.text)
}

/// One part of the text of a stream. It does not cut a character or show a part of an
/// escape code.
fn read(log: &StreamLog, offset: usize, limit: usize) -> io::Result<ShellText> {
    let offset = offset.min(log.len());
    // One byte more shows whether the part ends inside a character.
    let raw = log.read(offset, limit.saturating_add(1))?;
    let start = raw.iter().take_while(|byte| continuation(**byte)).count();
    let mut end = raw.len().min(limit);
    if raw.get(end).is_some_and(|byte| continuation(*byte)) {
        let kept = raw.get(..end).unwrap_or_default().iter().rev();
        let back = kept.take(CHAR_BYTES).position(|byte| !continuation(*byte));
        end = end.saturating_sub(back.map_or(0, |count| count.saturating_add(1)));
    }
    let near = offset.saturating_sub(LOOK_BACK);
    let before = log.read(near, offset.saturating_sub(near))?;
    let mut screen = Screen::default();
    screen.follow(&crate::lossy(&before));
    screen.feed(raw.get(start..end).unwrap_or_default(), true);
    let wide = |count| u64::try_from(count).unwrap_or(u64::MAX);
    Ok(ShellText {
        text: screen.text,
        next: wide(offset.saturating_add(end)),
        size: wide(log.len()),
    })
}

#[derive(Clone, Copy, Default)]
enum Mode {
    #[default]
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

/// The text that a terminal shows. When a program draws a line again, only the last one stays.
#[derive(Default)]
struct Screen {
    mode: Mode,
    text: String,
    /// Where the current line starts in `text`.
    line: usize,
    /// A return came. The next character starts the line again.
    is_return: bool,
    /// UTF-16 units that [`Self::shorten`] took from the middle.
    omitted: usize,
}

/// Bytes that are not plain text, or start a character that can be a control.
const fn special(byte: u8) -> bool {
    matches!(byte, 0..=0x8 | 0xa..=0x1f | 0x7f | 0xc2)
}

impl Screen {
    /// The text before the next control. Inside an escape code there is none.
    fn plain<'t>(&self, text: &'t str) -> (&'t str, &'t str) {
        if !matches!(self.mode, Mode::Plain) {
            return ("", text);
        }
        text.split_at(text.bytes().position(special).unwrap_or(text.len()))
    }

    /// Take one character. None is a part of an escape code.
    fn next<'t>(&mut self, text: &'t str) -> (Option<char>, &'t str) {
        let mut chars = text.chars();
        let shown = chars.next().filter(|c| self.mode.step(*c));
        (shown, chars.as_str())
    }

    /// Read escape codes and show nothing.
    fn follow(&mut self, mut text: &str) {
        while !text.is_empty() {
            let (_, rest) = self.plain(text);
            (_, text) = self.next(rest);
        }
    }

    fn show(&mut self, mut text: &str) {
        while !text.is_empty() {
            let (plain, rest) = self.plain(text);
            self.put(plain);
            let (shown, rest) = self.next(rest);
            text = rest;
            match shown {
                Some('\r') => self.is_return = true,
                Some('\n') => {
                    self.text.push('\n');
                    self.start_line();
                }
                None
                | Some(
                    '\u{0}'..='\u{8}'
                    | '\u{b}'..='\u{c}'
                    | '\u{e}'..='\u{1f}'
                    | '\u{7f}'..='\u{9f}',
                ) => {}
                Some(c) => self.put(c.encode_utf8(&mut [0; CHAR_BYTES])),
            }
        }
    }

    fn put(&mut self, text: &str) {
        if text.is_empty() {
            return;
        }
        if self.is_return {
            self.text.truncate(self.line);
            self.is_return = false;
        }
        self.text.push_str(text);
    }

    fn start_line(&mut self) {
        self.line = self.text.len();
        self.is_return = false;
    }

    /// Show the bytes. Gives how many of them wait for the rest of their character.
    fn feed(&mut self, mut bytes: &[u8], is_end: bool) -> usize {
        loop {
            let error = match std::str::from_utf8(bytes) {
                Ok(text) => {
                    self.show(text);
                    return 0;
                }
                Err(error) => error,
            };
            let (valid, rest) = bytes.split_at(error.valid_up_to());
            self.show(std::str::from_utf8(valid).unwrap_or_default());
            if error.error_len().is_none() && !is_end {
                return rest.len();
            }
            self.show("\u{fffd}");
            let broken = error.error_len().unwrap_or(rest.len());
            bytes = rest.get(broken..).unwrap_or_default();
        }
    }

    /// Show the part of a log from `start` to `end`.
    fn read(&mut self, log: &StreamLog, start: usize, end: usize) -> io::Result<()> {
        let mut at = start;
        let mut raw = Vec::new();
        while at < end {
            log.read_into(&mut raw, at, READ_BYTES.min(end.saturating_sub(at)))?;
            let is_end = raw.len() < READ_BYTES || at.saturating_add(raw.len()) >= end;
            let left = self.feed(&raw, is_end);
            at = at.saturating_add(raw.len().saturating_sub(left));
            self.shorten();
            if is_end {
                break;
            }
        }
        Ok(())
    }

    /// Drop the middle of a long text. A result shows 64 KB of its ends, and each end keeps more.
    fn shorten(&mut self) {
        let head = self.text.floor_char_boundary(MAX_INLINE_BYTES);
        let tail = self.line.saturating_sub(MAX_INLINE_BYTES);
        let tail = self.text.floor_char_boundary(tail);
        if tail.saturating_sub(head) < READ_BYTES {
            return;
        }
        let middle = self.text.get(head..tail).unwrap_or_default();
        self.omitted = self.omitted.saturating_add(utf16_len(middle));
        self.line = self.line.saturating_sub(middle.len());
        self.text.replace_range(head..tail, "");
    }
}

fn utf16_len(text: &str) -> usize {
    if text.is_ascii() {
        text.len()
    } else {
        text.encode_utf16().count()
    }
}

/// The text of a whole log within the size of a result, and how much of it is left out.
pub(crate) fn bounded(log: &StreamLog) -> io::Result<(String, usize)> {
    let skipped = log.len().saturating_sub(FINAL_BYTES);
    let mut screen = Screen::default();
    if skipped == 0 {
        screen.read(log, 0, FINAL_BYTES)?;
    } else {
        screen.read(log, 0, FINAL_HEAD)?;
        screen.mode = Mode::Plain;
        screen.text.push_str("\n… output cut …\n");
        screen.start_line();
        let tail = FINAL_HEAD.saturating_add(skipped);
        screen.read(log, tail, tail.saturating_add(FINAL_BYTES))?;
    }
    let (inline, omitted) = tool_output::inline(&screen.text);
    let omitted = omitted
        .saturating_add(screen.omitted)
        .saturating_add(skipped);
    Ok((inline.into_owned(), omitted))
}
