//! The text of a shell stream. An offset is a byte of the stream; the text is terminal text.

use crate::StreamLog;
use std::io;
use vis_contract::shell::{ShellRange, ShellText};

/// The most bytes that a final result decodes. It reads a longer log only at both ends.
pub(crate) const FINAL_BYTES: usize = 1024 * 1024;
const FINAL_HEAD: usize = FINAL_BYTES / 4;
/// A window starts to follow the terminal state this far before its first byte.
const LOOK_BACK: usize = 64 * 1024;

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
    let mut mode = Mode::Plain;
    for c in String::from_utf8_lossy(&before).chars() {
        mode.step(c);
    }
    let wide = |count| u64::try_from(count).unwrap_or(u64::MAX);
    Ok(ShellText {
        text: terminal_window(&mut mode, raw.get(start..end).unwrap_or_default()),
        next: wide(offset.saturating_add(end)),
        size: wide(log.len()),
    })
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
        format!("{head}\n… output cut …\n{tail}")
    };
    let (inline, omitted) = vis_gateway_core::tool_output::inline(&text);
    Ok((inline.into_owned(), omitted.saturating_add(skipped)))
}
