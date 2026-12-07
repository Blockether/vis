//! Vis uses SGR as a foreground-role code, not as a terminal theme.

use crate::{
    Style, StyledRun, fold_columns, graphemes, is_inline_sentinel, text_index, truncate_columns,
    width,
};
use std::borrow::Cow;

const START: &str = "\x1b[";
const RESET: &str = "\x1b[0m";

fn sgr_end(text: &str) -> Option<usize> {
    let body = text.strip_prefix(START)?;
    let end = body.find('m')?;
    body[..end]
        .chars()
        .all(|c| c.is_ascii_digit() || c == ';')
        .then_some(end + 3)
}

/// Resolve the foreground selected by one SGR parameter string.
pub fn foreground(params: &str, current: &'static str, base: &'static str) -> &'static str {
    let mut codes = params
        .split(';')
        .filter_map(|s| s.parse::<i64>().ok())
        .peekable();
    if codes.peek().is_none() {
        return base;
    }
    codes.fold(current, |role, code| match code {
        0 => base,
        7 => "result-highlight-fg",
        30 => "code-block-fg",
        31 => "code-syntax-string-fg",
        32 | 92 => "code-success-fg",
        33 => "warning-fg",
        34 => "code-syntax-number-fg",
        35 => "code-syntax-special-fg",
        36 => "code-syntax-keyword-fg",
        37 => "text-fg",
        90 => "code-syntax-comment-fg",
        91 => "code-error-fg",
        _ => role,
    })
}

/// Resolve inline directives over a base style. Code clears the inherited modifiers.
pub fn inline_runs(text: &str, base: Style, code: Style) -> Vec<StyledRun> {
    let mut open = 0u8;
    let mut from = 0;
    let mut out = Vec::new();
    let resolve = |open| {
        if open & 8 != 0 {
            code
        } else {
            Style {
                bold: base.bold || open & 1 != 0,
                italic: base.italic || open & 2 != 0,
                strike: base.strike || open & 4 != 0,
                underline: base.underline || open & 16 != 0,
                ..base
            }
        }
    };
    for (i, ch) in text.char_indices().filter(|(_, c)| is_inline_sentinel(*c)) {
        if i > from {
            out.push(StyledRun::new(&text[from..i], resolve(open)));
        }
        let n = ch as u32 - 0xe110;
        let bit = 1 << (n >> 1);
        if n & 1 == 0 {
            open |= bit;
        } else {
            open &= !bit;
        }
        from = i + ch.len_utf8();
    }
    if from < text.len() {
        out.push(StyledRun::new(&text[from..], resolve(open)));
    }
    out
}

/// Resolve one ANSI line into styled runs. The caller owns the background.
pub fn styled_runs(mut text: &str, base: Style, code: Style) -> Vec<StyledRun> {
    let mut out = Vec::new();
    let mut style = base;
    while !text.is_empty() {
        if let Some(after) = text.strip_prefix(START) {
            let Some(end) = after.find('m') else {
                out.extend(inline_runs(text, style, code));
                break;
            };
            style.fg = foreground(&after[..end], style.fg, base.fg);
            text = &after[end + 1..];
        } else {
            let end = text.find(START).unwrap_or(text.len());
            out.extend(inline_runs(&text[..end], style, code));
            text = &text[end..];
        }
    }
    out
}

/// Remove only well-formed SGR. Other escape bytes stay in the string.
pub fn strip_sgr(text: &str) -> Cow<'_, str> {
    if !text.contains(START) {
        return Cow::Borrowed(text);
    }
    let mut out = String::with_capacity(text.len());
    let mut rest = text;
    while let Some(i) = rest.find(START) {
        out.push_str(&rest[..i]);
        rest = &rest[i..];
        if let Some(end) = sgr_end(rest) {
            rest = &rest[end..];
        } else {
            out.push_str(START);
            rest = &rest[2..];
        }
    }
    out.push_str(rest);
    Cow::Owned(out)
}

/// Clip a line without counting SGR bytes. A malformed escape starts with `·`.
pub fn truncate(text: &str, cols: usize) -> Cow<'_, str> {
    if !text.contains('\x1b') {
        return truncate_columns(text, cols);
    }
    let mut out = String::new();
    let mut rest = text;
    let mut left = cols;
    while left > 0 && !rest.is_empty() {
        if rest.starts_with('\x1b') {
            if let Some(end) = sgr_end(rest) {
                out.push_str(&rest[..end]);
                rest = &rest[end..];
            } else {
                out.push('·');
                rest = &rest[1..];
                left -= 1;
            }
        } else {
            let end = rest.find('\x1b').unwrap_or(rest.len());
            let chunk = &rest[..end];
            let w = width(chunk);
            if w > left {
                out.push_str(&truncate_columns(chunk, left));
                break;
            }
            out.push_str(chunk);
            rest = &rest[end..];
            left -= w;
        }
    }
    Cow::Owned(out)
}

fn update_active(active: &mut String, esc: &str) {
    if matches!(&esc[2..esc.len() - 1], "" | "0" | "00") {
        active.clear();
    } else {
        active.push_str(esc);
    }
}

/// Fold one line and reopen the color sequence on each continuation.
pub fn fold(text: &str, cols: usize) -> Vec<Cow<'_, str>> {
    let cols = cols.max(1);
    if !text.contains('\x1b') {
        return fold_columns(text, cols);
    }
    let mut out = Vec::new();
    let mut rest = text;
    let mut active = String::new();
    let mut row = String::new();
    let mut used = 0;
    loop {
        if rest.is_empty() {
            out.push(Cow::Owned(row));
            return out;
        }
        if let Some(after) = rest.strip_prefix(START) {
            let Some(end) = after.find('m') else {
                row.push_str(rest);
                out.push(Cow::Owned(row));
                return out;
            };
            let (esc, next) = rest.split_at(end + 3);
            update_active(&mut active, esc);
            row.push_str(esc);
            rest = next;
            continue;
        }
        let end = rest.find(START).unwrap_or(rest.len());
        let run = &rest[..end];
        let mut fit = text_index(run, cols - used);
        if fit == run.len() {
            used += width(run);
            row.push_str(run);
            rest = &rest[end..];
            continue;
        }
        if fit == 0 && used == 0 {
            fit = graphemes(run).next().map_or(0, |(g, _)| g.len());
        }
        row.push_str(&run[..fit]);
        row.push_str(RESET);
        out.push(Cow::Owned(std::mem::replace(&mut row, active.clone())));
        used = 0;
        rest = &rest[fit..];
    }
}

/// Clip a column window and reopen any SGR active at its left edge.
pub fn slice(text: &str, start: usize, cols: usize) -> Cow<'_, str> {
    if cols == 0 {
        return Cow::Borrowed("");
    }
    let end = start.saturating_add(cols);
    if !text.contains('\x1b') {
        return Cow::Borrowed(&text[text_index(text, start)..text_index(text, end)]);
    }
    let mut rest = text;
    let mut active = String::new();
    let mut out = String::new();
    let mut col = 0;
    let mut opened = false;
    let mut needs_reset = false;
    while !rest.is_empty() && col < end {
        if let Some(after) = rest.strip_prefix(START) {
            let Some(i) = after.find('m') else { break };
            let (esc, next) = rest.split_at(i + 3);
            update_active(&mut active, esc);
            if opened {
                out.push_str(esc);
                needs_reset = true;
            }
            rest = next;
        } else {
            let index = rest.find(START).unwrap_or(rest.len());
            let (run, next) = rest.split_at(index);
            let run_end = col + width(run);
            let lo = start.saturating_sub(col);
            let hi = end.min(run_end) - col;
            if lo < hi {
                if !opened && !active.is_empty() {
                    out.push_str(&active);
                    needs_reset = true;
                }
                out.push_str(&run[text_index(run, lo)..text_index(run, hi)]);
                opened = true;
            }
            col = run_end;
            rest = next;
        }
    }
    if needs_reset {
        out.push_str(RESET);
    }
    Cow::Owned(out)
}
