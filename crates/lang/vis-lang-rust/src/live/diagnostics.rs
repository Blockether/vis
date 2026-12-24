//! Translate rustc spans back to the submitted text. Generated storage,
//! imports from earlier cells and inference code have no user coordinates.
use crate::cargo_json::{Message, Severity};

#[derive(Default)]
pub(super) struct Section {
    pub text: String,
    // Offset in the section, offset in the user's cell, length in bytes.
    pieces: Vec<(usize, usize, usize)>,
}

impl Section {
    pub fn copy(&mut self, text: &str, start: usize) {
        self.pieces.push((self.text.len(), start, text.len()));
        self.text.push_str(text);
    }
}

#[derive(Default)]
pub(super) struct Locations {
    pieces: Vec<(usize, usize, usize)>,
}

impl Locations {
    pub fn append(&mut self, code: &mut String, section: &Section) {
        self.pieces.extend(
            section
                .pieces
                .iter()
                .map(|(pos, start, len)| (code.len() + pos, *start, *len)),
        );
        code.push_str(&section.text);
    }

    fn point(&self, user: &str, byte: usize) -> Option<(usize, usize)> {
        let &(pos, start, len) = self.pieces.iter().rev().find(|&&(pos, _, _)| pos <= byte)?;
        if byte - pos > len {
            return None;
        }
        let prefix = user.get(..start + (byte - pos))?;
        Some((
            prefix.bytes().filter(|&b| b == b'\n').count() + 1,
            prefix.rsplit('\n').next()?.chars().count() + 1,
        ))
    }

    fn excerpt(&self, user: &str, byte: usize) -> Option<String> {
        let (line, col) = self.point(user, byte)?;
        let text = user.lines().nth(line - 1)?;
        let pad: String = text
            .chars()
            .take(col - 1)
            .map(|c| if c == '\t' { '\t' } else { ' ' })
            .collect();
        Some(format!("line {line}, column {col}\n{text}\n{pad}^"))
    }

    pub(crate) fn explain(&self, user: &str, file: &str, msg: &Message) -> String {
        let mut out = String::new();
        let said = msg.message.as_deref();
        if msg.level != Some(Severity::Error)
            || said.is_some_and(|s| s.starts_with("aborting due to "))
        {
            return out;
        }
        if let Some(id) = &msg.code.code {
            out += &format!("{id}: ");
        }
        out += said.unwrap_or("Rust compilation failed");
        out.push('\n');
        for span in &msg.spans {
            let mut site = span;
            while let Some(parent) = &site.expansion {
                site = &parent.span;
                if site.file_name.as_deref() == Some(file) {
                    break;
                }
            }
            if site.file_name.as_deref() != Some(file) {
                continue;
            }
            if let Some(at) = site.byte_start.and_then(|b| self.excerpt(user, b)) {
                out += &at;
                if let Some(reason) = &span.label {
                    out.push(' ');
                    out += reason;
                }
                out.push('\n');
            }
        }
        for child in &msg.children {
            if child.level == Some(Severity::Help)
                && let Some(hint) = &child.message
            {
                out += &format!("help: {hint}\n");
            }
        }
        out
    }

    // Keep source only for definitions which can be called from future cells.
    // The generated inference history is deliberately excluded.
    pub fn frame(&self, user: &str, compiled: &str) -> Frame {
        let mut lines = Vec::new();
        let mut last = 0;
        let mut row = 1;
        for &(pos, start, len) in &self.pieces {
            row += compiled[last..pos].bytes().filter(|&b| b == b'\n').count();
            last = pos;
            let col = compiled[..pos]
                .rsplit('\n')
                .next()
                .unwrap_or_default()
                .chars()
                .count()
                + 1;
            lines.push((row, col, start, len));
        }
        Frame {
            source: user.to_owned(),
            lines,
        }
    }
}

pub(super) struct Frame {
    source: String,
    lines: Vec<(usize, usize, usize, usize)>,
}

impl Frame {
    pub fn describe(&self, row: usize, col: usize) -> Option<String> {
        let &(r, c, start, len) = self
            .lines
            .iter()
            .rev()
            .find(|&&(r, c, _, _)| (r, c) <= (row, col))?;
        let piece = self.source.get(start..start + len)?;
        let mut lines = piece.split_inclusive('\n');
        let mut byte = start;
        for _ in r..row {
            byte += lines.next()?.len();
        }
        byte += lines
            .next()?
            .char_indices()
            .nth(col.checked_sub(if r == row { c } else { 1 })?)?
            .0;
        Locations {
            pieces: vec![(0, 0, self.source.len())],
        }
        .excerpt(&self.source, byte)
    }
}

pub(super) fn panic_site(stderr: &str) -> Option<(u64, usize, usize, &str)> {
    let (_, rest) = stderr.rsplit_once("panicked at cell_")?;
    let (id, rest) = rest.split_once(".rs:")?;
    let (location, msg) = rest.split_once('\n')?;
    let (line, col) = location.trim_end_matches(':').split_once(':')?;
    Some((
        id.parse().ok()?,
        line.parse().ok()?,
        col.parse().ok()?,
        msg.lines().next()?,
    ))
}
