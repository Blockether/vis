//! Keep large plain results as lines, not one paint allocation per line.

use vis_tui_text::Style;

use super::Row;

pub(in crate::transcript) struct PlainOutput {
    pub at: usize,
    text: Box<str>,
    ends: Vec<u32>,
    cols: usize,
    inset: usize,
    style: Style,
}

impl PlainOutput {
    pub(super) fn new(
        body: &str,
        room: usize,
        cols: usize,
        inset: usize,
        style: Style,
    ) -> Option<Self> {
        if body.len() < 4096
            || body.len() > u32::MAX as usize
            || !body.is_ascii()
            || body.contains('\x1b')
        {
            return None;
        }
        let mut ends = vec![0];
        let mut end = 0;
        for raw in body.split_inclusive('\n') {
            if line(raw).len() > room {
                return None;
            }
            end += raw.len() as u32;
            ends.push(end);
        }
        (ends.len() > 256).then(|| Self {
            at: 0,
            text: body.into(),
            ends,
            cols,
            inset,
            style,
        })
    }

    pub fn len(&self) -> usize {
        self.ends.len() - 1
    }

    fn text(&self, index: usize) -> &str {
        line(&self.text[self.ends[index] as usize..self.ends[index + 1] as usize])
    }

    pub fn is_padding(&self, index: usize) -> bool {
        self.text(index).is_empty()
    }

    pub fn row(&self, index: usize) -> Row {
        let mut row = Row::band(self.cols, self.style);
        let text = self.text(index);
        if !text.is_empty() {
            row.push(self.inset, text, self.style);
        }
        row
    }

    pub fn append_search(&self, text: &mut String, ends: &mut Vec<usize>) {
        for index in 0..self.len() {
            let line = self.text(index).trim_end();
            if !line.is_empty() {
                text.extend(std::iter::repeat_n(' ', self.inset));
                text.push_str(line);
            }
            ends.push(text.len());
        }
    }
}

// Match str::lines, including its treatment of CRLF.
fn line(raw: &str) -> &str {
    raw.strip_suffix('\n')
        .map_or(raw, |s| s.strip_suffix('\r').unwrap_or(s))
}
