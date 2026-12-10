//! A bubble with plain output retains its chrome and reconstructs just the visible rows.

use std::{cell::OnceCell, ops::Range};

use super::{Row, SearchRows, bubble::PlainOutput};

pub(super) struct Rows {
    chrome: Vec<Row>,
    bands: Vec<PlainOutput>,
    len: usize,
    search: OnceCell<SearchRows>,
}

impl Rows {
    pub fn new(chrome: Vec<Row>, bands: Vec<PlainOutput>) -> Self {
        let len = chrome.len() + bands.iter().map(PlainOutput::len).sum::<usize>();
        Self {
            chrome,
            bands,
            len,
            search: OnceCell::new(),
        }
    }

    pub fn len(&self) -> usize {
        self.len
    }

    fn locate(&self, mut row: usize) -> Result<&Row, (&PlainOutput, usize)> {
        for band in &self.bands {
            if row < band.at {
                break;
            }
            if row - band.at < band.len() {
                return Err((band, row - band.at));
            }
            row -= band.len();
        }
        Ok(&self.chrome[row])
    }

    pub fn before_user(&self) -> usize {
        let mut end = self.len;
        while end >= 2
            && self
                .locate(end - 2)
                .map_or_else(|(band, row)| band.is_padding(row), Row::is_padding)
        {
            end -= 1;
        }
        end
    }

    pub fn slice(&self, rows: Range<usize>) -> Vec<Row> {
        rows.map(|row| {
            self.locate(row)
                .cloned()
                .unwrap_or_else(|(band, row)| band.row(row))
        })
        .collect()
    }

    pub fn search(&self) -> &SearchRows {
        self.search.get_or_init(|| {
            let mut text = String::new();
            let mut ends = Vec::with_capacity(self.len + 1);
            ends.push(0);
            let mut bands = self.bands.iter().peekable();
            for (at, row) in self.chrome.iter().enumerate() {
                while let Some(band) = bands.next_if(|band| band.at == at) {
                    band.append_search(&mut text, &mut ends);
                }
                row.append_text(&mut text);
                ends.push(text.len());
            }
            text.shrink_to_fit();
            SearchRows {
                text,
                ends,
                before_user: self.before_user(),
            }
        })
    }
}
