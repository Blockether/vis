//! Keep laid-out bubbles and look up a row without visiting earlier cells.

use std::{collections::BTreeMap, ops::Range, sync::Arc};

use super::{Bubble, Disclosure, Role, bubble, paint::Row};

#[derive(Default)]
pub(super) struct Document {
    starts: Vec<usize>,
    chunks: Vec<Arc<[Row]>>,
    len: usize,
}

impl Document {
    pub fn len(&self) -> usize {
        self.len
    }

    pub fn start(&self, index: usize) -> Option<usize> {
        self.starts.get(index).copied()
    }

    /// Count bubbles with at least one row after the end-exclusive viewport.
    pub fn remaining_bubbles(&self, end: usize) -> usize {
        if end >= self.len {
            return 0;
        }
        self.starts.len() - self.starts[1..].partition_point(|start| *start <= end)
    }

    pub fn bubble_at(&self, row: usize) -> Option<(usize, usize)> {
        let index = self
            .starts
            .partition_point(|start| *start <= row)
            .checked_sub(1)?;
        Some((index, row - self.starts[index]))
    }

    pub fn get(&self, row: usize) -> Option<&Row> {
        if row >= self.len {
            return None;
        }
        let (index, relative) = self.bubble_at(row)?;
        self.chunks.get(index)?.get(relative)
    }

    pub fn rows(&self) -> impl Iterator<Item = &Row> {
        self.chunk_rows(0).flatten()
    }

    fn chunk_rows(&self, index: usize) -> impl Iterator<Item = &[Row]> {
        self.chunks.iter().enumerate().skip(index).map(|(i, rows)| {
            let end = self.start(i + 1).unwrap_or(self.len);
            &rows[..end - self.starts[i]]
        })
    }

    pub fn window(&self, range: Range<usize>) -> impl Iterator<Item = (usize, &Row)> {
        let (index, skip) = self.bubble_at(range.start).unwrap_or_default();
        let count = range.end.saturating_sub(range.start);
        self.chunk_rows(index)
            .flatten()
            .skip(skip)
            .take(count)
            .enumerate()
            .map(move |(n, row)| (n + range.start, row))
    }

    pub fn rebuild(
        &mut self,
        old: &[Bubble],
        new: &[Bubble],
        cols: usize,
        folds: &Disclosure,
        answer_band: bool,
        native: bool,
    ) {
        let mut cached: BTreeMap<_, _> = old
            .iter()
            .zip(std::mem::take(&mut self.chunks))
            .map(|(bubble, rows)| (bubble.id.as_str(), (bubble, rows)))
            .collect();
        self.starts.clear();
        self.len = 0;
        self.chunks.reserve(new.len());
        for (index, bubble) in new.iter().enumerate() {
            self.starts.push(self.len);
            let rows = if cols <= 4 {
                Arc::default()
            } else if let Some((old, mut rows)) = cached.remove(bubble.id.as_str()) {
                if old == bubble {
                    rows
                } else if let Some(progress) = &bubble.progress
                    && old.progress.is_some()
                    && same_body(old, bubble)
                    && let Some(last) = Arc::make_mut(&mut rows).last_mut()
                    && let Some((_, stored)) = last.spinner.as_mut()
                {
                    *stored = progress.clone();
                    rows
                } else {
                    bubble::layout(bubble, cols - 4, folds, answer_band, native).into()
                }
            } else {
                bubble::layout(bubble, cols - 4, folds, answer_band, native).into()
            };
            // The bubble already ends with a separator. Hide extra answer or tool
            // padding before a request, keeping the cached layout for other neighbors.
            let mut shown = rows.len();
            if new
                .get(index + 1)
                .is_some_and(|next| next.role == Role::User)
            {
                while shown >= 2 && rows[shown - 2].is_padding() {
                    shown -= 1;
                }
            }
            self.len += shown;
            self.chunks.push(rows);
        }
    }
}

fn same_body(old: &Bubble, new: &Bubble) -> bool {
    old.role == new.role
        && old.text == new.text
        && old.iterations == new.iterations
        && old.status == new.status
        && old.error == new.error
        && old.session == new.session
        && old.position == new.position
        && old.time == new.time
        && old.meta == new.meta
        && old.agent_name == new.agent_name
        && old.request_kind == new.request_kind
        && old.council == new.council
        && old.show_thinking == new.show_thinking
        && old.show_iterations == new.show_iterations
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn prepend_and_append_reuse_settled_bubble_rows() {
        let mut document = Document::default();
        let folds = Disclosure::default();
        let before = [Bubble::assistant("a", "one"), Bubble::assistant("b", "two")];
        document.rebuild(&[], &before, 40, &folds, false, false);
        let older = Arc::clone(&document.chunks[0]);
        let current = Arc::clone(&document.chunks[1]);
        let after = [
            Bubble::user("older", "before"),
            before[0].clone(),
            Bubble::assistant("b", "two three"),
        ];
        document.rebuild(&before, &after, 40, &folds, false, false);
        assert!(Arc::ptr_eq(&older, &document.chunks[1]));
        assert!(!Arc::ptr_eq(&current, &document.chunks[2]));
        let offset = document.start(2).unwrap();
        assert_eq!(
            document
                .window(offset..offset + 2)
                .map(|(n, row)| (n, row.text()))
                .collect::<Vec<_>>(),
            [(offset, "Vis".to_owned()), (offset + 1, String::new())]
        );
    }
}
