//! Index exact bubble heights, keeping paint rows only for recently visited bubbles.

use std::{
    cell::{OnceCell, RefCell},
    collections::{BTreeMap, VecDeque},
    ops::{Deref, Range},
    sync::Arc,
};

use super::{Bubble, Disclosure, Role, bubble, paint::Row};

const CACHE_BUBBLES: usize = 64;
const CACHE_ROWS: usize = 1536;
type Rows = Arc<Vec<Row>>;

#[derive(Clone, Copy)]
pub(super) struct Layout<'a> {
    pub cols: usize,
    pub folds: &'a Disclosure,
    pub answer_band: bool,
    pub native: bool,
}

impl Layout<'_> {
    fn compute(self, bubble: &Bubble) -> Rows {
        Arc::new(if self.cols > 4 {
            bubble::layout(
                bubble,
                self.cols - 4,
                self.folds,
                self.answer_band,
                self.native,
            )
        } else {
            Vec::new()
        })
    }
}

/// Geometry does not depend on which paint rows are in the cache.
struct Measure {
    full: usize,
    before_user: usize,
    search: OnceCell<Vec<String>>,
}

impl Measure {
    fn new(rows: &[Row]) -> Self {
        let full = rows.len();
        let mut before_user = full;
        // A bubble always ends with a separator. Hide extra padding before a request.
        while before_user >= 2 && rows[before_user - 2].is_padding() {
            before_user -= 1;
        }
        Self {
            full,
            before_user,
            search: OnceCell::new(),
        }
    }
}

#[derive(Default)]
struct Cache {
    entries: VecDeque<(usize, Rows)>,
    rows: usize,
    visible: Range<usize>,
    #[cfg(test)]
    eager: bool,
}

impl Cache {
    fn take(&mut self, at: usize) -> Option<Rows> {
        let i = self.entries.iter().position(|(index, _)| *index == at)?;
        let (_, rows) = self.entries.remove(i)?;
        self.rows -= rows.len();
        Some(rows)
    }

    fn insert(&mut self, index: usize, rows: Rows) {
        self.rows += rows.len();
        self.entries.push_back((index, rows));
        self.trim();
    }

    fn trim(&mut self) {
        #[cfg(test)]
        if self.eager {
            return;
        }
        // Never drop a painted bubble between the cell, hit and image passes,
        // even when a single visible bubble is larger than the normal cache.
        while self.entries.len() > CACHE_BUBBLES || self.rows > CACHE_ROWS {
            let Some(i) = self
                .entries
                .iter()
                .position(|(index, _)| !self.visible.contains(index))
            else {
                break;
            };
            if let Some((_, gone)) = self.entries.remove(i) {
                self.rows -= gone.len();
            }
        }
    }

    fn keep_prefix(&mut self, prefix: usize) -> BTreeMap<usize, Rows> {
        let mut removed = BTreeMap::new();
        self.entries.retain(|(index, rows)| {
            if *index < prefix {
                return true;
            }
            self.rows -= rows.len();
            removed.insert(*index, Arc::clone(rows));
            false
        });
        removed
    }
}

/// Hold the chunk alive while its row is used; eviction cannot dangle a row.
pub(super) struct RowAt(Rows, usize);

impl Deref for RowAt {
    type Target = Row;

    fn deref(&self) -> &Row {
        &self.0[self.1]
    }
}

#[derive(Default)]
pub(super) struct Document {
    starts: Vec<usize>,
    measures: Vec<Measure>,
    cache: RefCell<Cache>,
    len: usize,
}

impl Document {
    #[cfg(test)]
    pub fn keep_all_rows(&mut self) {
        self.cache.get_mut().eager = true;
    }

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

    fn span(&self, index: usize) -> Range<usize> {
        self.starts[index]..self.start(index + 1).unwrap_or(self.len)
    }

    fn chunk(&self, index: usize, load: impl FnOnce() -> Rows) -> Rows {
        let mut cache = self.cache.borrow_mut();
        let rows = cache.take(index).unwrap_or_else(load);
        cache.insert(index, Arc::clone(&rows));
        rows
    }

    pub fn get(&self, row: usize, bubbles: &[Bubble], layout: Layout<'_>) -> Option<RowAt> {
        if row >= self.len {
            return None;
        }
        let (index, relative) = self.bubble_at(row)?;
        let rows = self.chunk(index, || layout.compute(&bubbles[index]));
        Some(RowAt(rows, relative))
    }

    pub fn paint_window<'a>(
        &'a self,
        range: Range<usize>,
        bubbles: &'a [Bubble],
        layout: Layout<'a>,
    ) -> impl Iterator<Item = (usize, RowAt)> + 'a {
        let first = self.bubble_at(range.start).map_or(0, |(index, _)| index);
        let after = self
            .starts
            .partition_point(|start| *start < range.end.min(self.len));
        let mut cache = self.cache.borrow_mut();
        if cache.visible != (first..after) {
            cache.visible = first..after;
            cache.trim();
        }
        drop(cache);
        self.window(range, bubbles, layout)
    }

    pub fn window<'a>(
        &'a self,
        range: Range<usize>,
        bubbles: &'a [Bubble],
        layout: Layout<'a>,
    ) -> impl Iterator<Item = (usize, RowAt)> + 'a {
        let (first, _) = self.bubble_at(range.start).unwrap_or_default();
        (first..self.starts.len())
            .map(|index| (index, self.span(index)))
            .take_while(move |(_, span)| span.start < range.end)
            .flat_map(move |(index, span)| {
                let clipped = range.start.max(span.start)..range.end.min(span.end);
                let rows = (!clipped.is_empty())
                    .then(|| self.chunk(index, || layout.compute(&bubbles[index])));
                clipped.filter_map(move |row| {
                    Some((row, RowAt(Arc::clone(rows.as_ref()?), row - span.start)))
                })
            })
    }

    /// Index text on the first find; subsequent queries need no off-screen layouts.
    /// A scan never evicts the paint window.
    pub fn text<'a>(
        &'a self,
        bubbles: &'a [Bubble],
        layout: Layout<'a>,
    ) -> impl Iterator<Item = &'a str> + 'a {
        self.measures
            .iter()
            .enumerate()
            .flat_map(move |(index, measure)| {
                let len = self.span(index).len();
                let text = measure.search.get_or_init(|| {
                    if len == 0 {
                        return Vec::new();
                    }
                    let cached = self
                        .cache
                        .borrow()
                        .entries
                        .iter()
                        .find(|(i, _)| *i == index)
                        .map(|(_, rows)| Arc::clone(rows));
                    let rows = cached.unwrap_or_else(|| layout.compute(&bubbles[index]));
                    rows.iter().map(Row::text).collect()
                });
                text[..len].iter().map(String::as_str)
            })
    }

    pub fn rebuild(&mut self, old: &[Bubble], new: &[Bubble], layout: Layout<'_>) {
        #[cfg(test)]
        let old = if self.cache.get_mut().eager {
            &[][..]
        } else {
            old
        };
        // Keep the settled prefix in place. A new neighbour can change the preceding
        // bubble's visible padding without changing its layout or search text.
        let same = old.iter().zip(new).take_while(|(a, b)| a == b).count();
        let prefix = if old.get(same).map(|b| b.role) == new.get(same).map(|b| b.role) {
            same
        } else {
            same.saturating_sub(1)
        };
        let mut measures: BTreeMap<_, _> = old
            .iter()
            .enumerate()
            .skip(prefix)
            .zip(self.measures.drain(prefix..))
            .map(|((index, bubble), size)| (bubble.id.as_str(), (index, bubble, size)))
            .collect();
        self.len = self.start(prefix).unwrap_or(self.len);
        self.starts.truncate(prefix);
        let cache = self.cache.get_mut();
        if cache.visible.end > prefix
            && !old
                .get(cache.visible.clone())
                .zip(new.get(cache.visible.clone()))
                .is_some_and(|(a, b)| a.iter().zip(b).all(|(a, b)| a.id == b.id))
        {
            cache.visible = 0..0;
        }
        let mut chunks = cache.keep_prefix(prefix);
        // On invalidation, discard stale rows before measuring the new layout.
        if old.is_empty() {
            chunks.clear();
        }
        for (index, bubble) in new.iter().enumerate().skip(prefix) {
            self.starts.push(self.len);
            let size = if let Some((at, previous, size)) = measures.remove(bubble.id.as_str())
                && previous == bubble
            {
                if let Some(rows) = chunks.remove(&at) {
                    cache.insert(index, rows);
                }
                size
            } else {
                let rows = layout.compute(bubble);
                let size = Measure::new(&rows);
                if !rows.is_empty() {
                    cache.insert(index, rows);
                }
                size
            };
            self.len += if new
                .get(index + 1)
                .is_some_and(|next| next.role == Role::User)
            {
                size.before_user
            } else {
                size.full
            };
            self.measures.push(size);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_viewport_slice_matches_flat_layout() {
        let bubbles: Vec<_> = (0..83)
            .map(|n| {
                let text = format!("Message {n} 🐈\n\n{}", "left **bold** right ".repeat(n % 6));
                if n % 3 == 0 {
                    Bubble::user(n.to_string(), text)
                } else {
                    Bubble::assistant(n.to_string(), text)
                }
            })
            .collect();
        for cols in [4, 27, 80, 200] {
            let mut document = Document::default();
            let folds = Disclosure::default();
            let layout = Layout {
                cols,
                folds: &folds,
                answer_band: false,
                native: false,
            };
            document.rebuild(&[], &bubbles, layout);
            let mut full = Vec::new();
            if cols > 4 {
                for (i, b) in bubbles.iter().enumerate() {
                    let mut rows = bubble::layout(b, cols - 4, &folds, false, false);
                    if bubbles.get(i + 1).is_some_and(|b| b.role == Role::User) {
                        while rows.len() >= 2 && rows[rows.len() - 2].is_padding() {
                            rows.remove(rows.len() - 2);
                        }
                    }
                    full.extend(rows.into_iter().map(|row| (row.text(), row.hits)));
                }
            }
            assert_eq!(document.len(), full.len());
            for start in 0..=full.len() {
                let end = start + 11;
                let shown: Vec<_> = document
                    .paint_window(start..end, &bubbles, layout)
                    .map(|(index, row)| (index, row.text(), row.hits.clone()))
                    .collect();
                let expected: Vec<_> = full
                    .iter()
                    .enumerate()
                    .skip(start)
                    .take(11)
                    .map(|(index, (text, hits))| (index, text.clone(), hits.clone()))
                    .collect();
                assert_eq!(shown, expected, "width {cols}, viewport row {start}");
            }
        }
    }

    #[test]
    fn an_oversize_visible_chunk_stays_cached_between_paint_passes() {
        let mut cache = Cache {
            visible: 7..9,
            ..Cache::default()
        };
        let wide = Arc::new(vec![Row::new(); CACHE_ROWS + 1]);
        cache.insert(7, Arc::clone(&wide));
        cache.insert(8, Arc::new(vec![Row::new()]));
        cache.insert(9, Arc::new(vec![Row::new()]));
        assert_eq!(cache.entries.len(), 2);
        assert!(Arc::ptr_eq(&cache.take(7).unwrap(), &wide));
    }

    #[test]
    fn a_long_document_retains_only_a_window_of_rows() {
        let mut document = Document::default();
        let bubbles: Vec<_> = (0..256)
            .map(|n| Bubble::assistant(n.to_string(), "A settled answer."))
            .collect();
        let layout = Layout {
            cols: 80,
            folds: &Disclosure::default(),
            answer_band: false,
            native: false,
        };
        document.rebuild(&[], &bubbles, layout);
        assert!(document.cache.borrow().entries.len() <= CACHE_BUBBLES);
        let last = document.start(255).unwrap();
        assert_eq!(
            document.get(last + 2, &bubbles, layout).unwrap().text(),
            "A settled answer."
        );
        let first = document.get(2, &bubbles, layout).unwrap();
        assert_eq!(first.text(), "A settled answer.");
        assert_eq!(document.start(255), Some(last));
    }

    #[test]
    fn prepend_and_append_reuse_settled_bubble_rows() {
        let mut document = Document::default();
        let layout = Layout {
            cols: 40,
            folds: &Disclosure::default(),
            answer_band: false,
            native: false,
        };
        let before = [Bubble::assistant("a", "one"), Bubble::assistant("b", "two")];
        document.rebuild(&[], &before, layout);
        let older = document.get(0, &before, layout).unwrap();
        let current = document
            .get(document.start(1).unwrap(), &before, layout)
            .unwrap();
        let after = [
            Bubble::user("older", "before"),
            before[0].clone(),
            Bubble::assistant("b", "two three"),
        ];
        document.rebuild(&before, &after, layout);
        let moved = document
            .get(document.start(1).unwrap(), &after, layout)
            .unwrap();
        let changed = document
            .get(document.start(2).unwrap(), &after, layout)
            .unwrap();
        assert!(Arc::ptr_eq(&older.0, &moved.0));
        assert!(!Arc::ptr_eq(&current.0, &changed.0));
        let offset = document.start(2).unwrap();
        assert_eq!(
            document
                .window(offset..offset + 2, &after, layout)
                .map(|(n, row)| (n, row.text()))
                .collect::<Vec<_>>(),
            [(offset, "Vis".to_owned()), (offset + 1, String::new())]
        );
    }
}
