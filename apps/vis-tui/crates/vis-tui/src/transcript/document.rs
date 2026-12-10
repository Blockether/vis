//! Index exact bubble heights, keeping paint rows only for recently visited bubbles.

use std::{
    cell::RefCell,
    collections::{BTreeMap, BTreeSet, VecDeque},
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
        Arc::new(self.rows(bubble))
    }

    fn rows(self, bubble: &Bubble) -> Vec<Row> {
        if self.cols > 4 {
            bubble::layout(
                bubble,
                self.cols - 4,
                self.folds,
                self.answer_band,
                self.native,
            )
        } else {
            Vec::new()
        }
    }
}

/// Geometry does not depend on which paint rows are in the cache.
struct Measure {
    full: usize,
    before_user: usize,
    search: Option<SearchRows>,
    exact: bool,
}

impl Measure {
    fn new(rows: &[Row]) -> Self {
        let search = SearchRows::new(rows);
        Self {
            full: search.full(),
            before_user: search.before_user,
            search: Some(search),
            exact: true,
        }
    }

    fn adopt_search_height(&mut self) {
        let search = self.search.as_ref().expect("packed search rows");
        self.full = search.full();
        self.before_user = search.before_user;
        self.exact = true;
    }

    fn estimate(previous: Option<&Self>, bubble: &Bubble, cols: usize) -> Self {
        let full = previous.filter(|size| size.full != 0).map_or_else(
            || 4 + bubble.text.len().div_ceil(cols - 4),
            |size| size.full,
        );
        let before_user = previous
            .filter(|size| size.before_user != 0)
            .map_or(full, |size| size.before_user);
        Self {
            full,
            before_user,
            search: None,
            exact: false,
        }
    }

    fn len(&self, next: Option<&Bubble>) -> usize {
        if next.is_some_and(|bubble| bubble.role == Role::User) {
            self.before_user
        } else {
            self.full
        }
    }
}

/// Only searchable text and row boundaries survive paint-row eviction.
struct SearchRows {
    text: String,
    ends: Vec<usize>,
    before_user: usize,
}

impl SearchRows {
    fn new(rows: &[Row]) -> Self {
        let mut text = String::new();
        let mut ends = Vec::with_capacity(rows.len() + 1);
        ends.push(0);
        for row in rows {
            row.append_text(&mut text);
            ends.push(text.len());
        }
        let mut before_user = rows.len();
        // Hide extra padding before a request, keeping the separator.
        while before_user >= 2 && rows[before_user - 2].is_padding() {
            before_user -= 1;
        }
        Self {
            text,
            ends,
            before_user,
        }
    }

    fn full(&self) -> usize {
        self.ends.len() - 1
    }

    fn len(&self, next: Option<&Bubble>) -> usize {
        if next.is_some_and(|bubble| bubble.role == Role::User) {
            self.before_user
        } else {
            self.full()
        }
    }

    fn iter(&self, len: usize) -> impl Iterator<Item = &str> {
        self.ends
            .windows(2)
            .take(len)
            .map(|ends| &self.text[ends[0]..ends[1]])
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
            let Some(i) = self.eviction_candidate() else {
                break;
            };
            if let Some((_, gone)) = self.entries.remove(i) {
                self.rows -= gone.len();
            }
        }
    }

    fn distance(&self, index: usize) -> usize {
        if index < self.visible.start {
            self.visible.start - index
        } else {
            index.saturating_sub(self.visible.end.saturating_sub(1))
        }
    }

    fn eviction_candidate(&self) -> Option<usize> {
        if self.visible.is_empty() {
            return (!self.entries.is_empty()).then_some(0);
        }
        // Keep the nearest off-screen rows. Age only breaks ties, so a recent
        // jump/selection cannot displace the rows beside the reading window.
        self.entries
            .iter()
            .enumerate()
            .filter(|(_, (index, _))| !self.visible.contains(index))
            .max_by_key(|(age, (index, _))| (self.distance(*index), std::cmp::Reverse(*age)))
            .map(|(i, _)| i)
    }

    fn wants(&self, index: usize, rows: usize) -> bool {
        rows <= CACHE_ROWS
            && ((self.entries.len() < CACHE_BUBBLES && self.rows + rows <= CACHE_ROWS)
                || self
                    .eviction_candidate()
                    .is_some_and(|i| self.distance(self.entries[i].0) > self.distance(index)))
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
    pending: BTreeSet<usize>,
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

    pub fn search_rows<'a>(
        &'a self,
        bubbles: &'a [Bubble],
    ) -> impl Iterator<Item = (usize, usize, &'a str)> {
        self.measures
            .iter()
            .enumerate()
            .flat_map(|(index, measure)| {
                let search = measure.search.as_ref().expect("packed search rows");
                search
                    .iter(search.len(bubbles.get(index + 1)))
                    .enumerate()
                    .map(move |(row, text)| (index, row, text))
            })
    }

    pub fn prefetch(&self, from: usize, toward: usize, bubbles: &[Bubble], layout: Layout<'_>) {
        let Some((index, _)) = self.bubble_at(toward) else {
            return;
        };
        let mut cache = self.cache.borrow_mut();
        let len = self.starts.len();
        let backward = toward < from;
        let start = std::time::Instant::now();
        // Start near the next frame and work outward in the scroll direction.
        // Do not fill the cache with chunks that would immediately evict themselves.
        let first = if backward {
            let Some(before) = cache.visible.start.checked_sub(1) else {
                return;
            };
            index.min(before)
        } else {
            index.max(cache.visible.end)
        };
        for step in 0..8 {
            let Some(i) = (if backward {
                first.checked_sub(step)
            } else {
                first.checked_add(step).filter(|i| *i < len)
            }) else {
                break;
            };
            if cache.visible.contains(&i) || cache.entries.iter().any(|(at, _)| *at == i) {
                continue;
            }
            if self.pending.contains(&i) || !cache.wants(i, self.span(i).len()) {
                break;
            }
            cache.insert(i, layout.compute(&bubbles[i]));
            if start.elapsed() >= std::time::Duration::from_millis(2) {
                break;
            }
        }
    }

    pub fn measuring(&self) -> bool {
        !self.pending.is_empty()
    }

    pub fn thumb_is_exact(&self, top: usize, height: usize, track: usize) -> bool {
        let bottom = self.len.saturating_sub(height);
        if !self.measuring() || top == 0 || top >= bottom {
            return true;
        }
        let (index, _) = self.bubble_at(top).expect("interior row");
        // Every bubble has a header and separator. Far from the opposite edge,
        // a known prefix/suffix pins the thumb to one cell even at this lower bound.
        let min_bottom = self.measures.len().saturating_mul(2).saturating_sub(height);
        let span = track.saturating_sub(1);
        (self.pending.first().is_some_and(|&i| i > index) && top.saturating_mul(span) < min_bottom)
            || (self.pending.last().is_some_and(|&i| i < index)
                && (bottom - top).saturating_mul(span) < min_bottom)
    }

    pub fn anchor(&self, (index, relative): (usize, usize)) -> Option<usize> {
        let span = self.span(index);
        (!span.is_empty()).then(|| span.start + relative.min(span.len() - 1))
    }

    pub fn ensure(
        &mut self,
        (index, relative): (usize, usize),
        before: usize,
        after: usize,
        bubbles: &[Bubble],
        layout: Layout<'_>,
    ) {
        if !self.measuring() {
            return;
        }
        let pending = self.pending.len();
        let size = self.measure(index, bubbles, layout);
        let relative = relative.min(size.saturating_sub(1));
        let mut left = before.saturating_sub(relative);
        for i in (0..index).rev() {
            if left == 0 {
                break;
            }
            left = left.saturating_sub(self.measure(i, bubbles, layout));
        }
        let mut left = after.saturating_sub(size - relative);
        for i in index + 1..self.measures.len() {
            if left == 0 {
                break;
            }
            left = left.saturating_sub(self.measure(i, bubbles, layout));
        }
        if self.pending.len() != pending {
            self.reindex(bubbles);
        }
    }

    pub fn warm(&mut self, index: usize, limit: usize, bubbles: &[Bubble], layout: Layout<'_>) {
        if limit == usize::MAX {
            self.finish_measurements(bubbles, layout);
            return;
        }
        let start = std::time::Instant::now();
        for i in 0..limit {
            let before = self.pending.range(..index).next_back().copied();
            let after = self.pending.range(index..).next().copied();
            let Some(next) = (if i % 2 == 0 {
                before.or(after)
            } else {
                after.or(before)
            }) else {
                break;
            };
            self.measure(next, bubbles, layout);
            if start.elapsed() >= std::time::Duration::from_millis(2) {
                break;
            }
        }
        self.reindex(bubbles);
    }

    fn measure(&mut self, index: usize, bubbles: &[Bubble], layout: Layout<'_>) -> usize {
        if self.pending.remove(&index) {
            let measure = &mut self.measures[index];
            if measure.search.is_some() {
                measure.adopt_search_height();
            } else {
                let rows = layout.compute(&bubbles[index]);
                *measure = Measure::new(&rows);
                if !rows.is_empty() {
                    self.cache.get_mut().insert(index, rows);
                }
            }
        }
        self.measures[index].len(bubbles.get(index + 1))
    }

    pub fn pack_search(&mut self, bubbles: &[Bubble], layout: Layout<'_>) {
        if !self.measuring() || self.measures.iter().all(|m| m.search.is_some()) {
            return;
        }
        // Search the same wrapped text as paint, including chrome, without
        // committing off-screen heights or retaining paint rows.
        let pack = |measures: &mut [Measure], offset| {
            for (i, measure) in measures.iter_mut().enumerate() {
                if measure.search.is_none() {
                    measure.search = Some(SearchRows::new(&layout.rows(&bubbles[i + offset])));
                }
            }
        };
        if self.pending.len() < 512 {
            pack(&mut self.measures, 0);
        } else {
            let mid = *self.pending.iter().nth(self.pending.len() / 2).unwrap();
            let (left, right) = self.measures.split_at_mut(mid);
            std::thread::scope(|scope| {
                scope.spawn(|| pack(left, 0));
                pack(right, mid);
            });
        }
    }

    fn finish_measurements(&mut self, bubbles: &[Bubble], layout: Layout<'_>) {
        self.pack_search(bubbles, layout);
        for i in std::mem::take(&mut self.pending) {
            self.measures[i].adopt_search_height();
        }
        self.reindex(bubbles);
    }

    fn reindex(&mut self, bubbles: &[Bubble]) {
        self.len = 0;
        for (i, start) in self.starts.iter_mut().enumerate() {
            *start = self.len;
            self.len += self.measures[i].len(bubbles.get(i + 1));
        }
    }

    pub fn rebuild(&mut self, old: &[Bubble], new: &[Bubble], layout: Layout<'_>, estimate: bool) {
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
        let previous_sizes = if estimate && old.is_empty() {
            std::mem::take(&mut self.measures)
        } else {
            Vec::new()
        };
        self.pending.split_off(&prefix);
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
            } else if estimate {
                Measure::estimate(previous_sizes.get(index), bubble, layout.cols)
            } else {
                let rows = layout.compute(bubble);
                let size = Measure::new(&rows);
                if !rows.is_empty() {
                    cache.insert(index, rows);
                }
                size
            };
            self.len += size.len(new.get(index + 1));
            if !size.exact {
                self.pending.insert(index);
            }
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
            document.rebuild(&[], &bubbles, layout, false);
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
    fn eviction_rejects_far_chunks_even_when_they_were_used_last() {
        let mut cache = Cache {
            visible: 65..66,
            ..Cache::default()
        };
        let rows = Arc::new(vec![Row::new(); CACHE_ROWS / 2]);
        cache.insert(64, Arc::clone(&rows));
        cache.insert(65, Arc::clone(&rows));
        cache.insert(0, Arc::clone(&rows));
        assert!(cache.take(64).is_some());
        assert!(cache.take(0).is_none());
    }

    #[test]
    fn first_find_uses_the_index_for_evicted_rows() {
        let mut document = Document::default();
        let bubbles: Vec<_> = (0..256)
            .map(|n| Bubble::assistant(n.to_string(), format!("猫 İST exactly {n}")))
            .collect();
        let layout = Layout {
            cols: 80,
            folds: &Disclosure::default(),
            answer_band: false,
            native: false,
        };
        document.rebuild(&[], &bubbles, layout, false);
        assert!(document.cache.borrow().entries.iter().all(|(i, _)| *i != 0));
        // The text iterator has no source bubbles from which to rebuild rows.
        let mut indexed = super::super::Find {
            query: "i\u{307}st exactly".into(),
            ..Default::default()
        };
        let mut flat = indexed.clone();
        indexed.recompute(document.search_rows(&bubbles));
        let expected: Vec<Vec<_>> = bubbles
            .iter()
            .map(|b| layout.compute(b).iter().map(Row::text).collect())
            .collect();
        flat.recompute(expected.iter().enumerate().flat_map(|(index, rows)| {
            rows.iter()
                .enumerate()
                .map(move |(row, text)| (index, row, text.as_str()))
        }));
        assert_eq!(indexed.total, 256);
        assert_eq!(indexed.matches, flat.matches);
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
        document.rebuild(&[], &bubbles, layout, false);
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
        document.rebuild(&[], &before, layout, false);
        let older = document.get(0, &before, layout).unwrap();
        let current = document
            .get(document.start(1).unwrap(), &before, layout)
            .unwrap();
        let after = [
            Bubble::user("older", "before"),
            before[0].clone(),
            Bubble::assistant("b", "two three"),
        ];
        document.rebuild(&before, &after, layout, false);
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
