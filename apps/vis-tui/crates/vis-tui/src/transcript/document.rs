//! Index exact bubble heights, keeping paint rows only for recently visited bubbles.

use std::{
    cell::RefCell,
    collections::{BTreeMap, BTreeSet, VecDeque},
    ops::{Deref, Range},
    sync::Arc,
};

mod bands;
mod light;
mod packed;
mod worker;

use super::{Bubble, Disclosure, Role, bubble, paint::Row};

const CACHE_BUBBLES: usize = 64;
const CACHE_ROWS: usize = 1536;
const PAINT_MARGIN: usize = 32;
type Rows = Arc<Vec<Row>>;

#[derive(Clone, Copy)]
pub(super) struct Layout<'a> {
    pub cols: usize,
    pub folds: &'a Disclosure,
    pub answer_band: bool,
    pub native: bool,
}

impl Layout<'_> {
    fn measure(self, bubble: &Bubble) -> (Measure, Option<Vec<Row>>) {
        let mut bands = Vec::new();
        let rows = if self.cols > 4 {
            bubble::layout_with_output(
                bubble,
                self.cols - 4,
                self.folds,
                self.answer_band,
                self.native,
                Some(&mut bands),
            )
        } else {
            Vec::new()
        };
        if bands.is_empty() {
            let mut size = Measure::new(&rows);
            if bubble.role == Role::Assistant {
                size.light = light::Rows::pack(&rows);
            }
            (size, Some(rows))
        } else {
            (Measure::packed(packed::Rows::new(rows, bands)), None)
        }
    }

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
    packed: Option<Box<packed::Rows>>,
    bands: Vec<bands::Band>,
    light: Option<Box<light::Rows>>,
    exact: bool,
}

impl Measure {
    fn new(rows: &[Row]) -> Self {
        let search = SearchRows::new(rows);
        Self {
            full: search.full(),
            before_user: search.before_user,
            search: Some(search),
            packed: None,
            bands: if rows.len() > CACHE_ROWS {
                bands::Band::collect(rows)
            } else {
                Vec::new()
            },
            light: None,
            exact: true,
        }
    }

    fn packed(rows: packed::Rows) -> Self {
        Self {
            full: rows.len(),
            before_user: rows.before_user(),
            search: None,
            packed: Some(Box::new(rows)),
            bands: Vec::new(),
            light: None,
            exact: true,
        }
    }

    fn searchable(&self) -> bool {
        self.search.is_some() || self.packed.is_some()
    }

    fn search(&self) -> Option<&SearchRows> {
        self.search
            .as_ref()
            .or_else(|| self.packed.as_ref().map(|rows| rows.search()))
    }

    fn adopt_search_height(&mut self) {
        let (full, before_user) = if let Some(rows) = &self.packed {
            (rows.len(), rows.before_user())
        } else {
            let search = self.search.as_ref().expect("packed search rows");
            (search.full(), search.before_user)
        };
        self.full = full;
        self.before_user = before_user;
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
            packed: None,
            bands: Vec::new(),
            light: None,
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

    fn saved_height(&self) -> [u32; 2] {
        // Large results need their paint window index as well as their height.
        let (full, before_user) = if self.exact {
            (self.full, self.before_user)
        } else if let Some(search) = &self.search {
            (search.full(), search.before_user)
        } else {
            return [0, 0];
        };
        if full <= CACHE_ROWS {
            [full as u32, before_user as u32]
        } else {
            [0, 0]
        }
    }

    fn restore(([full, before_user], light): Saved) -> Option<Self> {
        (full != 0).then(|| Self {
            full: full as usize,
            before_user: before_user as usize,
            search: None,
            packed: None,
            bands: Vec::new(),
            light,
            exact: true,
        })
    }
}

// A reading line is compared with nearby rows to disambiguate repeated text.
// This also gives a blank first row a nearby nonblank landmark.
pub(super) struct ReadingLine {
    relative: usize,
    context: [Option<String>; 5],
}

impl ReadingLine {
    fn relocate(&self, rows: &SearchRows) -> Option<usize> {
        let pivot = [2, 3, 1, 4, 0].into_iter().find(|&i| {
            self.context[i]
                .as_ref()
                .is_some_and(|text| !text.is_empty())
        })?;
        let landmark = self.context[pivot].as_deref()?;
        let score = |relative: usize| {
            self.context
                .iter()
                .enumerate()
                .filter(|(i, expected)| {
                    relative
                        .checked_add_signed(*i as isize - 2)
                        .and_then(|row| rows.row(row))
                        .map(str::trim)
                        == expected.as_deref()
                })
                .count()
        };
        if score(self.relative) == self.context.len() {
            return Some(self.relative);
        }
        rows.iter(rows.full())
            .enumerate()
            .filter(|(_, row)| row.trim() == landmark)
            .filter_map(|(row, _)| row.checked_add_signed(2 - pivot as isize))
            .max_by_key(|&relative| {
                (
                    score(relative),
                    std::cmp::Reverse(relative.abs_diff(self.relative)),
                )
            })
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
        text.shrink_to_fit();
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

    fn row(&self, index: usize) -> Option<&str> {
        let ends = self.ends.get(index..index + 2)?;
        Some(&self.text[ends[0]..ends[1]])
    }

    fn iter(&self, len: usize) -> impl Iterator<Item = &str> {
        self.ends
            .windows(2)
            .take(len)
            .map(|ends| &self.text[ends[0]..ends[1]])
    }
}

#[derive(Clone)]
struct Chunk {
    start: usize,
    rows: Rows,
}

impl Chunk {
    fn full(rows: Rows) -> Self {
        Self { start: 0, rows }
    }

    fn covers(&self, range: &Range<usize>) -> bool {
        self.start <= range.start && self.start + self.rows.len() >= range.end
    }

    fn at(&self, row: usize) -> RowAt {
        RowAt(Arc::clone(&self.rows), row - self.start)
    }
}

#[derive(Default)]
struct Cache {
    entries: VecDeque<(usize, Chunk)>,
    rows: usize,
    visible: Range<usize>,
    #[cfg(test)]
    eager: bool,
}

impl Cache {
    fn take(&mut self, at: usize) -> Option<Chunk> {
        let i = self.entries.iter().position(|(index, _)| *index == at)?;
        let (_, rows) = self.entries.remove(i)?;
        self.rows -= rows.rows.len();
        Some(rows)
    }

    fn insert(&mut self, index: usize, rows: Rows) {
        if rows.len() <= CACHE_ROWS {
            self.put(index, Chunk::full(rows));
        }
    }

    fn put(&mut self, index: usize, chunk: Chunk) {
        self.rows += chunk.rows.len();
        self.entries.push_back((index, chunk));
        self.trim();
    }

    fn trim(&mut self) {
        #[cfg(test)]
        if self.eager {
            return;
        }
        // Keep the visible slices for the cell, hit and image passes.
        while self.entries.len() > CACHE_BUBBLES || self.rows > CACHE_ROWS {
            let Some(i) = self.eviction_candidate() else {
                break;
            };
            if let Some((_, gone)) = self.entries.remove(i) {
                self.rows -= gone.rows.len();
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

    fn keep_prefix(&mut self, prefix: usize) -> BTreeMap<usize, Chunk> {
        let mut removed = BTreeMap::new();
        self.entries.retain(|(index, rows)| {
            if *index < prefix {
                return true;
            }
            self.rows -= rows.rows.len();
            removed.insert(*index, rows.clone());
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

#[derive(Clone, Copy, PartialEq, Eq)]
struct Width {
    cols: usize,
    native: bool,
    answer_band: bool,
}

impl From<Layout<'_>> for Width {
    fn from(layout: Layout<'_>) -> Self {
        Self {
            cols: layout.cols,
            native: layout.native,
            answer_band: layout.answer_band,
        }
    }
}

type Saved = ([u32; 2], Option<Box<light::Rows>>);

#[derive(Default)]
pub(super) struct Document {
    starts: Vec<usize>,
    measures: Vec<Measure>,
    pending: BTreeSet<usize>,
    cache: RefCell<Cache>,
    heavy: Option<worker::Job>,
    width: Option<Width>,
    previous_heights: Option<(Width, Vec<Saved>)>,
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

    fn chunk(&self, index: usize, range: Range<usize>, load: impl FnOnce() -> Rows) -> Chunk {
        let mut cache = self.cache.borrow_mut();
        let chunk = match cache.take(index) {
            Some(chunk) if chunk.covers(&range) => chunk,
            _ => self.band_slice(index, &range).unwrap_or_else(|| {
                let rows = self.measures[index]
                    .light
                    .as_ref()
                    .map_or_else(load, |light| Arc::new(light.unpack()));
                if rows.len() <= CACHE_ROWS || range.len() > CACHE_ROWS {
                    Chunk::full(rows)
                } else {
                    let start = range.start.saturating_sub(PAINT_MARGIN);
                    let end = range.end.saturating_add(PAINT_MARGIN).min(rows.len());
                    Chunk {
                        start,
                        rows: Arc::new(rows[start..end].to_vec()),
                    }
                }
            }),
        };
        if chunk.rows.len() <= CACHE_ROWS {
            cache.put(index, chunk.clone());
        }
        chunk
    }

    fn band_slice(&self, index: usize, range: &Range<usize>) -> Option<Chunk> {
        let measure = self.measures.get(index)?;
        if let Some(rows) = &measure.packed {
            let start = range.start.saturating_sub(PAINT_MARGIN);
            let end = range.end.saturating_add(PAINT_MARGIN).min(rows.len());
            return Some(Chunk {
                start,
                rows: Arc::new(rows.slice(start..end)),
            });
        }
        if range.len() > CACHE_ROWS {
            return None;
        }
        let search = measure.search.as_ref()?;
        let (start, rows) = measure
            .bands
            .iter()
            .find_map(|band| band.paint(range.clone(), PAINT_MARGIN, search))?;
        Some(Chunk {
            start,
            rows: Arc::new(rows),
        })
    }

    #[cfg(test)]
    pub fn search_bytes(&self) -> usize {
        self.measures
            .iter()
            .filter_map(|measure| measure.search.as_ref())
            .map(|search| {
                std::mem::size_of::<SearchRows>()
                    + search.text.capacity()
                    + search.ends.capacity() * std::mem::size_of::<usize>()
            })
            .sum()
    }

    pub fn get(&self, row: usize, bubbles: &[Bubble], layout: Layout<'_>) -> Option<RowAt> {
        if row >= self.len {
            return None;
        }
        let (index, relative) = self.bubble_at(row)?;
        let chunk = self.chunk(index, relative..relative + 1, || {
            layout.compute(&bubbles[index])
        });
        Some(chunk.at(relative))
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
                let chunk = (!clipped.is_empty()).then(|| {
                    let relative = clipped.start - span.start..clipped.end - span.start;
                    self.chunk(index, relative, || layout.compute(&bubbles[index]))
                });
                clipped.filter_map(move |row| Some((row, chunk.as_ref()?.at(row - span.start))))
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
                let search = measure.search().expect("packed search rows");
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
            let rows = self.measures[i].light.as_ref().map_or_else(
                || layout.compute(&bubbles[i]),
                |light| Arc::new(light.unpack()),
            );
            cache.insert(i, rows);
            if start.elapsed() >= std::time::Duration::from_millis(2) {
                break;
            }
        }
    }

    pub fn measuring(&self) -> bool {
        !self.pending.is_empty()
    }

    pub fn thumb_is_exact(&self, top: usize, height: usize, track: usize, following: bool) -> bool {
        if !self.measuring() {
            return true;
        }
        // Every bubble has a header and separator. Far from the opposite edge,
        // a known prefix/suffix pins the thumb to one cell even at this lower bound.
        let min_bottom = self.measures.len().saturating_mul(2).saturating_sub(height);
        let bottom = self.len.saturating_sub(height);
        if min_bottom == 0 || bottom == 0 {
            return false;
        }
        let top = top.min(bottom);
        if top == 0 || (top == bottom && following) {
            return true;
        }
        let (index, _) = self.bubble_at(top).expect("interior row");
        let span = track.saturating_sub(1);
        (self.pending.first().is_some_and(|&i| i > index) && top.saturating_mul(span) < min_bottom)
            || (self.pending.last().is_some_and(|&i| i < index)
                && (bottom - top).saturating_mul(span) < min_bottom)
    }

    pub fn reading_line(
        &self,
        index: usize,
        relative: usize,
        bubble: &Bubble,
        layout: Layout<'_>,
    ) -> Option<ReadingLine> {
        let measure = self.measures.get(index)?;
        let search = measure.search();
        let fresh = (search.is_none() && measure.exact).then(|| layout.compute(bubble));
        let context = std::array::from_fn(|i| {
            let row = relative.checked_add_signed(i as isize - 2)?;
            if let Some(rows) = search {
                Some(rows.row(row)?.trim().to_owned())
            } else {
                Some(fresh.as_ref()?.get(row)?.text().trim().to_owned())
            }
        });
        Some(ReadingLine { relative, context })
    }

    pub fn relocate(&self, index: usize, line: ReadingLine) -> Option<usize> {
        line.relocate(self.measures.get(index)?.search()?)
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
        if !self.measuring() {
            return;
        }
        if limit == usize::MAX {
            self.finish_measurements(bubbles, layout);
            return;
        }
        let pending = self.pending.len();
        if !self.take_heavy_measurement() {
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
            if !self.measures[next].searchable() && worker::heavy(&bubbles[next]) {
                self.heavy = worker::Job::start(next, &bubbles[next], layout);
                break;
            }
            self.measure(next, bubbles, layout);
            if start.elapsed() >= std::time::Duration::from_millis(2) {
                break;
            }
        }
        if self.pending.len() != pending {
            self.reindex(bubbles);
        }
    }

    fn take_heavy_measurement(&mut self) -> bool {
        use std::sync::mpsc::TryRecvError;
        if let Some(job) = &self.heavy {
            match job.result.try_recv() {
                Ok(size) => {
                    if self.pending.remove(&job.index) {
                        self.measures[job.index] = size;
                    }
                }
                Err(TryRecvError::Empty) if self.pending.contains(&job.index) => return false,
                Err(_) => (),
            }
            self.heavy = None;
        }
        true
    }

    fn measure(&mut self, index: usize, bubbles: &[Bubble], layout: Layout<'_>) -> usize {
        if self.pending.remove(&index) {
            let measure = &mut self.measures[index];
            if measure.searchable() {
                measure.adopt_search_height();
            } else {
                let (size, rows) = layout.measure(&bubbles[index]);
                *measure = size;
                if let Some(rows) = rows.filter(|rows| !rows.is_empty()) {
                    self.cache.get_mut().insert(index, Arc::new(rows));
                }
            }
        }
        self.measures[index].len(bubbles.get(index + 1))
    }

    pub fn pack_search(&mut self, bubbles: &[Bubble], layout: Layout<'_>) {
        self.pack(bubbles, layout, false);
    }

    fn pack(&mut self, bubbles: &[Bubble], layout: Layout<'_>, heights_only: bool) {
        // Search the same wrapped text as paint, including chrome, without
        // committing off-screen heights or retaining paint rows.
        let missing = |m: &Measure| !(m.searchable() || heights_only && m.exact);
        if !self.measures.iter().any(missing) {
            return;
        }
        let pack = |measures: &mut [Measure], offset| {
            for (i, measure) in measures.iter_mut().enumerate() {
                if missing(measure) {
                    let (size, _) = layout.measure(&bubbles[i + offset]);
                    measure.search = size.search;
                    measure.bands = size.bands;
                    measure.packed = size.packed;
                    measure.light = size.light;
                }
            }
        };
        let n = if heights_only {
            self.pending.len()
        } else {
            self.measures.len()
        };
        if n < 512 {
            pack(&mut self.measures, 0);
        } else {
            let mid = if heights_only {
                *self.pending.iter().nth(n / 2).unwrap()
            } else {
                n / 2
            };
            let (left, right) = self.measures.split_at_mut(mid);
            std::thread::scope(|scope| {
                scope.spawn(|| pack(left, 0));
                pack(right, mid);
            });
        }
    }

    fn finish_measurements(&mut self, bubbles: &[Bubble], layout: Layout<'_>) {
        if !self.measuring() {
            return;
        }
        self.heavy = None;
        self.pack(bubbles, layout, true);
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
        self.width = Some(layout.into());
        self.previous_heights = None;
        self.rebuild_rows(old, new, layout, estimate, Vec::new());
    }

    pub fn reflow(&mut self, bubbles: &[Bubble], layout: Layout<'_>, estimate: bool) {
        // Across a width-only change, bubble identity and disclosure are unchanged.
        // A rebuild for new content or folds clears the spare width.
        let width = Width::from(layout);
        let saved = self
            .previous_heights
            .take()
            .filter(|(old, _)| *old == width)
            .map(|(_, heights)| heights)
            .unwrap_or_default();
        self.previous_heights = self
            .width
            .replace(width)
            .filter(|old| *old != width)
            .map(|old| {
                (
                    old,
                    self.measures
                        .iter_mut()
                        .map(|size| (size.saved_height(), size.light.take()))
                        .collect(),
                )
            });
        self.rebuild_rows(&[], bubbles, layout, estimate, saved);
    }

    fn rebuild_rows(
        &mut self,
        old: &[Bubble],
        new: &[Bubble],
        layout: Layout<'_>,
        estimate: bool,
        heights: Vec<Saved>,
    ) {
        self.heavy = None;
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
        let mut heights = heights.into_iter().skip(prefix);
        for (index, bubble) in new.iter().enumerate().skip(prefix) {
            self.starts.push(self.len);
            let size = if let Some((at, previous, size)) = measures.remove(bubble.id.as_str())
                && previous == bubble
            {
                if let Some(chunk) = chunks.remove(&at) {
                    cache.put(index, chunk);
                }
                size
            } else if estimate {
                heights
                    .next()
                    .and_then(Measure::restore)
                    .unwrap_or_else(|| {
                        Measure::estimate(previous_sizes.get(index), bubble, layout.cols)
                    })
            } else {
                let (size, rows) = layout.measure(bubble);
                if let Some(rows) = rows.filter(|rows| !rows.is_empty()) {
                    cache.insert(index, Arc::new(rows));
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
    fn a_huge_visible_result_keeps_only_the_paint_window() {
        let mut document = Document::default();
        let mut bubble = Bubble::assistant("huge", "");
        bubble.iterations.push(serde_json::json!({
            "forms": [{"stdout": "tool result\n".repeat(100_000)}]
        }));
        let bubbles = [bubble];
        let mut folds = Disclosure::default();
        folds.set_all(true);
        let layout = Layout {
            cols: 80,
            folds: &folds,
            answer_band: false,
            native: false,
        };
        document.rebuild(&[], &bubbles, layout, false);
        assert!(document.len() >= 100_000);
        let exact = layout.rows(&bubbles[0]);
        for start in [0, 400, 50_000, exact.len() - 24] {
            let paint = || {
                document
                    .paint_window(start..start + 24, &bubbles, layout)
                    .map(|(_, row)| row)
                    .collect::<Vec<_>>()
            };
            let reconstructed = document.chunk(0, start..start + 24, || {
                panic!("relayout of the packed output")
            });
            for (i, row) in exact[start..start + 24].iter().enumerate() {
                let painted = reconstructed.at(start + i);
                assert_eq!(painted.runs, row.runs);
                assert_eq!(painted.fill, row.fill);
            }
            let first = paint();
            let hit_pass = paint();
            assert_eq!(first.len(), 24);
            assert_eq!(
                first.iter().map(|row| row.text()).collect::<Vec<_>>(),
                exact[start..start + 24]
                    .iter()
                    .map(Row::text)
                    .collect::<Vec<_>>()
            );
            assert!(Arc::ptr_eq(&first[0].0, &hit_pass[0].0));
            assert!(document.cache.borrow().rows <= 24 + 64);
        }
    }

    #[test]
    fn an_estimated_bottom_does_not_prove_a_parked_thumb_or_track() {
        let bubbles: Vec<_> = (0..100)
            .map(|i| Bubble::assistant(i.to_string(), ""))
            .collect();
        let folds = Disclosure::default();
        let layout = Layout {
            cols: 80,
            folds: &folds,
            answer_band: false,
            native: false,
        };
        let mut doc = Document::default();
        doc.rebuild(&[], &bubbles, layout, true);
        assert!(!doc.thumb_is_exact(0, 320, 321, false));
        let bottom = doc.len() - 24;
        assert!(!doc.thumb_is_exact(bottom, 24, 25, false));
        assert!(doc.thumb_is_exact(bottom, 24, 25, true));
    }

    #[test]
    fn reflow_reuses_heights_but_not_rows_at_a_previous_width() {
        let bubbles: Vec<_> = (0..70)
            .map(|i| Bubble::assistant(i.to_string(), "the long answer wraps ".repeat(4)))
            .collect();
        let folds = Disclosure::default();
        let mut wide = Layout {
            cols: 80,
            folds: &folds,
            answer_band: false,
            native: false,
        };
        let narrow = Layout { cols: 40, ..wide };
        let mut doc = Document::default();
        doc.rebuild(&[], &bubbles, wide, false);
        let length = doc.len();
        doc.reflow(&bubbles, narrow, true);
        doc.finish_measurements(&bubbles, narrow);
        assert!(doc.len() > length);
        doc.reflow(&bubbles, wide, true);
        assert_eq!(doc.len(), length);
        assert!(!doc.measuring());
        assert!(doc.measures.iter().all(|m| !m.searchable()));
        doc.pack_search(&bubbles, wide);
        assert_eq!(doc.search_rows(&bubbles).count(), length);

        let mut edited = bubbles.clone();
        edited[10].text.push_str("more text ".repeat(25).as_str());
        doc.rebuild(&bubbles, &edited, wide, false);
        doc.reflow(&edited, narrow, true);
        assert!(
            doc.measuring(),
            "content change must discard the previous width"
        );
        wide.answer_band = true;
        doc.reflow(&edited, wide, true);
        assert!(
            doc.measuring(),
            "an answer surface change must not reuse stale heights"
        );
    }

    #[test]
    fn warmup_accepts_a_large_measurement_only_for_the_original_layout() {
        let mut bubble = Bubble::assistant("large", "");
        bubble.iterations.push(serde_json::json!({"forms": [{"stdout": "long result line ".repeat(12) + &"\nresult".repeat(7_000)}]}));
        let bubbles = [bubble];
        let mut folds = Disclosure::default();
        folds.set_all(true);
        let mut layout = Layout {
            cols: 80,
            folds: &folds,
            answer_band: false,
            native: false,
        };
        let mut doc = Document::default();
        doc.rebuild(&[], &bubbles, layout, true);
        doc.warm(0, 1, &bubbles, layout);
        assert!(doc.heavy.is_some());
        assert!(doc.measuring());
        layout.cols = 40;
        doc.rebuild(&[], &bubbles, layout, true);
        assert!(doc.heavy.is_none());
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(30);
        while doc.measuring() {
            assert!(
                std::time::Instant::now() < deadline,
                "worker did not finish"
            );
            doc.warm(0, 1, &bubbles, layout);
            std::thread::sleep(std::time::Duration::from_millis(1));
        }
        assert_eq!(doc.len(), layout.rows(&bubbles[0]).len());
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
