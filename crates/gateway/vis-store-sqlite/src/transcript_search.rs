use crate::columns::{Cells, text};
use crate::sql::{CHAIN, ORDER, TURN_JOIN};
use crate::types::*;
use crate::{
    Result, SqliteStore, iterations::user_input, messages::STEP_INPUT, turns::read_council,
};
use memchr::memmem;
use rusqlite::Statement;
use serde::Deserialize;
use serde_json::Value;
use std::{borrow::Cow, ops::Range};
use vis_contract::foreign;
use vis_schema::FindRegex;

impl SqliteStore {
    pub fn transcript_search(
        &self,
        id: &str,
        query: &str,
        mode: FindMode,
        offset: usize,
        limit: usize,
    ) -> vis_store::Result<TranscriptSearch> {
        if query.trim().is_empty() {
            return Ok(TranscriptSearch::default());
        }
        let Some(mut page) = Page::new(query, mode, offset, limit) else {
            return Ok(TranscriptSearch::default());
        };
        self.read(|db| {
            let mut turns = db.prepare_cached(text!(
                CHAIN,
                " SELECT q.id,ts.id,q.request_kind,coalesce(m.display_content,m.content),ts.content_json
                 FROM chain c CROSS JOIN session_turn_soul q ON q.session_state_id=c.id ",
                TURN_JOIN,
                " LEFT JOIN session_message m ON m.turn_id=q.id AND m.position=1 ",
                ORDER
            ))?;
            let mut steps = db.prepare_cached(text!(
                "SELECT i.id,",
                STEP_INPUT,
                ",i.llm_assistant_prose FROM session_turn_iteration i
                 WHERE i.session_turn_state_id=?1 ORDER BY i.position"
            ))?;
            let mut turns = turns.query([id])?;
            let mut position = 0_u64;
            while let Some(row) = turns.next()? {
                let mut cells = Cells::new(row);
                let turn_id = cells.text()?.unwrap_or_default();
                let state = cells.text()?.unwrap_or_default();
                let target = Target { turn_id, position };
                read_request(db, &mut cells, target, &mut page)?;
                read_steps(&mut steps, state, target, &mut page)?;
                read_blocks(&mut cells, target, &mut page)?;
                cells.end();
                position = position.saturating_add(1);
            }
            Ok(page.finish())
        })
    }
}

fn read_request(
    db: &rusqlite::Connection,
    cells: &mut Cells<'_>,
    target: Target<'_>,
    page: &mut Page,
) -> Result<()> {
    let is_council = cells.text()? == Some("council");
    let request = cells.text()?;
    if is_council {
        return read_council_request(db, target, page);
    }
    if let Some(request) = request {
        page.add(target, SearchSide::Request, None, request);
    }
    Ok(())
}

fn read_council_request(
    db: &rusqlite::Connection,
    target: Target<'_>,
    page: &mut Page,
) -> Result<()> {
    let Some(council) = read_council(db, target.turn_id)? else {
        return Ok(());
    };
    if let Some(entries) = council.entries {
        // One text, so each match counts in the order the request shows them.
        let content = entries
            .iter()
            .map(|entry| entry.content.as_str())
            .collect::<Vec<_>>()
            .join("\n\n");
        page.add(target, SearchSide::Request, None, &content);
    } else {
        page.add(target, SearchSide::Request, None, &council.content);
    }
    Ok(())
}

fn read_blocks(cells: &mut Cells<'_>, target: Target<'_>, page: &mut Page) -> Result<()> {
    let Some(text) = cells.text()? else {
        return Ok(());
    };
    if let Ok(blocks) = serde_json::from_str::<Vec<SpokenBlock<'_>>>(text) {
        for block in blocks {
            read_block(&block, target, page);
        }
        return Ok(());
    }
    // An older gateway can have saved a row of another shape.
    let content = serde_json::from_str(text).map_err(|error| cells.refuse(error))?;
    if let Value::Array(blocks) = content {
        for block in &blocks {
            read_block(&foreign::view(block), target, page);
        }
    }
    Ok(())
}

/// Find reads what people read: the requests, the prose of each step and the answer.
/// Thinking, code, tool output and notices stay out.
fn read_steps(
    steps: &mut Statement<'_>,
    state: &str,
    target: Target<'_>,
    page: &mut Page,
) -> Result<()> {
    let mut steps = steps.query([state])?;
    while let Some(row) = steps.next()? {
        let mut cells = Cells::new(row);
        let part = cells.text()?;
        if let Some(inputs) = user_input(&mut cells)? {
            let requests = inputs
                .iter()
                .map(|input| {
                    input
                        .display_request
                        .as_ref()
                        .unwrap_or(&input.request)
                        .as_str()
                })
                .collect::<Vec<_>>();
            if !requests.is_empty() {
                page.add(target, SearchSide::Request, part, &requests.join("\n\n"));
            }
        }
        if let Some(text) = cells.text()? {
            page.add(target, SearchSide::Reply, part, text);
        }
        cells.end();
    }
    Ok(())
}

fn read_block(block: &SpokenBlock<'_>, target: Target<'_>, page: &mut Page) {
    let text = match block.kind.as_ref() {
        "prose" => &block.markdown,
        "speech" | "conversation" => &block.text,
        _ => return,
    };
    if let Some(text) = text {
        page.add(target, SearchSide::Reply, block.id.as_deref(), text);
    }
}

/// The fields of a content block that a search reads.
#[derive(Default, Deserialize)]
#[serde(default)]
struct SpokenBlock<'a> {
    #[serde(borrow, rename = "type", deserialize_with = "foreign::text")]
    kind: Cow<'a, str>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    id: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    markdown: Option<Cow<'a, str>>,
    #[serde(borrow, deserialize_with = "foreign::word")]
    text: Option<Cow<'a, str>>,
}

#[derive(Clone, Copy)]
struct Target<'a> {
    turn_id: &'a str,
    position: u64,
}

/// Folded text keeps the fast path of plain find. Matching case or a pattern reads the text as stored.
enum Matcher {
    Folded,
    Exact,
    Pattern(FindRegex),
}

struct Page {
    query: String,
    finder: memmem::Finder<'static>,
    matcher: Matcher,
    /// Reused buffer for lowercased ASCII text.
    folded: Vec<u8>,
    offset: usize,
    limit: usize,
    total: usize,
    hits: Vec<TranscriptSearchHit>,
}

impl Page {
    /// None when a regex find does not compile: like VS Code, it then finds nothing.
    fn new(query: &str, mode: FindMode, offset: usize, limit: usize) -> Option<Self> {
        let (query, matcher) = match mode {
            FindMode {
                regex: true,
                match_case,
            } => (
                query.to_owned(),
                Matcher::Pattern(FindRegex::new(query, match_case)?),
            ),
            FindMode {
                match_case: true, ..
            } => (query.to_owned(), Matcher::Exact),
            FindMode { .. } => (query.to_lowercase(), Matcher::Folded),
        };
        Some(Self {
            finder: memmem::Finder::new(query.as_bytes()).into_owned(),
            query,
            matcher,
            folded: Vec::new(),
            offset,
            limit,
            total: 0,
            hits: Vec::new(),
        })
    }

    /// One hit for each match, so the counter and Enter step through matches, not texts.
    fn add(&mut self, target: Target<'_>, side: SearchSide, part: Option<&str>, text: &str) {
        let ranges = match &self.matcher {
            Matcher::Folded => {
                let starts = self.find(text);
                let len = self.query.len();
                starts
                    .into_iter()
                    .map(|start| start..start.saturating_add(len))
                    .collect()
            }
            Matcher::Exact => self
                .finder
                .find_iter(text.as_bytes())
                .map(|start| start..start.saturating_add(self.query.len()))
                .collect(),
            Matcher::Pattern(regex) => regex.find_iter(text),
        };
        let mut folded = None;
        for (occurrence, range) in ranges.iter().enumerate() {
            let index = self.total;
            self.total = index.saturating_add(1);
            if index < self.offset || self.hits.len() >= self.limit {
                continue;
            }
            let (snippet, offsets) = if matches!(self.matcher, Matcher::Folded) {
                let folded = folded.get_or_insert_with(|| text.to_lowercase());
                excerpt(text, folded, range.start, &self.query)
            } else {
                excerpt_stored(text, &ranges, occurrence)
            };
            self.hits.push(TranscriptSearchHit {
                turn_id: target.turn_id.into(),
                turn_position: target.position,
                side,
                part: part.map(str::to_owned),
                occurrence: wide(occurrence),
                snippet,
                offsets,
            });
        }
    }

    /// Byte offsets of the matches in `text.to_lowercase()`, without overlaps. ASCII text
    /// lowercases byte for byte, so it is folded into a reused buffer instead of a new string.
    fn find(&mut self, text: &str) -> Vec<usize> {
        if text.is_ascii() {
            self.folded.clear();
            self.folded
                .extend(text.bytes().map(|byte| byte.to_ascii_lowercase()));
            self.finder.find_iter(&self.folded).collect()
        } else {
            self.finder
                .find_iter(text.to_lowercase().as_bytes())
                .collect()
        }
    }

    fn finish(self) -> TranscriptSearch {
        let end = self.offset.saturating_add(self.hits.len());
        TranscriptSearch {
            hits: self.hits,
            total: wide(self.total),
            next_offset: (end < self.total).then_some(wide(end)),
        }
    }
}

fn wide(count: usize) -> u64 {
    u64::try_from(count).unwrap_or(u64::MAX)
}

fn excerpt(text: &str, folded: &str, first: usize, query: &str) -> (String, Vec<SearchOffset>) {
    // Record boundaries in the original string, even when lowercasing expands a character.
    let mut boundaries = text
        .char_indices()
        .scan(0_usize, |offset, (byte, ch)| {
            let start = *offset;
            *offset = offset.saturating_add(ch.to_lowercase().map(char::len_utf8).sum::<usize>());
            Some((start, byte))
        })
        .collect::<Vec<_>>();
    boundaries.push((folded.len(), text.len()));
    let start = boundaries
        .partition_point(|(at, _)| *at <= first)
        .saturating_sub(1);
    let end = boundaries.partition_point(|(at, _)| *at < first.saturating_add(query.len()));
    let lo = start.saturating_sub(50);
    let hi = end
        .saturating_add(100)
        .min(boundaries.len().saturating_sub(1));
    let (fold_lo, raw_lo) = boundaries.get(lo).copied().unwrap_or_default();
    let (fold_hi, raw_hi) = boundaries.get(hi).copied().unwrap_or_default();
    let prefix = if raw_lo == 0 { "" } else { "…" };
    let suffix = if raw_hi == text.len() { "" } else { "…" };
    let utf16 = |at| {
        let before = text.get(raw_lo..at).unwrap_or_default();
        wide(before.encode_utf16().count()).saturating_add((!prefix.is_empty()).into())
    };
    let offsets = folded
        .get(fold_lo..fold_hi)
        .unwrap_or_default()
        .match_indices(query)
        .filter_map(|(at, _)| {
            let at = at.saturating_add(fold_lo);
            let left = boundaries
                .partition_point(|(i, _)| *i <= at)
                .saturating_sub(1);
            let right = boundaries.partition_point(|(i, _)| *i < at.saturating_add(query.len()));
            Some(SearchOffset {
                start: utf16(boundaries.get(left)?.1),
                end: utf16(boundaries.get(right)?.1),
            })
        })
        .collect();
    (
        format!(
            "{prefix}{}{suffix}",
            text.get(raw_lo..raw_hi).unwrap_or_default()
        ),
        offsets,
    )
}

/// The window around one match of the stored text, with each match inside it in UTF-16 units.
fn excerpt_stored(text: &str, ranges: &[Range<usize>], pick: usize) -> (String, Vec<SearchOffset>) {
    let Some(first) = ranges.get(pick) else {
        return (String::new(), Vec::new());
    };
    let before = text.get(..first.start).unwrap_or_default();
    let after = text.get(first.end..).unwrap_or_default();
    let lo = before.char_indices().rev().nth(49).map_or(0, |(at, _)| at);
    let hi = after
        .char_indices()
        .nth(100)
        .map_or(text.len(), |(at, _)| first.end.saturating_add(at));
    let prefix = if lo == 0 { "" } else { "…" };
    let suffix = if hi == text.len() { "" } else { "…" };
    let utf16 = |at| {
        let before = text.get(lo..at).unwrap_or_default();
        wide(before.encode_utf16().count()).saturating_add((!prefix.is_empty()).into())
    };
    let offsets = ranges
        .iter()
        .filter(|range| range.start >= lo && range.end <= hi)
        .map(|range| SearchOffset {
            start: utf16(range.start),
            end: utf16(range.end),
        })
        .collect();
    (
        format!("{prefix}{}{suffix}", text.get(lo..hi).unwrap_or_default()),
        offsets,
    )
}

#[cfg(test)]
mod tests {
    use super::Page;
    use vis_store::FindMode;

    #[test]
    fn find_matches_lowercased_text() {
        let texts = [
            "Plain ASCII Needle here",
            "no match at all",
            "İstanbul NEEDLE after a char that lowercases to two",
            "ÀÉÎ needle ünïcödé",
            "needle",
            "",
        ];
        for query in ["needle", "NeEdLe", "é", "i̇stan", "a", "  needle"] {
            let mut page = Page::new(query, FindMode::default(), 0, 10).unwrap();
            for text in texts {
                assert_eq!(
                    page.find(text).first().copied(),
                    text.to_lowercase().find(&query.to_lowercase()),
                    "{query:?} in {text:?}"
                );
            }
        }
    }
}
