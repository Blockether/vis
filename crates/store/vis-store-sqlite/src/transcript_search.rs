use crate::sql::{CHAIN, ORDER, TURN_JOIN};
use crate::types::*;
use crate::{Result, SqliteStore, blob_text, json_col, packed_json, turns::read_council};
use memchr::memmem;
use rusqlite::{Row, Statement};
use serde_json::Value;

impl SqliteStore {
    pub fn transcript_search(
        &self,
        id: &str,
        query: &str,
        offset: usize,
        limit: usize,
    ) -> vis_store::Result<TranscriptSearchPage> {
        if query.trim().is_empty() {
            return Ok(TranscriptSearchPage::default());
        }
        self.read(|db| {
            let mut turns = db.prepare_cached(&format!(
                "{CHAIN} SELECT q.id,ts.id,q.request_kind,q.display_request,q.user_request,ts.content_json
                 FROM chain c CROSS JOIN session_turn_soul q ON q.session_state_id=c.id {TURN_JOIN} {ORDER}"
            ))?;
            let mut steps = db.prepare_cached(
                "SELECT id,llm_thinking,llm_assistant_prose,code,tool_calls,user_input
                 FROM session_turn_iteration WHERE session_turn_state_id=?1 ORDER BY position",
            )?;
            let mut turns = turns.query([id])?;
            let mut page = Page::new(query, offset, limit);
            let mut position = 0_usize;
            while let Some(row) = turns.next()? {
                let turn_id: String = row.get(0)?;
                let state: String = row.get(1)?;
                let target = Target { turn_id: &turn_id, position };
                read_request(db, row, target, &mut page)?;
                read_steps(&mut steps, &state, target, &mut page)?;
                read_blocks(row, target, &mut page)?;
                position = position.saturating_add(1);
            }
            Ok(page.finish())
        })
    }
}

fn read_request(
    db: &rusqlite::Connection,
    row: &Row<'_>,
    target: Target<'_>,
    page: &mut Page,
) -> Result<()> {
    if row.get::<_, String>(2)? == "council" {
        return read_council_request(db, target, page);
    }
    let display = blob_text(row, "display_request")?;
    let request = match display {
        Some(_) => display,
        None => blob_text(row, "user_request")?,
    };
    if let Some(request) = request {
        page.add(target, SearchSide::Request, None, &request);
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
        for entry in entries {
            page.add(target, SearchSide::Request, None, &entry.content);
        }
    } else {
        page.add(target, SearchSide::Request, None, &council.content);
    }
    Ok(())
}

fn read_blocks(row: &Row<'_>, target: Target<'_>, page: &mut Page) -> Result<()> {
    if let Some(Value::Array(blocks)) = json_col(row, "content_json")? {
        for block in blocks {
            read_block(&block, target, page);
        }
    }
    Ok(())
}

fn read_steps(
    steps: &mut Statement<'_>,
    state: &str,
    target: Target<'_>,
    page: &mut Page,
) -> Result<()> {
    let mut steps = steps.query([state])?;
    while let Some(row) = steps.next()? {
        let step: String = row.get(0)?;
        let part = Some(step.as_str());
        if let Some(Value::Array(inputs)) = json_col(row, "user_input")? {
            for text in inputs
                .iter()
                .filter_map(|input| first_text(input, &["display_request", "request"]))
            {
                page.add(target, SearchSide::Request, part, text);
            }
        }
        for (field, side) in [
            ("llm_thinking", SearchSide::Thinking),
            ("llm_assistant_prose", SearchSide::Reply),
        ] {
            if let Some(text) = blob_text(row, field)? {
                page.add(target, side, part, &text);
            }
        }
        read_forms(row, target, page, part)?;
    }
    Ok(())
}

fn read_forms(
    row: &Row<'_>,
    target: Target<'_>,
    page: &mut Page,
    part: Option<&str>,
) -> Result<()> {
    let code = blob_text(row, "code")?.unwrap_or_default();
    if let Some(Value::Array(forms)) = packed_json::json(row, "tool_calls")? {
        for form in &forms {
            if form["silent"].as_bool() == Some(true) {
                continue;
            }
            if let Some(source) = first_text(form, &["display_code", "code", "source", "src"])
                .or((forms.len() == 1).then_some(code.as_str()))
            {
                page.add(target, SearchSide::Reply, part, source);
            }
            for key in ["comment", "stdout", "error"] {
                page.value(target, SearchSide::Reply, part, &form[key]);
            }
        }
    } else {
        page.add(target, SearchSide::Reply, part, &code);
    }
    Ok(())
}

fn first_text<'a>(value: &'a Value, keys: &[&str]) -> Option<&'a str> {
    keys.iter().find_map(|key| value[key].as_str())
}

fn read_block(block: &Value, target: Target<'_>, page: &mut Page) {
    let (side, fields): (_, &[_]) = match block["type"].as_str() {
        Some("prose" | "visual") => (SearchSide::Reply, &["markdown"]),
        Some("speech" | "conversation" | "code") => (SearchSide::Reply, &["text"]),
        Some("reasoning") => (SearchSide::Thinking, &["text"]),
        Some("tool") => (SearchSide::Reply, &["tool", "status", "output", "error"]),
        Some("notice") => (SearchSide::Reply, &["message"]),
        Some("error") => (
            SearchSide::Reply,
            &["title", "explanation", "next_step", "body", "message"],
        ),
        Some("attachment") => (SearchSide::Reply, &["name", "media_type"]),
        _ => return,
    };
    for key in fields {
        page.value(target, side, block["id"].as_str(), &block[key]);
    }
}

#[derive(Clone, Copy)]
struct Target<'a> {
    turn_id: &'a str,
    position: usize,
}

struct Page {
    query: String,
    finder: memmem::Finder<'static>,
    /// Reused buffer for lowercased ASCII text.
    folded: Vec<u8>,
    offset: usize,
    limit: usize,
    answer: TranscriptSearchPage,
}

impl Page {
    fn new(query: &str, offset: usize, limit: usize) -> Self {
        let query = query.to_lowercase();
        Self {
            finder: memmem::Finder::new(query.as_bytes()).into_owned(),
            query,
            folded: Vec::new(),
            offset,
            limit,
            answer: TranscriptSearchPage::default(),
        }
    }

    fn value(&mut self, target: Target<'_>, side: SearchSide, part: Option<&str>, value: &Value) {
        match value {
            Value::Null => (),
            Value::String(text) => self.add(target, side, part, text),
            Value::Bool(_) | Value::Number(_) | Value::Array(_) | Value::Object(_) => self.add(
                target,
                side,
                part,
                &serde_json::to_string_pretty(value).unwrap_or_default(),
            ),
        }
    }

    fn add(&mut self, target: Target<'_>, side: SearchSide, part: Option<&str>, text: &str) {
        let Some(first) = self.find(text) else {
            return;
        };
        let index = self.answer.total;
        self.answer.total = index.saturating_add(1);
        if index < self.offset || self.answer.hits.len() >= self.limit {
            return;
        }
        let folded = text.to_lowercase();
        let (snippet, offsets) = excerpt(text, &folded, first, &self.query);
        self.answer.hits.push(TranscriptSearchHit {
            turn_id: target.turn_id.into(),
            turn_position: target.position,
            side,
            part: part.map(str::to_owned),
            snippet,
            offsets,
        });
    }

    /// Byte offset of the first match in `text.to_lowercase()`. ASCII text lowercases
    /// byte for byte, so it is folded into a reused buffer instead of a new string.
    fn find(&mut self, text: &str) -> Option<usize> {
        if text.is_ascii() {
            self.folded.clear();
            self.folded
                .extend(text.bytes().map(|byte| byte.to_ascii_lowercase()));
            self.finder.find(&self.folded)
        } else {
            self.finder.find(text.to_lowercase().as_bytes())
        }
    }

    fn finish(mut self) -> TranscriptSearchPage {
        let end = self.offset.saturating_add(self.answer.hits.len());
        self.answer.next_offset = (end < self.answer.total).then_some(end);
        self.answer
    }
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
        text.get(raw_lo..at)
            .unwrap_or_default()
            .encode_utf16()
            .count()
            .saturating_add(prefix.len().min(1))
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

#[cfg(test)]
mod tests {
    use super::Page;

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
            let mut page = Page::new(query, 0, 10);
            for text in texts {
                assert_eq!(
                    page.find(text),
                    text.to_lowercase().find(&query.to_lowercase()),
                    "{query:?} in {text:?}"
                );
            }
        }
    }
}
