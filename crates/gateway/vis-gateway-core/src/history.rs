//! Session history for `read_session`: an index whose long texts are handles,
//! a search over every text, and the text behind one handle.
//!
//! A handle is `{"$text": {"ref", "chars", "preview"}}`. The runtime reads its
//! text with `read_text`, part by part; the model only sees `await x.read()`.

use crate::{
    ApiError, Gateway,
    services::HistoryLog,
    store::{SessionFacts, TranscriptTurn},
};
use serde_json::{Value, json};
use std::{collections::BTreeMap, ops::Range};

/// Characters of a text that come with its handle.
pub const PREVIEW: usize = 160;
/// Characters of one search match.
const LINE: usize = 300;
/// The most turns that one search reads.
const SEARCH_TURNS: i64 = 10_000;
/// The most search matches in one reply.
const MATCHES: usize = 2_000;
/// The most JSON bytes of one text part.
pub const PART_BYTES: usize = 512 * 1024;
/// Turns loaded from the store at a time.
const LOAD: i64 = 32;

/// The turns and the search that one `read_session` call selects.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Query {
    pub turn: Option<i64>,
    pub from_turn: Option<i64>,
    pub to_turn: Option<i64>,
    pub search: Option<String>,
}

fn bad(message: impl Into<String>) -> ApiError {
    ApiError::new(400, "invalid-request", message)
}

/// The index, or the matches of `query.search`, of the session `target` names.
pub async fn read(
    g: &Gateway,
    actor: &str,
    target: Option<&str>,
    query: &Query,
) -> Result<Value, ApiError> {
    let sid = crate::agents::resolve(g, actor, target.unwrap_or(actor)).await?;
    let facts = session(g, &sid).await?;
    let turns = range(query, facts.turn_count)?;
    match query.search.as_deref() {
        Some(words) => search(g, &facts, turns, words).await,
        None => {
            let selected =
                query.turn.is_some() || query.from_turn.is_some() || query.to_turn.is_some();
            index(g, &facts, turns, selected).await
        }
    }
}

async fn session(g: &Gateway, sid: &str) -> Result<SessionFacts, ApiError> {
    crate::routes::sessions::lookup(g, sid)
        .await?
        .ok_or_else(|| ApiError::new(404, "not-found", format!("Session {sid} does not exist.")))
}

/// Selected turns as store offsets.
fn range(query: &Query, count: i64) -> Result<Range<i64>, ApiError> {
    let check = |turn: i64| {
        if (1..=count).contains(&turn) {
            Ok(turn)
        } else {
            Err(bad(format!(
                "Turn {turn} does not exist. This session has {count} turns."
            )))
        }
    };
    match (query.turn, query.from_turn, query.to_turn) {
        (Some(_), Some(_), _) | (Some(_), _, Some(_)) => {
            Err(bad("Pass turn, or from_turn and to_turn, not both."))
        }
        (Some(turn), None, None) => check(turn).map(|turn| turn - 1..turn),
        (None, from, to) => {
            let from = from.map_or(Ok(1), check)?;
            let to = to.map_or(Ok(count), check)?;
            if from > to {
                return Err(bad("from_turn must not be after to_turn."));
            }
            Ok(from - 1..to)
        }
    }
}

/// Turns read from the store at a time when only their summaries are needed.
const SUMMARIES: i64 = 500;
/// At most this many turns come with their iterations and blocks.
pub const DETAIL: i64 = 10;

/// The turns in `turns`, with their iterations and blocks when `steps` is set.
async fn load(
    g: &Gateway,
    sid: &str,
    turns: Range<i64>,
    steps: bool,
) -> Result<Vec<TranscriptTurn>, ApiError> {
    let page = if steps { LOAD } else { SUMMARIES };
    let mut rows = Vec::new();
    let mut at = turns.start;
    while at < turns.end {
        let size = (turns.end - at).min(page);
        let found = g
            .services()
            .store
            .history(sid.to_owned(), at, size, steps)
            .await?;
        if found.rows.is_empty() {
            break;
        }
        rows.extend(found.rows);
        at += size;
    }
    Ok(rows)
}

/// Where the text behind a handle lives, inside the session the reply names.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Address {
    /// `t:<turn>:<part>`: request, answer or error of a turn.
    Turn { turn: i64, part: String },
    /// `b:<turn>:<iteration>:<block>:<part>`: code, stdout or error of a block.
    Block {
        turn: i64,
        iteration: i64,
        block: i64,
        part: String,
    },
    /// `l:<name>`: a retained log file.
    Log { name: String },
}

impl Address {
    fn encode(&self) -> String {
        match self {
            Self::Turn { turn, part } => format!("t:{turn}:{part}"),
            Self::Block {
                turn,
                iteration,
                block,
                part,
            } => format!("b:{turn}:{iteration}:{block}:{part}"),
            Self::Log { name } => format!("l:{name}"),
        }
    }

    /// Read an address from a handle.
    ///
    /// # Errors
    /// The text is not an address this gateway made.
    pub fn decode(text: &str) -> Result<Self, ApiError> {
        let invalid = || bad("This text handle is not valid. Read the session again.");
        if let Some(name) = text.strip_prefix("l:") {
            return (!name.is_empty())
                .then(|| Self::Log {
                    name: name.to_owned(),
                })
                .ok_or_else(invalid);
        }
        let parts: Vec<&str> = text.split(':').collect();
        let number = |n: usize| {
            parts
                .get(n)
                .and_then(|p| p.parse::<i64>().ok())
                .filter(|n| *n > 0)
        };
        let part = |n: usize, allowed: &[&str]| {
            parts
                .get(n)
                .filter(|p| allowed.contains(p))
                .map(|p| (*p).to_owned())
        };
        let address = match (parts.first().copied(), parts.len()) {
            (Some("t"), 3) => Self::Turn {
                turn: number(1).ok_or_else(invalid)?,
                part: part(2, &["request", "answer", "error"]).ok_or_else(invalid)?,
            },
            (Some("b"), 5) => Self::Block {
                turn: number(1).ok_or_else(invalid)?,
                iteration: number(2).ok_or_else(invalid)?,
                block: number(3).ok_or_else(invalid)?,
                part: part(4, &["code", "stdout", "error"]).ok_or_else(invalid)?,
            },
            _ => return Err(invalid()),
        };
        Ok(address)
    }
}

/// A handle to `text`, which `address` reads in full. `chars` overrides the
/// length when the full text is longer than `text`, as a retained log is.
fn handle(address: &Address, text: &str, chars: Option<u64>) -> Value {
    let preview: String = text.chars().take(PREVIEW).collect();
    let chars = chars.unwrap_or_else(|| text.chars().count() as u64);
    json!({"$text": {"ref": address.encode(), "chars": chars, "preview": preview}})
}

fn status(value: &Value) -> &'static str {
    match value["status"].as_str() {
        Some("done" | "completed") => "done",
        Some("error" | "failed") => "error",
        Some("interrupted" | "cancelled") => "interrupted",
        _ => "running",
    }
}

fn answer(turn: &Value) -> String {
    turn["content"]
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(|block| {
            block["markdown"].as_str().or_else(|| {
                (block["type"] == "text")
                    .then(|| block["text"].as_str())
                    .flatten()
            })
        })
        .collect::<Vec<_>>()
        .join("\n")
}

fn request(turn: &Value) -> String {
    turn["request"]
        .as_str()
        .or_else(|| turn["user_request"].as_str())
        .or_else(|| turn["council"]["content"].as_str())
        .unwrap_or_default()
        .to_owned()
}

fn code(form: &Value) -> Option<&str> {
    form["src"].as_str().or_else(|| form["code"].as_str())
}

/// The message of an error value: a string, or its `message`.
fn error(value: &Value) -> Option<&str> {
    value["error"]
        .as_str()
        .or_else(|| value["error"]["message"].as_str())
}

fn count(row: &Value, key: &str) -> i64 {
    row[key].as_i64().unwrap_or_default()
}

fn usage(turn: &Value) -> Value {
    json!({"input_tokens": count(turn, "input_tokens"), "output_tokens": count(turn, "output_tokens"),
        "cache_read_tokens": count(turn, "input_cache_read_tokens"),
        "cost": turn["total_cost"].as_f64().unwrap_or_default()})
}

/// The usage of the turns in `rows`, added up.
fn total_usage(rows: &[TranscriptTurn]) -> Value {
    let sum = |key: &str| rows.iter().map(|row| count(&row.fields, key)).sum::<i64>();
    let cost: f64 = rows
        .iter()
        .map(|row| row.fields["total_cost"].as_f64().unwrap_or_default())
        .sum();
    json!({"input_tokens": sum("input_tokens"), "output_tokens": sum("output_tokens"),
        "cache_read_tokens": sum("input_cache_read_tokens"), "cost": cost})
}

fn model(iteration: &Value) -> Option<String> {
    let actual = &iteration["llm_actual"];
    match (actual["provider"].as_str(), actual["model"].as_str()) {
        (Some(provider), Some(model)) => Some(format!("{provider}/{model}")),
        (None, Some(model)) => Some(model.to_owned()),
        _ => iteration["model"].as_str().map(str::to_owned),
    }
}

/// The routing failures, runtime output and shell logs of the turns in `rows`, by turn id.
async fn logs(
    g: &Gateway,
    sid: &str,
    rows: &[TranscriptTurn],
) -> BTreeMap<String, Vec<HistoryLog>> {
    let ids = rows.iter().map(|row| row.id.clone()).collect();
    let mut by_turn = BTreeMap::<String, Vec<HistoryLog>>::new();
    // A gateway without log files still reads its history.
    for log in g
        .services()
        .sessions
        .history_logs(sid.to_owned(), ids)
        .await
        .unwrap_or_default()
    {
        by_turn.entry(log.turn_id.clone()).or_default().push(log);
    }
    by_turn
}

/// A process a block started: its alias, how it ended and its output.
fn shell_row(log: &HistoryLog) -> Value {
    let address = Address::Log {
        name: log.name.clone(),
    };
    json!({"name": log.label, "state": log.facts["state"], "exit": log.facts["exit"],
        "output": handle(&address, &log.preview, Some(log.chars))})
}

fn iteration_row(turn: i64, it: &Value, logs: &[HistoryLog]) -> Value {
    let step = it["position"].as_i64().unwrap_or_default();
    let iteration_id = it["id"].as_str().unwrap_or_default();
    let mine: Vec<&HistoryLog> = logs
        .iter()
        .filter(|log| match log.kind.as_str() {
            "routing" => log.iteration_id.as_deref() == Some(iteration_id),
            _ => log.step == Some(step),
        })
        .collect();
    let blocks: Vec<Value> = it["forms"]
        .as_array()
        .into_iter()
        .flatten()
        .enumerate()
        .map(|(index, form)| {
            let block = index as i64 + 1;
            let at = |part: &str| Address::Block {
                turn,
                iteration: step,
                block,
                part: part.to_owned(),
            };
            // A clipped stdout reads its whole text from the retained log.
            let full = mine
                .iter()
                .find(|log| log.kind == "runtime" && log.block == Some(block));
            let stdout = form["stdout"].as_str().map(|text| match full {
                Some(log) => handle(
                    &Address::Log {
                        name: log.name.clone(),
                    },
                    text,
                    Some(log.chars),
                ),
                None => handle(&at("stdout"), text, None),
            });
            let shells: Vec<Value> = mine
                .iter()
                .filter(|log| log.kind == "shell" && log.block == Some(block))
                .map(|log| shell_row(log))
                .collect();
            json!({"position": block, "duration_ms": form["duration_ms"],
                "code": handle(&at("code"), code(form).unwrap_or_default(), None),
                "stdout": stdout,
                "error": error(form).map(|text| handle(&at("error"), text, None)),
                "shells": shells})
        })
        .collect();
    json!({"position": step, "status": status(it), "model": model(it),
        "duration_ms": it["duration_ms"], "blocks": blocks,
        "routing": mine.iter().filter(|log| log.kind == "routing")
            .map(|log| log.facts.clone()).collect::<Vec<_>>()})
}

/// One turn. With `logs`, its iterations and blocks come too.
fn turn_row(row: &TranscriptTurn, logs: Option<&[HistoryLog]>) -> Value {
    let x = &row.fields;
    let position = x["position"].as_i64().unwrap_or_default();
    let at = |part: &str| Address::Turn {
        turn: position,
        part: part.to_owned(),
    };
    let saved = answer(x);
    let mut turn = json!({"position": position, "status": status(x),
        "duration_ms": x["duration_ms"], "usage": usage(x),
        "iteration_count": count(x, "iteration_count"), "block_count": count(x, "block_count"),
        "failed_block_count": count(x, "failed_block_count"),
        "request": handle(&at("request"), &request(x), None),
        "answer": (!saved.trim().is_empty()).then(|| handle(&at("answer"), &saved, None)),
        "error": error(x).map(|text| handle(&at("error"), text, None))});
    if let Some(logs) = logs {
        turn["iterations"] = row
            .iterations
            .iter()
            .map(|it| iteration_row(position, it, logs))
            .collect();
    }
    if x["request_kind"] == "council" {
        turn["author"] = x["council"]["author"].clone();
    }
    turn
}

/// The session and its turns in `turns`. A selected range of at most `DETAIL`
/// turns comes with iterations and blocks; the whole session lists turns only.
async fn index(
    g: &Gateway,
    facts: &SessionFacts,
    turns: Range<i64>,
    selected: bool,
) -> Result<Value, ApiError> {
    let s = &facts.session;
    // Every turn's summary is small, and their usage adds up to the session's.
    let all = load(g, &s.id, 0..facts.turn_count, false).await?;
    let usage = total_usage(&all);
    let rows: Vec<Value> = if selected && turns.end - turns.start <= DETAIL {
        let detail = load(g, &s.id, turns, true).await?;
        let logs = logs(g, &s.id, &detail).await;
        let none = Vec::new();
        detail
            .iter()
            .map(|row| turn_row(row, Some(logs.get(&row.id).unwrap_or(&none))))
            .collect()
    } else {
        all.iter()
            .filter(|row| {
                let at = row.fields["position"].as_i64().unwrap_or_default() - 1;
                turns.contains(&at)
            })
            .map(|row| turn_row(row, None))
            .collect()
    };
    Ok(
        json!({"session": {"id": s.id, "title": s.title, "channel": s.channel, "model": s.model,
        "created_at": s.created_at, "turn_count": facts.turn_count, "usage": usage},
        "turns": rows}),
    )
}

struct Search {
    words: Vec<String>,
    score: usize,
    count: usize,
    rows: Vec<Value>,
}

impl Search {
    fn new(query: &str) -> Self {
        let mut words = Vec::new();
        for word in query.to_lowercase().split_whitespace() {
            if !words.iter().any(|w| w == word) && words.len() < 8 {
                words.push(word.to_owned());
            }
        }
        Self {
            words,
            score: 0,
            count: 0,
            rows: Vec::new(),
        }
    }

    fn text(&mut self, place: Value, address: &Address, text: &str) {
        let mut source = None;
        for (number, line) in text.lines().enumerate() {
            let mut rest = line;
            while !rest.is_empty() {
                let cut = rest.char_indices().nth(LINE).map_or(rest.len(), |(i, _)| i);
                let (piece, tail) = rest.split_at(cut);
                rest = tail;
                let low = piece.to_lowercase();
                let score = self
                    .words
                    .iter()
                    .filter(|w| low.contains(w.as_str()))
                    .count();
                if score == 0 || score < self.score {
                    continue;
                }
                if score > self.score {
                    self.score = score;
                    self.count = 0;
                    self.rows.clear();
                }
                self.count += 1;
                if self.rows.len() < MATCHES {
                    let source = source
                        .get_or_insert_with(|| handle(address, text, None))
                        .clone();
                    let mut row = place.clone();
                    row["line"] = json!(number + 1);
                    row["text"] = json!(piece.trim());
                    row["source"] = source;
                    self.rows.push(row);
                }
            }
        }
    }
}

async fn search(
    g: &Gateway,
    facts: &SessionFacts,
    turns: Range<i64>,
    query: &str,
) -> Result<Value, ApiError> {
    if !query.chars().any(char::is_alphanumeric) {
        return Err(bad("search must have at least one word."));
    }
    if turns.end - turns.start > SEARCH_TURNS {
        return Err(bad(
            "Pass from_turn and to_turn to search a session this large.",
        ));
    }
    let sid = &facts.session.id;
    let mut hits = Search::new(query);
    let scanned = turns.end - turns.start;
    let mut at = turns.start;
    while at < turns.end {
        let end = (at + LOAD).min(turns.end);
        for row in load(g, sid, at..end, true).await? {
            let turn = row.fields["position"].as_i64().unwrap_or_default();
            for (part, text) in [
                ("request", request(&row.fields)),
                ("answer", answer(&row.fields)),
                ("error", error(&row.fields).unwrap_or_default().to_owned()),
            ] {
                let address = Address::Turn {
                    turn,
                    part: part.to_owned(),
                };
                hits.text(json!({"turn": turn, "part": part}), &address, &text);
            }
            for it in &row.iterations {
                let iteration = it["position"].as_i64().unwrap_or_default();
                for (index, form) in it["forms"].as_array().into_iter().flatten().enumerate() {
                    let block = index as i64 + 1;
                    for (part, text) in [
                        ("code", code(form)),
                        ("stdout", form["stdout"].as_str()),
                        ("error", error(form)),
                    ] {
                        let Some(text) = text else { continue };
                        let address = Address::Block {
                            turn,
                            iteration,
                            block,
                            part: part.to_owned(),
                        };
                        let place = json!({"turn": turn, "iteration": iteration, "block": block, "part": part});
                        hits.text(place, &address, text);
                    }
                }
            }
        }
        at = end;
    }
    Ok(
        json!({"session_id": sid, "words": hits.words, "matched_words": hits.score,
        "turns_scanned": scanned, "count": hits.count, "matches": hits.rows}),
    )
}

/// One part of the text behind `reference` in the session `target` names, from
/// character `from`. `next` names the character where the following part
/// starts, or is null at the end.
///
/// # Errors
/// The handle is not valid, or its text is gone.
pub async fn read_text(
    g: &Gateway,
    actor: &str,
    target: &str,
    reference: &str,
    from: usize,
) -> Result<Value, ApiError> {
    let address = Address::decode(reference)?;
    // Reading a handle takes the same access as read().
    let sid = crate::agents::resolve(g, actor, target).await?;
    let facts = session(g, &sid).await?;
    let gone = || ApiError::new(404, "not-found", "This text is no longer kept.");
    let turn_of = |turn: i64| {
        if (1..=facts.turn_count).contains(&turn) {
            Ok(turn - 1..turn)
        } else {
            Err(bad(format!(
                "Turn {turn} does not exist. This session has {} turns.",
                facts.turn_count
            )))
        }
    };
    let text = match &address {
        Address::Turn { turn, part } => {
            let row = load(g, &sid, turn_of(*turn)?, false)
                .await?
                .pop()
                .ok_or_else(gone)?;
            match part.as_str() {
                "answer" => answer(&row.fields),
                "error" => error(&row.fields).unwrap_or_default().to_owned(),
                _ => request(&row.fields),
            }
        }
        Address::Block {
            turn,
            iteration,
            block,
            part,
        } => {
            let row = load(g, &sid, turn_of(*turn)?, true)
                .await?
                .pop()
                .ok_or_else(gone)?;
            let form = row
                .iterations
                .iter()
                .find(|it| it["position"].as_i64() == Some(*iteration))
                .and_then(|it| it["forms"].get(usize::try_from(block - 1).ok()?))
                .ok_or_else(gone)?;
            match part.as_str() {
                "code" => code(form),
                "stdout" => form["stdout"].as_str(),
                _ => error(form),
            }
            .unwrap_or_default()
            .to_owned()
        }
        Address::Log { name } => g
            .services()
            .sessions
            .history_log_text(sid.clone(), name.clone())
            .await?
            .ok_or_else(gone)?,
    };
    Ok(part(&text, from))
}

/// The characters of `text` from `from` whose JSON fits `PART_BYTES`.
pub fn part(text: &str, from: usize) -> Value {
    let start = text.char_indices().nth(from).map_or(text.len(), |(i, _)| i);
    let rest = &text[start..];
    let mut bytes = 0;
    let mut end = rest.len();
    let mut count = 0;
    for (i, c) in rest.char_indices() {
        bytes += match c {
            '"' | '\\' => 2,
            c if (c as u32) < 0x20 => 6,
            c => c.len_utf8(),
        };
        if bytes > PART_BYTES {
            end = i;
            break;
        }
        count += 1;
    }
    let next = (end < rest.len()).then_some(from + count);
    json!({"text": &rest[..end], "next": next})
}

#[cfg(test)]
mod tests {
    use super::*;

    fn query(turn: Option<i64>, from: Option<i64>, to: Option<i64>) -> Query {
        Query {
            turn,
            from_turn: from,
            to_turn: to,
            search: None,
        }
    }

    #[test]
    fn ranges_select_turns_and_name_the_count() {
        assert_eq!(range(&query(None, None, None), 7).unwrap(), 0..7);
        assert_eq!(range(&query(Some(3), None, None), 7).unwrap(), 2..3);
        assert_eq!(range(&query(None, Some(2), Some(4)), 7).unwrap(), 1..4);
        assert_eq!(range(&query(None, Some(5), None), 7).unwrap(), 4..7);
        let out = range(&query(Some(9), None, None), 7).unwrap_err();
        assert!(out.envelope().to_string().contains("has 7 turns"));
        assert!(range(&query(Some(1), Some(1), None), 7).is_err());
        assert!(range(&query(None, Some(4), Some(2)), 7).is_err());
    }

    #[test]
    fn parts_join_to_the_whole_text_across_multibyte_characters() {
        let text = format!(
            "{}\"🪵\n{}",
            "a".repeat(PART_BYTES - 1),
            "ż".repeat(PART_BYTES)
        );
        let mut read = String::new();
        let mut from = 0;
        loop {
            let piece = part(&text, from);
            assert!(piece.to_string().len() <= PART_BYTES + 64);
            read.push_str(piece["text"].as_str().unwrap());
            match piece["next"].as_u64() {
                Some(next) => from = usize::try_from(next).unwrap(),
                None => break,
            }
        }
        assert_eq!(read, text);
    }

    #[test]
    fn addresses_round_trip_and_refuse_other_text() {
        let address = Address::Block {
            turn: 2,
            iteration: 3,
            block: 1,
            part: "stdout".into(),
        };
        assert_eq!(address.encode(), "b:2:3:1:stdout");
        assert_eq!(Address::decode("b:2:3:1:stdout").unwrap(), address);
        let turn = Address::Turn {
            turn: 4,
            part: "error".into(),
        };
        assert_eq!(Address::decode(&turn.encode()).unwrap(), turn);
        let log = Address::Log {
            name: "tool-output/a:b.log".into(),
        };
        assert_eq!(Address::decode(&log.encode()).unwrap(), log);
        for wrong in [
            "b:2:3:1:secret",
            "b:0:1:1:code",
            "t:1:code",
            "l:",
            "/etc/passwd",
            "b:2:3:stdout",
        ] {
            assert!(Address::decode(wrong).is_err(), "{wrong}");
        }
    }

    #[test]
    fn short_texts_are_whole_in_the_preview() {
        let address = Address::Log { name: "n".into() };
        let short = handle(&address, "héllo", None);
        assert_eq!(short["$text"]["chars"], 5);
        assert_eq!(short["$text"]["preview"], "héllo");
        let long = handle(&address, &"x".repeat(500), None);
        assert_eq!(long["$text"]["preview"].as_str().unwrap().len(), PREVIEW);
    }
}
