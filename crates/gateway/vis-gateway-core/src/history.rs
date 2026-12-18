//! Session history for `read_session`: an index whose long texts are handles,
//! a search over every text, and the text behind one handle.
//!
//! A handle is `{"$text": {"ref", "chars", "preview"}}`. The runtime reads its
//! text with `read_text`, part by part; the model only sees `await x.read()`.

use crate::{
    ApiError, Gateway,
    services::HistoryLog,
    store::{SessionFacts, TranscriptAttachments, TranscriptQuery, TranscriptTurn},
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
        None => index(g, &facts, turns).await,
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

async fn load(g: &Gateway, sid: &str, turns: Range<i64>) -> Result<Vec<TranscriptTurn>, ApiError> {
    let mut rows = Vec::new();
    let mut at = turns.start;
    while at < turns.end {
        let size = (turns.end - at).min(LOAD);
        let page = g
            .services()
            .store
            .transcript(
                sid.to_owned(),
                TranscriptQuery {
                    offset: Some(at),
                    limit: Some(size),
                    attachments: TranscriptAttachments::Descriptors,
                },
            )
            .await?;
        if page.rows.is_empty() {
            break;
        }
        rows.extend(page.rows);
        at += size;
    }
    Ok(rows)
}

/// Where the text behind a handle lives.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Address {
    Turn {
        sid: String,
        turn: i64,
        id: String,
        part: String,
    },
    Block {
        sid: String,
        turn: i64,
        id: String,
        iteration: i64,
        block: i64,
        part: String,
    },
    Log {
        sid: String,
        name: String,
    },
}

impl Address {
    fn encode(&self) -> String {
        let value = match self {
            Self::Turn {
                sid,
                turn,
                id,
                part,
            } => json!(["turn", sid, turn, id, part]),
            Self::Block {
                sid,
                turn,
                id,
                iteration,
                block,
                part,
            } => {
                json!(["block", sid, turn, id, iteration, block, part])
            }
            Self::Log { sid, name } => json!(["log", sid, name]),
        };
        value.to_string()
    }

    /// Read an address from a handle.
    ///
    /// # Errors
    /// The text is not an address this gateway made.
    pub fn decode(text: &str) -> Result<Self, ApiError> {
        let invalid = || bad("This text handle is not valid. Read the session again.");
        let value: Value = serde_json::from_str(text).map_err(|_| invalid())?;
        let item = |n: usize| value.get(n).and_then(Value::as_str).map(str::to_owned);
        let number = |n: usize| value.get(n).and_then(Value::as_i64);
        let address = match value.get(0).and_then(Value::as_str) {
            Some("turn") => Self::Turn {
                sid: item(1).ok_or_else(invalid)?,
                turn: number(2).ok_or_else(invalid)?,
                id: item(3).ok_or_else(invalid)?,
                part: item(4)
                    .filter(|p| ["request", "answer"].contains(&p.as_str()))
                    .ok_or_else(invalid)?,
            },
            Some("block") => Self::Block {
                sid: item(1).ok_or_else(invalid)?,
                turn: number(2).ok_or_else(invalid)?,
                id: item(3).ok_or_else(invalid)?,
                iteration: number(4).ok_or_else(invalid)?,
                block: number(5).ok_or_else(invalid)?,
                part: item(6)
                    .filter(|p| ["code", "stdout", "error"].contains(&p.as_str()))
                    .ok_or_else(invalid)?,
            },
            Some("log") => Self::Log {
                sid: item(1).ok_or_else(invalid)?,
                name: item(2).ok_or_else(invalid)?,
            },
            _ => return Err(invalid()),
        };
        Ok(address)
    }

    pub fn sid(&self) -> &str {
        match self {
            Self::Turn { sid, .. } | Self::Block { sid, .. } | Self::Log { sid, .. } => sid,
        }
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

fn error(form: &Value) -> Option<&str> {
    form["error"]
        .as_str()
        .or_else(|| form["error"]["message"].as_str())
}

fn usage(turn: &Value) -> Value {
    let count = |key: &str| turn[key].as_i64().unwrap_or_default();
    json!({"input_tokens": count("input_tokens"), "output_tokens": count("output_tokens"),
        "cache_read_tokens": count("input_cache_read_tokens"),
        "cost": turn["total_cost"].as_f64().unwrap_or_default()})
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
fn shell_row(sid: &str, log: &HistoryLog) -> Value {
    let address = Address::Log {
        sid: sid.to_owned(),
        name: log.name.clone(),
    };
    json!({"name": log.label, "state": log.facts["state"], "exit": log.facts["exit"],
        "output": handle(&address, &log.preview, Some(log.chars))})
}

fn turn_row(sid: &str, row: &TranscriptTurn, logs: &[HistoryLog]) -> Value {
    let x = &row.fields;
    let position = x["position"].as_i64().unwrap_or_default();
    let at = |part: &str| Address::Turn {
        sid: sid.to_owned(),
        turn: position,
        id: row.id.clone(),
        part: part.to_owned(),
    };
    let saved = answer(x);
    let iterations: Vec<Value> = row
        .iterations
        .iter()
        .map(|it| {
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
                        sid: sid.to_owned(),
                        turn: position,
                        id: row.id.clone(),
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
                                sid: sid.to_owned(),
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
                        .map(|log| shell_row(sid, log))
                        .collect();
                    json!({"position": block, "id": form["svar_tool_call_id"],
                        "duration_ms": form["duration_ms"],
                        "code": handle(&at("code"), code(form).unwrap_or_default(), None),
                        "stdout": stdout,
                        "error": error(form).map(|text| handle(&at("error"), text, None)),
                        "shells": shells})
                })
                .collect();
            json!({"position": step, "id": it["id"], "status": status(it), "model": model(it),
                "duration_ms": it["duration_ms"], "blocks": blocks,
                "routing": mine.iter().filter(|log| log.kind == "routing")
                    .map(|log| log.facts.clone()).collect::<Vec<_>>()})
        })
        .collect();
    let mut turn = json!({"position": position, "id": row.id, "status": status(x),
        "duration_ms": x["duration_ms"], "usage": usage(x),
        "request": handle(&at("request"), &request(x), None),
        "answer": (!saved.trim().is_empty()).then(|| handle(&at("answer"), &saved, None)),
        "iterations": iterations});
    if x["request_kind"] == "council" {
        turn["author"] = x["council"]["author"].clone();
    }
    turn
}

async fn index(g: &Gateway, facts: &SessionFacts, turns: Range<i64>) -> Result<Value, ApiError> {
    let s = &facts.session;
    let rows = load(g, &s.id, turns).await?;
    let logs = logs(g, &s.id, &rows).await;
    let usage = g
        .services()
        .store
        .session_usage(s.id.clone())
        .await?
        .map_or(Value::Null, |usage| {
            let count = |key: &str| usage[key].as_i64().unwrap_or_default();
            json!({"input_tokens": count("input_tokens"), "output_tokens": count("output_tokens"),
                "cache_read_tokens": count("input_cache_read_tokens"),
                "cost": usage["total_cost"].as_f64().unwrap_or_default()})
        });
    let none = Vec::new();
    Ok(
        json!({"session": {"id": s.id, "title": s.title, "channel": s.channel, "model": s.model,
        "created_at": s.created_at, "turn_count": facts.turn_count, "usage": usage},
        "turns": rows.iter().map(|row| turn_row(&s.id, row, logs.get(&row.id).unwrap_or(&none)))
            .collect::<Vec<_>>()}),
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
        for row in load(g, sid, at..end).await? {
            let turn = row.fields["position"].as_i64().unwrap_or_default();
            let at_turn = |part: &str| Address::Turn {
                sid: sid.clone(),
                turn,
                id: row.id.clone(),
                part: part.to_owned(),
            };
            for (part, text) in [
                ("request", request(&row.fields)),
                ("answer", answer(&row.fields)),
            ] {
                hits.text(json!({"turn": turn, "part": part}), &at_turn(part), &text);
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
                            sid: sid.clone(),
                            turn,
                            id: row.id.clone(),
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
        json!({"words": hits.words, "matched_words": hits.score, "turns_scanned": scanned,
        "count": hits.count, "matches": hits.rows}),
    )
}

/// One part of the text behind `reference`, from character `from`. `next` names
/// the character where the following part starts, or is null at the end.
///
/// # Errors
/// The handle is not valid, or its text is gone.
pub async fn read_text(
    g: &Gateway,
    actor: &str,
    reference: &str,
    from: usize,
) -> Result<Value, ApiError> {
    let address = Address::decode(reference)?;
    // A handle names its session; reading it takes the same access as read().
    let sid = crate::agents::resolve(g, actor, address.sid()).await?;
    if sid != address.sid() {
        return Err(bad("This text handle is not valid."));
    }
    session(g, &sid).await?;
    let gone = || ApiError::new(404, "not-found", "This text is no longer kept.");
    let text = match &address {
        Address::Turn {
            sid,
            turn,
            id,
            part,
        } => {
            let row = load(g, sid, turn - 1..*turn)
                .await?
                .into_iter()
                .find(|row| &row.id == id)
                .ok_or_else(gone)?;
            if part == "answer" {
                answer(&row.fields)
            } else {
                request(&row.fields)
            }
        }
        Address::Block {
            sid,
            turn,
            id,
            iteration,
            block,
            part,
        } => {
            let row = load(g, sid, turn - 1..*turn)
                .await?
                .into_iter()
                .find(|row| &row.id == id)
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
        Address::Log { sid, name } => g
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
            sid: "s".into(),
            turn: 2,
            id: "t".into(),
            iteration: 3,
            block: 1,
            part: "stdout".into(),
        };
        assert_eq!(Address::decode(&address.encode()).unwrap(), address);
        assert!(Address::decode(r#"["block","s",2,"t",3,1,"secret"]"#).is_err());
        assert!(Address::decode("/etc/passwd").is_err());
    }

    #[test]
    fn short_texts_are_whole_in_the_preview() {
        let address = Address::Log {
            sid: "s".into(),
            name: "n".into(),
        };
        let short = handle(&address, "héllo", None);
        assert_eq!(short["$text"]["chars"], 5);
        assert_eq!(short["$text"]["preview"], "héllo");
        let long = handle(&address, &"x".repeat(500), None);
        assert_eq!(long["$text"]["preview"].as_str().unwrap().len(), PREVIEW);
    }
}
