//! Session history for `read_session`: an index whose long texts are handles,
//! a search over every text, and the text behind one handle.
//!
//! A handle is `{"$text": {"ref", "chars", "preview"}}`. The runtime reads its
//! text with `read_text`, part by part; the model only sees `await x.read()`.

use crate::{
    ApiError, Gateway,
    services::{HistoryLog, HistoryLogKind, ShellEnd},
    store::{SessionFacts, StepCall, TranscriptTurn},
};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{collections::BTreeMap, ops::Range};
use vis_contract::{
    history::{
        HistoryBlock, HistoryIndex, HistoryIteration, HistoryMatch, HistoryMatchPart,
        HistoryMatches, HistoryRouting, HistorySession, HistoryShell, HistoryText, HistoryTurn,
        HistoryUsage, TextAddress, TextHandle,
    },
    nullable::Nullable,
    open::or_default,
    steps::{Step, StepStatus},
    turns::{ModelRoute, RequestKind, TranscriptTurnStatus, TurnCouncil},
};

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

/// What `read` gives: `gateway.json` `session_history`.
#[derive(Clone, Debug, PartialEq, Serialize)]
#[serde(untagged)]
pub enum History {
    Index(HistoryIndex),
    Matches(HistoryMatches),
}

/// The index, or the matches of `query.search`, of the session `target` names.
pub async fn read(
    g: &Gateway,
    actor: &str,
    target: Option<&str>,
    query: &Query,
) -> Result<History, ApiError> {
    let sid = crate::agents::resolve(g, actor, target.unwrap_or(actor)).await?;
    let facts = session(g, actor, &sid).await?;
    let turns = range(query, facts.turn_count)?;
    if let Some(words) = query.search.as_deref() {
        return search(g, &facts, turns, words).await.map(History::Matches);
    }
    let selected = query.turn.is_some() || query.from_turn.is_some() || query.to_turn.is_some();
    let index = index(g, &facts, turns, selected).await?;
    Ok(History::Index(index))
}

/// The session `sid`, for a reader of the same owner. A session of another
/// owner gives the answer of a missing one.
async fn session(g: &Gateway, actor: &str, sid: &str) -> Result<SessionFacts, ApiError> {
    use crate::routes::sessions::lookup;
    let missing = || ApiError::new(404, "not-found", format!("Session {sid} does not exist."));
    let facts = lookup(g, sid).await?.ok_or_else(missing)?;
    if !actor.eq_ignore_ascii_case(sid) {
        let reader = lookup(g, actor).await?.ok_or_else(missing)?;
        if owner(&reader) != owner(&facts) {
            return Err(missing());
        }
    }
    Ok(facts)
}

/// A session without an owner belongs to the owner of the gateway.
fn owner(facts: &SessionFacts) -> &str {
    facts.session.owner_id.as_deref().unwrap_or("local")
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
fn handle(address: &Address, text: &str, chars: Option<u64>) -> TextHandle {
    TextHandle {
        text: TextAddress {
            r#ref: address.encode(),
            chars: chars.unwrap_or_else(|| text.chars().count() as u64),
            preview: text.chars().take(PREVIEW).collect(),
        },
    }
}

/// What a history shows of a stored turn beside its steps. A field of another shape is absent.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Saved {
    #[serde(deserialize_with = "or_default")]
    position: i64,
    #[serde(deserialize_with = "or_default")]
    status: Status,
    #[serde(deserialize_with = "or_default")]
    duration_ms: Option<i64>,
    #[serde(deserialize_with = "or_default")]
    input_tokens: u64,
    #[serde(deserialize_with = "or_default")]
    output_tokens: u64,
    #[serde(deserialize_with = "or_default")]
    input_cache_read_tokens: u64,
    #[serde(deserialize_with = "or_default")]
    total_cost: f64,
    #[serde(deserialize_with = "or_default")]
    iteration_count: u64,
    #[serde(deserialize_with = "or_default")]
    block_count: u64,
    #[serde(deserialize_with = "or_default")]
    failed_block_count: u64,
    #[serde(deserialize_with = "or_default")]
    request_kind: Option<RequestKind>,
    #[serde(deserialize_with = "or_default")]
    request: Option<String>,
    #[serde(deserialize_with = "or_default")]
    user_request: Option<String>,
    #[serde(deserialize_with = "or_default")]
    council: Option<TurnCouncil>,
    #[serde(deserialize_with = "or_default")]
    content: Vec<Value>,
    #[serde(deserialize_with = "or_default")]
    error: Option<Fault>,
}

/// The words of a stored turn. An older gateway used other ones.
#[derive(Clone, Copy, Default, Deserialize)]
#[serde(rename_all = "lowercase")]
enum Status {
    #[serde(alias = "completed")]
    Done,
    #[serde(alias = "failed")]
    Error,
    Cancelled,
    Interrupted,
    #[default]
    Running,
}

impl From<Status> for TranscriptTurnStatus {
    fn from(status: Status) -> Self {
        match status {
            Status::Done => Self::Done,
            Status::Error => Self::Error,
            Status::Cancelled => Self::Cancelled,
            Status::Interrupted => Self::Interrupted,
            Status::Running => Self::Running,
        }
    }
}

/// The words of one block of an answer.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Words {
    #[serde(rename = "type", deserialize_with = "or_default")]
    kind: String,
    #[serde(deserialize_with = "or_default")]
    markdown: Option<String>,
    #[serde(deserialize_with = "or_default")]
    text: Option<String>,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum Fault {
    Text(String),
    Row { message: String },
}

impl Saved {
    fn read(turn: &TranscriptTurn) -> Self {
        Self::deserialize(&turn.fields).unwrap_or_default()
    }

    fn answer(&self) -> String {
        let texts = self.content.iter().filter_map(|block| {
            let block = Words::deserialize(block).ok()?;
            let text = block.text.filter(|_| block.kind == "text");
            block.markdown.or(text)
        });
        texts.collect::<Vec<_>>().join("\n")
    }

    fn request(&self) -> &str {
        let council = self.council.as_ref().map(|council| &council.content);
        let request = self.request.as_ref().or(self.user_request.as_ref());
        request.or(council).map_or("", String::as_str)
    }

    fn error(&self) -> Option<&str> {
        self.error.as_ref().map(|error| match error {
            Fault::Text(text) | Fault::Row { message: text } => text.as_str(),
        })
    }
}

/// A history has the words of the stored turns, where a failure is an error.
const fn step_status(status: StepStatus) -> TranscriptTurnStatus {
    match status {
        StepStatus::Running => TranscriptTurnStatus::Running,
        StepStatus::Done => TranscriptTurnStatus::Done,
        StepStatus::Failed => TranscriptTurnStatus::Error,
        StepStatus::Cancelled => TranscriptTurnStatus::Cancelled,
        StepStatus::Interrupted => TranscriptTurnStatus::Interrupted,
    }
}

/// A history address counts in `i64`, as the store does.
fn signed(position: u64) -> i64 {
    i64::try_from(position).unwrap_or(i64::MAX)
}

/// The model that answered a step, from its saved call when there is one.
fn model(step: &Step, call: Option<&StepCall>) -> Option<String> {
    let actual = call.and_then(|call| call.route.llm_actual.as_ref());
    let label = actual.and_then(ModelRoute::label);
    label.or_else(|| step.llm_model.clone())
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
fn shell_row(log: &HistoryLog, end: &ShellEnd) -> HistoryShell {
    let address = Address::Log {
        name: log.name.clone(),
    };
    HistoryShell {
        name: log.label.clone(),
        state: end.state,
        exit: end.exit,
        output: handle(&address, &log.preview, Some(log.chars)),
    }
}

fn iteration_row(
    turn: i64,
    it: &Step,
    calls: &[StepCall],
    logs: &[HistoryLog],
) -> HistoryIteration {
    let step = signed(it.position);
    let call = calls.iter().rfind(|call| call.position == it.position);
    let iteration_id = call.map(|call| call.iteration_id.as_str());
    let mine: Vec<&HistoryLog> = logs
        .iter()
        .filter(|log| match log.kind {
            HistoryLogKind::Routing(_) => {
                iteration_id.is_some() && log.iteration_id.as_deref() == iteration_id
            }
            HistoryLogKind::Shell(_) | HistoryLogKind::Runtime => log.step == Some(step),
        })
        .collect();
    let blocks = (1..)
        .zip(&it.blocks)
        .map(|(block, form)| {
            let at = |part: &str| Address::Block {
                turn,
                iteration: step,
                block,
                part: part.to_owned(),
            };
            // A clipped stdout reads its whole text from the retained log.
            let full = mine
                .iter()
                .find(|log| log.kind == HistoryLogKind::Runtime && log.block == Some(block));
            let stdout = form.stdout.as_deref().map(|text| {
                full.map_or_else(
                    || handle(&at("stdout"), text, None),
                    |log| {
                        handle(
                            &Address::Log {
                                name: log.name.clone(),
                            },
                            text,
                            Some(log.chars),
                        )
                    },
                )
            });
            let shells = mine
                .iter()
                .filter(|log| log.block == Some(block))
                .filter_map(|log| match &log.kind {
                    HistoryLogKind::Shell(end) => Some(shell_row(log, end)),
                    HistoryLogKind::Routing(_) | HistoryLogKind::Runtime => None,
                })
                .collect();
            let code = form.code.value().map_or("", String::as_str);
            let error = form.error.as_deref();
            HistoryBlock {
                position: block,
                duration_ms: form.duration_ms.map(signed),
                code: handle(&at("code"), code, None),
                stdout,
                error: error.map(|text| handle(&at("error"), text, None)),
                shells,
            }
        })
        .collect();
    let routing: Vec<HistoryRouting> = mine
        .iter()
        .filter_map(|log| match &log.kind {
            HistoryLogKind::Routing(failure) => Some(failure.clone()),
            HistoryLogKind::Shell(_) | HistoryLogKind::Runtime => None,
        })
        .collect();
    HistoryIteration {
        position: step,
        status: step_status(it.status),
        model: model(it, call),
        duration_ms: it.duration_ms.map(signed),
        blocks,
        routing,
    }
}

/// One turn. With `logs`, its iterations and blocks come too.
fn turn_row(row: &TranscriptTurn, logs: Option<&[HistoryLog]>) -> HistoryTurn {
    let saved = Saved::read(row);
    let position = saved.position;
    let at = |part: &str| Address::Turn {
        turn: position,
        part: part.to_owned(),
    };
    let answer = saved.answer();
    HistoryTurn {
        position,
        status: saved.status.into(),
        duration_ms: saved.duration_ms,
        usage: HistoryUsage {
            input_tokens: saved.input_tokens,
            output_tokens: saved.output_tokens,
            cache_read_tokens: saved.input_cache_read_tokens,
            cost: saved.total_cost,
        },
        iteration_count: saved.iteration_count,
        block_count: saved.block_count,
        failed_block_count: saved.failed_block_count,
        request: handle(&at("request"), saved.request(), None),
        answer: (!answer.trim().is_empty()).then(|| handle(&at("answer"), &answer, None)),
        error: saved.error().map(|text| handle(&at("error"), text, None)),
        iterations: logs.map(|logs| {
            let steps = row.steps.iter();
            steps
                .map(|it| iteration_row(position, it, &row.calls, logs))
                .collect()
        }),
        author: match (saved.request_kind, saved.council) {
            (Some(RequestKind::Council), Some(council)) => {
                Nullable::Value(council.author_session_id)
            }
            (Some(RequestKind::Council), None) => Nullable::Null,
            _ => Nullable::Absent,
        },
    }
}

/// The session and its turns in `turns`. A selected range of at most `DETAIL`
/// turns comes with iterations and blocks; the whole session lists turns only.
async fn index(
    g: &Gateway,
    facts: &SessionFacts,
    turns: Range<i64>,
    selected: bool,
) -> Result<HistoryIndex, ApiError> {
    let s = &facts.session;
    let turns = if selected && turns.end - turns.start <= DETAIL {
        let detail = load(g, &s.id, turns, true).await?;
        let logs = logs(g, &s.id, &detail).await;
        let none = Vec::new();
        detail
            .iter()
            .map(|row| turn_row(row, Some(logs.get(&row.id).unwrap_or(&none))))
            .collect()
    } else {
        let rows = load(g, &s.id, turns, false).await?;
        rows.iter().map(|row| turn_row(row, None)).collect()
    };
    Ok(HistoryIndex {
        session: HistorySession {
            id: s.id.as_str().into(),
            title: s.title.clone(),
            channel: s.channel.clone(),
            model: s.model.clone(),
            created_at: s.created_at,
            turn_count: facts.turn_count.unsigned_abs(),
        },
        turns,
    })
}

struct Search {
    words: Vec<String>,
    score: usize,
    count: u64,
    rows: Vec<HistoryMatch>,
}

/// Where a text of a session is.
#[derive(Clone, Copy)]
struct Place {
    turn: i64,
    /// The iteration and the block of the text.
    block: Option<(i64, i64)>,
    part: HistoryMatchPart,
}

impl Place {
    fn address(self) -> Address {
        let Self { turn, block, part } = self;
        let part = part.wire().to_owned();
        match block {
            Some((iteration, block)) => Address::Block {
                turn,
                iteration,
                block,
                part,
            },
            None => Address::Turn { turn, part },
        }
    }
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

    fn text(&mut self, place: Place, text: &str) {
        let mut source = None;
        for (number, line) in (1..).zip(text.lines()) {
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
                        .get_or_insert_with(|| handle(&place.address(), text, None))
                        .clone();
                    self.rows.push(HistoryMatch {
                        iteration: place.block.map(|(iteration, _)| iteration),
                        block: place.block.map(|(_, block)| block),
                        ..HistoryMatch::new(
                            place.turn,
                            place.part,
                            number,
                            piece.trim().into(),
                            source,
                        )
                    });
                }
            }
        }
    }

    /// Search the texts of one turn and its blocks.
    fn turn(&mut self, row: &TranscriptTurn) {
        let saved = Saved::read(row);
        let turn = saved.position;
        for (part, text) in [
            (HistoryMatchPart::Request, saved.request()),
            (HistoryMatchPart::Answer, &saved.answer()),
            (HistoryMatchPart::Error, saved.error().unwrap_or_default()),
        ] {
            let block = None;
            self.text(Place { turn, block, part }, text);
        }
        for it in &row.steps {
            let iteration = signed(it.position);
            for (block, form) in (1..).zip(&it.blocks) {
                for (part, text) in [
                    (HistoryMatchPart::Code, form.code.value()),
                    (HistoryMatchPart::Stdout, form.stdout.as_ref()),
                    (HistoryMatchPart::Error, form.error.as_ref()),
                ] {
                    let Some(text) = text else { continue };
                    let block = Some((iteration, block));
                    self.text(Place { turn, block, part }, text);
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
) -> Result<HistoryMatches, ApiError> {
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
            hits.turn(&row);
        }
        at = end;
    }
    Ok(HistoryMatches {
        session_id: sid.as_str().into(),
        words: hits.words,
        matched_words: hits.score as u64,
        turns_scanned: scanned.unsigned_abs(),
        count: hits.count,
        matches: hits.rows,
    })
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
) -> Result<HistoryText, ApiError> {
    let address = Address::decode(reference)?;
    // Reading a handle takes the same access as read().
    let sid = crate::agents::resolve(g, actor, target).await?;
    let facts = session(g, actor, &sid).await?;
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
            let saved = Saved::read(&row);
            match part.as_str() {
                "answer" => saved.answer(),
                "error" => saved.error().unwrap_or_default().to_owned(),
                _ => saved.request().to_owned(),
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
                .steps
                .iter()
                .find(|it| signed(it.position) == *iteration)
                .and_then(|it| it.blocks.get(usize::try_from(block.checked_sub(1)?).ok()?))
                .ok_or_else(gone)?;
            match part.as_str() {
                "code" => form.code.value(),
                "stdout" => form.stdout.as_ref(),
                _ => form.error.as_ref(),
            }
            .cloned()
            .unwrap_or_default()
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
pub fn part(text: &str, from: usize) -> HistoryText {
    let start = text.char_indices().nth(from).map_or(text.len(), |(i, _)| i);
    let rest = text.get(start..).unwrap_or_default();
    let mut bytes = 0;
    let mut end = rest.len();
    let mut count = 0;
    for (i, c) in rest.char_indices() {
        bytes += match c {
            '"' | '\\' => 2,
            c if c < ' ' => 6,
            c => c.len_utf8(),
        };
        if bytes > PART_BYTES {
            end = i;
            break;
        }
        count += 1;
    }
    HistoryText {
        text: rest.get(..end).unwrap_or_default().to_owned(),
        next: (end < rest.len()).then_some((from + count) as u64),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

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
            assert!(json!(piece).to_string().len() <= PART_BYTES + 64);
            read.push_str(&piece.text);
            match piece.next {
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
    fn a_turn_shows_its_words_and_who_asked() {
        let turn = |fields| TranscriptTurn {
            id: "t".into(),
            fields,
            revisions: Vec::new(),
            steps: Vec::new(),
            calls: Vec::new(),
        };
        let row = turn_row(
            &turn(
                json!({"position": 2, "status": "failed", "duration_ms": 5, "total_cost": 0.5,
                "input_tokens": "x", "request_kind": "council", "request": null,
                "council": {"entry_id": 1, "thread_id": 1, "author_session_id": "s9",
                    "source": "publish", "content": "Look."},
                "content": [{"type":"prose","markdown":"One."},{"type":"text","text":"Two."},
                    {"type":"speech","text":"Three."}, 7],
                "error": {"message": "Broken."}}),
            ),
            None,
        );
        let row = json!(row);
        assert_eq!(row["status"], "error");
        assert_eq!(row["duration_ms"], 5);
        assert_eq!(row["usage"]["cost"], 0.5);
        assert_eq!(row["usage"]["input_tokens"], 0);
        assert_eq!(row["request"]["$text"]["preview"], "Look.");
        assert_eq!(row["answer"]["$text"]["preview"], "One.\nTwo.");
        assert_eq!(row["error"]["$text"]["preview"], "Broken.");
        assert_eq!(row["author"], "s9");
        let empty = turn_row(&turn(json!({"error": null})), None);
        let empty = json!(empty);
        assert_eq!(empty["status"], "running");
        assert!(empty["duration_ms"].is_null() && empty["error"].is_null());
        assert!(empty["answer"].is_null() && empty.get("author").is_none());
    }

    #[test]
    fn short_texts_are_whole_in_the_preview() {
        let address = Address::Log { name: "n".into() };
        let short = handle(&address, "héllo", None);
        assert_eq!(short.text.chars, 5);
        assert_eq!(short.text.preview, "héllo");
        let long = handle(&address, &"x".repeat(500), None);
        assert_eq!(long.text.preview.len(), PREVIEW);
    }
}
