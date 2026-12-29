use super::{common::*, sessions};
use crate::{
    ApiError, Gateway, Header, Method, Param, Params, QueryKey, Request, Response,
    services::ApiFuture,
    store::{ForkOutcome, StoredTurn, TranscriptAttachments, TranscriptFind, TranscriptQuery},
};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::{collections::VecDeque, fmt::Write as _};
use vis_codec::wire::{canonical_json_len, canonical_json_str};
use vis_contract::{
    content::Block,
    foreign,
    nullable::Nullable,
    sessions::ForkPoints,
    steps::{SessionArtifact, Step, StepLimit, StepRead, StepRevision},
    turns::{ForkPoint, ModelRoute, TranscriptTurn, TranscriptTurnStatus, TurnList},
};

mod attachments;
mod export;
mod history;
mod uploads;
pub(crate) use uploads::Uploads;

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/sessions/:sid/transcript/search", search),
    (Method::Get, "/v1/sessions/:sid/transcript", transcript),
    (Method::Get, "/v1/sessions/:sid/history", history::history),
    (Method::Get, "/v1/sessions/:sid/history/text", history::text),
    (
        Method::Get,
        "/v1/sessions/:sid/trajectory.json",
        history::trajectory,
    ),
    (
        Method::Post,
        "/v1/sessions/:sid/attachments",
        uploads::stage,
    ),
    (Method::Get, "/v1/sessions/:sid/transcript.md", export::md),
    (
        Method::Get,
        "/v1/sessions/:sid/transcript.html",
        export::html,
    ),
    (Method::Get, "/v1/sessions/:sid/artifacts", artifacts),
    (
        Method::Get,
        super::tickets::ITERATION,
        attachments::iteration,
    ),
    (
        Method::Get,
        "/v1/sessions/:sid/turns/:tid/attachments",
        attachments::turn_list,
    ),
    (Method::Get, super::tickets::TURN, attachments::turn_bytes),
    (
        Method::Get,
        "/v1/sessions/:sid/iterations/:iid/attachments/:idx/link",
        attachments::iteration_link,
    ),
    (
        Method::Get,
        "/v1/sessions/:sid/turns/:tid/attachments/:aid/link",
        attachments::turn_link,
    ),
    (
        Method::Put,
        "/v1/sessions/:sid/iterations/:iid/attachments/:idx/agent-note",
        attachments::agent_note,
    ),
    (
        Method::Get,
        "/v1/sessions/:sid/iterations/:iid/attachments/:idx/visualization",
        attachments::visualization,
    ),
    (
        Method::Put,
        "/v1/sessions/:sid/iterations/:iid/attachments/:idx/visualization",
        attachments::visualization,
    ),
    (Method::Get, "/v1/sessions/:sid/turns/:tid/steps", steps),
];

const PAGE_BYTES: usize = 2 * 1024 * 1024;
const COMPACT_PAGE_BYTES: usize = 256 * 1024;
const STEP_BYTES: usize = 128 * 1024;

/// Keep the newest steps. The store reads no more than these, but a live step comes after it.
fn keep_steps(steps: &mut Vec<Step>, limit: StepLimit) {
    let mut bytes = 0_usize;
    let newest = steps.iter().rev().take(limit.steps);
    let kept = newest.take_while(|step| {
        bytes = bytes.saturating_add(canonical_json_len(step));
        bytes <= limit.bytes
    });
    let omitted = steps.len().saturating_sub(kept.count());
    steps.drain(..omitted);
}

/// The most turns of one page for a member. A limit also bounds the bytes.
const MEMBER_PAGE: i64 = 50;

fn transcript<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, Param::Sid);
        // The length of a turn counts toward its page, so write each turn once and join them.
        let page = window(g, req, &id, None, |turn| {
            let text = canonical_json_str(&turn);
            (text.len(), text)
        })
        .await?;
        let mut text = String::from("{\"turns\":[");
        for (index, turn) in page.turns.iter().enumerate() {
            if index > 0 {
                text.push(',');
            }
            text.push_str(turn);
        }
        let (total, offset) = (page.total, page.offset);
        let end = write!(
            text,
            "],\"total\":{total},\"offset\":{offset},\"has_more\":{}}}",
            offset > 0
        );
        debug_assert!(end.is_ok(), "a String takes each write");
        Ok(Response::bytes(200, "application/json", text.into_bytes()))
    })
}

fn search<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, Param::Sid);
        if !valid_uuid(&id) {
            return Err(not_found("session", &id));
        }
        let offset = search_bound(req, QueryKey::Offset)?.unwrap_or_default();
        let limit = search_bound(req, QueryKey::Limit)?
            .unwrap_or(100)
            .clamp(1, 200);
        let query = req
            .query_raw(QueryKey::Q)
            .unwrap_or_default()
            .trim()
            .to_owned();
        if query.chars().count() > 256 {
            return Err(ApiError::new(
                400,
                "invalid-query",
                "Search text must be at most 256 characters",
            ));
        }
        let match_case = search_flag(req, QueryKey::Case)?;
        let regex = search_flag(req, QueryKey::Regex)?;
        let find = TranscriptFind {
            query,
            match_case,
            regex,
        };
        let page = g
            .services()
            .store
            .transcript_search(id.to_ascii_lowercase(), find, offset, limit)
            .await?
            .ok_or_else(|| not_found("session", &id))?;
        answer(200, page)
    })
}

fn search_flag(req: &Request, key: QueryKey) -> Result<bool, ApiError> {
    match req.query_raw(key).as_deref() {
        None | Some("false") => Ok(false),
        Some("true") => Ok(true),
        Some(_) => Err(ApiError::new(
            400,
            "invalid-query",
            "case and regex must be true or false",
        )),
    }
}

fn search_bound(req: &Request, key: QueryKey) -> Result<Option<usize>, ApiError> {
    req.query_raw(key)
        .map(|s| {
            s.parse().map_err(|_| {
                ApiError::new(
                    400,
                    "invalid-window",
                    "offset and limit must be non-negative integers",
                )
            })
        })
        .transpose()
}

/// The newest turns that fit in one page, and where they start.
struct Window<T> {
    turns: VecDeque<T>,
    total: i64,
    offset: i64,
}

/// A window of turns in the answer that opens a session.
#[derive(Serialize)]
pub(super) struct TranscriptPage {
    turns: VecDeque<TranscriptTurn>,
    total: i64,
    offset: i64,
    has_more: bool,
}

pub(super) async fn transcript_page(
    g: &Gateway,
    req: &Request,
    id: &str,
    default_limit: Option<i64>,
) -> Result<TranscriptPage, ApiError> {
    let page = window(g, req, id, default_limit, |turn| {
        (canonical_json_len(&turn), turn)
    })
    .await?;
    Ok(TranscriptPage {
        turns: page.turns,
        total: page.total,
        offset: page.offset,
        has_more: page.offset > 0,
    })
}

/// Read a window of turns. `turn` gives the length of a turn as JSON, and the turn to keep.
async fn window<T>(
    g: &Gateway,
    req: &Request,
    id: &str,
    default_limit: Option<i64>,
    turn: impl Fn(TranscriptTurn) -> (usize, T),
) -> Result<Window<T>, ApiError> {
    if !valid_uuid(id) {
        return Err(not_found("session", id));
    }
    let query = transcript_window(req, default_limit)?;
    let (step_limit, page_bytes) = (query.step_limit, query.page_bytes);
    let id = id.to_ascii_lowercase();
    let page = g.services().store.transcript(id.clone(), query).await?;
    let total = page.total;
    let mut start = page.offset;
    let mut bytes = 0;
    let mut turns = VecDeque::new();
    let count = page.rows.len();
    for mut row in page.rows.into_iter().rev() {
        if let Some(live) = live_step(g, &id, row.turn.turn_id.as_str()) {
            merge_live(&mut row.turn.revisions, StepRevision::from(&live));
            merge_live(&mut row.turn.steps, live);
        }
        let mut row = hydrate(row);
        if let Some(limit) = step_limit {
            keep_steps(&mut row.steps, limit);
        }
        let (length, kept) = turn(row);
        bytes += length + 1;
        if page_bytes.is_some_and(|most| bytes > most) && !turns.is_empty() {
            break;
        }
        turns.push_front(kept);
    }
    start += (count - turns.len()) as i64;
    Ok(Window {
        turns,
        total,
        offset: start,
    })
}

pub(super) fn transcript_window(
    req: &Request,
    default_limit: Option<i64>,
) -> Result<TranscriptQuery, ApiError> {
    let bad = || {
        ApiError::new(
            400,
            "invalid-window",
            "limit and offset must be integers; iteration_limit must be positive",
        )
    };
    let parse = |k| {
        req.query_raw(k)
            .map(|s| s.trim().parse::<i64>().map_err(|_| bad()))
            .transpose()
    };
    let mut limit = parse(QueryKey::Limit)?.or(default_limit);
    // A negative limit means all turns.
    if req.member().is_some() && !limit.is_some_and(|n| (0..=MEMBER_PAGE).contains(&n)) {
        limit = Some(MEMBER_PAGE);
    }
    let offset = parse(QueryKey::Offset)?;
    let iteration_limit = parse(QueryKey::IterationLimit)?;
    if iteration_limit.is_some_and(|n| n <= 0) {
        return Err(bad());
    }
    let step_limit = iteration_limit.map(|steps| StepLimit {
        steps: usize::try_from(steps).unwrap_or(usize::MAX),
        bytes: STEP_BYTES,
    });
    let page_bytes = if step_limit.is_some() {
        COMPACT_PAGE_BYTES
    } else {
        PAGE_BYTES
    };
    Ok(TranscriptQuery {
        limit,
        offset,
        step_limit,
        page_bytes: limit.map(|_| page_bytes),
        attachments: if req.query_raw(QueryKey::Attachments).as_deref() == Some("descriptors") {
            TranscriptAttachments::Descriptors
        } else {
            TranscriptAttachments::InlineSmall
        },
    })
}

pub(super) fn list_turns<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw = path_id(p, Param::Sid);
        let facts = sessions::lookup(g, &raw)
            .await?
            .ok_or_else(|| not_found("session", &raw))?;
        let id = facts.session.id;
        if req.query_raw(QueryKey::Status).as_deref() == Some("queued") {
            let events = &g.services().events;
            return answer(
                200,
                TurnList {
                    turns: events.queued(&id),
                    queue_paused: events.queue_paused(&id).into(),
                },
            );
        }
        answer(
            200,
            TurnList::new(g.services().store.session_turns(id).await?),
        )
    })
}

pub(super) fn get_turn<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw = path_id(p, Param::Sid);
        let turn = path_id(p, Param::Tid);
        let wait = req.query_raw(QueryKey::OwnerWaitMs);
        if let Some(wait) = &wait {
            if !req
                .headers
                .get(Header::ClientId)
                .is_some_and(|id| g.leases.lock().contains(id))
            {
                return Err(ApiError::new(
                    403,
                    "client_extension_owner",
                    "A live client lease is required",
                ));
            }
            sessions::lookup(g, &raw)
                .await?
                .ok_or_else(|| not_found("session", &raw))?;
            if !wait
                .trim()
                .parse::<i64>()
                .ok()
                .is_some_and(|ms| (0..=30000).contains(&ms))
            {
                return Err(invalid("Invalid owner wait time"));
            }
        }
        if valid_uuid(&raw)
            && valid_uuid(&turn)
            && let Some(row) = g
                .services()
                .store
                .session_turn(raw.to_ascii_lowercase(), turn.to_ascii_lowercase())
                .await?
        {
            return answer(200, row);
        }
        if wait.is_some() {
            return Ok(Response::empty(204));
        }
        Err(ApiError::turn_not_found(&turn))
    })
}

fn steps<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let sid = path_id(p, Param::Sid);
        let tid = path_id(p, Param::Tid);
        let positions = positions(req)?;
        if !valid_uuid(&sid) {
            return Err(not_found("session", &sid));
        }
        if !valid_uuid(&tid) {
            return Err(ApiError::turn_not_found(&tid));
        }
        let (sid, turn) = (sid.to_ascii_lowercase(), tid.to_ascii_lowercase());
        let read = positions.clone().map_or(StepRead::All, StepRead::At);
        let mut found = g
            .services()
            .store
            .turn_steps(sid.clone(), turn.clone(), read)
            .await?
            .ok_or_else(|| ApiError::turn_not_found(&tid))?;
        if let Some(live) = live_step(g, &sid, &turn) {
            merge_live(&mut found.revisions, StepRevision::from(&live));
            merge_live(&mut found.steps, live);
        }
        if let Some(positions) = positions {
            found
                .steps
                .retain(|step| positions.contains(&step.position));
        }
        answer(200, found)
    })
}

fn positions(req: &Request) -> Result<Option<Vec<u64>>, ApiError> {
    req.query_raw(QueryKey::Positions)
        .map(|raw| {
            raw.split(',')
                .map(|part| part.trim().parse::<u64>().ok().filter(|n| *n > 0))
                .collect::<Option<Vec<_>>>()
                .ok_or_else(|| invalid("positions must be a list of positive integers"))
        })
        .transpose()
}

/// Events hold the running step. It can be newer than its last stored form.
fn live_step(g: &Gateway, sid: &str, turn: &str) -> Option<Step> {
    g.services().events.hub().live_step(sid, turn)
}

/// A row that has a place in the turn and a revision.
trait Revised {
    fn revised(&self) -> (u64, u64);
}

impl Revised for Step {
    fn revised(&self) -> (u64, u64) {
        (self.position, self.revision)
    }
}

impl Revised for StepRevision {
    fn revised(&self) -> (u64, u64) {
        (self.position, self.revision)
    }
}

fn merge_live<T: Revised>(steps: &mut Vec<T>, live: T) {
    let (position, revision) = live.revised();
    let is_next = steps.last().is_none_or(|last| last.revised().0 < position);
    match steps.iter_mut().find(|step| step.revised().0 == position) {
        Some(step) if step.revised().1 < revision => *step = live,
        None if is_next => steps.push(live),
        Some(_) | None => {}
    }
}

pub(super) fn fork_points<'a>(
    g: &'a Gateway,
    _: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, Param::Sid);
        if !valid_uuid(&id) {
            return Err(not_found("session", &id));
        }
        let turns = g
            .services()
            .store
            .session_turns(id.to_ascii_lowercase())
            .await?;
        let turns = turns.into_iter().map(fork_point).collect();
        answer(200, ForkPoints { turns })
    })
}

fn fork_point(turn: vis_contract::turns::Turn) -> ForkPoint {
    let blocks = turn.content.unwrap_or_default();
    let is_forked =
        |block: &Block| matches!(block, Block::Notice { code, .. } if code == "turn_forked");
    ForkPoint {
        request: turn.request,
        request_kind: Some(turn.request_kind),
        council: turn.council,
        answer: fork_excerpt(&blocks).map_or(Nullable::Absent, Nullable::Value),
        is_forked: blocks.iter().any(is_forked).then_some(true),
        ..ForkPoint::new(turn.turn_id, turn.status, turn.created_at)
    }
}

fn fork_excerpt(blocks: &[Block]) -> Option<String> {
    let answer = blocks
        .iter()
        .filter(|block| matches!(block, Block::Prose { .. } | Block::Speech { .. }))
        .filter_map(Block::words)
        .collect::<Vec<_>>()
        .join("\n\n");
    let answer = answer.trim();
    if answer.is_empty() {
        return None;
    }
    let mut units = 0;
    let mut cut = answer.len();
    for (offset, ch) in answer.char_indices() {
        units += ch.len_utf16();
        if units > 399 && cut == answer.len() {
            cut = offset;
        }
        if units > 400 {
            break;
        }
    }
    if units <= 400 {
        return Some(answer.into());
    }
    let mut excerpt = format!("{}…", answer.get(..cut).unwrap_or(answer).trim_end());
    let fences = excerpt
        .lines()
        .map(str::trim_start)
        .filter(|l| l.starts_with("```") || l.starts_with("~~~"))
        .count();
    if fences % 2 == 0 {
        let paragraph = excerpt
            .lines()
            .rev()
            .take_while(|line| !line.trim().is_empty())
            .collect::<Vec<_>>()
            .join("\n");
        let outside = paragraph.split('`').collect::<Vec<_>>();
        if outside.len() % 2 == 0 {
            excerpt.push('`');
        } else if outside
            .iter()
            .step_by(2)
            .map(|p| p.matches("**").count())
            .sum::<usize>()
            % 2
            == 1
        {
            excerpt.push_str("**");
        }
    }
    Some(excerpt)
}

#[cfg(test)]
#[test]
fn fork_excerpt_preserves_cut_markdown() {
    let prose = |markdown| {
        let id = String::new();
        fork_excerpt(&[Block::Prose { id, markdown }]).unwrap()
    };
    assert_eq!(prose("a".repeat(500)), format!("{}…", "a".repeat(399)));
    assert_eq!(prose("🦀".repeat(201)), format!("{}…", "🦀".repeat(199)));
    assert_eq!(prose("🦀".repeat(200)), "🦀".repeat(200));
    assert!(prose(format!("{} **The old key is gone.**", "a".repeat(390))).ends_with("…**"));
    assert!(
        prose(format!(
            "`x` and **y**\n\n{} `some/long/path.rs` ",
            "b".repeat(380)
        ))
        .ends_with("…`")
    );
    assert!(prose(format!("Run:\n\n```\n{}\n```", "c".repeat(450))).ends_with("c…"));
    let code = vis_contract::content::BlockCode::new(String::new(), "only code".into());
    assert_eq!(fork_excerpt(&[code.into()]), None);
    let speech = Block::Speech {
        id: String::new(),
        text: "Spoken".into(),
    };
    assert_eq!(fork_excerpt(&[speech]).as_deref(), Some("Spoken"));
}

/// The last turn that the new session copies. Without it, the new session has all turns.
#[derive(Default, Deserialize)]
#[serde(default)]
struct ForkBody {
    through_turn_id: Option<Value>,
}

pub(super) fn fork<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, Param::Sid);
        if !valid_uuid(&id) {
            return Err(not_found("session", &id));
        }
        let ForkBody { through_turn_id } = foreign::view(req.body_json().await?);
        let through = through_turn_id.map(|turn| {
            if let Value::String(id) = turn {
                id
            } else {
                turn.to_string()
            }
        });
        let through = through.filter(|turn| !turn.is_empty());
        let id = id.to_ascii_lowercase();
        let fail = || ApiError::new(409, "fork-failed", "Could not fork this session");
        match g
            .services()
            .store
            .session_fork(id, through)
            .await
            .map_err(|_| fail())?
        {
            ForkOutcome::Created(facts) => {
                let session = sessions::soul(g, &facts);
                answer(200, Forked { session })
            }
            ForkOutcome::RuntimeUnavailable => Err(ApiError::new(
                503,
                "runtime-unavailable",
                "This host cannot copy the saved session runtime state.",
            )),
            ForkOutcome::NoTurns => Err(ApiError::new(
                409,
                "no-turns",
                "This session has no turns to fork yet",
            )),
            ForkOutcome::UnknownTurn => Err(ApiError::new(
                409,
                "unknown-turn",
                "That turn does not belong to this session",
            )),
        }
    })
}

/// The new session of a fork.
#[derive(Serialize)]
struct Forked<'a> {
    session: sessions::SessionView<'a>,
}

/// The files that a session made.
#[derive(Serialize)]
struct Artifacts {
    artifacts: Vec<SessionArtifact>,
}

fn artifacts<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, Param::Sid);
        if !valid_uuid(&id) {
            return Err(not_found("session", &id));
        }
        let store = &g.services().store;
        let artifacts = store.session_artifacts(id.to_ascii_lowercase()).await?;
        answer(200, Artifacts { artifacts })
    })
}

/// The turn with its route, its rate and its footer.
fn hydrate(row: StoredTurn) -> TranscriptTurn {
    let StoredTurn {
        mut turn, calls, ..
    } = row;
    let is_running = turn.status == TranscriptTurnStatus::Running;
    if !is_running
        && turn.duration_ms == 0
        && let Some(end) = calls.iter().filter_map(|call| call.finished_at).max()
    {
        turn.duration_ms = u64::try_from(end.saturating_sub(turn.created_at)).unwrap_or_default();
    }
    let (elapsed, tokens) = calls
        .iter()
        .filter_map(|call| {
            let ms = call.llm_full_duration_ms.filter(|ms| *ms > 0)?;
            Some((ms, call.output_tokens.unwrap_or_default()))
        })
        .fold((0_i64, 0_i64), |(ms, n), (a, b)| {
            (ms.saturating_add(a), n.saturating_add(b))
        });
    let rate = (elapsed > 0 && tokens > 0).then_some(1000.0 * tokens as f64 / elapsed as f64);
    turn.tokens_per_second = rate;
    // A step has only its model name: the turn takes the route of its last call.
    let route = calls.last().map(|call| call.route.clone());
    let route = route.unwrap_or_default();
    if !is_running {
        let footer = meta_summary(&turn, route.llm_actual.as_ref(), rate);
        turn.meta_summary = Some(footer).filter(|footer| !footer.is_empty());
        if route.is_llm_fallback {
            let selected = route.llm_selected.as_ref().and_then(ModelRoute::label);
            let from = selected.as_deref().unwrap_or("previous model");
            turn.meta_fallback_note = Some(format!("↳ from {from}"));
        }
    }
    turn.llm_selected = route.llm_selected;
    turn.llm_actual = route.llm_actual;
    turn.is_llm_fallback = route.is_llm_fallback;
    turn.llm_routing_trace = route.llm_routing_trace;
    turn
}

fn compact_count(n: u64) -> String {
    if n < 1000 {
        return n.to_string();
    }
    let (unit, divisor) = if n < 1_000_000 {
        ('k', 100)
    } else {
        ('M', 100_000)
    };
    let tenth = n.saturating_add(divisor / 2) / divisor;
    if tenth % 10 == 0 {
        format!("{}{unit}", tenth / 10)
    } else {
        format!("{}.{}{unit}", tenth / 10, tenth % 10)
    }
}

fn meta_summary(row: &TranscriptTurn, actual: Option<&ModelRoute>, rate: Option<f64>) -> String {
    let mut parts = Vec::new();
    let own = ModelRoute {
        provider: row.provider.clone(),
        model: row.model.clone(),
    };
    let model = actual.and_then(ModelRoute::label);
    parts.extend(model.or_else(|| own.label()));
    if row.input_tokens > 0 || row.output_tokens > 0 {
        let input = compact_count(row.input_tokens);
        let mut tokens = format!("{input}→{}", compact_count(row.output_tokens));
        let cached = row.input_cache_read_tokens;
        if cached > 0 {
            tokens.push_str(&format!(" (cached {})", compact_count(cached)));
        }
        parts.push(tokens);
    }
    if let Some(rate) = rate {
        parts.push(format!("{rate:.1} tok/s"));
    }
    let cost = row.total_cost;
    if cost > 0.0 {
        let places = if cost >= 1.0 {
            2
        } else if cost >= 0.0001 {
            4
        } else {
            6
        };
        parts.push(format!("~${cost:.places$}"));
    }
    let length = Some(row.duration_ms).filter(|ms| *ms > 0);
    parts.extend(length.map(duration));
    parts.join("  ·  ")
}

/// Reads a part of a request. Serde alone also takes an array for a struct.
fn object<'a, T: Deserialize<'a>>(value: &'a Value) -> Option<T> {
    let object = Some(value).filter(|value| value.is_object())?;
    T::deserialize(object).ok()
}

fn duration(ms: u64) -> String {
    if ms == 0 {
        "<1ms".into()
    } else if ms < 1000 {
        format!("{ms}ms")
    } else if ms < 60_000 {
        format!("{:.1}s", ms as f64 / 1000.0)
    } else {
        format!("{}m {}s", ms / 60_000, ms / 1000 % 60)
    }
}

#[cfg(test)]
mod member_tests {
    use super::*;

    #[test]
    fn a_member_gets_no_transcript_without_an_end() {
        let limit = |query: &str, is_member: bool| {
            let mut request = Request::new("GET", &format!("/v1/sessions/s/transcript{query}"));
            if is_member {
                request = request.with_member("bob");
            }
            transcript_window(&request, None).unwrap().limit
        };
        for query in ["", "?limit=-1", "?limit=51", "?limit=9223372036854775807"] {
            assert_eq!(limit(query, true), Some(MEMBER_PAGE), "{query}");
        }
        assert_eq!(limit("?limit=10", true), Some(10));
        assert_eq!(limit("", false), None);
        assert_eq!(limit("?limit=-1", false), Some(-1));
    }
}
