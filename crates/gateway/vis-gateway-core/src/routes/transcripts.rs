use super::{common::*, sessions};
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    services::ApiFuture,
    store::{ForkOutcome, TranscriptAttachments, TranscriptFind, TranscriptQuery, TranscriptTurn},
};
use serde_json::{Value, json};
use std::{collections::VecDeque, fmt::Write as _};
use vis_codec::wire::{canonical_json_len, canonical_json_str};

mod activity;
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
        "/v1/sessions/:sid/activity/:aid",
        activity::page,
    ),
    (
        Method::Get,
        "/v1/sessions/:sid/activity/:aid/export",
        activity::export,
    ),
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

fn size(row: &Value) -> usize {
    canonical_json_len(row)
}

fn keep_steps(mut steps: Vec<Value>, limit: Option<usize>) -> Vec<Value> {
    let Some(limit) = limit else {
        return steps;
    };
    let mut bytes = 0;
    let keep = steps
        .iter()
        .rev()
        .take(limit)
        .take_while(|row| {
            bytes += size(row);
            bytes <= STEP_BYTES
        })
        .count();
    steps.split_off(steps.len().saturating_sub(keep))
}

fn transcript<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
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
        let id = path_id(p, "sid");
        if !valid_uuid(&id) {
            return Err(not_found("session", &id));
        }
        let offset = search_bound(req, "offset")?.unwrap_or_default();
        let limit = search_bound(req, "limit")?.unwrap_or(100).clamp(1, 200);
        let query = req.query_raw("q").unwrap_or_default().trim().to_owned();
        if query.chars().count() > 256 {
            return Err(ApiError::new(
                400,
                "invalid-query",
                "Search text must be at most 256 characters",
            ));
        }
        let match_case = search_flag(req, "case")?;
        let regex = search_flag(req, "regex")?;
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

fn search_flag(req: &Request, key: &str) -> Result<bool, ApiError> {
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

fn search_bound(req: &Request, key: &str) -> Result<Option<usize>, ApiError> {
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

pub(super) async fn transcript_page(
    g: &Gateway,
    req: &Request,
    id: &str,
    default_limit: Option<i64>,
) -> Result<Value, ApiError> {
    let page = window(g, req, id, default_limit, |turn| (size(&turn), turn)).await?;
    let mut answer = json!({"turns":null,"total":page.total,"offset":page.offset,
        "has_more":page.offset>0});
    // `json!` copies a value that it gets.
    answer["turns"] = Value::Array(page.turns.into());
    Ok(answer)
}

/// Read a window of turns. `turn` gives the length of a turn as JSON, and the turn to keep.
async fn window<T>(
    g: &Gateway,
    req: &Request,
    id: &str,
    default_limit: Option<i64>,
    turn: impl Fn(Value) -> (usize, T),
) -> Result<Window<T>, ApiError> {
    if !valid_uuid(id) {
        return Err(not_found("session", id));
    }
    let (query, iteration_limit) = transcript_window(req, default_limit)?;
    let cap = if iteration_limit.is_some() {
        COMPACT_PAGE_BYTES
    } else {
        PAGE_BYTES
    };
    let limit = query.limit;
    let page = g
        .services()
        .store
        .transcript(id.to_ascii_lowercase(), query)
        .await?;
    let total = page.total;
    let mut start = page.offset;
    let mut bytes = 0;
    let mut turns = VecDeque::new();
    let count = page.rows.len();
    for mut row in page.rows.into_iter().rev() {
        overlay_live(g, &id.to_ascii_lowercase(), &row.id, &mut row.steps);
        let (length, fields) = turn(hydrate(row, iteration_limit));
        bytes += length + 1;
        if limit.is_some() && bytes > cap && !turns.is_empty() {
            break;
        }
        turns.push_front(fields);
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
) -> Result<(TranscriptQuery, Option<usize>), ApiError> {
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
    let limit = parse("limit")?.or(default_limit);
    let offset = parse("offset")?;
    let iteration_limit = parse("iteration_limit")?;
    if iteration_limit.is_some_and(|n| n <= 0) {
        return Err(bad());
    }
    let iteration_limit = iteration_limit.map(|n| n as usize);
    let query = TranscriptQuery {
        limit,
        offset,
        step_limit: iteration_limit,
        attachments: if req.query_raw("attachments").as_deref() == Some("descriptors") {
            TranscriptAttachments::Descriptors
        } else {
            TranscriptAttachments::InlineSmall
        },
    };
    Ok((query, iteration_limit))
}

pub(super) fn list_turns<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw = path_id(p, "sid");
        let facts = sessions::lookup(g, &raw)
            .await?
            .ok_or_else(|| not_found("session", &raw))?;
        let id = facts.session.id;
        if req.query_raw("status").as_deref() == Some("queued") {
            let events = &g.services().events;
            return answer(
                200,
                json!({"turns":events.queued(&id),"queue_paused":events.queue_paused(&id)}),
            );
        }
        answer(
            200,
            json!({"turns":g.services().store.session_turns(id).await?}),
        )
    })
}

pub(super) fn get_turn<'a>(
    g: &'a Gateway,
    req: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let raw = path_id(p.clone(), "sid");
        let turn = path_id(p, "tid");
        let wait = req.query_raw("owner_wait_ms");
        if let Some(wait) = &wait {
            if !req
                .headers
                .get("x-vis-client-id")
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
        let sid = path_id(p.clone(), "sid");
        let tid = path_id(p, "tid");
        let positions = positions(req)?;
        if !valid_uuid(&sid) {
            return Err(not_found("session", &sid));
        }
        if !valid_uuid(&tid) {
            return Err(ApiError::turn_not_found(&tid));
        }
        let (sid, turn) = (sid.to_ascii_lowercase(), tid.to_ascii_lowercase());
        let mut steps = g
            .services()
            .store
            .turn_steps(sid.clone(), turn.clone())
            .await?
            .ok_or_else(|| ApiError::turn_not_found(&tid))?;
        overlay_live(g, &sid, &turn, &mut steps);
        let revisions = steps.iter().map(step_revision).collect::<Vec<_>>();
        if let Some(positions) = positions {
            steps.retain(|step| {
                step["position"]
                    .as_u64()
                    .is_some_and(|position| positions.contains(&position))
            });
        }
        answer(
            200,
            json!({"turn_id":turn,"revisions":revisions,"steps":steps}),
        )
    })
}

fn positions(req: &Request) -> Result<Option<Vec<u64>>, ApiError> {
    req.query_raw("positions")
        .map(|raw| {
            raw.split(',')
                .map(|part| part.trim().parse::<u64>().ok().filter(|n| *n > 0))
                .collect::<Option<Vec<_>>>()
                .ok_or_else(|| invalid("positions must be a list of positive integers"))
        })
        .transpose()
}

/// Events hold the running step. It can be newer than its last stored form.
fn overlay_live(g: &Gateway, sid: &str, turn: &str, steps: &mut Vec<Value>) {
    if let Some(live) = g.services().events.hub().live_step(sid, turn) {
        merge_live(steps, live);
    }
}

fn merge_live(steps: &mut Vec<Value>, live: Value) {
    let (position, revision) = (live["position"].as_u64(), live["revision"].as_u64());
    let is_next = steps
        .last()
        .is_none_or(|last| last["position"].as_u64() < position);
    match steps
        .iter_mut()
        .find(|step| step["position"].as_u64() == position)
    {
        Some(step) if step["revision"].as_u64() < revision => *step = live,
        None if is_next => steps.push(live),
        Some(_) | None => {}
    }
}

fn step_revision(step: &Value) -> Value {
    json!({
        "id": step["id"],
        "position": step["position"],
        "revision": step["revision"],
        "status": step["status"],
    })
}

pub(super) fn fork_points<'a>(
    g: &'a Gateway,
    _: &'a Request,
    p: Params<'a>,
) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
        if !valid_uuid(&id) {
            return Err(not_found("session", &id));
        }
        let turns = g
            .services()
            .store
            .session_turns(id.to_ascii_lowercase())
            .await?;
        let points: Vec<_> = turns.iter().map(|t| {
            let mut point = json!({"turn_id":t["turn_id"],"request":t["request"],"status":t["status"],
                "request_kind":t["request_kind"],"council":t["council"],"created_at":t["created_at"]});
            if let Some(blocks) = t["content"].as_array() {
                if let Some(excerpt) = fork_excerpt(blocks) { point["answer"] = json!(excerpt); }
                if blocks.iter().any(|b| b["type"] == "notice" && b["code"] == "turn_forked") { point["is_forked"] = json!(true); }
            }
            point
        }).collect();
        answer(200, json!({"turns":points}))
    })
}

fn fork_excerpt(blocks: &[Value]) -> Option<String> {
    let answer = blocks
        .iter()
        .filter_map(|b| match b["type"].as_str() {
            Some("prose") => b["markdown"].as_str(),
            Some("speech") => b["text"].as_str(),
            _ => None,
        })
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
    let prose = |text| fork_excerpt(&[json!({"type":"prose","markdown":text})]).unwrap();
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
    assert_eq!(
        fork_excerpt(&[json!({"type":"code","text":"only code"})]),
        None
    );
    assert_eq!(
        fork_excerpt(&[json!({"type":"speech","text":"Spoken"})]).as_deref(),
        Some("Spoken")
    );
}

pub(super) fn fork<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
        if !valid_uuid(&id) {
            return Err(not_found("session", &id));
        }
        let body = req.body_json().await?;
        let through = body
            .get("through_turn_id")
            .filter(|v| !v.is_null())
            .map(|v| v.as_str().map_or_else(|| v.to_string(), str::to_owned))
            .filter(|v| !v.is_empty());
        let id = id.to_ascii_lowercase();
        let fail = || ApiError::new(409, "fork-failed", "Could not fork this session");
        match g
            .services()
            .store
            .session_fork(id, through)
            .await
            .map_err(|_| fail())?
        {
            ForkOutcome::Created(facts) => answer(200, json!({"session":sessions::soul(g,&facts)})),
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

fn artifacts<'a>(g: &'a Gateway, _: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
        if !valid_uuid(&id) {
            return Err(not_found("session", &id));
        }
        answer(
            200,
            json!({"artifacts":g.services().store.session_artifacts(id.to_ascii_lowercase()).await?}),
        )
    })
}

fn hydrate(row: TranscriptTurn, limit: Option<usize>) -> Value {
    let mut fields = row.fields;
    let in_flight = matches!(
        fields["status"].as_str(),
        Some("running" | "streaming" | "queued" | "pending")
    );
    if let Some(fields) = fields.as_object_mut() {
        fields.remove("id");
        let request = fields.remove("user_request").unwrap_or(Value::Null);
        fields.entry("request").or_insert(request);
    }
    fields["turn_id"] = json!(row.id);
    if !in_flight
        && fields["duration_ms"].as_i64() == Some(0)
        && let Some(start) = fields["created_at"].as_i64()
    {
        let end = row
            .calls
            .iter()
            .filter_map(|it| it["finished_at"].as_i64())
            .max()
            .unwrap_or(start);
        if end > start {
            fields["duration_ms"] = json!(end.saturating_sub(start));
        }
    }
    let (elapsed, tokens) = row
        .calls
        .iter()
        .filter_map(|it| {
            let ms = it["llm_full_duration_ms"].as_i64()?;
            (ms > 0).then(|| (ms, it["output_tokens"].as_i64().unwrap_or_default()))
        })
        .fold((0_i64, 0_i64), |(ms, n), (a, b)| {
            (ms.saturating_add(a), n.saturating_add(b))
        });
    let rate = (elapsed > 0 && tokens > 0).then(|| 1000.0 * tokens as f64 / elapsed as f64);
    if let Some(rate) = rate {
        fields["tokens_per_second"] = json!(rate);
    }
    if !in_flight {
        let last = row.calls.last().unwrap_or(&Value::Null);
        let footer = meta_summary(&fields, last, rate);
        if !footer.is_empty() {
            fields["meta_summary"] = json!(footer);
        }
        if last["is_llm_fallback"].as_bool() == Some(true) {
            fields["meta_fallback_note"] = json!(format!(
                "↳ from {}",
                model_label(&last["llm_selected"])
                    .as_deref()
                    .unwrap_or("previous model")
            ));
        }
    }
    // A step has only its model name: the turn takes the route of its last call.
    if let Some(call) = row.calls.last() {
        for key in [
            "llm_selected",
            "llm_actual",
            "is_llm_fallback",
            "llm_routing_trace",
        ] {
            if fields[key].is_null() && !call[key].is_null() {
                fields[key] = call[key].clone();
            }
        }
    }
    // A window omits earlier steps, never their revisions.
    fields["revisions"] = row.steps.iter().map(step_revision).collect();
    fields["steps"] = Value::Array(keep_steps(row.steps, limit));
    fields
}

fn compact_count(n: i64) -> String {
    if n < 1000 {
        return n.to_string();
    }
    let (unit, divisor) = if n < 1_000_000 {
        ('k', 100.0)
    } else {
        ('M', 100_000.0)
    };
    let tenth = (n as f64 / divisor).round() as i64;
    if tenth % 10 == 0 {
        format!("{}{unit}", tenth / 10)
    } else {
        format!("{}.{}{unit}", tenth / 10, tenth % 10)
    }
}

fn model_label(row: &Value) -> Option<String> {
    let model = row["model"].as_str().filter(|s| !s.is_empty())?;
    let provider = row["provider"].as_str().filter(|s| !s.is_empty());
    Some(provider.map_or_else(|| model.to_owned(), |p| format!("{p}/{model}")))
}

fn meta_summary(row: &Value, last: &Value, rate: Option<f64>) -> String {
    let mut parts = Vec::new();
    if let Some(model) = model_label(&last["llm_actual"]).or_else(|| model_label(row)) {
        parts.push(model);
    }
    let (input, output, cached) = ("input_tokens", "output_tokens", "input_cache_read_tokens");
    let [input, output, cached] =
        [input, output, cached].map(|key| row[key].as_i64().unwrap_or_default());
    if input > 0 || output > 0 {
        let mut tokens = format!("{}→{}", compact_count(input), compact_count(output));
        if cached > 0 {
            tokens.push_str(&format!(" (cached {})", compact_count(cached)));
        }
        parts.push(tokens);
    }
    if let Some(rate) = rate {
        parts.push(format!("{rate:.1} tok/s"));
    }
    if let Some(cost) = row["total_cost"].as_f64().filter(|cost| *cost > 0.0) {
        let places = if cost >= 1.0 {
            2
        } else if cost >= 0.0001 {
            4
        } else {
            6
        };
        parts.push(format!("~${cost:.places$}"));
    }
    if let Some(ms) = row["duration_ms"].as_i64().filter(|ms| *ms > 0) {
        parts.push(if ms < 1000 {
            format!("{ms}ms")
        } else if ms < 60_000 {
            format!("{:.1}s", ms as f64 / 1000.0)
        } else {
            format!("{}m {}s", ms / 60_000, ms / 1000 % 60)
        });
    }
    parts.join("  ·  ")
}
