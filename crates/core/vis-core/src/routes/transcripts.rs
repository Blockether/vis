use super::{common::*, sessions};
use crate::{
    ApiError, Gateway, Method, Params, Request, Response,
    services::ApiFuture,
    store::{ForkOutcome, TranscriptAttachments, TranscriptFind, TranscriptQuery, TranscriptTurn},
};
use serde_json::{Value, json};
use std::collections::VecDeque;

mod activity;
mod attachments;
mod export;
mod inspect;
pub use inspect::{agent_can_read_history, read_agent_history};
mod uploads;
pub(crate) use uploads::Uploads;

pub(super) const ROUTES: super::Area = &[
    (Method::Get, "/v1/sessions/:sid/transcript/search", search),
    (Method::Get, "/v1/sessions/:sid/transcript", transcript),
    (Method::Get, "/v1/sessions/:sid/inspect", inspect::route),
    (
        Method::Get,
        "/v1/sessions/:sid/trajectory.json",
        inspect::trajectory,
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
    // Trace reads only persisted iterations, including for a live or missing turn.
];

const PAGE_BYTES: usize = 2 * 1024 * 1024;
const COMPACT_PAGE_BYTES: usize = 256 * 1024;
const STEP_BYTES: usize = 128 * 1024;

fn size(row: &Value) -> usize {
    vis_codec::wire::canonical_json_str(row).len()
}

fn keep_steps(mut steps: Vec<Value>, limit: Option<usize>) -> (Vec<Value>, usize) {
    let total = steps.len();
    let Some(limit) = limit else {
        return (steps, total);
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
    (steps.split_off(total - keep), total)
}

fn transcript<'a>(g: &'a Gateway, req: &'a Request, p: Params<'a>) -> ApiFuture<'a, Response> {
    Box::pin(async move {
        let id = path_id(p, "sid");
        answer(200, transcript_page(g, req, &id, None).await?)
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
        if regex {
            check_pattern(&query, match_case)?;
        }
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

/// The store compiles the same pattern; a bad one is the caller's error, so it is refused here.
fn check_pattern(query: &str, match_case: bool) -> Result<(), ApiError> {
    regex_automata::meta::Regex::builder()
        .syntax(regex_automata::util::syntax::Config::new().case_insensitive(!match_case))
        .build(query)
        .map(drop)
        .map_err(|error| ApiError::new(400, "invalid-pattern", format!("Invalid regex: {error}")))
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

pub(super) async fn transcript_page(
    g: &Gateway,
    req: &Request,
    id: &str,
    default_limit: Option<i64>,
) -> Result<Value, ApiError> {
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
    for row in page.rows.into_iter().rev() {
        let fields = hydrate(row, iteration_limit);
        bytes += size(&fields) + 1;
        if limit.is_some() && bytes > cap && !turns.is_empty() {
            break;
        }
        turns.push_front(fields);
    }
    start += (count - turns.len()) as i64;
    Ok(json!({"turns":turns,"total":total,"offset":start,"has_more":start>0}))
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
                .is_some_and(|id| g.leases.borrow().contains(id))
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
        if wait.is_some() && req.query_raw("include").as_deref() != Some("trace") {
            return Ok(Response::empty(204));
        }
        Err(ApiError::turn_not_found(&turn))
    })
}

pub(super) async fn turn_trace(
    g: &Gateway,
    req: &Request,
    sid: &str,
    tid: &str,
) -> Result<Value, ApiError> {
    if !valid_uuid(sid) {
        return Err(not_found("session", sid));
    }
    if !valid_uuid(tid) {
        return Ok(json!({"iterations":null}));
    }
    let before = req.query_raw("before").and_then(|v| v.parse().ok());
    let revision = req.query_raw("trace_revision");
    Ok(g.services()
        .store
        .turn_trace(
            sid.to_ascii_lowercase(),
            tid.to_ascii_lowercase(),
            before,
            revision,
        )
        .await?)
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
    let revision = if limit.is_some() && !in_flight {
        let ids = row
            .iterations
            .iter()
            .map(|it| &it["id"])
            .collect::<Vec<_>>();
        serde_json::to_vec(&ids)
            .ok()
            .map(|ids| vis_codec::etag::sha256_hex(&ids))
    } else {
        None
    };
    if !in_flight
        && fields["duration_ms"].as_i64() == Some(0)
        && let Some(start) = fields["created_at"].as_i64()
    {
        let end = row
            .iterations
            .iter()
            .filter_map(|it| it["finished_at"].as_i64())
            .max()
            .unwrap_or(start);
        if end > start {
            fields["duration_ms"] = json!(end.saturating_sub(start));
        }
    }
    let (elapsed, tokens) = row
        .iterations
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
    let (steps, len) = keep_steps(row.iterations, limit);
    if limit.is_some() {
        let start = len - steps.len();
        fields["iterations_offset"] = json!(start);
        fields["iterations_total"] = json!(len);
        if start > 0
            && let Some(revision) = revision
        {
            fields["trace_revision"] = json!(revision);
        }
    }
    if !in_flight {
        let last = steps.last().unwrap_or(&Value::Null);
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
    fields["iterations"] = json!(steps);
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
