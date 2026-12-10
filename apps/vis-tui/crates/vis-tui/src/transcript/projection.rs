//! Display projection of the retained and live turns selected by App state.

use serde_json::{Value, json};
use time::{OffsetDateTime, UtcOffset, macros::format_description};

use crate::state::{
    SessionState, Turn, TurnStatus,
    iteration::{Form, IterationEntry, IterationStatus},
};

use super::{
    Bubble, markdown_content,
    model::{nonblank, text},
};

pub(super) fn session_bubbles(
    session: &SessionState,
    offset: UtcOffset,
    pictures: &std::collections::BTreeMap<String, Option<crate::media::saved_picture::Picture>>,
    now_ms: u64,
) -> Vec<Bubble> {
    session
        .transcript_turns_for_view()
        .iter()
        .enumerate()
        .filter(|(_, turn)| turn.status != TurnStatus::Deleted)
        .flat_map(|(i, turn)| turn_bubbles(turn, session, offset, pictures, i, now_ms))
        .collect()
}

fn form(form: &Form) -> Value {
    let mut row = form.display.clone();
    row.extend([
        ("position".into(), json!(form.position)),
        ("scope".into(), json!(form.scope)),
        ("code".into(), json!(form.code)),
        ("stdout".into(), json!(form.stdout)),
        ("error".into(), json!(form.error)),
        ("activity".into(), json!(form.activity)),
        ("duration_ms".into(), json!(form.duration_ms)),
        ("started_at_ms".into(), json!(form.started_at_ms)),
        ("is_success".into(), json!(form.success)),
        (
            "is_running".into(),
            json!(form.started_at_ms.is_some() && form.success.is_none()),
        ),
        ("silent".into(), json!(form.silent)),
    ]);
    Value::Object(row)
}

pub(super) fn iteration(entry: &IterationEntry) -> Value {
    let status = match entry.status {
        IterationStatus::Ok => "ok",
        IterationStatus::Running => "running",
        IterationStatus::Error => "error",
        IterationStatus::Cancelled => "cancelled",
        IterationStatus::Timeout => "timeout",
    };
    let output = markdown_content(&entry.presentation);
    let assistant_prose = nonblank(&output)
        .or(entry.assistant_prose.as_deref())
        .or_else(|| {
            entry
                .forms
                .is_empty()
                .then_some(entry.content_stream.as_deref())
                .flatten()
        });
    let errors: Vec<_> = entry
        .error
        .iter()
        .filter(|error| {
            !entry.forms.iter().any(|f| {
                f.error.as_ref() == Some(*error)
                    && (f.code.as_deref().and_then(nonblank).is_some()
                        || f.stdout.as_deref().and_then(nonblank).is_some())
            })
        })
        .collect();
    json!({
        "id": entry.id, "position": entry.position, "scope": entry.scope,
        "thinking": entry.thinking, "assistant_prose": assistant_prose,
        "forms": entry.forms.iter().map(form).collect::<Vec<_>>(),
        "status": status, "duration_ms": entry.duration_ms,
        "errors": errors, "provider_fallbacks": entry.provider_fallbacks,
        "progress": entry.progress.as_ref().map(|p| &p.data),
        "user_input": entry.user_input, "attachments": entry.attachments,
        "run": entry.run,
    })
}

fn date(ms: Option<u64>, offset: UtcOffset) -> Option<String> {
    OffsetDateTime::from_unix_timestamp_nanos(i128::from(ms?) * 1_000_000)
        .ok()?
        .to_offset(offset)
        .format(format_description!(
            "[day]/[month]/[year], [hour]:[minute]:[second]"
        ))
        .ok()
}

fn request(
    turn: &Turn,
    pictures: &std::collections::BTreeMap<String, Option<crate::media::saved_picture::Picture>>,
) -> String {
    let mut request = turn
        .request_preview
        .clone()
        .unwrap_or_else(|| turn.request.clone());
    let mut image_number = 0;
    for (i, item) in turn
        .attachments
        .iter()
        .enumerate()
        .filter(|(_, item)| item["source"] == "user")
    {
        let name = text(item, "filename");
        let n = i + 1;
        let media = text(item, "media_type");
        if media.starts_with("image/")
            && let Some(picture) = item["id"]
                .as_str()
                .and_then(|id| pictures.get(id))
                .and_then(Option::as_ref)
        {
            image_number += 1;
            request.push_str(&picture.fence(image_number, name));
            continue;
        }
        let token = if media.starts_with("image/") {
            "Image"
        } else {
            "Attachment"
        };
        if !request.is_empty() {
            request.push_str("\n\n");
        }
        request.push_str(&format!("[{token} #{n}: {name}]"));
        if let Some(words) = nonblank(text(item, "transcription")) {
            request.push_str(&format!(
                "\n\n{}",
                super::prose::fence(words, "vis-transcript")
            ));
        }
    }
    request
}

fn turn_bubbles(
    turn: &Turn,
    session: &SessionState,
    offset: UtcOffset,
    pictures: &std::collections::BTreeMap<String, Option<crate::media::saved_picture::Picture>>,
    index: usize,
    now_ms: u64,
) -> Vec<Bubble> {
    let id = turn
        .id
        .as_deref()
        .or(turn.client_id.as_deref())
        .map_or_else(|| format!("pending-{index}"), str::to_owned);
    let status = if turn.wire["prior_outcome"] == "cancelled" {
        TurnStatus::Cancelled
    } else {
        turn.status
    };
    let mut user = Bubble::user(format!("{id}:user"), request(turn, pictures));
    user.position = turn.position.filter(|n| *n > 0);
    user.time = date(turn.created_ms, offset);
    user.request_kind = turn.request_kind.clone().unwrap_or_default();
    user.council = turn.council.clone().unwrap_or_default();
    let mut assistant = Bubble::assistant(id, markdown_content(&turn.content));
    assistant.session = turn.id.as_ref().map(|_| session.id.clone());
    assistant.position = user.position;
    assistant.request_kind = user.request_kind.clone();
    assistant.council = user.council.clone();
    assistant.time =
        date(turn.wire["client_completed_at"].as_u64(), offset).or_else(|| user.time.clone());
    assistant.agent_name = nonblank(&session.summary.agent_name)
        .unwrap_or("Vis")
        .to_owned();
    assistant.status = match status {
        TurnStatus::Running => "running",
        TurnStatus::Queued => "queued",
        TurnStatus::Completed => "completed",
        TurnStatus::Failed => "failed",
        TurnStatus::Cancelled => "cancelled",
        TurnStatus::Sent => "sent",
        TurnStatus::Deleted => "deleted",
    }
    .into();
    if turn.parked {
        // The reference keeps the turn pending until its stored result arrives.
        assistant.status = "running".into();
    }
    assistant.team = super::team::Team::for_turn(&turn.wire, &assistant.id, &session.team, now_ms);
    assistant.iterations = turn.trace.iter().map(iteration).collect();
    assistant.error = super::model::turn_error(&turn.content, turn.wire.get("error"));
    if status == TurnStatus::Running {
        assistant.progress = Some(std::sync::Arc::new(super::status::LiveProgress::turn(
            turn,
            &assistant.agent_name,
            turn.status == TurnStatus::Running && session.cancelling(),
        )));
    }
    if status == TurnStatus::Cancelled {
        assistant.error = Value::Null;
    } else if status.is_terminal() && !turn.is_command() && !turn.parked {
        assistant.meta = meta(&turn.wire);
    }
    if status == TurnStatus::Queued {
        user.status = "queued".to_owned();
        vec![user]
    } else {
        vec![user, assistant]
    }
}

fn human_count(count: u64) -> String {
    let (unit, scale) = match count {
        0..1000 => return count.to_string(),
        1000..1_000_000 => ('k', 100),
        _ => ('M', 100_000),
    };
    let tenths = count / scale + u64::from(count % scale >= scale / 2);
    if tenths.is_multiple_of(10) {
        format!("{}{unit}", tenths / 10)
    } else {
        format!("{}.{}{unit}", tenths / 10, tenths % 10)
    }
}

fn meta(row: &Value) -> String {
    if let Some(summary) = nonblank(text(row, "meta_summary")) {
        return summary.to_owned();
    }
    let mut parts = Vec::new();
    let model = nonblank(text(row, "model")).or_else(|| nonblank(text(&row["cost"], "model")));
    let provider =
        nonblank(text(row, "provider")).or_else(|| nonblank(text(&row["cost"], "provider")));
    if let Some(model) = model {
        let model = model.replace('/', "-");
        parts.push(provider.map_or_else(
            || model.clone(),
            |p| format!("{}/{model}", p.trim_start_matches(':')),
        ));
    }
    let n = |persisted: &str, live: &str| {
        row[persisted]
            .as_u64()
            .or_else(|| row["tokens"][live].as_u64())
            .unwrap_or_default()
    };
    let (input, output) = (n("input_tokens", "input"), n("output_tokens", "output"));
    if input > 0 || output > 0 {
        let mut slot = format!("{}→{}", human_count(input), human_count(output));
        let cached = n("input_cache_read_tokens", "cached");
        if cached > 0 {
            slot.push_str(&format!(" (cached {})", human_count(cached)));
        }
        parts.push(slot);
    }
    if let Some(rate) = row["tokens_per_second"].as_f64().filter(|rate| *rate > 0.0) {
        parts.push(format!("{rate:.1} tok/s"));
    }
    if let Some(cost) = row["total_cost"]
        .as_f64()
        .or_else(|| row["cost"].as_f64())
        .or_else(|| row["cost"]["total_cost"].as_f64())
        .filter(|cost| *cost > 0.0)
    {
        parts.push(format!(
            "~${cost:.places$}",
            places = if cost >= 1.0 {
                2
            } else if cost >= 0.0001 {
                4
            } else {
                6
            }
        ));
    }
    if let Some(ms) = row["duration_ms"].as_u64() {
        parts.push(match ms {
            0 => "<1ms".to_owned(),
            1..60_000 => super::model::duration(ms),
            _ => format!("{}m {}s", ms / 60_000, ms / 1000 % 60),
        });
    }
    parts.join("  ·  ")
}
