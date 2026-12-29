//! The read-only history callbacks of an active session worker:
//! `read_session` returns an index with text handles, `read_text` reads one.
use serde::Serialize;
use serde_json::{Value, json};
use std::{
    collections::VecDeque,
    sync::Mutex,
    time::{Duration, Instant},
};
use vis_gateway_core::{
    ApiError, Gateway,
    history::{History, Query},
};
use vis_guest::{HostArguments, runtime::ToolBinding};

pub(super) const TOOL: &str = "session.read_session";
/// Hidden: `Text.read()` and large replies use it internally.
pub(super) const TEXT_TOOL: &str = "session.read_text";
const SELECTORS: &[&str] = &["session_id", "turn", "from_turn", "to_turn", "search"];
const USAGE: &str = "read_session takes id, turn, from_turn, to_turn and search.";
/// Replies larger than one tool result wait here for `read_text`.
const KEPT_REPLIES: usize = 8;
const KEEP: Duration = Duration::from_secs(600);

pub(super) fn binding() -> ToolBinding {
    vis_guest::runtime::services::binding(
        TOOL,
        &[],
        SELECTORS,
        "Read the history of this session, or of another by UUID or vis_session_id# marker.\n\
         read_session() lists turns with counts, request, answer and error. turn=N, or from_turn\n\
         and to_turn up to 10 turns, adds iterations and blocks; positions start at 1.\n\
         search=\"words\" lists matching lines.\n\
         Long texts are handles: print shows a preview, `await x.read()` gives the whole text.\n\
         A block lists its shells with their output; an iteration lists routing failures.",
    )
}

pub(super) fn text_binding() -> ToolBinding {
    vis_guest::runtime::services::binding(
        TEXT_TOOL,
        &["ref"],
        &["from", "session_id"],
        "Read one part of a read_session text handle.",
    )
}

fn bad(message: &str) -> ApiError {
    ApiError::new(400, "invalid-request", message.to_owned())
}

fn arguments(args: HostArguments) -> Result<(Option<String>, Query), ApiError> {
    let mut fields = args.kwargs.unwrap_or_default();
    let mut positional = args.args.into_iter();
    if let Some(id) = positional.next()
        && (positional.next().is_some() || fields.insert("session_id".into(), id).is_some())
    {
        return Err(bad("Pass the session id only once."));
    }
    if let Some(id) = fields.remove("id")
        && fields.insert("session_id".into(), id).is_some()
    {
        return Err(bad("Pass the session id only once."));
    }
    fields.retain(|_, v| !v.is_null());
    let mut query = Query::default();
    let mut id = None;
    for (key, value) in fields {
        let turn = || {
            value
                .as_i64()
                .ok_or_else(|| bad(&format!("{key} must be a turn number.")))
        };
        match key.as_str() {
            "session_id" => {
                id = Some(
                    value
                        .as_str()
                        .ok_or_else(|| bad("The session id must be a string."))?
                        .to_owned(),
                );
            }
            "turn" => query.turn = Some(turn()?),
            "from_turn" => query.from_turn = Some(turn()?),
            "to_turn" => query.to_turn = Some(turn()?),
            "search" => {
                query.search = Some(
                    value
                        .as_str()
                        .ok_or_else(|| bad("search must be text."))?
                        .to_owned(),
                );
            }
            _ => return Err(bad(USAGE)),
        }
    }
    Ok((id, query))
}

fn active(
    gw: &Gateway,
    actor: &str,
    activation: &str,
    manual: Option<&crate::store::guest_files::Active>,
) -> Result<(), ApiError> {
    let active = manual.map_or_else(
        || gw.services().turns.active_activation(actor, activation),
        |scope| {
            scope
                .invocation(actor)
                .is_some_and(|(run, _)| run.turn_id == activation)
        },
    );
    if active {
        Ok(())
    } else {
        Err(ApiError::new(
            409,
            "inactive-session",
            "Reading history requires an active session block.",
        ))
    }
}

struct Kept {
    token: String,
    actor: String,
    at: Instant,
    json: String,
}

static REPLIES: Mutex<VecDeque<Kept>> = Mutex::new(VecDeque::new());

fn replies() -> std::sync::MutexGuard<'static, VecDeque<Kept>> {
    REPLIES
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
}

/// What the model gets for a reply that `read_text` reads part by part.
#[derive(Serialize)]
struct KeptReply {
    #[serde(rename = "$reply")]
    reply: KeptText,
}

#[derive(Serialize)]
struct KeptText {
    r#ref: String,
    chars: usize,
}

/// A reply too large for one tool result becomes a handle that `read_text` reads.
fn keep(gw: &Gateway, actor: &str, reply: &History, bytes: usize) -> Result<Value, ApiError> {
    let json = vis_codec::json::to_string(reply)
        .map_err(|e| ApiError::new(500, "internal-error", e.to_string()))?;
    if json.len() <= bytes {
        return Ok(json!(reply));
    }
    let token =
        gw.ports().random.uuid().ok_or_else(|| {
            ApiError::new(500, "internal-error", "Cannot generate a reply handle.")
        })?;
    let chars = json.chars().count();
    let mut kept = replies();
    kept.retain(|row| row.at.elapsed() < KEEP);
    while kept.len() >= KEPT_REPLIES {
        kept.pop_front();
    }
    kept.push_back(Kept {
        token: token.clone(),
        actor: actor.to_owned(),
        at: Instant::now(),
        json,
    });
    Ok(json!(KeptReply {
        reply: KeptText {
            r#ref: format!("r:{token}"),
            chars,
        },
    }))
}

pub(super) async fn read(
    gw: &Gateway,
    actor: &str,
    activation: &str,
    manual: Option<&crate::store::guest_files::Active>,
    args: HostArguments,
) -> Result<Value, ApiError> {
    active(gw, actor, activation, manual)?;
    let (id, query) = arguments(args)?;
    let reply = vis_gateway_core::history::read(gw, actor, id.as_deref(), &query).await?;
    // A tool reply has its own byte limit, even when sent as a blob.
    let bytes = vis_guest::native::session_peer::wire::Limits::default().tool_result_bytes;
    keep(gw, actor, &reply, bytes)
}

pub(super) async fn read_text(
    gw: &Gateway,
    actor: &str,
    activation: &str,
    manual: Option<&crate::store::guest_files::Active>,
    args: HostArguments,
) -> Result<Value, ApiError> {
    active(gw, actor, activation, manual)?;
    let mut fields = args.kwargs.unwrap_or_default();
    let mut positional = args.args.into_iter();
    for key in ["ref", "from", "session_id"] {
        if let Some(value) = positional.next() {
            fields.insert(key.into(), value);
        }
    }
    let reference = fields
        .get("ref")
        .and_then(Value::as_str)
        .ok_or_else(|| bad("Pass the ref of a text handle."))?
        .to_owned();
    let from = fields
        .get("from")
        .filter(|v| !v.is_null())
        .map_or(Some(0), Value::as_u64)
        .and_then(|v| usize::try_from(v).ok())
        .ok_or_else(|| bad("from must be a whole number."))?;
    if let Some(token) = reference.strip_prefix("r:") {
        let kept = replies();
        let row = kept
            .iter()
            .find(|row| row.token == token && row.actor == actor && row.at.elapsed() < KEEP)
            .ok_or_else(|| {
                ApiError::new(
                    404,
                    "not-found",
                    "This reply is no longer kept. Call read_session again.",
                )
            })?;
        return Ok(json!(vis_gateway_core::history::part(&row.json, from)));
    }
    // A handle names no session; the reply it came from does.
    let target = fields
        .get("session_id")
        .and_then(Value::as_str)
        .unwrap_or(actor)
        .to_owned();
    let text = vis_gateway_core::history::read_text(gw, actor, &target, &reference, from).await?;
    Ok(json!(text))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn input(args: Value, kwargs: Value) -> HostArguments {
        serde_json::from_value(json!({"args": args, "kwargs": kwargs})).unwrap()
    }

    #[test]
    fn read_takes_id_turns_and_search_only() {
        let (id, query) = arguments(input(
            json!(["vis_session_id#abc"]),
            json!({"search": "x", "turn": 2, "to_turn": null}),
        ))
        .unwrap();
        assert_eq!(id.as_deref(), Some("vis_session_id#abc"));
        assert_eq!(query.search.as_deref(), Some("x"));
        assert_eq!((query.turn, query.to_turn), (Some(2), None));
        let (id, _) = arguments(input(json!([]), json!({"id": "s"}))).unwrap();
        assert_eq!(id.as_deref(), Some("s"));
        assert!(arguments(input(json!(["a"]), json!({"session_id": "b"}))).is_err());
        assert!(arguments(input(json!([]), json!({"turn": "2"}))).is_err());
        let error = arguments(input(json!([]), json!({"view": 1}))).unwrap_err();
        assert_eq!(error.envelope()["error"]["message"], USAGE);
    }
}
