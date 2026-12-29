//! The read-only history callbacks of an active session worker:
//! `read_session` returns an index with text handles, `read_text` reads one.
use super::session_peer::{Frame, Output};
use serde::{Deserialize, Deserializer, Serialize};
use serde_json::Value;
use std::{
    collections::VecDeque,
    sync::Mutex,
    time::{Duration, Instant},
};
use vis_contract::{foreign, history::HistoryText, open::Object};
use vis_gateway_core::{
    ApiError, Gateway,
    history::{History, Query},
};

/// Replies larger than one tool result wait here for `read_text`.
const KEPT_REPLIES: usize = 8;
const KEEP: Duration = Duration::from_secs(600);

fn bad(message: &str) -> ApiError {
    ApiError::new(400, "invalid-request", message.to_owned())
}

/// An argument as the model wrote it. A null counts as absent.
#[derive(Default)]
enum Argument<T> {
    #[default]
    Absent,
    Given(T),
    /// JSON of another type. The refusal names the argument.
    Wrong,
}

impl<'de, T: Deserialize<'de>> Deserialize<'de> for Argument<T> {
    fn deserialize<D: Deserializer<'de>>(from: D) -> Result<Self, D::Error> {
        let given = Option::<Value>::deserialize(from)?;
        Ok(given.map_or(Self::Absent, |value| {
            T::deserialize(value).map_or(Self::Wrong, Self::Given)
        }))
    }
}

impl<T> Argument<T> {
    fn read(self, fault: &str) -> Result<Option<T>, ApiError> {
        match self {
            Self::Absent => Ok(None),
            Self::Given(value) => Ok(Some(value)),
            Self::Wrong => Err(bad(fault)),
        }
    }
}

/// The arguments of `read_session`.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Selection {
    session_id: Argument<String>,
    turn: Argument<i64>,
    from_turn: Argument<i64>,
    to_turn: Argument<i64>,
    search: Argument<String>,
}

impl Selection {
    /// The session, or the one that asks, and what to read of it.
    fn read(args: Object) -> Result<(Option<String>, Query), ApiError> {
        let Self {
            session_id,
            turn,
            from_turn,
            to_turn,
            search,
        } = foreign::view(args);
        let query = Query {
            turn: turn.read("turn must be a turn number.")?,
            from_turn: from_turn.read("from_turn must be a turn number.")?,
            to_turn: to_turn.read("to_turn must be a turn number.")?,
            search: search.read("search must be text.")?,
        };
        let session_id = session_id.read("The session id must be a string.")?;
        Ok((session_id, query))
    }
}

/// The arguments of `read_text`.
#[derive(Default, Deserialize)]
#[serde(default)]
struct Part {
    #[serde(rename = "ref", deserialize_with = "foreign::filled")]
    reference: Option<String>,
    from: Argument<usize>,
    #[serde(deserialize_with = "foreign::filled")]
    session_id: Option<String>,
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
pub(super) fn keep(
    gw: &Gateway,
    actor: &str,
    reply: &History,
    frame: Frame,
) -> Result<Output, ApiError> {
    // A tool reply has its own byte limit, even when sent as a blob.
    let bytes = vis_tools::worker::host::session_peer::wire::Limits::default().tool_result_bytes;
    let json = vis_codec::json::to_string(reply)
        .map_err(|e| ApiError::new(500, "internal-error", e.to_string()))?;
    if json.len() <= bytes {
        return frame.write(reply);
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
    drop(kept);
    frame.write(&KeptReply {
        reply: KeptText {
            r#ref: format!("r:{token}"),
            chars,
        },
    })
}

pub(super) async fn read(
    gw: &Gateway,
    actor: &str,
    activation: &str,
    manual: Option<&crate::store::guest_files::Active>,
    args: Object,
) -> Result<History, ApiError> {
    active(gw, actor, activation, manual)?;
    let (id, query) = Selection::read(args)?;
    vis_gateway_core::history::read(gw, actor, id.as_deref(), &query).await
}

pub(super) async fn read_text(
    gw: &Gateway,
    actor: &str,
    activation: &str,
    manual: Option<&crate::store::guest_files::Active>,
    args: Object,
) -> Result<HistoryText, ApiError> {
    active(gw, actor, activation, manual)?;
    let Part {
        reference,
        from,
        session_id,
    } = foreign::view(args);
    let reference = reference.ok_or_else(|| bad("Pass the ref of a text handle."))?;
    let from = from.read("from must be a whole number.")?.unwrap_or(0);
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
        return Ok(vis_gateway_core::history::part(&row.json, from));
    }
    // A handle names no session; the reply it came from does.
    let target = session_id.as_deref().unwrap_or(actor);
    vis_gateway_core::history::read_text(gw, actor, target, &reference, from).await
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn read_takes_a_session_turns_and_a_search() {
        let read = |args| Selection::read(foreign::view(args));
        let (id, query) = read(json!({
            "session_id": "vis_session_id#abc", "search": "x", "turn": 2, "to_turn": null
        }))
        .unwrap();
        assert_eq!(id.as_deref(), Some("vis_session_id#abc"));
        assert_eq!(query.search.as_deref(), Some("x"));
        assert_eq!((query.turn, query.to_turn), (Some(2), None));
        for wrong in [
            json!({"turn":"2"}),
            json!({"search":1}),
            json!({"session_id":1}),
        ] {
            assert!(read(wrong).is_err());
        }
    }
}
