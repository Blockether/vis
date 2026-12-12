//! The read-only history callback of an active session worker.
use serde_json::Value;
use std::collections::BTreeMap;
use vis_core::{ApiError, Gateway};
use vis_guest::{HostArguments, runtime::ToolBinding};

pub(super) const TOOL: &str = "session.read_session";
const SELECTORS: &[&str] = &[
    "session_id",
    "view",
    "search",
    "turn",
    "iteration",
    "block",
    "offset",
    "limit",
    "log",
];

pub(super) fn binding() -> ToolBinding {
    vis_guest::runtime::services::binding(
        TOOL,
        &[],
        SELECTORS,
        "Read saved session history. Omit session_id for this session, or pass its UUID or vis_session_id# marker.\n\n\
         Start with index (default): list turns. For failures, read_session(turn=1) gives the answer and \
         turn.iterations with error previews. Turn, iteration and block start at 1. \
         Use view=\"blocks\", turn=1, iteration=2 for code, output and errors (optional block). \
         In blocks with turn but no iteration, offset and limit page iterations in transcript.turns[0].iterations. \
         Without turn they page turns. With search they page matches in index or blocks. \
         Offset starts at 0; continue with next_offset. Other views: usage (whole session), \
         logs (log, offset, limit).",
    )
}

type Arguments = (Option<String>, BTreeMap<String, String>);

fn arguments(args: HostArguments) -> Result<Arguments, ApiError> {
    let bad = |msg: &str| ApiError::new(400, "invalid-request", msg.to_owned());
    let mut fields = args.kwargs.unwrap_or_default();
    let mut positional = args.args.into_iter();
    if let Some(id) = positional.next()
        && (positional.next().is_some() || fields.insert("session_id".into(), id).is_some())
    {
        return Err(bad("Pass session_id only once."));
    }
    fields.retain(|_, v| !v.is_null());
    let id = fields
        .remove("session_id")
        .map(|v| {
            v.as_str()
                .map(str::to_owned)
                .ok_or_else(|| bad("session_id must be a session ID."))
        })
        .transpose()?;
    let fields = fields
        .into_iter()
        .map(|(key, value)| {
            let value = match (key.as_str(), value) {
                ("search" | "view" | "log", Value::String(value)) => value,
                ("turn" | "iteration" | "block" | "offset" | "limit", Value::Number(value)) => {
                    value.to_string()
                }
                _ => return Err(bad(&format!("Invalid read_session selector: {key}."))),
            };
            Ok((key, value))
        })
        .collect::<Result<BTreeMap<_, _>, _>>()?;
    if let Some(view) = fields.get("view") {
        match view.trim() {
            "index" | "blocks" | "logs" => (),
            "usage" if !fields.contains_key("turn") => (),
            "usage" => return Err(bad("Use view=\"usage\" without turn for session totals.")),
            _ => {
                return Err(bad(
                    "Use index, blocks, usage or logs. For errors, use read_session(turn=1).",
                ));
            }
        }
    }
    Ok((id, fields))
}

pub(super) async fn read(
    gw: &Gateway,
    actor: &str,
    activation: &str,
    manual: Option<&crate::store::guest_files::Active>,
    args: HostArguments,
) -> Result<Value, ApiError> {
    let active = manual.map_or_else(
        || gw.services().turns.active_activation(actor, activation),
        |scope| {
            scope
                .invocation(actor)
                .is_some_and(|(run, _)| run.turn_id == activation)
        },
    );
    if !active {
        return Err(ApiError::new(
            409,
            "inactive-session",
            "Reading history requires an active session block.",
        ));
    }
    let (id, fields) = arguments(args)?;
    let page = vis_core::read_agent_history(gw, actor, id.as_deref(), &fields).await?;
    // A tool reply has its own byte limit, even when sent as a blob.
    check_size(
        &page,
        vis_guest::native::session_peer::wire::Limits::default().tool_result_bytes,
    )?;
    Ok(page)
}

fn check_size(page: &Value, bytes: usize) -> Result<(), ApiError> {
    if serde_json::to_vec(page).is_ok_and(|data| data.len() <= bytes) {
        Ok(())
    } else {
        Err(ApiError::new(
            413,
            "history-too-large",
            "History is too large. Use view=\"blocks\" with turn and iteration, or narrow the search.",
        ))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn history_omits_unset_optional_selectors() {
        let input =
            serde_json::from_value(json!({"args":[],"kwargs":{"offset":null,"limit":5}})).unwrap();
        let (_, fields) = arguments(input).unwrap();
        assert!(!fields.contains_key("offset"));
        assert_eq!(fields["limit"], "5");
    }

    #[test]
    fn large_pages_return_an_error_before_the_frame_is_written() {
        let page = json!("one");
        assert!(check_size(&page, 5).is_ok());
        assert_eq!(check_size(&page, 4).unwrap_err().status, 413);
    }

    #[test]
    fn read_targets_and_selectors_are_data_only() {
        let input = |args: Value, kwargs: Value| {
            serde_json::from_value(json!({"args":args,"kwargs":kwargs})).unwrap()
        };
        let (target, fields) = arguments(input(
            json!(["vis_session_id#abc"]),
            json!({"search":"x&view=logs", "turn":2}),
        ))
        .unwrap();
        assert_eq!(target.as_deref(), Some("vis_session_id#abc"));
        assert_eq!(fields["search"], "x&view=logs");
        assert_eq!(fields["turn"], "2");
        assert!(arguments(input(json!(["a"]), json!({"session_id":"b"}))).is_err());
        assert!(arguments(input(json!([]), json!({"route":"/v1/settings"}))).is_err());
        assert!(arguments(input(json!([]), json!({"limit":false}))).is_err());
        assert!(arguments(input(json!([]), json!({"view":"diagnosis"}))).is_err());
    }
}
