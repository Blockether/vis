//! The read-only history callback of an active session worker.
use serde_json::Value;
use std::collections::BTreeMap;
use vis_gateway_core::{ApiError, Gateway};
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
        "Read history for this session or pass a UUID or vis_session_id# marker.\n\
         index (default): list turns. read_session(turn=1) returns the answer and error previews in turn.iterations.\n\
         read_session(view=\"blocks\", turn=1, iteration=2): code and output. Optional block. Positions start at 1.\n\
         limit and offset (0, then next_offset) page turns, iterations within a selected turn in blocks, or search matches.\n\
         usage: session totals. logs: list files or pass log, offset, limit.",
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
    let page = vis_gateway_core::read_agent_history(gw, actor, id.as_deref(), &fields).await?;
    // A tool reply has its own byte limit, even when sent as a blob.
    fit(
        page,
        vis_guest::native::session_peer::wire::Limits::default().tool_result_bytes,
    )
}

/// Halve the longest text until the page fits the reply limit, so a read never
/// fails on size. A shortened page carries `truncated: true`.
fn fit(mut page: Value, bytes: usize) -> Result<Value, ApiError> {
    const MARK: &str = "… [cut to fit]";
    loop {
        let size = serde_json::to_vec(&page).map_or(usize::MAX, |data| data.len());
        if size <= bytes {
            return Ok(page);
        }
        let text = longest(&mut page)
            .filter(|text| text.chars().count() > 2 * MARK.len())
            .ok_or_else(|| ApiError::new(413, "history-too-large", "History page is too large."))?;
        let keep = text.chars().count() / 2;
        let cut = text
            .char_indices()
            .nth(keep)
            .map_or(text.len(), |(at, _)| at);
        text.truncate(cut);
        text.push_str(MARK);
        if let Some(map) = page.as_object_mut() {
            map.insert("truncated".into(), Value::Bool(true));
        }
    }
}

fn longest(value: &mut Value) -> Option<&mut String> {
    match value {
        Value::String(text) => Some(text),
        Value::Array(items) => items.iter_mut().filter_map(longest).max_by_key(|t| t.len()),
        Value::Object(map) => map.values_mut().filter_map(longest).max_by_key(|t| t.len()),
        _ => None,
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
    // User report: view="blocks" with turn and iteration failed with
    // "History is too large", the same hint it gave.
    #[test]
    fn large_pages_shrink_to_fit_instead_of_failing() {
        let small = json!({"code": "print(1)"});
        assert_eq!(fit(small.clone(), 1000).unwrap(), small);
        let page = json!({"code": "x".repeat(5000), "output": "y".repeat(20000), "turn": 6});
        let fitted = fit(page, 4000).unwrap();
        assert!(serde_json::to_vec(&fitted).unwrap().len() <= 4000);
        assert_eq!(fitted["truncated"], true);
        assert_eq!(fitted["turn"], 6);
        assert!(fitted["output"].as_str().unwrap().ends_with("[cut to fit]"));
        assert_eq!(fit(json!(vec![1; 100]), 10).unwrap_err().status, 413);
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
