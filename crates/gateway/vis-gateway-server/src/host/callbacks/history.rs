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
    "text_offset",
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
         usage: session totals. logs: list files or pass log, offset, limit.\n\
         A page that would be too large comes back smaller: follow next_offset. A single long\n\
         text pages with text_offset=page[\"text_next_offset\"] while it is not null.",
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
                (
                    "turn" | "iteration" | "block" | "offset" | "limit" | "text_offset",
                    Value::Number(value),
                ) => value.to_string(),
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
    let (id, mut fields) = arguments(args)?;
    let text_offset = fields
        .remove("text_offset")
        .map_or(Ok(0), |value| value.parse::<usize>())
        .map_err(|_| {
            ApiError::new(
                400,
                "invalid-request",
                "text_offset must be a whole number.",
            )
        })?;
    // A tool reply has its own byte limit, even when sent as a blob.
    let bytes = vis_guest::native::session_peer::wire::Limits::default().tool_result_bytes;
    loop {
        let page = vis_gateway_core::read_agent_history(gw, actor, id.as_deref(), &fields).await?;
        if size(&page) <= bytes && text_offset == 0 {
            return Ok(page);
        }
        // Fewer turns, iterations, matches or answer characters per page; the
        // page's own next_offset points at the rest.
        let limit = fields.get("limit").and_then(|v| v.parse::<i64>().ok());
        let shown = limit.unwrap_or(DEFAULT_LIMIT);
        if size(&page) > bytes && shown > 1 && text_offset == 0 {
            fields.insert("limit".into(), (shown / 2).max(1).to_string());
            continue;
        }
        return window(page, text_offset, bytes);
    }
}

/// The page size `read_session` uses when a call gives no limit.
const DEFAULT_LIMIT: i64 = 6;
/// Texts longer than this are paged by `text_offset`; shorter ones stay whole.
const LONG_TEXT: usize = 2000;

fn size(page: &Value) -> usize {
    serde_json::to_vec(page).map_or(usize::MAX, |data| data.len())
}

/// Show each long text from `offset` in the widest window that fits `bytes`.
/// `text_next_offset` names the next window while any long text goes on.
fn window(page: Value, offset: usize, bytes: usize) -> Result<Value, ApiError> {
    let mut width = LONG_TEXT.max(bytes);
    loop {
        let mut shown = page.clone();
        let mut more = false;
        slice(&mut shown, offset, width, &mut more);
        if let Some(map) = shown.as_object_mut() {
            map.insert("text_offset".into(), offset.into());
            map.insert(
                "text_next_offset".into(),
                more.then(|| offset + width).into(),
            );
        }
        if size(&shown) <= bytes {
            return Ok(shown);
        }
        if width <= 64 {
            return Err(ApiError::new(
                413,
                "history-too-large",
                "This history page holds too many texts. Select one turn and iteration.",
            ));
        }
        width /= 2;
    }
}

fn slice(value: &mut Value, offset: usize, width: usize, more: &mut bool) {
    match value {
        Value::String(text) if text.chars().count() > LONG_TEXT => {
            let count = text.chars().count();
            *more |= offset + width < count;
            *text = text.chars().skip(offset).take(width).collect();
        }
        Value::Array(items) => items.iter_mut().for_each(|v| slice(v, offset, width, more)),
        Value::Object(map) => map.values_mut().for_each(|v| slice(v, offset, width, more)),
        _ => {}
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

    // User report: view="blocks" with turn and iteration failed with
    // "History is too large", the same hint it gave.
    #[test]
    fn long_texts_page_by_text_offset_and_lose_nothing() {
        let output: String = (0..30_000)
            .map(|i| char::from(b'a' + (i % 26) as u8))
            .collect();
        let page = json!({"turn": 6, "id": "x".repeat(100), "output": output.clone()});
        let mut read = String::new();
        let mut offset = 0;
        loop {
            let shown = window(page.clone(), offset, 8000).unwrap();
            assert!(size(&shown) <= 8000);
            assert_eq!(shown["turn"], 6);
            assert_eq!(shown["id"], "x".repeat(100));
            read.push_str(shown["output"].as_str().unwrap());
            match shown["text_next_offset"].as_u64() {
                Some(next) => offset = usize::try_from(next).unwrap(),
                None => break,
            }
        }
        assert_eq!(read, output);
        let many = json!(vec!["y".repeat(LONG_TEXT); 400]);
        assert_eq!(window(many, 0, 1000).unwrap_err().status, 413);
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
