//! Match the source namespace for an unchanged API-key Messages request.
//!
//! The stored namespace uses a tagged text form. In the runtime tool schema,
//! field names are keywords, but the parameter name in `properties` is a string.

use super::*;
use vis_codec::etag::sha256_hex;
use vis_providers::canonical::ToolChoice;

pub(super) fn namespace(
    request: &CanonicalRequest,
    facts: &ProviderFacts,
    style: ApiStyle,
    key: &str,
) -> Option<Namespace> {
    if style != ApiStyle::Messages
        || facts.provider != "anthropic"
        || facts.anthropic_identity.is_some()
        || facts.responses_path.is_some()
        || facts.anthropic_auto_cache
        || facts.disable_explicit_cache
        || facts.strip_additional_properties
        || facts.headers.get("x-api-key").map(String::as_str) != Some(key)
        || facts.headers.keys().any(|name| {
            let name = name.to_ascii_lowercase();
            name == "authorization"
                || ["account", "organization", "project"]
                    .iter()
                    .any(|tag| name.contains(tag))
        })
        || facts.extra_body.contains_key("prompt_cache_key")
        || key.is_empty()
        || key.contains("sk-ant-oat")
        || request.cache_account.is_some()
        || request.tool_choice != ToolChoice::Auto
    {
        return None;
    }
    let fixed = fixed_prefix(request)?;
    // Before routing, the pin copies the session key into the body options.
    // The Messages encoder strips that option from the HTTP body.
    let cache_key = string(request.cache_key.as_deref()?)?;
    let identity = map(&[
        ("account-headers", seq("")),
        ("api-key", string(key)?),
        ("cache-key", cache_key.clone()),
        ("prompt-cache-key", cache_key),
    ]);
    let policy = map(&[
        ("strategy", keyword("explicit-breakpoints")),
        ("system-anchor", keyword("last-shared-system")),
        ("transcript-anchors", "3".into()),
        ("ttl", keyword("1h")),
        ("version", "2".into()),
    ]);
    let fixed_prefix_weight = fixed.encode_utf16().count() as u64;
    let material = map(&[
        ("adapter-generation", "1".into()),
        ("api-style", keyword("anthropic")),
        ("base-url", string(&facts.base_url)?),
        ("cache-namespace", identity),
        ("fixed-prefix", fixed),
        ("model", string(&request.model)?),
        ("prompt-cache-policy", policy),
        ("provider-id", keyword(&facts.provider)),
        ("responses-path", "nil".into()),
        ("tokenizer", "nil".into()),
    ]);
    Some(Namespace {
        id: format!("pcctx-v1-{}", sha256_hex(material.as_bytes())),
        fixed_prefix_weight,
    })
}

fn fixed_prefix(request: &CanonicalRequest) -> Option<String> {
    if request.tools.is_empty() {
        return Some(seq(""));
    }
    let mut wires = String::new();
    for tool in &request.tools {
        if !wires.is_empty() {
            wires.push(' ');
        }
        wires.push_str(&runtime_tool(tool)?);
    }
    Some(seq(&format!(
        "{} {}",
        seq(&format!("{} {}", keyword("tools"), seq(&wires))),
        seq(&format!(
            "{} {}",
            keyword("tool-choice"),
            map(&[("type", "\"auto\"".into())])
        ))
    )))
}

fn runtime_tool(tool: &vis_providers::canonical::ToolDefinition) -> Option<String> {
    let param = tool.schema["required"].as_array()?;
    let [param] = param.as_slice() else {
        return None;
    };
    let param = param.as_str()?;
    if tool.schema
        != json!({"type":"object","properties":{(param):{"type":"string"}},
                  "required":[param],"additionalProperties":false})
    {
        return None;
    }
    let properties = format!(
        "[:map [[{} {}]]]",
        string(param)?,
        map(&[("type", "\"string\"".into())]),
    );
    let schema = map(&[
        ("additionalProperties", "false".into()),
        ("properties", properties),
        ("required", seq(&string(param)?)),
        ("type", "\"object\"".into()),
    ]);
    Some(map(&[
        ("description", string(tool.description.as_deref()?)?),
        ("input_schema", schema),
        ("name", string(&tool.name)?),
    ]))
}

fn map(entries: &[(&str, String)]) -> String {
    use std::fmt::Write as _;
    // These keys are static ASCII keywords, in source printer order.
    debug_assert!(
        entries
            .windows(2)
            .all(|pair| matches!(pair, [a, b] if a.0 < b.0))
    );
    let mut out = "[:map [".to_owned();
    for (index, (key, value)) in entries.iter().enumerate() {
        if index != 0 {
            out.push(' ');
        }
        let _ = write!(out, "[[:keyword nil \"{key}\"] {value}]");
    }
    out.push_str("]]");
    out
}

fn seq(items: &str) -> String {
    format!("[:seq [{items}]]")
}

fn keyword(value: &str) -> String {
    format!("[:keyword nil \"{value}\"]")
}

fn string(value: &str) -> Option<String> {
    // JSON and the stored text printer agree on these escapes. Leave other
    // control characters cold rather than guessing the source printer output.
    if value
        .chars()
        .any(|c| c < ' ' && !matches!(c, '\t' | '\r' | '\n' | '\x08' | '\x0c'))
    {
        return None;
    }
    Some(json!(value).to_string())
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::Value;
    use std::rc::Rc;
    use vis_codec::storage::{StoredValue, unpack};
    use vis_engine::{driver::Run, transcript::text_message};
    use vis_providers::canonical::{CacheTtl, ToolDefinition};

    fn fixture_json(value: StoredValue) -> Value {
        match value {
            StoredValue::Null => Value::Null,
            StoredValue::Bool(value) => value.into(),
            StoredValue::Integer(value) => value.into(),
            StoredValue::String(value) | StoredValue::Keyword(None, value) => value.into(),
            StoredValue::Keyword(Some(ns), value) => format!("{ns}/{value}").into(),
            StoredValue::Vector(values) => values.into_iter().map(fixture_json).collect(),
            StoredValue::Map(values) => Value::Object(
                values
                    .into_iter()
                    .map(|(key, value)| {
                        (
                            fixture_json(key).as_str().unwrap().to_owned(),
                            fixture_json(value),
                        )
                    })
                    .collect(),
            ),
            _ => panic!("Unexpected type in the pinned cache fixture."),
        }
    }

    #[test]
    fn carries_the_pinned_writer_row_only_for_an_exact_request() {
        let frame = include_bytes!("../../../tests/fixtures/pinned-cache-row.bin");
        let row = fixture_json(unpack(frame, 8192).unwrap());
        let prior = Rc::new(Checkpoint::from_stored(&row).unwrap());
        let stable = text_message(Role::System, "Shared rules.");
        let input = text_message(Role::User, "Turn two.");
        let messages = vec![
            stable,
            text_message(Role::User, "Canonical history."),
            input,
        ];
        let key = "scripted-only";
        let facts = ProviderFacts {
            provider: prior.route.provider.clone(),
            base_url: "https://cache.fixture.invalid/v1".into(),
            headers: [("x-api-key".into(), key.into())].into(),
            ..ProviderFacts::default()
        };
        let pending = Pending {
            prior: Some(prior.clone()),
            turn_position: 2,
            stable_count: 1,
            history_end: 2,
            base: CanonicalRequest {
                messages: messages[..2].to_vec(),
                ..CanonicalRequest::default()
            }
            .into(),
            standing: prior.standing_ctx.clone(),
        };
        let mut call = CallRequest {
            run: Run {
                run_id: "run".into(),
                session_id: "session".into(),
                turn_id: "turn".into(),
            },
            iteration: 0,
            route: None,
            attempt: 0,
            request: CanonicalRequest {
                model: prior.route.model.clone(),
                messages,
                tools: vec![ToolDefinition {
                    name: "evaluate".into(),
                    description: Some("Evaluate a source line: \"quoted\".".into()),
                    schema: json!({"type":"object","properties":{"command":{"type":"string"}},
                                   "required":["command"],"additionalProperties":false}),
                }],
                cache_key: Some("fixture-cache".into()),
                ..CanonicalRequest::default()
            }
            .into(),
            extra_body: None,
            reasoning_default: serde_json::Value::Null,
            standing_context: None,
            turn_features: None,
            cache: Some(Box::new(pending)),
            history: None,
        };
        let prepare = |call: &CallRequest, facts: &ProviderFacts, key| {
            super::super::prepare(call, &call.request, facts, ApiStyle::Messages, 1500, key)
                .unwrap()
                .request
                .into_owned()
                .messages
        };
        assert_eq!(
            namespace(&call.request, &facts, ApiStyle::Messages, key),
            Some(prior.prompt_cache_context.clone())
        );
        let carried = prepare(&call, &facts, Some(key));
        assert_eq!(&carried[..2], &prior.messages);
        assert_eq!(carried[1].parts[0].cache, Some(CacheTtl::OneHour));
        assert_eq!(&carried[2..3], &prior.completed_turn.canonical_tail);
        assert_eq!(carried[3], call.request.messages[2]);

        let mut changed = facts.clone();
        changed
            .headers
            .insert("x-api-key".into(), "another-key".into());
        assert_eq!(
            prepare(&call, &changed, Some("another-key")),
            call.request.messages
        );
        changed = facts.clone();
        changed.base_url = "https://other.fixture.invalid/v1".into();
        assert_eq!(prepare(&call, &changed, Some(key)), call.request.messages);
        assert_eq!(prepare(&call, &facts, None), call.request.messages);
        call.request_mut().cache_key = Some("other-workspace".into());
        assert_eq!(prepare(&call, &facts, Some(key)), call.request.messages);
        call.request_mut().cache_key = Some("fixture-cache".into());
        call.request_mut().tools[0].description = Some("Different instructions.".into());
        assert_eq!(prepare(&call, &facts, Some(key)), call.request.messages);
        call.request_mut().messages[1] = text_message(Role::User, "Replaced history.");
        assert!(
            super::super::prepare(
                &call,
                &call.request,
                &facts,
                ApiStyle::Messages,
                1500,
                Some(key)
            )
            .is_none()
        );
    }
}
