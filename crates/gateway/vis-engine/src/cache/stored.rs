//! The session-state row uses the source gateway's canonical message maps.

use super::{Checkpoint, Completion, MESSAGE_LIMIT, Namespace, Standing};
use serde_json::{Value, json};
use vis_llm_providers::canonical::{CacheTtl, Content, Message, Part, Role, Route, ToolCall};

impl Checkpoint {
    pub fn from_stored(value: &Value) -> Option<Self> {
        let route = value["route"].as_array()?;
        let [provider, model] = route.as_slice() else {
            return None;
        };
        let route = Route {
            provider: provider.as_str()?.into(),
            model: model.as_str()?.into(),
        };
        let entry = &value["entry"];
        let messages = messages(&entry["messages"], &route)?;
        let weights: Vec<u64> = serde_json::from_value(entry["weights"].clone()).ok()?;
        if messages.is_empty() || messages.len() != weights.len() {
            return None;
        }
        let saved = &entry["completed-turn"];
        let canonical_tail = if let Some(tail) = saved.get("canonical-tail") {
            self::messages(tail, &route)?
        } else {
            vec![message(&saved["assistant-message"], &route)?]
        };
        let completed_turn = Completion {
            turn_position: saved["turn-position"].as_u64()?,
            stable_message_count: usize::try_from(saved["stable-message-count"].as_u64()?).ok()?,
            summaries: match saved.get("summaries") {
                None | Some(Value::Null) => vec![],
                Some(values) => serde_json::from_value(values.clone()).ok()?,
            },
            canonical_tail,
        };
        let ns = &entry["prompt-cache-context"];
        let standing = &value["standing-ctx"];
        Some(Self {
            route,
            prompt_cache_context: Namespace {
                id: ns["id"].as_str()?.into(),
                fixed_prefix_weight: ns["fixed-prefix-weight"].as_u64()?,
            },
            messages,
            weights,
            input_tokens: entry["input-tokens"].as_u64()?,
            at_ms: entry["at-ms"].as_u64()?,
            completed_turn,
            standing_ctx: Standing {
                block: standing["block"].as_str()?.into(),
                baseline: standing["baseline"].as_object()?.clone(),
            },
        })
    }

    pub fn to_stored(&self) -> Option<Value> {
        let context = &self.prompt_cache_context;
        let completed = &self.completed_turn;
        // The source shape does not carry the Rust replay origin. Do not retain
        // opaque reasoning from another model namespace under the selected route.
        if self
            .messages
            .iter()
            .chain(&completed.canonical_tail)
            .any(|message| {
                message.origin.as_ref() != Some(&self.route)
                    && message
                        .parts
                        .iter()
                        .any(|part| matches!(part.content, Content::Thinking { .. }))
            })
        {
            return None;
        }
        let messages = self
            .messages
            .iter()
            .map(stored_message)
            .collect::<Option<Vec<_>>>()?;
        let tail = completed
            .canonical_tail
            .iter()
            .map(stored_message)
            .collect::<Option<Vec<_>>>()?;
        let mut ending = json!({
            "turn-position":completed.turn_position, "stable-message-count":completed.stable_message_count,
            "summaries":(!completed.summaries.is_empty()).then_some(&completed.summaries),
        });
        match tail.as_slice() {
            [one] if one["role"] == "assistant" => ending["assistant-message"] = one.clone(),
            _ => ending["canonical-tail"] = Value::Array(tail),
        }
        Some(json!({
            "route":[self.route.provider,self.route.model],
            "entry":{
                "messages":messages,"weights":self.weights,"input-tokens":self.input_tokens,"at-ms":self.at_ms,
                "prompt-cache-context":{"id":context.id,"fixed-prefix-weight":context.fixed_prefix_weight},
                "completed-turn":ending,
            },
            "standing-ctx":{"block":self.standing_ctx.block,"baseline":self.standing_ctx.baseline},
        }))
    }
}

fn messages(value: &Value, route: &Route) -> Option<Vec<Message>> {
    let rows = value.as_array()?;
    (rows.len() <= MESSAGE_LIMIT).then(|| rows.iter().map(|m| message(m, route)).collect())?
}

fn message(value: &Value, route: &Route) -> Option<Message> {
    let role = match value["role"].as_str()? {
        "system" => Role::System,
        "user" => Role::User,
        "assistant" => Role::Assistant,
        "developer" => Role::Developer,
        _ => return None,
    };
    let content = &value["content"];
    let parts = if let Some(text) = content.as_str() {
        vec![Content::Text { text: text.into() }.into()]
    } else {
        content
            .as_array()?
            .iter()
            .map(part)
            .collect::<Option<_>>()?
    };
    let mut message = Message::new(role, parts);
    if let Some(marks) = value.get("replay-marks") {
        message
            .parts
            .restore_marks(serde_json::from_value(marks.clone()).ok()?);
    } else if value.get("tool-replay").and_then(Value::as_bool) == Some(true) {
        message.parts.mark_tool_replay();
    }
    if role == Role::Assistant {
        message.origin = Some(route.clone());
    }
    Some(message)
}

fn part(value: &Value) -> Option<Part> {
    let text = |key| value[key].as_str().map(str::to_owned);
    let content = match value["type"].as_str()? {
        "text" => Content::Text {
            text: text("text")?,
        },
        "tool_use" => Content::ToolCall(ToolCall {
            id: text("id")?,
            name: text("name")?,
            input: Value::Object(value["input"].as_object()?.clone()),
        }),
        "tool_result" => Content::ToolResult {
            id: text("tool_use_id")?,
            text: text("content")?,
            is_error: value["is_error"].as_bool().unwrap_or(false),
        },
        "thinking" => Content::Thinking {
            text: text("thinking")?,
            signature: text("thinking-signature"),
            redacted: value["redacted?"].as_bool().unwrap_or(false),
        },
        _ => return None,
    };
    let cache = if value["svar/cache"] == true {
        Some(match value["svar/cache-ttl"].as_str() {
            Some("1h") => CacheTtl::OneHour,
            None | Some("5min" | "5m") => CacheTtl::FiveMinutes,
            _ => return None,
        })
    } else {
        None
    };
    Some(Part { content, cache })
}

fn stored_message(message: &Message) -> Option<Value> {
    let content = match message.parts.as_slice() {
        [
            Part {
                content: Content::Text { text },
                cache: None,
            },
        ] => json!(text),
        parts => Value::Array(parts.iter().map(stored_part).collect::<Option<_>>()?),
    };
    let mut value = json!({"role":message.role.as_str(),"content":content});
    let marks = message.parts.replay_marks();
    if marks != Default::default() {
        value["replay-marks"] = json!(marks);
    }
    Some(value)
}

fn stored_part(part: &Part) -> Option<Value> {
    let mut value = match &part.content {
        Content::Thinking {
            text,
            signature,
            redacted,
        } => {
            let mut value = json!({"type":"thinking","thinking":text});
            if let Some(signature) = signature {
                value["thinking-signature"] = json!(signature)
            }
            if *redacted {
                value["redacted?"] = Value::Bool(true)
            }
            value
        }
        // A checkpoint is optional. Do not write a lossy substitute for media.
        content => vis_llm_providers::codec::messages::plain_block(content)?,
    };
    if let Some(ttl) = part.cache {
        value["svar/cache"] = Value::Bool(true);
        if ttl == CacheTtl::OneHour {
            value["svar/cache-ttl"] = json!("1h")
        }
    }
    Some(value)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{cache::Pending, transcript::text_message};
    use std::sync::Arc;
    use vis_llm_providers::canonical::{CanonicalRequest, MessageKind};

    #[test]
    fn resumes_only_an_equal_nonempty_fold_ledger() {
        let summaries = vec![crate::fold::Intent {
            compaction: None,
            issued_turn: 2,
            issued_iteration: Some(1),
            gist: Some("old work".into()),
            scopes: Default::default(),
            turns: [1].into(),
        }];
        let stable = text_message(Role::System, "rules").with_kind(MessageKind::SystemInstruction);
        let gist = crate::transcript::fold_message(&summaries[0]).unwrap();
        let tail =
            text_message(Role::Assistant, "accepted").with_kind(MessageKind::AssistantResponse);
        let next = text_message(Role::User, "next").with_kind(MessageKind::UserRequest);
        let route = Route {
            provider: "anthropic".into(),
            model: "model".into(),
        };
        let namespace = Namespace::from_material("routing", "tools");
        let standing = Standing {
            block: "context".into(),
            baseline: Default::default(),
        };
        let old = Checkpoint {
            route: route.clone(),
            prompt_cache_context: namespace.clone(),
            messages: vec![stable.clone(), gist.clone()],
            weights: vec![1, 1],
            input_tokens: 2,
            at_ms: 1000,
            completed_turn: Completion {
                turn_position: 2,
                stable_message_count: 1,
                summaries: summaries.clone(),
                canonical_tail: vec![tail.clone()],
            },
            standing_ctx: standing.clone(),
        };
        let old = Arc::new(Checkpoint::from_stored(&old.to_stored().unwrap()).unwrap());
        let canonical = vec![stable, gist, tail, next.clone()];
        let mut pending = Pending {
            prior: Some(old.clone()),
            turn_position: 3,
            stable_count: 1,
            history_end: 3,
            base: CanonicalRequest {
                messages: canonical[..3].to_vec(),
                ..Default::default()
            }
            .into(),
            standing,
            summaries,
        };
        let carry = |pending: &Pending| {
            pending
                .verify(&canonical)
                .unwrap()
                .carry(&route, &namespace, 1001, 200)
        };
        let resumed = carry(&pending).unwrap();
        assert_eq!(
            resumed.iter().map(|m| m.parts.kind()).collect::<Vec<_>>(),
            canonical.iter().map(|m| m.parts.kind()).collect::<Vec<_>>()
        );
        let mut mismatched = canonical.clone();
        mismatched[1].parts.mark_kind(MessageKind::UserRequest);
        assert!(pending.verify(&mismatched).is_none());
        let mut carried = old.messages.clone();
        carried.extend(old.completed_turn.canonical_tail.clone());
        carried.push(next);
        assert_eq!(carry(&pending), Some(carried));
        let fallback = Route {
            model: "other".into(),
            ..route.clone()
        };
        assert!(
            pending
                .verify(&canonical)
                .unwrap()
                .carry(&fallback, &namespace, 1001, 200)
                .is_none()
        );
        pending.summaries[0].gist = Some("different gist".into());
        assert!(carry(&pending).is_none());
        pending.summaries.clear();
        assert!(carry(&pending).is_none());
    }

    #[test]
    fn stored_tool_boundaries_survive_without_changing_provider_json() {
        let route = Route {
            provider: "fixture".into(),
            model: "model".into(),
        };
        let mut result = Message::new(
            Role::User,
            vec![
                Content::ToolResult {
                    id: "c".into(),
                    text: "output".into(),
                    is_error: false,
                }
                .into(),
            ],
        );
        let wire = json!(result);
        result.parts.mark_kind(MessageKind::ToolResult);
        result.parts.mark_result_scope(3, 7);
        result.parts.mark_protected_step();
        let mut update = text_message(Role::User, "update");
        update.parts.mark_context(5);
        assert_eq!(wire, json!(result));
        let legacy = json!({"role":"user", "content":"old tool", "tool-replay":true});
        assert_eq!(
            message(&legacy, &route).unwrap().parts.kind(),
            Some(MessageKind::ToolReplay)
        );
        for original in [result, update] {
            assert_eq!(
                message(&stored_message(&original).unwrap(), &route).unwrap(),
                original
            );
        }
    }

    #[test]
    fn resumes_a_source_shaped_row_only_after_namespace_and_stable_checks() {
        let row = json!({
            "route":["anthropic", "claude-opus-4-7"],
            "entry":{
                "messages":[{"role":"system","content":"Shared rules."}, {"role":"user","content":[{"type":"text","text":"Turn one.","svar/cache":true,"svar/cache-ttl":"1h"}]}],
                "weights":[41,89], "input-tokens":140, "at-ms":1000,
                "prompt-cache-context":{"id":"pcctx-v1-a11","fixed-prefix-weight":9},
                "completed-turn":{"turn-position":1,"stable-message-count":1,"summaries":null,
                                  "assistant-message":{"role":"assistant","content":"Accepted."}},
            },
            "standing-ctx":{"block":"<context>exact</context>","baseline":{"session":{"root":"/fixture"}}},
        });
        let old = Arc::new(Checkpoint::from_stored(&row).unwrap());
        assert_eq!(old.to_stored().unwrap(), row);
        let canonical = vec![
            old.messages[0].clone(),
            text_message(Role::User, "Canonical history."),
            text_message(Role::User, "Turn two."),
        ];
        let pending = Pending {
            prior: Some(old.clone()),
            turn_position: 2,
            stable_count: 1,
            history_end: 2,
            summaries: Vec::new(),
            base: CanonicalRequest {
                messages: canonical[..2].to_vec(),
                ..Default::default()
            }
            .into(),
            standing: old.standing_ctx.clone(),
        };
        let verified = pending.verify(&canonical).unwrap();
        let carried = verified
            .carry(&old.route, &old.prompt_cache_context, 1001, 200)
            .unwrap();
        assert_eq!(carried[..2], old.messages);
        assert_eq!(carried[1].parts[0].cache, Some(CacheTtl::OneHour));
        assert_eq!(carried[2], old.completed_turn.canonical_tail[0]);
        assert_eq!(carried[3], canonical[2]);
        let mut typed = canonical.clone();
        typed[0].parts.mark_kind(MessageKind::SystemInstruction);
        let mut current = pending.clone();
        current.base = CanonicalRequest {
            messages: typed[..2].to_vec(),
            ..Default::default()
        }
        .into();
        assert!(
            current
                .verify(&typed)
                .unwrap()
                .carry(&old.route, &old.prompt_cache_context, 1001, 200)
                .is_none()
        );
        assert!(
            verified
                .carry(
                    &old.route,
                    &Namespace {
                        id: "different".into(),
                        fixed_prefix_weight: 9
                    },
                    1001,
                    200
                )
                .is_none()
        );
        assert!(
            verified
                .carry(&old.route, &old.prompt_cache_context, 1201, 200)
                .is_none()
        );
    }
}
