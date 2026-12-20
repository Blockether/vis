//! Only bounded digests survive the request. Never publish hashes or payload text.
use super::*;
use vis_codec::etag::sha256;

#[derive(Default)]
pub(in crate::driver) struct Prefixes(Vec<(String, Prefix)>);

#[derive(Default)]
pub(super) struct Prefix {
    blocks: Vec<Block>,
    delta: bool,
    truncated: bool,
}
struct Block {
    kind: &'static str,
    digest: [u8; 32],
    id: Option<[u8; 32]>,
    anchor: bool,
}

impl Prefix {
    fn push(&mut self, kind: &'static str, mut value: Value) {
        if self.blocks.len() >= 4096 {
            self.truncated = true;
            return;
        }
        let fields = value.as_object_mut();
        let mut anchor = false;
        let mut id = None;
        if let Some(fields) = fields {
            anchor = fields.remove("cache_control").is_some();
            if matches!(kind, "tool_call" | "tool_result") {
                id = fields
                    .remove("tool_use_id")
                    .or_else(|| fields.remove("call_id"))
                    .or_else(|| fields.remove("id"))
                    .map(|v| sha256(v.to_string().as_bytes()));
            }
        }
        self.blocks.push(Block {
            kind,
            digest: sha256(value.to_string().as_bytes()),
            id,
            anchor,
        });
    }

    pub(super) fn from_body(mut body: Value, delta: bool) -> Self {
        let mut p = Self {
            delta,
            ..Self::default()
        };
        for key in [
            "model",
            "tools",
            "tool_choice",
            "instructions",
            "system",
            "systemInstruction",
        ] {
            if let Some(value) = body.get_mut(key) {
                p.push(key, value.take())
            }
        }
        for key in ["messages", "input", "contents"] {
            let Some(items) = body.get_mut(key).and_then(Value::as_array_mut) else {
                continue;
            };
            for item in items {
                if p.truncated {
                    break;
                }
                let role = match item["role"].as_str() {
                    Some("user") => "user",
                    Some("assistant") => "assistant",
                    Some("system" | "developer") => "system",
                    _ => "item",
                };
                // Messages encodes a lone unmarked text block as a string.
                // Moving its cache mark must not look like a content rewrite.
                if key == "messages" && item.get("content").is_some_and(Value::is_string) {
                    let text = item["content"].take();
                    p.push(role, item.take());
                    p.part(role, json!({"type":"text","text":text}));
                } else if item.get("content").is_some_and(Value::is_array) {
                    let content = item["content"].take();
                    p.push(role, item.take());
                    if let Value::Array(parts) = content {
                        for part in parts {
                            p.part(role, part)
                        }
                    }
                } else {
                    p.part(role, item.take())
                }
            }
        }
        p
    }

    fn part(&mut self, role: &'static str, value: Value) {
        let kind = match value["type"].as_str() {
            Some("input_image" | "image" | "image_url") => "image",
            Some("tool_use" | "function_call") => "tool_call",
            Some("tool_result" | "function_call_output") => "tool_result",
            Some("thinking" | "redacted_thinking" | "reasoning") => "thinking",
            _ => role,
        };
        self.push(kind, value);
    }

    pub(super) fn images(&self) -> usize {
        self.blocks.iter().filter(|b| b.kind == "image").count()
    }

    fn diff(&self, old: &Self) -> Value {
        let mut shared = 0;
        let mut reason = "append";
        for (a, b) in old.blocks.iter().zip(&self.blocks) {
            if a.kind != b.kind {
                reason = "kind";
                break;
            }
            if a.digest != b.digest {
                reason = "content";
                break;
            }
            if a.id != b.id {
                reason = "tool_id";
                break;
            }
            shared += 1;
        }
        if shared == self.blocks.len() && shared < old.blocks.len() {
            reason = "shorter"
        }
        let images = |p: &Self| {
            p.blocks
                .iter()
                .enumerate()
                .filter(|(_, b)| b.kind == "image")
                .map(|(i, b)| (i, b.digest))
                .collect::<Vec<_>>()
        };
        let before = images(old);
        let after = images(self);
        let changed = before.len().max(after.len())
            - before.iter().zip(&after).filter(|(a, b)| a == b).count();
        let kind = |p: &Self| p.blocks.get(shared).map(|b| b.kind);
        json!({
            "reason":reason, "shared_blocks":shared,
            "previous_kind":kind(old), "next_kind":kind(self),
            "image_positions_changed":changed,
            "last_shared_anchor":old.blocks[..shared].iter().rposition(|b|b.anchor)
        })
    }
}
impl Prefixes {
    pub(in crate::driver) fn observe(
        &mut self,
        session: &str,
        stats: &mut Traffic,
        report: &mut Value,
        reply: &FinalResponse,
    ) {
        if let Some(usage) = &reply.usage {
            report["input_tokens"] = json!(usage.input);
            report["cache_read_tokens"] = json!(usage.cache_read);
            report["cache_write_tokens"] = json!(usage.cache_write);
        }
        let Some(prefix) = stats.prefix.take() else {
            return;
        };
        if session.is_empty() {
            return;
        }
        let old = self
            .0
            .iter()
            .position(|(id, _)| id == session)
            .map(|i| self.0.remove(i).1);
        let reason = if prefix.delta {
            "continuation"
        } else if prefix.truncated {
            "limit"
        } else if prefix.blocks.is_empty() {
            "unknown"
        } else {
            report["prefix"] =
                old.map_or_else(|| json!({"reason":"initial"}), |prior| prefix.diff(&prior));
            if self.0.len() >= 16 {
                self.0.remove(0);
            }
            self.0.push((session.to_owned(), prefix));
            return;
        };
        report["prefix"] = json!({"reason":reason});
    }
}
#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn text_cache_mark_does_not_shift_pixels() {
        let wire = |text: Value| {
            Prefix::from_body(
                json!({"messages":[
                    {"role":"user","content":text},
                    {"role":"user","content":[{"type":"image","source":"hidden"}]}
                ]}),
                false,
            )
        };
        let d = wire(json!("hello")).diff(&wire(
            json!([{"type":"text","text":"hello","cache_control":{"type":"ephemeral"}}]),
        ));
        assert_eq!(d["reason"], "append");
        assert_eq!(d["image_positions_changed"], 0);
        assert_eq!(d["last_shared_anchor"], 1);
    }

    #[test]
    fn separate_tool_identity_from_content_and_marks() {
        let sample = |id: &str, cache: bool| {
            let mut part = json!({"type":"tool_use","id":id,"input":{"text":"secret"}});
            if cache {
                part["cache_control"] = json!({"type":"ephemeral"})
            }
            Prefix::from_body(
                json!({"messages":[{"role":"assistant","content":[part]}]}),
                false,
            )
        };
        let old = sample("private", true);
        assert_eq!(sample("private", false).diff(&old)["reason"], "append");
        let d = sample("next", false).diff(&old);
        assert_eq!(d["reason"], "tool_id");
        assert!(!d.to_string().contains("secret"));
    }
}
