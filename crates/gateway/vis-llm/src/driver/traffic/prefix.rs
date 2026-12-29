//! Only bounded digests survive the request. Never publish hashes or payload text.
use super::*;
use serde_json::Map;
use vis_codec::{etag::sha256, json};
use vis_contract::foreign::string;

#[derive(Default)]
pub(in crate::driver) struct Prefixes(Vec<(String, Prefix)>);

#[derive(Default)]
pub(super) struct Prefix {
    blocks: Vec<Block>,
    delta: bool,
    truncated: bool,
}
/// Why two requests of a session differ, or why they were not compared.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(super) enum Reason {
    Kind,
    Content,
    ToolId,
    Append,
    Shorter,
    Continuation,
    Limit,
    Unknown,
    Initial,
}

/// What one block of a request holds: a field of the body, its sender or its content.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(super) enum Kind {
    Model,
    Tools,
    ToolChoice,
    Instructions,
    System,
    #[serde(rename = "systemInstruction")]
    SystemInstruction,
    User,
    Assistant,
    Item,
    Image,
    ToolCall,
    ToolResult,
    Thinking,
}

/// How a request differs from the last one of its session.
#[derive(Debug, Serialize)]
#[serde(untagged)]
pub(super) enum Change {
    /// The two requests were not compared.
    Reason {
        reason: Reason,
    },
    Diff(Diff),
}
#[derive(Debug, Serialize)]
pub(super) struct Diff {
    reason: Reason,
    shared_blocks: usize,
    previous_kind: Option<Kind>,
    next_kind: Option<Kind>,
    image_positions_changed: usize,
    last_shared_anchor: Option<usize>,
}
struct Block {
    kind: Kind,
    digest: [u8; 32],
    id: Option<[u8; 32]>,
    anchor: bool,
}

/// A row of the history, or one part of its content. `rest` has the keys without a use here.
#[derive(Default, Deserialize, Serialize)]
#[serde(default)]
struct Part {
    #[serde(rename = "type", deserialize_with = "string")]
    kind: Option<String>,
    #[serde(deserialize_with = "string")]
    role: Option<String>,
    content: Option<Value>,
    text: Option<Value>,
    cache_control: Option<Value>,
    tool_use_id: Option<Value>,
    call_id: Option<Value>,
    id: Option<Value>,
    #[serde(flatten)]
    rest: Map<String, Value>,
}

impl Part {
    /// The id of a tool call, taken out. Each API has its own name for it.
    fn take_call_id(&mut self) -> Option<Value> {
        let ids = [&mut self.tool_use_id, &mut self.call_id, &mut self.id];
        ids.into_iter().find_map(Option::take)
    }
}

fn digest(value: &impl Serialize) -> [u8; 32] {
    sha256(&json::to_vec(value).unwrap_or_default())
}

impl Block {
    /// Why the block `next` at the same position is not this block.
    fn difference(&self, next: &Self) -> Option<Reason> {
        if self.kind != next.kind {
            Some(Reason::Kind)
        } else if self.digest != next.digest {
            Some(Reason::Content)
        } else if self.id != next.id {
            Some(Reason::ToolId)
        } else {
            None
        }
    }
}

impl Prefix {
    fn push(&mut self, kind: Kind, mut part: Part) {
        if self.blocks.len() >= 4096 {
            self.truncated = true;
            return;
        }
        let anchor = part.cache_control.take().is_some();
        let is_tool = matches!(kind, Kind::ToolCall | Kind::ToolResult);
        let id = is_tool.then(|| part.take_call_id()).flatten();
        self.blocks.push(Block {
            kind,
            digest: digest(&part),
            id: id.as_ref().map(digest),
            anchor,
        });
    }

    pub(super) fn of(body: Payload, delta: bool) -> Self {
        let mut p = Self {
            delta,
            ..Self::default()
        };
        for (kind, value) in [
            (Kind::Model, &body.model),
            (Kind::Tools, &body.tools),
            (Kind::ToolChoice, &body.tool_choice),
            (Kind::Instructions, &body.instructions),
            (Kind::System, &body.system),
            (Kind::SystemInstruction, &body.system_instruction),
        ] {
            if let Some(value) = value {
                p.blocks.push(Block {
                    kind,
                    digest: digest(value),
                    id: None,
                    anchor: false,
                });
            }
        }
        for (is_messages, items) in [
            (true, body.messages),
            (false, body.input),
            (false, body.contents),
        ] {
            let Some(Value::Array(items)) = items else {
                continue;
            };
            for item in items {
                if p.truncated {
                    break;
                }
                p.item(is_messages, foreign::view(item));
            }
        }
        p
    }

    fn item(&mut self, is_message: bool, mut item: Part) {
        let role = item.role.as_deref().and_then(sender).unwrap_or(Kind::Item);
        match item.content.take() {
            // Messages encodes a lone unmarked text block as a string.
            // Moving its cache mark must not look like a content rewrite.
            Some(text @ Value::String(_)) if is_message => {
                self.push(role, item);
                let part = Part {
                    kind: Some("text".into()),
                    text: Some(text),
                    ..Part::default()
                };
                self.part(role, part);
            }
            Some(Value::Array(parts)) => {
                self.push(role, item);
                for part in parts {
                    self.part(role, foreign::view(part));
                }
            }
            content => {
                item.content = content;
                self.part(role, item);
            }
        }
    }

    fn part(&mut self, role: Kind, part: Part) {
        let kind = match part.kind.as_deref().unwrap_or_default() {
            "input_image" | "image" | "image_url" => Kind::Image,
            "tool_use" | "function_call" => Kind::ToolCall,
            "tool_result" | "function_call_output" => Kind::ToolResult,
            "thinking" | "redacted_thinking" | "reasoning" => Kind::Thinking,
            _ => role,
        };
        self.push(kind, part);
    }

    pub(super) fn images(&self) -> usize {
        self.blocks.iter().filter(|b| b.kind == Kind::Image).count()
    }

    fn diff(&self, old: &Self) -> Diff {
        let rewrite = old
            .blocks
            .iter()
            .zip(&self.blocks)
            .enumerate()
            .find_map(|(at, (a, b))| Some((at, a.difference(b)?)));
        let (shared, mut reason) =
            rewrite.unwrap_or((old.blocks.len().min(self.blocks.len()), Reason::Append));
        if shared == self.blocks.len() && shared < old.blocks.len() {
            reason = Reason::Shorter
        }
        let images = |p: &Self| {
            p.blocks
                .iter()
                .enumerate()
                .filter(|(_, b)| b.kind == Kind::Image)
                .map(|(i, b)| (i, b.digest))
                .collect::<Vec<_>>()
        };
        let before = images(old);
        let after = images(self);
        let same = before.iter().zip(&after).filter(|(a, b)| a == b).count();
        let changed = before.len().max(after.len()).saturating_sub(same);
        let kind = |p: &Self| p.blocks.get(shared).map(|b| b.kind);
        let mut anchors = old.blocks.iter().take(shared);
        Diff {
            reason,
            shared_blocks: shared,
            previous_kind: kind(old),
            next_kind: kind(self),
            image_positions_changed: changed,
            last_shared_anchor: anchors.rposition(|b| b.anchor),
        }
    }
}
impl Prefixes {
    pub(in crate::driver) fn observe(
        &mut self,
        session: &str,
        stats: &mut Traffic,
        report: &mut Report,
        reply: &FinalResponse,
    ) {
        if let Some(usage) = &reply.usage {
            report.input_tokens = Some(usage.input);
            report.cache_read_tokens = Some(usage.cache_read);
            report.cache_write_tokens = Some(usage.cache_write);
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
            Reason::Continuation
        } else if prefix.truncated {
            Reason::Limit
        } else if prefix.blocks.is_empty() {
            Reason::Unknown
        } else {
            report.prefix = Some(old.map_or(
                Change::Reason {
                    reason: Reason::Initial,
                },
                |prior| Change::Diff(prefix.diff(&prior)),
            ));
            if self.0.len() >= 16 {
                self.0.remove(0);
            }
            self.0.push((session.to_owned(), prefix));
            return;
        };
        report.prefix = Some(Change::Reason { reason });
    }
}
#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    #[test]
    fn text_cache_mark_does_not_shift_pixels() {
        let wire = |text: Value| {
            let body = json!({"messages":[
                {"role":"user","content":text},
                {"role":"user","content":[{"type":"image","source":"hidden"}]}
            ]});
            Prefix::of(foreign::view(body), false)
        };
        let d = wire(json!("hello")).diff(&wire(
            json!([{"type":"text","text":"hello","cache_control":{"type":"ephemeral"}}]),
        ));
        assert_eq!(d.reason, Reason::Append);
        assert_eq!(d.image_positions_changed, 0);
        assert_eq!(d.last_shared_anchor, Some(1));
    }

    #[test]
    fn the_report_words_stay_the_same() {
        use Kind::*;
        use Reason::{Append, Content, Continuation, Initial, Limit, Shorter, ToolId, Unknown};
        assert_eq!(
            json!([
                Reason::Kind,
                Content,
                ToolId,
                Append,
                Shorter,
                Continuation,
                Limit,
                Unknown,
                Initial
            ]),
            json!([
                "kind",
                "content",
                "tool_id",
                "append",
                "shorter",
                "continuation",
                "limit",
                "unknown",
                "initial"
            ])
        );
        assert_eq!(
            json!([
                Model,
                Tools,
                ToolChoice,
                Instructions,
                System,
                SystemInstruction,
                User,
                Assistant,
                Item,
                Image,
                ToolCall,
                ToolResult,
                Thinking
            ]),
            json!([
                "model",
                "tools",
                "tool_choice",
                "instructions",
                "system",
                "systemInstruction",
                "user",
                "assistant",
                "item",
                "image",
                "tool_call",
                "tool_result",
                "thinking"
            ])
        );
    }

    #[test]
    fn separate_tool_identity_from_content_and_marks() {
        let sample = |id: &str, cache: bool| {
            let mut part = json!({"type":"tool_use","id":id,"input":{"text":"secret"}});
            if cache {
                part["cache_control"] = json!({"type":"ephemeral"})
            }
            let body = json!({"messages":[{"role":"assistant","content":[part]}]});
            Prefix::of(foreign::view(body), false)
        };
        let old = sample("private", true);
        assert_eq!(sample("private", false).diff(&old).reason, Reason::Append);
        let d = sample("next", false).diff(&old);
        assert_eq!(d.reason, Reason::ToolId);
        assert!(!json!(d).to_string().contains("secret"));
    }
}
