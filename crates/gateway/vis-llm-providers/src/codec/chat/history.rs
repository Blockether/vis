//! Encode settled Chat messages once. Keep current tool calls on the normal path.

use super::*;
use std::sync::Arc;

const MAX_HISTORY_BYTES: usize = 8 * 1024 * 1024;

#[derive(Clone, Debug, Default, PartialEq)]
pub struct History {
    bytes: Arc<Vec<u8>>,
    last_turn: Option<u64>,
    messages: usize,
    invalid: bool,
}

#[derive(Clone, Debug, PartialEq)]
pub struct HistorySpan {
    start: usize,
    last_turn: u64,
    messages: usize,
    bytes: Arc<Vec<u8>>,
}

impl History {
    /// Append one complete settled turn with Vis-owned, paired tool IDs.
    pub fn append_turn(&mut self, turn: u64, messages: &[Message]) {
        if self.invalid {
            return;
        }
        if self.last_turn.is_some_and(|last| last >= turn) || !settled_turn(turn, messages) {
            self.invalidate();
            return;
        }
        self.last_turn = Some(turn);
        self.messages = self.messages.saturating_add(messages.len());
        let values = render(messages, true, "");
        let bytes = Arc::make_mut(&mut self.bytes);
        let mut comma = !bytes.is_empty();
        if write_values(bytes, &mut comma, &values).is_err() || bytes.len() > MAX_HISTORY_BYTES {
            self.invalidate();
        }
    }

    fn invalidate(&mut self) {
        self.invalid = true;
        self.bytes = Arc::default();
    }

    pub fn at(&self, start: usize) -> Option<HistorySpan> {
        let last_turn = self.last_turn?;
        (!self.invalid && !self.bytes.is_empty()).then(|| HistorySpan {
            start,
            last_turn,
            messages: self.messages,
            bytes: Arc::clone(&self.bytes),
        })
    }
}

fn settled_turn(turn: u64, messages: &[Message]) -> bool {
    let mut ids = HashSet::new();
    let mut seen = HashSet::new();
    let prefix = format!("vis_t{turn}_");
    // These parts have no route-sensitive replay rules. A call must have a
    // unique paired result in this row, and its wire ID must equal its input ID.
    for message in messages {
        if message.origin.is_some() || message.finish.is_some() {
            return false;
        }
        for part in &message.parts {
            match &part.content {
                Content::Text { .. } => {}
                Content::ToolCall(call)
                    if message.role == Role::Assistant
                        && call.id.starts_with(&prefix)
                        && wire_id(&call.id, ApiStyle::Chat) == call.id
                        && seen.insert(call.id.as_str())
                        && ids.insert(call.id.as_str()) => {}
                Content::ToolResult { id, .. }
                    if message.role == Role::User && ids.remove(id.as_str()) => {}
                _ => return false,
            }
        }
    }
    ids.is_empty()
}

pub(super) struct Split<'a> {
    request: &'a CanonicalRequest,
    head: &'a [Message],
    tail: &'a [Message],
    bytes: &'a [u8],
}

impl HistorySpan {
    pub(super) fn split<'a>(
        &'a self,
        request: &'a CanonicalRequest,
        facts: &ProviderFacts,
    ) -> Option<Split<'a>> {
        if facts.extra_body.contains_key("messages") {
            return None;
        }
        let head = request.messages.get(..self.start)?;
        let tail = request
            .messages
            .get(self.start.checked_add(self.messages)?..)?;
        let tools = |m: &Message| {
            m.parts.iter().any(|part| {
                matches!(
                    part.content,
                    Content::ToolCall(_) | Content::ToolResult { .. }
                )
            })
        };
        let shadows = |m: &Message| {
            m.parts.iter().any(|part| {
                let id = match &part.content {
                    Content::ToolCall(call) => &call.id,
                    Content::ToolResult { id, .. } => id,
                    _ => return false,
                };
                // Settled IDs use their canonical turn number. A later turn
                // cannot alias a settled ID, even after wire normalization.
                wire_id(id, ApiStyle::Chat)
                    .strip_prefix("vis_t")
                    .is_some_and(|id| {
                        id.split_once('_')
                            .and_then(|(turn, _)| turn.parse::<u64>().ok())
                            .is_none_or(|turn| turn <= self.last_turn)
                    })
            })
        };
        if head.iter().any(tools) || tail.iter().any(shadows) {
            return None;
        }
        Some(Split {
            request,
            head,
            tail,
            bytes: &self.bytes,
        })
    }
}

fn write_values(
    out: &mut Vec<u8>,
    comma: &mut bool,
    values: &[WireMessage<'_>],
) -> serde_json::Result<()> {
    for value in values {
        if *comma {
            out.push(b',');
        }
        *comma = true;
        serde_json::to_writer(&mut *out, value)?;
    }
    Ok(())
}

impl Split<'_> {
    /// Add live messages to `out`.
    fn live(
        &self,
        messages: &[Message],
        facts: &ProviderFacts,
        out: &mut Vec<u8>,
        comma: &mut bool,
    ) -> serde_json::Result<()> {
        let messages = replay_slice(messages, &self.request.model, facts, ApiStyle::Chat);
        let wire = render(&messages, facts.disable_reasoning_echo, &facts.provider);
        write_values(out, comma, &wire)
    }

    pub(super) fn encode(
        &self,
        body: &Object,
        facts: &ProviderFacts,
    ) -> serde_json::Result<Vec<u8>> {
        let mut out = Vec::with_capacity(self.bytes.len().saturating_add(1024));
        out.push(b'{');
        for (i, (key, value)) in body.iter().enumerate() {
            if i != 0 {
                out.push(b',');
            }
            serde_json::to_writer(&mut out, key)?;
            out.push(b':');
            if key != "messages" {
                serde_json::to_writer(&mut out, value)?;
                continue;
            }
            out.push(b'[');
            let mut comma = false;
            self.live(self.head, facts, &mut out, &mut comma)?;
            if comma {
                out.push(b',');
            }
            out.extend_from_slice(self.bytes);
            comma = true;
            self.live(self.tail, facts, &mut out, &mut comma)?;
            out.push(b']');
        }
        out.push(b'}');
        Ok(out)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn text(role: Role, text: &str) -> Message {
        Message::new(role, vec![Content::Text { text: text.into() }.into()])
    }

    fn call(id: &str) -> Message {
        Message::new(
            Role::Assistant,
            vec![
                Content::ToolCall(ToolCall {
                    id: id.into(),
                    name: "run".into(),
                    input: json!({"expression": "\"α\""}),
                })
                .into(),
            ],
        )
    }

    #[test]
    fn settled_chat_matches_wire_bytes_with_live_tool_calls() {
        let mut history = History::default();
        let mut request = CanonicalRequest {
            model: "local".into(),
            messages: vec![text(Role::System, "Rules.\nEscaped: \"yes\".")],
            max_tokens: Some(100),
            stream: true,
            ..Default::default()
        };
        let mut facts = ProviderFacts::default();
        for turn in 1..=2000 {
            let start = request.messages.len();
            let id = format!("vis_t{turn}_i1_0");
            request.messages.push(text(Role::User, "Work"));
            request.messages.push(call(&id));
            request.messages.push(Message::new(
                Role::User,
                vec![
                    Content::ToolResult {
                        id,
                        text: "42".into(),
                        is_error: false,
                    }
                    .into(),
                ],
            ));
            request.messages.push(text(Role::Assistant, "Done"));
            history.append_turn(turn, &request.messages[start..]);
        }
        let span = history.at(1).unwrap();
        request.messages.push(text(Role::User, "Continue"));
        request.messages.push(call("vis_t2001_i1_0"));
        let split = span.split(&request, &facts).unwrap();
        assert_eq!((split.head.len(), split.tail.len()), (1, 2));
        assert_eq!(
            build_request_with_history(&request, &facts, Some(&span)).body,
            build_request(&request, &facts).body
        );
        request.messages.push(call("vis-t2000.i1.0"));
        assert!(span.split(&request, &facts).is_some());
        request.messages.push(call("vis_t2001.i1.1"));
        assert!(span.split(&request, &facts).is_some());
        assert_eq!(
            build_request_with_history(&request, &facts, Some(&span)).body,
            build_request(&request, &facts).body
        );
        request.messages.push(call("vis.t2000_i1_0"));
        assert!(span.split(&request, &facts).is_none());
        assert_eq!(
            build_request_with_history(&request, &facts, Some(&span)).body,
            build_request(&request, &facts).body
        );
        request.messages.pop();
        facts.extra_body.insert("messages".into(), json!([]));
        assert!(span.split(&request, &facts).is_none());
        assert_eq!(
            build_request_with_history(&request, &facts, Some(&span)).body,
            build_request(&request, &facts).body
        );
    }
}
