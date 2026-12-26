//! Compare the messages that were sent with the history that the store has now.

use serde_json::Value;
use vis_llm_providers::canonical::{Content, Message, MessageKind, Part, Role, ToolCall};

/// The calls of the last reply, as (sent, history). The store gives them other ids. Each
/// one needs its result, in the same order.
#[derive(Default)]
struct Calls {
    ids: Vec<(String, String)>,
    answered: usize,
}

impl Calls {
    fn is_settled(&self) -> bool {
        self.answered == self.ids.len()
    }

    fn call(&mut self, sent: &ToolCall, now: &ToolCall) -> bool {
        self.ids.push((sent.id.clone(), now.id.clone()));
        sent.name == now.name && same_json(&sent.input, &now.input)
    }

    fn result(&mut self, sent: &str, now: &str) -> bool {
        let is_same = self
            .ids
            .get(self.answered)
            .is_some_and(|(a, b)| a == sent && b == now);
        self.answered = self.answered.saturating_add(1);
        is_same
    }

    /// The sent message, when `now` says the same. Its media come from `now`, because a
    /// saved message has only their digests.
    fn restore(&mut self, sent: &Message, now: &Message) -> Option<Message> {
        let is_changed = |new: bool, equal: bool| new && !equal;
        if sent.role != now.role
            || is_changed(now.origin.is_some(), now.origin == sent.origin)
            || is_changed(now.finish.is_some(), now.finish == sent.finish)
        {
            return None;
        }
        if sent.role == Role::Assistant {
            *self = Self::default();
            return self.same_reply(sent, now).then(|| sent.clone());
        }
        if sent.parts.len() != now.parts.len() {
            return None;
        }
        let mut has_media = false;
        for (a, b) in sent.parts.iter().zip(&now.parts) {
            let is_same = match (&a.content, &b.content) {
                (
                    Content::ToolResult {
                        id: x,
                        text: a,
                        is_error: c,
                    },
                    Content::ToolResult {
                        id: y,
                        text: b,
                        is_error: d,
                    },
                ) => self.result(x, y) && a == b && c == d,
                (a, b) => same_content(a, b),
            };
            if !is_same {
                return None;
            }
            has_media |= digest(&b.content).is_some();
        }
        let mut message = sent.clone();
        if has_media {
            message.parts = now.parts.clone();
        }
        Some(message)
    }

    /// The history keeps no thinking, and it joins the text of a reply.
    fn same_reply(&mut self, sent: &Message, now: &Message) -> bool {
        let calls = |m: &Message| -> Vec<ToolCall> {
            m.parts
                .iter()
                .filter_map(|p| {
                    let Content::ToolCall(call) = &p.content else {
                        return None;
                    };
                    Some(call.clone())
                })
                .collect()
        };
        let thinking = |m: &Message| {
            let is_thinking = |p: &&Part| matches!(p.content, Content::Thinking { .. });
            m.parts
                .iter()
                .filter(is_thinking)
                .cloned()
                .collect::<Vec<_>>()
        };
        let (old, new) = (calls(sent), calls(now));
        let thoughts = thinking(now);
        old.len() == new.len()
            && old.iter().zip(&new).all(|(a, b)| self.call(a, b))
            && prose(sent) == prose(now)
            && (thoughts.is_empty() || thoughts == thinking(sent))
    }
}

fn prose(message: &Message) -> String {
    let mut text = String::new();
    for part in &message.parts {
        if let Content::Text { text: next } = &part.content
            && !crate::queue::blank(next)
        {
            if !text.is_empty() {
                text.push_str("\n\n");
            }
            text.push_str(next.trim());
        }
    }
    text
}

/// Vis adds these to a running turn. The history does not have them.
fn is_hint(message: &Message) -> bool {
    message.parts.context_iteration().is_some()
        || matches!(
            message.parts.kind(),
            Some(
                MessageKind::PressureHint
                    | MessageKind::CouncilMessage
                    | MessageKind::RuntimeNotice
                    | MessageKind::RulesUpdate
            )
        )
}

/// The sent messages that `history` still says, and the count of its messages that they
/// stand for. A call and its results stay together.
pub(super) fn keep(sent: &[Message], history: &[Message]) -> (Vec<Message>, usize) {
    let mut out = Vec::with_capacity(sent.len());
    let mut calls = Calls::default();
    let mut used = 0_usize;
    let mut end = (0, 0);
    let mut is_whole = true;
    for message in sent {
        if let Some(same) = history
            .get(used)
            .and_then(|now| calls.restore(message, now))
        {
            out.push(same);
            used = used.saturating_add(1);
            if calls.is_settled() {
                end = (out.len(), used);
            }
        } else if is_hint(message) {
            out.push(message.clone());
        } else {
            is_whole = false;
            break;
        }
    }
    if is_whole && calls.is_settled() {
        end = (out.len(), used);
    }
    out.truncate(end.0);
    (out, end.1)
}

/// The history says exactly what was sent, with no message more or less.
pub fn is_same_history(sent: &[Message], history: &[Message]) -> bool {
    sent.len() == history.len() && keep(sent, history).1 == history.len()
}

pub(super) fn same_content(sent: &Content, now: &Content) -> bool {
    match (sent, now) {
        (Content::ToolCall(a), Content::ToolCall(b)) => {
            a.id == b.id && a.name == b.name && same_json(&a.input, &b.input)
        }
        (a, b) => a == b || digest(b).is_some_and(|b| *a == b),
    }
}

/// The part with the digest of its media in place of the media.
pub(super) fn digest(content: &Content) -> Option<Content> {
    let name = |data: &str| format!("sha256:{}", vis_codec::etag::sha256_hex(data.as_bytes()));
    let mut content = content.clone();
    match &mut content {
        Content::Image { url: data, .. }
        | Content::Audio { data, .. }
        | Content::Video { data, .. }
        | Content::Document { data, .. } => *data = name(data),
        _ => return None,
    }
    Some(content)
}

fn same_json(a: &Value, b: &Value) -> bool {
    match (a, b) {
        (Value::Object(a), Value::Object(b)) => {
            a.len() == b.len()
                && a.iter()
                    .all(|(key, value)| b.get(key).is_some_and(|other| same_json(value, other)))
        }
        (Value::Array(a), Value::Array(b)) => {
            a.len() == b.len() && a.iter().zip(b).all(|(a, b)| same_json(a, b))
        }
        // Number equality alone treats -0.0 as 0.0, unlike canonical JSON.
        (Value::Number(a), Value::Number(b)) => a.to_string() == b.to_string(),
        _ => a == b,
    }
}
