//! Compare the messages that were sent with the history that the store has now.

use serde_json::Value;
use std::borrow::Cow;
use vis_codec::etag::sha256_hex;
use vis_llm_providers::canonical::{Content, Message, MessageKind, Role, ToolCall};

/// The calls of the last reply, as (sent, history). The store gives them other ids. Each
/// one needs its result, in the same order.
#[derive(Default)]
struct Calls<'a> {
    ids: Vec<(&'a str, &'a str)>,
    answered: usize,
}

impl<'a> Calls<'a> {
    fn is_settled(&self) -> bool {
        self.answered == self.ids.len()
    }

    fn call(&mut self, sent: &'a ToolCall, now: &'a ToolCall) -> bool {
        self.ids.push((&sent.id, &now.id));
        sent.name == now.name && same_json(&sent.input, &now.input)
    }

    fn result(&mut self, sent: &str, now: &str) -> bool {
        let is_same = self
            .ids
            .get(self.answered)
            .is_some_and(|(a, b)| *a == sent && *b == now);
        self.answered = self.answered.saturating_add(1);
        is_same
    }

    /// The sent message, when `now` says the same. Its media come from `now`, because a
    /// saved message has only their digests.
    fn restore(&mut self, sent: &'a Message, now: &'a Message) -> Option<Cow<'a, Message>> {
        let is_changed = |new: bool, equal: bool| new && !equal;
        if sent.role != now.role
            || is_changed(now.origin.is_some(), now.origin == sent.origin)
            || is_changed(now.finish.is_some(), now.finish == sent.finish)
        {
            return None;
        }
        if sent.role == Role::Assistant {
            self.ids.clear();
            self.answered = 0;
            return self.same_reply(sent, now).then_some(Cow::Borrowed(sent));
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
            has_media |= media(&b.content).is_some();
        }
        let mut message = Cow::Borrowed(sent);
        if has_media {
            message.to_mut().parts = now.parts.clone();
        }
        Some(message)
    }

    /// The history keeps no thinking, and it joins the text of a reply.
    fn same_reply(&mut self, sent: &'a Message, now: &'a Message) -> bool {
        let (mut old, mut new) = (calls(sent), calls(now));
        let thoughts = |message: &'a Message| {
            let parts = message.parts.iter();
            parts.filter(|part| matches!(part.content, Content::Thinking { .. }))
        };
        old.clone().count() == new.clone().count()
            && old.by_ref().zip(new.by_ref()).all(|(a, b)| self.call(a, b))
            && prose(sent) == prose(now)
            && (thoughts(now).next().is_none() || thoughts(now).eq(thoughts(sent)))
    }
}

fn calls(message: &Message) -> impl Iterator<Item = &ToolCall> + Clone {
    message.parts.iter().filter_map(|part| part.content.call())
}

fn prose(message: &Message) -> Cow<'_, str> {
    let texts = message.parts.iter().filter_map(|part| {
        let Content::Text { text } = &part.content else {
            return None;
        };
        (!crate::queue::blank(text)).then(|| text.trim())
    });
    texts.fold(Cow::default(), |text, next| {
        if text.is_empty() {
            Cow::Borrowed(next)
        } else {
            Cow::Owned(text.into_owned() + "\n\n" + next)
        }
    })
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
pub(super) fn keep<'a>(
    sent: &'a [Message],
    history: &'a [Message],
) -> (Vec<Cow<'a, Message>>, usize) {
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
            out.push(Cow::Borrowed(message));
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
        (a, b) => a == b || is_saved(a, b),
    }
}

/// `saved` is `now` with the digest of its media in their place.
fn is_saved(saved: &Content, now: &Content) -> bool {
    let names = |saved: &str, data: &str| {
        let digest = saved.strip_prefix("sha256:");
        digest.is_some_and(|digest| digest == sha256_hex(data.as_bytes()))
    };
    match (saved, now) {
        (Content::Image { url: a, detail: c }, Content::Image { url: b, detail: d }) => {
            c == d && names(a, b)
        }
        (
            Content::Audio {
                media_type: c,
                data: a,
            },
            Content::Audio {
                media_type: d,
                data: b,
            },
        )
        | (
            Content::Video {
                media_type: c,
                data: a,
            },
            Content::Video {
                media_type: d,
                data: b,
            },
        ) => c == d && names(a, b),
        (
            Content::Document {
                name: e,
                media_type: c,
                data: a,
            },
            Content::Document {
                name: f,
                media_type: d,
                data: b,
            },
        ) => e == f && c == d && names(a, b),
        _ => false,
    }
}

/// The media of a part.
pub(super) fn media(content: &Content) -> Option<&str> {
    match content {
        Content::Image { url: data, .. }
        | Content::Audio { data, .. }
        | Content::Video { data, .. }
        | Content::Document { data, .. } => Some(data),
        Content::Text { .. }
        | Content::Thinking { .. }
        | Content::ToolCall(_)
        | Content::ToolResult { .. } => None,
    }
}

/// Put the digest of the media in their place.
pub(super) fn digest(content: &mut Content) {
    if let Content::Image { url: data, .. }
    | Content::Audio { data, .. }
    | Content::Video { data, .. }
    | Content::Document { data, .. } = content
    {
        *data = format!("sha256:{}", sha256_hex(data.as_bytes())).into();
    }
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
