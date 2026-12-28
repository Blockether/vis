//! The identity of a message in the cache of a provider: its JSON text with sorted keys and
//! without cache marks. Only the digest and the length of that text stay.

use serde::{Serialize, Serializer};
use std::io::Write;
use vis_codec::{
    etag::{Sha256, json_into},
    wire::Ordered,
};
use vis_llm_providers::canonical::{Content, Fingerprint, FinishReason, Message, Part, Role};

/// The fields are in the order of their names, here and below.
#[derive(Serialize)]
struct Identity<'a> {
    finish: Option<&'a FinishReason>,
    origin: Option<Origin<'a>>,
    parts: Parts<'a>,
    role: Role,
}

#[derive(Serialize)]
struct Origin<'a> {
    model: &'a str,
    provider: &'a str,
}

struct Parts<'a>(&'a [Part]);

impl Serialize for Parts<'_> {
    fn serialize<S: Serializer>(&self, out: S) -> Result<S::Ok, S::Error> {
        out.collect_seq(self.0.iter().map(|part| Named::from(&part.content)))
    }
}

/// A part with its `type` in the place that the order gives it.
#[derive(Serialize)]
#[serde(untagged)]
enum Named<'a> {
    Media {
        data: &'a str,
        media_type: &'a str,
        #[serde(skip_serializing_if = "Option::is_none")]
        name: Option<&'a str>,
        r#type: &'static str,
    },
    Image {
        detail: Option<&'a str>,
        r#type: &'static str,
        url: &'a str,
    },
    Text {
        text: &'a str,
        r#type: &'static str,
    },
    Thinking {
        redacted: bool,
        signature: Option<&'a str>,
        text: &'a str,
        r#type: &'static str,
    },
    Call {
        id: &'a str,
        input: Ordered<&'a serde_json::Value>,
        name: &'a str,
        r#type: &'static str,
    },
    Result {
        id: &'a str,
        is_error: bool,
        text: &'a str,
        r#type: &'static str,
    },
}

impl<'a> From<&'a Content> for Named<'a> {
    fn from(content: &'a Content) -> Self {
        match content {
            Content::Text { text } => Self::Text {
                text,
                r#type: "text",
            },
            Content::Image { url, detail } => Self::Image {
                detail: detail.as_deref(),
                r#type: "image",
                url,
            },
            Content::Audio { media_type, data } => Self::Media {
                data,
                media_type,
                name: None,
                r#type: "audio",
            },
            Content::Video { media_type, data } => Self::Media {
                data,
                media_type,
                name: None,
                r#type: "video",
            },
            Content::Document {
                name,
                media_type,
                data,
            } => Self::Media {
                data,
                media_type,
                name: Some(name),
                r#type: "document",
            },
            Content::Thinking {
                text,
                signature,
                redacted,
            } => Self::Thinking {
                redacted: *redacted,
                signature: signature.as_deref(),
                text,
                r#type: "thinking",
            },
            Content::ToolCall(call) => Self::Call {
                id: &call.id,
                input: Ordered(&call.input),
                name: &call.name,
                r#type: "tool_call",
            },
            Content::ToolResult { id, text, is_error } => Self::Result {
                id,
                is_error: *is_error,
                text,
                r#type: "tool_result",
            },
        }
    }
}

#[inline(never)]
pub(super) fn of(message: &Message) -> Fingerprint {
    measured(&Identity {
        finish: message.finish.as_ref(),
        origin: message.origin.as_ref().map(|route| Origin {
            model: &route.model,
            provider: &route.provider,
        }),
        parts: Parts(&message.parts),
        role: message.role,
    })
}

/// The digest of the JSON text of `value` and its length in UTF-16 units.
pub(crate) fn measured(value: &impl Serialize) -> Fingerprint {
    let Measure { hash, weight } = json_into(value, Measure::default());
    Fingerprint {
        hash: hash.finalize(),
        weight,
    }
}

#[derive(Default)]
struct Measure {
    hash: Sha256,
    weight: u64,
}

impl Write for Measure {
    fn write(&mut self, bytes: &[u8]) -> std::io::Result<usize> {
        self.hash.update(bytes);
        self.weight = self.weight.saturating_add(units(bytes));
        Ok(bytes.len())
    }

    fn flush(&mut self) -> std::io::Result<()> {
        Ok(())
    }
}

/// The count of UTF-16 units in UTF-8 bytes. A character has one, or two when its first
/// byte is 0xF0 or more.
pub(super) fn units(text: &[u8]) -> u64 {
    let of = |byte: &u8| match byte {
        0x80..=0xBF => 0,
        0xF0.. => 2,
        _ => 1,
    };
    text.iter().map(of).sum()
}
